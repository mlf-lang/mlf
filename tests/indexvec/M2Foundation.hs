{-# LANGUAGE OverloadedStrings #-}
module M2Foundation (run, main) where

import Prelude hiding (Either(..), Maybe(..))
import Control.Monad (unless)
import Data.String (fromString)
import Bootstrap.Types (Either(..), Maybe(..))
import qualified Bootstrap.Data as Data
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Build as B
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.Demand as D
import qualified Bootstrap.LLVM.Library as Library
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.LLVM.ScalarHint as SH
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.NameEncoding as NameEncoding
import qualified Bootstrap.Runtime as Runtime
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Syntax as X
import qualified MLF.Host.Base as H

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check label expected actual =
  unless (expected == actual) $
    fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

name :: H.Int -> String -> T.XName
name i hint = T.XName i (fromString hint)

var :: H.Int -> IR.CoreExpr
var i = IR.CVar (name i ("v" ++ show i))

lam :: T.XName -> IR.CoreExpr -> IR.CoreExpr
lam n = IR.mkLam [(n, IR.RepPtr)]

app :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
app = IR.mkErasedApp

letPtr :: T.XName -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
letPtr n = IR.CLet n IR.RepPtr

prim :: T.Primitive -> [IR.CoreExpr] -> IR.CoreExpr
prim p = foldl IR.mkErasedApp (IR.CPrim p)

xPrim :: T.Primitive -> [T.XTerm] -> T.XTerm
xPrim p = foldl T.XApp (T.XPrimitive p [])

ctorApp :: String -> [IR.CoreExpr] -> IR.CoreExpr
ctorApp c = foldl IR.mkErasedApp (IR.CCon (fromString c))

showHint :: Maybe SH.ScalarHint -> String
showHint Nothing = "Nothing"
showHint (Just SH.HintInt) = "Just HintInt"
showHint (Just SH.HintBool) = "Just HintBool"
showHint (Just SH.HintDouble) = "Just HintDouble"
showHint (Just SH.HintImmCtor) = "Just HintImmCtor"
showHint (Just (SH.HintSingleProd c k)) = "Just (HintSingleProd " ++ H.unpack c ++ " " ++ show k ++ ")"

showFieldDemand :: D.FieldDemand -> String
showFieldDemand D.FAbs = "FAbs"
showFieldDemand D.FLazy = "FLazy"
showFieldDemand D.FStrict = "FStrict"

showArgDemand :: D.ArgDemand -> String
showArgDemand D.Abs = "Abs"
showArgDemand D.Lazy = "Lazy"
showArgDemand D.HeadStrict = "HeadStrict"
showArgDemand (D.ProdUnpack c fs ord) =
  "ProdUnpack " ++ H.unpack c ++ " " ++ show (map showFieldDemand fs) ++ " " ++ show ord

showFieldCpr :: D.FieldCpr -> String
showFieldCpr D.CprUnknown = "CprUnknown"
showFieldCpr D.CprWhnf = "CprWhnf"
showFieldCpr D.CprDouble = "CprDouble"

showReturnCpr :: D.ReturnCpr -> String
showReturnCpr D.CprTop = "CprTop"
showReturnCpr (D.CprProd c k fs) =
  "CprProd " ++ H.unpack c ++ " " ++ show k ++ " " ++ show (map showFieldCpr fs)
showReturnCpr (D.CprSum1 rows) =
  "CprSum1 " ++ show (map (\(c, (t, a)) -> (H.unpack c, t, a)) rows)

showEvalStep :: D.EvalStep -> String
showEvalStep (D.ForceParam idx) = "ForceParam " ++ show idx
showEvalStep (D.UnpackParam idx c fs ord) =
  "UnpackParam " ++ show idx ++ " " ++ H.unpack c ++ " " ++ show (map showFieldDemand fs) ++ " " ++ show ord
showEvalStep (D.ForceCapture idx) = "ForceCapture " ++ show idx

constructorFactsChecks :: IO ()
constructorFactsChecks = do
  let cs = M.fromList H.v_compareString
        [ ("StrictPair", (70, 2))
        , ("NewInt", (71, 1))
        , ("LazyPair", (72, 2))
        , ("Unit", (73, 0))
        , ("ConflictBits", (74, 2))
        , ("CtorA", (75, 1))
        , ("CtorB", (76, 1))
        , ("CtorC", (77, 1))
        , ("CtorD", (78, 1))
        , ("CtorE", (79, 1))
        , ("CtorF", (80, 1))
        , (":", (3, 2))
        , ("(,)", (4, 2))
        , ("MLFStackFrame", (7, 2))
        ]
      -- Identical duplicate rows are idempotent; any conflicting bitmask, wrapper key
      -- collision, mismatched arity, non-strict row, C-runtime ctor, or erased-newtype
      -- collision poisons the ENTIRE affected constructor and wrapper key (zero half-facts).
      strictRows =
        [ ("StrictPair", [True, False], "$strict$StrictPair")
        , ("StrictPair", [True, False], "$strict$StrictPair")
        , ("ConflictBits", [True, True], "$strict$ConflictBits")
        , ("ConflictBits", [True, False], "$strict$ConflictBits")
        , ("CtorA", [True], "$strict$SharedWrapper")
        , ("CtorB", [True], "$strict$SharedWrapper")
        , ("CtorC", [True], "$strict$W1")
        , ("CtorC", [True], "$strict$W2")
        , ("CtorD", [True], "$strict$CtorD")
        , ("CtorD", [True, False], "$strict$CtorD")
        , ("CtorE", [True], "$strict$SharedWithBad")
        , ("LazyPair", [True], "$strict$SharedWithBad")
        , ("CtorF", [True], "$strict$CtorF")
        , ("CtorF", [False], "$strict$CtorF")
        , ("NewInt", [True], "$strict$NewInt")
        , ("UnknownCtor", [True], "$strict$UnknownCtor")
        , ("Unit", [], "$strict$Unit")
        , (":", [True, False], "$strict$Cons")
        , ("(,)", [True, True], "$strict$Tuple2")
        , ("MLFStackFrame", [True, False], "$strict$Frame")
        ]
      newtypeRows =
        [ ("NewIntTy", "NewInt", "$newtype$NewInt")
        , ("BadNt", "StrictPair", "$newtype$BadArity")
        ]
      facts = CF.fromFrontendMetadata cs strictRows newtypeRows
  check "CF: clean duplicate StrictPair field 0 is strict" True (CF.isFieldStrict facts "StrictPair" 0)
  check "CF: clean duplicate StrictPair field 1 is lazy" False (CF.isFieldStrict facts "StrictPair" 1)
  check "CF: clean duplicate StrictPair declaredStrictBits preserved" [True, False] (CF.declaredStrictBits facts "StrictPair")
  check "CF: clean duplicate StrictPair wrapper retained" True
    (case CF.lookupWrapper facts "$strict$StrictPair" of Just ("StrictPair", [True, False]) -> True; _ -> False)
  check "CF P1-1: conflicting bits poison entire ctor & wrapper (zero half-facts)" True
    (not (CF.hasStrictField facts "ConflictBits") && null (CF.declaredStrictBits facts "ConflictBits") && case CF.lookupWrapper facts "$strict$ConflictBits" of Nothing -> True; _ -> False)
  check "CF P1-1: shared wrapper key poisons both ctors & wrapper" True
    (not (CF.hasStrictField facts "CtorA") && not (CF.hasStrictField facts "CtorB") && case CF.lookupWrapper facts "$strict$SharedWrapper" of Nothing -> True; _ -> False)
  check "CF P1-1: two different wrapper keys for same ctor poison ctor (effective & declared)" True
    (not (CF.hasStrictField facts "CtorC") && null (CF.declaredStrictBits facts "CtorC"))
  check "CF P1-1: two different wrapper keys for same ctor poison $strict$W1" True
    (case CF.lookupWrapper facts "$strict$W1" of Nothing -> True; _ -> False)
  check "CF P1-1: two different wrapper keys for same ctor poison $strict$W2" True
    (case CF.lookupWrapper facts "$strict$W2" of Nothing -> True; _ -> False)
  -- R2 P1-1b: colliding double newtype (TA, A, K) + (TB, B, K) must carry bad keys/ctors
  -- into strict-row validation so (A, [True], W) cannot sneak into declared/effective/wrapper maps.
  let csNtColl =
        M.fromList H.v_compareString
          [ ("NtA", (80, 1))
          , ("NtB", (81, 1))
          , ("GoodCtor", (82, 1))
          ]
      ntCollRows =
        [ ("TyA", "NtA", "$newtype$SharedK")
        , ("TyB", "NtB", "$newtype$SharedK")
        ]
      strictAfterNtColl =
        [ ("NtA", [True], "$strict$NtAW")
        , ("GoodCtor", [True], "$strict$GoodCtor")
        ]
      factsNtColl = CF.fromFrontendMetadata csNtColl strictAfterNtColl ntCollRows
  check "CF R2 P1-1b: colliding double newtype poisons NtA/NtB from erasedNewtypeCtors" True
    (not (CF.isNewtypeCtor factsNtColl "NtA") && not (CF.isNewtypeCtor factsNtColl "NtB"))
  check "CF R2 P1-1b: colliding double newtype blocks NtA strict effective bits" False
    (CF.hasStrictField factsNtColl "NtA")
  check "CF R2 P1-1b: colliding double newtype blocks NtA declaredStrictBits" []
    (CF.declaredStrictBits factsNtColl "NtA")
  check "CF R2 P1-1b: colliding double newtype blocks NtA strict wrapper $strict$NtAW" True
    (case CF.lookupWrapper factsNtColl "$strict$NtAW" of Nothing -> True; _ -> False)
  check "CF R2 P1-1b: colliding double newtype leaves unrelated GoodCtor intact" [True]
    (CF.declaredStrictBits factsNtColl "GoodCtor")
  check "CF P1-1: good row then bad width poisons ctor & wrapper" True
    (not (CF.hasStrictField facts "CtorD") && case CF.lookupWrapper facts "$strict$CtorD" of Nothing -> True; _ -> False)
  check "CF P1-1: good wrapper then bad-arity row sharing wrapper poisons good ctor & wrapper" True
    (not (CF.hasStrictField facts "CtorE") && case CF.lookupWrapper facts "$strict$SharedWithBad" of Nothing -> True; _ -> False)
  check "CF P1-1: good row then all-False row poisons ctor & wrapper" True
    (not (CF.hasStrictField facts "CtorF") && case CF.lookupWrapper facts "$strict$CtorF" of Nothing -> True; _ -> False)
  check "CF: NewInt is separated from strictBits into erasedNewtypeCtors" True
    (not (CF.isFieldStrict facts "NewInt" 0) && null (CF.declaredStrictBits facts "NewInt")
      && case CF.lookupWrapper facts "$strict$NewInt" of Nothing -> True; _ -> False
      && CF.isNewtypeCtor facts "NewInt" && not (CF.isNewtypeCtor facts "StrictPair"))
  check "CF P1-4: C-runtime ctors (:), (,), MLFStackFrame rejected from strict/declared facts" True
    (not (CF.hasStrictField facts ":") && not (CF.hasStrictField facts "(,)") && not (CF.hasStrictField facts "MLFStackFrame")
      && null (CF.declaredStrictBits facts ":") && null (CF.declaredStrictBits facts "(,)") && null (CF.declaredStrictBits facts "MLFStackFrame"))
  check "CF: unknown constructor rejected" False (CF.hasStrictField facts "UnknownCtor")
  check "CF: mismatched arity rejected" False (CF.hasStrictField facts "LazyPair")
  check "CF: negative index returns False" False (CF.isFieldStrict facts "StrictPair" (-1))
  check "CF: out-of-range index returns False" False (CF.isFieldStrict facts "StrictPair" 5)
  -- Closed-world merge combines frontend || StrictFields.infer per field while
  -- keeping declaredStrictBits strictly immutable (P1-4).
  let inferred = M.fromList H.v_compareString
        [ ("StrictPair", [False, True])
        , ("LazyPair", [False, True])
        ]
      merged = CF.mergeFacts cs facts inferred
  check "CF merge: StrictPair field 0 stays True" True (CF.isFieldStrict merged "StrictPair" 0)
  check "CF merge: StrictPair field 1 upgraded by closed-world proof" True (CF.isFieldStrict merged "StrictPair" 1)
  check "CF merge P1-4: declaredStrictBits stays immutable [True, False] after mergeFacts" [True, False] (CF.declaredStrictBits merged "StrictPair")
  check "CF merge P1-4: inferred-only LazyPair has empty declaredStrictBits" [] (CF.declaredStrictBits merged "LazyPair")
  check "CF merge: LazyPair field 1 accepted" True (CF.isFieldStrict merged "LazyPair" 1)
  check "CF merge: LazyPair field 0 stays False" False (CF.isFieldStrict merged "LazyPair" 0)
  let inter = CF.intersectFacts merged facts
  check "CF intersect: StrictPair field 0 remains True" True (CF.isFieldStrict inter "StrictPair" 0)
  check "CF intersect: StrictPair field 1 reverts to False" False (CF.isFieldStrict inter "StrictPair" 1)
  check "CF intersect: LazyPair dropped" False (CF.hasStrictField inter "LazyPair")

scalarHintChecks :: IO ()
scalarHintChecks = do
  let decls =
        [ T.DataDecl "Color" [] [T.ConstructorDecl "Red" [], T.ConstructorDecl "Blue" []]
        , T.DataDecl "MonoPair" [] [T.ConstructorDecl "MonoPair" [T.Applied "Int" [], T.Applied "Double" []]]
        , T.DataDecl "PolyBox" ["a"] [T.ConstructorDecl "PolyBox" [T.Parameter "a"]]
        ]
      cs = M.fromList H.v_compareString
        [ ("Red", (70, 0)), ("Blue", (71, 0))
        , ("MonoPair", (72, 2)), ("PolyBox", (73, 1))
        , ("()", (1, 0))
        ]
      families = Codegen.familyExhaustiveness [["Red", "Blue"], ["MonoPair"], ["PolyBox"], ["()"]]
      -- Checked term with monomorphic Int/Double/Bool/Color/MonoPair and polymorphic XVar/XForall/PolyBox.
      tyInt = T.XCon "Int" []
      tyDouble = T.XCon "Double" []
      tyBool = T.XCon "Bool" []
      tyColor = T.XCon "Color" []
      tyMonoPair = T.XCon "MonoPair" []
      tyVarA = T.XVar (T.XTyVar 1)
      tyPolyBox = T.XCon "PolyBox" [tyVarA]
      pInt = name 10 "i"
      pDbl = name 11 "d"
      pBool = name 12 "b"
      pColor = name 13 "c"
      pPair = name 14 "pair"
      pPoly = name 15 "poly"
      pBox = name 16 "box"
      fInt = name 17 "fInt"
      fDbl = name 18 "fDbl"
      fPoly = name 19 "fPoly"
      term =
        T.XWithData decls
          (T.XAbs pInt tyInt
            (T.XAbs pDbl tyDouble
              (T.XAbs pBool tyBool
                (T.XAbs pColor tyColor
                  (T.XAbs pPair tyMonoPair
                    (T.XTypeAbs (T.XTyVar 1) T.XBot
                      (T.XAbs pPoly tyVarA
                        (T.XAbs pBox tyPolyBox
                          (T.XCase (T.XVarTerm pPair) tyInt
                            [ T.XAlternative (T.XConstructorPattern "MonoPair" [Just fInt, Just fDbl])
                                (T.XCase (T.XVarTerm pBox) tyInt
                                  [ T.XAlternative (T.XConstructorPattern "PolyBox" [Just fPoly])
                                      (T.XVarTerm fInt)
                                  ])
                            ])))))))))
      hints = SH.extractCheckedHints [] term
  check "SH: monomorphic Int param" "Just HintInt" (showHint (IM.lookup 10 hints))
  check "SH: monomorphic Double param" "Just HintDouble" (showHint (IM.lookup 11 hints))
  check "SH: monomorphic Bool param" "Just HintBool" (showHint (IM.lookup 12 hints))
  check "SH M2.5b: ADT Color param stays RepPtr (Nothing)" "Nothing" (showHint (IM.lookup 13 hints))
  check "SH M2.5b: ADT MonoPair param stays RepPtr (Nothing)" "Nothing" (showHint (IM.lookup 14 hints))
  check "SH: polymorphic XVar param gets NO hint" "Nothing" (showHint (IM.lookup 15 hints))
  check "SH M2.5b: polymorphic PolyBox param stays RepPtr (Nothing)" "Nothing" (showHint (IM.lookup 16 hints))
  check "SH: monomorphic case field 0 -> HintInt" "Just HintInt" (showHint (IM.lookup 17 hints))
  check "SH: monomorphic case field 1 -> HintDouble" "Just HintDouble" (showHint (IM.lookup 18 hints))
  check "SH: polymorphic case field gets NO hint" "Nothing" (showHint (IM.lookup 19 hints))

  -- Conflict protection: duplicate binder ID with disagreeing types drops hint.
  let conflictTerm =
        T.XApp
          (T.XAbs (name 50 "x") tyInt (T.XVarTerm (name 50 "x")))
          (T.XAbs (name 50 "x") tyDouble (T.XVarTerm (name 50 "x")))
      conflictHints = SH.extractCheckedHints [] conflictTerm
  check "SH: duplicate ID with conflicting Int/Double drops hint" "Nothing" (showHint (IM.lookup 50 conflictHints))

  -- Identity remapping across Optimize.hs 0-based renumbering (copyInt).
  let newToOld = IM.fromList [(0, 11), (1, 10), (2, 15)]
      remapped = SH.remapHints newToOld hints
  check "SH remap: newId 0 inherits HintDouble from oldId 11" "Just HintDouble" (showHint (IM.lookup 0 remapped))
  check "SH remap: newId 1 inherits HintInt from oldId 10" "Just HintInt" (showHint (IM.lookup 1 remapped))
  check "SH remap: polymorphic oldId 15 stays Nothing" "Nothing" (showHint (IM.lookup 2 remapped))
  check "SH remap: unmapped oldId 11 does not leak into remapped table" "Nothing" (showHint (IM.lookup 11 remapped))

  -- Pure vs Monadic primitive distinction & inferErasedHints.
  check "SH prim: PAddInt pure HintInt" "Just HintInt" (showHint (SH.primitiveReturnHint T.PAddInt))
  check "SH prim: PReadIntArray is IO action, NOT pure Int" "Nothing" (showHint (SH.primitiveReturnHint T.PReadIntArray))
  check "SH prim: PReadIntArray action yields HintInt" "Just HintInt" (showHint (SH.primitiveActionResultHint T.PReadIntArray))
  check "SH prim: PReadSTArray polymorphic action yields Nothing" "Nothing" (showHint (SH.primitiveActionResultHint T.PReadSTArray))
  let ioBindProg =
        prim T.PIOBind
          [ prim T.PReadIntArray [var 100, IR.CInt 0]
          , lam (name 101 "elem")
              (prim T.PIOBind
                [ prim T.PReadDoubleArray [var 102, IR.CInt 0]
                , lam (name 103 "dbl")
                    (letPtr (name 104 "sum") (prim T.PAddInt [var 101, IR.CInt 1]) (var 104))
                ])
          ]
      erasedHints = SH.inferErasedHints cs families IM.empty ioBindProg
  check "SH inferErased: readIntArray bind yields HintInt" "Just HintInt" (showHint (IM.lookup 101 erasedHints))
  check "SH inferErased: readDoubleArray bind yields HintDouble" "Just HintDouble" (showHint (IM.lookup 103 erasedHints))
  check "SH inferErased: addInt let yields HintInt" "Just HintInt" (showHint (IM.lookup 104 erasedHints))

  -- Write-barrier GC safety controls (fannkuch-redux + STArray nursery THUNK guard).
  check "SH WB: HintInt is nursery-exempt in WHNF" True (SH.isNurseryExemptHint SH.HintInt)
  check "SH WB: HintBool is nursery-exempt in WHNF" True (SH.isNurseryExemptHint SH.HintBool)
  check "SH WB: HintDouble is nursery-exempt in WHNF" True (SH.isNurseryExemptHint SH.HintDouble)
  check "SH WB: HintImmCtor is nursery-exempt in WHNF" True (SH.isNurseryExemptHint SH.HintImmCtor)
  check "SH WB: HintSingleProd is NOT nursery-exempt" False (SH.isNurseryExemptHint (SH.HintSingleProd "MonoPair" 2))
  check "SH WB: WHNF HintInt skips write barrier (fannkuch-redux)" True
    (SH.canSkipWriteBarrier cs families erasedHints True (var 101))
  check "SH WB: LAZY (non-WHNF) HintInt MUST KEEP write barrier (nursery THUNK!)" False
    (SH.canSkipWriteBarrier cs families erasedHints False (var 101))
  check "SH WB: WHNF polymorphic var MUST KEEP write barrier" False
    (SH.canSkipWriteBarrier cs families hints True (var 15))
  check "SH WB: WHNF HintSingleProd MUST KEEP write barrier" False
    (SH.canSkipWriteBarrier cs families hints True (var 14))
  check "SH WB: WHNF nullary ctor Red skips write barrier" True
    (SH.canSkipWriteBarrier cs families hints True (IR.CCon "Red"))

  -- Double unboxing safety controls.
  check "SH Double: strict monomorphic Double param unboxes" True (SH.canUnboxDoubleParam hints True 11)
  check "SH Double: lazy monomorphic Double param does NOT unbox" False (SH.canUnboxDoubleParam hints False 11)
  check "SH Double: strict polymorphic param NEVER unboxes" False (SH.canUnboxDoubleParam hints True 15)
  check "SH Double: strict Int param does NOT unbox as Double" False (SH.canUnboxDoubleParam hints True 10)
  check "SH Double return: addDouble returns Double" True
    (SH.canUnboxDoubleReturn cs families hints (prim T.PAddDouble [var 11, IR.CDouble 1.0]))
  check "SH Double return: mixed branch with polymorphic var rejects" False
    (SH.canUnboxDoubleReturn cs families hints
      (prim T.PIfThenElse [var 12, prim T.PAddDouble [var 11, IR.CDouble 1.0], var 15]))

demandCounterexampleChecks :: IO ()
demandCounterexampleChecks = do
  let cs = M.fromList H.v_compareString
        [ ("A", (70, 1)), ("B", (71, 0))
        , ("Nothing", (72, 0)), ("Just", (73, 1))
        , ("Left", (74, 1)), ("Right", (75, 1))
        , ("Pair", (76, 2)), ("Triple", (77, 3)), ("Quad", (78, 4))
        ]
      families = Codegen.familyExhaustiveness
        [["A", "B"], ["Nothing", "Just"], ["Left", "Right"], ["Pair"], ["Triple"], ["Quad"]]
      strictPairFacts = CF.fromFrontendMetadata cs [("Pair", [True, True], "$strict$Pair")] []
      analyzeWith ctx facts hints prog =
        let fs = A.analyzeWithDirect IS.empty IS.empty families IM.empty prog
        in D.analyzeWorkerDemands ctx IS.empty cs families IM.empty facts hints fs
      lookupDemand fn prog ctx facts hints =
        M.get O.compareName fn (analyzeWith ctx facts hints prog)
      prefixIds d = map O.nameId (D.wdOrderedPrefix d)
      argStrs d = map showArgDemand (D.wdArgs d)

  let x = name 200 "x"; y = name 201 "y"; p = name 202 "p"; q = name 203 "q"
      b = name 204 "b"; n = name 205 "n"; a = name 206 "a"; r = name 207 "r"
      arr = name 208 "arr"; idx = name 209 "idx"; val = name 210 "val"
      c = name 211 "c"; d0 = name 212 "d0"; e = name 213 "e"
      fn = name 300 "fn"

  -- W5-1B-1 #1: Constructor pattern field y blocks lifting outer p.
  let w5_1 = letPtr fn (lam x (lam p
        (IR.CCase (IR.CVar x) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "A" [Just y]) (prim T.PSeq [IR.CVar y, IR.CVar p])
          , IR.CoreAlt (T.XConstructorPattern "B" []) (IR.CVar p)
          ]))) (IR.CVar fn)
      d1 = lookupDemand fn w5_1 D.PureValue CF.emptyFacts IM.empty
  check "W5-1B-1 #1: prefix stops at [x]" [200] (prefixIds d1)
  check "W5-1B-1 #1: p stays Lazy" ["HeadStrict", "Lazy"] (argStrs d1)
  check "W5-1B-1 #1: complete is False" False (D.wdComplete d1)

  -- W5-1B-1 #2: Reversed force order across branches keeps only [b].
  let w5_2 = letPtr fn (lam b (lam p (lam q
        (prim T.PIfThenElse [IR.CVar b, prim T.PSeq [IR.CVar p, IR.CVar q], prim T.PSeq [IR.CVar q, IR.CVar p]])))) (IR.CVar fn)
      d2 = lookupDemand fn w5_2 D.PureValue CF.emptyFacts IM.empty
  check "W5-1B-1 #2: prefix keeps only [b]" [204] (prefixIds d2)
  check "W5-1B-1 #2: p and q stay Lazy" ["HeadStrict", "Lazy", "Lazy"] (argStrs d2)

  -- W5-1B-1 #3: Non-exhaustive case blocks lifting p.
  let w5_3 = letPtr fn (lam x (lam p
        (IR.CCase (IR.CVar x) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "Just" [Nothing]) (IR.CVar p)
          ]))) (IR.CVar fn)
      d3 = lookupDemand fn w5_3 D.PureValue CF.emptyFacts IM.empty
  check "W5-1B-1 #3: non-exhaustive case stops at [x]" [200] (prefixIds d3)
  check "W5-1B-1 #3: p stays Lazy" ["HeadStrict", "Lazy"] (argStrs d3)

  -- W5-1B-1 #4: Incomplete quotInt barrier blocks lifting p.
  let w5_4 = letPtr fn (lam n (lam p
        (prim T.PIfThenElse [prim T.PEqInt [prim T.PQuotInt [IR.CInt 1, IR.CVar n], IR.CInt 0], IR.CVar p, IR.CVar p]))) (IR.CVar fn)
      d4 = lookupDemand fn w5_4 D.PureValue CF.emptyFacts IM.empty
  check "W5-1B-1 #4: quotInt barrier stops at [n]" [205] (prefixIds d4)
  check "W5-1B-1 #4: p stays Lazy" ["HeadStrict", "Lazy"] (argStrs d4)

  -- W5-1B-1 #5: let-binding panic order preserved (seq q a forces q before a's RHS p).
  let w5_5 = letPtr fn (lam p (lam q
        (letPtr a (prim T.PQuotInt [IR.CInt 1, IR.CVar p])
          (prim T.PSeq [IR.CVar q, IR.CVar a])))) (IR.CVar fn)
      d5 = lookupDemand fn w5_5 D.PureValue CF.emptyFacts IM.empty
  check "W5-1B-1 #5: q strictly precedes p in wdOrderedPrefix" [203, 202] (prefixIds d5)
  check "W5-1B-1 #5: complete is False after quotInt" False (D.wdComplete d5)

  -- #226 INDEX #1: Unexecuted ST action in PureValue MUST NOT force arr/idx/val!
  let stActionPure = letPtr fn (lam arr (lam idx (lam val
        (letPtr a (prim T.PWriteSTArray [IR.CVar arr, IR.CVar idx, IR.CVar val])
          (IR.CInt 42))))) (IR.CVar fn)
      dStPure = lookupDemand fn stActionPure D.PureValue CF.emptyFacts IM.empty
  check "#226 INDEX: unexecuted writeSTArray forces nothing" [] (prefixIds dStPure)
  check "#226 INDEX: unexecuted writeSTArray args stay Lazy" ["Lazy", "Lazy", "Lazy"] (argStrs dStPure)

  -- Iron Law 3: Inside ImmediateST (PRunST), writeSTArray forces [arr, idx] and keeps val Lazy!
  let stActionExec = letPtr fn (lam arr (lam idx (lam val
        (prim T.PRunST [prim T.PWriteSTArray [IR.CVar arr, IR.CVar idx, IR.CVar val]])))) (IR.CVar fn)
      dStExec = lookupDemand fn stActionExec D.PureValue CF.emptyFacts IM.empty
  check "Iron Law 3 ST: runST (writeSTArray arr idx val) forces [arr, idx]" [208, 209] (prefixIds dStExec)
  check "Iron Law 3 ST: val stays Lazy" ["HeadStrict", "HeadStrict", "Lazy"] (argStrs dStExec)

  -- Iron Law 3: Inside ImmediateIO, writeIntArray forces [arr, idx] BEFORE bounds check (val stays Lazy)
  -- and newIntArray forces [len] BEFORE length validation (initVal stays Lazy)!
  let ioActionExec = letPtr fn (lam arr (lam idx (lam val
        (prim T.PWriteIntArray [IR.CVar arr, IR.CVar idx, IR.CVar val])))) (IR.CVar fn)
      dIoExec = lookupDemand fn ioActionExec D.ImmediateIO CF.emptyFacts IM.empty
      ioNewExec = letPtr fn (lam arr (lam val
        (prim T.PNewIntArray [IR.CVar arr, IR.CVar val]))) (IR.CVar fn)
      dIoNew = lookupDemand fn ioNewExec D.ImmediateIO CF.emptyFacts IM.empty
  check "Iron Law 3 IO: ImmediateIO writeIntArray forces [arr, idx] (val stays Lazy)" [208, 209] (prefixIds dIoExec)
  check "Iron Law 3 IO: ImmediateIO writeIntArray arg demands" ["HeadStrict", "HeadStrict", "Lazy"] (argStrs dIoExec)
  check "Iron Law 3 IO: ImmediateIO newIntArray forces [len] (init stays Lazy)" [208] (prefixIds dIoNew)
  check "Iron Law 3 IO: ImmediateIO newIntArray arg demands" ["HeadStrict", "Lazy"] (argStrs dIoNew)
  check "Iron Law 3 IO: PureValue writeIntArray forces nothing" []
    (prefixIds (lookupDemand fn ioActionExec D.PureValue CF.emptyFacts IM.empty))

  -- #226 INDEX #2: ProdUnpack preserves field laziness before INDEX barrier.
  let unpackIdxBarrier = letPtr fn (lam p (lam idx
        (IR.CCase (IR.CVar p) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PSeq [prim T.PQuotInt [IR.CInt 1, IR.CVar idx], prim T.PAddInt [IR.CVar a, IR.CVar r]])
          ]))) (IR.CVar fn)
      dUnpackBarrier = lookupDemand fn unpackIdxBarrier D.PureValue CF.emptyFacts IM.empty
  check "#226 INDEX ProdUnpack: Pair unpacks with [FLazy, FLazy] before idx barrier"
    ["ProdUnpack Pair [\"FLazy\",\"FLazy\"] []", "HeadStrict"] (argStrs dUnpackBarrier)

  -- Partial field prefix: a forced before idx barrier, r stays FLazy!
  let unpackPartial = letPtr fn (lam p (lam idx
        (IR.CCase (IR.CVar p) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PSeq [IR.CVar a, prim T.PSeq [prim T.PQuotInt [IR.CInt 1, IR.CVar idx], IR.CVar r]])
          ]))) (IR.CVar fn)
      dUnpackPartial = lookupDemand fn unpackPartial D.PureValue CF.emptyFacts IM.empty
  check "#226 INDEX ProdUnpack partial: [FStrict, FLazy]"
    ["ProdUnpack Pair [\"FStrict\",\"FLazy\"] [0]", "Lazy"] (argStrs dUnpackPartial)

  -- Outer q before fields: without !T -> [FLazy, FLazy]; WITH ConstructorFieldFacts !T -> [FStrict, FStrict]!
  let unpackOuterQ = letPtr fn (lam p (lam q
        (IR.CCase (IR.CVar p) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PSeq [IR.CVar q, prim T.PAddInt [IR.CVar a, IR.CVar r]])
          ]))) (IR.CVar fn)
      dNoStrict = lookupDemand fn unpackOuterQ D.PureValue CF.emptyFacts IM.empty
      dWithStrict = lookupDemand fn unpackOuterQ D.PureValue strictPairFacts IM.empty
  check "ProdUnpack without !T: outer q keeps fields [FLazy, FLazy]"
    ["ProdUnpack Pair [\"FLazy\",\"FLazy\"] []", "HeadStrict"] (argStrs dNoStrict)
  check "ProdUnpack WITH .mlfci !T facts: upgrades safely to [FStrict, FStrict]"
    ["ProdUnpack Pair [\"FStrict\",\"FStrict\"] []", "HeadStrict"] (argStrs dWithStrict)

  -- Unused field -> FAbs, unused param -> Abs.
  let unpackAbs = letPtr fn (lam p (lam y
        (IR.CCase (IR.CVar p) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PAddInt [IR.CVar a, IR.CInt 1])
          ]))) (IR.CVar fn)
      dAbs = lookupDemand fn unpackAbs D.PureValue CF.emptyFacts IM.empty
  check "Absence: unused field FAbs & unused param Abs"
    ["ProdUnpack Pair [\"FStrict\",\"FAbs\"] [0]", "Abs"] (argStrs dAbs)

  -- #226 INDEX #3: Call-site eval schedule enforces wdOrderedPrefix [q, p] (force q BEFORE unpack p!).
  let unpackAfterQ = letPtr fn (lam p (lam q
        (prim T.PSeq [IR.CVar q,
          IR.CCase (IR.CVar p) Nothing IR.RepPtr
            [ IR.CoreAlt (T.XConstructorPattern "Pair" [Just a, Just r])
                (prim T.PAddInt [IR.CVar a, IR.CVar r])
            ]]))) (IR.CVar fn)
      dAfterQ = lookupDemand fn unpackAfterQ D.PureValue CF.emptyFacts IM.empty
      evalPlan = D.callSiteEvalPlan [p, q] dAfterQ
  check "#226 INDEX callSiteEvalPlan: wdOrderedPrefix is [q, p]" [203, 202] (prefixIds dAfterQ)
  check "#226 INDEX callSiteEvalPlan: forces q (idx 1) BEFORE unpacking p (idx 0)"
    ["ForceParam 1", "UnpackParam 0 Pair [\"FStrict\",\"FStrict\"] [0,1]"]
    (map showEvalStep evalPlan)

  -- Register budget cap <= 6: Quad (4 fields) + 3 extra params = 7 regs -> demotes Quad to HeadStrict (4 regs).
  let wideProg = letPtr fn (lam p (lam q (lam c (lam d0
        (prim T.PSeq [IR.CVar q, prim T.PSeq [IR.CVar c, prim T.PSeq [IR.CVar d0,
          IR.CCase (IR.CVar p) Nothing IR.RepPtr
            [ IR.CoreAlt (T.XConstructorPattern "Quad" [Just a, Just r, Just x, Just y])
                (prim T.PAddInt [prim T.PAddInt [IR.CVar a, IR.CVar r], prim T.PAddInt [IR.CVar x, IR.CVar y]])
            ]]]]))))) (IR.CVar fn)
      dWide = lookupDemand fn wideProg D.PureValue CF.emptyFacts IM.empty
  check "Register cap <= 6: demotes 4-field ProdUnpack when total > 6 (7 regs -> 4 regs)"
    ["HeadStrict", "HeadStrict", "HeadStrict", "HeadStrict"] (argStrs dWide)

  -- Boundary control: Quad (4 fields) + 2 extra params = 6 regs <= 6 -> keeps ProdUnpack!
  let fit6Prog = letPtr fn (lam p (lam q (lam c
        (prim T.PSeq [IR.CVar q, prim T.PSeq [IR.CVar c,
          IR.CCase (IR.CVar p) Nothing IR.RepPtr
            [ IR.CoreAlt (T.XConstructorPattern "Quad" [Just a, Just r, Just x, Just y])
                (prim T.PAddInt [prim T.PAddInt [IR.CVar a, IR.CVar r], prim T.PAddInt [IR.CVar x, IR.CVar y]])
            ]]])))) (IR.CVar fn)
      dFit6 = lookupDemand fn fit6Prog D.PureValue CF.emptyFacts IM.empty
  check "Register cap <= 6: keeps 4-field ProdUnpack when total == 6 regs"
    ["ProdUnpack Quad [\"FStrict\",\"FStrict\",\"FStrict\",\"FStrict\"] [0,1,2,3]", "HeadStrict", "HeadStrict"]
    (argStrs dFit6)

  -- Astra P0 #1a: ProdUnpack on two lazy fields evaluated in reverse order (r + a)
  -- MUST preserve exact fieldForceOrder = [1, 0] so panic "R" fires before panic "A".
  let revLazyProg = letPtr fn (lam p
        (IR.CCase (IR.CVar p) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PAddInt [IR.CVar r, IR.CVar a])
          ])) (IR.CVar fn)
      dRevLazy = lookupDemand fn revLazyProg D.PureValue CF.emptyFacts IM.empty
  check "Astra P0 #1a: Pair a r -> r + a keeps fieldOrder [1,0]"
    ["ProdUnpack Pair [\"FStrict\",\"FStrict\"] [1,0]"] (argStrs dRevLazy)
  check "Astra P0 #1a: UnpackParam carries exact fieldOrder [1,0]"
    ["UnpackParam 0 Pair [\"FStrict\",\"FStrict\"] [1,0]"]
    (map showEvalStep (D.callSiteEvalPlan [p] dRevLazy))

  -- Astra P0 #1b: Mixed strict field (Mix a !b -> a + b) preserves consumer order [0,1]
  -- (so Codegen runs decl-strict !b in Phase 1 and consumer a in Phase 2), while
  -- barrier after r keeps a FLazy and excluded from fieldOrder.
  let mixStrictFacts = CF.fromFrontendMetadata cs [("Pair", [False, True], "M:$strict$Mix")] []
      mixProg = letPtr fn (lam p
        (IR.CCase (IR.CVar p) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PAddInt [IR.CVar a, IR.CVar r])
          ])) (IR.CVar fn)
      dMix = lookupDemand fn mixProg D.PureValue mixStrictFacts IM.empty
      revBarrierProg = letPtr fn (lam p (lam q
        (IR.CCase (IR.CVar p) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PSeq [IR.CVar r, prim T.PSeq [IR.CVar q, IR.CVar a]])
          ]))) (IR.CVar fn)
      dRevBarrier = lookupDemand fn revBarrierProg D.PureValue CF.emptyFacts IM.empty
  check "Astra P0 #1b: Mix a !b -> a + b keeps fieldOrder [0,1]"
    ["ProdUnpack Pair [\"FStrict\",\"FStrict\"] [0,1]"] (argStrs dMix)
  check "Astra P0 #1b: barrier q after r keeps a FLazy and fieldOrder [1]"
    ["ProdUnpack Pair [\"FLazy\",\"FStrict\"] [1]", "Lazy"] (argStrs dRevBarrier)

  -- Astra P0 #2: Capture vs parameter interleaving in callSiteEvalPlanWithCaptures.
  -- let y = ...; f x dead = x + y has entry order [x, y] -> ForceParam 0 BEFORE ForceCapture 0.
  let capY = name 310 "capY"
      deadP = name 311 "dead"
      capProg =
        letPtr capY (prim T.PQuotInt [IR.CInt 1, IR.CInt 0])
          (letPtr fn (lam x (lam deadP (prim T.PAddInt [IR.CVar x, IR.CVar capY])))
            (app (app (IR.CVar fn) (IR.CInt 1)) (IR.CInt 0)))
      fsCap = A.analyzeWithDirect IS.empty IS.empty families IM.empty capProg
      fCap = M.get O.compareName fn fsCap
      dCap = M.get O.compareName fn (D.analyzeWorkerDemands D.PureValue IS.empty cs families IM.empty CF.emptyFacts IM.empty fsCap)
      capPlan = D.callSiteEvalPlanWithCaptures (A.captures fCap) (A.parameters fCap) dCap
  check "Astra P0 #2: wdOrderedPrefix interleaves [x, y]" [200, 310] (prefixIds dCap)
  check "Astra P0 #2: callSiteEvalPlanWithCaptures emits ForceParam 0 BEFORE ForceCapture 0"
    ["ForceParam 0", "ForceCapture 0"] (map showEvalStep capPlan)

  -- Astra P0 #2b: Reverse capture-before-param (y + x) must NOT allow direct export to force x first!
  let capFirstProg =
        letPtr capY (prim T.PQuotInt [IR.CInt 1, IR.CInt 0])
          (letPtr fn (lam x (prim T.PAddInt [IR.CVar capY, IR.CVar x]))
            (IR.CVar fn))
      fsCapFirst = A.analyzeWithDirect IS.empty IS.empty families IM.empty capFirstProg
      wwCapFirst =
        WW.planWorkerWrapperWithFacts WW.emptyCodegenFacts cs families IM.empty
          IS.empty IS.empty IS.empty (IS.singleton 300) fsCapFirst capFirstProg
  check "Astra P0 #2b: planDirectExportOrder stops at leading capture (returns [])"
    [] (WW.planDirectExportOrder wwCapFirst fn (M.get O.compareName fn fsCapFirst))

  -- Astra P1 #4: Single/leading default-arm case `case x of v -> Just v` is LAZY
  -- (lowered via mkCaseFromAlts to CLet), so `v` MUST NOT be marked CprWhnf in scanReturnCpr!
  let lazyBoxVar = name 312 "v"
      lazyBoxProg =
        letPtr fn (lam x
          (IR.mkCaseFromAlts (IR.CVar x) IR.RepPtr
            [ IR.CoreAlt (T.XDefaultPattern (Just lazyBoxVar))
                (ctorApp "Just" [IR.CVar lazyBoxVar])
            ])) (IR.CVar fn)
      dLazyBox = lookupDemand fn lazyBoxProg D.PureValue CF.emptyFacts IM.empty
  check "Astra P1 #4: single default-arm XDefaultPattern (Just v) keeps CprUnknown (not CprWhnf)"
    "CprProd Just 1 [\"CprUnknown\"]" (showReturnCpr (D.wdReturn dLazyBox))

  -- Astra P0 #6a & #6b: orderedDemandCore MUST place trailing barrier after fallible local
  -- calls (demandComplete == False) AND after imported direct calls.
  let fallibleK = name 313 "kDiv"
      extDirect = name 314 "extDirect"
      progLocalFallible =
        letPtr fallibleK (lam x (prim T.PQuotInt [IR.CInt 1, IR.CVar x]))
          (letPtr fn (lam x (lam y (prim T.PSeq [app (IR.CVar fallibleK) (IR.CVar x), IR.CVar y])))
            (IR.CVar fn))
      fsLocalFallible = A.analyzeWithDirect IS.empty IS.empty families IM.empty progLocalFallible
      coreLocalFallible =
        IR.CCase (IR.CApp (IR.CVar fallibleK) (IR.CVar x)) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XDefaultPattern Nothing) (IR.CVar y) ]
      dCoreLocal =
        D.orderedDemandCore IM.empty D.PureValue IS.empty families IM.empty fsLocalFallible M.empty coreLocalFallible
      coreExtDirect =
        IR.CCase (IR.CApp (IR.CVar extDirect) (IR.CVar x)) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XDefaultPattern Nothing) (IR.CVar y) ]
      dCoreDirect =
        D.orderedDemandCore IM.empty D.PureValue IS.empty families (IM.singleton 314 (1, [0])) M.empty M.empty coreExtDirect
  check "Astra P0 #6a: orderedDemandCore stops after fallible local call k n = quotInt 1 n"
    [200] (map O.nameId (A.demandNames dCoreLocal))
  check "Astra P0 #6a: fallible local call marks demandComplete == False"
    False (A.demandComplete dCoreLocal)
  check "Astra P0 #6b: orderedDemandCore stops after imported direct call"
    [200] (map O.nameId (A.demandNames dCoreDirect))
  check "Astra P0 #6b: imported direct call marks demandComplete == False"
    False (A.demandComplete dCoreDirect)

  -- Return CPR: 2-field Pair with WHNF Int + Double -> CprProd "Pair" 2 [CprWhnf, CprDouble];
  -- 3-field Triple -> CprTop (M2 2-reg lock!); Maybe -> CprSum1!
  let hintsDbl = IM.fromList [(200, SH.HintInt), (201, SH.HintDouble)]
      retPairProg = letPtr fn (lam x (lam y
        (prim T.PSeq [IR.CVar x, prim T.PSeq [IR.CVar y, ctorApp "Pair" [IR.CVar x, IR.CVar y]]]))) (IR.CVar fn)
      dRetPair = lookupDemand fn retPairProg D.PureValue CF.emptyFacts hintsDbl
  check "ReturnCpr: 2-field Pair with WHNF Int + Double"
    "CprProd Pair 2 [\"CprWhnf\",\"CprDouble\"]" (showReturnCpr (D.wdReturn dRetPair))

  let retTripleProg = letPtr fn (lam x (lam y (lam p
        (ctorApp "Triple" [IR.CVar x, IR.CVar y, IR.CVar p])))) (IR.CVar fn)
      dRetTriple = lookupDemand fn retTripleProg D.PureValue CF.emptyFacts IM.empty
  check "ReturnCpr: 3-field Triple locked to CprTop in M2"
    "CprTop" (showReturnCpr (D.wdReturn dRetTriple))

  let retSumProg = letPtr fn (lam b (lam x
        (prim T.PIfThenElse [IR.CVar b, ctorApp "Just" [IR.CVar x], IR.CCon "Nothing"]))) (IR.CVar fn)
      dRetSum = lookupDemand fn retSumProg D.PureValue CF.emptyFacts IM.empty
  check "ReturnCpr: Maybe -> CprSum1"
    "CprSum1 [(\"Just\",73,1),(\"Nothing\",72,0)]" (showReturnCpr (D.wdReturn dRetSum))

  -- Non-productive cycle guard: a diverging sub-cycle without constructors must reject CPR (CprTop).
  let cycG = name 301 "cycG"
      cycProg =
        IR.CLetRec
          [ (fn, IR.RepPtr, lam b (lam x
              (prim T.PIfThenElse [IR.CVar b, ctorApp "Pair" [IR.CVar x, IR.CVar x], app (IR.CVar cycG) (IR.CVar x)])))
          , (cycG, IR.RepPtr, lam x (app (IR.CVar cycG) (IR.CVar x)))
          ]
          (IR.CVar fn)
      dCyc = lookupDemand fn cycProg D.PureValue CF.emptyFacts IM.empty
  check "ReturnCpr: non-productive sub-cycle rejected as CprTop"
    "CprTop" (showReturnCpr (D.wdReturn dCyc))

  -- Size cap guard (mirrors legacy Result.hs:200, 471): >512-node function body
  -- must be rejected as CprTop so huge functions never duplicate CPR bodies.
  let buildBigSpine 0 leaf = leaf
      buildBigSpine k leaf =
        letPtr (name (8000 + k) "t") (prim T.PAddInt [IR.CVar x, IR.CInt k]) (buildBigSpine (k - 1) leaf)
      bigBody = buildBigSpine 150 (ctorApp "Pair" [IR.CVar x, IR.CVar x])
      bigProg = letPtr fn (lam x bigBody) (IR.CVar fn)
      dBig = lookupDemand fn bigProg D.PureValue CF.emptyFacts IM.empty
  check "ReturnCpr: >512-node function body rejected as CprTop"
    "CprTop" (showReturnCpr (D.wdReturn dBig))

  -- Iron Law 1: Locked worker (kernelIds U excluded) is excluded by planPrivateUnbox.
  let fsPair = A.analyzeWithDirect IS.empty IS.empty families IM.empty retPairProg
      fPair = M.get O.compareName fn fsPair
      planLocked = D.planPrivateUnbox (IS.singleton 300) hintsDbl fn fPair dRetPair
      planPrivate = D.planPrivateUnbox IS.empty hintsDbl fn fPair dRetPair
  check "Iron Law 1: locked worker excluded from private unbox" True (case planLocked of { Nothing -> True; _ -> False })
  check "Iron Law 1: unlocked worker gets UnboxPlan with Double param 1" True
    (case planPrivate of { Just (D.UnboxPlan _ _ [1] _) -> True; _ -> False })
  -- Avoid unused variable warning on e.
  check "sanity" 213 (O.nameId e)

stackSafety184Checks :: IO ()
stackSafety184Checks = do
  -- 1. #184 deep XLet spine (N = 262,144) ending in `let z = s1 in z` so `eraseWithRep`
  --    must strictly maintain `env` without Θ(N) IM.insert thunk chains (under 8 MiB stack).
  let depth = 262144 :: H.Int
      zId = depth + 1
      buildXTerm 0 body = body
      buildXTerm k body =
        let next = T.XLet (name k "s") (xPrim T.PAddInt [T.XIntTerm k, T.XIntTerm 1]) body
         in seq next (buildXTerm (k - 1) next)
      deepXTerm =
        buildXTerm depth (T.XLet (name zId "z") (T.XVarTerm (name 1 "s")) (T.XVarTerm (name zId "z")))
      hints = SH.extractCheckedHints [] deepXTerm
  check "#184 deep XLet 262144 extractCheckedHints size" (depth + 1) (IM.size hints)
  check "#184 deep XLet 262144 leaf s1 hint" "Just HintInt" (showHint (IM.lookup 1 hints))
  check "#184 deep XLet 262144 tail z = s1 hint" "Just HintInt" (showHint (IM.lookup zId hints))

  -- 2. #184 262,144-deep alias chain: a1 = 1; a2 = a1; ...; aN = a(N-1); z = aN.
  let buildAlias 1 body = T.XLet (name 1 "a") (T.XIntTerm 1) body
      buildAlias k body =
        let next = T.XLet (name k "a") (T.XVarTerm (name (k - 1) "a")) body
         in seq next (buildAlias (k - 1) next)
      aliasTerm =
        buildAlias depth (T.XLet (name zId "z") (T.XVarTerm (name depth "a")) (T.XVarTerm (name zId "z")))
      aliasHints = SH.extractCheckedHints [] aliasTerm
  check "#184 deep alias chain 262144 size" (depth + 1) (IM.size aliasHints)
  check "#184 deep alias chain 262144 tail z hint" "Just HintInt" (showHint (IM.lookup zId aliasHints))

  -- 3. #184 262,144-deep nested lambda chain control.
  let tInt = T.XCon "Int" []
      buildLam 0 body = body
      buildLam k body =
        let next = T.XAbs (name k "lam") tInt body
         in seq next (buildLam (k - 1) next)
      lamTerm = buildLam depth (T.XVarTerm (name 1 "lam"))
      lamHints = SH.extractCheckedHints [] lamTerm
  check "#184 deep lambda chain 262144 size" depth (IM.size lamHints)
  check "#184 deep lambda chain 262144 root hint" "Just HintInt" (showHint (IM.lookup 1 lamHints))
  check "#184 deep lambda chain 262144 leaf hint" "Just HintInt" (showHint (IM.lookup depth lamHints))

  -- 4. Dead scrutinee laziness control: leading XDefaultPattern Nothing MUST NOT force scrutinee.
  let deadScrutCase =
        T.XCase (error "must-not-force-dead-scrutinee") tInt
          [T.XAlternative (T.XDefaultPattern Nothing) (T.XIntTerm 42)]
  check "#184 XCase leading XDefaultPattern Nothing preserves dead scrutinee laziness" True
    (case X.erase deadScrutCase of
       IR.CInt 42 -> True
       _ -> False)

  let coreDepth = 12000 :: H.Int
      buildCore 0 body = body
      buildCore k body =
        buildCore (k - 1)
          (letPtr (name k "e") (prim T.PAddInt [IR.CInt k, IR.CInt 1]) body)
      deepCore = buildCore coreDepth (var 1)
      eHints = SH.inferErasedHints M.empty M.empty IM.empty deepCore
  check "#184 deep CoreExpr spine inferErasedHints size" coreDepth (IM.size eHints)
  check "#184 deep CoreExpr spine leaf hint" "Just HintInt" (showHint (IM.lookup 1 eHints))

coreRepAndLintChecks :: IO ()
coreRepAndLintChecks = do
  let j = name 400 "joinLoop"
      pI = name 401 "accI"
      pF = name 402 "accF"
      pP = name 403 "cur"
      okJoin =
        IR.CJoin IR.JoinPure j
          [(IR.RepInt, pI), (IR.RepDouble, pF), (IR.RepPtr, pP)]
          (IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar pI, IR.CInt 1])
          (IR.CJump j [IR.CInt 0, IR.CDouble 1.5, IR.CVar pP])
  check "RuntimeRep LLVM types" ["ptr", "i64", "double"]
    (map (H.unpack . Core.coreRepLlvmType) [IR.RepPtr, IR.RepInt, IR.RepDouble])
  check "CoreLint accepts well-typed RepInt/RepDouble/RepPtr join" True
    (case Core.coreLint okJoin of { Right () -> True; Left _ -> False })

  -- Negative controls: representation mismatch at CJump MUST be rejected by CoreLint.
  let badDoubleToInt =
        IR.CJoin IR.JoinPure j [(IR.RepInt, pI)] (IR.CVar pI)
          (IR.CJump j [IR.CDouble 2.5])
      badIntToDouble =
        IR.CJoin IR.JoinPure j [(IR.RepDouble, pF)] (IR.CVar pF)
          (IR.CJump j [IR.CInt 7])
      badLamToInt =
        IR.CJoin IR.JoinPure j [(IR.RepInt, pI)] (IR.CVar pI)
          (IR.CJump j [IR.CLam pP IR.RepPtr (IR.CVar pP)])
      badVarRepSwap =
        IR.CJoin IR.JoinPure j [(IR.RepInt, pI)] (IR.CVar pI)
          (IR.CJump j [IR.CVar pF])
  check "CoreLint rejects CDouble -> RepInt" True
    (case Core.coreLint badDoubleToInt of { Left _ -> True; Right () -> False })
  check "CoreLint rejects CInt -> RepDouble" True
    (case Core.coreLint badIntToDouble of { Left _ -> True; Right () -> False })
  check "CoreLint rejects CLam -> RepInt" True
    (case Core.coreLint badLamToInt of { Left _ -> True; Right () -> False })
  check "CoreLintWithReps rejects RepDouble var -> RepInt jump slot" True
    (case Core.coreLintWithReps (IM.singleton 402 IR.RepDouble) badVarRepSwap of { Left _ -> True; Right () -> False })

wrapperIdsAndOptimizeRemapChecks :: IO ()
wrapperIdsAndOptimizeRemapChecks = do
  let cs = M.fromList H.v_compareString
        [ ("StrictPair", (70, 2))
        , ("NewInt", (71, 1))
        , ("FakePair", (72, 2))
        , ("OnlyLeft", (73, 1))
        , ("OnlyRight", (74, 1))
        , ("AltUnary", (75, 1))
        ]
      facts = CF.fromFrontendMetadata cs
        [ ("StrictPair", [True, False], "Mod:$strict$StrictPair") ]
        [ ("NewIntTy", "NewInt", "Mod:$newtype$NewInt")
        , ("OnlyLeftTy", "OnlyLeft", "Mod:$newtype$OnlyLeft")
        , ("ConflictTy", "NewInt", "Mod:$newtype$ConflictKey")
        ]
  check "exact wrapper lookup matches .mlfci strict wrapper" True
    (case CF.lookupWrapper facts "Mod:$strict$StrictPair" of
       Just (c, [True, False]) -> H.unpack c == "StrictPair"
       _ -> False)
  check "Step 3B-1a: newtype wrapper is cleanly separated from strictWrappers" True
    (case CF.lookupWrapper facts "Mod:$newtype$NewInt" of { Nothing -> True; Just _ -> False })
  check "Step 3B-1a: exact lookupNewtypeWrapper matches .mlfci newtype wrapper" True
    (case CF.lookupNewtypeWrapper facts "Mod:$newtype$NewInt" of
       Just c -> H.unpack c == "NewInt"
       Nothing -> False)
  check "Step 3B-1a: isNewtypeCtor recognizes validated newtype and excludes strict/ordinary ctors" True
    (CF.isNewtypeCtor facts "NewInt"
      && not (CF.isNewtypeCtor facts "StrictPair")
      && not (CF.isFieldStrict facts "NewInt" 0))
  let merged = CF.mergeFacts cs facts (M.fromList H.v_compareString [("NewInt", [True]), ("FakePair", [True, False])])
  check "Step 3B-1a: mergeFacts keeps erased newtype out of strictBits while strengthening ordinary ctors" True
    (not (CF.isFieldStrict merged "NewInt" 0)
      && CF.isNewtypeCtor merged "NewInt"
      && CF.isFieldStrict merged "FakePair" 0)
  let factsOther = CF.fromFrontendMetadata cs
        [ ("StrictPair", [True, False], "Mod:$strict$StrictPair") ]
        [ ("NewIntTy", "NewInt", "Mod:$newtype$NewInt")
        , ("OnlyRightTy", "OnlyRight", "Mod:$newtype$OnlyRight")
        , ("ConflictTy", "AltUnary", "Mod:$newtype$ConflictKey")
        ]
      inter = CF.intersectFacts facts factsOther
  check "Step 3B-1a: intersectFacts retains shared unary newtype, drops one-sided unary rows, same-key different-target, and both-missing" True
    (CF.isNewtypeCtor inter "NewInt"
      && (case CF.lookupNewtypeWrapper inter "Mod:$newtype$NewInt" of { Just c -> H.unpack c == "NewInt"; Nothing -> False })
      && not (CF.isNewtypeCtor inter "OnlyLeft")
      && not (CF.isNewtypeCtor inter "OnlyRight")
      && (case CF.lookupNewtypeWrapper inter "Mod:$newtype$OnlyLeft" of { Nothing -> True; Just _ -> False })
      && (case CF.lookupNewtypeWrapper inter "Mod:$newtype$OnlyRight" of { Nothing -> True; Just _ -> False })
      && (case CF.lookupNewtypeWrapper inter "Mod:$newtype$ConflictKey" of { Nothing -> True; Just _ -> False })
      && not (CF.isNewtypeCtor inter "MissingCtor")
      && (case CF.lookupNewtypeWrapper inter "Mod:$newtype$MissingKey" of { Nothing -> True; Just _ -> False }))
  check "zero $strict$ string-prefix heuristic: unlisted $strict$ name rejected" True
    (case CF.lookupWrapper facts "Mod:$strict$FakePair" of { Nothing -> True; Just _ -> False })

  -- Optimize.optimizeCheckedWithOrigins bit-equivalence + copyInt remapping of BOTH ScalarHint & wrapperIds.
  let wName = name 500 "wStrict"
      fnName = name 501 "mkPair"
      dParam = name 502 "dVal"
      iParam = name 503 "iVal"
      tyDbl = T.XCon "Double" []
      tyInt = T.XCon "Int" []
      tyPair = T.XCon "StrictPair" []
      xTerm =
        T.XLet wName
          (T.XAbs dParam tyDbl (T.XAbs iParam tyInt
             (T.XApp (T.XApp (T.XPrimitive T.PSeq []) (T.XVarTerm dParam))
               (T.XApp (T.XApp (T.XConstructor "StrictPair" []) (T.XVarTerm dParam)) (T.XVarTerm iParam)))))
          (T.XLet fnName
            (T.XAbs (name 504 "x") tyDbl (T.XAbs (name 505 "y") tyInt
               (T.XApp (T.XApp (T.XVarTerm wName) (T.XVarTerm (name 504 "x"))) (T.XVarTerm (name 505 "y")))))
            (T.XVarTerm fnName))
      erased = X.erase xTerm
      optPlain = O.optimizeChecked erased
      (optTracked, origins) = O.optimizeCheckedWithOrigins erased
      trackedSubset = IS.fromList [500, 504]
      (optFiltered, filteredOrigins) = O.optimizeCheckedWithTrackedOrigins trackedSubset erased
  check "optimizeCheckedWithOrigins produces bit-identical CoreExpr to optimizeChecked" True
    (X.equalErased optPlain optTracked)
  check "optimizeCheckedWithTrackedOrigins produces bit-identical CoreExpr to optimizeChecked" True
    (X.equalErased optPlain optFiltered)
  check "optimizeCheckedWithTrackedOrigins tracks only requested IDs" True
    (IM.size filteredOrigins <= IS.size trackedSubset &&
     all (\origId -> IS.member origId trackedSubset) (IM.elems filteredOrigins))
  let cgFacts =
        Library.buildLibraryCodegenFacts cs [] xTerm
          [ ("StrictPair", [True, False], "Mod:$strict$StrictPair") ]
          []
          IM.empty
          []
          [ ("Mod:$strict$StrictPair", 500) ]
          origins
      cgFactsFiltered =
        Library.buildLibraryCodegenFacts cs [] xTerm
          [ ("StrictPair", [True, False], "Mod:$strict$StrictPair") ]
          []
          IM.empty
          []
          [ ("Mod:$strict$StrictPair", 500) ]
          filteredOrigins
      -- Verify remapped ScalarHint preserved HintDouble on the post-copyInt binder of x (504).
      hasDoubleHint =
        any (\(_, h) -> SH.eqScalarHint h SH.HintDouble) (IM.toList (WW.cgfScalarHints cgFacts))
      hasDoubleHintFiltered =
        any (\(_, h) -> SH.eqScalarHint h SH.HintDouble) (IM.toList (WW.cgfScalarHints cgFactsFiltered))
  check "buildLibraryCodegenFacts preserves remapped Double ScalarHint through copyInt" True hasDoubleHint
  check "filtered origins preserve remapped Double ScalarHint through copyInt" True hasDoubleHintFiltered
  check "buildLibraryCodegenFacts preserves validated ConstructorFieldFacts" True
    (CF.isFieldStrict (WW.cgfConstructorFacts cgFacts) "StrictPair" 0)

workerWrapperAndCoreDemandChecks :: IO ()
workerWrapperAndCoreDemandChecks = do
  let cs = M.fromList H.v_compareString
        [ ("StrictPair", (70, 2))
        , ("Pair", (71, 2))
        , ("Nothing", (72, 0))
        , ("Just", (73, 1))
        ]
      families = Codegen.familyExhaustiveness [["StrictPair"], ["Pair"], ["Nothing", "Just"]]
      fn = name 600 "worker"
      idFn = name 601 "idFn"
      wStrict = name 602 "wStrict"
      p = name 603 "p"
      a = name 604 "a"
      b = name 605 "b"
      q = name 606 "q"
      j = name 607 "joinRet"
      jx = name 608 "jx"
      -- Strict wrapper map (exact binder ID 602 -> StrictPair [True, False]).
      wrappers = IM.singleton 602 ("StrictPair", [True, False])
      ctorFacts = CF.fromFrontendMetadata cs [("StrictPair", [True, False], "Mod:$strict$StrictPair")] []
      -- Core body using CJoin + CJump + saturated wrapperIds call!
      coreBody =
        IR.CJoin IR.JoinPure j [(IR.RepPtr, jx)]
          (IR.mkApp (IR.CVar wStrict) [IR.CVar jx, IR.CVar q])
          (IR.CCase (IR.CVar p) Nothing IR.RepPtr
             [ IR.CoreAlt (T.XConstructorPattern "Pair" [Just a, Just b])
                 (IR.CJump j [IR.CVar a])
             ])
      prog =
        letPtr fn (lam p (lam q coreBody))
          (letPtr idFn (lam a (IR.CVar a)) (IR.CVar fn))
      fs = A.analyzeWithDirect (IS.singleton 602) IS.empty families IM.empty prog
      cgFacts = WW.CodegenFacts ctorFacts wrappers (IM.singleton 604 SH.HintDouble)
      -- 1. Private worker gets ProdUnpack + ReturnProd2 via saturated wrapperIds + Core CJoin!
      privPlan =
        WW.planWorkerWrapperWithFacts cgFacts cs families IM.empty
          IS.empty (IS.singleton 602) IS.empty IS.empty fs prog
  case WW.lookupWorkerSpec privPlan fn of
    Nothing -> fail "expected WorkerSpec for private worker"
    Just spec -> do
      check "private worker isUnboxedWorker" True (WW.isUnboxedWorker spec)
      check "private worker hasCprReturn across CJoin + wrapperIds" True (WW.hasCprReturn spec)
      check "private worker wsHasCoreBody" True (WW.wsHasCoreBody spec)
      check "private worker ReturnProd2 LLVM type" "{ ptr, ptr }" (H.unpack (WW.cprLlvmType (WW.wsReturn spec)))

  -- 2. Public exported ABI v9 worker WITHOUT internal calls keeps boxed params
  -- (zero unnecessary wrapper overhead), preserves direct export order, and allows
  -- on-demand case-driven CPR via private @mlf.result.<id>.
  let isBoxedParam pl =
        case pl of
          WW.ParamBoxedLazy _ _ -> True
          WW.ParamBoxedStrict _ _ -> True
          _ -> False
      pubPlan =
        WW.planWorkerWrapperWithFacts cgFacts cs families IM.empty
          IS.empty (IS.singleton 602) IS.empty (IS.singleton 600) fs prog
  case WW.lookupWorkerSpec pubPlan fn of
    Nothing -> fail "expected WorkerSpec for public exported worker"
    Just spec -> do
      check "ABI v9 public export (no internal call) wsIsPublicExport" True (WW.wsIsPublicExport spec)
      check "ABI v9 public export (no internal call) keeps boxed params" True (all isBoxedParam (WW.wsParams spec))
      check "ABI v9 public export (no internal call) allows on-demand CPR" True (WW.hasCprReturn spec)
      check "ABI v9 public export (no internal call) ReturnProd2 LLVM type" "{ ptr, ptr }"
        (H.unpack (WW.cprLlvmType (WW.wsReturn spec)))
      check "ABI v9 direct export strict order preserves [0]" [0]
        (WW.planDirectExportOrder pubPlan fn (M.get O.compareName fn fs))

  -- 2b. Public exported ABI v9 worker WITH an internal saturated call site gets
  -- BOTH wsIsPublicExport == True (public @_w_ wrapper stays boxed) AND private
  -- $w param unboxing + CPR plan!
  let caller = name 609 "internalCaller"
      progWithInternalCall =
        letPtr fn (lam p (lam q coreBody))
          (letPtr caller
            (lam a (app (app (IR.CVar fn) (IR.CVar a)) (IR.CInt 1)))
            (IR.CVar fn))
      fsInternal = A.analyzeWithDirect (IS.singleton 602) IS.empty families IM.empty progWithInternalCall
      pubInternalPlan =
        WW.planWorkerWrapperWithFacts cgFacts cs families IM.empty
          IS.empty (IS.singleton 602) IS.empty (IS.singleton 600) fsInternal progWithInternalCall
  case WW.lookupWorkerSpec pubInternalPlan fn of
    Nothing -> fail "expected WorkerSpec for internally-called public export"
    Just spec -> do
      check "internally-called public export wsIsPublicExport" True (WW.wsIsPublicExport spec)
      check "internally-called public export isUnboxedWorker" True (WW.isUnboxedWorker spec)
      check "internally-called public export unboxes Pair param" False (all isBoxedParam (WW.wsParams spec))
      check "internally-called public export hasCprReturn" True (WW.hasCprReturn spec)
      check "internally-called public export direct order preserves [0]" [0]
        (WW.planDirectExportOrder pubInternalPlan fn (M.get O.compareName fn fsInternal))

  -- 3. Kernel protection: worker in kernelIds stays untouched (boxed).
  let kernPlan =
        WW.planWorkerWrapperWithFacts cgFacts cs families IM.empty
          IS.empty (IS.singleton 602) (IS.singleton 600) IS.empty fs prog
  case WW.lookupWorkerSpec kernPlan fn of
    Nothing -> fail "expected WorkerSpec for kernel worker"
    Just spec ->
      check "kernel worker stays boxed" False (WW.isUnboxedWorker spec)

  -- 4. Static data fast-skip MUST NOT misclassify \a -> a as Abs!
  case WW.lookupWorkerSpec privPlan idFn of
    Nothing -> fail "expected WorkerSpec for idFn"
    Just spec ->
      check "\\a -> a stays HeadStrict (not misclassified by isStaticDataCore)"
        ["HeadStrict"] (map showArgDemand (D.wdArgs (WW.wsDemand spec)))

  -- 5. Saturated wrapperIds matchers on CoreExpr.
  check "matchStrictWrapperCore matches saturated wrapperIds call" True
    (case WW.matchStrictWrapperCore wrappers (IR.mkApp (IR.CVar wStrict) [IR.CVar a, IR.CVar q]) of
       Just sc -> H.unpack (WW.sccConstructor sc) == "StrictPair" && WW.sccStrictBits sc == [True, False]
       Nothing -> False)
  check "matchStrictWrapperCore rejects unsaturated wrapper call" True
    (case WW.matchStrictWrapperCore wrappers (IR.CApp (IR.CVar wStrict) (IR.CVar a)) of
       Nothing -> True
       Just _ -> False)
  check "matchStrictWrapper matches saturated wrapperIds call" True
    (case WW.matchStrictWrapper wrappers (app (app (IR.CVar wStrict) (IR.CVar a)) (IR.CVar q)) of
       Just sc -> H.unpack (WW.sccConstructor sc) == "StrictPair"
       Nothing -> False)

  -- 6. Bug A regression: D2 !Double !Double ProdUnpack with HintDouble lowers
  -- FStrict fields to [IR.RepDouble, IR.RepDouble], while polymorphic/non-Double
  -- fields stay IR.RepPtr.
  let csD2 = M.fromList H.v_compareString [("D2", (80, 2))]
      famD2 = Codegen.familyExhaustiveness [["D2"]]
      fnD2 = name 700 "stepD2"
      pD2 = name 701 "acc"
      f0 = name 702 "d0"
      f1 = name 703 "d1"
      d2Facts = CF.fromFrontendMetadata csD2 [("D2", [True, True], "Mod:$strict$D2")] []
      d2Body =
        IR.CCase (IR.CVar pD2) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "D2" [Just f0, Just f1])
              (ctorApp "D2"
                [ prim T.PAddDouble [IR.CVar f0, IR.CDouble 1.0]
                , prim T.PAddDouble [IR.CVar f1, IR.CDouble 2.0]
                ])
          ]
      d2Prog = letPtr fnD2 (lam pD2 d2Body) (IR.CVar fnD2)
      fsD2 = A.analyzeWithDirect IS.empty IS.empty famD2 IM.empty d2Prog
      hintsBothDouble = IM.fromList [(702, SH.HintDouble), (703, SH.HintDouble)]
      d2PlanDouble =
        WW.planWorkerWrapperWithFacts (WW.CodegenFacts d2Facts IM.empty hintsBothDouble)
          csD2 famD2 IM.empty IS.empty IS.empty IS.empty IS.empty fsD2 d2Prog
      d2PlanPoly =
        WW.planWorkerWrapperWithFacts (WW.CodegenFacts d2Facts IM.empty IM.empty)
          csD2 famD2 IM.empty IS.empty IS.empty IS.empty IS.empty fsD2 d2Prog
      d2ParamReps plan =
        case WW.lookupWorkerSpec plan fnD2 of
          Just spec ->
            case WW.wsParams spec of
              [WW.ParamUnboxedProd _ _ _ flds] -> map (\(_, _, r) -> H.unpack (Core.coreRepLlvmType r)) flds
              _ -> []
          Nothing -> []
      d2PolyBody =
        IR.CCase (IR.CVar pD2) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "D2" [Just f0, Just f1])
              (ctorApp "D2" [IR.CVar f1, IR.CVar f0])
          ]
      d2PolyProg = letPtr fnD2 (lam pD2 d2PolyBody) (IR.CVar fnD2)
      fsD2Poly = A.analyzeWithDirect IS.empty IS.empty famD2 IM.empty d2PolyProg
      d2PlanStrictPoly =
        WW.planWorkerWrapperWithFacts (WW.CodegenFacts d2Facts IM.empty IM.empty)
          csD2 famD2 IM.empty IS.empty IS.empty IS.empty IS.empty fsD2Poly d2PolyProg
  check "Bug A: D2 !Double !Double ProdUnpack unboxes both FStrict fields to RepDouble"
    ["double", "double"] (d2ParamReps d2PlanDouble)
  check "Bug A: D2 with PAddDouble infers RepDouble even without pre-erasure hints"
    ["double", "double"] (d2ParamReps d2PlanPoly)
  check "Bug A: polymorphic D2 !a !b without HintDouble stays RepPtr"
    ["ptr", "ptr"] (d2ParamReps d2PlanStrictPoly)

m25bTypedRepAndPolymorphicSoundnessChecks :: IO ()
m25bTypedRepAndPolymorphicSoundnessChecks = do
  let showRep r = H.unpack (Core.coreRepLlvmType r)
      tyInt = T.XCon "Int" []
      tyDbl = T.XCon "Double" []
      tyBool = T.XCon "Bool" []
      tvA = T.XTyVar 1
      tyA = T.XVar tvA
      tyBoundedPoly = T.XForall tvA tyInt (T.XArrow tyA tyA)
      tyHigherOrder = T.XArrow (T.XArrow tyA tyA) tyInt
      tyParamInt = T.XCon "Int" [tyInt]
      tyMaybeInt = T.XCon "Maybe" [tyInt]

  -- 1. Polymorphic boundary guard on X.typeToRep (RFC §3.1 & §4.2).
  check "M2.5b typeToRep: Int -> i64" "i64" (showRep (X.typeToRep tyInt))
  check "M2.5b typeToRep: Double -> double" "double" (showRep (X.typeToRep tyDbl))
  check "M2.5b typeToRep: Bool -> i1" "i1" (showRep (X.typeToRep tyBool))
  check "M2.5b typeToRep: XVar -> ptr" "ptr" (showRep (X.typeToRep tyA))
  check "M2.5b typeToRep: bounded forall (a >= Int). a -> a -> ptr" "ptr" (showRep (X.typeToRep tyBoundedPoly))
  check "M2.5b typeToRep: higher-order (a -> a) -> Int -> ptr" "ptr" (showRep (X.typeToRep tyHigherOrder))
  check "M2.5b typeToRep: XBot -> ptr" "ptr" (showRep (X.typeToRep T.XBot))
  check "M2.5b typeToRep: XBotKind -> ptr" "ptr" (showRep (X.typeToRep (T.XBotKind T.Star)))
  check "M2.5b typeToRep: XApply -> ptr" "ptr" (showRep (X.typeToRep (T.XApply tyA tyInt)))
  check "M2.5b typeToRep: parameterized XCon Int [Int] -> ptr" "ptr" (showRep (X.typeToRep tyParamInt))
  check "M2.5b typeToRep: XCon Maybe [Int] -> ptr" "ptr" (showRep (X.typeToRep tyMaybeInt))

  -- 2. Bounded polymorphism XTypeAbs a Int (\x :: a -> x) MUST NOT specialize x to RepInt.
  let pBound = name 900 "xBound"
      pHo = name 901 "fHo"
      pMono = name 902 "nMono"
      boundedTerm = T.XTypeAbs tvA tyInt (T.XAbs pBound tyA (T.XVarTerm pBound))
      hoTerm = T.XAbs pHo (T.XArrow tyA tyA) (T.XAbs pMono tyInt (T.XVarTerm pMono))
      projTerm = T.XProjection [(name 903 "p0", tvA, Nothing)] (name 903 "p0")
      lamReps expr = map (\(_, r) -> showRep r) (fst (IR.lambdasWithRep expr))
  check "M2.5b eraseWithRep: bounded forall param stays ptr" ["ptr"] (lamReps (X.erase boundedTerm))
  check "M2.5b eraseWithRep: higher-order param ptr, mono Int param i64" ["ptr", "i64"] (lamReps (X.erase hoTerm))
  check "M2.5b eraseWithRep: XProjection params stay ptr" ["ptr"] (lamReps (X.erase projTerm))

  -- 3. eraseImportedTemplate propagates caller-supplied global RuntimeRep env.
  let gDbl = name 904 "globalDbl"
      locY = name 905 "localY"
      tplTerm = T.XLet locY (T.XVarTerm gDbl) (T.XVarTerm locY)
      erasedTpl = X.eraseImportedTemplate (M.singleton gDbl IR.RepDouble) tplTerm
      erasedNoEnv = X.erase tplTerm
      letRep expr = case expr of { IR.CLet _ r _ _ -> showRep r; _ -> "none" }
  check "M2.5b eraseImportedTemplate inherits RepDouble from env" "double" (letRep erasedTpl)
  check "M2.5b erase without env keeps unmapped global as ptr" "ptr" (letRep erasedNoEnv)

  -- 4. Lazy leading XDefaultPattern (panic) vs strict PSeq (panic) 1 equivalence.
  let panicTerm = T.XApp (T.XPrimitive T.PPanic [tyInt]) (T.XStringTerm "boom")
      lazyDefTerm = T.XCase panicTerm tyInt [T.XAlternative (T.XDefaultPattern Nothing) (T.XIntTerm 42)]
      lazyBindTerm = T.XCase panicTerm tyInt [T.XAlternative (T.XDefaultPattern (Just (name 906 "u"))) (T.XIntTerm 42)]
      strictSeqTerm = T.XApp (T.XApp (T.XPrimitive T.PSeq [tyInt, tyInt]) panicTerm) (T.XIntTerm 1)
      lazyDefCore = X.erase lazyDefTerm
      lazyBindCore = X.erase lazyBindTerm
      strictSeqCore = X.erase strictSeqTerm
      dataEnv = case Data.validateDeclarations [] of { Right e -> e; Left err -> error (H.unpack err) }
      evalInt expr =
        case Runtime.evaluate dataEnv (Runtime.REnv M.empty) expr of
          Right (Runtime.RInteger n) -> "Right " ++ show n
          Right _ -> "Left non-int"
          Left err -> "Left " ++ H.unpack err
  check "M2.5b lazy leading XDefaultPattern Nothing returns 42 without forcing panic"
    "Right 42" (evalInt lazyDefCore)
  check "M2.5b lazy leading XDefaultPattern (Just u) returns 42 without forcing panic"
    "Right 42" (evalInt lazyBindCore)
  check "M2.5b PSeq (panic) 1 lowers to isSeqCore" True (case IR.isSeqCore strictSeqCore of { Just _ -> True; Nothing -> False })
  check "M2.5b PSeq (panic) 1 forces panic in interpreter" True (isInfixOf "Left " (evalInt strictSeqCore))
  check "M2.5b CoreLint rejects CBool -> RepInt" True
    (case Core.coreLint (IR.CJoin IR.JoinPure (name 907 "jb") [(IR.RepInt, name 908 "xi")] (IR.CVar (name 908 "xi")) (IR.CJump (name 907 "jb") [IR.CBool True])) of
       Left _ -> True
       Right () -> False)

  -- 5. ConTable + D2 !Double !Double unboxing purely from ConTable (even without PAddDouble),
  --    AND negative control: lazy Double field stays boxed ptr!
  let declD2 = T.DataDecl "D2" [] [T.ConstructorDecl "D2" [T.Applied "Double" [], T.Applied "Double" []]]
      declLazyD2 = T.DataDecl "LazyD2" [] [T.ConstructorDecl "LazyD2" [T.Applied "Double" [], T.Applied "Double" []]]
      declPolyD2 = T.DataDecl "PolyD2" ["a", "b"] [T.ConstructorDecl "PolyD2" [T.Parameter "a", T.Parameter "b"]]
      csCon = M.fromList H.v_compareString [("D2", (80, 2)), ("LazyD2", (81, 2)), ("PolyD2", (82, 2))]
      famCon = Codegen.familyExhaustiveness [["D2"], ["LazyD2"], ["PolyD2"]]
      factsCon = CF.fromDeclarations [declD2, declLazyD2, declPolyD2] csCon [("D2", [True, True], "Mod:$strict$D2")] []
  check "M2.5b ConTable: D2 field 0 rep is double" "double" (showRep (CF.fieldRep factsCon "D2" 0))
  check "M2.5b ConTable: D2 field 1 rep is double" "double" (showRep (CF.fieldRep factsCon "D2" 1))
  check "M2.5b ConTable: PolyD2 field 0 rep is ptr" "ptr" (showRep (CF.fieldRep factsCon "PolyD2" 0))

  -- Swap-only D2 !Double !Double body (NO PAddDouble!) -> unboxes both fields purely via ConTable!
  let fnSwap = name 910 "swapD2"
      pAcc = name 911 "acc"
      fa = name 912 "a"
      fb = name 913 "b"
      swapD2Prog =
        letPtr fnSwap
          (lam pAcc
            (IR.CCase (IR.CVar pAcc) Nothing IR.RepPtr
              [IR.CoreAlt (T.XConstructorPattern "D2" [Just fa, Just fb]) (ctorApp "D2" [IR.CVar fb, IR.CVar fa])]))
          (IR.CVar fnSwap)
      fsSwap = A.analyzeWithDirect IS.empty IS.empty famCon IM.empty swapD2Prog
      planSwapD2 =
        WW.planWorkerWrapperWithFacts (WW.CodegenFacts factsCon IM.empty IM.empty)
          csCon famCon IM.empty IS.empty IS.empty IS.empty IS.empty fsSwap swapD2Prog
      swapLazyProg =
        letPtr fnSwap
          (lam pAcc
            (IR.CCase (IR.CVar pAcc) Nothing IR.RepPtr
              [IR.CoreAlt (T.XConstructorPattern "LazyD2" [Just fa, Just fb]) (ctorApp "LazyD2" [IR.CVar fb, IR.CVar fa])]))
          (IR.CVar fnSwap)
      fsSwapLazy = A.analyzeWithDirect IS.empty IS.empty famCon IM.empty swapLazyProg
      planSwapLazy =
        WW.planWorkerWrapperWithFacts (WW.CodegenFacts factsCon IM.empty IM.empty)
          csCon famCon IM.empty IS.empty IS.empty IS.empty IS.empty fsSwapLazy swapLazyProg
      paramRepsOf plan =
        case WW.lookupWorkerSpec plan fnSwap of
          Just spec ->
            case WW.wsParams spec of
              [WW.ParamUnboxedProd _ _ _ flds] -> map (\(_, _, r) -> showRep r) flds
              _ -> []
          Nothing -> []
  check "M2.5b ConTable: D2 !Double !Double unboxes both fields purely from ConTable (zero PAddDouble)"
    ["double", "double"] (paramRepsOf planSwapD2)
  check "M2.5b negative control: lazy LazyD2 Double Double stays boxed ptr (preserves laziness)"
    ["ptr", "ptr"] (paramRepsOf planSwapLazy)

  -- 6. Codegen CJoin physical rep guard: RepBool join param MUST NOT emit broken `phi i1`,
  --    and lazy RepDouble join param stays `phi ptr` (preserving laziness).
  --    Use two jump sites so simplifyCore keeps the join block and emits real PHI nodes.
  let jBool = name 920 "jBool"
      pb = name 921 "flag"
      pdLazy = name 922 "lazyD"
      pCond = name 925 "cond"
      joinBoolLazyProg =
        lam pCond
          (IR.CJoin IR.JoinPure jBool [(IR.RepBool, pb), (IR.RepDouble, pdLazy)]
            (prim T.PIfThenElse [IR.CVar pb, IR.CVar pdLazy, IR.CDouble 1.0])
            (prim T.PIfThenElse
              [ IR.CVar pCond
              , IR.CJump jBool [IR.CBool False, prim T.PPanic [IR.CString "lazy1"]]
              , IR.CJump jBool [IR.CBool False, prim T.PPanic [IR.CString "lazy2"]]
              ]))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty M.empty M.empty joinBoolLazyProg of
    Left err -> error ("M2.5b CJoin RepBool/lazy RepDouble codegen failed: " ++ H.unpack err)
    Right (_, irLines) -> do
      let irText = concatMap (\l -> H.unpack l ++ "\n") irLines
      check "M2.5b CJoin RepBool/lazy emits phi ptr (join not simplified away)" True (isInfixOf "phi ptr " irText)
      check "M2.5b CJoin RepBool never emits invalid phi i1" False (isInfixOf "phi i1 " irText)
      check "M2.5b CJoin lazy RepDouble never forces via phi double" False (isInfixOf "phi double " irText)

  -- Positive control: strict RepDouble join param with 2 jump sites DOES emit unboxed `phi double`.
  let jDbl = name 923 "jDbl"
      pdStrict = name 924 "strictD"
      joinStrictDblProg =
        lam pCond
          (IR.CJoin IR.JoinPure jDbl [(IR.RepDouble, pdStrict)]
            (prim T.PAddDouble [IR.CVar pdStrict, IR.CDouble 1.0])
            (prim T.PIfThenElse
              [ IR.CVar pCond
              , IR.CJump jDbl [IR.CDouble 2.5]
              , IR.CJump jDbl [IR.CDouble 3.5]
              ]))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty M.empty M.empty joinStrictDblProg of
    Left err -> error ("M2.5b CJoin strict RepDouble codegen failed: " ++ H.unpack err)
    Right (_, irLines) -> do
      let irText = concatMap (\l -> H.unpack l ++ "\n") irLines
      check "M2.5b CJoin strict RepDouble emits unboxed phi double" True (isInfixOf "phi double " irText)

  -- 7. ConstructorFacts.intersectFacts symmetry on disagreeing field reps.
  let declD2Alt = T.DataDecl "D2" [] [T.ConstructorDecl "D2" [T.Applied "Double" [], T.Applied "Int" []]]
      factsConAlt = CF.fromDeclarations [declD2Alt] csCon [("D2", [True, False], "Mod:$strict$D2")] []
      interLR = CF.intersectFacts factsCon factsConAlt
      interRL = CF.intersectFacts factsConAlt factsCon
  check "M2.5b v2 intersectFacts symmetry: field 0 stays double (L∩R)" "double" (showRep (CF.fieldRep interLR "D2" 0))
  check "M2.5b v2 intersectFacts symmetry: field 0 stays double (R∩L)" "double" (showRep (CF.fieldRep interRL "D2" 0))
  check "M2.5b v2 intersectFacts symmetry: disagreeing field 1 falls back to ptr (L∩R)" "ptr" (showRep (CF.fieldRep interLR "D2" 1))
  check "M2.5b v2 intersectFacts symmetry: disagreeing field 1 falls back to ptr (R∩L)" "ptr" (showRep (CF.fieldRep interRL "D2" 1))

  -- 8. v3 P1 #3: N = 32,768 nested mkSeqCore RepInt chain runs in O(N) time and O(1) stack
  --    through both SH.exprHint and WW.planWorkerWrapperWithFacts (private unlocked CprTop worker),
  --    and CJump inside mkSeqCore RepInt preserves ExitNoReturn (ignoring RepInt fallback).
  let buildSeqChain :: H.Int -> IR.CoreExpr -> IR.CoreExpr
      buildSeqChain 0 acc = acc
      buildSeqChain k acc =
        let next = IR.mkSeqCore IR.RepInt (IR.CVar (name (40000 + k) "u")) acc
         in next `seq` buildSeqChain (k - 1) next
      seqChain32k = buildSeqChain 32768 (IR.CInt 0)
      seqFn = name 991 "seqWorker32k"
      seqArg = name 992 "u0"
      seqProg = letPtr seqFn (IR.CLam seqArg IR.RepPtr seqChain32k) (IR.CVar seqFn)
      fsSeq = A.analyzeWithDirect IS.empty IS.empty M.empty IM.empty seqProg
      planSeq =
        WW.planWorkerWrapperWithFacts WW.emptyCodegenFacts M.empty M.empty IM.empty
          IS.empty IS.empty IS.empty IS.empty fsSeq seqProg
      csImm = M.fromList H.v_compareString [("N", (0, 0)), ("S", (1, 1))]
      famImm = Codegen.familyExhaustiveness [["N", "S"]]
      jNoRet = name 993 "jNoRet"
      cjumpSeqExpr =
        IR.CJoin IR.JoinPure jNoRet [] (IR.CCon "N")
          (IR.mkSeqCore IR.RepInt (IR.CInt 1) (IR.CJump jNoRet []))
  check "M2.5b v3 P1 #3 SH.exprHint 32k mkSeqCore RepInt chain returns HintInt in O(N)/O(1)-stack"
    "Just HintInt" (showHint (SH.exprHint M.empty M.empty IM.empty seqChain32k))
  case WW.lookupWorkerSpec planSeq seqFn of
    Nothing -> fail "M2.5b v3 P1 #3 expected WorkerSpec for 32k seqWorker"
    Just spec ->
      check "M2.5b v3 P1 #3 WW.planWorkerWrapperWithFacts 32k CprTop worker stays ReturnBoxed in O(N)"
        True (case WW.wsReturn spec of { WW.ReturnBoxed -> True; _ -> False })
  check "M2.5b v3 P1 #3 CJump inside mkSeqCore RepInt preserves ExitNoReturn (CJoin keeps HintImmCtor)"
    "Just HintImmCtor" (showHint (SH.exprHint csImm famImm IM.empty cjumpSeqExpr))

  -- 9. v5 P1: N = 2,048 nested if/let + N = 4,096 horizontal RepPtr let-chain regressions on SH.inferErasedHints / SH.exprHint.
  --    (a) Vertical nested if/let (body = g xk xk): bounded by rhsFuel = 32 to <= 33N linear work and O(1) stack -> size == 1 (only z).
  --    (b) Vertical nested if/let (body = xk, F0 = z + 1): rhsFuel = 32 bounds nested RHS recursion to <= 32 levels -> size == 34 (z + x_1..x_33).
  --    (c) Horizontal RepPtr let-chain L inside `let r = if p 0 then L else z in g r + r`: eager `seq nextHints` prevents thunk chain -> O(1) stack, exprHint L == Nothing, size == 1.
  let pName = name 994 "p"
      gName = name 995 "g"
      zName = name 996 "z"
      rName = name 997 "r"
      buildNestedIfLet :: H.Int -> IR.CoreExpr -> (T.XName -> IR.CoreExpr) -> IR.CoreExpr
      buildNestedIfLet total f0 mkBody = go 1 f0
        where
          go k acc
            | k > total = acc
            | otherwise =
                let xk = name (80000 + k) "x"
                    rhs = prim T.PIfThenElse [app (IR.CVar pName) (IR.CInt k), acc, IR.CVar zName]
                    next = letPtr xk rhs (mkBody xk)
                 in next `seq` go (k + 1) next
      buildHorizChain :: H.Int -> IR.CoreExpr
      buildHorizChain total =
        let tailExpr =
              let xLast = name (90000 + total) "hx"
               in prim T.PIfThenElse
                    [ app (IR.CVar pName) (IR.CInt (total + 1))
                    , IR.CVar xLast
                    , app (IR.CVar gName) (IR.CVar xLast)
                    ]
            go k acc
              | k <= 0 = acc
              | otherwise =
                  let xk = name (90000 + k) "hx"
                      prev = if k == 1 then IR.CVar zName else IR.CVar (name (90000 + k - 1) "hx")
                      rhs = prim T.PIfThenElse [app (IR.CVar pName) (IR.CInt k), prev, app (IR.CVar gName) prev]
                      next = letPtr xk rhs acc
                   in next `seq` go (k - 1) next
         in go total tailExpr
      nestedUnforcedProg =
        IR.CLam pName IR.RepPtr
          (IR.CLam gName IR.RepPtr
            (IR.CLam zName IR.RepInt
              (buildNestedIfLet 2048
                (app (app (IR.CVar gName) (IR.CVar zName)) (IR.CVar zName))
                (\xk -> app (app (IR.CVar gName) (IR.CVar xk)) (IR.CVar xk)))))
      nestedForcedProg =
        IR.CLam pName IR.RepPtr
          (IR.CLam gName IR.RepPtr
            (IR.CLam zName IR.RepInt
              (buildNestedIfLet 2048 (prim T.PAddInt [IR.CVar zName, IR.CInt 1]) IR.CVar)))
      horizChainL = buildHorizChain 4096
      horizProg =
        IR.CLam pName IR.RepPtr
          (IR.CLam gName IR.RepPtr
            (IR.CLam zName IR.RepInt
              (letPtr rName
                (prim T.PIfThenElse [app (IR.CVar pName) (IR.CInt 0), horizChainL, IR.CVar zName])
                (prim T.PAddInt [app (IR.CVar gName) (IR.CVar rName), IR.CVar rName]))))
      nestedUnforcedHints = SH.inferErasedHints M.empty M.empty IM.empty nestedUnforcedProg
      nestedForcedHints = SH.inferErasedHints M.empty M.empty IM.empty nestedForcedProg
      horizHints = SH.inferErasedHints M.empty M.empty IM.empty horizProg
  check "M2.5b v5 P1 nested if/let N=2048 (body=g xk xk) bounded <=33N infers only z"
    1 (IM.size nestedUnforcedHints)
  check "M2.5b v5 P1 nested if/let N=2048 (body=xk, F0=z+1) truncates cleanly at rhsFuel=32 (size=34)"
    34 (IM.size nestedForcedHints)
  check "M2.5b v5 P1 horizontal RepPtr chain N=4096 exprHint returns Nothing in O(1) stack"
    "Nothing" (showHint (SH.exprHint M.empty M.empty (IM.singleton 996 SH.HintInt) horizChainL))
  check "M2.5b v5 P1 horizontal RepPtr chain N=4096 inferErasedHints infers only z in O(1) stack"
    1 (IM.size horizHints)

isInfixOf :: String -> String -> Bool
isInfixOf needle haystack
  | null needle = True
  | otherwise = go haystack
  where
    nLen = length needle
    go [] = False
    go s@(_ : xs) = take nLen s == needle || go xs

prB3b1DemandAndWrapperChecks :: IO ()
prB3b1DemandAndWrapperChecks = do
  let cs = M.fromList H.v_compareString
        [ ("SPair", (70, 2))
        , ("SJust", (71, 1))
        , ("SNothing", (72, 0))
        , ("Mix3", (73, 3))
        , ("LazyPair", (74, 2))
        , (":", (3, 2))
        , ("[]", (2, 0))
        ]
      families = Codegen.familyExhaustiveness
        [["SPair"], ["SJust", "SNothing"], ["Mix3"], ["LazyPair"], [":", "[]"]]
      declFacts = CF.fromFrontendMetadata cs
        [ ("SPair", [True, False], "M:$strict$SPair")
        , ("SJust", [True], "M:$strict$SJust")
        , ("Mix3", [False, True, False], "M:$strict$Mix3")
        ]
        []
      inferredOnly = CF.mergeFacts cs CF.emptyFacts (M.singleton "LazyPair" [True, True])
      analyzeWith ctx facts prog =
        let fs = A.analyzeWithDirect IS.empty IS.empty families IM.empty prog
        in D.analyzeWorkerDemands ctx IS.empty cs families IM.empty facts IM.empty fs
      lookupDemand fn prog ctx facts = M.get O.compareName fn (analyzeWith ctx facts prog)
      prefixIds d = map O.nameId (D.wdOrderedPrefix d)

  let x = name 600 "x"; y = name 601 "y"; z = name 602 "z"; p = name 603 "p"
      a = name 604 "a"; b = name 605 "b"; c = name 606 "c"; fn = name 610 "fn"

  -- P1-4a: Declared-`!` field unlocks barrier in both single-ctor and multi-ctor sums,
  -- while lazy sibling field keeps the barrier.
  let sumStrict = letPtr fn (lam x (lam p
        (IR.CCase (IR.CVar x) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "SJust" [Just a]) (prim T.PSeq [IR.CVar a, IR.CVar p])
          , IR.CoreAlt (T.XConstructorPattern "SNothing" []) (IR.CVar p)
          ]))) (IR.CVar fn)
      dSumStrict = lookupDemand fn sumStrict D.PureValue declFacts
      dSumNoFacts = lookupDemand fn sumStrict D.PureValue CF.emptyFacts
  check "B3b-1 P1-4a: SJust !a unlocks p in wdOrderedPrefix" [600, 603] (prefixIds dSumStrict)
  check "B3b-1 P1-4a: SJust !a complete=True" True (D.wdComplete dSumStrict)
  check "B3b-1 P1-4a: SJust without facts keeps barrier [x]" [600] (prefixIds dSumNoFacts)

  let pairLazyField = letPtr fn (lam x (lam p
        (IR.CCase (IR.CVar x) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "SPair" [Just a, Just b]) (prim T.PSeq [IR.CVar b, IR.CVar p])
          ]))) (IR.CVar fn)
      dPairLazy = lookupDemand fn pairLazyField D.PureValue declFacts
  check "B3b-1 P1-4a: SPair lazy field b keeps barrier" [600] (prefixIds dPairLazy)
  check "B3b-1 P1-4a: SPair lazy field b complete=False" False (D.wdComplete dPairLazy)

  -- P1-4b: Wildcard Nothing consumes a bit slot in Mix3 a !b c ([False, True, False]).
  let mixStrict = letPtr fn (lam x (lam p
        (IR.CCase (IR.CVar x) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "Mix3" [Nothing, Just y, Nothing]) (prim T.PSeq [IR.CVar y, IR.CVar p])
          ]))) (IR.CVar fn)
      mixLazy = letPtr fn (lam x (lam p
        (IR.CCase (IR.CVar x) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "Mix3" [Nothing, Just y, Just z]) (prim T.PSeq [IR.CVar z, IR.CVar p])
          ]))) (IR.CVar fn)
      dMixStrict = lookupDemand fn mixStrict D.PureValue declFacts
      dMixLazy = lookupDemand fn mixLazy D.PureValue declFacts
  check "B3b-1 P1-4b: wildcard Nothing consumes slot 0 so slot 1 !b unlocks p" [600, 603] (prefixIds dMixStrict)
  check "B3b-1 P1-4b: slot 2 lazy c still blocks p" [600] (prefixIds dMixLazy)

  -- P1-4c: Pass-1 inferred-only strict field MUST STILL keep barrier!
  let lazyInferredCase = letPtr fn (lam x (lam p
        (IR.CCase (IR.CVar x) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "LazyPair" [Just a, Just b]) (prim T.PSeq [IR.CVar a, IR.CVar p])
          ]))) (IR.CVar fn)
      dInferred = lookupDemand fn lazyInferredCase D.PureValue inferredOnly
  check "B3b-1 P1-4c: Pass-1 inferred-only field is strict in ConTable" True (CF.isFieldStrict inferredOnly "LazyPair" 0)
  check "B3b-1 P1-4c: Pass-1 inferred-only field still keeps Demand barrier" [600] (prefixIds dInferred)
  check "B3b-1 P1-4c: Pass-1 inferred-only field complete=False" False (D.wdComplete dInferred)

  -- P1-4d: ImmediateST/ImmediateIO action execution on declared-! field still hits barrier.
  let stExecField = letPtr fn (lam x (lam p
        (IR.CCase (IR.CVar x) Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "SJust" [Just a])
              (prim T.PSTBind [IR.CVar a, lam z (prim T.PSeq [IR.CVar p, prim T.PSTReturn [IR.CInt 0]])])
          , IR.CoreAlt (T.XConstructorPattern "SNothing" [])
              (prim T.PSeq [IR.CVar p, prim T.PSTReturn [IR.CInt 0]])
          ]))) (IR.CVar fn)
      dStExec = lookupDemand fn stExecField D.ImmediateST declFacts
  check "B3b-1 P1-4d: executing declared-! ST action keeps barrier before p" [600] (prefixIds dStExec)
  check "B3b-1 P1-4d: executing declared-! ST action complete=False" False (D.wdComplete dStExec)

  -- P1-4e: PMulInt is total (unlocks c), while PQuotInt & PShiftLInt remain barriers.
  let mulProg = letPtr fn (lam a (lam b (lam c (prim T.PSeq [prim T.PMulInt [IR.CVar a, IR.CVar b], IR.CVar c])))) (IR.CVar fn)
      quotProg = letPtr fn (lam a (lam b (lam c (prim T.PSeq [prim T.PQuotInt [IR.CVar a, IR.CVar b], IR.CVar c])))) (IR.CVar fn)
      shlProg = letPtr fn (lam a (lam b (lam c (prim T.PSeq [prim T.PShiftLInt [IR.CVar a, IR.CVar b], IR.CVar c])))) (IR.CVar fn)
      dMul = lookupDemand fn mulProg D.PureValue CF.emptyFacts
      dQuot = lookupDemand fn quotProg D.PureValue CF.emptyFacts
      dShl = lookupDemand fn shlProg D.PureValue CF.emptyFacts
  check "B3b-1 P1-4e: PMulInt unlocks c in prefix" [604, 605, 606] (prefixIds dMul)
  check "B3b-1 P1-4e: PMulInt complete=True" True (D.wdComplete dMul)
  check "B3b-1 P1-4e: PQuotInt keeps barrier before c" [604, 605] (prefixIds dQuot)
  check "B3b-1 P1-4e: PShiftLInt keeps barrier before c" [604, 605] (prefixIds dShl)

  -- P1-2: Strict wrapper RHS verification & spine resolution (incl. duplicate hint/ID & erased unary !).
  let p0 = name 700 "p0"; p1 = name 701 "p1"
      goodPSeq = lam p0 (lam p1 (prim T.PSeq [IR.CVar p0, ctorApp "SPair" [IR.CVar p0, IR.CVar p1]]))
      goodCaseSeq = lam p0 (lam p1 (IR.mkSeqCore IR.RepPtr (IR.CVar p0) (ctorApp "SPair" [IR.CVar p0, IR.CVar p1])))
      badArgSwap = lam p0 (lam p1 (prim T.PSeq [IR.CVar p0, ctorApp "SPair" [IR.CVar p1, IR.CVar p0]]))
      badSeqOrder = lam p0 (lam p1 (prim T.PSeq [IR.CVar p1, prim T.PSeq [IR.CVar p0, ctorApp "SPair" [IR.CVar p0, IR.CVar p1]]]))
      erasedUnary = lam p0 (IR.mkSeqCore IR.RepPtr (IR.CVar p0) (IR.CVar p0))
  check "B3b-1 P1-2: matchesStrictWrapperRhs accepts PSeq form" True (CF.matchesStrictWrapperRhs "SPair" [True, False] goodPSeq)
  check "B3b-1 P1-2: matchesStrictWrapperRhs accepts isSeqCore form" True (CF.matchesStrictWrapperRhs "SPair" [True, False] goodCaseSeq)
  check "B3b-1 P1-2: matchesStrictWrapperRhs rejects swapped args" False (CF.matchesStrictWrapperRhs "SPair" [True, False] badArgSwap)
  check "B3b-1 P1-2: matchesStrictWrapperRhs rejects reversed seq order" False (CF.matchesStrictWrapperRhs "SPair" [True, True] badSeqOrder)
  check "B3b-1 P1-2: matchesStrictWrapperRhs rejects erased unary wrapper" False (CF.matchesStrictWrapperRhs "SJust" [True] erasedUnary)

  let wGood = name 710 "M:$strict$SPair"
      wDup = name 711 "M:$strict$SPair"
      wErased = name 712 "M:$strict$SJust"
      spineGood = letPtr wGood goodPSeq (IR.CInt 0)
      spineDupHint = letPtr wGood goodPSeq (letPtr wDup badArgSwap (IR.CInt 0))
      spineDupId = letPtr wGood goodPSeq (letPtr wGood goodPSeq (IR.CInt 0))
      spineAfterErase = letPtr wGood goodCaseSeq (letPtr wErased erasedUnary (IR.CInt 0))
      resolvedGood = CF.resolveStrictWrappersSpine declFacts spineGood
      resolvedDupHint = CF.resolveStrictWrappersSpine declFacts spineDupHint
      resolvedDupId = CF.resolveStrictWrappersSpine declFacts spineDupId
      verifiedAfterErase = CF.verifyStrictWrappersSpine (IM.fromList [(710, ("SPair", [True, False])), (712, ("SJust", [True]))]) spineAfterErase
  check "B3b-1 P1-2: resolveStrictWrappersSpine resolves unique valid wrapper" 1 (IM.size resolvedGood)
  check "B3b-1 P1-2: resolveStrictWrappersSpine drops duplicate outer hint" 0 (IM.size resolvedDupHint)
  check "B3b-1 P1-2: resolveStrictWrappersSpine drops duplicate binder ID" 0 (IM.size resolvedDupId)
  check "B3b-1 P1-2: verifyStrictWrappersSpine drops erased unary wrapper and keeps valid SPair" [710] (IM.keys verifiedAfterErase)

  -- 2 MiB stack safety (N = 20,000): resolveStrictWrappersSpine, verifyStrictWrappersSpine,
  -- and orderedDemandInWithFacts on 20,000-let spine + 20,000-field pattern.
  let buildDeepSpine n acc
        | n <= 0 = acc
        | otherwise =
            let next = letPtr (name (100000 + n) "s") (IR.CInt n) acc
             in next `seq` buildDeepSpine (n - 1) next
      deepSpine = letPtr wGood goodCaseSeq (buildDeepSpine 20000 (IR.CInt 0))
      deepResolved = CF.resolveStrictWrappersSpine declFacts deepSpine
      deepVerified = CF.verifyStrictWrappersSpine deepResolved deepSpine
  check "B3b-1 2 MiB N=20,000: resolveStrictWrappersSpine O(1) stack" [710] (IM.keys deepResolved)
  check "B3b-1 2 MiB N=20,000: verifyStrictWrappersSpine O(1) stack" [710] (IM.keys deepVerified)

  -- R2 P1-1a: validateStrictSpine purges contradicted / misbound / duplicated / unproven constructors
  -- completely from declaredStrictBits, effective strictBits, and wrapperMap while keeping valid siblings.
  let (valGoodFacts, valGoodWrappers) = CF.validateStrictSpine declFacts spineGood
      (valBadFacts, valBadWrappers) =
        CF.validateStrictSpine
          (CF.fromFrontendMetadata cs [("SPair", [False, True], "M:$strict$SPair"), ("SJust", [True], "M:$strict$SJust")] [])
          (letPtr wGood goodPSeq (letPtr wErased (lam p0 (prim T.PSeq [IR.CVar p0, IR.CApp (IR.CCon "SJust") (IR.CVar p0)])) (IR.CInt 0)))
      (valDupFacts, valDupWrappers) = CF.validateStrictSpine declFacts spineDupHint
  check "B3b-1 R2 P1-1a: validateStrictSpine keeps proven SPair and drops unproven SJust"
    ([True, False], [], [710])
    (CF.declaredStrictBits valGoodFacts "SPair", CF.declaredStrictBits valGoodFacts "SJust", IM.keys valGoodWrappers)
  check "B3b-1 R2 P1-1a: contradicted SPair RHS purges declared/effective/wrapper while keeping valid SJust"
    ([], False, True, [True], [712])
    ( CF.declaredStrictBits valBadFacts "SPair",
      CF.hasStrictField valBadFacts "SPair",
      case CF.lookupWrapper valBadFacts "M:$strict$SPair" of Nothing -> True; _ -> False,
      CF.declaredStrictBits valBadFacts "SJust",
      IM.keys valBadWrappers
    )
  check "B3b-1 R2 P1-1a: duplicate outer hint purges SPair from declared/effective/wrapper"
    ([], False, True, 0)
    ( CF.declaredStrictBits valDupFacts "SPair",
      CF.hasStrictField valDupFacts "SPair",
      case CF.lookupWrapper valDupFacts "M:$strict$SPair" of Nothing -> True; _ -> False,
      IM.size valDupWrappers
    )

  -- R3 P1-1: homomorphic ordinary function `ordinary x y = seq x (SPair x y)` misbound in metadata
  -- as `[("SPair", [True, False], "ordinary")]` must be rejected by structural `$strict$` wrapper-key
  -- derivation and purge all four tables (declaredStrictBits, effective strictBits, wrapperMap, validWrappers).
  let wOrdinary = name 725 "ordinary"
      spineHomOrd = letPtr wOrdinary goodPSeq (IR.CInt 0)
      (valHomOrdFacts, valHomOrdWrappers) =
        CF.validateStrictSpine
          (CF.fromFrontendMetadata cs [("SPair", [True, False], "ordinary")] [])
          spineHomOrd
  check "B3b-1 R3 P1-1: homomorphic ordinary binding fails canonical wrapper-key check and purges all 4 tables"
    ([], False, True, 0)
    ( CF.declaredStrictBits valHomOrdFacts "SPair",
      CF.hasStrictField valHomOrdFacts "SPair",
      case CF.lookupWrapper valHomOrdFacts "ordinary" of Nothing -> True; _ -> False,
      IM.size valHomOrdWrappers
    )

  -- R2 P1-2: 2 MiB stack safety (N = 20,000) for:
  -- (a) real wide wrapper RHS with `True : replicate 19999 False` (long False tail in filterStrict) pos & neg;
  -- (b) 20,000 strict rows passed into BOTH checkedInputKeyWithFacts and crateInputKeyWithFacts (no Std.sortBy stack).
  let wide20kFirst = name 180000 "wp0"
      wide20kLast = name 199999 "wp19999"
      wide20kParams = [name (180000 + i) ("wp" ++ show i) | i <- [0 :: H.Int .. 19999]]
      wide20kBits = True : replicate 19999 False
      wide20kApp = foldl (\acc p -> let next = IR.CApp acc (IR.CVar p) in next `seq` next) (IR.CCon "Wide20k") wide20kParams
      wrapLams ps body = foldr (\p acc -> IR.CLam p IR.RepPtr acc) body ps
      wide20kGoodRhs = wrapLams wide20kParams (prim T.PSeq [IR.CVar wide20kFirst, wide20kApp])
      wide20kBadRhs = wrapLams wide20kParams (prim T.PSeq [IR.CVar wide20kLast, wide20kApp])
      wide20kNoSeqRhs = wrapLams wide20kParams wide20kApp
  check "B3b-1 R2 P1-2 2 MiB N=20,000: wide True:replicate 19999 False wrapper positive control" True
    (CF.matchesStrictWrapperRhs "Wide20k" wide20kBits wide20kGoodRhs)
  check "B3b-1 R2 P1-2 2 MiB N=20,000: wide True:replicate 19999 False wrong-seq negative control" False
    (CF.matchesStrictWrapperRhs "Wide20k" wide20kBits wide20kBadRhs)
  check "B3b-1 R2 P1-2 2 MiB N=20,000: wide True:replicate 19999 False missing-seq negative control" False
    (CF.matchesStrictWrapperRhs "Wide20k" wide20kBits wide20kNoSeqRhs)

  let rows20k =
        [ (fromString ("Mod:Ctor_" ++ show i), [True, False], fromString ("Mod:$strict$Ctor_" ++ show i))
        | i <- [19999, 19998 .. 0 :: H.Int]
        ]
      tinyDecl = T.DataDecl "Tiny20k" [] [T.ConstructorDecl "Tiny20k" [T.Applied "Int" []]]
      Right tinyChecked = Checked.check (T.XWithData [tinyDecl] (T.XIntTerm 1))
      Right keyChecked20k = LLVM.checkedInputKeyWithFacts rows20k [] False tinyChecked
      Right keyCrate20k = LLVM.crateInputKeyWithFacts rows20k [] False tinyChecked
  check "B3b-1 R2 P1-2 2 MiB N=20,000: checkedInputKeyWithFacts consumes 20k strict rows O(log N) stack" True
    (H.v_stringLength keyChecked20k > 500000)
  check "B3b-1 R2 P1-2 2 MiB N=20,000: crateInputKeyWithFacts consumes 20k strict rows O(log N) stack" True
    (H.v_stringLength keyCrate20k > 500000)

  let wideFields = [if i == 19999 then Just a else Nothing | i <- [0 :: H.Int .. 19999]]
      wideBits = replicate 19999 False ++ [True]
      wideCs = M.singleton "Wide20k" (90, 20000)
      wideFacts = CF.fromFrontendMetadata wideCs [("Wide20k", wideBits, "M:$strict$Wide20k")] []
      wideFamilies = Codegen.familyExhaustiveness [["Wide20k"]]
      wideCase =
        IR.CCase (IR.CVar x) Nothing IR.RepPtr
          [IR.CoreAlt (T.XConstructorPattern "Wide20k" wideFields) (prim T.PSeq [IR.CVar a, IR.CVar p])]
      deepLetBody =
        let go k acc
              | k <= 0 = acc
              | otherwise =
                  let next = letPtr (name (150000 + k) "dl") (IR.CInt k) acc
                   in next `seq` go (k - 1) next
         in go 20000 wideCase
      wideDemand = D.orderedDemandInWithFacts wideFacts IM.empty D.PureValue IS.empty wideFamilies IM.empty M.empty M.empty deepLetBody
  check "B3b-1 2 MiB N=20,000: orderedDemandInWithFacts wide 20k-field pattern + 20k-let chain O(1) stack"
    [600, 603] (map O.nameId (A.demandNames wideDemand))
  check "B3b-1 2 MiB N=20,000: wide 20k-field declared-! slot 19999 complete=True" True (A.demandComplete wideDemand)

  -- Analysis.hs:777 parity (same P1-4 contract + interprocedural fixed-point propagation + 2 MiB N=20,000):
  let helperFn = name 611 "helper"
      callerFn = name 612 "caller"
      interprocProg =
        letPtr helperFn
          ( lam x
              ( lam p
                  ( IR.CCase (IR.CVar x) Nothing IR.RepPtr
                      [ IR.CoreAlt (T.XConstructorPattern "SJust" [Just a]) (prim T.PSeq [IR.CVar a, IR.CVar p])
                      , IR.CoreAlt (T.XConstructorPattern "SNothing" []) (IR.CVar p)
                      ]
                  )
              )
          )
          ( letPtr callerFn
              (lam x (lam p (app (app (IR.CVar helperFn) (IR.CVar x)) (IR.CVar p))))
              (IR.CVar callerFn)
          )
      fsNoFacts = A.analyzeWithDirectFacts CF.emptyFacts IS.empty IS.empty families IM.empty interprocProg
      fsDecl = A.analyzeWithDirectFacts declFacts IS.empty IS.empty families IM.empty interprocProg
      fsInferred = A.analyzeWithDirectFacts inferredOnly IS.empty IS.empty families IM.empty lazyInferredCase
      callerOrderNoFacts = map O.nameId (A.entryOrder (M.get O.compareName callerFn fsNoFacts))
      callerOrderDecl = map O.nameId (A.entryOrder (M.get O.compareName callerFn fsDecl))
      inferredOrderA = map O.nameId (A.entryOrder (M.get O.compareName fn fsInferred))
      wideDemandA = A.entryDemandUsingWithFacts wideFacts IS.empty wideFamilies IM.empty M.empty M.empty deepLetBody
  check "B3b-1 Analysis parity: without facts caller stops at [x]" [600] callerOrderNoFacts
  check "B3b-1 Analysis parity: declared-! SJust propagates interprocedurally to caller [x, p]" [600, 603] callerOrderDecl
  check "B3b-1 Analysis parity: Pass-1 inferred-only LazyPair still keeps barrier in Analysis" [600] inferredOrderA
  check "B3b-1 Analysis 2 MiB N=20,000: wide 20k-field pattern + 20k-let chain O(1) stack"
    [600, 603] (map O.nameId (A.demandNames wideDemandA))
  check "B3b-1 Analysis 2 MiB N=20,000: wide 20k-field declared-! slot 19999 complete=True" True (A.demandComplete wideDemandA)

  -- Same-short-name cross-module canonical identity (ModA:Pair !Int Int vs ModB:Pair Int Int)
  -- and recursive divergence termination/soundness in BOTH Analysis and Demand:
  let pack4 a b c d =
        let f s = H.v_showInt (H.v_stringLength s) `H.v_concatString` (":" `H.v_concatString` s)
         in f a `H.v_concatString` (f b `H.v_concatString` (f c `H.v_concatString` f d))
      canonStrict =
        "Module_c1_crateA_" `H.v_concatString` NameEncoding.compactName (pack4 "ModA" "Pair" "constructor" "Pair")
      canonStrictWrapper =
        "module_c1_crateA_" `H.v_concatString` NameEncoding.compactName (pack4 "ModA" "$strict$Pair" "value" "")
      canonOrdinaryWrapper =
        "module_c1_crateA_" `H.v_concatString` NameEncoding.compactName (pack4 "ModA" "ordinary" "value" "")
      canonLazy =
        "Module_c1_crateB_" `H.v_concatString` NameEncoding.compactName (pack4 "ModB" "Pair" "constructor" "Pair")
      csCross = M.fromList H.v_compareString [(canonStrict, (70, 2)), (canonLazy, (71, 2))]
      famCross = Codegen.familyExhaustiveness [[canonStrict], [canonLazy]]
      factsCross = CF.fromFrontendMetadata csCross [(canonStrict, [True, False], canonStrictWrapper)] []
      factsCrossForged = CF.fromFrontendMetadata csCross [(canonStrict, [True, False], canonOrdinaryWrapper)] []
      factsCrossSubstr = CF.fromFrontendMetadata csCross [(canonStrict, [True, False], "ModA:$strict$Pair")] []
  check "B3b-1 R3 P1-1: canonical Module_c1_ ctor rejects forged ordinary wrapper in fromFrontendMetadata"
    ([], False, True)
    ( CF.declaredStrictBits factsCrossForged canonStrict,
      CF.hasStrictField factsCrossForged canonStrict,
      case CF.lookupWrapper factsCrossForged canonOrdinaryWrapper of Nothing -> True; _ -> False
    )
  check "B3b-1 R3 P1-1: canonical Module_c1_ ctor rejects non-canonical ModA:$strict$Pair spelling"
    ([], False, True)
    ( CF.declaredStrictBits factsCrossSubstr canonStrict,
      CF.hasStrictField factsCrossSubstr canonStrict,
      case CF.lookupWrapper factsCrossSubstr "ModA:$strict$Pair" of Nothing -> True; _ -> False
    )
  let progCross ctorNm =
        letPtr fn
          ( lam x
              ( lam p
                  ( IR.CCase (IR.CVar x) Nothing IR.RepPtr
                      [IR.CoreAlt (T.XConstructorPattern ctorNm [Just a, Just b]) (prim T.PSeq [IR.CVar a, IR.CVar p])]
                  )
              )
          )
          (IR.CVar fn)
      fsCrossStrict = A.analyzeWithDirectFacts factsCross IS.empty IS.empty famCross IM.empty (progCross canonStrict)
      fsCrossLazy = A.analyzeWithDirectFacts factsCross IS.empty IS.empty famCross IM.empty (progCross canonLazy)
  check "B3b-1 cross-module same short name: canonical ModA:Pair ! unlocks [x, p]"
    [600, 603] (map O.nameId (A.entryOrder (M.get O.compareName fn fsCrossStrict)))
  check "B3b-1 cross-module same short name: canonical ModB:Pair lazy keeps barrier [x]"
    [600] (map O.nameId (A.entryOrder (M.get O.compareName fn fsCrossLazy)))

  let recLoopFn = name 615 "recLoop"
      recDivProg =
        IR.CLetRec
          [ ( recLoopFn,
              IR.RepPtr,
              lam x
                ( lam p
                    ( IR.CCase (IR.CVar x) Nothing IR.RepPtr
                        [ IR.CoreAlt (T.XConstructorPattern "SPair" [Just a, Just b])
                            (prim T.PSeq [IR.CVar a, app (app (IR.CVar recLoopFn) (IR.CVar x)) (IR.CVar p)])
                        ]
                    )
                )
            )
          ]
          (IR.CVar recLoopFn)
      fsDiv = A.analyzeWithDirectFacts declFacts IS.empty IS.empty families IM.empty recDivProg
      dDiv = D.analyzeWorkerDemandsWithWrappers D.PureValue IS.empty cs families IM.empty declFacts IM.empty IM.empty fsDiv
      wdDiv = M.get O.compareName recLoopFn dDiv
  check "B3b-1 recursive divergence: Analysis terminates and stops before non-forced p [x]"
    [600] (map O.nameId (A.entryOrder (M.get O.compareName recLoopFn fsDiv)))
  check "B3b-1 recursive divergence: Demand stops at [x] with complete=False"
    ([600], False) (map O.nameId (D.wdOrderedPrefix wdDiv), D.wdComplete wdDiv)

run :: IO ()
run = do
  constructorFactsChecks
  prB3b1DemandAndWrapperChecks
  scalarHintChecks
  demandCounterexampleChecks
  stackSafety184Checks
  coreRepAndLintChecks
  wrapperIdsAndOptimizeRemapChecks
  workerWrapperAndCoreDemandChecks
  m25bTypedRepAndPolymorphicSoundnessChecks

main :: IO ()
main = run >> putStrLn "M2 + M2.5b checks (ConTable, eraseWithRep polymorphic guard, slim ScalarHint, CJoin rep guard, D2 unboxing, CoreLint, W5-1B-1, #226, #184) passed"
