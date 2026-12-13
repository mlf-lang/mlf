{-# LANGUAGE OverloadedStrings #-}
module M2Foundation (run, main) where

import Prelude hiding (Either(..), Maybe(..))
import Control.Monad (unless)
import Data.String (fromString)
import Bootstrap.Types (Either(..), Maybe(..))
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.Demand as D
import qualified Bootstrap.LLVM.Library as Library
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.LLVM.ScalarHint as SH
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Syntax as X
import qualified MLF.Host.Base as H

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check label expected actual =
  unless (expected == actual) $
    fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

name :: H.Int -> String -> T.XName
name i hint = T.XName i (fromString hint)

var :: H.Int -> T.XErased
var i = T.XEVar (name i ("v" ++ show i))

prim :: T.Primitive -> [T.XErased] -> T.XErased
prim p = foldl T.XEApp (T.XEPrimitive p)

xPrim :: T.Primitive -> [T.XTerm] -> T.XTerm
xPrim p = foldl T.XApp (T.XPrimitive p [])

ctorApp :: String -> [T.XErased] -> T.XErased
ctorApp c = foldl T.XEApp (T.XEConstructor (fromString c))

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
        ]
      -- Duplicate rows for StrictPair meet conservatively: [True, True] && [True, False] = [True, False].
      strictRows =
        [ ("StrictPair", [True, True], "$strict$StrictPair")
        , ("StrictPair", [True, False], "$strict$StrictPair")
        , ("UnknownCtor", [True], "$strict$UnknownCtor")
        , ("LazyPair", [True], "$strict$BadArity")
        , ("Unit", [], "$strict$Unit")
        ]
      newtypeRows =
        [ ("NewIntTy", "NewInt", "$newtype$NewInt")
        , ("BadNt", "StrictPair", "$newtype$BadArity")
        ]
      facts = CF.fromFrontendMetadata cs strictRows newtypeRows
  check "CF: StrictPair field 0 is strict" True (CF.isFieldStrict facts "StrictPair" 0)
  check "CF: StrictPair field 1 meets conservatively to False" False (CF.isFieldStrict facts "StrictPair" 1)
  check "CF: NewInt field 0 is strict" True (CF.isFieldStrict facts "NewInt" 0)
  check "CF: unknown constructor rejected" False (CF.hasStrictField facts "UnknownCtor")
  check "CF: mismatched arity rejected" False (CF.hasStrictField facts "LazyPair")
  check "CF: negative index returns False" False (CF.isFieldStrict facts "StrictPair" (-1))
  check "CF: out-of-range index returns False" False (CF.isFieldStrict facts "StrictPair" 5)
  -- Closed-world merge combines frontend || StrictFields.infer per field.
  let inferred = M.fromList H.v_compareString
        [ ("StrictPair", [False, True])
        , ("LazyPair", [False, True])
        ]
      merged = CF.mergeFacts cs facts inferred
  check "CF merge: StrictPair field 0 stays True" True (CF.isFieldStrict merged "StrictPair" 0)
  check "CF merge: StrictPair field 1 upgraded by closed-world proof" True (CF.isFieldStrict merged "StrictPair" 1)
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
  check "SH: nullary-only enum param -> HintImmCtor" "Just HintImmCtor" (showHint (IM.lookup 13 hints))
  check "SH: single-prod param -> HintSingleProd" "Just (HintSingleProd MonoPair 2)" (showHint (IM.lookup 14 hints))
  check "SH: polymorphic XVar param gets NO hint" "Nothing" (showHint (IM.lookup 15 hints))
  check "SH: polymorphic PolyBox outer gets HintSingleProd" "Just (HintSingleProd PolyBox 1)" (showHint (IM.lookup 16 hints))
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
          [ prim T.PReadIntArray [var 100, T.XEInt 0]
          , T.XEAbs (name 101 "elem")
              (prim T.PIOBind
                [ prim T.PReadDoubleArray [var 102, T.XEInt 0]
                , T.XEAbs (name 103 "dbl")
                    (T.XELet (name 104 "sum") (prim T.PAddInt [var 101, T.XEInt 1]) (var 104))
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
    (SH.canSkipWriteBarrier cs families hints True (T.XEConstructor "Red"))

  -- Double unboxing safety controls.
  check "SH Double: strict monomorphic Double param unboxes" True (SH.canUnboxDoubleParam hints True 11)
  check "SH Double: lazy monomorphic Double param does NOT unbox" False (SH.canUnboxDoubleParam hints False 11)
  check "SH Double: strict polymorphic param NEVER unboxes" False (SH.canUnboxDoubleParam hints True 15)
  check "SH Double: strict Int param does NOT unbox as Double" False (SH.canUnboxDoubleParam hints True 10)
  check "SH Double return: addDouble returns Double" True
    (SH.canUnboxDoubleReturn cs families hints (prim T.PAddDouble [var 11, T.XEDouble 1.0]))
  check "SH Double return: mixed branch with polymorphic var rejects" False
    (SH.canUnboxDoubleReturn cs families hints
      (prim T.PIfThenElse [var 12, prim T.PAddDouble [var 11, T.XEDouble 1.0], var 15]))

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
  let w5_1 = T.XELet fn (T.XEAbs x (T.XEAbs p
        (T.XECase (T.XEVar x)
          [ T.XErasedAlternative (T.XConstructorPattern "A" [Just y]) (prim T.PSeq [T.XEVar y, T.XEVar p])
          , T.XErasedAlternative (T.XConstructorPattern "B" []) (T.XEVar p)
          ]))) (T.XEVar fn)
      d1 = lookupDemand fn w5_1 D.PureValue CF.emptyFacts IM.empty
  check "W5-1B-1 #1: prefix stops at [x]" [200] (prefixIds d1)
  check "W5-1B-1 #1: p stays Lazy" ["HeadStrict", "Lazy"] (argStrs d1)
  check "W5-1B-1 #1: complete is False" False (D.wdComplete d1)

  -- W5-1B-1 #2: Reversed force order across branches keeps only [b].
  let w5_2 = T.XELet fn (T.XEAbs b (T.XEAbs p (T.XEAbs q
        (prim T.PIfThenElse [T.XEVar b, prim T.PSeq [T.XEVar p, T.XEVar q], prim T.PSeq [T.XEVar q, T.XEVar p]])))) (T.XEVar fn)
      d2 = lookupDemand fn w5_2 D.PureValue CF.emptyFacts IM.empty
  check "W5-1B-1 #2: prefix keeps only [b]" [204] (prefixIds d2)
  check "W5-1B-1 #2: p and q stay Lazy" ["HeadStrict", "Lazy", "Lazy"] (argStrs d2)

  -- W5-1B-1 #3: Non-exhaustive case blocks lifting p.
  let w5_3 = T.XELet fn (T.XEAbs x (T.XEAbs p
        (T.XECase (T.XEVar x)
          [ T.XErasedAlternative (T.XConstructorPattern "Just" [Nothing]) (T.XEVar p)
          ]))) (T.XEVar fn)
      d3 = lookupDemand fn w5_3 D.PureValue CF.emptyFacts IM.empty
  check "W5-1B-1 #3: non-exhaustive case stops at [x]" [200] (prefixIds d3)
  check "W5-1B-1 #3: p stays Lazy" ["HeadStrict", "Lazy"] (argStrs d3)

  -- W5-1B-1 #4: Incomplete quotInt barrier blocks lifting p.
  let w5_4 = T.XELet fn (T.XEAbs n (T.XEAbs p
        (prim T.PIfThenElse [prim T.PEqInt [prim T.PQuotInt [T.XEInt 1, T.XEVar n], T.XEInt 0], T.XEVar p, T.XEVar p]))) (T.XEVar fn)
      d4 = lookupDemand fn w5_4 D.PureValue CF.emptyFacts IM.empty
  check "W5-1B-1 #4: quotInt barrier stops at [n]" [205] (prefixIds d4)
  check "W5-1B-1 #4: p stays Lazy" ["HeadStrict", "Lazy"] (argStrs d4)

  -- W5-1B-1 #5: let-binding panic order preserved (seq q a forces q before a's RHS p).
  let w5_5 = T.XELet fn (T.XEAbs p (T.XEAbs q
        (T.XELet a (prim T.PQuotInt [T.XEInt 1, T.XEVar p])
          (prim T.PSeq [T.XEVar q, T.XEVar a])))) (T.XEVar fn)
      d5 = lookupDemand fn w5_5 D.PureValue CF.emptyFacts IM.empty
  check "W5-1B-1 #5: q strictly precedes p in wdOrderedPrefix" [203, 202] (prefixIds d5)
  check "W5-1B-1 #5: complete is False after quotInt" False (D.wdComplete d5)

  -- #226 INDEX #1: Unexecuted ST action in PureValue MUST NOT force arr/idx/val!
  let stActionPure = T.XELet fn (T.XEAbs arr (T.XEAbs idx (T.XEAbs val
        (T.XELet a (prim T.PWriteSTArray [T.XEVar arr, T.XEVar idx, T.XEVar val])
          (T.XEInt 42))))) (T.XEVar fn)
      dStPure = lookupDemand fn stActionPure D.PureValue CF.emptyFacts IM.empty
  check "#226 INDEX: unexecuted writeSTArray forces nothing" [] (prefixIds dStPure)
  check "#226 INDEX: unexecuted writeSTArray args stay Lazy" ["Lazy", "Lazy", "Lazy"] (argStrs dStPure)

  -- Iron Law 3: Inside ImmediateST (PRunST), writeSTArray forces [arr, idx] and keeps val Lazy!
  let stActionExec = T.XELet fn (T.XEAbs arr (T.XEAbs idx (T.XEAbs val
        (prim T.PRunST [prim T.PWriteSTArray [T.XEVar arr, T.XEVar idx, T.XEVar val]])))) (T.XEVar fn)
      dStExec = lookupDemand fn stActionExec D.PureValue CF.emptyFacts IM.empty
  check "Iron Law 3 ST: runST (writeSTArray arr idx val) forces [arr, idx]" [208, 209] (prefixIds dStExec)
  check "Iron Law 3 ST: val stays Lazy" ["HeadStrict", "HeadStrict", "Lazy"] (argStrs dStExec)

  -- Iron Law 3: Inside ImmediateIO, writeIntArray forces [arr, idx, val]!
  let ioActionExec = T.XELet fn (T.XEAbs arr (T.XEAbs idx (T.XEAbs val
        (prim T.PWriteIntArray [T.XEVar arr, T.XEVar idx, T.XEVar val])))) (T.XEVar fn)
      dIoExec = lookupDemand fn ioActionExec D.ImmediateIO CF.emptyFacts IM.empty
  check "Iron Law 3 IO: ImmediateIO writeIntArray forces [arr, idx, val]" [208, 209, 210] (prefixIds dIoExec)
  check "Iron Law 3 IO: PureValue writeIntArray forces nothing" []
    (prefixIds (lookupDemand fn ioActionExec D.PureValue CF.emptyFacts IM.empty))

  -- #226 INDEX #2: ProdUnpack preserves field laziness before INDEX barrier.
  let unpackIdxBarrier = T.XELet fn (T.XEAbs p (T.XEAbs idx
        (T.XECase (T.XEVar p)
          [ T.XErasedAlternative (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PSeq [prim T.PQuotInt [T.XEInt 1, T.XEVar idx], prim T.PAddInt [T.XEVar a, T.XEVar r]])
          ]))) (T.XEVar fn)
      dUnpackBarrier = lookupDemand fn unpackIdxBarrier D.PureValue CF.emptyFacts IM.empty
  check "#226 INDEX ProdUnpack: Pair unpacks with [FLazy, FLazy] before idx barrier"
    ["ProdUnpack Pair [\"FLazy\",\"FLazy\"] []", "HeadStrict"] (argStrs dUnpackBarrier)

  -- Partial field prefix: a forced before idx barrier, r stays FLazy!
  let unpackPartial = T.XELet fn (T.XEAbs p (T.XEAbs idx
        (T.XECase (T.XEVar p)
          [ T.XErasedAlternative (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PSeq [T.XEVar a, prim T.PSeq [prim T.PQuotInt [T.XEInt 1, T.XEVar idx], T.XEVar r]])
          ]))) (T.XEVar fn)
      dUnpackPartial = lookupDemand fn unpackPartial D.PureValue CF.emptyFacts IM.empty
  check "#226 INDEX ProdUnpack partial: [FStrict, FLazy]"
    ["ProdUnpack Pair [\"FStrict\",\"FLazy\"] [0]", "Lazy"] (argStrs dUnpackPartial)

  -- Outer q before fields: without !T -> [FLazy, FLazy]; WITH ConstructorFieldFacts !T -> [FStrict, FStrict]!
  let unpackOuterQ = T.XELet fn (T.XEAbs p (T.XEAbs q
        (T.XECase (T.XEVar p)
          [ T.XErasedAlternative (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PSeq [T.XEVar q, prim T.PAddInt [T.XEVar a, T.XEVar r]])
          ]))) (T.XEVar fn)
      dNoStrict = lookupDemand fn unpackOuterQ D.PureValue CF.emptyFacts IM.empty
      dWithStrict = lookupDemand fn unpackOuterQ D.PureValue strictPairFacts IM.empty
  check "ProdUnpack without !T: outer q keeps fields [FLazy, FLazy]"
    ["ProdUnpack Pair [\"FLazy\",\"FLazy\"] []", "HeadStrict"] (argStrs dNoStrict)
  check "ProdUnpack WITH .mlfci !T facts: upgrades safely to [FStrict, FStrict]"
    ["ProdUnpack Pair [\"FStrict\",\"FStrict\"] []", "HeadStrict"] (argStrs dWithStrict)

  -- Unused field -> FAbs, unused param -> Abs.
  let unpackAbs = T.XELet fn (T.XEAbs p (T.XEAbs y
        (T.XECase (T.XEVar p)
          [ T.XErasedAlternative (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PAddInt [T.XEVar a, T.XEInt 1])
          ]))) (T.XEVar fn)
      dAbs = lookupDemand fn unpackAbs D.PureValue CF.emptyFacts IM.empty
  check "Absence: unused field FAbs & unused param Abs"
    ["ProdUnpack Pair [\"FStrict\",\"FAbs\"] [0]", "Abs"] (argStrs dAbs)

  -- #226 INDEX #3: Call-site eval schedule enforces wdOrderedPrefix [q, p] (force q BEFORE unpack p!).
  let unpackAfterQ = T.XELet fn (T.XEAbs p (T.XEAbs q
        (prim T.PSeq [T.XEVar q,
          T.XECase (T.XEVar p)
            [ T.XErasedAlternative (T.XConstructorPattern "Pair" [Just a, Just r])
                (prim T.PAddInt [T.XEVar a, T.XEVar r])
            ]]))) (T.XEVar fn)
      dAfterQ = lookupDemand fn unpackAfterQ D.PureValue CF.emptyFacts IM.empty
      evalPlan = D.callSiteEvalPlan [p, q] dAfterQ
  check "#226 INDEX callSiteEvalPlan: wdOrderedPrefix is [q, p]" [203, 202] (prefixIds dAfterQ)
  check "#226 INDEX callSiteEvalPlan: forces q (idx 1) BEFORE unpacking p (idx 0)"
    ["ForceParam 1", "UnpackParam 0 Pair [\"FStrict\",\"FStrict\"] [0,1]"]
    (map showEvalStep evalPlan)

  -- Register budget cap <= 6: Quad (4 fields) + 3 extra params = 7 regs -> demotes Quad to HeadStrict (4 regs).
  let wideProg = T.XELet fn (T.XEAbs p (T.XEAbs q (T.XEAbs c (T.XEAbs d0
        (prim T.PSeq [T.XEVar q, prim T.PSeq [T.XEVar c, prim T.PSeq [T.XEVar d0,
          T.XECase (T.XEVar p)
            [ T.XErasedAlternative (T.XConstructorPattern "Quad" [Just a, Just r, Just x, Just y])
                (prim T.PAddInt [prim T.PAddInt [T.XEVar a, T.XEVar r], prim T.PAddInt [T.XEVar x, T.XEVar y]])
            ]]]]))))) (T.XEVar fn)
      dWide = lookupDemand fn wideProg D.PureValue CF.emptyFacts IM.empty
  check "Register cap <= 6: demotes 4-field ProdUnpack when total > 6 (7 regs -> 4 regs)"
    ["HeadStrict", "HeadStrict", "HeadStrict", "HeadStrict"] (argStrs dWide)

  -- Boundary control: Quad (4 fields) + 2 extra params = 6 regs <= 6 -> keeps ProdUnpack!
  let fit6Prog = T.XELet fn (T.XEAbs p (T.XEAbs q (T.XEAbs c
        (prim T.PSeq [T.XEVar q, prim T.PSeq [T.XEVar c,
          T.XECase (T.XEVar p)
            [ T.XErasedAlternative (T.XConstructorPattern "Quad" [Just a, Just r, Just x, Just y])
                (prim T.PAddInt [prim T.PAddInt [T.XEVar a, T.XEVar r], prim T.PAddInt [T.XEVar x, T.XEVar y]])
            ]]])))) (T.XEVar fn)
      dFit6 = lookupDemand fn fit6Prog D.PureValue CF.emptyFacts IM.empty
  check "Register cap <= 6: keeps 4-field ProdUnpack when total == 6 regs"
    ["ProdUnpack Quad [\"FStrict\",\"FStrict\",\"FStrict\",\"FStrict\"] [0,1,2,3]", "HeadStrict", "HeadStrict"]
    (argStrs dFit6)

  -- Astra P0 #1a: ProdUnpack on two lazy fields evaluated in reverse order (r + a)
  -- MUST preserve exact fieldForceOrder = [1, 0] so panic "R" fires before panic "A".
  let revLazyProg = T.XELet fn (T.XEAbs p
        (T.XECase (T.XEVar p)
          [ T.XErasedAlternative (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PAddInt [T.XEVar r, T.XEVar a])
          ])) (T.XEVar fn)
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
      mixProg = T.XELet fn (T.XEAbs p
        (T.XECase (T.XEVar p)
          [ T.XErasedAlternative (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PAddInt [T.XEVar a, T.XEVar r])
          ])) (T.XEVar fn)
      dMix = lookupDemand fn mixProg D.PureValue mixStrictFacts IM.empty
      revBarrierProg = T.XELet fn (T.XEAbs p (T.XEAbs q
        (T.XECase (T.XEVar p)
          [ T.XErasedAlternative (T.XConstructorPattern "Pair" [Just a, Just r])
              (prim T.PSeq [T.XEVar r, prim T.PSeq [T.XEVar q, T.XEVar a]])
          ]))) (T.XEVar fn)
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
        T.XELet capY (prim T.PQuotInt [T.XEInt 1, T.XEInt 0])
          (T.XELet fn (T.XEAbs x (T.XEAbs deadP (prim T.PAddInt [T.XEVar x, T.XEVar capY])))
            (T.XEApp (T.XEApp (T.XEVar fn) (T.XEInt 1)) (T.XEInt 0)))
      fsCap = A.analyzeWithDirect IS.empty IS.empty families IM.empty capProg
      fCap = M.get O.compareName fn fsCap
      dCap = M.get O.compareName fn (D.analyzeWorkerDemands D.PureValue IS.empty cs families IM.empty CF.emptyFacts IM.empty fsCap)
      capPlan = D.callSiteEvalPlanWithCaptures (A.captures fCap) (A.parameters fCap) dCap
  check "Astra P0 #2: wdOrderedPrefix interleaves [x, y]" [200, 310] (prefixIds dCap)
  check "Astra P0 #2: callSiteEvalPlanWithCaptures emits ForceParam 0 BEFORE ForceCapture 0"
    ["ForceParam 0", "ForceCapture 0"] (map showEvalStep capPlan)

  -- Astra P0 #2b: Reverse capture-before-param (y + x) must NOT allow direct export to force x first!
  let capFirstProg =
        T.XELet capY (prim T.PQuotInt [T.XEInt 1, T.XEInt 0])
          (T.XELet fn (T.XEAbs x (prim T.PAddInt [T.XEVar capY, T.XEVar x]))
            (T.XEVar fn))
      fsCapFirst = A.analyzeWithDirect IS.empty IS.empty families IM.empty capFirstProg
      wwCapFirst =
        WW.planWorkerWrapperWithFacts WW.emptyCodegenFacts cs families IM.empty
          IS.empty IS.empty IS.empty (IS.singleton 300) IM.empty fsCapFirst capFirstProg
  check "Astra P0 #2b: planDirectExportOrder stops at leading capture (returns [])"
    [] (WW.planDirectExportOrder wwCapFirst fn (M.get O.compareName fn fsCapFirst))

  -- Astra P1 #4: Single/leading default-arm case `case x of v -> Just v` is LAZY,
  -- so `v` MUST NOT be marked CprWhnf in scanReturnCpr!
  let lazyBoxVar = name 312 "v"
      lazyBoxProg =
        T.XELet fn (T.XEAbs x
          (T.XECase (T.XEVar x)
            [ T.XErasedAlternative (T.XDefaultPattern (Just lazyBoxVar))
                (ctorApp "Just" [T.XEVar lazyBoxVar])
            ])) (T.XEVar fn)
      dLazyBox = lookupDemand fn lazyBoxProg D.PureValue CF.emptyFacts IM.empty
  check "Astra P1 #4: single default-arm XDefaultPattern (Just v) keeps CprUnknown (not CprWhnf)"
    "CprProd Just 1 [\"CprUnknown\"]" (showReturnCpr (D.wdReturn dLazyBox))

  -- Astra P0 #6a & #6b: orderedDemandCore MUST place trailing barrier after fallible local
  -- calls (demandComplete == False) AND after imported direct calls.
  let fallibleK = name 313 "kDiv"
      extDirect = name 314 "extDirect"
      progLocalFallible =
        T.XELet fallibleK (T.XEAbs x (prim T.PQuotInt [T.XEInt 1, T.XEVar x]))
          (T.XELet fn (T.XEAbs x (T.XEAbs y (prim T.PSeq [T.XEApp (T.XEVar fallibleK) (T.XEVar x), T.XEVar y])))
            (T.XEVar fn))
      fsLocalFallible = A.analyzeWithDirect IS.empty IS.empty families IM.empty progLocalFallible
      coreLocalFallible =
        Core.CCase (Core.CApp (Core.CVar fallibleK) [Core.CVar x]) Nothing
          [ Core.CoreAlt (T.XDefaultPattern Nothing) (Core.CVar y) ]
      dCoreLocal =
        D.orderedDemandCore IM.empty D.PureValue IS.empty families IM.empty fsLocalFallible M.empty coreLocalFallible
      coreExtDirect =
        Core.CCase (Core.CApp (Core.CVar extDirect) [Core.CVar x]) Nothing
          [ Core.CoreAlt (T.XDefaultPattern Nothing) (Core.CVar y) ]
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
      retPairProg = T.XELet fn (T.XEAbs x (T.XEAbs y
        (prim T.PSeq [T.XEVar x, prim T.PSeq [T.XEVar y, ctorApp "Pair" [T.XEVar x, T.XEVar y]]]))) (T.XEVar fn)
      dRetPair = lookupDemand fn retPairProg D.PureValue CF.emptyFacts hintsDbl
  check "ReturnCpr: 2-field Pair with WHNF Int + Double"
    "CprProd Pair 2 [\"CprWhnf\",\"CprDouble\"]" (showReturnCpr (D.wdReturn dRetPair))

  let retTripleProg = T.XELet fn (T.XEAbs x (T.XEAbs y (T.XEAbs p
        (ctorApp "Triple" [T.XEVar x, T.XEVar y, T.XEVar p])))) (T.XEVar fn)
      dRetTriple = lookupDemand fn retTripleProg D.PureValue CF.emptyFacts IM.empty
  check "ReturnCpr: 3-field Triple locked to CprTop in M2"
    "CprTop" (showReturnCpr (D.wdReturn dRetTriple))

  let retSumProg = T.XELet fn (T.XEAbs b (T.XEAbs x
        (prim T.PIfThenElse [T.XEVar b, ctorApp "Just" [T.XEVar x], T.XEConstructor "Nothing"]))) (T.XEVar fn)
      dRetSum = lookupDemand fn retSumProg D.PureValue CF.emptyFacts IM.empty
  check "ReturnCpr: Maybe -> CprSum1"
    "CprSum1 [(\"Just\",73,1),(\"Nothing\",72,0)]" (showReturnCpr (D.wdReturn dRetSum))

  -- Non-productive cycle guard: a diverging sub-cycle without constructors must reject CPR (CprTop).
  let cycG = name 301 "cycG"
      cycProg =
        T.XELetRec
          [ (fn, T.XEAbs b (T.XEAbs x
              (prim T.PIfThenElse [T.XEVar b, ctorApp "Pair" [T.XEVar x, T.XEVar x], T.XEApp (T.XEVar cycG) (T.XEVar x)])))
          , (cycG, T.XEAbs x (T.XEApp (T.XEVar cycG) (T.XEVar x)))
          ]
          (T.XEVar fn)
      dCyc = lookupDemand fn cycProg D.PureValue CF.emptyFacts IM.empty
  check "ReturnCpr: non-productive sub-cycle rejected as CprTop"
    "CprTop" (showReturnCpr (D.wdReturn dCyc))

  -- Size cap guard (mirrors legacy Result.hs:200, 471): >512-node function body
  -- must be rejected as CprTop so huge functions never duplicate CPR bodies.
  let buildBigSpine 0 leaf = leaf
      buildBigSpine k leaf =
        T.XELet (name (8000 + k) "t") (prim T.PAddInt [T.XEVar x, T.XEInt k]) (buildBigSpine (k - 1) leaf)
      bigBody = buildBigSpine 150 (ctorApp "Pair" [T.XEVar x, T.XEVar x])
      bigProg = T.XELet fn (T.XEAbs x bigBody) (T.XEVar fn)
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
  -- Build a 12,000-deep XLet / XELet spine to verify O(1) stack & strict accumulators (#184).
  let depth = 12000 :: H.Int
      buildXTerm 0 body = body
      buildXTerm k body =
        buildXTerm (k - 1)
          (T.XLet (name k "s") (xPrim T.PAddInt [T.XIntTerm k, T.XIntTerm 1]) body)
      deepXTerm = buildXTerm depth (T.XVarTerm (name 1 "s"))
      hints = SH.extractCheckedHints [] deepXTerm
  check "#184 deep XTerm spine extractCheckedHints size" depth (IM.size hints)
  check "#184 deep XTerm spine leaf hint" "Just HintInt" (showHint (IM.lookup 1 hints))
  check "#184 deep XTerm spine root hint" "Just HintInt" (showHint (IM.lookup depth hints))

  let buildErased 0 body = body
      buildErased k body =
        buildErased (k - 1)
          (T.XELet (name k "e") (prim T.PAddInt [T.XEInt k, T.XEInt 1]) body)
      deepErased = buildErased depth (var 1)
      eHints = SH.inferErasedHints M.empty M.empty IM.empty deepErased
  check "#184 deep XErased spine inferErasedHints size" depth (IM.size eHints)
  check "#184 deep XErased spine leaf hint" "Just HintInt" (showHint (IM.lookup 1 eHints))

coreRepAndLintChecks :: IO ()
coreRepAndLintChecks = do
  let j = name 400 "joinLoop"
      pI = name 401 "accI"
      pF = name 402 "accF"
      pP = name 403 "cur"
      okJoin =
        Core.CJoin Core.JoinPure j
          [(Core.RepI64, pI), (Core.RepF64, pF), (Core.RepPtr, pP)]
          (Core.CApp (Core.CPrim T.PAddInt) [Core.CVar pI, Core.CLit (Core.LitInt 1)])
          (Core.CJump j [Core.CLit (Core.LitInt 0), Core.CLit (Core.LitDouble 1.5), Core.CVar pP])
  check "CoreRep LLVM types" ["ptr", "i64", "double"]
    (map (H.unpack . Core.coreRepLlvmType) [Core.RepPtr, Core.RepI64, Core.RepF64])
  check "CoreLint accepts well-typed RepI64/RepF64/RepPtr join" True
    (case Core.coreLint okJoin of { Right () -> True; Left _ -> False })

  -- Negative controls: representation mismatch at CJump MUST be rejected by CoreLint.
  let badDoubleToI64 =
        Core.CJoin Core.JoinPure j [(Core.RepI64, pI)] (Core.CVar pI)
          (Core.CJump j [Core.CLit (Core.LitDouble 2.5)])
      badIntToF64 =
        Core.CJoin Core.JoinPure j [(Core.RepF64, pF)] (Core.CVar pF)
          (Core.CJump j [Core.CLit (Core.LitInt 7)])
      badLamToI64 =
        Core.CJoin Core.JoinPure j [(Core.RepI64, pI)] (Core.CVar pI)
          (Core.CJump j [Core.CLam [pP] (Core.CVar pP)])
      badVarRepSwap =
        Core.CJoin Core.JoinPure j [(Core.RepI64, pI)] (Core.CVar pI)
          (Core.CJump j [Core.CVar pF])
  check "CoreLint rejects LitDouble -> RepI64" True
    (case Core.coreLint badDoubleToI64 of { Left _ -> True; Right () -> False })
  check "CoreLint rejects LitInt -> RepF64" True
    (case Core.coreLint badIntToF64 of { Left _ -> True; Right () -> False })
  check "CoreLint rejects CLam -> RepI64" True
    (case Core.coreLint badLamToI64 of { Left _ -> True; Right () -> False })
  check "CoreLintWithReps rejects RepF64 var -> RepI64 jump slot" True
    (case Core.coreLintWithReps (IM.singleton 402 Core.RepF64) badVarRepSwap of { Left _ -> True; Right () -> False })

wrapperIdsAndOptimizeRemapChecks :: IO ()
wrapperIdsAndOptimizeRemapChecks = do
  let cs = M.fromList H.v_compareString
        [ ("StrictPair", (70, 2))
        , ("NewInt", (71, 1))
        , ("FakePair", (72, 2))
        ]
      facts = CF.fromFrontendMetadata cs
        [ ("StrictPair", [True, False], "Mod:$strict$StrictPair") ]
        [ ("NewIntTy", "NewInt", "Mod:$newtype$NewInt") ]
  check "exact wrapper lookup matches .mlfci strict wrapper" True
    (case CF.lookupWrapper facts "Mod:$strict$StrictPair" of
       Just (c, [True, False]) -> H.unpack c == "StrictPair"
       _ -> False)
  check "exact wrapper lookup matches .mlfci newtype wrapper" True
    (case CF.lookupWrapper facts "Mod:$newtype$NewInt" of
       Just (c, [True]) -> H.unpack c == "NewInt"
       _ -> False)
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
  check "optimizeCheckedWithOrigins produces bit-identical XErased to optimizeChecked" True
    (X.equalErased optPlain optTracked)
  check "optimizeCheckedWithTrackedOrigins produces bit-identical XErased to optimizeChecked" True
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
        Core.CJoin Core.JoinPure j [(Core.RepPtr, jx)]
          (Core.CApp (Core.CVar wStrict) [Core.CVar jx, Core.CVar q])
          (Core.CCase (Core.CVar p) Nothing
             [ Core.CoreAlt (T.XConstructorPattern "Pair" [Just a, Just b])
                 (Core.CJump j [Core.CVar a])
             ])
      erasedBody =
        T.XECase (T.XEVar p)
          [ T.XErasedAlternative (T.XConstructorPattern "Pair" [Just a, Just b])
              (T.XEApp (T.XEApp (T.XEVar wStrict) (T.XEVar a)) (T.XEVar q))
          ]
      prog =
        T.XELet fn (T.XEAbs p (T.XEAbs q erasedBody))
          (T.XELet idFn (T.XEAbs a (T.XEVar a)) (T.XEVar fn))
      coreBodies = IM.singleton 600 coreBody
      fs = A.analyzeWithDirect (IS.singleton 602) IS.empty families IM.empty prog
      cgFacts = WW.CodegenFacts ctorFacts wrappers (IM.singleton 604 SH.HintDouble)
      -- 1. Private worker gets ProdUnpack + ReturnProd2 via saturated wrapperIds + Core CJoin!
      privPlan =
        WW.planWorkerWrapperWithFacts cgFacts cs families IM.empty
          IS.empty (IS.singleton 602) IS.empty IS.empty coreBodies fs prog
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
          IS.empty (IS.singleton 602) IS.empty (IS.singleton 600) coreBodies fs prog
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
        T.XELet fn (T.XEAbs p (T.XEAbs q erasedBody))
          (T.XELet caller
            (T.XEAbs a (T.XEApp (T.XEApp (T.XEVar fn) (T.XEVar a)) (T.XEInt 1)))
            (T.XEVar fn))
      fsInternal = A.analyzeWithDirect (IS.singleton 602) IS.empty families IM.empty progWithInternalCall
      pubInternalPlan =
        WW.planWorkerWrapperWithFacts cgFacts cs families IM.empty
          IS.empty (IS.singleton 602) IS.empty (IS.singleton 600) coreBodies fsInternal progWithInternalCall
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
          IS.empty (IS.singleton 602) (IS.singleton 600) IS.empty coreBodies fs prog
  case WW.lookupWorkerSpec kernPlan fn of
    Nothing -> fail "expected WorkerSpec for kernel worker"
    Just spec ->
      check "kernel worker stays boxed" False (WW.isUnboxedWorker spec)

  -- 4. Static data fast-skip MUST NOT misclassify \a -> a as Abs!
  case WW.lookupWorkerSpec privPlan idFn of
    Nothing -> fail "expected WorkerSpec for idFn"
    Just spec ->
      check "\\a -> a stays HeadStrict (not misclassified by isStaticDataErased)"
        ["HeadStrict"] (map showArgDemand (D.wdArgs (WW.wsDemand spec)))

  -- 5. Saturated wrapperIds matchers on both CoreExpr and XErased.
  check "matchStrictWrapperCore matches saturated wrapperIds call" True
    (case WW.matchStrictWrapperCore wrappers (Core.CApp (Core.CVar wStrict) [Core.CVar a, Core.CVar q]) of
       Just sc -> H.unpack (WW.sccConstructor sc) == "StrictPair" && WW.sccStrictBits sc == [True, False]
       Nothing -> False)
  check "matchStrictWrapperCore rejects unsaturated wrapper call" True
    (case WW.matchStrictWrapperCore wrappers (Core.CApp (Core.CVar wStrict) [Core.CVar a]) of
       Nothing -> True
       Just _ -> False)
  check "matchStrictWrapperErased matches saturated wrapperIds call" True
    (case WW.matchStrictWrapperErased wrappers (T.XEApp (T.XEApp (T.XEVar wStrict) (T.XEVar a)) (T.XEVar q)) of
       Just sc -> H.unpack (WW.sccConstructor sc) == "StrictPair"
       Nothing -> False)

  -- 6. Bug A regression: D2 !Double !Double ProdUnpack with HintDouble lowers
  -- FStrict fields to [Core.RepF64, Core.RepF64], while polymorphic/non-Double
  -- fields stay Core.RepPtr.
  let csD2 = M.fromList H.v_compareString [("D2", (80, 2))]
      famD2 = Codegen.familyExhaustiveness [["D2"]]
      fnD2 = name 700 "stepD2"
      pD2 = name 701 "acc"
      f0 = name 702 "d0"
      f1 = name 703 "d1"
      d2Facts = CF.fromFrontendMetadata csD2 [("D2", [True, True], "Mod:$strict$D2")] []
      d2Body =
        T.XECase (T.XEVar pD2)
          [ T.XErasedAlternative (T.XConstructorPattern "D2" [Just f0, Just f1])
              (T.XEApp (T.XEApp (T.XEConstructor "D2")
                 (prim T.PAddDouble [T.XEVar f0, T.XEDouble 1.0]))
                 (prim T.PAddDouble [T.XEVar f1, T.XEDouble 2.0]))
          ]
      d2Prog = T.XELet fnD2 (T.XEAbs pD2 d2Body) (T.XEVar fnD2)
      fsD2 = A.analyzeWithDirect IS.empty IS.empty famD2 IM.empty d2Prog
      hintsBothDouble = IM.fromList [(702, SH.HintDouble), (703, SH.HintDouble)]
      d2PlanDouble =
        WW.planWorkerWrapperWithFacts (WW.CodegenFacts d2Facts IM.empty hintsBothDouble)
          csD2 famD2 IM.empty IS.empty IS.empty IS.empty IS.empty IM.empty fsD2 d2Prog
      d2PlanPoly =
        WW.planWorkerWrapperWithFacts (WW.CodegenFacts d2Facts IM.empty IM.empty)
          csD2 famD2 IM.empty IS.empty IS.empty IS.empty IS.empty IM.empty fsD2 d2Prog
      d2ParamReps plan =
        case WW.lookupWorkerSpec plan fnD2 of
          Just spec ->
            case WW.wsParams spec of
              [WW.ParamUnboxedProd _ _ _ flds] -> map (\(_, _, r) -> H.unpack (Core.coreRepLlvmType r)) flds
              _ -> []
          Nothing -> []
      d2PolyBody =
        T.XECase (T.XEVar pD2)
          [ T.XErasedAlternative (T.XConstructorPattern "D2" [Just f0, Just f1])
              (T.XEApp (T.XEApp (T.XEConstructor "D2") (T.XEVar f1)) (T.XEVar f0))
          ]
      d2PolyProg = T.XELet fnD2 (T.XEAbs pD2 d2PolyBody) (T.XEVar fnD2)
      fsD2Poly = A.analyzeWithDirect IS.empty IS.empty famD2 IM.empty d2PolyProg
      d2PlanStrictPoly =
        WW.planWorkerWrapperWithFacts (WW.CodegenFacts d2Facts IM.empty IM.empty)
          csD2 famD2 IM.empty IS.empty IS.empty IS.empty IS.empty IM.empty fsD2Poly d2PolyProg
  check "Bug A: D2 !Double !Double ProdUnpack unboxes both FStrict fields to RepF64"
    ["double", "double"] (d2ParamReps d2PlanDouble)
  check "Bug A: D2 with PAddDouble infers RepF64 even without pre-erasure hints"
    ["double", "double"] (d2ParamReps d2PlanPoly)
  check "Bug A: polymorphic D2 !a !b without HintDouble stays RepPtr"
    ["ptr", "ptr"] (d2ParamReps d2PlanStrictPoly)

run :: IO ()
run = do
  constructorFactsChecks
  scalarHintChecks
  demandCounterexampleChecks
  stackSafety184Checks
  coreRepAndLintChecks
  wrapperIdsAndOptimizeRemapChecks
  workerWrapperAndCoreDemandChecks

main :: IO ()
main = run >> putStrLn "M2 foundation + Track 2B-1 checks (ConstructorFacts/wrapperIds, ScalarHint, CoreRep/CoreLint, Optimize copyInt remap, Demand/Core, WorkerWrapper, W5-1B-1, #226, #184) passed"
