{-# LANGUAGE OverloadedStrings #-}
module M3CrossCrate (run, main) where

import Control.Monad (unless)
import Data.String (fromString)
import System.Environment (getArgs)
import Prelude hiding (Either (..), Maybe (..))
import Bootstrap.Types (Either (..), Maybe (..))
import qualified Bootstrap.Data as Data
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Build as B
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.CrossCrate as CC
import qualified Bootstrap.LLVM.Demand as D
import qualified Bootstrap.LLVM.Library as Library
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Runtime as Runtime
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Types as T
import qualified MLF.Host.Base as H

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check label expected actual =
  unless (expected == actual) $
    fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

name :: H.Int -> String -> T.XName
name i hint = T.XName i (fromString hint)

lamPtr :: T.XName -> IR.CoreExpr -> IR.CoreExpr
lamPtr n = IR.CLam n IR.RepPtr

lamRep :: T.XName -> IR.RuntimeRep -> IR.CoreExpr -> IR.CoreExpr
lamRep = IR.CLam

app :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
app = IR.CApp

apps :: IR.CoreExpr -> [IR.CoreExpr] -> IR.CoreExpr
apps = foldl IR.CApp

letPtr :: T.XName -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
letPtr n = IR.CLet n IR.RepPtr

prim :: T.Primitive -> [IR.CoreExpr] -> IR.CoreExpr
prim p = foldl IR.CApp (IR.CPrim p)

ctorApp :: String -> [IR.CoreExpr] -> IR.CoreExpr
ctorApp c = foldl IR.CApp (IR.CCon (fromString c))

isInfixOf :: String -> String -> Bool
isInfixOf needle haystack
  | null needle = True
  | otherwise = go haystack
  where
    nLen = length needle
    go [] = False
    go s@(_ : xs) = take nLen s == needle || go xs

countOccurrences :: String -> String -> Int
countOccurrences needle haystack
  | null needle = 0
  | otherwise = go haystack
  where
    nLen = length needle
    go [] = 0
    go s@(_ : xs)
      | take nLen s == needle = 1 + go (drop nLen s)
      | otherwise = go xs

listDecls :: [T.DataDecl]
listDecls =
  [ T.DataDecl "M3List" ["a"]
      [ T.ConstructorDecl "M3Nil" []
      , T.ConstructorDecl "M3Cons" [T.Parameter "a", T.Applied "M3List" [T.Parameter "a"]]
      ]
  , T.DataDecl "M3Pair" ["a", "b"]
      [ T.ConstructorDecl "M3Pair" [T.Parameter "a", T.Parameter "b"]
      ]
  ]

listTags :: T.Map H.String (H.Int, H.Int)
listTags =
  M.fromList H.v_compareString
    [ ("M3Nil", (100, 0))
    , ("M3Cons", (101, 2))
    , ("M3Pair", (102, 2))
    ]

listFamilies :: T.Map H.String (H.Int, H.Int)
listFamilies =
  Codegen.familyExhaustiveness [["M3Nil", "M3Cons"], ["M3Pair"]]

listPlans :: T.Map H.Int (H.Int, H.Int, B.CaseDispatch)
listPlans =
  Codegen.familyPlans listTags [["M3Nil", "M3Cons"], ["M3Pair"]]

listDataEnv :: T.DataEnv
listDataEnv =
  case Data.validateDeclarations listDecls of
    Left err -> error ("listDecls invalid: " ++ H.unpack err)
    Right env -> env

mkListExpr :: [IR.CoreExpr] -> IR.CoreExpr
mkListExpr = foldr (\h t -> ctorApp "M3Cons" [h, t]) (ctorApp "M3Nil" [])

evalInt :: IR.CoreExpr -> H.Int
evalInt expr =
  case Runtime.integer (Runtime.evaluate listDataEnv (Runtime.REnv M.empty) expr) of
    Left err -> error ("interpreter int failed: " ++ H.unpack err)
    Right n -> n

evalDouble :: IR.CoreExpr -> Double
evalDouble expr =
  case Runtime.floating (Runtime.evaluate listDataEnv (Runtime.REnv M.empty) expr) of
    Left err -> error ("interpreter double failed: " ++ H.unpack err)
    Right d -> d

evalExpectPanic :: IR.CoreExpr -> String
evalExpectPanic expr =
  case Runtime.evaluate listDataEnv (Runtime.REnv M.empty) expr of
    Left err -> H.unpack err
    Right _ -> error "expected interpreter panic, but succeeded"

-- Check that all binder IDs in a CoreExpr are pairwise distinct (C2 uniqueness invariant).
collectDuplicateBinderIds :: IR.CoreExpr -> [H.Int]
collectDuplicateBinderIds root = reverse (snd (go IS.empty [] root))
  where
    addOne (seen, dups) n =
      let nid = IR.xNameId n
       in if IS.member nid seen
            then (seen, nid : dups)
            else (IS.insert nid seen, dups)
    addMany st = foldl addOne st
    go seen dups expr =
      case expr of
        IR.CLam p _ body ->
          let (s1, d1) = addOne (seen, dups) p
           in go s1 d1 body
        IR.CApp fn arg ->
          let (s1, d1) = go seen dups fn
           in go s1 d1 arg
        IR.CLet n _ rhs body ->
          let (s1, d1) = go seen dups rhs
              (s2, d2) = addOne (s1, d1) n
           in go s2 d2 body
        IR.CLetRec defs body ->
          let (s1, d1) = addMany (seen, dups) (map (\(n, _, _) -> n) defs)
              (s2, d2) = foldl (\(sa, da) (_, _, r) -> go sa da r) (s1, d1) defs
           in go s2 d2 body
        IR.CJoin _ j ps rhs body ->
          let (s1, d1) = addOne (seen, dups) j
              (s2, d2) = addMany (s1, d1) (map snd ps)
              (s3, d3) = go s2 d2 rhs
           in go s3 d3 body
        IR.CJoinRec _ defs body ->
          let (s1, d1) = addMany (seen, dups) (map (\(j, _, _) -> j) defs)
              (s2, d2) =
                foldl
                  (\(sa, da) (_, ps, r) ->
                     let (sb, db) = addMany (sa, da) (map snd ps)
                      in go sb db r)
                  (s1, d1)
                  defs
           in go s2 d2 body
        IR.CJump _ args ->
          foldl (\(sa, da) a -> go sa da a) (seen, dups) args
        IR.CCase scrut mb _ alts ->
          let (s1, d1) = go seen dups scrut
              (s2, d2) = case mb of { Nothing -> (s1, d1); Just n -> addOne (s1, d1) n }
           in foldl
                (\(sa, da) (IR.CoreAlt pat b) ->
                   let (sb, db) = addMany (sa, da) (IR.patternNames pat)
                    in go sb db b)
                (s2, d2)
                alts
        _ -> (seen, dups)

-- Template 1: 1-pos prefix self-recursive foldlStrict (f -> go acc xs).
-- Shape: CLam f (CLetRec [(go, CLam acc (CLam xs (case xs of Nil -> acc; Cons h t -> seq (f acc h) (go (f acc h) t))))] go)
-- Uses let next = f acc h in seq next (go next t) so f is evaluated once per element.
foldlStrictTemplate :: CC.ImportedHofTemplate
foldlStrictTemplate =
  let pF = name 1 "f"
      nGo = name 2 "go"
      pAcc = name 3 "acc"
      pXs = name 4 "xs"
      pH = name 5 "h"
      pT = name 6 "t"
      nNext = name 7 "next"
      goRhs =
        lamPtr pAcc
          (lamPtr pXs
            (IR.CCase (IR.CVar pXs) Nothing IR.RepPtr
              [ IR.CoreAlt (T.XConstructorPattern "M3Nil" []) (IR.CVar pAcc)
              , IR.CoreAlt (T.XConstructorPattern "M3Cons" [Just pH, Just pT])
                  (letPtr nNext
                    (apps (IR.CVar pF) [IR.CVar pAcc, IR.CVar pH])
                    (IR.mkSeqCore IR.RepPtr (IR.CVar nNext)
                      (apps (IR.CVar nGo) [IR.CVar nNext, IR.CVar pT])))
              ]))
      body = lamPtr pF (IR.CLetRec [(nGo, IR.RepPtr, goRhs)] (IR.CVar nGo))
      nodes = 96 - IR.remainingSize 96 body
   in CC.ImportedHofTemplate "Std.foldlStrict" 3 nodes (IS.singleton 0) body

-- Template 2: 2-pos SAT wrapperModeA (outer CLam f, g, acc, xs + inner helper CLet + CLetRec).
-- Computes: go acc xs where each step does acc' = f acc (g h), strictly.
combineFoldWrapperModeATemplate :: CC.ImportedHofTemplate
combineFoldWrapperModeATemplate =
  let pF = name 11 "f"
      pG = name 12 "g"
      pAcc0 = name 13 "acc0"
      pXs0 = name 14 "xs0"
      nHelper = name 15 "step"
      pA = name 16 "a"
      pX = name 17 "x"
      nGo = name 18 "go"
      pAcc = name 19 "acc"
      pXs = name 20 "xs"
      pH = name 21 "h"
      pT = name 22 "t"
      nNext = name 23 "next"
      helperRhs =
        lamPtr pA (lamPtr pX (apps (IR.CVar pF) [IR.CVar pA, app (IR.CVar pG) (IR.CVar pX)]))
      goRhs =
        lamPtr pAcc
          (lamPtr pXs
            (IR.CCase (IR.CVar pXs) Nothing IR.RepPtr
              [ IR.CoreAlt (T.XConstructorPattern "M3Nil" []) (IR.CVar pAcc)
              , IR.CoreAlt (T.XConstructorPattern "M3Cons" [Just pH, Just pT])
                  (letPtr nNext
                    (apps (IR.CVar nHelper) [IR.CVar pAcc, IR.CVar pH])
                    (IR.mkSeqCore IR.RepPtr (IR.CVar nNext)
                      (apps (IR.CVar nGo) [IR.CVar nNext, IR.CVar pT])))
              ]))
      body =
        lamPtr pF
          (lamPtr pG
            (lamPtr pAcc0
              (lamPtr pXs0
                (letPtr nHelper helperRhs
                  (IR.CLetRec [(nGo, IR.RepPtr, goRhs)]
                    (apps (IR.CVar nGo) [IR.CVar pAcc0, IR.CVar pXs0]))))))
      nodes = 96 - IR.remainingSize 96 body
   in CC.ImportedHofTemplate "Std.combineFold" 4 nodes (IS.fromList [0, 1]) body

-- Template 3: direct 2-pos SAT HOF calling BOTH f and g directly in loop body (no helper indirection).
-- Used to verify 0 @mlf_apply1 + CJoinRec fusion for 2-pos SAT!
combineFoldDirect2PosTemplate :: CC.ImportedHofTemplate
combineFoldDirect2PosTemplate =
  let pF = name 31 "f"
      pG = name 32 "g"
      pAcc0 = name 33 "acc0"
      pXs0 = name 34 "xs0"
      nGo = name 35 "go"
      pAcc = name 36 "acc"
      pXs = name 37 "xs"
      pH = name 38 "h"
      pT = name 39 "t"
      nMapped = name 40 "mapped"
      nNext = name 41 "next"
      goRhs =
        lamPtr pAcc
          (lamPtr pXs
            (IR.CCase (IR.CVar pXs) Nothing IR.RepPtr
              [ IR.CoreAlt (T.XConstructorPattern "M3Nil" []) (IR.CVar pAcc)
              , IR.CoreAlt (T.XConstructorPattern "M3Cons" [Just pH, Just pT])
                  (letPtr nMapped (app (IR.CVar pG) (IR.CVar pH))
                    (letPtr nNext (apps (IR.CVar pF) [IR.CVar pAcc, IR.CVar nMapped])
                      (IR.mkSeqCore IR.RepPtr (IR.CVar nNext)
                        (apps (IR.CVar nGo) [IR.CVar nNext, IR.CVar pT]))))
              ]))
      body =
        lamPtr pF
          (lamPtr pG
            (lamPtr pAcc0
              (lamPtr pXs0
                (IR.CLetRec [(nGo, IR.RepPtr, goRhs)]
                  (apps (IR.CVar nGo) [IR.CVar pAcc0, IR.CVar pXs0])))))
      nodes = 96 - IR.remainingSize 96 body
   in CC.ImportedHofTemplate "Std.combineFoldDirect" 4 nodes (IS.fromList [0, 1]) body

-- Template 4: Calls static param f TWICE inside body (for C2 binder uniqueness).
applyTwiceSumTemplate :: CC.ImportedHofTemplate
applyTwiceSumTemplate =
  let pF = name 51 "f"
      pX = name 52 "x"
      pY = name 53 "y"
      body =
        lamPtr pF
          (lamPtr pX
            (lamPtr pY
              (prim T.PAddInt [app (IR.CVar pF) (IR.CVar pX), app (IR.CVar pF) (IR.CVar pY)])))
      nodes = 96 - IR.remainingSize 96 body
   in CC.ImportedHofTemplate "Std.applyTwiceSum" 3 nodes (IS.singleton 0) body

-- Template 5: Uses static param f BOTH in a saturated call (f h) AND escaping in M3Pair f acc (for C8).
escapingStaticTemplate :: CC.ImportedHofTemplate
escapingStaticTemplate =
  let pF = name 61 "f"
      pAcc0 = name 62 "acc0"
      pXs0 = name 63 "xs0"
      nGo = name 64 "go"
      pAcc = name 65 "acc"
      pXs = name 66 "xs"
      pH = name 67 "h"
      pT = name 68 "t"
      nNext = name 69 "next"
      goRhs =
        lamPtr pAcc
          (lamPtr pXs
            (IR.CCase (IR.CVar pXs) Nothing IR.RepPtr
              [ IR.CoreAlt (T.XConstructorPattern "M3Nil" [])
                  (ctorApp "M3Pair" [IR.CVar pF, IR.CVar pAcc])
              , IR.CoreAlt (T.XConstructorPattern "M3Cons" [Just pH, Just pT])
                  (letPtr nNext (prim T.PAddInt [IR.CVar pAcc, app (IR.CVar pF) (IR.CVar pH)])
                    (IR.mkSeqCore IR.RepPtr (IR.CVar nNext)
                      (apps (IR.CVar nGo) [IR.CVar nNext, IR.CVar pT])))
              ]))
      body =
        lamPtr pF
          (lamPtr pAcc0
            (lamPtr pXs0
              (IR.CLetRec [(nGo, IR.RepPtr, goRhs)]
                (apps (IR.CVar nGo) [IR.CVar pAcc0, IR.CVar pXs0]))))
      nodes = 96 - IR.remainingSize 96 body
   in CC.ImportedHofTemplate "Std.escapingFold" 3 nodes (IS.singleton 0) body

-- Helper: build a dynamic range list worker [lo..hi] in CoreExpr (prevents Clang constant-folding).
withBuildRange :: T.XName -> IR.CoreExpr -> IR.CoreExpr
withBuildRange nBuild body =
  let pLo = name 401 "lo"
      pHi = name 402 "hi"
      pAcc = name 403 "acc"
      rhs =
        lamPtr pLo
          (lamPtr pHi
            (lamPtr pAcc
              (prim T.PIfThenElse
                [ prim T.PLtInt [IR.CVar pHi, IR.CVar pLo]
                , IR.CVar pAcc
                , apps (IR.CVar nBuild)
                    [ IR.CVar pLo
                    , prim T.PSubInt [IR.CVar pHi, IR.CInt 1]
                    , ctorApp "M3Cons" [IR.CVar pHi, IR.CVar pAcc]
                    ]
                ])))
   in IR.CLetRec [(nBuild, IR.RepPtr, rhs)] body

emitStandaloneLL :: Bool -> WW.CodegenFacts -> IR.CoreExpr -> Either String String
emitStandaloneLL isIO facts expr =
  case Codegen.generatePreparedProgramWithFamiliesFacts facts listFamilies True S.empty listTags listPlans expr of
    Left err -> Left (H.unpack err)
    Right (entry, codeLines) ->
      let header = ["; Generated from M3CrossCrate.", "source_filename = \"m3\"", ""]
          allLines = header ++ codeLines ++ LLVM.entryCode entry isIO
       in Right (concatMap (\l -> H.unpack l ++ "\n") allLines)

-- Build Native Case 1: 1-pos foldlStrict hot loop over dynamic range [1..1000]
-- with (\a x -> a + (x * 2 + 1)). Expected sum = sum_{x=1..1000} (2x+1) = 1002000.
buildNativeCase1 :: (IR.CoreExpr, IR.CoreExpr, CC.CrossCrateStats)
buildNativeCase1 =
  let impFold = name 500 "imp_foldlStrict"
      nBuild = name 501 "buildRange"
      nRun = name 502 "runSum"
      pN = name 503 "n"
      pA = name 504 "a"
      pX = name 505 "x"
      stepLam =
        lamPtr pA
          (lamPtr pX
            (prim T.PAddInt [IR.CVar pA, prim T.PAddInt [prim T.PMulInt [IR.CVar pX, IR.CInt 2], IR.CInt 1]]))
      runRhs =
        lamPtr pN
          (apps (IR.CVar impFold)
            [ stepLam
            , IR.CInt 0
            , apps (IR.CVar nBuild) [IR.CInt 1, IR.CVar pN, ctorApp "M3Nil" []]
            ])
      progWithImp = withBuildRange nBuild (letPtr nRun runRhs (app (IR.CVar nRun) (IR.CInt 1000)))
      -- Reference program with impFold bound directly to foldlStrictTemplate body for interpreter parity.
      refProg = letPtr impFold (CC.ihtBody foldlStrictTemplate) progWithImp
      tplMap = IM.singleton (IR.xNameId impFold) foldlStrictTemplate
      (specProg, stats) = CC.specializeCrossCrate 4 tplMap IM.empty progWithImp
   in (refProg, specProg, stats)

-- Build Native Case 2: 2-pos SAT combineFoldDirect over dynamic range [1..500]
-- with f = (\a x -> a + x), g = (\x -> x * 3 + 2).
-- Expected = sum_{x=1..500} (3x + 2) = 3 * 500 * 501 / 2 + 1000 = 376750.
buildNativeCase2 :: (IR.CoreExpr, IR.CoreExpr, CC.CrossCrateStats)
buildNativeCase2 =
  let impComb = name 510 "imp_combineFoldDirect"
      nBuild = name 511 "buildRange"
      nRun = name 512 "runComb"
      pN = name 513 "n"
      pA = name 514 "a"
      pX = name 515 "x"
      pY = name 516 "y"
      fLam = lamPtr pA (lamPtr pX (prim T.PAddInt [IR.CVar pA, IR.CVar pX]))
      gLam = lamPtr pY (prim T.PAddInt [prim T.PMulInt [IR.CVar pY, IR.CInt 3], IR.CInt 2])
      runRhs =
        lamPtr pN
          (apps (IR.CVar impComb)
            [ fLam
            , gLam
            , IR.CInt 0
            , apps (IR.CVar nBuild) [IR.CInt 1, IR.CVar pN, ctorApp "M3Nil" []]
            ])
      progWithImp = withBuildRange nBuild (letPtr nRun runRhs (app (IR.CVar nRun) (IR.CInt 500)))
      refProg = letPtr impComb (CC.ihtBody combineFoldDirect2PosTemplate) progWithImp
      tplMap = IM.singleton (IR.xNameId impComb) combineFoldDirect2PosTemplate
      (specProg, stats) = CC.specializeCrossCrate 4 tplMap IM.empty progWithImp
   in (refProg, specProg, stats)

-- Build Native Case 3 (C4): Polymorphic RepPtr foldlStrict x monomorphic RepDouble lambda.
-- sum [1.0, 2.0, 3.0, 4.0] with (\a::Double x::Double -> a + x * 0.5) = 5.0.
buildNativeCase3Double :: (IR.CoreExpr, IR.CoreExpr, CC.CrossCrateStats)
buildNativeCase3Double =
  let impFold = name 520 "imp_foldlStrict_dbl"
      nRun = name 521 "runDbl"
      pXs = name 522 "xs"
      pA = name 523 "a"
      pX = name 524 "x"
      dblLam =
        lamRep pA IR.RepDouble
          (lamRep pX IR.RepDouble
            (prim T.PAddDouble [IR.CVar pA, prim T.PMulDouble [IR.CVar pX, IR.CDouble 0.5]]))
      runRhs = lamPtr pXs (apps (IR.CVar impFold) [dblLam, IR.CDouble 0.0, IR.CVar pXs])
      xsVal = mkListExpr [IR.CDouble 1.0, IR.CDouble 2.0, IR.CDouble 3.0, IR.CDouble 4.0]
      progWithImp = letPtr nRun runRhs (app (IR.CVar nRun) xsVal)
      refProg = letPtr impFold (CC.ihtBody foldlStrictTemplate) progWithImp
      tplMap = IM.singleton (IR.xNameId impFold) foldlStrictTemplate
      (specProg, stats) = CC.specializeCrossCrate 4 tplMap IM.empty progWithImp
   in (refProg, specProg, stats)

-- Build Native Case 4 (C6): Over-applied imported worker with strict_order=[1,0] + barrierAfter.
-- Evaluates seq (impF (panic "A") (panic "B") (panic "C")) (panic "D") -> MUST panic "B"!
buildNativeCase4PanicOrder :: (IR.CoreExpr, WW.CodegenFacts)
buildNativeCase4PanicOrder =
  let impF = name 530 "imp_strict10"
      p0 = name 531 "x0"
      p1 = name 532 "x1"
      p2 = name 533 "x2"
      -- Actual runtime implementation of impF (arity 2, forces p1 then p0, returns \x2 -> 42).
      impFRhs =
        lamPtr p0
          (lamPtr p1
            (IR.mkSeqCore IR.RepPtr (IR.CVar p1)
              (IR.mkSeqCore IR.RepPtr (IR.CVar p0)
                (lamPtr p2 (IR.CInt 42)))))
      nCaller = name 534 "caller"
      pA = name 535 "a"
      pB = name 536 "b"
      pC = name 537 "c"
      pD = name 538 "d"
      callerRhs =
        lamPtr pA
          (lamPtr pB
            (lamPtr pC
              (lamPtr pD
                (IR.mkSeqCore IR.RepPtr
                  (apps (IR.CVar impF) [IR.CVar pA, IR.CVar pB, IR.CVar pC])
                  (IR.CVar pD)))))
      prog =
        letPtr impF impFRhs
          (letPtr nCaller callerRhs
            (apps (IR.CVar nCaller)
              [ prim T.PPanic [IR.CString "A"]
              , prim T.PPanic [IR.CString "B"]
              , prim T.PPanic [IR.CString "C"]
              , prim T.PPanic [IR.CString "D"]
              ]))
      facts = WW.withImportDemands (IM.singleton (IR.xNameId impF) (2, [1, 0])) WW.emptyCodegenFacts
   in (prog, facts)

coreAndSpecializationChecks :: IO ()
coreAndSpecializationChecks = do
  -- 1. 1-pos foldlStrict: specialization -> Core.optimizeProgramCore -> CJoinRec + 0 @mlf_apply1 + parity!
  let (ref1, spec1, stats1) = buildNativeCase1
  check "1-pos foldlStrict: specCount == 1" 1 (CC.ccsSpecCount stats1)
  check "1-pos foldlStrict: skippedByBudget == 0" 0 (CC.ccsSkippedByBudget stats1)
  check "1-pos foldlStrict: closed after spec (impFold eliminated)" True (S.null (IR.free spec1))
  case Core.optimizeProgramCore True IS.empty spec1 of
    Left err -> fail ("1-pos foldlStrict CoreLint failed: " ++ H.unpack err)
    Right opt1 ->
      check "1-pos foldlStrict: fused into CJoinRec" True (IR.hasJoinRec opt1)
  case emitStandaloneLL False WW.emptyCodegenFacts spec1 of
    Left err -> fail ("1-pos foldlStrict LLVM codegen failed: " ++ err)
    Right ir1 -> do
      check "1-pos foldlStrict: LLVM IR has joinrec loop" True (isInfixOf "joinrec." ir1)
      check "1-pos foldlStrict: LLVM IR has 0 @mlf_apply1 calls" 0 (countOccurrences "call ptr @mlf_apply1(" ir1)
  check "1-pos foldlStrict: interpreter parity (spec == ref)" (evalInt ref1) (evalInt spec1)
  check "1-pos foldlStrict: exact sum value" 1002000 (evalInt spec1)

  -- 2. 2-pos SAT direct + wrapperModeA
  let (ref2, spec2, stats2) = buildNativeCase2
  check "2-pos SAT direct: specCount == 1" 1 (CC.ccsSpecCount stats2)
  check "2-pos SAT direct: closed after spec" True (S.null (IR.free spec2))
  case Core.optimizeProgramCore True IS.empty spec2 of
    Left err -> fail ("2-pos SAT direct CoreLint failed: " ++ H.unpack err)
    Right opt2 ->
      check "2-pos SAT direct: fused into CJoinRec" True (IR.hasJoinRec opt2)
  case emitStandaloneLL False WW.emptyCodegenFacts spec2 of
    Left err -> fail ("2-pos SAT direct LLVM codegen failed: " ++ err)
    Right ir2 -> do
      check "2-pos SAT direct: LLVM IR has joinrec loop" True (isInfixOf "joinrec." ir2)
      check "2-pos SAT direct: LLVM IR has 0 @mlf_apply1 calls" 0 (countOccurrences "call ptr @mlf_apply1(" ir2)
  check "2-pos SAT direct: interpreter parity (spec == ref)" (evalInt ref2) (evalInt spec2)
  check "2-pos SAT direct: exact value" 376750 (evalInt spec2)

  -- wrapperModeA (outer CLams + inner helper CLet + CLetRec)
  let impWrap = name 600 "imp_wrapperModeA"
      pWa = name 601 "wa"
      pWx = name 602 "wx"
      pWy = name 603 "wy"
      wCall =
        apps (IR.CVar impWrap)
          [ lamPtr pWa (lamPtr pWx (prim T.PAddInt [IR.CVar pWa, IR.CVar pWx]))
          , lamPtr pWy (prim T.PMulInt [IR.CVar pWy, IR.CInt 10])
          , IR.CInt 5
          , mkListExpr [IR.CInt 1, IR.CInt 2, IR.CInt 3]
          ]
      wRef = letPtr impWrap (CC.ihtBody combineFoldWrapperModeATemplate) wCall
      (wSpec, wStats) = CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impWrap) combineFoldWrapperModeATemplate) IM.empty wCall
  check "wrapperModeA: specCount == 1" 1 (CC.ccsSpecCount wStats)
  check "wrapperModeA: closed after spec" True (S.null (IR.free wSpec))
  case Core.coreLint wSpec of
    Left err -> fail ("wrapperModeA CoreLint failed: " ++ H.unpack err)
    Right () -> pure ()
  check "wrapperModeA: interpreter parity (5 + 10 + 20 + 30 = 65)" (evalInt wRef) (evalInt wSpec)
  check "wrapperModeA: exact result 65" 65 (evalInt wSpec)

  -- 3. C1: Non-WHNF static arg (panic / case / CApp thunk) on empty list MUST NOT specialize or force!
  let impC1 = name 610 "imp_c1_fold"
      c1CallPanic = apps (IR.CVar impC1) [prim T.PPanic [IR.CString "never"], IR.CInt 42, ctorApp "M3Nil" []]
      c1CallCase =
        apps (IR.CVar impC1)
          [ IR.CCase (IR.CBool True) Nothing IR.RepPtr
              [IR.CoreAlt (T.XDefaultPattern Nothing) (prim T.PPanic [IR.CString "never2"])]
          , IR.CInt 42
          , ctorApp "M3Nil" []
          ]
      tplC1 = IM.singleton (IR.xNameId impC1) foldlStrictTemplate
      (c1Spec1, c1Stats1) = CC.specializeCrossCrate 4 tplC1 IM.empty c1CallPanic
      (c1Spec2, c1Stats2) = CC.specializeCrossCrate 4 tplC1 IM.empty c1CallCase
  check "C1 panic arg: specCount == 0 (rejected)" 0 (CC.ccsSpecCount c1Stats1)
  check "C1 case arg: specCount == 0 (rejected)" 0 (CC.ccsSpecCount c1Stats2)
  check "C1 panic arg on []: evaluates lazily to 42" 42
    (evalInt (letPtr impC1 (CC.ihtBody foldlStrictTemplate) c1Spec1))
  check "C1 case arg on []: evaluates lazily to 42" 42
    (evalInt (letPtr impC1 (CC.ihtBody foldlStrictTemplate) c1Spec2))

  -- 4. C2: Multi-use static lambda with inner let -> distinct fresh binder IDs, CoreLint passes!
  let impC2 = name 620 "imp_applyTwice"
      pC2x = name 621 "x"
      nC2t = name 622 "t"
      c2Lam =
        lamPtr pC2x
          (letPtr nC2t (prim T.PAddInt [IR.CVar pC2x, IR.CInt 1])
            (prim T.PMulInt [IR.CVar nC2t, IR.CVar nC2t]))
      c2Call = apps (IR.CVar impC2) [c2Lam, IR.CInt 3, IR.CInt 4]
      c2Ref = letPtr impC2 (CC.ihtBody applyTwiceSumTemplate) c2Call
      (c2Spec, c2Stats) = CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impC2) applyTwiceSumTemplate) IM.empty c2Call
  check "C2 multi-use lambda: specCount == 1" 1 (CC.ccsSpecCount c2Stats)
  check "C2 multi-use lambda: 0 duplicate binder IDs" [] (collectDuplicateBinderIds c2Spec)
  case Core.coreLintWithReps IM.empty c2Spec of
    Left err -> fail ("C2 CoreLint failed: " ++ H.unpack err)
    Right () -> pure ()
  check "C2 multi-use lambda: interpreter parity (4^2 + 5^2 = 41)" (evalInt c2Ref) (evalInt c2Spec)
  check "C2 multi-use lambda: exact value 41" 41 (evalInt c2Spec)

  -- 5. C3: Local let function capturing variable shadowed by inner binder with SAME ID!
  -- 1-pos opaqueOnly is rejected (0 bloat, evaluates to 32); 2-pos with inline f + shadowed g
  -- specializes safely via StaticOpaqueVar (reads outer k=1, NOT inner k=99)!
  let impC3 = name 630 "imp_c3_fold"
      impC3Two = name 6300 "imp_c3_comb"
      nK = name 631 "k" -- Intentionally reused ID 631 for inner shadow!
      nF = name 632 "f"
      pC3a = name 633 "a"
      pC3x = name 634 "x"
      nG = name 635 "g"
      pC3y = name 636 "y"
      fBody = lamPtr pC3a (lamPtr pC3x (prim T.PAddInt [IR.CVar pC3a, prim T.PAddInt [IR.CVar pC3x, IR.CVar nK]]))
      c3Prog =
        letPtr nK (IR.CInt 1)
          (letPtr nF fBody
            (letPtr nK (IR.CInt 99)
              (apps (IR.CVar impC3) [IR.CVar nF, IR.CInt 0, mkListExpr [IR.CInt 10, IR.CInt 20]])))
      c3Ref = letPtr impC3 (CC.ihtBody foldlStrictTemplate) c3Prog
      (c3Spec, c3Stats) = CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impC3) foldlStrictTemplate) IM.empty c3Prog
      c3SpecClosed = letPtr impC3 (CC.ihtBody foldlStrictTemplate) c3Spec
      gBody = lamPtr pC3y (prim T.PAddInt [IR.CVar pC3y, IR.CVar nK])
      c3TwoProg =
        letPtr nK (IR.CInt 1)
          (letPtr nG gBody
            (letPtr nK (IR.CInt 99)
              (apps (IR.CVar impC3Two)
                [ lamPtr pC3a (lamPtr pC3x (prim T.PAddInt [IR.CVar pC3a, IR.CVar pC3x]))
                , IR.CVar nG
                , IR.CInt 0
                , mkListExpr [IR.CInt 10, IR.CInt 20]
                ])))
      c3TwoRef = letPtr impC3Two (CC.ihtBody combineFoldDirect2PosTemplate) c3TwoProg
      (c3TwoSpec, c3TwoStats) =
        CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impC3Two) combineFoldDirect2PosTemplate) IM.empty c3TwoProg
  check "C3 1-pos shadowed capture: rejected as opaqueOnly (0 bloat)" 0 (CC.ccsSpecCount c3Stats)
  check "C3 1-pos shadowed capture: interpreter reads outer k=1 (32)" 32 (evalInt c3SpecClosed)
  check "C3 1-pos shadowed capture: parity with ref" (evalInt c3Ref) (evalInt c3SpecClosed)
  check "C3 2-pos inline+shadowed: specialized via StaticOpaqueVar (0 capture)" 1 (CC.ccsSpecCount c3TwoStats)
  check "C3 2-pos inline+shadowed: interpreter reads outer k=1 (32, NOT 228)" 32 (evalInt c3TwoSpec)
  check "C3 2-pos inline+shadowed: parity with ref" (evalInt c3TwoRef) (evalInt c3TwoSpec)

  -- 6. C4: Polymorphic RepPtr template x monomorphic RepDouble lambda
  let (ref3, spec3, stats3) = buildNativeCase3Double
  check "C4 poly x RepDouble: specCount == 1" 1 (CC.ccsSpecCount stats3)
  case Core.optimizeProgramCore True IS.empty spec3 of
    Left err -> fail ("C4 poly x RepDouble CoreLint failed: " ++ H.unpack err)
    Right opt3 ->
      check "C4 poly x RepDouble: fused into CJoinRec" True (IR.hasJoinRec opt3)
  case emitStandaloneLL False WW.emptyCodegenFacts spec3 of
    Left err -> fail ("C4 poly x RepDouble codegen failed: " ++ err)
    Right ir3 ->
      check "C4 poly x RepDouble: 0 @mlf_apply1" 0 (countOccurrences "call ptr @mlf_apply1(" ir3)
  check "C4 poly x RepDouble: interpreter parity (5.0)" (evalDouble ref3) (evalDouble spec3)
  check "C4 poly x RepDouble: exact value 5.0" 5.0 (evalDouble spec3)

  -- 7. C5 & C6: ImportDemandSummary partial app (k < arity), over-app (k > arity),
  --    strict_order + unconditional barrierAfter, invalid summary sanitization.
  let impD = name 640 "imp_strict10"
      pA = name 641 "a"
      pB = name 642 "b"
      pC = name 643 "c"
      pD = name 644 "d"
      directMap = IM.singleton (IR.xNameId impD) (2, [1, 0])
      -- C5: partial application k = 1 < 2 -> EntryDemand [] True (0 arg demand!)
      partialExpr =
        letPtr (name 645 "pap") (app (IR.CVar impD) (IR.CVar pA))
          (IR.mkSeqCore IR.RepPtr (IR.CVar (name 645 "pap")) (IR.CInt 42))
      aPartial = A.entryDemandWith IS.empty M.empty directMap M.empty M.empty partialExpr
      dPartial = D.orderedDemandInWithWrappers IM.empty D.PureValue IS.empty M.empty directMap M.empty M.empty partialExpr
  check "C5 Analysis partial app: 0 demanded names" [] (map IR.xNameId (A.demandNames aPartial))
  check "C5 Analysis partial app: complete == True (WHNF PAP)" True (A.demandComplete aPartial)
  check "C5 Demand partial app: 0 demanded names" [] (map IR.xNameId (A.demandNames dPartial))
  check "C5 Demand partial app: complete == True (WHNF PAP)" True (A.demandComplete dPartial)

  -- C6: over-application k = 3 > arity 2 -> demands [pB, pA] in strict_order [1,0], then BARRIER (complete=False), NEVER pC or pD!
  let overExpr =
        IR.mkSeqCore IR.RepPtr
          (apps (IR.CVar impD) [IR.CVar pA, IR.CVar pB, IR.CVar pC])
          (IR.CVar pD)
      aOver = A.entryDemandWith IS.empty M.empty directMap M.empty M.empty overExpr
      dOver = D.orderedDemandInWithWrappers IM.empty D.PureValue IS.empty M.empty directMap M.empty M.empty overExpr
  check "C6 Analysis over-app: strict_order [1,0] -> [b, a]" [IR.xNameId pB, IR.xNameId pA]
    (map IR.xNameId (A.demandNames aOver))
  check "C6 Analysis over-app: unconditional barrierAfter (complete == False)" False (A.demandComplete aOver)
  check "C6 Demand over-app: strict_order [1,0] -> [b, a]" [IR.xNameId pB, IR.xNameId pA]
    (map IR.xNameId (A.demandNames dOver))
  check "C6 Demand over-app: unconditional barrierAfter (complete == False)" False (A.demandComplete dOver)

  -- C6 WorkerWrapper + sanitizeImportDemandSummary negative controls
  check "C6 sanitize arity <= 0 rejected" True
    (case CC.sanitizeImportDemandSummary (CC.ImportDemandSummary 0 [0]) of { Nothing -> True; Just _ -> False })
  check "C6 sanitize out-of-range truncates at barrier" [(2, [1])]
    (case CC.sanitizeImportDemandSummary (CC.ImportDemandSummary 2 [1, 99, 0]) of
       Nothing -> []
       Just (a, ord) -> [(a, ord)])
  let (c6Prog, c6Facts) = buildNativeCase4PanicOrder
  check "C6 interpreter panic order: triggers B first" "B" (evalExpectPanic c6Prog)
  case emitStandaloneLL False c6Facts c6Prog of
    Left err -> fail ("C6 panic-order codegen failed: " ++ err)
    Right _ -> pure ()

  -- 8. C7: Hard budgets (specCap = min(64, max(8, w*3/100)), addedNodes <= 4096), depth <= 1,
  --    and deterministic ordering invariant under shuffled IntMap key order.
  let impH1 = name 650 "imp_hof_A"
      impH2 = name 651 "imp_hof_B"
      tplA = CC.ImportedHofTemplate "A.foldlStrict" 3 (CC.ihtNodeCount foldlStrictTemplate) (IS.singleton 0) (CC.ihtBody foldlStrictTemplate)
      tplB = CC.ImportedHofTemplate "B.foldlStrict" 3 (CC.ihtNodeCount foldlStrictTemplate) (IS.singleton 0) (CC.ihtBody foldlStrictTemplate)
      mkSite hof idx =
        let pa = name (7000 + idx * 2) "a"
            px = name (7001 + idx * 2) "x"
         in apps (IR.CVar hof) [lamPtr pa (lamPtr px (prim T.PAddInt [IR.CVar pa, IR.CVar px])), IR.CInt idx, ctorApp "M3Nil" []]
      twentySites =
        foldl (\acc idx -> prim T.PAddInt [acc, mkSite (if even idx then impH1 else impH2) idx])
          (IR.CInt 0)
          [1 .. 20]
      tplMapAB = IM.fromList [(IR.xNameId impH1, tplA), (IR.xNameId impH2, tplB)]
      tplMapBA = IM.fromList [(IR.xNameId impH2, tplB), (IR.xNameId impH1, tplA)]
      (specAB, statsAB) = CC.specializeCrossCrate 10 tplMapAB IM.empty twentySites
      (specBA, statsBA) = CC.specializeCrossCrate 10 tplMapBA IM.empty twentySites
  check "C7 specCap(10) == 8" 8 (CC.crateSpecCap 10)
  check "C7 specCap(1000) == 30" 30 (CC.crateSpecCap 1000)
  check "C7 specCap(5000) == 64" 64 (CC.crateSpecCap 5000)
  check "C7 20 sites with cap 8: specCount == 8" 8 (CC.ccsSpecCount statsAB)
  check "C7 20 sites with cap 8: skipped == 12" 12 (CC.ccsSkippedByBudget statsAB)
  check "C7 determinism: shuffled IntMap yields identical specCount" (CC.ccsSpecCount statsAB) (CC.ccsSpecCount statsBA)
  check "C7 determinism: shuffled IntMap yields structurally & binder-ID identical CoreExpr" True
    (IR.equalCoreWith (\p q -> P.primitiveCode p == P.primitiveCode q) True specAB specBA)

  -- C7 4096-node budget cap check (4 distinct heavy 85-node templates x 15 sites = 60 sites <= perTemplateCap 16 each,
  -- with workerCount=5000 -> specCap=64, so 4096-node cap fires independently of perTemplateCap!)
  let impHv1 = name 652 "imp_heavy_1"
      impHv2 = name 653 "imp_heavy_2"
      impHv3 = name 654 "imp_heavy_3"
      impHv4 = name 655 "imp_heavy_4"
      mkHeavy k = CC.ImportedHofTemplate k 3 85 (IS.singleton 0) (CC.ihtBody foldlStrictTemplate)
      heavyMap = IM.fromList
        [ (IR.xNameId impHv1, mkHeavy "Heavy1.fold")
        , (IR.xNameId impHv2, mkHeavy "Heavy2.fold")
        , (IR.xNameId impHv3, mkHeavy "Heavy3.fold")
        , (IR.xNameId impHv4, mkHeavy "Heavy4.fold")
        ]
      heavyCycle idx = case mod idx 4 of { 0 -> impHv1; 1 -> impHv2; 2 -> impHv3; _ -> impHv4 }
      sixtySites =
        foldl (\acc idx -> prim T.PAddInt [acc, mkSite (heavyCycle idx) idx]) (IR.CInt 0) [1 .. 60]
      (_, statsHeavy) = CC.specializeCrossCrate 5000 heavyMap IM.empty sixtySites
  check "C7 4096-node cap: addedNodes <= 4096" True (CC.ccsAddedNodes statsHeavy <= 4096)
  check "C7 4096-node cap: skippedByBudget > 0" True (CC.ccsSkippedByBudget statsHeavy > 0)
  check "C7 4096-node cap: specCount > 32 and < 60 (hit node cap, not perTemplateCap)" True
    (CC.ccsSpecCount statsHeavy > 32 && CC.ccsSpecCount statsHeavy < 60)

  -- C7 Loop priority + perTemplateCap check: 1 impH2 inside CLetRec MUST beat 10 impH1 outside
  -- (cap=8, perTemplateCap=6 -> 1 impH2 + 6 impH1 = 7 specs)!
  let nLoop = name 660 "loopFn"
      pLn = name 661 "ln"
      loopProg =
        IR.CLetRec
          [(nLoop, IR.RepPtr, lamPtr pLn (prim T.PAddInt [IR.CVar pLn, mkSite impH2 99]))]
          (foldl (\acc idx -> prim T.PAddInt [acc, mkSite impH1 idx]) (app (IR.CVar nLoop) (IR.CInt 0)) [1 .. 10])
      (specLoop, statsLoop) = CC.specializeCrossCrate 10 tplMapAB IM.empty loopProg
  check "C7 loop priority + perTemplateCap: specCount == 7 (1 loop + 6 cap)" 7 (CC.ccsSpecCount statsLoop)
  -- impH2 only appeared inside the CLetRec loop, so its free var MUST be completely eliminated!
  check "C7 loop priority: loop-internal impH2 won budget and disappeared from free vars" False
    (S.member IR.compareXName impH2 (IR.free specLoop))

  -- C7 depth <= 1 check: outer HOF whose static CLam arg contains an inner HOF call
  -- MUST NOT explode (inner spec enlarges static arg past 48 nodes -> outer falls back cleanly).
  let impOuter = name 662 "imp_outer"
      impInner = name 663 "imp_inner"
      pOuterAcc = name 664 "oa"
      pOuterXs = name 665 "oxs"
      pInnerA = name 666 "ia"
      pInnerX = name 667 "ix"
      nestedLam =
        lamPtr pOuterAcc
          (lamPtr pOuterXs
            (prim T.PAddInt
              [ IR.CVar pOuterAcc
              , apps (IR.CVar impInner)
                  [ lamPtr pInnerA (lamPtr pInnerX (prim T.PAddInt [IR.CVar pInnerA, IR.CVar pInnerX]))
                  , IR.CInt 0
                  , IR.CVar pOuterXs
                  ]
              ]))
      nestedProg =
        apps (IR.CVar impOuter)
          [ nestedLam
          , IR.CInt 0
          , mkListExpr [mkListExpr [IR.CInt 1, IR.CInt 2], mkListExpr [IR.CInt 3, IR.CInt 4]]
          ]
      nestedTpls = IM.fromList
        [ (IR.xNameId impOuter, foldlStrictTemplate)
        , (IR.xNameId impInner, foldlStrictTemplate)
        ]
      (nestedSpec, nestedStats) = CC.specializeCrossCrate 4 nestedTpls IM.empty nestedProg
      nestedRef =
        letPtr impOuter (CC.ihtBody foldlStrictTemplate)
          (letPtr impInner (CC.ihtBody foldlStrictTemplate) nestedProg)
      nestedSpecClosed =
        letPtr impOuter (CC.ihtBody foldlStrictTemplate)
          (letPtr impInner (CC.ihtBody foldlStrictTemplate) nestedSpec)
  check "C7 depth<=1 nested HOF: inner spec fired, no unbounded nesting" True (CC.ccsSpecCount nestedStats >= 1 && CC.ccsSpecCount nestedStats <= 2)
  check "C7 depth<=1 nested HOF: interpreter parity (1+2+3+4 = 10)" (evalInt nestedRef) (evalInt nestedSpecClosed)
  check "C7 depth<=1 nested HOF: exact value 10" 10 (evalInt nestedSpecClosed)

  -- 9. C8: Escaping/unsaturated static CLam bound ONCE outside CLetRec!
  let impC8 = name 670 "imp_escaping"
      pC8x = name 671 "x"
      c8Call = apps (IR.CVar impC8) [lamPtr pC8x (prim T.PAddInt [IR.CVar pC8x, IR.CInt 10]), IR.CInt 1, mkListExpr [IR.CInt 2, IR.CInt 3]]
      c8Extract e =
        IR.CCase e Nothing IR.RepPtr
          [IR.CoreAlt (T.XConstructorPattern "M3Pair" [Just (name 672 "fn"), Just (name 673 "sum")])
            (prim T.PAddInt [app (IR.CVar (name 672 "fn")) (IR.CInt 100), IR.CVar (name 673 "sum")])]
      c8Ref = letPtr impC8 (CC.ihtBody escapingStaticTemplate) (c8Extract c8Call)
      (c8Spec, c8Stats) = CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impC8) escapingStaticTemplate) IM.empty (c8Extract c8Call)
  check "C8 escaping static CLam: specCount == 1" 1 (CC.ccsSpecCount c8Stats)
  case Core.coreLint c8Spec of
    Left err -> fail ("C8 CoreLint failed: " ++ H.unpack err)
    Right () -> pure ()
  -- (100+10) + (1 + (2+10) + (3+10)) = 110 + 26 = 136
  check "C8 escaping static CLam: exact value 136" 136 (evalInt c8Spec)
  check "C8 escaping static CLam: parity with ref" (evalInt c8Ref) (evalInt c8Spec)

  -- 10. C9: Locally shadowed import binder -> neither specialized nor given import demand!
  let impC9 = name 680 "imp_shadowed"
      pC9f = name 681 "sf"
      pC9xs = name 682 "sxs"
      pC9x = name 683 "sx"
      c9Prog =
        letPtr impC9 (lamPtr pC9f (lamPtr pC9xs (IR.CInt 7)))
          (apps (IR.CVar impC9) [lamPtr pC9x (IR.CVar pC9x), prim T.PPanic [IR.CString "B"]])
      (c9Spec, c9Stats) = CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impC9) foldlStrictTemplate) IM.empty c9Prog
      c9Direct = IM.singleton (IR.xNameId impC9) (2, [1, 0])
      c9ADem = A.entryDemandWith IS.empty M.empty c9Direct M.empty M.empty c9Prog
      c9DDem = D.orderedDemandInWithWrappers IM.empty D.PureValue IS.empty M.empty c9Direct M.empty M.empty c9Prog
  check "C9 shadowed import: specCount == 0" 0 (CC.ccsSpecCount c9Stats)
  check "C9 shadowed import: evaluates safely to 7" 7 (evalInt c9Spec)
  check "C9 shadowed import: Analysis ignores shadowed direct demand" [] (map IR.xNameId (A.demandNames c9ADem))
  check "C9 shadowed import: Demand ignores shadowed direct demand" [] (map IR.xNameId (A.demandNames c9DDem))

  -- 11. C10: Dirty templates fail-closed skip (free var, hasJoin, nodeCount > 96, outer CLet, bad mask)
  let impC10 = name 690 "imp_dirty"
      freeVarBody = lamPtr (name 691 "f") (IR.CVar (name 9999 "dangling"))
      joinBody = lamPtr (name 692 "f") (IR.CJoin IR.JoinPure (name 693 "j") [] (IR.CInt 0) (IR.CJump (name 693 "j") []))
      outerLetBody = letPtr (name 694 "h") (IR.CInt 1) (lamPtr (name 695 "f") (IR.CVar (name 694 "h")))
      giantBody =
        lamPtr (name 696 "f")
          (foldl (\acc i -> prim T.PAddInt [acc, IR.CInt i]) (IR.CInt 0) [1 .. 60])
      dirtyTemplates =
        [ ("free var", CC.ImportedHofTemplate "D.free" 1 5 (IS.singleton 0) freeVarBody)
        , ("hasJoin", CC.ImportedHofTemplate "D.join" 1 5 (IS.singleton 0) joinBody)
        , ("claimed > 96", CC.ImportedHofTemplate "D.big" 3 97 (IS.singleton 0) (CC.ihtBody foldlStrictTemplate))
        , ("lied <= 96 on giant body", CC.ImportedHofTemplate "D.lie" 1 5 (IS.singleton 0) giantBody)
        , ("outer CLet before CLam", CC.ImportedHofTemplate "D.let" 1 5 (IS.singleton 0) outerLetBody)
        , ("arity 0", CC.ImportedHofTemplate "D.arity0" 0 5 (IS.singleton 0) (CC.ihtBody foldlStrictTemplate))
        , ("empty mask", CC.ImportedHofTemplate "D.emptyMask" 3 5 IS.empty (CC.ihtBody foldlStrictTemplate))
        , ("3-pos mask", CC.ImportedHofTemplate "D.mask3" 3 5 (IS.fromList [0, 1, 2]) (CC.ihtBody foldlStrictTemplate))
        , ("out-of-range mask", CC.ImportedHofTemplate "D.badIdx" 2 5 (IS.singleton 2) (CC.ihtBody foldlStrictTemplate))
        ]
      c10Call = apps (IR.CVar impC10) [lamPtr (name 697 "x") (IR.CVar (name 697 "x")), IR.CInt 0, ctorApp "M3Nil" []]
  mapM_
    (\(lbl, badTpl) -> do
       let (_, st) = CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impC10) badTpl) IM.empty c10Call
       check ("C10 dirty template rejected (" ++ lbl ++ ")") 0 (CC.ccsSpecCount st))
    dirtyTemplates

  -- 12. Verify opaqueOnly 1-pos calls are rejected (anti-@mlf_apply1 bloat), while 2-pos calls
  --     with an inline lambda + ImportDemandSummary (arity >= 1) admit impFn as secondary static arg!
  let impHof = name 710 "imp_fold_with_impfn"
      impComb2 = name 7100 "imp_comb_with_impfn"
      impFn = name 711 "imp_add"
      impCaf = name 712 "imp_caf"
      p12a = name 713 "a12"
      p12x = name 714 "x12"
      inlineF12 = lamPtr p12a (lamPtr p12x (prim T.PAddInt [IR.CVar p12a, IR.CVar p12x]))
      callWithImpFn = apps (IR.CVar impHof) [IR.CVar impFn, IR.CInt 0, mkListExpr [IR.CInt 1, IR.CInt 2]]
      callWithImpCaf = apps (IR.CVar impHof) [IR.CVar impCaf, IR.CInt 0, mkListExpr [IR.CInt 1, IR.CInt 2]]
      call2PosImpFn = apps (IR.CVar impComb2) [inlineF12, IR.CVar impFn, IR.CInt 0, mkListExpr [IR.CInt 1, IR.CInt 2]]
      call2PosImpCaf = apps (IR.CVar impComb2) [inlineF12, IR.CVar impCaf, IR.CInt 0, mkListExpr [IR.CInt 1, IR.CInt 2]]
      impDemands = IM.fromList
        [ (IR.xNameId impFn, CC.ImportDemandSummary 2 [0, 1])
        , (IR.xNameId impCaf, CC.ImportDemandSummary 0 [])
        ]
      (_, stImpFn) = CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impHof) foldlStrictTemplate) impDemands callWithImpFn
      (_, stImpCaf) = CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impHof) foldlStrictTemplate) impDemands callWithImpCaf
      (spec2PosFn, st2PosFn) =
        CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impComb2) combineFoldDirect2PosTemplate) impDemands call2PosImpFn
      (spec2PosCaf, st2PosCaf) =
        CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impComb2) combineFoldDirect2PosTemplate) impDemands call2PosImpCaf
      -- For impFn (admitted as static arg), outer CLet does NOT bind g; for impCaf (not WHNF), outer CLet binds g!
      countOuterLets e = case e of { IR.CLet _ _ _ b -> 1 + countOuterLets b; _ -> 0 :: Int }
  check "1-pos opaqueOnly ImportDemandSummary rejected (no @mlf_apply1 bloat)" 0 (CC.ccsSpecCount stImpFn)
  check "1-pos ImportDemandSummary arity==0 CAF rejected" 0 (CC.ccsSpecCount stImpCaf)
  check "2-pos inlineLam + ImportDemandSummary arity>=1 specialized" 1 (CC.ccsSpecCount st2PosFn)
  check "2-pos inlineLam + ImportDemandSummary arity==0 still specializes pos 0, keeps CAF dynamic" 1 (CC.ccsSpecCount st2PosCaf)
  check "2-pos impFn admitted statically (fewer dyn CLets than impCaf)" True
    (countOuterLets spec2PosFn < countOuterLets spec2PosCaf)

  -- 13. Smoke-check Library re-exports and type alignment
  let _reExportCheck :: Library.ImportDemandSummary -> Library.ImportedHofTemplate -> Library.CrossCrateStats -> H.Int
      _reExportCheck s t st = CC.idsArity s + CC.ihtArity t + CC.ccsSpecCount st
  check "Library re-exports match CrossCrate types" 4
    (_reExportCheck (Library.ImportDemandSummary 1 [0]) foldlStrictTemplate (Library.CrossCrateStats 0 0 0))

  -- 14. 2-hop CLam-adapter wrapper template (Map.foldl -> foldlWithKey (\acc _ v -> f acc v) -> foldlLoop)
  -- Verifies inlineForwardingTemplateLets eliminates BOTH wrapper CLets and fuses into CJoinRec with 0 @mlf_apply1!
  let impMapFoldl = name 720 "imp_map_foldl"
      mF = name 721 "f"
      mZ = name 722 "z"
      mM = name 723 "m"
      mFoldlWithKey = name 724 "foldlWithKey"
      mG1 = name 725 "g1"
      mZ1 = name 726 "z1"
      mM1 = name 727 "m1"
      mFoldlLoop = name 728 "foldlLoop"
      mG2 = name 729 "g2"
      mZ2 = name 730 "z2"
      mM2 = name 731 "m2"
      mGo = name 732 "go"
      mAcc = name 733 "acc"
      mXs = name 734 "xs"
      mP = name 735 "p"
      mT = name 736 "t"
      mK = name 737 "k"
      mV = name 738 "v"
      mNext = name 739 "next"
      mAdAcc = name 740 "aAcc"
      mAdK = name 741 "aK"
      mAdV = name 742 "aV"
      foldlLoopRhs =
        lamPtr mG2
          (lamPtr mZ2
            (lamPtr mM2
              (IR.CLetRec
                [ ( mGo
                  , IR.RepPtr
                  , lamPtr mAcc
                      (lamPtr mXs
                        (IR.CCase (IR.CVar mXs) Nothing IR.RepPtr
                          [ IR.CoreAlt (T.XConstructorPattern "M3Nil" []) (IR.CVar mAcc)
                          , IR.CoreAlt (T.XConstructorPattern "M3Cons" [Just mP, Just mT])
                              (IR.CCase (IR.CVar mP) Nothing IR.RepPtr
                                [ IR.CoreAlt (T.XConstructorPattern "M3Pair" [Just mK, Just mV])
                                    (letPtr mNext
                                      (apps (IR.CVar mG2) [IR.CVar mAcc, IR.CVar mK, IR.CVar mV])
                                      (IR.mkSeqCore IR.RepPtr (IR.CVar mNext)
                                        (apps (IR.CVar mGo) [IR.CVar mNext, IR.CVar mT])))
                                ])
                          ]))
                  )
                ]
                (apps (IR.CVar mGo) [IR.CVar mZ2, IR.CVar mM2]))))
      foldlWithKeyRhs =
        lamPtr mG1
          (lamPtr mZ1
            (lamPtr mM1
              (letPtr mFoldlLoop foldlLoopRhs
                (apps (IR.CVar mFoldlLoop) [IR.CVar mG1, IR.CVar mZ1, IR.CVar mM1]))))
      adapterLam =
        lamPtr mAdAcc
          (lamPtr mAdK
            (lamPtr mAdV (apps (IR.CVar mF) [IR.CVar mAdAcc, IR.CVar mAdV])))
      mapFoldlBody =
        lamPtr mF
          (lamPtr mZ
            (lamPtr mM
              (letPtr mFoldlWithKey foldlWithKeyRhs
                (apps (IR.CVar mFoldlWithKey) [adapterLam, IR.CVar mZ, IR.CVar mM]))))
      mapFoldlNodes = 96 - IR.remainingSize 96 mapFoldlBody
      mapFoldlTpl = CC.ImportedHofTemplate "Map.foldl" 3 mapFoldlNodes (IS.singleton 0) mapFoldlBody
      pUserA = name 743 "ua"
      pUserV = name 744 "uv"
      userStepLam =
        lamPtr pUserA
          (lamPtr pUserV (prim T.PAddInt [IR.CVar pUserA, prim T.PMulInt [IR.CVar pUserV, IR.CInt 3]]))
      nBuildPairs = name 745 "buildPairs"
      pBpLo = name 746 "bpLo"
      pBpHi = name 747 "bpHi"
      pBpAcc = name 748 "bpAcc"
      nRunMap = name 749 "runMap"
      pRunN = name 7490 "runN"
      buildPairsRhs =
        lamPtr pBpLo
          (lamPtr pBpHi
            (lamPtr pBpAcc
              (prim T.PIfThenElse
                [ prim T.PLtInt [IR.CVar pBpHi, IR.CVar pBpLo]
                , IR.CVar pBpAcc
                , apps (IR.CVar nBuildPairs)
                    [ IR.CVar pBpLo
                    , prim T.PSubInt [IR.CVar pBpHi, IR.CInt 1]
                    , ctorApp "M3Cons" [ctorApp "M3Pair" [IR.CVar pBpHi, IR.CVar pBpHi], IR.CVar pBpAcc]
                    ]
                ])))
      mapCall =
        IR.CLetRec [(nBuildPairs, IR.RepPtr, buildPairsRhs)]
          (letPtr nRunMap
            (lamPtr pRunN
              (apps (IR.CVar impMapFoldl)
                [ userStepLam
                , IR.CInt 10
                , apps (IR.CVar nBuildPairs) [IR.CInt 1, IR.CVar pRunN, ctorApp "M3Nil" []]
                ]))
            (app (IR.CVar nRunMap) (IR.CInt 100)))
      mapRef = letPtr impMapFoldl mapFoldlBody mapCall
      (mapSpec, mapStats) =
        CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impMapFoldl) mapFoldlTpl) IM.empty mapCall
  check "2-hop CLam-adapter Map.foldl: template fits <= 96 nodes" True (mapFoldlNodes <= 96)
  check "2-hop CLam-adapter Map.foldl: specCount == 1" 1 (CC.ccsSpecCount mapStats)
  check "2-hop CLam-adapter Map.foldl: closed after spec" True (S.null (IR.free mapSpec))
  check "2-hop CLam-adapter Map.foldl: 0 duplicate binder IDs" [] (collectDuplicateBinderIds mapSpec)
  case Core.optimizeProgramCore True IS.empty mapSpec of
    Left err -> fail ("2-hop CLam-adapter Map.foldl CoreLint failed: " ++ H.unpack err)
    Right optMap ->
      check "2-hop CLam-adapter Map.foldl: fused into CJoinRec" True (IR.hasJoinRec optMap)
  case emitStandaloneLL False WW.emptyCodegenFacts mapSpec of
    Left err -> fail ("2-hop CLam-adapter Map.foldl LLVM codegen failed: " ++ err)
    Right irMap -> do
      check "2-hop CLam-adapter Map.foldl: LLVM IR has joinrec loop" True (isInfixOf "joinrec." irMap)
      check "2-hop CLam-adapter Map.foldl: 0 @mlf_apply1 calls" 0 (countOccurrences "call ptr @mlf_apply1(" irMap)
  -- 10 + 3 * (100 * 101 / 2) = 15160
  check "2-hop CLam-adapter Map.foldl: interpreter parity (15160)" (evalInt mapRef) (evalInt mapSpec)
  check "2-hop CLam-adapter Map.foldl: exact value 15160" 15160 (evalInt mapSpec)

  -- 15. bindLetName CVar WHNF propagation (local alias let g = f and imported alias let g = impFn)
  let impAliasHof = name 750 "imp_alias_fold"
      nLocalF = name 751 "localF"
      nLocalG = name 752 "localG"
      pLa = name 753 "la"
      pLx = name 754 "lx"
      localAliasProg =
        letPtr nLocalF (lamPtr pLa (lamPtr pLx (prim T.PAddInt [IR.CVar pLa, IR.CVar pLx])))
          (letPtr nLocalG (IR.CVar nLocalF)
            (apps (IR.CVar impAliasHof) [IR.CVar nLocalG, IR.CInt 0, mkListExpr [IR.CInt 4, IR.CInt 6]]))
      localAliasRef = letPtr impAliasHof (CC.ihtBody foldlStrictTemplate) localAliasProg
      (localAliasSpec, localAliasStats) =
        CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impAliasHof) foldlStrictTemplate) IM.empty localAliasProg
      nImpAliasG = name 755 "impAliasG"
      impAliasProg =
        letPtr nImpAliasG (IR.CVar impFn)
          (apps (IR.CVar impAliasHof) [IR.CVar nImpAliasG, IR.CInt 0, mkListExpr [IR.CInt 1, IR.CInt 2]])
      (_, impAliasStats) =
        CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impAliasHof) foldlStrictTemplate) impDemands impAliasProg
      impAlias2PosProg =
        letPtr nImpAliasG (IR.CVar impFn)
          (apps (IR.CVar impComb2) [inlineF12, IR.CVar nImpAliasG, IR.CInt 0, mkListExpr [IR.CInt 1, IR.CInt 2]])
      (impAlias2PosSpec, impAlias2PosStats) =
        CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impComb2) combineFoldDirect2PosTemplate) impDemands impAlias2PosProg
  check "CVar WHNF local alias let g = f: specCount == 1" 1 (CC.ccsSpecCount localAliasStats)
  check "CVar WHNF local alias let g = f: exact value 10" 10 (evalInt localAliasSpec)
  check "CVar WHNF local alias let g = f: parity with ref" (evalInt localAliasRef) (evalInt localAliasSpec)
  check "CVar WHNF 1-pos imported alias let g = impFn: rejected as opaqueOnly" 0 (CC.ccsSpecCount impAliasStats)
  check "CVar WHNF 2-pos imported alias let g = impFn: admitted statically" 1 (CC.ccsSpecCount impAlias2PosStats)
  check "CVar WHNF 2-pos imported alias: impAliasG substituted statically (same dyn lets as impFn)"
    (countOuterLets spec2PosFn)
    (case impAlias2PosSpec of { IR.CLet _ _ _ body -> countOuterLets body; _ -> 999 })

  -- 16. #184 8 MiB stack safety: N = 262,144 deep CLet chain through specializeCrossCrate in O(1) stack!
  let impDeep = name 760 "imp_deep_fold"
      pDa = name 761 "da"
      pDx = name 762 "dx"
      deepCall =
        apps (IR.CVar impDeep)
          [ lamPtr pDa (lamPtr pDx (prim T.PAddInt [IR.CVar pDa, IR.CVar pDx]))
          , IR.CInt 0
          , ctorApp "M3Nil" []
          ]
      buildDeepLet :: H.Int -> IR.CoreExpr -> IR.CoreExpr
      buildDeepLet total inner = go 0 inner
        where
          go k acc
            | k >= total = acc
            | otherwise =
                let next = IR.CLet (name (100000 + k) "d") IR.RepInt (IR.CInt k) acc
                 in next `seq` go (k + 1) next
      deepProg = buildDeepLet 262144 deepCall
      (_, deepStats) =
        CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impDeep) foldlStrictTemplate) IM.empty deepProg
  check "#184 deep CLet (N=262144): specCount == 1 under 8 MiB stack" 1 (CC.ccsSpecCount deepStats)

  -- 17. Tail-recursive priority over non-tail-recursive Std.map + perTemplateCap anti-monopoly
  let impSmallMap = name 770 "imp_std_map"
      impTailFold = name 771 "imp_tail_fold"
      pMf = name 772 "mf"
      nMgo = name 773 "mgo"
      pMxs = name 774 "mxs"
      pMh = name 775 "mh"
      pMt = name 776 "mt"
      -- Tiny (~14 nodes) non-tail-recursive Std.map template (recursive call inside M3Cons!)
      smallMapBody =
        lamPtr pMf
          (IR.CLetRec
            [ ( nMgo
              , IR.RepPtr
              , lamPtr pMxs
                  (IR.CCase (IR.CVar pMxs) Nothing IR.RepPtr
                    [ IR.CoreAlt (T.XConstructorPattern "M3Nil" []) (ctorApp "M3Nil" [])
                    , IR.CoreAlt (T.XConstructorPattern "M3Cons" [Just pMh, Just pMt])
                        (ctorApp "M3Cons" [app (IR.CVar pMf) (IR.CVar pMh), app (IR.CVar nMgo) (IR.CVar pMt)])
                    ])
              )
            ]
            (IR.CVar nMgo))
      smallMapTpl = CC.ImportedHofTemplate "Std.map" 2 (96 - IR.remainingSize 96 smallMapBody) (IS.singleton 0) smallMapBody
      mkMapSite idx =
        let px = name (8100 + idx) "mx"
         in apps (IR.CVar impSmallMap) [lamPtr px (prim T.PAddInt [IR.CVar px, IR.CInt idx]), ctorApp "M3Nil" []]
      mkFoldSite idx =
        let pa = name (8200 + idx * 2) "fa"
            px = name (8201 + idx * 2) "fx"
         in apps (IR.CVar impTailFold) [lamPtr pa (lamPtr px (prim T.PAddInt [IR.CVar pa, IR.CVar px])), IR.CInt idx, ctorApp "M3Nil" []]
      -- 12 tiny Std.map sites + 4 larger tail-recursive foldlStrict sites under cap=8:
      -- ALL 4 tail-recursive foldlStrict sites MUST win (eliminating impTailFold from free vars)!
      prioProg =
        foldl (\acc idx -> ctorApp "M3Pair" [acc, mkMapSite idx])
          (foldl (\acc idx -> prim T.PAddInt [acc, mkFoldSite idx]) (IR.CInt 0) [1 .. 4])
          [1 .. 12]
      prioTpls = IM.fromList [(IR.xNameId impSmallMap, smallMapTpl), (IR.xNameId impTailFold, foldlStrictTemplate)]
      (prioSpec, prioStats) = CC.specializeCrossCrate 10 prioTpls IM.empty prioProg
      -- Single template anti-monopoly: 20 sites of Std.map alone under cap=8 -> capped at perTemplateCap(8) = 6!
      monopolyProg =
        foldl (\acc idx -> ctorApp "M3Pair" [acc, mkMapSite idx]) (IR.CInt 0) [1 .. 20]
      (_, monopolyStats) = CC.specializeCrossCrate 10 (IM.singleton (IR.xNameId impSmallMap) smallMapTpl) IM.empty monopolyProg
  check "perTemplateCap(8) == 6" 6 (CC.perTemplateCap 8)
  check "perTemplateCap(64) == 16" 16 (CC.perTemplateCap 64)
  check "Tail-rec beats tiny non-tail Std.map: specCount == 8" 8 (CC.ccsSpecCount prioStats)
  check "Tail-rec beats tiny non-tail Std.map: all 4 foldlStrict sites specialized (impTailFold gone)" False
    (S.member IR.compareXName impTailFold (IR.free prioSpec))
  check "perTemplateCap anti-monopoly: 20 Std.map sites capped at 6 (not 8)" 6 (CC.ccsSpecCount monopolyStats)

  -- 18. Top-level global CLet bindings excluded from local capture limit (<= 6), while 7 true local captures rejected!
  let impCapFold = name 780 "imp_cap_fold"
      gNames = [name (8300 + i) ("g" ++ show i) | i <- [1 .. 7]]
      l1 = name 8401 "l1"
      l2 = name 8402 "l2"
      lNames = [l1, l2, name 8403 "l3", name 8404 "l4", name 8405 "l5", name 8406 "l6", name 8407 "l7"]
      pCa = name 8500 "ca"
      pCx = name 8501 "cx"
      -- Sum 7 top-level globals + 2 local params (9 total free vars > 6, only 2 local captures <= 6, ~39 nodes <= 48 -> MUST PASS!)
      sumVars vs = foldl (\acc v -> prim T.PAddInt [acc, IR.CVar v]) (IR.CVar pCa) vs
      globalRefLam = lamPtr pCa (lamPtr pCx (prim T.PAddInt [sumVars (gNames ++ [l1, l2]), IR.CVar pCx]))
      globalRefProg =
        foldr (\g acc -> letPtr g (IR.CInt 1) acc)
          (lamPtr l1 (lamPtr l2 (apps (IR.CVar impCapFold) [globalRefLam, IR.CInt 0, ctorApp "M3Nil" []])))
          gNames
      (_, globalRefStats) =
        CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impCapFold) foldlStrictTemplate) IM.empty globalRefProg
      -- Capture 7 true local CLam params (~31 nodes <= 48, 7 local captures > 6) -> MUST BE REJECTED!
      sevenLocalLam = lamPtr pCa (lamPtr pCx (prim T.PAddInt [sumVars lNames, IR.CVar pCx]))
      sevenLocalProg =
        foldr lamPtr (apps (IR.CVar impCapFold) [sevenLocalLam, IR.CInt 0, ctorApp "M3Nil" []]) lNames
      (_, sevenLocalStats) =
        CC.specializeCrossCrate 4 (IM.singleton (IR.xNameId impCapFold) foldlStrictTemplate) IM.empty sevenLocalProg
  check "Top-level globals excluded from local captures (7 globals + 2 locals <= 6): specialized" 1 (CC.ccsSpecCount globalRefStats)
  check "7 true local CLam captures (> 6): rejected" 0 (CC.ccsSpecCount sevenLocalStats)

emitNativeSuite :: FilePath -> IO ()
emitNativeSuite outDir = do
  let (_, spec1, _) = buildNativeCase1
      (_, spec2, _) = buildNativeCase2
      (_, spec3, _) = buildNativeCase3Double
      (prog4, facts4) = buildNativeCase4PanicOrder
  writeLL (outDir ++ "/case1_foldl_1pos.ll") WW.emptyCodegenFacts (prim T.PPrintInt [spec1])
  writeLL (outDir ++ "/case2_combine_2pos.ll") WW.emptyCodegenFacts (prim T.PPrintInt [spec2])
  writeLL (outDir ++ "/case3_double_c4.ll") WW.emptyCodegenFacts
    (prim T.PPutStrLn [prim T.PFormatDouble [IR.CInt 1, spec3]])
  writeLL (outDir ++ "/case4_panic_order_c6.ll") facts4 (prim T.PPrintInt [prog4])
  where
    writeLL path facts expr =
      case emitStandaloneLL True facts expr of
        Left err -> fail ("emitStandaloneLL failed for " ++ path ++ ": " ++ err)
        Right ir -> writeFile path ir

run :: IO ()
run = coreAndSpecializationChecks

main :: IO ()
main = do
  args <- getArgs
  run
  case args of
    ["--emit-native-dir", dir] -> do
      emitNativeSuite dir
      putStrLn "M3CrossCrate C1-C10 checks + native LLVM IR emission passed"
    [] ->
      putStrLn "M3CrossCrate C1-C10 checks passed"
    _ ->
      fail ("unexpected arguments: " ++ show args)
