{-# LANGUAGE OverloadedStrings #-}

-- Host test for the native call registry and helper graph. The tab-separated
-- report is checked against the runtime's C declarations by contracts.py.
module Main where

import Bootstrap.NCG.Object
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Primitive as P
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Specialize as I
import qualified Bootstrap.Native.Static as S
import qualified Bootstrap.Native.Verify as V
import qualified Bootstrap.Primitive as B
import qualified Bootstrap.Types as T
import Control.Monad (forM_, unless)
import Data.List (intercalate, nub, sort)
import qualified MLF.Primitive as M

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

signature :: M.String -> T.Maybe R.Signature
signature name = case R.runtimeSignature name of
  T.Nothing -> H.helperSignature name
  found -> found

verify :: LowFunction -> IO ()
verify fn = case V.verifyLow signature fn of
  T.Left message -> fail (show (H.helperName fn, message))
  T.Right () -> pure ()

typeList :: [LowType] -> String
typeList = intercalate "," . map (show . typeCode)

row :: [String] -> IO ()
row = putStrLn . intercalate "\t"

checkEntry :: (M.Int -> M.String -> [LowValue] -> T.Either M.String LowInst) -> (M.String, R.Signature) -> IO ()
checkEntry call (name, R.Signature args results) = do
  let vs = replicate (length args) (LImm 0)
  case call 42 name vs of
    T.Right (LCall rs (LSymbol callee) xs) ->
      check (show name) (callee == name && map fst rs == replicate (length results) 42 && V.sameTypes results (map snd rs) && V.sameTypes args (map fst xs))
    _ -> fail (show name)
  case call 42 name (LImm 0 : vs) of
    T.Left _ -> pure ()
    _ -> fail ("accepted invalid arity for " ++ show name)

checkHelpers :: IO ()
checkHelpers = do
  let names = map H.helperName . H.helpersFor
      allNames = names H.helperNames
      force = ["mlf.force", "mlf.force.deferred", "mlf.force.enter", "mlf.force.spine"]
  check "helper duplicates" (allNames == nub H.helperNames && length allNames == length H.helperNames)
  check "helper order" (names (reverse H.helperNames) == allNames)
  check "transitive force dependency" (names ["mlf.force", "mlf_force", "mlf.force"] == force)
  check "callback reachable through code pointer" (names ["mlf.st.write"] == ["mlf.st.write", "mlf.st.write.code", "mlf.closure.capture.3"])
  check "unreferenced helpers" (null (names ["mlf_apply1", "user.symbol"]))
  check "recursive curry dependency" (names ["mlf.curry.env.step"] == ["mlf.allocate.closure", "mlf.curry.env.step"])
  check "static code reference" (names (H.staticSymbols (S.staticClosure "entry" "mlf.force")) == force)
  check "apply.1 and apply.2 registered" ("mlf.apply.1" `elem` H.helperNames && "mlf.apply.2" `elem` H.helperNames)
  let apply2Reach = names ["mlf.apply.2"]
  check
    "apply.2 transitive closure reaches apply.1, force.deferred and hot binary helpers"
    ( all
        (`elem` apply2Reach)
        ["mlf.apply.2", "mlf.apply.1", "mlf.force.deferred", "mlf.compare.string", "mlf.integer.10", "mlf.eq.string"]
    )
  let noCalls name =
        case filter ((== name) . H.helperName) H.helperDefinitions of
          [LowFunction _ _ _ _ blks] -> null [() | LowBlock _ _ ops _ <- blks, LCall {} <- ops]
          _ -> False
  check
    "construct.{1,2}, standard inline helpers, and compareText helpers have zero LCall instructions"
    ( all
        noCalls
        [ "mlf.construct.1",
          "mlf.construct.2",
          "mlf.thunk.inline",
          "mlf.closure.inline",
          "mlf.application.inline",
          "mlf.closure.multi.inline",
          "mlf.eq.string",
          "mlf.compare.string"
        ]
    )
  check
    "construct.{3..7} helpers registered"
    (all (`elem` H.helperNames) ["mlf.construct.3", "mlf.construct.4", "mlf.construct.5", "mlf.construct.6", "mlf.construct.7"])
  check
    "string comparison helpers do not reference memcmp"
    (all (\name -> "memcmp" `notElem` concatMap H.referencedSymbols (filter ((== name) . H.helperName) H.helperDefinitions)) ["mlf.eq.string", "mlf.compare.string"])
  forM_ H.helperFunctions (checkEntry H.checkedHelperCall)
  forM_ (H.helpersFor H.helperNames) $ \fn -> do
    verify fn
    verify (I.specialize fn)
    forM_ (H.referencedSymbols fn) $ \name ->
      case signature name of
        T.Nothing -> check ("unbound reference " ++ show name) (name `elem` R.runtimeGlobals)
        T.Just _ -> pure ()

checkSpecialization :: IO ()
checkSpecialization = do
  let fn =
        LowFunction
          "caller"
          False
          [(9, LGc)]
          [LGc]
          [ LowBlock
              7
              []
              [ H.helperCall 3 "mlf.force" [LReg 9],
                H.helperCall 11 "mlf.force.worker" [LReg 9],
                H.helperCall 14 "mlf.construct.1" [LImm 33, LReg 11],
                H.helperCall 15 "mlf.force" [LReg 14],
                H.helperCall 16 "mlf.force" [LImm 7]
              ]
              (LTail (LSymbol "mlf.force") [(LGc, LReg 15)])
          ]
      optimized = I.specialize fn
      refs = H.referencedSymbols optimized
      count sym = length (filter (== sym) refs)
  mapM_ verify [fn, optimized, I.specializeWith 0 fn]
  check "exactly one dynamic force" (count "mlf.force.deferred" == 1)
  check "duplicate force survived" (count "mlf.force" == 0 && count "mlf.force.worker" == 0)
  check "guarded allocation and fallback" (count "mlf_nursery_fast" == 1 && count "mlf.construct.1" == 1)
  check "disabled expansion" ("mlf_nursery_fast" `notElem` H.referencedSymbols (I.specializeWith 0 fn))
  let chain =
        LowFunction
          "chain"
          False
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [H.helperCall i "mlf.construct.1" [LImm 99, LReg (i - 1)] | i <- [1 .. 7]]
              (LRet [LReg 7])
          ]
      batch = I.specialize chain
      starts = filter (== "mlf_nursery_fast") (H.referencedSymbols batch)
  verify batch
  check "six-object limit and second batch" (length starts == 2)
  let bump bytes mask initCode =
        LowFunction
          "try"
          False
          []
          []
          [ LowBlock 0 [] [] (LTryBump bytes mask 1 2),
            LowBlock 1 [(0, LPtr)] initCode (LRet []),
            LowBlock 2 [] [] (LRet [])
          ]
      store i n = LStore LI64 (LImm n) (LReg 0) i
      fields = [store 0 524, store 8 1, store 16 3]
      full = fields ++ [store 24 0]
  verify (bump 32 1 full)
  forM_
    [ bump 32 0 full,
      bump 32 3 full,
      bump 32 5 full,
      bump 24 1 fields,
      bump 32 1 fields,
      bump 32 1 (fields ++ [store 24 1]),
      bump 32 1 (R.runtimeCall 7 "mlf_force" [LImm 3] : full)
    ]
    ( \bad -> case V.verifyLow signature bad of
        T.Left _ -> pure ()
        T.Right () -> fail "accepted invalid nursery reservation"
    )
  let cold =
        LowFunction
          "cold"
          False
          [(0, LGc)]
          [LGc]
          [LowBlock 0 [] [R.runtimeCall 1 "mlf_force" [LReg 0], R.runtimeCall 2 "mlf_tag" [LReg 1], R.runtimeCall 3 "mlf_field" [LReg 1, LImm 0]] (LRet [LReg 3])]
      shared = I.specializeWith 0 cold
  verify shared
  check "out-of-line guards at zero budget" (H.referencedSymbols shared == ["mlf.force", "mlf.tag", "mlf.field"])
  let fallback = H.referencedSymbols (I.specialize H.forceDeferred)
  check "C force fallback must not recurse" ("mlf_force" `elem` fallback && "mlf.force.deferred" `notElem` fallback)
  -- mlf.apply.{1,2} always return canonical WHNF; mlf_prim2 stays conservative.
  let applyReady =
        LowFunction
          "applyReady"
          False
          [(0, LGc), (1, LGc), (2, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 3 "mlf.apply.1" [LReg 0, LReg 1],
                H.helperCall 4 "mlf.force" [LReg 3],
                H.helperCall 5 "mlf.apply.2" [LReg 4, LReg 1, LReg 2],
                H.helperCall 6 "mlf.force" [LReg 5],
                R.runtimeCall 7 "mlf_prim2" [LImm 100, LReg 6, LReg 1],
                H.helperCall 8 "mlf.force" [LReg 7]
              ]
              (LRet [LReg 8])
          ]
      applyOpt = I.specialize applyReady
      applyRefs = H.referencedSymbols applyOpt
  verify applyReady
  verify applyOpt
  check
    "apply.{1,2} results are Ready while mlf_prim2 stays conservative"
    (length (filter (== "mlf.force.deferred") applyRefs) == 1 && "mlf.force" `notElem` applyRefs)

checkComparisonBranch :: IO ()
checkComparisonBranch = do
  let call = R.runtimeCall 2 "mlf_lt_int" [LReg 0, LReg 1]
      test = LCmp 3 LGc LEq (LReg 2) (LImm 6)
      make target forward body result =
        LowFunction
          "comparison"
          False
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock 0 [] [call, test] (LBranch (LReg 3) target (LowEdge 2 [])),
            LowBlock 1 forward body (LRet [result]),
            LowBlock 2 [] [] (LRet [LImm 1])
          ]
      checkBox expect fn = do
        let optimized@(LowFunction _ _ _ _ blocks) = I.specialize fn
            selects = [() | LowBlock _ _ ops _ <- blocks, LSelect {} <- ops]
        mapM_ verify [fn, optimized]
        check "boxed comparison branch liveness" (expect == not (null selects))
      yes = LowEdge 1 []
  let dynamic = make yes [] [] (LImm 3)
      tiny = I.specializeWith 0 dynamic
  verify tiny
  check "out-of-line integer comparison" (H.referencedSymbols tiny == ["mlf.integer.11"])
  checkBox False dynamic
  checkBox True (make yes [] [] (LReg 2))
  checkBox True (make (LowEdge 1 [LReg 2]) [(4, LGc)] [] (LReg 4))
  checkBox True (make yes [] [LSelect 5 LGc (LReg 3) (LReg 0) (LReg 1)] (LReg 5))
  checkBox True (make (LowEdge 1 [LReg 3]) [(4, LI1)] [] (LImm 3))

checkEnvironments :: IO ()
checkEnvironments = do
  let write i = R.runtimeCall 0 "mlf_env_set" [LReg 2, LImm i, LReg 1]
      fn ops =
        LowFunction
          "captures"
          False
          [(1, LGc)]
          [LPtr]
          [LowBlock 0 [] (R.runtimeCall 2 "mlf_env_new" [LImm 4] : ops) (LRet [LReg 2])]
      checkWrites n ops = do
        let specialized = I.specialize (fn ops)
        verify specialized
        check "fresh environment barrier scope" (n == length (filter (== "mlf_env_set") (H.referencedSymbols specialized)))
      allWrites = map write [0 .. 3]
  checkWrites 0 allWrites
  check "validation before publishing captures" ("mlf.env.check" `elem` H.referencedSymbols (I.specialize (fn allWrites)))
  checkWrites 3 (take 3 allWrites)
  checkWrites 4 (map write [0, 2, 1, 3])
  checkWrites 4 (map write [0, 1, 2, 2])
  checkWrites 4 (R.runtimeCall 0 "mlf_gc_collect" [] : allWrites)
  checkWrites 4 (write 0 : R.runtimeCall 0 "mlf_gc_collect" [] : drop 1 allWrites)
  checkWrites 1 (allWrites ++ [write 1])

checkStatic :: IO ()
checkStatic = do
  case S.staticString "s" "x\0λ" of
    [Static "s.bytes" Local ReadOnly 1 [UTF8 "x\0λ" True], Static "s" Local Writable 16 [Word64 8, Word64 4, Pointer "s.bytes" 0, Word64 0]] -> pure ()
    _ -> fail "UTF-8 byte count and mutable index cache"
  case S.staticDouble "d" (-0.0) of
    Static _ Local ReadOnly 16 [Word64 14, Word64 n, Word64 0, Word64 0] -> check "signed zero" (n == minBound)
    _ -> fail "static double layout"
  case S.staticMultiClosure "c" "f" (Pointer "env" 8) "desc" of
    Static "c" Local ReadOnly 16 [Word64 41, Pointer "f" 0, Pointer "env" 8, Pointer "desc" 0] -> pure ()
    _ -> fail "multi closure layout"
  let fields n = replicate n (Word64 1)
  forM_ [(1, 268), (2, 524), (255, 65292), (256, 28)] $ \(n, tag) ->
    case S.staticConstructor "value" 13 (fields n) of
      T.Right (Static _ Local ReadOnly 16 (Word64 header : payload)) -> do
        check "constructor header" (header == tag + 13 * 65536)
        case (n, payload) of
          (256, Word64 256 : rest) -> check "wide fields" (length rest == n)
          (2, [Word64 1, Word64 1, Word64 0]) -> pure ()
          _ -> check "packed fields" (length payload == n)
      _ -> fail "static constructor"
  forM_ [(1, []), (-1, fields 1), (140737488355328, fields 1), (1, [Byte 4])] $ \(n, payload) ->
    case S.staticConstructor "bad" n payload of
      T.Left _ -> pure ()
      _ -> fail "invalid static constructor accepted"
  verify (LowFunction "literal" False [] [LGc] [LowBlock 0 [] (S.staticHandle 0 "s") (LRet [LReg 0])])

checkPrimitives :: IO ()
checkPrimitives = do
  check "primitive id gap" (sort [i | (_, P.PrimitivePlan i _ _ _) <- P.primitiveCoverage] == [0 .. 169])
  forM_ P.primitiveCoverage $ \(p, P.PrimitivePlan code arity strict entry) -> do
    check "direct byte IO range" (B.isByteIOPrimitive p == ((code >= 138 && code <= 157) || (code >= 163 && code <= 169)))
    if B.isByteIOPrimitive p
      then do
        let name = M.textFromChars ("mlf_io_exec" ++ show arity)
        checkEntry R.checkedRuntimeCall (name, R.Signature (LI64 : replicate (fromIntegral arity) LGc) [LGc])
      else pure ()
    row ["primitive", show code, M.textToChars (B.primitiveName p), show arity, show strict, M.textToChars entry]
    let values = replicate (fromIntegral arity) (LImm 1)
    case P.primitiveCall 1 p values of
      T.Right inst@(LCall [(1, LGc)] (LSymbol actual) operands) -> do
        let args = case operands of
              (LI64, LImm i) : xs | i == code -> xs
              _ -> operands
        check "primitive entry" (actual == entry && V.sameTypes (replicate (length values) LGc) (map fst args))
        verify (LowFunction "call" False [] [LGc] [LowBlock 0 [] [P.primitiveValue 0 p, inst] (LRet [LReg 1])])
      _ -> fail (show code)
    case P.primitiveCall 0 p (LImm 1 : values) of
      T.Left _ -> pure ()
      _ -> fail "accepted oversaturated primitive"
    case (S.staticPrimitive "p" p, arity) of
      (T.Left _, 0) -> pure ()
      (T.Right (Static _ Local ReadOnly 16 [Word64 10, Word32 actual, Word32 0, Pointer "mlf_static_empty_env" 0, Word64 0]), k) -> check "static primitive" (actual == code && k > 0)
      _ -> fail "invalid primitive constant"

main :: IO ()
main = do
  forM_ R.runtimeFunctions $ \item@(name, R.Signature args results) -> do
    checkEntry R.checkedRuntimeCall item
    row ["function", M.textToChars name, typeList args, typeList results]
  checkHelpers
  checkSpecialization
  checkComparisonBranch
  checkEnvironments
  checkStatic
  checkPrimitives
