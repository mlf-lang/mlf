{-# LANGUAGE OverloadedStrings #-}

module NativeDominance (main, run) where

import qualified Bootstrap.IntMap as M
import qualified Bootstrap.IntSet as S
import qualified Bootstrap.Map as BM
import qualified Bootstrap.NCG.Arm64.Frame as AFrame
import qualified Bootstrap.NCG.Arm64.Lower as Arm64
import qualified Bootstrap.NCG.X86_64.Lower as X86
import qualified Bootstrap.NCG.X86_64.Physical as X64
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Primitive as NP
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Specialize as Spec
import qualified Bootstrap.Native.Verify as V
import qualified Bootstrap.Types as T
import Control.Monad (forM_, unless)
import Data.Bits (testBit)
import Data.Int (Int64)
import qualified MLF.Host.Base as HBase

-- A vertex dominates b iff deleting it makes b unreachable. Use a list
-- traversal independent of both the tree construction and the map indices.
check :: [(Int64, [Int64])] -> IO ()
check graph =
  let walk _ done [] = done
      walk banned done (v : stack)
        | maybe False (== v) banned || v `elem` done = walk banned done stack
        | otherwise = walk banned (v : done) (concat [es | (k, es) <- graph, k == v] ++ stack)
      reachable banned = walk banned [] [0]
      names = map fst graph
      edge v = LowEdge v []
      block (v, es) = LowBlock v [] [] $ case es of
        [] -> LRet []
        t : ts -> LSwitch LI64 (LImm 0) (zip [1 ..] (map edge ts)) (edge t)
      table = M.fromList [(v, block b) | b@(v, _) <- graph]
      rejected = any (`notElem` reachable Nothing) names || any (`notElem` names) (reachable Nothing)
   in case V.dominators 0 table of
        T.Left msg -> unless rejected $ fail ("invalid rejection " ++ show graph ++ " " ++ HBase.unpack msg)
        T.Right ds -> do
          unless (not rejected) $ fail ("accepted malformed graph " ++ show graph)
          forM_ names $ \owner ->
            forM_ names $ \v ->
              unless (S.member owner (M.findWithDefault S.empty v ds) == (v `notElem` reachable (Just owner))) $
                fail ("incorrect dominance " ++ show (graph, owner, v))

main :: IO ()
main = run

-- Exercise the same code with compact ids and with a sparse argument
-- which forces the map fallback. Check the order of diagnostics too.
checkDefinitions :: Int64 -> IO ()
checkDefinitions arg = do
  let expect result blocks = case V.verifyLow (const T.Nothing) (LowFunction "defs" False [(arg, LI64)] [LI64] blocks) of
        T.Right () -> unless (null result) $ fail ("accepted invalid definition: " ++ result)
        T.Left msg -> unless (HBase.unpack msg == "defs: " ++ result) $ fail (HBase.unpack msg)
      copy i = LCopy i LI64 (LReg arg)
      code = map copy [1 .. 16]
      one more r = [LowBlock 0 [] (code ++ more) (LRet [LReg r])]
  expect "" (one [] 16)
  expect "" (one [copy maxBound] maxBound)
  expect "invalid or duplicate definition of %3" (one [copy 3, copy (-1)] 16)
  expect "invalid or duplicate definition of %-1" (one [copy (-1)] 16)
  expect "invalid or duplicate block 0" (one [] 20 ++ [LowBlock 0 [(3, LI64)] [] LTrap])
  expect "block 0: undefined register %20" (one [] 20)
  expect "block 0: undefined register %-1" (one [] (-1))
  expect "block 0: definition does not dominate use of %18" (one [LCopy 17 LI64 (LReg 18), copy 18] 17)
  expect "block 0: representation mismatch for %17 expected 6 actual 2" (one [LCopy 17 LI1 (LImm 1)] 17)
  expect
    "block 2: definition does not dominate use of %17"
    [ LowBlock 0 [] code (LBranch (LImm 1) (LowEdge 1 [LReg 16]) (LowEdge 2 [])),
      LowBlock 1 [(17, LI64)] [] (LRet [LReg 17]),
      LowBlock 2 [] [] (LRet [LReg 17])
    ]

run :: IO ()
run = do
  mapM_ checkDefinitions [0, maxBound - 1]
  -- Every directed graph on four vertices, including self edges, multiple
  -- entries into cycles, exits to the root, and disconnected components.
  forM_ [0 .. 65535 :: Int] $ \bits ->
    check [(i, [j | j <- [0 .. 3], testBit bits (fromIntegral (4 * i + j))]) | i <- [0 .. 3]]
  check [(0, [400, 22, 22]), (22, [12]), (400, [12]), (12, [0, 400, 22])]
  check [(0, [1])]
  check [(0, [-1])]
  check [(0, [0])]
  check [(0, [])]
  let join k = LowBlock k [] []
      diamond k =
        let base = 3 * k
         in [ join base (LBranch (LImm 1) (LowEdge (base + 1) []) (LowEdge (base + 2) [])),
              join (base + 1) (LJump (LowEdge (base + 3) [])),
              join (base + 2) (LJump (LowEdge (base + 3) []))
            ]
      big = LowFunction "diamonds" False [] [] (concatMap diamond [0 .. 3199] ++ [join 9600 (LRet [])])
  case V.verifyLow (const T.Nothing) big of
    T.Right () -> pure ()
    T.Left msg -> fail (HBase.unpack msg)
  prB3c1FastPathChecks

-- PR-B3c-1 (Wave B): verify unary bit-count/Char helpers, 9-op boxed-INTEGER
-- slow paths, comparisonBranch/integerCall SSA boundaries, ASCII stringCodeAt
-- inlining, and 4-ABI lowering (MachO Arm64, ELF Arm64, SysV64, Win64).
prB3c1FastPathChecks :: IO ()
prB3c1FastPathChecks = do
  let sig name = case R.runtimeSignature name of
        T.Nothing -> H.helperSignature name
        known -> known
      expectRight label res = case res of
        T.Right _ -> pure ()
        T.Left err -> fail (label ++ ": " ++ HBase.unpack err)
      checkCond label ok = unless ok (fail ("PR-B3c-1 check failed: " ++ label))
      checkAll4ABIs label fn = do
        expectRight (label ++ " verifyLow") (V.verifyLow sig fn)
        expectRight (label ++ " DarwinArm64") (Arm64.lowerFunction fn)
        expectRight (label ++ " LinuxAAPCS64") (Arm64.lowerFunctionFor AFrame.LinuxAAPCS64 fn)
        expectRight (label ++ " SysV64") (X86.lowerPositioned X64.ABISysV64 (const T.Nothing) fn)
        expectRight (label ++ " Win64") (X86.lowerPositioned X64.ABIWin64 (const T.Nothing) fn)
      hasCopy val (LowFunction _ _ _ _ blks) =
        any (\(LowBlock _ _ ops _) -> any (\op -> case op of LCopy _ LGc (LImm v) -> v == val; _ -> False) ops) blks
      hasCallSym sym (LowFunction _ _ _ _ blks) =
        any (\(LowBlock _ _ ops _) -> any (\op -> case op of LCall _ (LSymbol s) _ -> HBase.unpack s == sym; _ -> False) ops) blks
      hasLoad (LowFunction _ _ _ _ blks) =
        any (\(LowBlock _ _ ops _) -> any (\op -> case op of LLoad {} -> True; _ -> False) ops) blks
      prim1Call dest code x =
        LCall [(dest, LGc)] (LSymbol "mlf_prim1") [(LI64, LImm code), (LGc, x)]
      prim1Fn nm code =
        LowFunction nm False [(0, LGc)] [LGc] [LowBlock 0 [] [prim1Call 1 code (LReg 0)] (LRet [LReg 1])]
      binFn nm p =
        LowFunction nm False [(0, LGc), (1, LGc)] [LGc] [LowBlock 0 [] [R.requireCall (NP.primitiveCall 2 p [LReg 0, LReg 1])] (LRet [LReg 2])]
      binImmRFn nm p immR =
        LowFunction nm False [(0, LGc)] [LGc] [LowBlock 0 [] [R.requireCall (NP.primitiveCall 1 p [LReg 0, LImm immR])] (LRet [LReg 1])]
      binImmLFn nm p immL =
        LowFunction nm False [(0, LGc)] [LGc] [LowBlock 0 [] [R.requireCall (NP.primitiveCall 1 p [LImm immL, LReg 0])] (LRet [LReg 1])]
      branchBinFn nm p =
        LowFunction
          nm
          False
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock 0 [] [R.requireCall (NP.primitiveCall 2 p [LReg 0, LReg 1]), LCmp 3 LGc LEq (LReg 2) (LImm 6)] (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [] (LRet [LImm 203]),
            LowBlock 2 [] [] (LRet [LImm 405])
          ]
      strCodeFn nm ixVal =
        LowFunction nm False [(0, LGc)] [LGc] [LowBlock 0 [] [LCall [(1, LGc)] (LSymbol "mlf.code.string") [(LGc, LReg 0), (LGc, ixVal)]] (LRet [LReg 1])]
      strCodeRegFn nm =
        LowFunction nm False [(0, LGc), (1, LGc)] [LGc] [LowBlock 0 [] [LCall [(2, LGc)] (LSymbol "mlf.code.string") [(LGc, LReg 0), (LGc, LReg 1)]] (LRet [LReg 2])]
      foldPrim1 code immVal =
        Spec.specialize (LowFunction "fold_prim1" False [] [LGc] [LowBlock 0 [] [prim1Call 0 code (LImm immVal)] (LRet [LReg 0])])

  -- 1. Every registered helper (including new mlf.unary.* and 9 boxed mlf.integer.*) verifies & lowers across all 4 ABIs.
  forM_ H.helperDefinitions $ \fn ->
    checkAll4ABIs ("helper " ++ HBase.unpack (H.helperName fn)) fn
  -- Verify independent [LGc] -> [LGc] unary helper signatures.
  forM_ ["mlf.unary.97", "mlf.unary.98", "mlf.unary.113", "mlf.unary.114", "mlf.unary.115"] $ \nm ->
    case H.helperSignature (HBase.literal nm) of
      T.Just (R.Signature [LGc] [LGc]) -> pure ()
      _ -> fail ("expected [LGc]->[LGc] signature for " ++ nm)
  -- Verify boxed decoding is strictly limited to the 9 binary ops (never add/sub/mul/quot/rem).
  forM_ [T.PAddInt, T.PSubInt, T.PMulInt, T.PQuotInt, T.PRemInt] $ \p ->
    case BM.lookup HBase.v_compareString (H.integerName p) H.helperTable of
      T.Nothing -> fail ("missing helper " ++ HBase.unpack (H.integerName p))
      T.Just fn -> checkCond ("no boxed LLoad in " ++ HBase.unpack (H.integerName p)) (not (hasLoad fn))
  forM_ [T.PEqInt, T.PLtInt, T.PUnsignedLtInt, T.PAndInt, T.POrInt, T.PXorInt, T.PShiftLInt, T.PShiftRInt, T.PUnsignedShiftRInt] $ \p ->
    case BM.lookup HBase.v_compareString (H.integerName p) H.helperTable of
      T.Nothing -> fail ("missing boxed helper " ++ HBase.unpack (H.integerName p))
      T.Just fn -> checkCond ("boxed LLoad present in " ++ HBase.unpack (H.integerName p)) (hasLoad fn)

  -- 2. Unary bit-count (0 -> 64/64/0, -1 -> 0/0/64) and CharCode/CharFromCode constant folds & boundary rejections.
  checkCond "clz(0) -> 64" (hasCopy 129 (foldPrim1 113 1) && not (hasCallSym "mlf_prim1" (foldPrim1 113 1)))
  checkCond "ctz(0) -> 64" (hasCopy 129 (foldPrim1 114 1) && not (hasCallSym "mlf_prim1" (foldPrim1 114 1)))
  checkCond "popcount(0) -> 0" (hasCopy 1 (foldPrim1 115 1) && not (hasCallSym "mlf_prim1" (foldPrim1 115 1)))
  checkCond "clz(-1) -> 0" (hasCopy 1 (foldPrim1 113 (-1)) && not (hasCallSym "mlf_prim1" (foldPrim1 113 (-1))))
  checkCond "ctz(-1) -> 0" (hasCopy 1 (foldPrim1 114 (-1)) && not (hasCallSym "mlf_prim1" (foldPrim1 114 (-1))))
  checkCond "popcount(-1) -> 64" (hasCopy 129 (foldPrim1 115 (-1)) && not (hasCallSym "mlf_prim1" (foldPrim1 115 (-1))))
  checkCond "charCode(0)" (hasCopy 1 (foldPrim1 97 1))
  checkCond "charFromCode(0xD800) surrogate accepted" (hasCopy 110593 (foldPrim1 98 110593))
  checkCond "charFromCode(0x10ffff) accepted" (hasCopy 2228223 (foldPrim1 98 2228223))
  checkCond "charFromCode(-1) keeps mlf_prim1" (hasCallSym "mlf_prim1" (foldPrim1 98 (-1)))
  checkCond "charFromCode(0x110000) keeps mlf_prim1" (hasCallSym "mlf_prim1" (foldPrim1 98 2228225))
  checkCond "charFromCode(False=2) keeps mlf_prim1" (hasCallSym "mlf_prim1" (foldPrim1 98 2))

  -- 3. Unknown / dynamic mlf_prim1 must NOT be specialized and must NOT mark result Ready.
  let unkPrim1 =
        Spec.specialize
          ( LowFunction
              "unk_prim1"
              False
              [(0, LGc)]
              [LGc]
              [ LowBlock 0 [] [prim1Call 1 55 (LReg 0), LCall [(2, LGc)] (LSymbol "mlf.force") [(LGc, LReg 1)]] (LRet [LReg 2])
              ]
          )
      dynPrim1 =
        Spec.specialize
          ( LowFunction
              "dyn_prim1"
              False
              [(0, LI64), (1, LGc)]
              [LGc]
              [ LowBlock 0 [] [LCall [(2, LGc)] (LSymbol "mlf_prim1") [(LI64, LReg 0), (LGc, LReg 1)], LCall [(3, LGc)] (LSymbol "mlf.force") [(LGc, LReg 2)]] (LRet [LReg 3])
              ]
          )
  checkAll4ABIs "unk_prim1" unkPrim1
  checkAll4ABIs "dyn_prim1" dynPrim1
  checkCond "unk_prim1 keeps mlf_prim1 and force" (hasCallSym "mlf_prim1" unkPrim1 && hasCallSym "mlf.force.deferred" unkPrim1)
  checkCond "dyn_prim1 keeps mlf_prim1 and force" (hasCallSym "mlf_prim1" dynPrim1 && hasCallSym "mlf.force.deferred" dynPrim1)

  -- 4. Never pre-read immediates on invalid shift/eq/stringCodeAt literals; preserve single-use guard.
  let lsrFalseImm = Spec.specialize (binImmRFn "lsr_false_imm" T.PUnsignedShiftRInt 2)
      lsr64Imm = Spec.specialize (binImmRFn "lsr_64_imm" T.PUnsignedShiftRInt 129)
      eqFalseImm = Spec.specialize (binImmLFn "eq_false_imm" T.PEqInt 2)
      strNegImm = Spec.specialize (strCodeFn "str_neg_imm" (LImm (-1)))
      strImmBase = Spec.specialize (LowFunction "str_imm_base" False [] [LGc] [LowBlock 0 [] [LCall [(0, LGc)] (LSymbol "mlf.code.string") [(LGc, LImm 2), (LGc, LImm 1)]] (LRet [LReg 0])])
      multiUseUlt =
        Spec.specialize
          ( LowFunction
              "multi_use_ult"
              False
              [(0, LGc), (1, LGc)]
              [LGc]
              [ LowBlock 0 [] [R.requireCall (NP.primitiveCall 2 T.PUnsignedLtInt [LReg 0, LReg 1]), LCmp 3 LGc LEq (LReg 2) (LImm 6)] (LBranch (LReg 3) (LowEdge 1 [LReg 2]) (LowEdge 2 [LReg 2])),
                LowBlock 1 [(4, LGc)] [] (LRet [LReg 4]),
                LowBlock 2 [(5, LGc)] [] (LRet [LReg 5])
              ]
          )
  forM_
    [ ("lsr_false_imm", lsrFalseImm),
      ("lsr_64_imm", lsr64Imm),
      ("eq_false_imm", eqFalseImm),
      ("str_neg_imm", strNegImm),
      ("str_imm_base", strImmBase)
    ]
    $ \(lbl, fn) -> do
      checkAll4ABIs lbl fn
      checkCond (lbl ++ " has 0 LLoad") (not (hasLoad fn))
  checkAll4ABIs "multi_use_ult" multiUseUlt

  -- 5. Exhausted fuel routes unary to mlf.unary.*, binary to mlf.integer.*, stringCodeAt to mlf.code.string.
  let fClz = Spec.specializeWith 1 (prim1Fn "f_clz" 113)
      fChar = Spec.specializeWith 1 (prim1Fn "f_char" 98)
      fLsr = Spec.specializeWith 1 (binFn "f_lsr" T.PUnsignedShiftRInt)
      fStr = Spec.specializeWith 2 (strCodeRegFn "f_str")
  checkAll4ABIs "f_clz" fClz
  checkAll4ABIs "f_char" fChar
  checkAll4ABIs "f_lsr" fLsr
  checkAll4ABIs "f_str" fStr
  checkCond "f_clz -> mlf.unary.113" (hasCallSym "mlf.unary.113" fClz)
  checkCond "f_char -> mlf.unary.98" (hasCallSym "mlf.unary.98" fChar)
  checkCond "f_lsr -> mlf.integer.112" (hasCallSym "mlf.integer.112" fLsr)
  checkCond "f_str -> mlf.code.string" (hasCallSym "mlf.code.string" fStr)

  -- 6. Full inline specialization of all 5 unary, 9 binary, comparisonBranch, and ASCII stringCodeAt across all 4 ABIs.
  let inlineClients =
        [ ("spec_char_code", Spec.specialize (prim1Fn "sc97" 97)),
          ("spec_char_from_code", Spec.specialize (prim1Fn "sc98" 98)),
          ("spec_clz", Spec.specialize (prim1Fn "sc113" 113)),
          ("spec_ctz", Spec.specialize (prim1Fn "sc114" 114)),
          ("spec_popcount", Spec.specialize (prim1Fn "sc115" 115)),
          ("spec_eq", Spec.specialize (binFn "sb_eq" T.PEqInt)),
          ("spec_lt", Spec.specialize (binFn "sb_lt" T.PLtInt)),
          ("spec_ult", Spec.specialize (binFn "sb_ult" T.PUnsignedLtInt)),
          ("spec_and", Spec.specialize (binFn "sb_and" T.PAndInt)),
          ("spec_or", Spec.specialize (binFn "sb_or" T.POrInt)),
          ("spec_xor", Spec.specialize (binFn "sb_xor" T.PXorInt)),
          ("spec_shl", Spec.specialize (binFn "sb_shl" T.PShiftLInt)),
          ("spec_ashr", Spec.specialize (binFn "sb_ashr" T.PShiftRInt)),
          ("spec_lsr", Spec.specialize (binFn "sb_lsr" T.PUnsignedShiftRInt)),
          ("spec_lsr_imm2", Spec.specialize (binImmRFn "sb_lsr_i2" T.PUnsignedShiftRInt 5)),
          ("spec_ult_branch", Spec.specialize (branchBinFn "sb_ult_br" T.PUnsignedLtInt)),
          ("spec_eq_branch", Spec.specialize (branchBinFn "sb_eq_br" T.PEqInt)),
          ("spec_str_reg", Spec.specialize (strCodeRegFn "sc_str_reg")),
          ("spec_str_imm0", Spec.specialize (strCodeFn "sc_str_imm0" (LImm 1)))
        ]
  forM_ inlineClients $ \(lbl, fn) -> checkAll4ABIs lbl fn
  let strRegSpec = Spec.specialize (strCodeRegFn "sc_str_reg2")
  checkCond "inline mlf.code.string uses mlf_string_code_at fallback" (hasCallSym "mlf_string_code_at" strRegSpec && not (hasCallSym "mlf.code.string" strRegSpec))

  -- 7. O(1)-stack long-block specialization stress (41,000 instructions in one block
  -- across stringCodeAtCall, unaryCall constant-fold, and binary integerCall).
  let mkLongOps total build =
        let go i acc =
              seq i $
                seq acc $
                  if i < 0
                    then acc
                    else
                      let inst = build i
                          acc' = inst : acc
                       in seq inst (seq acc' (go (i - 1) acc'))
         in go (total - 1) []
      countFnOps (LowFunction _ _ _ _ blks) =
        let go acc remaining =
              seq acc $ case remaining of
                [] -> acc
                LowBlock _ _ ops _ : rest -> go (acc + length ops) rest
         in go 0 blks
      longStr =
        Spec.specialize
          ( LowFunction
              "long_str_41k"
              False
              [(0, LGc), (1, LGc)]
              [LGc]
              [ LowBlock
                  0
                  []
                  (mkLongOps 41000 (\i -> LCall [(i + 2, LGc)] (LSymbol "mlf.code.string") [(LGc, LReg 0), (LGc, LReg 1)]))
                  (LRet [LReg 41001])
              ]
          )
      longUnary =
        Spec.specialize
          ( LowFunction
              "long_unary_41k"
              False
              []
              [LGc]
              [ LowBlock
                  0
                  []
                  (mkLongOps 41000 (\i -> prim1Call i 113 (LImm 1)))
                  (LRet [LReg 40999])
              ]
          )
      longBin =
        Spec.specialize
          ( LowFunction
              "long_bin_41k"
              False
              [(0, LGc), (1, LGc)]
              [LGc]
              [ LowBlock
                  0
                  []
                  (mkLongOps 41000 (\i -> R.requireCall (NP.primitiveCall (i + 2) T.PUnsignedShiftRInt [LReg 0, LReg 1])))
                  (LRet [LReg 41001])
              ]
          )
  checkCond "long_str_41k ops == 42700" (countFnOps longStr == 42700)
  checkCond "long_unary_41k ops == 41000" (countFnOps longUnary == 41000)
  checkCond "long_bin_41k ops == 44456" (countFnOps longBin == 44456)
  pure ()
