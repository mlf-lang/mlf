{-# LANGUAGE OverloadedStrings #-}

module NativeDominance (main, run) where

import qualified Bootstrap.IntMap as M
import qualified Bootstrap.IntSet as S
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Codegen as CG
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.Kernel as K
import qualified Bootstrap.LLVM.ScalarHint as SH
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as BM
import qualified Bootstrap.NCG as NCG
import qualified Bootstrap.NCG.Arm64.Alloc as AAlloc
import qualified Bootstrap.NCG.Arm64.Encode as AEncode
import qualified Bootstrap.NCG.Arm64.Fixup as AFixup
import qualified Bootstrap.NCG.Arm64.Frame as AFrame
import qualified Bootstrap.NCG.Arm64.Lower as Arm64
import qualified Bootstrap.NCG.Arm64.Physical as A64
import qualified Bootstrap.NCG.Arm64.Select as ASelect
import qualified Bootstrap.NCG.MachineVerify as AVerify
import qualified Bootstrap.NCG.Object as Obj
import qualified Bootstrap.NCG.StackMap as SM
import qualified Bootstrap.NCG.X86_64.Alloc as XAlloc
import qualified Bootstrap.NCG.X86_64.Fixup as XFixup
import qualified Bootstrap.NCG.X86_64.Frame as XFrame
import qualified Bootstrap.NCG.X86_64.Lower as X86
import qualified Bootstrap.NCG.X86_64.MachineVerify as XVerify
import qualified Bootstrap.NCG.X86_64.Physical as X64
import qualified Bootstrap.NCG.X86_64.Select as XSelect
import qualified Bootstrap.Native.Builder as Build
import qualified Bootstrap.Native.Case as Case
import qualified Bootstrap.Native.Closure as Closure
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Lower as Lower
import qualified Bootstrap.Native.Prepare as Prep
import qualified Bootstrap.Native.Primitive as NP
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Specialize as Spec
import qualified Bootstrap.Native.Verify as V
import qualified Bootstrap.Native.Workers as W
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as BS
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

  -- The first walk sees block 4 through 2. The cycle also has an entry
  -- through 3 and 5, so 2 cannot dominate a use after the cycle.
  let edge i = LowEdge i []
      branch a b = LBranch (LImm 1) (edge a) (edge b)
      twoEntries r =
        [ LowBlock 0 [] code (LJump (edge 1)),
          LowBlock 1 [] [] (branch 2 3),
          LowBlock 2 [] [copy 17] (LJump (edge 4)),
          LowBlock 3 [] [] (LJump (edge 5)),
          LowBlock 4 [] [] (branch 5 6),
          LowBlock 5 [] [] (LJump (edge 4)),
          LowBlock 6 [] [] (LRet [LReg r])
        ]
  expect "" (twoEntries 16)
  expect "block 6: definition does not dominate use of %17" (twoEntries 17)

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
  prB3c2StructuralChecks
  noAllocContractChecks

checkInput4 :: (HBase.String -> T.Maybe R.Signature) -> String -> SM.Input -> IO ()
checkInput4 sig label input = do
  let expect stage res = case res of
        T.Right _ -> pure ()
        T.Left err -> fail (label ++ " " ++ stage ++ ": " ++ HBase.unpack err)
      arm abi = Arm64.lowerInput abi AVerify.OptInPublicPair input
      x86 cc = X86.lowerInput cc (XVerify.StrictReturns (const T.Nothing)) input
  expect "verifyLow" (V.verifyLow sig (SM.inputFunction input))
  expect "DarwinArm64" (arm AFrame.DarwinArm64ABI)
  expect "LinuxAAPCS64" (arm AFrame.LinuxAAPCS64)
  expect "SysV64" (x86 X64.ABISysV64)
  expect "Win64" (x86 X64.ABIWin64)

-- PR-B3c-1 (Wave B): verify unary bit-count/Char helpers, 9-op boxed-INTEGER
-- slow paths, comparisonBranch/integerCall SSA boundaries, ASCII stringCodeAt
-- inlining, and 4-ABI lowering (MachO Arm64, ELF Arm64, SysV64, Win64).
prB3c1FastPathChecks :: IO ()
prB3c1FastPathChecks = do
  let sig name = case R.runtimeSignature name of
        T.Nothing -> H.helperSignature name
        known -> known
      checkCond label ok = unless ok (fail ("PR-B3c-1 check failed: " ++ label))
      checkAll4ABIs label fn = checkInput4 sig label (NCG.specializedInput fn)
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
    checkInput4 sig ("helper " ++ HBase.unpack (H.helperName fn)) (NCG.helperInput fn)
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
              seq i
                $ seq acc
                $ if i < 0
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

  -- PR-B3e-1: Frameless helper proofs, mlf.apply.2 private continuations, and knownSmall soundness/fuel/stack checks:
  prB3e1Checks
  -- PR-B3e-2: DirectWorkerExport remaining-only wrappers, streamNative direct promotion,
  -- alias trampolines, WW adapter retention, 4-format object emission & 20k stack safety:
  prB3e2DirectExportChecks
  -- PR-B3e-3: P1 helper ABI floor & 4B tail, P2 closed-family collision-free shift,
  -- Mixed bit-2 split, negative fallbacks, O(log N) binary tree & 256-arm 2 MiB stack check:
  prB3e3CaseAndHelperChecks
  byteSwapChecks

byteSwapChecks :: IO ()
byteSwapChecks = do
  let swap ty =
        LowFunction
          "swap"
          False
          [(0, ty)]
          [ty]
          [LowBlock 0 [] [LUnary 1 ty LByteSwap (LReg 0)] (LRet [LReg 1])]
      verified = V.verifyLow (const T.Nothing) . swap
      expect result = case result of
        T.Right x -> pure x
        T.Left msg -> fail (HBase.unpack msg)
  forM_ [LI1, LI8, LI16, LGc, LPtr, LF64] $ \ty ->
    case verified ty of
      T.Left _ -> pure ()
      T.Right _ -> fail "accepted an invalid byte swap width"
  -- Reference words from the independent assembler, including nonzero
  -- register indices and the two different REV encodings.
  r32 <- expect (AEncode.encode (A64.AREV (A64.W 12) (A64.W 9)) 0)
  r64 <- expect (AEncode.encode (A64.AREV (A64.X 10) (A64.X 13)) 0)
  unless (r32 == 0x5ac0092c && r64 == 0xdac00daa) (fail "REV encoding")
  forM_ [LI32, LI64] $ \ty -> do
    _ <- expect (verified ty)
    let isRev op = case op of
          A64.AREV (A64.W _) (A64.W _) -> sameType ty LI32
          A64.AREV (A64.X _) (A64.X _) -> sameType ty LI64
          _ -> False
        isSwap op = case op of
          X64.XBswap (X64.E _) -> sameType ty LI32
          X64.XBswap (X64.R _) -> sameType ty LI64
          _ -> False
    forM_ [AFrame.DarwinArm64ABI, AFrame.LinuxAAPCS64] $ \abi -> do
      code <- expect (Arm64.lowerFunctionFor abi (swap ty))
      unless (any isRev code) (fail "missing width-specific REV")
    forM_ [X64.ABISysV64, X64.ABIWin64] $ \abi -> do
      code <- expect (X86.lowerFunction abi (const T.Nothing) (swap ty))
      unless (any isSwap code) (fail "missing width-specific BSWAP")

-- PR-B3c-2 (structural cleanup): verify:
--   1. O(n log n) tail-recursive Closure.schedule on N=20,000 under 2 MiB stack
--   2. K.kernels locks removed in Workers.plan (contifies local numeric loop)
--   3. STArray write-barrier skip (positive/negative/shadowing/bounds-before-delay across all 4 ABIs)
prB3c2StructuralChecks :: IO ()
prB3c2StructuralChecks = do
  let checkCond label ok = unless ok (fail ("PR-B3c-2 check failed: " ++ label))
      expectRight label res = case res of
        T.Right v -> pure v
        T.Left err -> fail ("PR-B3c-2 " ++ label ++ ": " ++ HBase.unpack err)
      nm i s = T.XName i s
      app1 f a = IR.CApp f a
      app2 f a b = IR.CApp (IR.CApp f a) b
      app3 f a b c = IR.CApp (IR.CApp (IR.CApp f a) b) c
      prim1 p a = app1 (IR.CPrim p) a
      prim2 p a b = app2 (IR.CPrim p) a b
      prim3 p a b c = app3 (IR.CPrim p) a b c
      stdTags =
        BM.fromList
          HBase.v_compareString
          [ ("Unit", (0, 0)),
            ("Pair", (1, 2))
          ]
      stdGroups = [["Unit"], ["Pair"]]
      stdFacts = WW.emptyCodegenFacts
      lowerUnitWith facts isIO term = do
        let body = Prep.prepareBody term stdTags stdGroups facts Prep.emptyBindings
            unit = Prep.PreparedNativeUnit body (Prep.FusedEntry isIO)
        Lower.Lowered fns _ _ _ <-
          expectRight
            "foldNative"
            (Lower.foldNative (\sigs acc fn -> T.Right ((sigs, fn) : acc)) [] unit)
        forM_ fns $ \(sigs, fn0) -> do
          let fn = Spec.specialize fn0
              lookupSig s = case BM.lookup HBase.v_compareString s sigs of
                T.Just x -> T.Just x
                T.Nothing -> case R.runtimeSignature s of
                  T.Nothing -> H.helperSignature s
                  known -> known
              fname = case fn of LowFunction n _ _ _ _ -> HBase.unpack n
          checkInput4 lookupSig fname (NCG.specializedInput fn)
        pure (map snd fns)
      lowerUnit = lowerUnitWith stdFacts False
      allOps fns = [op | LowFunction _ _ _ _ blks <- fns, LowBlock _ _ ops _ <- blks, op <- ops]
      hasCall name fns = any (\op -> case op of LCall _ (LSymbol s) _ -> HBase.unpack s == name; _ -> False) (allOps fns)
      findBodyFn fns =
        case [fn | fn@(LowFunction n _ _ _ _) <- fns, HBase.unpack n == "mlf.unit.body"] of
          fn : _ -> fn
          [] -> error "missing mlf.unit.body"
      firstOpIndex predOp (LowFunction _ _ _ _ blks) =
        let ops = [op | LowBlock _ _ os _ <- blks, op <- os]
         in case [idx | (idx, op) <- zip [0 :: Int ..] ops, predOp op] of
              i : _ -> Just i
              [] -> Nothing

  -- 1. Closure.schedule semantic trajectories (empty/single/duplicate/error order) and
  --    O(1)-stack stress on N = 150,000 (both non-empty and empty order) under 2 MiB stack:
  do
    let emitTag tag = Build.define (\r -> LCopy r LI64 (LImm tag))
        traceImms (LowFunction _ _ _ _ blks) =
          [n | LowBlock _ _ ops _ <- blks, LCopy _ LI64 (LImm n) <- ops]
        runSchedVals order strictActs lazyActs =
          case Build.run
            (Closure.schedule order strictActs lazyActs)
            (Build.Buffer 0 1 (Build.Open 0 [] []) [] Closure.initial) of
            T.Left err -> T.Left err
            T.Right (vals, Build.Buffer _ _ (Build.Open _ _ revOps) _ _) ->
              let trace = [n | LCopy _ LI64 (LImm n) <- reverse revOps]
               in T.Right (vals, trace)
            T.Right _ -> T.Left "unexpected sealed buffer"

    -- Empty order: skips strict, runs lazy left-to-right
    (valsEmpty, traceEmpty) <- expectRight "schedule empty" (runSchedVals [] [emitTag 99] [emitTag 10, emitTag 20, emitTag 30])
    checkCond "schedule empty trace" (traceEmpty == [10, 20, 30])
    checkCond "schedule empty values" (case valsEmpty of [LReg 0, LReg 1, LReg 2] -> True; _ -> False)

    -- Single strict element: runs strict once, skips lazy[0]
    (valsSingle, traceSingle) <- expectRight "schedule single" (runSchedVals [0] [emitTag 100] [emitTag 1])
    checkCond "schedule single trace" (traceSingle == [100])
    checkCond "schedule single values" (case valsSingle of [LReg 0] -> True; _ -> False)

    -- Duplicate & out-of-order [2, 0, 2]: runs strict[2], strict[0], strict[2] (last overwrites), then lazy[1]
    (valsDup, traceDup) <-
      expectRight
        "schedule [2,0,2]"
        (runSchedVals [2, 0, 2] [emitTag 10, emitTag 20, emitTag 30] [emitTag 1, emitTag 2, emitTag 3])
    checkCond "schedule [2,0,2] execution trace" (traceDup == [30, 10, 30, 2])
    checkCond "schedule [2,0,2] last-write-wins slot 2" (case valsDup of [LReg 1, LReg 3, LReg 2] -> True; _ -> False)

    -- Error ordering: negative/OOB index reports invalid demand index and does NOT preempt earlier action failure
    case runSchedVals [0, -1] [emitTag 10] [emitTag 1] of
      T.Left err -> checkCond "schedule negative index message" (HBase.unpack err == "invalid demand index -1")
      T.Right _ -> fail "schedule accepted negative index"
    case runSchedVals [0, 3] [emitTag 10] [emitTag 1] of
      T.Left err -> checkCond "schedule OOB index message" (HBase.unpack err == "invalid demand index 3")
      T.Right _ -> fail "schedule accepted OOB index"
    case runSchedVals [0, -1] [Build.failure "first-strict-boom"] [emitTag 1] of
      T.Left err -> checkCond "schedule does not preempt earlier failure" (HBase.unpack err == "first-strict-boom")
      T.Right _ -> fail "schedule ignored earlier strict failure"
    case runSchedVals [0] [emitTag 10, emitTag 20] [emitTag 1, Build.failure "late-lazy-boom", emitTag 3] of
      T.Left err -> checkCond "schedule late lazy failure" (HBase.unpack err == "late-lazy-boom")
      T.Right _ -> fail "schedule ignored late lazy failure"

    -- Stress N = 150,000 for BOTH non-empty order and empty order, consuming every returned LowValue
    let nSched = 150000 :: Int64
        order = [nSched - 1, nSched - 3 .. 1]
        mkStrict i = Build.result (LImm (1000000 + i))
        mkLazy i = Build.result (LImm i)
        sumVals acc [] = acc
        sumVals acc (LImm x : xs) = let next = acc + x in next `seq` sumVals next xs
        sumVals _ _ = -1
        expectedNonEmpty = sum [if odd i then 1000000 + i else i | i <- [0 .. nSched - 1]]
        expectedEmpty = sum [0 .. nSched - 1]
        schedStress name ord expSum =
          Build.function
            name
            False
            []
            [LI64]
            ( \_ -> do
                vals <- Closure.schedule ord (map mkStrict [0 .. nSched - 1]) (map mkLazy [0 .. nSched - 1])
                let total = sumVals 0 vals
                if total == expSum
                  then Build.close (LRet [LImm total])
                  else Build.failure "unexpected schedule checksum"
            )
            Closure.initial
    (fnNonEmpty, _) <- expectRight "Closure.schedule 150k non-empty" (schedStress "sched_150k_ord" order expectedNonEmpty)
    (fnEmpty, _) <- expectRight "Closure.schedule 150k empty" (schedStress "sched_150k_empty" [] expectedEmpty)
    checkCond "schedule 150k non-empty checksum emitted" (null (traceImms fnNonEmpty))
    checkCond "schedule 150k empty checksum emitted" (null (traceImms fnEmpty))
    pure ()

  -- 2. K.kernels locks removed:
  --    (a) anchored local numeric IO loop is proved in K.kernelsExcluding first, then contified into CJoinRec + CJump for go;
  --    (b) non-contified anchored numeric IO worker gets private WW planning (PUnboxedDouble) and preserves LibraryEntry export slot.
  do
    let go = nm 60 "go"
        i = nm 61 "i"
        acc = nm 62 "acc"
        n = nm 63 "n"
        hasJoinRecFor target expr = case expr of
          IR.CJoinRec _ defs body ->
            any (\(jn, _, _) -> IR.eqXName jn target) defs
              || any (\(_, _, rhs) -> hasJoinRecFor target rhs) defs
              || hasJoinRecFor target body
          IR.CLam _ _ b -> hasJoinRecFor target b
          IR.CApp f a -> hasJoinRecFor target f || hasJoinRecFor target a
          IR.CLet _ _ a b -> hasJoinRecFor target a || hasJoinRecFor target b
          IR.CLetRec ds b -> any (\(_, _, rhs) -> hasJoinRecFor target rhs) ds || hasJoinRecFor target b
          IR.CJoin _ _ _ rhs b -> hasJoinRecFor target rhs || hasJoinRecFor target b
          IR.CCase s _ _ alts -> hasJoinRecFor target s || any (\(IR.CoreAlt _ b) -> hasJoinRecFor target b) alts
          _ -> False
        hasJumpTo target expr = case expr of
          IR.CJump jn args -> IR.eqXName jn target || any (hasJumpTo target) args
          IR.CLam _ _ b -> hasJumpTo target b
          IR.CApp f a -> hasJumpTo target f || hasJumpTo target a
          IR.CLet _ _ a b -> hasJumpTo target a || hasJumpTo target b
          IR.CLetRec ds b -> any (\(_, _, rhs) -> hasJumpTo target rhs) ds || hasJumpTo target b
          IR.CJoin _ _ _ rhs b -> hasJumpTo target rhs || hasJumpTo target b
          IR.CJoinRec _ ds b -> any (\(_, _, rhs) -> hasJumpTo target rhs) ds || hasJumpTo target b
          IR.CCase s _ _ alts -> hasJumpTo target s || any (\(IR.CoreAlt _ b) -> hasJumpTo target b) alts
          _ -> False
        kernelLoop =
          IR.CLam n IR.RepInt $
            IR.CLetRec
              [ ( go,
                  IR.RepPtr,
                  IR.CLam i IR.RepInt
                    $ IR.CLam acc IR.RepInt
                    $ prim3
                      T.PIfThenElse
                      (prim2 T.PLtInt (IR.CVar i) (IR.CVar n))
                      (app2 (IR.CVar go) (prim2 T.PAddInt (IR.CVar i) (IR.CInt 1)) (prim2 T.PAddInt (IR.CVar acc) (IR.CVar i)))
                      (prim1 T.PIOReturn (IR.CVar acc))
                )
              ]
              (app2 (IR.CVar go) (IR.CInt 0) (IR.CInt 0))
    checkCond
      "kernelLoop go is anchored in legacy K.kernelsExcluding"
      (BS.member IR.compareXName go (K.kernelsExcluding S.empty (A.collect kernelLoop)))
    let unit = Prep.PreparedNativeUnit (Prep.prepareBody kernelLoop stdTags stdGroups stdFacts Prep.emptyBindings) (Prep.FusedEntry False)
    W.WorkerPlan planned _ _ _ _ _ _ <- expectRight "Workers.plan kernelLoop" (W.plan unit)
    checkCond "K.kernels unlocked contifies anchored go into CJoinRec" (hasJoinRecFor go planned)
    checkCond "K.kernels unlocked emits CJump to go" (hasJumpTo go planned)
    _ <- lowerUnit kernelLoop

    -- Non-contified anchored worker (called in non-tail PIOBind position) with Double parameter:
    -- proves K.kernelsExcluding contains kwork, private planning unboxes Double (PUnboxedDouble),
    -- and LibraryEntry export slot protects & exports kwork.
    let kwork = nm 64 "kwork"
        ki = nm 65 "ki"
        kd = nm 66 "kd"
        kn = nm 67 "kn"
        kr = nm 68 "kr"
        kworkDef =
          ( kwork,
            IR.RepPtr,
            IR.CLam kn IR.RepInt
              $ IR.CLam ki IR.RepInt
              $ IR.CLam kd IR.RepDouble
              $ prim3
                T.PIfThenElse
                (prim2 T.PLtDouble (IR.CVar kd) (IR.CDouble 0.0))
                (prim1 T.PIOReturn (IR.CVar kd))
                ( prim3
                    T.PIfThenElse
                    (prim2 T.PLtInt (IR.CVar ki) (IR.CVar kn))
                    (app3 (IR.CVar kwork) (IR.CVar kn) (prim2 T.PAddInt (IR.CVar ki) (IR.CInt 1)) (prim2 T.PAddDouble (IR.CVar kd) (IR.CDouble 1.0)))
                    (prim1 T.PIOReturn (IR.CVar kd))
                )
          )
        nonContifiedKernel =
          IR.CLetRec
            [kworkDef]
            ( prim2
                T.PIOBind
                (app3 (IR.CVar kwork) (IR.CInt 4) (IR.CInt 0) (IR.CDouble 0.0))
                (IR.CLam kr IR.RepDouble (app3 (IR.CVar kwork) (IR.CInt 2) (IR.CInt 0) (IR.CVar kr)))
            )
    checkCond
      "non-contified kwork is anchored in legacy K.kernelsExcluding"
      (BS.member IR.compareXName kwork (K.kernelsExcluding S.empty (A.collect nonContifiedKernel)))
    let fusedBody = Prep.prepareBody nonContifiedKernel stdTags stdGroups stdFacts Prep.emptyBindings
        fusedUnit = Prep.PreparedNativeUnit fusedBody (Prep.FusedEntry True)
    W.WorkerPlan ncCore ncLocals ncExcl ncStrings ncRoots _ _ <- expectRight "Workers.plan nonContified" (W.plan fusedUnit)
    checkCond "non-contified kwork remains a local worker" (BM.member IR.compareXName kwork ncLocals)
    let W.PrivatePlan ncEntries _ =
          W.planPrivate (Prep.FusedEntry True) stdTags stdTags M.empty stdFacts (M.keysSet ncStrings) ncExcl ncRoots M.empty ncLocals ncCore
        hasUnboxedDoubleParam entry =
          any (\p -> case p of W.PUnboxedDouble _ _ -> True; _ -> False) (W.peParams entry)
    case M.lookup (IR.xNameId kwork) ncEntries of
      T.Nothing -> fail "PR-B3c-2 missing PrivateEntry for anchored non-contified kwork"
      T.Just entry ->
        checkCond "unlocked planPrivate WW-unboxes anchored kwork Double param" (hasUnboxedDoubleParam entry)
    let libEntry = Prep.LibraryEntry "test.k" 0 1 [] [(0, [])] [(0, kwork)]
        libUnit = Prep.PreparedNativeUnit fusedBody libEntry
    W.WorkerPlan _ _ _ _ _ libExports libStubs <- expectRight "Workers.plan LibraryEntry kwork" (W.plan libUnit)
    checkCond "LibraryEntry exports anchored kwork slot" (not (null libExports) && not (null libStubs))
    _ <- lowerUnitWith stdFacts True nonContifiedKernel
    pure ()

  -- 3. STArray write-barrier skip (positive, negative, local shadowing, and bounds-before-delay):
  do
    let arr = nm 80 "arr"
        u = nm 81 "u"
        v = nm 82 "v"
        s = nm 83 "s"
        mkStWrite valExpr =
          prim1
            T.PRunST
            ( prim2
                T.PSTBind
                (prim2 T.PNewSTArray (IR.CInt 4) (IR.CInt 0))
                ( IR.CLam arr IR.RepPtr $
                    prim2
                      T.PSTBind
                      (prim3 T.PWriteSTArray (IR.CVar arr) (IR.CInt 0) valExpr)
                      (IR.CLam u IR.RepPtr (prim1 T.PSTReturn (IR.CInt 1)))
                )
            )
    -- Positive cases: 0 mlf.wb.slot
    forM_
      [ ("CInt", IR.CInt 42),
        ("CBool", IR.CBool True),
        ("CDouble", IR.CDouble 3.5),
        ("CString", IR.CString "static"),
        ("NullaryCCon", IR.CCon "Unit"),
        ("TotalAddInt", prim2 T.PAddInt (IR.CInt 1) (IR.CInt 2))
      ]
      $ \(lbl, valExpr) -> do
        fns <- lowerUnit (mkStWrite valExpr)
        checkCond ("STArray WB elided for " ++ lbl) (not (hasCall "mlf.wb.slot" fns))

    -- Forced local with HintInt elides WB; unforced local with HintInt keeps WB
    let hintFacts = WW.CodegenFacts CF.emptyFacts M.empty (M.singleton 82 SH.HintInt)
        forcedHintTerm = IR.CLam v IR.RepInt (prim2 T.PSeq (IR.CVar v) (mkStWrite (IR.CVar v)))
        unforcedHintTerm = IR.CLam v IR.RepInt (mkStWrite (IR.CVar v))
    fnsForcedHint <- lowerUnitWith hintFacts False forcedHintTerm
    fnsUnforcedHint <- lowerUnitWith hintFacts False unforcedHintTerm
    checkCond "STArray WB elided for forced HintInt local" (not (hasCall "mlf.wb.slot" fnsForcedHint))
    checkCond "STArray WB kept for unforced HintInt local" (hasCall "mlf.wb.slot" fnsUnforcedHint)

    -- Negative cases: MUST keep mlf.wb.slot
    let dynStrTerm = IR.CLam s IR.RepPtr (mkStWrite (prim2 T.PConcatString (IR.CVar s) (IR.CString "x")))
        delayedQuotTerm = IR.CLam v IR.RepInt (mkStWrite (prim2 T.PQuotInt (IR.CInt 10) (IR.CVar v)))
        pairCtorTerm = mkStWrite (app2 (IR.CCon "Pair") (IR.CInt 1) (IR.CInt 2))
    fnsDynStr <- lowerUnit dynStrTerm
    fnsDelayedQuot <- lowerUnit delayedQuotTerm
    fnsPair <- lowerUnit pairCtorTerm
    checkCond "STArray WB kept for dynamic String" (hasCall "mlf.wb.slot" fnsDynStr)
    checkCond "STArray WB kept for delayedPrimitive quotInt" (hasCall "mlf.wb.slot" fnsDelayedQuot)
    checkCond "STArray WB kept for non-nullary constructor Pair" (hasCall "mlf.wb.slot" fnsPair)

    -- Local shadowing of a static string id keeps WB; different-ID same-name local
    -- does not shadow static string id 85 (while keeping WB for id 86); UnboxedDouble skips WB
    let shadowStrings = M.singleton 85 "static-global"
        shadowCtx =
          Closure.Context
            BM.empty
            S.empty
            shadowStrings
            stdTags
            Prep.emptyBindings
            (Prep.FusedEntry False)
            stdFacts
            (Closure.UnitInfo M.empty (error "unused") BM.empty M.empty M.empty BM.empty M.empty)
        unshadowedScope = Closure.emptyScope
        shadowedScope = Closure.addLocal Closure.emptyScope (nm 85 "localDyn") (LReg 9) True
        sameNameDiffIdScope = Closure.addLocal Closure.emptyScope (nm 86 "g") (LReg 10) True
        unboxedDblScope = Closure.addBinding Closure.emptyScope (nm 88 "rawD") (Closure.UnboxedDouble (LReg 12))
        unboxedIntScope = Closure.addBinding Closure.emptyScope (nm 89 "rawI") (Closure.UnboxedInt (LReg 13))
    checkCond "unshadowed static string skips WB" (Lower.canSkipNativeSTWriteBarrier shadowCtx unshadowedScope (IR.CVar (nm 85 "g")))
    checkCond "local shadowing static string keeps WB" (not (Lower.canSkipNativeSTWriteBarrier shadowCtx shadowedScope (IR.CVar (nm 85 "localDyn"))))
    checkCond "different-ID same-name local does not shadow static string id 85" (Lower.canSkipNativeSTWriteBarrier shadowCtx sameNameDiffIdScope (IR.CVar (nm 85 "g")))
    checkCond "different-ID same-name local id 86 keeps WB" (not (Lower.canSkipNativeSTWriteBarrier shadowCtx sameNameDiffIdScope (IR.CVar (nm 86 "g"))))
    checkCond "UnboxedDouble skips WB" (Lower.canSkipNativeSTWriteBarrier shadowCtx unboxedDblScope (IR.CVar (nm 88 "rawD")))
    checkCond "NC-5 UnboxedInt keeps WB (may heap-box 64-bit Int)" (not (Lower.canSkipNativeSTWriteBarrier shadowCtx unboxedIntScope (IR.CVar (nm 89 "rawI"))))

    -- Bounds-before-delay ordering in PWriteSTArray: mlf_bounds_failure MUST precede delay(third) and LStore
    let boundsBeforeDelayTerm = mkStWrite (prim1 T.PPanic (IR.CString "val-panic"))
    fnsBbd <- lowerUnit boundsBeforeDelayTerm
    let bodyFn = findBodyFn fnsBbd
        isBounds op = case op of LCall _ (LSymbol sym) _ -> HBase.unpack sym == "mlf_bounds_failure"; _ -> False
        isDelayThunk op = case op of
          LCall _ (LSymbol sym) _ ->
            HBase.unpack sym == "mlf.thunk.inline" || HBase.unpack sym == "mlf_prim1"
          _ -> False
        isStore op = case op of LStore {} -> True; _ -> False
        bIdx = firstOpIndex isBounds bodyFn
        dIdx = firstOpIndex isDelayThunk bodyFn
        sIdx = firstOpIndex isStore bodyFn
    checkCond
      "PWriteSTArray checks bounds before delay(third) and before LStore"
      (case (bIdx, dIdx, sIdx) of (Just bi, Just di, Just si) -> bi < di && di < si; _ -> False)
    pure ()

prB3e1Checks :: IO ()
prB3e1Checks = do
  let checkCond label ok = unless ok (fail ("PR-B3e-1 check failed: " ++ label))
      expectRight label res = case res of
        T.Right v -> pure v
        T.Left err -> fail ("PR-B3e-1 " ++ label ++ ": " ++ HBase.unpack err)
      lookupSig name = case R.runtimeSignature name of
        T.Nothing -> H.helperSignature name
        known -> known
      prim2Call dest p a b = R.requireCall (NP.primitiveCall dest p [a, b])
      prim1Call dest code x = LCall [(dest, LGc)] (LSymbol "mlf_prim1") [(LI64, LImm code), (LGc, x)]
      allInsts (LowFunction _ _ _ _ blks) = [op | LowBlock _ _ ops _ <- blks, op <- ops]
      allTerms (LowFunction _ _ _ _ blks) = [t | LowBlock _ _ _ t <- blks]
      hasCallSym sym fn =
        any (\op -> case op of LCall _ (LSymbol s) _ -> HBase.unpack s == sym; _ -> False) (allInsts fn)
      hasOverflow fn =
        any (\op -> case op of LOverflow {} -> True; _ -> False) (allInsts fn)
      blockCount (LowFunction _ _ _ _ blks) = length blks
      verifyAndLowerAll4 label fn = checkInput4 lookupSig label (NCG.specializedInput fn)

  -- 1. Production helpers & specialized helpers: Arm64 + Linux SysV64 frameless/zero-spill proof
  --    for mlf.compare.string, mlf.eq.string, and mlf.apply.2 (plus Win64 mlf.apply.2 zero-frame
  --    and Win64 zero-spill checks).
  let findHelper name = case [fn | fn@(LowFunction n _ _ _ _) <- H.helperDefinitions, HBase.unpack n == name] of
        fn : _ -> fn
        [] -> error ("missing helper " ++ name)
      checkFramelessBothPaths name = forM_ [("raw", NCG.helperInput (findHelper name)), ("spec", NCG.specializedInput (Spec.specialize (findHelper name)))] $ \(tag, input) -> do
        let lbl = name ++ "[" ++ tag ++ "]"
            fn = SM.inputFunction input
        _ <- expectRight (lbl ++ " verifyLow") (V.verifyLow lookupSig fn)
        checkCond (lbl ++ " is leaf (0 LCall)") (not (any (\op -> case op of LCall {} -> True; _ -> False) (allInsts fn)))
        -- Arm64 Darwin & Linux AAPCS64
        am <- expectRight (lbl ++ " arm64 select") (ASelect.selectFunction fn)
        forM_ [("DarwinArm64", AFrame.DarwinArm64ABI), ("LinuxAAPCS64", AFrame.LinuxAAPCS64)] $ \(abiLbl, abi) -> do
          Arm64.Assigned _ (Arm64.Plan (AAlloc.Allocation _ aSlots aSaved _) aFrame _ aTrans) <-
            expectRight (lbl ++ " " ++ abiLbl ++ " assign") (Arm64.assignMachineWith abi (AVerify.StrictReturns (const T.Nothing)) am)
          checkCond (lbl ++ " " ++ abiLbl ++ " slots==0") (aSlots == 0)
          checkCond (lbl ++ " " ++ abiLbl ++ " saved==0") (aSaved == 0)
          checkCond (lbl ++ " " ++ abiLbl ++ " frameSize==0") (AFrame.frameSize aFrame == 0)
          checkCond (lbl ++ " " ++ abiLbl ++ " no deferred frames") (M.null aTrans)
        -- Linux SysV64
        xm <- expectRight (lbl ++ " x64 select") (XSelect.selectFunction fn)
        X86.Assigned _ (X86.Plan (XAlloc.Allocation _ xSlots xSaved _) xFrame _ xTrans) <-
          expectRight (lbl ++ " SysV64 assign") (X86.assignMachineWith X64.ABISysV64 (XVerify.StrictReturns (const T.Nothing)) xm)
        checkCond (lbl ++ " SysV64 slots==0") (xSlots == 0)
        checkCond (lbl ++ " SysV64 saved==0") (xSaved == 0)
        checkCond (lbl ++ " SysV64 frameSize==0") (XFrame.frameSize xFrame == 0)
        checkCond (lbl ++ " SysV64 no deferred frames") (M.null xTrans)
        xCode <- XFixup.stream <$> expectRight (lbl ++ " SysV64 lower") (X86.lowerInput X64.ABISysV64 (XVerify.StrictReturns (const T.Nothing)) input)
        checkCond (lbl ++ " SysV64 0 XPush") (not (any (\i -> case i of X64.XPush _ -> True; _ -> False) xCode))
        checkCond (lbl ++ " SysV64 0 XPop") (not (any (\i -> case i of X64.XPop _ -> True; _ -> False) xCode))
        -- Win64 honest check: mlf.apply.2 is 0-frame/0-saved; string helpers have 0 stack spill slots
        X86.Assigned _ (X86.Plan (XAlloc.Allocation _ wSlots wSaved _) wFrame _ wTrans) <-
          expectRight (lbl ++ " Win64 assign") (X86.assignMachineWith X64.ABIWin64 (XVerify.StrictReturns (const T.Nothing)) xm)
        checkCond (lbl ++ " Win64 slots==0") (wSlots == 0)
        checkCond (lbl ++ " Win64 no deferred frames") (M.null wTrans)
        whenApply2 name $ do
          checkCond (lbl ++ " Win64 apply.2 saved==0") (wSaved == 0)
          checkCond (lbl ++ " Win64 apply.2 frameSize==0") (XFrame.frameSize wFrame == 0)
      whenApply2 nm act = if nm == "mlf.apply.2" then act else pure ()

  forM_ ["mlf.compare.string", "mlf.eq.string", "mlf.apply.2"] checkFramelessBothPaths

  -- 2. mlf.apply.2 exact 0xC54E560100000000 constant, tail targets, and private continuation unique-caller proof:
  do
    let apply2Fn = findHelper "mlf.apply.2"
        multiFn = findHelper "mlf.apply.2.multi"
        closFn = findHelper "mlf.apply.2.closure"
        isLocal (LowFunction _ pub _ _ _) = not pub
    checkCond "mlf.apply.2.multi is Local" (isLocal multiFn)
    checkCond "mlf.apply.2.closure is Local" (isLocal closFn)
    -- Reachable from mlf.apply.2 via H.helpersFor
    let pulledNames = map (\(LowFunction n _ _ _ _) -> HBase.unpack n) (H.helpersFor ["mlf.apply.2"])
    checkCond "helpersFor mlf.apply.2 pulls .multi" ("mlf.apply.2.multi" `elem` pulledNames)
    checkCond "helpersFor mlf.apply.2 pulls .closure" ("mlf.apply.2.closure" `elem` pulledNames)
    -- Registered as Ready (NOT Small)
    checkCond "mlf.apply.2.multi is Ready in Spec.sites" (case BM.lookup HBase.v_compareString "mlf.apply.2.multi" Spec.sites of T.Just Spec.Ready -> True; _ -> False)
    checkCond "mlf.apply.2.closure is Ready in Spec.sites" (case BM.lookup HBase.v_compareString "mlf.apply.2.closure" Spec.sites of T.Just Spec.Ready -> True; _ -> False)
    checkCond "mlf.apply.2.multi not Small" (not (Spec.smallReturningName "mlf.apply.2.multi"))
    checkCond "mlf.apply.2.closure not Small" (not (Spec.smallReturningName "mlf.apply.2.closure"))
    -- Machine-code dispatch check on SysV64 and Arm64
    xApply2 <- XFixup.stream <$> expectRight "mlf.apply.2 SysV64 code" (X86.lowerInput X64.ABISysV64 (XVerify.StrictReturns (const T.Nothing)) (NCG.helperInput apply2Fn))
    aApply2 <- AFixup.stream <$> expectRight "mlf.apply.2 Arm64 code" (Arm64.lowerInput AFrame.DarwinArm64ABI AVerify.OptInPublicPair (NCG.helperInput apply2Fn))
    let xTailSyms = [HBase.unpack s | X64.XJmpSym s <- xApply2]
        aTailSyms = [HBase.unpack s | A64.ABTail s <- aApply2]
        hasExactMagic = any (\i -> case i of X64.XMovAbs _ imm -> imm == (-4229348437759361024); _ -> False) xApply2
        hasEmptyEnvRef = any (\i -> case i of X64.XLoadGotSym _ s -> HBase.unpack s == "mlf_static_empty_env"; X64.XLeaSym _ s -> HBase.unpack s == "mlf_static_empty_env"; _ -> False) xApply2
    checkCond "mlf.apply.2 SysV64 exact 0xC54E560100000000 constant" hasExactMagic
    checkCond "mlf.apply.2 SysV64 references mlf_static_empty_env" hasEmptyEnvRef
    forM_ ["mlf.apply.2.multi", "mlf.apply.2.closure", "mlf.compare.string", "mlf.integer.10", "mlf.eq.string", "mlf_apply2"] $ \sym -> do
      checkCond ("mlf.apply.2 SysV64 tail-jumps to " ++ sym) (sym `elem` xTailSyms)
      checkCond ("mlf.apply.2 Arm64 tail-jumps to " ++ sym) (sym `elem` aTailSyms)
    -- Unique-caller proof across ALL production helpers: only mlf.apply.2 LTail references .multi/.closure
    forM_ ["mlf.apply.2.multi", "mlf.apply.2.closure"] $ \priv -> do
      let valRefs v = case v of LSymbol s | HBase.unpack s == priv -> [True]; _ -> []
          instRefs op = case op of
            LCopy _ _ v -> valRefs v
            LBin _ _ _ a b -> valRefs a ++ valRefs b
            LCmp _ _ _ a b -> valRefs a ++ valRefs b
            LSelect _ _ c a b -> valRefs c ++ valRefs a ++ valRefs b
            LUnary _ _ _ a -> valRefs a
            LOverflow _ _ _ a b -> valRefs a ++ valRefs b
            LLoad _ _ a _ -> valRefs a
            LStore _ a b _ -> valRefs a ++ valRefs b
            LAlloca {} -> []
            LCall _ t args -> valRefs t ++ concatMap (valRefs . snd) args
          nonTailTermRefs t = case t of
            LTail (LSymbol s) args -> concatMap (valRefs . snd) args ++ if HBase.unpack s == priv then [] else []
            LTail v args -> valRefs v ++ concatMap (valRefs . snd) args
            LRet vs -> concatMap valRefs vs
            LJump (LowEdge _ vs) -> concatMap valRefs vs
            LBranch c (LowEdge _ a) (LowEdge _ b) -> valRefs c ++ concatMap valRefs a ++ concatMap valRefs b
            LSwitch _ v arms (LowEdge _ d) -> valRefs v ++ concatMap (concatMap valRefs . (\(_, LowEdge _ vs) -> vs)) arms ++ concatMap valRefs d
            _ -> []
          tailTargetsIn fn = [HBase.unpack s | LTail (LSymbol s) _ <- allTerms fn, HBase.unpack s == priv]
          callers =
            [ (HBase.unpack n, length (tailTargetsIn fn), length (concatMap instRefs (allInsts fn)) + length (concatMap nonTailTermRefs (allTerms fn)))
            | fn@(LowFunction n _ _ _ _) <- H.helperDefinitions,
              not (null (tailTargetsIn fn)) || not (null (concatMap instRefs (allInsts fn))) || not (null (concatMap nonTailTermRefs (allTerms fn)))
            ]
      checkCond (priv ++ " unique incoming edge is single LTail from mlf.apply.2") (callers == [("mlf.apply.2", 1, 0)])

  -- 3. Specialize.hs knownSmall positive, negative, dominance/PHI, fuel, cursor & 41k-stack proofs:
  do
    -- 3a. Positive: compare.string + lt 0 branch fusion -> 0 mlf_lt_int, 1 block total
    let cmpLtFn =
          Spec.specialize
            ( LowFunction
                "small_cmp_lt"
                False
                [(0, LGc), (1, LGc)]
                [LGc]
                [ LowBlock
                    0
                    []
                    [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                      prim2Call 3 T.PLtInt (LReg 2) (LImm 1),
                      LCmp 4 LGc LEq (LReg 3) (LImm 6)
                    ]
                    (H.branch 4 1 2),
                  LowBlock 1 [] [] (LRet [LImm 3]),
                  LowBlock 2 [] [] (LRet [LImm 1])
                ]
            )
    verifyAndLowerAll4 "small_cmp_lt" cmpLtFn
    checkCond "small_cmp_lt elides mlf_lt_int" (not (hasCallSym "mlf_lt_int" cmpLtFn))
    checkCond "small_cmp_lt keeps exact 3 blocks (no slow/boxed blocks)" (blockCount cmpLtFn == 3)

    -- 3b. Positive: stringCodeAt + AND/OR/XOR/ASR/LSR(2)/REM(7) + clz straight-line
    let chainFn =
          Spec.specialize
            ( LowFunction
                "small_chain"
                False
                [(0, LGc), (1, LGc)]
                [LGc]
                [ LowBlock
                    0
                    []
                    [ H.helperCall 2 "mlf.code.string" [LReg 0, LReg 1],
                      prim2Call 3 T.PAndInt (LReg 2) (LImm 255),
                      prim2Call 4 T.POrInt (LReg 3) (LImm 513),
                      prim2Call 5 T.PXorInt (LReg 4) (LImm 171),
                      prim2Call 6 T.PShiftRInt (LReg 5) (LImm 3),
                      prim2Call 7 T.PUnsignedShiftRInt (LReg 6) (LImm 5),
                      prim2Call 8 T.PRemInt (LReg 7) (LImm 15),
                      prim1Call 9 113 (LReg 8)
                    ]
                    (LRet [LReg 9])
                ]
            )
    verifyAndLowerAll4 "small_chain" chainFn
    checkCond "small_chain 0 mlf_prim2" (not (hasCallSym "mlf_prim2" chainFn))
    checkCond "small_chain 0 mlf_prim1" (not (hasCallSym "mlf_prim1" chainFn))
    checkCond "small_chain 0 mlf.integer.*" (not (any (\op -> case op of LCall _ (LSymbol s) _ -> take 12 (HBase.unpack s) == "mlf.integer."; _ -> False) (allInsts chainFn)))
    checkCond "small_chain 8 blocks (only stringCodeAt split + join, 0 extra blocks for 7 SmallInt ops)" (blockCount chainFn == 8)

    -- A bounded result permits wrapping multiplication only while both
    -- intermediates stay private to the adjacent primitive calls.
    let maskedOps x w factor mask =
          [ prim2Call 4 T.PMulInt x factor,
            prim2Call 5 T.PXorInt (LReg 4) w,
            prim2Call 6 T.PAndInt (LReg 5) mask
          ]
        maskedFn ops = LowFunction "masked_int" False [(0, LGc), (1, LGc)] [LGc] [LowBlock 0 [] ops (LRet [LReg 6])]
        factor = LImm 2199023256423
        mask = LImm 9223372036854775807
        ordinary = maskedOps (LReg 0) (LReg 1) factor mask
        guarded = Spec.specializeWith 3 (maskedFn ordinary)
        known =
          Spec.specialize
            ( maskedFn
                ( [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                    H.helperCall 3 "mlf.compare.string" [LReg 1, LReg 0]
                  ]
                    ++ maskedOps (LReg 2) (LReg 3) factor mask
                )
            )
        wraps fn = not (null [() | LBin _ LI64 LMul _ _ <- allInsts fn])
        slowCodes fn = [code | LCall _ (LSymbol name) ((LI64, LImm code) : _) <- allInsts fn, HBase.unpack name == "mlf_prim2"]
        liveOnEdge reg =
          LowFunction
            "masked_live"
            False
            [(0, LGc), (1, LGc)]
            [LGc]
            [ LowBlock 0 [] ordinary (LJump (LowEdge 1 [LReg reg])),
              LowBlock 1 [(7, LGc)] [prim2Call 8 T.POrInt (LReg 7) (LReg 6)] (LRet [LReg 8])
            ]
    verifyAndLowerAll4 "masked_guarded" guarded
    checkCond "masked product has one guard and ordered slow calls" (blockCount guarded == 4 && wraps guarded && not (hasOverflow guarded) && slowCodes guarded == [14, 109, 45])
    verifyAndLowerAll4 "masked_known" known
    checkCond "known tagged operands need no guards or runtime arithmetic" (blockCount known == 1 && wraps known && not (hasOverflow known) && null (slowCodes known))
    let firstSmall = H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 0] : maskedOps (LReg 2) (LReg 1) factor mask
        secondSmall = maskedOps (LReg 0) (LImm 3) factor mask
        -- Subtracting the tag bit produces INT64_MIN for this factor.
        zeroMask = maskedOps (LReg 0) (LReg 1) (LImm (-9223372036854775807)) (LImm 1)
    forM_ [("first known", firstSmall), ("second known", secondSmall), ("minimum factor", zeroMask)] $ \(label, ops) -> do
      let fn = Spec.specialize (maskedFn ops)
      verifyAndLowerAll4 label fn
      checkCond ("guarded masked fusion for " ++ label) (blockCount fn == 4 && wraps fn && not (hasOverflow fn) && slowCodes fn == [14, 109, 45])
    forM_
      [ ("product on edge", Spec.specialize (liveOnEdge 4)),
        ("xor on edge", Spec.specialize (liveOnEdge 5)),
        ("fuel exhausted", Spec.specializeWith 2 (maskedFn ordinary)),
        ("negative mask", Spec.specialize (maskedFn (maskedOps (LReg 0) (LReg 1) factor (LImm (-1))))),
        ("boolean mask", Spec.specialize (maskedFn (maskedOps (LReg 0) (LReg 1) factor (LImm 2)))),
        ("boolean multiplier", Spec.specialize (maskedFn (maskedOps (LReg 0) (LReg 1) (LImm 6) mask))),
        ("dynamic mask", Spec.specialize (maskedFn (maskedOps (LReg 0) (LReg 1) factor (LReg 1)))),
        ("intervening call", Spec.specialize (maskedFn (take 1 ordinary ++ [H.helperCall 7 "mlf.force" [LReg 1]] ++ drop 1 ordinary)))
      ]
      $ \(label, fn) -> do
        verifyAndLowerAll4 label fn
        checkCond ("masked fusion rejects " ++ label) (not (wraps fn))

    -- 3c. Positive: knownSmall index into stringCodeAt skips chkIdx (6 blocks instead of 7) & preserves bitcast+bounds
    let knownIdxStr =
          Spec.specialize
            ( LowFunction
                "small_str_idx"
                False
                [(0, LGc), (1, LGc), (2, LGc)]
                [LGc]
                [ LowBlock
                    0
                    []
                    [ H.helperCall 3 "mlf.compare.string" [LReg 1, LReg 2],
                      H.helperCall 4 "mlf.code.string" [LReg 0, LReg 3]
                    ]
                    (LRet [LReg 4])
                ]
            )
    verifyAndLowerAll4 "small_str_idx" knownIdxStr
    checkCond "small_str_idx skips chkIdx (7 blocks instead of 8)" (blockCount knownIdxStr == 7)

    -- 3d. Positive: UnaryCharCode on knownSmall skips low-bit LAnd 1 while retaining < charCodeLimit
    let knownCharFn =
          Spec.specialize
            ( LowFunction
                "small_char"
                False
                [(0, LGc), (1, LGc)]
                [LGc]
                [ LowBlock
                    0
                    []
                    [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                      prim1Call 3 98 (LReg 2)
                    ]
                    (LRet [LReg 3])
                ]
            )
    verifyAndLowerAll4 "small_char" knownCharFn
    checkCond "small_char retains mlf_prim1 slow fallback for range check" (hasCallSym "mlf_prim1" knownCharFn)
    checkCond "small_char skips LAnd 1 low-bit check" (not (any (\op -> case op of LBin _ LI64 LAnd _ (LImm 1) -> True; _ -> False) (allInsts knownCharFn)))

    -- 3e. Negative: LSR k=1 (LImm 3) MUST NOT skip overflow even on knownSmall!
    let lsr1Fn =
          Spec.specialize
            ( LowFunction
                "small_lsr1_neg"
                False
                [(0, LGc), (1, LGc)]
                [LGc]
                [ LowBlock
                    0
                    []
                    [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                      prim2Call 3 T.PUnsignedShiftRInt (LReg 2) (LImm 3)
                    ]
                    (LRet [LReg 3])
                ]
            )
    verifyAndLowerAll4 "small_lsr1_neg" lsr1Fn
    checkCond "small_lsr1_neg keeps LOverflow check" (hasOverflow lsr1Fn)
    checkCond "small_lsr1_neg keeps mlf_prim2 fallback" (hasCallSym "mlf_prim2" lsr1Fn)

    -- 3f. Negative: Ready != Small (mlf.force(r) creates known[r]=d, neither r nor d nor copy(r) is Small!)
    let readyNotSmallFn =
          Spec.specialize
            ( LowFunction
                "ready_not_small"
                False
                [(0, LGc)]
                [LGc]
                [ LowBlock
                    0
                    []
                    [ H.helperCall 1 "mlf.force" [LReg 0],
                      LCopy 2 LGc (LReg 0),
                      prim2Call 3 T.PLtInt (LReg 0) (LImm 1),
                      prim2Call 4 T.PLtInt (LReg 1) (LImm 1),
                      prim2Call 5 T.PLtInt (LReg 2) (LImm 1)
                    ]
                    (LRet [LReg 5])
                ]
            )
    verifyAndLowerAll4 "ready_not_small" readyNotSmallFn
    checkCond "ready_not_small keeps 3 mlf_lt_int fallbacks" (length [() | LCall _ (LSymbol s) _ <- allInsts readyNotSmallFn, HBase.unpack s == "mlf_lt_int"] == 3)

    -- 3g. Negative: non-Small Ready helpers (length.string, length.utf8, eq.string, apply.2, apply.2.multi, apply.2.closure)
    forM_
      [ ("mlf.length.string", [LReg 0]),
        ("mlf.length.utf8", [LReg 0]),
        ("mlf.eq.string", [LReg 0, LReg 1]),
        ("mlf.apply.2", [LReg 0, LReg 1, LReg 2]),
        ("mlf.apply.2.multi", [LReg 0, LReg 1, LReg 2]),
        ("mlf.apply.2.closure", [LReg 0, LReg 1, LReg 2])
      ]
      $ \(hname, args) -> do
        let hstr = HBase.unpack hname
            fn =
              Spec.specialize
                ( LowFunction
                    "not_small_check"
                    False
                    [(0, LGc), (1, LGc), (2, LGc)]
                    [LGc]
                    [ LowBlock
                        0
                        []
                        [ H.helperCall 3 hname args,
                          prim2Call 4 T.PLtInt (LReg 3) (LImm 1)
                        ]
                        (LRet [LReg 4])
                    ]
                )
        verifyAndLowerAll4 ("not_small_" ++ hstr) fn
        checkCond (hstr ++ " does NOT mark Small") (hasCallSym "mlf_lt_int" fn)

    -- 3h. Negative: diamond PHI (one arm Small, one arm unknown) + sibling isolation + loop backedge PHI
    let diamondPhiFn =
          Spec.specialize
            ( LowFunction
                "diamond_phi_neg"
                False
                [(0, LGc), (1, LGc), (2, LI1)]
                [LGc]
                [ LowBlock 0 [] [] (H.branch 2 1 2),
                  LowBlock 1 [] [H.helperCall 3 "mlf.compare.string" [LReg 0, LReg 1]] (LJump (LowEdge 3 [LReg 3])),
                  LowBlock 2 [] [] (LJump (LowEdge 3 [LReg 0])),
                  LowBlock 3 [(4, LGc)] [prim2Call 5 T.PLtInt (LReg 4) (LImm 1)] (LRet [LReg 5])
                ]
            )
    verifyAndLowerAll4 "diamond_phi_neg" diamondPhiFn
    checkCond "diamond_phi_neg keeps mlf_lt_int on mixed PHI" (hasCallSym "mlf_lt_int" diamondPhiFn)

    let loopPhiFn =
          Spec.specialize
            ( LowFunction
                "loop_phi_neg"
                False
                [(0, LGc), (1, LI1)]
                [LGc]
                [ LowBlock 0 [] [] (LJump (LowEdge 1 [LImm 3])),
                  LowBlock
                    1
                    [(2, LGc)]
                    [prim2Call 3 T.PLtInt (LReg 2) (LImm 1)]
                    (LBranch (LReg 1) (LowEdge 2 []) (LowEdge 1 [LReg 0])),
                  LowBlock 2 [] [] (LRet [LReg 3])
                ]
            )
    verifyAndLowerAll4 "loop_phi_neg" loopPhiFn
    checkCond "loop_phi_neg keeps mlf_lt_int on loop PHI with non-Small backedge" (hasCallSym "mlf_lt_int" loopPhiFn)

    -- 3h2. NC-4 (#106 scalar unboxing): mlf.unbox.int64 & mlf.box.int64 4-ABI verify + SmallInt fast-path + INT64_MIN no-fold
    forM_ ["mlf.unbox.int64", "mlf.box.int64"] $ \hname -> do
      checkInput4 lookupSig (hname ++ "[raw]") (NCG.helperInput (findHelper hname))
      verifyAndLowerAll4 (hname ++ "[spec]") (Spec.specialize (findHelper hname))
    let smallRoundTripFn =
          Spec.specialize
            ( LowFunction
                "unbox_box_small"
                False
                [(0, LGc), (1, LGc)]
                [LGc]
                [ LowBlock
                    0
                    []
                    [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                      LCall [(3, LI64)] (LSymbol "mlf.unbox.int64") [(LGc, LReg 2)],
                      LCall [(4, LGc)] (LSymbol "mlf.box.int64") [(LI64, LReg 3)]
                    ]
                    (LRet [LReg 4])
                ]
            )
    verifyAndLowerAll4 "unbox_box_small" smallRoundTripFn
    checkCond "unbox_box_small elides mlf.unbox.int64" (not (hasCallSym "mlf.unbox.int64" smallRoundTripFn))
    checkCond "unbox_box_small elides mlf_box_int64" (not (hasCallSym "mlf_box_int64" smallRoundTripFn))
    checkCond "unbox_box_small elides LOverflow" (not (hasOverflow smallRoundTripFn))
    let minInt64BoxFn =
          Spec.specialize
            ( LowFunction
                "box_int64_min"
                False
                []
                [LGc]
                [ LowBlock
                    0
                    []
                    [LCall [(0, LGc)] (LSymbol "mlf.box.int64") [(LI64, LImm (-9223372036854775808))]]
                    (LRet [LReg 0])
                ]
            )
    verifyAndLowerAll4 "box_int64_min" minInt64BoxFn
    checkCond "box_int64_min keeps mlf.box.int64 for -2^63" (hasCallSym "mlf.box.int64" minInt64BoxFn)
    forM_
      [ ("false_imm2", "unbox_int64_false_imm2", 2),
        ("true_imm6", "unbox_int64_true_imm6", 6),
        ("null_imm0", "unbox_int64_null_imm0", 0)
      ]
      $ \(lbl, fnName, bits) -> do
        let badImmUnboxFn =
              Spec.specialize
                ( LowFunction
                    fnName
                    False
                    []
                    [LI64]
                    [ LowBlock
                        0
                        []
                        [LCall [(0, LI64)] (LSymbol "mlf.unbox.int64") [(LGc, LImm bits)]]
                        (LRet [LReg 0])
                    ]
                )
        verifyAndLowerAll4 ("unbox_int64_" ++ lbl) badImmUnboxFn
        checkCond ("unbox_int64_" ++ lbl ++ " keeps mlf.unbox.int64 error call") (hasCallSym "mlf.unbox.int64" badImmUnboxFn)

    -- 3i. Fuel accounting (fuel = 0, 1, 2, 3) & sparse high register IDs & 41,000 SmallInt chain under 2 MiB stack
    let fourSmallChain =
          LowFunction
            "fuel_small_4"
            False
            [(0, LGc), (1, LGc)]
            [LGc]
            [ LowBlock
                0
                []
                [ H.helperCall 1000000 "mlf.compare.string" [LReg 0, LReg 1],
                  prim2Call 1000001 T.POrInt (LReg 1000000) (LImm 5),
                  prim2Call 1000002 T.PAndInt (LReg 1000001) (LImm 7),
                  prim2Call 1000003 T.PXorInt (LReg 1000002) (LImm 3),
                  prim1Call 1000004 113 (LReg 1000003)
                ]
                (LRet [LReg 1000004])
            ]
        countSharedCalls fn =
          length
            [ ()
            | LCall _ (LSymbol s) _ <- allInsts fn,
              take 12 (HBase.unpack s) == "mlf.integer." || take 10 (HBase.unpack s) == "mlf.unary."
            ]
    forM_ [(0, 4), (1, 3), (2, 2), (3, 1), (4, 0)] $ \(fuel, expShared) -> do
      let out = Spec.specializeWithBudget (Spec.Budget 0 fuel 0) fourSmallChain
      verifyAndLowerAll4 ("fuel_" ++ show fuel) out
      checkCond ("fuel=" ++ show fuel ++ " leaves " ++ show expShared ++ " shared calls") (countSharedCalls out == expShared)

    -- 3j. Alternating straight-line inline ops & CFG splits, sibling isolation, and malformed CFG bypass to Verify
    let altSplitFn =
          Spec.specialize
            ( LowFunction
                "small_alt_splits"
                False
                [(0, LGc), (1, LGc), (2, LGc)]
                [LGc]
                [ LowBlock
                    0
                    []
                    [ H.helperCall 3 "mlf.compare.string" [LReg 0, LReg 1],
                      prim2Call 4 T.POrInt (LReg 3) (LImm 5),
                      H.helperCall 5 "mlf.force" [LReg 2],
                      prim2Call 6 T.PAndInt (LReg 4) (LImm 7),
                      H.helperCall 7 "mlf.code.string" [LReg 5, LReg 6],
                      prim2Call 8 T.PXorInt (LReg 7) (LImm 3),
                      H.helperCall 9 "mlf.construct.1" [LImm 11, LReg 8],
                      prim1Call 10 113 (LReg 8)
                    ]
                    (LRet [LReg 10])
                ]
            )
    verifyAndLowerAll4 "small_alt_splits" altSplitFn
    checkCond "small_alt_splits elides mlf_prim2 and mlf_prim1" (not (hasCallSym "mlf_prim2" altSplitFn) && not (hasCallSym "mlf_prim1" altSplitFn))

    -- Sibling arm B must NOT inherit Ready facts from sibling arm A
    let siblingFn =
          Spec.specialize
            ( LowFunction
                "sibling_isolation"
                False
                [(0, LGc), (1, LI1)]
                [LGc]
                [ LowBlock 0 [] [] (H.branch 1 1 2),
                  LowBlock 1 [] [H.helperCall 2 "mlf.force" [LReg 0]] (LRet [LReg 2]),
                  LowBlock 2 [] [H.helperCall 3 "mlf.force" [LReg 0]] (LRet [LReg 3])
                ]
            )
    verifyAndLowerAll4 "sibling_isolation" siblingFn
    checkCond "sibling_isolation keeps 2 mlf.force.deferred calls" (length [() | LCall _ (LSymbol s) _ <- allInsts siblingFn, HBase.unpack s == "mlf.force.deferred"] == 2)

    -- Malformed CFGs (negative block id, duplicate block id, unreachable block) bypass RPO intact to Verify
    let badNegBlk = LowFunction "bad_neg_blk" False [] [] [LowBlock (-1) [] [] (LRet [])]
        badDupBlk = LowFunction "bad_dup_blk" False [] [] [LowBlock 0 [] [] (LRet []), LowBlock 0 [] [] (LRet [])]
        badUnreach = LowFunction "bad_unreach" False [] [] [LowBlock 0 [] [] (LRet []), LowBlock 1 [] [] (LRet [])]
    forM_ [badNegBlk, badDupBlk, badUnreach] $ \bad ->
      case V.verifyLow lookupSig (Spec.specialize bad) of
        T.Left _ -> pure ()
        T.Right () -> fail "PR-B3e-1 specialize hid malformed CFG from Verify"

    -- 41,000 consecutive knownSmall inline+fallback ops (O(1) stack + strict cursor)
    let mkSmall41k =
          let go i acc =
                seq i
                  $ seq acc
                  $ if i < 0
                    then acc
                    else
                      let inst = prim2Call (i + 3) T.POrInt (LReg (i + 2)) (LImm 5)
                          acc' = inst : acc
                       in seq inst (seq acc' (go (i - 1) acc'))
           in H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1] : go (41000 - 1) []
        small41kFn =
          Spec.specialize
            ( LowFunction
                "small_chain_41k"
                False
                [(0, LGc), (1, LGc)]
                [LGc]
                [LowBlock 0 [] mkSmall41k (LRet [LReg 41002])]
            )
    _ <- expectRight "small_chain_41k verifyLow" (V.verifyLow lookupSig small41kFn)
    checkCond "small_chain_41k stays single block" (blockCount small41kFn == 1)
    checkCond "small_chain_41k caps inline at scalarFuel=256 (leaves 40744 shared calls)" (countSharedCalls small41kFn == 40744)
    pure ()

prB3e2DirectExportChecks :: IO ()
prB3e2DirectExportChecks = do
  let checkCond label ok = unless ok (fail ("PR-B3e-2 check failed: " ++ label))
      expectRight label res = case res of
        T.Right v -> pure v
        T.Left err -> fail ("PR-B3e-2 " ++ label ++ ": " ++ HBase.unpack err)
      nm i s = T.XName i s
      app1 f a = IR.CApp f a
      app2 f a b = IR.CApp (IR.CApp f a) b
      app3 f a b c = IR.CApp (IR.CApp (IR.CApp f a) b) c
      prim2 p a b = app2 (IR.CPrim p) a b
      prim3 p a b c = app3 (IR.CPrim p) a b c
      stdTags = BM.fromList HBase.v_compareString [("Unit", (0, 0)), ("Pair", (1, 2))]
      stdGroups = [["Unit"], ["Pair"]]
      stdFacts = WW.emptyCodegenFacts
      fnName (LowFunction n _ _ _ _) = HBase.unpack n
      fnPublic (LowFunction _ pub _ _ _) = pub
      allInsts (LowFunction _ _ _ _ blks) = [op | LowBlock _ _ ops _ <- blks, op <- ops]
      allTerms (LowFunction _ _ _ _ blks) = [t | LowBlock _ _ _ t <- blks]
      valSyms v = case v of LSymbol s -> [HBase.unpack s]; _ -> []
      instSyms op = case op of
        LCopy _ _ a -> valSyms a
        LBin _ _ _ a b -> valSyms a ++ valSyms b
        LCmp _ _ _ a b -> valSyms a ++ valSyms b
        LSelect _ _ c a b -> valSyms c ++ valSyms a ++ valSyms b
        LUnary _ _ _ a -> valSyms a
        LOverflow _ _ _ a b -> valSyms a ++ valSyms b
        LLoad _ _ a _ -> valSyms a
        LStore _ a b _ -> valSyms a ++ valSyms b
        LAlloca {} -> []
        LCall _ t args -> valSyms t ++ concatMap (valSyms . snd) args
      termSyms t = case t of
        LRet vs -> concatMap valSyms vs
        LJump (LowEdge _ vs) -> concatMap valSyms vs
        LBranch c (LowEdge _ a) (LowEdge _ b) -> valSyms c ++ concatMap valSyms a ++ concatMap valSyms b
        LSwitch _ v arms (LowEdge _ d) -> valSyms v ++ concatMap (\(_, LowEdge _ vs) -> concatMap valSyms vs) arms ++ concatMap valSyms d
        LTail target args -> valSyms target ++ concatMap (valSyms . snd) args
        _ -> []
      fnRefSyms fn = concatMap instSyms (allInsts fn) ++ concatMap termSyms (allTerms fn)
      staticRefSyms (Obj.Static _ _ _ _ ds) = [HBase.unpack s | Obj.Pointer s _ <- ds]
      verifyAll4Formats label unit = do
        _ <- NCG.emitNormal unit >>= expectRight (label ++ " DarwinArm64 Mach-O")
        _ <- NCG.emitElfNormal unit >>= expectRight (label ++ " LinuxArm64 ELF64")
        _ <- NCG.emitX86ElfNormal unit >>= expectRight (label ++ " LinuxX86_64 ELF64")
        _ <- NCG.emitX86CoffNormal unit >>= expectRight (label ++ " Win64X86_64 COFF")
        pure ()

  -- 1 & 2. Direct promotion (plain boxed worker, remaining == []) + alias slot trampoline +
  --        internal call & closure/static rewrite + renamed NativeStream signatures + 4 formats.
  do
    let addW = nm 300 "addW"
        x = nm 301 "x"
        y = nm 302 "y"
        useW = nm 303 "useW"
        z = nm 304 "z"
        -- Export addW at BOTH slot 0 (promoted) and slot 1 (alias 0-force trampoline),
        -- while also calling addW directly and escaping addW as a closure in the unit body.
        libExpr =
          IR.CLetRec
            [ ( addW,
                IR.RepPtr,
                IR.CLam x IR.RepInt $ IR.CLam y IR.RepInt $ prim2 T.PAddInt (IR.CVar x) (IR.CVar y)
              ),
              ( useW,
                IR.RepPtr,
                IR.CLam z IR.RepInt $ app2 (IR.CVar addW) (IR.CVar z) (IR.CInt 7)
              )
            ]
            (app2 (IR.CCon "Pair") (IR.CVar addW) (IR.CVar useW))
        body = Prep.prepareBody libExpr stdTags stdGroups stdFacts Prep.emptyBindings
        libEntry = Prep.LibraryEntry "test_b3e2" 0 2 [] [(0, []), (1, [])] [(0, addW), (1, addW)]
        unit = Prep.PreparedNativeUnit body libEntry
        oldPrivSym = HBase.unpack (W.symbol addW)
    Lower.Lowered revPairs statics exports _ <-
      expectRight
        "foldNative direct+alias"
        (Lower.foldNative (\sigs acc fn -> T.Right ((sigs, fn) : acc)) [] unit)
    let pairs = reverse revPairs
        fns = map snd pairs
    sigs <- case pairs of
      (s, _) : _ -> pure s
      [] -> fail "PR-B3e-2 empty direct+alias stream"
    -- Every emitted function must verify against the renamed NativeStream signatures!
    forM_ fns $ \fn ->
      expectRight ("verifyLow " ++ fnName fn) (NCG.validate sigs fn)
    -- DirectWorkerExport metadata intact for both slots (arity 2, strict [0, 1])
    checkCond "2 DirectWorkerExport entries emitted" (length exports == 2)
    -- Old private worker name must NOT exist as any emitted function, signature, call, or static pointer
    checkCond "old private mlf.worker symbol dropped from functions" (not (any ((== oldPrivSym) . fnName) fns))
    checkCond "old private mlf.worker symbol dropped from signatures" (case BM.lookup HBase.v_compareString (W.symbol addW) sigs of T.Nothing -> True; _ -> False)
    checkCond "zero stale references to old private symbol in functions" (not (any (elem oldPrivSym . fnRefSyms) fns))
    checkCond "zero stale references to old private symbol in statics" (not (any (elem oldPrivSym . staticRefSyms) statics))
    -- Slot 0 promoted directly: public=True, non-trampoline body, zero mlf_force
    case filter ((== "test_b3e2_w_0") . fnName) fns of
      [fn0] -> do
        checkCond "slot 0 promoted public=True" (fnPublic fn0)
        checkCond "slot 0 has zero mlf_force calls" (not (elem "mlf_force" (fnRefSyms fn0)))
        checkCond "slot 0 has body instructions (not a trampoline)" (not (null (allInsts fn0)))
      other -> fail ("PR-B3e-2 expected 1 test_b3e2_w_0, got " ++ show (length other))
    -- Slot 1 alias trampoline: public=True, 0 ops, direct LTail to test_b3e2_w_0
    case filter ((== "test_b3e2_w_1") . fnName) fns of
      [LowFunction _ pub1 ps1 [LGc] [LowBlock _ [] [] (LTail (LSymbol tgt) args1)]] -> do
        checkCond "slot 1 alias public=True" pub1
        checkCond "slot 1 alias arity 2" (length ps1 == 2 && length args1 == 2)
        checkCond "slot 1 alias LTail targets promoted test_b3e2_w_0" (HBase.unpack tgt == "test_b3e2_w_0")
      other -> fail ("PR-B3e-2 unexpected alias slot 1 shape: " ++ show (length other))
    -- Internal caller / statics now reference test_b3e2_w_0
    checkCond
      "internal callers or statics reference promoted test_b3e2_w_0"
      (any (elem "test_b3e2_w_0" . fnRefSyms) fns || any (elem "test_b3e2_w_0" . staticRefSyms) statics)
    verifyAll4Formats "direct+alias" unit

  -- 3. Non-empty `remaining`: order f exceeds strict -> wrapper retained and forces ONLY
  --    `remaining = order f \ strict` in exact `order f` relative order.
  do
    let wRem = nm 310 "wRem"
        p0 = nm 311 "p0"
        p1 = nm 312 "p1"
        p2 = nm 313 "p2"
        remWorker =
          A.WorkerFunction
            [p0, p1, p2]
            (IR.CVar p0)
            []
            (BS.fromList IR.compareXName [p2, p1, p0])
            (A.EntryDemand [p2, p1, p0] True)
        wMap = BM.singleton wRem remWorker
    -- entryPrefix reports only [p1], so strict = [1], order = [2, 1, 0], remaining = [2, 0]
    (exps, wraps) <- expectRight "W.exports non-empty remaining" (W.exports "test_rem" [(3, wRem)] wMap (const [p1]))
    checkCond "remaining metadata strict == [1]" (case exps of [CG.DirectWorkerExport 3 3 [1]] -> True; _ -> False)
    case wraps of
      [wfn@(LowFunction n pub _ [LGc] [LowBlock _ [] ops (LTail (LSymbol tgt) tailArgs)])] -> do
        checkCond "remaining wrapper name & public" (HBase.unpack n == "test_rem_w_3" && pub)
        checkCond "remaining wrapper LTail targets mlf.worker" (HBase.unpack tgt == HBase.unpack (W.symbol wRem))
        let forcedArgRegs = [r | LCall _ (LSymbol s) [(LGc, LReg r)] <- ops, HBase.unpack s == "mlf_force"]
        checkCond "remaining wrapper forces ONLY [2, 0] in exact order f order (skips strict 1)" (forcedArgRegs == [2, 0])
        checkCond "remaining wrapper preserves orig arg 1 in LTail" (case tailArgs of [(_, LReg _), (_, LReg 1), (_, LReg _)] -> True; _ -> False)
        let (prom, kept) = Lower.extractPromotedWrappers [wfn]
        checkCond "extractPromotedWrappers keeps non-empty remaining wrapper unpromoted" (BM.null prom && length kept == 1)
      _ -> fail "PR-B3e-2 unexpected remaining wrapper shape"

  -- 4. WW/CPR worker (peNeedsAdapter == True) exported with remaining == []:
  --    peSymbol stays private (public=False), boxedAdapter stays live and is promoted to public=True!
  do
    let ww = nm 320 "ww"
        ki = nm 321 "ki"
        kd = nm 322 "kd"
        wwExpr =
          IR.CLetRec
            [ ( ww,
                IR.RepPtr,
                IR.CLam ki IR.RepInt
                  $ IR.CLam kd IR.RepDouble
                  $ prim3
                    T.PIfThenElse
                    (prim2 T.PLtInt (IR.CVar ki) (IR.CInt 1))
                    (IR.CVar kd)
                    (app2 (IR.CVar ww) (prim2 T.PSubInt (IR.CVar ki) (IR.CInt 1)) (prim2 T.PAddDouble (IR.CVar kd) (IR.CDouble 1.0)))
              )
            ]
            (app2 (IR.CVar ww) (IR.CInt 4) (IR.CDouble 0.0))
        body = Prep.prepareBody wwExpr stdTags stdGroups stdFacts Prep.emptyBindings
        libEntry = Prep.LibraryEntry "test_b3e2_ww" 0 1 [] [(0, [])] [(0, ww)]
        unit = Prep.PreparedNativeUnit body libEntry
        oldBoxed = HBase.unpack (W.symbol ww)
    -- Confirm WW private plan assigns peNeedsAdapter == True (unboxed Double)
    W.WorkerPlan ncCore ncLocals ncExcl ncStrings ncRoots _ _ <- expectRight "W.plan ww" (W.plan unit)
    let W.PrivatePlan entries _ =
          W.planPrivate libEntry stdTags stdTags M.empty stdFacts (M.keysSet ncStrings) ncExcl ncRoots M.empty ncLocals ncCore
    privSym <- case M.lookup (IR.xNameId ww) entries of
      T.Just priv -> do
        checkCond "WW worker requires boxed adapter" (W.peNeedsAdapter priv)
        pure (HBase.unpack (W.peSymbol priv))
      T.Nothing -> fail "PR-B3e-2 missing PrivateEntry for WW worker"
    Lower.Lowered revPairs statics _ _ <-
      expectRight
        "foldNative ww"
        (Lower.foldNative (\sigs acc fn -> T.Right ((sigs, fn) : acc)) [] unit)
    let pairs = reverse revPairs
        fns = map snd pairs
    sigs <- case pairs of
      (s, _) : _ -> pure s
      [] -> fail "PR-B3e-2 empty ww stream"
    forM_ fns $ \fn ->
      expectRight ("verifyLow ww " ++ fnName fn) (NCG.validate sigs fn)
    -- peSymbol MUST stay private (public == False)!
    case filter ((== privSym) . fnName) fns of
      [pfn] -> checkCond "WW peSymbol stays private (public=False)" (not (fnPublic pfn))
      other -> fail ("PR-B3e-2 expected 1 private WW peSymbol, got " ++ show (length other))
    -- boxedAdapter MUST stay live and be promoted directly to test_b3e2_ww_w_0 (public=True)!
    case filter ((== "test_b3e2_ww_w_0") . fnName) fns of
      [afn] -> do
        checkCond "promoted WW boxedAdapter is public=True" (fnPublic afn)
        checkCond "promoted WW boxedAdapter calls private peSymbol" (elem privSym (fnRefSyms afn))
      other -> fail ("PR-B3e-2 expected 1 promoted WW boxedAdapter test_b3e2_ww_w_0, got " ++ show (length other))
    checkCond "old boxed adapter symbol removed" (not (any ((== oldBoxed) . fnName) fns))
    checkCond "zero stale references to old boxed adapter in statics" (not (any (elem oldBoxed . staticRefSyms) statics))
    verifyAll4Formats "ww-promoted" unit

  -- 5. Emission-time promotion covers partialWorker (remaining == 1 & > 1),
  --    stateJob slow-path fallback, WW dead-vs-live adapter liveness, and
  --    O(1) stack retargeting under 2 MiB stack (no post-pass LowIR rewrite).
  do
    -- 5a. Partial applications (remaining == 1 -> .partial; remaining > 1 -> .layout)
    --     of a 3-arg promoted worker keep derived helper names on mlf.worker.<id>.*
    --     while targeting the promoted public symbol directly.
    let p3 = nm 330 "p3"
        a0 = nm 331 "a0"
        a1 = nm 332 "a1"
        a2 = nm 333 "a2"
        p3Expr =
          IR.CLetRec
            [ ( p3,
                IR.RepPtr,
                IR.CLam a0 IR.RepInt
                  $ IR.CLam a1 IR.RepInt
                  $ IR.CLam a2 IR.RepInt
                  $ prim2 T.PAddInt (prim2 T.PAddInt (IR.CVar a0) (IR.CVar a1)) (IR.CVar a2)
              )
            ]
            (app2 (IR.CCon "Pair") (app1 (IR.CVar p3) (IR.CInt 1)) (app2 (IR.CVar p3) (IR.CInt 2) (IR.CInt 3)))
        p3Body = Prep.prepareBody p3Expr stdTags stdGroups stdFacts Prep.emptyBindings
        p3Entry = Prep.LibraryEntry "test_b3e2_part" 0 1 [] [(0, [])] [(0, p3)]
        p3Unit = Prep.PreparedNativeUnit p3Body p3Entry
        p3OldSym = HBase.unpack (W.symbol p3)
    Lower.Lowered revP3Pairs p3Statics _ _ <-
      expectRight
        "foldNative partial-promoted"
        (Lower.foldNative (\sigs acc fn -> T.Right ((sigs, fn) : acc)) [] p3Unit)
    let p3Pairs = reverse revP3Pairs
        p3Fns = map snd p3Pairs
    p3Sigs <- case p3Pairs of
      (s, _) : _ -> pure s
      [] -> fail "PR-B3e-2 empty partial-promoted stream"
    forM_ p3Fns $ \fn ->
      expectRight ("verifyLow partial-promoted " ++ fnName fn) (NCG.validate p3Sigs fn)
    checkCond "partial-promoted drops old private symbol from functions" (not (any ((== p3OldSym) . fnName) p3Fns))
    checkCond "partial-promoted zero stale old worker refs in functions" (not (any (elem p3OldSym . fnRefSyms) p3Fns))
    checkCond "partial-promoted zero stale old worker refs in statics" (not (any (elem p3OldSym . staticRefSyms) p3Statics))
    checkCond
      "partial-promoted .partial terminal targets test_b3e2_part_w_0"
      (any (\fn -> fnName fn == p3OldSym ++ ".partial" && elem "test_b3e2_part_w_0" (fnRefSyms fn)) p3Fns)
    checkCond
      "partial-promoted .layout curry desc targets test_b3e2_part_w_0"
      (any (\st@(Obj.Static sn _ _ _ _) -> HBase.unpack sn == p3OldSym ++ ".layout" && elem "test_b3e2_part_w_0" (staticRefSyms st)) p3Statics)
    verifyAll4Formats "partial-promoted" p3Unit

    -- 5b. Promoted ST worker: stateJob slow-path calls promoted symbol directly.
    let stW = nm 340 "stW"
        sn0 = nm 341 "sn0"
        stExpr =
          IR.CLetRec
            [ ( stW,
                IR.RepPtr,
                IR.CLam sn0 IR.RepInt $
                  prim3
                    T.PIfThenElse
                    (prim2 T.PLtInt (IR.CVar sn0) (IR.CInt 1))
                    (app1 (IR.CPrim T.PSTReturn) (IR.CInt 0))
                    (app1 (IR.CVar stW) (prim2 T.PSubInt (IR.CVar sn0) (IR.CInt 1)))
              )
            ]
            (app1 (IR.CPrim T.PRunST) (app1 (IR.CVar stW) (IR.CInt 3)))
        stBody = Prep.prepareBody stExpr stdTags stdGroups stdFacts Prep.emptyBindings
        stEntry = Prep.LibraryEntry "test_b3e2_st" 0 1 [] [(0, [])] [(0, stW)]
        stUnit = Prep.PreparedNativeUnit stBody stEntry
        stOldSym = HBase.unpack (W.symbol stW)
    Lower.Lowered revStPairs stStatics _ _ <-
      expectRight
        "foldNative state-promoted"
        (Lower.foldNative (\sigs acc fn -> T.Right ((sigs, fn) : acc)) [] stUnit)
    let stPairs = reverse revStPairs
        stFns = map snd stPairs
    stSigs <- case stPairs of
      (s, _) : _ -> pure s
      [] -> fail "PR-B3e-2 empty state-promoted stream"
    forM_ stFns $ \fn ->
      expectRight ("verifyLow state-promoted " ++ fnName fn) (NCG.validate stSigs fn)
    checkCond "state-promoted drops old private symbol" (not (any ((== stOldSym) . fnName) stFns))
    checkCond "state-promoted zero stale old worker refs in functions" (not (any (elem stOldSym . fnRefSyms) stFns))
    checkCond "state-promoted zero stale old worker refs in statics" (not (any (elem stOldSym . staticRefSyms) stStatics))
    checkCond
      "stateJob slow path references promoted test_b3e2_st_w_0"
      (any (\fn -> fnName fn == "mlf.st.worker.340" && elem "test_b3e2_st_w_0" (fnRefSyms fn)) stFns)
    verifyAll4Formats "state-promoted" stUnit

    -- 5c. Unexported WW worker: dead boxedAdapter omitted when only directly called,
    --     kept live when referenced via escaping closure (EntryTable usedWorkers).
    let wwDead = nm 350 "wwDead"
        di = nm 351 "di"
        dd = nm 352 "dd"
        wwDeadRhs =
          IR.CLam di IR.RepInt
            $ IR.CLam dd IR.RepDouble
            $ prim3
              T.PIfThenElse
              (prim2 T.PLtInt (IR.CVar di) (IR.CInt 1))
              (IR.CVar dd)
              (app2 (IR.CVar wwDead) (prim2 T.PSubInt (IR.CVar di) (IR.CInt 1)) (prim2 T.PAddDouble (IR.CVar dd) (IR.CDouble 1.0)))
        wwDeadOnlyUnit =
          Prep.PreparedNativeUnit
            (Prep.prepareBody (IR.CLetRec [(wwDead, IR.RepPtr, wwDeadRhs)] (app2 (IR.CVar wwDead) (IR.CInt 4) (IR.CDouble 0.0))) stdTags stdGroups stdFacts Prep.emptyBindings)
            (Prep.FusedEntry False)
        wwEscUnit =
          Prep.PreparedNativeUnit
            (Prep.prepareBody (IR.CLetRec [(wwDead, IR.RepPtr, wwDeadRhs)] (app2 (IR.CCon "Pair") (IR.CVar wwDead) (app2 (IR.CVar wwDead) (IR.CInt 4) (IR.CDouble 0.0)))) stdTags stdGroups stdFacts Prep.emptyBindings)
            (Prep.FusedEntry False)
        wwDeadSym = HBase.unpack (W.symbol wwDead)
    Lower.Lowered deadPairs _ _ _ <-
      expectRight "foldNative ww-dead" (Lower.foldNative (\_ acc fn -> T.Right (fn : acc)) [] wwDeadOnlyUnit)
    checkCond "unreferenced WW boxedAdapter is omitted" (not (any ((== wwDeadSym) . fnName) deadPairs))
    Lower.Lowered escPairs _ _ _ <-
      expectRight "foldNative ww-escaped" (Lower.foldNative (\_ acc fn -> T.Right (fn : acc)) [] wwEscUnit)
    checkCond "escaped WW boxedAdapter stays live" (any ((== wwDeadSym) . fnName) escPairs)

    -- 5d. O(1) stack check on retargetWrapper + extractPromotedWrappers with 20,000 alias wrappers under 2 MiB stack.
    let nWraps = 20000 :: Int64
        mkWrap i =
          LowFunction
            (HBase.literal ("test_stress_w_" ++ show i))
            True
            [(0, LGc)]
            [LGc]
            [LowBlock 0 [] [] (LTail (LSymbol "mlf.worker.99") [(LGc, LReg 0)])]
        buildWraps i acc =
          seq i
            $ seq acc
            $ if i < 0
              then acc
              else
                let w = mkWrap i
                    acc' = w : acc
                 in seq w (seq acc' (buildWraps (i - 1) acc'))
        allWraps = buildWraps (nWraps - 1) []
        (prom, kept) = Lower.extractPromotedWrappers allWraps
        retargetedCount =
          length
            [ ()
            | fn <- kept,
              LowFunction _ _ _ _ [LowBlock _ [] [] (LTail (LSymbol tgt) _)] <- [Lower.retargetWrapper prom fn],
              HBase.unpack tgt == "test_stress_w_0"
            ]
    checkCond "extractPromotedWrappers 20k promotes slot 0" (BM.size prom == 1 && length kept == 19999)
    checkCond "retargetWrapper 20k retargets all 19,999 aliases" (retargetedCount == 19999)
    pure ()

prB3e3CaseAndHelperChecks :: IO ()
prB3e3CaseAndHelperChecks = do
  let checkCond label ok = unless ok (fail ("PR-B3e-3 check failed: " ++ label))
      expectRight label res = case res of
        T.Right v -> pure v
        T.Left err -> fail ("PR-B3e-3 " ++ label ++ ": " ++ HBase.unpack err)
      lookupSig name = case R.runtimeSignature name of
        T.Nothing -> H.helperSignature name
        known -> known
      allInsts (LowFunction _ _ _ _ blks) = [op | LowBlock _ _ ops _ <- blks, op <- ops]
      hasCallSym sym fn =
        any (\op -> case op of LCall _ (LSymbol s) _ -> HBase.unpack s == sym; _ -> False) (allInsts fn)
      hasLoad32 fn =
        any (\op -> case op of LLoad _ LI32 _ _ -> True; _ -> False) (allInsts fn)
      hasULt fn =
        any (\op -> case op of LCmp _ LI64 LULt _ _ -> True; _ -> False) (allInsts fn)
      hasHeapHdrLoad fn =
        any (\op -> case op of LLoad _ LI64 _ (-8) -> True; _ -> False) (allInsts fn)
      verifyAndLowerAll4 label fn = do
        _ <- expectRight (label ++ " verifyLow") (V.verifyLow lookupSig fn)
        _ <- expectRight (label ++ " DarwinArm64") (Arm64.lowerFunction fn)
        _ <- expectRight (label ++ " LinuxAAPCS64") (Arm64.lowerFunctionFor AFrame.LinuxAAPCS64 fn)
        _ <- expectRight (label ++ " SysV64") (X86.lowerPositioned X64.ABISysV64 (const T.Nothing) fn)
        _ <- expectRight (label ++ " Win64") (X86.lowerPositioned X64.ABIWin64 (const T.Nothing) fn)
        pure ()
      buildDispatchFn fnName plans hasDefault armTags =
        let build [scrut] = do
              defLbl <- Build.label
              armPairs <-
                mapM
                  ( \(idx, tag) -> do
                      l <- Build.label
                      Build.result (idx, tag, l)
                  )
                  (zip [1 :: Int64 ..] armTags)
              needDef <- Case.dispatchPlanned plans BM.empty scrut hasDefault defLbl [(t, l) | (_, t, l) <- armPairs]
              mapM_
                ( \(idx, _, l) -> do
                    Build.begin l []
                    Build.close (LRet [LImm (2 * idx + 1)])
                )
                armPairs
              if needDef
                then do
                  Build.begin defLbl []
                  Build.close (LRet [LImm 1])
                else Build.result ()
            build _ = Build.failure "expected 1 scrutinee"
         in case Build.function fnName False [LGc] [LGc] build () of
              T.Left err -> error ("buildDispatchFn " ++ HBase.unpack fnName ++ ": " ++ HBase.unpack err)
              T.Right (fn, ()) -> fn

  -- 1. P1 Win64 exact allocation floor & 4B LI32 tail presence on mlf.compare.string:
  do
    let findHelper name = case [fn | fn@(LowFunction n _ _ _ _) <- H.helperDefinitions, HBase.unpack n == name] of
          fn : _ -> fn
          [] -> error ("missing helper " ++ name)
        cmpFn = findHelper "mlf.compare.string"
        eqFn = findHelper "mlf.eq.string"
    checkCond "mlf.compare.string emits LI32 4B tail load" (hasLoad32 cmpFn)
    forM_ [("mlf.compare.string", cmpFn, 72 :: Int64, 24 :: Int64), ("mlf.eq.string", eqFn, 8, 8)] $ \(nm, fn, expSaved, expFrame) -> do
      xm <- expectRight (nm ++ " Win64 select") (XSelect.selectFunction fn)
      X86.Assigned _ (X86.Plan (XAlloc.Allocation _ wSlots wSaved _) wFrame _ wTrans) <-
        expectRight (nm ++ " Win64 assign") (X86.assignMachineWith X64.ABIWin64 (XVerify.StrictReturns (const T.Nothing)) xm)
      checkCond (nm ++ " Win64 0 spill slots") (wSlots == 0)
      checkCond (nm ++ " Win64 exact baseline savedMask") (wSaved == expSaved)
      checkCond (nm ++ " Win64 exact baseline frameSize") (XFrame.frameSize wFrame == expFrame)
      checkCond (nm ++ " Win64 no deferred frames") (M.null wTrans)

  -- 2. P2 Closed-family collision-free shift: [1, 4097, 8194] with omitted middle arm 4097!
  --    Shift s=0 collides (1 & 4095 == 4097 & 4095 == 1) and MUST be rejected in favor of s > 0.
  do
    let tags = BM.fromList HBase.v_compareString [("C0", (1, 1)), ("C1", (4097, 1)), ("C2", (8194, 1))]
        fams = BM.fromList HBase.v_compareString [("C0", (10, 3)), ("C1", (10, 3)), ("C2", (10, 3))]
        plans@(Case.CasePlans pm) = Case.buildCasePlans tags fams
    case M.lookup 1 pm of
      T.Just (Case.FamilyPlan 10 3 (Case.PlanHeap (Case.ShiftMask s))) ->
        checkCond "collision [1,4097,8194] rejects s=0 and picks s>0" (s > 0 && s <= 36)
      _ -> fail "PR-B3e-3 expected PlanHeap (ShiftMask s>0) for [1,4097,8194]"
    -- Omitted arm 4097 goes to default (hasDefault=True, arms=[1, 8194]): 0 mlf_tag, all 4 ABIs!
    let fn = buildDispatchFn "case_collide_shift" plans True [1, 8194]
    verifyAndLowerAll4 "case_collide_shift" fn
    checkCond "case_collide_shift elides mlf_tag" (not (hasCallSym "mlf_tag" fn))
    checkCond "case_collide_shift reads heap header [-8]" (hasHeapHdrLoad fn)

    -- Nullary collision shift: [1, 4097, 8194] with arity=0 MUST reject s=0 and pick s>0,
    -- eliding mlf_tag with wildcard default arm and zero heap header load.
    let nTags = BM.fromList HBase.v_compareString [("N0", (1, 0)), ("N1", (4097, 0)), ("N2", (8194, 0))]
        nFams = BM.fromList HBase.v_compareString [("N0", (18, 3)), ("N1", (18, 3)), ("N2", (18, 3))]
        nPlans@(Case.CasePlans npm) = Case.buildCasePlans nTags nFams
    case M.lookup 1 npm of
      T.Just (Case.FamilyPlan 18 3 (Case.PlanImmediate (Case.ShiftMask s))) ->
        checkCond "nullary collision [1,4097,8194] rejects s=0 and picks s>0" (s > 0 && s <= 36)
      _ -> fail "PR-B3e-3 expected PlanImmediate (ShiftMask s>0) for nullary [1,4097,8194]"
    let fnNullShift = buildDispatchFn "case_null_collide_shift" nPlans True [1, 8194]
    verifyAndLowerAll4 "case_null_collide_shift" fnNullShift
    checkCond "case_null_collide_shift elides mlf_tag" (not (hasCallSym "mlf_tag" fnNullShift))
    checkCond "case_null_collide_shift has no heap header load" (not (hasHeapHdrLoad fnNullShift))

    -- Unresolvable 12-bit collision across all shifts s in [0..36]: [0, 1, 4096]
    -- (0 vs 4096 collides at s=0; 0 vs 1 collides at every s in [1..36]) MUST fall back
    -- to ShiftFull while still eliding mlf_tag on wildcard default arm!
    let sfTags = BM.fromList HBase.v_compareString [("SF0", (0, 1)), ("SF1", (1, 1)), ("SF2", (4096, 1))]
        sfFams = BM.fromList HBase.v_compareString [("SF0", (19, 3)), ("SF1", (19, 3)), ("SF2", (19, 3))]
        sfPlans@(Case.CasePlans sfpm) = Case.buildCasePlans sfTags sfFams
    case M.lookup 0 sfpm of
      T.Just (Case.FamilyPlan 19 3 (Case.PlanHeap Case.ShiftFull)) -> pure ()
      _ -> fail "PR-B3e-3 expected PlanHeap ShiftFull for unresolvable [0,1,4096]"
    let fnShiftFull = buildDispatchFn "case_shift_full_fallback" sfPlans True [0, 4096]
    verifyAndLowerAll4 "case_shift_full_fallback" fnShiftFull
    checkCond "case_shift_full_fallback elides mlf_tag" (not (hasCallSym "mlf_tag" fnShiftFull))
    checkCond "case_shift_full_fallback reads heap header [-8]" (hasHeapHdrLoad fnShiftFull)

  -- 3. P2 Negative fallbacks: incomplete family, globally duplicate tag, unknown family,
  --    cross-family mixed arms, and complete == hasDefault MUST keep mlf_tag.
  do
    let incTags = BM.fromList HBase.v_compareString [("I0", (100, 1)), ("I1", (101, 1))]
        incFams = BM.fromList HBase.v_compareString [("I0", (11, 3)), ("I1", (11, 3))]
        incPlans@(Case.CasePlans incM) = Case.buildCasePlans incTags incFams
    checkCond "incomplete family (2 of 3) yields no plan" (M.null incM)
    let fnInc = buildDispatchFn "case_incomplete" incPlans True [100, 101]
    verifyAndLowerAll4 "case_incomplete" fnInc
    checkCond "incomplete family retains mlf_tag" (hasCallSym "mlf_tag" fnInc)

    let dupTags = BM.fromList HBase.v_compareString [("D0", (200, 1)), ("D1", (201, 1)), ("Other", (200, 0))]
        dupFams = BM.fromList HBase.v_compareString [("D0", (12, 2)), ("D1", (12, 2)), ("Other", (13, 1))]
        dupPlans@(Case.CasePlans dupM) = Case.buildCasePlans dupTags dupFams
    checkCond "globally ambiguous duplicate tag 200 rejected" (M.null dupM)
    let fnDup = buildDispatchFn "case_dup_tag" dupPlans False [200, 201]
    verifyAndLowerAll4 "case_dup_tag" fnDup
    checkCond "duplicate tag retains mlf_tag" (hasCallSym "mlf_tag" fnDup)

    let closedTags = BM.fromList HBase.v_compareString [("A", (300, 1)), ("B", (301, 1)), ("C", (302, 1)), ("D", (303, 1))]
        closedFams = BM.fromList HBase.v_compareString [("A", (14, 2)), ("B", (14, 2)), ("C", (15, 2)), ("D", (15, 2))]
        closedPlans = Case.buildCasePlans closedTags closedFams
        fnPartialNoDef = buildDispatchFn "case_partial_nodef" closedPlans False [300]
        fnCompleteWithDef = buildDispatchFn "case_complete_withdef" closedPlans True [300, 301]
        fnCrossFamily = buildDispatchFn "case_cross_family" closedPlans True [300, 302]
        fnUnknown = buildDispatchFn "case_unknown" Case.emptyPlans True [999]
    forM_
      [ ("partial_nodef", fnPartialNoDef),
        ("complete_withdef", fnCompleteWithDef),
        ("cross_family", fnCrossFamily),
        ("unknown", fnUnknown)
      ]
      $ \(lbl, fn) -> do
        verifyAndLowerAll4 lbl fn
        checkCond (lbl ++ " retains mlf_tag") (hasCallSym "mlf_tag" fn)

  -- 4. P2 All 6 FamilyKind shapes (including PACKED 255 / WIDE 256, non-exhaustive single arm,
  --    and PlanMixed bit-2 split BEFORE heap header load + empty side fallback):
  do
    let tags6 =
          BM.fromList
            HBase.v_compareString
            [ ("S0", (400, 1)),
              ("Imm0", (410, 0)),
              ("Imm1", (411, 0)),
              ("Imm2", (412, 0)),
              ("H255", (420, 255)),
              ("H256", (421, 256)),
              ("H2", (422, 2)),
              ("BinN", (430, 0)),
              ("BinH", (431, 1)),
              ("NH0", (440, 0)),
              ("NH1", (441, 1)),
              ("NH2", (442, 2)),
              ("MixN0", (450, 0)),
              ("MixN1", (451, 0)),
              ("MixH0", (452, 1)),
              ("MixH1", (453, 256))
            ]
        fams6 =
          BM.fromList
            HBase.v_compareString
            [ ("S0", (20, 1)),
              ("Imm0", (21, 3)),
              ("Imm1", (21, 3)),
              ("Imm2", (21, 3)),
              ("H255", (22, 3)),
              ("H256", (22, 3)),
              ("H2", (22, 3)),
              ("BinN", (23, 2)),
              ("BinH", (23, 2)),
              ("NH0", (24, 3)),
              ("NH1", (24, 3)),
              ("NH2", (24, 3)),
              ("MixN0", (25, 4)),
              ("MixN1", (25, 4)),
              ("MixH0", (25, 4)),
              ("MixH1", (25, 4))
            ]
        plans6 = Case.buildCasePlans tags6 fams6
        cases6 =
          [ ("plan_single", False, [400], False),
            ("plan_imm", False, [410, 411, 412], False),
            ("plan_heap_wide", False, [420, 421, 422], True),
            ("plan_binary", False, [430, 431], False),
            ("plan_nh", False, [440, 441, 442], True),
            ("plan_mixed_full", False, [450, 451, 452, 453], True),
            ("plan_mixed_null_only", True, [450, 451], False),
            ("plan_mixed_heap_only", True, [452, 453], True),
            ("plan_imm_single_with_def", True, [410], False)
          ]
    forM_ cases6 $ \(lbl, hd, arms, expHdr) -> do
      let fn = buildDispatchFn (HBase.literal lbl) plans6 hd arms
      verifyAndLowerAll4 lbl fn
      checkCond (lbl ++ " elides mlf_tag") (not (hasCallSym "mlf_tag" fn))
      checkCond (lbl ++ " heap header load matches expectation") (hasHeapHdrLoad fn == expHdr)
    -- PlanMixed entry block MUST check bit-2 (LAnd 4) before any heap load [-8]!
    let mixFn@(LowFunction _ _ _ _ mixBlks) = buildDispatchFn "plan_mixed_order" plans6 False [450, 451, 452, 453]
    case mixBlks of
      LowBlock _ _ entryOps _ : _ -> do
        checkCond "PlanMixed entry tests bit-2 (LAnd 4)" (any (\op -> case op of LBin _ LI64 LAnd _ (LImm 4) -> True; _ -> False) entryOps)
        checkCond "PlanMixed entry does NOT load heap header before bit-2 split" (not (any (\op -> case op of LLoad _ LI64 _ (-8) -> True; _ -> False) entryOps))
      [] -> fail "PlanMixed empty blocks"
    verifyAndLowerAll4 "plan_mixed_order" mixFn

  -- 5. P2 >= 6 arms O(log N) unsigned binary tree (complete + wildcard default arm
  --    closed heap & Mixed families) + 256-arm O(1) native stack stress test under 2 MiB stack.
  do
    let tags16 =
          BM.fromList
            HBase.v_compareString
            [(HBase.literal ("T16_" ++ show i), (50000 + i * 7, 1)) | i <- [0 .. 15 :: Int64]]
        fams16 =
          BM.fromList
            HBase.v_compareString
            [(HBase.literal ("T16_" ++ show i), (30, 16)) | i <- [0 .. 15 :: Int64]]
        plans16 = Case.buildCasePlans tags16 fams16
        unsorted16 = [50000 + ((i * 11 + 5) `mod` 16) * 7 | i <- [0 .. 15 :: Int64]]
        fn16 = buildDispatchFn "case_tree_16" plans16 False unsorted16
    verifyAndLowerAll4 "case_tree_16" fn16
    checkCond "case_tree_16 elides mlf_tag" (not (hasCallSym "mlf_tag" fn16))
    checkCond "case_tree_16 emits LULt binary decision tree" (hasULt fn16)

    -- Closed-family wildcard default arm (10 of 16 listed unsorted + _ -> default) with binary tree:
    let fn16Def = buildDispatchFn "case_tree_16_wildcard" plans16 True (take 10 unsorted16)
    verifyAndLowerAll4 "case_tree_16_wildcard" fn16Def
    checkCond "case_tree_16_wildcard elides mlf_tag" (not (hasCallSym "mlf_tag" fn16Def))
    checkCond "case_tree_16_wildcard emits LULt binary decision tree" (hasULt fn16Def)

    -- Mixed-family wildcard default arm with binary trees on BOTH nullary & heap sides
    -- (8 nullary + 8 heap total; 6 nullary + 6 heap listed unsorted + _ -> default):
    let mix16Tags =
          BM.fromList
            HBase.v_compareString
            ( [(HBase.literal ("MN_" ++ show i), (60000 + i * 5, 0)) | i <- [0 .. 7 :: Int64]]
                ++ [(HBase.literal ("MH_" ++ show i), (70000 + i * 9, 2)) | i <- [0 .. 7 :: Int64]]
            )
        mix16Fams =
          BM.fromList
            HBase.v_compareString
            ( [(HBase.literal ("MN_" ++ show i), (32, 16)) | i <- [0 .. 7 :: Int64]]
                ++ [(HBase.literal ("MH_" ++ show i), (32, 16)) | i <- [0 .. 7 :: Int64]]
            )
        mix16Plans = Case.buildCasePlans mix16Tags mix16Fams
        mix16Listed =
          [60000 + ((i * 3 + 1) `mod` 8) * 5 | i <- [0 .. 5 :: Int64]]
            ++ [70000 + ((i * 5 + 2) `mod` 8) * 9 | i <- [0 .. 5 :: Int64]]
        fnMix16@(LowFunction _ _ _ _ mix16Blks) = buildDispatchFn "case_mixed_tree_wildcard" mix16Plans True mix16Listed
    verifyAndLowerAll4 "case_mixed_tree_wildcard" fnMix16
    checkCond "case_mixed_tree_wildcard elides mlf_tag" (not (hasCallSym "mlf_tag" fnMix16))
    checkCond "case_mixed_tree_wildcard emits LULt binary tree" (hasULt fnMix16)
    case mix16Blks of
      LowBlock _ _ entryOps _ : _ -> do
        checkCond "case_mixed_tree_wildcard entry tests bit-2 (LAnd 4)" (any (\op -> case op of LBin _ LI64 LAnd _ (LImm 4) -> True; _ -> False) entryOps)
        checkCond "case_mixed_tree_wildcard entry avoids [-8] before bit-2 split" (not (any (\op -> case op of LLoad _ LI64 _ (-8) -> True; _ -> False) entryOps))
      [] -> fail "case_mixed_tree_wildcard empty blocks"

    let tags256 =
          BM.fromList
            HBase.v_compareString
            [(HBase.literal ("T256_" ++ show i), (80000 + i * 3, 1)) | i <- [0 .. 255 :: Int64]]
        fams256 =
          BM.fromList
            HBase.v_compareString
            [(HBase.literal ("T256_" ++ show i), (31, 256)) | i <- [0 .. 255 :: Int64]]
        plans256 = Case.buildCasePlans tags256 fams256
        unsorted256 = [80000 + ((i * 37 + 13) `mod` 256) * 3 | i <- [0 .. 255 :: Int64]]
        fn256 = buildDispatchFn "case_tree_256" plans256 False unsorted256
    _ <- expectRight "case_tree_256 verifyLow" (V.verifyLow lookupSig fn256)
    checkCond "case_tree_256 elides mlf_tag" (not (hasCallSym "mlf_tag" fn256))
    checkCond "case_tree_256 emits LULt binary tree" (hasULt fn256)
    pure ()

-- #702 Stage 3A-0: fail-closed static NOALLOC audit contract in Bootstrap.Native.Verify.
noAllocContractChecks :: IO ()
noAllocContractChecks = do
  let contains needle haystack = go haystack
        where
          n = length needle
          go [] = null needle
          go xs@(_ : rest) = take n xs == needle || go rest
      expectPass label res = case res of
        T.Right () -> pure ()
        T.Left err -> fail ("NOALLOC expected pass for " ++ label ++ ", got: " ++ HBase.unpack err)
      expectFail label needle res = case res of
        T.Right () -> fail ("NOALLOC expected rejection (" ++ needle ++ ") for " ++ label)
        T.Left err ->
          let msg = HBase.unpack err
           in unless (contains needle msg) $
                fail ("NOALLOC unexpected error for " ++ label ++ ": expected substring " ++ show needle ++ ", got " ++ show msg)
      denyAll = const False
      allowAll = const True
      allowHelper s = HBase.unpack s == "noalloc_helper"
      sigOf s = case HBase.unpack s of
        "self_loop" -> T.Just (R.Signature [LI64] [LI64])
        "noalloc_helper" -> T.Just (R.Signature [LI64] [LI64])
        "ordinary_worker" -> T.Just (R.Signature [LI64] [LI64])
        "nursery_tail_arg" -> T.Just (R.Signature [LPtr] [LPtr])
        "self_then_bad" -> T.Just (R.Signature [LI64, LF64] [LGc])
        -- Reserved Stage 1 ABI v11 signatures (runtime tree is still ABI v10):
        "mlf_constructor_new_layout" -> T.Just (R.Signature [LI64, LI64, LI64] [LGc])
        "mlf_array_new_layout" -> T.Just (R.Signature [LI64, LI32, LI32, LI32, LPtr, LPtr] [LGc])
        "mlf_array_copy_freeze" -> T.Just (R.Signature [LGc] [LGc])
        "mlf_array_freeze" -> T.Just (R.Signature [LGc] [LGc])
        _ -> case R.runtimeSignature s of
          T.Nothing -> H.helperSignature s
          known -> known
      expectedAllowlist =
        [ "mlf_bounds_failure",
          "mlf_match_failure",
          "mlf_peek",
          "mlf_wb_slot_slow",
          "mlf.wb.slot",
          "memcpy",
          "memmove",
          "memcmp",
          "memset"
        ]
      -- 1. Pure scalar + stack alloca + load/store passes under verifyLowWithNoAlloc.
      pureScalarFn =
        LowFunction
          "noalloc_scalar"
          False
          [(0, LI64)]
          [LI64]
          [ LowBlock
              0
              []
              [ LAlloca 1 16 8,
                LStore LI64 (LReg 0) (LReg 1) 0,
                LLoad 2 LI64 (LReg 1) 0,
                LBin 3 LI64 LAdd (LReg 2) (LImm 1)
              ]
              (LRet [LReg 3])
          ]
      -- 2. Co-inductive self-recursion (both LCall and LTail) passes even under denyAll.
      selfTailFn =
        LowFunction
          "self_loop"
          False
          [(0, LI64)]
          [LI64]
          [ LowBlock 0 [] [LCmp 1 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [] (LRet [LImm 0]),
            LowBlock 2 [] [LBin 2 LI64 LSub (LReg 0) (LImm 1)] (LTail (LSymbol "self_loop") [(LI64, LReg 2)])
          ]
      selfCallFn =
        LowFunction
          "self_loop"
          False
          [(0, LI64)]
          [LI64]
          [ LowBlock 0 [] [LCmp 1 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [] (LRet [LImm 0]),
            LowBlock
              2
              []
              [ LBin 2 LI64 LSub (LReg 0) (LImm 1),
                LCall [(3, LI64)] (LSymbol "self_loop") [(LI64, LReg 2)]
              ]
              (LRet [LReg 3])
          ]
      -- 3. Every statically audited non-allocating runtime/helper/libc symbol passes.
      allowlistFn =
        LowFunction
          "noalloc_allowlist"
          False
          [(0, LGc), (1, LPtr), (2, LPtr), (3, LI64)]
          [LGc]
          [ LowBlock
              0
              []
              [ LCall [(4, LGc)] (LSymbol "mlf_peek") [(LGc, LReg 0)],
                LCall [] (LSymbol "mlf_wb_slot_slow") [(LPtr, LReg 1), (LPtr, LReg 2), (LGc, LReg 4)],
                LCall [] (LSymbol "mlf.wb.slot") [(LPtr, LReg 1), (LPtr, LReg 2), (LGc, LReg 4)],
                LCall [(5, LPtr)] (LSymbol "memcpy") [(LPtr, LReg 1), (LPtr, LReg 2), (LI64, LReg 3)],
                LCall [(6, LPtr)] (LSymbol "memmove") [(LPtr, LReg 1), (LPtr, LReg 2), (LI64, LReg 3)],
                LCall [(7, LI32)] (LSymbol "memcmp") [(LPtr, LReg 1), (LPtr, LReg 2), (LI64, LReg 3)],
                LCall [(8, LPtr)] (LSymbol "memset") [(LPtr, LReg 1), (LI32, LReg 7), (LI64, LReg 3)],
                LCmp 9 LI64 LEq (LReg 3) (LImm 0)
              ]
              (LBranch (LReg 9) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [LCall [] (LSymbol "mlf_bounds_failure") []] LTrap,
            LowBlock 2 [] [LCmp 10 LI64 LEq (LReg 3) (LImm 1)] (LBranch (LReg 10) (LowEdge 3 []) (LowEdge 4 [])),
            LowBlock 3 [] [LCall [] (LSymbol "mlf_match_failure") []] LTrap,
            LowBlock 4 [] [] (LRet [LReg 4])
          ]
      -- 4. Approved NOALLOC user callee passes when approved and fails when unapproved.
      callUserFn target =
        LowFunction
          "noalloc_caller"
          False
          [(0, LI64)]
          [LI64]
          [ LowBlock 0 [] [LCall [(1, LI64)] (LSymbol target) [(LI64, LReg 0)]] (LRet [LReg 1])
          ]
      tailUserFn target =
        LowFunction
          "noalloc_tail_caller"
          False
          [(0, LI64)]
          [LI64]
          [ LowBlock 0 [] [] (LTail (LSymbol target) [(LI64, LReg 0)])
          ]
      -- 5. Deep CFG (5,000 blocks) and long single block (5,000 insts + tail violation)
      --    verify tail-recursive traversal in verifyNoAlloc.
      deepNoAlloc =
        LowFunction
          "noalloc_deep"
          False
          [(0, LI64)]
          [LI64]
          ( [LowBlock k [] [LCopy (k + 1) LI64 (LReg k)] (LJump (LowEdge (k + 1) [])) | k <- [0 .. 4998]]
              ++ [LowBlock 4999 [] [] (LRet [LReg 4999])]
          )
      longBlockOk =
        LowFunction
          "noalloc_long_block_ok"
          False
          [(0, LI64)]
          [LI64]
          [ LowBlock 0 [] [LCopy (k + 1) LI64 (LReg k) | k <- [0 .. 4999]] (LRet [LReg 5000])
          ]
      longBlockBad =
        LowFunction
          "noalloc_long_block_bad"
          False
          [(0, LI64), (1, LF64)]
          [LGc]
          [ LowBlock
              0
              []
              ( [LCopy (k + 2) LI64 (LReg (if k == 0 then 0 else k + 1)) | k <- [0 .. 4999]]
                  ++ [LCall [(5002, LGc)] (LSymbol "mlf_double") [(LF64, LReg 1)]]
              )
              (LRet [LReg 5002])
          ]
      -- 6. Real H.bump32 and renamed copy (P1-1 anchor) + direct mlf_nursery_fast operand tests.
      bump32Renamed = case H.bump32 of
        LowFunction _ pub args rets blks -> LowFunction "bump32_renamed" pub args rets blks
      nurseryCopyFn =
        LowFunction
          "nursery_copy"
          False
          []
          [LPtr]
          [LowBlock 0 [] [LCopy 0 LPtr (LSymbol "mlf_nursery_fast")] (LRet [LReg 0])]
      nurseryBinFn =
        LowFunction
          "nursery_bin"
          False
          []
          [LPtr]
          [LowBlock 0 [] [LBin 0 LPtr LAdd (LSymbol "mlf_nursery_fast") (LImm 8)] (LRet [LReg 0])]
      nurseryLoadFn =
        LowFunction
          "nursery_load"
          False
          []
          [LPtr]
          [LowBlock 0 [] [LLoad 0 LPtr (LSymbol "mlf_nursery_fast") 0] (LRet [LReg 0])]
      nurseryStoreFn =
        LowFunction
          "nursery_store"
          False
          [(0, LPtr)]
          []
          [LowBlock 0 [] [LStore LPtr (LReg 0) (LSymbol "mlf_nursery_fast") 0] (LRet [])]
      nurseryCallArgFn =
        LowFunction
          "nursery_call_arg"
          False
          [(0, LPtr)]
          [LPtr]
          [ LowBlock
              0
              []
              [LCall [(1, LPtr)] (LSymbol "memcpy") [(LPtr, LReg 0), (LPtr, LSymbol "mlf_nursery_fast"), (LI64, LImm 8)]]
              (LRet [LReg 1])
          ]
      nurseryJumpEdgeFn =
        LowFunction
          "nursery_jump_edge"
          False
          []
          [LPtr]
          [ LowBlock 0 [] [] (LJump (LowEdge 1 [LSymbol "mlf_nursery_fast"])),
            LowBlock 1 [(0, LPtr)] [] (LRet [LReg 0])
          ]
      nurseryBranchEdgeFn =
        LowFunction
          "nursery_branch_edge"
          False
          [(0, LI1), (1, LPtr)]
          [LPtr]
          [ LowBlock 0 [] [] (LBranch (LReg 0) (LowEdge 1 [LSymbol "mlf_nursery_fast"]) (LowEdge 1 [LReg 1])),
            LowBlock 1 [(2, LPtr)] [] (LRet [LReg 2])
          ]
      nurserySwitchEdgeFn =
        LowFunction
          "nursery_switch_edge"
          False
          [(0, LI64), (1, LPtr)]
          [LPtr]
          [ LowBlock 0 [] [] (LSwitch LI64 (LReg 0) [(0, LowEdge 1 [LSymbol "mlf_nursery_fast"])] (LowEdge 1 [LReg 1])),
            LowBlock 1 [(2, LPtr)] [] (LRet [LReg 2])
          ]
      nurseryRetFn =
        LowFunction
          "nursery_ret"
          False
          []
          [LPtr]
          [LowBlock 0 [] [] (LRet [LSymbol "mlf_nursery_fast"])]
      nurseryTailArgFn =
        LowFunction
          "nursery_tail_arg"
          False
          [(0, LPtr)]
          [LPtr]
          [LowBlock 0 [] [] (LTail (LSymbol "nursery_tail_arg") [(LPtr, LSymbol "mlf_nursery_fast")])]
      -- 7. LTryBump rejected both in entry block and in a cold branch block;
      --    unreachable block fails policy first in verifyLowWithNoAlloc and NOALLOC in verifyNoAlloc.
      bumpEntryFn =
        LowFunction
          "noalloc_bump_entry"
          False
          [(0, LGc)]
          [LGc]
          [ LowBlock 0 [] [] (LTryBump 32 1 1 2),
            LowBlock
              1
              [(1, LPtr)]
              [ LStore LI64 (LImm 41) (LReg 1) 0,
                LStore LPtr (LSymbol "mlf_bounds_failure") (LReg 1) 8,
                LStore LGc (LReg 0) (LReg 1) 16,
                LStore LGc (LReg 0) (LReg 1) 24,
                LBin 2 LPtr LAdd (LReg 1) (LImm 8),
                LUnary 3 LGc (LBitcast LPtr) (LReg 2)
              ]
              (LRet [LReg 3]),
            LowBlock 2 [] [] (LRet [LReg 0])
          ]
      bumpColdFn =
        LowFunction
          "noalloc_bump_cold"
          False
          [(0, LI1), (1, LGc)]
          [LGc]
          [ LowBlock 0 [] [] (LBranch (LReg 0) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [] (LRet [LReg 1]),
            LowBlock 2 [] [] (LTryBump 32 1 3 4),
            LowBlock
              3
              [(2, LPtr)]
              [ LStore LI64 (LImm 41) (LReg 2) 0,
                LStore LPtr (LSymbol "mlf_bounds_failure") (LReg 2) 8,
                LStore LGc (LReg 1) (LReg 2) 16,
                LStore LGc (LReg 1) (LReg 2) 24,
                LBin 3 LPtr LAdd (LReg 2) (LImm 8),
                LUnary 4 LGc (LBitcast LPtr) (LReg 3)
              ]
              (LRet [LReg 4]),
            LowBlock 4 [] [] (LRet [LReg 1])
          ]
      unreachableBumpFn =
        LowFunction
          "noalloc_unreach_bump"
          False
          [(0, LGc)]
          [LGc]
          [ LowBlock 0 [] [] (LRet [LReg 0]),
            LowBlock 1 [] [] (LTryBump 32 1 2 3),
            LowBlock 2 [(1, LPtr)] [] (LRet [LReg 0]),
            LowBlock 3 [] [] (LRet [LReg 0])
          ]
      -- 8. Indirect LCall/LTail and allowed self-call followed by forbidden op in same block.
      indirectCallFn =
        LowFunction
          "noalloc_ind_call"
          False
          [(0, LPtr), (1, LI64)]
          [LI64]
          [ LowBlock 0 [] [LCall [(2, LI64)] (LReg 0) [(LI64, LReg 1)]] (LRet [LReg 2])
          ]
      indirectTailFn =
        LowFunction
          "noalloc_ind_tail"
          False
          [(0, LPtr), (1, LI64)]
          [LI64]
          [ LowBlock 0 [] [] (LTail (LReg 0) [(LI64, LReg 1)])
          ]
      selfThenBadFn =
        LowFunction
          "self_then_bad"
          False
          [(0, LI64), (1, LF64)]
          [LGc]
          [ LowBlock
              0
              []
              [ LCall [(2, LGc)] (LSymbol "self_then_bad") [(LI64, LReg 0), (LF64, LReg 1)],
                LCall [(3, LGc)] (LSymbol "mlf_double") [(LF64, LReg 1)]
              ]
              (LRet [LReg 3])
          ]
      -- 9. Valid LowIR calling mlf_double (function name intentionally omits symbol name)
      --    vs malformed SSA failing verifyLowWithPolicy before NOALLOC.
      callerBoxFpFn =
        LowFunction
          "caller_box_fp"
          False
          [(0, LF64)]
          [LGc]
          [ LowBlock 0 [] [LCall [(1, LGc)] (LSymbol "mlf_double") [(LF64, LReg 0)]] (LRet [LReg 1])
          ]
      malformedSsaFn =
        LowFunction
          "caller_bad_ssa"
          False
          [(0, LF64)]
          [LGc]
          [ LowBlock 0 [] [LCall [(1, LGc)] (LSymbol "mlf_double") [(LF64, LReg 99)]] (LRet [LReg 1])
          ]
      -- Build signature-valid LCall and LTail wrappers for every declared forbidden symbol.
      buildSignedFns sym = case sigOf sym of
        T.Nothing -> fail ("NOALLOC test fixture missing signature for " ++ HBase.unpack sym)
        T.Just (R.Signature argTys retTys) ->
          let n = fromIntegral (length argTys) :: Int64
              params = zip [0 ..] argTys
              callArgs = [(t, LReg i) | (i, t) <- params]
              retRegs = zip [n ..] retTys
              retVals = [LReg i | (i, _) <- retRegs]
              callFn =
                LowFunction
                  "signed_call_probe"
                  False
                  params
                  retTys
                  [LowBlock 0 [] [LCall retRegs (LSymbol sym) callArgs] (LRet retVals)]
              tailFn =
                LowFunction
                  "signed_tail_probe"
                  False
                  params
                  retTys
                  [LowBlock 0 [] [] (LTail (LSymbol sym) callArgs)]
           in pure (callFn, tailFn)
      forbiddenSymbols =
        [ "mlf_double",
          "mlf_box_int64",
          "mlf_integer",
          "mlf_string",
          "mlf_concat_string_list",
          "mlf_pack_string_fields",
          "mlf_hole",
          "mlf_env_new",
          "mlf_thunk",
          "mlf_thunk_new",
          "mlf_closure",
          "mlf_closure_new",
          "mlf_closure_multi",
          "mlf_constructor",
          "mlf_constructor1",
          "mlf_constructor2",
          "mlf_constructor_fields",
          "mlf_constructor_new",
          "mlf_constructor_allocate",
          "mlf_new_array",
          "mlf_st_new_array",
          "mlf_st_freeze_array",
          "mlf_new_int_table",
          "mlf_bytes_from_string",
          "mlf_get_byte_line",
          "mlf_native_io",
          "mlf_native_io_value",
          "mlf_application",
          "mlf_apply1",
          "mlf_add_int",
          "mlf_sub_int",
          "mlf_prim1",
          "mlf_io_exec1",
          "mlf_execute_st_lazy",
          -- Forcing runtime helpers (can invoke force_fast() -> arbitrary allocation):
          "mlf_force",
          "mlf_tag",
          "mlf_field",
          "mlf_byte",
          "mlf_truth",
          "mlf_int_to_double",
          -- Native allocating & forcing compiler helpers:
          "mlf.construct.1",
          "mlf.construct.wide",
          "mlf.allocate.thunk",
          "mlf.allocate.thunk.fill.1",
          "mlf.allocate.closure",
          "mlf.closure.capture.2",
          "mlf.thunk.inline",
          "mlf.closure.inline",
          "mlf.application.inline",
          "mlf.bump.32",
          "mlf.force.deferred",
          "mlf.tag",
          "mlf.field",
          "mlf.unbox.int64",
          "mlf.box.int64",
          -- Reserved Stage 1 ABI v11 allocating/forcing symbols (fail-closed proof):
          "mlf_constructor_new_layout",
          "mlf_array_new_layout",
          "mlf_array_copy_freeze",
          "mlf_array_freeze"
        ]
  -- Independent 9-symbol allowlist identity check
  unless (map HBase.unpack V.nonAllocatingRuntimeSymbols == expectedAllowlist) $
    fail ("nonAllocatingRuntimeSymbols drifted: " ++ show (map HBase.unpack V.nonAllocatingRuntimeSymbols))
  forM_ expectedAllowlist $ \nm ->
    unless (V.isNonAllocatingRuntimeSymbol (HBase.literal nm)) $
      fail ("isNonAllocatingRuntimeSymbol returned False for allowlisted " ++ nm)
  -- Positive checks (including real H.writeBarrier reading mlf_nursery_base/mlf_nursery_span)
  expectPass "pureScalarFn" (V.verifyLowWithNoAlloc True sigOf denyAll pureScalarFn)
  expectPass "selfTailFn" (V.verifyLowWithNoAlloc True sigOf denyAll selfTailFn)
  expectPass "selfCallFn" (V.verifyLowWithNoAlloc True sigOf denyAll selfCallFn)
  expectPass "allowlistFn" (V.verifyLowWithNoAlloc True sigOf denyAll allowlistFn)
  expectPass "H.writeBarrier valid LowIR" (V.verifyLowWithPolicy True sigOf H.writeBarrier)
  expectPass "H.writeBarrier verifyLowWithNoAlloc" (V.verifyLowWithNoAlloc True sigOf denyAll H.writeBarrier)
  expectPass "H.writeBarrier verifyNoAlloc" (V.verifyNoAlloc denyAll H.writeBarrier)
  expectPass "approvedUserCall" (V.verifyLowWithNoAlloc True sigOf allowHelper (callUserFn "noalloc_helper"))
  expectPass "approvedUserTail" (V.verifyLowWithNoAlloc True sigOf allowHelper (tailUserFn "noalloc_helper"))
  expectPass "deepNoAlloc" (V.verifyNoAlloc denyAll deepNoAlloc)
  expectPass "longBlockOk" (V.verifyNoAlloc denyAll longBlockOk)
  -- P1-1 anchor: real H.bump32 and renamed copy are valid LowIR but rejected by both NOALLOC entry points
  expectPass "H.bump32 valid LowIR" (V.verifyLowWithPolicy True sigOf H.bump32)
  expectPass "bump32Renamed valid LowIR" (V.verifyLowWithPolicy True sigOf bump32Renamed)
  expectFail "H.bump32 verifyNoAlloc" "block 0: NOALLOC forbids direct nursery allocator state access (mlf_nursery_fast)" (V.verifyNoAlloc denyAll H.bump32)
  expectFail "H.bump32 verifyLowWithNoAlloc" "block 0: NOALLOC forbids direct nursery allocator state access (mlf_nursery_fast)" (V.verifyLowWithNoAlloc True sigOf denyAll H.bump32)
  expectFail "H.bump32 allowAll" "mlf_nursery_fast" (V.verifyNoAlloc allowAll H.bump32)
  expectFail "bump32Renamed verifyNoAlloc" "block 0: NOALLOC forbids direct nursery allocator state access (mlf_nursery_fast)" (V.verifyNoAlloc denyAll bump32Renamed)
  expectFail "bump32Renamed verifyLowWithNoAlloc" "block 0: NOALLOC forbids direct nursery allocator state access (mlf_nursery_fast)" (V.verifyLowWithNoAlloc True sigOf denyAll bump32Renamed)
  -- Direct mlf_nursery_fast reference across all LowValue operand positions
  forM_
    [ ("nurseryCopyFn", nurseryCopyFn),
      ("nurseryBinFn", nurseryBinFn),
      ("nurseryLoadFn", nurseryLoadFn),
      ("nurseryStoreFn", nurseryStoreFn),
      ("nurseryCallArgFn", nurseryCallArgFn),
      ("nurseryJumpEdgeFn", nurseryJumpEdgeFn),
      ("nurseryBranchEdgeFn", nurseryBranchEdgeFn),
      ("nurserySwitchEdgeFn", nurserySwitchEdgeFn),
      ("nurseryRetFn", nurseryRetFn),
      ("nurseryTailArgFn", nurseryTailArgFn)
    ]
    $ \(lbl, fn) -> do
      expectPass (lbl ++ " valid LowIR") (V.verifyLowWithPolicy True sigOf fn)
      expectFail (lbl ++ " verifyNoAlloc") "block 0: NOALLOC forbids direct nursery allocator state access (mlf_nursery_fast)" (V.verifyNoAlloc denyAll fn)
      expectFail (lbl ++ " verifyLowWithNoAlloc") "block 0: NOALLOC forbids direct nursery allocator state access (mlf_nursery_fast)" (V.verifyLowWithNoAlloc True sigOf denyAll fn)
  expectFail "call mlf_nursery_fast target even under allowAll" "block 0: NOALLOC forbids direct nursery allocator state access (mlf_nursery_fast)" (V.verifyNoAlloc allowAll (LowFunction "bad_target" False [] [] [LowBlock 0 [] [LCall [] (LSymbol "mlf_nursery_fast") []] (LRet [])]))
  -- Baseline valid LowIR checks for remaining negative fixtures
  expectPass "bumpEntryFn valid LowIR" (V.verifyLowWithPolicy True sigOf bumpEntryFn)
  expectPass "bumpColdFn valid LowIR" (V.verifyLowWithPolicy True sigOf bumpColdFn)
  expectPass "indirectCallFn valid LowIR" (V.verifyLowWithPolicy True sigOf indirectCallFn)
  expectPass "indirectTailFn valid LowIR" (V.verifyLowWithPolicy True sigOf indirectTailFn)
  expectPass "selfThenBadFn valid LowIR" (V.verifyLowWithPolicy True sigOf selfThenBadFn)
  expectPass "callerBoxFpFn valid LowIR" (V.verifyLowWithPolicy True sigOf callerBoxFpFn)
  expectPass "longBlockBad valid LowIR" (V.verifyLowWithPolicy True sigOf longBlockBad)
  -- Negative checks
  expectFail "bumpEntryFn" "block 0: NOALLOC forbids nursery bump allocation (LTryBump)" (V.verifyLowWithNoAlloc True sigOf denyAll bumpEntryFn)
  expectFail "bumpColdFn" "block 2: NOALLOC forbids nursery bump allocation (LTryBump)" (V.verifyLowWithNoAlloc True sigOf denyAll bumpColdFn)
  expectFail "unreachableBump verifyNoAlloc" "block 1: NOALLOC forbids nursery bump allocation (LTryBump)" (V.verifyNoAlloc denyAll unreachableBumpFn)
  expectFail "unreachableBump verifyLowWithNoAlloc" "unreachable block" (V.verifyLowWithNoAlloc True sigOf denyAll unreachableBumpFn)
  expectFail "indirectCallFn" "block 0: NOALLOC forbids indirect call" (V.verifyLowWithNoAlloc True sigOf denyAll indirectCallFn)
  expectFail "indirectTailFn" "block 0: NOALLOC forbids indirect tail call" (V.verifyLowWithNoAlloc True sigOf denyAll indirectTailFn)
  expectFail "selfThenBadFn" "block 0: NOALLOC forbids allocating or unverified call to mlf_double" (V.verifyLowWithNoAlloc True sigOf denyAll selfThenBadFn)
  expectFail "longBlockBad" "block 0: NOALLOC forbids allocating or unverified call to mlf_double" (V.verifyNoAlloc denyAll longBlockBad)
  expectFail "unapprovedUserCall" "block 0: NOALLOC forbids allocating or unverified call to ordinary_worker" (V.verifyLowWithNoAlloc True sigOf denyAll (callUserFn "ordinary_worker"))
  expectFail "unapprovedUserTail" "block 0: NOALLOC forbids allocating or unverified tail call to ordinary_worker" (V.verifyLowWithNoAlloc True sigOf denyAll (tailUserFn "ordinary_worker"))
  expectFail "callerBoxFpFn" "block 0: NOALLOC forbids allocating or unverified call to mlf_double" (V.verifyLowWithNoAlloc True sigOf denyAll callerBoxFpFn)
  expectFail "malformedSsaFn" "undefined register %99" (V.verifyLowWithNoAlloc True sigOf denyAll malformedSsaFn)
  -- P2-1: empty, embedded-NUL, and non-symbol/non-reg targets rejected even under allowAll
  expectFail "emptyBlocks" "no entry block" (V.verifyNoAlloc allowAll (LowFunction "empty_fn" False [] [] []))
  expectFail "emptyFnName" "invalid function symbol" (V.verifyNoAlloc allowAll (LowFunction "" False [] [] [LowBlock 0 [] [] (LRet [])]))
  expectFail "nulFnName" "invalid function symbol" (V.verifyNoAlloc allowAll (LowFunction "bad\0fn" False [] [] [LowBlock 0 [] [] (LRet [])]))
  expectFail "nonEmptyCallerEmptyCall" "block 0: NOALLOC forbids invalid call symbol" (V.verifyNoAlloc allowAll (LowFunction "valid_caller" False [] [] [LowBlock 0 [] [LCall [] (LSymbol "") []] (LRet [])]))
  expectFail "nonEmptyCallerEmptyTail" "block 0: NOALLOC forbids invalid tail call symbol" (V.verifyNoAlloc allowAll (LowFunction "valid_caller" False [] [] [LowBlock 0 [] [] (LTail (LSymbol "") [])]))
  expectFail "nonEmptyCallerNulCall" "block 0: NOALLOC forbids invalid call symbol" (V.verifyNoAlloc allowAll (LowFunction "valid_caller" False [] [] [LowBlock 0 [] [LCall [] (LSymbol "bad\0sym") []] (LRet [])]))
  expectFail "nonEmptyCallerNulTail" "block 0: NOALLOC forbids invalid tail call symbol" (V.verifyNoAlloc allowAll (LowFunction "valid_caller" False [] [] [LowBlock 0 [] [] (LTail (LSymbol "bad\0sym") [])]))
  expectFail "invalidImmCallTarget" "block 0: NOALLOC forbids invalid call target" (V.verifyNoAlloc allowAll (LowFunction "valid_caller" False [] [] [LowBlock 0 [] [LCall [] (LImm 0) []] (LRet [])]))
  expectFail "invalidImmTailTarget" "block 0: NOALLOC forbids invalid tail call target" (V.verifyNoAlloc allowAll (LowFunction "valid_caller" False [] [] [LowBlock 0 [] [] (LTail (LImm 0) [])]))
  -- P2-2: all 59 forbidden runtime/helper/v11 symbols validated as legal LowIR first, then rejected on exact call/tail diagnostic
  forM_ forbiddenSymbols $ \sym -> do
    let nm = HBase.unpack sym
    unless (not (V.isNonAllocatingRuntimeSymbol sym)) $
      fail ("isNonAllocatingRuntimeSymbol unexpectedly accepted " ++ nm)
    (callFn, tailFn) <- buildSignedFns sym
    expectPass ("valid LowIR call " ++ nm) (V.verifyLowWithPolicy True sigOf callFn)
    expectPass ("valid LowIR tail " ++ nm) (V.verifyLowWithPolicy True sigOf tailFn)
    expectFail ("call verifyLowWithNoAlloc " ++ nm) ("block 0: NOALLOC forbids allocating or unverified call to " ++ nm) (V.verifyLowWithNoAlloc True sigOf denyAll callFn)
    expectFail ("tail verifyLowWithNoAlloc " ++ nm) ("block 0: NOALLOC forbids allocating or unverified tail call to " ++ nm) (V.verifyLowWithNoAlloc True sigOf denyAll tailFn)
    expectFail ("call verifyNoAlloc " ++ nm) ("block 0: NOALLOC forbids allocating or unverified call to " ++ nm) (V.verifyNoAlloc denyAll callFn)
    expectFail ("tail verifyNoAlloc " ++ nm) ("block 0: NOALLOC forbids allocating or unverified tail call to " ++ nm) (V.verifyNoAlloc denyAll tailFn)
