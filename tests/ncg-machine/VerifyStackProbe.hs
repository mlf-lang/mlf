-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Native 2 MiB stack regression probe for:
--   1. Bootstrap.NCG.X86_64.MachineVerify.depthAt
--   2. Bootstrap.NCG.Arm64.Lower.foldTests (incl. flagBranch)
--   3. Bootstrap.NCG.Arm64.Layout.fallthrough (incl. redirectA64) & threadJumps
--   4. Bootstrap.NCG.Arm64.LowerMoves.schedule
--   5. Bootstrap.NCG.Arm64.AllocDense.prepare (LinearScan.collectDense)
--   6. Bootstrap.NCG.MachO.symbols (Binary.groupSymbols / assignSymbolNumbers)
--   7. Bootstrap.NCG.Defer.analyzeDefer (DAG + positive/negative cyclic Tarjan SCC)
--   8. Real Arm64.Lower.deferKindFor & X86_64.Lower.deferKind on long blocks
--   9. Bootstrap.Native.Specialize.specialize on 150k straight-line ops,
--      50k LCall/mlf_field fallbacks, and 10k mlf_env_set initialization
--  10. Unpatched #455 depthAt lazy-wrapper shape (12 finishPrologue uses +
--      4 nested validation wrappers + jump/callCheck/exit/ordinary + full
--      instruction dispatch tree) running 35k+ frames in O(1) stack (#460 PR-1)
--  11. A two-use local wrapper must not force the unselected fallback.
--  12. Long runs of empty results in the shared list collectors.
--  13. Bootstrap.RuntimeIR.free / hasJoin / hasJoinRec on >= 65k CVar chains,
--      deep CLam/CLet binder spines, wide CLetRec/CJump, and deep single-alt CCase.
-- Compiled directly by emlf (--emit-object) and run under a 2 MiB C stack limit so
-- any non-tail / lazy-continuation stack growth fails closed in CI.
module Main where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Analysis as Analysis
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.Demand as Demand
import qualified Bootstrap.LLVM.Optimize as Optimize
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG.Arm64.Alloc as A64Alloc
import qualified Bootstrap.NCG.Arm64.AllocDense as A64Dense
import qualified Bootstrap.NCG.Arm64.Fixup as A64Fixup
import qualified Bootstrap.NCG.Arm64.Frame as A64Frame
import qualified Bootstrap.NCG.Arm64.Layout as A64Layout
import qualified Bootstrap.NCG.Arm64.Lower as A64Lower
import qualified Bootstrap.NCG.Arm64.LowerMoves as A64Moves
import qualified Bootstrap.NCG.Arm64.Physical as A64
import qualified Bootstrap.NCG.Defer as Defer
import qualified Bootstrap.NCG.MachO as MachO
import qualified Bootstrap.NCG.Machine as A64M
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.StackMap as SM
import qualified Bootstrap.NCG.X86_64.Alloc as Alloc
import qualified Bootstrap.NCG.X86_64.Fixup as X64Fixup
import qualified Bootstrap.NCG.X86_64.Layout as X64Layout
import qualified Bootstrap.NCG.X86_64.Lower as X64Lower
import qualified Bootstrap.NCG.X86_64.Machine as X64M
import qualified Bootstrap.NCG.X86_64.MachineVerify as Verify
import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Specialize as Specialize
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

mkNops :: Int -> [X64Inst] -> [X64Inst]
mkNops n acc =
  if ltInt n 1
    then acc
    else
      let next = XNop : acc
       in seq next (mkNops (subInt n 1) next)

mkX64Machine :: Int -> [X64M.MachineInst] -> [X64M.MachineInst]
mkX64Machine n acc =
  if ltInt n 1
    then acc
    else
      let item = X64M.Native XNop
          next = item : acc
       in seq item (seq next (mkX64Machine (subInt n 1) next))

mkSubAdd :: Int -> [X64Inst] -> [X64Inst]
mkSubAdd n acc =
  if ltInt n 1
    then acc
    else
      let s1 = XAddI rsp 16 : acc
          s2 = XSubI rsp 16 : s1
       in seq s1 (seq s2 (mkSubAdd (subInt n 1) s2))

mkArm64Machine :: Int -> [A64M.MachineInst] -> [A64M.MachineInst]
mkArm64Machine n acc =
  if ltInt n 1
    then acc
    else
      let item =
            if eqInt (remInt n 2) 0
              then A64M.Native (A64.AMov (A64.VInt 1) (A64.VInt 2))
              else A64M.Constant (A64.VInt 3) 42
          next = item : acc
       in seq item (seq next (mkArm64Machine (subInt n 1) next))

mkArm64Insts :: Int -> [A64.A64Inst] -> [A64.A64Inst]
mkArm64Insts n acc =
  if ltInt n 1
    then acc
    else
      let item =
            if eqInt (remInt n 2) 0
              then A64.ANop
              else A64.AMov (A64.X 1) (A64.X 2)
          next = item : acc
       in seq item (seq next (mkArm64Insts (subInt n 1) next))

mkIndepMoves :: Int -> [A64Moves.Transfer] -> [A64Moves.Transfer]
mkIndepMoves n acc =
  if ltInt n 1
    then acc
    else
      let item = A64Moves.Transfer (A64Frame.Stack (mulInt n 8)) (A64Moves.Number n)
          next = item : acc
       in seq item (seq next (mkIndepMoves (subInt n 1) next))

mkCycleMoves :: Int -> Int -> [A64Moves.Transfer] -> [A64Moves.Transfer]
mkCycleMoves total i acc =
  if ltInt i 0
    then acc
    else
      let nextIdx = remInt (addInt i 1) total
          item = A64Moves.Transfer (A64Frame.Stack (mulInt i 8)) (A64Moves.At (A64Frame.Stack (mulInt nextIdx 8)))
          next = item : acc
       in seq item (seq next (mkCycleMoves total (subInt i 1) next))

mkParams :: Int -> [(Int, LowType)] -> [(Int, LowType)]
mkParams n acc =
  if ltInt n 0
    then acc
    else
      let pair = (n, LPtr)
          next = pair : acc
       in seq pair (seq next (mkParams (subInt n 1) next))

mkSymMap :: Int -> Map String MachO.Symbol -> Map String MachO.Symbol
mkSymMap n acc =
  if ltInt n 1
    then acc
    else
      let name = "s_" ++ showInt n
          tag = remInt n 3
          sym =
            if eqInt tag 0
              then MachO.Defined Local 1 (mulInt n 4)
              else
                if eqInt tag 1
                  then MachO.Defined Exported 1 (mulInt n 4)
                  else MachO.Undefined
          next = M.insert compareString name sym acc
       in seq name (seq sym (seq next (mkSymMap (subInt n 1) next)))

mkDeferChain :: Int -> Int -> [Defer.DeferBlock] -> [Defer.DeferBlock]
mkDeferChain i lastIdx acc =
  if ltInt i 2
    then acc
    else
      let blk = Defer.DeferBlock i 0 False True True False 0 0 [addInt i 1]
          next = blk : acc
       in seq blk (seq next (mkDeferChain (subInt i 1) lastIdx next))

mkSpecializeBody :: Int -> [LowInst] -> [LowInst]
mkSpecializeBody n acc =
  if ltInt n 1
    then acc
    else
      let dest = addInt n 2
          item =
            if eqInt (remInt n 2) 0
              then LBin dest LPtr LAdd (LReg 0) (LImm 8)
              else LStore LI64 (LImm 1) (LReg 0) 0
          next = item : acc
          n' = subInt n 1
       in seq dest (seq item (seq next (seq n' (mkSpecializeBody n' next))))

mkSpecializeCalls :: Int -> [LowInst] -> [LowInst]
mkSpecializeCalls n acc =
  if ltInt n 1
    then acc
    else
      let dest = addInt n 2
          tag = remInt n 3
          item =
            if eqInt tag 1
              then LCall [(dest, LGc)] (LSymbol "mlf_field") [(LGc, LReg 0), (LI64, LReg 1)]
              else
                if eqInt tag 2
                  then LCall [(dest, LGc)] (LSymbol "unknown_helper") [(LGc, LReg 0)]
                  else LCopy dest LGc (LReg 0)
          next = item : acc
          n' = subInt n 1
       in seq dest (seq item (seq next (seq n' (mkSpecializeCalls n' next))))

mkSpecializeUnboxBox :: Int -> [LowInst] -> [LowInst]
mkSpecializeUnboxBox n acc =
  if ltInt n 1
    then acc
    else
      let rawId = addInt (mulInt n 2) 2
          boxId = addInt rawId 1
          i1 = LCall [(rawId, LI64)] (LSymbol "mlf.unbox.int64") [(LGc, LReg 0)]
          i2 = LCall [(boxId, LGc)] (LSymbol "mlf.box.int64") [(LI64, LReg rawId)]
          next = i1 : i2 : acc
          n' = subInt n 1
       in seq rawId (seq boxId (seq i1 (seq i2 (seq next (seq n' (mkSpecializeUnboxBox n' next))))))

mkEnvSetChain :: Int -> Int -> [LowInst] -> [LowInst]
mkEnvSetChain env i acc =
  if ltInt i 0
    then acc
    else
      let item = LCall [] (LSymbol "mlf_env_set") [(LPtr, LReg env), (LI64, LImm i), (LGc, LReg 0)]
          next = item : acc
          i' = subInt i 1
       in seq item (seq next (seq i' (mkEnvSetChain env i' next)))

expectRight :: String -> Either String () -> Int
expectRight label res = case res of
  Right () -> 1
  Left err -> panic (label ++ ": " ++ err)

expectLeftExact :: String -> String -> Either String () -> Int
expectLeftExact label want res = case res of
  Left err ->
    if eqString err want
      then 1
      else panic (label ++ ": unexpected error: " ++ err)
  Right () -> panic (label ++ ": expected Left")

expectEq :: String -> Int -> Int -> Int
expectEq label got want =
  if eqInt got want
    then 1
    else panic (label ++ ": got " ++ showInt got ++ ", want " ++ showInt want)

dropStrict :: forall a. Int -> [a] -> [a]
dropStrict k xs =
  if ltInt k 1
    then xs
    else case xs of
      [] -> []
      _ : rest -> dropStrict (subInt k 1) rest

probeArm64FoldTests :: Int -> Int
probeArm64FoldTests n =
  let iv = A64Alloc.Interval 0 10 False 1 0
      ranges = A64Alloc.Ranges (A64Alloc.Sparse (IM.singleton 5 iv)) IS.empty
      tailCmp =
        [ A64M.Native (A64.ACmpI (A64.VInt 4) 0),
          A64M.Native (A64.ACSet (A64.VInt 5) A64.CEQ),
          A64M.Native (A64.ACBNZ (A64.VInt 5) 1),
          A64M.Native (A64.AB 2)
        ]
      outCmp = A64Lower.foldTests ranges (mkArm64Machine n tailCmp)
      cCmp = expectEq "arm64-foldTests-cmp" (L.length outCmp) (addInt n 2)
      tailFlag =
        [ A64M.Native (A64.ACSet (A64.VInt 5) A64.CEQ),
          A64M.Constant (A64.VInt 6) 7,
          A64M.Native (A64.ACBNZ (A64.VInt 5) 1),
          A64M.Native (A64.AB 2)
        ]
      outFlag = A64Lower.foldTests ranges (mkArm64Machine n tailFlag)
      cFlagLen = expectEq "arm64-flagBranch-len" (L.length outFlag) (addInt n 3)
      cFlagShape = case dropStrict n outFlag of
        [A64M.Constant (A64.VInt 6) 7, A64M.Native (A64.ACond A64.CEQ 1), A64M.Native (A64.AB 2)] -> 1
        _ -> panic "arm64-flagBranch: expected fused Constant + ACond CEQ 1 + AB 2"
   in if eqInt (addInt cCmp (addInt cFlagLen cFlagShape)) 3 then 1 else 0

probeArm64Fallthrough :: Int -> Int
probeArm64Fallthrough n =
  let tailInsts =
        [ A64.AAddI (A64.X 5) (A64.X 6) 8,
          A64.AMov (A64.X 7) (A64.X 5),
          A64.AMovZ (A64.X 5) 0 0,
          A64.AMov (A64.X 3) (A64.X 3),
          A64.AB 1,
          A64.ALabel 1,
          A64.ARet
        ]
      out = A64Layout.fallthrough (mkArm64Insts n tailInsts)
      cLen = expectEq "arm64-fallthrough-len" (L.length out) (addInt n 4)
      cRedir = case dropStrict n out of
        [A64.AAddI (A64.X 7) (A64.X 6) 8, A64.AMovZ (A64.X 5) 0 0, A64.ALabel 1, A64.ARet] -> 1
        _ -> panic "arm64-fallthrough: expected redirected AAddI X7 + AMovZ X5 + ALabel 1 + ARet"
      revStream = A64.AB 10 : A64.ALabel 10 : mkArm64Insts n [A64.AB 10]
      threaded = A64Layout.threadJumps (A64Layout.Blocks (IM.singleton 10 20) revStream)
      cThreadLen = expectEq "arm64-threadJumps-len" (L.length threaded) (addInt n 1)
      cThreadHead = case threaded of
        A64.AB 20 : _ -> 1
        _ -> panic "arm64-threadJumps: expected rewritten AB 20"
   in if eqInt (addInt (addInt cLen cRedir) (addInt cThreadLen cThreadHead)) 4 then 1 else 0

probeArm64Schedule :: Int
probeArm64Schedule =
  let indep = A64Moves.schedule (mkIndepMoves 4000 [])
      cyc = A64Moves.schedule (mkCycleMoves 60 59 [])
      cIndep = expectEq "arm64-schedule-indep" (L.length indep) 8000
      cCyc = expectEq "arm64-schedule-cycle" (L.length cyc) 120
   in if eqInt (addInt cIndep cCyc) 2 then 1 else 0

probeArm64AllocDense :: Int
probeArm64AllocDense =
  let count = 10000
      params = mkParams (subInt count 1) []
      fn = A64M.MachineFunction "dense_probe" params [] [A64M.MachineBlock 0 [A64M.Return []] []]
   in case A64Dense.prepare fn of
        Nothing -> panic "arm64-allocDense: expected Just"
        Just (A64Dense.Dense _ (A64Alloc.Ordered _ _ entries) _) -> case entries of
          A64Alloc.Entry firstId _ : _ ->
            let cLen = expectEq "arm64-allocDense-len" (L.length entries) count
                cTop = expectEq "arm64-allocDense-top" firstId (subInt count 1)
             in if eqInt (addInt cLen cTop) 2 then 1 else 0
          [] -> panic "arm64-allocDense: empty entries"

symGroup :: MachO.Symbol -> Int
symGroup s = case s of
  MachO.Defined Local _ _ -> 0
  MachO.Defined Exported _ _ -> 1
  MachO.Undefined -> 2

verifyMachOEntries :: Map String Int -> Int -> Int -> Int -> Int -> String -> [(String, MachO.Symbol)] -> Int
verifyMachOEntries names nloc npub idx prevGrp prevName rem =
  seq
    idx
    ( seq
        prevGrp
        ( case rem of
            [] -> idx
            (name, sym) : rest ->
              let grp = symGroup sym
                  wantGrp =
                    if ltInt idx nloc
                      then 0
                      else if ltInt idx (addInt nloc npub) then 1 else 2
                  grpOk = eqInt grp wantGrp
                  orderOk =
                    if eqInt grp prevGrp
                      then ltInt (compareString prevName name) 0
                      else True
                  numOk = case M.lookup compareString name names of
                    Just got -> eqInt got idx
                    Nothing -> False
               in if grpOk && orderOk && numOk
                    then verifyMachOEntries names nloc npub (addInt idx 1) grp name rest
                    else panic ("macho-symbols-order: mismatch at idx " ++ showInt idx ++ " name " ++ name)
        )
    )

probeMachOSymbols :: Int -> Int
probeMachOSymbols n =
  let table = mkSymMap n M.empty
   in case MachO.symbols table A64Fixup.NoFixups MachO.NoDataFixups MachO.NoDataFixups of
        Left err -> panic ("macho-symbols: " ++ err)
        Right (MachO.Symbols nloc npub cnt _ entries names) ->
          let cCnt = expectEq "macho-symbols-cnt" cnt n
              cMap = expectEq "macho-symbols-map" (M.size names) n
              cAll = expectEq "macho-symbols-verify" (verifyMachOEntries names nloc npub 0 (0 - 1) "" entries) n
           in if eqInt (addInt cCnt (addInt cMap cAll)) 3 then 1 else 0

probeDeferAnalyze :: Int
probeDeferAnalyze =
  let dagLast = 9999
      dagBlocks =
        Defer.DeferBlock 0 0 False True True False 0 0 [1, 2]
          : Defer.DeferBlock 1 0 True True True False 0 0 []
          : mkDeferChain (subInt dagLast 1) dagLast [Defer.DeferBlock dagLast 2 True True True False 0 0 []]
      dagOk = case Defer.analyzeDefer 0 2 dagLast True dagBlocks of
        Defer.DeferMulti -> 1
        _ -> panic "defer-dag: expected DeferMulti"
      cycLast = 3999
      cycPosTail =
        [ Defer.DeferBlock (subInt cycLast 1) 0 False True True False 0 0 [cycLast, 1],
          Defer.DeferBlock cycLast 2 False True True False 0 0 [0]
        ]
      cycPosBlocks =
        Defer.DeferBlock 0 0 False True True False 0 0 [1, 2]
          : Defer.DeferBlock 1 0 True True True False 0 0 []
          : mkDeferChain (subInt cycLast 2) cycLast cycPosTail
      cycPosOk = case Defer.analyzeDefer 0 2 cycLast True cycPosBlocks of
        Defer.DeferMulti -> 1
        _ -> panic "defer-cyclic-pos: expected DeferMulti"
      -- Negative cyclic test: predecessor (cycLast - 1) does NOT branch (only [cycLast]),
      -- while 0->1 remains a hot exit. Must return NoDefer via Tarjan cyclic detection.
      cycNegTail =
        [ Defer.DeferBlock (subInt cycLast 1) 0 False True True False 0 0 [cycLast],
          Defer.DeferBlock cycLast 2 False True True False 0 0 [0]
        ]
      cycNegBlocks =
        Defer.DeferBlock 0 0 False True True False 0 0 [1, 2]
          : Defer.DeferBlock 1 0 True True True False 0 0 []
          : mkDeferChain (subInt cycLast 2) cycLast cycNegTail
      cycNegOk = case Defer.analyzeDefer 0 2 cycLast True cycNegBlocks of
        Defer.NoDefer -> 1
        _ -> panic "defer-cyclic-neg: expected NoDefer for non-branching cyclic predecessor"
   in if eqInt (addInt dagOk (addInt cycPosOk cycNegOk)) 3 then 1 else 0

probeArm64RealDefer :: Int -> Int
probeArm64RealDefer n =
  let coldCall = A64M.Call [] (A64M.Symbol "mlf_force") []
      b0 = A64M.MachineBlock 0 (mkArm64Machine n []) [1, 2]
      b1 = A64M.MachineBlock 1 [A64M.Return []] []
      singleFn = A64M.MachineFunction "a64_s" [] [] [b0, b1, A64M.MachineBlock 2 (mkArm64Machine n [coldCall, A64M.Return []]) []]
      multiFn = A64M.MachineFunction "a64_m" [] [] [b0, b1, A64M.MachineBlock 2 (mkArm64Machine n [coldCall, coldCall, A64M.Return []]) []]
      cycFn = A64M.MachineFunction "a64_c" [] [] [b0, b1, A64M.MachineBlock 2 (mkArm64Machine n [coldCall]) [0]]
      cS = case A64Lower.deferKindFor A64Frame.DarwinArm64ABI singleFn of
        Defer.DeferSingle 2 -> 1
        _ -> panic "arm64-real-defer-single: expected DeferSingle 2"
      cM = case A64Lower.deferKindFor A64Frame.DarwinArm64ABI multiFn of
        Defer.DeferMulti -> 1
        _ -> panic "arm64-real-defer-multi: expected DeferMulti"
      cC = case A64Lower.deferKindFor A64Frame.DarwinArm64ABI cycFn of
        Defer.DeferSingle 2 -> 1
        _ -> panic "arm64-real-defer-cyclic: expected DeferSingle 2"
   in if eqInt (addInt cS (addInt cM cC)) 3 then 1 else 0

probeX86RealDefer :: Int -> Int
probeX86RealDefer n =
  let coldCall = X64M.Call [] (X64M.Symbol "mlf_force") []
      b0 = X64M.MachineBlock 0 (mkX64Machine n []) [1, 2]
      b1 = X64M.MachineBlock 1 [X64M.Return []] []
      singleFn = X64M.MachineFunction "x64_s" False [] [] [b0, b1, X64M.MachineBlock 2 (mkX64Machine n [coldCall, X64M.Return []]) []]
      multiFn = X64M.MachineFunction "x64_m" False [] [] [b0, b1, X64M.MachineBlock 2 (mkX64Machine n [coldCall, coldCall, X64M.Return []]) []]
      cycFn = X64M.MachineFunction "x64_c" False [] [] [b0, b1, X64M.MachineBlock 2 (mkX64Machine n [coldCall]) [0]]
      cS = case X64Lower.deferKind ABISysV64 singleFn of
        Defer.DeferSingle 2 -> 1
        _ -> panic "x86-real-defer-single: expected DeferSingle 2"
      cM = case X64Lower.deferKind ABISysV64 multiFn of
        Defer.DeferMulti -> 1
        _ -> panic "x86-real-defer-multi: expected DeferMulti"
      cC = case X64Lower.deferKind ABISysV64 cycFn of
        Defer.DeferSingle 2 -> 1
        _ -> panic "x86-real-defer-cyclic: expected DeferSingle 2"
      cW = case X64Lower.deferKind ABIWin64 singleFn of
        Defer.NoDefer -> 1
        _ -> panic "x86-real-defer-win64: expected NoDefer"
   in if eqInt (addInt (addInt cS cM) (addInt cC cW)) 4 then 1 else 0

probeSpecializeRewrite :: Int
probeSpecializeRewrite =
  let bodyCount = 150000
      bodyFn =
        LowFunction
          "unit_body_probe"
          False
          [(0, LPtr)]
          [LGc]
          [LowBlock 0 [] (mkSpecializeBody bodyCount []) (LRet [LImm 1])]
      cBody = case Specialize.specialize bodyFn of
        LowFunction _ _ _ _ [LowBlock 0 [] outOps (LRet [LImm 1])] ->
          expectEq "specialize-150k-len" (L.length outOps) bodyCount
        _ -> panic "specialize-150k: unexpected block shape"
      callCount = 50000
      callFn =
        LowFunction
          "call_fallback_probe"
          False
          [(0, LGc), (1, LI64)]
          [LGc]
          [LowBlock 0 [] (mkSpecializeCalls callCount []) (LRet [LReg 0])]
      cCalls = case Specialize.specialize callFn of
        LowFunction _ _ _ _ [LowBlock 0 [] outOps (LRet [LReg 0])] ->
          let cLen = expectEq "specialize-50k-calls-len" (L.length outOps) callCount
              cHead = case outOps of
                LCall [(3, LGc)] (LSymbol name) [(LGc, LReg 0), (LI64, LReg 1)] : _ ->
                  if eqString name "mlf.field"
                    then 1
                    else panic ("specialize-50k-calls: expected mlf.field, got " ++ name)
                _ -> panic "specialize-50k-calls: unexpected head op"
           in if eqInt (addInt cLen cHead) 2 then 1 else 0
        _ -> panic "specialize-50k-calls: unexpected block shape"
      envSize = 10000
      envOps =
        LCall [(2, LPtr)] (LSymbol "mlf_env_new") [(LI64, LImm envSize)]
          : mkEnvSetChain 2 (subInt envSize 1) []
      envFn =
        LowFunction
          "env_init_probe"
          False
          [(0, LGc)]
          [LGc]
          [LowBlock 0 [] envOps (LRet [LReg 0])]
      cEnv = case Specialize.specialize envFn of
        LowFunction _ _ _ _ [LowBlock 0 [] outOps (LRet [LReg 0])] ->
          let cLen = expectEq "specialize-10k-env-len" (L.length outOps) (addInt envSize 2)
              cHead = case outOps of
                LCall [(2, LPtr)] (LSymbol newName) [(LI64, LImm _)] : LStore LGc (LReg 0) (LReg 2) 8 : _ ->
                  if eqString newName "mlf_env_new"
                    then 1
                    else panic ("specialize-10k-env: expected mlf_env_new, got " ++ newName)
                _ -> panic "specialize-10k-env: unexpected env init ops"
           in if eqInt (addInt cLen cHead) 2 then 1 else 0
        _ -> panic "specialize-10k-env: unexpected block shape"
      unboxBoxPairs = 18000
      unboxBoxFn =
        LowFunction
          "unbox_box_probe"
          False
          [(0, LGc)]
          [LGc]
          [LowBlock 0 [] (mkSpecializeUnboxBox unboxBoxPairs []) (LRet [LReg 0])]
      cUnboxBox = case Specialize.specialize unboxBoxFn of
        LowFunction _ _ _ _ outBlocks ->
          if ltInt 1 (L.length outBlocks) then 1 else panic "specialize-36k-unbox-box: expected specialized blocks"
   in if eqInt (addInt (addInt cBody cCalls) (addInt cEnv cUnboxBox)) 4 then 1 else 0

-- Unpatched #455 (677a150fca48) MachineVerify.depthAt shape verbatim:
-- 12 uses of multi-free-var local wrapper `finishPrologue`, 4 nested single-use
-- validation wrappers (`checkEpiloguePop`, `checkNonVolGP`, `checkNonVol`,
-- `checkConsumed`), outer continuations (`jump`, `callCheck`, `exit`,
-- `ordinary`), and the full instruction dispatch tree. Must compile to O(1)
-- native stack under #460 PR-1 without manual source rewrites.
depthAt455 :: CallingConv -> Verify.SavedAudit -> Maybe X64Fixup.Positioned -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Bool -> Bool -> Bool -> Int -> [Int] -> Int -> [Int] -> Int -> [X64Inst] -> Either String ()
depthAt455 cc auditMode positions depth subDepth entryDepth entrySub entryUnprobed unprobedSub pendingRax probed terminated epiloguePopping inPrologue entryPrologueMask pushed pushedMask entryPushed entryPushedMask code =
  seq
    depth
    ( seq
        subDepth
        ( seq
            entryUnprobed
            ( seq
                unprobedSub
                ( seq
                    pendingRax
                    ( seq
                        probed
                        ( seq
                            entryPrologueMask
                            ( seq
                                pushedMask
                                ( seq
                                    entryPushedMask
                                    ( let finishPrologue body =
                                            if inPrologue
                                              then case Verify.checkPrologueEnd cc auditMode entryPrologueMask of
                                                Left err -> Left err
                                                Right () -> body
                                              else body
                                       in case code of
                                            [] ->
                                              finishPrologue
                                                ( if probed > 0
                                                    then Left "Win64 ___chkstk_ms probe was not consumed by matching sub rsp"
                                                    else
                                                      if terminated
                                                        then
                                                          if L.null pushed || (entryDepth >= 0 && Verify.eqIntList pushed entryPushed)
                                                            then Right ()
                                                            else Left "unpopped register pushes at end of function"
                                                        else Left "physical function falls through"
                                                )
                                            i : rest ->
                                              let checkEpiloguePop body =
                                                    if epiloguePopping
                                                      then case i of
                                                        XPop _ -> body
                                                        XRet -> body
                                                        XJmpSym _ -> body
                                                        XJmpReg _ -> body
                                                        _ -> Left "unexpected instruction after callee-saved register pop in epilogue"
                                                      else body
                                                  checkNonVolGP body =
                                                    let nonVolMask = case cc of
                                                          ABISysV64 -> Alloc.preserved ABISysV64
                                                          ABIWin64 -> orInt (Alloc.bit 5) (Alloc.preserved ABIWin64)
                                                        nonVolWritten = andInt (Verify.writtenGPMask i) nonVolMask
                                                     in case auditMode of
                                                          Verify.NoSavedAudit -> body
                                                          Verify.DeferredSavedAudit ->
                                                            if nonVolWritten /= 0
                                                              then Left "deferred function writes non-volatile GP register"
                                                              else body
                                                          Verify.NormalSavedAudit _ ->
                                                            if andInt nonVolWritten pushedMask /= nonVolWritten
                                                              then Left "instruction writes unsaved non-volatile GP register"
                                                              else body
                                                  checkNonVol body = case cc of
                                                    ABIWin64 ->
                                                      if Verify.writesWin64NonVolXMM i
                                                        then Left "Win64 physical instruction writes non-volatile XMM6..XMM15"
                                                        else body
                                                    ABISysV64 -> body
                                                  checkConsumed body =
                                                    if probed > 0
                                                      then case i of
                                                        XSubI (R 4) n ->
                                                          if n == probed
                                                            then body
                                                            else Left "Win64 ___chkstk_ms probe must be immediately followed by matching sub rsp"
                                                        _ -> Left "Win64 ___chkstk_ms probe must be immediately followed by matching sub rsp"
                                                      else body
                                                  jump label end =
                                                    finishPrologue
                                                      ( if entryDepth >= 0 && (depth /= entryDepth || subDepth /= entrySub || unprobedSub /= entryUnprobed || L.not (Verify.eqIntList pushed entryPushed))
                                                          then Left "branch with unbalanced stack"
                                                          else case positions of
                                                            Nothing -> depthAt455 cc auditMode positions depth subDepth depth subDepth unprobedSub unprobedSub 0 0 end False False entryPrologueMask pushed pushedMask pushed pushedMask rest
                                                            Just ready -> case IM.lookup label (X64Fixup.labelTable ready) of
                                                              Nothing -> Left ("unbound machine label " ++ showInt label)
                                                              Just pc ->
                                                                if pc >= X64Fixup.codeSize ready
                                                                  then Left "branch beyond function"
                                                                  else depthAt455 cc auditMode positions depth subDepth depth subDepth unprobedSub unprobedSub 0 0 end False False entryPrologueMask pushed pushedMask pushed pushedMask rest
                                                      )
                                                  callCheck =
                                                    finishPrologue
                                                      ( if remInt (depth + 8) 16 /= 0
                                                          then Left "call with misaligned RSP (need (8 + depth) === 0 mod 16)"
                                                          else case cc of
                                                            ABIWin64 ->
                                                              if subDepth < 32
                                                                then Left "Win64 call missing 32-byte shadow space"
                                                                else depthAt455 cc auditMode positions depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask rest
                                                            ABISysV64 -> depthAt455 cc auditMode positions depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask rest
                                                      )
                                                  exit =
                                                    finishPrologue
                                                      ( if depth /= 0 || subDepth /= 0 || L.not (L.null pushed)
                                                          then Left "return or tail jump with unbalanced stack"
                                                          else depthAt455 cc auditMode positions 0 0 entryDepth entrySub entryUnprobed 0 0 0 True False False entryPrologueMask [] 0 entryPushed entryPushedMask rest
                                                      )
                                                  ordinary =
                                                    finishPrologue
                                                      (depthAt455 cc auditMode positions depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 terminated False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask rest)
                                               in checkEpiloguePop
                                                    ( checkNonVolGP
                                                        ( checkNonVol
                                                            ( checkConsumed
                                                                ( case i of
                                                                    XLabel _ ->
                                                                      finishPrologue
                                                                        ( if entryDepth < 0
                                                                            then case auditMode of
                                                                              Verify.DeferredSavedAudit ->
                                                                                if L.not (L.null pushed)
                                                                                  then Left "deferred function cannot push in entry prologue"
                                                                                  else depthAt455 cc auditMode positions depth subDepth depth subDepth unprobedSub unprobedSub 0 0 False False False entryPrologueMask pushed pushedMask pushed pushedMask rest
                                                                              _ -> depthAt455 cc auditMode positions depth subDepth depth subDepth unprobedSub unprobedSub 0 0 False False False entryPrologueMask pushed pushedMask pushed pushedMask rest
                                                                            else
                                                                              if terminated
                                                                                then depthAt455 cc auditMode positions entryDepth entrySub entryDepth entrySub entryUnprobed entryUnprobed 0 0 False False False entryPrologueMask entryPushed entryPushedMask entryPushed entryPushedMask rest
                                                                                else
                                                                                  if depth == entryDepth && subDepth == entrySub && unprobedSub == entryUnprobed && Verify.eqIntList pushed entryPushed
                                                                                    then depthAt455 cc auditMode positions entryDepth entrySub entryDepth entrySub entryUnprobed entryUnprobed 0 0 False False False entryPrologueMask entryPushed entryPushedMask entryPushed entryPushedMask rest
                                                                                    else Left "block entered at inconsistent stack depth"
                                                                        )
                                                                    XPush r ->
                                                                      if subDepth /= 0
                                                                        then Left "push after sub rsp"
                                                                        else case r of
                                                                          R n ->
                                                                            if n < 0 || n >= 16 || n == 4
                                                                              then Left "invalid push register"
                                                                              else
                                                                                if andInt pushedMask (Alloc.bit n) /= 0
                                                                                  then Left "duplicate register push"
                                                                                  else
                                                                                    let pushOk = case auditMode of
                                                                                          Verify.NoSavedAudit -> Right ()
                                                                                          Verify.NormalSavedAudit _ ->
                                                                                            if L.not inPrologue
                                                                                              then Left "unexpected push outside prologue in non-deferred function"
                                                                                              else
                                                                                                let allowed = case cc of
                                                                                                      ABISysV64 -> Alloc.preserved ABISysV64
                                                                                                      ABIWin64 -> orInt (Alloc.bit 5) (Alloc.preserved ABIWin64)
                                                                                                 in if andInt (Alloc.bit n) allowed /= 0
                                                                                                      then Right ()
                                                                                                      else Left "prologue pushed non-callee-saved register"
                                                                                          Verify.DeferredSavedAudit ->
                                                                                            if entryDepth < 0
                                                                                              then Left "deferred function cannot push in entry prologue"
                                                                                              else
                                                                                                if andInt (Alloc.bit n) (Alloc.without (Alloc.general cc) (Alloc.preserved cc)) == 0
                                                                                                  then Left "deferred transient frame pushed non-volatile register"
                                                                                                  else Right ()
                                                                                     in case pushOk of
                                                                                          Left err -> Left err
                                                                                          Right () ->
                                                                                            let nextMask = orInt pushedMask (Alloc.bit n)
                                                                                                nextPrologueMask = if inPrologue then orInt entryPrologueMask (Alloc.bit n) else entryPrologueMask
                                                                                                nextPushed = n : pushed
                                                                                             in seq nextMask (seq nextPrologueMask (seq nextPushed (depthAt455 cc auditMode positions (depth + 8) 0 entryDepth entrySub entryUnprobed 0 0 0 False False inPrologue nextPrologueMask nextPushed nextMask entryPushed entryPushedMask rest)))
                                                                          _ -> Left "PUSH requires 64-bit general register"
                                                                    XPop r ->
                                                                      finishPrologue
                                                                        ( if Verify.isRSPReg r
                                                                            then Left "unexpected write to RSP"
                                                                            else
                                                                              if subDepth /= 0 || depth < 8
                                                                                then Left "invalid pop stack state"
                                                                                else case r of
                                                                                  R n -> case pushed of
                                                                                    top : more ->
                                                                                      if top == n
                                                                                        then
                                                                                          let nextMask = Alloc.without pushedMask (Alloc.bit n)
                                                                                              nextEpiloguePop = case auditMode of
                                                                                                Verify.NormalSavedAudit _ -> True
                                                                                                _ -> False
                                                                                           in seq nextMask (depthAt455 cc auditMode positions (depth - 8) 0 entryDepth entrySub entryUnprobed 0 0 0 False nextEpiloguePop False entryPrologueMask more nextMask entryPushed entryPushedMask rest)
                                                                                        else Left "pop register does not match pushed register order"
                                                                                    [] -> Left "pop without matching push"
                                                                                  _ -> Left "POP requires 64-bit general register"
                                                                        )
                                                                    XMov (R 5) (R 4) ->
                                                                      let keepPrologue =
                                                                            inPrologue && case cc of
                                                                              ABIWin64 -> Verify.eqIntList pushed [5]
                                                                              ABISysV64 -> False
                                                                       in if keepPrologue
                                                                            then depthAt455 cc auditMode positions depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 False False True entryPrologueMask pushed pushedMask entryPushed entryPushedMask rest
                                                                            else ordinary
                                                                    XMovImm32 (R 0) n ->
                                                                      finishPrologue
                                                                        ( let nextPending = case cc of
                                                                                ABIWin64 -> if subDepth == 0 && n >= 4096 then n else 0
                                                                                ABISysV64 -> 0
                                                                           in depthAt455 cc auditMode positions depth subDepth entryDepth entrySub entryUnprobed unprobedSub nextPending 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask rest
                                                                        )
                                                                    XSubI (R 4) n ->
                                                                      finishPrologue
                                                                        ( if n < 0
                                                                            then Left "negative sub rsp amount"
                                                                            else case cc of
                                                                              ABIWin64 ->
                                                                                if probed > 0
                                                                                  then depthAt455 cc auditMode positions (depth + n) (subDepth + n) entryDepth entrySub entryUnprobed 0 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask rest
                                                                                  else
                                                                                    if n >= 4096 || unprobedSub + n >= 4096
                                                                                      then Left "Win64 sub rsp >= 4096 without matching ___chkstk_ms probe"
                                                                                      else depthAt455 cc auditMode positions (depth + n) (subDepth + n) entryDepth entrySub entryUnprobed (unprobedSub + n) 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask rest
                                                                              ABISysV64 ->
                                                                                depthAt455 cc auditMode positions (depth + n) (subDepth + n) entryDepth entrySub entryUnprobed 0 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask rest
                                                                        )
                                                                    XAddI (R 4) n ->
                                                                      finishPrologue
                                                                        ( if n < 0 || n > subDepth || n > depth
                                                                            then Left "invalid add rsp amount"
                                                                            else
                                                                              let nextUnprobed = if n >= unprobedSub then 0 else unprobedSub - n
                                                                               in depthAt455 cc auditMode positions (depth - n) (subDepth - n) entryDepth entrySub entryUnprobed nextUnprobed 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask rest
                                                                        )
                                                                    XCallSym target ->
                                                                      if eqString target "___chkstk_ms"
                                                                        then
                                                                          finishPrologue
                                                                            ( case cc of
                                                                                ABISysV64 -> Left "___chkstk_ms probe is only valid under ABIWin64"
                                                                                ABIWin64 ->
                                                                                  if subDepth == 0 && pendingRax >= 4096
                                                                                    then depthAt455 cc auditMode positions depth subDepth entryDepth entrySub entryUnprobed 0 0 pendingRax False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask rest
                                                                                    else Left "invalid Win64 ___chkstk_ms probe placement or size"
                                                                            )
                                                                        else callCheck
                                                                    XCallReg _ -> callCheck
                                                                    XRet -> exit
                                                                    XJmpSym _ -> exit
                                                                    XJmpReg _ -> exit
                                                                    XUd2 -> finishPrologue (depthAt455 cc auditMode positions depth subDepth entryDepth entrySub entryUnprobed 0 0 0 True False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask rest)
                                                                    _ ->
                                                                      if Verify.writesRSP i
                                                                        then Left "unexpected write to RSP"
                                                                        else case X64Layout.branch i of
                                                                          X64Layout.Unconditional label -> jump label True
                                                                          X64Layout.Conditional label _ -> jump label False
                                                                          X64Layout.Ordinary -> ordinary
                                                                )
                                                            )
                                                        )
                                                    )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )
    )

verifyStackSaved455 :: CallingConv -> Int -> Bool -> [X64Inst] -> Either String ()
verifyStackSaved455 cc requiredSaved hasDeferred code =
  let mode = if hasDeferred then Verify.DeferredSavedAudit else Verify.NormalSavedAudit requiredSaved
      startInPrologue = L.not hasDeferred
   in depthAt455 cc mode Nothing 0 0 (0 - 1) (0 - 1) 0 0 0 0 False False startInPrologue 0 [] 0 [] 0 code

probeUnpatched455LazyWrappers :: Int -> Int
probeUnpatched455LazyWrappers n =
  let p1 = expectRight "455-sysv-0" (verifyStackSaved455 ABISysV64 0 False (XLabel 0 : mkNops n [XRet]))
      p2 = expectRight "455-sysv-rbp" (verifyStackSaved455 ABISysV64 (Alloc.bit 5) False (XPush rbp : XLabel 0 : mkNops n [XPop rbp, XRet]))
      p3 = expectRight "455-sysv-def" (verifyStackSaved455 ABISysV64 0 True (XLabel 0 : mkNops n [XRet]))
      p4 = expectRight "455-win64-subadd" (verifyStackSaved455 ABIWin64 0 False (XLabel 0 : mkSubAdd n [XRet]))
      p5 =
        expectLeftExact
          "455-late-err"
          "instruction writes unsaved non-volatile GP register"
          (verifyStackSaved455 ABISysV64 0 False (XLabel 0 : mkNops n [XMov rbp rax, XRet]))
      p6 =
        expectLeftExact
          "455-prologue-err"
          "prologue missing required callee-saved register push"
          (verifyStackSaved455 ABISysV64 (Alloc.bit 5) False (XLabel 0 : mkNops n [XRet]))
      ok = addInt (addInt p1 p2) (addInt (addInt p3 p4) (addInt p5 p6))
   in if eqInt ok 6 then 1 else 0

-- The threshold and increment are both captured. The first call must not
-- evaluate its fallback, and the second must return the supplied value.
probeLazyWrapper :: Int -> Int -> Int -> Int
probeLazyWrapper threshold increment input =
  let forward x fallback =
        if eqInt x threshold
          then addInt x increment
          else fallback
      first = forward input (panic "forced the unselected fallback")
   in if eqInt first (addInt input increment)
        then forward (addInt input 1) (expectEq "lazy-wrapper-fallback" input threshold)
        else panic "wrong lazy wrapper result"

-- Reaching the first result must not stack one pending append per skipped row.
probeEmptyResults :: Int -> Int
probeEmptyResults n =
  let lastIndex = addInt n n
      input = L.range 0 lastIndex
      row x = if eqInt x lastIndex then [x] else []
      field x = if eqInt x lastIndex then Just x else Nothing
      one label xs = case xs of
        [x] -> expectEq label x lastIndex
        _ -> panic (label ++ ": expected one final element")
      c1 = one "concat" (L.concat (L.map row input))
      c2 = one "concatMap" (L.concatMap row input)
      c3 = one "mapMaybe" (L.mapMaybe field input)
      c4 = one "catMaybes" (L.catMaybes (L.map field input))
   in expectEq "empty-results" (addInt (addInt c1 c2) (addInt c3 c4)) 4

-- Native 2 MiB stack regression for 35k sequential CLet + seq + CJoin spines,
-- unused CJoin/CJoinRec laziness (including 256-deep nested JoinRec and 35k
-- unused join body spines), and partial-definition appendDemand completeness.
probeDemandAnalysisSpine :: Int -> Int
probeDemandAnalysisSpine n =
  let xN = XName 1 "x"
      jN = XName 2 "j"
      pN = XName 3 "p"
      tailExpr = IR.CJoin IR.JoinPure jN [(IR.RepPtr, pN)] (IR.CVar pN) (IR.CJump jN [IR.CVar xN])
      mkSpine k acc =
        if ltInt k 1
          then acc
          else
            let nm = XName (addInt 100 k) "v"
                step =
                  if eqInt (remInt k 2) 0
                    then IR.CLet nm IR.RepPtr (IR.CInt k) acc
                    else IR.CApp (IR.CApp (IR.CPrim PSeq) (IR.CInt k)) acc
                k' = subInt k 1
             in seq nm (seq step (seq k' (mkSpine k' step)))
      expr = mkSpine n tailExpr
      unusedJoin = IR.CJoin IR.JoinPure jN [(IR.RepPtr, pN)] (panic "unused-join-rhs") (IR.CInt 1)
      mkNestedJoinRec k rhs =
        if ltInt k 1
          then rhs
          else
            let jK = XName (addInt 50000 k) "jr"
                pK = XName (addInt 60000 k) "pr"
                next = IR.CJoinRec IR.JoinPure [(jK, [(IR.RepPtr, pK)], rhs)] (IR.CInt 1)
                k' = subInt k 1
             in seq jK (seq pK (seq next (seq k' (mkNestedJoinRec k' next))))
      nestedJoinRec = mkNestedJoinRec 256 (IR.CInt 0)
      mkUnusedJoinSpine k acc =
        if ltInt k 1
          then acc
          else
            let jK = XName (addInt 70000 k) "ju"
                pK = XName (addInt 110000 k) "pu"
                step =
                  if eqInt (remInt k 2) 0
                    then IR.CJoin IR.JoinPure jK [(IR.RepPtr, pK)] (panic "unused-spine-join") acc
                    else IR.CJoinRec IR.JoinPure [(jK, [(IR.RepPtr, pK)], panic "unused-spine-joinrec")] acc
                k' = subInt k 1
             in seq jK (seq pK (seq step (seq k' (mkUnusedJoinSpine k' step))))
      unusedJoinSpine = mkUnusedJoinSpine n (IR.CInt 1)
      mkPureSeqSpine k acc =
        if ltInt k 1
          then acc
          else
            let step = IR.CApp (IR.CApp (IR.CPrim PSeq) (IR.CInt 0)) acc
                k' = subInt k 1
             in seq step (seq k' (mkPureSeqSpine k' step))
      pureSeqSpine = mkPureSeqSpine 131072 (IR.CVar xN)
      runDemand = Demand.orderedDemandInWithFacts CF.emptyFacts IM.empty Demand.PureValue IS.empty M.empty IM.empty M.empty M.empty
      runAnalysis = Analysis.entryDemand M.empty M.empty
      checkOne label d =
        case Analysis.demandNames d of
          [only] ->
            if Analysis.demandComplete d && eqInt (IR.xNameId only) 1
              then 1
              else panic (label ++ ": unexpected demand result")
          _ -> panic (label ++ ": unexpected demand list")
      checkEmpty label d =
        case Analysis.demandNames d of
          [] ->
            if Analysis.demandComplete d
              then 1
              else panic (label ++ ": expected complete empty demand")
          _ -> panic (label ++ ": expected empty demand list")
      c1 = checkOne "demand-spine" (runDemand expr)
      c2 = checkOne "analysis-spine" (runAnalysis expr)
      c3 = checkEmpty "demand-unused-join" (runDemand unusedJoin)
      c4 = checkEmpty "analysis-unused-join" (runAnalysis unusedJoin)
      c5 = checkEmpty "demand-nested-joinrec" (runDemand nestedJoinRec)
      c6 = checkEmpty "analysis-nested-joinrec" (runAnalysis nestedJoinRec)
      c7 = checkEmpty "demand-unused-join-spine" (runDemand unusedJoinSpine)
      c8 = checkEmpty "analysis-unused-join-spine" (runAnalysis unusedJoinSpine)
      c9 =
        if Analysis.demandComplete (Analysis.appendDemand (Analysis.EntryDemand (panic "left-names") True) (Analysis.EntryDemand [] False))
          then panic "appendDemand-complete: expected False"
          else 1
      c10 = checkOne "demand-pseq-131k" (runDemand pureSeqSpine)
      c11 = checkOne "analysis-pseq-131k" (runAnalysis pureSeqSpine)
      s1 = addInt (addInt c1 c2) (addInt c3 c4)
      s2 = addInt (addInt c5 c6) (addInt c7 c8)
      s3 = addInt (addInt c9 c10) c11
   in expectEq "demand-analysis-spine" (addInt (addInt s1 s2) s3) 11

-- Native 2 MiB stack regression for #505's rebuildLets / substituteAtom* /
-- coreFreeIdsStrict on 35k spines and 131,072-wide constructor selectors
-- (UseTree + CoreExpr, checked + raw).
probeOptimizeStack :: Int -> Int
probeOptimizeStack n =
  let xN = XName 1 "x"
      yN = XName 2 "y"
      mkDeepLet k acc =
        if ltInt k 1
          then acc
          else
            let nm = XName (addInt 100 k) "v"
                step = IR.CLet nm IR.RepPtr (IR.CInt k) acc
                k' = subInt k 1
             in seq nm (seq step (seq k' (mkDeepLet k' step)))
      mkDeepUseLet k acc =
        if ltInt k 1
          then acc
          else
            let nm = XName (addInt 100 k) "v"
                step = Optimize.useLetRep nm IR.RepPtr (Optimize.indexUses (IR.CInt k)) acc
                k' = subInt k 1
             in seq nm (seq (Optimize.countIndex step) (seq k' (mkDeepUseLet k' step)))
      deepLet = mkDeepLet n (IR.CVar xN)
      deepUseLet = mkDeepUseLet n (Optimize.indexUses (IR.CVar xN))
      c1 = case Optimize.substituteAtomUsed xN (IR.CVar yN) deepUseLet of
        Just sub -> expectEq "sub-used-deep-let" (Optimize.useCount yN sub) 1
        Nothing -> panic "sub-used-deep-let: unexpected Nothing"
      c2 = case Optimize.substituteAtomCore xN (IR.CVar yN) deepLet of
        Just sub ->
          let leaf e = case e of
                IR.CLet _ _ _ body -> leaf body
                IR.CVar nm -> expectEq "sub-core-deep-let" (IR.xNameId nm) 2
                _ -> panic "sub-core-deep-let: unexpected leaf"
           in leaf sub
        Nothing -> panic "sub-core-deep-let: unexpected Nothing"
      width = 131072
      mkWideApp i lim acc =
        if ltInt lim i
          then acc
          else
            let next = IR.CApp acc (IR.CInt i)
                i' = addInt i 1
             in seq next (seq i' (mkWideApp i' lim next))
      mkWideUseApp i lim acc =
        if ltInt lim i
          then acc
          else
            let next = Optimize.useApp acc (Optimize.indexUses (IR.CInt i))
                i' = addInt i 1
             in seq (Optimize.countIndex next) (seq i' (mkWideUseApp i' lim next))
      mkWideFields k acc =
        if ltInt k 1
          then acc
          else
            let fld = Just (XName (addInt 200000 k) "f")
                next = fld : acc
                k' = subInt k 1
             in seq fld (seq next (seq k' (mkWideFields k' next)))
      wideApp = mkWideApp 1 width (IR.CCon "Big")
      wideFields = mkWideFields width []
      widePat = XConstructorPattern "Big" wideFields
      fFirst = XName 200001 "f"
      fLast = XName (addInt 200000 width) "f"
      wideBodyCore = IR.CApp (IR.CApp (IR.CPrim PAddInt) (IR.CVar fFirst)) (IR.CVar fLast)
      wideBodyTree = Optimize.indexUses wideBodyCore
      indexedWideApp = mkWideUseApp 1 width (Optimize.indexUses (IR.CCon "Big"))
      checkAddResult label expr = case expr of
        IR.CApp (IR.CApp (IR.CPrim PAddInt) (IR.CInt a)) (IR.CInt b) ->
          if eqInt a 1 && eqInt b width
            then 1
            else panic (label ++ ": unexpected int sum operands")
        _ -> panic (label ++ ": expected contracted PAddInt")
      c3 = case Optimize.selectKnownConstructorWithMbBlocked IS.empty indexedWideApp Nothing [(widePat, wideBodyTree)] of
        Just (res, _) ->
          seq (Optimize.useCount xN res) (checkAddResult "wide-use-selector" (Optimize.useTerm res))
        Nothing -> panic "wide-use-selector: unexpected Nothing"
      c4 = case Optimize.contractSubstCoreCase IS.empty wideApp Nothing IR.RepPtr [IR.CoreAlt widePat wideBodyCore] of
        (res, _) -> checkAddResult "wide-core-selector" res
      c5 = case Optimize.selectKnownConstructorWithMb indexedWideApp Nothing [(widePat, wideBodyTree)] of
        Just res -> expectEq "wide-raw-selector" (Optimize.useCount xN res) 0
        Nothing -> panic "wide-raw-selector: unexpected Nothing"
      -- 3-field constructor with 35k-deep CLet spine branch body returning x (UseTree + CoreExpr, 2 MiB stack)
      k3Subj = IR.CApp (IR.CApp (IR.CApp (IR.CCon "K") (IR.CInt 11)) (IR.CInt 22)) (IR.CInt 33)
      k3Pat = XConstructorPattern "K" [Just xN, Nothing, Nothing]
      k3Leaf e = case e of
        IR.CLet _ _ _ body -> k3Leaf body
        IR.CInt v -> expectEq "k3-deep-let-leaf" v 11
        _ -> panic "k3-deep-let-leaf: unexpected leaf"
      c6 = case Optimize.selectKnownConstructorWithMbBlocked IS.empty (Optimize.indexUses k3Subj) Nothing [(k3Pat, deepUseLet)] of
        Just (res, _) -> seq (Optimize.useCount xN res) (k3Leaf (Optimize.useTerm res))
        Nothing -> panic "k3-deep-use-selector: unexpected Nothing"
      c7 = case Optimize.contractSubstCoreCase IS.empty k3Subj Nothing IR.RepPtr [IR.CoreAlt k3Pat deepLet] of
        (res, _) -> k3Leaf res
      -- 35k dependent chain `let z0=0; z1=z0; ...; zn=z(n-1) in zn` (verifies O(N) + 2 MiB stack)
      mkDepChain k acc =
        if ltInt k 1
          then IR.CLet (XName 500000 "z") IR.RepPtr (IR.CInt 0) acc
          else
            let nm = XName (addInt 500000 k) "z"
                prev = XName (addInt 500000 (subInt k 1)) "z"
                step = IR.CLet nm IR.RepPtr (IR.CVar prev) acc
                k' = subInt k 1
             in seq nm (seq prev (seq step (seq k' (mkDepChain k' step))))
      depChain = mkDepChain n (IR.CVar (XName (addInt 500000 n) "z"))
      c8 =
        if IS.null (Optimize.coreFreeIdsStrict depChain)
          then 1
          else panic "dep-chain-coreFreeIds: expected empty"
      -- 35k nested single-alt CCase / single-def CLetRec / single-def CJoinRec miss (2 MiB stack)
      mkDeepCase k acc =
        if ltInt k 1
          then acc
          else
            let step = IR.CCase (IR.CInt 0) Nothing IR.RepPtr [IR.CoreAlt (XDefaultPattern Nothing) acc]
                k' = subInt k 1
             in seq step (seq k' (mkDeepCase k' step))
      mkDeepRec k acc =
        if ltInt k 1
          then acc
          else
            let nm = XName (addInt 600000 k) "r"
                step = IR.CLetRec [(nm, IR.RepPtr, IR.CInt 0)] acc
                k' = subInt k 1
             in seq nm (seq step (seq k' (mkDeepRec k' step)))
      mkDeepJoinRec k acc =
        if ltInt k 1
          then acc
          else
            let nm = XName (addInt 700000 k) "j"
                step = IR.CJoinRec IR.JoinPure [(nm, [], IR.CInt 0)] acc
                k' = subInt k 1
             in seq nm (seq step (seq k' (mkDeepJoinRec k' step)))
      deepCaseMiss = mkDeepCase n (IR.CInt 1)
      -- One child per level leaves no siblings until the very last pop.
      -- Force the closed-field walk and also check a later open sibling.
      nestUnary wrap k acc =
        if ltInt k 1
          then acc
          else
            let step = wrap acc
                k' = subInt k 1
             in seq step (seq k' (nestUnary wrap k' step))
      box = IR.CApp (IR.CCon "Box")
      boxes = nestUnary box n (IR.CInt 0)
      arities = M.singleton "Box" (Just 1)
      closedBoxes =
        if Optimize.closedNestedFields arities [boxes]
          && L.not (Optimize.closedNestedFields arities [boxes, IR.CVar xN])
          then case Optimize.fieldsToLift True arities (box boxes) of
            Nothing -> True
            Just _ -> False
          else False
      deepJump = nestUnary (\arg -> IR.CJump yN [arg]) n deepCaseMiss
      deepRecMiss = mkDeepRec n (IR.CInt 1)
      deepJoinRecMiss = mkDeepJoinRec n (IR.CInt 1)
      c9 =
        if IS.null (Optimize.coreFreeIdsStrict deepCaseMiss)
          && IS.null (Optimize.coreFreeIdsStrict deepRecMiss)
          && IS.null (Optimize.coreFreeIdsStrict deepJoinRecMiss)
          then 1
          else panic "deep-miss-coreFreeIds: expected empty"
      s1 = addInt (addInt c1 c2) c3
      s2 = addInt (addInt c4 c5) c6
      -- Force the sparse result itself. A preserved seed alone would
      -- miss both zero-cost rewrites and rebuilding an unchanged tree.
      unchanged pass term = case Optimize.sparseChanges pass term 800000 of
        Optimize.NoChange -> True
        Optimize.Changed _ _ -> False
      projection = Optimize.Project (Optimize.ProjectionEnv IS.empty IM.empty)
      mkJoins k acc =
        if ltInt k 1
          then acc
          else
            let step = IR.CJoin IR.JoinPure (XName (addInt 900000 k) "join") [] acc (IR.CInt k)
                k' = subInt k 1
             in seq step (seq k' (mkJoins k' step))
      wideRows = L.range 1 n
      wideLet = IR.CLetRec (L.map (\i -> (XName i "r", IR.RepPtr, IR.CInt i)) wideRows) (IR.CInt 0)
      wideJoin = IR.CJoinRec IR.JoinPure (L.map (\i -> (XName i "j", [], IR.CInt i)) wideRows) (IR.CInt 0)
      wideCase = IR.CCase (IR.CInt 0) Nothing IR.RepPtr (L.replicate n (IR.CoreAlt (XDefaultPattern Nothing) (IR.CInt 1)))
      -- Force the stored value. The map spine alone hides deferred arity merges.
      boxCase = IR.CCase (IR.CVar xN) Nothing IR.RepPtr
      boxAlt = IR.CoreAlt (XConstructorPattern "Box" [Nothing])
      one = boxAlt (IR.CInt 1)
      two = IR.CoreAlt (XConstructorPattern "Box" [Nothing, Nothing]) (IR.CInt 2)
      deepBoxes = nestUnary (\body -> boxCase [boxAlt body]) n
      wideBoxes = L.replicate n one
      boxArity term = M.lookup compareString "Box" (Optimize.ownedConstructorArities term)
      unary term = case boxArity term of
        Just (Just k) -> eqInt k 1
        _ -> False
      conflict term = case boxArity term of
        Just Nothing -> True
        _ -> False
      repeatedArities =
        if unary (deepBoxes (IR.CInt 1))
          && conflict (deepBoxes (boxCase [two]))
          && unary (boxCase wideBoxes)
          && conflict (boxCase (L.append wideBoxes [two]))
          && conflict (boxCase (L.concatMap (\_ -> [one, two]) wideRows))
          then 1
          else panic "incorrect repeated constructor arity"
      countDeclarations = Optimize.scanDeclarations (\total _ -> addInt total 1) 0
      sparse =
        if eqInt (countDeclarations deepCaseMiss) n
          && eqInt (countDeclarations deepJump) n
          && closedBoxes
          && eqInt (countDeclarations deepRecMiss) n
          && eqInt (countDeclarations wideLet) 1
          && eqInt (countDeclarations wideCase) 1
          && unchanged projection wideApp
          && unchanged projection (nestUnary (IR.CApp (IR.CInt 1)) n deepCaseMiss)
          && unchanged (Optimize.LiftFields True M.empty) deepLet
          && unchanged (Optimize.LiftFields True M.empty) (mkJoins n (IR.CInt 0))
          && unchanged projection deepJoinRecMiss
          && unchanged projection deepCaseMiss
          && unchanged projection deepRecMiss
          && unchanged projection wideLet
          && unchanged projection wideJoin
          && unchanged projection wideCase
          && unchanged projection (IR.CJump yN (L.map IR.CInt wideRows))
          then 1
          else panic "sparse walk rebuilt an unchanged subtree"
      s3 = addInt (addInt c7 c8) c9
   in seq repeatedArities (seq sparse (expectEq "optimize-stack" (addInt (addInt s1 s2) s3) 9))

probeRuntimeIRFreeStack :: Int -> Int
probeRuntimeIRFreeStack n =
  let k = addInt n n
      mkVarChain i acc =
        if ltInt i 1
          then acc
          else
            let nm = XName (addInt 100000 i) "v"
                step = IR.CApp acc (IR.CVar nm)
                i' = subInt i 1
             in seq nm (seq step (seq i' (mkVarChain i' step)))
      varSpine = IR.CApp (mkVarChain k (IR.CVar (XName 7 "first"))) (IR.CVar (XName 7 "later"))
      freeVars = IR.free varSpine
      c1 =
        case S.toList freeVars of
          firstRep : _ ->
            if eqInt (S.size freeVars) (addInt k 1)
              && eqInt (IR.xNameId firstRep) 7
              && eqString (IR.xNameHint firstRep) "first"
              then 1
              else panic "runtimeir-free-vars: size or first-seen hint mismatch"
          [] -> panic "runtimeir-free-vars: unexpected empty set"
      mkDeepLams i acc =
        if ltInt i 1
          then acc
          else
            let nm = XName (addInt 200000 i) "a"
                step = IR.CLam nm IR.RepPtr acc
                i' = subInt i 1
             in seq nm (seq step (seq i' (mkDeepLams i' step)))
      mkDeepLets i acc =
        if ltInt i 1
          then acc
          else
            let nm = XName (addInt 300000 i) "b"
                step = IR.CLet nm IR.RepPtr (IR.CInt 0) acc
                i' = subInt i 1
             in seq nm (seq step (seq i' (mkDeepLets i' step)))
      binderLeaf =
        IR.CApp
          (IR.CVar (XName 200001 "a"))
          (IR.CApp (IR.CVar (XName 300001 "b")) (IR.CVar (XName 99 "freeLeaf")))
      deepBinders = mkDeepLams n (mkDeepLets n binderLeaf)
      c2 =
        case S.toList (IR.free deepBinders) of
          [only] ->
            if eqInt (IR.xNameId only) 99 && eqString (IR.xNameHint only) "freeLeaf"
              then 1
              else panic "runtimeir-free-binders: wrong free variable"
          _ -> panic "runtimeir-free-binders: expected singleton free set"
      mkWideDefs i acc =
        if ltInt i 1
          then acc
          else
            let nm = XName (addInt 400000 i) "r"
                rhs = if eqInt i 1 then IR.CVar (XName 7 "fromDef") else IR.CVar nm
                entry = (nm, IR.RepPtr, rhs)
                next = entry : acc
                i' = subInt i 1
             in seq nm (seq rhs (seq entry (seq next (seq i' (mkWideDefs i' next)))))
      wideRec =
        IR.CLetRec
          (mkWideDefs k [])
          (IR.CApp (IR.CVar (XName 400001 "r")) (IR.CVar (XName 7 "fromBody")))
      mkWideArgs i acc =
        if ltInt i 1
          then acc
          else
            let arg = if eqInt i 1 then IR.CVar (XName 8 "jArg") else IR.CInt 0
                next = arg : acc
                i' = subInt i 1
             in seq arg (seq next (seq i' (mkWideArgs i' next)))
      wideJump = IR.CJump (XName 8 "jFree") (mkWideArgs k [])
      c3 =
        case (S.toList (IR.free wideRec), S.toList (IR.free wideJump)) of
          ([recRep], [jmpRep]) ->
            if eqInt (IR.xNameId recRep) 7
              && eqString (IR.xNameHint recRep) "fromBody"
              && eqInt (IR.xNameId jmpRep) 8
              && eqString (IR.xNameHint jmpRep) "jFree"
              then 1
              else panic "runtimeir-free-wide: representative mismatch"
          _ -> panic "runtimeir-free-wide: expected singleton sets"
      mkDeepCase i acc =
        if ltInt i 1
          then acc
          else
            let step = IR.CCase (IR.CInt 0) Nothing IR.RepPtr [IR.CoreAlt (XDefaultPattern Nothing) acc]
                i' = subInt i 1
             in seq step (seq i' (mkDeepCase i' step))
      mkDeepScrutCase i acc =
        if ltInt i 1
          then acc
          else
            let step = IR.CCase acc Nothing IR.RepPtr [IR.CoreAlt (XDefaultPattern Nothing) (IR.CInt 0)]
                i' = subInt i 1
             in seq step (seq i' (mkDeepScrutCase i' step))
      mkDeepJump i acc =
        if ltInt i 1
          then acc
          else
            let step = IR.CJump (XName 1 "j") [acc]
                i' = subInt i 1
             in seq step (seq i' (mkDeepJump i' step))
      deepCase = mkDeepCase k (IR.CInt 1)
      deepScrutCase = mkDeepScrutCase k (IR.CVar (XName 77 "scrutLeaf"))
      deepJump = mkDeepJump k (IR.CInt 1)
      c4 =
        if L.not (IR.hasJoin deepCase)
          && L.not (IR.hasJoinRec deepCase)
          && L.not (IR.hasJoinRec deepJump)
          && eqInt (S.size (IR.free deepScrutCase)) 1
          then 1
          else panic "runtimeir-hasjoin-deep: unexpected result"
   in expectEq "runtimeir-free-stack" (addInt (addInt c1 c2) (addInt c3 c4)) 4

-- Run a forward address chain beside n reverse-numbered copies of
-- a real handle. The independent integer views must all stay pinned.
probeStackMapPropagation :: Int -> Bool
probeStackMapPropagation n =
  let base = n + 2
      lastAddr = base + n
      build k acc =
        if k >= n
          then acc
          else
            let next = k + 1
                src = base + n - next
                add = LBin (src + 1) LPtr LAdd (LReg src) (LImm 8)
                copy = LCopy k LI64 (LReg next)
                ops = copy : add : acc
             in seq next (seq src (seq ops (build next ops)))
      end = [LUnary (n + 1) LGc (LBitcast LI64) (LReg 0), LStore LGc (LReg (n + 1)) (LReg lastAddr) 0]
      body = LUnary n LI64 (LBitcast LGc) (LReg (lastAddr + 1)) : LCall [] (LSymbol "mlf_gc_collect") [] : LAlloca base ((n + 1) * 8) 8 : build 0 end
      fn = LowFunction "probe_stackmap_chain" True [(lastAddr + 1, LGc)] [] [LowBlock 0 [] body (LRet [])]
   in case SM.rootKindsOf fn (IM.singleton base 32) of
        Left err -> panic ("stackmap-probe chain: " ++ err)
        Right (SM.RootKinds gc ptr scalars) ->
          IS.null gc && IS.null scalars && IS.size ptr == 2 * n + 4

probeStackMapLargeAlloca :: Int -> IO Int
probeStackMapLargeAlloca n =
  let largeAllocaFn =
        LowFunction
          "probe_alloca_1mib"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LAlloca 1 1048576 16,
                LStore LGc (LReg 0) (LReg 1) 0,
                LCall [(2, LGc)] (LSymbol "hostCall") [(LPtr, LReg 1), (LGc, LReg 0)]
              ]
              (LRet [LReg 2])
          ]
      allocaOffsets = IM.singleton 1 32
      allocaRange = SM.allocaRangeOf (addInt 32 1048576) allocaOffsets
      buildAsc i acc =
        seq
          i
          ( seq
              acc
              (if ltInt i 0 then acc else buildAsc (subInt i 1) ((i * 8) : acc))
          )
      asc131k = buildAsc 131071 []
      desc131k = L.reverse asc131k
      sortedAsc = SM.sortUniqueSlots asc131k
      sortedDesc = SM.sortUniqueSlots desc131k
      checkAbi abi hasFP isArm64 =
        let savedMask = if isArm64 then 0x0001 else 0x0008
            -- 32-byte prefix, 1 MiB object, two 8-byte slots, then up to
            -- 32 bytes of ABI save area (Arm64 FP/LR + a saved GP pair).
            bytes = addInt 1048576 80
            desc = SM.CallSiteDesc bytes savedMask hasFP isArm64 False savedMask 0 [1048608] [1048616] allocaRange
            fnMap = SM.FunctionStackMap "probe_alloca_1mib" 64 False hasFP isArm64 bytes savedMask [SM.CallSiteRecord 32 desc]
         in do
              res <- SM.encodeStackMapSection abi (SM.addFunctionStackMap fnMap SM.emptyStackMapSection)
              case res of
                Left err -> panic ("stackmap-probe encode: " ++ err)
                Right (SM.EncodedStackMap _ unitBytes _ fnCnt) ->
                  if eqInt fnCnt 1 && unitBytes >= 16448
                    then ioReturn ()
                    else panic "stackmap-probe unexpected 1 MiB bitmap size"
   in case SM.rootKindsOf largeAllocaFn allocaOffsets of
        Left err -> panic ("stackmap-probe rootKindsOf: " ++ err)
        Right (SM.RootKinds gcSet ptrSet _) ->
          if probeStackMapPropagation n && IS.member 0 gcSet && IS.member 1 ptrSet && SM.hasAllocaRange allocaRange && eqInt (L.length sortedAsc) 131072 && eqInt (L.length sortedDesc) 131072
            then do
              checkAbi SM.smAbiSysV64 False False
              checkAbi SM.smAbiWin64 True False
              checkAbi SM.smAbiDarwinArm64 True True
              checkAbi SM.smAbiLinuxAapcs64 True True
              ioReturn 1
            else panic "stackmap-probe chain / 1 MiB alloca / sortUniqueSlots 131k mismatch"

runProbe :: Int -> IO ()
runProbe n =
  let c1 = expectRight "sysv-0" (Verify.verifyStackSaved ABISysV64 0 False (XLabel 0 : mkNops n [XRet]))
      c2 = expectRight "sysv-rbp" (Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False (XPush rbp : XLabel 0 : mkNops n [XPop rbp, XRet]))
      c3 = expectRight "sysv-def" (Verify.verifyStackSaved ABISysV64 0 True (XLabel 0 : mkNops n [XRet]))
      c4 = expectRight "win64-0" (Verify.verifyStackSaved ABIWin64 0 False (XLabel 0 : mkNops n [XRet]))
      c5 = expectRight "win64-rbx" (Verify.verifyStackSaved ABIWin64 (Alloc.bit 3) False (XPush rbp : XMov rbp rsp : XPush rbx : XLabel 0 : mkNops n [XPop rbx, XPop rbp, XRet]))
      c6 = expectRight "nosaved" (Verify.verifyStack ABISysV64 (XLabel 0 : mkNops n [XRet]))
      c7 =
        expectLeftExact
          "sysv-late-err"
          "instruction writes unsaved non-volatile GP register"
          (Verify.verifyStackSaved ABISysV64 0 False (XLabel 0 : mkNops n [XMov rbp rax, XRet]))
      c8 = expectRight "win64-subadd" (Verify.verifyStackSaved ABIWin64 0 False (XLabel 0 : mkSubAdd n [XRet]))
      c9 = probeArm64FoldTests n
      c10 = probeArm64Fallthrough n
      c11 = probeArm64Schedule
      c12 = probeArm64AllocDense
      c13 = probeMachOSymbols n
      c14 = probeDeferAnalyze
      c15 = probeArm64RealDefer n
      c16 = probeX86RealDefer n
      c17 = probeSpecializeRewrite
      c18 = probeUnpatched455LazyWrappers n
      c19 = probeLazyWrapper n 5 n
      c20 = probeEmptyResults n
      c21 = probeDemandAnalysisSpine n
      c22 = probeOptimizeStack n
      c23 = probeRuntimeIRFreeStack n
      t1 = addInt (addInt (addInt c1 c2) (addInt c3 c4)) (addInt (addInt c5 c6) (addInt c7 c8))
      t2 = addInt (addInt (addInt c9 c10) (addInt c11 c12)) (addInt (addInt c13 c14) (addInt c15 c16))
      t3 = addInt (addInt (addInt c17 c18) (addInt c19 c20)) (addInt (addInt c21 c22) c23)
      total = addInt (addInt t1 t2) t3
   in seq
        total
        ( ioBind
            (probeStackMapLargeAlloca n)
            (\c24 -> printInt (addInt n (addInt total c24)))
        )

main :: IO ()
main = ioBind (getArg 0) (\s -> runProbe (readInt s))
