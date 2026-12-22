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
-- Compiled directly by emlf (--emit-object) and run under a 2 MiB C stack limit so
-- any non-tail / lazy-continuation stack growth fails closed in CI.
module Main where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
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
import qualified Bootstrap.NCG.X86_64.Alloc as Alloc
import qualified Bootstrap.NCG.X86_64.Lower as X64Lower
import qualified Bootstrap.NCG.X86_64.Machine as X64M
import qualified Bootstrap.NCG.X86_64.MachineVerify as Verify
import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Specialize as Specialize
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
   in if eqInt (addInt cBody (addInt cCalls cEnv)) 3 then 1 else 0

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
      t1 = addInt (addInt (addInt c1 c2) (addInt c3 c4)) (addInt (addInt c5 c6) (addInt c7 c8))
      t2 = addInt (addInt (addInt c9 c10) (addInt c11 c12)) (addInt (addInt c13 c14) (addInt c15 c16))
      total = addInt (addInt t1 t2) c17
   in seq total (printInt (addInt n total))

main :: IO ()
main = ioBind (getArg 0) (\s -> runProbe (readInt s))
