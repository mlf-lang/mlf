-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Lower
  ( module Bootstrap.NCG.Defer,
    view,
    scratchGP,
    Reload (..),
    reloadGP,
    storeGP,
    storeFP,
    lowerAlu,
    lowerAluImm,
    lowerShiftImm,
    lowerShiftVar,
    lowerDivRem,
    emitOverflowArith,
    emitOverflowImmArith,
    extractOverflowFlag,
    lowerOverflow,
    lowerOverflowImm,
    lowerBranchOverflow,
    lowerBranchOverflowImm,
    lowerFAlu,
    lowerUnary,
    lowerICmp,
    lowerICmpImm,
    lowerFCmp,
    lowerSelect,
    lowerLoad,
    lowerStore,
    lowerBump,
    lowerInst,
    emitInst,
    sole,
    zeroCond,
    redirect,
    foldTests,
    emitOps,
    EmitState (..),
    emitBlock,
    summarizeLayoutBlock,
    emit,
    emitWithStackMap,
    deferKind,
    canDefer,
    Plan (..),
    BuildBlockFrames (..),
    BuildPlanAcc (..),
    emptySiteLives,
    planFunctionWithSites,
    planFunction,
    Assigned (..),
    assignMachineWith,
    assignForEmission,
    emitAssigned,
    emitAssignedWithStackMap,
    positionMachineWith,
    lowerPositionedWith,
    lowerInput,
    emitInput,
    lowerPositioned,
    lowerMachine,
    lowerFunction,
    lowerPositionedOptInPair,
    lowerFunctionOptInPair,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.Defer
import qualified Bootstrap.NCG.StackMap as SM
import Bootstrap.NCG.X86_64.Alloc
import qualified Bootstrap.NCG.X86_64.AllocDense as Dense
import qualified Bootstrap.NCG.X86_64.Fixup as F
import Bootstrap.NCG.X86_64.Frame
import qualified Bootstrap.NCG.X86_64.Layout as Layout
import Bootstrap.NCG.X86_64.LowerMoves
import Bootstrap.NCG.X86_64.Machine
import qualified Bootstrap.NCG.X86_64.MachineVerify as Verify
import Bootstrap.NCG.X86_64.Physical
import qualified Bootstrap.NCG.X86_64.Select as Select
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

view :: X64Reg -> X64Reg -> X64Reg
view virtualReg physical = case physical of
  R n -> if word32 virtualReg then physE n else physical
  _ -> physical

scratchGP :: X64Reg -> Int -> X64Reg
scratchGP template idx =
  if word32 template
    then if idx == 0 then r10d else r11d
    else if idx == 0 then r10 else r11

data Reload = Reload X64Reg [X64Inst]

reloadGP :: Env -> Int -> X64Reg -> Reload
reloadGP env idx r = case place env r of
  Register p -> Reload (view r p) []
  Stack off ->
    let tmp = scratchGP r idx
        full = if idx == 0 then r10 else r11
     in Reload tmp [XLoad 64 full rsp off]

storeGP :: Env -> X64Reg -> X64Reg -> [X64Inst]
storeGP env dst val = case place env dst of
  Register p ->
    let target = view dst p
     in if regKey target == regKey val
          then []
          else [XMov target val]
  Stack off ->
    let full = case val of
          E n -> physR n
          _ -> val
     in [XStore 64 full rsp off]

storeFP :: Env -> X64Reg -> X64Reg -> [X64Inst]
storeFP env dst val = case place env dst of
  Register p ->
    if regKey p == regKey val then [] else [XMovSD p val]
  Stack off -> [XStore 64 val rsp off]

isVInt :: X64Reg -> Bool
isVInt r = case r of
  VInt _ -> True
  _ -> False

cmpImm :: X64Reg -> Int -> X64Inst
cmpImm r imm = if imm == 0 then XTest r r else XCmpI r imm

swapCond :: Cond -> Maybe Cond
swapCond c = case c of
  CE -> Just CE
  CNE -> Just CNE
  CL -> Just CG
  CG -> Just CL
  CLE -> Just CGE
  CGE -> Just CLE
  CB -> Just CA
  CA -> Just CB
  CBE -> Just CAE
  CAE -> Just CBE
  _ -> Nothing

-- Compare two GP operands. Strictly 64-bit VInt comparisons reuse XCmpRM
-- directly against [rsp + off] (never VE, whose spilled upper 32 bits may
-- carry sign-extended immediate bits from XStoreImm 64).
lowerCmpPair :: Env -> Cond -> X64Reg -> X64Reg -> (Cond, [X64Inst])
lowerCmpPair env cond a b =
  if isVInt a && isVInt b
    then case (place env a, place env b) of
      (Register pa, Register pb) -> (cond, [XCmp pa pb])
      (Register pa, Stack offB) -> (cond, [XCmpRM pa rsp offB])
      (Stack offA, Register pb) -> case swapCond cond of
        Just cond' -> (cond', [XCmpRM pb rsp offA])
        Nothing -> (cond, [XLoad 64 r10 rsp offA, XCmp r10 pb])
      (Stack offA, Stack offB) -> (cond, [XLoad 64 r10 rsp offA, XCmpRM r10 rsp offB])
    else case reloadGP env 0 a of
      Reload xa ca -> case reloadGP env 1 b of
        Reload xb cb -> (cond, L.concat [ca, cb, [XCmp xa xb]])

-- Lower 3-address GP binary op to 2-address x86_64 using R10/R11 scratch.
-- 64-bit MAdd with distinct destination uses 3-address indexed LEA (1 insn).
lowerAlu :: Env -> AluOp -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerAlu env op d a b =
  let emitOp = case op of
        MAdd -> XAdd
        MSub -> XSub
        MAnd -> XAnd
        MOr -> XOr
        MXor -> XXor
        MMul -> XImul
      commutative = case op of
        MSub -> False
        _ -> True
      emitLeaAdd dst r1 r2 =
        let n1 = regIndex r1
            n2 = regIndex r2
         in if n2 == 4
              then if n1 == 4 then [XMov dst r1, XAdd dst r2] else [XLeaIdx dst r2 r1 1 0]
              else
                if andInt n1 7 == 5 && andInt n2 7 /= 5 && n1 /= 4
                  then [XLeaIdx dst r2 r1 1 0]
                  else [XLeaIdx dst r1 r2 1 0]
   in case reloadGP env 0 a of
        Reload xa ca -> case reloadGP env 1 b of
          Reload xb cb ->
            let prefix = L.append ca cb
             in case place env d of
                  Register pd ->
                    let rd = view d pd
                     in if regKey rd == regKey xa
                          then L.append prefix [emitOp rd xb]
                          else
                            if commutative && regKey rd == regKey xb
                              then L.append prefix [emitOp rd xa]
                              else
                                if regKey rd == regKey xb
                                  then case op of
                                    MSub -> L.append prefix [XNeg rd, XAdd rd xa]
                                    _ ->
                                      let tmp = scratchGP d 0
                                          prep = if regKey xa == regKey tmp then [] else [XMov tmp xa]
                                       in L.append prefix (L.append prep [emitOp tmp xb, XMov rd tmp])
                                  else case op of
                                    MAdd ->
                                      if isReg64 rd
                                        then L.append prefix (emitLeaAdd rd xa xb)
                                        else L.append prefix [XMov rd xa, XAdd rd xb]
                                    _ -> L.append prefix [XMov rd xa, emitOp rd xb]
                  Stack off ->
                    let tmp = scratchGP d 0
                     in case op of
                          MAdd ->
                            if isReg64 tmp && regKey xa /= 10 && regKey xb /= 10
                              then L.append prefix (L.append (emitLeaAdd r10 xa xb) [XStore 64 r10 rsp off])
                              else
                                let prep = if regKey xa == regKey tmp then [] else [XMov tmp xa]
                                 in L.append prefix (L.append prep [XAdd tmp xb, XStore 64 r10 rsp off])
                          _ ->
                            let prep = if regKey xa == regKey tmp then [] else [XMov tmp xa]
                             in L.append prefix (L.append prep [emitOp tmp xb, XStore 64 r10 rsp off])

lowerAluImm :: Env -> AluOp -> X64Reg -> X64Reg -> Int -> [X64Inst]
lowerAluImm env op d a imm =
  let emitOp rd xa =
        let prep opI = L.append (if regKey rd == regKey xa then [] else [XMov rd xa]) [opI rd imm]
         in case op of
              MAdd ->
                if isReg64 rd && regKey rd /= regKey xa
                  then [XLea rd xa imm]
                  else prep XAddI
              MMul -> [XImulI rd xa imm]
              MSub ->
                if isReg64 rd && regKey rd /= regKey xa && fitsImm32 (0 - imm)
                  then [XLea rd xa (0 - imm)]
                  else prep XSubI
              MAnd ->
                if isReg64 rd && regKey rd == regKey xa && imm >= 0 && imm <= 2147483647
                  then [XAndI (physE (regIndex rd)) imm]
                  else prep XAndI
              MOr -> prep XOrI
              MXor -> prep XXorI
   in case (place env a, place env d) of
        (Stack offA, Register pd) ->
          let rd = view d pd
              full = physR (regIndex pd)
           in XLoad 64 full rsp offA : emitOp rd rd
        _ -> case reloadGP env 0 a of
          Reload xa ca -> case place env d of
            Register pd -> L.append ca (emitOp (view d pd) xa)
            Stack off ->
              let tmp = scratchGP d 0
               in L.append ca (L.append (emitOp tmp xa) [XStore 64 r10 rsp off])

lowerShiftImm :: Env -> ShiftOp -> X64Reg -> X64Reg -> Int -> [X64Inst]
lowerShiftImm env op d a n =
  let opI = case op of
        MShl -> XShlI
        MShr -> XShrI
        MSar -> XSarI
   in case (place env a, place env d) of
        (Stack offA, Register pd) ->
          let rd = view d pd
              full = physR (regIndex pd)
           in [XLoad 64 full rsp offA, opI rd n]
        _ -> case reloadGP env 0 a of
          Reload xa ca -> case place env d of
            Register pd ->
              let rd = view d pd
               in if regKey rd == regKey xa
                    then L.append ca [opI rd n]
                    else case op of
                      MShl ->
                        if n == 1 && isReg64 rd && regIndex xa /= 4
                          then L.append ca [XLeaIdx rd xa xa 1 0]
                          else L.append ca [XMov rd xa, opI rd n]
                      _ -> L.append ca [XMov rd xa, opI rd n]
            Stack off ->
              let tmp = scratchGP d 0
                  prep = if regKey xa == regKey tmp then [] else [XMov tmp xa]
               in L.append ca (L.append prep [opI tmp n, XStore 64 r10 rsp off])

-- Variable shift explicitly clobbers RCX. Shift directly in the destination
-- register whenever it is not RCX and does not alias `amt`; otherwise stage
-- the shifted value through R10/E10 before loading RCX/ECX.
lowerShiftVar :: Env -> ShiftOp -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerShiftVar env op d a amt =
  let opCL = case op of
        MShl -> XShlCL
        MShr -> XShrCL
        MSar -> XSarCL
      cntReg = if word32 d then E 1 else R 1
      loadAmt = case place env amt of
        Register pb ->
          let rb = view amt pb
           in if regKey rb == 1 then [] else [XMov cntReg rb]
        Stack off -> [XLoad 64 rcx rsp off]
      viaScratch =
        let tmp = scratchGP d 0
            loadVal = case place env a of
              Register pa -> [XMov tmp (view a pa)]
              Stack off -> [XLoad 64 r10 rsp off]
         in L.concat [loadVal, loadAmt, [opCL tmp], storeGP env d tmp]
   in case place env d of
        Register pd ->
          let dn = regIndex pd
              rd = view d pd
              amtAliasesDst = case place env amt of
                Register pb -> regIndex pb == dn
                Stack _ -> False
           in if dn /= 1 && L.not amtAliasesDst
                then
                  let loadVal = case place env a of
                        Register pa ->
                          let ra = view a pa
                           in if regKey ra == dn then [] else [XMov rd ra]
                        Stack off -> [XLoad 64 (physR dn) rsp off]
                   in L.concat [loadVal, loadAmt, [opCL rd]]
                else viaScratch
        Stack _ -> viaScratch

-- Signed division, remainder and high multiply clobber RAX and RDX.
-- Load divisor into R11/E11 first so even a divisor in RAX or RDX is safe.
lowerDivRem :: Env -> DivOp -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerDivRem env op d a b =
  let w32 = word32 d
      divisor = if w32 then E 11 else r11
      dividend = if w32 then E 0 else rax
      resReg = case op of
        MDivQuot -> if w32 then E 0 else rax
        MDivRem -> if w32 then E 2 else rdx
        MDivSMulH -> rdx
      loadB = case place env b of
        Register pb -> [XMov divisor (view b pb)]
        Stack off -> [XLoad 64 r11 rsp off]
      loadA = case place env a of
        Register pa ->
          let ra = view a pa
           in if regKey ra == 0 then [] else [XMov dividend ra]
        Stack off -> [XLoad 64 rax rsp off]
      signExt = if w32 then XCdq else XCqo
      operation = case op of
        MDivSMulH -> [XImul1 divisor]
        _ -> [signExt, XIdiv divisor]
   in L.concat [loadB, loadA, operation, storeGP env d resReg]

-- Signed overflow arithmetic: emit pure RFLAGS-producing add/sub/imul
-- (never XLea, never negate MOSub -2^31) and preserve OF across any
-- register-to-register move or stack store.
emitOverflowArith :: Env -> OverflowOp -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
emitOverflowArith env op d a b =
  let opRR = case op of
        MOAdd -> XAdd
        MOSub -> XSub
        MOMul -> XImul
      commutative = case op of
        MOSub -> False
        _ -> True
   in case reloadGP env 0 a of
        Reload xa ca -> case reloadGP env 1 b of
          Reload xb cb ->
            let prefix = L.append ca cb
             in case place env d of
                  Register pd ->
                    let rd = view d pd
                     in if regKey rd == regKey xa
                          then L.append prefix [opRR rd xb]
                          else
                            if commutative && regKey rd == regKey xb
                              then L.append prefix [opRR rd xa]
                              else
                                if regKey rd == regKey xb
                                  then
                                    let prep = if regKey xa == 10 then [] else [XMov r10 xa]
                                     in L.append prefix (L.append prep [opRR r10 xb, XMov rd r10])
                                  else L.append prefix [XMov rd xa, opRR rd xb]
                  Stack off ->
                    let prep = if regKey xa == 10 then [] else [XMov r10 xa]
                     in L.append prefix (L.append prep [opRR r10 xb, XStore 64 r10 rsp off])

emitOverflowImmArith :: Env -> OverflowOp -> X64Reg -> X64Reg -> Int -> [X64Inst]
emitOverflowImmArith env op d a imm =
  case (place env a, place env d) of
    (Stack offA, Register pd) ->
      let rd = view d pd
          full = physR (regIndex pd)
          opInst = case op of
            MOMul -> XImulI rd rd imm
            MOAdd -> XAddI rd imm
            MOSub -> XSubI rd imm
       in [XLoad 64 full rsp offA, opInst]
    _ -> case reloadGP env 0 a of
      Reload xa ca -> case place env d of
        Register pd ->
          let rd = view d pd
           in case op of
                MOMul -> L.append ca [XImulI rd xa imm]
                MOAdd ->
                  let prep = if regKey rd == regKey xa then [] else [XMov rd xa]
                   in L.append ca (L.append prep [XAddI rd imm])
                MOSub ->
                  let prep = if regKey rd == regKey xa then [] else [XMov rd xa]
                   in L.append ca (L.append prep [XSubI rd imm])
        Stack off -> case op of
          MOMul -> L.append ca [XImulI r10 xa imm, XStore 64 r10 rsp off]
          MOAdd ->
            let prep = if regKey xa == 10 then [] else [XMov r10 xa]
             in L.append ca (L.append prep [XAddI r10 imm, XStore 64 r10 rsp off])
          MOSub ->
            let prep = if regKey xa == 10 then [] else [XMov r10 xa]
             in L.append ca (L.append prep [XSubI r10 imm, XStore 64 r10 rsp off])

extractOverflowFlag :: Env -> X64Reg -> [X64Inst]
extractOverflowFlag env f = case place env f of
  Register pf ->
    let ef = E (regIndex pf)
     in [XSetCC CO ef, XMovZX8 ef ef]
  Stack off -> [XSetCC CO (E 11), XMovZX8 (E 11) (E 11), XStore 64 r11 rsp off]

lowerOverflow :: Env -> OverflowOp -> X64Reg -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerOverflow env op d f a b =
  L.append (emitOverflowArith env op d a b) (extractOverflowFlag env f)

lowerOverflowImm :: Env -> OverflowOp -> X64Reg -> X64Reg -> X64Reg -> Int -> [X64Inst]
lowerOverflowImm env op d f a imm =
  L.append (emitOverflowImmArith env op d a imm) (extractOverflowFlag env f)

lowerBranchOverflow :: Env -> OverflowOp -> X64Reg -> X64Reg -> X64Reg -> Int -> Int -> [X64Inst]
lowerBranchOverflow env op d a b yes no =
  L.append (emitOverflowArith env op d a b) [XJcc CO yes, XJmp no]

lowerBranchOverflowImm :: Env -> OverflowOp -> X64Reg -> X64Reg -> Int -> Int -> Int -> [X64Inst]
lowerBranchOverflowImm env op d a imm yes no =
  L.append (emitOverflowImmArith env op d a imm) [XJcc CO yes, XJmp no]

-- 3-address SSE2 binary op using scratchFP cc (XMM15 on SysV64, XMM5 on Win64).
lowerFAlu :: Env -> FAluOp -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerFAlu env@(Env cc _ _ _) op d a b =
  let fpScratch = scratchFP cc
      (opRR, opRM, comm) = case op of
        MFAdd -> (XAddSD, XAddSDM, True)
        MFSub -> (XSubSD, XSubSDM, False)
        MFMul -> (XMulSD, XMulSDM, True)
        MFDiv -> (XDivSD, XDivSDM, False)
   in case place env d of
        Register rd -> case (place env a, place env b) of
          (Register ra, Register rb) ->
            if regKey rd == regKey ra
              then [opRR rd rb]
              else
                if comm && regKey rd == regKey rb
                  then [opRR rd ra]
                  else
                    if regKey rd == regKey rb
                      then [XMovSD fpScratch ra, opRR fpScratch rb, XMovSD rd fpScratch]
                      else [XMovSD rd ra, opRR rd rb]
          (Register ra, Stack offB) ->
            if regKey rd == regKey ra
              then [opRM rd rsp offB]
              else [XMovSD rd ra, opRM rd rsp offB]
          (Stack offA, Register rb) ->
            if comm && regKey rd == regKey rb
              then [opRM rd rsp offA]
              else
                if regKey rd == regKey rb
                  then [XLoad 64 fpScratch rsp offA, opRR fpScratch rb, XMovSD rd fpScratch]
                  else [XLoad 64 rd rsp offA, opRR rd rb]
          (Stack offA, Stack offB) -> [XLoad 64 rd rsp offA, opRM rd rsp offB]
        Stack offD ->
          let loadA = case place env a of
                Register ra -> [XMovSD fpScratch ra]
                Stack offA -> [XLoad 64 fpScratch rsp offA]
              applyB = case place env b of
                Register rb -> [opRR fpScratch rb]
                Stack offB -> [opRM fpScratch rsp offB]
           in L.concat [loadA, applyB, [XStore 64 fpScratch rsp offD]]

lowerUnary :: Env -> UnaryOp -> X64Reg -> X64Reg -> [X64Inst]
lowerUnary env@(Env cc _ _ _) op d a =
  let fpScratch = scratchFP cc
   in case op of
        MClz ->
          let w = if word32 d then 32 else 64
              t0 = scratchGP d 0
              t1 = scratchGP d 1
           in case reloadGP env 0 a of
                Reload xa ca ->
                  L.concat
                    [ ca,
                      [XMovImm32 (E 11) (2 * w - 1), XBsr t0 xa, XCmov CE t0 t1, XXorI t0 (w - 1)],
                      storeGP env d t0
                    ]
        MCtz ->
          let w = if word32 d then 32 else 64
              t0 = scratchGP d 0
              t1 = scratchGP d 1
           in case reloadGP env 0 a of
                Reload xa ca ->
                  L.concat
                    [ ca,
                      [XMovImm32 (E 11) w, XBsf t0 xa, XCmov CE t0 t1],
                      storeGP env d t0
                    ]
        MByteSwap -> case reloadGP env 0 a of
          Reload xa ca ->
            let target = case place env d of
                  Register pd -> view d pd
                  Stack _ -> scratchGP d 0
                copy = if regKey target == regKey xa then [] else [XMov target xa]
             in L.concat [ca, copy, [XBswap target], storeGP env d target]
        MPopCount -> case reloadGP env 0 a of
          Reload xa ca ->
            let t0 = scratchGP d 0
             in case place env d of
                  Register pd -> L.append ca [XPopcnt (view d pd) xa]
                  Stack off -> L.append ca [XPopcnt t0 xa, XStore 64 r10 rsp off]
        MSIToFP -> case reloadGP env 0 a of
          Reload xa ca -> case place env d of
            Register rd -> L.append ca [XCvtsi2sd rd xa]
            Stack off -> L.append ca [XCvtsi2sd fpScratch xa, XStore 64 fpScratch rsp off]
        MFSqrt ->
          let (loadA, xa) = case place env a of
                Register ra -> ([], ra)
                Stack offA -> ([XLoad 64 fpScratch rsp offA], fpScratch)
           in case place env d of
                Register rd -> L.append loadA [XSqrtSD rd xa]
                Stack offD -> L.append loadA [XSqrtSD fpScratch xa, XStore 64 fpScratch rsp offD]
        MBitcastGPToFP -> case reloadGP env 0 a of
          Reload xa ca -> case place env d of
            Register rd -> L.append ca [XMovqToXmm rd xa]
            Stack off -> L.append ca [XStore 64 xa rsp off]
        MBitcastFPToGP ->
          let (loadA, xa) = case place env a of
                Register ra -> ([], ra)
                Stack offA -> ([XLoad 64 fpScratch rsp offA], fpScratch)
           in case place env d of
                Register rd -> L.append loadA [XMovqFromXmm rd xa]
                Stack offD -> L.append loadA [XMovqFromXmm r10 xa, XStore 64 r10 rsp offD]
        MZExt8 -> case reloadGP env 0 a of
          Reload xa ca ->
            let t0 = scratchGP d 0
             in case place env d of
                  Register pd -> L.append ca [XMovZX8 (view d pd) xa]
                  Stack off -> L.append ca [XMovZX8 t0 xa, XStore 64 r10 rsp off]
        MZExt16 -> case reloadGP env 0 a of
          Reload xa ca ->
            let t0 = scratchGP d 0
             in case place env d of
                  Register pd -> L.append ca [XMovZX16 (view d pd) xa]
                  Stack off -> L.append ca [XMovZX16 t0 xa, XStore 64 r10 rsp off]
        MZExt32 -> case reloadGP env 0 a of
          Reload xa ca -> case place env d of
            Register (R dn) -> L.append ca [XMov (E dn) xa]
            Register _ -> ca
            Stack off -> L.append ca [XMov (E 10) xa, XStore 64 r10 rsp off]
        MSExt8 -> case reloadGP env 0 a of
          Reload xa ca ->
            let t0 = scratchGP d 0
             in case place env d of
                  Register pd -> L.append ca [XMovSX8 (view d pd) xa]
                  Stack off -> L.append ca [XMovSX8 t0 xa, XStore 64 r10 rsp off]
        MSExt16 -> case reloadGP env 0 a of
          Reload xa ca ->
            let t0 = scratchGP d 0
             in case place env d of
                  Register pd -> L.append ca [XMovSX16 (view d pd) xa]
                  Stack off -> L.append ca [XMovSX16 t0 xa, XStore 64 r10 rsp off]
        MSExt32 -> case reloadGP env 0 a of
          Reload xa ca -> case place env d of
            Register pd -> L.append ca [XMovSXD pd xa]
            Stack off -> L.append ca [XMovSXD r10 xa, XStore 64 r10 rsp off]
        MTrunc8 -> case reloadGP env 0 a of
          Reload xa ca ->
            let ea = E (regIndex xa)
             in case place env d of
                  Register pd -> L.append ca [XMovZX8 (view d pd) ea]
                  Stack off -> L.append ca [XMovZX8 (E 10) ea, XStore 64 r10 rsp off]
        MTrunc16 -> case reloadGP env 0 a of
          Reload xa ca ->
            let ea = E (regIndex xa)
             in case place env d of
                  Register pd -> L.append ca [XMovZX16 (view d pd) ea]
                  Stack off -> L.append ca [XMovZX16 (E 10) ea, XStore 64 r10 rsp off]
        MTrunc32 -> case reloadGP env 0 a of
          Reload xa ca ->
            let ea = E (regIndex xa)
             in case place env d of
                  Register pd -> L.append ca [XMov (view d pd) ea]
                  Stack off -> L.append ca [XMov (E 10) ea, XStore 64 r10 rsp off]

lowerICmp :: Env -> Cond -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerICmp env cond d a b =
  case lowerCmpPair env cond a b of
    (cond', cmpOps) -> case place env d of
      Register pd ->
        let ed = E (regIndex pd)
         in L.append cmpOps [XSetCC cond' ed, XMovZX8 ed ed]
      Stack off ->
        L.append cmpOps [XSetCC cond' (E 10), XMovZX8 (E 10) (E 10), XStore 64 r10 rsp off]

lowerICmpImm :: Env -> Cond -> X64Reg -> X64Reg -> Int -> [X64Inst]
lowerICmpImm env cond d a imm =
  case reloadGP env 0 a of
    Reload xa ca -> case place env d of
      Register pd ->
        let ed = E (regIndex pd)
         in L.concat [ca, [cmpImm xa imm, XSetCC cond ed, XMovZX8 ed ed]]
      Stack off ->
        L.concat [ca, [cmpImm xa imm, XSetCC cond (E 10), XMovZX8 (E 10) (E 10), XStore 64 r10 rsp off]]

-- UCOMISD sets ZF, PF and CF on unordered inputs. Reversing a < b
-- makes JA sufficient. Only general equality needs a second condition.
fCmpFlags :: Env -> Bool -> X64Reg -> X64Reg -> (Cond, [X64Inst])
fCmpFlags env@(Env cc _ _ _) isEq a b =
  let (lhs, rhs) = if isEq then (place env a, place env b) else (place env b, place env a)
      (loadL, xl) = case lhs of
        Register rl -> ([], rl)
        Stack off -> let tmp = scratchFP cc in ([XLoad 64 tmp rsp off], tmp)
      self = same lhs rhs
      cmp =
        if self
          then XUcomisd xl xl
          else case rhs of
            Register rr -> XUcomisd xl rr
            Stack off -> XUcomisdM xl rsp off
   in (if isEq then if self then CNP else CE else CA, L.append loadL [cmp])

lowerFCmp :: Env -> Bool -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerFCmp env isEq d a b =
  let (ed, store) = case place env d of
        Register pd -> (E (regIndex pd), [])
        Stack off -> (E 10, [XStore 64 r10 rsp off])
      tmp = if regIndex ed == 11 then E 10 else E 11
   in case fCmpFlags env isEq a b of
        (cond, cmp) ->
          let ordered = case cond of
                CE -> [XSetCC CNP tmp, XAnd ed tmp]
                _ -> []
           in L.concat [cmp, [XSetCC cond ed], ordered, [XMovZX8 ed ed], store]

-- Branchless conditional select for both GP and FP (using pure SSE2 + R10/R11).
-- MOV / MOVQ / XLoad / CMOV all preserve RFLAGS from testOps.
-- Selects `a` when `cond` holds, `b` when `Layout.inverse cond` holds.
lowerSelectBody :: Env -> Cond -> [X64Inst] -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerSelectBody env cond testOps d a b =
  let inv = Layout.inverse cond
   in if floating d
        then
          let loadA = case place env a of
                Register ra -> [XMovqFromXmm r10 ra]
                Stack offA -> [XLoad 64 r10 rsp offA]
              loadB = case place env b of
                Register rb -> [XMovqFromXmm r11 rb]
                Stack offB -> [XLoad 64 r11 rsp offB]
              finish = case place env d of
                Register rd -> [XMovqToXmm rd r10]
                Stack offD -> [XStore 64 r10 rsp offD]
           in L.concat [testOps, loadA, loadB, [XCmov inv r10 r11], finish]
        else case place env d of
          Register pd ->
            let rd = view d pd
                (cb, xb) = case place env b of
                  Register pb -> ([], view b pb)
                  Stack offB -> ([XLoad 64 r11 rsp offB], scratchGP d 1)
             in case place env a of
                  Register pa ->
                    let xa = view a pa
                     in if regKey rd == regKey xa
                          then
                            if regKey rd == regKey xb
                              then []
                              else L.concat [testOps, cb, [XCmov inv rd xb]]
                          else
                            if regKey rd == regKey xb
                              then L.concat [testOps, [XCmov cond rd xa]]
                              else L.concat [testOps, cb, [XMov rd xa, XCmov inv rd xb]]
                  Stack offA ->
                    if regKey rd == regKey xb
                      then L.concat [testOps, [XLoad 64 r10 rsp offA, XCmov cond rd (scratchGP d 0)]]
                      else L.concat [testOps, cb, [XLoad 64 (physR (regIndex pd)) rsp offA, XCmov inv rd xb]]
          Stack offD ->
            let t0 = scratchGP d 0
                t1 = scratchGP d 1
                loadA = case place env a of
                  Register pa -> [XMov t0 (view a pa)]
                  Stack offA -> [XLoad 64 r10 rsp offA]
                loadB = case place env b of
                  Register pb -> [XMov t1 (view b pb)]
                  Stack offB -> [XLoad 64 r11 rsp offB]
             in L.concat [testOps, loadA, loadB, [XCmov inv t0 t1, XStore 64 r10 rsp offD]]

lowerSelect :: Env -> X64Reg -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerSelect env d p a b =
  let testP = case reloadGP env 0 p of
        Reload xp cp -> L.append cp [XTest xp xp]
   in lowerSelectBody env CNE testP d a b

lowerSelectCmp :: Env -> Cond -> X64Reg -> X64Reg -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerSelectCmp env cond d ca cb a b =
  case lowerCmpPair env cond ca cb of
    (cond', cmpOps) -> lowerSelectBody env cond' cmpOps d a b

lowerSelectCmpImm :: Env -> Cond -> X64Reg -> X64Reg -> Int -> X64Reg -> X64Reg -> [X64Inst]
lowerSelectCmpImm env cond d ca imm a b =
  case reloadGP env 0 ca of
    Reload xa c -> lowerSelectBody env cond (L.append c [cmpImm xa imm]) d a b

lowerSelectTestImm :: Env -> Cond -> X64Reg -> X64Reg -> Int -> X64Reg -> X64Reg -> [X64Inst]
lowerSelectTestImm env cond d ca imm a b =
  case reloadGP env 0 ca of
    Reload xa c -> lowerSelectBody env cond (L.append c [XTestI xa imm]) d a b

lowerLoad :: Env -> Int -> X64Reg -> X64Reg -> Int -> [X64Inst]
lowerLoad env@(Env cc _ _ _) w d base disp =
  let fpScratch = scratchFP cc
   in case reloadGP env 0 base of
        Reload xb cb ->
          if floating d
            then case place env d of
              Register rd -> L.append cb [XLoad 64 rd xb disp]
              Stack off -> L.append cb [XLoad 64 fpScratch xb disp, XStore 64 fpScratch rsp off]
            else case place env d of
              Register pd ->
                let rd = if w < 64 then physE (regIndex pd) else view d pd
                 in L.append cb [XLoad w rd xb disp]
              Stack off ->
                let tmp = if w < 64 then E 11 else r11
                 in L.append cb [XLoad w tmp xb disp, XStore 64 r11 rsp off]

lowerStore :: Env -> Int -> X64Reg -> X64Reg -> Int -> [X64Inst]
lowerStore env@(Env cc _ _ _) w val base disp =
  let fpScratch = scratchFP cc
   in case reloadGP env 1 base of
        Reload xb cb ->
          if floating val
            then case place env val of
              Register rv -> L.append cb [XStore 64 rv xb disp]
              Stack off -> L.append cb [XLoad 64 fpScratch rsp off, XStore 64 fpScratch xb disp]
            else case reloadGP env 0 val of
              Reload xv cv -> L.concat [cv, cb, [XStore w xv xb disp]]

-- Inline nursery bump reservation matching runtime/mlf_runtime.h MlfNurseryFast:
--   +0: cursor, +8: limit, +16: block_start, +24: start_bits
-- Explicitly clobbers RCX (for variable shift `shl r11, cl`), plus R10/R11 scratch.
-- Alloc guarantees `d` is never assigned to RCX.
-- Capacity is checked before reading block_start; for multi-bit masks the
-- bitmap-word boundary check strictly precedes cursor publication so failures
-- leave cursor, bitmap, and heap untouched (atomic under MLF_GC_VERIFY=2).
-- Precondition: `lea + cmp + ja` assumes `mlf_nursery_fast` is either all-zero
-- `{0, 0}` or canonical 16-byte aligned user-space addresses inside the active
-- block (`bytes <= 480`, non-wrapping). Unlike `Helpers.guardedBumpCheck`, this
-- fast path does not defend against forged cursors near `UINT64_MAX`.
lowerBump :: Env -> X64Reg -> Int -> Int -> Int -> Int -> Either String [X64Inst]
lowerBump env d bytes maskBits yes no =
  if L.not (validBump bytes maskBits && yes /= no)
    then Left "invalid nursery bump"
    else
      let bitmapTail =
            [ XMovImm32 (E 11) maskBits,
              XShlCL r11,
              XShrI rcx 6,
              XLoad 64 r10 r10 24,
              XOrMRIdx r10 rcx 8 0 r11,
              XJmp yes
            ]
          boundaryCheck =
            if maskBits == 1
              then []
              else
                [ XMov r11 rcx,
                  XAndI r11 63,
                  XCmpI r11 (countLeadingZerosInt maskBits),
                  XJcc CA no
                ]
       in case place env d of
            Register raw ->
              Right
                ( L.concat
                    [ [ XLeaSym r10 "mlf_nursery_fast",
                        XLoad 64 raw r10 0,
                        XLea r11 raw bytes,
                        XCmpRM r11 r10 8,
                        XJcc CA no
                      ],
                      if maskBits == 1
                        then
                          [ XStore 64 r11 r10 0,
                            XMov rcx raw,
                            XSubRM rcx r10 16,
                            XShrI rcx 4
                          ]
                        else
                          L.concat
                            [ [ XMov rcx raw,
                                XSubRM rcx r10 16,
                                XShrI rcx 4
                              ],
                              boundaryCheck,
                              [ XLea r11 raw bytes,
                                XStore 64 r11 r10 0
                              ]
                            ],
                      bitmapTail
                    ]
                )
            Stack off ->
              Right
                ( L.concat
                    [ [ XLeaSym r10 "mlf_nursery_fast",
                        XLoad 64 rcx r10 0,
                        XLea r11 rcx bytes,
                        XCmpRM r11 r10 8,
                        XJcc CA no,
                        XStore 64 rcx rsp off
                      ],
                      if maskBits == 1
                        then
                          [ XStore 64 r11 r10 0,
                            XSubRM rcx r10 16,
                            XShrI rcx 4
                          ]
                        else
                          L.concat
                            [ [ XSubRM rcx r10 16,
                                XShrI rcx 4
                              ],
                              boundaryCheck,
                              [ XLoad 64 r11 rsp off,
                                XAddI r11 bytes,
                                XStore 64 r11 r10 0
                              ]
                            ],
                      bitmapTail
                    ]
                )

lowerInst :: Env -> MachineInst -> Either String [X64Inst]
lowerInst env@(Env _ _ frame _) inst = case inst of
  Native i -> case i of
    XJmp _ -> Right [i]
    XUd2 -> Right [i]
    XNop -> Right [i]
    XMov d a -> Right (copyGroup env [(d, Reg a)])
    XMovSD d a -> Right (copyGroup env [(d, Reg a)])
    _ -> Left "unexpected physical-only instruction before register allocation"
  Constant d bits -> case place env d of
    Register p -> Right (constant (view d p) bits)
    Stack off -> Right (storeSlot off (Number bits))
  Address d name -> case place env d of
    Register p -> Right [XLeaSym p name]
    Stack off -> Right [XLeaSym r10 name, XStore 64 r10 rsp off]
  Alu op d a b -> Right (lowerAlu env op d a b)
  AluImm op d a imm -> Right (lowerAluImm env op d a imm)
  ShiftImm op d a n -> Right (lowerShiftImm env op d a n)
  ShiftVar op d a b -> Right (lowerShiftVar env op d a b)
  DivRem op d a b -> Right (lowerDivRem env op d a b)
  Overflow op d f a b -> Right (lowerOverflow env op d f a b)
  OverflowImm op d f a imm -> Right (lowerOverflowImm env op d f a imm)
  FAlu op d a b -> Right (lowerFAlu env op d a b)
  Unary op d a -> Right (lowerUnary env op d a)
  ICmp cond d a b -> Right (lowerICmp env cond d a b)
  ICmpImm cond d a imm -> Right (lowerICmpImm env cond d a imm)
  FCmp isEq d a b -> Right (lowerFCmp env isEq d a b)
  SelectVal d p a b -> Right (lowerSelect env d p a b)
  SelectCmp cond d ca cb a b -> Right (lowerSelectCmp env cond d ca cb a b)
  SelectCmpImm cond d ca imm a b -> Right (lowerSelectCmpImm env cond d ca imm a b)
  SelectTestImm cond d ca imm a b -> Right (lowerSelectTestImm env cond d ca imm a b)
  Load w d base disp -> Right (lowerLoad env w d base disp)
  Store w val base disp -> Right (lowerStore env w val base disp)
  StoreImm w base disp imm -> case reloadGP env 0 base of
    Reload xb cb -> Right (L.append cb [XStoreImm w xb disp imm])
  BranchNZ p yes no -> case reloadGP env 0 p of
    Reload xp cp -> Right (L.append cp [XTest xp xp, XJcc CNE yes, XJmp no])
  BranchOverflow op d a b yes no -> Right (lowerBranchOverflow env op d a b yes no)
  BranchOverflowImm op d a imm yes no -> Right (lowerBranchOverflowImm env op d a imm yes no)
  BranchFCmp eq a b yes no -> case fCmpFlags env eq a b of
    (CE, cmp) -> Right (L.append cmp [XJcc CP no, XJcc CE yes, XJmp no])
    (cond, cmp) -> Right (L.append cmp [XJcc cond yes, XJmp no])
  BranchCmp cond a b yes no -> case lowerCmpPair env cond a b of
    (cond', cmpOps) -> Right (L.append cmpOps [XJcc cond' yes, XJmp no])
  BranchCmpImm cond a imm yes no -> case reloadGP env 0 a of
    Reload xa ca -> Right (L.append ca [cmpImm xa imm, XJcc cond yes, XJmp no])
  BranchTestImm cond a imm yes no -> case reloadGP env 0 a of
    Reload xa ca -> Right (L.append ca [XTestI xa imm, XJcc cond yes, XJmp no])
  JumpIfEq a b target -> case lowerCmpPair env CE a b of
    (cond', cmpOps) -> Right (L.append cmpOps [XJcc cond' target])
  JumpIfEqImm a imm target -> case reloadGP env 0 a of
    Reload xa ca -> Right (L.append ca [cmpImm xa imm, XJcc CE target])
  Bump d bytes maskBits yes no -> lowerBump env d bytes maskBits yes no
  FrameIndex d _ _ -> case virtualId d of
    Nothing -> Left "invalid frame index"
    Just v -> case frameOffset frame v of
      Nothing -> Left "unbound frame index"
      Just off -> case place env d of
        Register p -> Right [XLea p rsp off]
        Stack slot -> Right [XLea r10 rsp off, XStore 64 r10 rsp slot]
  Parallel moves -> Right (copyGroup env moves)
  Call results target args -> case env of
    Env cc _ _ _ ->
      if Verify.hasEntryCallFrame cc frame
        then Right (invoke env False target args results)
        else Left "non-deferred call requires an entry call frame"
  Tail target args -> case env of
    Env cc _ _ _ ->
      if canTail frame args || Verify.hasEntryCallFrame cc frame
        then Right (invoke env True target args [])
        else Left "non-deferred demoted tail call requires an entry call frame"
  Return args -> Right (L.append (sendReturns env args) (L.append (epilogue frame) [XRet]))

-- Direct reverse-accumulator fast path for hot register-resident
-- MachineInsts avoids allocating temporary `[X64Inst]` lists and `Right` boxes.
emitInst :: Env -> [X64Inst] -> MachineInst -> Either String [X64Inst]
emitInst env acc inst =
  let fallback = case lowerInst env inst of
        Left err -> Left err
        Right code ->
          let next = L.foldlStrict (\xs x -> x : xs) acc code
           in seq next (Right next)
   in case inst of
        Native i -> case i of
          XJmp _ -> Right (i : acc)
          XUd2 -> Right (i : acc)
          XNop -> Right (i : acc)
          _ -> fallback
        Address d name -> case place env d of
          Register p -> Right (XLeaSym p name : acc)
          Stack off -> Right (XStore 64 r10 rsp off : XLeaSym r10 name : acc)
        Load w d base disp -> case place env base of
          Register pb ->
            let xb = view base pb
             in if floating d
                  then case place env d of
                    Register rd -> Right (XLoad 64 rd xb disp : acc)
                    _ -> fallback
                  else case place env d of
                    Register pd ->
                      let rd = if w < 64 then physE (regIndex pd) else view d pd
                       in Right (XLoad w rd xb disp : acc)
                    _ -> fallback
          _ -> fallback
        Store w val base disp -> case place env base of
          Register pb ->
            let xb = view base pb
             in if floating val
                  then case place env val of
                    Register rv -> Right (XStore 64 rv xb disp : acc)
                    _ -> fallback
                  else case place env val of
                    Register pv -> Right (XStore w (view val pv) xb disp : acc)
                    _ -> fallback
          _ -> fallback
        StoreImm w base disp imm -> case place env base of
          Register pb -> Right (XStoreImm w (view base pb) disp imm : acc)
          _ -> fallback
        BranchNZ p yes no -> case place env p of
          Register pp ->
            let xp = view p pp
             in Right (XJmp no : XJcc CNE yes : XTest xp xp : acc)
          _ -> fallback
        BranchCmp cond a b yes no -> case place env a of
          Register pa -> case place env b of
            Register pb -> Right (XJmp no : XJcc cond yes : XCmp (view a pa) (view b pb) : acc)
            _ -> fallback
          _ -> fallback
        BranchCmpImm cond a imm yes no -> case place env a of
          Register pa -> Right (XJmp no : XJcc cond yes : cmpImm (view a pa) imm : acc)
          _ -> fallback
        BranchTestImm cond a imm yes no -> case place env a of
          Register pa -> Right (XJmp no : XJcc cond yes : XTestI (view a pa) imm : acc)
          _ -> fallback
        JumpIfEq a b target -> case place env a of
          Register pa -> case place env b of
            Register pb -> Right (XJcc CE target : XCmp (view a pa) (view b pb) : acc)
            _ -> fallback
          _ -> fallback
        JumpIfEqImm a imm target -> case place env a of
          Register pa -> Right (XJcc CE target : cmpImm (view a pa) imm : acc)
          _ -> fallback
        AluImm op d a imm -> case place env a of
          Register pa -> case place env d of
            Register pd ->
              let xa = view a pa
                  rd = view d pd
                  same = regKey rd == regKey xa
                  emitI opI = if same then Right (opI rd imm : acc) else Right (opI rd imm : XMov rd xa : acc)
               in case op of
                    MAdd ->
                      if isReg64 rd && L.not same
                        then Right (XLea rd xa imm : acc)
                        else emitI XAddI
                    MMul -> Right (XImulI rd xa imm : acc)
                    MSub ->
                      if isReg64 rd && L.not same && fitsImm32 (0 - imm)
                        then Right (XLea rd xa (0 - imm) : acc)
                        else emitI XSubI
                    MAnd ->
                      if isReg64 rd && same && imm >= 0 && imm <= 2147483647
                        then Right (XAndI (physE (regIndex rd)) imm : acc)
                        else emitI XAndI
                    MOr -> emitI XOrI
                    MXor -> emitI XXorI
            _ -> fallback
          _ -> fallback
        ShiftImm op d a n -> case place env a of
          Register pa -> case place env d of
            Register pd ->
              let xa = view a pa
                  rd = view d pd
                  opI = case op of
                    MShl -> XShlI
                    MShr -> XShrI
                    MSar -> XSarI
               in if regKey rd == regKey xa
                    then Right (opI rd n : acc)
                    else case op of
                      MShl ->
                        if n == 1 && isReg64 rd && regIndex xa /= 4
                          then Right (XLeaIdx rd xa xa 1 0 : acc)
                          else Right (opI rd n : XMov rd xa : acc)
                      _ -> Right (opI rd n : XMov rd xa : acc)
            _ -> fallback
          _ -> fallback
        _ -> fallback

-- Fuse single-use comparison / bit-mask tests directly into conditional branches.
sole :: Ranges -> X64Reg -> X64Reg -> Bool
sole (Ranges intervals _) d a = case virtualId d of
  Nothing -> False
  Just n -> case virtualId a of
    Nothing -> False
    Just m ->
      n
        == m
        && ( case lookupReg n intervals of
               Just (Interval _ _ _ count _) -> count == 1
               Nothing -> False
           )

zeroCond :: Cond -> Bool
zeroCond c = case c of
  CE -> True
  CNE -> True
  _ -> False

-- A single copy immediately following a producer can target the copy's
-- destination directly. Explicitly excludes Bump, ShiftVar, FrameIndex
-- (whose original id is keyed in Frame's stack-object map), Overflow*,
-- BranchOverflow*, multi-result Call, and deferred Calls (whose transient
-- epilogue pops could clobber a redirected destination).
redirect :: Ranges -> Bool -> MachineInst -> X64Reg -> X64Reg -> Maybe MachineInst
redirect live hasDeferred inst dst src =
  let replace d op =
        if sole live d src && floating d == floating dst && word32 d == word32 dst
          then Just op
          else Nothing
   in case inst of
        Native i -> case i of
          XMov d a -> replace d (Native (XMov dst a))
          XMovSD d a -> replace d (Native (XMovSD dst a))
          _ -> Nothing
        Constant d n -> replace d (Constant dst n)
        Address d s -> replace d (Address dst s)
        Alu op d a b -> replace d (Alu op dst a b)
        AluImm op d a imm -> replace d (AluImm op dst a imm)
        ShiftImm op d a n -> replace d (ShiftImm op dst a n)
        DivRem op d a b -> replace d (DivRem op dst a b)
        FAlu op d a b -> replace d (FAlu op dst a b)
        Unary op d a -> replace d (Unary op dst a)
        ICmp cond d a b -> replace d (ICmp cond dst a b)
        ICmpImm cond d a imm -> replace d (ICmpImm cond dst a imm)
        FCmp isEq d a b -> replace d (FCmp isEq dst a b)
        SelectVal d p a b -> replace d (SelectVal dst p a b)
        SelectCmp cond d ca cb a b -> replace d (SelectCmp cond dst ca cb a b)
        SelectCmpImm cond d ca imm a b -> replace d (SelectCmpImm cond dst ca imm a b)
        SelectTestImm cond d ca imm a b -> replace d (SelectTestImm cond dst ca imm a b)
        Load w d base disp -> replace d (Load w dst base disp)
        Call [(v, t)] fn args ->
          if hasDeferred
            then Nothing
            else case virtualId dst of
              Nothing -> Nothing
              Just n -> replace (virtual t v) (Call [(n, t)] fn args)
        _ -> Nothing

foldTests :: Ranges -> Bool -> [MachineInst] -> [MachineInst]
foldTests live hasDeferred code = L.reverse (go [] code)
  where
    push acc x rest =
      let next = x : acc
       in seq next (go next rest)
    go acc stream = case stream of
      [] -> acc
      first : Parallel [(dst, Reg src)] : more ->
        case redirect live hasDeferred first dst src of
          Just combined -> go acc (combined : more)
          Nothing -> push acc first (Parallel [(dst, Reg src)] : more)
      AluImm MAnd m a maskBits : ICmpImm cond f m2 0 : SelectVal d p x y : more ->
        if zeroCond cond && sole live m m2 && sole live f p
          then go acc (SelectTestImm cond d a maskBits x y : more)
          else push acc (AluImm MAnd m a maskBits) (ICmpImm cond f m2 0 : SelectVal d p x y : more)
      ICmp cond f a b : SelectVal d p x y : more ->
        if sole live f p
          then go acc (SelectCmp cond d a b x y : more)
          else push acc (ICmp cond f a b) (SelectVal d p x y : more)
      ICmpImm cond f a imm : SelectVal d p x y : more ->
        if sole live f p
          then go acc (SelectCmpImm cond d a imm x y : more)
          else push acc (ICmpImm cond f a imm) (SelectVal d p x y : more)
      Load 64 h@(VInt _) base off : ShiftImm MShr s@(VInt _) h' 16 : AluImm MAnd t@(VInt _) s' mask : more ->
        if sole live h h' && sole live s s' && mask >= 0 && mask <= 65535 && fitsImm32 (off + 2)
          then
            if mask == 65535
              then go acc (Load 16 t base (off + 2) : more)
              else go acc (Load 16 t base (off + 2) : AluImm MAnd t t mask : more)
          else push acc (Load 64 h base off) (ShiftImm MShr s h' 16 : AluImm MAnd t s' mask : more)
      [Overflow op d f a b, BranchNZ p yes no] ->
        if sole live f p
          then BranchOverflow op d a b yes no : acc
          else BranchNZ p yes no : Overflow op d f a b : acc
      [OverflowImm op d f a imm, BranchNZ p yes no] ->
        if sole live f p
          then BranchOverflowImm op d a imm yes no : acc
          else BranchNZ p yes no : OverflowImm op d f a imm : acc
      [FCmp eq d a b, BranchNZ p yes no] ->
        if sole live d p
          then BranchFCmp eq a b yes no : acc
          else BranchNZ p yes no : FCmp eq d a b : acc
      [ICmp cond d a b, BranchNZ p yes no] ->
        if sole live d p
          then BranchCmp cond a b yes no : acc
          else BranchNZ p yes no : ICmp cond d a b : acc
      [ICmpImm cond d a imm, BranchNZ p yes no] ->
        if sole live d p
          then BranchCmpImm cond a imm yes no : acc
          else BranchNZ p yes no : ICmpImm cond d a imm : acc
      [AluImm MAnd m a maskBits, ICmpImm cond f m2 0, BranchNZ p yes no] ->
        if zeroCond cond && sole live m m2 && sole live f p
          then BranchTestImm cond a maskBits yes no : acc
          else BranchNZ p yes no : ICmpImm cond f m2 0 : AluImm MAnd m a maskBits : acc
      i : rest -> push acc i rest

-- Materialize Constant / Address / Load without modifying GP RFLAGS (uses
-- movl $0 instead of xorl for zero GP constants) so compare+select fusion can
-- run after Alloc without hoisting values across ICmp and raising live pressure.
emitKeepFlags :: Env -> MachineInst -> [X64Inst]
emitKeepFlags env inst = case inst of
  Constant d n -> case place env d of
    Register p ->
      if n == 0 && L.not (floating d)
        then [XMovImm32 (physE (regIndex p)) 0]
        else constant (view d p) n
    Stack off -> storeSlot off (Number n)
  Address d s -> case place env d of
    Register p -> [XLeaSym p s]
    Stack off -> [XLeaSym r10 s, XStore 64 r10 rsp off]
  Load w d base disp -> lowerLoad env w d base disp
  _ -> []

isPureSelectMat :: X64Reg -> MachineInst -> Bool
isPureSelectMat predReg inst = case inst of
  Constant d _ -> case (virtualId d, virtualId predReg) of
    (Just dv, Just pv) -> dv /= pv
    _ -> False
  Address d _ -> case (virtualId d, virtualId predReg) of
    (Just dv, Just pv) -> dv /= pv
    _ -> False
  Load _ d base _ -> case (virtualId d, virtualId base, virtualId predReg) of
    (Just dv, Just bv, Just pv) -> dv /= pv && bv /= pv
    _ -> False
  _ -> False

data FusedSelect = FusedSelect [MachineInst] !X64Reg !X64Reg !X64Reg [MachineInst]

matchFusedSelect :: Ranges -> X64Reg -> [MachineInst] -> Maybe FusedSelect
matchFusedSelect live f rest = case rest of
  m1 : SelectVal d p a b : more ->
    if isPureSelectMat f m1 && sole live f p
      then Just (FusedSelect [m1] d a b more)
      else Nothing
  m1 : m2 : SelectVal d p a b : more ->
    if isPureSelectMat f m1 && isPureSelectMat f m2 && sole live f p
      then Just (FusedSelect [m1, m2] d a b more)
      else Nothing
  _ -> Nothing

sameVirt :: X64Reg -> X64Reg -> Bool
sameVirt a b = case (virtualId a, virtualId b) of
  (Just x, Just y) -> x == y && floating a == floating b && word32 a == word32 b
  _ -> False

regInList :: Int -> [X64Reg] -> Bool
regInList target regs = case regs of
  [] -> False
  r : more -> case virtualId r of
    Just v -> if v == target then True else regInList target more
    Nothing -> regInList target more

blockReadsReg :: Int -> [MachineInst] -> Bool
blockReadsReg target insts = case insts of
  [] -> False
  inst : more ->
    if regInList target (L.fst (operands inst))
      then True
      else blockReadsReg target more

-- Conservative bounded BFS proving `regId` is never read on any path starting
-- from `startLbl`. Returns True (potentially read) if budget runs out or an
-- unknown block label is encountered.
isRegReadReachable :: IntMap MachineBlock -> Int -> Int -> Bool
isRegReadReachable blockMap startLbl regId = go 512 IS.empty [startLbl]
  where
    go budget seen todo =
      seq
        budget
        ( seq
            seen
            ( case todo of
                [] -> False
                lbl : rest ->
                  if IS.member lbl seen
                    then go budget seen rest
                    else
                      if budget <= 0
                        then True
                        else case IM.lookup lbl blockMap of
                          Nothing -> True
                          Just (MachineBlock _ body succs) ->
                            if blockReadsReg regId body
                              then True
                              else
                                let seen1 = IS.insert lbl seen
                                    todo1 = L.foldlStrict (\xs s -> s : xs) rest succs
                                 in seq seen1 (seq todo1 (go (budget - 1) seen1 todo1))
            )
        )

data SiteBuildCtx = SiteBuildCtx !SM.RootKinds !Int !Int !Bool !SM.AllocaRange

data SiteAccum = SiteAccum !Int !Int [Int] [Int]

findX86PushPos :: Int -> Int -> [X64Reg] -> Int
findX86PushPos target idx regs =
  seq
    idx
    ( case regs of
        [] -> 0 - 1
        R r : more -> if r == target then idx else findX86PushPos target (idx + 1) more
        _ : more -> findX86PushPos target (idx + 1) more
    )

buildX86CallSite :: SiteBuildCtx -> Env -> Maybe Frame -> IntSet -> Either String SM.CallSiteDesc
buildX86CallSite (SiteBuildCtx (SM.RootKinds gcRegs ptrRegs scalarRegs) normFrameBytes normSavedMask normHasFP allocaRange) (Env cc (Allocation homes _ _ _) normFrame _) maybeTmp liveThrough =
  let presMask = preserved cc
      step acc@(SiteAccum gcMask ptrMask gcSlots ptrSlots) v =
        if v < 0
          then Left ("x86_64 stackmap encountered synthetic negative virtual " ++ showInt v)
          else
            let isGc = IS.member v gcRegs
                isPtr = if isGc then False else IS.member v ptrRegs
             in if L.not isGc && L.not isPtr
                  then
                    if IS.member v scalarRegs
                      then Right acc
                      else Left ("x86_64 stackmap unknown virtual register " ++ showInt v)
                  else case lookupReg v homes of
                    Nothing -> Left ("x86_64 stackmap unassigned live virtual " ++ showInt v)
                    Just (FP _) -> Left ("x86_64 stackmap pointer virtual assigned to FP register " ++ showInt v)
                    Just (Spill slot) -> case maybeTmp of
                      Just _ -> Left ("x86_64 stackmap spill slot in deferred transient frame for virtual " ++ showInt v)
                      Nothing ->
                        let off = spillOffset normFrame slot
                         in if isGc
                              then Right (SiteAccum gcMask ptrMask (off : gcSlots) ptrSlots)
                              else Right (SiteAccum gcMask ptrMask gcSlots (off : ptrSlots))
                    Just (GP phys) -> case maybeTmp of
                      Nothing ->
                        if phys < 0 || phys >= 16 || andInt (bit phys) presMask == 0
                          then Left ("x86_64 stackmap live pointer in volatile GP " ++ showInt phys)
                          else
                            let m = shiftLInt 1 phys
                             in if isGc
                                  then Right (SiteAccum (orInt gcMask m) ptrMask gcSlots ptrSlots)
                                  else Right (SiteAccum gcMask (orInt ptrMask m) gcSlots ptrSlots)
                      Just (Frame _ pushedRegs locals _ _ _ _ _) ->
                        let pos = findX86PushPos phys 0 pushedRegs
                            n = L.length pushedRegs
                         in if pos < 0
                              then Left ("x86_64 stackmap live pointer GP " ++ showInt phys ++ " missing from transient frame")
                              else
                                let off = locals + 8 * (n - 1 - pos)
                                 in if isGc
                                      then Right (SiteAccum gcMask ptrMask (off : gcSlots) ptrSlots)
                                      else Right (SiteAccum gcMask ptrMask gcSlots (off : ptrSlots))
   in case L.foldEither step (SiteAccum 0 0 [] []) (IS.toList liveThrough) of
        Left err -> Left err
        Right (SiteAccum gcMask ptrMask gcSlots ptrSlots) ->
          let finalGc = SM.sortUniqueSlots gcSlots
              finalPtr = SM.sortUniqueSlots ptrSlots
           in case maybeTmp of
                Nothing ->
                  Right (SM.CallSiteDesc normFrameBytes normSavedMask normHasFP False False gcMask ptrMask finalGc finalPtr allocaRange)
                Just tmpFrame@(Frame _ _ _ _ _ _ tmpHasFP _) ->
                  Right (SM.CallSiteDesc (frameSize tmpFrame + 8) 0 tmpHasFP False True 0 0 finalGc finalPtr SM.emptyAllocaRange)

buildX86DemotedTailSite :: SiteBuildCtx -> SM.CallSiteDesc
buildX86DemotedTailSite (SiteBuildCtx _ normFrameBytes normSavedMask normHasFP allocaRange) =
  SM.CallSiteDesc normFrameBytes normSavedMask normHasFP False False 0 0 [] [] allocaRange

-- Match after allocation: base, index and store data are all live on entry
-- to the original shift. No new live range crosses a call, spill or edge.
-- A load may overwrite either address input, just as on the hardware.
scaledAccess :: Env -> Ranges -> [MachineInst] -> Maybe X64Inst
scaledAccess env live ops = case ops of
  ShiftImm MShl tmp@(VInt _) index@(VInt _) shift : Alu MAdd addr@(VInt _) base@(VInt _) src@(VInt _) : mem : _ ->
    let access make w v ptr =
          if shift >= 0 && shift <= 3 && w == shiftLInt 8 shift && sole live tmp src && sole live addr ptr
            then case (place env base, place env index, place env v) of
              (Register b@(R _), Register i@(R n), Register r@(R _)) ->
                if n /= 4 && word32 v == (w /= 64) then Just (make w (view v r) b i) else Nothing
              (Register b@(R _), Register i@(R n), Register r@(XMM _)) -> case v of
                VFloat _ -> if w == 64 && n /= 4 then Just (make w r b i) else Nothing
                _ -> Nothing
              _ -> Nothing
            else Nothing
     in case mem of
          Load w v ptr@(VInt _) 0 -> access XLoadIdx w v ptr
          Store w v ptr@(VInt _) 0 -> access XStoreIdx w v ptr
          _ -> Nothing
  _ -> Nothing

-- SETB defines the whole low byte as 0 or 1. TEST of that byte with
-- the unmasked tag therefore implements both predicates. Reject a
-- destination alias of the original tag (including a wider GP view).
taggedBranch :: Env -> Ranges -> [MachineInst] -> [X64Inst] -> Maybe [X64Inst]
taggedBranch env live ops acc = case ops of
  [AluImm MAnd m@(VE _) tag@(VE _) 1, ICmp CB f@(VE _) a@(VInt _) b@(VInt _), Alu MAnd d@(VE _) x@(VE _) y@(VE _), BranchNZ p@(VE _) yes no] ->
    if sole live m x && sole live f y && sole live d p
      then case (place env tag, place env a, place env b, place env f) of
        (Register (R t), Register ra@(R _), Register rb@(R _), Register (R n)) ->
          if t == n
            then Nothing
            else
              let byte = physE n
               in Just (XJmp no : XJcc CNE yes : XTest8 byte (physE t) : XSetCC CB byte : XCmp ra rb : acc)
        _ -> Nothing
      else Nothing
  _ -> Nothing

data EmitCtx = EmitCtx !Env !Bool !Int !Ranges (IntMap MachineBlock) !(Maybe SiteBuildCtx)

data EmitLoop = EmitLoop [Frame] [Int] [IntSet] !Bool [SM.CallSiteDesc] [X64Inst]

emitOpsFast :: EmitCtx -> EmitLoop -> [MachineInst] -> Either String ([X64Inst], Bool, [SM.CallSiteDesc])
emitOpsFast ctx@(EmitCtx env hasDeferred label live blockMap maybeSm) (EmitLoop frames masks lives sawCall revSites acc) body =
  seq
    acc
    ( seq
        revSites
        ( case body of
            [] ->
              if L.not (L.null frames) || L.not (L.null masks)
                then Left ("block " ++ showInt label ++ ": unused call frame or FP mask")
                else case maybeSm of
                  Just _ ->
                    if L.null lives
                      then Right (acc, sawCall, revSites)
                      else Left ("block " ++ showInt label ++ ": unused call-site live-through set")
                  Nothing -> Right (acc, sawCall, revSites)
            first@(ShiftImm MShl _ _ _) : rest@(Alu MAdd _ _ _ : _ : more) -> case scaledAccess env live body of
              Just op -> emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites (op : acc)) more
              Nothing -> case emitInst env acc first of
                Left err -> Left err
                Right next -> emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites next) rest
            first@(AluImm MAnd _ _ 1) : rest@(ICmp CB _ _ _ : Alu MAnd _ _ _ : BranchNZ _ _ _ : []) -> case taggedBranch env live body acc of
              Just next -> emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites next) []
              Nothing -> case emitInst env acc first of
                Left err -> Left err
                Right next -> emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites next) rest
            ShiftImm MShl tmp@(VInt _) x@(VInt _) 1 : AluImm op d@(VInt _) tmp' imm : more ->
              let immOk = case op of
                    MOr -> imm == 1
                    MAdd -> fitsImm32 imm
                    _ -> False
                  fused =
                    if immOk && sole live tmp tmp'
                      then case (place env x, place env d) of
                        (Register px, Register pd) ->
                          let xa = view x px
                           in if regIndex xa /= 4
                                then Just (XLeaIdx (view d pd) xa xa 1 imm : acc)
                                else Nothing
                        (Register px, Stack offD) ->
                          let xa = view x px
                           in if regIndex xa /= 4
                                then Just (XStore 64 r10 rsp offD : XLeaIdx r10 xa xa 1 imm : acc)
                                else Nothing
                        (Stack offX, Register pd) ->
                          let rd = view d pd
                           in if regIndex rd /= 4
                                then Just (XLeaIdx rd rd rd 1 imm : XLoad 64 rd rsp offX : acc)
                                else Nothing
                        (Stack offX, Stack offD) ->
                          Just (XStore 64 r10 rsp offD : XLeaIdx r10 r10 r10 1 imm : XLoad 64 r10 rsp offX : acc)
                      else Nothing
               in case fused of
                    Just nextAcc -> seq nextAcc (emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites nextAcc) more)
                    Nothing -> case emitInst env acc (ShiftImm MShl tmp x 1) of
                      Left err -> Left err
                      Right next -> emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites next) (AluImm op d tmp' imm : more)
            AluImm MAnd m x maskBits : ICmpImm cond f m2 0 : more ->
              let fallbackAnd = case emitInst env acc (AluImm MAnd m x maskBits) of
                    Left err -> Left err
                    Right next -> emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites next) (ICmpImm cond f m2 0 : more)
               in if zeroCond cond && sole live m m2
                    then case matchFusedSelect live f more of
                      Just (FusedSelect mats d a b rest) -> case reloadGP env 0 x of
                        Reload xx cx ->
                          let matOps = L.concatMap (emitKeepFlags env) mats
                              code = L.concat [cx, [XTestI xx maskBits], matOps, lowerSelectBody env cond [] d a b]
                              nextAcc = L.foldlStrict (\xs op -> op : xs) acc code
                           in seq nextAcc (emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites nextAcc) rest)
                      Nothing -> fallbackAnd
                    else fallbackAnd
            ICmp cond f ca cb : more -> case matchFusedSelect live f more of
              Just (FusedSelect mats d a b rest) -> case lowerCmpPair env cond ca cb of
                (cond', cmpOps) ->
                  let matOps = L.concatMap (emitKeepFlags env) mats
                      code = L.concat [cmpOps, matOps, lowerSelectBody env cond' [] d a b]
                      nextAcc = L.foldlStrict (\xs op -> op : xs) acc code
                   in seq nextAcc (emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites nextAcc) rest)
              Nothing -> case emitInst env acc (ICmp cond f ca cb) of
                Left err -> Left err
                Right next -> emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites next) more
            ICmpImm cond f ca imm : more -> case matchFusedSelect live f more of
              Just (FusedSelect mats d a b rest) -> case reloadGP env 0 ca of
                Reload xa cx ->
                  let matOps = L.concatMap (emitKeepFlags env) mats
                      code = L.concat [cx, [cmpImm xa imm], matOps, lowerSelectBody env cond [] d a b]
                      nextAcc = L.foldlStrict (\xs op -> op : xs) acc code
                   in seq nextAcc (emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites nextAcc) rest)
              Nothing -> case emitInst env acc (ICmpImm cond f ca imm) of
                Left err -> Left err
                Right next -> emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites next) more
            [Overflow op d f a b, AluImm MOr d2 d' 1, BranchNZ p yes no] ->
              let okFuse =
                    yes
                      /= no
                      && sole live f p
                      && sameVirt d d'
                      && L.not (sameVirt d d2)
                      && ( case virtualId d2 of
                             Just v2 -> L.not (isRegReadReachable blockMap yes v2)
                             Nothing -> False
                         )
               in if okFuse
                    then
                      let code = L.concat [emitOverflowArith env op d a b, [XJcc CO yes], lowerAluImm env MOr d2 d' 1, [XJmp no]]
                          nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                       in seq nextAcc (emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites nextAcc) [])
                    else case emitInst env acc (Overflow op d f a b) of
                      Left err -> Left err
                      Right next -> emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites next) [AluImm MOr d2 d' 1, BranchNZ p yes no]
            [OverflowImm op d f a imm, AluImm MOr d2 d' 1, BranchNZ p yes no] ->
              let okFuse =
                    yes
                      /= no
                      && sole live f p
                      && sameVirt d d'
                      && L.not (sameVirt d d2)
                      && ( case virtualId d2 of
                             Just v2 -> L.not (isRegReadReachable blockMap yes v2)
                             Nothing -> False
                         )
               in if okFuse
                    then
                      let code = L.concat [emitOverflowImmArith env op d a imm, [XJcc CO yes], lowerAluImm env MOr d2 d' 1, [XJmp no]]
                          nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                       in seq nextAcc (emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites nextAcc) [])
                    else case emitInst env acc (OverflowImm op d f a imm) of
                      Left err -> Left err
                      Right next -> emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites next) [AluImm MOr d2 d' 1, BranchNZ p yes no]
            Call results target args : more ->
              let mask = case masks of
                    [] -> 0
                    m : _ -> m
                  remaining = case masks of
                    [] -> []
                    _ : ms -> ms
                  recordSite maybeTmp restFrames nextAcc = case maybeSm of
                    Nothing -> emitOpsFast ctx (EmitLoop restFrames remaining lives True revSites nextAcc) more
                    Just smCtx -> case lives of
                      [] -> Left ("block " ++ showInt label ++ ": missing call-site live-through set")
                      through : moreLives -> case buildX86CallSite smCtx env maybeTmp through of
                        Left err -> Left ("block " ++ showInt label ++ ": " ++ err)
                        Right desc ->
                          let nextSites = seq desc (desc : revSites)
                           in seq nextSites (emitOpsFast ctx (EmitLoop restFrames remaining moreLives True nextSites nextAcc) more)
               in if hasDeferred
                    then case frames of
                      [] -> Left ("block " ++ showInt label ++ ": missing transient frame for call")
                      tmp : restFrames ->
                        let callEnv = case env of
                              Env cc alloc frame _ -> Env cc alloc frame (Just tmp)
                            code = invoke callEnv False target args results
                            nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                         in seq nextAcc (recordSite (Just tmp) restFrames nextAcc)
                    else case env of
                      Env cc _ frame _ ->
                        if L.not (Verify.hasEntryCallFrame cc frame)
                          then Left ("block " ++ showInt label ++ ": non-deferred call requires an entry call frame")
                          else
                            let call = invoke env False target args results
                                off = callBase (frameFP frame)
                                code = if mask == 0 then call else L.append (fpAccess False off mask) (L.append call (fpAccess True off mask))
                                nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                             in seq nextAcc (recordSite Nothing frames nextAcc)
            Tail target args : more -> case env of
              Env cc _ frame _ ->
                if L.not (canTail frame args)
                  then
                    if hasDeferred
                      then Left ("block " ++ showInt label ++ ": demoted tail call in deferred function")
                      else
                        if L.not (Verify.hasEntryCallFrame cc frame)
                          then Left ("block " ++ showInt label ++ ": non-deferred demoted tail call requires an entry call frame")
                          else
                            let code = invoke env True target args []
                                nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                                nextSites = case maybeSm of
                                  Nothing -> revSites
                                  Just smCtx ->
                                    let desc = buildX86DemotedTailSite smCtx
                                     in seq desc (desc : revSites)
                             in seq nextAcc (seq nextSites (emitOpsFast ctx (EmitLoop frames masks lives sawCall nextSites nextAcc) more))
                  else
                    let code = invoke env True target args []
                        nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                     in seq nextAcc (emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites nextAcc) more)
            inst : more -> case emitInst env acc inst of
              Left err -> Left err
              Right next -> emitOpsFast ctx (EmitLoop frames masks lives sawCall revSites next) more
        )
    )

emitOps :: Env -> Bool -> Int -> [Frame] -> Bool -> [X64Inst] -> [MachineInst] -> Either String ([X64Inst], Bool)
emitOps env hasDeferred label frames sawCall acc body =
  case emitOpsFast (EmitCtx env hasDeferred label (Ranges (Sparse IM.empty) emptyCrossings) IM.empty Nothing) (EmitLoop frames [] [] sawCall [] acc) body of
    Left err -> Left err
    Right (rev, saw, _) -> Right (rev, saw)

data EmitState = EmitState !Layout.Blocks !Int [SM.CallSiteDesc]

emitBlockWith :: Ranges -> IntMap MachineBlock -> Env -> Bool -> IntMap [Frame] -> Maybe (SiteBuildCtx, IntMap [IntSet]) -> EmitState -> MachineBlock -> Either String EmitState
emitBlockWith live blockMap env hasDeferred transientMap maybeSmMap (EmitState (Layout.Blocks hops acc) callBlocks revSites) (MachineBlock label body _) =
  let start = XLabel label : acc
      ops = foldTests live hasDeferred body
      siteFrames = IM.findWithDefault [] label transientMap
      masks = case env of
        Env _ _ frame _ -> callMasks (frameFP frame) label
      (maybeSm, siteLives) = case maybeSmMap of
        Nothing -> (Nothing, [])
        Just (smCtx, livesMap) -> (Just smCtx, IM.findWithDefault [] label livesMap)
   in case emitOpsFast (EmitCtx env hasDeferred label live blockMap maybeSm) (EmitLoop siteFrames masks siteLives False revSites start) ops of
        Left err -> Left err
        Right (rev, sawCall, nextSites) ->
          if hasDeferred && L.not sawCall && IM.member label transientMap
            then Left ("block " ++ showInt label ++ ": unexpected transient frame for call-free block")
            else
              let nextCount = if sawCall then callBlocks + 1 else callBlocks
                  finished = Layout.finishBlock hops rev
               in seq nextCount (seq finished (seq nextSites (Right (EmitState finished nextCount nextSites))))

emitBlock :: Ranges -> Env -> Bool -> IntMap [Frame] -> EmitState -> MachineBlock -> Either String EmitState
emitBlock live env hasDeferred transientMap state blk =
  emitBlockWith live IM.empty env hasDeferred transientMap Nothing state blk

-- Direct post-Alloc block summary for hot/cold layout ordering.
-- Only recognizes proven runtime guard-failure edges (Bump.no, readyTest /
-- SmallInt / WHNF / header-tag / constructor-tag / signed overflow).
x64OverflowDef :: Int -> [MachineInst] -> Bool
x64OverflowDef flag rev = go 2 rev
  where
    go skips rem = case rem of
      Overflow _ (VInt d) (VE f) (VInt _) (VInt _) : _ -> f == flag && d /= f
      OverflowImm _ (VInt d) (VE f) (VInt _) _ : _ -> f == flag && d /= f
      inst@(AluImm MOr _ _ 1) : more ->
        if skips > 0 && L.not (IS.member flag (x64AddDefs IS.empty inst)) then go (skips - 1) more else False
      inst@(Native (XMov _ _)) : more ->
        if skips > 0 && L.not (IS.member flag (x64AddDefs IS.empty inst)) then go (skips - 1) more else False
      _ -> False

x64IsControlInst :: MachineInst -> Bool
x64IsControlInst inst = case inst of
  Native i -> case i of
    XJmp _ -> True
    XJcc _ _ -> True
    XUd2 -> True
    _ -> False
  BranchNZ _ _ _ -> True
  BranchOverflow _ _ _ _ _ _ -> True
  BranchOverflowImm _ _ _ _ _ _ -> True
  BranchCmp _ _ _ _ _ -> True
  BranchFCmp _ _ _ _ _ -> True
  BranchCmpImm _ _ _ _ _ -> True
  BranchTestImm _ _ _ _ _ -> True
  JumpIfEq _ _ _ -> True
  JumpIfEqImm _ _ _ -> True
  Bump _ _ _ _ _ -> True
  Tail _ _ -> True
  Return _ -> True
  _ -> False

x64AddDefReg :: IntSet -> X64Reg -> IntSet
x64AddDefReg acc r = case virtualId r of
  Just v -> let s1 = IS.insert v acc in seq s1 s1
  Nothing -> acc

x64AddDefs :: IntSet -> MachineInst -> IntSet
x64AddDefs acc inst = case inst of
  Native i -> case i of
    XMov d _ -> x64AddDefReg acc d
    XMovSD d _ -> x64AddDefReg acc d
    _ -> acc
  Constant d _ -> x64AddDefReg acc d
  Address d _ -> x64AddDefReg acc d
  Alu _ d _ _ -> x64AddDefReg acc d
  AluImm _ d _ _ -> x64AddDefReg acc d
  ShiftImm _ d _ _ -> x64AddDefReg acc d
  ShiftVar _ d _ _ -> x64AddDefReg acc d
  DivRem _ d _ _ -> x64AddDefReg acc d
  Overflow _ d f _ _ -> x64AddDefReg (x64AddDefReg acc d) f
  OverflowImm _ d f _ _ -> x64AddDefReg (x64AddDefReg acc d) f
  FAlu _ d _ _ -> x64AddDefReg acc d
  Unary _ d _ -> x64AddDefReg acc d
  ICmp _ d _ _ -> x64AddDefReg acc d
  ICmpImm _ d _ _ -> x64AddDefReg acc d
  FCmp _ d _ _ -> x64AddDefReg acc d
  SelectVal d _ _ _ -> x64AddDefReg acc d
  SelectCmp _ d _ _ _ _ -> x64AddDefReg acc d
  SelectCmpImm _ d _ _ _ _ -> x64AddDefReg acc d
  SelectTestImm _ d _ _ _ _ -> x64AddDefReg acc d
  Load _ d _ _ -> x64AddDefReg acc d
  Store _ _ _ _ -> acc
  StoreImm _ _ _ _ -> acc
  BranchNZ _ _ _ -> acc
  BranchOverflow _ d _ _ _ _ -> x64AddDefReg acc d
  BranchOverflowImm _ d _ _ _ _ -> x64AddDefReg acc d
  BranchCmp _ _ _ _ _ -> acc
  BranchFCmp _ _ _ _ _ -> acc
  BranchCmpImm _ _ _ _ _ -> acc
  BranchTestImm _ _ _ _ _ -> acc
  JumpIfEq _ _ _ -> acc
  JumpIfEqImm _ _ _ -> acc
  Bump d _ _ _ _ -> x64AddDefReg acc d
  FrameIndex d _ _ -> x64AddDefReg acc d
  Parallel copies -> L.foldlStrict (\s (d, _) -> x64AddDefReg s d) acc copies
  Call results _ _ ->
    L.foldlStrict (\s (v, _) -> let s1 = IS.insert v s in seq s1 s1) acc results
  Tail _ _ -> acc
  Return _ -> acc

x64TraceSource :: Int -> IntSet -> [MachineInst] -> [Int]
x64TraceSource reg clob0 rev =
  let initRes = if reg >= 0 && L.not (IS.member reg clob0) then [reg] else []
      go steps clob rem = case rem of
        [] -> initRes
        inst : more -> case inst of
          Native (XMov (VInt d) (VInt s)) ->
            if d == reg
              then
                if s >= 0 && L.not (IS.member s clob)
                  then if L.any (\x -> x == s) initRes then initRes else s : initRes
                  else initRes
              else
                if steps > 0
                  then go (steps - 1) (x64AddDefs clob inst) more
                  else initRes
          _ ->
            let clob1 = x64AddDefs clob inst
             in if IS.member reg clob1
                  then initRes
                  else
                    if steps > 0
                      then go (steps - 1) clob1 more
                      else initRes
   in go 2 clob0 rev

x64SmallIntSources :: Int -> IntSet -> [MachineInst] -> [Int]
x64SmallIntSources src clob0 rev =
  let dedup xs =
        L.foldlStrict (\acc x -> if L.any (\y -> y == x) acc then acc else x : acc) [] xs
   in case rev of
        Alu MAnd (VInt d) (VInt a) (VInt b) : rest ->
          if d == src
            then
              if a < 0 || b < 0
                then []
                else
                  let clob1 = IS.insert d clob0
                   in dedup (L.append (x64TraceSource a clob1 rest) (x64TraceSource b clob1 rest))
            else x64TraceSource src clob0 rev
        _ -> x64TraceSource src clob0 rev

x64GuardFail :: [Int] -> Int -> [MachineInst] -> Maybe GuardEdge
x64GuardFail succs ctrlCount body =
  let mkGuard target kind regs =
        if L.null regs then Nothing else Just (GuardEdge target kind False regs)
   in if ctrlCount /= 1
        then Nothing
        else case succs of
          [s1, s2] ->
            if s1 == s2
              then Nothing
              else case L.reverse body of
                BranchNZ (VE f) fast slow : ICmpImm CNE (VE f') (VInt d) 0 : AluImm MAnd (VInt d') (VInt src) mask : restRev ->
                  if f == f' && d == d' && fast == s1 && slow == s2
                    then
                      let clob0 = IS.insert d (IS.singleton f)
                       in if mask == 15
                            then mkGuard slow coldKindForce (x64TraceSource src clob0 restRev)
                            else
                              if mask == 1
                                then mkGuard slow (coldKindInt + coldKindString) (x64SmallIntSources src clob0 restRev)
                                else Nothing
                    else Nothing
                BranchNZ (VE f) ok failLbl : ICmpImm CE (VE f') (VInt d) 8 : AluImm MAnd (VInt d') (VInt src) 15 : restRev ->
                  if f == f' && d == d' && ok == s1 && failLbl == s2
                    then
                      let clob0 = IS.insert d (IS.singleton f)
                       in mkGuard failLbl (coldKindInt + coldKindString + coldKindTagField) (x64TraceSource src clob0 restRev)
                    else Nothing
                BranchNZ (VE f) ok failLbl : ICmpImm CE (VE f') (VE t) tag : Load 8 (VE t') (VInt base) off : restRev ->
                  if f == f' && t == t' && ok == s1 && failLbl == s2 && off == 0 - 8
                    then
                      let clob0 = IS.insert t (IS.singleton f)
                          regs = x64TraceSource base clob0 restRev
                       in if tag == 6
                            then mkGuard failLbl coldKindInt regs
                            else if tag == 8 then mkGuard failLbl coldKindString regs else Nothing
                    else Nothing
                BranchNZ (VE f) ok failLbl : shiftInst@(ShiftImm MShr _ _ 16) : ICmpImm CE (VE f') (VInt d) 12 : AluImm MAnd (VInt d') (VInt h) 239 : Load 64 (VInt h') (VInt base) off : restRev ->
                  if f == f' && d == d' && h == h' && ok == s1 && failLbl == s2 && off == 0 - 8 && L.not (IS.member f (x64AddDefs IS.empty shiftInst))
                    then
                      let clob0 = x64AddDefs (IS.insert h (IS.insert d (IS.singleton f))) shiftInst
                       in mkGuard failLbl coldKindTagField (x64TraceSource base clob0 restRev)
                    else Nothing
                BranchNZ (VE f) ok failLbl : ICmpImm CE (VE f') (VInt d) 12 : AluImm MAnd (VInt d') (VInt h) 239 : shiftInst@(ShiftImm MShr _ (VInt h2) 16) : Load 64 (VInt h') (VInt base) off : restRev ->
                  if f == f' && d == d' && h == h' && h == h2 && ok == s1 && failLbl == s2 && off == 0 - 8 && L.not (IS.member f (x64AddDefs IS.empty shiftInst))
                    then
                      let clob0 = x64AddDefs (IS.insert h (IS.insert d (IS.singleton f))) shiftInst
                       in mkGuard failLbl coldKindTagField (x64TraceSource base clob0 restRev)
                    else Nothing
                BranchNZ (VE f) failLbl ok : restRev ->
                  if failLbl == s1 && ok == s2 && x64OverflowDef f restRev
                    then Just (GuardEdge failLbl coldKindInt True [])
                    else Nothing
                _ -> Nothing
          _ -> Nothing

summarizeLayoutBlock :: MachineBlock -> LayoutBlock
summarizeLayoutBlock (MachineBlock label body succs) = go (LayoutScan 0 0 True True False False Nothing 0 [] IS.empty) body
  where
    firstArgLit args = case args of
      (_, Literal c) : _ -> Just c
      _ -> Nothing
    appendArgRegs defs acc args =
      L.foldlStrict
        ( \xs (_, op) -> case op of
            Reg r -> case virtualId r of
              Just v -> if v >= 0 && L.not (IS.member v defs) then v : xs else xs
              Nothing -> xs
            _ -> xs
        )
        acc
        args
    go (LayoutScan calls ctrlCount allCold allColdBump hasHotExit isTrap bumpFail coldKinds coldArgs defSet) insts =
      seq
        calls
        ( seq
            ctrlCount
            ( case insts of
                [] ->
                  let guardFail = case bumpFail of
                        Just _ -> Nothing
                        Nothing -> x64GuardFail succs ctrlCount body
                   in LayoutBlock label (isTrap && L.null succs) calls allCold allColdBump hasHotExit bumpFail guardFail coldKinds coldArgs defSet succs
                inst : rest ->
                  let def1 = x64AddDefs defSet inst
                      ctrl1 = if x64IsControlInst inst then ctrlCount + 1 else ctrlCount
                   in seq
                        def1
                        ( seq
                            ctrl1
                            ( case inst of
                                Call _ target args ->
                                  let ck = case target of
                                        Symbol name -> layoutColdCalleeKind name (firstArgLit args)
                                        _ -> 0
                                      cold = ck /= 0
                                      coldBump =
                                        cold
                                          || ( case target of
                                                 Symbol name -> isLayoutBumpCallee name
                                                 _ -> False
                                             )
                                      c1 = calls + 1
                                      ac1 = allCold && cold
                                      acb1 = allColdBump && coldBump
                                      ck1 = if cold then orInt coldKinds ck else coldKinds
                                      ca1 = if cold then appendArgRegs defSet coldArgs args else coldArgs
                                   in seq c1 (seq ac1 (seq acb1 (seq ck1 (go (LayoutScan c1 ctrl1 ac1 acb1 hasHotExit False Nothing ck1 ca1 def1) rest))))
                                Tail target args -> case target of
                                  Symbol name ->
                                    let ck = layoutColdCalleeKind name (firstArgLit args)
                                     in if ck /= 0
                                          then
                                            let c1 = calls + 1
                                                ck1 = orInt coldKinds ck
                                                ca1 = appendArgRegs defSet coldArgs args
                                             in seq c1 (seq ck1 (go (LayoutScan c1 ctrl1 allCold allColdBump hasHotExit False Nothing ck1 ca1 def1) rest))
                                          else
                                            if isLayoutBumpCallee name
                                              then
                                                let c1 = calls + 1
                                                 in seq c1 (go (LayoutScan c1 ctrl1 False allColdBump hasHotExit False Nothing coldKinds coldArgs def1) rest)
                                              else go (LayoutScan calls ctrl1 False False True False Nothing coldKinds coldArgs def1) rest
                                  _ -> go (LayoutScan calls ctrl1 False False True False Nothing coldKinds coldArgs def1) rest
                                Return _ -> go (LayoutScan calls ctrl1 allCold allColdBump True False Nothing coldKinds coldArgs def1) rest
                                Bump _ _ _ yes no ->
                                  let bf =
                                        if ctrlCount == 0 && L.null rest && yes /= no
                                          then case succs of
                                            [s1, s2] -> if s1 == yes && s2 == no then Just no else Nothing
                                            _ -> Nothing
                                          else Nothing
                                   in go (LayoutScan calls ctrl1 allCold allColdBump hasHotExit False bf coldKinds coldArgs def1) rest
                                Native XUd2 -> go (LayoutScan calls ctrl1 allCold allColdBump hasHotExit True Nothing coldKinds coldArgs def1) rest
                                _ -> go (LayoutScan calls ctrl1 allCold allColdBump hasHotExit False Nothing coldKinds coldArgs def1) rest
                            )
                        )
            )
        )

endsWithOverflowOrBranch :: [MachineInst] -> Bool
endsWithOverflowOrBranch insts = case insts of
  [Overflow _ _ _ _ _, AluImm MOr _ _ 1, BranchNZ _ _ _] -> True
  [OverflowImm _ _ _ _ _, AluImm MOr _ _ 1, BranchNZ _ _ _] -> True
  _ : rest -> endsWithOverflowOrBranch rest
  [] -> False

needsOverflowBlockMap :: [MachineBlock] -> Bool
needsOverflowBlockMap blocks = case blocks of
  [] -> False
  MachineBlock _ body _ : rest ->
    if endsWithOverflowOrBranch body then True else needsOverflowBlockMap rest

hasCallSiteInBlocks :: Frame -> [MachineBlock] -> Bool
hasCallSiteInBlocks frame blocks = case blocks of
  [] -> False
  MachineBlock _ body _ : rest ->
    if hasCallInInsts body then True else hasCallSiteInBlocks frame rest
  where
    hasCallInInsts insts = case insts of
      [] -> False
      Call _ _ _ : _ -> True
      Tail _ args : rest -> if L.not (canTail frame args) then True else hasCallInInsts rest
      _ : rest -> hasCallInInsts rest

emitCore :: Maybe (SM.Input, IntMap [IntSet]) -> Ranges -> MachineFunction -> Allocation -> Frame -> IntMap [Frame] -> Either String F.Positioned
emitCore maybeLow live (MachineFunction _ _ params _ blocks) alloc@(Allocation _ _ saved _) frame@(Frame cc _ _ base offsets _ hasFP _) transientMap =
  let hasDeferred = L.not (IM.null transientMap)
      env = Env cc alloc frame Nothing
      start = L.reverse (L.append (prologue frame) (receiveParams env params))
      ordered = orderHotCold summarizeLayoutBlock blocks
      blockMap =
        if needsOverflowBlockMap blocks
          then IM.fromList (L.map (\b@(MachineBlock lbl _ _) -> (lbl, b)) blocks)
          else IM.empty
      wantSm = case maybeLow of
        Nothing -> False
        Just _ -> hasDeferred || hasCallSiteInBlocks frame blocks
      normFrameBytes = frameSize frame + 8
      normSavedMask = saved
      maybeSmMapRes = case maybeLow of
        Just (low, siteLives) ->
          -- A true tail call can export an invalid address even when
          -- this function needs no stack-map records of its own.
          case SM.rootKindsForInput (Just siteLives) low offsets of
            Left err -> Left err
            Right rk ->
              if L.not wantSm
                then Right Nothing
                else
                  let allocaRange = SM.allocaRangeOf base offsets
                      smCtx = SiteBuildCtx rk normFrameBytes normSavedMask hasFP allocaRange
                   in Right (Just (smCtx, siteLives))
        Nothing -> Right Nothing
   in case maybeSmMapRes of
        Left err -> Left err
        Right maybeSmMap ->
          case L.foldEither (emitBlockWith live blockMap env hasDeferred transientMap maybeSmMap) (EmitState (Layout.Blocks IM.empty start) 0 []) ordered of
            Left err -> Left err
            Right (EmitState rev callBlocks revSites) ->
              if hasDeferred && callBlocks /= IM.size transientMap
                then Left "transient frame map contains unknown block label"
                else case Layout.positionBranches (Layout.fallthrough (Layout.threadJumps rev)) of
                  Left err -> Left err
                  Right code -> case Verify.verifyPositionedSaved cc saved hasDeferred code of
                    Left err -> Left err
                    Right () ->
                      if L.null revSites
                        then Right code
                        else
                          let plan = SM.FunctionStackMapPlan hasDeferred hasFP False normFrameBytes normSavedMask (L.reverse revSites)
                           in seq plan (Right (F.withStackMapPlan plan code))

emit :: Ranges -> MachineFunction -> Allocation -> Frame -> IntMap [Frame] -> Either String F.Positioned
emit = emitCore Nothing

emitWithStackMap :: LowFunction -> Ranges -> MachineFunction -> Allocation -> Frame -> IntMap [Frame] -> Either String F.Positioned
emitWithStackMap low live@(Ranges _ crossings) fn = emitCore (Just (SM.ordinaryInput low, machineSites crossings fn)) live fn

data DeferPre = DeferPre !Int !Int !Bool !Bool !Bool

-- Direct strict scalar summary over one block's instructions: zero foldlStrict,
-- zero per-instruction closure/state allocation; allocates one DeferBlock at block end.
summarizeDeferBlock :: MachineBlock -> DeferBlock
summarizeDeferBlock (MachineBlock label body succs) = go 0 False True True False 0 0 body
  where
    go calls hasExit allCold allColdOrBump endsWithBump by bn insts =
      seq
        calls
        ( seq
            by
            ( seq
                bn
                ( case insts of
                    [] -> DeferBlock label calls hasExit allCold allColdOrBump endsWithBump by bn succs
                    inst : rest -> case inst of
                      Call _ target _ ->
                        let cold = case target of
                              Symbol name -> isColdRuntimeCallee name
                              _ -> False
                            coldOrBump =
                              cold
                                || ( case target of
                                       Symbol name -> isBumpFallbackCallee name
                                       _ -> False
                                   )
                            c1 = calls + 1
                            ac1 = allCold && cold
                            acb1 = allColdOrBump && coldOrBump
                         in seq c1 (seq ac1 (seq acb1 (go c1 hasExit ac1 acb1 False 0 0 rest)))
                      Tail _ _ -> go calls True allCold allColdOrBump False 0 0 rest
                      Return _ -> go calls True allCold allColdOrBump False 0 0 rest
                      Bump _ _ _ yes no -> go calls hasExit allCold allColdOrBump True yes no rest
                      _ -> go calls hasExit allCold allColdOrBump False 0 0 rest
                )
            )
        )

buildDeferEdges :: [MachineBlock] -> [DeferEdge]
buildDeferEdges = go []
  where
    go rev rem =
      seq
        rev
        ( case rem of
            [] -> L.reverse rev
            MachineBlock label _ succs : more ->
              let edge = DeferEdge label succs
               in seq edge (go (edge : rev) more)
        )

buildDeferBlocks :: [MachineBlock] -> [DeferBlock]
buildDeferBlocks = go []
  where
    go rev rem =
      seq
        rev
        ( case rem of
            [] -> L.reverse rev
            b : more ->
              let db = summarizeDeferBlock b
               in seq db (go (db : rev) more)
        )

preFirstBody :: Frame -> [MachineInst] -> Bool
preFirstBody empty insts = case insts of
  [] -> False
  inst : rest -> case inst of
    FrameIndex _ _ _ -> True
    Call _ _ _ -> True
    Tail _ args -> if canTail empty args then preFirstBody empty rest else True
    _ -> preFirstBody empty rest

preScanBlocks :: Frame -> Int -> Int -> Bool -> Bool -> [MachineBlock] -> DeferPre
preScanBlocks empty calls singleLbl allCold allColdOrBump remaining =
  seq
    calls
    ( seq
        singleLbl
        ( case remaining of
            [] -> DeferPre calls singleLbl allCold allColdOrBump False
            MachineBlock label body _ : more ->
              preScanInsts empty label calls singleLbl allCold allColdOrBump body more
        )
    )

preScanInsts :: Frame -> Int -> Int -> Int -> Bool -> Bool -> [MachineInst] -> [MachineBlock] -> DeferPre
preScanInsts empty label calls singleLbl allCold allColdOrBump insts moreBlocks =
  seq
    calls
    ( seq
        singleLbl
        ( case insts of
            [] -> preScanBlocks empty calls singleLbl allCold allColdOrBump moreBlocks
            inst : rest -> case inst of
              FrameIndex _ _ _ -> DeferPre calls singleLbl allCold allColdOrBump True
              Call _ target args ->
                let nextCalls = calls + 1
                    nextSingle = if calls == 0 then label else singleLbl
                 in if nextCalls > 24 || argumentBytes ABISysV64 args > maxDeferredOutgoingBytes
                      then DeferPre nextCalls nextSingle allCold allColdOrBump True
                      else
                        let coldHit = case target of
                              Symbol name -> isColdRuntimeCallee name
                              _ -> False
                            nextCold = allCold && coldHit
                            nextColdOrBump =
                              allColdOrBump
                                && ( coldHit
                                       || ( case target of
                                              Symbol name -> isBumpFallbackCallee name
                                              _ -> False
                                          )
                                   )
                         in if nextCalls >= 2 && L.not nextColdOrBump
                              then DeferPre nextCalls nextSingle nextCold nextColdOrBump True
                              else seq nextCalls (seq nextSingle (seq nextCold (seq nextColdOrBump (preScanInsts empty label nextCalls nextSingle nextCold nextColdOrBump rest moreBlocks))))
              Tail _ args ->
                if canTail empty args
                  then preScanInsts empty label calls singleLbl allCold allColdOrBump rest moreBlocks
                  else DeferPre calls singleLbl allCold allColdOrBump True
              _ -> preScanInsts empty label calls singleLbl allCold allColdOrBump rest moreBlocks
        )
    )

-- Keep ABIWin64 production functions on normal entry frames (COFF64 currently
-- has no .pdata/.xdata unwind descriptors for interior transient frames).
-- Runs a zero-allocation direct scalar pre-filter over post-Select blocks;
-- single-call forward-DAG candidates inspect only block labels/successors, and
-- multi-call/cyclic candidates build DeferBlock summaries via direct scalar recursion.
deferKind :: CallingConv -> MachineFunction -> DeferKind
deferKind cc (MachineFunction _ _ params _ blocks) = case cc of
  ABIWin64 -> NoDefer
  ABISysV64 -> case blocks of
    [] -> NoDefer
    [_] -> NoDefer
    MachineBlock first firstBody _ : restBlocks ->
      let empty = emptyFrame ABISysV64 params
       in if preFirstBody empty firstBody
            then NoDefer
            else case preScanBlocks empty 0 first True True restBlocks of
              DeferPre preCalls preSingle preAllCold preAllColdOrBump preBad ->
                if preBad || preCalls < 1 || preCalls > 24 || (preCalls >= 2 && L.not preAllColdOrBump)
                  then NoDefer
                  else
                    if preCalls == 1
                      then case analyzeDeferSingleDag first preSingle (buildDeferEdges blocks) of
                        Just kind -> kind
                        Nothing -> analyzeDeferSlow first (buildDeferBlocks blocks)
                      else analyzeDeferMulti first preAllCold (buildDeferBlocks blocks)

canDefer :: CallingConv -> Calls -> MachineFunction -> IntMap [Int] -> Bool
canDefer cc _ fn _ = case deferKind cc fn of
  NoDefer -> False
  _ -> True

data Plan = Plan Allocation Frame Int (IntMap [Frame])

data BuildBlockFrames = BuildBlockFrames [Frame] !Int !Bool

data BuildPlanAcc = BuildPlanAcc !(IntMap [Frame]) !Int !Bool

emptySiteLives :: [MachineBlock] -> IntMap [IntSet]
emptySiteLives blocks =
  let addBlock acc (MachineBlock label body _) =
        let collect xs inst = case inst of
              Call _ _ _ -> IS.empty : xs
              _ -> xs
            sites = L.foldlStrict collect [] body
         in if L.null sites
              then acc
              else seq sites (IM.insert label sites acc)
   in L.foldlStrict addBlock IM.empty blocks

machineSites :: Crossings -> MachineFunction -> IntMap [IntSet]
machineSites (Crossings acrossCall _ _) fn@(MachineFunction _ _ _ _ blocks) =
  if IS.null acrossCall then emptySiteLives blocks else callSiteLiveThrough fn

planFunctionWithPeers :: CallingConv -> MachineFunction -> IntMap [IntSet] -> Ordered -> Crossings -> Peers -> Either String (Plan, IntMap [IntSet])
planFunctionWithPeers cc fn@(MachineFunction _ _ params _ blocks) sites sorted crossings@(Crossings acrossCall divs shifts) peers =
  let calls = callsIn cc fn
      acrossFP = fpCrossings sorted acrossCall
      summaries = L.map fpBlock blocks
      guarded = guardedBoxes summaries
      flags (FPBlock b _ _ _ names _) = (b, L.map (coldFPSite guarded b) names)
      -- Apply block weights to both dense and graph orders, without
      -- perturbing the raw counts used by single-use rewrites.
      ranked = if IS.null acrossCall then sorted else fpPriorities guarded summaries sorted
      allowed = if IS.null acrossFP then acrossCall else hotCrossings acrossCall acrossFP sites (IM.fromList (L.map flags summaries))
      alloc = allocateOrderedWithPeers cc ranked (Crossings allowed divs shifts) peers
      lives = if IS.null acrossFP then IM.empty else sites
      masks = coldFPMasks 0 alloc lives
      normal = case buildPlannedFP masks cc calls fn alloc of
        Left err -> Left err
        Right frame -> Right (Plan alloc frame 0 IM.empty, lives)
      volatile = if IS.null acrossFP then ranked else loopFPOrder (L.map loopBlock blocks) ranked
      -- With no values live through a call the two scans are identical.
      -- If peer coalescing starves a tight 7-reg deferred volatile scan
      -- (e.g. around acrossRcx/acrossDiv), fall back to plain tryVolatile
      -- so zero-push deferred call frames are never lost.
      attempt =
        if IS.null acrossCall
          then Just alloc
          else case tryVolatileWithPeers cc volatile crossings peers of
            Just ok -> Just ok
            Nothing -> tryVolatileUnbiased cc volatile crossings
   in case deferKind cc fn of
        NoDefer -> normal
        kind -> case attempt of
          Just candidate@(Allocation homes 0 0 0) ->
            let siteLives = case kind of
                  DeferSingle singleSite -> IM.singleton singleSite [acrossCall]
                  _ -> sites
                record mask v =
                  if mask < 0
                    then mask
                    else case lookupReg v homes of
                      Just (GP n) -> orInt mask (bit n)
                      Just (FP _) -> mask
                      _ -> 0 - 1
                buildBlock acc@(BuildPlanAcc fMap uMask ok) (MachineBlock label body _) =
                  if L.not ok
                    then acc
                    else
                      let walk insts lives revFrames bMask =
                            seq
                              revFrames
                              ( seq
                                  bMask
                                  ( case insts of
                                      [] ->
                                        if L.null lives
                                          then BuildBlockFrames (L.reverse revFrames) bMask True
                                          else BuildBlockFrames [] 0 False
                                      Call _ _ args : rest -> case lives of
                                        [] -> BuildBlockFrames [] 0 False
                                        through : moreLives ->
                                          let siteMask = L.foldlStrict record 0 (IS.toList through)
                                           in if siteMask < 0
                                                then BuildBlockFrames [] 0 False
                                                else
                                                  let tmp = transientFrameFP (fpMask homes 0 through) cc (argumentBytes cc args) siteMask
                                                   in seq tmp (walk rest moreLives (tmp : revFrames) (orInt bMask siteMask))
                                      _ : rest -> walk rest lives revFrames bMask
                                  )
                              )
                       in case walk body (IM.findWithDefault [] label siteLives) [] uMask of
                            BuildBlockFrames _ _ False -> BuildPlanAcc fMap uMask False
                            BuildBlockFrames siteFrames nextMask True ->
                              if L.null siteFrames
                                then BuildPlanAcc fMap nextMask True
                                else
                                  let fMap1 = seq siteFrames (IM.insert label siteFrames fMap)
                                   in seq fMap1 (BuildPlanAcc fMap1 nextMask True)
             in case L.foldlStrict buildBlock (BuildPlanAcc IM.empty 0 True) blocks of
                  BuildPlanAcc transientMap unionMask True ->
                    if IM.null transientMap
                      then normal
                      else Right (Plan candidate (emptyFrame cc params) unionMask transientMap, siteLives)
                  _ -> normal
          _ -> normal

planFunctionWithSites :: CallingConv -> MachineFunction -> IntMap [Int] -> Ordered -> Crossings -> Either String (Plan, IntMap [IntSet])
planFunctionWithSites cc fn _ sorted crossings =
  planFunctionWithPeers cc fn (machineSites crossings fn) sorted crossings NoPeers

planFunction :: CallingConv -> MachineFunction -> IntMap [Int] -> Ordered -> Crossings -> Either String Plan
planFunction cc fn preds sorted crossings =
  L.mapEither L.fst (planFunctionWithSites cc fn preds sorted crossings)

data Assigned = Assigned Ranges Plan

assignMachineWith :: CallingConv -> Verify.ReturnPolicy -> MachineFunction -> Either String Assigned
assignMachineWith cc policy fn = L.mapEither L.fst (assignForEmission cc policy fn)

-- Bind the site table to the exact machine function that produced it.
-- Callers supplying a separate Assigned value still recompute its sites.
assignForEmission :: CallingConv -> Verify.ReturnPolicy -> MachineFunction -> Either String (Assigned, SM.Input -> Either String F.Positioned)
assignForEmission cc policy fn =
  let finish live@(Ranges _ crossings) sorted peers cached =
        let sites = L.fromMaybe (machineSites crossings fn) cached
         in case planFunctionWithPeers cc fn sites sorted crossings peers of
              Left err -> Left err
              Right (plan@(Plan alloc frame _ transientMap), deferred) ->
                case Verify.verifyDeferredCallsWith cc fn deferred live sorted alloc frame transientMap of
                  Left err -> Left err
                  Right () -> Right (Assigned live plan, \input -> emitCore (Just (input, sites)) live fn alloc frame transientMap)
   in case Dense.prepareWithPeers cc policy fn of
        Just (Dense.DenseWithPeers live sorted _ peers sites) -> finish live sorted peers sites
        Nothing -> case Verify.verifyAnalysis cc policy fn of
          Left err -> Left err
          Right (Analysis live _ _ _ _) -> finish live (orderIntervals live) (collectSparsePeers fn) Nothing

emitAssigned :: MachineFunction -> Assigned -> Either String F.Positioned
emitAssigned fn (Assigned live (Plan alloc frame _ transient)) =
  emit live fn alloc frame transient

emitAssignedWithStackMap :: LowFunction -> MachineFunction -> Assigned -> Either String F.Positioned
emitAssignedWithStackMap low = emitInput (SM.ordinaryInput low)

emitInput :: SM.Input -> MachineFunction -> Assigned -> Either String F.Positioned
emitInput input fn (Assigned live@(Ranges _ crossings) (Plan alloc frame _ transient)) =
  emitCore (Just (input, machineSites crossings fn)) live fn alloc frame transient

positionMachineWith :: CallingConv -> Verify.ReturnPolicy -> MachineFunction -> Either String F.Positioned
positionMachineWith cc policy fn = L.bindEither (assignMachineWith cc policy fn) (emitAssigned fn)

lowerPositionedWith :: CallingConv -> Verify.ReturnPolicy -> LowFunction -> Either String F.Positioned
lowerPositionedWith cc policy fn = lowerInput cc policy (SM.ordinaryInput fn)

lowerInput :: CallingConv -> Verify.ReturnPolicy -> SM.Input -> Either String F.Positioned
lowerInput cc policy input = case SM.inputFunction input of
  fn@(LowFunction name _ _ _ _) ->
    L.mapLeft
      (\msg -> "native function " ++ name ++ ": " ++ msg)
      (L.bindEither (Select.selectFunction fn) (\m -> L.bindEither (assignForEmission cc policy m) (\(_, finish) -> finish input)))

-- Production entrypoints enforce StrictReturns on BOTH ABISysV64 and ABIWin64:
-- public functions have <= 1 return; private dual-return definitions, calls
-- and tails must match the unit's declared private dual-word return types.
lowerPositioned :: CallingConv -> (String -> Maybe [LowType]) -> LowFunction -> Either String F.Positioned
lowerPositioned cc privateDualTypes = lowerPositionedWith cc (Verify.StrictReturns privateDualTypes)

lowerMachine :: CallingConv -> (String -> Maybe [LowType]) -> MachineFunction -> Either String [X64Inst]
lowerMachine cc privateDualTypes fn = L.mapEither F.stream (positionMachineWith cc (Verify.StrictReturns privateDualTypes) fn)

lowerFunction :: CallingConv -> (String -> Maybe [LowType]) -> LowFunction -> Either String [X64Inst]
lowerFunction cc privateDualTypes fn = L.mapEither F.stream (lowerPositioned cc privateDualTypes fn)

-- Explicit opt-in entrypoints for low-level SysV64 C two-word struct tests.
-- Still rejects ABIWin64 public > 1 returns and indirect dual-return calls/tails.
lowerPositionedOptInPair :: CallingConv -> LowFunction -> Either String F.Positioned
lowerPositionedOptInPair cc = lowerPositionedWith cc Verify.OptInPublicPair

lowerFunctionOptInPair :: CallingConv -> LowFunction -> Either String [X64Inst]
lowerFunctionOptInPair cc fn = L.mapEither F.stream (lowerPositionedOptInPair cc fn)
