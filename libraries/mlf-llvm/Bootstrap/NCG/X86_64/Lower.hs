-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Lower where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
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
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

view :: X64Reg -> X64Reg -> X64Reg
view virtualReg physical = case physical of
  R n -> if word32 virtualReg then E n else physical
  _ -> physical

scratchGP :: X64Reg -> Int -> X64Reg
scratchGP template idx =
  let n = if idx == 0 then 10 else 11
   in if word32 template then E n else R n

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
          E n -> R n
          _ -> val
     in [XStore 64 full rsp off]

storeFP :: Env -> X64Reg -> X64Reg -> [X64Inst]
storeFP env dst val = case place env dst of
  Register p ->
    if regKey p == regKey val then [] else [XMovSD p val]
  Stack off -> [XStore 64 val rsp off]

-- Lower 3-address GP binary op to 2-address x86_64 using R10/R11 scratch.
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
                                  then
                                    let tmp = scratchGP d 0
                                        prep = if regKey xa == regKey tmp then [] else [XMov tmp xa]
                                     in L.append prefix (L.append prep [emitOp tmp xb, XMov rd tmp])
                                  else L.append prefix [XMov rd xa, emitOp rd xb]
                  Stack off ->
                    let tmp = scratchGP d 0
                        prep = if regKey xa == regKey tmp then [] else [XMov tmp xa]
                     in L.append prefix (L.append prep [emitOp tmp xb, XStore 64 r10 rsp off])

lowerAluImm :: Env -> AluOp -> X64Reg -> X64Reg -> Int -> [X64Inst]
lowerAluImm env op d a imm =
  case reloadGP env 0 a of
    Reload xa ca ->
      let emitImm rd =
            let prep opI = L.append (if regKey rd == regKey xa then [] else [XMov rd xa]) [opI rd imm]
             in case op of
                  MAdd ->
                    if isReg64 rd && regKey rd /= regKey xa
                      then [XLea rd xa imm]
                      else prep XAddI
                  MMul -> [XImulI rd xa imm]
                  MSub -> prep XSubI
                  MAnd -> prep XAndI
                  MOr -> prep XOrI
                  MXor -> prep XXorI
       in case place env d of
            Register pd -> L.append ca (emitImm (view d pd))
            Stack off ->
              let tmp = scratchGP d 0
               in L.append ca (L.append (emitImm tmp) [XStore 64 r10 rsp off])

lowerShiftImm :: Env -> ShiftOp -> X64Reg -> X64Reg -> Int -> [X64Inst]
lowerShiftImm env op d a n =
  let opI = case op of
        MShl -> XShlI
        MShr -> XShrI
        MSar -> XSarI
   in case reloadGP env 0 a of
        Reload xa ca -> case place env d of
          Register pd ->
            let rd = view d pd
                prep = if regKey rd == regKey xa then [] else [XMov rd xa]
             in L.append ca (L.append prep [opI rd n])
          Stack off ->
            let tmp = scratchGP d 0
                prep = if regKey xa == regKey tmp then [] else [XMov tmp xa]
             in L.append ca (L.append prep [opI tmp n, XStore 64 r10 rsp off])

-- Variable shift explicitly clobbers RCX. Move value into R10/E10 before
-- loading shift amount into RCX/ECX so aliasing with RCX is impossible.
lowerShiftVar :: Env -> ShiftOp -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerShiftVar env op d a amt =
  let opCL = case op of
        MShl -> XShlCL
        MShr -> XShrCL
        MSar -> XSarCL
      tmp = scratchGP d 0
      cntReg = if word32 d then E 1 else R 1
      loadVal = case place env a of
        Register pa -> [XMov tmp (view a pa)]
        Stack off -> [XLoad 64 r10 rsp off]
      loadAmt = case place env amt of
        Register pb ->
          let rb = view amt pb
           in if regKey rb == 1 then [] else [XMov cntReg rb]
        Stack off -> [XLoad 64 rcx rsp off]
   in L.concat [loadVal, loadAmt, [opCL tmp], storeGP env d tmp]

-- Signed division/remainder explicitly clobbers RAX and RDX.
-- Load divisor into R11/E11 first so even a divisor in RAX or RDX is safe.
lowerDivRem :: Env -> DivOp -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerDivRem env op d a b =
  let w32 = word32 d
      divisor = if w32 then E 11 else r11
      dividend = if w32 then E 0 else rax
      resReg = case op of
        MDivQuot -> if w32 then E 0 else rax
        MDivRem -> if w32 then E 2 else rdx
      loadB = case place env b of
        Register pb -> [XMov divisor (view b pb)]
        Stack off -> [XLoad 64 r11 rsp off]
      loadA = case place env a of
        Register pa ->
          let ra = view a pa
           in if regKey ra == 0 then [] else [XMov dividend ra]
        Stack off -> [XLoad 64 rax rsp off]
      signExt = if w32 then XCdq else XCqo
   in L.concat [loadB, loadA, [signExt, XIdiv divisor], storeGP env d resReg]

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
  case reloadGP env 0 a of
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
  case reloadGP env 0 a of
    Reload xa ca -> case reloadGP env 1 b of
      Reload xb cb -> case place env d of
        Register pd ->
          let ed = E (regIndex pd)
           in L.concat [ca, cb, [XCmp xa xb, XSetCC cond ed, XMovZX8 ed ed]]
        Stack off ->
          L.concat [ca, cb, [XCmp xa xb, XSetCC cond (E 10), XMovZX8 (E 10) (E 10), XStore 64 r10 rsp off]]

lowerICmpImm :: Env -> Cond -> X64Reg -> X64Reg -> Int -> [X64Inst]
lowerICmpImm env cond d a imm =
  case reloadGP env 0 a of
    Reload xa ca -> case place env d of
      Register pd ->
        let ed = E (regIndex pd)
         in L.concat [ca, [XCmpI xa imm, XSetCC cond ed, XMovZX8 ed ed]]
      Stack off ->
        L.concat [ca, [XCmpI xa imm, XSetCC cond (E 10), XMovZX8 (E 10) (E 10), XStore 64 r10 rsp off]]

-- Ordered F64 comparisons (NaN yields False):
-- LFOEq (isEq=True):  ucomisd a, b; sete r10b; setnp r11b; and r10d, r11d; movzx r10d, r10b
-- LFOLt (isEq=False): ucomisd b, a; seta r10b; movzx r10d, r10b
lowerFCmp :: Env -> Bool -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerFCmp env@(Env cc _ _ _) isEq d a b =
  let fpScratch = scratchFP cc
      (lhs, rhs) = if isEq then (a, b) else (b, a)
      (loadL, xl) = case place env lhs of
        Register rl -> ([], rl)
        Stack offL -> ([XLoad 64 fpScratch rsp offL], fpScratch)
      cmpOp = case place env rhs of
        Register rr -> XUcomisd xl rr
        Stack offR -> XUcomisdM xl rsp offR
      extract =
        if isEq
          then [XSetCC CE (E 10), XSetCC CNP (E 11), XAnd (E 10) (E 11), XMovZX8 (E 10) (E 10)]
          else [XSetCC CA (E 10), XMovZX8 (E 10) (E 10)]
   in L.concat [loadL, [cmpOp], extract, storeGP env d (E 10)]

-- Branchless conditional select for both GP and FP (using pure SSE2 + R10/R11).
lowerSelect :: Env -> X64Reg -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerSelect env d p a b =
  if floating d
    then
      let testP = case reloadGP env 0 p of
            Reload xp cp -> L.append cp [XTest xp xp]
          -- MOV / MOVQ / CMOV all preserve RFLAGS from XTest!
          loadA = case place env a of
            Register ra -> [XMovqFromXmm r10 ra]
            Stack offA -> [XLoad 64 r10 rsp offA]
          loadB = case place env b of
            Register rb -> [XMovqFromXmm r11 rb]
            Stack offB -> [XLoad 64 r11 rsp offB]
          finish = case place env d of
            Register rd -> [XMovqToXmm rd r10]
            Stack offD -> [XStore 64 r10 rsp offD]
       in L.concat [testP, loadA, loadB, [XCmov CE r10 r11], finish]
    else
      let testP = case reloadGP env 0 p of
            Reload xp cp -> L.append cp [XTest xp xp]
       in case place env d of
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
                                else L.concat [testP, cb, [XCmov CE rd xb]]
                            else
                              if regKey rd == regKey xb
                                then L.concat [testP, [XCmov CNE rd xa]]
                                else L.concat [testP, cb, [XMov rd xa, XCmov CE rd xb]]
                    Stack offA ->
                      if regKey rd == regKey xb
                        then L.concat [testP, [XLoad 64 r10 rsp offA, XCmov CNE rd (scratchGP d 0)]]
                        else L.concat [testP, cb, [XLoad 64 (R (regIndex pd)) rsp offA, XCmov CE rd xb]]
            Stack offD ->
              let t0 = scratchGP d 0
                  t1 = scratchGP d 1
                  loadA = case place env a of
                    Register pa -> [XMov t0 (view a pa)]
                    Stack offA -> [XLoad 64 r10 rsp offA]
                  loadB = case place env b of
                    Register pb -> [XMov t1 (view b pb)]
                    Stack offB -> [XLoad 64 r11 rsp offB]
               in L.concat [testP, loadA, loadB, [XCmov CE t0 t1, XStore 64 r10 rsp offD]]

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
              Register pd -> L.append cb [XLoad w (view d pd) xb disp]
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
            [ XMov r11 rcx,
              XShrI r11 6,
              XLoad 64 r10 r10 24,
              XLeaIdx r10 r10 r11 8 0,
              XMovImm32 (E 11) maskBits,
              XShlCL r11,
              XOrMR r10 0 r11,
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
  Load w d base disp -> Right (lowerLoad env w d base disp)
  Store w val base disp -> Right (lowerStore env w val base disp)
  StoreImm w base disp imm -> case reloadGP env 0 base of
    Reload xb cb -> Right (L.append cb [XStoreImm w xb disp imm])
  BranchNZ p yes no -> case reloadGP env 0 p of
    Reload xp cp -> Right (L.append cp [XTest xp xp, XJcc CNE yes, XJmp no])
  BranchOverflow op d a b yes no -> Right (lowerBranchOverflow env op d a b yes no)
  BranchOverflowImm op d a imm yes no -> Right (lowerBranchOverflowImm env op d a imm yes no)
  BranchCmp cond a b yes no -> case reloadGP env 0 a of
    Reload xa ca -> case reloadGP env 1 b of
      Reload xb cb -> Right (L.concat [ca, cb, [XCmp xa xb, XJcc cond yes, XJmp no]])
  BranchCmpImm cond a imm yes no -> case reloadGP env 0 a of
    Reload xa ca -> Right (L.append ca [XCmpI xa imm, XJcc cond yes, XJmp no])
  BranchTestImm cond a imm yes no -> case reloadGP env 0 a of
    Reload xa ca -> Right (L.append ca [XTestI xa imm, XJcc cond yes, XJmp no])
  JumpIfEq a b target -> case reloadGP env 0 a of
    Reload xa ca -> case reloadGP env 1 b of
      Reload xb cb -> Right (L.concat [ca, cb, [XCmp xa xb, XJcc CE target]])
  JumpIfEqImm a imm target -> case reloadGP env 0 a of
    Reload xa ca -> Right (L.append ca [XCmpI xa imm, XJcc CE target])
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

emitInst :: Env -> [X64Inst] -> MachineInst -> Either String [X64Inst]
emitInst env acc inst = case lowerInst env inst of
  Left err -> Left err
  Right code ->
    let next = L.foldlStrict (\xs x -> x : xs) acc code
     in seq next (Right next)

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
      [Overflow op d f a b, BranchNZ p yes no] ->
        if sole live f p
          then BranchOverflow op d a b yes no : acc
          else BranchNZ p yes no : Overflow op d f a b : acc
      [OverflowImm op d f a imm, BranchNZ p yes no] ->
        if sole live f p
          then BranchOverflowImm op d a imm yes no : acc
          else BranchNZ p yes no : OverflowImm op d f a imm : acc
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

emitOps :: Env -> Bool -> Int -> [Frame] -> Bool -> [X64Inst] -> [MachineInst] -> Either String ([X64Inst], Bool)
emitOps env hasDeferred label frames sawCall acc body =
  seq
    acc
    ( case body of
        [] ->
          if L.null frames
            then Right (acc, sawCall)
            else Left ("block " ++ showInt label ++ ": unused transient frame")
        Call results target args : more ->
          if hasDeferred
            then case frames of
              [] -> Left ("block " ++ showInt label ++ ": missing transient frame for call")
              tmp : restFrames ->
                let callEnv = case env of
                      Env cc alloc frame _ -> Env cc alloc frame (Just tmp)
                    code = invoke callEnv False target args results
                    nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                 in seq nextAcc (emitOps env hasDeferred label restFrames True nextAcc more)
            else case env of
              Env cc _ frame _ ->
                if L.not (Verify.hasEntryCallFrame cc frame)
                  then Left ("block " ++ showInt label ++ ": non-deferred call requires an entry call frame")
                  else
                    let code = invoke env False target args results
                        nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                     in seq nextAcc (emitOps env hasDeferred label frames True nextAcc more)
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
                         in seq nextAcc (emitOps env hasDeferred label frames sawCall nextAcc more)
              else
                let code = invoke env True target args []
                    nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                 in seq nextAcc (emitOps env hasDeferred label frames sawCall nextAcc more)
        inst : more -> case emitInst env acc inst of
          Left err -> Left err
          Right next -> emitOps env hasDeferred label frames sawCall next more
    )

data EmitState = EmitState !Layout.Blocks !Int

emitBlock :: Ranges -> Env -> Bool -> IntMap [Frame] -> EmitState -> MachineBlock -> Either String EmitState
emitBlock live env hasDeferred transientMap (EmitState (Layout.Blocks hops acc) callBlocks) (MachineBlock label body _) =
  let start = XLabel label : acc
      ops = foldTests live hasDeferred body
      siteFrames = IM.findWithDefault [] label transientMap
   in case emitOps env hasDeferred label siteFrames False start ops of
        Left err -> Left err
        Right (rev, sawCall) ->
          if hasDeferred && L.not sawCall && IM.member label transientMap
            then Left ("block " ++ showInt label ++ ": unexpected transient frame for call-free block")
            else
              let nextCount = if sawCall then callBlocks + 1 else callBlocks
                  finished = Layout.finishBlock hops rev
               in seq nextCount (seq finished (Right (EmitState finished nextCount)))

emit :: Ranges -> MachineFunction -> Allocation -> Frame -> IntMap [Frame] -> Either String F.Positioned
emit live (MachineFunction _ _ params _ blocks) alloc@(Allocation _ _ saved) frame@(Frame cc _ _ _ _ _ _) transientMap =
  let hasDeferred = L.not (IM.null transientMap)
      env = Env cc alloc frame Nothing
      start = L.reverse (L.append (prologue frame) (receiveParams env params))
   in case L.foldEither (emitBlock live env hasDeferred transientMap) (EmitState (Layout.Blocks IM.empty start) 0) blocks of
        Left err -> Left err
        Right (EmitState rev callBlocks) ->
          if hasDeferred && callBlocks /= IM.size transientMap
            then Left "transient frame map contains unknown block label"
            else case Layout.positionBranches (Layout.fallthrough (Layout.threadJumps rev)) of
              Left err -> Left err
              Right code -> L.mapEither (\_ -> code) (Verify.verifyPositionedSaved cc saved hasDeferred code)

-- Closed sets of cold slow-path runtime helpers eligible for multi-site or
-- cyclic shrink-wrapping. Bump fallback allocation helpers are only admitted
-- inside blocks whose incoming edges are exclusively Bump failure edges.
coldRuntimeCallees :: Set String
coldRuntimeCallees =
  S.fromList
    compareString
    [ "mlf.force.deferred",
      "mlf_force",
      "mlf_add_int",
      "mlf_sub_int",
      "mlf_eq_int",
      "mlf_lt_int",
      "mlf_prim2",
      "mlf_tag",
      "mlf_field",
      "mlf_wb_slot_slow",
      "mlf_match_failure",
      "mlf_bounds_failure",
      "mlf.env.check",
      "mlf_env_set"
    ]

bumpFallbackCallees :: Set String
bumpFallbackCallees =
  S.fromList
    compareString
    [ "mlf.construct.1",
      "mlf.construct.2",
      "mlf.construct.3",
      "mlf.construct.4",
      "mlf.construct.5",
      "mlf.construct.6",
      "mlf.construct.7",
      "mlf.construct.wide",
      "mlf_constructor_new",
      "mlf.thunk.inline",
      "mlf.application.inline",
      "mlf.closure.inline",
      "mlf.closure.multi.inline",
      "mlf.allocate.thunk",
      "mlf.allocate.closure",
      "mlf.allocate.thunk.fill.1",
      "mlf.allocate.thunk.fill.2",
      "mlf.allocate.thunk.fill.3",
      "mlf.allocate.thunk.fill.4",
      "mlf.allocate.thunk.fill.5",
      "mlf.allocate.thunk.fill.6",
      "mlf.allocate.thunk.fill.7",
      "mlf.closure.capture.1",
      "mlf.closure.capture.2",
      "mlf.closure.capture.3",
      "mlf.closure.capture.4",
      "mlf.closure.capture.5",
      "mlf.closure.capture.6",
      "mlf.closure.capture.7"
    ]

data DedupSuccs = DedupSuccs [Int] !Int

dedupSuccs :: [Int] -> DedupSuccs
dedupSuccs succs = case succs of
  [] -> DedupSuccs [] 0
  [a] -> DedupSuccs [a] 1
  [a, b] -> if a == b then DedupSuccs [a] 1 else DedupSuccs [a, b] 2
  _ ->
    let step (seen, rev, count) s =
          if IS.member s seen
            then (seen, rev, count)
            else
              let nextSeen = IS.insert s seen
                  nextRev = s : rev
                  nextCount = count + 1
               in seq nextSeen (seq nextRev (seq nextCount (nextSeen, nextRev, nextCount)))
     in case L.foldlStrict step (IS.empty, [], 0) succs of
          (_, rev, count) -> DedupSuccs (L.reverse rev) count

data DeferBlockScan = DeferBlockScan !Int !Bool !Bool !(Maybe (Int, Int)) !Bool

data DeferCfg
  = DeferCfg
      !Int
      !(IntMap [Int])
      !(IntMap Int)
      !(IntMap [Int])
      !IntSet
      !IntSet
      !IntSet
      !IntSet
      !Int
      !Int
      !Bool

data TarjanFrame = TarjanFrame !Int !Int [Int]

data TarjanState = TarjanState !Int !(IntMap Int) !(IntMap Int) !IntSet [Int] !IntSet

data TarjanResult = TarjanResult !Int !IntSet

tarjanCyclic :: Int -> IntMap [Int] -> TarjanResult
tarjanCyclic first succMap =
  let popScc root members count onStack sccStack cyclic =
        seq
          count
          ( case sccStack of
              [] -> (onStack, [], cyclic)
              x : xs ->
                let nextOn = IS.delete x onStack
                    nextMembers = x : members
                    nextCount = count + 1
                 in seq
                      nextOn
                      ( seq
                          nextMembers
                          ( if x == root
                              then
                                let nextCyclic =
                                      if nextCount >= 2
                                        then L.foldlStrict (\s m -> let s' = IS.insert m s in seq s' s') cyclic nextMembers
                                        else cyclic
                                 in seq nextCyclic (nextOn, xs, nextCyclic)
                              else popScc root nextMembers nextCount nextOn xs cyclic
                          )
                      )
          )
      go state@(TarjanState nextIdx idxMap lowMap onStack sccStack cyclic) stack = case stack of
        [] -> TarjanResult (IM.size idxMap) cyclic
        TarjanFrame v idxV rem : above -> case rem of
          [] ->
            let lowV = IM.findWithDefault idxV v lowMap
                (on1, scc1, cyc1) =
                  if lowV == idxV
                    then popScc v [] 0 onStack sccStack cyclic
                    else (onStack, sccStack, cyclic)
                low1 = case above of
                  [] -> lowMap
                  TarjanFrame p idxP _ : _ ->
                    let lowP = IM.findWithDefault idxP p lowMap
                        best = L.min lowP lowV
                     in seq best (IM.insert p best lowMap)
             in seq low1 (seq on1 (seq scc1 (seq cyc1 (go (TarjanState nextIdx idxMap low1 on1 scc1 cyc1) above))))
          w : more ->
            let stay = TarjanFrame v idxV more : above
             in if w == v
                  then
                    let cyc1 = IS.insert v cyclic
                     in seq cyc1 (go (TarjanState nextIdx idxMap lowMap onStack sccStack cyc1) stay)
                  else case IM.lookup w idxMap of
                    Nothing ->
                      let idxW = nextIdx
                          next1 = nextIdx + 1
                          idxMap1 = seq idxW (IM.insert w idxW idxMap)
                          lowMap1 = seq idxW (IM.insert w idxW lowMap)
                          on1 = IS.insert w onStack
                          scc1 = w : sccStack
                          wSuccs = IM.findWithDefault [] w succMap
                          pushed = TarjanFrame w idxW wSuccs : stay
                       in seq
                            idxMap1
                            ( seq
                                lowMap1
                                ( seq
                                    on1
                                    ( seq
                                        scc1
                                        (go (TarjanState next1 idxMap1 lowMap1 on1 scc1 cyclic) pushed)
                                    )
                                )
                            )
                    Just idxW ->
                      if IS.member w onStack
                        then
                          let lowV = IM.findWithDefault idxV v lowMap
                              best = L.min lowV idxW
                              lowMap1 = seq best (IM.insert v best lowMap)
                           in seq lowMap1 (go (TarjanState nextIdx idxMap lowMap1 onStack sccStack cyclic) stay)
                        else go state stay
      initIdx = IM.singleton first 0
      initLow = IM.singleton first 0
      initOn = IS.singleton first
      initStack = [TarjanFrame first 0 (IM.findWithDefault [] first succMap)]
   in go (TarjanState 1 initIdx initLow initOn [first] IS.empty) initStack

hasHotExit :: Int -> IntMap [Int] -> IntSet -> IntSet -> Bool
hasHotExit first succMap callBlocks exitBlocks =
  let go seen todo = case todo of
        [] -> False
        b : rest ->
          if IS.member b seen
            then go seen rest
            else
              let nextSeen = IS.insert b seen
               in seq
                    nextSeen
                    ( if IS.member b callBlocks
                        then go nextSeen rest
                        else
                          if IS.member b exitBlocks
                            then True
                            else
                              let nextTodo = L.foldlStrict (\xs s -> s : xs) rest (IM.findWithDefault [] b succMap)
                               in seq nextTodo (go nextSeen nextTodo)
                    )
   in go IS.empty [first]

data DeferKind = NoDefer | DeferSingle !Int | DeferMulti

data DeferPre = DeferPre !Int !Int !Bool !Bool !Bool

-- Keep ABIWin64 production functions on normal entry frames (COFF64 currently
-- has no .pdata/.xdata unwind descriptors for interior transient frames).
-- Runs a zero-allocation linear pre-filter and a single-pass forward-DAG fast
-- path before falling back to full DeferCfg + Tarjan for cyclic/out-of-order CFGs.
deferKind :: CallingConv -> MachineFunction -> DeferKind
deferKind cc (MachineFunction _ _ params _ blocks) = case cc of
  ABIWin64 -> NoDefer
  ABISysV64 -> case blocks of
    [] -> NoDefer
    [_] -> NoDefer
    MachineBlock first firstBody _ : restBlocks ->
      let empty = emptyFrame ABISysV64 params
          isCold target = case target of
            Symbol name -> S.member compareString name coldRuntimeCallees
            _ -> False
          isBumpFallback target = case target of
            Symbol name -> S.member compareString name bumpFallbackCallees
            _ -> False
          preFirst bad inst =
            if bad
              then True
              else case inst of
                FrameIndex _ _ _ -> True
                Call _ _ _ -> True
                Tail _ args -> L.not (canTail empty args)
                _ -> False
          preInst label state@(DeferPre calls singleLbl allCold allColdOrBump bad) inst =
            if bad
              then state
              else case inst of
                FrameIndex _ _ _ -> DeferPre calls singleLbl allCold allColdOrBump True
                Call _ target args ->
                  let nextCalls = calls + 1
                      nextSingle = if calls == 0 then label else singleLbl
                      over = nextCalls > 24 || argumentBytes ABISysV64 args > maxDeferredOutgoingBytes
                      coldHit = isCold target
                      nextCold = allCold && coldHit
                      nextColdOrBump = allColdOrBump && (coldHit || isBumpFallback target)
                   in DeferPre nextCalls nextSingle nextCold nextColdOrBump over
                Tail _ args ->
                  if canTail empty args then state else DeferPre calls singleLbl allCold allColdOrBump True
                _ -> state
          preBlock state@(DeferPre _ _ _ _ bad) (MachineBlock label body _) =
            if bad then state else L.foldlStrict (preInst label) state body
       in if L.foldlStrict preFirst False firstBody
            then NoDefer
            else case L.foldlStrict preBlock (DeferPre 0 first True True False) restBlocks of
              DeferPre preCalls preSingle preAllCold preAllColdOrBump preBad ->
                if preBad || preCalls < 1 || preCalls > 24 || (preCalls >= 2 && L.not preAllColdOrBump)
                  then NoDefer
                  else
                    let slowFallback =
                          let scanInst (DeferBlockScan calls hasExit bad bumpEdge _) inst = case inst of
                                FrameIndex _ _ _ -> DeferBlockScan calls hasExit True bumpEdge False
                                Call _ _ args ->
                                  let over = argumentBytes ABISysV64 args > maxDeferredOutgoingBytes
                                   in DeferBlockScan (calls + 1) hasExit (bad || over) bumpEdge False
                                Tail _ args ->
                                  let ok = canTail empty args
                                   in DeferBlockScan calls (hasExit || ok) (bad || L.not ok) bumpEdge False
                                Return _ -> DeferBlockScan calls True bad bumpEdge False
                                Bump _ _ _ yes no -> DeferBlockScan calls hasExit bad (Just (yes, no)) True
                                _ -> DeferBlockScan calls hasExit bad bumpEdge False
                              scanBlock cfg@(DeferCfg count succMap distMap preds callBlocks exitBlocks bumpNo nonBumpNo totalCalls singleSite invalid) (MachineBlock label body succs) =
                                if invalid
                                  then cfg
                                  else case L.foldlStrict scanInst (DeferBlockScan 0 False False Nothing False) body of
                                    DeferBlockScan bCalls hasExit bBad bumpEdge endsWithBump ->
                                      let nextCalls = totalCalls + bCalls
                                          nextInvalid = bBad || nextCalls > 24 || IM.member label succMap
                                       in if nextInvalid
                                            then DeferCfg (count + 1) succMap distMap preds callBlocks exitBlocks bumpNo nonBumpNo nextCalls singleSite True
                                            else case dedupSuccs succs of
                                              DedupSuccs uniqSuccs distCnt ->
                                                let succMap1 = seq uniqSuccs (IM.insert label uniqSuccs succMap)
                                                    distMap1 = seq distCnt (IM.insert label distCnt distMap)
                                                    addPred m t =
                                                      let prev = IM.findWithDefault [] t m
                                                          ps = label : prev
                                                       in seq prev (seq ps (IM.insert t ps m))
                                                    preds1 = L.foldlStrict addPred preds uniqSuccs
                                                    callBlocks1 = if bCalls > 0 then IS.insert label callBlocks else callBlocks
                                                    exitBlocks1 = if hasExit then IS.insert label exitBlocks else exitBlocks
                                                    nextSingle = if bCalls > 0 && totalCalls == 0 then label else singleSite
                                                    (bumpNo1, nonBumpNo1) = case (endsWithBump, bumpEdge, succs) of
                                                      (True, Just (y, n), [a, b]) ->
                                                        if y == a && n == b && y /= n
                                                          then (IS.insert n bumpNo, IS.insert y nonBumpNo)
                                                          else (bumpNo, L.foldlStrict (\s t -> IS.insert t s) nonBumpNo uniqSuccs)
                                                      _ -> (bumpNo, L.foldlStrict (\s t -> IS.insert t s) nonBumpNo uniqSuccs)
                                                 in seq
                                                      succMap1
                                                      ( seq
                                                          distMap1
                                                          ( seq
                                                              preds1
                                                              ( seq
                                                                  callBlocks1
                                                                  ( seq
                                                                      exitBlocks1
                                                                      ( seq
                                                                          bumpNo1
                                                                          ( seq
                                                                              nonBumpNo1
                                                                              (DeferCfg (count + 1) succMap1 distMap1 preds1 callBlocks1 exitBlocks1 bumpNo1 nonBumpNo1 nextCalls nextSingle False)
                                                                          )
                                                                      )
                                                                  )
                                                              )
                                                          )
                                                      )
                              initCfg = DeferCfg 0 IM.empty IM.empty IM.empty IS.empty IS.empty IS.empty (IS.singleton first) 0 first False
                           in case L.foldlStrict scanBlock initCfg blocks of
                                DeferCfg blockCount succMap distMap preds callBlocks exitBlocks bumpNo nonBumpNo totalCalls singleSite invalid ->
                                  if invalid || totalCalls < 1 || totalCalls > 24 || IS.member first callBlocks
                                    then NoDefer
                                    else case tarjanCyclic first succMap of
                                      TarjanResult reachableCount cyclicBlocks ->
                                        if reachableCount /= blockCount
                                          then NoDefer
                                          else
                                            if totalCalls == 1 && L.not (IS.member singleSite cyclicBlocks)
                                              then DeferSingle singleSite
                                              else
                                                if L.not (hasHotExit first succMap callBlocks exitBlocks)
                                                  then NoDefer
                                                  else
                                                    let pureBumpNo = IS.difference bumpNo nonBumpNo
                                                        coldCallee label target = case target of
                                                          Symbol name ->
                                                            S.member compareString name coldRuntimeCallees
                                                              || (IS.member label pureBumpNo && S.member compareString name bumpFallbackCallees)
                                                          _ -> False
                                                        blockCallsCold label body =
                                                          L.all
                                                            ( \inst -> case inst of
                                                                Call _ target _ -> coldCallee label target
                                                                _ -> True
                                                            )
                                                            body
                                                        predBranches p = IM.findWithDefault 0 p distMap >= 2
                                                        checkCallBlock (MachineBlock label body _) =
                                                          if L.not (IS.member label callBlocks)
                                                            then True
                                                            else
                                                              label
                                                                /= first
                                                                && blockCallsCold label body
                                                                && (L.not (IS.member label cyclicBlocks) || L.all predBranches (IM.findWithDefault [] label preds))
                                                     in if L.all checkCallBlock blocks
                                                          then if totalCalls == 1 then DeferSingle singleSite else DeferMulti
                                                          else NoDefer
                        addSuccs seen1 label reach succs = case succs of
                          [] -> Just reach
                          s : more ->
                            if s == label || IS.member s seen1
                              then Nothing
                              else
                                let reach1 = IS.insert s reach
                                 in seq reach1 (addSuccs seen1 label reach1 more)
                        insertAll set xs = case xs of
                          [] -> set
                          x : more ->
                            let set1 = IS.insert x set
                             in seq set1 (insertAll set1 more)
                        goDagSingle seen reach rem = case rem of
                          [] ->
                            if IS.size seen == IS.size reach
                              then DeferSingle preSingle
                              else slowFallback
                          MachineBlock label _ succs : more ->
                            if IS.member label seen || L.not (IS.member label reach)
                              then slowFallback
                              else
                                let seen1 = IS.insert label seen
                                 in seq
                                      seen1
                                      ( case addSuccs seen1 label reach succs of
                                          Nothing -> slowFallback
                                          Just reach1 -> goDagSingle seen1 reach1 more
                                      )
                        goDagMulti seen reach hotReach bumpNo nonBumpNo bumpCalls foundExit rem = case rem of
                          [] ->
                            if IS.size seen /= IS.size reach
                              then slowFallback
                              else
                                if L.not foundExit
                                  then NoDefer
                                  else
                                    if preAllCold || IS.isSubsetOf bumpCalls (IS.difference bumpNo nonBumpNo)
                                      then DeferMulti
                                      else NoDefer
                          MachineBlock label body succs : more ->
                            if IS.member label seen || L.not (IS.member label reach)
                              then slowFallback
                              else
                                let seen1 = IS.insert label seen
                                 in seq
                                      seen1
                                      ( case addSuccs seen1 label reach succs of
                                          Nothing -> slowFallback
                                          Just reach1 ->
                                            let walkBody hasCall hasExit needBump isBump by bn insts = case insts of
                                                  [] ->
                                                    let isHot = IS.member label hotReach && L.not hasCall
                                                        foundExit1 = foundExit || (isHot && hasExit)
                                                        hotReach1 = if isHot && L.not foundExit1 then insertAll hotReach succs else hotReach
                                                        bumpCalls1 = if needBump then IS.insert label bumpCalls else bumpCalls
                                                     in seq
                                                          foundExit1
                                                          ( seq
                                                              hotReach1
                                                              ( seq
                                                                  bumpCalls1
                                                                  ( if preAllCold
                                                                      then goDagMulti seen1 reach1 hotReach1 bumpNo nonBumpNo bumpCalls1 foundExit1 more
                                                                      else case (isBump, succs) of
                                                                        (True, [a, b]) ->
                                                                          if by == a && bn == b && by /= bn
                                                                            then
                                                                              let b1 = IS.insert bn bumpNo
                                                                                  nb1 = IS.insert by nonBumpNo
                                                                               in seq b1 (seq nb1 (goDagMulti seen1 reach1 hotReach1 b1 nb1 bumpCalls1 foundExit1 more))
                                                                            else
                                                                              let nb1 = insertAll nonBumpNo succs
                                                                               in seq nb1 (goDagMulti seen1 reach1 hotReach1 bumpNo nb1 bumpCalls1 foundExit1 more)
                                                                        _ ->
                                                                          let nb1 = insertAll nonBumpNo succs
                                                                           in seq nb1 (goDagMulti seen1 reach1 hotReach1 bumpNo nb1 bumpCalls1 foundExit1 more)
                                                                  )
                                                              )
                                                          )
                                                  inst : rest -> case inst of
                                                    Call _ target _ ->
                                                      let nb = needBump || L.not (isCold target)
                                                       in seq nb (walkBody True hasExit nb False 0 0 rest)
                                                    Tail _ _ -> walkBody hasCall True needBump False 0 0 rest
                                                    Return _ -> walkBody hasCall True needBump False 0 0 rest
                                                    Bump _ _ _ yes no -> walkBody hasCall hasExit needBump True yes no rest
                                                    _ -> walkBody hasCall hasExit needBump False 0 0 rest
                                             in walkBody False False False False 0 0 body
                                      )
                        initSingle = IS.singleton first
                     in if preCalls == 1
                          then goDagSingle IS.empty initSingle blocks
                          else goDagMulti IS.empty initSingle initSingle IS.empty initSingle IS.empty False blocks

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

planFunctionWithSites :: CallingConv -> MachineFunction -> IntMap [Int] -> Ordered -> Crossings -> Either String (Plan, IntMap [IntSet])
planFunctionWithSites cc fn@(MachineFunction _ _ params _ blocks) _ sorted crossings@(Crossings acrossCall acrossDiv acrossRcx) =
  let calls = callsIn cc fn
      normal =
        let alloc = allocateOrdered cc sorted crossings
         in case buildPlanned cc calls fn alloc of
              Left err -> Left err
              Right frame -> Right (Plan alloc frame 0 IM.empty, IM.empty)
   in case deferKind cc fn of
        NoDefer -> normal
        kind -> case allocateOrdered cc sorted (Crossings IS.empty acrossDiv acrossRcx) of
          candidate@(Allocation homes 0 0) ->
            let siteLives =
                  if IS.null acrossCall
                    then emptySiteLives blocks
                    else case kind of
                      DeferSingle singleSite -> IM.singleton singleSite [acrossCall]
                      _ -> callSiteLiveThrough fn
                record mask v =
                  if mask < 0
                    then mask
                    else case lookupReg v homes of
                      Just (GP n) -> orInt mask (bit n)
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
                                                  let tmp = transientFrame cc (argumentBytes cc args) siteMask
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

planFunction :: CallingConv -> MachineFunction -> IntMap [Int] -> Ordered -> Crossings -> Either String Plan
planFunction cc fn preds sorted crossings =
  L.mapEither L.fst (planFunctionWithSites cc fn preds sorted crossings)

data Assigned = Assigned Ranges Plan

assignMachineWith :: CallingConv -> Verify.ReturnPolicy -> MachineFunction -> Either String Assigned
assignMachineWith cc policy fn =
  let finish live@(Ranges _ crossings) predecessors sorted = case planFunctionWithSites cc fn predecessors sorted crossings of
        Left err -> Left err
        Right (plan, siteLives) -> case plan of
          Plan alloc frame _ transientMap ->
            case Verify.verifyDeferredCallsWith cc fn siteLives live sorted alloc frame transientMap of
              Left err -> Left err
              Right () -> Right (Assigned live plan)
   in case Dense.prepare cc policy fn of
        Just (Dense.Dense live sorted predecessors) -> finish live predecessors sorted
        Nothing -> case Verify.verifyAnalysis cc policy fn of
          Left err -> Left err
          Right (Analysis live _ predecessors _ _) -> finish live predecessors (orderIntervals live)

emitAssigned :: MachineFunction -> Assigned -> Either String F.Positioned
emitAssigned fn (Assigned live (Plan alloc frame _ transient)) =
  emit live fn alloc frame transient

positionMachineWith :: CallingConv -> Verify.ReturnPolicy -> MachineFunction -> Either String F.Positioned
positionMachineWith cc policy fn = L.bindEither (assignMachineWith cc policy fn) (emitAssigned fn)

lowerPositionedWith :: CallingConv -> Verify.ReturnPolicy -> LowFunction -> Either String F.Positioned
lowerPositionedWith cc policy fn = case fn of
  LowFunction name _ _ _ _ ->
    L.mapLeft
      (\msg -> "native function " ++ name ++ ": " ++ msg)
      (L.bindEither (Select.selectFunction fn) (positionMachineWith cc policy))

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
