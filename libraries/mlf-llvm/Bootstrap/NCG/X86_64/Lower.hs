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

-- Signed overflow arithmetic: add/sub/imul + seto + movzx.
-- Uses R10 for result and E11 for canonical 0/1 flag to avoid any aliasing.
lowerOverflow :: Env -> OverflowOp -> X64Reg -> X64Reg -> X64Reg -> X64Reg -> [X64Inst]
lowerOverflow env op d f a b =
  let opRR = case op of
        MOAdd -> XAdd
        MOSub -> XSub
        MOMul -> XImul
      loadA = case place env a of
        Register pa -> [XMov r10 pa]
        Stack off -> [XLoad 64 r10 rsp off]
      (loadB, rb) = case place env b of
        Register pb -> ([], pb)
        Stack off -> ([XLoad 64 r11 rsp off], r11)
   in L.concat
        [ loadA,
          loadB,
          [opRR r10 rb, XSetCC CO (E 11), XMovZX8 (E 11) (E 11)],
          storeGP env d r10,
          storeGP env f (E 11)
        ]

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
      Reload xb cb ->
        L.concat
          [ ca,
            cb,
            [XCmp xa xb, XSetCC cond (E 10), XMovZX8 (E 10) (E 10)],
            storeGP env d (E 10)
          ]

lowerICmpImm :: Env -> Cond -> X64Reg -> X64Reg -> Int -> [X64Inst]
lowerICmpImm env cond d a imm =
  case reloadGP env 0 a of
    Reload xa ca ->
      L.concat
        [ ca,
          [XCmpI xa imm, XSetCC cond (E 10), XMovZX8 (E 10) (E 10)],
          storeGP env d (E 10)
        ]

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
      let t0 = scratchGP d 0
          t1 = scratchGP d 1
          testP = case reloadGP env 0 p of
            Reload xp cp -> L.append cp [XTest xp xp]
          loadA = case place env a of
            Register pa -> [XMov t0 (view a pa)]
            Stack offA -> [XLoad 64 r10 rsp offA]
          loadB = case place env b of
            Register pb -> [XMov t1 (view b pb)]
            Stack offB -> [XLoad 64 r11 rsp offB]
       in L.concat [testP, loadA, loadB, [XCmov CE t0 t1], storeGP env d t0]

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
lowerBump :: Env -> X64Reg -> Int -> Int -> Int -> Int -> Either String [X64Inst]
lowerBump env d bytes maskBits yes no =
  if L.not (validBump bytes maskBits && yes /= no)
    then Left "invalid nursery bump"
    else
      let bitmapTail =
            [ XMov r11 rcx,
              XShrI r11 10,
              XLoad 64 r10 r10 24,
              XLeaIdx r10 r10 r11 8 0,
              XShrI rcx 4,
              XMovImm32 (E 11) maskBits,
              XShlCL r11,
              XLoad 64 rcx r10 0,
              XOr r11 rcx,
              XStore 64 r11 r10 0,
              XJmp yes
            ]
          boundaryCheck =
            if maskBits == 1
              then []
              else
                [ XMov r11 rcx,
                  XShrI r11 4,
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
                        XLoad 64 r11 r10 8,
                        XSub r11 raw,
                        XCmpI r11 bytes,
                        XJcc CB no,
                        XMov rcx raw,
                        XLoad 64 r11 r10 16,
                        XSub rcx r11
                      ],
                      boundaryCheck,
                      [ XLea r11 raw bytes,
                        XStore 64 r11 r10 0
                      ],
                      bitmapTail
                    ]
                )
            Stack off ->
              Right
                ( L.concat
                    [ [ XLeaSym r10 "mlf_nursery_fast",
                        XLoad 64 rcx r10 0,
                        XLoad 64 r11 r10 8,
                        XSub r11 rcx,
                        XCmpI r11 bytes,
                        XJcc CB no,
                        XStore 64 rcx rsp off,
                        XLoad 64 r11 r10 16,
                        XSub rcx r11
                      ],
                      boundaryCheck,
                      [ XLoad 64 r11 rsp off,
                        XAddI r11 bytes,
                        XStore 64 r11 r10 0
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
  FAlu op d a b -> Right (lowerFAlu env op d a b)
  Unary op d a -> Right (lowerUnary env op d a)
  ICmp cond d a b -> Right (lowerICmp env cond d a b)
  ICmpImm cond d a imm -> Right (lowerICmpImm env cond d a imm)
  FCmp isEq d a b -> Right (lowerFCmp env isEq d a b)
  SelectVal d p a b -> Right (lowerSelect env d p a b)
  Load w d base disp -> Right (lowerLoad env w d base disp)
  Store w val base disp -> Right (lowerStore env w val base disp)
  BranchNZ p yes no -> case reloadGP env 0 p of
    Reload xp cp -> Right (L.append cp [XTest xp xp, XJcc CNE yes, XJmp no])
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
  Call results target args -> Right (invoke env False target args results)
  Tail target args -> Right (invoke env True target args [])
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

foldTests :: Ranges -> [MachineInst] -> [MachineInst]
foldTests live code = L.reverse (go [] code)
  where
    push acc x rest =
      let next = x : acc
       in seq next (go next rest)
    go acc stream = case stream of
      [] -> acc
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

emitBlock :: Ranges -> Env -> Layout.Blocks -> MachineBlock -> Either String Layout.Blocks
emitBlock live env (Layout.Blocks hops acc) (MachineBlock label body _) =
  let start = XLabel label : acc
      ops = foldTests live body
   in case L.foldEither (emitInst env) start ops of
        Left err -> Left err
        Right rev -> Right (Layout.finishBlock hops rev)

emit :: Ranges -> MachineFunction -> Allocation -> Frame -> Maybe Frame -> Either String F.Positioned
emit live (MachineFunction _ _ params _ blocks) alloc frame@(Frame cc _ _ _ _ _ _) transient =
  let env = Env cc alloc frame transient
      start = L.reverse (L.append (prologue frame) (receiveParams env params))
   in case L.foldEither (emitBlock live env) (Layout.Blocks IM.empty start) blocks of
        Left err -> Left err
        Right rev -> case Layout.positionBranches (Layout.fallthrough (Layout.threadJumps rev)) of
          Left err -> Left err
          Right code -> L.mapEither (\_ -> code) (Verify.verifyPositioned cc code)

canDefer :: CallingConv -> Calls -> MachineFunction -> IntMap [Int] -> Bool
canDefer cc calls (MachineFunction _ _ _ _ blocks) predecessors = case cc of
  ABIWin64 -> False
  ABISysV64 -> case calls of
    Single site -> case blocks of
      MachineBlock first _ _ : _ -> first /= site && L.not (Verify.cyclic predecessors site)
      [] -> False
    _ -> False

data Plan = Plan Allocation Frame Int (Maybe Frame)

planFunction :: CallingConv -> MachineFunction -> IntMap [Int] -> Ordered -> Crossings -> Either String Plan
planFunction cc fn predecessors sorted crossings@(Crossings acrossCall acrossDiv acrossRcx) =
  let calls = callsIn cc fn
      normal =
        let alloc = allocateOrdered cc sorted crossings
         in case buildPlanned cc calls fn alloc of
              Left err -> Left err
              Right frame -> Right (Plan alloc frame 0 Nothing)
      candidate = allocateOrdered cc sorted (Crossings IS.empty acrossDiv acrossRcx)
   in if L.not (canDefer cc calls fn predecessors)
        then normal
        else case candidate of
          Allocation homes 0 0 ->
            let record mask v = case lookupReg v homes of
                  Just (GP n) -> orInt mask (bit n)
                  _ -> 0 - 1
                mask = IS.foldl record 0 acrossCall
                tmp = transientFrame cc mask
                empty = Frame cc [] 0 0 IM.empty 0 False
             in if mask < 0 then normal else Right (Plan candidate empty mask (Just tmp))
          _ -> normal

data Assigned = Assigned Ranges Plan

assignMachineWith :: CallingConv -> Verify.ReturnPolicy -> MachineFunction -> Either String Assigned
assignMachineWith cc policy fn =
  let finish live@(Ranges _ crossings) predecessors sorted = case planFunction cc fn predecessors sorted crossings of
        Left err -> Left err
        Right plan -> case plan of
          Plan alloc _ saved _ ->
            case Verify.verifyOrdered cc saved sorted crossings alloc of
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
