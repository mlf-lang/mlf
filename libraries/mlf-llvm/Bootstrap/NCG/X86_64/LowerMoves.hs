-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.LowerMoves where

import Bootstrap.NCG.X86_64.Alloc
import Bootstrap.NCG.X86_64.Frame
import Bootstrap.NCG.X86_64.Machine
import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

data Env = Env CallingConv Allocation Frame (Maybe Frame)

data Source = At Place | Number Int | AddressOf String

-- Bool = True when transferring a floating-point value (selects scratchFP cc
-- vs R11 as cycle breaker while R10 always handles stack-to-stack 64-bit copies).
data Transfer = Transfer Place Source Bool

-- Static Register Place CAFs eliminate per-lookup Register/R/XMM heap cells.
placeR0 :: Place
placeR0 = Register rax

placeR1 :: Place
placeR1 = Register rcx

placeR2 :: Place
placeR2 = Register rdx

placeR3 :: Place
placeR3 = Register rbx

placeR4 :: Place
placeR4 = Register rsp

placeR5 :: Place
placeR5 = Register rbp

placeR6 :: Place
placeR6 = Register rsi

placeR7 :: Place
placeR7 = Register rdi

placeR8 :: Place
placeR8 = Register r8

placeR9 :: Place
placeR9 = Register r9

placeR10 :: Place
placeR10 = Register r10

placeR11 :: Place
placeR11 = Register r11

placeR12 :: Place
placeR12 = Register r12

placeR13 :: Place
placeR13 = Register r13

placeR14 :: Place
placeR14 = Register r14

placeR15 :: Place
placeR15 = Register r15

regPlaceR :: Int -> Place
regPlaceR n = case n of
  0 -> placeR0
  1 -> placeR1
  2 -> placeR2
  3 -> placeR3
  4 -> placeR4
  5 -> placeR5
  6 -> placeR6
  7 -> placeR7
  8 -> placeR8
  9 -> placeR9
  10 -> placeR10
  11 -> placeR11
  12 -> placeR12
  13 -> placeR13
  14 -> placeR14
  15 -> placeR15
  _ -> Register (R n)

placeXMM0 :: Place
placeXMM0 = Register xmm0

placeXMM1 :: Place
placeXMM1 = Register xmm1

placeXMM2 :: Place
placeXMM2 = Register xmm2

placeXMM3 :: Place
placeXMM3 = Register xmm3

placeXMM4 :: Place
placeXMM4 = Register xmm4

placeXMM5 :: Place
placeXMM5 = Register xmm5

placeXMM6 :: Place
placeXMM6 = Register xmm6

placeXMM7 :: Place
placeXMM7 = Register xmm7

placeXMM8 :: Place
placeXMM8 = Register xmm8

placeXMM9 :: Place
placeXMM9 = Register xmm9

placeXMM10 :: Place
placeXMM10 = Register xmm10

placeXMM11 :: Place
placeXMM11 = Register xmm11

placeXMM12 :: Place
placeXMM12 = Register xmm12

placeXMM13 :: Place
placeXMM13 = Register xmm13

placeXMM14 :: Place
placeXMM14 = Register xmm14

placeXMM15 :: Place
placeXMM15 = Register xmm15

regPlaceXMM :: Int -> Place
regPlaceXMM n = case n of
  0 -> placeXMM0
  1 -> placeXMM1
  2 -> placeXMM2
  3 -> placeXMM3
  4 -> placeXMM4
  5 -> placeXMM5
  6 -> placeXMM6
  7 -> placeXMM7
  8 -> placeXMM8
  9 -> placeXMM9
  10 -> placeXMM10
  11 -> placeXMM11
  12 -> placeXMM12
  13 -> placeXMM13
  14 -> placeXMM14
  15 -> placeXMM15
  _ -> Register (XMM n)

location :: Env -> Int -> Place
location (Env _ (Allocation homes _ _ _) frame _) v =
  case lookupReg v homes of
    Just (GP n) -> regPlaceR n
    Just (FP n) -> regPlaceXMM n
    Just (Spill i) -> Stack (spillOffset frame i)
    Nothing -> Register (VInt v)

place :: Env -> X64Reg -> Place
place env r = case virtualId r of
  Just v -> location env v
  Nothing -> case r of
    R n -> regPlaceR n
    XMM n -> regPlaceXMM n
    _ -> Register r

source :: Env -> Operand -> Source
source env operand = case operand of
  Reg v -> At (place env v)
  Literal n -> Number n
  Symbol s -> AddressOf s

regKey :: X64Reg -> Int
regKey reg = case reg of
  R n -> n
  E n -> n
  XMM n -> n + 16
  _ -> 64

same :: Place -> Place -> Bool
same a b = case a of
  Stack x -> case b of
    Stack y -> x == y
    _ -> False
  Register x -> case b of
    Register y -> regKey x == regKey y
    _ -> False

-- Materialize a 64-bit/32-bit/F64 constant. Modifies RFLAGS when
-- materializing 0 into a GP register via `xor e, e` (which also zero-extends
-- the upper 32 bits of the corresponding 64-bit register); callers must NEVER
-- invoke `constant` across a live RFLAGS window. Uses R10 as scratch when
-- materializing a non-zero F64 bit pattern.
constant :: X64Reg -> Int -> [X64Inst]
constant r n = case r of
  XMM _ ->
    if n == 0
      then [XXorPD r r]
      else L.append (constant r10 n) [XMovqToXmm r r10]
  E d ->
    if n == 0
      then let ed = physE d in [XXor ed ed]
      else [XMovImm32 r (andInt n 4294967295)]
  R d ->
    if n == 0
      then let ed = physE d in [XXor ed ed]
      else
        if n >= 0 && n <= 4294967295
          then [XMovImm32 (physE d) n]
          else
            if fitsImm32 n
              then [XMovImm32 r n]
              else [XMovAbs r n]
  _ -> []

registerCopy :: X64Reg -> X64Reg -> [X64Inst]
registerCopy d a =
  if regKey d == regKey a
    then []
    else case (d, a) of
      (XMM _, XMM _) -> [XMovSD d a]
      (R _, R _) -> [XMov d a]
      (E _, E _) -> [XMov d a]
      (R dn, E an) -> [XMov (physR dn) (physR an)]
      (E dn, R an) -> [XMov (physE dn) (physE an)]
      (XMM _, R _) -> [XMovqToXmm d a]
      (R _, XMM _) -> [XMovqFromXmm d a]
      (XMM _, E an) -> [XMovqToXmm d (physR an)]
      (E dn, XMM _) -> [XMovqFromXmm (physR dn) a]
      _ -> []

load :: X64Reg -> Source -> [X64Inst]
load d x = case x of
  At p -> case p of
    Register r -> registerCopy d r
    Stack off -> stackAccess True 64 d off
  Number n -> constant d n
  AddressOf name -> [XLeaSym d name]

-- Store a 64-bit word (or narrow ABI value) into [rsp + offset].
-- Uses R10 as scratch only, preserving R11 and scratchFP for cycle breaking.
storeSlot :: Int -> Source -> [X64Inst]
storeSlot offset x = case x of
  At p -> case p of
    Register r -> case r of
      XMM _ -> [XStore 64 r rsp offset]
      R _ -> [XStore 64 r rsp offset]
      E n -> [XStore 64 (physR n) rsp offset]
      _ -> []
    Stack srcOff ->
      if srcOff == offset
        then []
        else [XLoad 64 r10 rsp srcOff, XStore 64 r10 rsp offset]
  Number n ->
    if fitsImm32 n
      then [XStoreImm 64 rsp offset n]
      else L.append (constant r10 n) [XStore 64 r10 rsp offset]
  AddressOf name -> [XLeaSym r10 name, XStore 64 r10 rsp offset]

transfer :: Transfer -> [X64Inst]
transfer (Transfer d x _) = case d of
  Register r -> load r x
  Stack off -> storeSlot off x

reads :: Place -> Transfer -> Bool
reads p (Transfer _ x _) = case x of
  At a -> same a p
  _ -> False

needed :: Transfer -> Bool
needed t = case t of
  Transfer dst _ _ -> L.not (reads dst t)

replaceSource :: Place -> X64Reg -> Transfer -> Transfer
replaceSource old temp t = case t of
  Transfer d _ fp -> if reads old t then Transfer d (At (Register temp)) fp else t

appendRev :: forall a. [a] -> [a] -> [a]
appendRev acc xs = L.foldlStrict (\ys y -> y : ys) acc xs

mapStrict :: forall a b. (a -> b) -> [a] -> [b]
mapStrict f xs = L.reverse (L.foldlStrict (\acc x -> let y = f x in seq y (y : acc)) [] xs)

filterStrict :: forall a. (a -> Bool) -> [a] -> [a]
filterStrict keep xs = L.reverse (L.foldlStrict (\acc x -> if keep x then x : acc else acc) [] xs)

data SplitReady = NoReady | FoundReady [Transfer] Transfer [Transfer]

-- Strictly tail-recursive prefix scan avoiding non-tail L.break/L.span.
splitReady :: (Transfer -> Bool) -> [Transfer] -> [Transfer] -> SplitReady
splitReady isReady revBefore remaining =
  seq
    revBefore
    ( case remaining of
        [] -> NoReady
        op : after ->
          if isReady op
            then FoundReady revBefore op after
            else splitReady isReady (op : revBefore) after
    )

-- Strictly tail-recursive parallel move scheduler.
-- R10 handles stack-to-stack copies; R11 breaks GP or stack cycles;
-- fpScratch (XMM15 on SysV64, XMM5 on Win64) breaks floating-point cycles.
schedule :: X64Reg -> [Transfer] -> [X64Inst]
schedule fpScratch initial = L.reverse (go [] initial)
  where
    go rev todo =
      seq
        rev
        ( case todo of
            [] -> rev
            Transfer first _ isFP : _ ->
              let ready (Transfer dst _ _) = L.not (L.any (reads dst) todo)
               in case splitReady ready [] todo of
                    FoundReady revBefore op after ->
                      let rest = appendRev after revBefore
                       in seq rest (go (appendRev rev (transfer op)) rest)
                    NoReady ->
                      let temp = if isFP then fpScratch else r11
                          save = load temp (At first)
                          replaced = mapStrict (replaceSource first temp) todo
                       in seq replaced (go (appendRev rev save) replaced)
        )

transferPair :: X64Reg -> Transfer -> Transfer -> [X64Inst]
transferPair fpScratch a@(Transfer first _ fpA) b@(Transfer second _ fpB) =
  if L.not (needed a)
    then if needed b then transfer b else []
    else
      if L.not (needed b)
        then transfer a
        else
          if L.not (reads first b)
            then L.append (transfer a) (transfer b)
            else
              if L.not (reads second a)
                then L.append (transfer b) (transfer a)
                else
                  let temp = if fpA then fpScratch else r11
                   in L.concat [load temp (At first), transfer a, transfer (Transfer second (At (Register temp)) fpB)]

parallel :: X64Reg -> [Transfer] -> [X64Inst]
parallel fpScratch moves = case moves of
  [] -> []
  [a] -> if needed a then transfer a else []
  [a, b] -> transferPair fpScratch a b
  _ -> schedule fpScratch (filterStrict needed moves)

copyGroup :: Env -> [(X64Reg, Operand)] -> [X64Inst]
copyGroup env@(Env cc _ _ _) moves =
  parallel (scratchFP cc) (L.map (\(d, a) -> Transfer (place env d) (source env a) (floating d)) moves)

-- Normalize incoming narrow integer ABI register before parallel moves.
normalize :: Int -> LowType -> [X64Inst]
normalize n ty =
  let w = bitWidth ty
      e = E n
   in if w == 64
        then []
        else
          if w == 32
            then [XMov e e]
            else
              if w == 16
                then [XMovZX16 e e]
                else
                  if w == 8
                    then [XMovZX8 e e]
                    else [XAndI e 1]

-- Strict reverse accumulator for argument/parameter move pairing.
data RevMoves = RevMoves [X64Inst] [Transfer] [X64Inst]

pairMoves :: forall a. (RevMoves -> a -> Place -> RevMoves) -> [a] -> [Place] -> RevMoves
pairMoves step = go (RevMoves [] [] [])
  where
    go acc@(RevMoves e m l) xs slots =
      seq
        e
        ( seq
            m
            ( seq
                l
                ( case (xs, slots) of
                    (x : more, p : rest) -> go (step acc x p) more rest
                    _ -> acc
                )
            )
        )

-- Receive function entry parameters according to the active CallingConv.
-- Incoming stack args sit at [RSP_body + frameSize frame + 8 + off].
receiveParams :: Env -> [(Int, LowType)] -> [X64Inst]
receiveParams env@(Env cc _ frame _) bindings =
  let fpScratch = scratchFP cc
      step (RevMoves early moves late) (v, ty) loc =
        let dst = location env v
            fp = isDouble ty
         in case loc of
              Register r ->
                let pre = case r of
                      R n -> normalize n ty
                      _ -> []
                 in RevMoves (appendRev early pre) (Transfer dst (At loc) fp : moves) late
              Stack off ->
                let offset = frameSize frame + 8 + off
                    w = bitWidth ty
                    loadW = if w == 1 then 8 else w
                    prepare =
                      if fp
                        then [XLoad 64 fpScratch rsp offset]
                        else
                          if loadW == 64
                            then [XLoad 64 r10 rsp offset]
                            else
                              let base = [XLoad loadW (E 10) rsp offset]
                               in if w == 1 then L.append base [XAndI (E 10) 1] else base
                    srcReg = if fp then fpScratch else r10
                    put = transfer (Transfer dst (At (Register srcReg)) fp)
                 in RevMoves early moves (appendRev (appendRev late prepare) put)
   in case arguments cc (L.map L.snd bindings) of
        Arguments places _ -> case pairMoves step bindings places of
          RevMoves early moves late ->
            L.append (L.reverse early) (L.append (parallel fpScratch (L.reverse moves)) (L.reverse late))

-- Return register places: (RAX, RDX) for GP, (XMM0, XMM1) for FP.
returnPlaces :: Int -> Int -> [LowType] -> [Place]
returnPlaces g f types = case types of
  [] -> []
  ty : more ->
    if isDouble ty
      then Register (XMM (retFPReg f)) : returnPlaces g (f + 1) more
      else Register (R (retGPReg g)) : returnPlaces (g + 1) f more

-- Receive 0..2 call return values from (RAX, RDX) / (XMM0, XMM1).
receiveResults :: Env -> [(Int, LowType)] -> [X64Inst]
receiveResults env@(Env cc _ _ _) bindings =
  let step (RevMoves early moves late) (v, ty) loc =
        let dst = location env v
            pre = case loc of
              Register (R n) -> normalize n ty
              _ -> []
         in RevMoves (appendRev early pre) (Transfer dst (At loc) (isDouble ty) : moves) late
      places = returnPlaces 0 0 (L.map L.snd bindings)
   in case pairMoves step bindings places of
        RevMoves early moves _ -> L.append (L.reverse early) (parallel (scratchFP cc) (L.reverse moves))

-- Send 0..2 return values into (RAX, RDX) / (XMM0, XMM1).
sendReturns :: Env -> [(LowType, Operand)] -> [X64Inst]
sendReturns env@(Env cc _ _ _) values =
  let places = returnPlaces 0 0 (L.map L.fst values)
      mk (ty, op) loc = Transfer loc (source env op) (isDouble ty)
   in parallel (scratchFP cc) (L.zipWith mk values places)

-- Send call/tail arguments. Extra optional target transfer (to RAX for
-- indirect calls/tails) participates in the same parallel move group so
-- cycles between arg registers and the call target are resolved cleanly.
sendArgs :: Env -> Int -> [(LowType, Operand)] -> [Transfer] -> [X64Inst]
sendArgs env@(Env cc _ _ _) base args extra =
  let step (RevMoves early moves late) (ty, arg) loc =
        let x = source env arg
            fp = isDouble ty
         in case loc of
              Register _ -> RevMoves early (Transfer loc x fp : moves) late
              Stack off -> RevMoves (appendRev early (storeSlot (base + off) x)) moves late
   in case arguments cc (L.map L.fst args) of
        Arguments places _ -> case pairMoves step args places of
          RevMoves early moves _ ->
            L.append (L.reverse early) (parallel (scratchFP cc) (L.append extra (L.reverse moves)))

-- Only ordinary Calls may consume a transient frame. True Tails never wrap in
-- a transient frame, and functions with any demoted Tail stay entry-framed.
invoke :: Env -> Bool -> Operand -> [(LowType, Operand)] -> [(Int, LowType)] -> [X64Inst]
invoke env@(Env _ _ frame transient) tail target args results =
  let save code = case transient of
        Nothing -> code
        Just tmp -> if tail then code else L.append (prologue tmp) (L.append code (epilogue tmp))
      jump = tail && canTail frame args
      -- For a true tail call, stack arguments go to the caller's incoming area
      -- above the return address: frameSize frame + 8.
      stackBase = if jump then frameSize frame + 8 else 0
      finish callInst =
        if jump
          then L.append (epilogue frame) [callInst]
          else
            if tail
              then callInst : L.append (epilogue frame) [XRet]
              else callInst : receiveResults env results
   in case target of
        Symbol name ->
          let pass = sendArgs env stackBase args []
           in save (L.append pass (finish (if jump then XJmpSym name else XCallSym name)))
        _ ->
          -- RAX is never an argument register in either SysV64 or Win64,
          -- and epilogue never modifies RAX. Place indirect target in RAX
          -- via the parallel move group to handle any register cycles.
          let targetMove = [Transfer (Register rax) (source env target) False]
              pass = sendArgs env stackBase args targetMove
           in save (L.append pass (finish (if jump then XJmpReg rax else XCallReg rax)))
