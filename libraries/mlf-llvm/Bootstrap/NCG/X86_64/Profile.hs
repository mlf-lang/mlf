-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Profile where

import qualified Bootstrap.Host as Host
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.NCG.StackMap as SM
import Bootstrap.NCG.X86_64.Alloc
import qualified Bootstrap.NCG.X86_64.Fixup as F
import Bootstrap.NCG.X86_64.Frame
import qualified Bootstrap.NCG.X86_64.Lower as Lower
import Bootstrap.NCG.X86_64.Machine
import qualified Bootstrap.NCG.X86_64.MachineVerify as Verify
import Bootstrap.NCG.X86_64.Physical
import qualified Bootstrap.NCG.X86_64.Select as Select
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

labels :: [String]
labels = ["select_ms", "allocate_ms", "registers_ms"]

-- Final instructions, static spill stores, static reloads, maximum
-- stack bytes including a conditionally created call frame.
data Measured = Measured [X64Inst] Int Int Int

demandList :: forall a. (a -> ()) -> [a] -> ()
demandList demand items = L.foldlStrict (\_ x -> demand x) () items

force :: forall a. a -> ()
force x = seq x ()

reg :: X64Reg -> ()
reg r = case r of
  R n -> force n
  E n -> force n
  XMM n -> force n
  VInt n -> force n
  VE n -> force n
  VFloat n -> force n

instruction :: X64Inst -> ()
instruction i = case i of
  XLabel a -> force a
  XJmp a -> force a
  XJcc c a -> seq c (force a)
  XCallSym s -> force (stringLength s)
  XJmpSym s -> force (stringLength s)
  XCallReg r -> reg r
  XJmpReg r -> reg r
  XRet -> ()
  XNop -> ()
  XUd2 -> ()
  XLeaSym d s -> seq (reg d) (force (stringLength s))
  XLoadGotSym d s -> seq (reg d) (force (stringLength s))
  XLea d b disp -> seq (reg d) (seq (reg b) (force disp))
  XLeaIdx d b idx sc disp -> seq (reg d) (seq (reg b) (seq (reg idx) (seq sc (force disp))))
  XPush r -> reg r
  XPop r -> reg r
  XMov d a -> seq (reg d) (reg a)
  XMovImm32 d n -> seq (reg d) (force n)
  XMovAbs d n -> seq (reg d) (force n)
  XLoad w d b disp -> seq w (seq (reg d) (seq (reg b) (force disp)))
  XStore w v b disp -> seq w (seq (reg v) (seq (reg b) (force disp)))
  XStoreImm w b disp n -> seq w (seq (reg b) (seq disp (force n)))
  XAdd d a -> seq (reg d) (reg a)
  XSub d a -> seq (reg d) (reg a)
  XAnd d a -> seq (reg d) (reg a)
  XOr d a -> seq (reg d) (reg a)
  XXor d a -> seq (reg d) (reg a)
  XCmp a b -> seq (reg a) (reg b)
  XCmpRM d b disp -> seq (reg d) (seq (reg b) (force disp))
  XSubRM d b disp -> seq (reg d) (seq (reg b) (force disp))
  XOrMR b disp s -> seq (reg b) (seq disp (reg s))
  XOrMRIdx b idx sc disp s -> seq (reg b) (seq (reg idx) (seq sc (seq disp (reg s))))
  XLoadIdx w v b i -> seq w (seq (reg v) (seq (reg b) (reg i)))
  XStoreIdx w v b i -> seq w (seq (reg v) (seq (reg b) (reg i)))
  XTest8 a b -> seq (reg a) (reg b)
  XTest a b -> seq (reg a) (reg b)
  XAddI d n -> seq (reg d) (force n)
  XSubI d n -> seq (reg d) (force n)
  XAndI d n -> seq (reg d) (force n)
  XOrI d n -> seq (reg d) (force n)
  XXorI d n -> seq (reg d) (force n)
  XCmpI a n -> seq (reg a) (force n)
  XTestI a n -> seq (reg a) (force n)
  XImul d a -> seq (reg d) (reg a)
  XImulI d a n -> seq (reg d) (seq (reg a) (force n))
  XNeg d -> reg d
  XNot d -> reg d
  XCqo -> ()
  XCdq -> ()
  XIdiv a -> reg a
  XImul1 a -> reg a
  XDiv a -> reg a
  XShlI d n -> seq (reg d) (force n)
  XShrI d n -> seq (reg d) (force n)
  XSarI d n -> seq (reg d) (force n)
  XShlCL d -> reg d
  XShrCL d -> reg d
  XSarCL d -> reg d
  XSetCC c d -> seq c (reg d)
  XCmov c d a -> seq c (seq (reg d) (reg a))
  XMovZX8 d a -> seq (reg d) (reg a)
  XMovZX16 d a -> seq (reg d) (reg a)
  XMovSX8 d a -> seq (reg d) (reg a)
  XMovSX16 d a -> seq (reg d) (reg a)
  XMovSXD d a -> seq (reg d) (reg a)
  XBsr d a -> seq (reg d) (reg a)
  XBsf d a -> seq (reg d) (reg a)
  XPopcnt d a -> seq (reg d) (reg a)
  XBswap d -> reg d
  XMovSD d a -> seq (reg d) (reg a)
  XAddSD d a -> seq (reg d) (reg a)
  XSubSD d a -> seq (reg d) (reg a)
  XMulSD d a -> seq (reg d) (reg a)
  XDivSD d a -> seq (reg d) (reg a)
  XSqrtSD d a -> seq (reg d) (reg a)
  XUcomisd a b -> seq (reg a) (reg b)
  XXorPD d a -> seq (reg d) (reg a)
  XAddSDM d b disp -> seq (reg d) (seq (reg b) (force disp))
  XSubSDM d b disp -> seq (reg d) (seq (reg b) (force disp))
  XMulSDM d b disp -> seq (reg d) (seq (reg b) (force disp))
  XDivSDM d b disp -> seq (reg d) (seq (reg b) (force disp))
  XUcomisdM a b disp -> seq (reg a) (seq (reg b) (force disp))
  XCvtsi2sd d a -> seq (reg d) (reg a)
  XCvttsd2si d a -> seq (reg d) (reg a)
  XMovqToXmm d a -> seq (reg d) (reg a)
  XMovqFromXmm d a -> seq (reg d) (reg a)

value :: Operand -> ()
value op = case op of
  Reg r -> reg r
  Literal n -> force n
  Symbol name -> force (stringLength name)

bindings :: [(Int, LowType)] -> ()
bindings xs = demandList (\(v, ty) -> seq v (force ty)) xs

actuals :: [(LowType, Operand)] -> ()
actuals xs = demandList (\(ty, a) -> seq ty (value a)) xs

virtualInst :: MachineInst -> ()
virtualInst i = case i of
  Native a -> instruction a
  Constant d bits -> seq (reg d) (force bits)
  Address d s -> seq (reg d) (force (stringLength s))
  Alu op d a b -> seq op (seq (reg d) (seq (reg a) (reg b)))
  AluImm op d a n -> seq op (seq (reg d) (seq (reg a) (force n)))
  ShiftImm op d a n -> seq op (seq (reg d) (seq (reg a) (force n)))
  ShiftVar op d a b -> seq op (seq (reg d) (seq (reg a) (reg b)))
  DivRem op d a b -> seq op (seq (reg d) (seq (reg a) (reg b)))
  Overflow op d f a b -> seq op (seq (reg d) (seq (reg f) (seq (reg a) (reg b))))
  OverflowImm op d f a imm -> seq op (seq (reg d) (seq (reg f) (seq (reg a) (force imm))))
  FAlu op d a b -> seq op (seq (reg d) (seq (reg a) (reg b)))
  Unary op d a -> seq op (seq (reg d) (reg a))
  ICmp c d a b -> seq c (seq (reg d) (seq (reg a) (reg b)))
  ICmpImm c d a n -> seq c (seq (reg d) (seq (reg a) (force n)))
  FCmp eq d a b -> seq eq (seq (reg d) (seq (reg a) (reg b)))
  SelectVal d p a b -> seq (reg d) (seq (reg p) (seq (reg a) (reg b)))
  SelectCmp c d ca cb a b -> seq c (seq (reg d) (seq (reg ca) (seq (reg cb) (seq (reg a) (reg b)))))
  SelectCmpImm c d ca n a b -> seq c (seq (reg d) (seq (reg ca) (seq n (seq (reg a) (reg b)))))
  SelectTestImm c d ca n a b -> seq c (seq (reg d) (seq (reg ca) (seq n (seq (reg a) (reg b)))))
  Load w d b disp -> seq w (seq (reg d) (seq (reg b) (force disp)))
  Store w v b disp -> seq w (seq (reg v) (seq (reg b) (force disp)))
  StoreImm w b disp n -> seq w (seq (reg b) (seq disp (force n)))
  BranchNZ p y n -> seq (reg p) (seq y (force n))
  BranchOverflow op d a b y n -> seq op (seq (reg d) (seq (reg a) (seq (reg b) (seq y (force n)))))
  BranchOverflowImm op d a imm y n -> seq op (seq (reg d) (seq (reg a) (seq imm (seq y (force n)))))
  BranchCmp c a b y n -> seq c (seq (reg a) (seq (reg b) (seq y (force n))))
  BranchFCmp c a b y n -> seq c (seq (reg a) (seq (reg b) (seq y (force n))))
  BranchCmpImm c a imm y n -> seq c (seq (reg a) (seq imm (seq y (force n))))
  BranchTestImm c a imm y n -> seq c (seq (reg a) (seq imm (seq y (force n))))
  JumpIfEq a b t -> seq (reg a) (seq (reg b) (force t))
  JumpIfEqImm a imm t -> seq (reg a) (seq imm (force t))
  Bump d bytes mask y n -> seq (reg d) (seq bytes (seq mask (seq y (force n))))
  FrameIndex d n a -> seq (reg d) (seq n (force a))
  Parallel moves -> demandList (\(d, x) -> seq (reg d) (value x)) moves
  Call results fn args -> seq (bindings results) (seq (value fn) (actuals args))
  Tail fn args -> seq (value fn) (actuals args)
  Return args -> actuals args

block :: MachineBlock -> ()
block (MachineBlock label body successors) =
  seq label (seq (demandList virtualInst body) (demandList force successors))

selected :: MachineFunction -> ()
selected (MachineFunction name public params results blocks) =
  seq (stringLength name) (seq public (seq (bindings params) (seq (demandList force results) (demandList block blocks))))

frame :: Frame -> ()
frame (Frame cc regs local base offsets incoming hasFP _) =
  let saved = demandList reg regs
      slots = L.foldlStrict (\prev (_, v) -> seq prev (force v)) () (IM.toList offsets)
   in seq cc (seq saved (seq local (seq base (seq slots (seq incoming (force hasFP))))))

home :: Home -> ()
home h = case h of
  GP n -> force n
  FP n -> force n
  Spill n -> force n

assigned :: Lower.Assigned -> ()
assigned (Lower.Assigned (Ranges intervals (Crossings acrossCall acrossDiv acrossRcx)) (Lower.Plan (Allocation homes slots saved savedFP) normal mask transient)) =
  let live = case intervals of
        Sparse table -> L.foldlStrict (\prev (_, x) -> seq prev (force x)) () (IM.toList table)
        Indexed _ _ get -> force get
      crossed = seq (IS.size acrossCall) (seq (IS.size acrossDiv) (IS.size acrossRcx))
      ready = case homes of
        Sparse table -> L.foldlStrict (\prev (_, h) -> seq prev (home h)) () (IM.toList table)
        Indexed _ _ get -> force get
      transientForced =
        L.foldlStrict (\prev (_, fs) -> seq prev (demandList frame fs)) () (IM.toList transient)
      frames = seq (frame normal) transientForced
   in seq live (seq crossed (seq ready (seq slots (seq saved (seq savedFP (seq mask frames))))))

-- Count accesses in the allocator's spill interval [low, high) off RSP.
data Counts = Counts !Int !Int

count :: Int -> Int -> Counts -> X64Inst -> Counts
count low high counts@(Counts stores loads) i =
  let isRsp b = case b of
        R 4 -> True
        _ -> False
      inRange off = off >= low && off < high
   in seq
        (instruction i)
        ( case i of
            XStore 64 _ base off ->
              if isRsp base && inRange off then Counts (stores + 1) loads else counts
            XLoad 64 _ base off ->
              if isRsp base && inRange off then Counts stores (loads + 1) else counts
            XStoreImm 64 base off _ ->
              if isRsp base && inRange off then Counts (stores + 1) loads else counts
            XCmpRM _ base off ->
              if isRsp base && inRange off then Counts stores (loads + 1) else counts
            XAddSDM _ base off ->
              if isRsp base && inRange off then Counts stores (loads + 1) else counts
            XSubSDM _ base off ->
              if isRsp base && inRange off then Counts stores (loads + 1) else counts
            XMulSDM _ base off ->
              if isRsp base && inRange off then Counts stores (loads + 1) else counts
            XDivSDM _ base off ->
              if isRsp base && inRange off then Counts stores (loads + 1) else counts
            XUcomisdM _ base off ->
              if isRsp base && inRange off then Counts stores (loads + 1) else counts
            _ -> counts
        )

measure :: Lower.Assigned -> [X64Inst] -> Measured
measure (Lower.Assigned _ (Lower.Plan (Allocation _ slots _ _) normal _ transient)) code =
  let low = spillOffset normal 0
      high = spillOffset normal slots
      maxTransient =
        L.foldlStrict
          (\best (_, fs) -> L.foldlStrict (\m f -> let s = frameSize f in seq s (L.max m s)) best fs)
          0
          (IM.toList transient)
      peak = frameSize normal + maxTransient
      counters = L.foldlStrict (count low high) (Counts 0 0) code
   in case counters of
        Counts stores loads -> Measured code stores loads peak

measured :: Measured -> ()
measured (Measured _ stores loads peak) = seq stores (seq loads (force peak))

profilePositionedWith :: CallingConv -> Verify.ReturnPolicy -> Maybe Host.PhaseProfile -> LowFunction -> IO (Either String (Measured, F.Positioned))
profilePositionedWith cc policy profile low = profileInput cc policy profile (SM.ordinaryInput low)

profileInput :: CallingConv -> Verify.ReturnPolicy -> Maybe Host.PhaseProfile -> SM.Input -> IO (Either String (Measured, F.Positioned))
profileInput cc policy profile input = case SM.inputFunction input of
  low@(LowFunction name _ _ _ _) -> do
    let failAt msg = ioReturn (Left ("native function " ++ name ++ ": " ++ msg))
    selection <- Host.phaseValue profile "select_ms" (Host.phaseEither selected) (Select.selectFunction low)
    case selection of
      Left err -> failAt err
      Right machine -> do
        allocation <- Host.phaseValue profile "allocate_ms" (Host.phaseEither (\a -> assigned (L.fst a))) (Lower.assignForEmission cc policy machine)
        case allocation of
          Left err -> failAt err
          Right (plan, emit) -> do
            let result = L.mapEither (\ready -> (measure plan (F.stream ready), ready)) (emit input)
            finished <- Host.phaseValue profile "registers_ms" (Host.phaseEither (\(metric, _) -> measured metric)) result
            case finished of
              Left err -> failAt err
              Right output -> ioReturn (Right output)

profilePositionedFor :: CallingConv -> (String -> Maybe [LowType]) -> Maybe Host.PhaseProfile -> LowFunction -> IO (Either String (Measured, F.Positioned))
profilePositionedFor cc privateDualTypes = profilePositionedWith cc (Verify.StrictReturns privateDualTypes)

profileMachineFor :: CallingConv -> (String -> Maybe [LowType]) -> Maybe Host.PhaseProfile -> LowFunction -> IO (Either String Measured)
profileMachineFor cc privateDualTypes profile low = do
  result <- profilePositionedFor cc privateDualTypes profile low
  ioReturn (L.mapEither L.fst result)
