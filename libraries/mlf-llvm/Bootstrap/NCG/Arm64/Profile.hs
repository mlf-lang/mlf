-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.Profile where

import qualified Bootstrap.Host as Host
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.Arm64.Alloc
import qualified Bootstrap.NCG.Arm64.Fixup as F
import Bootstrap.NCG.Arm64.Frame
import qualified Bootstrap.NCG.Arm64.Lower as Lower
import Bootstrap.NCG.Arm64.Physical
import qualified Bootstrap.NCG.Arm64.Select as Select
import Bootstrap.NCG.Machine
import qualified Bootstrap.NCG.MachineVerify as Verify
import qualified Bootstrap.NCG.StackMap as SM
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

labels :: [String]
labels = ["select_ms", "allocate_ms", "registers_ms"]

-- Final instructions, static spill stores, static reloads, maximum
-- stack bytes including a conditionally created call frame.
data Measured = Measured [A64Inst] Int Int Int

demandList :: forall a. (a -> ()) -> [a] -> ()
demandList demand items = L.foldlStrict (\_ x -> demand x) () items

force :: forall a. a -> ()
force x = seq x ()

reg :: A64Reg -> ()
reg r = case r of
  X n -> force n
  W n -> force n
  D n -> force n
  VInt n -> force n
  VW n -> force n
  VFloat n -> force n
  _ -> ()

-- Traversing just the list spine defers immediate calculations and
-- register lookups to the encoder. Exhaustive cases also catch new
-- instruction forms when the shared build checks incomplete patterns.
instruction :: A64Inst -> ()
instruction i = case i of
  ALabel a -> seq a ()
  AB a -> seq a ()
  ACond a b -> seq a (seq b ())
  ACBZ a b -> seq (reg a) (seq b ())
  ACBNZ a b -> seq (reg a) (seq b ())
  ATBZ a b c -> seq (reg a) (seq b (seq c ()))
  ATBNZ a b c -> seq (reg a) (seq b (seq c ()))
  ABL a -> seq (stringLength a) ()
  ABTail a -> seq (stringLength a) ()
  ABLR a -> seq (reg a) ()
  ABR a -> seq (reg a) ()
  ARet -> ()
  ANop -> ()
  ABrk a -> seq a ()
  AAddress a b -> seq (reg a) (seq (stringLength b) ())
  AMov a b -> seq (reg a) (seq (reg b) ())
  AMovZ a b c -> seq (reg a) (seq b (seq c ()))
  AMovN a b c -> seq (reg a) (seq b (seq c ()))
  AMovK a b c -> seq (reg a) (seq b (seq c ()))
  AAdd a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AAddLSL a b c n -> seq (reg a) (seq (reg b) (seq (reg c) (force n)))
  ASub a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AAdds a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  ASubs a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AAddI a b c -> seq (reg a) (seq (reg b) (seq c ()))
  ASubI a b c -> seq (reg a) (seq (reg b) (seq c ()))
  AAddsI a b c -> seq (reg a) (seq (reg b) (seq c ()))
  ASubsI a b c -> seq (reg a) (seq (reg b) (seq c ()))
  AAnd a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AOrr a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AEor a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AAnds a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AAndI a b c -> seq (reg a) (seq (reg b) (seq c ()))
  AOrrI a b c -> seq (reg a) (seq (reg b) (seq c ()))
  AEorI a b c -> seq (reg a) (seq (reg b) (seq c ()))
  AAndsI a b c -> seq (reg a) (seq (reg b) (seq c ()))
  ACmp a b -> seq (reg a) (seq (reg b) ())
  ACCmp a b n c -> seq (reg a) (seq (reg b) (seq n (seq c ())))
  ACmpI a b -> seq (reg a) (seq b ())
  ACSet a b -> seq (reg a) (seq b ())
  ACSel a b c d -> seq (reg a) (seq (reg b) (seq (reg c) (seq d ())))
  AMul a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  ASMulH a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AMSub a b c d -> seq (reg a) (seq (reg b) (seq (reg c) (seq (reg d) ())))
  ASDiv a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AUDiv a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  ALSL a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  ALSR a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AASR a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  ALSLI a b c -> seq (reg a) (seq (reg b) (seq c ()))
  ALSRI a b c -> seq (reg a) (seq (reg b) (seq c ()))
  AASRI a b c -> seq (reg a) (seq (reg b) (seq c ()))
  AUBFX a b c d -> seq (reg a) (seq (reg b) (seq c (seq d ())))
  ASBFX a b c d -> seq (reg a) (seq (reg b) (seq c (seq d ())))
  ACLZ a b -> seq (reg a) (seq (reg b) ())
  ARBIT a b -> seq (reg a) (seq (reg b) ())
  AREV a b -> seq (reg a) (seq (reg b) ())
  ALoadIdx w v b i -> seq w (seq (reg v) (seq (reg b) (reg i)))
  AStoreIdx w v b i -> seq w (seq (reg v) (seq (reg b) (reg i)))
  ALoad a b c d -> seq a (seq (reg b) (seq (reg c) (seq d ())))
  AStore a b c d -> seq a (seq (reg b) (seq (reg c) (seq d ())))
  ALdp a b c d -> seq (reg a) (seq (reg b) (seq (reg c) (seq d ())))
  AStp a b c d -> seq (reg a) (seq (reg b) (seq (reg c) (seq d ())))
  ALdpPost a b c d -> seq (reg a) (seq (reg b) (seq (reg c) (seq d ())))
  AStpPre a b c d -> seq (reg a) (seq (reg b) (seq (reg c) (seq d ())))
  AFMovI a n -> seq (reg a) (seq n ())
  AFMov a b -> seq (reg a) (seq (reg b) ())
  AFAdd a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AFSub a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AFMul a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AFDiv a b c -> seq (reg a) (seq (reg b) (seq (reg c) ()))
  AFNeg a b -> seq (reg a) (seq (reg b) ())
  AFCmp a b -> seq (reg a) (seq (reg b) ())
  AFSqrt a b -> seq (reg a) (seq (reg b) ())
  AFCSel a b c d -> seq (reg a) (seq (reg b) (seq (reg c) (seq d ())))
  ACnt8 a b -> seq (reg a) (seq (reg b) ())
  AAddV8 a b -> seq (reg a) (seq (reg b) ())
  AUMov8 a b -> seq (reg a) (seq (reg b) ())
  ASCVTF a b -> seq (reg a) (seq (reg b) ())
  AFCVTZS a b -> seq (reg a) (seq (reg b) ())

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
  Bump d bytes mask y n -> seq (reg d) (seq bytes (seq mask (seq y (force n))))
  Constant d bits -> seq (reg d) (force bits)
  FrameIndex d n a -> seq (reg d) (seq n (force a))
  Parallel moves -> demandList (\(d, x) -> seq (reg d) (value x)) moves
  Call results fn args -> seq (bindings results) (seq (value fn) (actuals args))
  Tail fn args -> seq (value fn) (actuals args)
  Return args -> actuals args

block :: MachineBlock -> ()
block (MachineBlock label body successors) =
  seq label (seq (demandList virtualInst body) (demandList force successors))

selected :: MachineFunction -> ()
selected (MachineFunction name params results blocks) =
  seq (stringLength name) (seq (bindings params) (seq (demandList force results) (demandList block blocks)))

frame :: Frame -> ()
frame (Frame pairs local base offsets incoming calls _) =
  let saved = demandList (\(a, b) -> seq (reg a) (reg b)) pairs
      slots = L.foldlStrict (\prev (_, v) -> seq prev (force v)) () (IM.toList offsets)
   in seq saved (seq local (seq base (seq slots (seq incoming (force calls)))))

home :: Home -> ()
home h = case h of
  GP n -> force n
  FP n -> force n
  Spill n -> force n

-- Both indexed tables force each element before its ST write. Forcing
-- the frozen getter demands the full construction, including evictions.
assigned :: Lower.Assigned -> ()
assigned (Lower.Assigned (Ranges intervals across) (Lower.Plan (Allocation homes slots saved savedFP) normal mask transient)) =
  let live = case intervals of
        Sparse table -> L.foldlStrict (\prev (_, x) -> seq prev (force x)) () (IM.toList table)
        Indexed _ _ get -> force get
      crossed = IS.size across
      ready = case homes of
        Sparse table -> L.foldlStrict (\prev (_, h) -> seq prev (home h)) () (IM.toList table)
        Indexed _ _ get -> force get
      transientForced =
        L.foldlStrict (\prev (_, fs) -> seq prev (demandList frame fs)) () (IM.toList transient)
      frames = seq (frame normal) transientForced
   in seq live (seq crossed (seq ready (seq slots (seq saved (seq savedFP (seq mask frames))))))

-- Count accesses in the allocator's spill interval, excluding incoming,
-- outgoing, local object and callee-save storage. Large offsets are
-- emitted as ADD instructions immediately before the transfer.
data Counts = Counts !Int !Int !Int !Int

count :: Int -> Int -> Counts -> A64Inst -> Counts
count low high (Counts stores loads previous page) i =
  let reset = Counts stores loads (0 - 1) 0
      access write base offset =
        let address = case base of
              SP -> offset
              X n -> if n == previous then page + offset else 0 - 1
              _ -> 0 - 1
         in if address >= low && address < high
              then
                if write
                  then Counts (stores + 1) loads (0 - 1) 0
                  else Counts stores (loads + 1) (0 - 1) 0
              else reset
   in seq
        (instruction i)
        ( case i of
            AAddI (X n) SP bytes -> Counts stores loads n bytes
            AAddI (X n) (X m) bytes ->
              if n == previous && n == m then Counts stores loads n (page + bytes) else reset
            AStore 64 _ base offset -> access True base offset
            ALoad 64 _ base offset -> access False base offset
            _ -> reset
        )

measure :: Lower.Assigned -> [A64Inst] -> Measured
measure (Lower.Assigned _ (Lower.Plan (Allocation _ slots _ _) normal _ transient)) code =
  let low = spillOffset normal 0
      high = spillOffset normal slots
      maxTransient =
        L.foldlStrict
          (\best (_, fs) -> L.foldlStrict (\m f -> let s = frameSize f in seq s (L.max m s)) best fs)
          0
          (IM.toList transient)
      peak = frameSize normal + maxTransient
      counters = L.foldlStrict (count low high) (Counts 0 0 (0 - 1) 0) code
   in case counters of
        Counts stores loads _ _ -> Measured code stores loads peak

measured :: Measured -> ()
measured (Measured _ stores loads peak) = seq stores (seq loads (force peak))

profileMachineFor :: Arm64ABI -> Maybe Host.PhaseProfile -> LowFunction -> IO (Either String Measured)
profileMachineFor variant profile low = do
  result <- profilePositionedFor variant profile low
  ioReturn (L.mapEither L.fst result)

profileMachine :: Maybe Host.PhaseProfile -> LowFunction -> IO (Either String Measured)
profileMachine = profileMachineFor DarwinArm64ABI

profilePositionedWith :: Arm64ABI -> Verify.ReturnPolicy -> Maybe Host.PhaseProfile -> LowFunction -> IO (Either String (Measured, F.Positioned))
profilePositionedWith variant policy profile low = profileInput variant policy profile (SM.ordinaryInput low)

profileInput :: Arm64ABI -> Verify.ReturnPolicy -> Maybe Host.PhaseProfile -> SM.Input -> IO (Either String (Measured, F.Positioned))
profileInput variant policy profile input = case SM.inputFunction input of
  low@(LowFunction name public _ rets _) -> do
    let failAt msg = ioReturn (Left ("native function " ++ name ++ ": " ++ msg))
        publicRejected = case policy of
          Verify.StrictReturns _ -> public && L.length rets > 1
          Verify.OptInPublicPair -> False
    if publicRejected
      then failAt "public function cannot return multiple values"
      else do
        selection <- Host.phaseValue profile "select_ms" (Host.phaseEither selected) (Select.selectFunction low)
        case selection of
          Left err -> failAt err
          Right machine -> do
            allocation <- Host.phaseValue profile "allocate_ms" (Host.phaseEither assigned) (Lower.assignMachineWith variant policy machine)
            case allocation of
              Left err -> failAt err
              Right plan -> do
                let result = L.mapEither (\ready -> (measure plan (F.stream ready), ready)) (Lower.emitInput input variant machine plan)
                finished <- Host.phaseValue profile "registers_ms" (Host.phaseEither (\(metric, _) -> measured metric)) result
                case finished of
                  Left err -> failAt err
                  Right output -> ioReturn (Right output)

profilePositionedFor :: Arm64ABI -> Maybe Host.PhaseProfile -> LowFunction -> IO (Either String (Measured, F.Positioned))
profilePositionedFor variant = profilePositionedWith variant Verify.OptInPublicPair

profilePositioned :: Maybe Host.PhaseProfile -> LowFunction -> IO (Either String (Measured, F.Positioned))
profilePositioned = profilePositionedFor DarwinArm64ABI
