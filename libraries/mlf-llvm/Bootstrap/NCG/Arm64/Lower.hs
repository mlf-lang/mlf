-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.Lower where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.Arm64.Alloc
import qualified Bootstrap.NCG.Arm64.AllocDense as Dense
import qualified Bootstrap.NCG.Arm64.Fixup as F
import Bootstrap.NCG.Arm64.Frame
import qualified Bootstrap.NCG.Arm64.Layout as Layout
import Bootstrap.NCG.Arm64.LowerMoves
import Bootstrap.NCG.Arm64.Physical
import qualified Bootstrap.NCG.Arm64.Select as Select
import Bootstrap.NCG.Machine
import qualified Bootstrap.NCG.MachineVerify as Verify
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

data Reload = Reload A64Reg [A64Inst]

view :: A64Reg -> A64Reg -> A64Reg
view virtualReg physical = case physical of
  X n -> if word32 virtualReg then W n else physical
  _ -> physical

-- Spilled inputs use x8, x9, x16 or d28..30. x17 is free for large
-- stack addresses until all reads are complete, then becomes the
-- integer result scratch. Store addresses can use x16 after the op.
reload :: Env -> Int -> A64Reg -> Reload
reload env index r =
  case place env r of
    Register p -> Reload (view r p) []
    Stack offset ->
      let temp = if floating r then D (28 + index) else if index == 2 then X 16 else X (8 + index)
       in Reload (view r temp) (stackAccess True 64 temp (X 17) offset)

destination :: Env -> A64Reg -> (A64Reg -> [A64Inst]) -> [A64Inst]
destination env r body = case place env r of
  Register p -> body (view r p)
  Stack off ->
    let temp = if floating r then D 31 else X 17
     in L.append (body (view r temp)) (stackAccess False 64 temp (X 16) off)

native :: Env -> Shape -> Either String [A64Inst]
native env fields = case fields of
  PhysicalOnly -> Left "unexpected physical-only instruction before register allocation"
  Fixed i -> Right [i]
  Define d emit -> Right (destination env d (\r -> [emit r]))
  Use a emit -> case reload env 0 a of
    Reload x ax -> Right (L.append ax [emit x])
  UseTwo a b emit -> case reload env 0 a of
    Reload x ax -> case reload env 1 b of
      Reload y by -> Right (L.append ax (L.append by [emit x y]))
  Unary d a emit -> case reload env 0 a of
    Reload x ax ->
      Right (L.append ax (destination env d (\r -> [emit r x])))
  Binary d a b emit -> case reload env 0 a of
    Reload x ax -> case reload env 1 b of
      Reload y by ->
        Right (L.append ax (L.append by (destination env d (\r -> [emit r x y]))))
  Ternary d a b c emit -> case reload env 0 a of
    Reload x ax -> case reload env 1 b of
      Reload y by -> case reload env 2 c of
        Reload z cz ->
          Right (L.append ax (L.append by (L.append cz (destination env d (\r -> [emit r x y z])))))

-- x8 holds the nursery state, x9 the available space then the byte
-- displacement. Never read the bitmap before both guards pass. The
-- variable shift uses only the low six bits of the granule index.
-- At high pressure the raw destination is x17 until it has been saved.
-- Load start_bits separately then, leaving x16 for a large spill offset.
bump :: Env -> A64Reg -> Int -> Int -> Int -> Int -> Either String [A64Inst]
bump env d bytes mask yes no =
  let state = X 8
      index = X 9
      bits = X 16
      next = X 17
      build raw load guardReg save =
        -- Unspilled single-object allocation can keep the next cursor
        -- in x17 across the capacity test. Valid user-space pointers
        -- plus at most 80 bytes cannot wrap on arm64 Darwin.
        let direct = case raw of
              X 17 -> False
              _ -> mask == 1
            advance = AAddI next raw bytes
            capacity =
              if direct
                then [advance, ACmp next index, ACond CHI no]
                else [ASub index index raw, ACmpI index bytes, ACond CLO no]
            check =
              if mask == 1
                then []
                else [AUBFX guardReg index 4 6, ACmpI guardReg (countLeadingZerosInt mask), ACond CHI no]
         in L.concat
              [ [AAddress state "mlf_nursery_fast", ALdp raw index state 0],
                capacity,
                [load, ASub index raw index],
                check,
                save,
                if direct then [] else [advance],
                [ AStore 64 next state 0,
                  ALSRI state index 10,
                  AAddLSL state bits state 3,
                  ALSRI index index 4,
                  ALoad 64 next state 0
                ],
                constant bits mask,
                [ ALSL index bits index,
                  AOrr index next index,
                  AStore 64 index state 0,
                  AB yes
                ]
              ]
   in if validBump bytes mask && yes /= no
        then case place env d of
          Register raw -> Right (build raw (ALdp index bits state 16) next [])
          Stack off ->
            Right
              ( build
                  next
                  (ALoad 64 index state 16)
                  bits
                  (L.snoc (stackAccess False 64 next bits off) (ALoad 64 bits state 24))
              )
        else Left "invalid nursery bump"

lowerInst :: Env -> MachineInst -> Either String [A64Inst]
lowerInst env inst = case env of
  Env _ _ frame _ -> case inst of
    Native i -> native env (shape i)
    Bump d bytes mask yes no -> bump env d bytes mask yes no
    Constant d bits -> Right (destination env d (\r -> constant r bits))
    FrameIndex d _ _ -> case virtualId d of
      Nothing -> Left "invalid frame index"
      Just v -> case frameOffset frame v of
        Nothing -> Left "unbound frame index"
        Just off -> Right (destination env d (\r -> adjust True r SP off))
    Parallel moves -> Right (copyGroup env moves)
    Call results target args -> Right (invoke env False target args results)
    Tail target args -> Right (invoke env True target args [])
    Return args ->
      Right (L.append (send env 0 args) (L.append (epilogue frame) [ARet]))

-- Reverse accumulation makes even very large switch blocks and
-- individual bodies independent of the Haskell or MLF call stack.
emitInst :: Env -> [A64Inst] -> MachineInst -> Either String [A64Inst]
emitInst env acc inst =
  case lowerInst env inst of
    Left err -> Left err
    Right code ->
      let next = L.foldlStrict (\xs x -> x : xs) acc code
       in seq next (Right next)

-- Liveness already recorded the true use count, including edge copies.
-- Only consume an intermediate with a single user. Match the end of
-- the block so no later NZCV consumer is affected.
sole :: Ranges -> A64Reg -> A64Reg -> Bool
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

zeroTest :: Cond -> Bool
zeroTest c = case c of
  CEQ -> True
  CNE -> True
  _ -> False

maskTest :: A64Reg -> Int -> Cond -> Int -> Int -> [MachineInst]
maskTest a mask cond yes no =
  let zero = if word32 a then WZR else XZR
      bitJump = case cond of
        CEQ -> ATBZ
        _ -> ATBNZ
      test =
        if popCountInt mask == 1
          then [Native (bitJump a (countTrailingZerosInt mask) yes)]
          else [Native (AAndsI zero a mask), Native (ACond cond yes)]
   in L.append test [Native (AB no)]

-- A single edge copy immediately following a producer can target the
-- successor's physical home directly. A multi-copy edge is left intact:
-- its other sources might still need the prior destination value.
redirect :: Ranges -> MachineInst -> A64Reg -> A64Reg -> Maybe MachineInst
redirect live inst dst src =
  let replace d op =
        if sole live d src && floating d == floating dst && word32 d == word32 dst
          then Just op
          else Nothing
   in case inst of
        Native i -> case shape i of
          Define d f -> replace d (Native (f dst))
          Unary d a f -> replace d (Native (f dst a))
          Binary d a b f -> replace d (Native (f dst a b))
          Ternary d a b c f -> replace d (Native (f dst a b c))
          _ -> Nothing
        Constant d n -> replace d (Constant dst n)
        Call [(v, t)] fn args -> case virtualId dst of
          Nothing -> Nothing
          Just n -> replace (virtual t v) (Call [(n, t)] fn args)
        _ -> Nothing

-- Do not substitute flags if another condition later in this block
-- still reads the result of comparing the materialized Boolean with 0.
flagsDead :: [MachineInst] -> Bool
flagsDead code = case code of
  [] -> True
  i : more -> case flags i of
    Preserves -> flagsDead more
    Reads -> False
    _ -> True

-- An overflow calculation may retag the arithmetic result between
-- CSET and its branch. Keep the intervening instructions in order and
-- branch on the original flags only if each one preserves NZCV.
flagBranch :: Ranges -> A64Reg -> Cond -> Int -> [MachineInst] -> Maybe [MachineInst]
flagBranch live d c budget code = case code of
  [Native (ACBNZ p yes), Native (AB no)] ->
    if sole live d p then Just [Native (ACond c yes), Native (AB no)] else Nothing
  Native (ACmpI p 0) : Native (ACSel r a b CNE) : more ->
    if sole live d p && flagsDead more then Just (Native (ACSel r a b c) : foldTests live more) else Nothing
  Native (ACmpI p 0) : Native (AFCSel r a b CNE) : more ->
    if sole live d p && flagsDead more then Just (Native (AFCSel r a b c) : foldTests live more) else Nothing
  i@(Constant _ _) : more ->
    if budget == 0
      then Nothing
      else case flagBranch live d c (budget - 1) more of
        Nothing -> Nothing
        Just suffix -> Just (i : suffix)
  i@(Native _) : more ->
    if budget == 0
      then Nothing
      else case flags i of
        Preserves -> case flagBranch live d c (budget - 1) more of
          Nothing -> Nothing
          Just suffix -> Just (i : suffix)
        _ -> Nothing
  _ -> Nothing

foldTests :: Ranges -> [MachineInst] -> [MachineInst]
foldTests live code = case code of
  [] -> []
  first : Parallel [(dst, Reg src)] : more ->
    case redirect live first dst src of
      Just combined -> combined : foldTests live more
      Nothing -> first : Parallel [(dst, Reg src)] : foldTests live more
  first : rest ->
    let keep = first : foldTests live rest
        test maskDst maskSrc mask more = case more of
          [Native (ACmpI m 0), Native (ACSet f c), Native (ACBNZ p yes), Native (AB no)] ->
            if zeroTest c && sole live maskDst m && sole live f p
              then maskTest maskSrc mask c yes no
              else keep
          _ -> keep
     in case first of
          Native (AMov d a) -> case rest of
            Native (AAndI r b n) : more ->
              if sole live d b && word32 d == word32 a && word32 a == word32 b
                then test r a n more
                else keep
            _ -> keep
          Native (ALSRI d a shift) -> case rest of
            Native (AAndI out v mask) : more ->
              let bits = popCountInt mask
                  width = if word32 d then 32 else 64
               in if bits
                    > 0
                    && countTrailingZerosInt (xorInt mask (0 - 1))
                    == bits
                    && bits
                    + shift
                    <= width
                    && word32 v
                    == word32 d
                    && sole live d v
                    then Native (AUBFX out a shift bits) : foldTests live more
                    else keep
            _ -> keep
          Native (AAndI d a n) -> test d a n rest
          Native (ACmpI a 0) -> case rest of
            [Native (ACSet f c), Native (ACBNZ p yes), Native (AB no)] ->
              if sole live f p && zeroTest c
                then case c of
                  CEQ -> [Native (ACBZ a yes), Native (AB no)]
                  _ -> [Native (ACBNZ a yes), Native (AB no)]
                else keep
            _ -> keep
          Native (ACSet d c) -> case flagBranch live d c 4 rest of
            Just fused -> fused
            Nothing -> keep
          _ -> keep

-- In a spill-free function all virtual values have registers. Preserve
-- fixed zero registers and W views, and bypass address/reload planning.
physical :: Registers Home -> A64Reg -> A64Reg
physical homes reg = case virtualId reg of
  Nothing -> reg
  Just v -> case lookupReg v homes of
    Just (GP n) -> if word32 reg then W n else X n
    Just (FP n) -> D n
    _ -> reg

physicalInst :: Registers Home -> Shape -> Either String A64Inst
physicalInst homes fields =
  let at = physical homes
   in case fields of
        PhysicalOnly -> Left "unexpected physical-only instruction before register allocation"
        Fixed i -> Right i
        Define d f -> Right (f (at d))
        Use a f -> Right (f (at a))
        UseTwo a b f -> Right (f (at a) (at b))
        Unary d a f -> Right (f (at d) (at a))
        Binary d a b f -> Right (f (at d) (at a) (at b))
        Ternary d a b c f -> Right (f (at d) (at a) (at b) (at c))

resident :: Env -> Registers Home -> [A64Inst] -> [MachineInst] -> Either String [A64Inst]
resident env homes acc body = case body of
  [] -> Right acc
  Native i : more -> case physicalInst homes (shape i) of
    Left msg -> Left msg
    Right op -> seq op (resident env homes (op : acc) more)
  inst : more -> case emitInst env acc inst of
    Left msg -> Left msg
    Right next -> resident env homes next more

emitBlock :: Ranges -> Env -> Layout.Blocks -> MachineBlock -> Either String Layout.Blocks
emitBlock live env (Layout.Blocks hops acc) (MachineBlock label body _) =
  let start = ALabel label : acc
      ops = foldTests live body
      emitted = case env of
        Env _ (Allocation homes 0 _) _ _ -> resident env homes start ops
        _ -> L.foldEither (emitInst env) start ops
   in case emitted of
        Left err -> Left err
        Right rev -> Right (Layout.finishBlock hops rev)

emitFor :: Arm64ABI -> Ranges -> MachineFunction -> Allocation -> Frame -> Maybe Frame -> Either String F.Positioned
emitFor variant live (MachineFunction _ params _ blocks) alloc frame transient =
  let env = Env variant alloc frame transient
      start = L.reverse (L.append (prologue frame) (receive env params))
   in case L.foldEither (emitBlock live env) (Layout.Blocks IM.empty start) blocks of
        Left err -> Left err
        Right rev -> case Layout.positionBranches (Layout.fallthrough (Layout.threadJumps rev)) of
          Left err -> Left err
          Right code -> L.mapEither (\_ -> code) (Verify.verifyPositioned code)

emit :: Ranges -> MachineFunction -> Allocation -> Frame -> Maybe Frame -> Either String F.Positioned
emit = emitFor DarwinArm64ABI

-- Keep a function with one conditional call frameless on all paths
-- except that call. Nothing in the machine body may refer to a spill,
-- local stack address or outgoing stack area while SP is displaced.
-- Returning a result to its assigned home precedes restoring the live
-- registers, whose intervals cannot overlap the result's home.
-- Do not move the frame into a loop: an invocation may reach a single
-- static call many times. Test the actual CFG, including split edges.
canDefer :: Calls -> MachineFunction -> IntMap [Int] -> Bool
canDefer calls (MachineFunction _ _ _ blocks) predecessors = case calls of
  Single site -> case blocks of
    MachineBlock first _ _ : _ -> first /= site && L.not (Verify.cyclic predecessors site)
    [] -> False
  _ -> False

data Plan = Plan Allocation Frame Int (Maybe Frame)

planFunctionFor :: Arm64ABI -> MachineFunction -> IntMap [Int] -> Ordered -> IntSet -> Either String Plan
planFunctionFor variant fn predecessors sorted across =
  let calls = callsIn fn
      normal =
        let alloc = allocateOrdered sorted across
         in case buildPlannedFor variant calls fn alloc of
              Left err -> Left err
              Right frame -> Right (Plan alloc frame 0 Nothing)
      candidate = allocateOrdered sorted IS.empty
   in if L.not (canDefer calls fn predecessors)
        then normal
        else case candidate of
          Allocation homes 0 0 ->
            let record mask v = case lookupReg v homes of
                  Just (GP n) -> orInt mask (bit n)
                  _ -> 0 - 1
                mask = IS.foldl record 0 across
                tmp = Frame (savePairs (saveRegisters mask) True) 0 0 IM.empty 0 True
                empty = Frame [] 0 0 IM.empty 0 False
             in if mask < 0 then normal else Right (Plan candidate empty mask (Just tmp))
          _ -> normal

planFunction :: MachineFunction -> IntMap [Int] -> Ordered -> IntSet -> Either String Plan
planFunction = planFunctionFor DarwinArm64ABI

-- The diagnostic path demands these exact same stage results before
-- switching clocks. No instrumentation is needed in normal builds.
data Assigned = Assigned Ranges Plan

assignMachineWith :: Arm64ABI -> Verify.ReturnPolicy -> MachineFunction -> Either String Assigned
assignMachineWith variant policy fn =
  let finish live@(Ranges _ across) predecessors sorted = case planFunctionFor variant fn predecessors sorted across of
        Left err -> Left err
        Right plan -> case plan of
          Plan alloc _ saved _ ->
            case Verify.verifyOrdered saved sorted across alloc of
              Left err -> Left err
              Right () -> Right (Assigned live plan)
   in case Dense.prepareWith policy fn of
        Just (Dense.Dense live sorted predecessors) -> finish live predecessors sorted
        Nothing -> case Verify.verifyAnalysisWith policy fn of
          Left err -> Left err
          Right (Analysis live _ predecessors _ _) -> finish live predecessors (orderIntervals live)

assignMachineFor :: Arm64ABI -> MachineFunction -> Either String Assigned
assignMachineFor variant = assignMachineWith variant Verify.OptInPublicPair

assignMachine :: MachineFunction -> Either String Assigned
assignMachine = assignMachineFor DarwinArm64ABI

emitAssignedFor :: Arm64ABI -> MachineFunction -> Assigned -> Either String F.Positioned
emitAssignedFor variant fn (Assigned live (Plan alloc frame _ transient)) =
  emitFor variant live fn alloc frame transient

emitAssigned :: MachineFunction -> Assigned -> Either String F.Positioned
emitAssigned = emitAssignedFor DarwinArm64ABI

positionMachineWith :: Arm64ABI -> Verify.ReturnPolicy -> MachineFunction -> Either String F.Positioned
positionMachineWith variant policy fn = L.bindEither (assignMachineWith variant policy fn) (emitAssignedFor variant fn)

positionMachineFor :: Arm64ABI -> MachineFunction -> Either String F.Positioned
positionMachineFor variant = positionMachineWith variant Verify.OptInPublicPair

positionMachine :: MachineFunction -> Either String F.Positioned
positionMachine = positionMachineFor DarwinArm64ABI

lowerPositionedWith :: Arm64ABI -> Verify.ReturnPolicy -> LowFunction -> Either String F.Positioned
lowerPositionedWith variant policy fn = case fn of
  LowFunction name public _ rets _ ->
    let publicRejected = case policy of
          Verify.StrictReturns _ -> public && L.length rets > 1
          Verify.OptInPublicPair -> False
     in if publicRejected
          then Left ("native function " ++ name ++ ": public function cannot return multiple values")
          else
            L.mapLeft
              (\msg -> "native function " ++ name ++ ": " ++ msg)
              (L.bindEither (Select.selectFunction fn) (positionMachineWith variant policy))

lowerPositionedFor :: Arm64ABI -> LowFunction -> Either String F.Positioned
lowerPositionedFor variant = lowerPositionedWith variant Verify.OptInPublicPair

lowerPositioned :: LowFunction -> Either String F.Positioned
lowerPositioned = lowerPositionedFor DarwinArm64ABI

lowerMachineFor :: Arm64ABI -> MachineFunction -> Either String [A64Inst]
lowerMachineFor variant fn = L.mapEither F.stream (positionMachineFor variant fn)

lowerMachine :: MachineFunction -> Either String [A64Inst]
lowerMachine = lowerMachineFor DarwinArm64ABI

lowerFunctionFor :: Arm64ABI -> LowFunction -> Either String [A64Inst]
lowerFunctionFor variant fn = L.mapEither F.stream (lowerPositionedFor variant fn)

lowerFunction :: LowFunction -> Either String [A64Inst]
lowerFunction = lowerFunctionFor DarwinArm64ABI
