-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.Lower
  ( module Bootstrap.NCG.Defer,
    Reload (..),
    view,
    reload,
    destination,
    native,
    bump,
    lowerInst,
    emitInst,
    sole,
    zeroTest,
    maskTest,
    redirect,
    flagsDead,
    FlagFuse (..),
    flagBranch,
    foldTests,
    physical,
    physicalInst,
    resident,
    emitOps,
    EmitState (..),
    emitBlock,
    summarizeLayoutBlock,
    emitFor,
    emit,
    emitForWithStackMap,
    deferKindFor,
    canDeferFor,
    canDefer,
    Plan (..),
    BuildBlockFrames (..),
    BuildPlanAcc (..),
    emptySiteLives,
    planFunctionWithSitesFor,
    planFunctionFor,
    planFunction,
    Assigned (..),
    assignMachineWith,
    assignMachineFor,
    assignMachine,
    emitAssignedFor,
    emitAssigned,
    emitAssignedForWithStackMap,
    positionMachineWith,
    positionMachineFor,
    positionMachine,
    lowerPositionedWith,
    lowerInput,
    emitInput,
    lowerPositionedFor,
    lowerPositioned,
    lowerMachineFor,
    lowerMachine,
    lowerFunctionFor,
    lowerFunction,
  )
where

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
import Bootstrap.NCG.Defer
import Bootstrap.NCG.Machine
import qualified Bootstrap.NCG.MachineVerify as Verify
import qualified Bootstrap.NCG.StackMap as SM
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

-- A spill reload always reads eight bytes, even through a W view.
-- Reconstruct the requested view without issuing another memory read.
reuse :: Env -> A64Reg -> A64Reg -> A64Reg -> Reload -> Reload
reuse env a x b other = case place env a of
  Stack off ->
    if floating a == floating b && same (Stack off) (place env b)
      then case x of
        W n -> Reload (view b (X n)) []
        _ -> Reload (view b x) []
      else other
  _ -> other

native :: Env -> Shape -> Either String [A64Inst]
native env fields = case fields of
  PhysicalOnly -> Left "unexpected physical-only instruction before register allocation"
  Fixed i -> Right [i]
  Define d emit -> Right (destination env d (\r -> [emit r]))
  Use a emit -> case reload env 0 a of
    Reload x ax -> Right (L.append ax [emit x])
  UseTwo a b emit -> case reload env 0 a of
    Reload x ax -> case reuse env a x b (reload env 1 b) of
      Reload y by -> Right (L.append ax (L.append by [emit x y]))
  Unary d a emit -> case reload env 0 a of
    Reload x ax ->
      Right (L.append ax (destination env d (\r -> [emit r x])))
  Binary d a b emit -> case reload env 0 a of
    Reload x ax -> case reuse env a x b (reload env 1 b) of
      Reload y by ->
        Right (L.append ax (L.append by (destination env d (\r -> [emit r x y]))))
  Ternary d a b c emit -> case reload env 0 a of
    Reload x ax -> case reuse env a x b (reload env 1 b) of
      Reload y by -> case reuse env a x c (reuse env b y c (reload env 2 c)) of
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
    Call results target args ->
      if Verify.hasEntryCallFrame frame
        then Right (invoke env False target args results)
        else Left "non-deferred call requires an entry call frame"
    Tail target args -> case env of
      Env abi _ _ _ ->
        if canTailFor abi frame args || Verify.hasEntryCallFrame frame
          then Right (invoke env True target args [])
          else Left "non-deferred demoted tail call requires an entry call frame"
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
-- Accumulates emitted instructions in reverse onto `revPrefix` so
-- `foldTests` stays strictly tail-recursive (O(1) native stack).
data FlagFuse = NoFuse | FusePrefix [MachineInst] [MachineInst]

flagBranch :: Ranges -> A64Reg -> Cond -> Int -> [MachineInst] -> [MachineInst] -> FlagFuse
flagBranch live d c budget revPrefix code =
  seq
    revPrefix
    ( case code of
        [Native (ACBNZ p yes), Native (AB no)] ->
          if sole live d p
            then FusePrefix (Native (AB no) : Native (ACond c yes) : revPrefix) []
            else NoFuse
        Native (ACmpI p 0) : Native (ACSel r a b CNE) : more ->
          if sole live d p && flagsDead more
            then FusePrefix (Native (ACSel r a b c) : revPrefix) more
            else NoFuse
        Native (ACmpI p 0) : Native (AFCSel r a b CNE) : more ->
          if sole live d p && flagsDead more
            then FusePrefix (Native (AFCSel r a b c) : revPrefix) more
            else NoFuse
        i@(Constant _ _) : more ->
          if budget == 0
            then NoFuse
            else flagBranch live d c (budget - 1) (i : revPrefix) more
        i@(Native _) : more ->
          if budget == 0
            then NoFuse
            else case flags i of
              Preserves -> flagBranch live d c (budget - 1) (i : revPrefix) more
              _ -> NoFuse
        _ -> NoFuse
    )

matchMaskTest :: Ranges -> A64Reg -> A64Reg -> Int -> [MachineInst] -> Maybe [MachineInst]
matchMaskTest live maskDst maskSrc mask more = case more of
  [Native (ACmpI m 0), Native (ACSet f c), Native (ACBNZ p yes), Native (AB no)] ->
    if zeroTest c && sole live maskDst m && sole live f p
      then Just (maskTest maskSrc mask c yes no)
      else Nothing
  _ -> Nothing

-- Strict tail-recursive peephole pass keeping native stack usage O(1).
foldTests :: Ranges -> [MachineInst] -> [MachineInst]
foldTests live code = L.reverse (go [] code)
  where
    go acc stream =
      seq
        acc
        ( case stream of
            [] -> acc
            first : Parallel [(dst, Reg src)] : more ->
              case redirect live first dst src of
                Just combined -> go (combined : acc) more
                Nothing ->
                  let acc1 = first : acc
                   in seq acc1 (go (Parallel [(dst, Reg src)] : acc1) more)
            first : rest -> case first of
              Native (AMov d a) -> case rest of
                Native (AAndI r b n) : more ->
                  if sole live d b && word32 d == word32 a && word32 a == word32 b
                    then case matchMaskTest live r a n more of
                      Just ops -> appendRev acc ops
                      Nothing -> go (first : acc) rest
                    else go (first : acc) rest
                _ -> go (first : acc) rest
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
                        then go (Native (AUBFX out a shift bits) : acc) more
                        else go (first : acc) rest
                _ -> go (first : acc) rest
              Native (AAndI d a n) -> case matchMaskTest live d a n rest of
                Just ops -> appendRev acc ops
                Nothing -> go (first : acc) rest
              Native (ACmpI a 0) -> case rest of
                [Native (ACSet f c), Native (ACBNZ p yes), Native (AB no)] ->
                  if sole live f p && zeroTest c
                    then case c of
                      CEQ -> Native (AB no) : Native (ACBZ a yes) : acc
                      _ -> Native (AB no) : Native (ACBNZ a yes) : acc
                    else go (first : acc) rest
                _ -> go (first : acc) rest
              Native (ACSet d c) -> case flagBranch live d c 4 acc rest of
                FusePrefix nextAcc more -> go nextAcc more
                NoFuse -> go (first : acc) rest
              _ -> go (first : acc) rest
        )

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

data ArmSiteBuildCtx = ArmSiteBuildCtx !SM.RootKinds !Int !Int !SM.AllocaRange

data ArmSiteAccum = ArmSiteAccum !Int !Int [Int] [Int]

-- Locate a volatile GP register's exact save offset inside an Arm64 transient
-- frame's (a, b) STP pair list (starting at sp + locals, stopping before (X29, X30)).
findArm64PairOffset :: Int -> Int -> [(A64Reg, A64Reg)] -> Int
findArm64PairOffset target off pairs =
  seq
    off
    ( case pairs of
        [] -> 0 - 1
        (X 29, X 30) : _ -> 0 - 1
        (a, b) : more ->
          let hitA = case a of
                X r -> r == target
                _ -> False
              hitB = case b of
                X r -> r == target
                _ -> False
           in if hitA
                then off
                else
                  if hitB
                    then off + 8
                    else findArm64PairOffset target (off + 16) more
    )

buildArm64CallSite :: ArmSiteBuildCtx -> Env -> Maybe Frame -> IntSet -> Either String SM.CallSiteDesc
buildArm64CallSite (ArmSiteBuildCtx (SM.RootKinds gcRegs ptrRegs scalarRegs) normFrameBytes normSavedMask allocaRange) (Env _ (Allocation homes _ _ _) normFrame _) maybeTmp liveThrough =
  let step acc@(ArmSiteAccum gcMask ptrMask gcSlots ptrSlots) v =
        if v < 0
          then Left ("arm64 stackmap encountered synthetic negative virtual " ++ showInt v)
          else
            let isGc = IS.member v gcRegs
                isPtr = if isGc then False else IS.member v ptrRegs
             in if L.not isGc && L.not isPtr
                  then
                    if IS.member v scalarRegs
                      then Right acc
                      else Left ("arm64 stackmap unknown virtual register " ++ showInt v)
                  else case lookupReg v homes of
                    Nothing -> Left ("arm64 stackmap unassigned live virtual " ++ showInt v)
                    Just (FP _) -> Left ("arm64 stackmap pointer virtual assigned to FP register " ++ showInt v)
                    Just (Spill slot) -> case maybeTmp of
                      Just _ -> Left ("arm64 stackmap spill slot in deferred transient frame for virtual " ++ showInt v)
                      Nothing ->
                        let off = spillOffset normFrame slot
                         in if isGc
                              then Right (ArmSiteAccum gcMask ptrMask (off : gcSlots) ptrSlots)
                              else Right (ArmSiteAccum gcMask ptrMask gcSlots (off : ptrSlots))
                    Just (GP phys) -> case maybeTmp of
                      Nothing ->
                        let bitIdx = SM.encodeArm64DenseReg phys
                         in if bitIdx < 0
                              then Left ("arm64 stackmap live pointer in volatile GP " ++ showInt phys)
                              else
                                let m = shiftLInt 1 bitIdx
                                 in if isGc
                                      then Right (ArmSiteAccum (orInt gcMask m) ptrMask gcSlots ptrSlots)
                                      else Right (ArmSiteAccum gcMask (orInt ptrMask m) gcSlots ptrSlots)
                      Just (Frame pairs locals _ _ _ _ _) ->
                        let off = findArm64PairOffset phys locals pairs
                         in if off < 0
                              then Left ("arm64 stackmap live pointer GP " ++ showInt phys ++ " missing from transient frame")
                              else
                                if isGc
                                  then Right (ArmSiteAccum gcMask ptrMask (off : gcSlots) ptrSlots)
                                  else Right (ArmSiteAccum gcMask ptrMask gcSlots (off : ptrSlots))
   in case L.foldEither step (ArmSiteAccum 0 0 [] []) (IS.toList liveThrough) of
        Left err -> Left err
        Right (ArmSiteAccum gcMask ptrMask gcSlots ptrSlots) ->
          let finalGc = SM.sortUniqueSlots gcSlots
              finalPtr = SM.sortUniqueSlots ptrSlots
           in case maybeTmp of
                Nothing ->
                  Right (SM.CallSiteDesc normFrameBytes normSavedMask True True False gcMask ptrMask finalGc finalPtr allocaRange)
                Just tmpFrame ->
                  Right (SM.CallSiteDesc (frameSize tmpFrame) 0 True True True 0 0 finalGc finalPtr SM.emptyAllocaRange)

buildArm64DemotedTailSite :: ArmSiteBuildCtx -> SM.CallSiteDesc
buildArm64DemotedTailSite (ArmSiteBuildCtx _ normFrameBytes normSavedMask allocaRange) =
  SM.CallSiteDesc normFrameBytes normSavedMask True True False 0 0 [] [] allocaRange

-- All operand intervals, call crossings and roots are computed on the
-- original MachineInsts. Use only register homes live at the shift and
-- the original transfer destination. No spill or intervening instruction
-- can clobber an input before this single physical access.
scaledAccess :: Env -> Maybe Ranges -> [MachineInst] -> Maybe A64Inst
scaledAccess env ranges ops = case ranges of
  Nothing -> Nothing
  Just live -> case ops of
    Native (ALSLI tmp@(VInt _) index@(VInt _) shift) : Native (AAdd addr@(VInt _) base@(VInt _) src@(VInt _)) : Native mem : _ ->
      let access make w v ptr =
            if shift >= 0 && shift <= 3 && w == shiftLInt 8 shift && sole live tmp src && sole live addr ptr
              then case (place env base, place env index, place env v) of
                (Register b@(X _), Register i@(X _), Register r@(X _)) ->
                  if word32 v == (w /= 64) then Just (make w (view v r) b i) else Nothing
                (Register b@(X _), Register i@(X _), Register r@(D _)) -> case v of
                  VFloat _ -> if w == 64 then Just (make w r b i) else Nothing
                  _ -> Nothing
                _ -> Nothing
              else Nothing
       in case mem of
            ALoad w v ptr@(VInt _) 0 -> access ALoadIdx w v ptr
            AStore w v ptr@(VInt _) 0 -> access AStoreIdx w v ptr
            _ -> Nothing
    _ -> Nothing

-- A bad tag substitutes C=1 (NZCV=0010), so LO can only take the
-- original success edge for a set tag bit and an unsigned index < bound.
-- Match the entire suffix: no later consumer can observe different NZCV.
taggedBranch :: Env -> Maybe Ranges -> [MachineInst] -> [A64Inst] -> Maybe [A64Inst]
taggedBranch env ranges ops acc = case ranges of
  Nothing -> Nothing
  Just live -> case ops of
    [Native (AUBFX m@(VW _) tag@(VW _) 0 1), Native (ACmp a@(VInt _) b@(VInt _)), Native (ACSet f@(VW _) CLO), Native (AAnd d@(VW _) x@(VW _) y@(VW _)), Native (ACBNZ p@(VW _) yes), Native (AB no)] ->
      if sole live m x && sole live f y && sole live d p
        then case (place env tag, place env a, place env b) of
          (Register (X t), Register ra@(X _), Register rb@(X _)) ->
            Just (AB no : ACond CLO yes : ACCmp ra rb 2 CNE : AAndsI WZR (W t) 1 : acc)
          _ -> Nothing
        else Nothing
    _ -> Nothing

data ArmEmitCtx = ArmEmitCtx !Env !(Maybe (Registers Home)) !Bool !Int !(Maybe ArmSiteBuildCtx) !(Maybe Ranges)

data ArmEmitLoop = ArmEmitLoop [Frame] [Int] [IntSet] !Bool [SM.CallSiteDesc] [A64Inst]

-- 3-argument tail-recursive Arm64 block emitter (handles both spill-free
-- resident fast path and spilling path cleanly, Win64 musttail safe).
emitOpsFast :: ArmEmitCtx -> ArmEmitLoop -> [MachineInst] -> Either String ([A64Inst], Bool, [SM.CallSiteDesc])
emitOpsFast ctx@(ArmEmitCtx env maybeHomes hasDeferred label maybeSm ranges) (ArmEmitLoop frames masks lives sawCall revSites acc) body =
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
            first@(Native (ALSLI _ _ _)) : rest@(Native (AAdd _ _ _) : _ : more) -> case scaledAccess env ranges body of
              Just op -> emitOpsFast ctx (ArmEmitLoop frames masks lives sawCall revSites (op : acc)) more
              Nothing -> case emitInst env acc first of
                Left msg -> Left msg
                Right next -> emitOpsFast ctx (ArmEmitLoop frames masks lives sawCall revSites next) rest
            first@(Native (AUBFX _ _ 0 1)) : rest@(Native (ACmp _ _) : _) -> case taggedBranch env ranges body acc of
              Just next -> emitOpsFast ctx (ArmEmitLoop frames masks lives sawCall revSites next) []
              Nothing -> case emitInst env acc first of
                Left msg -> Left msg
                Right next -> emitOpsFast ctx (ArmEmitLoop frames masks lives sawCall revSites next) rest
            Native i : more -> case maybeHomes of
              Just homes -> case physicalInst homes (shape i) of
                Left msg -> Left msg
                Right op -> seq op (emitOpsFast ctx (ArmEmitLoop frames masks lives sawCall revSites (op : acc)) more)
              Nothing -> case emitInst env acc (Native i) of
                Left msg -> Left msg
                Right next -> emitOpsFast ctx (ArmEmitLoop frames masks lives sawCall revSites next) more
            Call results target args : more ->
              let mask = case masks of
                    [] -> 0
                    m : _ -> m
                  remaining = case masks of
                    [] -> []
                    _ : ms -> ms
                  recordSite maybeTmp restFrames nextAcc = case maybeSm of
                    Nothing -> emitOpsFast ctx (ArmEmitLoop restFrames remaining lives True revSites nextAcc) more
                    Just smCtx -> case lives of
                      [] -> Left ("block " ++ showInt label ++ ": missing call-site live-through set")
                      through : moreLives -> case buildArm64CallSite smCtx env maybeTmp through of
                        Left err -> Left ("block " ++ showInt label ++ ": " ++ err)
                        Right desc ->
                          let nextSites = seq desc (desc : revSites)
                           in seq nextSites (emitOpsFast ctx (ArmEmitLoop restFrames remaining moreLives True nextSites nextAcc) more)
               in if hasDeferred
                    then case frames of
                      [] -> Left ("block " ++ showInt label ++ ": missing transient frame for call")
                      tmp : restFrames ->
                        let callEnv = case env of
                              Env abi alloc frame _ -> Env abi alloc frame (Just tmp)
                            code = invoke callEnv False target args results
                            nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                         in seq nextAcc (recordSite (Just tmp) restFrames nextAcc)
                    else case env of
                      Env _ _ frame _ ->
                        if L.not (Verify.hasEntryCallFrame frame)
                          then Left ("block " ++ showInt label ++ ": non-deferred call requires an entry call frame")
                          else
                            let call = invoke env False target args results
                                off = callBase (frameFP frame)
                                code = if mask == 0 then call else L.append (fpAccess False off mask) (L.append call (fpAccess True off mask))
                                nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                             in seq nextAcc (recordSite Nothing frames nextAcc)
            Tail target args : more -> case env of
              Env abi _ frame _ ->
                if L.not (canTailFor abi frame args)
                  then
                    if hasDeferred
                      then Left ("block " ++ showInt label ++ ": demoted tail call in deferred function")
                      else
                        if L.not (Verify.hasEntryCallFrame frame)
                          then Left ("block " ++ showInt label ++ ": non-deferred demoted tail call requires an entry call frame")
                          else
                            let code = invoke env True target args []
                                nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                                nextSites = case maybeSm of
                                  Nothing -> revSites
                                  Just smCtx ->
                                    let desc = buildArm64DemotedTailSite smCtx
                                     in seq desc (desc : revSites)
                             in seq nextAcc (seq nextSites (emitOpsFast ctx (ArmEmitLoop frames masks lives sawCall nextSites nextAcc) more))
                  else
                    let code = invoke env True target args []
                        nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                     in seq nextAcc (emitOpsFast ctx (ArmEmitLoop frames masks lives sawCall revSites nextAcc) more)
            inst : more -> case emitInst env acc inst of
              Left msg -> Left msg
              Right next -> emitOpsFast ctx (ArmEmitLoop frames masks lives sawCall revSites next) more
        )
    )

resident :: Env -> Registers Home -> Bool -> Int -> [Frame] -> Bool -> [A64Inst] -> [MachineInst] -> Either String ([A64Inst], Bool)
resident env homes hasDeferred label frames sawCall acc body =
  case emitOpsFast (ArmEmitCtx env (Just homes) hasDeferred label Nothing Nothing) (ArmEmitLoop frames [] [] sawCall [] acc) body of
    Left err -> Left err
    Right (rev, saw, _) -> Right (rev, saw)

emitOps :: Env -> Bool -> Int -> [Frame] -> Bool -> [A64Inst] -> [MachineInst] -> Either String ([A64Inst], Bool)
emitOps env hasDeferred label frames sawCall acc body =
  case emitOpsFast (ArmEmitCtx env Nothing hasDeferred label Nothing Nothing) (ArmEmitLoop frames [] [] sawCall [] acc) body of
    Left err -> Left err
    Right (rev, saw, _) -> Right (rev, saw)

data EmitState = EmitState !Layout.Blocks !Int [SM.CallSiteDesc]

emitBlockWith :: Ranges -> Env -> Bool -> IntMap [Frame] -> Maybe (ArmSiteBuildCtx, IntMap [IntSet]) -> EmitState -> MachineBlock -> Either String EmitState
emitBlockWith live env hasDeferred transientMap maybeSmMap (EmitState (Layout.Blocks hops acc) callBlocks revSites) (MachineBlock label body _) =
  let start = ALabel label : acc
      ops = foldTests live body
      siteFrames = IM.findWithDefault [] label transientMap
      masks = case env of
        Env _ _ frame _ -> callMasks (frameFP frame) label
      maybeHomes = case env of
        Env _ (Allocation homes 0 _ _) _ _ -> Just homes
        _ -> Nothing
      (maybeSm, siteLives) = case maybeSmMap of
        Nothing -> (Nothing, [])
        Just (smCtx, livesMap) -> (Just smCtx, IM.findWithDefault [] label livesMap)
   in case emitOpsFast (ArmEmitCtx env maybeHomes hasDeferred label maybeSm (Just live)) (ArmEmitLoop siteFrames masks siteLives False revSites start) ops of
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
  emitBlockWith live env hasDeferred transientMap Nothing state blk

-- Direct post-Alloc block summary for hot/cold layout ordering.
-- Only recognizes proven runtime guard-failure edges (Bump.no, readyTest /
-- SmallInt / WHNF / header-tag / constructor-tag / signed overflow).
arm64OverflowSet :: Int -> [MachineInst] -> Bool
arm64OverflowSet flag rev = go 2 rev
  where
    go skips rem = case rem of
      Native (ACSet (VW f) CVS) : Native prev : _ ->
        f
          == flag
          && ( case prev of
                 AAdds (VInt _) (VInt _) (VInt _) -> True
                 AAddsI (VInt _) (VInt _) _ -> True
                 ASubs (VInt _) (VInt _) (VInt _) -> True
                 ASubsI (VInt _) (VInt _) _ -> True
                 _ -> False
             )
      Native (ACSet (VW f) CNE) : Native (ACmp (VInt h) (VInt s)) : Native (AASRI (VInt s') (VInt src) 63) : Native (AMul (VInt lo) (VInt x2) (VInt y2)) : Native (ASMulH (VInt h') (VInt x1) (VInt y1)) : _ ->
        f
          == flag
          && h'
          /= x1
          && h'
          /= y1
          && lo
          /= h'
          && src
          == lo
          && s'
          /= h'
          && ((x1 == x2 && y1 == y2) || (x1 == y2 && y1 == x2))
          && ((h == h' && s == s') || (h == s' && s == h'))
      inst@(Native (AOrrI _ _ 1)) : more ->
        if skips > 0 && L.not (IS.member flag (arm64AddDefs IS.empty inst)) then go (skips - 1) more else False
      inst@(Native (AMov _ _)) : more ->
        if skips > 0 && L.not (IS.member flag (arm64AddDefs IS.empty inst)) then go (skips - 1) more else False
      _ -> False

arm64IsControlInst :: MachineInst -> Bool
arm64IsControlInst inst = case inst of
  Native i -> case Layout.branch i of
    Layout.Ordinary -> case i of
      ABrk _ -> True
      _ -> False
    _ -> True
  Bump _ _ _ _ _ -> True
  Tail _ _ -> True
  Return _ -> True
  _ -> False

arm64AddDefs :: IntSet -> MachineInst -> IntSet
arm64AddDefs acc inst = case operands inst of
  (_, defs) ->
    L.foldlStrict
      ( \s r -> case virtualId r of
          Just v -> let s1 = IS.insert v s in seq s1 s1
          Nothing -> s
      )
      acc
      defs

arm64TraceSource :: Int -> IntSet -> [MachineInst] -> [Int]
arm64TraceSource reg clob0 rev =
  let initRes = if reg >= 0 && L.not (IS.member reg clob0) then [reg] else []
      go steps clob rem = case rem of
        [] -> initRes
        inst : more -> case inst of
          Native (AMov (VInt d) (VInt s)) ->
            if d == reg
              then
                if s >= 0 && L.not (IS.member s clob)
                  then if L.any (\x -> x == s) initRes then initRes else s : initRes
                  else initRes
              else
                if steps > 0
                  then go (steps - 1) (arm64AddDefs clob inst) more
                  else initRes
          _ ->
            let clob1 = arm64AddDefs clob inst
             in if IS.member reg clob1
                  then initRes
                  else
                    if steps > 0
                      then go (steps - 1) clob1 more
                      else initRes
   in go 2 clob0 rev

arm64SmallIntSources :: Int -> IntSet -> [MachineInst] -> [Int]
arm64SmallIntSources src clob0 rev =
  let dedup xs =
        L.foldlStrict (\acc x -> if L.any (\y -> y == x) acc then acc else x : acc) [] xs
   in case rev of
        Native (AAnd (VInt d) (VInt a) (VInt b)) : rest ->
          if d == src
            then
              if a < 0 || b < 0
                then []
                else
                  let clob1 = IS.insert d clob0
                   in dedup (L.append (arm64TraceSource a clob1 rest) (arm64TraceSource b clob1 rest))
            else arm64TraceSource src clob0 rev
        _ -> arm64TraceSource src clob0 rev

arm64GuardFail :: [Int] -> Int -> [MachineInst] -> Maybe GuardEdge
arm64GuardFail succs ctrlCount body =
  let mkGuard target kind regs =
        if L.null regs then Nothing else Just (GuardEdge target kind False regs)
   in if ctrlCount /= 2
        then Nothing
        else case succs of
          [s1, s2] ->
            if s1 == s2
              then Nothing
              else case L.reverse body of
                Native (AB slow) : Native (ACBNZ (VW f) fast) : Native (ACSet (VW f') CNE) : Native (ACmpI (VInt d) 0) : Native (AAndI (VInt d') (VInt src) mask) : restRev ->
                  if f == f' && d == d' && fast == s1 && slow == s2
                    then
                      let clob0 = IS.insert d (IS.singleton f)
                       in if mask == 15
                            then mkGuard slow coldKindForce (arm64TraceSource src clob0 restRev)
                            else
                              if mask == 1
                                then mkGuard slow (coldKindInt + coldKindString) (arm64SmallIntSources src clob0 restRev)
                                else Nothing
                    else Nothing
                Native (AB failLbl) : Native (ACBNZ (VW f) ok) : Native (ACSet (VW f') CEQ) : Native (ACmpI (VInt d) 8) : Native (AAndI (VInt d') (VInt src) 15) : restRev ->
                  if f == f' && d == d' && ok == s1 && failLbl == s2
                    then
                      let clob0 = IS.insert d (IS.singleton f)
                       in mkGuard failLbl (coldKindInt + coldKindString + coldKindTagField) (arm64TraceSource src clob0 restRev)
                    else Nothing
                Native (AB failLbl) : Native (ACBNZ (VW f) ok) : Native (ACSet (VW f') CEQ) : Native (ACmpI (VW t) tag) : Native (ALoad 8 (VW t') (VInt base) off) : restRev ->
                  if f == f' && t == t' && ok == s1 && failLbl == s2 && off == 0 - 8
                    then
                      let clob0 = IS.insert t (IS.singleton f)
                          regs = arm64TraceSource base clob0 restRev
                       in if tag == 6
                            then mkGuard failLbl coldKindInt regs
                            else if tag == 8 then mkGuard failLbl coldKindString regs else Nothing
                    else Nothing
                Native (AB failLbl) : Native (ACBNZ (VW f) ok) : shiftInst@(Native (ALSRI _ _ 16)) : Native (ACSet (VW f') CEQ) : Native (ACmpI (VInt d) 12) : Native (AAndI (VInt d') (VInt h) 239) : Native (ALoad 64 (VInt h') (VInt base) off) : restRev ->
                  if f == f' && d == d' && h == h' && ok == s1 && failLbl == s2 && off == 0 - 8 && L.not (IS.member f (arm64AddDefs IS.empty shiftInst))
                    then
                      let clob0 = arm64AddDefs (IS.insert h (IS.insert d (IS.singleton f))) shiftInst
                       in mkGuard failLbl coldKindTagField (arm64TraceSource base clob0 restRev)
                    else Nothing
                Native (AB ok) : Native (ACBNZ (VW f) failLbl) : restRev ->
                  if failLbl == s1 && ok == s2 && arm64OverflowSet f restRev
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
                        Nothing -> arm64GuardFail succs ctrlCount body
                   in LayoutBlock label (isTrap && L.null succs) calls allCold allColdBump hasHotExit bumpFail guardFail coldKinds coldArgs defSet succs
                inst : rest ->
                  let def1 = arm64AddDefs defSet inst
                      ctrl1 = if arm64IsControlInst inst then ctrlCount + 1 else ctrlCount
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
                                Native (ABrk _) -> go (LayoutScan calls ctrl1 allCold allColdBump hasHotExit True Nothing coldKinds coldArgs def1) rest
                                _ -> go (LayoutScan calls ctrl1 allCold allColdBump hasHotExit False Nothing coldKinds coldArgs def1) rest
                            )
                        )
            )
        )

hasArmCallSiteInBlocks :: Arm64ABI -> Frame -> [MachineBlock] -> Bool
hasArmCallSiteInBlocks variant frame blocks = case blocks of
  [] -> False
  MachineBlock _ body _ : rest ->
    if hasCallInInsts body then True else hasArmCallSiteInBlocks variant frame rest
  where
    hasCallInInsts insts = case insts of
      [] -> False
      Call _ _ _ : _ -> True
      Tail _ args : rest -> if L.not (canTailFor variant frame args) then True else hasCallInInsts rest
      _ : rest -> hasCallInInsts rest

emitCore :: Maybe SM.Input -> Arm64ABI -> Ranges -> MachineFunction -> Allocation -> Frame -> IntMap [Frame] -> Either String F.Positioned
emitCore maybeLow variant live@(Ranges _ across) fn@(MachineFunction _ params _ blocks) alloc@(Allocation _ _ saved _) frame@(Frame _ _ base offsets _ _ _) transientMap =
  let hasDeferred = L.not (IM.null transientMap)
      env = Env variant alloc frame Nothing
      start = L.reverse (L.append (prologue frame) (receive env params))
      ordered = orderHotCold summarizeLayoutBlock blocks
      wantSm = case maybeLow of
        Nothing -> False
        Just _ -> hasDeferred || hasArmCallSiteInBlocks variant frame blocks
      normFrameBytes = frameSize frame
      normSavedMask = SM.encodeArm64DenseMask saved
      maybeSmMapRes = case maybeLow of
        Just low ->
          -- A true tail call can export an invalid address even when
          -- this function needs no stack-map records of its own.
          case SM.rootKindsForInput (Just siteLives) low offsets of
            Left err -> Left err
            Right rk ->
              if L.not wantSm
                then Right Nothing
                else
                  let allocaRange = SM.allocaRangeOf base offsets
                      smCtx = ArmSiteBuildCtx rk normFrameBytes normSavedMask allocaRange
                   in Right (Just (smCtx, siteLives))
        Nothing -> Right Nothing
      -- Share exact CFG liveness between provenance checks and emission.
      siteLives = if IS.null across then emptySiteLives blocks else callSiteLiveThrough fn
   in case maybeSmMapRes of
        Left err -> Left err
        Right maybeSmMap ->
          case L.foldEither (emitBlockWith live env hasDeferred transientMap maybeSmMap) (EmitState (Layout.Blocks IM.empty start) 0 []) ordered of
            Left err -> Left err
            Right (EmitState rev callBlocks revSites) ->
              if hasDeferred && callBlocks /= IM.size transientMap
                then Left "transient frame map contains unknown block label"
                else case Layout.positionBranches (Layout.fallthrough (Layout.threadJumps rev)) of
                  Left err -> Left err
                  Right code -> case Verify.verifyPositioned code of
                    Left err -> Left err
                    Right () ->
                      if L.null revSites
                        then Right code
                        else
                          let plan = SM.FunctionStackMapPlan hasDeferred True True normFrameBytes normSavedMask (L.reverse revSites)
                           in seq plan (Right (F.withStackMapPlan plan code))

emitFor :: Arm64ABI -> Ranges -> MachineFunction -> Allocation -> Frame -> IntMap [Frame] -> Either String F.Positioned
emitFor = emitCore Nothing

emitForWithStackMap :: LowFunction -> Arm64ABI -> Ranges -> MachineFunction -> Allocation -> Frame -> IntMap [Frame] -> Either String F.Positioned
emitForWithStackMap low = emitCore (Just (SM.ordinaryInput low))

emit :: Ranges -> MachineFunction -> Allocation -> Frame -> IntMap [Frame] -> Either String F.Positioned
emit = emitFor DarwinArm64ABI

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

preFirstBody :: Arm64ABI -> Frame -> [MachineInst] -> Bool
preFirstBody variant empty insts = case insts of
  [] -> False
  inst : rest -> case inst of
    FrameIndex _ _ _ -> True
    Call _ _ _ -> True
    Tail _ args -> if canTailFor variant empty args then preFirstBody variant empty rest else True
    _ -> preFirstBody variant empty rest

preScanBlocks :: Arm64ABI -> Frame -> Int -> Int -> Bool -> Bool -> [MachineBlock] -> DeferPre
preScanBlocks variant empty calls singleLbl allCold allColdOrBump remaining =
  seq
    calls
    ( seq
        singleLbl
        ( case remaining of
            [] -> DeferPre calls singleLbl allCold allColdOrBump False
            MachineBlock label body _ : more ->
              preScanInsts variant empty label calls singleLbl allCold allColdOrBump body more
        )
    )

preScanInsts :: Arm64ABI -> Frame -> Int -> Int -> Int -> Bool -> Bool -> [MachineInst] -> [MachineBlock] -> DeferPre
preScanInsts variant empty label calls singleLbl allCold allColdOrBump insts moreBlocks =
  seq
    calls
    ( seq
        singleLbl
        ( case insts of
            [] -> preScanBlocks variant empty calls singleLbl allCold allColdOrBump moreBlocks
            inst : rest -> case inst of
              FrameIndex _ _ _ -> DeferPre calls singleLbl allCold allColdOrBump True
              Call _ target args ->
                let nextCalls = calls + 1
                    nextSingle = if calls == 0 then label else singleLbl
                 in if nextCalls > 24 || argumentBytesFor variant args > maxDeferredOutgoingBytes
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
                         in seq nextCalls (seq nextSingle (seq nextCold (seq nextColdOrBump (preScanInsts variant empty label nextCalls nextSingle nextCold nextColdOrBump rest moreBlocks))))
              Tail _ args ->
                if canTailFor variant empty args
                  then preScanInsts variant empty label calls singleLbl allCold allColdOrBump rest moreBlocks
                  else DeferPre calls singleLbl allCold allColdOrBump True
              _ -> preScanInsts variant empty label calls singleLbl allCold allColdOrBump rest moreBlocks
        )
    )

-- Keep functions with cold slow-path calls frameless on their hot paths.
-- Runs a zero-allocation direct scalar pre-filter over post-Select blocks;
-- single-call forward-DAG candidates inspect only block labels/successors, and
-- multi-call/cyclic candidates build DeferBlock summaries via direct scalar recursion.
deferKindFor :: Arm64ABI -> MachineFunction -> DeferKind
deferKindFor variant (MachineFunction _ params _ blocks) = case blocks of
  [] -> NoDefer
  [_] -> NoDefer
  MachineBlock first firstBody _ : restBlocks ->
    let empty = emptyFrameFor variant params
     in if preFirstBody variant empty firstBody
          then NoDefer
          else case preScanBlocks variant empty 0 first True True restBlocks of
            DeferPre preCalls preSingle preAllCold preAllColdOrBump preBad ->
              if preBad || preCalls < 1 || preCalls > 24 || (preCalls >= 2 && L.not preAllColdOrBump)
                then NoDefer
                else
                  if preCalls == 1
                    then case analyzeDeferSingleDag first preSingle (buildDeferEdges blocks) of
                      Just kind -> kind
                      Nothing -> analyzeDeferSlow first (buildDeferBlocks blocks)
                    else analyzeDeferMulti first preAllCold (buildDeferBlocks blocks)

canDeferFor :: Arm64ABI -> MachineFunction -> Bool
canDeferFor variant fn = case deferKindFor variant fn of
  NoDefer -> False
  _ -> True

canDefer :: Calls -> MachineFunction -> IntMap [Int] -> Bool
canDefer _ fn _ = canDeferFor DarwinArm64ABI fn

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

planFunctionWithPeersFor :: Arm64ABI -> MachineFunction -> IntMap [Int] -> Ordered -> IntSet -> Peers -> Either String (Plan, IntMap [IntSet])
planFunctionWithPeersFor variant fn@(MachineFunction _ params _ blocks) _ sorted across peers =
  let calls = callsIn fn
      sites = callSiteLiveThrough fn
      acrossFP = fpCrossings sorted across
      summaries = L.map fpBlock blocks
      guarded = guardedBoxes summaries
      flags (FPBlock b _ _ _ names _) = (b, L.map (coldFPSite guarded b) names)
      -- Apply block weights to both dense and graph orders, without
      -- perturbing the raw counts used by single-use rewrites.
      ranked = if IS.null across then sorted else fpPriorities guarded summaries sorted
      allowed = if IS.null acrossFP then across else hotCrossings across acrossFP sites (IM.fromList (L.map flags summaries))
      alloc = allocateOrderedWithPeers ranked allowed peers
      lives = if IS.null acrossFP then IM.empty else sites
      masks = coldFPMasks preservedFP alloc lives
      normal = case buildPlannedFP masks variant calls fn alloc of
        Left err -> Left err
        Right frame -> Right (Plan alloc frame 0 IM.empty, lives)
      volatile = if IS.null acrossFP then ranked else loopFPOrder (L.map loopBlock blocks) ranked
      attempt =
        if IS.null across
          then Just alloc
          else case tryVolatileWithPeers volatile peers of
            Just ok -> Just ok
            Nothing -> tryVolatileUnbiased volatile
   in case deferKindFor variant fn of
        NoDefer -> normal
        kind -> case attempt of
          Just candidate@(Allocation homes 0 0 0) ->
            let siteLives =
                  if IS.null across
                    then emptySiteLives blocks
                    else case kind of
                      DeferSingle singleSite -> IM.singleton singleSite [across]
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
                                                  let tmp = transientFrameFP (fpMask homes 0 through) (argumentBytesFor variant args) siteMask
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
                      else Right (Plan candidate (emptyFrameFor variant params) unionMask transientMap, siteLives)
                  _ -> normal
          _ -> normal

planFunctionWithSitesFor :: Arm64ABI -> MachineFunction -> IntMap [Int] -> Ordered -> IntSet -> Either String (Plan, IntMap [IntSet])
planFunctionWithSitesFor variant fn preds sorted across =
  planFunctionWithPeersFor variant fn preds sorted across NoPeers

planFunctionFor :: Arm64ABI -> MachineFunction -> IntMap [Int] -> Ordered -> IntSet -> Either String Plan
planFunctionFor variant fn preds sorted across =
  L.mapEither L.fst (planFunctionWithSitesFor variant fn preds sorted across)

planFunction :: MachineFunction -> IntMap [Int] -> Ordered -> IntSet -> Either String Plan
planFunction = planFunctionFor DarwinArm64ABI

-- The diagnostic path demands these exact same stage results before
-- switching clocks. No instrumentation is needed in normal builds.
data Assigned = Assigned Ranges Plan

assignMachineWith :: Arm64ABI -> Verify.ReturnPolicy -> MachineFunction -> Either String Assigned
assignMachineWith variant policy fn =
  let finish live@(Ranges _ across) predecessors sorted peers = case planFunctionWithPeersFor variant fn predecessors sorted across peers of
        Left err -> Left err
        Right (plan, siteLives) -> case plan of
          Plan alloc frame _ transientMap ->
            case Verify.verifyDeferredCallsWith variant fn siteLives live sorted alloc frame transientMap of
              Left err -> Left err
              Right () -> Right (Assigned live plan)
   in case Dense.prepareWithPeers policy fn of
        Just (Dense.DenseWithPeers live sorted predecessors peers) -> finish live predecessors sorted peers
        Nothing -> case Verify.verifyAnalysisWith policy fn of
          Left err -> Left err
          Right (Analysis live _ predecessors _ _) -> finish live predecessors (orderIntervals live) (collectSparsePeers fn)

assignMachineFor :: Arm64ABI -> MachineFunction -> Either String Assigned
assignMachineFor variant = assignMachineWith variant Verify.OptInPublicPair

assignMachine :: MachineFunction -> Either String Assigned
assignMachine = assignMachineFor DarwinArm64ABI

emitAssignedFor :: Arm64ABI -> MachineFunction -> Assigned -> Either String F.Positioned
emitAssignedFor variant fn (Assigned live (Plan alloc frame _ transient)) =
  emitFor variant live fn alloc frame transient

emitAssignedForWithStackMap :: LowFunction -> Arm64ABI -> MachineFunction -> Assigned -> Either String F.Positioned
emitAssignedForWithStackMap low = emitInput (SM.ordinaryInput low)

emitInput :: SM.Input -> Arm64ABI -> MachineFunction -> Assigned -> Either String F.Positioned
emitInput input variant fn (Assigned live (Plan alloc frame _ transient)) =
  emitCore (Just input) variant live fn alloc frame transient

emitAssigned :: MachineFunction -> Assigned -> Either String F.Positioned
emitAssigned = emitAssignedFor DarwinArm64ABI

positionMachineWith :: Arm64ABI -> Verify.ReturnPolicy -> MachineFunction -> Either String F.Positioned
positionMachineWith variant policy fn = L.bindEither (assignMachineWith variant policy fn) (emitAssignedFor variant fn)

positionMachineFor :: Arm64ABI -> MachineFunction -> Either String F.Positioned
positionMachineFor variant = positionMachineWith variant Verify.OptInPublicPair

positionMachine :: MachineFunction -> Either String F.Positioned
positionMachine = positionMachineFor DarwinArm64ABI

lowerPositionedWith :: Arm64ABI -> Verify.ReturnPolicy -> LowFunction -> Either String F.Positioned
lowerPositionedWith variant policy fn = lowerInput variant policy (SM.ordinaryInput fn)

lowerInput :: Arm64ABI -> Verify.ReturnPolicy -> SM.Input -> Either String F.Positioned
lowerInput variant policy input = case SM.inputFunction input of
  fn@(LowFunction name public _ rets _) ->
    let publicRejected = case policy of
          Verify.StrictReturns _ -> public && L.length rets > 1
          Verify.OptInPublicPair -> False
     in if publicRejected
          then Left ("native function " ++ name ++ ": public function cannot return multiple values")
          else
            L.mapLeft
              (\msg -> "native function " ++ name ++ ": " ++ msg)
              (L.bindEither (Select.selectFunction fn) (\m -> L.bindEither (assignMachineWith variant policy m) (emitInput input variant m)))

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
