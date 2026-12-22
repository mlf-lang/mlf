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
import qualified Bootstrap.Set as S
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

resident :: Env -> Registers Home -> Bool -> Int -> [Frame] -> Bool -> [A64Inst] -> [MachineInst] -> Either String ([A64Inst], Bool)
resident env homes hasDeferred label frames sawCall acc body =
  seq
    acc
    ( case body of
        [] ->
          if L.null frames
            then Right (acc, sawCall)
            else Left ("block " ++ showInt label ++ ": unused transient frame")
        Native i : more -> case physicalInst homes (shape i) of
          Left msg -> Left msg
          Right op -> seq op (resident env homes hasDeferred label frames sawCall (op : acc) more)
        Call results target args : more ->
          if hasDeferred
            then case frames of
              [] -> Left ("block " ++ showInt label ++ ": missing transient frame for call")
              tmp : restFrames ->
                let callEnv = case env of
                      Env abi alloc frame _ -> Env abi alloc frame (Just tmp)
                    code = invoke callEnv False target args results
                    nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                 in seq nextAcc (resident env homes hasDeferred label restFrames True nextAcc more)
            else case env of
              Env _ _ frame _ ->
                if L.not (Verify.hasEntryCallFrame frame)
                  then Left ("block " ++ showInt label ++ ": non-deferred call requires an entry call frame")
                  else
                    let code = invoke env False target args results
                        nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                     in seq nextAcc (resident env homes hasDeferred label frames True nextAcc more)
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
                         in seq nextAcc (resident env homes hasDeferred label frames sawCall nextAcc more)
              else
                let code = invoke env True target args []
                    nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                 in seq nextAcc (resident env homes hasDeferred label frames sawCall nextAcc more)
        inst : more -> case emitInst env acc inst of
          Left msg -> Left msg
          Right next -> resident env homes hasDeferred label frames sawCall next more
    )

emitOps :: Env -> Bool -> Int -> [Frame] -> Bool -> [A64Inst] -> [MachineInst] -> Either String ([A64Inst], Bool)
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
                      Env abi alloc frame _ -> Env abi alloc frame (Just tmp)
                    code = invoke callEnv False target args results
                    nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                 in seq nextAcc (emitOps env hasDeferred label restFrames True nextAcc more)
            else case env of
              Env _ _ frame _ ->
                if L.not (Verify.hasEntryCallFrame frame)
                  then Left ("block " ++ showInt label ++ ": non-deferred call requires an entry call frame")
                  else
                    let code = invoke env False target args results
                        nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                     in seq nextAcc (emitOps env hasDeferred label frames True nextAcc more)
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
                         in seq nextAcc (emitOps env hasDeferred label frames sawCall nextAcc more)
              else
                let code = invoke env True target args []
                    nextAcc = L.foldlStrict (\xs x -> x : xs) acc code
                 in seq nextAcc (emitOps env hasDeferred label frames sawCall nextAcc more)
        inst : more -> case emitInst env acc inst of
          Left msg -> Left msg
          Right next -> emitOps env hasDeferred label frames sawCall next more
    )

data EmitState = EmitState !Layout.Blocks !Int

emitBlock :: Ranges -> Env -> Bool -> IntMap [Frame] -> EmitState -> MachineBlock -> Either String EmitState
emitBlock live env hasDeferred transientMap (EmitState (Layout.Blocks hops acc) callBlocks) (MachineBlock label body _) =
  let start = ALabel label : acc
      ops = foldTests live body
      siteFrames = IM.findWithDefault [] label transientMap
      emitted = case env of
        Env _ (Allocation homes 0 _) _ _ -> resident env homes hasDeferred label siteFrames False start ops
        _ -> emitOps env hasDeferred label siteFrames False start ops
   in case emitted of
        Left err -> Left err
        Right (rev, sawCall) ->
          if hasDeferred && L.not sawCall && IM.member label transientMap
            then Left ("block " ++ showInt label ++ ": unexpected transient frame for call-free block")
            else
              let nextCount = if sawCall then callBlocks + 1 else callBlocks
                  finished = Layout.finishBlock hops rev
               in seq nextCount (seq finished (Right (EmitState finished nextCount)))

emitFor :: Arm64ABI -> Ranges -> MachineFunction -> Allocation -> Frame -> IntMap [Frame] -> Either String F.Positioned
emitFor variant live (MachineFunction _ params _ blocks) alloc frame transientMap =
  let hasDeferred = L.not (IM.null transientMap)
      env = Env variant alloc frame Nothing
      start = L.reverse (L.append (prologue frame) (receive env params))
   in case L.foldEither (emitBlock live env hasDeferred transientMap) (EmitState (Layout.Blocks IM.empty start) 0) blocks of
        Left err -> Left err
        Right (EmitState rev callBlocks) ->
          if hasDeferred && callBlocks /= IM.size transientMap
            then Left "transient frame map contains unknown block label"
            else case Layout.positionBranches (Layout.fallthrough (Layout.threadJumps rev)) of
              Left err -> Left err
              Right code -> L.mapEither (\_ -> code) (Verify.verifyPositioned code)

emit :: Ranges -> MachineFunction -> Allocation -> Frame -> IntMap [Frame] -> Either String F.Positioned
emit = emitFor DarwinArm64ABI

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

-- Strictly iterative Tarjan SCC from `first`. Marks every node belonging to a
-- multi-node SCC or possessing a self-loop, and counts reachable nodes.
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

-- Keep functions with cold slow-path calls frameless on their hot paths.
-- Built directly from post-Select MachineFunction blocks (never relying on
-- AllocDense's possibly-empty predecessor map) with O(V+E) iterative Tarjan SCC.
-- Runs a zero-allocation linear pre-filter and a single-pass forward-DAG fast
-- path before falling back to full DeferCfg + Tarjan for cyclic/out-of-order CFGs.
deferKindFor :: Arm64ABI -> MachineFunction -> DeferKind
deferKindFor variant (MachineFunction _ params _ blocks) = case blocks of
  [] -> NoDefer
  [_] -> NoDefer
  MachineBlock first firstBody _ : restBlocks ->
    let empty = emptyFrameFor variant params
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
              Tail _ args -> L.not (canTailFor variant empty args)
              _ -> False
        preInst label state@(DeferPre calls singleLbl allCold allColdOrBump bad) inst =
          if bad
            then state
            else case inst of
              FrameIndex _ _ _ -> DeferPre calls singleLbl allCold allColdOrBump True
              Call _ target args ->
                let nextCalls = calls + 1
                    nextSingle = if calls == 0 then label else singleLbl
                    over = nextCalls > 24 || argumentBytesFor variant args > maxDeferredOutgoingBytes
                    coldHit = isCold target
                    nextCold = allCold && coldHit
                    nextColdOrBump = allColdOrBump && (coldHit || isBumpFallback target)
                 in DeferPre nextCalls nextSingle nextCold nextColdOrBump over
              Tail _ args ->
                if canTailFor variant empty args then state else DeferPre calls singleLbl allCold allColdOrBump True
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
                                let over = argumentBytesFor variant args > maxDeferredOutgoingBytes
                                 in DeferBlockScan (calls + 1) hasExit (bad || over) bumpEdge False
                              Tail _ args ->
                                let ok = canTailFor variant empty args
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

planFunctionWithSitesFor :: Arm64ABI -> MachineFunction -> IntMap [Int] -> Ordered -> IntSet -> Either String (Plan, IntMap [IntSet])
planFunctionWithSitesFor variant fn@(MachineFunction _ params _ blocks) _ sorted across =
  let calls = callsIn fn
      normal =
        let alloc = allocateOrdered sorted across
         in case buildPlannedFor variant calls fn alloc of
              Left err -> Left err
              Right frame -> Right (Plan alloc frame 0 IM.empty, IM.empty)
   in case deferKindFor variant fn of
        NoDefer -> normal
        kind -> case allocateOrdered sorted IS.empty of
          candidate@(Allocation homes 0 0) ->
            let siteLives =
                  if IS.null across
                    then emptySiteLives blocks
                    else case kind of
                      DeferSingle singleSite -> IM.singleton singleSite [across]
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
                                                  let tmp = transientFrame (argumentBytesFor variant args) siteMask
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
  let finish live@(Ranges _ across) predecessors sorted = case planFunctionWithSitesFor variant fn predecessors sorted across of
        Left err -> Left err
        Right (plan, siteLives) -> case plan of
          Plan alloc frame _ transientMap ->
            case Verify.verifyDeferredCallsWith variant fn siteLives live sorted alloc frame transientMap of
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
