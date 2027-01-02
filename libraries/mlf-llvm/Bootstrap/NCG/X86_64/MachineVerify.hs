-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.MachineVerify where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.Defer (checkFPSite, checkNormalFP, guardedBoxes, loopFPOrder)
import Bootstrap.NCG.X86_64.Alloc
import qualified Bootstrap.NCG.X86_64.Fixup as F
import Bootstrap.NCG.X86_64.Frame
import Bootstrap.NCG.X86_64.Machine
import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Verify as NativeVerify
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Allowed private two-value return shapes (single source of truth in
-- Bootstrap.Native.Verify): all 9 symmetric 64-bit scalar pairs from
-- {LGc, LI64, LF64} x {LGc, LI64, LF64}, carried in volatile GP
-- (RAX, RDX) and/or FP (XMM0, XMM1) return registers on both SysV64
-- and Win64 (strictly avoiding Win64 non-volatile XMM6..XMM15).
validPrivateDualShape :: [LowType] -> Bool
validPrivateDualShape = NativeVerify.validPrivateDualShape

sameReturnTypes :: [LowType] -> [LowType] -> Bool
sameReturnTypes xs ys = case (xs, ys) of
  ([], []) -> True
  (x : xr, y : yr) -> sameType x y && sameReturnTypes xr yr
  _ -> False

-- Multi-return ABI verification policy:
-- - StrictReturns privateDualTypes (production default on both ABIs):
--     * public definitions must have <= 1 return value;
--     * private dual-return definitions must match validPrivateDualShape
--       (any {LGc, LI64, LF64} x {LGc, LI64, LF64} pair) and match their unit declaration;
--     * dual-return Call or Tail must target a named Symbol whose unit
--       declaration is a validPrivateDualShape matching the call/tail types.
-- - OptInPublicPair (explicit opt-in for low-level SysV64 C pair tests):
--     * permits public 2-return under ABISysV64 only;
--     * still rejects public 2-return under ABIWin64, > 2 returns on both
--       ABIs, and indirect dual-return Call/Tail on both ABIs.
data ReturnPolicy
  = StrictReturns (String -> Maybe [LowType])
  | OptInPublicPair

unique :: [X64Reg] -> Bool
unique regs = case regs of
  [] -> True
  [a] -> case virtualId a of
    Nothing -> False
    Just _ -> True
  [a, b] -> case (virtualId a, virtualId b) of
    (Just x, Just y) -> x /= y
    _ -> False
  _ ->
    let ids = L.mapMaybe virtualId regs
     in IS.size (IS.fromList ids) == L.length regs

typed :: (LowType, Operand) -> Bool
typed (ty, op) = case op of
  Reg r -> floating r == isDouble ty && word32 r == (bitWidth ty <= 32)
  Symbol s -> bitWidth ty == 64 && L.not (isDouble ty) && stringLength s > 0
  Literal _ -> True

targetOK :: Operand -> Bool
targetOK target = case target of
  Symbol s -> stringLength s > 0
  Reg r -> case r of
    VInt _ -> True
    _ -> False
  _ -> False

-- Indirect dual-return calls and tails are unconditionally forbidden on
-- both ABIs. In production mode, direct dual-return calls/tails must also
-- target a declared private dual-return worker whose exact return types
-- match the call/tail result types and validPrivateDualShape.
dualTargetOK :: ReturnPolicy -> [LowType] -> Operand -> Bool
dualTargetOK policy expected target = case target of
  Symbol s ->
    stringLength s
      > 0
      && case policy of
        StrictReturns privateDualTypes -> case privateDualTypes s of
          Just declared -> validPrivateDualShape declared && sameReturnTypes declared expected
          Nothing -> False
        OptInPublicPair -> True
  _ -> False

callResults :: [(Int, LowType)] -> Bool
callResults values = case values of
  [] -> True
  [_] -> True
  [(a, _), (b, _)] -> a /= b
  _ -> False

matches :: [LowType] -> [(LowType, Operand)] -> Bool
matches returns args = case returns of
  [] -> L.null args
  t : ts -> case args of
    [] -> False
    value@(u, _) : more -> sameType t u && typed value && matches ts more

isVGP :: X64Reg -> Bool
isVGP r = case r of
  VInt _ -> True
  VE _ -> True
  _ -> False

isVInt :: X64Reg -> Bool
isVInt r = case r of
  VInt _ -> True
  _ -> False

isVE :: X64Reg -> Bool
isVE r = case r of
  VE _ -> True
  _ -> False

isVFP :: X64Reg -> Bool
isVFP r = case r of
  VFloat _ -> True
  _ -> False

sameVGP :: X64Reg -> X64Reg -> Bool
sameVGP a b = (isVInt a && isVInt b) || (isVE a && isVE b)

-- Every parallel copy pair must preserve register class (GP vs FP) and width.
validCopy :: (X64Reg, Operand) -> Bool
validCopy (dst, src) = case src of
  Reg s -> (isVInt dst && isVInt s) || (isVE dst && isVE s) || (isVFP dst && isVFP s)
  Symbol sym -> isVInt dst && stringLength sym > 0
  Literal _ -> isVGP dst || isVFP dst

-- Track block termination, switch-tail mode (after an early JumpIfEq*),
-- pending key Constant temporary, all switch-tail defined ids (which must
-- never escape the block), and remaining successor list.
data State = State !Bool !Bool !(Maybe Int) !IntSet [Int] | Invalid String

instruction :: ReturnPolicy -> [LowType] -> State -> MachineInst -> State
instruction _ _ bad@(Invalid _) _ = bad
instruction policy returns st@(State ended inSwitch pendingTmp switchDefs targets) inst =
  let next = st
      finish = State True inSwitch pendingTmp switchDefs targets
      edge target end nextSwitch nextPending = case targets of
        [] -> Invalid "branch omitted from successor list"
        t : rest ->
          if t == target
            then State end nextSwitch nextPending switchDefs rest
            else Invalid "branch and successor list disagree"
      twoEdges yes no = case targets of
        [a, b] ->
          if a == yes && b == no
            then State True inSwitch pendingTmp switchDefs []
            else Invalid "two-way branch and successor list disagree"
        _ -> Invalid "two-way branch requires exactly two successors"
      checkNotSwitch body =
        if inSwitch
          then Invalid "non-switch instruction after early switch jump"
          else body
   in if ended
        then Invalid "instruction after terminator"
        else case inst of
          Native i -> case i of
            XJmp l -> case pendingTmp of
              Nothing -> edge l True inSwitch Nothing
              Just _ -> Invalid "unconsumed switch key constant before fallback jump"
            XUd2 -> checkNotSwitch finish
            XNop -> checkNotSwitch next
            XMov d a -> checkNotSwitch (if sameVGP d a then next else Invalid "invalid virtual XMov")
            XMovSD d a -> checkNotSwitch (if isVFP d && isVFP a then next else Invalid "invalid virtual XMovSD")
            _ -> Invalid "physical-only instruction in virtual program"
          Constant d _ ->
            if L.not (isVGP d || isVFP d)
              then Invalid "constant target must be virtual"
              else
                if inSwitch
                  then case (pendingTmp, virtualId d) of
                    (Nothing, Just v) ->
                      if isVGP d
                        then
                          let defs' = IS.insert v switchDefs
                           in seq defs' (State False True (Just v) defs' targets)
                        else Invalid "non-GP switch key constant"
                    _ -> Invalid "nested or malformed constant in switch tail"
                  else next
          Address d s -> checkNotSwitch (if isVInt d && stringLength s > 0 then next else Invalid "invalid virtual address")
          Alu _ d a b -> checkNotSwitch (if sameVGP d a && sameVGP d b then next else Invalid "mismatched Alu operands")
          AluImm _ d a imm ->
            checkNotSwitch
              ( if sameVGP d a && (if isVInt d then fitsImm32 imm else imm >= (0 - 2147483648) && imm <= 4294967295)
                  then next
                  else Invalid "invalid AluImm operands"
              )
          ShiftImm _ d a n ->
            checkNotSwitch
              ( if sameVGP d a && n >= 0 && n < (if isVInt d then 64 else 32)
                  then next
                  else Invalid "invalid ShiftImm operands"
              )
          ShiftVar _ d a b -> checkNotSwitch (if sameVGP d a && sameVGP d b then next else Invalid "mismatched ShiftVar operands")
          DivRem MDivSMulH d a b -> checkNotSwitch (if isVInt d && isVInt a && isVInt b then next else Invalid "SMulH requires i64 operands")
          DivRem _ d a b -> checkNotSwitch (if sameVGP d a && sameVGP d b then next else Invalid "mismatched DivRem operands")
          Overflow _ d f a b ->
            checkNotSwitch
              ( if isVInt d && isVE f && isVInt a && isVInt b && unique [d, f]
                  then next
                  else Invalid "invalid Overflow operands"
              )
          OverflowImm _ d f a imm ->
            checkNotSwitch
              ( if isVInt d && isVE f && isVInt a && fitsImm32 imm && unique [d, f]
                  then next
                  else Invalid "invalid OverflowImm operands"
              )
          FAlu _ d a b -> checkNotSwitch (if isVFP d && isVFP a && isVFP b then next else Invalid "invalid FAlu operands")
          Unary op d a ->
            checkNotSwitch
              ( let ok = case op of
                      MClz -> sameVGP d a
                      MCtz -> sameVGP d a
                      MPopCount -> sameVGP d a
                      MByteSwap -> sameVGP d a
                      MSIToFP -> isVFP d && isVGP a
                      MFSqrt -> isVFP d && isVFP a
                      MBitcastGPToFP -> isVFP d && isVInt a
                      MBitcastFPToGP -> isVInt d && isVFP a
                      MZExt8 -> isVGP d && isVE a
                      MZExt16 -> isVGP d && isVE a
                      MZExt32 -> isVInt d && isVE a
                      MSExt8 -> isVGP d && isVE a
                      MSExt16 -> isVGP d && isVE a
                      MSExt32 -> isVInt d && isVE a
                      MTrunc8 -> isVE d && isVGP a
                      MTrunc16 -> isVE d && isVGP a
                      MTrunc32 -> isVE d && isVInt a
                 in if ok then next else Invalid "invalid Unary operands"
              )
          ICmp _ d a b -> checkNotSwitch (if isVE d && sameVGP a b then next else Invalid "invalid ICmp operands")
          ICmpImm _ d a imm ->
            checkNotSwitch
              ( if isVE d && isVGP a && (if isVInt a then fitsImm32 imm else imm >= (0 - 2147483648) && imm <= 4294967295)
                  then next
                  else Invalid "invalid ICmpImm operands"
              )
          FCmp _ d a b -> checkNotSwitch (if isVE d && isVFP a && isVFP b then next else Invalid "invalid FCmp operands")
          SelectVal d p a b ->
            checkNotSwitch
              ( if isVE p && ((sameVGP d a && sameVGP d b) || (isVFP d && isVFP a && isVFP b))
                  then next
                  else Invalid "invalid SelectVal operands"
              )
          SelectCmp _ d ca cb a b ->
            checkNotSwitch
              ( if sameVGP ca cb && ((sameVGP d a && sameVGP d b) || (isVFP d && isVFP a && isVFP b))
                  then next
                  else Invalid "invalid SelectCmp operands"
              )
          SelectCmpImm _ d ca imm a b ->
            checkNotSwitch
              ( if isVGP ca
                  && (if isVInt ca then fitsImm32 imm else imm >= (0 - 2147483648) && imm <= 4294967295)
                  && ((sameVGP d a && sameVGP d b) || (isVFP d && isVFP a && isVFP b))
                  then next
                  else Invalid "invalid SelectCmpImm operands"
              )
          SelectTestImm _ d ca imm a b ->
            checkNotSwitch
              ( if isVGP ca
                  && (if isVInt ca then fitsImm32 imm else imm >= (0 - 2147483648) && imm <= 4294967295)
                  && ((sameVGP d a && sameVGP d b) || (isVFP d && isVFP a && isVFP b))
                  then next
                  else Invalid "invalid SelectTestImm operands"
              )
          Load w d base disp ->
            checkNotSwitch
              ( let okDst = if w == 64 then isVInt d || isVFP d else (w == 8 || w == 16 || w == 32) && isVE d
                 in if okDst && isVInt base && fitsImm32 disp then next else Invalid "invalid Load"
              )
          Store w val base disp ->
            checkNotSwitch
              ( let okVal = if w == 64 then isVInt val || isVFP val else (w == 8 || w == 16 || w == 32) && isVE val
                 in if okVal && isVInt base && fitsImm32 disp then next else Invalid "invalid Store"
              )
          StoreImm w base disp imm ->
            checkNotSwitch
              ( if isVInt base && fitsImm32 disp && fitsStoreImm w imm
                  then next
                  else Invalid "invalid StoreImm"
              )
          BranchNZ p yes no -> checkNotSwitch (if isVGP p then twoEdges yes no else Invalid "invalid BranchNZ")
          BranchOverflow _ d a b yes no ->
            checkNotSwitch
              ( if isVInt d && isVInt a && isVInt b
                  then twoEdges yes no
                  else Invalid "invalid BranchOverflow operands"
              )
          BranchOverflowImm _ d a imm yes no ->
            checkNotSwitch
              ( if isVInt d && isVInt a && fitsImm32 imm
                  then twoEdges yes no
                  else Invalid "invalid BranchOverflowImm operands"
              )
          BranchCmp _ a b yes no -> checkNotSwitch (if sameVGP a b then twoEdges yes no else Invalid "invalid BranchCmp")
          BranchFCmp _ a b yes no -> checkNotSwitch (if isVFP a && isVFP b then twoEdges yes no else Invalid "invalid BranchFCmp")
          BranchCmpImm _ a imm yes no ->
            checkNotSwitch
              ( if isVGP a && (if isVInt a then fitsImm32 imm else imm >= (0 - 2147483648) && imm <= 4294967295)
                  then twoEdges yes no
                  else Invalid "invalid BranchCmpImm"
              )
          BranchTestImm _ a imm yes no ->
            checkNotSwitch
              ( if isVGP a && (if isVInt a then fitsImm32 imm else imm >= (0 - 2147483648) && imm <= 4294967295)
                  then twoEdges yes no
                  else Invalid "invalid BranchTestImm"
              )
          JumpIfEq a b target ->
            if L.not (sameVGP a b)
              then Invalid "invalid JumpIfEq"
              else case pendingTmp of
                Nothing -> edge target False True Nothing
                Just v -> case virtualId b of
                  Just u ->
                    if u == v
                      then edge target False True Nothing
                      else Invalid "switch key constant not consumed by JumpIfEq"
                  Nothing -> Invalid "switch key constant not consumed by JumpIfEq"
          JumpIfEqImm a imm target ->
            case pendingTmp of
              Just _ -> Invalid "unconsumed switch key constant before JumpIfEqImm"
              Nothing ->
                if isVGP a && (if isVInt a then fitsImm32 imm else imm >= (0 - 2147483648) && imm <= 4294967295)
                  then edge target False True Nothing
                  else Invalid "invalid JumpIfEqImm"
          Bump d bytes mask y n ->
            checkNotSwitch
              ( if isVInt d && validBump bytes mask && y /= n
                  then twoEdges y n
                  else Invalid "invalid nursery bump result or edges"
              )
          FrameIndex d _ _ -> checkNotSwitch (if isVInt d then next else Invalid "frame index must be an address")
          Parallel pairs ->
            checkNotSwitch
              ( if unique (L.map L.fst pairs) && L.all validCopy pairs
                  then next
                  else Invalid "invalid or duplicate parallel copy"
              )
          Call result fn args ->
            checkNotSwitch
              ( if L.not (callResults result)
                  then Invalid "invalid call result registers"
                  else
                    if L.length result > 1 && L.not (dualTargetOK policy (L.map L.snd result) fn)
                      then Invalid "indirect or unverified dual-return call"
                      else if targetOK fn && L.all typed args then next else Invalid "invalid call operands"
              )
          Tail fn args ->
            checkNotSwitch
              ( if L.length returns > 1 && L.not (dualTargetOK policy returns fn)
                  then Invalid "indirect or unverified dual-return tail call"
                  else if targetOK fn && L.all typed args then finish else Invalid "invalid tail call operands"
              )
          Return args ->
            checkNotSwitch (if matches returns args then finish else Invalid "inconsistent machine return")

cyclic :: IntMap [Int] -> Int -> Bool
cyclic preds label =
  let before n = IM.findWithDefault [] n preds
      visit seen todo = case todo of
        [] -> False
        n : rest ->
          if n == label
            then True
            else
              if IS.member n seen
                then visit seen rest
                else
                  let nextSeen = IS.insert n seen
                      nextTodo = L.foldlStrict (\xs x -> x : xs) rest (before n)
                   in seq nextSeen (seq nextTodo (visit nextSeen nextTodo))
   in visit IS.empty (before label)

checkBlock :: ReturnPolicy -> Analysis -> [LowType] -> () -> MachineBlock -> Either String ()
checkBlock policy (Analysis _ blocks preds outputs _) returns _ (MachineBlock label code succs) =
  let index i = case i of
        FrameIndex _ _ _ -> True
        _ -> False
      err text = Left ("block " ++ showInt label ++ ": " ++ text)
      outgoing = IM.findWithDefault IS.empty label outputs
   in if L.not (L.all (\n -> IM.member n blocks) succs)
        then err "unknown successor"
        else
          if L.any index code && cyclic preds label
            then err "stack allocation inside a loop"
            else case L.foldlStrict (instruction policy returns) (State False False Nothing IS.empty succs) code of
              Invalid msg -> err msg
              State True _ Nothing switchDefs [] ->
                if IS.null (IS.intersection switchDefs outgoing)
                  then Right ()
                  else err "switch-tail temporary escapes block"
              _ -> err "missing terminator or unused successor"

-- Verify return arity and private dual-return declaration contract:
-- Always reject > 2 returns.
-- Under StrictReturns (production): reject public > 1 return on BOTH ABIs,
-- and require any private 2-return definition to match validPrivateDualShape
-- and its unit declaration.
-- Under OptInPublicPair: permit SysV64 public 2-return for C pair tests;
-- still reject ABIWin64 public > 1 return.
validReturnArity :: CallingConv -> ReturnPolicy -> String -> Bool -> [LowType] -> Either String ()
validReturnArity cc policy name isPublic returns =
  if L.length returns > 2
    then Left "more than two machine results"
    else case policy of
      StrictReturns privateDualTypes ->
        if L.length returns > 1
          then
            if isPublic
              then Left "public function has more than one return value"
              else
                if L.not (validPrivateDualShape returns)
                  then Left "private dual-return function must return a valid 64-bit pair from {LGc, LI64, LF64}"
                  else case privateDualTypes name of
                    Just declared ->
                      if validPrivateDualShape declared && sameReturnTypes declared returns
                        then Right ()
                        else Left "private dual-return definition disagrees with unit declaration"
                    Nothing -> Left "undeclared private dual-return definition"
          else Right ()
      OptInPublicPair -> case cc of
        ABIWin64 ->
          if isPublic && L.length returns > 1
            then Left "Win64 public function has more than one return value"
            else Right ()
        ABISysV64 -> Right ()

verifyMachine :: CallingConv -> ReturnPolicy -> MachineFunction -> Either String Ranges
verifyMachine cc policy fn = L.mapEither (\(Analysis live _ _ _ _) -> live) (verifyAnalysis cc policy fn)

verifyAnalysis :: CallingConv -> ReturnPolicy -> MachineFunction -> Either String Analysis
verifyAnalysis cc policy fn = case fn of
  MachineFunction name isPublic params returns body -> case body of
    [] -> Left "machine function has no blocks"
    MachineBlock first _ _ : _ ->
      case validReturnArity cc policy name isPublic returns of
        Left err -> Left err
        Right () ->
          let analysis = analyze cc fn
           in case analysis of
                Analysis _ _ _ _ False -> Left "unexpected physical register or inconsistent virtual register class"
                Analysis _ blocks _ outputs True ->
                  let inputs = IS.fromList (L.map L.fst params)
                      outgoing = IM.findWithDefault IS.empty first outputs
                   in if IM.size blocks /= L.length body
                        then Left "duplicate machine label"
                        else
                          if IS.size inputs /= L.length params
                            then Left "duplicate function parameter"
                            else case IM.lookup first blocks of
                              Nothing -> Left "missing entry summary"
                              Just (Summary _ _ _ exposed defs _) ->
                                let needed = IS.union exposed (IS.difference outgoing defs)
                                 in if IS.null (IS.difference needed inputs)
                                      then L.mapEither (\_ -> analysis) (L.foldEither (checkBlock policy analysis returns) () body)
                                      else Left "undominated machine input"

-- Independent allocation audit: verifies disjoint live intervals, ABI
-- callee-save compliance, reserved scratch isolation (R10/R11/XMM15 on SysV,
-- R10/R11/XMM5 and non-volatile XMM6..15 on Win64), and fixed-register
-- clobber avoidance (RAX:RDX for DivRem, RCX for ShiftVar/Bump).
allocationKey :: CallingConv -> Int -> Allocation -> Crossings -> Int -> Bool -> Either String Int
allocationKey cc savedAtCall (Allocation homes slots saved _) (Crossings acrossCall acrossDiv acrossRcx) v fp =
  let regBit n = if n >= 0 && n < 16 then bit n else 0
   in case lookupReg v homes of
        Nothing -> Left "missing register assignment"
        Just (Spill n) -> if n >= 0 && n < slots then Right (32 + n) else Left "spill slot outside frame"
        Just (GP n) ->
          let mask = regBit n
              calleeSaved = andInt mask (preserved cc) /= 0
           in if fp || andInt mask (general cc) == 0
                then Left "invalid general register assignment"
                else
                  if L.not calleeSaved && andInt mask savedAtCall == 0 && IS.member v acrossCall
                    then Left "call would destroy a live value"
                    else
                      if calleeSaved && andInt mask saved == 0
                        then Left "missing callee save"
                        else
                          if (n == 0 || n == 2) && IS.member v acrossDiv
                            then Left "div/rem would clobber RAX or RDX"
                            else
                              if n == 1 && IS.member v acrossRcx
                                then Left "shift/bump would clobber RCX"
                                else Right n
        Just (FP n) ->
          if fp && andInt (regBit n) (simd cc) /= 0 && L.not (IS.member v acrossCall)
            then Right (16 + n)
            else Left "invalid SIMD register assignment"

verifyAllocation :: CallingConv -> Ranges -> Allocation -> Either String ()
verifyAllocation cc = verifyWithSaves cc 0

verifyWithSaves :: CallingConv -> Int -> Ranges -> Allocation -> Either String ()
verifyWithSaves cc savedAtCall live@(Ranges _ crossings) allocation =
  verifyOrdered cc savedAtCall (orderIntervals live) crossings allocation

verifyOrdered :: CallingConv -> Int -> Ordered -> Crossings -> Allocation -> Either String ()
verifyOrdered cc savedAtCall (Ordered _ _ ordered) crossings allocation@(Allocation _ slots _ savedFP) =
  if savedFP /= 0
    then Left "X86_64 has no allocatable callee-saved FP registers"
    else
      if slots < 0 || slots > 8388608
        then Left "invalid spill slot count"
        else
          runST
            ( stBind
                (newSTArray (32 + slots) (0 - 1))
                (\ends -> auditFast (AuditCtx cc ends savedAtCall crossings allocation) ordered)
            )

data DeferredCheck = DeferredCheck !Int !IntSet !Int

hasEntryCallFrame :: CallingConv -> Frame -> Bool
hasEntryCallFrame cc frame@(Frame frameCC _ locals _ _ _ hasFP _) =
  sameCallingConv frameCC cc
    && frameSize frame
    > 0
    && remInt (8 + frameSize frame) 16
    == 0
    && case cc of
      ABIWin64 -> hasFP && locals >= 32
      ABISysV64 -> L.not hasFP

requiresEntryCallFrame :: Frame -> [MachineBlock] -> Bool
requiresEntryCallFrame frame =
  L.any
    ( \(MachineBlock _ body _) ->
        L.any
          ( \inst -> case inst of
              Call _ _ _ -> True
              Tail _ args -> L.not (canTail frame args)
              _ -> False
          )
          body
    )

-- Independently audit per-call-site transient frames against true CFG liveness,
-- actual saved GP registers inside each emitted Frame, call results (both
-- single and dual return), tail calls, and full interval/clobber invariants.
-- Match the copy chain that foldTests may redirect into the call.
-- The result itself must also be safe when no redirection takes place.
receiveIds :: Ranges -> [(Int, LowType)] -> [MachineInst] -> [Int]
receiveIds (Ranges intervals _) results rest =
  let follow ids v code = case code of
        Parallel [(dst, Reg src)] : more -> case (virtualId dst, virtualId src) of
          (Just d, Just s) ->
            if v == s && floating dst && floating src
              then case lookupReg v intervals of
                Just (Interval _ _ True 1 _) -> follow (d : ids) d more
                _ -> ids
              else ids
          _ -> ids
        _ -> ids
   in case results of
        [(v, LF64)] -> follow [v] v rest
        _ -> L.map L.fst results

fpCalls :: Ranges -> MachineBlock -> (Int, [(String, [Int])])
fpCalls live (MachineBlock b body _) =
  let go acc code = case code of
        [] -> L.reverse acc
        Call results target _ : rest ->
          let name = case target of
                Symbol sym -> sym
                _ -> ""
           in go ((name, receiveIds live results rest) : acc) rest
        _ : rest -> go acc rest
   in (b, go [] body)

verifyDeferredCalls :: CallingConv -> MachineFunction -> Ranges -> Ordered -> Allocation -> Frame -> IntMap [Frame] -> Either String ()
verifyDeferredCalls cc fn live sorted alloc normalFrame transientMap =
  if IM.null transientMap && IM.null (case frameFP normalFrame of FPSaves _ _ masks -> masks) && IS.null (fpCrossings sorted (case live of Ranges _ (Crossings crossed _ _) -> crossed))
    then verifyDeferredCallsWith cc fn IM.empty live sorted alloc normalFrame transientMap
    else verifyDeferredCallsWith cc fn (callSiteLiveThrough fn) live sorted alloc normalFrame transientMap

verifyDeferredCallsWith :: CallingConv -> MachineFunction -> IntMap [IntSet] -> Ranges -> Ordered -> Allocation -> Frame -> IntMap [Frame] -> Either String ()
verifyDeferredCallsWith cc (MachineFunction _ _ params _ blocks) siteLives live@(Ranges _ crossings@(Crossings acrossCall divs shifts)) sorted alloc@(Allocation homes slots saved savedFP) normalFrame transientMap =
  if IM.null transientMap
    then
      let fp@(FPSaves off savedOnEntry masks) = frameFP normalFrame
          throughFP = fpCrossings sorted acrossCall
          ordinary = IS.difference acrossCall throughFP
          covered =
            if IS.null throughFP && IM.null siteLives && IM.null masks
              then Right ()
              else checkNormalFP homes fp acrossCall siteLives (guardedBoxes (L.map fpBlock blocks)) (L.map (fpCalls live) blocks)
          base = spillOffset normalFrame 0
          object i = case i of
            FrameIndex r bytes alignment -> case virtualId r of
              Nothing -> False
              Just v -> case frameOffset normalFrame v of
                Nothing -> False
                Just pos -> pos >= 0 && pos < base && alignment > 0 && remInt pos alignment == 0 && bytes >= 0 && L.max 1 bytes <= base - pos
            _ -> True
          checked i = case i of
            Call _ _ args -> argumentBytes cc args <= base
            Tail _ args -> canTail normalFrame args || argumentBytes cc args <= base
            _ -> object i
          objects = (savedFP == 0 && IM.null masks) || L.all (\(MachineBlock _ body _) -> L.all checked body) blocks
          locals = frameSize normalFrame - savedBytes normalFrame
          limit = L.foldlStrict (\best (_, ms) -> L.foldlStrict (\m mask -> L.max m (popCountInt mask)) best ms) 0 (IM.toList masks)
          end = off + 8 * (popCountInt savedFP + limit)
          layout = savedOnEntry == savedFP && base >= 0 && base <= locals && remInt base 8 == 0 && off == base + 8 * slots && end <= locals && locals <= 67108864 && objects && (frameSize normalFrame == 0 || remInt (8 + frameSize normalFrame) 16 == 0)
       in if L.not (hasEntryCallFrame cc normalFrame) && requiresEntryCallFrame normalFrame blocks
            then Left "non-deferred call requires an entry call frame"
            else
              if L.not layout
                then Left "invalid X86_64 FP save area"
                else case normalSavedMask cc normalFrame of
                  Left err -> Left err
                  Right frameMask ->
                    if frameMask /= saved
                      then Left "normal frame saved registers disagree with allocation"
                      else case covered of
                        Left err -> Left err
                        Right () -> verifyOrdered cc 0 sorted (Crossings ordinary divs shifts) alloc
    else
      let normalOk = case normalFrame of
            Frame frameCC [] 0 0 offsets incoming False (FPSaves 0 0 masks) ->
              IM.null masks && sameCallingConv frameCC cc && IM.null offsets && incoming == incomingBytes cc params
            _ -> False
          checkLive frameMask () v = case lookupReg v homes of
            Nothing -> Left "missing register assignment"
            Just (Spill _) -> Left "deferred function cannot have spill slots"
            Just (FP _) -> Right ()
            Just (GP n) ->
              if andInt (bit n) frameMask /= 0
                then Right ()
                else Left "transient frame omits live GP register"
          checkResult frameMask () r = case lookupReg r homes of
            Nothing -> Left "missing call result assignment"
            Just (Spill _) -> Left "deferred function cannot have spill slots"
            Just (FP _) -> Right ()
            Just (GP n) ->
              if andInt (bit n) frameMask /= 0
                then Left "transient frame epilogue would clobber call result"
                else Right ()
       in if slots /= 0 || saved /= 0 || savedFP /= 0
            then Left "deferred function must have zero spills and zero entry callee saves"
            else
              if L.not normalOk
                then Left "invalid base frame for deferred function"
                else case blocks of
                  [] -> Left "machine function has no blocks"
                  MachineBlock first _ _ : _ ->
                    let checkBlockSites (DeferredCheck callBlocks unionThrough unionMask) (MachineBlock label body _) =
                          let walk insts frames lives sawCall uThrough uMask =
                                seq
                                  uThrough
                                  ( seq
                                      uMask
                                      ( case insts of
                                          [] ->
                                            if L.not (L.null frames)
                                              then Left ("block " ++ showInt label ++ ": extra transient frame")
                                              else
                                                if L.not (L.null lives)
                                                  then Left ("block " ++ showInt label ++ ": extra call-site liveness")
                                                  else
                                                    if sawCall
                                                      then Right (DeferredCheck (callBlocks + 1) uThrough uMask)
                                                      else
                                                        if IM.member label transientMap
                                                          then Left ("block " ++ showInt label ++ ": unexpected transient frame for call-free block")
                                                          else
                                                            if IM.member label siteLives
                                                              then Left ("block " ++ showInt label ++ ": unexpected call-site liveness for call-free block")
                                                              else Right (DeferredCheck callBlocks uThrough uMask)
                                          inst : rest -> case inst of
                                            FrameIndex _ _ _ -> Left ("block " ++ showInt label ++ ": frame index forbidden in deferred function")
                                            Tail _ args ->
                                              if canTail normalFrame args
                                                then walk rest frames lives sawCall uThrough uMask
                                                else Left ("block " ++ showInt label ++ ": demoted tail call forbidden in deferred function")
                                            Call results _ args ->
                                              if label == first
                                                then Left "cannot defer call in entry block"
                                                else case (frames, lives) of
                                                  (tmp : moreFrames, through : moreLives) ->
                                                    case transientSavedMask cc args tmp of
                                                      Left err -> Left ("block " ++ showInt label ++ ": " ++ err)
                                                      Right frameMask ->
                                                        let audit = case frameFP tmp of
                                                              FPSaves _ mask _ -> checkFPSite homes 0 mask through (L.map L.fst results)
                                                         in case L.bindEither audit (\() -> L.foldEither (checkLive frameMask) () (IS.toList through)) of
                                                              Left err -> Left ("block " ++ showInt label ++ ": " ++ err)
                                                              Right () ->
                                                                case L.foldEither (\() (r, _) -> checkResult frameMask () r) () results of
                                                                  Left err -> Left ("block " ++ showInt label ++ ": " ++ err)
                                                                  Right () ->
                                                                    walk
                                                                      rest
                                                                      moreFrames
                                                                      moreLives
                                                                      True
                                                                      (IS.union uThrough through)
                                                                      (orInt uMask frameMask)
                                                  ([], _) -> Left ("block " ++ showInt label ++ ": missing transient frame for call")
                                                  (_, []) -> Left ("block " ++ showInt label ++ ": missing call-site liveness")
                                            _ -> walk rest frames lives sawCall uThrough uMask
                                      )
                                  )
                           in walk body (IM.findWithDefault [] label transientMap) (IM.findWithDefault [] label siteLives) False unionThrough unionMask
                     in case L.foldEither checkBlockSites (DeferredCheck 0 IS.empty 0) blocks of
                          Left err -> Left err
                          Right (DeferredCheck callBlocks unionThrough unionMask) ->
                            if callBlocks /= IM.size transientMap
                              then Left "transient frame map contains unknown block label"
                              else
                                if callBlocks /= IM.size siteLives
                                  then Left "call-site liveness map contains unknown block label"
                                  else
                                    if L.not (IS.isSubsetOf acrossCall unionThrough && IS.isSubsetOf unionThrough acrossCall)
                                      then Left "call-site liveness disagrees with interval crossings"
                                      else
                                        let throughFP = fpCrossings sorted acrossCall
                                            auditOrder = if IS.null throughFP then sorted else loopFPOrder (L.map loopBlock blocks) sorted
                                         in verifyOrdered cc unionMask auditOrder (Crossings (IS.difference acrossCall throughFP) divs shifts) alloc

data AuditCtx s = AuditCtx !CallingConv (STArray s Int) !Int !Crossings !Allocation

-- Unboxed key-or-error-code helper avoids allocating a `Right key` cell on
-- every audited virtual register while keeping identical validation rules.
allocationKeyCode :: CallingConv -> Int -> Allocation -> Crossings -> Int -> Bool -> Int
allocationKeyCode cc savedAtCall (Allocation homes slots saved _) (Crossings acrossCall acrossDiv acrossRcx) v fp =
  let regBit n = if n >= 0 && n < 16 then bit n else 0
   in case lookupReg v homes of
        Nothing -> 0 - 1
        Just (Spill n) -> if n >= 0 && n < slots then 32 + n else 0 - 2
        Just (GP n) ->
          let mask = regBit n
              calleeSaved = andInt mask (preserved cc) /= 0
           in if fp || andInt mask (general cc) == 0
                then 0 - 3
                else
                  if L.not calleeSaved && andInt mask savedAtCall == 0 && IS.member v acrossCall
                    then 0 - 4
                    else
                      if calleeSaved && andInt mask saved == 0
                        then 0 - 5
                        else
                          if (n == 0 || n == 2) && IS.member v acrossDiv
                            then 0 - 6
                            else
                              if n == 1 && IS.member v acrossRcx
                                then 0 - 7
                                else n
        Just (FP n) ->
          if fp && andInt (regBit n) (simd cc) /= 0 && L.not (IS.member v acrossCall)
            then 16 + n
            else 0 - 8

decodeAllocKeyErr :: Int -> String
decodeAllocKeyErr code =
  if code == (0 - 1)
    then "missing register assignment"
    else
      if code == (0 - 2)
        then "spill slot outside frame"
        else
          if code == (0 - 3)
            then "invalid general register assignment"
            else
              if code == (0 - 4)
                then "call would destroy a live value"
                else
                  if code == (0 - 5)
                    then "missing callee save"
                    else
                      if code == (0 - 6)
                        then "div/rem would clobber RAX or RDX"
                        else
                          if code == (0 - 7)
                            then "shift/bump would clobber RCX"
                            else "invalid SIMD register assignment"

auditFast :: forall s. AuditCtx s -> [Entry] -> ST s (Either String ())
auditFast ctx@(AuditCtx cc ends savedAtCall crossings allocation) entries = case entries of
  [] -> stReturn (Right ())
  Entry v (Interval start end fp _ _) : rest ->
    let key = allocationKeyCode cc savedAtCall allocation crossings v fp
     in if key < 0
          then stReturn (Left (decodeAllocKeyErr key))
          else
            stBind
              (readSTArray ends key)
              ( \previous ->
                  if previous >= start
                    then stReturn (Left "overlapping register assignments")
                    else stBind (writeSTArray ends key end) (\_ -> auditFast ctx rest)
              )

audit :: forall s. CallingConv -> STArray s Int -> Int -> Crossings -> Allocation -> [Entry] -> ST s (Either String ())
audit cc ends savedAtCall crossings allocation entries =
  auditFast (AuditCtx cc ends savedAtCall crossings allocation) entries

-- Exhaustive destination-register checks (no catch-all wildcard so adding
-- a new X64Inst constructor forces explicit classification under -Werror).
isRSPReg :: X64Reg -> Bool
isRSPReg r = case r of
  R 4 -> True
  E 4 -> True
  _ -> False

writesRSP :: X64Inst -> Bool
writesRSP inst = case inst of
  XLabel _ -> False
  XJmp _ -> False
  XJcc _ _ -> False
  XCallSym _ -> False
  XJmpSym _ -> False
  XCallReg _ -> False
  XJmpReg _ -> False
  XRet -> False
  XNop -> False
  XUd2 -> False
  XLeaSym d _ -> isRSPReg d
  XLoadGotSym d _ -> isRSPReg d
  XLea d _ _ -> isRSPReg d
  XLeaIdx d _ _ _ _ -> isRSPReg d
  XPush _ -> False
  XPop d -> isRSPReg d
  XMov d _ -> isRSPReg d
  XMovImm32 d _ -> isRSPReg d
  XMovAbs d _ -> isRSPReg d
  XLoad _ d _ _ -> isRSPReg d
  XLoadIdx _ d _ _ -> isRSPReg d
  XStoreIdx _ _ _ _ -> False
  XTest8 _ _ -> False
  XStore _ _ _ _ -> False
  XStoreImm _ _ _ _ -> False
  XAdd d _ -> isRSPReg d
  XSub d _ -> isRSPReg d
  XAnd d _ -> isRSPReg d
  XOr d _ -> isRSPReg d
  XXor d _ -> isRSPReg d
  XCmp _ _ -> False
  XCmpRM _ _ _ -> False
  XSubRM d _ _ -> isRSPReg d
  XOrMR _ _ _ -> False
  XOrMRIdx _ _ _ _ _ -> False
  XTest _ _ -> False
  XAddI d _ -> isRSPReg d
  XSubI d _ -> isRSPReg d
  XAndI d _ -> isRSPReg d
  XOrI d _ -> isRSPReg d
  XXorI d _ -> isRSPReg d
  XCmpI _ _ -> False
  XTestI _ _ -> False
  XImul d _ -> isRSPReg d
  XImulI d _ _ -> isRSPReg d
  XNeg d -> isRSPReg d
  XNot d -> isRSPReg d
  XCqo -> False
  XCdq -> False
  XIdiv _ -> False
  XImul1 _ -> False
  XDiv _ -> False
  XShlI d _ -> isRSPReg d
  XShrI d _ -> isRSPReg d
  XSarI d _ -> isRSPReg d
  XShlCL d -> isRSPReg d
  XShrCL d -> isRSPReg d
  XSarCL d -> isRSPReg d
  XSetCC _ d -> isRSPReg d
  XCmov _ d _ -> isRSPReg d
  XMovZX8 d _ -> isRSPReg d
  XMovZX16 d _ -> isRSPReg d
  XMovSX8 d _ -> isRSPReg d
  XMovSX16 d _ -> isRSPReg d
  XMovSXD d _ -> isRSPReg d
  XBsr d _ -> isRSPReg d
  XBsf d _ -> isRSPReg d
  XPopcnt d _ -> isRSPReg d
  XBswap d -> isRSPReg d
  XMovSD _ _ -> False
  XAddSD _ _ -> False
  XSubSD _ _ -> False
  XMulSD _ _ -> False
  XDivSD _ _ -> False
  XSqrtSD _ _ -> False
  XUcomisd _ _ -> False
  XXorPD _ _ -> False
  XAddSDM _ _ _ -> False
  XSubSDM _ _ _ -> False
  XMulSDM _ _ _ -> False
  XDivSDM _ _ _ -> False
  XUcomisdM _ _ _ -> False
  XCvtsi2sd _ _ -> False
  XCvttsd2si d _ -> isRSPReg d
  XMovqToXmm _ _ -> False
  XMovqFromXmm d _ -> isRSPReg d

isWin64NonVolXMM :: X64Reg -> Bool
isWin64NonVolXMM r = case r of
  XMM n -> n >= 6
  _ -> False

gpBit :: X64Reg -> Int
gpBit r = case r of
  R n -> if n >= 0 && n < 16 then bit n else 0
  E n -> if n >= 0 && n < 16 then bit n else 0
  _ -> 0

-- Exhaustive mask of GP registers clobbered by a physical instruction.
-- XPop is excluded because it restores the caller's saved register value.
writtenGPMask :: X64Inst -> Int
writtenGPMask inst = case inst of
  XLabel _ -> 0
  XJmp _ -> 0
  XJcc _ _ -> 0
  XCallSym _ -> 0
  XJmpSym _ -> 0
  XCallReg _ -> 0
  XJmpReg _ -> 0
  XRet -> 0
  XNop -> 0
  XUd2 -> 0
  XLeaSym d _ -> gpBit d
  XLoadGotSym d _ -> gpBit d
  XLea d _ _ -> gpBit d
  XLeaIdx d _ _ _ _ -> gpBit d
  XPush _ -> 0
  XPop _ -> 0
  XMov d _ -> gpBit d
  XMovImm32 d _ -> gpBit d
  XMovAbs d _ -> gpBit d
  XLoad _ d _ _ -> gpBit d
  XLoadIdx _ d _ _ -> gpBit d
  XStoreIdx _ _ _ _ -> 0
  XTest8 _ _ -> 0
  XStore _ _ _ _ -> 0
  XStoreImm _ _ _ _ -> 0
  XAdd d _ -> gpBit d
  XSub d _ -> gpBit d
  XAnd d _ -> gpBit d
  XOr d _ -> gpBit d
  XXor d _ -> gpBit d
  XCmp _ _ -> 0
  XCmpRM _ _ _ -> 0
  XSubRM d _ _ -> gpBit d
  XOrMR _ _ _ -> 0
  XOrMRIdx _ _ _ _ _ -> 0
  XTest _ _ -> 0
  XAddI d _ -> gpBit d
  XSubI d _ -> gpBit d
  XAndI d _ -> gpBit d
  XOrI d _ -> gpBit d
  XXorI d _ -> gpBit d
  XCmpI _ _ -> 0
  XTestI _ _ -> 0
  XImul d _ -> gpBit d
  XImulI d _ _ -> gpBit d
  XNeg d -> gpBit d
  XNot d -> gpBit d
  XCqo -> bit 2
  XCdq -> bit 2
  XIdiv _ -> orInt (bit 0) (bit 2)
  XImul1 _ -> orInt (bit 0) (bit 2)
  XDiv _ -> orInt (bit 0) (bit 2)
  XShlI d _ -> gpBit d
  XShrI d _ -> gpBit d
  XSarI d _ -> gpBit d
  XShlCL d -> gpBit d
  XShrCL d -> gpBit d
  XSarCL d -> gpBit d
  XSetCC _ d -> gpBit d
  XCmov _ d _ -> gpBit d
  XMovZX8 d _ -> gpBit d
  XMovZX16 d _ -> gpBit d
  XMovSX8 d _ -> gpBit d
  XMovSX16 d _ -> gpBit d
  XMovSXD d _ -> gpBit d
  XBsr d _ -> gpBit d
  XBsf d _ -> gpBit d
  XPopcnt d _ -> gpBit d
  XBswap d -> gpBit d
  XMovSD _ _ -> 0
  XAddSD _ _ -> 0
  XSubSD _ _ -> 0
  XMulSD _ _ -> 0
  XDivSD _ _ -> 0
  XSqrtSD _ _ -> 0
  XUcomisd _ _ -> 0
  XXorPD _ _ -> 0
  XAddSDM _ _ _ -> 0
  XSubSDM _ _ _ -> 0
  XMulSDM _ _ _ -> 0
  XDivSDM _ _ _ -> 0
  XUcomisdM _ _ _ -> 0
  XCvtsi2sd _ _ -> 0
  XCvttsd2si d _ -> gpBit d
  XMovqToXmm _ _ -> 0
  XMovqFromXmm d _ -> gpBit d

writesWin64NonVolXMM :: X64Inst -> Bool
writesWin64NonVolXMM inst = case inst of
  XLabel _ -> False
  XJmp _ -> False
  XJcc _ _ -> False
  XCallSym _ -> False
  XJmpSym _ -> False
  XCallReg _ -> False
  XJmpReg _ -> False
  XRet -> False
  XNop -> False
  XUd2 -> False
  XLeaSym _ _ -> False
  XLoadGotSym _ _ -> False
  XLea _ _ _ -> False
  XLeaIdx _ _ _ _ _ -> False
  XPush _ -> False
  XPop _ -> False
  XMov _ _ -> False
  XMovImm32 _ _ -> False
  XMovAbs _ _ -> False
  XLoad _ d _ _ -> isWin64NonVolXMM d
  XLoadIdx _ d _ _ -> isWin64NonVolXMM d
  XStoreIdx _ _ _ _ -> False
  XTest8 _ _ -> False
  XStore _ _ _ _ -> False
  XStoreImm _ _ _ _ -> False
  XAdd _ _ -> False
  XSub _ _ -> False
  XAnd _ _ -> False
  XOr _ _ -> False
  XXor _ _ -> False
  XCmp _ _ -> False
  XCmpRM _ _ _ -> False
  XSubRM _ _ _ -> False
  XOrMR _ _ _ -> False
  XOrMRIdx _ _ _ _ _ -> False
  XTest _ _ -> False
  XAddI _ _ -> False
  XSubI _ _ -> False
  XAndI _ _ -> False
  XOrI _ _ -> False
  XXorI _ _ -> False
  XCmpI _ _ -> False
  XTestI _ _ -> False
  XImul _ _ -> False
  XImulI _ _ _ -> False
  XNeg _ -> False
  XNot _ -> False
  XCqo -> False
  XCdq -> False
  XIdiv _ -> False
  XImul1 _ -> False
  XDiv _ -> False
  XShlI _ _ -> False
  XShrI _ _ -> False
  XSarI _ _ -> False
  XShlCL _ -> False
  XShrCL _ -> False
  XSarCL _ -> False
  XSetCC _ _ -> False
  XCmov _ _ _ -> False
  XMovZX8 _ _ -> False
  XMovZX16 _ _ -> False
  XMovSX8 _ _ -> False
  XMovSX16 _ _ -> False
  XMovSXD _ _ -> False
  XBsr _ _ -> False
  XBsf _ _ -> False
  XPopcnt _ _ -> False
  XBswap _ -> False
  XMovSD d _ -> isWin64NonVolXMM d
  XAddSD d _ -> isWin64NonVolXMM d
  XSubSD d _ -> isWin64NonVolXMM d
  XMulSD d _ -> isWin64NonVolXMM d
  XDivSD d _ -> isWin64NonVolXMM d
  XSqrtSD d _ -> isWin64NonVolXMM d
  XUcomisd _ _ -> False
  XXorPD d _ -> isWin64NonVolXMM d
  XAddSDM d _ _ -> isWin64NonVolXMM d
  XSubSDM d _ _ -> isWin64NonVolXMM d
  XMulSDM d _ _ -> isWin64NonVolXMM d
  XDivSDM d _ _ -> isWin64NonVolXMM d
  XUcomisdM _ _ _ -> False
  XCvtsi2sd d _ -> isWin64NonVolXMM d
  XCvttsd2si _ _ -> False
  XMovqToXmm d _ -> isWin64NonVolXMM d
  XMovqFromXmm _ _ -> False

-- Verify physical stack discipline, 16-byte RSP alignment, Win64 32-byte
-- shadow space on calls, Win64 ___chkstk_ms stack probing for sub rsp >= 4096,
-- and Win64 non-volatile XMM6..15 preservation.
-- `depth` tracks total bytes subtracted from RSP_entry (8*k + S).
-- `subDepth` tracks bytes subtracted via `sub rsp, S` (excluding register pushes),
-- so Win64 never counts pushed callee-saved registers as call shadow space.
-- `unprobedSub` tracks cumulative unprobed `sub rsp` bytes under ABIWin64 so
-- split small `sub rsp` sequences cannot bypass the 4096-byte guard page.
-- `pendingRax` tracks an immediately preceding `mov rax, n` (n >= 4096) in the
-- Win64 prologue, and `probed` tracks an immediately preceding `call ___chkstk_ms`
-- that MUST be consumed by an immediately following `sub rsp, n` of the exact
-- same byte count.
data SavedAudit = NoSavedAudit | NormalSavedAudit !Int | DeferredSavedAudit

eqIntList :: [Int] -> [Int] -> Bool
eqIntList a b = case (a, b) of
  ([], []) -> True
  (x : xs, y : ys) -> if x == y then eqIntList xs ys else False
  _ -> False

checkPrologueErr :: CallingConv -> SavedAudit -> Bool -> Int -> Maybe String
checkPrologueErr cc auditMode inPrologue mask =
  if inPrologue
    then case auditMode of
      NormalSavedAudit required ->
        let actual = case cc of
              ABISysV64 -> mask
              ABIWin64 -> without mask (bit 5)
         in if actual == required
              then Nothing
              else
                if andInt actual required /= required
                  then Just "prologue missing required callee-saved register push"
                  else Just "prologue pushed unexpected callee-saved register"
      _ -> Nothing
    else Nothing

checkPrologueEnd :: CallingConv -> SavedAudit -> Int -> Either String ()
checkPrologueEnd cc auditMode mask = case checkPrologueErr cc auditMode True mask of
  Just err -> Left err
  Nothing -> Right ()

isRegR :: Int -> X64Reg -> Bool
isRegR target r = case r of
  R n -> n == target
  _ -> False

endsPrologue :: CallingConv -> [Int] -> X64Inst -> Bool
endsPrologue cc pushed i = case i of
  XPush _ -> False
  XMov d s ->
    if isRegR 5 d
      then
        if isRegR 4 s
          then case cc of
            ABIWin64 -> L.not (eqIntList pushed [5])
            ABISysV64 -> True
          else True
      else L.not (isRSPReg d)
  XPop _ -> True
  XSubI d _ -> if isRegR 4 d then True else L.not (isRSPReg d)
  XAddI d _ -> if isRegR 4 d then True else L.not (isRSPReg d)
  _ -> L.not (writesRSP i)

-- Pure non-recursive pre-instruction checks. Keeping these checks in one
-- top-level `Maybe String` validator prevents both lazy-continuation stack
-- growth and case-of-case duplication inside `depthAt`, so every recursive
-- transition in `depthAt` compiles to a direct local tail jump (O(1) stack).
checkInstPre :: CallingConv -> SavedAudit -> Bool -> Bool -> Int -> Int -> Int -> [Int] -> X64Inst -> Maybe String
checkInstPre cc auditMode epiloguePopping inPrologue entryPrologueMask pushedMask probed pushed i =
  let epilogueOk =
        if epiloguePopping
          then case i of
            XPop _ -> True
            XRet -> True
            XJmpSym _ -> True
            XJmpReg _ -> True
            _ -> False
          else True
   in if L.not epilogueOk
        then Just "unexpected instruction after callee-saved register pop in epilogue"
        else
          let gpErr = case auditMode of
                NoSavedAudit -> Nothing
                DeferredSavedAudit ->
                  let nonVolMask = case cc of
                        ABISysV64 -> preserved ABISysV64
                        ABIWin64 -> orInt (bit 5) (preserved ABIWin64)
                   in if andInt (writtenGPMask i) nonVolMask /= 0
                        then Just "deferred function writes non-volatile GP register"
                        else Nothing
                NormalSavedAudit _ ->
                  let nonVolMask = case cc of
                        ABISysV64 -> preserved ABISysV64
                        ABIWin64 -> orInt (bit 5) (preserved ABIWin64)
                      nonVolWritten = andInt (writtenGPMask i) nonVolMask
                   in if andInt nonVolWritten pushedMask /= nonVolWritten
                        then Just "instruction writes unsaved non-volatile GP register"
                        else Nothing
           in case gpErr of
                Just err -> Just err
                Nothing ->
                  let xmmBad = case cc of
                        ABIWin64 -> writesWin64NonVolXMM i
                        ABISysV64 -> False
                   in if xmmBad
                        then Just "Win64 physical instruction writes non-volatile XMM6..XMM15"
                        else
                          let probeOk =
                                if probed > 0
                                  then case i of
                                    XSubI d n -> if isRegR 4 d then n == probed else False
                                    _ -> False
                                  else True
                           in if L.not probeOk
                                then Just "Win64 ___chkstk_ms probe must be immediately followed by matching sub rsp"
                                else
                                  if inPrologue
                                    then
                                      if endsPrologue cc pushed i
                                        then checkPrologueErr cc auditMode True entryPrologueMask
                                        else Nothing
                                    else Nothing

checkPushRegErr :: CallingConv -> SavedAudit -> Int -> Bool -> Int -> Int -> Maybe String
checkPushRegErr cc auditMode entryDepth inPrologue pushedMask n =
  if n < 0 || n >= 16 || n == 4
    then Just "invalid push register"
    else
      if andInt pushedMask (bit n) /= 0
        then Just "duplicate register push"
        else case auditMode of
          NoSavedAudit -> Nothing
          NormalSavedAudit _ ->
            if L.not inPrologue
              then Just "unexpected push outside prologue in non-deferred function"
              else
                let allowed = case cc of
                      ABISysV64 -> preserved ABISysV64
                      ABIWin64 -> orInt (bit 5) (preserved ABIWin64)
                 in if andInt (bit n) allowed /= 0
                      then Nothing
                      else Just "prologue pushed non-callee-saved register"
          DeferredSavedAudit ->
            if entryDepth < 0
              then Just "deferred function cannot push in entry prologue"
              else
                if andInt (bit n) (without (general cc) (preserved cc)) == 0
                  then Just "deferred transient frame pushed non-volatile register"
                  else Nothing

checkBranchErr :: Maybe F.Positioned -> Int -> Int -> Int -> Int -> Int -> Int -> [Int] -> [Int] -> Int -> Maybe String
checkBranchErr positions depth subDepth entryDepth entrySub entryUnprobed unprobedSub pushed entryPushed label =
  if entryDepth >= 0 && (depth /= entryDepth || subDepth /= entrySub || unprobedSub /= entryUnprobed || L.not (eqIntList pushed entryPushed))
    then Just "branch with unbalanced stack"
    else case positions of
      Nothing -> Nothing
      Just ready -> case IM.lookup label (F.labelTable ready) of
        Nothing -> Just ("unbound machine label " ++ showInt label)
        Just pc ->
          if pc >= F.codeSize ready
            then Just "branch beyond function"
            else Nothing

checkCallErr :: CallingConv -> Int -> Int -> Maybe String
checkCallErr cc depth subDepth =
  if remInt (depth + 8) 16 /= 0
    then Just "call with misaligned RSP (need (8 + depth) === 0 mod 16)"
    else case cc of
      ABIWin64 ->
        if subDepth < 32
          then Just "Win64 call missing 32-byte shadow space"
          else Nothing
      ABISysV64 -> Nothing

checkExitErr :: Int -> Int -> [Int] -> Maybe String
checkExitErr depth subDepth pushed =
  if depth /= 0 || subDepth /= 0 || L.not (L.null pushed)
    then Just "return or tail jump with unbalanced stack"
    else Nothing

-- Keep the numeric fields strict in the same order as depthAt. The
-- Boolean flags and saved-register stacks retain their original demand.
data PhysicalDepth = PhysicalDepth !Int !Int !Int !Int !Int !Int !Int !Int Bool Bool Bool !Int [Int] !Int [Int] !Int

depthAt :: CallingConv -> SavedAudit -> Maybe F.Positioned -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Bool -> Bool -> Bool -> Int -> [Int] -> Int -> [Int] -> Int -> [X64Inst] -> Either String ()
depthAt cc auditMode positions depth subDepth entryDepth entrySub entryUnprobed unprobedSub pendingRax probed terminated epiloguePopping inPrologue entryPrologueMask pushed pushedMask entryPushed entryPushedMask code =
  verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed unprobedSub pendingRax probed terminated epiloguePopping inPrologue entryPrologueMask pushed pushedMask entryPushed entryPushedMask) code

-- True for post-prologue physical instructions that cannot alter stack depth,
-- probe state, or control flow (all checked via checkOrdinaryFast).
isOrdinaryFast :: X64Inst -> Bool
isOrdinaryFast i = case i of
  XLabel _ -> False
  XPush _ -> False
  XPop _ -> False
  XSubI _ _ -> False
  XAddI _ _ -> False
  XCallSym _ -> False
  XCallReg _ -> False
  XRet -> False
  XJmpSym _ -> False
  XJmpReg _ -> False
  XUd2 -> False
  XJmp _ -> False
  XJcc _ _ -> False
  XMovImm32 d _ -> L.not (isRegR 0 d)
  _ -> True

-- Non-recursive GP + Win64 XMM + RSP write check for ordinary post-prologue
-- instructions (probed == 0, not inPrologue, not epiloguePopping).
-- Uses writtenGPMask once for both non-volatile GP and RSP (bit 4) checks.
checkOrdinaryFast :: CallingConv -> SavedAudit -> Int -> X64Inst -> Maybe String
checkOrdinaryFast cc auditMode pushedMask i =
  let wmask = writtenGPMask i
      gpErr = case auditMode of
        NoSavedAudit -> Nothing
        DeferredSavedAudit ->
          let nonVolMask = case cc of
                ABISysV64 -> preserved ABISysV64
                ABIWin64 -> orInt (bit 5) (preserved ABIWin64)
           in if andInt wmask nonVolMask /= 0
                then Just "deferred function writes non-volatile GP register"
                else Nothing
        NormalSavedAudit _ ->
          let nonVolMask = case cc of
                ABISysV64 -> preserved ABISysV64
                ABIWin64 -> orInt (bit 5) (preserved ABIWin64)
              nonVolWritten = andInt wmask nonVolMask
           in if andInt nonVolWritten pushedMask /= nonVolWritten
                then Just "instruction writes unsaved non-volatile GP register"
                else Nothing
   in case gpErr of
        Just err -> Just err
        Nothing ->
          let xmmBad = case cc of
                ABIWin64 -> writesWin64NonVolXMM i
                ABISysV64 -> False
           in if xmmBad
                then Just "Win64 physical instruction writes non-volatile XMM6..XMM15"
                else
                  if andInt wmask 16 /= 0
                    then Just "unexpected write to RSP"
                    else Nothing

verifyDepthState :: CallingConv -> SavedAudit -> Maybe F.Positioned -> PhysicalDepth -> [X64Inst] -> Either String ()
verifyDepthState cc auditMode positions st@(PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed unprobedSub pendingRax probed terminated epiloguePopping inPrologue entryPrologueMask pushed pushedMask entryPushed entryPushedMask) code =
  case code of
    [] ->
      case checkPrologueErr cc auditMode inPrologue entryPrologueMask of
        Just err -> Left err
        Nothing ->
          if probed > 0
            then Left "Win64 ___chkstk_ms probe was not consumed by matching sub rsp"
            else
              if terminated
                then
                  if L.null pushed || (entryDepth >= 0 && eqIntList pushed entryPushed)
                    then Right ()
                    else Left "unpopped register pushes at end of function"
                else Left "physical function falls through"
    i : rest ->
      if L.not epiloguePopping && L.not inPrologue && probed == 0 && pendingRax == 0 && isOrdinaryFast i
        then case checkOrdinaryFast cc auditMode pushedMask i of
          Just err -> Left err
          Nothing -> verifyDepthState cc auditMode positions st rest
        else case checkInstPre cc auditMode epiloguePopping inPrologue entryPrologueMask pushedMask probed pushed i of
          Just err -> Left err
          Nothing -> case i of
            XLabel _ ->
              if entryDepth < 0
                then case auditMode of
                  DeferredSavedAudit ->
                    if L.not (L.null pushed)
                      then Left "deferred function cannot push in entry prologue"
                      else verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth depth subDepth unprobedSub unprobedSub 0 0 False False False entryPrologueMask pushed pushedMask pushed pushedMask) rest
                  _ -> verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth depth subDepth unprobedSub unprobedSub 0 0 False False False entryPrologueMask pushed pushedMask pushed pushedMask) rest
                else
                  if terminated
                    then verifyDepthState cc auditMode positions (PhysicalDepth entryDepth entrySub entryDepth entrySub entryUnprobed entryUnprobed 0 0 False False False entryPrologueMask entryPushed entryPushedMask entryPushed entryPushedMask) rest
                    else
                      if depth == entryDepth && subDepth == entrySub && unprobedSub == entryUnprobed && eqIntList pushed entryPushed
                        then verifyDepthState cc auditMode positions (PhysicalDepth entryDepth entrySub entryDepth entrySub entryUnprobed entryUnprobed 0 0 False False False entryPrologueMask entryPushed entryPushedMask entryPushed entryPushedMask) rest
                        else Left "block entered at inconsistent stack depth"
            XPush r ->
              if subDepth /= 0
                then Left "push after sub rsp"
                else case r of
                  R n -> case checkPushRegErr cc auditMode entryDepth inPrologue pushedMask n of
                    Just err -> Left err
                    Nothing ->
                      let nextDepth = depth + 8
                          nextMask = orInt pushedMask (bit n)
                          nextPrologueMask = if inPrologue then orInt entryPrologueMask (bit n) else entryPrologueMask
                          nextPushed = n : pushed
                       in seq nextDepth (seq nextMask (seq nextPrologueMask (seq nextPushed (verifyDepthState cc auditMode positions (PhysicalDepth nextDepth 0 entryDepth entrySub entryUnprobed 0 0 0 False False inPrologue nextPrologueMask nextPushed nextMask entryPushed entryPushedMask) rest))))
                  _ -> Left "PUSH requires 64-bit general register"
            XPop r ->
              if isRSPReg r
                then Left "unexpected write to RSP"
                else
                  if subDepth /= 0 || depth < 8
                    then Left "invalid pop stack state"
                    else case r of
                      R n -> case pushed of
                        top : more ->
                          if top == n
                            then
                              let nextDepth = depth - 8
                                  nextMask = without pushedMask (bit n)
                                  nextEpiloguePop = case auditMode of
                                    NormalSavedAudit _ -> True
                                    _ -> False
                               in seq nextDepth (seq nextMask (verifyDepthState cc auditMode positions (PhysicalDepth nextDepth 0 entryDepth entrySub entryUnprobed 0 0 0 False nextEpiloguePop False entryPrologueMask more nextMask entryPushed entryPushedMask) rest))
                            else Left "pop register does not match pushed register order"
                        [] -> Left "pop without matching push"
                      _ -> Left "POP requires 64-bit general register"
            XMov d s ->
              if isRSPReg d
                then Left "unexpected write to RSP"
                else
                  let keepPrologue =
                        if inPrologue
                          then
                            if isRegR 5 d
                              then
                                if isRegR 4 s
                                  then case cc of
                                    ABIWin64 -> eqIntList pushed [5]
                                    ABISysV64 -> False
                                  else False
                              else False
                          else False
                   in if keepPrologue
                        then verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 False False True entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest
                        else verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 terminated False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest
            XMovImm32 d n ->
              if isRSPReg d
                then Left "unexpected write to RSP"
                else
                  if isRegR 0 d
                    then
                      let nextPending = case cc of
                            ABIWin64 -> if subDepth == 0 && n >= 4096 then n else 0
                            ABISysV64 -> 0
                       in seq nextPending (verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed unprobedSub nextPending 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest)
                    else verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 terminated False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest
            XSubI d n ->
              if isRegR 4 d
                then
                  if n < 0
                    then Left "negative sub rsp amount"
                    else case cc of
                      ABIWin64 ->
                        if probed > 0
                          then
                            let nextDepth = depth + n
                                nextSub = subDepth + n
                             in seq nextDepth (seq nextSub (verifyDepthState cc auditMode positions (PhysicalDepth nextDepth nextSub entryDepth entrySub entryUnprobed 0 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest))
                          else
                            if n >= 4096 || unprobedSub + n >= 4096
                              then Left "Win64 sub rsp >= 4096 without matching ___chkstk_ms probe"
                              else
                                let nextDepth = depth + n
                                    nextSub = subDepth + n
                                    nextUnprobed = unprobedSub + n
                                 in seq nextDepth (seq nextSub (seq nextUnprobed (verifyDepthState cc auditMode positions (PhysicalDepth nextDepth nextSub entryDepth entrySub entryUnprobed nextUnprobed 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest)))
                      ABISysV64 ->
                        let nextDepth = depth + n
                            nextSub = subDepth + n
                         in seq nextDepth (seq nextSub (verifyDepthState cc auditMode positions (PhysicalDepth nextDepth nextSub entryDepth entrySub entryUnprobed 0 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest))
                else
                  if isRSPReg d
                    then Left "unexpected write to RSP"
                    else verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 terminated False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest
            XAddI d n ->
              if isRegR 4 d
                then
                  if n < 0 || n > subDepth || n > depth
                    then Left "invalid add rsp amount"
                    else
                      let nextDepth = depth - n
                          nextSub = subDepth - n
                          nextUnprobed = if n >= unprobedSub then 0 else unprobedSub - n
                       in seq nextDepth (seq nextSub (seq nextUnprobed (verifyDepthState cc auditMode positions (PhysicalDepth nextDepth nextSub entryDepth entrySub entryUnprobed nextUnprobed 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest)))
                else
                  if isRSPReg d
                    then Left "unexpected write to RSP"
                    else verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 terminated False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest
            XCallSym target ->
              if eqString target "___chkstk_ms"
                then case cc of
                  ABISysV64 -> Left "___chkstk_ms probe is only valid under ABIWin64"
                  ABIWin64 ->
                    if subDepth == 0 && pendingRax >= 4096
                      then verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed 0 0 pendingRax False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest
                      else Left "invalid Win64 ___chkstk_ms probe placement or size"
                else case checkCallErr cc depth subDepth of
                  Just err -> Left err
                  Nothing -> verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest
            XCallReg _ -> case checkCallErr cc depth subDepth of
              Just err -> Left err
              Nothing -> verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 False False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest
            XRet -> case checkExitErr depth subDepth pushed of
              Just err -> Left err
              Nothing -> verifyDepthState cc auditMode positions (PhysicalDepth 0 0 entryDepth entrySub entryUnprobed 0 0 0 True False False entryPrologueMask [] 0 entryPushed entryPushedMask) rest
            XJmpSym _ -> case checkExitErr depth subDepth pushed of
              Just err -> Left err
              Nothing -> verifyDepthState cc auditMode positions (PhysicalDepth 0 0 entryDepth entrySub entryUnprobed 0 0 0 True False False entryPrologueMask [] 0 entryPushed entryPushedMask) rest
            XJmpReg _ -> case checkExitErr depth subDepth pushed of
              Just err -> Left err
              Nothing -> verifyDepthState cc auditMode positions (PhysicalDepth 0 0 entryDepth entrySub entryUnprobed 0 0 0 True False False entryPrologueMask [] 0 entryPushed entryPushedMask) rest
            XUd2 -> verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed 0 0 0 True False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest
            XJmp label -> case checkBranchErr positions depth subDepth entryDepth entrySub entryUnprobed unprobedSub pushed entryPushed label of
              Just err -> Left err
              Nothing -> verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth depth subDepth unprobedSub unprobedSub 0 0 True False False entryPrologueMask pushed pushedMask pushed pushedMask) rest
            XJcc _ label -> case checkBranchErr positions depth subDepth entryDepth entrySub entryUnprobed unprobedSub pushed entryPushed label of
              Just err -> Left err
              Nothing -> verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth depth subDepth unprobedSub unprobedSub 0 0 False False False entryPrologueMask pushed pushedMask pushed pushedMask) rest
            _ ->
              if writesRSP i
                then Left "unexpected write to RSP"
                else verifyDepthState cc auditMode positions (PhysicalDepth depth subDepth entryDepth entrySub entryUnprobed unprobedSub 0 0 terminated False False entryPrologueMask pushed pushedMask entryPushed entryPushedMask) rest

verifyPositionedSaved :: CallingConv -> Int -> Bool -> F.Positioned -> Either String ()
verifyPositionedSaved cc requiredSaved hasDeferred ready =
  let mode = if hasDeferred then DeferredSavedAudit else NormalSavedAudit requiredSaved
      startInPrologue = L.not hasDeferred
   in depthAt cc mode (Just ready) 0 0 (0 - 1) (0 - 1) 0 0 0 0 False False startInPrologue 0 [] 0 [] 0 (F.stream ready)

verifyStackSaved :: CallingConv -> Int -> Bool -> [X64Inst] -> Either String ()
verifyStackSaved cc requiredSaved hasDeferred code =
  let mode = if hasDeferred then DeferredSavedAudit else NormalSavedAudit requiredSaved
      startInPrologue = L.not hasDeferred
   in depthAt cc mode Nothing 0 0 (0 - 1) (0 - 1) 0 0 0 0 False False startInPrologue 0 [] 0 [] 0 code

verifyPositioned :: CallingConv -> F.Positioned -> Either String ()
verifyPositioned cc ready = depthAt cc NoSavedAudit (Just ready) 0 0 (0 - 1) (0 - 1) 0 0 0 0 False False False 0 [] 0 [] 0 (F.stream ready)

verifyDepth :: CallingConv -> Int -> Int -> Bool -> [X64Inst] -> Either String ()
verifyDepth cc depth entry terminated code = depthAt cc NoSavedAudit Nothing depth 0 entry 0 0 0 0 0 terminated False False 0 [] 0 [] 0 code

verifyStack :: CallingConv -> [X64Inst] -> Either String ()
verifyStack cc code = depthAt cc NoSavedAudit Nothing 0 0 (0 - 1) (0 - 1) 0 0 0 0 False False False 0 [] 0 [] 0 code

verifyPhysical :: CallingConv -> [X64Inst] -> Either String ()
verifyPhysical cc code = case verifyStack cc code of
  Left err -> Left err
  Right () -> L.mapEither (\_ -> ()) (F.encodeFunction F.emptyCode code)
