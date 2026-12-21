-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.MachineVerify where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.Arm64.Alloc
import qualified Bootstrap.NCG.Arm64.Fixup as F
import qualified Bootstrap.NCG.Arm64.Layout as Layout
import Bootstrap.NCG.Arm64.Physical
import Bootstrap.NCG.Machine
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

validPrivateDualShape :: [LowType] -> Bool
validPrivateDualShape ts = case ts of
  [LGc, LGc] -> True
  [LI64, LGc] -> True
  _ -> False

sameReturnTypes :: [LowType] -> [LowType] -> Bool
sameReturnTypes xs ys = case (xs, ys) of
  ([], []) -> True
  (x : xr, y : yr) -> sameType x y && sameReturnTypes xr yr
  _ -> False

data ReturnPolicy
  = StrictReturns (String -> Maybe [LowType])
  | OptInPublicPair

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

definitionReturnsOK :: ReturnPolicy -> String -> [LowType] -> Bool
definitionReturnsOK policy name returns =
  if L.length returns <= 1
    then True
    else
      if L.length returns > 2
        then False
        else case policy of
          OptInPublicPair -> True
          StrictReturns privateDualTypes ->
            validPrivateDualShape returns
              && case privateDualTypes name of
                Just declared -> sameReturnTypes declared returns
                Nothing -> False

unique :: [A64Reg] -> Bool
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

-- Bindings name virtual registers by construction. Check the return
-- arity and unique result ids directly, without temporary register lists.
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

-- The remaining successor list is consumed in the order of the actual
-- jumps. No NZCV value is assumed to survive a call or a block edge.
data State = State !Bool !Bool [Int] | Invalid String

instructionWith :: ReturnPolicy -> [LowType] -> State -> MachineInst -> State
instructionWith policy returns state inst = case inst of
  Native i -> checkShapeWith policy returns state inst (shape i)
  _ -> checkShapeWith policy returns state inst PhysicalOnly

instruction :: [LowType] -> State -> MachineInst -> State
instruction = instructionWith OptInPublicPair

-- The allocator also consumes the decoded shape. For a Native i the
-- final argument must be shape i, and other instructions ignore it.
checkShapeWith :: ReturnPolicy -> [LowType] -> State -> MachineInst -> Shape -> State
checkShapeWith _ _ bad@(Invalid _) _ _ = bad
checkShapeWith policy returns (State ready ended targets) inst form =
  let available = case flags inst of
        Writes -> True
        Clobbers -> False
        _ -> ready
      flagsOK = case flags inst of
        Reads -> ready
        _ -> True
      next = State available False targets
      finish = State available True targets
      edge target end = case targets of
        [] -> Invalid "branch omitted from successor list"
        t : rest ->
          if t == target
            then State available end rest
            else Invalid "branch and successor list disagree"
   in if ended
        then Invalid "instruction after terminator"
        else
          if L.not flagsOK
            then Invalid "read of unavailable NZCV"
            else case inst of
              Native i -> case form of
                PhysicalOnly -> Invalid "physical-only instruction in virtual program"
                _ -> case Layout.branch i of
                  Layout.Unconditional l -> edge l True
                  Layout.Conditional l _ _ -> edge l False
                  Layout.Ordinary -> case i of
                    ABrk _ -> finish
                    _ -> next
              Call result fn args ->
                if L.not (callResults result)
                  then Invalid "invalid call result registers"
                  else
                    if L.length result > 1 && L.not (dualTargetOK policy (L.map L.snd result) fn)
                      then Invalid "invalid multi-return call target"
                      else if targetOK fn && L.all typed args then next else Invalid "invalid call operands"
              Tail fn args ->
                if L.length returns > 1 && L.not (dualTargetOK policy returns fn)
                  then Invalid "invalid multi-return tail call target"
                  else if targetOK fn && L.all typed args then finish else Invalid "invalid tail call operands"
              Return args ->
                if matches returns args
                  then finish
                  else Invalid "inconsistent machine return"
              Parallel pairs ->
                if unique (L.map L.fst pairs) then next else Invalid "duplicate parallel destination"
              FrameIndex d _ _ -> case d of
                VInt _ -> next
                _ -> Invalid "frame index must be an address"
              Bump d bytes mask y n -> case (d, targets) of
                (VInt _, [a, b]) ->
                  if validBump bytes mask && y /= n && y == a && n == b
                    then State False True []
                    else Invalid "invalid nursery bump or successors"
                _ -> Invalid "invalid nursery bump result or edges"
              Constant _ _ -> next

checkShape :: [LowType] -> State -> MachineInst -> Shape -> State
checkShape = checkShapeWith OptInPublicPair

-- Re-entering an alloca would allocate a distinct address each time.
-- A static frame index cannot represent this, even for a small object.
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
                else visit (IS.insert n seen) (L.append (before n) rest)
   in visit IS.empty (before label)

checkBlock :: ReturnPolicy -> Analysis -> [LowType] -> () -> MachineBlock -> Either String ()
checkBlock policy (Analysis _ blocks preds _ _) returns _ (MachineBlock label code succs) =
  let index i = case i of
        FrameIndex _ _ _ -> True
        _ -> False
      err text = Left ("block " ++ showInt label ++ ": " ++ text)
   in if L.not (L.all (\n -> IM.member n blocks) succs)
        then err "unknown successor"
        else
          if L.any index code && cyclic preds label
            then err "stack allocation inside a loop"
            else case L.foldlStrict (instructionWith policy returns) (State False False succs) code of
              Invalid msg -> err msg
              State _ True [] -> Right ()
              _ -> err "missing terminator or unused successor"

-- An undominated use propagates backwards to the virtual predecessor
-- of the entry unless every predecessor path defines the value.
verifyMachineWith :: ReturnPolicy -> MachineFunction -> Either String Ranges
verifyMachineWith policy fn = L.mapEither (\(Analysis live _ _ _ _) -> live) (verifyAnalysisWith policy fn)

verifyMachine :: MachineFunction -> Either String Ranges
verifyMachine = verifyMachineWith OptInPublicPair

verifyAnalysisWith :: ReturnPolicy -> MachineFunction -> Either String Analysis
verifyAnalysisWith policy fn = case fn of
  MachineFunction name params returns body -> case body of
    [] -> Left "machine function has no blocks"
    MachineBlock first _ _ : _ ->
      let analysis = analyze fn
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
                        else
                          if L.length returns > 2
                            then Left "more than two machine results"
                            else
                              if L.not (definitionReturnsOK policy name returns)
                                then Left "disallowed multi-return machine function definition"
                                else case IM.lookup first blocks of
                                  Nothing -> Left "missing entry summary"
                                  Just (Summary _ _ _ exposed defs _) ->
                                    let needed = IS.union exposed (IS.difference outgoing defs)
                                     in if IS.null (IS.difference needed inputs)
                                          then L.mapEither (\_ -> analysis) (L.foldEither (checkBlock policy analysis returns) () body)
                                          else Left "undominated machine input"

verifyAnalysis :: MachineFunction -> Either String Analysis
verifyAnalysis = verifyAnalysisWith OptInPublicPair

-- Independent allocation audit. Each X/W alias, D register and spill
-- slot has a single physical key. Check sorted intervals against the
-- preceding owner of that key, including zero-length intervals.
allocationKey :: Int -> Allocation -> IntSet -> Int -> Bool -> Either String Int
allocationKey savedAtCall (Allocation homes slots saved) across v fp =
  let cross = IS.member v across
      valid n mask = n >= 0 && n < 32 && andInt (bit n) mask /= 0
   in case lookupReg v homes of
        Nothing -> Left "missing register assignment"
        Just (Spill n) -> if n >= 0 && n < slots then Right (64 + n) else Left "spill slot outside frame"
        Just (GP n) ->
          if fp || L.not (valid n general)
            then Left "invalid general register assignment"
            else
              if cross && n < 19 && L.not (valid n savedAtCall)
                then Left "call would destroy a live value"
                else
                  if n >= 19 && L.not (valid n saved)
                    then Left "missing callee save"
                    else Right n
        Just (FP n) ->
          if fp && valid n simd && L.not cross
            then Right (32 + n)
            else Left "invalid SIMD register assignment"

verifyAllocation :: Ranges -> Allocation -> Either String ()
verifyAllocation = verifyWithSaves 0

verifyWithSaves :: Int -> Ranges -> Allocation -> Either String ()
verifyWithSaves savedAtCall live@(Ranges _ across) allocation =
  verifyOrdered savedAtCall (orderIntervals live) across allocation

verifyOrdered :: Int -> Ordered -> IntSet -> Allocation -> Either String ()
verifyOrdered savedAtCall (Ordered _ _ ordered) across allocation@(Allocation _ slots _) =
  if slots < 0 || slots > 8388608
    then Left "invalid spill slot count"
    else
      runST
        ( stBind
            (newSTArray (64 + slots) (0 - 1))
            ( \ends ->
                audit ends savedAtCall across allocation ordered
            )
        )

audit :: forall s. STArray s Int -> Int -> IntSet -> Allocation -> [Entry] -> ST s (Either String ())
audit ends savedAtCall across allocation entries = case entries of
  [] -> stReturn (Right ())
  Entry v (Interval start end fp _ _) : rest ->
    case allocationKey savedAtCall allocation across v fp of
      Left err -> stReturn (Left err)
      Right key ->
        stBind
          (readSTArray ends key)
          ( \previous ->
              if previous >= start
                then stReturn (Left "overlapping register assignments")
                else stBind (writeSTArray ends key end) (\_ -> audit ends savedAtCall across allocation rest)
          )

-- All block entries share a canonical SP. Returns and true tail calls
-- must have restored the incoming SP, and every adjustment is aligned.
depthAt :: Maybe F.Positioned -> Int -> Int -> Bool -> [A64Inst] -> Either String ()
depthAt positions depth entry terminated code = case code of
  [] -> if terminated then Right () else Left "physical function falls through"
  i : rest ->
    let change delta =
          let n = depth + delta
           in if n < 0 || n % 16 /= 0
                then Left "invalid stack adjustment"
                else depthAt positions n entry False rest
        -- A prologue branch can precede the first label. Its target
        -- must inherit this depth, even after a fallthrough epilogue.
        jump label end =
          if entry >= 0 && depth /= entry
            then Left "branch with unbalanced stack"
            else case positions of
              Nothing -> depthAt positions depth depth end rest
              Just ready -> case IM.lookup label (F.labelTable ready) of
                Nothing -> Left ("unbound machine label " ++ showInt label)
                Just pc ->
                  if pc >= F.codeSize ready
                    then Left "branch beyond function"
                    else depthAt positions depth depth end rest
        exit = if depth /= 0 then Left "return with unbalanced stack" else depthAt positions 0 entry True rest
        invalid = Left "unexpected write to SP"
     in case i of
          ALabel _ ->
            if entry < 0
              then depthAt positions depth depth False rest
              else
                if terminated || depth == entry
                  then depthAt positions entry entry False rest
                  else Left "block entered at inconsistent stack depth"
          AStpPre _ _ SP n -> change (0 - n)
          ALdpPost _ _ SP n -> change (0 - n)
          ASubI SP SP n -> change n
          AAddI SP SP n -> change (0 - n)
          ASubI SP _ _ -> invalid
          AAddI SP _ _ -> invalid
          AMov SP _ -> invalid
          ARet -> exit
          ABTail _ -> exit
          ABR _ -> exit
          ABrk _ -> depthAt positions depth entry True rest
          _ -> case Layout.branch i of
            Layout.Unconditional label -> jump label True
            Layout.Conditional label _ _ -> jump label False
            Layout.Ordinary -> depthAt positions depth entry terminated rest

verifyPositioned :: F.Positioned -> Either String ()
verifyPositioned ready = depthAt (Just ready) 0 (0 - 1) False (F.stream ready)

verifyDepth :: Int -> Int -> Bool -> [A64Inst] -> Either String ()
verifyDepth = depthAt Nothing

verifyStack :: [A64Inst] -> Either String ()
verifyStack code = verifyDepth 0 (0 - 1) False code

-- The normal object builder runs this exact encoding check while writing
-- its text section. Standalone diagnostics can run it without an object.
verifyPhysical :: [A64Inst] -> Either String ()
verifyPhysical code = case verifyStack code of
  Left err -> Left err
  Right () -> L.mapEither (\_ -> ()) (F.encodeFunction F.emptyCode code)
