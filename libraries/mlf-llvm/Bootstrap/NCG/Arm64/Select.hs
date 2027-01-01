-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.Select where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.Arm64.Physical
import Bootstrap.NCG.LinearScan (SignedDivPlan (..), planSignedDiv64, shareFPLiterals)
import Bootstrap.NCG.Machine
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- LowIR values and labels are nonnegative. Temporary registers and
-- split-edge labels use negative ids in their respective namespaces.
-- A selected instruction with no intermediate never needs a temporary
-- id. Fixed-size expansions use at most six id positions. Constant
-- division tracks its own temporary supply.
data Input = Input A64Reg [MachineInst]

mask :: LowType -> Int -> Int
mask ty x =
  let n = bitWidth ty
   in if n == 64 then x else andInt x (shiftLInt 1 n - 1)

operand :: LowType -> LowValue -> Operand
operand ty x = case x of
  LReg v -> Reg (virtual ty v)
  LImm n -> Literal (mask ty n)
  LBits bits -> Literal bits
  LSymbol name -> Symbol name

argument :: Aliases -> (LowType, LowValue) -> (LowType, Operand)
argument aliases (ty, v) = (ty, operand ty (resolve aliases v))

input :: Int -> LowType -> LowValue -> Input
input tmp ty x =
  let d = virtual ty tmp
   in case operand ty x of
        Reg r -> Input r []
        Literal bits -> Input d [Constant d bits]
        Symbol name -> Input d [Native (AAddress d name)]

-- i1, i8 and i16 have canonical zero-extended representations. Signed
-- operations must sign-extend their inputs at the actual source width.
signedInput :: Int -> LowType -> LowValue -> Input
signedInput tmp ty x =
  let a = input tmp ty x
      w = bitWidth ty
      d = VW (tmp - 1)
   in if w >= 32
        then a
        else case a of
          Input r code -> Input d (L.append code [Native (ASBFX d r 0 w)])

zeroFor :: LowType -> A64Reg
zeroFor ty = if bitWidth ty <= 32 then WZR else XZR

extendView :: A64Reg -> A64Reg
extendView r = case r of
  VW v -> VInt v
  _ -> r

narrowView :: A64Reg -> A64Reg
narrowView r = case r of
  VInt v -> VW v
  _ -> r

addImmediate :: Int -> Bool
addImmediate n = n >= 0 && (n < 4096 || (n < 16777216 && andInt n 4095 == 0))

-- An optional immediate form is chosen before introducing the second
-- operand. A failed predicate always goes through the register encoding.
immediate :: LowBin -> LowType -> A64Reg -> A64Reg -> LowValue -> Maybe A64Inst
immediate op ty d a value =
  let bits = bitWidth ty
      width = if bits < 32 then 32 else bits
   in case value of
        LImm n ->
          let m = mask ty n
              logic f = if logicalImmediate width m then Just (f d a m) else Nothing
              shift f = if n >= 0 && n < bits then Just (f d a n) else Nothing
              add f g =
                if addImmediate n
                  then Just (f d a n)
                  else
                    if n > (0 - 16777216) && n < 0 && addImmediate (0 - n)
                      then Just (g d a (0 - n))
                      else Nothing
           in case op of
                LAdd -> add AAddI ASubI
                LSub -> add ASubI AAddI
                LAnd -> logic AAndI
                LOr -> logic AOrrI
                LXor -> logic AEorI
                LShl -> shift ALSLI
                LLShr -> shift ALSRI
                LAShr -> shift AASRI
                _ -> Nothing
        _ -> Nothing

binary :: Int -> Int -> LowType -> LowBin -> LowValue -> LowValue -> [MachineInst]
binary tmp dst ty op x y =
  let w = bitWidth ty
      result = virtual ty dst
      preservesNarrow = case op of
        LAnd -> True
        LOr -> True
        LXor -> True
        LLShr -> True
        _ -> False
      needsMask = w < 32 && L.not preservesNarrow
      d = if needsMask then VW (tmp - 4) else result
      at = case op of
        LSDiv -> signedInput
        LSRem -> signedInput
        LAShr -> signedInput
        _ -> input
      bt = case op of
        LSDiv -> signedInput
        LSRem -> signedInput
        _ -> input
      finish = if needsMask then [Native (AUBFX result d 0 w)] else []
      commutativeImm = case op of
        LAdd -> True
        LAnd -> True
        LOr -> True
        LXor -> True
        _ -> False
      encodableImm val = case immediate op ty d d val of
        Just _ -> True
        Nothing -> False
   in if commutativeImm && L.not (encodableImm y) && encodableImm x
        then case input tmp ty y of
          Input b cb -> case immediate op ty d b x of
            Just i -> L.append cb (Native i : finish)
            Nothing -> case input (tmp - 2) ty x of
              Input a ca ->
                let f = case op of
                      LAdd -> AAdd
                      LAnd -> AAnd
                      LOr -> AOrr
                      _ -> AEor
                 in L.append cb (L.append ca (Native (f d a b) : finish))
        else case at tmp ty x of
          Input a ca ->
            L.append
              ca
              ( case immediate op ty d a y of
                  Just i -> Native i : finish
                  Nothing -> case bt (tmp - 2) ty y of
                    Input b cb ->
                      let emit f = Native (f d a b) : finish
                          q = virtual ty (tmp - 5)
                       in L.append
                            cb
                            ( case op of
                                LAdd -> emit AAdd
                                LSub -> emit ASub
                                LMul -> emit AMul
                                LSDiv -> emit ASDiv
                                LSRem -> Native (ASDiv q a b) : Native (AMSub d q b a) : finish
                                LAnd -> emit AAnd
                                LOr -> emit AOrr
                                LXor -> emit AEor
                                LShl -> emit ALSL
                                LAShr -> emit AASR
                                LLShr -> emit ALSR
                                LFAdd -> emit AFAdd
                                LFSub -> emit AFSub
                                LFMul -> emit AFMul
                                LFDiv -> emit AFDiv
                            )
              )

commuteCmp :: LowCmp -> LowCmp
commuteCmp op = case op of
  LEq -> LEq
  LNe -> LNe
  LSLt -> LSGt
  LSGt -> LSLt
  LSLe -> LSGe
  LSGe -> LSLe
  LULt -> LUGt
  LUGt -> LULt
  LULe -> LUGe
  LUGe -> LULe
  LFOEq -> LFOEq
  LFOLt -> LFOLt

condition :: LowCmp -> Cond
condition op = case op of
  LEq -> CEQ
  LNe -> CNE
  LSLt -> CLT
  LSLe -> CLE
  LSGt -> CGT
  LSGe -> CGE
  LULt -> CLO
  LULe -> CLS
  LUGt -> CHI
  LUGe -> CHS
  LFOEq -> CEQ
  -- FCMP sets V and clears N for unordered. LT would include NaNs.
  LFOLt -> CMI

comparison :: Int -> Int -> LowType -> LowCmp -> LowValue -> LowValue -> [MachineInst]
comparison tmp dst ty op x y =
  let setOp c = [Native (ACSet (VW dst) (condition c))]
   in if isDouble ty
        then case input tmp LF64 x of
          Input a ca -> case input (tmp - 2) LF64 y of
            Input b cb -> L.append ca (L.append cb (Native (AFCmp a b) : setOp op))
        else
          let signed = case op of
                LSLt -> True
                LSLe -> True
                LSGt -> True
                LSGe -> True
                _ -> False
              readValue = if signed then signedInput else input
              immediateOK = bitWidth ty >= 32 || L.not signed
              encodableCmpImm val = case val of
                LImm n ->
                  let m = mask ty n
                   in if immediateOK && addImmediate m then Just m else Nothing
                _ -> Nothing
           in case encodableCmpImm y of
                Just m -> case readValue tmp ty x of
                  Input a ca -> L.append ca (Native (ACmpI a m) : setOp op)
                Nothing -> case encodableCmpImm x of
                  Just m -> case readValue tmp ty y of
                    Input b cb -> L.append cb (Native (ACmpI b m) : setOp (commuteCmp op))
                  Nothing -> case readValue tmp ty x of
                    Input a ca -> case readValue (tmp - 2) ty y of
                      Input b cb -> L.append ca (L.append cb (Native (ACmp a b) : setOp op))

overflow :: Int -> Int -> Int -> LowBin -> LowValue -> LowValue -> Either String [MachineInst]
overflow tmp dst flag op x y =
  let d = VInt dst
      ok c = Native (ACSet (VW flag) c)
      directImm ca immInst = case immInst of
        Just (AAddI _ a n) -> Just (L.append ca [Native (AAddsI d a n), ok CVS])
        Just (ASubI _ a n) -> Just (L.append ca [Native (ASubsI d a n), ok CVS])
        _ -> Nothing
      isAdd = case op of
        LAdd -> True
        _ -> False
      normal = case input tmp LI64 x of
        Input a ca ->
          -- Reuse the encodable signed constant rules. Negating a
          -- representable small immediate and swapping ADD/SUB keeps V.
          case directImm ca (immediate op LI64 d a y) of
            Just code -> Right code
            Nothing -> case input (tmp - 1) LI64 y of
              Input b cb ->
                let emit code = Right (L.append ca (L.append cb code))
                    high = VInt (tmp - 2)
                    sign = VInt (tmp - 3)
                 in case op of
                      LAdd -> emit [Native (AAdds d a b), ok CVS]
                      LSub -> emit [Native (ASubs d a b), ok CVS]
                      LMul ->
                        emit
                          [ Native (ASMulH high a b),
                            Native (AMul d a b),
                            Native (AASRI sign d 63),
                            Native (ACmp high sign),
                            ok CNE
                          ]
                      _ -> Left "expected signed add, subtract or multiply with overflow"
   in case y of
        LImm _ -> normal
        _ ->
          if isAdd
            then case immediate LAdd LI64 d d x of
              Just _ -> case input tmp LI64 y of
                Input b cb -> case directImm cb (immediate LAdd LI64 d b x) of
                  Just code -> Right code
                  Nothing -> normal
              Nothing -> normal
            else normal

unary :: Int -> Int -> LowType -> LowUnary -> LowValue -> [MachineInst]
unary tmp dst ty op x =
  let src = case op of
        LZExt t -> t
        LSExt t -> t
        LTrunc t -> t
        LBitcast t -> t
        LSIToFP -> LI64
        _ -> ty
      d = virtual ty dst
      w = bitWidth ty
      bits = bitWidth src
   in case input tmp src x of
        Input a code ->
          let pre = virtual ty (tmp - 1)
              f = VFloat (tmp - 1)
              c = VFloat (tmp - 2)
              s = VFloat (tmp - 3)
              trunc b = if w < 32 then AUBFX d (narrowView b) 0 w else AMov d (narrowView b)
              view = if w == 64 then extendView a else narrowView a
              sign = ASBFX (if w < 32 then pre else d) view 0 bits
           in L.append
                code
                ( L.map
                    Native
                    ( case op of
                        LClz -> if w < 32 then [ACLZ pre a, ASubI d pre (32 - w)] else [ACLZ d a]
                        LByteSwap -> [AREV d a]
                        LCtz ->
                          if w < 32
                            then [AOrrI pre a (shiftLInt 1 w), ARBIT (VW (tmp - 2)) pre, ACLZ d (VW (tmp - 2))]
                            else [ARBIT pre a, ACLZ d pre]
                        LPopCount -> [AFMov f (extendView a), ACnt8 c f, AAddV8 s c, AUMov8 (VW dst) s]
                        LSIToFP -> [ASCVTF d a]
                        LFSqrt -> [AFSqrt d a]
                        LZExt _ -> [AUBFX d view 0 bits]
                        LSExt _ -> if w < 32 then [sign, trunc pre] else [sign]
                        LTrunc _ -> [trunc a]
                        LBitcast _ ->
                          if isDouble src || isDouble ty then [AFMov d a] else [AMov d a]
                    )
                )

memoryOffset :: Int -> Int -> Bool
memoryOffset bits offset =
  let size = bits / 8
   in (offset >= (0 - 256) && offset < 256)
        || (offset >= 0 && offset < size * 4096 && offset % size == 0)

address :: Int -> Int -> LowValue -> Int -> (A64Reg -> Int -> [MachineInst]) -> [MachineInst]
address tmp bits base offset emit =
  case input tmp LPtr base of
    Input b code ->
      let r = VInt (tmp - 1)
          d = VInt (tmp - 2)
       in L.append
            code
            ( if memoryOffset bits offset
                then emit b offset
                else Constant r offset : Native (AAdd d b r) : emit d 0
            )

data Body = Body !Int [MachineInst]

-- Only multi-instruction expansions can consume selector temporaries.
-- Insert single instructions straight into the reversed block.
single :: Body -> MachineInst -> Either String Body
single (Body tmp acc) op = Right (Body tmp (op : acc))

-- In a two-instruction expansion, only the first instruction can
-- produce a temporary. Keep negative ids dense so a large run of
-- constant stores still qualifies for the compact interval table.
afterInput :: Int -> A64Reg -> Int
afterInput tmp reg = case virtualId reg of
  Just v -> if v <= tmp then v - 1 else tmp - 6
  Nothing -> tmp - 6

expand :: Body -> [MachineInst] -> Either String Body
expand body@(Body tmp acc) code = case code of
  [] -> Right body
  [op] -> single body op
  [first@(Constant r _), last] -> Right (Body (afterInput tmp r) (last : first : acc))
  [first@(Native (AAddress r _)), last] -> Right (Body (afterInput tmp r) (last : first : acc))
  [op, set@(Native (ACSet _ _))] ->
    let next = case op of
          Native (ACmp _ _) -> tmp
          Native (ACmpI _ _) -> tmp
          Native (AFCmp _ _) -> tmp
          Native (AAdds _ _ _) -> tmp
          Native (ASubs _ _ _) -> tmp
          Native (AAddsI _ _ _) -> tmp
          Native (ASubsI _ _ _) -> tmp
          _ -> tmp - 6
     in Right (Body next (set : op : acc))
  _ -> Right (Body (tmp - 6) (L.foldlStrict (\xs x -> x : xs) acc code))

selectDiv :: Body -> Int -> LowValue -> Int -> Bool -> Either String Body
selectDiv body@(Body tmp _) dst x d rem = case planSignedDiv64 d of
  Nothing -> expand body (binary tmp dst LI64 (if rem then LSRem else LSDiv) x (LImm d))
  Just plan -> Right (constantDiv body (VInt dst) x d rem plan)

-- Every instruction before the result defines one fresh register.
-- Thread the first unused id through optional steps; in particular an
-- immediate dividend and a full-width remainder can exceed expand's six.
constantDiv :: Body -> A64Reg -> LowValue -> Int -> Bool -> SignedDivPlan -> Body
constantDiv (Body tmp acc) dst x d rem plan = case input tmp LI64 x of
  Input a prefix ->
    let start = if L.null prefix then tmp else tmp - 1
        initial = L.foldlStrict (\xs i -> i : xs) acc prefix
        -- Keep the block reversed, as in selectInst. A step always
        -- consumes its id, a final instruction writes directly to dst.
        step (Body n rev) make = Body (n - 1) (make (VInt n) : rev)
        lastReg (Body n _) = VInt (n + 1)
        finish (Body n rev) i = Body n (i : rev)
        begin = Body start initial
     in case plan of
          DivOne -> if rem then Body tmp (Constant dst 0 : acc) else finish begin (Native (AMov dst a))
          DivPow2 k neg ->
            let sign = if k == 1 then begin else step begin (\r -> Native (AASRI r a 63))
                bias = step sign (\r -> Native (ALSRI r (if k == 1 then a else lastReg sign) (64 - k)))
                biased = step bias (\r -> Native (AAdd r a (lastReg bias)))
                t = lastReg biased
                divide r = Native (AASRI r t k)
             in if rem
                  then
                    let prod = step biased (\r -> Native (AAndI r t (0 - shiftLInt 1 k)))
                     in finish prod (Native (ASub dst a (lastReg prod)))
                  else
                    if neg
                      then let q = step biased divide in finish q (Native (ASub dst XZR (lastReg q)))
                      else finish biased (divide dst)
          DivMagic magic shift fix ->
            let m = step begin (\r -> Constant r magic)
                hi = step m (\r -> Native (ASMulH r a (lastReg m)))
                fixed = if fix == 0 then hi else step hi (\r -> Native ((if fix > 0 then AAdd else ASub) r (lastReg hi) a))
                shifted = if shift == 0 then fixed else step fixed (\r -> Native (AASRI r (lastReg fixed) shift))
                s = lastReg shifted
                sign = step shifted (\r -> Native (ALSRI r s 63))
                quotient r = Native (AAdd r s (lastReg sign))
             in if rem
                  then
                    let q = step sign quotient
                        dv = step q (\r -> Constant r d)
                     in finish dv (Native (AMSub dst (lastReg q) (lastReg dv) a))
                  else finish sign (quotient dst)

selectInst :: Aliases -> Body -> LowInst -> Either String Body
selectInst aliases body@(Body tmp _) i = case i of
  LCopy dst ty x ->
    let d = virtual ty dst
     in single
          body
          ( case operand ty (resolve aliases x) of
              Reg a -> Native (if isDouble ty then AFMov d a else AMov d a)
              Literal n -> Constant d n
              Symbol name -> Native (AAddress d name)
          )
  LBin dst LI64 LSDiv x (LImm d) -> selectDiv body dst (resolve aliases x) d False
  LBin dst LI64 LSRem x (LImm d) -> selectDiv body dst (resolve aliases x) d True
  LBin dst ty op x y -> expand body (binary tmp dst ty op (resolve aliases x) (resolve aliases y))
  LCmp dst ty op x y -> expand body (comparison tmp dst ty op (resolve aliases x) (resolve aliases y))
  LSelect dst ty pred x y ->
    case input tmp LI1 (resolve aliases pred) of
      Input p cp -> case input (tmp - 1) ty (resolve aliases x) of
        Input a ca -> case input (tmp - 2) ty (resolve aliases y) of
          Input b cb ->
            let emit = if isDouble ty then AFCSel else ACSel
             in expand
                  body
                  ( L.append
                      cp
                      ( L.append
                          ca
                          ( L.append
                              cb
                              [Native (ACmpI p 0), Native (emit (virtual ty dst) a b CNE)]
                          )
                      )
                  )
  LUnary dst ty op x -> expand body (unary tmp dst ty op (resolve aliases x))
  LOverflow dst flag op x y -> case overflow tmp dst flag op (resolve aliases x) (resolve aliases y) of
    Left err -> Left err
    Right code -> expand body code
  LLoad dst ty base offset ->
    let d = virtual ty dst
        w = bitWidth ty
        ptr = resolve aliases base
        load b n = Native (ALoad w d b n)
        normal = expand body (address tmp w ptr offset (\b n -> [load b n]))
     in if w == 1
          then expand body (address tmp 8 ptr offset (\b n -> [Native (ALoad 8 (VW (tmp - 3)) b n), Native (AAndI d (VW (tmp - 3)) 1)]))
          else case ptr of
            LReg v -> if memoryOffset w offset then single body (load (VInt v) offset) else normal
            _ -> normal
  LStore ty x base offset ->
    let w = if bitWidth ty == 1 then 8 else bitWidth ty
        ptr = resolve aliases base
        source = case x of
          LImm 0 -> Input (zeroFor ty) []
          _ -> input tmp ty (resolve aliases x)
     in case source of
          Input a code ->
            let store b n = Native (AStore w a b n)
                normal = expand body (L.append code (address (tmp - 1) w ptr offset (\b n -> [store b n])))
             in case (ptr, code) of
                  (LReg v, []) -> if memoryOffset w offset then single body (store (VInt v) offset) else normal
                  _ -> normal
  LAlloca dst bytes align -> single body (FrameIndex (VInt dst) bytes align)
  LCall results fn args -> single body (Call results (operand LPtr (resolve aliases fn)) (L.map (argument aliases) args))

data Context = Context Aliases (IntMap LowBlock) String Int [(Int, LowType)] [LowType] Bool

data EdgePlan = EdgePlan Int [MachineBlock]

data Exit = Exit [MachineInst] [Int] [MachineBlock] Int

copy :: (Int, LowType) -> LowValue -> (A64Reg, Operand)
copy (dst, ty) x = (virtual ty dst, operand ty x)

isSelfCopy :: (A64Reg, Operand) -> Bool
isSelfCopy (dst, src) = case src of
  Reg s -> case (virtualId dst, virtualId s) of
    (Just a, Just b) -> a == b && floating dst == floating s && word32 dst == word32 s
    _ -> False
  _ -> False

dropSelfCopies :: [(A64Reg, Operand)] -> [(A64Reg, Operand)]
dropSelfCopies = go []
  where
    go acc xs = case xs of
      [] -> L.reverse acc
      p : more -> if isSelfCopy p then go acc more else go (p : acc) more

copies :: (IntMap LowBlock) -> LowEdge -> Either String [(A64Reg, Operand)]
copies params (LowEdge target values) = case IM.lookup target params of
  Nothing -> Left ("unknown block " ++ showInt target)
  Just (LowBlock _ bindings _ _) ->
    if L.length bindings == L.length values
      then Right (dropSelfCopies (L.zipWith copy bindings values))
      else Left ("incorrect edge arity at block " ++ showInt target)

-- Conditional transfers with arguments get a distinct edge block.
-- This also handles branches where both arms target the same block
-- with different actual parameters.
edge :: (IntMap LowBlock) -> Int -> LowEdge -> Either String EdgePlan
edge params fresh e = case e of
  LowEdge target _ -> case copies params e of
    Left err -> Left err
    Right [] -> Right (EdgePlan target [])
    Right moves -> Right (EdgePlan fresh [MachineBlock fresh [Parallel moves, Native (AB target)] [target]])

data Cases = Cases [MachineInst] [Int] [MachineBlock] Int

selectCases :: (IntMap LowBlock) -> Int -> LowType -> A64Reg -> [(Int, LowEdge)] -> LowEdge -> Either String Cases
selectCases params tmp ty a arms fallback = case arms of
  [] -> case edge params tmp fallback of
    Left err -> Left err
    Right (EdgePlan target blocks) -> Right (Cases [Native (AB target)] [target] blocks (tmp - 1))
  (key, e) : more -> case edge params tmp e of
    Left err -> Left err
    Right (EdgePlan target blocks) ->
      let n = mask ty key
          b = virtual ty tmp
          test =
            if addImmediate n
              then [Native (ACmpI a n)]
              else [Constant b n, Native (ACmp a b)]
       in case selectCases params (tmp - 1) ty a more fallback of
            Left err -> Left err
            Right (Cases code succs rest next) ->
              Right (Cases (L.append test (Native (ACond CEQ target) : code)) (target : succs) (L.append blocks rest) next)

selectTerm :: Context -> Int -> LowTerm -> Either String Exit
selectTerm (Context aliases params name entry formals returns loop) tmp term =
  let val = resolve aliases
      mapped (LowEdge l xs) = LowEdge l (L.map val xs)
      end code labels = Right (Exit code labels [] tmp)
   in case term of
        LRet values ->
          if L.length returns == L.length values
            then end [Return (L.zipWith (\ty x -> (ty, operand ty (val x))) returns values)] []
            else Left "incorrect return arity"
        LJump e -> case e of
          LowEdge target _ -> case copies params (mapped e) of
            Left err -> Left err
            Right [] -> end [Native (AB target)] [target]
            Right moves -> end [Parallel moves, Native (AB target)] [target]
        LTryBump bytes mask yes no -> case (IM.lookup yes params, IM.lookup no params) of
          (Just success@(LowBlock _ [(r, LPtr)] _ _), Just (LowBlock _ [] _ _)) ->
            if validBumpInit bytes mask success
              then -- A separate success-edge definition keeps a parameter of
              -- a shared loop header alive on a failed reservation.
                let temp = VInt tmp
                    transfer = MachineBlock tmp [Parallel [(VInt r, Reg temp)], Native (AB yes)] [yes]
                 in Right (Exit [Bump temp bytes mask tmp no] [tmp, no] [transfer] (tmp - 1))
              else Left "invalid nursery allocation or initializer"
          _ -> Left "invalid nursery bump edges"
        LBranch cond yes no -> case edge params tmp (mapped yes) of
          Left err -> Left err
          Right (EdgePlan a left) -> case edge params (tmp - 1) (mapped no) of
            Left err -> Left err
            Right (EdgePlan b right) -> case input tmp LI1 (val cond) of
              Input p code ->
                let next = if L.null right then if L.null left && L.null code then tmp else tmp - 1 else tmp - 2
                 in Right (Exit (L.append code [Native (ACBNZ p a), Native (AB b)]) [a, b] (L.append left right) next)
        LSwitch ty x arms fallback -> case input tmp ty (val x) of
          Input a initial -> case selectCases params (tmp - 1) ty a (L.map (\(key, e) -> (key, mapped e)) arms) (mapped fallback) of
            Left err -> Left err
            Right (Cases code succs blocks next) -> Right (Exit (L.append initial code) succs blocks next)
        LTail fn args ->
          let regular = end [Tail (operand LPtr (val fn)) (L.map (argument aliases) args)] []
           in case fn of
                LSymbol target ->
                  if loop && eqString name target && L.length formals == L.length args
                    then
                      let moves = dropSelfCopies (L.zipWith copy formals (L.map (\(_, x) -> val x) args))
                       in if L.null moves
                            then end [Native (AB entry)] [entry]
                            else end [Parallel moves, Native (AB entry)] [entry]
                    else regular
                _ -> regular
        LTrap -> end [Native (ABrk 0)] []

data Built = Built !Int [MachineBlock]

appendInst :: Aliases -> Body -> LowInst -> Either String Body
appendInst aliases body i = case aliasOf i of
  -- A fresh literal temporary was absent from the original alias scan.
  Just (d, v) -> if v >= 0 && v < d then Right body else selectInst aliases body i
  Nothing -> selectInst aliases body i

-- A call followed by an unchanged return may use the ordinary tail
-- mechanism, including its stack-area and local-address restrictions.
-- Match both the result order and each type, including mixed pairs.
returned :: [(Int, LowType)] -> [(LowType, Operand)] -> Bool
returned results values = case results of
  [] -> L.null values
  (v, t) : more -> case values of
    (ty, Reg r) : rest -> case virtualId r of
      Just n -> n == v && sameType t ty && returned more rest
      Nothing -> False
    _ -> False

complete :: [MachineInst] -> [MachineInst] -> [MachineInst]
complete rev suffix =
  let prepend tail ops = L.foldlStrict (\xs x -> x : xs) tail ops
      normal = prepend suffix rev
   in case suffix of
        [Return values] -> case rev of
          Call results target args : more ->
            if returned results values then prepend [Tail target args] more else normal
          _ -> normal
        _ -> normal

appendBlock :: Context -> Built -> LowBlock -> Either String Built
appendBlock context@(Context aliases _ _ _ _ _ _) (Built tmp rev) (LowBlock label _ body term) =
  let (start, shared) = shareFPLiterals (\n -> n /= 0 && fpImm8 n < 0) tmp body
   in case L.foldEither (appendInst aliases) (Body start []) shared of
        Left err -> Left err
        Right (Body n code) -> case selectTerm context n term of
          Left err -> Left err
          Right (Exit suffix succs edges next) ->
            let block = MachineBlock label (complete code suffix) succs
             in Right (Built next (L.foldlStrict (\xs x -> x : xs) (block : rev) edges))

hasFrame :: LowBlock -> Bool
hasFrame (LowBlock _ _ body _) =
  L.any
    ( \i -> case i of
        LAlloca _ _ _ -> True
        _ -> False
    )
    body

-- A common diamond forwards one value on the fast path and replaces
-- it by a unary call's result otherwise. Copy to the join parameter
-- before its tag test. The slow arm has no other predecessor, reads
-- only that same value, and overwrites the parameter before the join.
-- This gives the source and destination disjoint intervals when the
-- original value dies here. No call or load moves across the branch.
guardTest :: Int -> Int -> Int -> Int -> [MachineInst] -> Maybe [MachineInst]
guardTest src dst edgeLabel join body = case L.reverse body of
  jump : Native (ACBNZ (VW test) label) : set@(Native (ACSet (VW flag) _)) : cmp@(Native (ACmpI (VInt n) 0)) : op@(Native (AAndI (VInt d) (VInt a) mask)) : before ->
    let copyValue = Parallel [(VInt dst, Reg (VInt src))]
        build prefix ops =
          let suffix = copyValue : L.append ops [cmp, set, Native (ACBNZ (VW test) join), jump]
           in Just (L.foldlStrict (\xs i -> i : xs) suffix prefix)
     in if d /= n || flag /= test || label /= edgeLabel || d == dst || flag == dst
          then Nothing
          else
            if a == src
              then build before [Native (AAndI (VInt d) (VInt dst) mask)]
              else case before of
                Native (AMov (VInt cast) (VInt x)) : prefix ->
                  if cast == a && cast /= dst && x == src
                    then build prefix [Native (AMov (VInt cast) (VInt dst)), op]
                    else Nothing
                _ -> Nothing
  _ -> Nothing

-- The test has two successors, whereas each split and slow block
-- has one. A private reservation has a distinct two-block pattern.
-- Recognize both while
-- reversing the accumulated blocks to avoid another list copy.
guardedCopies :: [MachineBlock] -> [MachineBlock]
guardedCopies blocks =
  let note index target = if target < 0 then index else IM.insertWith (\_ _ -> True) target False index
      record index (MachineBlock _ _ succs) = L.foldlStrict note index succs
      shared = L.foldlStrict record IM.empty blocks
      go acc pending = case pending of
        [] -> acc
        first : rest ->
          let keep = go (first : acc) rest
           in case pending of
                MachineBlock slow [Call [(r, rt)] (Symbol fn) [(ty, Reg (VInt arg))], Parallel [(VInt result, Reg (VInt value))], Native (AB target)] _
                  : MachineBlock split [Parallel [(VInt dst, Reg (VInt src))], Native (AB join)] _
                  : MachineBlock label test [edgeId, fallback]
                  : more ->
                    if edgeId < 0 && edgeId == split && fallback == slow && r == value && arg == src && dst == result && join == target && dst /= src && L.not (IM.findWithDefault True slow shared)
                      then case guardTest src dst split join test of
                        Nothing -> keep
                        Just code ->
                          let call = Call [(r, rt)] (Symbol fn) [(ty, Reg (VInt dst))]
                              done = Parallel [(VInt dst, Reg (VInt value))]
                           in go (MachineBlock label code [join, slow] : MachineBlock slow [call, done, Native (AB join)] [join] : acc) more
                      else keep
                MachineBlock split [Parallel [(VInt dst, Reg (VInt src))], Native (AB join)] _
                  : MachineBlock label test [edgeId, fallback]
                  : more ->
                    -- A private success block cannot dominate this
                    -- reservation or the failure edge. Its raw parameter
                    -- has no old value to preserve, so define it here.
                    if edgeId < 0 && edgeId == split && src == split && L.not (IM.findWithDefault True join shared)
                      then case L.reverse test of
                        Bump (VInt t) bytes mask y n : prefix ->
                          if t == src && y == split && n == fallback
                            then
                              let suffix = [Bump (VInt dst) bytes mask join n]
                                  code = L.foldlStrict (\xs i -> i : xs) suffix prefix
                               in go (MachineBlock label code [join, n] : acc) more
                            else keep
                        _ -> keep
                      else keep
                _ -> keep
   in go [] blocks

-- A register copy does not create an extra GC root. Both names hold
-- the same bits, and the surviving interval acquires every use of the
-- removed definition, including uses on edges and after calls.
data Aliases = Aliases !(IntMap Int)

aliasOf :: LowInst -> Maybe (Int, Int)
aliasOf i = case i of
  LCopy d _ (LReg v) -> Just (d, v)
  LUnary d dest (LBitcast src) (LReg v) ->
    if bitWidth src == bitWidth dest && isDouble src == isDouble dest
      then Just (d, v)
      else Nothing
  -- Every narrow definition writes a W register. Calls and function
  -- inputs are explicitly normalized at the ABI boundary. The X view
  -- of an unsigned narrow result is therefore already zero extended.
  LUnary d dest (LZExt src) (LReg v) ->
    if bitWidth src < bitWidth dest && L.not (isDouble dest) then Just (d, v) else Nothing
  LBin d LPtr LAdd (LReg v) (LImm 0) -> Just (d, v)
  _ -> Nothing

remember :: Aliases -> LowInst -> Aliases
remember aliases i = case aliasOf i of
  Nothing -> aliases
  Just (d, v) ->
    -- Valid LowIR permits any block ordering. Only collapse references
    -- to lower ids, so even malformed inputs cannot create a cycle.
    if v >= d
      then aliases
      else case aliases of
        Aliases table -> Aliases (IM.insert d (IM.findWithDefault v v table) table)

resolve :: Aliases -> LowValue -> LowValue
resolve aliases x = case x of
  LReg v -> case aliases of
    Aliases table -> case IM.lookup v table of
      Just n -> resolve aliases (LReg n)
      Nothing -> x
  _ -> x

-- Pre-Alloc multi-element Parallel producer redirection:
-- When pure single-def instructions immediately precede a Parallel within a
-- basic block and produce single-use temporaries consumed only by that
-- Parallel, write directly into each Parallel destination (without crossing
-- any call/bump/control barrier or read/write hazard on the destination).
data CandScan = CandScan !IntSet !IntSet

data UseTrack = UseTrack !IntSet !IntSet

data PullCtx = PullCtx !IntSet !IntSet

data PullState = PullState ![(A64Reg, Operand)] !IntSet ![MachineInst]

maxParallelPull :: Int
maxParallelPull = 64

withinPullLimit :: Int -> [(A64Reg, Operand)] -> Bool
withinPullLimit n xs =
  seq
    n
    ( case xs of
        [] -> True
        _ : more -> if n <= 0 then False else withinPullLimit (n - 1) more
    )

insertRegId :: IntSet -> A64Reg -> IntSet
insertRegId set r = case virtualId r of
  Just v -> let s1 = IS.insert v set in seq s1 s1
  Nothing -> set

addInstRegs :: IntSet -> MachineInst -> IntSet
addInstRegs set inst = case operands inst of
  (reads, writes) ->
    let s1 = L.foldlStrict insertRegId set reads
     in L.foldlStrict insertRegId s1 writes

isPullBarrier :: MachineInst -> Bool
isPullBarrier inst = case inst of
  Call _ _ _ -> True
  Bump _ _ _ _ _ -> True
  FrameIndex _ _ _ -> True
  Parallel _ -> True
  Tail _ _ -> True
  Return _ -> True
  Native op -> case op of
    AB _ -> True
    ACond _ _ -> True
    ACBZ _ _ -> True
    ACBNZ _ _ -> True
    ATBZ _ _ _ -> True
    ATBNZ _ _ _ -> True
    ABrk _ -> True
    _ -> False
  _ -> False

redirectableDef :: MachineInst -> Maybe (A64Reg, A64Reg -> MachineInst)
redirectableDef inst = case inst of
  Constant d n -> Just (d, \dst -> Constant dst n)
  Native op -> case shape op of
    Define d f -> Just (d, \dst -> Native (f dst))
    Unary d a f -> Just (d, \dst -> Native (f dst a))
    Binary d a b f -> Just (d, \dst -> Native (f dst a b))
    Ternary d a b c f -> Just (d, \dst -> Native (f dst a b c))
    _ -> Nothing
  _ -> Nothing

findMoveFor :: Int -> A64Reg -> [(A64Reg, Operand)] -> Maybe (A64Reg, [(A64Reg, Operand)])
findMoveFor srcId srcReg moves = go [] moves
  where
    go acc rem = case rem of
      [] -> Nothing
      pair@(dstReg, srcOp) : more -> case srcOp of
        Reg s -> case virtualId s of
          Just sid ->
            if sid == srcId && floating dstReg == floating srcReg && word32 dstReg == word32 srcReg
              then Just (dstReg, L.foldlStrict (\xs x -> x : xs) more acc)
              else go (pair : acc) more
          Nothing -> go (pair : acc) more
        _ -> go (pair : acc) more

dstSafeInMoves :: Int -> [(A64Reg, Operand)] -> Bool
dstSafeInMoves dstId moves = case moves of
  [] -> True
  (d, srcOp) : more ->
    let conflictDst = case virtualId d of
          Just v -> v == dstId
          Nothing -> False
        conflictSrc = case srcOp of
          Reg s -> case virtualId s of
            Just v -> v == dstId
            Nothing -> False
          _ -> False
     in if conflictDst || conflictSrc then False else dstSafeInMoves dstId more

pullIntoParallel :: PullCtx -> PullState -> [MachineInst] -> [MachineInst]
pullIntoParallel ctx@(PullCtx singleUse frameIds) (PullState remMoves blocked skipped) revPrefix =
  let finish =
        let withSkipped = L.foldlStrict (\xs x -> x : xs) revPrefix skipped
         in if L.null remMoves then withSkipped else Parallel remMoves : withSkipped
   in if L.null remMoves
        then finish
        else case revPrefix of
          [] -> finish
          inst : earlier ->
            if isPullBarrier inst
              then finish
              else case redirectableDef inst of
                Just (srcReg, mkNew) -> case virtualId srcReg of
                  Just srcId ->
                    if IS.member srcId singleUse
                      then case findMoveFor srcId srcReg remMoves of
                        Just (dstReg, restMoves) -> case virtualId dstReg of
                          Just dstId ->
                            if L.not (IS.member dstId frameIds)
                              && L.not (IS.member dstId blocked)
                              && dstSafeInMoves dstId restMoves
                              then
                                let inst' = mkNew dstReg
                                    blocked' = addInstRegs blocked inst'
                                    skipped' = case inst' of
                                      Native (AMov d a) -> if isSelfCopy (d, Reg a) then skipped else inst' : skipped
                                      Native (AFMov d a) -> if isSelfCopy (d, Reg a) then skipped else inst' : skipped
                                      _ -> inst' : skipped
                                 in seq restMoves (seq blocked' (seq skipped' (pullIntoParallel ctx (PullState restMoves blocked' skipped') earlier)))
                              else
                                let blocked' = addInstRegs blocked inst
                                 in seq blocked' (pullIntoParallel ctx (PullState remMoves blocked' (inst : skipped)) earlier)
                          Nothing ->
                            let blocked' = addInstRegs blocked inst
                             in seq blocked' (pullIntoParallel ctx (PullState remMoves blocked' (inst : skipped)) earlier)
                        Nothing ->
                          let blocked' = addInstRegs blocked inst
                           in seq blocked' (pullIntoParallel ctx (PullState remMoves blocked' (inst : skipped)) earlier)
                      else
                        let blocked' = addInstRegs blocked inst
                         in seq blocked' (pullIntoParallel ctx (PullState remMoves blocked' (inst : skipped)) earlier)
                  Nothing ->
                    let blocked' = addInstRegs blocked inst
                     in seq blocked' (pullIntoParallel ctx (PullState remMoves blocked' (inst : skipped)) earlier)
                Nothing ->
                  let blocked' = addInstRegs blocked inst
                   in seq blocked' (pullIntoParallel ctx (PullState remMoves blocked' (inst : skipped)) earlier)

coalesceParallel :: [MachineBlock] -> [MachineBlock]
coalesceParallel blocks =
  let scanMoves cands moves =
        L.foldlStrict
          ( \s (_, op) -> case op of
              Reg r -> insertRegId s r
              _ -> s
          )
          cands
          moves
      scanBody hasPrev acc@(CandScan cands frames) insts = case insts of
        [] -> acc
        inst : more -> case inst of
          FrameIndex d _ _ ->
            let frames' = insertRegId frames d
             in seq frames' (scanBody True (CandScan cands frames') more)
          Parallel moves ->
            if hasPrev && withinPullLimit maxParallelPull moves
              then
                let cands' = scanMoves cands moves
                 in seq cands' (scanBody True (CandScan cands' frames) more)
              else scanBody True acc more
          _ -> scanBody True acc more
      CandScan candSrcs frameIds =
        L.foldlStrict (\acc (MachineBlock _ body _) -> scanBody False acc body) (CandScan IS.empty IS.empty) blocks
   in if IS.null candSrcs
        then blocks
        else
          let trackReg acc@(UseTrack once many) r = case virtualId r of
                Just v ->
                  if IS.member v candSrcs
                    then
                      if IS.member v once
                        then let m1 = IS.insert v many in seq m1 (UseTrack once m1)
                        else let o1 = IS.insert v once in seq o1 (UseTrack o1 many)
                    else acc
                Nothing -> acc
              trackInst acc inst = L.foldlStrict trackReg acc (L.fst (operands inst))
              UseTrack once many =
                L.foldlStrict (\acc (MachineBlock _ body _) -> L.foldlStrict trackInst acc body) (UseTrack IS.empty IS.empty) blocks
              singleUse = IS.difference once many
           in if IS.null singleUse
                then blocks
                else
                  let ctx = PullCtx singleUse frameIds
                      rewriteBody revAcc insts =
                        seq
                          revAcc
                          ( case insts of
                              [] -> L.reverse revAcc
                              Parallel moves : more ->
                                if L.null revAcc || L.not (withinPullLimit maxParallelPull moves)
                                  then rewriteBody (Parallel moves : revAcc) more
                                  else rewriteBody (pullIntoParallel ctx (PullState moves IS.empty []) revAcc) more
                              inst : more -> rewriteBody (inst : revAcc) more
                          )
                      rewriteBlock (MachineBlock label body succs) = MachineBlock label (rewriteBody [] body) succs
                   in L.map rewriteBlock blocks

selectFunction :: LowFunction -> Either String MachineFunction
selectFunction (LowFunction name _ params result blocks) =
  case blocks of
    [] -> Left "function without an entry block"
    LowBlock first [] _ _ : _ ->
      let scan state (LowBlock _ _ body _) = L.foldlStrict remember state body
          aliases = L.foldlStrict scan (Aliases IM.empty) blocks
          labels = IM.fromList (L.map (\block@(LowBlock n _ _ _) -> (n, block)) blocks)
          context = Context aliases labels name first params result (L.not (L.any hasFrame blocks))
       in if IM.size labels /= L.length blocks
            then Left "duplicate block"
            else case L.foldEither (appendBlock context) (Built (0 - 1) []) blocks of
              Left err -> Left err
              Right (Built _ rev) -> Right (MachineFunction name params result (coalesceParallel (guardedCopies rev)))
    _ -> Left "entry block has edge parameters"
