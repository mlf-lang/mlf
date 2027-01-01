-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Select where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.LinearScan (SignedDivPlan (..), planSignedDiv64, shareFPLiterals)
import Bootstrap.NCG.X86_64.Machine
import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

data Input = Input X64Reg [MachineInst]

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
        Symbol name -> Input d [Address d name]

-- Narrow types (i1, i8, i16) are canonically zero-extended in VE registers.
-- Signed operations sign-extend them to 32-bit first.
signedInput :: Int -> LowType -> LowValue -> Input
signedInput tmp ty x =
  let a = input tmp ty x
      w = bitWidth ty
      d = VE (tmp - 1)
      t = VE (tmp - 2)
   in if w >= 32
        then a
        else case a of
          Input r code ->
            if w == 8
              then Input d (L.append code [Unary MSExt8 d r])
              else
                if w == 16
                  then Input d (L.append code [Unary MSExt16 d r])
                  else Input d (L.append code [ShiftImm MShl t r 31, ShiftImm MSar d t 31])

extendView :: X64Reg -> X64Reg
extendView r = case r of
  VE v -> VInt v
  _ -> r

narrowView :: X64Reg -> X64Reg
narrowView r = case r of
  VInt v -> VE v
  _ -> r

validImm :: LowType -> Int -> Bool
validImm ty n =
  if bitWidth ty == 64
    then fitsImm32 n
    else n >= (0 - 2147483648) && n <= 4294967295

immediateBin :: LowBin -> LowType -> X64Reg -> X64Reg -> LowValue -> Maybe MachineInst
immediateBin op ty d a value =
  let bits = bitWidth ty
   in case value of
        LImm n ->
          let imm = if bits == 64 then n else mask ty n
              alu mOp = if validImm ty imm then Just (AluImm mOp d a imm) else Nothing
              shift mOp = if n >= 0 && n < bits then Just (ShiftImm mOp d a n) else Nothing
           in case op of
                LAdd -> alu MAdd
                LSub -> alu MSub
                LMul -> alu MMul
                LAnd -> alu MAnd
                LOr -> alu MOr
                LXor -> alu MXor
                LShl -> shift MShl
                LLShr -> shift MShr
                LAShr -> shift MSar
                _ -> Nothing
        _ -> Nothing

truncNarrow :: Int -> X64Reg -> X64Reg -> [MachineInst]
truncNarrow w result d =
  if w == 8
    then [Unary MTrunc8 result d]
    else if w == 16 then [Unary MTrunc16 result d] else [AluImm MAnd result d 1]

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
      d = if needsMask then VE (tmp - 5) else result
      at = case op of
        LSDiv -> signedInput
        LSRem -> signedInput
        LAShr -> signedInput
        _ -> input
      bt = case op of
        LSDiv -> signedInput
        LSRem -> signedInput
        _ -> input
      finish = if needsMask then truncNarrow w result d else []
      commutativeImm = case op of
        LAdd -> True
        LMul -> True
        LAnd -> True
        LOr -> True
        LXor -> True
        _ -> False
      encodableImm val = case val of
        LImm n -> validImm ty (if w == 64 then n else mask ty n)
        _ -> False
   in if commutativeImm && L.not (encodableImm y) && encodableImm x
        then case input tmp ty y of
          Input b cb -> case immediateBin op ty d b x of
            Just i -> L.append cb (i : finish)
            Nothing -> case input (tmp - 3) ty x of
              Input a ca ->
                let mOp = case op of
                      LAdd -> MAdd
                      LMul -> MMul
                      LAnd -> MAnd
                      LOr -> MOr
                      _ -> MXor
                 in L.append cb (L.append ca (Alu mOp d a b : finish))
        else case at tmp ty x of
          Input a ca ->
            L.append
              ca
              ( case immediateBin op ty d a y of
                  Just i -> i : finish
                  Nothing -> case bt (tmp - 3) ty y of
                    Input b cb ->
                      let emit i = i : finish
                       in L.append
                            cb
                            ( case op of
                                LAdd -> emit (Alu MAdd d a b)
                                LSub -> emit (Alu MSub d a b)
                                LMul -> emit (Alu MMul d a b)
                                LSDiv -> emit (DivRem MDivQuot d a b)
                                LSRem -> emit (DivRem MDivRem d a b)
                                LAnd -> emit (Alu MAnd d a b)
                                LOr -> emit (Alu MOr d a b)
                                LXor -> emit (Alu MXor d a b)
                                LShl -> emit (ShiftVar MShl d a b)
                                LAShr -> emit (ShiftVar MSar d a b)
                                LLShr -> emit (ShiftVar MShr d a b)
                                LFAdd -> emit (FAlu MFAdd d a b)
                                LFSub -> emit (FAlu MFSub d a b)
                                LFMul -> emit (FAlu MFMul d a b)
                                LFDiv -> emit (FAlu MFDiv d a b)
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

intCondition :: LowCmp -> Cond
intCondition op = case op of
  LEq -> CE
  LNe -> CNE
  LSLt -> CL
  LSLe -> CLE
  LSGt -> CG
  LSGe -> CGE
  LULt -> CB
  LULe -> CBE
  LUGt -> CA
  LUGe -> CAE
  LFOEq -> CE
  LFOLt -> CA

comparison :: Int -> Int -> LowType -> LowCmp -> LowValue -> LowValue -> [MachineInst]
comparison tmp dst ty op x y =
  let d = VE dst
   in if isDouble ty
        then case input tmp LF64 x of
          Input a ca -> case input (tmp - 1) LF64 y of
            Input b cb ->
              let isEq = case op of
                    LFOEq -> True
                    _ -> False
               in L.append ca (L.append cb [FCmp isEq d a b])
        else
          let signed = case op of
                LSLt -> True
                LSLe -> True
                LSGt -> True
                LSGe -> True
                _ -> False
              readValue = if signed then signedInput else input
              cond = intCondition op
              immOK = bitWidth ty >= 32 || L.not signed
              encodableCmpImm val = case val of
                LImm n ->
                  let imm = if bitWidth ty == 64 then n else mask ty n
                   in if immOK && validImm ty imm then Just imm else Nothing
                _ -> Nothing
           in case encodableCmpImm y of
                Just imm -> case readValue tmp ty x of
                  Input a ca -> L.append ca [ICmpImm cond d a imm]
                Nothing -> case encodableCmpImm x of
                  Just imm -> case readValue tmp ty y of
                    Input b cb -> L.append cb [ICmpImm (intCondition (commuteCmp op)) d b imm]
                  Nothing -> case readValue tmp ty x of
                    Input a ca -> case readValue (tmp - 3) ty y of
                      Input b cb -> L.append ca (L.append cb [ICmp cond d a b])

overflow :: Int -> Int -> Int -> LowBin -> LowValue -> LowValue -> Either String [MachineInst]
overflow tmp dst flag op x y =
  let d = VInt dst
      f = VE flag
      mOp = case op of
        LAdd -> Right MOAdd
        LSub -> Right MOSub
        LMul -> Right MOMul
        _ -> Left "expected signed add, subtract or multiply with overflow"
   in case mOp of
        Left err -> Left err
        Right kind ->
          let comm = case kind of
                MOSub -> False
                _ -> True
              normal = case input tmp LI64 x of
                Input a ca -> case input (tmp - 1) LI64 y of
                  Input b cb -> Right (L.append ca (L.append cb [Overflow kind d f a b]))
           in case y of
                LImm n ->
                  if fitsImm32 n
                    then case input tmp LI64 x of
                      Input a ca -> Right (L.append ca [OverflowImm kind d f a n])
                    else normal
                _ -> case x of
                  LImm n ->
                    if comm && fitsImm32 n
                      then case input tmp LI64 y of
                        Input b cb -> Right (L.append cb [OverflowImm kind d f b n])
                      else normal
                  _ -> normal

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
              t2 = virtual ty (tmp - 2)
              wEff = if w == 64 then 64 else 32
              view = if w == 64 then extendView a else narrowView a
              narrowFinish r = if w < 32 then truncNarrow w d r else []
              extOps = case op of
                LClz ->
                  if w < 32
                    then [Unary MClz pre a, AluImm MSub d pre (32 - w)]
                    else [Unary MClz d a]
                LCtz ->
                  if w < 32
                    then [AluImm MOr pre a (shiftLInt 1 w), Unary MCtz d pre]
                    else [Unary MCtz d a]
                LPopCount -> [Unary MPopCount d a]
                LByteSwap -> [Unary MByteSwap d a]
                LSIToFP -> [Unary MSIToFP d a]
                LFSqrt -> [Unary MFSqrt d a]
                LZExt _ ->
                  if bits == 1
                    then [AluImm MAnd d view 1]
                    else
                      if bits == 8
                        then [Unary MZExt8 d a]
                        else
                          if bits == 16
                            then [Unary MZExt16 d a]
                            else [Unary MZExt32 d a]
                LSExt _ ->
                  let target = if w < 32 then pre else d
                      sign =
                        if bits == 1
                          then [ShiftImm MShl t2 view (wEff - 1), ShiftImm MSar target t2 (wEff - 1)]
                          else
                            if bits == 8
                              then [Unary MSExt8 target a]
                              else
                                if bits == 16
                                  then [Unary MSExt16 target a]
                                  else [Unary MSExt32 target a]
                   in L.append sign (narrowFinish target)
                LTrunc _ ->
                  if w == 1
                    then [AluImm MAnd d (narrowView a) 1]
                    else
                      if w == 8
                        then [Unary MTrunc8 d a]
                        else
                          if w == 16
                            then [Unary MTrunc16 d a]
                            else if bits == 64 then [Unary MTrunc32 d a] else [Native (XMov d a)]
                LBitcast _ ->
                  if isDouble ty && L.not (isDouble src)
                    then [Unary MBitcastGPToFP d a]
                    else
                      if L.not (isDouble ty) && isDouble src
                        then [Unary MBitcastFPToGP d a]
                        else
                          if isDouble ty
                            then [Native (XMovSD d a)]
                            else [Native (XMov d a)]
           in L.append code extOps

address :: Int -> LowValue -> Int -> (X64Reg -> Int -> [MachineInst]) -> [MachineInst]
address tmp base offset emit =
  case input tmp LPtr base of
    Input b code ->
      let r = VInt (tmp - 1)
          d = VInt (tmp - 2)
       in L.append
            code
            ( if fitsImm32 offset
                then emit b offset
                else Constant r offset : Alu MAdd d b r : emit d 0
            )

data Body = Body !Int [MachineInst]

single :: Body -> MachineInst -> Either String Body
single (Body tmp acc) op = Right (Body tmp (op : acc))

afterInput :: Int -> X64Reg -> Int
afterInput tmp reg = case virtualId reg of
  Just v -> if v <= tmp then v - 1 else tmp - 6
  Nothing -> tmp - 6

expand :: Body -> [MachineInst] -> Either String Body
expand body@(Body tmp acc) code = case code of
  [] -> Right body
  [op] -> single body op
  [first@(Constant r _), last] -> Right (Body (afterInput tmp r) (last : first : acc))
  [first@(Address r _), last] -> Right (Body (afterInput tmp r) (last : first : acc))
  _ -> Right (Body (tmp - 6) (L.foldlStrict (\xs x -> x : xs) acc code))

selectDiv :: Body -> Int -> LowValue -> Int -> Bool -> Either String Body
selectDiv body@(Body tmp _) dst x d rem = case planSignedDiv64 d of
  Nothing -> expand body (binary tmp dst LI64 (if rem then LSRem else LSDiv) x (LImm d))
  Just plan -> Right (constantDiv body (VInt dst) x d rem plan)

-- Every instruction before the result defines one fresh register.
-- Thread the first unused id through optional steps; in particular an
-- immediate dividend and a full-width remainder can exceed expand's six.
constantDiv :: Body -> X64Reg -> LowValue -> Int -> Bool -> SignedDivPlan -> Body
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
          DivOne -> if rem then Body tmp (Constant dst 0 : acc) else finish begin (Native (XMov dst a))
          DivPow2 k neg ->
            let sign = if k == 1 then begin else step begin (\r -> ShiftImm MSar r a 63)
                bias = step sign (\r -> ShiftImm MShr r (if k == 1 then a else lastReg sign) (64 - k))
                biased = step bias (\r -> Alu MAdd r a (lastReg bias))
                t = lastReg biased
                divide r = ShiftImm MSar r t k
             in if rem
                  then
                    let prod =
                          if k <= 31
                            then step biased (\r -> AluImm MAnd r t (0 - shiftLInt 1 k))
                            else let q = step biased divide in step q (\r -> ShiftImm MShl r (lastReg q) k)
                     in finish prod (Alu MSub dst a (lastReg prod))
                  else
                    if neg
                      then
                        let q = step biased divide
                            zero = step q (\r -> Constant r 0)
                         in finish zero (Alu MSub dst (lastReg zero) (lastReg q))
                      else finish biased (divide dst)
          DivMagic magic shift fix ->
            let m = step begin (\r -> Constant r magic)
                hi = step m (\r -> DivRem MDivSMulH r a (lastReg m))
                fixed = if fix == 0 then hi else step hi (\r -> Alu (if fix > 0 then MAdd else MSub) r (lastReg hi) a)
                shifted = if shift == 0 then fixed else step fixed (\r -> ShiftImm MSar r (lastReg fixed) shift)
                s = lastReg shifted
                sign = step shifted (\r -> ShiftImm MShr r s 63)
                quotient r = Alu MAdd r s (lastReg sign)
             in if rem
                  then
                    let q = step sign quotient
                        prod =
                          if fitsImm32 d
                            then step q (\r -> AluImm MMul r (lastReg q) d)
                            else
                              let dv = step q (\r -> Constant r d)
                               in step dv (\r -> Alu MMul r (lastReg q) (lastReg dv))
                     in finish prod (Alu MSub dst a (lastReg prod))
                  else finish sign (quotient dst)

selectInst :: Aliases -> Body -> LowInst -> Either String Body
selectInst aliases body@(Body tmp _) i = case i of
  LCopy dst ty x ->
    let d = virtual ty dst
     in single
          body
          ( case operand ty (resolve aliases x) of
              Reg a -> Native (if isDouble ty then XMovSD d a else XMov d a)
              Literal n -> Constant d n
              Symbol name -> Address d name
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
            expand body (L.append cp (L.append ca (L.append cb [SelectVal (virtual ty dst) p a b])))
  LUnary dst ty op x -> expand body (unary tmp dst ty op (resolve aliases x))
  LOverflow dst flag op x y -> case overflow tmp dst flag op (resolve aliases x) (resolve aliases y) of
    Left err -> Left err
    Right code -> expand body code
  LLoad dst ty base offset ->
    let d = virtual ty dst
        w = bitWidth ty
        ptr = resolve aliases base
        load b n = Load w d b n
        normal = expand body (address tmp ptr offset (\b n -> [load b n]))
     in if w == 1
          then expand body (address tmp ptr offset (\b n -> [Load 8 (VE (tmp - 3)) b n, AluImm MAnd d (VE (tmp - 3)) 1]))
          else case ptr of
            LReg v -> if fitsImm32 offset then single body (load (VInt v) offset) else normal
            _ -> normal
  LStore ty x base offset ->
    let w = if bitWidth ty == 1 then 8 else bitWidth ty
        ptr = resolve aliases base
        resolvedX = resolve aliases x
        normal = case input tmp ty resolvedX of
          Input a code ->
            let store b n = Store w a b n
                fallback = expand body (L.append code (address (tmp - 1) ptr offset (\b n -> [store b n])))
             in case (ptr, code) of
                  (LReg v, []) -> if fitsImm32 offset then single body (store (VInt v) offset) else fallback
                  _ -> fallback
     in case operand ty resolvedX of
          Literal imm ->
            if fitsStoreImm w imm
              then case ptr of
                LReg v ->
                  if fitsImm32 offset
                    then single body (StoreImm w (VInt v) offset imm)
                    else expand body (address tmp ptr offset (\b n -> [StoreImm w b n imm]))
                _ -> expand body (address tmp ptr offset (\b n -> [StoreImm w b n imm]))
              else normal
          _ -> normal
  LAlloca dst bytes align -> single body (FrameIndex (VInt dst) bytes align)
  LCall results fn args -> single body (Call results (operand LPtr (resolve aliases fn)) (L.map (argument aliases) args))

data Context = Context Aliases (IntMap LowBlock) String Int [(Int, LowType)] [LowType] Bool

data EdgePlan = EdgePlan Int [MachineBlock]

data Exit = Exit [MachineInst] [Int] [MachineBlock] Int

copy :: (Int, LowType) -> LowValue -> (X64Reg, Operand)
copy (dst, ty) x = (virtual ty dst, operand ty x)

isSelfCopy :: (X64Reg, Operand) -> Bool
isSelfCopy (dst, src) = case src of
  Reg s -> case (virtualId dst, virtualId s) of
    (Just a, Just b) -> a == b && floating dst == floating s && word32 dst == word32 s
    _ -> False
  _ -> False

dropSelfCopies :: [(X64Reg, Operand)] -> [(X64Reg, Operand)]
dropSelfCopies = go []
  where
    go acc xs = case xs of
      [] -> L.reverse acc
      p : more -> if isSelfCopy p then go acc more else go (p : acc) more

copies :: IntMap LowBlock -> LowEdge -> Either String [(X64Reg, Operand)]
copies params (LowEdge target values) = case IM.lookup target params of
  Nothing -> Left ("unknown block " ++ showInt target)
  Just (LowBlock _ bindings _ _) ->
    if L.length bindings == L.length values
      then Right (dropSelfCopies (L.zipWith copy bindings values))
      else Left ("incorrect edge arity at block " ++ showInt target)

edge :: IntMap LowBlock -> Int -> LowEdge -> Either String EdgePlan
edge params fresh e = case e of
  LowEdge target _ -> case copies params e of
    Left err -> Left err
    Right [] -> Right (EdgePlan target [])
    Right moves -> Right (EdgePlan fresh [MachineBlock fresh [Parallel moves, Native (XJmp target)] [target]])

data Cases = Cases [MachineInst] [Int] [MachineBlock] Int

-- Strictly tail-recursive switch lowering (reverse accumulation then reverse)
-- so large LSwitch dispatch tables never grow the native 8 MiB C stack.
selectCases :: IntMap LowBlock -> Int -> LowType -> X64Reg -> [(Int, LowEdge)] -> LowEdge -> Either String Cases
selectCases params startTmp ty a arms fallback = go startTmp [] [] [] arms
  where
    appendRev acc xs = L.foldlStrict (\ys y -> y : ys) acc xs
    go tmp revCode revSuccs revBlocks remaining =
      seq
        tmp
        ( seq
            revCode
            ( seq
                revSuccs
                ( seq
                    revBlocks
                    ( case remaining of
                        [] -> case edge params tmp fallback of
                          Left err -> Left err
                          Right (EdgePlan target blocks) ->
                            let finalCode = L.reverse (Native (XJmp target) : revCode)
                                finalSuccs = L.reverse (target : revSuccs)
                                finalBlocks = L.reverse (appendRev revBlocks blocks)
                             in Right (Cases finalCode finalSuccs finalBlocks (tmp - 1))
                        (key, e) : more -> case edge params tmp e of
                          Left err -> Left err
                          Right (EdgePlan target blocks) ->
                            let n = if bitWidth ty == 64 then key else mask ty key
                                b = virtual ty tmp
                                nextCode =
                                  if validImm ty n
                                    then JumpIfEqImm a n target : revCode
                                    else JumpIfEq a b target : Constant b n : revCode
                                nextSuccs = target : revSuccs
                                nextBlocks = appendRev revBlocks blocks
                             in go (tmp - 1) nextCode nextSuccs nextBlocks more
                    )
                )
            )
        )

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
            Right [] -> end [Native (XJmp target)] [target]
            Right moves -> end [Parallel moves, Native (XJmp target)] [target]
        LTryBump bytes maskBits yes no -> case (IM.lookup yes params, IM.lookup no params) of
          (Just success@(LowBlock _ [(r, LPtr)] _ _), Just (LowBlock _ [] _ _)) ->
            if validBumpInit bytes maskBits success
              then
                let temp = VInt tmp
                    transfer = MachineBlock tmp [Parallel [(VInt r, Reg temp)], Native (XJmp yes)] [yes]
                 in Right (Exit [Bump temp bytes maskBits tmp no] [tmp, no] [transfer] (tmp - 1))
              else Left "invalid nursery allocation or initializer"
          _ -> Left "invalid nursery bump edges"
        LBranch cond yes no -> case edge params tmp (mapped yes) of
          Left err -> Left err
          Right (EdgePlan a left) -> case edge params (tmp - 1) (mapped no) of
            Left err -> Left err
            Right (EdgePlan b right) -> case input tmp LI1 (val cond) of
              Input p code ->
                let next = if L.null right then if L.null left && L.null code then tmp else tmp - 1 else tmp - 2
                 in Right (Exit (L.append code [BranchNZ p a b]) [a, b] (L.append left right) next)
        LSwitch ty x arms fallback -> case input tmp ty (val x) of
          Input a initial ->
            case selectCases params (tmp - 1) ty a (L.map (\(key, e) -> (key, mapped e)) arms) (mapped fallback) of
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
                            then end [Native (XJmp entry)] [entry]
                            else end [Parallel moves, Native (XJmp entry)] [entry]
                    else regular
                _ -> regular
        LTrap -> end [Native XUd2] []

data Built = Built !Int [MachineBlock]

appendInst :: Aliases -> Body -> LowInst -> Either String Body
appendInst aliases body i = case aliasOf i of
  -- A fresh literal temporary was absent from the original alias scan.
  Just (d, v) -> if v >= 0 && v < d then Right body else selectInst aliases body i
  Nothing -> selectInst aliases body i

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
  let prepend tailOps ops = L.foldlStrict (\xs x -> x : xs) tailOps ops
      normal = prepend suffix rev
   in case suffix of
        [Return values] -> case rev of
          Call results target args : more ->
            if returned results values then prepend [Tail target args] more else normal
          _ -> normal
        [BranchNZ (VE f) ok failLbl] -> case rev of
          shiftOp@(ShiftImm MShr (VInt s) (VInt h) 16) : cmpOp@(ICmpImm CE (VE f') (VInt d) 12) : andOp@(AluImm MAnd (VInt d') (VInt h') 239) : more ->
            if f == f' && d == d' && h == h' && s /= f && s /= d && s /= h
              then prepend [andOp, cmpOp, BranchNZ (VE f) ok failLbl] (shiftOp : more)
              else normal
          _ -> normal
        _ -> normal

appendBlock :: Context -> Built -> LowBlock -> Either String Built
appendBlock context@(Context aliases _ _ _ _ _ _) (Built tmp rev) (LowBlock label _ body term) =
  let (start, shared) = shareFPLiterals (\n -> n /= 0) tmp body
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

-- A common diamond forwards one value on the fast path and replaces it
-- by a unary call's result otherwise. Copy to the join parameter before
-- the tag test; the slow arm has no other predecessor and overwrites the
-- parameter before the join. No call or load moves across the branch.
guardTest :: Int -> Int -> Int -> Int -> Int -> [MachineInst] -> Maybe [MachineInst]
guardTest src dst edgeLabel slow join body = case L.reverse body of
  BranchNZ (VE t) a b : cmp@(ICmpImm _ (VE flag) (VInt n) 0) : op@(AluImm MAnd (VInt d) (VInt x) maskBits) : before ->
    let copyValue = Parallel [(VInt dst, Reg (VInt src))]
        branch =
          if a == edgeLabel && b == slow
            then Just (BranchNZ (VE t) join slow)
            else
              if a == slow && b == edgeLabel
                then Just (BranchNZ (VE t) slow join)
                else Nothing
        build prefix ops br =
          let suffix = copyValue : L.append ops [cmp, br]
           in Just (L.foldlStrict (\xs i -> i : xs) suffix prefix)
     in case branch of
          Nothing -> Nothing
          Just br ->
            if d /= n || flag /= t || d == dst || flag == dst || dst == src
              then Nothing
              else
                if x == src
                  then build before [AluImm MAnd (VInt d) (VInt dst) maskBits] br
                  else case before of
                    Native (XMov (VInt cast) (VInt src')) : prefix ->
                      if cast == x && cast /= dst && src' == src
                        then build prefix [Native (XMov (VInt cast) (VInt dst)), op] br
                        else Nothing
                    _ -> Nothing
  _ -> Nothing

-- Collapse private nursery reservation split-edges and tag-test diamond
-- split-edges when the target/slow block has no other predecessor.
guardedCopies :: [MachineBlock] -> [MachineBlock]
guardedCopies blocks =
  let note index target = if target < 0 then index else IM.insertWith (\_ _ -> True) target False index
      record index (MachineBlock _ _ succs) = L.foldlStrict note index succs
      shared = L.foldlStrict record IM.empty blocks
      go acc pending =
        seq
          acc
          ( case pending of
              [] -> acc
              first : rest ->
                let keep = go (first : acc) rest
                 in case pending of
                      MachineBlock slow [Call [(r, rt)] (Symbol fn) [(ty, Reg (VInt arg))], Parallel [(VInt result, Reg (VInt value))], Native (XJmp target)] _
                        : MachineBlock split [Parallel [(VInt dst, Reg (VInt src))], Native (XJmp join)] _
                        : MachineBlock label test succs
                        : more ->
                          let newSuccs = case succs of
                                [sa, sb] ->
                                  if sa == split && sb == slow
                                    then Just [join, slow]
                                    else
                                      if sa == slow && sb == split
                                        then Just [slow, join]
                                        else Nothing
                                _ -> Nothing
                              wordOK t = L.not (isDouble t) && bitWidth t == 64
                           in case newSuccs of
                                Nothing -> keep
                                Just updatedSuccs ->
                                  if split
                                    < 0
                                    && r
                                    == value
                                    && arg
                                    == src
                                    && dst
                                    == result
                                    && join
                                    == target
                                    && dst
                                    /= src
                                    && wordOK ty
                                    && wordOK rt
                                    && L.not (IM.findWithDefault True slow shared)
                                    then case guardTest src dst split slow join test of
                                      Nothing -> keep
                                      Just code ->
                                        let call = Call [(r, rt)] (Symbol fn) [(ty, Reg (VInt dst))]
                                            done = Parallel [(VInt dst, Reg (VInt value))]
                                         in go (MachineBlock label code updatedSuccs : MachineBlock slow [call, done, Native (XJmp join)] [join] : acc) more
                                    else keep
                      MachineBlock split [Parallel [(VInt dst, Reg (VInt src))], Native (XJmp join)] _
                        : MachineBlock label test [edgeId, fallback]
                        : more ->
                          if edgeId < 0 && edgeId == split && src == split && L.not (IM.findWithDefault True join shared)
                            then case L.reverse test of
                              Bump (VInt t) bytes maskBits y n : prefix ->
                                if t == src && y == split && n == fallback
                                  then
                                    let suffix = [Bump (VInt dst) bytes maskBits join n]
                                        code = L.foldlStrict (\xs i -> i : xs) suffix prefix
                                     in go (MachineBlock label code [join, n] : acc) more
                                  else keep
                              _ -> keep
                            else keep
                      _ -> keep
          )
   in go [] blocks

data Aliases = Aliases !(IntMap Int)

aliasOf :: LowInst -> Maybe (Int, Int)
aliasOf i = case i of
  LCopy d _ (LReg v) -> Just (d, v)
  LUnary d dest (LBitcast src) (LReg v) ->
    if bitWidth src == bitWidth dest && isDouble src == isDouble dest
      then Just (d, v)
      else Nothing
  -- Narrow defs always write 32-bit E registers (auto zero-extended to 64 bits).
  LUnary d dest (LZExt src) (LReg v) ->
    if bitWidth src < bitWidth dest && L.not (isDouble dest) then Just (d, v) else Nothing
  LBin d LPtr LAdd (LReg v) (LImm 0) -> Just (d, v)
  _ -> Nothing

remember :: Aliases -> LowInst -> Aliases
remember aliases i = case aliasOf i of
  Nothing -> aliases
  Just (d, v) ->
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
-- any call/bump/clobber barrier or read/write hazard on the destination).
data CandScan = CandScan !IntSet !IntSet

data UseTrack = UseTrack !IntSet !IntSet

data PullCtx = PullCtx !IntSet !IntSet

data PullState = PullState ![(X64Reg, Operand)] !IntSet ![MachineInst]

maxParallelPull :: Int
maxParallelPull = 64

withinPullLimit :: Int -> [(X64Reg, Operand)] -> Bool
withinPullLimit n xs =
  seq
    n
    ( case xs of
        [] -> True
        _ : more -> if n <= 0 then False else withinPullLimit (n - 1) more
    )

insertRegId :: IntSet -> X64Reg -> IntSet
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
  DivRem _ _ _ _ -> True
  ShiftVar _ _ _ _ -> True
  Overflow _ _ _ _ _ -> True
  OverflowImm _ _ _ _ _ -> True
  FrameIndex _ _ _ -> True
  Parallel _ -> True
  BranchNZ _ _ _ -> True
  BranchOverflow _ _ _ _ _ _ -> True
  BranchOverflowImm _ _ _ _ _ _ -> True
  BranchCmp _ _ _ _ _ -> True
  BranchFCmp _ _ _ _ _ -> True
  BranchCmpImm _ _ _ _ _ -> True
  BranchTestImm _ _ _ _ _ -> True
  JumpIfEq _ _ _ -> True
  JumpIfEqImm _ _ _ -> True
  Tail _ _ -> True
  Return _ -> True
  Native op -> case op of
    XMov _ _ -> False
    XMovSD _ _ -> False
    XNop -> False
    _ -> True
  _ -> False

redirectableDef :: MachineInst -> Maybe (X64Reg, X64Reg -> MachineInst)
redirectableDef inst = case inst of
  Native op -> case op of
    XMov d a -> Just (d, \dst -> Native (XMov dst a))
    XMovSD d a -> Just (d, \dst -> Native (XMovSD dst a))
    _ -> Nothing
  Constant d n -> Just (d, \dst -> Constant dst n)
  Address d s -> Just (d, \dst -> Address dst s)
  Alu op d a b -> Just (d, \dst -> Alu op dst a b)
  AluImm op d a imm -> Just (d, \dst -> AluImm op dst a imm)
  ShiftImm op d a n -> Just (d, \dst -> ShiftImm op dst a n)
  FAlu op d a b -> Just (d, \dst -> FAlu op dst a b)
  Unary op d a -> Just (d, \dst -> Unary op dst a)
  ICmp cond d a b -> Just (d, \dst -> ICmp cond dst a b)
  ICmpImm cond d a imm -> Just (d, \dst -> ICmpImm cond dst a imm)
  FCmp isEq d a b -> Just (d, \dst -> FCmp isEq dst a b)
  SelectVal d p a b -> Just (d, \dst -> SelectVal dst p a b)
  SelectCmp cond d ca cb a b -> Just (d, \dst -> SelectCmp cond dst ca cb a b)
  SelectCmpImm cond d ca imm a b -> Just (d, \dst -> SelectCmpImm cond dst ca imm a b)
  SelectTestImm cond d ca imm a b -> Just (d, \dst -> SelectTestImm cond dst ca imm a b)
  Load w d base disp -> Just (d, \dst -> Load w dst base disp)
  _ -> Nothing

findMoveFor :: Int -> X64Reg -> [(X64Reg, Operand)] -> Maybe (X64Reg, [(X64Reg, Operand)])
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

dstSafeInMoves :: Int -> [(X64Reg, Operand)] -> Bool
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
                                      Native (XMov d a) -> if isSelfCopy (d, Reg a) then skipped else inst' : skipped
                                      Native (XMovSD d a) -> if isSelfCopy (d, Reg a) then skipped else inst' : skipped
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
selectFunction (LowFunction name isPublic params result blocks) =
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
              Right (Built _ rev) -> Right (MachineFunction name isPublic params result (coalesceParallel (guardedCopies rev)))
    _ -> Left "entry block has edge parameters"
