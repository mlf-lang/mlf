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
   in case at tmp ty x of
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
           in case readValue tmp ty x of
                Input a ca ->
                  let normal = case readValue (tmp - 3) ty y of
                        Input b cb -> L.append cb [ICmp cond d a b]
                   in L.append
                        ca
                        ( case y of
                            LImm n ->
                              let imm = if bitWidth ty == 64 then n else mask ty n
                               in if immOK && validImm ty imm
                                    then [ICmpImm cond d a imm]
                                    else normal
                            _ -> normal
                        )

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

copies :: IntMap LowBlock -> LowEdge -> Either String [(X64Reg, Operand)]
copies params (LowEdge target values) = case IM.lookup target params of
  Nothing -> Left ("unknown block " ++ showInt target)
  Just (LowBlock _ bindings _ _) ->
    if L.length bindings == L.length values
      then Right (L.zipWith copy bindings values)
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
                    then end [Parallel (L.zipWith copy formals (L.map (\(_, x) -> val x) args)), Native (XJmp entry)] [entry]
                    else regular
                _ -> regular
        LTrap -> end [Native XUd2] []

data Built = Built !Int [MachineBlock]

appendInst :: Aliases -> Body -> LowInst -> Either String Body
appendInst aliases body i = case aliasOf i of
  Just (d, v) -> if v < d then Right body else selectInst aliases body i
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
  case L.foldEither (appendInst aliases) (Body tmp []) body of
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
              Right (Built _ rev) -> Right (MachineFunction name isPublic params result (guardedCopies rev))
    _ -> Left "entry block has edge parameters"
