-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.KernelIR where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Structured, zero-GC, fully unboxed GPU intermediate representation.
-- Sits alongside LowIR under Bootstrap.Native, branching directly from
-- optimized Bootstrap.RuntimeIR.CoreExpr before CPU closure/nursery lowering.
data KAddrSpace
  = KDevice
  | KConstant
  | KThread

data KType
  = KVoid
  | KF32
  | KH16
  | KI32
  | KU32
  | KU8
  | KBool
  | KVec2
  | KVec3
  | KPackedVec3
  | KVec4
  | KUVec2
  | KHVec3
  | KHVec4
  | KHit
  | KBuffer KAddrSpace KType
  | KAccel
  | KMotionAccel
  | KTex2D
  | KTex3D

data KUnOp
  = KNeg
  | KNot
  | KSqrt
  | KAbs
  | KFloor
  | KSin
  | KCos
  | KExp
  | KLog
  | KLog2
  | KRound
  | KNorm
  | KLen
  | KIntToF32
  | KF32ToI32
  | KF32ToU32
  | KI32ToU32
  | KU32ToI32
  | KU32ToU8
  | KPackVec3
  | KUnpackVec3
  | KF32ToH16
  | KH16ToF32
  | KVec3ToHVec3
  | KHVec3ToVec3

data KBinOp
  = KAdd
  | KSub
  | KMul
  | KDiv
  | KMin
  | KMax
  | KPow
  | KDot
  | KCross
  | KMod
  | KAtan2
  | KBitAnd
  | KBitOr
  | KBitXor
  | KShl
  | KShr
  | KRem
  | KLt
  | KLe
  | KGt
  | KGe
  | KEq
  | KNe
  | KAnd
  | KOr

data KExpr
  = KVar Int
  | KParamRef String
  | KLitF32 Double
  | KLitI32 Int
  | KLitU32 Int
  | KLitBool Bool
  | KVecCtor KType [KExpr]
  | KSwizzle KExpr String
  | KUnOp KUnOp KExpr
  | KBinOp KBinOp KExpr KExpr
  | KClamp KExpr KExpr KExpr
  | KMix KExpr KExpr KExpr
  | KSmoothstep KExpr KExpr KExpr
  | KFma KExpr KExpr KExpr
  | KSelect KExpr KExpr KExpr
  | -- Analytic-gradient 3D FBM: returns float4(value, dFdx, dFdy, dFdz),
    -- avoiding 3x finite-difference Bump re-evaluation.
    KFbm3DGrad KExpr Int Double Double
  | -- Analytical normal perturbation from a scalar-field gradient.
    KBumpPerturb KExpr KExpr KExpr KExpr
  | KLoadBuf String KExpr
  | KSampleTex1D String KExpr
  | KSampleTex2D String KExpr
  | KSampleTex3D String KExpr
  | KSampleEnv2D String KExpr
  | -- Hardware/compute ray-triangle intersection returning KHit.
    KTraceRay String KExpr KExpr KExpr KExpr
  | -- Hardware/compute any-hit shadow occlusion query returning KBool.
    KTraceRayOccluded String KExpr KExpr KExpr KExpr
  | -- Hardware motion-blur ray-triangle intersection at shutter time in [0, 1].
    KTraceRayMotion String KExpr KExpr KExpr KExpr KExpr
  | KCall String [KExpr]

data KStmt
  = KLet Int KType KExpr
  | KVarDecl Int KType KExpr
  | KAssign Int KExpr
  | KIf KExpr [KStmt] [KStmt]
  | -- Bounded integer loop: for (int var = start; var < limit; ++var)
    KFor Int KExpr KExpr [KStmt]
  | -- Structured condition loop: while (cond) { ... }
    KWhile KExpr [KStmt]
  | KBreak
  | KStoreBuf String KExpr KExpr
  | KReturn (Maybe KExpr)

data KBinding
  = KBindBuffer String Int KAddrSpace KType Bool
  | KBindAccel String Int
  | KBindMotionAccel String Int
  | KBindTex2D String Int
  | KBindTex3D String Int

data KFunc = KFunc String [(Int, String, KType)] KType [KStmt]

data KKernel = KKernel String [KBinding] String [KStmt]

data KModule = KModule [KFunc] [KKernel]

data KStats = KStats !Int !Int !Int !Int

statsMaxLiveAcrossTrace :: KStats -> Int
statsMaxLiveAcrossTrace (KStats n _ _ _) = n

statsTraceCount :: KStats -> Int
statsTraceCount (KStats _ n _ _) = n

statsFbmGradCount :: KStats -> Int
statsFbmGradCount (KStats _ _ n _) = n

statsBranchCount :: KStats -> Int
statsBranchCount (KStats _ _ _ n) = n

-- Live variable entry at a KTraceRay / KTraceRayMotion suspension barrier:
-- (variable id, debug label, KType, 32-bit register slot count).
data LiveVarSlot = LiveVarSlot !Int String KType !Int

liveVarId :: LiveVarSlot -> Int
liveVarId (LiveVarSlot vid _ _ _) = vid

liveVarLabel :: LiveVarSlot -> String
liveVarLabel (LiveVarSlot _ lbl _ _) = lbl

liveVarType :: LiveVarSlot -> KType
liveVarType (LiveVarSlot _ _ ty _) = ty

liveVarSlots :: LiveVarSlot -> Int
liveVarSlots (LiveVarSlot _ _ _ slots) = slots

-- Per-trace-barrier liveness diagnostic:
-- (owner function/kernel name, acceleration structure name, total live 32-bit slots, live vars).
data TraceBarrier = TraceBarrier String String !Int [LiveVarSlot]

barrierOwner :: TraceBarrier -> String
barrierOwner (TraceBarrier owner _ _ _) = owner

barrierAccel :: TraceBarrier -> String
barrierAccel (TraceBarrier _ accel _ _) = accel

barrierTotalSlots :: TraceBarrier -> Int
barrierTotalSlots (TraceBarrier _ _ total _) = total

barrierLiveVars :: TraceBarrier -> [LiveVarSlot]
barrierLiveVars (TraceBarrier _ _ _ vars) = vars

typeCode :: KType -> Int
typeCode t = case t of
  KVoid -> 0
  KF32 -> 1
  KH16 -> 2
  KI32 -> 3
  KU32 -> 4
  KU8 -> 17
  KBool -> 5
  KVec2 -> 6
  KVec3 -> 7
  KPackedVec3 -> 18
  KVec4 -> 8
  KUVec2 -> 15
  KHVec3 -> 9
  KHVec4 -> 10
  KHit -> 11
  KBuffer _ _ -> 12
  KAccel -> 13
  KMotionAccel -> 16
  KTex2D -> 14
  KTex3D -> 19

sameAddrSpace :: KAddrSpace -> KAddrSpace -> Bool
sameAddrSpace a b = case a of
  KDevice -> case b of KDevice -> True; _ -> False
  KConstant -> case b of KConstant -> True; _ -> False
  KThread -> case b of KThread -> True; _ -> False

sameType :: KType -> KType -> Bool
sameType a b = case a of
  KBuffer sa ta -> case b of
    KBuffer sb tb -> sameAddrSpace sa sb && sameType ta tb
    _ -> False
  _ -> typeCode a == typeCode b

-- Approximate 32-bit register footprint per value type on Apple Silicon GPUs.
typeRegSlots :: KType -> Int
typeRegSlots t = case t of
  KVoid -> 0
  KF32 -> 1
  KH16 -> 1
  KI32 -> 1
  KU32 -> 1
  KU8 -> 1
  KBool -> 1
  KVec2 -> 2
  KVec3 -> 3
  KPackedVec3 -> 3
  KVec4 -> 4
  KUVec2 -> 2
  KHVec3 -> 2
  KHVec4 -> 2
  KHit -> 6
  KBuffer _ _ -> 2
  KAccel -> 2
  KMotionAccel -> 2
  KTex2D -> 2
  KTex3D -> 2

isNumericType :: KType -> Bool
isNumericType t = case t of
  KF32 -> True
  KH16 -> True
  KI32 -> True
  KU32 -> True
  KVec2 -> True
  KVec3 -> True
  KVec4 -> True
  KHVec3 -> True
  KHVec4 -> True
  _ -> False

isVectorType :: KType -> Bool
isVectorType t = case t of
  KVec2 -> True
  KVec3 -> True
  KVec4 -> True
  KHVec3 -> True
  KHVec4 -> True
  _ -> False

swizzleType :: KType -> String -> Maybe KType
swizzleType base field = case base of
  KHit ->
    if eqString field "hit"
      then Just KBool
      else
        if eqString field "t"
          then Just KF32
          else
            if eqString field "prim" || eqString field "inst"
              then Just KU32
              else
                if eqString field "bary"
                  then Just KVec2
                  else Nothing
  KVec2 -> vectorSwizzle 2 False field
  KVec3 -> vectorSwizzle 3 False field
  KVec4 -> vectorSwizzle 4 False field
  KUVec2 ->
    if eqString field "x" || eqString field "y"
      then Just KU32
      else Nothing
  KHVec3 -> vectorSwizzle 3 True field
  KHVec4 -> vectorSwizzle 4 True field
  _ -> Nothing

vectorSwizzle :: Int -> Bool -> String -> Maybe KType
vectorSwizzle width isHalf field =
  let len = stringLength field
      validChar c =
        c
          == 120
          || c
          == 121
          || (width >= 3 && c == 122)
          || (width >= 4 && c == 119)
      okChars i =
        if i >= len
          then True
          else validChar (stringCodeAt field i) && okChars (i + 1)
   in if len < 1 || len > 4 || L.not (okChars 0)
        then Nothing
        else case len of
          1 -> Just (if isHalf then KH16 else KF32)
          2 -> if isHalf then Nothing else Just KVec2
          3 -> Just (if isHalf then KHVec3 else KVec3)
          _ -> Just (if isHalf then KHVec4 else KVec4)

-- Lowering monad carrying fresh id supply and emitted statements in reverse order.
data LowerState = LowerState Int [KStmt]

data Lower a = Lower (LowerState -> Either String (a, LowerState))

runLower :: forall a. Lower a -> LowerState -> Either String (a, LowerState)
runLower (Lower f) s = f s

pureLower :: forall a. a -> Lower a
pureLower x = Lower (\s -> Right (x, s))

bindLower :: forall a b. Lower a -> (a -> Lower b) -> Lower b
bindLower m k =
  Lower
    ( \s -> case runLower m s of
        Left err -> Left err
        Right (v, s1) -> runLower (k v) s1
    )

instance Functor Lower where
  fmap f m = bindLower m (\v -> pureLower (f v))

instance Applicative Lower where
  pure = pureLower
  (<*>) mf ma = bindLower mf (\f -> bindLower ma (\a -> pureLower (f a)))

instance Monad Lower where
  (>>=) = bindLower

failLower :: forall a. String -> Lower a
failLower msg = Lower (\_ -> Left msg)

freshId :: Lower Int
freshId =
  Lower
    ( \(LowerState n stmts) ->
        let next = n + 1
         in seq next (Right (n, LowerState next stmts))
    )

emitStmt :: KStmt -> Lower ()
emitStmt stmt =
  Lower (\(LowerState n stmts) -> Right ((), LowerState n (stmt : stmts)))

captureBlock :: forall a. Lower a -> Lower (a, [KStmt])
captureBlock action =
  Lower
    ( \(LowerState n outer) ->
        case runLower action (LowerState n []) of
          Left err -> Left err
          Right (v, LowerState n1 inner) ->
            Right ((v, L.reverse inner), LowerState n1 outer)
    )

-- Environment for CoreExpr -> KernelIR lowering.
-- Tracks local unboxed values (by XName id) and bound parameters/buffers (by name).
data LowerEnv = LowerEnv (IntMap (KType, KExpr)) (Map String KType) (Map String ([KType], KType))

emptyLowerEnv :: LowerEnv
emptyLowerEnv = LowerEnv IM.empty M.empty M.empty

insertLocal :: Int -> KType -> KExpr -> LowerEnv -> LowerEnv
insertLocal vid ty expr (LowerEnv locals params funcs) =
  LowerEnv (IM.insert vid (ty, expr) locals) params funcs

insertParam :: String -> KType -> LowerEnv -> LowerEnv
insertParam name ty (LowerEnv locals params funcs) =
  LowerEnv locals (M.insert compareString name ty params) funcs

insertFuncSig :: String -> [KType] -> KType -> LowerEnv -> LowerEnv
insertFuncSig name args ret (LowerEnv locals params funcs) =
  LowerEnv locals params (M.insert compareString name (args, ret) funcs)

runtimeRepToKType :: IR.RuntimeRep -> Either String KType
runtimeRepToKType rep = case rep of
  IR.RepDouble -> Right KF32
  IR.RepInt -> Right KI32
  IR.RepBool -> Right KBool
  IR.RepPtr -> Left "kernel subset rejects boxed RepPtr parameter; pass explicit KType or unboxed record"

unwrapApps :: IR.CoreExpr -> (IR.CoreExpr, [IR.CoreExpr])
unwrapApps expr = go expr []
  where
    go e acc = case e of
      IR.CApp f a -> go f (a : acc)
      _ -> (e, acc)

expectType :: String -> KType -> (KType, KExpr) -> Lower KExpr
expectType ctx expected (actual, e) =
  if sameType expected actual
    then pureLower e
    else failLower ("kernel type mismatch in " ++ ctx)

expectLitInt :: String -> IR.CoreExpr -> Lower Int
expectLitInt ctx expr = case expr of
  IR.CInt n -> pureLower n
  _ -> failLower ("expected compile-time Int literal in " ++ ctx)

expectLitDouble :: String -> IR.CoreExpr -> Lower Double
expectLitDouble ctx expr = case expr of
  IR.CDouble d -> pureLower d
  IR.CInt n -> pureLower (intToDouble n)
  _ -> failLower ("expected compile-time numeric literal in " ++ ctx)

expectLitName :: String -> IR.CoreExpr -> Lower String
expectLitName ctx expr = case expr of
  IR.CString s -> pureLower s
  IR.CCon s -> pureLower s
  IR.CVar (XName _ s) -> pureLower s
  _ -> failLower ("expected compile-time resource name in " ++ ctx)

-- Lower an optimized CoreExpr from Bootstrap.RuntimeIR into zero-GC structured KernelIR.
lowerCoreExpr :: LowerEnv -> IR.CoreExpr -> Lower (KType, KExpr)
lowerCoreExpr env@(LowerEnv locals params funcs) term = case term of
  IR.CVar (XName i name) ->
    case IM.lookup i locals of
      Just found -> pureLower found
      Nothing ->
        case M.lookup compareString name params of
          Just ty -> pureLower (ty, KParamRef name)
          Nothing -> failLower ("unbound kernel variable: " ++ name)
  IR.CInt n -> pureLower (KI32, KLitI32 n)
  IR.CDouble d -> pureLower (KF32, KLitF32 d)
  IR.CBool b -> pureLower (KBool, KLitBool b)
  IR.CString _ -> failLower "kernel subset rejects heap-allocated String literals"
  IR.CHole _ -> failLower "kernel subset rejects lazy CHole"
  IR.CLam _ _ _ -> failLower "kernel subset rejects escaping lambda/closure; monomorphize before lowering"
  IR.CLetRec _ _ -> failLower "kernel subset rejects general CLetRec recursion; use bounded CJoinRec or unrolled loop"
  IR.CJoin _ _ _ _ _ -> failLower "kernel subset only supports non-escaping CJoin at statement position"
  IR.CJoinRec _ _ _ -> failLower "kernel subset rejects general CJoinRec in expression position"
  IR.CJump _ _ -> failLower "kernel subset rejects stray CJump"
  IR.CPrim _ -> failLower "kernel subset requires saturated primitive application"
  IR.CCon cname ->
    if eqString cname "True"
      then pureLower (KBool, KLitBool True)
      else
        if eqString cname "False"
          then pureLower (KBool, KLitBool False)
          else failLower ("kernel subset requires saturated constructor: " ++ cname)
  IR.CLet (XName i _) _ rhs body -> do
    (rty, rexpr) <- lowerCoreExpr env rhs
    vid <- freshId
    emitStmt (KLet vid rty rexpr)
    lowerCoreExpr (insertLocal i rty (KVar vid) env) body
  IR.CCase scrut mbBind _ alts ->
    lowerCase env scrut mbBind alts
  IR.CApp _ _ ->
    let (headExpr, args) = unwrapApps term
     in lowerApp env headExpr args

lowerCase :: LowerEnv -> IR.CoreExpr -> Maybe XName -> [IR.CoreAlt] -> Lower (KType, KExpr)
lowerCase env scrut mbBind alts = do
  (sty, sexpr) <- lowerCoreExpr env scrut
  svid <- freshId
  emitStmt (KLet svid sty sexpr)
  let sval = KVar svid
      env1 = case mbBind of
        Nothing -> env
        Just (XName i _) -> insertLocal i sty sval env
   in case alts of
        -- Saturated PSeq desugars to a single default alternative in RuntimeIR.
        [IR.CoreAlt (XDefaultPattern mbPat) body] ->
          let env2 = case mbPat of
                Nothing -> env1
                Just (XName i _) -> insertLocal i sty sval env1
           in lowerCoreExpr env2 body
        -- Zero-allocation product destructuring (SROA) for Vec2/Vec3/Vec4/Half3/Hit.
        [IR.CoreAlt (XConstructorPattern cname fields) body] ->
          lowerProductCase env1 sty sval cname fields body
        -- Short-circuit boolean branch: emit structured KIf so cold/perforated
        -- branches skip expensive noise and secondary BSDF evaluation.
        [IR.CoreAlt patA bodyA, IR.CoreAlt patB bodyB] ->
          if sameType sty KBool
            then lowerBoolCase env1 sval patA bodyA patB bodyB
            else failLower "kernel case only supports Bool branches or single-constructor SROA"
        _ -> failLower "kernel case supports only seq-default, single-constructor SROA, or Bool if/else"

lowerProductCase ::
  LowerEnv ->
  KType ->
  KExpr ->
  String ->
  [Maybe XName] ->
  IR.CoreExpr ->
  Lower (KType, KExpr)
lowerProductCase env sty sval cname fields body =
  case productProjection sty cname of
    Nothing -> failLower ("unsupported kernel product destructuring: " ++ cname)
    Just proj ->
      if L.length fields /= L.length proj
        then failLower ("constructor field count mismatch in kernel case: " ++ cname)
        else
          let bindField acc (mbName, (fty, swiz)) = case mbName of
                Nothing -> acc
                Just (XName i _) -> insertLocal i fty (KSwizzle sval swiz) acc
              env2 = L.foldlStrict bindField env (L.zip fields proj)
           in lowerCoreExpr env2 body

productProjection :: KType -> String -> Maybe [(KType, String)]
productProjection sty cname = case sty of
  KVec2 ->
    if eqString cname "Vec2"
      then Just [(KF32, "x"), (KF32, "y")]
      else Nothing
  KVec3 ->
    if eqString cname "Vec3"
      then Just [(KF32, "x"), (KF32, "y"), (KF32, "z")]
      else Nothing
  KVec4 ->
    if eqString cname "Vec4"
      then Just [(KF32, "x"), (KF32, "y"), (KF32, "z"), (KF32, "w")]
      else Nothing
  KHVec3 ->
    if eqString cname "Half3"
      then Just [(KH16, "x"), (KH16, "y"), (KH16, "z")]
      else Nothing
  KHit ->
    if eqString cname "Hit"
      then Just [(KBool, "hit"), (KF32, "t"), (KU32, "prim"), (KU32, "inst"), (KVec2, "bary")]
      else Nothing
  _ -> Nothing

lowerBoolCase ::
  LowerEnv ->
  KExpr ->
  XPattern ->
  IR.CoreExpr ->
  XPattern ->
  IR.CoreExpr ->
  Lower (KType, KExpr)
lowerBoolCase env cond patA bodyA patB bodyB =
  case extractBoolBranches patA bodyA patB bodyB of
    Nothing -> failLower "invalid Bool case patterns in kernel IR"
    Just (thenExpr, elseExpr) -> do
      ((tty, tval), thenStmts) <- captureBlock (lowerCoreExpr env thenExpr)
      ((ety, eval), elseStmts) <- captureBlock (lowerCoreExpr env elseExpr)
      if L.not (sameType tty ety)
        then failLower "kernel if/else branches must agree on unboxed type"
        else
          if L.null thenStmts && L.null elseStmts && isCheapSelectExpr tval && isCheapSelectExpr eval
            then pureLower (tty, KSelect cond tval eval)
            else do
              resId <- freshId
              emitStmt (KVarDecl resId tty (defaultZeroExpr tty))
              emitStmt
                ( KIf
                    cond
                    (L.snoc thenStmts (KAssign resId tval))
                    (L.snoc elseStmts (KAssign resId eval))
                )
              pureLower (tty, KVar resId)

extractBoolBranches ::
  XPattern ->
  IR.CoreExpr ->
  XPattern ->
  IR.CoreExpr ->
  Maybe (IR.CoreExpr, IR.CoreExpr)
extractBoolBranches p1 e1 p2 e2 = case p1 of
  XConstructorPattern n1 [] ->
    if eqString n1 "True"
      then Just (e1, e2)
      else
        if eqString n1 "False"
          then Just (e2, e1)
          else Nothing
  _ -> case p2 of
    XConstructorPattern n2 [] ->
      if eqString n2 "True"
        then Just (e2, e1)
        else
          if eqString n2 "False"
            then Just (e1, e2)
            else Nothing
    _ -> Nothing

isCheapSelectExpr :: KExpr -> Bool
isCheapSelectExpr e = case e of
  KVar _ -> True
  KParamRef _ -> True
  KLitF32 _ -> True
  KLitI32 _ -> True
  KLitU32 _ -> True
  KLitBool _ -> True
  KSwizzle inner _ -> isCheapSelectExpr inner
  _ -> False

defaultZeroExpr :: KType -> KExpr
defaultZeroExpr t = case t of
  KF32 -> KLitF32 0.0
  KH16 -> KUnOp KF32ToH16 (KLitF32 0.0)
  KI32 -> KLitI32 0
  KU32 -> KLitU32 0
  KU8 -> KUnOp KU32ToU8 (KLitU32 0)
  KBool -> KLitBool False
  KVec2 -> KVecCtor KVec2 [KLitF32 0.0, KLitF32 0.0]
  KVec3 -> KVecCtor KVec3 [KLitF32 0.0, KLitF32 0.0, KLitF32 0.0]
  KPackedVec3 -> KUnOp KPackVec3 (KVecCtor KVec3 [KLitF32 0.0, KLitF32 0.0, KLitF32 0.0])
  KVec4 -> KVecCtor KVec4 [KLitF32 0.0, KLitF32 0.0, KLitF32 0.0, KLitF32 0.0]
  KHVec3 -> KUnOp KVec3ToHVec3 (KVecCtor KVec3 [KLitF32 0.0, KLitF32 0.0, KLitF32 0.0])
  KHVec4 -> KVecCtor KHVec4 [KUnOp KF32ToH16 (KLitF32 0.0)]
  _ -> KLitI32 0

lowerApp :: LowerEnv -> IR.CoreExpr -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerApp env@(LowerEnv _ _ funcs) headExpr args = case headExpr of
  IR.CPrim p -> lowerPrimApp env p args
  IR.CCon cname -> lowerCtorApp env cname args
  IR.CVar (XName _ name) ->
    case lowerIntrinsic env name args of
      Just action -> action
      Nothing ->
        case M.lookup compareString name funcs of
          Just (argTys, retTy) ->
            if L.length args /= L.length argTys
              then failLower ("arity mismatch in kernel helper call: " ++ name)
              else do
                lowered <- lowerArgsWithTypes name env argTys args
                pureLower (retTy, KCall name lowered)
          Nothing -> failLower ("unsupported kernel function call: " ++ name)
  _ -> failLower "kernel subset rejects higher-order/indirect call; fully specialize first"

lowerArgsWithTypes :: String -> LowerEnv -> [KType] -> [IR.CoreExpr] -> Lower [KExpr]
lowerArgsWithTypes ctx env expectedTys args =
  go expectedTys args []
  where
    go ts es acc = case ts of
      [] -> case es of
        [] -> pureLower (L.reverse acc)
        _ -> failLower ("too many arguments in " ++ ctx)
      t : tRest -> case es of
        [] -> failLower ("too few arguments in " ++ ctx)
        e : eRest -> do
          pair <- lowerCoreExpr env e
          v <- expectType ctx t pair
          go tRest eRest (v : acc)

lowerExpected :: String -> KType -> LowerEnv -> IR.CoreExpr -> Lower KExpr
lowerExpected ctx expected env expr = do
  pair <- lowerCoreExpr env expr
  expectType ctx expected pair

lowerPrimApp :: LowerEnv -> Primitive -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerPrimApp env p args = case args of
  [a] -> case p of
    PSqrtDouble -> do
      x <- lowerExpected "sqrtDouble" KF32 env a
      pureLower (KF32, KUnOp KSqrt x)
    PSinDouble -> do
      x <- lowerExpected "sinDouble" KF32 env a
      pureLower (KF32, KUnOp KSin x)
    PCosDouble -> do
      x <- lowerExpected "cosDouble" KF32 env a
      pureLower (KF32, KUnOp KCos x)
    PExpDouble -> do
      x <- lowerExpected "expDouble" KF32 env a
      pureLower (KF32, KUnOp KExp x)
    PIntToDouble -> do
      x <- lowerExpected "intToDouble" KI32 env a
      pureLower (KF32, KUnOp KIntToF32 x)
    _ -> failLower "unsupported unary primitive in kernel subset"
  [a, b] -> case p of
    PSeq -> do
      _ <- lowerCoreExpr env a
      lowerCoreExpr env b
    PAddDouble -> lowerBinPrim env KF32 KF32 KAdd a b
    PSubDouble -> lowerBinPrim env KF32 KF32 KSub a b
    PMulDouble -> lowerBinPrim env KF32 KF32 KMul a b
    PDivDouble -> lowerBinPrim env KF32 KF32 KDiv a b
    PAtan2Double -> lowerBinPrim env KF32 KF32 KAtan2 a b
    PEqDouble -> lowerBinPrim env KF32 KBool KEq a b
    PLtDouble -> lowerBinPrim env KF32 KBool KLt a b
    PAddInt -> lowerBinPrim env KI32 KI32 KAdd a b
    PSubInt -> lowerBinPrim env KI32 KI32 KSub a b
    PMulInt -> lowerBinPrim env KI32 KI32 KMul a b
    PEqInt -> lowerBinPrim env KI32 KBool KEq a b
    PLtInt -> lowerBinPrim env KI32 KBool KLt a b
    _ -> failLower "unsupported binary primitive in kernel subset"
  [c, t, f] -> case p of
    PIfThenElse -> do
      cond <- lowerExpected "ifThenElse" KBool env c
      ((tty, tval), tStmts) <- captureBlock (lowerCoreExpr env t)
      ((fty, fval), fStmts) <- captureBlock (lowerCoreExpr env f)
      if L.not (sameType tty fty)
        then failLower "ifThenElse branches disagree in kernel subset"
        else
          if L.null tStmts && L.null fStmts && isCheapSelectExpr tval && isCheapSelectExpr fval
            then pureLower (tty, KSelect cond tval fval)
            else do
              resId <- freshId
              emitStmt (KVarDecl resId tty (defaultZeroExpr tty))
              emitStmt
                ( KIf
                    cond
                    (L.snoc tStmts (KAssign resId tval))
                    (L.snoc fStmts (KAssign resId fval))
                )
              pureLower (tty, KVar resId)
    _ -> failLower "unsupported ternary primitive in kernel subset"
  _ -> failLower "unsupported primitive arity in kernel subset"

lowerBinPrim :: LowerEnv -> KType -> KType -> KBinOp -> IR.CoreExpr -> IR.CoreExpr -> Lower (KType, KExpr)
lowerBinPrim env operandTy resultTy op a b = do
  x <- lowerExpected "binop lhs" operandTy env a
  y <- lowerExpected "binop rhs" operandTy env b
  pureLower (resultTy, KBinOp op x y)

lowerCtorApp :: LowerEnv -> String -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerCtorApp env cname args =
  if eqString cname "Vec2"
    then do
      vs <- lowerArgsWithTypes "Vec2" env [KF32, KF32] args
      pureLower (KVec2, KVecCtor KVec2 vs)
    else
      if eqString cname "Vec3"
        then do
          vs <- lowerArgsWithTypes "Vec3" env [KF32, KF32, KF32] args
          pureLower (KVec3, KVecCtor KVec3 vs)
        else
          if eqString cname "Vec4"
            then do
              vs <- lowerArgsWithTypes "Vec4" env [KF32, KF32, KF32, KF32] args
              pureLower (KVec4, KVecCtor KVec4 vs)
            else
              if eqString cname "Half3"
                then do
                  vs <- lowerArgsWithTypes "Half3" env [KF32, KF32, KF32] args
                  pureLower (KHVec3, KUnOp KVec3ToHVec3 (KVecCtor KVec3 vs))
                else failLower ("unsupported constructor in kernel subset: " ++ cname)

-- Recognized GPU shader & raytracing intrinsics from CoreExpr variable names.
intrinsicHandlers :: [(String, LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr))]
intrinsicHandlers =
  [ ("k_vadd", \e a -> lowerVecBin e KAdd a),
    ("k_vsub", \e a -> lowerVecBin e KSub a),
    ("k_vmul", \e a -> lowerVecBin e KMul a),
    ("k_vscale", lowerVecScale),
    ("k_dot", lowerDot),
    ("k_cross", lowerCross),
    ("k_norm", \e a -> lowerVecUnary e KNorm a),
    ("k_len", lowerVecLen),
    ("k_min", \e a -> lowerNumericBin e KMin a),
    ("k_max", \e a -> lowerNumericBin e KMax a),
    ("k_pow", \e a -> lowerNumericBin e KPow a),
    ("k_exp", \e a -> lowerScalarUnary e KExp a),
    ("k_sin", \e a -> lowerScalarUnary e KSin a),
    ("k_cos", \e a -> lowerScalarUnary e KCos a),
    ("k_abs", \e a -> lowerScalarUnary e KAbs a),
    ("k_clamp", lowerClamp),
    ("k_mix", lowerMix),
    ("k_smoothstep", lowerSmoothstep),
    ("k_fma", lowerFma),
    ("k_fbm3_grad", lowerFbm3Grad),
    ("k_bump_perturb", lowerBumpPerturb),
    ("k_trace_ray", lowerTraceRay),
    ("k_trace_ray_motion", lowerTraceRayMotion),
    ("k_sample_1d", lowerSample1D),
    ("k_sample_2d", lowerSample2D),
    ("k_sample_env", lowerSampleEnv),
    ("k_swizzle_x", \e a -> lowerSwizzle e "x" a),
    ("k_swizzle_y", \e a -> lowerSwizzle e "y" a),
    ("k_swizzle_z", \e a -> lowerSwizzle e "z" a),
    ("k_swizzle_w", \e a -> lowerSwizzle e "w" a),
    ("k_swizzle_xyz", \e a -> lowerSwizzle e "xyz" a),
    ("k_swizzle_yzw", \e a -> lowerSwizzle e "yzw" a)
  ]

lowerIntrinsic :: LowerEnv -> String -> [IR.CoreExpr] -> Maybe (Lower (KType, KExpr))
lowerIntrinsic env name args = case L.lookup eqString name intrinsicHandlers of
  Nothing -> Nothing
  Just handler -> Just (handler env args)

lowerVecBin :: LowerEnv -> KBinOp -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerVecBin env op args = case args of
  [a, b] -> do
    (ta, va) <- lowerCoreExpr env a
    (tb, vb) <- lowerCoreExpr env b
    if isVectorType ta && sameType ta tb
      then pureLower (ta, KBinOp op va vb)
      else failLower "vector binary op requires matching vector types"
  _ -> failLower "vector binary op expects 2 arguments"

lowerVecScale :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerVecScale env args = case args of
  [vExpr, sExpr] -> do
    (tv, vv) <- lowerCoreExpr env vExpr
    s <- lowerExpected "k_vscale" KF32 env sExpr
    if isVectorType tv
      then pureLower (tv, KBinOp KMul vv s)
      else failLower "k_vscale expects a vector first argument"
  _ -> failLower "k_vscale expects 2 arguments"

lowerDot :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerDot env args = case args of
  [a, b] -> do
    (ta, va) <- lowerCoreExpr env a
    (tb, vb) <- lowerCoreExpr env b
    if isVectorType ta && sameType ta tb
      then pureLower (KF32, KBinOp KDot va vb)
      else failLower "k_dot requires matching vector types"
  _ -> failLower "k_dot expects 2 arguments"

lowerCross :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerCross env args = case args of
  [a, b] -> do
    va <- lowerExpected "k_cross lhs" KVec3 env a
    vb <- lowerExpected "k_cross rhs" KVec3 env b
    pureLower (KVec3, KBinOp KCross va vb)
  _ -> failLower "k_cross expects 2 arguments"

lowerVecUnary :: LowerEnv -> KUnOp -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerVecUnary env op args = case args of
  [a] -> do
    (ta, va) <- lowerCoreExpr env a
    if isVectorType ta
      then pureLower (ta, KUnOp op va)
      else failLower "vector unary op requires a vector argument"
  _ -> failLower "vector unary op expects 1 argument"

lowerVecLen :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerVecLen env args = case args of
  [a] -> do
    (ta, va) <- lowerCoreExpr env a
    if isVectorType ta
      then pureLower (KF32, KUnOp KLen va)
      else failLower "k_len requires a vector argument"
  _ -> failLower "k_len expects 1 argument"

lowerNumericBin :: LowerEnv -> KBinOp -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerNumericBin env op args = case args of
  [a, b] -> do
    (ta, va) <- lowerCoreExpr env a
    (tb, vb) <- lowerCoreExpr env b
    if isNumericType ta && sameType ta tb
      then pureLower (ta, KBinOp op va vb)
      else failLower "numeric binary intrinsic requires matching numeric types"
  _ -> failLower "numeric binary intrinsic expects 2 arguments"

lowerScalarUnary :: LowerEnv -> KUnOp -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerScalarUnary env op args = case args of
  [a] -> do
    va <- lowerExpected "scalar unary intrinsic" KF32 env a
    pureLower (KF32, KUnOp op va)
  _ -> failLower "scalar unary intrinsic expects 1 argument"

lowerClamp :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerClamp env args = case args of
  [x, lo, hi] -> do
    (tx, vx) <- lowerCoreExpr env x
    vlo <- lowerExpected "k_clamp lo" tx env lo
    vhi <- lowerExpected "k_clamp hi" tx env hi
    pureLower (tx, KClamp vx vlo vhi)
  _ -> failLower "k_clamp expects 3 arguments"

lowerMix :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerMix env args = case args of
  [a, b, t] -> do
    (ta, va) <- lowerCoreExpr env a
    vb <- lowerExpected "k_mix b" ta env b
    vt <- lowerExpected "k_mix t" KF32 env t
    pureLower (ta, KMix va vb vt)
  _ -> failLower "k_mix expects 3 arguments"

lowerSmoothstep :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerSmoothstep env args = case args of
  [e0, e1, x] -> do
    v0 <- lowerExpected "k_smoothstep e0" KF32 env e0
    v1 <- lowerExpected "k_smoothstep e1" KF32 env e1
    vx <- lowerExpected "k_smoothstep x" KF32 env x
    pureLower (KF32, KSmoothstep v0 v1 vx)
  _ -> failLower "k_smoothstep expects 3 arguments"

lowerFma :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerFma env args = case args of
  [a, b, c] -> do
    (ta, va) <- lowerCoreExpr env a
    vb <- lowerExpected "k_fma b" ta env b
    vc <- lowerExpected "k_fma c" ta env c
    pureLower (ta, KFma va vb vc)
  _ -> failLower "k_fma expects 3 arguments"

lowerFbm3Grad :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerFbm3Grad env args = case args of
  [posExpr, scaleExpr, octExpr, roughExpr, warpExpr] -> do
    p <- lowerExpected "k_fbm3_grad pos" KVec3 env posExpr
    sc <- expectLitDouble "k_fbm3_grad scale" scaleExpr
    oct <- expectLitInt "k_fbm3_grad octaves" octExpr
    rg <- expectLitDouble "k_fbm3_grad roughness" roughExpr
    wp <- expectLitDouble "k_fbm3_grad warp" warpExpr
    if oct < 1 || oct > 12
      then failLower "k_fbm3_grad octaves must be in 1..12"
      else pureLower (KVec4, KFbm3DGrad (KBinOp KMul p (KLitF32 sc)) oct rg wp)
  _ -> failLower "k_fbm3_grad expects (pos, scale, octaves, roughness, warp)"

lowerBumpPerturb :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerBumpPerturb env args = case args of
  [nExpr, gradExpr, distExpr, strengthExpr] -> do
    n <- lowerExpected "k_bump_perturb normal" KVec3 env nExpr
    g <- lowerExpected "k_bump_perturb grad" KVec3 env gradExpr
    d <- lowerExpected "k_bump_perturb distance" KF32 env distExpr
    s <- lowerExpected "k_bump_perturb strength" KF32 env strengthExpr
    pureLower (KVec3, KBumpPerturb n g d s)
  _ -> failLower "k_bump_perturb expects (normal, grad, distance, strength)"

lowerTraceRay :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerTraceRay env args = case args of
  [accelExpr, origExpr, dirExpr, tminExpr, tmaxExpr] -> do
    aname <- expectLitName "k_trace_ray accel" accelExpr
    o <- lowerExpected "k_trace_ray origin" KVec3 env origExpr
    d <- lowerExpected "k_trace_ray dir" KVec3 env dirExpr
    tmin <- lowerExpected "k_trace_ray tmin" KF32 env tminExpr
    tmax <- lowerExpected "k_trace_ray tmax" KF32 env tmaxExpr
    pureLower (KHit, KTraceRay aname o d tmin tmax)
  _ -> failLower "k_trace_ray expects (accel, origin, dir, tmin, tmax)"

lowerTraceRayMotion :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerTraceRayMotion env args = case args of
  [accelExpr, origExpr, dirExpr, tminExpr, tmaxExpr, timeExpr] -> do
    aname <- expectLitName "k_trace_ray_motion accel" accelExpr
    o <- lowerExpected "k_trace_ray_motion origin" KVec3 env origExpr
    d <- lowerExpected "k_trace_ray_motion dir" KVec3 env dirExpr
    tmin <- lowerExpected "k_trace_ray_motion tmin" KF32 env tminExpr
    tmax <- lowerExpected "k_trace_ray_motion tmax" KF32 env tmaxExpr
    tm <- lowerExpected "k_trace_ray_motion time" KF32 env timeExpr
    pureLower (KHit, KTraceRayMotion aname o d tmin tmax tm)
  _ -> failLower "k_trace_ray_motion expects (accel, origin, dir, tmin, tmax, time)"

lowerSample1D :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerSample1D env args = case args of
  [bufExpr, uExpr] -> do
    bname <- expectLitName "k_sample_1d buffer" bufExpr
    u <- lowerExpected "k_sample_1d u" KF32 env uExpr
    pureLower (KVec4, KSampleTex1D bname u)
  _ -> failLower "k_sample_1d expects (bufferName, u)"

lowerSample2D :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerSample2D env args = case args of
  [texExpr, uvExpr] -> do
    tname <- expectLitName "k_sample_2d tex" texExpr
    uv <- lowerExpected "k_sample_2d uv" KVec2 env uvExpr
    pureLower (KVec4, KSampleTex2D tname uv)
  _ -> failLower "k_sample_2d expects (texName, uv)"

lowerSampleEnv :: LowerEnv -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerSampleEnv env args = case args of
  [texExpr, dirExpr] -> do
    tname <- expectLitName "k_sample_env tex" texExpr
    d <- lowerExpected "k_sample_env dir" KVec3 env dirExpr
    pureLower (KVec3, KSampleEnv2D tname d)
  _ -> failLower "k_sample_env expects (texName, dir)"

lowerSwizzle :: LowerEnv -> String -> [IR.CoreExpr] -> Lower (KType, KExpr)
lowerSwizzle env field args = case args of
  [vExpr] -> do
    (tv, vv) <- lowerCoreExpr env vExpr
    case swizzleType tv field of
      Nothing -> failLower ("invalid swizzle ." ++ field)
      Just rty -> pureLower (rty, KSwizzle vv field)
  _ -> failLower ("swizzle ." ++ field ++ " expects 1 argument")

-- Lower a top-level monomorphic CoreExpr lambda function into a KFunc.
-- Explicit parameter types allow unboxed Vec3/Hit arguments alongside RuntimeRep scalars.
lowerCoreFunction ::
  String ->
  [(String, KType)] ->
  KType ->
  Map String ([KType], KType) ->
  IR.CoreExpr ->
  Either String KFunc
lowerCoreFunction fnName paramSpecs retTy funcSigs expr =
  case peelParams paramSpecs expr IM.empty [] of
    Left err -> Left err
    Right (locals, formalParams, body) ->
      let env0 = LowerEnv locals M.empty funcSigs
          startId = nextFreeId formalParams
       in case runLower (lowerCoreExpr env0 body) (LowerState startId []) of
            Left err -> Left err
            Right ((actualRet, retExpr), LowerState _ revStmts) ->
              if L.not (sameType retTy actualRet)
                then Left ("kernel function " ++ fnName ++ " return type mismatch")
                else
                  let stmts = L.snoc (L.reverse revStmts) (KReturn (Just retExpr))
                   in Right (KFunc fnName formalParams retTy stmts)
  where
    nextFreeId ps =
      1 + L.foldlStrict (\acc (i, _, _) -> if i > acc then i else acc) 0 ps
    peelParams specs e locals acc = case specs of
      [] -> Right (locals, L.reverse acc, e)
      (pname, pty) : rest -> case e of
        IR.CLam (XName vid _) _ body ->
          if IM.member vid locals
            then Left ("duplicate parameter id in kernel function " ++ fnName)
            else
              peelParams
                rest
                body
                (IM.insert vid (pty, KVar vid) locals)
                ((vid, pname, pty) : acc)
        _ -> Left ("kernel function " ++ fnName ++ " has fewer lambdas than parameter specs")

-- Verification & Apple Silicon register-pressure analysis across KTraceRay barriers.
verifyKernelModule :: KModule -> Either String KStats
verifyKernelModule (KModule funcs kernels) =
  let funcSigs =
        L.foldlStrict
          (\m (KFunc name ps rty _) -> M.insert compareString name (L.map (\(_, _, t) -> t) ps, rty) m)
          M.empty
          funcs
      checkAllFuncs fs acc = case fs of
        [] -> Right acc
        f : rest ->
          case verifyFunc funcSigs f of
            Left err -> Left err
            Right st -> checkAllFuncs rest (mergeStats acc st)
      checkAllKernels ks acc = case ks of
        [] -> Right acc
        k : rest ->
          case verifyKernel funcSigs k of
            Left err -> Left err
            Right st -> checkAllKernels rest (mergeStats acc st)
   in L.bindEither
        (checkAllFuncs funcs (KStats 0 0 0 0))
        (\st1 -> checkAllKernels kernels st1)

mergeStats :: KStats -> KStats -> KStats
mergeStats (KStats l1 t1 f1 b1) (KStats l2 t2 f2 b2) =
  KStats (L.max l1 l2) (t1 + t2) (f1 + f2) (b1 + b2)

verifyFunc :: Map String ([KType], KType) -> KFunc -> Either String KStats
verifyFunc funcSigs (KFunc _ params retTy stmts) =
  let initVars = L.foldlStrict (\m (vid, _, ty) -> IM.insert vid ty m) IM.empty params
      paramAccels =
        L.foldlStrict
          ( \m (_, pname, ty) ->
              if sameType ty KAccel || sameType ty KMotionAccel
                then M.insert compareString pname ty m
                else m
          )
          M.empty
          params
      initScope = VerifyEnv initVars M.empty M.empty paramAccels funcSigs retTy
   in L.bindEither
        (verifyBlock initScope stmts)
        (\_ -> Right (analyzeBlockStats initVars stmts))

verifyKernel :: Map String ([KType], KType) -> KKernel -> Either String KStats
verifyKernel funcSigs (KKernel _ bindings gidName stmts) =
  let addBind (bufs, accels, texs) b = case b of
        KBindBuffer bn _ _ ty _ -> (M.insert compareString bn ty bufs, accels, texs)
        KBindAccel an _ -> (bufs, M.insert compareString an KAccel accels, texs)
        KBindMotionAccel an _ -> (bufs, M.insert compareString an KMotionAccel accels, texs)
        KBindTex2D tn _ -> (bufs, accels, M.insert compareString tn KTex2D texs)
        KBindTex3D tn _ -> (bufs, accels, M.insert compareString tn KTex3D texs)
      (bufMap, accelMap, texMap) = L.foldlStrict addBind (M.empty, M.empty, M.empty) bindings
      gidParams = M.insert compareString gidName KUVec2 M.empty
      initScope = VerifyEnv IM.empty gidParams bufMap accelMap funcSigs KVoid
      _ = texMap
   in L.bindEither
        (verifyBlockWithTex initScope texMap stmts)
        (\_ -> Right (analyzeBlockStats IM.empty stmts))

data VerifyEnv
  = VerifyEnv
      (IntMap KType)
      (Map String KType)
      (Map String KType)
      (Map String KType)
      (Map String ([KType], KType))
      KType

verifyBlock :: VerifyEnv -> [KStmt] -> Either String VerifyEnv
verifyBlock env stmts = verifyBlockWithTex env M.empty stmts

verifyBlockWithTex :: VerifyEnv -> Map String KType -> [KStmt] -> Either String VerifyEnv
verifyBlockWithTex env texMap stmts = case stmts of
  [] -> Right env
  s : rest ->
    L.bindEither
      (verifyStmt env texMap s)
      (\env1 -> verifyBlockWithTex env1 texMap rest)

verifyStmt :: VerifyEnv -> Map String KType -> KStmt -> Either String VerifyEnv
verifyStmt env@(VerifyEnv vars params bufs accels funcs retTy) texMap stmt = case stmt of
  KLet vid ty expr ->
    if IM.member vid vars
      then Left ("duplicate local id in KernelIR: " ++ showInt vid)
      else
        L.bindEither
          (verifyExpr env texMap expr)
          ( \ety ->
              if sameType ty ety
                then Right (VerifyEnv (IM.insert vid ty vars) params bufs accels funcs retTy)
                else Left ("KLet type mismatch for v" ++ showInt vid)
          )
  KVarDecl vid ty expr ->
    if IM.member vid vars
      then Left ("duplicate mutable var id in KernelIR: " ++ showInt vid)
      else
        L.bindEither
          (verifyExpr env texMap expr)
          ( \ety ->
              if sameType ty ety
                then Right (VerifyEnv (IM.insert vid ty vars) params bufs accels funcs retTy)
                else Left ("KVarDecl type mismatch for v" ++ showInt vid)
          )
  KAssign vid expr ->
    case IM.lookup vid vars of
      Nothing -> Left ("assignment to undeclared var v" ++ showInt vid)
      Just ty ->
        L.bindEither
          (verifyExpr env texMap expr)
          ( \ety ->
              if sameType ty ety
                then Right env
                else Left ("KAssign type mismatch for v" ++ showInt vid)
          )
  KIf cond thenStmts elseStmts ->
    L.bindEither
      (verifyExpr env texMap cond)
      ( \cty ->
          if L.not (sameType cty KBool)
            then Left "KIf condition must have type KBool"
            else
              L.bindEither
                (verifyBlockWithTex env texMap thenStmts)
                ( \_ ->
                    L.bindEither
                      (verifyBlockWithTex env texMap elseStmts)
                      (\_ -> Right env)
                )
      )
  KFor vid startExpr limitExpr bodyStmts ->
    L.bindEither
      (verifyExpr env texMap startExpr)
      ( \st ->
          L.bindEither
            (verifyExpr env texMap limitExpr)
            ( \lt ->
                if L.not (sameType st KI32 && sameType lt KI32)
                  then Left "KFor bounds must have type KI32"
                  else
                    let loopEnv = VerifyEnv (IM.insert vid KI32 vars) params bufs accels funcs retTy
                     in L.bindEither (verifyBlockWithTex loopEnv texMap bodyStmts) (\_ -> Right env)
            )
      )
  KWhile cond bodyStmts ->
    L.bindEither
      (verifyExpr env texMap cond)
      ( \cty ->
          if L.not (sameType cty KBool)
            then Left "KWhile condition must have type KBool"
            else L.bindEither (verifyBlockWithTex env texMap bodyStmts) (\_ -> Right env)
      )
  KBreak -> Right env
  KStoreBuf bname idxExpr valExpr ->
    case M.lookup compareString bname bufs of
      Nothing -> Left ("store to unknown buffer: " ++ bname)
      Just elemTy ->
        L.bindEither
          (verifyExpr env texMap idxExpr)
          ( \ity ->
              if L.not (sameType ity KI32 || sameType ity KU32)
                then Left ("buffer store index must be integer: " ++ bname)
                else
                  L.bindEither
                    (verifyExpr env texMap valExpr)
                    ( \vty ->
                        if sameType elemTy vty
                          then Right env
                          else Left ("buffer store type mismatch: " ++ bname)
                    )
          )
  KReturn mbExpr -> case mbExpr of
    Nothing ->
      if sameType retTy KVoid
        then Right env
        else Left "empty return in non-void kernel function"
    Just e ->
      L.bindEither
        (verifyExpr env texMap e)
        ( \ety ->
            if sameType ety retTy
              then Right env
              else Left "return expression type mismatch in kernel function"
        )

verifyExpr :: VerifyEnv -> Map String KType -> KExpr -> Either String KType
verifyExpr env@(VerifyEnv vars params bufs accels funcs _) texMap expr = case expr of
  KVar vid -> case IM.lookup vid vars of
    Just ty -> Right ty
    Nothing -> Left ("use of unbound local v" ++ showInt vid)
  KParamRef pname -> case M.lookup compareString pname params of
    Just ty -> Right ty
    Nothing -> Left ("use of unbound kernel parameter: " ++ pname)
  KLitF32 _ -> Right KF32
  KLitI32 _ -> Right KI32
  KLitU32 _ -> Right KU32
  KLitBool _ -> Right KBool
  KVecCtor ty args ->
    L.bindEither
      (L.traverseEither (verifyExpr env texMap) args)
      ( \argTys ->
          let expected = case ty of
                KVec2 -> 2
                KVec3 -> 3
                KVec4 -> 4
                KHVec3 -> 3
                KHVec4 -> 4
                _ -> 0
              elemOk = case ty of
                KHVec3 -> L.all (\t -> sameType t KH16 || sameType t KF32) argTys
                KHVec4 -> L.all (\t -> sameType t KH16 || sameType t KF32) argTys
                _ -> L.all (sameType KF32) argTys
           in if expected > 0 && (L.length argTys == expected || L.length argTys == 1) && elemOk
                then Right ty
                else Left "invalid vector constructor in KernelIR"
      )
  KSwizzle base field ->
    L.bindEither
      (verifyExpr env texMap base)
      ( \bty -> case swizzleType bty field of
          Just rty -> Right rty
          Nothing -> Left ("invalid swizzle ." ++ field)
      )
  KUnOp op inner ->
    L.bindEither
      (verifyExpr env texMap inner)
      ( \ity -> case op of
          KNot -> if sameType ity KBool then Right KBool else Left "KNot expects KBool"
          KIntToF32 -> if sameType ity KI32 || sameType ity KU32 then Right KF32 else Left "KIntToF32 expects integer"
          KF32ToI32 -> if sameType ity KF32 then Right KI32 else Left "KF32ToI32 expects KF32"
          KF32ToU32 -> if sameType ity KF32 then Right KU32 else Left "KF32ToU32 expects KF32"
          KI32ToU32 -> if sameType ity KI32 then Right KU32 else Left "KI32ToU32 expects KI32"
          KU32ToI32 -> if sameType ity KU32 then Right KI32 else Left "KU32ToI32 expects KU32"
          KU32ToU8 -> if sameType ity KU32 || sameType ity KI32 then Right KU8 else Left "KU32ToU8 expects integer"
          KPackVec3 -> if sameType ity KVec3 then Right KPackedVec3 else Left "KPackVec3 expects KVec3"
          KUnpackVec3 -> if sameType ity KPackedVec3 then Right KVec3 else Left "KUnpackVec3 expects KPackedVec3"
          KF32ToH16 -> if sameType ity KF32 then Right KH16 else Left "KF32ToH16 expects KF32"
          KH16ToF32 -> if sameType ity KH16 then Right KF32 else Left "KH16ToF32 expects KH16"
          KVec3ToHVec3 -> if sameType ity KVec3 then Right KHVec3 else Left "KVec3ToHVec3 expects KVec3"
          KHVec3ToVec3 -> if sameType ity KHVec3 then Right KVec3 else Left "KHVec3ToVec3 expects KHVec3"
          KNorm -> if isVectorType ity then Right ity else Left "KNorm expects vector"
          KLen -> if isVectorType ity then Right KF32 else Left "KLen expects vector"
          _ -> if isNumericType ity then Right ity else Left "numeric KUnOp expects numeric type"
      )
  KBinOp op a b ->
    L.bindEither
      (verifyExpr env texMap a)
      ( \ta ->
          L.bindEither
            (verifyExpr env texMap b)
            ( \tb -> case op of
                KDot ->
                  if isVectorType ta && sameType ta tb
                    then Right KF32
                    else Left "KDot requires matching vectors"
                KCross ->
                  if sameType ta KVec3 && sameType tb KVec3
                    then Right KVec3
                    else Left "KCross requires KVec3"
                KAnd ->
                  if sameType ta KBool && sameType tb KBool
                    then Right KBool
                    else Left "KAnd requires KBool"
                KOr ->
                  if sameType ta KBool && sameType tb KBool
                    then Right KBool
                    else Left "KOr requires KBool"
                KLt -> checkCmp ta tb
                KLe -> checkCmp ta tb
                KGt -> checkCmp ta tb
                KGe -> checkCmp ta tb
                KEq -> checkCmp ta tb
                KNe -> checkCmp ta tb
                KBitAnd -> checkIntOp ta tb
                KBitOr -> checkIntOp ta tb
                KBitXor -> checkIntOp ta tb
                KShl -> checkIntOp ta tb
                KShr -> checkIntOp ta tb
                KRem -> checkIntOp ta tb
                KAtan2 ->
                  if sameType ta KF32 && sameType tb KF32
                    then Right KF32
                    else Left "KAtan2 requires KF32 operands"
                KMul ->
                  if sameType ta tb && isNumericType ta
                    then Right ta
                    else
                      if isVectorType ta && sameType tb KF32
                        then Right ta
                        else
                          if sameType ta KF32 && isVectorType tb
                            then Right tb
                            else Left "KMul operand type mismatch"
                _ ->
                  if sameType ta tb && isNumericType ta
                    then Right ta
                    else Left "binary numeric op type mismatch"
            )
      )
  KClamp x lo hi -> checkTernary env texMap x lo hi
  KFma a b c -> checkTernary env texMap a b c
  KMix a b t ->
    L.bindEither
      (verifyExpr env texMap a)
      ( \ta ->
          L.bindEither
            (verifyExpr env texMap b)
            ( \tb ->
                L.bindEither
                  (verifyExpr env texMap t)
                  ( \tt ->
                      if sameType ta tb && isNumericType ta && sameType tt KF32
                        then Right ta
                        else Left "KMix requires matching numeric a/b and KF32 factor"
                  )
            )
      )
  KSmoothstep e0 e1 x ->
    L.bindEither
      (verifyExpr env texMap e0)
      ( \t0 ->
          L.bindEither
            (verifyExpr env texMap e1)
            ( \t1 ->
                L.bindEither
                  (verifyExpr env texMap x)
                  ( \tx ->
                      if sameType t0 KF32 && sameType t1 KF32 && sameType tx KF32
                        then Right KF32
                        else Left "KSmoothstep requires KF32 arguments"
                  )
            )
      )
  KSelect c t f ->
    L.bindEither
      (verifyExpr env texMap c)
      ( \tc ->
          L.bindEither
            (verifyExpr env texMap t)
            ( \tt ->
                L.bindEither
                  (verifyExpr env texMap f)
                  ( \tf ->
                      if sameType tc KBool && sameType tt tf
                        then Right tt
                        else Left "KSelect requires KBool condition and matching branch types"
                  )
            )
      )
  KFbm3DGrad p oct _ _ ->
    L.bindEither
      (verifyExpr env texMap p)
      ( \tp ->
          if sameType tp KVec3 && oct >= 1 && oct <= 12
            then Right KVec4
            else Left "KFbm3DGrad requires KVec3 position and octaves 1..12"
      )
  KBumpPerturb n g d s ->
    L.bindEither
      (verifyExpr env texMap n)
      ( \tn ->
          L.bindEither
            (verifyExpr env texMap g)
            ( \tg ->
                L.bindEither
                  (verifyExpr env texMap d)
                  ( \td ->
                      L.bindEither
                        (verifyExpr env texMap s)
                        ( \ts ->
                            if sameType tn KVec3 && sameType tg KVec3 && sameType td KF32 && sameType ts KF32
                              then Right KVec3
                              else Left "KBumpPerturb requires (KVec3, KVec3, KF32, KF32)"
                        )
                  )
            )
      )
  KLoadBuf bname idxExpr ->
    case M.lookup compareString bname bufs of
      Nothing -> Left ("load from unknown buffer: " ++ bname)
      Just elemTy ->
        L.bindEither
          (verifyExpr env texMap idxExpr)
          ( \ity ->
              if sameType ity KI32 || sameType ity KU32
                then Right elemTy
                else Left ("buffer load index must be integer: " ++ bname)
          )
  KSampleTex1D bname uExpr ->
    L.bindEither
      (verifyExpr env texMap uExpr)
      ( \uty ->
          if sameType uty KF32
            then case M.lookup compareString bname bufs of
              Nothing -> Right KVec4
              Just elemTy ->
                if sameType elemTy KVec4
                  then Right KVec4
                  else Left ("1D thermal table buffer must have KVec4 elements: " ++ bname)
            else Left "KSampleTex1D requires KF32 coordinate"
      )
  KSampleTex2D tname uvExpr ->
    L.bindEither
      (verifyExpr env texMap uvExpr)
      ( \uvty ->
          if L.not (sameType uvty KVec2)
            then Left "KSampleTex2D requires KVec2 uv"
            else
              if M.null texMap || M.member compareString tname texMap
                then Right KVec4
                else Left ("unknown 2D texture: " ++ tname)
      )
  KSampleTex3D tname uvwExpr ->
    L.bindEither
      (verifyExpr env texMap uvwExpr)
      ( \uvwty ->
          if L.not (sameType uvwty KVec3)
            then Left "KSampleTex3D requires KVec3 uvw"
            else
              if M.null texMap || M.member compareString tname texMap
                then Right KVec4
                else Left ("unknown 3D texture: " ++ tname)
      )
  KSampleEnv2D tname dirExpr ->
    L.bindEither
      (verifyExpr env texMap dirExpr)
      ( \dty ->
          if L.not (sameType dty KVec3)
            then Left "KSampleEnv2D requires KVec3 direction"
            else
              if M.null texMap || M.member compareString tname texMap
                then Right KVec3
                else Left ("unknown environment texture: " ++ tname)
      )
  KTraceRay aname o d tmin tmax ->
    case M.lookup compareString aname accels of
      Just aty ->
        if sameType aty KAccel
          then
            L.bindEither
              (verifyExpr env texMap o)
              ( \to ->
                  L.bindEither
                    (verifyExpr env texMap d)
                    ( \td ->
                        L.bindEither
                          (verifyExpr env texMap tmin)
                          ( \tt0 ->
                              L.bindEither
                                (verifyExpr env texMap tmax)
                                ( \tt1 ->
                                    if sameType to KVec3 && sameType td KVec3 && sameType tt0 KF32 && sameType tt1 KF32
                                      then Right KHit
                                      else Left "KTraceRay requires (KVec3, KVec3, KF32, KF32)"
                                )
                          )
                    )
              )
          else Left ("unknown static acceleration structure: " ++ aname)
      Nothing -> Left ("unknown static acceleration structure: " ++ aname)
  KTraceRayOccluded aname o d tmin tmax ->
    case M.lookup compareString aname accels of
      Just aty ->
        if sameType aty KAccel
          then
            L.bindEither
              (verifyExpr env texMap o)
              ( \to ->
                  L.bindEither
                    (verifyExpr env texMap d)
                    ( \td ->
                        L.bindEither
                          (verifyExpr env texMap tmin)
                          ( \tt0 ->
                              L.bindEither
                                (verifyExpr env texMap tmax)
                                ( \tt1 ->
                                    if sameType to KVec3 && sameType td KVec3 && sameType tt0 KF32 && sameType tt1 KF32
                                      then Right KBool
                                      else Left "KTraceRayOccluded requires (KVec3, KVec3, KF32, KF32)"
                                )
                          )
                    )
              )
          else Left ("unknown static acceleration structure: " ++ aname)
      Nothing -> Left ("unknown static acceleration structure: " ++ aname)
  KTraceRayMotion aname o d tmin tmax tm ->
    case M.lookup compareString aname accels of
      Just aty ->
        if sameType aty KMotionAccel
          then
            L.bindEither
              (verifyExpr env texMap o)
              ( \to ->
                  L.bindEither
                    (verifyExpr env texMap d)
                    ( \td ->
                        L.bindEither
                          (verifyExpr env texMap tmin)
                          ( \tt0 ->
                              L.bindEither
                                (verifyExpr env texMap tmax)
                                ( \tt1 ->
                                    L.bindEither
                                      (verifyExpr env texMap tm)
                                      ( \ttm ->
                                          if sameType to KVec3 && sameType td KVec3 && sameType tt0 KF32 && sameType tt1 KF32 && sameType ttm KF32
                                            then Right KHit
                                            else Left "KTraceRayMotion requires (KVec3, KVec3, KF32, KF32, KF32)"
                                      )
                                )
                          )
                    )
              )
          else Left ("unknown motion acceleration structure: " ++ aname)
      Nothing -> Left ("unknown motion acceleration structure: " ++ aname)
  KCall fname args ->
    case M.lookup compareString fname funcs of
      Nothing -> Left ("call to unknown kernel helper: " ++ fname)
      Just (argTys, retTy) ->
        L.bindEither
          (L.traverseEither (verifyExpr env texMap) args)
          ( \actualTys ->
              if L.length argTys == L.length actualTys && L.all (\(a, b) -> sameType a b) (L.zip argTys actualTys)
                then Right retTy
                else Left ("argument type mismatch calling " ++ fname)
          )
  where
    checkIntOp ta tb =
      if sameType ta tb && (sameType ta KI32 || sameType ta KU32)
        then Right ta
        else Left "integer bitwise/shift/rem requires matching KI32 or KU32"
    checkCmp ta tb =
      if sameType ta tb && (isNumericType ta || sameType ta KBool)
        then Right KBool
        else Left "comparison operands must match"
    checkTernary eEnv tMap a b c =
      L.bindEither
        (verifyExpr eEnv tMap a)
        ( \ta ->
            L.bindEither
              (verifyExpr eEnv tMap b)
              ( \tb ->
                  L.bindEither
                    (verifyExpr eEnv tMap c)
                    ( \tc ->
                        if sameType ta tb && sameType tb tc && isNumericType ta
                          then Right ta
                          else Left "ternary numeric op requires matching numeric types"
                    )
              )
        )

-- Backward liveness analysis to measure 32-bit register slots live across KTraceRay barriers.
analyzeBlockStats :: IntMap KType -> [KStmt] -> KStats
analyzeBlockStats initTypes stmts =
  let allTypes = collectStmtTypes initTypes stmts
      (_, st) = walkBack allTypes stmts IS.empty (KStats 0 0 0 0)
   in st

collectStmtTypes :: IntMap KType -> [KStmt] -> IntMap KType
collectStmtTypes acc stmts = case stmts of
  [] -> acc
  s : rest ->
    let next = case s of
          KLet vid ty _ -> IM.insert vid ty acc
          KVarDecl vid ty _ -> IM.insert vid ty acc
          KIf _ ts es -> collectStmtTypes (collectStmtTypes acc ts) es
          KFor vid _ _ bs -> collectStmtTypes (IM.insert vid KI32 acc) bs
          KWhile _ bs -> collectStmtTypes acc bs
          _ -> acc
     in collectStmtTypes next rest

liveRegFootprint :: IntMap KType -> IntSet -> Int
liveRegFootprint types liveSet =
  L.foldlStrict
    ( \acc vid -> case IM.lookup vid types of
        Just ty -> acc + typeRegSlots ty
        Nothing -> acc
    )
    0
    (IS.toList liveSet)

exprVars :: KExpr -> IntSet -> IntSet
exprVars expr acc = case expr of
  KVar vid -> IS.insert vid acc
  KParamRef _ -> acc
  KLitF32 _ -> acc
  KLitI32 _ -> acc
  KLitU32 _ -> acc
  KLitBool _ -> acc
  KVecCtor _ es -> L.foldlStrict (\s e -> exprVars e s) acc es
  KSwizzle e _ -> exprVars e acc
  KUnOp _ e -> exprVars e acc
  KBinOp _ a b -> exprVars a (exprVars b acc)
  KClamp a b c -> exprVars a (exprVars b (exprVars c acc))
  KMix a b c -> exprVars a (exprVars b (exprVars c acc))
  KSmoothstep a b c -> exprVars a (exprVars b (exprVars c acc))
  KFma a b c -> exprVars a (exprVars b (exprVars c acc))
  KSelect a b c -> exprVars a (exprVars b (exprVars c acc))
  KFbm3DGrad e _ _ _ -> exprVars e acc
  KBumpPerturb a b c d -> exprVars a (exprVars b (exprVars c (exprVars d acc)))
  KLoadBuf _ e -> exprVars e acc
  KSampleTex1D _ e -> exprVars e acc
  KSampleTex2D _ e -> exprVars e acc
  KSampleTex3D _ e -> exprVars e acc
  KSampleEnv2D _ e -> exprVars e acc
  KTraceRay _ a b c d -> exprVars a (exprVars b (exprVars c (exprVars d acc)))
  KTraceRayOccluded _ a b c d -> exprVars a (exprVars b (exprVars c (exprVars d acc)))
  KTraceRayMotion _ a b c d e -> exprVars a (exprVars b (exprVars c (exprVars d (exprVars e acc))))
  KCall _ es -> L.foldlStrict (\s e -> exprVars e s) acc es

exprHasTrace :: KExpr -> Bool
exprHasTrace expr = case expr of
  KTraceRay _ _ _ _ _ -> True
  KTraceRayOccluded _ _ _ _ _ -> True
  KTraceRayMotion _ _ _ _ _ _ -> True
  KVecCtor _ es -> L.any exprHasTrace es
  KSwizzle e _ -> exprHasTrace e
  KUnOp _ e -> exprHasTrace e
  KBinOp _ a b -> exprHasTrace a || exprHasTrace b
  KClamp a b c -> exprHasTrace a || exprHasTrace b || exprHasTrace c
  KMix a b c -> exprHasTrace a || exprHasTrace b || exprHasTrace c
  KSmoothstep a b c -> exprHasTrace a || exprHasTrace b || exprHasTrace c
  KFma a b c -> exprHasTrace a || exprHasTrace b || exprHasTrace c
  KSelect a b c -> exprHasTrace a || exprHasTrace b || exprHasTrace c
  KFbm3DGrad e _ _ _ -> exprHasTrace e
  KBumpPerturb a b c d -> exprHasTrace a || exprHasTrace b || exprHasTrace c || exprHasTrace d
  KLoadBuf _ e -> exprHasTrace e
  KSampleTex1D _ e -> exprHasTrace e
  KSampleTex2D _ e -> exprHasTrace e
  KSampleTex3D _ e -> exprHasTrace e
  KSampleEnv2D _ e -> exprHasTrace e
  KCall _ es -> L.any exprHasTrace es
  _ -> False

exprFbmCount :: KExpr -> Int
exprFbmCount expr = case expr of
  KFbm3DGrad e _ _ _ -> 1 + exprFbmCount e
  KVecCtor _ es -> L.foldlStrict (\n e -> n + exprFbmCount e) 0 es
  KSwizzle e _ -> exprFbmCount e
  KUnOp _ e -> exprFbmCount e
  KBinOp _ a b -> exprFbmCount a + exprFbmCount b
  KClamp a b c -> exprFbmCount a + exprFbmCount b + exprFbmCount c
  KMix a b c -> exprFbmCount a + exprFbmCount b + exprFbmCount c
  KSmoothstep a b c -> exprFbmCount a + exprFbmCount b + exprFbmCount c
  KFma a b c -> exprFbmCount a + exprFbmCount b + exprFbmCount c
  KSelect a b c -> exprFbmCount a + exprFbmCount b + exprFbmCount c
  KBumpPerturb a b c d -> exprFbmCount a + exprFbmCount b + exprFbmCount c + exprFbmCount d
  KLoadBuf _ e -> exprFbmCount e
  KSampleTex1D _ e -> exprFbmCount e
  KSampleTex2D _ e -> exprFbmCount e
  KSampleTex3D _ e -> exprFbmCount e
  KSampleEnv2D _ e -> exprFbmCount e
  KTraceRay _ a b c d -> exprFbmCount a + exprFbmCount b + exprFbmCount c + exprFbmCount d
  KTraceRayOccluded _ a b c d -> exprFbmCount a + exprFbmCount b + exprFbmCount c + exprFbmCount d
  KTraceRayMotion _ a b c d e -> exprFbmCount a + exprFbmCount b + exprFbmCount c + exprFbmCount d + exprFbmCount e
  KCall _ es -> L.foldlStrict (\n e -> n + exprFbmCount e) 0 es
  _ -> 0

walkBack :: IntMap KType -> [KStmt] -> IntSet -> KStats -> (IntSet, KStats)
walkBack types stmts liveOut stats =
  L.foldlStrict step (liveOut, stats) (L.reverse stmts)
  where
    step (liveAfter, st) stmt = case stmt of
      KLet vid _ expr ->
        let across = IS.delete vid liveAfter
            st1 = recordExprStats types across expr st
         in (exprVars expr across, st1)
      KVarDecl vid _ expr ->
        let across = IS.delete vid liveAfter
            st1 = recordExprStats types across expr st
         in (exprVars expr across, st1)
      KAssign vid expr ->
        let across = IS.delete vid liveAfter
            st1 = recordExprStats types across expr st
         in (exprVars expr across, st1)
      KStoreBuf _ idxExpr valExpr ->
        let st1 = recordExprStats types liveAfter valExpr (recordExprStats types liveAfter idxExpr st)
         in (exprVars idxExpr (exprVars valExpr liveAfter), st1)
      KReturn mbExpr -> case mbExpr of
        Nothing -> (IS.empty, st)
        Just e ->
          let st1 = recordExprStats types IS.empty e st
           in (exprVars e IS.empty, st1)
      KBreak -> (liveAfter, st)
      KIf cond ts es ->
        let (liveT, stT) = walkBack types ts liveAfter (KStats 0 0 0 0)
            (liveE, stE) = walkBack types es liveAfter (KStats 0 0 0 0)
            mergedLive = IS.union liveT liveE
            stBranch = mergeStats st (mergeStats (KStats 0 0 0 1) (mergeStats stT stE))
            stFinal = recordExprStats types mergedLive cond stBranch
         in (exprVars cond mergedLive, stFinal)
      KFor vid sExpr lExpr body ->
        -- Two backward passes approximate loop-carried live variables across KTraceRay.
        let (live1, _) = walkBack types body liveAfter (KStats 0 0 0 0)
            loopOut = IS.union liveAfter (IS.delete vid live1)
            (live2, stBody) = walkBack types body loopOut (KStats 0 0 0 0)
            liveBeforeBody = IS.delete vid (IS.union liveAfter live2)
            st1 = mergeStats st stBody
            st2 = recordExprStats types liveBeforeBody lExpr (recordExprStats types liveBeforeBody sExpr st1)
         in (exprVars sExpr (exprVars lExpr liveBeforeBody), st2)
      KWhile cond body ->
        let (live1, _) = walkBack types body liveAfter (KStats 0 0 0 0)
            loopOut = IS.union liveAfter (exprVars cond live1)
            (live2, stBody) = walkBack types body loopOut (KStats 0 0 0 0)
            liveBefore = IS.union liveAfter live2
            st1 = mergeStats st stBody
            st2 = recordExprStats types liveBefore cond st1
         in (exprVars cond liveBefore, st2)

recordExprStats :: IntMap KType -> IntSet -> KExpr -> KStats -> KStats
recordExprStats types liveAcross expr (KStats maxLive traces fbms branches) =
  let hasTrace = exprHasTrace expr
      fbmAdd = exprFbmCount expr
      liveHere = if hasTrace then liveRegFootprint types liveAcross else 0
      traceAdd = if hasTrace then 1 else 0
   in KStats (L.max maxLive liveHere) (traces + traceAdd) (fbms + fbmAdd) branches

-- Detailed per-barrier live-register report and compile-time register budget gate.
typeBrief :: KType -> String
typeBrief ty = case ty of
  KVoid -> "void"
  KF32 -> "f32"
  KH16 -> "h16"
  KI32 -> "i32"
  KU32 -> "u32"
  KU8 -> "u8"
  KBool -> "bool"
  KVec2 -> "vec2"
  KVec3 -> "vec3"
  KPackedVec3 -> "pvec3"
  KVec4 -> "vec4"
  KUVec2 -> "uvec2"
  KHVec3 -> "hvec3"
  KHVec4 -> "hvec4"
  KHit -> "hit"
  KBuffer _ _ -> "buf"
  KAccel -> "accel"
  KMotionAccel -> "motion_accel"
  KTex2D -> "tex2d"
  KTex3D -> "tex3d"

exprTraceAccels :: KExpr -> [String]
exprTraceAccels expr = case expr of
  KTraceRay aname a b c d ->
    aname : L.concatMap exprTraceAccels [a, b, c, d]
  KTraceRayOccluded aname a b c d ->
    aname : L.concatMap exprTraceAccels [a, b, c, d]
  KTraceRayMotion aname a b c d e ->
    aname : L.concatMap exprTraceAccels [a, b, c, d, e]
  KVecCtor _ es -> L.concatMap exprTraceAccels es
  KSwizzle e _ -> exprTraceAccels e
  KUnOp _ e -> exprTraceAccels e
  KBinOp _ a b -> L.append (exprTraceAccels a) (exprTraceAccels b)
  KClamp a b c -> L.concatMap exprTraceAccels [a, b, c]
  KMix a b c -> L.concatMap exprTraceAccels [a, b, c]
  KSmoothstep a b c -> L.concatMap exprTraceAccels [a, b, c]
  KFma a b c -> L.concatMap exprTraceAccels [a, b, c]
  KSelect a b c -> L.concatMap exprTraceAccels [a, b, c]
  KFbm3DGrad e _ _ _ -> exprTraceAccels e
  KBumpPerturb a b c d -> L.concatMap exprTraceAccels [a, b, c, d]
  KLoadBuf _ e -> exprTraceAccels e
  KSampleTex1D _ e -> exprTraceAccels e
  KSampleTex2D _ e -> exprTraceAccels e
  KSampleTex3D _ e -> exprTraceAccels e
  KSampleEnv2D _ e -> exprTraceAccels e
  KCall _ es -> L.concatMap exprTraceAccels es
  _ -> []

buildBarrierAt :: String -> IntMap String -> IntMap KType -> IntSet -> String -> TraceBarrier
buildBarrierAt owner labels types liveSet accelName =
  let toSlot vid =
        let ty = case IM.lookup vid types of
              Just found -> found
              Nothing -> KF32
            lbl = case IM.lookup vid labels of
              Just s -> s
              Nothing -> "v" ++ showInt vid
            slots = typeRegSlots ty
         in LiveVarSlot vid lbl ty slots
      vars = L.map toSlot (IS.toList liveSet)
      total = L.foldlStrict (\n (LiveVarSlot _ _ _ s) -> n + s) 0 vars
   in TraceBarrier owner accelName total vars

walkBackBarriers ::
  String ->
  IntMap String ->
  IntMap KType ->
  [KStmt] ->
  IntSet ->
  (IntSet, [TraceBarrier])
walkBackBarriers owner labels types stmts liveOut =
  L.foldlStrict step (liveOut, []) (L.reverse stmts)
  where
    fromExpr liveAcross expr rest =
      let accels = exprTraceAccels expr
          here = L.map (buildBarrierAt owner labels types liveAcross) accels
       in L.append here rest
    step (liveAfter, acc) stmt = case stmt of
      KLet vid _ expr ->
        let across = IS.delete vid liveAfter
         in (exprVars expr across, fromExpr across expr acc)
      KVarDecl vid _ expr ->
        let across = IS.delete vid liveAfter
         in (exprVars expr across, fromExpr across expr acc)
      KAssign vid expr ->
        let across = IS.delete vid liveAfter
         in (exprVars expr across, fromExpr across expr acc)
      KStoreBuf _ idxExpr valExpr ->
        let acc1 = fromExpr liveAfter valExpr (fromExpr liveAfter idxExpr acc)
         in (exprVars idxExpr (exprVars valExpr liveAfter), acc1)
      KReturn mbExpr -> case mbExpr of
        Nothing -> (IS.empty, acc)
        Just e -> (exprVars e IS.empty, fromExpr IS.empty e acc)
      KBreak -> (liveAfter, acc)
      KIf cond ts es ->
        let (liveT, bT) = walkBackBarriers owner labels types ts liveAfter
            (liveE, bE) = walkBackBarriers owner labels types es liveAfter
            merged = IS.union liveT liveE
            acc1 = fromExpr merged cond (L.append bT (L.append bE acc))
         in (exprVars cond merged, acc1)
      KFor vid sExpr lExpr body ->
        let (live1, _) = walkBackBarriers owner labels types body liveAfter
            loopOut = IS.union liveAfter (IS.delete vid live1)
            (live2, bBody) = walkBackBarriers owner labels types body loopOut
            liveBefore = IS.delete vid (IS.union liveAfter live2)
            acc1 = fromExpr liveBefore sExpr (fromExpr liveBefore lExpr (L.append bBody acc))
         in (exprVars sExpr (exprVars lExpr liveBefore), acc1)
      KWhile cond body ->
        let (live1, _) = walkBackBarriers owner labels types body liveAfter
            loopOut = IS.union liveAfter (exprVars cond live1)
            (live2, bBody) = walkBackBarriers owner labels types body loopOut
            liveBefore = IS.union liveAfter live2
            acc1 = fromExpr liveBefore cond (L.append bBody acc)
         in (exprVars cond liveBefore, acc1)

analyzeModuleBarriers :: IntMap String -> KModule -> [TraceBarrier]
analyzeModuleBarriers labels (KModule funcs kernels) =
  let funcBarriers (KFunc fname params _ stmts) =
        let initVars = L.foldlStrict (\m (vid, _, ty) -> IM.insert vid ty m) IM.empty params
            paramLabels = L.foldlStrict (\m (vid, pname, _) -> IM.insert vid pname m) labels params
            allTypes = collectStmtTypes initVars stmts
         in L.snd (walkBackBarriers fname paramLabels allTypes stmts IS.empty)
      kernBarriers (KKernel kname _ _ stmts) =
        let allTypes = collectStmtTypes IM.empty stmts
         in L.snd (walkBackBarriers kname labels allTypes stmts IS.empty)
   in L.append (L.concatMap funcBarriers funcs) (L.concatMap kernBarriers kernels)

formatTraceBarrier :: TraceBarrier -> String
formatTraceBarrier (TraceBarrier owner accel total vars) =
  let renderVar (LiveVarSlot vid lbl ty slots) =
        lbl ++ "(v" ++ showInt vid ++ ":" ++ typeBrief ty ++ "=" ++ showInt slots ++ ")"
   in owner
        ++ " @ KTraceRay("
        ++ accel
        ++ "): "
        ++ showInt total
        ++ " slots ["
        ++ L.intercalate ", " (L.map renderVar vars)
        ++ "]"

verifyKernelModuleWithBudget :: Int -> IntMap String -> KModule -> Either String KStats
verifyKernelModuleWithBudget maxSlots labels kMod =
  L.bindEither
    (verifyKernelModule kMod)
    ( \stats ->
        if maxSlots <= 0 || statsMaxLiveAcrossTrace stats <= maxSlots
          then Right stats
          else
            let over =
                  L.filter
                    (\b -> barrierTotalSlots b > maxSlots)
                    (analyzeModuleBarriers labels kMod)
                detail = case over of
                  b : _ -> formatTraceBarrier b
                  [] -> showInt (statsMaxLiveAcrossTrace stats) ++ " slots"
             in Left
                  ( "register budget exceeded across raytrace barrier (budget="
                      ++ showInt maxSlots
                      ++ "): "
                      ++ detail
                  )
    )

-- Trace-barrier-safe local Common Subexpression Elimination (CSE).
-- Deduplicates identical pure KLet expressions within a basic block while
-- flushing across KTraceRay / KTraceRayMotion barriers, stores, mutations,
-- and loop boundaries so live ranges are never stretched across raytraces.
traverseMaybe :: forall a b. (a -> Maybe b) -> [a] -> Maybe [b]
traverseMaybe f xs = case xs of
  [] -> Just []
  x : rest -> case f x of
    Nothing -> Nothing
    Just y -> case traverseMaybe f rest of
      Nothing -> Nothing
      Just ys -> Just (y : ys)

exprKey :: KExpr -> Maybe String
exprKey expr = case expr of
  KVar vid -> Just ("v" ++ showInt vid)
  KParamRef p -> Just ("p:" ++ p)
  KLitF32 d -> Just ("f:" ++ formatDouble 6 d)
  KLitI32 n -> Just ("i:" ++ showInt n)
  KLitU32 n -> Just ("u:" ++ showInt n)
  KLitBool b -> Just (if b then "b:1" else "b:0")
  KVecCtor ty es ->
    case traverseMaybe exprKey es of
      Just ks -> Just ("vc:" ++ typeBrief ty ++ "(" ++ L.intercalate "," ks ++ ")")
      Nothing -> Nothing
  KSwizzle a f ->
    case exprKey a of
      Just ka -> Just ("sw:" ++ ka ++ "." ++ f)
      Nothing -> Nothing
  KUnOp op a ->
    case exprKey a of
      Just ka -> Just ("uop:" ++ showInt (unOpCode op) ++ "(" ++ ka ++ ")")
      Nothing -> Nothing
  KBinOp op a b ->
    case (exprKey a, exprKey b) of
      (Just ka, Just kb) -> Just ("bop:" ++ showInt (binOpCode op) ++ "(" ++ ka ++ "," ++ kb ++ ")")
      _ -> Nothing
  KClamp a b c ->
    case traverseMaybe exprKey [a, b, c] of
      Just ks -> Just ("clamp(" ++ L.intercalate "," ks ++ ")")
      Nothing -> Nothing
  KMix a b c ->
    case traverseMaybe exprKey [a, b, c] of
      Just ks -> Just ("mix(" ++ L.intercalate "," ks ++ ")")
      Nothing -> Nothing
  KSmoothstep a b c ->
    case traverseMaybe exprKey [a, b, c] of
      Just ks -> Just ("sstep(" ++ L.intercalate "," ks ++ ")")
      Nothing -> Nothing
  KFma a b c ->
    case traverseMaybe exprKey [a, b, c] of
      Just ks -> Just ("fma(" ++ L.intercalate "," ks ++ ")")
      Nothing -> Nothing
  KSelect a b c ->
    case traverseMaybe exprKey [a, b, c] of
      Just ks -> Just ("sel(" ++ L.intercalate "," ks ++ ")")
      Nothing -> Nothing
  KFbm3DGrad p oct r w ->
    case exprKey p of
      Just kp ->
        Just
          ( "fbm("
              ++ kp
              ++ ","
              ++ showInt oct
              ++ ","
              ++ formatDouble 6 r
              ++ ","
              ++ formatDouble 6 w
              ++ ")"
          )
      Nothing -> Nothing
  KBumpPerturb a b c d ->
    case traverseMaybe exprKey [a, b, c, d] of
      Just ks -> Just ("bump(" ++ L.intercalate "," ks ++ ")")
      Nothing -> Nothing
  KSampleTex1D t u ->
    case exprKey u of
      Just ku -> Just ("t1d:" ++ t ++ "(" ++ ku ++ ")")
      Nothing -> Nothing
  KSampleTex2D t uv ->
    case exprKey uv of
      Just kuv -> Just ("t2d:" ++ t ++ "(" ++ kuv ++ ")")
      Nothing -> Nothing
  KSampleTex3D t uvw ->
    case exprKey uvw of
      Just kuvw -> Just ("t3d:" ++ t ++ "(" ++ kuvw ++ ")")
      Nothing -> Nothing
  KSampleEnv2D t d ->
    case exprKey d of
      Just kd -> Just ("env:" ++ t ++ "(" ++ kd ++ ")")
      Nothing -> Nothing
  _ -> Nothing
  where
    unOpCode op = case op of
      KNeg -> 1
      KNot -> 2
      KSqrt -> 3
      KAbs -> 4
      KFloor -> 5
      KSin -> 6
      KCos -> 7
      KExp -> 8
      KLog -> 9
      KLog2 -> 17
      KRound -> 18
      KNorm -> 10
      KLen -> 11
      KIntToF32 -> 12
      KF32ToI32 -> 19
      KF32ToU32 -> 20
      KI32ToU32 -> 21
      KU32ToI32 -> 22
      KU32ToU8 -> 23
      KPackVec3 -> 24
      KUnpackVec3 -> 25
      KF32ToH16 -> 13
      KH16ToF32 -> 14
      KVec3ToHVec3 -> 15
      KHVec3ToVec3 -> 16
    binOpCode op = case op of
      KAdd -> 1
      KSub -> 2
      KMul -> 3
      KDiv -> 4
      KMin -> 5
      KMax -> 6
      KPow -> 7
      KDot -> 8
      KCross -> 9
      KMod -> 10
      KAtan2 -> 19
      KBitAnd -> 20
      KBitOr -> 21
      KBitXor -> 22
      KShl -> 23
      KShr -> 24
      KRem -> 25
      KLt -> 11
      KLe -> 12
      KGt -> 13
      KGe -> 14
      KEq -> 15
      KNe -> 16
      KAnd -> 17
      KOr -> 18

isTrivialAtom :: KExpr -> Bool
isTrivialAtom e = case e of
  KVar _ -> True
  KParamRef _ -> True
  KLitF32 _ -> True
  KLitI32 _ -> True
  KLitU32 _ -> True
  KLitBool _ -> True
  _ -> False

substExprVars :: IntMap Int -> KExpr -> KExpr
substExprVars subst expr = case expr of
  KVar vid -> case IM.lookup vid subst of
    Just target -> KVar target
    Nothing -> expr
  KVecCtor ty es -> KVecCtor ty (L.map (substExprVars subst) es)
  KSwizzle a f -> KSwizzle (substExprVars subst a) f
  KUnOp op a -> KUnOp op (substExprVars subst a)
  KBinOp op a b -> KBinOp op (substExprVars subst a) (substExprVars subst b)
  KClamp a b c -> KClamp (substExprVars subst a) (substExprVars subst b) (substExprVars subst c)
  KMix a b c -> KMix (substExprVars subst a) (substExprVars subst b) (substExprVars subst c)
  KSmoothstep a b c -> KSmoothstep (substExprVars subst a) (substExprVars subst b) (substExprVars subst c)
  KFma a b c -> KFma (substExprVars subst a) (substExprVars subst b) (substExprVars subst c)
  KSelect a b c -> KSelect (substExprVars subst a) (substExprVars subst b) (substExprVars subst c)
  KFbm3DGrad a o r w -> KFbm3DGrad (substExprVars subst a) o r w
  KBumpPerturb a b c d ->
    KBumpPerturb (substExprVars subst a) (substExprVars subst b) (substExprVars subst c) (substExprVars subst d)
  KLoadBuf n a -> KLoadBuf n (substExprVars subst a)
  KSampleTex1D n a -> KSampleTex1D n (substExprVars subst a)
  KSampleTex2D n a -> KSampleTex2D n (substExprVars subst a)
  KSampleTex3D n a -> KSampleTex3D n (substExprVars subst a)
  KSampleEnv2D n a -> KSampleEnv2D n (substExprVars subst a)
  KTraceRay n a b c d ->
    KTraceRay n (substExprVars subst a) (substExprVars subst b) (substExprVars subst c) (substExprVars subst d)
  KTraceRayOccluded n a b c d ->
    KTraceRayOccluded n (substExprVars subst a) (substExprVars subst b) (substExprVars subst c) (substExprVars subst d)
  KTraceRayMotion n a b c d t ->
    KTraceRayMotion
      n
      (substExprVars subst a)
      (substExprVars subst b)
      (substExprVars subst c)
      (substExprVars subst d)
      (substExprVars subst t)
  KCall fn es -> KCall fn (L.map (substExprVars subst) es)
  _ -> expr

cseBlock :: IntMap Int -> Map String Int -> [KStmt] -> [KStmt]
cseBlock subst table stmts = case stmts of
  [] -> []
  s : rest -> case s of
    KLet vid ty rhs ->
      let rhs' = substExprVars subst rhs
       in if exprHasTrace rhs'
            then KLet vid ty rhs' : cseBlock subst M.empty rest
            else
              if isTrivialAtom rhs'
                then KLet vid ty rhs' : cseBlock subst table rest
                else case exprKey rhs' of
                  Nothing -> KLet vid ty rhs' : cseBlock subst table rest
                  Just key ->
                    case M.lookup compareString key table of
                      Just existingVid ->
                        cseBlock (IM.insert vid existingVid subst) table rest
                      Nothing ->
                        KLet vid ty rhs' : cseBlock subst (M.insert compareString key vid table) rest
    KVarDecl vid ty rhs ->
      let rhs' = substExprVars subst rhs
          table' = if exprHasTrace rhs' then M.empty else table
       in KVarDecl vid ty rhs' : cseBlock subst table' rest
    KAssign vid rhs ->
      let rhs' = substExprVars subst rhs
       in KAssign vid rhs' : cseBlock subst M.empty rest
    KStoreBuf b idx val ->
      let idx' = substExprVars subst idx
          val' = substExprVars subst val
       in KStoreBuf b idx' val' : cseBlock subst M.empty rest
    KIf cond ts es ->
      let cond' = substExprVars subst cond
          ts' = cseBlock subst M.empty ts
          es' = cseBlock subst M.empty es
       in KIf cond' ts' es' : cseBlock subst M.empty rest
    KFor vid a b body ->
      let a' = substExprVars subst a
          b' = substExprVars subst b
          body' = cseBlock subst M.empty body
       in KFor vid a' b' body' : cseBlock subst M.empty rest
    KWhile cond body ->
      let cond' = substExprVars subst cond
          body' = cseBlock subst M.empty body
       in KWhile cond' body' : cseBlock subst M.empty rest
    KBreak -> KBreak : cseBlock subst M.empty rest
    KReturn mb ->
      let mb' = case mb of
            Nothing -> Nothing
            Just e -> Just (substExprVars subst e)
       in KReturn mb' : cseBlock subst M.empty rest

cseKernelModule :: KModule -> KModule
cseKernelModule (KModule funcs kernels) =
  let cseFunc (KFunc n ps r ss) = KFunc n ps r (cseBlock IM.empty M.empty ss)
      cseKern (KKernel n bs g ss) = KKernel n bs g (cseBlock IM.empty M.empty ss)
   in KModule (L.map cseFunc funcs) (L.map cseKern kernels)
