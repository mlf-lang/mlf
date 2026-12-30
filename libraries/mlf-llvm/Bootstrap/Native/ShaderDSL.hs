-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.ShaderDSL where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.Map as M
import Bootstrap.NCG.Metal
  ( MetalArtifact,
    emitMetalModuleWithBudget,
    metalSource,
    metalStats,
  )
import Bootstrap.Native.KernelIR
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Phantom GPU scalar, vector, half-precision, and intersection domain tags.
data GVoid = GVoid

data F32 = F32

data H16 = H16

data I32 = I32

data U32 = U32

data U8 = U8

data GBool = GBool

data Vec2 = Vec2

data Vec3 = Vec3

data PackedVec3 = PackedVec3

data Vec4 = Vec4

data UVec2 = UVec2

data HVec3 = HVec3

data HVec4 = HVec4

data Hit = Hit

-- Phantom address-space, buffer-access, and acceleration-structure mode tags.
data Device = Device

data Constant = Constant

data Thread = Thread

data ReadOnly = ReadOnly

data ReadWrite = ReadWrite

data StaticAccel = StaticAccel

data MotionAccel = MotionAccel

data ProxyG a = ProxyG

-- Phantom-typed KernelIR expression, mutable local register, and resource handles.
data Exp a = Exp KExpr

unExp :: forall a. Exp a -> KExpr
unExp (Exp e) = e

data Var a = Var !Int

varId :: forall a. Var a -> Int
varId (Var vid) = vid

readVar :: forall a. Var a -> Exp a
readVar (Var vid) = Exp (KVar vid)

data Buf space access a = Buf String

bufName :: forall space access a. Buf space access a -> String
bufName (Buf s) = s

data Tex2D = Tex2D String

texName :: Tex2D -> String
texName (Tex2D s) = s

data Tex3D = Tex3D String

tex3Name :: Tex3D -> String
tex3Name (Tex3D s) = s

data Accel mode = Accel String

accelName :: forall mode. Accel mode -> String
accelName (Accel s) = s

data FnSig args ret = FnSig String [KType] KType

fnSigName :: forall args ret. FnSig args ret -> String
fnSigName (FnSig s _ _) = s

-- Static reification from phantom GPU domain tags to KernelIR KType.
class GpuType a where
  gpuTypeOf :: ProxyG a -> KType

instance GpuType GVoid where
  gpuTypeOf _ = KVoid

instance GpuType F32 where
  gpuTypeOf _ = KF32

instance GpuType H16 where
  gpuTypeOf _ = KH16

instance GpuType I32 where
  gpuTypeOf _ = KI32

instance GpuType U32 where
  gpuTypeOf _ = KU32

instance GpuType U8 where
  gpuTypeOf _ = KU8

instance GpuType GBool where
  gpuTypeOf _ = KBool

instance GpuType Vec2 where
  gpuTypeOf _ = KVec2

instance GpuType Vec3 where
  gpuTypeOf _ = KVec3

instance GpuType PackedVec3 where
  gpuTypeOf _ = KPackedVec3

instance GpuType Vec4 where
  gpuTypeOf _ = KVec4

instance GpuType UVec2 where
  gpuTypeOf _ = KUVec2

instance GpuType HVec3 where
  gpuTypeOf _ = KHVec3

instance GpuType HVec4 where
  gpuTypeOf _ = KHVec4

instance GpuType Hit where
  gpuTypeOf _ = KHit

expType :: forall a. (GpuType a) => Exp a -> KType
expType =
  let witness :: forall b. (GpuType b) => ProxyG b -> Exp b -> KType
      witness p _ = gpuTypeOf p
   in witness ProxyG

bufElemType :: forall space access a. (GpuType a) => Buf space access a -> KType
bufElemType =
  let witness :: forall s ac b. (GpuType b) => ProxyG b -> Buf s ac b -> KType
      witness p _ = gpuTypeOf p
   in witness ProxyG

shaderRetType :: forall a. (GpuType a) => ShaderM (Exp a) -> KType
shaderRetType =
  let witness :: forall b. (GpuType b) => ProxyG b -> ShaderM (Exp b) -> KType
      witness p _ = gpuTypeOf p
   in witness ProxyG

-- ShaderM: deterministic, zero-GC statement builder tracking named register labels
-- for per-barrier raytrace register-pressure diagnostics.
data ShaderState = ShaderState !Int [KStmt] (IntMap String)

data ShaderM a = ShaderM (ShaderState -> (a, ShaderState))

runShaderM :: forall a. ShaderM a -> ShaderState -> (a, ShaderState)
runShaderM (ShaderM f) st = f st

shaderPure :: forall a. a -> ShaderM a
shaderPure x = ShaderM (\st -> (x, st))

shaderBind :: forall a b. ShaderM a -> (a -> ShaderM b) -> ShaderM b
shaderBind m k =
  ShaderM
    ( \st0 ->
        case runShaderM m st0 of
          (a, st1) -> runShaderM (k a) st1
    )

instance Functor ShaderM where
  fmap f m = shaderBind m (\x -> shaderPure (f x))

instance Applicative ShaderM where
  pure = shaderPure
  (<*>) mf mx = shaderBind mf (\f -> shaderBind mx (\x -> shaderPure (f x)))

instance Monad ShaderM where
  (>>=) = shaderBind

allocReg :: String -> ShaderM Int
allocReg label =
  ShaderM
    ( \(ShaderState n stmts labels) ->
        let next = n + 1
            labels' =
              if eqString label ""
                then labels
                else IM.insert n label labels
         in seq next (seq labels' (n, ShaderState next stmts labels'))
    )

emitKStmt :: KStmt -> ShaderM ()
emitKStmt stmt =
  ShaderM (\(ShaderState n stmts labels) -> ((), ShaderState n (stmt : stmts) labels))

captureStmts :: forall a. ShaderM a -> ShaderM (a, [KStmt])
captureStmts body =
  ShaderM
    ( \(ShaderState n outerStmts labels) ->
        case runShaderM body (ShaderState n [] labels) of
          (res, ShaderState n1 innerRev labels1) ->
            ((res, L.reverse innerRev), ShaderState n1 outerStmts labels1)
    )

-- Explicit lexical scope combinator: documents and isolates temporary bindings
-- that die before a subsequent traceStatic / traceMotion suspension barrier.
scoped :: forall a. ShaderM a -> ShaderM a
scoped action = action

letNamed :: forall a. (GpuType a) => String -> Exp a -> ShaderM (Exp a)
letNamed label rhs = do
  vid <- allocReg label
  emitKStmt (KLet vid (expType rhs) (unExp rhs))
  pure (Exp (KVar vid))

let_ :: forall a. (GpuType a) => Exp a -> ShaderM (Exp a)
let_ = letNamed ""

varNamed :: forall a. (GpuType a) => String -> Exp a -> ShaderM (Var a)
varNamed label initVal = do
  vid <- allocReg label
  emitKStmt (KVarDecl vid (expType initVal) (unExp initVal))
  pure (Var vid)

var :: forall a. (GpuType a) => Exp a -> ShaderM (Var a)
var = varNamed ""

setVar :: forall a. Var a -> Exp a -> ShaderM ()
setVar (Var vid) rhs = emitKStmt (KAssign vid (unExp rhs))

if_ :: Exp GBool -> ShaderM () -> ShaderM () -> ShaderM ()
if_ cond thenBranch elseBranch = do
  (_, ts) <- captureStmts thenBranch
  (_, es) <- captureStmts elseBranch
  emitKStmt (KIf (unExp cond) ts es)

when_ :: Exp GBool -> ShaderM () -> ShaderM ()
when_ cond thenBranch = if_ cond thenBranch (pure ())

-- Short-circuiting value-returning conditional in ShaderM: avoids eager
-- evaluation of expensive branches (such as 5-octave 3D Perlin FBM on cold armor).
ifVal :: forall a. (GpuType a) => Exp GBool -> ShaderM (Exp a) -> ShaderM (Exp a) -> ShaderM (Exp a)
ifVal cond thenBranch elseBranch = do
  let rty = shaderRetType thenBranch
  outVar <- var (Exp (defaultZeroExpr rty))
  if_
    cond
    ( do
        tv <- thenBranch
        setVar outVar tv
    )
    ( do
        ev <- elseBranch
        setVar outVar ev
    )
  pure (readVar outVar)

for_ :: Exp I32 -> Exp I32 -> (Exp I32 -> ShaderM ()) -> ShaderM ()
for_ start limit bodyFn = do
  iv <- allocReg "loop_i"
  (_, bodyStmts) <- captureStmts (bodyFn (Exp (KVar iv)))
  emitKStmt (KFor iv (unExp start) (unExp limit) bodyStmts)

while_ :: Exp GBool -> ShaderM () -> ShaderM ()
while_ cond body = do
  (_, bodyStmts) <- captureStmts body
  emitKStmt (KWhile (unExp cond) bodyStmts)

break_ :: ShaderM ()
break_ = emitKStmt KBreak

returnVoid :: ShaderM ()
returnVoid = emitKStmt (KReturn Nothing)

-- Scalar and vector literals / constructors.
f32 :: Double -> Exp F32
f32 d = Exp (KLitF32 d)

h16 :: Double -> Exp H16
h16 d = Exp (KUnOp KF32ToH16 (KLitF32 d))

i32 :: Int -> Exp I32
i32 n = Exp (KLitI32 n)

u32 :: Int -> Exp U32
u32 n = Exp (KLitU32 n)

gbool :: Bool -> Exp GBool
gbool b = Exp (KLitBool b)

gtrue :: Exp GBool
gtrue = Exp (KLitBool True)

gfalse :: Exp GBool
gfalse = Exp (KLitBool False)

vec2 :: Exp F32 -> Exp F32 -> Exp Vec2
vec2 (Exp x) (Exp y) = Exp (KVecCtor KVec2 [x, y])

vec3 :: Exp F32 -> Exp F32 -> Exp F32 -> Exp Vec3
vec3 (Exp x) (Exp y) (Exp z) = Exp (KVecCtor KVec3 [x, y, z])

vec3Splat :: Double -> Exp Vec3
vec3Splat d = vec3 (f32 d) (f32 d) (f32 d)

vec4 :: Exp F32 -> Exp F32 -> Exp F32 -> Exp F32 -> Exp Vec4
vec4 (Exp x) (Exp y) (Exp z) (Exp w) = Exp (KVecCtor KVec4 [x, y, z, w])

hvec3 :: Exp F32 -> Exp F32 -> Exp F32 -> Exp HVec3
hvec3 x y z = toHalf3 (vec3 x y z)

hvec4 :: Exp F32 -> Exp F32 -> Exp F32 -> Exp F32 -> Exp HVec4
hvec4 (Exp x) (Exp y) (Exp z) (Exp w) = Exp (KVecCtor KHVec4 [x, y, z, w])

-- Precision & scalar conversions.
i32ToF32 :: Exp I32 -> Exp F32
i32ToF32 (Exp e) = Exp (KUnOp KIntToF32 e)

u32ToF32 :: Exp U32 -> Exp F32
u32ToF32 (Exp e) = Exp (KUnOp KIntToF32 e)

f32ToI32 :: Exp F32 -> Exp I32
f32ToI32 (Exp e) = Exp (KUnOp KF32ToI32 e)

f32ToU32 :: Exp F32 -> Exp U32
f32ToU32 (Exp e) = Exp (KUnOp KF32ToU32 e)

i32ToU32 :: Exp I32 -> Exp U32
i32ToU32 (Exp e) = Exp (KUnOp KI32ToU32 e)

u32ToI32 :: Exp U32 -> Exp I32
u32ToI32 (Exp e) = Exp (KUnOp KU32ToI32 e)

u32ToU8 :: Exp U32 -> Exp U8
u32ToU8 (Exp e) = Exp (KUnOp KU32ToU8 e)

i32ToU8 :: Exp I32 -> Exp U8
i32ToU8 (Exp e) = Exp (KUnOp KU32ToU8 e)

packVec3 :: Exp Vec3 -> Exp PackedVec3
packVec3 (Exp e) = Exp (KUnOp KPackVec3 e)

unpackVec3 :: Exp PackedVec3 -> Exp Vec3
unpackVec3 (Exp e) = Exp (KUnOp KUnpackVec3 e)

toHalf :: Exp F32 -> Exp H16
toHalf (Exp e) = Exp (KUnOp KF32ToH16 e)

fromHalf :: Exp H16 -> Exp F32
fromHalf (Exp e) = Exp (KUnOp KH16ToF32 e)

toHalf3 :: Exp Vec3 -> Exp HVec3
toHalf3 (Exp e) = Exp (KUnOp KVec3ToHVec3 e)

fromHalf3 :: Exp HVec3 -> Exp Vec3
fromHalf3 (Exp e) = Exp (KUnOp KHVec3ToVec3 e)

-- Collision-free polymorphic GPU arithmetic (works alongside both MLF.Primitive and Prelude).
class (GpuType a) => GpuNum a where
  gpuNumType :: ProxyG a -> KType

instance GpuNum F32 where
  gpuNumType = gpuTypeOf

instance GpuNum H16 where
  gpuNumType = gpuTypeOf

instance GpuNum I32 where
  gpuNumType = gpuTypeOf

instance GpuNum U32 where
  gpuNumType = gpuTypeOf

instance GpuNum Vec2 where
  gpuNumType = gpuTypeOf

instance GpuNum Vec3 where
  gpuNumType = gpuTypeOf

instance GpuNum Vec4 where
  gpuNumType = gpuTypeOf

instance GpuNum HVec3 where
  gpuNumType = gpuTypeOf

instance GpuNum HVec4 where
  gpuNumType = gpuTypeOf

gadd :: forall a. (GpuNum a) => Exp a -> Exp a -> Exp a
gadd (Exp x) (Exp y) = Exp (KBinOp KAdd x y)

gsub :: forall a. (GpuNum a) => Exp a -> Exp a -> Exp a
gsub (Exp x) (Exp y) = Exp (KBinOp KSub x y)

gmul :: forall a. (GpuNum a) => Exp a -> Exp a -> Exp a
gmul (Exp x) (Exp y) = Exp (KBinOp KMul x y)

gdiv :: forall a. (GpuNum a) => Exp a -> Exp a -> Exp a
gdiv (Exp x) (Exp y) = Exp (KBinOp KDiv x y)

gneg :: forall a. (GpuNum a) => Exp a -> Exp a
gneg (Exp x) = Exp (KUnOp KNeg x)

gabs :: forall a. (GpuNum a) => Exp a -> Exp a
gabs (Exp x) = Exp (KUnOp KAbs x)

gmin :: forall a. (GpuNum a) => Exp a -> Exp a -> Exp a
gmin (Exp x) (Exp y) = Exp (KBinOp KMin x y)

gmax :: forall a. (GpuNum a) => Exp a -> Exp a -> Exp a
gmax (Exp x) (Exp y) = Exp (KBinOp KMax x y)

gclamp :: forall a. (GpuNum a) => Exp a -> Exp a -> Exp a -> Exp a
gclamp (Exp x) (Exp lo) (Exp hi) = Exp (KClamp x lo hi)

gfma :: forall a. (GpuNum a) => Exp a -> Exp a -> Exp a -> Exp a
gfma (Exp x) (Exp y) (Exp z) = Exp (KFma x y z)

class (GpuNum v) => GpuMix v where
  gpuMixType :: ProxyG v -> KType

instance GpuMix F32 where
  gpuMixType = gpuTypeOf

instance GpuMix Vec2 where
  gpuMixType = gpuTypeOf

instance GpuMix Vec3 where
  gpuMixType = gpuTypeOf

instance GpuMix Vec4 where
  gpuMixType = gpuTypeOf

gmix :: forall v. (GpuMix v) => Exp v -> Exp v -> Exp F32 -> Exp v
gmix (Exp a) (Exp b) (Exp t) = Exp (KMix a b t)

class (GpuMix v) => GpuVec v where
  gpuVecType :: ProxyG v -> KType

instance GpuVec Vec2 where
  gpuVecType = gpuTypeOf

instance GpuVec Vec3 where
  gpuVecType = gpuTypeOf

instance GpuVec Vec4 where
  gpuVecType = gpuTypeOf

gscale :: forall v. (GpuVec v) => Exp v -> Exp F32 -> Exp v
gscale (Exp v) (Exp s) = Exp (KBinOp KMul v s)

gscaleL :: forall v. (GpuVec v) => Exp F32 -> Exp v -> Exp v
gscaleL (Exp s) (Exp v) = Exp (KBinOp KMul s v)

gdot :: forall v. (GpuVec v) => Exp v -> Exp v -> Exp F32
gdot (Exp a) (Exp b) = Exp (KBinOp KDot a b)

glen :: forall v. (GpuVec v) => Exp v -> Exp F32
glen (Exp a) = Exp (KUnOp KLen a)

gnorm :: forall v. (GpuVec v) => Exp v -> Exp v
gnorm (Exp a) = Exp (KUnOp KNorm a)

gcross :: Exp Vec3 -> Exp Vec3 -> Exp Vec3
gcross (Exp a) (Exp b) = Exp (KBinOp KCross a b)

-- Scalar transcendental and rounding intrinsics.
gsqrt :: Exp F32 -> Exp F32
gsqrt (Exp x) = Exp (KUnOp KSqrt x)

gfloor :: Exp F32 -> Exp F32
gfloor (Exp x) = Exp (KUnOp KFloor x)

gfract :: Exp F32 -> Exp F32
gfract x = gsub x (gfloor x)

gsin :: Exp F32 -> Exp F32
gsin (Exp x) = Exp (KUnOp KSin x)

gcos :: Exp F32 -> Exp F32
gcos (Exp x) = Exp (KUnOp KCos x)

gexp :: Exp F32 -> Exp F32
gexp (Exp x) = Exp (KUnOp KExp x)

glog :: Exp F32 -> Exp F32
glog (Exp x) = Exp (KUnOp KLog x)

glog2 :: Exp F32 -> Exp F32
glog2 (Exp x) = Exp (KUnOp KLog2 x)

ground :: Exp F32 -> Exp F32
ground (Exp x) = Exp (KUnOp KRound x)

gatan2 :: Exp F32 -> Exp F32 -> Exp F32
gatan2 (Exp y) (Exp x) = Exp (KBinOp KAtan2 y x)

gfmod :: Exp F32 -> Exp F32 -> Exp F32
gfmod (Exp x) (Exp y) = Exp (KBinOp KMod x y)

gpow :: Exp F32 -> Exp F32 -> Exp F32
gpow (Exp x) (Exp y) = Exp (KBinOp KPow x y)

gsmoothstep :: Exp F32 -> Exp F32 -> Exp F32 -> Exp F32
gsmoothstep (Exp e0) (Exp e1) (Exp x) = Exp (KSmoothstep e0 e1 x)

-- Comparisons, boolean logic, and branchless select.
class (GpuType a) => GpuOrd a where
  gpuOrdType :: ProxyG a -> KType

instance GpuOrd F32 where
  gpuOrdType = gpuTypeOf

instance GpuOrd H16 where
  gpuOrdType = gpuTypeOf

instance GpuOrd I32 where
  gpuOrdType = gpuTypeOf

instance GpuOrd U32 where
  gpuOrdType = gpuTypeOf

glt :: forall a. (GpuOrd a) => Exp a -> Exp a -> Exp GBool
glt (Exp x) (Exp y) = Exp (KBinOp KLt x y)

gle :: forall a. (GpuOrd a) => Exp a -> Exp a -> Exp GBool
gle (Exp x) (Exp y) = Exp (KBinOp KLe x y)

ggt :: forall a. (GpuOrd a) => Exp a -> Exp a -> Exp GBool
ggt (Exp x) (Exp y) = Exp (KBinOp KGt x y)

gge :: forall a. (GpuOrd a) => Exp a -> Exp a -> Exp GBool
gge (Exp x) (Exp y) = Exp (KBinOp KGe x y)

geq :: forall a. (GpuOrd a) => Exp a -> Exp a -> Exp GBool
geq (Exp x) (Exp y) = Exp (KBinOp KEq x y)

gne :: forall a. (GpuOrd a) => Exp a -> Exp a -> Exp GBool
gne (Exp x) (Exp y) = Exp (KBinOp KNe x y)

gand :: Exp GBool -> Exp GBool -> Exp GBool
gand (Exp a) (Exp b) = Exp (KBinOp KAnd a b)

gor :: Exp GBool -> Exp GBool -> Exp GBool
gor (Exp a) (Exp b) = Exp (KBinOp KOr a b)

gnot :: Exp GBool -> Exp GBool
gnot (Exp a) = Exp (KUnOp KNot a)

select :: forall a. Exp GBool -> Exp a -> Exp a -> Exp a
select (Exp c) (Exp t) (Exp f) = Exp (KSelect c t f)

-- Statically typed swizzles & intersection payload projections (zero string typos).
class (GpuType v) => VecF2 v where
  vecF2Type :: ProxyG v -> KType

instance VecF2 Vec2 where
  vecF2Type = gpuTypeOf

instance VecF2 Vec3 where
  vecF2Type = gpuTypeOf

instance VecF2 Vec4 where
  vecF2Type = gpuTypeOf

vx :: forall v. (VecF2 v) => Exp v -> Exp F32
vx (Exp e) = Exp (KSwizzle e "x")

vy :: forall v. (VecF2 v) => Exp v -> Exp F32
vy (Exp e) = Exp (KSwizzle e "y")

class (VecF2 v) => VecF3 v where
  vecF3Type :: ProxyG v -> KType

instance VecF3 Vec3 where
  vecF3Type = gpuTypeOf

instance VecF3 Vec4 where
  vecF3Type = gpuTypeOf

vz :: forall v. (VecF3 v) => Exp v -> Exp F32
vz (Exp e) = Exp (KSwizzle e "z")

vxy :: forall v. (VecF3 v) => Exp v -> Exp Vec2
vxy (Exp e) = Exp (KSwizzle e "xy")

vw :: Exp Vec4 -> Exp F32
vw (Exp e) = Exp (KSwizzle e "w")

vxyz :: Exp Vec4 -> Exp Vec3
vxyz (Exp e) = Exp (KSwizzle e "xyz")

vyzw :: Exp Vec4 -> Exp Vec3
vyzw (Exp e) = Exp (KSwizzle e "yzw")

ux :: Exp UVec2 -> Exp U32
ux (Exp e) = Exp (KSwizzle e "x")

uy :: Exp UVec2 -> Exp U32
uy (Exp e) = Exp (KSwizzle e "y")

hitOk :: Exp Hit -> Exp GBool
hitOk (Exp e) = Exp (KSwizzle e "hit")

hitT :: Exp Hit -> Exp F32
hitT (Exp e) = Exp (KSwizzle e "t")

hitPrim :: Exp Hit -> Exp U32
hitPrim (Exp e) = Exp (KSwizzle e "prim")

hitInst :: Exp Hit -> Exp U32
hitInst (Exp e) = Exp (KSwizzle e "inst")

hitBary :: Exp Hit -> Exp Vec2
hitBary (Exp e) = Exp (KSwizzle e "bary")

-- Buffer indexing, texture/noise intrinsics, and statement-level raytracing barriers.
class (GpuType i) => IntIndex i where
  intIndexType :: ProxyG i -> KType

instance IntIndex I32 where
  intIndexType = gpuTypeOf

instance IntIndex U32 where
  intIndexType = gpuTypeOf

class (IntIndex i) => GpuBits i where
  gpuBitsType :: ProxyG i -> KType

instance GpuBits I32 where
  gpuBitsType = gpuTypeOf

instance GpuBits U32 where
  gpuBitsType = gpuTypeOf

gbitAnd :: forall i. (GpuBits i) => Exp i -> Exp i -> Exp i
gbitAnd (Exp a) (Exp b) = Exp (KBinOp KBitAnd a b)

gbitOr :: forall i. (GpuBits i) => Exp i -> Exp i -> Exp i
gbitOr (Exp a) (Exp b) = Exp (KBinOp KBitOr a b)

gbitXor :: forall i. (GpuBits i) => Exp i -> Exp i -> Exp i
gbitXor (Exp a) (Exp b) = Exp (KBinOp KBitXor a b)

gshl :: forall i. (GpuBits i) => Exp i -> Exp i -> Exp i
gshl (Exp a) (Exp b) = Exp (KBinOp KShl a b)

gshr :: forall i. (GpuBits i) => Exp i -> Exp i -> Exp i
gshr (Exp a) (Exp b) = Exp (KBinOp KShr a b)

grem :: forall i. (GpuBits i) => Exp i -> Exp i -> Exp i
grem (Exp a) (Exp b) = Exp (KBinOp KRem a b)

loadBuf :: forall space access i a. (IntIndex i) => Buf space access a -> Exp i -> Exp a
loadBuf (Buf bname) (Exp idx) = Exp (KLoadBuf bname idx)

-- Statically restricted to Buf Device ReadWrite: writing to Constant or ReadOnly buffers
-- is rejected by the MLF/Haskell typechecker.
storeBuf :: forall i a. (IntIndex i) => Buf Device ReadWrite a -> Exp i -> Exp a -> ShaderM ()
storeBuf (Buf bname) (Exp idx) (Exp val) = emitKStmt (KStoreBuf bname idx val)

sample1D :: Buf Constant ReadOnly Vec4 -> Exp F32 -> Exp Vec4
sample1D (Buf bname) (Exp u) = Exp (KSampleTex1D bname u)

sample2D :: Tex2D -> Exp Vec2 -> Exp Vec4
sample2D (Tex2D tname) (Exp uv) = Exp (KSampleTex2D tname uv)

sample3D :: Tex3D -> Exp Vec3 -> Exp Vec4
sample3D (Tex3D tname) (Exp uvw) = Exp (KSampleTex3D tname uvw)

sampleEnv2D :: Tex2D -> Exp Vec3 -> Exp Vec3
sampleEnv2D (Tex2D tname) (Exp dir) = Exp (KSampleEnv2D tname dir)

fbm3Grad :: Exp Vec3 -> Int -> Double -> Double -> Exp Vec4
fbm3Grad (Exp p) octaves roughness warp = Exp (KFbm3DGrad p octaves roughness warp)

fbm3GradM :: Exp Vec3 -> Int -> Double -> Double -> ShaderM (Exp Vec4)
fbm3GradM p octaves roughness warp = letNamed "fbm_grad" (fbm3Grad p octaves roughness warp)

bumpPerturb :: Exp Vec3 -> Exp Vec3 -> Exp F32 -> Exp F32 -> Exp Vec3
bumpPerturb (Exp n) (Exp g) (Exp dist) (Exp strength) = Exp (KBumpPerturb n g dist strength)

-- Ray-tracing calls are monadic in ShaderM so every hardware intersection is
-- bound once at a definite statement barrier and never duplicated in expression trees.
traceStatic :: Accel StaticAccel -> Exp Vec3 -> Exp Vec3 -> Exp F32 -> Exp F32 -> ShaderM (Exp Hit)
traceStatic (Accel aname) (Exp o) (Exp d) (Exp tmin) (Exp tmax) =
  letNamed ("hit_" ++ aname) (Exp (KTraceRay aname o d tmin tmax))

traceOccluded :: Accel StaticAccel -> Exp Vec3 -> Exp Vec3 -> Exp F32 -> Exp F32 -> ShaderM (Exp GBool)
traceOccluded (Accel aname) (Exp o) (Exp d) (Exp tmin) (Exp tmax) =
  letNamed ("occ_" ++ aname) (Exp (KTraceRayOccluded aname o d tmin tmax))

traceMotion :: Accel MotionAccel -> Exp Vec3 -> Exp Vec3 -> Exp F32 -> Exp F32 -> Exp F32 -> ShaderM (Exp Hit)
traceMotion (Accel aname) (Exp o) (Exp d) (Exp tmin) (Exp tmax) (Exp tm) =
  letNamed ("mhit_" ++ aname) (Exp (KTraceRayMotion aname o d tmin tmax tm))

-- Typed helper function invocations.
call1 :: forall a r. FnSig a r -> Exp a -> Exp r
call1 (FnSig fn _ _) (Exp x1) = Exp (KCall fn [x1])

call2 :: forall a b r. FnSig (a, b) r -> Exp a -> Exp b -> Exp r
call2 (FnSig fn _ _) (Exp x1) (Exp x2) = Exp (KCall fn [x1, x2])

call3 :: forall a b c r. FnSig (a, (b, c)) r -> Exp a -> Exp b -> Exp c -> Exp r
call3 (FnSig fn _ _) (Exp x1) (Exp x2) (Exp x3) = Exp (KCall fn [x1, x2, x3])

call4 :: forall a b c d r. FnSig (a, (b, (c, d))) r -> Exp a -> Exp b -> Exp c -> Exp d -> Exp r
call4 (FnSig fn _ _) (Exp x1) (Exp x2) (Exp x3) (Exp x4) = Exp (KCall fn [x1, x2, x3, x4])

call5 :: forall a b c d e r. FnSig (a, (b, (c, (d, e)))) r -> Exp a -> Exp b -> Exp c -> Exp d -> Exp e -> Exp r
call5 (FnSig fn _ _) (Exp x1) (Exp x2) (Exp x3) (Exp x4) (Exp x5) = Exp (KCall fn [x1, x2, x3, x4, x5])

call6 :: forall a b c d e f r. FnSig (a, (b, (c, (d, (e, f))))) r -> Exp a -> Exp b -> Exp c -> Exp d -> Exp e -> Exp f -> Exp r
call6 (FnSig fn _ _) (Exp x1) (Exp x2) (Exp x3) (Exp x4) (Exp x5) (Exp x6) = Exp (KCall fn [x1, x2, x3, x4, x5, x6])

-- KernelM: resource binding scope for a single compute / path-tracing kernel.
data KernelBuildState = KernelBuildState [KBinding] !Int [KStmt] (IntMap String)

data KernelM a = KernelM (KernelBuildState -> (a, KernelBuildState))

runKernelM :: forall a. KernelM a -> KernelBuildState -> (a, KernelBuildState)
runKernelM (KernelM f) st = f st

instance Functor KernelM where
  fmap f m = KernelM (\st -> case runKernelM m st of (x, st1) -> (f x, st1))

instance Applicative KernelM where
  pure x = KernelM (\st -> (x, st))
  (<*>) mf mx =
    KernelM
      ( \st0 ->
          case runKernelM mf st0 of
            (f, st1) -> case runKernelM mx st1 of (x, st2) -> (f x, st2)
      )

instance Monad KernelM where
  (>>=) m k =
    KernelM
      ( \st0 ->
          case runKernelM m st0 of
            (x, st1) -> runKernelM (k x) st1
      )

addKernelBinding :: KBinding -> KernelM ()
addKernelBinding b =
  KernelM (\(KernelBuildState bs n ss ls) -> ((), KernelBuildState (b : bs) n ss ls))

bindStaticAccel :: String -> Int -> KernelM (Accel StaticAccel)
bindStaticAccel name slot = do
  addKernelBinding (KBindAccel name slot)
  pure (Accel name)

bindMotionAccel :: String -> Int -> KernelM (Accel MotionAccel)
bindMotionAccel name slot = do
  addKernelBinding (KBindMotionAccel name slot)
  pure (Accel name)

bindBufHelper ::
  forall space access a.
  (GpuType a) =>
  ProxyG a ->
  KAddrSpace ->
  Bool ->
  String ->
  Int ->
  KernelM (Buf space access a)
bindBufHelper proxy space readOnly name slot = do
  addKernelBinding (KBindBuffer name slot space (gpuTypeOf proxy) readOnly)
  pure (Buf name)

bindConstBuf :: forall a. (GpuType a) => String -> Int -> KernelM (Buf Constant ReadOnly a)
bindConstBuf = bindBufHelper ProxyG KConstant True

bindReadBuf :: forall a. (GpuType a) => String -> Int -> KernelM (Buf Device ReadOnly a)
bindReadBuf = bindBufHelper ProxyG KDevice True

bindWriteBuf :: forall a. (GpuType a) => String -> Int -> KernelM (Buf Device ReadWrite a)
bindWriteBuf = bindBufHelper ProxyG KDevice False

bindTex2D :: String -> Int -> KernelM Tex2D
bindTex2D name slot = do
  addKernelBinding (KBindTex2D name slot)
  pure (Tex2D name)

bindTex3D :: String -> Int -> KernelM Tex3D
bindTex3D name slot = do
  addKernelBinding (KBindTex3D name slot)
  pure (Tex3D name)

onGrid :: (Exp UVec2 -> ShaderM ()) -> KernelM ()
onGrid bodyFn =
  KernelM
    ( \(KernelBuildState bs n prevStmts ls) ->
        case runShaderM (bodyFn (Exp (KParamRef "gid"))) (ShaderState n [] ls) of
          ((), ShaderState n1 revNew ls1) ->
            ((), KernelBuildState bs n1 (L.append prevStmts (L.reverse revNew)) ls1)
    )

onGrid1D :: (Exp U32 -> ShaderM ()) -> KernelM ()
onGrid1D bodyFn = onGrid (\gid -> bodyFn (ux gid))

-- ModuleM: composes CoreExpr-lowered pure functions, ShaderM helper functions,
-- and KernelM compute/raytracing entry points into a verified MetalArtifact.
data ModuleState
  = ModuleState
      !Int
      [KFunc]
      [KKernel]
      (Map String ([KType], KType))
      (IntMap String)
      !Int
      !Bool

data ModuleM a = ModuleM (ModuleState -> Either String (a, ModuleState))

runModuleM :: forall a. ModuleM a -> ModuleState -> Either String (a, ModuleState)
runModuleM (ModuleM f) st = f st

instance Functor ModuleM where
  fmap f m =
    ModuleM
      ( \st ->
          L.bindEither
            (runModuleM m st)
            (\(x, st1) -> Right (f x, st1))
      )

instance Applicative ModuleM where
  pure x = ModuleM (\st -> Right (x, st))
  (<*>) mf mx =
    ModuleM
      ( \st0 ->
          L.bindEither
            (runModuleM mf st0)
            ( \(f, st1) ->
                L.bindEither
                  (runModuleM mx st1)
                  (\(x, st2) -> Right (f x, st2))
            )
      )

instance Monad ModuleM where
  (>>=) m k =
    ModuleM
      ( \st0 ->
          L.bindEither
            (runModuleM m st0)
            (\(x, st1) -> runModuleM (k x) st1)
      )

failModule :: forall a. String -> ModuleM a
failModule err = ModuleM (\_ -> Left err)

-- Enforce an explicit 32-bit register slot ceiling across every raytrace suspension point.
setMaxLiveRegs :: Int -> ModuleM ()
setMaxLiveRegs maxSlots =
  ModuleM
    ( \(ModuleState n fs ks sigs ls _ useCse) ->
        Right ((), ModuleState n fs ks sigs ls maxSlots useCse)
    )

setEnableCSE :: Bool -> ModuleM ()
setEnableCSE enabled =
  ModuleM
    ( \(ModuleState n fs ks sigs ls budget _) ->
        Right ((), ModuleState n fs ks sigs ls budget enabled)
    )

registerKFunc :: KFunc -> IntMap String -> ModuleM ()
registerKFunc fn@(KFunc fname params retTy _) extraLabels =
  ModuleM
    ( \(ModuleState n fs ks sigs ls budget useCse) ->
        if M.member compareString fname sigs
          then Left ("duplicate shader function in ModuleM: " ++ fname)
          else
            let argTys = L.map (\(_, _, ty) -> ty) params
                sigs' = M.insert compareString fname (argTys, retTy) sigs
                paramLabels = L.foldlStrict (\m (vid, pname, _) -> IM.insert vid pname m) ls params
                ls' = IM.foldlWithKey (\m k v -> IM.insert k v m) paramLabels extraLabels
             in Right ((), ModuleState n (fn : fs) ks sigs' ls' budget useCse)
    )

defineRawFn ::
  forall args r.
  (GpuType r) =>
  String ->
  [(String, KType)] ->
  ([KExpr] -> ShaderM (Exp r)) ->
  ModuleM (FnSig args r)
defineRawFn fname paramSpecs buildBody =
  ModuleM
    ( \(ModuleState n0 fs ks sigs ls0 budget useCse) ->
        if M.member compareString fname sigs
          then Left ("duplicate shader function in ModuleM: " ++ fname)
          else
            let allocParams specs curId accParams accExprs accLabels = case specs of
                  [] -> (curId, L.reverse accParams, L.reverse accExprs, accLabels)
                  (pname, pty) : rest ->
                    let next = curId + 1
                     in seq
                          next
                          ( allocParams
                              rest
                              next
                              ((curId, pname, pty) : accParams)
                              (KVar curId : accExprs)
                              (IM.insert curId pname accLabels)
                          )
                (n1, formalParams, paramExprs, ls1) = allocParams paramSpecs n0 [] [] ls0
                bodyAction = buildBody paramExprs
                retTy = shaderRetType bodyAction
                (Exp retExpr, ShaderState n2 revStmts ls2) =
                  runShaderM bodyAction (ShaderState n1 [] ls1)
                stmts = L.snoc (L.reverse revStmts) (KReturn (Just retExpr))
                kfn = KFunc fname formalParams retTy stmts
                argTys = L.map L.snd paramSpecs
                sigs' = M.insert compareString fname (argTys, retTy) sigs
             in Right (FnSig fname argTys retTy, ModuleState n2 (kfn : fs) ks sigs' ls2 budget useCse)
    )

proxyType :: forall a. (GpuType a) => (Exp a -> ShaderM ()) -> KType
proxyType =
  let witness :: forall b. (GpuType b) => ProxyG b -> (Exp b -> ShaderM ()) -> KType
      witness p _ = gpuTypeOf p
   in witness ProxyG

argTypeOf :: forall a r. (GpuType a) => (Exp a -> r) -> KType
argTypeOf =
  let witness :: forall b res. (GpuType b) => ProxyG b -> (Exp b -> res) -> KType
      witness p _ = gpuTypeOf p
   in witness ProxyG

fn1 ::
  forall a r.
  (GpuType a, GpuType r) =>
  String ->
  String ->
  (Exp a -> ShaderM (Exp r)) ->
  ModuleM (FnSig a r)
fn1 name p1 f =
  defineRawFn
    name
    [(p1, argTypeOf f)]
    ( \es -> case es of
        [e1] -> f (Exp e1)
        _ -> shaderPure (Exp (defaultZeroExpr (shaderRetType (f (Exp (KLitI32 0))))))
    )

fn2 ::
  forall a b r.
  (GpuType a, GpuType b, GpuType r) =>
  String ->
  (String, String) ->
  (Exp a -> Exp b -> ShaderM (Exp r)) ->
  ModuleM (FnSig (a, b) r)
fn2 name (p1, p2) f =
  let t1 = argTypeOf f
      t2 = argTypeOf (f (Exp (defaultZeroExpr t1)))
   in defineRawFn
        name
        [(p1, t1), (p2, t2)]
        ( \es -> case es of
            [e1, e2] -> f (Exp e1) (Exp e2)
            _ -> f (Exp (defaultZeroExpr t1)) (Exp (defaultZeroExpr t2))
        )

fn3 ::
  forall a b c r.
  (GpuType a, GpuType b, GpuType c, GpuType r) =>
  String ->
  (String, String, String) ->
  (Exp a -> Exp b -> Exp c -> ShaderM (Exp r)) ->
  ModuleM (FnSig (a, (b, c)) r)
fn3 name (p1, p2, p3) f =
  let t1 = argTypeOf f
      f1 = f (Exp (defaultZeroExpr t1))
      t2 = argTypeOf f1
      f2 = f1 (Exp (defaultZeroExpr t2))
      t3 = argTypeOf f2
   in defineRawFn
        name
        [(p1, t1), (p2, t2), (p3, t3)]
        ( \es -> case es of
            [e1, e2, e3] -> f (Exp e1) (Exp e2) (Exp e3)
            _ -> f2 (Exp (defaultZeroExpr t3))
        )

fn4 ::
  forall a b c d r.
  (GpuType a, GpuType b, GpuType c, GpuType d, GpuType r) =>
  String ->
  (String, String, String, String) ->
  (Exp a -> Exp b -> Exp c -> Exp d -> ShaderM (Exp r)) ->
  ModuleM (FnSig (a, (b, (c, d))) r)
fn4 name (p1, p2, p3, p4) f =
  let t1 = argTypeOf f
      f1 = f (Exp (defaultZeroExpr t1))
      t2 = argTypeOf f1
      f2 = f1 (Exp (defaultZeroExpr t2))
      t3 = argTypeOf f2
      f3 = f2 (Exp (defaultZeroExpr t3))
      t4 = argTypeOf f3
   in defineRawFn
        name
        [(p1, t1), (p2, t2), (p3, t3), (p4, t4)]
        ( \es -> case es of
            [e1, e2, e3, e4] -> f (Exp e1) (Exp e2) (Exp e3) (Exp e4)
            _ -> f3 (Exp (defaultZeroExpr t4))
        )

fn5 ::
  forall a b c d e r.
  (GpuType a, GpuType b, GpuType c, GpuType d, GpuType e, GpuType r) =>
  String ->
  (String, String, String, String, String) ->
  (Exp a -> Exp b -> Exp c -> Exp d -> Exp e -> ShaderM (Exp r)) ->
  ModuleM (FnSig (a, (b, (c, (d, e)))) r)
fn5 name (p1, p2, p3, p4, p5) f =
  let t1 = argTypeOf f
      f1 = f (Exp (defaultZeroExpr t1))
      t2 = argTypeOf f1
      f2 = f1 (Exp (defaultZeroExpr t2))
      t3 = argTypeOf f2
      f3 = f2 (Exp (defaultZeroExpr t3))
      t4 = argTypeOf f3
      f4 = f3 (Exp (defaultZeroExpr t4))
      t5 = argTypeOf f4
   in defineRawFn
        name
        [(p1, t1), (p2, t2), (p3, t3), (p4, t4), (p5, t5)]
        ( \es -> case es of
            [e1, e2, e3, e4, e5] -> f (Exp e1) (Exp e2) (Exp e3) (Exp e4) (Exp e5)
            _ -> f4 (Exp (defaultZeroExpr t5))
        )

fn6 ::
  forall a b c d e g r.
  (GpuType a, GpuType b, GpuType c, GpuType d, GpuType e, GpuType g, GpuType r) =>
  String ->
  (String, String, String, String, String, String) ->
  (Exp a -> Exp b -> Exp c -> Exp d -> Exp e -> Exp g -> ShaderM (Exp r)) ->
  ModuleM (FnSig (a, (b, (c, (d, (e, g))))) r)
fn6 name (p1, p2, p3, p4, p5, p6) f =
  let t1 = argTypeOf f
      f1 = f (Exp (defaultZeroExpr t1))
      t2 = argTypeOf f1
      f2 = f1 (Exp (defaultZeroExpr t2))
      t3 = argTypeOf f2
      f3 = f2 (Exp (defaultZeroExpr t3))
      t4 = argTypeOf f3
      f4 = f3 (Exp (defaultZeroExpr t4))
      t5 = argTypeOf f4
      f5 = f4 (Exp (defaultZeroExpr t5))
      t6 = argTypeOf f5
   in defineRawFn
        name
        [(p1, t1), (p2, t2), (p3, t3), (p4, t4), (p5, t5), (p6, t6)]
        ( \es -> case es of
            [e1, e2, e3, e4, e5, e6] -> f (Exp e1) (Exp e2) (Exp e3) (Exp e4) (Exp e5) (Exp e6)
            _ -> f5 (Exp (defaultZeroExpr t6))
        )

-- Import a RuntimeIR.CoreExpr pure function directly into ModuleM as a typed FnSig!
importCoreRaw :: forall args r. (GpuType r) => ProxyG r -> String -> [(String, KType)] -> IR.CoreExpr -> ModuleM (FnSig args r)
importCoreRaw retProxy fname paramSpecs coreExpr =
  ModuleM
    ( \(ModuleState n fs ks sigs ls budget useCse) ->
        let retTy = gpuTypeOf retProxy
         in case lowerCoreFunction fname paramSpecs retTy sigs coreExpr of
              Left err -> Left err
              Right kfn@(KFunc _ formalParams _ _) ->
                let maxParamId = L.foldlStrict (\m (vid, _, _) -> L.max m (vid + 1)) n formalParams
                    -- Keep ModuleM fresh ID counter strictly above lowered CoreIds to prevent overlap
                    n' = L.max maxParamId (n + 100)
                 in runModuleM
                      ( do
                          registerKFunc kfn IM.empty
                          pure (FnSig fname (L.map L.snd paramSpecs) retTy)
                      )
                      (ModuleState n' fs ks sigs ls budget useCse)
    )

importCoreFn1 ::
  forall a r.
  (GpuType a, GpuType r) =>
  String ->
  String ->
  IR.CoreExpr ->
  ModuleM (FnSig a r)
importCoreFn1 =
  let witness :: forall a1 r1. (GpuType a1, GpuType r1) => ProxyG a1 -> ProxyG r1 -> String -> String -> IR.CoreExpr -> ModuleM (FnSig a1 r1)
      witness pa pr fname p1 core = importCoreRaw pr fname [(p1, gpuTypeOf pa)] core
   in witness ProxyG ProxyG

importCoreFn5 ::
  forall a b c d e r.
  (GpuType a, GpuType b, GpuType c, GpuType d, GpuType e, GpuType r) =>
  String ->
  (String, String, String, String, String) ->
  IR.CoreExpr ->
  ModuleM (FnSig (a, (b, (c, (d, e)))) r)
importCoreFn5 =
  let witness ::
        forall a1 b1 c1 d1 e1 r1.
        (GpuType a1, GpuType b1, GpuType c1, GpuType d1, GpuType e1, GpuType r1) =>
        ProxyG a1 ->
        ProxyG b1 ->
        ProxyG c1 ->
        ProxyG d1 ->
        ProxyG e1 ->
        ProxyG r1 ->
        String ->
        (String, String, String, String, String) ->
        IR.CoreExpr ->
        ModuleM (FnSig (a1, (b1, (c1, (d1, e1)))) r1)
      witness pa pb pc pd pe pr fname (p1, p2, p3, p4, p5) core =
        importCoreRaw
          pr
          fname
          [(p1, gpuTypeOf pa), (p2, gpuTypeOf pb), (p3, gpuTypeOf pc), (p4, gpuTypeOf pd), (p5, gpuTypeOf pe)]
          core
   in witness ProxyG ProxyG ProxyG ProxyG ProxyG ProxyG

importCoreFn6 ::
  forall a b c d e g r.
  (GpuType a, GpuType b, GpuType c, GpuType d, GpuType e, GpuType g, GpuType r) =>
  String ->
  (String, String, String, String, String, String) ->
  IR.CoreExpr ->
  ModuleM (FnSig (a, (b, (c, (d, (e, g))))) r)
importCoreFn6 =
  let witness ::
        forall a1 b1 c1 d1 e1 g1 r1.
        (GpuType a1, GpuType b1, GpuType c1, GpuType d1, GpuType e1, GpuType g1, GpuType r1) =>
        ProxyG a1 ->
        ProxyG b1 ->
        ProxyG c1 ->
        ProxyG d1 ->
        ProxyG e1 ->
        ProxyG g1 ->
        ProxyG r1 ->
        String ->
        (String, String, String, String, String, String) ->
        IR.CoreExpr ->
        ModuleM (FnSig (a1, (b1, (c1, (d1, (e1, g1))))) r1)
      witness pa pb pc pd pe pg pr fname (p1, p2, p3, p4, p5, p6) core =
        importCoreRaw
          pr
          fname
          [ (p1, gpuTypeOf pa),
            (p2, gpuTypeOf pb),
            (p3, gpuTypeOf pc),
            (p4, gpuTypeOf pd),
            (p5, gpuTypeOf pe),
            (p6, gpuTypeOf pg)
          ]
          core
   in witness ProxyG ProxyG ProxyG ProxyG ProxyG ProxyG ProxyG

kernel :: String -> KernelM () -> ModuleM ()
kernel kname buildKernel =
  ModuleM
    ( \(ModuleState n0 fs ks sigs ls0 budget useCse) ->
        let ((), KernelBuildState revBinds n1 stmts ls1) =
              runKernelM buildKernel (KernelBuildState [] n0 [] ls0)
            kern = KKernel kname (L.reverse revBinds) "gid" stmts
         in Right ((), ModuleState n1 fs (kern : ks) sigs ls1 budget useCse)
    )

data CompiledShader = CompiledShader KModule MetalArtifact [TraceBarrier]

compiledModule :: CompiledShader -> KModule
compiledModule (CompiledShader m _ _) = m

compiledArtifact :: CompiledShader -> MetalArtifact
compiledArtifact (CompiledShader _ art _) = art

compiledBarriers :: CompiledShader -> [TraceBarrier]
compiledBarriers (CompiledShader _ _ bs) = bs

compiledSource :: CompiledShader -> String
compiledSource cs = metalSource (compiledArtifact cs)

compiledStats :: CompiledShader -> KStats
compiledStats cs = metalStats (compiledArtifact cs)

compileShader :: ModuleM () -> Either String CompiledShader
compileShader builder =
  let initState = ModuleState 1000 [] [] M.empty IM.empty 0 True
   in L.bindEither
        (runModuleM builder initState)
        ( \((), ModuleState _ revFuncs revKerns _ labels budget useCse) ->
            let rawMod = KModule (L.reverse revFuncs) (L.reverse revKerns)
                optMod = if useCse then cseKernelModule rawMod else rawMod
             in L.bindEither
                  (emitMetalModuleWithBudget budget labels optMod)
                  ( \art ->
                      let barriers = analyzeModuleBarriers labels optMod
                       in Right (CompiledShader optMod art barriers)
                  )
        )

compileShaderArtifact :: ModuleM () -> Either String MetalArtifact
compileShaderArtifact builder = L.mapEither compiledArtifact (compileShader builder)
