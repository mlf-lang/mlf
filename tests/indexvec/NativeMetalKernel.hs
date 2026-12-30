{-# LANGUAGE OverloadedStrings #-}

module NativeMetalKernel (main, run, buildFra192PrototypeArtifact, buildFra192ShaderDsl) where

import qualified Bootstrap.Map as M
import Bootstrap.NCG.Metal
  ( MetalArtifact,
    emitMetalModule,
    metalSource,
    metalStats,
  )
import Bootstrap.Native.KernelIR
import qualified Bootstrap.Native.ShaderDSL as DSL
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Std as L
import qualified Bootstrap.Types as T
import Control.Monad (unless)
import Data.List (isInfixOf)
import Data.String (fromString)
import qualified MLF.GPU.RenderGraph as RG
import qualified MLF.Host.Base as H
import qualified MLF.Primitive as Prim
import System.Environment (getArgs)

checked :: T.Either H.String a -> IO a
checked (T.Right result) = pure result
checked (T.Left err) = fail (H.unpack err)

expectRejected :: String -> T.Either H.String a -> IO ()
expectRejected label res = case res of
  T.Left _ -> pure ()
  T.Right _ -> fail ("expected rejection for: " ++ label)

xname :: Int -> String -> T.XName
xname i s = T.XName (fromIntegral i) (fromString s)

cvar :: Int -> String -> IR.CoreExpr
cvar i s = IR.CVar (xname i s)

cf32 :: Double -> IR.CoreExpr
cf32 d = IR.CDouble d

ci32 :: Int -> IR.CoreExpr
ci32 n = IR.CInt (fromIntegral n)

app1 :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
app1 = IR.CApp

app2 :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
app2 f a b = IR.CApp (IR.CApp f a) b

app3 :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
app3 f a b c = IR.CApp (IR.CApp (IR.CApp f a) b) c

app4 :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
app4 f a b c d = IR.CApp (app3 f a b c) d

app5 :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
app5 f a b c d e = IR.CApp (app4 f a b c d) e

intr :: String -> IR.CoreExpr
intr = cvar 9000

fadd :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
fadd = app2 (IR.CPrim T.PAddDouble)

fsub :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
fsub = app2 (IR.CPrim T.PSubDouble)

fmul :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
fmul = app2 (IR.CPrim T.PMulDouble)

flt :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
flt = app2 (IR.CPrim T.PLtDouble)

boolCase :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
boolCase cond yesBranch noBranch =
  IR.CCase
    cond
    T.Nothing
    IR.RepPtr
    [ IR.CoreAlt (T.XConstructorPattern "True" []) yesBranch,
      IR.CoreAlt (T.XConstructorPattern "False" []) noBranch
    ]

-- CoreExpr encoding of local-v19/profile/arm.py stacked EW armor shader:
--   1. Perforation short-circuit (empty hole -> alpha 0.0, skips FBM + BSDF)
--   2. Cold-plate short-circuit (scar <= 0.018 -> base EW paint, skips FBM + Bump)
--   3. Molten/scarred rim -> single analytic-gradient 3D FBM (k_fbm3_grad) +
--      analytic normal perturbation (k_bump_perturb) + thermal emission.
ewArmorCoreExpr :: IR.CoreExpr
ewArmorCoreExpr =
  -- Parameters: (1: ew_rest :: Vec3, 2: nrm :: Vec3, 3: light_dir :: Vec3,
  --              4: thermal :: Vec4, 5: bounds :: Vec4, 6: across :: F32)
  IR.CLam (xname 1 "ew_rest") IR.RepPtr
    $ IR.CLam (xname 2 "nrm") IR.RepPtr
    $ IR.CLam (xname 3 "light_dir") IR.RepPtr
    $ IR.CLam (xname 4 "thermal") IR.RepPtr
    $ IR.CLam (xname 5 "bounds") IR.RepPtr
    $ IR.CLam (xname 6 "across") IR.RepDouble
    $ let ewRest = cvar 1 "ew_rest"
          nrm = cvar 2 "nrm"
          lightDir = cvar 3 "light_dir"
          thermal = cvar 4 "thermal"
          bounds = cvar 5 "bounds"
          across = cvar 6 "across"
          heat = app1 (intr "k_swizzle_x") thermal
          cut = app1 (intr "k_swizzle_y") thermal
          lo = fsub (fmul (cf32 2.0) (app1 (intr "k_swizzle_x") bounds)) (cf32 1.0)
          hi = fsub (fmul (cf32 2.0) (app1 (intr "k_swizzle_y") bounds)) (cf32 1.0)
          gap = app2 (intr "k_max") (fsub lo across) (fsub across hi)
          isHole = boolCase (flt gap (cf32 0.0)) (flt (cf32 0.02) cut) (IR.CBool False)
          coldBase =
            IR.CLet (xname 20 "ndotl_cold") IR.RepDouble (app2 (intr "k_max") (app2 (intr "k_dot") nrm lightDir) (cf32 0.08)) $
              let lit = app2 (intr "k_vscale") (app3 (IR.CCon "Vec3") (cf32 0.09) (cf32 0.16) (cf32 0.34)) (cvar 20 "ndotl_cold")
               in app4 (IR.CCon "Vec4") (app1 (intr "k_swizzle_x") lit) (app1 (intr "k_swizzle_y") lit) (app1 (intr "k_swizzle_z") lit) (cf32 1.0)
          hotScarBranch =
            -- Single analytic-gradient 3D FBM call replaces Cycles' 3x Bump finite differences
            IR.CLet (xname 30 "fbm_g") IR.RepPtr (app5 (intr "k_fbm3_grad") ewRest (cf32 0.142) (ci32 5) (cf32 0.66) (cf32 0.42))
              $ IR.CLet (xname 31 "noise_v") IR.RepDouble (app1 (intr "k_swizzle_x") (cvar 30 "fbm_g"))
              $ IR.CLet (xname 32 "noise_grad") IR.RepPtr (app1 (intr "k_swizzle_yzw") (cvar 30 "fbm_g"))
              $ IR.CLet (xname 33 "bumped_n") IR.RepPtr (app4 (intr "k_bump_perturb") nrm (cvar 32 "noise_grad") (cf32 1.87) (cf32 0.72))
              $ IR.CLet (xname 34 "ndotl_hot") IR.RepDouble (app2 (intr "k_max") (app2 (intr "k_dot") (cvar 33 "bumped_n") lightDir) (cf32 0.05))
              $ IR.CLet (xname 35 "glow") IR.RepDouble (app3 (intr "k_clamp") (fmul heat (fadd (cf32 0.75) (fmul (cf32 0.5) (cvar 31 "noise_v")))) (cf32 0.0) (cf32 1.0))
              $ let oxide = app2 (intr "k_vscale") (app3 (IR.CCon "Vec3") (cf32 0.12) (cf32 0.09) (cf32 0.07)) (cvar 34 "ndotl_hot")
                    ember = app2 (intr "k_vscale") (app3 (IR.CCon "Vec3") (cf32 14.0) (cf32 3.8) (cf32 0.18)) (fmul (cvar 35 "glow") (cvar 35 "glow"))
                    sumRgb = app2 (intr "k_vadd") oxide ember
                 in app4
                      (IR.CCon "Vec4")
                      (app1 (intr "k_swizzle_x") sumRgb)
                      (app1 (intr "k_swizzle_y") sumRgb)
                      (app1 (intr "k_swizzle_z") sumRgb)
                      (cf32 1.0)
          solidBranch =
            IR.CLet (xname 10 "scar") IR.RepDouble (app3 (intr "k_smoothstep") (cf32 0.47) (cf32 0.012) gap) $
              boolCase (flt (cf32 0.018) (cvar 10 "scar")) hotScarBranch coldBase
          transparentHole = app4 (IR.CCon "Vec4") (cf32 0.0) (cf32 0.0) (cf32 0.0) (cf32 0.0)
       in boolCase isHole transparentHole solidBranch

-- Build the complete Fra 192 prototype KModule:
--   1. Helper KFunc `shade_ew_armor` lowered directly from CoreExpr
--   2. Raytracing KKernel `fra192_pathtrace` with compact live state across KTraceRay
buildFra192PrototypeModule :: T.Either H.String KModule
buildFra192PrototypeModule =
  let paramSpecs =
        [ ("ew_rest", KVec3),
          ("nrm", KVec3),
          ("light_dir", KVec3),
          ("thermal", KVec4),
          ("bounds", KVec4),
          ("across", KF32)
        ]
   in case lowerCoreFunction "shade_ew_armor" paramSpecs KVec4 M.empty ewArmorCoreExpr of
        T.Left err -> T.Left err
        T.Right shadeFn ->
          let bindings =
                [ KBindAccel "accel" 0,
                  KBindBuffer "tri_rest" 1 KDevice KVec4 True,
                  KBindBuffer "tri_nrm" 2 KDevice KVec4 True,
                  KBindBuffer "thermal_slice" 3 KConstant KVec4 True,
                  KBindBuffer "bounds_slice" 4 KConstant KVec4 True,
                  KBindBuffer "out_rgba" 5 KDevice KVec4 False
                ]
              -- Compact loop state across KTraceRay:
              --   v100: ray_o (float3, 3 regs)
              --   v101: ray_d (float3, 3 regs)
              --   v102: throughput (half3, 2 regs)
              --   v103: radiance (float3, 3 regs)
              -- Total loop-carried live state across KTraceRay <= 12 regs!
              kernelStmts =
                [ KLet 90 KU32 (KSwizzle (KParamRef "gid") "x"),
                  KLet 91 KU32 (KSwizzle (KParamRef "gid") "y"),
                  KIf
                    (KBinOp KOr (KBinOp KGe (KVar 90) (KLitU32 64)) (KBinOp KGe (KVar 91) (KLitU32 64)))
                    [KReturn T.Nothing]
                    [],
                  KLet 92 KF32 (KBinOp KSub (KBinOp KMul (KBinOp KDiv (KBinOp KAdd (KUnOp KIntToF32 (KVar 90)) (KLitF32 0.5)) (KLitF32 64.0)) (KLitF32 2.0)) (KLitF32 1.0)),
                  KLet 93 KF32 (KBinOp KSub (KBinOp KMul (KBinOp KDiv (KBinOp KAdd (KUnOp KIntToF32 (KVar 91)) (KLitF32 0.5)) (KLitF32 64.0)) (KLitF32 2.0)) (KLitF32 1.0)),
                  KVarDecl 100 KVec3 (KVecCtor KVec3 [KLitF32 0.0, KLitF32 0.0, KLitF32 2.5]),
                  KVarDecl 101 KVec3 (KUnOp KNorm (KVecCtor KVec3 [KVar 92, KVar 93, KLitF32 (-1.8)])),
                  KVarDecl 102 KHVec3 (KUnOp KVec3ToHVec3 (KVecCtor KVec3 [KLitF32 1.0, KLitF32 1.0, KLitF32 1.0])),
                  KVarDecl 103 KVec3 (KVecCtor KVec3 [KLitF32 0.0, KLitF32 0.0, KLitF32 0.0]),
                  KFor
                    104
                    (KLitI32 0)
                    (KLitI32 4)
                    [ KLet 105 KHit (KTraceRay "accel" (KVar 100) (KVar 101) (KLitF32 0.001) (KLitF32 10000.0)),
                      KIf
                        (KUnOp KNot (KSwizzle (KVar 105) "hit"))
                        [ KLet 106 KVec3 (KVecCtor KVec3 [KLitF32 0.02, KLitF32 0.05, KLitF32 0.11]),
                          KAssign 103 (KBinOp KAdd (KVar 103) (KBinOp KMul (KUnOp KHVec3ToVec3 (KVar 102)) (KVar 106))),
                          KBreak
                        ]
                        [ -- Rematerialize hit point, attributes, and shading AFTER KTraceRay barrier
                          KLet 107 KF32 (KSwizzle (KVar 105) "t"),
                          KLet 108 KU32 (KSwizzle (KVar 105) "prim"),
                          KLet 109 KVec3 (KBinOp KAdd (KVar 100) (KBinOp KMul (KVar 101) (KVar 107))),
                          KLet 110 KVec3 (KSwizzle (KLoadBuf "tri_rest" (KVar 108)) "xyz"),
                          KLet 111 KVec3 (KUnOp KNorm (KSwizzle (KLoadBuf "tri_nrm" (KVar 108)) "xyz")),
                          KLet 112 KF32 (KClamp (KBinOp KAdd (KBinOp KMul (KSwizzle (KVar 109) "x") (KLitF32 0.5)) (KLitF32 0.5)) (KLitF32 0.0) (KLitF32 1.0)),
                          KLet 113 KVec4 (KSampleTex1D "thermal_slice" (KVar 112)),
                          KLet 114 KVec4 (KSampleTex1D "bounds_slice" (KVar 112)),
                          KLet 115 KVec3 (KUnOp KNorm (KVecCtor KVec3 [KLitF32 0.4, KLitF32 0.6, KLitF32 0.7])),
                          KLet
                            116
                            KVec4
                            ( KCall
                                "shade_ew_armor"
                                [ KVar 110,
                                  KVar 111,
                                  KVar 115,
                                  KVar 113,
                                  KVar 114,
                                  KSwizzle (KVar 109) "y"
                                ]
                            ),
                          -- Perforated hole (alpha < 0.5): advance ray origin past shell without attenuating!
                          KIf
                            (KBinOp KLt (KSwizzle (KVar 116) "w") (KLitF32 0.5))
                            [KAssign 100 (KBinOp KAdd (KVar 109) (KBinOp KMul (KVar 101) (KLitF32 0.005)))]
                            [ KAssign 103 (KBinOp KAdd (KVar 103) (KBinOp KMul (KUnOp KHVec3ToVec3 (KVar 102)) (KSwizzle (KVar 116) "xyz"))),
                              KBreak
                            ]
                        ]
                    ],
                  KLet 120 KU32 (KBinOp KAdd (KBinOp KMul (KSwizzle (KParamRef "gid") "y") (KLitU32 64)) (KSwizzle (KParamRef "gid") "x")),
                  KStoreBuf
                    "out_rgba"
                    (KVar 120)
                    ( KVecCtor
                        KVec4
                        [ KSwizzle (KVar 103) "x",
                          KSwizzle (KVar 103) "y",
                          KSwizzle (KVar 103) "z",
                          KLitF32 1.0
                        ]
                    )
                ]
              kern = KKernel "fra192_pathtrace" bindings "gid" kernelStmts
           in T.Right (KModule [shadeFn] [kern])

buildFra192PrototypeArtifact :: T.Either H.String MetalArtifact
buildFra192PrototypeArtifact =
  case buildFra192PrototypeModule of
    T.Left err -> T.Left err
    T.Right kmod -> emitMetalModule kmod

-- Typed ShaderM / KernelM / ModuleM eDSL version of the Fra 192 hybrid-motion
-- path-tracing kernel: mixes CoreExpr-lowered helper (`importCoreFn6`), pure
-- ShaderM helper (`fn2`), half-precision `HVec3` loop-carried throughput,
-- `ifVal` lazy branch short-circuiting, and named register budget checking.
buildFra192ShaderDslWithBudget :: Int -> T.Either H.String DSL.CompiledShader
buildFra192ShaderDslWithBudget budget =
  DSL.compileShader $ do
    DSL.setMaxLiveRegs (fromIntegral budget)
    shadeArmor <-
      DSL.importCoreFn6
        "shade_ew_armor"
        ("ew_rest", "nrm", "light_dir", "thermal", "bounds", "across")
        ewArmorCoreExpr
    fresnelRim <-
      DSL.fn2 "fresnel_rim" ("nrm", "view_dir") $ \nrm viewDir -> do
        ndotv <- DSL.letNamed "ndotv" (DSL.gclamp (DSL.gdot nrm viewDir) (DSL.f32 0.0) (DSL.f32 1.0))
        oneMinus <- DSL.let_ (DSL.gsub (DSL.f32 1.0) ndotv)
        -- Duplicate pure expression inside basic block: CSE collapses this automatically.
        dupA <- DSL.let_ (DSL.gmul oneMinus oneMinus)
        dupB <- DSL.let_ (DSL.gmul oneMinus oneMinus)
        pure (DSL.gmul dupA dupB)
    DSL.kernel "fra192_dsl_pathtrace" $ do
      motionScene <- DSL.bindMotionAccel "motion_scene" 0
      staticShadow <- DSL.bindStaticAccel "static_shadow" 1
      triRest <- DSL.bindReadBuf "tri_ew_rest" 2
      triNrm <- DSL.bindReadBuf "tri_normals" 3
      thermal0 <- DSL.bindConstBuf "bay_thermal_0" 4
      bounds0 <- DSL.bindConstBuf "bay_bounds_0" 5
      outRgba <- DSL.bindWriteBuf "out_rgba" 6
      atlasDiff <- DSL.bindTex2D "atlas_diff" 0
      DSL.onGrid $ \gid -> do
        px <- DSL.letNamed "px" (DSL.u32ToF32 (DSL.ux gid))
        py <- DSL.letNamed "py" (DSL.u32ToF32 (DSL.uy gid))
        rayO <- DSL.varNamed "ray_o" (DSL.vec3 (DSL.gmul px (DSL.f32 0.01)) (DSL.gmul py (DSL.f32 0.01)) (DSL.f32 4.0))
        rayD <- DSL.letNamed "ray_d" (DSL.gnorm (DSL.vec3 (DSL.f32 0.0) (DSL.f32 0.0) (DSL.f32 (-1.0))))
        thru <- DSL.varNamed "thru" (DSL.hvec3 (DSL.f32 1.0) (DSL.f32 1.0) (DSL.f32 1.0))
        accum <- DSL.varNamed "accum" (DSL.vec3Splat 0.0)
        DSL.for_ (DSL.i32 0) (DSL.i32 4) $ \bounce -> do
          shutterT <- DSL.letNamed "shutter_t" (DSL.gclamp (DSL.gmul (DSL.i32ToF32 bounce) (DSL.f32 0.25)) (DSL.f32 0.0) (DSL.f32 1.0))
          hit <- DSL.traceMotion motionScene (DSL.readVar rayO) rayD (DSL.f32 0.002) (DSL.f32 1000.0) shutterT
          DSL.if_
            (DSL.gnot (DSL.hitOk hit))
            DSL.break_
            ( do
                -- Scoped shading block: temporary registers die before static shadow trace!
                shOrigin <- DSL.scoped $ do
                  prim <- DSL.let_ (DSL.hitPrim hit)
                  hitP <- DSL.let_ (DSL.gadd (DSL.readVar rayO) (DSL.gscale rayD (DSL.hitT hit)))
                  rest <- DSL.let_ (DSL.vxyz (DSL.loadBuf triRest prim))
                  nrm <- DSL.let_ (DSL.vxyz (DSL.loadBuf triNrm prim))
                  texAlb <- DSL.let_ (DSL.vxyz (DSL.sample2D atlasDiff (DSL.hitBary hit)))
                  along <- DSL.let_ (DSL.gclamp (DSL.gadd (DSL.gmul (DSL.vx rest) (DSL.f32 0.05)) (DSL.f32 0.5)) (DSL.f32 0.0) (DSL.f32 1.0))
                  th <- DSL.let_ (DSL.sample1D thermal0 along)
                  bd <- DSL.let_ (DSL.sample1D bounds0 along)
                  lightDir <- DSL.let_ (DSL.vec3 (DSL.f32 0.577) (DSL.f32 0.577) (DSL.f32 0.577))
                  shaded <- DSL.let_ (DSL.call6 shadeArmor rest nrm lightDir th bd (DSL.vy hitP))
                  rim <- DSL.let_ (DSL.call2 fresnelRim nrm (DSL.gneg rayD))
                  surfRgb <-
                    DSL.ifVal
                      (DSL.glt (DSL.vw shaded) (DSL.f32 0.5))
                      (pure (DSL.vec3Splat 0.0))
                      (pure (DSL.gadd (DSL.vxyz shaded) (DSL.gscale texAlb rim)))
                  DSL.if_
                    (DSL.glt (DSL.vw shaded) (DSL.f32 0.5))
                    (DSL.setVar rayO (DSL.gadd hitP (DSL.gscale rayD (DSL.f32 0.005))))
                    ( do
                        DSL.setVar accum (DSL.gadd (DSL.readVar accum) (DSL.gmul (DSL.fromHalf3 (DSL.readVar thru)) surfRgb))
                        DSL.setVar thru (DSL.toHalf3 (DSL.gscale (DSL.fromHalf3 (DSL.readVar thru)) (DSL.f32 0.65)))
                        DSL.setVar rayO (DSL.gadd hitP (DSL.gscale nrm (DSL.f32 0.003)))
                    )
                  pure (DSL.gadd hitP (DSL.gscale lightDir (DSL.f32 0.01)))
                shHit <-
                  DSL.traceStatic
                    staticShadow
                    shOrigin
                    (DSL.vec3 (DSL.f32 0.577) (DSL.f32 0.577) (DSL.f32 0.577))
                    (DSL.f32 0.002)
                    (DSL.f32 500.0)
                DSL.when_ (DSL.hitOk shHit) $ do
                  DSL.setVar accum (DSL.gscale (DSL.readVar accum) (DSL.f32 0.85))
            )
        idx <- DSL.let_ (DSL.gadd (DSL.gmul (DSL.uy gid) (DSL.u32 64)) (DSL.ux gid))
        rgb <- DSL.let_ (DSL.readVar accum)
        DSL.storeBuf outRgba idx (DSL.vec4 (DSL.vx rgb) (DSL.vy rgb) (DSL.vz rgb) (DSL.f32 1.0))

buildFra192ShaderDsl :: T.Either H.String DSL.CompiledShader
buildFra192ShaderDsl = buildFra192ShaderDslWithBudget 40

run :: IO ()
run = do
  let check msg ok = unless ok (fail msg)

  -- 1. Zero-GC & unboxed representation gate checks
  expectRejected "boxed RepPtr runtime rep" (runtimeRepToKType IR.RepPtr)
  expectRejected
    "escaping closure in kernel"
    (lowerCoreFunction "bad_closure" [("x", KF32)] KF32 M.empty (IR.CLam (xname 1 "x") IR.RepDouble (IR.CLam (xname 2 "y") IR.RepDouble (cvar 1 "x"))))
  expectRejected
    "heap String literal in kernel"
    (lowerCoreFunction "bad_string" [("x", KF32)] KF32 M.empty (IR.CLam (xname 1 "x") IR.RepDouble (IR.CString "heap")))
  expectRejected
    "general recursion CLetRec in kernel"
    ( lowerCoreFunction
        "bad_rec"
        [("x", KF32)]
        KF32
        M.empty
        (IR.CLam (xname 1 "x") IR.RepDouble (IR.CLetRec [(xname 2 "loop", IR.RepDouble, cvar 2 "loop")] (cvar 2 "loop")))
    )

  -- 2. Positive CoreExpr -> KernelIR -> MSL lowering & register-pressure stats
  artifact <- checked buildFra192PrototypeArtifact
  let src = H.unpack (metalSource artifact)
      st = metalStats artifact
      maxLive = fromIntegral (statsMaxLiveAcrossTrace st) :: Int
      traces = fromIntegral (statsTraceCount st) :: Int
      fbms = fromIntegral (statsFbmGradCount st) :: Int
      branches = fromIntegral (statsBranchCount st) :: Int

  check ("expected 1 raytrace barrier, got " ++ show traces) (traces == 1)
  check ("expected single-pass analytic gradient FBM (1), got " ++ show fbms) (fbms == 1)
  check ("expected short-circuit branches (>= 4), got " ++ show branches) (branches >= 4)
  check
    ("expected compact live footprint across KTraceRay (<= 14 slots), got " ++ show maxLive)
    (maxLive > 0 && maxLive <= 14)

  -- 3. Structural MSL emission contract checks
  check "MSL includes metal_raytracing" ("#include <metal_raytracing>" `isInfixOf` src)
  check "MSL emits intersector<triangle_data>" ("intersector<triangle_data>" `isInfixOf` src)
  check "MSL emits 3D Perlin gradient table" ("MLF_PERLIN_GRAD3" `isInfixOf` src)
  check "MSL emits analytic mlf_fbm3_grad" ("mlf_fbm3_grad(" `isInfixOf` src)
  check "MSL emits analytic mlf_bump_perturb" ("mlf_bump_perturb(" `isInfixOf` src)
  check "MSL emits lowered shade_ew_armor helper" ("static inline float4 shade_ew_armor(" `isInfixOf` src)
  check "MSL emits fra192_pathtrace kernel" ("kernel void fra192_pathtrace(" `isInfixOf` src)

  -- 4. Hardware motion-blur acceleration structure & 2D texture atlas emission checks
  let motionKern =
        KKernel
          "motion_tex_smoke"
          [ KBindMotionAccel "m_accel" 0,
            KBindBuffer "out" 1 KDevice KVec4 False,
            KBindTex2D "atlas_diff" 0
          ]
          "gid"
          [ KLet
              1
              KHit
              ( KTraceRayMotion
                  "m_accel"
                  (KVecCtor KVec3 [KLitF32 0.0, KLitF32 0.0, KLitF32 0.0])
                  (KVecCtor KVec3 [KLitF32 0.0, KLitF32 0.0, KLitF32 (-1.0)])
                  (KLitF32 0.01)
                  (KLitF32 100.0)
                  (KLitF32 0.5)
              ),
            KLet 2 KVec4 (KSampleTex2D "atlas_diff" (KSwizzle (KVar 1) "bary")),
            KStoreBuf "out" (KSwizzle (KParamRef "gid") "x") (KVar 2)
          ]
  motionArt <- checked (emitMetalModule (KModule [] [motionKern]))
  let mSrc = H.unpack (metalSource motionArt)
  check "MSL emits motion accel binding" ("acceleration_structure<primitive_motion>" `isInfixOf` mSrc)
  check "MSL emits mlf_trace_ray_motion" ("mlf_trace_ray_motion(" `isInfixOf` mSrc)
  check "MSL emits mlf_sample_2d" ("mlf_sample_2d(" `isInfixOf` mSrc)

  -- 5. Verifier rejects undeclared or static/motion-mismatched acceleration structures
  let badKern =
        KKernel
          "bad_rt"
          [KBindBuffer "out" 0 KDevice KVec4 False]
          "gid"
          [ KLet
              1
              KHit
              ( KTraceRay
                  "missing_accel"
                  (KVecCtor KVec3 [KLitF32 0.0, KLitF32 0.0, KLitF32 0.0])
                  (KVecCtor KVec3 [KLitF32 0.0, KLitF32 0.0, KLitF32 1.0])
                  (KLitF32 0.01)
                  (KLitF32 100.0)
              )
          ]
  expectRejected "undeclared accel binding" (verifyKernelModule (KModule [KFunc "noop" [] KVoid [KReturn T.Nothing]] [badKern]))
  let mismatchedKern =
        KKernel
          "bad_motion_mismatch"
          [KBindAccel "static_only" 0]
          "gid"
          [ KLet
              1
              KHit
              ( KTraceRayMotion
                  "static_only"
                  (KVecCtor KVec3 [KLitF32 0.0, KLitF32 0.0, KLitF32 0.0])
                  (KVecCtor KVec3 [KLitF32 0.0, KLitF32 0.0, KLitF32 1.0])
                  (KLitF32 0.01)
                  (KLitF32 100.0)
                  (KLitF32 0.5)
              )
          ]
  expectRejected "KTraceRayMotion against static KBindAccel" (verifyKernelModule (KModule [] [mismatchedKern]))

  -- 6. Typed ShaderDSL (`ShaderM` / `KernelM` / `ModuleM`) lowering, CSE, and register-budget diagnostics
  dslCompiled <- checked buildFra192ShaderDsl
  let dslSrc = H.unpack (DSL.compiledSource dslCompiled)
      dslSt = DSL.compiledStats dslCompiled
      dslLive = fromIntegral (statsMaxLiveAcrossTrace dslSt) :: Int
      dslTraces = fromIntegral (statsTraceCount dslSt) :: Int
      dslBarriers = DSL.compiledBarriers dslCompiled
  check ("ShaderDSL expected 2 raytrace barriers, got " ++ show dslTraces) (dslTraces == 2)
  check ("ShaderDSL expected compact live registers (<= 32), got " ++ show dslLive) (dslLive > 0 && dslLive <= 32)
  check "ShaderDSL emits motion kernel" ("kernel void fra192_dsl_pathtrace(" `isInfixOf` dslSrc)
  check "ShaderDSL emits fresnel_rim helper" ("static inline float fresnel_rim(" `isInfixOf` dslSrc)
  check "ShaderDSL records barrier diagnostics" (L.length dslBarriers == 2)

  -- Tight register budget gate must reject and name offending live registers (e.g. `thru` / `accum`)
  case buildFra192ShaderDslWithBudget 4 of
    T.Right _ -> fail "expected tight register budget (4 slots) to reject ShaderDSL kernel"
    T.Left budgetErr -> do
      let errStr = H.unpack budgetErr
      check ("budget diagnostic mentions budget=4: " ++ errStr) ("budget=4" `isInfixOf` errStr)
      check ("budget diagnostic names live register 'thru': " ++ errStr) ("thru(" `isInfixOf` errStr)

  -- Basic-block CSE collapses duplicate analytic FBM within a block,
  -- while flushing across raytrace suspension barriers so live ranges do not stretch!
  cseWithinBlock <-
    checked $
      DSL.compileShader $ do
        DSL.kernel "cse_fbm_dedup" $ do
          outBuf <- DSL.bindWriteBuf "out" 0
          DSL.onGrid $ \gid -> do
            p <- DSL.let_ (DSL.vec3 (DSL.u32ToF32 (DSL.ux gid)) (DSL.u32ToF32 (DSL.uy gid)) (DSL.f32 0.5))
            g1 <- DSL.fbm3GradM p 5 0.66 0.42
            g2 <- DSL.fbm3GradM p 5 0.66 0.42
            DSL.storeBuf outBuf (DSL.ux gid) (DSL.gadd g1 g2)
  let cseFbmCount = fromIntegral (statsFbmGradCount (DSL.compiledStats cseWithinBlock)) :: Int
  check ("expected CSE to collapse duplicate fbm3GradM to 1 call, got " ++ show cseFbmCount) (cseFbmCount == 1)

  cseAcrossBarrier <-
    checked $
      DSL.compileShader $ do
        DSL.kernel "cse_trace_barrier" $ do
          accel <- DSL.bindStaticAccel "scene" 0
          outBuf <- DSL.bindWriteBuf "out" 1
          DSL.onGrid $ \gid -> do
            p <- DSL.let_ (DSL.vec3 (DSL.u32ToF32 (DSL.ux gid)) (DSL.f32 0.0) (DSL.f32 1.0))
            gBefore <- DSL.fbm3GradM p 4 0.5 0.3
            _ <- DSL.traceStatic accel (DSL.vxyz gBefore) (DSL.vec3 (DSL.f32 0.0) (DSL.f32 0.0) (DSL.f32 (-1.0))) (DSL.f32 0.01) (DSL.f32 10.0)
            gAfter <- DSL.fbm3GradM p 4 0.5 0.3
            DSL.storeBuf outBuf (DSL.ux gid) gAfter
  let barrierFbmCount = fromIntegral (statsFbmGradCount (DSL.compiledStats cseAcrossBarrier)) :: Int
  check ("expected trace barrier to prevent hoisting/reusing FBM across KTraceRay (2), got " ++ show barrierFbmCount) (barrierFbmCount == 2)

  -- 7. M1 extensions: 1D grid skinning, 3D LUT texture sampling, occluded shadow ray,
  --    packed_float3 / uchar stores, scientific-notation float literals, math primitives & RenderGraph wire encoding
  let sin1 = Prim.sinDouble 0.5
      cos1 = Prim.cosDouble 0.5
      unitCircle = sin1 * sin1 + cos1 * cos1
      atan1 = Prim.atan2Double 1.0 1.0
      exp0 = Prim.expDouble 0.0
  check "sin^2 + cos^2 == 1" (abs (unitCircle - 1.0) < 1.0e-12)
  check "atan2(1,1) == pi/4" (abs (atan1 - 0.7853981633974483) < 1.0e-12)
  check "exp(0) == 1" (abs (exp0 - 1.0) < 1.0e-12)

  m1Compiled <-
    checked $
      DSL.compileShader $ do
        DSL.kernel "m1_skin_and_agx" $ do
          shadowAccel <- DSL.bindStaticAccel "shadow_as" 0
          inPos <- DSL.bindReadBuf "in_pos" 1
          outPos3 <- DSL.bindWriteBuf "out_pos3" 2
          outRgb24 <- DSL.bindWriteBuf "out_rgb24" 3
          agxLut <- DSL.bindTex3D "agx_lut" 0
          DSL.onGrid1D $ \cid -> do
            p4 <- DSL.let_ (DSL.loadBuf inPos cid)
            p <- DSL.let_ (DSL.vxyz p4)
            occ <- DSL.traceOccluded shadowAccel p (DSL.vec3 (DSL.f32 0.0) (DSL.f32 1.0) (DSL.f32 0.0)) (DSL.f32 0.000244140625) (DSL.f32 100.0)
            sh <- DSL.let_ (DSL.select occ (DSL.f32 0.25) (DSL.f32 1.0))
            uvw <- DSL.let_ (DSL.gclamp (DSL.gscale (DSL.vec3 sh sh sh) (DSL.glog2 (DSL.f32 2.0))) (DSL.vec3Splat 0.0) (DSL.vec3Splat 1.0))
            lutRgb <- DSL.let_ (DSL.vxyz (DSL.sample3D agxLut uvw))
            q <- DSL.let_ (DSL.f32ToU32 (DSL.ground (DSL.gmul (DSL.vx lutRgb) (DSL.f32 255.0))))
            DSL.storeBuf outPos3 cid (DSL.packVec3 p)
            DSL.storeBuf outRgb24 (DSL.gbitAnd cid (DSL.u32 255)) (DSL.u32ToU8 q)
  let m1Src = H.unpack (DSL.compiledSource m1Compiled)
  check "M1 MSL emits texture3d binding" ("texture3d<float, access::sample> agx_lut" `isInfixOf` m1Src)
  check "M1 MSL emits mlf_sample_3d helper" ("mlf_sample_3d(" `isInfixOf` m1Src)
  check "M1 MSL emits mlf_trace_occluded helper" ("mlf_trace_occluded(" `isInfixOf` m1Src)
  check "M1 MSL emits packed_float3 buffer" ("device packed_float3 *out_pos3" `isInfixOf` m1Src)
  check "M1 MSL emits uchar buffer" ("device uchar *out_rgb24" `isInfixOf` m1Src)
  check "M1 MSL preserves small float precision in scientific notation" ("2.44140625e-4f" `isInfixOf` m1Src)

  let (_, rgCmds) =
        RG.runGraphM
          ( do
              RG.cmdBuildStaticBlas (RG.GpuBlas 1) (RG.GpuBuf 2 96) 0 12 8
              RG.cmdOidnDenoise 64 64 (RG.GpuBuf 3 65536) (RG.GpuBuf 4 65536) (RG.GpuBuf 5 65536) (RG.GpuBuf 6 65536)
          )
  rgEnc <- RG.encodeRenderGraph rgCmds
  rgBytes <- checked rgEnc
  rgLen <- Prim.lengthByteArray rgBytes
  b0 <- Prim.readByteArray rgBytes 0
  b1 <- Prim.readByteArray rgBytes 1
  b2 <- Prim.readByteArray rgBytes 2
  b3 <- Prim.readByteArray rgBytes 3
  nCmd0 <- Prim.readByteArray rgBytes 4
  check "RenderGraph magic 'MFGP'" ([b0, b1, b2, b3] == [0x4D, 0x46, 0x47, 0x50])
  check ("RenderGraph command count == 2, got " ++ show nCmd0) (nCmd0 == 2)
  check ("RenderGraph encoded byte length == 60, got " ++ show rgLen) (rgLen == 60)

main :: IO ()
main = do
  args <- getArgs
  run
  case args of
    ["--emit-msl", outPath] -> do
      artifact <- checked buildFra192PrototypeArtifact
      writeFile outPath (H.unpack (metalSource artifact))
      let st = metalStats artifact
      putStrLn
        ( "NativeMetalKernel OK | max_live_regs_across_trace="
            ++ show (statsMaxLiveAcrossTrace st)
            ++ " traces="
            ++ show (statsTraceCount st)
            ++ " analytic_fbm_grad="
            ++ show (statsFbmGradCount st)
            ++ " short_circuit_branches="
            ++ show (statsBranchCount st)
            ++ " -> "
            ++ outPath
        )
    ["--emit-dsl-msl", outPath] -> do
      compiled <- checked buildFra192ShaderDsl
      writeFile outPath (H.unpack (DSL.compiledSource compiled))
      let st = DSL.compiledStats compiled
      putStrLn
        ( "NativeMetalKernel ShaderDSL OK | max_live_regs_across_trace="
            ++ show (statsMaxLiveAcrossTrace st)
            ++ " traces="
            ++ show (statsTraceCount st)
            ++ " analytic_fbm_grad="
            ++ show (statsFbmGradCount st)
            ++ " -> "
            ++ outPath
        )
    _ -> putStrLn "NativeMetalKernel OK"
