-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Main where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.NCG as NCG
import qualified Bootstrap.NCG.Arm64.Fixup as ArmFixup
import qualified Bootstrap.NCG.Arm64.Frame as Frame
import qualified Bootstrap.NCG.Arm64.Lower as A
import qualified Bootstrap.NCG.Arm64.Select as ArmSelect
import qualified Bootstrap.NCG.COFF as COFF
import qualified Bootstrap.NCG.ELF as ELF
import qualified Bootstrap.NCG.MachO as O
import qualified Bootstrap.NCG.MachineVerify as ArmVerify
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.StackMap as SM
import qualified Bootstrap.NCG.X86_64.Alloc as X86Alloc
import qualified Bootstrap.NCG.X86_64.Frame as X86Frame
import qualified Bootstrap.NCG.X86_64.Lower as X86
import qualified Bootstrap.NCG.X86_64.MachineVerify as X86Verify
import qualified Bootstrap.NCG.X86_64.Physical as X64
import qualified Bootstrap.NCG.X86_64.Select as X86Select
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Primitive as NP
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Specialize as I
import qualified Bootstrap.Native.Static as S
import qualified Bootstrap.Native.Verify as V
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

signature :: String -> Maybe R.Signature
signature name =
  if eqString name "fixture_stack_oracle"
    then Just (R.Signature stackTypes [LI64])
    else
      if eqString name "fixture_rbp_gc_alloc"
        then Just (R.Signature [LI64] [LGc])
        else
          if eqString name "fixture_rbp_gc_trigger"
            then Just (R.Signature [LI64] [LI64])
            else
              if eqString name "fixture_rbp_gc_verify"
                then Just (R.Signature [LGc] [LI64])
                else
                  if eqString name "fixture_rbp_gc_cold_frame"
                    then Just (R.Signature [LI64, LI64, LI64] [LI64])
                    else case R.runtimeSignature name of
                      Nothing -> H.helperSignature name
                      known -> known

stackTypes :: [LowType]
stackTypes =
  L.concat
    [ L.replicate 8 LI64,
      L.replicate 8 LF64,
      [LI8, LI16, LI32, LI64, LF64, LI16, LI8]
    ]

stackClients :: [LowFunction]
stackClients =
  let params = L.mapIndexed (\i ty -> (i, ty)) stackTypes
      passReg i ty =
        let src = if i < 8 then 7 - i else if i < 16 then 23 - i else i
         in (ty, LReg src)
      passConst i ty = case ty of
        LF64 -> (ty, LBits (doubleToBits (intToDouble (i + 1))))
        _ -> (ty, LImm (i + 1))
   in [ LowFunction
          "fixture_stack_args"
          True
          params
          [LI64]
          [LowBlock 0 [] [] (LTail (LSymbol "fixture_stack_oracle") (L.mapIndexed passReg stackTypes))],
        LowFunction
          "fixture_stack_from_zero"
          True
          []
          [LI64]
          [LowBlock 0 [] [] (LTail (LSymbol "fixture_stack_oracle") (L.mapIndexed passConst stackTypes))]
      ]

-- The C oracle checks that conservative scanning pins this value across
-- both frames. Keep these two fixtures map-free on every ABI.
isConservativeProof :: String -> Bool
isConservativeProof name =
  eqString name "fixture_rbp_gc_normal" || eqString name "fixture_rbp_gc_cold_frame"

positionArm :: Frame.Arm64ABI -> SM.Input -> Either String ArmFixup.Positioned
positionArm abi input =
  let fn = SM.inputFunction input
   in if isConservativeProof (H.helperName fn)
        then L.bindEither (ArmSelect.selectFunction fn) (A.positionMachineFor abi)
        else A.lowerInput abi ArmVerify.OptInPublicPair input

-- Export the actual helpers to the C oracle under their normal bare names.
emit :: O.Object -> SM.Input -> Either String O.Object
emit obj input = do
  code <- positionArm Frame.DarwinArm64ABI input
  O.addPositioned (H.helperName (SM.inputFunction input)) Exported code obj

emitElf :: ELF.Object -> SM.Input -> Either String ELF.Object
emitElf obj input = do
  code <- positionArm Frame.LinuxAAPCS64 input
  ELF.addPositioned (H.helperName (SM.inputFunction input)) Exported code obj

emitX86Elf :: ELF.X86_64Object -> SM.Input -> Either String ELF.X86_64Object
emitX86Elf obj input = do
  let name = H.helperName (SM.inputFunction input)
  code <-
    if isConservativeProof name
      then do
        m <- X86Select.selectFunction (SM.inputFunction input)
        assigned <- X86.assignMachineWith X64.ABISysV64 (X86Verify.StrictReturns (\_ -> Nothing)) m
        verifySysVRbpGcAssigned name assigned
        X86.emitAssigned m assigned
      else X86.lowerInput X64.ABISysV64 (X86Verify.StrictReturns (\_ -> Nothing)) input
  ELF.addX86_64Positioned name Exported code obj

emitX86Coff :: COFF.X86_64Object -> SM.Input -> Either String COFF.X86_64Object
emitX86Coff obj input = do
  let fn = SM.inputFunction input
      name = H.helperName fn
      policy = X86Verify.StrictReturns (\_ -> Nothing)
  code <-
    if isConservativeProof name
      then L.bindEither (X86Select.selectFunction fn) (X86.positionMachineWith X64.ABIWin64 policy)
      else X86.lowerInput X64.ABIWin64 policy input
  COFF.addX86_64Positioned name Exported code obj

literal :: String -> LowFunction
literal name =
  LowFunction
    ("fixture_" ++ name)
    True
    []
    [LGc]
    [LowBlock 0 [] (S.staticHandle 0 name) (LRet [LReg 0])]

-- Use sparse ids and keep both the original input and its evaluated
-- value alive across successive fast and fallback blocks.
client :: String -> [LowInst] -> LowValue -> LowFunction
client name ops result =
  LowFunction
    name
    True
    [(0, LGc), (1, LGc)]
    [LGc]
    [LowBlock 19 [] ops (LRet [result])]

inlineClient :: LowFunction
inlineClient =
  client
    "fixture_inline"
    [ H.helperCall 91 "mlf.allocate.thunk.fill.2" [LSymbol "fixture_lazy", LReg 0, LReg 1],
      H.helperCall 2 "mlf.force" [LReg 91],
      H.helperCall 3 "mlf.force" [LReg 91],
      H.helperCall 4 "mlf.closure.capture.1" [LSymbol "fixture_addenv", LReg 3],
      H.helperCall 5 "mlf.force" [LReg 4],
      H.helperCall 6 "mlf.application.inline" [LReg 5, LReg 2],
      R.runtimeCall 7 "mlf_force" [LReg 6],
      H.helperCall 8 "mlf.construct.1" [LImm 23, LReg 7],
      H.helperCall 9 "mlf.construct.2" [LImm 24, LReg 8, LReg 91],
      H.helperCall 10 "mlf.force" [LReg 9]
    ]
    (LReg 10)

standardClient :: LowFunction
standardClient =
  client
    "fixture_standard"
    [ H.helperCall 2 "mlf.thunk.inline" [LSymbol "fixture_constant", LImm 0],
      H.helperCall 3 "mlf.closure.inline" [LSymbol "fixture_identity", LImm 0],
      H.helperCall 4 "mlf.closure.multi.inline" [LSymbol "fixture_identity", LImm 0, LSymbol "two"],
      R.runtimeCall 5 "mlf_constructor_new" [LImm 32, LImm 3],
      LStore LGc (LReg 2) (LReg 5) 0,
      LStore LGc (LReg 3) (LReg 5) 8,
      LStore LGc (LReg 4) (LReg 5) 16
    ]
    (LReg 5)

-- All six allocations depend on earlier members. The runtime layouts
-- span five different aligned sizes and cross bitmap words in the loop.
batchClient :: LowFunction
batchClient =
  let pick = LSymbol "fixture_pick"
   in client
        "fixture_batch"
        [ H.helperCall 2 "mlf.construct.1" [LImm 50, LReg 0],
          H.helperCall 3 "mlf.construct.2" [LImm 51, LReg 2, LReg 1],
          H.helperCall 4 "mlf.allocate.thunk.fill.3" [pick, LReg 1, LReg 0, LReg 3],
          H.helperCall 5 "mlf.closure.capture.5" [pick, LReg 0, LReg 1, LReg 4, LReg 3, LReg 2],
          H.helperCall 6 "mlf.allocate.thunk.fill.7" [pick, LReg 2, LReg 3, LReg 4, LReg 5, LReg 0, LReg 1, LReg 5],
          H.helperCall 7 "mlf.construct.2" [LImm 52, LReg 6, LReg 5]
        ]
        (LReg 7)

-- Consecutive 3..7-field constructors with inter-object dependencies batch into
-- a single LTryBump without double-zeroing (5 objects = 256 bytes <= 480 bytes).
constructBatchClient :: LowFunction
constructBatchClient =
  client
    "fixture_construct_batch"
    [ H.helperCall 2 "mlf.construct.3" [LImm 63, LReg 0, LReg 1, LReg 0],
      H.helperCall 3 "mlf.construct.4" [LImm 64, LReg 2, LReg 0, LReg 1, LReg 2],
      H.helperCall 4 "mlf.construct.5" [LImm 65, LReg 3, LReg 2, LReg 1, LReg 0, LReg 3],
      H.helperCall 5 "mlf.construct.6" [LImm 66, LReg 4, LReg 3, LReg 2, LReg 1, LReg 0, LReg 4],
      H.helperCall 6 "mlf.construct.7" [LImm 67, LReg 5, LReg 4, LReg 3, LReg 2, LReg 1, LReg 0, LReg 5]
    ]
    (LReg 6)

-- P1-2: Specialize must keep mlf.closure.multi.inline calls intact even with
-- static symbols so bad MlfMultiDesc payloads still fail with C diagnostics.
badDescArity1Client :: LowFunction
badDescArity1Client =
  client
    "fixture_bad_desc_arity1"
    [ H.helperCall 2 "mlf.construct.1" [LImm 70, LReg 0],
      H.helperCall 3 "mlf.closure.multi.inline" [LSymbol "fixture_identity", LImm 0, LSymbol "bad_arity1"],
      H.helperCall 4 "mlf.construct.1" [LImm 71, LReg 3]
    ]
    (LReg 4)

badDescNullEnterClient :: LowFunction
badDescNullEnterClient =
  client
    "fixture_bad_desc_null_enter"
    [ H.helperCall 2 "mlf.closure.multi.inline" [LSymbol "fixture_identity", LImm 0, LSymbol "bad_null_enter"]
    ]
    (LReg 2)

stClient :: LowFunction
stClient =
  client
    "fixture_st"
    [ R.runtimeCall 2 "mlf_st_new_array" [LImm 5, LReg 0],
      R.runtimeCall 3 "mlf_st_read_array" [LReg 2, LImm 1],
      R.runtimeCall 4 "mlf_st_write_array" [LReg 2, LImm 1, LReg 1],
      R.runtimeCall 5 "mlf_st_read_array" [LReg 2, LImm 1],
      H.helperCall 6 "mlf.construct.2" [LImm 41, LReg 3, LReg 5]
    ]
    (LReg 6)

projectionClients :: [LowFunction]
projectionClients =
  let op name ty ops result =
        LowFunction name True [(0, LGc)] [ty] [LowBlock 0 [] ops (LRet [result])]
      field dest index = R.runtimeCall dest "mlf_field" [LReg 0, LImm index]
      tag = R.runtimeCall 1 "mlf_tag" [LReg 0]
   in [ op "fixture_tag" LI64 [tag] (LReg 1),
        op
          "fixture_read"
          LGc
          [field 1 0, field 2 1, H.helperCall 3 "mlf.construct.2" [LImm 33, LReg 2, LReg 1]]
          (LReg 3),
        op "fixture_last" LGc [field 1 255] (LReg 1),
        op "fixture_slot" LGc [field 1 2] (LReg 1),
        LowFunction
          "fixture_case"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock 0 [] [tag] (LSwitch LI64 (LReg 1) [(41, LowEdge 1 []), (19, LowEdge 2 [])] (LowEdge 3 [])),
            LowBlock 1 [] [field 2 3, field 3 0, field 4 2] (LRet [LReg 4]),
            LowBlock 2 [] [] (LRet [LImm 23]),
            LowBlock 3 [] [] (LRet [LImm 13])
          ]
      ]

environment :: String -> Int -> Bool -> LowFunction
environment name width pause =
  let capture i =
        if i == 0
          then LReg 0
          else
            if i == 1
              then LReg 1
              else
                if width > 100
                  then LImm (2 * i + 1)
                  else if remInt i 2 == 0 then LReg 0 else LReg 1
      write i = R.runtimeCall 0 "mlf_env_set" [LReg 2, LImm i, capture i]
      ops =
        L.concat
          [ [R.runtimeCall 2 "mlf_env_new" [LImm width]],
            if pause then [R.runtimeCall 0 "mlf_gc_collect" []] else [],
            L.map write (L.range 0 (width - 1)),
            [H.helperCall 3 "mlf.closure.inline" [LSymbol "fixture_lookup", LReg 2]]
          ]
   in client name ops (LReg 3)

environmentClients :: [LowFunction]
environmentClients =
  [ environment "fixture_environment" 12 False,
    client
      "fixture_tail_environment"
      ( L.concat
          [ [R.runtimeCall 2 "mlf_env_new" [LImm 11]],
            L.map (\i -> R.runtimeCall 0 "mlf_env_set" [LReg 2, LImm i, LReg 0]) (L.range 0 9),
            [ R.runtimeCall 0 "mlf_env_set" [LReg 2, LImm 10, LReg 1],
              H.helperCall 3 "mlf.closure.inline" [LSymbol "fixture_lookup", LReg 2]
            ]
          ]
      )
      (LReg 3),
    environment "fixture_old_environment" 404 False,
    environment "fixture_recursive_environment" 12 True
  ]

branchClients :: [LowFunction]
branchClients =
  let one p =
        let op = R.requireCall (NP.primitiveCall 2 p [LReg 0, LReg 1])
            name = "fixture_branch_" ++ showInt (P.primitiveCode p)
         in LowFunction
              name
              True
              [(0, LGc), (1, LGc)]
              [LGc]
              [ LowBlock 0 [] [op, LCmp 3 LGc LEq (LReg 2) (LImm 6)] (H.branch 3 1 2),
                LowBlock 1 [] [] (LRet [LImm 23]),
                LowBlock 2 [] [] (LRet [LImm 19])
              ]
   in L.map one [PEqInt, PLtInt, PUnsignedLtInt]

integerClients :: [LowFunction]
integerClients =
  let one p =
        let rhs = case p of
              PShiftLInt -> LImm 3
              PShiftRInt -> LImm 3
              PUnsignedShiftRInt -> LImm 3
              _ -> LImm (0 - 1)
            make prefix x y =
              let op = R.requireCall (NP.primitiveCall 2 p [x, y])
               in client (prefix ++ showInt (P.primitiveCode p)) [op] (LReg 2)
         in [ make "fixture_int_" (LReg 0) (LReg 1),
              I.specializeWith 0 (make "fixture_shared_" (LReg 0) (LReg 1)),
              make "fixture_lit_" (LReg 0) rhs,
              make "fixture_fold_" (LImm 9223372036854775807) rhs
            ]
   in L.concatMap one [PAddInt, PSubInt, PMulInt, PAndInt, POrInt, PXorInt, PEqInt, PLtInt, PUnsignedLtInt, PRemInt, PQuotInt, PShiftLInt, PShiftRInt, PUnsignedShiftRInt]

-- PR-B3d-1 P1-2: Linux LP64 #449 GC-root proof using a deferred cold transient
-- frame (hasFP=False, saved=0) and a normal frame holding the sole live LGc
-- handle in callee-saved RBP (GP 5) across direct, deferred-cold, and indirect
-- calls forcing minor + major GC. Note: #449 unmangled RBP capture and valid
-- callee-saved stack slots in intervening C frames work together to preserve
-- the handle; zero spills alone do not distinguish the two retention paths.
rbpGcColdFrame :: LowFunction
rbpGcColdFrame =
  LowFunction
    "fixture_rbp_gc_cold_frame"
    True
    [(0, LI64), (1, LI64), (2, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [LCmp 3 LI64 LEq (LReg 0) (LImm 0)]
        (LBranch (LReg 3) (LowEdge 2 []) (LowEdge 1 [])),
      LowBlock
        1
        []
        [ LCall [(4, LI64)] (LSymbol "fixture_rbp_gc_trigger") [(LI64, LReg 0)],
          LBin 5 LI64 LAdd (LReg 1) (LReg 2),
          LBin 6 LI64 LAdd (LReg 5) (LReg 4)
        ]
        (LRet [LReg 6]),
      LowBlock
        2
        []
        [LBin 7 LI64 LAdd (LReg 1) (LReg 2)]
        (LRet [LReg 7])
    ]

rbpGcNormal :: LowFunction
rbpGcNormal =
  LowFunction
    "fixture_rbp_gc_normal"
    True
    [(0, LPtr), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCall [(2, LGc)] (LSymbol "fixture_rbp_gc_alloc") [(LI64, LReg 1)],
          LCall [(3, LI64)] (LSymbol "fixture_rbp_gc_trigger") [(LI64, LImm 1)],
          LCall [(4, LI64)] (LSymbol "fixture_rbp_gc_cold_frame") [(LI64, LImm 1), (LI64, LImm 10), (LI64, LImm 20)],
          LCall [(5, LI64)] (LReg 0) [(LI64, LImm 2)],
          LCall [(6, LI64)] (LSymbol "fixture_rbp_gc_verify") [(LGc, LReg 2)],
          LBin 7 LI64 LAdd (LReg 3) (LReg 4),
          LBin 8 LI64 LAdd (LReg 7) (LReg 5),
          LBin 9 LI64 LAdd (LReg 8) (LReg 6)
        ]
        (LRet [LReg 9])
    ]

verifySysVRbpGcAssigned :: String -> X86.Assigned -> Either String ()
verifySysVRbpGcAssigned name assigned =
  if eqString name "fixture_rbp_gc_normal"
    then case assigned of
      X86.Assigned _ (X86.Plan (X86Alloc.Allocation normHomes normSlots normSaved _) (X86Frame.Frame _ _ _ _ _ _ hasFP _) _ normTrans) ->
        let normOk = case X86Alloc.lookupReg 2 normHomes of
              Just (X86Alloc.GP 5) ->
                normSlots
                  == 0
                  && andInt normSaved (X86Alloc.bit 5)
                  /= 0
                  && L.not hasFP
                  && IM.null normTrans
              _ -> False
         in if normOk
              then Right ()
              else Left "fixture_rbp_gc_normal post-specialize Assigned did not keep sole LGc root v2 in SysV64 RBP (GP 5) with hasFP=False"
    else
      if eqString name "fixture_rbp_gc_cold_frame"
        then case assigned of
          X86.Assigned _ (X86.Plan (X86Alloc.Allocation _ coldSlots coldSaved _) coldNorm _ coldTrans) ->
            let coldOk = case IM.lookup 1 coldTrans of
                  Just [X86Frame.Frame _ regs _ _ _ _ hasFP _] ->
                    coldSlots
                      == 0
                      && coldSaved
                      == 0
                      && X86Frame.frameSize coldNorm
                      == 0
                      && L.not hasFP
                      && L.not (L.any (\r -> case r of X64.R 5 -> True; _ -> False) regs)
                  _ -> False
             in if coldOk
                  then Right ()
                  else Left "fixture_rbp_gc_cold_frame post-specialize Assigned did not emit RBP-free deferred transient frame (hasFP=False)"
        else Left ("unexpected RBP GC verification target: " ++ name)

unaryClients :: [LowFunction]
unaryClients =
  let prim1Fn nm code =
        LowFunction nm True [(0, LGc)] [LGc] [LowBlock 0 [] [LCall [(1, LGc)] (LSymbol "mlf_prim1") [(LI64, LImm code), (LGc, LReg 0)]] (LRet [LReg 1])]
      foldFn nm code imm =
        LowFunction nm True [] [LGc] [LowBlock 0 [] [LCall [(0, LGc)] (LSymbol "mlf_prim1") [(LI64, LImm code), (LGc, LImm imm)]] (LRet [LReg 0])]
      perCode code =
        [ prim1Fn ("fixture_unary_" ++ showInt code) code,
          I.specializeWith 0 (prim1Fn ("fixture_unary_shared_" ++ showInt code) code)
        ]
   in L.concat
        [ L.concatMap perCode [97, 98, 113, 114, 115],
          [ foldFn "fixture_unary_fold_113_0" 113 1,
            foldFn "fixture_unary_fold_114_0" 114 1,
            foldFn "fixture_unary_fold_115_0" 115 1,
            foldFn "fixture_unary_fold_113_neg1" 113 (0 - 1),
            foldFn "fixture_unary_fold_115_neg1" 115 (0 - 1),
            foldFn "fixture_unary_fold_98_surr" 98 110593
          ]
        ]

lsrImmClients :: [LowFunction]
lsrImmClients =
  let one nm imm =
        let op = R.requireCall (NP.primitiveCall 1 PUnsignedShiftRInt [LReg 0, LImm imm])
         in LowFunction nm True [(0, LGc)] [LGc] [LowBlock 0 [] [op] (LRet [LReg 1])]
   in [ one "fixture_lsr_imm1" 3,
        one "fixture_lsr_imm2" 5
      ]

stringCodeClients :: [LowFunction]
stringCodeClients =
  [ LowFunction
      "fixture_str_code_reg"
      True
      [(0, LGc), (1, LGc)]
      [LGc]
      [LowBlock 0 [] [LCall [(2, LGc)] (LSymbol "mlf.code.string") [(LGc, LReg 0), (LGc, LReg 1)]] (LRet [LReg 2])],
    LowFunction
      "fixture_str_code_imm0"
      True
      [(0, LGc)]
      [LGc]
      [LowBlock 0 [] [LCall [(1, LGc)] (LSymbol "mlf.code.string") [(LGc, LReg 0), (LGc, LImm 1)]] (LRet [LReg 1])],
    LowFunction
      "fixture_str_code_imm2"
      True
      [(0, LGc)]
      [LGc]
      [LowBlock 0 [] [LCall [(1, LGc)] (LSymbol "mlf.code.string") [(LGc, LReg 0), (LGc, LImm 5)]] (LRet [LReg 1])]
  ]

smallIntClients :: [LowFunction]
smallIntClients =
  let prim2Call dest p a b = R.requireCall (NP.primitiveCall dest p [a, b])
      prim1Call dest code x = LCall [(dest, LGc)] (LSymbol "mlf_prim1") [(LI64, LImm code), (LGc, x)]
      minSmallTag = (0 - 9223372036854775807) -- (-2^62 << 1) | 1
      masked name factor mask =
        LowFunction
          name
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ prim2Call 2 PMulInt (LReg 0) (LImm factor),
                prim2Call 3 PXorInt (LReg 2) (LReg 1),
                prim2Call 4 PAndInt (LReg 3) (LImm mask)
              ]
              (LRet [LReg 4])
          ]
   in [ masked "fixture_masked" 2199023256423 9223372036854775807,
        masked "fixture_masked_sparse" (0 - 913) 2199023255559,
        masked "fixture_masked_zero" minSmallTag 1,
        LowFunction
          "fixture_small_cmp_lt"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                prim2Call 3 PLtInt (LReg 2) (LImm 1),
                LCmp 4 LGc LEq (LReg 3) (LImm 6)
              ]
              (H.branch 4 1 2),
            LowBlock 1 [] [] (LRet [LImm 3]),
            LowBlock 2 [] [] (LRet [LImm 1])
          ],
        LowFunction
          "fixture_small_cmp_gt"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                prim2Call 3 PLtInt (LImm 1) (LReg 2),
                LCmp 4 LGc LEq (LReg 3) (LImm 6)
              ]
              (H.branch 4 1 2),
            LowBlock 1 [] [] (LRet [LImm 3]),
            LowBlock 2 [] [] (LRet [LImm 1])
          ],
        LowFunction
          "fixture_small_code_ops"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.code.string" [LReg 0, LReg 1],
                prim2Call 3 PAndInt (LReg 2) (LImm 255),
                prim2Call 4 POrInt (LReg 3) (LImm 513),
                prim2Call 5 PXorInt (LReg 4) (LImm 171),
                prim2Call 6 PShiftRInt (LReg 5) (LImm 3),
                prim2Call 7 PUnsignedShiftRInt (LReg 6) (LImm 5),
                prim2Call 8 PRemInt (LReg 7) (LImm 15)
              ]
              (LRet [LReg 8])
          ],
        LowFunction
          "fixture_small_lsr_k0"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                prim2Call 3 PUnsignedShiftRInt (LReg 2) (LImm 1)
              ]
              (LRet [LReg 3])
          ],
        LowFunction
          "fixture_small_lsr_k1"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                prim2Call 3 PUnsignedShiftRInt (LReg 2) (LImm 3)
              ]
              (LRet [LReg 3])
          ],
        LowFunction
          "fixture_small_lsr_k2"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                prim2Call 3 PUnsignedShiftRInt (LReg 2) (LImm 5)
              ]
              (LRet [LReg 3])
          ],
        LowFunction
          "fixture_small_lsr_k63"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                prim2Call 3 PUnsignedShiftRInt (LReg 2) (LImm 127)
              ]
              (LRet [LReg 3])
          ],
        LowFunction
          "fixture_small_asr_k0"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                prim2Call 3 PShiftRInt (LReg 2) (LImm 1)
              ]
              (LRet [LReg 3])
          ],
        LowFunction
          "fixture_small_asr_k63"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                prim2Call 3 PShiftRInt (LReg 2) (LImm 127)
              ]
              (LRet [LReg 3])
          ],
        LowFunction
          "fixture_small_rem_neg_div2"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.code.string" [LReg 0, LReg 1],
                prim2Call 3 PXorInt (LReg 2) (LImm (0 - 1)),
                prim2Call 4 PRemInt (LReg 3) (LImm 5)
              ]
              (LRet [LReg 4])
          ],
        LowFunction
          "fixture_small_rem_div_neg2"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.code.string" [LReg 0, LReg 1],
                prim2Call 3 PRemInt (LReg 2) (LImm (0 - 3))
              ]
              (LRet [LReg 3])
          ],
        LowFunction
          "fixture_small_rem_min_neg1"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                prim2Call 3 PXorInt (LReg 2) (LImm minSmallTag),
                prim2Call 4 PRemInt (LReg 3) (LImm (0 - 1))
              ]
              (LRet [LReg 4])
          ],
        LowFunction
          "fixture_small_rem_zero"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.code.string" [LReg 0, LReg 1],
                prim2Call 3 PRemInt (LReg 2) (LImm 1)
              ]
              (LRet [LReg 3])
          ],
        LowFunction
          "fixture_small_bitcounts"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                prim1Call 3 113 (LReg 2),
                prim1Call 4 114 (LReg 2),
                prim1Call 5 115 (LReg 2),
                prim2Call 6 PAddInt (LReg 3) (LReg 4),
                prim2Call 7 PAddInt (LReg 6) (LReg 5)
              ]
              (LRet [LReg 7])
          ],
        LowFunction
          "fixture_small_char_check"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 2 "mlf.compare.string" [LReg 0, LReg 1],
                prim1Call 3 98 (LReg 2)
              ]
              (LRet [LReg 3])
          ],
        LowFunction
          "fixture_small_str_code"
          True
          [(0, LGc), (1, LGc), (2, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ H.helperCall 3 "mlf.compare.string" [LReg 1, LReg 2],
                H.helperCall 4 "mlf.code.string" [LReg 0, LReg 3]
              ]
              (LRet [LReg 4])
          ],
        LowFunction
          "fixture_small_eq_same_unknown"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [prim2Call 1 PEqInt (LReg 0) (LReg 0)]
              (LRet [LReg 1])
          ],
        LowFunction
          "fixture_unbox_int64_spec"
          True
          [(0, LGc)]
          [LI64]
          [ LowBlock
              0
              []
              [LCall [(1, LI64)] (LSymbol "mlf.unbox.int64") [(LGc, LReg 0)]]
              (LRet [LReg 1])
          ]
      ]

-- Use the same registered bodies as the production emitter. Specialize
-- only the clients and keep verification on both sides of that pass.
fixtureInputs :: Either String [SM.Input]
fixtureInputs = do
  let flags = ["text", "add", "pair", "wide", "zero", "large", "one", "multi", "binary", "compact", "env", "env62", "env63"]
      clients = L.concat [L.map literal flags, [inlineClient, standardClient, batchClient, constructBatchClient, badDescArity1Client, badDescNullEnterClient, stClient, rbpGcColdFrame, rbpGcNormal], stackClients, projectionClients, environmentClients, integerClients, branchClients, unaryClients, lsrImmClients, stringCodeClients, smallIntClients]
      checked input = do
        V.verifyLow signature (SM.inputFunction input)
        Right input
      client fn = do
        V.verifyLow signature fn
        checked (NCG.specializedInput (I.specialize fn))
  helpers <- L.traverseEither (\fn -> checked (NCG.helperInput fn)) (H.helpersFor H.helperNames)
  inputs <- L.traverseEither client clients
  Right (L.append helpers inputs)

fixtureData :: Either String [Static]
fixtureData = do
  add <- S.staticPrimitive "add" PAddInt
  pair <- S.staticConstructor "pair" 29 [Pointer "text" 8, Word64 37]
  wide <- S.staticConstructor "wide" 111 (L.replicate 256 (Word64 27))
  Right
    ( L.append
        (S.staticString "text" "λ雪")
        [ add,
          pair,
          wide,
          S.staticDouble "zero" (doubleFromBits (0 - 9223372036854775807 - 1)),
          S.staticInt "large" 9223372036854775807,
          S.staticInt "one" 1,
          S.staticMultiDesc "two" 2 "fixture_sum",
          S.staticMultiDesc "bad_arity1" 1 "fixture_sum",
          Static "bad_null_enter" Local ReadOnly 8 [Word64 2, Word64 0],
          S.staticMultiClosure "multi" "fixture_identity" (Word64 0) "two",
          S.staticCurryDesc "desc2" "fixture_identity" "fixture_terminal" 2,
          S.staticClosureWithEnv "binary" "mlf.curry.step0.2" (Pointer "desc2" 0),
          S.staticCurryDesc "desc7" "fixture_identity" "fixture_terminal" 7,
          S.staticClosureWithEnv "compact" "mlf.curry.step0.compact" (Pointer "desc7" 0),
          S.staticCurryDesc "desc11" "fixture_identity" "fixture_terminal" 11,
          S.staticClosureWithEnv "env" "mlf.curry.step0.env" (Pointer "desc11" 0),
          S.staticCurryDesc "desc62" "fixture_identity" "fixture_terminal" 62,
          S.staticClosureWithEnv "env62" "mlf.curry.step0.env" (Pointer "desc62" 0),
          S.staticCurryDesc "desc63" "fixture_identity" "fixture_terminal" 63,
          S.staticClosureWithEnv "env63" "mlf.curry.step0.env" (Pointer "desc63" 0)
        ]
    )

fixtures :: Either String O.Object
fixtures = do
  dataItems <- fixtureData
  funcs <- fixtureInputs
  code <- L.foldEither emit O.emptyObject funcs
  L.foldEither (\obj item -> O.addStatic item obj) code dataItems

elfFixtures :: Either String ELF.Object
elfFixtures = do
  dataItems <- fixtureData
  funcs <- fixtureInputs
  code <- L.foldEither emitElf ELF.emptyObject funcs
  L.foldEither (\obj item -> ELF.addStatic item obj) code dataItems

x86ElfFixtures :: Either String ELF.X86_64Object
x86ElfFixtures = do
  funcs <- fixtureInputs
  let names = L.map (\input -> H.helperName (SM.inputFunction input)) funcs
  if L.not (L.elem eqString "fixture_rbp_gc_normal" names && L.elem eqString "fixture_rbp_gc_cold_frame" names)
    then Left "missing RBP GC proof fixtures in x86ElfFixtures"
    else Right ()
  dataItems <- fixtureData
  code <- L.foldEither emitX86Elf ELF.emptyX86_64Object funcs
  L.foldEither (\obj item -> ELF.addX86_64Static item obj) code dataItems

x86CoffFixtures :: Either String COFF.X86_64Object
x86CoffFixtures = do
  dataItems <- fixtureData
  funcs <- fixtureInputs
  code <- L.foldEither emitX86Coff COFF.emptyX86_64Object funcs
  L.foldEither (\obj item -> COFF.addX86_64Static item obj) code dataItems

main :: IO ()
main = do
  argc <- getArgCount
  targetArg <- if argc > 0 then getArg 0 else ioReturn ""
  if eqString targetArg "aarch64-unknown-linux-gnu"
    then case elfFixtures of
      Left message -> panic message
      Right obj -> do
        written <- ELF.writeObject "runtime.o" obj
        case written of
          Left message -> panic message
          Right () -> ioReturn ()
    else
      if eqString targetArg "x86_64-unknown-linux-gnu"
        then case x86ElfFixtures of
          Left message -> panic message
          Right obj -> do
            written <- ELF.writeX86_64Object "runtime.o" obj
            case written of
              Left message -> panic message
              Right () -> ioReturn ()
        else
          if eqString targetArg "x86_64-pc-windows-gnu"
            then case x86CoffFixtures of
              Left message -> panic message
              Right obj -> do
                written <- COFF.writeX86_64Object "runtime.o" obj
                case written of
                  Left message -> panic message
                  Right () -> ioReturn ()
            else case fixtures of
              Left message -> panic message
              Right obj -> do
                written <- O.writeObject "runtime.o" obj
                case written of
                  Left message -> panic message
                  Right () -> ioReturn ()
