-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Pipeline where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.NCG.LinearScan as LS
import qualified Bootstrap.NCG.X86_64.Alloc as Alloc
import qualified Bootstrap.NCG.X86_64.AllocDense as Dense
import qualified Bootstrap.NCG.X86_64.Encode as Encode
import qualified Bootstrap.NCG.X86_64.Fixup as F
import qualified Bootstrap.NCG.X86_64.Frame as Frame
import qualified Bootstrap.NCG.X86_64.Layout as Layout
import qualified Bootstrap.NCG.X86_64.Lower as Lower
import qualified Bootstrap.NCG.X86_64.LowerMoves as Moves
import Bootstrap.NCG.X86_64.Machine
import qualified Bootstrap.NCG.X86_64.MachineVerify as Verify
import Bootstrap.NCG.X86_64.Physical
import qualified Bootstrap.NCG.X86_64.Select as Select
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Verify as NativeVerify
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

fnSysvDual :: LowFunction
fnSysvDual =
  LowFunction
    "sysv_dual_overflow"
    True
    [(0, LI64), (1, LI64)]
    [LI64, LI64]
    [ LowBlock
        0
        []
        [ LOverflow 2 3 LAdd (LReg 0) (LReg 1),
          LUnary 4 LI64 (LZExt LI1) (LReg 3)
        ]
        (LRet [LReg 2, LReg 4])
    ]

fnPrivDual :: LowFunction
fnPrivDual =
  LowFunction
    "mlf.parts.pair"
    False
    [(0, LGc), (1, LI64)]
    [LI64, LGc]
    [ LowBlock
        0
        []
        [ LBin 2 LI64 LAdd (LReg 1) (LImm 7)
        ]
        (LRet [LReg 2, LReg 0])
    ]

-- Consume both private results, projecting the handle to its tag bit.
fnCallPrivDual :: LowFunction
fnCallPrivDual =
  LowFunction
    "call_priv_dual"
    True
    [(0, LGc), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCall [(2, LI64), (3, LGc)] (LSymbol "mlf.parts.pair") [(LGc, LReg 0), (LI64, LReg 1)],
          LUnary 4 LI64 (LBitcast LGc) (LReg 3),
          LBin 5 LI64 LAnd (LReg 4) (LImm 1),
          LBin 6 LI64 LAdd (LReg 2) (LReg 5)
        ]
        (LRet [LReg 6])
    ]

fnDivRem :: LowFunction
fnDivRem =
  LowFunction
    "div_rem_live"
    True
    [(0, LI64), (1, LI64), (2, LI64), (3, LI8), (4, LI8)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 5 LI64 LSDiv (LReg 0) (LReg 1),
          LBin 6 LI64 LSRem (LReg 0) (LReg 1),
          LBin 7 LI8 LSDiv (LReg 3) (LReg 4),
          LUnary 8 LI64 (LZExt LI8) (LReg 7),
          LBin 9 LI64 LAdd (LReg 5) (LReg 6),
          LBin 10 LI64 LAdd (LReg 9) (LReg 2),
          LBin 11 LI64 LAdd (LReg 10) (LReg 8)
        ]
        (LRet [LReg 11])
    ]

-- Dedicated LI32 signed division & remainder coverage.
fnDivRem32 :: LowFunction
fnDivRem32 =
  LowFunction
    "div_rem_i32"
    True
    [(0, LI32), (1, LI32), (2, LI32)]
    [LI32]
    [ LowBlock
        0
        []
        [ LBin 3 LI32 LSDiv (LReg 0) (LReg 1),
          LBin 4 LI32 LSRem (LReg 0) (LReg 1),
          LBin 5 LI32 LAdd (LReg 3) (LReg 4),
          LBin 6 LI32 LAdd (LReg 5) (LReg 2)
        ]
        (LRet [LReg 6])
    ]

fnShiftVar :: LowFunction
fnShiftVar =
  LowFunction
    "shift_var_live"
    True
    [(0, LI64), (1, LI64), (2, LI64), (3, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 4 LI64 LShl (LReg 0) (LReg 1),
          LBin 5 LI64 LLShr (LReg 4) (LReg 2),
          LBin 6 LI64 LAShr (LReg 5) (LReg 3),
          LBin 7 LI64 LAdd (LReg 6) (LReg 0),
          LBin 8 LI64 LAdd (LReg 7) (LReg 1)
        ]
        (LRet [LReg 8])
    ]

fnBumpBatch :: LowFunction
fnBumpBatch =
  LowFunction
    "bump_batch"
    True
    [(0, LGc), (1, LGc), (2, LI64)]
    [LGc]
    [ LowBlock
        0
        []
        []
        (LTryBump 64 5 1 2),
      LowBlock
        1
        [(3, LPtr)]
        [ LStore LI64 (LImm 41) (LReg 3) 0,
          LStore LGc (LReg 0) (LReg 3) 8,
          LStore LGc (LReg 1) (LReg 3) 16,
          LStore LI64 (LReg 2) (LReg 3) 24,
          LStore LI64 (LImm 41) (LReg 3) 32,
          LStore LGc (LReg 1) (LReg 3) 40,
          LStore LGc (LReg 0) (LReg 3) 48,
          LStore LI64 (LReg 2) (LReg 3) 56,
          LUnary 4 LGc (LBitcast LPtr) (LReg 3)
        ]
        (LRet [LReg 4]),
      LowBlock
        2
        []
        [ LCall [(5, LGc)] (LSymbol "mlf_constructor2") [(LI64, LReg 2), (LGc, LReg 0), (LGc, LReg 1)]
        ]
        (LRet [LReg 5])
    ]

-- Independent LFOEq and LFOLt boolean return functions for NaN verification.
fnFloatEq :: LowFunction
fnFloatEq =
  LowFunction
    "float_oeq"
    True
    [(0, LF64), (1, LF64)]
    [LI1]
    [ LowBlock
        0
        []
        [ LCmp 2 LF64 LFOEq (LReg 0) (LReg 1)
        ]
        (LRet [LReg 2])
    ]

fnFloatLt :: LowFunction
fnFloatLt =
  LowFunction
    "float_olt"
    True
    [(0, LF64), (1, LF64)]
    [LI1]
    [ LowBlock
        0
        []
        [ LCmp 2 LF64 LFOLt (LReg 0) (LReg 1)
        ]
        (LRet [LReg 2])
    ]

fnFloatArithSelect :: LowFunction
fnFloatArithSelect =
  LowFunction
    "float_arith_select"
    True
    [(0, LF64), (1, LF64), (2, LI64), (3, LI1)]
    [LF64]
    [ LowBlock
        0
        []
        [ LUnary 4 LF64 LSIToFP (LReg 2),
          LBin 5 LF64 LFAdd (LReg 0) (LReg 1),
          LBin 6 LF64 LFSub (LReg 5) (LReg 4),
          LBin 7 LF64 LFMul (LReg 6) (LReg 1),
          LBin 8 LF64 LFDiv (LReg 7) (LReg 0),
          LUnary 9 LF64 LFSqrt (LReg 8),
          LSelect 10 LF64 (LReg 3) (LReg 9) (LReg 1)
        ]
        (LRet [LReg 10])
    ]

-- Excess FP pressure forcing FP spills & non-commutative FP ops (uses scratchFP).
fnExcessFP :: LowFunction
fnExcessFP =
  LowFunction
    "excess_fp_pressure"
    True
    [(0, LF64), (1, LF64), (2, LF64), (3, LF64), (4, LF64), (5, LF64), (6, LF64), (7, LF64)]
    [LF64]
    [ LowBlock
        0
        []
        [ LBin 8 LF64 LFSub (LReg 0) (LReg 1),
          LBin 9 LF64 LFDiv (LReg 2) (LReg 3),
          LBin 10 LF64 LFSub (LReg 4) (LReg 5),
          LBin 11 LF64 LFDiv (LReg 6) (LReg 7),
          LBin 12 LF64 LFAdd (LReg 8) (LReg 9),
          LBin 13 LF64 LFSub (LReg 10) (LReg 11),
          LBin 14 LF64 LFAdd (LReg 12) (LReg 13),
          LBin 15 LF64 LFAdd (LReg 14) (LReg 0),
          LBin 16 LF64 LFAdd (LReg 15) (LReg 1),
          LBin 17 LF64 LFAdd (LReg 16) (LReg 2),
          LBin 18 LF64 LFAdd (LReg 17) (LReg 3),
          LBin 19 LF64 LFAdd (LReg 18) (LReg 4),
          LBin 20 LF64 LFAdd (LReg 19) (LReg 5),
          LBin 21 LF64 LFAdd (LReg 20) (LReg 6),
          LBin 22 LF64 LFAdd (LReg 21) (LReg 7)
        ]
        (LRet [LReg 22])
    ]

fnBitsSwitch :: LowFunction
fnBitsSwitch =
  LowFunction
    "bits_and_switch"
    True
    [(0, LI64), (1, LI32), (2, LI16)]
    [LI64]
    [ LowBlock
        0
        []
        [ LUnary 3 LI64 LClz (LReg 0),
          LUnary 4 LI64 LCtz (LReg 0),
          LUnary 5 LI64 LPopCount (LReg 0),
          LUnary 6 LI32 LClz (LReg 1),
          LUnary 7 LI16 LCtz (LReg 2),
          LUnary 8 LI64 (LZExt LI32) (LReg 6),
          LUnary 9 LI64 (LZExt LI16) (LReg 7),
          LBin 10 LI64 LAdd (LReg 3) (LReg 4),
          LBin 11 LI64 LAdd (LReg 10) (LReg 5),
          LBin 12 LI64 LAdd (LReg 11) (LReg 8),
          LBin 13 LI64 LAdd (LReg 12) (LReg 9)
        ]
        (LSwitch LI64 (LReg 0) [(0, LowEdge 1 [LReg 13]), (7, LowEdge 1 [LImm 42])] (LowEdge 2 [])),
      LowBlock
        1
        [(14, LI64)]
        []
        (LRet [LReg 14]),
      LowBlock
        2
        []
        []
        (LRet [LImm (0 - 1)])
    ]

-- Loop with backedge crossing Call, DivRem, and ShiftVar (RCX clobber).
fnLoopCrossings :: LowFunction
fnLoopCrossings =
  LowFunction
    "loop_crossings"
    True
    [(0, LI64), (1, LI64), (2, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        []
        (LJump (LowEdge 1 [LReg 0, LReg 1, LReg 2])),
      LowBlock
        1
        [(3, LI64), (4, LI64), (5, LI64)]
        [ LCmp 6 LI64 LEq (LReg 3) (LImm 0)
        ]
        (LBranch (LReg 6) (LowEdge 3 []) (LowEdge 2 [])),
      LowBlock
        2
        []
        [ LCall [(7, LI64)] (LSymbol "loop_helper") [(LI64, LReg 3)],
          LBin 8 LI64 LSDiv (LReg 4) (LReg 5),
          LBin 9 LI64 LShl (LReg 7) (LReg 3),
          LBin 10 LI64 LSub (LReg 3) (LImm 1),
          LBin 11 LI64 LAdd (LReg 8) (LReg 9)
        ]
        (LJump (LowEdge 1 [LReg 10, LReg 11, LReg 5])),
      LowBlock
        3
        []
        []
        (LRet [LReg 4])
    ]

-- Simultaneous GP + FP + stack-slot parallel cycles (16 GP + 8 FP exceeds both
-- banks on SysV64 & Win64 so stack slots participate in the parallel rotation).
fnMixedCycles :: LowFunction
fnMixedCycles =
  let gpCount = 16
      fpCount = 8
      buildParams i acc =
        if i < 0
          then acc
          else buildParams (i - 1) ((i, if i < gpCount then LI64 else LF64) : acc)
      params = buildParams (gpCount + fpCount - 1) []
      rotated =
        let rotGP i acc =
              if i < 0 then acc else rotGP (i - 1) (LReg (remInt (i + 1) gpCount) : acc)
            rotFP i acc =
              if i < 0 then acc else rotFP (i - 1) (LReg (gpCount + remInt (i + 1) fpCount) : acc)
         in L.append (rotGP (gpCount - 1) []) (rotFP (fpCount - 1) [])
      base = gpCount + fpCount
      b1Params = L.map (\(i, t) -> (base + i, t)) params
      sumGP i prev acc =
        if i == gpCount
          then (prev, acc)
          else
            let dst = base + base + i
             in sumGP (i + 1) dst (L.append acc [LBin dst LI64 LAdd (LReg prev) (LReg (base + i))])
      sumFP i prev acc =
        if i == fpCount
          then (prev, acc)
          else
            let dst = base + base + gpCount + i
             in sumFP (i + 1) dst (L.append acc [LBin dst LF64 LFSub (LReg prev) (LReg (base + gpCount + i))])
      (gpEnd, gpOps) = sumGP 1 base []
      (fpEnd, fpOps) = sumFP 1 (base + gpCount) []
      castId = base + base + gpCount + fpCount
      finalId = castId + 1
      body1 = L.concat [gpOps, fpOps, [LUnary castId LI64 (LBitcast LF64) (LReg fpEnd), LBin finalId LI64 LAdd (LReg gpEnd) (LReg castId)]]
   in LowFunction
        "mixed_parallel_cycles"
        True
        params
        [LI64]
        [ LowBlock 0 [] [] (LJump (LowEdge 1 rotated)),
          LowBlock 1 b1Params body1 (LRet [LReg finalId])
        ]

-- Indirect call & tail where target pointer sits in arg0 and swaps with arg1.
fnIndirectSwap :: LowFunction
fnIndirectSwap =
  LowFunction
    "indirect_target_swap"
    True
    [(0, LPtr), (1, LI64), (2, LPtr)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCall [(3, LI64)] (LReg 0) [(LI64, LReg 1), (LPtr, LReg 0)]
        ]
        (LTail (LReg 2) [(LI64, LReg 3), (LPtr, LReg 0)])
    ]

-- True tail call with stack arguments (8-arg caller -> 8-arg callee).
fnTailStackTrue :: LowFunction
fnTailStackTrue =
  LowFunction
    "tail_stack_true"
    True
    [(0, LI64), (1, LI64), (2, LI64), (3, LI64), (4, LI64), (5, LI64), (6, LI64), (7, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        []
        ( LTail
            (LSymbol "ext_eight_args")
            [ (LI64, LReg 7),
              (LI64, LReg 6),
              (LI64, LReg 5),
              (LI64, LReg 4),
              (LI64, LReg 3),
              (LI64, LReg 2),
              (LI64, LReg 1),
              (LI64, LReg 0)
            ]
        )
    ]

-- Non-tail fallback when outgoing stack args exceed incoming capacity (2 -> 8).
fnTailStackFallback :: LowFunction
fnTailStackFallback =
  LowFunction
    "tail_stack_fallback"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        []
        ( LTail
            (LSymbol "ext_eight_args")
            [ (LI64, LReg 0),
              (LI64, LReg 1),
              (LI64, LImm 2),
              (LI64, LImm 3),
              (LI64, LImm 4),
              (LI64, LImm 5),
              (LI64, LImm 6),
              (LI64, LImm 7)
            ]
        )
    ]

fnCallsAllocaSpills :: LowFunction
fnCallsAllocaSpills =
  LowFunction
    "calls_alloca_spills"
    True
    [ (0, LI64),
      (1, LI64),
      (2, LI64),
      (3, LI64),
      (4, LI64),
      (5, LI64),
      (6, LI64),
      (7, LI64),
      (8, LPtr),
      (9, LF64),
      (10, LF64)
    ]
    [LI64]
    [ LowBlock
        0
        []
        [ LAlloca 11 32 16,
          LStore LI64 (LReg 0) (LReg 11) 0,
          LStore LF64 (LReg 9) (LReg 11) 8,
          LBin 12 LI64 LAdd (LReg 0) (LReg 1),
          LBin 13 LI64 LAdd (LReg 2) (LReg 3),
          LBin 14 LI64 LAdd (LReg 4) (LReg 5),
          LBin 15 LI64 LAdd (LReg 6) (LReg 7),
          LBin 16 LF64 LFAdd (LReg 9) (LReg 10),
          LCall
            [(17, LI64)]
            (LSymbol "ext_eight_args")
            [ (LI64, LReg 12),
              (LI64, LReg 13),
              (LI64, LReg 14),
              (LI64, LReg 15),
              (LI64, LReg 0),
              (LI64, LReg 1),
              (LI64, LReg 2),
              (LI64, LReg 3)
            ],
          LCall [(18, LI64)] (LReg 8) [(LPtr, LReg 11), (LF64, LReg 16)],
          LLoad 19 LI64 (LReg 11) 0,
          LBin 20 LI64 LAdd (LReg 17) (LReg 18),
          LBin 21 LI64 LAdd (LReg 20) (LReg 19),
          LBin 22 LI64 LAdd (LReg 21) (LReg 12),
          LBin 23 LI64 LAdd (LReg 22) (LReg 13),
          LBin 24 LI64 LAdd (LReg 23) (LReg 14),
          LBin 25 LI64 LAdd (LReg 24) (LReg 15)
        ]
        (LRet [LReg 25])
    ]

fnDeferredSingle :: LowFunction
fnDeferredSingle =
  LowFunction
    "deferred_single_call"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCmp 2 LI64 LEq (LReg 0) (LImm 0)
        ]
        (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock
        1
        []
        []
        (LRet [LReg 1]),
      LowBlock
        2
        []
        [ LCall [(3, LI64)] (LSymbol "cold_helper") [(LI64, LReg 0)],
          LBin 4 LI64 LAdd (LReg 3) (LReg 1)
        ]
        (LRet [LReg 4])
    ]

fnSelfTail :: LowFunction
fnSelfTail =
  LowFunction
    "self_tail_loop"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCmp 2 LI64 LEq (LReg 0) (LImm 0)
        ]
        (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock
        1
        []
        []
        (LRet [LReg 1]),
      LowBlock
        2
        []
        [ LBin 3 LI64 LSub (LReg 0) (LImm 1),
          LBin 4 LI64 LAdd (LReg 1) (LReg 0)
        ]
        (LTail (LSymbol "self_tail_loop") [(LI64, LReg 3), (LI64, LReg 4)])
    ]

-- Expected AllocDense fallback case (sparse virtual id 1000000).
fnSparseFallback :: LowFunction
fnSparseFallback =
  LowFunction
    "sparse_id_fallback"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 1000000 LI64 LAdd (LReg 0) (LReg 1)
        ]
        (LRet [LReg 1000000])
    ]

-- Scale stress 1: 200-arm LSwitch (exercises strict tail-recursive selectCases).
fnBigSwitch200 :: LowFunction
fnBigSwitch200 =
  let buildArms i acc =
        if i < 0
          then acc
          else buildArms (i - 1) ((i, LowEdge 1 [LImm (i * 3)]) : acc)
      arms = buildArms 199 []
   in LowFunction
        "big_switch_200"
        True
        [(0, LI64)]
        [LI64]
        [ LowBlock 0 [] [] (LSwitch LI64 (LReg 0) arms (LowEdge 2 [])),
          LowBlock 1 [(1, LI64)] [] (LRet [LReg 1]),
          LowBlock 2 [] [] (LRet [LImm (0 - 1)])
        ]

-- Scale stress 2: 500-block straight-line single-successor CFG (must hit AllocDense).
fnLongChain500 :: LowFunction
fnLongChain500 =
  let build i acc =
        if i < 0
          then acc
          else
            let nextBlock =
                  if i == 499
                    then LowBlock i [] [LBin (i + 1) LI64 LAdd (LReg i) (LImm 1)] (LRet [LReg (i + 1)])
                    else LowBlock i [] [LBin (i + 1) LI64 LAdd (LReg i) (LImm 1)] (LJump (LowEdge (i + 1) []))
             in build (i - 1) (nextBlock : acc)
   in LowFunction "long_chain_500" True [(0, LI64)] [LI64] (build 499 [])

-- Scale stress 3: 24-param call (non-tail so both receiveParams & sendArgs run).
fnManyArgs24 :: LowFunction
fnManyArgs24 =
  let buildParams i acc =
        if i < 0 then acc else buildParams (i - 1) ((i, if remInt i 5 == 0 then LF64 else LI64) : acc)
      params = buildParams 23 []
      args = L.map (\(v, t) -> (t, LReg v)) params
   in LowFunction
        "many_args_24"
        True
        params
        [LI64]
        [ LowBlock
            0
            []
            [ LCall [(24, LI64)] (LSymbol "ext_24_args") args,
              LBin 25 LI64 LAdd (LReg 24) (LImm 1)
            ]
            (LRet [LReg 25])
        ]

-- Scale stress 4: 64 params all starting at pos 0 (exercises IntMap-backed
-- AllocDense.group/collect without non-tail sortBy/splitAt).
fnManyParams64 :: LowFunction
fnManyParams64 =
  let build i acc = if i < 0 then acc else build (i - 1) ((i, LI64) : acc)
   in LowFunction "many_params_64" True (build 63 []) [LI64] [LowBlock 0 [] [] (LRet [LReg 0])]

-- Scale stress 5: 16-param self-tail cyclic left-shift (exercises strict
-- LowerMoves.schedule with spilled stack-slot cycle).
fnSelfTailRotate16 :: LowFunction
fnSelfTailRotate16 =
  let n = 16
      buildParams i acc = if i < 0 then acc else buildParams (i - 1) ((i, LI64) : acc)
      buildRot i acc = if i < 0 then acc else buildRot (i - 1) ((LI64, LReg (remInt (i + 1) n)) : acc)
   in LowFunction
        "self_tail_rotate_16"
        True
        (buildParams (n - 1) [])
        [LI64]
        [ LowBlock 0 [] [LCmp 16 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 16) (LowEdge 1 []) (LowEdge 2 [])),
          LowBlock 1 [] [] (LRet [LReg 1]),
          LowBlock 2 [] [] (LTail (LSymbol "self_tail_rotate_16") (buildRot (n - 1) []))
        ]

-- Scale stress 6: 16 distinct backedges targeting the same loop header
-- (exercises strict max tracking in AllocDense.finishLoops).
fnMultiBackedge :: LowFunction
fnMultiBackedge =
  let n = 16
      chain i acc =
        if i < 1
          then acc
          else
            let back = LowBlock (100 + i) [] [] (LJump (LowEdge 0 []))
                nextTarget = if i == n then 200 else i + 1
                cid = 2 + i
                branch = LowBlock i [] [LCmp cid LI64 LEq (LReg 0) (LImm i)] (LBranch (LReg cid) (LowEdge (100 + i) []) (LowEdge nextTarget []))
             in chain (i - 1) (branch : back : acc)
      entry = LowBlock 0 [] [LCmp 2 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 2) (LowEdge 200 []) (LowEdge 1 []))
      exit = LowBlock 200 [] [] (LRet [LReg 1])
   in LowFunction "multi_backedge_header" True [(0, LI64), (1, LI64)] [LI64] (entry : L.append (chain n []) [exit])

-- Scale stress 7: 32 params with sparse id forcing Alloc.hs fallback
-- (exercises strict Alloc.preferParamBindings / preferArgs).
fnSparseManyParams :: LowFunction
fnSparseManyParams =
  let build i acc = if i < 0 then acc else build (i - 1) ((i, if remInt i 4 == 0 then LF64 else LI64) : acc)
   in LowFunction
        "sparse_many_params"
        True
        (build 31 [])
        [LI64]
        [ LowBlock 0 [] [LBin 1000000 LI64 LAdd (LReg 1) (LReg 2)] (LRet [LReg 1000000])
        ]

-- Win64 stack probe boundary tests:
--   4088: < 4096 -> sub rsp, 4088 (no ___chkstk_ms probe)
--   4096: non-leaf k=1 (push rbp), area=32 + alloca 4064 = 4096 -> probe 4096
--   8200: leaf k=0, alloca 8200 -> probe 8200
--   16392: leaf k=0, alloca 16392 -> probe 16392
fnWin64Frame4088 :: LowFunction
fnWin64Frame4088 =
  LowFunction
    "win64_frame_4088"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LAlloca 1 4088 8,
          LStore LI64 (LReg 0) (LReg 1) 0,
          LStore LI64 (LReg 0) (LReg 1) 4080,
          LLoad 2 LI64 (LReg 1) 4080
        ]
        (LRet [LReg 2])
    ]

fnWin64Frame4096 :: LowFunction
fnWin64Frame4096 =
  LowFunction
    "win64_frame_4096"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCall [(3, LI64)] (LSymbol "ext_leaf") [(LI64, LReg 0)],
          LAlloca 1 4064 8,
          LStore LI64 (LReg 3) (LReg 1) 0,
          LStore LI64 (LReg 3) (LReg 1) 4056,
          LLoad 2 LI64 (LReg 1) 4056
        ]
        (LRet [LReg 2])
    ]

fnWin64Frame8200 :: LowFunction
fnWin64Frame8200 =
  LowFunction
    "win64_frame_8200"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LAlloca 1 8200 8,
          LStore LI64 (LReg 0) (LReg 1) 0,
          LStore LI64 (LReg 0) (LReg 1) 8192,
          LLoad 2 LI64 (LReg 1) 8192
        ]
        (LRet [LReg 2])
    ]

fnWin64Frame16392 :: LowFunction
fnWin64Frame16392 =
  LowFunction
    "win64_frame_16392"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LAlloca 1 16392 8,
          LStore LI64 (LReg 0) (LReg 1) 0,
          LStore LI64 (LReg 0) (LReg 1) 16384,
          LLoad 2 LI64 (LReg 1) 16384
        ]
        (LRet [LReg 2])
    ]

isLeft :: forall a b. Either a b -> Bool
isLeft x = case x of
  Left _ -> True
  Right _ -> False

sameSet :: IntSet -> IntSet -> Bool
sameSet a b = IS.size a == IS.size b && IS.isSubsetOf a b

sameCrossings :: Alloc.Crossings -> Alloc.Crossings -> Bool
sameCrossings (Alloc.Crossings c1 d1 r1) (Alloc.Crossings c2 d2 r2) =
  sameSet c1 c2 && sameSet d1 d2 && sameSet r1 r2

sameInterval :: Alloc.Interval -> Alloc.Interval -> Bool
sameInterval (Alloc.Interval s1 e1 f1 u1 _) (Alloc.Interval s2 e2 f2 u2 _) =
  s1 == s2 && e1 == e2 && f1 == f2 && u1 == u2

sameIntervals :: Alloc.Registers Alloc.Interval -> Alloc.Registers Alloc.Interval -> Bool
sameIntervals r1 r2 =
  let count1 = Alloc.foldRegs (\n _ _ -> n + 1) 0 r1
      count2 = Alloc.foldRegs (\n _ _ -> n + 1) 0 r2
      match ok v iv =
        ok
          && case Alloc.lookupReg v r2 of
            Nothing -> False
            Just iv2 -> sameInterval iv iv2
   in count1 == count2 && Alloc.foldRegs match True r1

-- Full equivalence audit between general Alloc and AllocDense:
-- checks hit/fallback expectation, full interval equality (start, end, fp,
-- useCount), all 3 Crossings, and independent Verify.verifyAllocation on BOTH.
checkDenseParity :: CallingConv -> Verify.ReturnPolicy -> Bool -> LowFunction -> Either String ()
checkDenseParity cc policy expectDense fn = case Select.selectFunction fn of
  Left err -> Left err
  Right mfn -> case Verify.verifyAnalysis cc policy mfn of
    Left err -> Left err
    Right (Alloc.Analysis rGen@(Alloc.Ranges ivGen cGen) _ _ _ _) ->
      let allocGen = Alloc.allocateRanges cc rGen
       in case Verify.verifyAllocation cc rGen allocGen of
            Left err -> Left ("general allocation invalid: " ++ err)
            Right () -> case Dense.prepare cc policy mfn of
              Nothing ->
                if expectDense
                  then Left "expected AllocDense hit, but got fallback"
                  else Right ()
              Just (Dense.Dense rDense@(Alloc.Ranges ivDense cDense) sortedDense _) ->
                if L.not expectDense
                  then Left "expected AllocDense fallback, but got hit"
                  else
                    if L.not (sameCrossings cGen cDense)
                      then Left "AllocDense and general Alloc disagree on Crossings"
                      else
                        if L.not (sameIntervals ivGen ivDense)
                          then Left "AllocDense and general Alloc disagree on intervals"
                          else
                            let allocDense = Alloc.allocateOrdered cc sortedDense cDense
                             in Verify.verifyOrdered cc 0 sortedDense cDense allocDense

-- Recover the ABI register masks from the physical register numbers, then
-- force overlapping intervals up to and past the volatile-bank boundary.
checkVolatileAllocation :: CallingConv -> Bool
checkVolatileAllocation cc =
  let (volatile, saved, fpCount) = case cc of
        ABISysV64 -> ([0, 1, 2, 6, 7, 8, 9], [3, 5, 12, 13, 14, 15], 15)
        ABIWin64 -> ([0, 1, 2, 8, 9], [3, 6, 7, 12, 13, 14, 15], 5)
      mask = L.foldlStrict (\acc n -> orInt acc (Alloc.bit n)) 0
      pressure fp fixed count expected =
        let ids = L.range 0 (count - 1)
            live = IS.fromList ids
            clobbered = if fixed then live else IS.empty
            crossings = Alloc.Crossings live clobbered clobbered
            item v = Alloc.Entry v (Alloc.Interval v 32 fp 1 0)
            ordered = Alloc.Ordered 0 count (L.map item ids)
         in case Alloc.tryVolatile cc ordered crossings of
              Nothing -> L.not expected
              Just alloc@(Alloc.Allocation _ 0 0 0) ->
                expected
                  && L.not (isLeft (Verify.verifyOrdered cc 0 ordered (Alloc.Crossings IS.empty clobbered clobbered) alloc))
              Just _ -> False
      boundary fp fixed n = pressure fp fixed n True && pressure fp fixed (n + 1) False
   in (Alloc.general cc == mask (L.append volatile saved))
        && (Alloc.preserved cc == mask saved)
        && (Alloc.simd cc == mask (L.range 0 (fpCount - 1)))
        && boundary False False (L.length volatile)
        && boundary False True (L.length volatile - 3)
        && boundary True True fpCount

-- Comprehensive negative & boundary contract tests for MachineVerify.
checkVerifyContracts :: Bool
checkVerifyContracts =
  let noPriv _ = Nothing
      isPair name =
        if eqString name "mlf.parts.pair"
          then Just [LI64, LGc]
          else Nothing
      -- 1. P1-1 & P2-1: Production StrictReturns rejects public dual-return on BOTH ABIs,
      -- undeclared private dual-return definitions, invalid private dual shapes (e.g. LF64),
      -- and dual-return calls/tails whose return types disagree with the unit declaration.
      strictRejectsPublicDual =
        isLeft (Lower.lowerFunction ABISysV64 noPriv fnSysvDual)
          && isLeft (Lower.lowerFunction ABIWin64 noPriv fnSysvDual)
      -- Opt-in accepts SysV64 public dual-return, still rejects Win64 public dual-return.
      optInPublicDual =
        L.not (isLeft (Lower.lowerFunctionOptInPair ABISysV64 fnSysvDual))
          && isLeft (Lower.lowerFunctionOptInPair ABIWin64 fnSysvDual)
      -- Indirect dual-return Call & Tail rejected under BOTH modes and BOTH ABIs.
      fnIndDualCall =
        LowFunction
          "bad_ind_dual_call"
          True
          [(0, LPtr)]
          [LI64]
          [ LowBlock 0 [] [LCall [(1, LI64), (2, LI64)] (LReg 0) []] (LRet [LReg 2])
          ]
      fnIndDualTail =
        LowFunction
          "bad_ind_dual_tail"
          False
          [(0, LPtr)]
          [LI64, LI64]
          [ LowBlock 0 [] [] (LTail (LReg 0) [])
          ]
      fnUnverifiedDualCall =
        LowFunction
          "bad_ext_dual_call"
          True
          [(0, LGc), (1, LI64)]
          [LI64]
          [ LowBlock 0 [] [LCall [(2, LI64), (3, LGc)] (LSymbol "unknown_ext") [(LGc, LReg 0), (LI64, LReg 1)]] (LRet [LReg 2])
          ]
      -- P2-1 / #702 Stage 3B signature contract cases:
      -- (a) private dual-return definition not declared in unit table
      -- (b) all 9 symmetric {LGc, LI64, LF64} x {LGc, LI64, LF64} private shapes accepted
      --     (definitions, direct calls, and direct tails) on both SysV64 and Win64
      -- (c) non-whitelisted private dual shapes ([LPtr, LGc], [LGc, LPtr], [LI32, LF64], [LF64, LI8]) rejected
      -- (d) public dual-return FP ([LF64, LF64]) rejected under StrictReturns on both ABIs
      --     and under OptInPublicPair on Win64; indirect dual-return FP call/tail rejected everywhere
      -- (e) definition/call/tail shape disagreeing with unit declaration rejected
      nineShapes =
        [ ("mlf.parts.gg", [LGc, LGc]),
          ("mlf.parts.ig", [LI64, LGc]),
          ("mlf.parts.gi", [LGc, LI64]),
          ("mlf.parts.ii", [LI64, LI64]),
          ("mlf.parts.gf", [LGc, LF64]),
          ("mlf.parts.fg", [LF64, LGc]),
          ("mlf.parts.if", [LI64, LF64]),
          ("mlf.parts.fi", [LF64, LI64]),
          ("mlf.parts.ff", [LF64, LF64])
        ]
      lookupNine name = case L.lookup eqString name nineShapes of
        Just ts -> Just ts
        Nothing -> isPair name
      mkPrivDef nm t0 t1 =
        LowFunction nm False [(0, t0), (1, t1)] [t0, t1] [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
      mkPrivCall nm t0 t1 =
        LowFunction
          (nm ++ "_call")
          True
          [(0, t0), (1, t1)]
          [t0]
          [LowBlock 0 [] [LCall [(2, t0), (3, t1)] (LSymbol nm) [(t0, LReg 0), (t1, LReg 1)]] (LRet [LReg 2])]
      mkPrivTail nm t0 t1 =
        LowFunction
          (nm ++ "_tail")
          False
          [(0, t0), (1, t1)]
          [t0, t1]
          [LowBlock 0 [] [] (LTail (LSymbol nm) [(t0, LReg 0), (t1, LReg 1)])]
      tailDecl nm ts sym =
        if eqString sym (nm ++ "_tail")
          then Just ts
          else lookupNine sym
      shapePasses cc (nm, ts) = case ts of
        [t0, t1] ->
          let decls = tailDecl nm ts
           in L.not (isLeft (Lower.lowerFunction cc decls (mkPrivDef nm t0 t1)))
                && L.not (isLeft (Lower.lowerFunction cc decls (mkPrivCall nm t0 t1)))
                && L.not (isLeft (Lower.lowerFunction cc decls (mkPrivTail nm t0 t1)))
        _ -> False
      allNineAccepted =
        L.all (shapePasses ABISysV64) nineShapes
          && L.all (shapePasses ABIWin64) nineShapes
      fnBadPrivPtrDef = mkPrivDef "mlf.parts.bad_ptr" LPtr LGc
      fnBadPrivPtr2Def = mkPrivDef "mlf.parts.bad_ptr2" LGc LPtr
      fnBadPrivI32Def = mkPrivDef "mlf.parts.bad_i32" LI32 LF64
      fnBadPrivI8Def = mkPrivDef "mlf.parts.bad_i8" LF64 LI8
      badShapeDecls name =
        if eqString name "mlf.parts.bad_ptr"
          then Just [LPtr, LGc]
          else
            if eqString name "mlf.parts.bad_ptr2"
              then Just [LGc, LPtr]
              else
                if eqString name "mlf.parts.bad_i32"
                  then Just [LI32, LF64]
                  else
                    if eqString name "mlf.parts.bad_i8"
                      then Just [LF64, LI8]
                      else isPair name
      fnPubDualFP =
        LowFunction "pub_dual_fp" True [(0, LF64), (1, LF64)] [LF64, LF64] [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
      fnIndDualCallFP =
        LowFunction
          "bad_ind_dual_fp_call"
          True
          [(0, LPtr)]
          [LF64]
          [LowBlock 0 [] [LCall [(1, LF64), (2, LF64)] (LReg 0) []] (LRet [LReg 2])]
      fnIndDualTailFP =
        LowFunction
          "bad_ind_dual_fp_tail"
          False
          [(0, LPtr)]
          [LF64, LF64]
          [LowBlock 0 [] [] (LTail (LReg 0) [])]
      fnBadPrivMismatchDef =
        LowFunction
          "mlf.parts.pair"
          False
          [(0, LGc), (1, LGc)]
          [LGc, LGc]
          [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
      fnBadCallSig =
        LowFunction
          "bad_call_sig"
          True
          [(0, LGc), (1, LI64)]
          [LI64]
          [ LowBlock 0 [] [LCall [(2, LI64), (3, LF64)] (LSymbol "mlf.parts.pair") [(LGc, LReg 0), (LI64, LReg 1)]] (LRet [LReg 2])
          ]
      fnBadTailSig =
        LowFunction
          "mlf.parts.other"
          False
          [(0, LGc), (1, LI64)]
          [LGc, LGc]
          [LowBlock 0 [] [] (LTail (LSymbol "mlf.parts.pair") [(LGc, LReg 0), (LI64, LReg 1)])]
      bothDecls name =
        if eqString name "mlf.parts.other"
          then Just [LGc, LGc]
          else isPair name
      dualCallGuards =
        allNineAccepted
          && isLeft (Lower.lowerFunction ABISysV64 isPair fnIndDualCall)
          && isLeft (Lower.lowerFunction ABIWin64 isPair fnIndDualCall)
          && isLeft (Lower.lowerFunctionOptInPair ABISysV64 fnIndDualCall)
          && isLeft (Lower.lowerFunctionOptInPair ABIWin64 fnIndDualCall)
          && isLeft (Lower.lowerFunction ABISysV64 isPair fnIndDualTail)
          && isLeft (Lower.lowerFunction ABIWin64 isPair fnIndDualTail)
          && isLeft (Lower.lowerFunctionOptInPair ABISysV64 fnIndDualTail)
          && isLeft (Lower.lowerFunctionOptInPair ABIWin64 fnIndDualTail)
          && isLeft (Lower.lowerFunction ABISysV64 lookupNine fnIndDualCallFP)
          && isLeft (Lower.lowerFunction ABIWin64 lookupNine fnIndDualCallFP)
          && isLeft (Lower.lowerFunctionOptInPair ABISysV64 fnIndDualCallFP)
          && isLeft (Lower.lowerFunctionOptInPair ABIWin64 fnIndDualCallFP)
          && isLeft (Lower.lowerFunction ABISysV64 lookupNine fnIndDualTailFP)
          && isLeft (Lower.lowerFunction ABIWin64 lookupNine fnIndDualTailFP)
          && isLeft (Lower.lowerFunction ABISysV64 lookupNine fnPubDualFP)
          && isLeft (Lower.lowerFunction ABIWin64 lookupNine fnPubDualFP)
          && isLeft (Lower.lowerFunctionOptInPair ABIWin64 fnPubDualFP)
          && isLeft (Lower.lowerFunction ABISysV64 isPair fnUnverifiedDualCall)
          && isLeft (Lower.lowerFunction ABIWin64 isPair fnUnverifiedDualCall)
          && isLeft (Lower.lowerFunction ABISysV64 noPriv fnPrivDual)
          && isLeft (Lower.lowerFunction ABIWin64 noPriv fnPrivDual)
          && isLeft (Lower.lowerFunction ABISysV64 noPriv (mkPrivDef "mlf.parts.ff" LF64 LF64))
          && isLeft (Lower.lowerFunction ABIWin64 noPriv (mkPrivDef "mlf.parts.ff" LF64 LF64))
          && isLeft (Lower.lowerFunction ABISysV64 badShapeDecls fnBadPrivPtrDef)
          && isLeft (Lower.lowerFunction ABIWin64 badShapeDecls fnBadPrivPtrDef)
          && isLeft (Lower.lowerFunction ABISysV64 badShapeDecls fnBadPrivPtr2Def)
          && isLeft (Lower.lowerFunction ABIWin64 badShapeDecls fnBadPrivPtr2Def)
          && isLeft (Lower.lowerFunction ABISysV64 badShapeDecls fnBadPrivI32Def)
          && isLeft (Lower.lowerFunction ABIWin64 badShapeDecls fnBadPrivI32Def)
          && isLeft (Lower.lowerFunction ABISysV64 badShapeDecls fnBadPrivI8Def)
          && isLeft (Lower.lowerFunction ABIWin64 badShapeDecls fnBadPrivI8Def)
          && isLeft (Lower.lowerFunction ABISysV64 isPair fnBadPrivMismatchDef)
          && isLeft (Lower.lowerFunction ABIWin64 isPair fnBadPrivMismatchDef)
          && isLeft (Lower.lowerFunction ABISysV64 isPair fnBadCallSig)
          && isLeft (Lower.lowerFunction ABIWin64 isPair fnBadCallSig)
          && isLeft (Lower.lowerFunction ABISysV64 bothDecls fnBadTailSig)
          && isLeft (Lower.lowerFunction ABIWin64 bothDecls fnBadTailSig)
          && L.not (isLeft (Lower.lowerFunction ABISysV64 isPair fnPrivDual))
          && L.not (isLeft (Lower.lowerFunction ABIWin64 isPair fnPrivDual))
          && L.not (isLeft (Lower.lowerFunction ABISysV64 isPair fnCallPrivDual))
          && L.not (isLeft (Lower.lowerFunction ABIWin64 isPair fnCallPrivDual))
      -- 2. 3-return function rejected everywhere.
      fnThreeRet = LowFunction "bad3" False [(0, LI64)] [LI64, LI64, LI64] [LowBlock 0 [] [] (LRet [LReg 0, LReg 0, LReg 0])]
      threeRejected =
        isLeft (Lower.lowerFunction ABISysV64 noPriv fnThreeRet)
          && isLeft (Lower.lowerFunction ABIWin64 noPriv fnThreeRet)
          && isLeft (Lower.lowerFunctionOptInPair ABISysV64 fnThreeRet)
      -- 3. Win64 ___chkstk_ms stack probe boundary checks:
      --    4088 emits no probe; 4096/8200/16392 emit mov rax, N; call ___chkstk_ms; sub rsp, N.
      hasProbe n insts = case insts of
        XMovImm32 (R 0) a : XCallSym sym : XSubI (R 4) b : _ ->
          a == n && b == n && eqString sym "___chkstk_ms"
        _ : rest -> hasProbe n rest
        [] -> False
      hasAnyChkstk =
        L.any
          ( \i -> case i of
              XCallSym sym -> eqString sym "___chkstk_ms"
              _ -> False
          )
      checkProbe fn expected = case Lower.lowerFunction ABIWin64 noPriv fn of
        Left _ -> False
        Right insts -> case expected of
          Nothing -> L.not (hasAnyChkstk insts)
          Just n -> hasProbe n insts
      win64FrameChecks =
        checkProbe fnWin64Frame4088 Nothing
          && checkProbe fnWin64Frame4096 (Just 4096)
          && checkProbe fnWin64Frame8200 (Just 8200)
          && checkProbe fnWin64Frame16392 (Just 16392)
          && case Lower.lowerFunction ABISysV64 noPriv fnWin64Frame8200 of
            Left _ -> False
            Right insts -> L.not (hasAnyChkstk insts)
      -- 4. Allocation clobber & scratch isolation checks.
      iv = Alloc.Interval 0 10 False 2 0
      rangesDiv = Alloc.Ranges (Alloc.Sparse (IM.fromList [(0, iv)])) (Alloc.Crossings IS.empty (IS.fromList [0]) IS.empty)
      rangesRcx = Alloc.Ranges (Alloc.Sparse (IM.fromList [(0, iv)])) (Alloc.Crossings IS.empty IS.empty (IS.fromList [0]))
      rangesCall = Alloc.Ranges (Alloc.Sparse (IM.fromList [(0, iv)])) (Alloc.Crossings (IS.fromList [0]) IS.empty IS.empty)
      rangesPlain = Alloc.Ranges (Alloc.Sparse (IM.fromList [(0, iv)])) Alloc.emptyCrossings
      rangesFP = Alloc.Ranges (Alloc.Sparse (IM.fromList [(0, Alloc.Interval 0 10 True 2 0)])) Alloc.emptyCrossings
      allocGP r saved = Alloc.Allocation (Alloc.Sparse (IM.fromList [(0, Alloc.GP r)])) 0 saved 0
      allocFP r = Alloc.Allocation (Alloc.Sparse (IM.fromList [(0, Alloc.FP r)])) 0 0 0
      clobberChecks =
        L.all
          isLeft
          [ Verify.verifyAllocation ABISysV64 rangesDiv (allocGP 0 0),
            Verify.verifyAllocation ABISysV64 rangesDiv (allocGP 2 0),
            Verify.verifyAllocation ABISysV64 rangesRcx (allocGP 1 0),
            Verify.verifyAllocation ABISysV64 rangesPlain (allocGP 4 0),
            Verify.verifyAllocation ABISysV64 rangesPlain (allocGP 5 0),
            Verify.verifyAllocation ABISysV64 rangesPlain (allocGP 10 0),
            Verify.verifyAllocation ABISysV64 rangesPlain (allocGP 11 0),
            Verify.verifyAllocation ABIWin64 rangesPlain (allocGP 5 0),
            Verify.verifyAllocation ABIWin64 rangesPlain (allocGP 5 (Alloc.bit 5)),
            Verify.verifyAllocation ABISysV64 rangesFP (allocFP 15),
            Verify.verifyAllocation ABIWin64 rangesFP (allocFP 5),
            Verify.verifyAllocation ABIWin64 rangesFP (allocFP 6),
            Verify.verifyAllocation ABIWin64 rangesFP (allocFP 15)
          ]
          && L.not (isLeft (Verify.verifyAllocation ABISysV64 rangesPlain (allocGP 5 (Alloc.bit 5))))
          && L.not (isLeft (Verify.verifyAllocation ABISysV64 rangesCall (allocGP 5 (Alloc.bit 5))))
      -- PR-B3d-1 P1-1 / P1-2: emitted-instruction saved-register audits (defeats
      -- equal-depth sub rsp, 8 leak, early pop + clobber, unsaved/deferred non-volatile
      -- GP writes, and stuffing RBP/callee-saved into transient frames).
      -- A valid long block must leave the entry depth and saved mask intact.
      -- On failure, stop before the next instruction and preserve the first
      -- diagnostic when the same instruction violates two rules.
      stackStream cc =
        let start = XPush rbx : XLabel 0 : L.replicate 32768 (XMov rax rdi)
            check end = Verify.verifyStackSaved cc (Alloc.bit 3) False (L.append start (XJcc CE 0 : XPop rbx : end))
         in case check [XRet] of
              Left _ -> False
              Right () -> case check (XMov rbx rax : panic "forced code after a failed stack audit") of
                Right _ -> False
                Left msg -> eqString msg "unexpected instruction after callee-saved register pop in epilogue"
      savedAuditChecks =
        L.all
          isLeft
          [ Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False [XSubI rsp 8, XAddI rsp 8, XRet],
            Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False [XSubI rsp 8, XAddI rsp 8, XJmpSym "foo"],
            Verify.verifyStackSaved ABISysV64 (Alloc.bit 3 + Alloc.bit 5) False [XPush rbx, XPush rbp, XPop rbx, XPop rbp, XRet],
            Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False [XPush rbp, XPush rbp, XPop rbp, XPop rbp, XRet],
            Verify.verifyStackSaved ABISysV64 0 False [XPush rbp, XPop rbp, XRet],
            Verify.verifyStackSaved ABISysV64 0 True [XLabel 0, XPush rbp, XCallSym "foo", XPop rbp, XRet],
            Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False [XPush rbp, XLabel 0, XPop rbp, XSubI rsp 8, XMov rbp rax, XCallSym "foo", XAddI rsp 8, XRet],
            Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False [XPush rbp, XLabel 0, XPop rbp, XSubI rsp 8, XAddI rsp 8, XRet],
            Verify.verifyStackSaved ABISysV64 (Alloc.bit 3 + Alloc.bit 5) False [XPush rbx, XPush rbp, XLabel 0, XPop rbp, XJmp 0],
            Verify.verifyStackSaved ABISysV64 0 False [XMov rbp rax, XRet],
            Verify.verifyStackSaved ABISysV64 0 False [XMov (E 5) (E 0), XRet],
            Verify.verifyStackSaved ABISysV64 0 False [XSetCC CE (E 5), XRet],
            Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False [XPush rbp, XMov rbx rax, XPop rbp, XRet],
            Verify.verifyStackSaved ABIWin64 0 False [XMov rbp rsp, XRet],
            Verify.verifyStackSaved ABISysV64 0 True [XLabel 0, XMov rbp rax, XRet],
            Verify.verifyStackSaved ABISysV64 0 True [XLabel 0, XSetCC CE (E 5), XRet],
            Verify.verifyStackSaved ABISysV64 0 True [XLabel 0, XMov rbx rax, XRet],
            Verify.verifyStack ABIWin64 [XSubRM rsp r10 16, XRet],
            Verify.verifyStack ABISysV64 [XSubRM rsp r10 16, XRet]
          ]
          && L.all
            isLeft
            [ Frame.transientSavedMask ABISysV64 [] (Frame.transientFrame ABISysV64 0 (Alloc.bit 5)),
              Frame.transientSavedMask ABISysV64 [] (Frame.transientFrame ABISysV64 0 (Alloc.bit 3)),
              Frame.transientSavedMask ABISysV64 [] (Frame.Frame ABISysV64 [] 8 0 IM.empty 0 True Alloc.emptyFP)
            ]
          && L.not (isLeft (Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False [XPush rbp, XPop rbp, XRet]))
          && stackStream ABISysV64
          && stackStream ABIWin64
          && L.not (isLeft (Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False [XPush rbp, XSubI rsp 16, XLabel 0, XMov rbp rdi, XTest rbp rbp, XJcc CE 1, XCallSym "foo", XSubI rbp 1, XJmp 0, XLabel 1, XMov rax rbp, XAddI rsp 16, XPop rbp, XRet]))
          && L.not (isLeft (Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False [XPush rbp, XSubI rsp 16, XLabel 0, XTest rdi rdi, XJcc CNE 2, XAddI rsp 16, XPop rbp, XJmpSym "tail_fn", XLabel 2, XMov rbp rdi, XCallSym "foo", XJmp 0]))
          && L.not (isLeft (Verify.verifyStackSaved ABISysV64 0 True [XLabel 0, XPush rax, XCallSym "foo", XPop rax, XRet]))
          && L.not (isLeft (Verify.verifyStackSaved ABISysV64 0 True [XLabel 0, XPush rax, XCallSym "foo", XPop rax, XAdd rax rdi, XRet]))
          && L.not (isLeft (Verify.verifyStack ABISysV64 [XCmpRM r11 r10 8, XOrMR r10 0 r11, XRet]))
      -- PR-B3d-1 P1-3: StoreImm selection boundaries and MachineVerify/AllocDense rejection.
      hasStoreImm fn = case Select.selectFunction fn of
        Right (MachineFunction _ _ _ _ blocks) ->
          L.any (\(MachineBlock _ body _) -> L.any (\i -> case i of StoreImm _ _ _ _ -> True; _ -> False) body) blocks
        Left _ -> False
      hasConstantAndStore fn = case Select.selectFunction fn of
        Right (MachineFunction _ _ _ _ blocks) ->
          L.any
            ( \(MachineBlock _ body _) ->
                L.any (\i -> case i of Constant _ _ -> True; _ -> False) body
                  && L.any (\i -> case i of Store _ _ _ _ -> True; _ -> False) body
            )
            blocks
        Left _ -> False
      mkStoreImmTest nm ty val off =
        LowFunction nm True [(0, LPtr)] [LI64] [LowBlock 0 [] [LStore ty val (LReg 0) off] (LRet [LImm 0])]
      badStoreImmFn =
        MachineFunction
          "bad_store_imm"
          True
          [(0, LPtr)]
          [LI64]
          [MachineBlock 0 [StoreImm 64 (VInt 0) 0 2147483648, Return [(LI64, Literal 0)]] []]
      storeImmChecks =
        hasStoreImm (mkStoreImmTest "si_ok" LI64 (LImm (0 - 2147483648)) 0)
          && hasStoreImm (mkStoreImmTest "si_i1" LI1 (LImm 3) 0)
          && hasStoreImm (mkStoreImmTest "si_f0" LF64 (LBits 0) 0)
          && hasConstantAndStore (mkStoreImmTest "si_hi" LI64 (LImm 2147483648) 0)
          && hasConstantAndStore (mkStoreImmTest "si_u32" LI64 (LImm 4294967295) 0)
          && hasConstantAndStore (mkStoreImmTest "si_neg0" LF64 (LBits (0 - 9223372036854775807 - 1)) 0)
          && hasConstantAndStore (mkStoreImmTest "si_nan" LF64 (LBits 9221120237041090560) 0)
          && isLeft (Verify.verifyMachine ABISysV64 (Verify.StrictReturns noPriv) badStoreImmFn)
          && (case Dense.prepare ABISysV64 (Verify.StrictReturns noPriv) badStoreImmFn of Nothing -> True; Just _ -> False)
      -- 5. P1-3, P1-4, P2-5: Physical stack alignment, Win64 32B shadow,
      -- Win64 XMM6..15 write rejection, and exhaustive ESP/SPL write rejection.
      stackChecks =
        L.all
          isLeft
          [ Verify.verifyStack ABISysV64 [XCallSym "foo", XRet],
            Verify.verifyStack ABISysV64 [XPush rbp, XPush rbx, XCallSym "foo", XPop rbx, XPop rbp, XRet],
            Verify.verifyStack ABISysV64 [XPush rbp, XRet],
            Verify.verifyStack ABISysV64 [XPush rbp, XPop (E 4), XRet],
            Verify.verifyStack ABISysV64 [XMov rsp rax, XRet],
            Verify.verifyStack ABISysV64 [XXor (E 4) (E 4), XRet],
            Verify.verifyStack ABISysV64 [XSetCC CE (E 4), XRet],
            -- Win64 shadow checks: 1 push (no shadow) & 5 pushes (40B pushes != shadow) both rejected!
            Verify.verifyStack ABIWin64 [XPush rbp, XCallSym "foo", XPop rbp, XRet],
            Verify.verifyStack ABIWin64 [XPush rbp, XPush rbx, XPush r12, XPush r13, XPush r14, XCallSym "foo", XPop r14, XPop r13, XPop r12, XPop rbx, XPop rbp, XRet],
            -- Win64 non-volatile XMM writes rejected!
            Verify.verifyStack ABIWin64 [XMovSD (XMM 15) (XMM 0), XRet],
            Verify.verifyStack ABIWin64 [XLoad 64 (XMM 6) rsp 0, XRet],
            -- Win64 ___chkstk_ms stack probe enforcement!
            Verify.verifyStack ABIWin64 [XSubI rsp 4096, XAddI rsp 4096, XRet],
            Verify.verifyStack ABIWin64 [XMovImm32 rax 4096, XCallSym "___chkstk_ms", XSubI rsp 8200, XAddI rsp 8200, XRet],
            Verify.verifyStack ABIWin64 [XMovImm32 rax 4088, XCallSym "___chkstk_ms", XSubI rsp 4088, XAddI rsp 4088, XRet],
            Verify.verifyStack ABIWin64 [XPush rbp, XSubI rsp 32, XMovImm32 rax 4096, XCallSym "___chkstk_ms", XSubI rsp 4096, XAddI rsp 4128, XPop rbp, XRet],
            -- P2-1 & P2-2: unconsumed probe, probe followed by smaller sub, split unprobed sub >= 4096 (straight & cross-block).
            Verify.verifyStack ABIWin64 [XMovImm32 rax 4096, XCallSym "___chkstk_ms", XRet],
            Verify.verifyStack ABIWin64 [XMovImm32 rax 4096, XCallSym "___chkstk_ms", XSubI rsp 4088, XAddI rsp 4088, XRet],
            Verify.verifyStack ABIWin64 [XSubI rsp 2048, XSubI rsp 2048, XAddI rsp 4096, XRet],
            Verify.verifyStack ABIWin64 [XSubI rsp 2048, XLabel 0, XTest rcx rcx, XJcc CNE 1, XAddI rsp 2048, XRet, XLabel 1, XSubI rsp 2048, XAddI rsp 4096, XRet],
            Verify.verifyStack ABISysV64 [XMovImm32 rax 4096, XCallSym "___chkstk_ms", XSubI rsp 4096, XAddI rsp 4096, XRet]
          ]
          && L.not (isLeft (Verify.verifyStack ABISysV64 [XPush rbp, XCallSym "foo", XPop rbp, XRet]))
          && L.not (isLeft (Verify.verifyStack ABIWin64 [XPush rbp, XSubI rsp 32, XCallSym "foo", XAddI rsp 32, XPop rbp, XRet]))
          -- P2-1 policy: k=2 pushes touch stack directly; fixed local sub S=4088 < 4096 needs no probe.
          && L.not (isLeft (Verify.verifyStack ABIWin64 [XPush rbp, XPush rbx, XSubI rsp 4088, XAddI rsp 4088, XPop rbx, XPop rbp, XRet]))
          && L.not (isLeft (Verify.verifyStack ABIWin64 [XPush rbp, XMov rbp rsp, XMovImm32 rax 4096, XCallSym "___chkstk_ms", XSubI rsp 4096, XCallSym "foo", XAddI rsp 4096, XPop rbp, XRet]))
          && L.not (isLeft (Verify.verifyStack ABIWin64 [XMovImm32 rax 8200, XCallSym "___chkstk_ms", XSubI rsp 8200, XAddI rsp 8200, XRet]))
          && L.not (isLeft (Verify.verifyStack ABIWin64 [XMovSD (XMM 5) (XMM 0), XRet]))
      -- 6. P2-6: Virtual MachineVerify rejects GP<->FP Parallel mismatch and
      -- invalid early JumpIfEq switch-tail shapes (on BOTH Verify and AllocDense).
      badParallelFn =
        MachineFunction
          "bad_parallel"
          True
          [(0, LI64)]
          [LF64]
          [ MachineBlock 0 [Parallel [(VFloat 1, Reg (VInt 0))], Return [(LF64, Reg (VFloat 1))]] []
          ]
      badSwitchUnconsumed =
        MachineFunction
          "bad_switch_unconsumed"
          True
          [(0, LI64)]
          [LI64]
          [ MachineBlock 0 [JumpIfEqImm (VInt 0) 0 1, Constant (VInt 1) 7, Native (XJmp 1)] [1, 1],
            MachineBlock 1 [Return [(LI64, Reg (VInt 1))]] []
          ]
      badSwitchEscape =
        MachineFunction
          "bad_switch_escape"
          True
          [(0, LI64)]
          [LI64]
          [ MachineBlock 0 [JumpIfEqImm (VInt 0) 0 1, Constant (VInt 1) 7, JumpIfEq (VInt 0) (VInt 1) 2, Native (XJmp 1)] [1, 2, 1],
            MachineBlock 1 [Return [(LI64, Reg (VInt 1))]] [],
            MachineBlock 2 [Return [(LI64, Literal 0)]] []
          ]
      isNothing m = case m of
        Nothing -> True
        Just _ -> False
      strictPol = Verify.StrictReturns noPriv
      virtualChecks =
        isLeft (Verify.verifyMachine ABISysV64 strictPol badParallelFn)
          && isNothing (Dense.prepare ABISysV64 strictPol badParallelFn)
          && isLeft (Verify.verifyMachine ABISysV64 strictPol badSwitchUnconsumed)
          && isNothing (Dense.prepare ABISysV64 strictPol badSwitchUnconsumed)
          && isLeft (Verify.verifyMachine ABISysV64 strictPol badSwitchEscape)
          && isNothing (Dense.prepare ABISysV64 strictPol badSwitchEscape)
      -- 7. Direct fixed-home LowerMoves tests for genuine simultaneous
      -- GP + FP + stack-slot cycles and RAX <-> arg0 indirect call/tail swap cycles.
      checkFixedCycles cc =
        let arg0 = if case cc of ABISysV64 -> True; ABIWin64 -> False then 7 else 1
            homes =
              Alloc.Sparse
                ( IM.fromList
                    [ (0, Alloc.GP 0),
                      (1, Alloc.GP arg0),
                      (2, Alloc.FP 0),
                      (3, Alloc.FP 1),
                      (4, Alloc.Spill 0),
                      (5, Alloc.Spill 1)
                    ]
                )
            alloc = Alloc.Allocation homes 2 0 0
            frame = Frame.Frame cc [] 48 32 IM.empty 0 True Alloc.emptyFP
            env = Moves.Env cc alloc frame Nothing
            -- Simultaneous GP swap (0<->1), FP swap (2<->3), and Stack swap (4<->5).
            cycInsts =
              Moves.copyGroup
                env
                [ (VInt 0, Reg (VInt 1)),
                  (VInt 1, Reg (VInt 0)),
                  (VFloat 2, Reg (VFloat 3)),
                  (VFloat 3, Reg (VFloat 2)),
                  (VInt 4, Reg (VInt 5)),
                  (VInt 5, Reg (VInt 4))
                ]
            usesR11 = L.any (\i -> case i of XMov (R 11) _ -> True; _ -> False) cycInsts
            usesStackScratch = L.any (\i -> case i of XLoad 64 (R 10) (R 4) _ -> True; _ -> False) cycInsts
            fpTmp = scratchFP cc
            usesFPTmp = L.any (\i -> case i of XMovSD d _ -> regIndex d == regIndex fpTmp; _ -> False) cycInsts
            -- Indirect call where target sits in arg0 (v1) and arg0 value sits in RAX (v0):
            -- genuine 2-cycle between RAX (indirect target) and arg0 (first ABI arg)!
            swapCall =
              L.concat
                [ Frame.prologue frame,
                  Moves.invoke env False (Reg (VInt 1)) [(LI64, Reg (VInt 0))] [],
                  Frame.epilogue frame,
                  [XRet]
                ]
            swapUsesR11 = L.any (\i -> case i of XMov (R 11) _ -> True; _ -> False) swapCall
            cycBody = L.concat [Frame.prologue frame, cycInsts, Frame.epilogue frame, [XRet]]
         in usesR11
              && usesStackScratch
              && usesFPTmp
              && swapUsesR11
              && L.not (isLeft (Verify.verifyPhysical cc cycBody))
              && L.not (isLeft (Verify.verifyPhysical cc swapCall))
   in strictRejectsPublicDual
        && optInPublicDual
        && dualCallGuards
        && threeRejected
        && win64FrameChecks
        && clobberChecks
        && checkVolatileAllocation ABISysV64
        && checkVolatileAllocation ABIWin64
        && savedAuditChecks
        && storeImmChecks
        && stackChecks
        && virtualChecks
        && checkFixedCycles ABISysV64
        && checkFixedCycles ABIWin64

fnRbpSixLive :: LowFunction
fnRbpSixLive =
  LowFunction
    "rbp_six_live"
    True
    [(0, LI64), (1, LI64), (2, LI64), (3, LI64), (4, LI64), (5, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCall [(6, LI64)] (LSymbol "hostCall") [(LI64, LReg 0), (LI64, LReg 1)],
          LBin 7 LI64 LAdd (LReg 6) (LReg 0),
          LBin 8 LI64 LAdd (LReg 7) (LReg 1),
          LBin 9 LI64 LAdd (LReg 8) (LReg 2),
          LBin 10 LI64 LAdd (LReg 9) (LReg 3),
          LBin 11 LI64 LAdd (LReg 10) (LReg 4),
          LBin 12 LI64 LAdd (LReg 11) (LReg 5)
        ]
        (LRet [LReg 12])
    ]

fnStoreImmCases :: LowFunction
fnStoreImmCases =
  LowFunction
    "store_imm_cases"
    True
    [(0, LPtr)]
    [LI64]
    [ LowBlock
        0
        []
        [ LStore LI64 (LImm 0) (LReg 0) 0,
          LStore LI64 (LImm (0 - 2147483648)) (LReg 0) 8,
          LStore LI64 (LImm 2147483647) (LReg 0) 16,
          LStore LI64 (LImm 2147483648) (LReg 0) 24,
          LStore LI64 (LImm 4294967295) (LReg 0) 32,
          LStore LI32 (LImm 0xdeadbeef) (LReg 0) 40,
          LStore LI16 (LImm 0xbeef) (LReg 0) 44,
          LStore LI8 (LImm 0xfe) (LReg 0) 46,
          LStore LI1 (LImm 3) (LReg 0) 47,
          LStore LF64 (LBits 0) (LReg 0) 48,
          LStore LF64 (LBits (0 - 9223372036854775807 - 1)) (LReg 0) 56,
          LStore LF64 (LBits 9221120237041090560) (LReg 0) 64,
          LStore LI64 (LImm 7) (LReg 0) 2147483648,
          LStore LI64 (LImm 9) (LSymbol "ext_buf") 0
        ]
        (LRet [LImm 1])
    ]

fnPrB3d2ZeroConst :: LowFunction
fnPrB3d2ZeroConst =
  LowFunction
    "pr_b3d2_zero_const"
    True
    [(0, LI64), (1, LF64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 2 LI64 LAdd (LReg 0) (LImm 0),
          LCmp 3 LI64 LEq (LReg 2) (LImm 0),
          LSelect 4 LI64 (LReg 3) (LImm 0) (LReg 0),
          LSelect 5 LF64 (LReg 3) (LBits 0) (LReg 1),
          LUnary 6 LI64 (LBitcast LF64) (LReg 5),
          LBin 7 LI64 LAdd (LReg 4) (LReg 6)
        ]
        (LRet [LReg 7])
    ]

fnPrB3d2OverflowImm :: LowFunction
fnPrB3d2OverflowImm =
  LowFunction
    "pr_b3d2_overflow_imm"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LOverflow 1 2 LAdd (LReg 0) (LImm 7),
          LOverflow 3 4 LAdd (LImm 11) (LReg 1),
          LOverflow 5 6 LSub (LReg 3) (LImm (0 - 2147483648)),
          LOverflow 7 8 LSub (LImm 13) (LReg 5),
          LOverflow 9 10 LMul (LReg 7) (LImm 9),
          LOverflow 11 12 LMul (LImm 5) (LReg 9),
          LOverflow 13 14 LAdd (LReg 11) (LImm 2147483648),
          LBin 15 LI1 LOr (LReg 2) (LReg 4),
          LBin 16 LI1 LOr (LReg 15) (LReg 6),
          LBin 17 LI1 LOr (LReg 16) (LReg 8),
          LBin 18 LI1 LOr (LReg 17) (LReg 10),
          LBin 19 LI1 LOr (LReg 18) (LReg 12),
          LBin 20 LI1 LOr (LReg 19) (LReg 14),
          LUnary 21 LI64 (LZExt LI1) (LReg 20),
          LBin 22 LI64 LAdd (LReg 13) (LReg 21)
        ]
        (LRet [LReg 22])
    ]

fnPrB3d2BranchOverflowAdd :: LowFunction
fnPrB3d2BranchOverflowAdd =
  LowFunction
    "pr_b3d2_branch_overflow_add"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock 0 [] [LOverflow 2 3 LAdd (LReg 0) (LReg 1)] (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LImm (0 - 1)]),
      LowBlock 2 [] [] (LRet [LReg 2])
    ]

fnPrB3d2BranchOverflowImm :: LowFunction
fnPrB3d2BranchOverflowImm =
  LowFunction
    "pr_b3d2_branch_overflow_imm"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock 0 [] [LOverflow 1 2 LAdd (LReg 0) (LImm 1)] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LImm (0 - 1)]),
      LowBlock 2 [] [] (LRet [LReg 1])
    ]

fnPrB3d2BranchOverflowSubMin :: LowFunction
fnPrB3d2BranchOverflowSubMin =
  LowFunction
    "pr_b3d2_branch_overflow_sub_min"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock 0 [] [LOverflow 1 2 LSub (LReg 0) (LImm (0 - 2147483648))] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LImm (0 - 1)]),
      LowBlock 2 [] [] (LRet [LReg 1])
    ]

fnPrB3d2BranchOverflowUnfused :: LowFunction
fnPrB3d2BranchOverflowUnfused =
  LowFunction
    "pr_b3d2_branch_overflow_unfused"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LOverflow 2 3 LMul (LReg 0) (LReg 1),
          LBin 4 LI64 LOr (LReg 2) (LImm 1)
        ]
        (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LImm (0 - 7)]),
      LowBlock 2 [] [] (LRet [LReg 4])
    ]

fnPrB3d2BranchOverflowLiveInOverflow :: LowFunction
fnPrB3d2BranchOverflowLiveInOverflow =
  LowFunction
    "pr_b3d2_branch_overflow_live_in_overflow"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LOverflow 2 3 LMul (LReg 0) (LReg 1),
          LBin 4 LI64 LOr (LReg 2) (LImm 1)
        ]
        (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LReg 4]),
      LowBlock 2 [] [] (LRet [LReg 4])
    ]

fnPrB3d2TagDiamondUnshared :: LowFunction
fnPrB3d2TagDiamondUnshared =
  LowFunction
    "pr_b3d2_tag_diamond_unshared"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 1 LI64 LAnd (LReg 0) (LImm 15),
          LCmp 2 LI64 LEq (LReg 1) (LImm 0)
        ]
        (LBranch (LReg 2) (LowEdge 2 [LReg 0]) (LowEdge 1 [])),
      LowBlock
        1
        []
        [ LCall [(3, LI64)] (LSymbol "ext_unary") [(LI64, LReg 0)]
        ]
        (LJump (LowEdge 2 [LReg 3])),
      LowBlock
        2
        [(4, LI64)]
        []
        (LRet [LReg 4])
    ]

fnPrB3d2TagDiamondShared :: LowFunction
fnPrB3d2TagDiamondShared =
  LowFunction
    "pr_b3d2_tag_diamond_shared"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCmp 7 LI64 LEq (LReg 0) (LImm 33)
        ]
        (LBranch (LReg 7) (LowEdge 2 []) (LowEdge 1 [])),
      LowBlock
        1
        []
        [ LBin 1 LI64 LAnd (LReg 0) (LImm 15),
          LCmp 2 LI64 LEq (LReg 1) (LImm 0)
        ]
        (LBranch (LReg 2) (LowEdge 3 [LReg 0]) (LowEdge 2 [])),
      LowBlock
        2
        []
        [ LCall [(3, LI64)] (LSymbol "ext_unary") [(LI64, LReg 0)]
        ]
        (LJump (LowEdge 3 [LReg 3])),
      LowBlock
        3
        [(4, LI64)]
        []
        (LRet [LReg 4])
    ]

fnPrB3d2SelectAliases :: LowFunction
fnPrB3d2SelectAliases =
  LowFunction
    "pr_b3d2_select_aliases"
    True
    [(0, LI64), (1, LI64), (2, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCmp 3 LI64 LSLt (LReg 0) (LReg 1),
          LSelect 4 LI64 (LReg 3) (LReg 0) (LReg 1),
          LSelect 5 LI64 (LReg 3) (LReg 1) (LReg 4),
          LSelect 6 LI64 (LReg 3) (LReg 4) (LReg 4),
          LSelect 7 LI64 (LReg 3) (LReg 2) (LReg 5),
          LBin 8 LI64 LAdd (LReg 6) (LReg 7)
        ]
        (LRet [LReg 8])
    ]

fnPrB3d2RedirectCases :: LowFunction
fnPrB3d2RedirectCases =
  LowFunction
    "pr_b3d2_redirect_cases"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCmp 2 LI64 LEq (LReg 0) (LImm 0)
        ]
        (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock
        1
        []
        [ LCall [(3, LI64)] (LSymbol "ext_unary") [(LI64, LReg 1)]
        ]
        (LJump (LowEdge 3 [LReg 3])),
      LowBlock
        2
        []
        [ LBin 4 LI64 LShl (LReg 0) (LReg 1)
        ]
        (LJump (LowEdge 3 [LReg 4])),
      LowBlock
        3
        [(5, LI64)]
        [ LBin 6 LI64 LAdd (LReg 5) (LReg 0)
        ]
        (LRet [LReg 6])
    ]

fnPrB3d2DeferredNoRedirect :: LowFunction
fnPrB3d2DeferredNoRedirect =
  LowFunction
    "pr_b3d2_deferred_no_redirect"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCmp 2 LI64 LEq (LReg 0) (LImm 0)
        ]
        (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock
        1
        []
        []
        (LRet [LReg 1]),
      LowBlock
        2
        []
        [ LCall [(3, LI64)] (LSymbol "cold_helper") [(LI64, LReg 0)]
        ]
        (LJump (LowEdge 3 [LReg 3])),
      LowBlock
        3
        [(4, LI64)]
        [ LBin 5 LI64 LAdd (LReg 4) (LReg 1)
        ]
        (LRet [LReg 5])
    ]

fnPrB3d2AllocaEdgeDense :: LowFunction
fnPrB3d2AllocaEdgeDense =
  LowFunction
    "pr_b3d2_alloca_edge_dense"
    True
    []
    [LI64]
    [ LowBlock 0 [] [LAlloca 0 8 8] (LJump (LowEdge 1 [LReg 0])),
      LowBlock 1 [(1, LPtr)] [LStore LI64 (LImm 7) (LReg 1) 0, LLoad 2 LI64 (LReg 1) 0] (LRet [LReg 2])
    ]

fnPrB3d2AllocaEdgeSparse :: LowFunction
fnPrB3d2AllocaEdgeSparse =
  LowFunction
    "pr_b3d2_alloca_edge_sparse"
    True
    []
    [LI64]
    [ LowBlock 0 [] [LAlloca 0 8 8] (LJump (LowEdge 1 [LReg 0])),
      LowBlock 1 [(1000000, LPtr)] [LStore LI64 (LImm 7) (LReg 1000000) 0, LLoad 1000001 LI64 (LReg 1000000) 0] (LRet [LReg 1000001])
    ]

fnPrB3d2OverflowFlagSecondUse :: LowFunction
fnPrB3d2OverflowFlagSecondUse =
  LowFunction
    "pr_b3d2_overflow_flag_second_use"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock 0 [] [LOverflow 1 2 LAdd (LReg 0) (LImm 7)] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [LUnary 3 LI64 (LZExt LI1) (LReg 2)] (LRet [LReg 3]),
      LowBlock 2 [] [LUnary 4 LI64 (LZExt LI1) (LReg 2), LBin 5 LI64 LAdd (LReg 1) (LReg 4)] (LRet [LReg 5])
    ]

fnPrB3d2BranchOverflowInverted :: LowFunction
fnPrB3d2BranchOverflowInverted =
  LowFunction
    "pr_b3d2_branch_overflow_inverted"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock 0 [] [LOverflow 1 2 LAdd (LReg 0) (LImm 2147483647)] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LImm (0 - 1)]),
      LowBlock 2 [] [] (LRet [LReg 1])
    ]

fnPrB3d2BranchOverflowNormalFall :: LowFunction
fnPrB3d2BranchOverflowNormalFall =
  LowFunction
    "pr_b3d2_branch_overflow_normal_fall"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock 0 [] [LOverflow 1 2 LAdd (LReg 0) (LImm 2147483647)] (LBranch (LReg 2) (LowEdge 2 []) (LowEdge 1 [])),
      LowBlock 1 [] [] (LRet [LReg 1]),
      LowBlock 2 [] [] (LRet [LImm (0 - 1)])
    ]

checkPrB3d2Contracts :: Bool
checkPrB3d2Contracts =
  let noPriv _ = Nothing
      strictPol = Verify.StrictReturns noPriv
      sameReg a b = case (a, b) of
        (R i, R j) -> i == j
        (E i, E j) -> i == j
        (XMM i, XMM j) -> i == j
        _ -> False
      sameCond a b = case (a, b) of
        (CE, CE) -> True
        (CNE, CNE) -> True
        _ -> False
      sameInst a b = case (a, b) of
        (XXor x1 y1, XXor x2 y2) -> sameReg x1 x2 && sameReg y1 y2
        (XXorPD x1 y1, XXorPD x2 y2) -> sameReg x1 x2 && sameReg y1 y2
        (XMovImm32 x1 n1, XMovImm32 x2 n2) -> sameReg x1 x2 && n1 == n2
        (XTest x1 y1, XTest x2 y2) -> sameReg x1 x2 && sameReg y1 y2
        (XMov x1 y1, XMov x2 y2) -> sameReg x1 x2 && sameReg y1 y2
        (XCmov c1 x1 y1, XCmov c2 x2 y2) -> sameCond c1 c2 && sameReg x1 x2 && sameReg y1 y2
        _ -> False
      sameInsts xs ys = case (xs, ys) of
        ([], []) -> True
        (x : xt, y : yt) -> sameInst x y && sameInsts xt yt
        _ -> False
      sameBytes xs ys = case (xs, ys) of
        ([], []) -> True
        (x : xt, y : yt) -> x == y && sameBytes xt yt
        _ -> False
      encBytes inst want = case Encode.encode inst 0 of
        Right enc -> sameBytes (Encode.encodedToBytes enc) want
        Left _ -> False
      -- Stage A: zero constants emit xor e, e / xorpd xmm, xmm including r8d/r15d encodings.
      zeroChecks =
        sameInsts (Moves.constant rax 0) [XXor (E 0) (E 0)]
          && sameInsts (Moves.constant (E 5) 0) [XXor (E 5) (E 5)]
          && sameInsts (Moves.constant (R 8) 0) [XXor (E 8) (E 8)]
          && sameInsts (Moves.constant (E 8) 0) [XXor (E 8) (E 8)]
          && sameInsts (Moves.constant (R 15) 0) [XXor (E 15) (E 15)]
          && sameInsts (Moves.constant (E 15) 0) [XXor (E 15) (E 15)]
          && encBytes (XXor (E 8) (E 8)) [0x45, 0x31, 0xc0]
          && encBytes (XXor (E 15) (E 15)) [0x45, 0x31, 0xff]
          && sameInsts (Moves.constant (XMM 0) 0) [XXorPD (XMM 0) (XMM 0)]
          && sameInsts (Moves.constant rax 1) [XMovImm32 (E 0) 1]
      isR10Move i = case i of
        XMov (R 10) _ -> True
        XMov (E 10) _ -> True
        XMov _ (R 10) -> True
        XMov _ (E 10) -> True
        XSetCC _ (E 10) -> True
        XMovZX8 (E 10) _ -> True
        _ -> False
      isR11Move i = case i of
        XMov (R 11) _ -> True
        XMov (E 11) _ -> True
        XMov _ (R 11) -> True
        XMov _ (E 11) -> True
        _ -> False
      mkEnv cc slots entries =
        let homes = Alloc.Sparse (IM.fromList entries)
            alloc = Alloc.Allocation homes slots 0 0
            frameBytes = slots * 8 + (if remInt (slots * 8) 16 == 0 then 0 else 8)
            frame = Frame.Frame cc [] frameBytes 0 IM.empty 0 False Alloc.emptyFP
         in (frame, Moves.Env cc alloc frame Nothing)
      validLower cc frame insts =
        L.not (isLeft (Verify.verifyPhysical cc (L.concat [Frame.prologue frame, insts, Frame.epilogue frame, [XRet]])))
      -- Stage A: ICmp / ICmpImm direct-write without E10/R10 bounce on register targets.
      cmpDirect cc =
        let (frame, env) = mkEnv cc 0 [(0, Alloc.GP 0), (1, Alloc.GP 1), (2, Alloc.GP 2)]
         in case (Lower.lowerInst env (ICmp CE (VE 0) (VInt 1) (VInt 2)), Lower.lowerInst env (ICmpImm CL (VE 0) (VInt 1) 7)) of
              (Right i1, Right i2) ->
                L.not (L.any isR10Move i1)
                  && L.not (L.any isR10Move i2)
                  && L.any (\i -> case i of XSetCC CE (E 0) -> True; _ -> False) i1
                  && L.any (\i -> case i of XMovZX8 (E 0) (E 0) -> True; _ -> False) i1
                  && L.any (\i -> case i of XSetCC CL (E 0) -> True; _ -> False) i2
                  && L.any (\i -> case i of XMovZX8 (E 0) (E 0) -> True; _ -> False) i2
                  && validLower cc frame i1
                  && validLower cc frame i2
              _ -> False
      -- Stage A: SelectVal alias matrix locking exact CE (d==a), CNE (d==b),
      -- and TEST-before-MOV (d==p) sequences alongside spilled operands/dest.
      selectCase cc slots entries d p a b check =
        let (frame, env) = mkEnv cc slots entries
         in case Lower.lowerInst env (SelectVal d p a b) of
              Left _ -> False
              Right insts -> check insts && validLower cc frame insts
      noBounce insts = L.not (L.any isR10Move insts) && L.not (L.any isR11Move insts)
      selectChecks cc =
        selectCase cc 0 [(0, Alloc.GP 0), (1, Alloc.GP 1), (2, Alloc.GP 2)] (VInt 0) (VE 2) (VInt 0) (VInt 1) (\xs -> noBounce xs && sameInsts xs [XTest (E 2) (E 2), XCmov CE (R 0) (R 1)])
          && selectCase cc 0 [(0, Alloc.GP 0), (1, Alloc.GP 1), (2, Alloc.GP 2)] (VInt 0) (VE 2) (VInt 1) (VInt 0) (\xs -> noBounce xs && sameInsts xs [XTest (E 2) (E 2), XCmov CNE (R 0) (R 1)])
          && selectCase cc 0 [(0, Alloc.GP 0), (1, Alloc.GP 1), (2, Alloc.GP 2)] (VInt 0) (VE 0) (VInt 1) (VInt 2) (\xs -> noBounce xs && sameInsts xs [XTest (E 0) (E 0), XMov (R 0) (R 1), XCmov CE (R 0) (R 2)])
          && selectCase cc 0 [(0, Alloc.GP 0), (1, Alloc.GP 1)] (VInt 0) (VE 1) (VInt 0) (VInt 0) L.null
          && selectCase cc 2 [(0, Alloc.GP 0), (1, Alloc.GP 1), (2, Alloc.Spill 0), (3, Alloc.Spill 1)] (VInt 0) (VE 1) (VInt 2) (VInt 3) noBounce
          && selectCase cc 1 [(0, Alloc.GP 0), (1, Alloc.GP 1), (2, Alloc.Spill 0)] (VInt 0) (VE 1) (VInt 2) (VInt 0) noBounce
          && selectCase cc 1 [(0, Alloc.GP 0), (1, Alloc.GP 1), (2, Alloc.Spill 0)] (VInt 0) (VE 1) (VInt 0) (VInt 2) noBounce
          && selectCase cc 1 [(0, Alloc.GP 0), (1, Alloc.GP 1), (2, Alloc.GP 2), (3, Alloc.Spill 0)] (VInt 0) (VE 3) (VInt 1) (VInt 2) noBounce
          && selectCase cc 3 [(0, Alloc.Spill 0), (1, Alloc.GP 0), (2, Alloc.Spill 1), (3, Alloc.Spill 2)] (VInt 0) (VE 1) (VInt 2) (VInt 3) (\xs -> L.any (\i -> case i of XCmov CE (R 10) (R 11) -> True; _ -> False) xs)
      -- Stage B: OverflowImm selection, boundaries (2^31-1, -2^31-1, -2^31 sub),
      -- second consumer, spilled result, inverted/normal fallthrough, verify/dense.
      allInsts fn = case Select.selectFunction fn of
        Left _ -> []
        Right (MachineFunction _ _ _ _ blocks) -> L.concatMap (\(MachineBlock _ body _) -> body) blocks
      hasImmOp kind n ops =
        L.any
          ( \i -> case i of
              OverflowImm k _ _ _ imm ->
                imm == n && (case (k, kind) of (MOAdd, MOAdd) -> True; (MOSub, MOSub) -> True; (MOMul, MOMul) -> True; _ -> False)
              _ -> False
          )
          ops
      hasRegOp kind ops =
        L.any
          ( \i -> case i of
              Overflow k _ _ _ _ ->
                case (k, kind) of (MOAdd, MOAdd) -> True; (MOSub, MOSub) -> True; (MOMul, MOMul) -> True; _ -> False
              _ -> False
          )
          ops
      mkOvfBoundaryFn name op imm =
        LowFunction name True [(0, LI64)] [LI64] [LowBlock 0 [] [LOverflow 1 2 op (LReg 0) (LImm imm), LUnary 3 LI64 (LZExt LI1) (LReg 2), LBin 4 LI64 LAdd (LReg 1) (LReg 3)] (LRet [LReg 4])]
      selOverflowImm =
        let ops = allInsts fnPrB3d2OverflowImm
            maxI32 = 2147483647
            belowMinI32 = 0 - 2147483649
            addMaxOps = allInsts (mkOvfBoundaryFn "ovf_add_max32" LAdd maxI32)
            subMaxOps = allInsts (mkOvfBoundaryFn "ovf_sub_max32" LSub maxI32)
            mulMaxOps = allInsts (mkOvfBoundaryFn "ovf_mul_max32" LMul maxI32)
            addUnderOps = allInsts (mkOvfBoundaryFn "ovf_add_under32" LAdd belowMinI32)
            subUnderOps = allInsts (mkOvfBoundaryFn "ovf_sub_under32" LSub belowMinI32)
            mulUnderOps = allInsts (mkOvfBoundaryFn "ovf_mul_under32" LMul belowMinI32)
         in hasImmOp MOAdd 7 ops
              && hasImmOp MOAdd 11 ops
              && hasImmOp MOSub (0 - 2147483648) ops
              && hasRegOp MOSub ops
              && hasImmOp MOMul 9 ops
              && hasImmOp MOMul 5 ops
              && hasRegOp MOAdd ops
              && hasImmOp MOAdd maxI32 addMaxOps
              && hasImmOp MOSub maxI32 subMaxOps
              && hasImmOp MOMul maxI32 mulMaxOps
              && hasRegOp MOAdd addUnderOps
              && L.not (hasImmOp MOAdd belowMinI32 addUnderOps)
              && hasRegOp MOSub subUnderOps
              && L.not (hasImmOp MOSub belowMinI32 subUnderOps)
              && hasRegOp MOMul mulUnderOps
              && L.not (hasImmOp MOMul belowMinI32 mulUnderOps)
      hasSubImm n insts = L.any (\i -> case i of XSubI _ m -> m == n; _ -> False) insts
      hasAddImm insts = L.any (\i -> case i of XAddI _ _ -> True; _ -> False) insts
      hasLea insts = L.any (\i -> case i of XLea _ _ _ -> True; _ -> False) insts
      hasJccExact cond insts = L.any (\i -> case (cond, i) of (CO, XJcc CO _) -> True; (CNO, XJcc CNO _) -> True; _ -> False) insts
      hasJccO insts = hasJccExact CO insts || hasJccExact CNO insts
      hasSetO insts = L.any (\i -> case i of XSetCC CO _ -> True; _ -> False) insts
      hasTestI insts = L.any (\i -> case i of XTestI _ _ -> True; _ -> False) insts
      storeBeforePred pred xs = case xs of
        [] -> False
        XStore 64 (R 10) (R 4) _ : rest -> L.any pred rest
        _ : rest -> storeBeforePred pred rest
      spillOvfChecks cc =
        let (frame, env) = mkEnv cc 1 [(0, Alloc.Spill 0), (1, Alloc.GP 1), (2, Alloc.GP 2), (3, Alloc.GP 0)]
            checkSpill inst pred = case Lower.lowerInst env inst of
              Right xs -> storeBeforePred pred xs && validLower cc frame xs
              Left _ -> False
            checkSpillBr inst = case Lower.lowerInst env inst of
              Right xs ->
                storeBeforePred (\i -> case i of XJcc CO _ -> True; _ -> False) xs
                  && L.not (isLeft (Verify.verifyStack cc (L.concat [Frame.prologue frame, [XLabel 0], xs, [XLabel 1], Frame.epilogue frame, [XRet], [XLabel 2], Frame.epilogue frame, [XRet]])))
              Left _ -> False
            isSetO i = case i of XSetCC CO _ -> True; _ -> False
         in checkSpill (OverflowImm MOAdd (VInt 0) (VE 3) (VInt 1) 7) isSetO
              && checkSpill (OverflowImm MOSub (VInt 0) (VE 3) (VInt 1) (0 - 2147483648)) isSetO
              && checkSpill (OverflowImm MOMul (VInt 0) (VE 3) (VInt 1) 9) isSetO
              && checkSpillBr (BranchOverflow MOAdd (VInt 0) (VInt 1) (VInt 2) 1 2)
              && checkSpillBr (BranchOverflowImm MOSub (VInt 0) (VInt 1) (0 - 2147483648) 1 2)
      mkSubMinImmFn =
        LowFunction
          "ovf_sub_min"
          True
          [(0, LI64)]
          [LI64]
          [LowBlock 0 [] [LOverflow 1 2 LSub (LReg 0) (LImm (0 - 2147483648)), LUnary 3 LI64 (LZExt LI1) (LReg 2), LBin 4 LI64 LAdd (LReg 1) (LReg 3)] (LRet [LReg 4])]
      overflowLowerChecks cc =
        case ( Lower.lowerFunction cc noPriv mkSubMinImmFn,
               Lower.lowerFunction cc noPriv fnPrB3d2BranchOverflowAdd,
               Lower.lowerFunction cc noPriv fnPrB3d2BranchOverflowImm,
               Lower.lowerFunction cc noPriv fnPrB3d2BranchOverflowSubMin,
               Lower.lowerFunction cc noPriv fnPrB3d2BranchOverflowUnfused,
               Lower.lowerFunction cc noPriv fnPrB3d2BranchOverflowLiveInOverflow,
               Lower.lowerFunction cc noPriv fnPrB3d2OverflowFlagSecondUse,
               Lower.lowerFunction cc noPriv fnPrB3d2BranchOverflowInverted,
               Lower.lowerFunction cc noPriv fnPrB3d2BranchOverflowNormalFall
             ) of
          (Right iSub, Right iBrAdd, Right iBrImm, Right iBrSubMin, Right iUnfused, Right iLiveOvf, Right iSecondUse, Right iInv, Right iNorm) ->
            hasSubImm (0 - 2147483648) iSub
              && L.not (hasAddImm iSub)
              && L.not (hasLea iSub)
              && hasJccO iBrAdd
              && L.not (hasSetO iBrAdd)
              && hasJccO iBrImm
              && L.not (hasSetO iBrImm)
              && hasSubImm (0 - 2147483648) iBrSubMin
              && L.not (hasAddImm iBrSubMin)
              && L.not (hasLea iBrSubMin)
              && hasJccO iBrSubMin
              && L.not (hasSetO iBrSubMin)
              && hasJccO iUnfused
              && L.not (hasSetO iUnfused)
              && hasSetO iLiveOvf
              && L.not (hasJccO iLiveOvf)
              && hasSetO iSecondUse
              && L.not (hasJccO iSecondUse)
              && hasJccExact CNO iInv
              && L.not (hasSetO iInv)
              && hasJccExact CO iNorm
              && L.not (hasSetO iNorm)
              && spillOvfChecks cc
          _ -> False
      badOvfImmRange =
        MachineFunction "bad_ovf_range" True [(0, LI64)] [LI64] [MachineBlock 0 [OverflowImm MOAdd (VInt 1) (VE 2) (VInt 0) 2147483648, Return [(LI64, Reg (VInt 1))]] []]
      badOvfImmAlias =
        MachineFunction "bad_ovf_alias" True [(0, LI64)] [LI64] [MachineBlock 0 [OverflowImm MOAdd (VInt 1) (VE 1) (VInt 0) 7, Return [(LI64, Reg (VInt 1))]] []]
      badBrOvfImmRange =
        MachineFunction
          "bad_br_ovf_range"
          True
          [(0, LI64)]
          [LI64]
          [ MachineBlock 0 [BranchOverflowImm MOAdd (VInt 1) (VInt 0) 2147483648 1 2] [1, 2],
            MachineBlock 1 [Return [(LI64, Literal 0)]] [],
            MachineBlock 2 [Return [(LI64, Reg (VInt 1))]] []
          ]
      goodBrOvfImm =
        MachineFunction
          "good_br_ovf_imm"
          True
          [(0, LI64)]
          [LI64]
          [ MachineBlock 0 [BranchOverflowImm MOAdd (VInt 1) (VInt 0) 7 1 2] [1, 2],
            MachineBlock 1 [Return [(LI64, Literal 0)]] [],
            MachineBlock 2 [Return [(LI64, Reg (VInt 1))]] []
          ]
      isNothing m = case m of
        Nothing -> True
        Just _ -> False
      overflowVerifyChecks =
        L.all
          (\fn -> isLeft (Verify.verifyMachine ABISysV64 strictPol fn) && isNothing (Dense.prepare ABISysV64 strictPol fn))
          [badOvfImmRange, badOvfImmAlias, badBrOvfImmRange]
          && L.not (isLeft (Verify.verifyMachine ABISysV64 strictPol goodBrOvfImm))
          && L.not (isNothing (Dense.prepare ABISysV64 strictPol goodBrOvfImm))
      -- Stage C: guardedCopies (unshared vs shared diamond), redirect guards,
      -- P1 FrameIndex preservation (dense + sparse, dual ABI), and P2-3 deferred plan checks.
      hasCallWithArg wantArg blocks =
        L.any
          ( \(MachineBlock _ body _) ->
              L.any
                ( \i -> case i of
                    Call _ _ [(_, Reg (VInt a))] -> a == wantArg
                    _ -> False
                )
                body
          )
          blocks
      guardedChecks =
        case ( Select.selectFunction fnPrB3d2TagDiamondUnshared,
               Lower.lowerFunction ABISysV64 noPriv fnPrB3d2TagDiamondUnshared,
               Select.selectFunction fnPrB3d2TagDiamondShared
             ) of
          (Right (MachineFunction _ _ _ _ uBlocks), Right uInsts, Right (MachineFunction _ _ _ _ sBlocks)) ->
            L.all (\(MachineBlock l _ _) -> l >= 0) uBlocks
              && hasCallWithArg 4 uBlocks
              && hasTestI uInsts
              && L.any (\(MachineBlock l _ _) -> l < 0) sBlocks
              && hasCallWithArg 0 sBlocks
          _ -> False
      soleLive = Alloc.Ranges (Alloc.Sparse (IM.fromList [(1, Alloc.Interval 0 4 False 1 0)])) Alloc.emptyCrossings
      callCopy = [Call [(1, LI64)] (Symbol "f") [], Parallel [(VInt 2, Reg (VInt 1))]]
      aluCopy = [Alu MAdd (VInt 1) (VInt 0) (VInt 3), Parallel [(VInt 2, Reg (VInt 1))]]
      selCopy = [SelectVal (VInt 1) (VE 4) (VInt 0) (VInt 3), Parallel [(VInt 2, Reg (VInt 1))]]
      shiftCopy = [ShiftVar MShl (VInt 1) (VInt 0) (VInt 3), Parallel [(VInt 2, Reg (VInt 1))]]
      frameIdxCopy = [FrameIndex (VInt 1) 8 8, Parallel [(VInt 2, Reg (VInt 1))]]
      redirectChecks =
        ( case Lower.foldTests soleLive False callCopy of
            [Call [(2, LI64)] (Symbol "f") []] -> True
            _ -> False
        )
          && ( case Lower.foldTests soleLive True callCopy of
                 [Call [(1, LI64)] (Symbol "f") [], Parallel [(VInt 2, Reg (VInt 1))]] -> True
                 _ -> False
             )
          && ( case Lower.foldTests soleLive False aluCopy of
                 [Alu MAdd (VInt 2) (VInt 0) (VInt 3)] -> True
                 _ -> False
             )
          && ( case Lower.foldTests soleLive False selCopy of
                 [SelectVal (VInt 2) (VE 4) (VInt 0) (VInt 3)] -> True
                 _ -> False
             )
          && ( case Lower.foldTests soleLive False shiftCopy of
                 [ShiftVar MShl (VInt 1) (VInt 0) (VInt 3), Parallel [(VInt 2, Reg (VInt 1))]] -> True
                 _ -> False
             )
          && ( case Lower.foldTests soleLive False frameIdxCopy of
                 [FrameIndex (VInt 1) 8 8, Parallel [(VInt 2, Reg (VInt 1))]] -> True
                 _ -> False
             )
      checkAllocaEdge cc expectDense dstId fn =
        case NativeVerify.verifyLowWithPolicy True (\_ -> Nothing) fn of
          Left _ -> False
          Right () -> case Select.selectFunction fn of
            Left _ -> False
            Right mfn@(MachineFunction _ _ _ _ (MachineBlock _ body0 _ : _)) ->
              let denseMatch = isNothing (Dense.prepare cc strictPol mfn) == L.not expectDense
               in denseMatch && case Lower.assignMachineWith cc strictPol mfn of
                    Left _ -> False
                    Right assigned@(Lower.Assigned live (Lower.Plan _ (Frame.Frame _ _ _ _ offsets _ _ _) _ _)) ->
                      let preservedOrigKey = IM.member 0 offsets && L.not (IM.member dstId offsets)
                          foldedPreserves = case Lower.foldTests live False body0 of
                            FrameIndex (VInt 0) 8 8 : Parallel [(VInt d, Reg (VInt 0))] : _ -> d == dstId
                            _ -> False
                       in preservedOrigKey && foldedPreserves && L.not (isLeft (Lower.emitAssigned mfn assigned))
            Right _ -> False
      allocaRedirectChecks =
        checkAllocaEdge ABISysV64 True 1 fnPrB3d2AllocaEdgeDense
          && checkAllocaEdge ABIWin64 True 1 fnPrB3d2AllocaEdgeDense
          && checkAllocaEdge ABISysV64 False 1000000 fnPrB3d2AllocaEdgeSparse
          && checkAllocaEdge ABIWin64 False 1000000 fnPrB3d2AllocaEdgeSparse
      frameExcludesResult resultHome (Frame.Frame _ savedRegs _ _ _ _ _ _) = case resultHome of
        Just (Alloc.GP r) -> L.not (L.any (\sr -> Moves.regKey sr == r) savedRegs)
        _ -> False
      -- Verify call result in `resReg` is saved from RAX before any `pop rax`
      -- and is never overwritten by a transient-frame `pop` during restore.
      resultSurvivesRestore sym resReg insts =
        let afterCall xs = case xs of
              [] -> False
              XCallSym s : rest -> if eqString s sym then checkRestore (resReg == 0) rest else afterCall rest
              _ : rest -> afterCall rest
            checkRestore moved xs = case xs of
              [] -> moved
              XMov (R d) (R 0) : rest -> checkRestore (moved || d == resReg) rest
              XPop (R r) : rest ->
                if r == resReg || (r == 0 && L.not moved)
                  then False
                  else checkRestore moved rest
              XLabel _ : _ -> moved
              XRet : _ -> moved
              XJmp _ : _ -> moved
              _ : rest -> checkRestore moved rest
         in afterCall insts
      deferredPlanChecks =
        case Select.selectFunction fnPrB3d2DeferredNoRedirect of
          Left _ -> False
          Right mfn ->
            let sysvOk = case Lower.assignMachineWith ABISysV64 strictPol mfn of
                  Left _ -> False
                  Right assigned@(Lower.Assigned _ (Lower.Plan (Alloc.Allocation homes _ _ _) _ _ tMap)) ->
                    case (IM.lookup 2 tMap, Alloc.lookupReg 3 homes, Lower.emitAssigned mfn assigned) of
                      (Just [siteFrame], Just (Alloc.GP resReg), Right pos) ->
                        L.not (IM.null tMap)
                          && frameExcludesResult (Just (Alloc.GP resReg)) siteFrame
                          && resultSurvivesRestore "cold_helper" resReg (F.stream pos)
                      _ -> False
                winOk = case Lower.assignMachineWith ABIWin64 strictPol mfn of
                  Left _ -> False
                  Right assigned@(Lower.Assigned _ (Lower.Plan _ _ _ tMap)) ->
                    IM.null tMap && L.not (isLeft (Lower.emitAssigned mfn assigned))
             in sysvOk && winOk
   in zeroChecks
        && cmpDirect ABISysV64
        && cmpDirect ABIWin64
        && selectChecks ABISysV64
        && selectChecks ABIWin64
        && selOverflowImm
        && overflowLowerChecks ABISysV64
        && overflowLowerChecks ABIWin64
        && overflowVerifyChecks
        && guardedChecks
        && redirectChecks
        && allocaRedirectChecks
        && deferredPlanChecks

-- PR-6C fixtures & contract checks:
--   1. Two-tier ABI hints (entry params beat cold Tail arg hints)
--   2. Pre-Alloc multi-element Parallel coalescing + self-copy drop + WAR/swap hazards
--   3. Layout.FieldSelf branchless field-chase on self-overwriting base register
--   4. 16-bit header tag load narrowing (positive masks 4095/65535 + multi-use/wide/disp negatives)
--   5. OverflowImm + AluImm MOr 1 + BranchNZ fusion + transitive live-in-overflow guard
--   6. Layout.fallthrough redundant XTest drop after bitwise ALU + negative signed imm32 guard
fnPr6cTwoTierHints :: LowFunction
fnPr6cTwoTierHints =
  LowFunction
    "pr6c_two_tier_hints"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [LCmp 2 LI64 LEq (LReg 0) (LReg 1)]
        (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LImm 1]),
      LowBlock 2 [] [] (LTail (LSymbol "ext_prim2") [(LI64, LImm 12), (LI64, LReg 0), (LI64, LReg 1)])
    ]

fnPr6cLoopCoalesce :: LowFunction
fnPr6cLoopCoalesce =
  LowFunction
    "pr6c_loop_coalesce"
    True
    [(0, LI64), (1, LI64), (2, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [LCmp 3 LI64 LEq (LReg 2) (LImm 0)]
        (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LReg 0]),
      LowBlock
        2
        []
        [ LBin 4 LI64 LAdd (LReg 0) (LImm 1),
          LBin 5 LI64 LAdd (LReg 1) (LImm 1),
          LBin 6 LI64 LSub (LReg 2) (LImm 1)
        ]
        (LTail (LSymbol "pr6c_loop_coalesce") [(LI64, LReg 4), (LI64, LReg 5), (LI64, LReg 6)])
    ]

fnPr6cSelfCopyDrop :: LowFunction
fnPr6cSelfCopyDrop =
  LowFunction
    "pr6c_self_copy_drop"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [LCmp 2 LI64 LEq (LReg 1) (LImm 0)]
        (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LReg 0]),
      LowBlock
        2
        []
        [LBin 3 LI64 LSub (LReg 1) (LImm 1)]
        (LTail (LSymbol "pr6c_self_copy_drop") [(LI64, LReg 0), (LI64, LReg 3)])
    ]

fnPr6cWarHazard :: LowFunction
fnPr6cWarHazard =
  LowFunction
    "pr6c_war_hazard"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [LCmp 2 LI64 LEq (LReg 0) (LImm 0)]
        (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LReg 1]),
      LowBlock
        2
        []
        [ LBin 3 LI64 LSub (LReg 0) (LImm 1),
          LBin 4 LI64 LAdd (LReg 0) (LReg 1)
        ]
        (LTail (LSymbol "pr6c_war_hazard") [(LI64, LReg 3), (LI64, LReg 4)])
    ]

fnPr6cSwapHazard :: LowFunction
fnPr6cSwapHazard =
  LowFunction
    "pr6c_swap_hazard"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [LCmp 2 LI64 LEq (LReg 0) (LImm 0)]
        (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LReg 1]),
      LowBlock
        2
        []
        [LBin 3 LI64 LSub (LReg 0) (LImm 1)]
        (LTail (LSymbol "pr6c_swap_hazard") [(LI64, LReg 3), (LI64, LReg 0)])
    ]

fnPr6cTagLoad4095 :: LowFunction
fnPr6cTagLoad4095 =
  LowFunction
    "pr6c_tag_load_4095"
    True
    [(0, LPtr)]
    [LI64]
    [ LowBlock
        0
        []
        [ LLoad 1 LI64 (LReg 0) (0 - 8),
          LBin 2 LI64 LLShr (LReg 1) (LImm 16),
          LBin 3 LI64 LAnd (LReg 2) (LImm 4095)
        ]
        (LRet [LReg 3])
    ]

fnPr6cTagLoad65535 :: LowFunction
fnPr6cTagLoad65535 =
  LowFunction
    "pr6c_tag_load_65535"
    True
    [(0, LPtr)]
    [LI64]
    [ LowBlock
        0
        []
        [ LLoad 1 LI64 (LReg 0) (0 - 8),
          LBin 2 LI64 LLShr (LReg 1) (LImm 16),
          LBin 3 LI64 LAnd (LReg 2) (LImm 65535)
        ]
        (LRet [LReg 3])
    ]

fnPr6cTagLoadMultiUse :: LowFunction
fnPr6cTagLoadMultiUse =
  LowFunction
    "pr6c_tag_load_multi_use"
    True
    [(0, LPtr)]
    [LI64]
    [ LowBlock
        0
        []
        [ LLoad 1 LI64 (LReg 0) (0 - 8),
          LBin 2 LI64 LLShr (LReg 1) (LImm 16),
          LBin 3 LI64 LAnd (LReg 2) (LImm 4095),
          LBin 4 LI64 LAdd (LReg 1) (LReg 3)
        ]
        (LRet [LReg 4])
    ]

fnPr6cTagLoadWideMask :: LowFunction
fnPr6cTagLoadWideMask =
  LowFunction
    "pr6c_tag_load_wide_mask"
    True
    [(0, LPtr)]
    [LI64]
    [ LowBlock
        0
        []
        [ LLoad 1 LI64 (LReg 0) (0 - 8),
          LBin 2 LI64 LLShr (LReg 1) (LImm 16),
          LBin 3 LI64 LAnd (LReg 2) (LImm 65536)
        ]
        (LRet [LReg 3])
    ]

fnPr6cTagLoadDispMax :: LowFunction
fnPr6cTagLoadDispMax =
  LowFunction
    "pr6c_tag_load_disp_max"
    True
    [(0, LPtr)]
    [LI64]
    [ LowBlock
        0
        []
        [ LLoad 1 LI64 (LReg 0) 2147483647,
          LBin 2 LI64 LLShr (LReg 1) (LImm 16),
          LBin 3 LI64 LAnd (LReg 2) (LImm 4095)
        ]
        (LRet [LReg 3])
    ]

fnPr6cOvfImmOr1 :: LowFunction
fnPr6cOvfImmOr1 =
  LowFunction
    "pr6c_ovf_imm_or1"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LOverflow 1 2 LAdd (LReg 0) (LImm 2),
          LBin 3 LI64 LOr (LReg 1) (LImm 1)
        ]
        (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LImm (0 - 1)]),
      LowBlock 2 [] [] (LRet [LReg 3])
    ]

mkPr6cReverseSelfCopies :: String -> Int -> LowFunction
mkPr6cReverseSelfCopies name n =
  let go k initArgs params copies jumpArgs =
        seq
          k
          ( if k < 0
              then
                LowFunction
                  name
                  True
                  []
                  [LI64]
                  [ LowBlock 0 [] [] (LJump (LowEdge 1 initArgs)),
                    LowBlock 1 params copies (LJump (LowEdge 1 jumpArgs))
                  ]
              else
                go
                  (k - 1)
                  (LImm k : initArgs)
                  ((n + k, LI64) : params)
                  (LCopy k LI64 (LReg (n + k)) : copies)
                  (LReg k : jumpArgs)
          )
   in go (n - 1) [] [] [] []

fnPr6cReverseSelfCopies :: LowFunction
fnPr6cReverseSelfCopies = mkPr6cReverseSelfCopies "pr6c_reverse_self_copies" 16

mkPr6cOvfChain :: String -> Int -> LowFunction
mkPr6cOvfChain name chainLen =
  let exitLbl = chainLen + 1
      mkBlocks k acc =
        seq
          k
          ( if k <= 0
              then acc
              else
                let blk =
                      if k == chainLen
                        then LowBlock k [] [] (LRet [LImm (0 - 1)])
                        else LowBlock k [] [] (LJump (LowEdge (k + 1) []))
                 in mkBlocks (k - 1) (blk : acc)
          )
      entry =
        LowBlock
          0
          []
          [ LOverflow 1 2 LAdd (LReg 0) (LImm 2),
            LBin 3 LI64 LOr (LReg 1) (LImm 1)
          ]
          (LBranch (LReg 2) (LowEdge 1 []) (LowEdge exitLbl []))
      normalExit = LowBlock exitLbl [] [] (LRet [LReg 3])
   in LowFunction name True [(0, LI64)] [LI64] (entry : mkBlocks chainLen [normalExit])

fnPr6cOvfOr1TransitiveLive :: LowFunction
fnPr6cOvfOr1TransitiveLive =
  LowFunction
    "pr6c_ovf_or1_transitive_live"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LOverflow 2 3 LAdd (LReg 0) (LReg 1),
          LBin 4 LI64 LOr (LReg 2) (LImm 1)
        ]
        (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LJump (LowEdge 3 [])),
      LowBlock 2 [] [] (LRet [LImm 9]),
      LowBlock 3 [] [] (LRet [LReg 4])
    ]

checkPr6cContracts :: Either String ()
checkPr6cContracts =
  let noPriv _ = Nothing
      strictPol = Verify.StrictReturns noPriv
      hasParallel blocks =
        L.any (\(MachineBlock _ body _) -> L.any (\i -> case i of Parallel _ -> True; _ -> False) body) blocks
      isLoad16Off off i = case i of
        XLoad 16 (E _) _ d -> d == off
        _ -> False
      isShrI16 i = case i of
        XShrI _ 16 -> True
        _ -> False
      isAndI n i = case i of
        XAndI _ imm -> imm == n
        _ -> False
      hasJccO xs = L.any (\i -> case i of XJcc CO _ -> True; XJcc CNO _ -> True; _ -> False) xs
      hasSetO xs = L.any (\i -> case i of XSetCC CO _ -> True; _ -> False) xs
      -- 1. Entry ABI params stay in RDI/RSI (zero mov before first cmp).
      twoTierOk = case Lower.lowerFunction ABISysV64 noPriv fnPr6cTwoTierHints of
        Right (XLabel 0 : XCmp (R a) (R b) : _) -> (a == 7 && b == 6) || (a == 6 && b == 7)
        Right (XCmp (R a) (R b) : _) -> (a == 7 && b == 6) || (a == 6 && b == 7)
        _ -> False
      -- 2. Pre-Alloc Parallel coalescing & self-copy drop & WAR/swap guards &
      --    reverse-numbered consecutive self-copies + N=64/65 group-width cap.
      onlyJumpBlock1 blocks = case blocks of
        [_, MachineBlock 1 [Native (XJmp 1)] [1]] -> True
        _ -> False
      hasParallelInBlock lbl blocks =
        L.any
          ( \(MachineBlock l body _) ->
              l == lbl && L.any (\i -> case i of Parallel _ -> True; _ -> False) body
          )
          blocks
      coalesceOk =
        case ( Select.selectFunction fnPr6cLoopCoalesce,
               Select.selectFunction fnPr6cSelfCopyDrop,
               Select.selectFunction fnPr6cWarHazard,
               Select.selectFunction fnPr6cSwapHazard,
               Select.selectFunction fnPr6cReverseSelfCopies,
               Select.selectFunction (mkPr6cReverseSelfCopies "pr6c_reverse_self_copies_64" 64),
               Select.selectFunction (mkPr6cReverseSelfCopies "pr6c_reverse_self_copies_65" 65)
             ) of
          ( Right (MachineFunction _ _ _ _ bLoop),
            Right (MachineFunction _ _ _ _ bSelf),
            Right (MachineFunction _ _ _ _ bWar),
            Right (MachineFunction _ _ _ _ bSwap),
            Right (MachineFunction _ _ _ _ bRevSelf),
            Right (MachineFunction _ _ _ _ bAtCap),
            Right (MachineFunction _ _ _ _ bOverCap)
            ) ->
              L.not (hasParallel bLoop)
                && L.not (hasParallel bSelf)
                && hasParallel bWar
                && hasParallel bSwap
                && onlyJumpBlock1 bRevSelf
                && onlyJumpBlock1 bAtCap
                && hasParallelInBlock 1 bOverCap
          _ -> False
      -- 3. Layout.FieldSelf collapses 2-insn self-updating arms into leaq r10 + cmov + load
      --    (when neither arm is the immediate next block after the branch).
      fieldSelfOk =
        let b0 = Layout.finishBlock IM.empty (L.reverse [XLabel 0, XCmp (R 7) (R 2), XJcc CB 1, XJmp 2])
            b3 = case b0 of Layout.Blocks h rev -> Layout.finishBlock h (L.append (L.reverse [XLabel 3, XRet]) rev)
            b1 = case b3 of Layout.Blocks h rev -> Layout.finishBlock h (L.append (L.reverse [XLabel 1, XLoad 64 (R 6) (R 6) 16, XJmp 3]) rev)
            b2 = case b1 of Layout.Blocks h rev -> Layout.finishBlock h (L.append (L.reverse [XLabel 2, XLoad 64 (R 6) (R 6) 24, XJmp 3]) rev)
            threaded = Layout.threadJumps b2
            hasFieldSelfSeq xs = case xs of
              XLea (R 10) (R 6) d : XCmov CB (R 6) (R 10) : XLoad 64 (R 6) (R 6) 24 : XJmp 3 : _ -> d == 0 - 8
              _ : more -> hasFieldSelfSeq more
              [] -> False
         in hasFieldSelfSeq threaded && L.not (L.any (\i -> case i of XMov _ _ -> True; _ -> False) threaded)
      -- 4. 16-bit header tag load narrowing (positive & negative guards).
      tagNarrowOk cc =
        case ( Lower.lowerFunction cc noPriv fnPr6cTagLoad4095,
               Lower.lowerFunction cc noPriv fnPr6cTagLoad65535,
               Lower.lowerFunction cc noPriv fnPr6cTagLoadMultiUse,
               Lower.lowerFunction cc noPriv fnPr6cTagLoadWideMask,
               Lower.lowerFunction cc noPriv fnPr6cTagLoadDispMax
             ) of
          (Right i4095, Right i65535, Right iMulti, Right iWide, Right iMax) ->
            L.any (isLoad16Off (0 - 6)) i4095
              && L.any (isAndI 4095) i4095
              && L.not (L.any isShrI16 i4095)
              && L.any (isLoad16Off (0 - 6)) i65535
              && L.not (L.any isShrI16 i65535)
              && L.not (L.any (isAndI 65535) i65535)
              && L.any isShrI16 iMulti
              && L.any isShrI16 iWide
              && L.any isShrI16 iMax
          _ -> False
      -- 5. OverflowImm + Or 1 + BranchNZ fused + transitive live-in-overflow +
      --    512/513-block BFS budget boundary.
      ovfOrOk cc =
        case ( Lower.lowerFunction cc noPriv fnPr6cOvfImmOr1,
               Lower.lowerFunction cc noPriv fnPr6cOvfOr1TransitiveLive,
               Lower.lowerFunction cc noPriv (mkPr6cOvfChain "pr6c_ovf_chain_512" 512),
               Lower.lowerFunction cc noPriv (mkPr6cOvfChain "pr6c_ovf_chain_513" 513)
             ) of
          (Right iFused, Right iTrans, Right i512, Right i513) ->
            hasJccO iFused
              && L.not (hasSetO iFused)
              && hasSetO iTrans
              && L.not (hasJccO iTrans)
              && hasJccO i512
              && L.not (hasSetO i512)
              && hasSetO i513
              && L.not (hasJccO i513)
          _ -> False
      -- 6. Layout.fallthrough redundant XTest drop (ZF & SF/CS) + bit31/negative imm32 guards.
      hasAnyTest xs = L.any (\i -> case i of XTest _ _ -> True; _ -> False) xs
      redundantTestOk =
        L.not (hasAnyTest (Layout.fallthrough [XAnd (R 0) (R 1), XTest (R 0) (R 0), XJcc CE 1]))
          && L.not (hasAnyTest (Layout.fallthrough [XAnd (R 0) (R 1), XTest (R 0) (R 0), XJcc CS 1]))
          && L.not (hasAnyTest (Layout.fallthrough [XOr (R 0) (R 1), XTest (R 0) (R 0), XJcc CE 1]))
          && L.not (hasAnyTest (Layout.fallthrough [XXor (R 0) (R 1), XTest (R 0) (R 0), XJcc CE 1]))
          && L.not (hasAnyTest (Layout.fallthrough [XAndI (E 0) 4095, XTest (R 0) (R 0), XJcc CE 1]))
          && L.not (hasAnyTest (Layout.fallthrough [XAndI (E 0) 4095, XTest (R 0) (R 0), XJcc CS 1]))
          && hasAnyTest (Layout.fallthrough [XAndI (E 0) 2147483648, XTest (R 0) (R 0), XJcc CS 1])
          && hasAnyTest (Layout.fallthrough [XAndI (E 0) (0 - 1), XTest (R 0) (R 0), XJcc CE 1])
          && hasAnyTest (Layout.fallthrough [XAndI (E 0) (0 - 1), XTest (R 0) (R 0), XJcc CS 1])
          && hasAnyTest (Layout.fallthrough [XAdd (R 0) (R 1), XTest (R 0) (R 0), XJcc CE 1])
      -- At the three calls, the live-through values are {0}, {2} and {}.
      -- In particular, neither a result nor an argument-only use crosses
      -- its own call. Compare the dense snapshots with the CFG oracle too.
      calls =
        LowFunction
          "site_order"
          True
          [(0, LI64), (1, LI64)]
          [LI64]
          [ LowBlock
              0
              []
              [ LCall [(2, LI64)] (LSymbol "first") [(LI64, LReg 1)],
                LCall [(3, LI64)] (LSymbol "second") [(LI64, LReg 0)],
                LCall [(4, LI64)] (LSymbol "third") [(LI64, LReg 2), (LI64, LReg 3)],
                LBin 5 LI64 LAdd (LReg 4) (LImm 1)
              ]
              (LRet [LReg 5])
          ]
      sameSites xs ys = case (xs, ys) of
        ([], []) -> True
        (a : more, b : rest) -> IS.size a == IS.size b && IS.isSubsetOf a b && sameSites more rest
        _ -> False
      checkSites cc fn loop = case Select.selectFunction fn of
        Left _ -> False
        Right mfn -> case Dense.prepareWithPeers cc strictPol mfn of
          Just (Dense.DenseWithPeers _ _ _ _ Nothing) -> loop
          Just (Dense.DenseWithPeers _ _ _ _ (Just sites)) ->
            let oracle = Alloc.callSiteLiveThrough mfn
                same label xs = case IM.lookup label oracle of
                  Just ys -> sameSites xs ys
                  Nothing -> False
                expected = [IS.singleton 0, IS.singleton 2, IS.empty]
             in L.not loop
                  && IM.size sites
                  == IM.size oracle
                  && IM.allWithKey same sites
                  && sameSites (IM.findWithDefault [] 0 sites) expected
          Nothing -> False
      -- 7. Dense prepareWithPeers + allocateOrderedWithPeers verified valid on both ABIs.
      checkPeersValid cc fn = case Select.selectFunction fn of
        Left _ -> False
        Right mfn -> case Dense.prepareWithPeers cc strictPol mfn of
          Nothing -> False
          Just (Dense.DenseWithPeers live@(Alloc.Ranges _ cross) sorted _ peers _) ->
            let aDense = Alloc.allocateOrderedWithPeers cc sorted cross peers
                aSparse = Alloc.allocateOrderedWithPeers cc sorted cross (Alloc.collectSparsePeers mfn)
             in L.not (isLeft (Verify.verifyAllocation cc live aDense))
                  && L.not (isLeft (Verify.verifyAllocation cc live aSparse))
      peersOk =
        L.all (\cc -> checkSites cc calls False && checkSites cc fnLoopCrossings True) [ABISysV64, ABIWin64]
          && L.all
            (\fn -> checkPeersValid ABISysV64 fn && checkPeersValid ABIWin64 fn)
            [fnPr6cTwoTierHints, fnPr6cLoopCoalesce, fnPr6cWarHazard, fnPr6cSwapHazard, fnPr6cOvfImmOr1]
   in if L.not twoTierOk
        then Left "PR-6C twoTierOk failed"
        else
          if L.not coalesceOk
            then Left "PR-6C coalesceOk failed"
            else
              if L.not fieldSelfOk
                then Left "PR-6C fieldSelfOk failed"
                else
                  if L.not (tagNarrowOk ABISysV64 && tagNarrowOk ABIWin64)
                    then Left "PR-6C tagNarrowOk failed"
                    else
                      if L.not (ovfOrOk ABISysV64 && ovfOrOk ABIWin64)
                        then Left "PR-6C ovfOrOk failed"
                        else
                          if L.not redundantTestOk
                            then Left "PR-6C redundantTestOk failed"
                            else
                              if L.not peersOk
                                then Left "PR-6C peersOk failed"
                                else Right ()

-- PR-6D regression & contract fixtures:
--   1. XOrMRIdx 5-insn nursery bump tail (fnBumpBatch).
--   2. 64-bit Alu MAdd -> XLeaIdx & AluImm MSub -> XLea (with -2^31 & i32 guards).
--   3. Load-bridged SelectVal fusion (mlf.apply.1 pattern).
--   4. Left-immediate commutation in comparison (1 < x) & binary (3 * x).
--   5. Direct ShiftVar in-place & alias-safe fallback.
--   6. BranchOverflow peer coalescing (sub $1 + add_overflow SmallInt fast path).
fnPr6dLeaAddSub :: LowFunction
fnPr6dLeaAddSub =
  LowFunction
    "pr6d_lea_add_sub"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 2 LI64 LAdd (LReg 0) (LReg 1),
          LBin 3 LI64 LSub (LReg 0) (LImm 2),
          LBin 4 LI64 LSub (LReg 1) (LImm (0 - 2147483648)),
          LBin 5 LI64 LAdd (LReg 2) (LReg 3),
          LBin 6 LI64 LAdd (LReg 5) (LReg 4),
          LBin 7 LI64 LAdd (LReg 6) (LReg 0),
          LBin 8 LI64 LAdd (LReg 7) (LReg 1)
        ]
        (LRet [LReg 8])
    ]

fnPr6dLoadSelect :: LowFunction
fnPr6dLoadSelect =
  LowFunction
    "pr6d_load_select"
    True
    [(0, LPtr)]
    [LPtr]
    [ LowBlock
        0
        []
        [ LLoad 1 LI16 (LReg 0) (0 - 6),
          LCmp 2 LI16 LNe (LReg 1) (LImm 0),
          LLoad 3 LPtr (LReg 0) 8,
          LSelect 4 LPtr (LReg 2) (LReg 0) (LReg 3)
        ]
        (LRet [LReg 4])
    ]

fnPr6dLeftImm :: LowFunction
fnPr6dLeftImm =
  LowFunction
    "pr6d_left_imm"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCmp 2 LI64 LSLt (LImm 1) (LReg 0),
          LBin 3 LI64 LMul (LImm 3) (LReg 1),
          LBin 4 LI64 LAdd (LImm 7) (LReg 3),
          LSelect 5 LI64 (LReg 2) (LReg 4) (LReg 0)
        ]
        (LRet [LReg 5])
    ]

fnPr6dSmallIntAdd :: LowFunction
fnPr6dSmallIntAdd =
  LowFunction
    "pr6d_smallint_add"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 2 LI64 LSub (LReg 1) (LImm 1),
          LOverflow 3 4 LAdd (LReg 0) (LReg 2)
        ]
        (LBranch (LReg 4) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock
        1
        []
        [ LCall [(5, LI64)] (LSymbol "mlf_add_int") [(LI64, LReg 0), (LI64, LReg 1)]
        ]
        (LRet [LReg 5]),
      LowBlock 2 [] [] (LRet [LReg 3])
    ]

fnPr6dShiftDirect :: LowFunction
fnPr6dShiftDirect =
  LowFunction
    "pr6d_shift_direct"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 2 LI64 LShl (LReg 0) (LReg 1)
        ]
        (LRet [LReg 2])
    ]

fnPr6dTagSmallInt :: LowFunction
fnPr6dTagSmallInt =
  LowFunction
    "pr6d_tag_smallint"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 2 LI64 LShl (LReg 0) (LImm 1),
          LBin 3 LI64 LOr (LReg 2) (LImm 1),
          LBin 4 LI64 LShl (LReg 1) (LImm 1),
          LBin 5 LI64 LAdd (LReg 4) (LImm 7),
          LBin 6 LI64 LAdd (LReg 3) (LReg 5),
          LBin 7 LI64 LShl (LReg 0) (LImm 1),
          LBin 8 LI64 LAdd (LReg 6) (LReg 7),
          LBin 9 LI64 LAdd (LReg 8) (LReg 0)
        ]
        (LRet [LReg 9])
    ]

checkPr6dContracts :: Either String ()
checkPr6dContracts =
  let noPriv _ = Nothing
      isOrMRIdx i = case i of
        XOrMRIdx (R 10) (R 1) 8 0 (R 11) -> True
        _ -> False
      isOrMR i = case i of
        XOrMR _ _ _ -> True
        _ -> False
      isLeaIdx i = case i of
        XLeaIdx _ _ _ 1 0 -> True
        _ -> False
      isLeaNeg2 i = case i of
        XLea _ _ d -> d == 0 - 2
        _ -> False
      isSubMin32 i = case i of
        XSubI _ n -> n == 0 - 2147483648
        _ -> False
      isSetCC i = case i of
        XSetCC _ _ -> True
        _ -> False
      isCmov i = case i of
        XCmov _ _ _ -> True
        _ -> False
      isCmpImm1 i = case i of
        XCmpI _ 1 -> True
        _ -> False
      isImul3 i = case i of
        XImulI _ _ 3 -> True
        _ -> False
      isShlCLOn r i = case i of
        XShlCL (R n) -> n == r
        _ -> False
      bumpOk cc = case Lower.lowerFunction cc noPriv fnBumpBatch of
        Right code -> L.any isOrMRIdx code && L.not (L.any isOrMR code)
        Left _ -> False
      leaAddSubOk cc = case Lower.lowerFunction cc noPriv fnPr6dLeaAddSub of
        Right code -> L.any isLeaIdx code && L.any isLeaNeg2 code && L.any isSubMin32 code
        Left _ -> False
      loadSelectOk cc = case Lower.lowerFunction cc noPriv fnPr6dLoadSelect of
        Right code -> L.any isCmov code && L.not (L.any isSetCC code)
        Left _ -> False
      leftImmOk cc = case Lower.lowerFunction cc noPriv fnPr6dLeftImm of
        Right code -> L.any isCmpImm1 code && L.any isImul3 code
        Left _ -> False
      shiftDirectOk cc = case Lower.lowerFunction cc noPriv fnPr6dShiftDirect of
        Right code -> L.not (L.any (isShlCLOn 10) code) && L.any (\i -> case i of XShlCL _ -> True; _ -> False) code
        Left _ -> False
      -- Verify alias-safe ShiftVar when amt is assigned to d's register.
      shiftAliasOk =
        let alloc = Alloc.Allocation (Alloc.Sparse (IM.fromList [(0, Alloc.GP 7), (1, Alloc.GP 0), (2, Alloc.GP 0)])) 0 0 0
            env = Moves.Env ABISysV64 alloc (Frame.emptyFrame ABISysV64 []) Nothing
            code = Lower.lowerShiftVar env MShl (VInt 2) (VInt 0) (VInt 1)
         in L.any (isShlCLOn 10) code
      smallIntOk cc = case Lower.lowerFunction cc noPriv fnPr6dSmallIntAdd of
        Right code -> L.any (\i -> case i of XLea _ _ d -> d == 0 - 1; _ -> False) code
        Left _ -> False
      -- Already-saved callee-saved coalescing reuses RBX (already in saved) with zero new saves.
      savedCopyOk =
        let pres = Alloc.preserved ABISysV64
            allowed = Alloc.general ABISysV64
            st0 = Alloc.Assignment [] Alloc.NoSpills (Alloc.bit 3) 0 (Alloc.Bank allowed []) (Alloc.Bank (Alloc.simd ABISysV64) [])
            st1 = Alloc.assignIntervalHinted pres 0 allowed (Alloc.bit 3) st0 (Alloc.Entry 1 (Alloc.Interval 0 5 False 1 0))
            st2 = Alloc.assignIntervalHinted pres 0 allowed (Alloc.bit 12) st0 (Alloc.Entry 2 (Alloc.Interval 0 5 False 1 0))
            picked r st = case st of
              Alloc.Assignment ((_, Alloc.GP n) : _) Alloc.NoSpills s 0 _ _ -> n == r && s == Alloc.bit 3
              _ -> False
         in picked 3 st1 && picked 0 st2
      stackVerifyOk =
        L.not (isLeft (Verify.verifyStack ABISysV64 [XOrMRIdx r10 rcx 8 0 r11, XRet]))
          && L.not (isLeft (Verify.verifyStack ABIWin64 [XOrMRIdx r10 rcx 8 0 r11, XRet]))
      tagSmallIntOk cc = case Lower.lowerFunction cc noPriv fnPr6dTagSmallInt of
        Right code ->
          L.any (\i -> case i of XLeaIdx _ _ _ 1 1 -> True; _ -> False) code
            && L.any (\i -> case i of XLeaIdx _ _ _ 1 7 -> True; _ -> False) code
            && L.any (\i -> case i of XLeaIdx _ _ _ 1 0 -> True; _ -> False) code
            && L.not (L.any (\i -> case i of XShlI _ 1 -> True; _ -> False) code)
        Left _ -> False
      subRhsAliasOk =
        let alloc = Alloc.Allocation (Alloc.Sparse (IM.fromList [(0, Alloc.GP 7), (1, Alloc.GP 0), (2, Alloc.GP 0)])) 0 0 0
            env = Moves.Env ABISysV64 alloc (Frame.emptyFrame ABISysV64 []) Nothing
            code = Lower.lowerAlu env MSub (VInt 2) (VInt 0) (VInt 1)
         in case code of
              [XNeg (R 0), XAdd (R 0) (R 7)] -> True
              _ -> False
      -- Layout.fallthrough preserves SlotState across unreferenced fallthrough
      -- XLabel 1 while clearing SlotState across branch-targeted XLabel 2.
      fallthroughLabelSlotOk =
        let stream =
              [ XStore 64 r10 rsp 16,
                XTestI r10 1,
                XJcc CE 9,
                XJmp 1,
                XLabel 1,
                XLoad 64 r10 rsp 16,
                XJmp 2,
                XLabel 2,
                XLoad 64 r10 rsp 16,
                XRet,
                XLabel 9,
                XStoreImm 64 rsp 16 0,
                XJmp 2
              ]
            out = Layout.fallthrough stream
            countLoads xs = L.length (L.filter (\i -> case i of XLoad 64 (R 10) (R 4) 16 -> True; _ -> False) xs)
         in countLoads out == 1
   in if L.not (bumpOk ABISysV64 && bumpOk ABIWin64)
        then Left "PR-6D bumpOk failed"
        else
          if L.not (leaAddSubOk ABISysV64 && leaAddSubOk ABIWin64)
            then Left "PR-6D leaAddSubOk failed"
            else
              if L.not (loadSelectOk ABISysV64 && loadSelectOk ABIWin64)
                then Left "PR-6D loadSelectOk failed"
                else
                  if L.not (leftImmOk ABISysV64 && leftImmOk ABIWin64)
                    then Left "PR-6D leftImmOk failed"
                    else
                      if L.not (shiftDirectOk ABISysV64 && shiftDirectOk ABIWin64 && shiftAliasOk)
                        then Left "PR-6D shiftDirectOk failed"
                        else
                          if L.not (smallIntOk ABISysV64 && smallIntOk ABIWin64)
                            then Left "PR-6D smallIntOk failed"
                            else
                              if L.not (savedCopyOk && stackVerifyOk)
                                then Left "PR-6D savedCopyOk/stackVerifyOk failed"
                                else
                                  if L.not (tagSmallIntOk ABISysV64 && tagSmallIntOk ABIWin64 && subRhsAliasOk && fallthroughLabelSlotOk)
                                    then Left "PR-6D L2-Codegen contracts failed"
                                    else Right ()

-- #702 Stage 3B: Volatile LF64 private dual-return fixtures & ABI contracts.
stage3bPrivateDualTypes :: String -> Maybe [LowType]
stage3bPrivateDualTypes sym =
  L.lookup
    eqString
    sym
    [ ("mlf.parts.pair", [LI64, LGc]),
      ("mlf.parts.swap_ff", [LF64, LF64]),
      ("mlf.parts.lit_ff", [LF64, LF64]),
      ("mlf.parts.gc_f", [LGc, LF64]),
      ("mlf.parts.f_gc", [LF64, LGc]),
      ("mlf.parts.tail_true_ff", [LF64, LF64]),
      ("mlf.parts.tail_demote_ff", [LF64, LF64])
    ]

fnPrivDualSwapFF :: LowFunction
fnPrivDualSwapFF =
  LowFunction
    "mlf.parts.swap_ff"
    False
    [(0, LF64), (1, LF64)]
    [LF64, LF64]
    [LowBlock 0 [] [] (LRet [LReg 1, LReg 0])]

fnPrivDualLitFF :: LowFunction
fnPrivDualLitFF =
  LowFunction
    "mlf.parts.lit_ff"
    False
    [(0, LI64)]
    [LF64, LF64]
    [ LowBlock 0 [] [LCmp 1 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LBits 0, LBits (shiftLInt 1 63)]),
      LowBlock 2 [] [LCmp 2 LI64 LEq (LReg 0) (LImm 1)] (LBranch (LReg 2) (LowEdge 3 []) (LowEdge 4 [])),
      LowBlock 3 [] [] (LRet [LBits 1, LBits 0x7ff8000000003c51]),
      LowBlock 4 [] [] (LRet [LBits 0x7ff0000000000000, LBits (orInt (shiftLInt 1 63) 0x7ff0000000000000)])
    ]

fnPrivDualGcF :: LowFunction
fnPrivDualGcF =
  LowFunction
    "mlf.parts.gc_f"
    False
    [(0, LGc), (1, LF64)]
    [LGc, LF64]
    [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]

fnPrivDualFGc :: LowFunction
fnPrivDualFGc =
  LowFunction
    "mlf.parts.f_gc"
    False
    [(0, LF64), (1, LGc)]
    [LF64, LGc]
    [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]

-- Receives [LGc, LF64] and holds both live across mlf_gc_collect (MSM1 check).
fnCallPrivDualFF :: LowFunction
fnCallPrivDualFF =
  LowFunction
    "call_priv_dual_ff"
    True
    [(0, LGc), (1, LF64)]
    [LGc]
    [ LowBlock
        0
        []
        [ LCall [(3, LGc), (4, LF64)] (LSymbol "mlf.parts.gc_f") [(LGc, LReg 0), (LF64, LReg 1)],
          LCall [] (LSymbol "mlf_gc_collect") [],
          LUnary 5 LI64 (LBitcast LF64) (LReg 4),
          LCmp 6 LI64 LNe (LReg 5) (LImm 0),
          LSelect 7 LGc (LReg 6) (LReg 3) (LImm 1)
        ]
        (LRet [LReg 7])
    ]

-- DeferSingle transient frame calling private [LF64, LF64] with 2 live-through LF64s.
fnDeferPrivDualFF :: LowFunction
fnDeferPrivDualFF =
  LowFunction
    "defer_priv_dual_ff"
    True
    [(0, LF64), (1, LF64), (2, LI64)]
    [LF64]
    [ LowBlock 0 [] [LCmp 3 LI64 LEq (LReg 2) (LImm 0)] (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock
        1
        []
        [ LCall [(4, LF64), (5, LF64)] (LSymbol "mlf.parts.swap_ff") [(LF64, LReg 0), (LF64, LReg 1)],
          LBin 6 LF64 LFAdd (LReg 4) (LReg 0),
          LBin 7 LF64 LFAdd (LReg 6) (LReg 5),
          LBin 8 LF64 LFAdd (LReg 7) (LReg 1)
        ]
        (LRet [LReg 8]),
      LowBlock 2 [] [] (LRet [LReg 0])
    ]

-- Non-deferred frame mixing cold FP caller-save (mlf_lt_int, mask /= 0) with private [LF64, LF64].
fnColdFPPrivDual :: LowFunction
fnColdFPPrivDual =
  LowFunction
    "cold_fp_priv_dual"
    True
    [(0, LF64), (1, LF64), (2, LI64)]
    [LF64]
    [ LowBlock
        0
        []
        [ LAlloca 10 32 16,
          LStore LF64 (LReg 0) (LReg 10) 0,
          LCmp 3 LI64 LEq (LReg 2) (LImm 0)
        ]
        (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock
        1
        []
        [ LCall [(4, LF64), (5, LF64)] (LSymbol "mlf.parts.swap_ff") [(LF64, LReg 0), (LF64, LReg 1)],
          LCall [(6, LF64)] (LSymbol "mlf_lt_int") [(LF64, LReg 4), (LF64, LReg 5)],
          LBin 7 LF64 LFAdd (LReg 4) (LReg 5),
          LBin 8 LF64 LFAdd (LReg 7) (LReg 6)
        ]
        (LRet [LReg 8]),
      LowBlock 2 [] [] (LRet [LReg 0])
    ]

fnTailTruePrivDualFF :: LowFunction
fnTailTruePrivDualFF =
  LowFunction
    "mlf.parts.tail_true_ff"
    False
    [(0, LF64), (1, LF64)]
    [LF64, LF64]
    [LowBlock 0 [] [] (LTail (LSymbol "mlf.parts.swap_ff") [(LF64, LReg 0), (LF64, LReg 1)])]

fnTailDemoteAllocaFF :: LowFunction
fnTailDemoteAllocaFF =
  LowFunction
    "mlf.parts.tail_demote_ff"
    False
    [(0, LF64), (1, LF64)]
    [LF64, LF64]
    [ LowBlock
        0
        []
        [LAlloca 10 32 16, LStore LF64 (LReg 0) (LReg 10) 0]
        (LTail (LSymbol "mlf.parts.swap_ff") [(LF64, LReg 0), (LF64, LReg 1)])
    ]

-- Forces stack-spilled LF64 values across private [LF64, LF64] call on both SysV64 & Win64.
fnSpillPrivDualFF :: LowFunction
fnSpillPrivDualFF =
  let loads = L.map (\i -> LLoad (10 + i) LF64 (LReg 0) (8 * i)) (L.range 0 15)
      sumRest i prev acc =
        if i > 15
          then (L.reverse acc, prev)
          else
            let next = 40 + i
             in sumRest (i + 1) next (LBin next LF64 LFAdd (LReg prev) (LReg (10 + i)) : acc)
   in case sumRest 0 32 [] of
        (adds, total) ->
          LowFunction
            "spill_priv_dual_ff"
            True
            [(0, LPtr)]
            [LF64]
            [ LowBlock
                0
                []
                ( L.concat
                    [ loads,
                      [ LCall [(30, LF64), (31, LF64)] (LSymbol "mlf.parts.swap_ff") [(LF64, LReg 10), (LF64, LReg 11)],
                        LBin 32 LF64 LFAdd (LReg 30) (LReg 31)
                      ],
                      adds
                    ]
                )
                (LRet [LReg total])
            ]

checkStage3bDualFPContracts :: Either String ()
checkStage3bDualFPContracts =
  let pol = Verify.StrictReturns stage3bPrivateDualTypes
      usesXmm n inst = case inst of
        XMovSD d a -> regMatch n d || regMatch n a
        _ -> False
      regMatch n r = case r of
        XMM k -> k == n
        _ -> False
      swapOk cc scratchIdx = case Lower.lowerFunction cc stage3bPrivateDualTypes fnPrivDualSwapFF of
        Left _ -> False
        Right ops ->
          L.any (usesXmm scratchIdx) ops
            && ( case cc of
                   ABIWin64 -> L.not (L.any Verify.writesWin64NonVolXMM ops)
                   ABISysV64 -> True
               )
      deferSysvOk = case Select.selectFunction fnDeferPrivDualFF of
        Left _ -> False
        Right m -> case Lower.assignMachineWith ABISysV64 pol m of
          Right (Lower.Assigned _ (Lower.Plan _ normal _ transient)) ->
            Frame.frameSize normal
              == 0
              && case IM.lookup 1 transient of
                Just [tmp] -> case Frame.frameFP tmp of
                  LS.FPSaves _ mask _ -> mask /= 0
                _ -> False
          _ -> False
      deferWin64Ok = case Select.selectFunction fnDeferPrivDualFF of
        Left _ -> False
        Right m -> case Lower.assignMachineWith ABIWin64 pol m of
          Right (Lower.Assigned _ (Lower.Plan _ _ _ transient)) -> IM.null transient
          _ -> False
      coldMixOk cc = case Select.selectFunction fnColdFPPrivDual of
        Left _ -> False
        Right m -> case Lower.assignMachineWith cc pol m of
          Right (Lower.Assigned _ (Lower.Plan _ normal _ transient)) ->
            IM.null transient
              && case Frame.frameFP normal of
                LS.FPSaves _ _ masks -> case IM.lookup 1 masks of
                  Just [0, m1] -> m1 /= 0
                  _ -> False
          _ -> False
      tailTrueOk cc = case Lower.lowerFunction cc stage3bPrivateDualTypes fnTailTruePrivDualFF of
        Right ops ->
          L.any (\i -> case i of XJmpSym s -> eqString s "mlf.parts.swap_ff"; _ -> False) ops
            && L.not (L.any (\i -> case i of XCallSym _ -> True; _ -> False) ops)
        Left _ -> False
      tailDemoteOk cc = case Lower.lowerFunction cc stage3bPrivateDualTypes fnTailDemoteAllocaFF of
        Right ops ->
          L.any (\i -> case i of XCallSym s -> eqString s "mlf.parts.swap_ff"; _ -> False) ops
            && L.any (\i -> case i of XRet -> True; _ -> False) ops
        Left _ -> False
      spillOk cc = case Select.selectFunction fnSpillPrivDualFF of
        Left _ -> False
        Right m -> case Lower.assignMachineWith cc pol m of
          Right (Lower.Assigned _ (Lower.Plan (Alloc.Allocation _ slots _ _) _ _ _)) -> slots > 0
          _ -> False
   in if L.not (swapOk ABISysV64 15 && swapOk ABIWin64 5)
        then Left "Stage 3B XMM0<->XMM1 swap scratch check failed"
        else
          if L.not (deferSysvOk && deferWin64Ok)
            then Left "Stage 3B DeferSingle private dual-return FP check failed"
            else
              if L.not (coldMixOk ABISysV64 && coldMixOk ABIWin64)
                then Left "Stage 3B cold FP caller-save private dual-return check failed"
                else
                  if L.not (tailTrueOk ABISysV64 && tailTrueOk ABIWin64 && tailDemoteOk ABISysV64 && tailDemoteOk ABIWin64)
                    then Left "Stage 3B private dual-return true/demoted tail check failed"
                    else
                      if L.not (spillOk ABISysV64 && spillOk ABIWin64)
                        then Left "Stage 3B spilled LF64 dual-return check failed"
                        else Right ()

-- (LowFunction, expectDenseHit, useOptInPair)
commonFunctions :: [(LowFunction, Bool, Bool)]
commonFunctions =
  [ (fnPrivDual, True, False),
    (fnPrivDualSwapFF, True, False),
    (fnPrivDualLitFF, True, False),
    (fnPrivDualGcF, True, False),
    (fnPrivDualFGc, True, False),
    (fnCallPrivDualFF, True, False),
    (fnDeferPrivDualFF, True, False),
    (fnColdFPPrivDual, True, False),
    (fnTailTruePrivDualFF, True, False),
    (fnTailDemoteAllocaFF, True, False),
    (fnSpillPrivDualFF, True, False),
    (fnPr6dLeaAddSub, True, False),
    (fnPr6dLoadSelect, True, False),
    (fnPr6dLeftImm, True, False),
    (fnPr6dSmallIntAdd, True, False),
    (fnPr6dShiftDirect, True, False),
    (fnPr6dTagSmallInt, True, False),
    (fnPr6cTwoTierHints, True, False),
    (fnPr6cLoopCoalesce, True, False),
    (fnPr6cSelfCopyDrop, True, False),
    (fnPr6cWarHazard, True, False),
    (fnPr6cSwapHazard, True, False),
    (fnPr6cReverseSelfCopies, False, False),
    (fnPr6cTagLoad4095, True, False),
    (fnPr6cTagLoad65535, True, False),
    (fnPr6cTagLoadMultiUse, True, False),
    (fnPr6cTagLoadWideMask, True, False),
    (fnPr6cTagLoadDispMax, True, False),
    (fnPr6cOvfImmOr1, True, False),
    (fnPr6cOvfOr1TransitiveLive, True, False),
    (fnPrB3d2BranchOverflowLiveInOverflow, True, False),
    (fnRbpSixLive, True, False),
    (fnStoreImmCases, True, False),
    (fnPrB3d2ZeroConst, True, False),
    (fnPrB3d2OverflowImm, True, False),
    (fnPrB3d2BranchOverflowAdd, True, False),
    (fnPrB3d2BranchOverflowImm, True, False),
    (fnPrB3d2BranchOverflowSubMin, True, False),
    (fnPrB3d2BranchOverflowUnfused, True, False),
    (fnPrB3d2TagDiamondUnshared, True, False),
    (fnPrB3d2TagDiamondShared, True, False),
    (fnPrB3d2SelectAliases, True, False),
    (fnPrB3d2RedirectCases, True, False),
    (fnPrB3d2DeferredNoRedirect, True, False),
    (fnPrB3d2AllocaEdgeDense, True, False),
    (fnPrB3d2AllocaEdgeSparse, False, False),
    (fnPrB3d2OverflowFlagSecondUse, True, False),
    (fnPrB3d2BranchOverflowInverted, True, False),
    (fnPrB3d2BranchOverflowNormalFall, True, False),
    (fnCallPrivDual, True, False),
    (fnDivRem, True, False),
    (fnDivRem32, True, False),
    (fnShiftVar, True, False),
    (fnBumpBatch, True, False),
    (fnFloatEq, True, False),
    (fnFloatLt, True, False),
    (fnFloatArithSelect, True, False),
    (fnExcessFP, True, False),
    (fnBitsSwitch, True, False),
    (fnLoopCrossings, True, False),
    (fnMixedCycles, True, False),
    (fnIndirectSwap, True, False),
    (fnTailStackTrue, True, False),
    (fnTailStackFallback, True, False),
    (fnCallsAllocaSpills, True, False),
    (fnDeferredSingle, True, False),
    (fnSelfTail, True, False),
    (fnSparseFallback, False, False),
    (fnBigSwitch200, True, False),
    (fnLongChain500, True, False),
    (fnManyArgs24, True, False),
    (fnManyParams64, True, False),
    (fnSelfTailRotate16, True, False),
    (fnMultiBackedge, True, False),
    (fnSparseManyParams, False, False)
  ]

sysvFunctions :: [(LowFunction, Bool, Bool)]
sysvFunctions = (fnSysvDual, True, True) : commonFunctions

win64Functions :: [(LowFunction, Bool, Bool)]
win64Functions =
  L.append
    [ (fnWin64Frame4088, True, False),
      (fnWin64Frame4096, True, False),
      (fnWin64Frame8200, True, False),
      (fnWin64Frame16392, True, False)
    ]
    commonFunctions

lowerAndEncode :: CallingConv -> String -> (LowFunction, Bool, Bool) -> Either String (String, F.Code)
lowerAndEncode cc prefix (fn@(LowFunction name _ _ _ _), expectDense, optIn) =
  let policy = if optIn then Verify.OptInPublicPair else Verify.StrictReturns stage3bPrivateDualTypes
   in case checkDenseParity cc policy expectDense fn of
        Left err -> Left (prefix ++ name ++ ": " ++ err)
        Right () -> case Lower.lowerPositionedWith cc policy fn of
          Left err -> Left (prefix ++ name ++ ": " ++ err)
          Right pos -> case F.encodePositioned F.emptyCode pos of
            Left err -> Left (prefix ++ name ++ ": " ++ err)
            Right code -> Right (prefix ++ name, code)

runAll :: Either String [(String, F.Code)]
runAll =
  if L.not checkVerifyContracts
    then Left "MachineVerify negative contract checks failed"
    else
      if L.not checkPrB3d2Contracts
        then Left "PR-B3d-2 contract checks failed"
        else case checkPr6cContracts of
          Left err -> Left err
          Right () -> case checkPr6dContracts of
            Left err -> Left err
            Right () -> case checkStage3bDualFPContracts of
              Left err -> Left err
              Right () -> case L.mapM (lowerAndEncode ABISysV64 "sysv_") sysvFunctions of
                Left err -> Left err
                Right a -> case L.mapM (lowerAndEncode ABIWin64 "win64_") win64Functions of
                  Left err -> Left err
                  Right b -> Right (L.append a b)
