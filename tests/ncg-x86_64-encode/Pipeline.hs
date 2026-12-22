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
import qualified Bootstrap.NCG.X86_64.Alloc as Alloc
import qualified Bootstrap.NCG.X86_64.AllocDense as Dense
import qualified Bootstrap.NCG.X86_64.Fixup as F
import qualified Bootstrap.NCG.X86_64.Frame as Frame
import qualified Bootstrap.NCG.X86_64.Lower as Lower
import qualified Bootstrap.NCG.X86_64.LowerMoves as Moves
import Bootstrap.NCG.X86_64.Machine
import qualified Bootstrap.NCG.X86_64.MachineVerify as Verify
import Bootstrap.NCG.X86_64.Physical
import qualified Bootstrap.NCG.X86_64.Select as Select
import Bootstrap.Native.LowIR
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

-- Public single-return wrapper calling private dual-word worker directly.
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
          LBin 5 LI64 LAdd (LReg 2) (LReg 4)
        ]
        (LRet [LReg 5])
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
      -- P2-1 signature mismatch negative cases:
      -- (a) private dual-return definition not declared in unit table
      -- (b) private dual-return definition with non-word shape [LI64, LF64]
      -- (c) private dual-return definition shape [LGc, LGc] disagreeing with declared [LI64, LGc]
      -- (d) direct dual-return call to declared symbol with mismatched result type [LI64, LF64]
      -- (e) direct dual-return tail to declared symbol with mismatched return type [LGc, LGc]
      fnBadPrivFloatDef =
        LowFunction
          "mlf.parts.bad_fp"
          False
          [(0, LI64), (1, LF64)]
          [LI64, LF64]
          [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
      badFloatDecl name = if eqString name "mlf.parts.bad_fp" then Just [LI64, LF64] else isPair name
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
        isLeft (Lower.lowerFunction ABISysV64 isPair fnIndDualCall)
          && isLeft (Lower.lowerFunction ABIWin64 isPair fnIndDualCall)
          && isLeft (Lower.lowerFunctionOptInPair ABISysV64 fnIndDualCall)
          && isLeft (Lower.lowerFunctionOptInPair ABIWin64 fnIndDualCall)
          && isLeft (Lower.lowerFunction ABISysV64 isPair fnIndDualTail)
          && isLeft (Lower.lowerFunction ABIWin64 isPair fnIndDualTail)
          && isLeft (Lower.lowerFunctionOptInPair ABISysV64 fnIndDualTail)
          && isLeft (Lower.lowerFunctionOptInPair ABIWin64 fnIndDualTail)
          && isLeft (Lower.lowerFunction ABISysV64 isPair fnUnverifiedDualCall)
          && isLeft (Lower.lowerFunction ABIWin64 isPair fnUnverifiedDualCall)
          && isLeft (Lower.lowerFunction ABISysV64 noPriv fnPrivDual)
          && isLeft (Lower.lowerFunction ABIWin64 noPriv fnPrivDual)
          && isLeft (Lower.lowerFunction ABISysV64 badFloatDecl fnBadPrivFloatDef)
          && isLeft (Lower.lowerFunction ABIWin64 badFloatDecl fnBadPrivFloatDef)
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
      allocGP r saved = Alloc.Allocation (Alloc.Sparse (IM.fromList [(0, Alloc.GP r)])) 0 saved
      allocFP r = Alloc.Allocation (Alloc.Sparse (IM.fromList [(0, Alloc.FP r)])) 0 0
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
              Frame.transientSavedMask ABISysV64 [] (Frame.Frame ABISysV64 [] 8 0 IM.empty 0 True)
            ]
          && L.not (isLeft (Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False [XPush rbp, XPop rbp, XRet]))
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
            alloc = Alloc.Allocation homes 2 0
            frame = Frame.Frame cc [] 48 32 IM.empty 0 True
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

-- (LowFunction, expectDenseHit, useOptInPair)
commonFunctions :: [(LowFunction, Bool, Bool)]
commonFunctions =
  [ (fnPrivDual, True, False),
    (fnRbpSixLive, True, False),
    (fnStoreImmCases, True, False),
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
  let privateDualTypes sym = if eqString sym "mlf.parts.pair" then Just [LI64, LGc] else Nothing
      policy = if optIn then Verify.OptInPublicPair else Verify.StrictReturns privateDualTypes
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
    else case L.mapM (lowerAndEncode ABISysV64 "sysv_") sysvFunctions of
      Left err -> Left err
      Right a -> case L.mapM (lowerAndEncode ABIWin64 "win64_") win64Functions of
        Left err -> Left err
        Right b -> Right (L.append a b)
