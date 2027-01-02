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

import qualified Bootstrap.Host as Host
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as Map
import qualified Bootstrap.NCG as NCG
import qualified Bootstrap.NCG.Arm64.Alloc as A
import qualified Bootstrap.NCG.Arm64.AllocDense as Dense
import qualified Bootstrap.NCG.Arm64.Encode as AEncode
import qualified Bootstrap.NCG.Arm64.Fixup as F
import qualified Bootstrap.NCG.Arm64.Frame as Frame
import qualified Bootstrap.NCG.Arm64.Layout as Layout
import Bootstrap.NCG.Arm64.Lower
import qualified Bootstrap.NCG.Arm64.LowerMoves as LowerMoves
import Bootstrap.NCG.Arm64.Physical
import qualified Bootstrap.NCG.Arm64.Profile as Profile
import qualified Bootstrap.NCG.Arm64.Select as Select
import qualified Bootstrap.NCG.Binary as Bin
import qualified Bootstrap.NCG.COFF as COFF
import qualified Bootstrap.NCG.Defer as Defer
import qualified Bootstrap.NCG.ELF as ELF
import qualified Bootstrap.NCG.LinearScan as LS
import Bootstrap.NCG.MachO
import qualified Bootstrap.NCG.Machine as M
import qualified Bootstrap.NCG.MachineVerify as V
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.StackMap as SM
import qualified Bootstrap.NCG.X86_64.Alloc as X86Alloc
import qualified Bootstrap.NCG.X86_64.AllocDense as X86Dense
import qualified Bootstrap.NCG.X86_64.Encode as X86Encode
import qualified Bootstrap.NCG.X86_64.Fixup as X86Fixup
import qualified Bootstrap.NCG.X86_64.Frame as X86Frame
import qualified Bootstrap.NCG.X86_64.Layout as X86Layout
import qualified Bootstrap.NCG.X86_64.Lower as X86Lower
import qualified Bootstrap.NCG.X86_64.LowerMoves as X86Moves
import qualified Bootstrap.NCG.X86_64.Machine as X86Machine
import qualified Bootstrap.NCG.X86_64.MachineVerify as X86Verify
import qualified Bootstrap.NCG.X86_64.Physical as X64
import qualified Bootstrap.NCG.X86_64.Profile as X86Profile
import qualified Bootstrap.NCG.X86_64.Select as X86Select
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Runtime as NativeRuntime
import qualified Bootstrap.Native.Specialize as Specialize
import qualified Bootstrap.Native.Verify as NativeVerify
import qualified Bootstrap.Primitive as Prim
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified IntegerMatrix
import MLF.Primitive

-- The function exercises an external call with a live-through argument,
-- two branch targets and a stack-free local join.
branchCall :: LowFunction
branchCall =
  LowFunction
    "branchCall"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [LCmp 2 LI64 LSLt (LReg 0) (LImm 7)]
        (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock
        1
        []
        [LCall [(3, LI64)] (LSymbol "hostCall") [(LI64, LReg 1), (LI64, LReg 0)]]
        (LJump (LowEdge 3 [LReg 3])),
      LowBlock
        2
        []
        [LBin 4 LI64 LSub (LReg 1) (LImm 23)]
        (LJump (LowEdge 3 [LReg 4])),
      LowBlock
        3
        [(5, LI64)]
        [LBin 6 LI64 LAdd (LReg 5) (LReg 0)]
        (LRet [LReg 6])
    ]

-- The first form preserves NZCV while setting the low bit. The second
-- emits a fresh compare, so the earlier overflow bit must be saved.
taggedAdd :: String -> Bool -> LowFunction
taggedAdd name clobber =
  let v = LReg
      test = LOverflow 2 3 LAdd (v 0) (v 1)
      finish =
        if clobber
          then [LCmp 4 LI64 LSLt (v 2) (LImm 0), LUnary 5 LI64 (LZExt LI1) (v 4)]
          else [LBin 5 LI64 LOr (v 2) (LImm 1)]
   in LowFunction
        name
        True
        [(0, LI64), (1, LI64)]
        [LI64]
        [ LowBlock 0 [] (test : finish) (LBranch (v 3) (LowEdge 1 []) (LowEdge 2 [])),
          LowBlock 1 [] [] (LRet [LImm (0 - 7)]),
          LowBlock 2 [] [] (LRet [v 5])
        ]

exchange :: LowFunction
exchange =
  LowFunction
    "exchange"
    True
    [(0, LI64), (1, LI64), (2, LI64)]
    [LI64]
    [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 0, LReg 1, LReg 2])),
      LowBlock
        1
        [(3, LI64), (4, LI64), (5, LI64)]
        [LCmp 6 LI64 LEq (LReg 5) (LImm 0), LBin 7 LI64 LSub (LReg 5) (LImm 1)]
        (LBranch (LReg 6) (LowEdge 2 [LReg 3]) (LowEdge 1 [LReg 4, LReg 3, LReg 7])),
      LowBlock 2 [(8, LI64)] [] (LRet [LReg 8])
    ]

overflow :: String -> LowBin -> LowFunction
overflow name op =
  LowFunction
    name
    True
    [(0, LI64), (1, LI64)]
    [LI64, LI64]
    [ LowBlock
        0
        []
        [LOverflow 2 3 op (LReg 0) (LReg 1), LUnary 4 LI64 (LZExt LI1) (LReg 3)]
        (LRet [LReg 2, LReg 4])
    ]

overflowOut :: String -> LowBin -> LowFunction
overflowOut name op =
  LowFunction
    name
    True
    [(0, LI64), (1, LI64), (5, LPtr)]
    [LI64]
    [ LowBlock
        0
        []
        [ LOverflow 2 3 op (LReg 0) (LReg 1),
          LUnary 4 LI64 (LZExt LI1) (LReg 3),
          LStore LI64 (LReg 4) (LReg 5) 0
        ]
        (LRet [LReg 2])
    ]

overflowSelect :: String -> LowBin -> Int -> Bool -> LowFunction
overflowSelect name op n shared =
  let ops = [LOverflow 1 2 op (LReg 0) (LImm n), LSelect 3 LI64 (LReg 2) (LImm 6) (LImm 2)]
      code = if shared then L.snoc ops (LUnary 4 LI64 (LZExt LI1) (LReg 2)) else ops
   in LowFunction
        name
        True
        [(0, LI64)]
        [LI64, LI64]
        [LowBlock 0 [] code (LRet [LReg (if shared then 4 else 1), LReg 3])]

overflowSelectOut :: String -> LowBin -> Int -> Bool -> LowFunction
overflowSelectOut name op n shared =
  let ops = [LOverflow 1 2 op (LReg 0) (LImm n), LSelect 3 LI64 (LReg 2) (LImm 6) (LImm 2)]
      code =
        L.snoc
          (if shared then L.snoc ops (LUnary 4 LI64 (LZExt LI1) (LReg 2)) else ops)
          (LStore LI64 (LReg 3) (LReg 5) 0)
   in LowFunction
        name
        True
        [(0, LI64), (5, LPtr)]
        [LI64]
        [LowBlock 0 [] code (LRet [LReg (if shared then 4 else 1)])]

indices :: Int -> Int -> [Int]
indices n end = if n >= end then [] else n : indices (n + 1) end

stackTypes :: [LowType]
stackTypes =
  L.concat
    [ L.replicate 8 LI64,
      L.replicate 8 LF64,
      [LI8, LI16, LI32, LI64, LF64, LI16, LI8]
    ]

stack :: LowFunction
stack =
  let params = L.mapIndexed (\i ty -> (i, ty)) stackTypes
      pass i ty =
        let source = if i < 8 then 7 - i else if i < 16 then 23 - i else i
         in (ty, LReg source)
   in LowFunction
        "stack"
        True
        params
        [LI64]
        [LowBlock 0 [] [] (LTail (LSymbol "hostStack") (L.mapIndexed pass stackTypes))]

stackFromZero :: LowFunction
stackFromZero =
  let pass i ty = case ty of
        LF64 -> (ty, LBits (doubleToBits (intToDouble (i + 1))))
        _ -> (ty, LImm (i + 1))
   in LowFunction
        "stackFromZero"
        True
        []
        [LI64]
        [LowBlock 0 [] [] (LTail (LSymbol "hostStack") (L.mapIndexed pass stackTypes))]

pressure :: LowFunction
pressure =
  let values = indices 0 32
      prepare i = LBin (10 + i) LI64 LAdd (LReg 1) (LImm (i + 1))
      consume i = LBin (101 + i) LI64 LAdd (LReg (100 + i)) (LReg (10 + i))
      body =
        L.concat
          [ [LAlloca 2 70000 16, LStore LI64 (LReg 1) (LReg 2) 69989],
            L.map prepare values,
            [ LCall [(3, LI64)] (LReg 0) [(LPtr, LReg 2), (LI64, LReg 1)],
              LLoad 4 LI64 (LReg 2) 69989,
              LBin 100 LI64 LAdd (LReg 3) (LReg 4)
            ],
            L.map consume values
          ]
   in LowFunction
        "pressure"
        True
        [(0, LPtr), (1, LI64)]
        [LI64]
        [LowBlock 0 [] body (LRet [LReg 132])]

-- Keep every allocatable GPR busy across the reservation. Each seed
-- is used six times, more often than the raw allocation result.
pressureBump :: Int -> Int -> [LowInst] -> LowFunction
pressureBump bytes mask prefix =
  let values = indices 0 28
      seed i = LBin (10 + i) LI64 LAdd (LReg 0) (LImm (i + 1))
      consume i =
        let n = LReg (10 + i)
         in [ LBin (40 + i) LI64 LAdd n n,
              LBin (140 + i) LI64 LSub n n,
              LBin (170 + i) LI64 LXor n n,
              LBin (200 + i) LI64 LAdd (LReg (140 + i)) (LReg (170 + i)),
              LBin (230 + i) LI64 LAdd (LReg (200 + i)) (LReg (40 + i)),
              LBin (101 + i) LI64 LAdd (LReg (100 + i)) (LReg (230 + i))
            ]
      field off = [LStore LI64 (LImm 268) (LReg 1) off, LStore LI64 (LReg 0) (LReg 1) (off + 8)]
      body = L.concat [prefix, field 0, field 16, [LCopy 100 LI64 (LImm 0)], L.concatMap consume values]
   in LowFunction
        "pressureBump"
        True
        [(0, LI64)]
        [LI64]
        [ LowBlock 0 [] (L.map seed values) (LTryBump bytes mask 2 1),
          LowBlock 1 [] [] (LRet [LImm 0]),
          LowBlock 2 [(1, LPtr)] body (LRet [LReg 128])
        ]

-- Sparse multi-bit bump (bytes=48, mask=5) exercising atomic boundary check at bit 61/62.
sparseBump :: LowFunction
sparseBump =
  LowFunction
    "sparseBump"
    True
    [(0, LI64)]
    [LPtr]
    [ LowBlock 0 [] [] (LTryBump 48 5 1 2),
      LowBlock
        1
        [(1, LPtr)]
        [ LStore LI64 (LImm 41) (LReg 1) 0,
          LStore LI64 (LReg 0) (LReg 1) 8,
          LStore LI64 (LImm 0) (LReg 1) 16,
          LStore LI64 (LImm 0) (LReg 1) 24,
          LStore LI64 (LImm 268) (LReg 1) 32,
          LStore LI64 (LReg 0) (LReg 1) 40
        ]
        (LRet [LReg 1]),
      LowBlock 2 [] [] (LRet [LImm 0])
    ]

-- High GP pressure forcing the single-bit bump destination into a spill slot (Stack off).
stackBump1 :: LowFunction
stackBump1 =
  let values = indices 0 28
      seed i = LBin (10 + i) LI64 LAdd (LReg 0) (LImm (i + 1))
      consume i =
        let n = LReg (10 + i)
         in [ LBin (40 + i) LI64 LAdd n n,
              LBin (140 + i) LI64 LSub n n,
              LBin (170 + i) LI64 LXor n n,
              LBin (200 + i) LI64 LAdd (LReg (140 + i)) (LReg (170 + i)),
              LBin (230 + i) LI64 LAdd (LReg (200 + i)) (LReg (40 + i)),
              LBin (101 + i) LI64 LAdd (LReg (100 + i)) (LReg (230 + i))
            ]
      body =
        L.concat
          [ [LStore LI64 (LImm 268) (LReg 1) 0, LStore LI64 (LReg 0) (LReg 1) 8, LCopy 100 LI64 (LImm 0)],
            L.concatMap consume values
          ]
   in LowFunction
        "stackBump1"
        True
        [(0, LI64)]
        [LI64]
        [ LowBlock 0 [] (L.map seed values) (LTryBump 16 1 2 1),
          LowBlock 1 [] [] (LRet [LImm 0]),
          LowBlock 2 [(1, LPtr)] body (LRet [LReg 128])
        ]

-- Six live GPs across a host call: fits entirely in SysV64 callee-saved GPs once RBP is unlocked.
rbpSixLive :: LowFunction
rbpSixLive =
  LowFunction
    "rbpSixLive"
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

storeImmCheck :: LowFunction
storeImmCheck =
  LowFunction
    "storeImmCheck"
    True
    [(0, LPtr)]
    [LI64]
    [ LowBlock
        0
        []
        [ LStore LI64 (LImm 0) (LReg 0) 0,
          LStore LI64 (LImm (0 - 1)) (LReg 0) 8,
          LStore LI64 (LImm 2147483647) (LReg 0) 16,
          LStore LI64 (LImm (0 - 2147483648)) (LReg 0) 24,
          LStore LI64 (LImm 2147483648) (LReg 0) 32,
          LStore LI64 (LImm 4294967295) (LReg 0) 40,
          LStore LF64 (LBits 0) (LReg 0) 48,
          LStore LF64 (LBits (0 - 9223372036854775807 - 1)) (LReg 0) 56,
          LStore LF64 (LBits 9221120237041090560) (LReg 0) 64,
          LStore LI32 (LImm 0xdeadbeef) (LReg 0) 72,
          LStore LI16 (LImm 0xbeef) (LReg 0) 76,
          LStore LI8 (LImm 0xfe) (LReg 0) 78,
          LStore LI1 (LImm 0) (LReg 0) 79,
          LStore LI1 (LImm 1) (LReg 0) 80,
          LStore LI1 (LImm 3) (LReg 0) 81
        ]
        (LRet [LImm 1])
    ]

-- The loop header has a second predecessor. A failed attempt must
-- preserve the parameter from the most recent successful reservation.
sharedBump :: LowFunction
sharedBump =
  LowFunction
    "sharedBump"
    True
    [(0, LPtr)]
    [LPtr]
    [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 0])),
      LowBlock 1 [(1, LPtr)] [LStore LI64 (LImm 268) (LReg 1) 0, LStore LGc (LImm 1) (LReg 1) 8] (LTryBump 16 1 1 2),
      LowBlock 2 [] [] (LRet [LReg 1])
    ]

mixed :: LowFunction
mixed = mixedWith True

mixedWith :: Bool -> LowFunction
mixedWith visible =
  LowFunction
    "mixed"
    visible
    [(0, LI64), (1, LF64)]
    [LF64, LI64]
    [ LowBlock
        0
        []
        [ LBin 2 LF64 LFAdd (LReg 1) (LBits (doubleToBits 0.25)),
          LBin 3 LI64 LXor (LReg 0) (LImm 123456789012345)
        ]
        (LRet [LReg 2, LReg 3])
    ]

floats :: LowFunction
floats =
  LowFunction
    "floats"
    True
    [(0, LF64), (1, LI64)]
    [LF64]
    [ LowBlock
        0
        []
        [ LCall [(2, LF64), (3, LI64)] (LSymbol "mixed") [(LI64, LReg 1), (LF64, LReg 0)],
          LBin 4 LI64 LXor (LReg 3) (LImm 123456789012345),
          LUnary 5 LF64 LSIToFP (LReg 4),
          LUnary 6 LF64 LFSqrt (LReg 5),
          LBin 7 LF64 LFMul (LReg 0) (LReg 2),
          LBin 8 LF64 LFSub (LReg 7) (LReg 6),
          LBin 9 LF64 LFDiv (LReg 8) (LBits (doubleToBits 2.0)),
          LCmp 10 LF64 LFOLt (LReg 9) (LBits (doubleToBits 0.0)),
          LSelect 11 LF64 (LReg 10) (LReg 9) (LBits (shiftLInt 1 63))
        ]
        (LRet [LReg 11])
    ]

counts :: LowFunction
counts =
  LowFunction
    "counts"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LUnary 1 LI64 LClz (LReg 0),
          LUnary 2 LI64 LCtz (LReg 0),
          LUnary 3 LI64 LPopCount (LReg 0),
          LBin 4 LI64 LShl (LReg 1) (LImm 16),
          LBin 5 LI64 LShl (LReg 2) (LImm 8),
          LBin 6 LI64 LOr (LReg 3) (LReg 4),
          LBin 7 LI64 LOr (LReg 6) (LReg 5)
        ]
        (LRet [LReg 7])
    ]

narrow :: LowFunction
narrow =
  LowFunction
    "narrow"
    True
    [(0, LI8), (1, LI8)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 2 LI8 LAdd (LReg 0) (LReg 1),
          LBin 3 LI8 LAShr (LReg 2) (LImm 2),
          LCmp 4 LI8 LSLt (LReg 2) (LReg 0),
          LSelect 5 LI8 (LReg 4) (LReg 3) (LReg 2),
          LUnary 6 LI64 (LSExt LI8) (LReg 5)
        ]
        (LRet [LReg 6])
    ]

-- A masked pointer check can elide both temporaries. The shared forms
-- retain a second consumer through the edge, forcing materialization.
masked :: String -> Int -> Int -> LowFunction
masked name bits shared =
  let result = if shared == 2 then LI1 else LI64
      yes = if shared == 0 then LImm 37 else LReg shared
   in LowFunction
        name
        True
        [(0, LI64)]
        [result]
        [ LowBlock
            0
            []
            [ LBin 1 LI64 LAnd (LReg 0) (LImm bits),
              LCmp 2 LI64 LNe (LReg 1) (LImm 0)
            ]
            (LBranch (LReg 2) (LowEdge 1 [yes]) (LowEdge 1 [LImm 0])),
          LowBlock 1 [(3, result)] [] (LRet [LReg 3])
        ]

bitcastMask :: LowFunction
bitcastMask =
  LowFunction
    "bitcastMask"
    True
    [(0, LGc)]
    [LI64]
    [ LowBlock
        0
        []
        [ LUnary 1 LI64 (LBitcast LGc) (LReg 0),
          LBin 2 LI64 LAnd (LReg 1) (LImm 15),
          LCmp 3 LI64 LNe (LReg 2) (LImm 0)
        ]
        (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LImm 15]),
      LowBlock 2 [] [] (LRet [LImm 0])
    ]

bitField :: String -> Bool -> LowFunction
bitField name shared =
  let body = [LBin 1 LI64 LLShr (LReg 0) (LImm 17), LBin 2 LI64 LAnd (LReg 1) (LImm 1023)]
      extra = if shared then [LBin 3 LI64 LAdd (LReg 1) (LReg 2)] else []
   in LowFunction
        name
        True
        [(0, LI64)]
        [LI64]
        [LowBlock 0 [] (L.append body extra) (LRet [LReg (if shared then 3 else 2)])]

dispatch :: LowFunction
dispatch =
  let edge n = LowEdge 1 [LImm n]
   in LowFunction
        "dispatch"
        True
        [(0, LI8)]
        [LI64]
        [ LowBlock
            0
            []
            []
            (LSwitch LI8 (LReg 0) [(0, edge 971), (4, edge 17), (0 - 1, edge 6)] (edge 55)),
          LowBlock 1 [(1, LI64)] [] (LRet [LReg 1])
        ]

-- Five live inputs occupy argument registers across an indirect call.
-- Its result must be copied out of x0 before restoring the old inputs.
-- Check conditional unary calls with and without a cast, a live
-- original source, and entry to the slow arm from a different block.
guardOne :: String -> Int -> LowFunction
guardOne name variant =
  let v = LReg
      pass = LowEdge 3 [v 0]
      slow = LowEdge 2 []
      start = if variant == 2 then [LowBlock 0 [] [LCmp 7 LI64 LEq (v 0) (LImm 33)] (LBranch (v 7) slow (LowEdge 1 []))] else []
      setup = if variant == 1 then [] else [LUnary 1 LI64 (LBitcast LI64) (v 0)]
      mask = LBin 2 LI64 LAnd (if variant == 1 then v 0 else v 1) (LImm 15)
      test = LCmp 3 LI64 LNe (v 2) (LImm 0)
      branch = LowBlock 1 [] (L.append setup [mask, test]) (LBranch (v 3) pass slow)
      fallback = LowBlock 2 [] [LCall [(4, LI64)] (LSymbol "hostUnary") [(LI64, v 0)]] (LJump (LowEdge 3 [v 4]))
      finish = LowBlock 3 [(5, LI64)]
      join = if variant == 1 then finish [LBin 6 LI64 LSub (v 5) (v 0)] (LRet [v 6]) else finish [] (LRet [v 5])
   in LowFunction name True [(0, LI64)] [LI64] (L.append start [branch, fallback, join])

-- An x0/x1 swap must leave the function pointer in x2 untouched.
indirectSwap :: LowFunction
indirectSwap =
  LowFunction
    "indirectSwap"
    True
    [(0, LI64), (1, LI64), (2, LPtr)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCall [(3, LI64)] (LReg 2) [(LI64, LReg 1), (LI64, LReg 0)],
          LBin 4 LI64 LAdd (LReg 3) (LImm 1)
        ]
        (LRet [LReg 4])
    ]

-- A direct call returns another callable, while a second indirect
-- target and an FP argument are live. End with a direct tail call.
mixedDispatch :: LowFunction
mixedDispatch =
  LowFunction
    "mixedDispatch"
    True
    [(0, LPtr), (1, LF64), (2, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCall [(3, LPtr)] (LSymbol "chooseMethod") [(LI64, LReg 2)],
          LCall [(4, LI64)] (LReg 3) [(LI64, LReg 2), (LF64, LReg 1), (LI64, LImm 11)],
          LCall [(5, LI64)] (LReg 0) [(LI64, LReg 4), (LI64, LReg 2)]
        ]
        (LTail (LSymbol "finishDispatch") [(LI64, LReg 5)])
    ]

indirectCheck :: Bool
indirectCheck =
  let held i = case i of
        ABLR (X 2) -> True
        _ -> False
      tailReg i = case i of
        ABR (X 16) -> True
        _ -> False
   in case (lowerFunction indirectSwap, lowerFunction aliasEdge) of
        (Right regular, Right tail) -> L.any held regular && L.any tailReg tail
        _ -> False

-- The narrow argument is used as a full word on a block edge and an
-- indirect tail call. Its original bits also have to survive a callback.
aliasEdge :: LowFunction
aliasEdge =
  let v = LReg
      args = [(LI64, v 4), (LI64, LImm 3)]
   in LowFunction
        "aliasEdge"
        True
        [(0, LPtr), (1, LI8)]
        [LI64]
        [ LowBlock
            0
            []
            [ LCopy 2 LPtr (v 0),
              LUnary 3 LI64 (LZExt LI8) (v 1),
              LCopy 4 LI64 (v 3),
              LCmp 5 LI8 LUGt (v 1) (LImm 127)
            ]
            (LBranch (v 5) (LowEdge 1 [v 4]) (LowEdge 2 [])),
          LowBlock
            1
            [(6, LI64)]
            [LCall [(7, LI64)] (v 2) [(LI64, v 6), (LI64, LImm 3)], LBin 8 LI64 LAdd (v 7) (v 4)]
            (LRet [v 8]),
          LowBlock 2 [] [] (LTail (v 2) args)
        ]

-- A final call with the returned value unmodified may jump, except
-- when an argument points into the current frame.
terminal :: Bool -> LowFunction
terminal local =
  let v = LReg
      name = if local then "terminalLocal" else "terminalSwap"
      ops =
        if local
          then
            [ LAlloca 2 16 8,
              LStore LI64 (v 0) (v 2) 8,
              LCall [(3, LI64)] (LSymbol "hostRead") [(LPtr, v 2), (LI64, v 1)]
            ]
          else [LCall [(3, LI64)] (LSymbol "hostCall") [(LI64, v 1), (LI64, v 0)]]
   in LowFunction name True [(0, LI64), (1, LI64)] [LI64] [LowBlock 0 [] ops (LRet [v 3])]

tailChecks :: Bool
tailChecks =
  let jump i = case i of
        ABTail _ -> True
        _ -> False
   in case (lowerFunction (terminal True), lowerFunction (terminal False)) of
        (Right live, Right free) -> L.not (L.any jump live) && L.any jump free
        _ -> False

guarded :: LowFunction
guarded =
  LowFunction
    "guarded"
    True
    [(0, LI64), (1, LI64), (2, LI64), (3, LI64), (4, LI64), (5, LPtr)]
    [LI64]
    [ LowBlock
        0
        []
        [LCmp 6 LPtr LEq (LReg 5) (LImm 0)]
        (LBranch (LReg 6) (LowEdge 2 [LImm 0]) (LowEdge 1 [])),
      LowBlock
        1
        []
        [LCall [(7, LI64)] (LReg 5) [(LI64, LReg 1), (LI64, LReg 0)]]
        (LJump (LowEdge 2 [LReg 7])),
      LowBlock
        2
        [(8, LI64)]
        [ LBin 9 LI64 LAdd (LReg 0) (LReg 8),
          LBin 10 LI64 LSub (LReg 9) (LReg 1),
          LBin 11 LI64 LAdd (LReg 10) (LReg 2),
          LBin 12 LI64 LSub (LReg 11) (LReg 3),
          LBin 13 LI64 LAdd (LReg 12) (LReg 4)
        ]
        (LRet [LReg 13])
    ]

callLoop :: LowFunction
callLoop =
  LowFunction
    "callLoop"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 0, LReg 1])),
      LowBlock
        1
        [(2, LI64), (3, LI64)]
        [ LCall [(4, LI64)] (LSymbol "hostCall") [(LI64, LReg 2), (LI64, LImm 1)],
          LBin 5 LI64 LSub (LReg 3) (LImm 1),
          LCmp 6 LI64 LEq (LReg 5) (LImm 0)
        ]
        (LBranch (LReg 6) (LowEdge 2 []) (LowEdge 1 [LReg 4, LReg 5])),
      LowBlock 2 [] [] (LRet [LReg 4])
    ]

-- The backward jump is a reverse layout edge, not a loop. The first
-- sum lives through both the call and the second sum even though its
-- last textual use precedes its definition.
reverseEdge :: LowFunction
reverseEdge =
  LowFunction
    "reverseEdge"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock 0 [] [] (LJump (LowEdge 2 [])),
      LowBlock 1 [] [LBin 5 LI64 LSub (LReg 2) (LReg 4)] (LRet [LReg 5]),
      LowBlock
        2
        []
        [ LBin 2 LI64 LAdd (LReg 0) (LReg 1),
          LCall [(3, LI64)] (LSymbol "hostCall") [(LI64, LReg 0), (LI64, LReg 1)],
          LBin 4 LI64 LAdd (LReg 3) (LImm 11)
        ]
        (LJump (LowEdge 1 []))
    ]

loopFrame :: Bool
loopFrame = case lowerFunction callLoop of
  Right (AStpPre _ _ SP _ : _) -> True
  _ -> False

-- Two cold slow-path calls in the same conditional block with strictly
-- different live-through GP sets (3 live across C1, 1 live across C2).
multiSiteCold :: LowFunction
multiSiteCold =
  LowFunction
    "multiSiteCold"
    True
    [(0, LI64), (1, LI64), (2, LI64), (3, LI64), (4, LI64), (5, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [LCmp 6 LI64 LEq (LReg 0) (LImm 0)]
        (LBranch (LReg 6) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock
        1
        []
        [ LCall [(7, LI64)] (LSymbol "mlf_add_int") [(LI64, LReg 1), (LI64, LReg 2)],
          LBin 8 LI64 LAdd (LReg 3) (LReg 4),
          LBin 9 LI64 LAdd (LReg 8) (LReg 5),
          LCall [(10, LI64)] (LSymbol "mlf_sub_int") [(LI64, LReg 7), (LI64, LReg 9)],
          LBin 11 LI64 LAdd (LReg 7) (LReg 10)
        ]
        (LRet [LReg 11]),
      LowBlock
        2
        []
        [ LBin 12 LI64 LAdd (LReg 0) (LReg 1),
          LBin 13 LI64 LAdd (LReg 12) (LReg 2)
        ]
        (LRet [LReg 13])
    ]

-- Self-tail loop with a conditional cold runtime slow path (IntMap.lookupTree
-- shape): must stay frameless on the hot loop on Arm64 and SysV64.
cyclicColdLoop :: LowFunction
cyclicColdLoop =
  LowFunction
    "cyclicColdLoop"
    True
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 0, LReg 1])),
      LowBlock
        1
        [(2, LI64), (3, LI64)]
        [LCmp 4 LI64 LSLe (LReg 2) (LImm 0)]
        (LBranch (LReg 4) (LowEdge 4 []) (LowEdge 2 [])),
      LowBlock
        2
        []
        [ LBin 5 LI64 LAnd (LReg 2) (LImm 3),
          LCmp 6 LI64 LEq (LReg 5) (LImm 0)
        ]
        (LBranch (LReg 6) (LowEdge 3 []) (LowEdge 5 [])),
      LowBlock
        3
        []
        [LCall [(7, LI64)] (LSymbol "mlf_eq_int") [(LI64, LReg 2), (LI64, LReg 3)]]
        (LJump (LowEdge 6 [LReg 7])),
      LowBlock
        5
        []
        [LBin 8 LI64 LAdd (LReg 2) (LReg 3)]
        (LJump (LowEdge 6 [LReg 8])),
      LowBlock
        6
        [(9, LI64)]
        [LBin 10 LI64 LSub (LReg 2) (LImm 1)]
        (LJump (LowEdge 1 [LReg 10, LReg 9])),
      LowBlock 4 [] [] (LRet [LReg 3])
    ]

-- Leaf function with exactly 5 simultaneously live GPs: volatile-first GP
-- allocation keeps saved == 0 (no push rbx/rsi/rdi) on both SysV64 and Win64.
volatileLeafX64 :: LowFunction
volatileLeafX64 =
  LowFunction
    "volatileLeafX64"
    True
    [(0, LI64), (1, LI64), (2, LI64), (3, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 8 LI64 LXor (LReg 0) (LReg 1),
          LBin 4 LI64 LAdd (LReg 0) (LImm 1),
          LBin 5 LI64 LAdd (LReg 1) (LImm 2),
          LBin 6 LI64 LAdd (LReg 2) (LImm 3),
          LBin 7 LI64 LAdd (LReg 3) (LImm 4),
          LBin 9 LI64 LAdd (LReg 4) (LReg 5),
          LBin 10 LI64 LAdd (LReg 6) (LReg 7),
          LBin 11 LI64 LAdd (LReg 9) (LReg 10),
          LBin 12 LI64 LAdd (LReg 11) (LReg 8)
        ]
        (LRet [LReg 12])
    ]

shrinkWrapChecks :: Bool
shrinkWrapChecks =
  let armFrameless fn = case lowerFunction fn of
        Right (AStpPre _ _ SP _ : _) -> False
        Right (_ : _) -> True
        _ -> False
      x64Frameless cc fn = case X86Lower.lowerFunctionOptInPair cc fn of
        Right (X64.XPush _ : _) -> False
        Right (X64.XSubI (X64.R 4) _ : _) -> False
        Right (_ : _) -> True
        _ -> False
      x64Framed cc fn = case X86Lower.lowerFunctionOptInPair cc fn of
        Right (X64.XPush _ : _) -> True
        Right (X64.XSubI (X64.R 4) _ : _) -> True
        _ -> False
      x64LeafZeroSaved cc = case X86Select.selectFunction volatileLeafX64 of
        Left _ -> False
        Right m -> case X86Lower.assignMachineWith cc X86Verify.OptInPublicPair m of
          Right (X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation _ 0 0 0) _ _ _)) -> True
          _ -> False
      armMultiPeak = case Select.selectFunction multiSiteCold of
        Left _ -> False
        Right m -> case assignMachine m of
          Right (Assigned _ (Plan _ normal _ transient)) ->
            case IM.lookup 1 transient of
              Just [f1, f2] ->
                Frame.frameSize normal
                  == 0
                  && Frame.frameSize f1
                  /= Frame.frameSize f2
                  && Frame.frameSize f1
                  == 48
                  && Frame.frameSize f2
                  == 32
              _ -> False
          _ -> False
      x64MultiPeak = case X86Select.selectFunction multiSiteCold of
        Left _ -> False
        Right m -> case X86Lower.assignMachineWith X64.ABISysV64 X86Verify.OptInPublicPair m of
          Right (X86Lower.Assigned _ (X86Lower.Plan _ normal _ transient)) ->
            case IM.lookup 1 transient of
              Just [f1, f2] ->
                X86Frame.frameSize normal
                  == 0
                  && X86Frame.frameSize f1
                  /= X86Frame.frameSize f2
                  && X86Frame.frameSize f1
                  == 24
                  && X86Frame.frameSize f2
                  == 8
              _ -> False
          _ -> False
      x64RbpAllocCheck = case X86Select.selectFunction rbpSixLive of
        Left _ -> False
        Right m ->
          let sysvOk = case X86Lower.assignMachineWith X64.ABISysV64 (X86Verify.StrictReturns (\_ -> Nothing)) m of
                Right (X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation _ 0 saved _) _ _ _)) ->
                  andInt saved (X86Alloc.bit 5) /= 0
                _ -> False
              winOk = case X86Lower.assignMachineWith X64.ABIWin64 (X86Verify.StrictReturns (\_ -> Nothing)) m of
                Right (X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation _ _ saved _) _ _ _)) ->
                  andInt saved (X86Alloc.bit 5) == 0
                _ -> False
           in sysvOk && winOk
      x64BumpHomeCheck cc fn wantBytes wantMask wantSpill = case X86Select.selectFunction fn of
        Left _ -> False
        Right m@(X86Machine.MachineFunction _ _ _ _ blocks) ->
          let searchBlocks bs = case bs of
                [] -> Nothing
                X86Machine.MachineBlock _ body _ : rest ->
                  let searchBody is = case is of
                        [] -> searchBlocks rest
                        X86Machine.Bump d b mk _ _ : _ ->
                          if b == wantBytes && mk == wantMask then X86Machine.virtualId d else Nothing
                        _ : more -> searchBody more
                   in searchBody body
           in case searchBlocks blocks of
                Nothing -> False
                Just vid -> case X86Lower.assignMachineWith cc (X86Verify.StrictReturns (\_ -> Nothing)) m of
                  Right (X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation homes _ _ _) _ _ _)) ->
                    case X86Alloc.lookupReg vid homes of
                      Just (X86Alloc.GP _) -> L.not wantSpill
                      Just (X86Alloc.Spill _) -> wantSpill
                      _ -> False
                  _ -> False
      x64BumpHomeChecks =
        let checkCC cc =
              x64BumpHomeCheck cc sharedBump 16 1 False
                && x64BumpHomeCheck cc sparseBump 48 5 False
                && x64BumpHomeCheck cc stackBump1 16 1 True
                && x64BumpHomeCheck cc (pressureBump 32 3 []) 32 3 True
         in checkCC X64.ABISysV64 && checkCC X64.ABIWin64
   in armFrameless multiSiteCold
        && armFrameless cyclicColdLoop
        && armMultiPeak
        && x64Frameless X64.ABISysV64 multiSiteCold
        && x64Frameless X64.ABISysV64 cyclicColdLoop
        && x64Framed X64.ABISysV64 callLoop
        && x64Framed X64.ABIWin64 multiSiteCold
        && x64Framed X64.ABIWin64 cyclicColdLoop
        && x64MultiPeak
        && x64RbpAllocCheck
        && x64BumpHomeChecks
        && x64LeafZeroSaved X64.ABISysV64
        && x64LeafZeroSaved X64.ABIWin64
        && x64Frameless X64.ABISysV64 volatileLeafX64
        && x64Frameless X64.ABIWin64 volatileLeafX64

pairWords :: LowFunction
pairWords =
  LowFunction
    "pairWords"
    True
    [(0, LPtr), (1, LI64), (2, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LStore LI64 (LReg 1) (LReg 0) 504,
          LStore LI64 (LReg 2) (LReg 0) 512,
          LLoad 3 LI64 (LReg 0) 0,
          LLoad 4 LI64 (LReg 0) 8,
          LBin 5 LI64 LSub (LReg 3) (LReg 4)
        ]
        (LRet [LReg 5])
    ]

-- Keep 4th GP argument (RCX on SysV64) live across LTryBump and variable shift.
rcxAcrossBump :: LowFunction
rcxAcrossBump =
  LowFunction
    "rcxAcrossBump"
    True
    [(0, LI64), (1, LI64), (2, LI64), (3, LI64)]
    [LI64]
    [ LowBlock 0 [] [] (LTryBump 16 1 2 1),
      LowBlock 1 [] [LBin 4 LI64 LAdd (LReg 0) (LReg 3)] (LRet [LReg 4]),
      LowBlock
        2
        [(5, LPtr)]
        [ LStore LI64 (LImm 268) (LReg 5) 0,
          LStore LI64 (LReg 3) (LReg 5) 8,
          LBin 6 LI64 LShl (LReg 1) (LReg 2),
          LBin 7 LI64 LAdd (LReg 6) (LReg 3),
          LBin 8 LI64 LAdd (LReg 7) (LReg 0)
        ]
        (LRet [LReg 8])
    ]

-- Return bit 0 = LFOEq(a, b), bit 1 = LFOLt(a, b) (both 0 for NaN).
nanOrdered :: LowFunction
nanOrdered =
  LowFunction
    "nanOrdered"
    True
    [(0, LF64), (1, LF64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCmp 2 LF64 LFOEq (LReg 0) (LReg 1),
          LCmp 3 LF64 LFOLt (LReg 0) (LReg 1),
          LUnary 4 LI64 (LZExt LI1) (LReg 2),
          LUnary 5 LI64 (LZExt LI1) (LReg 3),
          LBin 6 LI64 LShl (LReg 5) (LImm 1),
          LBin 7 LI64 LOr (LReg 4) (LReg 6)
        ]
        (LRet [LReg 7])
    ]

-- Interleaved >4 GP/FP arguments exercising Win64 positional 4-slot assignment
-- (RCX, XMM1, R8, XMM3) plus 4 stack slots above 32B shadow space.
win64MixedArgs :: LowFunction
win64MixedArgs =
  LowFunction
    "win64MixedArgs"
    True
    [(0, LI64), (1, LF64), (2, LI64), (3, LF64), (4, LI64), (5, LF64), (6, LI64), (7, LF64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LBin 8 LI64 LAdd (LReg 0) (LImm 1),
          LBin 9 LF64 LFAdd (LReg 1) (LReg 3),
          LBin 10 LF64 LFAdd (LReg 5) (LReg 7),
          LCall
            [(11, LI64)]
            (LSymbol "hostWin64Mixed")
            [ (LI64, LReg 8),
              (LF64, LReg 9),
              (LI64, LReg 2),
              (LF64, LReg 10),
              (LI64, LReg 4),
              (LF64, LReg 1),
              (LI64, LReg 6),
              (LF64, LReg 7)
            ]
        ]
        (LRet [LReg 11])
    ]

-- Frame > 8192 bytes crossing multiple 4 KiB Windows guard pages with a live
-- call inside the probed frame.
win64BigFrame :: LowFunction
win64BigFrame =
  LowFunction
    "win64BigFrame"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LAlloca 1 10000 16,
          LBin 2 LI64 LAdd (LReg 0) (LImm 11),
          LBin 3 LI64 LAdd (LReg 0) (LImm 22),
          LBin 4 LI64 LAdd (LReg 0) (LImm 33),
          LBin 5 LI64 LAdd (LReg 0) (LImm 44),
          LStore LI64 (LReg 2) (LReg 1) 0,
          LStore LI64 (LReg 3) (LReg 1) 4096,
          LStore LI64 (LReg 4) (LReg 1) 8192,
          LStore LI64 (LReg 5) (LReg 1) 8200,
          LStore LI64 (LReg 5) (LReg 1) 9992,
          -- Pass a complete two-word object, keeping the large private
          -- allocation and all its page-crossing accesses intact.
          LAlloca 6 16 8,
          LStore LI64 (LReg 5) (LReg 6) 8,
          LCall [(7, LI64)] (LSymbol "hostRead") [(LPtr, LReg 6), (LI64, LReg 0)],
          LLoad 8 LI64 (LReg 1) 0,
          LLoad 9 LI64 (LReg 1) 4096,
          LLoad 10 LI64 (LReg 1) 9992,
          LBin 11 LI64 LAdd (LReg 7) (LReg 8),
          LBin 12 LI64 LAdd (LReg 11) (LReg 9),
          LBin 13 LI64 LAdd (LReg 12) (LReg 10)
        ]
        (LRet [LReg 13])
    ]

prB3d2ZeroConst :: LowFunction
prB3d2ZeroConst =
  LowFunction
    "prB3d2ZeroConst"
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

prB3d2BranchOverflowSubMin :: LowFunction
prB3d2BranchOverflowSubMin =
  LowFunction
    "prB3d2BranchOverflowSubMin"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock 0 [] [LOverflow 1 2 LSub (LReg 0) (LImm (0 - 2147483648))] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [] (LRet [LImm (0 - 1)]),
      LowBlock 2 [] [] (LRet [LReg 1])
    ]

prB3d2BranchOverflowMulUnfused :: LowFunction
prB3d2BranchOverflowMulUnfused =
  LowFunction
    "prB3d2BranchOverflowMulUnfused"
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

prB3d2SelectAliases :: LowFunction
prB3d2SelectAliases =
  LowFunction
    "prB3d2SelectAliases"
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

prB3d2DeferredNoRedirect :: LowFunction
prB3d2DeferredNoRedirect =
  LowFunction
    "prB3d2DeferredNoRedirect"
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
        [ LCall [(3, LI64)] (LSymbol "hostUnary") [(LI64, LReg 0)]
        ]
        (LJump (LowEdge 3 [LReg 3])),
      LowBlock
        3
        [(4, LI64)]
        [ LBin 5 LI64 LAdd (LReg 4) (LReg 1)
        ]
        (LRet [LReg 5])
    ]

prB3d2SelectPredAlias :: LowFunction
prB3d2SelectPredAlias =
  LowFunction
    "prB3d2SelectPredAlias"
    True
    [(0, LI64), (1, LI64), (2, LI64)]
    [LI64]
    [ LowBlock
        0
        []
        [ LCmp 3 LI64 LNe (LReg 0) (LImm 0),
          LSelect 4 LI64 (LReg 3) (LReg 1) (LReg 2)
        ]
        (LRet [LReg 4])
    ]

prB3d2AllocaEdgeDense :: LowFunction
prB3d2AllocaEdgeDense =
  LowFunction
    "prB3d2AllocaEdgeDense"
    True
    []
    [LI64]
    [ LowBlock 0 [] [LAlloca 0 8 8] (LJump (LowEdge 1 [LReg 0])),
      LowBlock 1 [(1, LPtr)] [LStore LI64 (LImm 7) (LReg 1) 0, LLoad 2 LI64 (LReg 1) 0] (LRet [LReg 2])
    ]

prB3d2AllocaEdgeSparse :: LowFunction
prB3d2AllocaEdgeSparse =
  LowFunction
    "prB3d2AllocaEdgeSparse"
    True
    []
    [LI64]
    [ LowBlock 0 [] [LAlloca 0 8 8] (LJump (LowEdge 1 [LReg 0])),
      LowBlock 1 [(1000000, LPtr)] [LStore LI64 (LImm 7) (LReg 1000000) 0, LLoad 1000001 LI64 (LReg 1000000) 0] (LRet [LReg 1000001])
    ]

prB3d2OverflowFlagSecondUse :: LowFunction
prB3d2OverflowFlagSecondUse =
  LowFunction
    "prB3d2OverflowFlagSecondUse"
    True
    [(0, LI64)]
    [LI64]
    [ LowBlock 0 [] [LOverflow 1 2 LAdd (LReg 0) (LImm 7)] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock 1 [] [LUnary 3 LI64 (LZExt LI1) (LReg 2)] (LRet [LReg 3]),
      LowBlock 2 [] [LUnary 4 LI64 (LZExt LI1) (LReg 2), LBin 5 LI64 LAdd (LReg 1) (LReg 4)] (LRet [LReg 5])
    ]

prB3d2Checks :: Bool
prB3d2Checks =
  let noPriv _ = Nothing
      strictPol = X86Verify.StrictReturns noPriv
      isLeft r = case r of
        Left _ -> True
        Right _ -> False
      isNothing m = case m of
        Nothing -> True
        Just _ -> False
      hasSubImm n xs =
        L.any
          ( \i -> case i of
              X64.XSubI _ m -> m == n
              _ -> False
          )
          xs
      hasAddImm xs =
        L.any
          ( \i -> case i of
              X64.XAddI _ _ -> True
              _ -> False
          )
          xs
      hasLea xs =
        L.any
          ( \i -> case i of
              X64.XLea _ _ _ -> True
              _ -> False
          )
          xs
      hasJccO xs =
        L.any
          ( \i -> case i of
              X64.XJcc X64.CO _ -> True
              X64.XJcc X64.CNO _ -> True
              _ -> False
          )
          xs
      hasSetO xs =
        L.any
          ( \i -> case i of
              X64.XSetCC X64.CO _ -> True
              _ -> False
          )
          xs
      hasTestI xs =
        L.any
          ( \i -> case i of
              X64.XTestI _ _ -> True
              _ -> False
          )
          xs
      hasXorZero d xs =
        L.any
          ( \i -> case i of
              X64.XXor (X64.E a) (X64.E b) -> a == d && b == d
              _ -> False
          )
          xs
      hasCallArg want blocks =
        L.any
          ( \(X86Machine.MachineBlock _ body _) ->
              L.any
                ( \i -> case i of
                    X86Machine.Call _ _ [(_, X86Machine.Reg (X64.VInt a))] -> a == want
                    _ -> False
                )
                body
          )
          blocks
      isR10Move i = case i of
        X64.XMov (X64.R 10) _ -> True
        X64.XMov (X64.E 10) _ -> True
        X64.XMov _ (X64.R 10) -> True
        X64.XMov _ (X64.E 10) -> True
        X64.XSetCC _ (X64.E 10) -> True
        X64.XMovZX8 (X64.E 10) _ -> True
        _ -> False
      isR11Move i = case i of
        X64.XMov (X64.R 11) _ -> True
        X64.XMov (X64.E 11) _ -> True
        X64.XMov _ (X64.R 11) -> True
        X64.XMov _ (X64.E 11) -> True
        _ -> False
      mkEnv cc slots entries =
        let alloc = X86Alloc.Allocation (X86Alloc.Sparse (IM.fromList entries)) slots 0 0
            bytes = slots * 8 + (if remInt (slots * 8) 16 == 0 then 0 else 8)
            frame = X86Frame.Frame cc [] bytes 0 IM.empty 0 False X86Alloc.emptyFP
         in (frame, X86Moves.Env cc alloc frame Nothing)
      validPos cc fn = case X86Select.selectFunction fn of
        Left _ -> False
        Right m -> case X86Lower.assignMachineWith cc strictPol m of
          Left _ -> False
          Right assigned@(X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation _ _ saved _) _ _ transient)) ->
            case X86Lower.emitAssigned m assigned of
              Left _ -> False
              Right pos -> L.not (isLeft (X86Verify.verifyPositionedSaved cc saved (L.not (IM.null transient)) pos))
      checkCC cc =
        let (f0, e0) = mkEnv cc 0 [(0, X86Alloc.GP 0), (1, X86Alloc.GP 1), (2, X86Alloc.GP 2)]
            (fS, eS) = mkEnv cc 2 [(0, X86Alloc.GP 0), (1, X86Alloc.GP 1), (2, X86Alloc.Spill 0), (3, X86Alloc.Spill 1)]
            validPhys frame xs = L.not (isLeft (X86Verify.verifyPhysical cc (L.concat [X86Frame.prologue frame, xs, X86Frame.epilogue frame, [X64.XRet]])))
            zeroOk =
              let sameBytes xs ys = case (xs, ys) of
                    ([], []) -> True
                    (x : xt, y : yt) -> x == y && sameBytes xt yt
                    _ -> False
                  encBytes inst want = case X86Encode.encode inst 0 of
                    Right enc -> sameBytes (X86Encode.encodedToBytes enc) want
                    Left _ -> False
               in hasXorZero 0 (X86Moves.constant X64.rax 0)
                    && hasXorZero 8 (X86Moves.constant (X64.R 8) 0)
                    && hasXorZero 15 (X86Moves.constant (X64.R 15) 0)
                    && encBytes (X64.XXor (X64.E 8) (X64.E 8)) [0x45, 0x31, 0xc0]
                    && encBytes (X64.XXor (X64.E 15) (X64.E 15)) [0x45, 0x31, 0xff]
                    && ( case X86Moves.constant (X64.XMM 0) 0 of
                           [X64.XXorPD (X64.XMM 0) (X64.XMM 0)] -> True
                           _ -> False
                       )
            cmpOk = case (X86Lower.lowerInst e0 (X86Machine.ICmp X64.CE (X64.VE 0) (X64.VInt 1) (X64.VInt 2)), X86Lower.lowerInst e0 (X86Machine.ICmpImm X64.CL (X64.VE 0) (X64.VInt 1) 7)) of
              (Right i1, Right i2) -> L.not (L.any isR10Move i1) && L.not (L.any isR10Move i2) && validPhys f0 i1 && validPhys f0 i2
              _ -> False
            selOk = case ( X86Lower.lowerInst e0 (X86Machine.SelectVal (X64.VInt 0) (X64.VE 2) (X64.VInt 0) (X64.VInt 1)),
                           X86Lower.lowerInst e0 (X86Machine.SelectVal (X64.VInt 0) (X64.VE 2) (X64.VInt 1) (X64.VInt 0)),
                           X86Lower.lowerInst e0 (X86Machine.SelectVal (X64.VInt 0) (X64.VE 0) (X64.VInt 1) (X64.VInt 2)),
                           X86Lower.lowerInst eS (X86Machine.SelectVal (X64.VInt 0) (X64.VE 1) (X64.VInt 2) (X64.VInt 3))
                         ) of
              (Right s1, Right s2, Right s3, Right s4) ->
                ( case s1 of
                    [X64.XTest (X64.E 2) (X64.E 2), X64.XCmov X64.CE (X64.R 0) (X64.R 1)] -> True
                    _ -> False
                )
                  && ( case s2 of
                         [X64.XTest (X64.E 2) (X64.E 2), X64.XCmov X64.CNE (X64.R 0) (X64.R 1)] -> True
                         _ -> False
                     )
                  && ( case s3 of
                         [X64.XTest (X64.E 0) (X64.E 0), X64.XMov (X64.R 0) (X64.R 1), X64.XCmov X64.CE (X64.R 0) (X64.R 2)] -> True
                         _ -> False
                     )
                  && L.all (\xs -> L.not (L.any isR10Move xs) && L.not (L.any isR11Move xs)) [s1, s2, s3, s4]
                  && validPhys f0 s1
                  && validPhys f0 s2
                  && validPhys f0 s3
                  && validPhys fS s4
              _ -> False
            mkBrOvf name op rhs =
              LowFunction
                name
                True
                [(0, LI64), (1, LI64)]
                [LI64]
                [ LowBlock 0 [] [LOverflow 2 3 op (LReg 0) rhs] (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
                  LowBlock 1 [] [] (LRet [LImm (0 - 1)]),
                  LowBlock 2 [] [] (LRet [LReg 2])
                ]
            mkBrOvfLive =
              LowFunction
                "bmul_live_ovf"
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
            ovfOk = case ( X86Lower.lowerFunction cc noPriv (mkBrOvf "badd" LAdd (LReg 1)),
                           X86Lower.lowerFunction cc noPriv (mkBrOvf "bsub" LSub (LReg 1)),
                           X86Lower.lowerFunction cc noPriv (mkBrOvf "bmul" LMul (LReg 1)),
                           X86Lower.lowerFunction cc noPriv prB3d2BranchOverflowSubMin,
                           X86Lower.lowerFunction cc noPriv prB3d2BranchOverflowMulUnfused,
                           X86Lower.lowerFunction cc noPriv mkBrOvfLive
                         ) of
              (Right iA, Right iS, Right iM, Right iMin, Right iU, Right iLive) ->
                hasJccO iA
                  && L.not (hasSetO iA)
                  && hasJccO iS
                  && L.not (hasSetO iS)
                  && hasJccO iM
                  && L.not (hasSetO iM)
                  && hasSubImm (0 - 2147483648) iMin
                  && L.not (hasAddImm iMin)
                  && L.not (hasLea iMin)
                  && hasJccO iMin
                  && L.not (hasSetO iMin)
                  && hasJccO iU
                  && L.not (hasSetO iU)
                  && hasSetO iLive
                  && L.not (hasJccO iLive)
              _ -> False
            diamondOk = case ( X86Select.selectFunction (guardOne "guardOriginal" 1),
                               X86Lower.lowerFunction cc noPriv (guardOne "guardOriginal" 1),
                               X86Select.selectFunction (guardOne "guardShared" 2)
                             ) of
              (Right (X86Machine.MachineFunction _ _ _ _ uBs), Right uIs, Right (X86Machine.MachineFunction _ _ _ _ sBs)) ->
                L.all (\(X86Machine.MachineBlock l _ _) -> l >= 0) uBs
                  && hasCallArg 5 uBs
                  && hasTestI uIs
                  && L.any (\(X86Machine.MachineBlock l _ _) -> l < 0) sBs
                  && hasCallArg 0 sBs
              _ -> False
            posOk =
              L.all
                (validPos cc)
                [ prB3d2ZeroConst,
                  prB3d2BranchOverflowSubMin,
                  prB3d2BranchOverflowMulUnfused,
                  prB3d2OverflowFlagSecondUse,
                  prB3d2SelectAliases,
                  prB3d2SelectPredAlias,
                  prB3d2DeferredNoRedirect,
                  prB3d2AllocaEdgeDense,
                  prB3d2AllocaEdgeSparse
                ]
            allocaEdgeOk dstId expectDense fn = case NativeVerify.verifyLowWithPolicy True (\_ -> Nothing) fn of
              Left _ -> False
              Right () -> case X86Select.selectFunction fn of
                Left _ -> False
                Right mfn@(X86Machine.MachineFunction _ _ _ _ (X86Machine.MachineBlock _ body0 _ : _)) ->
                  (isNothing (X86Dense.prepare cc strictPol mfn) == L.not expectDense)
                    && case X86Lower.assignMachineWith cc strictPol mfn of
                      Left _ -> False
                      Right assigned@(X86Lower.Assigned live (X86Lower.Plan _ (X86Frame.Frame _ _ _ _ offsets _ _ _) _ _)) ->
                        IM.member 0 offsets
                          && L.not (IM.member dstId offsets)
                          && ( case X86Lower.foldTests live False body0 of
                                 X86Machine.FrameIndex (X64.VInt 0) 8 8 : X86Machine.Parallel [(X64.VInt d, X86Machine.Reg (X64.VInt 0))] : _ -> d == dstId
                                 _ -> False
                             )
                          && L.not (isLeft (X86Lower.emitAssigned mfn assigned))
                Right _ -> False
            allocaOk =
              allocaEdgeOk 1 True prB3d2AllocaEdgeDense
                && allocaEdgeOk 1000000 False prB3d2AllocaEdgeSparse
         in zeroOk && cmpOk && selOk && ovfOk && diamondOk && posOk && allocaOk
      soleLive = X86Alloc.Ranges (X86Alloc.Sparse (IM.fromList [(1, X86Alloc.Interval 0 4 False 1 0)])) X86Alloc.emptyCrossings
      callCopy = [X86Machine.Call [(1, LI64)] (X86Machine.Symbol "hostUnary") [], X86Machine.Parallel [(X64.VInt 2, X86Machine.Reg (X64.VInt 1))]]
      frameCopy = [X86Machine.FrameIndex (X64.VInt 1) 8 8, X86Machine.Parallel [(X64.VInt 2, X86Machine.Reg (X64.VInt 1))]]
      deferredOk = case X86Lower.foldTests soleLive True callCopy of
        [X86Machine.Call [(1, LI64)] (X86Machine.Symbol s) [], X86Machine.Parallel [(X64.VInt 2, X86Machine.Reg (X64.VInt 1))]] -> eqString s "hostUnary"
        _ -> False
      directCallOk = case X86Lower.foldTests soleLive False callCopy of
        [X86Machine.Call [(2, LI64)] (X86Machine.Symbol s) []] -> eqString s "hostUnary"
        _ -> False
      frameNoRedirectOk = case X86Lower.foldTests soleLive False frameCopy of
        [X86Machine.FrameIndex (X64.VInt 1) 8 8, X86Machine.Parallel [(X64.VInt 2, X86Machine.Reg (X64.VInt 1))]] -> True
        _ -> False
      deferredPlanOk = case X86Select.selectFunction prB3d2DeferredNoRedirect of
        Left _ -> False
        Right mfn ->
          let sysvPlan = case X86Lower.assignMachineWith X64.ABISysV64 strictPol mfn of
                Left _ -> False
                Right assigned@(X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation homes _ _ _) _ _ tMap)) ->
                  case (IM.lookup 2 tMap, X86Alloc.lookupReg 3 homes, X86Lower.emitAssigned mfn assigned) of
                    (Just [X86Frame.Frame _ savedRegs _ _ _ _ _ _], Just (X86Alloc.GP resReg), Right pos) ->
                      let resSafe = L.not (L.any (\sr -> X86Moves.regKey sr == resReg) savedRegs)
                          afterCall xs = case xs of
                            [] -> False
                            X64.XCallSym s : rest -> if eqString s "hostUnary" then checkRestore (resReg == 0) rest else afterCall rest
                            _ : rest -> afterCall rest
                          checkRestore moved xs = case xs of
                            [] -> moved
                            X64.XMov (X64.R d) (X64.R 0) : rest -> checkRestore (moved || d == resReg) rest
                            X64.XPop (X64.R r) : rest ->
                              if r == resReg || (r == 0 && L.not moved)
                                then False
                                else checkRestore moved rest
                            X64.XLabel _ : _ -> moved
                            X64.XRet : _ -> moved
                            X64.XJmp _ : _ -> moved
                            _ : rest -> checkRestore moved rest
                       in L.not (IM.null tMap) && resSafe && afterCall (X86Fixup.stream pos)
                    _ -> False
              winPlan = case X86Lower.assignMachineWith X64.ABIWin64 strictPol mfn of
                Left _ -> False
                Right assigned@(X86Lower.Assigned _ (X86Lower.Plan _ _ _ tMap)) ->
                  IM.null tMap && L.not (isLeft (X86Lower.emitAssigned mfn assigned))
           in sysvPlan && winPlan
      badOvf = X86Machine.MachineFunction "bad_ovf" True [(0, LI64)] [LI64] [X86Machine.MachineBlock 0 [X86Machine.OverflowImm X86Machine.MOAdd (X64.VInt 1) (X64.VE 2) (X64.VInt 0) 2147483648, X86Machine.Return [(LI64, X86Machine.Reg (X64.VInt 1))]] []]
      badOvfOk = isLeft (X86Verify.verifyMachine X64.ABISysV64 strictPol badOvf) && isNothing (X86Dense.prepare X64.ABISysV64 strictPol badOvf)
   in checkCC X64.ABISysV64 && checkCC X64.ABIWin64 && deferredOk && directCallOk && frameNoRedirectOk && deferredPlanOk && badOvfOk

-- Mock runtime entry (as for mlf_add_int below) uses the FP ABI.
-- Two successive calls in the cold arm. Both operands of the reversed
-- argument shuffle survive it. The second result is dead. The first
-- result and all three inputs must still arrive bit-for-bit in caller.c.
fpCalls :: String -> Int -> LowFunction
fpCalls name bytes =
  let reserve = if bytes == 0 then [] else [LAlloca 8 bytes 16, LStore LF64 (LReg 1) (LReg 8) 0]
      symbol = if bytes > 1024 then "hostFPHot" else "mlf_lt_int"
      invoke dst a b = LCall [(dst, LF64)] (LSymbol symbol) [(LF64, LReg a), (LF64, LReg b)]
   in LowFunction
        name
        True
        [(0, LPtr), (1, LF64), (2, LF64), (3, LF64), (4, LI64)]
        [LF64]
        [ LowBlock 0 [] (L.append reserve [LCmp 5 LI64 LEq (LReg 4) (LImm 0)]) (LBranch (LReg 5) (LowEdge 1 []) (LowEdge 2 [])),
          LowBlock 1 [] [invoke 6 2 1, invoke 7 1 3, LStore LF64 (LReg 1) (LReg 0) 0, LStore LF64 (LReg 2) (LReg 0) 8, LStore LF64 (LReg 3) (LReg 0) 16] (LRet [LReg 6]),
          LowBlock 2 [] [] (LRet [LReg 1])
        ]

-- Corrupt the actual plans returned by each allocator, retaining
-- the original CFG, full crossings and unweighted interval tables.
checkFPPlans :: IO ()
checkFPPlans =
  let arm bytes = case Select.selectFunction (fpCalls "check" bytes) of
        Left _ -> False
        Right fn -> case assignMachine fn of
          Right (Assigned live (Plan alloc@(A.Allocation homes slots gp saved) normal@(Frame.Frame ps n base os inc lr (LS.FPSaves off fps masks)) _ tmp)) ->
            let bad = V.verifyDeferredCalls Frame.DarwinArm64ABI fn live (A.orderIntervals live)
                replace fp = Frame.Frame ps n base os inc lr fp
                reject fp = rejects (bad alloc (replace fp) tmp)
                valid = L.not (rejects (bad alloc normal tmp))
                corrupt = case IM.lookup 1 tmp of
                  Just [Frame.Frame p l b o i h (LS.FPSaves at m table), second] ->
                    let first = Frame.Frame p l b o i h (LS.FPSaves at 0 table)
                     in popCountInt m == 3 && rejects (bad alloc normal (IM.singleton 1 [first, second])) && rejects (bad (A.Allocation homes slots gp 256) normal tmp)
                  _ -> False
             in valid
                  && if bytes == 0
                    then saved == 0 && corrupt
                    else
                      if bytes > 1024
                        then popCountInt saved == 4 && reject (LS.FPSaves off 0 masks) && rejects (bad (A.Allocation homes slots gp 0) normal tmp)
                        else case IM.lookup 1 masks of
                          Just [m, k] -> popCountInt m == 3 && popCountInt k == 4 && reject (LS.FPSaves off fps (IM.singleton 1 [0, k])) && reject (LS.FPSaves (off - 8) fps masks)
                          _ -> False
          _ -> False
      x64 cc = case X86Select.selectFunction (fpCalls "check" 528) of
        Left _ -> False
        Right fn -> case X86Lower.assignMachineWith cc X86Verify.OptInPublicPair fn of
          Right (X86Lower.Assigned live (X86Lower.Plan alloc@(X86Alloc.Allocation _ _ _ 0) normal@(X86Frame.Frame abi ps n base os inc rbp (LS.FPSaves off 0 masks)) _ tmp)) ->
            let invalid frame = rejects (X86Verify.verifyDeferredCalls cc fn live (X86Alloc.orderIntervals live) alloc frame tmp)
                corrupt fp = invalid (X86Frame.Frame abi ps n base os inc rbp fp)
             in L.not (invalid normal) && IM.member 1 masks && corrupt (LS.FPSaves off 0 IM.empty) && corrupt (LS.FPSaves (off - 8) 0 masks)
          _ -> False
      -- Neither an unconditional loop call nor a branch whose arms
      -- both reach the boxer qualifies. An independent fast cycle does.
      box = Defer.FPBlock 1 [0] False False ["mlf_double"] []
      graph edges other = Defer.guardedBoxes [Defer.FPBlock 0 edges False True [] [], box, Defer.FPBlock 2 other False False [] []]
      guards = IS.member 1 (graph [1, 2] [0]) && IS.null (graph [1] [0]) && IS.null (graph [1, 2] [1])
      homes = LS.Sparse (IM.fromList [(0, LS.FP 0), (1, LS.FP 0)])
      overlap = rejects (Defer.checkFPSite homes 0 1 (IS.singleton 0) [1])
      loop edges = case Defer.loopFPOrder [Defer.LoopBlock 0 [1] (Just (IS.singleton 4)) [([], [4]), ([], [])], Defer.LoopBlock 1 edges Nothing [([4], [])], Defer.LoopBlock 2 [1] (Just (IS.singleton 4)) [([5], [4]), ([], [])]] (LS.Ordered 0 6 [LS.Entry 4 (LS.Interval 2 10 True 1 0)]) of
        LS.Ordered _ _ [LS.Entry _ (LS.Interval _ end _ _ _)] -> end
        _ -> 0
      deepNoBackedge =
        let build i acc =
              if i < 2
                then acc
                else
                  let blk = Defer.LoopBlock i [] Nothing []
                      next = seq blk (blk : acc)
                   in seq next (build (i - 1) next)
            chain =
              Defer.LoopBlock 0 [1] (Just (IS.singleton 4)) [([], [4]), ([], [])]
                : Defer.LoopBlock 1 [] Nothing [([4], [])]
                : build 60001 [Defer.LoopBlock 60002 [60003] Nothing [], Defer.LoopBlock 60003 [] Nothing []]
         in case Defer.loopFPOrder chain (LS.Ordered 0 6 [LS.Entry 4 (LS.Interval 2 10 True 1 0)]) of
              LS.Ordered _ _ [LS.Entry _ (LS.Interval _ end _ _ _)] -> end == 10
              _ -> False
   in if L.all arm [0, 528, 32768] && x64 X64.ABISysV64 && x64 X64.ABIWin64 && guards && overlap && loop [2] == 6 && loop [1, 2] == 10 && deepNoBackedge
        then ioReturn ()
        else panic "FP saves, return overlap or loop guard"

-- Exercise the same cleaned expressions on every object format. The C
-- caller evaluates the original operations using volatile runtime operands.
fpFixture :: [LowFunction]
fpFixture =
  let x = LReg 0
      two = LBits (doubleToBits 2.0)
      scale name op a b = LowFunction name True [(0, LF64)] [LF64] [LowBlock 0 [] [LBin 1 LF64 op a b] (LRet [LReg 1])]
      divide name n = scale name LFDiv x (LBits n)
      branch name cmp rhs =
        LowFunction
          name
          True
          [(0, LF64), (1, LF64)]
          [LI64]
          [ LowBlock 0 [] [LCmp 2 LF64 cmp x rhs] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [] (LRet [LImm 1]),
            LowBlock 2 [] [] (LRet [LImm 0])
          ]
      shared = LBits 0x3f847ae147ae147b
   in L.map
        NCG.cleanLow
        [ scale "fpTwiceL" LFMul two x,
          scale "fpTwiceR" LFMul x two,
          scale "fpTimesOne" LFMul x (LBits (doubleToBits 1.0)),
          scale "fpPlusZero" LFAdd x (LBits 0),
          divide "fpHalf" (doubleToBits 2.0),
          divide "fpNegHalf" (orInt (shiftLInt 1 63) (doubleToBits 2.0)),
          divide "fpTiny" (shiftLInt 1 52),
          divide "fpBig" (shiftLInt 2045 52),
          divide "fpHuge" (shiftLInt 2046 52),
          divide "fpThree" (doubleToBits 3.0),
          branch "fpLT" LFOLt (LReg 1),
          branch "fpEq" LFOEq (LReg 1),
          branch "fpSelf" LFOEq x,
          LowFunction
            "fpShared"
            True
            [(0, LF64)]
            [LF64]
            [LowBlock 0 [] [LBin 1 LF64 LFAdd x shared, LBin 2 LF64 LFSub (LReg 1) shared] (LRet [LReg 2])],
          LowFunction
            "fpZeroStep"
            True
            [(0, LI64)]
            [LI64]
            [LowBlock 0 [] [LOverflow 1 2 LSub x (LImm 0)] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])), LowBlock 1 [] [] LTrap, LowBlock 2 [] [] (LRet [LReg 1])]
        ]

-- Exercise adjacent variable-length expansions, with x and the output
-- pointer live across every RAX:RDX clobber. The C caller checks the
-- same sequence independently with volatile signed division.
signedDivisors :: [Int]
signedDivisors =
  let both d = [d, 0 - d]
      p31 = shiftLInt 1 31
      p62 = shiftLInt 1 62
   in 1 : L.concatMap both [2, 4, 8, 64, p31, shiftLInt 1 32, p62, 3, 5, 7, 9, 10, 60, 139968, 279936, p31 - 1, p31 + 1, p62 - 1, p62 + 1, 9223372036854775807]

divResults :: String -> [Int] -> LowFunction
divResults name divisors =
  let pairs i ds = case ds of
        [] -> []
        d : rest ->
          let q = 2 + 2 * i
              r = q + 1
           in LBin q LI64 LSDiv (LReg 0) (LImm d)
                : LBin r LI64 LSRem (LReg 0) (LImm d)
                : LStore LI64 (LReg q) (LReg 1) (16 * i)
                : LStore LI64 (LReg r) (LReg 1) (16 * i + 8)
                : pairs (i + 1) rest
   in LowFunction name True [(0, LI64), (1, LPtr)] [] [LowBlock 0 [] (pairs 0 divisors) (LRet [])]

divConstants :: LowFunction
divConstants = divResults "divConstants" signedDivisors

checkDivPlans :: Bool
checkDivPlans =
  let none d = case LS.planSignedDiv64 d of
        Nothing -> True
        _ -> False
      magic d m s f = case LS.planSignedDiv64 d of
        Just (LS.DivMagic x k a) -> x == m && k == s && a == f
        _ -> False
      one = case LS.planSignedDiv64 1 of
        Just LS.DivOne -> True
        _ -> False
      power = case LS.planSignedDiv64 (0 - shiftLInt 1 62) of
        Just (LS.DivPow2 62 True) -> True
        _ -> False
      -- Count real divides after lowering, including both operands of
      -- the separate hardware-only cases. Never execute division by zero.
      arm i = case i of
        ASDiv _ _ _ -> True
        _ -> False
      x64 i = case i of
        X64.XIdiv _ -> True
        _ -> False
      divisions n fn =
        let a abi = case lowerFunctionFor abi fn of
              Right code -> L.length (L.filter arm code) == n
              Left _ -> False
            x abi = case X86Lower.lowerFunction abi (\_ -> Nothing) fn of
              Right code -> L.length (L.filter x64 code) == n
              Left _ -> False
         in L.all a [Frame.DarwinArm64ABI, Frame.LinuxAAPCS64] && L.all x [X64.ABISysV64, X64.ABIWin64]
      special = [0, 0 - 1, shiftLInt 1 63]
   in one
        && power
        && L.all none special
        && magic (0 - 3) 6148914691236517205 1 (0 - 1)
        && magic 279936 4318579316753219217 16 0
        && divisions 0 divConstants
        && L.all (\d -> divisions 2 (divResults "special" [d])) special

-- In particular, three matching i32 views must not pass the more
-- general DivRem type check.
checkHighMultiply :: Bool
checkHighMultiply =
  let valid dst a b =
        let op = X86Machine.DivRem X86Machine.MDivSMulH (dst 2) (a 0) (b 1)
            block = X86Machine.MachineBlock 0 [op, X86Machine.Return []] []
            fn = X86Machine.MachineFunction "high" True [(0, LI64), (1, LI64)] [] [block]
            policy = X86Verify.StrictReturns (\_ -> Nothing)
         in L.not (rejects (X86Verify.verifyMachine X64.ABISysV64 policy fn))
      wide = X64.VInt
      narrowReg = X64.VE
   in valid wide wide wide
        && L.not (valid narrowReg narrowReg narrowReg || valid narrowReg wide wide || valid wide narrowReg wide || valid wide wide narrowReg)

-- Force a materialized dividend and adjacent wide remainder plans, then
-- check both the returned supply and every negative definition.
checkDivTemps :: Bool
checkDivTemps =
  let ops = L.map (\i -> LBin i LI64 LSRem (LImm 123) (LImm 4611686018427387905)) (indices 1 5)
      dense n ids =
        let ts = L.filter (\i -> i < 0) ids
         in IS.size (IS.fromList ts) == L.length ts && L.length ts == 0 - 1 - n && L.all (\i -> i > n) ts
      arm i = L.mapMaybe M.virtualId (L.snd (M.operands i))
      x64 i = L.mapMaybe X86Machine.virtualId (L.snd (X86Machine.operands i))
      a = L.foldEither (Select.selectInst (Select.Aliases IM.empty)) (Select.Body (0 - 1) []) ops
      x = L.foldEither (X86Select.selectInst (X86Select.Aliases IM.empty)) (X86Select.Body (0 - 1) []) ops
   in case (a, x) of
        (Right (Select.Body na ra), Right (X86Select.Body nx rx)) -> dense na (L.concatMap arm ra) && dense nx (L.concatMap x64 rx)
        _ -> False

commonFixture :: [LowFunction]
commonFixture =
  [ divConstants,
    divResults "divMinusOne" [0 - 1],
    divResults "divMin" [shiftLInt 1 63],
    fpCalls "fpDefer" 0,
    fpCalls "fpNormal" 528,
    fpCalls "fpHot" 32768,
    reverseEdge,
    callLoop,
    multiSiteCold,
    cyclicColdLoop,
    volatileLeafX64,
    prB3d2ZeroConst,
    prB3d2BranchOverflowSubMin,
    prB3d2BranchOverflowMulUnfused,
    prB3d2OverflowFlagSecondUse,
    prB3d2SelectAliases,
    prB3d2SelectPredAlias,
    prB3d2DeferredNoRedirect,
    prB3d2AllocaEdgeDense,
    prB3d2AllocaEdgeSparse,
    guarded,
    terminal True,
    terminal False,
    aliasEdge,
    indirectSwap,
    mixedDispatch,
    guardOne "guardOne" 0,
    guardOne "guardOriginal" 1,
    guardOne "guardShared" 2,
    bitField "bitField" False,
    bitField "bitFieldShared" True,
    dispatch,
    bitcastMask,
    masked "flag" 15 0,
    masked "topBit" (shiftLInt 1 63) 0,
    masked "flagWord" 15 1,
    masked "flagShared" 15 2,
    stack,
    stackFromZero,
    pressure,
    pressureBump 32 3 [],
    sparseBump,
    stackBump1,
    rbpSixLive,
    storeImmCheck,
    sharedBump,
    rcxAcrossBump,
    nanOrdered,
    win64MixedArgs,
    win64BigFrame,
    pairWords,
    floats,
    counts,
    narrow,
    branchCall,
    exchange,
    taggedAdd "taggedAdd" False,
    taggedAdd "comparedAdd" True
  ]

fixture :: [LowFunction]
fixture =
  L.append
    commonFixture
    [ mixed,
      overflowSelect "subTwo" LSub 2 False,
      overflowSelect "negativePage" LAdd (0 - 4096) False,
      overflowSelect "sharedOverflow" LSub (0 - 1) True,
      overflow "checkedAdd" LAdd,
      overflow "checkedSub" LSub,
      overflow "checkedMul" LMul
    ]

win64Fixture :: [LowFunction]
win64Fixture =
  L.append
    commonFixture
    [ mixedWith False,
      overflowSelectOut "subTwo" LSub 2 False,
      overflowSelectOut "negativePage" LAdd (0 - 4096) False,
      overflowSelectOut "sharedOverflow" LSub (0 - 1) True,
      overflowOut "checkedAdd" LAdd,
      overflowOut "checkedSub" LSub,
      overflowOut "checkedMul" LMul
    ]

emitOne :: Object -> LowFunction -> Either String Object
emitOne obj fn = case fn of
  LowFunction name _ _ _ _ -> case lowerPositioned fn of
    Left err -> Left err
    Right code -> addPositioned name Exported code obj

rejects :: forall a. Either String a -> Bool
rejects result = case result of
  Left _ -> True
  Right _ -> False

-- Compare every endpoint, register bank, use count, ABI preference,
-- live-through set and final register assignment with the graph path.
sameTable :: forall a. (a -> a -> Bool) -> A.Registers a -> A.Registers a -> Bool
sameTable equal xs ys =
  let count table = A.foldRegs (\n _ _ -> n + 1) 0 table
      check ok key x = case A.lookupReg key ys of
        Nothing -> False
        Just y -> ok && equal x y
   in count xs == count ys && A.foldRegs check True xs

sameHome :: A.Home -> A.Home -> Bool
sameHome a b = case (a, b) of
  (A.GP i, A.GP j) -> i == j
  (A.FP i, A.FP j) -> i == j
  (A.Spill i, A.Spill j) -> i == j
  _ -> False

sameRange :: A.Interval -> A.Interval -> Bool
sameRange (A.Interval a b c d e) (A.Interval f g h i j) =
  a == f && b == g && c == h && d == i && e == j

-- Compare the normal frame decision with the full stack planner,
-- including functions that cannot use the dense register table.
frameAgrees :: LowFunction -> Bool
frameAgrees low = case Select.selectFunction low of
  Left _ -> False
  Right machine ->
    let alloc = A.Allocation (A.Sparse IM.empty) 3 (A.bit 19) 0
        offsetExists table ok key value = case IM.lookup key table of
          Nothing -> False
          Just other -> ok && value == other
     in case (Frame.buildFrame machine alloc, Frame.buildPlanned Frame.General machine alloc) of
          (Right a@(Frame.Frame _ n base offsets incoming calls _), Right b@(Frame.Frame _ m pos stack args lr _)) ->
            Frame.frameSize a
              == Frame.frameSize b
              && n
              == m
              && base
              == pos
              && incoming
              == args
              && calls
              == lr
              && IM.size offsets
              == IM.size stack
              && IM.foldlWithKey (offsetExists stack) True offsets
          _ -> False

invalidFrame :: Bool
invalidFrame =
  let frame bytes align =
        M.MachineFunction
          "invalidFrame"
          []
          []
          [M.MachineBlock 0 [M.FrameIndex (VInt 0) bytes align, M.Return []] []]
   in rejects (assignMachine (frame 8 3))
        && rejects (assignMachine (frame 67108865 16))
        && rejects (assignMachine (frame (0 - 1) 8))

agree :: Bool -> LowFunction -> Bool
agree required low = case Select.selectFunction low of
  Left _ -> False
  Right machine -> case Dense.prepare machine of
    Nothing -> L.not required
    Just (Dense.Dense (A.Ranges compact crossed) sorted _) ->
      case V.verifyMachine machine of
        Left _ -> False
        Right general@(A.Ranges sparse through) ->
          let A.Allocation homes slots saved fps = A.allocateOrdered sorted crossed
              A.Allocation expected count mask fpMask = A.allocateRanges general
           in IS.size crossed
                == IS.size through
                && IS.null (IS.difference crossed through)
                && sameTable sameRange sparse compact
                && sameTable sameHome expected homes
                && fps
                == fpMask
                && slots
                == count
                && saved
                == mask

-- The invariant first argument is read by a call, and again only
-- after taking the backedge. It must be live through that call.
invariantLoop :: LowFunction
invariantLoop =
  LowFunction
    "invariantLoop"
    False
    [(0, LI64), (1, LI64)]
    [LI64]
    [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 1])),
      LowBlock
        1
        [(2, LI64)]
        [ LCall [(3, LI64)] (LSymbol "hostCall") [(LI64, LReg 0), (LI64, LReg 2)],
          LCmp 4 LI64 LEq (LReg 3) (LImm 0)
        ]
        (LBranch (LReg 4) (LowEdge 2 []) (LowEdge 1 [LReg 3])),
      LowBlock 2 [] [] (LRet [LReg 3])
    ]

-- A definition on the forward edge to block 2 is insufficient.
-- Propagating block 2's demands through block 3 must reject this use.
uncoveredInput :: Bool
uncoveredInput =
  let branch n = M.Native (AB n)
      fn =
        M.MachineFunction
          "uncovered"
          [(0, LI64)]
          [LI64]
          [ M.MachineBlock 0 [M.Native (ACBZ (VInt 0) 1), branch 3] [1, 3],
            M.MachineBlock 1 [M.Constant (VInt 2) 1, branch 2] [2],
            M.MachineBlock 2 [M.Return [(LI64, M.Reg (VInt 2))]] [],
            M.MachineBlock 3 [branch 2] [2]
          ]
   in rejects (assignMachine fn) && rejects (V.verifyMachine fn)

fallbacks :: Bool
fallbacks =
  let sparse v = M.MachineFunction "sparse" [] [] [M.MachineBlock 0 [M.Constant (VInt v) 1, M.Return []] []]
      fallback fn = case Dense.prepare fn of
        Just _ -> False
        Nothing -> L.not (rejects (assignMachine fn))
      loop fn = case Select.selectFunction fn of
        Left _ -> False
        Right selected -> fallback selected
   in fallback (sparse (shiftLInt 1 62))
        && fallback (sparse (shiftLInt 1 63))
        && agree True callLoop
        && agree True invariantLoop
        && uncoveredInput
        && loop reverseEdge

-- Results share one ABI counter only when they use the same bank.
-- The graph allocator derives its preferences independently.
resultHints :: LowType -> LowType -> Bool
resultHints first second =
  let fn =
        LowFunction
          "resultHints"
          False
          []
          []
          [ LowBlock
              0
              []
              [ LCall [(0, first), (1, second)] (LSymbol "pair") [],
                LCall [] (LSymbol "effect") []
              ]
              (LRet [])
          ]
   in agree True fn

-- All input registers remain live through a call. Exercise every bit
-- of the compact mask, then the first positions in the wide path.
allLive :: Int -> Bool
allLive count =
  let ids = indices 0 count
      params = L.map (\v -> (v, LI64)) ids
      args = L.map (\v -> (LI64, LReg v)) ids
      body = [LCall [] (LSymbol "barrier") [], LCall [] (LSymbol "use") args]
   in agree True (LowFunction "allLive" False params [] [LowBlock 0 [] body (LRet [])])

-- Repeated immediate stores each require just one scratch id. The
-- indirect symbol and large displacement need distinct ids even when
-- those stores are adjacent to another two-instruction expansion.
scratchIds :: Bool
scratchIds =
  let stores = L.replicate 32 (LStore LI64 (LImm 27) (LReg 0) 8)
      also =
        [ LStore LI64 (LReg 1) (LSymbol "cells") 8,
          LStore LI64 (LImm 23) (LSymbol "cells") 65536,
          LStore LI64 (LImm 29) (LReg 0) 0
        ]
      emit = Select.selectInst (Select.Aliases IM.empty)
      init = Select.Body (0 - 1) []
      definitions i = case M.operands i of
        (_, outputs) -> L.mapMaybe M.virtualId outputs
   in case L.foldEither emit init stores of
        Left _ -> False
        Right body@(Select.Body n _) -> case L.foldEither emit body also of
          Left _ -> False
          Right (Select.Body next rev) ->
            let ids = L.concatMap definitions rev
             in n == 0 - 33 && IS.size (IS.fromList ids) == L.length ids && L.all (\v -> next < v && v < 0) ids

checkDense :: IO ()
checkDense =
  if fallbacks
    && agree True (guardOne "dense" 0)
    && agree True aliasEdge
    && agree True pressure
    && resultHints LI64 LI64
    && resultHints LI64 LF64
    && resultHints LF64 LI64
    && resultHints LF64 LF64
    && L.all allLive [0, 1, 61, 62, 63, 64, 65]
    && scratchIds
    && invalidFrame
    && L.all frameAgrees (L.append fixture IntegerMatrix.integerMatrix)
    && L.all (agree False) (L.append fixture IntegerMatrix.integerMatrix)
    then ioReturn ()
    else panic "dense and graph allocation mismatch"

invalidMachine :: Bool
invalidMachine =
  let bad body successors =
        let machine = M.MachineFunction "bad" [] [] [M.MachineBlock 0 body successors]
         in rejects (V.verifyMachine machine) && rejects (assignMachine machine)
      ret = M.Return []
      make k = M.Constant (VInt k) k
      aliases = A.Ranges (A.Sparse (IM.fromList [(1, A.Interval 0 2 False 1 0), (2, A.Interval 2 3 False 1 0)])) IS.empty
      shared = A.Allocation (A.Sparse (IM.fromList [(1, A.GP 0), (2, A.GP 0)])) 0 0 0
      cross = A.Ranges (A.Sparse (IM.singleton 1 (A.Interval 0 8 False 1 0))) (IS.singleton 1)
      early = A.Allocation (A.Sparse (IM.singleton 1 (A.GP 7))) 0 0 0
   in bad [M.Native (ACSet (VW 1) CEQ), ret] []
        && bad [M.Native (AMov (VInt 1) (X 18)), ret] []
        && bad [M.Native (AMov XZR XZR), ret] []
        && bad [make 1, M.Constant (VFloat 1) 0, ret] []
        && bad [make 1, M.Native (AStore 64 (VFloat 1) (VInt 1) 0), ret] []
        && bad [M.Native (AMov (VInt 1) (VInt 2)), ret] []
        && bad [make 1, M.Parallel [(VW 2, M.Reg (VW 1)), (VInt 2, M.Literal 0)], ret] []
        && bad [M.Call [(1, LI64), (1, LF64)] (M.Symbol "duplicate") [], ret] []
        && bad [M.Call [(1, LI64), (2, LI64), (3, LI64)] (M.Symbol "large") [], ret] []
        && bad [M.Return [(LI64, M.Literal 0)]] []
        && bad [make 1, M.Native (AB 1)] [1]
        && bad [M.FrameIndex (VInt 2) 16 16, M.Native (AB 0)] [0]
        && bad [M.Native (AB 0)] []
        && bad [M.Bump (VInt 8) 32 1 0 0] [0, 0]
        && rejects (lowerFunction (pressureBump 32 1 []))
        && rejects (lowerFunction (pressureBump 24 3 []))
        && rejects (lowerFunction (pressureBump 32 3 [LCall [] (LSymbol "collect") []]))
        && bad [ret, ret] []
        && rejects (V.verifyAllocation aliases shared)
        && rejects (V.verifyAllocation cross early)
        && rejects (V.verifyPhysical [AMov (VInt 1) (X 0), ARet])
        && rejects (V.verifyPhysical [AAddI (X 0) (X 0) 4097, ARet])
        && rejects (V.verifyPhysical [ASubI SP SP 8, ABL "hostCall", AAddI SP SP 8, ARet])
        && rejects (V.verifyPhysical [ASubI SP SP 16, ARet])
        && rejects (V.verifyPhysical [ALabel 0, AB 1])

-- Test-and-branch has only 14 signed word-offset bits. Expansion must
-- invert the guard and skip a single long-range unconditional branch.
-- Local branches must use function-relative coordinates, even when
-- code starts at a nonzero section offset and spans an address pair.
-- The relocation itself keeps its section-relative offset.
positionChecks :: Bool
positionChecks =
  let placed code = case F.position code of
        Left _ -> False
        Right ready -> case V.verifyPositioned ready of
          Left _ -> False
          Right () -> case F.encodePositioned (F.Code 12 F.CodeEnd F.NoFixups) ready of
            Right (F.Code 28 (F.CodePair 0x17fffffd _ (F.CodePair _ 0x14000003 F.CodeEnd)) (F.Fixup 16 _ (F.PagePair 1) F.NoFixups)) -> True
            _ -> False
      bad code = case F.position code of
        Left _ -> True
        Right ready -> rejects (V.verifyPositioned ready)
      unbalanced code = bad code && rejects (V.verifyPhysical code)
      twoReturns = [ASubI SP SP 16, ACBNZ (X 0) 7, AAddI SP SP 16, ARet, ALabel 7, AAddI SP SP 16, ARet]
      balanced = case F.position twoReturns of
        Left _ -> False
        Right ready -> case V.verifyPositioned ready of
          Left _ -> False
          Right () -> case V.verifyPhysical twoReturns of
            Left _ -> False
            Right () -> True
      limit = case F.position [ARet] of
        Left _ -> False
        Right ready -> rejects (F.encodePositioned (F.Code 2147483644 F.CodeEnd F.NoFixups) ready)
   in placed [ALabel 0, AB 1, AAddress (X 1) "external", ALabel 1, AB 0]
        && bad [ALabel 1, ALabel 1, ARet]
        && bad [AB 1, ARet]
        && bad [ACBNZ (X 0) 1, ALabel 1]
        && bad [ASubI SP SP 16, ARet]
        && bad [AAddI SP SP 8, ARet]
        && unbalanced [ASubI SP SP 16, ACBNZ (X 0) 7, AAddI SP SP 16, ALabel 7, ARet]
        && unbalanced [ASubI SP SP 16, AB 7, AAddI SP SP 16, ARet, ALabel 7, ARet]
        && balanced
        && rejects (F.encodeFunction F.emptyCode [])
        && limit

-- PR-B3e-3: post-Alloc whole-block hot/cold ordering soundness, anti-diamond,
-- allocFuel/prim2/parity-provenance/neg-temp/redef-clobber/cycle/seed-cycle
-- rejections, cold-island sinking, deferred prologue & bidirectional Arm64 TBZ
-- (+/-32 KiB) / b.cond (+/-1 MiB) / X86_64 >32 KiB rel32 encode checks.
checkPrB3e3HotCold :: IO ()
checkPrB3e3HotCold =
  let require msg ok = if ok then ioReturn () else panic ("PR-B3e-3 hot/cold check failed: " ++ msg)
      blkLabel (LayoutBlock l _ _ _ _ _ _ _ _ _ _ _) = l
      orderedLabels bs = L.map blkLabel (orderHotCold (\b -> b) bs)
      posOf target xs = go 0 xs
        where
          go i rem =
            seq
              i
              ( case rem of
                  [] -> 0 - 1
                  x : more -> if x == target then i else go (i + 1) more
              )
      guardInt lbl r = Just (GuardEdge lbl coldKindInt False [r])
      -- A shared fallback may sink only when both original branches
      -- reach it by Bump.no. Deduplication must not turn a malformed
      -- three-edge terminator into a proven two-way branch.
      sharedFallback label failure successors =
        let slow = 0 - 7
         in [ LayoutBlock 0 False 0 True True False Nothing Nothing 0 [] IS.empty [1, label],
              LayoutBlock 1 False 0 True True False (Just slow) Nothing 0 [] IS.empty [4, slow],
              LayoutBlock label False 0 True True False failure Nothing 0 [] IS.empty successors,
              LayoutBlock slow False 1 False True False Nothing Nothing 0 [] IS.empty [4],
              LayoutBlock 4 False 0 True True True Nothing Nothing 0 [] IS.empty []
            ]
      slowLabel = 0 - 7
      fallbackLabels label failure successors = orderedLabels (sharedFallback label failure successors)
      -- 1. Anti-diamond: hot header H (lbl 1, entered by normal edge from entry 0)
      --    branches to cold seed 2 and hot join 3. Only seed 2 may sink; H stays hot!
      antiDiamond =
        [ LayoutBlock 0 False 0 True True False Nothing Nothing 0 [] IS.empty [1, 3],
          LayoutBlock 1 False 0 True True False Nothing (guardInt 2 0) 0 [] IS.empty [2, 3],
          LayoutBlock 2 False 1 True True False Nothing Nothing coldKindInt [0] IS.empty [3],
          LayoutBlock 3 False 0 True True True Nothing Nothing 0 [] IS.empty []
        ]
      -- 2. allocFuel-exhausted hot construct (non-Bump.no edge -> allCold=False, allColdBump=True,
      --    entered by normal edge) MUST NOT sink.
      hotConstruct =
        [ LayoutBlock 0 False 0 True True False Nothing Nothing 0 [] IS.empty [1, 2],
          LayoutBlock 1 False 1 False True False Nothing Nothing 0 [] IS.empty [2],
          LayoutBlock 2 False 0 True True True Nothing Nothing 0 [] IS.empty []
        ]
      -- 3. Unconditional mlf_prim2 (allCold=True, NOT entered by proven guard fail) MUST NOT sink.
      uncondCold =
        [ LayoutBlock 0 False 0 True True False Nothing Nothing 0 [] IS.empty [1],
          LayoutBlock 1 False 1 True True False Nothing Nothing coldKindInt [0] IS.empty [2],
          LayoutBlock 2 False 0 True True True Nothing Nothing 0 [] IS.empty []
        ]
      -- 4. Cyclic non-seed region {1,2} entered solely by guard-fail edges MUST NOT sink (Kahn rejection);
      --    only trap seed 3 sinks.
      cyclicIsland =
        [ LayoutBlock 0 False 0 True True False Nothing (guardInt 1 0) 0 [] IS.empty [1, 4],
          LayoutBlock 1 False 0 True True False Nothing Nothing 0 [] IS.empty [2, 3],
          LayoutBlock 2 False 0 True True False Nothing (guardInt 1 0) 0 [] IS.empty [1, 3],
          LayoutBlock 3 True 0 True True False Nothing Nothing 0 [] IS.empty [],
          LayoutBlock 4 False 0 True True True Nothing Nothing 0 [] IS.empty []
        ]
      -- 4b. Seed re-entry cycle (P1-03): 0 -> (3, 1), 1 -> (3, 2), 2 (cold seed + guard -> 1) -> (3, 1), 3 (ret).
      --     1 -> 2 -> 1 closes a cycle through reached seed 2, so 1 MUST stay hot (never [0, 3, 1, 2])!
      seedReentryCycle =
        [ LayoutBlock 0 False 0 True True False Nothing (guardInt 1 0) 0 [] IS.empty [3, 1],
          LayoutBlock 1 False 0 True True False Nothing (guardInt 2 0) 0 [] IS.empty [3, 2],
          LayoutBlock 2 False 1 True True False Nothing (guardInt 1 0) coldKindInt [0] IS.empty [3, 1],
          LayoutBlock 3 False 0 True True True Nothing Nothing 0 [] IS.empty []
        ]
      -- 4c. Two-seed mutual cycle (R2 P1-03): 0 -> (3, 1), 1 (cold seed + guard -> 2) -> (3, 2),
      --     2 (cold seed + guard -> 1) -> (3, 1), 3 (ret). Both 1 and 2 belong to a seed-only cycle
      --     so neither may sink (exact [0, 1, 2, 3])!
      twoSeedCycle =
        [ LayoutBlock 0 False 0 True True False Nothing (guardInt 1 0) 0 [] IS.empty [3, 1],
          LayoutBlock 1 False 1 True True False Nothing (guardInt 2 0) coldKindInt [0] IS.empty [3, 2],
          LayoutBlock 2 False 1 True True False Nothing (guardInt 1 0) coldKindInt [0] IS.empty [3, 1],
          LayoutBlock 3 False 0 True True True Nothing Nothing 0 [] IS.empty []
        ]
      -- 4d. Two-seed cycle with independent acyclic trap seed 4: cyclic {1, 2} rejected, trap 4 retained!
      twoSeedCyclePlusTrap =
        [ LayoutBlock 0 False 0 True True False Nothing (guardInt 1 0) 0 [] IS.empty [3, 1],
          LayoutBlock 1 False 1 True True False Nothing (guardInt 2 0) coldKindInt [0] IS.empty [3, 2],
          LayoutBlock 2 False 1 True True False Nothing (guardInt 1 0) coldKindInt [0] IS.empty [3, 1],
          LayoutBlock 3 False 0 True True False Nothing Nothing 0 [] IS.empty [4, 5],
          LayoutBlock 4 True 0 True True False Nothing Nothing 0 [] IS.empty [],
          LayoutBlock 5 False 0 True True True Nothing Nothing 0 [] IS.empty []
        ]
      -- 5. Positive multi-block acyclic emitBoxedBinary cold island (1 -> 2 -> seed 3 -> join 4):
      boxedIsland =
        [ LayoutBlock 0 False 0 True True False Nothing (guardInt 1 0) 0 [] IS.empty [4, 1],
          LayoutBlock 1 False 0 True True False Nothing Nothing 0 [] IS.empty [2],
          LayoutBlock 2 False 0 True True False Nothing (guardInt 3 0) 0 [] IS.empty [4, 3],
          LayoutBlock 3 False 1 True True False Nothing Nothing coldKindInt [0] IS.empty [4],
          LayoutBlock 4 False 0 True True True Nothing Nothing 0 [] IS.empty []
        ]
      -- 6. Real LowIR function exercising proven readyTest->mlf.force.deferred + LTrap
      --    lowered across all 4 ABIs (DarwinArm64, LinuxAAPCS64, SysV64, Win64) with
      --    deferred-prologue + verifyPositioned + verifyPositionedSaved validation!
      realHotColdFn =
        LowFunction
          "hotColdVerify"
          False
          [(0, LGc), (1, LI1)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 2 LI64 (LBitcast LGc) (LReg 0),
                LBin 3 LI64 LAnd (LReg 2) (LImm 15),
                LCmp 4 LI64 LNe (LReg 3) (LImm 0)
              ]
              (LBranch (LReg 4) (LowEdge 2 [LReg 0]) (LowEdge 1 [])),
            LowBlock
              1
              []
              [LCall [(5, LGc)] (LSymbol "mlf.force.deferred") [(LGc, LReg 0)]]
              (LJump (LowEdge 2 [LReg 5])),
            LowBlock
              2
              [(6, LGc)]
              []
              (LBranch (LReg 1) (LowEdge 3 []) (LowEdge 4 [])),
            LowBlock 3 [] [] LTrap,
            LowBlock 4 [] [] (LRet [LReg 6])
          ]
      sunkOrderOk labels =
        let p0 = posOf 0 labels
            p1 = posOf 1 labels
            p2 = posOf 2 labels
            p3 = posOf 3 labels
            p4 = posOf 4 labels
         in p0 == 0 && p2 > 0 && p4 > p2 && p1 > p4 && p3 > p1
      arm64SunkOk = case Select.selectFunction realHotColdFn of
        Right (M.MachineFunction _ _ _ bs) ->
          sunkOrderOk (L.map (\(M.MachineBlock l _ _) -> l) (orderHotCold summarizeLayoutBlock bs))
        Left _ -> False
      x64SunkOk = case X86Select.selectFunction realHotColdFn of
        Right (X86Machine.MachineFunction _ _ _ _ bs) ->
          sunkOrderOk (L.map (\(X86Machine.MachineBlock l _ _) -> l) (orderHotCold X86Lower.summarizeLayoutBlock bs))
        Left _ -> False
      lowerAll4Ok fn =
        let a1 = case lowerPositionedFor Frame.DarwinArm64ABI fn of Right _ -> True; Left _ -> False
            a2 = case lowerPositionedFor Frame.LinuxAAPCS64 fn of Right _ -> True; Left _ -> False
            x1 = case X86Lower.lowerPositioned X64.ABISysV64 (\_ -> Nothing) fn of Right _ -> True; Left _ -> False
            x2 = case X86Lower.lowerPositioned X64.ABIWin64 (\_ -> Nothing) fn of Right _ -> True; Left _ -> False
         in a1 && a2 && x1 && x2
      -- 6b. Real LowIR LTryBump -> mlf.construct.1 cold bump fallback MUST sink after hot join/ret,
      --     while unconditional mlf_prim2 MUST stay hot (never sink) across both Arm64 & x86_64 + 4 ABIs!
      realBumpColdFn =
        LowFunction
          "bumpColdVerify"
          False
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock 0 [] [] (LTryBump 16 1 1 2),
            LowBlock
              1
              [(2, LPtr)]
              [LStore LI64 (LImm 268) (LReg 2) 0, LStore LGc (LReg 0) (LReg 2) 8, LUnary 3 LGc (LBitcast LPtr) (LReg 2)]
              (LJump (LowEdge 3 [LReg 3])),
            LowBlock
              2
              []
              [LCall [(4, LGc)] (LSymbol "mlf.construct.1") [(LI64, LImm 7), (LGc, LReg 0)]]
              (LJump (LowEdge 3 [LReg 4])),
            LowBlock 3 [(5, LGc)] [] (LRet [LReg 5])
          ]
      bumpOrderOk labels =
        let p0 = posOf 0 labels
            p1 = posOf 1 labels
            p2 = posOf 2 labels
            p3 = posOf 3 labels
         in p0 == 0 && p1 > 0 && p3 > p1 && p2 > p3
      arm64BumpOk = case Select.selectFunction realBumpColdFn of
        Right (M.MachineFunction _ _ _ bs) ->
          bumpOrderOk (L.map (\(M.MachineBlock l _ _) -> l) (orderHotCold summarizeLayoutBlock bs))
        Left _ -> False
      x64BumpOk = case X86Select.selectFunction realBumpColdFn of
        Right (X86Machine.MachineFunction _ _ _ _ bs) ->
          bumpOrderOk (L.map (\(X86Machine.MachineBlock l _ _) -> l) (orderHotCold X86Lower.summarizeLayoutBlock bs))
        Left _ -> False
      realUncondPrim2Fn =
        LowFunction
          "uncondPrim2HotVerify"
          False
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock 0 [] [] (LJump (LowEdge 1 [])),
            LowBlock
              1
              []
              [LCall [(2, LGc)] (LSymbol "mlf_prim2") [(LI64, LImm 12), (LGc, LReg 0), (LGc, LReg 1)]]
              (LJump (LowEdge 2 [LReg 2])),
            LowBlock 2 [(3, LGc)] [] (LRet [LReg 3])
          ]
      arm64UncondOk = case Select.selectFunction realUncondPrim2Fn of
        Right (M.MachineFunction _ _ _ bs) ->
          L.eqList (==) (L.map (\(M.MachineBlock l _ _) -> l) (orderHotCold summarizeLayoutBlock bs)) [0, 1, 2]
        Left _ -> False
      x64UncondOk = case X86Select.selectFunction realUncondPrim2Fn of
        Right (X86Machine.MachineFunction _ _ _ _ bs) ->
          L.eqList (==) (L.map (\(X86Machine.MachineBlock l _ _) -> l) (orderHotCold X86Lower.summarizeLayoutBlock bs)) [0, 1, 2]
        Left _ -> False
      -- 6c. P1-02 / P1-02a / P1-02b negative & positive tests on BOTH Arm64 and x86_64:
      --     (1) Ordinary LI64 parity branch (n & 1) != 0 calling mlf_prim2(6, a, b) (PConcatString)
      --     (1b) Same-operand mask-1 branch (x & 1) != 0 calling mlf_prim2(6, x, y) (isolates whitelist)
      --     (2) Ordinary LI64 parity branch (n & 1) != 0 calling mlf_add_int(a, b) on unrelated operands
      --     (3) Mask-1 branch (x & 1) != 0 calling mlf.force.deferred(x) (wrong callee kind)
      --     (3b) R2 P1-02a: t = 3 & n; u = t & 1; if u != 0 then join else fallback (negative temp!)
      --     (4) Positive control: proven ((x & y) & 1) != 0 -> mlf_add_int(x, y) MUST sink block 1!
      block1StaysHotArm64 fn = case Select.selectFunction fn of
        Right (M.MachineFunction _ _ _ bs) ->
          let labels = L.map (\(M.MachineBlock l _ _) -> l) (orderHotCold summarizeLayoutBlock bs)
              p0 = posOf 0 labels
              p1 = posOf 1 labels
              p2 = posOf 2 labels
           in p0 == 0 && p1 > 0 && p2 > p1
        Left _ -> False
      block1StaysHotX64 fn = case X86Select.selectFunction fn of
        Right (X86Machine.MachineFunction _ _ _ _ bs) ->
          let labels = L.map (\(X86Machine.MachineBlock l _ _) -> l) (orderHotCold X86Lower.summarizeLayoutBlock bs)
              p0 = posOf 0 labels
              p1 = posOf 1 labels
              p2 = posOf 2 labels
           in p0 == 0 && p1 > 0 && p2 > p1
        Left _ -> False
      parityConcatFn =
        LowFunction
          "parityConcatHot"
          False
          [(0, LI64), (1, LGc), (2, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LBin 3 LI64 LAnd (LReg 0) (LImm 1),
                LCmp 4 LI64 LNe (LReg 3) (LImm 0)
              ]
              (LBranch (LReg 4) (LowEdge 2 [LReg 1]) (LowEdge 1 [])),
            LowBlock
              1
              []
              [LCall [(5, LGc)] (LSymbol "mlf_prim2") [(LI64, LImm 6), (LGc, LReg 1), (LGc, LReg 2)]]
              (LJump (LowEdge 2 [LReg 5])),
            LowBlock 2 [(6, LGc)] [] (LRet [LReg 6])
          ]
      parityConcatSameArgFn =
        LowFunction
          "parityConcatSameArgHot"
          False
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 2 LI64 (LBitcast LGc) (LReg 0),
                LBin 3 LI64 LAnd (LReg 2) (LImm 1),
                LCmp 4 LI64 LNe (LReg 3) (LImm 0)
              ]
              (LBranch (LReg 4) (LowEdge 2 [LReg 0]) (LowEdge 1 [])),
            LowBlock
              1
              []
              [LCall [(5, LGc)] (LSymbol "mlf_prim2") [(LI64, LImm 6), (LGc, LReg 0), (LGc, LReg 1)]]
              (LJump (LowEdge 2 [LReg 5])),
            LowBlock 2 [(6, LGc)] [] (LRet [LReg 6])
          ]
      parityUnrelatedIntFn =
        LowFunction
          "parityUnrelatedIntHot"
          False
          [(0, LI64), (1, LGc), (2, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LBin 3 LI64 LAnd (LReg 0) (LImm 1),
                LCmp 4 LI64 LNe (LReg 3) (LImm 0)
              ]
              (LBranch (LReg 4) (LowEdge 2 [LReg 1]) (LowEdge 1 [])),
            LowBlock
              1
              []
              [LCall [(5, LGc)] (LSymbol "mlf_add_int") [(LGc, LReg 1), (LGc, LReg 2)]]
              (LJump (LowEdge 2 [LReg 5])),
            LowBlock 2 [(6, LGc)] [] (LRet [LReg 6])
          ]
      parityWrongKindForceFn =
        LowFunction
          "parityWrongKindForceHot"
          False
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 2 LI64 (LBitcast LGc) (LReg 0),
                LBin 3 LI64 LAnd (LReg 2) (LImm 1),
                LCmp 4 LI64 LNe (LReg 3) (LImm 0)
              ]
              (LBranch (LReg 4) (LowEdge 2 [LReg 0]) (LowEdge 1 [])),
            LowBlock
              1
              []
              [LCall [(5, LGc)] (LSymbol "mlf.force.deferred") [(LGc, LReg 0)]]
              (LJump (LowEdge 2 [LReg 5])),
            LowBlock 2 [(6, LGc)] [] (LRet [LReg 6])
          ]
      negTempAndFn =
        LowFunction
          "negTempAndHot"
          False
          [(0, LI64), (1, LGc), (2, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LBin 3 LI64 LAnd (LImm 3) (LReg 0),
                LBin 4 LI64 LAnd (LReg 3) (LImm 1),
                LCmp 5 LI64 LNe (LReg 4) (LImm 0)
              ]
              (LBranch (LReg 5) (LowEdge 2 [LReg 1]) (LowEdge 1 [])),
            LowBlock
              1
              []
              [LCall [(6, LGc)] (LSymbol "mlf_add_int") [(LGc, LReg 1), (LGc, LReg 2)]]
              (LJump (LowEdge 2 [LReg 6])),
            LowBlock 2 [(7, LGc)] [] (LRet [LReg 7])
          ]
      realSmallIntColdFn =
        LowFunction
          "smallIntProvenCold"
          False
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 2 LI64 (LBitcast LGc) (LReg 0),
                LUnary 3 LI64 (LBitcast LGc) (LReg 1),
                LBin 4 LI64 LAnd (LReg 2) (LReg 3),
                LBin 5 LI64 LAnd (LReg 4) (LImm 1),
                LCmp 6 LI64 LNe (LReg 5) (LImm 0)
              ]
              (LBranch (LReg 6) (LowEdge 2 [LReg 0]) (LowEdge 1 [])),
            LowBlock
              1
              []
              [LCall [(7, LGc)] (LSymbol "mlf_add_int") [(LGc, LReg 0), (LGc, LReg 1)]]
              (LJump (LowEdge 2 [LReg 7])),
            LowBlock 2 [(8, LGc)] [] (LRet [LReg 8])
          ]
      smallIntSunkArm64 = case Select.selectFunction realSmallIntColdFn of
        Right (M.MachineFunction _ _ _ bs) ->
          let labels = L.map (\(M.MachineBlock l _ _) -> l) (orderHotCold summarizeLayoutBlock bs)
           in posOf 0 labels == 0 && posOf 2 labels > 0 && posOf 1 labels > posOf 2 labels
        Left _ -> False
      smallIntSunkX64 = case X86Select.selectFunction realSmallIntColdFn of
        Right (X86Machine.MachineFunction _ _ _ _ bs) ->
          let labels = L.map (\(X86Machine.MachineBlock l _ _) -> l) (orderHotCold X86Lower.summarizeLayoutBlock bs)
           in posOf 0 labels == 0 && posOf 2 labels > 0 && posOf 1 labels > posOf 2 labels
        Left _ -> False
      -- 6d. R2 P1-02b direct clobber (mov t, x; mov x, y; test (t & 1) != 0; fallback: mlf_add_int(x, b))
      --     and loop-header Parallel overwrite regressions on BOTH Arm64 and x86_64 MachineBlocks!
      arm64DirectClobber =
        [ M.MachineBlock
            0
            [ M.Native (AMov (VInt 10) (VInt 0)),
              M.Native (AMov (VInt 0) (VInt 1)),
              M.Native (AAndI (VInt 11) (VInt 10) 1),
              M.Native (ACmpI (VInt 11) 0),
              M.Native (ACSet (VW 12) CNE),
              M.Native (ACBNZ (VW 12) 2),
              M.Native (AB 1)
            ]
            [2, 1],
          M.MachineBlock
            1
            [ M.Call [(13, LGc)] (M.Symbol "mlf_add_int") [(LGc, M.Reg (VInt 0)), (LGc, M.Reg (VInt 2))],
              M.Native (AB 2)
            ]
            [2],
          M.MachineBlock 2 [M.Return [(LGc, M.Reg (VInt 0))]] []
        ]
      x64DirectClobber =
        [ X86Machine.MachineBlock
            0
            [ X86Machine.Native (X64.XMov (X64.VInt 10) (X64.VInt 0)),
              X86Machine.Native (X64.XMov (X64.VInt 0) (X64.VInt 1)),
              X86Machine.AluImm X86Machine.MAnd (X64.VInt 11) (X64.VInt 10) 1,
              X86Machine.ICmpImm X64.CNE (X64.VE 12) (X64.VInt 11) 0,
              X86Machine.BranchNZ (X64.VE 12) 2 1
            ]
            [2, 1],
          X86Machine.MachineBlock
            1
            [ X86Machine.Call [(13, LGc)] (X86Machine.Symbol "mlf_add_int") [(LGc, X86Machine.Reg (X64.VInt 0)), (LGc, X86Machine.Reg (X64.VInt 2))],
              X86Machine.Native (X64.XJmp 2)
            ]
            [2],
          X86Machine.MachineBlock 2 [X86Machine.Return [(LGc, X86Machine.Reg (X64.VInt 0))]] []
        ]
      -- Loop-header Parallel overwrite: block 0 tests v=0; block 1 overwrites v=0 via
      -- Parallel [(0, 1)] and tests new v=0 -> block 2 (mlf.force.deferred(0)).
      -- Seed 2 sinks, while block 1 MUST stay hot (exact [0, 1, 3, 2], never [0, 3, 1, 2])!
      arm64ParallelOverwrite =
        [ M.MachineBlock
            0
            [ M.Native (AAndI (VInt 10) (VInt 0) 15),
              M.Native (ACmpI (VInt 10) 0),
              M.Native (ACSet (VW 11) CNE),
              M.Native (ACBNZ (VW 11) 3),
              M.Native (AB 1)
            ]
            [3, 1],
          M.MachineBlock
            1
            [ M.Parallel [(VInt 0, M.Reg (VInt 1))],
              M.Native (AAndI (VInt 12) (VInt 0) 15),
              M.Native (ACmpI (VInt 12) 0),
              M.Native (ACSet (VW 13) CNE),
              M.Native (ACBNZ (VW 13) 3),
              M.Native (AB 2)
            ]
            [3, 2],
          M.MachineBlock
            2
            [ M.Call [(14, LGc)] (M.Symbol "mlf.force.deferred") [(LGc, M.Reg (VInt 0))],
              M.Parallel [(VInt 0, M.Reg (VInt 14))],
              M.Native (AB 3)
            ]
            [3],
          M.MachineBlock 3 [M.Return [(LGc, M.Reg (VInt 0))]] []
        ]
      x64ParallelOverwrite =
        [ X86Machine.MachineBlock
            0
            [ X86Machine.AluImm X86Machine.MAnd (X64.VInt 10) (X64.VInt 0) 15,
              X86Machine.ICmpImm X64.CNE (X64.VE 11) (X64.VInt 10) 0,
              X86Machine.BranchNZ (X64.VE 11) 3 1
            ]
            [3, 1],
          X86Machine.MachineBlock
            1
            [ X86Machine.Parallel [(X64.VInt 0, X86Machine.Reg (X64.VInt 1))],
              X86Machine.AluImm X86Machine.MAnd (X64.VInt 12) (X64.VInt 0) 15,
              X86Machine.ICmpImm X64.CNE (X64.VE 13) (X64.VInt 12) 0,
              X86Machine.BranchNZ (X64.VE 13) 3 2
            ]
            [3, 2],
          X86Machine.MachineBlock
            2
            [ X86Machine.Call [(14, LGc)] (X86Machine.Symbol "mlf.force.deferred") [(LGc, X86Machine.Reg (X64.VInt 0))],
              X86Machine.Parallel [(X64.VInt 0, X86Machine.Reg (X64.VInt 14))],
              X86Machine.Native (X64.XJmp 3)
            ]
            [3],
          X86Machine.MachineBlock 3 [X86Machine.Return [(LGc, X86Machine.Reg (X64.VInt 0))]] []
        ]
      -- Seed-local Parallel clobber before call: block 1 overwrites v=0 before calling mlf.force.deferred(0),
      -- so block 1 MUST stay hot (exact [0, 1, 2]) on both Arm64 and x86_64!
      arm64SeedClobber =
        [ M.MachineBlock
            0
            [ M.Native (AAndI (VInt 10) (VInt 0) 15),
              M.Native (ACmpI (VInt 10) 0),
              M.Native (ACSet (VW 11) CNE),
              M.Native (ACBNZ (VW 11) 2),
              M.Native (AB 1)
            ]
            [2, 1],
          M.MachineBlock
            1
            [ M.Parallel [(VInt 0, M.Reg (VInt 1))],
              M.Call [(12, LGc)] (M.Symbol "mlf.force.deferred") [(LGc, M.Reg (VInt 0))],
              M.Native (AB 2)
            ]
            [2],
          M.MachineBlock 2 [M.Return [(LGc, M.Reg (VInt 0))]] []
        ]
      x64SeedClobber =
        [ X86Machine.MachineBlock
            0
            [ X86Machine.AluImm X86Machine.MAnd (X64.VInt 10) (X64.VInt 0) 15,
              X86Machine.ICmpImm X64.CNE (X64.VE 11) (X64.VInt 10) 0,
              X86Machine.BranchNZ (X64.VE 11) 2 1
            ]
            [2, 1],
          X86Machine.MachineBlock
            1
            [ X86Machine.Parallel [(X64.VInt 0, X86Machine.Reg (X64.VInt 1))],
              X86Machine.Call [(12, LGc)] (X86Machine.Symbol "mlf.force.deferred") [(LGc, X86Machine.Reg (X64.VInt 0))],
              X86Machine.Native (X64.XJmp 2)
            ]
            [2],
          X86Machine.MachineBlock 2 [X86Machine.Return [(LGc, X86Machine.Reg (X64.VInt 0))]] []
        ]
      -- Call operands are read before the result is written. The intervening
      -- copy defines v1, so only v2 reaches the cold tail from outside.
      mixedCallsOk summary = case summary of
        LayoutBlock 8 False 2 True True False Nothing Nothing kinds args defs [] ->
          kinds
            == orInt coldKindForce coldKindInt
            && L.eqList (==) args [2, 0]
            && IS.member 0 defs
            && IS.member 1 defs
            && L.not (IS.member 2 defs)
        _ -> False
      arm64MixedCalls =
        summarizeLayoutBlock
          ( M.MachineBlock
              8
              [ M.Call [(0, LGc)] (M.Symbol "mlf.force.deferred") [(LGc, M.Reg (VInt 0))],
                M.Parallel [(VInt 1, M.Reg (VInt 0))],
                M.Tail (M.Symbol "mlf_add_int") [(LGc, M.Reg (VInt 1)), (LGc, M.Reg (VInt 2))]
              ]
              []
          )
      x64MixedCalls =
        X86Lower.summarizeLayoutBlock
          ( X86Machine.MachineBlock
              8
              [ X86Machine.Call [(0, LGc)] (X86Machine.Symbol "mlf.force.deferred") [(LGc, X86Machine.Reg (X64.VInt 0))],
                X86Machine.Parallel [(X64.VInt 1, X86Machine.Reg (X64.VInt 0))],
                X86Machine.Tail (X86Machine.Symbol "mlf_add_int") [(LGc, X86Machine.Reg (X64.VInt 1)), (LGc, X86Machine.Reg (X64.VInt 2))]
              ]
              []
          )
      arm64Labels bs = L.map (\(M.MachineBlock l _ _) -> l) (orderHotCold summarizeLayoutBlock bs)
      x64Labels bs = L.map (\(X86Machine.MachineBlock l _ _) -> l) (orderHotCold X86Lower.summarizeLayoutBlock bs)
      -- Real LowIR loop-header overwrite exercising Select.guardedCopies:
      -- Block 1 tests loop-header param v=10; Block 2 runs an inner readyTest on unrelated y=1
      -- whose join is Block 1 (guardedCopies emits Parallel [(10, 1)] in Block 2 and passes 10 to
      -- mlf.force.deferred in Block 3). Seed 3 sinks after Block 4, while Block 2 MUST stay hot!
      realLoopHeaderOverwriteFn =
        LowFunction
          "loopHeaderOverwriteHot"
          False
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 0])),
            LowBlock
              1
              [(10, LGc)]
              [ LUnary 11 LI64 (LBitcast LGc) (LReg 10),
                LBin 12 LI64 LAnd (LReg 11) (LImm 15),
                LCmp 13 LI64 LNe (LReg 12) (LImm 0)
              ]
              (LBranch (LReg 13) (LowEdge 4 [LReg 10]) (LowEdge 2 [])),
            LowBlock
              2
              []
              [ LUnary 20 LI64 (LBitcast LGc) (LReg 1),
                LBin 21 LI64 LAnd (LReg 20) (LImm 15),
                LCmp 22 LI64 LNe (LReg 21) (LImm 0)
              ]
              (LBranch (LReg 22) (LowEdge 1 [LReg 1]) (LowEdge 3 [])),
            LowBlock
              3
              []
              [LCall [(23, LGc)] (LSymbol "mlf.force.deferred") [(LGc, LReg 1)]]
              (LJump (LowEdge 1 [LReg 23])),
            LowBlock 4 [(24, LGc)] [] (LRet [LReg 24])
          ]
      loopOverwriteOrderOk labels =
        let p0 = posOf 0 labels
            p1 = posOf 1 labels
            p2 = posOf 2 labels
            p3 = posOf 3 labels
            p4 = posOf 4 labels
         in p0 == 0 && p1 > 0 && p2 > p1 && p4 > p2 && p3 > p4
      realLoopOverwriteArm64 = case Select.selectFunction realLoopHeaderOverwriteFn of
        Right (M.MachineFunction _ _ _ bs) -> loopOverwriteOrderOk (arm64Labels bs)
        Left _ -> False
      realLoopOverwriteX64 = case X86Select.selectFunction realLoopHeaderOverwriteFn of
        Right (X86Machine.MachineFunction _ _ _ _ bs) -> loopOverwriteOrderOk (x64Labels bs)
        Left _ -> False
      -- 6e. R3 P1-02b.1 (Arm64 multiply-overflow operand/clobber soundness) and
      --     P1-02b.2 (earlier conditional edge / 3 raw successors [1,2,1] on Arm64, x86_64 & LayoutBlock).
      arm64MulOverflowClobber =
        [ M.MachineBlock
            0
            [ M.Native (ASMulH (VInt 10) (VInt 0) (VInt 1)),
              M.Native (AMul (VInt 10) (VInt 0) (VInt 1)),
              M.Native (AASRI (VInt 11) (VInt 10) 63),
              M.Native (ACmp (VInt 10) (VInt 11)),
              M.Native (ACSet (VW 12) CNE),
              M.Native (ACBNZ (VW 12) 1),
              M.Native (AB 2)
            ]
            [1, 2],
          M.MachineBlock
            1
            [ M.Call [(13, LGc)] (M.Symbol "mlf_add_int") [(LGc, M.Reg (VInt 2)), (LGc, M.Reg (VInt 3))],
              M.Native (AB 2)
            ]
            [2],
          M.MachineBlock 2 [M.Return [(LGc, M.Reg (VInt 2))]] []
        ]
      arm64MulOverflowAliasSrc =
        [ M.MachineBlock
            0
            [ M.Native (ASMulH (VInt 0) (VInt 0) (VInt 1)),
              M.Native (AMul (VInt 10) (VInt 0) (VInt 1)),
              M.Native (AASRI (VInt 11) (VInt 10) 63),
              M.Native (ACmp (VInt 0) (VInt 11)),
              M.Native (ACSet (VW 12) CNE),
              M.Native (ACBNZ (VW 12) 1),
              M.Native (AB 2)
            ]
            [1, 2],
          M.MachineBlock
            1
            [ M.Call [(13, LGc)] (M.Symbol "mlf_add_int") [(LGc, M.Reg (VInt 2)), (LGc, M.Reg (VInt 3))],
              M.Native (AB 2)
            ]
            [2],
          M.MachineBlock 2 [M.Return [(LGc, M.Reg (VInt 2))]] []
        ]
      arm64MulOverflowValid =
        [ M.MachineBlock
            0
            [ M.Native (ASMulH (VInt 10) (VInt 0) (VInt 1)),
              M.Native (AMul (VInt 11) (VInt 0) (VInt 1)),
              M.Native (AASRI (VInt 12) (VInt 11) 63),
              M.Native (ACmp (VInt 10) (VInt 12)),
              M.Native (ACSet (VW 13) CNE),
              M.Native (ACBNZ (VW 13) 1),
              M.Native (AB 2)
            ]
            [1, 2],
          M.MachineBlock
            1
            [ M.Call [(14, LGc)] (M.Symbol "mlf_add_int") [(LGc, M.Reg (VInt 2)), (LGc, M.Reg (VInt 3))],
              M.Native (AB 2)
            ]
            [2],
          M.MachineBlock 2 [M.Return [(LGc, M.Reg (VInt 2))]] []
        ]
      arm64CmpCvsNonOverflow =
        [ M.MachineBlock
            0
            [ M.Native (ACmp (VInt 0) (VInt 1)),
              M.Native (ACSet (VW 10) CVS),
              M.Native (ACBNZ (VW 10) 1),
              M.Native (AB 2)
            ]
            [1, 2],
          M.MachineBlock
            1
            [ M.Call [(11, LGc)] (M.Symbol "mlf_add_int") [(LGc, M.Reg (VInt 2)), (LGc, M.Reg (VInt 3))],
              M.Native (AB 2)
            ]
            [2],
          M.MachineBlock 2 [M.Return [(LGc, M.Reg (VInt 2))]] []
        ]
      arm64EarlyBranchBypass =
        [ M.MachineBlock
            0
            [ M.Native (ACBNZ (VW 3) 1),
              M.Native (AAndI (VInt 10) (VInt 0) 1),
              M.Native (ACmpI (VInt 10) 0),
              M.Native (ACSet (VW 11) CNE),
              M.Native (ACBNZ (VW 11) 2),
              M.Native (AB 1)
            ]
            [1, 2, 1],
          M.MachineBlock
            1
            [ M.Call [(12, LGc)] (M.Symbol "mlf_add_int") [(LGc, M.Reg (VInt 0)), (LGc, M.Reg (VInt 1))],
              M.Native (AB 2)
            ]
            [2],
          M.MachineBlock 2 [M.Return [(LGc, M.Reg (VInt 0))]] []
        ]
      x64EarlyBranchBypass =
        [ X86Machine.MachineBlock
            0
            [ X86Machine.JumpIfEqImm (X64.VInt 3) 0 1,
              X86Machine.AluImm X86Machine.MAnd (X64.VInt 10) (X64.VInt 0) 1,
              X86Machine.ICmpImm X64.CNE (X64.VE 11) (X64.VInt 10) 0,
              X86Machine.BranchNZ (X64.VE 11) 2 1
            ]
            [1, 2, 1],
          X86Machine.MachineBlock
            1
            [ X86Machine.Call [(12, LGc)] (X86Machine.Symbol "mlf_add_int") [(LGc, X86Machine.Reg (X64.VInt 0)), (LGc, X86Machine.Reg (X64.VInt 1))],
              X86Machine.Native (X64.XJmp 2)
            ]
            [2],
          X86Machine.MachineBlock 2 [X86Machine.Return [(LGc, X86Machine.Reg (X64.VInt 0))]] []
        ]
      rawThreeEdgeLayout =
        [ LayoutBlock 0 False 0 True True False Nothing (guardInt 1 0) 0 [] IS.empty [1, 2, 1],
          LayoutBlock 1 False 1 True True False Nothing Nothing coldKindInt [0] IS.empty [2],
          LayoutBlock 2 False 0 True True True Nothing Nothing 0 [] IS.empty []
        ]
      -- 7. Bidirectional Arm64 TBZ (+/-32 KiB) & ACond (+/-1 MiB) relaxation + verifyPositioned + encode!
      fwdTbz = ALabel 0 : ATBZ (X 0) 3 1 : L.append (L.replicate 4100 (AAddress (X 1) "external")) [ALabel 1, ARet]
      bwdTbz = ALabel 1 : L.append (L.replicate 4100 (AAddress (X 1) "external")) [ALabel 0, ATBZ (X 0) 3 1, ARet]
      fwdCond = ALabel 0 : ACond CEQ 1 : L.append (L.replicate 131080 (AAddress (X 1) "external")) [ALabel 1, ARet]
      bwdCond = ALabel 1 : L.append (L.replicate 131080 (AAddress (X 1) "external")) [ALabel 0, ACond CEQ 1, ARet]
      checkArm64Relax stream = case Layout.positionBranches stream of
        Left _ -> False
        Right ready -> case V.verifyPositioned ready of
          Left _ -> False
          Right () -> case F.encodePositioned F.emptyCode ready of
            Right _ -> True
            Left _ -> False
      -- 8. X86_64 rel32 across >32 KiB hot/cold split on SysV64 and Win64 + final encodePositioned
      --    (5000 x 7-byte XAddI imm32 = 35,000 B > 32,768 B, verified by codeSize):
      x64Wide =
        X64.XLabel 0
          : X64.XTest (X64.R 0) (X64.R 0)
          : X64.XJcc X64.CE 1
          : L.append (L.replicate 5000 (X64.XAddI (X64.R 0) 1000)) [X64.XRet, X64.XLabel 1, X64.XUd2]
      x64WideOk = case X86Fixup.position x64Wide of
        Left _ -> False
        Right ready ->
          if X86Fixup.codeSize ready <= 32768
            then False
            else case X86Verify.verifyPositionedSaved X64.ABISysV64 0 False ready of
              Left _ -> False
              Right () -> case X86Verify.verifyPositionedSaved X64.ABIWin64 0 False ready of
                Left _ -> False
                Right () -> case X86Fixup.encodePositioned X86Fixup.emptyCode ready of
                  Left _ -> False
                  Right _ -> True
   in do
        require "shared consecutive bump failures sink" (L.eqList (==) (fallbackLabels 2 (Just slowLabel) [4, slowLabel]) [0, 1, 2, 4, slowLabel])
        require "mixed failure and normal edge stay hot" (L.eqList (==) (fallbackLabels 2 Nothing [4, slowLabel]) [0, 1, 2, slowLabel, 4])
        require "duplicate raw successor stays hot" (L.eqList (==) (fallbackLabels 2 (Just slowLabel) [4, slowLabel, slowLabel]) [0, 1, 2, slowLabel, 4])
        require "duplicate block label keeps original order" (L.eqList (==) (fallbackLabels 1 (Just slowLabel) [4, slowLabel]) [0, 1, 1, slowLabel, 4])
        require "antiDiamond" (L.eqList (==) (orderedLabels antiDiamond) [0, 1, 3, 2])
        require "hotConstruct" (L.eqList (==) (orderedLabels hotConstruct) [0, 1, 2])
        require "uncondCold" (L.eqList (==) (orderedLabels uncondCold) [0, 1, 2])
        require "cyclicIsland" (L.eqList (==) (orderedLabels cyclicIsland) [0, 1, 2, 4, 3])
        require "seedReentryCycle" (L.eqList (==) (orderedLabels seedReentryCycle) [0, 1, 3, 2])
        require "twoSeedCycle" (L.eqList (==) (orderedLabels twoSeedCycle) [0, 1, 2, 3])
        require "twoSeedCyclePlusTrap" (L.eqList (==) (orderedLabels twoSeedCyclePlusTrap) [0, 1, 2, 3, 5, 4])
        require "boxedIsland" (L.eqList (==) (orderedLabels boxedIsland) [0, 4, 1, 2, 3])
        require "arm64SunkOk" arm64SunkOk
        require "x64SunkOk" x64SunkOk
        require "lowerAll4Ok" (lowerAll4Ok realHotColdFn)
        require "arm64BumpOk" arm64BumpOk
        require "x64BumpOk" x64BumpOk
        require "lowerBumpAll4Ok" (lowerAll4Ok realBumpColdFn)
        require "arm64UncondOk" arm64UncondOk
        require "x64UncondOk" x64UncondOk
        require "lowerUncondAll4Ok" (lowerAll4Ok realUncondPrim2Fn)
        require "parityConcatArm64" (block1StaysHotArm64 parityConcatFn)
        require "parityConcatX64" (block1StaysHotX64 parityConcatFn)
        require "lowerParityConcatAll4" (lowerAll4Ok parityConcatFn)
        require "parityConcatSameArgArm64" (block1StaysHotArm64 parityConcatSameArgFn)
        require "parityConcatSameArgX64" (block1StaysHotX64 parityConcatSameArgFn)
        require "lowerParityConcatSameArgAll4" (lowerAll4Ok parityConcatSameArgFn)
        require "parityUnrelatedIntArm64" (block1StaysHotArm64 parityUnrelatedIntFn)
        require "parityUnrelatedIntX64" (block1StaysHotX64 parityUnrelatedIntFn)
        require "lowerParityUnrelatedAll4" (lowerAll4Ok parityUnrelatedIntFn)
        require "parityWrongKindForceArm64" (block1StaysHotArm64 parityWrongKindForceFn)
        require "parityWrongKindForceX64" (block1StaysHotX64 parityWrongKindForceFn)
        require "lowerParityWrongKindAll4" (lowerAll4Ok parityWrongKindForceFn)
        require "negTempAndArm64" (block1StaysHotArm64 negTempAndFn)
        require "negTempAndX64" (block1StaysHotX64 negTempAndFn)
        require "lowerNegTempAndAll4" (lowerAll4Ok negTempAndFn)
        require "smallIntSunkArm64" smallIntSunkArm64
        require "smallIntSunkX64" smallIntSunkX64
        require "lowerSmallIntAll4" (lowerAll4Ok realSmallIntColdFn)
        require "arm64MixedCalls" (mixedCallsOk arm64MixedCalls)
        require "x64MixedCalls" (mixedCallsOk x64MixedCalls)
        require "arm64DirectClobber" (L.eqList (==) (arm64Labels arm64DirectClobber) [0, 1, 2])
        require "x64DirectClobber" (L.eqList (==) (x64Labels x64DirectClobber) [0, 1, 2])
        require "arm64ParallelOverwrite" (L.eqList (==) (arm64Labels arm64ParallelOverwrite) [0, 1, 3, 2])
        require "x64ParallelOverwrite" (L.eqList (==) (x64Labels x64ParallelOverwrite) [0, 1, 3, 2])
        require "arm64SeedClobber" (L.eqList (==) (arm64Labels arm64SeedClobber) [0, 1, 2])
        require "x64SeedClobber" (L.eqList (==) (x64Labels x64SeedClobber) [0, 1, 2])
        require "realLoopOverwriteArm64" realLoopOverwriteArm64
        require "realLoopOverwriteX64" realLoopOverwriteX64
        require "lowerRealLoopOverwriteAll4" (lowerAll4Ok realLoopHeaderOverwriteFn)
        require "arm64MulOverflowClobber" (L.eqList (==) (arm64Labels arm64MulOverflowClobber) [0, 1, 2])
        require "arm64MulOverflowAliasSrc" (L.eqList (==) (arm64Labels arm64MulOverflowAliasSrc) [0, 1, 2])
        require "arm64MulOverflowValid" (L.eqList (==) (arm64Labels arm64MulOverflowValid) [0, 2, 1])
        require "arm64CmpCvsNonOverflow" (L.eqList (==) (arm64Labels arm64CmpCvsNonOverflow) [0, 1, 2])
        require "arm64EarlyBranchBypass" (L.eqList (==) (arm64Labels arm64EarlyBranchBypass) [0, 1, 2])
        require "x64EarlyBranchBypass" (L.eqList (==) (x64Labels x64EarlyBranchBypass) [0, 1, 2])
        require "rawThreeEdgeLayout" (L.eqList (==) (orderedLabels rawThreeEdgeLayout) [0, 1, 2])
        require "fwdTbz" (checkArm64Relax fwdTbz)
        require "bwdTbz" (checkArm64Relax bwdTbz)
        require "fwdCond" (checkArm64Relax fwdCond)
        require "bwdCond" (checkArm64Relax bwdCond)
        require "x64WideOk" x64WideOk

longBranch :: Bool
longBranch =
  let body = ALabel 0 : ATBZ (X 0) 5 1 : L.append (L.replicate 8192 ANop) [ALabel 1, ARet]
      -- 4095 address pairs put the target exactly 32764 bytes ahead.
      pairs = L.replicate 4095 (AAddress (X 1) "external")
      edge = ATBZ (X 0) 5 1 : L.append pairs [ALabel 1, ARet]
      retained = case Layout.layout edge of
        Right (ATBZ _ 5 1 : _) -> True
        _ -> False
      expanded = case Layout.layout body of
        Right (ALabel 0 : ATBNZ (X 0) 5 dest : AB 1 : ALabel skip : _) -> dest == skip
        _ -> False
   in expanded
        && retained
        && rejects (Layout.layout [ALabel 1, ALabel 1, ARet])
        && rejects (Layout.layout [AB 1, ARet])
        && rejects (Layout.layout [ATBZ (X 0) 5 1, ALabel 1])

threadChecks :: Bool
threadChecks =
  let append (Layout.Blocks hops rev) block =
        Layout.finishBlock hops (L.foldlStrict (\xs i -> i : xs) rev block)
      code = Layout.Blocks IM.empty []
      entry = append code [ALabel 0, AB 1]
      first = append entry [ALabel 1, AB 2]
      run = Layout.threadJumps
      shortcut = case run (append first [ALabel 2, ARet]) of
        [ALabel 0, AB 2, ALabel 2, ARet] -> True
        _ -> False
      chain = case run (append (append first [ALabel 2, AB 3]) [ALabel 3, ARet]) of
        [ALabel 0, AB 1, ALabel 1, AB 3, ALabel 3, ARet] -> True
        _ -> False
      cycle = case run (append first [ALabel 2, AB 1]) of
        [ALabel 0, AB 1, ALabel 1, AB 2, ALabel 2, AB 1] -> True
        _ -> False
      fall = append code [ALabel 0, ACBZ (X 0) 1]
      preserve = case run (append fall [ALabel 1, AB 0]) of
        [ALabel 0, ACBZ (X 0) 1, ALabel 1, AB 0] -> True
        _ -> False
   in shortcut && chain && cycle && preserve

copyChecks :: Bool
copyChecks =
  let src = X 0
      dst = X 1
      source = AAddI src dst 8
      move = AMov dst src
      overwrite = AMovZ src 5 0
      keep last = case Layout.fallthrough [source, move, last] of
        [AAddI (X 0) (X 1) 8, AMov (X 1) (X 0), _] -> True
        _ -> False
      replaced = case Layout.fallthrough [source, move, overwrite] of
        [AAddI (X 1) (X 1) 8, AMovZ (X 0) 5 0] -> True
        _ -> False
      address = case Layout.fallthrough [AAddress src "name", move, AAddress src "next"] of
        [AAddress (X 1) a, AAddress (X 0) b] -> eqString a "name" && eqString b "next"
        _ -> False
      load = case Layout.fallthrough [ALoad 64 src dst 8, move, AMov src (X 2)] of
        [ALoad 64 (X 1) (X 1) 8, AMov (X 0) (X 2)] -> True
        _ -> False
   in replaced
        && load
        && address
        && keep (AMovK src 5 16)
        && keep (AAddI src src 2)
        && keep (ALabel 5)
        && keep (AMov (X 2) src)
        && keep (AAddress dst "other")

pairChecks :: Bool
pairChecks =
  let a = X 0
      b = X 1
      base = X 2
      separate x y = case Layout.fallthrough [x, y] of
        [_, _] -> True
        _ -> False
      compact = Layout.fallthrough [AStore 64 a base 504, AStore 64 XZR base 512, ALoad 64 b base 0, ALoad 64 base base 8]
   in case compact of
        [AStp (X 0) XZR (X 2) 504, ALdp (X 1) (X 2) (X 2) 0] ->
          separate (ALoad 64 base base 0) (ALoad 64 b base 8)
            && separate (ALoad 64 a base 0) (ALoad 64 a base 8)
            && separate (ALoad 64 a base 0) (ALoad 64 b a 8)
            && separate (ALoad 64 a SP 0) (ALoad 64 b SP 8)
            && separate (AStore 64 a base 512) (AStore 64 b base 520)
            && separate (AStore 64 a base 1) (AStore 64 b base 9)
            && separate (AStore 64 a base 8) (AStore 64 b base 0)
            && separate (AStore 64 a base 0) (AStore 64 (D 0) base 8)
        _ -> False

emitOneElf :: ELF.Object -> LowFunction -> Either String ELF.Object
emitOneElf obj fn = case fn of
  LowFunction name _ _ _ _ -> case lowerPositionedFor Frame.LinuxAAPCS64 fn of
    Left err -> Left err
    Right code -> ELF.addPositioned name Exported code obj

emitOneX86Elf :: ELF.X86_64Object -> LowFunction -> Either String ELF.X86_64Object
emitOneX86Elf obj fn = case fn of
  LowFunction name _ _ _ _ -> case X86Lower.lowerPositionedOptInPair X64.ABISysV64 fn of
    Left err -> Left err
    Right code -> ELF.addX86_64Positioned name Exported code obj

emitOneX86Coff :: COFF.X86_64Object -> LowFunction -> Either String COFF.X86_64Object
emitOneX86Coff obj fn = case fn of
  LowFunction name visible _ _ _ -> case X86Lower.lowerPositionedOptInPair X64.ABIWin64 fn of
    Left err -> Left err
    Right code -> COFF.addX86_64Positioned name (if visible then Exported else Local) code obj

abiOffsetChecks :: Bool
abiOffsetChecks =
  let stackOffsets places = case places of
        [] -> []
        Frame.Stack n : rest -> n : stackOffsets rest
        Frame.Register _ : rest -> stackOffsets rest
      darwin = Frame.argumentsFor Frame.DarwinArm64ABI stackTypes
      linux = Frame.argumentsFor Frame.LinuxAAPCS64 stackTypes
   in case (darwin, linux) of
        (Frame.Arguments dPlaces dTotal, Frame.Arguments lPlaces lTotal) ->
          dTotal
            == 27
            && L.eqList (==) (stackOffsets dPlaces) [0, 2, 4, 8, 16, 24, 26]
            && lTotal
            == 56
            && L.eqList (==) (stackOffsets lPlaces) [0, 8, 16, 24, 32, 40, 48]

-- Exercise large excess stack-argument lists (8 GP regs + 40000 stack slots)
-- to ensure argumentsFor, receiveMany and sendMany run strictly under 8 MiB stack.
largeArgStackCheck :: Bool
largeArgStackCheck =
  let excess = 40000
      total = 8 + excess
      expectedBytes = excess * 8
      expectedLast = (excess - 1) * 8
      mkTypes i acc = seq i (seq acc (if i == 0 then acc else mkTypes (i - 1) (LI64 : acc)))
      mkBindings i acc = seq i (seq acc (if i < 0 then acc else mkBindings (i - 1) ((i, LI64) : acc)))
      mkArgs i acc = seq i (seq acc (if i < 0 then acc else mkArgs (i - 1) ((LI64, M.Literal i) : acc)))
      types = mkTypes total []
      bindings = mkBindings (total - 1) []
      args = mkArgs (total - 1) []
      alloc = A.Allocation (A.Indexed 0 total (\_ -> Just (A.GP 19))) 0 0 0
      frame = Frame.Frame [] 64 0 IM.empty expectedBytes False A.emptyFP
      checkPlaces count lastOff remaining =
        seq
          count
          ( seq
              lastOff
              ( case remaining of
                  [] -> count == total && lastOff == expectedLast
                  Frame.Stack off : rest -> checkPlaces (count + 1) off rest
                  Frame.Register _ : rest -> checkPlaces (count + 1) lastOff rest
              )
          )
      countInsts c inst = seq inst (c + 1)
      checkAbi abi =
        let env = LowerMoves.Env abi alloc frame Nothing
            argsOk = case Frame.argumentsFor abi types of
              Frame.Arguments places bytes -> bytes == expectedBytes && checkPlaces 0 (0 - 1) places
            recvCount = L.foldlStrict countInsts 0 (LowerMoves.receiveMany env bindings)
            sendCount = L.foldlStrict countInsts 0 (LowerMoves.sendMany env 0 args)
         in argsOk && recvCount > excess && sendCount > excess
   in checkAbi Frame.DarwinArm64ABI && checkAbi Frame.LinuxAAPCS64

checkProfile :: IO ()
checkProfile = do
  profile <- Host.newPhaseProfile Profile.labels
  deep <- Profile.profileMachine profile pressure
  cold <- Profile.profileMachine profile guarded
  linuxStack <- Profile.profileMachineFor Frame.LinuxAAPCS64 profile stackFromZero
  case deep of
    Left err -> panic err
    Right (Profile.Measured _ stores loads frame) ->
      if stores >= 22 && loads >= 22 && frame >= 70000 && frame % 16 == 0
        then ioReturn ()
        else panic "incorrect spill or frame counts"
  case cold of
    Left err -> panic err
    Right (Profile.Measured _ stores loads frame) ->
      if stores == 0 && loads == 0 && frame >= 48 && frame % 16 == 0
        then ioReturn ()
        else panic "incorrect deferred frame counts"
  case linuxStack of
    Left err -> panic err
    Right (Profile.Measured _ _ _ frame) ->
      if frame >= 64 && frame % 16 == 0
        then ioReturn ()
        else panic ("incorrect Linux AAPCS64 stack frame size: " ++ showInt frame)
  x86Deep <- X86Profile.profilePositionedWith X64.ABISysV64 X86Verify.OptInPublicPair profile pressure
  x86Cold <- X86Profile.profilePositionedWith X64.ABISysV64 X86Verify.OptInPublicPair profile guarded
  x86Stack <- X86Profile.profilePositionedWith X64.ABISysV64 X86Verify.OptInPublicPair profile stackFromZero
  case x86Deep of
    Left err -> panic err
    Right (X86Profile.Measured _ stores loads frame, _) ->
      if stores >= 22 && loads >= 22 && frame >= 70000 && (frame + 8) % 16 == 0
        then ioReturn ()
        else panic "incorrect x86_64 spill or frame counts"
  case x86Cold of
    Left err -> panic err
    Right (X86Profile.Measured _ stores loads frame, _) ->
      if stores == 0 && loads == 0 && frame == 40 && (frame + 8) % 16 == 0
        then ioReturn ()
        else panic ("incorrect x86_64 deferred frame counts: " ++ showInt frame)
  case x86Stack of
    Left err -> panic err
    Right (X86Profile.Measured _ _ _ frame, _) ->
      if frame >= 72 && (frame + 8) % 16 == 0
        then ioReturn ()
        else panic ("incorrect Linux x86_64 stack frame size: " ++ showInt frame)
  winDeep <- X86Profile.profilePositionedFor X64.ABIWin64 (\_ -> Nothing) profile pressure
  winBig <- X86Profile.profilePositionedFor X64.ABIWin64 (\_ -> Nothing) profile win64BigFrame
  winStack <- X86Profile.profilePositionedFor X64.ABIWin64 (\_ -> Nothing) profile stackFromZero
  armMulti <- Profile.profileMachine profile multiSiteCold
  x86Multi <- X86Profile.profilePositionedWith X64.ABISysV64 X86Verify.OptInPublicPair profile multiSiteCold
  case armMulti of
    Left err -> panic err
    Right (Profile.Measured _ stores loads frame) ->
      if stores == 0 && loads == 0 && frame == 48
        then ioReturn ()
        else panic ("incorrect Arm64 multi-site peak frame: " ++ showInt frame)
  case x86Multi of
    Left err -> panic err
    Right (X86Profile.Measured _ stores loads frame, _) ->
      if stores == 0 && loads == 0 && frame == 24
        then ioReturn ()
        else panic ("incorrect SysV64 multi-site peak frame: " ++ showInt frame)
  case winDeep of
    Left err -> panic err
    Right (X86Profile.Measured _ stores loads frame, _) ->
      if stores >= 22 && loads >= 22 && frame >= 70000 && (frame + 8) % 16 == 0
        then ioReturn ()
        else panic "incorrect Win64 x86_64 spill or frame counts"
  case winBig of
    Left err -> panic err
    Right (X86Profile.Measured _ _ _ frame, _) ->
      if frame >= 10000 && (frame + 8) % 16 == 0
        then ioReturn ()
        else panic ("incorrect Win64 big frame size: " ++ showInt frame)
  case winStack of
    Left err -> panic err
    Right (X86Profile.Measured _ _ _ frame, _) ->
      if frame >= 184 && (frame + 8) % 16 == 0
        then ioReturn ()
        else panic ("incorrect Win64 stack frame size: " ++ showInt frame)

readWordLE :: ByteArray -> Int -> IO Int
readWordLE bytes offset = do
  a <- readByteArray bytes offset
  b <- readByteArray bytes (offset + 1)
  c <- readByteArray bytes (offset + 2)
  d <- readByteArray bytes (offset + 3)
  ioReturn (a + shiftLInt b 8 + shiftLInt c 16 + shiftLInt d 24)

assertEqInt :: String -> Int -> Int -> IO ()
assertEqInt label expected actual =
  if expected == actual
    then ioReturn ()
    else panic (label ++ ": expected " ++ showInt expected ++ ", got " ++ showInt actual)

assertByteArrayEq :: String -> ByteArray -> ByteArray -> IO ()
assertByteArrayEq label a b = do
  la <- lengthByteArray a
  lb <- lengthByteArray b
  assertEqInt (label ++ " length") la lb
  let go i =
        if i == la
          then ioReturn ()
          else do
            ba <- readByteArray a i
            bb <- readByteArray b i
            if ba == bb
              then go (i + 1)
              else panic (label ++ " differs at byte " ++ showInt i ++ ": " ++ showInt ba ++ " vs " ++ showInt bb)
  go 0

assertBytesAt :: String -> ByteArray -> Int -> [Int] -> IO ()
assertBytesAt label bytes offset expected = case expected of
  [] -> ioReturn ()
  x : more -> do
    actual <- readByteArray bytes offset
    if actual == x
      then assertBytesAt label bytes (offset + 1) more
      else panic (label ++ " byte at " ++ showInt offset ++ ": expected " ++ showInt x ++ ", got " ++ showInt actual)

checkPreseededUndefined :: IO ()
checkPreseededUndefined = case Bin.define "extern_fn" Bin.Undefined Map.empty of
  Left err -> panic err
  Right seededDefs -> do
    let externBytes = [101, 120, 116, 101, 114, 110, 95, 102, 110, 0]
        machoExternBytes = 95 : externBytes
    -- 1. Unreferenced pre-seeded Undefined must be preserved across ELF (x86_64 & Arm64), COFF64, and Mach-O.
    x86ElfEmpty <- ELF.x86_64ObjectBytes (ELF.X86_64Object seededDefs X86Fixup.emptyCode Bin.emptyBlob Bin.emptyBlob SM.emptyStackMapSection)
    case x86ElfEmpty of
      Left err -> panic err
      Right bytes -> do
        shOff <- readWordLE bytes 40
        symSize <- readWordLE bytes (shOff + 8 * 64 + 32)
        symInfo <- readWordLE bytes (shOff + 8 * 64 + 44)
        strOff <- readWordLE bytes (shOff + 9 * 64 + 24)
        strSize <- readWordLE bytes (shOff + 9 * 64 + 32)
        assertEqInt "preseeded x86 ELF symSize (STN_UNDEF + extern_fn)" 48 symSize
        assertEqInt "preseeded x86 ELF symInfo" 1 symInfo
        assertEqInt "preseeded x86 ELF strSize" 11 strSize
        assertBytesAt "preseeded x86 ELF strtab" bytes (strOff + 1) externBytes
    armElfEmpty <- ELF.objectBytes (ELF.Object seededDefs F.emptyCode Bin.emptyBlob Bin.emptyBlob SM.emptyStackMapSection)
    case armElfEmpty of
      Left err -> panic err
      Right bytes -> do
        shOff <- readWordLE bytes 40
        symSize <- readWordLE bytes (shOff + 8 * 64 + 32)
        symInfo <- readWordLE bytes (shOff + 8 * 64 + 44)
        strOff <- readWordLE bytes (shOff + 9 * 64 + 24)
        strSize <- readWordLE bytes (shOff + 9 * 64 + 32)
        assertEqInt "preseeded Arm64 ELF symSize" 48 symSize
        assertEqInt "preseeded Arm64 ELF symInfo" 1 symInfo
        assertEqInt "preseeded Arm64 ELF strSize" 11 strSize
        assertBytesAt "preseeded Arm64 ELF strtab" bytes (strOff + 1) externBytes
    coffEmpty <- COFF.x86_64ObjectBytes (COFF.X86_64Object seededDefs X86Fixup.emptyCode Bin.emptyBlob Bin.emptyBlob SM.emptyStackMapSection)
    case coffEmpty of
      Left err -> panic err
      Right bytes -> do
        symOff <- readWordLE bytes 8
        nsyms <- readWordLE bytes 12
        let strOff = symOff + nsyms * 18
        strSize <- readWordLE bytes strOff
        assertEqInt "preseeded COFF nsyms" 1 nsyms
        assertEqInt "preseeded COFF strSize" 14 strSize
        assertBytesAt "preseeded COFF strtab" bytes (strOff + 4) externBytes
        valid <- COFF.validateCOFF64 16777216 bytes
        case valid of
          Left err -> panic ("preseeded COFF validateCOFF64: " ++ err)
          Right () -> ioReturn ()
    machoEmpty <- objectBytes (Object seededDefs F.emptyCode Bin.emptyBlob Bin.emptyBlob SM.emptyStackMapSection)
    case machoEmpty of
      Left err -> panic err
      Right bytes -> do
        nsyms <- readWordLE bytes 380
        strOff <- readWordLE bytes 384
        strSize <- readWordLE bytes 388
        nundef <- readWordLE bytes 420
        assertEqInt "preseeded MachO nsyms" 1 nsyms
        assertEqInt "preseeded MachO nundef" 1 nundef
        assertEqInt "preseeded MachO strSize" 16 strSize
        assertBytesAt "preseeded MachO strtab" bytes (strOff + 1) machoExternBytes
    -- 2. Cross-section repeated references to a pre-seeded Undefined must NOT double-count string tables
    --    and must emit objects bit-for-bit identical to objects discovering the symbol via relocations.
    let buildX86Elf base = do
          o1 <- ELF.addX86_64Function "caller" Exported [X64.XCallSym "extern_fn", X64.XRet] base
          o2 <- ELF.addX86_64Static (Static "ptrTab" Exported ReadOnly 8 [Pointer "extern_fn" 0]) o1
          ELF.addX86_64Static (Static "rwPtr" Local Writable 8 [Pointer "extern_fn" 8]) o2
        buildArmElf base = do
          o1 <- ELF.addFunction "caller" Exported [ABL "extern_fn", ARet] base
          o2 <- ELF.addStatic (Static "ptrTab" Exported ReadOnly 8 [Pointer "extern_fn" 0]) o1
          ELF.addStatic (Static "rwPtr" Local Writable 8 [Pointer "extern_fn" 8]) o2
        buildCoff base = do
          o1 <- COFF.addX86_64Function "caller" Exported [X64.XCallSym "extern_fn", X64.XRet] base
          o2 <- COFF.addX86_64Static (Static "ptrTab" Exported ReadOnly 8 [Pointer "extern_fn" 0]) o1
          COFF.addX86_64Static (Static "rwPtr" Local Writable 8 [Pointer "extern_fn" 8]) o2
        buildMachO base = do
          o1 <- addFunction "caller" Exported [ABL "extern_fn", ARet] base
          o2 <- addStatic (Static "ptrTab" Exported ReadOnly 8 [Pointer "extern_fn" 0]) o1
          addStatic (Static "rwPtr" Local Writable 8 [Pointer "extern_fn" 8]) o2
    case (buildX86Elf (ELF.X86_64Object seededDefs X86Fixup.emptyCode Bin.emptyBlob Bin.emptyBlob SM.emptyStackMapSection), buildX86Elf ELF.emptyX86_64Object) of
      (Right seededObj, Right freshObj) -> do
        rSeeded <- ELF.x86_64ObjectBytes seededObj
        rFresh <- ELF.x86_64ObjectBytes freshObj
        case (rSeeded, rFresh) of
          (Right bSeeded, Right bFresh) -> do
            shOff <- readWordLE bSeeded 40
            strSize <- readWordLE bSeeded (shOff + 9 * 64 + 32)
            assertEqInt "cross-section x86 ELF strSize" 31 strSize
            assertByteArrayEq "cross-section x86 ELF seeded vs fresh" bFresh bSeeded
          _ -> panic "cross-section x86 ELF objectBytes failed"
      _ -> panic "cross-section x86 ELF build failed"
    case (buildArmElf (ELF.Object seededDefs F.emptyCode Bin.emptyBlob Bin.emptyBlob SM.emptyStackMapSection), buildArmElf ELF.emptyObject) of
      (Right seededObj, Right freshObj) -> do
        rSeeded <- ELF.objectBytes seededObj
        rFresh <- ELF.objectBytes freshObj
        case (rSeeded, rFresh) of
          (Right bSeeded, Right bFresh) -> do
            shOff <- readWordLE bSeeded 40
            strSize <- readWordLE bSeeded (shOff + 9 * 64 + 32)
            assertEqInt "cross-section Arm64 ELF strSize" 34 strSize
            assertByteArrayEq "cross-section Arm64 ELF seeded vs fresh" bFresh bSeeded
          _ -> panic "cross-section Arm64 ELF objectBytes failed"
      _ -> panic "cross-section Arm64 ELF build failed"
    case (buildCoff (COFF.X86_64Object seededDefs X86Fixup.emptyCode Bin.emptyBlob Bin.emptyBlob SM.emptyStackMapSection), buildCoff COFF.emptyX86_64Object) of
      (Right seededObj, Right freshObj) -> do
        rSeeded <- COFF.x86_64ObjectBytes seededObj
        rFresh <- COFF.x86_64ObjectBytes freshObj
        case (rSeeded, rFresh) of
          (Right bSeeded, Right bFresh) -> do
            symOff <- readWordLE bSeeded 8
            nsyms <- readWordLE bSeeded 12
            strSize <- readWordLE bSeeded (symOff + nsyms * 18)
            assertEqInt "cross-section COFF nsyms" 4 nsyms
            assertEqInt "cross-section COFF strSize" 14 strSize
            assertByteArrayEq "cross-section COFF seeded vs fresh" bFresh bSeeded
            valid <- COFF.validateCOFF64 16777216 bSeeded
            case valid of
              Left err -> panic ("cross-section COFF validateCOFF64: " ++ err)
              Right () -> ioReturn ()
          _ -> panic "cross-section COFF objectBytes failed"
      _ -> panic "cross-section COFF build failed"
    case (buildMachO (Object seededDefs F.emptyCode Bin.emptyBlob Bin.emptyBlob SM.emptyStackMapSection), buildMachO emptyObject) of
      (Right seededObj, Right freshObj) -> do
        rSeeded <- objectBytes seededObj
        rFresh <- objectBytes freshObj
        case (rSeeded, rFresh) of
          (Right bSeeded, Right bFresh) -> do
            strSize <- readWordLE bSeeded 388
            assertEqInt "cross-section MachO strSize" 40 strSize
            assertByteArrayEq "cross-section MachO seeded vs fresh" bFresh bSeeded
          _ -> panic "cross-section MachO objectBytes failed"
      _ -> panic "cross-section MachO build failed"

checkTouchTableCountGuard :: IO ()
checkTouchTableCountGuard =
  let ok =
        runST
          ( stBind
              (newSTArray 2 0)
              ( \cells ->
                  let table = LS.Table 0 1 cells
                   in stBind
                        (LS.touchTable table 10 1073741823 0 0 False)
                        ( \r1 ->
                            stBind
                              (LS.touchTable table 8 0 4 0 False)
                              ( \r2 ->
                                  stBind
                                    (LS.touchTable table 6 1 0 0 False)
                                    ( \r3 ->
                                        stBind
                                          (LS.touchTable table 4 1073741824 0 0 False)
                                          (\r4 -> stBind (readSTArray cells 0) (\lo -> stBind (readSTArray cells 1) (\hi -> stReturn (r1 && r2 && r3 && L.not r4 && lo == shiftLInt 11 30 + 6 && hi == shiftLInt 1073741823 32 + 4))))
                                    )
                              )
                        )
              )
          )
   in if ok then ioReturn () else panic "LinearScan.touchTable count overflow guard failed"

spillReuseChecks :: Bool
spillReuseChecks =
  let -- (a) Three non-overlapping high-pressure waves reuse spill slots on both X86_64 and Arm64.
      waveSize = 30
      mkWave base accIn accOut =
        let seed i = LBin (base + i) LI64 LAdd (LReg 0) (LImm (i + 1))
            use i = LBin (base + waveSize + i) LI64 LAdd (LReg (if i == 0 then accIn else base + waveSize + i - 1)) (LReg (base + i))
            lastReg = base + waveSize + waveSize - 1
         in L.concat [L.map seed (indices 0 waveSize), L.map use (indices 0 waveSize), [LCopy accOut LI64 (LReg lastReg)]]
      threeWaves =
        LowFunction
          "threeWaves"
          True
          [(0, LI64)]
          [LI64]
          [ LowBlock
              0
              []
              ( L.concat
                  [ mkWave 100 0 1,
                    mkWave 200 1 2,
                    mkWave 300 2 3
                  ]
              )
              (LRet [LReg 3])
          ]
      waveX64Ok cc = case X86Select.selectFunction threeWaves of
        Left _ -> False
        Right m ->
          let live = X86Alloc.ranges cc m
              alloc@(X86Alloc.Allocation _ slots _ _) = X86Alloc.allocateRanges cc live
              verifyOk = L.not (L.isLeft (X86Verify.verifyAllocation cc live alloc))
              lowerOk = L.not (L.isLeft (X86Lower.lowerPositionedOptInPair cc threeWaves))
           in verifyOk && lowerOk && slots > 0 && slots <= 25
      waveArm64Ok = case Select.selectFunction threeWaves of
        Left _ -> False
        Right m ->
          let live = A.ranges m
              alloc@(A.Allocation _ slots _ _) = A.allocateRanges live
              verifyOk = L.not (L.isLeft (V.verifyAllocation live alloc))
              lowerOk = L.not (L.isLeft (lowerPositionedFor Frame.DarwinArm64ABI threeWaves))
           in verifyOk && lowerOk && slots > 0 && slots <= 12
      -- (b) Retroactive eviction (targetStart <= lastEnd < scanStart) must reject the
      -- expired slot and allocate a fresh slot, while a later interval starting after
      -- lastEnd may legally reuse slot 0.
      retroIntervals nPinned =
        let pinned = L.map (\i -> (i, A.Interval 0 30 False 10 0)) (indices 0 nPinned)
            shortHold = (nPinned, A.Interval 0 1 False 10 0)
            earlySpill = (nPinned + 1, A.Interval 0 8 False 1 0)
            evictee = (nPinned + 2, A.Interval 2 30 False 2 0)
            evictor = (nPinned + 3, A.Interval 10 15 False 10 0)
            reuser = (nPinned + 4, A.Interval 12 14 False 1 0)
         in IM.fromList (L.append pinned [shortHold, earlySpill, evictee, evictor, reuser])
      isSpill k h = case h of
        Just (A.Spill s) -> s == k
        _ -> False
      retroX64Ok =
        let ivs = retroIntervals 12
            live = X86Alloc.Ranges (X86Alloc.Sparse ivs) X86Alloc.emptyCrossings
            alloc@(X86Alloc.Allocation homes slots _ _) = X86Alloc.allocateRanges X64.ABISysV64 live
         in L.not (L.isLeft (X86Verify.verifyAllocation X64.ABISysV64 live alloc))
              && slots
              == 2
              && isSpill 0 (X86Alloc.lookupReg 13 homes)
              && isSpill 1 (X86Alloc.lookupReg 14 homes)
              && isSpill 0 (X86Alloc.lookupReg 16 homes)
      retroArm64Ok =
        let ivs = retroIntervals 23
            live = A.Ranges (A.Sparse ivs) IS.empty
            alloc@(A.Allocation homes slots _ _) = A.allocateRanges live
         in L.not (L.isLeft (V.verifyAllocation live alloc))
              && slots
              == 2
              && isSpill 0 (A.lookupReg 24 homes)
              && isSpill 1 (A.lookupReg 25 homes)
              && isSpill 0 (A.lookupReg 27 homes)
      -- (c) Parallel self-spill collapses to []; mixed GP+FP 3-cycles emit cross-bank
      -- XMovqToXmm / XMovqFromXmm and pass X86Verify.verifyPhysical on SysV64 & Win64.
      crossCycleOk cc =
        let fpScratch = X64.scratchFP cc
            frame = X86Frame.Frame cc [] 24 0 IM.empty 0 False X86Alloc.emptyFP
            validPhys xs = L.not (L.isLeft (X86Verify.verifyPhysical cc (L.concat [X86Frame.prologue frame, xs, X86Frame.epilogue frame, [X64.XRet]])))
            selfSpill = X86Moves.parallel fpScratch [X86Moves.Transfer (X86Frame.Stack 0) (X86Moves.At (X86Frame.Stack 0)) False]
            cycGP =
              X86Moves.parallel
                fpScratch
                [ X86Moves.Transfer (X86Frame.Stack 0) (X86Moves.At (X86Frame.Stack 8)) False,
                  X86Moves.Transfer (X86Frame.Register X64.xmm0) (X86Moves.At (X86Frame.Stack 0)) True,
                  X86Moves.Transfer (X86Frame.Stack 8) (X86Moves.At (X86Frame.Register X64.xmm0)) True
                ]
            cycFP =
              X86Moves.parallel
                fpScratch
                [ X86Moves.Transfer (X86Frame.Stack 0) (X86Moves.At (X86Frame.Stack 8)) True,
                  X86Moves.Transfer (X86Frame.Register X64.rax) (X86Moves.At (X86Frame.Stack 0)) False,
                  X86Moves.Transfer (X86Frame.Stack 8) (X86Moves.At (X86Frame.Register X64.rax)) False
                ]
            hasToXmm i = case i of
              X64.XMovqToXmm (X64.XMM 0) (X64.R 11) -> True
              _ -> False
            hasFromXmm i = case i of
              X64.XMovqFromXmm (X64.R 0) (X64.XMM s) -> s == X64.regIndex fpScratch
              _ -> False
         in L.null selfSpill
              && L.any hasToXmm cycGP
              && validPhys cycGP
              && L.any hasFromXmm cycFP
              && validPhys cycFP
   in waveX64Ok X64.ABISysV64
        && waveX64Ok X64.ABIWin64
        && waveArm64Ok
        && retroX64Ok
        && retroArm64Ok
        && crossCycleOk X64.ABISysV64
        && crossCycleOk X64.ABIWin64

codegen6A2Checks :: Bool
codegen6A2Checks =
  let -- 1. Layout.fallthrough forward physical stack-slot equivalence tracking
      ftSame = case X86Layout.fallthrough [X64.XStore 64 X64.rax X64.rsp 16, X64.XLoad 64 X64.rax X64.rsp 16, X64.XRet] of
        [X64.XStore 64 (X64.R 0) (X64.R 4) 16, X64.XRet] -> True
        _ -> False
      ftCrossJcc = case X86Layout.fallthrough [X64.XStore 64 X64.rax X64.rsp 16, X64.XJcc X64.CNE 99, X64.XLoad 64 X64.rdx X64.rsp 16, X64.XRet] of
        [X64.XStore 64 (X64.R 0) (X64.R 4) 16, X64.XJcc X64.CNE 99, X64.XMov (X64.R 2) (X64.R 0), X64.XRet] -> True
        _ -> False
      ftFp = case X86Layout.fallthrough [X64.XStore 64 X64.xmm0 X64.rsp 24, X64.XLoad 64 X64.xmm1 X64.rsp 24, X64.XRet] of
        [X64.XStore 64 (X64.XMM 0) (X64.R 4) 24, X64.XMovSD (X64.XMM 1) (X64.XMM 0), X64.XRet] -> True
        _ -> False
      ftDoubleLoad = case X86Layout.fallthrough [X64.XLoad 64 X64.rax X64.rsp 8, X64.XLoad 64 X64.rdx X64.rsp 8, X64.XRet] of
        [X64.XLoad 64 (X64.R 0) (X64.R 4) 8, X64.XMov (X64.R 2) (X64.R 0), X64.XRet] -> True
        _ -> False
      keepsLoad barrier =
        let out = X86Layout.fallthrough [X64.XStore 64 X64.rax X64.rsp 16, barrier, X64.XLoad 64 X64.rdx X64.rsp 16, X64.XRet]
            isLoad i = case i of
              X64.XLoad 64 (X64.R 2) (X64.R 4) 16 -> True
              _ -> False
         in L.any isLoad out
      ftNo32Prop = case X86Layout.fallthrough [X64.XStore 64 X64.rax X64.rsp 16, X64.XMov X64.edx X64.eax, X64.XAddI X64.rax 1, X64.XLoad 64 X64.rbx X64.rsp 16, X64.XRet] of
        [_, _, _, X64.XLoad 64 (X64.R 3) (X64.R 4) 16, X64.XRet] -> True
        _ -> False
      ftRspEscape = case X86Layout.fallthrough [X64.XLea X64.rax X64.rsp 0, X64.XStore 64 X64.rbx X64.rsp 0, X64.XStore 64 X64.rcx X64.rax 0, X64.XLoad 64 X64.rdx X64.rsp 0, X64.XRet] of
        [_, _, _, X64.XLoad 64 (X64.R 2) (X64.R 4) 0, X64.XRet] -> True
        _ -> False
      ftRspEscapeSticky = case X86Layout.fallthrough [X64.XMov X64.rax X64.rsp, X64.XLabel 1, X64.XStore 64 X64.rbx X64.rsp 8, X64.XStoreImm 64 X64.rax 8 0, X64.XLoad 64 X64.rdx X64.rsp 8, X64.XRet] of
        [_, _, _, _, X64.XLoad 64 (X64.R 2) (X64.R 4) 8, X64.XRet] -> True
        _ -> False
      -- Control-flow escape where the RSP address producer block (Label 2)
      -- appears AFTER the consumer block (Label 1) in text order.
      keepsLoadAfterLateEscape writeOp =
        let stream =
              [ X64.XSubI X64.rsp 8,
                X64.XLabel 0,
                X64.XJmp 2,
                X64.XLabel 1,
                X64.XMovImm32 X64.eax 1,
                X64.XStore 64 X64.rax X64.rsp 0,
                writeOp,
                X64.XLoad 64 X64.rax X64.rsp 0,
                X64.XAddI X64.rsp 8,
                X64.XRet,
                X64.XLabel 2,
                X64.XLea X64.rcx X64.rsp 0,
                X64.XJmp 1
              ]
            isReload i = case i of
              X64.XLoad 64 (X64.R 0) (X64.R 4) 0 -> True
              _ -> False
         in L.any isReload (X86Layout.fallthrough stream)
      ftLateEscapeStoreImm = keepsLoadAfterLateEscape (X64.XStoreImm 64 X64.rcx 0 2)
      ftLateEscapeStore = keepsLoadAfterLateEscape (X64.XStore 64 X64.rdx X64.rcx 0)
      ftLateEscapeOrMR = keepsLoadAfterLateEscape (X64.XOrMR X64.rcx 0 X64.rdx)
      ftLateEscapeOrMRIdx = keepsLoadAfterLateEscape (X64.XOrMRIdx X64.rcx X64.rbx 8 0 X64.rdx)
      ftNoEscapeHeapStore = case X86Layout.fallthrough [X64.XStore 64 X64.rbx X64.rsp 0, X64.XStore 64 X64.rcx X64.rax 0, X64.XLoad 64 X64.rdx X64.rsp 0, X64.XRet] of
        [_, _, X64.XMov (X64.R 2) (X64.R 3), X64.XRet] -> True
        _ -> False
      ftJoinLabelClears =
        let out = X86Layout.fallthrough [X64.XStore 64 X64.rax X64.rsp 16, X64.XLabel 7, X64.XLoad 64 X64.rdx X64.rsp 16, X64.XJcc X64.CNE 7, X64.XRet]
            isLoad i = case i of
              X64.XLoad 64 (X64.R 2) (X64.R 4) 16 -> True
              _ -> False
         in L.any isLoad out
      ftUnrefLabelPreserves =
        case X86Layout.fallthrough [X64.XStore 64 X64.rax X64.rsp 16, X64.XJcc X64.CE 9, X64.XJmp 7, X64.XLabel 7, X64.XLoad 64 X64.rdx X64.rsp 16, X64.XRet, X64.XLabel 9, X64.XRet] of
          [X64.XStore 64 (X64.R 0) (X64.R 4) 16, X64.XJcc X64.CE 9, X64.XLabel 7, X64.XMov (X64.R 2) (X64.R 0), X64.XRet, X64.XLabel 9, X64.XRet] -> True
          _ -> False
      ftOk =
        ftSame
          && ftCrossJcc
          && ftFp
          && ftDoubleLoad
          && ftJoinLabelClears
          && ftUnrefLabelPreserves
          && keepsLoad (X64.XCallSym "ext")
          && keepsLoad (X64.XSubI X64.rsp 16)
          && keepsLoad (X64.XStoreImm 64 X64.rsp 16 0)
          && keepsLoad (X64.XAddI X64.rax 1)
          && ftNo32Prop
          && ftRspEscape
          && ftRspEscapeSticky
          && ftLateEscapeStoreImm
          && ftLateEscapeStore
          && ftLateEscapeOrMR
          && ftLateEscapeOrMRIdx
          && ftNoEscapeHeapStore
      -- 2. XCmpI reg 0 -> XTest reg reg, direct spill load in lowerAluImm/lowerShiftImm,
      --    and 64-bit VInt XCmpRM vs 32-bit VE safety.
      mkEnv cc =
        let alloc = X86Alloc.Allocation (X86Alloc.Sparse (IM.fromList [(0, X86Alloc.GP 0), (1, X86Alloc.GP 2), (2, X86Alloc.Spill 0)])) 1 0 0
            frame = X86Frame.Frame cc [] 8 0 IM.empty 0 False X86Alloc.emptyFP
         in X86Moves.Env cc alloc frame Nothing
      envSysV = mkEnv X64.ABISysV64
      cmpZeroOk = case X86Lower.lowerInst envSysV (X86Machine.BranchCmpImm X64.CE (X64.VInt 0) 0 1 2) of
        Right [X64.XTest (X64.R 0) (X64.R 0), X64.XJcc X64.CE 1, X64.XJmp 2] -> True
        _ -> False
      directAluOk = case X86Lower.lowerInst envSysV (X86Machine.AluImm X86Machine.MSub (X64.VInt 0) (X64.VInt 2) 5) of
        Right [X64.XLoad 64 (X64.R 0) (X64.R 4) 0, X64.XSubI (X64.R 0) 5] -> True
        _ -> False
      directShiftOk = case X86Lower.lowerInst envSysV (X86Machine.ShiftImm X86Machine.MShr (X64.VInt 0) (X64.VInt 2) 3) of
        Right [X64.XLoad 64 (X64.R 0) (X64.R 4) 0, X64.XShrI (X64.R 0) 3] -> True
        _ -> False
      cmpRm64Ok = case X86Lower.lowerInst envSysV (X86Machine.BranchCmp X64.CL (X64.VInt 2) (X64.VInt 0) 1 2) of
        Right [X64.XCmpRM (X64.R 0) (X64.R 4) 0, X64.XJcc X64.CG 1, X64.XJmp 2] -> True
        _ -> False
      cmpRm32Guarded = case X86Lower.lowerInst envSysV (X86Machine.BranchCmp X64.CL (X64.VE 2) (X64.VE 0) 1 2) of
        Right ops ->
          let isCmpRm i = case i of
                X64.XCmpRM _ _ _ -> True
                _ -> False
           in L.not (L.any isCmpRm ops)
        _ -> False
      -- 3. Post-Alloc compare+select fusion with flag-preserving Constant/Address
      --    materialization (ICmp, ICmpImm, And+ICmp 0): fuses without hoisting
      --    constants across ICmp, keeping 7-live-volatile SysV64 functions frameless.
      isSetCC i = case i of
        X64.XSetCC _ _ -> True
        _ -> False
      isCmov i = case i of
        X64.XCmov _ _ _ -> True
        _ -> False
      isTestI1 i = case i of
        X64.XTestI _ 1 -> True
        _ -> False
      isPush i = case i of
        X64.XPush _ -> True
        _ -> False
      -- Regression for mlf.compare.string[raw] SysV64 saved==0: 4 live-across
      -- values plus 2 compared operands select between two immediate constants
      -- (would reach 8 live GP regs and push RBX if constants were hoisted
      -- before ICmp, stays at 7 volatile GP regs / saved==0 without hoisting).
      tightSelect7Fn =
        LowFunction
          "tightSelect7"
          True
          [(0, LI64), (1, LI64), (2, LI64), (3, LI64), (4, LI64), (5, LI64)]
          [LI64]
          [ LowBlock
              0
              []
              [ LCmp 6 LI64 LSLt (LReg 4) (LReg 5),
                LSelect 7 LI64 (LReg 6) (LImm (0 - 1)) (LImm 3),
                LBin 8 LI64 LAdd (LReg 7) (LReg 0),
                LBin 9 LI64 LAdd (LReg 8) (LReg 1),
                LBin 10 LI64 LAdd (LReg 9) (LReg 2),
                LBin 11 LI64 LAdd (LReg 10) (LReg 3)
              ]
              (LRet [LReg 11])
          ]
      tightSelect7Ok = case X86Select.selectFunction tightSelect7Fn of
        Left _ -> False
        Right m -> case X86Lower.assignMachineWith X64.ABISysV64 (X86Verify.StrictReturns (\_ -> Nothing)) m of
          Left _ -> False
          Right (X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation _ slots saved _) _ _ _)) ->
            slots == 0 && saved == 0 && case X86Lower.lowerPositionedOptInPair X64.ABISysV64 tightSelect7Fn of
              Left _ -> False
              Right pos ->
                let code = X86Fixup.stream pos
                 in L.not (L.any isPush code) && L.not (L.any isSetCC code) && L.any isCmov code
      boxedBoolFn =
        LowFunction
          "boxedBool"
          True
          [(0, LI64), (1, LI64)]
          [LI64]
          [ LowBlock
              0
              []
              [ LCmp 2 LI64 LSLt (LReg 0) (LReg 1),
                LSelect 3 LI64 (LReg 2) (LImm 6) (LImm 2)
              ]
              (LRet [LReg 3])
          ]
      zeroConstSelFn =
        LowFunction
          "zeroConstSel"
          True
          [(0, LI64)]
          [LI64]
          [ LowBlock
              0
              []
              [ LCmp 2 LI64 LEq (LReg 0) (LImm 5),
                LSelect 3 LI64 (LReg 2) (LImm 0) (LImm 1)
              ]
              (LRet [LReg 3])
          ]
      andTestSelFn =
        LowFunction
          "andTestSel"
          True
          [(0, LI64)]
          [LI64]
          [ LowBlock
              0
              []
              [ LBin 2 LI64 LAnd (LReg 0) (LImm 1),
                LCmp 3 LI64 LNe (LReg 2) (LImm 0),
                LSelect 4 LI64 (LReg 3) (LImm 6) (LImm 2)
              ]
              (LRet [LReg 4])
          ]
      checkFusedSelect cc fn extra = case X86Lower.lowerPositionedOptInPair cc fn of
        Left _ -> False
        Right pos ->
          let code = X86Fixup.stream pos
           in L.not (L.any isSetCC code) && L.any isCmov code && extra code
      selectFusionOk =
        tightSelect7Ok
          && checkFusedSelect X64.ABISysV64 boxedBoolFn (\_ -> True)
          && checkFusedSelect X64.ABIWin64 boxedBoolFn (\_ -> True)
          && checkFusedSelect X64.ABISysV64 zeroConstSelFn (\_ -> True)
          && checkFusedSelect X64.ABIWin64 zeroConstSelFn (\_ -> True)
          && checkFusedSelect X64.ABISysV64 andTestSelFn (L.any isTestI1)
          && checkFusedSelect X64.ABIWin64 andTestSelFn (L.any isTestI1)
      -- 4. Inline mlf_tag ShiftImm 16 hoisting: fuses BranchCmpImm (no XSetCC)
      --    and still sinks cold mlf_tag failure block after the hot path.
      inlineTagFn =
        LowFunction
          "inlineTag"
          True
          [(0, LPtr)]
          [LI64]
          [ LowBlock
              0
              []
              [ LLoad 2 LI64 (LReg 0) (0 - 8),
                LBin 3 LI64 LAnd (LReg 2) (LImm 239),
                LCmp 4 LI64 LEq (LReg 3) (LImm 12),
                LBin 5 LI64 LLShr (LReg 2) (LImm 16)
              ]
              (LBranch (LReg 4) (LowEdge 2 []) (LowEdge 1 [])),
            LowBlock
              1
              []
              [LCall [(6, LI64)] (LSymbol "mlf_tag") [(LPtr, LReg 0)]]
              (LRet [LReg 6]),
            LowBlock
              2
              []
              []
              (LRet [LReg 5])
          ]
      inlineTagOk = case X86Select.selectFunction inlineTagFn of
        Left _ -> False
        Right m@(X86Machine.MachineFunction _ _ _ _ blks) ->
          let ordered = X86Lower.orderHotCold X86Lower.summarizeLayoutBlock blks
              labels = L.map (\(X86Machine.MachineBlock l _ _) -> l) ordered
              sunkOk = L.eqList (==) labels [0, 2, 1]
              lowerOk cc = case X86Lower.lowerPositionedOptInPair cc inlineTagFn of
                Left _ -> False
                Right pos -> L.not (L.any isSetCC (X86Fixup.stream pos))
           in sunkOk && lowerOk X64.ABISysV64 && lowerOk X64.ABIWin64
      arm64SelfCopyDropOk =
        let fn =
              LowFunction
                "arm64SelfCopyLoop"
                True
                [(0, LI64), (1, LI64)]
                [LI64]
                [ LowBlock 0 [] [LCmp 2 LI64 LEq (LReg 1) (LImm 0)] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
                  LowBlock 1 [] [] (LRet [LReg 0]),
                  LowBlock 2 [] [LBin 3 LI64 LSub (LReg 1) (LImm 1)] (LTail (LSymbol "arm64SelfCopyLoop") [(LI64, LReg 0), (LI64, LReg 3)])
                ]
            fnBarrier =
              LowFunction
                "arm64SelfCopyBarrier"
                True
                [(0, LI64), (1, LI64)]
                [LI64]
                [ LowBlock 0 [] [LCmp 2 LI64 LEq (LReg 1) (LImm 0)] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
                  LowBlock 1 [] [] (LRet [LReg 0]),
                  LowBlock 2 [] [LCall [(3, LI64)] (LSymbol "ext_step") [(LI64, LReg 1)]] (LTail (LSymbol "arm64SelfCopyBarrier") [(LI64, LReg 0), (LI64, LReg 3)])
                ]
            noParallel (M.MachineBlock _ body _) =
              L.all (\i -> case i of M.Parallel _ -> False; _ -> True) body
            hasInPlaceSub (M.MachineBlock _ body _) =
              L.any (\i -> case i of M.Native (ASubI (VInt 1) (VInt 1) 1) -> True; _ -> False) body
            hasSingleParallel (M.MachineBlock _ body _) =
              L.any (\i -> case i of M.Parallel [(VInt 1, M.Reg (VInt 3))] -> True; _ -> False) body
         in case (Select.selectFunction fn, Select.selectFunction fnBarrier) of
              (Right (M.MachineFunction _ _ _ blks), Right (M.MachineFunction _ _ _ bBar)) ->
                L.all noParallel blks && L.any hasInPlaceSub blks && L.any hasSingleParallel bBar
              _ -> False
      arm64Pr6dOk =
        let -- Two-tier ABI hints keep (x0,x1,x2) unrotated at entry even when
            -- a cold branch passes (opcode, x0, x1) to a tail call.
            fnApplyLike =
              LowFunction
                "arm64_apply_like"
                True
                [(0, LI64), (1, LI64), (2, LI64)]
                [LI64]
                [ LowBlock 0 [] [LCmp 3 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
                  LowBlock 1 [] [] (LTail (LSymbol "fast_apply2") [(LI64, LReg 0), (LI64, LReg 1), (LI64, LReg 2)]),
                  LowBlock 2 [] [] (LTail (LSymbol "prim2") [(LI64, LImm 50), (LI64, LReg 0), (LI64, LReg 1)])
                ]
            -- Left-immediate commutation: 1 < x and 7 + x use ACmpI / AAddI directly.
            fnLeftImm =
              LowFunction
                "arm64_left_imm"
                True
                [(0, LI64)]
                [LI64]
                [ LowBlock
                    0
                    []
                    [ LCmp 1 LI64 LSLt (LImm 1) (LReg 0),
                      LBin 2 LI64 LAdd (LImm 7) (LReg 0),
                      LSelect 3 LI64 (LReg 1) (LReg 2) (LReg 0)
                    ]
                    (LRet [LReg 3])
                ]
            startsClean xs = case xs of
              ALabel 0 : ACBZ (X 0) _ : _ -> True
              ALabel 0 : ACBNZ (X 0) _ : _ -> True
              ALabel 0 : ACmpI (X 0) 0 : _ -> True
              _ -> False
            hasCmpI1 xs = L.any (\i -> case i of ACmpI _ 1 -> True; _ -> False) xs
            hasAddI7 xs = L.any (\i -> case i of AAddI _ _ 7 -> True; _ -> False) xs
         in case (lowerFunction fnApplyLike, lowerFunction fnLeftImm) of
              (Right codeApply, Right codeImm) -> startsClean codeApply && hasCmpI1 codeImm && hasAddI7 codeImm
              _ -> False
   in ftOk && cmpZeroOk && directAluOk && directShiftOk && cmpRm64Ok && cmpRm32Guarded && selectFusionOk && inlineTagOk && arm64SelfCopyDropOk && arm64Pr6dOk

-- End-to-end #495 Phase 2 MSM1 stack-map contract tests across all 4 ABIs
-- (ABISysV64, ABIWin64, DarwinArm64ABI, LinuxAAPCS64), verifying byte-for-byte
-- compatibility with runtime/mlf_stackmap.h.
checkStackMapContracts :: IO ()
checkStackMapContracts = do
  let readU16 buf off = do
        b0 <- readByteArray buf off
        b1 <- readByteArray buf (off + 1)
        ioReturn (orInt b0 (shiftLInt b1 8))
      readU32 buf off = do
        b0 <- readByteArray buf off
        b1 <- readByteArray buf (off + 1)
        b2 <- readByteArray buf (off + 2)
        b3 <- readByteArray buf (off + 3)
        ioReturn (orInt b0 (orInt (shiftLInt b1 8) (orInt (shiftLInt b2 16) (shiftLInt b3 24))))
      popcnt16 m = go m 0
        where
          go x acc = if x == 0 then acc else go (andInt x (x - 1)) (acc + 1)
      usableBytes frame flags saved =
        let n = popcnt16 saved
            header =
              if andInt flags 2 /= 0
                then 16 + 16 * unsignedShiftRInt (n + 1) 1
                else 8 * (1 + andInt flags 1 + n)
         in frame - header
      checkDisjoint buf bitsOff gcWords ptrWords =
        let walk i =
              if i >= gcWords || i >= ptrWords
                then ioReturn ()
                else do
                  g <- readU32 buf (bitsOff + 4 * i)
                  p <- readU32 buf (bitsOff + 4 * (gcWords + i))
                  if andInt g p /= 0 then panic "overlapping stackmap words" else walk (i + 1)
         in walk 0
      expandCompact abi c =
        if abi == SM.smAbiSysV64
          then
            orInt
              (if andInt c 1 /= 0 then shiftLInt 1 3 else 0)
              ( orInt
                  (if andInt c 2 /= 0 then shiftLInt 1 5 else 0)
                  ( orInt
                      (if andInt c 4 /= 0 then shiftLInt 1 12 else 0)
                      ( orInt
                          (if andInt c 8 /= 0 then shiftLInt 1 13 else 0)
                          ( orInt
                              (if andInt c 16 /= 0 then shiftLInt 1 14 else 0)
                              (if andInt c 32 /= 0 then shiftLInt 1 15 else 0)
                          )
                      )
                  )
              )
          else
            if abi == SM.smAbiWin64
              then
                orInt
                  (if andInt c 1 /= 0 then shiftLInt 1 3 else 0)
                  ( orInt
                      (if andInt c 2 /= 0 then shiftLInt 1 5 else 0)
                      ( orInt
                          (if andInt c 4 /= 0 then shiftLInt 1 6 else 0)
                          ( orInt
                              (if andInt c 8 /= 0 then shiftLInt 1 7 else 0)
                              ( orInt
                                  (if andInt c 16 /= 0 then shiftLInt 1 12 else 0)
                                  ( orInt
                                      (if andInt c 32 /= 0 then shiftLInt 1 13 else 0)
                                      ( orInt
                                          (if andInt c 64 /= 0 then shiftLInt 1 14 else 0)
                                          (if andInt c 128 /= 0 then shiftLInt 1 15 else 0)
                                      )
                                  )
                              )
                          )
                      )
                  )
              else c
      bitmapCount buf baseOff words = go 0 0
        where
          go wi acc =
            if wi >= words
              then ioReturn acc
              else do
                w <- readU32 buf (baseOff + wi * 4)
                let cntWord x c = if x == 0 then c else cntWord (andInt x (x - 1)) (c + 1)
                go (wi + 1) (acc + cntWord (andInt w 0xffffffff) 0)
      bitmapMaxWord buf baseOff words baseW = go 0 (0 - 1)
        where
          go wi best =
            if wi >= words
              then ioReturn best
              else do
                w <- readU32 buf (baseOff + wi * 4)
                let scanBits b cur =
                      if b >= 32
                        then cur
                        else
                          let next = if andInt (unsignedShiftRInt w b) 1 /= 0 then baseW + wi * 32 + b else cur
                           in scanBits (b + 1) next
                go (wi + 1) (scanBits 0 best)
      -- Decode a single-function MSM1 unit and return:
      -- (fnSize, fnFlags, fnFrame, fnSaved, [(retOff, siteFlags, effFrame, effSaved, effFlags, gcRegMask, ptrRegMask, gcSlotCnt, ptrSlotCnt, maxSlotWord)])
      decodeSingleUnit abi sm = do
        encRes <- SM.encodeStackMapSection abi sm
        case encRes of
          Left err -> panic ("stackmap encode failed: " ++ err)
          Right (SM.EncodedStackMap buf sz _ relCnt) -> do
            if sz < 32 || andInt sz 7 /= 0 || relCnt /= 1
              then panic "stackmap unit alignment or reloc count mismatch"
              else ioReturn ()
            magic <- readU32 buf 0
            ver <- readU16 buf 4
            tabi <- readU16 buf 6
            fnCnt <- readU32 buf 8
            siteCnt <- readU32 buf 12
            poolBytes <- readU32 buf 16
            unitBytes <- readU32 buf 20
            if magic /= SM.stackMapMagic || ver /= SM.stackMapVersion || tabi /= abi || fnCnt /= 1 || unitBytes /= sz || andInt poolBytes 7 /= 0 || unitBytes /= 32 + 24 + siteCnt * 8 + poolBytes
              then panic "stackmap unit header mismatch"
              else ioReturn ()
            fnSize <- readU32 buf (32 + 8)
            frameAndFl <- readU32 buf (32 + 12)
            savedMask <- readU16 buf (32 + 16)
            scnt <- readU16 buf (32 + 18)
            firstSite <- readU32 buf (32 + 20)
            if scnt /= siteCnt || firstSite /= 0 || fnSize <= 0
              then panic "stackmap function header mismatch"
              else ioReturn ()
            let fnFrame = andInt frameAndFl 0x00FFFFFF
                fnFlags = unsignedShiftRInt frameAndFl 24
                sitesOff = 32 + 24
                poolOff = sitesOff + siteCnt * 8
                decodeSites idx prevRet rev =
                  if idx >= scnt
                    then ioReturn (L.reverse rev)
                    else do
                      w0 <- readU32 buf (sitesOff + idx * 8)
                      w1 <- readU32 buf (sitesOff + idx * 8 + 4)
                      let retOff = andInt w0 0x00FFFFFF
                          sFlags = unsignedShiftRInt w0 24
                      if retOff <= prevRet || retOff > fnSize
                        then panic "stackmap ret_off out of order or bounds"
                        else ioReturn ()
                      if andInt sFlags SM.siteFlagOverflow == 0
                        then do
                          let sMask = andInt w1 0xFFFF
                              baseW = andInt (unsignedShiftRInt w1 16) 0xFF
                              gcRm = expandCompact abi (andInt (unsignedShiftRInt w1 24) 0xFF)
                              gcCnt = popcnt16 sMask
                              maxW =
                                let scan b best =
                                      if b >= 16
                                        then best
                                        else scan (b + 1) (if andInt (unsignedShiftRInt sMask b) 1 /= 0 then baseW + b else best)
                                 in scan 0 (0 - 1)
                              usable = usableBytes fnFrame fnFlags savedMask
                          if fnFrame <= 0 || andInt fnFrame 15 /= 0 || usable < 0 || maxW * 8 >= usable
                            then panic "stackmap inline slot exceeds usable frame"
                            else decodeSites (idx + 1) retOff ((retOff, sFlags, fnFrame, savedMask, fnFlags, gcRm, 0, gcCnt, 0, maxW) : rev)
                        else do
                          let p = poolOff + w1
                          gcRm <- readU16 buf p
                          ptrRm <- readU16 buf (p + 2)
                          gcWords <- readU16 buf (p + 4)
                          ptrWords <- readU16 buf (p + 6)
                          baseW <- readU32 buf (p + 8)
                          (effFrame, effSaved, effFlags, bitsOff) <-
                            if andInt sFlags SM.siteFlagTransient /= 0
                              then do
                                trF <- readU32 buf (p + 12)
                                trS <- readU16 buf (p + 16)
                                trFl <- readU16 buf (p + 18)
                                ioReturn (trF, trS, orInt fnFlags trFl, p + 20)
                              else ioReturn (fnFrame, savedMask, fnFlags, p + 12)
                          checkDisjoint buf bitsOff gcWords ptrWords
                          gcCnt <- bitmapCount buf bitsOff gcWords
                          ptrCnt <- bitmapCount buf (bitsOff + gcWords * 4) ptrWords
                          maxGc <- bitmapMaxWord buf bitsOff gcWords baseW
                          maxPtr <- bitmapMaxWord buf (bitsOff + gcWords * 4) ptrWords baseW
                          let maxW = if maxGc > maxPtr then maxGc else maxPtr
                              usable = usableBytes effFrame effFlags effSaved
                          if andInt gcRm ptrRm /= 0 || effFrame <= 0 || andInt effFrame 15 /= 0 || usable < 0 || maxW * 8 >= usable
                            then panic "invalid stackmap overflow roots or usable frame"
                            else decodeSites (idx + 1) retOff ((retOff, sFlags, effFrame, effSaved, effFlags, gcRm, ptrRm, gcCnt, ptrCnt, maxW) : rev)
            sites <- decodeSites 0 0 []
            ioReturn (fnSize, fnFlags, fnFrame, savedMask, sites)
      lowerOneX86 cc fn = encodeX86 fn (X86Lower.lowerPositioned cc (\_ -> Nothing) fn)
      encodeX86 fn result = case result of
        Left err -> panic ("stackmap x86 lower failed: " ++ err)
        Right pos -> case fn of
          LowFunction name _ _ _ _ -> case X86Fixup.encodePositionedWithStackMap name X86Fixup.emptyCode pos of
            Left err -> panic ("stackmap x86 fixup failed: " ++ err)
            Right (_, Nothing) -> panic ("stackmap missing for " ++ name)
            Right (_, Just fnMap) -> SM.addFunctionStackMap fnMap SM.emptyStackMapSection
      lowerOneArm64 abi fn = encodeArm64 fn (lowerPositionedFor abi fn)
      encodeArm64 fn result = case result of
        Left err -> panic ("stackmap arm64 lower failed: " ++ err)
        Right pos -> case fn of
          LowFunction name _ _ _ _ -> case F.encodePositionedWithStackMap name F.emptyCode pos of
            Left err -> panic ("stackmap arm64 fixup failed: " ++ err)
            Right (_, Nothing) -> panic ("stackmap missing for " ++ name)
            Right (_, Just fnMap) -> SM.addFunctionStackMap fnMap SM.emptyStackMapSection
      -- Scenario 1: 14 LGc + 2 LI64 + 2 LF64 live across call -> forces callee-saved regs + spills, excludes scalars.
      gcAndScalarFn =
        let gcParams = L.map (\i -> (i, LGc)) (indices 0 14)
            params = L.append gcParams [(14, LI64), (15, LI64), (16, LF64), (17, LF64)]
            useGc i = LCall [(20 + i, LGc)] (LSymbol "hostCombineGc") [(LGc, LReg (19 + i)), (LGc, LReg i)]
            body =
              L.concat
                [ [LCall [(19, LGc)] (LSymbol "hostCall") [(LI64, LReg 14)]],
                  L.map useGc (indices 0 14),
                  [ LBin 40 LI64 LAdd (LReg 14) (LReg 15),
                    LBin 41 LF64 LFAdd (LReg 16) (LReg 17),
                    LCall [(42, LGc)] (LSymbol "hostSink") [(LGc, LReg 33), (LI64, LReg 40), (LF64, LReg 41)]
                  ]
                ]
         in LowFunction "sm_gc_and_scalar" True params [LGc] [LowBlock 0 [] body (LRet [LReg 42])]
      checkScenario1 abi sm expectedFlags forbidRbp = do
        (_, fnFlags, _, savedMask, sites) <- decodeSingleUnit abi sm
        if fnFlags /= expectedFlags
          then panic "stackmap scenario 1 func_flags mismatch"
          else ioReturn ()
        if forbidRbp && andInt savedMask (shiftLInt 1 5) /= 0
          then panic "stackmap scenario 1 Win64 saved_reg_mask must exclude RBP"
          else ioReturn ()
        case sites of
          (_, sFlags, _, _, _, gcRm, ptrRm, gcCnt, ptrCnt, _) : _ ->
            if popcnt16 gcRm + gcCnt /= 14 || ptrRm /= 0 || ptrCnt /= 0 || andInt sFlags SM.siteFlagHasPtr /= 0
              then panic "stackmap scenario 1 root count mismatch or scalar leak"
              else ioReturn ()
          [] -> panic "stackmap scenario 1 empty sites"
      -- Scenario 2a: mlf.force.enter pattern (LGc -> LPtr dereferenced across call => strictly LPtr, NEVER LGc!).
      forceEnterFn =
        LowFunction
          "sm_force_enter"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 1 LPtr (LBitcast LGc) (LReg 0),
                LLoad 2 LI64 (LReg 1) 0,
                LCall [(3, LGc)] (LSymbol "mlf_force") [(LGc, LReg 0)],
                LStore LI64 (LReg 2) (LReg 1) 8
              ]
              (LRet [LReg 3])
          ]
      checkScenario2a abi sm = do
        (_, _, _, _, sites) <- decodeSingleUnit abi sm
        case sites of
          [(_, sFlags, _, _, _, gcRm, ptrRm, gcCnt, ptrCnt, _)] ->
            if andInt sFlags SM.siteFlagOverflow
              == 0
              || andInt sFlags SM.siteFlagHasPtr
              == 0
              || gcRm
              /= 0
              || gcCnt
              /= 0
              || popcnt16 ptrRm
              + ptrCnt
              /= 1
              then panic "stackmap scenario 2a mlf.force.enter must classify thunk strictly as LPtr"
              else ioReturn ()
          _ -> panic "stackmap scenario 2a expected exactly 1 site"
      -- Scenario 2b: 1-capture closure env :: LPtr used ONLY via LBitcast LPtr -> LGc => exact inline movable LGc!
      closureEnvFn =
        LowFunction
          "sm_closure_env1"
          True
          [(0, LPtr), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 2 LGc (LBitcast LPtr) (LReg 0),
                LCall [(3, LGc)] (LSymbol "hostCall") [(LGc, LReg 1)],
                LCall [(4, LGc)] (LSymbol "hostCall2") [(LGc, LReg 2), (LGc, LReg 3)]
              ]
              (LRet [LReg 4])
          ]
      checkScenario2b abi sm = do
        (_, _, _, _, sites) <- decodeSingleUnit abi sm
        case sites of
          (_, sFlags, _, _, _, gcRm, ptrRm, gcCnt, ptrCnt, _) : _ ->
            if sFlags /= 0 || ptrRm /= 0 || ptrCnt /= 0 || popcnt16 gcRm + gcCnt /= 1
              then panic "stackmap scenario 2b 1-capture closure env must stay inline movable LGc"
              else ioReturn ()
          _ -> panic "stackmap scenario 2b expected sites"
      -- Scenario 3: Defer.hs transient cold frame with live LGc + live LPtr across cold mlf_force call.
      deferFn =
        LowFunction
          "sm_defer_transient"
          True
          [(0, LGc), (1, LPtr), (2, LI64)]
          [LGc]
          [ LowBlock
              0
              []
              [LCmp 3 LI64 LEq (LReg 2) (LImm 0)]
              (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [] (LRet [LReg 0]),
            LowBlock
              2
              []
              [ LCall [(4, LGc)] (LSymbol "mlf_force") [(LGc, LReg 0)],
                LLoad 5 LI64 (LReg 1) 0,
                LStore LI64 (LReg 5) (LReg 1) 8
              ]
              (LRet [LReg 0])
          ]
      checkScenario3 abi sm expectedEffFlags = do
        (_, _, fnFrame, savedMask, sites) <- decodeSingleUnit abi sm
        if fnFrame /= 0 || savedMask /= 0
          then panic "stackmap scenario 3 deferred function header must have frame_bytes=0 saved_reg_mask=0"
          else ioReturn ()
        case sites of
          [(_, sFlags, effFrame, effSaved, effFlags, gcRm, ptrRm, gcCnt, ptrCnt, _)] ->
            let wantFlags = orInt SM.siteFlagOverflow (orInt SM.siteFlagTransient SM.siteFlagHasPtr)
             in if sFlags
                  /= wantFlags
                  || effFrame
                  <= 0
                  || andInt effFrame 15
                  /= 0
                  || effSaved
                  /= 0
                  || effFlags
                  /= expectedEffFlags
                  || gcRm
                  /= 0
                  || ptrRm
                  /= 0
                  || gcCnt
                  /= 1
                  || ptrCnt
                  /= 1
                  then panic "stackmap scenario 3 transient frame metadata mismatch"
                  else ioReturn ()
          _ -> panic "stackmap scenario 3 expected 1 transient call site"
      -- Scenario 4: LAlloca 32B (4 words) + LCall + demoted LTail => 2 sites, both include all 4 alloca ptr words.
      allocaDemotedFn =
        LowFunction
          "sm_alloca_demoted"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LAlloca 1 32 16,
                LStore LGc (LReg 0) (LReg 1) 0,
                LCall [(2, LGc)] (LSymbol "hostCall") [(LPtr, LReg 1), (LGc, LReg 0)]
              ]
              (LTail (LSymbol "hostTail") [(LGc, LReg 2), (LPtr, LReg 1)])
          ]
      checkScenario4 abi sm = do
        (_, _, _, _, sites) <- decodeSingleUnit abi sm
        case sites of
          [(_, fl1, _, _, _, _, _, _, ptr1, _), (_, fl2, _, _, _, _, _, _, ptr2, _)] ->
            if andInt fl1 SM.siteFlagHasPtr == 0 || andInt fl2 SM.siteFlagHasPtr == 0 || ptr1 < 4 || ptr2 < 4
              then panic "stackmap scenario 4 LAlloca + demoted LTail missing ptr words"
              else ioReturn ()
          _ -> panic "stackmap scenario 4 expected 2 call sites (LCall + demoted LTail)"
      -- Scenario 5: Win64 >= 4096 B frame with ___chkstk_ms probe excluded & multi-word bitmap.
      win64ProbeFn =
        LowFunction
          "sm_win64_probe"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LAlloca 1 4160 16,
                LStore LGc (LReg 0) (LReg 1) 0,
                LCall [(2, LGc)] (LSymbol "hostCall") [(LPtr, LReg 1)],
                LCall [(3, LGc)] (LSymbol "hostCombineGc") [(LGc, LReg 0), (LGc, LReg 2)]
              ]
              (LRet [LReg 3])
          ]
  checkScenario1 SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 gcAndScalarFn) 0 False
  checkScenario1 SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 gcAndScalarFn) SM.fnFlagHasFP True
  checkScenario1 SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI gcAndScalarFn) (orInt SM.fnFlagHasFP SM.fnFlagArm64) False
  checkScenario1 SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 gcAndScalarFn) (orInt SM.fnFlagHasFP SM.fnFlagArm64) False
  checkScenario2a SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 forceEnterFn)
  checkScenario2a SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 forceEnterFn)
  checkScenario2a SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI forceEnterFn)
  checkScenario2a SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 forceEnterFn)
  checkScenario2b SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 closureEnvFn)
  checkScenario2b SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 closureEnvFn)
  checkScenario2b SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI closureEnvFn)
  checkScenario2b SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 closureEnvFn)
  checkScenario3 SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 deferFn) 0
  (_, w3Flags, w3Frame, _, w3Sites) <- decodeSingleUnit SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 deferFn)
  case w3Sites of
    [(_, sFl, _, _, _, gcRm, ptrRm, gcCnt, ptrCnt, _)] ->
      if w3Flags
        /= SM.fnFlagHasFP
        || w3Frame
        <= 0
        || andInt sFl SM.siteFlagTransient
        /= 0
        || andInt sFl SM.siteFlagHasPtr
        == 0
        || popcnt16 gcRm
        + gcCnt
        /= 1
        || popcnt16 ptrRm
        + ptrCnt
        /= 1
        then panic "stackmap scenario 3 Win64 non-deferred normal frame mismatch"
        else ioReturn ()
    _ -> panic "stackmap scenario 3 Win64 expected 1 call site"
  checkScenario3 SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI deferFn) (orInt SM.fnFlagHasFP SM.fnFlagArm64)
  checkScenario3 SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 deferFn) (orInt SM.fnFlagHasFP SM.fnFlagArm64)
  checkScenario4 SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 allocaDemotedFn)
  checkScenario4 SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 allocaDemotedFn)
  checkScenario4 SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI allocaDemotedFn)
  checkScenario4 SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 allocaDemotedFn)
  (_, w5Flags, w5Frame, w5Saved, w5Sites) <- decodeSingleUnit SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 win64ProbeFn)
  if w5Flags /= SM.fnFlagHasFP || w5Frame < 4160 || andInt w5Saved (shiftLInt 1 5) /= 0 || L.length w5Sites /= 2
    then panic "stackmap scenario 5 Win64 ___chkstk_ms exclusion or frame header mismatch"
    else ioReturn ()
  -- Scenario 6: Arm64 X27 (bit 8) & high base_slot_word (256 > 255) overflow encoding round-trip.
  let s6Desc1 = SM.CallSiteDesc 4096 0x0100 True True False 0x0100 0 [16] [] SM.emptyAllocaRange
      s6Desc2 = SM.CallSiteDesc 4096 0x0001 True True False 0x0001 0 [2048, 2056] [] SM.emptyAllocaRange
      s6Fn = SM.FunctionStackMap "sm_arm64_ov_edge" 32 False True True 4096 0x0101 [SM.CallSiteRecord 12 s6Desc1, SM.CallSiteRecord 24 s6Desc2]
      s6Sec = SM.addFunctionStackMap s6Fn SM.emptyStackMapSection
  (_, _, _, _, s6Sites) <- decodeSingleUnit SM.smAbiDarwinArm64 s6Sec
  case s6Sites of
    [(12, fl1, 4096, 0x0101, _, 0x0100, 0, 1, 0, 2), (24, fl2, 4096, 0x0101, _, 0x0001, 0, 2, 0, 257)] ->
      if fl1 /= SM.siteFlagOverflow || fl2 /= SM.siteFlagOverflow
        then panic "stackmap scenario 6 Arm64 X27 / base_slot_word>255 overflow flags mismatch"
        else ioReturn ()
    _ -> panic "stackmap scenario 6 Arm64 X27 / base_slot_word>255 round-trip mismatch"
  -- Scenario 7: Large legal LAlloca (1 MiB = 131,072 slots = 4,096 bitmap words) +
  -- sortUniqueSlots O(1)-stack stress + >65535-word fail-closed rejection.
  let largeAllocaFn =
        LowFunction
          "sm_alloca_1mib"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LAlloca 1 1048576 16,
                LStore LGc (LReg 0) (LReg 1) 0,
                LCall [(2, LGc)] (LSymbol "hostCall") [(LPtr, LReg 1), (LGc, LReg 0)]
              ]
              (LRet [LReg 2])
          ]
      checkScenario7 abi sm = do
        (_, _, fnFrame, _, sites) <- decodeSingleUnit abi sm
        case sites of
          [(_, sFl, _, _, _, _, _, _, ptrCnt, _)] ->
            if fnFrame < 1048576 || andInt sFl SM.siteFlagHasPtr == 0 || ptrCnt < 131072
              then panic "stackmap scenario 7 1 MiB LAlloca ptr bitmap count mismatch"
              else ioReturn ()
          _ -> panic "stackmap scenario 7 expected 1 call site"
      buildAscSlots n i acc =
        seq
          i
          ( seq
              acc
              (if i < 0 then acc else buildAscSlots n (i - 1) ((i * 8) : acc))
          )
      asc131k = buildAscSlots 131072 131071 []
      desc131k = L.reverse asc131k
      sortedAsc = SM.sortUniqueSlots asc131k
      sortedDesc = SM.sortUniqueSlots (L.append [64, 0, 64] desc131k)
      tooBigAllocaFn =
        LowFunction
          "sm_alloca_16mib"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LAlloca 1 16777216 16,
                LStore LGc (LReg 0) (LReg 1) 0,
                LCall [(2, LGc)] (LSymbol "hostCall") [(LPtr, LReg 1)]
              ]
              (LRet [LReg 2])
          ]
  if L.length sortedAsc /= 131072 || L.length sortedDesc /= 131072
    then panic "stackmap scenario 7 sortUniqueSlots 131k length mismatch"
    else ioReturn ()
  checkScenario7 SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 largeAllocaFn)
  checkScenario7 SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 largeAllocaFn)
  checkScenario7 SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI largeAllocaFn)
  checkScenario7 SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 largeAllocaFn)
  tooBigEnc <- SM.encodeStackMapSection SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 tooBigAllocaFn)
  case tooBigEnc of
    Left _ -> ioReturn ()
    Right _ -> panic "stackmap scenario 7 16 MiB alloca (>65535 bitmap words) must fail closed"
  -- Scenario 8: LGc/LPtr <-> LF64 direct and 2-hop via LI64 must fail closed on all 4 ABIs;
  -- ordinary scalar LF64 -> LI64 (doubleToBits) stays allowed with 0 roots.
  let expectRejectAll4 = expectRejectWith (\_ -> Nothing)
      expectRejectWith types label fn =
        let badX86 cc = case X86Lower.lowerPositioned cc types fn of
              Left _ -> True
              Right _ -> False
            badArm abi = case lowerPositionedFor abi fn of
              Left _ -> True
              Right _ -> False
         in if badX86 X64.ABISysV64 && badX86 X64.ABIWin64 && badArm Frame.DarwinArm64ABI && badArm Frame.LinuxAAPCS64
              then ioReturn ()
              else panic ("stackmap expected fail-closed rejection across all 4 ABIs: " ++ label)
      gcToFpDirectFn =
        LowFunction
          "sm_gc_to_fp_direct"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 1 LF64 (LBitcast LGc) (LReg 0),
                LCall [] (LSymbol "mlf_gc_collect") [],
                LUnary 2 LGc (LBitcast LF64) (LReg 1)
              ]
              (LRet [LReg 2])
          ]
      gcToFpTwoHopFn =
        LowFunction
          "sm_gc_to_fp_twohop"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 1 LI64 (LBitcast LGc) (LReg 0),
                LUnary 2 LF64 (LBitcast LI64) (LReg 1),
                LCall [] (LSymbol "mlf_gc_collect") [],
                LUnary 3 LI64 (LBitcast LF64) (LReg 2),
                LUnary 4 LGc (LBitcast LI64) (LReg 3)
              ]
              (LRet [LReg 4])
          ]
      scalarDoubleToBitsFn =
        LowFunction
          "sm_double_to_bits_ok"
          True
          [(0, LF64)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 1 LI64 (LBitcast LF64) (LReg 0),
                LCall [(2, LGc)] (LSymbol "mlf_box_int64") [(LI64, LReg 1)],
                LCall [(3, LGc)] (LSymbol "hostCombineGc") [(LGc, LReg 2), (LGc, LReg 2)]
              ]
              (LRet [LReg 3])
          ]
      fpParallelSmuggleFn =
        LowFunction
          "sm_fp_parallel_smuggle"
          True
          [(0, LF64)]
          [LGc]
          [ LowBlock 0 [] [LUnary 1 LI64 (LBitcast LF64) (LReg 0)] (LJump (LowEdge 1 [LReg 1])),
            LowBlock 1 [(2, LI64)] [LCall [] (LSymbol "mlf_gc_collect") []] (LJump (LowEdge 2 [LReg 2])),
            LowBlock 2 [(3, LI64)] [LUnary 4 LGc (LBitcast LI64) (LReg 3)] (LRet [LReg 4])
          ]
  expectRejectAll4 "LGc <-> LF64 direct bitcast" gcToFpDirectFn
  expectRejectAll4 "LGc -> LI64 -> LF64 two-hop bitcast" gcToFpTwoHopFn
  expectRejectAll4 "LF64 -> LI64 -> Parallel -> LGc cross-block smuggle" fpParallelSmuggleFn
  (_, _, _, _, s8OkSites) <- decodeSingleUnit SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 scalarDoubleToBitsFn)
  case s8OkSites of
    [(_, 0, _, _, _, 0, 0, 0, 0, _)] -> ioReturn ()
    _ -> panic "stackmap scenario 8 scalar doubleToBits must remain valid with 0 roots"
  -- Scenario 9: a branch does not authorize reinterpreting a scalar,
  -- nor may an unmodified handle escape via an integer return.
  let intBranchCastFn =
        LowFunction
          "sm_int_branch_cast"
          True
          [(0, LI64)]
          [LGc]
          [ LowBlock
              0
              []
              [LCmp 1 LI64 LEq (LReg 0) (LImm 1)]
              (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [LUnary 2 LGc (LBitcast LI64) (LReg 0)] (LRet [LReg 2]),
            LowBlock
              2
              []
              [ LCall [] (LSymbol "mlf_gc_collect") [],
                LCall [(3, LGc)] (LSymbol "mlf_box_int64") [(LI64, LReg 0)]
              ]
              (LRet [LReg 3])
          ]
      gcToIntCrossCallFn =
        LowFunction
          "sm_gc_to_int_cross_call"
          True
          [(0, LGc)]
          [LI64]
          [ LowBlock
              0
              []
              [ LUnary 1 LI64 (LBitcast LGc) (LReg 0),
                LCall [] (LSymbol "mlf_gc_collect") []
              ]
              (LRet [LReg 1])
          ]
      checkStrictlyOnePtr label abi sm = do
        (_, _, _, _, sites) <- decodeSingleUnit abi sm
        case sites of
          (_, sFlags, _, _, _, gcRm, ptrRm, gcCnt, ptrCnt, _) : _ ->
            if andInt sFlags SM.siteFlagHasPtr == 0 || gcRm /= 0 || gcCnt /= 0 || popcnt16 ptrRm + ptrCnt /= 1
              then panic ("stackmap " ++ label ++ " must report exactly 1 read-only LPtr and 0 writable LGc")
              else ioReturn ()
          [] -> panic ("stackmap " ++ label ++ " missing call site")
  expectRejectAll4 "conditional scalar to LGc" intBranchCastFn
  expectRejectAll4 "returning frozen GC bits" gcToIntCrossCallFn
  -- Scenario 10: Unaligned LGc store into LAlloca fails closed across all 4 ABIs
  -- (direct offset +1, unaligned align-1 second alloca, derived +1 pointer),
  -- while ordinary unaligned scalar LI64 store into LAlloca remains allowed.
  let unalignedGcOffFn =
        LowFunction
          "sm_alloca_unaligned_gc_off"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LAlloca 1 16 16,
                LStore LGc (LReg 0) (LReg 1) 1,
                LCall [(2, LGc)] (LSymbol "hostCall") [(LPtr, LReg 1)]
              ]
              (LRet [LReg 2])
          ]
      unalignedGcBaseFn =
        LowFunction
          "sm_alloca_unaligned_gc_base"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LAlloca 1 1 1,
                LAlloca 2 8 1,
                LStore LGc (LReg 0) (LReg 2) 0,
                LCall [(3, LGc)] (LSymbol "hostCall") [(LPtr, LReg 2)]
              ]
              (LRet [LReg 3])
          ]
      unalignedGcDerivedFn =
        LowFunction
          "sm_alloca_unaligned_gc_derived"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LAlloca 1 16 16,
                LBin 2 LPtr LAdd (LReg 1) (LImm 1),
                LStore LGc (LReg 0) (LReg 2) 0,
                LCall [(3, LGc)] (LSymbol "hostCall") [(LPtr, LReg 1)]
              ]
              (LRet [LReg 3])
          ]
      unalignedIntLoadTaintedFn =
        LowFunction
          "sm_alloca_unaligned_tainted_load"
          True
          [(0, LI64)]
          [LGc]
          [ LowBlock
              0
              []
              [ LAlloca 1 16 16,
                LStore LI64 (LReg 0) (LReg 1) 1,
                LLoad 2 LI64 (LReg 1) 1,
                LUnary 3 LGc (LBitcast LI64) (LReg 2),
                LCall [(4, LGc)] (LSymbol "hostCombineGc") [(LGc, LReg 3), (LGc, LReg 3)]
              ]
              (LRet [LReg 4])
          ]
      unalignedScalarOkFn =
        LowFunction
          "sm_alloca_unaligned_scalar_ok"
          True
          [(0, LI64)]
          [LGc]
          [ LowBlock
              0
              []
              [ LAlloca 1 32 16,
                LStore LI64 (LReg 0) (LReg 1) 1,
                LCall [(2, LGc)] (LSymbol "hostCall") [(LPtr, LReg 1)]
              ]
              (LRet [LReg 2])
          ]
  expectRejectAll4 "unaligned LGc store +1 into LAlloca" unalignedGcOffFn
  expectRejectAll4 "unaligned align-1 LAlloca LGc store" unalignedGcBaseFn
  expectRejectAll4 "derived +1 LAlloca LGc store" unalignedGcDerivedFn
  expectRejectAll4 "unaligned pointer-tainted LI64 load from LAlloca" unalignedIntLoadTaintedFn
  (_, _, _, _, s10OkSites) <- decodeSingleUnit SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 unalignedScalarOkFn)
  if L.length s10OkSites /= 1
    then panic "stackmap scenario 10 unaligned scalar LAlloca store must remain allowed"
    else ioReturn ()
  -- Scenario 11: Conditional LPtr -> LGc with safepoint BEFORE branch must keep
  -- LPtr strictly read-only (never rewrite an arbitrary MlfEnv* on the false branch).
  let condPtrCastFn =
        LowFunction
          "sm_cond_ptr_cast"
          True
          [(0, LPtr), (1, LI1)]
          [LGc]
          [ LowBlock
              0
              []
              [LCall [] (LSymbol "mlf_gc_collect") []]
              (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [LUnary 2 LGc (LBitcast LPtr) (LReg 0)] (LRet [LReg 2]),
            LowBlock 2 [] [] (LRet [LImm 1])
          ]
  checkStrictlyOnePtr "scenario 11 SysV64" SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 condPtrCastFn)
  checkStrictlyOnePtr "scenario 11 Win64" SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 condPtrCastFn)
  checkStrictlyOnePtr "scenario 11 DarwinArm64" SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI condPtrCastFn)
  checkStrictlyOnePtr "scenario 11 LinuxAAPCS64" SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 condPtrCastFn)
  -- Scenario 11b: reversing SSA numbering cannot hide a stack address.
  let unaliasedAllocaCastFn =
        LowFunction
          "sm_unaliased_alloca_cast"
          True
          []
          [LGc]
          [ LowBlock
              0
              []
              [ LAlloca 5 16 16,
                LUnary 2 LGc (LBitcast LPtr) (LReg 5),
                LCall [] (LSymbol "mlf_gc_collect") []
              ]
              (LRet [LReg 2])
          ]
  expectRejectAll4 "unaliased stack address as LGc" unaliasedAllocaCastFn
  -- Scenario 12: Single-call diamond where a sibling block defines an LGc whose
  -- linear interval spans the call block -> exact CFG liveness must report 0 roots
  -- at the call site (never an uninitialized sibling-branch LGc slot/reg).
  let siblingIntervalFn =
        LowFunction
          "sm_sibling_single_call"
          True
          [(0, LI1), (1, LPtr)]
          [LGc]
          [ LowBlock 0 [] [] (LBranch (LReg 0) (LowEdge 2 []) (LowEdge 1 [])),
            LowBlock 2 [] [LLoad 2 LGc (LReg 1) 0] (LJump (LowEdge 3 [])),
            LowBlock 1 [] [LCall [] (LSymbol "mlf_gc_collect") []] (LRet [LImm 1]),
            LowBlock 3 [] [] (LRet [LReg 2])
          ]
      checkZeroRoots label abi sm = do
        (_, _, _, _, sites) <- decodeSingleUnit abi sm
        case sites of
          [(_, sFl, _, _, _, 0, 0, 0, 0, _)] ->
            if andInt sFl SM.siteFlagHasPtr /= 0
              then panic ("stackmap " ++ label ++ " unexpected SITE_HAS_PTR at 0-root site")
              else ioReturn ()
          _ -> panic ("stackmap " ++ label ++ " must report 0 roots at sibling single-call site")
  checkZeroRoots "scenario 12 SysV64" SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 siblingIntervalFn)
  checkZeroRoots "scenario 12 Win64" SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 siblingIntervalFn)
  checkZeroRoots "scenario 12 DarwinArm64" SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI siblingIntervalFn)
  checkZeroRoots "scenario 12 LinuxAAPCS64" SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 siblingIntervalFn)
  -- Scenario 13: 11 parallel LGc -> LI64 values threaded across two Parallel block-param
  -- edges with mlf_gc_collect() in the middle block (forces register + stack spills on all
  -- 4 ABIs); every single LI64 carrier must be reported as read-only LPtr (0 writable LGc).
  let parallelElevenFn =
        let ks = indices 0 11
            params = L.map (\i -> (i, LGc)) ks
            castToInt i = LUnary (11 + i) LI64 (LBitcast LGc) (LReg i)
            b1Params = L.map (\i -> (30 + i, LI64)) ks
            b2Params = L.map (\i -> (50 + i, LI64)) ks
            castBack i = LUnary (70 + i) LGc (LBitcast LI64) (LReg (50 + i))
            combine i = LCall [(89 + i, LGc)] (LSymbol "hostCombineGc") [(LGc, LReg (88 + i)), (LGc, LReg (70 + i))]
            b2Body =
              L.concat
                [ L.map castBack ks,
                  [LCall [(90, LGc)] (LSymbol "hostCombineGc") [(LGc, LReg 70), (LGc, LReg 71)]],
                  L.map combine (indices 2 11)
                ]
         in LowFunction
              "sm_parallel_11_li64_roots"
              True
              params
              [LGc]
              [ LowBlock 0 [] (L.map castToInt ks) (LJump (LowEdge 1 (L.map (\i -> LReg (11 + i)) ks))),
                LowBlock 1 b1Params [LCall [] (LSymbol "mlf_gc_collect") []] (LJump (LowEdge 2 (L.map (\i -> LReg (30 + i)) ks))),
                LowBlock 2 b2Params b2Body (LRet [LReg 99])
              ]
      checkScenario13 label abi sm = do
        (_, _, _, _, sites) <- decodeSingleUnit abi sm
        case sites of
          (_, sFlags, _, _, _, gcRm, ptrRm, gcCnt, ptrCnt, _) : _ ->
            if andInt sFlags SM.siteFlagHasPtr == 0 || gcRm /= 0 || gcCnt /= 0 || popcnt16 ptrRm + ptrCnt /= 11 || ptrCnt < 1
              then panic ("stackmap " ++ label ++ " must report all 11 parallel LI64 carriers as read-only LPtr (with >= 1 spill)")
              else ioReturn ()
          [] -> panic ("stackmap " ++ label ++ " missing call site")
  checkScenario13 "scenario 13 SysV64" SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 parallelElevenFn)
  checkScenario13 "scenario 13 Win64" SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 parallelElevenFn)
  checkScenario13 "scenario 13 DarwinArm64" SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI parallelElevenFn)
  checkScenario13 "scenario 13 LinuxAAPCS64" SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 parallelElevenFn)
  -- Scenario 13b: When %0:LGc -> %1:LI64 escapes via a same-epoch LowEdge into %2:LI64
  -- and BOTH %0 and %2 remain live across mlf_gc_collect(), BOTH must be read-only LPtr
  -- (0 writable LGc) so GC can never relocate %0 while %2 holds a frozen bitwise copy.
  let parallelEscapedAliasFn =
        LowFunction
          "sm_parallel_escaped_alias"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock 0 [] [LUnary 1 LI64 (LBitcast LGc) (LReg 0)] (LJump (LowEdge 1 [LReg 1])),
            LowBlock
              1
              [(2, LI64)]
              [ LCall [] (LSymbol "mlf_gc_collect") [],
                LUnary 3 LGc (LBitcast LI64) (LReg 2),
                LCall [(4, LGc)] (LSymbol "hostCombineGc") [(LGc, LReg 0), (LGc, LReg 3)]
              ]
              (LRet [LReg 4])
          ]
      checkScenario13b label abi sm = do
        (_, _, _, _, sites) <- decodeSingleUnit abi sm
        case sites of
          (_, sFl, _, _, _, gcRm, ptrRm, gcCnt, ptrCnt, _) : _ ->
            if andInt sFl SM.siteFlagHasPtr == 0 || gcRm /= 0 || gcCnt /= 0 || popcnt16 ptrRm + ptrCnt /= 2
              then panic ("stackmap " ++ label ++ " must report two read-only roots and no writable LGc")
              else ioReturn ()
          [] -> panic ("stackmap " ++ label ++ " missing call site")
  checkScenario13b "scenario 13b SysV64" SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 parallelEscapedAliasFn)
  checkScenario13b "scenario 13b Win64" SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 parallelEscapedAliasFn)
  checkScenario13b "scenario 13b DarwinArm64" SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI parallelEscapedAliasFn)
  checkScenario13b "scenario 13b LinuxAAPCS64" SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 parallelEscapedAliasFn)
  -- Scenario 14: Unaliased LGc -> LI64 (s >= d, e.g. %5:LGc -> %1:LI64) must pin BOTH
  -- source %5 and integer copy %1 as read-only LPtr (gc=0, ptr=2 across all 4 ABIs).
  let unaliasedGcToIntFn =
        LowFunction
          "sm_unaliased_gc_to_int"
          True
          [(5, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 1 LI64 (LBitcast LGc) (LReg 5),
                LCall [] (LSymbol "mlf_gc_collect") [],
                LUnary 2 LGc (LBitcast LI64) (LReg 1),
                LCall [(3, LGc)] (LSymbol "hostCombineGc") [(LGc, LReg 5), (LGc, LReg 2)]
              ]
              (LRet [LReg 3])
          ]
  checkScenario13b "scenario 14 SysV64" SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 unaliasedGcToIntFn)
  checkScenario13b "scenario 14 Win64" SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 unaliasedGcToIntFn)
  checkScenario13b "scenario 14 DarwinArm64" SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI unaliasedGcToIntFn)
  checkScenario13b "scenario 14 LinuxAAPCS64" SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 unaliasedGcToIntFn)
  -- Scenario 15: Out-of-order block layout [entry, B1, B2, B3] with CFG entry -> B2 -> B1 -> B3.
  -- B2 defines %1 = bitcast(LGc->LI64, %0) at epoch 3, then B1 (epoch 2) forwards %1 via LowEdge
  -- to B3; explicit markIntEscape guarantees no epoch collision (gc=0, ptr=2 across all 4 ABIs).
  let outOfOrderEpochFn =
        LowFunction
          "sm_out_of_order_epoch"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock 0 [] [] (LJump (LowEdge 2 [])),
            LowBlock 1 [] [] (LJump (LowEdge 3 [LReg 1])),
            LowBlock 2 [] [LUnary 1 LI64 (LBitcast LGc) (LReg 0)] (LJump (LowEdge 1 [])),
            LowBlock
              3
              [(2, LI64)]
              [ LCall [] (LSymbol "mlf_gc_collect") [],
                LUnary 3 LGc (LBitcast LI64) (LReg 2),
                LCall [(4, LGc)] (LSymbol "hostCombineGc") [(LGc, LReg 0), (LGc, LReg 3)]
              ]
              (LRet [LReg 4])
          ]
  checkScenario13b "scenario 15 SysV64" SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 outOfOrderEpochFn)
  checkScenario13b "scenario 15 Win64" SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 outOfOrderEpochFn)
  checkScenario13b "scenario 15 DarwinArm64" SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI outOfOrderEpochFn)
  checkScenario13b "scenario 15 LinuxAAPCS64" SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 outOfOrderEpochFn)
  -- Scenario 16: Self-recursive LTail (lowered to Parallel + loop jump by Select.hs) threading
  -- LGc -> LI64 back into entry LI64 formal across an LCall safepoint; BOTH formal %0 and
  -- source %1 must be reported as read-only LPtr (gc=0, ptr=2 across all 4 ABIs).
  let selfTailLi64 use =
        LowFunction
          "sm_self_tail_li64_root"
          True
          [(0, LI64), (1, LGc), (2, LI1)]
          [LGc]
          [ LowBlock
              0
              []
              [ LCall [] (LSymbol "mlf_gc_collect") [],
                LUnary 3 LI64 (LBitcast LGc) (LReg 1)
              ]
              (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] use (LRet [LReg 5]),
            LowBlock
              2
              []
              []
              (LTail (LSymbol "sm_self_tail_li64_root") [(LI64, LReg 3), (LGc, LReg 1), (LI1, LImm 1)])
          ]
      -- The initial argument can be any integer. A comparison is safe,
      -- but the backedge cannot authorize reboxing the entry argument.
      selfTailLi64Fn = selfTailLi64 [LCmp 4 LI64 LEq (LReg 0) (LReg 3), LSelect 5 LGc (LReg 4) (LReg 1) (LImm 6)]
  checkScenario13b "scenario 16 SysV64" SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 selfTailLi64Fn)
  checkScenario13b "scenario 16 Win64" SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 selfTailLi64Fn)
  checkScenario13b "scenario 16 DarwinArm64" SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI selfTailLi64Fn)
  checkScenario13b "scenario 16 LinuxAAPCS64" SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 selfTailLi64Fn)

  -- Scenario 17: a same-type bitcast can be a real copy, just like LCopy.
  -- The aliased source and the independent integer must both stay read-only.
  let collect = LCall [] (LSymbol "mlf_gc_collect") []
      copiedBits =
        LowFunction
          "sm_copied_bits"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 5 LI64 (LBitcast LGc) (LReg 0),
                LUnary 1 LI64 (LBitcast LI64) (LReg 5),
                collect,
                LUnary 2 LGc (LBitcast LI64) (LReg 1),
                LCall [(3, LGc)] (LSymbol "hostCombineGc") [(LGc, LReg 0), (LGc, LReg 2)]
              ]
              (LRet [LReg 3])
          ]
  checkScenario13b "scenario 17 SysV64" SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 copiedBits)
  checkScenario13b "scenario 17 Win64" SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 copiedBits)
  checkScenario13b "scenario 17 DarwinArm64" SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI copiedBits)
  checkScenario13b "scenario 17 LinuxAAPCS64" SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 copiedBits)
  -- Scenario 18: identities preserve the bits in either direction, including
  -- the value result of a checked arithmetic operation. Verify LowIR first.
  let rejectVerified fn@(LowFunction name _ _ _ _) = case NativeVerify.verifyLowWithPolicy True NativeRuntime.runtimeSignature fn of
        Left err -> panic ("invalid stackmap fixture " ++ err)
        Right () -> expectRejectAll4 name fn
      identityBridge op =
        LowFunction
          "sm_identity_bridge"
          True
          [(0, LPtr)]
          [LF64]
          [LowBlock 0 [] [LUnary 1 LI64 (LBitcast LPtr) (LReg 0), op, LUnary 3 LF64 (LBitcast LI64) (LReg 2), collect] (LRet [LReg 3])]
      checkedBridge =
        LowFunction
          "sm_checked_bridge"
          True
          [(0, LF64)]
          [LGc]
          [ LowBlock
              0
              []
              [ LUnary 1 LI64 (LBitcast LF64) (LReg 0),
                collect,
                LOverflow 2 3 LAdd (LReg 1) (LImm 0),
                LUnary 4 LGc (LBitcast LI64) (LReg 2)
              ]
              (LRet [LReg 4])
          ]
  rejectVerified (identityBridge (LBin 2 LI64 LMul (LImm 1) (LReg 1)))
  rejectVerified (identityBridge (LBin 2 LI64 LLShr (LReg 1) (LImm 0)))
  rejectVerified (identityBridge (LBin 2 LI64 LAnd (LReg 1) (LReg 1)))
  rejectVerified checkedBridge
  -- Scenario 19: neither checked arithmetic nor saving and reloading the
  -- address can turn a misaligned stack address into a proven-aligned one.
  let badStackBase ops =
        LowFunction
          "sm_bad_stack_base"
          True
          [(0, LPtr)]
          []
          [LowBlock 0 [] (LAlloca 1 32 16 : L.append ops [LStore LPtr (LReg 0) (LReg 5) 0, collect]) (LRet [])]
  rejectVerified (badStackBase [LUnary 2 LI64 (LBitcast LPtr) (LReg 1), LOverflow 3 4 LAdd (LReg 2) (LImm 1), LUnary 5 LPtr (LBitcast LI64) (LReg 3)])
  rejectVerified (badStackBase [LBin 2 LPtr LAdd (LReg 1) (LImm 1), LStore LPtr (LReg 2) (LReg 1) 16, LLoad 5 LPtr (LReg 1) 16])
  -- Neither copies nor edges prove that an arbitrary integer is a handle.
  let forkEnd = [LUnary 5 LGc (LBitcast LI64) (LReg 3), collect, LUnary 6 LF64 (LBitcast LI64) (LReg 4)]
      forkEdge =
        LowFunction
          "sm_fork_edge"
          True
          [(0, LI64)]
          [LF64]
          [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 0, LReg 0])),
            LowBlock 1 [(3, LI64), (4, LI64)] forkEnd (LRet [LReg 6])
          ]
      forkCopy =
        LowFunction
          "sm_fork_copy"
          True
          [(9, LI64)]
          [LF64]
          [LowBlock 0 [] (LCopy 3 LI64 (LReg 9) : LCopy 4 LI64 (LReg 9) : forkEnd) (LRet [LReg 6])]
      forkSelf =
        LowFunction
          "sm_fork_self"
          True
          [(3, LI64), (4, LI64), (7, LI1), (9, LI64)]
          [LF64]
          [ LowBlock 0 [] [] (LBranch (LReg 7) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] forkEnd (LRet [LReg 6]),
            LowBlock 2 [] [] (LTail (LSymbol "sm_fork_self") [(LI64, LReg 9), (LI64, LReg 9), (LI1, LImm 1), (LI64, LReg 9)])
          ]
      selectScalar =
        LowFunction
          "sm_select_scalar"
          True
          [(0, LGc), (1, LI64), (2, LI1)]
          [LF64]
          [LowBlock 0 [] [LUnary 3 LI64 (LBitcast LGc) (LReg 0), LSelect 4 LI64 (LReg 2) (LReg 3) (LReg 1), collect, LUnary 5 LF64 (LBitcast LI64) (LReg 1)] (LRet [LReg 5])]
      checkedKinds fn@(LowFunction name _ params results _) offsets =
        let sig sym = if eqString name sym then Just (NativeRuntime.Signature (L.map L.snd params) results) else NativeRuntime.runtimeSignature sym
         in case NativeVerify.verifyLowWithPolicy True sig fn of
              Left err -> panic ("invalid stackmap fixture " ++ err)
              Right () -> SM.rootKindsOf fn offsets
      rejectFlow fn@(LowFunction name _ _ _ _) offsets = case checkedKinds fn offsets of
        Left _ -> expectRejectAll4 name fn
        Right _ -> panic ("stackmap missed stack or integer flow " ++ name)
      acceptAll fn = do
        _ <- decodeSingleUnit SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 fn)
        _ <- decodeSingleUnit SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 fn)
        _ <- decodeSingleUnit SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI fn)
        _ <- decodeSingleUnit SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 fn)
        ioReturn ()
  rejectFlow (selfTailLi64 [LUnary 5 LGc (LBitcast LI64) (LReg 0)]) IM.empty
  rejectFlow forkEdge IM.empty
  rejectFlow forkCopy IM.empty
  rejectFlow forkSelf IM.empty
  case checkedKinds selectScalar IM.empty of
    Right (SM.RootKinds _ ps ss) -> if IS.member 4 ps && IS.member 1 ss then acceptAll selectScalar else panic "select contaminated scalar input"
    Left err -> panic err
  -- Stack contents are distinct from stack addresses. Test the same word,
  -- a disjoint word, a derived address, and a possibly aliasing read.
  let offsets = IM.singleton 1 32
      area = LAlloca 1 32 16
      saveBits = [area, LUnary 2 LI64 (LBitcast LGc) (LReg 0), LStore LI64 (LReg 2) (LReg 1) 0]
      toDouble = LUnary 4 LF64 (LBitcast LI64) (LReg 3)
      memoryFn name ops = LowFunction name True [(0, LGc), (7, LI64)] [LF64] [LowBlock 0 [] (L.append ops [collect, toDouble]) (LRet [LReg 4])]
      sameWord = LLoad 3 LI64 (LReg 1) 0
      reloadBits = memoryFn "sm_reload_bits" (L.append saveBits [sameWord])
      reloadAlias = memoryFn "sm_reload_alias" (L.append saveBits [LBin 5 LPtr LAdd (LReg 1) (LImm 8), LLoad 3 LI64 (LReg 5) (0 - 8)])
      reloadUnknown = memoryFn "sm_reload_unknown" (L.append saveBits [LBin 5 LPtr LAdd (LReg 1) (LReg 7), LLoad 3 LI64 (LReg 5) 0])
      reloadMisaligned =
        LowFunction
          "sm_reload_misaligned"
          True
          [(0, LGc)]
          []
          [LowBlock 0 [] (L.append saveBits [sameWord, collect, LStore LI64 (LReg 3) (LReg 1) 9]) (LRet [])]
      scalarStore = LStore LI64 (LReg 7) (LReg 1) 8
      scalarLoad = LLoad 3 LI64 (LReg 1) 8
      disjoint = memoryFn "sm_disjoint_word" [area, LStore LGc (LReg 0) (LReg 1) 0, scalarStore, scalarLoad]
      pureScalar = memoryFn "sm_scalar_word" [area, scalarStore, scalarLoad]
      privateSlot = memoryFn "sm_private_slot" [area, LStore LPtr (LReg 1) (LReg 1) 16, sameWord]
      escaped = LowFunction "sm_escaped_stack" True [(9, LPtr)] [LF64] [LowBlock 0 [] [area, LStore LPtr (LReg 1) (LReg 1) 16, LCall [] (LReg 9) [(LPtr, LReg 1)], sameWord, collect, toDouble] (LRet [LReg 4])]
      throughTwo = memoryFn "sm_second_word" (L.append saveBits [LLoad 5 LI64 (LReg 1) 0, LStore LI64 (LReg 5) (LReg 1) 8, scalarLoad])
      directPtr = memoryFn "sm_reload_gc" [area, LStore LGc (LReg 0) (LReg 1) 0, sameWord]
      checkScalar fn = case checkedKinds fn offsets of
        Left err -> panic err
        Right (SM.RootKinds _ _ ss) -> if IS.member 3 ss then acceptAll fn else panic "unrelated scalar stack slot marked as root"
  rejectFlow reloadBits offsets
  rejectFlow reloadAlias offsets
  rejectFlow reloadUnknown offsets
  rejectFlow reloadMisaligned offsets
  rejectFlow throughTwo offsets
  rejectFlow directPtr offsets
  rejectFlow escaped offsets
  checkScalar privateSlot
  checkScalar disjoint
  checkScalar pureScalar
  -- Only a removed, identical backedge may preserve writable env precision.
  let recurEnv extra val =
        LowFunction
          "sm_recur_env"
          True
          [(0, LPtr), (1, LI1)]
          [LGc]
          [ LowBlock 0 [] (L.append [LUnary 2 LGc (LBitcast LPtr) (LReg 0), collect] extra) (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [] (LRet [LReg 2]),
            LowBlock 2 [] [] (LTail (LSymbol "sm_recur_env") [(LPtr, val), (LI1, LImm 1)])
          ]
      env = recurEnv [] (LReg 0)
      checkEnv fn = case checkedKinds fn IM.empty of
        Right (SM.RootKinds _ ptr _) -> if IS.member 0 ptr then ioReturn () else panic "changed recursive env must remain read-only"
        Left err -> panic err
  case checkedKinds env IM.empty of
    Right (SM.RootKinds gc _ _) -> if IS.member 0 gc then ioReturn () else panic "same recursive env lost precision"
    Left err -> panic err
  checkScenario2b SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 env)
  checkScenario2b SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 env)
  checkScenario2b SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI env)
  checkScenario2b SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 env)
  checkEnv (recurEnv [] (LSymbol "otherEnv"))
  rejectFlow (recurEnv [] (LImm 0)) IM.empty
  case checkedKinds (recurEnv [LAlloca 8 32 16] (LReg 0)) (IM.singleton 8 32) of
    Right (SM.RootKinds _ ptr _) -> if IS.member 0 ptr then ioReturn () else panic "real tail call lost pointer use"
    Left err -> panic err
  -- Scenario 21: full-width arithmetic may hide the only live copy. Keep
  -- all eleven independent carriers live at the first call, including
  -- spills, without classifying the shared integer zero as a root.
  let carrierFn count op =
        let ids = indices 0 count
            bitcast i = LUnary (11 + i) LI64 (LBitcast LGc) (LReg i)
            before i = op (30 + i) (LReg (11 + i)) False
            after i = op (50 + i) (LReg (30 + i)) True
            back i = LUnary (70 + i) LGc (LBitcast LI64) (LReg (50 + i))
            sink = if count == 1 then [] else [LCall [] (LSymbol "hostCarriers") (L.map (\i -> (LGc, LReg (70 + i))) ids)]
            body = L.concat [L.map bitcast ids, [LCopy 22 LI64 (LImm 0)], L.map before ids, [collect], L.map after ids, L.map back ids, sink]
            fn = LowFunction "sm_arithmetic_carriers" True (L.map (\i -> (i, LGc)) ids) [LGc] [LowBlock 0 [] body (LRet [LReg 70])]
            signature sym = if eqString sym "hostCarriers" then Just (NativeRuntime.Signature (L.map (\_ -> LGc) ids) []) else NativeRuntime.runtimeSignature sym
         in case NativeVerify.verifyLowWithPolicy True signature fn of
              Left err -> panic ("invalid arithmetic fixture " ++ err)
              Right () -> fn
      addZero d x _ = LBin d LI64 LAdd x (LReg 22)
      shiftAddr d x undo = LBin d LI64 (if undo then LSub else LAdd) x (LImm 8)
      checked d x _ = LOverflow d (d + 100) LAdd x (LReg 22)
      single = carrierFn 1 addZero
      eleven = carrierFn 11 addZero
      checkedAdd = carrierFn 1 checked
      firstRoots abi sm = do
        (_, _, _, _, sites) <- decodeSingleUnit abi sm
        case sites of
          (_, flags, _, _, _, gr, pr, gs, ps, _) : _ ->
            let n = popcnt16 pr + ps
             in if gr /= 0 || gs /= 0 || (n > 0 && andInt flags SM.siteFlagHasPtr == 0) || (n == 11 && ps == 0)
                  then panic "invalid arithmetic root kind or no spill"
                  else ioReturn n
          _ -> panic "missing carrier safepoint"
      checkCarriers abi lower = do
        x <- firstRoots abi (lower single)
        y <- firstRoots abi (lower eleven)
        z <- firstRoots abi (lower checkedAdd)
        if x == 1 && y == 11 && z == 1
          then ioReturn ()
          else panic ("stackmap arithmetic ABI " ++ showInt abi ++ " expected 1/11/1 roots, got " ++ showInt x ++ "/" ++ showInt y ++ "/" ++ showInt z)
      isolated =
        LowFunction
          "sm_escaped_a_private_b"
          True
          [(0, LPtr), (7, LI64)]
          [LF64]
          [LowBlock 0 [] [area, LCall [] (LReg 0) [(LPtr, LReg 1)], LAlloca 8 16 16, LStore LI64 (LReg 7) (LReg 8) 8, LLoad 3 LI64 (LReg 8) 8, collect, toDouble] (LRet [LReg 4])]
  case checkedKinds isolated (IM.insert 8 64 offsets) of
    Right (SM.RootKinds _ _ ss) -> if IS.member 3 ss then acceptAll isolated else panic "private B marked as a pointer"
    Left err -> panic ("private B rejected after A escaped " ++ err)
  -- A 16-byte packed WHNF already has its LGc handle at base + 8.
  expectRejectAll4 "LGc + 8 can reach the next old-gen slot" (carrierFn 1 shiftAddr)
  -- The OBJ visitor can reject even an in-object cursor (base + 9).
  -- Only the displaced LPtr survives the collection in this round trip.
  let displaced k =
        LowFunction
          "sm_displaced_gc_ptr"
          True
          [(0, LGc), (5, LI64)]
          [LGc]
          [LowBlock 0 [] [LUnary 1 LPtr (LBitcast LGc) (LReg 0), LBin 2 LPtr LAdd (LReg 1) k, collect, LBin 3 LPtr LSub (LReg 2) k, LUnary 4 LGc (LBitcast LPtr) (LReg 3)] (LRet [LReg 4])]
      -- This case exercises only live-through, with no later cast to LGc.
      acrossEdge =
        LowFunction
          "sm_gc_cursor_edge"
          True
          [(0, LGc)]
          [LPtr]
          [ LowBlock 0 [] [LBin 2 LPtr LSub (LReg 0) (LImm 1)] (LJump (LowEdge 1 [LReg 2])),
            LowBlock 1 [(1, LPtr)] [collect] (LRet [LReg 1])
          ]
      -- Here the conversion precedes the call, so the cast alone must fail.
      earlyCast =
        LowFunction
          "sm_displaced_gc_cast"
          True
          [(8, LGc)]
          [LGc]
          [LowBlock 0 [] [LUnary 3 LPtr (LBitcast LGc) (LReg 8), LBin 2 LPtr LAdd (LReg 3) (LImm 8), LUnary 1 LGc (LBitcast LPtr) (LReg 2), collect] (LRet [LReg 1])]
      -- A live base protects its own cursor, as in mlf.curry.env.step.
      -- A different live object at the same safepoint is insufficient.
      keepBase base =
        LowFunction
          "sm_gc_cursor_owner"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [LowBlock 0 [] [LBin 2 LPtr LAdd (LReg 0) (LImm 8), collect, LStore LI64 (LImm 0) (LReg 2) 0] (LRet [LReg base])]
      rawCursor =
        LowFunction
          "sm_raw_cursor"
          True
          [(0, LGc)]
          [LPtr]
          [LowBlock 0 [] [LLoad 1 LPtr (LReg 0) 0, LBin 2 LPtr LAdd (LReg 1) (LImm 1), collect] (LRet [LReg 2])]
      onePtr fn@(LowFunction name _ _ _ _) = case checkedKinds fn IM.empty of
        Left err -> panic err
        Right _ -> do
          checkStrictlyOnePtr name SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 fn)
          checkStrictlyOnePtr name SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 fn)
          checkStrictlyOnePtr name SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI fn)
          checkStrictlyOnePtr name SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 fn)
  rejectVerified (displaced (LImm 1))
  rejectVerified (displaced (LReg 5))
  rejectVerified acrossEdge
  rejectVerified earlyCast
  rejectFlow (keepBase 1) IM.empty
  case checkedKinds (keepBase 0) IM.empty of
    Left err -> panic err
    Right _ -> acceptAll (keepBase 0)
  onePtr (displaced (LImm 0))
  rejectVerified rawCursor
  checkCarriers SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64)
  checkCarriers SM.smAbiWin64 (lowerOneX86 X64.ABIWin64)
  checkCarriers SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI)
  checkCarriers SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64)
  -- Scalar projections and a genuine tag injection must not create roots.
  -- A raw full-width path to a floating register must still be rejected.
  let tagFn op k =
        LowFunction
          "sm_scalar_projection"
          True
          [(0, LGc)]
          [LI64]
          [LowBlock 0 [] [LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin 2 LI64 op (LReg 1) (LImm k), collect] (LRet [LReg 2])]
      rebox payload =
        LowFunction
          "sm_smallint_roundtrip"
          True
          [(0, LGc)]
          [LGc]
          [LowBlock 0 [] [LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin 2 LI64 LAShr (LReg 1) (LImm 1), collect, LBin 3 LI64 LShl (LReg 2) (LImm 1), LBin payload LI64 LOr (LReg 3) (LImm 1), LUnary 5 LGc (LBitcast LI64) (LReg payload)] (LRet [LReg 5])]
      scalarBits =
        LowFunction
          "sm_scalar_bits"
          True
          [(0, LF64), (1, LI64)]
          [LF64]
          [LowBlock 0 [] [LUnary 2 LI64 (LBitcast LF64) (LReg 0), LBin 3 LI64 LXor (LReg 2) (LReg 1), collect, LBin 4 LI64 LXor (LReg 3) (LReg 1), LUnary 5 LF64 (LBitcast LI64) (LReg 4)] (LRet [LReg 5])]
      scalarCheck fn@(LowFunction name _ _ _ _) = case checkedKinds fn IM.empty of
        Left err -> panic err
        Right _ -> do
          checkZeroRoots name SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 fn)
          checkZeroRoots name SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 fn)
          checkZeroRoots name SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI fn)
          checkZeroRoots name SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 fn)
      escapedAlias = LowFunction "sm_derived_escape" True [(0, LPtr)] [LF64] [LowBlock 0 [] [area, LBin 5 LPtr LAdd (LReg 1) (LImm 8), LCall [] (LReg 0) [(LPtr, LReg 5)], sameWord, collect, toDouble] (LRet [LReg 4])]
      xorBridge =
        LowFunction
          "sm_xor_bridge"
          True
          [(0, LPtr), (1, LI64)]
          [LF64]
          [LowBlock 0 [] [LUnary 2 LI64 (LBitcast LPtr) (LReg 0), LBin 3 LI64 LXor (LReg 2) (LReg 1), collect, LBin 4 LI64 LXor (LReg 3) (LReg 1), LUnary 5 LF64 (LBitcast LI64) (LReg 4)] (LRet [LReg 5])]
  scalarCheck (tagFn LAnd 1)
  scalarCheck (tagFn LAnd 63)
  rejectFlow (tagFn LAnd 64) IM.empty
  rejectFlow (tagFn LAnd 0xFFFFFFFF) IM.empty
  rejectVerified (tagFn LAShr 1)
  -- Unguarded unboxing is opaque, with or without selector aliasing.
  rejectVerified (rebox 4)
  rejectVerified (rebox 6)
  scalarCheck scalarBits
  rejectFlow escapedAlias offsets
  rejectFlow xorBridge IM.empty
  rejectVerified (identityBridge (LUnary 2 LI64 LByteSwap (LReg 1)))
  -- A word made opaque to the conservative heap visitor cannot by
  -- itself keep an object alive, even if a later inverse restores it.
  let scramble d x _ = LBin d LI64 LXor x (LImm 0x1000000000000000)
      reverseBytes d x _ = LUnary d LI64 LByteSwap x
      removeLowBit d x undo = LBin d LI64 (if undo then LShl else LAShr) x (LImm 1)
      restoredFP =
        LowFunction
          "sm_restore_fp"
          True
          [(0, LGc)]
          [LF64]
          [LowBlock 0 [] [LUnary 1 LI64 (LBitcast LGc) (LReg 0), removeLowBit 2 (LReg 1) False, removeLowBit 3 (LReg 2) True, LUnary 4 LF64 (LBitcast LI64) (LReg 3), collect] (LRet [LReg 4])]
      lateCast =
        LowFunction
          "sm_late_pointer_cast"
          True
          [(0, LGc)]
          [LPtr]
          [LowBlock 0 [] [LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin 2 LI64 LAdd (LReg 1) (LImm 65536), collect, LUnary 3 LPtr (LBitcast LI64) (LReg 2)] (LRet [LReg 3])]
  rejectVerified restoredFP
  rejectVerified lateCast
  rejectVerified (carrierFn 1 scramble)
  rejectVerified (carrierFn 1 reverseBytes)
  rejectVerified (carrierFn 1 removeLowBit)
  -- Scenario 22: a representation change cannot make an offset safe.
  let mixed (i, j, k) =
        LowFunction
          "sm_mixed_gc_cursor"
          True
          [(0, LGc)]
          [LGc]
          [LowBlock 0 [] [LUnary i LI64 (LBitcast LGc) (LReg 0), LBin j LI64 LAdd (LReg i) (LImm 1), LUnary k LPtr (LBitcast LI64) (LReg j), collect, LUnary 4 LI64 (LBitcast LPtr) (LReg k), LBin 5 LI64 LSub (LReg 4) (LImm 1), LUnary 6 LGc (LBitcast LI64) (LReg 5)] (LRet [LReg 6])]
      identityPtr = LowFunction "sm_id_ptr" False [(0, LPtr)] [LPtr] [LowBlock 0 [] [] (LRet [LReg 0])]
      throughCall =
        LowFunction
          "sm_gc_cursor_call"
          True
          [(0, LGc)]
          [LGc]
          [LowBlock 0 [] [LBin 1 LPtr LAdd (LReg 0) (LImm 1), LCall [(2, LPtr)] (LSymbol "sm_id_ptr") [(LPtr, LReg 1)], collect, LBin 3 LPtr LSub (LReg 2) (LImm 1), LUnary 4 LGc (LBitcast LPtr) (LReg 3)] (LRet [LReg 4])]
      verifyCursor fn = case NativeVerify.verifyLowWithPolicy True (\s -> if eqString s "sm_id_ptr" then Just (NativeRuntime.Signature [LPtr] [LPtr]) else NativeRuntime.runtimeSignature s) fn of
        Left err -> panic ("invalid cursor fixture " ++ err)
        Right () -> fn
      withTag k ops =
        let prefix = [LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin 2 LI64 LAnd (LReg 1) (LImm 7), collect, LBin 3 LI64 LShl (LReg 2) (LImm 1), LBin 6 LI64 LOr (LReg 3) (LImm 1)]
            body = L.concat [prefix, ops, [LUnary 5 LGc (LBitcast LI64) (LReg k)]]
         in LowFunction "sm_copied_smallint" True [(0, LGc), (10, LI1)] [LGc] [LowBlock 0 [] body (LRet [LReg 5])]
      copiedTag k = withTag k [LCopy k LI64 (LReg 6)]
      cursorSlot ty =
        let bits = if sameType ty LPtr then [LUnary 3 LPtr (LBitcast LI64) (LReg 2)] else []
            value = if sameType ty LPtr then LReg 3 else LReg 2
            body = L.concat [[LAlloca 8 16 16, LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin 2 LI64 LAdd (LReg 1) (LImm 1)], bits, [LStore ty value (LReg 8) 8, collect, LLoad 4 LPtr (LReg 8) 8]]
         in LowFunction "sm_slot_cursor" True [(0, LGc)] [LPtr] [LowBlock 0 [] body (LRet [LReg 4])]
      asPtr = LBin 2 LPtr LAdd (LReg 0) (LImm 1)
      -- No return can carry the argument here. An unknown callee may
      -- still collect, save the cursor or forward it to another function.
      indirect = LowFunction "sm_indirect_cursor" True [(0, LGc), (1, LPtr)] [LGc] [LowBlock 0 [] [asPtr, LCall [] (LReg 1) [(LPtr, LReg 2)]] (LRet [LReg 0])]
      indirectTail = LowFunction "sm_cursor_tail" True [(0, LGc), (1, LPtr)] [] [LowBlock 0 [] [asPtr] (LTail (LReg 1) [(LPtr, LReg 2)])]
      copyBytes = LCall [(3, LPtr)] (LSymbol "memcpy") [(LPtr, LReg 2), (LPtr, LReg 1), (LI64, LImm 1)]
      viaMemcpy after =
        LowFunction "sm_cursor_memcpy" True [(0, LGc), (1, LPtr), (4, LGc)] [LGc] [LowBlock 0 [] (asPtr : copyBytes : after) (LRet [LReg 0])]
      badSite =
        LowFunction "sm_cursor_site" True [(0, LGc), (1, LPtr)] [] [LowBlock 0 [] [asPtr, collect, LLoad 5 LI8 (LReg 0) 0, copyBytes] (LRet [])]
      copiedBits = LUnary 4 LI64 (LBitcast LI64) (LReg 6)
      -- A live owner cannot keep the pointer alive in an arbitrary
      -- callee after it returns, and a reserved spelling proves nothing.
      idWithOwner = LowFunction "sm_id_owner" True [(0, LGc)] [LGc] [LowBlock 0 [] [asPtr, LCall [(3, LPtr)] (LSymbol "sm_id_ptr") [(LPtr, LReg 2)]] (LRet [LReg 0])]
      namedLikeThunk = LowFunction "mlf.force.enter" False [(0, LGc), (1, LI64), (2, LPtr)] [LGc] [LowBlock 0 [] [LUnary 4 LPtr (LBitcast LGc) (LReg 0), LBin 3 LPtr LAdd (LReg 4) (LImm 8), LCall [(5, LGc)] (LReg 2) [(LPtr, LReg 3), (LGc, LImm 0)]] (LRet [LReg 0])]
      intArg tailCall =
        let arg = [(LI64, LReg 4)]
            prefix = [LUnary 7 LI64 (LBitcast LGc) (LReg 0), LBin 6 LI64 LAdd (LReg 7) (LReg 3), LCopy 4 LI64 (LReg 6)]
            end = if tailCall then LowBlock 0 [] prefix (LTail (LReg 1) arg) else LowBlock 0 [] (L.append prefix [LCall [] (LReg 1) arg]) (LRet [])
         in LowFunction "sm_integer_argument" True [(0, LGc), (1, LPtr), (3, LI64)] [] [end]
      mixedEdge =
        LowFunction
          "sm_mixed_edge"
          True
          [(0, LGc), (1, LI1), (2, LPtr)]
          [LI64]
          [ LowBlock 0 [] [LBin 8 LPtr LAdd (LReg 0) (LImm 1), LSelect 7 LPtr (LReg 1) (LReg 2) (LReg 8), LUnary 6 LI64 (LBitcast LPtr) (LReg 7)] (LJump (LowEdge 1 [LReg 6])),
            LowBlock 1 [(3, LI64)] [collect] (LRet [LReg 3])
          ]
  seq (verifyCursor identityPtr) (expectRejectAll4 "cursor passed to identity" (verifyCursor throughCall))
  expectRejectAll4 "identity with live owner" (verifyCursor idWithOwner)
  rejectVerified namedLikeThunk
  rejectVerified (intArg False)
  rejectVerified (intArg True)
  rejectVerified mixedEdge
  rejectVerified (mixed (1, 2, 3))
  rejectVerified (mixed (9, 8, 7))
  rejectVerified (cursorSlot LI64)
  rejectVerified (cursorSlot LPtr)
  rejectVerified indirect
  rejectVerified indirectTail
  rejectVerified badSite
  rejectVerified (viaMemcpy [LLoad 5 LI8 (LReg 3) 0])
  rejectVerified (viaMemcpy [])
  let voidCopy = LCall [] (LSymbol "memcpy") [(LPtr, LReg 2), (LPtr, LReg 1), (LI64, LImm 1)]
  expectRejectAll4 "memcpy with missing C result" (LowFunction "sm_void_memcpy" True [(0, LGc), (1, LPtr)] [LGc] [LowBlock 0 [] [asPtr, voidCopy] (LRet [LReg 0])])
  scalarCheck (copiedTag 4)
  scalarCheck (copiedTag 7)
  scalarCheck (withTag 4 [copiedBits])
  scalarCheck (withTag 4 [LCopy 7 LI64 (LImm 3), LSelect 4 LI64 (LReg 10) (LReg 6) (LReg 7)])
  scalarCheck (withTag 4 [LCopy 7 LI64 (LImm 3), LBin 4 LI64 LOr (LReg 7) (LReg 3)])
  scalarCheck (withTag 4 [LBin 7 LI64 LOr (LReg 3) (LImm 5), LBin 4 LI64 LAnd (LReg 7) (LReg 6)])
  rejectVerified (withTag 4 [LSelect 4 LI64 (LReg 10) (LReg 6) (LReg 3)])
  -- Native.Specialize tests both tags before computing x + (y - 1).
  -- Testing only one operand is insufficient. The last unchanged
  -- return also exercises both selectors' Call-to-Tail conversion.
  let fastAdd op =
        LowFunction
          "sm_fast_add"
          True
          [(0, LGc), (1, LGc)]
          [LGc]
          [ LowBlock 0 [] [collect, LUnary 2 LI64 (LBitcast LGc) (LReg 0), LUnary 3 LI64 (LBitcast LGc) (LReg 1), LBin 4 LI64 op (LReg 2) (LReg 3), LBin 5 LI64 LAnd (LReg 4) (LImm 1), LCmp 6 LI64 LNe (LReg 5) (LImm 0)] (LBranch (LReg 6) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [LBin 7 LI64 LSub (LReg 3) (LImm 1), LOverflow 8 9 LAdd (LReg 2) (LReg 7), LUnary 10 LGc (LBitcast LI64) (LReg 8)] (LBranch (LReg 9) (LowEdge 2 []) (LowEdge 3 [])),
            LowBlock 2 [] [LCall [(11, LGc)] (LSymbol "mlf_add_int") [(LGc, LReg 0), (LGc, LReg 1)]] (LRet [LReg 11]),
            LowBlock 3 [] [collect] (LRet [LReg 10])
          ]
      joinTag other =
        LowFunction
          "sm_join_tag"
          True
          [(0, LGc), (1, LI1)]
          [LGc]
          [ LowBlock 0 [] [LCopy 2 LGc (LImm 3)] (LBranch (LReg 1) (LowEdge 1 [LReg 2]) (LowEdge 1 [other])),
            LowBlock 1 [(3, LGc)] [LUnary 4 LI64 (LBitcast LGc) (LReg 3), LOverflow 5 6 LAdd (LReg 4) (LImm 8), LUnary 7 LGc (LBitcast LI64) (LReg 5), collect] (LRet [LReg 7])
          ]
  acceptAll (fastAdd LAnd)
  rejectVerified (fastAdd LOr)
  acceptAll (joinTag (LImm 5))
  rejectVerified (joinTag (LReg 0))
  -- Scenario 23: a factory import vector may escape without making
  -- subsequent heap stores unaligned. A stored stack cursor, on the
  -- other hand, retains its original residue even after a reload.
  let factory =
        LowFunction
          "sm_factory_call"
          True
          [(0, LGc)]
          [LGc]
          [LowBlock 0 [] [LAlloca 1 16 8, LStore LGc (LReg 0) (LReg 1) 0, LCall [(2, LGc)] (LSymbol "sm_crate_init") [(LPtr, LReg 1)], LStore LGc (LReg 0) (LReg 2) 8] (LRet [LReg 2])]
      localCursor before after =
        let saved = [area, LStore LPtr (LReg 1) (LReg 1) 16]
            use = [LLoad 2 LPtr (LReg 1) 16, LStore LGc (LReg 0) (LReg 2) 0]
         in LowFunction "sm_local_cursor" True [(0, LGc)] [LGc] [LowBlock 0 [] (L.concat [saved, before, use, after]) (LRet [LReg 0])]
      -- Publishing B also exposes a cursor stored in B before the call.
      nestedCursor destination =
        let body = [area, LAlloca 8 32 16, LStore LPtr (LReg 1) destination 16, LCall [] (LReg 9) [(LPtr, LReg 8)], LLoad 2 LPtr (LReg 1) 16, LStore LGc (LReg 0) (LReg 2) 0]
         in LowFunction "sm_nested_cursor" True [(0, LGc), (9, LPtr), (10, LPtr)] [LGc] [LowBlock 0 [] body (LRet [LReg 0])]
      -- Unknown callees can return A + 1 or write it to A + 16.
      -- Both forms must lose A's alignment, even via a word carrier.
      cursor ty reload =
        let args = [(LPtr, LReg 1)]
            call rs = LCall rs (LReg 9) args
            fetch = case reload of
              Nothing -> [call [(2, ty)]]
              Just base -> [call [], LLoad 2 ty base 16]
            use = case ty of
              LPtr -> [LStore LGc (LReg 0) (LReg 2) 0]
              _ -> [LUnary 3 LPtr (LBitcast LI64) (LReg 2), LStore LGc (LReg 0) (LReg 3) 0]
         in LowFunction "sm_unknown_cursor" True [(0, LGc), (9, LPtr), (10, LPtr)] [LGc] [LowBlock 0 [] (area : L.append fetch use) (LRet [LReg 0])]
      exportBits k =
        LowFunction
          "sm_export_bits"
          False
          [(0, LGc)]
          [LI64]
          [LowBlock 0 [] [LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin 2 LI64 LAdd (LReg 1) (LImm k)] (LRet [LReg 2])]
      importBits ty k =
        LowFunction
          "sm_import_bits"
          True
          [(0, LGc)]
          [ty]
          [LowBlock 0 [] [LCall [(1, LI64)] (LSymbol "sm_export_bits") [(LGc, LReg 0)], collect, LBin 2 LI64 LSub (LReg 1) (LImm k), LUnary 3 ty (LBitcast LI64) (LReg 2)] (LRet [LReg 3])]
      -- A worker may return (7, p). Summing its results exports p + 7.
      sumBits =
        LowFunction
          "sm_sum_bits"
          True
          [(0, LGc), (1, LI64)]
          [LI64]
          [LowBlock 0 [] [LCall [(2, LI64), (3, LGc)] (LSymbol "sm_pair") [(LGc, LReg 0), (LI64, LReg 1)], LUnary 4 LI64 (LBitcast LGc) (LReg 3), LBin 5 LI64 LAdd (LReg 2) (LReg 4)] (LRet [LReg 5])]
      fixtureSig sym =
        if eqString sym "sm_crate_init"
          then Just (NativeRuntime.Signature [LPtr] [LGc])
          else
            if eqString sym "sm_export_bits"
              then Just (NativeRuntime.Signature [LGc] [LI64])
              else
                if eqString sym "sm_pair"
                  then Just (NativeRuntime.Signature [LGc, LI64] [LI64, LGc])
                  else NativeRuntime.runtimeSignature sym
      verified fn = case NativeVerify.verifyLowWithPolicy True fixtureSig fn of
        Left err -> panic ("invalid stackmap fixture " ++ err)
        Right () -> fn
      unbox = [LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin 2 LI64 LAShr (LReg 1) (LImm 1), collect, LBin 3 LI64 LShl (LReg 2) (LImm 1)]
      reloadPointer ty =
        let body = L.append unbox [LAlloca 8 16 16, LStore LI64 (LReg 3) (LReg 8) 8, LLoad 4 ty (LReg 8) 8]
         in LowFunction "sm_reconstructed_slot" True [(0, LGc)] [ty] [LowBlock 0 [] body (LRet [LReg 4])]
      -- Only a genuinely scalar use may consume the odd box. Address
      -- uses matter even when selection coalesces the cast with its input.
      restoreOdd (payload, boxed) use =
        let prefix = [LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin payload LI64 LOr (LReg 1) (LImm 1), LUnary boxed LGc (LBitcast LI64) (LReg payload), collect]
            (body, result) = use (LReg boxed)
         in LowFunction "sm_restore_odd" True [(0, LGc)] [LGc] [LowBlock 0 [] (L.append prefix body) (LRet [result])]
      untag x = ([LUnary 3 LI64 (LBitcast LGc) x, LBin 4 LI64 LSub (LReg 3) (LImm 1), LUnary 5 LGc (LBitcast LI64) (LReg 4)], LReg 5)
      loadAt x = ([LLoad 7 LGc x (0 - 1)], LReg 7)
      storeAt x = ([LStore LGc (LReg 0) x (0 - 1)], LReg 0)
      displace x = ([LBin 7 LPtr LSub x (LImm 1), LLoad 5 LGc (LReg 7) 0], LReg 5)
      rejectBases pair = do
        rejectVerified (restoreOdd pair untag)
        rejectVerified (restoreOdd pair loadAt)
        rejectVerified (restoreOdd pair storeAt)
        rejectVerified (restoreOdd pair displace)
      sendTag other =
        let body = [LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin 2 LI64 LAnd (LReg 1) (LImm 7), collect, LBin 3 LI64 LShl (LReg 2) (LImm 1), LBin 6 LI64 LOr (LReg 3) (LImm 1)]
            first = LowEdge 1 [LReg 6]
            term = case other of
              Nothing -> LJump first
              Just x -> LBranch (LReg 7) first (LowEdge 1 [x])
         in LowFunction "sm_edge_tag" True [(0, LGc), (7, LI1)] [LGc] [LowBlock 0 [] body term, LowBlock 1 [(4, LI64)] [LUnary 5 LGc (LBitcast LI64) (LReg 4)] (LRet [LReg 5])]
      -- Fast paths consume a reboxed word after a call. Even deltas
      -- preserve an odd tag on the taken edge. Subtracting one can
      -- recover the original address, even behind that same guard.
      guardedBox (payload, boxed) k extra =
        LowFunction
          "sm_guarded_box"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock 0 [] [LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin payload LI64 LOr (LReg 1) (LImm 1), LUnary boxed LGc (LBitcast LI64) (LReg payload), collect, LUnary 3 LI64 (LBitcast LGc) (LReg boxed), LBin 7 LI64 LAnd (LReg 3) (LImm 1), LCmp 8 LI64 LNe (LReg 7) (LImm 0)] (LBranch (LReg 8) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [LOverflow 4 9 LSub (LReg 3) (LImm k), LUnary 5 LGc (LBitcast LI64) (LReg 4)] (LRet [LReg 5]),
            LowBlock 2 [] extra (LRet [LImm 1])
          ]
      dual sym = if eqString sym "sm_pair" then Just [LI64, LGc] else Nothing
      -- The callee can return the integer argument plus seven. Check
      -- both sides of the boundary independently as well as together.
      rawBits = LUnary 1 LI64 (LBitcast LGc) (LReg 0)
      -- The valid index crosses a call before scaling. Neither a bound
      -- alone nor a tag test after the call proves that it was scalar.
      checkedIndex op before failure =
        let bits = [rawBits, LBin 2 LI64 LAShr (LReg 1) (LImm 1)]
            test = [LUnary 3 LI1 (LTrunc LI64) (LReg 1), LCmp 4 LI64 LULt (LReg 2) (LImm 32), LBin 5 LI1 op (LReg 3) (LReg 4)]
            use = [collect, LBin 6 LI64 LShl (LReg 2) (LImm 3), LBin 7 LPtr LAdd (LReg 9) (LReg 6), LLoad 8 LGc (LReg 7) 0]
         in LowFunction
              "sm_checked_index"
              True
              [(0, LGc), (9, LPtr)]
              [LGc]
              [ LowBlock 0 [] (L.concat [bits, before, test]) (LBranch (LReg 5) (LowEdge 1 []) (LowEdge 2 [])),
                LowBlock 1 [] use (LRet [LReg 8]),
                LowBlock 2 [] failure LTrap
              ]
      -- Both operands must pass their tag test before checking the
      -- shift count. A second path into the range check voids the proof.
      checkedShift op bypass =
        let check = [rawBits, LUnary 3 LI64 (LBitcast LGc) (LReg 2), LBin 4 LI64 op (LReg 1) (LReg 3), LBin 5 LI64 LAnd (LReg 4) (LImm 1), LCmp 6 LI64 LNe (LReg 5) (LImm 0)]
            shift = [LBin 8 LI64 LAShr (LReg 1) (LImm 1), LBin 9 LI64 LAShr (LReg 3) (LImm 1), LBin 10 LI64 LShl (LReg 8) (LReg 9), LOverflow 11 12 LAdd (LReg 10) (LReg 10), LBin 13 LI64 LOr (LReg 11) (LImm 1), LUnary 14 LGc (LBitcast LI64) (LReg 13)]
            fail = LowEdge 3 []
         in LowFunction
              "sm_checked_shift"
              True
              [(0, LGc), (2, LGc)]
              [LGc]
              [ LowBlock 0 [] check (LBranch (LReg 6) (LowEdge 1 []) (if bypass then LowEdge 1 [] else fail)),
                LowBlock 2 [] shift (LBranch (LReg 12) fail (LowEdge 4 [LReg 14])),
                LowBlock 1 [] [LCmp 7 LI64 LULt (LReg 3) (LImm 129)] (LBranch (LReg 7) (LowEdge 2 []) fail),
                LowBlock 3 [] [] (LJump (LowEdge 4 [LReg 0])),
                LowBlock 4 [(15, LGc)] [collect, LUnary 17 LI64 (LBitcast LGc) (LReg 15), LBin 18 LI64 LAnd (LReg 17) (LImm 15), LCmp 19 LI64 LEq (LReg 18) (LImm 8)] (LBranch (LReg 19) (LowEdge 5 []) (LowEdge 6 [])),
                LowBlock 5 [] [LLoad 16 LGc (LReg 15) 0] (LRet [LReg 16]),
                LowBlock 6 [] [] (LRet [LReg 15])
              ]
      pairArgs b = [(LGc, LReg 0), (LI64, b)]
      sendBits tailCall ops arg =
        let args = pairArgs arg
            body = rawBits : ops
            block = if tailCall then LowBlock 0 [] body (LTail (LReg 9) args) else LowBlock 0 [] (L.append body [LCall [] (LReg 9) args, collect]) (LRet [])
         in LowFunction "sm_send_bits" True [(0, LGc), (9, LPtr)] [] [block]
      receiveBits b use =
        let invoke = LCall [(2, LI64), (8, LGc)] (LSymbol "sm_pair") (pairArgs b)
            (body, result) = use (LReg 3)
            prefix = [rawBits, invoke, collect, LUnary 3 LPtr (LBitcast LI64) (LReg 2)]
         in LowFunction "sm_receive_bits" True [(0, LGc)] [LGc] [LowBlock 0 [] (L.append prefix body) (LRet [result])]
      subtractSeven x = ([LBin 4 LPtr LSub x (LImm 7), LUnary 5 LGc (LBitcast LPtr) (LReg 4)], LReg 5)
      -- Splitting an unaligned memory operand into address arithmetic
      -- and a zero-offset access must not change the decision.
      loadSplit x = ([LBin 4 LPtr LSub x (LImm 7), LLoad 5 LGc (LReg 4) 0], LReg 5)
      storeSplit x = ([LBin 4 LPtr LAdd x (LImm (0 - 7)), LStore LGc (LReg 0) (LReg 4) 0], LReg 0)
      offsetRead delta off =
        let call = LCall [(1, LI64)] (LReg 9) [(LGc, LReg 0)]
            body = [call, collect, LBin 2 LI64 LSub (LReg 1) (LImm delta), LUnary 3 LPtr (LBitcast LI64) (LReg 2), LLoad 4 LGc (LReg 3) off]
         in LowFunction "sm_offset_read" True [(0, LGc), (9, LPtr)] [LGc] [LowBlock 0 [] body (LRet [LReg 4])]
      loadBack x = ([LLoad 5 LGc x (0 - 7)], LReg 5)
      storeBack x = ([LStore LGc (LReg 0) x (0 - 7)], LReg 0)
      rejectReceive arg use = expectRejectWith dual "opaque integer address" (verified (receiveBits arg use))
      -- The write to out + 16 can carry A + 1. Joining out with the
      -- private B must preserve that possibility in either representation.
      mergedOut viaEdge =
        let prefix = [area, LAlloca 8 32 16, LCall [] (LReg 9) [(LPtr, LReg 1), (LPtr, LReg 10)]]
            use = [LLoad 2 LPtr (LReg 3) 16, LStore LGc (LReg 0) (LReg 2) 0]
            done = LRet [LReg 0]
            branch = LBranch (LReg 7) (LowEdge 1 [LReg 8]) (LowEdge 1 [LReg 10])
            choose = LSelect 3 LPtr (LReg 7) (LReg 10) (LReg 8)
            body = if viaEdge then [LowBlock 0 [] prefix branch, LowBlock 1 [(3, LPtr)] use done] else [LowBlock 0 [] (L.append prefix (choose : use)) done]
         in LowFunction "sm_merged_out" True [(0, LGc), (7, LI1), (9, LPtr), (10, LPtr)] [LGc] body
  acceptAll (verified factory)
  -- No call means no MSM1 entry. Check the local reload at classification.
  case checkedKinds (localCursor [] []) offsets of
    Left err -> panic ("aligned local cursor rejected " ++ err)
    Right _ -> ioReturn ()
  rejectVerified (cursor LPtr Nothing)
  rejectVerified (cursor LI64 Nothing)
  rejectVerified (cursor LPtr (Just (LReg 1)))
  rejectVerified (cursor LI64 (Just (LReg 1)))
  rejectVerified (cursor LPtr (Just (LReg 10)))
  rejectVerified (cursor LI64 (Just (LReg 10)))
  rejectVerified (guardedBox (6, 2) 2 [])
  rejectVerified (guardedBox (2, 6) 2 [])
  rejectVerified (guardedBox (6, 2) 1 [])
  rejectVerified (guardedBox (2, 6) 1 [])
  -- The same payload also has a separate pointer use across the call.
  rejectVerified (guardedBox (2, 6) 2 [LUnary 10 LPtr (LBitcast LI64) (LReg 2), LLoad 11 LI8 (LReg 10) 0])
  rejectVerified (reloadPointer LGc)
  rejectVerified (reloadPointer LPtr)
  rejectBases (6, 2)
  rejectBases (2, 6)
  acceptAll (verified (checkedIndex LAnd [] [collect]))
  rejectVerified (checkedIndex LOr [] [])
  rejectVerified (checkedIndex LAnd [collect] [])
  rejectVerified (checkedIndex LAnd [] [collect, LBin 10 LPtr LAdd (LReg 9) (LReg 2), LLoad 11 LGc (LReg 10) 0])
  acceptAll (verified (checkedShift LAnd False))
  rejectVerified (checkedShift LOr False)
  rejectVerified (checkedShift LAnd True)
  rejectVerified (sendBits False [] (LReg 1))
  rejectVerified (sendBits True [] (LReg 1))
  acceptAll (verified (sendBits False [LBin 2 LI64 LAnd (LReg 1) (LImm 1)] (LReg 2)))
  rejectVerified (sendBits False [LBin 2 LI64 LAShr (LReg 1) (LImm 1)] (LReg 2))
  rejectVerified (sendBits False [LBin 2 LI64 LOr (LReg 1) (LImm 1)] (LReg 2))
  rejectReceive (LReg 1) subtractSeven
  rejectReceive (LReg 1) loadBack
  rejectReceive (LImm 0) subtractSeven
  rejectReceive (LImm 0) loadBack
  rejectReceive (LImm 0) storeBack
  rejectReceive (LImm 0) loadSplit
  rejectReceive (LImm 0) storeSplit
  rejectVerified (offsetRead 7 0)
  rejectVerified (offsetRead 8 0)
  rejectVerified (offsetRead 0 (0 - 8))
  rejectVerified (mergedOut True)
  rejectVerified (mergedOut False)
  acceptAll (verified (localCursor [] [collect]))
  acceptAll (verified (localCursor [collect] []))
  rejectVerified (nestedCursor (LReg 8))
  rejectVerified (nestedCursor (LReg 10))
  rejectVerified (exportBits 1)
  rejectVerified (exportBits 7)
  expectRejectWith dual "sum of private results" (verified sumBits)
  expectRejectAll4 "pointer from a returned integer" (verified (importBits LPtr 7))
  expectRejectAll4 "reconstruction from a returned integer" (verified (importBits LGc 1))
  scalarCheck (sendTag Nothing)
  scalarCheck (sendTag (Just (LImm 5)))
  rejectVerified (sendTag (Just (LReg 3)))
  -- Scenario 24. Re-encoding a handle before the guard invalidates
  -- both the bounds-check proof and the two-input shift proof.
  let encoded = [LUnary 20 LI64 (LBitcast LGc) (LReg 0), LBin 1 LI64 LOr (LReg 20) (LImm 1)]
      restore = [collect, LBin 6 LI64 LShl (LReg 2) (LImm 1), LUnary 7 LGc (LBitcast LI64) (LReg 6)]
      badIndex =
        let test = [LBin 2 LI64 LAShr (LReg 1) (LImm 1), LUnary 3 LI1 (LTrunc LI64) (LReg 1), LCmp 4 LI64 LULt (LReg 2) (LReg 9), LBin 5 LI1 LAnd (LReg 3) (LReg 4)]
         in LowFunction
              "sm_encoded_index"
              True
              [(0, LGc), (9, LI64)]
              [LGc]
              [ LowBlock 0 [] (L.append encoded test) (LBranch (LReg 5) (LowEdge 1 []) (LowEdge 2 [])),
                LowBlock 1 [] restore (LRet [LReg 7]),
                LowBlock 2 [] [] LTrap
              ]
      both first =
        L.append first [LUnary 3 LI64 (LBitcast LGc) (LReg 2), LBin 4 LI64 LAnd (LReg 1) (LReg 3), LBin 5 LI64 LAnd (LReg 4) (LImm 1), LCmp 6 LI64 LNe (LReg 5) (LImm 0)]
      badShift =
        LowFunction
          "sm_encoded_shift"
          True
          [(0, LGc), (2, LGc)]
          [LGc]
          [ LowBlock 0 [] (both encoded) (LBranch (LReg 6) (LowEdge 1 []) (LowEdge 3 [])),
            LowBlock 1 [] [LCmp 7 LI64 LULt (LReg 3) (LImm 129)] (LBranch (LReg 7) (LowEdge 2 []) (LowEdge 3 [])),
            LowBlock 2 [] [LBin 8 LI64 LAShr (LReg 1) (LImm 1), LBin 9 LI64 LAShr (LReg 3) (LImm 1), collect, LBin 10 LI64 LShl (LReg 8) (LReg 9), LUnary 11 LGc (LBitcast LI64) (LReg 10)] (LRet [LReg 11]),
            LowBlock 3 [] [] (LRet [LReg 0])
          ]
      evenArg tailCall =
        let ops = [LBin 7 LI64 LSub (LReg 3) (LImm 1)]
            args = [(LI64, LReg 7)]
            pass = if tailCall then LowBlock 1 [] ops (LTail (LReg 9) args) else LowBlock 1 [] (L.append ops [LCall [] (LReg 9) args]) (LRet [])
         in LowFunction
              "sm_guarded_even"
              True
              [(0, LGc), (2, LGc), (9, LPtr)]
              []
              [ LowBlock 0 [] (collect : both [rawBits]) (LBranch (LReg 6) (LowEdge 1 []) (LowEdge 2 [])),
                pass,
                LowBlock 2 [] [] (LRet [])
              ]
      privDual =
        LowFunction
          "sm_priv_dual"
          True
          [(0, LGc)]
          [LI64]
          [LowBlock 0 [] (L.append encoded [LCall [(2, LI64)] (LSymbol "call_priv_dual") (pairArgs (LReg 1)), collect]) (LRet [LReg 2])]
      -- Verify the producer and the consumer separately. A scalar worker
      -- may add six. Its caller may neither pass frozen bits nor turn the
      -- result into an address, even after retesting bit zero.
      addSix = LowFunction "sm_add_six" False [(0, LI64)] [LI64] [LowBlock 0 [] [LBin 1 LI64 LAdd (LReg 0) (LImm 6)] (LRet [LReg 1])]
      splitSeven first =
        let test = [LCall [(2, LI64)] (LSymbol "sm_add_six") [(LI64, LReg 1)], collect, LBin 3 LI64 LAnd (LReg 2) (LImm 1), LCmp 4 LI64 LNe (LReg 3) (LImm 0)]
         in LowFunction
              "sm_split_seven"
              True
              [(0, LGc)]
              [LGc]
              [ LowBlock 0 [] (L.append first test) (LBranch (LReg 4) (LowEdge 1 []) (LowEdge 2 [])),
                LowBlock 1 [] [LBin 5 LI64 LSub (LReg 2) (LImm 7), LUnary 6 LPtr (LBitcast LI64) (LReg 5), LLoad 7 LGc (LReg 6) 0] (LRet [LReg 7]),
                LowBlock 2 [] [] (LRet [LImm 1])
              ]
      wordWorker = LowFunction "sm_word_worker" False [(0, LPtr)] [LI64] [LowBlock 0 [] [LBin 1 LPtr LAdd (LReg 0) (LImm 8), LUnary 2 LI64 (LBitcast LPtr) (LReg 1)] (LRet [LReg 2])]
      stackOut external =
        let publish =
              if external
                then [LCall [] (LSymbol "writeOut") [(LPtr, LReg 1), (LPtr, LReg 9)]]
                else [LBin 2 LPtr LAdd (LReg 1) (LImm 1), LUnary 3 LGc (LBitcast LPtr) (LReg 2), LStore LGc (LReg 3) (LReg 9) 0]
            reload = [LLoad 4 LGc (LReg 9) 0, LUnary 5 LPtr (LBitcast LGc) (LReg 4), LStore LGc (LReg 0) (LReg 5) 0, collect, LLoad 6 LGc (LReg 5) 0]
         in LowFunction "sm_stack_out" True [(0, LGc), (9, LPtr)] [LGc] [LowBlock 0 [] (area : L.append publish reload) (LRet [LReg 6])]
      -- Ordinary functions do not acquire a privileged ABI by spelling.
      fakeRows = LowFunction "mlf.construct.strides.1" False [(0, LI64)] [LGc] [LowBlock 0 [] [LUnary 1 LGc (LBitcast LI64) (LReg 0)] (LRet [LReg 1])]
      fakeBump =
        LowFunction
          "mlf.bump.32"
          False
          []
          [LPtr]
          [LowBlock 0 [] [LCopy 0 LPtr (LSymbol "mlf_nursery_fast"), LLoad 1 LPtr (LReg 0) 0, LBin 2 LPtr LAdd (LReg 1) (LImm 32), LStore LPtr (LReg 2) (LReg 0) 0] (LRet [LReg 1])]
      fakeBarrier =
        LowFunction
          "sm_fake_barrier"
          True
          [(0, LPtr), (1, LGc)]
          []
          [LowBlock 0 [] [LBin 2 LPtr LAdd (LReg 0) (LImm 8), LStore LGc (LReg 1) (LReg 2) 0, LCall [] (LSymbol "mlf.wb.slot") [(LPtr, LReg 0), (LPtr, LReg 2), (LGc, LReg 1)]] (LRet [])]
      externalField readField =
        let op = if readField then LLoad 2 LGc (LReg 1) 1 else LStore LGc (LReg 0) (LReg 1) 1
         in LowFunction "sm_external_field" True [(0, LGc), (1, LPtr)] [] [LowBlock 0 [] [op] (LRet [])]
      declared fn =
        let sig sym =
              if eqString sym "call_priv_dual"
                then Just (NativeRuntime.Signature [LGc, LI64] [LI64])
                else
                  if eqString sym "sm_add_six"
                    then Just (NativeRuntime.Signature [LI64] [LI64])
                    else
                      if eqString sym "writeOut"
                        then Just (NativeRuntime.Signature [LPtr, LPtr] [])
                        else
                          if eqString sym "mlf.wb.slot"
                            then Just (NativeRuntime.Signature [LPtr, LPtr, LGc] [])
                            else NativeRuntime.runtimeSignature sym
         in case NativeVerify.verifyLowWithPolicy True sig fn of
              Left err -> panic ("invalid provenance fixture " ++ err)
              Right () -> fn
      rejectDeclared fn@(LowFunction name _ _ _ _) = expectRejectAll4 name (declared fn)
  rejectVerified badIndex
  rejectVerified badShift
  acceptAll (verified (evenArg False))
  acceptAll (verified (evenArg True))
  rejectDeclared privDual
  case checkedKinds (declared addSix) IM.empty of
    Left err -> panic err
    Right _ -> ioReturn ()
  rejectDeclared (splitSeven encoded)
  rejectDeclared (splitSeven [LCopy 1 LI64 (LImm 3)])
  rejectVerified wordWorker
  rejectDeclared (stackOut False)
  rejectDeclared (stackOut True)
  rejectVerified fakeRows
  rejectVerified fakeBump
  rejectDeclared fakeBarrier
  rejectVerified (externalField True)
  rejectVerified (externalField False)
  expectRejectAll4 "direct integer address" (verified (importBits LPtr 0))
  -- An alias first materialized after a call must not poison the clean
  -- pointer carried by that call. The same opaque bits defined before
  -- it cannot remain live, even if only the eventual projection escapes.
  let wordView before =
        let view = LUnary 1 LI64 (LBitcast LPtr) (LReg 0)
            make = if before then [view] else []
            use = if before then [] else [view]
         in LowFunction
              "sm_pointer_epoch"
              True
              [(0, LPtr)]
              [LI1]
              [ LowBlock 0 [] make (LJump (LowEdge 1 [])),
                LowBlock 1 [] [collect] (LJump (LowEdge 2 [])),
                LowBlock 2 [] (L.append use [LCmp 2 LI64 LNe (LReg 1) (LImm 0)]) (LRet [LReg 2])
              ]
      sameHandle =
        LowFunction
          "sm_same_gc_word"
          True
          [(0, LGc)]
          [LGc]
          [LowBlock 0 [] [LUnary 1 LPtr (LBitcast LGc) (LReg 0), LUnary 2 LI64 (LBitcast LPtr) (LReg 1), collect, LUnary 3 LGc (LBitcast LI64) (LReg 2)] (LRet [LReg 3])]
      readBack ty finish =
        let ops = [area, LCall [] (LReg 9) [(LPtr, LReg 1)], sameWord, LCopy 5 LI64 (LReg 3), finish]
         in LowFunction "sm_reload_projection" True [(9, LPtr)] [ty] [LowBlock 0 [] ops (LRet [LReg 6])]
      -- A taken edge can carry the original handle to a shared join.
      -- Its untested sibling cannot supply the same tag proof.
      tagEdge invert =
        let yes = LowEdge 1 [LReg 0]
            no = LowEdge 1 [LImm 3]
            branch = if invert then LBranch (LReg 3) no yes else LBranch (LReg 3) yes no
         in LowFunction
              "sm_handle_edge"
              True
              [(0, LGc)]
              [LI64]
              [ LowBlock 0 [] [rawBits, LBin 2 LI64 LAnd (LReg 1) (LImm 1), LCmp 3 LI64 LNe (LReg 2) (LImm 0)] branch,
                LowBlock 1 [(4, LGc)] [LUnary 5 LI64 (LBitcast LGc) (LReg 4), LBin 6 LI64 LAShr (LReg 5) (LImm 1), collect] (LRet [LReg 6])
              ]
  onePtr (wordView False)
  rejectVerified (wordView True)
  onePtr sameHandle
  acceptAll (verified (readBack LI64 (LBin 6 LI64 LAdd (LReg 5) (LImm 6))))
  rejectVerified (readBack LF64 (LUnary 6 LF64 (LBitcast LI64) (LReg 5)))
  rejectVerified (readBack LGc (LUnary 6 LGc (LBitcast LI64) (LReg 5)))
  acceptAll (verified (tagEdge False))
  rejectVerified (tagEdge True)
  -- A mixed word may be scanned read-only, but only a proven SmallInt
  -- can be joined with an unmodified handle and reboxed as LGc.
  let selected other reboxWord =
        let finish = if reboxWord then LUnary 5 LGc (LBitcast LI64) (LReg 4) else LBin 5 LI64 LAnd (LReg 4) (LImm 1)
         in LowFunction
              "sm_selected_word"
              True
              [(0, LGc), (1, LI64), (2, LI1)]
              [if reboxWord then LGc else LI64]
              [LowBlock 0 [] [LUnary 3 LI64 (LBitcast LGc) (LReg 0), LSelect 4 LI64 (LReg 2) other (LReg 3), collect, finish] (LRet [LReg 5])]
      literalHandle =
        LowFunction
          "sm_selected_handle"
          True
          [(0, LGc), (1, LI1)]
          [LGc]
          [LowBlock 0 [] [LSelect 2 LGc (LReg 1) (LImm 6) (LReg 0), collect] (LRet [LReg 2])]
      -- Keep only the offset cursor alive. Its post-call use is a memory
      -- operand, so no escape check can mask a missing liveness check.
      rawLive =
        LowFunction
          "sm_live_raw"
          True
          [(0, LPtr)]
          [LI64]
          [ LowBlock 0 [] [LBin 1 LPtr LAdd (LReg 0) (LImm 8), collect] (LJump (LowEdge 1 [])),
            LowBlock 1 [] [LLoad 2 LI64 (LReg 1) 0] (LRet [LReg 2])
          ]
      derivedHandle prefix cursor off =
        LowFunction
          "sm_offset_handle"
          False
          [(0, LPtr)]
          [LGc]
          [LowBlock 0 [] (L.append prefix [LBin 2 LPtr LAdd cursor (LImm off), LUnary 3 LGc (LBitcast LPtr) (LReg 2), collect]) (LRet [LReg 3])]
      worker off = derivedHandle [] (LReg 0) off
      nursery off = derivedHandle [LLoad 1 LPtr (LSymbol "mlf_nursery_fast") 0] (LReg 1) off
      batch off shared =
        let entry = if shared then [LowBlock 0 [] [] (LBranch (LImm 1) (LowEdge 1 []) (LowEdge 2 [LReg 0]))] else []
            init = [LStore LI64 (LImm 41) (LReg 1) 0, LStore LGc (LImm 1) (LReg 1) 8, LStore LI64 (LImm 0) (LReg 1) 16, LStore LI64 (LImm 0) (LReg 1) 24, LStore LI64 (LImm 268) (LReg 1) 32, LStore LGc (LImm 1) (LReg 1) 40]
            finish = [LBin 2 LPtr LAdd (LReg 1) (LImm off), LUnary 3 LGc (LBitcast LPtr) (LReg 2), collect]
         in LowFunction "sm_batch_handle" True [(0, LPtr)] [LGc] (L.append entry [LowBlock 1 [] [] (LTryBump 48 5 2 3), LowBlock 2 [(1, LPtr)] (L.append init finish) (LRet [LReg 3]), LowBlock 3 [] [] (LRet [LImm 6])])
      checkHandle want fn = do
        rejectFlow fn IM.empty
        checkInput want (NCG.specializedInput fn)
      checkInput = checkAt IM.empty
      checkAt locations want input = do
        let x86 cc = rejects (X86Lower.lowerInput cc X86Verify.OptInPublicPair input)
            arm abi = rejects (lowerInput abi V.OptInPublicPair input)
            results = [rejects (SM.rootKindsForInput Nothing input locations), x86 X64.ABISysV64, x86 X64.ABIWin64, arm Frame.DarwinArm64ABI, arm Frame.LinuxAAPCS64]
        if L.all (if want then L.not else (\x -> x)) results
          then ioReturn ()
          else case SM.inputFunction input of
            LowFunction name _ _ _ _ -> panic ("unexpected stackmap input verdict " ++ name)
  rejectFlow (selected (LReg 1) True) IM.empty
  rejectFlow (selected (LImm 6) True) IM.empty
  onePtr (selected (LReg 1) False)
  onePtr (selected (LImm 3) True)
  case checkedKinds literalHandle IM.empty of
    Right (SM.RootKinds gc _ _) -> if IS.member 2 gc then ioReturn () else panic "literal handle lost movable status"
    Left err -> panic err
  checkScenario2b SM.smAbiSysV64 (lowerOneX86 X64.ABISysV64 literalHandle)
  checkScenario2b SM.smAbiWin64 (lowerOneX86 X64.ABIWin64 literalHandle)
  checkScenario2b SM.smAbiDarwinArm64 (lowerOneArm64 Frame.DarwinArm64ABI literalHandle)
  checkScenario2b SM.smAbiLinuxAapcs64 (lowerOneArm64 Frame.LinuxAAPCS64 literalHandle)
  rejectFlow rawLive IM.empty
  checkHandle False (worker 1)
  checkHandle False (worker 8)
  checkHandle False (derivedHandle [LLoad 1 LPtr (LReg 0) 0] (LReg 1) 8)
  checkHandle False (nursery 16)
  checkHandle True (nursery 8)
  checkHandle True (batch 8 False)
  checkHandle True (batch 32 False)
  checkHandle True (batch 40 False)
  checkHandle False (batch 16 False)
  checkHandle False (batch 33 False)
  checkHandle False (batch 48 False)
  checkHandle False (batch 8 True)
  -- Nullable pointers can be forwarded or compared, never dereferenced.
  let example name ops ty result = LowFunction name True [(0, LPtr), (1, LI64), (2, LGc)] [ty] [LowBlock 0 [] ops (LRet [result])]
      readAt ops addr off = example "sm_read_base" (L.snoc ops (LLoad 9 LI64 addr off)) LI64 (LReg 9)
      fromZero ops addr = readAt (L.snoc ops (LBin 4 LPtr LAdd addr (LReg 1))) (LReg 4) 0
      nullable = LSelect 3 LPtr (LImm 0) (LReg 0) (LImm 0)
      viaAnchor ops word =
        let delta = [LUnary 5 LI64 (LBitcast LPtr) (LReg 0), LBin 6 LI64 LSub word (LReg 5), LBin 7 LPtr LAdd (LReg 0) (LReg 6)]
         in readAt (L.append ops delta) (LReg 7) 0
      published = [LAlloca 3 16 16, LCall [] (LReg 0) [(LPtr, LReg 3)], LLoad 4 LI64 (LReg 3) 0]
      oddBox = [LBin 3 LI64 LOr (LReg 1) (LImm 1), LUnary 4 LGc (LBitcast LI64) (LReg 3)]
      untag ops addr = readAt (L.snoc ops (LBin 6 LPtr LSub addr (LImm 1))) (LReg 6) 0
      literal ty n = example "sm_literal" [] ty (LImm n)
      -- The single-capture ABI passes the bits of a tagged environment.
      inlineEnv n = LUnary 3 LPtr (LBitcast LGc) (LImm n)
      saveEnv n = example "sm_inline_env" [inlineEnv n, LStore LPtr (LReg 3) (LReg 0) 16, LCall [] (LReg 0) [(LPtr, LReg 3)], collect] LGc (LReg 2)
      -- Reassembling shifted slices must not produce a scalar.
      pieces = indices 0 11
      split i = [LBin (10 + i) LI64 LLShr (LReg 3) (LImm (6 * i)), LBin (30 + i) LI64 LAnd (LReg (10 + i)) (LImm 63)]
      merge i = [LBin (50 + i) LI64 LShl (LReg (30 + i)) (LImm (6 * i)), LBin (70 + i) LI64 LOr (LReg (69 + i)) (LReg (50 + i))]
      slices = L.concat [[LUnary 3 LI64 (LBitcast LGc) (LReg 2)], L.concatMap split pieces, [collect, LCopy 69 LI64 (LImm 0)], L.concatMap merge pieces]
      bad fn = rejectFlow fn IM.empty
  bad (fromZero [] (LImm 0))
  bad (fromZero [LCopy 3 LPtr (LImm 0)] (LReg 3))
  bad (fromZero [nullable] (LReg 3))
  bad (readAt [nullable] (LReg 3) 0)
  bad (example "sm_null_store" [nullable, LStore LI64 (LReg 1) (LReg 3) 0] LI64 (LReg 1))
  bad (example "sm_null_box" [nullable, LUnary 4 LGc (LBitcast LPtr) (LReg 3)] LGc (LReg 4))
  onePtr (example "sm_nullable" [nullable, collect] LPtr (LReg 3))
  bad (viaAnchor [] (LReg 1))
  rejectFlow (viaAnchor published (LReg 4)) (IM.singleton 3 32)
  bad (untag oddBox (LReg 4))
  bad (readAt oddBox (LReg 4) (0 - 1))
  bad (untag (L.snoc oddBox (LSelect 5 LGc (LImm 1) (LReg 4) (LReg 2))) (LReg 5))
  bad (example "sm_sliced_word" slices LI64 (LReg 80))
  bad (literal LGc 8)
  bad (literal LGc 16)
  bad (literal LPtr 1)
  bad (example "sm_literal_copy" [LCopy 3 LGc (LImm 0x10000008)] LGc (LReg 3))
  bad (example "sm_ptr_copy" [LCopy 3 LPtr (LImm 8)] LPtr (LReg 3))
  acceptAll (verified (saveEnv 5))
  acceptAll (verified (saveEnv 20))
  bad (saveEnv 8)
  bad (readAt [inlineEnv 5] (LReg 3) 0)
  bad (fromZero [inlineEnv 20] (LReg 3))
  bad (example "sm_inline_box" [inlineEnv 5, LUnary 4 LGc (LBitcast LPtr) (LReg 3)] LGc (LReg 4))
  -- Selection drops the unused alias and folds the call into the return.
  let deadAlias = example "sm_dead_alias" [LBin 3 LPtr LAdd (LReg 0) (LImm 8), LCall [(4, LGc)] (LSymbol "mlf_force") [(LGc, LReg 2)], LCopy 5 LPtr (LReg 3)] LGc (LReg 4)
      prim d op x y = LCall [(d, LGc)] (LSymbol "mlf_prim2") [(LI64, LImm (Prim.primitiveCode op)), (LGc, x), (LGc, y)]
      -- ((x * 31) xor w) .&. 1023, followed by a guard-free increment.
      productOps = [prim 2 PMulInt (LReg 0) (LImm 63), prim 3 PXorInt (LReg 2) (LReg 1), prim 4 PAndInt (LReg 3) (LImm 2047), LCall [(5, LGc)] (LSymbol "mlf_add_int") [(LGc, LReg 4), (LGc, LImm 3)]]
      productFn = Specialize.specialize (LowFunction "sm_masked_product" True [(0, LGc), (1, LGc)] [LGc] [LowBlock 0 [] productOps (LRet [LReg 5])])
      slow op m = example "sm_masked_slow" [prim 3 op (LReg 2) (LImm m), LUnary 4 LI64 (LBitcast LGc) (LReg 3), LBin 5 LI64 LAdd (LReg 4) (LImm 2), LUnary 6 LGc (LBitcast LI64) (LReg 5)] LGc (LReg 6)
      -- The boxed INTEGER fallback cannot execute for an odd operand.
      coldBox source yes no miss payload =
        let edge i = LowEdge i []
            guard = [LCopy 1 LGc (LImm 5), LUnary 2 LI64 (LBitcast LGc) (LReg source), LBin 3 LI64 LAnd (LReg 2) (LImm 15), LCmp 4 LI64 LEq (LReg 3) (LImm 8)]
            header = [LLoad 5 LI8 (LReg 1) (0 - 8), LCmp 6 LI8 LEq (LReg 5) (LImm 6)]
         in LowFunction
              "sm_cold_box"
              True
              [(0, LGc)]
              [LI64]
              [ LowBlock 0 [] guard (LBranch (LReg 4) (edge yes) (edge no)),
                LowBlock 1 [] header (LBranch (LReg 6) (edge 2) (edge 4)),
                LowBlock 2 [] payload (LRet [LReg 7]),
                LowBlock 3 [] [] (LJump (edge miss)),
                LowBlock 4 [] [] (LRet [LImm 0])
              ]
      loadBox = [LLoad 7 LI64 (LReg 1) 0]
  checkInput True (SM.ordinaryInput (verified deadAlias))
  -- Machine sites witness the owner, never replace the SSA cursor check.
  -- The same use comes after the call in the CFG in either block order.
  let entry = LowBlock 0 [] [] (LJump (LowEdge 1 []))
      cross = LowBlock 1 [] [LUnary 1 LPtr (LBitcast LGc) (LReg 0), LBin 2 LPtr LAdd (LReg 1) (LImm 8), collect] (LJump (LowEdge 2 []))
      use = LowBlock 2 [] [LLoad 3 LI64 (LReg 2) 0] (LRet [LReg 3])
      checkOwner blocks =
        let fn = verified (LowFunction "sm_live_owner" True [(0, LGc)] [LI64] blocks)
            denied table = rejects (SM.rootKindsForSites (Just table) fn IM.empty)
         in denied IM.empty && denied (IM.singleton 1 [IS.empty]) && L.not (denied (IM.singleton 1 [IS.singleton 0]))
  if checkOwner [entry, cross, use] && checkOwner [entry, use, cross]
    then ioReturn ()
    else panic "stackmap lost a cross-block SSA cursor or its owner"
  checkHandle True (coldBox 1 1 3 4 loadBox)
  checkHandle False (coldBox 0 1 3 4 loadBox)
  checkHandle False (coldBox 1 3 1 4 loadBox)
  checkHandle False (coldBox 1 1 3 1 loadBox)
  checkHandle False (coldBox 1 1 3 2 loadBox)
  checkHandle False (coldBox 1 1 3 4 [LLoad 7 LI64 (LReg 1) 8])
  checkHandle False (coldBox 1 1 3 4 (L.snoc loadBox (LStore LI64 (LReg 7) (LReg 1) 0)))
  checkHandle True productFn
  checkHandle False (slow POrInt 2047)
  checkHandle False (slow PAndInt (0 - 1))
  checkHandle False (slow PAndInt 6)
  -- Joining a tagged alternative does not change the GC root kind, but
  -- using the value as an address needs a proof on this particular edge.
  let mixedBox = L.snoc oddBox (LSelect 5 LGc (LImm 1) (LReg 4) (LReg 2))
      readGc ops off = example "sm_gc_base" (L.snoc ops (LLoad 6 LGc (LReg 5) off)) LGc (LReg 6)
      withTag n = LSelect 2 LGc (LReg 1) (LImm n) (LReg 0)
      heapArm init boxed shared =
        let yes = if boxed then 1 else 2
            no = if boxed then 2 else 1
            ty = if boxed then LI64 else LGc
            test = [LUnary 3 LI64 (LBitcast LGc) (LReg 2), LBin 4 LI64 LAnd (LReg 3) (LImm (if boxed then 15 else 4)), LCmp 5 LI64 (if boxed then LEq else LNe) (LReg 4) (LImm (if boxed then 8 else 0))]
            read = if boxed then [LLoad 6 LI8 (LReg 2) (0 - 8), LLoad 7 LI64 (LReg 2) 0] else [LLoad 7 LGc (LReg 2) 0]
            miss = if shared then LJump (LowEdge 1 []) else LRet [LImm 0]
         in LowFunction
              "sm_heap_arm"
              True
              [(0, LGc), (1, LI1)]
              [ty]
              [ LowBlock 0 [] (L.append init test) (LBranch (LReg 5) (LowEdge yes []) (LowEdge no [])),
                LowBlock 1 [] read (LRet [LReg 7]),
                LowBlock 2 [] [] miss
              ]
      -- A force diamond and a backedge preserve a check on %2 only
      -- when every incoming path went through the heap arm.
      diamond n bypass =
        let test = [withTag n, LUnary 3 LI64 (LBitcast LGc) (LReg 2), LBin 4 LI64 LAnd (LReg 3) (LImm 4), LCmp 5 LI64 LNe (LReg 4) (LImm 0)]
         in LowFunction
              "sm_heap_merge"
              True
              [(0, LGc), (1, LI1)]
              [LGc]
              [ LowBlock 0 [] test (LBranch (LReg 5) (LowEdge 3 []) (LowEdge 1 [])),
                LowBlock 1 [] [] (LBranch (LReg 1) (LowEdge 4 []) (LowEdge 2 [])),
                LowBlock 2 [] [collect] (LJump (LowEdge 4 [])),
                LowBlock 4 [] [LLoad 6 LGc (LReg 2) 8] (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 5 [])),
                LowBlock 5 [] [] (LRet [LReg 6]),
                LowBlock 3 [] [] (if bypass then LJump (LowEdge 4 []) else LRet [LImm 0])
              ]
      -- Keep both halves live at the same call, including the low half
      -- obtained directly from the original GC word.
      halves = [LUnary 3 LI64 (LBitcast LGc) (LReg 2), LUnary 4 LI32 (LTrunc LI64) (LReg 3), LBin 5 LI64 LLShr (LReg 3) (LImm 32), LUnary 6 LI32 (LTrunc LI64) (LReg 5)]
      rejoin = [LUnary 7 LI64 (LZExt LI32) (LReg 4), LUnary 8 LI64 (LZExt LI32) (LReg 6), LBin 9 LI64 LShl (LReg 8) (LImm 32), LBin 10 LI64 LOr (LReg 7) (LReg 9)]
      count op = example "sm_unary" [LUnary 3 LI64 (LBitcast LGc) (LReg 2), LUnary 4 LI64 op (LReg 3), collect] LI64 (LReg 4)
      narrow op = example "sm_narrow" (L.append halves [op, collect, LUnary 8 LI64 (LZExt LI32) (LReg 7)]) LI64 (LReg 8)
      exposed = [LAlloca 3 16 16, LCall [] (LReg 0) [(LPtr, LReg 3)]]
      pair32 = L.concat [exposed, [LLoad 4 LI32 (LReg 3) 0, LLoad 6 LI32 (LReg 3) 4], rejoin]
      cut32 = L.append published [LUnary 5 LI32 (LTrunc LI64) (LReg 4), LUnary 10 LI64 (LZExt LI32) (LReg 5)]
      reload32 = L.append exposed [LLoad 4 LI32 (LReg 3) 0, LUnary 5 LI32 LByteSwap (LReg 4), LBin 6 LI32 LOr (LReg 5) (LImm 1), LUnary 10 LI64 (LZExt LI32) (LReg 6)]
      extend ty = L.append exposed [LLoad 4 ty (LReg 3) 0, LUnary 10 LI64 (LSExt ty) (LReg 4)]
      floatView ops = example "sm_reload_float" (L.snoc ops (LUnary 11 LF64 (LBitcast LI64) (LReg 10))) LF64 (LReg 11)
      tagView ops = example "sm_reload_tag" (L.append ops [LBin 11 LI64 LOr (LReg 10) (LImm 1), LUnary 12 LGc (LBitcast LI64) (LReg 11)]) LGc (LReg 12)
      ok fn = do
        checkInput True (SM.ordinaryInput (verified fn))
        checkInput True (NCG.specializedInput fn)
      badReload ops = do
        rejectFlow (floatView ops) (IM.singleton 3 32)
        rejectFlow (tagView ops) (IM.singleton 3 32)
  bad (readAt mixedBox (LReg 5) (0 - 1))
  bad (readGc mixedBox 0)
  bad (readAt (L.snoc mixedBox (LBin 6 LPtr LAdd (LReg 5) (LImm 8))) (LReg 6) (0 - 9))
  bad (readGc [LCopy 5 LGc (LImm 0x100004004)] 0)
  bad (readGc [LCopy 5 LGc (LImm 0)] 0x100004000)
  bad (literal LGc 0x100004002)
  bad (literal LGc 0x4000000000004)
  ok (literal LGc 0x3fffffffffffc)
  ok (heapArm [withTag 4] False False)
  ok (heapArm [withTag 3] True False)
  bad (heapArm [withTag 3] False False)
  bad (heapArm [withTag 0] False False)
  bad (heapArm [withTag 4] False True)
  bad (heapArm [withTag 3] True True)
  checkHandle True (heapArm [LCopy 2 LGc (LImm 20)] False False)
  checkHandle False (heapArm [LCopy 2 LGc (LImm 20)] False True)
  checkHandle False (heapArm [LCopy 2 LGc (LImm 0x100004004)] True False)
  checkHandle True (diamond 4 False)
  checkHandle False (diamond 4 True)
  checkHandle False (diamond 3 False)
  bad (example "sm_halves" (L.append halves (collect : rejoin)) LI64 (LReg 10))
  bad (count LClz)
  bad (narrow (LUnary 7 LI32 LByteSwap (LReg 4)))
  bad (narrow (LBin 7 LI32 LXor (LReg 4) (LImm 3)))
  badReload pair32
  badReload cut32
  badReload reload32
  badReload (extend LI16)
  badReload (extend LI8)
  ok (example "sm_reload_sum" pair32 LI64 (LReg 10))
  -- Specialization can leave a field read behind a folded constructor test.
  -- A cold call must still have its own encoded site and live result.
  let hot = LowEdge 1 []
      cold = LowEdge 2 []
      guardedCase tag body term =
        LowFunction
          "sm_constant_case"
          True
          [(0, LI1)]
          [LGc]
          [ LowBlock 0 [] body term,
            LowBlock 1 [] [] (LRet [LImm 1]),
            LowBlock 2 [] [LLoad 4 LGc (LImm tag) 0, collect] (LRet [LReg 4])
          ]
      ctorCase tag = guardedCase tag [LUnary 1 LI64 (LBitcast LGc) (LImm tag), LBin 2 LI64 LAnd (LReg 1) (LImm 4), LCmp 3 LI64 LNe (LReg 2) (LImm 0)] (LBranch (LReg 3) hot cold)
      checkCold fn = do
        checkHandle True fn
        let input = NCG.specializedInput fn
            x86 cc = encodeX86 fn (X86Lower.lowerInput cc X86Verify.OptInPublicPair input)
            arm abi = encodeArm64 fn (lowerInput abi V.OptInPublicPair input)
            checkSite abi section = do
              (_, _, _, _, sites) <- decodeSingleUnit abi section
              case sites of
                [(_, _, _, _, _, gc, ptr, slots, other, _)] ->
                  if popcnt16 gc + slots == 1 && ptr == 0 && other == 0 then ioReturn () else panic "cold arm lost its live GC root"
                _ -> panic "cold arm lost its call site"
        checkSite SM.smAbiSysV64 (x86 X64.ABISysV64)
        checkSite SM.smAbiWin64 (x86 X64.ABIWin64)
        checkSite SM.smAbiDarwinArm64 (arm Frame.DarwinArm64ABI)
        checkSite SM.smAbiLinuxAapcs64 (arm Frame.LinuxAAPCS64)
      switchCase k yes no = guardedCase 20 [LCopy 1 LI8 (LImm 255), LBin 2 LI8 LAdd (LReg 1) (LImm 1)] (LSwitch LI8 (LReg 2) [(k, yes)] no)
  checkCold (ctorCase 20)
  checkCold (ctorCase 4)
  checkHandle True (switchCase 256 hot cold)
  checkHandle True (switchCase 1 cold hot)
  checkHandle False (switchCase 256 cold hot)
  checkHandle True (guardedCase 20 [LUnary 1 LI1 (LTrunc LI64) (LImm 20)] (LBranch (LReg 1) cold hot))
  checkHandle False (guardedCase 20 [] (LBranch (LReg 0) hot cold))
  checkHandle False (guardedCase 20 [] (LBranch (LImm 0) hot cold))
  checkHandle False (LowFunction "sm_live_literal" True [] [LGc] [LowBlock 0 [] [LLoad 0 LGc (LImm 20) 0] (LRet [LReg 0])])
  -- A disjoint literal mask makes only the SmallInt arm impossible.
  let maskedArm k = guardedCase 20 [LUnary 5 LI64 (LZExt LI1) (LReg 0), LBin 1 LI64 LAnd (LReg 5) (LImm k), LBin 2 LI64 LAnd (LReg 1) (LImm 1), LCmp 3 LI64 LNe (LReg 2) (LImm 0)] (LBranch (LReg 3) cold hot)
  checkCold (maskedArm 2)
  checkCold (maskedArm 6)
  checkHandle False (maskedArm 3)
  -- The unreachable arithmetic result is still an argument to a live join.
  let maskedJoin =
        LowFunction
          "sm_masked_join"
          True
          [(0, LGc)]
          [LGc]
          [ LowBlock 0 [] [LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin 2 LI64 LAnd (LReg 1) (LImm 2), LBin 3 LI64 LAnd (LReg 2) (LImm 1), LCmp 4 LI64 LNe (LReg 3) (LImm 0)] (LBranch (LReg 4) hot (LowEdge 2 [LReg 0])),
            LowBlock 1 [] [LBin 5 LI64 LAShr (LReg 1) (LImm 1), LBin 6 LI64 LOr (LReg 5) (LImm 1), LUnary 7 LGc (LBitcast LI64) (LReg 6)] (LJump (LowEdge 2 [LReg 7])),
            LowBlock 2 [(8, LGc)] [] (LRet [LReg 8])
          ]
  checkHandle True maskedJoin
  -- Import vectors remain conservative roots during the initializer.
  -- Publishing one would also taint unrelated heap and scalar reloads.
  let vector before arg (ops, ty, value) =
        let setup = [LAlloca 1 16 8, LStore LGc (LReg 0) (LReg 1) 0]
            invoke = LCall [(2, LGc)] (LSymbol "sm_crate_init") [(LPtr, arg)]
         in verified (LowFunction "sm_import_vector" True [(0, LGc)] [ty] [LowBlock 0 [] (L.concat [setup, before, invoke : ops]) (LRet [value])])
      registered = NCG.specializedInputFor (eqString "sm_crate_init")
      fields = ([LLoad 3 LGc (LReg 2) 0, LStore LGc (LReg 0) (LReg 3) 8], LGc, LReg 3)
      bits = LLoad 3 LI64 (LReg 2) 0
      floating = ([bits, LUnary 4 LF64 (LBitcast LI64) (LReg 3)], LF64, LReg 4)
      tagged = ([bits, LBin 4 LI64 LOr (LReg 3) (LImm 1), LUnary 5 LGc (LBitcast LI64) (LReg 4)], LGc, LReg 5)
      checkVector use = do
        let fn = vector [] (LReg 1) use
            check = checkAt (IM.singleton 1 32)
        check True (registered fn)
        check False (SM.ordinaryInput fn)
        check False (NCG.specializedInput fn)
        check False (NCG.specializedInputFor (eqString "other_init") fn)
        check False (registered (vector [LBin 6 LPtr LAdd (LReg 1) (LImm 1)] (LReg 6) use))
        check False (registered (vector [LStore LPtr (LReg 1) (LReg 1) 8] (LReg 1) use))
      checkRange abi section = do
        (_, _, _, _, sites) <- decodeSingleUnit abi section
        case sites of
          [(_, _, _, _, _, _, _, _, ptr, _)] -> if ptr >= 2 then ioReturn () else panic "import vector missing from stack map"
          _ -> panic "missing factory call site"
      fieldFn = vector [] (LReg 1) fields
      fieldInput = registered fieldFn
      checkX86 cc = encodeX86 fieldFn (X86Lower.lowerInput cc X86Verify.OptInPublicPair fieldInput)
      checkArm abi = encodeArm64 fieldFn (lowerInput abi V.OptInPublicPair fieldInput)
  checkVector fields
  checkVector floating
  checkVector tagged
  checkRange SM.smAbiSysV64 (checkX86 X64.ABISysV64)
  checkRange SM.smAbiWin64 (checkX86 X64.ABIWin64)
  checkRange SM.smAbiDarwinArm64 (checkArm Frame.DarwinArm64ABI)
  checkRange SM.smAbiLinuxAapcs64 (checkArm Frame.LinuxAAPCS64)
  -- Scenario 20: malformed public section inputs must fail before writing.
  let rejectEncoding abi sec = do
        encoded <- SM.encodeStackMapSection abi sec
        case encoded of
          Left _ -> ioReturn ()
          Right _ -> panic "stackmap accepted invalid MSM1 fields"
      oneSite frame pc = SM.FunctionStackMap "sm_bounds" 32 False False False frame 0 [SM.CallSiteRecord pc (SM.CallSiteDesc 16 0 False False False 0 0 [] [] SM.emptyAllocaRange)]
      section frame pc = SM.addFunctionStackMap (oneSite frame pc) SM.emptyStackMapSection
      badSite bits offsets =
        let desc = SM.CallSiteDesc 16 8 False False False bits 0 offsets [] SM.emptyAllocaRange
            fn = SM.FunctionStackMap "sm_bad_site" 32 False False False 16 8 [SM.CallSiteRecord 12 desc]
         in SM.addFunctionStackMap fn SM.emptyStackMapSection
  rejectEncoding SM.smAbiSysV64 (badSite 65536 [])
  rejectEncoding SM.smAbiSysV64 (badSite 1 [])
  rejectEncoding SM.smAbiSysV64 (badSite 0 [16])
  rejectEncoding 65537 (section 16 12)
  rejectEncoding SM.smAbiSysV64 (section 0x100000000 12)
  rejectEncoding SM.smAbiSysV64 (section 16 33)
  rejectEncoding SM.smAbiSysV64 (SM.StackMapSection 0 1 [oneSite 16 12])
  rejectEncoding SM.smAbiSysV64 (SM.StackMapSection 1 0 [oneSite 16 12])
  let singletonMap (deferred, fp, arm) bytes saved desc =
        SM.addFunctionStackMap (SM.FunctionStackMap "sm_fields" 32 deferred fp arm bytes saved [SM.CallSiteRecord 12 desc]) SM.emptyStackMapSection
      passEncoding abi sec = do
        result <- SM.encodeStackMapSection abi sec
        case result of
          Left err -> panic ("stackmap valid ABI boundary rejected " ++ err)
          Right _ -> ioReturn ()
      empty = SM.emptyAllocaRange
      sys = singletonMap (False, False, False)
      win = singletonMap (False, True, False)
      winSite = SM.CallSiteDesc 64 8 True False False
      winSlots gc ptr spanRange = win 64 8 (winSite 0 0 gc ptr spanRange)
      arm = singletonMap (False, True, True)
      savedSite = SM.CallSiteDesc 32 8 False False False
      normal gc ptr spanRange = sys 32 8 (savedSite 0 0 gc ptr spanRange)
      armSite = SM.CallSiteDesc 48 1 True True False
      transient = singletonMap (True, False, True) 0 0
      transientSite = SM.CallSiteDesc 48 1 True True True
      wide = SM.CallSiteDesc 1024 0 False False False 0 0
      simple = savedSite 0 0 [] [] empty
  -- Test the function flags separately from transient extension flags.
  rejectEncoding 0 (section 16 12)
  rejectEncoding 5 (section 16 12)
  rejectEncoding SM.smAbiSysV64 (win 32 8 simple)
  rejectEncoding SM.smAbiWin64 (sys 64 8 (winSite 0 0 [] [] empty))
  rejectEncoding SM.smAbiDarwinArm64 (singletonMap (True, False, False) 0 0 (transientSite 0 0 [] [] empty))
  rejectEncoding SM.smAbiLinuxAapcs64 (transient (SM.CallSiteDesc 48 1 False True True 0 0 [] [] empty))
  rejectEncoding SM.smAbiSysV64 (sys 32 1 simple)
  rejectEncoding SM.smAbiWin64 (win 64 8 (SM.CallSiteDesc 64 1 True False True 0 0 [] [] empty))
  rejectEncoding SM.smAbiSysV64 (sys 32 8 (savedSite 8 8 [] [] empty))
  rejectEncoding SM.smAbiDarwinArm64 (arm 48 1 (armSite 1024 0 [] [] empty))
  rejectEncoding SM.smAbiLinuxAapcs64 (transient (transientSite 0 1024 [] [] empty))
  rejectEncoding SM.smAbiSysV64 (sys 16 0xF028 (SM.CallSiteDesc 16 0 False False False 0 0 [] [] empty))
  -- Saved registers in the header, not the narrower description, define
  -- the ordinary frame's usable end. The first reserved word is invalid.
  rejectEncoding SM.smAbiSysV64 (sys 32 8 (SM.CallSiteDesc 32 0 False False False 0 0 [16] [] empty))
  rejectEncoding SM.smAbiSysV64 (normal [] [16] empty)
  rejectEncoding SM.smAbiSysV64 (normal [] [] (SM.AllocaRange 8 24))
  rejectEncoding SM.smAbiWin64 (winSlots [40] [] empty)
  rejectEncoding SM.smAbiDarwinArm64 (arm 48 1 (armSite 0 0 [16] [] empty))
  rejectEncoding SM.smAbiLinuxAapcs64 (transient (transientSite 0 0 [] [16] empty))
  rejectEncoding SM.smAbiDarwinArm64 (transient (transientSite 0 0 [] [] (SM.AllocaRange 8 24)))
  rejectEncoding SM.smAbiSysV64 (normal [0] [0] empty)
  rejectEncoding SM.smAbiSysV64 (sys 1024 0 (wide [0, 512] [] (SM.AllocaRange 504 520)))
  rejectEncoding SM.smAbiSysV64 (sys 1024 0 (wide [0, 512] [8, 512] empty))
  passEncoding SM.smAbiSysV64 (normal [8] [] empty)
  passEncoding SM.smAbiSysV64 (sys 1024 0 (wide [0, 520] [] (SM.AllocaRange 504 520)))
  -- Win64 reserves RBP as FP in both ordinary and transient frames.
  rejectEncoding SM.smAbiWin64 (win 64 0x20 (winSite 0 0 [] [] empty))
  rejectEncoding SM.smAbiWin64 (win 64 8 (SM.CallSiteDesc 64 0x20 True False True 0 0 [] [] empty))
  rejectEncoding SM.smAbiWin64 (win 64 8 (winSite 0x20 0 [] [] empty))
  rejectEncoding SM.smAbiWin64 (win 64 8 (winSite 0 0x20 [] [] empty))
  -- Even an empty site must leave 32 bytes of outgoing home space.
  rejectEncoding SM.smAbiWin64 (win 48 8 (SM.CallSiteDesc 48 8 True False False 0 0 [] [] empty))
  passEncoding SM.smAbiWin64 (win 48 0 (SM.CallSiteDesc 48 0 True False False 0 0 [] [] empty))
  rejectEncoding SM.smAbiWin64 (winSlots [0] [] empty)
  rejectEncoding SM.smAbiWin64 (winSlots [24] [] empty)
  rejectEncoding SM.smAbiWin64 (winSlots [] [24] empty)
  rejectEncoding SM.smAbiWin64 (winSlots [24] [32] empty)
  rejectEncoding SM.smAbiWin64 (winSlots [] [] (SM.AllocaRange 0 32))
  rejectEncoding SM.smAbiWin64 (winSlots [] [] (SM.AllocaRange 24 40))
  passEncoding SM.smAbiWin64 (winSlots [32] [] empty)
  passEncoding SM.smAbiWin64 (winSlots [] [32] empty)
  passEncoding SM.smAbiWin64 (winSlots [] [] (SM.AllocaRange 32 40))
  -- Exercise the last usable word and the reserved compact bit between RBX and RSI.
  let allWinRegs = SM.CallSiteDesc 112 0xF0C8 True False False 0xF0C8 0 [32] [] empty
  (_, _, _, _, winSites) <- decodeSingleUnit SM.smAbiWin64 (win 112 0xF0C8 allWinRegs)
  case winSites of
    [(_, flags, _, _, _, gc, _, count, _, lastWord)] ->
      if flags == 0 && gc == 0xF0C8 && count == 1 && lastWord == 4
        then ioReturn ()
        else panic "Win64 compact register or home-space boundary mismatch"
    _ -> panic "expected one Win64 inline site"
  passEncoding SM.smAbiLinuxAapcs64 (transient (transientSite 1 0 [8] [] (SM.AllocaRange 0 8)))
  passEncoding SM.smAbiDarwinArm64 (arm 48 1 (armSite 1 0 [8] [] empty))

-- Only inspect the compiler output. A shift is single-use in the first
-- case, reused in the second, and separated from the add in the third.
indexedFixture :: Int -> LowFunction
indexedFixture variant =
  let extra = if variant == 2 then [LCall [] (LSymbol "marker") []] else []
      shift = if variant == 3 then 2 else 3
      tag = if variant == 4 then 2 else 1
      result = if variant == 1 then LReg 7 else LReg 1
   in LowFunction
        "writeAt"
        True
        [(0, LPtr), (1, LI64), (2, LI64)]
        [LI64]
        [ LowBlock
            0
            []
            [ LBin 3 LI64 LAShr (LReg 1) (LImm 1),
              LUnary 4 LI1 (LTrunc LI64) (LReg tag),
              LCmp 5 LI64 (if variant == 4 then LSLt else LULt) (LReg 3) (LReg 2),
              LBin 6 LI1 LAnd (LReg 4) (LReg 5)
            ]
            (LBranch (LReg 6) (LowEdge 1 []) (LowEdge 2 [])),
          LowBlock
            1
            []
            ( L.concat
                [ [LBin 7 LI64 LShl (LReg 3) (LImm shift)],
                  extra,
                  [LBin 8 LPtr LAdd (LReg 0) (LReg 7), LStore LI64 (LReg 1) (LReg 8) 0]
                ]
            )
            (LRet [result]),
          LowBlock 2 [] [] (LRet [LImm 0])
        ]

-- The two address intermediates must each be single-use. A second use,
-- a call, a different scale or a displacement must keep the original access.
doubleAccess :: Bool -> Int -> LowFunction
doubleAccess load v =
  let shift = LBin 3 LI64 LShl (LReg 1) (LImm (if v == 3 then 2 else 3))
      addr = LBin 4 LPtr LAdd (LReg 0) (LReg 3)
      off = if v == 5 then 8 else 0
      access = if load then LLoad 5 LF64 (LReg 4) off else LStore LF64 (LReg 2) (LReg 4) off
      before = if v == 4 then [LCall [] (LSymbol "marker") []] else []
      after = case v of
        1 -> [LStore LI64 (LReg 3) (LReg 0) 8]
        2 -> [LStore LF64 (LReg 2) (LReg 4) 8]
        _ -> []
      code = L.concat [[shift], before, [addr, access], after]
   in LowFunction "doubleAt" True [(0, LPtr), (1, LI64), (2, LF64)] [LF64] [LowBlock 0 [] code (LRet [LReg (if load then 5 else 2)])]

checkDoubleAccess :: Bool -> Int -> IO ()
checkDoubleAccess load v = do
  let fn = doubleAccess load v
      armOp op = case op of
        ALoadIdx 64 (D _) _ _ -> load
        AStoreIdx 64 (D _) _ _ -> L.not load
        _ -> False
      xOp op = case op of
        X64.XLoadIdx 64 (X64.XMM _) _ _ -> load
        X64.XStoreIdx 64 (X64.XMM _) _ _ -> L.not load
        _ -> False
      arm abi = case lowerFunctionFor abi fn of
        Left err -> panic err
        Right ops -> if L.any armOp ops == (v == 0) then ioReturn () else panic ("arm64 double case " ++ showInt v)
      x86 abi = case X86Lower.lowerFunctionOptInPair abi fn of
        Left err -> panic err
        Right ops -> if L.any xOp ops == (v == 0) then ioReturn () else panic ("x86 double case " ++ showInt v)
  arm Frame.DarwinArm64ABI
  arm Frame.LinuxAAPCS64
  x86 X64.ABISysV64
  x86 X64.ABIWin64

checkIndexedSlots :: Bool
checkIndexedSlots =
  let fp = X64.XMM 2
      load d = X64.XLoadIdx 64 d X64.rax X64.rcx
      store b = X64.XStoreIdx 64 fp b X64.rcx
      reload middle =
        let code = X64.XStore 64 fp X64.rsp 8 : L.snoc middle (X64.XLoad 64 fp X64.rsp 8)
            isReload op = case op of
              X64.XLoad 64 (X64.XMM 2) (X64.R 4) 8 -> True
              _ -> False
         in L.any isReload (X86Layout.fallthrough code)
   in reload [load fp]
        && reload [store X64.rsp]
        && reload [X64.XLea X64.rax X64.rsp 0, store X64.rax]
        && L.not (reload [store X64.rax])
        && X86Verify.writesRSP (load X64.rsp)
        && L.not (X86Verify.writesRSP (store X64.rsp))
        && L.not (X86Verify.writesWin64NonVolXMM (load (X64.XMM 5)))
        && X86Verify.writesWin64NonVolXMM (load (X64.XMM 6))
        && X86Verify.writesWin64NonVolXMM (load (X64.XMM 15))
        && L.not (X86Verify.writesWin64NonVolXMM (X64.XStoreIdx 64 (X64.XMM 6) X64.rax X64.rcx))

-- Include the selected words in the ELF for independent disassembly.
fpWords :: [(Int, Int)]
fpWords =
  let neg n = orInt (shiftLInt 1 63) n
   in [ (doubleToBits 4.0, 0x1e621000),
        (doubleToBits 1.0, 0x1e6e1000),
        (doubleToBits 0.5, 0x1e6c1000),
        (neg (doubleToBits 2.0), 0x1e701000),
        (neg (doubleToBits 0.125), 0x1e781000),
        (doubleToBits 31.0, 0x1e67f000),
        (0, 0x9e6703e0)
      ]

checkFPWords :: Bool
checkFPWords =
  let word (bits, expected) = case LowerMoves.constant (D 0) bits of
        [op] -> case AEncode.encode op 0 of
          Right n -> n == expected
          _ -> False
        _ -> False
      expand imm =
        let sign = shiftLInt (unsignedShiftRInt imm 7) 63
            exponent = if andInt imm 64 == 0 then 1024 else 1020
         in orInt sign (shiftLInt (exponent * 16 + andInt imm 63) 48)
      roundTrip i =
        if i == 256 then True else fpImm8 (expand i) == i && roundTrip (i + 1)
      invalid op = rejects (AEncode.encode op 0)
      fallback n = case L.reverse (LowerMoves.constant (D 7) n) of
        AFMov (D 7) (X 8) : _ : _ -> True
        _ -> False
   in L.all word fpWords
        && roundTrip 0
        && L.all invalid [AFMovI (D 1) (0 - 1), AFMovI (D 2) 256, AFMovI (X 0) 0, AFMovI (D 32) 0]
        && L.all fallback [shiftLInt 1 63, 1, doubleToBits 32.0, doubleToBits 0.0625, 0x3ff0000000000001]

checkFPSpills :: Bool
checkFPSpills =
  let homes = LS.Sparse (IM.fromList [(0, LS.Spill 0), (1, LS.Spill 0), (2, LS.FP 2), (3, LS.GP 6), (4, LS.Spill 1)])
      alloc = LS.Allocation homes 2 0 0
      env = LowerMoves.Env Frame.LinuxAAPCS64 alloc (Frame.Frame [] 16 0 IM.empty 0 False LS.emptyFP) Nothing
      run op = native env (M.shape op)
      a = VFloat 0
      b = VFloat 1
      cmp = case run (AFCmp a b) of
        Right [ALoad 64 (D 28) SP 0, AFCmp (D 28) (D 28)] -> True
        _ -> False
      mul = case run (AFMul (VFloat 2) a a) of
        Right [ALoad 64 (D 28) SP 0, AFMul (D 2) (D 28) (D 28)] -> True
        _ -> False
      triple = case run (AMSub (VInt 3) (VInt 0) (VInt 4) (VInt 4)) of
        Right [ALoad 64 (X 8) SP 0, ALoad 64 (X 9) SP 8, AMSub (X 6) (X 8) (X 9) (X 9)] -> True
        _ -> False
      banks = case run (AStore 64 a (VInt 1) 0) of
        Right [ALoad 64 (D 28) SP 0, ALoad 64 (X 9) SP 0, AStore 64 (D 28) (X 9) 0] -> True
        _ -> False
      xenv = X86Moves.Env X64.ABISysV64 alloc (X86Frame.Frame X64.ABISysV64 [] 24 0 IM.empty 0 False LS.emptyFP) Nothing
      x = X64.VFloat 0
      y = X64.VFloat 2
      f = X64.VE 3
      self = case X86Lower.lowerFCmp xenv True f x x of
        [X64.XLoad 64 (X64.XMM 15) _ 0, X64.XUcomisd (X64.XMM 15) (X64.XMM 15), X64.XSetCC X64.CNP (X64.E 6), X64.XMovZX8 (X64.E 6) (X64.E 6)] -> True
        _ -> False
      ordered = case X86Lower.lowerInst xenv (X86Machine.BranchFCmp True y x 1 2) of
        Right [X64.XUcomisdM (X64.XMM 2) _ 0, X64.XJcc X64.CP 2, X64.XJcc X64.CE 1, X64.XJmp 2] -> True
        _ -> False
      lt = case X86Lower.lowerInst xenv (X86Machine.BranchFCmp False x y 1 2) of
        Right [X64.XUcomisdM (X64.XMM 2) _ 0, X64.XJcc X64.CA 1, X64.XJmp 2] -> True
        _ -> False
      fold n =
        let ranges = X86Alloc.Ranges (LS.Sparse (IM.singleton 3 (LS.Interval 0 1 False n 0))) (X86Alloc.Crossings IS.empty IS.empty IS.empty)
         in X86Lower.foldTests ranges False [X86Machine.FCmp True f x y, X86Machine.BranchNZ f 1 2]
      fused = case (fold 1, fold 2) of
        ([X86Machine.BranchFCmp True _ _ 1 2], [X86Machine.FCmp True _ _ _, X86Machine.BranchNZ _ 1 2]) -> True
        _ -> False
      valid src edges =
        let ret label = X86Machine.MachineBlock label [X86Machine.Return []] []
            first = X86Machine.MachineBlock 0 [X86Machine.BranchFCmp True src y 1 2] edges
            fn = X86Machine.MachineFunction "branch" False [(0, LF64), (2, LF64)] [] [first, ret 1, ret 2]
            policy = X86Verify.StrictReturns (\_ -> Nothing)
         in L.not (rejects (X86Verify.verifyMachine X64.ABISysV64 policy fn))
   in cmp
        && mul
        && triple
        && banks
        && self
        && ordered
        && lt
        && fused
        && valid x [1, 2]
        && L.not (valid x [2, 1])
        && L.not (valid (X64.VInt 0) [1, 2])

checkFPLiterals :: Bool
checkFPLiterals =
  let bits = 0x3f847ae147ae147b
      op d n = LBin d LF64 LFAdd (LReg 0) (LBits n)
      seg = [op 1 bits, op 2 bits, op 3 bits]
      call = LCall [] (LSymbol "f") []
      one body = [LowBlock 0 [] body (LRet [])]
      count blocks armN xN =
        let fn = LowFunction "constants" False [(0, LF64)] [] blocks
            arm (M.MachineBlock _ code _) = L.length (L.filter (\inst -> case inst of M.Constant (VFloat _) _ -> True; _ -> False) code)
            x64 (X86Machine.MachineBlock _ code _) = L.length (L.filter (\inst -> case inst of X86Machine.Constant (X64.VFloat _) _ -> True; _ -> False) code)
         in case (Select.selectFunction fn, X86Select.selectFunction fn) of
              (Right (M.MachineFunction _ _ _ bs), Right (X86Machine.MachineFunction _ _ _ _ xs)) ->
                L.foldlStrict (\n b -> n + arm b) 0 bs == armN && L.foldlStrict (\n b -> n + x64 b) 0 xs == xN
              _ -> False
   in count (one seg) 1 1
        && count (one [op 1 bits]) 1 1
        && count (one [op 1 bits, call, op 2 bits]) 2 2
        && count (one (L.append seg [call, op 4 bits, op 5 bits])) 2 2
        && count [LowBlock 0 [] [op 1 bits] (LJump (LowEdge 1 [])), LowBlock 1 [] [op 2 bits] (LRet [])] 2 2
        && count (one [op 1 0, op 2 0, op 3 (doubleToBits 1.0), op 4 (doubleToBits 1.0)]) 4 3

checkIndexed :: IO ()
checkIndexed = do
  let encoded op n = case AEncode.encode op 0 of
        Right m -> m == n
        Left _ -> False
      invalid op = case AEncode.encode op 0 of
        Left _ -> True
        Right _ -> False
      armStore op = case op of
        AStoreIdx 64 _ _ _ -> True
        _ -> False
      xStore op = case op of
        X64.XStoreIdx 64 _ _ _ -> True
        _ -> False
      armTag op = case op of
        ACCmp _ _ 2 CNE -> True
        _ -> False
      xTag op = case op of
        X64.XTest8 _ _ -> True
        _ -> False
      verify v = do
        let fn = indexedFixture v
            indexed = v == 0 || v == 4
            arm abi = case lowerFunctionFor abi fn of
              Left err -> panic err
              Right ops -> if L.any armStore ops == indexed && L.any armTag ops == (v /= 4) then ioReturn () else panic ("arm64 scaled case " ++ showInt v)
            x86 abi = case X86Lower.lowerFunctionOptInPair abi fn of
              Left err -> panic err
              Right ops -> if L.any xStore ops == indexed && L.any xTag ops == (v /= 4) then ioReturn () else panic ("x86 scaled case " ++ showInt v)
        arm Frame.DarwinArm64ABI
        arm Frame.LinuxAAPCS64
        x86 X64.ABISysV64
        x86 X64.ABIWin64
  let fpLayout = case (Frame.fpAccess False 504 1792, Frame.fpAccess True 512 768, Frame.fpAccess True 32768 256) of
        ([AStp (D 8) (D 9) SP 504, AStore 64 (D 10) SP 520], [ALoad 64 (D 8) SP 512, ALoad 64 (D 9) SP 520], [AAddI (X 17) SP 32768, ALoad 64 (D 8) (X 17) 0]) -> True
        _ -> False
  if fpLayout
    && encoded (AStp (D 8) (D 9) SP 16) 0x6d0127e8
    && encoded (ALdp (D 8) (D 9) SP 16) 0x6d4127e8
    && encoded (AStpPre (D 8) (D 9) SP (0 - 16)) 0x6dbf27e8
    && encoded (ALdpPost (D 8) (D 9) SP 16) 0x6cc127e8
    && encoded (ALdp (D 8) (D 9) SP 504) 0x6d5fa7e8
    && encoded (AStp (D 8) (D 9) SP (0 - 512)) 0x6d2027e8
    && L.all invalid [AStp (D 8) (D 9) SP 512, ALdp (D 8) (D 9) SP (0 - 520), AStp (D 8) (D 9) SP 4, ALdp (D 8) (X 9) SP 8]
    && encoded (ALoadIdx 64 (X 0) (X 1) (X 2)) 0xf8627820
    && encoded (AStoreIdx 32 (W 7) SP XZR) 0xb83f7be7
    && encoded (ALoadIdx 64 (D 0) (X 1) (X 2)) 0xfc627820
    && encoded (AStoreIdx 64 (D 31) SP XZR) 0xfc3f7bff
    && L.all invalid [ALoadIdx 32 (D 0) (X 1) (X 2), AStoreIdx 64 (D 1) (X 18) XZR, ALoadIdx 64 (D 1) SP (X 18)]
    && encoded (ACCmp (X 5) (X 4) 2 CNE) 0xfa4410a2
    && L.all invalid [ALoadIdx 64 (X 0) XZR (X 1), AStoreIdx 64 (X 0) (X 1) SP, ALoadIdx 64 (W 0) (X 1) (X 2), ACCmp SP (X 0) 2 CNE, ACCmp (X 1) (X 2) 16 CNE]
    && checkIndexedSlots
    then do
      L.mapM_ verify [0, 1, 2, 3, 4]
      L.mapM_ (checkDoubleAccess True) [0, 1, 2, 3, 4, 5]
      L.mapM_ (checkDoubleAccess False) [0, 1, 2, 3, 4, 5]
    else panic "invalid scaled address or conditional compare encoding"

-- #702 Stage 3B: Volatile LF64 private dual-return fixtures & 4-target checks.
dualFPPrivateDecls :: String -> Maybe [LowType]
dualFPPrivateDecls sym =
  L.lookup
    eqString
    sym
    [ ("mlf.s3b.gg", [LGc, LGc]),
      ("mlf.s3b.ig", [LI64, LGc]),
      ("mlf.s3b.gi", [LGc, LI64]),
      ("mlf.s3b.ii", [LI64, LI64]),
      ("mlf.s3b.gf", [LGc, LF64]),
      ("mlf.s3b.fg", [LF64, LGc]),
      ("mlf.s3b.if", [LI64, LF64]),
      ("mlf.s3b.fi", [LF64, LI64]),
      ("mlf.s3b.ff", [LF64, LF64]),
      ("mlf.s3b.swap_ff", [LF64, LF64]),
      ("mlf.s3b.lit_ff", [LF64, LF64]),
      ("mlf.s3b.spill_ff", [LF64, LF64]),
      ("mlf.s3b.tail_true_ff", [LF64, LF64]),
      ("mlf.s3b.tail_alloca_ff", [LF64, LF64]),
      ("mlf.s3b.tail_args_ff", [LF64, LF64]),
      ("mlf.s3b.many_args_ff", [LF64, LF64])
    ]

dualFPFixture :: [LowFunction]
dualFPFixture =
  let negZero = shiftLInt 1 63
      negInf = orInt negZero 0x7ff0000000000000
      wGG = LowFunction "mlf.s3b.gg" False [(0, LGc), (1, LGc)] [LGc, LGc] [LowBlock 0 [] [] (LRet [LReg 1, LReg 0])]
      wIG = LowFunction "mlf.s3b.ig" False [(0, LI64), (1, LGc)] [LI64, LGc] [LowBlock 0 [] [LBin 2 LI64 LAdd (LReg 0) (LImm 11)] (LRet [LReg 2, LReg 1])]
      wGI = LowFunction "mlf.s3b.gi" False [(0, LGc), (1, LI64)] [LGc, LI64] [LowBlock 0 [] [LBin 2 LI64 LAdd (LReg 1) (LImm 13)] (LRet [LReg 0, LReg 2])]
      wII = LowFunction "mlf.s3b.ii" False [(0, LI64), (1, LI64)] [LI64, LI64] [LowBlock 0 [] [LBin 2 LI64 LAdd (LReg 0) (LImm 17), LBin 3 LI64 LAdd (LReg 1) (LImm 19)] (LRet [LReg 2, LReg 3])]
      wGF = LowFunction "mlf.s3b.gf" False [(0, LGc), (1, LF64)] [LGc, LF64] [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
      wFG = LowFunction "mlf.s3b.fg" False [(0, LF64), (1, LGc)] [LF64, LGc] [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
      wIF = LowFunction "mlf.s3b.if" False [(0, LI64), (1, LF64)] [LI64, LF64] [LowBlock 0 [] [LBin 2 LI64 LAdd (LReg 0) (LImm 23)] (LRet [LReg 2, LReg 1])]
      wFI = LowFunction "mlf.s3b.fi" False [(0, LF64), (1, LI64)] [LF64, LI64] [LowBlock 0 [] [LBin 2 LI64 LAdd (LReg 1) (LImm 29)] (LRet [LReg 0, LReg 2])]
      wFF = LowFunction "mlf.s3b.ff" False [(0, LF64), (1, LF64)] [LF64, LF64] [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
      wSwapFF = LowFunction "mlf.s3b.swap_ff" False [(0, LF64), (1, LF64)] [LF64, LF64] [LowBlock 0 [] [] (LRet [LReg 1, LReg 0])]
      wLitFF =
        LowFunction
          "mlf.s3b.lit_ff"
          False
          [(0, LI64)]
          [LF64, LF64]
          [ LowBlock 0 [] [LCmp 1 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock 1 [] [] (LRet [LBits 0, LBits negZero]),
            LowBlock 2 [] [LCmp 2 LI64 LEq (LReg 0) (LImm 1)] (LBranch (LReg 2) (LowEdge 3 []) (LowEdge 4 [])),
            LowBlock 3 [] [] (LRet [LBits (doubleToBits 1.0), LBits (orInt negZero (doubleToBits 0.125))]),
            LowBlock 4 [] [LCmp 3 LI64 LEq (LReg 0) (LImm 2)] (LBranch (LReg 3) (LowEdge 5 []) (LowEdge 6 [])),
            LowBlock 5 [] [] (LRet [LBits (doubleToBits 31.0), LBits (doubleToBits 32.0)]),
            LowBlock 6 [] [LCmp 4 LI64 LEq (LReg 0) (LImm 3)] (LBranch (LReg 4) (LowEdge 7 []) (LowEdge 8 [])),
            LowBlock 7 [] [] (LRet [LBits 0x3ff0000000000001, LBits 1]),
            LowBlock 8 [] [LCmp 5 LI64 LEq (LReg 0) (LImm 4)] (LBranch (LReg 5) (LowEdge 9 []) (LowEdge 10 [])),
            LowBlock 9 [] [] (LRet [LBits 0x000fffffffffffff, LBits 0x7ff0000000000000]),
            LowBlock 10 [] [] (LRet [LBits negInf, LBits 0x7ff8000000003c51])
          ]
      spillLoads = L.map (\i -> LLoad (10 + i) LF64 (LReg 0) (8 * i)) (L.range 0 15)
      wSpillFF =
        LowFunction
          "mlf.s3b.spill_ff"
          False
          [(0, LPtr)]
          [LF64, LF64]
          [ LowBlock
              0
              []
              ( L.concat
                  [ spillLoads,
                    [LCall [(30, LF64), (31, LF64)] (LSymbol "mlf.s3b.swap_ff") [(LF64, LReg 10), (LF64, LReg 11)]],
                    [LBin 32 LF64 LFAdd (LReg 30) (LReg 24), LBin 33 LF64 LFAdd (LReg 31) (LReg 25)]
                  ]
              )
              (LRet [LReg 32, LReg 33])
          ]
      wManyArgsFF =
        LowFunction
          "mlf.s3b.many_args_ff"
          False
          (L.map (\i -> (i, LF64)) (L.range 0 9))
          [LF64, LF64]
          [LowBlock 0 [] [] (LRet [LReg 8, LReg 9])]
      wTailTrueFF =
        LowFunction
          "mlf.s3b.tail_true_ff"
          False
          [(0, LF64), (1, LF64)]
          [LF64, LF64]
          [LowBlock 0 [] [] (LTail (LSymbol "mlf.s3b.swap_ff") [(LF64, LReg 0), (LF64, LReg 1)])]
      wTailAllocaFF =
        LowFunction
          "mlf.s3b.tail_alloca_ff"
          False
          [(0, LF64), (1, LF64)]
          [LF64, LF64]
          [ LowBlock
              0
              []
              [LAlloca 10 32 16, LStore LF64 (LReg 0) (LReg 10) 0]
              (LTail (LSymbol "mlf.s3b.swap_ff") [(LF64, LReg 0), (LF64, LReg 1)])
          ]
      wTailArgsFF =
        LowFunction
          "mlf.s3b.tail_args_ff"
          False
          [(0, LF64), (1, LF64)]
          [LF64, LF64]
          [ LowBlock
              0
              []
              []
              ( LTail
                  (LSymbol "mlf.s3b.many_args_ff")
                  [ (LF64, LReg 0),
                    (LF64, LReg 1),
                    (LF64, LReg 0),
                    (LF64, LReg 1),
                    (LF64, LReg 0),
                    (LF64, LReg 1),
                    (LF64, LReg 0),
                    (LF64, LReg 1),
                    (LF64, LReg 1),
                    (LF64, LReg 0)
                  ]
              )
          ]
      storeBits base slot ty reg = [LStore ty (LReg reg) (LReg base) (8 * slot)]
      cNine =
        LowFunction
          "dualNineShapes"
          True
          [(0, LPtr), (1, LGc), (2, LGc), (3, LI64), (4, LI64), (5, LF64), (6, LF64)]
          [LI64]
          [ LowBlock
              0
              []
              ( L.concat
                  [ [LCall [(10, LGc), (11, LGc)] (LSymbol "mlf.s3b.gg") [(LGc, LReg 1), (LGc, LReg 2)]],
                    storeBits 0 0 LGc 10,
                    storeBits 0 1 LGc 11,
                    [LCall [(12, LI64), (13, LGc)] (LSymbol "mlf.s3b.ig") [(LI64, LReg 3), (LGc, LReg 1)]],
                    storeBits 0 2 LI64 12,
                    storeBits 0 3 LGc 13,
                    [LCall [(14, LGc), (15, LI64)] (LSymbol "mlf.s3b.gi") [(LGc, LReg 2), (LI64, LReg 4)]],
                    storeBits 0 4 LGc 14,
                    storeBits 0 5 LI64 15,
                    [LCall [(16, LI64), (17, LI64)] (LSymbol "mlf.s3b.ii") [(LI64, LReg 3), (LI64, LReg 4)]],
                    storeBits 0 6 LI64 16,
                    storeBits 0 7 LI64 17,
                    [LCall [(18, LGc), (19, LF64)] (LSymbol "mlf.s3b.gf") [(LGc, LReg 1), (LF64, LReg 5)]],
                    storeBits 0 8 LGc 18,
                    storeBits 0 9 LF64 19,
                    [LCall [(20, LF64), (21, LGc)] (LSymbol "mlf.s3b.fg") [(LF64, LReg 6), (LGc, LReg 2)]],
                    storeBits 0 10 LF64 20,
                    storeBits 0 11 LGc 21,
                    [LCall [(22, LI64), (23, LF64)] (LSymbol "mlf.s3b.if") [(LI64, LReg 3), (LF64, LReg 5)]],
                    storeBits 0 12 LI64 22,
                    storeBits 0 13 LF64 23,
                    [LCall [(24, LF64), (25, LI64)] (LSymbol "mlf.s3b.fi") [(LF64, LReg 6), (LI64, LReg 4)]],
                    storeBits 0 14 LF64 24,
                    storeBits 0 15 LI64 25,
                    [LCall [(26, LF64), (27, LF64)] (LSymbol "mlf.s3b.ff") [(LF64, LReg 5), (LF64, LReg 6)]],
                    storeBits 0 16 LF64 26,
                    storeBits 0 17 LF64 27
                  ]
              )
              (LRet [LImm 18])
          ]
      cSwapFF =
        LowFunction
          "dualSwapFF"
          True
          [(0, LF64), (1, LF64), (2, LPtr)]
          [LI64]
          [ LowBlock
              0
              []
              ( L.concat
                  [ [ LCall [(3, LF64), (4, LF64)] (LSymbol "mlf.s3b.swap_ff") [(LF64, LReg 0), (LF64, LReg 1)],
                      LCall [(5, LF64), (6, LF64)] (LSymbol "mlf.s3b.swap_ff") [(LF64, LReg 3), (LF64, LReg 4)]
                    ],
                    storeBits 2 0 LF64 3,
                    storeBits 2 1 LF64 4,
                    storeBits 2 2 LF64 5,
                    storeBits 2 3 LF64 6
                  ]
              )
              (LRet [LImm 4])
          ]
      cLitFF =
        LowFunction
          "dualLitFF"
          True
          [(0, LI64), (1, LPtr)]
          [LI64]
          [ LowBlock
              0
              []
              ( L.concat
                  [ [LCall [(2, LF64), (3, LF64)] (LSymbol "mlf.s3b.lit_ff") [(LI64, LReg 0)]],
                    storeBits 1 0 LF64 2,
                    storeBits 1 1 LF64 3
                  ]
              )
              (LRet [LImm 2])
          ]
      cSpillFF =
        let storeLive = L.concatMap (\i -> storeBits 1 i LF64 (10 + i)) (L.range 0 15)
         in LowFunction
              "dualSpillFF"
              True
              [(0, LPtr), (1, LPtr)]
              [LI64]
              [ LowBlock
                  0
                  []
                  ( L.concat
                      [ spillLoads,
                        [LCall [(30, LF64), (31, LF64)] (LSymbol "mlf.s3b.spill_ff") [(LPtr, LReg 0)]],
                        storeLive,
                        storeBits 1 16 LF64 30,
                        storeBits 1 17 LF64 31
                      ]
                  )
                  (LRet [LImm 18])
              ]
      cDeferFF =
        LowFunction
          "dualDeferFF"
          True
          [(0, LPtr), (1, LF64), (2, LF64), (3, LF64), (4, LI64)]
          [LF64]
          [ LowBlock 0 [] [LCmp 5 LI64 LEq (LReg 4) (LImm 0)] (LBranch (LReg 5) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock
              1
              []
              ( L.concat
                  [ [LCall [(6, LF64), (7, LF64)] (LSymbol "mlf.s3b.swap_ff") [(LF64, LReg 2), (LF64, LReg 1)]],
                    storeBits 0 0 LF64 1,
                    storeBits 0 1 LF64 2,
                    storeBits 0 2 LF64 3,
                    storeBits 0 3 LF64 6,
                    storeBits 0 4 LF64 7
                  ]
              )
              (LRet [LReg 6]),
            LowBlock 2 [] [] (LRet [LReg 1])
          ]
      cDeferGcF =
        LowFunction
          "dualDeferGcF"
          True
          [(0, LPtr), (1, LGc), (2, LF64), (3, LF64), (4, LI64)]
          [LF64]
          [ LowBlock 0 [] [LCmp 5 LI64 LEq (LReg 4) (LImm 0)] (LBranch (LReg 5) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock
              1
              []
              ( L.concat
                  [ [LCall [(6, LGc), (7, LF64)] (LSymbol "mlf.s3b.gf") [(LGc, LReg 1), (LF64, LReg 3)]],
                    storeBits 0 0 LGc 6,
                    storeBits 0 1 LF64 2,
                    storeBits 0 2 LF64 3,
                    storeBits 0 3 LF64 7
                  ]
              )
              (LRet [LReg 7]),
            LowBlock 2 [] [] (LRet [LReg 2])
          ]
      cColdMix =
        LowFunction
          "dualColdSaveMix"
          True
          [(0, LPtr), (1, LF64), (2, LF64), (3, LF64), (4, LI64)]
          [LF64]
          [ LowBlock
              0
              []
              [LAlloca 20 528 16, LStore LF64 (LReg 1) (LReg 20) 0, LCmp 5 LI64 LEq (LReg 4) (LImm 0)]
              (LBranch (LReg 5) (LowEdge 1 []) (LowEdge 2 [])),
            LowBlock
              1
              []
              ( L.concat
                  [ [ LCall [(6, LF64), (7, LF64)] (LSymbol "mlf.s3b.swap_ff") [(LF64, LReg 2), (LF64, LReg 1)],
                      LCall [(8, LF64)] (LSymbol "mlf_lt_int") [(LF64, LReg 6), (LF64, LReg 3)]
                    ],
                    storeBits 0 0 LF64 1,
                    storeBits 0 1 LF64 2,
                    storeBits 0 2 LF64 3,
                    storeBits 0 3 LF64 6,
                    storeBits 0 4 LF64 7,
                    storeBits 0 5 LF64 8
                  ]
              )
              (LRet [LReg 7]),
            LowBlock 2 [] [] (LRet [LReg 1])
          ]
      cTails =
        LowFunction
          "dualTailChecks"
          True
          [(0, LF64), (1, LF64), (2, LPtr)]
          [LI64]
          [ LowBlock
              0
              []
              ( L.concat
                  [ [ LCall [(3, LF64), (4, LF64)] (LSymbol "mlf.s3b.tail_true_ff") [(LF64, LReg 0), (LF64, LReg 1)],
                      LCall [(5, LF64), (6, LF64)] (LSymbol "mlf.s3b.tail_alloca_ff") [(LF64, LReg 0), (LF64, LReg 1)],
                      LCall [(7, LF64), (8, LF64)] (LSymbol "mlf.s3b.tail_args_ff") [(LF64, LReg 0), (LF64, LReg 1)]
                    ],
                    storeBits 2 0 LF64 3,
                    storeBits 2 1 LF64 4,
                    storeBits 2 2 LF64 5,
                    storeBits 2 3 LF64 6,
                    storeBits 2 4 LF64 7,
                    storeBits 2 5 LF64 8
                  ]
              )
              (LRet [LImm 6])
          ]
   in [ wGG,
        wIG,
        wGI,
        wII,
        wGF,
        wFG,
        wIF,
        wFI,
        wFF,
        wSwapFF,
        wLitFF,
        wSpillFF,
        wManyArgsFF,
        wTailTrueFF,
        wTailAllocaFF,
        wTailArgsFF,
        cNine,
        cSwapFF,
        cLitFF,
        cSpillFF,
        cDeferFF,
        cDeferGcF,
        cColdMix,
        cTails
      ]

emitDualOne :: Object -> LowFunction -> Either String Object
emitDualOne obj fn@(LowFunction name visible _ _ _) =
  case lowerPositionedWith Frame.DarwinArm64ABI (V.StrictReturns dualFPPrivateDecls) fn of
    Left err -> Left err
    Right code -> addPositioned name (if visible then Exported else Local) code obj

emitDualOneElf :: ELF.Object -> LowFunction -> Either String ELF.Object
emitDualOneElf obj fn@(LowFunction name visible _ _ _) =
  case lowerPositionedWith Frame.LinuxAAPCS64 (V.StrictReturns dualFPPrivateDecls) fn of
    Left err -> Left err
    Right code -> ELF.addPositioned name (if visible then Exported else Local) code obj

emitDualOneX86Elf :: ELF.X86_64Object -> LowFunction -> Either String ELF.X86_64Object
emitDualOneX86Elf obj fn@(LowFunction name visible _ _ _) =
  case X86Lower.lowerPositioned X64.ABISysV64 dualFPPrivateDecls fn of
    Left err -> Left err
    Right code -> ELF.addX86_64Positioned name (if visible then Exported else Local) code obj

emitDualOneX86Coff :: COFF.X86_64Object -> LowFunction -> Either String COFF.X86_64Object
emitDualOneX86Coff obj fn@(LowFunction name visible _ _ _) =
  case X86Lower.lowerPositioned X64.ABIWin64 dualFPPrivateDecls fn of
    Left err -> Left err
    Right code -> COFF.addX86_64Positioned name (if visible then Exported else Local) code obj

checkStage3bDualFP :: IO ()
checkStage3bDualFP = do
  let armPol = V.StrictReturns dualFPPrivateDecls
      x64Pol = X86Verify.StrictReturns dualFPPrivateDecls
      sigEntries =
        L.map (\(LowFunction nm _ ps rs _) -> (nm, NativeRuntime.Signature (L.map L.snd ps) rs)) dualFPFixture
      sigMap = Map.fromList compareString (("mlf_lt_int", NativeRuntime.Signature [LF64, LF64] [LF64]) : sigEntries)
      lookupSig nm = case Map.lookup compareString nm sigMap of
        Just s -> Just s
        Nothing -> NativeRuntime.runtimeSignature nm
      verifyOne fn@(LowFunction nm _ _ _ _) =
        case NativeVerify.verifyLowWithPolicy True lookupSig fn of
          Left err -> panic ("Stage 3B Native.Verify failed for " ++ nm ++ ": " ++ err)
          Right () ->
            case lowerPositionedWith Frame.DarwinArm64ABI armPol fn of
              Left err -> panic ("Stage 3B DarwinArm64 lowering failed for " ++ nm ++ ": " ++ err)
              Right _ -> case lowerPositionedWith Frame.LinuxAAPCS64 armPol fn of
                Left err -> panic ("Stage 3B LinuxAAPCS64 lowering failed for " ++ nm ++ ": " ++ err)
                Right _ -> case X86Lower.lowerPositioned X64.ABISysV64 dualFPPrivateDecls fn of
                  Left err -> panic ("Stage 3B SysV64 lowering failed for " ++ nm ++ ": " ++ err)
                  Right _ -> case X86Lower.lowerPositioned X64.ABIWin64 dualFPPrivateDecls fn of
                    Left err -> panic ("Stage 3B Win64 lowering failed for " ++ nm ++ ": " ++ err)
                    Right _ -> ioReturn ()
  L.mapM_ verifyOne dualFPFixture
  -- Verify Arm64 2-cycle D0<->D1 swap uses X17 FMOV, true tail emits ABTail, demoted tails emit ABL+ARet.
  let findFn nm = case L.filter (\(LowFunction n _ _ _ _) -> eqString n nm) dualFPFixture of
        f : _ -> f
        [] -> panic ("missing fixture " ++ nm)
      armStream fn = case lowerPositionedWith Frame.LinuxAAPCS64 armPol fn of
        Left err -> panic err
        Right p -> F.stream p
      swapOps = armStream (findFn "mlf.s3b.swap_ff")
      hasX17Swap = L.any (\i -> case i of AFMov (X 17) (D 0) -> True; _ -> False) swapOps
      trueTailOps = armStream (findFn "mlf.s3b.tail_true_ff")
      hasTrueTail =
        L.any (\i -> case i of ABTail s -> eqString s "mlf.s3b.swap_ff"; _ -> False) trueTailOps
          && L.not (L.any (\i -> case i of ABL _ -> True; _ -> False) trueTailOps)
      allocaTailOps = armStream (findFn "mlf.s3b.tail_alloca_ff")
      argsTailOps = armStream (findFn "mlf.s3b.tail_args_ff")
      isDemoted ops target =
        L.any (\i -> case i of ABL s -> eqString s target; _ -> False) ops
          && L.any (\i -> case i of ARet -> True; _ -> False) ops
  if hasX17Swap && hasTrueTail && isDemoted allocaTailOps "mlf.s3b.swap_ff" && isDemoted argsTailOps "mlf.s3b.many_args_ff"
    then ioReturn ()
    else panic "Stage 3B Arm64 swap/tail instruction check failed"
  -- Verify Arm64 DeferSingle transient FP save mask /= 0 for dualDeferFF & dualDeferGcF,
  -- and cold-call FP caller-save mask /= 0 for dualColdSaveMix.
  let armDeferOk fn = case Select.selectFunction fn of
        Right m -> case assignMachineWith Frame.DarwinArm64ABI armPol m of
          Right (Assigned _ (Plan _ normal _ transient)) ->
            Frame.frameSize normal
              == 0
              && case IM.lookup 1 transient of
                Just [tmp] -> case Frame.frameFP tmp of
                  LS.FPSaves _ mask _ -> mask /= 0
                _ -> False
          _ -> False
        Left _ -> False
      armColdOk fn = case Select.selectFunction fn of
        Right m -> case assignMachineWith Frame.DarwinArm64ABI armPol m of
          Right (Assigned _ (Plan _ normal _ transient)) ->
            IM.null transient
              && case Frame.frameFP normal of
                LS.FPSaves _ _ masks -> case IM.lookup 1 masks of
                  Just [0, m1] -> m1 /= 0
                  _ -> False
          _ -> False
        Left _ -> False
      x64ColdOk cc fn = case X86Select.selectFunction fn of
        Right m -> case X86Lower.assignMachineWith cc x64Pol m of
          Right (X86Lower.Assigned _ (X86Lower.Plan _ normal _ transient)) ->
            IM.null transient
              && case X86Frame.frameFP normal of
                LS.FPSaves _ _ masks -> case IM.lookup 1 masks of
                  Just [0, m1] -> m1 /= 0
                  _ -> False
          _ -> False
        Left _ -> False
  if armDeferOk (findFn "dualDeferFF")
    && armDeferOk (findFn "dualDeferGcF")
    && armColdOk (findFn "dualColdSaveMix")
    && x64ColdOk X64.ABISysV64 (findFn "dualColdSaveMix")
    && x64ColdOk X64.ABIWin64 (findFn "dualColdSaveMix")
    then ioReturn ()
    else panic "Stage 3B Defer/cold FP save plan check failed"
  -- Verify MSM1 stackmaps across all 4 ABIs for [LGc, LF64], [LF64, LGc], and [LF64, LF64]
  -- crossing mlf_gc_collect: LGc enters gc_bitmap, LF64 stays strictly out of gc/ptr bitmaps.
  let smGcF =
        LowFunction
          "s3b_sm_gf"
          True
          [(0, LGc), (1, LF64)]
          [LGc]
          [ LowBlock
              0
              []
              [ LCall [(3, LGc), (4, LF64)] (LSymbol "mlf.s3b.gf") [(LGc, LReg 0), (LF64, LReg 1)],
                LCall [] (LSymbol "mlf_gc_collect") [],
                LUnary 5 LI64 (LBitcast LF64) (LReg 4),
                LCmp 6 LI64 LNe (LReg 5) (LImm 0),
                LSelect 7 LGc (LReg 6) (LReg 3) (LImm 1)
              ]
              (LRet [LReg 7])
          ]
      smFGc =
        LowFunction
          "s3b_sm_fg"
          True
          [(0, LF64), (1, LGc)]
          [LGc]
          [ LowBlock
              0
              []
              [ LCall [(3, LF64), (4, LGc)] (LSymbol "mlf.s3b.fg") [(LF64, LReg 0), (LGc, LReg 1)],
                LCall [] (LSymbol "mlf_gc_collect") [],
                LUnary 5 LI64 (LBitcast LF64) (LReg 3),
                LCmp 6 LI64 LNe (LReg 5) (LImm 0),
                LSelect 7 LGc (LReg 6) (LReg 4) (LImm 1)
              ]
              (LRet [LReg 7])
          ]
      smFF =
        LowFunction
          "s3b_sm_ff"
          True
          [(0, LF64), (1, LF64)]
          [LF64]
          [ LowBlock
              0
              []
              [ LCall [(3, LF64), (4, LF64)] (LSymbol "mlf.s3b.ff") [(LF64, LReg 0), (LF64, LReg 1)],
                LCall [] (LSymbol "mlf_gc_collect") [],
                LBin 5 LF64 LFAdd (LReg 3) (LReg 4)
              ]
              (LRet [LReg 5])
          ]
      checkFnMap wantGc nm smAbi fnMap = do
        encoded <- SM.encodeStackMapSection smAbi (SM.addFunctionStackMap fnMap SM.emptyStackMapSection)
        case encoded of
          Left err -> panic ("Stage 3B MSM1 encode failed " ++ nm ++ ": " ++ err)
          Right _ -> case fnMap of
            SM.FunctionStackMap _ _ _ _ _ _ _ [_, SM.CallSiteRecord _ (SM.CallSiteDesc _ _ _ _ _ gcM ptrM gcSlots ptrSlots _)] ->
              if popCountInt gcM + L.length gcSlots == wantGc && ptrM == 0 && L.null ptrSlots
                then ioReturn ()
                else panic ("Stage 3B MSM1 root count mismatch for " ++ nm)
            _ -> panic ("Stage 3B expected 2 sites for " ++ nm)
      checkSmRoots wantGc fn@(LowFunction nm _ _ _ _) = do
        let inp = SM.ordinaryInput fn
            checkArm abi smAbi = case lowerInput abi armPol inp of
              Left err -> panic ("SM Arm64 lower failed " ++ nm ++ ": " ++ err)
              Right pos -> case F.encodePositionedWithStackMap nm F.emptyCode pos of
                Left err -> panic err
                Right (_, Nothing) -> panic ("missing Arm64 stackmap " ++ nm)
                Right (_, Just fnMap) -> checkFnMap wantGc nm smAbi fnMap
            checkX86 cc smAbi = case X86Lower.lowerInput cc x64Pol inp of
              Left err -> panic ("SM X86 lower failed " ++ nm ++ ": " ++ err)
              Right pos -> case X86Fixup.encodePositionedWithStackMap nm X86Fixup.emptyCode pos of
                Left err -> panic err
                Right (_, Nothing) -> panic ("missing X86 stackmap " ++ nm)
                Right (_, Just fnMap) -> checkFnMap wantGc nm smAbi fnMap
        checkArm Frame.DarwinArm64ABI SM.smAbiDarwinArm64
        checkArm Frame.LinuxAAPCS64 SM.smAbiLinuxAapcs64
        checkX86 X64.ABISysV64 SM.smAbiSysV64
        checkX86 X64.ABIWin64 SM.smAbiWin64
  checkSmRoots 1 smGcF
  checkSmRoots 1 smFGc
  checkSmRoots 0 smFF

main :: IO ()
main = do
  checkIndexed
  if checkDivPlans then ioReturn () else panic "signed division plan or hardware fallback"
  if checkHighMultiply then ioReturn () else panic "SMulH operand validation"
  if checkDivTemps then ioReturn () else panic "signed division temporary supply"
  if checkFPWords then ioReturn () else panic "FP immediate encoding"
  if checkFPSpills then ioReturn () else panic "FP spill reuse or ordered branch"
  if checkFPLiterals then ioReturn () else panic "FP constant live range"
  argc <- getArgCount
  targetArg <- if argc > 0 then getArg 0 else ioReturn ""
  if codegen6A2Checks && spillReuseChecks && largeArgStackCheck && abiOffsetChecks && tailChecks && indirectCheck && loopFrame && shrinkWrapChecks && prB3d2Checks && invalidMachine && longBranch && pairChecks && copyChecks && threadChecks && positionChecks
    then ioReturn ()
    else panic "machine validation or branch layout"
  checkPrB3e3HotCold
  checkProfile
  checkDense
  checkPreseededUndefined
  checkTouchTableCountGuard
  checkFPPlans
  checkStackMapContracts
  checkStage3bDualFP
  let funcs = L.concat [fixture, fpFixture, IntegerMatrix.integerMatrix]
  if eqString targetArg "aarch64-unknown-linux-gnu"
    then case L.bindEither (L.bindEither (L.bindEither (L.foldEither emitOneElf ELF.emptyObject funcs) (\o -> L.foldEither emitDualOneElf o dualFPFixture)) (ELF.addFunction "testFPWords" Exported (L.append (L.concatMap (\(n, _) -> LowerMoves.constant (D 0) n) fpWords) [ARet]))) (ELF.addFunction "testDPairs" Exported [AStpPre (D 8) (D 9) SP (0 - 32), AStp (D 8) (D 9) SP 16, ALdp (D 8) (D 9) SP 16, ALdpPost (D 8) (D 9) SP 32, ARet]) of
      Left err -> panic err
      Right obj -> do
        result <- ELF.writeObject "generated.o" obj
        case result of
          Left err -> panic err
          Right () -> ioReturn ()
    else
      if eqString targetArg "x86_64-unknown-linux-gnu"
        then case L.bindEither (L.foldEither emitOneX86Elf ELF.emptyX86_64Object funcs) (\o -> L.foldEither emitDualOneX86Elf o dualFPFixture) of
          Left err -> panic err
          Right obj -> do
            result <- ELF.writeX86_64Object "generated.o" obj
            case result of
              Left err -> panic err
              Right () -> ioReturn ()
        else
          if eqString targetArg "x86_64-pc-windows-gnu"
            then case L.bindEither (L.foldEither emitOneX86Coff COFF.emptyX86_64Object (L.concat [win64Fixture, fpFixture, IntegerMatrix.integerMatrix])) (\o -> L.foldEither emitDualOneX86Coff o dualFPFixture) of
              Left err -> panic err
              Right obj -> do
                result <- COFF.writeX86_64Object "generated.o" obj
                case result of
                  Left err -> panic err
                  Right () -> ioReturn ()
            else case L.bindEither (L.foldEither emitOne emptyObject funcs) (\o -> L.foldEither emitDualOne o dualFPFixture) of
              Left err -> panic err
              Right obj -> do
                result <- writeObject "generated.o" obj
                case result of
                  Left err -> panic err
                  Right () -> ioReturn ()
