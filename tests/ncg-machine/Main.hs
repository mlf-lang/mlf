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
import qualified Bootstrap.NCG.Arm64.Alloc as A
import qualified Bootstrap.NCG.Arm64.AllocDense as Dense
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
import qualified Bootstrap.Native.Verify as NativeVerify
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
          Right (X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation _ 0 0) _ _ _)) -> True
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
                Right (X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation _ 0 saved) _ _ _)) ->
                  andInt saved (X86Alloc.bit 5) /= 0
                _ -> False
              winOk = case X86Lower.assignMachineWith X64.ABIWin64 (X86Verify.StrictReturns (\_ -> Nothing)) m of
                Right (X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation _ _ saved) _ _ _)) ->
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
                  Right (X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation homes _ _) _ _ _)) ->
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
          LBin 6 LPtr LAdd (LReg 1) (LImm 8192),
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
        let alloc = X86Alloc.Allocation (X86Alloc.Sparse (IM.fromList entries)) slots 0
            bytes = slots * 8 + (if remInt (slots * 8) 16 == 0 then 0 else 8)
            frame = X86Frame.Frame cc [] bytes 0 IM.empty 0 False
         in (frame, X86Moves.Env cc alloc frame Nothing)
      validPos cc fn = case X86Select.selectFunction fn of
        Left _ -> False
        Right m -> case X86Lower.assignMachineWith cc strictPol m of
          Left _ -> False
          Right assigned@(X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation _ _ saved) _ _ transient)) ->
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
                      Right assigned@(X86Lower.Assigned live (X86Lower.Plan _ (X86Frame.Frame _ _ _ _ offsets _ _) _ _)) ->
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
                Right assigned@(X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation homes _ _) _ _ tMap)) ->
                  case (IM.lookup 2 tMap, X86Alloc.lookupReg 3 homes, X86Lower.emitAssigned mfn assigned) of
                    (Just [X86Frame.Frame _ savedRegs _ _ _ _ _], Just (X86Alloc.GP resReg), Right pos) ->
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

commonFixture :: [LowFunction]
commonFixture =
  [ reverseEdge,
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
    let alloc = A.Allocation (A.Sparse IM.empty) 3 (A.bit 19)
        offsetExists table ok key value = case IM.lookup key table of
          Nothing -> False
          Just other -> ok && value == other
     in case (Frame.buildFrame machine alloc, Frame.buildPlanned Frame.General machine alloc) of
          (Right a@(Frame.Frame _ n base offsets incoming calls), Right b@(Frame.Frame _ m pos stack args lr)) ->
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
          let A.Allocation homes slots saved = A.allocateOrdered sorted crossed
              A.Allocation expected count mask = A.allocateRanges general
           in IS.size crossed
                == IS.size through
                && IS.null (IS.difference crossed through)
                && sameTable sameRange sparse compact
                && sameTable sameHome expected homes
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
      shared = A.Allocation (A.Sparse (IM.fromList [(1, A.GP 0), (2, A.GP 0)])) 0 0
      cross = A.Ranges (A.Sparse (IM.singleton 1 (A.Interval 0 8 False 1 0))) (IS.singleton 1)
      early = A.Allocation (A.Sparse (IM.singleton 1 (A.GP 7))) 0 0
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
      alloc = A.Allocation (A.Indexed 0 total (\_ -> Just (A.GP 19))) 0 0
      frame = Frame.Frame [] 64 0 IM.empty expectedBytes False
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
                                          (\r4 -> stReturn (r1 && r2 && L.not r3 && L.not r4))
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
              alloc@(X86Alloc.Allocation _ slots _) = X86Alloc.allocateRanges cc live
              verifyOk = L.not (L.isLeft (X86Verify.verifyAllocation cc live alloc))
              lowerOk = L.not (L.isLeft (X86Lower.lowerPositionedOptInPair cc threeWaves))
           in verifyOk && lowerOk && slots > 0 && slots <= 25
      waveArm64Ok = case Select.selectFunction threeWaves of
        Left _ -> False
        Right m ->
          let live = A.ranges m
              alloc@(A.Allocation _ slots _) = A.allocateRanges live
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
            alloc@(X86Alloc.Allocation homes slots _) = X86Alloc.allocateRanges X64.ABISysV64 live
         in L.not (L.isLeft (X86Verify.verifyAllocation X64.ABISysV64 live alloc))
              && slots
              == 2
              && isSpill 0 (X86Alloc.lookupReg 13 homes)
              && isSpill 1 (X86Alloc.lookupReg 14 homes)
              && isSpill 0 (X86Alloc.lookupReg 16 homes)
      retroArm64Ok =
        let ivs = retroIntervals 23
            live = A.Ranges (A.Sparse ivs) IS.empty
            alloc@(A.Allocation homes slots _) = A.allocateRanges live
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
            frame = X86Frame.Frame cc [] 24 0 IM.empty 0 False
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
        let alloc = X86Alloc.Allocation (X86Alloc.Sparse (IM.fromList [(0, X86Alloc.GP 0), (1, X86Alloc.GP 2), (2, X86Alloc.Spill 0)])) 1 0
            frame = X86Frame.Frame cc [] 8 0 IM.empty 0 False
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
          Right (X86Lower.Assigned _ (X86Lower.Plan (X86Alloc.Allocation _ slots saved) _ _ _)) ->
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
                          if fnFrame <= 0 || andInt fnFrame 15 /= 0 || (maxW >= 0 && maxW * 8 >= fnFrame)
                            then panic "stackmap inline slot exceeds frame_bytes"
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
                          gcCnt <- bitmapCount buf bitsOff gcWords
                          ptrCnt <- bitmapCount buf (bitsOff + gcWords * 4) ptrWords
                          maxGc <- bitmapMaxWord buf bitsOff gcWords baseW
                          maxPtr <- bitmapMaxWord buf (bitsOff + gcWords * 4) ptrWords baseW
                          let maxW = if maxGc > maxPtr then maxGc else maxPtr
                          if effFrame <= 0 || andInt effFrame 15 /= 0 || (maxW >= 0 && maxW * 8 >= effFrame)
                            then panic "stackmap overflow slot exceeds effFrame"
                            else decodeSites (idx + 1) retOff ((retOff, sFlags, effFrame, effSaved, effFlags, gcRm, ptrRm, gcCnt, ptrCnt, maxW) : rev)
            sites <- decodeSites 0 0 []
            ioReturn (fnSize, fnFlags, fnFrame, savedMask, sites)
      lowerOneX86 cc fn = case X86Lower.lowerPositioned cc (\_ -> Nothing) fn of
        Left err -> panic ("stackmap x86 lower failed: " ++ err)
        Right pos -> case fn of
          LowFunction name _ _ _ _ -> case X86Fixup.encodePositionedWithStackMap name X86Fixup.emptyCode pos of
            Left err -> panic ("stackmap x86 fixup failed: " ++ err)
            Right (_, Nothing) -> panic ("stackmap missing for " ++ name)
            Right (_, Just fnMap) -> SM.addFunctionStackMap fnMap SM.emptyStackMapSection
      lowerOneArm64 abi fn = case lowerPositionedFor abi fn of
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
  let s6Desc1 = SM.CallSiteDesc 4096 0x0100 True True False 0x0100 0 [16] []
      s6Desc2 = SM.CallSiteDesc 4096 0x0001 True True False 0x0001 0 [2048, 2056] []
      s6Fn = SM.FunctionStackMap "sm_arm64_ov_edge" 32 False True True 4096 0x0101 [SM.CallSiteRecord 12 s6Desc1, SM.CallSiteRecord 24 s6Desc2]
      s6Sec = SM.addFunctionStackMap s6Fn SM.emptyStackMapSection
  (_, _, _, _, s6Sites) <- decodeSingleUnit SM.smAbiDarwinArm64 s6Sec
  case s6Sites of
    [(12, fl1, 4096, 0x0101, _, 0x0100, 0, 1, 0, 2), (24, fl2, 4096, 0x0101, _, 0x0001, 0, 2, 0, 257)] ->
      if fl1 /= SM.siteFlagOverflow || fl2 /= SM.siteFlagOverflow
        then panic "stackmap scenario 6 Arm64 X27 / base_slot_word>255 overflow flags mismatch"
        else ioReturn ()
    _ -> panic "stackmap scenario 6 Arm64 X27 / base_slot_word>255 round-trip mismatch"

main :: IO ()
main = do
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
  checkStackMapContracts
  let funcs = L.append fixture IntegerMatrix.integerMatrix
  if eqString targetArg "aarch64-unknown-linux-gnu"
    then case L.foldEither emitOneElf ELF.emptyObject funcs of
      Left err -> panic err
      Right obj -> do
        result <- ELF.writeObject "generated.o" obj
        case result of
          Left err -> panic err
          Right () -> ioReturn ()
    else
      if eqString targetArg "x86_64-unknown-linux-gnu"
        then case L.foldEither emitOneX86Elf ELF.emptyX86_64Object funcs of
          Left err -> panic err
          Right obj -> do
            result <- ELF.writeX86_64Object "generated.o" obj
            case result of
              Left err -> panic err
              Right () -> ioReturn ()
        else
          if eqString targetArg "x86_64-pc-windows-gnu"
            then case L.foldEither emitOneX86Coff COFF.emptyX86_64Object (L.append win64Fixture IntegerMatrix.integerMatrix) of
              Left err -> panic err
              Right obj -> do
                result <- COFF.writeX86_64Object "generated.o" obj
                case result of
                  Left err -> panic err
                  Right () -> ioReturn ()
            else case L.foldEither emitOne emptyObject funcs of
              Left err -> panic err
              Right obj -> do
                result <- writeObject "generated.o" obj
                case result of
                  Left err -> panic err
                  Right () -> ioReturn ()
