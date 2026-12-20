-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module IntegerMatrix where

import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- The arithmetic families and divisor restrictions match the previous
-- bridge differential tests. These fixtures construct LowIR directly.
data Action = Compute LowBin | Test LowCmp

actions :: [Action]
actions =
  L.append
    (L.map Compute [LAdd, LSub, LMul, LAnd, LOr, LXor, LSDiv, LSRem, LShl, LLShr, LAShr])
    (L.map Test [LEq, LNe, LSLt, LSLe, LSGt, LSGe, LULt, LULe, LUGt, LUGe])

function :: String -> [LowInst] -> LowFunction
function name body =
  LowFunction name True [(0, LI64), (1, LI64)] [LI64] [LowBlock 0 [] body (LRet [LReg 8])]

one :: Int -> LowType -> Int -> Action -> LowFunction
one width ty index action =
  let initial =
        if width == 64
          then [LCopy 2 LI64 (LReg 0), LCopy 3 LI64 (LReg 1)]
          else [LUnary 2 ty (LTrunc LI64) (LReg 0), LUnary 3 ty (LTrunc LI64) (LReg 1)]
      finish =
        if width == 64
          then LCopy 8 LI64 (LReg 7)
          else LUnary 8 LI64 (LZExt ty) (LReg 7)
      body = case action of
        Test cmp ->
          [ LCmp 6 ty cmp (LReg 2) (LReg 3),
            LSelect 8 LI64 (LReg 6) (LImm 1337) (LImm (0 - 703))
          ]
        Compute op ->
          let emit v = [LBin 7 ty op (LReg 2) (LReg v), finish]
              divide = LBin 4 ty LOr (LReg 3) (LImm 1) : LBin 5 ty LAnd (LReg 4) (LImm 127) : emit 5
              shift = LBin 5 ty LAnd (LReg 3) (LImm (width - 1)) : emit 5
           in case op of
                LSDiv -> divide
                LSRem -> divide
                LShl -> shift
                LLShr -> shift
                LAShr -> shift
                _ -> emit 3
   in function ("alu" ++ showInt width ++ "_" ++ showInt index) (L.append initial body)

immediate :: Int -> LowBin -> [LowFunction]
immediate opIndex op =
  let shifts = [0, 1, 3, 8, 31, 63]
      extras = [0 - 1, 0 - 16, 0 - 29, 2147418112, shiftLInt 1 63]
      constants = if opIndex >= 4 then shifts else L.append shifts extras
      emit index n = function ("imm" ++ showInt opIndex ++ "_" ++ showInt index) [LBin 8 LI64 op (LReg 0) (LImm n)]
   in L.mapIndexed emit constants

integerMatrix :: [LowFunction]
integerMatrix =
  L.concat
    [ L.mapIndexed (one 8 LI8) actions,
      L.mapIndexed (one 16 LI16) actions,
      L.mapIndexed (one 32 LI32) actions,
      L.mapIndexed (one 64 LI64) actions,
      L.concat (L.mapIndexed immediate [LAnd, LOr, LXor, LMul, LShl, LLShr, LAShr])
    ]
