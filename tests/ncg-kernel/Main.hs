{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Main where

import qualified Bootstrap.NCG.Arm64.Lower as Lower
import qualified Bootstrap.NCG.Arm64.Select as Select
import Bootstrap.NCG.MachO
import qualified Bootstrap.NCG.Machine as Machine
import Bootstrap.NCG.Object
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Scalar as Scalar
import Bootstrap.Native.Verify
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Strict RuntimeIR for \x y -> if x < y then (x+1)*(y+2) else x-y.
expression :: IR.CoreExpr
expression =
  let a = XName 1 "x"
      b = XName 2 "y"
      x = IR.CVar a
      y = IR.CVar b
      binary p l r = IR.CApp (IR.CApp (IR.CPrim p) l) r
      test = binary PLtInt x y
      yes = binary PMulInt (binary PAddInt x (IR.CInt 1)) (binary PAddInt y (IR.CInt 2))
      no = binary PSubInt x y
   in IR.CLam a IR.RepInt (IR.CLam b IR.RepInt (IR.CApp (binary PIfThenElse test yes) no))

bad :: [LowFunction]
bad =
  let r = LReg 1
      n = LImm 1
      op = LCopy 1 LI64 n
      ret = LRet [r]
      block = LowBlock 0 []
      done code = [block code ret]
      asFunction = LowFunction "malformed" False [] [LI64]
      branch = LBranch n (LowEdge 1 []) (LowEdge 2 [])
      join = LJump (LowEdge 3 [])
   in L.map
        asFunction
        [ [],
          done [],
          done [op, op],
          done [LCopy 1 LI1 n],
          done [LCopy 1 LI64 r],
          done [LCall [(1, LI64)] (LSymbol "unknown") []],
          done [LCall [(1, LI64)] (LSymbol "mlf_run") []],
          [block [] (LJump (LowEdge 1 [n]))],
          [block [] (LJump (LowEdge 1 [])), LowBlock 1 [(1, LI64)] [] ret],
          [block [] branch, LowBlock 1 [] [op] join, LowBlock 2 [] [] join, LowBlock 3 [] [] ret],
          [block [] branch, LowBlock 1 [] [op] ret, LowBlock 1 [] [] ret],
          [block [] (LSwitch LI8 n [(1, LowEdge 0 []), (257, LowEdge 0 [])] (LowEdge 0 []))],
          [block [op] ret, LowBlock 1 [] [] ret],
          [block [] (LTail (LSymbol "mlf_force") [(LGc, n)])]
        ]

rejected :: LowFunction -> Bool
rejected fn = case verifyLow R.runtimeSignature fn of
  Left _ -> True
  Right _ -> False

compile :: Either String (Object, String)
compile = do
  fun <- Scalar.kernel "strictIntBranch" expression
  verifyLow R.runtimeSignature fun
  machine <- Select.selectFunction fun
  code <- Lower.lowerFunction fun
  obj <- addFunction "strictIntBranch" Exported code emptyObject
  let blocks = case fun of
        LowFunction _ _ _ _ body -> L.length body
      machineBlocks = case machine of
        Machine.MachineFunction _ _ _ body -> L.length body
  return (obj, "LowIR blocks " ++ showInt blocks ++ ", virtual blocks " ++ showInt machineBlocks ++ ", physical instructions " ++ showInt (L.length code))

main :: IO ()
main =
  if L.all rejected bad
    then case compile of
      Left msg -> panic msg
      Right (obj, stats) -> do
        putStrLn stats
        answer <- writeObject "kernel.o" obj
        case answer of
          Left msg -> panic msg
          Right () -> putStrLn "kernel written"
    else panic "accepted invalid LowIR"
