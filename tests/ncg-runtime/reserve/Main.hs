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

import qualified Bootstrap.NCG as NCG
import qualified Bootstrap.NCG.Arm64.Frame as Frame
import qualified Bootstrap.NCG.Arm64.Lower as A
import qualified Bootstrap.NCG.MachO as O
import qualified Bootstrap.NCG.MachineVerify as ArmVerify
import Bootstrap.NCG.Object
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Specialize as I
import qualified Bootstrap.Native.Verify as V
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- The copies separate the individual allocations during specialization.
-- Selection discards the aliases, leaving a straight-line chain with
-- six capacity tests and six real failure edges. Use different tags
-- in each function so both code and symbols depend on the input.
job :: Int -> LowFunction
job n =
  let alloc i =
        [ H.helperCall (2 * i + 1) "mlf.construct.1" [LImm (n + i), LReg (2 * i)],
          LCopy (2 * i + 2) LGc (LReg (2 * i + 1))
        ]
   in LowFunction
        ("worker_" ++ showInt n)
        True
        [(0, LGc)]
        [LGc]
        [LowBlock 0 [] (L.concatMap alloc [0, 1, 2, 3, 4, 5]) (LRet [LReg 12])]

emit :: O.Object -> Int -> Either String O.Object
emit obj n = do
  let fn = job n
      optimized = I.specialize fn
  V.verifyLow H.helperSignature fn
  V.verifyLow H.helperSignature optimized
  code <- A.lowerInput Frame.DarwinArm64ABI ArmVerify.OptInPublicPair (NCG.specializedInput optimized)
  O.addPositioned (H.helperName fn) Exported code obj

main :: IO ()
main = do
  argument <- getArg 0
  let n = readInt argument
  if n < 1 || n > 100000
    then panic "expected a worker count between 1 and 100000"
    else case L.foldEither emit O.emptyObject (L.range 1 n) of
      Left msg -> panic msg
      Right obj -> do
        written <- O.writeObject "workers.o" obj
        case written of
          Left msg -> panic msg
          Right () -> ioReturn ()
