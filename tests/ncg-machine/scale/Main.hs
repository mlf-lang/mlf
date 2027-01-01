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

import qualified Bootstrap.NCG.Arm64.Alloc as A
import qualified Bootstrap.NCG.Arm64.Frame as Frame
import qualified Bootstrap.NCG.Arm64.Lower as Lower
import qualified Bootstrap.NCG.Arm64.Physical as P
import qualified Bootstrap.NCG.Arm64.Select as Select
import qualified Bootstrap.NCG.MachO as O
import qualified Bootstrap.NCG.Machine as M
import qualified Bootstrap.NCG.MachineVerify as V
import Bootstrap.NCG.Object
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- One small worker with a memory load, branch, two conditional calls,
-- an overflow check and three edge transfers. Vary the constants so
-- no stage can reuse the same worker from a previous iteration.
worker :: Bool -> Int -> LowFunction
worker loop n =
  let v = LReg
      k = LImm
      jump label = LowEdge label []
      name = "worker_" ++ showInt n
      finish =
        [ LBin 14 LI64 LLShr (v 13) (k 16),
          LBin 15 LI64 LAnd (v 14) (k 255),
          LBin 16 LI64 LXor (v 15) (v 2),
          LBin 17 LI64 LAdd (v 16) (v 0)
        ]
      -- The last block's self tail transfer preserves one input and
      -- changes the other. This exercises the incremental loop solver.
      suffix =
        if loop
          then
            [ LowBlock 5 [(13, LI64)] (L.append finish [LCmp 18 LI64 LEq (v 17) (k 0)]) (LBranch (v 18) (jump 6) (jump 7)),
              LowBlock 6 [] [] (LRet [v 17]),
              LowBlock 7 [] [] (LTail (LSymbol name) [(LI64, v 17), (LPtr, v 1)])
            ]
          else [LowBlock 5 [(13, LI64)] finish (LRet [v 17])]
   in LowFunction
        name
        True
        [(0, LI64), (1, LPtr)]
        [LI64]
        ( L.append
            [ LowBlock
                0
                []
                [ LLoad 2 LI64 (v 1) 8,
                  LBin 3 LI64 LAdd (v 2) (k n),
                  LBin 4 LI64 LAnd (v 3) (k 7),
                  LCmp 5 LI64 LEq (v 4) (k 0)
                ]
                (LBranch (v 5) (jump 1) (jump 2)),
              LowBlock
                1
                []
                [LCall [(6, LI64)] (LSymbol "applyPair") [(LI64, v 0), (LI64, v 3)]]
                (LJump (LowEdge 3 [v 6])),
              LowBlock
                2
                []
                [ LBin 7 LI64 LXor (v 3) (k 15),
                  LBin 8 LI64 LSub (v 7) (v 0)
                ]
                (LJump (LowEdge 3 [v 8])),
              LowBlock
                3
                [(9, LI64)]
                [LOverflow 10 11 LMul (v 9) (v 2)]
                (LBranch (v 11) (jump 4) (LowEdge 5 [v 10])),
              LowBlock
                4
                []
                [LCall [(12, LI64)] (LSymbol "fallback") [(LI64, v 0), (LI64, v 2)]]
                (LJump (LowEdge 5 [v 12]))
            ]
            suffix
        )

selected :: M.MachineFunction -> Int
selected (M.MachineFunction _ _ _ blocks) =
  L.foldlStrict (\count (M.MachineBlock _ body _) -> count + L.length body) 0 blocks

allocated :: A.Allocation -> Int
allocated (A.Allocation homes slots saved _) = A.foldRegs (\n _ _ -> n + 1) 0 homes + slots + popCountInt saved

measure :: String -> LowFunction -> Either String Int
measure mode low =
  if mode == "lower"
    then L.mapEither (L.foldlStrict (\n i -> n + P.instSize i) 0) (Lower.lowerFunction low)
    else case Select.selectFunction low of
      Left err -> Left err
      Right machine ->
        if mode == "select"
          then Right (selected machine)
          else
            if mode == "assigned"
              then case Lower.assignMachine machine of
                Left err -> Left err
                Right (Lower.Assigned _ (Lower.Plan alloc _ _ _)) -> Right (allocated alloc)
              else
                if mode == "allocate"
                  then Right (allocated (A.allocate machine))
                  else case V.verifyMachine machine of
                    Left err -> Left err
                    Right live ->
                      let alloc = A.allocateRanges live
                       in case V.verifyAllocation live alloc of
                            Left err -> Left err
                            Right () -> L.mapEither Frame.frameSize (Frame.buildFrame machine alloc)

run :: Bool -> Int -> String -> Int -> IO ()
run loop n mode total =
  if n == 0
    then printInt total
    else case measure mode (worker loop n) of
      Left err -> panic err
      Right count ->
        let next = total + count
         in seq next (run loop (n - 1) mode next)

generate :: Bool -> Int -> O.Object -> IO ()
generate loop n obj =
  if n == 0
    then do
      result <- O.writeObject "workers.o" obj
      case result of
        Left err -> panic err
        Right () -> printInt 0
    else case Lower.lowerPositioned (worker loop n) of
      Left err -> panic err
      Right code -> case O.addPositioned ("worker_" ++ showInt n) Exported code obj of
        Left err -> panic err
        Right next -> generate loop (n - 1) next

main :: IO ()
main = do
  count <- getArg 0
  first <- getArg 1
  let loop = first == "loop"
  mode <- if loop then getArg 2 else ioReturn first
  let n = readInt count
  if n < 1 || n > 100000
    then panic "count must be 1..100000"
    else
      if mode == "full"
        then generate loop n O.emptyObject
        else
          if mode == "lower" || mode == "assigned" || mode == "checked" || mode == "allocate" || mode == "select"
            then run loop n mode 0
            else panic "expected select, allocate, checked, assigned, lower or full"
