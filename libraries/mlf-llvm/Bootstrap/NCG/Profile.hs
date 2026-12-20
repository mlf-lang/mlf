-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Profile where

import qualified Bootstrap.Host as Host
import qualified Bootstrap.Map as M
import Bootstrap.NCG.Arm64.Profile (Measured (..), demandList, force)
import qualified Bootstrap.NCG.Arm64.Profile as Arm
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Lower as Lower
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Diagnostic runs explicitly pay for traversal at each lazy boundary.
-- Normal code generation never evaluates these counters or reads a clock.
labels :: [String]
labels = L.append ["force_prepared_ms", "workers_ms", "low_ms", "specialize_ms", "verify_ms", "encode_ms", "statics_ms", "object_ms"] Arm.labels

value :: LowValue -> ()
value x = case x of
  LReg r -> force r
  LImm n -> force n
  LBits bits -> force bits
  LSymbol name -> force (stringLength name)

bindings :: [(Int, LowType)] -> ()
bindings = demandList (\(n, t) -> seq n (force t))

args :: [(LowType, LowValue)] -> ()
args = demandList (\(t, x) -> seq t (value x))

op :: LowInst -> ()
op inst = case inst of
  LCopy r t x -> seq r (seq t (value x))
  LBin r t b x y -> seq r (seq t (seq b (seq (value x) (value y))))
  LCmp r t b x y -> seq r (seq t (seq b (seq (value x) (value y))))
  LSelect r t c x y -> seq r (seq t (seq (value c) (seq (value x) (value y))))
  LUnary r t u x -> seq r (seq t (seq u (value x)))
  LOverflow r flag b x y -> seq r (seq flag (seq b (seq (value x) (value y))))
  LLoad r t p off -> seq r (seq t (seq (value p) (force off)))
  LStore t x p off -> seq t (seq (value x) (seq (value p) (force off)))
  LAlloca r n a -> seq r (seq n (force a))
  LCall ds f xs -> seq (bindings ds) (seq (value f) (args xs))

edge :: LowEdge -> ()
edge (LowEdge b xs) = seq b (demandList value xs)

term :: LowTerm -> ()
term t = case t of
  LRet xs -> demandList value xs
  LJump to -> edge to
  LBranch c a b -> seq (value c) (seq (edge a) (edge b))
  LSwitch ty x arms fallback -> seq ty (seq (value x) (seq (demandList (\(n, to) -> seq n (edge to)) arms) (edge fallback)))
  LTail f xs -> seq (value f) (args xs)
  LTryBump bytes mask y n -> seq bytes (seq mask (seq y (seq n ())))
  LTrap -> ()

low :: LowFunction -> ()
low (LowFunction name public formals ts blocks) =
  let block (LowBlock n ps code end) = seq n (seq (bindings ps) (seq (demandList op code) (term end)))
   in seq (stringLength name) (seq public (seq (bindings formals) (seq (demandList force ts) (demandList block blocks))))

stream :: Lower.NativeStream -> ()
stream (Lower.NativeStream signatures _) = force (M.size signatures)

step :: Lower.Step -> ()
step next = case next of
  Lower.Emit fn _ -> low fn
  Lower.Complete defs exports refs -> seq (L.length defs) (seq (L.length exports) (force (L.length refs)))

data Tally = Tally !Int !Int !Int !Int !Int !Int !Int

empty :: Tally
empty = Tally 0 0 0 0 0 0 0

recordCounts :: Tally -> LowFunction -> Int -> Int -> Int -> Int -> Tally
recordCounts (Tally fs bs ops ins stores loads peak) (LowFunction _ _ _ _ body) instCount writes reads frame =
  let count n (LowBlock _ _ xs _) = n + L.length xs
   in Tally (fs + 1) (bs + L.length body) (L.foldlStrict count ops body) (ins + instCount) (stores + writes) (loads + reads) (if frame > peak then frame else peak)

record :: Tally -> LowFunction -> Measured -> Tally
record tally fn (Measured code writes reads frame) =
  recordCounts tally fn (L.length code) writes reads frame

report :: Maybe Host.PhaseProfile -> Tally -> Int -> Int -> IO ()
report profile (Tally fs bs ops ins stores loads peak) statics size = case profile of
  Nothing -> ioReturn ()
  Just (Host.PhaseProfile phases counters) -> do
    times <- L.mapM (readIntArray counters) (L.range 0 (L.length phases - 1))
    let counts = [("functions", fs), ("blocks", bs), ("low_ops", ops), ("physical_ops", ins), ("spill_stores", stores), ("reloads", loads), ("max_frame_bytes", peak), ("statics", statics), ("object_bytes", size)]
        field (k, v) = "\"" ++ k ++ "\":" ++ showInt v
    putErr ("MLF_NCG_PROFILE {" ++ L.intercalate "," (L.map field (L.append (L.zip phases times) counts)) ++ "}\n")
