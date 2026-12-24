-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.LowIR where

import MLF.Primitive

-- LGc is an MLF value (including immediates). LPtr carries an untagged
-- address, such as a code pointer, a foreign pointer or a derived address.
-- A function's value ids and block labels each form a nonnegative space.
data LowType = LGc | LPtr | LI1 | LI8 | LI16 | LI32 | LI64 | LF64

data LowValue = LReg Int | LImm Int | LBits Int | LSymbol String

data LowBin
  = LAdd
  | LSub
  | LMul
  | LSDiv
  | LSRem
  | LAnd
  | LOr
  | LXor
  | LShl
  | LAShr
  | LLShr
  | LFAdd
  | LFSub
  | LFMul
  | LFDiv

data LowCmp
  = LEq
  | LNe
  | LSLt
  | LSLe
  | LSGt
  | LSGe
  | LULt
  | LULe
  | LUGt
  | LUGe
  | LFOEq
  | LFOLt

-- Conversion operands carry the source type. The containing instruction
-- carries the result type. Floating point literals preserve all 64 bits.
data LowUnary
  = LClz
  | LCtz
  | LPopCount
  | LSIToFP
  | LFSqrt
  | LZExt LowType
  | LSExt LowType
  | LTrunc LowType
  | LBitcast LowType
  | LByteSwap -- Reverse the bytes of an LI32 or LI64 word.

-- Operations are ordered within a block. Loads and stores have byte
-- offsets, possibly unaligned. Store operands are value then address.
-- Stack allocations have a byte size and a power-of-two byte alignment.
-- Calls can trigger collection and must preserve all live GC values.
data LowInst
  = LCopy Int LowType LowValue
  | LBin Int LowType LowBin LowValue LowValue
  | LCmp Int LowType LowCmp LowValue LowValue
  | LSelect Int LowType LowValue LowValue LowValue
  | LUnary Int LowType LowUnary LowValue
  | LOverflow Int Int LowBin LowValue LowValue
  | LLoad Int LowType LowValue Int
  | LStore LowType LowValue LowValue Int
  | LAlloca Int Int Int
  | LCall [(Int, LowType)] LowValue [(LowType, LowValue)]

data LowEdge = LowEdge Int [LowValue]

data LowTerm
  = LRet [LowValue]
  | LJump LowEdge
  | LBranch LowValue LowEdge LowEdge
  | -- Reserve bytes in the 16-byte nursery, marking the object starts
    -- encoded by the mask. Success passes the old cursor to one LPtr
    -- parameter. Failure leaves the nursery untouched and passes nothing.
    LTryBump Int Int Int Int
  | LSwitch LowType LowValue [(Int, LowEdge)] LowEdge
  | LTail LowValue [(LowType, LowValue)]
  | LTrap

data LowBlock = LowBlock Int [(Int, LowType)] [LowInst] LowTerm

-- Symbols are unprefixed. True means an externally visible definition.
-- The first block is entered with no edge arguments. Function parameters
-- are in scope in all blocks. An LTail must return the caller's results.
data LowFunction = LowFunction String Bool [(Int, LowType)] [LowType] [LowBlock]

-- ABI identity distinguishes handles and raw addresses even on machines
-- where both use the same class of register.
typeCode :: LowType -> Int
typeCode t = case t of
  LGc -> 0
  LPtr -> 1
  LI1 -> 2
  LI8 -> 3
  LI16 -> 4
  LI32 -> 5
  LI64 -> 6
  LF64 -> 7

sameType :: LowType -> LowType -> Bool
sameType a b = typeCode a == typeCode b

-- At most six adjacent allocations of up to 80 bytes each. A mask is
-- relative to the first granule, not to the start of the nursery block.
validBump :: Int -> Int -> Bool
validBump bytes mask =
  bytes
    >= 16
    && bytes
    <= 480
    && andInt bytes 15
    == 0
    && mask
    > 0
    && andInt mask 1
    == 1
    && unsignedShiftRInt mask (quotInt bytes 16)
    == 0
    && popCountInt mask
    <= 6

-- Reject a safepoint, omitted padding, or a mismatched bitmap before
-- publishing a batch. These are the fixed layouts used by Specialize:
-- packed constructors, standard cells, and compact thunks/closures.
bumpContentBytes :: Int -> Int
bumpContentBytes h =
  let tag = andInt h 255
      n = andInt (unsignedShiftRInt h 8) 255
      size = unsignedShiftRInt h 16
   in if tag == 12 && n >= 1 && n <= 7 && h > 0
        then 8 * (1 + n)
        else
          if h == 41
            then 32
            else
              if h == 4
                then 24
                else
                  if (tag == 3 || tag == 5) && n == 0 && size <= 7
                    then if size == 0 then 24 else 8 * (size + 2)
                    else 0

validBumpInit :: Int -> Int -> LowBlock -> Bool
validBumpInit bytes mask (LowBlock _ params body _) = case params of
  [(raw, LPtr)] ->
    let walk off boundary remaining ops =
          if off == bytes
            then off == boundary && remaining == 0
            else case ops of
              LStore ty value (LReg addr) pos : rest ->
                if addr /= raw || pos /= off
                  then False
                  else
                    if off == boundary && andInt off 15 /= 0
                      then case (ty, value) of
                        (LI64, LImm 0) -> walk (off + 8) (off + 8) remaining rest
                        _ -> False
                      else
                        if off == boundary
                          then case (ty, value) of
                            (LI64, LImm h) ->
                              let size = bumpContentBytes h
                                  bit = shiftLInt 1 (quotInt off 16)
                               in size /= 0 && andInt remaining bit /= 0 && walk (off + 8) (off + size) (remaining - bit) rest
                            _ -> False
                          else
                            if sameType ty LI64 || sameType ty LPtr || sameType ty LGc
                              then walk (off + 8) boundary remaining rest
                              else False
              LBin _ LPtr LAdd _ _ : rest -> walk off boundary remaining rest
              LUnary _ LGc (LBitcast LPtr) _ : rest -> walk off boundary remaining rest
              _ -> False
     in validBump bytes mask && walk 0 0 mask body
  _ -> False
