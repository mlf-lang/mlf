-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Effects where

import Bootstrap.Native.Builder
import Bootstrap.Native.Closure
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Primitive as Prim
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Only invoked inside an executing action. Constructing an IO or ST
-- descriptor is deliberately handled separately by the expression path.
stateOperation :: Primitive -> [Build Supply LowValue] -> [Build Supply LowValue] -> Maybe (Build Supply LowValue)
stateOperation = stateOperationWith False

stateOperationWith :: Bool -> Primitive -> [Build Supply LowValue] -> [Build Supply LowValue] -> Maybe (Build Supply LowValue)
stateOperationWith skipStWb p strict lazy =
  let invoke name args = do
        values <- L.mapM (\a -> a) args
        runtime name values
   in case (p, strict, lazy) of
        (PSTReturn, _, [value]) -> Just value
        (PFreezeSTArray, [arr], _) -> Just (invoke "mlf_st_freeze_array" [arr])
        (PNewSTArray, [size, _], [_, initial]) -> Just (invoke "mlf_st_new_array" [size, initial])
        (PReadSTArray, [_, _], _) -> Just (arrayOperation p strict)
        (PWriteSTArray, [arr, idx, _], [_, _, value]) -> Just (arrayOperationWith skipStWb p [arr, idx, value])
        (PLengthSTArray, [_], _) -> Just (arrayOperation p strict)
        _ -> Nothing

tagSmall :: LowValue -> Build Supply LowValue
tagSmall x = do
  high <- binary LI64 LShl x (LImm 1)
  bits <- binary LI64 LOr high (LImm 1)
  cast LI64 LGc bits

-- A boxed Int outside the immediate range cannot index one of the
-- runtime arrays. The unsigned check also rejects negative indices.
indexValue :: LowValue -> LowValue -> Build Supply LowValue
indexValue array value = do
  size <- load LI64 array 0
  indexWithin size value

indexWithin :: LowValue -> LowValue -> Build Supply LowValue
indexWithin size value =
  let dynamic = do
        bits <- cast LGc LI64 value
        index <- binary LI64 LAShr bits (LImm 1)
        small <- define (\d -> LUnary d LI1 (LTrunc LI64) bits)
        bounds <- compareValue LI64 LULt index size
        test <- binary LI1 LAnd small bounds
        checkIndex test
        result index
   in case value of
        LImm bits -> if bits >= 0 && andInt bits 1 == 1 then boundedIndex size (LImm (shiftRInt bits 1)) else dynamic
        _ -> dynamic

boundedIndex :: LowValue -> LowValue -> Build Supply LowValue
boundedIndex size index = do
  compareValue LI64 LULt index size >>= checkIndex
  result index

checkIndex :: LowValue -> Build Supply ()
checkIndex test = checkIndexWith test (result ())

checkIndexWith :: forall a. LowValue -> Build Supply a -> Build Supply ()
checkIndexWith test beforeFailure = do
  valid <- label
  invalid <- label
  branch test valid invalid
  begin invalid []
  _ <- beforeFailure
  emit (R.runtimeCall 0 "mlf_bounds_failure" [])
  close LTrap
  begin valid []

cell :: LowValue -> LowValue -> Bool -> Build Supply LowValue
cell array index byte = do
  cells <- load LPtr array 8
  cellAt cells index byte

cellAt :: LowValue -> LowValue -> Bool -> Build Supply LowValue
cellAt cells index byte =
  let dynamic = do
        offset <- if byte then result index else binary LI64 LShl index (LImm 3)
        binary LPtr LAdd cells offset
   in case index of
        LImm 0 -> result cells
        LImm k -> if k >= 0 && (byte || k < 1152921504606846976) then binary LPtr LAdd cells (LImm (if byte then k else k * 8)) else dynamic
        _ -> dynamic

-- Only a tagged Int in [0,255] can skip the runtime's type and range
-- checks. In particular, a pointer with a small payload is not a byte.
numericByte :: LowValue -> Build Supply LowValue
numericByte x = case x of
  LImm bits -> if bits >= 0 && bits < 512 && andInt bits 1 == 1 then result (LImm (shiftRInt bits 1)) else dynamic
  _ -> dynamic
  where
    dynamic = do
      bits <- cast LGc LI64 x
      -- Compare tagged bits first. Only the odd edge proves that shifting
      -- yields a scalar when the other edge calls a returning helper.
      small <- define (\r -> LUnary r LI1 (LTrunc LI64) bits)
      fits <- compareValue LI64 LULt bits (LImm 512)
      ok <- binary LI1 LAnd small fits
      let fast = do
            n <- binary LI64 LAShr bits (LImm 1)
            define (\r -> LUnary r LI8 (LTrunc LI64) n)
      choice LI8 ok fast (runtime "mlf_byte" [x])

-- Keep the GC-visible base, never an interior pointer, across the value
-- computation. Both the index check and any forcing must precede cell.
storeCell :: LowValue -> LowValue -> LowType -> Bool -> LowValue -> Build Supply LowValue
storeCell array index t byte value = do
  address <- cell array index byte
  emit (LStore t value address 0)
  result (LImm 12)

arrayOperation :: Primitive -> [Build Supply LowValue] -> Build Supply LowValue
arrayOperation = arrayOperationWith False

arrayOperationWith :: Bool -> Primitive -> [Build Supply LowValue] -> Build Supply LowValue
arrayOperationWith skipStWb p args = case args of
  [first] -> do
    array <- first
    size <- load LI64 array 0
    tagSmall size
  first : second : rest -> do
    array <- first
    ix <- second
    index <- indexValue array ix
    let read t byte = do
          address <- cell array index byte
          load t address 0
        store = storeCell array index
    case (p, rest) of
      (PReadByteArray, []) -> do
        b <- read LI8 True
        bits <- define (\r -> LUnary r LI64 (LZExt LI8) b)
        tagSmall bits
      (PReadDoubleArray, []) -> do
        d <- read LF64 False
        runtime "mlf_double" [d]
      (PReadIntArray, []) -> read LGc False
      (PReadSTArray, []) -> read LGc False
      (PWriteSTArray, [third]) -> do
        -- Capture the lazy value before deriving any interior pointer.
        -- A young entry may be stored in an old backing array, whose
        -- cells (not the ST_ARRAY header) own the remembered slot.
        value <- third
        cells <- load LPtr array 8
        offset <- binary LI64 LShl index (LImm 3)
        slot <- binary LPtr LAdd cells offset
        emit (LStore LGc value slot 0)
        if skipStWb
          then result ()
          else emit (LCall [] (LSymbol "mlf.wb.slot") [(LPtr, cells), (LPtr, slot), (LGc, value)])
        result (LImm 12)
      (PWriteIntArray, [third]) -> do
        x <- third
        store LGc False x
      (PWriteByteArray, [third]) -> do
        x <- third
        b <- numericByte x
        store LI8 True b
      _ -> failure "invalid direct array operation"
  _ -> failure "missing direct array operand"

-- Executing Double writes take a scalar value builder instead. All other
-- callers must prove Core.isDirectIOPrimitive, including arity. IO errors,
-- handlers and asynchronous actions always use the runtime's action loop.
ioOperation :: Primitive -> [Build Supply LowValue] -> [Build Supply LowValue] -> Build Supply LowValue
ioOperation p strict lazy =
  let invoke name prefix args = do
        values <- L.mapM (\a -> a) args
        runtime name (L.append prefix values)
      byteIO = invoke ("mlf_io_exec" ++ showInt (Prim.primitiveArity p)) [LImm (Prim.primitiveCode p)]
      new = invoke "mlf_new_array" [LImm (Prim.primitiveCode p)] lazy
   in case p of
        PIOReturn -> case lazy of
          [arg] -> arg
          _ -> failure "invalid ioReturn"
        PGetByteLine -> runtime "mlf_get_byte_line" []
        PNewIntTable -> runtime "mlf_new_int_table" []
        PNewByteArray -> new
        PNewIntArray -> new
        PNewDoubleArray -> new
        PByteArrayFromString -> invoke "mlf_bytes_from_string" [] strict
        PPutBytes -> invoke "mlf_put_bytes" [] lazy
        PReadIntTable -> invoke "mlf_read_int_table" [] lazy
        PWriteIntTable -> invoke "mlf_write_int_table" [] lazy
        -- Copy must force both fields of the destination before the source.
        PCopyByteArraySliceOrError -> byteIO lazy
        _ -> if Prim.isByteIOPrimitive p then byteIO strict else arrayOperation p strict
