-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Primitive where

import Bootstrap.Native.LowIR
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Code, arity, strictness and the saturated entry point. The lowering layer
-- decides when to force operands. In particular, constructing a lazy action
-- must not execute it.
data PrimitivePlan = PrimitivePlan Int Int Bool String

-- These actions have ordinary compact-closure callbacks. ST_BIND is
-- deliberately absent because the runtime recognizes the address of its
-- private callback when unwinding a chain of binds iteratively.
stateAction :: Primitive -> Maybe (String, Maybe String)
stateAction p = case p of
  PSTReturn -> Just ("mlf.st.return", Nothing)
  PNewSTArray -> Just ("mlf.st.new", Just "mlf_st_new_array")
  PReadSTArray -> Just ("mlf.st.read", Just "mlf_st_read_array")
  PWriteSTArray -> Just ("mlf.st.write", Just "mlf_st_write_array")
  PLengthSTArray -> Just ("mlf.st.length", Just "mlf_st_length_array")
  PFreezeSTArray -> Just ("mlf.st.freeze", Just "mlf_st_freeze_array")
  _ -> Nothing

-- These entries implement the same saturated operation as the primitive
-- switch without taking a separate opcode. In particular no IO or ST
-- executor is substituted for a lazy action constructor.
directEntry :: Primitive -> Maybe String
directEntry p = case p of
  PAddInt -> Just "mlf_add_int"
  PSubInt -> Just "mlf_sub_int"
  PEqInt -> Just "mlf_eq_int"
  PLtInt -> Just "mlf_lt_int"
  PEqString -> Just "mlf.eq.string"
  PStringLength -> Just "mlf.length.string"
  PStringCodeAt -> Just "mlf.code.string"
  PCompareString -> Just "mlf.compare.string"
  PConcatStringList -> Just "mlf_concat_string_list"
  PPackStringFields -> Just "mlf_pack_string_fields"
  PStringUtf8Length -> Just "mlf.length.utf8"
  _ -> case stateAction p of
    Just (name, _) -> Just name
    Nothing -> Nothing

genericEntry :: Int -> String
genericEntry n = case n of
  0 -> "mlf_primitive"
  1 -> "mlf_prim1"
  2 -> "mlf_prim2"
  3 -> "mlf_prim3"
  _ -> panic ("unsupported native primitive arity " ++ showInt n)

primitivePlan :: Primitive -> PrimitivePlan
primitivePlan p =
  let n = P.primitiveArity p
      entry = case directEntry p of
        Just name -> name
        Nothing -> genericEntry n
   in PrimitivePlan (P.primitiveCode p) n (P.primitiveStrict p) entry

primitiveCoverage :: [(Primitive, PrimitivePlan)]
primitiveCoverage = L.map (\p -> (p, primitivePlan p)) P.allPrimitives

primitiveCall :: Int -> Primitive -> [LowValue] -> Either String LowInst
primitiveCall dest p values =
  let code = P.primitiveCode p
      arity = P.primitiveArity p
      args = L.map (\v -> (LGc, v)) values
   in if (code < 0) || (code > 137) || (arity > 3) || (arity < 0)
        then Left ("unsupported native primitive " ++ P.primitiveName p)
        else
          if L.length values == arity
            then case directEntry p of
              Just name -> Right (LCall [(dest, LGc)] (LSymbol name) args)
              Nothing -> Right (LCall [(dest, LGc)] (LSymbol (genericEntry arity)) ((LI64, LImm code) : args))
            else Left ("wrong number of arguments for " ++ P.primitiveName p ++ ", expected " ++ showInt arity ++ ", got " ++ showInt (L.length values))

-- First-class primitive or evaluated nullary primitive. Applying a partial
-- primitive is handled by mlf_apply1 through mlf_apply4.
primitiveValue :: Int -> Primitive -> LowInst
primitiveValue dest p = LCall [(dest, LGc)] (LSymbol "mlf_primitive") [(LI64, LImm (P.primitiveCode p))]
