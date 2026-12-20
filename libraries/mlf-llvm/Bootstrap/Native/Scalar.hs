-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Scalar where

import qualified Bootstrap.IntMap as IM
import Bootstrap.Native.Builder
import Bootstrap.Native.LowIR
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Machine integers use the same wraparound as runtime/integer_binary.
-- Division, remainder and shifts require guards and are selected elsewhere.
data ScalarOp = Arithmetic LowBin | Relation LowCmp

integerOp :: Primitive -> Maybe ScalarOp
integerOp p = case p of
  PAddInt -> Just (Arithmetic LAdd)
  PSubInt -> Just (Arithmetic LSub)
  PMulInt -> Just (Arithmetic LMul)
  PAndInt -> Just (Arithmetic LAnd)
  POrInt -> Just (Arithmetic LOr)
  PXorInt -> Just (Arithmetic LXor)
  PEqInt -> Just (Relation LEq)
  PLtInt -> Just (Relation LSLt)
  PUnsignedLtInt -> Just (Relation LULt)
  _ -> Nothing

operation :: forall s. ScalarOp -> LowValue -> LowValue -> Build s (LowType, LowValue)
operation op x y = case op of
  Arithmetic code -> do
    value <- binary LI64 code x y
    result (LI64, value)
  Relation code -> do
    value <- compareValue LI64 code x y
    result (LI1, value)

require :: forall s. LowType -> (LowType, LowValue) -> Build s LowValue
require expected (actual, x) =
  if sameType expected actual
    then result x
    else failure "invalid scalar operand representation"

-- This entry takes unboxed inputs under a strict calling convention.
-- Only a saturated expression may use it. General source-level functions
-- use the lazy calling convention even if a parameter has RepInt.
scalar :: IntMap (LowType, LowValue) -> LowType -> IR.CoreExpr -> Build () LowValue
scalar env t term = case term of
  IR.CVar (XName i name) -> case IM.lookup i env of
    Nothing -> failure ("unbound scalar " ++ name)
    Just x -> require t x
  IR.CInt n -> require t (LI64, LImm n)
  IR.CBool yes -> require t (LI1, LImm (if yes then 1 else 0))
  IR.CApp (IR.CApp (IR.CApp (IR.CPrim PIfThenElse) cond) yes) no -> do
    test <- scalar env LI1 cond
    choice t test (scalar env t yes) (scalar env t no)
  IR.CApp (IR.CApp (IR.CPrim p) a) b -> case integerOp p of
    Nothing -> failure "unsupported scalar primitive"
    Just op -> do
      x <- scalar env LI64 a
      y <- scalar env LI64 b
      pair <- operation op x y
      require t pair
  _ -> failure "unsupported scalar expression"

kernel :: String -> IR.CoreExpr -> Either String LowFunction
kernel symbol expr = do
  pair <- function symbol True (L.replicate (arity expr) LI64) [LI64] (entry IM.empty expr) ()
  return (L.fst pair)
  where
    arity e = case e of
      IR.CLam _ IR.RepInt body -> 1 + arity body
      _ -> 0
    entry env e args = case args of
      [] -> do
        v <- scalar env LI64 e
        close (LRet [v])
      a : rest -> case e of
        IR.CLam (XName i name) IR.RepInt body ->
          if IM.member i env
            then failure ("duplicate scalar argument " ++ name)
            else entry (IM.insert i (LI64, a) env) body rest
        _ -> failure "invalid scalar parameter"
