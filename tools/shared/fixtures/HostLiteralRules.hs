{-# LANGUAGE OverloadedStrings #-}
-- Literal call sites exercise rewrite rules against independent Integer expectations.
module Main where
import Prelude
import Control.Exception
import Control.Monad
import Data.IORef
import qualified MLF.Primitive as P
import qualified MLF.Host.Base as C
import qualified Data.Bits as Bits

need label ok = unless ok (fail label)
observe x = do
 r <- try (evaluate x) :: IO (Either C.HostError P.Int)
 pure (either (\(C.HostError message) -> Left message) Right r)
first :: P.Int
first = C.failure "first operand"
{-# NOINLINE first #-}
second :: P.Int
second = C.failure "second operand"
{-# NOINLINE second #-}
cases :: [(P.Int,[P.Int -> P.Int],P.Int -> P.Int)]
cases = [
 (0,[\x -> P.seq x 0, \x -> P.quotInt x 0, \x -> P.remInt x 0, \x -> P.addInt x 0, \x -> P.mulInt x 0],\x -> P.ifThenElse (P.eqInt (P.seq x 0) 0) (C.failure "later branch") 0),
 (1,[\x -> P.seq x 1, \x -> P.quotInt x 1, \x -> P.remInt x 1, \x -> P.addInt x 1, \x -> P.mulInt x 1],\x -> P.ifThenElse (P.eqInt (P.seq x 1) 1) (C.failure "later branch") 0),
 (2,[\x -> P.seq x 2, \x -> P.quotInt x 2, \x -> P.remInt x 2, \x -> P.addInt x 2, \x -> P.mulInt x 2],\x -> P.ifThenElse (P.eqInt (P.seq x 2) 2) (C.failure "later branch") 0),
 (8,[\x -> P.seq x 8, \x -> P.quotInt x 8, \x -> P.remInt x 8, \x -> P.addInt x 8, \x -> P.mulInt x 8],\x -> P.ifThenElse (P.eqInt (P.seq x 8) 8) (C.failure "later branch") 0),
 (24,[\x -> P.seq x 24, \x -> P.quotInt x 24, \x -> P.remInt x 24, \x -> P.addInt x 24, \x -> P.mulInt x 24],\x -> P.ifThenElse (P.eqInt (P.seq x 24) 24) (C.failure "later branch") 0),
 (512,[\x -> P.seq x 512, \x -> P.quotInt x 512, \x -> P.remInt x 512, \x -> P.addInt x 512, \x -> P.mulInt x 512],\x -> P.ifThenElse (P.eqInt (P.seq x 512) 512) (C.failure "later branch") 0),
 (768,[\x -> P.seq x 768, \x -> P.quotInt x 768, \x -> P.remInt x 768, \x -> P.addInt x 768, \x -> P.mulInt x 768],\x -> P.ifThenElse (P.eqInt (P.seq x 768) 768) (C.failure "later branch") 0),
 (64,[\x -> P.seq x 64, \x -> P.quotInt x 64, \x -> P.remInt x 64, \x -> P.addInt x 64, \x -> P.mulInt x 64],\x -> P.ifThenElse (P.eqInt (P.seq x 64) 64) (C.failure "later branch") 0),
 (255,[\x -> P.seq x 255, \x -> P.quotInt x 255, \x -> P.remInt x 255, \x -> P.addInt x 255, \x -> P.mulInt x 255],\x -> P.ifThenElse (P.eqInt (P.seq x 255) 255) (C.failure "later branch") 0),
 (2147483647,[\x -> P.seq x 2147483647, \x -> P.quotInt x 2147483647, \x -> P.remInt x 2147483647, \x -> P.addInt x 2147483647, \x -> P.mulInt x 2147483647],\x -> P.ifThenElse (P.eqInt (P.seq x 2147483647) 2147483647) (C.failure "later branch") 0),
 (1099511628211,[\x -> P.seq x 1099511628211, \x -> P.quotInt x 1099511628211, \x -> P.remInt x 1099511628211, \x -> P.addInt x 1099511628211, \x -> P.mulInt x 1099511628211],\x -> P.ifThenElse (P.eqInt (P.seq x 1099511628211) 1099511628211) (C.failure "later branch") 0)]
bitControls = do
 let values = [minBound,minBound+1,-65537,-1,0,1,7,255,256,65537,maxBound] :: [P.Int]
     amounts = [-1,0,1,4,7,8,16,31,32,63,64,65,maxBound] :: [P.Int]
     operands = values ++ amounts
 forM_ values $ \value -> forM_ operands $ \amount -> do
  let x = toInteger value
      y = toInteger amount
      unsigned = x `mod` (2^64)
      power = 2^amount
      shifted result
        | amount < 0 = Left "integer shift overflow"
        | otherwise = Right (fromInteger result)
      operations =
        [ (P.andInt, Right (fromInteger (x Bits..&. y)))
        , (P.orInt, Right (fromInteger (x Bits..|. y)))
        , (P.xorInt, Right (fromInteger (Bits.xor x y)))
        , (P.shiftLInt, shifted (if amount >= 64 then 0 else x*power))
        , (P.shiftRInt, shifted (if amount >= 64 then if x < 0 then -1 else 0 else x `div` power))
        , (P.unsignedShiftRInt, shifted (if amount >= 64 then 0 else unsigned `div` power))
        ]
  forM_ operations $ \(actual,wanted) -> do
   got <- observe (actual value amount)
   need ("bit operation on " ++ show (value,amount)) (got == wanted)
 -- Literal call sites exercise simplification after the new INLINE boundary.
 forM_ [\x->P.shiftLInt x (-1),\x->P.shiftRInt x 0,\x->P.unsignedShiftRInt x 8,
        \x->P.shiftLInt x 64,\x->P.shiftRInt x 255] $ \actual -> do
  got <- observe (actual first)
  need "literal shifts preserve left operand priority" (got == Left "first operand")
main = do
 bitControls
 forM_ cases $ \(constant,functions,branch) -> do
  let c = toInteger constant
      divide op x
        | c == 0 = Left "integer division by zero"
        | otherwise = Right (fromInteger (op (toInteger x) c))
      expectations =
        [ const (Right constant), divide quot, divide rem
        , \x -> Right (fromInteger (toInteger x + c))
        , \x -> Right (fromInteger (toInteger x * c))
        ]
  forM_ (zip functions expectations) $ \(actual,expected) -> do
   forM_ [minBound,minBound+1,-65537,-8,-1,0,1,7,8,65537,maxBound] $ \value -> do
    got <- observe (actual value)
    need ("literal arithmetic on " ++ show (value,constant)) (got == expected value)
   got <- observe (actual first)
   need "left operand precedes a total literal and zero division" (got == Left "first operand")
  got <- observe (branch first)
  need "literal result cannot discard condition demand" (got == Left "first operand")
 forM_ [P.addInt,P.subInt,P.mulInt,P.quotInt,P.remInt,P.andInt,P.orInt,P.xorInt,P.shiftLInt,P.shiftRInt,P.unsignedShiftRInt] $ \operation -> do
  got <- observe (operation first second)
  need "unknown operands retain left-before-right order" (got == Left "first operand")
 forM_ [P.quotInt,P.remInt] $ \operation -> do
  got <- observe (operation first 0)
  need "variable call retains zero error priority" (got == Left "first operand")
 ref <- newIORef False
 let action = P.ioReturn (P.seq first 1)
 action >> writeIORef ref True
 readIORef ref >>= need "unused IO result remains lazy"
 got <- try (action >>= evaluate) :: IO (Either C.HostError P.Int)
 need "reused IO action still demands its result" (case got of Left (C.HostError e) -> e == "first operand"; _ -> False)
 putStrLn "PASS literal arithmetic, exact errors, nested demand and lazy IO results"
