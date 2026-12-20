-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Static where

import Bootstrap.NCG.Object
import Bootstrap.Native.LowIR
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Managed WHNFs have an aligned object base and a handle displaced by 8.
-- Reserve both dest and dest+1. Descriptors and literal byte arrays use
-- their raw symbol, without this adjustment.
staticHandle :: Int -> String -> [LowInst]
staticHandle dest name =
  [ LBin (dest + 1) LPtr LAdd (LSymbol name) (LImm 8),
    LUnary dest LGc (LBitcast LPtr) (LReg (dest + 1))
  ]

staticClosure :: String -> String -> Static
staticClosure name code = staticClosureWithEnv name code (Word64 0)

staticClosureWithEnv :: String -> String -> Datum -> Static
staticClosureWithEnv name code env =
  Static name Local ReadOnly 16 [Word64 5, Pointer code 0, env, Word64 0]

staticMultiClosure :: String -> String -> Datum -> String -> Static
staticMultiClosure name code env desc =
  Static name Local ReadOnly 16 [Word64 41, Pointer code 0, env, Pointer desc 0]

staticMultiDesc :: String -> Int -> String -> Static
staticMultiDesc name arity entry =
  Static name Local ReadOnly 8 [Word64 arity, Pointer entry 0]

staticCurryDesc :: String -> String -> String -> Int -> Static
staticCurryDesc name target terminal slots =
  Static name Local ReadOnly 16 [Pointer target 0, Pointer terminal 0, Word64 slots]

staticChainDesc :: String -> String -> Int -> Static
staticChainDesc name terminal slots =
  Static name Local ReadOnly 16 [Pointer terminal 0, Word64 slots]

staticPrimitive :: String -> Primitive -> Either String Static
staticPrimitive name p =
  if P.primitiveArity p == 0
    then Left ("nullary primitive requires evaluation " ++ P.primitiveName p)
    else Right (Static name Local ReadOnly 16 [Word64 10, Word32 (P.primitiveCode p), Word32 0, Pointer "mlf_static_empty_env" 0, Word64 0])

-- The runtime memoizes scalar indices in the final word. The bytes are
-- immutable and the length excludes the trailing NUL.
staticString :: String -> String -> [Static]
staticString name text =
  let bytes = name ++ ".bytes"
   in [ Static bytes Local ReadOnly 1 [UTF8 text True],
        Static name Local Writable 16 [Word64 8, Word64 (stringUtf8Length text), Pointer bytes 0, Word64 0]
      ]

staticDouble :: String -> Double -> Static
staticDouble name value =
  Static name Local ReadOnly 16 [Word64 14, Word64 (doubleToBits value), Word64 0, Word64 0]

staticInt :: String -> Int -> Static
staticInt name value =
  Static name Local ReadOnly 16 [Word64 6, Word64 value, Word64 0, Word64 0]

-- Every constructor field is a full handle (immediate or relocation).
-- Nullary constructors use an immediate handle and need no data.
staticConstructor :: String -> Int -> [Datum] -> Either String Static
staticConstructor name identity fields =
  let count = L.length fields
      header =
        if count <= 255
          then [Word64 (identity * 65536 + count * 256 + 12)]
          else [Word64 (identity * 65536 + 28), Word64 count]
      payload = case fields of
        [x, y] -> [x, y, Word64 0]
        _ -> fields
   in if (identity < 0) || (identity >= 140737488355328)
        then Left ("constructor identity out of range " ++ showInt identity)
        else
          if (count > 0) && L.all handleDatum fields
            then Right (Static name Local ReadOnly 16 (L.append header payload))
            else Left ("invalid static constructor fields for " ++ name)

handleDatum :: Datum -> Bool
handleDatum datum = case datum of
  Word64 _ -> True
  Pointer _ _ -> True
  _ -> False
