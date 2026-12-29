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

import qualified Bootstrap.NCG.Arm64.Fixup as F
import Bootstrap.NCG.Arm64.Physical
import qualified Bootstrap.NCG.MachO as O
import Bootstrap.NCG.Object
import Bootstrap.Types
import MLF.Primitive

-- Each function has 50 instruction words. The signature prefix mirrors
-- the long common prefixes of split-library exports. A local descriptor
-- points back to its function. All functions reference a C function and
-- an external datum as well as their own descriptor.
name :: String -> Int -> String
name kind n = "mlf_crate_b3f501ce5fa0abe438d9bb1276ec9a040e8b516b_" ++ kind ++ showInt n

body :: Int -> String -> [A64Inst]
body n descriptor =
  let x = X 0
      y = X 1
      t = X 9
      u = X 10
      value = X 19
      key = X 20
   in [ AStpPre (X 29) (X 30) SP (0 - 32),
        AMov (X 29) SP,
        AStp value key SP 16,
        AMov value x,
        AAddress t descriptor,
        ALoad 64 key t 0,
        AAdd x value key,
        AAndsI XZR x 7,
        ACond CNE 1,
        AAddress t "externalData",
        ALoad 64 y t 0,
        AAdd x x y,
        ABL "externalCall",
        AB 3,
        ALabel 1,
        AMovZ y n 0,
        AAdd y y x,
        ATBZ y 0 2,
        AEorI x y 15,
        AB 3,
        ALabel 2,
        ASub x y key,
        ACmp x key,
        ACSel x x key CLO,
        ALabel 3,
        AMul t x key,
        ASMulH u x key,
        AASRI y t 63,
        ACmp u y,
        ACond CNE 4,
        AAddI x t 1,
        AB 5,
        ALabel 4,
        AMov x value,
        ABL "externalCall",
        ALabel 5,
        AUBFX t x 16 12,
        AAndI u x 255,
        AEor t t u,
        AAdd t key t,
        AAdds u t x,
        ACond CVS 6,
        AMov x u,
        AB 7,
        ALabel 6,
        ASub x x key,
        ALabel 7,
        AAddI y value 1,
        ACmp key y,
        ACSel x x y CHI,
        AEor x x key,
        AAdd x x value,
        ALdp value key SP 16,
        ALdpPost (X 29) (X 30) SP 32,
        ARet
      ]

encode :: Int -> F.Code -> Either String Int
encode n code =
  if n == 0
    then case code of
      F.Code bytes _ _ -> Right bytes
    else case F.encodeFunction code (body n (name "data_" n)) of
      Left err -> Left err
      Right next -> encode (n - 1) next

build :: Int -> O.Object -> Either String O.Object
build n obj =
  if n == 0
    then Right obj
    else
      let fun = name "worker_" n
          descriptor = name "data_" n
          visible = if andInt n 7 == 0 then Exported else Local
          section = if andInt n 15 == 0 then Writable else ReadOnly
          dataBlock = Static descriptor Local section 16 [Word64 n, Pointer fun 0]
       in case O.addFunction fun visible (body n descriptor) obj of
            Left err -> Left err
            Right next -> case O.addStatic dataBlock next of
              Left err -> Left err
              Right done -> build (n - 1) done

generate :: String -> O.Object -> IO ()
generate mode obj = case obj of
  O.Object table code constants globals _ -> case code of
    F.Code size _ branches ->
      if mode == "build"
        then printInt size
        else
          if mode == "symbols"
            then case (constants, globals) of
              (O.Blob _ _ _ ro, O.Blob _ _ _ rw) -> case O.symbols table branches ro rw of
                Left err -> panic err
                Right info -> case info of
                  O.Symbols _ _ count _ _ _ -> printInt count
            else do
              result <- O.writeObject "scale.o" obj
              case result of
                Left err -> panic err
                Right () -> printInt size

main :: IO ()
main = do
  argument <- getArg 0
  mode <- getArg 1
  let n = readInt argument
  if n < 1 || n > 65535
    then panic "expected a count between 1 and 65535"
    else
      if mode == "encode"
        then case encode n F.emptyCode of
          Left err -> panic err
          Right bytes -> printInt bytes
        else case build n O.emptyObject of
          Left err -> panic err
          Right object -> generate mode object
