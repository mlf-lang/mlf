-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Native 2 MiB stack regression probe for Bootstrap.NCG.X86_64.MachineVerify.depthAt.
-- Compiled directly by emlf (--emit-object) and run under a 2 MiB C stack limit so
-- any non-tail / lazy-continuation stack growth in depthAt fails closed in CI.
module Main where

import qualified Bootstrap.NCG.X86_64.Alloc as Alloc
import qualified Bootstrap.NCG.X86_64.MachineVerify as Verify
import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Types
import MLF.Primitive

mkNops :: Int -> [X64Inst] -> [X64Inst]
mkNops n acc =
  if ltInt n 1
    then acc
    else
      let next = XNop : acc
       in seq next (mkNops (subInt n 1) next)

mkSubAdd :: Int -> [X64Inst] -> [X64Inst]
mkSubAdd n acc =
  if ltInt n 1
    then acc
    else
      let s1 = XAddI rsp 16 : acc
          s2 = XSubI rsp 16 : s1
       in seq s1 (seq s2 (mkSubAdd (subInt n 1) s2))

expectRight :: String -> Either String () -> Int
expectRight label res = case res of
  Right () -> 1
  Left err -> panic (label ++ ": " ++ err)

expectLeftExact :: String -> String -> Either String () -> Int
expectLeftExact label want res = case res of
  Left err ->
    if eqString err want
      then 1
      else panic (label ++ ": unexpected error: " ++ err)
  Right () -> panic (label ++ ": expected Left")

runProbe :: Int -> IO ()
runProbe n =
  let c1 = expectRight "sysv-0" (Verify.verifyStackSaved ABISysV64 0 False (XLabel 0 : mkNops n [XRet]))
      c2 = expectRight "sysv-rbp" (Verify.verifyStackSaved ABISysV64 (Alloc.bit 5) False (XPush rbp : XLabel 0 : mkNops n [XPop rbp, XRet]))
      c3 = expectRight "sysv-def" (Verify.verifyStackSaved ABISysV64 0 True (XLabel 0 : mkNops n [XRet]))
      c4 = expectRight "win64-0" (Verify.verifyStackSaved ABIWin64 0 False (XLabel 0 : mkNops n [XRet]))
      c5 = expectRight "win64-rbx" (Verify.verifyStackSaved ABIWin64 (Alloc.bit 3) False (XPush rbp : XMov rbp rsp : XPush rbx : XLabel 0 : mkNops n [XPop rbx, XPop rbp, XRet]))
      c6 = expectRight "nosaved" (Verify.verifyStack ABISysV64 (XLabel 0 : mkNops n [XRet]))
      c7 =
        expectLeftExact
          "sysv-late-err"
          "instruction writes unsaved non-volatile GP register"
          (Verify.verifyStackSaved ABISysV64 0 False (XLabel 0 : mkNops n [XMov rbp rax, XRet]))
      c8 = expectRight "win64-subadd" (Verify.verifyStackSaved ABIWin64 0 False (XLabel 0 : mkSubAdd n [XRet]))
      total = addInt (addInt (addInt c1 c2) (addInt c3 c4)) (addInt (addInt c5 c6) (addInt c7 c8))
   in seq total (printInt (addInt n total))

main :: IO ()
main = ioBind (getArg 0) (\s -> runProbe (readInt s))
