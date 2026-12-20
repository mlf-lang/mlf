-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Instructions where

import Bootstrap.NCG.Arm64.Physical
import Bootstrap.NCG.MachO
import Bootstrap.NCG.Object
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- All inputs and results use the Darwin C ABI. These functions deliberately
-- exercise physical encodings directly, including forms which a selector
-- might simplify away before they reach the encoder.
examples :: [(String, [A64Inst])]
examples =
  let x = X 0
      y = X 1
      z = X 2
      f = D 0
      g = D 1
      t = X 9
      u = X 10
      a = W 0
      b = W 1
      frame = AStpPre (X 29) (X 30) SP (0 - 16)
      leave = ALdpPost (X 29) (X 30) SP 16
   in [ ("sum", [AAdd x x y]),
        ("scale", [AAddLSL x x y 3]),
        ("scaleWord", [AAddLSL a a b 31]),
        ("difference", [ASub x x y]),
        ("overflow", [AAdds t x y, ACSet x CVS]),
        ("borrow", [ASubs t x y, ACSet x CLO]),
        ("sumCarry", [AAddsI t x 4096, ACSet x CHS]),
        ("subOverflow", [ASubsI t x 1, ACSet x CVS]),
        ("wordSub", [ASub a a b]),
        ("smaller", [ACmp x y, ACSel x x y CLT]),
        ("bitAnd", [AAnd x x y]),
        ("bitOr", [AOrr x x y]),
        ("bitXor", [AEor x x y]),
        ("bitTest", [AAnds XZR x y, ACSet x CNE]),
        ("andMask", [AAndI x x 0x00ff00ff00ff00ff]),
        ("orMask", [AOrrI x x (0 - 16)]),
        ("rotateMask", [AEorI a a 0x83838383]),
        ("signBit", [AAndsI XZR x (0 - 9223372036854775807 - 1), ACSet x CMI]),
        ("wide", [AMovN x 0x1234 32, AMovK x 0xabcd 48, AMovK x 0x4567 0]),
        ("mul", [AMul x x y]),
        ("high", [ASMulH x x y]),
        ("rem", [ASDiv t x y, AMSub x t y x]),
        ("divide", [AUDiv x x y]),
        ("left", [ALSL x x y]),
        ("right", [ALSR x x y]),
        ("signedRight", [AASR x x y]),
        ("leftWord", [ALSLI a a 17]),
        ("rightWord", [ALSRI a a 7]),
        ("signedTop", [AASRI x x 63]),
        ("low12", [AUBFX x x 16 12]),
        ("signed12", [ASBFX x x 16 12]),
        ("leading", [ACLZ x x]),
        ("bitswap", [ARBIT x x]),
        ("pop", [AFMov f x, ACnt8 g f, AAddV8 (D 2) g, AUMov8 a (D 2)]),
        ("count", [AMovZ t 0 0, ACBZ x 2, ALabel 1, AAddI t t 1, ASubI x x 1,
                   ACBNZ x 1, ALabel 2, AMov x t]),
        ("tested", [ATBZ x 63 1, ATBNZ x 3 2, ANop, AB 1, ALabel 2, AMovZ x 1 0,
                    ARet, ALabel 1, AMovZ x 0 0]),
        ("largeFrame", [ASubI SP SP 65536, AAddI t SP 61440, AStore 64 x t 4088,
                        ALoad 64 x t 4088, AAddI SP SP 65536]),
        ("memory", [ASubI SP SP 32, AAddI t SP 16, AStore 64 x SP 0,
                    AStore 8 b t (0 - 16), AStore 16 b SP 2, AStore 32 b SP 4,
                    ALoad 64 x SP 0, AAddI SP SP 32]),
        ("narrow", [ASubI SP SP 16, AStore 64 x SP 0, ALoad 8 b SP 7,
                    ALoad 16 (W 2) SP 4, ALoad 32 a SP 0, AAdd x x y, AAdd x x z,
                    AAddI SP SP 16]),
        ("pairs", [ASubI SP SP 32, AStp x y SP 16, ALdp u t SP 16,
                   ASub x t u, AAddI SP SP 32]),
        ("dataBitcast", [AFMov f x, AFMov g f, AFMov x g]),
        ("floatFrame", [ASubI SP SP 32, AStore 64 f SP 16, ALoad 64 (D 2) SP 16,
                        AStp (D 2) g SP 0, ALdp f g SP 0, AAddI SP SP 32, AFSub f g f]),
        ("floatAdd", [AFAdd f f g]),
        ("floatSub", [AFSub f f g]),
        ("floatMul", [AFMul f f g]),
        ("floatDiv", [AFDiv f f g]),
        ("floatNeg", [AFNeg f f]),
        ("floatSqrt", [AFSqrt f f]),
        ("floatLess", [AFCmp f g, AFCSel f f g CMI]),
        ("fromInt", [ASCVTF f x]),
        ("toInt", [AFCVTZS x f]),
        ("tail", [ABTail "referenceCall"]),
        ("indirectTail", [AAddress t "referenceCall", ABR t]),
        ("indirectCall", [frame, AMov (X 29) SP, AAddress t "referenceCall", ABLR t, leave])
      ]

emitExamples :: Object -> [(String, [A64Inst])] -> Either String Object
emitExamples obj entries = case entries of
  [] -> Right obj
  (name, body) : rest ->
    case addFunction ("probe_" ++ name) Exported (L.append body [ARet]) obj of
      Left err -> Left err
      Right next -> emitExamples next rest

writeExamples :: IO ()
writeExamples = case emitExamples emptyObject examples of
  Left err -> panic err
  Right obj -> do
    result <- writeObject "instructions.o" obj
    case result of
      Left err -> panic err
      Right () -> ioReturn ()

-- Exercise every encodable mask at both widths, including rotations
-- across the sign bit. Use one instruction per unique repeated element.
maskCode :: Int -> A64Reg -> [A64Inst] -> [A64Inst]
maskCode width reg tailCode =
  let repeatElement size bits =
        if size == width then bits
        else repeatElement (size * 2) (orInt bits (shiftLInt bits size))
      rotate size ones rotation acc =
        if rotation == size then acc
        else
          let base = xorInt (shiftLInt (0 - 1) ones) (0 - 1)
              bits = repeatElement size base
              raw = if rotation == 0 then bits
                    else orInt (unsignedShiftRInt bits rotation) (shiftLInt bits (width - rotation))
              mask = if width == 32 then andInt raw 0xffffffff else raw
           in rotate size ones (rotation + 1) (AAndI reg reg mask : acc)
      lengths size ones acc =
        if ones == size then acc
        else lengths size (ones + 1) (rotate size ones 0 acc)
      elements size acc =
        if size > width then acc
        else elements (size * 2) (lengths size 1 acc)
   in elements 2 tailCode

writeMasks :: IO ()
writeMasks =
  let code = maskCode 32 (W 0) (maskCode 64 (X 0) [ARet])
   in case addFunction "logicalMasks" Exported code emptyObject of
        Left err -> panic err
        Right obj -> do
          result <- writeObject "masks.o" obj
          case result of
            Left err -> panic err
            Right () -> ioReturn ()
