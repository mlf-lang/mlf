-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Main where

import qualified Bootstrap.NCG.Arm64.Encode as E
import Bootstrap.NCG.Arm64.Physical
import Bootstrap.NCG.MachO
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive
import qualified Instructions

fixture :: Either String Object
fixture = do
  a <- addFunction "checkedBranch" Exported
    [ ACmpI (X 0) 7, ACond CLT 1,
      ASubI (X 0) (X 0) 2, ARet,
      ALabel 1, AAddI (X 0) (X 0) 9, ARet
    ] emptyObject
  b <- addFunction "callHost" Exported
    [ AStpPre (X 29) (X 30) SP (0 - 16), AMov (X 29) SP,
      AAddress (X 1) "externalDatum", ALoad 64 (X 1) (X 1) 0,
      AAdd (X 0) (X 0) (X 1), ABL "externalFunction",
      ALdpPost (X 29) (X 30) SP 16, ARet
    ] a
  c <- addFunction "readPrivate" Exported
    [ AAddress (X 0) "privatePair", ALoad 64 (X 0) (X 0) 8, ARet ] b
  d <- addStatic (Static "metadata" Exported ReadOnly 16
    [Pointer "privatePair" 8, Pointer "externalFunction" 0, Pointer "checkedBranch" 0]) c
  e <- addStatic (Static "privatePair" Local ReadOnly 8 [Word64 17, Word64 41]) d
  f <- addStatic (Static "message" Exported ReadOnly 1 [UTF8 "λ雪" True]) e
  addStatic (Static "state" Exported Writable 16
    [Word32 0x98765432, Bytes [7, 0, 255], Byte 8, Zeros 8, Pointer "externalDatum" 0]) f

-- Each malformed physical instruction must be rejected before any bytes
-- are written. Checks include values one past each signed branch limit.
bad :: [A64Inst] -> Either String Object
bad instructions = addFunction "bad" Local instructions emptyObject

invalid :: Either String Object -> Bool
invalid candidate = case candidate of
  Left message -> stringLength message > 0
  Right _ -> False

rejects :: Bool
rejects =
  L.all invalid
    [ bad [], bad [ALabel 0, ALabel 0, ARet], bad [AB 9, ARet],
      bad [AB 1, ALabel 1], bad [AMov (X 0) (VInt 1)],
      bad [AMov (W 0) (VW 1)], bad [AFMov (D 0) (VFloat 1)],
      bad [AAddLSL (W 0) (W 1) (W 2) 32], bad [AAddLSL (X 0) (X 1) (X 2) (0 - 1)],
      bad [AAdd (X 0) (W 1) (X 2)], bad [AAddI XZR (X 0) 1],
      bad [AAddI (X 0) (X 0) 4097], bad [AAndI (X 0) (X 0) 0],
      bad [AAndI (W 0) (W 0) 0xffffffff], bad [AMovK (W 0) 1 32],
      bad [AMovZ (X 0) 65536 0], bad [AAddress (X 18) "ext"],
      bad [ALoad 64 (X 31) SP 0], bad [ALoad 64 (W 1) SP 8],
      bad [AStore 8 (W 0) SP 4096], bad [AStore 32 (W 0) SP (0 - 257)],
      bad [ALdp (X 1) (X 1) SP 0], bad [AStpPre (X 1) (X 0) (X 1) 16],
      bad [ASBFX (X 0) (X 1) 32 33], bad [AFMov (D 32) (D 0)],
      bad [ABLR SP], bad [AAddress XZR "invalid"],
      addStatic (Static "bad" Local Writable 3 [Byte 0]) emptyObject,
      addStatic (Static "bad" Local Writable 8 [Byte 256]) emptyObject,
      addStatic (Static "bad" Local Writable 8 [Byte 1, Pointer "ext" 0]) emptyObject,
      addStatic (Static "bad" Local Writable 8 [Zeros 2147483647, Byte 1]) emptyObject
    ] && L.all unencodable
      [ E.encode (AB 0) 134217728, E.encode (ACond CEQ 0) 1048576,
        E.encode (ATBZ (X 1) 63 0) 32768, E.encode (AB 0) 2,
        E.encode (AB 0) (0 - 134217732), E.encode (ACBZ (X 1) 0) (0 - 1048580),
        E.encode (ATBNZ (X 1) 63 0) (0 - 32772)
      ]

-- Compare exact signed endpoints without allocating 128 MiB of padding.
boundaryWords :: Bool
boundaryWords =
  let matches expected result = case result of
        Left _ -> False
        Right value -> value == expected
   in matches 0x15ffffff (E.encode (AB 0) 134217724)
      && matches 0x16000000 (E.encode (AB 0) (0 - 134217728))
      && matches 0x547fffe0 (E.encode (ACond CEQ 0) 1048572)
      && matches 0x54800001 (E.encode (ACond CNE 0) (0 - 1048576))
      && matches 0xb6fbffe0 (E.encode (ATBZ (X 0) 63 0) 32764)
      && matches 0xb7fc0000 (E.encode (ATBNZ (X 0) 63 0) (0 - 32768))
      && matches 0xd43fffe0 (E.encode (ABrk 65535) 0)

unencodable :: Either String Int -> Bool
unencodable result = case result of
  Left _ -> True
  Right _ -> False

targetChecks :: Bool
targetChecks =
  let valid =
        [ "arm64-apple-darwin",
          "arm64-apple-darwin25.6.0",
          "arm64-apple-macosx26.0.0",
          "arm64-apple-macos",
          "arm64-apple-macos15.0",
          "aarch64-apple-darwin24",
          "aarch64-apple-macosx15.2.1",
          "aarch64-apple-macos14"
        ]
      invalidTriples =
        [ "aarch64-apple-darwinBAD",
          "arm64-apple-darwin25.6.0BAD",
          "arm64-apple-macos.",
          "arm64-apple-macos15.",
          "arm64-apple-macos15..0",
          "arm64-apple-macos-gnu",
          "x86_64-apple-macos",
          "aarch64-unknown-linux-gnu",
          ""
        ]
      expectedKeys =
        [ "mlf-ncg",
          "mlf-ncg-darwin-arm64-v1",
          "darwin-arm64",
          "arm64-generic",
          "mlf_require_runtime_v10_abi",
          "mach-o-64-le-mh-object-v1"
        ]
   in L.all (Target.matchesTargetTriple Target.TargetDarwinArm64) valid
        && L.all (\t -> L.not (Target.matchesTargetTriple Target.TargetDarwinArm64 t)) invalidTriples
        && L.eqList eqString (Target.targetKeyFields Target.TargetDarwinArm64 "mlf_require_runtime_v10_abi") expectedKeys

checkBytesAt :: ByteArray -> Int -> [Int] -> IO ()
checkBytesAt bytes offset expected = case expected of
  [] -> ioReturn ()
  x : rest -> do
    actual <- readByteArray bytes offset
    if actual == x
      then checkBytesAt bytes (offset + 1) rest
      else panic ("byte mismatch at offset " ++ showInt offset)

-- Verify signed negative inline pointer addend and local page-pair emission
-- (PAGEOFF12 before PAGE21 with ADD x0, x0, #0 patch) for an exported symbol.
extraMachOChecks :: IO ()
extraMachOChecks =
  let built = do
        withFn <- addFunction "exportedFn" Exported [AAddress (X 0) "exportedData", ARet] emptyObject
        addStatic (Static "exportedData" Exported ReadOnly 8 [Pointer "exportedFn" (0 - 16)]) withFn
   in case built of
        Left err -> panic err
        Right obj -> do
          result <- objectBytes obj
          case result of
            Left err -> panic err
            Right bytes -> do
              -- __TEXT,__text starts at 480 (12 bytes: ADRP, LDR, RET).
              -- Local exported symbol page pair patches word at 484 to ADD x0, x0, #0.
              checkBytesAt bytes 484 [0x00, 0x00, 0x00, 0x91]
              -- __DATA,__const starts at alignTo (480 + 12) 8 = 496; inline -16 LE.
              checkBytesAt bytes 496 [0xf0, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]
              -- Text relocations start at alignTo (480 + 24) 8 = 504:
              -- descending PAGEOFF12 (offset 4, flag 0x4c) then PAGE21 (offset 0, flag 0x3d).
              checkBytesAt bytes 504 [0x04, 0x00, 0x00, 0x00]
              checkBytesAt bytes 511 [0x4c]
              checkBytesAt bytes 512 [0x00, 0x00, 0x00, 0x00]
              checkBytesAt bytes 519 [0x3d]

main :: IO ()
main = case fixture of
  Left err -> panic err
  Right obj -> do
    if rejects && boundaryWords && targetChecks && invalid (addFunction "state" Local [ARet] obj)
      then ioReturn () else panic "invalid physical program accepted"
    extraMachOChecks
    case addFunction "bad" Local [ABTail "message"] obj of
      Left err -> panic err
      Right invalidObject -> do
        attempt <- writeObject "rejected.o" invalidObject
        case attempt of
          Left _ -> ioReturn ()
          Right () -> panic "branch to data accepted"
    result <- writeObject "generated.o" obj
    case result of
      Left err -> panic err
      Right () -> do
        Instructions.writeExamples
        Instructions.writeMasks
