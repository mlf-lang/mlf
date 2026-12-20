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

import qualified Bootstrap.NCG.Arm64.Encode as E
import Bootstrap.NCG.Arm64.Physical
import qualified Bootstrap.NCG.COFF as COFF
import qualified Bootstrap.NCG.ELF as ELF
import Bootstrap.NCG.MachO
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.NCG.X86_64.Physical as X64
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Instructions
import MLF.Primitive

fixture :: Either String Object
fixture = do
  a <-
    addFunction
      "checkedBranch"
      Exported
      [ ACmpI (X 0) 7,
        ACond CLT 1,
        ASubI (X 0) (X 0) 2,
        ARet,
        ALabel 1,
        AAddI (X 0) (X 0) 9,
        ARet
      ]
      emptyObject
  b <-
    addFunction
      "callHost"
      Exported
      [ AStpPre (X 29) (X 30) SP (0 - 16),
        AMov (X 29) SP,
        AAddress (X 1) "externalDatum",
        ALoad 64 (X 1) (X 1) 0,
        AAdd (X 0) (X 0) (X 1),
        ABL "externalFunction",
        ALdpPost (X 29) (X 30) SP 16,
        ARet
      ]
      a
  c <-
    addFunction
      "readPrivate"
      Exported
      [AAddress (X 0) "privatePair", ALoad 64 (X 0) (X 0) 8, ARet]
      b
  d <-
    addStatic
      ( Static
          "metadata"
          Exported
          ReadOnly
          16
          [Pointer "privatePair" 8, Pointer "externalFunction" 0, Pointer "checkedBranch" 0]
      )
      c
  e <- addStatic (Static "privatePair" Local ReadOnly 8 [Word64 17, Word64 41]) d
  f <- addStatic (Static "message" Exported ReadOnly 1 [UTF8 "λ雪" True]) e
  addStatic
    ( Static
        "state"
        Exported
        Writable
        16
        [Word32 0x98765432, Bytes [7, 0, 255], Byte 8, Zeros 8, Pointer "externalDatum" 0]
    )
    f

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
  L.all
    invalid
    [ bad [],
      bad [ALabel 0, ALabel 0, ARet],
      bad [AB 9, ARet],
      bad [AB 1, ALabel 1],
      bad [AMov (X 0) (VInt 1)],
      bad [AMov (W 0) (VW 1)],
      bad [AFMov (D 0) (VFloat 1)],
      bad [AAddLSL (W 0) (W 1) (W 2) 32],
      bad [AAddLSL (X 0) (X 1) (X 2) (0 - 1)],
      bad [AAdd (X 0) (W 1) (X 2)],
      bad [AAddI XZR (X 0) 1],
      bad [AAddI (X 0) (X 0) 4097],
      bad [AAndI (X 0) (X 0) 0],
      bad [AAndI (W 0) (W 0) 0xffffffff],
      bad [AMovK (W 0) 1 32],
      bad [AMovZ (X 0) 65536 0],
      bad [AAddress (X 18) "ext"],
      bad [ALoad 64 (X 31) SP 0],
      bad [ALoad 64 (W 1) SP 8],
      bad [AStore 8 (W 0) SP 4096],
      bad [AStore 32 (W 0) SP (0 - 257)],
      bad [ALdp (X 1) (X 1) SP 0],
      bad [AStpPre (X 1) (X 0) (X 1) 16],
      bad [ASBFX (X 0) (X 1) 32 33],
      bad [AFMov (D 32) (D 0)],
      bad [ABLR SP],
      bad [AAddress XZR "invalid"],
      addStatic (Static "bad" Local Writable 3 [Byte 0]) emptyObject,
      addStatic (Static "bad" Local Writable 8 [Byte 256]) emptyObject,
      addStatic (Static "bad" Local Writable 8 [Byte 1, Pointer "ext" 0]) emptyObject,
      addStatic (Static "bad" Local Writable 8 [Zeros 2147483647, Byte 1]) emptyObject
    ]
    && L.all
      unencodable
      [ E.encode (AB 0) 134217728,
        E.encode (ACond CEQ 0) 1048576,
        E.encode (ATBZ (X 1) 63 0) 32768,
        E.encode (AB 0) 2,
        E.encode (AB 0) (0 - 134217732),
        E.encode (ACBZ (X 1) 0) (0 - 1048580),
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
      expectedDarwinKeys =
        [ "mlf-ncg",
          "mlf-ncg-darwin-arm64-v1",
          "darwin-arm64",
          "arm64-generic",
          "mlf_require_runtime_v10_abi",
          "mach-o-64-le-mh-object-v1"
        ]
      validLinux =
        [ "aarch64-unknown-linux-gnu",
          "aarch64-linux-gnu",
          "aarch64-unknown-linux-musl",
          "aarch64-linux-musl",
          "arm64-unknown-linux-gnu",
          "arm64-linux-gnu",
          "arm64-unknown-linux-musl",
          "arm64-linux-musl"
        ]
      invalidLinux =
        [ "aarch64-unknown-linux-gnuBAD",
          "aarch64-unknown-linux-gnueabi",
          "aarch64-apple-linux-gnu",
          "x86_64-unknown-linux-gnu",
          "arm64-apple-macos",
          ""
        ]
      expectedLinuxKeys =
        [ "mlf-ncg",
          "mlf-ncg-linux-arm64-v1",
          "linux-arm64",
          "arm64-generic",
          "mlf_require_runtime_v10_abi",
          "elf-64-le-et-rel-v1"
        ]
      validX86_64 =
        [ "x86_64-unknown-linux-gnu",
          "x86_64-pc-linux-gnu",
          "x86_64-linux-gnu",
          "x86_64-unknown-linux-musl",
          "x86_64-pc-linux-musl",
          "x86_64-linux-musl",
          "amd64-unknown-linux-gnu",
          "amd64-pc-linux-gnu",
          "amd64-linux-gnu",
          "amd64-unknown-linux-musl",
          "amd64-pc-linux-musl",
          "amd64-linux-musl"
        ]
      invalidX86_64 =
        [ "x86_64-unknown-linux-gnuBAD",
          "x86_64-pc-linux-gnuBAD",
          "x86_64-pc-linux-gnux32",
          "x86_64-apple-darwin",
          "x86_64-pc-windows-msvc",
          "aarch64-unknown-linux-gnu",
          ""
        ]
      expectedX86_64Keys =
        [ "mlf-ncg",
          "mlf-ncg-linux-x86_64-v1",
          "linux-x86_64",
          "x86-64-v2",
          "mlf_require_runtime_v10_abi",
          "elf-64-le-et-rel-v1"
        ]
      validWin64 =
        [ "x86_64-pc-windows-gnu",
          "x86_64-w64-windows-gnu",
          "x86_64-w64-mingw32",
          "x86_64-unknown-windows-gnu",
          "x86_64-windows-gnu",
          "amd64-pc-windows-gnu",
          "amd64-w64-windows-gnu",
          "amd64-w64-mingw32",
          "amd64-unknown-windows-gnu",
          "amd64-windows-gnu"
        ]
      invalidWin64 =
        [ "x86_64-pc-windows-msvc",
          "x86_64-pc-windows-gnuBAD",
          "x86_64-w64-mingw32BAD",
          "x86_64-pc-windows-cygnus",
          "aarch64-pc-windows-gnu",
          "x86_64-unknown-linux-gnu",
          ""
        ]
      expectedWin64Keys =
        [ "mlf-ncg",
          "mlf-ncg-windows-x86_64-v1",
          "windows-x86_64",
          "x86-64-v2",
          "mlf_require_runtime_v10_abi",
          "coff-64-le-amd64-v1"
        ]
      hostChecks = case (Target.hostTarget "Darwin" "arm64", Target.hostTarget "Linux" "aarch64", Target.hostTarget "Linux" "x86_64", Target.hostTarget "Windows" "x86_64", Target.hostTarget "Windows" "AMD64", Target.hostTarget "Linux" "riscv64") of
        (Just d, Just l, Just x, Just w1, Just w2, Nothing) ->
          Target.eqTarget d Target.TargetDarwinArm64
            && Target.eqTarget l Target.TargetLinuxArm64
            && Target.eqTarget x Target.TargetLinuxX86_64
            && Target.eqTarget w1 Target.TargetWindowsX86_64
            && Target.eqTarget w2 Target.TargetWindowsX86_64
            && eqString (Target.targetSymbolPrefix d) "_"
            && eqString (Target.targetSymbolPrefix l) ""
            && eqString (Target.targetSymbolPrefix x) ""
            && eqString (Target.targetSymbolPrefix w1) ""
        _ -> False
   in L.all (Target.matchesTargetTriple Target.TargetDarwinArm64) valid
        && L.all (\t -> L.not (Target.matchesTargetTriple Target.TargetDarwinArm64 t)) invalidTriples
        && L.eqList eqString (Target.targetKeyFields Target.TargetDarwinArm64 "mlf_require_runtime_v10_abi") expectedDarwinKeys
        && L.all (Target.matchesTargetTriple Target.TargetLinuxArm64) validLinux
        && L.all (\t -> L.not (Target.matchesTargetTriple Target.TargetLinuxArm64 t)) invalidLinux
        && L.eqList eqString (Target.targetKeyFields Target.TargetLinuxArm64 "mlf_require_runtime_v10_abi") expectedLinuxKeys
        && L.all (Target.matchesTargetTriple Target.TargetLinuxX86_64) validX86_64
        && L.all (\t -> L.not (Target.matchesTargetTriple Target.TargetLinuxX86_64 t)) invalidX86_64
        && L.eqList eqString (Target.targetKeyFields Target.TargetLinuxX86_64 "mlf_require_runtime_v10_abi") expectedX86_64Keys
        && L.all (Target.matchesTargetTriple Target.TargetWindowsX86_64) validWin64
        && L.all (\t -> L.not (Target.matchesTargetTriple Target.TargetWindowsX86_64 t)) invalidWin64
        && L.eqList eqString (Target.targetKeyFields Target.TargetWindowsX86_64 "mlf_require_runtime_v10_abi") expectedWin64Keys
        && hostChecks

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

readHalfLE :: ByteArray -> Int -> IO Int
readHalfLE bytes offset = do
  a <- readByteArray bytes offset
  b <- readByteArray bytes (offset + 1)
  ioReturn (a + shiftLInt b 8)

readWordLE :: ByteArray -> Int -> IO Int
readWordLE bytes offset = do
  a <- readByteArray bytes offset
  b <- readByteArray bytes (offset + 1)
  c <- readByteArray bytes (offset + 2)
  d <- readByteArray bytes (offset + 3)
  ioReturn (a + shiftLInt b 8 + shiftLInt c 16 + shiftLInt d 24)

assertEq :: String -> Int -> Int -> IO ()
assertEq label expected actual =
  if expected == actual
    then ioReturn ()
    else panic (label ++ ": expected " ++ showInt expected ++ ", got " ++ showInt actual)

checkSymbolName :: ByteArray -> Int -> Int -> Int -> [Int] -> IO ()
checkSymbolName bytes symOff strOff symIdx expectedBytes = do
  nameOff <- readWordLE bytes (symOff + symIdx * 24)
  checkBytesAt bytes (strOff + nameOff) (L.snoc expectedBytes 0)

checkRela :: ByteArray -> Int -> Int -> Int -> Int -> Int -> Int -> [Int] -> IO ()
checkRela bytes symOff strOff entryOff expectedOffset expectedType expectedSym expectedName = do
  rOff <- readWordLE bytes entryOff
  rType <- readWordLE bytes (entryOff + 8)
  rSym <- readWordLE bytes (entryOff + 12)
  assertEq "ELF rela r_offset" expectedOffset rOff
  assertEq "ELF rela r_type" expectedType rType
  assertEq "ELF rela r_sym" expectedSym rSym
  checkSymbolName bytes symOff strOff expectedSym expectedName

extraELFChecks :: IO ()
extraELFChecks =
  let built = do
        a <- ELF.addFunction "localFn" Local [AAddress (X 0) "roData", ABL "exportedFn", ARet] ELF.emptyObject
        b <- ELF.addFunction "exportedFn" Exported [AAddress (X 1) "extSym", ABTail "extTail"] a
        c <- ELF.addStatic (Static "roData" Exported ReadOnly 8 [Pointer "exportedFn" (0 - 16)]) b
        ELF.addStatic (Static "rwData" Local Writable 8 [Pointer "localFn" 8]) c
   in case built of
        Left err -> panic err
        Right obj -> do
          -- Both Call26 (ABL) and Jump26 (ABTail) must reject branches to data symbols.
          case ELF.addFunction "badCall" Local [ABL "roData"] obj of
            Left err -> panic err
            Right badObj -> do
              res <- ELF.objectBytes badObj
              case res of
                Left _ -> ioReturn ()
                Right _ -> panic "ELF Call26 to data accepted"
          case ELF.addFunction "badTail" Local [ABTail "roData"] obj of
            Left err -> panic err
            Right badObj -> do
              res <- ELF.objectBytes badObj
              case res of
                Left _ -> ioReturn ()
                Right _ -> panic "ELF Jump26 to data accepted"
          result <- ELF.objectBytes obj
          case result of
            Left err -> panic err
            Right bytes -> do
              checkBytesAt bytes 0 [0x7f, 0x45, 0x4c, 0x46, 2, 1, 1]
              eType <- readHalfLE bytes 16
              eMachine <- readHalfLE bytes 18
              eShNum <- readHalfLE bytes 60
              eShStrNdx <- readHalfLE bytes 62
              assertEq "ELF e_type" 1 eType
              assertEq "ELF e_machine" 183 eMachine
              assertEq "ELF e_shnum" 11 eShNum
              assertEq "ELF e_shstrndx" 10 eShStrNdx
              eShOff <- readWordLE bytes 40
              -- Read section offsets/sizes from section headers.
              textOff <- readWordLE bytes (eShOff + 64 + 24)
              roOff <- readWordLE bytes (eShOff + 128 + 24)
              rwOff <- readWordLE bytes (eShOff + 192 + 24)
              roFlags <- readWordLE bytes (eShOff + 128 + 8)
              noteFlags <- readWordLE bytes (eShOff + 256 + 8)
              textRelaOff <- readWordLE bytes (eShOff + 5 * 64 + 24)
              textRelaSize <- readWordLE bytes (eShOff + 5 * 64 + 32)
              roRelaOff <- readWordLE bytes (eShOff + 6 * 64 + 24)
              rwRelaOff <- readWordLE bytes (eShOff + 7 * 64 + 24)
              symOff <- readWordLE bytes (eShOff + 8 * 64 + 24)
              symSize <- readWordLE bytes (eShOff + 8 * 64 + 32)
              symInfo <- readWordLE bytes (eShOff + 8 * 64 + 44)
              strOff <- readWordLE bytes (eShOff + 9 * 64 + 24)
              assertEq "ELF .rela.text sh_offset" 112 textRelaOff
              assertEq "ELF .rela.text sh_size" 144 textRelaSize
              assertEq "ELF .rela.data.rel.ro sh_offset" 256 roRelaOff
              assertEq "ELF .rela.data sh_offset" 280 rwRelaOff
              assertEq "ELF .symtab sh_offset" 304 symOff
              assertEq "ELF .symtab sh_size (8 entries)" 192 symSize
              assertEq "ELF .symtab sh_info (1 + $x + 2 locals)" 4 symInfo
              assertEq "ELF .strtab sh_offset" 496 strOff
              assertEq "ELF .data.rel.ro flags" 3 roFlags
              assertEq "ELF .note.GNU-stack flags" 0 noteFlags
              -- Local page-pair patches +4 to ADD x0, x0, #0; external page-pair keeps LDR x1, [x1, #0].
              checkBytesAt bytes (textOff + 4) [0x00, 0x00, 0x00, 0x91]
              checkBytesAt bytes (textOff + 20) [0x21, 0x00, 0x40, 0xf9]
              -- .data.rel.ro and .data stay zeroed (RELA holds signed addends).
              checkBytesAt bytes roOff [0, 0, 0, 0, 0, 0, 0, 0]
              checkBytesAt bytes rwOff [0, 0, 0, 0, 0, 0, 0, 0]
              -- Verify standalone AAELF64 "$x" mapping symbol at sym[1] and "$x\0" at .strtab+1.
              let mapOff = symOff + 24
              mapName <- readWordLE bytes mapOff
              mapInfo <- readByteArray bytes (mapOff + 4)
              mapOther <- readByteArray bytes (mapOff + 5)
              mapShndx <- readHalfLE bytes (mapOff + 6)
              mapValLo <- readWordLE bytes (mapOff + 8)
              mapValHi <- readWordLE bytes (mapOff + 12)
              mapSizeLo <- readWordLE bytes (mapOff + 16)
              mapSizeHi <- readWordLE bytes (mapOff + 20)
              assertEq "ELF sym1 ($x) st_name" 1 mapName
              assertEq "ELF sym1 ($x) st_info" 0 mapInfo
              assertEq "ELF sym1 ($x) st_other" 0 mapOther
              assertEq "ELF sym1 ($x) st_shndx" 1 mapShndx
              assertEq "ELF sym1 ($x) st_value lo" 0 mapValLo
              assertEq "ELF sym1 ($x) st_value hi" 0 mapValHi
              assertEq "ELF sym1 ($x) st_size lo" 0 mapSizeLo
              assertEq "ELF sym1 ($x) st_size hi" 0 mapSizeHi
              checkSymbolName bytes symOff strOff 1 [36, 120]
              -- Verify .symtab entry 2 ("localFn") has no leading '_' and exportedFn (sym[4]) has section-relative st_value 16.
              sym2Info <- readByteArray bytes (symOff + 2 * 24 + 4)
              sym2NameOff <- readWordLE bytes (symOff + 2 * 24)
              assertEq "ELF sym2 st_name" 4 sym2NameOff
              assertEq "ELF sym2 st_info" 2 sym2Info
              checkSymbolName bytes symOff strOff 2 [108, 111, 99, 97, 108, 70, 110]
              sym4Val <- readWordLE bytes (symOff + 4 * 24 + 8)
              assertEq "ELF exportedFn section-relative st_value" 16 sym4Val
              -- Verify signed addends and target symbol names/offsets in .rela.data.rel.ro and .rela.data.
              checkRela bytes symOff strOff roRelaOff 0 257 4 [101, 120, 112, 111, 114, 116, 101, 100, 70, 110]
              roRelaAddLo <- readWordLE bytes (roRelaOff + 16)
              roRelaAddHi <- readWordLE bytes (roRelaOff + 20)
              assertEq "ELF ro addend lo (-16)" 0xfffffff0 roRelaAddLo
              assertEq "ELF ro addend hi (-16)" 0xffffffff roRelaAddHi
              checkRela bytes symOff strOff rwRelaOff 0 257 2 [108, 111, 99, 97, 108, 70, 110]
              rwRelaAddLo <- readWordLE bytes (rwRelaOff + 16)
              rwRelaAddHi <- readWordLE bytes (rwRelaOff + 20)
              assertEq "ELF rw addend lo (8)" 8 rwRelaAddLo
              assertEq "ELF rw addend hi (8)" 0 rwRelaAddHi
              -- Verify all 6 .rela.text entries (offset, type, sym index, symbol name) in reverse fixup order.
              checkRela bytes symOff strOff textRelaOff 24 282 7 [101, 120, 116, 84, 97, 105, 108]
              checkRela bytes symOff strOff (textRelaOff + 24) 16 311 6 [101, 120, 116, 83, 121, 109]
              checkRela bytes symOff strOff (textRelaOff + 48) 20 312 6 [101, 120, 116, 83, 121, 109]
              checkRela bytes symOff strOff (textRelaOff + 72) 8 283 4 [101, 120, 112, 111, 114, 116, 101, 100, 70, 110]
              checkRela bytes symOff strOff (textRelaOff + 96) 0 275 5 [114, 111, 68, 97, 116, 97]
              checkRela bytes symOff strOff (textRelaOff + 120) 4 277 5 [114, 111, 68, 97, 116, 97]
              -- Data-only ELF64 object (codeSize == 0) must not emit "$x".
              case ELF.addStatic (Static "onlyData" Exported ReadOnly 8 [Word64 1]) ELF.emptyObject of
                Left err -> panic err
                Right dataOnly -> do
                  dataRes <- ELF.objectBytes dataOnly
                  case dataRes of
                    Left err -> panic err
                    Right dataBytes -> do
                      dShOff <- readWordLE dataBytes 40
                      dSymSize <- readWordLE dataBytes (dShOff + 512 + 32)
                      dSymInfo <- readWordLE dataBytes (dShOff + 512 + 44)
                      assertEq "ELF data-only .symtab sh_size (STN_UNDEF + onlyData)" 48 dSymSize
                      assertEq "ELF data-only .symtab sh_info (no $x)" 1 dSymInfo

extraX86_64ELFChecks :: IO ()
extraX86_64ELFChecks =
  let built = do
        a <-
          ELF.addX86_64Function
            "localFn"
            Local
            [X64.XLeaSym X64.rax "roData", X64.XCallSym "exportedFn", X64.XRet]
            ELF.emptyX86_64Object
        b <-
          ELF.addX86_64Function
            "exportedFn"
            Exported
            [X64.XLeaSym X64.r10 "extSym", X64.XJmpSym "extTail"]
            a
        c <- ELF.addX86_64Static (Static "roData" Exported ReadOnly 8 [Pointer "exportedFn" (0 - 16)]) b
        ELF.addX86_64Static (Static "rwData" Local Writable 8 [Pointer "localFn" 8]) c
   in case built of
        Left err -> panic err
        Right obj -> do
          case ELF.addX86_64Function "badCall" Local [X64.XCallSym "roData"] obj of
            Left err -> panic err
            Right badObj -> do
              res <- ELF.x86_64ObjectBytes badObj
              case res of
                Left _ -> ioReturn ()
                Right _ -> panic "ELF x86_64 RelPC32 call to data accepted"
          result <- ELF.x86_64ObjectBytes obj
          case result of
            Left err -> panic err
            Right bytes -> do
              checkBytesAt bytes 0 [0x7f, 0x45, 0x4c, 0x46, 2, 1, 1]
              eType <- readHalfLE bytes 16
              eMachine <- readHalfLE bytes 18
              eShNum <- readHalfLE bytes 60
              eShStrNdx <- readHalfLE bytes 62
              assertEq "X86_64 ELF e_type" 1 eType
              assertEq "X86_64 ELF e_machine" 62 eMachine
              assertEq "X86_64 ELF e_shnum" 11 eShNum
              assertEq "X86_64 ELF e_shstrndx" 10 eShStrNdx
              eShOff <- readWordLE bytes 40
              textOff <- readWordLE bytes (eShOff + 64 + 24)
              roOff <- readWordLE bytes (eShOff + 128 + 24)
              rwOff <- readWordLE bytes (eShOff + 192 + 24)
              textRelaOff <- readWordLE bytes (eShOff + 5 * 64 + 24)
              textRelaSize <- readWordLE bytes (eShOff + 5 * 64 + 32)
              roRelaOff <- readWordLE bytes (eShOff + 6 * 64 + 24)
              rwRelaOff <- readWordLE bytes (eShOff + 7 * 64 + 24)
              symOff <- readWordLE bytes (eShOff + 8 * 64 + 24)
              symSize <- readWordLE bytes (eShOff + 8 * 64 + 32)
              symInfo <- readWordLE bytes (eShOff + 8 * 64 + 44)
              strOff <- readWordLE bytes (eShOff + 9 * 64 + 24)
              -- 7 entries: STN_UNDEF + 2 locals + 2 globals + 2 undefined (NO "$x"!).
              assertEq "X86_64 ELF .symtab sh_size (no $x)" 168 symSize
              assertEq "X86_64 ELF .symtab sh_info (1 + 2 locals, no $x)" 3 symInfo
              assertEq "X86_64 ELF .rela.text sh_size (4 relocs)" 96 textRelaSize
              -- localFn: local RipRel32 stays LEA (0x8d); exportedFn (+13): external RipRel32 rewritten to MOV (0x8b)!
              checkBytesAt bytes textOff [0x48, 0x8d, 0x05, 0, 0, 0, 0]
              checkBytesAt bytes (textOff + 13) [0x4c, 0x8b, 0x15, 0, 0, 0, 0]
              -- .data.rel.ro and .data pointer slots stay zeroed (addends in RELA).
              checkBytesAt bytes roOff [0, 0, 0, 0, 0, 0, 0, 0]
              checkBytesAt bytes rwOff [0, 0, 0, 0, 0, 0, 0, 0]
              -- Verify sym[1] is "localFn" (not "$x") and exportedFn (sym[3]) has st_value 13.
              checkSymbolName bytes symOff strOff 1 [108, 111, 99, 97, 108, 70, 110]
              sym3Val <- readWordLE bytes (symOff + 3 * 24 + 8)
              assertEq "X86_64 ELF exportedFn st_value" 13 sym3Val
              -- Verify .rela.text entries (reverse fixup order):
              --   extTail (PLT32=4 @ 21), extSym (REX_GOTPCRELX=42 @ 16),
              --   exportedFn (PLT32=4 @ 8), roData (PC32=2 @ 3), all addend -4.
              checkRela bytes symOff strOff textRelaOff 21 4 6 [101, 120, 116, 84, 97, 105, 108]
              checkRela bytes symOff strOff (textRelaOff + 24) 16 42 5 [101, 120, 116, 83, 121, 109]
              checkRela bytes symOff strOff (textRelaOff + 48) 8 4 3 [101, 120, 112, 111, 114, 116, 101, 100, 70, 110]
              checkRela bytes symOff strOff (textRelaOff + 72) 3 2 4 [114, 111, 68, 97, 116, 97]
              addLo <- readWordLE bytes (textRelaOff + 16)
              addHi <- readWordLE bytes (textRelaOff + 20)
              assertEq "X86_64 ELF text addend lo (-4)" 0xfffffffc addLo
              assertEq "X86_64 ELF text addend hi (-4)" 0xffffffff addHi
              -- Verify data relocs use R_X86_64_64 (1) with signed addends (-16 and +8).
              checkRela bytes symOff strOff roRelaOff 0 1 3 [101, 120, 112, 111, 114, 116, 101, 100, 70, 110]
              checkRela bytes symOff strOff rwRelaOff 0 1 1 [108, 111, 99, 97, 108, 70, 110]

extraX86_64COFFChecks :: IO ()
extraX86_64COFFChecks =
  let built = do
        a <-
          COFF.addX86_64Function
            "localFn"
            Local
            [X64.XLeaSym X64.rax "roData", X64.XCallSym "exportedFn", X64.XRet]
            COFF.emptyX86_64Object
        b <-
          COFF.addX86_64Function
            "exportedFn"
            Exported
            [X64.XLeaSym X64.r10 "extSym", X64.XJmpSym "extTail"]
            a
        c <- COFF.addX86_64Static (Static "roData" Exported ReadOnly 8 [Pointer "exportedFn" (0 - 16)]) b
        COFF.addX86_64Static (Static "rwData" Local Writable 8 [Pointer "localFn" 8]) c
   in case built of
        Left err -> panic err
        Right obj -> do
          result <- COFF.x86_64ObjectBytes obj
          case result of
            Left err -> panic err
            Right bytes -> do
              machine <- readHalfLE bytes 0
              nsecs <- readHalfLE bytes 2
              optSz <- readHalfLE bytes 16
              assertEq "X86_64 COFF Machine" 0x8664 machine
              assertEq "X86_64 COFF NumberOfSections" 3 nsecs
              assertEq "X86_64 COFF SizeOfOptionalHeader" 0 optSz
              textOff <- readWordLE bytes (20 + 20)
              roOff <- readWordLE bytes (60 + 20)
              rwOff <- readWordLE bytes (100 + 20)
              textNrel <- readHalfLE bytes (20 + 32)
              roNrel <- readHalfLE bytes (60 + 32)
              rwNrel <- readHalfLE bytes (100 + 32)
              assertEq "X86_64 COFF .text relocs" 4 textNrel
              assertEq "X86_64 COFF .rdata relocs" 1 roNrel
              assertEq "X86_64 COFF .data relocs" 1 rwNrel
              -- Both local and external RipRel32 stay LEA (0x8d) with inline 0 disp32 (NO GOT rewrite!).
              checkBytesAt bytes textOff [0x48, 0x8d, 0x05, 0, 0, 0, 0]
              checkBytesAt bytes (textOff + 13) [0x4c, 0x8d, 0x15, 0, 0, 0, 0]
              -- Signed inline addends (-16 and +8) stored directly in .rdata and .data.
              checkBytesAt bytes roOff [0xf0, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff]
              checkBytesAt bytes rwOff [8, 0, 0, 0, 0, 0, 0, 0]
              -- Production structural COFF64 validator accepts the emitted object.
              valid <- COFF.validateCOFF64 16777216 bytes
              case valid of
                Left err -> panic ("validateCOFF64 rejected valid COFF64 object: " ++ err)
                Right () -> ioReturn ()
              -- P2-2: RelPC32 branch/call targeting defined .rdata or .data symbols must be rejected.
              case COFF.addX86_64Function "badCallData" Local [X64.XCallSym "roData", X64.XRet] obj of
                Left err -> panic err
                Right badObj -> do
                  attempt <- COFF.x86_64ObjectBytes badObj
                  case attempt of
                    Left _ -> ioReturn ()
                    Right _ -> panic "COFF64 RelPC32 call to .rdata accepted"
              case COFF.addX86_64Function "badJmpData" Local [X64.XJmpSym "rwData"] obj of
                Left err -> panic err
                Right badObj -> do
                  attempt <- COFF.x86_64ObjectBytes badObj
                  case attempt of
                    Left _ -> ioReturn ()
                    Right _ -> panic "COFF64 RelPC32 jump to .data accepted"

main :: IO ()
main = case fixture of
  Left err -> panic err
  Right obj -> do
    if rejects && boundaryWords && targetChecks && invalid (addFunction "state" Local [ARet] obj)
      then ioReturn ()
      else panic "invalid physical program accepted"
    extraMachOChecks
    extraELFChecks
    extraX86_64ELFChecks
    extraX86_64COFFChecks
    case addFunction "bad" Local [ABL "message"] obj of
      Left err -> panic err
      Right invalidObject -> do
        attempt <- writeObject "rejected.o" invalidObject
        case attempt of
          Left _ -> ioReturn ()
          Right () -> panic "Call26 branch to data accepted"
    case addFunction "bad" Local [ABTail "message"] obj of
      Left err -> panic err
      Right invalidObject -> do
        attempt <- writeObject "rejected.o" invalidObject
        case attempt of
          Left _ -> ioReturn ()
          Right () -> panic "Jump26 branch to data accepted"
    result <- writeObject "generated.o" obj
    case result of
      Left err -> panic err
      Right () -> do
        Instructions.writeExamples
        Instructions.writeMasks
