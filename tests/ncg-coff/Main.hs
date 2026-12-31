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

import qualified Bootstrap.NCG.COFF as COFF
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.X86_64.Encode as Encode
import qualified Bootstrap.NCG.X86_64.Physical as X
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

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

assertLeft :: forall a. String -> Either String a -> IO ()
assertLeft label result = case result of
  Left msg -> if stringLength msg > 0 then ioReturn () else panic (label ++ ": empty error")
  Right _ -> panic (label ++ ": unexpectedly accepted")

utf8Name8 :: String
utf8Name8 = "u8_" ++ stringFromCode 0x03bb ++ stringFromCode 0x96ea

utf8Name9 :: String
utf8Name9 = "u9_" ++ stringFromCode 0x03bb ++ stringFromCode 0x96ea ++ "a"

normalObject :: Either String COFF.Object
normalObject = do
  a <-
    COFF.addFunctionBytes
      "localFn"
      Local
      [0x48, 0x8d, 0x05, 0, 0, 0, 0, 0xe8, 0, 0, 0, 0, 0xc3]
      [(3, "roData", COFF.RelRel32), (8, "exportedLongFunctionName", COFF.RelRel32)]
      COFF.emptyObject
  b <-
    COFF.addFunctionBytes
      "exportedLongFunctionName"
      Exported
      [0x48, 0x8b, 0x05, 0, 0, 0, 0, 0xe9, 0, 0, 0, 0]
      [(3, "extSymLongName", COFF.RelRel32), (8, "extTail", COFF.RelRel32)]
      a
  c <- COFF.addFunctionBytes "exact8ch" Exported [0x90, 0xc3] [] b
  d <-
    COFF.addFunctionBytes
      "metaRef"
      Local
      [0x34, 0x12, 0x00, 0x00, 0xf8, 0xff, 0xff, 0xff]
      [(0, "roData", COFF.RelAddr32Nb), (4, "rwData", COFF.RelSecrel)]
      c
  e <- COFF.addFunctionBytes utf8Name9 Local [0xc3] [] d
  f <- COFF.addFunctionBytes utf8Name8 Exported [0xc3] [] e
  g <-
    COFF.addStatic
      (Static "roData" Exported ReadOnly 8 [Pointer "exportedLongFunctionName" (0 - 16), Word64 0x1122334455667788])
      f
  COFF.addStatic
    (Static "rwData" Local Writable 16 [Pointer "localFn" 8, UTF8 "mlf-coff64" True])
    g

padZeros :: Int -> String -> String
padZeros width digits =
  let pad acc =
        if stringLength acc >= width
          then acc
          else
            let next = "0" ++ acc
             in seq next (pad next)
   in pad digits

padDigits :: Int -> Int -> String
padDigits width n = padZeros width (showInt n)

addInterleavedStress :: Int -> COFF.Object -> Either String COFF.Object
addInterleavedStress i obj =
  seq
    i
    ( if i < 0
        then Right obj
        else
          let suffix = padDigits 4 i
              importName = "import_long_sym_" ++ padDigits 5 (i * 20)
           in case COFF.addFunctionBytes ("lf_" ++ suffix) Local [0xc3] [] obj of
                Left err -> Left err
                Right o1 ->
                  case COFF.addStatic (Static ("local_long_fn_" ++ suffix) Local Writable 8 [Word64 i]) o1 of
                    Left err -> Left err
                    Right o2 ->
                      case COFF.addFunctionBytes ("ef_" ++ suffix) Exported [0xc3] [] o2 of
                        Left err -> Left err
                        Right o3 ->
                          case COFF.addStatic (Static ("export_long_fn_" ++ suffix) Exported ReadOnly 8 [Pointer importName (i - 250)]) o3 of
                            Left err -> Left err
                            Right o4 -> addInterleavedStress (i - 1) o4
    )

stressCallRelocs :: Int -> [(Int, String, COFF.CoffRelocKind)] -> [(Int, String, COFF.CoffRelocKind)]
stressCallRelocs j acc =
  seq
    j
    ( seq
        acc
        ( if j < 0
            then acc
            else stressCallRelocs (j - 1) ((j * 5 + 1, "import_long_sym_" ++ padDigits 5 j, COFF.RelRel32) : acc)
        )
    )

repeatPointers :: Int -> [Datum] -> [Datum]
repeatPointers remaining acc =
  seq
    remaining
    ( seq
        acc
        ( if remaining == 0
            then acc
            else repeatPointers (remaining - 1) (Pointer "extTarget" 0 : acc)
        )
    )

repeatCallRelocs :: Int -> [(Int, String, COFF.CoffRelocKind)] -> [(Int, String, COFF.CoffRelocKind)]
repeatCallRelocs i acc =
  seq
    i
    ( seq
        acc
        ( if i < 0
            then acc
            else repeatCallRelocs (i - 1) ((i * 5 + 1, "extTarget", COFF.RelRel32) : acc)
        )
    )

fillCalls :: ByteArray -> Int -> Int -> IO ()
fillCalls buf count i =
  if i == count
    then ioReturn ()
    else do
      writeByteArray buf (i * 5) 0xe8
      fillCalls buf count (i + 1)

writeChecked :: String -> COFF.Object -> IO ByteArray
writeChecked path obj = do
  result <- COFF.objectBytes obj
  case result of
    Left err -> panic (path ++ ": " ++ err)
    Right bytes -> do
      valid <- COFF.validateCOFF64 16777216 bytes
      case valid of
        Left err -> panic (path ++ " failed validateCOFF64: " ++ err)
        Right () -> do
          err <- writeByteFileOrError path bytes
          if eqString err ""
            then ioReturn bytes
            else panic (path ++ ": " ++ err)

clonePrefix :: ByteArray -> Int -> IO ByteArray
clonePrefix src len = do
  dst <- newByteArray len 0
  let copy i =
        if i == len
          then ioReturn dst
          else do
            b <- readByteArray src i
            writeByteArray dst i b
            copy (i + 1)
   in copy 0

putWordLE :: ByteArray -> Int -> Int -> IO ()
putWordLE buf off v = do
  writeByteArray buf off (andInt v 0xff)
  writeByteArray buf (off + 1) (andInt (shiftRInt v 8) 0xff)
  writeByteArray buf (off + 2) (andInt (shiftRInt v 16) 0xff)
  writeByteArray buf (off + 3) (andInt (shiftRInt v 24) 0xff)

putHalfLE :: ByteArray -> Int -> Int -> IO ()
putHalfLE buf off v = do
  writeByteArray buf off (andInt v 0xff)
  writeByteArray buf (off + 1) (andInt (shiftRInt v 8) 0xff)

validatorChecks :: ByteArray -> ByteArray -> ByteArray -> IO ()
validatorChecks normalBytes ovflTextBytes emptyBytes = do
  normLen <- lengthByteArray normalBytes
  emptyLen <- lengthByteArray emptyBytes
  -- 1. P1-2: overflow_text.obj sentinel count 65536 -> 65537 intrudes 10B into symtab.
  -- Mutate in-place and restore (overflow_text.obj is already written) to avoid
  -- cloning ~1 MiB three times under the interpreted seed.
  ovflRelaOff <- readWordLE ovflTextBytes (20 + 24)
  putWordLE ovflTextBytes ovflRelaOff 65537
  r1 <- COFF.validateCOFF64 16777216 ovflTextBytes
  putWordLE ovflTextBytes ovflRelaOff 65536
  assertLeft "overflow sentinel overlapping symtab" r1
  -- 2. P1-2: overflow sentinel non-zero SymbolTableIndex or Type.
  putWordLE ovflTextBytes (ovflRelaOff + 4) 1
  r2 <- COFF.validateCOFF64 16777216 ovflTextBytes
  putWordLE ovflTextBytes (ovflRelaOff + 4) 0
  assertLeft "overflow sentinel non-zero symIdx" r2
  putHalfLE ovflTextBytes (ovflRelaOff + 8) 1
  r3 <- COFF.validateCOFF64 16777216 ovflTextBytes
  putHalfLE ovflTextBytes (ovflRelaOff + 8) 0
  assertLeft "overflow sentinel non-zero type" r3
  -- 3. P1-2: OR 0x80 onto .text characteristics to bypass raw bounds.
  badTextChars <- clonePrefix normalBytes normLen
  origChars <- readWordLE normalBytes (20 + 36)
  putWordLE badTextChars (20 + 36) (orInt origChars 0x80)
  r4 <- COFF.validateCOFF64 16777216 badTextChars
  assertLeft "code section with uninit flag" r4
  -- 4. P1-2: Truncated 140-byte object (header + 3 section headers only).
  trunc140 <- clonePrefix normalBytes 140
  r5 <- COFF.validateCOFF64 16777216 trunc140
  assertLeft "truncated 140B COFF64" r5
  -- 5. P1-2: Zero symbols with non-zero PointerToSymbolTable pointing into header.
  badEmptySym <- clonePrefix emptyBytes emptyLen
  putWordLE badEmptySym 8 20
  r6 <- COFF.validateCOFF64 16777216 badEmptySym
  assertLeft "zero symbols with non-zero symtab pointer" r6
  -- 6. P1-2: Out-of-bounds relocation symbol index.
  normRelaOff <- readWordLE normalBytes (20 + 24)
  badRelSym <- clonePrefix normalBytes normLen
  putWordLE badRelSym (normRelaOff + 4) 999
  r7 <- COFF.validateCOFF64 16777216 badRelSym
  assertLeft "reloc symbol index out of range" r7
  -- 7. P1-2: Long symbol string offset past string table.
  normSymOff <- readWordLE normalBytes 8
  badStrOff <- clonePrefix normalBytes normLen
  putWordLE badStrOff (normSymOff + 3 * 18 + 4) 9999
  r8 <- COFF.validateCOFF64 16777216 badStrOff
  assertLeft "long symbol string offset out of range" r8
  -- 8. P1-2: Auxiliary symbol count exceeding symbol table.
  badAux <- clonePrefix normalBytes normLen
  writeByteArray badAux (normSymOff + 17) 25
  r9 <- COFF.validateCOFF64 16777216 badAux
  assertLeft "auxiliary symbol span past symtab" r9
  -- 9. Positive: valid BSS section (0x80 without 0x20/0x40, rawOff=0, rawSize=64) accepted.
  validBss <- clonePrefix emptyBytes emptyLen
  putWordLE validBss (100 + 16) 64
  putWordLE validBss (100 + 20) 0
  putWordLE validBss (100 + 36) 0xc0000080
  r10 <- COFF.validateCOFF64 16777216 validBss
  case r10 of
    Left err -> panic ("valid BSS rejected: " ++ err)
    Right () -> ioReturn ()
  -- 10. Positive: auxiliary symbol slot untargeted by relocs accepted (sym 3 naux=1 covers unreferenced sym 4).
  auxOk <- clonePrefix normalBytes normLen
  writeByteArray auxOk (normSymOff + 3 * 18 + 17) 1
  r11 <- COFF.validateCOFF64 16777216 auxOk
  case r11 of
    Left err -> panic ("valid auxiliary symbol rejected: " ++ err)
    Right () -> ioReturn ()
  -- 11. Negative: relocation targeting an auxiliary symbol slot rejected (sym 8 naux=1 covers reloc-targeted sym 9).
  auxTargetBad <- clonePrefix normalBytes normLen
  writeByteArray auxTargetBad (normSymOff + 8 * 18 + 17) 1
  r12 <- COFF.validateCOFF64 16777216 auxTargetBad
  assertLeft "reloc targeting auxiliary symbol slot" r12
  -- 12. P1 paired boundary: .rdata (rawSize=16) ADDR64 (width=8) at VA=8 PASS, VA=9 & VA=15 REJECT.
  rdataRelaOff <- readWordLE normalBytes (60 + 24)
  rdataVa8 <- clonePrefix normalBytes normLen
  putWordLE rdataVa8 rdataRelaOff 8
  r13 <- COFF.validateCOFF64 16777216 rdataVa8
  case r13 of
    Left err -> panic ("ADDR64 at exact .rdata end (VA=8) rejected: " ++ err)
    Right () -> ioReturn ()
  putWordLE rdataVa8 rdataRelaOff 9
  r14 <- COFF.validateCOFF64 16777216 rdataVa8
  assertLeft "ADDR64 1B past .rdata end (VA=9)" r14
  putWordLE rdataVa8 rdataRelaOff 15
  r15 <- COFF.validateCOFF64 16777216 rdataVa8
  assertLeft "ADDR64 7B past .rdata end (VA=15)" r15
  -- 13. P1 paired boundary: .text (rawSize=37) REL32 (width=4) at VA=33 PASS, VA=34 & VA=36 REJECT.
  textVa33 <- clonePrefix normalBytes normLen
  putWordLE textVa33 normRelaOff 33
  r16 <- COFF.validateCOFF64 16777216 textVa33
  case r16 of
    Left err -> panic ("REL32 at exact .text end (VA=33) rejected: " ++ err)
    Right () -> ioReturn ()
  putWordLE textVa33 normRelaOff 34
  r17 <- COFF.validateCOFF64 16777216 textVa33
  assertLeft "REL32 1B past .text end (VA=34)" r17
  putWordLE textVa33 normRelaOff 36
  r18 <- COFF.validateCOFF64 16777216 textVa33
  assertLeft "REL32 3B past .text end (VA=36)" r18
  -- 14. P1 overflow table: first real REL32 in overflow_text.obj (rawSize=327675) at VA=327672 (1B past) REJECT.
  origFirstOvflVa <- readWordLE ovflTextBytes (ovflRelaOff + 10)
  putWordLE ovflTextBytes (ovflRelaOff + 10) (65535 * 5 - 3)
  r19 <- COFF.validateCOFF64 16777216 ovflTextBytes
  putWordLE ovflTextBytes (ovflRelaOff + 10) origFirstOvflVa
  assertLeft "overflow REL32 1B past .text end" r19
  -- 15. P2-1: Section long name `/offset`: `/9999` REJECT, `/4` on empty REJECT, valid `/4` on normal PASS.
  secNameBad <- clonePrefix normalBytes normLen
  writeByteArray secNameBad 20 47
  writeByteArray secNameBad 21 57
  writeByteArray secNameBad 22 57
  writeByteArray secNameBad 23 57
  writeByteArray secNameBad 24 57
  writeByteArray secNameBad 25 0
  writeByteArray secNameBad 26 0
  writeByteArray secNameBad 27 0
  r20 <- COFF.validateCOFF64 16777216 secNameBad
  assertLeft "section long name /9999 past string table" r20
  secNameOk <- clonePrefix normalBytes normLen
  writeByteArray secNameOk 20 47
  writeByteArray secNameOk 21 52
  writeByteArray secNameOk 22 0
  writeByteArray secNameOk 23 0
  writeByteArray secNameOk 24 0
  writeByteArray secNameOk 25 0
  writeByteArray secNameOk 26 0
  writeByteArray secNameOk 27 0
  r21 <- COFF.validateCOFF64 16777216 secNameOk
  case r21 of
    Left err -> panic ("valid section long name /4 rejected: " ++ err)
    Right () -> ioReturn ()
  secNameEmpty <- clonePrefix emptyBytes emptyLen
  writeByteArray secNameEmpty 20 47
  writeByteArray secNameEmpty 21 52
  writeByteArray secNameEmpty 22 0
  writeByteArray secNameEmpty 23 0
  writeByteArray secNameEmpty 24 0
  writeByteArray secNameEmpty 25 0
  writeByteArray secNameEmpty 26 0
  writeByteArray secNameEmpty 27 0
  r22 <- COFF.validateCOFF64 16777216 secNameEmpty
  assertLeft "section long name /4 in object without string table" r22

negativeChecks :: IO ()
negativeChecks = do
  small <- newByteArray 4 0
  assertLeft "empty function" (COFF.addFunctionBytes "empty" Local [] [] COFF.emptyObject)
  assertLeft "negative byte" (COFF.addFunctionBytes "neg" Local [0 - 1] [] COFF.emptyObject)
  assertLeft "byte > 255" (COFF.addFunctionBytes "big" Local [256] [] COFF.emptyObject)
  assertLeft "reloc addr64 oob" (COFF.addFunctionBytes "oob64" Local [0, 0, 0, 0, 0, 0, 0, 0] [(4, "ext", COFF.RelAddr64)] COFF.emptyObject)
  assertLeft "reloc rel32 oob" (COFF.addFunctionBytes "oob32" Local [0, 0, 0, 0] [(2, "ext", COFF.RelRel32)] COFF.emptyObject)
  assertLeft "reloc negative offset" (COFF.addFunctionBytes "negOff" Local [0, 0, 0, 0] [(0 - 1, "ext", COFF.RelRel32)] COFF.emptyObject)
  assertLeft "empty symbol name" (COFF.addFunctionBytes "" Local [0xc3] [] COFF.emptyObject)
  assertLeft "empty reloc name" (COFF.addFunctionBytes "badRef" Local [0xe8, 0, 0, 0, 0] [(1, "", COFF.RelRel32)] COFF.emptyObject)
  assertLeft
    "duplicate symbol"
    ( case COFF.addFunctionBytes "dup" Local [0xc3] [] COFF.emptyObject of
        Left err -> Left err
        Right obj -> COFF.addFunctionBytes "dup" Exported [0xc3] [] obj
    )
  assertLeft "empty static" (COFF.addStatic (Static "z" Local ReadOnly 8 []) COFF.emptyObject)
  assertLeft "align 0" (COFF.addStatic (Static "a0" Local ReadOnly 0 [Word64 1]) COFF.emptyObject)
  assertLeft "align 3" (COFF.addStatic (Static "a3" Local ReadOnly 3 [Word64 1]) COFF.emptyObject)
  assertLeft "align 32" (COFF.addStatic (Static "a32" Local ReadOnly 32 [Word64 1]) COFF.emptyObject)
  case COFF.addFunctionSlice "tooLong" Local small 8 [] COFF.emptyObject of
    Left err -> panic ("unexpected slice add failure: " ++ err)
    Right badSliceObj -> do
      res <- COFF.objectBytes badSliceObj
      assertLeft "oversized code slice" res

-- The only instruction before the call uses [R13+R12*8+0]. Both MOV and
-- MOVSD need the zero displacement; MOVSD also has F2 and a two-byte opcode.
indexedText :: X.X64Reg -> Int -> Int -> IO ()
indexedText dst wantFirst wantRel = case Encode.encodeBytes (X.XLoadIdx 64 dst X.r13 X.r12) 0 of
  Left err -> panic err
  Right code -> case COFF.addFunctionBytes "scaled" Local (L.append code [0xe8, 0, 0, 0, 0, 0xc3]) [(L.length code + 1, "callee", COFF.RelRel32)] COFF.emptyObject of
    Left err -> panic err
    Right obj -> do
      result <- COFF.objectBytes obj
      case result of
        Left err -> panic err
        Right bytes -> do
          text <- readWordLE bytes 40
          rel <- readWordLE bytes 44
          first <- readWordLE bytes text
          last <- readHalfLE bytes (text + wantRel - 2)
          offset <- readWordLE bytes rel
          assertEq "indexed load" wantFirst first
          assertEq "displacement and call" 0xe800 last
          assertEq "relocation after SIB" wantRel offset

main :: IO ()
main = do
  indexedText X.rax 0xe5448b4b 6
  indexedText (X.XMM 8) 0x100f47f2 8
  negativeChecks
  -- 1. Normal object with .text/.rdata/.data, all 4 reloc kinds, exact-8/long and UTF-8 8/9-byte boundary names.
  assertEq "utf8Name8 char length" 5 (stringLength utf8Name8)
  assertEq "utf8Name8 utf8 length" 8 (stringUtf8Length utf8Name8)
  assertEq "utf8Name9 char length" 6 (stringLength utf8Name9)
  assertEq "utf8Name9 utf8 length" 9 (stringUtf8Length utf8Name9)
  normalBytes <- case normalObject of
    Left err -> panic err
    Right obj -> do
      bytes <- writeChecked "normal.obj" obj
      machine <- readHalfLE bytes 0
      nsects <- readHalfLE bytes 2
      nsyms <- readWordLE bytes 12
      assertEq "normal machine" 0x8664 machine
      assertEq "normal sections" 3 nsects
      assertEq "normal nsyms" 10 nsyms
      ioReturn bytes
  -- 2. Boundary non-overflow object: 65534 relocations in .rdata.
  case COFF.addStatic (Static "table65534" Exported ReadOnly 8 (repeatPointers 65534 [])) COFF.emptyObject of
    Left err -> panic err
    Right obj -> do
      bytes <- writeChecked "reloc65534.obj" obj
      nrel <- readHalfLE bytes (60 + 32)
      flags <- readWordLE bytes (60 + 36)
      assertEq "reloc65534 NumberOfRelocations" 65534 nrel
      assertEq "reloc65534 overflow bit clear" 0 (andInt flags COFF.imageScnLnkNrelocOvfl)
  -- 3. Overflow in .text: 65535 RelRel32 relocations (sentinel VirtualAddress == 65536).
  let textCount = 65535
  codeBuf <- newByteArray (textCount * 5) 0
  fillCalls codeBuf textCount 0
  ovflTextBytes <- case COFF.addFunctionSlice "bigCode" Exported codeBuf (textCount * 5) (repeatCallRelocs (textCount - 1) []) COFF.emptyObject of
    Left err -> panic err
    Right obj -> do
      bytes <- writeChecked "overflow_text.obj" obj
      relaOff <- readWordLE bytes (20 + 24)
      nrel <- readHalfLE bytes (20 + 32)
      flags <- readWordLE bytes (20 + 36)
      sentinelVa <- readWordLE bytes relaOff
      sentinelSym <- readWordLE bytes (relaOff + 4)
      sentinelTy <- readHalfLE bytes (relaOff + 8)
      assertEq "overflow_text NumberOfRelocations" 0xffff nrel
      assertEq "overflow_text overflow bit set" COFF.imageScnLnkNrelocOvfl (andInt flags COFF.imageScnLnkNrelocOvfl)
      assertEq "overflow_text sentinel VirtualAddress" 65536 sentinelVa
      assertEq "overflow_text sentinel SymbolTableIndex" 0 sentinelSym
      assertEq "overflow_text sentinel Type" 0 sentinelTy
      ioReturn bytes
  -- 4. Overflow in .rdata: 65536 Addr64 relocations (sentinel VirtualAddress == 65537).
  case COFF.addStatic (Static "bigTable" Exported ReadOnly 8 (repeatPointers 65536 [])) COFF.emptyObject of
    Left err -> panic err
    Right obj -> do
      bytes <- writeChecked "overflow_rdata.obj" obj
      relaOff <- readWordLE bytes (60 + 24)
      nrel <- readHalfLE bytes (60 + 32)
      flags <- readWordLE bytes (60 + 36)
      sentinelVa <- readWordLE bytes relaOff
      sentinelSym <- readWordLE bytes (relaOff + 4)
      sentinelTy <- readHalfLE bytes (relaOff + 8)
      assertEq "overflow_rdata NumberOfRelocations" 0xffff nrel
      assertEq "overflow_rdata overflow bit set" COFF.imageScnLnkNrelocOvfl (andInt flags COFF.imageScnLnkNrelocOvfl)
      assertEq "overflow_rdata sentinel VirtualAddress" 65537 sentinelVa
      assertEq "overflow_rdata sentinel SymbolTableIndex" 0 sentinelSym
      assertEq "overflow_rdata sentinel Type" 0 sentinelTy
  -- 5. Large mixed symbol table + 10000 distinct long-name imports stress fixture.
  let stressImports = 10000
  stressCode <- newByteArray (stressImports * 5) 0
  fillCalls stressCode stressImports 0
  case addInterleavedStress 499 COFF.emptyObject of
    Left err -> panic err
    Right obj0 -> case COFF.addFunctionSlice "stressDriver" Exported stressCode (stressImports * 5) (stressCallRelocs (stressImports - 1) []) obj0 of
      Left err -> panic err
      Right obj -> do
        bytes <- writeChecked "stress_syms.obj" obj
        textRelaOff <- readWordLE bytes (20 + 24)
        textNrel <- readHalfLE bytes (20 + 32)
        rdataRelaOff <- readWordLE bytes (60 + 24)
        rdataNrel <- readHalfLE bytes (60 + 32)
        symOff <- readWordLE bytes 8
        nsyms <- readWordLE bytes 12
        let strOff = symOff + nsyms * 18
        strSize <- readWordLE bytes strOff
        sym500Off <- readWordLE bytes (symOff + 500 * 18 + 4)
        sym2000Off <- readWordLE bytes (symOff + 2000 * 18 + 4)
        sym2001Off <- readWordLE bytes (symOff + 2001 * 18 + 4)
        sym12000Off <- readWordLE bytes (symOff + 12000 * 18 + 4)
        lastTextVa <- readWordLE bytes (textRelaOff + 9999 * 10)
        lastTextSym <- readWordLE bytes (textRelaOff + 9999 * 10 + 4)
        lastTextTy <- readHalfLE bytes (textRelaOff + 9999 * 10 + 8)
        lastRdataVa <- readWordLE bytes (rdataRelaOff + 499 * 10)
        lastRdataSym <- readWordLE bytes (rdataRelaOff + 499 * 10 + 4)
        lastRdataTy <- readHalfLE bytes (rdataRelaOff + 499 * 10 + 8)
        assertEq "stress_syms textNrel" 10000 textNrel
        assertEq "stress_syms rdataNrel" 500 rdataNrel
        assertEq "stress_syms nsyms" 12001 nsyms
        assertEq "stress_syms strSize" 239517 strSize
        assertEq "stress_syms sym500 strOffset" 4 sym500Off
        assertEq "stress_syms sym2000 strOffset" 19504 sym2000Off
        assertEq "stress_syms sym2001 strOffset" 19517 sym2001Off
        assertEq "stress_syms sym12000 strOffset" 239495 sym12000Off
        assertEq "stress_syms last text reloc va" 50996 lastTextVa
        assertEq "stress_syms last text reloc sym" 12000 lastTextSym
        assertEq "stress_syms last text reloc ty" 4 lastTextTy
        assertEq "stress_syms last rdata reloc va" 3992 lastRdataVa
        assertEq "stress_syms last rdata reloc sym" 2001 lastRdataSym
        assertEq "stress_syms last rdata reloc ty" 1 lastRdataTy
  -- 6. Empty object: 144 bytes (20 + 3*40 aligned to 16), 0 symbols.
  emptyBytes <- writeChecked "empty.obj" COFF.emptyObject
  emptySize <- lengthByteArray emptyBytes
  emptySymOff <- readWordLE emptyBytes 8
  emptySymCount <- readWordLE emptyBytes 12
  assertEq "empty size" 144 emptySize
  assertEq "empty symOff" 0 emptySymOff
  assertEq "empty symCount" 0 emptySymCount
  validatorChecks normalBytes ovflTextBytes emptyBytes
  putStrLn "COFF64 checks passed"
