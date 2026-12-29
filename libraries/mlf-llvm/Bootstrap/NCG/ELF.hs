-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.ELF
  ( module Bootstrap.NCG.Binary,
    Object (..),
    emptyObject,
    addFunction,
    addPositioned,
    addStatic,
    X86_64Object (..),
    emptyX86_64Object,
    addX86_64Function,
    addX86_64Positioned,
    addX86_64Static,
    ElfSymbols (..),
    elfSymbolsFromTable,
    elfSymbols,
    objectBytes,
    objectBytesWithStats,
    writeObject,
    x86_64ObjectBytes,
    x86_64ObjectBytesWithStats,
    writeX86_64Object,
    emAArch64,
    emX86_64,
    rAArch64Abs64,
    rAArch64AdrPrelPgHi21,
    rAArch64AddAbsLo12Nc,
    rAArch64Jump26,
    rAArch64Call26,
    rAArch64AdrGotPage,
    rAArch64Ld64GotLo12Nc,
    rX86_64_64,
    rX86_64Pc32,
    rX86_64Plt32,
    rX86_64RexGotPcRelX,
    putElf64Header,
    putSectionHeader,
    putArm64MappingSymbol,
    putElfSymbols,
    putElfRela,
    putElfDataRelocs,
    putShstrtab,
    elfHeaderSize,
    sectionHeaderSize,
    sectionCount,
    shstrtabSize,
  )
where

import qualified Bootstrap.Map as M
import Bootstrap.NCG.Arm64.Fixup
import Bootstrap.NCG.Arm64.Physical
import Bootstrap.NCG.Binary
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.StackMap as SM
import qualified Bootstrap.NCG.X86_64.Fixup as X64F
import Bootstrap.NCG.X86_64.Physical (X64Inst)
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- ELF64 machine numbers and relocation types shared by AArch64 and X86_64.
emAArch64 :: Int
emAArch64 = 183

emX86_64 :: Int
emX86_64 = 62

rAArch64Abs64 :: Int
rAArch64Abs64 = 257

rAArch64AdrPrelPgHi21 :: Int
rAArch64AdrPrelPgHi21 = 275

rAArch64AddAbsLo12Nc :: Int
rAArch64AddAbsLo12Nc = 277

rAArch64Jump26 :: Int
rAArch64Jump26 = 282

rAArch64Call26 :: Int
rAArch64Call26 = 283

rAArch64AdrGotPage :: Int
rAArch64AdrGotPage = 311

rAArch64Ld64GotLo12Nc :: Int
rAArch64Ld64GotLo12Nc = 312

rX86_64_64 :: Int
rX86_64_64 = 1

rX86_64Pc32 :: Int
rX86_64Pc32 = 2

rX86_64Plt32 :: Int
rX86_64Plt32 = 4

rX86_64RexGotPcRelX :: Int
rX86_64RexGotPcRelX = 42

elfHeaderSize :: Int
elfHeaderSize = 64

sectionHeaderSize :: Int
sectionHeaderSize = 64

sectionCount :: Int
sectionCount = 11

shstrtabSize :: Int
shstrtabSize = 108

-- Fixed 11-section ELF64 ET_REL object (or 13 sections when precise GC
-- stack maps are present, appending 11 mlf_stackmap and 12 .rela.mlf_stackmap
-- without shifting sections 0..10):
--   0 NULL, 1 .text, 2 .data.rel.ro, 3 .data, 4 .note.GNU-stack,
--   5 .rela.text, 6 .rela.data.rel.ro, 7 .rela.data,
--   8 .symtab, 9 .strtab, 10 .shstrtab[, 11 mlf_stackmap, 12 .rela.mlf_stackmap].
-- Read-only static data may hold relocated pointers, so it resides in
-- .data.rel.ro (SHF_ALLOC | SHF_WRITE) rather than .rodata.
data Object = Object !(Map String Symbol) !Code !Blob !Blob !SM.StackMapSection

emptyObject :: Object
emptyObject = Object M.empty emptyCode emptyBlob emptyBlob SM.emptyStackMapSection

addFunction :: String -> Visibility -> [A64Inst] -> Object -> Either String Object
addFunction name visibility instructions =
  addEncoded name visibility (\code -> L.mapEither (\c -> (c, Nothing)) (encodeFunction code instructions))

addPositioned :: String -> Visibility -> Positioned -> Object -> Either String Object
addPositioned name visibility ready =
  addEncoded name visibility (\code -> encodePositionedWithStackMap name code ready)

addEncoded :: String -> Visibility -> (Code -> Either String (Code, Maybe SM.FunctionStackMap)) -> Object -> Either String Object
addEncoded name visibility encode (Object table code constants globals stackMaps) =
  case code of
    Code start _ _ -> case define name (Defined visibility 1 start) table of
      Left err -> Left err
      Right next ->
        case encode code of
          Left err -> Left ("AArch64 function " ++ name ++ " " ++ err)
          Right (encoded, maybeSm) ->
            let nextSm = case maybeSm of
                  Nothing -> stackMaps
                  Just fnMap -> SM.addFunctionStackMap fnMap stackMaps
             in seq nextSm (Right (Object next encoded constants globals nextSm))

data X86_64Object = X86_64Object !(Map String Symbol) !X64F.Code !Blob !Blob !SM.StackMapSection

emptyX86_64Object :: X86_64Object
emptyX86_64Object = X86_64Object M.empty X64F.emptyCode emptyBlob emptyBlob SM.emptyStackMapSection

addX86_64Function :: String -> Visibility -> [X64Inst] -> X86_64Object -> Either String X86_64Object
addX86_64Function name visibility instructions =
  addX86_64Encoded name visibility (\code -> L.mapEither (\c -> (c, Nothing)) (X64F.encodeFunction code instructions))

addX86_64Positioned :: String -> Visibility -> X64F.Positioned -> X86_64Object -> Either String X86_64Object
addX86_64Positioned name visibility ready =
  addX86_64Encoded name visibility (\code -> X64F.encodePositionedWithStackMap name code ready)

addX86_64Encoded :: String -> Visibility -> (X64F.Code -> Either String (X64F.Code, Maybe SM.FunctionStackMap)) -> X86_64Object -> Either String X86_64Object
addX86_64Encoded name visibility encode (X86_64Object table code constants globals stackMaps) =
  case code of
    X64F.Code start _ _ -> case define name (Defined visibility 1 start) table of
      Left err -> Left err
      Right next ->
        case encode code of
          Left err -> Left ("x86_64 function " ++ name ++ " " ++ err)
          Right (encoded, maybeSm) ->
            let nextSm = case maybeSm of
                  Nothing -> stackMaps
                  Just fnMap -> SM.addFunctionStackMap fnMap stackMaps
             in seq nextSm (Right (X86_64Object next encoded constants globals nextSm))

addStatic :: Static -> Object -> Either String Object
addStatic item (Object table code constants globals stackMaps) =
  case placeStatic Nothing item table constants globals of
    Left err -> Left err
    Right (next, nextRO, nextRW) -> Right (Object next code nextRO nextRW stackMaps)

addX86_64Static :: Static -> X86_64Object -> Either String X86_64Object
addX86_64Static item (X86_64Object table code constants globals stackMaps) =
  case placeStatic Nothing item table constants globals of
    Left err -> Left err
    Right (next, nextRO, nextRW) -> Right (X86_64Object next code nextRO nextRW stackMaps)

references :: Map String Symbol -> Fixups -> Either String (Map String Symbol)
references table refs =
  seq
    table
    ( case refs of
        NoFixups -> Right table
        Fixup _ name kind rest -> case M.lookup compareString name table of
          Nothing ->
            if validName name
              then references (M.insert compareString name Undefined table) rest
              else Left "invalid relocation target name"
          Just (Defined _ section _) -> case kind of
            Call26 -> if section /= 1 then Left ("branch to data " ++ name) else references table rest
            Jump26 -> if section /= 1 then Left ("branch to data " ++ name) else references table rest
            _ -> references table rest
          Just Undefined -> references table rest
    )

x86_64References :: Map String Symbol -> X64F.Fixups -> Either String (Map String Symbol)
x86_64References table refs =
  seq
    table
    ( case refs of
        X64F.NoFixups -> Right table
        X64F.Fixup _ name kind rest -> case M.lookup compareString name table of
          Nothing ->
            if validName name
              then x86_64References (M.insert compareString name Undefined table) rest
              else Left "invalid relocation target name"
          Just (Defined _ section _) -> case kind of
            X64F.RelPC32 -> if section /= 1 then Left ("branch to data " ++ name) else x86_64References table rest
            _ -> x86_64References table rest
          Just Undefined -> x86_64References table rest
    )

data ElfSymbols = ElfSymbols !Int !Int !Int !Int !Int [(String, Symbol)] !(Map String Int)

-- Reserve symbol index 0 for STN_UNDEF. When emitArm64Mapping is True
-- (non-empty AArch64 .text), reserve index 1 for the synthetic AAELF64 "$x"
-- local mapping symbol (kept outside Map String Symbol so it never collides
-- with or is referenced as a user symbol). Place all STB_LOCAL definitions
-- before STB_GLOBAL definitions and undefined references so .symtab's
-- sh_info equals 1 + mappingCount + nlocals. Names have no leading '_'.
elfSymbolsFromTable :: Bool -> Map String Symbol -> Either String ElfSymbols
elfSymbolsFromTable emitArm64Mapping table =
  let mappingCount = if emitArm64Mapping then 1 else 0
      mappingStrBytes = if emitArm64Mapping then 3 else 0
      ordered = M.toAscList table
      count = M.size table
      strSize = L.foldlStrict (\n entry -> n + 1 + stringUtf8Length (L.fst entry)) (1 + mappingStrBytes) ordered
   in case groupSymbols ordered of
        SymbolGroups nlocals npublic entries ->
          let names = M.fromDistinctAscList (assignSymbolNumbers (1 + mappingCount) (1 + mappingCount + nlocals) (1 + mappingCount + nlocals + npublic) ordered)
           in if count + mappingCount > 16777215 || strSize > maxOffset
                then Left "ELF64 symbol table too large"
                else Right (ElfSymbols mappingCount nlocals npublic count strSize entries names)

elfSymbols :: Bool -> Map String Symbol -> Fixups -> DataFixups -> DataFixups -> Either String ElfSymbols
elfSymbols emitArm64Mapping defs code constants globals = do
  t1 <- references defs code
  t2 <- dataReferences t1 constants
  table <- dataReferences t2 globals
  elfSymbolsFromTable emitArm64Mapping table

putCode :: ByteArray -> Int -> CodeWords -> IO ()
putCode out end words = case words of
  CodeEnd -> ioReturn ()
  CodeWord word rest -> do
    putWord out (end - 4) word
    putCode out (end - 4) rest
  CodePair hi lo rest -> do
    writeByteArray out (end - 4) (andInt hi 255)
    writeByteArray out (end - 3) (andInt (unsignedShiftRInt hi 8) 255)
    writeByteArray out (end - 2) (andInt (unsignedShiftRInt hi 16) 255)
    writeByteArray out (end - 1) (andInt (unsignedShiftRInt hi 24) 255)
    writeByteArray out (end - 8) (andInt lo 255)
    writeByteArray out (end - 7) (andInt (unsignedShiftRInt lo 8) 255)
    writeByteArray out (end - 6) (andInt (unsignedShiftRInt lo 16) 255)
    writeByteArray out (end - 5) (andInt (unsignedShiftRInt lo 24) 255)
    putCode out (end - 8) rest

putElf64Header :: ByteArray -> Int -> Int -> IO ()
putElf64Header out machine shOff = do
  -- e_ident: 0x7f "ELF", ELFCLASS64 (2), ELFDATA2LSB (1), EV_CURRENT (1).
  putWords out 0 [0x464c457f, 0x00010102, 0, 0]
  putHalf out 16 1
  putHalf out 18 machine
  putWord out 20 1
  putWide out 40 shOff
  putHalf out 52 elfHeaderSize
  putHalf out 58 sectionHeaderSize
  putHalf out 60 sectionCount
  putHalf out 62 10

putSectionHeader :: ByteArray -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> IO ()
putSectionHeader out p nameOff shType shFlags shOffset shSize shLink shInfo shAlign shEntSize = do
  putWord out p nameOff
  putWord out (p + 4) shType
  putWide out (p + 8) shFlags
  putWide out (p + 24) shOffset
  putWide out (p + 32) shSize
  putWord out (p + 40) shLink
  putWord out (p + 44) shInfo
  putWide out (p + 48) shAlign
  putWide out (p + 56) shEntSize

putShstrtab :: ByteArray -> Int -> IO ()
putShstrtab out p = do
  putText out (p + 1) ".text"
  putText out (p + 7) ".data.rel.ro"
  putText out (p + 20) ".data"
  putText out (p + 26) ".note.GNU-stack"
  putText out (p + 42) ".rela.text"
  putText out (p + 53) ".rela.data.rel.ro"
  putText out (p + 71) ".rela.data"
  putText out (p + 82) ".symtab"
  putText out (p + 90) ".strtab"
  putText out (p + 98) ".shstrtab"

putShstrtabWithStackMap :: ByteArray -> Int -> IO ()
putShstrtabWithStackMap out p = do
  putShstrtab out p
  putText out (p + 108) "mlf_stackmap"
  putText out (p + 121) ".rela.mlf_stackmap"

-- Emit the AAELF64 "$x" local mapping symbol at the start of .text (section 1).
putArm64MappingSymbol :: ByteArray -> Int -> Int -> IO ()
putArm64MappingSymbol out symOff strOff = do
  putWord out symOff 1
  putHalf out (symOff + 6) 1
  putText out (strOff + 1) "$x"

putElfSymbols :: ByteArray -> Int -> Int -> Int -> [(String, Symbol)] -> IO ()
putElfSymbols out symOff strOff cursor entries = case entries of
  [] -> ioReturn ()
  (name, symbol) : rest -> do
    putWord out symOff cursor
    case symbol of
      Undefined ->
        writeByteArray out (symOff + 4) 0x10
      Defined visibility section offset -> do
        let stInfo = case visibility of
              Local -> if section == 1 then 2 else 1
              Exported -> if section == 1 then 0x12 else 0x11
        writeByteArray out (symOff + 4) stInfo
        putHalf out (symOff + 6) section
        putWide out (symOff + 8) offset
    putText out (strOff + cursor) name
    putElfSymbols out (symOff + 24) strOff (cursor + 1 + stringUtf8Length name) rest

putElfRela :: ByteArray -> Int -> Int -> Int -> Int -> Int -> IO ()
putElfRela out p offset rtype symIdx addend = do
  putWide out p offset
  putWord out (p + 8) rtype
  putWord out (p + 12) symIdx
  putWide out (p + 16) addend

putElfDataRelocs :: ByteArray -> Map String Int -> Int -> Int -> DataFixups -> IO ()
putElfDataRelocs out names rtype p refs = case refs of
  NoDataFixups -> ioReturn ()
  DataFixup offset name addend rest -> do
    let symIdx = M.get compareString name names
    putElfRela out p offset rtype symIdx addend
    putElfDataRelocs out names rtype (p + 24) rest

relocationCount :: Int -> Fixups -> Int
relocationCount count refs =
  seq
    count
    ( case refs of
        NoFixups -> count
        Fixup _ _ kind rest -> case kind of
          PagePair _ -> relocationCount (count + 2) rest
          _ -> relocationCount (count + 1) rest
    )

x86_64RelocationCount :: Int -> X64F.Fixups -> Int
x86_64RelocationCount count refs =
  seq
    count
    ( case refs of
        X64F.NoFixups -> count
        X64F.Fixup _ _ _ rest -> x86_64RelocationCount (count + 1) rest
    )

-- Private zero-initialized ELF64 rela writer: out is allocated with
-- newByteArray total 0, so high zero bytes of offset (< 2^31), rtype (< 2^16),
-- and addend == 0 need not be overwritten.
putElfRelaZeroed :: ByteArray -> Int -> Int -> Int -> Int -> Int -> IO ()
putElfRelaZeroed out p offset rtype symIdx addend = do
  writeByteArray out p (andInt offset 255)
  writeByteArray out (p + 1) (andInt (unsignedShiftRInt offset 8) 255)
  writeByteArray out (p + 2) (andInt (unsignedShiftRInt offset 16) 255)
  writeByteArray out (p + 3) (andInt (unsignedShiftRInt offset 24) 255)
  writeByteArray out (p + 8) (andInt rtype 255)
  if rtype >= 256
    then writeByteArray out (p + 9) (andInt (unsignedShiftRInt rtype 8) 255)
    else ioReturn ()
  putWord out (p + 12) symIdx
  if addend == 0
    then ioReturn ()
    else
      if addend == (0 - 4)
        then do
          writeByteArray out (p + 16) 0xfc
          writeByteArray out (p + 17) 0xff
          writeByteArray out (p + 18) 0xff
          writeByteArray out (p + 19) 0xff
          writeByteArray out (p + 20) 0xff
          writeByteArray out (p + 21) 0xff
          writeByteArray out (p + 22) 0xff
          writeByteArray out (p + 23) 0xff
          ioReturn ()
        else putWide out (p + 16) addend

-- 4-argument DirectIO symbol writer using zero-initialized out (offset < 2^31).
data ElfSymCtx = ElfSymCtx !ByteArray !Int

putElfSymbolsZeroed :: ElfSymCtx -> Int -> Int -> [(String, Symbol)] -> IO ()
putElfSymbolsZeroed ctx@(ElfSymCtx out strOff) symOff cursor entries = case entries of
  [] -> ioReturn ()
  (name, symbol) : rest -> do
    putWord out symOff cursor
    case symbol of
      Undefined ->
        writeByteArray out (symOff + 4) 0x10
      Defined visibility section offset -> do
        let stInfo = case visibility of
              Local -> if section == 1 then 2 else 1
              Exported -> if section == 1 then 0x12 else 0x11
        writeByteArray out (symOff + 4) stInfo
        writeByteArray out (symOff + 6) section
        putWord out (symOff + 8) offset
    putText out (strOff + cursor) name
    putElfSymbolsZeroed ctx (symOff + 24) (cursor + 1 + stringUtf8Length name) rest

data ElfFastRelocCtx = ElfFastRelocCtx !ByteArray !IntArray !IntArray !Int !Int

-- 4-argument DirectIO data relocation writer reading pre-resolved IntArray ids.
putElfDataRelocsFast :: ElfFastRelocCtx -> Int -> Int -> DataFixups -> IO ()
putElfDataRelocsFast ctx@(ElfFastRelocCtx out relocIds undefFinal rtype _) p idx refs = case refs of
  NoDataFixups -> ioReturn ()
  DataFixup offset _ addend rest -> do
    raw <- readIntArray relocIds idx
    symIdx <- if raw >= 0 then ioReturn raw else readIntArray undefFinal (0 - 1 - raw)
    putElfRelaZeroed out p offset rtype symIdx addend
    putElfDataRelocsFast ctx (p + 24) (idx + 1) rest

-- 4-argument DirectIO x86_64 code relocation writer reading pre-resolved IntArray ids.
putX86_64RelocsFast :: ElfFastRelocCtx -> Int -> Int -> X64F.Fixups -> IO (Either String ())
putX86_64RelocsFast ctx@(ElfFastRelocCtx out relocIds undefFinal codeSize definedEnd) p idx refs = case refs of
  X64F.NoFixups -> ioReturn (Right ())
  X64F.Fixup offset name kind rest -> do
    raw <- readIntArray relocIds idx
    symIdx <- if raw >= 0 then ioReturn raw else readIntArray undefFinal (0 - 1 - raw)
    let isLocalDef = symIdx < definedEnd
        bounds4 = offset >= 0 && offset <= codeSize - 4
        bounds8 = offset >= 0 && offset <= codeSize - 8
    case kind of
      X64F.RelPC32 ->
        if L.not bounds4
          then ioReturn (Left ("x86_64 RelPC32 offset out of bounds for " ++ name))
          else do
            putElfRelaZeroed out p offset rX86_64Plt32 symIdx (0 - 4)
            putX86_64RelocsFast ctx (p + 24) (idx + 1) rest
      X64F.RipRel32 ->
        if isLocalDef
          then
            if L.not bounds4
              then ioReturn (Left ("x86_64 RipRel32 offset out of bounds for " ++ name))
              else do
                putElfRelaZeroed out p offset rX86_64Pc32 symIdx (0 - 4)
                putX86_64RelocsFast ctx (p + 24) (idx + 1) rest
          else
            if offset < 3 || offset > codeSize - 4
              then ioReturn (Left ("invalid x86_64 GOT rewrite offset for " ++ name))
              else do
                let basePos = elfHeaderSize + offset
                rex <- readByteArray out (basePos - 3)
                opcode <- readByteArray out (basePos - 2)
                modrm <- readByteArray out (basePos - 1)
                d0 <- readByteArray out basePos
                d1 <- readByteArray out (basePos + 1)
                d2 <- readByteArray out (basePos + 2)
                d3 <- readByteArray out (basePos + 3)
                if (rex /= 0x48 && rex /= 0x4c) || opcode /= 0x8d || andInt modrm 0xc7 /= 5 || d0 /= 0 || d1 /= 0 || d2 /= 0 || d3 /= 0
                  then ioReturn (Left ("expected REX.W LEA [rip+0] before external x86_64 GOT rewrite for " ++ name))
                  else do
                    writeByteArray out (basePos - 2) 0x8b
                    putElfRelaZeroed out p offset rX86_64RexGotPcRelX symIdx (0 - 4)
                    putX86_64RelocsFast ctx (p + 24) (idx + 1) rest
      X64F.GotRel32 ->
        if L.not bounds4
          then ioReturn (Left ("x86_64 GotRel32 offset out of bounds for " ++ name))
          else do
            putElfRelaZeroed out p offset rX86_64RexGotPcRelX symIdx (0 - 4)
            putX86_64RelocsFast ctx (p + 24) (idx + 1) rest
      X64F.Absolute64 ->
        if L.not bounds8
          then ioReturn (Left ("x86_64 Absolute64 offset out of bounds for " ++ name))
          else do
            putElfRelaZeroed out p offset rX86_64_64 symIdx 0
            putX86_64RelocsFast ctx (p + 24) (idx + 1) rest

-- 4-argument DirectIO AArch64 code relocation writer reading pre-resolved IntArray ids.
putAArch64RelocsFast :: ElfFastRelocCtx -> Int -> Int -> Fixups -> IO (Either String ())
putAArch64RelocsFast ctx@(ElfFastRelocCtx out relocIds undefFinal _ definedEnd) p idx refs = case refs of
  NoFixups -> ioReturn (Right ())
  Fixup offset _ kind rest -> do
    raw <- readIntArray relocIds idx
    symIdx <- if raw >= 0 then ioReturn raw else readIntArray undefFinal (0 - 1 - raw)
    let isLocalDef = symIdx < definedEnd
    case kind of
      PagePair reg -> do
        if isLocalDef
          then do
            putElfRelaZeroed out p offset rAArch64AdrPrelPgHi21 symIdx 0
            putElfRelaZeroed out (p + 24) (offset + 4) rAArch64AddAbsLo12Nc symIdx 0
            putWord out (elfHeaderSize + offset + 4) (0x91000000 + 33 * reg)
          else do
            putElfRelaZeroed out p offset rAArch64AdrGotPage symIdx 0
            putElfRelaZeroed out (p + 24) (offset + 4) rAArch64Ld64GotLo12Nc symIdx 0
        putAArch64RelocsFast ctx (p + 48) (idx + 1) rest
      Call26 -> do
        putElfRelaZeroed out p offset rAArch64Call26 symIdx 0
        putAArch64RelocsFast ctx (p + 24) (idx + 1) rest
      Jump26 -> do
        putElfRelaZeroed out p offset rAArch64Jump26 symIdx 0
        putAArch64RelocsFast ctx (p + 24) (idx + 1) rest
      Absolute64 -> do
        putElfRelaZeroed out p offset rAArch64Abs64 symIdx 0
        putAArch64RelocsFast ctx (p + 24) (idx + 1) rest

-- 4-argument single-pass code relocation resolvers writing into relocIds IntArray.
resolveX86ElfRelocs :: ResolveEnv -> Int -> ResolveState -> X64F.Fixups -> IO (Either String ResolveState)
resolveX86ElfRelocs env@(ResolveEnv defMap relocIds) idx state@(ResolveState undefMap uCount lastName lastPacked) refs =
  case refs of
    X64F.NoFixups -> ioReturn (Right state)
    X64F.Fixup _ name kind rest ->
      let checkSec packed = case kind of
            X64F.RelPC32 -> packed < 0 || andInt packed 3 == 1
            _ -> True
       in if eqString name lastName && lastPacked /= 0
            then
              if checkSec lastPacked
                then do
                  let stored = if lastPacked > 0 then unsignedShiftRInt lastPacked 2 else lastPacked
                  writeIntArray relocIds idx stored
                  resolveX86ElfRelocs env (idx + 1) state rest
                else ioReturn (Left ("branch to data " ++ name))
            else case M.lookup compareString name defMap of
              Just packed ->
                if checkSec packed
                  then do
                    writeIntArray relocIds idx (unsignedShiftRInt packed 2)
                    let nextState = ResolveState undefMap uCount name packed
                    seq nextState (resolveX86ElfRelocs env (idx + 1) nextState rest)
                  else ioReturn (Left ("branch to data " ++ name))
              Nothing -> case M.lookup compareString name undefMap of
                Just rawUid -> do
                  let code = 0 - 1 - rawUid
                  writeIntArray relocIds idx code
                  let nextState = seq code (ResolveState undefMap uCount name code)
                  seq nextState (resolveX86ElfRelocs env (idx + 1) nextState rest)
                Nothing ->
                  if validName name
                    then do
                      let code = 0 - 1 - uCount
                          nextUndef = M.insert compareString name uCount undefMap
                          nextCount = uCount + 1
                          nextState = seq nextUndef (seq nextCount (seq code (ResolveState nextUndef nextCount name code)))
                      writeIntArray relocIds idx code
                      seq nextState (resolveX86ElfRelocs env (idx + 1) nextState rest)
                    else ioReturn (Left "invalid relocation target name")

resolveAArch64ElfRelocs :: ResolveEnv -> Int -> ResolveState -> Fixups -> IO (Either String ResolveState)
resolveAArch64ElfRelocs env@(ResolveEnv defMap relocIds) idx state@(ResolveState undefMap uCount lastName lastPacked) refs =
  case refs of
    NoFixups -> ioReturn (Right state)
    Fixup _ name kind rest ->
      let checkSec packed = case kind of
            Call26 -> packed < 0 || andInt packed 3 == 1
            Jump26 -> packed < 0 || andInt packed 3 == 1
            _ -> True
       in if eqString name lastName && lastPacked /= 0
            then
              if checkSec lastPacked
                then do
                  let stored = if lastPacked > 0 then unsignedShiftRInt lastPacked 2 else lastPacked
                  writeIntArray relocIds idx stored
                  resolveAArch64ElfRelocs env (idx + 1) state rest
                else ioReturn (Left ("branch to data " ++ name))
            else case M.lookup compareString name defMap of
              Just packed ->
                if checkSec packed
                  then do
                    writeIntArray relocIds idx (unsignedShiftRInt packed 2)
                    let nextState = ResolveState undefMap uCount name packed
                    seq nextState (resolveAArch64ElfRelocs env (idx + 1) nextState rest)
                  else ioReturn (Left ("branch to data " ++ name))
              Nothing -> case M.lookup compareString name undefMap of
                Just rawUid -> do
                  let code = 0 - 1 - rawUid
                  writeIntArray relocIds idx code
                  let nextState = seq code (ResolveState undefMap uCount name code)
                  seq nextState (resolveAArch64ElfRelocs env (idx + 1) nextState rest)
                Nothing ->
                  if validName name
                    then do
                      let code = 0 - 1 - uCount
                          nextUndef = M.insert compareString name uCount undefMap
                          nextCount = uCount + 1
                          nextState = seq nextUndef (seq nextCount (seq code (ResolveState nextUndef nextCount name code)))
                      writeIntArray relocIds idx code
                      seq nextState (resolveAArch64ElfRelocs env (idx + 1) nextState rest)
                    else ioReturn (Left "invalid relocation target name")

fixupNodeCount :: Int -> Fixups -> Int
fixupNodeCount count refs =
  seq
    count
    ( case refs of
        NoFixups -> count
        Fixup _ _ _ rest -> fixupNodeCount (count + 1) rest
    )

-- Concrete payload sum replaces higher-order IO callbacks so emitElf64Object
-- stays 100% DirectIOVal under Core.analyzeDirectIOWorkers.
data ElfTextPayload = ElfArm64 !CodeWords !Fixups | ElfX86_64 !X64F.Code

data ElfLayoutMeta = ElfLayoutMeta !Int !Bool !Int !Int !Int !Int !Int !Int !Int !Int !Int !Int

emitElf64Fast ::
  ElfLayoutMeta ->
  [(String, Symbol)] ->
  IntArray ->
  IntArray ->
  ElfTextPayload ->
  Blob ->
  Blob ->
  SM.EncodedStackMap ->
  IO (Either String ByteArray)
emitElf64Fast (ElfLayoutMeta machine emitArm64Mapping textAlign dataRelocType codeSize textCount textNodes mappingCount nlocals npublic count strSize) entries relocIds undefFinal payload (Blob roSize roAlign ro fieldsRO) (Blob rwSize rwAlign rw fieldsRW) (SM.EncodedStackMap smBytes smSize smRelocs smCount) =
  let roCount = dataRelocationCount 0 fieldsRO
      rwCount = dataRelocationCount 0 fieldsRW
      hasSm = smSize > 0
      numSections = if hasSm then 13 else sectionCount
      shstrSize = if hasSm then 140 else shstrtabSize
      textOff = elfHeaderSize
      roOff = alignTo (textOff + codeSize) roAlign
      rwOff = alignTo (roOff + roSize) rwAlign
      smOff = if hasSm then alignTo (rwOff + rwSize) 8 else rwOff + rwSize
      noteOff = smOff + smSize
      textRelaOff = alignTo noteOff 8
      textRelaSize = textCount * 24
      roRelaOff = textRelaOff + textRelaSize
      roRelaSize = roCount * 24
      rwRelaOff = roRelaOff + roRelaSize
      rwRelaSize = rwCount * 24
      smRelaOff = rwRelaOff + rwRelaSize
      smRelaSize = smCount * 24
      symOff = smRelaOff + smRelaSize
      symCount = 1 + mappingCount + count
      symSize = symCount * 24
      strOff = symOff + symSize
      shstrOff = strOff + strSize
      shOff = alignTo (shstrOff + shstrSize) 8
      total = shOff + numSections * sectionHeaderSize
   in if total > maxOffset
        then ioReturn (Left "ELF64 object exceeds 2 GiB")
        else do
          out <- newByteArray total 0
          putElf64Header out machine shOff
          if hasSm
            then do
              -- GNU ld honors SHF_GNU_RETAIN only with a GNU-compatible OSABI.
              writeByteArray out 7 3
              putHalf out 60 numSections
            else ioReturn ()
          case payload of
            ElfArm64 words _ -> putCode out (textOff + codeSize) words
            ElfX86_64 code -> X64F.writeCodeToByteArray out textOff code
          putFieldsWith False out roOff ro
          putFieldsWith False out rwOff rw
          if hasSm then SM.copyByteArraySlice smBytes out smOff smSize else ioReturn ()
          let definedEnd = 1 + mappingCount + nlocals + npublic
              textCtx = ElfFastRelocCtx out relocIds undefFinal codeSize definedEnd
          relocResult <- case payload of
            ElfArm64 _ branches -> putAArch64RelocsFast textCtx textRelaOff 0 branches
            ElfX86_64 (X64F.Code _ _ branches) -> putX86_64RelocsFast textCtx textRelaOff 0 branches
          case relocResult of
            Left err -> ioReturn (Left err)
            Right () -> do
              let dataCtx = ElfFastRelocCtx out relocIds undefFinal dataRelocType definedEnd
              putElfDataRelocsFast dataCtx roRelaOff textNodes fieldsRO
              putElfDataRelocsFast dataCtx rwRelaOff (textNodes + roCount) fieldsRW
              if hasSm
                then putElfDataRelocsFast dataCtx smRelaOff (textNodes + roCount + rwCount) smRelocs
                else ioReturn ()
              let symCtx = ElfSymCtx out strOff
              if emitArm64Mapping
                then do
                  putArm64MappingSymbol out (symOff + 24) strOff
                  putElfSymbolsZeroed symCtx (symOff + 48) 4 entries
                else putElfSymbolsZeroed symCtx (symOff + 24) 1 entries
              if hasSm then putShstrtabWithStackMap out shstrOff else putShstrtab out shstrOff
              putSectionHeader out (shOff + 64) 1 1 6 textOff codeSize 0 0 textAlign 0
              putSectionHeader out (shOff + 128) 7 1 3 roOff roSize 0 0 roAlign 0
              putSectionHeader out (shOff + 192) 20 1 3 rwOff rwSize 0 0 rwAlign 0
              putSectionHeader out (shOff + 256) 26 1 0 noteOff 0 0 0 1 0
              putSectionHeader out (shOff + 320) 42 4 0x40 textRelaOff textRelaSize 8 1 8 24
              putSectionHeader out (shOff + 384) 53 4 0x40 roRelaOff roRelaSize 8 2 8 24
              putSectionHeader out (shOff + 448) 71 4 0x40 rwRelaOff rwRelaSize 8 3 8 24
              putSectionHeader out (shOff + 512) 82 2 0 symOff symSize 9 (1 + mappingCount + nlocals) 8 24
              putSectionHeader out (shOff + 576) 90 3 0 strOff strSize 0 0 1 0
              putSectionHeader out (shOff + 640) 98 3 0 shstrOff shstrSize 0 0 1 0
              if hasSm
                then do
                  -- SHF_WRITE | SHF_ALLOC | SHF_GNU_RETAIN. Keep the map even
                  -- when references to __start and __stop do not retain it.
                  putSectionHeader out (shOff + 704) 108 1 0x200003 smOff smSize 0 0 8 0
                  putSectionHeader out (shOff + 768) 121 4 0x40 smRelaOff smRelaSize 8 11 8 24
                else ioReturn ()
              ioReturn (Right out)

objectBytes :: Object -> IO (Either String ByteArray)
objectBytes obj@(Object _ _ _ _ stackMaps) = do
  encSmRes <- SM.encodeStackMapSection SM.smAbiLinuxAapcs64 stackMaps
  writeEncodedObject obj encSmRes

objectBytesWithStats :: Object -> IO (Either String (ByteArray, Int, Int))
objectBytesWithStats obj@(Object _ _ _ _ stackMaps) =
  SM.objectWithStats SM.smAbiLinuxAapcs64 stackMaps (writeEncodedObject obj)

writeEncodedObject :: Object -> Either String SM.EncodedStackMap -> IO (Either String ByteArray)
writeEncodedObject (Object defs (Code codeSize words branches) ro@(Blob _ _ _ fieldsRO) rw@(Blob _ _ _ fieldsRW) _) encSmRes =
  case encSmRes of
    Left err -> ioReturn (Left err)
    Right encSm@(SM.EncodedStackMap _ _ smRelocs smCount) -> do
      let emitArm64Mapping = codeSize > 0
          mappingCount = if emitArm64Mapping then 1 else 0
          mappingStrBytes = if emitArm64Mapping then 3 else 0
          textNodes = fixupNodeCount 0 branches
          textCount = relocationCount 0 branches
          roCount = dataRelocationCount 0 fieldsRO
          rwCount = dataRelocationCount 0 fieldsRW
          totalSlots = textNodes + roCount + rwCount + smCount
      case partitionDefined (1 + mappingCount) 0 defs of
        DefinedLayout nlocals npublic defStrBytes revLoc revPub defMap initState -> do
          relocIds <- newIntArray (if totalSlots == 0 then 1 else totalSlots) 0
          let env = ResolveEnv defMap relocIds
          r1 <- resolveAArch64ElfRelocs env 0 initState branches
          case r1 of
            Left err -> ioReturn (Left err)
            Right st1 -> do
              r2 <- resolveDataRelocs env textNodes st1 fieldsRO
              case r2 of
                Left err -> ioReturn (Left err)
                Right st2 -> do
                  r3 <- resolveDataRelocs env (textNodes + roCount) st2 fieldsRW
                  case r3 of
                    Left err -> ioReturn (Left err)
                    Right st3 -> do
                      r4 <- resolveDataRelocs env (textNodes + roCount + rwCount) st3 smRelocs
                      case r4 of
                        Left err -> ioReturn (Left err)
                        Right (ResolveState undefMap uCount _ _) -> do
                          let undefOrder = M.toAscList undefMap
                              count = nlocals + npublic + uCount
                              strSize = 1 + mappingStrBytes + defStrBytes + undefStringBytes 0 undefOrder
                          if count + mappingCount > 16777215 || strSize > maxOffset
                            then ioReturn (Left "ELF64 symbol table too large")
                            else do
                              undefFinal <- newIntArray (if uCount == 0 then 1 else uCount) 0
                              fillUndefTable undefFinal (1 + mappingCount + nlocals + npublic) undefOrder
                              let entries = prependRevEntries (prependRevEntries (undefSymbolEntries undefOrder) revPub) revLoc
                                  meta = ElfLayoutMeta emAArch64 emitArm64Mapping 4 rAArch64Abs64 codeSize textCount textNodes mappingCount nlocals npublic count strSize
                              emitElf64Fast meta entries relocIds undefFinal (ElfArm64 words branches) ro rw encSm

x86_64ObjectBytes :: X86_64Object -> IO (Either String ByteArray)
x86_64ObjectBytes obj@(X86_64Object _ _ _ _ stackMaps) = do
  encSmRes <- SM.encodeStackMapSection SM.smAbiSysV64 stackMaps
  writeEncodedX86_64Object obj encSmRes

x86_64ObjectBytesWithStats :: X86_64Object -> IO (Either String (ByteArray, Int, Int))
x86_64ObjectBytesWithStats obj@(X86_64Object _ _ _ _ stackMaps) =
  SM.objectWithStats SM.smAbiSysV64 stackMaps (writeEncodedX86_64Object obj)

writeEncodedX86_64Object :: X86_64Object -> Either String SM.EncodedStackMap -> IO (Either String ByteArray)
writeEncodedX86_64Object (X86_64Object defs code@(X64F.Code codeSize _ branches) ro@(Blob _ _ _ fieldsRO) rw@(Blob _ _ _ fieldsRW) _) encSmRes =
  case encSmRes of
    Left err -> ioReturn (Left err)
    Right encSm@(SM.EncodedStackMap _ _ smRelocs smCount) -> do
      let textCount = x86_64RelocationCount 0 branches
          roCount = dataRelocationCount 0 fieldsRO
          rwCount = dataRelocationCount 0 fieldsRW
          totalSlots = textCount + roCount + rwCount + smCount
      case partitionDefined 1 0 defs of
        DefinedLayout nlocals npublic defStrBytes revLoc revPub defMap initState -> do
          relocIds <- newIntArray (if totalSlots == 0 then 1 else totalSlots) 0
          let env = ResolveEnv defMap relocIds
          r1 <- resolveX86ElfRelocs env 0 initState branches
          case r1 of
            Left err -> ioReturn (Left err)
            Right st1 -> do
              r2 <- resolveDataRelocs env textCount st1 fieldsRO
              case r2 of
                Left err -> ioReturn (Left err)
                Right st2 -> do
                  r3 <- resolveDataRelocs env (textCount + roCount) st2 fieldsRW
                  case r3 of
                    Left err -> ioReturn (Left err)
                    Right st3 -> do
                      r4 <- resolveDataRelocs env (textCount + roCount + rwCount) st3 smRelocs
                      case r4 of
                        Left err -> ioReturn (Left err)
                        Right (ResolveState undefMap uCount _ _) -> do
                          let undefOrder = M.toAscList undefMap
                              count = nlocals + npublic + uCount
                              strSize = 1 + defStrBytes + undefStringBytes 0 undefOrder
                          if count > 16777215 || strSize > maxOffset
                            then ioReturn (Left "ELF64 symbol table too large")
                            else do
                              undefFinal <- newIntArray (if uCount == 0 then 1 else uCount) 0
                              fillUndefTable undefFinal (1 + nlocals + npublic) undefOrder
                              let entries = prependRevEntries (prependRevEntries (undefSymbolEntries undefOrder) revPub) revLoc
                                  meta = ElfLayoutMeta emX86_64 False 16 rX86_64_64 codeSize textCount textCount 0 nlocals npublic count strSize
                              emitElf64Fast meta entries relocIds undefFinal (ElfX86_64 code) ro rw encSm

writeBytes :: String -> IO (Either String ByteArray) -> IO (Either String ())
writeBytes path producer = do
  result <- producer
  case result of
    Left err -> ioReturn (Left err)
    Right bytes -> do
      error <- writeByteFileOrError path bytes
      ioReturn (if eqString error "" then Right () else Left error)

writeObject :: String -> Object -> IO (Either String ())
writeObject path object = writeBytes path (objectBytes object)

writeX86_64Object :: String -> X86_64Object -> IO (Either String ())
writeX86_64Object path object = writeBytes path (x86_64ObjectBytes object)
