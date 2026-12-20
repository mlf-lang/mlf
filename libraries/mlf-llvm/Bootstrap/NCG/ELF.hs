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
    ElfSymbols (..),
    elfSymbols,
    objectBytes,
    writeObject,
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
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- ELF64 machine numbers and relocation types. X86_64 constants are kept
-- ready for Phase 2 so ELF64 layout helpers are shared without refactor.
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

-- Fixed 11-section ELF64 ET_REL object:
--   0 NULL, 1 .text, 2 .data.rel.ro, 3 .data, 4 .note.GNU-stack,
--   5 .rela.text, 6 .rela.data.rel.ro, 7 .rela.data,
--   8 .symtab, 9 .strtab, 10 .shstrtab.
-- Read-only static data may hold relocated pointers, so it resides in
-- .data.rel.ro (SHF_ALLOC | SHF_WRITE) rather than .rodata.
data Object = Object !(Map String Symbol) !Code !Blob !Blob

emptyObject :: Object
emptyObject = Object M.empty emptyCode emptyBlob emptyBlob

addFunction :: String -> Visibility -> [A64Inst] -> Object -> Either String Object
addFunction name visibility instructions =
  addEncoded name visibility (\code -> encodeFunction code instructions)

addPositioned :: String -> Visibility -> Positioned -> Object -> Either String Object
addPositioned name visibility ready =
  addEncoded name visibility (\code -> encodePositioned code ready)

addEncoded :: String -> Visibility -> (Code -> Either String Code) -> Object -> Either String Object
addEncoded name visibility encode (Object table code constants globals) =
  case code of
    Code start _ _ -> case define name (Defined visibility 1 start) table of
      Left err -> Left err
      Right next ->
        case encode code of
          Left err -> Left ("AArch64 function " ++ name ++ " " ++ err)
          Right encoded -> Right (Object next encoded constants globals)

addStatic :: Static -> Object -> Either String Object
addStatic (Static name visibility section alignment payload) (Object table code constants globals) =
  let place index (Blob size boundary chunks refs) =
        let offset = alignTo size alignment
            newBoundary = if boundary < alignment then alignment else boundary
         in case define name (Defined visibility index offset) table of
              Left err -> Left err
              Right next -> case fields offset newBoundary chunks refs payload of
                Left err -> Left ("static " ++ name ++ " " ++ err)
                Right blob -> case blob of
                  Blob total _ _ _ ->
                    if total == offset
                      then Left ("empty static definition " ++ name)
                      else
                        if index == 2
                          then Right (Object next code blob globals)
                          else Right (Object next code constants blob)
   in if alignment < 1 || alignment > 16 || andInt alignment (alignment - 1) /= 0
        then Left ("invalid static alignment for " ++ name)
        else case section of
          ReadOnly -> place 2 constants
          Writable -> place 3 globals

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

data ElfSymbols = ElfSymbols !Int !Int !Int !Int !Int [(String, Symbol)] !(Map String Int)

-- Reserve symbol index 0 for STN_UNDEF. When emitArm64Mapping is True
-- (non-empty AArch64 .text), reserve index 1 for the synthetic AAELF64 "$x"
-- local mapping symbol (kept outside Map String Symbol so it never collides
-- with or is referenced as a user symbol). Place all STB_LOCAL definitions
-- before STB_GLOBAL definitions and undefined references so .symtab's
-- sh_info equals 1 + mappingCount + nlocals. Names have no leading '_'.
elfSymbols :: Bool -> Map String Symbol -> Fixups -> DataFixups -> DataFixups -> Either String ElfSymbols
elfSymbols emitArm64Mapping defs code constants globals = do
  t1 <- references defs code
  t2 <- dataReferences t1 constants
  table <- dataReferences t2 globals
  let mappingCount = if emitArm64Mapping then 1 else 0
      mappingStrBytes = if emitArm64Mapping then 3 else 0
      local entry = case L.snd entry of
        Defined Local _ _ -> True
        _ -> False
      exported entry = case L.snd entry of
        Defined Exported _ _ -> True
        _ -> False
      imported entry = case L.snd entry of
        Undefined -> True
        _ -> False
      ordered = M.toAscList table
      locals = L.filter local ordered
      exports = L.filter exported ordered
      imports = L.filter imported ordered
      entries = L.append locals (L.append exports imports)
      nlocals = L.length locals
      npublic = L.length exports
      count = M.size table
      strSize = L.foldlStrict (\n entry -> n + 1 + stringUtf8Length (L.fst entry)) (1 + mappingStrBytes) ordered
      names = M.fromDistinctAscList (assignNumbers (1 + mappingCount) (1 + mappingCount + nlocals) (1 + mappingCount + nlocals + npublic) [] ordered)
   in if count + mappingCount > 16777215 || strSize > maxOffset
        then Left "ELF64 symbol table too large"
        else Right (ElfSymbols mappingCount nlocals npublic count strSize entries names)

assignNumbers :: Int -> Int -> Int -> [(String, Int)] -> [(String, Symbol)] -> [(String, Int)]
assignNumbers local public imported acc entries =
  seq
    local
    ( seq
        public
        ( seq
            imported
            ( seq
                acc
                ( case entries of
                    [] -> L.reverse acc
                    (name, symbol) : rest -> case symbol of
                      Defined Local _ _ -> assignNumbers (local + 1) public imported ((name, local) : acc) rest
                      Defined Exported _ _ -> assignNumbers local (public + 1) imported ((name, public) : acc) rest
                      Undefined -> assignNumbers local public (imported + 1) ((name, imported) : acc) rest
                )
            )
        )
    )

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

putAArch64Relocs :: ByteArray -> Map String Int -> Int -> Int -> Fixups -> IO ()
putAArch64Relocs out names definedEnd p refs = case refs of
  NoFixups -> ioReturn ()
  Fixup offset name kind rest -> do
    let symIdx = M.get compareString name names
        isLocalDef = symIdx < definedEnd
    case kind of
      PagePair reg -> do
        if isLocalDef
          then do
            putElfRela out p offset rAArch64AdrPrelPgHi21 symIdx 0
            putElfRela out (p + 24) (offset + 4) rAArch64AddAbsLo12Nc symIdx 0
            putWord out (elfHeaderSize + offset + 4) (0x91000000 + 33 * reg)
          else do
            putElfRela out p offset rAArch64AdrGotPage symIdx 0
            putElfRela out (p + 24) (offset + 4) rAArch64Ld64GotLo12Nc symIdx 0
        putAArch64Relocs out names definedEnd (p + 48) rest
      Call26 -> do
        putElfRela out p offset rAArch64Call26 symIdx 0
        putAArch64Relocs out names definedEnd (p + 24) rest
      Jump26 -> do
        putElfRela out p offset rAArch64Jump26 symIdx 0
        putAArch64Relocs out names definedEnd (p + 24) rest
      Absolute64 -> do
        putElfRela out p offset rAArch64Abs64 symIdx 0
        putAArch64Relocs out names definedEnd (p + 24) rest

objectBytes :: Object -> IO (Either String ByteArray)
objectBytes (Object defs (Code codeSize words branches) (Blob roSize roAlign ro fieldsRO) (Blob rwSize rwAlign rw fieldsRW)) =
  let emitArm64Mapping = codeSize > 0
   in case elfSymbols emitArm64Mapping defs branches fieldsRO fieldsRW of
        Left err -> ioReturn (Left err)
        Right (ElfSymbols mappingCount nlocals npublic count strSize entries names) ->
          let textOff = elfHeaderSize
              roOff = alignTo (textOff + codeSize) roAlign
              rwOff = alignTo (roOff + roSize) rwAlign
              noteOff = rwOff + rwSize
              textCount = relocationCount 0 branches
              roCount = dataRelocationCount 0 fieldsRO
              rwCount = dataRelocationCount 0 fieldsRW
              textRelaOff = alignTo noteOff 8
              textRelaSize = textCount * 24
              roRelaOff = textRelaOff + textRelaSize
              roRelaSize = roCount * 24
              rwRelaOff = roRelaOff + roRelaSize
              rwRelaSize = rwCount * 24
              symOff = rwRelaOff + rwRelaSize
              symCount = 1 + mappingCount + count
              symSize = symCount * 24
              strOff = symOff + symSize
              shstrOff = strOff + strSize
              shOff = alignTo (shstrOff + shstrtabSize) 8
              total = shOff + sectionCount * sectionHeaderSize
           in if total > maxOffset
                then ioReturn (Left "ELF64 object exceeds 2 GiB")
                else do
                  out <- newByteArray total 0
                  putElf64Header out emAArch64 shOff
                  putCode out (textOff + codeSize) words
                  putFieldsWith False out roOff ro
                  putFieldsWith False out rwOff rw
                  putAArch64Relocs out names (1 + mappingCount + nlocals + npublic) textRelaOff branches
                  putElfDataRelocs out names rAArch64Abs64 roRelaOff fieldsRO
                  putElfDataRelocs out names rAArch64Abs64 rwRelaOff fieldsRW
                  -- sym[0] stays all-zero STN_UNDEF; optional "$x" occupies sym[1].
                  if emitArm64Mapping
                    then do
                      putArm64MappingSymbol out (symOff + 24) strOff
                      putElfSymbols out (symOff + 48) strOff 4 entries
                    else putElfSymbols out (symOff + 24) strOff 1 entries
                  putShstrtab out shstrOff
                  -- Section headers 0..10 (index 0 stays all-zero SHT_NULL).
                  putSectionHeader out (shOff + 64) 1 1 6 textOff codeSize 0 0 4 0
                  putSectionHeader out (shOff + 128) 7 1 3 roOff roSize 0 0 roAlign 0
                  putSectionHeader out (shOff + 192) 20 1 3 rwOff rwSize 0 0 rwAlign 0
                  putSectionHeader out (shOff + 256) 26 1 0 noteOff 0 0 0 1 0
                  putSectionHeader out (shOff + 320) 42 4 0x40 textRelaOff textRelaSize 8 1 8 24
                  putSectionHeader out (shOff + 384) 53 4 0x40 roRelaOff roRelaSize 8 2 8 24
                  putSectionHeader out (shOff + 448) 71 4 0x40 rwRelaOff rwRelaSize 8 3 8 24
                  putSectionHeader out (shOff + 512) 82 2 0 symOff symSize 9 (1 + mappingCount + nlocals) 8 24
                  putSectionHeader out (shOff + 576) 90 3 0 strOff strSize 0 0 1 0
                  putSectionHeader out (shOff + 640) 98 3 0 shstrOff shstrtabSize 0 0 1 0
                  ioReturn (Right out)

writeObject :: String -> Object -> IO (Either String ())
writeObject path object = do
  result <- objectBytes object
  case result of
    Left err -> ioReturn (Left err)
    Right bytes -> do
      error <- writeByteFileOrError path bytes
      ioReturn (if eqString error "" then Right () else Left error)
