-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.COFF
  ( module Bootstrap.NCG.Binary,
    CoffRelocKind (..),
    CodeRelocs (..),
    CodeChunks (..),
    CodeSection (..),
    Object (..),
    X86_64Object (..),
    emptyObject,
    emptyX86_64Object,
    addFunctionBytes,
    addFunctionSlice,
    addStatic,
    addX86_64Function,
    addX86_64Positioned,
    addX86_64Static,
    CoffSymbols (..),
    coffSymbolsFromTable,
    coffSymbols,
    objectBytes,
    writeObject,
    x86_64ObjectBytes,
    x86_64ObjectBytesWithStats,
    writeX86_64Object,
    validateCOFF64,
    imageFileMachineAmd64,
    imageRelAmd64Addr64,
    imageRelAmd64Addr32Nb,
    imageRelAmd64Rel32,
    imageRelAmd64Secrel,
    imageSymClassExternal,
    imageSymClassStatic,
    imageSymDtypeFunction,
    imageScnLnkNrelocOvfl,
    coffHeaderSize,
    sectionHeaderSize,
    sectionCount,
    symbolEntrySize,
    relocEntrySize,
    relocOverflowThreshold,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import Bootstrap.NCG.Binary
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.StackMap as SM
import qualified Bootstrap.NCG.X86_64.Fixup as X64F
import Bootstrap.NCG.X86_64.Physical (X64Inst)
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- PE/COFF64 (x86_64) constants and fixed 3-section object emitter:
--   section 1: .text  (code, executable, read-only, 16-byte aligned)
--   section 2: .rdata (read-only static data)
--   section 3: .data  (writable static data)
-- Names are emitted without any leading '_' (x86_64 COFF convention).
-- All signed pointer addends are stored inline in section bytes.
imageFileMachineAmd64 :: Int
imageFileMachineAmd64 = 0x8664

imageRelAmd64Addr64 :: Int
imageRelAmd64Addr64 = 1

imageRelAmd64Addr32Nb :: Int
imageRelAmd64Addr32Nb = 3

imageRelAmd64Rel32 :: Int
imageRelAmd64Rel32 = 4

imageRelAmd64Secrel :: Int
imageRelAmd64Secrel = 11

imageSymClassExternal :: Int
imageSymClassExternal = 2

imageSymClassStatic :: Int
imageSymClassStatic = 3

imageSymDtypeFunction :: Int
imageSymDtypeFunction = 0x20

imageScnLnkNrelocOvfl :: Int
imageScnLnkNrelocOvfl = 0x01000000

coffHeaderSize :: Int
coffHeaderSize = 20

sectionHeaderSize :: Int
sectionHeaderSize = 40

sectionCount :: Int
sectionCount = 3

symbolEntrySize :: Int
symbolEntrySize = 18

relocEntrySize :: Int
relocEntrySize = 10

relocOverflowThreshold :: Int
relocOverflowThreshold = 65535

data CoffRelocKind = RelAddr64 | RelAddr32Nb | RelRel32 | RelSecrel

relocTypeCode :: CoffRelocKind -> Int
relocTypeCode kind = case kind of
  RelAddr64 -> imageRelAmd64Addr64
  RelAddr32Nb -> imageRelAmd64Addr32Nb
  RelRel32 -> imageRelAmd64Rel32
  RelSecrel -> imageRelAmd64Secrel

-- PE/COFF AMD64 relocation field byte widths (shared by writer & validator).
-- Types 0 (ABSOLUTE) and 15 (PAIR) patch 0 bytes; 1 (ADDR64) patches 8 bytes;
-- 10 (SECTION) patches 2 bytes; 12 (SECREL7) patches 1 byte; all remaining
-- standard AMD64 types (ADDR32, ADDR32NB, REL32, REL32_1..5, SECREL, TOKEN,
-- SREL32, SSPAN32) patch 4 bytes.
coffRelocTypeWidth :: Int -> Either String Int
coffRelocTypeWidth rType =
  if rType == 0 || rType == 15
    then Right 0
    else
      if rType == imageRelAmd64Addr64
        then Right 8
        else
          if rType == 10
            then Right 2
            else
              if rType == 12
                then Right 1
                else
                  if rType
                    == 2
                    || rType
                    == imageRelAmd64Addr32Nb
                    || rType
                    == imageRelAmd64Rel32
                    || (rType >= 5 && rType <= 9)
                    || rType
                    == imageRelAmd64Secrel
                    || rType
                    == 13
                    || rType
                    == 14
                    || rType
                    == 16
                    then Right 4
                    else Left ("unsupported COFF64 relocation type " ++ showInt rType)

relocWidth :: CoffRelocKind -> Int
relocWidth kind = case coffRelocTypeWidth (relocTypeCode kind) of
  Right w -> w
  Left _ -> 4

data CodeRelocs = NoCodeRelocs | CodeReloc !Int !String !CoffRelocKind !CodeRelocs

data CodeChunks
  = NoCodeChunks
  | CodeBytes !Int [Int] !CodeChunks
  | CodeSlice !Int !ByteArray !Int !CodeChunks

data CodeSection = CodeSection !Int !CodeChunks !CodeRelocs

data Object = Object !(Map String Symbol) !CodeSection !Blob !Blob

data X86_64Object = X86_64Object !(Map String Symbol) !X64F.Code !Blob !Blob !SM.StackMapSection

emptyObject :: Object
emptyObject = Object M.empty (CodeSection 0 NoCodeChunks NoCodeRelocs) emptyBlob emptyBlob

emptyX86_64Object :: X86_64Object
emptyX86_64Object = X86_64Object M.empty X64F.emptyCode emptyBlob emptyBlob SM.emptyStackMapSection

validateBytes :: Int -> [Int] -> Either String Int
validateBytes count bytes =
  seq
    count
    ( case bytes of
        [] -> Right count
        b : rest ->
          if b < 0 || b > 255
            then Left ("invalid machine code byte " ++ showInt b)
            else validateBytes (count + 1) rest
    )

addCodeRelocs :: Int -> Int -> CodeRelocs -> [(Int, String, CoffRelocKind)] -> Either String CodeRelocs
addCodeRelocs start fnLen acc relocs =
  seq
    acc
    ( case relocs of
        [] -> Right acc
        (relOff, name, kind) : rest ->
          let width = relocWidth kind
           in if L.not (validName name)
                then Left "invalid code relocation symbol name"
                else
                  if relOff < 0 || width > fnLen - relOff
                    then Left ("code relocation out of bounds for " ++ name)
                    else
                      let next = CodeReloc (start + relOff) name kind acc
                       in seq next (addCodeRelocs start fnLen next rest)
    )

addFunctionBytes :: String -> Visibility -> [Int] -> [(Int, String, CoffRelocKind)] -> Object -> Either String Object
addFunctionBytes name visibility bytes relocs (Object table (CodeSection start chunks oldRelocs) constants globals) =
  case validateBytes 0 bytes of
    Left err -> Left ("COFF64 function " ++ name ++ ": " ++ err)
    Right fnLen ->
      if fnLen == 0
        then Left ("empty COFF64 function " ++ name)
        else
          if fnLen > maxOffset - start
            then Left ("COFF64 .text exceeds 2 GiB at " ++ name)
            else case define name (Defined visibility 1 start) table of
              Left err -> Left err
              Right nextTable -> case addCodeRelocs start fnLen oldRelocs relocs of
                Left err -> Left ("COFF64 function " ++ name ++ ": " ++ err)
                Right nextRelocs ->
                  let nextChunks = CodeBytes start bytes chunks
                   in seq nextChunks (Right (Object nextTable (CodeSection (start + fnLen) nextChunks nextRelocs) constants globals))

addFunctionSlice :: String -> Visibility -> ByteArray -> Int -> [(Int, String, CoffRelocKind)] -> Object -> Either String Object
addFunctionSlice name visibility src fnLen relocs (Object table (CodeSection start chunks oldRelocs) constants globals) =
  if fnLen <= 0
    then Left ("empty or invalid COFF64 function slice " ++ name)
    else
      if fnLen > maxOffset - start
        then Left ("COFF64 .text exceeds 2 GiB at " ++ name)
        else case define name (Defined visibility 1 start) table of
          Left err -> Left err
          Right nextTable -> case addCodeRelocs start fnLen oldRelocs relocs of
            Left err -> Left ("COFF64 function " ++ name ++ ": " ++ err)
            Right nextRelocs ->
              let nextChunks = CodeSlice start src fnLen chunks
               in seq nextChunks (Right (Object nextTable (CodeSection (start + fnLen) nextChunks nextRelocs) constants globals))

addStatic :: Static -> Object -> Either String Object
addStatic item (Object table code constants globals) =
  case placeStatic (Just "COFF64 static section overflow for ") item table constants globals of
    Left err -> Left err
    Right (next, nextRO, nextRW) -> Right (Object next code nextRO nextRW)

addX86_64Encoded :: String -> Visibility -> (X64F.Code -> Either String (X64F.Code, Maybe SM.FunctionStackMap)) -> X86_64Object -> Either String X86_64Object
addX86_64Encoded name visibility encode (X86_64Object table code constants globals stackMaps) =
  case code of
    X64F.Code start _ _ -> case define name (Defined visibility 1 start) table of
      Left err -> Left err
      Right next ->
        case encode code of
          Left err -> Left ("COFF64 x86_64 function " ++ name ++ " " ++ err)
          Right (encoded, maybeSm) -> case encoded of
            X64F.Code end _ _ ->
              if end <= start
                then Left ("empty COFF64 function " ++ name)
                else
                  if end > maxOffset
                    then Left ("COFF64 .text exceeds 2 GiB at " ++ name)
                    else
                      let nextSm = case maybeSm of
                            Nothing -> stackMaps
                            Just fnMap -> SM.addFunctionStackMap fnMap stackMaps
                       in seq nextSm (Right (X86_64Object next encoded constants globals nextSm))

addX86_64Function :: String -> Visibility -> [X64Inst] -> X86_64Object -> Either String X86_64Object
addX86_64Function name visibility body =
  addX86_64Encoded name visibility (\code -> L.mapEither (\c -> (c, Nothing)) (X64F.encodeFunction code body))

addX86_64Positioned :: String -> Visibility -> X64F.Positioned -> X86_64Object -> Either String X86_64Object
addX86_64Positioned name visibility ready =
  addX86_64Encoded name visibility (\code -> X64F.encodePositionedWithStackMap name code ready)

addX86_64Static :: Static -> X86_64Object -> Either String X86_64Object
addX86_64Static item (X86_64Object table code constants globals stackMaps) =
  case placeStatic (Just "COFF64 static section overflow for ") item table constants globals of
    Left err -> Left err
    Right (next, nextRO, nextRW) -> Right (X86_64Object next code nextRO nextRW stackMaps)

x86FixupRelocType :: X64F.Relocation -> Either String (Int, Int)
x86FixupRelocType kind = case kind of
  X64F.RelPC32 -> Right (imageRelAmd64Rel32, relocWidth RelRel32)
  X64F.RipRel32 -> Right (imageRelAmd64Rel32, relocWidth RelRel32)
  X64F.Absolute64 -> Right (imageRelAmd64Addr64, relocWidth RelAddr64)
  X64F.GotRel32 -> Left "COFF64 does not support ELF GOT relocations"

x86CodeReferences :: Int -> Map String Symbol -> Int -> X64F.Fixups -> Either String (Map String Symbol, Int)
x86CodeReferences codeSize table count refs =
  seq
    table
    ( seq
        count
        ( case refs of
            X64F.NoFixups -> Right (table, count)
            X64F.Fixup offset name kind rest -> case x86FixupRelocType kind of
              Left err -> Left err
              Right (_, width) ->
                if L.not (validName name)
                  then Left "invalid relocation target name"
                  else
                    if offset < 0 || width > codeSize - offset
                      then Left ("code relocation out of bounds for " ++ name)
                      else case M.lookup compareString name table of
                        Nothing ->
                          let nextTable = M.insert compareString name Undefined table
                           in seq nextTable (x86CodeReferences codeSize nextTable (count + 1) rest)
                        Just (Defined _ sec _) -> case kind of
                          X64F.RelPC32 ->
                            if sec == 1
                              then x86CodeReferences codeSize table (count + 1) rest
                              else Left ("COFF64 branch relocation targets non-code symbol " ++ name)
                          _ -> x86CodeReferences codeSize table (count + 1) rest
                        Just Undefined -> x86CodeReferences codeSize table (count + 1) rest
        )
    )

codeReferences :: Map String Symbol -> CodeRelocs -> Either String (Map String Symbol)
codeReferences table refs =
  seq
    table
    ( case refs of
        NoCodeRelocs -> Right table
        CodeReloc _ name _ rest -> case M.lookup compareString name table of
          Nothing ->
            if validName name
              then codeReferences (M.insert compareString name Undefined table) rest
              else Left "invalid relocation target name"
          Just _ -> codeReferences table rest
    )

codeRelocationCount :: Int -> CodeRelocs -> Int
codeRelocationCount count refs =
  seq
    count
    ( case refs of
        NoCodeRelocs -> count
        CodeReloc _ _ _ rest -> codeRelocationCount (count + 1) rest
    )

revAppend :: forall a. [a] -> [a] -> [a]
revAppend xs acc =
  seq
    acc
    ( case xs of
        [] -> acc
        x : rest -> revAppend rest (x : acc)
    )

data SymbolPart = SymbolPart [(String, Symbol)] [(String, Symbol)] [(String, Symbol)] !Int !Int !Int !Int

partitionSymbols :: SymbolPart -> [(String, Symbol)] -> SymbolPart
partitionSymbols part remaining = case part of
  SymbolPart locals exports imports nlocals npublic nimport strSize ->
    seq
      locals
      ( seq
          exports
          ( seq
              imports
              ( seq
                  nlocals
                  ( seq
                      npublic
                      ( seq
                          nimport
                          ( seq
                              strSize
                              ( case remaining of
                                  [] -> part
                                  entry@(name, symbol) : rest ->
                                    let len = stringUtf8Length name
                                        nextStr = if len > 8 then strSize + 1 + len else strSize
                                     in seq
                                          nextStr
                                          ( case symbol of
                                              Defined Local _ _ ->
                                                partitionSymbols (SymbolPart (entry : locals) exports imports (nlocals + 1) npublic nimport nextStr) rest
                                              Defined Exported _ _ ->
                                                partitionSymbols (SymbolPart locals (entry : exports) imports nlocals (npublic + 1) nimport nextStr) rest
                                              Undefined ->
                                                partitionSymbols (SymbolPart locals exports (entry : imports) nlocals npublic (nimport + 1) nextStr) rest
                                          )
                              )
                          )
                      )
                  )
              )
          )
      )

data CoffSymbols = CoffSymbols !Int !Int !Int !Int [(String, Symbol)] !(Map String Int)

coffSymbolsFromTable :: Map String Symbol -> Either String CoffSymbols
coffSymbolsFromTable table =
  let ordered = M.toAscList table
   in case partitionSymbols (SymbolPart [] [] [] 0 0 0 4) ordered of
        SymbolPart localsRev exportsRev importsRev nlocals npublic nimport strSize ->
          let count = nlocals + npublic + nimport
              entries = revAppend localsRev (revAppend exportsRev (revAppend importsRev []))
              names = M.fromDistinctAscList (assignSymbolNumbers 0 nlocals (nlocals + npublic) ordered)
           in if count > maxOffset / symbolEntrySize || strSize < 4 || strSize > maxOffset
                then Left "COFF64 symbol or string table too large"
                else Right (CoffSymbols nlocals npublic count strSize entries names)

-- Assign 0-based COFF symbol indices. Local symbols precede exported symbols
-- and undefined imports. Only names longer than 8 UTF-8 bytes occupy the
-- 4-byte length-prefixed string table; shorter names sit inline in 8 bytes.
coffSymbols :: Map String Symbol -> CodeRelocs -> DataFixups -> DataFixups -> Either String CoffSymbols
coffSymbols defs code constants globals = do
  t1 <- codeReferences defs code
  t2 <- dataReferences t1 constants
  table <- dataReferences t2 globals
  coffSymbolsFromTable table

checkCodeSlices :: CodeChunks -> IO (Either String ())
checkCodeSlices chunks = case chunks of
  NoCodeChunks -> ioReturn (Right ())
  CodeBytes _ _ rest -> checkCodeSlices rest
  CodeSlice _ src len rest -> do
    actual <- lengthByteArray src
    if len > actual
      then ioReturn (Left "COFF64 code slice exceeds source ByteArray length")
      else checkCodeSlices rest

putCodeBytes :: ByteArray -> Int -> [Int] -> IO ()
putCodeBytes out p bytes = case bytes of
  [] -> ioReturn ()
  b : rest -> do
    writeByteArray out p b
    putCodeBytes out (p + 1) rest

copySlice :: ByteArray -> ByteArray -> Int -> Int -> Int -> IO ()
copySlice src out p len i =
  if i == len
    then ioReturn ()
    else
      if len - i >= 4
        then do
          a <- readByteArray src i
          writeByteArray out (p + i) a
          b <- readByteArray src (i + 1)
          writeByteArray out (p + i + 1) b
          c <- readByteArray src (i + 2)
          writeByteArray out (p + i + 2) c
          d <- readByteArray src (i + 3)
          writeByteArray out (p + i + 3) d
          copySlice src out p len (i + 4)
        else do
          x <- readByteArray src i
          writeByteArray out (p + i) x
          copySlice src out p len (i + 1)

putCodeChunks :: ByteArray -> Int -> CodeChunks -> IO ()
putCodeChunks out base chunks = case chunks of
  NoCodeChunks -> ioReturn ()
  CodeBytes offset bytes rest -> do
    putCodeBytes out (base + offset) bytes
    putCodeChunks out base rest
  CodeSlice offset src len rest -> do
    copySlice src out (base + offset) len 0
    putCodeChunks out base rest

alignFlag :: Int -> Int
alignFlag alignment = case alignment of
  1 -> 0x00100000
  2 -> 0x00200000
  4 -> 0x00300000
  8 -> 0x00400000
  _ -> 0x00500000

relocTableBytes :: Int -> Int
relocTableBytes count =
  if count == 0
    then 0
    else
      if count >= relocOverflowThreshold
        then (count + 1) * relocEntrySize
        else count * relocEntrySize

sectionHeaderRelocCount :: Int -> Int
sectionHeaderRelocCount count =
  if count >= relocOverflowThreshold then 0xffff else count

sectionCharacteristics :: Int -> Int -> Int
sectionCharacteristics baseFlags count =
  if count >= relocOverflowThreshold
    then baseFlags + imageScnLnkNrelocOvfl
    else baseFlags

putCoffHeader :: ByteArray -> Int -> Int -> IO ()
putCoffHeader out symOff symCount = do
  putHalf out 0 imageFileMachineAmd64
  putHalf out 2 sectionCount
  putWord out 4 0
  putWord out 8 (if symCount == 0 then 0 else symOff)
  putWord out 12 symCount
  putHalf out 16 0
  putHalf out 18 0

putCoffSectionHeader :: ByteArray -> Int -> String -> Int -> Int -> Int -> Int -> Int -> IO ()
putCoffSectionHeader out p name rawSize rawOff relaOff relaCount flags = do
  putText out p name
  putWord out (p + 16) rawSize
  putWord out (p + 20) (if rawSize == 0 then 0 else rawOff)
  putWord out (p + 24) (if relaCount == 0 then 0 else relaOff)
  putHalf out (p + 32) (sectionHeaderRelocCount relaCount)
  putWord out (p + 36) (sectionCharacteristics flags relaCount)

putCoffReloc :: ByteArray -> Int -> Int -> Int -> Int -> IO ()
putCoffReloc out p vaddr symIdx rtype = do
  putWord out p vaddr
  putWord out (p + 4) symIdx
  putHalf out (p + 8) rtype

putCodeRelocsRev :: ByteArray -> Map String Int -> Int -> CodeRelocs -> IO ()
putCodeRelocsRev out names endPos refs = case refs of
  NoCodeRelocs -> ioReturn ()
  CodeReloc offset name kind rest -> do
    let symIdx = M.get compareString name names
        pos = endPos - relocEntrySize
    putCoffReloc out pos offset symIdx (relocTypeCode kind)
    putCodeRelocsRev out names pos rest

putDataRelocsRev :: ByteArray -> Map String Int -> Int -> DataFixups -> IO ()
putDataRelocsRev out names endPos refs = case refs of
  NoDataFixups -> ioReturn ()
  DataFixup offset name _ rest -> do
    let symIdx = M.get compareString name names
        pos = endPos - relocEntrySize
    putCoffReloc out pos offset symIdx imageRelAmd64Addr64
    putDataRelocsRev out names pos rest

putCoffSymbols :: ByteArray -> Int -> Int -> Int -> [(String, Symbol)] -> IO ()
putCoffSymbols out symPos strOff cursor entries = case entries of
  [] -> ioReturn ()
  (name, symbol) : rest -> do
    let len = stringUtf8Length name
    nextCursor <-
      if len <= 8
        then do
          putText out symPos name
          ioReturn cursor
        else do
          putWord out (symPos + 4) cursor
          putText out (strOff + cursor) name
          ioReturn (cursor + 1 + len)
    case symbol of
      Undefined -> do
        writeByteArray out (symPos + 16) imageSymClassExternal
        ioReturn ()
      Defined visibility section offset -> do
        let storageClass = case visibility of
              Local -> imageSymClassStatic
              Exported -> imageSymClassExternal
            symType = if section == 1 then imageSymDtypeFunction else 0
        putWord out (symPos + 8) offset
        putHalf out (symPos + 12) section
        putHalf out (symPos + 14) symType
        writeByteArray out (symPos + 16) storageClass
        ioReturn ()
    putCoffSymbols out (symPos + symbolEntrySize) strOff nextCursor rest

emitCoffObject ::
  CoffSymbols ->
  Int ->
  Int ->
  (ByteArray -> Int -> IO ()) ->
  (ByteArray -> Map String Int -> Int -> IO ()) ->
  Blob ->
  Blob ->
  IO (Either String ByteArray)
emitCoffObject (CoffSymbols _ _ symCount strSize entries names) codeSize codeCount writeCode writeCodeRelocs (Blob roSize roAlign ro fieldsRO) (Blob rwSize rwAlign rw fieldsRW) =
  let roCount = dataRelocationCount 0 fieldsRO
      rwCount = dataRelocationCount 0 fieldsRW
      maxRelCount = maxOffset / relocEntrySize - 1
      textOff = alignTo (coffHeaderSize + sectionCount * sectionHeaderSize) 16
      roOff = alignTo (textOff + codeSize) roAlign
      rwOff = alignTo (roOff + roSize) rwAlign
      textRelaOff = alignTo (rwOff + rwSize) 4
      textRelaSize = relocTableBytes codeCount
      roRelaOff = textRelaOff + textRelaSize
      roRelaSize = relocTableBytes roCount
      rwRelaOff = roRelaOff + roRelaSize
      rwRelaSize = relocTableBytes rwCount
      symOff = alignTo (rwRelaOff + rwRelaSize) 4
      symSize = symCount * symbolEntrySize
      strOff = symOff + symSize
      total = if symCount == 0 then symOff else strOff + strSize
   in if codeCount > maxRelCount || roCount > maxRelCount || rwCount > maxRelCount
        then ioReturn (Left "COFF64 relocation table too large")
        else
          if codeSize
            > maxOffset
            - textOff
            || roOff
            < 0
            || roSize
            > maxOffset
            - roOff
            || rwOff
            < 0
            || rwSize
            > maxOffset
            - rwOff
            || textRelaOff
            < 0
            || textRelaSize
            > maxOffset
            - textRelaOff
            || roRelaSize
            > maxOffset
            - roRelaOff
            || rwRelaSize
            > maxOffset
            - rwRelaOff
            || symOff
            < 0
            || symSize
            > maxOffset
            - symOff
            || (symCount > 0 && strSize > maxOffset - strOff)
            || total
            < 0
            || total
            > maxOffset
            then ioReturn (Left "COFF64 object exceeds 2 GiB")
            else do
              out <- newByteArray total 0
              putCoffHeader out symOff symCount
              putCoffSectionHeader out 20 ".text" codeSize textOff textRelaOff codeCount 0x60500020
              putCoffSectionHeader out 60 ".rdata" roSize roOff roRelaOff roCount (0x40000040 + alignFlag roAlign)
              putCoffSectionHeader out 100 ".data" rwSize rwOff rwRelaOff rwCount (0xc0000040 + alignFlag rwAlign)
              writeCode out textOff
              putFieldsWith True out roOff ro
              putFieldsWith True out rwOff rw
              if codeCount >= relocOverflowThreshold
                then putCoffReloc out textRelaOff (codeCount + 1) 0 0
                else ioReturn ()
              writeCodeRelocs out names (textRelaOff + textRelaSize)
              if roCount >= relocOverflowThreshold
                then putCoffReloc out roRelaOff (roCount + 1) 0 0
                else ioReturn ()
              putDataRelocsRev out names (roRelaOff + roRelaSize) fieldsRO
              if rwCount >= relocOverflowThreshold
                then putCoffReloc out rwRelaOff (rwCount + 1) 0 0
                else ioReturn ()
              putDataRelocsRev out names (rwRelaOff + rwRelaSize) fieldsRW
              if symCount > 0
                then do
                  putWord out strOff strSize
                  putCoffSymbols out symOff strOff 4 entries
                else ioReturn ()
              ioReturn (Right out)

objectBytes :: Object -> IO (Either String ByteArray)
objectBytes (Object defs (CodeSection codeSize codeChunks codeRelocs) roBlob@(Blob _ _ _ fieldsRO) rwBlob@(Blob _ _ _ fieldsRW)) = do
  sliceCheck <- checkCodeSlices codeChunks
  case sliceCheck of
    Left err -> ioReturn (Left err)
    Right () ->
      case coffSymbols defs codeRelocs fieldsRO fieldsRW of
        Left err -> ioReturn (Left err)
        Right syms ->
          emitCoffObject
            syms
            codeSize
            (codeRelocationCount 0 codeRelocs)
            (\out textOff -> putCodeChunks out textOff codeChunks)
            (\out names endPos -> putCodeRelocsRev out names endPos codeRelocs)
            roBlob
            rwBlob

-- Private zero-initialized COFF64 relocation writer (rtype < 256).
putCoffRelocZeroed :: ByteArray -> Int -> Int -> Int -> Int -> IO ()
putCoffRelocZeroed out p vaddr symIdx rtype = do
  writeByteArray out p (andInt vaddr 255)
  writeByteArray out (p + 1) (andInt (unsignedShiftRInt vaddr 8) 255)
  writeByteArray out (p + 2) (andInt (unsignedShiftRInt vaddr 16) 255)
  writeByteArray out (p + 3) (andInt (unsignedShiftRInt vaddr 24) 255)
  writeByteArray out (p + 4) (andInt symIdx 255)
  writeByteArray out (p + 5) (andInt (unsignedShiftRInt symIdx 8) 255)
  writeByteArray out (p + 6) (andInt (unsignedShiftRInt symIdx 16) 255)
  writeByteArray out (p + 7) (andInt (unsignedShiftRInt symIdx 24) 255)
  writeByteArray out (p + 8) (andInt rtype 255)
  ioReturn ()

data CoffFastRelocCtx = CoffFastRelocCtx !ByteArray !IntArray !IntArray

putDataRelocsRevFast :: CoffFastRelocCtx -> Int -> Int -> DataFixups -> IO ()
putDataRelocsRevFast ctx@(CoffFastRelocCtx out relocIds undefFinal) endPos idx refs = case refs of
  NoDataFixups -> ioReturn ()
  DataFixup offset _ _ rest -> do
    raw <- readIntArray relocIds idx
    symIdx <- if raw >= 0 then ioReturn raw else readIntArray undefFinal (0 - 1 - raw)
    let pos = endPos - relocEntrySize
    putCoffRelocZeroed out pos offset symIdx imageRelAmd64Addr64
    putDataRelocsRevFast ctx pos (idx + 1) rest

putX86CodeRelocsRevFast :: CoffFastRelocCtx -> Int -> Int -> X64F.Fixups -> IO ()
putX86CodeRelocsRevFast ctx@(CoffFastRelocCtx out relocIds undefFinal) endPos idx refs = case refs of
  X64F.NoFixups -> ioReturn ()
  X64F.Fixup offset _ kind rest -> do
    raw <- readIntArray relocIds idx
    symIdx <- if raw >= 0 then ioReturn raw else readIntArray undefFinal (0 - 1 - raw)
    let pos = endPos - relocEntrySize
        rtype = case kind of
          X64F.Absolute64 -> imageRelAmd64Addr64
          _ -> imageRelAmd64Rel32
    putCoffRelocZeroed out pos offset symIdx rtype
    putX86CodeRelocsRevFast ctx pos (idx + 1) rest

data CoffResolveEnv = CoffResolveEnv !Int !(Map String Int) !IntArray

resolveX86CoffRelocs :: CoffResolveEnv -> Int -> ResolveState -> X64F.Fixups -> IO (Either String ResolveState)
resolveX86CoffRelocs env@(CoffResolveEnv codeSize defMap relocIds) idx state@(ResolveState undefMap uCount lastName lastPacked) refs =
  case refs of
    X64F.NoFixups -> ioReturn (Right state)
    X64F.Fixup offset name kind rest -> case x86FixupRelocType kind of
      Left err -> ioReturn (Left err)
      Right (_, width) ->
        if offset < 0 || width > codeSize - offset
          then
            if L.not (validName name)
              then ioReturn (Left "invalid relocation target name")
              else ioReturn (Left ("code relocation out of bounds for " ++ name))
          else
            let checkSec packed = case kind of
                  X64F.RelPC32 -> packed < 0 || andInt packed 3 == 1
                  _ -> True
             in if eqString name lastName && lastPacked /= 0
                  then
                    if checkSec lastPacked
                      then do
                        let stored = if lastPacked > 0 then unsignedShiftRInt lastPacked 2 else lastPacked
                        writeIntArray relocIds idx stored
                        resolveX86CoffRelocs env (idx + 1) state rest
                      else ioReturn (Left ("COFF64 branch relocation targets non-code symbol " ++ name))
                  else case M.lookup compareString name defMap of
                    Just packed ->
                      if checkSec packed
                        then do
                          writeIntArray relocIds idx (unsignedShiftRInt packed 2)
                          let nextState = ResolveState undefMap uCount name packed
                          seq nextState (resolveX86CoffRelocs env (idx + 1) nextState rest)
                        else ioReturn (Left ("COFF64 branch relocation targets non-code symbol " ++ name))
                    Nothing -> case M.lookup compareString name undefMap of
                      Just rawUid -> do
                        let code = 0 - 1 - rawUid
                        writeIntArray relocIds idx code
                        let nextState = seq code (ResolveState undefMap uCount name code)
                        seq nextState (resolveX86CoffRelocs env (idx + 1) nextState rest)
                      Nothing ->
                        if validName name
                          then do
                            let code = 0 - 1 - uCount
                                nextUndef = M.insert compareString name uCount undefMap
                                nextCount = uCount + 1
                                nextState = seq nextUndef (seq nextCount (seq code (ResolveState nextUndef nextCount name code)))
                            writeIntArray relocIds idx code
                            seq nextState (resolveX86CoffRelocs env (idx + 1) nextState rest)
                          else ioReturn (Left "invalid relocation target name")

x86_64RelocCount :: Int -> X64F.Fixups -> Int
x86_64RelocCount count refs =
  seq
    count
    ( case refs of
        X64F.NoFixups -> count
        X64F.Fixup _ _ _ rest -> x86_64RelocCount (count + 1) rest
    )

data CoffSymCtx = CoffSymCtx !ByteArray !Int

putCoffSymbolsZeroed :: CoffSymCtx -> Int -> Int -> [(String, Symbol)] -> IO ()
putCoffSymbolsZeroed ctx@(CoffSymCtx out strOff) symPos cursor entries = case entries of
  [] -> ioReturn ()
  (name, symbol) : rest -> do
    let len = stringUtf8Length name
    nextCursor <-
      if len <= 8
        then do
          putText out symPos name
          ioReturn cursor
        else do
          putWord out (symPos + 4) cursor
          putText out (strOff + cursor) name
          ioReturn (cursor + 1 + len)
    case symbol of
      Undefined -> do
        writeByteArray out (symPos + 16) imageSymClassExternal
        ioReturn ()
      Defined visibility section offset -> do
        let storageClass = case visibility of
              Local -> imageSymClassStatic
              Exported -> imageSymClassExternal
            symType = if section == 1 then imageSymDtypeFunction else 0
        putWord out (symPos + 8) offset
        writeByteArray out (symPos + 12) section
        if symType /= 0 then writeByteArray out (symPos + 14) symType else ioReturn ()
        writeByteArray out (symPos + 16) storageClass
        ioReturn ()
    putCoffSymbolsZeroed ctx (symPos + symbolEntrySize) nextCursor rest

-- Concrete DirectIO emitter for x86_64 COFF64 (no higher-order IO callbacks).
-- Emits 3 sections (.text, .rdata, .data) when no stack maps are present, or
-- 4 sections (adding 8-byte-aligned .mlfsm$m) when stack maps are present.
emitX86CoffFast ::
  Int ->
  Int ->
  [(String, Symbol)] ->
  Int ->
  X64F.Code ->
  IntArray ->
  IntArray ->
  Blob ->
  Blob ->
  SM.EncodedStackMap ->
  IO (Either String ByteArray)
emitX86CoffFast symCount strSize entries codeCount code@(X64F.Code codeSize _ codeRelocs) relocIds undefFinal (Blob roSize roAlign ro fieldsRO) (Blob rwSize rwAlign rw fieldsRW) (SM.EncodedStackMap smBytes smSize smRelocs smCount) =
  let roCount = dataRelocationCount 0 fieldsRO
      rwCount = dataRelocationCount 0 fieldsRW
      hasSm = smSize > 0
      numSects = if hasSm then 4 else sectionCount
      maxRelCount = maxOffset / relocEntrySize - 1
      textOff = alignTo (coffHeaderSize + numSects * sectionHeaderSize) 16
      roOff = alignTo (textOff + codeSize) roAlign
      rwOff = alignTo (roOff + roSize) rwAlign
      smOff = if hasSm then alignTo (rwOff + rwSize) 8 else rwOff + rwSize
      textRelaOff = alignTo (smOff + smSize) 4
      textRelaSize = relocTableBytes codeCount
      roRelaOff = textRelaOff + textRelaSize
      roRelaSize = relocTableBytes roCount
      rwRelaOff = roRelaOff + roRelaSize
      rwRelaSize = relocTableBytes rwCount
      smRelaOff = rwRelaOff + rwRelaSize
      smRelaSize = relocTableBytes smCount
      symOff = alignTo (smRelaOff + smRelaSize) 4
      symSize = symCount * symbolEntrySize
      strOff = symOff + symSize
      total = if symCount == 0 then symOff else strOff + strSize
   in if codeCount > maxRelCount || roCount > maxRelCount || rwCount > maxRelCount || smCount > maxRelCount
        then ioReturn (Left "COFF64 relocation table too large")
        else
          if codeSize
            > maxOffset
            - textOff
            || roOff
            < 0
            || roSize
            > maxOffset
            - roOff
            || rwOff
            < 0
            || rwSize
            > maxOffset
            - rwOff
            || smOff
            < 0
            || smSize
            > maxOffset
            - smOff
            || textRelaOff
            < 0
            || textRelaSize
            > maxOffset
            - textRelaOff
            || roRelaSize
            > maxOffset
            - roRelaOff
            || rwRelaSize
            > maxOffset
            - rwRelaOff
            || smRelaSize
            > maxOffset
            - smRelaOff
            || symOff
            < 0
            || symSize
            > maxOffset
            - symOff
            || (symCount > 0 && strSize > maxOffset - strOff)
            || total
            < 0
            || total
            > maxOffset
            then ioReturn (Left "COFF64 object exceeds 2 GiB")
            else do
              out <- newByteArray total 0
              putCoffHeader out symOff symCount
              if hasSm then putHalf out 2 numSects else ioReturn ()
              putCoffSectionHeader out 20 ".text" codeSize textOff textRelaOff codeCount 0x60500020
              putCoffSectionHeader out 60 ".rdata" roSize roOff roRelaOff roCount (0x40000040 + alignFlag roAlign)
              putCoffSectionHeader out 100 ".data" rwSize rwOff rwRelaOff rwCount (0xc0000040 + alignFlag rwAlign)
              if hasSm
                then putCoffSectionHeader out 140 ".mlfsm$m" smSize smOff smRelaOff smCount (0x40000040 + alignFlag 8)
                else ioReturn ()
              X64F.writeCodeToByteArray out textOff code
              putFieldsWith True out roOff ro
              putFieldsWith True out rwOff rw
              if hasSm then SM.copyByteArraySlice smBytes out smOff smSize else ioReturn ()
              let relCtx = CoffFastRelocCtx out relocIds undefFinal
              if codeCount >= relocOverflowThreshold
                then putCoffReloc out textRelaOff (codeCount + 1) 0 0
                else ioReturn ()
              putX86CodeRelocsRevFast relCtx (textRelaOff + textRelaSize) 0 codeRelocs
              if roCount >= relocOverflowThreshold
                then putCoffReloc out roRelaOff (roCount + 1) 0 0
                else ioReturn ()
              putDataRelocsRevFast relCtx (roRelaOff + roRelaSize) codeCount fieldsRO
              if rwCount >= relocOverflowThreshold
                then putCoffReloc out rwRelaOff (rwCount + 1) 0 0
                else ioReturn ()
              putDataRelocsRevFast relCtx (rwRelaOff + rwRelaSize) (codeCount + roCount) fieldsRW
              if hasSm
                then do
                  if smCount >= relocOverflowThreshold
                    then putCoffReloc out smRelaOff (smCount + 1) 0 0
                    else ioReturn ()
                  putDataRelocsRevFast relCtx (smRelaOff + smRelaSize) (codeCount + roCount + rwCount) smRelocs
                else ioReturn ()
              if symCount > 0
                then do
                  putWord out strOff strSize
                  putCoffSymbolsZeroed (CoffSymCtx out strOff) symOff 4 entries
                else ioReturn ()
              ioReturn (Right out)

x86_64ObjectBytes :: X86_64Object -> IO (Either String ByteArray)
x86_64ObjectBytes obj@(X86_64Object _ _ _ _ stackMaps) = do
  encSmRes <- SM.encodeStackMapSection SM.smAbiWin64 stackMaps
  writeEncodedX86_64Object obj encSmRes

x86_64ObjectBytesWithStats :: X86_64Object -> IO (Either String (ByteArray, Int, Int))
x86_64ObjectBytesWithStats obj@(X86_64Object _ _ _ _ stackMaps) =
  SM.objectWithStats SM.smAbiWin64 stackMaps (writeEncodedX86_64Object obj)

writeEncodedX86_64Object :: X86_64Object -> Either String SM.EncodedStackMap -> IO (Either String ByteArray)
writeEncodedX86_64Object (X86_64Object defs code@(X64F.Code codeSize _ codeRelocs) roBlob@(Blob _ _ _ fieldsRO) rwBlob@(Blob _ _ _ fieldsRW) _) encSmRes =
  case encSmRes of
    Left err -> ioReturn (Left err)
    Right encSm@(SM.EncodedStackMap _ _ smRelocs smCount) -> do
      let codeCount = x86_64RelocCount 0 codeRelocs
          roCount = dataRelocationCount 0 fieldsRO
          rwCount = dataRelocationCount 0 fieldsRW
          totalSlots = codeCount + roCount + rwCount + smCount
      case partitionDefined 0 1 defs of
        DefinedLayout nlocals npublic defStrBytes revLoc revPub defMap initState -> do
          relocIds <- newIntArray (if totalSlots == 0 then 1 else totalSlots) 0
          r1 <- resolveX86CoffRelocs (CoffResolveEnv codeSize defMap relocIds) 0 initState codeRelocs
          case r1 of
            Left err -> ioReturn (Left err)
            Right st1 -> do
              let dataEnv = ResolveEnv defMap relocIds
              r2 <- resolveDataRelocs dataEnv codeCount st1 fieldsRO
              case r2 of
                Left err -> ioReturn (Left err)
                Right st2 -> do
                  r3 <- resolveDataRelocs dataEnv (codeCount + roCount) st2 fieldsRW
                  case r3 of
                    Left err -> ioReturn (Left err)
                    Right st3 -> do
                      r4 <- resolveDataRelocs dataEnv (codeCount + roCount + rwCount) st3 smRelocs
                      case r4 of
                        Left err -> ioReturn (Left err)
                        Right (ResolveState undefMap uCount _ _) -> do
                          let undefOrder = M.toAscList undefMap
                              count = nlocals + npublic + uCount
                              strSize = 4 + defStrBytes + undefStringBytes 1 undefOrder
                          if count > maxOffset / symbolEntrySize || strSize < 4 || strSize > maxOffset
                            then ioReturn (Left "COFF64 symbol or string table too large")
                            else do
                              undefFinal <- newIntArray (if uCount == 0 then 1 else uCount) 0
                              fillUndefTable undefFinal (nlocals + npublic) undefOrder
                              let entries = prependRevEntries (prependRevEntries (undefSymbolEntries undefOrder) revPub) revLoc
                              emitX86CoffFast count strSize entries codeCount code relocIds undefFinal roBlob rwBlob encSm

writeObject :: String -> Object -> IO (Either String ())
writeObject path object = do
  result <- objectBytes object
  case result of
    Left err -> ioReturn (Left err)
    Right bytes -> do
      error <- writeByteFileOrError path bytes
      ioReturn (if eqString error "" then Right () else Left error)

writeX86_64Object :: String -> X86_64Object -> IO (Either String ())
writeX86_64Object path object = do
  result <- x86_64ObjectBytes object
  case result of
    Left err -> ioReturn (Left err)
    Right bytes -> do
      error <- writeByteFileOrError path bytes
      ioReturn (if eqString error "" then Right () else Left error)

-- Structural validator for Windows x86_64 PE/COFF64 relocatable objects.
-- Phase A validates headers, section names (including `/offset` string-table
-- references), overflow sentinels (all 3 fields), and checks pairwise
-- non-overlap in a single O(R) sweep over the ordered range IntMap BEFORE
-- walking any table contents. Phase B validates all symbols (auxiliary spans,
-- long names) and all relocations (symbol index, auxiliary exclusion, AMD64
-- relocation type, and full field width `width <= rawSize - rVa`), while
-- accepting multi-section LLVM objects, auxiliary symbols, BSS, and empty files.
validateCOFF64 :: Int -> ByteArray -> IO (Either String ())
validateCOFF64 maxBytes bytes = do
  size <- lengthByteArray bytes
  if size < coffHeaderSize || size > maxBytes
    then ioReturn (Left "expected a Windows x86_64 COFF64 object")
    else do
      let half offset = do
            a <- readByteArray bytes offset
            b <- readByteArray bytes (offset + 1)
            ioReturn (a + shiftLInt b 8)
          word offset = do
            a <- readByteArray bytes offset
            b <- readByteArray bytes (offset + 1)
            c <- readByteArray bytes (offset + 2)
            d <- readByteArray bytes (offset + 3)
            ioReturn (a + shiftLInt b 8 + shiftLInt c 16 + shiftLInt d 24)
          hasNulByte pos limit =
            if pos >= limit
              then ioReturn False
              else do
                b <- readByteArray bytes pos
                if b == 0 then ioReturn True else hasNulByte (pos + 1) limit
          insertAux cur end acc =
            seq
              acc
              ( if cur >= end
                  then acc
                  else insertAux (cur + 1) end (IS.insert cur acc)
              )
          -- Parse PE/COFF section-header `/offset` decimal string-table reference.
          -- Returns Right Nothing for normal inline names, Right (Just off) for
          -- valid `/decimal` names, or Left on malformed `/...` syntax.
          parseSectionLongName p = do
            b0 <- readByteArray bytes p
            if b0 /= 47
              then ioReturn (Right Nothing)
              else
                let scan i sawDigit sawNul acc =
                      seq
                        acc
                        ( if i == 8
                            then
                              if sawDigit
                                then ioReturn (Right (Just acc))
                                else ioReturn (Left "invalid COFF64 section string offset")
                            else do
                              c <- readByteArray bytes (p + i)
                              if c == 0
                                then scan (i + 1) sawDigit True acc
                                else
                                  if sawNul || c < 48 || c > 57
                                    then ioReturn (Left "invalid COFF64 section string offset")
                                    else scan (i + 1) True False (acc * 10 + (c - 48))
                        )
                 in scan 1 False False 0
      machine <- half 0
      numSections <- half 2
      ptrSymTab <- word 8
      numSymbols <- word 12
      optHeaderSize <- half 16
      let headerEnd = coffHeaderSize + numSections * sectionHeaderSize
          addRange start end ranges =
            if start < headerEnd || end <= start || end > size
              then Left "COFF64 section or table extends past object"
              else case IM.lookup start ranges of
                Just _ -> Left "COFF64 overlapping tables or sections"
                Nothing ->
                  let next = IM.insert start end ranges
                   in seq next (Right next)
          checkNonOverlap ranges =
            let step acc start end = case acc of
                  Left err -> Left err
                  Right prevEnd ->
                    if prevEnd <= start
                      then seq end (Right end)
                      else Left "COFF64 overlapping tables or sections"
             in case IM.foldlWithKey step (Right headerEnd) ranges of
                  Left err -> Left err
                  Right _ -> Right ()
          walkSymbols strOff strSize idx auxSet =
            seq
              auxSet
              ( if idx == numSymbols
                  then ioReturn (Right auxSet)
                  else do
                    let p = ptrSymTab + idx * symbolEntrySize
                    zero <- word p
                    nameOff <- word (p + 4)
                    secNum <- half (p + 12)
                    naux <- readByteArray bytes (p + 17)
                    let validSec = secNum <= numSections || secNum == 65534 || secNum == 65535
                    if L.not validSec || idx + 1 + naux > numSymbols
                      then ioReturn (Left "invalid COFF64 symbol entry or auxiliary count")
                      else do
                        nameOk <-
                          if zero == 0
                            then
                              if nameOff >= 4 && nameOff < strSize
                                then hasNulByte (strOff + nameOff) (strOff + strSize)
                                else ioReturn False
                            else ioReturn True
                        if L.not nameOk
                          then ioReturn (Left "invalid COFF64 long symbol string offset")
                          else
                            let nextAux =
                                  if naux == 0
                                    then auxSet
                                    else insertAux (idx + 1) (idx + 1 + naux) auxSet
                             in walkSymbols strOff strSize (idx + 1 + naux) nextAux
              )
          walkRelocs auxSet rawSize base remaining =
            if remaining <= 0
              then ioReturn (Right ())
              else do
                rVa <- word base
                rSym <- word (base + 4)
                rType <- half (base + 8)
                case coffRelocTypeWidth rType of
                  Left err -> ioReturn (Left err)
                  Right width ->
                    if rSym < 0 || rSym >= numSymbols || IS.member rSym auxSet
                      then ioReturn (Left "invalid COFF64 relocation symbol index")
                      else
                        if width == 0
                          then
                            if rVa < 0 || rVa > rawSize
                              then ioReturn (Left "invalid COFF64 relocation offset")
                              else walkRelocs auxSet rawSize (base + relocEntrySize) (remaining - 1)
                          else
                            if rVa < 0 || rVa >= rawSize || width > rawSize - rVa
                              then ioReturn (Left "COFF64 relocation field extends past section")
                              else walkRelocs auxSet rawSize (base + relocEntrySize) (remaining - 1)
          walkAllRelocs auxSet tasks = case tasks of
            [] -> ioReturn (Right ())
            (rawSize, base, count) : rest -> do
              res <- walkRelocs auxSet rawSize base count
              case res of
                Left err -> ioReturn (Left err)
                Right () -> walkAllRelocs auxSet rest
          collectSections strOff strSize index ranges relocTasks =
            seq
              ranges
              ( seq
                  relocTasks
                  ( if index == numSections
                      then case checkNonOverlap ranges of
                        Left err -> ioReturn (Left err)
                        Right () -> ioReturn (Right relocTasks)
                      else do
                        let p = coffHeaderSize + index * sectionHeaderSize
                        nameRes <- parseSectionLongName p
                        nameOk <- case nameRes of
                          Left err -> ioReturn (Left err)
                          Right Nothing -> ioReturn (Right ())
                          Right (Just secOff) ->
                            if numSymbols == 0 || secOff < 4 || secOff >= strSize
                              then ioReturn (Left "COFF64 section string offset out of bounds")
                              else do
                                nulOk <- hasNulByte (strOff + secOff) (strOff + strSize)
                                ioReturn
                                  ( if nulOk
                                      then Right ()
                                      else Left "COFF64 section string not NUL-terminated"
                                  )
                        case nameOk of
                          Left err -> ioReturn (Left err)
                          Right () -> do
                            rawSize <- word (p + 16)
                            rawOff <- word (p + 20)
                            relocOff <- word (p + 24)
                            relocCount16 <- half (p + 32)
                            chars <- word (p + 36)
                            let isCode = andInt chars 0x20 /= 0
                                isInit = andInt chars 0x40 /= 0
                                isUninit = andInt chars 0x80 /= 0
                                overflow = andInt chars imageScnLnkNrelocOvfl /= 0
                            if (isCode || isInit) && isUninit
                              then ioReturn (Left "invalid COFF64 section characteristics")
                              else
                                let rawStep =
                                      if isUninit
                                        then
                                          if rawOff == 0
                                            then Right ranges
                                            else
                                              if rawSize == 0
                                                then
                                                  if rawOff >= headerEnd && rawOff <= size
                                                    then Right ranges
                                                    else Left "COFF64 section extends past object"
                                                else
                                                  if rawOff <= size && rawSize <= size - rawOff
                                                    then addRange rawOff (rawOff + rawSize) ranges
                                                    else Left "COFF64 section extends past object"
                                        else
                                          if rawSize == 0
                                            then
                                              if rawOff == 0 || (rawOff >= headerEnd && rawOff <= size)
                                                then Right ranges
                                                else Left "COFF64 section extends past object"
                                            else
                                              if rawOff <= size && rawSize <= size - rawOff
                                                then addRange rawOff (rawOff + rawSize) ranges
                                                else Left "COFF64 section extends past object"
                                 in case rawStep of
                                      Left err -> ioReturn (Left err)
                                      Right rangesAfterRaw ->
                                        if overflow
                                          then
                                            if relocCount16 /= 0xffff || relocOff < headerEnd || relocOff > size - relocEntrySize
                                              then ioReturn (Left "invalid COFF64 overflow relocation table")
                                              else do
                                                sentCount <- word relocOff
                                                sentSym <- word (relocOff + 4)
                                                sentType <- half (relocOff + 8)
                                                if sentCount <= 65535 || sentSym /= 0 || sentType /= 0 || sentCount > (size - relocOff) / relocEntrySize
                                                  then ioReturn (Left "invalid COFF64 overflow relocation sentinel")
                                                  else
                                                    if isUninit || rawSize == 0
                                                      then ioReturn (Left "COFF64 relocation table on empty or uninitialized section")
                                                      else case addRange relocOff (relocOff + sentCount * relocEntrySize) rangesAfterRaw of
                                                        Left err -> ioReturn (Left err)
                                                        Right rangesAfterRel ->
                                                          collectSections
                                                            strOff
                                                            strSize
                                                            (index + 1)
                                                            rangesAfterRel
                                                            ((rawSize, relocOff + relocEntrySize, sentCount - 1) : relocTasks)
                                          else
                                            if relocCount16 == 0
                                              then
                                                if relocOff /= 0
                                                  then ioReturn (Left "invalid COFF64 empty relocation pointer")
                                                  else collectSections strOff strSize (index + 1) rangesAfterRaw relocTasks
                                              else
                                                if relocOff < headerEnd || relocCount16 > (size - relocOff) / relocEntrySize
                                                  then ioReturn (Left "COFF64 relocation table extends past object")
                                                  else
                                                    if isUninit || rawSize == 0
                                                      then ioReturn (Left "COFF64 relocation table on empty or uninitialized section")
                                                      else case addRange relocOff (relocOff + relocCount16 * relocEntrySize) rangesAfterRaw of
                                                        Left err -> ioReturn (Left err)
                                                        Right rangesAfterRel ->
                                                          collectSections
                                                            strOff
                                                            strSize
                                                            (index + 1)
                                                            rangesAfterRel
                                                            ((rawSize, relocOff, relocCount16) : relocTasks)
                  )
              )
          checkAll =
            if numSymbols == 0
              then
                if ptrSymTab /= 0
                  then ioReturn (Left "invalid COFF64 empty symbol table pointer")
                  else do
                    collected <- collectSections 0 0 0 IM.empty []
                    case collected of
                      Left err -> ioReturn (Left err)
                      Right tasks -> walkAllRelocs IS.empty tasks
              else
                if ptrSymTab < headerEnd || ptrSymTab > size || numSymbols > (size - ptrSymTab) / symbolEntrySize
                  then ioReturn (Left "COFF64 symbol table extends past object")
                  else do
                    let strOff = ptrSymTab + numSymbols * symbolEntrySize
                    if strOff > size - 4
                      then ioReturn (Left "COFF64 string table truncated")
                      else do
                        strSize <- word strOff
                        if strSize < 4 || strSize > size - strOff
                          then ioReturn (Left "invalid COFF64 string table size")
                          else case addRange ptrSymTab (strOff + strSize) IM.empty of
                            Left err -> ioReturn (Left err)
                            Right symRanges -> do
                              collected <- collectSections strOff strSize 0 symRanges []
                              case collected of
                                Left err -> ioReturn (Left err)
                                Right tasks -> do
                                  symRes <- walkSymbols strOff strSize 0 IS.empty
                                  case symRes of
                                    Left err -> ioReturn (Left err)
                                    Right auxSet -> walkAllRelocs auxSet tasks
      if machine
        == imageFileMachineAmd64
        && numSections
        > 0
        && numSections
        <= 65279
        && optHeaderSize
        == 0
        && headerEnd
        <= size
        then checkAll
        else ioReturn (Left "expected a Windows x86_64 COFF64 object")
