-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.NCG.MachO where

import qualified Bootstrap.Map as M
import Bootstrap.NCG.Arm64.Fixup
import Bootstrap.NCG.Arm64.Physical
import Bootstrap.NCG.Object
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- One object holds three sections: __TEXT,__text, __DATA,__const and
-- __DATA,__data. Offsets within each section are independent of the
-- order in which callers add functions and static data to the unit.
data Symbol = Defined Visibility !Int !Int | Undefined

-- The accumulation node owns its fields directly. A list of pairs
-- would retain two heap objects per field until the final copy.
data Chunks = EmptyChunks | Chunk !Int !Datum !Chunks

data Blob = Blob !Int !Int !Chunks !Fixups

data Object = Object !(Map String Symbol) !Code !Blob !Blob

emptyObject :: Object
emptyObject = Object M.empty emptyCode (Blob 0 8 EmptyChunks NoFixups) (Blob 0 8 EmptyChunks NoFixups)

maxOffset :: Int
maxOffset = 2147483647

alignTo :: Int -> Int -> Int
alignTo n boundary = andInt (n + boundary - 1) (0 - boundary)

validName :: String -> Bool
validName name =
  let end = stringLength name
      scan i = if i == end then True else stringCodeAt name i /= 0 && scan (i + 1)
   in end > 0 && scan 0

define :: String -> Symbol -> Map String Symbol -> Either String (Map String Symbol)
define name symbol table =
  let next = M.insert compareString name symbol table
   in if M.size next == M.size table then Left ("duplicate object definition " ++ name)
      else if validName name then Right next
      else Left "invalid object symbol name"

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

byteValue :: Int -> Bool
byteValue n = n >= 0 && n <= 255

fieldBytes :: Datum -> Int
fieldBytes datum = case datum of
  Byte n -> if byteValue n then 1 else 0 - 1
  Word32 n -> if n >= (0 - 2147483648) && n <= 4294967295 then 4 else 0 - 1
  Word64 _ -> 8
  Bytes xs -> if L.all byteValue xs then L.length xs else 0 - 1
  UTF8 name term -> stringUtf8Length name + (if term then 1 else 0)
  Zeros n -> n
  Pointer _ _ -> 8

fields :: Int -> Int -> Chunks -> Fixups -> [Datum] -> Either String Blob
fields pos alignment chunks refs remaining = case remaining of
  [] -> Right (Blob pos alignment chunks refs)
  item : rest ->
    let n = fieldBytes item
        next rs =
          let updated = Chunk pos item chunks
           in seq updated (seq rs (fields (pos + n) alignment updated rs rest))
     in if n < 0 || n > maxOffset - pos then Left "invalid or oversized static data field"
        else case item of
          Pointer name _ ->
            if remInt pos 8 /= 0 then Left "misaligned static pointer"
            else next (Fixup pos name Absolute64 refs)
          _ -> next refs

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
                    if total == offset then Left ("empty static definition " ++ name)
                    else if index == 2 then Right (Object next code blob globals)
                    else Right (Object next code constants blob)
   in if alignment < 1 || alignment > 16 || andInt alignment (alignment - 1) /= 0
        then Left ("invalid static alignment for " ++ name)
        else case section of
          ReadOnly -> place 2 constants
          Writable -> place 3 globals

-- Resolve references after the last definition. This includes forward
-- references from text to data, mutually recursive functions and imported
-- symbols. A symbol occupies exactly one of the three LC_DYSYMTAB groups.
references :: Map String Symbol -> Fixups -> Either String (Map String Symbol)
references table refs = case refs of
  NoFixups -> Right table
  Fixup _ name kind rest -> case M.lookup compareString name table of
    Nothing ->
      if validName name then references (M.insert compareString name Undefined table) rest
      else Left "invalid relocation target name"
    Just (Defined _ section _) -> case kind of
      Branch26 -> if section /= 1 then Left ("branch to data " ++ name) else references table rest
      _ -> references table rest
    Just Undefined -> references table rest

data Symbols = Symbols !Int !Int !Int !Int [(String, Symbol)] !(Map String Int)

symbols :: Map String Symbol -> Fixups -> Fixups -> Fixups -> Either String Symbols
symbols defs code constants globals = do
  t1 <- references defs code
  t2 <- references t1 constants
  table <- references t2 globals
  let local entry = case L.snd entry of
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
      size = L.foldlStrict (\n entry -> n + 2 + stringUtf8Length (L.fst entry)) 1 ordered
      names = M.fromDistinctAscList (symbolNumbers 0 nlocals (nlocals + npublic) ordered)
   in if count > 16777216 || size > maxOffset then Left "Mach-O symbol table too large"
      else Right (Symbols nlocals npublic count (alignTo size 8) entries names)

-- The symbol map already has a total key order. Assign one increasing
-- counter per Mach-O group while preserving that order, so its index
-- can be built linearly without repeated long symbol comparisons.
symbolNumbers :: Int -> Int -> Int -> [(String, Symbol)] -> [(String, Int)]
symbolNumbers local public imported entries = case entries of
  [] -> []
  (name, symbol) : rest -> case symbol of
    Defined Local _ _ -> (name, local) : symbolNumbers (local + 1) public imported rest
    Defined Exported _ _ -> (name, public) : symbolNumbers local (public + 1) imported rest
    Undefined -> (name, imported) : symbolNumbers local public (imported + 1) rest

-- The four load commands occupy 440 bytes after mach_header_64. Leave
-- eight bytes of padding so each 16-byte aligned symbol also has an
-- aligned file offset. Unused fields and padding remain zero.
fileOffset :: Int
fileOffset = 480

-- Keep adjacent primitive writes and their return in one IO action. On
-- the native host this avoids allocating an action per partial word.
putWord :: ByteArray -> Int -> Int -> IO ()
putWord out p value = do
  writeByteArray out p (andInt value 255)
  writeByteArray out (p + 1) (andInt (unsignedShiftRInt value 8) 255)
  writeByteArray out (p + 2) (andInt (unsignedShiftRInt value 16) 255)
  writeByteArray out (p + 3) (andInt (unsignedShiftRInt value 24) 255)
  ioReturn ()

putWide :: ByteArray -> Int -> Int -> IO ()
putWide out p value = do
  putWord out p value
  putWord out (p + 4) (unsignedShiftRInt value 32)

putWords :: ByteArray -> Int -> [Int] -> IO ()
putWords out p values = case values of
  [] -> ioReturn ()
  x : rest -> do
    putWord out p x
    putWords out (p + 4) rest

putText :: ByteArray -> Int -> String -> IO ()
putText out p value = do
  input <- byteArrayFromString value
  n <- lengthByteArray input
  copyText input out p n 0

copyText :: ByteArray -> ByteArray -> Int -> Int -> Int -> IO ()
copyText input out p n i =
  if i == n then ioReturn ()
  else if n - i >= 4 then do
    a <- readByteArray input i
    writeByteArray out (p + i) a
    b <- readByteArray input (i + 1)
    writeByteArray out (p + i + 1) b
    c <- readByteArray input (i + 2)
    writeByteArray out (p + i + 2) c
    d <- readByteArray input (i + 3)
    writeByteArray out (p + i + 3) d
    copyText input out p n (i + 4)
  else do
    x <- readByteArray input i
    writeByteArray out (p + i) x
    copyText input out p n (i + 1)

putBytesAt :: ByteArray -> Int -> [Int] -> IO ()
putBytesAt out p xs = case xs of
  [] -> ioReturn ()
  x : rest -> do
    writeByteArray out p x
    putBytesAt out (p + 1) rest

putFields :: ByteArray -> Int -> Chunks -> IO ()
putFields out base chunks = case chunks of
  EmptyChunks -> ioReturn ()
  Chunk offset datum rest -> do
    let p = base + offset
    case datum of
      Byte n -> writeByteArray out p n
      Word32 n -> putWord out p n
      Word64 n -> putWide out p n
      Pointer _ addend -> putWide out p addend
      Bytes xs -> putBytesAt out p xs
      UTF8 s _ -> putText out p s
      Zeros _ -> ioReturn ()
    putFields out base rest

putCode :: ByteArray -> Int -> CodeWords -> IO ()
putCode out end words = case words of
  CodeEnd -> ioReturn ()
  CodeWord word rest -> do
    putWord out (end - 4) word
    putCode out (end - 4) rest
  CodePair hi lo rest -> do
    -- Expose all eight effects in the continuation. Two calls to
    -- putWord here build separate IO actions for each instruction.
    writeByteArray out (end - 4) (andInt hi 255)
    writeByteArray out (end - 3) (andInt (unsignedShiftRInt hi 8) 255)
    writeByteArray out (end - 2) (andInt (unsignedShiftRInt hi 16) 255)
    writeByteArray out (end - 1) (andInt (unsignedShiftRInt hi 24) 255)
    writeByteArray out (end - 8) (andInt lo 255)
    writeByteArray out (end - 7) (andInt (unsignedShiftRInt lo 8) 255)
    writeByteArray out (end - 6) (andInt (unsignedShiftRInt lo 16) 255)
    writeByteArray out (end - 5) (andInt (unsignedShiftRInt lo 24) 255)
    putCode out (end - 8) rest

putSection :: ByteArray -> Int -> String -> String -> Int -> Int -> Int -> Int -> Int -> Int -> IO ()
putSection out p segment name address size alignment reloc count flags = do
  putText out p name
  putText out (p + 16) segment
  putWords out (p + 32) [address, 0, size, 0, fileOffset + address, countTrailingZerosInt alignment,
                         if count == 0 then 0 else reloc, count, flags, 0, 0, 0]

putHeader :: ByteArray -> Int -> Int -> Int -> Symbols -> IO ()
putHeader out size symoff stroff (Symbols local public total strings _ _) = do
  putWords out 0 [0xfeedfacf, 0x0100000c, 0, 1, 4, 440, 0x2000, 0]
  putWords out 32 [0x19, 312, 0, 0, 0, 0, 0, 0, size, 0, fileOffset, 0, size, 0, 7, 7, 3, 0]
  putWords out 344 [0x32, 24, 1, 0x000b0000, 0, 0]
  putWords out 368 [2, 24, symoff, total, stroff, strings]
  putWords out 392 [11, 80, 0, local, local, public, local + public, total - local - public]

putSymbols :: ByteArray -> Int -> Int -> Int -> Int -> Int -> [(String, Symbol)] -> IO ()
putSymbols out constants globals symoff stroff cursor entries = case entries of
  [] -> ioReturn ()
  (name, symbol) : rest -> do
    putWord out symoff cursor
    case symbol of
      Undefined -> writeByteArray out (symoff + 4) 1
      Defined visibility section offset -> do
        let kind = case visibility of
              Local -> 14
              Exported -> 15
            base = if section == 1 then 0 else if section == 2 then constants else globals
        writeByteArray out (symoff + 4) kind
        writeByteArray out (symoff + 5) section
        putWide out (symoff + 8) (base + offset)
    writeByteArray out (stroff + cursor) 95
    putText out (stroff + cursor + 1) name
    putSymbols out constants globals (symoff + 16) stroff (cursor + 2 + stringUtf8Length name) rest

-- A page pair occupies one fixup but two Mach-O relocation entries.
relocationCount :: Int -> Fixups -> Int
relocationCount count refs = seq count (case refs of
  NoFixups -> count
  Fixup _ _ kind rest -> case kind of
    PagePair _ -> relocationCount (count + 2) rest
    _ -> relocationCount (count + 1) rest)

-- The high byte is r_type:4, r_extern:1, r_length:2, r_pcrel:1.
-- All relocations use a symbol index, including references to local
-- definitions, so the linker can move individual atoms independently.
putRelocs :: ByteArray -> Map String Int -> Int -> Int -> Fixups -> IO ()
putRelocs out names defined p refs = case refs of
  NoFixups -> ioReturn ()
  Fixup offset name kind rest -> do
    let symbol = M.get compareString name names
        local = symbol < defined
        record pos address flags = do
          putWord out pos address
          putWord out (pos + 4) (flags + symbol)
    case kind of
      PagePair reg -> do
        -- Entries descend by address. Emit PAGEOFF12 before PAGE21.
        record p (offset + 4) (if local then 0x4c000000 else 0x6c000000)
        record (p + 8) offset (if local then 0x3d000000 else 0x5d000000)
        if local then putWord out (fileOffset + offset + 4) (0x91000000 + 33 * reg)
          else ioReturn ()
        putRelocs out names defined (p + 16) rest
      Branch26 -> do
        record p offset 0x2d000000
        putRelocs out names defined (p + 8) rest
      Absolute64 -> do
        record p offset 0x0e000000
        putRelocs out names defined (p + 8) rest

objectBytes :: Object -> IO (Either String ByteArray)
objectBytes (Object defs (Code codeSize words branches) (Blob roSize roAlign ro fieldsRO) (Blob rwSize rwAlign rw fieldsRW)) =
  case symbols defs branches fieldsRO fieldsRW of
    Left err -> ioReturn (Left err)
    Right table -> case table of
      Symbols local public count strings entries names ->
        let roAddress = alignTo codeSize roAlign
            rwAddress = alignTo (roAddress + roSize) rwAlign
            size = rwAddress + rwSize
            textCount = relocationCount 0 branches
            roCount = relocationCount 0 fieldsRO
            rwCount = relocationCount 0 fieldsRW
            textReloc = alignTo (fileOffset + size) 8
            roReloc = textReloc + textCount * 8
            rwReloc = roReloc + roCount * 8
            symoff = rwReloc + rwCount * 8
            stroff = symoff + count * 16
            total = stroff + strings
         in if total > maxOffset then ioReturn (Left "Mach-O object exceeds 2 GiB")
            else do
              out <- newByteArray total 0
              putHeader out size symoff stroff table
              putSection out 104 "__TEXT" "__text" 0 codeSize 4 textReloc textCount 0x80000400
              putSection out 184 "__DATA" "__const" roAddress roSize roAlign roReloc roCount 0
              putSection out 264 "__DATA" "__data" rwAddress rwSize rwAlign rwReloc rwCount 0
              putCode out (fileOffset + codeSize) words
              putFields out (fileOffset + roAddress) ro
              putFields out (fileOffset + rwAddress) rw
              putSymbols out roAddress rwAddress symoff stroff 1 entries
              putRelocs out names (local + public) textReloc branches
              putRelocs out names (local + public) roReloc fieldsRO
              putRelocs out names (local + public) rwReloc fieldsRW
              ioReturn (Right out)

writeObject :: String -> Object -> IO (Either String ())
writeObject path object = do
  result <- objectBytes object
  case result of
    Left err -> ioReturn (Left err)
    Right bytes -> do
      error <- writeByteFileOrError path bytes
      ioReturn (if eqString error "" then Right () else Left error)
