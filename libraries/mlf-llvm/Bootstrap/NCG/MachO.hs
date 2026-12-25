-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.MachO
  ( module Bootstrap.NCG.Binary,
    Object (..),
    emptyObject,
    addFunction,
    addPositioned,
    addStatic,
    Symbols (..),
    symbols,
    objectBytes,
    writeObject,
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

-- One object holds three sections: __TEXT,__text, __DATA,__const and
-- __DATA,__data. Offsets within each section are independent of the
-- order in which callers add functions and static data to the unit.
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
addStatic item (Object table code constants globals) =
  case placeStatic Nothing item table constants globals of
    Left err -> Left err
    Right (next, nextRO, nextRW) -> Right (Object next code nextRO nextRW)

-- Resolve references after the last definition. This includes forward
-- references from text to data, mutually recursive functions and imported
-- symbols. A symbol occupies exactly one of the three LC_DYSYMTAB groups.
references :: Map String Symbol -> Fixups -> Either String (Map String Symbol)
references table refs = case refs of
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

data Symbols = Symbols !Int !Int !Int !Int [(String, Symbol)] !(Map String Int)

symbols :: Map String Symbol -> Fixups -> DataFixups -> DataFixups -> Either String Symbols
symbols defs code constants globals = do
  t1 <- references defs code
  t2 <- dataReferences t1 constants
  table <- dataReferences t2 globals
  let ordered = M.toAscList table
      count = M.size table
      size = L.foldlStrict (\n entry -> n + 2 + stringUtf8Length (L.fst entry)) 1 ordered
   in case groupSymbols ordered of
        SymbolGroups nlocals npublic entries ->
          let names = M.fromDistinctAscList (assignSymbolNumbers 0 nlocals (nlocals + npublic) ordered)
           in if count > 16777216 || size > maxOffset
                then Left "Mach-O symbol table too large"
                else Right (Symbols nlocals npublic count (alignTo size 8) entries names)

-- The four load commands occupy 440 bytes after mach_header_64. Leave
-- eight bytes of padding so each 16-byte aligned symbol also has an
-- aligned file offset. Unused fields and padding remain zero.
fileOffset :: Int
fileOffset = 480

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
  putWords
    out
    (p + 32)
    [ address,
      0,
      size,
      0,
      fileOffset + address,
      countTrailingZerosInt alignment,
      if count == 0 then 0 else reloc,
      count,
      flags,
      0,
      0,
      0
    ]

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
relocationCount count refs =
  seq
    count
    ( case refs of
        NoFixups -> count
        Fixup _ _ kind rest -> case kind of
          PagePair _ -> relocationCount (count + 2) rest
          _ -> relocationCount (count + 1) rest
    )

-- The high byte is r_type:4, r_extern:1, r_length:2, r_pcrel:1.
-- All relocations use a symbol index, including references to local
-- definitions (both Local and Exported), so the linker can move
-- individual atoms independently.
data MachRelocCtx = MachRelocCtx !ByteArray !IntArray !IntArray !Int

putRelocsFast :: MachRelocCtx -> Int -> Int -> Fixups -> IO ()
putRelocsFast ctx@(MachRelocCtx out relocIds undefFinal defined) p idx refs = case refs of
  NoFixups -> ioReturn ()
  Fixup offset _ kind rest -> do
    raw <- readIntArray relocIds idx
    symbol <- if raw >= 0 then ioReturn raw else readIntArray undefFinal (0 - 1 - raw)
    let local = symbol < defined
        record pos address flags = do
          putWord out pos address
          putWord out (pos + 4) (flags + symbol)
    case kind of
      PagePair reg -> do
        record p (offset + 4) (if local then 0x4c000000 else 0x6c000000)
        record (p + 8) offset (if local then 0x3d000000 else 0x5d000000)
        if local
          then putWord out (fileOffset + offset + 4) (0x91000000 + 33 * reg)
          else ioReturn ()
        putRelocsFast ctx (p + 16) (idx + 1) rest
      Call26 -> do
        record p offset 0x2d000000
        putRelocsFast ctx (p + 8) (idx + 1) rest
      Jump26 -> do
        record p offset 0x2d000000
        putRelocsFast ctx (p + 8) (idx + 1) rest
      Absolute64 -> do
        record p offset 0x0e000000
        putRelocsFast ctx (p + 8) (idx + 1) rest

putDataRelocsFast :: MachRelocCtx -> Int -> Int -> DataFixups -> IO ()
putDataRelocsFast ctx@(MachRelocCtx out relocIds undefFinal _) p idx refs = case refs of
  NoDataFixups -> ioReturn ()
  DataFixup offset _ _ rest -> do
    raw <- readIntArray relocIds idx
    symbol <- if raw >= 0 then ioReturn raw else readIntArray undefFinal (0 - 1 - raw)
    putWord out p offset
    putWord out (p + 4) (0x0e000000 + symbol)
    putDataRelocsFast ctx (p + 8) (idx + 1) rest

resolveMachORelocs :: ResolveEnv -> Int -> ResolveState -> Fixups -> IO (Either String ResolveState)
resolveMachORelocs env@(ResolveEnv defMap relocIds) idx state@(ResolveState undefMap uCount lastName lastPacked) refs =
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
                  resolveMachORelocs env (idx + 1) state rest
                else ioReturn (Left ("branch to data " ++ name))
            else case M.lookup compareString name defMap of
              Just packed ->
                if checkSec packed
                  then do
                    writeIntArray relocIds idx (unsignedShiftRInt packed 2)
                    let nextState = ResolveState undefMap uCount name packed
                    seq nextState (resolveMachORelocs env (idx + 1) nextState rest)
                  else ioReturn (Left ("branch to data " ++ name))
              Nothing -> case M.lookup compareString name undefMap of
                Just rawUid -> do
                  let code = 0 - 1 - rawUid
                  writeIntArray relocIds idx code
                  let nextState = seq code (ResolveState undefMap uCount name code)
                  seq nextState (resolveMachORelocs env (idx + 1) nextState rest)
                Nothing ->
                  if validName name
                    then do
                      let code = 0 - 1 - uCount
                          nextUndef = M.insert compareString name uCount undefMap
                          nextCount = uCount + 1
                          nextState = seq nextUndef (seq nextCount (seq code (ResolveState nextUndef nextCount name code)))
                      writeIntArray relocIds idx code
                      seq nextState (resolveMachORelocs env (idx + 1) nextState rest)
                    else ioReturn (Left "invalid relocation target name")

fixupNodeCount :: Int -> Fixups -> Int
fixupNodeCount count refs =
  seq
    count
    ( case refs of
        NoFixups -> count
        Fixup _ _ _ rest -> fixupNodeCount (count + 1) rest
    )

objectBytes :: Object -> IO (Either String ByteArray)
objectBytes (Object defs (Code codeSize words branches) (Blob roSize roAlign ro fieldsRO) (Blob rwSize rwAlign rw fieldsRW)) = do
  let textNodes = fixupNodeCount 0 branches
      textCount = relocationCount 0 branches
      roCount = dataRelocationCount 0 fieldsRO
      rwCount = dataRelocationCount 0 fieldsRW
      totalSlots = textNodes + roCount + rwCount
  case partitionDefined 0 2 defs of
    DefinedLayout local public defStrBytes revLoc revPub defMap initState -> do
      relocIds <- newIntArray (if totalSlots == 0 then 1 else totalSlots) 0
      let env = ResolveEnv defMap relocIds
      r1 <- resolveMachORelocs env 0 initState branches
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
                Right (ResolveState undefMap uCount _ _) -> do
                  let undefOrder = M.toAscList undefMap
                      count = local + public + uCount
                      rawStrSize = 1 + defStrBytes + undefStringBytes 2 undefOrder
                  if count > 16777216 || rawStrSize > maxOffset
                    then ioReturn (Left "Mach-O symbol table too large")
                    else do
                      let strings = alignTo rawStrSize 8
                          roAddress = alignTo codeSize roAlign
                          rwAddress = alignTo (roAddress + roSize) rwAlign
                          size = rwAddress + rwSize
                          textReloc = alignTo (fileOffset + size) 8
                          roReloc = textReloc + textCount * 8
                          rwReloc = roReloc + roCount * 8
                          symoff = rwReloc + rwCount * 8
                          stroff = symoff + count * 16
                          total = stroff + strings
                      if total > maxOffset
                        then ioReturn (Left "Mach-O object exceeds 2 GiB")
                        else do
                          undefFinal <- newIntArray (if uCount == 0 then 1 else uCount) 0
                          fillUndefTable undefFinal (local + public) undefOrder
                          let entries = prependRevEntries (prependRevEntries (undefSymbolEntries undefOrder) revPub) revLoc
                              table = Symbols local public count strings entries M.empty
                          out <- newByteArray total 0
                          putHeader out size symoff stroff table
                          putSection out 104 "__TEXT" "__text" 0 codeSize 4 textReloc textCount 0x80000400
                          putSection out 184 "__DATA" "__const" roAddress roSize roAlign roReloc roCount 0
                          putSection out 264 "__DATA" "__data" rwAddress rwSize rwAlign rwReloc rwCount 0
                          putCode out (fileOffset + codeSize) words
                          putFields out (fileOffset + roAddress) ro
                          putFields out (fileOffset + rwAddress) rw
                          putSymbols out roAddress rwAddress symoff stroff 1 entries
                          let relCtx = MachRelocCtx out relocIds undefFinal (local + public)
                          putRelocsFast relCtx textReloc 0 branches
                          putDataRelocsFast relCtx roReloc textNodes fieldsRO
                          putDataRelocsFast relCtx rwReloc (textNodes + roCount) fieldsRW
                          ioReturn (Right out)

writeObject :: String -> Object -> IO (Either String ())
writeObject path object = do
  result <- objectBytes object
  case result of
    Left err -> ioReturn (Left err)
    Right bytes -> do
      error <- writeByteFileOrError path bytes
      ioReturn (if eqString error "" then Right () else Left error)
