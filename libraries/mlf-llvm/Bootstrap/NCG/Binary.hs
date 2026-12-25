-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Binary where

import qualified Bootstrap.Map as M
import Bootstrap.NCG.Object
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Format-independent object accumulation and little-endian byte writers
-- shared by MachO, ELF and COFF emitters. Kept independent of ISA modules.
data Symbol = Defined Visibility !Int !Int | Undefined

-- The accumulation node owns its fields directly. A list of pairs
-- would retain two heap objects per field until the final copy.
data Chunks = EmptyChunks | Chunk !Int !Datum !Chunks

-- Data relocations store the signed addend explicitly so Mach-O/COFF
-- (inline addends) and ELF64 Elf64_Rela (RELA addends with zeroed section
-- bytes) share the same static blob representation.
data DataFixups = NoDataFixups | DataFixup !Int !String !Int !DataFixups

data Blob = Blob !Int !Int !Chunks !DataFixups

emptyBlob :: Blob
emptyBlob = Blob 0 8 EmptyChunks NoDataFixups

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
   in if M.size next == M.size table
        then Left ("duplicate object definition " ++ name)
        else
          if validName name
            then Right next
            else Left "invalid object symbol name"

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

fields :: Int -> Int -> Chunks -> DataFixups -> [Datum] -> Either String Blob
fields pos alignment chunks refs remaining = case remaining of
  [] -> Right (Blob pos alignment chunks refs)
  item : rest ->
    let n = fieldBytes item
        next rs =
          let updated = Chunk pos item chunks
           in seq updated (seq rs (fields (pos + n) alignment updated rs rest))
     in if n < 0 || n > maxOffset - pos
          then Left "invalid or oversized static data field"
          else case item of
            Pointer name addend ->
              if remInt pos 8 /= 0
                then Left "misaligned static pointer"
                else next (DataFixup pos name addend refs)
            _ -> next refs

dataReferences :: Map String Symbol -> DataFixups -> Either String (Map String Symbol)
dataReferences table refs =
  seq
    table
    ( case refs of
        NoDataFixups -> Right table
        DataFixup _ name _ rest -> case M.lookup compareString name table of
          Nothing ->
            if validName name
              then dataReferences (M.insert compareString name Undefined table) rest
              else Left "invalid relocation target name"
          Just _ -> dataReferences table rest
    )

dataRelocationCount :: Int -> DataFixups -> Int
dataRelocationCount count refs =
  seq
    count
    ( case refs of
        NoDataFixups -> count
        DataFixup _ _ _ rest -> dataRelocationCount (count + 1) rest
    )

-- Place one static data definition into section 2 (ReadOnly) or section 3
-- (Writable), enforcing alignment, non-empty payload, and unique symbol
-- definition. When `overflowPrefix` is Just p (COFF64), checks offset bounds
-- before `define` with exact prefix p; when Nothing (ELF/Mach-O), runs
-- `define` first and lets `fields` report section overflow.
placeStatic :: Maybe String -> Static -> Map String Symbol -> Blob -> Blob -> Either String (Map String Symbol, Blob, Blob)
placeStatic overflowPrefix (Static name visibility section alignment payload) table constants globals =
  let place index (Blob size boundary chunks refs) =
        let offset = alignTo size alignment
            newBoundary = if boundary < alignment then alignment else boundary
            finish = case define name (Defined visibility index offset) table of
              Left err -> Left err
              Right next -> case fields offset newBoundary chunks refs payload of
                Left err -> Left ("static " ++ name ++ " " ++ err)
                Right blob -> case blob of
                  Blob total _ _ _ ->
                    if total == offset
                      then Left ("empty static definition " ++ name)
                      else
                        if index == 2
                          then Right (next, blob, globals)
                          else Right (next, constants, blob)
         in case overflowPrefix of
              Just prefix ->
                if offset < 0 || offset > maxOffset
                  then Left (prefix ++ name)
                  else finish
              Nothing -> finish
   in if alignment < 1 || alignment > 16 || andInt alignment (alignment - 1) /= 0
        then Left ("invalid static alignment for " ++ name)
        else case section of
          ReadOnly -> place 2 constants
          Writable -> place 3 globals

data SymbolGroups = SymbolGroups !Int !Int [(String, Symbol)]

-- Partition sorted symbol entries into Local ++ Exported ++ Undefined in one
-- strict tail-recursive pass (O(1) stack, avoiding non-tail L.filter/L.append).
groupSymbols :: [(String, Symbol)] -> SymbolGroups
groupSymbols = go 0 0 [] [] []
  where
    appendRev acc xs = L.foldlStrict (\ys y -> y : ys) acc xs
    go nloc npub revLoc revPub revImp entries =
      seq
        nloc
        ( seq
            npub
            ( seq
                revLoc
                ( seq
                    revPub
                    ( seq
                        revImp
                        ( case entries of
                            [] ->
                              let imp = L.reverse revImp
                                  pubImp = appendRev imp revPub
                                  allEntries = appendRev pubImp revLoc
                               in seq imp (seq pubImp (seq allEntries (SymbolGroups nloc npub allEntries)))
                            entry@(_, sym) : rest -> case sym of
                              Defined Local _ _ -> go (nloc + 1) npub (entry : revLoc) revPub revImp rest
                              Defined Exported _ _ -> go nloc (npub + 1) revLoc (entry : revPub) revImp rest
                              Undefined -> go nloc npub revLoc revPub (entry : revImp) rest
                        )
                    )
                )
            )
        )

-- Assign monotonically increasing symbol indices per (Local, Exported, Undefined)
-- group while preserving the ascending key order of `entries` so the caller can
-- build a Map via M.fromDistinctAscList. Strictly tail-recursive for O(1) stack.
assignSymbolNumbers :: Int -> Int -> Int -> [(String, Symbol)] -> [(String, Int)]
assignSymbolNumbers initLocal initPublic initImported = go initLocal initPublic initImported []
  where
    go local public imported acc entries =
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
                          Defined Local _ _ -> go (local + 1) public imported ((name, local) : acc) rest
                          Defined Exported _ _ -> go local (public + 1) imported ((name, public) : acc) rest
                          Undefined -> go local public (imported + 1) ((name, imported) : acc) rest
                    )
                )
            )
        )

-- Single-pass partition of defined symbols (splitting out any pre-seeded
-- Undefined entries into the initial ResolveState without counting them in
-- defStrBytes) and distinct-ascending Map String Int encoding ((symIdx << 2) | section).
-- Allows ELF/COFF/Mach-O writers to resolve all relocations in ONE lookup pass
-- into an IntArray instead of building a second full symbol Map and doing two
-- Map String lookups per relocation.
data ResolveEnv = ResolveEnv !(Map String Int) !IntArray

data ResolveState = ResolveState !(Map String Int) !Int !String !Int

emptyResolveState :: ResolveState
emptyResolveState = ResolveState M.empty 0 "" 0

data DefinedLayout
  = DefinedLayout !Int !Int !Int [(String, Symbol)] [(String, Symbol)] !(Map String Int) !ResolveState

data DefPartAcc = DefPartAcc !Int !Int !Int !Int [(String, Symbol)] [(String, Symbol)] [(String, Int)]

-- strMode: 0 = ELF (1 + len), 1 = COFF (if len > 8 then 1 + len else 0), 2 = MachO (2 + len)
partitionDefined :: Int -> Int -> Map String Symbol -> DefinedLayout
partitionDefined baseIdx strMode defs =
  let ordered = M.toAscList defs
      part (DefPartAcc nloc npub nundef strBytes revLoc revPub revUndef) entries =
        seq
          nloc
          ( seq
              npub
              ( seq
                  nundef
                  ( seq
                      strBytes
                      ( seq
                          revLoc
                          ( seq
                              revPub
                              ( seq
                                  revUndef
                                  ( case entries of
                                      [] -> DefPartAcc nloc npub nundef strBytes revLoc revPub revUndef
                                      entry@(name, sym) : rest -> case sym of
                                        Undefined ->
                                          part (DefPartAcc nloc npub (nundef + 1) strBytes revLoc revPub ((name, nundef) : revUndef)) rest
                                        Defined vis _ _ ->
                                          let len = stringUtf8Length name
                                              delta =
                                                if strMode == 0
                                                  then 1 + len
                                                  else
                                                    if strMode == 1
                                                      then if len > 8 then 1 + len else 0
                                                      else 2 + len
                                              nextStr = strBytes + delta
                                           in seq
                                                nextStr
                                                ( case vis of
                                                    Local ->
                                                      part (DefPartAcc (nloc + 1) npub nundef nextStr (entry : revLoc) revPub revUndef) rest
                                                    Exported ->
                                                      part (DefPartAcc nloc (npub + 1) nundef nextStr revLoc (entry : revPub) revUndef) rest
                                                )
                                  )
                              )
                          )
                      )
                  )
              )
          )
      buildIndex locIdx pubIdx acc entries =
        seq
          locIdx
          ( seq
              pubIdx
              ( seq
                  acc
                  ( case entries of
                      [] -> L.reverse acc
                      (name, sym) : rest -> case sym of
                        Defined Local sec _ ->
                          let packed = orInt (shiftLInt locIdx 2) sec
                           in seq packed (buildIndex (locIdx + 1) pubIdx ((name, packed) : acc) rest)
                        Defined Exported sec _ ->
                          let packed = orInt (shiftLInt pubIdx 2) sec
                           in seq packed (buildIndex locIdx (pubIdx + 1) ((name, packed) : acc) rest)
                        Undefined -> buildIndex locIdx pubIdx acc rest
                  )
              )
          )
   in case part (DefPartAcc 0 0 0 0 [] [] []) ordered of
        DefPartAcc nloc npub nundef strBytes revLoc revPub revUndef ->
          let defMap = M.fromDistinctAscList (buildIndex baseIdx (baseIdx + nloc) [] ordered)
              initUndef = if nundef == 0 then M.empty else M.fromDistinctAscList (L.reverse revUndef)
              initState = seq initUndef (ResolveState initUndef nundef "" 0)
           in seq defMap (seq initState (DefinedLayout nloc npub strBytes revLoc revPub defMap initState))

-- Append reversed lists onto tail strictly in O(1) stack.
prependRevEntries :: [(String, Symbol)] -> [(String, Symbol)] -> [(String, Symbol)]
prependRevEntries acc revXs = L.foldlStrict (\ys y -> y : ys) acc revXs

-- Map ascending undefined (name, rawUid) pairs into final symbol indices and
-- accumulate their string-table contribution in one 3-argument DirectIO walk.
fillUndefTable :: IntArray -> Int -> [(String, Int)] -> IO ()
fillUndefTable table symIdx entries = case entries of
  [] -> ioReturn ()
  (_, rawUid) : rest -> do
    writeIntArray table rawUid symIdx
    fillUndefTable table (symIdx + 1) rest

undefStringBytes :: Int -> [(String, Int)] -> Int
undefStringBytes strMode entries =
  L.foldlStrict
    ( \acc (name, _) ->
        let len = stringUtf8Length name
            delta =
              if strMode == 0
                then 1 + len
                else
                  if strMode == 1
                    then if len > 8 then 1 + len else 0
                    else 2 + len
            next = acc + delta
         in seq next next
    )
    0
    entries

undefSymbolEntries :: [(String, Int)] -> [(String, Symbol)]
undefSymbolEntries entries =
  L.reverse (L.foldlStrict (\acc (name, _) -> (name, Undefined) : acc) [] entries)

-- Shared 4-argument single-pass relocation resolver for DataFixups.
-- Packed code in cache: > 0 means Defined ((symIdx << 2) | section),
-- < 0 means Undefined (-(rawUid + 1)).
-- Value written into relocIds: >= 0 final Defined symIdx, < 0 -(rawUid + 1).
resolveDataRelocs :: ResolveEnv -> Int -> ResolveState -> DataFixups -> IO (Either String ResolveState)
resolveDataRelocs env@(ResolveEnv defMap relocIds) idx state@(ResolveState undefMap uCount lastName lastPacked) refs =
  case refs of
    NoDataFixups -> ioReturn (Right state)
    DataFixup _ name _ rest ->
      if eqString name lastName && lastPacked /= 0
        then do
          let stored = if lastPacked > 0 then unsignedShiftRInt lastPacked 2 else lastPacked
          writeIntArray relocIds idx stored
          resolveDataRelocs env (idx + 1) state rest
        else case M.lookup compareString name defMap of
          Just packed -> do
            writeIntArray relocIds idx (unsignedShiftRInt packed 2)
            let nextState = ResolveState undefMap uCount name packed
            seq nextState (resolveDataRelocs env (idx + 1) nextState rest)
          Nothing -> case M.lookup compareString name undefMap of
            Just rawUid -> do
              let code = 0 - 1 - rawUid
              writeIntArray relocIds idx code
              let nextState = seq code (ResolveState undefMap uCount name code)
              seq nextState (resolveDataRelocs env (idx + 1) nextState rest)
            Nothing ->
              if validName name
                then do
                  let code = 0 - 1 - uCount
                      nextUndef = M.insert compareString name uCount undefMap
                      nextCount = uCount + 1
                      nextState = seq nextUndef (seq nextCount (seq code (ResolveState nextUndef nextCount name code)))
                  writeIntArray relocIds idx code
                  seq nextState (resolveDataRelocs env (idx + 1) nextState rest)
                else ioReturn (Left "invalid relocation target name")

-- Keep adjacent primitive writes and their return in one IO action. On
-- the native host this avoids allocating an action per partial word.
putHalf :: ByteArray -> Int -> Int -> IO ()
putHalf out p value = do
  writeByteArray out p (andInt value 255)
  writeByteArray out (p + 1) (andInt (unsignedShiftRInt value 8) 255)
  ioReturn ()

putWord :: ByteArray -> Int -> Int -> IO ()
putWord out p value = do
  writeByteArray out p (andInt value 255)
  writeByteArray out (p + 1) (andInt (unsignedShiftRInt value 8) 255)
  writeByteArray out (p + 2) (andInt (unsignedShiftRInt value 16) 255)
  writeByteArray out (p + 3) (andInt (unsignedShiftRInt value 24) 255)
  ioReturn ()

putWide :: ByteArray -> Int -> Int -> IO ()
putWide out p value = do
  writeByteArray out p (andInt value 255)
  writeByteArray out (p + 1) (andInt (unsignedShiftRInt value 8) 255)
  writeByteArray out (p + 2) (andInt (unsignedShiftRInt value 16) 255)
  writeByteArray out (p + 3) (andInt (unsignedShiftRInt value 24) 255)
  writeByteArray out (p + 4) (andInt (unsignedShiftRInt value 32) 255)
  writeByteArray out (p + 5) (andInt (unsignedShiftRInt value 40) 255)
  writeByteArray out (p + 6) (andInt (unsignedShiftRInt value 48) 255)
  writeByteArray out (p + 7) (andInt (unsignedShiftRInt value 56) 255)
  ioReturn ()

putWords :: ByteArray -> Int -> [Int] -> IO ()
putWords out p values = case values of
  [] -> ioReturn ()
  x : rest -> do
    putWord out p x
    putWords out (p + 4) rest

putWides :: ByteArray -> Int -> [Int] -> IO ()
putWides out p values = case values of
  [] -> ioReturn ()
  x : rest -> do
    putWide out p x
    putWides out (p + 8) rest

-- 4-argument pure-ASCII DirectIO fast path: avoids allocating a temporary
-- ByteArray via byteArrayFromString on 100% of ASCII symbol and section names.
copyAscii :: String -> ByteArray -> Int -> Int -> IO ()
copyAscii value out p i =
  let n = stringLength value
   in if i == n
        then ioReturn ()
        else
          if n - i >= 4
            then do
              writeByteArray out (p + i) (stringCodeAt value i)
              writeByteArray out (p + i + 1) (stringCodeAt value (i + 1))
              writeByteArray out (p + i + 2) (stringCodeAt value (i + 2))
              writeByteArray out (p + i + 3) (stringCodeAt value (i + 3))
              copyAscii value out p (i + 4)
            else do
              writeByteArray out (p + i) (stringCodeAt value i)
              copyAscii value out p (i + 1)

putText :: ByteArray -> Int -> String -> IO ()
putText out p value =
  if stringLength value == stringUtf8Length value
    then copyAscii value out p 0
    else do
      input <- byteArrayFromString value
      n <- lengthByteArray input
      copyText input out p n 0

copyText :: ByteArray -> ByteArray -> Int -> Int -> Int -> IO ()
copyText input out p n i =
  if i == n
    then ioReturn ()
    else
      if n - i >= 4
        then do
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

putFieldsWith :: Bool -> ByteArray -> Int -> Chunks -> IO ()
putFieldsWith inlineAddend out base chunks = case chunks of
  EmptyChunks -> ioReturn ()
  Chunk offset datum rest -> do
    let p = base + offset
    case datum of
      Byte n -> writeByteArray out p n
      Word32 n -> putWord out p n
      Word64 n -> putWide out p n
      Pointer _ addend -> if inlineAddend then putWide out p addend else ioReturn ()
      Bytes xs -> putBytesAt out p xs
      UTF8 s _ -> putText out p s
      Zeros _ -> ioReturn ()
    putFieldsWith inlineAddend out base rest

putFields :: ByteArray -> Int -> Chunks -> IO ()
putFields = putFieldsWith True
