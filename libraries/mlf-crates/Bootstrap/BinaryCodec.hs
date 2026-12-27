-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Budget checks, bounded bit reads, CRC steps and strict UTF-8.
-- This layer has no knowledge of artifact tags or schemas.
module Bootstrap.BinaryCodec where

import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

data Limits = Limits Int Int Int Int Int Int Int Int | IndexedText Limits

defaultLimits :: Limits
defaultLimits =
  Limits
    268435456
    1048576
    16777216
    134217728
    4194304
    16777216
    16384
    67108864

maxBytes :: Limits -> Int
maxBytes (Limits x _ _ _ _ _ _ _) = x
maxBytes (IndexedText limits) = maxBytes limits

maxSymbols :: Limits -> Int
maxSymbols (Limits _ x _ _ _ _ _ _) = x
maxSymbols (IndexedText limits) = maxSymbols limits

maxSymbolBytes :: Limits -> Int
maxSymbolBytes (Limits _ _ x _ _ _ _ _) = x
maxSymbolBytes (IndexedText limits) = maxSymbolBytes limits

maxTotalSymbolBytes :: Limits -> Int
maxTotalSymbolBytes (Limits _ _ _ x _ _ _ _) = x
maxTotalSymbolBytes (IndexedText limits) = maxTotalSymbolBytes limits

maxNodes :: Limits -> Int
maxNodes (Limits _ _ _ _ x _ _ _) = x
maxNodes (IndexedText limits) = maxNodes limits

maxEdges :: Limits -> Int
maxEdges (Limits _ _ _ _ _ x _ _) = x
maxEdges (IndexedText limits) = maxEdges limits

maxDepth :: Limits -> Int
maxDepth (Limits _ _ _ _ _ _ x _) = x
maxDepth (IndexedText limits) = maxDepth limits

maxExpandedWork :: Limits -> Int
maxExpandedWork (Limits _ _ _ _ _ _ _ x) = x
maxExpandedWork (IndexedText limits) = maxExpandedWork limits

validLimits :: Limits -> Bool
validLimits (Limits bytes symbols single total nodes edges depth work) =
  bytes
    >= 80
    && bytes
    <= 2147483647
    && symbols
    >= 0
    && symbols
    <= 2147483647
    && single
    >= 0
    && single
    <= total
    && total
    <= bytes
    && nodes
    >= 0
    && nodes
    <= 2147483647
    && edges
    >= 0
    && edges
    <= 2147483647
    && depth
    >= 1
    && depth
    <= 65536
    && work
    >= 0
    && work
    <= 2147483647
validLimits (IndexedText limits) = validLimits limits

boundedLength :: forall a. Int -> [a] -> Either String Int
boundedLength limit values = boundedLengthAt limit 0 values

boundedLengthAt :: forall a. Int -> Int -> [a] -> Either String Int
boundedLengthAt limit count values = case values of
  [] -> Right count
  _ : rest ->
    if count >= limit
      then Left "binary list count limit exceeded"
      else let next = count + 1 in seq next (boundedLengthAt limit next rest)

scalar :: Int -> Bool
scalar code = code >= 0 && code <= 1114111 && (code < 55296 || code > 57343)

scalarBytes :: Int -> Int
scalarBytes code =
  if code < 128
    then 1
    else
      if code < 2048
        then 2
        else if code < 65536 then 3 else 4

utf8Size :: Int -> String -> Either String Int
utf8Size limit text =
  if stringLength text > limit
    then Left "binary symbol byte limit exceeded"
    else
      let bytes = stringUtf8Length text
       in if bytes > limit then Left "binary symbol byte limit exceeded" else Right bytes

varBytes :: Int -> Int
varBytes bits = if unsignedLtInt bits 128 then 1 else 1 + varBytes (unsignedShiftRInt bits 7)

crcNibble :: Int -> Int
crcNibble value = case andInt value 15 of
  0 -> 0
  1 -> 498536548
  2 -> 997073096
  3 -> 651767980
  4 -> 1994146192
  5 -> 1802195444
  6 -> 1303535960
  7 -> 1342533948
  8 -> 3988292384
  9 -> 4027552580
  10 -> 3604390888
  11 -> 3412177804
  12 -> 2607071920
  13 -> 2262029012
  14 -> 2685067896
  _ -> 3183342108

crcByte :: Int -> Int -> Int
crcByte previous byte =
  let start = xorInt previous byte
      first = xorInt (unsignedShiftRInt start 4) (crcNibble start)
   in xorInt (unsignedShiftRInt first 4) (crcNibble first)

data Cursor = Cursor ByteArray Int Int

data Read a = Read (Cursor -> IO (Either String (a, Cursor)))

returnRead :: forall a. a -> Read a
returnRead value = Read (\cursor -> ioReturn (Right (value, cursor)))

bindRead :: forall a b. Read a -> (a -> Read b) -> Read b
bindRead (Read action) next =
  Read
    ( \cursor -> do
        result <- action cursor
        case result of
          Left message -> ioReturn (Left message)
          Right (value, more) -> case next value of Read following -> following more
    )

instance Functor Read where
  fmap function action = bindRead action (\value -> returnRead (function value))

instance Applicative Read where
  pure = returnRead
  (<*>) action argument =
    bindRead
      action
      ( \function ->
          bindRead argument (\value -> returnRead (function value))
      )

instance Monad Read where (>>=) = bindRead

failRead :: forall a. String -> Read a
failRead message = Read (\_ -> ioReturn (Left message))

checkRead :: Bool -> String -> Read ()
checkRead condition message = if condition then returnRead () else failRead message

liftEither :: forall a. Either String a -> Read a
liftEither result = case result of Left message -> failRead message; Right value -> returnRead value

getBits :: Int -> Read Int
getBits width =
  Read
    ( \cursor -> case cursor of
        Cursor bytes position end ->
          if width < 0 || width > 64 || width > end - position
            then ioReturn (Left "truncated binary bitstream")
            else
              if position >= 0 && width > 0 && width <= 24
                then getSmallBits bytes position end width
                else getBitsAt bytes position end width 0 0
    )

-- Tags, varint bytes and ordinary node IDs occupy at most three bytes.
-- Keep the section check above and read exactly the same bytes in order,
-- branching on byte span so aligned/single-byte reads avoid extra IO binds.
readBits1IO :: ByteArray -> Int -> Int -> Int -> IO Int
readBits1IO bytes index offset mask = do
  first <- readByteArray bytes index
  let shifted = unsignedShiftRInt first offset
  seq shifted (let result = andInt shifted mask in seq result (ioReturn result))

readBits2IO :: ByteArray -> Int -> Int -> Int -> Int -> IO Int
readBits2IO bytes index offset available mask = do
  first <- readByteArray bytes index
  let index1 = index + 1
  seq
    index1
    ( do
        second <- readByteArray bytes index1
        let s1 = unsignedShiftRInt first offset; s2 = shiftLInt second available
        seq
          s1
          ( seq
              s2
              ( let bits = orInt s1 s2
                 in seq bits (let result = andInt bits mask in seq result (ioReturn result))
              )
          )
    )

readBits3IO :: ByteArray -> Int -> Int -> Int -> Int -> IO Int
readBits3IO bytes index offset available mask = do
  first <- readByteArray bytes index
  let index1 = index + 1; index2 = index + 2; shift3 = available + 8
  seq
    index1
    ( seq
        index2
        ( seq
            shift3
            ( do
                second <- readByteArray bytes index1
                third <- readByteArray bytes index2
                let s1 = unsignedShiftRInt first offset; s2 = shiftLInt second available; s3 = shiftLInt third shift3
                seq
                  s1
                  ( seq
                      s2
                      ( seq
                          s3
                          ( let low = orInt s2 s3
                             in seq
                                  low
                                  ( let bits = orInt s1 low
                                     in seq bits (let result = andInt bits mask in seq result (ioReturn result))
                                  )
                          )
                      )
                  )
            )
        )
    )

readSmallBitsIO :: ByteArray -> Int -> Int -> IO Int
readSmallBitsIO bytes position width =
  let index = unsignedShiftRInt position 3
      offset = andInt position 7
      available = 8 - offset
      mask = shiftLInt 1 width - 1
   in seq
        index
        ( seq
            offset
            ( seq
                available
                ( seq
                    mask
                    ( if width <= available
                        then readBits1IO bytes index offset mask
                        else
                          if width <= available + 8
                            then readBits2IO bytes index offset available mask
                            else readBits3IO bytes index offset available mask
                    )
                )
            )
        )

readBitsAtRawIO :: ByteArray -> Int -> Int -> Int -> Int -> IO Int
readBitsAtRawIO bytes position remaining consumed result =
  if remaining == 0
    then ioReturn result
    else do
      let offset = andInt position 7
          take = min remaining (8 - offset)
          mask = shiftLInt 1 take - 1
          byteIndex = unsignedShiftRInt position 3
      seq
        offset
        ( seq
            take
            ( seq
                mask
                ( seq
                    byteIndex
                    ( do
                        byte <- readByteArray bytes byteIndex
                        let shifted = unsignedShiftRInt byte offset
                        seq
                          shifted
                          ( let piece = andInt shifted mask
                             in seq
                                  piece
                                  ( let placed = shiftLInt piece consumed
                                     in seq
                                          placed
                                          ( let next = orInt result placed
                                                nextPos = position + take
                                                nextRem = remaining - take
                                                nextCons = consumed + take
                                             in seq
                                                  next
                                                  ( seq
                                                      nextPos
                                                      ( seq
                                                          nextRem
                                                          ( seq
                                                              nextCons
                                                              (readBitsAtRawIO bytes nextPos nextRem nextCons next)
                                                          )
                                                      )
                                                  )
                                          )
                                  )
                          )
                    )
                )
            )
        )

-- Tables above 65536 nodes need more than two bytes for every
-- reference. A 17..24 bit field spans exactly three or four bytes.
-- The section checks cover its actual width, so only fetch the fourth
-- byte if the field itself crosses that boundary.
readMediumBitsIO :: ByteArray -> Int -> Int -> IO Int
readMediumBitsIO bytes position width = do
  let index = unsignedShiftRInt position 3
      offset = andInt position 7
      mask = shiftLInt 1 width - 1
      available = 8 - offset
  seq
    index
    ( seq
        available
        ( seq
            mask
            ( do
                low <- readBits3IO bytes index offset available mask
                if width <= available + 16
                  then ioReturn low
                  else do
                    d <- readByteArray bytes (index + 3)
                    let bits = orInt low (shiftLInt d (available + 16))
                        result = andInt bits mask
                    seq result (ioReturn result)
            )
        )
    )

readBitsRawIO :: ByteArray -> Int -> Int -> IO Int
readBitsRawIO bytes position width =
  if width == 0
    then ioReturn 0
    else
      if position >= 0 && width <= 16
        then readSmallBitsIO bytes position width
        else
          if position >= 0 && width <= 24
            then readMediumBitsIO bytes position width
            else readBitsAtRawIO bytes position width 0 0

getSmallBits bytes position end width = do
  result <- readBitsRawIO bytes position width
  let nextPos = position + width
  seq nextPos (ioReturn (Right (result, Cursor bytes nextPos end)))

getBitsAt :: ByteArray -> Int -> Int -> Int -> Int -> Int -> IO (Either String (Int, Cursor))
getBitsAt bytes position end remaining consumed result =
  if remaining == 0
    then ioReturn (Right (result, Cursor bytes position end))
    else do
      let offset = position % 8; take = min remaining (8 - offset); mask = shiftLInt 1 take - 1
      byte <- readByteArray bytes (position / 8)
      let piece = andInt (unsignedShiftRInt byte offset) mask
          next = orInt result (shiftLInt piece consumed)
      seq next (getBitsAt bytes (position + take) end (remaining - take) (consumed + take) next)

remainingBits :: Read Int
remainingBits =
  Read
    ( \cursor -> case cursor of
        Cursor _ position end -> ioReturn (Right (end - position, cursor))
    )

getVar :: Read Int
getVar = getVarAt 0 0

getVarAt :: Int -> Int -> Read Int
getVarAt index result = do
  byte <- getBits 8
  let payload = andInt byte 127; continuing = andInt byte 128 /= 0
  checkRead (index < 9 || (not continuing && payload <= 1)) "binary varint overflows 64 bits"
  checkRead (continuing || index == 0 || payload /= 0) "noncanonical binary varint"
  let next = orInt result (shiftLInt payload (index * 7))
  if continuing then seq next (getVarAt (index + 1) next) else returnRead next

getNat :: Int -> Read Int
getNat bound = do
  value <- getVar
  checkRead (value >= 0 && value <= bound) "binary unsigned quantity exceeds its limit"
  returnRead value

finishSection :: Read ()
finishSection = do
  remaining <- remainingBits
  checkRead (remaining < 8) "binary section length/count mismatch"
  padding <- getBits remaining
  checkRead (padding == 0) "nonzero binary section padding"

runSection :: forall a. ByteArray -> Int -> Int -> Read a -> IO (Either String a)
runSection bytes offset size action = case bindRead
  action
  ( \value -> do
      finishSection
      returnRead value
  ) of
  Read parse -> do
    result <- parse (Cursor bytes (offset * 8) ((offset + size) * 8))
    ioReturn (mapEither fst result)

-- UTF-8 is decoded without a permissive host replacement-character path.
-- Reject overlong encodings, isolated continuations, surrogates and >U+10FFFF.
getContinuation :: Int -> Int -> Read Int
getContinuation remaining code =
  if remaining == 0
    then returnRead code
    else do
      byte <- getBits 8
      checkRead (byte >= 128 && byte <= 191) "invalid binary UTF-8 continuation"
      getContinuation (remaining - 1) (orInt (shiftLInt code 6) (andInt byte 63))

getUtf8 :: Int -> Read String
getUtf8 size = getUtf8At size []

-- Both readers use the same scalar widths, leading-bit masks and canonical
-- range checks. Continuations must be 10xxxxxx and stay inside this symbol.
utf8Width :: Int -> Int
utf8Width byte =
  if byte < 128
    then 1
    else
      if byte >= 194 && byte <= 223
        then 2
        else if byte >= 224 && byte <= 239 then 3 else if byte >= 240 && byte <= 244 then 4 else 0

utf8Lead :: Int -> Int -> Int
utf8Lead byte width = andInt byte (unsignedShiftRInt 127 width)

canonicalScalar :: Int -> Int -> Bool
canonicalScalar width code = (width < 3 || code >= 2048) && (width < 4 || code >= 65536) && scalar code

getUtf8At :: Int -> [Char] -> Read String
getUtf8At remaining chars =
  if remaining == 0
    then returnRead (textFromChars (reverse chars))
    else do
      first <- getBits 8
      if first < 128
        then let ch = charFromCode first in seq ch (getUtf8At (remaining - 1) (ch : chars))
        else do
          let width = utf8Width first
          checkRead (width > 0) "invalid binary UTF-8 leading byte"
          checkRead (remaining >= width) "truncated binary UTF-8 scalar"
          code <- getContinuation (width - 1) (utf8Lead first width)
          checkRead (canonicalScalar width code) "noncanonical binary UTF-8 scalar"
          let ch = charFromCode code
          seq ch (getUtf8At (remaining - width) (ch : chars))

readUtf8ContIO :: ByteArray -> Int -> Int -> Int -> IO Int
readUtf8ContIO bytes index remaining code =
  if remaining == 0
    then ioReturn code
    else do
      byte <- readByteArray bytes index
      if byte >= 128 && byte <= 191
        then
          let nextCode = orInt (shiftLInt code 6) (andInt byte 63); nextIdx = index + 1; nextRem = remaining - 1
           in seq nextCode (seq nextIdx (seq nextRem (readUtf8ContIO bytes nextIdx nextRem nextCode)))
        else ioReturn (0 - 1)

readUtf8ChunkWithSizeIO :: ByteArray -> Int -> Int -> Int -> [Char] -> Int -> IO (Either String (Int, [Char]))
readUtf8ChunkWithSizeIO bytes index stop totalSize chars count =
  if index == stop || count >= 4096
    then ioReturn (Right (index, reverse chars))
    else do
      first <- readByteArray bytes index
      if first < 128
        then
          let nextIdx = index + 1; nextChars = charFromCode first : chars; nextCnt = count + 1
           in seq nextIdx (seq nextChars (seq nextCnt (readUtf8ChunkWithSizeIO bytes nextIdx stop totalSize nextChars nextCnt)))
        else
          let width = utf8Width first; remaining = stop - index
           in if not (width > 0)
                then ioReturn (Left "invalid binary UTF-8 leading byte")
                else
                  if not (remaining >= width)
                    then
                      if totalSize - index < width
                        then ioReturn (Left "truncated binary UTF-8 scalar")
                        else do
                          code <- readUtf8ContIO bytes (index + 1) (width - 1) (utf8Lead first width)
                          if code < 0
                            then ioReturn (Left "invalid binary UTF-8 continuation")
                            else
                              if not (canonicalScalar width code)
                                then ioReturn (Left "noncanonical binary UTF-8 scalar")
                                else ioReturn (Left "truncated binary UTF-8 scalar")
                    else do
                      code <- readUtf8ContIO bytes (index + 1) (width - 1) (utf8Lead first width)
                      if code < 0
                        then ioReturn (Left "invalid binary UTF-8 continuation")
                        else
                          if not (canonicalScalar width code)
                            then ioReturn (Left "noncanonical binary UTF-8 scalar")
                            else
                              let nextIdx = index + width; nextChars = charFromCode code : chars; nextCnt = count + 1
                               in seq nextIdx (seq nextChars (seq nextCnt (readUtf8ChunkWithSizeIO bytes nextIdx stop totalSize nextChars nextCnt)))

-- Read each ASCII byte once. A bounded backward pass builds the character
-- list in order. Any non-ASCII byte restarts the strict decoder at the
-- beginning of this chunk, preserving first-error order even if a scalar
-- straddles the boundary. Resume the fast path after each Unicode chunk.
asciiChunkBackIO :: ByteArray -> Int -> Int -> [Char] -> IO (Maybe String)
asciiChunkBackIO bytes lo hi chars =
  if hi < lo
    then ioReturn (Just (textFromChars chars))
    else do
      code <- readByteArray bytes hi
      if code >= 128
        then ioReturn Nothing
        else
          let ch = charFromCode code; previous = hi - 1; acc = ch : chars
           in seq ch (seq previous (seq acc (asciiChunkBackIO bytes lo previous acc)))

asciiChunksStrictWithSizeIO :: ByteArray -> Int -> Int -> Int -> [String] -> IO (Either String String)
asciiChunksStrictWithSizeIO bytes pos stop totalSize chunks =
  if pos >= stop
    then case chunks of
      [] -> ioReturn (Right "")
      [single] -> ioReturn (Right single)
      _ -> ioReturn (Right (concatStringList (reverse chunks)))
    else do
      let end = min stop (pos + 4096)
      ascii <- asciiChunkBackIO bytes pos (end - 1) []
      case ascii of
        Just chunk ->
          let pending = chunk : chunks
           in seq chunk (seq pending (asciiChunksStrictWithSizeIO bytes end stop totalSize pending))
        Nothing -> do
          result <- readUtf8ChunkWithSizeIO bytes pos stop totalSize [] 0
          case result of
            Left message -> ioReturn (Left message)
            Right (next, completed) ->
              let chunk = textFromChars completed; pending = chunk : chunks
               in seq chunk (seq pending (asciiChunksStrictWithSizeIO bytes next stop totalSize pending))

readUtf8StrictIO :: ByteArray -> Int -> Int -> IO (Either String String)
readUtf8StrictIO bytes start stop =
  if stop <= start
    then ioReturn (Right "")
    else asciiChunksStrictWithSizeIO bytes start stop stop []

-- Used for bounded text inputs such as package manifests, not as an
-- alternative decoder for binary crate or cache files.
strictUtf8 :: Int -> ByteArray -> IO (Either String String)
strictUtf8 limit bytes =
  catchIOError
    (strictUtf8Checked limit bytes)
    (\error -> ioReturn (Left ("binary UTF-8 IO failure: " ++ textFromChars (ioeGetErrorString error))))

strictUtf8Checked :: Int -> ByteArray -> IO (Either String String)
strictUtf8Checked limit bytes =
  if limit < 0 || limit > 2147483647
    then ioReturn (Left "invalid UTF-8 byte limit")
    else do
      size <- lengthByteArray bytes
      if size > limit
        then ioReturn (Left "UTF-8 file byte limit exceeded")
        else readUtf8StrictIO bytes 0 size

alignUtf8LeadBack :: ByteArray -> Int -> Int -> Int -> IO Int
alignUtf8LeadBack bytes start rawStop pos = do
  b <- readByteArray bytes pos
  if b >= 128 && b <= 191 && pos > start && rawStop - pos < 4
    then alignUtf8LeadBack bytes start rawStop (pos - 1)
    else
      let width = utf8Width b
       in if width > 1 && pos + width > rawStop
            then ioReturn (pos + width)
            else ioReturn rawStop

alignUtf8Stop :: ByteArray -> Int -> Int -> Int -> IO Int
alignUtf8Stop bytes start size rawStop =
  if rawStop >= size || rawStop <= start
    then ioReturn (min size rawStop)
    else do
      prev <- readByteArray bytes (rawStop - 1)
      if prev < 128
        then ioReturn rawStop
        else do
          aligned <- alignUtf8LeadBack bytes start rawStop (rawStop - 1)
          ioReturn (min size aligned)

-- Decode a bounded UTF-8 byte range without splitting a valid multi-byte
-- scalar across the chunk end. Returns the aligned next byte offset.
strictUtf8Prefix :: Int -> ByteArray -> Int -> Int -> IO (Either String (Int, String))
strictUtf8Prefix limit bytes start targetStop =
  catchIOError
    (strictUtf8PrefixChecked limit bytes start targetStop)
    (\error -> ioReturn (Left ("binary UTF-8 IO failure: " ++ textFromChars (ioeGetErrorString error))))

strictUtf8PrefixChecked :: Int -> ByteArray -> Int -> Int -> IO (Either String (Int, String))
strictUtf8PrefixChecked limit bytes start targetStop =
  if limit < 0 || limit > 2147483647
    then ioReturn (Left "invalid UTF-8 byte limit")
    else do
      size <- lengthByteArray bytes
      if size > limit
        then ioReturn (Left "UTF-8 file byte limit exceeded")
        else
          if start < 0 || targetStop < start
            then ioReturn (Left "invalid UTF-8 byte range")
            else
              if start >= size || targetStop <= start
                then ioReturn (Right (min size start, ""))
                else do
                  stop <- alignUtf8Stop bytes start size (min size targetStop)
                  decoded <- asciiChunksStrictWithSizeIO bytes start stop size []
                  case decoded of
                    Left message -> ioReturn (Left message)
                    Right text -> ioReturn (Right (stop, text))
