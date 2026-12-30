-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Physical framing only. Type checking, file identity and any decision to
-- reuse an open file belong to the caller. Reopening requires new checks.
module Bootstrap.ArtifactReader
  ( FileKind (..),
    Block (..),
    readDirectory, readImage, readPinned, confirmPin, readSnapshot, matches, signature, withDigest, checked, require,
    withinLimits,
  )
where

import qualified Bootstrap.BinaryCodec as W
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

data FileKind = ObjectFile | InterfaceFile

-- Key, absolute byte offset, byte count and lowercase hex block digest.
-- Strictly increasing UTF-8 keys. Payloads are still opaque at this layer.
data Block = Block String !Int !Int String

data Source = Source !Int !Int | Image ByteArray

-- File, digest (zero for fixed fields), absolute position, exclusive end,
-- current window, local index and number of unconsumed buffered bytes.
data Cursor = Cursor Source !Int !Int !Int ByteArray !Int !Int

require :: Bool -> String -> IO ()
require ok message = if ok then ioReturn () else failField message

checked :: forall a. IO (String, a) -> IO a
checked action = do
  (message, value) <- action
  require (eqString message "") message
  ioReturn value

feed :: Int -> ByteArray -> Int -> IO ()
feed h bytes n = feedRange h bytes 0 n

feedRange :: Int -> ByteArray -> Int -> Int -> IO ()
feedRange h bytes start n = do
  message <- sha256FeedOrError h bytes (start, n)
  require (eqString message "") message

withDigest :: forall a. String -> ByteArray -> (Int -> IO a) -> IO (a, String)
withDigest domain header action = do
  h <- checked sha256StartOrError
  catchIOError
    ( do
        tag <- byteArrayFromString domain
        feed h tag (stringUtf8Length domain)
        feed h header 16
        value <- action h
        digest <- checked (sha256FinishOrError h)
        ioReturn (value, digest)
    )
    (\err -> do
        sha256Abort h
        ioError err
    )

remaining :: Cursor -> Int
remaining (Cursor _ _ pos end _ _ _) = end - pos

-- Each byte belongs to exactly one refill. Hash the very buffers consumed
-- by the parser, including when a length or text field straddles refills.
refill :: Cursor -> IO Cursor
refill cursor@(Cursor source h pos end _ _ available) =
  if available > 0
    then ioReturn cursor
    else do
      require (pos < end) "truncated directory"
      (bytes, start, n) <- case source of
        Source file width -> do
          let count = min width (end - pos)
          window <- checked (readByteRangeOrError file pos count)
          ioReturn (window, 0, count)
        Image image -> ioReturn (image, pos, end - pos)
      if h == 0 then ioReturn () else feedRange h bytes start n
      ioReturn (Cursor source h pos end bytes start n)

advance :: Int -> Cursor -> Cursor
advance n (Cursor source h pos end bytes i available) =
  Cursor source h (pos + n) end bytes (i + n) (available - n)

-- Minimal unsigned LEB128 restricted to the nonnegative Int range.
natural :: Cursor -> IO (Int, Cursor)
natural = digits 0 0

digits :: Int -> Int -> Cursor -> IO (Int, Cursor)
digits shift acc cursor = do
  full@(Cursor _ _ _ _ bytes i _) <- refill cursor
  b <- readByteArray bytes i
  require (shift < 56 || b < 128) "varint overflow"
  require (shift == 0 || b /= 0) "nonminimal varint"
  let value = orInt acc (shiftLInt (andInt b 127) shift)
      next = advance 1 full
  if b < 128 then ioReturn (value, next) else seq value (digits (shift + 7) value next)

-- Only fixed fields or a single already budgeted key may be materialized.
field :: Int -> Cursor -> IO (ByteArray, Cursor)
field n cursor = do
  require (n <= remaining cursor) "truncated directory"
  out <- newByteArray n 0
  next <- copyField out 0 n cursor
  ioReturn (out, next)

copyField :: ByteArray -> Int -> Int -> Cursor -> IO Cursor
copyField out offset left cursor =
  if left == 0
    then ioReturn cursor
    else do
      full@(Cursor _ _ _ _ bytes i available) <- refill cursor
      let n = min left available
      message <- copyByteArraySliceOrError (out, offset) (bytes, i) n
      require (eqString message "") message
      copyField out (offset + n) (left - n) (advance n full)

fixed :: Source -> ByteArray -> Int -> Int -> IO ByteArray
fixed source empty pos n = do
  (bytes, _) <- field n (Cursor source 0 pos (pos + n) empty 0 0)
  ioReturn bytes

-- Disk digests are raw SHA-256. The primitive returns lowercase hex.
digestHex :: ByteArray -> Int -> IO String
digestHex bytes start =
  let digit n = charFromCode (if n < 10 then 48 + n else 87 + n)
      loop pos chars =
        if pos < start
          then ioReturn (textFromChars chars)
          else do
            b <- readByteArray bytes pos
            loop (pos - 1) (digit (quotInt b 16) : digit (remInt b 16) : chars)
   in loop (start + 31) []

-- Consume opaque bytes without retaining the body or the previous window.
verifyBlocks :: Int -> Source -> ByteArray -> ByteArray -> [Block] -> IO ()
verifyBlocks whole source header empty blocks =
  case blocks of
    [] -> ioReturn ()
    Block _ pos n expected : rest -> do
      (_, actual) <- withDigest "MLF.BLOCK.1\n" header (\h -> drain whole (Cursor source h pos (pos + n) empty 0 0))
      require (eqString expected actual) "block digest"
      verifyBlocks whole source header empty rest

drain :: Int -> Cursor -> IO ()
drain whole cursor =
  if remaining cursor == 0
    then ioReturn ()
    else do
      full@(Cursor _ _ _ _ bytes i n) <- refill cursor
      if whole == 0 then ioReturn () else feedRange whole bytes i n
      drain whole (advance n full)

-- Rows are flat. Each charges one symbol, node, edge and visit at depth
-- one, plus the UTF-8 byte count in the symbol pool and expansion budget.
-- Package work also pays for the physical file. No per-block resets.
directory :: W.Limits -> Int -> Int -> Cursor -> IO [Block]
directory limits budget stop cursor = do
  (count, start) <- natural cursor
  require (count <= quotInt (remaining start) 36) "directory count"
  require (count <= W.maxSymbols limits) "symbol count"
  require (count <= W.maxNodes limits) "node count"
  require (count <= W.maxEdges limits) "edge count"
  require (count <= W.maxExpandedWork limits) "expanded work"
  require (count <= budget) "package work"
  let rows left pos total previous acc input =
        if left == 0
          then do
            require (remaining input == 0) "directory trailing bytes"
            require (pos == stop) "incomplete coverage"
            ioReturn (reverse acc)
          else do
            (offset, c1) <- natural input
            require (offset == pos) "block offset"
            (size, c2) <- natural c1
            require (size > 0 && size <= stop - pos) "block length"
            (n, c3) <- natural c2
            require (n > 0 && n <= remaining c3 - 32) "key length"
            require (n <= W.maxSymbolBytes limits) "key limit"
            require (n <= W.maxTotalSymbolBytes limits - total) "total key bytes"
            require (n <= W.maxExpandedWork limits - count - total) "expanded work"
            require (n <= budget - count - total) "package work"
            (raw, c4) <- field n c3
            decoded <- W.strictUtf8 (W.maxSymbolBytes limits) raw
            case decoded of
              Left _ -> failField "key UTF-8"
              Right key -> do
                require (compareString previous key < 0) "key order"
                (hash, next) <- field 32 c4
                hex <- digestHex hash 0
                let item = Block key pos size hex
                    more = item : acc
                    used = total + n
                seq hex (seq item (seq more (seq used (rows (left - 1) (pos + size) used key more next))))
  rows count 16 0 "" [] start

magicAt :: ByteArray -> String -> Int -> IO Bool
magicAt bytes magic i =
  if i == 8
    then ioReturn True
    else do
      byte <- readByteArray bytes i
      if byte == stringCodeAt magic i then magicAt bytes magic (i + 1) else ioReturn False

matches :: FileKind -> ByteArray -> IO Bool
matches kind bytes = do
  size <- lengthByteArray bytes
  if size < 8 then ioReturn False else magicAt bytes (fst (signature kind)) 0

signature :: FileKind -> (String, Int)
signature kind = case kind of
  ObjectFile -> ("MLFCOB\r\n", 1)
  InterfaceFile -> ("MLFCIB\r\n", 2)

-- Version 1. Object = ("MLFCOB\r\n", 1), interface = ("MLFCIB\r\n", 2).
-- Header = magic[8], version:u32le, kind:u32le. Footer at EOF-64
-- = magic[8], version:u32le, kind:u32le, offset:u64le, length:u64le,
-- SHA256("MLF.DIR.1\n" || header || footer[0:32] || directory)[32].
-- Directory = count, then (offset, size, key size, UTF-8 key, hash[32]).
-- The empty directory is one zero byte with no preceding payload.
-- All directory numbers use natural. Each block hash covers the domain
-- "MLF.BLOCK.1\n", header and exact opaque range, in that order.
-- Reject in order: limits, open/size, header, footer, count, rows in
-- wire order, trailing data, coverage, directory hash, then body hashes
-- in row order. A close error only supersedes success.
parse :: FileKind -> W.Limits -> Int -> Source -> Int -> IO [Block]
parse kind limits budget source size = do
  Frame header _ _ _ empty blocks <- inspectFrame kind limits budget source size
  verifyBlocks 0 source header empty blocks
  ioReturn blocks

data Frame = Frame ByteArray ByteArray !Int String ByteArray [Block]

inspectFrame :: FileKind -> W.Limits -> Int -> Source -> Int -> IO Frame
inspectFrame kind limits budget source size = do
  require (size >= 80) "short envelope"
  require (size <= budget) "package work"
  empty <- newByteArray 0 0
  header <- fixed source empty 0 16
  let trailer = size - 64
      (magic, role) = signature kind
  matches <- magicAt header magic 0
  require matches "header magic"
  prefix <- W.runSection header 8 8 fields
  (version, tag) <- either failField ioReturn prefix
  require (version == 1) "header version"
  require (tag == role) "header kind"
  footer <- fixed source empty trailer 64
  ends <- magicAt footer "MLFEND\r\n" 0
  require ends "footer magic"
  locator <- W.runSection footer 8 24 location
  ((v, k), start, n) <- either failField ioReturn locator
  require (v == version) "footer version"
  require (k == role) "footer kind"
  require (start >= 16 && start < trailer) "directory offset"
  require (n == trailer - start) "directory length"
  expected <- digestHex footer 32
  (blocks, actual) <- withDigest "MLF.DIR.1\n" header (\h -> do
      feed h footer 32
      directory limits (budget - size) start (Cursor source h start trailer empty 0 0)
    )
  require (eqString expected actual) "directory digest"
  ioReturn (Frame header footer start expected empty blocks)

-- The complete pin is in physical order. Feed each payload window to
-- both digests. Revisit only the directory on the same handle, matching
-- it to the exact digest which authenticated the parsed rows above.
readPinned :: FileKind -> W.Limits -> Int -> String -> IO (Int,[Block],String)
readPinned kind limits budget path = do
  require (withinLimits limits && budget >= 0 && budget <= 268435456) "invalid reader limits"
  withWindows path (min budget (W.maxBytes limits)) (\source size -> do
    Frame header footer start expected empty blocks <- inspectFrame kind limits budget source size
    (_,pin) <- withDigest "" header (\whole -> do
      verifyBlocks whole source header empty blocks
      (_,actual) <- withDigest "MLF.DIR.1\n" header (\local -> do
        feed local footer 32
        drain whole (Cursor source local start (size - 64) empty 0 0))
      require (eqString actual expected) "directory digest"
      feed whole footer 64)
    ioReturn (size,blocks,pin))

-- On interface reuse the bytes already decoded must still match the
-- complete physical file, including bytes outside the selected blocks.
confirmPin :: Int -> String -> Int -> String -> String -> IO ()
confirmPin bound path count pin reason =
  withWindows path bound (\source size -> do
    require (size == count && size >= 16) reason
    empty <- newByteArray 0 0
    header <- fixed source empty 0 16
    (_,actual) <- withDigest "" header (\whole -> drain 0 (Cursor source whole 16 size empty 0 0))
    require (eqString actual pin) reason)

withWindows :: forall a. String -> Int -> (Source -> Int -> IO a) -> IO a
withWindows path limit action = do
  (file,size) <- checked (openByteReaderOrError path limit)
  result <- catchIOError (action (Source file 65536) size) (\err -> do
    _ <- closeByteHandleOrError file
    ioError err)
  closed <- closeByteHandleOrError file
  require (eqString closed "") closed
  ioReturn result

fields :: W.Read (Int, Int)
fields = do
  version <- W.getBits 32
  tag <- W.getBits 32
  W.returnRead (version, tag)

location :: W.Read ((Int, Int), Int, Int)
location = do
  tags <- fields
  start <- W.getBits 64
  n <- W.getBits 64
  W.returnRead (tags, start, n)

failField :: forall a. String -> IO a
failField message = ioError (userError (textToChars message))

-- The caller may only tighten the document and package limits.
withinLimits :: W.Limits -> Bool
withinLimits limits =
  let cap = W.defaultLimits
   in W.validLimits limits
        && W.maxBytes limits <= W.maxBytes cap
        && W.maxSymbols limits <= W.maxSymbols cap
        && W.maxSymbolBytes limits <= W.maxSymbolBytes cap
        && W.maxTotalSymbolBytes limits <= W.maxTotalSymbolBytes cap
        && W.maxNodes limits <= W.maxNodes cap
        && W.maxEdges limits <= W.maxEdges cap
        && W.maxDepth limits <= W.maxDepth cap
        && W.maxExpandedWork limits <= W.maxExpandedWork cap

-- The width bounds every file read, including fixed fields.
readDirectory :: FileKind -> W.Limits -> Int -> Int -> String -> IO (Either String [Block])
readDirectory kind limits budget width path =
  if not (withinLimits limits) || budget < 0 || budget > 268435456 || width < 1 || width > 65536
    then ioReturn (Left "invalid reader limits")
    else do
      (message, (file, size)) <- openByteReaderOrError path (W.maxBytes limits)
      if not (eqString message "")
        then ioReturn (Left message)
        else do
          parsed <- catchIOError
            (do
                blocks <- parse kind limits budget (Source file width) size
                ioReturn (Right blocks)
            )
            (\err -> ioReturn (Left (textFromChars (ioeGetErrorString err))))
          closed <- closeByteHandleOrError file
          case parsed of
            Left _ -> ioReturn parsed
            Right _ -> ioReturn (if eqString closed "" then parsed else Left closed)

-- A plan already owns the bytes used for its file digest. Apply the
-- same size gate as openByteReaderOrError before parsing that snapshot.
readSnapshot :: FileKind -> W.Limits -> Int -> ByteArray -> IO [Block]
readSnapshot kind limits budget bytes = do
  require (withinLimits limits && budget >= 0 && budget <= 268435456) "invalid reader limits"
  size <- lengthByteArray bytes
  require (size <= min budget (W.maxBytes limits)) "byte file exceeds limit"
  parse kind limits budget (Image bytes) size

-- Pair readers need the same snapshot for the full-file pin, the directory,
-- block hashes and decoding. The streaming directory-only API stays bounded
-- by its caller's window. No handle or path escapes into a decoded value.
readImage :: FileKind -> W.Limits -> Int -> String -> IO (ByteArray,[Block])
readImage kind limits budget path = do
  require (withinLimits limits && budget >= 0 && budget <= 268435456) "invalid reader limits"
  (file,size) <- checked (openByteReaderOrError path (min budget (W.maxBytes limits)))
  (message,bytes) <- readByteRangeOrError file 0 size
  closed <- closeByteHandleOrError file
  require (eqString message "") message
  blocks <- parse kind limits budget (Image bytes) size
  require (eqString closed "") closed
  ioReturn (bytes,blocks)
