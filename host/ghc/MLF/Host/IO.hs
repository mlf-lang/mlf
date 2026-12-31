{-# LANGUAGE ForeignFunctionInterface, ScopedTypeVariables, ImplicitParams, CPP, MagicHash, UnboxedTuples, UnliftedFFITypes #-}
module MLF.Host.IO where

import Prelude hiding (Int, String)
import qualified Prelude as P
import MLF.Host.Base
import qualified Data.ByteString as B
import qualified Data.ByteString.Unsafe as BU
import qualified Data.Text.Array as TA
import qualified Data.Text.Internal as TI
import qualified Data.Text.Foreign as TF
import qualified Data.Array.IO as A
import qualified Data.Array.Base as AB
import qualified Data.Array.IO.Internals as AI
import qualified GHC.Exts as G
import GHC.IO (IO(..))
import GHC.Ptr (Ptr(..))
#include "MachDeps.h"
#if WORD_SIZE_IN_BITS >= 64 && !defined(MLF_TEST_NARROW_INT_TABLE)
import qualified Data.IntMap.Lazy as M
#else
import qualified Data.Map.Lazy as M
#endif
import Data.IORef
import Data.Int (Int64)
import Data.Word (Word8, Word32, Word64)
import Foreign.Marshal.Alloc (mallocBytes, allocaBytes)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign (alloca, peek, peekElemOff, pokeElemOff, nullPtr, free, castPtr, plusPtr)
import Foreign.C
import Control.Concurrent.MVar
import Control.Exception
import System.IO.Unsafe (unsafePerformIO)
import qualified System.IO.Error as E
import qualified GHC.Stack as Stack
import qualified System.IO as H
import qualified System.Exit as X

foreign import ccall safe "mlf_ghc_host" c_host :: CInt -> CString -> CSize -> CString -> CSize -> Int64 -> Ptr CString -> Ptr CSize -> Ptr Int64 -> IO CInt
foreign import ccall safe "mlf_ghc_shutdown" c_shutdown :: IO ()
-- This is the same RTS provider used by GHC 9.14.1 System.Environment.getArgs.
-- Decode its borrowed bytes as MLF UTF-8, independently of argvEncoding/locale.
foreign import ccall unsafe "getProgArgv" c_args :: Ptr CInt -> Ptr (Ptr CString) -> IO ()

-- Native supervisor and transport metadata have a single coordinator. The
-- lock contains no language values; returned byte buffers have explicit owners.
{-# NOINLINE hostLock #-}
hostLock :: MVar ()
hostLock = unsafePerformIO (newMVar ())
host :: CInt -> String -> String -> Int -> IO (String,Int)
-- A safe foreign call can finish with an asynchronous exception pending.
-- Mask until its owned output has been copied and freed, so cancellation
-- cannot strand the buffer between the return and bracket acquisition.
host operation a b n = withMVar hostLock $ \_ -> mask_ $
  B.useAsCStringLen (utf8 a) $ \(pa,na) ->
  B.useAsCStringLen (utf8 b) $ \(pb,nb) ->
  alloca $ \out -> alloca $ \len -> alloca $ \number -> do
    status <- c_host operation pa (fromIntegral na) pb (fromIntegral nb) (fromIntegral n) out len number
    bytes <- peek out
    size <- peek len
    text <- if bytes==nullPtr then pure B.empty else bracket (pure bytes) free (\p -> B.packCStringLen (p,fromIntegral size))
    result <- peek number
    decoded <- evaluate (fromUtf8 text)
    if status/=0 then throwIO (HostError (unpack decoded)) else pure (decoded,fromIntegral result)
empty :: String
empty = literal ""
hostText :: CInt -> String -> IO String
hostText op a = fst <$> host op a empty 0
hostNumber :: CInt -> String -> IO Int
hostNumber op a = snd <$> host op a empty 0
v_getEnv, v_listDirectory, v_fileDigest, v_processSupervisor :: String -> IO String
v_getEnv = hostText 0
v_listDirectory = hostText 4
v_fileDigest = hostText 8
v_processSupervisor = hostText 9
v_setEnv :: String -> String -> IO ()
v_setEnv name contents = do
  _ <- evaluate (path name)
  host 1 name contents 0 >> pure ()
v_unsetEnv :: String -> IO ()
v_unsetEnv a = host 2 a empty 0 >> pure ()
v_directoryExists :: String -> IO Bool
v_directoryExists a = (/=0) <$> hostNumber 3 a
v_acquireFileLock :: String -> IO Int
v_acquireFileLock = hostNumber 5
v_releaseFileLock :: Int -> IO ()
v_releaseFileLock n = do
  _ <- evaluate (bounded "invalid file lock" 2147483647 n)
  host 6 empty empty n  >> pure ()
v_runProcess :: String -> String -> IO Int
v_runProcess directory specification = do
  _ <- evaluate (path directory)
  snd <$> host 7 directory specification 0

-- Narrow standard IOException boundary. Existing HostError/panic adapters
-- deliberately remain outside this catch; this is not a universal exception API.
v_userError :: [Char] -> IOError
v_userError = E.userError
v_ioError :: Stack.HasCallStack => IOError -> IO a
v_ioError error = Stack.withFrozenCallStack (E.ioError error)
-- Compiler-supplied source evidence is captured only when this action runs.
-- A caught error does not demand its stack or message. Use the real GHC
-- exception-context machinery; hide private adapter call sites.
v_ioErrorWithStack :: IOError -> MLFCallStack -> IO a
v_ioErrorWithStack error stack =
  let ?callStack = stack in Stack.withFrozenCallStack (throwIO error)
v_catchIOError :: IO a -> (IOError -> IO a) -> IO a
v_catchIOError = E.catchIOError
v_ioeGetErrorString :: IOError -> [Char]
v_ioeGetErrorString = E.ioeGetErrorString

ioErrorAs :: P.String -> IO a -> IO a
ioErrorAs message action = action `catch` (\(_::IOException) -> throwIO (HostError message))
path :: String -> P.FilePath
path s = if '\0' `elem` unpack s then failure "file path contains NUL" else unpack s
v_readFile :: String -> IO String
v_readFile = hostText 13
v_writeFile :: String -> String -> IO ()
v_writeFile s contents = do
  -- Native writeFile validates the filename before demanding its contents.
  _ <- evaluate (path s)
  _ <- host 14 s contents 0
  pure ()
v_fileExists :: String -> IO Bool
v_fileExists s = (/=0) <$> hostNumber 10 s
v_canonicalPath :: String -> IO String
v_canonicalPath = hostText 11
v_getExecutablePath :: IO String
v_getExecutablePath = hostText 12 empty
withRawArgs :: (Int -> Ptr CString -> IO a) -> IO a
withRawArgs action = alloca $ \count -> alloca $ \arguments -> do
  c_args count arguments
  n <- peek count
  argv <- peek arguments
  action (max 0 (fromIntegral n-1)) argv
v_getArgCount :: IO Int
v_getArgCount = withRawArgs (\count _ -> pure count)
v_getArg :: Int -> IO String
v_getArg n = withRawArgs $ \count argv -> do
  i <- evaluate (bounded "argument index out of bounds" (count-1) n)
  bytes <- peekElemOff argv (i+1) >>= B.packCString
  evaluate (fromUtf8 bytes)
write :: H.Handle -> String -> IO ()
write handle text = ioErrorAs "IO error: output failed" $ do
  B.hPut handle (utf8 text)
  H.hFlush handle
  pure ()
v_putStr, v_putStrLn, v_putErr :: String -> IO ()
v_putStr = write H.stdout
v_putStrLn s = write H.stdout (v_concatString s (literal "\n"))
v_putErr = write H.stderr
v_printInt :: Int -> IO ()
v_printInt = v_putStrLn . v_showInt
v_getContents :: IO String
-- The native operation consumes stdin without taking ownership of the handle.
-- ByteString.getContents would close it, changing subsequent EOF operations.
v_getContents = ioErrorAs "IO error: input failed" (readChunks [] >>= evaluate . fromUtf8)
  where readChunks chunks = do
          chunk <- B.hGetSome H.stdin 32768
          if B.null chunk then pure (B.concat (reverse chunks)) else readChunks (chunk:chunks)
v_getLine :: IO String
v_getLine = ioErrorAs "IO error: getLine reached EOF or failed" $ do
  end <- H.hIsEOF H.stdin
  if end then throwIO (HostError "IO error: getLine reached EOF or failed") else B.hGetLine H.stdin >>= evaluate . fromUtf8
v_exitWith :: Int -> IO a
v_exitWith n = do
  i <- evaluate (bounded "exit status must be between 0 and 255" 255 n)
  X.exitWith (if i==0 then X.ExitSuccess else X.ExitFailure i)

-- Keep native primitive type identities distinct even when two host storage
-- representations coincide. The facade exports these types abstractly.
-- Int cells are strict machine values. Keep the immutable length with unboxed
-- storage, so hot checksum/index loops do not fetch boxed-array bounds or
-- allocate a box for each stored word. Primitive demand order stays explicit.
data IntArray = IntArray !P.Int !(A.IOUArray P.Int Int)
newtype DoubleArray = DoubleArray (A.IOArray P.Int Double)
-- The fixed length and private storage share one owner. File and digest
-- adapters take snapshots in bulk before calling out to the host.
data ByteArray = ByteArray !P.Int !(A.IOUArray P.Int Word8)
-- Scalar operations use GC-managed array primops. The backing bytes stay
-- pinned for bulk snapshots/FFI, with their owner live across each pointer
-- use. An individual cell needs no foreign-pointer lifetime wrapper.
newByteStorage :: P.Int -> IO (A.IOUArray P.Int Word8)
newByteStorage size = case max 1 size of
  G.I# allocated -> IO $ \world -> case G.newPinnedByteArray# allocated world of
    (# next, bytes #) -> (# next, AI.IOUArray (AB.STUArray 0 (size-1) size bytes) #)
withByteStorage :: A.IOUArray P.Int Word8 -> (Ptr Word8 -> IO a) -> IO a
withByteStorage storage@(AI.IOUArray (AB.STUArray _ _ _ bytes)) action =
  IO $ \world -> G.keepAlive# storage world $ \next ->
    case action (Ptr (G.mutableByteArrayContents# bytes)) of IO run -> run next
newArray :: Int -> a -> IO (A.IOArray P.Int a)
newArray n initial = do
  size <- evaluate (bounded "invalid array length" (9223372036854775807 `quot` 8) n)
  value <- evaluate initial
  A.newArray (0,size-1) value
index :: A.IOArray P.Int a -> Int -> IO P.Int
index array n = do
  (_,hi) <- A.getBounds array
  evaluate (stIndex (fromIntegral hi + 1) n)
readArray :: A.IOArray P.Int a -> Int -> IO a
readArray array n = index array n >>= AB.unsafeRead array
writeArray :: A.IOArray P.Int a -> Int -> a -> IO ()
writeArray array n value = do
  i <- index array n
  x <- evaluate value
  AB.unsafeWrite array i x
  pure ()
lengthArray :: A.IOArray P.Int a -> IO Int
lengthArray array = do { (_,hi) <- A.getBounds array; pure (fromIntegral hi+1) }
v_newIntArray :: Int -> Int -> IO IntArray
v_newIntArray n x = do
  size <- evaluate (bounded "invalid array length" (9223372036854775807 `quot` 8) n)
  value <- evaluate x
  cells <- A.newArray (0,size-1) value
  pure (IntArray size cells)
v_newDoubleArray :: Int -> Double -> IO DoubleArray
v_newDoubleArray n x = DoubleArray <$> newArray n x
v_newByteArray :: Int -> Int -> IO ByteArray
v_newByteArray n x = do
  size <- evaluate (bounded "invalid array length" (9223372036854775807 `quot` 8) n)
  value <- evaluate (fromIntegral (bounded "byte value must be between 0 and 255" 255 x) :: Word8)
  storage <- newByteStorage size
  withByteStorage storage $ \pointer -> fillBytes pointer value size
  pure (ByteArray size storage)
v_readIntArray :: IntArray -> Int -> IO Int
v_readIntArray array n = do
  IntArray size cells <- evaluate array
  i <- evaluate (stIndex (fromIntegral size) n)
  AB.unsafeRead cells i
v_readDoubleArray :: DoubleArray -> Int -> IO Double
v_readDoubleArray (DoubleArray a) = readArray a
v_readByteArray :: ByteArray -> Int -> IO Int
v_readByteArray array n = do
  ByteArray size storage <- evaluate array
  if (fromIntegral n :: Word64) >= fromIntegral size
    then throwIO (HostError "array index out of bounds")
    else fromIntegral <$> AB.unsafeRead storage (fromIntegral n)
v_writeIntArray :: IntArray -> Int -> Int -> IO ()
v_writeIntArray array n value = do
  IntArray size cells <- evaluate array
  i <- evaluate (stIndex (fromIntegral size) n)
  x <- evaluate value
  AB.unsafeWrite cells i x
v_writeDoubleArray :: DoubleArray -> Int -> Double -> IO ()
v_writeDoubleArray (DoubleArray a) = writeArray a
v_writeByteArray :: ByteArray -> Int -> Int -> IO ()
v_writeByteArray array n x = do
  ByteArray size storage <- evaluate array
  -- Size fits the host index. Test it before demanding the byte, keeping
  -- both checks in the action while passing unboxed values to the store.
  if (fromIntegral n :: Word64) >= fromIntegral size
    then throwIO (HostError "array index out of bounds")
    else if (fromIntegral x :: Word64) > 255
      then throwIO (HostError "byte value must be between 0 and 255")
      else AB.unsafeWrite storage (fromIntegral n) (fromIntegral x)
v_lengthIntArray :: IntArray -> IO Int
v_lengthIntArray array = do
  IntArray size _ <- evaluate array
  pure (fromIntegral size)
v_lengthDoubleArray :: DoubleArray -> IO Int
v_lengthDoubleArray (DoubleArray a) = lengthArray a
v_lengthByteArray :: ByteArray -> IO Int
v_lengthByteArray array = do
  ByteArray size _ <- evaluate array
  pure (fromIntegral size)
bytesArray :: B.ByteString -> IO ByteArray
-- The callback reads exactly size bytes and retains no source pointer. Borrow
-- the immutable input while making the independent mutable copy; a temporary
-- NUL-terminated copy would duplicate this work and is not needed here.
bytesArray bytes = BU.unsafeUseAsCStringLen bytes $ \(pointer,size) -> copyByteArray (castPtr pointer) size
copyByteArray :: Ptr Word8 -> P.Int -> IO ByteArray
copyByteArray input size = do
  storage <- newByteStorage size
  if size == 0 then pure () else withByteStorage storage $ \pointer -> copyBytes pointer input size
  pure (ByteArray size storage)
v_byteArrayFromString :: String -> IO ByteArray
v_byteArrayFromString value = do
  -- The host text already contains valid UTF-8. Copy its exact slice once
  -- into independent mutable storage, including embedded zero bytes.
  text <- evaluate (stringText value)
  case text of
    TI.Text (TA.ByteArray source) (G.I# offset#) size@(G.I# length#) -> do
      storage@(AI.IOUArray (AB.STUArray _ _ _ target)) <- newByteStorage size
      IO $ \world -> case G.copyByteArray# source offset# target 0# length# world of
        next -> (# next, ByteArray size storage #)
v_getByteLine :: IO ByteArray
v_getByteLine = ioErrorAs "IO error: byte input failed" $ do
  bytes <- readByteLine []
  bytesArray (B.pack (reverse bytes))
  where readByteLine acc = do
          one <- B.hGet H.stdin 1
          if B.null one then pure acc else
            let b=B.head one in if b==10 then pure (b:acc) else readByteLine (b:acc)
v_putBytes :: ByteArray -> Int -> Int -> IO ()
v_putBytes array start count = do
  ByteArray size storage <- evaluate array
  i <- evaluate (bounded "byte slice out of bounds" (fromIntegral size) start)
  n <- evaluate (bounded "byte slice out of bounds" (fromIntegral size-start) count)
  bytes <- withByteStorage storage $ \pointer -> B.packCStringLen (castBytePointer pointer `plusPtr` i,n)
  ioErrorAs "IO error: output failed" (B.hPut H.stdout bytes >> H.hFlush H.stdout)
-- The primitive owns evaluated Int64 keys/values. Machine IntMap is lossless
-- on 64-bit hosts; retain full keys on narrower hosts instead of truncating.
#if WORD_SIZE_IN_BITS >= 64 && !defined(MLF_TEST_NARROW_INT_TABLE)
type IntTable = IORef (M.IntMap Int)
intTableKey :: Int -> P.Int
intTableKey = fromIntegral
#else
type IntTable = IORef (M.Map Int Int)
intTableKey :: Int -> Int
intTableKey = id
#endif
v_newIntTable :: IO IntTable
v_newIntTable = newIORef M.empty
v_readIntTable :: IntTable -> Int -> IO Int
v_readIntTable table key = do
  values <- readIORef table
  k <- evaluate key
  pure (M.findWithDefault 0 (intTableKey k) values)
v_writeIntTable :: IntTable -> Int -> Int -> IO ()
v_writeIntTable table key value = do
  values <- readIORef table
  k <- evaluate key
  x <- evaluate value
  writeIORef table (M.insert (intTableKey k) x values)
  pure ()

runEntry :: IO () -> IO ()
runEntry entry = ((entry >> pure ()) `finally` c_shutdown)
  `catch` (\(HostError message) -> do
    B.hPut H.stderr (utf8 (literal ("Runtime: "++message++"\n")))
    H.hFlush H.stderr
    X.exitFailure)


foreign import ccall safe "mlf_ghc_read_byte_file" c_readByteFile :: CString -> CSize -> Int64 -> Ptr (Ptr Word8) -> Ptr CSize -> IO CString
foreign import ccall safe "mlf_ghc_write_byte_file" c_writeByteFile :: CString -> CSize -> Ptr Word8 -> CSize -> IO CString
castBytePointer :: Ptr Word8 -> CString
castBytePointer = castPtr
withByteSnapshot :: ByteArray -> (Ptr Word8 -> IO a) -> IO a
withByteSnapshot (ByteArray size storage) action = bracket (mallocBytes (max 1 size)) free $ \pointer -> do
  withByteStorage storage $ \source -> copyBytes pointer source size
  action pointer
-- These two primitives return ordinary diagnostics, not HostError. Mask the
-- ownership handoff from the safe FFI just like host(), retaining cancellation
-- cleanup. They intentionally do not catch allocation failure or language panic.
v_readByteFileOrError :: String -> Int -> IO (String, ByteArray)
v_readByteFileOrError name limit = mask_ $
  B.useAsCStringLen (utf8 name) $ \(pathBytes,pathLength) -> do
    bound <- evaluate limit
    -- Array lengths use host Int, including on 32-bit GHC.
    -- Keep path-NUL priority over an invalid size, as in the shared C core.
    if bound > fromIntegral (maxBound :: P.Int) then do
      array <- bytesArray B.empty
      pure (literal (if '\0' `elem` unpack name then "file path contains NUL"
                     else "invalid byte file limit"), array)
    else alloca $ \out -> alloca $ \size -> do
      errorPointer <- c_readByteFile pathBytes (fromIntegral pathLength) bound out size
      bytes <- peek out
      count <- peek size
      bracket (pure bytes) free $ \owned -> do
        message <- B.packCString errorPointer >>= evaluate . fromUtf8
        array <- if owned == nullPtr then bytesArray B.empty
                 else copyByteArray owned (fromIntegral count)
        pure (message,array)
v_writeByteFileOrError :: String -> ByteArray -> IO String
v_writeByteFileOrError name array =
  if '\0' `elem` unpack name then pure (literal "file path contains NUL") else
  do
    ByteArray size _ <- evaluate array
    withByteSnapshot array $ \bytes ->
        B.useAsCStringLen (utf8 name) $ \(pathBytes,pathLength) -> do
          message <- c_writeByteFile pathBytes (fromIntegral pathLength) bytes (fromIntegral size)
          B.packCString message >>= evaluate . fromUtf8

-- The C adapter serializes the private table across safe and unsafe
-- calls. Evaluate operands before entering C. Mask ownership transfers
-- until the token is returned or the malloc buffer is under bracket.
byteMessage :: IO CString -> IO String
byteMessage call = call >>= B.packCString >>= evaluate . fromUtf8

byteNumber :: (Ptr Int64 -> IO CString) -> IO (String,Int)
byteNumber call = alloca $ \out -> do
  message <- byteMessage (call out)
  n <- peek out
  pure (message,n)

-- The FFI transfers a malloc buffer (or NULL on error), never a heap pointer.
byteOutput :: (Ptr (Ptr Word8) -> Ptr CSize -> IO CString) -> IO (String,ByteArray)
byteOutput call = alloca $ \out -> alloca $ \len -> mask_ $ do
  err <- call out len
  bracket (peek out) free $ \bytes -> do
    message <- byteMessage (pure err)
    size <- peek len
    array <- copyByteArray bytes (fromIntegral size)
    pure (message,array)

foreign import ccall safe "mlf_bytes_reader" c_reader :: CString -> CSize -> Int64 -> Ptr Int64 -> Ptr Int64 -> IO CString
foreign import ccall safe "mlf_bytes_range" c_range :: Int64 -> Int64 -> Int64 -> Ptr (Ptr Word8) -> Ptr CSize -> IO CString
foreign import ccall safe "mlf_bytes_writer" c_writer :: CString -> CSize -> Ptr Int64 -> IO CString
foreign import ccall safe "mlf_bytes_close" c_closeBytes :: Int64 -> IO CString
foreign import ccall safe "mlf_bytes_sha_start" c_shaStart :: Ptr Int64 -> IO CString
foreign import ccall safe "mlf_bytes_sha_finish" c_shaFinish :: Int64 -> CString -> IO CString
foreign import ccall safe "mlf_bytes_sha_abort" c_shaAbort :: Int64 -> IO ()
foreign import ccall safe "mlf_bytes_new_buffer" c_newBuffer :: Int64 -> Int64 -> Ptr Int64 -> IO CString
foreign import ccall unsafe "mlf_bytes_u8" c_u8 :: Int64 -> Int64 -> IO ()
foreign import ccall unsafe "mlf_bytes_varint" c_varInt :: Int64 -> Int64 -> IO ()
foreign import ccall unsafe "mlf_bytes_utf8_slice" c_utf8 :: Int64 -> G.ByteArray# -> CSize -> CSize -> IO ()
foreign import ccall safe "mlf_bytes_length" c_bufLength :: Int64 -> Ptr Int64 -> IO CString
foreign import ccall safe "mlf_bytes_finish" c_finish :: Int64 -> Ptr (Ptr Word8) -> Ptr CSize -> IO CString
foreign import ccall safe "mlf_bytes_abort" c_bufAbort :: Int64 -> IO ()
foreign import ccall safe "mlf_bytes_feed_buffer" c_feedBuffer :: Int64 -> Int64 -> IO CString
foreign import ccall safe "mlf_bytes_write_buffer" c_writeBuffer :: Int64 -> Int64 -> IO CString
foreign import ccall safe "mlf_bytes_copy" c_copySlice :: Ptr Word8 -> CSize -> Int64 -> Ptr Word8 -> CSize -> Int64 -> Int64 -> IO CString
type ByteSliceCall a = Int64 -> Ptr Word8 -> CSize -> Int64 -> Int64 -> IO a
foreign import ccall safe "mlf_bytes_write" c_writeSlice :: ByteSliceCall CString
foreign import ccall safe "mlf_bytes_feed" c_feedSlice :: ByteSliceCall CString
foreign import ccall unsafe "mlf_bytes_append" c_appendSlice :: Int64 -> G.MutableByteArray# G.RealWorld -> CSize -> Int64 -> Int64 -> IO ()

v_openByteReaderOrError :: String -> Int -> IO (String,(Int,Int))
v_openByteReaderOrError name limit =
  B.useAsCStringLen (utf8 name) $ \(path,n) -> do
    bound <- evaluate limit
    alloca $ \out -> alloca $ \size -> mask_ $ do
      message <- byteMessage (c_reader path (fromIntegral n) bound out size)
      h <- peek out
      bytes <- peek size
      pure (message,(h,bytes))

v_readByteRangeOrError :: Int -> Int -> Int -> IO (String,ByteArray)
v_readByteRangeOrError reader offset count = do
  h <- evaluate reader
  i <- evaluate offset
  n <- evaluate count
  byteOutput (c_range h i n)

v_openByteWriterOrError :: String -> IO (String,Int)
v_openByteWriterOrError name =
  B.useAsCStringLen (utf8 name) $ \(path,n) -> mask_ $ byteNumber (c_writer path (fromIntegral n))

byteSlice :: ByteSliceCall a -> Int -> ByteArray -> (Int,Int) -> IO a
byteSlice call handle array slice = do
  h <- evaluate handle
  ByteArray size storage <- evaluate array
  (offset,count) <- evaluate slice
  i <- evaluate offset
  n <- evaluate count
  withByteStorage storage $ \p -> call h p (fromIntegral size) i n

v_writeByteSliceOrError, v_sha256FeedOrError :: Int -> ByteArray -> (Int,Int) -> IO String
v_writeByteSliceOrError h a s = byteMessage (byteSlice c_writeSlice h a s)
v_sha256FeedOrError h a s = byteMessage (byteSlice c_feedSlice h a s)

v_byteBufPutSlice :: Int -> ByteArray -> (Int,Int) -> IO ()
{-# INLINE v_byteBufPutSlice #-}
v_byteBufPutSlice handle array slice = do
  h <- evaluate handle
  ByteArray size (AI.IOUArray (AB.STUArray _ _ _ bytes)) <- evaluate array
  (offset,count) <- evaluate slice
  i <- evaluate offset
  n <- evaluate count
  c_appendSlice h bytes (fromIntegral size) i n

v_closeByteHandleOrError :: Int -> IO String
v_closeByteHandleOrError handle = do
  h <- evaluate handle
  byteMessage (c_closeBytes h)

v_sha256StartOrError :: IO (String,Int)
v_sha256StartOrError = mask_ $ byteNumber c_shaStart

v_sha256FinishOrError :: Int -> IO (String,String)
v_sha256FinishOrError handle = do
  h <- evaluate handle
  allocaBytes 65 $ \hex -> do
    message <- byteMessage (c_shaFinish h hex)
    digest <- byteMessage (pure hex)
    pure (message,digest)

v_sha256Abort, v_byteBufAbort :: Int -> IO ()
v_sha256Abort handle = evaluate handle >>= c_shaAbort
v_byteBufAbort handle = evaluate handle >>= c_bufAbort

v_newByteBufOrError :: Int -> Int -> IO (String,Int)
v_newByteBufOrError initial limit = do
  n <- evaluate initial
  bound <- evaluate limit
  mask_ $ byteNumber (c_newBuffer n bound)

{-# INLINE byteBinary #-}
byteBinary :: (Int64 -> Int64 -> IO a) -> Int -> Int -> IO a
byteBinary call first second = do
  a <- evaluate first
  b <- evaluate second
  call a b

v_byteBufPutU8, v_byteBufPutVarInt :: Int -> Int -> IO ()
{-# INLINE v_byteBufPutU8 #-}
v_byteBufPutU8 = byteBinary c_u8
{-# INLINE v_byteBufPutVarInt #-}
v_byteBufPutVarInt = byteBinary c_varInt

v_sha256FeedByteBufOrError, v_writeByteBufOrError :: Int -> Int -> IO String
v_sha256FeedByteBufOrError h b = byteMessage (byteBinary c_feedBuffer h b)
v_writeByteBufOrError h b = byteMessage (byteBinary c_writeBuffer h b)

v_byteBufPutUtf8 :: Int -> String -> IO ()
{-# INLINE v_byteBufPutUtf8 #-}
v_byteBufPutUtf8 handle text = do
  h <- evaluate handle
  TI.Text (TA.ByteArray bytes) off len <- evaluate (stringText text)
  -- No GC or callbacks during unsafe FFI. Pass the backing UTF-8 bytes
  -- directly, including embedded NUL and nonzero offsets into movable Text.
  let size = G.I# (G.sizeofByteArray# bytes)
      start = if off < 0 || len < 0 || off > size - len then maxBound else fromIntegral off
  c_utf8 h bytes start (fromIntegral len)

v_byteBufLengthOrError :: Int -> IO (String,Int)
v_byteBufLengthOrError handle = evaluate handle >>= byteNumber . c_bufLength

v_byteBufFinishOrError :: Int -> IO (String,ByteArray)
v_byteBufFinishOrError handle = evaluate handle >>= byteOutput . c_finish

v_copyByteArraySliceOrError :: (ByteArray,Int) -> (ByteArray,Int) -> Int -> IO String
v_copyByteArraySliceOrError dst src count = do
  (target,dstStart) <- evaluate dst
  ByteArray dn ds <- evaluate target
  i <- evaluate dstStart
  (source,srcStart) <- evaluate src
  ByteArray sn ss <- evaluate source
  j <- evaluate srcStart
  n <- evaluate count
  withByteStorage ds $ \d -> withByteStorage ss $ \s ->
    byteMessage (c_copySlice d (fromIntegral dn) i s (fromIntegral sn) j n)

foreign import ccall safe "mlf_gpu_device_new" c_gpuDeviceNew :: Int64 -> Ptr Int64 -> IO CString
foreign import ccall safe "mlf_gpu_buffer" c_gpuBuffer :: Int64 -> Int64 -> Ptr Word8 -> CSize -> Int64 -> Int64 -> Ptr Int64 -> IO CString
foreign import ccall safe "mlf_gpu_texture" c_gpuTexture :: Int64 -> Int64 -> Int64 -> Int64 -> Int64 -> Int64 -> Ptr Word8 -> CSize -> Int64 -> Ptr Int64 -> IO CString
foreign import ccall safe "mlf_gpu_pipeline" c_gpuPipeline :: Int64 -> CString -> CSize -> CString -> CSize -> Ptr Int64 -> IO CString
foreign import ccall safe "mlf_gpu_submit_graph" c_gpuSubmitGraph :: Int64 -> Ptr Word8 -> CSize -> Int64 -> Ptr CDouble -> IO CString
foreign import ccall safe "mlf_gpu_release" c_gpuRelease :: Int64 -> Int64 -> IO CString
foreign import ccall safe "mlf_gpu_decode_image_rgba" c_gpuDecodeImage :: Ptr Word8 -> CSize -> Int64 -> Int64 -> Int64 -> Ptr Int64 -> Ptr Int64 -> Ptr (Ptr Word8) -> Ptr CSize -> IO CString

v_gpuDeviceNewOrError :: Int -> IO (String,Int)
v_gpuDeviceNewOrError flags = do
  f <- evaluate flags
  mask_ $ byteNumber (c_gpuDeviceNew f)

v_gpuBufferOrError :: (Int,Int) -> (ByteArray,Int) -> Int -> IO (String,Int)
v_gpuBufferOrError devSlot arrOff byteLen = do
  (dev0,slot0) <- evaluate devSlot
  dev <- evaluate dev0
  slot <- evaluate slot0
  (arr0,off0) <- evaluate arrOff
  ByteArray sz storage <- evaluate arr0
  off <- evaluate off0
  blen <- evaluate byteLen
  withByteStorage storage $ \ptr ->
    mask_ $ byteNumber (c_gpuBuffer dev slot ptr (fromIntegral sz) off blen)

v_gpuTextureOrError :: (Int,Int) -> ((Int,Int),(Int,Int)) -> (ByteArray,Int) -> IO (String,Int)
v_gpuTextureOrError devSlot dimsFmt arrOff = do
  (dev0,slot0) <- evaluate devSlot
  dev <- evaluate dev0
  slot <- evaluate slot0
  (wh0,df0) <- evaluate dimsFmt
  (w0,h0) <- evaluate wh0
  w <- evaluate w0
  h <- evaluate h0
  (d0,fmt0) <- evaluate df0
  d <- evaluate d0
  fmt <- evaluate fmt0
  (arr0,off0) <- evaluate arrOff
  ByteArray sz storage <- evaluate arr0
  off <- evaluate off0
  withByteStorage storage $ \ptr ->
    mask_ $ byteNumber (c_gpuTexture dev slot w h d fmt ptr (fromIntegral sz) off)

v_gpuPipelineOrError :: Int -> String -> String -> IO (String,Int)
v_gpuPipelineOrError devHandle mslSrc entryName = do
  dev <- evaluate devHandle
  B.useAsCStringLen (utf8 mslSrc) $ \(pMsl,nMsl) ->
    B.useAsCStringLen (utf8 entryName) $ \(pEnt,nEnt) ->
      mask_ $ byteNumber (c_gpuPipeline dev pMsl (fromIntegral nMsl) pEnt (fromIntegral nEnt))

v_gpuSubmitGraphOrError :: Int -> ByteArray -> Int -> IO (String,Double)
v_gpuSubmitGraphOrError devHandle cmdArr cmdLen = do
  dev <- evaluate devHandle
  ByteArray sz storage <- evaluate cmdArr
  clen <- evaluate cmdLen
  withByteStorage storage $ \ptr ->
    alloca $ \outMs -> mask_ $ do
      msg <- byteMessage (c_gpuSubmitGraph dev ptr (fromIntegral sz) clen outMs)
      ms <- peek outMs
      pure (msg, realToFrac ms)

v_gpuReleaseOrError :: Int -> Int -> IO String
v_gpuReleaseOrError devHandle target = do
  dev <- evaluate devHandle
  tgt <- evaluate target
  byteMessage (c_gpuRelease dev tgt)

v_decodeImageRgbaOrError :: (ByteArray,(Int,Int)) -> Int -> IO (String,((Int,Int),ByteArray))
v_decodeImageRgbaOrError slice fmtArg = do
  (arr0,range0) <- evaluate slice
  ByteArray sz storage <- evaluate arr0
  (off0,len0) <- evaluate range0
  off <- evaluate off0
  blen <- evaluate len0
  fmt <- evaluate fmtArg
  withByteStorage storage $ \ptr ->
    alloca $ \outW -> alloca $ \outH -> alloca $ \outPix -> alloca $ \outBytes -> mask_ $ do
      err <- c_gpuDecodeImage ptr (fromIntegral sz) off blen fmt outW outH outPix outBytes
      bracket (peek outPix) free $ \pix -> do
        msg <- byteMessage (pure err)
        w <- peek outW
        h <- peek outH
        nbytes <- peek outBytes
        decoded <- if pix == nullPtr then bytesArray B.empty else copyByteArray pix (fromIntegral nbytes)
        pure (msg, ((w, h), decoded))

foreign import ccall safe "mlf_ghc_byte_array_digest" c_byteArrayDigest :: Ptr Word8 -> CSize -> CString -> IO ()
foreign import ccall safe "mlf_ghc_byte_array_equal" c_byteArrayEqual :: Ptr Word8 -> Ptr Word8 -> CSize -> IO CInt
-- Borrow both pinned owners without copying. The IO boundary preserves
-- mutations made after construction of the action; operands are demanded
-- left to right even when their lengths differ. As with CRC, callers must
-- synchronize concurrent writes if they need a stable snapshot.
v_byteArrayEqual :: ByteArray -> ByteArray -> IO Bool
v_byteArrayEqual left right = do
  ByteArray leftSize leftCells <- evaluate left
  ByteArray rightSize rightCells <- evaluate right
  if leftSize /= rightSize then pure False else
    withByteStorage leftCells $ \a ->
      withByteStorage rightCells $ \b ->
        (/= 0) <$> c_byteArrayEqual a b (fromIntegral leftSize)

v_byteArrayDigest :: ByteArray -> IO String
v_byteArrayDigest array = do
  ByteArray size _ <- evaluate array
  withByteSnapshot array $ \bytes -> digestBytes bytes size

digestBytes :: Ptr Word8 -> P.Int -> IO String
digestBytes bytes size = bracket (mallocBytes 65) free $ \digest -> do
  c_byteArrayDigest bytes (fromIntegral size) digest
  B.packCStringLen (digest,64) >>= evaluate . fromUtf8

-- The portable expression creates a private byte array solely to hash it.
-- Borrow immutable pinned text for the safe call. For a movable slice,
-- text's scoped pointer adapter supplies a pinned copy of the exact bytes.
digestString :: String -> IO String
digestString value = do
  text <- evaluate (stringText value)
  case text of
    TI.Text (TA.ByteArray source) offset size
      | G.isTrue# (G.isByteArrayPinned# source) ->
          IO $ \world -> G.keepAlive# text world $ \next ->
            case digestBytes (Ptr (G.byteArrayContents# source) `plusPtr` offset) size of
              IO run -> run next
      | otherwise -> TF.useAsPtr text $ \bytes _ -> digestBytes bytes size

-- Expose the ordered primitive actions to hot codec loops. Bounds and value
-- checks remain in the inlined body, including the IO demand boundaries.
{-# INLINE v_readIntArray #-}
{-# INLINE v_writeIntArray #-}
{-# INLINE v_lengthIntArray #-}
{-# INLINE v_readByteArray #-}
{-# INLINE v_writeByteArray #-}
{-# INLINE v_lengthByteArray #-}

-- Array and range arguments are forced in that order when the action runs.
-- The pinned owner stays alive across the read-only call, including a safe-FFI GC.
foreign import ccall safe "mlf_ghc_byte_array_crc32" c_byteArrayCRC32 :: Ptr Word8 -> CSize -> CSize -> CSize -> IO Word32
v_byteArrayCRC32 :: ByteArray -> Int -> Int -> IO Int
v_byteArrayCRC32 array zeroStart zeroCount = do
  ByteArray size cells <- evaluate array
  start <- evaluate (bounded "invalid CRC zero range" (fromIntegral size) zeroStart)
  count <- evaluate (bounded "invalid CRC zero range" (fromIntegral (size-start)) zeroCount)
  withByteStorage cells $ \bytes ->
    fromIntegral <$> c_byteArrayCRC32 bytes (fromIntegral size) (fromIntegral start) (fromIntegral count)
