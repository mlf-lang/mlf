{-# LANGUAGE NoImplicitPrelude, RankNTypes, KindSignatures, ConstraintKinds #-}
-- GHC implementation of the stable native MLF.Primitive boundary.
-- Compiler algorithms import only this module, never MLF.Host.*.
-- Ordinary Haskell syntax uses the standard class identities and desugaring.
-- Only value representations and primitive operations are host adaptations.
module MLF.Primitive
  ( Int, Integer, Bool(..), Double, Char, IO, IOError, String, ST, STArray, IOWorld, Ordering(..), Functor(..), Applicative(..), Monad(..), MonadFail(..), IsString(..), Eq(..), Ord(compare), Show(show, showList), IntArray, DoubleArray, ByteArray, IntTable, AsyncScope, Completion, AsyncSubscription
  , HasCallStack, CallStack, callStack, prettyCallStack
  , textToChars, textFromChars, charCode, charFromCode
  , userError, ioError, catchIOError, ioeGetErrorString
  , ioReturn, ioBind, putStr, putStrLn, getLine, printInt, concatString, concatStringList, packStringFields
  , showInt, addInt, subInt, eqInt, ltInt, eqString, ifThenElse
  , mulInt, quotInt, remInt, readInt, addDouble, subDouble, mulDouble
  , divDouble, sqrtDouble, sinDouble, cosDouble, atan2Double, expDouble, eqDouble, ltDouble, intToDouble, formatDouble, newIntArray
  , readIntArray, writeIntArray, lengthIntArray, newDoubleArray, readDoubleArray, writeDoubleArray, lengthDoubleArray
  , newByteArray, readByteArray, writeByteArray, lengthByteArray, byteArrayFromString, putBytes, getByteLine
  , newIntTable, readIntTable, writeIntTable, andInt, stringLength, stringUtf8Length, stringCodeAt, stringSlice
  , stringFromCode, compareString, readDouble, doubleToBits, doubleFromBits, seq, panic
  , readByteFileOrError, writeByteFileOrError, byteArrayDigest, byteArrayCRC32, byteArrayEqual
  , openByteReaderOrError, readByteRangeOrError, openByteWriterOrError
  , writeByteSliceOrError, closeByteHandleOrError, sha256StartOrError
  , sha256FeedOrError, sha256FeedByteBufOrError, sha256FinishOrError
  , sha256Abort, newByteBufOrError, byteBufPutU8
  , byteBufPutVarInt, byteBufPutUtf8, byteBufPutSlice
  , byteBufLengthOrError, byteBufFinishOrError, byteBufAbort
  , writeByteBufOrError, copyByteArraySliceOrError
  , gpuQuote, gpuDeviceNewOrError, gpuBufferOrError, gpuTextureOrError
  , gpuPipelineOrError, gpuSubmitGraphOrError, gpuReleaseOrError, decodeImageRgbaOrError
  , readFile, writeFile, fileExists, canonicalPath, getArgCount, getArg, putErr
  , exitWith, getExecutablePath, getContents, stReturn, stBind, runST, stToIO, newSTArray
  , readSTArray, writeSTArray, lengthSTArray, freezeSTArray, getEnv, setEnv, unsetEnv, runProcess
  , listDirectory, directoryExists, fileDigest, acquireFileLock, releaseFileLock, processSupervisor, asyncScopeNew
  , asyncScopeClose, asyncNewCompletion, asyncResolveCompletion, asyncReadCompletion, asyncSubscribeCompletion, asyncSubscriptionStatus, asyncCancelSubscription
  , asyncStep, asyncEnqueue, asyncDelay, asyncWait
  , orInt, xorInt, shiftLInt, shiftRInt, unsignedShiftRInt, countLeadingZerosInt, countTrailingZerosInt, popCountInt, intToInteger, integerToInt, addInteger, subInteger, mulInteger, quotInteger, remInteger, eqInteger, ltInteger, showInteger, readInteger, integerToDouble, unsignedLtInt
  , implementationHost, bind, negate, otherwise
  , ($), (+), (-), (*), (/), (%), (<), (<=), (>), (>=), (++), (&&), (||)
  ) where

import qualified Prelude as P
import Prelude (Ordering(..), Functor(..), Applicative(..), Monad(..), Eq(..), Ord(compare), Show(show, showList), Char, IOError, ($))
import Control.Monad.Fail (MonadFail(..))
import qualified Control.Monad.ST as HostST
import GHC.Exts (RealWorld)
import Data.String (IsString(..))
import GHC.Stack (HasCallStack, CallStack, callStack, prettyCallStack)
import System.IO.Error (ioError)
import MLF.Host.Base (Int, Integer, Bool(..), Double, IO, String, ST, STArray)
import MLF.Host.IO (IntArray, DoubleArray, ByteArray, IntTable)
import MLF.Host.Async (AsyncScope, Completion, AsyncSubscription)
import qualified MLF.Host.Base as Base
import qualified MLF.Host.IO as IO
import qualified MLF.Host.Async as Async

-- The standard classes above are imported unchanged, including the pinned
-- MonadFail/ioError HasCallStack constraints and GHC.Stack public identities.
textToChars :: String -> [Char]
textToChars = Base.v_textToChars
textFromChars :: [Char] -> String
textFromChars = Base.v_textFromChars
charCode :: Char -> Int
charCode = Base.v_charCode
charFromCode :: Int -> Char
charFromCode = Base.v_charFromCode
userError :: [Char] -> IOError
userError = IO.v_userError
catchIOError :: IO a -> (IOError -> IO a) -> IO a
catchIOError = IO.v_catchIOError
ioeGetErrorString :: IOError -> [Char]
ioeGetErrorString = IO.v_ioeGetErrorString

ioReturn :: a -> IO a
ioReturn = Base.v_ioReturn

ioBind :: IO a -> (a -> IO b) -> IO b
ioBind = Base.v_ioBind
{-# INLINE [1] ioBind #-}

putStr :: String -> IO ()
putStr = IO.v_putStr

putStrLn :: String -> IO ()
putStrLn = IO.v_putStrLn

getLine :: IO String
getLine = IO.v_getLine

printInt :: Int -> IO ()
printInt = IO.v_printInt

concatString :: String -> String -> String
concatString = Base.v_concatString

concatStringList :: [String] -> String
concatStringList = Base.v_concatStringList
packStringFields :: [String] -> String
packStringFields = Base.v_packStringFields

showInt :: Int -> String
showInt = Base.v_showInt

addInt :: Int -> Int -> Int
addInt = Base.v_addInt
{-# INLINE addInt #-}

subInt :: Int -> Int -> Int
subInt = Base.v_subInt

eqInt :: Int -> Int -> Bool
eqInt = Base.v_eqInt

ltInt :: Int -> Int -> Bool
ltInt = Base.v_ltInt

eqString :: String -> String -> Bool
eqString = Base.v_eqString

ifThenElse :: Bool -> a -> a -> a
ifThenElse = Base.v_ifThenElse

mulInt :: Int -> Int -> Int
mulInt = Base.v_mulInt
{-# INLINE mulInt #-}

quotInt :: Int -> Int -> Int
quotInt = Base.v_quotInt

remInt :: Int -> Int -> Int
remInt = Base.v_remInt
{-# INLINE remInt #-}

readInt :: String -> Int
readInt = Base.v_readInt

addDouble :: Double -> Double -> Double
addDouble = Base.v_addDouble

subDouble :: Double -> Double -> Double
subDouble = Base.v_subDouble

mulDouble :: Double -> Double -> Double
mulDouble = Base.v_mulDouble

divDouble :: Double -> Double -> Double
divDouble = Base.v_divDouble

sqrtDouble :: Double -> Double
sqrtDouble = Base.v_sqrtDouble

sinDouble :: Double -> Double
sinDouble = Base.v_sinDouble

cosDouble :: Double -> Double
cosDouble = Base.v_cosDouble

atan2Double :: Double -> Double -> Double
atan2Double = Base.v_atan2Double

expDouble :: Double -> Double
expDouble = Base.v_expDouble

eqDouble :: Double -> Double -> Bool
eqDouble = Base.v_eqDouble

ltDouble :: Double -> Double -> Bool
ltDouble = Base.v_ltDouble

intToDouble :: Int -> Double
intToDouble = Base.v_intToDouble

formatDouble :: Int -> Double -> String
formatDouble = Base.v_formatDouble

newIntArray :: Int -> Int -> IO IntArray
newIntArray = IO.v_newIntArray

readIntArray :: IntArray -> Int -> IO Int
readIntArray = IO.v_readIntArray

writeIntArray :: IntArray -> Int -> Int -> IO ()
writeIntArray = IO.v_writeIntArray

lengthIntArray :: IntArray -> IO Int
lengthIntArray = IO.v_lengthIntArray

newDoubleArray :: Int -> Double -> IO DoubleArray
newDoubleArray = IO.v_newDoubleArray

readDoubleArray :: DoubleArray -> Int -> IO Double
readDoubleArray = IO.v_readDoubleArray

writeDoubleArray :: DoubleArray -> Int -> Double -> IO ()
writeDoubleArray = IO.v_writeDoubleArray

lengthDoubleArray :: DoubleArray -> IO Int
lengthDoubleArray = IO.v_lengthDoubleArray

newByteArray :: Int -> Int -> IO ByteArray
newByteArray = IO.v_newByteArray

readByteArray :: ByteArray -> Int -> IO Int
readByteArray = IO.v_readByteArray

writeByteArray :: ByteArray -> Int -> Int -> IO ()
writeByteArray = IO.v_writeByteArray

lengthByteArray :: ByteArray -> IO Int
lengthByteArray = IO.v_lengthByteArray

byteArrayFromString :: String -> IO ByteArray
byteArrayFromString = IO.v_byteArrayFromString
{-# INLINE [1] byteArrayFromString #-}

putBytes :: ByteArray -> Int -> Int -> IO ()
putBytes = IO.v_putBytes

getByteLine :: IO ByteArray
getByteLine = IO.v_getByteLine

newIntTable :: IO IntTable
newIntTable = IO.v_newIntTable

readIntTable :: IntTable -> Int -> IO Int
readIntTable = IO.v_readIntTable

writeIntTable :: IntTable -> Int -> Int -> IO ()
writeIntTable = IO.v_writeIntTable

andInt :: Int -> Int -> Int
andInt = Base.v_andInt

stringLength :: String -> Int
stringLength = Base.v_stringLength

stringUtf8Length :: String -> Int
stringUtf8Length = Base.v_stringUtf8Length

stringCodeAt :: String -> Int -> Int
stringCodeAt = Base.v_stringCodeAt

stringSlice :: String -> Int -> Int -> String
stringSlice = Base.v_stringSlice

stringFromCode :: Int -> String
stringFromCode = Base.v_stringFromCode

compareString :: String -> String -> Int
compareString = Base.v_compareString

readDouble :: String -> Double
readDouble = Base.v_readDouble

doubleToBits :: Double -> Int
doubleToBits = Base.v_doubleToBits

doubleFromBits :: Int -> Double
doubleFromBits = Base.v_doubleFromBits

seq :: a -> b -> b
seq = Base.v_seq

panic :: String -> a
panic = Base.v_panic

-- Empty diagnostic denotes success; failures never return partial bytes.
readByteFileOrError :: String -> Int -> IO (String, ByteArray)
readByteFileOrError = IO.v_readByteFileOrError
writeByteFileOrError :: String -> ByteArray -> IO String
writeByteFileOrError = IO.v_writeByteFileOrError

byteArrayDigest :: ByteArray -> IO String
byteArrayDigest = IO.v_byteArrayDigest
{-# INLINE [1] byteArrayDigest #-}
-- The new array cannot escape this continuation. Ordinary callers keep a
-- fresh mutable array, and a digest on an existing array takes its snapshot.
{-# RULES "MLF/ioBind/immutable text digest" [~1] forall value.
    ioBind (byteArrayFromString value) byteArrayDigest = IO.digestString value #-}

-- CRC32/ISO-HDLC of the current bytes; the bounded range is logically zero.
byteArrayCRC32 :: ByteArray -> Int -> Int -> IO Int
byteArrayCRC32 = IO.v_byteArrayCRC32

-- Compare current contents exactly when the action runs, left operand first.
byteArrayEqual :: ByteArray -> ByteArray -> IO Bool
byteArrayEqual = IO.v_byteArrayEqual

-- A single native executor owns the handles. GHC serializes table access
-- with a C mutex. Stale or wrong-kind tokens never affect a live resource.
-- Close and finish consume valid handles even on late errors. A physical
-- write error disables further writes. Close and discard the partial file.
-- Both aborts are safe for exception cleanup and ignore repeated, stale,
-- zero and wrong-kind tokens.
openByteReaderOrError :: String -> Int -> IO (String, (Int, Int))
openByteReaderOrError = IO.v_openByteReaderOrError

readByteRangeOrError :: Int -> Int -> Int -> IO (String, ByteArray)
readByteRangeOrError = IO.v_readByteRangeOrError

openByteWriterOrError :: String -> IO (String, Int)
openByteWriterOrError = IO.v_openByteWriterOrError

writeByteSliceOrError :: Int -> ByteArray -> (Int, Int) -> IO String
writeByteSliceOrError = IO.v_writeByteSliceOrError

closeByteHandleOrError :: Int -> IO String
closeByteHandleOrError = IO.v_closeByteHandleOrError

sha256StartOrError :: IO (String, Int)
sha256StartOrError = IO.v_sha256StartOrError

sha256FeedOrError :: Int -> ByteArray -> (Int, Int) -> IO String
sha256FeedOrError = IO.v_sha256FeedOrError

-- sha -> buf. Borrow the current prefix without consuming the buffer.
sha256FeedByteBufOrError :: Int -> Int -> IO String
sha256FeedByteBufOrError = IO.v_sha256FeedByteBufOrError

sha256FinishOrError :: Int -> IO (String, String)
sha256FinishOrError = IO.v_sha256FinishOrError

sha256Abort :: Int -> IO ()
sha256Abort = IO.v_sha256Abort

newByteBufOrError :: Int -> Int -> IO (String, Int)
newByteBufOrError = IO.v_newByteBufOrError

-- Puts latch the first failure on a live buffer. Subsequent puts are inert.
-- Length, feed and write report the error without consuming the buffer.
-- Finish consumes it even on failure. Puts to invalid handles do nothing.
{-# INLINE byteBufPutU8 #-}
byteBufPutU8 :: Int -> Int -> IO ()
byteBufPutU8 = IO.v_byteBufPutU8

{-# INLINE byteBufPutVarInt #-}
byteBufPutVarInt :: Int -> Int -> IO ()
byteBufPutVarInt = IO.v_byteBufPutVarInt

{-# INLINE byteBufPutUtf8 #-}
byteBufPutUtf8 :: Int -> String -> IO ()
byteBufPutUtf8 = IO.v_byteBufPutUtf8

{-# INLINE byteBufPutSlice #-}
byteBufPutSlice :: Int -> ByteArray -> (Int, Int) -> IO ()
byteBufPutSlice = IO.v_byteBufPutSlice

byteBufLengthOrError :: Int -> IO (String, Int)
byteBufLengthOrError = IO.v_byteBufLengthOrError

byteBufFinishOrError :: Int -> IO (String, ByteArray)
byteBufFinishOrError = IO.v_byteBufFinishOrError

byteBufAbort :: Int -> IO ()
byteBufAbort = IO.v_byteBufAbort

-- writer -> buf. Borrow the current prefix without consuming the buffer.
writeByteBufOrError :: Int -> Int -> IO String
writeByteBufOrError = IO.v_writeByteBufOrError

-- Destination first. Only mutate a caller-owned mutable ByteArray.
-- Never write to an array already published as immutable.
copyByteArraySliceOrError :: (ByteArray, Int) -> (ByteArray, Int) -> Int -> IO String
copyByteArraySliceOrError = IO.v_copyByteArraySliceOrError

gpuQuote :: forall a. String -> String -> a -> String
gpuQuote = Base.v_gpuQuote

gpuDeviceNewOrError :: Int -> IO (String, Int)
gpuDeviceNewOrError = IO.v_gpuDeviceNewOrError

gpuBufferOrError :: (Int, Int) -> (ByteArray, Int) -> Int -> IO (String, Int)
gpuBufferOrError = IO.v_gpuBufferOrError

gpuTextureOrError :: (Int, Int) -> ((Int, Int), (Int, Int)) -> (ByteArray, Int) -> IO (String, Int)
gpuTextureOrError = IO.v_gpuTextureOrError

gpuPipelineOrError :: Int -> String -> String -> IO (String, Int)
gpuPipelineOrError = IO.v_gpuPipelineOrError

gpuSubmitGraphOrError :: Int -> ByteArray -> Int -> IO (String, Double)
gpuSubmitGraphOrError = IO.v_gpuSubmitGraphOrError

gpuReleaseOrError :: Int -> Int -> IO String
gpuReleaseOrError = IO.v_gpuReleaseOrError

decodeImageRgbaOrError :: (ByteArray, (Int, Int)) -> Int -> IO (String, ((Int, Int), ByteArray))
decodeImageRgbaOrError = IO.v_decodeImageRgbaOrError

readFile :: String -> IO String
readFile = IO.v_readFile

writeFile :: String -> String -> IO ()
writeFile = IO.v_writeFile

fileExists :: String -> IO Bool
fileExists = IO.v_fileExists

canonicalPath :: String -> IO String
canonicalPath = IO.v_canonicalPath

getArgCount :: IO Int
getArgCount = IO.v_getArgCount

getArg :: Int -> IO String
getArg = IO.v_getArg

putErr :: String -> IO ()
putErr = IO.v_putErr

exitWith :: Int -> IO a
exitWith = IO.v_exitWith

getExecutablePath :: IO String
getExecutablePath = IO.v_getExecutablePath

getContents :: IO String
getContents = IO.v_getContents

stReturn :: a -> ST s a
stReturn = Base.v_stReturn

stBind :: ST s a -> (a -> ST s b) -> ST s b
stBind = Base.v_stBind

runST :: (forall s. ST s a) -> a
runST = Base.v_runST

-- This distinguished state token is the IO world, not a runST region.
type IOWorld = RealWorld
stToIO :: ST IOWorld a -> IO a
stToIO action = ioBind (ioReturn ()) (\_ -> HostST.stToIO action)

newSTArray :: Int -> a -> ST s (STArray s a)
newSTArray = Base.v_newSTArray

readSTArray :: STArray s a -> Int -> ST s a
readSTArray = Base.v_readSTArray

writeSTArray :: STArray s a -> Int -> a -> ST s ()
writeSTArray = Base.v_writeSTArray

lengthSTArray :: STArray s a -> ST s Int
lengthSTArray = Base.v_lengthSTArray

freezeSTArray :: STArray s a -> ST s (Int -> a)
freezeSTArray = Base.v_freezeSTArray

getEnv :: String -> IO String
getEnv = IO.v_getEnv

setEnv :: String -> String -> IO ()
setEnv = IO.v_setEnv

unsetEnv :: String -> IO ()
unsetEnv = IO.v_unsetEnv

runProcess :: String -> String -> IO Int
runProcess = IO.v_runProcess

listDirectory :: String -> IO String
listDirectory = IO.v_listDirectory

directoryExists :: String -> IO Bool
directoryExists = IO.v_directoryExists

fileDigest :: String -> IO String
fileDigest = IO.v_fileDigest

acquireFileLock :: String -> IO Int
acquireFileLock = IO.v_acquireFileLock

releaseFileLock :: Int -> IO ()
releaseFileLock = IO.v_releaseFileLock

processSupervisor :: String -> IO String
processSupervisor = IO.v_processSupervisor

asyncScopeNew :: Int -> Int -> IO AsyncScope
asyncScopeNew = Async.v_asyncScopeNew

asyncScopeClose :: AsyncScope -> IO ()
asyncScopeClose = Async.v_asyncScopeClose

asyncNewCompletion :: AsyncScope -> (Completion a -> IO b) -> IO b -> IO b
asyncNewCompletion = Async.v_asyncNewCompletion

asyncResolveCompletion :: Completion a -> a -> IO Int
asyncResolveCompletion = Async.v_asyncResolveCompletion

asyncReadCompletion :: Completion a -> (a -> IO b) -> IO b -> IO b
asyncReadCompletion = Async.v_asyncReadCompletion

asyncSubscribeCompletion :: Completion a -> (a -> IO ()) -> IO AsyncSubscription
asyncSubscribeCompletion = Async.v_asyncSubscribeCompletion

asyncSubscriptionStatus :: AsyncSubscription -> IO Int
asyncSubscriptionStatus = Async.v_asyncSubscriptionStatus

asyncCancelSubscription :: AsyncSubscription -> IO Int
asyncCancelSubscription = Async.v_asyncCancelSubscription

asyncStep :: AsyncScope -> IO Int
asyncStep = Async.v_asyncStep

asyncEnqueue :: AsyncScope -> IO () -> IO AsyncSubscription
asyncEnqueue = Async.v_asyncEnqueue

asyncDelay :: AsyncScope -> Int -> IO () -> IO AsyncSubscription
asyncDelay = Async.v_asyncDelay

asyncWait :: AsyncScope -> Int -> IO Int
asyncWait = Async.v_asyncWait
implementationHost :: String
implementationHost = Base.literal "GHC"

-- Compatibility spelling is an ordinary value, not a do-notation hook.
bind :: Monad m => m a -> (a -> m b) -> m b
bind = (P.>>=)

negate :: Int -> Int
negate = subInt 0
otherwise :: Bool
otherwise = True

infixr 2 ||
infixr 3 &&
infix 4 <, <=, >, >=
infixr 5 ++
infixl 6 +, -
infixl 7 *, /, %
(+), (-), (*), (/), (%) :: Int -> Int -> Int
(+) = addInt
{-# INLINE (+) #-}
(-) = subInt
(*) = mulInt
{-# INLINE (*) #-}
(/) = quotInt
(%) = remInt
{-# INLINE (%) #-}
(<), (<=), (>), (>=) :: Int -> Int -> Bool
(<) = ltInt
(<=) = Base.leInt
(>) = Base.gtInt
(>=) = Base.geInt
(++) :: String -> String -> String
(++) = concatString
(&&), (||) :: Bool -> Bool -> Bool
(&&) a b = if a then b else False
(||) a b = if a then True else b

-- Fixed-width bit operations and explicit arbitrary-precision arithmetic.
orInt :: Int -> Int -> Int
orInt = Base.v_orInt
xorInt :: Int -> Int -> Int
xorInt = Base.v_xorInt
shiftLInt :: Int -> Int -> Int
shiftLInt = Base.v_shiftLInt
shiftRInt :: Int -> Int -> Int
shiftRInt = Base.v_shiftRInt
unsignedShiftRInt :: Int -> Int -> Int
unsignedShiftRInt = Base.v_unsignedShiftRInt
countLeadingZerosInt :: Int -> Int
countLeadingZerosInt = Base.v_countLeadingZerosInt
countTrailingZerosInt :: Int -> Int
countTrailingZerosInt = Base.v_countTrailingZerosInt
popCountInt :: Int -> Int
popCountInt = Base.v_popCountInt
intToInteger :: Int -> Integer
intToInteger = Base.v_intToInteger
integerToInt :: Integer -> Int
integerToInt = Base.v_integerToInt
addInteger :: Integer -> Integer -> Integer
addInteger = Base.v_addInteger
subInteger :: Integer -> Integer -> Integer
subInteger = Base.v_subInteger
mulInteger :: Integer -> Integer -> Integer
mulInteger = Base.v_mulInteger
quotInteger :: Integer -> Integer -> Integer
quotInteger = Base.v_quotInteger
remInteger :: Integer -> Integer -> Integer
remInteger = Base.v_remInteger
eqInteger :: Integer -> Integer -> Bool
eqInteger = Base.v_eqInteger
ltInteger :: Integer -> Integer -> Bool
ltInteger = Base.v_ltInteger
showInteger :: Integer -> String
showInteger = Base.v_showInteger
readInteger :: String -> Integer
readInteger = Base.v_readInteger
integerToDouble :: Integer -> Double
integerToDouble = Base.v_integerToDouble

unsignedLtInt :: Int -> Int -> Bool
unsignedLtInt = Base.v_unsignedLtInt
