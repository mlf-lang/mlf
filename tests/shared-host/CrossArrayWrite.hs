{-# LANGUAGE NoImplicitPrelude #-}
module CrossArrayWrite where
import MLF.Primitive
badWrite :: ByteArray -> Int -> Int -> IO ()
badWrite = writeIntArray
