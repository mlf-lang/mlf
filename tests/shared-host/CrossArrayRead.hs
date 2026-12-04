{-# LANGUAGE NoImplicitPrelude #-}
module CrossArrayRead where
import MLF.Primitive
badRead :: IntArray -> Int -> IO Int
badRead = readByteArray
