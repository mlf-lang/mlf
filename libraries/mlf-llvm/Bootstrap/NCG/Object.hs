-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.NCG.Object where

import MLF.Primitive

-- Symbol names exclude the target's external-name prefix. Pointer
-- addends and alignment are in bytes. Words are little-endian.
data Visibility = Local | Exported
data Section = ReadOnly | Writable
data Datum = Byte Int | Word32 Int | Word64 Int | Bytes [Int] | UTF8 String Bool | Zeros Int | Pointer String Int
data Static = Static String Visibility Section Int [Datum]

staticName :: Static -> String
staticName (Static name _ _ _ _) = name
