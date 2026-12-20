-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Main where

import MLF.Primitive

data Delayed = Delayed Int Int Int Int Int Int

-- The two last fields must be suspended even if the input is ready.
pack :: Int -> Delayed
pack x =
  Delayed
    (subInt x 1)
    (andInt (unsignedShiftRInt x 8) 7)
    (quotInt x 2)
    (popCountInt x)
    (quotInt x 0)
    (shiftRInt x 65)

emit :: Delayed -> IO ()
emit item = case item of
  Delayed a b c d _ _ ->
    ioBind
      (printInt a)
      ( \_ ->
          ioBind
            (printInt b)
            ( \_ ->
                ioBind (printInt c) (\_ -> printInt d)
            )
      )

main :: IO ()
main =
  ioBind
    (getArg 0)
    ( \s ->
        let n = readInt s
            ignored = pack (panic "deferred input")
         in seq ignored (ioBind (emit (pack n)) (\_ -> seq n (emit (pack n))))
    )
