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

-- Enter the same local worker in tail and bind positions. An action
-- finishing in printInt must hand control back to the executor.
count :: IntArray -> Int -> IO Int
count a n =
  if ltInt 0 n
    then
      ioBind
        (readIntArray a 0)
        ( \x ->
            ioBind (writeIntArray a 0 (addInt x 1)) (\_ -> count a (subInt n 1))
        )
    else readIntArray a 0

finish :: IntArray -> Int -> IO ()
finish a n =
  if ltInt 0 n
    then
      ioBind
        (readIntArray a 0)
        ( \x ->
            ioBind (writeIntArray a 0 (addInt x 2)) (\_ -> finish a (subInt n 1))
        )
    else ioBind (readIntArray a 0) printInt

-- The second arm has one extra live argument. Bouncing through the
-- executor at an unequal-width cycle keeps the native stack bounded.
evenStep :: IntArray -> Int -> IO Int
evenStep a n =
  if ltInt 0 n
    then ioBind (readIntArray a 0) (\x -> oddStep a (subInt n 1) (addInt x 1))
    else readIntArray a 0

oddStep :: IntArray -> Int -> Int -> IO Int
oddStep a n x = ioBind (writeIntArray a 0 x) (\_ -> evenStep a n)

-- Re-enter a non-tail recursive call with pending continuations.
nested :: IntArray -> Int -> IO Int
nested a n =
  if ltInt 0 n
    then ioBind (nested a (subInt n 1)) (\x -> ioReturn (addInt x 1))
    else readIntArray a 0

run :: Int -> IO ()
run n =
  ioBind
    (newIntArray 1 3)
    ( \a ->
        ioBind
          (count a n)
          ( \x ->
              ioBind
                (count a 2)
                ( \y ->
                    ioBind
                      (printInt (addInt x y))
                      ( \_ ->
                          ioBind
                            (finish a n)
                            ( \_ ->
                                ioBind
                                  (finish a 1)
                                  ( \_ ->
                                      ioBind
                                        (evenStep a n)
                                        ( \z ->
                                            ioBind
                                              (printInt z)
                                              ( \_ ->
                                                  ioBind (nested a n) printInt
                                              )
                                        )
                                  )
                            )
                      )
                )
          )
    )

main :: IO ()
main = ioBind (getArg 0) (\s -> run (readInt s))
