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

-- Repeating an already evaluated descriptor must execute its reads and
-- writes again. Neither forcing the descriptor nor ignoring its result
-- may demand a lazy return payload.
bump :: ByteArray -> Int -> IO Int
bump a d =
  ioBind
    (readByteArray a 0)
    ( \old ->
        ioBind
          (writeByteArray a 0 (addInt old d))
          ( \_ ->
              ioReturn old
          )
    )

check :: Int -> IO ()
check n =
  ioBind
    (newByteArray 1 7)
    ( \a ->
        let once = bump a n
            unused = ioBind (writeByteArray a 0 99) (\_ -> ioReturn (panic "unobserved" :: Int))
            step =
              ioBind
                (readByteArray a 0)
                ( \x ->
                    ioBind (writeByteArray a 0 (addInt x 1)) (\_ -> ioReturn x)
                )
            failAfter = ioBind (writeByteArray a 0 43) (\_ -> ioError (userError (textToChars "after write")))
         in seq
              unused
              ( ioBind
                  once
                  ( \x ->
                      ioBind
                        step
                        ( \y ->
                            ioBind
                              once
                              ( \z ->
                                  ioBind
                                    step
                                    ( \t ->
                                        ioBind
                                          (printInt (addInt (addInt x y) (addInt z t)))
                                          ( \_ ->
                                              ioBind
                                                unused
                                                ( \_ ->
                                                    ioBind
                                                      (readByteArray a 0)
                                                      ( \v ->
                                                          ioBind
                                                            (printInt v)
                                                            ( \_ ->
                                                                ioBind (catchIOError failAfter (\_ -> readByteArray a 0)) printInt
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

main :: IO ()
main = ioBind (getArg 0) (\s -> check (readInt s))
