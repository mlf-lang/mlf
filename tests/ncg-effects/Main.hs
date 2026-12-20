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

-- The state token and the loop continuation must stay in the same region.
inState :: Int -> Int
inState n =
  runST
    ( stBind
        (newSTArray 2 (panic "unused initial cell"))
        ( \a ->
            let loop i =
                  if ltInt i n
                    then
                      stBind
                        (writeSTArray a 0 (addInt i 7))
                        ( \_ ->
                            stBind
                              (readSTArray a 0)
                              ( \x ->
                                  if eqInt x (addInt i 7) then loop (addInt i 1) else panic "out of order ST"
                              )
                        )
                    else readSTArray a 0
             in stBind (writeSTArray a 0 6) (\_ -> loop 0)
        )
    )

runEffects :: Int -> IO ()
runEffects n =
  ioBind
    (newIntArray 2 0)
    ( \a ->
        let loop i =
              if ltInt i n
                then
                  ioBind
                    (writeIntArray a 0 (addInt i 11))
                    ( \_ ->
                        ioBind
                          (readIntArray a 0)
                          ( \x ->
                              if eqInt x (addInt i 11)
                                then loop (addInt i 1)
                                else panic "out of order IO"
                          )
                    )
                else ioBind (readIntArray a 0) printInt
         in ioBind
              (printInt (inState n))
              ( \_ ->
                  ioBind (writeIntArray a 0 10) (\_ -> loop 0)
              )
    )

main :: IO ()
main = ioBind (getArg 0) (\s -> runEffects (readInt s))
