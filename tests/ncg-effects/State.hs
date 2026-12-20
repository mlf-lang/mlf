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

-- The same closure can be run more than once. Snapshot each read before
-- the next mutation, even if its value is only demanded after the loop.
bump :: forall s. STArray s Int -> ST s Int
bump a =
  stBind
    (readSTArray a 0)
    (\x -> stBind (writeSTArray a 0 (addInt x 1)) (\_ -> stReturn x))

-- Put the recursive call on the left of a bind. An implementation which
-- unconditionally replaces the runtime stack with native calls overflows.
nested :: forall s. STArray s Int -> Int -> ST s Int
nested a n =
  if ltInt n 1
    then readSTArray a 0
    else
      let previous = nested a (subInt n 1)
       in stBind
            previous
            (\x -> if ltInt x 0 then panic "unexpected negative" else stReturn (addInt x 1))

-- Keep the array alive across two long allocation runs. The second cell
-- must retain the suspended computation stored after the first run.
remember :: forall s. STArray s Int -> Int -> ST s Int
remember a n =
  stBind
    (nested a n)
    ( \z ->
        stBind
          (writeSTArray a 1 (subInt (addInt z 7) 7))
          (\_ -> stBind (nested a n) (\_ -> readSTArray a 1))
    )

check :: forall s. Int -> ST s Int
check n =
  stBind
    (newSTArray 2 (panic "unused cell"))
    ( \a ->
        -- Unlike 'previous', this action also escapes into its continuation.
        let action = bump a
         in stBind
              (writeSTArray a 0 10)
              ( \_ ->
                  stBind
                    action
                    ( \x ->
                        stBind
                          (freezeSTArray a)
                          ( \snapshot ->
                              stBind
                                action
                                ( \y ->
                                    stBind
                                      (readSTArray a 1)
                                      ( \_ ->
                                          stBind
                                            (stReturn (panic "unused return" :: Int))
                                            ( \_ ->
                                                stBind
                                                  (remember a n)
                                                  (\z -> stReturn (addInt (addInt x y) (addInt (snapshot 0) z)))
                                            )
                                      )
                                )
                          )
                    )
              )
    )

probe :: forall s. Int -> ST s Int
probe n =
  if ltInt n 0
    then
      stBind
        (newSTArray 2 0)
        ( \a ->
            if eqInt n (subInt 0 1)
              then readSTArray a n
              else
                stBind
                  (lengthSTArray a)
                  (\size -> stBind (writeSTArray a size (panic "unused write")) (\_ -> stReturn 0))
        )
    else check n

main :: IO ()
main = ioBind (getArg 0) (\s -> printInt (runST (probe (readInt s))))
