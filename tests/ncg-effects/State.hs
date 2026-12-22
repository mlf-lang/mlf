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

data BoxPair = BoxPair Int Int

-- P1-5: churn nursery with un-hoistable per-iteration allocations so arrays
-- promote to OldGen, then store nursery-exempt values (Int, boxed >2^62 Int,
-- Double, Bool, static String) alongside nursery-allocated values (unforced and
-- forced dynamic String, unforced delayed Int copied via readSTArray->writeSTArray,
-- BoxPair), trigger further un-hoistable minor GCs under MLF_NURSERY=1
-- MLF_NURSERY_MB=1 MLF_GC_VERIFY=2, and verify every slot.
churn :: Int -> Int -> Int
churn i acc =
  seq
    acc
    ( if ltInt i 1
        then acc
        else case BoxPair i acc of
          BoxPair x y ->
            churn
              (subInt i 1)
              ( addInt
                  y
                  ( stringLength
                      ( concatString
                          (showInt x)
                          "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
                      )
                  )
              )
    )

wbStress :: forall s. Int -> ST s Int
wbStress rounds =
  stBind
    (newSTArray 8 (BoxPair 0 0))
    ( \aPair ->
        stBind
          (newSTArray 4 "")
          ( \aStr ->
              stBind
                (newSTArray 4 0)
                ( \aInt ->
                    stBind
                      (newSTArray 2 0.0)
                      ( \aDbl ->
                          stBind
                            (newSTArray 2 False)
                            ( \aBool ->
                                let promote = churn rounds 0
                                    bigInt = addInt 4611686018427387903 5
                                    dynStr = concatString "nursery-" (showInt promote)
                                    forcedDynStr = concatString "forced-" (showInt promote)
                                    lazyInt = addInt promote 19
                                    fillLoop i =
                                      if ltInt i 4
                                        then
                                          stBind
                                            (writeSTArray aInt i (if eqInt i 0 then bigInt else if eqInt i 1 then lazyInt else addInt i 10))
                                            (\_ -> fillLoop (addInt i 1))
                                        else stReturn 0
                                 in seq
                                      promote
                                      ( stBind
                                          (fillLoop 0)
                                          ( \_ ->
                                              stBind
                                                (readSTArray aInt 1)
                                                ( \copiedLazy ->
                                                    stBind
                                                      (writeSTArray aInt 2 copiedLazy)
                                                      ( \_ ->
                                                          stBind
                                                            (writeSTArray aStr 0 "static-ok")
                                                            ( \_ ->
                                                                stBind
                                                                  (writeSTArray aStr 1 dynStr)
                                                                  ( \_ ->
                                                                      seq
                                                                        forcedDynStr
                                                                        ( stBind
                                                                            (writeSTArray aStr 2 forcedDynStr)
                                                                            ( \_ ->
                                                                                stBind
                                                                                  (writeSTArray aDbl 0 2.5)
                                                                                  ( \_ ->
                                                                                      stBind
                                                                                        (writeSTArray aBool 0 True)
                                                                                        ( \_ ->
                                                                                            stBind
                                                                                              (writeSTArray aBool 1 (ltInt 0 promote))
                                                                                              ( \_ ->
                                                                                                  stBind
                                                                                                    (writeSTArray aPair 0 (BoxPair promote 77))
                                                                                                    ( \_ ->
                                                                                                        let again = churn rounds 0
                                                                                                         in seq
                                                                                                              again
                                                                                                              ( stBind
                                                                                                                  (readSTArray aInt 0)
                                                                                                                  ( \i0 ->
                                                                                                                      stBind
                                                                                                                        (readSTArray aInt 1)
                                                                                                                        ( \i1 ->
                                                                                                                            stBind
                                                                                                                              (readSTArray aInt 2)
                                                                                                                              ( \i2 ->
                                                                                                                                  stBind
                                                                                                                                    (readSTArray aStr 0)
                                                                                                                                    ( \s0 ->
                                                                                                                                        stBind
                                                                                                                                          (readSTArray aStr 1)
                                                                                                                                          ( \s1 ->
                                                                                                                                              stBind
                                                                                                                                                (readSTArray aStr 2)
                                                                                                                                                ( \s2 ->
                                                                                                                                                    stBind
                                                                                                                                                      (readSTArray aDbl 0)
                                                                                                                                                      ( \d0 ->
                                                                                                                                                          stBind
                                                                                                                                                            (readSTArray aBool 0)
                                                                                                                                                            ( \b0 ->
                                                                                                                                                                stBind
                                                                                                                                                                  (readSTArray aBool 1)
                                                                                                                                                                  ( \b1 ->
                                                                                                                                                                      stBind
                                                                                                                                                                        (readSTArray aPair 0)
                                                                                                                                                                        ( \p0 ->
                                                                                                                                                                            case p0 of
                                                                                                                                                                              BoxPair px py ->
                                                                                                                                                                                stReturn
                                                                                                                                                                                  ( addInt
                                                                                                                                                                                      (subInt i0 4611686018427387900)
                                                                                                                                                                                      ( addInt
                                                                                                                                                                                          (subInt i1 again)
                                                                                                                                                                                          ( addInt
                                                                                                                                                                                              (subInt i2 again)
                                                                                                                                                                                              ( addInt
                                                                                                                                                                                                  (stringLength s0)
                                                                                                                                                                                                  ( addInt
                                                                                                                                                                                                      (stringLength s1)
                                                                                                                                                                                                      ( addInt
                                                                                                                                                                                                          (stringLength s2)
                                                                                                                                                                                                          ( addInt
                                                                                                                                                                                                              (if eqDouble d0 2.5 then 1 else 0)
                                                                                                                                                                                                              ( addInt
                                                                                                                                                                                                                  (if b0 then 3 else 0)
                                                                                                                                                                                                                  ( addInt
                                                                                                                                                                                                                      (if b1 then 5 else 0)
                                                                                                                                                                                                                      (addInt (subInt px again) py)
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
                                          )
                                      )
                            )
                      )
                )
          )
    )

-- P1-5: bounds check stays before delaying/evaluating value (existing n = -2 covers out-of-bounds write).
probe :: forall s. Int -> ST s Int
probe n =
  if eqInt n 1000
    then wbStress 8000
    else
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
