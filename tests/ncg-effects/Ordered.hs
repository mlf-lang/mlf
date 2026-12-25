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

-- Binding order is deliberately different from demand order. Neither
-- callback may be entered while constructing the unselected branch.
ordered :: Int -> Int
ordered x =
  let late = if eqInt x 0 then 41 else panic "late-demand"
      first = if ltInt x 2 then 1 else panic "first-demand"
      alias = late
      total = addInt first alias
   in if ltInt x 3 then total else addInt x 4

-- An operation that can fail is a barrier even with both inputs at WHNF.
unchosen :: Int -> Int
unchosen x =
  let zero = subInt x x
      delayed = quotInt x zero
   in if ltInt x 0 then delayed else x

-- The second comparison is only reachable after the first one fails.
-- Its operands are available on the final else edge alone.
guarded :: Int -> Int
guarded n =
  let x = if eqInt n 102 then panic "left-test" else n
      y = if ltInt n 103 then panic "right-test" else subInt n 100
   in if (if eqInt x 100 then True else if ltInt 0 y then False else True)
        then 100
        else addInt (subInt x 1) (subInt y 1)

data Record = Record !Int !Int Int

-- Both strict fields may fail. The unused record never demands either,
-- and the third field stays lazy even when rebuilding from known fields.
record :: Int -> Int
record n =
  let first = if ltInt n 202 then panic "first-field" else n
      second = if ltInt n 203 then panic "second-field" else 7
      value = Record first second (panic "lazy-field")
   in if eqInt n 200
        then 1
        else case value of
          Record x y z ->
            let rebuilt = Record y x z
             in case rebuilt of
                  Record a b _ -> addInt a b

data Pair = Pair Int Int

sequenceFields :: Int -> Int
sequenceFields n =
  let x = if ltInt n 302 then panic "first-seq" else n
      y = if ltInt n 303 then panic "second-seq" else 9
      both = seq x (seq y (Pair x y))
      other = seq (panic "unrelated-seq" :: Int) (Pair n n)
      chosen = if eqInt n 304 then other else both
   in if eqInt n 300
        then 1
        else case chosen of
          Pair left right -> addInt left right

data Step = Step !Int !Int

-- The first failure wins even though the second field is discarded.
-- The pattern shadows n, but delta still captures the original argument.
immediateFields :: Int -> Int
immediateFields n =
  let delta next = subInt next n
   in case Step
        (if eqInt n 400 then panic "first-step" else addInt n 7)
        (if ltInt n 402 then panic "second-step" else n) of
        Step n _ -> delta n

-- The recursive worker takes unpacked fields. Its caller still has to
-- force the two strict arguments in source order and leave the last lazy.
advance :: Int -> Record -> Int
advance mode cursor =
  case cursor of
    Record slot count _ ->
      if ltInt count 1
        then
          advance
            mode
            ( Record
                (if eqInt mode 500 then panic "cursor-first" else addInt slot 7)
                (if ltInt mode 502 then panic "cursor-second" else addInt count 1)
                (panic "cursor-lazy")
            )
        else addInt slot count

-- Real CJoinRec JoinIO paths inside ioBind continuations: length/bounds/slice
-- validation MUST precede forcing the initial, written, or count argument.
ioArrayJoinOrder :: Int -> IO ()
ioArrayJoinOrder mode =
  ioBind
    (ioReturn 0)
    ( \_ ->
        if eqInt mode 600
          then
            let loop k v =
                  ioBind
                    (newIntArray k v)
                    (\a -> if ltInt k 0 then loop k v else ioBind (readIntArray a 0) printInt)
             in loop (subInt 0 1) (panic "late-new-int")
          else
            if eqInt mode 601
              then
                ioBind
                  (newIntArray 1 0)
                  ( \a ->
                      let loop k v =
                            ioBind
                              (writeIntArray a k v)
                              (\_ -> if ltInt k 1 then loop (addInt k 1) v else printInt 0)
                       in loop 1 (panic "late-write-int")
                  )
              else
                if eqInt mode 602
                  then
                    let loop k v =
                          ioBind
                            (newDoubleArray k v)
                            (\a -> if ltInt k 0 then loop k v else ioBind (lengthDoubleArray a) printInt)
                     in loop (subInt 0 1) (panic "late-new-double")
                  else
                    if eqInt mode 603
                      then
                        ioBind
                          (newDoubleArray 1 (intToDouble 0))
                          ( \a ->
                              let loop k v =
                                    ioBind
                                      (writeDoubleArray a k v)
                                      (\_ -> if ltInt k 1 then loop (addInt k 1) v else printInt 0)
                               in loop 1 (panic "late-write-double")
                          )
                      else
                        if eqInt mode 604
                          then
                            let loop k v =
                                  ioBind
                                    (newByteArray k v)
                                    (\a -> if ltInt k 0 then loop k v else ioBind (lengthByteArray a) printInt)
                             in loop (subInt 0 1) (panic "late-new-byte")
                          else
                            if eqInt mode 605
                              then
                                ioBind
                                  (newByteArray 1 0)
                                  ( \a ->
                                      let loop k v =
                                            ioBind
                                              (writeByteArray a k v)
                                              (\_ -> if ltInt k 1 then loop (addInt k 1) v else printInt 0)
                                       in loop 1 (panic "late-write-byte")
                                  )
                              else
                                if eqInt mode 606
                                  then
                                    ioBind
                                      (newByteArray 1 0)
                                      ( \a ->
                                          let loop start count =
                                                ioBind
                                                  (putBytes a start count)
                                                  (\_ -> if ltInt start 2 then loop (addInt start 1) count else printInt 0)
                                           in loop 2 (panic "late-put-bytes")
                                      )
                                  else
                                    ioBind
                                      (newByteArray 1 0)
                                      ( \a ->
                                          let loop start count =
                                                ioBind
                                                  (byteArrayCRC32 a start count)
                                                  (\c -> if ltInt start 2 then loop (addInt start 1) count else printInt c)
                                           in loop 2 (panic "late-crc-bytes")
                                      )
    )

main :: IO ()
main =
  ioBind
    (getArg 0)
    ( \text ->
        let x = readInt text
         in if ltInt x 600
              then
                printInt
                  ( if ltInt x 100
                      then ordered (unchosen x)
                      else
                        if ltInt x 200
                          then guarded x
                          else
                            if ltInt x 300
                              then record x
                              else
                                if ltInt x 400
                                  then sequenceFields x
                                  else if ltInt x 500 then immediateFields x else advance x (Record x 0 (panic "initial-lazy"))
                  )
              else ioArrayJoinOrder x
    )
