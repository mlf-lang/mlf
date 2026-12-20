-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Builder where

import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- The state supplied by the caller outlives a function. The instruction
-- buffer, block labels and SSA namespace are always local to one function.
data Current = Open Int [(Int, LowType)] [LowInst] | Sealed

data Buffer s = Buffer Int Int Current [LowBlock] s

data Build s a = Build (Buffer s -> Either String (a, Buffer s))

run :: forall s a. Build s a -> Buffer s -> Either String (a, Buffer s)
run (Build f) input = f input

result :: forall s a. a -> Build s a
result value = Build (\input -> Right (value, input))

bindBuild :: forall s a b. Build s a -> (a -> Build s b) -> Build s b
bindBuild action next =
  Build
    ( \input -> case run action input of
        Left err -> Left err
        Right (value, after) -> run (next value) after
    )

instance Functor (Build s) where
  fmap f a = bindBuild a (\v -> result (f v))

instance Applicative (Build s) where
  pure = result
  (<*>) f a = bindBuild f (\fn -> bindBuild a (\v -> result (fn v)))

instance Monad (Build s) where
  (>>=) = bindBuild

failure :: forall s a. String -> Build s a
failure msg = Build (\_ -> Left msg)

checked :: forall s a. Either String a -> Build s a
checked answer = case answer of
  Left msg -> failure msg
  Right value -> result value

state :: forall s. Build s s
state = Build (\input@(Buffer _ _ _ _ s) -> Right (s, input))

set :: forall s. s -> Build s ()
set s = Build (\(Buffer r l c b _) -> seq s (Right ((), Buffer r l c b s)))

reserve :: forall s. Int -> Build s Int
reserve count =
  Build
    ( \(Buffer r l c b s) ->
        let next = r + count
         in seq next (Right (r, Buffer next l c b s))
    )

fresh :: forall s. Build s Int
fresh = reserve 1

label :: forall s. Build s Int
label =
  Build
    ( \(Buffer r l c b s) ->
        let next = l + 1
         in seq next (Right (l, Buffer r next c b s))
    )

emit :: forall s. LowInst -> Build s ()
emit op =
  Build
    ( \(Buffer r l c b s) -> case c of
        Sealed -> Left "instruction after terminator"
        Open i args code -> Right ((), Buffer r l (Open i args (op : code)) b s)
    )

define :: forall s. (Int -> LowInst) -> Build s LowValue
define op =
  Build
    ( \(Buffer r l c b s) -> case c of
        Sealed -> Left "definition after terminator"
        Open i args code ->
          let next = r + 1
           in seq next (Right (LReg r, Buffer next l (Open i args (op r : code)) b s))
    )

binary :: forall s. LowType -> LowBin -> LowValue -> LowValue -> Build s LowValue
binary t op a b = define (\r -> LBin r t op a b)

compareValue :: forall s. LowType -> LowCmp -> LowValue -> LowValue -> Build s LowValue
compareValue t op a b = define (\r -> LCmp r t op a b)

cast :: forall s. LowType -> LowType -> LowValue -> Build s LowValue
cast src dst x =
  if sameType src dst
    then result x
    else define (\r -> LUnary r dst (LBitcast src) x)

load :: forall s. LowType -> LowValue -> Int -> Build s LowValue
load t base off = define (\r -> LLoad r t base off)

call :: forall s. LowType -> LowValue -> [(LowType, LowValue)] -> Build s LowValue
call t target args = define (\r -> LCall [(r, t)] target args)

close :: forall s. LowTerm -> Build s ()
close term =
  Build
    ( \(Buffer r l c b s) -> case c of
        Sealed -> Left "duplicate terminator"
        Open i args code ->
          let block = LowBlock i args (L.reverse code) term
           in Right ((), Buffer r l Sealed (block : b) s)
    )

begin :: forall s. Int -> [(Int, LowType)] -> Build s ()
begin i args =
  Build
    ( \(Buffer r l c b s) -> case c of
        Open _ _ _ -> Left "new block before terminator"
        Sealed -> Right ((), Buffer r l (Open i args []) b s)
    )

edge :: Int -> LowEdge
edge i = LowEdge i []

jump :: forall s. Int -> [LowValue] -> Build s ()
jump i args = close (LJump (LowEdge i args))

branch :: forall s. LowValue -> Int -> Int -> Build s ()
branch test yes no = close (LBranch test (edge yes) (edge no))

-- Do not hoist either arm. Calls in an untaken arm can raise or collect.
choice :: forall s. LowType -> LowValue -> Build s LowValue -> Build s LowValue -> Build s LowValue
choice t test yes no = do
  iy <- label
  ineg <- label
  join <- label
  branch test iy ineg
  begin iy []
  y <- yes
  jump join [y]
  begin ineg []
  n <- no
  jump join [n]
  r <- fresh
  begin join [(r, t)]
  result (LReg r)

function :: forall s. String -> Bool -> [LowType] -> [LowType] -> ([LowValue] -> Build s ()) -> s -> Either String (LowFunction, s)
function symbol external args rets action initial =
  let count = L.length args
      ids = L.range 0 (count - 1)
      buffer = Buffer count 1 (Open 0 [] []) [] initial
   in case run (action (L.map LReg ids)) buffer of
        Left reason -> Left (symbol ++ ": " ++ reason)
        Right (_, Buffer _ _ current blocks final) -> case current of
          Open _ _ _ -> Left (symbol ++ ": missing terminator")
          Sealed -> Right (LowFunction symbol external (L.zip ids args) rets (L.reverse blocks), final)
