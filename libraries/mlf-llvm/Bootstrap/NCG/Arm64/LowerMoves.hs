-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.LowerMoves where

import Bootstrap.NCG.Arm64.Alloc
import Bootstrap.NCG.Arm64.Frame
import Bootstrap.NCG.Arm64.Physical
import Bootstrap.NCG.Machine
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

data Env = Env !Arm64ABI Allocation Frame (Maybe Frame)

data Source = At Place | Number Int | Address String

data Transfer = Transfer Place Source

-- Homes are always full-width. A W-register write canonicalizes the
-- 64-bit home. An incoming narrow ABI value is normalized explicitly.
location :: Env -> Int -> Place
location (Env _ (Allocation homes _ _ _) frame _) v =
  case lookupReg v homes of
    Just (GP n) -> Register (X n)
    Just (FP n) -> Register (D n)
    Just (Spill i) -> Stack (spillOffset frame i)
    Nothing -> Register (VInt v)

place :: Env -> A64Reg -> Place
place env r = case virtualId r of
  Just v -> location env v
  Nothing -> Register r

source :: Env -> Operand -> Source
source env operand = case operand of
  Reg v -> At (place env v)
  Literal n -> Number n
  Symbol s -> Address s

number :: A64Reg -> Int
number reg = case reg of
  X n -> n
  W n -> n
  D n -> n + 32
  XZR -> 31
  WZR -> 31
  _ -> 64

same :: Place -> Place -> Bool
same a b = case a of
  Stack x -> case b of
    Stack y -> x == y
    _ -> False
  Register x -> case b of
    Register y -> number x == number y
    _ -> False

chunk :: Int -> Int -> Int
chunk n offset = andInt (unsignedShiftRInt n offset) 65535

wideParts :: A64Reg -> Int -> Int -> Int -> Bool -> Bool -> [A64Inst]
wideParts r n bits shift invert first =
  if shift == bits
    then if first then [if invert then AMovN r 0 0 else AMovZ r 0 0] else []
    else
      let part = chunk n shift
          empty = if invert then 65535 else 0
          emit =
            if first
              then if invert then AMovN r (65535 - part) shift else AMovZ r part shift
              else AMovK r part shift
       in if part == empty
            then wideParts r n bits (shift + 16) invert first
            else emit : wideParts r n bits (shift + 16) invert False

constant :: A64Reg -> Int -> [A64Inst]
constant r n =
  if floating r
    then
      if n == 0
        then [AFMov r XZR]
        else let imm = fpImm8 n in if imm >= 0 then [AFMovI r imm] else L.append (constant (X 8) n) [AFMov r (X 8)]
    else
      let bits = if word32 r then 32 else 64
          zero = if bits == 32 then WZR else XZR
          score shift =
            if shift >= bits
              then 0
              else
                let part = chunk n shift
                    delta = if part == 0 then 1 else if part == 65535 then 0 - 1 else 0
                 in delta + score (shift + 16)
       in if n == 0
            then [AMov r zero]
            else
              if n > 0 && n <= 65535
                then [AMovZ r n 0]
                else
                  if logicalImmediate bits n
                    then [AOrrI r zero n]
                    else wideParts r n bits 0 (score 0 < 0) True

registerCopy :: A64Reg -> A64Reg -> [A64Inst]
registerCopy d a =
  if number d == number a
    then []
    else [if floating d || floating a then AFMov d a else AMov d a]

load :: A64Reg -> Source -> [A64Inst]
load d x = case x of
  At p -> case p of
    Register r -> registerCopy d r
    Stack off -> stackAccess True 64 d (X 9) off
  Number n -> constant d n
  Address name -> [AAddress d name]

store :: Int -> Int -> Source -> [A64Inst]
store width offset x =
  let write r = stackAccess False width r (X 9) offset
      scratch = if width < 64 then W 8 else X 8
      normal = L.append (load (X 8) x) (write scratch)
   in case x of
        Number 0 -> write (if width < 64 then WZR else XZR)
        At p -> case p of
          Register r -> case r of
            X n -> write (if width < 64 then W n else r)
            _ -> write r
          _ -> normal
        _ -> normal

transfer :: Transfer -> [A64Inst]
transfer (Transfer d x) = case d of
  Register r -> load r x
  Stack off -> store 64 off x

reads :: Place -> Transfer -> Bool
reads p (Transfer _ x) = case x of
  At a -> same a p
  _ -> False

needed :: Transfer -> Bool
needed t = case t of
  Transfer dst _ -> L.not (reads dst t)

-- x16 may hold an indirect target throughout argument setup. x8 and
-- x9 are memory/address scratch. x17 is reserved for an entire cycle,
-- including cycles involving SIMD values and stack slots.
replaceSource :: Place -> Transfer -> Transfer
replaceSource old t = case t of
  Transfer d _ -> if reads old t then Transfer d (At (Register (X 17))) else t

appendRev :: forall a. [a] -> [a] -> [a]
appendRev acc xs = L.foldlStrict (\ys y -> y : ys) acc xs

mapStrict :: forall a b. (a -> b) -> [a] -> [b]
mapStrict f xs = L.reverse (L.foldlStrict (\acc x -> let y = f x in seq y (y : acc)) [] xs)

filterStrict :: forall a. (a -> Bool) -> [a] -> [a]
filterStrict keep xs = L.reverse (L.foldlStrict (\acc x -> if keep x then x : acc else acc) [] xs)

data SplitReady = NoReady | FoundReady [Transfer] Transfer [Transfer]

-- Strictly tail-recursive prefix scan avoiding non-tail L.break/L.span.
splitReady :: (Transfer -> Bool) -> [Transfer] -> [Transfer] -> SplitReady
splitReady isReady revBefore remaining =
  seq
    revBefore
    ( case remaining of
        [] -> NoReady
        op : after ->
          if isReady op
            then FoundReady revBefore op after
            else splitReady isReady (op : revBefore) after
    )

-- Strictly tail-recursive parallel move scheduler.
-- x16 may hold an indirect target throughout argument setup. x8 and
-- x9 are memory/address scratch. x17 is reserved for an entire cycle,
-- including cycles involving SIMD values and stack slots.
schedule :: [Transfer] -> [A64Inst]
schedule initial = L.reverse (go [] initial)
  where
    go rev todo =
      seq
        rev
        ( case todo of
            [] -> rev
            Transfer first _ : _ ->
              let ready (Transfer dst _) = L.not (L.any (reads dst) todo)
               in case splitReady ready [] todo of
                    FoundReady revBefore op after ->
                      let rest = appendRev after revBefore
                       in seq rest (go (appendRev rev (transfer op)) rest)
                    NoReady ->
                      let save = load (X 17) (At first)
                          replaced = mapStrict (replaceSource first) todo
                       in seq replaced (go (appendRev rev save) replaced)
        )

-- Short parallel copies dominate calls and block edges. Keep source
-- order where possible and use the same cycle register as the scheduler.
transferPair :: Transfer -> Transfer -> [A64Inst]
transferPair a@(Transfer first _) b@(Transfer second _) =
  if L.not (needed a)
    then if needed b then transfer b else []
    else
      if L.not (needed b)
        then transfer a
        else
          if L.not (reads first b)
            then L.append (transfer a) (transfer b)
            else
              if L.not (reads second a)
                then L.append (transfer b) (transfer a)
                else L.concat [load (X 17) (At first), transfer a, transfer (Transfer second (At (Register (X 17))))]

parallel :: [Transfer] -> [A64Inst]
parallel moves = case moves of
  [] -> []
  [a] -> if needed a then transfer a else []
  [a, b] -> transferPair a b
  _ -> schedule (filterStrict needed moves)

copyGroup :: Env -> [(A64Reg, Operand)] -> [A64Inst]
copyGroup env moves =
  parallel (L.map (\(d, a) -> Transfer (place env d) (source env a)) moves)

-- Normalize the register *before* the parallel moves. Bits above an
-- incoming scalar argument or return width are not portable ABI data.
normalize :: Int -> LowType -> [A64Inst]
normalize n ty =
  let w = bitWidth ty
      r = W n
   in if w == 64 then [] else if w == 32 then [AMov r r] else [AUBFX r r 0 w]

data Moves = Moves [A64Inst] [Transfer] [A64Inst]

receive :: Env -> [(Int, LowType)] -> [A64Inst]
receive env bindings = case bindings of
  [] -> []
  [(v, ty)] ->
    let reg = if isDouble ty then D 0 else X 0
        value = Transfer (location env v) (At (Register reg))
     in L.append (normalize 0 ty) (transfer value)
  [(v, t), (w, u)] ->
    let a = if isDouble t then D 0 else X 0
        n = if isDouble t == isDouble u then 1 else 0
        b = if isDouble u then D n else X n
        moves = transferPair (Transfer (location env v) (At (Register a))) (Transfer (location env w) (At (Register b)))
     in L.append (normalize 0 t) (L.append (normalize n u) moves)
  _ -> receiveMany env bindings

receiveMany :: Env -> [(Int, LowType)] -> [A64Inst]
receiveMany env bindings =
  let variant = case env of
        Env abi _ _ _ -> abi
      step (v, ty) loc rest = case rest of
        Moves early moves late ->
          let dst = location env v
           in case loc of
                Register r ->
                  let pre = case r of
                        X n -> normalize n ty
                        _ -> []
                   in Moves (L.append pre early) (Transfer dst (At loc) : moves) late
                Stack off ->
                  let bits = stackWidth ty
                      offset = case env of
                        Env _ _ frame _ -> frameSize frame + off
                      temp = if bits < 64 then W 8 else X 8
                      prepare = stackAccess True bits temp (X 9) offset
                      mask = if bitWidth ty == 1 then [AAndI (W 8) (W 8) 1] else []
                      put = transfer (Transfer dst (At (Register (X 8))))
                   in Moves early moves (L.append prepare (L.append mask (L.append put late)))
   in case argumentsFor variant (L.map L.snd bindings) of
        Arguments places _ -> case pairMoves step bindings places of
          Moves early moves late -> L.append early (L.append (parallel moves) late)

pairMoves :: forall a. (a -> Place -> Moves -> Moves) -> [a] -> [Place] -> Moves
pairMoves step xs slots =
  let zipRev acc as ps =
        seq
          acc
          ( case as of
              [] -> acc
              x : more -> case ps of
                [] -> acc
                p : rest -> zipRev ((x, p) : acc) more rest
          )
      foldMoves acc pairs = case acc of
        Moves _ _ _ -> case pairs of
          [] -> acc
          (x, p) : rest -> foldMoves (step x p acc) rest
   in foldMoves (Moves [] [] []) (zipRev [] xs slots)

-- Stack arguments must be written before register arguments overwrite
-- any of their sources. A true tail call uses the incoming stack area.
send :: Env -> Int -> [(LowType, Operand)] -> [A64Inst]
send env base args = case args of
  [] -> []
  [(t, x)] -> load (if isDouble t then D 0 else X 0) (source env x)
  [(t, x), (u, y)] ->
    let a = if isDouble t then D 0 else X 0
        n = if isDouble t == isDouble u then 1 else 0
        b = if isDouble u then D n else X n
     in transferPair (Transfer (Register a) (source env x)) (Transfer (Register b) (source env y))
  [(t, x), (u, y), (v, z)] ->
    if isDouble t || isDouble u || isDouble v
      then sendMany env base args
      else parallel [Transfer (Register (X 0)) (source env x), Transfer (Register (X 1)) (source env y), Transfer (Register (X 2)) (source env z)]
  _ -> sendMany env base args

sendMany :: Env -> Int -> [(LowType, Operand)] -> [A64Inst]
sendMany env base args =
  let variant = case env of
        Env abi _ _ _ -> abi
      step (ty, arg) loc rest = case rest of
        Moves early moves late ->
          let x = source env arg
           in case loc of
                Register _ -> Moves early (Transfer loc x : moves) late
                Stack off -> Moves (L.append (store (stackWidth ty) (base + off) x) early) moves late
   in case argumentsFor variant (L.map L.fst args) of
        Arguments places _ -> case pairMoves step args places of
          Moves early moves _ -> L.append early (parallel moves)

-- An ordinary indirect call can use its assigned register when no
-- outgoing argument writes that register. Argument setup reserves
-- x8, x9 and x17 for scratch. True tails always use x16: restoring
-- the caller's frame may overwrite any callee-saved register.
callTarget :: Bool -> Source -> [(LowType, Operand)] -> A64Reg
callTarget jump src args = case src of
  At (Register r@(X n)) ->
    let untouched i remaining = case remaining of
          [] -> True
          (ty, _) : more ->
            if isDouble ty then untouched i more else i > 0 && untouched (i - 1) more
        safe = (n >= 10 && n <= 15) || (n >= 19 && n <= 28) || (n >= 0 && n < 8 && untouched n args)
     in if jump || L.not safe then X 16 else r
  _ -> X 16

-- Only ordinary Calls may consume a transient frame. True Tails never wrap in
-- a transient frame, and functions with any demoted Tail stay entry-framed.
invoke :: Env -> Bool -> Operand -> [(LowType, Operand)] -> [(Int, LowType)] -> [A64Inst]
invoke env tail target args results = case env of
  Env abi _ frame transient ->
    let save code = case transient of
          Nothing -> code
          Just tmp -> if tail then code else L.append (prologue tmp) (L.append code (epilogue tmp))
        jump = tail && canTailFor abi frame args
        pass = send env (if jump then frameSize frame else 0) args
        finish call =
          if jump
            then L.append (epilogue frame) [call]
            else
              if tail
                then call : L.append (epilogue frame) [ARet]
                else call : receive env results
     in case target of
          Symbol name -> save (L.append pass (finish (if jump then ABTail name else ABL name)))
          _ ->
            let src = source env target
                r = callTarget jump src args
                setup = load r src
             in save (L.append setup (L.append pass (finish (if jump then ABR r else ABLR r))))
