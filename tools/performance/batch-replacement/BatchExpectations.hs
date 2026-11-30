{-# LANGUAGE OverloadedStrings #-}
module BatchExpectations where

import Prelude
import qualified Bootstrap.Types as T
import qualified MLF.Host.Base as B

n :: B.Int -> T.XName
n i = T.XName i "same-hint"
v :: B.Int -> T.XErased
v = T.XEVar . n
app :: T.XErased -> [T.XErased] -> T.XErased
app = foldl T.XEApp
pair :: T.XErased -> T.XErased -> T.XErased
pair a b = app (T.XEConstructor "(,)") [a,b]
p :: T.Primitive -> [T.XErased] -> T.XErased
p = app . T.XEPrimitive
ret :: T.XErased -> T.XErased
ret a = p T.PIOReturn [a]
bind :: T.XErased -> B.Int -> T.XErased -> T.XErased
bind action binder body = p T.PIOBind [action,T.XEAbs (n binder) body]
ident :: B.Int -> T.XErased
ident i = T.XEAbs (n i) (v i)

-- In one pass the eligible identity lambda is copied at each use. Full
-- optimization also beta-reduces it. Each row supplies the exact residual
-- tree and the number of fresh names consumed in each stage.
data Stages = Stages (T.XErased, B.Int) (T.XErased, B.Int) T.XErased

native :: B.Int -> T.XName
native i = T.XName i "native"
copied :: B.Int -> T.XErased
copied i = T.XEAbs (native i) (T.XEVar (native i))

generatedStages :: B.Int -> B.Int -> [Stages]
generatedStages k seed =
 let base = 100 + 20*k
     number = T.XEInt k
     call i = T.XEApp (copied i) number
     lam a x = T.XEAbs a (pair x (T.XEVar a))
     rec a x = T.XELetRec [(a,pair x (T.XEVar a))] (T.XEVar a)
     branch a x = T.XECase (v 7)
       [T.XErasedAlternative (T.XConstructorPattern "Box" [T.Just a]) (pair x (T.XEVar a)),
        T.XErasedAlternative (T.XDefaultPattern T.Nothing) (v 8)]
     -- Work first freshens the input let and its parameter. A surviving
     -- binder takes the next identity; public optimize renumbers it from 0.
     row passTree passUsed normalized workUsed =
       Stages (passTree,seed+passUsed) (normalized (seed+2),seed+workUsed) (normalized 0)
 in [row (call seed) 1 (const number) 3,
     row (pair (call seed) (v 9)) 1 (const (pair number (v 9))) 3,
     row (lam (n (base+2)) (call seed)) 1 (\i -> lam (native i) number) 4,
     row (T.XELet (n (base+3)) (pair (v 8) (call seed)) (v (base+3))) 1
       (const (pair (v 8) number)) 4,
     row (rec (n (base+4)) (call seed)) 1 (\i -> rec (native i) number) 4,
     row (branch (n (base+5)) (call seed)) 1 (\i -> branch (native i) number) 4,
     row (pair (call seed) (call (seed+1))) 2 (const (pair number number)) 4,
     row (T.XELet (n base) (v 8) (v base)) 0 (const (v 8)) 2,
     row (app (copied seed) [v 8,number]) 1 (const (T.XEApp (v 8) number)) 3,
     row (pair (copied seed) (v 8)) 1 (\i -> pair (copied i) (v 8)) 3]

-- Reduce each chain directly from its fixture definition. Copies are allocated
-- from the innermost let out; public optimize leaves only integer pairs.
chainStages :: Bool -> B.Int -> B.Int -> Stages
chainStages dependent size seed =
 let indices = [1..size]
     tuple = foldr pair (T.XEInt 0)
     binder i = native (seed+size-i)
     apply i = T.XEApp (copied (seed+size-i)) (T.XEInt i)
     worker i = let arg = T.XEVar (binder i)
                    body = if i == 1 then pair arg (T.XEInt 0)
                           else T.XEApp (worker (i-1)) (pair arg (T.XEInt i))
                in T.XEAbs (binder i) body
     passTree = if dependent then T.XEApp (worker size) (T.XEInt 0) else tuple (map apply indices)
     folded = if dependent then pair (foldl pair (T.XEInt 0) (map T.XEInt [size,size-1..2])) (T.XEInt 0)
              else tuple (map T.XEInt indices)
 in Stages (passTree,seed+size) (folded,seed+3*size) folded

polyStages :: B.Int -> B.Int -> B.Int -> Stages
polyStages size copies seed =
 let occurrence j =
       let worker i =
             let first = seed + 2*((size-i)*copies+j-1)
                 step = native first
                 arg = native (first+1)
                 previous = if i == 1 then T.XEVar arg
                            else app (worker (i-1)) [T.XEVar step,T.XEVar arg]
             in T.XEAbs step (T.XEAbs arg (T.XEApp (T.XEVar step) previous))
       in app (worker size) [ident (40000+j),T.XEInt j]
     calls = [1..copies]
     values = foldr1 pair (map T.XEInt calls)
     -- Two parameter slots per worker per occurrence for the pass. Full
     -- optimization also copies each original let/step/arg triple and each
     -- callback; applying the identity consumes one further slot per step.
 in Stages (foldr1 pair (map occurrence calls),seed+2*size*copies)
           (values,seed+3*size*(copies+1)+copies) values

-- The outer and inner simple bindings straddle a middle binding that either
-- duplicates a small lambda, copies a large lambda once, or remains shared.
data SparseCase = RepeatedSmall | LargeLambda | SharedAddition

sparseStages :: SparseCase -> B.Int -> Stages
sparseStages shape seed =
 let zero = T.XEInt 0
     frame middle first lastCall = pair first (pair middle lastCall)
     call i = T.XEApp (copied i)
     nested arg = foldr pair arg (replicate 50 (v 9))
     add = p T.PAddInt [T.XEInt 1,T.XEInt 2]
     bound a = T.XELet a add (frame (T.XEVar a) zero zero)
 in case shape of
     RepeatedSmall ->
          let mid = pair (call (seed+1) zero) (call (seed+2) (T.XEInt 1))
              result = frame (pair zero (T.XEInt 1)) zero zero
          in Stages (frame mid (call (seed+3) zero) (call seed zero),seed+4) (result,seed+10) result
     LargeLambda ->
          let a = native (seed+1)
              mid = T.XEApp (T.XEAbs a (nested (T.XEVar a))) zero
              result = frame (nested zero) zero zero
          in Stages (frame mid (call (seed+2) zero) (call seed zero),seed+3) (result,seed+9) result
     SharedAddition -> Stages (T.XELet (n 2) add (frame (v 2) (call (seed+1) zero) (call seed zero)),seed+2)
                 (bound (native (seed+2)),seed+7) (bound (native 0))

ioStages :: B.String -> Bool -> B.Int -> Stages
ioStages errorMessage continuation seed =
 let shared a b body =
       let twice = p T.PAddInt [T.XEVar b,T.XEVar b]
       in T.XELet a (p T.PPanic [T.XEString errorMessage])
            (T.XELet b (p T.PAddInt [T.XEVar a,T.XEInt 1]) (body twice))
     residual a b c = shared a b $ \twice -> case continuation of
       False -> p T.PIfThenElse [T.XEBool False,ret twice,ret (T.XEInt 0)]
       True -> p T.PIOBind [p T.PPanic [T.XEString "first failure"],T.XEAbs c (ret twice)]
 in Stages (residual (n 10) (n 0) (n 20),seed)
           (residual (native seed) (native (seed+1)) (native (seed+3)),seed+if continuation then 4 else 3)
           (residual (native 0) (native 1) (native 2))

arrayStages :: B.Int -> Stages
arrayStages seed =
 let zero = T.XEInt 0
     result a x y z =
       let chain action binder body = p T.PIOBind [action,T.XEAbs binder body]
       in T.XELet a (p T.PNewIntArray [T.XEInt 1,zero])
            (chain (T.XEVar a) x (chain (T.XEVar a) y
              (chain (p T.PWriteIntArray [T.XEVar x,zero,T.XEInt 42]) z
                     (p T.PReadIntArray [T.XEVar y,zero]))))
 in Stages (result (n 0) (n 20) (n 21) (n 22),seed)
           (result (native (seed+1)) (native (seed+3)) (native (seed+4)) (native (seed+5)),seed+6)
           (result (native 0) (native 1) (native 2) (native 3))

admittedStages :: B.Int -> Stages
admittedStages seed =
 let hidden = p T.PPanic [T.XEString "hidden"]
     seven = T.XEInt 7
     conditional a b = p T.PIfThenElse [T.XEBool False,ret (p T.PAddInt [a,b]),ret (T.XEInt 0)]
     shared i = T.XELet (native i) hidden (T.XEVar (native i))
 in Stages (conditional (T.XEApp (copied (seed+1)) hidden) (T.XEApp (copied seed) seven),seed+2)
           (conditional (shared (seed+5)) seven,seed+6) (conditional (shared 0) seven)
