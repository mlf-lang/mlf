{-# LANGUAGE OverloadedStrings #-}
module BatchExpectations where

import Prelude
import qualified Bootstrap.Types as T
import qualified Bootstrap.RuntimeIR as IR
import qualified MLF.Host.Base as B

n :: B.Int -> T.XName
n i = T.XName i "same-hint"
v :: B.Int -> IR.CoreExpr
v = IR.CVar . n
app :: IR.CoreExpr -> [IR.CoreExpr] -> IR.CoreExpr
app = foldl IR.CApp
pair :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
pair a b = app (IR.CCon "(,)") [a,b]
p :: T.Primitive -> [IR.CoreExpr] -> IR.CoreExpr
p = app . IR.CPrim
ret :: IR.CoreExpr -> IR.CoreExpr
ret a = p T.PIOReturn [a]
bind :: IR.CoreExpr -> B.Int -> IR.CoreExpr -> IR.CoreExpr
bind action binder body = p T.PIOBind [action,IR.CLam (n binder) IR.RepPtr body]
ident :: B.Int -> IR.CoreExpr
ident i = IR.CLam (n i) IR.RepPtr (v i)

-- In one pass the eligible identity lambda is copied at each use. Full
-- optimization also beta-reduces it. Each row supplies the exact residual
-- tree and the number of fresh names consumed in each stage.
data Stages = Stages (IR.CoreExpr, B.Int) (IR.CoreExpr, B.Int) IR.CoreExpr

native :: B.Int -> T.XName
native i = T.XName i "native"
copied :: B.Int -> IR.CoreExpr
copied i = IR.CLam (native i) IR.RepPtr (IR.CVar (native i))

generatedStages :: B.Int -> B.Int -> [Stages]
generatedStages k seed =
 let base = 100 + 20*k
     number = IR.CInt k
     call i = IR.CApp (copied i) number
     lam a x = IR.CLam a IR.RepPtr (pair x (IR.CVar a))
     rec a x = IR.CLetRec [(a,IR.RepPtr,pair x (IR.CVar a))] (IR.CVar a)
     branch a x = IR.CCase (v 7) T.Nothing IR.RepPtr
       [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just a]) (pair x (IR.CVar a)),
        IR.CoreAlt (T.XDefaultPattern T.Nothing) (v 8)]
     -- Work first freshens the input let and its parameter. A surviving
     -- binder takes the next identity; public optimize renumbers it from 0.
     row passTree passUsed normalized workUsed =
       Stages (passTree,seed+passUsed) (normalized (seed+2),seed+workUsed) (normalized 0)
 in [row (call seed) 1 (const number) 3,
     row (pair (call seed) (v 9)) 1 (const (pair number (v 9))) 3,
     row (lam (n (base+2)) (call seed)) 1 (\i -> lam (native i) number) 4,
     row (IR.CLet (n (base+3)) IR.RepPtr (pair (v 8) (call seed)) (v (base+3))) 1
       (const (pair (v 8) number)) 4,
     row (rec (n (base+4)) (call seed)) 1 (\i -> rec (native i) number) 4,
     row (branch (n (base+5)) (call seed)) 1 (\i -> branch (native i) number) 4,
     row (pair (call seed) (call (seed+1))) 2 (const (pair number number)) 4,
     row (IR.CLet (n base) IR.RepPtr (v 8) (v base)) 0 (const (v 8)) 2,
     row (app (copied seed) [v 8,number]) 1 (const (IR.CApp (v 8) number)) 3,
     row (pair (copied seed) (v 8)) 1 (\i -> pair (copied i) (v 8)) 3]

-- Reduce each chain directly from its fixture definition. Copies are allocated
-- from the innermost let out; public optimize leaves only integer pairs.
chainStages :: Bool -> B.Int -> B.Int -> Stages
chainStages dependent size seed =
 let indices = [1..size]
     tuple = foldr pair (IR.CInt 0)
     binder i = native (seed+size-i)
     apply i = IR.CApp (copied (seed+size-i)) (IR.CInt i)
     worker i = let arg = IR.CVar (binder i)
                    body = if i == 1 then pair arg (IR.CInt 0)
                           else IR.CApp (worker (i-1)) (pair arg (IR.CInt i))
                in IR.CLam (binder i) IR.RepPtr body
     passTree = if dependent then IR.CApp (worker size) (IR.CInt 0) else tuple (map apply indices)
     folded = if dependent then pair (foldl pair (IR.CInt 0) (map IR.CInt [size,size-1..2])) (IR.CInt 0)
              else tuple (map IR.CInt indices)
 in Stages (passTree,seed+size) (folded,seed+3*size) folded

polyStages :: B.Int -> B.Int -> B.Int -> Stages
polyStages size copies seed =
 let occurrence j =
       let worker i =
             let first = seed + 2*((size-i)*copies+j-1)
                 step = native first
                 arg = native (first+1)
                 previous = if i == 1 then IR.CVar arg
                            else app (worker (i-1)) [IR.CVar step,IR.CVar arg]
             in IR.CLam step IR.RepPtr (IR.CLam arg IR.RepPtr (IR.CApp (IR.CVar step) previous))
       in app (worker size) [ident (40000+j),IR.CInt j]
     calls = [1..copies]
     values = foldr1 pair (map IR.CInt calls)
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
 let zero = IR.CInt 0
     frame middle first lastCall = pair first (pair middle lastCall)
     call i = IR.CApp (copied i)
     nested arg = foldr pair arg (replicate 50 (v 9))
     add = p T.PAddInt [IR.CInt 1,IR.CInt 2]
     bound a = IR.CLet a IR.RepPtr add (frame (IR.CVar a) zero zero)
 in case shape of
     RepeatedSmall ->
          let mid = pair (call (seed+1) zero) (call (seed+2) (IR.CInt 1))
              result = frame (pair zero (IR.CInt 1)) zero zero
          in Stages (frame mid (call (seed+3) zero) (call seed zero),seed+4) (result,seed+10) result
     LargeLambda ->
          let a = native (seed+1)
              mid = IR.CApp (IR.CLam a IR.RepPtr (nested (IR.CVar a))) zero
              result = frame (nested zero) zero zero
          in Stages (frame mid (call (seed+2) zero) (call seed zero),seed+3) (result,seed+9) result
     SharedAddition -> Stages (IR.CLet (n 2) IR.RepPtr add (frame (v 2) (call (seed+1) zero) (call seed zero)),seed+2)
                 (bound (native (seed+2)),seed+7) (bound (native 0))

ioStages :: B.String -> Bool -> B.Int -> Stages
ioStages errorMessage continuation seed =
 let shared a b body =
       let twice = p T.PAddInt [IR.CVar b,IR.CVar b]
       in IR.CLet a IR.RepPtr (p T.PPanic [IR.CString errorMessage])
            (IR.CLet b IR.RepPtr (p T.PAddInt [IR.CVar a,IR.CInt 1]) (body twice))
     residual a b c = shared a b $ \twice -> case continuation of
       False -> p T.PIfThenElse [IR.CBool False,ret twice,ret (IR.CInt 0)]
       True -> p T.PIOBind [p T.PPanic [IR.CString "first failure"],IR.CLam c IR.RepPtr (ret twice)]
 in Stages (residual (n 10) (n 0) (n 20),seed)
           (residual (native seed) (native (seed+1)) (native (seed+3)),seed+if continuation then 4 else 3)
           (residual (native 0) (native 1) (native 2))

arrayStages :: B.Int -> Stages
arrayStages seed =
 let zero = IR.CInt 0
     result a x y z =
       let chain action binder body = p T.PIOBind [action,IR.CLam binder IR.RepPtr body]
       in IR.CLet a IR.RepPtr (p T.PNewIntArray [IR.CInt 1,zero])
            (chain (IR.CVar a) x (chain (IR.CVar a) y
              (chain (p T.PWriteIntArray [IR.CVar x,zero,IR.CInt 42]) z
                     (p T.PReadIntArray [IR.CVar y,zero]))))
 in Stages (result (n 0) (n 20) (n 21) (n 22),seed)
           (result (native (seed+1)) (native (seed+3)) (native (seed+4)) (native (seed+5)),seed+6)
           (result (native 0) (native 1) (native 2) (native 3))

admittedStages :: B.Int -> Stages
admittedStages seed =
 let hidden = p T.PPanic [IR.CString "hidden"]
     seven = IR.CInt 7
     conditional a b = p T.PIfThenElse [IR.CBool False,ret (p T.PAddInt [a,b]),ret (IR.CInt 0)]
     shared i = IR.CLet (native i) IR.RepPtr hidden (IR.CVar (native i))
 in Stages (conditional (IR.CApp (copied (seed+1)) hidden) (IR.CApp (copied seed) seven),seed+2)
           (conditional (shared (seed+5)) seven,seed+6) (conditional (shared 0) seven)
