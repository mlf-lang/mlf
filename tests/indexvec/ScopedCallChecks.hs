{-# LANGUAGE OverloadedStrings #-}
module ScopedCallChecks (checks) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (forM_,unless)
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Syntax as X
import qualified Data.Map.Lazy as Env
import Data.List (isInfixOf)

name i = T.XName i "same hint"
v = IR.CVar . name
lam i = IR.CLam (name i) IR.RepPtr
app = IR.mkApp
letB i rhs body = IR.CLet (name i) IR.RepPtr rhs body
n = IR.CInt
arity = IM.fromList [(10,2),(20,1)]
call i = app (v i)
add a b = app (IR.CPrim T.PAddInt) [a,b]
run = flip O.runFresh 1000 . O.scopeWorkerCalls True arity

check label yes = unless yes (error label)
same = X.equalErased
-- Independent lazy evaluator for the small pure subset used below.
data V = I Int | F (V -> V) | Tag [V]
asInt (I i) = i
apply (F f) x = f x
value env term = case term of
  IR.CInt i -> I (fromIntegral i)
  IR.CVar x -> env Env.! O.nameId x
  IR.CLam x _ b -> F (\val -> value (Env.insert (O.nameId x) val env) b)
  IR.CApp a b -> apply (value env a) (value env b)
  IR.CLet x _ a b -> value (Env.insert (O.nameId x) (value env a) env) b
  IR.CLetRec ds b -> let inside = Env.union (Env.fromList [(O.nameId x,value inside t)|(x,_,t)<-ds]) env in value inside b
  IR.CPrim T.PAddInt -> F (\a -> F (\b -> I (asInt a + asInt b)))
  IR.CCase s _ _ [IR.CoreAlt (T.XConstructorPattern _ fields) b] ->
    case value env s of
      Tag vs -> value (Env.union (Env.fromList [(O.nameId x,z)|(T.Just x,z)<-zip fields vs]) env) b
  _ -> error "unexpected evaluator case"

checks = do
  let q = call 10 [v 1,v 2]
      q2 = call 10 [v 2,v 1]
      one = call 20 [v 1]
      pair a b = IR.CoreAlt (T.XConstructorPattern "Node" [T.Just (name a)]) b
      clause k v0 = IR.CCase (v k) T.Nothing IR.RepPtr [pair 8 v0]
      strictEnv = Env.fromList [(1,I 2),(2,I 5),(3,error "early argument"),
        (4,error "later argument"),(5,Tag [I 27]),(9,F id),
        (10,F (\a -> F (\b -> I (asInt a * 11 + asInt b)))),
        (20,F (\a -> I (asInt a * 7)))]
      obs env t k = try (evaluate (asInt (apply (value env t) (I k)))) :: IO (Either ErrorCall Int)
      norm = either (\e -> Left (takeWhile (/='\n') (displayException e))) Right
      tests = [
        (lam 8 q,[(1000,q)],lam 8 (v 1000)),
        (lam 8 (add q q2),[(1000,q),(1001,q2)],lam 8 (add (v 1000) (v 1001))),
        (lam 8 (call 10 [v 1,v 8]),[],lam 8 (call 10 [v 1,v 8])),
        (lam 8 (call 10 [v 1]),[],lam 8 (call 10 [v 1])),
        (lam 8 (call 10 [one,v 2]),[(1000,one)],lam 8 (call 10 [v 1000,v 2])),
        (lam 8 (letB 10 (lam 9 (v 9)) (call 10 [v 1,v 2])),[],
                  lam 8 (letB 10 (lam 9 (v 9)) (call 10 [v 1,v 2]))),
        (lam 8 (letB 2 (n 4) q),[],lam 8 (letB 2 (n 4) q)),
        (lam 7 (clause 5 (call 10 [v 1,v 8])),[],lam 7 (clause 5 (call 10 [v 1,v 8]))),
        (lam 7 (clause 5 q),[(1000,q)],lam 7 (clause 5 (v 1000))),
        (lam 7 (IR.CLetRec [(name 8,IR.RepPtr,call 10 [v 8,v 1])] q),[(1000,q)],
                lam 7 (IR.CLetRec [(name 8,IR.RepPtr,call 10 [v 8,v 1])] (v 1000))),
        (lam 7 (wrappedUse q),[(1000,q)],lam 7 (wrappedUse (v 1000)))]
      checkTerm t = let (((fl,b),_))=run t in O.wrapScopeCalls fl b
  forM_ tests $ \(term, floats, result) -> do
    let ((actual,body),next) = run term
    check "different float set" (length actual==length floats && and
       [O.nameId key==want && same term' expect|((key,term'),(want,expect))<-zip actual floats])
    check "moved a binding across the wrong scope" (same body result && next==1000+fromIntegral (length floats))
  let programs=[lam 7 q,lam 7 (add q q2),lam 7 (letB 1 (v 7) q),
                lam 7 (clause 5 (call 10 [v 8,v 1])),
                lam 7 (letB 6 (call 10 [v 3,v 4]) (n 29)),lam 7 (call 10 [v 3,v 4]),
                lam 7 (call 10 [v 4,v 3]),lam 7 (call 10 [v 7,v 2]),
                lam 7 (IR.CLetRec [(name 8,IR.RepPtr,one)] (call 10 [v 8,v 2]))]
  forM_ programs $ \t -> forM_ [-9,0,5,19] $ \k -> do
    a<-obs strictEnv t k; b<-obs strictEnv (checkTerm t) k
    check "changed independent evaluation outcome" (norm a == norm b)
  -- A callback forced only to WHNF must not demand its captured exception.
  _ <- evaluate (value strictEnv (checkTerm (lam 7 (call 10 [v 3,v 4]))))
  early<-obs strictEnv (checkTerm (lam 7 (call 10 [v 3,v 4]))) 0
  late<-obs strictEnv (checkTerm (lam 7 (call 10 [v 4,v 3]))) 0
  check "preserve leftmost demand" (either (isInfixOf "early argument".displayException) (const False) early &&
    either (isInfixOf "later argument".displayException) (const False) late)
  return ()
  where
    wrappedUse q = letB 40 q (v 40)
