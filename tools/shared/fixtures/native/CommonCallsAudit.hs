{-# LANGUAGE OverloadedStrings #-}
module Main where
import Control.Monad (unless, forM_)
import System.Environment (getArgs)
import System.Exit (exitSuccess)
import qualified Bootstrap.Types as T
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Data as D
import qualified Bootstrap.Runtime as R
import qualified MLF.Host.Base as B
import qualified MLF.Primitive as P
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.Set as S
import qualified Bootstrap.Map as M
import qualified Bootstrap.X.Syntax as X

n :: P.Int -> T.XName
n i = T.XName i "same-hint"
v :: P.Int -> IR.CoreExpr
v = IR.CVar . n
lam :: T.XName -> IR.CoreExpr -> IR.CoreExpr
lam name = IR.CLam name IR.RepPtr
app :: IR.CoreExpr -> [IR.CoreExpr] -> IR.CoreExpr
app = IR.mkApp
f :: [IR.CoreExpr] -> IR.CoreExpr
f = app (v 0)
pair :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
pair a b = app (IR.CCon "(,)") [a,b]
rhs :: IR.CoreExpr
rhs = lam (n 1) (app (IR.CPrim T.PConcatString) [v 1,v 90])
rhs2 :: IR.CoreExpr
rhs2 = lam (n 1) (lam (n 2) (pair (v 1) (v 2)))
check :: String -> Bool -> IR.CoreExpr -> IR.CoreExpr -> IO ()
check label wanted value body = do
 let result = fst (O.runFresh (O.specializeSharedValue (n 0) (O.indexUses value) (O.indexUses body)) 1000)
 case result of
  T.Nothing -> unless (not wanted) (fail (label ++ ": unexpectedly refused"))
  T.Just indexed -> do
   unless wanted (fail (label ++ ": unexpectedly admitted"))
   let output = O.useTerm indexed
       old = IR.CLet (n 0) IR.RepPtr value body
   unless (A.sameNames (S.toList (O.free old)) (S.toList (O.free output)))
     (fail (label ++ ": changed free identities"))
   let expectedCounts = O.useCounts (O.indexUses output)
   unless (M.size (O.useCounts indexed) == M.size expectedCounts && all (\(key,count) -> M.findWithDefault O.compareName 0 key expectedCounts == count) (M.toList (O.useCounts indexed)))
     (fail (label ++ ": stale cached use counts"))
   case output of
    IR.CLet actual _ _ _ -> unless (O.eqName actual (n 0)) (fail (label ++ ": changed original binder"))
    _ -> fail (label ++ ": lost lazy let boundary")
 putStrLn ("PASS " ++ label)
primitive :: T.Primitive -> [IR.CoreExpr] -> IR.CoreExpr
primitive p = app (IR.CPrim p)
ret :: IR.CoreExpr -> IR.CoreExpr
ret a = primitive T.PIOReturn [a]
bind :: IR.CoreExpr -> P.Int -> IR.CoreExpr -> IR.CoreExpr
bind action binder body = primitive T.PIOBind [action,lam (n binder) body]
rawSemantics :: String -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> Maybe String -> IO ()
rawSemantics label initial value body expectedError = do
 ds <- case D.validateDeclarations [] of
  T.Left message -> fail (B.unpack message)
  T.Right env -> pure env
 let original = IR.CLet (n 10) IR.RepPtr initial (IR.CLet (n 0) IR.RepPtr value body)
 contracted <- case fst (O.runFresh (O.specializeSharedValue (n 0) (O.indexUses value) (O.indexUses body)) 1000) of
  T.Nothing -> fail (label ++ ": transformation was not exercised")
  T.Just indexed -> pure (IR.CLet (n 10) IR.RepPtr initial (O.useTerm indexed))
 forM_ [original,contracted,O.optimize contracted] $ \term -> do
  result <- R.runAction [] ds (R.evaluate ds (R.REnv M.empty) term)
  case (result,expectedError) of
   (T.Left actual,Just expected) -> unless (B.unpack actual == expected) (fail (label ++ ": wrong failure order"))
   (T.Right answer,Nothing) -> case R.integer answer of
    T.Right 0 -> pure ()
    _ -> fail (label ++ ": wrong integer observation")
   _ -> fail (label ++ ": changed action outcome")
 putStrLn ("PASS " ++ label)

main :: IO ()
main = do
 args <- getArgs
 selected <- case args of
  [] -> pure Nothing
  ["--exact", label] -> pure (Just label)
  _ -> fail "usage: common-calls-audit [--exact LABEL]"
 let runCase label action = case selected of
      Nothing -> action
      Just target -> if target == label then action >> exitSuccess else pure ()
     two args = pair (f args) (f args)
 forM_
  [ ("identical-outer-vector",True,rhs,two [v 10])
  , ("different-identity-same-hint",False,rhs,pair (f [v 10]) (f [v 11]))
  , ("inner-lambda-variable",False,rhs,lam (n 10) (two [v 10]))
  , ("separate-inner-lambdas",False,rhs,pair (lam (n 10) (f [v 10])) (lam (n 11) (f [v 11])))
  , ("inner-let-variable",False,rhs,IR.CLet (n 10) IR.RepPtr (v 11) (two [v 10]))
  , ("inner-recursive-variable",False,rhs,IR.CLetRec [(n 10,IR.RepPtr,v 11)] (two [v 10]))
  , ("inner-case-variable",False,rhs,IR.CCase (v 20) T.Nothing IR.RepPtr [IR.CoreAlt (T.XDefaultPattern (T.Just (n 10))) (two [v 10])])
  , ("outer-variable-under-lambdas",True,rhs,pair (lam (n 11) (f [v 10])) (lam (n 12) (f [v 10])))
  , ("single-use-forwarding",True,rhs,f [v 10])
  , ("escaping-bare-function",False,rhs,pair (f [v 10]) (v 0))
  , ("seq-observes-function",False,rhs,IR.mkSeqCore IR.RepPtr (v 0) (two [v 10]))
  , ("partial-application",False,rhs2,two [v 10])
  , ("oversaturated-application",False,rhs,two [v 10,v 11])
  , ("literal-argument-conservative",False,rhs,two [IR.CInt 1])
  , ("computed-argument-conservative",False,rhs,two [app (v 10) [v 11]])
  , ("non-lambda-rhs",False,v 99,two [v 10])
  , ("exact-two-parameter-vector",True,rhs2,two [v 10,v 11])
  , ("reversed-parameter-vector",False,rhs2,pair (f [v 10,v 11]) (f [v 11,v 10]))
  , ("self-argument-refused",False,rhs,two [v 0])
  ] $ \(label,wanted,value,body) -> runCase label (check label wanted value body)
 runCase "exact-lazy-contraction" $ do
  let expected = IR.CLet (n 0) IR.RepPtr (app (IR.CPrim T.PConcatString) [v 10,v 90]) (pair (v 0) (v 0))
  case fst (O.runFresh (O.specializeSharedValue (n 0) (O.indexUses rhs) (O.indexUses (two [v 10]))) 1000) of
   T.Just actual -> unless (X.equalErased (O.useTerm actual) expected) (fail "exact lazy contraction changed")
   T.Nothing -> fail "exact lazy contraction missing"
  putStrLn "PASS exact-lazy-contraction"
 let plusOne = lam (n 1) (primitive T.PAddInt [v 1,IR.CInt 1])
     repeated = primitive T.PAddInt [f [v 10],f [v 10]]
 runCase "raw-unused-bottom-laziness" $ rawSemantics "raw-unused-bottom-laziness"
   (primitive T.PPanic [IR.CString "unused argument"]) plusOne
   (primitive T.PIfThenElse [IR.CBool False,ret repeated,ret (IR.CInt 0)]) Nothing
 runCase "raw-earlier-failure-order" $ rawSemantics "raw-earlier-failure-order"
   (primitive T.PPanic [IR.CString "late argument"]) plusOne
   (bind (primitive T.PPanic [IR.CString "first failure"]) 20 (ret repeated)) (Just "first failure")
 let allocate = lam (n 1) (primitive T.PNewIntArray [IR.CInt 1,v 1])
     twoArrays = bind (f [v 10]) 20
       (bind (f [v 10]) 21
         (bind (primitive T.PWriteIntArray [v 20,IR.CInt 0,IR.CInt 42]) 22
           (primitive T.PReadIntArray [v 21,IR.CInt 0])))
 runCase "raw-fresh-arrays-each-execution" $ rawSemantics "raw-fresh-arrays-each-execution" (IR.CInt 0) allocate twoArrays Nothing
 unless (selected == Nothing) (fail "unknown common-call case")
 putStrLn "Independent common-call audit: 23 checks passed"
