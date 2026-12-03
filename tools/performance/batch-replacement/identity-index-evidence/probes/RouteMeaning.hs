{-# LANGUAGE OverloadedStrings #-}
module Main where
import Control.Monad (forM_, unless)
import qualified Bootstrap.Data as D
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.Map as M
import qualified Bootstrap.Runtime as R
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Check as C
import qualified Bootstrap.X.Syntax as X
import qualified MLF.Host.Base as B

term width =
  let name i = T.XName i "n"
      var i = T.XVarTerm (name i)
      int = T.XCon "Int" []
      plus x y = T.XApp (T.XApp (T.XPrimitive T.PAddInt []) x) y
      value i = T.XAbs (name (100+i)) int (plus (var (100+i)) (var 99))
      bind i = T.XLet (name i) (value i)
      numbers = [1..width]
      body = foldr plus (T.XIntTerm 0) [T.XApp (var i) (T.XIntTerm i) | i <- numbers]
  in T.XAbs (name 99) int (foldr bind body numbers)

main = do
  env <- case D.validateDeclarations [] of
    T.Right ok -> pure ok
    T.Left msg -> fail (B.unpack msg)
  forM_ [2,16] $ \width -> do
    let program = term width
    case C.checkClosed program of
      T.Left msg -> fail (B.unpack msg)
      T.Right _ -> pure ()
    forM_ [-9,0,37] $ \x -> do
      let want = width * (width+1) `div` 2 + width*x
      forM_ [X.erase program,O.optimizeCheckedTerm program] $ \f ->
        case R.integer (R.evaluate env (R.REnv M.empty) (T.XEApp f (T.XEInt x))) of
          T.Left msg -> fail (B.unpack msg)
          T.Right actual -> unless (actual==want) (fail (show (width,x,want,actual)))
      print (width,x,want)
