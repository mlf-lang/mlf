{-# LANGUAGE OverloadedStrings #-}
module Main where
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Check as C

main :: IO ()
main =
  let name i = T.XName i "n"
      var i = T.XVarTerm (name i)
      int = T.XCon "Int" []
      plus x y = T.XApp (T.XApp (T.XPrimitive T.PAddInt []) x) y
      value i = T.XAbs (name (100+i)) int (plus (var (100+i)) (var 99))
      bind i = T.XLet (name i) (value i)
      numbers = [1..16]
      body = foldr plus (T.XIntTerm 0) [T.XApp (var i) (T.XIntTerm i) | i <- numbers]
      term = T.XAbs (name 99) int (foldr bind body numbers)
  in case C.checkClosed term of
       T.Left _ -> error "typed probe rejected"
       T.Right _ -> print (O.maxIdentity (O.optimizeCheckedTerm term))
