{-# LANGUAGE OverloadedStrings #-}
module Main where
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.Map as M
import qualified Bootstrap.Types as T

main :: IO ()
main = do
  let x = T.XName 7 "x"
      body = O.beginPending (O.indexUses (T.XEVar x))
      state = O.ClosedCheckedPending body (error "removed forced") (const False) (const 1)
      rhs = O.indexUses (T.XEApp (T.XEConstructor "Box") (T.XEInt 0))
      (result, _) = O.runFresh (O.delayCheckedPending x rhs state) 100
      O.PendingBody _ queued _ _ = O.checkedBody result
  print (M.size queued)
