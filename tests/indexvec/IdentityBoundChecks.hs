{-# LANGUAGE OverloadedStrings #-}
module IdentityBoundChecks (run) where

import Control.Monad (forM_, unless)
import qualified Bootstrap.IntSet as I
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Types as T

run :: IO ()
run = do
  let name i = T.XName i "v"
      var i = T.XVarTerm (name i)
      build i body = T.XLetRec [(name (-i), T.XForall (T.XTyVar i) T.XBot (T.XVar (T.XTyVar (-i))), body)]
        (T.XCase (T.XTypeApp (var (-i)) (T.XThen (T.XIntro (T.XTyVar i)) (T.XOuter (T.XTyVar (-i)) T.XElim)))
          (T.XCon "T" [T.XApply (T.XVar (T.XTyVar i)) T.XBot])
          [T.XAlternative (T.XDefaultPattern (T.Just (name (-i))))
            (T.XInstantiationSpine (name i) [("K",False,T.XProjection [(name i,T.XTyVar (-i),T.Just (T.XTyVar i))] (name (-i)))])])
      samples = [T.XIntTerm 4, T.XBoolTerm True, T.XWithData [] (T.XStringTerm "x"),
                 T.XApp (var minBound) (var maxBound)] ++
                [iterate (build i) (var i) !! 4 | i <- [-23..23]]
  forM_ samples $ \term -> do
    let identities = I.toList (Separate.termIdentities term I.empty)
    forM_ [minBound,-7,0,9,maxBound] $ \lower ->
      unless (Separate.maximumTermIdentity lower term == foldr max lower identities) $
        fail "incorrect maximum term identity"
    unless (Separate.minimumTermIdentity term == foldr min 0 identities) $
      fail "incorrect minimum term identity"
