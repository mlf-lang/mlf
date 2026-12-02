{-# LANGUAGE OverloadedStrings #-}
module IdentityBoundChecks (run) where

import Control.Monad (forM_, unless)
import Control.Exception (ErrorCall, displayException, evaluate, try)
import Data.Int (Int64)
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
  let observed ids = do
        answer <- try (evaluate (I.size ids)) :: IO (Either ErrorCall Int64)
        pure (either (Left . takeWhile (/= '\n') . displayException) Right answer)
      same label before after = do
        a <- observed before
        b <- observed after
        unless (a == b) (fail (label ++ ": " ++ show (a,b)))
      terms = [T.XApp (var (error "left id")) (var (error "right id")),
               T.XApp (error "left shape") (var (error "right id")),
               T.XApp (var (error "left id")) (error "right shape"),
               T.XLetRec (error "bindings") (var (error "body id")),
               T.XWithData (error "unused declarations") (T.XStringTerm (error "unused literal"))]
      types = [T.XApply (error "left shape") (T.XVar (T.XTyVar (error "right id"))),
               T.XForall (T.XTyVar (error "binder")) (error "bound") (error "body"),
               T.XCon (error "unused type name") []]
      proofs = [T.XThen (T.XHyp (T.XTyVar (error "left id"))) (T.XIntro (T.XTyVar (error "right id"))),
                T.XOuter (T.XTyVar (error "binder")) (error "body"),T.XElim]
  forM_ [I.singleton 3,error "initial set"] $ \start -> do
    forM_ terms $ \t -> same "term identity demand"
      (Separate.foldTermIdentities I.insert t start) (Separate.termIdentities t start)
    forM_ types $ \t -> same "type identity demand"
      (Separate.foldTypeIdentities I.insert t start) (Separate.typeIdentities t start)
    forM_ proofs $ \p -> same "proof identity demand"
      (Separate.foldComputationIdentities I.insert p start) (Separate.computationIdentities p start)
  let long = foldr (T.XApp . var) (var 0) [1..40000]
  unless (I.size (Separate.termIdentities long (I.singleton 3)) == 40001)
    (fail "lost an identity in a long application")
