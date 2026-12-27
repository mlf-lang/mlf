-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Main where

import qualified Bootstrap.Dependency as D
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.Std as S
import Bootstrap.Types
import qualified Bootstrap.X.Traversal as X
import MLF.Primitive

-- Depth 16,384. In the lambda chain, the innermost binder is 0.
nested :: String -> Bool
nested mode =
  let name i = XName i "v"
      wrap t i = case mode of
        "lambda" -> XAbs (name i) XBot t
        "let" -> XLet (name i) (XIntTerm 1) t
        "rec" -> XLetRec [(name i, XBot, XIntTerm 1)] t
        "left" -> XApp t (XIntTerm 1)
        "right" -> XApp (XIntTerm 1) t
        "bound" -> XApp (XVarTerm (name 0)) t
        "spine" -> XInstantiationSpine (name 0) [("C", False, t)]
        "case" -> XCase (XIntTerm 1) XBot [XAlternative (XDefaultPattern (Just (name i))) t]
        "forall" -> XTypeAbs (XTyVar i) XBot t
        _ -> panic "mode"
      outer = mode == "bound" || mode == "spine"
      last = if outer then 16381 else 16382
      term = S.foldlStrict wrap (XVarTerm (name 0)) (S.range 0 last)
      root = if outer then XAbs (name 0) XBot term else term
      closed = outer || mode == "lambda" || mode == "let" || mode == "rec" || mode == "case"
   in case X.freeNamesDecoded root of
        [] -> closed
        [XName i hint] -> S.not closed && i == 0 && hint == "v"
        _ -> False

-- The final row visits every open vertex before a single Leave.
backlinks :: Int -> Bool
backlinks end =
  let ids = S.range 0 end
      edges i = V.fromList (S.map V.fromInt (if i == end then ids else [i + 1]))
      rows = D.Rows (V.fromList (S.map edges ids))
   in case D.componentsById rows (S.map V.fromInt ids) of
        [members] -> S.eqList (\i j -> i == j) ids (S.map V.toInt members)
        _ -> False

-- Repeated ID, distinct hints, binder scope and left-to-right order.
occurrences :: Bool
occurrences =
  let x = XName 0 "x"
      v i hint = XVarTerm (XName i hint)
      hidden = v 0 "hidden"
      defs = [(x, XBot, XApp (v 1 "first") (v 2 "rec")), (XName 2 "y", XBot, hidden)]
      alt = XAlternative (XDefaultPattern (Just x)) (XApp hidden (v 1 "second"))
      body = XLetRec defs (XCase hidden XBot [alt, XAlternative (XDefaultPattern Nothing) (v 3 "third")])
      proj = XProjection [(x, XTyVar 4, Nothing)] x
      args = [("A", False, XAbs x XBot hidden), ("B", True, XLet x (v 0 "rhs") body), ("C", False, proj)]
      term = XApp (XInstantiationSpine (XName 5 "head") args) (v 0 "outside")
      expected = [XName 5 "head", XName 0 "rhs", XName 1 "first", XName 1 "second", XName 3 "third", XName 0 "outside"]
      same (XName i x1) (XName j x2) = i == j && x1 == x2
   in S.eqList same expected (X.freeNamesDecoded term) && S.eqList same expected (X.freeNames term)

unused :: XTerm -> [XName]
unused body = X.freeNames (XAbs (XName (panic "forced unused binder") "v") XBot body)

main :: IO ()
main = do
  mode <- getLine
  let ok = case mode of
        "8k" -> backlinks 8191
        "32k" -> backlinks 32767
        "occurrences" -> occurrences
        "unused" -> S.null (unused (XIntTerm 1))
        "bottom" -> S.null (unused (panic "forced body first"))
        _ -> nested mode
  if ok then putStrLn ("PASS " ++ mode) else panic "unexpected traversal result"
