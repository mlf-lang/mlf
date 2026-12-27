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

import qualified Bootstrap.X.Check as C
import qualified Bootstrap.X.Checked as X
import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive

right :: forall a. Either String a -> IO a
right result = case result of
  Left e -> panic e
  Right value -> ioReturn value

expect :: String -> Bool -> IO ()
expect label ok = if ok then putStrLn label else panic label

intType = XCon "Int" []

-- Traverse the entire inferred arrow chain, including the terminal atom.
matches :: Int -> XType -> Bool
matches count ty = case ty of
  XArrow (XCon name []) rest ->
    if count > 0 && name == "Int" then matches (count - 1) rest else False
  XCon name [] -> count == 0 && name == "Int"
  _ -> False

subject :: String -> XTerm
subject mode =
  let int = XIntTerm 1
      name i = XName i ""
      identity = XAbs (name 0) intType (XVarTerm (name 0))
      repeatTerm step start = S.foldlStrict step start (S.range 1 16383)
      left = S.foldlStrict (\t _ -> XThen t XRefl) XRefl (S.range 1 16381)
      forallInt = XTypeAbs (XTyVar 0) XBot int
      poly = XName 1 "p"
      use proof = XLet poly forallInt (XTypeApp (XVarTerm poly) proof)
      parameter = XTyVar 4
      pId = XTypeAbs parameter XBot (XAbs (name 0) (XVar parameter) (XVarTerm (name 0)))
      inst = XThen (XInner (XBottom intType)) XElim
      call t = XApp (XTypeApp (XVarTerm poly) inst) t
      one alt = [XAlternative (XDefaultPattern Nothing) alt]
      unknown = XVarTerm (XName 8 "missing")
   in case mode of
        "abs" -> repeatTerm (\t i -> XAbs (name i) intType t) (XVarTerm (name 1))
        "let" -> repeatTerm (\t i -> XLet (name i) int t) int
        "type-app" -> repeatTerm (\t _ -> XTypeApp t XRefl) int
        "arg" -> S.foldlStrict (\t _ -> XApp identity t) int (S.range 1 16381)
        "case" -> S.foldlStrict (\t _ -> XCase t intType (one int)) int (S.range 1 8190)
        "alt" -> S.foldlStrict (\t _ -> XCase int intType (one t)) int (S.range 1 8190)
        "rec" -> S.foldlStrict (\t i -> XLetRec [(name i,intType,t)] int) int (S.range 1 8190)
        "rhs" -> repeatTerm (\t i -> XLet (name i) t int) int
        "proof" -> XTypeApp int (S.foldlStrict (\t _ -> XThen XRefl t) XRefl (S.range 1 16381))
        "left" ->
          let ids = S.range 1 8191
              fn = S.foldlStrict (\t i -> XAbs (name i) intType t) int ids
           in S.foldlStrict (\t _ -> XApp t int) fn ids
        "steps" -> XTypeApp int left
        "variable" -> use (XThen left XElim)
        "direct" -> XLet poly pId (S.foldlStrict (\t _ -> call t) int (S.range 1 8190))
        "mixed" ->
          let wrap t i = XCase int intType (one (XLet (name i) (XApp identity (XTypeApp t XRefl)) int))
           in S.foldlStrict wrap int (S.range 1 4094)
        "cached" -> XLet poly pId (XApp (XTypeApp (XVarTerm poly) (XThen inst left)) int)
        "spine" -> XLet poly pId (XInstantiationSpine poly [("Int", False, int)])
        "bad-row" -> XLet poly pId (call (XBoolTerm True))
        "bad-arity" ->
          let proof = XThen (XInner (XBottom (XCon "IO" []))) XElim
           in XLet poly pId (XApp (XTypeApp (XVarTerm poly) proof) (panic "forced operand"))
        "bad-bound" ->
          let higher = XTypeAbs parameter (XBotKind (KArrow Star Star)) int
           in XTypeApp higher (XThen (XInner (XBottom intType)) (panic "forced later proof"))
        "bad-rec" ->
          let rows = [(name 1, intType, XBoolTerm True), (name 2, intType, panic "forced next rhs")]
           in XLetRec rows (panic "forced body")
        "bad-arg" -> XApp int unknown
        "bad-fn" -> XApp unknown (panic "forced argument")
        "bad-step" -> XTypeApp int (XThen XElim (panic "forced second proof"))
        "bad-var" -> use (XThen (XThen left (XHyp (XTyVar 4))) (panic "forced suffix"))
        "bad-kind" -> XTypeApp int (XThen left (XInner XRefl))
        "bad-body" -> XCase int intType (one (XBoolTerm True))
        _ -> panic mode

expected :: String -> String
expected mode = case mode of
  "bad-row" -> "application type mismatch"
  "bad-arity" -> "invalid type constructor arity: IO expects 1, got 0"
  "bad-bound" -> "Inst-Bot kind mismatch"
  "bad-rec" -> "recursive definition does not have its declared type"
  "bad-arg" -> "unbound term variable missing"
  "bad-fn" -> "unbound term variable missing"
  "bad-step" -> "Inst-Elim requires a forall source"
  "bad-var" -> "Inst-Hyp unbound variable"
  "bad-kind" -> "Inst-Inner requires a forall source"
  "bad-body" -> "case alternative result type mismatch"
  _ -> ""

-- Both public row APIs accept a caller-defined payload, including Int.
inferInteger :: Int -> Either String XType
inferInteger i = if i == 7 then Right intType else Left "unexpected operand"

integerRows :: DataEnv -> Bool
integerRows ds =
  let a = XTyVar 0
      scheme = XForall a XBot (XArrow (XVar a) (XVar a))
      rows = [(intType, False, 7)]
      b = XTyVar 1
      r = XTyVar 2
      bound = XForall b XBot (XArrow (XVar b) (XVar a))
      first = XForall a XBot (XForall r bound (XArrow (XVar a) (XVar r)))
      -- Projection selection may inspect both flags, but the first callback
      -- error must precede any demand for the second operand.
      bad = [(intType, True, 8), (intType, False, panic "forced later operand")]
      rejected result = case result of
        Left e -> e == "unexpected operand"
        Right _ -> False
      valid result = case result of
        Right (Just ty) -> matches 0 ty
        _ -> False
   in valid (C.directApplicationRows ds C.emptyEnv inferInteger scheme rows) &&
        valid (C.checkApplicationRows ds C.emptyEnv inferInteger scheme rows) &&
        rejected (C.directApplicationRows ds C.emptyEnv inferInteger first bad) &&
        rejected (C.checkApplicationRows ds C.emptyEnv inferInteger first bad)

main :: IO ()
main = do
  mode <- getLine
  let source = XWithData [] (XLet (XName 0 "result") (subject mode) (XConstructor "()" []))
      label = "PASS " ++ mode
  (ds,pool) <- right (X.singleContext [])
  if mode == "rows"
    then expect label (integerRows ds)
    else
      case X.checkWithContexts pool source of
        Left e -> expect label (expected mode /= "" && e == expected mode)
        Right witness -> do
          inventory <- right (X.declarationBindings witness)
          expect label (case (X.typeOf witness,inventory) of
            (XCon unit [],[(XName tag hint,ty)]) ->
              expected mode == "" && unit == "()" && tag == 0 && hint == "result" &&
                matches (if mode == "abs" then 16383 else 0) ty
            _ -> False)
