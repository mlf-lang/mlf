-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Kind where

import Bootstrap.Types
import MLF.Primitive

eqKind :: Kind -> Kind -> Bool
eqKind Star Star = True
eqKind (KArrow a b) (KArrow c d) = (eqKind a c && eqKind b d)
eqKind _ _ = False

kindEqual = eqKind

prettyKind :: Kind -> String
prettyKind Star = "*"
prettyKind (KArrow a b) = (leftKind a ++ (" -> " ++ prettyKind b))

leftKind :: Kind -> String
leftKind Star = "*"
leftKind k = ("(" ++ (prettyKind k ++ ")"))

applyKind :: Kind -> Kind -> Either String Kind
applyKind Star _ = Left "invalid type constructor arity: a type of kind * cannot be applied"
applyKind (KArrow domain result) argument =
  if eqKind domain argument
    then Right result
    else
      Left
        ("kind mismatch: expected " ++ (prettyKind domain ++ (", got " ++ prettyKind argument)))

kindArity :: Kind -> Int
kindArity Star = 0
kindArity (KArrow _ k) = (1 + kindArity k)
