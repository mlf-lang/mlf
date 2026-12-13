{-# LANGUAGE NoImplicitPrelude, OverloadedStrings #-}
-- Private compatibility adapter for the frozen historical Optimize.hs oracle
-- (7bf7ac6d, SHA-256 b1a1e81d...). Keeps oracles/Optimize.hs byte-for-byte
-- untouched while translating join-free CoreExpr terms across the M2.5a IR
-- unification boundary.
module LegacyErasedAdapter
  ( module Bootstrap.Types
  , XErased(..)
  , XErasedAlternative(..)
  , equalErased
  , patternNames
  , coreToLegacy
  , legacyToCore
  ) where

import MLF.Primitive
import Bootstrap.Types
import qualified Bootstrap.Std as L
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.X.Syntax as X

data XErased
  = XEVar XName
  | XEAbs XName XErased
  | XEApp XErased XErased
  | XELet XName XErased XErased
  | XEInt Int
  | XEDouble Double
  | XEBool Bool
  | XEString String
  | XEPrimitive Primitive
  | XELetRec ([] ((,) XName XErased)) XErased
  | XEEvidenceHole Int
  | XEConstructor String
  | XECase XErased ([] XErasedAlternative)

data XErasedAlternative = XErasedAlternative XPattern XErased

patternNames :: XPattern -> [] XName
patternNames = X.patternNames

equalErased :: XErased -> XErased -> Bool
equalErased a b = X.equalCore (legacyToCore a) (legacyToCore b)

coreToLegacy :: IR.CoreExpr -> XErased
coreToLegacy expr =
  case expr of
    IR.CVar n -> XEVar n
    IR.CLam n _ b -> XEAbs n (coreToLegacy b)
    IR.CApp f a -> XEApp (coreToLegacy f) (coreToLegacy a)
    IR.CLet n _ rhs b -> XELet n (coreToLegacy rhs) (coreToLegacy b)
    IR.CLetRec ds b ->
      XELetRec (L.map (\((,,) n _ rhs) -> (,) n (coreToLegacy rhs)) ds) (coreToLegacy b)
    IR.CCase s Nothing _ ((:) (IR.CoreAlt (XDefaultPattern Nothing) b) []) ->
      XEApp (XEApp (XEPrimitive PSeq) (coreToLegacy s)) (coreToLegacy b)
    IR.CCase s Nothing _ alts ->
      XECase (coreToLegacy s) (L.map (\(IR.CoreAlt pat b) -> XErasedAlternative pat (coreToLegacy b)) alts)
    IR.CCase _ (Just _) _ _ ->
      panic "LegacyErasedAdapter: scrutinee-bound CCase outside join-free oracle domain"
    IR.CJoin _ _ _ _ _ ->
      panic "LegacyErasedAdapter: CJoin outside join-free oracle domain"
    IR.CJoinRec _ _ _ ->
      panic "LegacyErasedAdapter: CJoinRec outside join-free oracle domain"
    IR.CJump _ _ ->
      panic "LegacyErasedAdapter: CJump outside join-free oracle domain"
    IR.CInt i -> XEInt i
    IR.CDouble d -> XEDouble d
    IR.CBool b -> XEBool b
    IR.CString s -> XEString s
    IR.CPrim p -> XEPrimitive p
    IR.CCon c -> XEConstructor c
    IR.CHole h -> XEEvidenceHole h

legacyToCore :: XErased -> IR.CoreExpr
legacyToCore expr =
  case expr of
    XEVar n -> IR.CVar n
    XEAbs n b -> IR.CLam n IR.RepPtr (legacyToCore b)
    XEApp (XEApp (XEPrimitive PSeq) s) b ->
      IR.mkSeqCore IR.RepPtr (legacyToCore s) (legacyToCore b)
    XEApp f a -> IR.CApp (legacyToCore f) (legacyToCore a)
    XELet n rhs b -> IR.CLet n IR.RepPtr (legacyToCore rhs) (legacyToCore b)
    XELetRec ds b ->
      IR.CLetRec (L.map (\((,) n rhs) -> (,,) n IR.RepPtr (legacyToCore rhs)) ds) (legacyToCore b)
    XECase s alts ->
      IR.CCase (legacyToCore s) Nothing IR.RepPtr
        (L.map (\(XErasedAlternative pat b) -> IR.CoreAlt pat (legacyToCore b)) alts)
    XEInt i -> IR.CInt i
    XEDouble d -> IR.CDouble d
    XEBool b -> IR.CBool b
    XEString s -> IR.CString s
    XEPrimitive p -> IR.CPrim p
    XEConstructor c -> IR.CCon c
    XEEvidenceHole h -> IR.CHole h
