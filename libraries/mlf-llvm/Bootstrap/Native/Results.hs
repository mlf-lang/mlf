-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Results where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import Bootstrap.Native.LowIR
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- A private return convention never changes the public boxed symbol.
-- A constructor is reconstructed by that symbol for escaping callers.
-- Direct case consumers can instead receive up to two machine words.
data Part = Part String Int Int

data Shape = Product Part | Choice Part Part

symbol :: XName -> String
symbol name = "mlf.parts." ++ showInt (IR.xNameId name)

types :: Shape -> [LowType]
types shape = case shape of
  Product (Part _ _ width) -> L.replicate width LGc
  Choice _ _ -> [LI64, LGc]

same :: String -> Part -> Bool
same c (Part name _ _) = eqString c name

-- Inspect every tail exit, including all join bodies. A jump transfers
-- to one of those bodies. A saturated self edge retains precisely the
-- same convention. An unknown tail call disqualifies the whole worker.
producer :: Map String (Int, Int) -> IntMap (String, [Bool]) -> XName -> A.WorkerFunction -> Maybe Shape
producer tags wrappers name f =
  let self = IR.xNameId name
      arity = L.length (A.parameters f)
      add c args seen pending = case M.lookup compareString c tags of
        Just (tag, width) ->
          if width > 2 || L.length args /= width
            then Nothing
            else
              if L.any (same c) seen
                then visit seen pending
                else case seen of
                  _ : _ : _ -> Nothing
                  _ -> visit (Part c tag width : seen) pending
        Nothing -> Nothing
      visit seen pending = case pending of
        [] -> case seen of
          [a@(Part _ _ width)] -> if width > 0 then Just (Product a) else Nothing
          [a@(Part _ t w), b@(Part _ u v)] ->
            if t /= u && w <= 1 && v <= 1 && w + v > 0 then Just (Choice a b) else Nothing
          _ -> Nothing
        expr : rest -> case expr of
          IR.CLet _ _ _ body -> visit seen (body : rest)
          IR.CLetRec _ body -> visit seen (body : rest)
          IR.CJoin _ _ _ rhs body -> visit seen (rhs : body : rest)
          IR.CJoinRec _ defs body -> visit seen (L.foldr (\(_, _, rhs) xs -> rhs : xs) (body : rest) defs)
          IR.CJump _ _ -> visit seen rest
          IR.CCase _ _ _ arms -> visit seen (L.foldr (\(IR.CoreAlt _ rhs) xs -> rhs : xs) rest arms)
          _ -> case IR.applications expr of
            (IR.CCon c, args) -> add c args seen rest
            (IR.CPrim PIfThenElse, [_, yes, no]) -> visit seen (yes : no : rest)
            (IR.CPrim PSeq, [_, body]) -> visit seen (body : rest)
            (IR.CVar n, args) ->
              if IR.xNameId n == self && L.length args == arity
                then visit seen rest
                else case WW.matchStrictWrapperCore wrappers expr of
                  Just (WW.StrictCtorCall c _ fields) -> add c fields seen rest
                  Nothing -> Nothing
            _ -> Nothing
   in if arity == 0 || IM.member self wrappers then Nothing else visit [] [A.functionBody f]

-- Whole-value binders must not escape. Restrict use to exact constructor
-- arms so no default, unmatched trap or outer join can be lost.
matches :: Shape -> Maybe XName -> [IR.CoreAlt] -> Bool
matches shape binder alts =
  let fit (Part expected _ arity) (IR.CoreAlt pat _) = case pat of
        XConstructorPattern name fields -> eqString expected name && arity == L.length fields
        _ -> False
      dead = case binder of
        Nothing -> True
        Just n -> L.all (\(IR.CoreAlt _ body) -> O.occurrences 1 n body == 0) alts
      exact = case (shape, alts) of
        (Product a, [x]) -> fit a x
        (Choice a b, [x, y]) -> (fit a x && fit b y) || (fit a y && fit b x)
        _ -> False
   in exact && dead

-- Only workers whose result is actually scrutinized are candidates. Skip
-- repeated scans of producers which failed the exit proof.
plan :: Map String (Int, Int) -> IntMap (String, [Bool]) -> Map XName A.WorkerFunction -> IR.CoreExpr -> IntMap Shape
plan tags wrappers fs term =
  let walk rejected selected pending = case pending of
        [] -> selected
        expr : rest ->
          let children = L.append (IR.subterms expr) rest
              next = walk rejected selected children
           in case expr of
                IR.CCase scrutinee binder _ alts -> case IR.applications scrutinee of
                  (IR.CVar n, args@(_ : _)) ->
                    let key = IR.xNameId n
                     in if IM.member key selected || IS.member key rejected
                          then next
                          else case M.lookup IR.compareXName n fs of
                            Just f ->
                              if L.length args /= L.length (A.parameters f)
                                then next
                                else case producer tags wrappers n f of
                                  Nothing -> walk (IS.insert key rejected) selected children
                                  Just shape ->
                                    if matches shape binder alts
                                      then walk rejected (IM.insert key shape selected) children
                                      else next
                            Nothing -> next
                  _ -> next
                _ -> next
   in walk IS.empty IM.empty [term]
