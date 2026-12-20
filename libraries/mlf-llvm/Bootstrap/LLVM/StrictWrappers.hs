-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.LLVM.StrictWrappers where

import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.StrictFields as F
import qualified Bootstrap.Map as M
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- A single-constructor unary datatype can share its field's representation
-- only when every construction stores an already evaluated field. Ordinary
-- lazy wrappers, partial applications, and escaping constructors are excluded.
-- This is a whole-program erased optimization after independent checking;
-- source types, module interfaces, and canonical-pointer proofs stay intact.
single :: DataDecl -> [String]
single declaration =
  case case declaration of
    DataDecl n ps cs -> cs
    DataDeclK n ps cs -> cs of
    [ConstructorDecl c [field]] -> [c]
    _ -> []

candidates :: [DataDecl] -> Map String (Int, Int) -> IR.CoreExpr -> Set String
candidates declarations constructors expression =
  let facts = F.inferEvaluated (M.map L.snd constructors) (A.analyze expression) expression
   in S.fromList
        compareString
        ( L.filter
            ( \c ->
                case M.lookup compareString c facts of
                  Just [True] -> True
                  _ -> False
            )
            (L.concatMap single declarations)
        )

sequence :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
sequence first second = IR.mkSeqCore IR.RepPtr first second

bindForced :: Maybe XName -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
bindForced optional value body =
  case optional of
    Nothing -> sequence value body
    Just name -> IR.CLet name IR.RepPtr value (sequence (IR.CVar name) body)

bindForcedWith :: IR.RuntimeRep -> Maybe XName -> Maybe XName -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
bindForcedWith resRep scrutBinder fieldBinder value body =
  let seqWith a b = IR.mkSeqCore resRep a b
   in case scrutBinder of
        Nothing ->
          case fieldBinder of
            Nothing -> seqWith value body
            Just name -> IR.CLet name IR.RepPtr value (seqWith (IR.CVar name) body)
        Just sName ->
          case fieldBinder of
            Nothing -> IR.CLet sName IR.RepPtr value (seqWith (IR.CVar sName) body)
            Just fName ->
              if IR.eqXName sName fName
                then IR.CLet sName IR.RepPtr value (seqWith (IR.CVar sName) body)
                else IR.CLet sName IR.RepPtr value (seqWith (IR.CVar sName) (IR.CLet fName IR.RepPtr (IR.CVar sName) body))

unaryCase :: Set String -> [IR.CoreAlt] -> Bool
unaryCase wrappers alternatives =
  L.any
    ( \alternative ->
        case alternative of
          IR.CoreAlt (XConstructorPattern c [_]) _ ->
            S.member compareString c wrappers
          _ -> False
    )
    alternatives

select :: Set String -> IR.RuntimeRep -> Maybe XName -> IR.CoreExpr -> [IR.CoreAlt] -> Maybe IR.CoreExpr
select wrappers resRep mb subject alternatives =
  case alternatives of
    [] -> Nothing
    IR.CoreAlt pattern body : rest ->
      case pattern of
        XConstructorPattern c [field] ->
          if S.member compareString c wrappers
            then Just (bindForcedWith resRep mb field subject body)
            else select wrappers resRep mb subject rest
        XDefaultPattern optional -> Just (bindForcedWith resRep mb optional subject body)
        _ -> select wrappers resRep mb subject rest

rewrite :: Set String -> IR.CoreExpr -> IR.CoreExpr
rewrite wrappers expression =
  let normalized = IR.mapCoreChildren (rewrite wrappers) expression
   in case normalized of
        IR.CApp (IR.CCon c) field ->
          if S.member compareString c wrappers then field else normalized
        IR.CCase subject mb resRep alternatives ->
          case IR.isSeqCore normalized of
            Just _ -> normalized
            Nothing ->
              if unaryCase wrappers alternatives
                then L.fromMaybe normalized (select wrappers resRep mb subject alternatives)
                else normalized
        _ -> normalized

optimize :: [DataDecl] -> Map String (Int, Int) -> IR.CoreExpr -> IR.CoreExpr
optimize declarations constructors expression =
  let wrappers = candidates declarations constructors expression
   in if S.null wrappers
        then expression
        else rewrite wrappers expression

-- After optimizeChecked's final copy every binder has a distinct identity.
-- In particular no anonymous parameter or pattern field can also be a
-- worker. Prove unary sites from syntax first, and share the ordinary
-- analysis for any constructors whose fields still need demand facts.
-- A failed site rules out its constructor even if other sites are unknown.
ownedCandidates :: [DataDecl] -> Map String (Int, Int) -> IR.CoreExpr -> Set String
ownedCandidates declarations constructors expression =
  let unary = L.concatMap single declarations
      wanted = S.fromList compareString unary
      arities = M.map L.snd constructors
      detailed = candidates declarations constructors expression
      -- Nothing is an unresolved site, distinct from an absent constructor.
      meetSite a b = case a of
        Just False -> a
        Just True -> b
        Nothing -> case b of
          Just False -> b
          _ -> Nothing
      -- Anonymous parameters start with an empty known set. A case
      -- removes its pattern fields from the set. They stay unknown
      -- through applications until a seq, or until we leave this scope.
      field blocked forced arg = case arg of
        IR.CVar n -> case forced of
          Just bound -> if IR.eqXName bound n then Just True else Nothing
          Nothing -> if L.elem IR.eqXName n blocked then Just False else Nothing
        _ -> if F.atom arities M.empty S.empty arg then Just True else Just False
      observe blocked forced c args facts =
        if S.member compareString c wanted
          then
            let flag = case args of
                  [arg] -> if F.arity arities c == 1 then field blocked forced arg else Just False
                  _ -> Just False
                next = case M.lookup compareString c facts of
                  Just old -> meetSite old flag
                  Nothing -> flag
             in seq next (M.insert compareString c next facts)
          else facts
      -- Let-bound lambdas are workers. Their strict parameter sets need
      -- the demand analysis, so do not treat them as anonymous lambdas.
      visitWorker facts term = case term of
        IR.CLam _ _ body -> visitWorker facts body
        _ -> visit [] Nothing facts term
      visit blocked forced facts term =
        seq
          facts
          ( case term of
              IR.CLam n _ body -> visit [n] Nothing facts body
              IR.CLet _ _ rhs body -> visit [] Nothing (visitWorker facts rhs) body
              IR.CLetRec ds body -> visit [] Nothing (L.foldlStrict (\acc (_, _, rhs) -> visitWorker acc rhs) facts ds) body
              IR.CCon c -> observe blocked forced c [] facts
              IR.CApp _ _ -> case IR.applications term of
                (IR.CPrim PSeq, [first, second]) -> visitSeq facts first second
                (IR.CCon c, args) -> L.foldlStrict (visit blocked Nothing) (observe blocked forced c args facts) args
                (fn, args) -> L.foldlStrict (visit blocked Nothing) (visit blocked Nothing facts fn) args
              IR.CCase subj _ _ alts -> case IR.isSeqCore term of
                Just (first, second) -> visitSeq facts first second
                Nothing ->
                  let alt acc (IR.CoreAlt pat body) = case pat of
                        XConstructorPattern _ _ -> visit (IR.patternNames pat) Nothing acc body
                        _ -> visit [] Nothing acc body
                   in L.foldlStrict alt (visit [] Nothing facts subj) alts
              _ -> L.foldlStrict (visit [] Nothing) facts (IR.subterms term)
          )
      visitSeq facts first second =
        let ready = case first of IR.CVar n -> Just n; _ -> Nothing
         in visit [] ready (visit [] Nothing facts first) second
      sites = visit [] Nothing M.empty expression
      accepted c = case M.lookup compareString c sites of
        Just (Just flag) -> flag
        Just Nothing -> S.member compareString c detailed
        _ -> False
   in S.fromList compareString (L.filter accepted unary)

optimizeOwned :: [DataDecl] -> Map String (Int, Int) -> IR.CoreExpr -> IR.CoreExpr
optimizeOwned declarations constructors expression =
  let wrappers = ownedCandidates declarations constructors expression
   in if S.null wrappers then expression else rewrite wrappers expression
