-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.LLVM.NewtypeErasure
  ( eraseNewtypesSpine,
    eraseNewtypesWithDefs,
    maxCoreNameId,
  )
where

import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Bootstrap.X.Syntax as X
import MLF.Primitive

-- Zero-cost post-check Core erasure for validated frontend newtype declarations.
-- Runs after independent xMLF verification and X.erase, and before Optimize,
-- Demand, WorkerWrapper, ScalarHint, and Codegen.
--
-- Lexical scoping and H2010 bottom invariants:
--   1. Wrapper bindings are activated strictly at their defining top-level spine
--      CLet / CLetRec (never pre-scanned across disjoint scopes). Non-recursive
--      CLet erases its RHS under the prior environment before activating/shadowing
--      its binder in the body.
--   2. Every inner binder (CLam, non-spine CLet/CLetRec, CJoin/CJoinRec, CCase
--      scrutinee/pattern binders) strictly shadows any outer wrapper ID.
--   3. Saturated construction `CApp (CVar w) e` / `CApp (CCon c) e` -> `e`
--      (prioritized over unsaturated references, no force).
--   4. Unsaturated reference `CVar w` (imported) / `CCon c` -> `\x -> x`;
--      active local `CVar w` keeps pointing to its Rule-0 `\x -> x` binding so
--      crate export tuples share the identity closure.
--   5. Pattern match `CCase` (excluding `IR.isSeqCore`) selects the first matching
--      newtype constructor or leading default arm, drops trailing dead defaults,
--      and binds lazily with `IR.RepPtr` (never `RepInt`/`RepDouble`/`RepBool`
--      and never `mkSeqCore`).

data SpineFrame
  = SpineLet XName IR.RuntimeRep IR.CoreExpr
  | SpineLetRec [(XName, IR.RuntimeRep, IR.CoreExpr)]

-- Traverse each input separately. Deep case scrutinees and application
-- spines exhaust a small native stack with a recursive maximum.
maxCoreNameId :: IR.CoreExpr -> Int
maxCoreNameId root =
  let patMax acc pat =
        case pat of
          XConstructorPattern _ fields ->
            L.foldlStrict
              ( \m opt ->
                  case opt of
                    Nothing -> m
                    Just n -> L.max m (X.nameId n)
              )
              acc
              fields
          XDefaultPattern (Just n) -> L.max acc (X.nameId n)
          XDefaultPattern Nothing -> acc
      go acc work =
        seq
          acc
          ( case work of
              [] -> acc
              term : rest ->
                case term of
                  IR.CVar n -> go (L.max acc (X.nameId n)) rest
                  IR.CLam n _ body -> go (L.max acc (X.nameId n)) (body : rest)
                  IR.CApp f a -> go acc (f : a : rest)
                  IR.CLet n _ rhs body -> go (L.max acc (X.nameId n)) (rhs : body : rest)
                  IR.CLetRec defs body ->
                    let next = L.foldlStrict (\m (n, _, _) -> L.max m (X.nameId n)) acc defs
                        more = L.foldlStrict (\xs (_, _, rhs) -> rhs : xs) (body : rest) defs
                     in go next more
                  IR.CJoin _ j params rhs body ->
                    let next = L.foldlStrict (\m (_, p) -> L.max m (X.nameId p)) (L.max acc (X.nameId j)) params
                     in go next (rhs : body : rest)
                  IR.CJoinRec _ defs body ->
                    let next =
                          L.foldlStrict
                            (\m (j, ps, _) -> L.foldlStrict (\k (_, p) -> L.max k (X.nameId p)) (L.max m (X.nameId j)) ps)
                            acc
                            defs
                        more = L.foldlStrict (\xs (_, _, rhs) -> rhs : xs) (body : rest) defs
                     in go next more
                  IR.CJump j args -> go (L.max acc (X.nameId j)) (L.append args rest)
                  IR.CCase scrut mb _ alts ->
                    let a0 = case mb of Nothing -> acc; Just n -> L.max acc (X.nameId n)
                        next = L.foldlStrict (\m (IR.CoreAlt p _) -> patMax m p) a0 alts
                        more = L.foldlStrict (\xs (IR.CoreAlt _ b) -> b : xs) (scrut : rest) alts
                     in go next more
                  _ -> go acc rest
          )
   in go 0 [root]

mkIdentityLam :: Int -> (IR.CoreExpr, Int)
mkIdentityLam nextId =
  let param = XName nextId "nt_id"
      nextId' = L.advanceIdentity 1 nextId
   in seq nextId' (IR.CLam param IR.RepPtr (IR.CVar param), nextId')

hasNewtypeAlt :: Set String -> [IR.CoreAlt] -> Bool
hasNewtypeAlt ctors alts =
  L.any
    ( \(IR.CoreAlt pat _) ->
        case pat of
          XConstructorPattern c [_] -> S.member compareString c ctors
          _ -> False
    )
    alts

selectNewtypeAlt :: Set String -> [IR.CoreAlt] -> Maybe (Maybe XName, IR.CoreExpr)
selectNewtypeAlt ctors alts =
  case alts of
    [] -> Nothing
    IR.CoreAlt pat body : rest ->
      case pat of
        XConstructorPattern c [optField] ->
          if S.member compareString c ctors
            then Just (optField, body)
            else selectNewtypeAlt ctors rest
        XDefaultPattern optDef -> Just (optDef, body)
        _ -> selectNewtypeAlt ctors rest

bindLazyNewtype :: Maybe XName -> Maybe XName -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
bindLazyNewtype mb optField scrut body =
  case mb of
    Nothing ->
      case optField of
        Nothing -> body
        Just fName ->
          case body of
            IR.CVar v ->
              if IR.eqXName v fName
                then scrut
                else IR.CLet fName IR.RepPtr scrut body
            _ -> IR.CLet fName IR.RepPtr scrut body
    Just sName ->
      case optField of
        Nothing -> IR.CLet sName IR.RepPtr scrut body
        Just fName ->
          if IR.eqXName sName fName
            then IR.CLet sName IR.RepPtr scrut body
            else IR.CLet sName IR.RepPtr scrut (IR.CLet fName IR.RepPtr (IR.CVar sName) body)

shadowId :: Int -> (IntSet, IntSet) -> (IntSet, IntSet)
shadowId nid env@(activeLoc, activeImp) =
  if IS.member nid activeLoc || IS.member nid activeImp
    then
      let loc' = IS.delete nid activeLoc
          imp' = IS.delete nid activeImp
       in seq loc' (seq imp' (loc', imp'))
    else env

shadowMaybe :: Maybe XName -> (IntSet, IntSet) -> (IntSet, IntSet)
shadowMaybe opt env =
  case opt of
    Nothing -> env
    Just n -> shadowId (X.nameId n) env

shadowNames :: [XName] -> (IntSet, IntSet) -> (IntSet, IntSet)
shadowNames names env =
  L.foldlStrict (\acc n -> shadowId (X.nameId n) acc) env names

activateLocal :: Int -> (IntSet, IntSet) -> (IntSet, IntSet)
activateLocal nid (activeLoc, activeImp) =
  let loc' = IS.insert nid activeLoc
      imp' = IS.delete nid activeImp
   in seq loc' (seq imp' (loc', imp'))

eraseCoreWith ::
  CF.ConstructorFieldFacts ->
  (XName -> IR.CoreExpr -> Bool) ->
  IntSet ->
  IR.CoreExpr ->
  IR.CoreExpr
eraseCoreWith ctorFacts isSpineWrapperDef initialImportIds root =
  let erasedCtors = CF.erasedNewtypeCtors ctorFacts
      seed0 = L.advanceIdentity 1 (maxCoreNameId root)
      isActive nid activeLoc activeImp =
        IS.member nid activeLoc || IS.member nid activeImp
      goListRev env nextId acc xs =
        seq
          nextId
          ( case xs of
              [] -> (L.reverse acc, nextId)
              x : rest ->
                case goExpr env nextId x of
                  (x', s1) -> goListRev env s1 (x' : acc) rest
          )
      goAltsRev env mb nextId acc alts =
        seq
          nextId
          ( case alts of
              [] -> (L.reverse acc, nextId)
              IR.CoreAlt pat body : rest ->
                let patEnv = shadowNames (X.patternNames pat) (shadowMaybe mb env)
                 in case goExpr patEnv nextId body of
                      (body', s1) -> goAltsRev env mb s1 (IR.CoreAlt pat body' : acc) rest
          )
      goDefsRev scopeEnv nextId acc ds =
        seq
          nextId
          ( case ds of
              [] -> (L.reverse acc, nextId)
              (n, rep, rhs) : rest ->
                case goExpr scopeEnv nextId rhs of
                  (rhs', s1) -> goDefsRev scopeEnv s1 ((n, rep, rhs') : acc) rest
          )
      goJoinDefsRev scopeEnv nextId acc ds =
        seq
          nextId
          ( case ds of
              [] -> (L.reverse acc, nextId)
              (j, ps, rhs) : rest ->
                let rhsEnv = shadowNames (L.map L.snd ps) scopeEnv
                 in case goExpr rhsEnv nextId rhs of
                      (rhs', s1) -> goJoinDefsRev scopeEnv s1 ((j, ps, rhs') : acc) rest
          )
      goExpr env@(activeLoc, activeImp) nextId expr =
        seq
          nextId
          ( case expr of
              IR.CApp fn arg ->
                case fn of
                  IR.CVar w ->
                    if isActive (X.nameId w) activeLoc activeImp
                      then goExpr env nextId arg
                      else case goExpr env nextId fn of
                        (fn', s1) ->
                          case goExpr env s1 arg of
                            (arg', s2) -> (IR.CApp fn' arg', s2)
                  IR.CCon c ->
                    if S.member compareString c erasedCtors
                      then goExpr env nextId arg
                      else case goExpr env nextId arg of
                        (arg', s1) -> (IR.CApp fn arg', s1)
                  _ ->
                    case goExpr env nextId fn of
                      (fn', s1) ->
                        case goExpr env s1 arg of
                          (arg', s2) -> (IR.CApp fn' arg', s2)
              IR.CCon c ->
                if S.member compareString c erasedCtors
                  then mkIdentityLam nextId
                  else (expr, nextId)
              IR.CVar w ->
                let wid = X.nameId w
                 in if IS.member wid activeImp
                      then mkIdentityLam nextId
                      else (expr, nextId)
              IR.CLam n rep body ->
                let bodyEnv = shadowId (X.nameId n) env
                 in case goExpr bodyEnv nextId body of
                      (body', s1) -> (IR.CLam n rep body', s1)
              IR.CLet n rep rhs body ->
                case goExpr env nextId rhs of
                  (rhs', s1) ->
                    let bodyEnv = shadowId (X.nameId n) env
                     in case goExpr bodyEnv s1 body of
                          (body', s2) -> (IR.CLet n rep rhs' body', s2)
              IR.CLetRec defs body ->
                let scopeEnv = L.foldlStrict (\acc (n, _, _) -> shadowId (X.nameId n) acc) env defs
                 in case goDefsRev scopeEnv nextId [] defs of
                      (defs', s1) ->
                        case goExpr scopeEnv s1 body of
                          (body', s2) -> (IR.CLetRec defs' body', s2)
              IR.CJoin kind j ps rhs body ->
                let rhsEnv = shadowNames (L.map L.snd ps) env
                    bodyEnv = shadowId (X.nameId j) env
                 in case goExpr rhsEnv nextId rhs of
                      (rhs', s1) ->
                        case goExpr bodyEnv s1 body of
                          (body', s2) -> (IR.CJoin kind j ps rhs' body', s2)
              IR.CJoinRec kind defs body ->
                let scopeEnv = shadowNames (L.map (\(j, _, _) -> j) defs) env
                 in case goJoinDefsRev scopeEnv nextId [] defs of
                      (defs', s1) ->
                        case goExpr scopeEnv s1 body of
                          (body', s2) -> (IR.CJoinRec kind defs' body', s2)
              IR.CJump j args ->
                case goListRev env nextId [] args of
                  (args', s1) -> (IR.CJump j args', s1)
              IR.CCase scrut mb resRep alts ->
                case IR.isSeqCore expr of
                  Just _ ->
                    case goExpr env nextId scrut of
                      (scrut', s1) ->
                        case goAltsRev env mb s1 [] alts of
                          (alts', s2) -> (IR.CCase scrut' mb resRep alts', s2)
                  Nothing ->
                    if S.null erasedCtors || L.not (hasNewtypeAlt erasedCtors alts)
                      then case goExpr env nextId scrut of
                        (scrut', s1) ->
                          case goAltsRev env mb s1 [] alts of
                            (alts', s2) -> (IR.CCase scrut' mb resRep alts', s2)
                      else case selectNewtypeAlt erasedCtors alts of
                        Nothing ->
                          case goExpr env nextId scrut of
                            (scrut', s1) ->
                              case goAltsRev env mb s1 [] alts of
                                (alts', s2) -> (IR.CCase scrut' mb resRep alts', s2)
                        Just (optField, body) ->
                          case goExpr env nextId scrut of
                            (scrut', s1) ->
                              let bodyEnv = shadowMaybe optField (shadowMaybe mb env)
                               in case goExpr bodyEnv s1 body of
                                    (body', s2) -> (bindLazyNewtype mb optField scrut' body', s2)
              _ -> (expr, nextId)
          )
      goSpineDefsRev scopeEnv nextId acc ds =
        seq
          nextId
          ( case ds of
              [] -> (L.reverse acc, nextId)
              (n, rep, rhs) : rest ->
                if isSpineWrapperDef n rhs
                  then case mkIdentityLam nextId of
                    (idLam, s1) -> goSpineDefsRev scopeEnv s1 ((n, IR.RepPtr, idLam) : acc) rest
                  else case goExpr scopeEnv nextId rhs of
                    (rhs', s1) -> goSpineDefsRev scopeEnv s1 ((n, rep, rhs') : acc) rest
          )
      rewrapSpine frames core =
        L.foldlStrict
          ( \body frame ->
              case frame of
                SpineLet n rep rhs -> IR.CLet n rep rhs body
                SpineLetRec defs -> IR.CLetRec defs body
          )
          core
          frames
      goSpine env nextId frames term =
        seq
          nextId
          ( case term of
              IR.CLet n rep rhs body ->
                if isSpineWrapperDef n rhs
                  then case mkIdentityLam nextId of
                    (idLam, s1) ->
                      let bodyEnv = activateLocal (X.nameId n) env
                       in goSpine bodyEnv s1 (SpineLet n IR.RepPtr idLam : frames) body
                  else case goExpr env nextId rhs of
                    (rhs', s1) ->
                      let bodyEnv = shadowId (X.nameId n) env
                       in goSpine bodyEnv s1 (SpineLet n rep rhs' : frames) body
              IR.CLetRec defs body ->
                let scopeEnv =
                      L.foldlStrict
                        ( \acc (n, _, rhs) ->
                            if isSpineWrapperDef n rhs
                              then activateLocal (X.nameId n) acc
                              else shadowId (X.nameId n) acc
                        )
                        env
                        defs
                 in case goSpineDefsRev scopeEnv nextId [] defs of
                      (defs', s1) -> goSpine scopeEnv s1 (SpineLetRec defs' : frames) body
              _ ->
                case goExpr env nextId term of
                  (core', _) -> rewrapSpine frames core'
          )
   in goSpine (IS.empty, initialImportIds) seed0 [] root

-- Whole-program code has no slot map. Hints are not unique, even on the
-- checked outer spine. Match the actual buildModuleWrappers definition
-- after X.erase has lowered seq, including both uses of its parameter.
eraseNewtypesSpine :: CF.ConstructorFieldFacts -> IR.CoreExpr -> IR.CoreExpr
eraseNewtypesSpine ctorFacts root =
  if CF.nullNewtypes ctorFacts
    then root
    else
      let isWrapperDef n rhs =
            case CF.lookupNewtypeWrapper ctorFacts (X.nameHint n) of
              Nothing -> False
              Just ctor ->
                case rhs of
                  IR.CLam x _ body ->
                    case IR.isSeqCore body of
                      Just (IR.CVar forced, IR.CApp (IR.CCon c) (IR.CVar field)) ->
                        eqString ctor c && IR.eqXName x forced && IR.eqXName x field
                      _ -> False
                  _ -> False
       in eraseCoreWith ctorFacts isWrapperDef IS.empty root

-- Crate-boundary erasure (Library.hs split library & split/fused root):
-- activates top-level spine CLet/CLetRec bindings whose ID is in localDefIds
-- strictly in lexical order, with outer import wrapper IDs active in scope.
eraseNewtypesWithDefs ::
  CF.ConstructorFieldFacts ->
  IntSet ->
  IntSet ->
  IR.CoreExpr ->
  IR.CoreExpr
eraseNewtypesWithDefs ctorFacts localDefIds importWrapperIds root =
  if CF.nullNewtypes ctorFacts && IS.null localDefIds && IS.null importWrapperIds
    then root
    else eraseCoreWith ctorFacts (\n _ -> IS.member (X.nameId n) localDefIds) importWrapperIds root
