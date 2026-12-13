-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.StrictWrappers where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.RuntimeIR as IR;
  import qualified Bootstrap.LLVM.Analysis as A;
  import qualified Bootstrap.LLVM.StrictFields as F;
  -- A single-constructor unary datatype can share its field's representation
  -- only when every construction stores an already evaluated field. Ordinary
  -- lazy wrappers, partial applications, and escaping constructors are excluded.
  -- This is a whole-program erased optimization after independent checking;
  -- source types, module interfaces, and canonical-pointer proofs stay intact.
  single :: DataDecl -> [] String;
  single declaration =
    case case declaration of {
           DataDecl n ps cs -> cs;
           DataDeclK n ps cs -> cs
         } of {
      (:) (ConstructorDecl c ((:) field [])) [] -> (:) c [];
      _ -> []
    };
  candidates :: [] DataDecl -> Map String ((,) Int Int) -> IR.CoreExpr -> Set String;
  candidates declarations constructors expression =
    let {
      facts = F.inferEvaluated (M.map L.snd constructors) (A.analyze expression) expression
    } in
    S.fromList compareString
      (L.filter
         (\c ->
            case M.lookup compareString c facts of {
              Just ((:) True []) -> True;
              _ -> False
            })
         (L.concatMap single declarations));
  sequence :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr;
  sequence first second = IR.mkSeqCore IR.RepPtr first second;
  bindForced :: Maybe XName -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr;
  bindForced optional value body =
    case optional of {
      Nothing -> sequence value body;
      Just name -> IR.CLet name IR.RepPtr value (sequence (IR.CVar name) body)
    };
  bindForcedWith :: IR.RuntimeRep -> Maybe XName -> Maybe XName -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr;
  bindForcedWith resRep scrutBinder fieldBinder value body =
    let {
      seqWith a b = IR.mkSeqCore resRep a b
    } in
    case scrutBinder of {
      Nothing ->
        case fieldBinder of {
          Nothing -> seqWith value body;
          Just name -> IR.CLet name IR.RepPtr value (seqWith (IR.CVar name) body)
        };
      Just sName ->
        case fieldBinder of {
          Nothing -> IR.CLet sName IR.RepPtr value (seqWith (IR.CVar sName) body);
          Just fName ->
            if IR.eqXName sName fName
            then IR.CLet sName IR.RepPtr value (seqWith (IR.CVar sName) body)
            else IR.CLet sName IR.RepPtr value (seqWith (IR.CVar sName) (IR.CLet fName IR.RepPtr (IR.CVar sName) body))
        }
    };
  unaryCase :: Set String -> [] IR.CoreAlt -> Bool;
  unaryCase wrappers alternatives =
    L.any
      (\alternative ->
         case alternative of {
           IR.CoreAlt (XConstructorPattern c ((:) _ [])) _ ->
             S.member compareString c wrappers;
           _ -> False
         })
      alternatives;
  select :: Set String -> IR.RuntimeRep -> Maybe XName -> IR.CoreExpr -> [] IR.CoreAlt -> Maybe IR.CoreExpr;
  select wrappers resRep mb subject alternatives =
    case alternatives of {
      [] -> Nothing;
      (:) (IR.CoreAlt pattern body) rest ->
        case pattern of {
          XConstructorPattern c ((:) field []) ->
            if S.member compareString c wrappers
            then Just (bindForcedWith resRep mb field subject body)
            else select wrappers resRep mb subject rest;
          XDefaultPattern optional -> Just (bindForcedWith resRep mb optional subject body);
          _ -> select wrappers resRep mb subject rest
        }
    };
  rewrite :: Set String -> IR.CoreExpr -> IR.CoreExpr;
  rewrite wrappers expression =
    let {
      normalized = IR.mapCoreChildren (rewrite wrappers) expression
    } in
    case normalized of {
      IR.CApp (IR.CCon c) field ->
        if S.member compareString c wrappers then field else normalized;
      IR.CCase subject mb resRep alternatives ->
        case IR.isSeqCore normalized of {
          Just _ -> normalized;
          Nothing ->
            if unaryCase wrappers alternatives
            then L.fromMaybe normalized (select wrappers resRep mb subject alternatives)
            else normalized
        };
      _ -> normalized
    };
  optimize :: [] DataDecl -> Map String ((,) Int Int) -> IR.CoreExpr -> IR.CoreExpr;
  optimize declarations constructors expression =
    let {
      wrappers = candidates declarations constructors expression
    } in
    if S.null wrappers
    then expression
    else rewrite wrappers expression
}
