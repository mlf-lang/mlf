-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.RuntimeIR where {
  import MLF.Primitive;
  import Bootstrap.Types hiding (Core(..));
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Set as S;

  -- Unified runtime IR shared across erasure, interpreter, cross-crate
  -- unfolding analysis, and LLVM optimization/codegen (Pillar 3 M2.5).
  -- Replaces the former Bootstrap.Types.XErased + Bootstrap.LLVM.Core split.
  data RuntimeRep
    = RepPtr
    | RepInt
    | RepDouble
    | RepBool;

  data JoinKind = JoinPure | JoinST | JoinIO;

  data CoreLit
    = LitInt Int
    | LitDouble Double
    | LitBool Bool
    | LitString String;

  data CoreAlt = CoreAlt XPattern CoreExpr;

  -- Every CCase strictly evaluates its scrutinee to WHNF.
  -- Saturated PSeq first second is unified into:
  --   CCase first Nothing resRep [CoreAlt (XDefaultPattern Nothing) second].
  -- Tuple order keeps (XName, RuntimeRep) on CLam/CLetRec and
  -- (RuntimeRep, XName) on CJoin/CJoinRec to match existing mlf-llvm passes.
  data CoreExpr
    = CVar XName
    | CLam ([] ((,) XName RuntimeRep)) CoreExpr
    | CApp CoreExpr ([] CoreExpr)
    | CLet XName RuntimeRep CoreExpr CoreExpr
    | CLetRec ([] ((,,) XName RuntimeRep CoreExpr)) CoreExpr
    | CJoin JoinKind XName ([] ((,) RuntimeRep XName)) CoreExpr CoreExpr
    | CJoinRec JoinKind ([] ((,,) XName ([] ((,) RuntimeRep XName)) CoreExpr)) CoreExpr
    | CJump XName ([] CoreExpr)
    | CCase CoreExpr (Maybe XName) RuntimeRep ([] CoreAlt)
    | CLit CoreLit
    | CPrim Primitive
    | CCon String
    | CHole Int;

  -- Unit-level read-only constructor metadata (arity, strictness bits,
  -- monomorphic field representations) and $strict$ wrapper lookup table.
  data ConInfo = ConInfo Int ([] Bool) ([] RuntimeRep);

  data ConTable = ConTable (Map String ConInfo) (Map String ((,) String ([] Bool)));

  conInfoArity :: ConInfo -> Int;
  conInfoArity (ConInfo arity _ _) = arity;

  conInfoStrictBits :: ConInfo -> [] Bool;
  conInfoStrictBits (ConInfo _ strictBits _) = strictBits;

  conInfoFieldReps :: ConInfo -> [] RuntimeRep;
  conInfoFieldReps (ConInfo _ _ fieldReps) = fieldReps;

  conTableInfos :: ConTable -> Map String ConInfo;
  conTableInfos (ConTable infos _) = infos;

  conTableWrappers :: ConTable -> Map String ((,) String ([] Bool));
  conTableWrappers (ConTable _ wrappers) = wrappers;

  emptyConTable :: ConTable;
  emptyConTable = ConTable M.empty M.empty;

  xNameId :: XName -> Int;
  xNameId (XName i _) = i;

  xNameHint :: XName -> String;
  xNameHint (XName _ hint) = hint;

  eqXName :: XName -> XName -> Bool;
  eqXName a b = xNameId a == xNameId b;

  compareXName :: XName -> XName -> Int;
  compareXName a b =
    if xNameId a < xNameId b
    then 0 - 1
    else if xNameId a == xNameId b
         then 0
         else 1;

  patternNames :: XPattern -> [] XName;
  patternNames pat =
    case pat of {
      XConstructorPattern _ ns -> L.catMaybes ns;
      XDefaultPattern n -> L.maybeToList n
    };

  equalMaybeName :: Maybe XName -> Maybe XName -> Bool;
  equalMaybeName left right =
    case (,) left right of {
      (,) Nothing Nothing -> True;
      (,) (Just a) (Just b) -> eqXName a b;
      _ -> False
    };

  equalList :: forall a. (a -> a -> Bool) -> [] a -> [] a -> Bool;
  equalList eq xs ys =
    case (,) xs ys of {
      (,) [] [] -> True;
      (,) ((:) a as) ((:) b bs) -> eq a b && equalList eq as bs;
      _ -> False
    };

  equalPattern :: XPattern -> XPattern -> Bool;
  equalPattern left right =
    case (,) left right of {
      (,) (XConstructorPattern c ns) (XConstructorPattern d ms) ->
        eqString c d && equalList equalMaybeName ns ms;
      (,) (XDefaultPattern n) (XDefaultPattern m) -> equalMaybeName n m;
      _ -> False
    };

  eqRuntimeRep :: RuntimeRep -> RuntimeRep -> Bool;
  eqRuntimeRep left right =
    case (,) left right of {
      (,) RepPtr RepPtr -> True;
      (,) RepInt RepInt -> True;
      (,) RepDouble RepDouble -> True;
      (,) RepBool RepBool -> True;
      _ -> False
    };

  eqJoinKind :: JoinKind -> JoinKind -> Bool;
  eqJoinKind left right =
    case (,) left right of {
      (,) JoinPure JoinPure -> True;
      (,) JoinST JoinST -> True;
      (,) JoinIO JoinIO -> True;
      _ -> False
    };

  eqCoreLit :: CoreLit -> CoreLit -> Bool;
  eqCoreLit left right =
    case (,) left right of {
      (,) (LitInt a) (LitInt b) -> a == b;
      (,) (LitDouble a) (LitDouble b) -> doubleToBits a == doubleToBits b;
      (,) (LitBool a) (LitBool b) ->
        if a then b else L.not b;
      (,) (LitString a) (LitString b) -> eqString a b;
      _ -> False
    };

  -- Structural CoreExpr equality parameterized by primitive equality (so
  -- Bootstrap.RuntimeIR stays in mlf-foundation without importing
  -- Bootstrap.Primitive) and whether RuntimeRep annotations are compared.
  equalCoreWith :: (Primitive -> Primitive -> Bool) -> Bool -> CoreExpr -> CoreExpr -> Bool;
  equalCoreWith eqPrim checkRep =
    let {
      eqRep r1 r2 = L.not checkRep || eqRuntimeRep r1 r2;
      eqLamParam ((,) n1 r1) ((,) n2 r2) = eqXName n1 n2 && eqRep r1 r2;
      eqJoinParam ((,) r1 n1) ((,) r2 n2) = eqRep r1 r2 && eqXName n1 n2;
      eqLetRecDef ((,,) n1 r1 e1) ((,,) n2 r2 e2) = eqXName n1 n2 && eqRep r1 r2 && go e1 e2;
      eqJoinRecDef ((,,) n1 ps1 e1) ((,,) n2 ps2 e2) =
        eqXName n1 n2 && equalList eqJoinParam ps1 ps2 && go e1 e2;
      eqAlt (CoreAlt p1 b1) (CoreAlt p2 b2) = equalPattern p1 p2 && go b1 b2;
      go a b =
        case a of {
          CVar n ->
            case b of {
              CVar m -> eqXName n m;
              _ -> False
            };
          CLam ps1 body1 ->
            case b of {
              CLam ps2 body2 -> equalList eqLamParam ps1 ps2 && go body1 body2;
              _ -> False
            };
          CApp fn1 args1 ->
            case b of {
              CApp fn2 args2 -> go fn1 fn2 && equalList go args1 args2;
              _ -> False
            };
          CLet n1 r1 rhs1 body1 ->
            case b of {
              CLet n2 r2 rhs2 body2 ->
                eqXName n1 n2 && eqRep r1 r2 && go rhs1 rhs2 && go body1 body2;
              _ -> False
            };
          CLetRec defs1 body1 ->
            case b of {
              CLetRec defs2 body2 -> equalList eqLetRecDef defs1 defs2 && go body1 body2;
              _ -> False
            };
          CJoin k1 n1 ps1 rhs1 body1 ->
            case b of {
              CJoin k2 n2 ps2 rhs2 body2 ->
                eqJoinKind k1 k2 &&
                eqXName n1 n2 &&
                equalList eqJoinParam ps1 ps2 &&
                go rhs1 rhs2 &&
                go body1 body2;
              _ -> False
            };
          CJoinRec k1 defs1 body1 ->
            case b of {
              CJoinRec k2 defs2 body2 ->
                eqJoinKind k1 k2 && equalList eqJoinRecDef defs1 defs2 && go body1 body2;
              _ -> False
            };
          CJump n1 args1 ->
            case b of {
              CJump n2 args2 -> eqXName n1 n2 && equalList go args1 args2;
              _ -> False
            };
          CCase s1 mb1 r1 alts1 ->
            case b of {
              CCase s2 mb2 r2 alts2 ->
                go s1 s2 && equalMaybeName mb1 mb2 && eqRep r1 r2 && equalList eqAlt alts1 alts2;
              _ -> False
            };
          CLit l1 ->
            case b of {
              CLit l2 -> eqCoreLit l1 l2;
              _ -> False
            };
          CPrim p1 ->
            case b of {
              CPrim p2 -> eqPrim p1 p2;
              _ -> False
            };
          CCon c1 ->
            case b of {
              CCon c2 -> eqString c1 c2;
              _ -> False
            };
          CHole h1 ->
            case b of {
              CHole h2 -> h1 == h2;
              _ -> False
            }
        }
    } in go;

  -- Normalized constructors.
  mkLam :: [] ((,) XName RuntimeRep) -> CoreExpr -> CoreExpr;
  mkLam params body =
    case params of {
      [] -> body;
      _ ->
        case body of {
          CLam more inner -> CLam (L.append params more) inner;
          _ -> CLam params body
        }
    };

  mkApp :: CoreExpr -> [] CoreExpr -> CoreExpr;
  mkApp fn args =
    case args of {
      [] -> fn;
      _ ->
        case fn of {
          CApp inner prior -> CApp inner (L.append prior args);
          _ -> CApp fn args
        }
    };

  -- Single-step application used by X.erase and Constraint.eraseSourceWith
  -- so saturated 2-arg PSeq lowers identically into strict CCase everywhere.
  mkErasedApp :: CoreExpr -> CoreExpr -> CoreExpr;
  mkErasedApp fn arg =
    case fn of {
      CApp (CPrim PSeq) ((:) first []) -> mkSeqCore RepPtr first arg;
      _ -> mkApp fn ((:) arg [])
    };

  mkLetRec :: [] ((,,) XName RuntimeRep CoreExpr) -> CoreExpr -> CoreExpr;
  mkLetRec defs body =
    case defs of {
      [] -> body;
      _ -> CLetRec defs body
    };

  -- Construct a strict seq CCase bypassing mkCaseFromAlts so first is forced
  -- to WHNF before evaluating second.
  mkSeqCore :: RuntimeRep -> CoreExpr -> CoreExpr -> CoreExpr;
  mkSeqCore resRep first second =
    CCase first Nothing resRep ((:) (CoreAlt (XDefaultPattern Nothing) second) []);

  isSeqCore :: CoreExpr -> Maybe ((,) CoreExpr CoreExpr);
  isSeqCore expr =
    case expr of {
      CCase scrut Nothing _ ((:) (CoreAlt (XDefaultPattern Nothing) body) []) ->
        Just ((,) scrut body);
      _ -> Nothing
    };

  -- Eliminate any leading default alternative lazily (matching surface XCase
  -- and Bootstrap.Runtime semantics where a leading default ignores scrutinee
  -- evaluation and any unreachable trailing arms).
  mkCaseFromAlts :: CoreExpr -> RuntimeRep -> [] CoreAlt -> CoreExpr;
  mkCaseFromAlts scrut resRep alts =
    case alts of {
      (:) (CoreAlt (XDefaultPattern Nothing) body) _ -> body;
      (:) (CoreAlt (XDefaultPattern (Just n)) body) _ -> CLet n RepPtr scrut body;
      _ -> CCase scrut Nothing resRep alts
    };

  -- Compatibility peeling & structural queries.
  peelLam :: CoreExpr -> Maybe ((,,) XName RuntimeRep CoreExpr);
  peelLam expr =
    case expr of {
      CLam params body ->
        case params of {
          [] -> peelLam body;
          (:) ((,) n rep) [] -> Just ((,,) n rep body);
          (:) ((,) n rep) rest -> Just ((,,) n rep (CLam rest body))
        };
      _ -> Nothing
    };

  collectApplications :: [] CoreExpr -> CoreExpr -> (,) CoreExpr ([] CoreExpr);
  collectApplications acc expr =
    case expr of {
      CApp fn args -> collectApplications (L.append args acc) fn;
      _ -> (,) expr acc
    };

  applications :: CoreExpr -> (,) CoreExpr ([] CoreExpr);
  applications = collectApplications [];

  lambdasWithRep :: CoreExpr -> (,) ([] ((,) XName RuntimeRep)) CoreExpr;
  lambdasWithRep expr =
    case expr of {
      CLam params body ->
        case lambdasWithRep body of {
          (,) more inner -> (,) (L.append params more) inner
        };
      _ -> (,) [] expr
    };

  lambdas :: CoreExpr -> (,) ([] XName) CoreExpr;
  lambdas expr =
    case lambdasWithRep expr of {
      (,) params body -> (,) (L.map L.fst params) body
    };

  subterms :: CoreExpr -> [] CoreExpr;
  subterms expr =
    case expr of {
      CLam _ body -> (:) body [];
      CApp fn args -> (:) fn args;
      CLet _ _ rhs body -> (:) rhs ((:) body []);
      CLetRec defs body ->
        L.snoc (L.map (\((,,) _ _ rhs) -> rhs) defs) body;
      CJoin _ _ _ rhs body -> (:) rhs ((:) body []);
      CJoinRec _ defs body ->
        L.snoc (L.map (\((,,) _ _ rhs) -> rhs) defs) body;
      CJump _ args -> args;
      CCase scrut _ _ alts ->
        (:) scrut (L.map (\(CoreAlt _ body) -> body) alts);
      CVar _ -> [];
      CLit _ -> [];
      CPrim _ -> [];
      CCon _ -> [];
      CHole _ -> []
    };

  mapCoreChildren :: (CoreExpr -> CoreExpr) -> CoreExpr -> CoreExpr;
  mapCoreChildren f expr =
    case expr of {
      CLam params body -> CLam params (f body);
      CApp fn args -> CApp (f fn) (L.map f args);
      CLet n rep rhs body -> CLet n rep (f rhs) (f body);
      CLetRec defs body ->
        CLetRec (L.map (\((,,) n rep rhs) -> (,,) n rep (f rhs)) defs) (f body);
      CJoin k n ps rhs body -> CJoin k n ps (f rhs) (f body);
      CJoinRec k defs body ->
        CJoinRec k (L.map (\((,,) n ps rhs) -> (,,) n ps (f rhs)) defs) (f body);
      CJump n args -> CJump n (L.map f args);
      CCase scrut mb rep alts ->
        CCase (f scrut) mb rep (L.map (\(CoreAlt pat body) -> CoreAlt pat (f body)) alts);
      CVar _ -> expr;
      CLit _ -> expr;
      CPrim _ -> expr;
      CCon _ -> expr;
      CHole _ -> expr
    };

  -- Explicit-worklist O(1)-stack predicates and exact binary-XErased-equivalent
  -- node budget query (safe on deep CLet spines).
  hasJoin :: CoreExpr -> Bool;
  hasJoin root =
    let {
      go work =
        case work of {
          [] -> False;
          (:) expr rest ->
            case expr of {
              CJoin _ _ _ _ _ -> True;
              CJoinRec _ _ _ -> True;
              CJump _ _ -> True;
              CLam _ body -> go ((:) body rest);
              CApp fn args -> go ((:) fn (L.append args rest));
              CLet _ _ rhs body -> go ((:) rhs ((:) body rest));
              CLetRec defs body ->
                go (L.foldr (\((,,) _ _ rhs) acc -> (:) rhs acc) ((:) body rest) defs);
              CCase scrut _ _ alts ->
                go ((:) scrut (L.foldr (\(CoreAlt _ body) acc -> (:) body acc) rest alts));
              CVar _ -> go rest;
              CLit _ -> go rest;
              CPrim _ -> go rest;
              CCon _ -> go rest;
              CHole _ -> go rest
            }
        }
    } in go ((:) root []);

  hasJoinRec :: CoreExpr -> Bool;
  hasJoinRec root =
    let {
      go work =
        case work of {
          [] -> False;
          (:) expr rest ->
            case expr of {
              CJoinRec _ _ _ -> True;
              CJoin _ _ _ rhs body -> go ((:) rhs ((:) body rest));
              CJump _ args -> go (L.append args rest);
              CLam _ body -> go ((:) body rest);
              CApp fn args -> go ((:) fn (L.append args rest));
              CLet _ _ rhs body -> go ((:) rhs ((:) body rest));
              CLetRec defs body ->
                go (L.foldr (\((,,) _ _ rhs) acc -> (:) rhs acc) ((:) body rest) defs);
              CCase scrut _ _ alts ->
                go ((:) scrut (L.foldr (\(CoreAlt _ body) acc -> (:) body acc) rest alts));
              CVar _ -> go rest;
              CLit _ -> go rest;
              CPrim _ -> go rest;
              CCon _ -> go rest;
              CHole _ -> go rest
            }
        }
    } in go ((:) root []);

  remainingSize :: Int -> CoreExpr -> Int;
  remainingSize initialBudget root =
    let {
      go budget work =
        if budget < 0
        then 0 - 1
        else case work of {
               [] -> budget;
               (:) expr rest ->
                 if budget <= 0
                 then 0 - 1
                 else case expr of {
                        CLam params body ->
                          let {
                            cost = if L.null params then 1 else L.length params;
                            next = budget - cost
                          } in
                          if next < 0 then 0 - 1 else seq next (go next ((:) body rest));
                        CApp fn args ->
                          let {
                            cost = if L.null args then 1 else L.length args;
                            next = budget - cost
                          } in
                          if next < 0
                          then 0 - 1
                          else seq next (go next ((:) fn (L.append args rest)));
                        CLet _ _ rhs body ->
                          let { next = budget - 1 } in
                          seq next (go next ((:) rhs ((:) body rest)));
                        CLetRec defs body ->
                          let { next = budget - 1 } in
                          seq next
                            (go next
                               ((:) body (L.foldr (\((,,) _ _ rhs) acc -> (:) rhs acc) rest defs)));
                        CJoin _ _ _ rhs body ->
                          let { next = budget - 1 } in
                          seq next (go next ((:) rhs ((:) body rest)));
                        CJoinRec _ defs body ->
                          let { next = budget - 1 } in
                          seq next
                            (go next
                               ((:) body (L.foldr (\((,,) _ _ rhs) acc -> (:) rhs acc) rest defs)));
                        CJump _ args ->
                          let { next = budget - 1 } in
                          seq next (go next (L.append args rest));
                        CCase scrut _ _ alts ->
                          let { next = budget - 1 } in
                          seq next
                            (go next
                               ((:) scrut
                                  (L.foldr (\(CoreAlt _ body) acc -> (:) body acc) rest alts)));
                        CVar _ ->
                          let { next = budget - 1 } in
                          seq next (go next rest);
                        CLit _ ->
                          let { next = budget - 1 } in
                          seq next (go next rest);
                        CPrim _ ->
                          let { next = budget - 1 } in
                          seq next (go next rest);
                        CCon _ ->
                          let { next = budget - 1 } in
                          seq next (go next rest);
                        CHole _ ->
                          let { next = budget - 1 } in
                          seq next (go next rest)
                      }
             }
    } in go initialBudget ((:) root []);

  -- Stack-safe free variable collection across all CoreExpr forms.
  data FreeWork = FreeWork IntSet CoreExpr;

  free :: CoreExpr -> Set XName;
  free root =
    let {
      addId n scope = IS.insert (xNameId n) scope;
      record n scope found =
        let { key = xNameId n } in
        if IS.member key scope || IM.member key found
        then found
        else IM.insert key n found;
      go found work =
        case work of {
          [] -> found;
          (:) (FreeWork scope expr) rest ->
            case expr of {
              CVar n -> go (record n scope found) rest;
              CLam params body ->
                let {
                  inside = L.foldlStrict (\acc ((,) n _) -> addId n acc) scope params
                } in go found ((:) (FreeWork inside body) rest);
              CApp fn args ->
                go found
                  ((:) (FreeWork scope fn)
                     (L.foldr (\arg acc -> (:) (FreeWork scope arg) acc) rest args));
              CLet n _ rhs body ->
                go found
                  ((:) (FreeWork scope rhs)
                     ((:) (FreeWork (addId n scope) body) rest));
              CLetRec defs body ->
                let {
                  inside = L.foldlStrict (\acc ((,,) n _ _) -> addId n acc) scope defs
                } in
                go found
                  ((:) (FreeWork inside body)
                     (L.foldr (\((,,) _ _ rhs) acc -> (:) (FreeWork inside rhs) acc) rest defs));
              CJoin _ j params rhs body ->
                let {
                  rhsScope = L.foldlStrict (\acc ((,) _ n) -> addId n acc) scope params;
                  bodyScope = addId j scope
                } in
                go found
                  ((:) (FreeWork rhsScope rhs)
                     ((:) (FreeWork bodyScope body) rest));
              CJoinRec _ defs body ->
                let {
                  bodyScope = L.foldlStrict (\acc ((,,) j _ _) -> addId j acc) scope defs;
                  pushDef ((,,) _ params rhs) acc =
                    let {
                      rhsScope = L.foldlStrict (\s ((,) _ n) -> addId n s) bodyScope params
                    } in (:) (FreeWork rhsScope rhs) acc
                } in
                go found ((:) (FreeWork bodyScope body) (L.foldr pushDef rest defs));
              CJump j args ->
                go (record j scope found)
                  (L.foldr (\arg acc -> (:) (FreeWork scope arg) acc) rest args);
              CCase scrut mb _ alts ->
                let {
                  altBase = case mb of { Nothing -> scope; Just n -> addId n scope };
                  pushAlt (CoreAlt pat body) acc =
                    let {
                      patScope = L.foldlStrict (\s n -> addId n s) altBase (patternNames pat)
                    } in (:) (FreeWork patScope body) acc
                } in
                go found ((:) (FreeWork scope scrut) (L.foldr pushAlt rest alts));
              CLit _ -> go found rest;
              CPrim _ -> go found rest;
              CCon _ -> go found rest;
              CHole _ -> go found rest
            }
        }
    } in S.fromDistinctAscList (IM.elems (go IM.empty ((:) (FreeWork IS.empty root) [])));
}
