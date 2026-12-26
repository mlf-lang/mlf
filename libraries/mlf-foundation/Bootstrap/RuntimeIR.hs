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

  -- Unified compact runtime IR shared across erasure, interpreter, cross-crate
  -- unfolding analysis, and LLVM optimization/codegen (Pillar 3 M2.5 RFC v1.1).
  -- Replaces the former Bootstrap.Types.XErased + Bootstrap.LLVM.Core split
  -- while keeping GHC-Core-style 1-object hot constructors (CApp, CLam, flat literals).
  data RuntimeRep
    = RepPtr
    | RepInt
    | RepDouble
    | RepBool;

  data JoinKind = JoinPure | JoinST | JoinIO;

  data CoreAlt = CoreAlt XPattern CoreExpr;

  -- Every CCase strictly evaluates its scrutinee to WHNF.
  -- Saturated PSeq first second is unified into:
  --   CCase first Nothing resRep [CoreAlt (XDefaultPattern Nothing) second].
  -- Hot constructors (CApp, CLam, CInt, CDouble, CBool, CString) are flat
  -- single heap objects (zero intermediate Cons/tuple/CoreLit boxing).
  data CoreExpr
    = CVar XName
    | CLam XName RuntimeRep CoreExpr
    | CApp CoreExpr CoreExpr
    | CLet XName RuntimeRep CoreExpr CoreExpr
    | CLetRec [(XName, RuntimeRep, CoreExpr)] CoreExpr
    | CJoin JoinKind XName [(RuntimeRep, XName)] CoreExpr CoreExpr
    | CJoinRec JoinKind [(XName, [(RuntimeRep, XName)], CoreExpr)] CoreExpr
    | CJump XName [CoreExpr]
    | CCase CoreExpr (Maybe XName) RuntimeRep [CoreAlt]
    | CInt Int
    | CDouble Double
    | CBool Bool
    | CString String
    | CPrim Primitive
    | CCon String
    | CHole Int;

  -- Unit-level read-only constructor metadata (arity, strictness bits,
  -- monomorphic field representations) and $strict$ wrapper lookup table.
  data ConInfo = ConInfo Int [Bool] [RuntimeRep];

  data ConTable = ConTable (Map String ConInfo) (Map String (String, [Bool]));

  conInfoArity :: ConInfo -> Int;
  conInfoArity (ConInfo arity _ _) = arity;

  conInfoStrictBits :: ConInfo -> [Bool];
  conInfoStrictBits (ConInfo _ strictBits _) = strictBits;

  conInfoFieldReps :: ConInfo -> [RuntimeRep];
  conInfoFieldReps (ConInfo _ _ fieldReps) = fieldReps;

  conTableInfos :: ConTable -> Map String ConInfo;
  conTableInfos (ConTable infos _) = infos;

  conTableWrappers :: ConTable -> Map String (String, [Bool]);
  conTableWrappers (ConTable _ wrappers) = wrappers;

  emptyConTable :: ConTable;
  emptyConTable = ConTable M.empty M.empty;

  fieldToRep :: Field -> RuntimeRep;
  fieldToRep field =
    case field of {
      Applied name [] ->
        if eqString name "Int"
        then RepInt
        else if eqString name "Double"
             then RepDouble
             else if eqString name "Bool"
                  then RepBool
                  else RepPtr;
      _ -> RepPtr
    };

  dataDeclConstructors :: DataDecl -> [ConstructorDecl];
  dataDeclConstructors decl =
    case decl of {
      DataDecl _ _ ctors -> ctors;
      DataDeclK _ _ ctors -> ctors
    };

  buildConTable :: [DataDecl] -> Map String [Bool] -> Map String (String, [Bool]) -> ConTable;
  buildConTable decls strictByCtor wrappers =
    let {
      addCtor acc (ConstructorDecl cname fields) =
        let {
          arity = L.length fields;
          reps = L.map fieldToRep fields;
          bits =
            case M.lookup compareString cname strictByCtor of {
              Just bs ->
                if L.length bs == arity
                then bs
                else L.replicate arity False;
              Nothing -> L.replicate arity False
            };
          next = M.insert compareString cname (ConInfo arity bits reps) acc
        } in seq next next;
      fromDecls =
        L.foldlStrict
          (\acc decl -> L.foldlStrict addCtor acc (dataDeclConstructors decl))
          M.empty
          decls;
      withExtraStrict =
        L.foldlStrict
          (\acc (cname, bits) ->
             if M.member compareString cname acc
             then acc
             else let {
               arity = L.length bits;
               next = M.insert compareString cname (ConInfo arity bits (L.replicate arity RepPtr)) acc
             } in seq next next)
          fromDecls
          (M.toList strictByCtor)
    } in ConTable withExtraStrict wrappers;

  mergeConTableStrict :: Map String [Bool] -> ConTable -> ConTable;
  mergeConTableStrict extraStrict (ConTable infos wrappers) =
    if M.null extraStrict
    then ConTable infos wrappers
    else let {
      mergeOne acc (cname, bits) =
        case M.lookup compareString cname acc of {
          Nothing ->
            let {
              arity = L.length bits;
              next = M.insert compareString cname (ConInfo arity bits (L.replicate arity RepPtr)) acc
            } in seq next next;
          Just (ConInfo arity oldBits reps) ->
            if L.length bits == arity
            then let {
              merged = L.zipWith (||) oldBits bits;
              next = M.insert compareString cname (ConInfo arity merged reps) acc
            } in seq next next
            else acc
        };
      mergedInfos = L.foldlStrict mergeOne infos (M.toList extraStrict)
    } in ConTable mergedInfos wrappers;

  lookupConInfo :: ConTable -> String -> Maybe ConInfo;
  lookupConInfo (ConTable infos _) cname = M.lookup compareString cname infos;

  conFieldRep :: ConTable -> String -> Int -> RuntimeRep;
  conFieldRep tbl cname idx =
    case lookupConInfo tbl cname of {
      Nothing -> RepPtr;
      Just (ConInfo _ _ reps) -> L.fromMaybe RepPtr (L.at idx reps)
    };

  conFieldStrict :: ConTable -> String -> Int -> Bool;
  conFieldStrict tbl cname idx =
    case lookupConInfo tbl cname of {
      Nothing -> False;
      Just (ConInfo _ bits _) -> L.fromMaybe False (L.at idx bits)
    };

  lookupConWrapper :: ConTable -> String -> Maybe (String, [Bool]);
  lookupConWrapper (ConTable _ wrappers) key = M.lookup compareString key wrappers;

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

  patternNames :: XPattern -> [XName];
  patternNames pat =
    case pat of {
      XConstructorPattern _ ns -> L.catMaybes ns;
      XDefaultPattern n -> L.maybeToList n
    };

  equalMaybeName :: Maybe XName -> Maybe XName -> Bool;
  equalMaybeName left right =
    case (left, right) of {
      (Nothing, Nothing) -> True;
      (Just a, Just b) -> eqXName a b;
      _ -> False
    };

  equalList :: forall a. (a -> a -> Bool) -> [a] -> [a] -> Bool;
  equalList eq xs ys =
    case (xs, ys) of {
      ([], []) -> True;
      (a : as, b : bs) -> eq a b && equalList eq as bs;
      _ -> False
    };

  equalPattern :: XPattern -> XPattern -> Bool;
  equalPattern left right =
    case (left, right) of {
      (XConstructorPattern c ns, XConstructorPattern d ms) ->
        eqString c d && equalList equalMaybeName ns ms;
      (XDefaultPattern n, XDefaultPattern m) -> equalMaybeName n m;
      _ -> False
    };

  eqRuntimeRep :: RuntimeRep -> RuntimeRep -> Bool;
  eqRuntimeRep left right =
    case (left, right) of {
      (RepPtr, RepPtr) -> True;
      (RepInt, RepInt) -> True;
      (RepDouble, RepDouble) -> True;
      (RepBool, RepBool) -> True;
      _ -> False
    };

  eqJoinKind :: JoinKind -> JoinKind -> Bool;
  eqJoinKind left right =
    case (left, right) of {
      (JoinPure, JoinPure) -> True;
      (JoinST, JoinST) -> True;
      (JoinIO, JoinIO) -> True;
      _ -> False
    };

  -- Structural CoreExpr equality parameterized by primitive equality (so
  -- Bootstrap.RuntimeIR stays in mlf-foundation without importing
  -- Bootstrap.Primitive) and whether RuntimeRep annotations are compared.
  equalCoreWith :: (Primitive -> Primitive -> Bool) -> Bool -> CoreExpr -> CoreExpr -> Bool;
  equalCoreWith eqPrim checkRep =
    let {
      eqRep r1 r2 = L.not checkRep || eqRuntimeRep r1 r2;
      eqJoinParam (r1, n1) (r2, n2) = eqRep r1 r2 && eqXName n1 n2;
      eqLetRecDef (n1, r1, e1) (n2, r2, e2) = eqXName n1 n2 && eqRep r1 r2 && go e1 e2;
      eqJoinRecDef (n1, ps1, e1) (n2, ps2, e2) =
        eqXName n1 n2 && equalList eqJoinParam ps1 ps2 && go e1 e2;
      eqAlt (CoreAlt p1 b1) (CoreAlt p2 b2) = equalPattern p1 p2 && go b1 b2;
      go a b =
        case a of {
          CVar n ->
            case b of {
              CVar m -> eqXName n m;
              _ -> False
            };
          CLam n1 r1 body1 ->
            case b of {
              CLam n2 r2 body2 -> eqXName n1 n2 && eqRep r1 r2 && go body1 body2;
              _ -> False
            };
          CApp f1 x1 ->
            case b of {
              CApp f2 x2 -> go f1 f2 && go x1 x2;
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
                eqJoinKind k1 k2 && eqXName n1 n2 && equalList eqJoinParam ps1 ps2 &&
                go rhs1 rhs2 && go body1 body2;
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
          CInt i1 ->
            case b of {
              CInt i2 -> i1 == i2;
              _ -> False
            };
          CDouble d1 ->
            case b of {
              CDouble d2 -> doubleToBits d1 == doubleToBits d2;
              _ -> False
            };
          CBool b1 ->
            case b of {
              CBool b2 -> if b1 then b2 else L.not b2;
              _ -> False
            };
          CString s1 ->
            case b of {
              CString s2 -> eqString s1 s2;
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

  -- Multi-parameter / multi-argument convenience constructors (O(k), zero L.append).
  mkLam :: [(XName, RuntimeRep)] -> CoreExpr -> CoreExpr;
  mkLam params body = L.foldr (\(n, rep) acc -> CLam n rep acc) body params;

  mkApp :: CoreExpr -> [CoreExpr] -> CoreExpr;
  mkApp fn args = L.foldlStrict CApp fn args;

  -- Single-step O(1) application used by X.erase and Constraint.eraseSourceWith
  -- so saturated 2-arg PSeq lowers identically into strict CCase everywhere.
  mkErasedApp :: CoreExpr -> CoreExpr -> CoreExpr;
  mkErasedApp fn arg =
    case fn of {
      CApp (CPrim PSeq) first -> mkSeqCore RepPtr first arg;
      _ -> CApp fn arg
    };

  mkLetRec :: [(XName, RuntimeRep, CoreExpr)] -> CoreExpr -> CoreExpr;
  mkLetRec defs body =
    case defs of {
      [] -> body;
      _ -> CLetRec defs body
    };

  -- Construct a strict seq CCase bypassing mkCaseFromAlts so first is forced
  -- to WHNF before evaluating second.
  mkSeqCore :: RuntimeRep -> CoreExpr -> CoreExpr -> CoreExpr;
  mkSeqCore resRep first second =
    CCase first Nothing resRep [CoreAlt (XDefaultPattern Nothing) second];

  isSeqCore :: CoreExpr -> Maybe (CoreExpr, CoreExpr);
  isSeqCore expr =
    case expr of {
      CCase scrut Nothing _ [CoreAlt (XDefaultPattern Nothing) body] ->
        Just (scrut, body);
      _ -> Nothing
    };

  -- Eliminate any leading default alternative lazily (matching surface XCase
  -- and Bootstrap.Runtime semantics where a leading default ignores scrutinee
  -- evaluation and any unreachable trailing arms).
  mkCaseFromAltsWithScrutRep :: CoreExpr -> RuntimeRep -> RuntimeRep -> [CoreAlt] -> CoreExpr;
  mkCaseFromAltsWithScrutRep scrut scrutRep resRep alts =
    case alts of {
      CoreAlt (XDefaultPattern Nothing) body : _ -> body;
      CoreAlt (XDefaultPattern (Just n)) body : _ -> CLet n scrutRep scrut body;
      _ -> CCase scrut Nothing resRep alts
    };

  mkCaseFromAlts :: CoreExpr -> RuntimeRep -> [CoreAlt] -> CoreExpr;
  mkCaseFromAlts scrut resRep alts =
    mkCaseFromAltsWithScrutRep scrut RepPtr resRep alts;

  -- Strict O(k) tail-accumulating spine peelers (zero L.append).
  collectApplications :: [CoreExpr] -> CoreExpr -> (CoreExpr, [CoreExpr]);
  collectApplications acc expr =
    case expr of {
      CApp fn arg -> collectApplications (arg : acc) fn;
      _ -> (expr, acc)
    };

  applications :: CoreExpr -> (CoreExpr, [CoreExpr]);
  applications = collectApplications [];

  lambdasWithRep :: CoreExpr -> ([(XName, RuntimeRep)], CoreExpr);
  lambdasWithRep =
    let {
      go acc expr =
        case expr of {
          CLam n rep body -> go ((n, rep) : acc) body;
          _ -> (L.reverse acc, expr)
        }
    } in go [];

  lambdas :: CoreExpr -> ([XName], CoreExpr);
  lambdas =
    let {
      go acc expr =
        case expr of {
          CLam n _ body -> go (n : acc) body;
          _ -> (L.reverse acc, expr)
        }
    } in go [];

  subterms :: CoreExpr -> [CoreExpr];
  subterms expr =
    case expr of {
      CLam _ _ body -> [body];
      CApp fn arg -> [fn, arg];
      CLet _ _ rhs body -> [rhs, body];
      CLetRec defs body ->
        L.snoc (L.map (\(_, _, rhs) -> rhs) defs) body;
      CJoin _ _ _ rhs body -> [rhs, body];
      CJoinRec _ defs body ->
        L.snoc (L.map (\(_, _, rhs) -> rhs) defs) body;
      CJump _ args -> args;
      CCase scrut _ _ alts ->
        scrut : L.map (\(CoreAlt _ body) -> body) alts;
      CVar _ -> [];
      CInt _ -> [];
      CDouble _ -> [];
      CBool _ -> [];
      CString _ -> [];
      CPrim _ -> [];
      CCon _ -> [];
      CHole _ -> []
    };

  mapCoreChildren :: (CoreExpr -> CoreExpr) -> CoreExpr -> CoreExpr;
  mapCoreChildren f expr =
    case expr of {
      CLam n rep body -> CLam n rep (f body);
      CApp fn arg -> CApp (f fn) (f arg);
      CLet n rep rhs body -> CLet n rep (f rhs) (f body);
      CLetRec defs body ->
        CLetRec (L.map (\(n, rep, rhs) -> (n, rep, f rhs)) defs) (f body);
      CJoin k n ps rhs body -> CJoin k n ps (f rhs) (f body);
      CJoinRec k defs body ->
        CJoinRec k (L.map (\(n, ps, rhs) -> (n, ps, f rhs)) defs) (f body);
      CJump n args -> CJump n (L.map f args);
      CCase scrut mb rep alts ->
        CCase (f scrut) mb rep (L.map (\(CoreAlt pat body) -> CoreAlt pat (f body)) alts);
      CVar _ -> expr;
      CInt _ -> expr;
      CDouble _ -> expr;
      CBool _ -> expr;
      CString _ -> expr;
      CPrim _ -> expr;
      CCon _ -> expr;
      CHole _ -> expr
    };

  -- Explicit-worklist O(1)-stack predicates (safe on deep CLet/CCase/CLetRec spines).
  hasJoin :: CoreExpr -> Bool;
  hasJoin root =
    let {
      go work =
        case work of {
          [] -> False;
          expr : rest ->
            case expr of {
              CJoin _ _ _ _ _ -> True;
              CJoinRec _ _ _ -> True;
              CJump _ _ -> True;
              CLam _ _ body -> go (body : rest);
              CApp fn arg -> go (fn : arg : rest);
              CLet _ _ rhs body -> go (rhs : body : rest);
              CLetRec defs body ->
                let {
                  nextWork =
                    L.foldlStrict (\acc (_, _, rhs) -> rhs : acc) (body : rest) defs
                } in seq nextWork (go nextWork);
              CCase scrut _ _ alts ->
                let {
                  altWork =
                    L.foldlStrict (\acc (CoreAlt _ body) -> body : acc) rest alts
                } in seq altWork (go (scrut : altWork));
              CVar _ -> go rest;
              CInt _ -> go rest;
              CDouble _ -> go rest;
              CBool _ -> go rest;
              CString _ -> go rest;
              CPrim _ -> go rest;
              CCon _ -> go rest;
              CHole _ -> go rest
            }
        }
    } in go [root];

  hasJoinRec :: CoreExpr -> Bool;
  hasJoinRec root =
    let {
      go work =
        case work of {
          [] -> False;
          expr : rest ->
            case expr of {
              CJoinRec _ _ _ -> True;
              CJoin _ _ _ rhs body -> go (rhs : body : rest);
              CJump _ args ->
                let {
                  nextWork = L.foldlStrict (\acc arg -> arg : acc) rest args
                } in seq nextWork (go nextWork);
              CLam _ _ body -> go (body : rest);
              CApp fn arg -> go (fn : arg : rest);
              CLet _ _ rhs body -> go (rhs : body : rest);
              CLetRec defs body ->
                let {
                  nextWork =
                    L.foldlStrict (\acc (_, _, rhs) -> rhs : acc) (body : rest) defs
                } in seq nextWork (go nextWork);
              CCase scrut _ _ alts ->
                let {
                  altWork =
                    L.foldlStrict (\acc (CoreAlt _ body) -> body : acc) rest alts
                } in seq altWork (go (scrut : altWork));
              CVar _ -> go rest;
              CInt _ -> go rest;
              CDouble _ -> go rest;
              CBool _ -> go rest;
              CString _ -> go rest;
              CPrim _ -> go rest;
              CCon _ -> go rest;
              CHole _ -> go rest
            }
        }
    } in go [root];

  -- Zero-heap-allocation direct recursive node budget query (depth <= budget <= 128,
  -- 1:1 equivalent to former binary XErased accounting).
  remainingSize :: Int -> CoreExpr -> Int;
  remainingSize budget expr =
    if budget <= 0
    then 0 - 1
    else let { next = budget - 1 } in
         seq next
           (case expr of {
              CLam _ _ body -> remainingSize next body;
              CApp fn arg ->
                let { left = remainingSize next fn } in
                if left < 0 then left else remainingSize left arg;
              CLet _ _ rhs body ->
                let { left = remainingSize next rhs } in
                if left < 0 then left else remainingSize left body;
              CLetRec defs body ->
                let {
                  goDefs b ds =
                    if b < 0
                    then b
                    else case ds of {
                           [] -> remainingSize b body;
                           (_, _, rhs) : rest -> goDefs (remainingSize b rhs) rest
                         }
                } in goDefs next defs;
              CJoin _ _ _ rhs body ->
                let { left = remainingSize next rhs } in
                if left < 0 then left else remainingSize left body;
              CJoinRec _ defs body ->
                let {
                  goDefs b ds =
                    if b < 0
                    then b
                    else case ds of {
                           [] -> remainingSize b body;
                           (_, _, rhs) : rest -> goDefs (remainingSize b rhs) rest
                         }
                } in goDefs next defs;
              CJump _ args ->
                let {
                  goArgs b xs =
                    if b < 0
                    then b
                    else case xs of {
                           [] -> b;
                           a : rest -> goArgs (remainingSize b a) rest
                         }
                } in goArgs next args;
              CCase scrut _ _ alts ->
                let {
                  goAlts b xs =
                    if b < 0
                    then b
                    else case xs of {
                           [] -> b;
                           CoreAlt _ body : rest -> goAlts (remainingSize b body) rest
                         };
                  afterScrut = remainingSize next scrut
                } in goAlts afterScrut alts;
              CVar _ -> next;
              CInt _ -> next;
              CDouble _ -> next;
              CBool _ -> next;
              CString _ -> next;
              CPrim _ -> next;
              CCon _ -> next;
              CHole _ -> next
            });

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
      pushStrict f base xs =
        seq base (L.foldlStrict (\acc x -> f x acc) base (L.reverse xs));
      go found work =
        seq found
          (case work of {
             [] -> found;
             FreeWork scope expr : rest ->
               seq scope
                 (case expr of {
                    CVar n -> go (record n scope found) rest;
                    CLam n _ body ->
                      let { bodyScope = addId n scope } in
                      seq bodyScope (go found (FreeWork bodyScope body : rest));
                    CApp fn arg ->
                      go found (FreeWork scope fn : FreeWork scope arg : rest);
                    CLet n _ rhs body ->
                      let { bodyScope = addId n scope } in
                      seq bodyScope
                        (go found
                           (FreeWork scope rhs : FreeWork bodyScope body : rest));
                    CLetRec defs body ->
                      let {
                        inside = L.foldlStrict (\acc (n, _, _) -> addId n acc) scope defs;
                        tailWork =
                          seq inside
                            (pushStrict (\(_, _, rhs) acc -> FreeWork inside rhs : acc) rest defs)
                      } in
                      seq tailWork (go found (FreeWork inside body : tailWork));
                    CJoin _ j params rhs body ->
                      let {
                        rhsScope = L.foldlStrict (\acc (_, n) -> addId n acc) scope params;
                        bodyScope = addId j scope
                      } in
                      seq rhsScope
                        (seq bodyScope
                           (go found
                              (FreeWork rhsScope rhs : FreeWork bodyScope body : rest)));
                    CJoinRec _ defs body ->
                      let {
                        bodyScope = L.foldlStrict (\acc (j, _, _) -> addId j acc) scope defs;
                        pushDef (_, params, rhs) acc =
                          let {
                            rhsScope = L.foldlStrict (\s (_, n) -> addId n s) bodyScope params
                          } in seq rhsScope (FreeWork rhsScope rhs : acc);
                        tailWork = seq bodyScope (pushStrict pushDef rest defs)
                      } in
                      seq tailWork (go found (FreeWork bodyScope body : tailWork));
                    CJump j args ->
                      let {
                        nextFound = record j scope found;
                        nextWork = pushStrict (\arg acc -> FreeWork scope arg : acc) rest args
                      } in
                      seq nextFound (seq nextWork (go nextFound nextWork));
                    CCase scrut mb _ alts ->
                      let {
                        altBase = case mb of { Nothing -> scope; Just n -> addId n scope };
                        pushAlt (CoreAlt pat body) acc =
                          let {
                            patScope = L.foldlStrict (\s n -> addId n s) altBase (patternNames pat)
                          } in seq patScope (FreeWork patScope body : acc);
                        tailWork = seq altBase (pushStrict pushAlt rest alts)
                      } in
                      seq tailWork (go found (FreeWork scope scrut : tailWork));
                    CInt _ -> go found rest;
                    CDouble _ -> go found rest;
                    CBool _ -> go found rest;
                    CString _ -> go found rest;
                    CPrim _ -> go found rest;
                    CCon _ -> go found rest;
                    CHole _ -> go found rest
                  })
           })
    } in S.fromDistinctAscList (IM.elems (go IM.empty [FreeWork IS.empty root]));
}
