-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.Core where {
  import MLF.Primitive;
  import Bootstrap.Types hiding (Core(..));
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.X.Syntax as X;

  -- Compact Mini-STG IR internal to mlf-llvm (M1: first-class Join Points;
  -- M2: unboxed scalar CoreRep for join parameters and private $w workers).
  -- Keeps Bootstrap.Types.XErased and .mlfco serialization completely unchanged.
  data CoreRep
    = RepPtr
    | RepI64
    | RepF64;

  eqCoreRep :: CoreRep -> CoreRep -> Bool;
  eqCoreRep left right =
    case (,) left right of {
      (,) RepPtr RepPtr -> True;
      (,) RepI64 RepI64 -> True;
      (,) RepF64 RepF64 -> True;
      _ -> False
    };

  isUnboxedRep :: CoreRep -> Bool;
  isUnboxedRep rep =
    case rep of {
      RepPtr -> False;
      RepI64 -> True;
      RepF64 -> True
    };

  coreRepLlvmType :: CoreRep -> String;
  coreRepLlvmType rep =
    case rep of {
      RepPtr -> "ptr";
      RepI64 -> "i64";
      RepF64 -> "double"
    };

  data JoinKind = JoinPure | JoinST | JoinIO;

  eqJoinKind :: JoinKind -> JoinKind -> Bool;
  eqJoinKind left right =
    case (,) left right of {
      (,) JoinPure JoinPure -> True;
      (,) JoinST JoinST -> True;
      (,) JoinIO JoinIO -> True;
      _ -> False
    };

  data CoreLit
    = LitInt Int
    | LitDouble Double
    | LitBool Bool
    | LitString String;

  data CoreAlt = CoreAlt XPattern CoreExpr;

  -- Every CCase strictly evaluates its scrutinee to WHNF.
  -- PSeq a b is unified into CCase a Nothing [CoreAlt (XDefaultPattern Nothing) b].
  data CoreExpr
    = CVar XName
    | CLam ([] XName) CoreExpr
    | CApp CoreExpr ([] CoreExpr)
    | CLet XName CoreExpr CoreExpr
    | CLetRec ([] ((,) XName CoreExpr)) CoreExpr
    | CJoin JoinKind XName ([] ((,) CoreRep XName)) CoreExpr CoreExpr
    | CJoinRec JoinKind ([] ((,,) XName ([] ((,) CoreRep XName)) CoreExpr)) CoreExpr
    | CJump XName ([] CoreExpr)
    | CCase CoreExpr (Maybe XName) ([] CoreAlt)
    | CLit CoreLit
    | CPrim Primitive
    | CCon String
    | CHole Int;

  isSeqCase :: CoreExpr -> Maybe ((,) CoreExpr CoreExpr);
  isSeqCase expr =
    case expr of {
      CCase scrut Nothing ((:) (CoreAlt (XDefaultPattern Nothing) body) []) -> Just ((,) scrut body);
      _ -> Nothing
    };

  mkSeqCore :: CoreExpr -> CoreExpr -> CoreExpr;
  mkSeqCore first second =
    CCase first Nothing ((:) (CoreAlt (XDefaultPattern Nothing) second) []);

  mkAppCore :: CoreExpr -> [] CoreExpr -> CoreExpr;
  mkAppCore fn args =
    if L.null args then fn
    else case fn of {
      CApp inner prior -> CApp inner (L.append prior args);
      _ -> CApp fn args
    };

  -- Convert XErased into compact Mini-STG CoreExpr.
  -- Preserves exact lazy 1-arm default XECase semantics (does NOT force scrutinee),
  -- while unifying strict PSeq into CCase.
  fromErased :: XErased -> CoreExpr;
  fromErased term =
    case term of {
      XEVar n -> CVar n;
      XEInt n -> CLit (LitInt n);
      XEDouble d -> CLit (LitDouble d);
      XEBool b -> CLit (LitBool b);
      XEString s -> CLit (LitString s);
      XEPrimitive p -> CPrim p;
      XEConstructor c -> CCon c;
      XEEvidenceHole h -> CHole h;
      XEAbs _ _ ->
        case X.lambdas term of {
          (,) params body -> CLam params (fromErased body)
        };
      XEApp _ _ ->
        case X.applications term of {
          (,) (XEPrimitive PSeq) ((:) first ((:) second [])) ->
            mkSeqCore (fromErased first) (fromErased second);
          (,) head args ->
            CApp (fromErased head) (L.map fromErased args)
        };
      XELet n rhs body -> CLet n (fromErased rhs) (fromErased body);
      XELetRec defs body ->
        CLetRec (L.map (\((,) n rhs) -> (,) n (fromErased rhs)) defs) (fromErased body);
      XECase scrut alts ->
        case alts of {
          (:) (XErasedAlternative (XDefaultPattern Nothing) body) [] ->
            fromErased body;
          (:) (XErasedAlternative (XDefaultPattern (Just n)) body) [] ->
            CLet n (fromErased scrut) (fromErased body);
          _ ->
            CCase (fromErased scrut) Nothing
              (L.map (\(XErasedAlternative pat body) -> CoreAlt pat (fromErased body)) alts)
        }
    };

  -- Lossless conversion back to XErased when no join points are present.
  toErasedMaybe :: CoreExpr -> Maybe XErased;
  toErasedMaybe expr =
    case expr of {
      CVar n -> Just (XEVar n);
      CLit (LitInt n) -> Just (XEInt n);
      CLit (LitDouble d) -> Just (XEDouble d);
      CLit (LitBool b) -> Just (XEBool b);
      CLit (LitString s) -> Just (XEString s);
      CPrim p -> Just (XEPrimitive p);
      CCon c -> Just (XEConstructor c);
      CHole h -> Just (XEEvidenceHole h);
      CLam params body ->
        case toErasedMaybe body of {
          Nothing -> Nothing;
          Just body' -> Just (L.foldr XEAbs body' params)
        };
      CApp fn args ->
        case toErasedMaybe fn of {
          Nothing -> Nothing;
          Just fn' ->
            case L.mapM toErasedMaybe args of {
              Nothing -> Nothing;
              Just args' -> Just (L.foldl XEApp fn' args')
            }
        };
      CLet n rhs body ->
        case (,) (toErasedMaybe rhs) (toErasedMaybe body) of {
          (,) (Just rhs') (Just body') -> Just (XELet n rhs' body');
          _ -> Nothing
        };
      CLetRec defs body ->
        case L.mapM (\((,) n rhs) -> fmap ((,) n) (toErasedMaybe rhs)) defs of {
          Nothing -> Nothing;
          Just defs' ->
            case toErasedMaybe body of {
              Nothing -> Nothing;
              Just body' -> Just (XELetRec defs' body')
            }
        };
      CJoin _ _ _ _ _ -> Nothing;
      CJoinRec _ _ _ -> Nothing;
      CJump _ _ -> Nothing;
      CCase scrut mb alts ->
        case (,) mb alts of {
          (,) Nothing ((:) (CoreAlt (XDefaultPattern Nothing) body) []) ->
            case (,) (toErasedMaybe scrut) (toErasedMaybe body) of {
              (,) (Just s') (Just b') -> Just (XEApp (XEApp (XEPrimitive PSeq) s') b');
              _ -> Nothing
            };
          (,) (Just n) ((:) (CoreAlt (XDefaultPattern Nothing) body) []) ->
            case (,) (toErasedMaybe scrut) (toErasedMaybe body) of {
              (,) (Just s') (Just b') -> Just (XELet n s' (XEApp (XEApp (XEPrimitive PSeq) (XEVar n)) b'));
              _ -> Nothing
            };
          _ ->
            case toErasedMaybe scrut of {
              Nothing -> Nothing;
              Just s' ->
                case L.mapM (\(CoreAlt pat armBody) -> fmap (XErasedAlternative pat) (toErasedMaybe armBody)) alts of {
                  Nothing -> Nothing;
                  Just alts' ->
                    case mb of {
                      Nothing -> Just (XECase s' alts');
                      Just n -> Just (XELet n s' (XECase (XEVar n) alts'))
                    }
                }
            }
        }
    };

  hasJoin :: CoreExpr -> Bool;
  hasJoin expr =
    case expr of {
      CJoin _ _ _ _ _ -> True;
      CJoinRec _ _ _ -> True;
      CJump _ _ -> True;
      CLam _ body -> hasJoin body;
      CApp fn args -> hasJoin fn || L.any hasJoin args;
      CLet _ rhs body -> hasJoin rhs || hasJoin body;
      CLetRec defs body -> L.any (\((,) _ rhs) -> hasJoin rhs) defs || hasJoin body;
      CCase scrut _ alts ->
        hasJoin scrut || L.any (\(CoreAlt _ body) -> hasJoin body) alts;
      _ -> False
    };

  hasJoinRec :: CoreExpr -> Bool;
  hasJoinRec expr =
    case expr of {
      CJoinRec _ _ _ -> True;
      CJoin _ _ _ rhs body -> hasJoinRec rhs || hasJoinRec body;
      CLam _ body -> hasJoinRec body;
      CApp fn args -> hasJoinRec fn || L.any hasJoinRec args;
      CLet _ rhs body -> hasJoinRec rhs || hasJoinRec body;
      CLetRec defs body -> L.any (\((,) _ rhs) -> hasJoinRec rhs) defs || hasJoinRec body;
      CCase scrut _ alts ->
        hasJoinRec scrut || L.any (\(CoreAlt _ body) -> hasJoinRec body) alts;
      _ -> False
    };

  -- True if expr contains a free CJump targeting any join id in targets (respecting shadowing).
  hasJumpTo :: IntSet -> CoreExpr -> Bool;
  hasJumpTo targets expr =
    if IS.null targets then False
    else let {
      dropNames ns s = L.foldlStrict (\acc n -> IS.delete (X.nameId n) acc) s ns;
      go s term =
        if IS.null s then False
        else case term of {
          CJump j args -> IS.member (X.nameId j) s || L.any (go s) args;
          CLam ps body -> go (dropNames ps s) body;
          CApp fn args -> go s fn || L.any (go s) args;
          CLet n rhs body -> go s rhs || go (IS.delete (X.nameId n) s) body;
          CLetRec defs body ->
            let { s' = dropNames (L.map L.fst defs) s } in
            L.any (\((,) _ rhs) -> go s' rhs) defs || go s' body;
          CJoin _ j ps rhs body ->
            go (dropNames (L.map L.snd ps) s) rhs || go (IS.delete (X.nameId j) s) body;
          CJoinRec _ defs body ->
            let { sBase = dropNames (L.map (\((,,) j _ _) -> j) defs) s } in
            L.any (\((,,) _ ps rhs) -> go (dropNames (L.map L.snd ps) sBase) rhs) defs || go sBase body;
          CCase scrut mb alts ->
            let { s1 = case mb of { Nothing -> s; Just n -> IS.delete (X.nameId n) s } } in
            go s scrut || L.any (\(CoreAlt pat b) -> go (dropNames (X.patternNames pat) s1) b) alts;
          _ -> False
        }
    } in go targets expr;

  -- Erase local self-contained CJoin / CJoinRec / CJump back to ordinary CLet / CLetRec / CApp
  -- when a previously Pure sub-expression (activeJ == IM.empty) is newly exposed under a
  -- JoinST / JoinIO context (e.g. a non-CLam bind continuation becoming CLam after sinking or
  -- branch folding).
  eraseJoinsCore :: CoreExpr -> CoreExpr;
  eraseJoinsCore expr =
    if L.not (hasJoin expr) then expr
    else case expr of {
      CLam ps body -> CLam ps (eraseJoinsCore body);
      CApp fn args -> mkAppCore (eraseJoinsCore fn) (L.map eraseJoinsCore args);
      CLet n rhs body -> CLet n (eraseJoinsCore rhs) (eraseJoinsCore body);
      CLetRec defs body ->
        CLetRec (L.map (\((,) n rhs) -> (,) n (eraseJoinsCore rhs)) defs) (eraseJoinsCore body);
      CJoin _ j ps rhs body ->
        let {
          rhs' = eraseJoinsCore rhs;
          body' = eraseJoinsCore body;
          bound = if L.null ps then rhs' else CLam (L.map L.snd ps) rhs'
        } in CLet j bound body';
      CJoinRec _ defs body ->
        let {
          defs' = L.map (\((,,) j ps rhs) ->
            let { rhs' = eraseJoinsCore rhs } in
            (,) j (if L.null ps then rhs' else CLam (L.map L.snd ps) rhs')) defs
        } in CLetRec defs' (eraseJoinsCore body);
      CJump j args ->
        if L.null args then CVar j else CApp (CVar j) (L.map eraseJoinsCore args);
      CCase scrut mb alts ->
        CCase (eraseJoinsCore scrut) mb
          (L.map (\(CoreAlt pat b) -> CoreAlt pat (eraseJoinsCore b)) alts);
      _ -> expr
    };

  remainingCoreSize :: Int -> CoreExpr -> Int;
  remainingCoreSize budget expr =
    if budget < 0 then budget
    else let {
      rest = budget - 1;
      foldList rem xs =
        case xs of {
          [] -> rem;
          (:) x more ->
            if rem < 0 then rem else foldList (remainingCoreSize rem x) more
        }
    } in case expr of {
      CLam _ body -> remainingCoreSize rest body;
      CApp fn args -> foldList (remainingCoreSize rest fn) args;
      CLet _ rhs body ->
        let { r1 = remainingCoreSize rest rhs } in
        if r1 < 0 then r1 else remainingCoreSize r1 body;
      CLetRec defs body ->
        let { r1 = foldList rest (L.map L.snd defs) } in
        if r1 < 0 then r1 else remainingCoreSize r1 body;
      CJoin _ _ _ rhs body ->
        let { r1 = remainingCoreSize rest rhs } in
        if r1 < 0 then r1 else remainingCoreSize r1 body;
      CJoinRec _ defs body ->
        let { r1 = foldList rest (L.map (\((,,) _ _ rhs) -> rhs) defs) } in
        if r1 < 0 then r1 else remainingCoreSize r1 body;
      CJump _ args -> foldList rest args;
      CCase scrut _ alts ->
        let { r1 = remainingCoreSize rest scrut } in
        if r1 < 0 then r1 else foldList r1 (L.map (\(CoreAlt _ b) -> b) alts);
      _ -> rest
    };

  maxCoreIdentity :: CoreExpr -> Int;
  maxCoreIdentity expr = let {
    maxName acc n = let { m = L.max acc (X.nameId n) } in seq m m;
    maxMaybe acc opt = case opt of { Nothing -> acc; Just n -> maxName acc n };
    maxPat acc pat = L.foldlStrict maxName acc (X.patternNames pat);
    go acc term =
      seq acc
        (case term of {
          CVar n -> maxName acc n;
          CLam ps body -> go (L.foldlStrict maxName acc ps) body;
          CApp fn args -> L.foldlStrict go (go acc fn) args;
          CLet n rhs body -> go (go (maxName acc n) rhs) body;
          CLetRec defs body ->
            let {
              a1 = L.foldlStrict (\m ((,) n rhs) -> go (maxName m n) rhs) acc defs
            } in go a1 body;
          CJoin _ j ps rhs body ->
            let {
              a1 = L.foldlStrict (\m ((,) _ p) -> maxName m p) (maxName acc j) ps
            } in go (go a1 rhs) body;
          CJoinRec _ defs body ->
            let {
              a1 = L.foldlStrict (\m ((,,) j ps rhs) ->
                go (L.foldlStrict (\k ((,) _ p) -> maxName k p) (maxName m j) ps) rhs) acc defs
            } in go a1 body;
          CJump j args -> L.foldlStrict go (maxName acc j) args;
          CCase scrut mb alts ->
            let {
              a1 = go (maxMaybe acc mb) scrut
            } in L.foldlStrict (\m (CoreAlt pat body) -> go (maxPat m pat) body) a1 alts;
          _ -> acc
        })
  } in go 0 expr;

  freeCore :: CoreExpr -> Set XName;
  freeCore expr = let {
    bindOne bound n = IS.insert (X.nameId n) bound;
    bindMany bound ns = L.foldlStrict bindOne bound ns;
    go bound acc term =
      seq acc
        (case term of {
          CVar n ->
            if IS.member (X.nameId n) bound then acc else IM.insert (X.nameId n) n acc;
          CLam ps body -> go (bindMany bound ps) acc body;
          CApp fn args -> L.foldlStrict (go bound) (go bound acc fn) args;
          CLet n rhs body -> go (bindOne bound n) (go bound acc rhs) body;
          CLetRec defs body ->
            let {
              inner = L.foldlStrict (\b ((,) n _) -> bindOne b n) bound defs;
              a1 = L.foldlStrict (\m ((,) _ rhs) -> go inner m rhs) acc defs
            } in go inner a1 body;
          CJoin _ j ps rhs body ->
            let {
              rhsBound = L.foldlStrict (\b ((,) _ p) -> bindOne b p) bound ps;
              a1 = go rhsBound acc rhs
            } in go (bindOne bound j) a1 body;
          CJoinRec _ defs body ->
            let {
              withJoins = L.foldlStrict (\b ((,,) j _ _) -> bindOne b j) bound defs;
              a1 = L.foldlStrict (\m ((,,) _ ps rhs) ->
                go (L.foldlStrict (\b ((,) _ p) -> bindOne b p) withJoins ps) m rhs) acc defs
            } in go withJoins a1 body;
          CJump j args ->
            let {
              a1 = if IS.member (X.nameId j) bound then acc else IM.insert (X.nameId j) j acc
            } in L.foldlStrict (go bound) a1 args;
          CCase scrut mb alts ->
            let {
              a1 = go bound acc scrut;
              baseBound = case mb of { Nothing -> bound; Just n -> bindOne bound n }
            } in L.foldlStrict (\m (CoreAlt pat body) ->
              go (bindMany baseBound (X.patternNames pat)) m body) a1 alts;
          _ -> acc
        })
  } in S.fromList X.compareName (IM.elems (go IS.empty IM.empty expr));

  freeCoreIds :: IntSet -> IntSet -> CoreExpr -> IntSet;
  freeCoreIds bound acc expr =
    seq acc
      (case expr of {
        CVar n ->
          if IS.member (X.nameId n) bound then acc else IS.insert (X.nameId n) acc;
        CLam ps body ->
          freeCoreIds (L.foldlStrict (\b p -> IS.insert (X.nameId p) b) bound ps) acc body;
        CApp fn args ->
          L.foldlStrict (freeCoreIds bound) (freeCoreIds bound acc fn) args;
        CLet n rhs body ->
          freeCoreIds (IS.insert (X.nameId n) bound) (freeCoreIds bound acc rhs) body;
        CLetRec defs body ->
          let {
            inner = L.foldlStrict (\b ((,) n _) -> IS.insert (X.nameId n) b) bound defs;
            a1 = L.foldlStrict (\m ((,) _ rhs) -> freeCoreIds inner m rhs) acc defs
          } in freeCoreIds inner a1 body;
        CJoin _ j ps rhs body ->
          let {
            rhsBound = L.foldlStrict (\b ((,) _ p) -> IS.insert (X.nameId p) b) bound ps;
            a1 = freeCoreIds rhsBound acc rhs
          } in freeCoreIds (IS.insert (X.nameId j) bound) a1 body;
        CJoinRec _ defs body ->
          let {
            withJoins = L.foldlStrict (\b ((,,) j _ _) -> IS.insert (X.nameId j) b) bound defs;
            a1 = L.foldlStrict (\m ((,,) _ ps rhs) ->
              freeCoreIds (L.foldlStrict (\b ((,) _ p) -> IS.insert (X.nameId p) b) withJoins ps) m rhs) acc defs
          } in freeCoreIds withJoins a1 body;
        CJump j args ->
          let {
            a1 = if IS.member (X.nameId j) bound then acc else IS.insert (X.nameId j) acc
          } in L.foldlStrict (freeCoreIds bound) a1 args;
        CCase scrut mb alts ->
          let {
            a1 = freeCoreIds bound acc scrut;
            baseBound = case mb of { Nothing -> bound; Just n -> IS.insert (X.nameId n) bound }
          } in L.foldlStrict (\m (CoreAlt pat body) ->
            freeCoreIds (L.foldlStrict (\b p -> IS.insert (X.nameId p) b) baseBound (X.patternNames pat)) m body) a1 alts;
        _ -> acc
      });

  -- PLDI-2017 CoreLint: verifies all 4 join-point invariants:
  -- 1. Saturation: every CJump j args matches j's declared parameter arity.
  -- 2. Strict tail position: CJump only appears in tail position of its enclosing
  --    CJoin/CJoinRec under matching JoinKind (never under CLam, let RHS, app, scrutinee, jump arg).
  -- 3. Non-escaping: no join point binder ever appears as a value CVar.
  -- 4. Representation & kind agreement: CJump arity/rep and JoinKind match binding.
  coreLint :: CoreExpr -> Either String ();
  coreLint = coreLintWithReps IM.empty;

  coreLintWithReps :: IntMap CoreRep -> CoreExpr -> Either String ();
  coreLintWithReps varReps = lintExprWithReps varReps IS.empty IM.empty JoinPure;

  lintAll :: forall a. (a -> Either String ()) -> [] a -> Either String ();
  lintAll f xs =
    case xs of {
      [] -> Right ();
      (:) x rest ->
        case f x of {
          Left err -> Left err;
          Right () -> lintAll f rest
        }
    };

  dropJoinIds :: [] XName -> IntSet -> IntMap ((,) JoinKind ([] CoreRep)) -> (,) IntSet (IntMap ((,) JoinKind ([] CoreRep)));
  dropJoinIds names allJ activeJ =
    L.foldlStrict
      (\((,) a act) n ->
        let { k = X.nameId n } in (,) (IS.delete k a) (IM.delete k act))
      ((,) allJ activeJ) names;

  bindParamReps :: [] ((,) CoreRep XName) -> IntMap CoreRep -> IntMap CoreRep;
  bindParamReps params varReps =
    L.foldlStrict
      (\m ((,) rep n) -> IM.insert (X.nameId n) rep m)
      varReps
      params;

  bindPtrReps :: [] XName -> IntMap CoreRep -> IntMap CoreRep;
  bindPtrReps names varReps =
    L.foldlStrict (\m n -> IM.insert (X.nameId n) RepPtr m) varReps names;

  checkJumpArgRep :: IntMap CoreRep -> CoreRep -> CoreExpr -> Either String ();
  checkJumpArgRep varReps expected arg =
    case expected of {
      RepPtr -> Right ();
      RepI64 ->
        case arg of {
          CLit (LitDouble _) -> Left "CoreLint: RepI64 jump argument cannot be LitDouble";
          CLit (LitString _) -> Left "CoreLint: RepI64 jump argument cannot be LitString";
          CLam _ _ -> Left "CoreLint: RepI64 jump argument cannot be CLam";
          CCon _ -> Left "CoreLint: RepI64 jump argument cannot be CCon";
          CVar n ->
            case IM.lookup (X.nameId n) varReps of {
              Just RepF64 -> Left ("CoreLint: RepF64 binder passed to RepI64 jump slot: " ++ showInt (X.nameId n));
              _ -> Right ()
            };
          _ -> Right ()
        };
      RepF64 ->
        case arg of {
          CLit (LitInt _) -> Left "CoreLint: RepF64 jump argument cannot be LitInt";
          CLit (LitBool _) -> Left "CoreLint: RepF64 jump argument cannot be LitBool";
          CLit (LitString _) -> Left "CoreLint: RepF64 jump argument cannot be LitString";
          CLam _ _ -> Left "CoreLint: RepF64 jump argument cannot be CLam";
          CCon _ -> Left "CoreLint: RepF64 jump argument cannot be CCon";
          CVar n ->
            case IM.lookup (X.nameId n) varReps of {
              Just RepI64 -> Left ("CoreLint: RepI64 binder passed to RepF64 jump slot: " ++ showInt (X.nameId n));
              _ -> Right ()
            };
          _ -> Right ()
        }
    };

  lintExpr :: IntSet -> IntMap ((,) JoinKind ([] CoreRep)) -> JoinKind -> CoreExpr -> Either String ();
  lintExpr = lintExprWithReps IM.empty;

  lintExprWithReps :: IntMap CoreRep -> IntSet -> IntMap ((,) JoinKind ([] CoreRep)) -> JoinKind -> CoreExpr -> Either String ();
  lintExprWithReps varReps allJ activeJ ctx expr =
    case expr of {
      CVar n ->
        if IS.member (X.nameId n) allJ
        then Left ("CoreLint: escaping join point " ++ showInt (X.nameId n))
        else Right ();
      CLit _ -> Right ();
      CPrim _ -> Right ();
      CCon _ -> Right ();
      CHole _ -> Right ();
      CLam params body ->
        case dropJoinIds params allJ IM.empty of {
          (,) allJ' _ -> lintExprWithReps (bindPtrReps params varReps) allJ' IM.empty JoinPure body
        };
      CJump j args ->
        case lintAll (lintExprWithReps varReps allJ IM.empty JoinPure) args of {
          Left err -> Left err;
          Right () ->
            case IM.lookup (X.nameId j) activeJ of {
              Nothing ->
                if IS.member (X.nameId j) allJ
                then Left ("CoreLint: non-tail jump to join point " ++ showInt (X.nameId j))
                else Left ("CoreLint: unbound join point " ++ showInt (X.nameId j));
              Just ((,) jKind reps) ->
                if L.not (eqJoinKind jKind ctx)
                then Left ("CoreLint: join kind mismatch at jump " ++ showInt (X.nameId j))
                else if L.length args /= L.length reps
                then Left ("CoreLint: unsaturated or oversaturated jump " ++ showInt (X.nameId j))
                else lintAll (\((,) rep a) -> checkJumpArgRep varReps rep a) (L.zip reps args)
            }
        };
      CLet n rhs body ->
        case lintExprWithReps varReps allJ IM.empty JoinPure rhs of {
          Left err -> Left err;
          Right () ->
            let { k = X.nameId n } in
            lintExprWithReps (IM.delete k varReps) (IS.delete k allJ) (IM.delete k activeJ) ctx body
        };
      CLetRec defs body ->
        let {
          names = L.map L.fst defs;
          varReps' = bindPtrReps names varReps
        } in
        case dropJoinIds names allJ activeJ of {
          (,) allJ' activeJ' ->
            case lintAll (\((,) _ rhs) -> lintExprWithReps varReps' allJ' IM.empty JoinPure rhs) defs of {
              Left err -> Left err;
              Right () -> lintExprWithReps varReps' allJ' activeJ' ctx body
            }
        };
      CJoin kind j params rhs body ->
        let {
          canEnter = eqJoinKind kind ctx;
          reps = L.map L.fst params;
          pNames = L.map L.snd params;
          jid = X.nameId j;
          allWithJ = IS.insert jid allJ;
          bodyActive = IM.insert jid ((,) kind reps) activeJ;
          rhsReps = bindParamReps params varReps
        } in
        if L.not canEnter
        then Left ("CoreLint: invalid join context for " ++ showInt jid)
        else case dropJoinIds pNames allJ activeJ of {
          (,) rhsAll rhsActive ->
            case lintExprWithReps rhsReps rhsAll rhsActive kind rhs of {
              Left err -> Left err;
              Right () -> lintExprWithReps varReps allWithJ bodyActive kind body
            }
        };
      CJoinRec kind defs body ->
        let {
          canEnter = eqJoinKind kind ctx;
          allWithJoins = L.foldlStrict (\s ((,,) j _ _) -> IS.insert (X.nameId j) s) allJ defs;
          activeWithJoins = L.foldlStrict
            (\m ((,,) j ps _) -> IM.insert (X.nameId j) ((,) kind (L.map L.fst ps)) m)
            activeJ defs;
          lintDef ((,,) _ ps rhs) =
            case dropJoinIds (L.map L.snd ps) allWithJoins activeWithJoins of {
              (,) rAll rAct -> lintExprWithReps (bindParamReps ps varReps) rAll rAct kind rhs
            }
        } in
        if L.not canEnter
        then Left "CoreLint: invalid joinrec context"
        else case lintAll lintDef defs of {
          Left err -> Left err;
          Right () -> lintExprWithReps varReps allWithJoins activeWithJoins kind body
        };
      CCase scrut mb alts ->
        case lintExprWithReps varReps allJ IM.empty JoinPure scrut of {
          Left err -> Left err;
          Right () ->
            let {
              baseDrops = case mb of { Nothing -> []; Just n -> (:) n [] };
              lintAlt (CoreAlt pat armBody) =
                let {
                  bound = L.append baseDrops (X.patternNames pat);
                  altReps = bindPtrReps bound varReps
                } in
                case dropJoinIds bound allJ activeJ of {
                  (,) aAll aAct -> lintExprWithReps altReps aAll aAct ctx armBody
                }
            } in lintAll lintAlt alts
        };
      CApp fn args ->
        case (,) fn args of {
          (,) (CPrim PIfThenElse) ((:) cond ((:) yes ((:) no []))) ->
            case lintExprWithReps varReps allJ IM.empty JoinPure cond of {
              Left err -> Left err;
              Right () ->
                case lintExprWithReps varReps allJ activeJ ctx yes of {
                  Left err -> Left err;
                  Right () -> lintExprWithReps varReps allJ activeJ ctx no
                }
            };
          (,) (CPrim PRunST) ((:) act []) ->
            lintExprWithReps varReps allJ IM.empty JoinST act;
          (,) (CPrim PSTBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
            if eqJoinKind ctx JoinST
            then case lintExprWithReps varReps allJ IM.empty JoinST act of {
              Left err -> Left err;
              Right () ->
                let { k = X.nameId x } in
                lintExprWithReps (IM.insert k RepPtr varReps) (IS.delete k allJ) (IM.delete k activeJ) JoinST next
            } else lintAll (lintExprWithReps varReps allJ IM.empty JoinPure) ((:) fn args);
          (,) (CPrim PIOBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
            case lintExprWithReps varReps allJ IM.empty JoinPure act of {
              Left err -> Left err;
              Right () ->
                let {
                  k = X.nameId x;
                  nextActive =
                    if eqJoinKind ctx JoinIO && isDirectIOAction act
                    then IM.delete k activeJ
                    else IM.empty
                } in lintExprWithReps (IM.insert k RepPtr varReps) (IS.delete k allJ) nextActive JoinIO next
            };
          _ -> lintAll (lintExprWithReps varReps allJ IM.empty JoinPure) ((:) fn args)
        }
    };

  -- Direct-executable IO actions supported inline inside JoinIO without re-entering mlf_run.
  isDirectIOPrimitive :: Primitive -> Int -> Bool;
  isDirectIOPrimitive p arity =
    case p of {
      PIOReturn -> arity == 1;
      PReadByteArray -> arity == 2;
      PWriteByteArray -> arity == 3;
      PLengthByteArray -> arity == 1;
      PReadIntArray -> arity == 2;
      PWriteIntArray -> arity == 3;
      PLengthIntArray -> arity == 1;
      PReadDoubleArray -> arity == 2;
      PWriteDoubleArray -> arity == 3;
      PLengthDoubleArray -> arity == 1;
      PNewByteArray -> arity == 2;
      PNewIntArray -> arity == 2;
      PNewDoubleArray -> arity == 2;
      PByteArrayFromString -> arity == 1;
      PPutBytes -> arity == 3;
      PGetByteLine -> arity == 0;
      PNewIntTable -> arity == 0;
      PReadIntTable -> arity == 2;
      PWriteIntTable -> arity == 3;
      _ -> False
    };

  isDirectIOAction :: CoreExpr -> Bool;
  isDirectIOAction expr =
    case expr of {
      CLet _ _ body -> isDirectIOAction body;
      CLetRec _ body -> isDirectIOAction body;
      CCase _ _ alts -> L.all (\(CoreAlt _ b) -> isDirectIOAction b) alts;
      CApp (CPrim PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
        isDirectIOAction y && isDirectIOAction n;
      CApp (CPrim PIOBind) ((:) act ((:) (CLam ((:) _ []) next) [])) ->
        isDirectIOAction act && isDirectIOAction next;
      CApp (CPrim p) args -> isDirectIOPrimitive p (L.length args);
      CPrim p -> isDirectIOPrimitive p 0;
      _ -> False
    };

  containsDirectIOBind :: CoreExpr -> Bool;
  containsDirectIOBind expr =
    case expr of {
      CApp (CPrim PIOBind) ((:) act ((:) (CLam ((:) _ []) next) [])) ->
        isDirectIOAction act || containsDirectIOBind next;
      CApp fn args -> containsDirectIOBind fn || L.any containsDirectIOBind args;
      CLam _ body -> containsDirectIOBind body;
      CLet _ rhs body -> containsDirectIOBind rhs || containsDirectIOBind body;
      CLetRec defs body -> L.any (\((,) _ rhs) -> containsDirectIOBind rhs) defs || containsDirectIOBind body;
      CJoin _ _ _ rhs body -> containsDirectIOBind rhs || containsDirectIOBind body;
      CJoinRec _ defs body -> L.any (\((,,) _ _ rhs) -> containsDirectIOBind rhs) defs || containsDirectIOBind body;
      CJump _ args -> L.any containsDirectIOBind args;
      CCase scrut _ alts -> containsDirectIOBind scrut || L.any (\(CoreAlt _ b) -> containsDirectIOBind b) alts;
      _ -> False
    };

  -- Check if all occurrences of targets in expr are saturated tail calls under ctx.
  -- Returns Nothing if any target escapes or is called non-tail/unsaturated;
  -- otherwise Just count of tail calls found.
  checkTailCalls :: JoinKind -> IntMap Int -> CoreExpr -> Maybe Int;
  checkTailCalls ctx targets expr = let {
    disjointFrom term =
      let { freeIds = freeCoreIds IS.empty IS.empty term } in
      IM.allWithKey (\k _ -> IS.notMember k freeIds) targets;
    dropIds names m = L.foldlStrict (\acc n -> IM.delete (X.nameId n) acc) m names;
    addCount a b =
      case (,) a b of {
        (,) (Just x) (Just y) -> let { s = x + y } in seq s (Just s);
        _ -> Nothing
      };
    go m term =
      if IM.null m then Just 0
      else case term of {
        CVar n -> if IM.member (X.nameId n) m then Nothing else Just 0;
        CLit _ -> Just 0;
        CPrim _ -> Just 0;
        CCon _ -> Just 0;
        CHole _ -> Just 0;
        CLam ps body ->
          let { m' = dropIds ps m } in
          if IM.null m' then Just 0
          else if IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty body)) m'
          then Just 0
          else Nothing;
        CLet n rhs body ->
          if IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty rhs)) m
          then go (IM.delete (X.nameId n) m) body
          else Nothing;
        CLetRec defs body ->
          let { m' = dropIds (L.map L.fst defs) m } in
          if L.all (\((,) _ rhs) -> IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty rhs)) m') defs
          then go m' body
          else Nothing;
        CJoin kind j ps rhs body ->
          if L.not (eqJoinKind kind ctx) then
            if disjointFrom term then Just 0 else Nothing
          else addCount (go (dropIds (L.map L.snd ps) m) rhs) (go (IM.delete (X.nameId j) m) body);
        CJoinRec kind defs body ->
          if L.not (eqJoinKind kind ctx) then
            if disjointFrom term then Just 0 else Nothing
          else let {
            mBase = dropIds (L.map (\((,,) j _ _) -> j) defs) m;
            step acc ((,,) _ ps rhs) = addCount acc (go (dropIds (L.map L.snd ps) mBase) rhs)
          } in L.foldlStrict step (go mBase body) defs;
        CJump _ args ->
          if L.all (\a -> IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty a)) m) args
          then Just 0
          else Nothing;
        CCase scrut mb alts ->
          if IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty scrut)) m
          then let {
            m1 = case mb of { Nothing -> m; Just n -> IM.delete (X.nameId n) m };
            step acc (CoreAlt pat b) = addCount acc (go (dropIds (X.patternNames pat) m1) b)
          } in L.foldlStrict step (Just 0) alts
          else Nothing;
        CApp fn args ->
          case (,) fn args of {
            (,) (CVar n) _ ->
              case IM.lookup (X.nameId n) m of {
                Just arity ->
                  if L.length args == arity &&
                     L.all (\a -> IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty a)) m) args
                  then Just 1
                  else Nothing;
                Nothing ->
                  if L.all (\a -> IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty a)) m) args
                  then Just 0
                  else Nothing
              };
            (,) (CPrim PIfThenElse) ((:) cond ((:) yes ((:) no []))) ->
              if IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty cond)) m
              then addCount (go m yes) (go m no)
              else Nothing;
            (,) (CPrim PSTBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
              if eqJoinKind ctx JoinST &&
                 IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty act)) m
              then go (IM.delete (X.nameId x) m) next
              else if disjointFrom term then Just 0 else Nothing;
            (,) (CPrim PIOBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
              if eqJoinKind ctx JoinIO &&
                 isDirectIOAction act &&
                 IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty act)) m
              then go (IM.delete (X.nameId x) m) next
              else if disjointFrom term then Just 0 else Nothing;
            _ ->
              if IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty term)) m
              then Just 0
              else Nothing
          }
      }
  } in go targets expr;

  -- Rewrite verified tail calls to targets into CJump.
  rewriteTailToJumps :: JoinKind -> IntSet -> CoreExpr -> CoreExpr;
  rewriteTailToJumps ctx targets expr =
    if IS.null targets then expr
    else let {
      dropIds names s = L.foldlStrict (\acc n -> IS.delete (X.nameId n) acc) s names;
      go s term =
        if IS.null s then term
        else case term of {
          CLet n rhs body -> CLet n rhs (go (IS.delete (X.nameId n) s) body);
          CLetRec defs body -> CLetRec defs (go (dropIds (L.map L.fst defs) s) body);
          CJoin kind j ps rhs body ->
            if eqJoinKind kind ctx
            then CJoin kind j ps (go (dropIds (L.map L.snd ps) s) rhs) (go (IS.delete (X.nameId j) s) body)
            else term;
          CJoinRec kind defs body ->
            if eqJoinKind kind ctx
            then let { sBase = dropIds (L.map (\((,,) j _ _) -> j) defs) s } in
              CJoinRec kind
                (L.map (\((,,) j ps rhs) -> (,,) j ps (go (dropIds (L.map L.snd ps) sBase) rhs)) defs)
                (go sBase body)
            else term;
          CCase scrut mb alts ->
            let { s1 = case mb of { Nothing -> s; Just n -> IS.delete (X.nameId n) s } } in
            CCase scrut mb
              (L.map (\(CoreAlt pat b) -> CoreAlt pat (go (dropIds (X.patternNames pat) s1) b)) alts);
          CApp fn args ->
            case (,) fn args of {
              (,) (CVar n) _ ->
                if IS.member (X.nameId n) s then CJump n args else term;
              (,) (CPrim PIfThenElse) ((:) cond ((:) yes ((:) no []))) ->
                CApp (CPrim PIfThenElse) ((:) cond ((:) (go s yes) ((:) (go s no) [])));
              (,) (CPrim PSTBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
                if eqJoinKind ctx JoinST
                then CApp (CPrim PSTBind) ((:) act ((:) (CLam ((:) x []) (go (IS.delete (X.nameId x) s) next)) []))
                else term;
              (,) (CPrim PIOBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
                if eqJoinKind ctx JoinIO && isDirectIOAction act
                then CApp (CPrim PIOBind) ((:) act ((:) (CLam ((:) x []) (go (IS.delete (X.nameId x) s) next)) []))
                else term;
              _ -> term
            };
          _ -> term
        }
    } in go targets expr;

  -- Check if a CLetRec group of self-tail-recursive functions has exactly ONE
  -- free occurrence in body, at a saturated call site (possibly non-tail or under
  -- PRunST / CLam) with no shadowed captures. If so, sink the CJoinRec directly to
  -- that single call site!
  data SinkResult = SinkNone | SinkOne JoinKind | SinkInvalid;

  mergeSink :: SinkResult -> SinkResult -> SinkResult;
  mergeSink a b =
    case (,) a b of {
      (,) SinkNone x -> x;
      (,) x SinkNone -> x;
      _ -> SinkInvalid
    };

  findUniqueCallSite :: IntSet -> IntMap Int -> IntSet -> JoinKind -> IntSet -> CoreExpr -> SinkResult;
  findUniqueCallSite defsFree tMap tSet curCtx shadowed expr = let {
    dropNames ns m = L.foldlStrict (\acc n -> IM.delete (X.nameId n) acc) m ns;
    addNames ns s = L.foldlStrict (\acc n -> IS.insert (X.nameId n) acc) s ns;
    go m ctx shad term =
      if IM.null m then SinkNone
      else case term of {
        CVar n -> if IM.member (X.nameId n) m then SinkInvalid else SinkNone;
        CLit _ -> SinkNone;
        CPrim _ -> SinkNone;
        CCon _ -> SinkNone;
        CHole _ -> SinkNone;
        CLam ps body ->
          go (dropNames ps m) JoinPure (addNames ps shad) body;
        CLet n rhs body ->
          mergeSink (go m JoinPure shad rhs) (go (IM.delete (X.nameId n) m) ctx (IS.insert (X.nameId n) shad) body);
        CLetRec ds body ->
          let {
            ns = L.map L.fst ds;
            m' = dropNames ns m;
            shad' = addNames ns shad;
            rRes = L.foldlStrict (\acc ((,) _ r) -> mergeSink acc (go m' JoinPure shad' r)) SinkNone ds
          } in mergeSink rRes (go m' ctx shad' body);
        CJoin k j ps rhs body ->
          let { pNames = L.map L.snd ps } in
          mergeSink
            (go (dropNames pNames m) k (addNames pNames shad) rhs)
            (go (IM.delete (X.nameId j) m) ctx (IS.insert (X.nameId j) shad) body);
        CJoinRec k ds body ->
          let {
            jNames = L.map (\((,,) j _ _) -> j) ds;
            mBase = dropNames jNames m;
            shadBase = addNames jNames shad;
            rRes = L.foldlStrict (\acc ((,,) _ ps r) ->
              let { pNames = L.map L.snd ps } in
              mergeSink acc (go (dropNames pNames mBase) k (addNames pNames shadBase) r)) SinkNone ds
          } in mergeSink rRes (go mBase ctx shadBase body);
        CJump _ args ->
          L.foldlStrict (\acc a -> mergeSink acc (go m JoinPure shad a)) SinkNone args;
        CCase scrut mb alts ->
          let {
            sRes = go m JoinPure shad scrut;
            m1 = case mb of { Nothing -> m; Just n -> IM.delete (X.nameId n) m };
            shad1 = case mb of { Nothing -> shad; Just n -> IS.insert (X.nameId n) shad };
            step acc (CoreAlt pat b) =
              let { pns = X.patternNames pat } in
              mergeSink acc (go (dropNames pns m1) ctx (addNames pns shad1) b)
          } in L.foldlStrict step sRes alts;
        CApp fn args ->
          case (,) fn args of {
            (,) (CVar n) _ ->
              case IM.lookup (X.nameId n) m of {
                Just arity ->
                  if L.length args == arity
                    && L.all (\a -> IS.null (IS.intersection tSet (freeCoreIds IS.empty IS.empty a))) args
                    && IS.null (IS.intersection defsFree shad)
                  then SinkOne ctx
                  else SinkInvalid;
                Nothing ->
                  L.foldlStrict (\acc a -> mergeSink acc (go m JoinPure shad a)) SinkNone args
              };
            (,) (CPrim PRunST) ((:) act []) ->
              go m JoinST shad act;
            (,) (CPrim PIfThenElse) ((:) cond ((:) y ((:) n []))) ->
              mergeSink (go m JoinPure shad cond)
                (mergeSink (go m ctx shad y) (go m ctx shad n));
            (,) (CPrim PSTBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
              let { stCtx = if eqJoinKind ctx JoinST then JoinST else JoinPure } in
              mergeSink (go m stCtx shad act)
                (go (IM.delete (X.nameId x) m) stCtx (IS.insert (X.nameId x) shad) next);
            (,) (CPrim PIOBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
              mergeSink (go m JoinPure shad act)
                (go (IM.delete (X.nameId x) m) JoinIO (IS.insert (X.nameId x) shad) next);
            _ ->
              L.foldlStrict (\acc a -> mergeSink acc (go m JoinPure shad a)) (go m JoinPure shad fn) args
          }
      }
  } in go tMap curCtx shadowed expr;

  replaceUniqueCallSite :: IntSet -> (XName -> [] CoreExpr -> CoreExpr) -> CoreExpr -> CoreExpr;
  replaceUniqueCallSite tSet mkJoin expr = let {
    dropNames ns s = L.foldlStrict (\acc n -> IS.delete (X.nameId n) acc) s ns;
    go s term =
      if IS.null s then term
      else case term of {
        CLam ps body -> CLam ps (go (dropNames ps s) body);
        CLet n rhs body -> CLet n (go s rhs) (go (IS.delete (X.nameId n) s) body);
        CLetRec ds body ->
          let { s' = dropNames (L.map L.fst ds) s } in
          CLetRec (L.map (\((,) n r) -> (,) n (go s' r)) ds) (go s' body);
        CJoin k j ps rhs body ->
          CJoin k j ps (go (dropNames (L.map L.snd ps) s) rhs) (go (IS.delete (X.nameId j) s) body);
        CJoinRec k ds body ->
          let { sBase = dropNames (L.map (\((,,) j _ _) -> j) ds) s } in
          CJoinRec k (L.map (\((,,) j ps r) -> (,,) j ps (go (dropNames (L.map L.snd ps) sBase) r)) ds) (go sBase body);
        CJump j args -> CJump j (L.map (go s) args);
        CCase scrut mb alts ->
          let { s1 = case mb of { Nothing -> s; Just n -> IS.delete (X.nameId n) s } } in
          CCase (go s scrut) mb
            (L.map (\(CoreAlt pat b) -> CoreAlt pat (go (dropNames (X.patternNames pat) s1) b)) alts);
        CApp (CVar n) args ->
          if IS.member (X.nameId n) s
          then mkJoin n args
          else CApp (CVar n) (L.map (go s) args);
        CApp fn args -> CApp (go s fn) (L.map (go s) args);
        _ -> term
      }
  } in go tSet expr;

  -- Contification: lift non-escaping tail-called local CLet/CLetRec into CJoin/CJoinRec.
  -- Also sinks single-call-site self-tail-recursive CLetRec groups into their unique call site.
  -- protected holds Native.hs kernel identities that must remain top-level workers in M1.
  contifyCore :: Bool -> JoinKind -> IntSet -> CoreExpr -> CoreExpr;
  contifyCore insideFn ctx protected expr = let {
    visit = contifyCore insideFn ctx protected;
    visitNonTail = contifyCore True JoinPure protected
  } in case expr of {
    CLam ps body -> CLam ps (contifyCore True JoinPure protected body);
      CLet n rhs body ->
        let {
          body' = visit body
        } in
        if insideFn && L.not (IS.member (X.nameId n) protected)
        then case rhs of {
          CLam ps@((:) _ _) lamBody ->
            let {
              tMap = IM.singleton (X.nameId n) (L.length ps);
              tSet = IS.singleton (X.nameId n)
            } in case checkTailCalls ctx tMap body' of {
              Just count ->
                if count == 0 then body'
                else CJoin ctx n (L.map (\p -> (,) RepPtr p) ps)
                  (contifyCore True ctx protected lamBody)
                  (rewriteTailToJumps ctx tSet body');
              Nothing ->
                case body' of {
                  CLam outerPs outerBody ->
                    let {
                      outerSet = IS.fromList (L.map X.nameId outerPs);
                      rhsFree = freeCoreIds IS.empty IS.empty rhs
                    } in if IS.null (IS.intersection outerSet rhsFree) && IS.notMember (X.nameId n) outerSet
                    then CLam outerPs (contifyCore True JoinPure protected (CLet n rhs outerBody))
                    else CLet n (visitNonTail rhs) body';
                  _ -> CLet n (visitNonTail rhs) body'
                }
            };
          _ -> CLet n (visitNonTail rhs) body'
        } else CLet n (visitNonTail rhs) body';
      CLetRec defs body ->
        let {
          body' = visit body;
          isNonEmptyLam rhs =
            case rhs of {
              CLam ((:) _ _) _ -> True;
              _ -> False
            };
          allLams = L.not (L.null defs) && L.null (L.drop 16 defs) &&
            L.all (\((,) n rhs) -> L.not (IS.member (X.nameId n) protected) && isNonEmptyLam rhs) defs;
          tryContify targetCtx =
            let {
              pairs = L.map (\((,) n rhs) ->
                case rhs of {
                  CLam ps b -> (,,) n ps (contifyCore True targetCtx protected b);
                  _ -> (,,) n [] rhs
                }) defs;
              tMap = IM.fromList (L.map (\((,,) n ps _) -> (,) (X.nameId n) (L.length ps)) pairs);
              tSet = IS.fromList (L.map (\((,,) n _ _) -> X.nameId n) pairs);
              bodyOk = checkTailCalls targetCtx tMap body';
              defsOk = L.all (\((,,) _ _ b) -> L.isJust (checkTailCalls targetCtx tMap b)) pairs
            } in case bodyOk of {
              Just count ->
                if count > 0 && defsOk
                then Just (CJoinRec targetCtx
                  (L.map (\((,,) n ps b) ->
                    (,,) n (L.map (\p -> (,) RepPtr p) ps) (rewriteTailToJumps targetCtx tSet b)) pairs)
                  (rewriteTailToJumps targetCtx tSet body'))
                else Nothing;
              Nothing -> Nothing
            };
          trySink () =
            let {
              tMap = IM.fromList (L.map (\((,) n rhs) ->
                case rhs of { CLam ps _ -> (,) (X.nameId n) (L.length ps); _ -> (,) (X.nameId n) 0 }) defs);
              tSet = IS.fromList (L.map (\((,) n _) -> X.nameId n) defs);
              defsFree = IS.difference
                (L.foldlStrict (\acc ((,) _ rhs) -> IS.union acc (freeCoreIds IS.empty IS.empty rhs)) IS.empty defs)
                tSet
            } in case findUniqueCallSite defsFree tMap tSet ctx IS.empty body' of {
              SinkOne siteCtx ->
                let {
                  tryAt targetCtx =
                    let {
                      pairs = L.map (\((,) n rhs) ->
                        case rhs of {
                          CLam ps b -> (,,) n ps (contifyCore True targetCtx protected b);
                          _ -> (,,) n [] rhs
                        }) defs;
                      defsOk = L.all (\((,,) _ _ b) -> L.isJust (checkTailCalls targetCtx tMap b)) pairs
                    } in if defsOk then
                      let {
                        jDefs = L.map (\((,,) n ps b) ->
                          (,,) n (L.map (\p -> (,) RepPtr p) ps) (rewriteTailToJumps targetCtx tSet b)) pairs
                      } in Just (replaceUniqueCallSite tSet (\callee callArgs -> CJoinRec targetCtx jDefs (CJump callee callArgs)) body')
                    else Nothing
                } in tryAt siteCtx;
              _ -> Nothing
            };
          tryPushUnderLam () =
            case body' of {
              CLam outerPs outerBody ->
                let {
                  outerSet = IS.fromList (L.map X.nameId outerPs);
                  tSet = IS.fromList (L.map (\((,) n _) -> X.nameId n) defs);
                  defsFree = IS.difference
                    (L.foldlStrict (\acc ((,) _ rhs) -> IS.union acc (freeCoreIds IS.empty IS.empty rhs)) IS.empty defs)
                    tSet
                } in if IS.null (IS.intersection outerSet defsFree) && IS.null (IS.intersection outerSet tSet)
                then Just (CLam outerPs (contifyCore True JoinPure protected (CLetRec defs outerBody)))
                else Nothing;
              _ -> Nothing
            };
          fallback () =
            CLetRec (L.map (\((,) n rhs) -> (,) n (visitNonTail rhs)) defs) body';
          trySinkOrPush () =
            case trySink () of {
              Just sunk -> sunk;
              Nothing ->
                case tryPushUnderLam () of {
                  Just pushed -> pushed;
                  Nothing -> fallback ()
                }
            }
        } in
        if insideFn && allLams then
          case tryContify ctx of {
            Just joined -> joined;
            Nothing -> trySinkOrPush ()
          }
        else fallback ();
    CJoin kind j ps rhs body ->
      let { innerCtx = kind } in
      CJoin kind j ps (contifyCore True innerCtx protected rhs) (contifyCore True innerCtx protected body);
    CJoinRec kind defs body ->
      let { innerCtx = kind } in
      CJoinRec kind
        (L.map (\((,,) j ps rhs) -> (,,) j ps (contifyCore True innerCtx protected rhs)) defs)
        (contifyCore True innerCtx protected body);
    CJump j args -> CJump j (L.map visitNonTail args);
    CCase scrut mb alts ->
      CCase (visitNonTail scrut) mb
        (L.map (\(CoreAlt pat b) -> CoreAlt pat (visit b)) alts);
    CApp fn args ->
      case (,) fn args of {
        (,) (CPrim PIfThenElse) ((:) cond ((:) yes ((:) no []))) ->
          CApp (CPrim PIfThenElse) ((:) (visitNonTail cond) ((:) (visit yes) ((:) (visit no) [])));
        (,) (CPrim PRunST) ((:) act []) ->
          CApp (CPrim PRunST) ((:) (contifyCore True JoinST protected act) []);
        (,) (CPrim PSTBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
          if eqJoinKind ctx JoinST
          then CApp (CPrim PSTBind)
            ((:) (contifyCore True JoinST protected act)
              ((:) (CLam ((:) x []) (contifyCore True JoinST protected next)) []))
          else CApp fn (L.map visitNonTail args);
        (,) (CPrim PIOBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
          let {
            wasDirect = eqJoinKind ctx JoinIO && isDirectIOAction act;
            act0 = contifyCore True JoinPure protected act;
            act' = if wasDirect && L.not (isDirectIOAction act0) then act else act0;
            next' = contifyCore True JoinIO protected next
          } in CApp (CPrim PIOBind) ((:) act' ((:) (CLam ((:) x []) next') []));
        _ ->
          let {
            rebuilt = mkAppCore (visitNonTail fn) (L.map visitNonTail args)
          } in case rebuilt of {
            CApp (CPrim PRunST) ((:) act' []) ->
              CApp (CPrim PRunST) ((:) (contifyCore True JoinST protected (eraseJoinsCore act')) []);
            CApp (CPrim PSTBind) ((:) act' ((:) (CLam ((:) x []) next') [])) ->
              if eqJoinKind ctx JoinST
              then CApp (CPrim PSTBind)
                ((:) (contifyCore True JoinST protected (eraseJoinsCore act'))
                  ((:) (CLam ((:) x []) (contifyCore True JoinST protected (eraseJoinsCore next'))) []))
              else rebuilt;
            CApp (CPrim PIOBind) ((:) act' ((:) (CLam ((:) x []) next') [])) ->
              CApp (CPrim PIOBind)
                ((:) act'
                  ((:) (CLam ((:) x []) (contifyCore True JoinIO protected (eraseJoinsCore next'))) []));
            CApp (CPrim PIfThenElse) ((:) cond' ((:) yes' ((:) no' []))) ->
              if eqJoinKind ctx JoinPure then rebuilt
              else CApp (CPrim PIfThenElse)
                ((:) cond'
                  ((:) (contifyCore True ctx protected (eraseJoinsCore yes'))
                    ((:) (contifyCore True ctx protected (eraseJoinsCore no')) [])));
            _ -> rebuilt
          }
      };
    _ -> expr
  };

  -- Alpha-equivalence check for CoreExpr (used by shareFallthroughCore).
  -- Compares double literals by IEEE bit pattern so -0.0 and +0.0 stay distinct.
  alphaEqCore :: CoreExpr -> CoreExpr -> Bool;
  alphaEqCore left right = let {
    go depth envL envR a b =
      case (,) a b of {
        (,) (CVar x) (CVar y) ->
          case (,) (IM.lookup (X.nameId x) envL) (IM.lookup (X.nameId y) envR) of {
            (,) (Just i) (Just j) -> i == j;
            (,) Nothing Nothing -> X.equalName x y;
            _ -> False
          };
        (,) (CLit (LitInt x)) (CLit (LitInt y)) -> x == y;
        (,) (CLit (LitBool x)) (CLit (LitBool y)) -> x == y;
        (,) (CLit (LitString x)) (CLit (LitString y)) -> eqString x y;
        (,) (CLit (LitDouble x)) (CLit (LitDouble y)) -> doubleToBits x == doubleToBits y;
        (,) (CPrim p) (CPrim q) -> P.primitiveCode p == P.primitiveCode q;
        (,) (CCon c) (CCon d) -> eqString c d;
        (,) (CHole x) (CHole y) -> x == y;
        (,) (CApp f1 as1) (CApp f2 as2) ->
          L.length as1 == L.length as2 && go depth envL envR f1 f2 &&
          L.all (\((,) x y) -> go depth envL envR x y) (L.zip as1 as2);
        (,) (CLam ps1 b1) (CLam ps2 b2) ->
          if L.length ps1 /= L.length ps2 then False
          else bindPair depth envL envR ps1 ps2 (\d eL eR -> go d eL eR b1 b2);
        (,) (CLet x1 r1 b1) (CLet x2 r2 b2) ->
          go depth envL envR r1 r2 &&
          go (depth + 1) (IM.insert (X.nameId x1) depth envL) (IM.insert (X.nameId x2) depth envR) b1 b2;
        (,) (CJump j1 as1) (CJump j2 as2) ->
          L.length as1 == L.length as2 &&
          (case (,) (IM.lookup (X.nameId j1) envL) (IM.lookup (X.nameId j2) envR) of {
            (,) (Just i) (Just j) -> i == j;
            (,) Nothing Nothing -> X.equalName j1 j2;
            _ -> False
          }) &&
          L.all (\((,) x y) -> go depth envL envR x y) (L.zip as1 as2);
        (,) (CCase s1 mb1 as1) (CCase s2 mb2 as2) ->
          L.length as1 == L.length as2 && go depth envL envR s1 s2 &&
          case (,) mb1 mb2 of {
            (,) Nothing Nothing ->
              L.all (\((,) x y) -> goAlt depth envL envR x y) (L.zip as1 as2);
            (,) (Just n1) (Just n2) ->
              let {
                d1 = depth + 1;
                eL1 = IM.insert (X.nameId n1) depth envL;
                eR1 = IM.insert (X.nameId n2) depth envR
              } in L.all (\((,) x y) -> goAlt d1 eL1 eR1 x y) (L.zip as1 as2);
            _ -> False
          };
        _ -> False
      };
    bindPair depth envL envR xs ys k =
      case (,) xs ys of {
        (,) [] [] -> k depth envL envR;
        (,) ((:) x xr) ((:) y yr) ->
          bindPair (depth + 1) (IM.insert (X.nameId x) depth envL) (IM.insert (X.nameId y) depth envR) xr yr k;
        _ -> False
      };
    bindOpt depth envL envR mx my k =
      case (,) mx my of {
        (,) Nothing Nothing -> k depth envL envR;
        (,) (Just x) (Just y) ->
          k (depth + 1) (IM.insert (X.nameId x) depth envL) (IM.insert (X.nameId y) depth envR);
        _ -> False
      };
    bindOpts depth envL envR xs ys k =
      case (,) xs ys of {
        (,) [] [] -> k depth envL envR;
        (,) ((:) x xr) ((:) y yr) ->
          bindOpt depth envL envR x y (\d eL eR -> bindOpts d eL eR xr yr k);
        _ -> False
      };
    goAlt depth envL envR (CoreAlt p1 b1) (CoreAlt p2 b2) =
      case (,) p1 p2 of {
        (,) (XConstructorPattern c1 fs1) (XConstructorPattern c2 fs2) ->
          eqString c1 c2 && L.length fs1 == L.length fs2 &&
          bindOpts depth envL envR fs1 fs2 (\d eL eR -> go d eL eR b1 b2);
        (,) (XDefaultPattern m1) (XDefaultPattern m2) ->
          bindOpt depth envL envR m1 m2 (\d eL eR -> go d eL eR b1 b2);
        _ -> False
      }
  } in go 0 IM.empty IM.empty left right;

  -- Freshen bound identities in a CoreExpr to preserve unique binders when cloning small arms.
  freshenCore :: Int -> IntMap XName -> CoreExpr -> (,) Int CoreExpr;
  freshenCore seed ren expr = let {
    lookupN r n = IM.findWithDefault n (X.nameId n) r;
    bindN s r n =
      let { n' = XName s (X.nameHint n); s1 = L.advanceIdentity s 1 } in
      seq s1 ((,,) s1 (IM.insert (X.nameId n) n' r) n');
    bindMany s r ns =
      case ns of {
        [] -> (,,) s r [];
        (:) n rest ->
          case bindN s r n of {
            (,,) s1 r1 n' ->
              case bindMany s1 r1 rest of {
                (,,) s2 r2 rest' -> (,,) s2 r2 ((:) n' rest')
              }
          }
      };
    bindMaybe s r opt =
      case opt of {
        Nothing -> (,,) s r Nothing;
        Just n ->
          case bindN s r n of {
            (,,) s1 r1 n' -> (,,) s1 r1 (Just n')
          }
      };
    bindMaybes s r opts =
      case opts of {
        [] -> (,,) s r [];
        (:) opt rest ->
          case bindMaybe s r opt of {
            (,,) s1 r1 opt' ->
              case bindMaybes s1 r1 rest of {
                (,,) s2 r2 rest' -> (,,) s2 r2 ((:) opt' rest')
              }
          }
      };
    goList s r xs =
      case xs of {
        [] -> (,) s [];
        (:) x rest ->
          case freshenCore s r x of {
            (,) s1 x' ->
              case goList s1 r rest of {
                (,) s2 rest' -> (,) s2 ((:) x' rest')
              }
          }
      }
  } in case expr of {
    CVar n -> (,) seed (CVar (lookupN ren n));
    CLit _ -> (,) seed expr;
    CPrim _ -> (,) seed expr;
    CCon _ -> (,) seed expr;
    CHole _ -> (,) seed expr;
    CLam ps body ->
      case bindMany seed ren ps of {
        (,,) s1 r1 ps' ->
          case freshenCore s1 r1 body of {
            (,) s2 b' -> (,) s2 (CLam ps' b')
          }
      };
    CApp fn args ->
      case freshenCore seed ren fn of {
        (,) s1 fn' ->
          case goList s1 ren args of {
            (,) s2 args' -> (,) s2 (CApp fn' args')
          }
      };
    CLet n rhs body ->
      case freshenCore seed ren rhs of {
        (,) s1 rhs' ->
          case bindN s1 ren n of {
            (,,) s2 r1 n' ->
              case freshenCore s2 r1 body of {
                (,) s3 body' -> (,) s3 (CLet n' rhs' body')
              }
          }
      };
    CLetRec defs body ->
      case bindMany seed ren (L.map L.fst defs) of {
        (,,) s1 r1 names' ->
          case goList s1 r1 (L.map L.snd defs) of {
            (,) s2 rhss' ->
              case freshenCore s2 r1 body of {
                (,) s3 body' -> (,) s3 (CLetRec (L.zip names' rhss') body')
              }
          }
      };
    CJoin kind j ps rhs body ->
      case bindMany seed ren (L.map L.snd ps) of {
        (,,) s1 rRhs ps' ->
          case freshenCore s1 rRhs rhs of {
            (,) s2 rhs' ->
              case bindN s2 ren j of {
                (,,) s3 rBody j' ->
                  case freshenCore s3 rBody body of {
                    (,) s4 body' -> (,) s4 (CJoin kind j' (L.zip (L.map L.fst ps) ps') rhs' body')
                  }
              }
          }
      };
    CJoinRec kind defs body ->
      case bindMany seed ren (L.map (\((,,) j _ _) -> j) defs) of {
        (,,) s1 rAll js' ->
          let {
            goDefs s ds =
              case ds of {
                [] -> (,) s [];
                (:) ((,,) j' ps rhs) rest ->
                  case bindMany s rAll (L.map L.snd ps) of {
                    (,,) s2 rRhs ps' ->
                      case freshenCore s2 rRhs rhs of {
                        (,) s3 rhs' ->
                          case goDefs s3 rest of {
                            (,) s4 rest' -> (,) s4 ((:) ((,,) j' (L.zip (L.map L.fst ps) ps') rhs') rest')
                          }
                      }
                  }
              }
          } in case goDefs s1 (L.zipWith (\j' ((,,) _ ps rhs) -> (,,) j' ps rhs) js' defs) of {
            (,) s2 defs' ->
              case freshenCore s2 rAll body of {
                (,) s3 body' -> (,) s3 (CJoinRec kind defs' body')
              }
          }
      };
    CJump j args ->
      case goList seed ren args of {
        (,) s1 args' -> (,) s1 (CJump (lookupN ren j) args')
      };
    CCase scrut mb alts ->
      case freshenCore seed ren scrut of {
        (,) s1 scrut' ->
          case bindMaybe s1 ren mb of {
            (,,) s2 r1 mb' ->
              let {
                goAlts s as =
                  case as of {
                    [] -> (,) s [];
                    (:) (CoreAlt pat b) rest ->
                      case pat of {
                        XConstructorPattern c fs ->
                          case bindMaybes s r1 fs of {
                            (,,) s3 r2 fs' ->
                              case freshenCore s3 r2 b of {
                                (,) s4 b' ->
                                  case goAlts s4 rest of {
                                    (,) s5 rest' -> (,) s5 ((:) (CoreAlt (XConstructorPattern c fs') b') rest')
                                  }
                              }
                          };
                        XDefaultPattern opt ->
                          case bindMaybe s r1 opt of {
                            (,,) s3 r2 opt' ->
                              case freshenCore s3 r2 b of {
                                (,) s4 b' ->
                                  case goAlts s4 rest of {
                                    (,) s5 rest' -> (,) s5 ((:) (CoreAlt (XDefaultPattern opt') b') rest')
                                  }
                              }
                          }
                      }
                  }
              } in case goAlts s2 alts of {
                (,) s3 alts' -> (,) s3 (CCase scrut' mb' alts')
              }
          }
      }
  };

  -- Known constructor selection on CoreAlt list.
  selectKnownCore :: CoreExpr -> Maybe XName -> [] CoreAlt -> Maybe CoreExpr;
  selectKnownCore scrut mb alts = let {
    bindOpt opt val body =
      case opt of { Nothing -> body; Just n -> CLet n val body };
    wrapMb body = bindOpt mb scrut body;
    matchCtor ctor args branches =
      case branches of {
        [] -> Nothing;
        (:) (CoreAlt pat body) rest ->
          case pat of {
            XConstructorPattern c fields ->
              if eqString c ctor && L.length fields == L.length args
              then Just (wrapMb (L.foldr (\((,) opt val) acc -> bindOpt opt val acc) body (L.zip fields args)))
              else matchCtor ctor args rest;
            XDefaultPattern opt ->
              Just (wrapMb (bindOpt opt scrut body))
          }
      }
  } in case scrut of {
    CCon c -> matchCtor c [] alts;
    CApp (CCon c) args -> matchCtor c args alts;
    _ -> Nothing
  };

  -- Count jump occurrences to a specific join id inside a CoreExpr.
  countJumps :: Int -> CoreExpr -> Int;
  countJumps jid expr =
    case expr of {
      CJump j _ -> if X.nameId j == jid then 1 else 0;
      CLet n _ body -> if X.nameId n == jid then 0 else countJumps jid body;
      CLetRec defs body ->
        if L.any (\((,) n _) -> X.nameId n == jid) defs then 0 else countJumps jid body;
      CJoin _ j ps rhs body ->
        let {
          inRhs = if L.any (\((,) _ p) -> X.nameId p == jid) ps then 0 else countJumps jid rhs;
          inBody = if X.nameId j == jid then 0 else countJumps jid body
        } in inRhs + inBody;
      CJoinRec _ defs body ->
        if L.any (\((,,) j _ _) -> X.nameId j == jid) defs then 0
        else L.foldlStrict (\acc ((,,) _ ps rhs) ->
          acc + (if L.any (\((,) _ p) -> X.nameId p == jid) ps then 0 else countJumps jid rhs))
          (countJumps jid body) defs;
      CCase _ mb alts ->
        let {
          shadowed =
            case mb of {
              Just n -> X.nameId n == jid;
              Nothing -> False
            }
        } in
        if shadowed then 0
        else L.foldlStrict (\acc (CoreAlt pat b) ->
          acc + (if L.any (\n -> X.nameId n == jid) (X.patternNames pat) then 0 else countJumps jid b)) 0 alts;
      CApp (CPrim PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
        countJumps jid y + countJumps jid n;
      CApp (CPrim PSTBind) ((:) _ ((:) (CLam ((:) x []) next) [])) ->
        if X.nameId x == jid then 0 else countJumps jid next;
      CApp (CPrim PIOBind) ((:) _ ((:) (CLam ((:) x []) next) [])) ->
        if X.nameId x == jid then 0 else countJumps jid next;
      _ -> 0
    };

  -- Inline a single-use 0-arg or 1-arg JoinPure at its sole CJump site.
  inlineSingleJoin :: Int -> [] XName -> CoreExpr -> CoreExpr -> CoreExpr;
  inlineSingleJoin jid params rhs expr = let {
    go term =
      case term of {
        CJump j args ->
          if X.nameId j == jid && L.length args == L.length params
          then L.foldr (\((,) p a) acc -> CLet p a acc) rhs (L.zip params args)
          else term;
        CLet n r b -> if X.nameId n == jid then term else CLet n r (go b);
        CLetRec ds b -> if L.any (\((,) n _) -> X.nameId n == jid) ds then term else CLetRec ds (go b);
        CJoin k j ps r b ->
          CJoin k j ps
            (if L.any (\((,) _ p) -> X.nameId p == jid) ps then r else go r)
            (if X.nameId j == jid then b else go b);
        CJoinRec k ds b ->
          if L.any (\((,,) j _ _) -> X.nameId j == jid) ds then term
          else CJoinRec k
            (L.map (\((,,) j ps r) ->
              (,,) j ps (if L.any (\((,) _ p) -> X.nameId p == jid) ps then r else go r)) ds)
            (go b);
        CCase s mb alts ->
          let {
            shadowed =
              case mb of {
                Just n -> X.nameId n == jid;
                Nothing -> False
              }
          } in
          if shadowed then term
          else CCase s mb (L.map (\(CoreAlt pat b) ->
            CoreAlt pat (if L.any (\n -> X.nameId n == jid) (X.patternNames pat) then b else go b)) alts);
        CApp (CPrim PIfThenElse) ((:) c ((:) y ((:) n []))) ->
          CApp (CPrim PIfThenElse) ((:) c ((:) (go y) ((:) (go n) [])));
        _ -> term
      }
  } in go expr;

  -- True PLDI-2017 zero-duplication case-of-case:
  -- Each non-trivial outer arm (> 12 AST nodes, with mb == Nothing) is bound ONCE as a
  -- CJoin point; matching known-constructor leaves in the scrutinee emit O(1) CJump calls,
  -- and the fallback CCase arm also jumps to that same CJoin point so no arm is ever copied.
  data CaseArmTarget
    = ArmInline CoreAlt
    | ArmJoin XName XPattern ([] XName) CoreExpr
    | ArmFallback CoreAlt;

  prepareArmTargets :: Int -> Maybe XName -> [] CoreAlt -> (,) Int ([] CaseArmTarget);
  prepareArmTargets seed mb alts =
    case alts of {
      [] -> (,) seed [];
      (:) alt@(CoreAlt pat body) rest ->
        if remainingCoreSize 12 body >= 0 then
          case prepareArmTargets seed mb rest of {
            (,) s1 rest' -> (,) s1 ((:) (ArmInline alt) rest')
          }
        else case mb of {
          Nothing ->
            let {
              jName = XName seed "join.arm";
              s1 = L.advanceIdentity seed 1;
              params = X.patternNames pat
            } in case prepareArmTargets s1 mb rest of {
              (,) s2 rest' -> (,) s2 ((:) (ArmJoin jName pat params body) rest')
            };
          Just _ ->
            case prepareArmTargets seed mb rest of {
              (,) s1 rest' -> (,) s1 ((:) (ArmFallback alt) rest')
            }
        }
    };

  fallbackAltsFromTargets :: Int -> [] CaseArmTarget -> (,) Int ([] CoreAlt);
  fallbackAltsFromTargets seed targets =
    case targets of {
      [] -> (,) seed [];
      (:) t rest ->
        case t of {
          ArmInline alt ->
            case fallbackAltsFromTargets seed rest of {
              (,) s1 rest' -> (,) s1 ((:) alt rest')
            };
          ArmFallback alt ->
            case fallbackAltsFromTargets seed rest of {
              (,) s1 rest' -> (,) s1 ((:) alt rest')
            };
          ArmJoin jName pat _ _ ->
            let {
              freshPat s p =
                case p of {
                  XConstructorPattern c fields ->
                    let {
                      goFields cur fs =
                        case fs of {
                          [] -> (,,) cur [] [];
                          (:) opt tl ->
                            case opt of {
                              Nothing ->
                                case goFields cur tl of {
                                  (,,) s1 fs' ps' -> (,,) s1 ((:) Nothing fs') ps'
                                };
                              Just (XName _ hint) ->
                                let { fn = XName cur hint; s1 = L.advanceIdentity cur 1 } in
                                case goFields s1 tl of {
                                  (,,) s2 fs' ps' -> (,,) s2 ((:) (Just fn) fs') ((:) fn ps')
                                }
                            }
                        }
                    } in case goFields s fields of {
                      (,,) s1 fs' ps' -> (,,) s1 (XConstructorPattern c fs') ps'
                    };
                  XDefaultPattern opt ->
                    case opt of {
                      Nothing -> (,,) s (XDefaultPattern Nothing) [];
                      Just (XName _ hint) ->
                        let { fn = XName s hint; s1 = L.advanceIdentity s 1 } in
                        (,,) s1 (XDefaultPattern (Just fn)) ((:) fn [])
                    }
                }
            } in case freshPat seed pat of {
              (,,) s1 pat' ps' ->
                let { jumpArm = CoreAlt pat' (CJump jName (L.map CVar ps')) } in
                case fallbackAltsFromTargets s1 rest of {
                  (,) s2 rest' -> (,) s2 ((:) jumpArm rest')
                }
            }
        }
    };

  matchLeafTarget :: CoreExpr -> Maybe XName -> [] CaseArmTarget -> Maybe (Either CoreExpr ((,) XName ([] CoreExpr)));
  matchLeafTarget leaf mb targets = let {
    bindOpt opt val body =
      case opt of { Nothing -> body; Just n -> CLet n val body };
    wrapMb body = bindOpt mb leaf body;
    extractFields fields args =
      L.foldr (\((,) opt val) acc ->
        case opt of { Nothing -> acc; Just _ -> (:) val acc }) [] (L.zip fields args);
    scan ctor args ts =
      case ts of {
        [] -> Nothing;
        (:) t rest ->
          case t of {
            ArmInline (CoreAlt pat body) ->
              case pat of {
                XConstructorPattern c fields ->
                  if eqString c ctor && L.length fields == L.length args
                  then Just (Left (wrapMb (L.foldr (\((,) opt val) acc -> bindOpt opt val acc) body (L.zip fields args))))
                  else scan ctor args rest;
                XDefaultPattern opt ->
                  Just (Left (wrapMb (bindOpt opt leaf body)))
              };
            ArmJoin jName pat _ _ ->
              case pat of {
                XConstructorPattern c fields ->
                  if eqString c ctor && L.length fields == L.length args
                  then Just (Right ((,) jName (extractFields fields args)))
                  else scan ctor args rest;
                XDefaultPattern opt ->
                  case opt of {
                    Nothing -> Just (Right ((,) jName []));
                    Just _ -> Just (Right ((,) jName ((:) leaf [])))
                  }
              };
            ArmFallback (CoreAlt pat _) ->
              case pat of {
                XConstructorPattern c fields ->
                  if eqString c ctor && L.length fields == L.length args
                  then Nothing
                  else scan ctor args rest;
                XDefaultPattern _ -> Nothing
              }
          }
      }
  } in case leaf of {
    CCon c -> scan c [] targets;
    CApp (CCon c) args -> scan c args targets;
    _ -> Nothing
  };

  -- Push continuation/arm jumps into the tail positions of a pure scrutinee (ZERO duplication!).
  pushJoinIntoScrutinee :: Int -> XName -> Maybe XName -> [] CaseArmTarget -> CoreExpr -> (,) Int CoreExpr;
  pushJoinIntoScrutinee seed k mb targets scrut = let {
    emitLeaf s leaf =
      case matchLeafTarget leaf mb targets of {
        Just (Left selected) -> freshenCore s IM.empty selected;
        Just (Right ((,) jName jArgs)) -> (,) s (CJump jName jArgs);
        Nothing -> (,) s (CJump k ((:) leaf []))
      };
    go s term =
      case term of {
        CJump j args -> (,) s (CJump j args);
        CLet n rhs body ->
          case go s body of { (,) s1 b' -> (,) s1 (CLet n rhs b') };
        CLetRec defs body ->
          case go s body of { (,) s1 b' -> (,) s1 (CLetRec defs b') };
        CJoin JoinPure j ps rhs body ->
          case go s rhs of {
            (,) s1 rhs' ->
              case go s1 body of { (,) s2 body' -> (,) s2 (CJoin JoinPure j ps rhs' body') }
          };
        CJoinRec JoinPure defs body ->
          let {
            goDefs cur ds =
              case ds of {
                [] -> (,) cur [];
                (:) ((,,) j ps rhs) rest ->
                  case go cur rhs of {
                    (,) s1 rhs' ->
                      case goDefs s1 rest of {
                        (,) s2 rest' -> (,) s2 ((:) ((,,) j ps rhs') rest')
                      }
                  }
              }
          } in case goDefs s defs of {
            (,) s1 defs' ->
              case go s1 body of { (,) s2 body' -> (,) s2 (CJoinRec JoinPure defs' body') }
          };
        CCase innerScrut innerMb innerAlts ->
          let {
            goAlts cur as =
              case as of {
                [] -> (,) cur [];
                (:) (CoreAlt pat b) rest ->
                  case go cur b of {
                    (,) s1 b' ->
                      case goAlts s1 rest of {
                        (,) s2 rest' -> (,) s2 ((:) (CoreAlt pat b') rest')
                      }
                  }
              }
          } in case goAlts s innerAlts of {
            (,) s1 innerAlts' -> (,) s1 (CCase innerScrut innerMb innerAlts')
          };
        CApp (CPrim PIfThenElse) ((:) cond ((:) y ((:) n []))) ->
          case go s y of {
            (,) s1 y' ->
              case go s1 n of {
                (,) s2 n' -> (,) s2 (CApp (CPrim PIfThenElse) ((:) cond ((:) y' ((:) n' []))))
              }
          };
        _ -> emitLeaf s term
      }
  } in go seed scrut;

  isBranchingCore :: CoreExpr -> Bool;
  isBranchingCore expr =
    case expr of {
      CCase _ _ _ -> True;
      CJoin JoinPure _ _ _ _ -> True;
      CJoinRec JoinPure _ _ -> True;
      CApp (CPrim PIfThenElse) ((:) _ ((:) _ ((:) _ []))) -> True;
      _ -> False
    };

  -- Check if pushing case-of-case into scrut will actually expose a known constructor or join.
  scrutineeBenefitsCaseOfCase :: CoreExpr -> Bool;
  scrutineeBenefitsCaseOfCase expr =
    case expr of {
      CJoin JoinPure _ _ _ _ -> True;
      CJoinRec JoinPure _ _ -> True;
      CJump _ _ -> True;
      CCase _ _ alts -> L.any (\(CoreAlt _ b) -> isCtorOrBranchLeaf b) alts;
      CApp (CPrim PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
        isCtorOrBranchLeaf y || isCtorOrBranchLeaf n;
      _ -> False
    };

  isCtorOrBranchLeaf :: CoreExpr -> Bool;
  isCtorOrBranchLeaf expr =
    case expr of {
      CCon _ -> True;
      CApp (CCon _) _ -> True;
      CJump _ _ -> True;
      CLet _ _ body -> isCtorOrBranchLeaf body;
      CLetRec _ body -> isCtorOrBranchLeaf body;
      CCase _ _ alts -> L.any (\(CoreAlt _ b) -> isCtorOrBranchLeaf b) alts;
      CApp (CPrim PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
        isCtorOrBranchLeaf y || isCtorOrBranchLeaf n;
      _ -> False
    };

  -- Share duplicated fallthrough branch via 0-arg CJoin (subsumes Optimize.shareFallthrough,
  -- emitting a local LLVM basic block instead of a separate @mlf.worker.* function).
  replaceFallthroughCore :: Int -> CoreExpr -> XName -> CoreExpr -> Maybe CoreExpr;
  replaceFallthroughCore fuel target failName expr =
    if alphaEqCore target expr then Just (CJump failName [])
    else if fuel <= 0 then Nothing
    else let { child = replaceFallthroughCore (fuel - 1) target failName } in
      case expr of {
        CCase scrut mb alts ->
          case replaceFallthroughAlts child alts of {
            Nothing -> Nothing;
            Just alts' -> Just (CCase scrut mb alts')
          };
        CApp (CPrim PIfThenElse) ((:) cond ((:) y ((:) n []))) ->
          case (,) (child y) (child n) of {
            (,) Nothing Nothing -> Nothing;
            (,) a b -> Just (CApp (CPrim PIfThenElse)
              ((:) cond ((:) (L.fromMaybe y a) ((:) (L.fromMaybe n b) []))))
          };
        _ -> Nothing
      };

  replaceFallthroughAlts :: (CoreExpr -> Maybe CoreExpr) -> [] CoreAlt -> Maybe ([] CoreAlt);
  replaceFallthroughAlts child alts =
    case alts of {
      [] -> Nothing;
      (:) (CoreAlt pat b) rest ->
        case (,) (child b) (replaceFallthroughAlts child rest) of {
          (,) Nothing Nothing -> Nothing;
          (,) a b' -> Just ((:) (CoreAlt pat (L.fromMaybe b a)) (L.fromMaybe rest b'))
        }
    };

  -- Prune unreachable members of a CJoinRec group and demote non-recursive singletons to CJoin.
  pruneJoinRec :: JoinKind -> [] ((,,) XName ([] ((,) CoreRep XName)) CoreExpr) -> CoreExpr -> CoreExpr;
  pruneJoinRec kind defs body = let {
    defMap = IM.fromList (L.map (\d@((,,) j _ _) -> (,) (X.nameId j) d) defs);
    allDefIds = IS.fromList (IM.keys defMap);
    directJumpsIn term = let {
      collect acc e =
        case e of {
          CJump j _ -> if IS.member (X.nameId j) allDefIds then IS.insert (X.nameId j) acc else acc;
          CLet _ _ b -> collect acc b;
          CLetRec _ b -> collect acc b;
          CJoin _ _ _ r b -> collect (collect acc r) b;
          CJoinRec _ ds b -> L.foldlStrict (\a ((,,) _ _ r) -> collect a r) (collect acc b) ds;
          CCase _ _ as -> L.foldlStrict (\a (CoreAlt _ b) -> collect a b) acc as;
          CApp (CPrim PIfThenElse) ((:) _ ((:) y ((:) n []))) -> collect (collect acc y) n;
          CApp (CPrim PSTBind) ((:) _ ((:) (CLam ((:) _ []) next) [])) -> collect acc next;
          CApp (CPrim PIOBind) ((:) _ ((:) (CLam ((:) _ []) next) [])) -> collect acc next;
          _ -> acc
        }
    } in collect IS.empty term;
    reach seen pending =
      case pending of {
        [] -> seen;
        (:) k rest ->
          if IS.member k seen then reach seen rest
          else let { nextSeen = IS.insert k seen } in
            case IM.lookup k defMap of {
              Nothing -> reach nextSeen rest;
              Just ((,,) _ _ rhs) -> reach nextSeen (L.append (IS.toList (directJumpsIn rhs)) rest)
            }
      };
    live = reach IS.empty (IS.toList (directJumpsIn body));
    kept = L.filter (\((,,) j _ _) -> IS.member (X.nameId j) live) defs
  } in case kept of {
    [] -> body;
    (:) ((,,) j ps rhs) [] ->
      if countJumps (X.nameId j) rhs == 0
      then CJoin kind j ps rhs body
      else CJoinRec kind kept body;
    _ -> CJoinRec kind kept body
  };

  isStaticDataCore :: CoreExpr -> Bool;
  isStaticDataCore expr =
    case expr of {
      CVar _ -> True;
      CLit _ -> True;
      CCon _ -> True;
      CHole _ -> True;
      CApp fn args -> isStaticDataCore fn && L.all isStaticDataCore args;
      _ -> False
    };

  isKnownCtorCore :: CoreExpr -> Bool;
  isKnownCtorCore expr =
    case expr of {
      CCon _ -> True;
      CApp (CCon _) _ -> True;
      _ -> False
    };

  -- Core join-point simplifier:
  -- 1. Abortive jump: E[CJump j args] => CJump j args
  -- 2. Push context into join + Zero-duplication case-of-case (including single-use let-case)
  -- 3. Known-constructor & boolean literal reduction
  -- 4. Fallthrough sharing via 0-arg CJoin
  -- 5. Dead/single-use join cleanup
  simplifyCore :: JoinKind -> Int -> CoreExpr -> (,) Int CoreExpr;
  simplifyCore kind seed expr = let {
    goList k s xs =
      case xs of {
        [] -> (,) s [];
        (:) x rest ->
          case simplifyCore k s x of {
            (,) s1 x' ->
              case goList k s1 rest of {
                (,) s2 rest' -> (,) s2 ((:) x' rest')
              }
          }
      };
    goAlts k s as =
      case as of {
        [] -> (,) s [];
        (:) (CoreAlt pat b) rest ->
          case simplifyCore k s b of {
            (,) s1 b' ->
              case goAlts k s1 rest of {
                (,) s2 rest' -> (,) s2 ((:) (CoreAlt pat b') rest')
              }
          }
      };
    hasCtorArms as =
      L.any (\(CoreAlt pat _) ->
        case pat of { XConstructorPattern _ _ -> True; _ -> False }) as;
    canCaseOfCase s' as =
      hasCtorArms as
        && isBranchingCore s'
        && scrutineeBenefitsCaseOfCase s'
        && (eqJoinKind kind JoinPure || L.not (hasJoin s'))
  } in case expr of {
    CLam ps body ->
      case simplifyCore JoinPure seed body of { (,) s1 b' -> (,) s1 (CLam ps b') };
    CLet n rhs body ->
      case (if isStaticDataCore rhs then (,) seed rhs else simplifyCore JoinPure seed rhs) of {
        (,) s1 rhs' ->
          case simplifyCore kind s1 body of {
            (,) s2 body' ->
              case body' of {
                CCase (CVar v) mb alts ->
                  if X.nameId v == X.nameId n
                    && IS.notMember (X.nameId n) (freeCoreIds IS.empty IS.empty (CCase (CHole 0) mb alts))
                    && (isKnownCtorCore rhs' || canCaseOfCase rhs' alts)
                  then simplifyCore kind (L.advanceIdentity s2 1) (CCase rhs' mb alts)
                  else (,) s2 (CLet n rhs' body');
                _ -> (,) s2 (CLet n rhs' body')
              }
          }
      };
    CLetRec defs body ->
      let {
        goDefs s ds =
          case ds of {
            [] -> (,) s [];
            (:) ((,) n rhs) rest ->
              case (if isStaticDataCore rhs then (,) s rhs else simplifyCore JoinPure s rhs) of {
                (,) s1 rhs' ->
                  case goDefs s1 rest of {
                    (,) s2 rest' -> (,) s2 ((:) ((,) n rhs') rest')
                  }
              }
          }
      } in case goDefs seed defs of {
        (,) s1 defs' ->
          case simplifyCore kind s1 body of { (,) s2 body' -> (,) s2 (CLetRec defs' body') }
      };
    CJoin jKind j ps rhs body ->
      case simplifyCore jKind seed rhs of {
        (,) s1 rhs' ->
          case simplifyCore jKind s1 body of {
            (,) s2 body' ->
              let { uses = countJumps (X.nameId j) body' } in
              if uses == 0 then (,) (L.advanceIdentity s2 1) body'
              else if uses == 1 && eqJoinKind jKind JoinPure && L.null (L.drop 1 ps)
              then (,) (L.advanceIdentity s2 1) (inlineSingleJoin (X.nameId j) (L.map L.snd ps) rhs' body')
              else (,) s2 (CJoin jKind j ps rhs' body')
          }
      };
    CJoinRec jKind defs body ->
      let {
        goDefs s ds =
          case ds of {
            [] -> (,) s [];
            (:) ((,,) j ps rhs) rest ->
              case simplifyCore jKind s rhs of {
                (,) s1 rhs' ->
                  case goDefs s1 rest of {
                    (,) s2 rest' -> (,) s2 ((:) ((,,) j ps rhs') rest')
                  }
              }
          }
      } in case goDefs seed defs of {
        (,) s1 defs' ->
          case simplifyCore jKind s1 body of {
            (,) s2 body' ->
              let {
                pruned = pruneJoinRec jKind defs' body';
                changed = case pruned of {
                  CJoinRec _ kept _ -> L.length kept /= L.length defs';
                  _ -> True
                };
                s3 = if changed then L.advanceIdentity s2 1 else s2
              } in (,) s3 pruned
          }
      };
    CJump j args ->
      case goList JoinPure seed args of { (,) s1 args' -> (,) s1 (CJump j args') };
    CCase scrut mb alts ->
      case simplifyCore JoinPure seed scrut of {
        (,) s1 scrut' ->
          case goAlts kind s1 alts of {
            (,) s2 alts' ->
              case scrut' of {
                -- Rule 1: Abortive jump absorbs enclosing case
                CJump j args -> (,) (L.advanceIdentity s2 1) (CJump j args);
                _ ->
                  case selectKnownCore scrut' mb alts' of {
                    Just reduced -> simplifyCore kind (L.advanceIdentity s2 1) reduced;
                    Nothing ->
                      if canCaseOfCase scrut' alts' then
                        let {
                          kName = XName s2 "join.case";
                          rName = XName (L.advanceIdentity s2 1) "join.scrut";
                          s3 = L.advanceIdentity s2 2
                        } in case prepareArmTargets s3 mb alts' of {
                          (,) s4 targets ->
                            case pushJoinIntoScrutinee s4 kName mb targets scrut' of {
                              (,) s5 pushed ->
                                let {
                                  kUses = countJumps (X.nameId kName) pushed
                                } in case (if kUses == 0 then (,) s5 pushed
                                           else case fallbackAltsFromTargets s5 targets of {
                                             (,) s6 fbAlts ->
                                               let { rhsJoin = CCase (CVar rName) mb fbAlts } in
                                               if kUses == 1 && eqJoinKind kind JoinPure
                                               then (,) s6 (inlineSingleJoin (X.nameId kName) ((:) rName []) rhsJoin pushed)
                                               else (,) s6 (CJoin kind kName ((:) ((,) RepPtr rName) []) rhsJoin pushed)
                                           }) of {
                                  (,) s7 withFallback ->
                                    let {
                                      wrapArm t acc =
                                        case t of {
                                          ArmJoin jName _ armParams armBody ->
                                            let { aUses = countJumps (X.nameId jName) acc } in
                                            if aUses == 0 then acc
                                            else CJoin kind jName (L.map (\p -> (,) RepPtr p) armParams) armBody acc;
                                          _ -> acc
                                        }
                                    } in (,) s7 (L.foldr wrapArm withFallback targets)
                                }
                            }
                        }
                      else (,) s2 (CCase scrut' mb alts')
                  }
              }
          }
      };
    CApp (CPrim PIfThenElse) ((:) cond ((:) y ((:) n []))) ->
      case simplifyCore JoinPure seed cond of {
        (,) s1 cond' ->
          case simplifyCore kind s1 y of {
            (,) s2 y' ->
              case simplifyCore kind s2 n of {
                (,) s3 n' ->
                  case cond' of {
                    CJump j jargs -> (,) (L.advanceIdentity s3 1) (CJump j jargs);
                    CLit (LitBool True) -> (,) (L.advanceIdentity s3 1) y';
                    CLit (LitBool False) -> (,) (L.advanceIdentity s3 1) n';
                    _ ->
                      if isBranchingCore y' && remainingCoreSize 24 n' < 0 then
                        let {
                          failName = XName s3 "join.fail";
                          s4 = L.advanceIdentity s3 1
                        } in case replaceFallthroughCore 4 n' failName y' of {
                          Just y'' ->
                            (,) s4 (CJoin kind failName [] n'
                              (CApp (CPrim PIfThenElse) ((:) cond' ((:) y'' ((:) (CJump failName []) [])))));
                          Nothing -> (,) s3 (CApp (CPrim PIfThenElse) ((:) cond' ((:) y' ((:) n' []))))
                        }
                      else (,) s3 (CApp (CPrim PIfThenElse) ((:) cond' ((:) y' ((:) n' []))))
                  }
              }
          }
      };
    CApp (CPrim PRunST) ((:) act []) ->
      case simplifyCore JoinST seed act of {
        (,) s1 act' -> (,) s1 (CApp (CPrim PRunST) ((:) act' []))
      };
    CApp (CPrim PSTBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
      let { stKind = if eqJoinKind kind JoinST then JoinST else JoinPure } in
      case simplifyCore stKind seed act of {
        (,) s1 act' ->
          case simplifyCore stKind s1 next of {
            (,) s2 next' ->
              (,) s2 (CApp (CPrim PSTBind) ((:) act' ((:) (CLam ((:) x []) next') [])))
          }
      };
    CApp (CPrim PIOBind) ((:) act ((:) (CLam ((:) x []) next) [])) ->
      let { wasDirect = eqJoinKind kind JoinIO && isDirectIOAction act } in
      case simplifyCore JoinPure seed act of {
        (,) s1 act0 ->
          case (if wasDirect && L.not (isDirectIOAction act0) then (,) seed act else (,) s1 act0) of {
            (,) s1' act' ->
              case simplifyCore JoinIO s1' next of {
                (,) s2 next' ->
                  (,) s2 (CApp (CPrim PIOBind) ((:) act' ((:) (CLam ((:) x []) next') [])))
              }
          }
      };
    CApp fn args ->
      case simplifyCore JoinPure seed fn of {
        (,) s1 fn' ->
          case goList JoinPure s1 args of {
            (,) s2 args' ->
              case fn' of {
                -- Rule 1: Abortive jump absorbs enclosing application
                CJump j jargs -> (,) (L.advanceIdentity s2 1) (CJump j jargs);
                _ ->
                  let { rebuilt = mkAppCore fn' args' } in
                  case rebuilt of {
                    CApp (CPrim PRunST) ((:) act' []) ->
                      if hasJoin act'
                      then (,) (L.advanceIdentity s2 1) (CApp (CPrim PRunST) ((:) (eraseJoinsCore act') []))
                      else (,) s2 rebuilt;
                    CApp (CPrim PSTBind) ((:) act' ((:) (CLam ((:) x []) next') [])) ->
                      if eqJoinKind kind JoinST && (hasJoin act' || hasJoin next')
                      then (,) (L.advanceIdentity s2 1)
                        (CApp (CPrim PSTBind)
                          ((:) (eraseJoinsCore act')
                            ((:) (CLam ((:) x []) (eraseJoinsCore next')) [])))
                      else (,) s2 rebuilt;
                    CApp (CPrim PIOBind) ((:) act' ((:) (CLam ((:) x []) next') [])) ->
                      if hasJoin next'
                      then (,) (L.advanceIdentity s2 1)
                        (CApp (CPrim PIOBind)
                          ((:) act'
                            ((:) (CLam ((:) x []) (eraseJoinsCore next')) [])))
                      else (,) s2 rebuilt;
                    CApp (CPrim PIfThenElse) ((:) cond' ((:) yes' ((:) no' []))) ->
                      if L.not (eqJoinKind kind JoinPure) && (hasJoin yes' || hasJoin no')
                      then (,) (L.advanceIdentity s2 1)
                        (CApp (CPrim PIfThenElse)
                          ((:) cond'
                            ((:) (eraseJoinsCore yes')
                              ((:) (eraseJoinsCore no') []))))
                      else (,) s2 rebuilt;
                    _ -> (,) s2 rebuilt
                  }
              }
          }
      };
    _ -> (,) seed expr
  };

  -- Ordered head-strict parameter indices for a join point RHS (mirrors Analysis.entryOrder soundness).
  -- Only indices guaranteed to be forced on entry before any potential panic/barrier are returned.
  joinStrictOrder :: [] XName -> CoreExpr -> [] Int;
  joinStrictOrder params rhs = let {
    paramMap = IM.fromList (L.zipWith (\p idx -> (,) (X.nameId p) idx) params (L.range 0 (L.length params - 1)));
    totalPrim p =
      case p of {
        PAddInt -> True;
        PSubInt -> True;
        PAndInt -> True;
        PEqInt -> True;
        PLtInt -> True;
        _ -> False
      };
    appendD ((,) xs c1) ((,) ys c2) =
      if L.not c1 then (,) xs False
      else (,) (L.append xs (L.filter (\i -> L.not (L.elem eqInt i xs)) ys)) c2;
    demand local term =
      case term of {
        CVar n ->
          case IM.lookup (X.nameId n) local of {
            Just d -> d;
            Nothing ->
              case IM.lookup (X.nameId n) paramMap of {
                Just idx -> (,) ((:) idx []) True;
                Nothing -> (,) [] False
              }
          };
        CLit _ -> (,) [] True;
        CPrim _ -> (,) [] True;
        CCon _ -> (,) [] True;
        CLam _ _ -> (,) [] True;
        CLet n r b ->
          demand (IM.insert (X.nameId n) (demand local r) local) b;
        CLetRec ds b ->
          let { l' = L.foldlStrict (\m ((,) n _) -> IM.insert (X.nameId n) ((,) [] False) m) local ds } in
          demand l' b;
        CJoin JoinPure _ _ _ b -> demand local b;
        CJoinRec JoinPure _ b -> demand local b;
        CCase s mb alts ->
          let { headD = demand local s } in
          case (,) mb alts of {
            (,) Nothing ((:) (CoreAlt (XDefaultPattern Nothing) b) []) ->
              appendD headD (demand local b);
            _ -> (,) (L.fst headD) False
          };
        CApp fn args ->
          case (,) fn args of {
            (,) (CPrim PIfThenElse) ((:) cond ((:) _ ((:) _ []))) ->
              (,) (L.fst (demand local cond)) False;
            (,) (CPrim p) _ ->
              if L.length args < P.primitiveArity p then (,) [] True
              else if L.length args /= P.primitiveArity p || L.not (P.primitiveStrict p) then (,) [] False
              else let { combined = L.foldlStrict (\acc a -> appendD acc (demand local a)) ((,) [] True) args } in
                if totalPrim p then combined else (,) (L.fst combined) False;
            (,) (CCon _) _ -> (,) [] True;
            _ -> (,) [] False
          };
        _ -> (,) [] False
      }
  } in L.fst (demand IM.empty rhs);

  -- Full M1 Mini-STG pipeline on a CoreExpr:
  -- Optimize each top-level CLet/CLetRec binding independently, skipping static data trees
  -- and skipping pass 2 whenever simplifyCore #1 made zero rewrites (s1 == s0).
  optimizeCore :: IntSet -> CoreExpr -> CoreExpr;
  optimizeCore protected expr =
    let {
      seed0 = L.advanceIdentity (maxCoreIdentity expr) 1;
      optimizeUnit insideFn s0 term =
        if isStaticDataCore term then (,) s0 term
        else let { c1 = contifyCore insideFn JoinPure protected term } in
          case simplifyCore JoinPure s0 c1 of {
            (,) s1 m1 ->
              if s1 == s0 then (,) s1 m1
              else let { c2 = contifyCore insideFn JoinPure protected m1 } in
                simplifyCore JoinPure s1 c2
          };
      optimizeTop s0 term =
        case term of {
          CLet n rhs body ->
            case optimizeUnit True s0 rhs of {
              (,) s1 rhs' ->
                case optimizeTop s1 body of {
                  (,) s2 body' ->
                    case body' of {
                      CCase (CVar v) _ _ ->
                        if X.nameId v == X.nameId n
                        then simplifyCore JoinPure s2 (CLet n rhs' body')
                        else (,) s2 (CLet n rhs' body');
                      _ -> (,) s2 (CLet n rhs' body')
                    }
                }
            };
          CLetRec defs body ->
            let {
              goDefs s ds =
                case ds of {
                  [] -> (,) s [];
                  (:) ((,) n rhs) rest ->
                    case optimizeUnit True s rhs of {
                      (,) s1 rhs' ->
                        case goDefs s1 rest of {
                          (,) s2 rest' -> (,) s2 ((:) ((,) n rhs') rest')
                        }
                    }
                }
            } in case goDefs s0 defs of {
              (,) s1 defs' ->
                case optimizeTop s1 body of {
                  (,) s2 body' -> (,) s2 (CLetRec defs' body')
                }
            };
          _ -> optimizeUnit False s0 term
        }
    } in L.snd (optimizeTop seed0 expr);

  -- Entry point for optimizing a single worker body (already inside a function).
  optimizeWorkerBodyCore :: IntSet -> Int -> CoreExpr -> (,) Int CoreExpr;
  optimizeWorkerBodyCore protected seed expr =
    if isStaticDataCore expr then (,) seed expr
    else let { c1 = contifyCore True JoinPure protected expr } in
      case simplifyCore JoinPure seed c1 of {
        (,) s1 m1 ->
          if s1 == seed then (,) s1 m1
          else let { c2 = contifyCore True JoinPure protected m1 } in
            simplifyCore JoinPure s1 c2
      };

  -- Convert CoreExpr to an XErased view for legacy Analysis/StrictFields/Result/Kernel passes:
  -- - Join-free expressions round-trip identically via toErasedMaybe.
  -- - CJoin/CJoinRec are NOT emitted as XEAbs bindings, so Analysis.collect never lifts them
  --   into separate @mlf.worker.* functions, while preserving exact free variables and
  --   (when insertJumpSeq is True) ordered strict entry demand via PSeq on CJump args.
  -- - eraseJoinsConservative passes insertJumpSeq=False so StrictFields.infer never trusts
  --   synthetic CJump PSeq wrappers that Core codegen does not emit at let-binding sites.
  eraseJoinsWith :: Bool -> CoreExpr -> XErased;
  eraseJoinsWith insertJumpSeq expr = let {
    go strictMap term =
      case term of {
        CVar n -> XEVar n;
        CLit (LitInt n) -> XEInt n;
        CLit (LitDouble d) -> XEDouble d;
        CLit (LitBool b) -> XEBool b;
        CLit (LitString s) -> XEString s;
        CPrim p -> XEPrimitive p;
        CCon c -> XEConstructor c;
        CHole h -> XEEvidenceHole h;
        CLam ps body -> L.foldr XEAbs (go IM.empty body) ps;
        CApp fn args -> L.foldl XEApp (go strictMap fn) (L.map (go IM.empty) args);
        CLet n rhs body -> XELet n (go IM.empty rhs) (go (IM.delete (X.nameId n) strictMap) body);
        CLetRec defs body ->
          let {
            s' = L.foldlStrict (\m ((,) n _) -> IM.delete (X.nameId n) m) strictMap defs
          } in XELetRec (L.map (\((,) n rhs) -> (,) n (go IM.empty rhs)) defs) (go s' body);
        CJoin kind j ps rhs body ->
          let {
            pNames = L.map L.snd ps;
            sBody =
              if insertJumpSeq && eqJoinKind kind JoinPure
              then IM.insert (X.nameId j) (joinStrictOrder pNames rhs) strictMap
              else IM.delete (X.nameId j) strictMap;
            rhsErased = go IM.empty rhs;
            bodyErased = go sBody body
          } in XECase bodyErased
            ((:) (XErasedAlternative (XConstructorPattern "$join" (L.map Just pNames)) rhsErased) []);
        CJoinRec kind defs body ->
          let {
            sNext =
              if insertJumpSeq && eqJoinKind kind JoinPure
              then L.foldlStrict (\m ((,,) j ps rhs) ->
                     IM.insert (X.nameId j) (joinStrictOrder (L.map L.snd ps) rhs) m) strictMap defs
              else L.foldlStrict (\m ((,,) j _ _) -> IM.delete (X.nameId j) m) strictMap defs;
            bodyErased = go sNext body;
            alts = L.map (\((,,) _ ps rhs) ->
              XErasedAlternative (XConstructorPattern "$join" (L.map (L.compose Just L.snd) ps)) (go sNext rhs)) defs
          } in XECase bodyErased alts;
        CJump j args ->
          let {
            argsErased = L.map (go IM.empty) args;
            base = L.foldl XEApp (XEEvidenceHole 0) argsErased;
            order = IM.findWithDefault [] (X.nameId j) strictMap;
            wrapSeq idx acc =
              case L.at idx argsErased of {
                Just a -> XEApp (XEApp (XEPrimitive PSeq) a) acc;
                Nothing -> acc
              }
          } in L.foldr wrapSeq base order;
        CCase scrut mb alts ->
          case (,) mb alts of {
            (,) Nothing ((:) (CoreAlt (XDefaultPattern Nothing) body) []) ->
              XEApp (XEApp (XEPrimitive PSeq) (go IM.empty scrut)) (go strictMap body);
            (,) (Just n) ((:) (CoreAlt (XDefaultPattern Nothing) body) []) ->
              XELet n (go IM.empty scrut) (XEApp (XEApp (XEPrimitive PSeq) (XEVar n)) (go (IM.delete (X.nameId n) strictMap) body));
            _ ->
              let {
                s' = go IM.empty scrut;
                s1 = case mb of { Nothing -> strictMap; Just n -> IM.delete (X.nameId n) strictMap };
                convAlt (CoreAlt pat b) =
                  let { s2 = L.foldlStrict (\m n -> IM.delete (X.nameId n) m) s1 (X.patternNames pat) } in
                  XErasedAlternative pat (go s2 b);
                caseTerm = XECase (case mb of { Nothing -> s'; Just n -> XEVar n }) (L.map convAlt alts)
              } in case mb of {
                Nothing -> caseTerm;
                Just n -> XELet n s' caseTerm
              }
          }
      }
  } in go IM.empty expr;

  eraseJoinsForAnalysis :: CoreExpr -> XErased;
  eraseJoinsForAnalysis = eraseJoinsWith True;

  eraseJoinsConservative :: CoreExpr -> XErased;
  eraseJoinsConservative = eraseJoinsWith False;

  data ProgramCoreResult = ProgramErasedFast XErased (IntMap CoreExpr) | ProgramCoreFull CoreExpr;

  isStaticDataErased :: XErased -> Bool;
  isStaticDataErased expr =
    case expr of {
      XEVar _ -> True;
      XEInt _ -> True;
      XEDouble _ -> True;
      XEBool _ -> True;
      XEString _ -> True;
      XEConstructor _ -> True;
      XEEvidenceHole _ -> True;
      XEApp f a -> isStaticDataErased f && isStaticDataErased a;
      _ -> False
    };

  maxErasedIdentity :: XErased -> Int;
  maxErasedIdentity expr = let {
    maxName acc n = let { m = L.max acc (X.nameId n) } in seq m m;
    maxPat acc pat = L.foldlStrict maxName acc (X.patternNames pat);
    go acc term =
      seq acc
        (case term of {
          XEVar n -> maxName acc n;
          XEAbs n body -> go (maxName acc n) body;
          XEApp f a -> go (go acc f) a;
          XELet n rhs body ->
            let { a1 = maxName acc n } in
            go (go a1 rhs) body;
          XELetRec defs body ->
            let {
              a1 = L.foldlStrict (\m ((,) n rhs) -> go (maxName m n) rhs) acc defs
            } in go a1 body;
          XECase scrut alts ->
            L.foldlStrict (\m (XErasedAlternative pat b) -> go (maxPat m pat) b) (go acc scrut) alts;
          _ -> acc
        })
  } in go 0 expr;

  -- Fast top-level XErased driver: skips pure static data RHSs (e.g. 10 MiB BuiltinPreludeData)
  -- without ever allocating CoreExpr or eraseJoinsForAnalysis, and keeps the top-level spine in
  -- XErased whenever all joins live inside named worker bodies.
  optimizeProgramErased :: Bool -> IntSet -> IntSet -> XErased -> Either String ProgramCoreResult;
  optimizeProgramErased runLint protected resultIds expr = let {
    seed0 = L.advanceIdentity (maxErasedIdentity expr) 1;
    peelCoreLams term =
      case term of {
        CLam ((:) _ _) inner -> peelCoreLams inner;
        _ -> term
      };
    peelErasedLams term =
      case term of {
        XEAbs p inner ->
          case peelErasedLams inner of { (,) ps b -> (,) ((:) p ps) b };
        _ -> (,) [] term
      };
    optSub insideFn s0 term =
      let { c1 = contifyCore insideFn JoinPure protected term } in
      case simplifyCore JoinPure s0 c1 of {
        (,) s1 m1 ->
          if s1 == s0 then (,) s1 m1
          else let { c2 = contifyCore insideFn JoinPure protected m1 } in
            simplifyCore JoinPure s1 c2
      };
    optBinding s0 bodies n rhs =
      if isStaticDataErased rhs then Right ((,,,) s0 rhs bodies False)
      else case peelErasedLams rhs of {
        (,) ((:) p restPs) bodyXe ->
          let {
            params = (:) p restPs;
            coreBody0 = fromErased bodyXe
          } in case optSub True s0 coreBody0 of {
            (,) s1 optBody ->
              let { lintRes = if runLint then coreLint (CLam params optBody) else Right () } in
              case lintRes of {
                Left err -> Left err;
                Right () ->
                  if hasJoin optBody then
                    if IS.member (X.nameId n) resultIds && L.not (hasJoinRec optBody) then
                      Right ((,,,) s1 rhs bodies False)
                    else
                      let {
                        peeled = peelCoreLams optBody;
                        bodies1 = IM.insert (X.nameId n) peeled (collectCoreBodiesInto bodies peeled);
                        erasedBody = eraseJoinsForAnalysis optBody
                      } in seq bodies1 (Right ((,,,) s1 (L.foldr XEAbs erasedBody params) bodies1 False))
                  else if s1 == s0 then Right ((,,,) s1 rhs bodies False)
                  else case toErasedMaybe optBody of {
                    Just xeBody -> Right ((,,,) s1 (L.foldr XEAbs xeBody params) bodies False);
                    Nothing -> Right ((,,,) s1 rhs bodies False)
                  }
              }
          };
        (,) [] _ ->
          let { coreRhs0 = fromErased rhs } in
          case optSub True s0 coreRhs0 of {
            (,) s1 optRhs ->
              let { lintRes = if runLint then coreLint optRhs else Right () } in
              case lintRes of {
                Left err -> Left err;
                Right () ->
                  if hasJoin optRhs then Right ((,,,) s1 rhs bodies True)
                  else if s1 == s0 then Right ((,,,) s1 rhs bodies False)
                  else case toErasedMaybe optRhs of {
                    Just xeRhs -> Right ((,,,) s1 xeRhs bodies False);
                    Nothing -> Right ((,,,) s1 rhs bodies False)
                  }
              }
          }
      };
    goTop s0 bodies term =
      case term of {
        XELet n rhs body ->
          case body of {
            XECase (XEVar v) _ ->
              if X.nameId v == X.nameId n then Right ((,,,) s0 term bodies True)
              else case optBinding s0 bodies n rhs of {
                Left err -> Left err;
                Right ((,,,) s1 rhs' bodies1 needsFull) ->
                  if needsFull then Right ((,,,) s1 term bodies1 True)
                  else case goTop s1 bodies1 body of {
                    Left err -> Left err;
                    Right ((,,,) s2 body' bodies2 bodyNeedsFull) ->
                      if bodyNeedsFull then Right ((,,,) s2 term bodies2 True)
                      else Right ((,,,) s2 (XELet n rhs' body') bodies2 False)
                  }
              };
            _ ->
              case optBinding s0 bodies n rhs of {
                Left err -> Left err;
                Right ((,,,) s1 rhs' bodies1 needsFull) ->
                  if needsFull then Right ((,,,) s1 term bodies1 True)
                  else case goTop s1 bodies1 body of {
                    Left err -> Left err;
                    Right ((,,,) s2 body' bodies2 bodyNeedsFull) ->
                      if bodyNeedsFull then Right ((,,,) s2 term bodies2 True)
                      else Right ((,,,) s2 (XELet n rhs' body') bodies2 False)
                  }
              }
          };
        XELetRec defs body ->
          let {
            goDefs s bs ds =
              case ds of {
                [] -> Right ((,,,) s [] bs False);
                (:) ((,) n rhs) rest ->
                  case optBinding s bs n rhs of {
                    Left err -> Left err;
                    Right ((,,,) s1 rhs' bs1 needsFull) ->
                      if needsFull then Right ((,,,) s1 [] bs1 True)
                      else case goDefs s1 bs1 rest of {
                        Left err -> Left err;
                        Right ((,,,) s2 rest' bs2 restNeedsFull) ->
                          if restNeedsFull then Right ((,,,) s2 [] bs2 True)
                          else Right ((,,,) s2 ((:) ((,) n rhs') rest') bs2 False)
                      }
                  }
              }
          } in case goDefs s0 bodies defs of {
            Left err -> Left err;
            Right ((,,,) s1 defs' bodies1 defsNeedFull) ->
              if defsNeedFull then Right ((,,,) s1 term bodies1 True)
              else case goTop s1 bodies1 body of {
                Left err -> Left err;
                Right ((,,,) s2 body' bodies2 bodyNeedsFull) ->
                  if bodyNeedsFull then Right ((,,,) s2 term bodies2 True)
                  else Right ((,,,) s2 (XELetRec defs' body') bodies2 False)
              }
          };
        _ ->
          if isStaticDataErased term then Right ((,,,) s0 term bodies False)
          else case optSub False s0 (fromErased term) of {
            (,) s1 optTail ->
              let { lintRes = if runLint then coreLint optTail else Right () } in
              case lintRes of {
                Left err -> Left err;
                Right () ->
                  if hasJoin optTail then Right ((,,,) s1 term bodies True)
                  else if s1 == s0 then Right ((,,,) s1 term bodies False)
                  else case toErasedMaybe optTail of {
                    Just xeTail -> Right ((,,,) s1 xeTail bodies False);
                    Nothing -> Right ((,,,) s1 term bodies False)
                  }
              }
          }
      }
  } in case goTop seed0 IM.empty expr of {
    Left err -> Left err;
    Right ((,,,) _ termView bodies False) -> Right (ProgramErasedFast termView bodies);
    Right ((,,,) _ _ _ True) ->
      let { coreTerm = optimizeCore protected (fromErased expr) } in
      case (if runLint then coreLint coreTerm else Right ()) of {
        Left err -> Left err;
        Right () -> Right (ProgramCoreFull coreTerm)
      }
  };

  -- Collect join-bearing worker bodies (CLet/CLetRec bindings whose RHS is CLam with hasJoin)
  -- keyed by binder nameId so Codegen can emit join-bearing bodies directly from CoreExpr.
  collectCoreBodies :: CoreExpr -> IntMap CoreExpr;
  collectCoreBodies = collectCoreBodiesInto IM.empty;

  collectCoreBodiesInto :: IntMap CoreExpr -> CoreExpr -> IntMap CoreExpr;
  collectCoreBodiesInto initAcc expr = let {
    peelLams term =
      case term of {
        CLam ((:) _ _) inner -> peelLams inner;
        _ -> term
      };
    addBinding acc n rhs =
      case rhs of {
        CLam ((:) _ _) _ ->
          let { body = peelLams rhs } in
          if hasJoin body then
            let { next = IM.insert (X.nameId n) body acc } in seq next (go next body)
          else acc;
        _ -> go acc rhs
      };
    go acc term =
      seq acc
        (case term of {
          CLam _ body -> go acc body;
          CApp fn args -> L.foldlStrict go (go acc fn) args;
          CLet n rhs body -> go (addBinding acc n rhs) body;
          CLetRec defs body ->
            let { a1 = L.foldlStrict (\m ((,) n rhs) -> addBinding m n rhs) acc defs } in
            go a1 body;
          CJoin _ _ _ rhs body -> go (go acc rhs) body;
          CJoinRec _ defs body ->
            let { a1 = L.foldlStrict (\m ((,,) _ _ rhs) -> go m rhs) acc defs } in
            go a1 body;
          CJump _ args -> L.foldlStrict go acc args;
          CCase scrut _ alts ->
            L.foldlStrict (\m (CoreAlt _ b) -> go m b) (go acc scrut) alts;
          _ -> acc
        })
  } in go initAcc expr
}
