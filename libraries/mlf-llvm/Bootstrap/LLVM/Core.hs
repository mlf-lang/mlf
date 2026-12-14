-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.Core (
  module Bootstrap.RuntimeIR,
  eqCoreRep,
  isUnboxedRep,
  coreRepLlvmType,
  isSeqCase,
  mkAppCore,
  hasJumpTo,
  eraseJoinsCore,
  remainingCoreSize,
  maxCoreIdentity,
  freeCore,
  freeCoreIds,
  coreLint,
  coreLintWithReps,
  isDirectIOPrimitive,
  isDirectIOAction,
  DirectIOMode(..),
  eqDirectIOMode,
  isDirectIOActionWith,
  analyzeDirectIOWorkers,
  containsDirectIOBind,
  isDirectSTPrimitive,
  DirectSTMode(..),
  eqDirectSTMode,
  hasLeftNestedSTBindCore,
  rightAssociateMonadicBind,
  analyzeDirectSTWorkers,
  contifyCore,
  alphaEqCore,
  freshenCore,
  simplifyCore,
  joinStrictOrder,
  isStaticDataCore,
  optimizeCore,
  optimizeWorkerBodyCore,
  optimizeProgramCore
) where {
  import MLF.Primitive;
  import Bootstrap.Types hiding (Core(..));
  import Bootstrap.RuntimeIR;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.X.Syntax as X;

  -- Compact Mini-STG helpers built on top of unified Bootstrap.RuntimeIR.CoreExpr
  -- (M1: first-class Join Points; M2: unboxed scalar RuntimeRep for join params
  -- and private $w workers; M2.5a: single unified CoreExpr across frontend and LLVM).
  eqCoreRep :: RuntimeRep -> RuntimeRep -> Bool;
  eqCoreRep = eqRuntimeRep;

  isUnboxedRep :: RuntimeRep -> Bool;
  isUnboxedRep rep =
    case rep of {
      RepPtr -> False;
      RepInt -> True;
      RepDouble -> True;
      RepBool -> True
    };

  coreRepLlvmType :: RuntimeRep -> String;
  coreRepLlvmType rep =
    case rep of {
      RepPtr -> "ptr";
      RepInt -> "i64";
      RepDouble -> "double";
      RepBool -> "i1"
    };

  isSeqCase :: CoreExpr -> Maybe ((,) CoreExpr CoreExpr);
  isSeqCase = isSeqCore;

  mkAppCore :: CoreExpr -> [] CoreExpr -> CoreExpr;
  mkAppCore = mkApp;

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
          CLam p _ body -> go (IS.delete (X.nameId p) s) body;
          CApp fn arg -> go s fn || go s arg;
          CLet n _ rhs body -> go s rhs || go (IS.delete (X.nameId n) s) body;
          CLetRec defs body ->
            let { s' = dropNames (L.map (\((,,) n _ _) -> n) defs) s } in
            L.any (\((,,) _ _ rhs) -> go s' rhs) defs || go s' body;
          CJoin _ j ps rhs body ->
            go (dropNames (L.map L.snd ps) s) rhs || go (IS.delete (X.nameId j) s) body;
          CJoinRec _ defs body ->
            let { sBase = dropNames (L.map (\((,,) j _ _) -> j) defs) s } in
            L.any (\((,,) _ ps rhs) -> go (dropNames (L.map L.snd ps) sBase) rhs) defs || go sBase body;
          CCase scrut mb _ alts ->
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
      CLam p rep body -> CLam p rep (eraseJoinsCore body);
      CApp fn arg -> CApp (eraseJoinsCore fn) (eraseJoinsCore arg);
      CLet n rep rhs body -> CLet n rep (eraseJoinsCore rhs) (eraseJoinsCore body);
      CLetRec defs body ->
        CLetRec (L.map (\((,,) n rep rhs) -> (,,) n rep (eraseJoinsCore rhs)) defs) (eraseJoinsCore body);
      CJoin _ j ps rhs body ->
        let {
          rhs' = eraseJoinsCore rhs;
          body' = eraseJoinsCore body;
          bound = mkLam (L.map (\((,) rep p) -> (,) p rep) ps) rhs'
        } in CLet j RepPtr bound body';
      CJoinRec _ defs body ->
        let {
          defs' = L.map (\((,,) j ps rhs) ->
            let { rhs' = eraseJoinsCore rhs } in
            (,,) j RepPtr (mkLam (L.map (\((,) rep p) -> (,) p rep) ps) rhs')) defs
        } in CLetRec defs' (eraseJoinsCore body);
      CJump j args ->
        mkApp (CVar j) (L.map eraseJoinsCore args);
      CCase scrut mb resRep alts ->
        CCase (eraseJoinsCore scrut) mb resRep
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
      CLam _ _ body -> remainingCoreSize rest body;
      CApp fn arg ->
        let { r1 = remainingCoreSize rest fn } in
        if r1 < 0 then r1 else remainingCoreSize r1 arg;
      CLet _ _ rhs body ->
        let { r1 = remainingCoreSize rest rhs } in
        if r1 < 0 then r1 else remainingCoreSize r1 body;
      CLetRec defs body ->
        let { r1 = foldList rest (L.map (\((,,) _ _ rhs) -> rhs) defs) } in
        if r1 < 0 then r1 else remainingCoreSize r1 body;
      CJoin _ _ _ rhs body ->
        let { r1 = remainingCoreSize rest rhs } in
        if r1 < 0 then r1 else remainingCoreSize r1 body;
      CJoinRec _ defs body ->
        let { r1 = foldList rest (L.map (\((,,) _ _ rhs) -> rhs) defs) } in
        if r1 < 0 then r1 else remainingCoreSize r1 body;
      CJump _ args -> foldList rest args;
      CCase scrut _ _ alts ->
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
          CLam p _ body -> go (maxName acc p) body;
          CApp fn arg -> go (go acc fn) arg;
          CLet n _ rhs body -> go (go (maxName acc n) rhs) body;
          CLetRec defs body ->
            let {
              a1 = L.foldlStrict (\m ((,,) n _ rhs) -> go (maxName m n) rhs) acc defs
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
          CCase scrut mb _ alts ->
            let {
              a1 = go (maxMaybe acc mb) scrut
            } in L.foldlStrict (\m (CoreAlt pat body) -> go (maxPat m pat) body) a1 alts;
          _ -> acc
        })
  } in go 0 expr;

  freeCore :: CoreExpr -> Set XName;
  freeCore = free;

  freeCoreIds :: IntSet -> IntSet -> CoreExpr -> IntSet;
  freeCoreIds bound acc expr =
    seq acc
      (case expr of {
        CVar n ->
          if IS.member (X.nameId n) bound then acc else IS.insert (X.nameId n) acc;
        CLam p _ body ->
          freeCoreIds (IS.insert (X.nameId p) bound) acc body;
        CApp fn arg ->
          freeCoreIds bound (freeCoreIds bound acc fn) arg;
        CLet n _ rhs body ->
          freeCoreIds (IS.insert (X.nameId n) bound) (freeCoreIds bound acc rhs) body;
        CLetRec defs body ->
          let {
            inner = L.foldlStrict (\b ((,,) n _ _) -> IS.insert (X.nameId n) b) bound defs;
            a1 = L.foldlStrict (\m ((,,) _ _ rhs) -> freeCoreIds inner m rhs) acc defs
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
        CCase scrut mb _ alts ->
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

  coreLintWithReps :: IntMap RuntimeRep -> CoreExpr -> Either String ();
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

  dropJoinIds :: [] XName -> IntSet -> IntMap ((,) JoinKind ([] RuntimeRep)) -> (,) IntSet (IntMap ((,) JoinKind ([] RuntimeRep)));
  dropJoinIds names allJ activeJ =
    L.foldlStrict
      (\((,) a act) n ->
        let { k = X.nameId n } in (,) (IS.delete k a) (IM.delete k act))
      ((,) allJ activeJ) names;

  bindParamReps :: [] ((,) RuntimeRep XName) -> IntMap RuntimeRep -> IntMap RuntimeRep;
  bindParamReps params varReps =
    L.foldlStrict
      (\m ((,) rep n) -> IM.insert (X.nameId n) rep m)
      varReps
      params;

  bindPtrReps :: [] XName -> IntMap RuntimeRep -> IntMap RuntimeRep;
  bindPtrReps names varReps =
    L.foldlStrict (\m n -> IM.insert (X.nameId n) RepPtr m) varReps names;

  checkJumpArgRep :: IntMap RuntimeRep -> RuntimeRep -> CoreExpr -> Either String ();
  checkJumpArgRep varReps expected arg =
    case expected of {
      RepPtr -> Right ();
      RepInt ->
        case arg of {
          CDouble _ -> Left "CoreLint: RepInt jump argument cannot be CDouble";
          CBool _ -> Left "CoreLint: RepInt jump argument cannot be CBool";
          CString _ -> Left "CoreLint: RepInt jump argument cannot be CString";
          CLam _ _ _ -> Left "CoreLint: RepInt jump argument cannot be CLam";
          CCon _ -> Left "CoreLint: RepInt jump argument cannot be CCon";
          CVar n ->
            case IM.lookup (X.nameId n) varReps of {
              Just RepDouble -> Left ("CoreLint: RepDouble binder passed to RepInt jump slot: " ++ showInt (X.nameId n));
              Just RepBool -> Left ("CoreLint: RepBool binder passed to RepInt jump slot: " ++ showInt (X.nameId n));
              _ -> Right ()
            };
          _ -> Right ()
        };
      RepDouble ->
        case arg of {
          CInt _ -> Left "CoreLint: RepDouble jump argument cannot be CInt";
          CBool _ -> Left "CoreLint: RepDouble jump argument cannot be CBool";
          CString _ -> Left "CoreLint: RepDouble jump argument cannot be CString";
          CLam _ _ _ -> Left "CoreLint: RepDouble jump argument cannot be CLam";
          CCon _ -> Left "CoreLint: RepDouble jump argument cannot be CCon";
          CVar n ->
            case IM.lookup (X.nameId n) varReps of {
              Just RepInt -> Left ("CoreLint: RepInt binder passed to RepDouble jump slot: " ++ showInt (X.nameId n));
              Just RepBool -> Left ("CoreLint: RepBool binder passed to RepDouble jump slot: " ++ showInt (X.nameId n));
              _ -> Right ()
            };
          _ -> Right ()
        };
      RepBool ->
        case arg of {
          CInt _ -> Left "CoreLint: RepBool jump argument cannot be CInt";
          CDouble _ -> Left "CoreLint: RepBool jump argument cannot be CDouble";
          CString _ -> Left "CoreLint: RepBool jump argument cannot be CString";
          CLam _ _ _ -> Left "CoreLint: RepBool jump argument cannot be CLam";
          CCon _ -> Left "CoreLint: RepBool jump argument cannot be CCon";
          CVar n ->
            case IM.lookup (X.nameId n) varReps of {
              Just RepInt -> Left ("CoreLint: RepInt binder passed to RepBool jump slot: " ++ showInt (X.nameId n));
              Just RepDouble -> Left ("CoreLint: RepDouble binder passed to RepBool jump slot: " ++ showInt (X.nameId n));
              _ -> Right ()
            };
          _ -> Right ()
        }
    };

  lintExprWithReps :: IntMap RuntimeRep -> IntSet -> IntMap ((,) JoinKind ([] RuntimeRep)) -> JoinKind -> CoreExpr -> Either String ();
  lintExprWithReps varReps allJ activeJ ctx expr =
    case expr of {
      CVar n ->
        if IS.member (X.nameId n) allJ
        then Left ("CoreLint: escaping join point " ++ showInt (X.nameId n))
        else Right ();
      CInt _ -> Right ();
      CDouble _ -> Right ();
      CBool _ -> Right ();
      CString _ -> Right ();
      CPrim _ -> Right ();
      CCon _ -> Right ();
      CHole _ -> Right ();
      CLam p pRep body ->
        let { k = X.nameId p } in
        lintExprWithReps (IM.insert k pRep varReps) (IS.delete k allJ) IM.empty JoinPure body;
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
      CLet n rep rhs body ->
        case lintExprWithReps varReps allJ IM.empty JoinPure rhs of {
          Left err -> Left err;
          Right () ->
            let { k = X.nameId n } in
            lintExprWithReps (IM.insert k rep varReps) (IS.delete k allJ) (IM.delete k activeJ) ctx body
        };
      CLetRec defs body ->
        let {
          names = L.map (\((,,) n _ _) -> n) defs;
          varReps' = L.foldlStrict (\m ((,,) n rep _) -> IM.insert (X.nameId n) rep m) varReps defs
        } in
        case dropJoinIds names allJ activeJ of {
          (,) allJ' activeJ' ->
            case lintAll (\((,,) _ _ rhs) -> lintExprWithReps varReps' allJ' IM.empty JoinPure rhs) defs of {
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
      CCase scrut mb _ alts ->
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
      CApp _ _ ->
        case applications expr of {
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
          (,) (CPrim PSTBind) ((:) act ((:) (CLam x xRep next) [])) ->
            if eqJoinKind ctx JoinST
            then case lintExprWithReps varReps allJ IM.empty JoinST act of {
              Left err -> Left err;
              Right () ->
                let { k = X.nameId x } in
                lintExprWithReps (IM.insert k xRep varReps) (IS.delete k allJ) (IM.delete k activeJ) JoinST next
            } else lintAll (lintExprWithReps varReps allJ IM.empty JoinPure) ((:) act ((:) (CLam x xRep next) []));
          (,) (CPrim PIOBind) ((:) act ((:) (CLam x xRep next) [])) ->
            case lintExprWithReps varReps allJ IM.empty JoinPure act of {
              Left err -> Left err;
              Right () ->
                let {
                  k = X.nameId x;
                  nextActive =
                    if eqJoinKind ctx JoinIO && isDirectIOAction act
                    then IM.delete k activeJ
                    else IM.empty
                } in lintExprWithReps (IM.insert k xRep varReps) (IS.delete k allJ) nextActive JoinIO next
            };
          (,) fn args -> lintAll (lintExprWithReps varReps allJ IM.empty JoinPure) ((:) fn args)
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
      CLet _ _ _ body -> isDirectIOAction body;
      CLetRec _ body -> isDirectIOAction body;
      CCase _ _ _ alts -> L.all (\(CoreAlt _ b) -> isDirectIOAction b) alts;
      CApp _ _ ->
        case applications expr of {
          (,) (CPrim PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
            isDirectIOAction y && isDirectIOAction n;
          (,) (CPrim PIOBind) ((:) act ((:) (CLam _ _ next) [])) ->
            isDirectIOAction act && isDirectIOAction next;
          (,) (CPrim p) args -> isDirectIOPrimitive p (L.length args);
          _ -> False
        };
      CPrim p -> isDirectIOPrimitive p 0;
      _ -> False
    };

  -- Two-mode Direct-IO classification (pure CoreExpr, ZERO XType).
  -- DirectIOVal: every returning path executes direct-IO primitives / DirectIOVal
  --   callees and returns the resulting value a (boxed via NATIVE_IO_VALUE).
  --   Stack-safe: no non-tail recursion cycles and all tail cycles have equal
  --   arity (musttail O(1) stack).
  -- DirectIOAct: executes leading direct-IO steps inline and returns the tail
  --   IO a action (CPS next, IOError, Catch, Async, file IO) to mlf_run's
  --   NATIVE_IO trampoline without touching the IO exception stack.
  data DirectIOMode = DirectIOVal | DirectIOAct;

  eqDirectIOMode :: DirectIOMode -> DirectIOMode -> Bool;
  eqDirectIOMode a b =
    case (,) a b of {
      (,) DirectIOVal DirectIOVal -> True;
      (,) DirectIOAct DirectIOAct -> True;
      _ -> False
    };

  shadowIfTracked :: forall a. IntMap a -> IntSet -> XName -> IntSet;
  shadowIfTracked tracked sh name =
    let { nid = X.nameId name } in
    if IM.member nid tracked then IS.insert nid sh else sh;

  shadowPatIfTracked :: forall a. IntMap a -> IntSet -> Maybe XName -> XPattern -> IntSet;
  shadowPatIfTracked tracked sh0 mb pat =
    let {
      sh1 = case mb of { Nothing -> sh0; Just m -> shadowIfTracked tracked sh0 m }
    } in L.foldlStrict (shadowIfTracked tracked) sh1 (X.patternNames pat);

  -- O(1)-stack iterative check whether expr is a pure Direct-IO value action
  -- under the given DirectIO worker map (nameId -> (paramArity, mode)).
  isDirectIOActionWith :: IntMap ((,) Int DirectIOMode) -> CoreExpr -> Bool;
  isDirectIOActionWith ioModes root =
    let {
      go todo =
        case todo of {
          [] -> True;
          (:) ((,,) sh joins expr) rest ->
            case expr of {
              CLet n _ _ body ->
                let { sh' = shadowIfTracked ioModes sh n } in
                seq sh' (go ((:) ((,,) sh' joins body) rest));
              CLetRec defs body ->
                let {
                  sh' = L.foldlStrict (\s ((,,) n _ _) -> shadowIfTracked ioModes s n) sh defs
                } in seq sh' (go ((:) ((,,) sh' joins body) rest));
              CJoin kind j params rhs body ->
                if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure then
                  let {
                    joins' = IS.insert (X.nameId j) joins;
                    shRhs = L.foldlStrict (\s ((,) _ p) -> shadowIfTracked ioModes s p) sh params
                  } in seq joins' (seq shRhs
                    (go ((:) ((,,) shRhs joins rhs) ((:) ((,,) sh joins' body) rest))))
                else False;
              CJoinRec kind defs body ->
                if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure then
                  let {
                    joins' = L.foldlStrict (\s ((,,) j _ _) -> IS.insert (X.nameId j) s) joins defs;
                    nextTodo =
                      L.foldlStrict
                        (\w ((,,) _ params rhs) ->
                           let { shRhs = L.foldlStrict (\s ((,) _ p) -> shadowIfTracked ioModes s p) sh params } in
                           seq shRhs ((:) ((,,) shRhs joins' rhs) w))
                        ((:) ((,,) sh joins' body) rest)
                        defs
                  } in seq joins' (go nextTodo)
                else False;
              CJump j _ ->
                if IS.member (X.nameId j) joins then go rest else False;
              CCase _ mb _ alts ->
                if L.null alts then False
                else let {
                  nextTodo =
                    L.foldlStrict
                      (\w (CoreAlt pat b) ->
                         let { sh' = shadowPatIfTracked ioModes sh mb pat } in
                         seq sh' ((:) ((,,) sh' joins b) w))
                      rest
                      alts
                } in go nextTodo;
              CPrim p ->
                if isDirectIOPrimitive p 0 then go rest else False;
              CApp _ _ ->
                case applications expr of {
                  (,) (CPrim PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
                    go ((:) ((,,) sh joins y) ((:) ((,,) sh joins n) rest));
                  (,) (CPrim PSeq) ((:) _ ((:) next [])) ->
                    go ((:) ((,,) sh joins next) rest);
                  (,) (CPrim PIOBind) ((:) act ((:) (CLam x _ next) [])) ->
                    let { sh' = shadowIfTracked ioModes sh x } in
                    seq sh' (go ((:) ((,,) sh IS.empty act) ((:) ((,,) sh' joins next) rest)));
                  (,) (CPrim p) args ->
                    if isDirectIOPrimitive p (L.length args) then go rest else False;
                  (,) (CVar fn) args ->
                    let { fid = X.nameId fn } in
                    if IS.member fid sh then False
                    else case IM.lookup fid ioModes of {
                      Just ((,) arity DirectIOVal) ->
                        if L.length args == arity then go rest else False;
                      _ -> False
                    };
                  _ -> False
                };
              _ -> False
            }
        }
    } in go ((:) ((,,) IS.empty IS.empty root) []);

  data ValSummary = ValSummary Bool Int IntSet IntSet;
  data ActSummary = ActSummary Bool IntSet;

  -- Primitives that definitely return a non-IO pure/ST value (never IO a).
  isNonIOPrimitive :: Primitive -> Bool;
  isNonIOPrimitive p =
    case p of {
      PAddInt -> True; PSubInt -> True; PMulInt -> True; PQuotInt -> True; PRemInt -> True;
      PEqInt -> True; PLtInt -> True; PUnsignedLtInt -> True;
      PAndInt -> True; POrInt -> True; PXorInt -> True;
      PShiftLInt -> True; PShiftRInt -> True; PUnsignedShiftRInt -> True;
      PCountLeadingZerosInt -> True; PCountTrailingZerosInt -> True; PPopCountInt -> True;
      PAddDouble -> True; PSubDouble -> True; PMulDouble -> True; PDivDouble -> True;
      PSqrtDouble -> True; PEqDouble -> True; PLtDouble -> True;
      PIntToDouble -> True; PFormatDouble -> True; PReadDouble -> True;
      PDoubleToBits -> True; PDoubleFromBits -> True;
      PShowInt -> True; PReadInt -> True; PConcatString -> True; PEqString -> True;
      PStringLength -> True; PStringUtf8Length -> True; PStringCodeAt -> True;
      PStringSlice -> True; PStringFromCode -> True; PCompareString -> True;
      PConcatStringList -> True; PPackStringFields -> True;
      PTextToChars -> True; PTextFromChars -> True; PCharCode -> True; PCharFromCode -> True;
      PIntToInteger -> True; PIntegerToInt -> True; PAddInteger -> True; PSubInteger -> True;
      PMulInteger -> True; PQuotInteger -> True; PRemInteger -> True; PEqInteger -> True;
      PLtInteger -> True; PShowInteger -> True; PReadInteger -> True; PIntegerToDouble -> True;
      PSTReturn -> True; PSTBind -> True; PNewSTArray -> True; PReadSTArray -> True;
      PWriteSTArray -> True; PLengthSTArray -> True; PFreezeSTArray -> True;
      PIOErrorString -> True; PEmptyCallStack -> True; PPushCallStack -> True;
      PPrettyCallStack -> True;
      _ -> False
    };

  -- Analyze local workers into DirectIOVal / DirectIOAct purely from CoreExpr
  -- (zero XType, strictly O(1) compile-time stack).
  -- Each worker tuple is (nameId, paramArity, totalArity, functionBody).
  analyzeDirectIOWorkers :: [] ((,,,) Int Int Int CoreExpr) -> IntMap DirectIOMode;
  analyzeDirectIOWorkers workers =
    let {
      localArities =
        L.foldlStrict
          (\m ((,,,) wid pArity tArity _) ->
             let { next = IM.insert wid ((,) pArity tArity) m } in seq next next)
          IM.empty
          workers;
      trackedIds = IM.map (\_ -> ()) localArities;
      -- Phase 1: single O(1)-stack walk per worker to build ValSummary.
      scanVal tArity root =
        let {
          go concrete tDeps ntDeps todo =
            case todo of {
              [] -> Just (ValSummary concrete tArity tDeps ntDeps);
              (:) ((,,,) inTail sh joins expr) rest ->
                case expr of {
                  CLet n _ _ body ->
                    let { sh' = shadowIfTracked trackedIds sh n } in
                    seq sh' (go concrete tDeps ntDeps ((:) ((,,,) inTail sh' joins body) rest));
                  CLetRec defs body ->
                    let {
                      sh' = L.foldlStrict (\s ((,,) n _ _) -> shadowIfTracked trackedIds s n) sh defs
                    } in seq sh' (go concrete tDeps ntDeps ((:) ((,,,) inTail sh' joins body) rest));
                  CJoin kind j params rhs body ->
                    if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure then
                      let {
                        joins' = IS.insert (X.nameId j) joins;
                        shRhs = L.foldlStrict (\s ((,) _ p) -> shadowIfTracked trackedIds s p) sh params
                      } in seq joins' (seq shRhs
                        (go concrete tDeps ntDeps
                          ((:) ((,,,) inTail shRhs joins rhs) ((:) ((,,,) inTail sh joins' body) rest))))
                    else Nothing;
                  CJoinRec kind defs body ->
                    if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure then
                      let {
                        joins' = L.foldlStrict (\s ((,,) j _ _) -> IS.insert (X.nameId j) s) joins defs;
                        nextTodo =
                          L.foldlStrict
                            (\w ((,,) _ params rhs) ->
                               let { shRhs = L.foldlStrict (\s ((,) _ p) -> shadowIfTracked trackedIds s p) sh params } in
                               seq shRhs ((:) ((,,,) inTail shRhs joins' rhs) w))
                            ((:) ((,,,) inTail sh joins' body) rest)
                            defs
                      } in seq joins' (go concrete tDeps ntDeps nextTodo)
                    else Nothing;
                  CJump j _ ->
                    if IS.member (X.nameId j) joins then go concrete tDeps ntDeps rest else Nothing;
                  CCase _ mb _ alts ->
                    if L.null alts then Nothing
                    else let {
                      nextTodo =
                        L.foldlStrict
                          (\w (CoreAlt pat b) ->
                             let { sh' = shadowPatIfTracked trackedIds sh mb pat } in
                             seq sh' ((:) ((,,,) inTail sh' joins b) w))
                          rest
                          alts
                    } in go concrete tDeps ntDeps nextTodo;
                  CPrim p ->
                    if isDirectIOPrimitive p 0 then go True tDeps ntDeps rest else Nothing;
                  CApp _ _ ->
                    case applications expr of {
                      (,) (CPrim PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
                        go concrete tDeps ntDeps
                          ((:) ((,,,) inTail sh joins y) ((:) ((,,,) inTail sh joins n) rest));
                      (,) (CPrim PSeq) ((:) _ ((:) next [])) ->
                        go concrete tDeps ntDeps ((:) ((,,,) inTail sh joins next) rest);
                      (,) (CPrim PIOBind) ((:) act ((:) (CLam x _ next) [])) ->
                        let { sh' = shadowIfTracked trackedIds sh x } in
                        seq sh' (go concrete tDeps ntDeps
                          ((:) ((,,,) False sh IS.empty act) ((:) ((,,,) inTail sh' joins next) rest)));
                      (,) (CPrim p) args ->
                        if isDirectIOPrimitive p (L.length args)
                        then go True tDeps ntDeps rest
                        else Nothing;
                      (,) (CVar fn) args ->
                        let { fid = X.nameId fn; nArgs = L.length args } in
                        if IS.member fid sh then Nothing
                        else case IM.lookup fid localArities of {
                          Just ((,) pArity _) ->
                            if nArgs == pArity then
                              if inTail then
                                let { tDeps' = IS.insert fid tDeps } in
                                seq tDeps' (go concrete tDeps' ntDeps rest)
                              else
                                let { ntDeps' = IS.insert fid ntDeps } in
                                seq ntDeps' (go concrete tDeps ntDeps' rest)
                            else Nothing;
                          Nothing -> Nothing
                        };
                      _ -> Nothing
                    };
                  _ -> Nothing
                }
            }
        } in go False IS.empty IS.empty ((:) ((,,,) True IS.empty IS.empty root) []);
      rawVals =
        L.foldlStrict
          (\m ((,,,) wid _ tArity body) ->
             case scanVal tArity body of {
               Nothing -> m;
               Just summary -> let { next = IM.insert wid summary m } in seq next next
             })
          IM.empty
          workers;
      -- Closure filter: drop workers whose callees are no longer in live.
      closeVals live =
        let {
          keep (ValSummary _ _ tDeps ntDeps) =
            L.all (\d -> IM.member d live) (IS.toList tDeps) &&
            L.all (\d -> IM.member d live) (IS.toList ntDeps);
          next = IM.filter keep live
        } in if IM.size next == IM.size live then live else closeVals next;
      closedVals0 = closeVals rawVals;
      -- Productivity filter: keep only workers that reach a concrete direct-IO primitive
      -- (excludes pure infinite loops `loop x = loop x`).
      prodFilter live =
        let {
          seedProd =
            L.foldlStrict
              (\s ((,) wid (ValSummary concrete _ _ _)) ->
                 if concrete then let { next = IS.insert wid s } in seq next next else s)
              IS.empty
              (IM.toList live);
          grow prod =
            let {
              next =
                L.foldlStrict
                  (\s ((,) wid (ValSummary _ _ tDeps ntDeps)) ->
                     if IS.member wid s then s
                     else if L.any (\d -> IS.member d s) (IS.toList tDeps) ||
                             L.any (\d -> IS.member d s) (IS.toList ntDeps)
                     then let { s' = IS.insert wid s } in seq s' s'
                     else s)
                  prod
                  (IM.toList live)
            } in if IS.size next == IS.size prod then prod else grow next;
          good = grow seedProd
        } in IM.filterWithKey (\wid _ -> IS.member wid good) live;
      prodVals = closeVals (prodFilter closedVals0);
      -- Stack-safety filter (#184 O(1) C stack theorem):
      -- Drop any worker participating in a cycle with a non-tail call or unequal-arity
      -- tail call (it will be safely handled as DirectIOAct via mlf_run continuations).
      canReach live start target =
        let {
          bfs seen queue =
            case queue of {
              [] -> False;
              (:) cur rest ->
                if cur == target then True
                else if IS.member cur seen then bfs seen rest
                else let { seen' = IS.insert cur seen } in
                  case IM.lookup cur live of {
                    Nothing -> seq seen' (bfs seen' rest);
                    Just (ValSummary _ _ tDeps ntDeps) ->
                      let {
                        q1 = L.foldlStrict (\q d -> (:) d q) rest (IS.toList tDeps);
                        q2 = L.foldlStrict (\q d -> (:) d q) q1 (IS.toList ntDeps)
                      } in seq seen' (bfs seen' q2)
                  }
            }
        } in bfs IS.empty ((:) start []);
      isStackUnsafe live wid (ValSummary _ tArity tDeps ntDeps) =
        let {
          badNonTail = L.any (\d -> canReach live d wid) (IS.toList ntDeps);
          badTail =
            L.any
              (\d ->
                 case IM.lookup d live of {
                   Just (ValSummary _ dArity _ _) -> dArity /= tArity && canReach live d wid;
                   Nothing -> False
                 })
              (IS.toList tDeps)
        } in badNonTail || badTail;
      stackSafeFilter live =
        let {
          next = IM.filterWithKey (\wid s -> L.not (isStackUnsafe live wid s)) live
        } in if IM.size next == IM.size live then live
             else stackSafeFilter (closeVals (prodFilter next));
      liveVals = stackSafeFilter prodVals;
      -- Local DirectIOVal map for Phase 2 (DirectIOAct).
      localValModes =
        IM.mapWithKey
          (\wid _ ->
             case IM.lookup wid localArities of {
               Just ((,) pArity _) -> (,) pArity DirectIOVal;
               Nothing -> (,) 0 DirectIOVal
             })
          liveVals;
      -- Phase 2: single O(1)-stack walk per remaining worker for DirectIOAct.
      scanAct root =
        let {
          go hasDirect actDeps todo =
            case todo of {
              [] -> Just (ActSummary hasDirect actDeps);
              (:) ((,,) sh joins expr) rest ->
                case expr of {
                  CInt _ -> Nothing;
                  CDouble _ -> Nothing;
                  CBool _ -> Nothing;
                  CString _ -> Nothing;
                  CCon _ -> Nothing;
                  CLam _ _ _ -> Nothing;
                  CHole _ -> Nothing;
                  CLet n _ _ body ->
                    let { sh' = shadowIfTracked trackedIds sh n } in
                    seq sh' (go hasDirect actDeps ((:) ((,,) sh' joins body) rest));
                  CLetRec defs body ->
                    let {
                      sh' = L.foldlStrict (\s ((,,) n _ _) -> shadowIfTracked trackedIds s n) sh defs
                    } in seq sh' (go hasDirect actDeps ((:) ((,,) sh' joins body) rest));
                  CJoin kind j params rhs body ->
                    if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure then
                      let {
                        hasDirect' = hasDirect || eqJoinKind kind JoinIO;
                        joins' = IS.insert (X.nameId j) joins;
                        shRhs = L.foldlStrict (\s ((,) _ p) -> shadowIfTracked trackedIds s p) sh params
                      } in seq hasDirect' (seq joins' (seq shRhs
                        (go hasDirect' actDeps
                          ((:) ((,,) shRhs joins rhs) ((:) ((,,) sh joins' body) rest)))))
                    else Nothing;
                  CJoinRec kind defs body ->
                    if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure then
                      let {
                        hasDirect' = hasDirect || eqJoinKind kind JoinIO;
                        joins' = L.foldlStrict (\s ((,,) j _ _) -> IS.insert (X.nameId j) s) joins defs;
                        nextTodo =
                          L.foldlStrict
                            (\w ((,,) _ params rhs) ->
                               let { shRhs = L.foldlStrict (\s ((,) _ p) -> shadowIfTracked trackedIds s p) sh params } in
                               seq shRhs ((:) ((,,) shRhs joins' rhs) w))
                            ((:) ((,,) sh joins' body) rest)
                            defs
                      } in seq hasDirect' (seq joins' (go hasDirect' actDeps nextTodo))
                    else Nothing;
                  CJump j _ ->
                    if IS.member (X.nameId j) joins then go hasDirect actDeps rest else Nothing;
                  CCase _ mb _ alts ->
                    if L.null alts then Nothing
                    else let {
                      nextTodo =
                        L.foldlStrict
                          (\w (CoreAlt pat b) ->
                             let { sh' = shadowPatIfTracked trackedIds sh mb pat } in
                             seq sh' ((:) ((,,) sh' joins b) w))
                          rest
                          alts
                    } in go hasDirect actDeps nextTodo;
                  CPrim p ->
                    if isNonIOPrimitive p then Nothing
                    else if isDirectIOPrimitive p 0 then go True actDeps rest
                    else go hasDirect actDeps rest;
                  CVar _ ->
                    -- Opaque IO variable tail (e.g., passed-in IO action).
                    go hasDirect actDeps rest;
                  CApp _ _ ->
                    case applications expr of {
                      (,) (CCon _) _ -> Nothing;
                      (,) (CInt _) _ -> Nothing;
                      (,) (CDouble _) _ -> Nothing;
                      (,) (CBool _) _ -> Nothing;
                      (,) (CString _) _ -> Nothing;
                      (,) (CPrim PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
                        go hasDirect actDeps ((:) ((,,) sh joins y) ((:) ((,,) sh joins n) rest));
                      (,) (CPrim PSeq) ((:) _ ((:) next [])) ->
                        go hasDirect actDeps ((:) ((,,) sh joins next) rest);
                      (,) (CPrim PIOBind) ((:) act ((:) (CLam x _ next) [])) ->
                        if isDirectIOActionWith localValModes act then
                          let { sh' = shadowIfTracked trackedIds sh x } in
                          seq sh' (go True actDeps ((:) ((,,) sh' joins next) rest))
                        else
                          -- Non-direct LHS blocks leading inline execution; valid IO tail
                          -- (handed to mlf_run via emitIOBindCore), do not count as direct step.
                          go hasDirect actDeps rest;
                      (,) (CPrim PIOReturn) ((:) _ []) ->
                        go hasDirect actDeps rest;
                      (,) (CPrim p) args ->
                        if isNonIOPrimitive p then Nothing
                        else if isDirectIOPrimitive p (L.length args) then go True actDeps rest
                        else go hasDirect actDeps rest;
                      (,) (CVar fn) args ->
                        let { fid = X.nameId fn; nArgs = L.length args } in
                        if IS.member fid sh then go hasDirect actDeps rest
                        else case IM.lookup fid localValModes of {
                          Just ((,) pArity _) ->
                            if nArgs == pArity then go True actDeps rest
                            else go hasDirect actDeps rest;
                          Nothing ->
                            case IM.lookup fid localArities of {
                              Just ((,) pArity _) ->
                                if nArgs == pArity then
                                  let { actDeps' = IS.insert fid actDeps } in
                                  seq actDeps' (go hasDirect actDeps' rest)
                                else go hasDirect actDeps rest;
                              Nothing -> go hasDirect actDeps rest
                            }
                        };
                      _ -> go hasDirect actDeps rest
                    }
                }
            }
        } in go False IS.empty ((:) ((,,) IS.empty IS.empty root) []);
      rawActs =
        L.foldlStrict
          (\m ((,,,) wid _ _ body) ->
             if IM.member wid liveVals then m
             else case scanAct body of {
               Nothing -> m;
               Just summary -> let { next = IM.insert wid summary m } in seq next next
             })
          IM.empty
          workers;
      seedActs =
        L.foldlStrict
          (\s ((,) wid (ActSummary hasDirect _)) ->
             if hasDirect then let { next = IS.insert wid s } in seq next next else s)
          IS.empty
          (IM.toList rawActs);
      growActs live =
        let {
          next =
            L.foldlStrict
              (\s ((,) wid (ActSummary _ actDeps)) ->
                 if IS.member wid s then s
                 else if L.any (\d -> IS.member d s) (IS.toList actDeps)
                 then let { s' = IS.insert wid s } in seq s' s'
                 else s)
              live
              (IM.toList rawActs)
        } in if IS.size next == IS.size live then live else growActs next;
      liveActs = growActs seedActs;
      valModes = IM.map (\_ -> DirectIOVal) liveVals;
      actModes =
        L.foldlStrict
          (\m wid -> let { next = IM.insert wid DirectIOAct m } in seq next next)
          IM.empty
          (IS.toList liveActs)
    } in IM.union valModes actModes;

  containsDirectIOBind :: CoreExpr -> Bool;
  containsDirectIOBind expr =
    case expr of {
      CApp (CApp (CPrim PIOBind) act) (CLam _ _ next) ->
        isDirectIOAction act || containsDirectIOBind next;
      CApp fn arg -> containsDirectIOBind fn || containsDirectIOBind arg;
      CLam _ _ body -> containsDirectIOBind body;
      CLet _ _ rhs body -> containsDirectIOBind rhs || containsDirectIOBind body;
      CLetRec defs body -> L.any (\((,,) _ _ rhs) -> containsDirectIOBind rhs) defs || containsDirectIOBind body;
      CJoin _ _ _ rhs body -> containsDirectIOBind rhs || containsDirectIOBind body;
      CJoinRec _ defs body -> L.any (\((,,) _ _ rhs) -> containsDirectIOBind rhs) defs || containsDirectIOBind body;
      CJump _ args -> L.any containsDirectIOBind args;
      CCase scrut _ _ alts -> containsDirectIOBind scrut || L.any (\(CoreAlt _ b) -> containsDirectIOBind b) alts;
      _ -> False
    };

  -- Local mutable ST array primitives that actually benefit from Direct-ST lowering
  -- (avoiding heap-allocated ST_BIND / READ_ST_ARRAY / WRITE_ST_ARRAY thunks).
  isSTArrayPrimitive :: Primitive -> Int -> Bool;
  isSTArrayPrimitive p arity =
    case p of {
      PNewSTArray -> arity == 2;
      PReadSTArray -> arity == 2;
      PWriteSTArray -> arity == 3;
      PLengthSTArray -> arity == 1;
      PFreezeSTArray -> arity == 1;
      _ -> False
    };

  -- Direct-executable leaf ST primitives (excluding PSTBind which is handled structurally,
  -- and excluding PRunST / PSTToIO which return non-ST values).
  isDirectSTPrimitive :: Primitive -> Int -> Bool;
  isDirectSTPrimitive p arity =
    case p of {
      PSTReturn -> arity == 1;
      _ -> isSTArrayPrimitive p arity
    };

  -- Fast O(1)-stack, zero-map pre-check: does a worker's ST control spine contain
  -- any concrete ST primitive (PSTBind / isDirectSTPrimitive)?
  -- Enables O(1) skip of analyzeDirectSTWorkers on 0-ST crates without building
  -- localArities / trackedIds / rawST maps.
  hasConcreteSTSpine :: CoreExpr -> Bool;
  hasConcreteSTSpine root =
    let {
      go todo =
        case todo of {
          [] -> False;
          (:) expr rest ->
            case expr of {
              CLet _ _ _ body -> go ((:) body rest);
              CLetRec _ body -> go ((:) body rest);
              CJoin kind _ _ rhs body ->
                if eqJoinKind kind JoinST || eqJoinKind kind JoinPure
                then go ((:) rhs ((:) body rest))
                else go rest;
              CJoinRec kind defs body ->
                if eqJoinKind kind JoinST || eqJoinKind kind JoinPure
                then go (L.foldlStrict (\w ((,,) _ _ rhs) -> (:) rhs w) ((:) body rest) defs)
                else go rest;
              CCase _ _ _ alts ->
                go (L.foldlStrict (\w (CoreAlt _ b) -> (:) b w) rest alts);
              CPrim p ->
                if isDirectSTPrimitive p 0 then True else go rest;
              CApp _ _ ->
                case applications expr of {
                  (,) (CPrim PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
                    go ((:) y ((:) n rest));
                  (,) (CPrim PSeq) ((:) _ ((:) next [])) ->
                    go ((:) next rest);
                  (,) (CPrim PSTBind) ((:) _ ((:) _ [])) -> True;
                  (,) (CPrim p) args ->
                    if isDirectSTPrimitive p (L.length args) then True else go rest;
                  _ -> go rest
                };
              _ -> go rest
            }
        }
    } in go ((:) root []);

  -- Two-mode Direct-ST classification (pure CoreExpr, ZERO XType, O(1) compile-time stack):
  -- DirectSTSafe: guaranteed O(1) C stack without fuel checks (no opaque ST calls, no non-tail
  --   or unequal-arity tail recursion cycles).
  -- DirectSTFuel: valid ST worker with non-tail recursion or opaque ST calls that reaches >= 1
  --   local mutable ST array primitive (PNewSTArray/PReadSTArray/PWriteSTArray/PLengthSTArray/
  --   PFreezeSTArray) within its own body or transitive local Direct-ST call graph; runs natively
  --   with fuel + NATIVE_ST boxed entry and falls back to @mlf.st.boxed.<id> on fuel exhaustion
  --   or run_st re-entry cap.
  data DirectSTMode = DirectSTSafe | DirectSTFuel;

  eqDirectSTMode :: DirectSTMode -> DirectSTMode -> Bool;
  eqDirectSTMode a b =
    case (,) a b of {
      (,) DirectSTSafe DirectSTSafe -> True;
      (,) DirectSTFuel DirectSTFuel -> True;
      _ -> False
    };

  -- STSummary hasConcrete hasArray totalArity hasOpaque tailDeps nonTailDeps
  data STSummary = STSummary Bool Bool Int Bool IntSet IntSet;

  -- Analyze local workers into DirectSTSafe / DirectSTFuel purely from CoreExpr
  -- (zero XType, strictly O(1) compile-time stack).
  -- Each worker tuple is (nameId, paramArity, totalArity, functionBody).
  analyzeDirectSTWorkers :: [] ((,,,) Int Int Int CoreExpr) -> IntMap DirectSTMode;
  analyzeDirectSTWorkers workers =
    if L.not (L.any (\((,,,) _ _ _ body) -> hasConcreteSTSpine body) workers)
    then IM.empty
    else let {
      localArities =
        L.foldlStrict
          (\m ((,,,) wid pArity tArity _) ->
             let { next = IM.insert wid ((,) pArity tArity) m } in seq next next)
          IM.empty
          workers;
      trackedIds = IM.map (\_ -> ()) localArities;
      scanST tArity root =
        let {
          go concrete hasArray hasOpaque tDeps ntDeps todo =
            case todo of {
              [] ->
                if concrete || L.not (IS.null tDeps) || L.not (IS.null ntDeps)
                then Just (STSummary concrete hasArray tArity hasOpaque tDeps ntDeps)
                else Nothing;
              (:) ((,,,) inTail sh joins expr) rest ->
                case expr of {
                  CInt _ -> Nothing;
                  CDouble _ -> Nothing;
                  CBool _ -> Nothing;
                  CString _ -> Nothing;
                  CCon _ -> Nothing;
                  CLam _ _ _ -> Nothing;
                  CHole _ -> Nothing;
                  CLet n _ _ body ->
                    let { sh' = shadowIfTracked trackedIds sh n } in
                    seq sh' (go concrete hasArray hasOpaque tDeps ntDeps ((:) ((,,,) inTail sh' joins body) rest));
                  CLetRec defs body ->
                    let {
                      sh' = L.foldlStrict (\s ((,,) n _ _) -> shadowIfTracked trackedIds s n) sh defs
                    } in seq sh' (go concrete hasArray hasOpaque tDeps ntDeps ((:) ((,,,) inTail sh' joins body) rest));
                  CJoin kind j params rhs body ->
                    if eqJoinKind kind JoinST || eqJoinKind kind JoinPure then
                      let {
                        joins' = IS.insert (X.nameId j) joins;
                        shRhs = L.foldlStrict (\s ((,) _ p) -> shadowIfTracked trackedIds s p) sh params
                      } in seq joins' (seq shRhs
                        (go concrete hasArray hasOpaque tDeps ntDeps
                          ((:) ((,,,) inTail shRhs joins rhs) ((:) ((,,,) inTail sh joins' body) rest))))
                    else Nothing;
                  CJoinRec kind defs body ->
                    if eqJoinKind kind JoinST || eqJoinKind kind JoinPure then
                      let {
                        joins' = L.foldlStrict (\s ((,,) j _ _) -> IS.insert (X.nameId j) s) joins defs;
                        nextTodo =
                          L.foldlStrict
                            (\w ((,,) _ params rhs) ->
                               let { shRhs = L.foldlStrict (\s ((,) _ p) -> shadowIfTracked trackedIds s p) sh params } in
                               seq shRhs ((:) ((,,,) inTail shRhs joins' rhs) w))
                            ((:) ((,,,) inTail sh joins' body) rest)
                            defs
                      } in seq joins' (go concrete hasArray hasOpaque tDeps ntDeps nextTodo)
                    else Nothing;
                  CJump j _ ->
                    if IS.member (X.nameId j) joins then go concrete hasArray hasOpaque tDeps ntDeps rest else Nothing;
                  CCase _ mb _ alts ->
                    if L.null alts then Nothing
                    else let {
                      nextTodo =
                        L.foldlStrict
                          (\w (CoreAlt pat b) ->
                             let { sh' = shadowPatIfTracked trackedIds sh mb pat } in
                             seq sh' ((:) ((,,,) inTail sh' joins b) w))
                          rest
                          alts
                    } in go concrete hasArray hasOpaque tDeps ntDeps nextTodo;
                  CPrim p ->
                    if isDirectSTPrimitive p 0 then
                      let { arr' = hasArray || isSTArrayPrimitive p 0 } in
                      seq arr' (go True arr' hasOpaque tDeps ntDeps rest)
                    else Nothing;
                  CVar v ->
                    let { vid = X.nameId v } in
                    if IS.notMember vid sh && IM.member vid localArities
                    then Nothing
                    else go concrete hasArray True tDeps ntDeps rest;
                  CApp _ _ ->
                    case applications expr of {
                      (,) (CCon _) _ -> Nothing;
                      (,) (CInt _) _ -> Nothing;
                      (,) (CDouble _) _ -> Nothing;
                      (,) (CBool _) _ -> Nothing;
                      (,) (CString _) _ -> Nothing;
                      (,) (CHole _) _ -> Nothing;
                      (,) (CPrim PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
                        go concrete hasArray hasOpaque tDeps ntDeps
                          ((:) ((,,,) inTail sh joins y) ((:) ((,,,) inTail sh joins n) rest));
                      (,) (CPrim PSeq) ((:) _ ((:) next [])) ->
                        go concrete hasArray hasOpaque tDeps ntDeps ((:) ((,,,) inTail sh joins next) rest);
                      (,) (CPrim PPanic) ((:) _ []) ->
                        go concrete hasArray hasOpaque tDeps ntDeps rest;
                      (,) (CPrim PSTBind) ((:) act ((:) contExpr [])) ->
                        let {
                          lhsItem = (,,,) False sh IS.empty act;
                          peelCont shC cExpr =
                            case cExpr of {
                              CLet n _ _ inner ->
                                let { shC' = shadowIfTracked trackedIds shC n } in
                                seq shC' (peelCont shC' inner);
                              CLetRec defs inner ->
                                let { shC' = L.foldlStrict (\s ((,,) n _ _) -> shadowIfTracked trackedIds s n) shC defs } in
                                seq shC' (peelCont shC' inner);
                              CLam x _ next ->
                                let { sh' = shadowIfTracked trackedIds shC x } in
                                seq sh' (go True hasArray hasOpaque tDeps ntDeps
                                  ((:) lhsItem ((:) ((,,,) inTail sh' joins next) rest)));
                              _ ->
                                case applications cExpr of {
                                  (,) (CVar fn) cArgs ->
                                    let { fid = X.nameId fn; nArgs = L.length cArgs + 1 } in
                                    if IS.notMember fid shC then
                                      case IM.lookup fid localArities of {
                                        Just ((,) pArity _) ->
                                          if nArgs == pArity then
                                            if inTail then
                                              let { tDeps' = IS.insert fid tDeps } in
                                              seq tDeps' (go True hasArray hasOpaque tDeps' ntDeps ((:) lhsItem rest))
                                            else
                                              let { ntDeps' = IS.insert fid ntDeps } in
                                              seq ntDeps' (go True hasArray hasOpaque tDeps ntDeps' ((:) lhsItem rest))
                                          else go True hasArray True tDeps ntDeps ((:) lhsItem rest);
                                        Nothing -> go True hasArray True tDeps ntDeps ((:) lhsItem rest)
                                      }
                                    else go True hasArray True tDeps ntDeps ((:) lhsItem rest);
                                  _ -> go True hasArray True tDeps ntDeps ((:) lhsItem rest)
                                }
                            }
                        } in peelCont sh contExpr;
                      (,) (CPrim p) args ->
                        let { nArgs = L.length args } in
                        if isDirectSTPrimitive p nArgs then
                          let { arr' = hasArray || isSTArrayPrimitive p nArgs } in
                          seq arr' (go True arr' hasOpaque tDeps ntDeps rest)
                        else Nothing;
                      (,) (CVar fn) args ->
                        let { fid = X.nameId fn; nArgs = L.length args } in
                        if IS.member fid sh then go concrete hasArray True tDeps ntDeps rest
                        else case IM.lookup fid localArities of {
                          Just ((,) pArity _) ->
                            if nArgs == pArity then
                              if inTail then
                                let { tDeps' = IS.insert fid tDeps } in
                                seq tDeps' (go concrete hasArray hasOpaque tDeps' ntDeps rest)
                              else
                                let { ntDeps' = IS.insert fid ntDeps } in
                                seq ntDeps' (go concrete hasArray hasOpaque tDeps ntDeps' rest)
                            else if nArgs < pArity then Nothing
                            else go concrete hasArray True tDeps ntDeps rest;
                          Nothing -> go concrete hasArray True tDeps ntDeps rest
                        };
                      _ -> go concrete hasArray True tDeps ntDeps rest
                    }
                }
            }
        } in go False False False IS.empty IS.empty ((:) ((,,,) True IS.empty IS.empty root) []);
      rawScan =
        L.foldlStrict
          (\((,) m found) ((,,,) wid _ tArity body) ->
             case scanST tArity body of {
               Nothing -> (,) m found;
               Just summary@(STSummary concrete _ _ _ _ _) ->
                 let { next = IM.insert wid summary m; found' = found || concrete } in
                 seq next (seq found' ((,) next found'))
             })
          ((,) IM.empty False)
          workers;
      rawST = L.fst rawScan;
      anyConcrete = L.snd rawScan;
      closeST live =
        let {
          keep (STSummary _ _ _ _ tDeps ntDeps) =
            L.all (\d -> IM.member d live) (IS.toList tDeps) &&
            L.all (\d -> IM.member d live) (IS.toList ntDeps);
          next = IM.filter keep live
        } in if IM.size next == IM.size live then live else closeST next;
      prodFilterST live =
        let {
          liveList = IM.toList live;
          seedProd =
            L.foldlStrict
              (\s ((,) wid (STSummary concrete _ _ _ _ _)) ->
                 if concrete then let { next = IS.insert wid s } in seq next next else s)
              IS.empty
              liveList;
          grow prod =
            let {
              next =
                L.foldlStrict
                  (\s ((,) wid (STSummary _ _ _ _ tDeps ntDeps)) ->
                     if IS.member wid s then s
                     else if L.any (\d -> IS.member d s) (IS.toList tDeps) ||
                             L.any (\d -> IS.member d s) (IS.toList ntDeps)
                     then let { s' = IS.insert wid s } in seq s' s'
                     else s)
                  prod
                  liveList
            } in if IS.size next == IS.size prod then prod else grow next;
          good = grow seedProd
        } in IM.filterWithKey (\wid _ -> IS.member wid good) live;
      canReachST live start target =
        let {
          bfs seen queue =
            case queue of {
              [] -> False;
              (:) cur rest ->
                if cur == target then True
                else if IS.member cur seen then bfs seen rest
                else let { seen' = IS.insert cur seen } in
                  case IM.lookup cur live of {
                    Nothing -> seq seen' (bfs seen' rest);
                    Just (STSummary _ _ _ _ tDeps ntDeps) ->
                      let {
                        q1 = L.foldlStrict (\q d -> (:) d q) rest (IS.toList tDeps);
                        q2 = L.foldlStrict (\q d -> (:) d q) q1 (IS.toList ntDeps)
                      } in seq seen' (bfs seen' q2)
                  }
            }
        } in bfs IS.empty ((:) start []);
      isStackUnsafeST live wid (STSummary _ _ tArity hasOpaque tDeps ntDeps) =
        hasOpaque ||
        L.any (\d -> canReachST live d wid) (IS.toList ntDeps) ||
        L.any
          (\d ->
             case IM.lookup d live of {
               Just (STSummary _ _ dArity _ _ _) -> dArity /= tArity && canReachST live d wid;
               Nothing -> False
             })
          (IS.toList tDeps);
      safeFilter live =
        let {
          step1 = IM.filterWithKey (\wid s -> L.not (isStackUnsafeST live wid s)) live;
          next = closeST step1
        } in if IM.size next == IM.size live then live else safeFilter next;
      arrayReachFilter live =
        let {
          liveList = IM.toList live;
          seedArr =
            L.foldlStrict
              (\s ((,) wid (STSummary _ hasArr _ _ _ _)) ->
                 if hasArr then let { next = IS.insert wid s } in seq next next else s)
              IS.empty
              liveList;
          growArr reach =
            let {
              next =
                L.foldlStrict
                  (\s ((,) wid (STSummary _ _ _ _ tDeps ntDeps)) ->
                     if IS.member wid s then s
                     else if L.any (\d -> IS.member d s) (IS.toList tDeps) ||
                             L.any (\d -> IS.member d s) (IS.toList ntDeps)
                     then let { s' = IS.insert wid s } in seq s' s'
                     else s)
                  reach
                  liveList
            } in if IS.size next == IS.size reach then reach else growArr next
        } in growArr seedArr
    } in if L.not anyConcrete then IM.empty
    else let {
      closedST0 = closeST rawST;
      liveST = closeST (prodFilterST closedST0);
      safeST = safeFilter liveST;
      arrayReachST = arrayReachFilter liveST
    } in L.foldlStrict
      (\m ((,) wid (STSummary _ hasArr _ hasOpaque _ _)) ->
         if IM.member wid safeST then
           let { next = IM.insert wid DirectSTSafe m } in seq next next
         else if IS.member wid arrayReachST && (L.not hasOpaque || hasArr) then
           let { next = IM.insert wid DirectSTFuel m } in seq next next
         else m)
      IM.empty
      (IM.toList liveST);

  -- Fast O(1)-stack pre-check for left-nested stBind (stBind a f) g.
  hasLeftNestedSTBindCore :: CoreExpr -> Bool;
  hasLeftNestedSTBindCore root =
    let {
      go todo =
        case todo of {
          [] -> False;
          (:) expr rest ->
            case expr of {
              CApp (CApp (CPrim PSTBind) (CApp (CApp (CPrim PSTBind) _) _)) _ -> True;
              CApp fn arg -> go ((:) fn ((:) arg rest));
              CLam _ _ body -> go ((:) body rest);
              CLet _ _ rhs body -> go ((:) rhs ((:) body rest));
              CLetRec defs body ->
                go (L.foldlStrict (\w ((,,) _ _ rhs) -> (:) rhs w) ((:) body rest) defs);
              CJoin _ _ _ rhs body -> go ((:) rhs ((:) body rest));
              CJoinRec _ defs body ->
                go (L.foldlStrict (\w ((,,) _ _ rhs) -> (:) rhs w) ((:) body rest) defs);
              CJump _ args ->
                go (L.foldlStrict (\w a -> (:) a w) rest args);
              CCase scrut _ _ alts ->
                go (L.foldlStrict (\w (CoreAlt _ b) -> (:) b w) ((:) scrut rest) alts);
              _ -> go rest
            }
        }
    } in go ((:) root []);

  -- O(1)-stack iterative free variable ID collector.
  freeCoreIdsIter :: CoreExpr -> IntSet;
  freeCoreIdsIter root =
    let {
      go acc todo =
        case todo of {
          [] -> acc;
          (:) ((,) bound expr) rest ->
            case expr of {
              CVar n ->
                let { nid = X.nameId n } in
                if IS.member nid bound then go acc rest
                else let { acc' = IS.insert nid acc } in seq acc' (go acc' rest);
              CLam p _ body ->
                let { bound' = IS.insert (X.nameId p) bound } in
                seq bound' (go acc ((:) ((,) bound' body) rest));
              CApp fn arg ->
                go acc ((:) ((,) bound fn) ((:) ((,) bound arg) rest));
              CLet n _ rhs body ->
                let { bound' = IS.insert (X.nameId n) bound } in
                seq bound' (go acc ((:) ((,) bound rhs) ((:) ((,) bound' body) rest)));
              CLetRec defs body ->
                let {
                  bound' = L.foldlStrict (\b ((,,) n _ _) -> IS.insert (X.nameId n) b) bound defs;
                  nextTodo = L.foldlStrict (\w ((,,) _ _ rhs) -> (:) ((,) bound' rhs) w) ((:) ((,) bound' body) rest) defs
                } in seq bound' (go acc nextTodo);
              CJoin _ j ps rhs body ->
                let {
                  bRhs = L.foldlStrict (\b ((,) _ p) -> IS.insert (X.nameId p) b) bound ps;
                  bBody = IS.insert (X.nameId j) bound
                } in seq bRhs (seq bBody (go acc ((:) ((,) bRhs rhs) ((:) ((,) bBody body) rest))));
              CJoinRec _ defs body ->
                let {
                  bBase = L.foldlStrict (\b ((,,) j _ _) -> IS.insert (X.nameId j) b) bound defs;
                  nextTodo =
                    L.foldlStrict
                      (\w ((,,) _ ps rhs) ->
                         let { bRhs = L.foldlStrict (\b ((,) _ p) -> IS.insert (X.nameId p) b) bBase ps } in
                         seq bRhs ((:) ((,) bRhs rhs) w))
                      ((:) ((,) bBase body) rest)
                      defs
                } in seq bBase (go acc nextTodo);
              CJump j args ->
                let {
                  jid = X.nameId j;
                  acc' = if IS.member jid bound then acc else IS.insert jid acc;
                  nextTodo = L.foldlStrict (\w a -> (:) ((,) bound a) w) rest args
                } in seq acc' (go acc' nextTodo);
              CCase scrut mb _ alts ->
                let {
                  baseBound = case mb of { Nothing -> bound; Just n -> IS.insert (X.nameId n) bound };
                  nextTodo =
                    L.foldlStrict
                      (\w (CoreAlt pat b) ->
                         let { bAlt = L.foldlStrict (\s p -> IS.insert (X.nameId p) s) baseBound (X.patternNames pat) } in
                         seq bAlt ((:) ((,) bAlt b) w))
                      ((:) ((,) bound scrut) rest)
                      alts
                } in seq baseBound (go acc nextTodo);
              _ -> go acc rest
            }
        }
    } in go IS.empty ((:) ((,) IS.empty root) []);

  data BindFrame
    = BFAppL CoreExpr
    | BFAppR CoreExpr
    | BFLam XName RuntimeRep
    | BFLetRhs XName RuntimeRep CoreExpr
    | BFLetBody XName RuntimeRep CoreExpr
    | BFLetRecDef ([] ((,,) XName RuntimeRep CoreExpr)) XName RuntimeRep ([] ((,,) XName RuntimeRep CoreExpr)) CoreExpr
    | BFLetRecBody ([] ((,,) XName RuntimeRep CoreExpr))
    | BFJoinRhs JoinKind XName ([] ((,) RuntimeRep XName)) CoreExpr
    | BFJoinBody JoinKind XName ([] ((,) RuntimeRep XName)) CoreExpr
    | BFJoinRecDef JoinKind ([] ((,,) XName ([] ((,) RuntimeRep XName)) CoreExpr)) XName ([] ((,) RuntimeRep XName)) ([] ((,,) XName ([] ((,) RuntimeRep XName)) CoreExpr)) CoreExpr
    | BFJoinRecBody JoinKind ([] ((,,) XName ([] ((,) RuntimeRep XName)) CoreExpr))
    | BFJumpArg XName ([] CoreExpr) ([] CoreExpr)
    | BFCaseScrut (Maybe XName) RuntimeRep ([] CoreAlt)
    | BFCaseAlt CoreExpr (Maybe XName) RuntimeRep ([] CoreAlt) XPattern ([] CoreAlt);

  -- O(1)-stack capture-avoiding right-association for left-nested stBind chains:
  --   stBind (stBind a (\x -> b)) g  ==>  stBind a (\x -> stBind b g)
  --   stBind (stBind a f) g          ==>  stBind a (\v -> stBind (f v) g)
  -- Preserves strictness, laziness, and CoreLint invariants; skips rebuilding when
  -- hasLeftNestedSTBindCore is False.
  rightAssociateMonadicBind :: Int -> CoreExpr -> (,) Int CoreExpr;
  rightAssociateMonadicBind seed0 root =
    if L.not (hasLeftNestedSTBindCore root) then (,) seed0 root
    else let {
      peelSTBind expr conts =
        case expr of {
          CApp (CApp (CPrim PSTBind) lhs) rhs -> peelSTBind lhs ((:) rhs conts);
          _ -> (,) expr conts
        };
      rebuildChain s acc accFree revConts =
        case revConts of {
          [] -> (,) s acc;
          (:) fi more ->
            case fi of {
              CLam xi ri bi ->
                if IS.notMember (X.nameId xi) accFree then
                  let {
                    biFree = IS.delete (X.nameId xi) (freeCoreIdsIter bi);
                    nextFree = IS.union biFree accFree;
                    nextAcc = CLam xi ri (CApp (CApp (CPrim PSTBind) bi) acc)
                  } in seq nextFree (rebuildChain s nextAcc nextFree more)
                else
                  let {
                    xi' = XName s (X.nameHint xi);
                    s1 = L.advanceIdentity s 1
                  } in case freshenCore s1 (IM.singleton (X.nameId xi) xi') bi of {
                    (,) s2 bi' ->
                      let {
                        biFree = IS.delete (X.nameId xi') (freeCoreIdsIter bi');
                        nextFree = IS.union biFree accFree;
                        nextAcc = CLam xi' ri (CApp (CApp (CPrim PSTBind) bi') acc)
                      } in seq nextFree (rebuildChain s2 nextAcc nextFree more)
                  };
              _ ->
                let {
                  v = XName s "st.bind";
                  s1 = L.advanceIdentity s 1;
                  nextFree = IS.union (freeCoreIdsIter fi) accFree;
                  nextAcc = CLam v RepPtr (CApp (CApp (CPrim PSTBind) (CApp fi (CVar v))) acc)
                } in seq s1 (seq nextFree (rebuildChain s1 nextAcc nextFree more))
            }
        };
      down s frames expr =
        case expr of {
          CApp fn@(CApp (CPrim PSTBind) (CApp (CApp (CPrim PSTBind) _) _)) arg ->
            if hasJoin expr then down s ((:) (BFAppL arg) frames) fn
            else case peelSTBind expr [] of {
              (,) base conts ->
                case L.reverse conts of {
                  (:) lastCont initRev ->
                    case rebuildChain s lastCont (freeCoreIdsIter lastCont) initRev of {
                      (,) s1 combined ->
                        down s1 frames (CApp (CApp (CPrim PSTBind) base) combined)
                    };
                  [] -> up s frames base
                }
            };
          CApp fn arg -> down s ((:) (BFAppL arg) frames) fn;
          CLam p rep body -> down s ((:) (BFLam p rep) frames) body;
          CLet n rep rhs body -> down s ((:) (BFLetRhs n rep body) frames) rhs;
          CLetRec defs body ->
            case defs of {
              [] -> down s ((:) (BFLetRecBody []) frames) body;
              (:) ((,,) n rep rhs) rest ->
                down s ((:) (BFLetRecDef [] n rep rest body) frames) rhs
            };
          CJoin kind j ps rhs body ->
            down s ((:) (BFJoinRhs kind j ps body) frames) rhs;
          CJoinRec kind defs body ->
            case defs of {
              [] -> down s ((:) (BFJoinRecBody kind []) frames) body;
              (:) ((,,) j ps rhs) rest ->
                down s ((:) (BFJoinRecDef kind [] j ps rest body) frames) rhs
            };
          CJump j args ->
            case args of {
              [] -> up s frames expr;
              (:) a rest -> down s ((:) (BFJumpArg j [] rest) frames) a
            };
          CCase scrut mb resRep alts ->
            down s ((:) (BFCaseScrut mb resRep alts) frames) scrut;
          _ -> up s frames expr
        };
      up s frames val =
        case frames of {
          [] -> (,) s val;
          (:) fr rest ->
            case fr of {
              BFAppL arg -> down s ((:) (BFAppR val) rest) arg;
              BFAppR fn' -> up s rest (CApp fn' val);
              BFLam p rep -> up s rest (CLam p rep val);
              BFLetRhs n rep body -> down s ((:) (BFLetBody n rep val) rest) body;
              BFLetBody n rep rhs' -> up s rest (CLet n rep rhs' val);
              BFLetRecDef done n rep more body ->
                let { done' = (:) ((,,) n rep val) done } in
                case more of {
                  [] -> down s ((:) (BFLetRecBody (L.reverse done')) rest) body;
                  (:) ((,,) n2 rep2 rhs2) more2 ->
                    down s ((:) (BFLetRecDef done' n2 rep2 more2 body) rest) rhs2
                };
              BFLetRecBody defs' -> up s rest (CLetRec defs' val);
              BFJoinRhs kind j ps body -> down s ((:) (BFJoinBody kind j ps val) rest) body;
              BFJoinBody kind j ps rhs' -> up s rest (CJoin kind j ps rhs' val);
              BFJoinRecDef kind done j ps more body ->
                let { done' = (:) ((,,) j ps val) done } in
                case more of {
                  [] -> down s ((:) (BFJoinRecBody kind (L.reverse done')) rest) body;
                  (:) ((,,) j2 ps2 rhs2) more2 ->
                    down s ((:) (BFJoinRecDef kind done' j2 ps2 more2 body) rest) rhs2
                };
              BFJoinRecBody kind defs' -> up s rest (CJoinRec kind defs' val);
              BFJumpArg j done more ->
                let { done' = (:) val done } in
                case more of {
                  [] -> up s rest (CJump j (L.reverse done'));
                  (:) a2 more2 -> down s ((:) (BFJumpArg j done' more2) rest) a2
                };
              BFCaseScrut mb resRep alts ->
                case alts of {
                  [] -> up s rest (CCase val mb resRep []);
                  (:) (CoreAlt pat b) more ->
                    down s ((:) (BFCaseAlt val mb resRep [] pat more) rest) b
                };
              BFCaseAlt scrut' mb resRep done pat more ->
                let { done' = (:) (CoreAlt pat val) done } in
                case more of {
                  [] -> up s rest (CCase scrut' mb resRep (L.reverse done'));
                  (:) (CoreAlt pat2 b2) more2 ->
                    down s ((:) (BFCaseAlt scrut' mb resRep done' pat2 more2) rest) b2
                }
            }
        }
    } in down seed0 [] root;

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
        CInt _ -> Just 0;
        CDouble _ -> Just 0;
        CBool _ -> Just 0;
        CString _ -> Just 0;
        CPrim _ -> Just 0;
        CCon _ -> Just 0;
        CHole _ -> Just 0;
        CLam p _ body ->
          let { m' = IM.delete (X.nameId p) m } in
          if IM.null m' then Just 0
          else if IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty body)) m'
          then Just 0
          else Nothing;
        CLet n _ rhs body ->
          if IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty rhs)) m
          then go (IM.delete (X.nameId n) m) body
          else Nothing;
        CLetRec defs body ->
          let { m' = dropIds (L.map (\((,,) n _ _) -> n) defs) m } in
          if L.all (\((,,) _ _ rhs) -> IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty rhs)) m') defs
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
        CCase scrut mb _ alts ->
          if IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty scrut)) m
          then let {
            m1 = case mb of { Nothing -> m; Just n -> IM.delete (X.nameId n) m };
            step acc (CoreAlt pat b) = addCount acc (go (dropIds (X.patternNames pat) m1) b)
          } in L.foldlStrict step (Just 0) alts
          else Nothing;
        CApp _ _ ->
          case applications term of {
            (,) (CVar n) args ->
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
            (,) (CPrim PSTBind) ((:) act ((:) (CLam x _ next) [])) ->
              if eqJoinKind ctx JoinST &&
                 IM.allWithKey (\k _ -> IS.notMember k (freeCoreIds IS.empty IS.empty act)) m
              then go (IM.delete (X.nameId x) m) next
              else if disjointFrom term then Just 0 else Nothing;
            (,) (CPrim PIOBind) ((:) act ((:) (CLam x _ next) [])) ->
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
          CLet n rep rhs body -> CLet n rep rhs (go (IS.delete (X.nameId n) s) body);
          CLetRec defs body -> CLetRec defs (go (dropIds (L.map (\((,,) n _ _) -> n) defs) s) body);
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
          CCase scrut mb resRep alts ->
            let { s1 = case mb of { Nothing -> s; Just n -> IS.delete (X.nameId n) s } } in
            CCase scrut mb resRep
              (L.map (\(CoreAlt pat b) -> CoreAlt pat (go (dropIds (X.patternNames pat) s1) b)) alts);
          CApp _ _ ->
            case applications term of {
              (,) (CVar n) args ->
                if IS.member (X.nameId n) s then CJump n args else term;
              (,) (CPrim PIfThenElse) ((:) cond ((:) yes ((:) no []))) ->
                CApp (CApp (CApp (CPrim PIfThenElse) cond) (go s yes)) (go s no);
              (,) (CPrim PSTBind) ((:) act ((:) (CLam x xRep next) [])) ->
                if eqJoinKind ctx JoinST
                then CApp (CApp (CPrim PSTBind) act) (CLam x xRep (go (IS.delete (X.nameId x) s) next))
                else term;
              (,) (CPrim PIOBind) ((:) act ((:) (CLam x xRep next) [])) ->
                if eqJoinKind ctx JoinIO && isDirectIOAction act
                then CApp (CApp (CPrim PIOBind) act) (CLam x xRep (go (IS.delete (X.nameId x) s) next))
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
        CInt _ -> SinkNone;
        CDouble _ -> SinkNone;
        CBool _ -> SinkNone;
        CString _ -> SinkNone;
        CPrim _ -> SinkNone;
        CCon _ -> SinkNone;
        CHole _ -> SinkNone;
        CLam p _ body ->
          go (IM.delete (X.nameId p) m) JoinPure (IS.insert (X.nameId p) shad) body;
        CLet n _ rhs body ->
          mergeSink (go m JoinPure shad rhs) (go (IM.delete (X.nameId n) m) ctx (IS.insert (X.nameId n) shad) body);
        CLetRec ds body ->
          let {
            ns = L.map (\((,,) n _ _) -> n) ds;
            m' = dropNames ns m;
            shad' = addNames ns shad;
            rRes = L.foldlStrict (\acc ((,,) _ _ r) -> mergeSink acc (go m' JoinPure shad' r)) SinkNone ds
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
        CCase scrut mb _ alts ->
          let {
            sRes = go m JoinPure shad scrut;
            m1 = case mb of { Nothing -> m; Just n -> IM.delete (X.nameId n) m };
            shad1 = case mb of { Nothing -> shad; Just n -> IS.insert (X.nameId n) shad };
            step acc (CoreAlt pat b) =
              let { pns = X.patternNames pat } in
              mergeSink acc (go (dropNames pns m1) ctx (addNames pns shad1) b)
          } in L.foldlStrict step sRes alts;
        CApp _ _ ->
          case applications term of {
            (,) (CVar n) args ->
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
            (,) (CPrim PSTBind) ((:) act ((:) (CLam x _ next) [])) ->
              let { stCtx = if eqJoinKind ctx JoinST then JoinST else JoinPure } in
              mergeSink (go m stCtx shad act)
                (go (IM.delete (X.nameId x) m) stCtx (IS.insert (X.nameId x) shad) next);
            (,) (CPrim PIOBind) ((:) act ((:) (CLam x _ next) [])) ->
              mergeSink (go m JoinPure shad act)
                (go (IM.delete (X.nameId x) m) JoinIO (IS.insert (X.nameId x) shad) next);
            (,) fn args ->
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
        CLam p rep body -> CLam p rep (go (IS.delete (X.nameId p) s) body);
        CLet n rep rhs body -> CLet n rep (go s rhs) (go (IS.delete (X.nameId n) s) body);
        CLetRec ds body ->
          let { s' = dropNames (L.map (\((,,) n _ _) -> n) ds) s } in
          CLetRec (L.map (\((,,) n rep r) -> (,,) n rep (go s' r)) ds) (go s' body);
        CJoin k j ps rhs body ->
          CJoin k j ps (go (dropNames (L.map L.snd ps) s) rhs) (go (IS.delete (X.nameId j) s) body);
        CJoinRec k ds body ->
          let { sBase = dropNames (L.map (\((,,) j _ _) -> j) ds) s } in
          CJoinRec k (L.map (\((,,) j ps r) -> (,,) j ps (go (dropNames (L.map L.snd ps) sBase) r)) ds) (go sBase body);
        CJump j args -> CJump j (L.map (go s) args);
        CCase scrut mb resRep alts ->
          let { s1 = case mb of { Nothing -> s; Just n -> IS.delete (X.nameId n) s } } in
          CCase (go s scrut) mb resRep
            (L.map (\(CoreAlt pat b) -> CoreAlt pat (go (dropNames (X.patternNames pat) s1) b)) alts);
        CApp _ _ ->
          case applications term of {
            (,) (CVar n) args ->
              if IS.member (X.nameId n) s
              then mkJoin n args
              else mkApp (CVar n) (L.map (go s) args);
            (,) fn args -> mkApp (go s fn) (L.map (go s) args)
          };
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
    CLam p rep body -> CLam p rep (contifyCore True JoinPure protected body);
      CLet n rep rhs body ->
        let {
          body' = visit body
        } in
        if insideFn && L.not (IS.member (X.nameId n) protected)
        then case lambdasWithRep rhs of {
          (,) ps@((:) _ _) lamBody ->
            let {
              tMap = IM.singleton (X.nameId n) (L.length ps);
              tSet = IS.singleton (X.nameId n)
            } in case checkTailCalls ctx tMap body' of {
              Just count ->
                if count == 0 then body'
                else CJoin ctx n (L.map (\((,) p pRep) -> (,) pRep p) ps)
                  (contifyCore True ctx protected lamBody)
                  (rewriteTailToJumps ctx tSet body');
              Nothing ->
                case lambdasWithRep body' of {
                  (,) outerPs@((:) _ _) outerBody ->
                    let {
                      outerSet = IS.fromList (L.map (\((,) p _) -> X.nameId p) outerPs);
                      rhsFree = freeCoreIds IS.empty IS.empty rhs
                    } in if IS.null (IS.intersection outerSet rhsFree) && IS.notMember (X.nameId n) outerSet
                    then mkLam outerPs (contifyCore True JoinPure protected (CLet n rep rhs outerBody))
                    else CLet n rep (visitNonTail rhs) body';
                  _ -> CLet n rep (visitNonTail rhs) body'
                }
            };
          _ -> CLet n rep (visitNonTail rhs) body'
        } else CLet n rep (visitNonTail rhs) body';
      CLetRec defs body ->
        let {
          body' = visit body;
          isNonEmptyLam rhs =
            case rhs of {
              CLam _ _ _ -> True;
              _ -> False
            };
          allLams = L.not (L.null defs) && L.null (L.drop 16 defs) &&
            L.all (\((,,) n _ rhs) -> L.not (IS.member (X.nameId n) protected) && isNonEmptyLam rhs) defs;
          tryContify targetCtx =
            let {
              pairs = L.map (\((,,) n _ rhs) ->
                case lambdasWithRep rhs of {
                  (,) ps b -> (,,) n ps (contifyCore True targetCtx protected b)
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
                    (,,) n (L.map (\((,) p pRep) -> (,) pRep p) ps) (rewriteTailToJumps targetCtx tSet b)) pairs)
                  (rewriteTailToJumps targetCtx tSet body'))
                else Nothing;
              Nothing -> Nothing
            };
          trySink () =
            let {
              tMap = IM.fromList (L.map (\((,,) n _ rhs) ->
                case lambdasWithRep rhs of { (,) ps _ -> (,) (X.nameId n) (L.length ps) }) defs);
              tSet = IS.fromList (L.map (\((,,) n _ _) -> X.nameId n) defs);
              defsFree = IS.difference
                (L.foldlStrict (\acc ((,,) _ _ rhs) -> IS.union acc (freeCoreIds IS.empty IS.empty rhs)) IS.empty defs)
                tSet
            } in case findUniqueCallSite defsFree tMap tSet ctx IS.empty body' of {
              SinkOne siteCtx ->
                let {
                  tryAt targetCtx =
                    let {
                      pairs = L.map (\((,,) n _ rhs) ->
                        case lambdasWithRep rhs of {
                          (,) ps b -> (,,) n ps (contifyCore True targetCtx protected b)
                        }) defs;
                      defsOk = L.all (\((,,) _ _ b) -> L.isJust (checkTailCalls targetCtx tMap b)) pairs
                    } in if defsOk then
                      let {
                        jDefs = L.map (\((,,) n ps b) ->
                          (,,) n (L.map (\((,) p pRep) -> (,) pRep p) ps) (rewriteTailToJumps targetCtx tSet b)) pairs
                      } in Just (replaceUniqueCallSite tSet (\callee callArgs -> CJoinRec targetCtx jDefs (CJump callee callArgs)) body')
                    else Nothing
                } in tryAt siteCtx;
              _ -> Nothing
            };
          tryPushUnderLam () =
            case lambdasWithRep body' of {
              (,) outerPs@((:) _ _) outerBody ->
                let {
                  outerSet = IS.fromList (L.map (\((,) p _) -> X.nameId p) outerPs);
                  tSet = IS.fromList (L.map (\((,,) n _ _) -> X.nameId n) defs);
                  defsFree = IS.difference
                    (L.foldlStrict (\acc ((,,) _ _ rhs) -> IS.union acc (freeCoreIds IS.empty IS.empty rhs)) IS.empty defs)
                    tSet
                } in if IS.null (IS.intersection outerSet defsFree) && IS.null (IS.intersection outerSet tSet)
                then Just (mkLam outerPs (contifyCore True JoinPure protected (CLetRec defs outerBody)))
                else Nothing;
              _ -> Nothing
            };
          fallback () =
            CLetRec (L.map (\((,,) n rep rhs) -> (,,) n rep (visitNonTail rhs)) defs) body';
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
    CCase scrut mb resRep alts ->
      CCase (visitNonTail scrut) mb resRep
        (L.map (\(CoreAlt pat b) -> CoreAlt pat (visit b)) alts);
    CApp _ _ ->
      case applications expr of {
        (,) (CPrim PIfThenElse) ((:) cond ((:) yes ((:) no []))) ->
          CApp (CApp (CApp (CPrim PIfThenElse) (visitNonTail cond)) (visit yes)) (visit no);
        (,) (CPrim PRunST) ((:) act []) ->
          CApp (CPrim PRunST) (contifyCore True JoinST protected act);
        (,) (CPrim PSTBind) ((:) act ((:) (CLam x xRep next) [])) ->
          if eqJoinKind ctx JoinST
          then CApp (CApp (CPrim PSTBind) (contifyCore True JoinST protected act))
            (CLam x xRep (contifyCore True JoinST protected next))
          else CApp (CApp (CPrim PSTBind) (visitNonTail act)) (visitNonTail (CLam x xRep next));
        (,) (CPrim PIOBind) ((:) act ((:) (CLam x xRep next) [])) ->
          let {
            wasDirect = eqJoinKind ctx JoinIO && isDirectIOAction act;
            act0 = contifyCore True JoinPure protected act;
            act' = if wasDirect && L.not (isDirectIOAction act0) then act else act0;
            next' = contifyCore True JoinIO protected next
          } in CApp (CApp (CPrim PIOBind) act') (CLam x xRep next');
        (,) fn args ->
          let {
            rebuilt = mkApp (visitNonTail fn) (L.map visitNonTail args)
          } in case applications rebuilt of {
            (,) (CPrim PRunST) ((:) act' []) ->
              CApp (CPrim PRunST) (contifyCore True JoinST protected (eraseJoinsCore act'));
            (,) (CPrim PSTBind) ((:) act' ((:) (CLam x xRep next') [])) ->
              if eqJoinKind ctx JoinST
              then CApp (CApp (CPrim PSTBind) (contifyCore True JoinST protected (eraseJoinsCore act')))
                (CLam x xRep (contifyCore True JoinST protected (eraseJoinsCore next')))
              else rebuilt;
            (,) (CPrim PIOBind) ((:) act' ((:) (CLam x xRep next') [])) ->
              CApp (CApp (CPrim PIOBind) act')
                (CLam x xRep (contifyCore True JoinIO protected (eraseJoinsCore next')));
            (,) (CPrim PIfThenElse) ((:) cond' ((:) yes' ((:) no' []))) ->
              if eqJoinKind ctx JoinPure then rebuilt
              else CApp (CApp (CApp (CPrim PIfThenElse) cond')
                (contifyCore True ctx protected (eraseJoinsCore yes')))
                (contifyCore True ctx protected (eraseJoinsCore no'));
            _ -> rebuilt
          }
      };
    _ -> expr
  };

  -- O(1)-stack check for PWriteSTArray (mirrors Bootstrap.LLVM.erasedHasWriteSTArray).
  -- Used by optimizeCore so fallthrough join sharing stays 100% symmetric with
  -- LLVM.hs cache keys when no write-barrier hints are active.
  -- Single-pass O(1)-stack scan returning (hasWriteSTArray, hasLeftNestedSTBind)
  -- so 0-ST crates skip rightAssociateMonadicBind in O(1) without a second AST traversal.
  scanSTOptimizeFlagsCore :: CoreExpr -> (,) Bool Bool;
  scanSTOptimizeFlagsCore root =
    let {
      go hasWrite hasLeftBind work =
        if hasWrite && hasLeftBind then (,) True True
        else case work of {
          [] -> (,) hasWrite hasLeftBind;
          (:) expr rest ->
            case expr of {
              CPrim PWriteSTArray -> go True hasLeftBind rest;
              CApp f@(CApp (CPrim PSTBind) (CApp (CApp (CPrim PSTBind) _) _)) arg ->
                if hasWrite then (,) True True
                else go hasWrite True ((:) f ((:) arg rest));
              CLam _ _ body -> go hasWrite hasLeftBind ((:) body rest);
              CApp f arg -> go hasWrite hasLeftBind ((:) f ((:) arg rest));
              CLet _ _ rhs body -> go hasWrite hasLeftBind ((:) rhs ((:) body rest));
              CLetRec defs body ->
                go hasWrite hasLeftBind (L.foldlStrict (\w ((,,) _ _ rhs) -> (:) rhs w) ((:) body rest) defs);
              CJoin _ _ _ rhs body -> go hasWrite hasLeftBind ((:) rhs ((:) body rest));
              CJoinRec _ defs body ->
                go hasWrite hasLeftBind (L.foldlStrict (\w ((,,) _ _ rhs) -> (:) rhs w) ((:) body rest) defs);
              CJump _ args -> go hasWrite hasLeftBind (L.foldlStrict (\w a -> (:) a w) rest args);
              CCase scrut _ _ alts ->
                go hasWrite hasLeftBind (L.foldlStrict (\w (CoreAlt _ b) -> (:) b w) ((:) scrut rest) alts);
              _ -> go hasWrite hasLeftBind rest
            }
        }
    } in go False False ((:) root []);

  -- Alpha-equivalence check for CoreExpr (used by shareFallthroughCore).
  -- Compares double literals by IEEE bit pattern so -0.0 and +0.0 stay distinct.
  -- When strictReps is False (unit has no PWriteSTArray), distinguish only
  -- RepDouble vs non-RepDouble, matching LLVM.hs needsHintInputKey symmetry.
  alphaEqCoreForSharing :: Bool -> CoreExpr -> CoreExpr -> Bool;
  alphaEqCoreForSharing strictReps left right = let {
    sameRep r1 r2 =
      if strictReps
      then eqRuntimeRep r1 r2
      else eqRuntimeRep r1 RepDouble == eqRuntimeRep r2 RepDouble;
    go depth envL envR a b =
      case (,) a b of {
        (,) (CVar x) (CVar y) ->
          case (,) (IM.lookup (X.nameId x) envL) (IM.lookup (X.nameId y) envR) of {
            (,) (Just i) (Just j) -> i == j;
            (,) Nothing Nothing -> X.equalName x y;
            _ -> False
          };
        (,) (CInt x) (CInt y) -> x == y;
        (,) (CBool x) (CBool y) -> x == y;
        (,) (CString x) (CString y) -> eqString x y;
        (,) (CDouble x) (CDouble y) -> doubleToBits x == doubleToBits y;
        (,) (CPrim p) (CPrim q) -> P.primitiveCode p == P.primitiveCode q;
        (,) (CCon c) (CCon d) -> eqString c d;
        (,) (CHole x) (CHole y) -> x == y;
        (,) (CApp f1 a1) (CApp f2 a2) ->
          go depth envL envR f1 f2 && go depth envL envR a1 a2;
        (,) (CLam x1 r1 b1) (CLam x2 r2 b2) ->
          sameRep r1 r2 &&
          go (depth + 1) (IM.insert (X.nameId x1) depth envL) (IM.insert (X.nameId x2) depth envR) b1 b2;
        (,) (CLet x1 rep1 r1 b1) (CLet x2 rep2 r2 b2) ->
          sameRep rep1 rep2 &&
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
        (,) (CCase s1 mb1 rep1 as1) (CCase s2 mb2 rep2 as2) ->
          sameRep rep1 rep2 &&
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

  alphaEqCore :: CoreExpr -> CoreExpr -> Bool;
  alphaEqCore = alphaEqCoreForSharing True;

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
    CInt _ -> (,) seed expr;
    CDouble _ -> (,) seed expr;
    CBool _ -> (,) seed expr;
    CString _ -> (,) seed expr;
    CPrim _ -> (,) seed expr;
    CCon _ -> (,) seed expr;
    CHole _ -> (,) seed expr;
    CLam p rep body ->
      case bindN seed ren p of {
        (,,) s1 r1 p' ->
          case freshenCore s1 r1 body of {
            (,) s2 b' -> (,) s2 (CLam p' rep b')
          }
      };
    CApp fn arg ->
      case freshenCore seed ren fn of {
        (,) s1 fn' ->
          case freshenCore s1 ren arg of {
            (,) s2 arg' -> (,) s2 (CApp fn' arg')
          }
      };
    CLet n rep rhs body ->
      case freshenCore seed ren rhs of {
        (,) s1 rhs' ->
          case bindN s1 ren n of {
            (,,) s2 r1 n' ->
              case freshenCore s2 r1 body of {
                (,) s3 body' -> (,) s3 (CLet n' rep rhs' body')
              }
          }
      };
    CLetRec defs body ->
      case bindMany seed ren (L.map (\((,,) n _ _) -> n) defs) of {
        (,,) s1 r1 names' ->
          case goList s1 r1 (L.map (\((,,) _ _ rhs) -> rhs) defs) of {
            (,) s2 rhss' ->
              case freshenCore s2 r1 body of {
                (,) s3 body' ->
                  let {
                    reps = L.map (\((,,) _ rep _) -> rep) defs;
                    defs' = L.zipWith (\((,) n' rep) rhs' -> (,,) n' rep rhs') (L.zip names' reps) rhss'
                  } in (,) s3 (CLetRec defs' body')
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
    CCase scrut mb resRep alts ->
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
                (,) s3 alts' -> (,) s3 (CCase scrut' mb' resRep alts')
              }
          }
      }
  };

  -- Known constructor selection on CoreAlt list.
  selectKnownCore :: CoreExpr -> Maybe XName -> [] CoreAlt -> Maybe CoreExpr;
  selectKnownCore scrut mb alts = let {
    bindOpt opt val body =
      case opt of { Nothing -> body; Just n -> CLet n RepPtr val body };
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
    CApp _ _ ->
      case applications scrut of {
        (,) (CCon c) args -> matchCtor c args alts;
        _ -> Nothing
      };
    _ -> Nothing
  };

  -- Count jump occurrences to a specific join id inside a CoreExpr.
  countJumps :: Int -> CoreExpr -> Int;
  countJumps jid expr =
    case expr of {
      CJump j _ -> if X.nameId j == jid then 1 else 0;
      CLet n _ _ body -> if X.nameId n == jid then 0 else countJumps jid body;
      CLetRec defs body ->
        if L.any (\((,,) n _ _) -> X.nameId n == jid) defs then 0 else countJumps jid body;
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
      CCase _ mb _ alts ->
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
      CApp (CApp (CApp (CPrim PIfThenElse) _) y) n ->
        countJumps jid y + countJumps jid n;
      CApp (CApp (CPrim PSTBind) _) (CLam x _ next) ->
        if X.nameId x == jid then 0 else countJumps jid next;
      CApp (CApp (CPrim PIOBind) _) (CLam x _ next) ->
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
          then L.foldr (\((,) p a) acc -> CLet p RepPtr a acc) rhs (L.zip params args)
          else term;
        CLet n rep r b -> if X.nameId n == jid then term else CLet n rep r (go b);
        CLetRec ds b -> if L.any (\((,,) n _ _) -> X.nameId n == jid) ds then term else CLetRec ds (go b);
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
        CCase s mb resRep alts ->
          let {
            shadowed =
              case mb of {
                Just n -> X.nameId n == jid;
                Nothing -> False
              }
          } in
          if shadowed then term
          else CCase s mb resRep (L.map (\(CoreAlt pat b) ->
            CoreAlt pat (if L.any (\n -> X.nameId n == jid) (X.patternNames pat) then b else go b)) alts);
        CApp (CApp (CApp (CPrim PIfThenElse) c) y) n ->
          CApp (CApp (CApp (CPrim PIfThenElse) c) (go y)) (go n);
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
      case opt of { Nothing -> body; Just n -> CLet n RepPtr val body };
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
    CApp _ _ ->
      case applications leaf of {
        (,) (CCon c) args -> scan c args targets;
        _ -> Nothing
      };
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
        CLet n rep rhs body ->
          case go s body of { (,) s1 b' -> (,) s1 (CLet n rep rhs b') };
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
        CCase innerScrut innerMb innerRep innerAlts ->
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
            (,) s1 innerAlts' -> (,) s1 (CCase innerScrut innerMb innerRep innerAlts')
          };
        CApp (CApp (CApp (CPrim PIfThenElse) cond) y) n ->
          case go s y of {
            (,) s1 y' ->
              case go s1 n of {
                (,) s2 n' -> (,) s2 (CApp (CApp (CApp (CPrim PIfThenElse) cond) y') n')
              }
          };
        _ -> emitLeaf s term
      }
  } in go seed scrut;

  isBranchingCore :: CoreExpr -> Bool;
  isBranchingCore expr =
    case expr of {
      CCase _ _ _ _ -> True;
      CJoin JoinPure _ _ _ _ -> True;
      CJoinRec JoinPure _ _ -> True;
      CApp (CApp (CApp (CPrim PIfThenElse) _) _) _ -> True;
      _ -> False
    };

  -- Check if pushing case-of-case into scrut will actually expose a known constructor or join.
  scrutineeBenefitsCaseOfCase :: CoreExpr -> Bool;
  scrutineeBenefitsCaseOfCase expr =
    case expr of {
      CJoin JoinPure _ _ _ _ -> True;
      CJoinRec JoinPure _ _ -> True;
      CJump _ _ -> True;
      CCase _ _ _ alts -> L.any (\(CoreAlt _ b) -> isCtorOrBranchLeaf b) alts;
      CApp (CApp (CApp (CPrim PIfThenElse) _) y) n ->
        isCtorOrBranchLeaf y || isCtorOrBranchLeaf n;
      _ -> False
    };

  isCtorOrBranchLeaf :: CoreExpr -> Bool;
  isCtorOrBranchLeaf expr =
    case expr of {
      CCon _ -> True;
      CJump _ _ -> True;
      CLet _ _ _ body -> isCtorOrBranchLeaf body;
      CLetRec _ body -> isCtorOrBranchLeaf body;
      CCase _ _ _ alts -> L.any (\(CoreAlt _ b) -> isCtorOrBranchLeaf b) alts;
      CApp (CApp (CApp (CPrim PIfThenElse) _) y) n ->
        isCtorOrBranchLeaf y || isCtorOrBranchLeaf n;
      CApp fn _ -> isKnownCtorCore fn;
      _ -> False
    };

  -- Share duplicated fallthrough branch via 0-arg CJoin (subsumes Optimize.shareFallthrough,
  -- emitting a local LLVM basic block instead of a separate @mlf.worker.* function).
  replaceFallthroughCore :: Bool -> Int -> CoreExpr -> XName -> CoreExpr -> Maybe CoreExpr;
  replaceFallthroughCore strictReps fuel target failName expr =
    if alphaEqCoreForSharing strictReps target expr then Just (CJump failName [])
    else if fuel <= 0 then Nothing
    else let { child = replaceFallthroughCore strictReps (fuel - 1) target failName } in
      case expr of {
        CCase scrut mb resRep alts ->
          case replaceFallthroughAlts child alts of {
            Nothing -> Nothing;
            Just alts' -> Just (CCase scrut mb resRep alts')
          };
        CApp (CApp (CApp (CPrim PIfThenElse) cond) y) n ->
          case (,) (child y) (child n) of {
            (,) Nothing Nothing -> Nothing;
            (,) a b -> Just (CApp (CApp (CApp (CPrim PIfThenElse) cond)
              (L.fromMaybe y a)) (L.fromMaybe n b))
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
  pruneJoinRec :: JoinKind -> [] ((,,) XName ([] ((,) RuntimeRep XName)) CoreExpr) -> CoreExpr -> CoreExpr;
  pruneJoinRec kind defs body = let {
    defMap = IM.fromList (L.map (\d@((,,) j _ _) -> (,) (X.nameId j) d) defs);
    allDefIds = IS.fromList (IM.keys defMap);
    directJumpsIn term = let {
      collect acc e =
        case e of {
          CJump j _ -> if IS.member (X.nameId j) allDefIds then IS.insert (X.nameId j) acc else acc;
          CLet _ _ _ b -> collect acc b;
          CLetRec _ b -> collect acc b;
          CJoin _ _ _ r b -> collect (collect acc r) b;
          CJoinRec _ ds b -> L.foldlStrict (\a ((,,) _ _ r) -> collect a r) (collect acc b) ds;
          CCase _ _ _ as -> L.foldlStrict (\a (CoreAlt _ b) -> collect a b) acc as;
          CApp (CApp (CApp (CPrim PIfThenElse) _) y) n -> collect (collect acc y) n;
          CApp (CApp (CPrim PSTBind) _) (CLam _ _ next) -> collect acc next;
          CApp (CApp (CPrim PIOBind) _) (CLam _ _ next) -> collect acc next;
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
      CInt _ -> True;
      CDouble _ -> True;
      CBool _ -> True;
      CString _ -> True;
      CCon _ -> True;
      CHole _ -> True;
      CApp fn arg -> isStaticDataCore fn && isStaticDataCore arg;
      _ -> False
    };

  isKnownCtorCore :: CoreExpr -> Bool;
  isKnownCtorCore expr =
    case expr of {
      CCon _ -> True;
      CApp fn _ -> isKnownCtorCore fn;
      _ -> False
    };

  -- Core join-point simplifier:
  -- 1. Abortive jump: E[CJump j args] => CJump j args
  -- 2. Push context into join + Zero-duplication case-of-case (including single-use let-case)
  -- 3. Known-constructor & boolean literal reduction
  -- 4. Fallthrough sharing via 0-arg CJoin
  -- 5. Dead/single-use join cleanup
  simplifyCore :: JoinKind -> Int -> CoreExpr -> (,) Int CoreExpr;
  simplifyCore = simplifyCoreWith True;

  simplifyCoreWith :: Bool -> JoinKind -> Int -> CoreExpr -> (,) Int CoreExpr;
  simplifyCoreWith strictReps kind seed expr = let {
    recur = simplifyCoreWith strictReps;
    goList k s xs =
      case xs of {
        [] -> (,) s [];
        (:) x rest ->
          case recur k s x of {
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
          case recur k s b of {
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
    CLam p rep body ->
      case recur JoinPure seed body of { (,) s1 b' -> (,) s1 (CLam p rep b') };
    CLet n rep rhs body ->
      case (if isStaticDataCore rhs then (,) seed rhs else recur JoinPure seed rhs) of {
        (,) s1 rhs' ->
          case recur kind s1 body of {
            (,) s2 body' ->
              case body' of {
                CCase (CVar v) mb resRep alts ->
                  if X.nameId v == X.nameId n
                    && IS.notMember (X.nameId n) (freeCoreIds IS.empty IS.empty (CCase (CHole 0) mb resRep alts))
                    && (isKnownCtorCore rhs' || canCaseOfCase rhs' alts)
                  then recur kind (L.advanceIdentity s2 1) (CCase rhs' mb resRep alts)
                  else (,) s2 (CLet n rep rhs' body');
                _ -> (,) s2 (CLet n rep rhs' body')
              }
          }
      };
    CLetRec defs body ->
      let {
        goDefs s ds =
          case ds of {
            [] -> (,) s [];
            (:) ((,,) n rep rhs) rest ->
              case (if isStaticDataCore rhs then (,) s rhs else recur JoinPure s rhs) of {
                (,) s1 rhs' ->
                  case goDefs s1 rest of {
                    (,) s2 rest' -> (,) s2 ((:) ((,,) n rep rhs') rest')
                  }
              }
          }
      } in case goDefs seed defs of {
        (,) s1 defs' ->
          case recur kind s1 body of { (,) s2 body' -> (,) s2 (CLetRec defs' body') }
      };
    CJoin jKind j ps rhs body ->
      case recur jKind seed rhs of {
        (,) s1 rhs' ->
          case recur jKind s1 body of {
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
              case recur jKind s rhs of {
                (,) s1 rhs' ->
                  case goDefs s1 rest of {
                    (,) s2 rest' -> (,) s2 ((:) ((,,) j ps rhs') rest')
                  }
              }
          }
      } in case goDefs seed defs of {
        (,) s1 defs' ->
          case recur jKind s1 body of {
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
    CCase scrut mb resRep alts ->
      case recur JoinPure seed scrut of {
        (,) s1 scrut' ->
          case goAlts kind s1 alts of {
            (,) s2 alts' ->
              case scrut' of {
                -- Rule 1: Abortive jump absorbs enclosing case
                CJump j args -> (,) (L.advanceIdentity s2 1) (CJump j args);
                _ ->
                  case selectKnownCore scrut' mb alts' of {
                    Just reduced -> recur kind (L.advanceIdentity s2 1) reduced;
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
                                               let { rhsJoin = CCase (CVar rName) mb resRep fbAlts } in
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
                      else (,) s2 (CCase scrut' mb resRep alts')
                  }
              }
          }
      };
    CApp (CApp (CApp (CPrim PIfThenElse) cond) y) n ->
      case recur JoinPure seed cond of {
        (,) s1 cond' ->
          case recur kind s1 y of {
            (,) s2 y' ->
              case recur kind s2 n of {
                (,) s3 n' ->
                  case cond' of {
                    CJump j jargs -> (,) (L.advanceIdentity s3 1) (CJump j jargs);
                    CBool True -> (,) (L.advanceIdentity s3 1) y';
                    CBool False -> (,) (L.advanceIdentity s3 1) n';
                    _ ->
                      if isBranchingCore y' && remainingCoreSize 24 n' < 0 then
                        let {
                          failName = XName s3 "join.fail";
                          s4 = L.advanceIdentity s3 1
                        } in case replaceFallthroughCore strictReps 4 n' failName y' of {
                          Just y'' ->
                            (,) s4 (CJoin kind failName [] n'
                              (CApp (CApp (CApp (CPrim PIfThenElse) cond') y'') (CJump failName [])));
                          Nothing -> (,) s3 (CApp (CApp (CApp (CPrim PIfThenElse) cond') y') n')
                        }
                      else (,) s3 (CApp (CApp (CApp (CPrim PIfThenElse) cond') y') n')
                  }
              }
          }
      };
    CApp (CPrim PRunST) act ->
      case recur JoinST seed act of {
        (,) s1 act' -> (,) s1 (CApp (CPrim PRunST) act')
      };
    CApp (CApp (CPrim PSTBind) act) (CLam x xRep next) ->
      let { stKind = if eqJoinKind kind JoinST then JoinST else JoinPure } in
      case recur stKind seed act of {
        (,) s1 act' ->
          case recur stKind s1 next of {
            (,) s2 next' ->
              (,) s2 (CApp (CApp (CPrim PSTBind) act') (CLam x xRep next'))
          }
      };
    CApp (CApp (CPrim PIOBind) act) (CLam x xRep next) ->
      let { wasDirect = eqJoinKind kind JoinIO && isDirectIOAction act } in
      case recur JoinPure seed act of {
        (,) s1 act0 ->
          case (if wasDirect && L.not (isDirectIOAction act0) then (,) seed act else (,) s1 act0) of {
            (,) s1' act' ->
              case recur JoinIO s1' next of {
                (,) s2 next' ->
                  (,) s2 (CApp (CApp (CPrim PIOBind) act') (CLam x xRep next'))
              }
          }
      };
    CApp _ _ ->
      case applications expr of {
        (,) fn args ->
          case recur JoinPure seed fn of {
            (,) s1 fn' ->
              case goList JoinPure s1 args of {
                (,) s2 args' ->
                  case fn' of {
                    -- Rule 1: Abortive jump absorbs enclosing application
                    CJump j jargs -> (,) (L.advanceIdentity s2 1) (CJump j jargs);
                    _ ->
                      let { rebuilt = mkApp fn' args' } in
                      case rebuilt of {
                        CApp (CPrim PRunST) act' ->
                          if hasJoin act'
                          then (,) (L.advanceIdentity s2 1) (CApp (CPrim PRunST) (eraseJoinsCore act'))
                          else (,) s2 rebuilt;
                        CApp (CApp (CPrim PSTBind) act') (CLam x xRep next') ->
                          if eqJoinKind kind JoinST && (hasJoin act' || hasJoin next')
                          then (,) (L.advanceIdentity s2 1)
                            (CApp (CApp (CPrim PSTBind) (eraseJoinsCore act'))
                              (CLam x xRep (eraseJoinsCore next')))
                          else (,) s2 rebuilt;
                        CApp (CApp (CPrim PIOBind) act') (CLam x xRep next') ->
                          if hasJoin next'
                          then (,) (L.advanceIdentity s2 1)
                            (CApp (CApp (CPrim PIOBind) act')
                              (CLam x xRep (eraseJoinsCore next')))
                          else (,) s2 rebuilt;
                        CApp (CApp (CApp (CPrim PIfThenElse) cond') yes') no' ->
                          if L.not (eqJoinKind kind JoinPure) && (hasJoin yes' || hasJoin no')
                          then (,) (L.advanceIdentity s2 1)
                            (CApp (CApp (CApp (CPrim PIfThenElse) cond')
                              (eraseJoinsCore yes'))
                              (eraseJoinsCore no'))
                          else (,) s2 rebuilt;
                        _ -> (,) s2 rebuilt
                      }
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
        CInt _ -> (,) [] True;
        CDouble _ -> (,) [] True;
        CBool _ -> (,) [] True;
        CString _ -> (,) [] True;
        CPrim _ -> (,) [] True;
        CCon _ -> (,) [] True;
        CLam _ _ _ -> (,) [] True;
        CLet n _ r b ->
          demand (IM.insert (X.nameId n) (demand local r) local) b;
        CLetRec ds b ->
          let { l' = L.foldlStrict (\m ((,,) n _ _) -> IM.insert (X.nameId n) ((,) [] False) m) local ds } in
          demand l' b;
        CJoin JoinPure _ _ _ b -> demand local b;
        CJoinRec JoinPure _ b -> demand local b;
        CCase s mb _ alts ->
          let { headD = demand local s } in
          case (,) mb alts of {
            (,) Nothing ((:) (CoreAlt (XDefaultPattern Nothing) b) []) ->
              appendD headD (demand local b);
            _ -> (,) (L.fst headD) False
          };
        CApp _ _ ->
          case applications term of {
            (,) (CPrim PIfThenElse) ((:) cond ((:) _ ((:) _ []))) ->
              (,) (L.fst (demand local cond)) False;
            (,) (CPrim p) args ->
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
      stFlags = scanSTOptimizeFlagsCore expr;
      strictReps = L.fst stFlags;
      hasLeftST = L.snd stFlags;
      seed0 = L.advanceIdentity (maxCoreIdentity expr) 1;
      optimizeUnit insideFn s0 term =
        if isStaticDataCore term then (,) s0 term
        else case (if hasLeftST then rightAssociateMonadicBind s0 term else (,) s0 term) of {
          (,) s0' term0 ->
            let { c1 = contifyCore insideFn JoinPure protected term0 } in
            case simplifyCoreWith strictReps JoinPure s0' c1 of {
              (,) s1 m1 ->
                if s1 == s0' then
                  if hasJoin m1 then (,) s1 m1 else (,) s0' term0
                else let { c2 = contifyCore insideFn JoinPure protected m1 } in
                  simplifyCoreWith strictReps JoinPure s1 c2
            }
        };
      optimizeTop s0 term =
        case term of {
          CLet n rep rhs body ->
            case optimizeUnit True s0 rhs of {
              (,) s1 rhs' ->
                case optimizeTop s1 body of {
                  (,) s2 body' ->
                    case body' of {
                      CCase (CVar v) _ _ _ ->
                        if X.nameId v == X.nameId n
                        then simplifyCoreWith strictReps JoinPure s2 (CLet n rep rhs' body')
                        else (,) s2 (CLet n rep rhs' body');
                      _ -> (,) s2 (CLet n rep rhs' body')
                    }
                }
            };
          CLetRec defs body ->
            let {
              goDefs s ds =
                case ds of {
                  [] -> (,) s [];
                  (:) ((,,) n rep rhs) rest ->
                    case optimizeUnit True s rhs of {
                      (,) s1 rhs' ->
                        case goDefs s1 rest of {
                          (,) s2 rest' -> (,) s2 ((:) ((,,) n rep rhs') rest')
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
    else let {
      stFlags = scanSTOptimizeFlagsCore expr;
      strictReps = L.fst stFlags;
      hasLeftST = L.snd stFlags
    } in case (if hasLeftST then rightAssociateMonadicBind seed expr else (,) seed expr) of {
      (,) s0 expr0 ->
        let {
          c1 = contifyCore True JoinPure protected expr0
        } in
          case simplifyCoreWith strictReps JoinPure s0 c1 of {
            (,) s1 m1 ->
              if s1 == s0 then
                if hasJoin m1 then (,) s1 m1 else (,) s0 expr0
              else let { c2 = contifyCore True JoinPure protected m1 } in
                simplifyCoreWith strictReps JoinPure s1 c2
          }
    };

  -- Unified top-level CoreExpr optimizer + optional CoreLint verification.
  -- Skips pure static data RHSs (e.g. 10 MiB BuiltinPreludeData) with zero extra
  -- conversion and keeps the entire program in Bootstrap.RuntimeIR.CoreExpr.
  optimizeProgramCore :: Bool -> IntSet -> CoreExpr -> Either String CoreExpr;
  optimizeProgramCore runLint protected expr =
    let {
      opt = optimizeCore protected expr
    } in
    if runLint
    then case coreLint opt of {
      Left err -> Left err;
      Right () -> Right opt
    }
    else Right opt
}
