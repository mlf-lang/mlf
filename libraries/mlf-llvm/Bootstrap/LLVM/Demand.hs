-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.Demand
  (FieldDemand(..), ArgDemand(..), FieldCpr(..), ReturnCpr(..),
   EvalContext(..), WorkerDemand(..), EvalStep(..), UnboxPlan(..),
   eqFieldDemand, eqArgDemand, eqFieldCpr, eqReturnCpr, eqWorkerDemand,
   contextFromJoinKind, joinKindFromContext,
   wdArgs, wdOrderedPrefix, wdComplete, wdReturn,
   orderedDemandIn, orderedDemandInWithWrappers, orderedDemandCore,
   analyzeWorkerDemands, analyzeWorkerDemandsWithCore,
   prodCaseFieldBinders,
   callSiteEvalPlan, callSiteEvalPlanWithCaptures,
   planPrivateUnbox, maxProdUnpackArity, maxUnboxedRegisters) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.X.Syntax as X;
  import qualified Bootstrap.LLVM.Core as Core;
  import qualified Bootstrap.LLVM.Optimize as O;
  import qualified Bootstrap.LLVM.Analysis as A;
  import qualified Bootstrap.LLVM.ConstructorFacts as CF;
  import qualified Bootstrap.LLVM.ScalarHint as SH;

  -- Depth <= 2 compact demand lattice (no nested ProdUnpack).
  data FieldDemand = FAbs | FLazy | FStrict;
  data ArgDemand = Abs | Lazy | HeadStrict | ProdUnpack String ([] FieldDemand) ([] Int);
  data FieldCpr = CprUnknown | CprWhnf | CprDouble;
  -- Cross-function $w return CPR is locked to 2-register shapes in M2:
  --   CprProd ctor arity fieldCprs  (arity in 1..2: {ptr,ptr}/{double,ptr}/{i64,i64})
  --   CprSum1 [(ctor, (tag, arity))] (1..2 ctors, each arity <= 1: {i64,ptr})
  data ReturnCpr
    = CprTop
    | CprProd String Int ([] FieldCpr)
    | CprSum1 ([] ((,) String ((,) Int Int)));
  data EvalContext = PureValue | ImmediateST | ImmediateIO;

  contextFromJoinKind :: Core.JoinKind -> EvalContext;
  contextFromJoinKind kind =
    case kind of {
      Core.JoinPure -> PureValue;
      Core.JoinST -> ImmediateST;
      Core.JoinIO -> ImmediateIO
    };

  joinKindFromContext :: EvalContext -> Core.JoinKind;
  joinKindFromContext ctx =
    case ctx of {
      PureValue -> Core.JoinPure;
      ImmediateST -> Core.JoinST;
      ImmediateIO -> Core.JoinIO
    };

  data WorkerDemand = WorkerDemand ([] ArgDemand) ([] XName) Bool ReturnCpr;

  data EvalStep
    = ForceParam Int
    | UnpackParam Int String ([] FieldDemand) ([] Int)
    | ForceCapture Int;
  data UnboxPlan = UnboxPlan ([] ArgDemand) ([] EvalStep) ([] Int) ReturnCpr;

  wdArgs :: WorkerDemand -> [] ArgDemand;
  wdArgs (WorkerDemand args _ _ _) = args;

  wdOrderedPrefix :: WorkerDemand -> [] XName;
  wdOrderedPrefix (WorkerDemand _ prefix _ _) = prefix;

  wdComplete :: WorkerDemand -> Bool;
  wdComplete (WorkerDemand _ _ complete _) = complete;

  wdReturn :: WorkerDemand -> ReturnCpr;
  wdReturn (WorkerDemand _ _ _ ret) = ret;

  maxProdUnpackArity :: Int;
  maxProdUnpackArity = 4;

  maxUnboxedRegisters :: Int;
  maxUnboxedRegisters = 6;

  eqFieldDemand :: FieldDemand -> FieldDemand -> Bool;
  eqFieldDemand a b =
    case a of {
      FAbs -> case b of { FAbs -> True; _ -> False };
      FLazy -> case b of { FLazy -> True; _ -> False };
      FStrict -> case b of { FStrict -> True; _ -> False }
    };

  eqArgDemand :: ArgDemand -> ArgDemand -> Bool;
  eqArgDemand a b =
    case a of {
      Abs -> case b of { Abs -> True; _ -> False };
      Lazy -> case b of { Lazy -> True; _ -> False };
      HeadStrict -> case b of { HeadStrict -> True; _ -> False };
      ProdUnpack c1 fs1 ord1 ->
        case b of {
          ProdUnpack c2 fs2 ord2 ->
            eqString c1 c2 && L.eqList eqFieldDemand fs1 fs2 && L.eqList (==) ord1 ord2;
          _ -> False
        }
    };

  eqFieldCpr :: FieldCpr -> FieldCpr -> Bool;
  eqFieldCpr a b =
    case a of {
      CprUnknown -> case b of { CprUnknown -> True; _ -> False };
      CprWhnf -> case b of { CprWhnf -> True; _ -> False };
      CprDouble -> case b of { CprDouble -> True; _ -> False }
    };

  eqCtorRow :: (,) String ((,) Int Int) -> (,) String ((,) Int Int) -> Bool;
  eqCtorRow ((,) c1 ((,) t1 a1)) ((,) c2 ((,) t2 a2)) =
    eqString c1 c2 && t1 == t2 && a1 == a2;

  eqReturnCpr :: ReturnCpr -> ReturnCpr -> Bool;
  eqReturnCpr a b =
    case a of {
      CprTop -> case b of { CprTop -> True; _ -> False };
      CprProd c1 k1 fs1 ->
        case b of {
          CprProd c2 k2 fs2 -> eqString c1 c2 && k1 == k2 && L.eqList eqFieldCpr fs1 fs2;
          _ -> False
        };
      CprSum1 rows1 ->
        case b of {
          CprSum1 rows2 -> L.eqList eqCtorRow rows1 rows2;
          _ -> False
        }
    };

  eqWorkerDemand :: WorkerDemand -> WorkerDemand -> Bool;
  eqWorkerDemand (WorkerDemand a1 p1 c1 r1) (WorkerDemand a2 p2 c2 r2) =
    L.eqList eqArgDemand a1 a2 &&
    A.sameNames p1 p2 &&
    c1 == c2 &&
    eqReturnCpr r1 r2;

  -- Iron Law 3: Strictify monadic primitive scalar arguments ONLY inside
  -- immediately executing ST/IO contexts. Never alter global primitiveStrict.
  immediatePrimitiveArgStrictness :: EvalContext -> Primitive -> Maybe ([] Bool);
  immediatePrimitiveArgStrictness ctx p =
    case ctx of {
      PureValue -> Nothing;
      ImmediateST ->
        case p of {
          PNewSTArray -> Just [True, False];
          PReadSTArray -> Just [True, True];
          PWriteSTArray -> Just [True, True, False];
          PLengthSTArray -> Just [True];
          PFreezeSTArray -> Just [True];
          _ -> Nothing
        };
      ImmediateIO ->
        case p of {
          PNewIntArray -> Just [True, True];
          PReadIntArray -> Just [True, True];
          PWriteIntArray -> Just [True, True, True];
          PLengthIntArray -> Just [True];
          PNewDoubleArray -> Just [True, True];
          PReadDoubleArray -> Just [True, True];
          PWriteDoubleArray -> Just [True, True, True];
          PLengthDoubleArray -> Just [True];
          PNewByteArray -> Just [True, True];
          PReadByteArray -> Just [True, True];
          PWriteByteArray -> Just [True, True, True];
          PLengthByteArray -> Just [True];
          PPrintInt -> Just [True];
          PPutStr -> Just [True];
          PPutStrLn -> Just [True];
          PPutErr -> Just [True];
          PPutBytes -> Just [True, True, True];
          PByteArrayFromString -> Just [True];
          PByteArrayDigest -> Just [True];
          PByteArrayCRC32 -> Just [True, True, True];
          PByteArrayEqual -> Just [True, True];
          _ -> Nothing
        }
    };

  evalStrictArgs :: EvalContext -> IntSet -> Map String ((,) Int Int) ->
                    IntMap ((,) Int ([] Int)) -> Map XName A.WorkerFunction ->
                    Map XName A.EntryDemand -> [] ((,) Bool XErased) -> A.EntryDemand;
  evalStrictArgs _ staticWhnf families direct fs local pairs =
    L.foldlStrict
      (\acc ((,) isStrict arg) ->
         if isStrict
         then A.appendDemand acc (orderedDemandIn PureValue staticWhnf families direct fs local arg)
         else acc)
      (A.EntryDemand [] True)
      pairs;

  -- Context-aware ordered entry demand. Preserves exact W5-1B-1 panic-order
  -- semantics in PureValue and adds immediate-block ST/IO scalar strictness
  -- only inside PRunST / executeST / executeIO contexts.
  orderedDemandIn :: EvalContext -> IntSet -> Map String ((,) Int Int) ->
                     IntMap ((,) Int ([] Int)) -> Map XName A.WorkerFunction ->
                     Map XName A.EntryDemand -> XErased -> A.EntryDemand;
  orderedDemandIn ctx staticWhnf families direct fs local expression =
    orderedDemandInWithWrappers IM.empty ctx staticWhnf families direct fs local expression;

  orderedDemandInWithWrappers :: IntMap ((,) String ([] Bool)) -> EvalContext -> IntSet ->
                                 Map String ((,) Int Int) -> IntMap ((,) Int ([] Int)) ->
                                 Map XName A.WorkerFunction -> Map XName A.EntryDemand ->
                                 XErased -> A.EntryDemand;
  orderedDemandInWithWrappers wrappers ctx staticWhnf families direct fs local expression =
    let {
      pureEval = orderedDemandInWithWrappers wrappers PureValue staticWhnf families direct fs;
      sameEval = orderedDemandInWithWrappers wrappers ctx staticWhnf families direct fs
    } in
    case expression of {
      XEVar name ->
        case ctx of {
          PureValue ->
            if M.member O.compareName name fs || IS.member (O.nameId name) staticWhnf
            then A.EntryDemand [] True
            else case M.lookup O.compareName name local of {
              Just demand -> demand;
              Nothing -> A.EntryDemand ((:) name []) True
            };
          -- Executing an unknown ST/IO action variable forces the action then
          -- performs an opaque effect (barrier).
          _ ->
            A.barrierAfter
              (if M.member O.compareName name fs || IS.member (O.nameId name) staticWhnf
               then A.EntryDemand [] True
               else case M.lookup O.compareName name local of {
                 Just demand -> demand;
                 Nothing -> A.EntryDemand ((:) name []) True
               })
        };
      XEInt _ -> A.EntryDemand [] True;
      XEDouble _ -> A.EntryDemand [] True;
      XEBool _ -> A.EntryDemand [] True;
      XEString _ -> A.EntryDemand [] True;
      XEPrimitive _ -> A.EntryDemand [] True;
      XEConstructor _ -> A.EntryDemand [] True;
      XEAbs _ _ -> A.EntryDemand [] True;
      XEEvidenceHole _ -> A.EntryDemand [] False;
      XELet name rhs body ->
        let {
          rhsDemand = A.sharedDemand (pureEval local rhs);
          nextLocal = M.insert O.compareName name rhsDemand local
        } in sameEval nextLocal body;
      XELetRec bindings body ->
        let {
          nextLocal =
            L.foldlStrict
              (\acc ((,) name _) -> M.insert O.compareName name (A.EntryDemand [] False) acc)
              local
              bindings
        } in sameEval nextLocal body;
      XECase subject [] ->
        A.barrierAfter (pureEval local subject);
      XECase subject ((:) (XErasedAlternative (XDefaultPattern optional) body) []) ->
        case optional of {
          Nothing -> sameEval local body;
          Just name ->
            let {
              subDemand = A.sharedDemand (pureEval local subject)
            } in sameEval (M.insert O.compareName name subDemand local) body
        };
      XECase subject alternatives ->
        let {
          headDemand = pureEval local subject;
          branchOf (XErasedAlternative pat body) =
            let {
              branchLocal =
                case pat of {
                  XConstructorPattern _ fields ->
                    L.foldlStrict
                      (\acc field ->
                         case field of {
                           Just n -> M.insert O.compareName n (A.EntryDemand [] False) acc;
                           Nothing -> acc
                         })
                      local
                      fields;
                  XDefaultPattern (Just n) ->
                    M.insert O.compareName n (A.EntryDemand [] True) local;
                  XDefaultPattern Nothing -> local
                }
            } in sameEval branchLocal body
        } in
        if A.isExhaustiveCase families alternatives
        then A.branchDemand headDemand (L.map branchOf alternatives)
        else A.barrierAfter headDemand;
      XEApp _ _ ->
        orderedAppIn wrappers ctx staticWhnf families direct fs local expression
    };

  orderedAppIn :: IntMap ((,) String ([] Bool)) -> EvalContext -> IntSet -> Map String ((,) Int Int) ->
                  IntMap ((,) Int ([] Int)) -> Map XName A.WorkerFunction ->
                  Map XName A.EntryDemand -> XErased -> A.EntryDemand;
  orderedAppIn wrappers ctx staticWhnf families direct fs local expression =
    let {
      pureEval = orderedDemandInWithWrappers wrappers PureValue staticWhnf families direct fs;
      sameEval = orderedDemandInWithWrappers wrappers ctx staticWhnf families direct fs
    } in
    case O.applications expression of {
      (,) (XEPrimitive PIfThenElse) [condition, yes, no] ->
        A.branchDemand (pureEval local condition) [sameEval local yes, sameEval local no];
      (,) (XEPrimitive PSeq) [first, next] ->
        A.appendDemand (pureEval local first) (sameEval local next);
      (,) (XEPrimitive PRunST) [action] ->
        A.barrierAfter (orderedDemandInWithWrappers wrappers ImmediateST staticWhnf families direct fs local action);
      (,) (XEPrimitive PSTToIO) [action] ->
        case ctx of {
          ImmediateIO ->
            A.barrierAfter (orderedDemandInWithWrappers wrappers ImmediateST staticWhnf families direct fs local action);
          _ -> A.EntryDemand [] False
        };
      (,) (XEPrimitive PSTReturn) [_] ->
        case ctx of {
          ImmediateST -> A.EntryDemand [] True;
          _ -> A.EntryDemand [] False
        };
      (,) (XEPrimitive PIOReturn) [_] ->
        case ctx of {
          ImmediateIO -> A.EntryDemand [] True;
          _ -> A.EntryDemand [] False
        };
      (,) (XEPrimitive PSTBind) [act, next] ->
        case ctx of {
          ImmediateST ->
            let {
              actDemand = orderedDemandInWithWrappers wrappers ImmediateST staticWhnf families direct fs local act
            } in
            case next of {
              XEAbs n body ->
                A.appendDemand actDemand
                  (orderedDemandInWithWrappers wrappers ImmediateST staticWhnf families direct fs
                     (M.insert O.compareName n (A.EntryDemand [] False) local)
                     body);
              _ -> A.barrierAfter actDemand
            };
          _ -> A.EntryDemand [] False
        };
      (,) (XEPrimitive PIOBind) [act, next] ->
        case ctx of {
          ImmediateIO ->
            let {
              actDemand = orderedDemandInWithWrappers wrappers ImmediateIO staticWhnf families direct fs local act
            } in
            case next of {
              XEAbs n body ->
                A.appendDemand actDemand
                  (orderedDemandInWithWrappers wrappers ImmediateIO staticWhnf families direct fs
                     (M.insert O.compareName n (A.EntryDemand [] False) local)
                     body);
              _ -> A.barrierAfter actDemand
            };
          _ -> A.EntryDemand [] False
        };
      (,) (XEPrimitive p) arguments ->
        case immediatePrimitiveArgStrictness ctx p of {
          Just strictMask ->
            if L.length arguments == L.length strictMask
            then A.barrierAfter
              (evalStrictArgs ctx staticWhnf families direct fs local (L.zip strictMask arguments))
            else A.EntryDemand [] False;
          Nothing ->
            if L.length arguments < P.primitiveArity p
            then A.EntryDemand [] True
            else if L.length arguments /= P.primitiveArity p
                 then A.EntryDemand [] False
                 else if L.not (P.primitiveStrict p)
                      then A.EntryDemand [] False
                      else let {
                        demand =
                          L.foldlStrict
                            (\acc arg -> A.appendDemand acc (pureEval local arg))
                            (A.EntryDemand [] True)
                            arguments
                      } in
                      if A.entryTotalPrimitive p then demand else A.barrierAfter demand
        };
      (,) (XEConstructor _) _ -> A.EntryDemand [] True;
      (,) (XEVar name) arguments ->
        case IM.lookup (O.nameId name) wrappers of {
          Just ((,) _ strictBits) ->
            if L.length arguments == L.length strictBits
            then L.foldlStrict
              (\acc ((,) isStrict arg) ->
                 if isStrict then A.appendDemand acc (pureEval local arg) else acc)
              (A.EntryDemand [] True)
              (L.zip strictBits arguments)
            else if L.length arguments < L.length strictBits
                 then A.EntryDemand [] True
                 else A.EntryDemand [] False;
          Nothing ->
            case M.lookup O.compareName name fs of {
              Just function ->
                if L.length arguments < L.length (A.parameters function)
                then A.EntryDemand [] True
                else if L.length arguments /= L.length (A.parameters function)
                     then A.EntryDemand [] False
                     else let {
                       callDemand =
                         A.entryWorkerArgumentsUsingWith staticWhnf families direct fs local
                       function arguments (A.entryOrder function)
                 } in
                 case ctx of {
                   PureValue -> callDemand;
                   _ -> A.barrierAfter callDemand
                 };
          Nothing ->
            if IM.null direct
            then A.barrierAfter (pureEval local (XEVar name))
            else case IM.lookup (O.nameId name) direct of {
              Just ((,) arity order) ->
                if L.length arguments < arity
                then A.EntryDemand [] True
                else if L.length arguments /= arity
                     then A.EntryDemand [] False
                     else A.entryDirectArguments staticWhnf families direct fs local arguments order;
               Nothing -> A.barrierAfter (pureEval local (XEVar name))
            }
            }
        };
      (,) fn _ -> A.barrierAfter (pureEval local fn)
    };

  -- Direct CoreExpr ordered entry demand (handles CJoin/CJoinRec/CJump,
  -- always-strict CCase, and saturated wrapperIds strict-constructor calls).
  orderedDemandCore :: IntMap ((,) String ([] Bool)) -> EvalContext -> IntSet ->
                       Map String ((,) Int Int) -> IntMap ((,) Int ([] Int)) ->
                       Map XName A.WorkerFunction -> Map XName A.EntryDemand ->
                       Core.CoreExpr -> A.EntryDemand;
  orderedDemandCore wrappers ctx staticWhnf families direct fs local expr =
    let {
      pureEval = orderedDemandCore wrappers PureValue staticWhnf families direct fs;
      sameEval = orderedDemandCore wrappers ctx staticWhnf families direct fs;
      coreExhaustive alts =
        let {
          hasDefault = L.any (\(Core.CoreAlt pat _) -> case pat of { XDefaultPattern _ -> True; _ -> False }) alts;
          ctorNames =
            L.mapMaybe
              (\(Core.CoreAlt pat _) ->
                 case pat of {
                   XConstructorPattern c _ -> Just c;
                   XDefaultPattern _ -> Nothing
                 })
              alts
        } in
        if hasDefault
        then True
        else case ctorNames of {
          [] -> False;
          (:) first _ ->
            case M.lookup compareString first families of {
              Nothing -> False;
              Just ((,) fid fsize) ->
                let {
                  seen =
                    L.foldlStrict
                      (\s c ->
                         case M.lookup compareString c families of {
                           Just ((,) cid _) -> if cid == fid then S.insert compareString c s else s;
                           Nothing -> s
                         })
                      S.empty
                      ctorNames
                } in S.size seen == fsize
            }
        }
    } in
    case expr of {
      Core.CVar name ->
        let {
          base =
            if M.member O.compareName name fs || IS.member (O.nameId name) staticWhnf
            then A.EntryDemand [] True
            else case M.lookup O.compareName name local of {
              Just d -> d;
              Nothing -> A.EntryDemand ((:) name []) True
            }
        } in case ctx of {
          PureValue -> base;
          _ -> A.barrierAfter base
        };
      Core.CLit _ -> A.EntryDemand [] True;
      Core.CPrim _ -> A.EntryDemand [] True;
      Core.CCon _ -> A.EntryDemand [] True;
      Core.CLam _ _ -> A.EntryDemand [] True;
      Core.CHole _ -> A.EntryDemand [] False;
      Core.CLet name rhs body ->
        let {
          rhsDemand = A.sharedDemand (pureEval local rhs);
          nextLocal = M.insert O.compareName name rhsDemand local
        } in sameEval nextLocal body;
      Core.CLetRec bindings body ->
        let {
          nextLocal =
            L.foldlStrict
              (\acc ((,) name _) -> M.insert O.compareName name (A.EntryDemand [] False) acc)
              local
              bindings
        } in sameEval nextLocal body;
      Core.CJoin kind _ _ _ body ->
        orderedDemandCore wrappers (contextFromJoinKind kind) staticWhnf families direct fs local body;
      Core.CJoinRec kind _ body ->
        orderedDemandCore wrappers (contextFromJoinKind kind) staticWhnf families direct fs local body;
      Core.CJump _ _ -> A.EntryDemand [] False;
      Core.CCase scrut mb alts ->
        let {
          headDemand = pureEval local scrut;
          bindScrut m =
            case mb of {
              Nothing -> m;
              Just n -> M.insert O.compareName n (A.EntryDemand [] True) m
            };
          branchOf (Core.CoreAlt pat body) =
            let {
              base = bindScrut local;
              branchLocal =
                case pat of {
                  XConstructorPattern _ fields ->
                    L.foldlStrict
                      (\acc fopt ->
                         case fopt of {
                           Just n -> M.insert O.compareName n (A.EntryDemand [] False) acc;
                           Nothing -> acc
                         })
                      base
                      fields;
                  XDefaultPattern (Just n) -> M.insert O.compareName n (A.EntryDemand [] True) base;
                  XDefaultPattern Nothing -> base
                }
            } in sameEval branchLocal body
        } in
        case alts of {
          [] -> A.barrierAfter headDemand;
          _ ->
            if coreExhaustive alts
            then A.branchDemand headDemand (L.map branchOf alts)
            else A.barrierAfter headDemand
        };
      Core.CApp fn arguments ->
        case (,) fn arguments of {
          (,) (Core.CPrim PIfThenElse) [cond, yes, no] ->
            A.branchDemand (pureEval local cond) [sameEval local yes, sameEval local no];
          (,) (Core.CPrim PSeq) [first, second] ->
            A.appendDemand (pureEval local first) (sameEval local second);
          (,) (Core.CPrim PRunST) [action] ->
            A.barrierAfter (orderedDemandCore wrappers ImmediateST staticWhnf families direct fs local action);
          (,) (Core.CPrim PSTToIO) [action] ->
            case ctx of {
              ImmediateIO ->
                A.barrierAfter (orderedDemandCore wrappers ImmediateST staticWhnf families direct fs local action);
              _ -> A.EntryDemand [] False
            };
          (,) (Core.CPrim PSTReturn) [_] ->
            case ctx of {
              ImmediateST -> A.EntryDemand [] True;
              _ -> A.EntryDemand [] False
            };
          (,) (Core.CPrim PIOReturn) [_] ->
            case ctx of {
              ImmediateIO -> A.EntryDemand [] True;
              _ -> A.EntryDemand [] False
            };
          (,) (Core.CPrim PSTBind) [act, next] ->
            case ctx of {
              ImmediateST ->
                let { actDemand = orderedDemandCore wrappers ImmediateST staticWhnf families direct fs local act } in
                case next of {
                  Core.CLam ((:) n []) body ->
                    A.appendDemand actDemand
                      (orderedDemandCore wrappers ImmediateST staticWhnf families direct fs
                         (M.insert O.compareName n (A.EntryDemand [] False) local) body);
                  _ -> A.barrierAfter actDemand
                };
              _ -> A.EntryDemand [] False
            };
          (,) (Core.CPrim PIOBind) [act, next] ->
            case ctx of {
              ImmediateIO ->
                let { actDemand = orderedDemandCore wrappers ImmediateIO staticWhnf families direct fs local act } in
                case next of {
                  Core.CLam ((:) n []) body ->
                    A.appendDemand actDemand
                      (orderedDemandCore wrappers ImmediateIO staticWhnf families direct fs
                         (M.insert O.compareName n (A.EntryDemand [] False) local) body);
                  _ -> A.barrierAfter actDemand
                };
              _ -> A.EntryDemand [] False
            };
          (,) (Core.CPrim p) _ ->
            case immediatePrimitiveArgStrictness ctx p of {
              Just strictMask ->
                if L.length arguments == L.length strictMask
                then A.barrierAfter
                  (L.foldlStrict
                     (\acc ((,) isStrict arg) ->
                        if isStrict then A.appendDemand acc (pureEval local arg) else acc)
                     (A.EntryDemand [] True)
                     (L.zip strictMask arguments))
                else A.EntryDemand [] False;
              Nothing ->
                if L.length arguments < P.primitiveArity p
                then A.EntryDemand [] True
                else if L.length arguments /= P.primitiveArity p || L.not (P.primitiveStrict p)
                     then A.EntryDemand [] False
                     else let {
                       demand =
                         L.foldlStrict
                           (\acc arg -> A.appendDemand acc (pureEval local arg))
                           (A.EntryDemand [] True)
                           arguments
                     } in if A.entryTotalPrimitive p then demand else A.barrierAfter demand
            };
          (,) (Core.CCon _) _ -> A.EntryDemand [] True;
          (,) (Core.CVar name) _ ->
            case IM.lookup (O.nameId name) wrappers of {
              Just ((,) _ strictBits) ->
                if L.length arguments == L.length strictBits
                then L.foldlStrict
                  (\acc ((,) isStrict arg) ->
                     if isStrict then A.appendDemand acc (pureEval local arg) else acc)
                  (A.EntryDemand [] True)
                  (L.zip strictBits arguments)
                else if L.length arguments < L.length strictBits
                     then A.EntryDemand [] True
                     else A.EntryDemand [] False;
              Nothing ->
                case M.lookup O.compareName name fs of {
                  Just function ->
                    if L.length arguments < L.length (A.parameters function)
                    then A.EntryDemand [] True
                    else if L.length arguments /= L.length (A.parameters function)
                         then A.EntryDemand [] False
                         else let {
                           argByParam =
                             IM.fromList (L.zip (L.map O.nameId (A.parameters function)) arguments);
                           callDemand =
                             L.foldlStrict
                               (\acc p ->
                                  case IM.lookup (O.nameId p) argByParam of {
                                    Just arg -> A.appendDemand acc (pureEval local arg);
                                    Nothing ->
                                      if L.elem O.eqName p (A.captures function)
                                      then A.appendDemand acc (pureEval local (Core.CVar p))
                                      else A.barrierAfter acc
                                  })
                               (A.EntryDemand [] True)
                               (A.entryOrder function);
                           completedCall =
                             if A.demandComplete (A.entrySummary function)
                             then callDemand
                             else A.barrierAfter callDemand
                         } in case ctx of {
                           PureValue -> completedCall;
                           _ -> A.barrierAfter completedCall
                         };
                  Nothing ->
                    case IM.lookup (O.nameId name) direct of {
                      Just ((,) arity order) ->
                        if L.length arguments < arity
                        then A.EntryDemand [] True
                        else if L.length arguments /= arity
                             then A.EntryDemand [] False
                             else A.barrierAfter
                               (L.foldlStrict
                                  (\acc idx ->
                                     case L.at idx arguments of {
                                       Just arg -> A.appendDemand acc (pureEval local arg);
                                       Nothing -> A.barrierAfter acc
                                     })
                                  (A.EntryDemand [] True)
                                  order);
                      Nothing -> A.barrierAfter (pureEval local fn)
                    }
                }
            };
          _ -> A.barrierAfter (pureEval local fn)
        }
    };

  -- Strict O(N) free-variable presence check (tail-recursive worklist).
  occursFreeId :: Int -> XErased -> Bool;
  occursFreeId target root =
    let {
      patBinds pat =
        case pat of {
          XDefaultPattern Nothing -> False;
          XDefaultPattern (Just n) -> O.nameId n == target;
          XConstructorPattern _ fields ->
            L.any (\opt -> case opt of { Just n -> O.nameId n == target; Nothing -> False }) fields
        };
      go work =
        case work of {
          [] -> False;
          (:) term rest ->
            case term of {
              XEVar n -> if O.nameId n == target then True else go rest;
              XEAbs n body -> if O.nameId n == target then go rest else go ((:) body rest);
              XEApp f a -> go ((:) f ((:) a rest));
              XELet n rhs body ->
                if O.nameId n == target
                then go ((:) rhs rest)
                else go ((:) rhs ((:) body rest));
              XELetRec defs body ->
                if L.any (\((,) n _) -> O.nameId n == target) defs
                then go rest
                else go (L.foldr (\((,) _ rhs) w -> (:) rhs w) ((:) body rest) defs);
              XECase scrut alts ->
                let {
                  armWork =
                    L.foldr
                      (\(XErasedAlternative pat body) w ->
                         if patBinds pat then w else (:) body w)
                      rest
                      alts
                } in go ((:) scrut armWork);
              XEInt _ -> go rest;
              XEDouble _ -> go rest;
              XEBool _ -> go rest;
              XEString _ -> go rest;
              XEPrimitive _ -> go rest;
              XEEvidenceHole _ -> go rest;
              XEConstructor _ -> go rest
            }
        }
    } in go ((:) root []);

  -- Locate a dominating single-product case scrutinizing parameter `target`
  -- without crossing any branch, lambda, or shadowing of `target`.
  data ProdCaseSite = ProdCaseSite String ([] (Maybe XName)) XErased;

  findDominatingProdCase :: Map String ((,) Int Int) ->
                            Map String ((,) Int Int) ->
                            Int -> XErased -> Maybe ProdCaseSite;
  findDominatingProdCase constructors families target expr =
    case expr of {
      XECase (XEVar scrut) ((:) (XErasedAlternative (XConstructorPattern ctor fields) body) []) ->
        if O.nameId scrut == target
        then case M.lookup compareString ctor constructors of {
          Just ((,) _ arity) ->
            case M.lookup compareString ctor families of {
              Just ((,) _ 1) ->
                if arity >= 1 && arity <= maxProdUnpackArity &&
                   L.length fields == arity &&
                   L.not (occursFreeId target body)
                then Just (ProdCaseSite ctor fields body)
                else Nothing;
              _ -> Nothing
            };
          Nothing -> Nothing
        }
        else Nothing;
      XELet n rhs body ->
        if O.nameId n == target || occursFreeId target rhs
        then Nothing
        else findDominatingProdCase constructors families target body;
      XEApp _ _ ->
        case O.applications expr of {
          (,) (XEPrimitive PSeq) [first, next] ->
            if occursFreeId target first
            then Nothing
            else findDominatingProdCase constructors families target next;
          _ -> Nothing
        };
      _ -> Nothing
    };

  -- Return the field binders of a dominating single-product case scrutinizing
  -- parameter `target` so WorkerWrapper can assign unboxed Core.RepF64 to
  -- proven FStrict Double fields without modifying FieldDemand or Codegen.hs.
  prodCaseFieldBinders :: Map String ((,) Int Int) ->
                          Map String ((,) Int Int) ->
                          Int -> XErased -> Maybe ([] (Maybe XName));
  prodCaseFieldBinders constructors families target expr =
    case findDominatingProdCase constructors families target expr of {
      Just (ProdCaseSite _ fields _) -> Just fields;
      Nothing -> Nothing
    };

  -- Leading contiguous prefix of `names` that belong exclusively to pattern
  -- field binders, preserving exact first-force field index order and stopping
  -- immediately at any outer parameter, capture, or panic barrier.
  leadingFieldOrder :: IntMap Int -> [] XName -> [] Int;
  leadingFieldOrder fieldIdxById names =
    let {
      go seen rev remaining =
        seq seen
          (case remaining of {
             [] -> L.reverse rev;
             (:) n rest ->
               let { nid = O.nameId n } in
               case IM.lookup nid fieldIdxById of {
                 Just idx ->
                   if IS.member idx seen
                   then go seen rev rest
                   else go (IS.insert idx seen) ((:) idx rev) rest;
                 Nothing -> L.reverse rev
               }
           })
    } in go IS.empty [] names;

  inferProdFieldDemands :: EvalContext -> IntSet -> Map String ((,) Int Int) ->
                           IntMap ((,) Int ([] Int)) -> Map XName A.WorkerFunction ->
                           CF.ConstructorFieldFacts ->
                           String -> [] (Maybe XName) -> XErased -> (,) ([] FieldDemand) ([] Int);
  inferProdFieldDemands ctx staticWhnf families direct fs ctorFacts ctor fields body =
    let {
      indexedFields = L.zip (L.range 0 (L.length fields - 1)) fields;
      fieldIdxById =
        L.foldlStrict
          (\acc ((,) idx opt) ->
             case opt of {
               Nothing -> acc;
               Just n ->
                 let { next = IM.insert (O.nameId n) idx acc } in seq next next
             })
          IM.empty
          indexedFields;
      -- Analyze `body` with fields left unbound in `local` so each field force
      -- appears explicitly in `demandNames armDemand` at its true position.
      armDemand = orderedDemandIn ctx staticWhnf families direct fs M.empty body;
      rawOrder = leadingFieldOrder fieldIdxById (A.demandNames armDemand);
      strictByOrder = IS.fromList rawOrder;
      classifyField ((,) idx opt) =
        case opt of {
          Nothing -> FAbs;
          Just n ->
            let { nid = O.nameId n } in
            if L.not (occursFreeId nid body)
            then FAbs
            else if CF.isFieldStrict ctorFacts ctor idx || IS.member idx strictByOrder
                 then FStrict
                 else FLazy
        };
      fieldDemands = L.map classifyField indexedFields;
      fieldOrder =
        L.filter
          (\idx ->
             case L.at idx fieldDemands of {
               Just FStrict -> True;
               _ -> False
             })
          rawOrder
    } in (,) fieldDemands fieldOrder;

  argRegisterWidth :: ArgDemand -> Int;
  argRegisterWidth d =
    case d of {
      Abs -> 0;
      Lazy -> 1;
      HeadStrict -> 1;
      ProdUnpack _ fields _ ->
        L.foldlStrict
          (\acc fd -> case fd of { FAbs -> acc; _ -> acc + 1 })
          0
          fields
    };

  -- Enforce register budget (<= maxUnboxedRegisters including captures).
  -- Demotes excess ProdUnpack params back to HeadStrict deterministically.
  capRegisterBudget :: Int -> [] ArgDemand -> [] ArgDemand;
  capRegisterBudget captureCount args =
    let {
      totalWidth ds =
        L.foldlStrict (\acc d -> acc + argRegisterWidth d) captureCount ds;
      demote rev remaining budget =
        case remaining of {
          [] -> L.reverse rev;
          (:) d rest ->
            case d of {
              ProdUnpack _ _ _ ->
                let { w = argRegisterWidth d } in
                if budget > maxUnboxedRegisters && w > 1
                then demote ((:) HeadStrict rev) rest (budget - w + 1)
                else demote ((:) d rev) rest budget;
              _ -> demote ((:) d rev) rest budget
            }
        }
    } in
    let { initial = totalWidth args } in
    if initial <= maxUnboxedRegisters
    then args
    else demote [] args initial;

  -- 2-Register Return CPR analysis (locks cross-function CprProd to arity <= 2).
  fieldIsWhnfAtom :: IntSet -> Map XName A.WorkerFunction -> XErased -> Bool;
  fieldIsWhnfAtom knownWhnf fs expr =
    case expr of {
      XEVar n -> IS.member (O.nameId n) knownWhnf || M.member O.compareName n fs;
      XEInt _ -> True;
      XEDouble _ -> True;
      XEBool _ -> True;
      XEString _ -> True;
      XEPrimitive _ -> True;
      XEConstructor _ -> True;
      XEAbs _ _ -> True;
      _ -> False
    };

  classifyFieldCpr :: Map String ((,) Int Int) -> Map String ((,) Int Int) ->
                      IntMap SH.ScalarHint -> IntSet -> Map XName A.WorkerFunction ->
                      CF.ConstructorFieldFacts -> String -> Int -> XErased -> FieldCpr;
  classifyFieldCpr constructors families hints knownWhnf fs ctorFacts ctor idx arg =
    let {
      isWhnf = CF.isFieldStrict ctorFacts ctor idx || fieldIsWhnfAtom knownWhnf fs arg
    } in
    if L.not isWhnf
    then CprUnknown
    else case SH.exprHint constructors families hints arg of {
      Just SH.HintDouble -> CprDouble;
      _ -> CprWhnf
    };

  meetFieldCpr :: FieldCpr -> FieldCpr -> FieldCpr;
  meetFieldCpr a b =
    case a of {
      CprUnknown -> CprUnknown;
      CprWhnf ->
        case b of {
          CprUnknown -> CprUnknown;
          _ -> CprWhnf
        };
      CprDouble ->
        case b of {
          CprDouble -> CprDouble;
          CprWhnf -> CprWhnf;
          CprUnknown -> CprUnknown
        }
    };

  data ReturnScan = ReturnScan (Map String ((,) Int Int)) (Map String ([] FieldCpr)) (Set XName);

  mergeFieldCprLists :: [] FieldCpr -> [] FieldCpr -> [] FieldCpr;
  mergeFieldCprLists xs ys =
    case xs of {
      [] -> [];
      (:) a ar ->
        case ys of {
          [] -> [];
          (:) b br -> (:) (meetFieldCpr a b) (mergeFieldCprLists ar br)
        }
    };

  compatibleReturnCtors :: Map String ((,) Int Int) -> Bool;
  compatibleReturnCtors ctors =
    case M.toList ctors of {
      [] -> True;
      (:) ((,) _ ((,) _ arity)) [] -> arity == 0 || arity == 1 || arity == 2;
      (:) ((,) _ ((,) t1 a1)) ((:) ((,) _ ((,) t2 a2)) []) ->
        t1 /= t2 && (a1 == 0 || a1 == 1) && (a2 == 0 || a2 == 1);
      _ -> False
    };

  mergeReturnScan :: ReturnScan -> ReturnScan -> Maybe ReturnScan;
  mergeReturnScan (ReturnScan c1 f1 k1) (ReturnScan c2 f2 k2) =
    let {
      ctors = M.union compareString c1 c2;
      fields = M.unionWith compareString mergeFieldCprLists f1 f2;
      calls = S.union O.compareName k1 k2
    } in
    if M.size ctors <= 2 && S.size calls <= 64 && compatibleReturnCtors ctors
    then Just (ReturnScan ctors fields calls)
    else Nothing;

  scanReturnCpr :: Map String ((,) Int Int) -> Map String ((,) Int Int) ->
                   IntMap SH.ScalarHint -> CF.ConstructorFieldFacts ->
                   IntMap ((,) String ([] Bool)) ->
                   Map XName A.WorkerFunction -> IntSet -> XErased -> Maybe ReturnScan;
  scanReturnCpr constructors families hints ctorFacts wrappers fs knownWhnf expr =
    case expr of {
      XELet n rhs body ->
        let {
          nextKnown =
            if fieldIsWhnfAtom knownWhnf fs rhs
            then IS.insert (O.nameId n) knownWhnf
            else knownWhnf
        } in scanReturnCpr constructors families hints ctorFacts wrappers fs nextKnown body;
      XELetRec _ body ->
        scanReturnCpr constructors families hints ctorFacts wrappers fs knownWhnf body;
      XECase _ [] -> Nothing;
      XECase _ ((:) (XErasedAlternative (XDefaultPattern Nothing) body) _) ->
        scanReturnCpr constructors families hints ctorFacts wrappers fs knownWhnf body;
      XECase scrut ((:) (XErasedAlternative (XDefaultPattern (Just n)) body) _) ->
        let {
          nextKnown =
            if fieldIsWhnfAtom knownWhnf fs scrut
            then IS.insert (O.nameId n) knownWhnf
            else knownWhnf
        } in scanReturnCpr constructors families hints ctorFacts wrappers fs nextKnown body;
      XECase _ alts ->
        L.foldlStrict
          (\acc (XErasedAlternative pat body) ->
             case acc of {
               Nothing -> Nothing;
               Just prev ->
                 let {
                   armKnown =
                     case pat of {
                       XDefaultPattern (Just n) -> IS.insert (O.nameId n) knownWhnf;
                       XConstructorPattern cname fields ->
                         L.foldlStrict
                           (\k ((,) idx opt) ->
                              case opt of {
                                Just n ->
                                  if CF.isFieldStrict ctorFacts cname idx
                                  then IS.insert (O.nameId n) k
                                  else k;
                                Nothing -> k
                              })
                           knownWhnf
                           (L.zip (L.range 0 (L.length fields - 1)) fields);
                       XDefaultPattern Nothing -> knownWhnf
                     }
                 } in
                 case scanReturnCpr constructors families hints ctorFacts wrappers fs armKnown body of {
                   Nothing -> Nothing;
                   Just found -> mergeReturnScan prev found
                 }
             })
          (Just (ReturnScan M.empty M.empty S.empty))
          alts;
      XEVar _ -> Nothing;
      _ ->
        case O.applications expr of {
          (,) (XEConstructor cname) args ->
            case M.lookup compareString cname constructors of {
              Just ((,) tag arity) ->
                if tag >= 0 && (arity == 0 || arity == 1 || arity == 2) && L.length args == arity
                then let {
                  fcprs =
                    L.map
                      (\((,) idx arg) ->
                         classifyFieldCpr constructors families hints knownWhnf fs ctorFacts cname idx arg)
                      (L.zip (L.range 0 (arity - 1)) args)
                } in Just (ReturnScan (M.singleton cname ((,) tag arity)) (M.singleton cname fcprs) S.empty)
                else Nothing;
              Nothing -> Nothing
            };
          (,) (XEPrimitive PIfThenElse) [_, yes, no] ->
            case scanReturnCpr constructors families hints ctorFacts wrappers fs knownWhnf yes of {
              Nothing -> Nothing;
              Just l ->
                case scanReturnCpr constructors families hints ctorFacts wrappers fs knownWhnf no of {
                  Nothing -> Nothing;
                  Just r -> mergeReturnScan l r
                }
            };
          (,) (XEPrimitive PSeq) [first, next] ->
            let {
              nextKnown =
                case first of {
                  XEVar n -> IS.insert (O.nameId n) knownWhnf;
                  _ -> knownWhnf
                }
            } in scanReturnCpr constructors families hints ctorFacts wrappers fs nextKnown next;
          (,) (XEVar callee) args ->
            case IM.lookup (O.nameId callee) wrappers of {
              Just ((,) cname strictBits) ->
                case M.lookup compareString cname constructors of {
                  Just ((,) tag arity) ->
                    if tag >= 0 && (arity == 0 || arity == 1 || arity == 2) &&
                       L.length args == arity && L.length strictBits == arity
                    then let {
                      fcprs =
                        L.map
                          (\((,) idx ((,) isStrict arg)) ->
                             let { base = classifyFieldCpr constructors families hints knownWhnf fs ctorFacts cname idx arg } in
                             if isStrict
                             then case base of {
                               CprUnknown -> CprWhnf;
                               _ -> base
                             }
                             else base)
                          (L.zip (L.range 0 (arity - 1)) (L.zip strictBits args))
                    } in Just (ReturnScan (M.singleton cname ((,) tag arity)) (M.singleton cname fcprs) S.empty)
                    else Nothing;
                  Nothing -> Nothing
                };
              Nothing ->
                case M.lookup O.compareName callee fs of {
                  Just f ->
                    if L.length args == L.length (A.parameters f)
                    then Just (ReturnScan M.empty M.empty (S.singleton callee))
                    else Nothing;
                  Nothing -> Nothing
                }
            };
          _ -> Nothing
        }
    };

  -- CoreExpr return-CPR scanner supporting CJoin/CJoinRec/CJump and
  -- saturated wrapperIds strict constructors (M1 join points + M2 CPR compose!).
  scanReturnCprCore :: Map String ((,) Int Int) -> Map String ((,) Int Int) ->
                       IntMap SH.ScalarHint -> CF.ConstructorFieldFacts ->
                       IntMap ((,) String ([] Bool)) ->
                       Map XName A.WorkerFunction -> IntSet -> IntSet -> Core.CoreExpr -> Maybe ReturnScan;
  scanReturnCprCore constructors families hints ctorFacts wrappers fs activeJoins knownWhnf expr =
    let {
      fieldCprCore cname idx arg =
        case Core.toErasedMaybe arg of {
          Just xe -> classifyFieldCpr constructors families hints knownWhnf fs ctorFacts cname idx xe;
          Nothing ->
            if CF.isFieldStrict ctorFacts cname idx then CprWhnf else CprUnknown
        };
      ctorResult cname strictBitsOpt args =
        case M.lookup compareString cname constructors of {
          Just ((,) tag arity) ->
            if tag >= 0 && (arity == 0 || arity == 1 || arity == 2) && L.length args == arity
            then let {
              fcprs =
                L.map
                  (\((,) idx arg) ->
                     let {
                       base = fieldCprCore cname idx arg;
                       forced =
                         case strictBitsOpt of {
                           Just bits -> L.fromMaybe False (L.at idx bits);
                           Nothing -> False
                         }
                     } in if forced then case base of { CprUnknown -> CprWhnf; _ -> base } else base)
                  (L.zip (L.range 0 (arity - 1)) args)
            } in Just (ReturnScan (M.singleton cname ((,) tag arity)) (M.singleton cname fcprs) S.empty)
            else Nothing;
          Nothing -> Nothing
        }
    } in
    case expr of {
      Core.CLet n rhs body ->
        let {
          nextKnown =
            case Core.toErasedMaybe rhs of {
              Just xe -> if fieldIsWhnfAtom knownWhnf fs xe then IS.insert (O.nameId n) knownWhnf else knownWhnf;
              Nothing -> knownWhnf
            }
        } in scanReturnCprCore constructors families hints ctorFacts wrappers fs activeJoins nextKnown body;
      Core.CLetRec _ body ->
        scanReturnCprCore constructors families hints ctorFacts wrappers fs activeJoins knownWhnf body;
      Core.CJoin _ j _ rhs body ->
        let {
          nextJoins = IS.insert (O.nameId j) activeJoins
        } in
        case scanReturnCprCore constructors families hints ctorFacts wrappers fs activeJoins knownWhnf rhs of {
          Nothing -> Nothing;
          Just rScan ->
            case scanReturnCprCore constructors families hints ctorFacts wrappers fs nextJoins knownWhnf body of {
              Nothing -> Nothing;
              Just bScan -> mergeReturnScan rScan bScan
            }
        };
      Core.CJoinRec _ defs body ->
        let {
          nextJoins = L.foldlStrict (\s ((,,) j _ _) -> IS.insert (O.nameId j) s) activeJoins defs;
          scanDef acc ((,,) _ _ rhs) =
            case acc of {
              Nothing -> Nothing;
              Just prev ->
                case scanReturnCprCore constructors families hints ctorFacts wrappers fs nextJoins knownWhnf rhs of {
                  Nothing -> Nothing;
                  Just rScan -> mergeReturnScan prev rScan
                }
            }
        } in
        case L.foldlStrict scanDef (Just (ReturnScan M.empty M.empty S.empty)) defs of {
          Nothing -> Nothing;
          Just defsScan ->
            case scanReturnCprCore constructors families hints ctorFacts wrappers fs nextJoins knownWhnf body of {
              Nothing -> Nothing;
              Just bodyScan -> mergeReturnScan defsScan bodyScan
            }
        };
      Core.CJump j _ ->
        if IS.member (O.nameId j) activeJoins
        then Just (ReturnScan M.empty M.empty S.empty)
        else Nothing;
      Core.CCase _ _ [] -> Nothing;
      Core.CCase scrut mb alts ->
        case Core.isSeqCase expr of {
          Just ((,) first second) ->
            let {
              nextKnown =
                case first of {
                  Core.CVar n -> IS.insert (O.nameId n) knownWhnf;
                  _ -> knownWhnf
                }
            } in scanReturnCprCore constructors families hints ctorFacts wrappers fs activeJoins nextKnown second;
          Nothing ->
            let {
              baseKnown =
                case mb of {
                  Just n -> IS.insert (O.nameId n) knownWhnf;
                  Nothing -> knownWhnf
                }
            } in
            L.foldlStrict
              (\acc (Core.CoreAlt pat body) ->
                 case acc of {
                   Nothing -> Nothing;
                   Just prev ->
                     let {
                       armKnown =
                         case pat of {
                           XDefaultPattern (Just n) -> IS.insert (O.nameId n) baseKnown;
                           XConstructorPattern cname fields ->
                             L.foldlStrict
                               (\k ((,) idx opt) ->
                                  case opt of {
                                    Just n ->
                                      if CF.isFieldStrict ctorFacts cname idx
                                      then IS.insert (O.nameId n) k
                                      else k;
                                    Nothing -> k
                                  })
                               baseKnown
                               (L.zip (L.range 0 (L.length fields - 1)) fields);
                           XDefaultPattern Nothing -> baseKnown
                         }
                     } in
                     case scanReturnCprCore constructors families hints ctorFacts wrappers fs activeJoins armKnown body of {
                       Nothing -> Nothing;
                       Just found -> mergeReturnScan prev found
                     }
                 })
              (Just (ReturnScan M.empty M.empty S.empty))
              alts
        };
      Core.CApp fn args ->
        case (,) fn args of {
          (,) (Core.CCon cname) _ -> ctorResult cname Nothing args;
          (,) (Core.CPrim PIfThenElse) [_, yes, no] ->
            case scanReturnCprCore constructors families hints ctorFacts wrappers fs activeJoins knownWhnf yes of {
              Nothing -> Nothing;
              Just l ->
                case scanReturnCprCore constructors families hints ctorFacts wrappers fs activeJoins knownWhnf no of {
                  Nothing -> Nothing;
                  Just r -> mergeReturnScan l r
                }
            };
          (,) (Core.CPrim PSeq) [first, next] ->
            let {
              nextKnown =
                case first of {
                  Core.CVar n -> IS.insert (O.nameId n) knownWhnf;
                  _ -> knownWhnf
                }
            } in scanReturnCprCore constructors families hints ctorFacts wrappers fs activeJoins nextKnown next;
          (,) (Core.CVar callee) _ ->
            case IM.lookup (O.nameId callee) wrappers of {
              Just ((,) cname strictBits) ->
                if L.length args == L.length strictBits
                then ctorResult cname (Just strictBits) args
                else Nothing;
              Nothing ->
                case M.lookup O.compareName callee fs of {
                  Just f ->
                    if L.length args == L.length (A.parameters f)
                    then Just (ReturnScan M.empty M.empty (S.singleton callee))
                    else Nothing;
                  Nothing -> Nothing
                }
            };
          _ -> Nothing
        };
      _ -> Nothing
    };

  classifyReturnCpr :: Map String ((,) Int Int) -> Map String ([] FieldCpr) -> ReturnCpr;
  classifyReturnCpr ctors fields =
    case M.toList ctors of {
      [(,) cname ((,) _ arity)] ->
        if arity == 1 || arity == 2
        then CprProd cname arity (M.findWithDefault compareString (L.replicate arity CprUnknown) cname fields)
        else CprTop;
      [(,) c1 ((,) t1 a1), (,) c2 ((,) t2 a2)] ->
        if t1 /= t2 &&
           ((a1 == 0 && a2 == 1) || (a1 == 1 && a2 == 0) || (a1 == 1 && a2 == 1))
        then CprSum1 [(,) c1 ((,) t1 a1), (,) c2 ((,) t2 a2)]
        else CprTop;
      _ -> CprTop
    };

  -- Verify every node in a multi-function CPR call graph can reach at least
  -- one constructor return (guards against non-productive diverging sub-cycles).
  isProductiveGraph :: Map XName ReturnScan -> Bool;
  isProductiveGraph graph =
    if M.size graph <= 1
    then True
    else let {
      initial = M.map (\(ReturnScan c _ _) -> L.not (M.null c)) graph;
      step cur =
        M.map
          (\(ReturnScan c _ calls) ->
             L.not (M.null c) ||
             L.any (\callee -> M.findWithDefault O.compareName False callee cur) (S.toList calls))
          graph;
      eqBool a b = if a then b else L.not b;
      solve fuel cur =
        if fuel <= 0
        then False
        else let { next = step cur } in
          if M.eqMap O.eqName eqBool cur next
          then L.all L.snd (M.toList next)
          else solve (fuel - 1) next
    } in solve (M.size graph + 1) initial;

  inferReturnCpr :: IntMap (Maybe ReturnScan) -> XName -> ReturnCpr;
  inferReturnCpr scanMap root =
    let {
      collect remaining budget ctors fields graph =
        case remaining of {
          [] ->
            if M.null ctors || L.not (isProductiveGraph graph)
            then CprTop
            else classifyReturnCpr ctors fields;
          (:) name rest ->
            if M.member O.compareName name graph
            then collect rest budget ctors fields graph
            else if budget <= 0
                 then CprTop
                 else case IM.lookup (O.nameId name) scanMap of {
                   Nothing -> CprTop;
                   Just Nothing -> CprTop;
                   Just (Just scanned@(ReturnScan c flds calls)) ->
                     let {
                       nextCtors = M.union compareString ctors c;
                       nextFields = M.unionWith compareString mergeFieldCprLists fields flds;
                       nextGraph = M.insert O.compareName name scanned graph
                     } in
                     if M.size nextCtors > 2 || L.not (compatibleReturnCtors nextCtors)
                     then CprTop
                     else collect (L.append (S.toList calls) rest) (budget - 1)
                       nextCtors nextFields nextGraph
                 }
        }
    } in collect ((:) root []) 64 M.empty M.empty M.empty;

  data WorkerBase = WorkerBase ([] ArgDemand) ([] XName) Bool IntSet;

  analyzeOneWorkerBase :: EvalContext -> IntSet -> Map String ((,) Int Int) ->
                          Map String ((,) Int Int) -> IntMap ((,) Int ([] Int)) ->
                          CF.ConstructorFieldFacts -> IntMap ((,) String ([] Bool)) ->
                          IntMap Core.CoreExpr -> Map XName A.WorkerFunction ->
                          XName -> A.WorkerFunction -> Maybe WorkerBase;
  analyzeOneWorkerBase ctx staticWhnf constructors families direct ctorFacts wrappers coreBodies fs name f =
    let {
      body = A.functionBody f
    } in
    -- Fast-skip 0-parameter static data RHSs (mirrors Core.isStaticDataErased
    -- for 10 MiB BuiltinPreludeData without misclassifying \x -> x or \x y -> Pair x y).
    if L.null (A.parameters f) && Core.isStaticDataErased body && L.not (IM.member (O.nameId name) coreBodies)
    then Nothing
    else let {
      rawDemand =
        case IM.lookup (O.nameId name) coreBodies of {
          Just coreBody ->
            orderedDemandCore wrappers ctx staticWhnf families direct fs M.empty coreBody;
          Nothing ->
            orderedDemandInWithWrappers wrappers ctx staticWhnf families direct fs M.empty body
        };
      restricted = A.restrictWorkerDemand f rawDemand;
      prefix = A.demandNames restricted;
      complete = A.demandComplete restricted;
      prefixIds = IS.fromList (L.map O.nameId prefix);
      classifyParam p =
        let { pid = O.nameId p } in
        if L.not (occursFreeId pid body)
        then Abs
        else if L.not (IS.member pid prefixIds)
             then Lazy
             else case findDominatingProdCase constructors families pid body of {
               Just (ProdCaseSite ctor fields armBody) ->
                 case inferProdFieldDemands ctx staticWhnf families direct fs ctorFacts ctor fields armBody of {
                   (,) fieldDemands fieldOrder -> ProdUnpack ctor fieldDemands fieldOrder
                 };
               Nothing -> HeadStrict
             };
      rawArgs = L.map classifyParam (A.parameters f);
      cappedArgs = capRegisterBudget (L.length (A.captures f)) rawArgs
    } in Just (WorkerBase cappedArgs prefix complete prefixIds);

  -- Top-level M2 Demand analyzer over all workers in a module/crate (XErased-only compatibility entry).
  analyzeWorkerDemands :: EvalContext -> IntSet -> Map String ((,) Int Int) ->
                          Map String ((,) Int Int) -> IntMap ((,) Int ([] Int)) ->
                          CF.ConstructorFieldFacts -> IntMap SH.ScalarHint ->
                          Map XName A.WorkerFunction -> Map XName WorkerDemand;
  analyzeWorkerDemands ctx staticWhnf constructors families direct ctorFacts hints fs =
    analyzeWorkerDemandsWithCore ctx staticWhnf constructors families direct ctorFacts IM.empty hints IM.empty fs;

  -- Full Mini-STG Demand analyzer over join-bearing CoreBodies + exact wrapperIds + XErased workers.
  -- Memoizes per-worker return CPR scans once in scanMap so mutual recursion traversal
  -- never re-scans callee ASTs.
  analyzeWorkerDemandsWithCore :: EvalContext -> IntSet -> Map String ((,) Int Int) ->
                                  Map String ((,) Int Int) -> IntMap ((,) Int ([] Int)) ->
                                  CF.ConstructorFieldFacts -> IntMap ((,) String ([] Bool)) ->
                                  IntMap SH.ScalarHint -> IntMap Core.CoreExpr ->
                                  Map XName A.WorkerFunction -> Map XName WorkerDemand;
  analyzeWorkerDemandsWithCore ctx staticWhnf constructors families direct ctorFacts wrappers hints coreBodies fs =
    let {
      baseMap =
        M.mapWithKey
          (\name f ->
             analyzeOneWorkerBase ctx staticWhnf constructors families direct
               ctorFacts wrappers coreBodies fs name f)
          fs;
      scanMap =
        L.foldlStrict
          (\acc ((,) name f) ->
             let {
               nid = O.nameId name;
               scanned =
                 case M.lookup O.compareName name baseMap of {
                   Just (Just (WorkerBase _ _ _ prefixIds)) ->
                     if O.remainingSize 512 (A.functionBody f) < 0
                     then Nothing
                     else case IM.lookup nid coreBodies of {
                       Just coreBody ->
                         scanReturnCprCore constructors families hints ctorFacts wrappers fs IS.empty prefixIds coreBody;
                       Nothing ->
                         scanReturnCpr constructors families hints ctorFacts wrappers fs prefixIds (A.functionBody f)
                     };
                   _ -> Nothing
                 };
               next = IM.insert nid scanned acc
             } in seq next next)
          IM.empty
          (M.toList fs)
    } in
    M.mapWithKey
      (\name _ ->
         case M.lookup O.compareName name baseMap of {
           Just (Just (WorkerBase cappedArgs prefix complete _)) ->
             WorkerDemand cappedArgs prefix complete (inferReturnCpr scanMap name);
           _ -> WorkerDemand [] [] True CprTop
         })
      fs;

  -- Build the exact call-site evaluation schedule from wdOrderedPrefix,
  -- interleaving parameters and strict captures in exact entry order
  -- (preserving panic order for #226 INDEX and capture-vs-param order).
  callSiteEvalPlanWithCaptures :: [] XName -> [] XName -> WorkerDemand -> [] EvalStep;
  callSiteEvalPlanWithCaptures captures params demand =
    let {
      paramIndex =
        L.foldlStrict
          (\acc ((,) idx p) -> IM.insert (O.nameId p) idx acc)
          IM.empty
          (L.zip (L.range 0 (L.length params - 1)) params);
      captureIndex =
        L.foldlStrict
          (\acc ((,) idx c) -> IM.insert (O.nameId c) idx acc)
          IM.empty
          (L.zip (L.range 0 (L.length captures - 1)) captures);
      args = wdArgs demand;
      stepFor p =
        let { pid = O.nameId p } in
        case IM.lookup pid paramIndex of {
          Just idx ->
            case L.at idx args of {
              Just (ProdUnpack ctor fieldDems fieldOrder) ->
                Just (UnpackParam idx ctor fieldDems fieldOrder);
              _ -> Just (ForceParam idx)
            };
          Nothing ->
            case IM.lookup pid captureIndex of {
              Just capIdx -> Just (ForceCapture capIdx);
              Nothing -> Nothing
            }
        }
    } in L.mapMaybe stepFor (wdOrderedPrefix demand);

  callSiteEvalPlan :: [] XName -> WorkerDemand -> [] EvalStep;
  callSiteEvalPlan = callSiteEvalPlanWithCaptures [];

  -- Iron Law 1: Locked workers (kernelIds U excluded) remain boxed; private $w
  -- worker plans are emitted for non-locked workers (including exported workers
  -- with crate-internal call sites, whose public ABI v9 @_w_ wrapper stays boxed)
  -- that actually benefit from absence, unboxing, Double scalarization, or 2-reg CPR.
  planPrivateUnbox :: IntSet -> IntMap SH.ScalarHint ->
                      XName -> A.WorkerFunction -> WorkerDemand -> Maybe UnboxPlan;
  planPrivateUnbox lockedIds hints name f demand =
    if IS.member (O.nameId name) lockedIds
    then Nothing
    else let {
      params = A.parameters f;
      args = wdArgs demand;
      prefixIds = IS.fromList (L.map O.nameId (wdOrderedPrefix demand));
      doubleParams =
        L.mapMaybe
          (\((,) idx p) ->
             let { pid = O.nameId p } in
             if SH.canUnboxDoubleParam hints (IS.member pid prefixIds) pid
             then Just idx
             else Nothing)
          (L.zip (L.range 0 (L.length params - 1)) params);
      hasArgGain =
        L.any
          (\d ->
             case d of {
               Abs -> True;
               ProdUnpack _ _ _ -> True;
               Lazy -> False;
               HeadStrict -> False
             })
          args;
      hasReturnGain =
        case wdReturn demand of {
          CprTop -> False;
          CprProd _ _ _ -> True;
          CprSum1 _ -> True
        }
    } in
    if hasArgGain || hasReturnGain || L.not (L.null doubleParams)
    then Just (UnboxPlan args (callSiteEvalPlanWithCaptures (A.captures f) params demand) doubleParams (wdReturn demand))
    else Nothing
}
