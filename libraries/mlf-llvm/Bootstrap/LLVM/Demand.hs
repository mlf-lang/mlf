-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.Demand
  (FieldDemand(..), ArgDemand(..), FieldCpr(..), ReturnCpr(..),
   EvalContext(..), WorkerDemand(..), EvalStep(..), UnboxPlan(..),
   eqFieldDemand, eqArgDemand, eqFieldCpr, eqReturnCpr, eqWorkerDemand,
   wdArgs, wdOrderedPrefix, wdComplete, wdReturn,
   orderedDemandIn, analyzeWorkerDemands,
   callSiteEvalPlan, planPrivateUnbox, maxProdUnpackArity, maxUnboxedRegisters) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.X.Syntax as X;
  import qualified Bootstrap.LLVM.Optimize as O;
  import qualified Bootstrap.LLVM.Analysis as A;
  import qualified Bootstrap.LLVM.ConstructorFacts as CF;
  import qualified Bootstrap.LLVM.ScalarHint as SH;

  -- Depth <= 2 compact demand lattice (no nested ProdUnpack).
  data FieldDemand = FAbs | FLazy | FStrict;
  data ArgDemand = Abs | Lazy | HeadStrict | ProdUnpack String ([] FieldDemand);
  data FieldCpr = CprUnknown | CprWhnf | CprDouble;
  -- Cross-function $w return CPR is locked to 2-register shapes in M2:
  --   CprProd ctor arity fieldCprs  (arity in 1..2: {ptr,ptr}/{double,ptr}/{i64,i64})
  --   CprSum1 [(ctor, (tag, arity))] (1..2 ctors, each arity <= 1: {i64,ptr})
  data ReturnCpr
    = CprTop
    | CprProd String Int ([] FieldCpr)
    | CprSum1 ([] ((,) String ((,) Int Int)));
  data EvalContext = PureValue | ImmediateST | ImmediateIO;

  data WorkerDemand = WorkerDemand ([] ArgDemand) ([] XName) Bool ReturnCpr;

  data EvalStep = ForceParam Int | UnpackParam Int String ([] FieldDemand);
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
      ProdUnpack c1 fs1 ->
        case b of {
          ProdUnpack c2 fs2 -> eqString c1 c2 && L.eqList eqFieldDemand fs1 fs2;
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
    let {
      pureEval = orderedDemandIn PureValue staticWhnf families direct fs;
      sameEval = orderedDemandIn ctx staticWhnf families direct fs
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
        orderedAppIn ctx staticWhnf families direct fs local expression
    };

  orderedAppIn :: EvalContext -> IntSet -> Map String ((,) Int Int) ->
                  IntMap ((,) Int ([] Int)) -> Map XName A.WorkerFunction ->
                  Map XName A.EntryDemand -> XErased -> A.EntryDemand;
  orderedAppIn ctx staticWhnf families direct fs local expression =
    let {
      pureEval = orderedDemandIn PureValue staticWhnf families direct fs;
      sameEval = orderedDemandIn ctx staticWhnf families direct fs
    } in
    case O.applications expression of {
      (,) (XEPrimitive PIfThenElse) [condition, yes, no] ->
        A.branchDemand (pureEval local condition) [sameEval local yes, sameEval local no];
      (,) (XEPrimitive PSeq) [first, next] ->
        A.appendDemand (pureEval local first) (sameEval local next);
      (,) (XEPrimitive PRunST) [action] ->
        A.barrierAfter (orderedDemandIn ImmediateST staticWhnf families direct fs local action);
      (,) (XEPrimitive PSTToIO) [action] ->
        case ctx of {
          ImmediateIO ->
            A.barrierAfter (orderedDemandIn ImmediateST staticWhnf families direct fs local action);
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
              actDemand = orderedDemandIn ImmediateST staticWhnf families direct fs local act
            } in
            case next of {
              XEAbs n body ->
                A.appendDemand actDemand
                  (orderedDemandIn ImmediateST staticWhnf families direct fs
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
              actDemand = orderedDemandIn ImmediateIO staticWhnf families direct fs local act
            } in
            case next of {
              XEAbs n body ->
                A.appendDemand actDemand
                  (orderedDemandIn ImmediateIO staticWhnf families direct fs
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
        };
      (,) fn _ -> A.barrierAfter (pureEval local fn)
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

  -- Leading contiguous prefix of `names` that belong exclusively to `fieldIds`.
  -- Stops immediately at any outer parameter, capture, or local variable so
  -- field strictness can never overtake an earlier force or panic barrier.
  leadingFieldPrefix :: IntSet -> [] XName -> IntSet;
  leadingFieldPrefix fieldIds names =
    let {
      go acc remaining =
        seq acc
          (case remaining of {
             [] -> acc;
             (:) n rest ->
               let { nid = O.nameId n } in
               if IS.member nid fieldIds
               then go (IS.insert nid acc) rest
               else acc
           })
    } in go IS.empty names;

  inferProdFieldDemands :: EvalContext -> IntSet -> Map String ((,) Int Int) ->
                           IntMap ((,) Int ([] Int)) -> Map XName A.WorkerFunction ->
                           CF.ConstructorFieldFacts ->
                           String -> [] (Maybe XName) -> XErased -> [] FieldDemand;
  inferProdFieldDemands ctx staticWhnf families direct fs ctorFacts ctor fields body =
    let {
      fieldIds =
        L.foldlStrict
          (\acc opt ->
             case opt of {
               Nothing -> acc;
               Just n -> IS.insert (O.nameId n) acc
             })
          IS.empty
          fields;
      -- Analyze `body` with fields left unbound in `local` so each field force
      -- appears explicitly in `demandNames armDemand` at its true position.
      armDemand = orderedDemandIn ctx staticWhnf families direct fs M.empty body;
      strictByOrder = leadingFieldPrefix fieldIds (A.demandNames armDemand);
      classifyField ((,) idx opt) =
        case opt of {
          Nothing -> FAbs;
          Just n ->
            let { nid = O.nameId n } in
            if L.not (occursFreeId nid body)
            then FAbs
            else if CF.isFieldStrict ctorFacts ctor idx || IS.member nid strictByOrder
                 then FStrict
                 else FLazy
        }
    } in L.map classifyField (L.zip (L.range 0 (L.length fields - 1)) fields);

  argRegisterWidth :: ArgDemand -> Int;
  argRegisterWidth d =
    case d of {
      Abs -> 0;
      Lazy -> 1;
      HeadStrict -> 1;
      ProdUnpack _ fields ->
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
              ProdUnpack _ _ ->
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
                   Map XName A.WorkerFunction -> IntSet -> XErased -> Maybe ReturnScan;
  scanReturnCpr constructors families hints ctorFacts fs knownWhnf expr =
    case expr of {
      XELet n rhs body ->
        let {
          nextKnown =
            if fieldIsWhnfAtom knownWhnf fs rhs
            then IS.insert (O.nameId n) knownWhnf
            else knownWhnf
        } in scanReturnCpr constructors families hints ctorFacts fs nextKnown body;
      XELetRec _ body ->
        scanReturnCpr constructors families hints ctorFacts fs knownWhnf body;
      XECase _ [] -> Nothing;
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
                 case scanReturnCpr constructors families hints ctorFacts fs armKnown body of {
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
            case scanReturnCpr constructors families hints ctorFacts fs knownWhnf yes of {
              Nothing -> Nothing;
              Just l ->
                case scanReturnCpr constructors families hints ctorFacts fs knownWhnf no of {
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
            } in scanReturnCpr constructors families hints ctorFacts fs nextKnown next;
          (,) (XEVar callee) args ->
            case M.lookup O.compareName callee fs of {
              Just f ->
                if L.length args == L.length (A.parameters f)
                then Just (ReturnScan M.empty M.empty (S.singleton callee))
                else Nothing;
              Nothing -> Nothing
            };
          _ -> Nothing
        }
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

  inferReturnCpr :: Map String ((,) Int Int) -> Map String ((,) Int Int) ->
                    IntMap SH.ScalarHint -> CF.ConstructorFieldFacts ->
                    Map XName A.WorkerFunction -> XName -> IntSet -> ReturnCpr;
  inferReturnCpr constructors families hints ctorFacts fs root rootStrictIds =
    let {
      collect remaining budget ctors fields seen =
        case remaining of {
          [] ->
            if M.null ctors
            then CprTop
            else classifyReturnCpr ctors fields;
          (:) name rest ->
            if S.member O.compareName name seen
            then collect rest budget ctors fields seen
            else if budget <= 0
                 then CprTop
                 else case M.lookup O.compareName name fs of {
                   Nothing -> CprTop;
                   Just f ->
                     let {
                       strictIds =
                         if O.eqName name root
                         then rootStrictIds
                         else IS.fromList (L.map O.nameId (S.toList (A.strict f)))
                     } in
                     case scanReturnCpr constructors families hints ctorFacts fs strictIds (A.functionBody f) of {
                       Nothing -> CprTop;
                       Just (ReturnScan c flds calls) ->
                         let {
                           nextCtors = M.union compareString ctors c;
                           nextFields = M.unionWith compareString mergeFieldCprLists fields flds
                         } in
                         if M.size nextCtors > 2 || L.not (compatibleReturnCtors nextCtors)
                         then CprTop
                         else collect (L.append (S.toList calls) rest) (budget - 1)
                           nextCtors nextFields (S.insert O.compareName name seen)
                     }
                 }
        }
    } in collect ((:) root []) 32 M.empty M.empty S.empty;

  analyzeOneWorker :: EvalContext -> IntSet -> Map String ((,) Int Int) ->
                      Map String ((,) Int Int) -> IntMap ((,) Int ([] Int)) ->
                      CF.ConstructorFieldFacts -> IntMap SH.ScalarHint ->
                      Map XName A.WorkerFunction -> XName -> A.WorkerFunction -> WorkerDemand;
  analyzeOneWorker ctx staticWhnf constructors families direct ctorFacts hints fs name f =
    let {
      rawDemand = orderedDemandIn ctx staticWhnf families direct fs M.empty (A.functionBody f);
      restricted = A.restrictWorkerDemand f rawDemand;
      prefix = A.demandNames restricted;
      complete = A.demandComplete restricted;
      prefixIds = IS.fromList (L.map O.nameId prefix);
      body = A.functionBody f;
      classifyParam p =
        let { pid = O.nameId p } in
        if L.not (occursFreeId pid body)
        then Abs
        else if L.not (IS.member pid prefixIds)
             then Lazy
             else case findDominatingProdCase constructors families pid body of {
               Just (ProdCaseSite ctor fields armBody) ->
                 ProdUnpack ctor
                   (inferProdFieldDemands ctx staticWhnf families direct fs ctorFacts ctor fields armBody);
               Nothing -> HeadStrict
             };
      rawArgs = L.map classifyParam (A.parameters f);
      cappedArgs = capRegisterBudget (L.length (A.captures f)) rawArgs;
      retCpr = inferReturnCpr constructors families hints ctorFacts fs name prefixIds
    } in WorkerDemand cappedArgs prefix complete retCpr;

  -- Top-level M2 Demand analyzer over all workers in a module/crate.
  analyzeWorkerDemands :: EvalContext -> IntSet -> Map String ((,) Int Int) ->
                          Map String ((,) Int Int) -> IntMap ((,) Int ([] Int)) ->
                          CF.ConstructorFieldFacts -> IntMap SH.ScalarHint ->
                          Map XName A.WorkerFunction -> Map XName WorkerDemand;
  analyzeWorkerDemands ctx staticWhnf constructors families direct ctorFacts hints fs =
    M.mapWithKey
      (\name f -> analyzeOneWorker ctx staticWhnf constructors families direct ctorFacts hints fs name f)
      fs;

  -- Build the exact call-site argument evaluation schedule from wdOrderedPrefix.
  -- Guarantees that if wdOrderedPrefix is [q, p], callers force q BEFORE
  -- forcing/unpacking p (preserving panic order for #226 INDEX).
  callSiteEvalPlan :: [] XName -> WorkerDemand -> [] EvalStep;
  callSiteEvalPlan params demand =
    let {
      paramIndex =
        L.foldlStrict
          (\acc ((,) idx p) -> IM.insert (O.nameId p) idx acc)
          IM.empty
          (L.zip (L.range 0 (L.length params - 1)) params);
      args = wdArgs demand;
      stepFor p =
        case IM.lookup (O.nameId p) paramIndex of {
          Nothing -> Nothing;
          Just idx ->
            case L.at idx args of {
              Just (ProdUnpack ctor fieldDems) -> Just (UnpackParam idx ctor fieldDems);
              _ -> Just (ForceParam idx)
            }
        }
    } in L.mapMaybe stepFor (wdOrderedPrefix demand);

  -- Iron Law 1: Public exported ABI v9 entry points remain boxed; private $w
  -- worker plans are emitted only for non-excluded internal workers that
  -- actually benefit from absence, unboxing, Double scalarization, or 2-reg CPR.
  planPrivateUnbox :: IntSet -> IntMap SH.ScalarHint ->
                      XName -> A.WorkerFunction -> WorkerDemand -> Maybe UnboxPlan;
  planPrivateUnbox publicOnlyIds hints name f demand =
    if IS.member (O.nameId name) publicOnlyIds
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
               ProdUnpack _ _ -> True;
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
    then Just (UnboxPlan args (callSiteEvalPlan params demand) doubleParams (wdReturn demand))
    else Nothing
}
