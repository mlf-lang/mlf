-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.WorkerWrapper
  (CodegenFacts(..), emptyCodegenFacts,
   cgfConstructorFacts, cgfStrictWrappers, cgfScalarHints,
   ParamLowering(..), ReturnLowering(..), WorkerSpec(..),
   StrictCtorCall(..), WorkerWrapperPlan(..),
   wsName, wsIsPublicExport, wsDemand, wsParams, wsEvalOrder,
   wsUnboxedReps, wsReturn, wsHasCoreBody,
   sccConstructor, sccStrictBits, sccArgs,
   wwpSpecs, wwpDemands, wwpFacts, wwpStrictWrappers, wwpHints,
   emptyPlan, planWorkerWrapper, planWorkerWrapperWithFacts,
   lookupWorkerSpec, isUnboxedWorker, hasCprReturn,
   matchStrictWrapper, matchStrictWrapperCore,
   cprLlvmType, workerParamReps, planDirectExportOrder,
   canSkipStArrayWriteBarrier) where {
  import MLF.Primitive;
  import Bootstrap.Types hiding (Core(..));
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.RuntimeIR as IR;
  import qualified Bootstrap.LLVM.Analysis as A;
  import qualified Bootstrap.LLVM.Core as Core;
  import qualified Bootstrap.LLVM.ConstructorFacts as CF;
  import qualified Bootstrap.LLVM.Demand as D;
  import qualified Bootstrap.LLVM.ScalarHint as SH;
  import qualified Bootstrap.X.Syntax as X;

  -- Side-channel M2 facts passed from NativeCrate / Library / Optimize into Codegen
  -- without modifying .mlfco or existing Codegen.generate* signatures.
  data CodegenFacts =
    CodegenFacts
      CF.ConstructorFieldFacts
      (IntMap ((,) String ([] Bool)))
      (IntMap SH.ScalarHint);

  emptyCodegenFacts :: CodegenFacts;
  emptyCodegenFacts = CodegenFacts CF.emptyFacts IM.empty IM.empty;

  cgfConstructorFacts :: CodegenFacts -> CF.ConstructorFieldFacts;
  cgfConstructorFacts (CodegenFacts facts _ _) = facts;

  cgfStrictWrappers :: CodegenFacts -> IntMap ((,) String ([] Bool));
  cgfStrictWrappers (CodegenFacts _ wrappers _) = wrappers;

  cgfScalarHints :: CodegenFacts -> IntMap SH.ScalarHint;
  cgfScalarHints (CodegenFacts _ _ hints) = hints;

  -- Per-parameter lowering recipe for a private $w worker.
  -- Public ABI v9 @_w_ exports always keep boxed ParamBoxedLazy / ParamBoxedStrict.
  data ParamLowering
    = ParamBoxedLazy Int XName
    | ParamBoxedStrict Int XName
    | ParamUnboxedDouble Int XName
    | ParamUnboxedInt Int XName
    | ParamUnboxedProd Int XName String ([] ((,,) Int D.FieldDemand IR.RuntimeRep))
    | ParamAbsent Int XName;

  -- Return convention for a private $w worker (M2 locks cross-function CPR to <= 2 regs).
  -- Replaces legacy Bootstrap.LLVM.Result.ResultShape.
  data ReturnLowering
    = ReturnBoxed
    | ReturnDouble
    | ReturnProd2 String ([] ((,) D.FieldCpr IR.RuntimeRep))
    | ReturnSum1 ([] ((,) String ((,) Int Int)));

  -- Complete lowering specification for a single worker function.
  data WorkerSpec =
    WorkerSpec
      XName
      Bool
      D.WorkerDemand
      ([] ParamLowering)
      ([] D.EvalStep)
      ([] IR.RuntimeRep)
      ReturnLowering
      Bool;

  wsName :: WorkerSpec -> XName;
  wsName (WorkerSpec n _ _ _ _ _ _ _) = n;

  wsIsPublicExport :: WorkerSpec -> Bool;
  wsIsPublicExport (WorkerSpec _ pub _ _ _ _ _ _) = pub;

  wsDemand :: WorkerSpec -> D.WorkerDemand;
  wsDemand (WorkerSpec _ _ d _ _ _ _ _) = d;

  wsParams :: WorkerSpec -> [] ParamLowering;
  wsParams (WorkerSpec _ _ _ ps _ _ _ _) = ps;

  wsEvalOrder :: WorkerSpec -> [] D.EvalStep;
  wsEvalOrder (WorkerSpec _ _ _ _ steps _ _ _) = steps;

  wsUnboxedReps :: WorkerSpec -> [] IR.RuntimeRep;
  wsUnboxedReps (WorkerSpec _ _ _ _ _ reps _ _) = reps;

  wsReturn :: WorkerSpec -> ReturnLowering;
  wsReturn (WorkerSpec _ _ _ _ _ _ ret _) = ret;

  wsHasCoreBody :: WorkerSpec -> Bool;
  wsHasCoreBody (WorkerSpec _ _ _ _ _ _ _ hasCore) = hasCore;

  -- Saturated strict-constructor wrapper call recognized by exact .mlfci
  -- wrapperIds table lookup (zero "$strict$" string-prefix heuristics).
  data StrictCtorCall expr = StrictCtorCall String ([] Bool) ([] expr);

  sccConstructor :: forall expr. StrictCtorCall expr -> String;
  sccConstructor (StrictCtorCall c _ _) = c;

  sccStrictBits :: forall expr. StrictCtorCall expr -> [] Bool;
  sccStrictBits (StrictCtorCall _ bits _) = bits;

  sccArgs :: forall expr. StrictCtorCall expr -> [] expr;
  sccArgs (StrictCtorCall _ _ args) = args;

  -- Whole-unit Worker/Wrapper plan handed to Codegen.hs.
  -- Replaces legacy Argument.hs, LazyProducer.hs, RecursiveArguments.hs, Result.hs.
  data WorkerWrapperPlan =
    WorkerWrapperPlan
      (Map XName WorkerSpec)
      (Map XName D.WorkerDemand)
      CF.ConstructorFieldFacts
      (IntMap ((,) String ([] Bool)))
      (IntMap SH.ScalarHint);

  wwpSpecs :: WorkerWrapperPlan -> Map XName WorkerSpec;
  wwpSpecs (WorkerWrapperPlan specs _ _ _ _) = specs;

  wwpDemands :: WorkerWrapperPlan -> Map XName D.WorkerDemand;
  wwpDemands (WorkerWrapperPlan _ demands _ _ _) = demands;

  wwpFacts :: WorkerWrapperPlan -> CF.ConstructorFieldFacts;
  wwpFacts (WorkerWrapperPlan _ _ facts _ _) = facts;

  wwpStrictWrappers :: WorkerWrapperPlan -> IntMap ((,) String ([] Bool));
  wwpStrictWrappers (WorkerWrapperPlan _ _ _ wrappers _) = wrappers;

  wwpHints :: WorkerWrapperPlan -> IntMap SH.ScalarHint;
  wwpHints (WorkerWrapperPlan _ _ _ _ hints) = hints;

  emptyPlan :: WorkerWrapperPlan;
  emptyPlan = WorkerWrapperPlan M.empty M.empty CF.emptyFacts IM.empty IM.empty;

  fieldCprRep :: D.FieldCpr -> IR.RuntimeRep;
  fieldCprRep fc =
    case fc of {
      D.CprDouble -> IR.RepDouble;
      D.CprWhnf -> IR.RepPtr;
      D.CprUnknown -> IR.RepPtr
    };

  canUnboxDoubleReturnFor :: XName -> Int -> Map String ((,) Int Int) -> Map String ((,) Int Int) ->
                             IntMap SH.ScalarHint -> IR.CoreExpr -> Bool;
  canUnboxDoubleReturnFor selfName arity constructors families hints body =
    let {
      combine a b =
        case (,) a b of {
          (,) (Just x) (Just y) -> Just (x || y);
          _ -> Nothing
        };
      fallbackResult fb =
        if fb then Just True else Nothing;
      isDoubleRep rep =
        case rep of {
          IR.RepDouble -> True;
          _ -> False
        };
      -- Single-pass O(N) / O(1)-stack return check: peel seq/let spines in tail
      -- position with `fbDouble` instead of calling SH.canUnboxDoubleReturn at
      -- every spine node (prevents O(N^2) rescanning on long mkSeqCore chains).
      check activeJoins fbDouble hMap expr =
        seq hMap
          (seq fbDouble
             (case IR.isSeqCore expr of {
                Just ((,) _ next) ->
                  let {
                    nextFb =
                      case expr of {
                        IR.CCase _ _ resRep _ -> fbDouble || isDoubleRep resRep;
                        _ -> fbDouble
                      }
                  } in check activeJoins nextFb hMap next;
                Nothing ->
                  case expr of {
                    IR.CLet n rep rhs inner ->
                      let {
                        nHint =
                          case SH.repToHint rep of {
                            Just h -> Just h;
                            Nothing -> SH.exprHint constructors families hMap rhs
                          };
                        nextHints =
                          case nHint of {
                            Nothing -> hMap;
                            Just h -> IM.insert (IR.xNameId n) h hMap
                          }
                      } in seq nextHints (check activeJoins fbDouble nextHints inner);
                    IR.CLetRec _ inner -> check activeJoins fbDouble hMap inner;
                    IR.CJoin _ j _ rhs inner ->
                      combine
                        (check activeJoins fbDouble hMap rhs)
                        (check (IS.insert (IR.xNameId j) activeJoins) fbDouble hMap inner);
                    IR.CJoinRec _ defs inner ->
                      let {
                        nextJoins = L.foldlStrict (\s ((,,) j _ _) -> IS.insert (IR.xNameId j) s) activeJoins defs;
                        defsRes =
                          L.foldlStrict
                            (\acc ((,,) _ _ rhs) -> combine acc (check nextJoins fbDouble hMap rhs))
                            (Just False)
                            defs
                      } in combine defsRes (check nextJoins fbDouble hMap inner);
                    IR.CJump j _ ->
                      if IS.member (IR.xNameId j) activeJoins
                      then Just False
                      else Nothing;
                    IR.CCase _ _ resRep alts ->
                      let { nextFb = fbDouble || isDoubleRep resRep } in
                      case alts of {
                        [] -> fallbackResult nextFb;
                        _ ->
                          L.foldlStrict
                            (\acc (IR.CoreAlt _ armBody) -> combine acc (check activeJoins nextFb hMap armBody))
                            (Just False)
                            alts
                      };
                    IR.CApp _ _ ->
                      case IR.applications expr of {
                        (,) (IR.CPrim PIfThenElse) [_, yes, no] ->
                          combine (check activeJoins fbDouble hMap yes) (check activeJoins fbDouble hMap no);
                        (,) (IR.CPrim PSeq) [_, next] -> check activeJoins fbDouble hMap next;
                        (,) (IR.CVar callee) args ->
                          if IR.eqXName callee selfName && L.length args == arity
                          then Just False
                          else
                            case SH.exprHint constructors families hMap expr of {
                              Just SH.HintDouble -> Just True;
                              Just _ -> Nothing;
                              Nothing -> fallbackResult fbDouble
                            };
                        _ ->
                          case SH.exprHint constructors families hMap expr of {
                            Just SH.HintDouble -> Just True;
                            Just _ -> Nothing;
                            Nothing -> fallbackResult fbDouble
                          }
                      };
                    IR.CDouble _ -> Just True;
                    IR.CVar n ->
                      case IM.lookup (IR.xNameId n) hMap of {
                        Just SH.HintDouble -> Just True;
                        Just _ -> Nothing;
                        Nothing -> fallbackResult fbDouble
                      };
                    IR.CLam _ _ _ -> Nothing;
                    IR.CInt _ -> Nothing;
                    IR.CBool _ -> Nothing;
                    IR.CString _ -> Nothing;
                    IR.CPrim _ -> Nothing;
                    IR.CCon _ -> Nothing;
                    IR.CHole _ -> Nothing
                  }
              }))
    } in case check IS.empty False hints body of {
      Just True -> True;
      _ -> False
    };

  lowerReturn :: XName -> Int -> Bool -> Map String ((,) Int Int) -> Map String ((,) Int Int) ->
                 IntMap SH.ScalarHint -> IR.CoreExpr -> D.ReturnCpr -> ReturnLowering;
  lowerReturn selfName arity allowDouble constructors families hints body retCpr =
    case retCpr of {
      D.CprProd cname _ fcprs ->
        case fcprs of {
          [] -> ReturnBoxed;
          _ -> ReturnProd2 cname (L.map (\fc -> (,) fc (fieldCprRep fc)) fcprs)
        };
      D.CprSum1 alts -> ReturnSum1 alts;
      D.CprTop ->
        if allowDouble && canUnboxDoubleReturnFor selfName arity constructors families hints body
        then ReturnDouble
        else ReturnBoxed
    };

  cprLlvmType :: ReturnLowering -> String;
  cprLlvmType ret =
    case ret of {
      ReturnBoxed -> "ptr";
      ReturnDouble -> "double";
      ReturnSum1 _ -> "{ i64, ptr }";
      ReturnProd2 _ fields ->
        case fields of {
          [(,) _ r] -> Core.coreRepLlvmType r;
          [(,) _ r1, (,) _ r2] ->
            "{ " ++ Core.coreRepLlvmType r1 ++ ", " ++ Core.coreRepLlvmType r2 ++ " }";
          _ -> "ptr"
        }
    };

  paramLoweringReps :: ParamLowering -> [] IR.RuntimeRep;
  paramLoweringReps pl =
    case pl of {
      ParamBoxedLazy _ _ -> (:) IR.RepPtr [];
      ParamBoxedStrict _ _ -> (:) IR.RepPtr [];
      ParamUnboxedDouble _ _ -> (:) IR.RepDouble [];
      ParamUnboxedInt _ _ -> (:) IR.RepInt [];
      ParamUnboxedProd _ _ _ fields -> L.map (\((,,) _ _ rep) -> rep) fields;
      ParamAbsent _ _ -> []
    };

  flattenParamReps :: [] ParamLowering -> [] IR.RuntimeRep;
  flattenParamReps = L.concatMap paramLoweringReps;

  lowerBoxedParam :: IntSet -> Int -> XName -> ParamLowering;
  lowerBoxedParam prefixIds idx p =
    if IS.member (IR.xNameId p) prefixIds
    then ParamBoxedStrict idx p
    else ParamBoxedLazy idx p;

  lowerPrivateParam :: CF.ConstructorFieldFacts ->
                       Map String ((,) Int Int) -> Map String ((,) Int Int) ->
                       IntMap SH.ScalarHint -> IR.CoreExpr -> IntSet -> IntSet ->
                       Int -> XName -> D.ArgDemand -> ParamLowering;
  lowerPrivateParam ctorFacts constructors families hints body doubleIdxSet intIdxSet idx p demand =
    case demand of {
      D.Abs -> ParamAbsent idx p;
      D.Lazy ->
        if IS.member idx intIdxSet
        then ParamUnboxedInt idx p
        else ParamBoxedLazy idx p;
      D.HeadStrict ->
        if IS.member idx doubleIdxSet
        then ParamUnboxedDouble idx p
        else if IS.member idx intIdxSet
             then ParamUnboxedInt idx p
             else ParamBoxedStrict idx p;
      D.ProdUnpack ctor fieldDemands _ ->
        let {
          fieldBinders =
            case D.prodCaseFieldBinders constructors families (IR.xNameId p) body of {
              Just bs -> bs;
              Nothing -> []
            };
          isDoubleField fidx =
            IR.eqRuntimeRep (CF.fieldRep ctorFacts ctor fidx) IR.RepDouble ||
            case L.at fidx fieldBinders of {
              Just (Just fn) -> SH.canUnboxDoubleParam hints True (IR.xNameId fn);
              _ -> False
            };
          activeFields =
            L.mapMaybe
              (\((,) fidx fd) ->
                 case fd of {
                   D.FAbs -> Nothing;
                   D.FLazy ->
                     if CF.isFieldStrict ctorFacts ctor fidx && isDoubleField fidx
                     then Just ((,,) fidx D.FStrict IR.RepDouble)
                     else Just ((,,) fidx D.FLazy IR.RepPtr);
                   D.FStrict ->
                     if isDoubleField fidx
                     then Just ((,,) fidx D.FStrict IR.RepDouble)
                     else Just ((,,) fidx D.FStrict IR.RepPtr)
                 })
              (L.zip (L.range 0 (L.length fieldDemands - 1)) fieldDemands)
        } in ParamUnboxedProd idx p ctor activeFields
    };

  -- Single O(1)-stack scan of a worker body: returns (usedIntParamIds, eligibleForIntUnbox).
  -- Caps body size at 512 AST nodes (matching Demand.hs CPR) and excludes LazyTailWorker
  -- shapes (non-loop with >= 3 ctor/closure allocations) and allocating non-recursive
  -- helpers so ParamUnboxedInt targets hot loops and pure numeric helpers without
  -- stripping `optnone` or bypassing finishTransfer outlining.
  analyzeIntBody :: XName -> IR.CoreExpr -> (,) IntSet Bool;
  analyzeIntBody selfName body =
    if IR.remainingSize 512 body < 0 then (,) IS.empty False else
    let {
      selfId = IR.xNameId selfName;
      isSmall = IR.remainingSize 48 body >= 0;
      addArg acc e = case e of { IR.CVar n -> IS.insert (IR.xNameId n) acc; _ -> acc };
      go used rec loop allocs work = seq used (seq allocs (case work of {
        [] -> (,) used (if rec then loop || allocs < 3 else isSmall && allocs == 0);
        (:) expr rest -> case expr of {
          IR.CVar n -> go used (rec || IR.xNameId n == selfId) loop allocs rest;
          IR.CLam _ _ b -> go used rec loop (allocs + 1) ((:) b rest);
          IR.CLet _ _ rhs b -> go used rec loop allocs ((:) rhs ((:) b rest));
          IR.CLetRec defs b -> go used rec loop allocs (L.foldr (\((,,) _ _ rhs) w -> (:) rhs w) ((:) b rest) defs);
          IR.CJoin _ _ _ rhs b -> go used rec loop allocs ((:) rhs ((:) b rest));
          IR.CJoinRec _ defs b -> go used True True allocs (L.foldr (\((,,) _ _ rhs) w -> (:) rhs w) ((:) b rest) defs);
          IR.CJump _ args -> go used rec loop allocs (L.append args rest);
          IR.CCase s _ _ alts -> go used rec loop allocs ((:) s (L.foldr (\(IR.CoreAlt _ b) w -> (:) b w) rest alts));
          IR.CApp _ _ -> case IR.applications expr of {
            (,) (IR.CPrim p) args ->
              let { u1 = if SH.isIntOperandPrim p then L.foldlStrict addArg used args
                         else case (,) p args of { (,) PStringCodeAt [_, idx] -> addArg used idx; _ -> used } }
              in go u1 rec loop allocs (L.append args rest);
            (,) (IR.CCon _) args -> go used rec loop (allocs + 1) (L.append args rest);
            (,) h args -> go used rec loop allocs (case h of { IR.CApp _ _ -> L.append args rest; _ -> (:) h (L.append args rest) })
          };
          _ -> go used rec loop allocs rest
        }
      }))
    } in go IS.empty False False 0 ((:) body []);

  -- Single O(1)-stack traversal collecting both internalCalledIds and always-WHNF
  -- private non-escaping worker parameters (solved via bounded GFP).
  data CallArgWhnf = ArgKnownWhnf | ArgFromCaller Int Int | ArgNotWhnf;

  collectCallSiteFacts :: IntSet -> IntSet -> Map XName D.WorkerDemand ->
                          Map XName A.WorkerFunction -> IR.CoreExpr -> (,) IntSet (IntMap IntSet);
  collectCallSiteFacts staticWhnf blockedIds demands fs termView =
    if M.null fs || Core.isStaticDataCore termView then (,) IS.empty IM.empty
    else let {
      workerInfo = L.foldlStrict (\acc ((,) name f) ->
        let {
          ps = A.parameters f;
          pfx = case M.lookup IR.compareXName name demands of { Just d -> IS.fromList (L.map IR.xNameId (D.wdOrderedPrefix d)); Nothing -> IS.empty };
          pMap = L.foldlStrict (\m ((,) i p) -> IM.insert (IR.xNameId p) i m) IM.empty (L.zip (L.range 0 (L.length ps - 1)) ps)
        } in IM.insert (IR.xNameId name) ((,,) (L.length ps) (IS.union staticWhnf pfx) pMap) acc) IM.empty (M.toList fs);
      classifyArg cid lW cP arg = case arg of {
        IR.CInt _ -> ArgKnownWhnf;
        IR.CVar v -> let { vid = IR.xNameId v } in if IS.member vid lW then ArgKnownWhnf
          else case IM.lookup vid cP of { Just k -> ArgFromCaller cid k; Nothing -> ArgNotWhnf };
        _ -> ArgNotWhnf
      };
      stripLams n e = if n <= 0 then e else case e of { IR.CLam _ _ b -> stripLams (n - 1) b; _ -> e };
      enterDef n rhs cid lW cP = let { nid = IR.xNameId n } in case IM.lookup nid workerInfo of {
        Just ((,,) ar pfx pMap) -> (,,,) nid pfx pMap (stripLams ar rhs);
        Nothing -> (,,,) cid lW cP rhs
      };
      walk called esc ext cm work = seq called (case work of {
        [] -> (,,,) called esc ext cm;
        (:) ((,,,) cid lW cP expr) rest -> let {
          push e w = (:) ((,,,) cid lW cP e) w;
          pushL xs w = L.foldr push w xs;
          delW ids = L.foldlStrict (\s i -> IS.delete i s) lW ids;
          delP ids = L.foldlStrict (\m i -> IM.delete i m) cP ids;
          seqW first next = let { nw = case first of { IR.CVar x -> IS.insert (IR.xNameId x) lW; _ -> lW } }
            in walk called esc ext cm (push first ((:) ((,,,) cid nw cP next) rest))
        } in case expr of {
          IR.CVar n -> let { nid = IR.xNameId n } in walk called (if IM.member nid workerInfo then IS.insert nid esc else esc) ext cm rest;
          IR.CLam p _ b -> let { pid = IR.xNameId p } in walk called esc ext cm ((:) ((,,,) cid (IS.delete pid lW) (IM.delete pid cP) b) rest);
          IR.CLet n _ rhs b -> let { nid = IR.xNameId n; bW = case rhs of { IR.CInt _ -> IS.insert nid lW; _ -> IS.delete nid lW } }
            in walk called esc ext cm ((:) (enterDef n rhs cid lW cP) ((:) ((,,,) cid bW (IM.delete nid cP) b) rest));
          IR.CLetRec defs b -> let { ids = L.map (\((,,) n _ _) -> IR.xNameId n) defs }
            in walk called esc ext cm (L.append (L.map (\((,,) n _ rhs) -> enterDef n rhs cid lW cP) defs) ((:) ((,,,) cid (delW ids) (delP ids) b) rest));
          IR.CJoin _ _ ps rhs b -> let { ids = L.map (\((,) _ p) -> IR.xNameId p) ps }
            in walk called esc ext cm ((:) ((,,,) cid (delW ids) (delP ids) rhs) (push b rest));
          IR.CJoinRec _ defs b -> walk called esc ext cm
            (L.append (L.map (\((,,) _ ps rhs) -> let { ids = L.map (\((,) _ p) -> IR.xNameId p) ps } in (,,,) cid (delW ids) (delP ids) rhs) defs) (push b rest));
          IR.CJump _ args -> walk called esc ext cm (pushL args rest);
          IR.CCase s mb _ alts -> case IR.isSeqCore expr of {
            Just ((,) first next) -> seqW first next;
            Nothing -> let {
              w0 = case s of { IR.CVar x -> IS.insert (IR.xNameId x) lW; _ -> lW };
              w1 = case mb of { Just m -> IS.insert (IR.xNameId m) w0; Nothing -> w0 };
              p1 = case mb of { Just m -> IM.delete (IR.xNameId m) cP; Nothing -> cP };
              arm (IR.CoreAlt pat b) = (,,,) cid (case pat of { XDefaultPattern (Just d) -> IS.insert (IR.xNameId d) w1; _ -> w1 })
                (L.foldlStrict (\m pn -> IM.delete (IR.xNameId pn) m) p1 (X.patternNames pat)) b
            } in walk called esc ext cm (push s (L.append (L.map arm alts) rest))
          };
          IR.CApp _ _ -> case IR.applications expr of {
            (,) (IR.CPrim PSeq) [first, next] -> seqW first next;
            (,) (IR.CVar callee) args -> let { cId = IR.xNameId callee } in case IM.lookup cId workerInfo of {
              Just ((,,) ar _ _) -> if ar >= 1 && L.length args >= ar
                then let {
                  (,,) esc' ext' cm' = if L.length args == ar
                    then (,,) esc (if cid /= cId then IS.insert cId ext else ext) (IM.insertWith L.append cId [L.map (classifyArg cid lW cP) args] cm)
                    else (,,) (IS.insert cId esc) ext cm
                } in walk (IS.insert cId called) esc' ext' cm' (pushL args rest)
                else walk called (IS.insert cId esc) ext cm (pushL args rest);
              Nothing -> walk called esc ext cm (pushL args rest)
            };
            (,) h args -> walk called esc ext cm (case h of { IR.CApp _ _ -> pushL args rest; _ -> push h (pushL args rest) })
          };
          _ -> walk called esc ext cm rest
        }
      });
      (,,,) called esc ext cm = walk IS.empty IS.empty IS.empty IM.empty [((,,,) 0 staticWhnf IM.empty termView)];
      initMap = IM.foldlWithKey (\acc nid ((,,) ar _ _) ->
        if ar >= 1 && L.not (IS.member nid blockedIds) && L.not (IS.member nid esc) && IS.member nid ext
        then IM.insert nid (IS.fromList (L.range 0 (ar - 1))) acc else acc) IM.empty workerInfo;
      holds cur orig = case orig of {
        ArgKnownWhnf -> True; ArgNotWhnf -> False;
        ArgFromCaller c k -> case IM.lookup c cur of { Just s -> IS.member k s; Nothing -> False }
      };
      step cur = IM.foldlWithKey (\((,) ch acc) nid idxSet -> let {
          sites = IM.findWithDefault [] nid cm;
          nextSet = IS.fromList (L.filter (\idx -> L.all (\os -> case L.at idx os of { Just o -> holds cur o; Nothing -> False }) sites) (IS.toList idxSet))
        } in (,) (ch || IS.size nextSet /= IS.size idxSet) (if IS.null nextSet then acc else IM.insert nid nextSet acc)) ((,) False IM.empty) cur;
      solve fuel cur = if fuel <= 0 || IM.null cur then cur
        else case step cur of { (,) True next -> solve (fuel - 1) next; (,) False next -> next }
    } in (,) called (solve 16 initMap);

  buildWorkerSpec :: CF.ConstructorFieldFacts ->
                     Map String ((,) Int Int) -> Map String ((,) Int Int) ->
                     IntSet -> IntSet -> IntSet -> IntMap IntSet -> IntMap SH.ScalarHint ->
                     XName -> A.WorkerFunction -> D.WorkerDemand -> WorkerSpec;
  buildWorkerSpec ctorFacts constructors families lockedIds exportIds internalCalledIds alwaysWhnfMap hints name f demand =
    let {
      nid = IR.xNameId name;
      isPublic = IS.member nid exportIds;
      isLocked = IS.member nid lockedIds;
      allowUnbox = L.not isPublic || IS.member nid internalCalledIds;
      params = A.parameters f;
      prefixIds = IS.fromList (L.map IR.xNameId (D.wdOrderedPrefix demand));
      alwaysWhnfIdxs = IM.findWithDefault IS.empty nid alwaysWhnfMap;
      indexedParams = L.zip (L.range 0 (L.length params - 1)) params;
      hasCore = True;
      evalSteps = D.callSiteEvalPlanWithCaptures (A.captures f) params demand;
      body = A.functionBody f;
      boxedParams = L.map (\((,) idx p) -> lowerBoxedParam prefixIds idx p) indexedParams;
      boxedReps = flattenParamReps boxedParams;
      hasInternalCall = IS.member nid internalCalledIds;
      (,) usedIntIds intBodyEligible =
        if isLocked || L.not hasInternalCall then (,) IS.empty False else analyzeIntBody name body;
      intIdxSet =
        if isLocked || L.not hasInternalCall || IS.null usedIntIds
        then IS.empty
        else IS.fromList
          (L.mapMaybe
             (\((,) idx p) ->
                let { pid = IR.xNameId p } in
                if (IS.member pid prefixIds || IS.member idx alwaysWhnfIdxs) &&
                   SH.canUnboxIntParam hints True pid && IS.member pid usedIntIds
                then Just idx
                else Nothing)
             indexedParams)
    } in
    if isLocked
    then WorkerSpec name isPublic demand boxedParams evalSteps boxedReps ReturnBoxed hasCore
    else if L.not allowUnbox
         then let {
           ret = lowerReturn name (L.length params) False constructors families hints body (D.wdReturn demand)
         } in WorkerSpec name isPublic demand boxedParams evalSteps boxedReps ret hasCore
         else case D.planPrivateUnbox lockedIds hints name f demand of {
           Nothing ->
             if L.not (IS.null intIdxSet) && intBodyEligible
             then let {
               loweredParams =
                 L.zipWith
                   (\((,) idx p) ad -> lowerPrivateParam ctorFacts constructors families hints body IS.empty intIdxSet idx p ad)
                   indexedParams
                   (D.wdArgs demand);
               reps = flattenParamReps loweredParams;
               ret = lowerReturn name (L.length params) True constructors families hints body (D.wdReturn demand)
             } in WorkerSpec name isPublic demand loweredParams evalSteps reps ret hasCore
             else let {
               ret = lowerReturn name (L.length params) True constructors families hints body (D.wdReturn demand)
             } in WorkerSpec name isPublic demand boxedParams evalSteps boxedReps ret hasCore;
           Just (D.UnboxPlan argDemands steps doubleIndices retCpr) ->
             let {
               doubleSet = IS.fromList doubleIndices;
               loweredParams =
                 L.zipWith
                   (\((,) idx p) ad -> lowerPrivateParam ctorFacts constructors families hints body doubleSet intIdxSet idx p ad)
                   indexedParams
                   argDemands;
               reps = flattenParamReps loweredParams;
               ret = lowerReturn name (L.length params) True constructors families hints body retCpr
             } in WorkerSpec name isPublic demand loweredParams steps reps ret hasCore
         };

  -- Build the unified whole-unit Worker/Wrapper plan over CoreExpr.
  -- Public ABI v9 @_w_ exports are separate thin wrappers emitted by Codegen.hs,
  -- so private @mlf.result.<id> CPR stays enabled on demand for all non-locked
  -- workers, while parameter unboxing / ReturnDouble for exports activates when
  -- the worker has at least one crate-internal call site.
  planWorkerWrapper :: CF.ConstructorFieldFacts ->
                       IntMap ((,) String ([] Bool)) ->
                       Map String ((,) Int Int) ->
                       Map String ((,) Int Int) ->
                       IntMap ((,) Int ([] Int)) ->
                       IntMap SH.ScalarHint ->
                       IntSet ->
                       IntSet ->
                       IntSet ->
                       IntSet ->
                       Map XName A.WorkerFunction ->
                       IR.CoreExpr ->
                       WorkerWrapperPlan;
  planWorkerWrapper ctorFacts strictWrappers constructors families directDemands
                    rawHints staticWhnf excluded kernelIds exportIds fs termView =
    let {
      refinedHints =
        if Core.isStaticDataCore termView
        then rawHints
        else SH.inferErasedHintsWithConTable (CF.conTable ctorFacts) constructors families rawHints termView;
      demands =
        D.analyzeWorkerDemandsWithWrappers
          D.PureValue staticWhnf constructors families directDemands
          ctorFacts strictWrappers refinedHints fs;
      lockedIds = IS.union kernelIds excluded;
      (,) internalCalledIds alwaysWhnfMap =
        collectCallSiteFacts staticWhnf (IS.union exportIds lockedIds) demands fs termView;
      specs =
        M.mapWithKey
          (\name f ->
             let {
               demand =
                 M.findWithDefault IR.compareXName
                   (D.WorkerDemand (L.map (\_ -> D.Lazy) (A.parameters f)) [] False D.CprTop)
                   name
                   demands
             } in
             buildWorkerSpec ctorFacts constructors families lockedIds exportIds internalCalledIds
               alwaysWhnfMap refinedHints name f demand)
          fs
    } in WorkerWrapperPlan specs demands ctorFacts strictWrappers refinedHints;

  planWorkerWrapperWithFacts :: CodegenFacts ->
                                Map String ((,) Int Int) ->
                                Map String ((,) Int Int) ->
                                IntMap ((,) Int ([] Int)) ->
                                IntSet ->
                                IntSet ->
                                IntSet ->
                                IntSet ->
                                Map XName A.WorkerFunction ->
                                IR.CoreExpr ->
                                WorkerWrapperPlan;
  planWorkerWrapperWithFacts (CodegenFacts ctorFacts strictWrappers rawHints)
                             constructors families directDemands
                             staticWhnf excluded kernelIds exportIds fs termView =
    planWorkerWrapper ctorFacts strictWrappers constructors families directDemands
      rawHints staticWhnf excluded kernelIds exportIds fs termView;

  lookupWorkerSpec :: WorkerWrapperPlan -> XName -> Maybe WorkerSpec;
  lookupWorkerSpec plan name = M.lookup IR.compareXName name (wwpSpecs plan);

  isParamUnboxed :: ParamLowering -> Bool;
  isParamUnboxed pl =
    case pl of {
      ParamBoxedLazy _ _ -> False;
      ParamBoxedStrict _ _ -> False;
      ParamUnboxedDouble _ _ -> True;
      ParamUnboxedInt _ _ -> True;
      ParamUnboxedProd _ _ _ _ -> True;
      ParamAbsent _ _ -> True
    };

  hasCprReturn :: WorkerSpec -> Bool;
  hasCprReturn spec =
    case wsReturn spec of {
      ReturnBoxed -> False;
      ReturnDouble -> True;
      ReturnProd2 _ _ -> True;
      ReturnSum1 _ -> True
    };

  isUnboxedWorker :: WorkerSpec -> Bool;
  isUnboxedWorker spec =
    L.any isParamUnboxed (wsParams spec) || hasCprReturn spec;

  workerParamReps :: WorkerSpec -> [] IR.RuntimeRep;
  workerParamReps = wsUnboxedReps;

  -- Exact saturated strict-wrapper recognition on CoreExpr via .mlfci wrapperIds
  -- (zero "$strict$" string-prefix heuristics).
  matchStrictWrapper :: IntMap ((,) String ([] Bool)) -> IR.CoreExpr -> Maybe (StrictCtorCall IR.CoreExpr);
  matchStrictWrapper wrappers expr =
    if IM.null wrappers
    then Nothing
    else case expr of {
      IR.CApp _ _ ->
        case IR.applications expr of {
          (,) (IR.CVar n) args ->
            case IM.lookup (IR.xNameId n) wrappers of {
              Just ((,) ctor bits) ->
                if L.length args == L.length bits
                then Just (StrictCtorCall ctor bits args)
                else Nothing;
              Nothing -> Nothing
            };
          _ -> Nothing
        };
      _ -> Nothing
    };

  matchStrictWrapperCore :: IntMap ((,) String ([] Bool)) -> IR.CoreExpr -> Maybe (StrictCtorCall IR.CoreExpr);
  matchStrictWrapperCore = matchStrictWrapper;

  -- Derive ABI v9 @_w_ direct-export strict argument order from wdOrderedPrefix.
  -- Stops at the first non-parameter (e.g. a strict capture) so cross-crate
  -- callers never force a later parameter ahead of an earlier capture.
  planDirectExportOrder :: WorkerWrapperPlan -> XName -> A.WorkerFunction -> [] Int;
  planDirectExportOrder plan name f =
    let {
      params = A.parameters f;
      paramIndex =
        L.foldlStrict
          (\acc ((,) idx p) -> IM.insert (IR.xNameId p) idx acc)
          IM.empty
          (L.zip (L.range 0 (L.length params - 1)) params);
      orderedNames =
        case lookupWorkerSpec plan name of {
          Nothing -> A.entryOrder f;
          Just spec -> D.wdOrderedPrefix (wsDemand spec)
        };
      takeLeadingParams names =
        case names of {
          [] -> [];
          (:) p rest ->
            case IM.lookup (IR.xNameId p) paramIndex of {
              Just idx -> (:) idx (takeLeadingParams rest);
              Nothing -> []
            }
        }
    } in takeLeadingParams orderedNames;

  -- Track 2B-2 helper: sound write-barrier omission check for PWriteSTArray.
  -- Requires BOTH proven canonical WHNF AND nursery-exempt ScalarHint.
  canSkipStArrayWriteBarrier :: Map String ((,) Int Int) -> Map String ((,) Int Int) ->
                                WorkerWrapperPlan -> Bool -> IR.CoreExpr -> Bool;
  canSkipStArrayWriteBarrier constructors families plan =
    SH.canSkipWriteBarrier constructors families (wwpHints plan)
}
