-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.Result where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.LLVM.Analysis as A;
  import qualified Bootstrap.LLVM.Optimize as O;
  -- Two mutually exclusive 2-register aggregate return shapes (16 bytes each):
  --   ResultSum1  -> { i64, ptr } (0+1 Maybe / 1+1 Either sums)
  --   ResultProd2 -> { ptr, ptr } (2-field single-constructor products)
  -- Fields remain LAZY canonical ABI v9 pointers. No demand or canonical-pointer
  -- fact is added.
  data ResultShape = ResultSum1 | ResultProd2;
  eqResultShape :: ResultShape -> ResultShape -> Bool;
  eqResultShape left right = case (,) left right of {
    (,) ResultSum1 ResultSum1 -> True;
    (,) ResultProd2 ResultProd2 -> True;
    _ -> False
  };
  -- A descriptor is (constructor name, (actual runtime tag, field count)).
  data ResultInfo = ResultInfo ResultShape ([] ((,) String ((,) Int Int))) ([] XName);
  data ReturnSummary = ReturnSummary (Map String ((,) Int Int)) (Set XName);
  data ReturnGraph = ReturnGraph (Map XName ReturnSummary) (Map String ((,) Int Int));
  resultShape :: ResultInfo -> ResultShape;
  resultShape (ResultInfo shape _ _) = shape;
  alternatives :: ResultInfo -> [] ((,) String ((,) Int Int));
  alternatives (ResultInfo _ constructors _) = constructors;
  workers :: ResultInfo -> [] XName;
  workers (ResultInfo _ _ names) = names;
  memberWorker :: ResultInfo -> XName -> Bool;
  memberWorker info name = L.any (O.eqName name) (workers info);
  descriptor :: ResultInfo -> String -> Maybe ((,) Int Int);
  descriptor info name = descriptorIn name (alternatives info);
  descriptorIn :: String -> [] ((,) String ((,) Int Int)) -> Maybe ((,) Int Int);
  descriptorIn name entries = case entries of {
    [] -> Nothing;
    (:) ((,) key value) rest -> if eqString name key then Just value else descriptorIn name rest
  };
  -- Enforce strict mutual exclusion between ResultSum1 ({ i64, ptr }) and
  -- ResultProd2 ({ ptr, ptr }): an arity-2 constructor can never share a
  -- return closure with any other constructor.
  compatibleConstructors :: Map String ((,) Int Int) -> Bool;
  compatibleConstructors constructors = case M.toList constructors of {
    [] -> True;
    (:) ((,) _ ((,) _ arity)) [] ->
      (arity == 0) || ((arity == 1) || (arity == 2));
    (:) ((,) _ ((,) firstTag firstArity)) ((:) ((,) _ ((,) secondTag secondArity)) []) ->
      (firstTag /= secondTag) &&
      ((firstArity == 0) || (firstArity == 1)) &&
      ((secondArity == 0) || (secondArity == 1));
    _ -> False
  };
  classifyConstructors :: Map String ((,) Int Int) -> Maybe ResultShape;
  classifyConstructors constructors = case M.toList constructors of {
    (:) ((,) _ ((,) _ 2)) [] -> Just ResultProd2;
    (:) ((,) _ ((,) firstTag firstArity)) ((:) ((,) _ ((,) secondTag secondArity)) []) ->
      if (firstTag /= secondTag) &&
         (((firstArity == 0) && (secondArity == 1)) ||
          ((firstArity == 1) && (secondArity == 0)) ||
          ((firstArity == 1) && (secondArity == 1)))
      then Just ResultSum1
      else Nothing;
    _ -> Nothing
  };
  relevantSum :: ResultInfo -> Bool;
  relevantSum info = case resultShape info of {
    ResultSum1 -> True;
    ResultProd2 -> False
  };
  -- Scope-aware free-occurrence checks used by both call-site ranking and
  -- Codegen's XELet+XECase dead-binder guard.
  patternBinds :: XName -> XPattern -> Bool;
  patternBinds target pattern = case pattern of {
    XDefaultPattern optional -> case optional of {
      Just n -> O.eqName target n;
      Nothing -> False
    };
    XConstructorPattern _ fields ->
      L.any (\optional -> case optional of {
        Just n -> O.eqName target n;
        Nothing -> False
      }) fields
  };
  occursFree :: XName -> XErased -> Bool;
  occursFree target expression = case expression of {
    XEVar n -> O.eqName target n;
    XEAbs n body -> if O.eqName target n then False else occursFree target body;
    XEApp f a -> occursFree target f || occursFree target a;
    XELet n rhs body ->
      occursFree target rhs || (if O.eqName target n then False else occursFree target body);
    XELetRec bindings body ->
      if L.any (\entry -> O.eqName target (L.fst entry)) bindings
      then False
      else L.any (\entry -> occursFree target (L.snd entry)) bindings || occursFree target body;
    XECase scrutinee alts ->
      occursFree target scrutinee || occursFreeInAlternatives target alts;
    _ -> False
  };
  occursFreeInAlternatives :: XName -> [] XErasedAlternative -> Bool;
  occursFreeInAlternatives target alts =
    L.any (\(XErasedAlternative pat body) ->
      L.not (patternBinds target pat) && occursFree target body) alts;
  matchableAlternatives :: [] XErasedAlternative -> Bool;
  matchableAlternatives alts = case alts of {
    (:) (XErasedAlternative (XConstructorPattern _ fields) _) [] ->
      L.length fields == 2;
    (:) (XErasedAlternative (XConstructorPattern first firstFields) _)
      ((:) (XErasedAlternative (XConstructorPattern second secondFields) _) []) ->
      L.not (eqString first second) && L.length firstFields <= 1 && L.length secondFields <= 1;
    (:) (XErasedAlternative (XConstructorPattern _ firstFields) _)
      ((:) (XErasedAlternative (XDefaultPattern optional) defaultBody) []) ->
      L.length firstFields <= 1 &&
      (case optional of {
        Nothing -> True;
        Just bound -> L.not (occursFree bound defaultBody)
      });
    _ -> False
  };
  summaryConstructors :: ReturnSummary -> Map String ((,) Int Int);
  summaryConstructors (ReturnSummary constructors calls) = constructors;
  summaryCalls :: ReturnSummary -> Set XName;
  summaryCalls (ReturnSummary constructors calls) = calls;
  mergeSummary :: ReturnSummary -> ReturnSummary -> Maybe ReturnSummary;
  mergeSummary left right =
    let { constructors = M.union compareString (summaryConstructors left) (summaryConstructors right);
          calls = S.union O.compareName (summaryCalls left) (summaryCalls right)
        } in
    if ((M.size constructors <= 2) && ((S.size calls <= 64) && compatibleConstructors constructors))
    then Just (ReturnSummary constructors calls)
    else Nothing;
  -- Only RETURN POSITIONS constrain the result. Scrutinees, conditions,
  -- let RHSs and constructor payloads keep ordinary evaluation/ABI behavior.
  scan :: Map String ((,) Int Int) -> Map XName A.WorkerFunction -> XErased -> Maybe ReturnSummary;
  scan constructors functions expression = case expression of {
    XELet name value body -> scan constructors functions body;
    XELetRec bindings body -> scan constructors functions body;
    XECase subject branches -> case branches of {
      [] -> Nothing;
      _ -> scanBranches constructors functions branches (ReturnSummary M.empty S.empty)
    };
    XEVar name -> Nothing;
    _ -> case O.applications expression of {
      (,) (XEConstructor name) arguments -> case M.lookup compareString name constructors of {
        Just ((,) tag arity) ->
          if ((tag >= 0) &&
              (((arity == 0) || ((arity == 1) || (arity == 2))) &&
               (L.length arguments == arity)))
          then Just (ReturnSummary (M.singleton name ((,) tag arity)) S.empty)
          else Nothing;
        Nothing -> Nothing
      };
      (,) (XEPrimitive PIfThenElse) ((:) condition ((:) yes ((:) no []))) ->
        case scan constructors functions yes of {
          Nothing -> Nothing;
          Just left -> case scan constructors functions no of {
            Nothing -> Nothing;
            Just right -> mergeSummary left right
          }
        };
      (,) (XEPrimitive PSeq) ((:) first ((:) next [])) ->
        scan constructors functions next;
      (,) (XEVar name) arguments -> case M.lookup O.compareName name functions of {
        Just function ->
          if (L.length arguments == L.length (A.parameters function))
          then Just (ReturnSummary M.empty (S.singleton name))
          else Nothing;
        Nothing -> Nothing
      };
      _ -> Nothing
    }
  };
  scanBranches :: Map String ((,) Int Int) -> Map XName A.WorkerFunction ->
                  [] XErasedAlternative -> ReturnSummary -> Maybe ReturnSummary;
  scanBranches constructors functions branches accumulated = case branches of {
    [] -> Just accumulated;
    (:) (XErasedAlternative pattern body) rest -> case scan constructors functions body of {
      Nothing -> Nothing;
      Just found -> case mergeSummary accumulated found of {
        Nothing -> Nothing;
        Just next -> scanBranches constructors functions rest next
      }
    }
  };
  -- Each reachable return-call worker is scanned at most once. Reject the
  -- complete closure on budget exhaustion: never accept a truncated graph.
  collect :: Map String ((,) Int Int) -> Map XName A.WorkerFunction -> [] XName ->
             Int -> Int -> Map XName ReturnSummary -> Map String ((,) Int Int) -> Maybe ReturnGraph;
  collect constructors functions pending functionBudget nodeBudget graph allConstructors = case pending of {
    [] -> Just (ReturnGraph graph allConstructors);
    (:) name rest ->
      if M.member O.compareName name graph
      then collect constructors functions rest functionBudget nodeBudget graph allConstructors
      else if (functionBudget <= 0)
           then Nothing
           else case M.lookup O.compareName name functions of {
             Nothing -> Nothing;
             Just function ->
               let { body = A.functionBody function;
                     remaining = O.remainingSize 512 body;
                     cost = 512 - remaining
                   } in
               if ((remaining < 0) || (cost > nodeBudget))
               then Nothing
               else case scan constructors functions body of {
                 Nothing -> Nothing;
                 Just found ->
                   let { joined = M.union compareString allConstructors (summaryConstructors found) } in
                   if ((M.size joined > 2) || L.not (compatibleConstructors joined))
                   then Nothing
                   else collect constructors functions
                          (L.append (S.toList (summaryCalls found)) rest)
                          (functionBudget - 1) (nodeBudget - cost)
                          (M.insert O.compareName name found graph) joined
               }
           }
  };
  factsFor :: Map XName (Set String) -> XName -> Set String;
  factsFor facts name = M.findWithDefault O.compareName S.empty name facts;
  nextFacts :: Map XName (Set String) -> ReturnSummary -> Set String;
  nextFacts facts summary =
    S.union compareString
      (S.fromList compareString (M.keys (summaryConstructors summary)))
      (S.unions compareString (L.map (factsFor facts) (S.toList (summaryCalls summary))));
  sameNames :: Set String -> Set String -> Bool;
  sameNames left right = L.eqList eqString (S.toList left) (S.toList right);
  productive :: Map XName (Set String) -> Bool;
  productive facts = L.all (\entry -> L.not (S.null (L.snd entry))) (M.toList facts);
  solve :: Int -> Map XName ReturnSummary -> Map XName (Set String) -> Bool;
  solve fuel graph facts =
    if (fuel <= 0) then False
    else let { next = M.map (nextFacts facts) graph } in
      if M.eqMap O.eqName sameNames facts next
      then productive next
      else solve (fuel - 1) graph next;
  infer :: Map String ((,) Int Int) -> Map XName A.WorkerFunction -> XName -> Maybe ResultInfo;
  infer constructors functions root =
    case collect constructors functions ((:) root []) 64 4096 M.empty M.empty of {
      Nothing -> Nothing;
      Just (ReturnGraph graph allConstructors) ->
        case classifyConstructors allConstructors of {
          Nothing -> Nothing;
          Just shape ->
            let {
              initial = M.map
                (\summary -> S.fromList compareString (M.keys (summaryConstructors summary))) graph
            } in
            if solve (M.size graph + 1) graph initial
            then Just (ResultInfo shape (M.toList allConstructors) (M.keys graph))
            else Nothing
        }
    };
  -- Strict single-pass counter of direct and dead-binder XELet+XECase
  -- scrutinee call sites. Tail-recursive on XELet spines for O(1) stack.
  bumpCount :: Int -> IntMap Int -> IntMap Int;
  bumpCount key counts =
    let { next = IM.findWithDefault 0 key counts + 1 } in
    seq next (IM.insert key next counts);
  countCaseSites :: Map XName A.WorkerFunction -> XErased -> IntMap Int;
  countCaseSites functions root =
    let {
      arities = M.foldlWithKeyStrict
        (\acc name f -> IM.insert (O.nameId name) (L.length (A.parameters f)) acc)
        IM.empty functions;
      recordScrutinee expr alts acc =
        if L.not (matchableAlternatives alts) then acc
        else case O.applications expr of {
          (,) (XEVar callee) args ->
            let { cid = O.nameId callee } in
            case IM.lookup cid arities of {
              Just arity -> if L.length args == arity then bumpCount cid acc else acc;
              Nothing -> acc
            };
          _ -> acc
        };
      walkAlts acc alts = L.foldlStrict (\a (XErasedAlternative _ b) -> walk a b) acc alts;
      walk acc expr = seq acc (case expr of {
        XEAbs _ body -> walk acc body;
        XEApp f a -> let { acc1 = walk acc f } in seq acc1 (walk acc1 a);
        XELet n rhs body ->
          let {
            acc0 = case body of {
              XECase (XEVar sc) alts ->
                if O.eqName n sc && L.not (IM.member (O.nameId n) arities) &&
                   matchableAlternatives alts
                then case O.applications rhs of {
                  (,) (XEVar callee) args ->
                    let { cid = O.nameId callee } in
                    case IM.lookup cid arities of {
                      Just arity ->
                        if L.length args == arity && L.not (occursFreeInAlternatives n alts)
                        then bumpCount cid acc
                        else acc;
                      Nothing -> acc
                    };
                  _ -> acc
                }
                else acc;
              _ -> acc
            };
            acc1 = walk acc0 rhs
          } in seq acc1 (walk acc1 body);
        XELetRec bindings body ->
          let { acc1 = L.foldlStrict (\a entry -> walk a (L.snd entry)) acc bindings } in
          seq acc1 (walk acc1 body);
        XECase scrutinee alts ->
          let {
            acc0 = recordScrutinee scrutinee alts acc;
            acc1 = walk acc0 scrutinee
          } in seq acc1 (walkAlts acc1 alts);
        _ -> acc
      })
    } in walk IM.empty root;
  -- Reserve a whole validated closure atomically, checking shape agreement on
  -- every shared callee. Shared callees count once toward the node budget.
  reserve :: Map XName A.WorkerFunction -> ResultShape -> [] XName ->
             Map XName ResultShape -> Int -> Maybe ((,) (Map XName ResultShape) Int);
  reserve functions shape names admitted remainingNodes = case names of {
    [] -> Just ((,) admitted remainingNodes);
    (:) name rest ->
      case M.lookup O.compareName name admitted of {
        Just existing ->
          if eqResultShape existing shape
          then reserve functions shape rest admitted remainingNodes
          else Nothing;
        Nothing ->
          if (M.size admitted >= 512)
          then Nothing
          else case M.lookup O.compareName name functions of {
            Nothing -> Nothing;
            Just function ->
              let { remaining = O.remainingSize 512 (A.functionBody function);
                    cost = 512 - remaining
                  } in
              if ((remaining < 0) || (cost > remainingNodes))
              then Nothing
              else reserve functions shape rest
                     (M.insert O.compareName name shape admitted) (remainingNodes - cost)
          }
      }
  };
  planVisit :: Map String ((,) Int Int) -> Map XName A.WorkerFunction -> Set XName ->
               [] ((,,) Int Int ((,) XName A.WorkerFunction)) ->
               Map XName ResultShape -> Int ->
               Map XName ResultInfo -> Map XName ResultInfo;
  planVisit constructors functions excluded entries admitted remainingNodes roots =
    if (remainingNodes <= 0) then roots
    else case entries of {
      [] -> roots;
      (:) ((,,) _ _ ((,) name function)) rest ->
        case scan constructors functions (A.functionBody function) of {
          Nothing -> planVisit constructors functions excluded rest admitted remainingNodes roots;
          Just _ -> case infer constructors functions name of {
            Nothing -> planVisit constructors functions excluded rest admitted remainingNodes roots;
            Just info ->
              if L.all (\worker -> L.not (S.member O.compareName worker excluded)) (workers info)
              then case reserve functions (resultShape info) (workers info) admitted remainingNodes of {
                Nothing -> planVisit constructors functions excluded rest admitted remainingNodes roots;
                Just ((,) nextWorkers nextNodes) ->
                  planVisit constructors functions excluded rest nextWorkers nextNodes
                    (M.insert O.compareName name info roots)
              }
              else planVisit constructors functions excluded rest admitted remainingNodes roots
          }
        }
    };
  compareCandidate :: (,,) Int Int ((,) XName A.WorkerFunction) ->
                      (,,) Int Int ((,) XName A.WorkerFunction) -> Int;
  compareCandidate ((,,) callsA costA ((,) nameA _)) ((,,) callsB costB ((,) nameB _)) =
    if callsA > callsB then 0 - 1
    else if callsA < callsB then 1
    else if costA < costB then 0 - 1
    else if costA > costB then 1
    else O.compareName nameA nameB;
  -- Immutable root plan, computed before any private clone is emitted.
  -- Rank candidates strictly by immediate/dead-let case-scrutinee call count
  -- (smaller AST tie-breaker) and enforce a bounded AST node budget.
  plan :: Map String ((,) Int Int) -> Map XName A.WorkerFunction -> Set XName ->
          XErased -> Map XName ResultInfo;
  plan constructors functions excluded term =
    let {
      counts = countCaseSites functions term;
      candidates = L.sortBy compareCandidate
        (L.foldlStrict
           (\acc entry -> case entry of {
             (,) name function ->
               let { calls = IM.findWithDefault 0 (O.nameId name) counts } in
               if calls <= 0 || S.member O.compareName name excluded then acc
               else let { remaining = O.remainingSize 512 (A.functionBody function) } in
                 if remaining < 0 then acc
                 else (:) ((,,) calls (512 - remaining) entry) acc
           })
           [] (M.toList functions))
    } in
    planVisit constructors functions excluded candidates M.empty 32768 M.empty
}
