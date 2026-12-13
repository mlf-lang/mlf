-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.StrictFields where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.RuntimeIR as IR;
  import qualified Bootstrap.LLVM.Analysis as A;
  -- Prove stored WHNF pointers without adding evaluation. Keep this traversal
  -- aligned with LLVM.Codegen: strict workers/lets have canonical pointers;
  -- callback captures and recursive holes are unknown. Partial or escaping
  -- constructors invalidate all fields; facts meet across every saturated site.
  data Work = Evaluate (Set XName) IR.CoreExpr | Suspend (Set XName) IR.CoreExpr;
  arity :: Map String Int -> String -> Int;
  arity cs c = M.findWithDefault compareString (0 - 1) c cs;
  meet :: [] Bool -> [] Bool -> [] Bool;
  meet xs ys =
    case xs of {
      [] -> [];
      (:) x rest ->
        case ys of {
          [] -> [];
          (:) y tail -> (:) (x && y) (meet rest tail)
        }
    };
  record :: String -> [] Bool -> Map String ([] Bool) -> Map String ([] Bool);
  record c flags facts = M.insertWith compareString meet c flags facts;
  falseFields :: Int -> [] Bool;
  falseFields count = if (count <= 0) then [] else (:) False (falseFields (count - 1));
  escape :: Map String Int -> String -> Map String ([] Bool) -> Map String ([] Bool);
  escape cs c facts = record c (falseFields (arity cs c)) facts;
  atom :: Map String Int -> Map XName A.WorkerFunction -> Set XName -> IR.CoreExpr -> Bool;
  atom cs fs known expression =
    case expression of {
      IR.CVar n -> (S.member IR.compareXName n known || M.member IR.compareXName n fs);
      IR.CInt _ -> True;
      IR.CDouble _ -> True;
      IR.CBool _ -> True;
      IR.CString _ -> True;
      IR.CPrim _ -> True;
      IR.CCon _ -> True;
      IR.CLam _ _ _ -> True;
      _ ->
        case IR.applications expression of {
          (,) (IR.CCon c) args -> (L.length args == arity cs c);
          _ -> False
        }
    };
  caseWork :: Set XName -> IR.CoreAlt -> Work;
  caseWork known (IR.CoreAlt pattern body) =
    case pattern of {
      XDefaultPattern optional ->
        Evaluate
          (case optional of {
             Nothing -> known;
             Just n -> S.insert IR.compareXName n known
           })
          body;
      _ ->
        Evaluate
          (S.difference IR.compareXName known (S.fromList IR.compareXName (IR.patternNames pattern)))
          body
    };
  recursiveWork :: Map XName A.WorkerFunction ->
                   Set XName -> (,,) XName IR.RuntimeRep IR.CoreExpr -> [] Work -> [] Work;
  recursiveWork fs known ((,,) n _ rhs) rest =
    if M.member IR.compareXName n fs then rest else (:) (Suspend known rhs) rest;
  argumentWork :: Set XName -> Set XName -> (,) XName IR.CoreExpr -> Work;
  argumentWork known strict ((,) n arg) =
    if S.member IR.compareXName n strict then Evaluate known arg else Suspend known arg;
  -- Inserting a field first demands the previous map. A bare constructor
  -- first tests its arity. Force those decisions from the last site back
  -- to the first, then replay the inserts without retaining a call stack.
  -- Preserve the shape and field demand of the incoming map, including a
  -- partially known subtree. A stored list is inspected only on lookup.
  mapFieldPayload :: forall a b. (a -> b) -> Map String a -> Map String b;
  mapFieldPayload f tree = case tree of {
    MapEmpty -> MapEmpty;
    MapNode n k v left right -> MapNode n k (f v)
      (mapFieldPayload f left) (mapFieldPayload f right)
  };
  -- Each meet first needs the list spines from the newest site to the
  -- oldest. Booleans are inspected in that same order only if the caller
  -- demands the resulting field. An empty row terminates the column.
  meetFieldRows :: [] ([] Bool) -> [] Bool;
  meetFieldRows rows = case rows of {
    [] -> [];
    [only] -> only;
    _ -> let {
      gather remaining heads tails = case remaining of {
        [] -> (:) (L.all (\flag -> flag) (L.reverse heads)) (meetFieldRows (L.reverse tails));
        (:) row rest -> case row of {
          [] -> [];
          (:) flag tail -> gather rest ((:) flag heads) ((:) tail tails)
        }
      }
    } in gather rows [] []
  };
  finishFieldRecords :: Map String ([] Bool) -> [] ((,) String ([] Bool)) -> Map String ([] Bool);
  finishFieldRecords initial rows = case rows of {
    [] -> initial;
    _ -> let {
      add facts ((,) c flags) = M.insertWith compareString (\_ prior -> (:) flags prior) c [flags] facts;
      gather remaining ordered = case remaining of {
        [] -> mapFieldPayload meetFieldRows
          (L.foldlStrict add (mapFieldPayload (\flags -> [flags]) initial) ordered);
        (:) row rest -> seq row (gather rest ((:) row ordered))
      }
    } in gather rows []
  };
  run :: Bool ->
         Map String Int ->
         Map XName A.WorkerFunction ->
         Map String ([] Bool) -> [] Work -> Map String ([] Bool);
  run evaluated cs fs facts work = runFields evaluated cs fs facts [] work;
  application :: Bool ->
                 Map String Int ->
                 Map XName A.WorkerFunction ->
                 Set XName ->
                 IR.CoreExpr -> Map String ([] Bool) -> [] Work -> Map String ([] Bool);
  application evaluated cs fs known expression facts rest = applicationFields evaluated cs fs known expression facts [] rest;
  dynamic :: Bool ->
             Map String Int ->
             Map XName A.WorkerFunction ->
             Set XName -> IR.CoreExpr -> Map String ([] Bool) -> [] Work -> Map String ([] Bool);
  dynamic evaluated cs fs known expression facts rest = dynamicFields evaluated cs fs known expression facts [] rest;
  runFields :: Bool ->
         Map String Int ->
         Map XName A.WorkerFunction ->
         Map String ([] Bool) -> [] ((,) String ([] Bool)) -> [] Work -> Map String ([] Bool);
  runFields evaluated cs fs initial pending work =
    case work of {
      [] -> finishFieldRecords initial pending;
      (:) (Suspend known expression) rest ->
        runFields evaluated cs fs initial pending
          ((:) (Evaluate (if atom cs fs known expression then known else S.empty) expression)
             rest);
      (:) (Evaluate known expression) rest ->
        case expression of {
          IR.CLam _ _ body -> runFields evaluated cs fs initial pending ((:) (Evaluate S.empty body) rest);
          IR.CLet n _ rhs body ->
            if M.member IR.compareXName n fs
            then runFields evaluated cs fs initial pending ((:) (Evaluate known body) rest)
            else if S.member IR.compareXName n (A.demanded fs body)
                 then runFields evaluated cs fs initial pending
                        ((:) (Evaluate known rhs)
                           ((:) (Evaluate (S.insert IR.compareXName n known) body) rest))
                 else runFields evaluated cs fs initial pending
                        ((:) (Suspend known rhs)
                           ((:) (Evaluate (S.delete IR.compareXName n known) body) rest));
          IR.CLetRec bindings body ->
            let {
              local =
                S.difference IR.compareXName known
                  (S.fromList IR.compareXName
                     (L.map (\((,,) n _ _) -> n) bindings))
            } in
            runFields evaluated cs fs initial pending
              (L.foldr (recursiveWork fs local) ((:) (Evaluate local body) rest) bindings);
          IR.CJoin _ j params rhs body ->
            let {
              rhsKnown = S.difference IR.compareXName known (S.fromList IR.compareXName (L.map L.snd params));
              bodyKnown = S.delete IR.compareXName j known
            } in
            runFields evaluated cs fs initial pending
              ((:) (Evaluate rhsKnown rhs) ((:) (Evaluate bodyKnown body) rest));
          IR.CJoinRec _ defs body ->
            let {
              bodyKnown = S.difference IR.compareXName known
                (S.fromList IR.compareXName (L.map (\((,,) j _ _) -> j) defs));
              pushDef ((,,) _ params rhs) acc =
                let {
                  rhsKnown = S.difference IR.compareXName bodyKnown
                    (S.fromList IR.compareXName (L.map L.snd params))
                } in (:) (Evaluate rhsKnown rhs) acc
            } in
            runFields evaluated cs fs initial pending
              (L.foldr pushDef ((:) (Evaluate bodyKnown body) rest) defs);
          IR.CJump _ args ->
            runFields evaluated cs fs initial pending
              (L.append (L.map (Suspend known) args) rest);
          IR.CCase scrutinee mb _ alternatives ->
            case IR.isSeqCore expression of {
              Just ((,) first second) ->
                runFields evaluated cs fs initial pending
                  ((:) (Evaluate known first)
                     ((:) (Evaluate (if evaluated then afterForce known first else known) second) rest));
              Nothing ->
                let {
                  altKnown = case mb of { Nothing -> known; Just n -> S.insert IR.compareXName n known }
                } in
                runFields evaluated cs fs initial pending
                  ((:) (Evaluate known scrutinee)
                     (L.append (L.map (caseWork altKnown) alternatives) rest))
            };
          IR.CCon c ->
            runFields evaluated cs fs
              initial ((:) (if arity cs c == 0 then (,) c []
                else (,) c (falseFields (arity cs c))) pending)
              rest;
          IR.CApp _ _ -> applicationFields evaluated cs fs known expression initial pending rest;
          _ -> runFields evaluated cs fs initial pending rest
        }
    };
  applicationFields :: Bool ->
                 Map String Int ->
                 Map XName A.WorkerFunction ->
                 Set XName ->
                 IR.CoreExpr -> Map String ([] Bool) -> [] ((,) String ([] Bool)) -> [] Work -> Map String ([] Bool);
  applicationFields evaluated cs fs known expression initial pending rest =
    case IR.applications expression of {
      (,) (IR.CCon c) args ->
        if (L.length args == arity cs c)
        then runFields evaluated cs fs initial ((:) ((,) c (L.map (atom cs fs known) args)) pending)
               (L.append (L.map (Suspend known) args) rest)
        else dynamicFields evaluated cs fs known expression initial ((:) ((,) c (falseFields (arity cs c))) pending) rest;
      (,) (IR.CPrim PIfThenElse) ((:) condition ((:) yes ((:) no []))) ->
        runFields evaluated cs fs initial pending
          ((:) (Evaluate known condition)
             ((:) (Evaluate known yes) ((:) (Evaluate known no) rest)));
      (,) (IR.CPrim PSeq) ((:) first ((:) second [])) ->
        runFields evaluated cs fs initial pending
          ((:) (Evaluate known first)
             ((:) (Evaluate (if evaluated then afterForce known first else known) second) rest));
      (,) (IR.CPrim p) args ->
        if (L.length args == P.primitiveArity p)
        then runFields evaluated cs fs initial pending
               (L.append
                  (L.map
                     (\arg -> if P.primitiveStrict p then Evaluate known arg else Suspend known arg)
                     args)
                  rest)
        else dynamicFields evaluated cs fs known expression initial pending rest;
      (,) (IR.CVar n) args ->
        case M.lookup IR.compareXName n fs of {
          Just function ->
            if (L.length args == L.length (A.parameters function))
            then runFields evaluated cs fs initial pending
                   (L.append
                      (L.map (argumentWork known (A.strict function))
                         (L.zip (A.parameters function) args))
                      rest)
            else dynamicFields evaluated cs fs known expression initial pending rest;
          Nothing -> dynamicFields evaluated cs fs known expression initial pending rest
        };
      _ -> dynamicFields evaluated cs fs known expression initial pending rest
    };
  dynamicFields :: Bool ->
             Map String Int ->
             Map XName A.WorkerFunction ->
             Set XName -> IR.CoreExpr -> Map String ([] Bool) -> [] ((,) String ([] Bool)) -> [] Work -> Map String ([] Bool);
  dynamicFields evaluated cs fs known expression initial pending rest =
    case expression of {
      IR.CApp _ _ ->
        case IR.applications expression of {
          (,) f args ->
            runFields evaluated cs fs initial pending
              ((:) (Suspend known f) (L.append (L.map (Suspend known) args) rest))
        };
      _ -> runFields evaluated cs fs initial pending rest
    };
  infer :: Map String Int -> Map XName A.WorkerFunction -> IR.CoreExpr -> Map String ([] Bool);
  infer cs fs expression =
    run False cs fs M.empty
      ((:) (Evaluate S.empty expression)
         (L.map (\f -> Evaluate (A.strict f) (A.functionBody f)) (M.elems fs)));
  -- Representation proofs only need semantic WHNF, unlike direct field loads,
  -- which require a canonical pointer. In particular, seq of a recursive hole
  -- evaluates its target but does not replace the captured hole pointer.
  afterForce :: Set XName -> IR.CoreExpr -> Set XName;
  afterForce known expression =
    case expression of {
      IR.CVar n -> S.insert IR.compareXName n known;
      _ -> known
    };
  inferEvaluated :: Map String Int ->
                    Map XName A.WorkerFunction -> IR.CoreExpr -> Map String ([] Bool);
  inferEvaluated cs fs expression =
    run True cs fs M.empty
      ((:) (Evaluate S.empty expression)
         (L.map (\f -> Evaluate (A.strict f) (A.functionBody f)) (M.elems fs)))
}
