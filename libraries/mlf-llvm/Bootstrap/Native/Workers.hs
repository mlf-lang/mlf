-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Workers where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Build as ABI
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.Demand as D
import qualified Bootstrap.LLVM.Kernel as K
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.Native.Builder as B
import qualified Bootstrap.Native.Entry as Entry
import Bootstrap.Native.LowIR
import Bootstrap.Native.Prepare
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- The body and all private workers share one optimized identity space.
-- Static names and literal contents are tracked separately from captured
-- parameters. The last map assigns private root slots to shared values.
data WorkerPlan
  = WorkerPlan
      IR.CoreExpr
      (Map XName A.WorkerFunction)
      IntSet
      (IntMap String)
      (IntMap Int)
      [Codegen.DirectWorkerExport]
      [LowFunction]

symbol :: XName -> String
symbol name = "mlf.worker." ++ showInt (IR.xNameId name)

tailSymbol :: XName -> String
tailSymbol name = symbol name ++ ".tail"

data TailForward
  = ForwardTo IR.CoreExpr
  | NoForward !Int

-- True iff evaluating `root` in Return position performs no work other than
-- forcing and returning one of the pure aliases in `startAliases` unchanged.
-- Used by strict ordinary Return forwarding in Lower.hs so forwarding never
-- drops any demanded expression. Uses an explicit worklist so arbitrarily
-- deep chains never grow the C stack.
returnsUnchanged :: (XName -> Bool) -> IntSet -> IR.CoreExpr -> Bool
returnsUnchanged blocked startAliases root =
  let go todo = case todo of
        [] -> True
        (aliases, expr) : rest -> case expr of
          IR.CVar ref ->
            if IS.member (IR.xNameId ref) aliases
              then go rest
              else False
          IR.CLet n _ rhs body ->
            if blocked n
              then False
              else
                let next = IS.insert (IR.xNameId n) aliases
                 in seq next (go ((aliases, rhs) : (next, body) : rest))
          IR.CCase scrut binder _ [IR.CoreAlt (XDefaultPattern altBinder) body] ->
            let okBinder = case binder of
                  Nothing -> True
                  Just b -> L.not (blocked b)
                okAlt = case altBinder of
                  Nothing -> True
                  Just b -> L.not (blocked b)
             in if okBinder && okAlt
                  then
                    let withBinder = case binder of
                          Nothing -> aliases
                          Just b -> IS.insert (IR.xNameId b) aliases
                        withAlt = case altBinder of
                          Nothing -> withBinder
                          Just b -> IS.insert (IR.xNameId b) withBinder
                     in seq withAlt (go ((aliases, scrut) : (withAlt, body) : rest))
                  else False
          _ -> case IR.applications expr of
            (IR.CPrim PSeq, [first, next]) ->
              go ((aliases, first) : (aliases, next) : rest)
            _ -> False
   in go [(startAliases, root)]

-- Walk the direct CLet spine of a let body. On failure return the exact
-- number of consecutive spine CLets whose RHS already proved unchanged under
-- a superset of their own singleton alias set; by monotonicity those inner
-- lets cannot forward either, guaranteeing O(n) total work on consecutive
-- failing CLet alias chains.
checkReturnSpine :: (XName -> Bool) -> IntSet -> IR.CoreExpr -> Either Int ()
checkReturnSpine blocked startAliases root =
  let go spine aliases expr = case expr of
        IR.CLet n _ rhs body ->
          if blocked n
            then Left spine
            else
              if returnsUnchanged blocked aliases rhs
                then
                  let next = IS.insert (IR.xNameId n) aliases
                      spine1 = spine + 1
                   in seq next (seq spine1 (go spine1 next body))
                else Left spine
        _ ->
          if returnsUnchanged blocked aliases expr
            then Right ()
            else Left spine
   in go 0 startAliases root

-- Strict return-forwarding used by Lower.hs in Return position (never drops
-- any demand or reorders evaluation). Strict CCase only forwards when its
-- default arm returns the bound scrutinee with no extra work.
tailReturnForwardStep :: (XName -> Bool) -> IR.CoreExpr -> TailForward
tailReturnForwardStep blocked term = case term of
  IR.CLet n _ rhs body ->
    if blocked n
      then NoForward 0
      else case checkReturnSpine blocked (IS.singleton (IR.xNameId n)) body of
        Right () -> ForwardTo rhs
        Left skip -> NoForward skip
  IR.CCase scrut binder _ [IR.CoreAlt (XDefaultPattern altBinder) body] ->
    let okBinder = case binder of
          Nothing -> True
          Just b -> L.not (blocked b)
        okAlt = case altBinder of
          Nothing -> True
          Just b -> L.not (blocked b)
        bound0 = case binder of
          Nothing -> IS.empty
          Just b -> IS.singleton (IR.xNameId b)
        bound = case altBinder of
          Nothing -> bound0
          Just b -> IS.insert (IR.xNameId b) bound0
     in if okBinder && okAlt && L.not (IS.null bound) && returnsUnchanged blocked bound body
          then ForwardTo scrut
          else NoForward 0
  _ -> NoForward 0

tailReturnForward :: (XName -> Bool) -> IR.CoreExpr -> Maybe IR.CoreExpr
tailReturnForward blocked term = case tailReturnForwardStep blocked term of
  ForwardTo inner -> Just inner
  NoForward _ -> Nothing

data FlowStep
  = EvalFlow IR.CoreExpr
  | ExitLet !Int IR.CoreExpr
  | ExitAlt [Int]
  | ExitCase !(Maybe Int) [Int] IR.CoreExpr

-- Precompute logical parameter counts keyed by worker ID once per unit so
-- `tailEdges` checks worker identity and saturation in O(log W) without
-- repeatedly traversing callee parameter lists.
workerArities :: Map XName A.WorkerFunction -> IntMap Int
workerArities locals =
  let addArity m name f =
        let a = L.length (A.parameters f)
            next = seq a (IM.insert (IR.xNameId name) a m)
         in seq next next
   in M.foldlWithKeyStrict addArity IM.empty locals

-- Pure sound return-value flow (single-pass O(N) time, O(1) C stack).
-- Tracks local variables whose value can flow unchanged to the function's
-- return value (`needed`), descending into a `CLet` RHS or `CCase` scrutinee
-- only when one of its binders can be returned unchanged. Every worklist
-- tail is forced to WHNF before pushing so deep binderless `seq` chains
-- never build lazy tail thunks. Excludes `Parts` workers (`excludedWorkers`)
-- on both source and target sides.
tailEdges :: IntSet -> IntMap Int -> Int -> IR.CoreExpr -> [Int]
tailEdges excludedWorkers arities selfId root =
  let blocked n = IM.member (IR.xNameId n) arities
      deleteIds = L.foldlStrict (\s i -> let next = IS.delete i s in seq next next)
      pushFieldIds =
        L.foldlStrict
          ( \ids mf -> case mf of
              Nothing -> ids
              Just f -> let next = IR.xNameId f : ids in seq next next
          )
          []
      pushParamIds =
        L.foldlStrict
          (\ids (_, p) -> let next = IR.xNameId p : ids in seq next next)
          []
      collectDef acc (IR.CoreAlt pat _) = case pat of
        XDefaultPattern (Just ab) ->
          if blocked ab
            then acc
            else let next = IR.xNameId ab : acc in seq next next
        _ -> acc
      pushAlt acc (IR.CoreAlt pat body) =
        let next = case pat of
              XConstructorPattern _ fields ->
                let fids = pushFieldIds fields
                 in if L.null fids
                      then EvalFlow body : acc
                      else seq fids (EvalFlow body : ExitAlt fids : acc)
              XDefaultPattern Nothing ->
                EvalFlow body : acc
              XDefaultPattern (Just ab) ->
                if blocked ab
                  then EvalFlow body : ExitAlt [IR.xNameId ab] : acc
                  else EvalFlow body : acc
         in seq acc (seq next next)
      pushJoins acc (_, params, rhs) =
        let pids = pushParamIds params
            next =
              if L.null pids
                then EvalFlow rhs : acc
                else seq pids (EvalFlow rhs : ExitAlt pids : acc)
         in seq acc (seq next next)
      recordTarget edges target arity =
        let tid = IR.xNameId target
         in case IM.lookup tid arities of
              Just expected ->
                let allowed = L.not (IS.member tid excludedWorkers)
                    saturated = tid /= selfId && arity == expected
                 in if allowed && saturated
                      then let next = IS.insert tid edges in seq next next
                      else edges
              Nothing -> edges
      go edges needed steps = case steps of
        [] -> IS.toList edges
        step : rest -> case step of
          ExitLet nid rhs ->
            let hit = IS.member nid needed
                nextNeeded = IS.delete nid needed
             in seq
                  nextNeeded
                  ( if hit
                      then go edges nextNeeded (EvalFlow rhs : rest)
                      else go edges nextNeeded rest
                  )
          ExitAlt ids ->
            let nextNeeded = deleteIds needed ids
             in seq nextNeeded (go edges nextNeeded rest)
          ExitCase mb defBinders scrut ->
            let hitMb = case mb of
                  Nothing -> False
                  Just mid -> IS.member mid needed
                hitDef = L.any (\d -> IS.member d needed) defBinders
                afterMb = case mb of
                  Nothing -> needed
                  Just mid -> IS.delete mid needed
                nextNeeded = deleteIds afterMb defBinders
             in seq
                  nextNeeded
                  ( if hitMb || hitDef
                      then go edges nextNeeded (EvalFlow scrut : rest)
                      else go edges nextNeeded rest
                  )
          EvalFlow term -> case term of
            IR.CVar x ->
              if blocked x
                then
                  let nextEdges = recordTarget edges x 0
                   in seq nextEdges (go nextEdges needed rest)
                else
                  let nextNeeded = IS.insert (IR.xNameId x) needed
                   in seq nextNeeded (go edges nextNeeded rest)
            IR.CLet n _ rhs body ->
              if blocked n
                then go edges needed (EvalFlow body : rest)
                else go edges needed (EvalFlow body : ExitLet (IR.xNameId n) rhs : rest)
            IR.CLetRec _ body ->
              go edges needed (EvalFlow body : rest)
            IR.CJoin _ _ params rhs body ->
              let pids = pushParamIds params
                  withRhs =
                    if L.null pids
                      then EvalFlow rhs : rest
                      else seq pids (EvalFlow rhs : ExitAlt pids : rest)
               in seq withRhs (go edges needed (EvalFlow body : withRhs))
            IR.CJoinRec _ defs body -> case defs of
              [] -> go edges needed (EvalFlow body : rest)
              _ ->
                let withDefs = L.foldlStrict pushJoins rest defs
                 in seq withDefs (go edges needed (EvalFlow body : withDefs))
            IR.CCase scrut b _ alts ->
              let (mb, blockedB) = case b of
                    Nothing -> (Nothing, [])
                    Just sb ->
                      if blocked sb
                        then (Nothing, [IR.xNameId sb])
                        else (Just (IR.xNameId sb), [])
                  defBinders = L.foldlStrict collectDef [] alts
                  base0 = case (mb, defBinders) of
                    (Nothing, []) -> rest
                    _ -> ExitCase mb defBinders scrut : rest
                  base =
                    seq
                      base0
                      ( case blockedB of
                          [] -> base0
                          _ -> ExitAlt blockedB : base0
                      )
                  nextSteps = seq base (L.foldlStrict pushAlt base alts)
               in seq base (seq nextSteps (go edges needed nextSteps))
            _ -> case IR.applications term of
              (IR.CPrim PIfThenElse, [_, yes, no]) ->
                go edges needed (EvalFlow yes : EvalFlow no : rest)
              (IR.CPrim PSeq, [_, next]) ->
                go edges needed (EvalFlow next : rest)
              (IR.CVar target, args) ->
                let nextEdges = recordTarget edges target (L.length args)
                 in seq nextEdges (go nextEdges needed rest)
              _ -> go edges needed rest
   in go IS.empty IS.empty [EvalFlow root]

-- Equalize physical argument counts within each strongly connected component
-- of ordinary private workers so mutual tail calls never demote when a callee
-- needs more stack parameter slots than its caller. `excludedWorkers` (e.g.
-- private `Parts` workers) are excluded on both source and target sides.
tailPadding :: IntSet -> Map XName A.WorkerFunction -> IntMap Int
tailPadding excludedWorkers locals =
  let arities = workerArities locals
      addWidth m name f =
        let key = IR.xNameId name
         in if IS.member key excludedWorkers
              then m
              else
                let w = L.length (A.captures f) + IM.findWithDefault 0 key arities
                    next = seq w (IM.insert key w m)
                 in seq next next
      widths = M.foldlWithKeyStrict addWidth IM.empty locals
      addEdges m name f =
        let key = IR.xNameId name
         in if IS.member key excludedWorkers
              then m
              else
                let targets = tailEdges excludedWorkers arities key (A.functionBody f)
                 in if L.null targets
                      then m
                      else
                        let next = seq targets (IM.insert key targets m)
                         in seq next next
      edges = M.foldlWithKeyStrict addEdges IM.empty locals
      addRev m from to =
        let prev = IM.findWithDefault [] to m
            xs = from : prev
            next = seq prev (seq xs (IM.insert to xs m))
         in seq next next
      transpose =
        L.foldlStrict
          (\m (from, targets) -> L.foldlStrict (\acc to -> addRev acc from to) m targets)
          IM.empty
          (IM.toList edges)
      components = Codegen.workerComponents edges transpose
      componentRows = IM.toList components
      addMax acc (key, rep) =
        let w = IM.findWithDefault 0 key widths
            best = case IM.lookup rep acc of
              Nothing -> w
              Just old -> L.max old w
            next = seq best (IM.insert rep best acc)
         in seq next next
      maxWidths = L.foldlStrict addMax IM.empty componentRows
      addPad acc (key, rep) =
        let w = IM.findWithDefault 0 key widths
            target = IM.findWithDefault w rep maxWidths
         in if target > w
              then
                let delta = target - w
                    next = seq delta (IM.insert key delta acc)
                 in seq next next
              else acc
   in if IM.null edges then IM.empty else L.foldlStrict addPad IM.empty componentRows

-- Captures come first in the private ABI, but strictness follows the
-- observable force prefix, including interleaved parameters and captures.
order :: A.WorkerFunction -> [Int]
order worker = case A.entryOrder worker of
  [] -> []
  demands ->
    let names = L.append (A.captures worker) (A.parameters worker)
        -- Most demand lists have one or two entries. Look up short
        -- prefixes directly, bounding repeated scans on wide workers.
        find target index remaining = case remaining of
          [] -> Nothing
          name : rest ->
            if IR.xNameId name == target
              then Just index
              else find target (index + 1) rest
        resolve = case demands of
          _ : _ : _ : _ : _ ->
            let slots = IM.fromList (L.zip (L.map IR.xNameId names) (L.range 0 (L.length names - 1)))
             in \name -> IM.lookup (IR.xNameId name) slots
          _ -> \name -> find (IR.xNameId name) 0 names
     in case L.mapM resolve demands of
          Nothing -> []
          Just indices -> indices

-- Public workers have only boxed arguments and a boxed result. Re-enter
-- through the private schedule even when a caller has already evaluated
-- the exported prefix: an installed caller can supply an indirection.
exportWrapper :: String -> Int -> XName -> A.WorkerFunction -> Either String LowFunction
exportWrapper prefix slot name worker =
  let arity = L.length (A.parameters worker)
      invoke args = do
        let enter values index = case IM.lookup index values of
              Nothing -> B.failure "invalid native worker demand prefix"
              Just argument -> do
                value <- B.call LGc (LSymbol "mlf_force") [(LGc, argument)]
                B.result (IM.insert index value values)
            ids = L.range 0 (arity - 1)
        prepared <- L.foldM enter (IM.fromList (L.zip ids args)) (order worker)
        B.close (LTail (LSymbol (symbol name)) (L.map (\i -> (LGc, IM.get i prepared)) ids))
   in L.mapEither L.fst (B.function (Entry.workerSymbol prefix slot) True (L.replicate arity LGc) [LGc] invoke ())

-- The direct contract describes external forcing, computed with the
-- worker/wrapper analysis shared by both backends. Split units never
-- infer extra field facts from a closed program. Only a surviving
-- positive-arity worker without captures can be published.
exports ::
  String ->
  [(Int, XName)] ->
  Map XName A.WorkerFunction ->
  (A.WorkerFunction -> [XName]) ->
  Either String ([Codegen.DirectWorkerExport], [LowFunction])
exports prefix slots workers entryPrefix =
  let visit (metadata, functions) (slot, name) =
        case M.lookup IR.compareXName name workers of
          Nothing -> Right (metadata, functions)
          Just f ->
            let arity = L.length (A.parameters f)
             in if arity <= 0 || L.not (L.null (A.captures f))
                  then Right (metadata, functions)
                  else do
                    wrapper <- exportWrapper prefix slot name f
                    let strict = WW.directExportIndices f (entryPrefix f)
                    Right (Codegen.DirectWorkerExport slot arity strict : metadata, wrapper : functions)
   in if eqString prefix "" || L.null slots
        then Right ([], [])
        else do
          (metadata, functions) <- L.foldEither visit ([], []) slots
          Right (L.reverse metadata, L.reverse functions)

-- A binding on the outer let spine is allocated once per unit, before
-- control reaches the user program. No binder below a lambda, join or
-- branch can be put here. Only values passed to a worker need a slot.
-- This avoids keeping all short-lived entry temporaries live forever.
sharedRoots :: IR.CoreExpr -> Map XName A.WorkerFunction -> IntMap Int
sharedRoots term workers =
  let spine found expr = case expr of
        IR.CLet name _ _ body -> spine (IS.insert (IR.xNameId name) found) body
        IR.CLetRec defs body -> spine (L.foldlStrict (\set (n, _, _) -> IS.insert (IR.xNameId n) set) found defs) body
        _ -> found
      add set f = L.foldlStrict (\acc n -> IS.insert (IR.xNameId n) acc) set (A.captures f)
      captured = L.foldlStrict add IS.empty (M.elems workers)
      shared = IS.intersection (spine IS.empty term) captured
   in IM.fromList (L.zip (IS.toList shared) (L.range 0 (IS.size shared - 1)))

-- The original export plan is computed before this private transformation.
-- Crossing a non-WHNF global ends a worker's externally forced prefix.
-- Its own body will force that binding in the original evaluation order.
localWorker :: IntMap Int -> A.WorkerFunction -> A.WorkerFunction
localWorker roots f =
  let local name = L.not (IM.member (IR.xNameId name) roots)
      inputs = L.filter local (A.captures f)
      (prefix, rest) = L.span local (A.entryOrder f)
      entry = A.EntryDemand prefix (L.null rest && A.demandComplete (A.entrySummary f))
   in A.WorkerFunction (A.parameters f) (A.functionBody f) inputs (S.fromList IR.compareXName prefix) entry

plan :: PreparedNativeUnit -> Either String WorkerPlan
plan (PreparedNativeUnit (NativeBody term tags _ families facts bindings@(NativeBindings imports factories direct _)) entry) = do
  Entry.validateFallbacks entry bindings
  let base = IS.union (IM.keysSet imports) (IS.union (IM.keysSet factories) (IM.keysSet direct))
      strings = Codegen.topLevelStaticStrings base term
      whnf = IM.keysSet strings
      excluded = IS.union base whnf
      directDemands = IM.map (\dw -> (ABI.directWorkerArity dw, ABI.directWorkerStrictOrder dw)) direct
      slots = case entry of
        LibraryEntry _ _ _ _ _ candidates -> candidates
        _ -> []
      exportIds = IS.fromList (L.map (\(_, name) -> IR.xNameId name) slots)
      kernelIds kernels = IS.fromList (L.map IR.xNameId (S.toList kernels))
      protected = IS.union excluded (IS.union (kernelIds (K.kernelsExcluding base (A.collect term))) exportIds)
  core <- Core.optimizeProgramCore False protected term
  let workers = A.analyzeWithDirect excluded whnf families directDemands core
      -- Private layout selection and tail-SCC demotion preserve wsDemand.
      -- Analyze the prefix only for actual exports, with the original
      -- captures, static facts and direct-call contracts still in scope.
      entryPrefix =
        D.exportWorkerPrefix whnf tags families directDemands (WW.cgfConstructorFacts facts) (WW.cgfStrictWrappers facts) workers
  (metadata, functions) <- case entry of
    LibraryEntry prefix _ _ _ _ _ -> exports prefix slots workers entryPrefix
    _ -> Right ([], [])
  let roots = sharedRoots core workers
      locals = if IM.size roots == 0 then workers else M.map (localWorker roots) workers
  Right (WorkerPlan core locals excluded strings roots metadata functions)
