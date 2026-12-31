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
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.Demand as D
import qualified Bootstrap.LLVM.ScalarHint as SH
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.Native.Builder as B
import qualified Bootstrap.Native.Entry as Entry
import Bootstrap.Native.LowIR
import Bootstrap.Native.Prepare
import qualified Bootstrap.Primitive as Prim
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

partsSymbol :: XName -> String
partsSymbol name = "mlf.parts." ++ showInt (IR.xNameId name)

wwSymbol :: XName -> String
wwSymbol name = symbol name ++ ".ww"

wwTailSymbol :: XName -> String
wwTailSymbol name = symbol name ++ ".ww.tail"

-- Finalized single-source-of-truth private calling convention for one worker.
-- Drives declarations, streaming definitions, direct calls, tail calls,
-- unboxed case/let-case consumers, and boxed adapters.
data PrivateParam
  = PBoxedLazy !Int XName
  | PBoxedStrict !Int XName
  | PUnboxedDouble !Int XName
  | PUnboxedProd !Int XName String !Int [(Int, D.FieldDemand, LowType)]
  | PAbsent !Int XName

data ReturnConv
  = RetBoxed
  | RetDouble
  | RetProd String !Int !Int
  | RetSum [(String, Int, Int)]

data PrivateEntry
  = PrivateEntry
      String
      Bool
      Bool
      [Int]
      [PrivateParam]
      [D.EvalStep]
      [LowType]
      !Int
      !Int
      ReturnConv
      [LowType]
      IntSet

peSymbol :: PrivateEntry -> String
peSymbol (PrivateEntry s _ _ _ _ _ _ _ _ _ _ _) = s

peNeedsAdapter :: PrivateEntry -> Bool
peNeedsAdapter (PrivateEntry _ a _ _ _ _ _ _ _ _ _ _) = a

pePlainBoxed :: PrivateEntry -> Bool
pePlainBoxed (PrivateEntry _ _ pb _ _ _ _ _ _ _ _ _) = pb

peStrictCaptures :: PrivateEntry -> [Int]
peStrictCaptures (PrivateEntry _ _ _ sc _ _ _ _ _ _ _ _) = sc

peParams :: PrivateEntry -> [PrivateParam]
peParams (PrivateEntry _ _ _ _ ps _ _ _ _ _ _ _) = ps

peEvalOrder :: PrivateEntry -> [D.EvalStep]
peEvalOrder (PrivateEntry _ _ _ _ _ eo _ _ _ _ _ _) = eo

peArgTypes :: PrivateEntry -> [LowType]
peArgTypes (PrivateEntry _ _ _ _ _ _ at _ _ _ _ _) = at

pePadGP :: PrivateEntry -> Int
pePadGP (PrivateEntry _ _ _ _ _ _ _ pg _ _ _ _) = pg

pePadFP :: PrivateEntry -> Int
pePadFP (PrivateEntry _ _ _ _ _ _ _ _ pf _ _ _) = pf

peReturn :: PrivateEntry -> ReturnConv
peReturn (PrivateEntry _ _ _ _ _ _ _ _ _ rc _ _) = rc

peRetTypes :: PrivateEntry -> [LowType]
peRetTypes (PrivateEntry _ _ _ _ _ _ _ _ _ _ rt _) = rt

peStrictIds :: PrivateEntry -> IntSet
peStrictIds (PrivateEntry _ _ _ _ _ _ _ _ _ _ _ ss) = ss

data PrivatePlan
  = PrivatePlan
      (IntMap PrivateEntry)
      (Map String [Bool])

data PrivatePlanWithHints
  = PrivatePlanWithHints
      (IntMap PrivateEntry)
      (Map String [Bool])
      (IntMap SH.ScalarHint)
      (IntMap IR.RuntimeRep)

ppEntries :: PrivatePlan -> IntMap PrivateEntry
ppEntries (PrivatePlan entries _) = entries

ppReadFacts :: PrivatePlan -> Map String [Bool]
ppReadFacts (PrivatePlan _ facts) = facts

emptyPrivatePlan :: PrivatePlan
emptyPrivatePlan = PrivatePlan IM.empty M.empty

sameReturnConv :: ReturnConv -> ReturnConv -> Bool
sameReturnConv left right = case (left, right) of
  (RetBoxed, RetBoxed) -> True
  (RetDouble, RetDouble) -> True
  (RetProd c1 t1 a1, RetProd c2 t2 a2) -> t1 == t2 && a1 == a2 && eqString c1 c2
  (RetSum r1, RetSum r2) ->
    L.eqList (\(c1, t1, a1) (c2, t2, a2) -> t1 == t2 && a1 == a2 && eqString c1 c2) r1 r2
  _ -> False

returnTypesOf :: ReturnConv -> [LowType]
returnTypesOf rc = case rc of
  RetBoxed -> [LGc]
  RetDouble -> [LF64]
  RetProd _ _ arity -> L.replicate arity LGc
  RetSum _ -> [LI64, LGc]

isParamUnboxed :: PrivateParam -> Bool
isParamUnboxed pp = case pp of
  PBoxedLazy _ _ -> False
  PBoxedStrict _ _ -> False
  PUnboxedDouble _ _ -> True
  PUnboxedProd _ _ _ _ _ -> True
  PAbsent _ _ -> True

paramLowTypes :: PrivateParam -> [LowType]
paramLowTypes pp = case pp of
  PBoxedLazy _ _ -> [LGc]
  PBoxedStrict _ _ -> [LGc]
  PUnboxedDouble _ _ -> [LF64]
  PUnboxedProd _ _ _ _ fields -> L.map (\(_, _, ty) -> ty) fields
  PAbsent _ _ -> []

-- Read-site canonical WHNF bits combine declared strict bits with
-- closed-world Native-verified canonical field proofs (never semantic-only
-- inferEvaluated or CprWhnf). Write sites must continue reading declared
-- WW.cgfConstructorFacts directly so no extra evaluation is ever inserted.
canonicalReadBits :: CF.ConstructorFieldFacts -> Map String [Bool] -> String -> [Bool]
canonicalReadBits declared inferred cname =
  let decl = CF.constructorStrictBits declared cname
   in case M.lookup compareString cname inferred of
        Nothing -> decl
        Just inf ->
          if L.null decl
            then inf
            else L.zipWith (\a b -> a || b) decl inf

data TailForward
  = ForwardTo IR.CoreExpr
  | NoForward !Int

-- True iff evaluating `root` in Return position performs no work other than
-- forcing and returning one of the pure aliases in `startAliases` unchanged
-- (optionally skipping binderless `seq` on variables already known-WHNF in the
-- enclosing Scope and not shadowed). Uses an explicit worklist so arbitrarily
-- deep chains never grow the C stack.
returnsUnchangedWith :: (XName -> Bool) -> (Int -> Bool) -> IntSet -> IR.CoreExpr -> Bool
returnsUnchangedWith blocked isKnown startAliases root =
  let addOpt mb s = case mb of
        Nothing -> s
        Just b -> IS.insert (IR.xNameId b) s
      go todo = case todo of
        [] -> True
        (aliases, shadowed, expr) : rest -> case expr of
          IR.CVar ref ->
            if IS.member (IR.xNameId ref) aliases
              then go rest
              else False
          IR.CLet n _ rhs body ->
            if blocked n
              then False
              else
                let nid = IR.xNameId n
                    nextAliases = IS.insert nid aliases
                    nextShadowed = IS.insert nid shadowed
                 in seq nextAliases (seq nextShadowed (go ((aliases, shadowed, rhs) : (nextAliases, nextShadowed, body) : rest)))
          IR.CCase scrut binder _ [IR.CoreAlt (XDefaultPattern altBinder) body] ->
            let okBinder = case binder of
                  Nothing -> True
                  Just b -> L.not (blocked b)
                okAlt = case altBinder of
                  Nothing -> True
                  Just b -> L.not (blocked b)
             in if okBinder && okAlt
                  then case (binder, altBinder, scrut) of
                    (Nothing, Nothing, IR.CVar sv) ->
                      let sid = IR.xNameId sv
                       in if IS.member sid aliases || (L.not (IS.member sid shadowed) && isKnown sid)
                            then go ((aliases, shadowed, body) : rest)
                            else False
                    _ ->
                      let withBoth = addOpt altBinder (addOpt binder aliases)
                          nextShadowed = addOpt altBinder (addOpt binder shadowed)
                       in seq withBoth (seq nextShadowed (go ((aliases, shadowed, scrut) : (withBoth, nextShadowed, body) : rest)))
                  else False
          _ -> case IR.applications expr of
            (IR.CPrim PSeq, [first, next]) -> case first of
              IR.CVar sv ->
                let sid = IR.xNameId sv
                 in if IS.member sid aliases || (L.not (IS.member sid shadowed) && isKnown sid)
                      then go ((aliases, shadowed, next) : rest)
                      else False
              _ -> go ((aliases, shadowed, first) : (aliases, shadowed, next) : rest)
            _ -> False
   in go [(startAliases, IS.empty, root)]

returnsUnchanged :: (XName -> Bool) -> IntSet -> IR.CoreExpr -> Bool
returnsUnchanged blocked = returnsUnchangedWith blocked (\_ -> False)

-- Walk the direct CLet spine of a let body. On failure return the exact
-- number of consecutive spine CLets whose RHS already proved unchanged under
-- a superset of their own singleton alias set; by monotonicity those inner
-- lets cannot forward either, guaranteeing O(n) total work on consecutive
-- failing CLet alias chains.
checkReturnSpineWith :: (XName -> Bool) -> (Int -> Bool) -> IntSet -> IR.CoreExpr -> Either Int ()
checkReturnSpineWith blocked isKnown startAliases root =
  let go spine aliases shadowed expr = case expr of
        IR.CLet n _ rhs body ->
          if blocked n
            then Left spine
            else
              let nid = IR.xNameId n
                  isUnshadowedKnown = \x -> L.not (IS.member x shadowed) && isKnown x
               in if returnsUnchangedWith blocked isUnshadowedKnown aliases rhs
                    then
                      let nextAliases = IS.insert nid aliases
                          nextShadowed = IS.insert nid shadowed
                          spine1 = spine + 1
                       in seq nextAliases (seq nextShadowed (seq spine1 (go spine1 nextAliases nextShadowed body)))
                    else Left spine
        _ ->
          let isUnshadowedKnown = \x -> L.not (IS.member x shadowed) && isKnown x
           in if returnsUnchangedWith blocked isUnshadowedKnown aliases expr
                then Right ()
                else Left spine
   in go 0 startAliases IS.empty root

-- Strict return-forwarding used by Lower.hs in Return/ReturnDouble/ReturnParts
-- position (never drops any demand or reorders evaluation; may elide pure
-- binderless `seq` on unshadowed variables already known-WHNF in Scope).
tailReturnForwardStepWith :: (XName -> Bool) -> (Int -> Bool) -> IR.CoreExpr -> TailForward
tailReturnForwardStepWith blocked isKnown term = case term of
  IR.CLet n _ rhs body ->
    if blocked n
      then NoForward 0
      else case checkReturnSpineWith blocked isKnown (IS.singleton (IR.xNameId n)) body of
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
        innerKnown x = L.not (IS.member x bound) && isKnown x
     in if okBinder && okAlt && L.not (IS.null bound) && returnsUnchangedWith blocked innerKnown bound body
          then ForwardTo scrut
          else NoForward 0
  _ -> NoForward 0

tailReturnForwardStep :: (XName -> Bool) -> IR.CoreExpr -> TailForward
tailReturnForwardStep blocked = tailReturnForwardStepWith blocked (\_ -> False)

tailReturnForwardWith :: (XName -> Bool) -> (Int -> Bool) -> IR.CoreExpr -> Maybe IR.CoreExpr
tailReturnForwardWith blocked isKnown term = case tailReturnForwardStepWith blocked isKnown term of
  ForwardTo inner -> Just inner
  NoForward _ -> Nothing

tailReturnForward :: (XName -> Bool) -> IR.CoreExpr -> Maybe IR.CoreExpr
tailReturnForward blocked = tailReturnForwardWith blocked (\_ -> False)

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

-- Thin projection over the single production PrivateEntry planner for
-- boxed raw-Core tail-padding unit tests (zero duplicated SCC/padding logic).
tailPadding :: IntSet -> Map XName A.WorkerFunction -> IntMap Int
tailPadding excludedWorkers locals =
  let graph = buildTailGraph excludedWorkers locals
      entries = finalizePrivateEntriesWith graph M.empty excludedWorkers excludedWorkers locals (IR.CInt 0) WW.emptyPlan
   in L.foldlStrict
        (\acc (nid, entry) -> let p = pePadGP entry in if p > 0 then seq p (IM.insert nid p acc) else acc)
        IM.empty
        (IM.toList entries)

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

-- Public workers have only boxed arguments and a boxed result. Cross-crate
-- callers (LLVM invokeDirectWorker and Native scheduleArgs) already evaluate
-- every index in DirectWorkerExport.strict to canonical WHNF under the exact
-- digest/arity/strict_order link check in NativeCrate.hs:2137-2146 (matching
-- LLVM/Codegen.hs:681-768). Only leftover indices in `order worker \ strict`
-- need forcing here, preserving their exact relative order in `order worker`.
exportWrapperWith :: String -> Int -> XName -> A.WorkerFunction -> [Int] -> Either String LowFunction
exportWrapperWith prefix slot name worker remaining =
  let arity = L.length (A.parameters worker)
      invoke args = do
        let enter values index = case IM.lookup index values of
              Nothing -> B.failure "invalid native worker demand prefix"
              Just argument -> do
                value <- B.call LGc (LSymbol "mlf_force") [(LGc, argument)]
                B.result (IM.insert index value values)
            ids = L.range 0 (arity - 1)
        prepared <- L.foldM enter (IM.fromList (L.zip ids args)) remaining
        B.close (LTail (LSymbol (symbol name)) (L.map (\i -> (LGc, IM.get i prepared)) ids))
   in L.mapEither L.fst (B.function (Entry.workerSymbol prefix slot) True (L.replicate arity LGc) [LGc] invoke ())

exportWrapper :: String -> Int -> XName -> A.WorkerFunction -> Either String LowFunction
exportWrapper prefix slot name worker = exportWrapperWith prefix slot name worker (order worker)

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
                    let strict = WW.directExportIndices f (entryPrefix f)
                        strictSet = IS.fromList strict
                        remaining = L.filter (\i -> L.not (IS.member i strictSet)) (order f)
                    wrapper <- exportWrapperWith prefix slot name f remaining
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
  let spine found expr =
        seq
          found
          ( case expr of
              IR.CLet name _ _ body ->
                let next = IS.insert (IR.xNameId name) found
                 in seq next (spine next body)
              IR.CLetRec defs body ->
                let next = L.foldlStrict (\set (n, _, _) -> IS.insert (IR.xNameId n) set) found defs
                 in seq next (spine next body)
              _ -> found
          )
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
      -- Native has no LLVM @mlf.numeric.* emitter, so kernel recognizer locks
      -- only block Core.optimizeProgramCore from contifying local loops.
      protected = IS.union excluded exportIds
  core <- Core.optimizeProgramCore False protected term
  let workers = A.analyzeWithDirectFacts (WW.cgfConstructorFacts facts) excluded whnf families directDemands core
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

-- Constructors allocated directly by the C runtime (runtime/mlf_runtime_core.c
-- and runtime/mlf_runtime_sys.c) can store deferred/thunk or indirect fields
-- invisible to CoreExpr: SOURCE_CONS = 3 (":"), tuple2 = 4 ("(,)"), and
-- SOURCE_STACK_FRAME = 7 ("MLFStackFrame"). Exclude them from BOTH canonical
-- and evaluated closed-world field inference even under FusedEntry.
isRuntimeConstructed :: Map String (Int, Int) -> CF.ConstructorFieldFacts -> String -> Bool
isRuntimeConstructed tags declared cname =
  eqString cname ":"
    || eqString cname "(,)"
    || eqString cname "MLFStackFrame"
    || CF.isNewtypeCtor declared cname
    || case M.lookup compareString cname tags of
      Nothing -> True
      Just (tag, arity) -> tag <= 0 || arity <= 0 || tag == 3 || tag == 4 || tag == 7

data FieldWork
  = FWVisit !IntSet !IntSet IR.CoreExpr
  | FWSusp !IntSet !IntSet IR.CoreExpr

-- Linear O(N), O(1)-C-stack field strictness inference aligned strictly with
-- Native/Lower.hs's exact write path:
-- - evaluated == False: proves canonical WHNF pointers stored by Native/Lower
--   (never confuses semantic WHNF / INDIRECT aliases with canonical pointers).
-- - evaluated == True: proves semantic WHNF for WW representation analysis only.
-- Both modes require all declared-strict subfields of a saturated bare CCon to
-- be ready per Lower.hs:readyFields, because delay suspends unready strict CCon
-- arguments as thunks. Uses bounded-depth, O(1)-time/stack directlyDemandsFirst
-- for CLet (never calling unbounded IR.applications or A.letBodyDemandsWith)
-- and prebuilt `arities`.
inferNativeFields ::
  Bool ->
  Map String (Int, Int) ->
  CF.ConstructorFieldFacts ->
  IntMap (String, [Bool]) ->
  IntSet ->
  IntMap Int ->
  IntMap (String, Int) ->
  IntMap Int ->
  Map XName A.WorkerFunction ->
  IR.CoreExpr ->
  Map String [Bool]
inferNativeFields evaluated tags declared wrappers staticWhnf roots factories arities fs rootTerm =
  let arityOf c = case M.lookup compareString c tags of
        Just (_, a) -> a
        Nothing -> 0 - 1
      falseFlags n = if n <= 0 then [] else L.replicate n False
      isFactoryExpr rhs =
        if IM.size factories == 0
          then False
          else case IR.applications rhs of
            (IR.CVar n, args) -> case IM.lookup (IR.xNameId n) factories of
              Just (_, a) -> L.length args == a
              Nothing -> False
            _ -> False
      -- Matches Lower.hs:readyFields exactly so delay never suspends.
      readyFieldAtom locals known expr = case expr of
        IR.CVar n ->
          let nid = IR.xNameId n
           in (IS.member nid locals && IS.member nid known) || IS.member nid staticWhnf
        IR.CInt _ -> True
        IR.CDouble _ -> True
        IR.CBool _ -> True
        IR.CString _ -> True
        IR.CLam _ _ _ -> True
        _ -> False
      allDeclaredStrictReady locals known c args =
        let check bits xs = case (bits, xs) of
              ([], _) -> True
              (b : bs, a : as) -> (L.not b || readyFieldAtom locals known a) && check bs as
              _ -> False
         in check (CF.constructorStrictBits declared c) args
      isCanonicalAtom locals known expr = case expr of
        IR.CVar n ->
          let nid = IR.xNameId n
           in IS.member nid known || M.member IR.compareXName n fs || IS.member nid staticWhnf
        IR.CInt _ -> True
        IR.CDouble _ -> True
        IR.CBool _ -> True
        IR.CString _ -> True
        IR.CPrim _ -> True
        IR.CCon _ -> True
        IR.CLam _ _ _ -> True
        _ -> case IR.applications expr of
          (IR.CCon c, args) ->
            L.length args == arityOf c && allDeclaredStrictReady locals known c args
          _ -> False
      isDirectDemandable rhs = case rhs of
        IR.CVar _ -> False
        IR.CInt _ -> False
        IR.CBool _ -> False
        IR.CDouble _ -> False
        IR.CString _ -> False
        IR.CCon _ -> False
        IR.CPrim _ -> False
        IR.CLam _ _ _ -> False
        _ -> True
      -- Bounded-depth, O(1)-time, O(1)-C-stack local check that evaluating
      -- `expr` unconditionally forces `targetId` as its very first demand.
      -- Every traversal step (including CApp spine peeling) consumes `budget`,
      -- so even wide curried applications terminate in O(budget) time and
      -- constant control stack without calling IR.applications or A.letBodyDemandsWith.
      directlyDemandsFirst targetId budget expr =
        let peelPrim rem count args cur =
              seq
                rem
                ( seq
                    count
                    ( case cur of
                        IR.CApp fn arg ->
                          if rem <= 0
                            then Nothing
                            else peelPrim (rem - 1) (count + 1) (arg : args) fn
                        IR.CPrim p -> Just (rem, p, count, args)
                        _ -> Nothing
                    )
                )
         in seq
              budget
              ( if budget <= 0
                  then False
                  else case expr of
                    IR.CVar v -> IR.xNameId v == targetId
                    IR.CLet n _ _ inner ->
                      if IR.xNameId n == targetId
                        then False
                        else directlyDemandsFirst targetId (budget - 1) inner
                    IR.CCase scrut _ _ _ ->
                      directlyDemandsFirst targetId (budget - 1) scrut
                    IR.CApp _ _ -> case peelPrim budget 0 [] expr of
                      Just (rem, PSeq, 2, first : _) ->
                        directlyDemandsFirst targetId rem first
                      Just (rem, PIfThenElse, 3, cond : _) ->
                        directlyDemandsFirst targetId rem cond
                      Just (rem, p, count, a : _) ->
                        count
                          == Prim.primitiveArity p
                          && Prim.primitiveStrict p
                          && directlyDemandsFirst targetId rem a
                      _ -> False
                    _ -> False
              )
      afterForce locals known expr = case expr of
        IR.CVar n ->
          let nid = IR.xNameId n
           in if evaluated || IS.member nid locals
                then IS.insert nid known
                else known
        _ -> known
      forceBoolList xs = case xs of
        [] -> ()
        b : bs -> seq b (forceBoolList bs)
      meetRowsStrict xs ys =
        let go acc as bs = case (as, bs) of
              (a : ar, b : br) ->
                let h = a && b
                    next = h : acc
                 in seq h (seq next (go next ar br))
              _ -> L.reverse acc
         in go [] xs ys
      recordRow acc c flags =
        if isRuntimeConstructed tags declared c
          then acc
          else
            let merged = case M.lookup compareString c acc of
                  Nothing -> seq (forceBoolList flags) flags
                  Just old -> meetRowsStrict old flags
                next = seq (forceBoolList merged) (M.insert compareString c merged acc)
             in seq next next
      escapeCtor acc c =
        let a = arityOf c
         in if a > 0 then recordRow acc c (falseFlags a) else acc
      pushStrict f base xs =
        seq base (L.foldlStrict (\w x -> let w' = f x w in seq w' w') base (L.reverse xs))
      pushSuspList locals known args rest =
        pushStrict (\a w -> FWSusp locals known a : w) rest args
      workerStrictSet f = IS.fromList (L.map IR.xNameId (S.toList (A.strict f)))
      workerLocalSet f =
        L.foldlStrict
          (\s n -> IS.insert (IR.xNameId n) s)
          (L.foldlStrict (\s n -> IS.insert (IR.xNameId n) s) IS.empty (A.captures f))
          (A.parameters f)
      initialWork =
        let pushWorker f w =
              let locs = workerLocalSet f
                  known = workerStrictSet f
               in seq locs (seq known (FWVisit locs known (A.functionBody f) : w))
            workerWork = pushStrict pushWorker [] (M.elems fs)
         in seq workerWork (FWVisit IS.empty IS.empty rootTerm : workerWork)
      deleteMany s ids = L.foldlStrict (\acc i -> IS.delete i acc) s ids
      insertMany s ids = L.foldlStrict (\acc i -> IS.insert i acc) s ids
      go acc work =
        seq
          acc
          ( case work of
              [] -> acc
              FWSusp locals known expr : rest ->
                let nextKnown = if isCanonicalAtom locals known expr then known else IS.empty
                 in go acc (FWVisit locals nextKnown expr : rest)
              FWVisit locals known expr : rest ->
                seq
                  locals
                  ( seq
                      known
                      ( case expr of
                          IR.CLam p _ body ->
                            let nextLocals = IS.insert (IR.xNameId p) locals
                             in seq nextLocals (go acc (FWVisit nextLocals IS.empty body : rest))
                          IR.CLet n _ rhs body ->
                            let nid = IR.xNameId n
                             in if M.member IR.compareXName n fs
                                  then go acc (FWVisit locals known body : rest)
                                  else
                                    let isRoot = IM.member nid roots
                                        nextLocals =
                                          if isRoot
                                            then locals
                                            else IS.insert nid locals
                                        (strictEval, rhsKnown) = case rhs of
                                          IR.CVar src ->
                                            let srcId = IR.xNameId src
                                                srcReady =
                                                  IS.member srcId known
                                                    || M.member IR.compareXName src fs
                                                    || IS.member srcId staticWhnf
                                             in (False, L.not isRoot && srcReady)
                                          _ ->
                                            if L.not (isDirectDemandable rhs)
                                              then (False, L.not isRoot)
                                              else
                                                if isRoot || isFactoryExpr rhs
                                                  then (False, L.not isRoot && isFactoryExpr rhs)
                                                  else
                                                    if directlyDemandsFirst nid 16 body
                                                      then (True, True)
                                                      else (False, False)
                                        nextKnown =
                                          if rhsKnown
                                            then IS.insert nid known
                                            else IS.delete nid known
                                        rhsWork =
                                          if strictEval
                                            then FWVisit locals known rhs
                                            else FWSusp locals known rhs
                                     in seq
                                          nextLocals
                                          ( seq
                                              nextKnown
                                              (go acc (rhsWork : FWVisit nextLocals nextKnown body : rest))
                                          )
                          IR.CLetRec defs body ->
                            let ids = L.map (\(n, _, _) -> IR.xNameId n) defs
                                nextKnown = deleteMany known ids
                                -- Recursive holes are excluded from canonical locals.
                                -- Non-worker recursive RHSs lower via `callbackWith Return []`
                                -- (Lower.hs:245-258), so their entry scope starts with empty
                                -- `known`, while outer `body` keeps `nextKnown` (R3 P1-1).
                                nextLocals = deleteMany locals ids
                                pushDef (n, _, rhs) w =
                                  if M.member IR.compareXName n fs then w else FWSusp nextLocals IS.empty rhs : w
                                nextWork = pushStrict pushDef (FWVisit nextLocals nextKnown body : rest) defs
                             in seq
                                  nextLocals
                                  ( seq
                                      nextKnown
                                      (seq nextWork (go acc nextWork))
                                  )
                          IR.CJoin _ j params rhs body ->
                            let pids = L.map (\(_, p) -> IR.xNameId p) params
                                rhsLocals = insertMany locals pids
                                rhsKnown = deleteMany known pids
                                bodyLocals = IS.delete (IR.xNameId j) locals
                                bodyKnown = IS.delete (IR.xNameId j) known
                             in seq
                                  rhsLocals
                                  ( seq
                                      bodyLocals
                                      (go acc (FWVisit rhsLocals rhsKnown rhs : FWVisit bodyLocals bodyKnown body : rest))
                                  )
                          IR.CJoinRec _ defs body ->
                            let jids = L.map (\(j, _, _) -> IR.xNameId j) defs
                                bodyLocals = deleteMany locals jids
                                bodyKnown = deleteMany known jids
                                pushDef (_, params, rhs) w =
                                  let pids = L.map (\(_, p) -> IR.xNameId p) params
                                      rhsLocals = insertMany bodyLocals pids
                                      rhsKnown = deleteMany bodyKnown pids
                                   in seq rhsLocals (FWVisit rhsLocals rhsKnown rhs : w)
                                nextWork = pushStrict pushDef (FWVisit bodyLocals bodyKnown body : rest) defs
                             in seq
                                  bodyLocals
                                  (seq nextWork (go acc nextWork))
                          IR.CJump _ args ->
                            let argWork = pushSuspList locals known args rest
                             in seq argWork (go acc argWork)
                          IR.CCase scrut mb _ alts -> case IR.isSeqCore expr of
                            Just (first, second) ->
                              let nextKnown = afterForce locals known first
                               in seq
                                    nextKnown
                                    (go acc (FWVisit locals known first : FWVisit locals nextKnown second : rest))
                            Nothing ->
                              let altLocals = case mb of
                                    Nothing -> locals
                                    Just n -> IS.insert (IR.xNameId n) locals
                                  altKnownBase = afterForce locals known scrut
                                  altKnown = case mb of
                                    Nothing -> altKnownBase
                                    Just n -> IS.insert (IR.xNameId n) altKnownBase
                                  markDeclaredStrict bits fs0 base = case (bits, fs0) of
                                    (b : bs, mf : mfs) ->
                                      let next = case mf of
                                            Just fn -> if b then IS.insert (IR.xNameId fn) base else base
                                            Nothing -> base
                                       in seq next (markDeclaredStrict bs mfs next)
                                    _ -> base
                                  pushAlt (IR.CoreAlt pat body) w = case pat of
                                    XDefaultPattern Nothing -> FWVisit altLocals altKnown body : w
                                    XDefaultPattern (Just n) ->
                                      let nid = IR.xNameId n
                                          nl = IS.insert nid altLocals
                                          nk = IS.insert nid altKnown
                                       in seq nl (seq nk (FWVisit nl nk body : w))
                                    XConstructorPattern c fields ->
                                      let pids = L.map IR.xNameId (IR.patternNames pat)
                                          nl = insertMany altLocals pids
                                          nk0 = deleteMany altKnown pids
                                          nk = markDeclaredStrict (CF.constructorStrictBits declared c) fields nk0
                                       in seq nl (seq nk (FWVisit nl nk body : w))
                                  armWork = pushStrict pushAlt rest alts
                               in seq
                                    altLocals
                                    ( seq
                                        altKnown
                                        (seq armWork (go acc (FWVisit locals known scrut : armWork)))
                                    )
                          IR.CCon c ->
                            let a = arityOf c
                             in if a == 0
                                  then go acc rest
                                  else go (escapeCtor acc c) rest
                          IR.CApp _ _ -> case IR.applications expr of
                            (IR.CCon c, args) ->
                              if L.length args == arityOf c
                                then
                                  let declBits = CF.constructorStrictBits declared c
                                      row =
                                        if L.null declBits
                                          then L.map (isCanonicalAtom locals known) args
                                          else L.zipWith (\d a -> d || isCanonicalAtom locals known a) declBits args
                                      nextAcc = recordRow acc c row
                                      pushArg (isDeclStrict, a) w =
                                        if isDeclStrict
                                          then FWVisit locals known a : w
                                          else FWSusp locals known a : w
                                      argWork =
                                        if L.null declBits
                                          then pushSuspList locals known args rest
                                          else pushStrict pushArg rest (L.zip declBits args)
                                   in seq argWork (go nextAcc argWork)
                                else
                                  let nextAcc = escapeCtor acc c
                                      argWork = pushSuspList locals known args rest
                                   in seq argWork (go nextAcc argWork)
                            (IR.CPrim PIfThenElse, [cond, yes, no]) ->
                              go acc (FWVisit locals known cond : FWVisit locals known yes : FWVisit locals known no : rest)
                            (IR.CPrim PSeq, [first, second]) ->
                              let nextKnown = afterForce locals known first
                               in seq
                                    nextKnown
                                    (go acc (FWVisit locals known first : FWVisit locals nextKnown second : rest))
                            (IR.CPrim p, args) ->
                              if L.length args == Prim.primitiveArity p
                                then
                                  let pushPrim a w =
                                        if Prim.primitiveStrict p
                                          then FWVisit locals known a : w
                                          else FWSusp locals known a : w
                                      argWork = pushStrict pushPrim rest args
                                   in seq argWork (go acc argWork)
                                else
                                  let argWork = pushSuspList locals known args rest
                                   in seq argWork (go acc argWork)
                            (IR.CVar n, args) -> case WW.matchStrictWrapperCore wrappers expr of
                              Just (WW.StrictCtorCall c bits cArgs) ->
                                if L.length cArgs == arityOf c && L.length bits == L.length cArgs
                                  then
                                    let row = L.zipWith (\b a -> b || isCanonicalAtom locals known a) bits cArgs
                                        nextAcc = recordRow acc c row
                                        pushW (b, a) w =
                                          if b
                                            then FWVisit locals known a : w
                                            else FWSusp locals known a : w
                                        argWork = pushStrict pushW rest (L.zip bits cArgs)
                                     in seq argWork (go nextAcc argWork)
                                  else
                                    let argWork = pushSuspList locals known args rest
                                     in seq argWork (go (escapeCtor acc c) argWork)
                              Nothing -> case M.lookup IR.compareXName n fs of
                                Just callee ->
                                  if L.length args == IM.findWithDefault (0 - 1) (IR.xNameId n) arities
                                    then
                                      let strictSet = A.strict callee
                                          pushCall (p, a) w =
                                            if S.member IR.compareXName p strictSet
                                              then FWVisit locals known a : w
                                              else FWSusp locals known a : w
                                          argWork = pushStrict pushCall rest (L.zip (A.parameters callee) args)
                                       in seq argWork (go acc argWork)
                                    else
                                      let argWork = pushSuspList locals known args rest
                                       in seq argWork (go acc argWork)
                                Nothing ->
                                  let argWork = pushSuspList locals known args rest
                                   in seq argWork (go acc argWork)
                            (fn, args) ->
                              let argWork = pushSuspList locals known args rest
                               in seq argWork (go acc (FWSusp locals known fn : argWork))
                          _ -> go acc rest
                      )
                  )
          )
      raw = go M.empty initialWork
   in M.filterWithKey (\_ flags -> L.any (\b -> b) flags) raw

-- Unbounded strict O(1)-stack dead-binder check sharing D.occursFreeId with
-- LLVM.Demand.findDominatingProdCase so unpacked-product lowering and planning
-- can never diverge on large case bodies (P1-2).
altBodiesFreeOfUnbounded :: XName -> [IR.CoreAlt] -> Bool
altBodiesFreeOfUnbounded target alts =
  let tid = IR.xNameId target
      patShadows pat = case pat of
        XDefaultPattern Nothing -> False
        XDefaultPattern (Just n) -> IR.xNameId n == tid
        XConstructorPattern _ fields ->
          L.any (\mf -> case mf of Just n -> IR.xNameId n == tid; Nothing -> False) fields
      checkAlt (IR.CoreAlt pat body) =
        patShadows pat || L.not (D.occursFreeId tid body)
   in L.all checkAlt alts

-- Check whether a binder `target` does NOT occur free in any case alternative
-- (bounded O(1)-stack check respecting pattern binder shadowing).
altBodiesFreeOf :: Int -> XName -> [IR.CoreAlt] -> Bool
altBodiesFreeOf budget target alts =
  let tid = IR.xNameId target
      patShadows pat = case pat of
        XDefaultPattern Nothing -> False
        XDefaultPattern (Just n) -> IR.xNameId n == tid
        XConstructorPattern _ fields ->
          L.any (\mf -> case mf of Just n -> IR.xNameId n == tid; Nothing -> False) fields
      checkAlt (IR.CoreAlt pat body) =
        if patShadows pat
          then True
          else case Codegen.occursFreeInCoreBounded budget target body of
            Just False -> True
            _ -> False
   in L.all checkAlt alts

-- Exact consumer matching for CPR returns (RetProd / RetSum).
-- Allows exhaustive cases, non-exhaustive cases (missing arms trap via
-- mlf_match_failure), and binderless defaults (or dead default binders),
-- while rejecting any escaping whole-value binder.
matchesReturnConv :: ReturnConv -> Maybe XName -> [IR.CoreAlt] -> Bool
matchesReturnConv retConv binder alts =
  let binderDead = case binder of
        Nothing -> True
        Just b -> altBodiesFreeOf 2048 b alts
      deadDefault mb body = case mb of
        Nothing -> True
        Just b -> case Codegen.occursFreeInCoreBounded 2048 b body of
          Just False -> True
          _ -> False
   in if L.null alts || L.not binderDead
        then False
        else case retConv of
          RetProd expected _ arity ->
            let check seenCtor seenDef remaining = case remaining of
                  [] -> True
                  IR.CoreAlt pat body : rest -> case pat of
                    XConstructorPattern c fields ->
                      if L.not seenCtor && eqString c expected && L.length fields == arity
                        then check True seenDef rest
                        else False
                    XDefaultPattern mb ->
                      if L.not seenDef && deadDefault mb body
                        then check seenCtor True rest
                        else False
             in check False False alts
          RetSum rows ->
            let lookupRow c =
                  let find xs = case xs of
                        [] -> Nothing
                        (rc, _, ra) : more -> if eqString rc c then Just ra else find more
                   in find rows
                check seenCtors seenDef remaining = case remaining of
                  [] -> True
                  IR.CoreAlt pat body : rest -> case pat of
                    XConstructorPattern c fields ->
                      case lookupRow c of
                        Just arity ->
                          if L.not (S.member compareString c seenCtors) && L.length fields == arity
                            then check (S.insert compareString c seenCtors) seenDef rest
                            else False
                        Nothing -> False
                    XDefaultPattern mb ->
                      if L.not seenDef && deadDefault mb body
                        then check seenCtors True rest
                        else False
             in check S.empty False alts
          _ -> False

-- Match a fusible `let r = call ... in case r of ...` (or `let r = call ... in seq r (case r of ...)`).
-- Requires immediate evaluation at the exact same point, non-escaping `r`,
-- and exact consumer match against `retConv`.
data LetCprMatch = LetCprMatch XName [IR.CoreExpr] (Maybe XName) [IR.CoreAlt]

matchLetCprConsumer ::
  (XName -> Bool) ->
  (XName -> Maybe Int) ->
  (Int -> Maybe ReturnConv) ->
  XName ->
  IR.CoreExpr ->
  IR.CoreExpr ->
  Maybe LetCprMatch
matchLetCprConsumer blocked lookupArity lookupRet r rhs body =
  if blocked r
    then Nothing
    else case IR.applications rhs of
      (IR.CVar callee, args@(_ : _)) ->
        let cid = IR.xNameId callee
         in case lookupRet cid of
              Just retConv -> case lookupArity callee of
                Just arity ->
                  if L.length args /= arity
                    then Nothing
                    else
                      let rid = IR.xNameId r
                          extractCase expr = case expr of
                            IR.CCase (IR.CVar use) binder _ alts ->
                              if IR.xNameId use == rid
                                then Just (binder, alts)
                                else Nothing
                            _ -> Nothing
                          matchedCase = case IR.isSeqCore body of
                            Just (IR.CVar seqUse, inner) ->
                              if IR.xNameId seqUse == rid then extractCase inner else Nothing
                            _ -> extractCase body
                       in case matchedCase of
                            Just (binder, alts) ->
                              let rNotEscaping =
                                    ( case binder of
                                        Just b -> IR.xNameId b == rid
                                        Nothing -> False
                                    )
                                      || altBodiesFreeOf 2048 r alts
                               in if rNotEscaping && matchesReturnConv retConv binder alts
                                    then Just (LetCprMatch callee args binder alts)
                                    else Nothing
                            Nothing -> Nothing
                Nothing -> Nothing
              Nothing -> Nothing
      _ -> Nothing

-- Collect all worker IDs that have at least one unboxed CPR consumer
-- (direct CCase or fusible let-case) anywhere in the unit, then propagate
-- forward along tailEdges so every worker reachable by tail-call from a
-- demanded CPR worker also retains its unboxed return convention.
collectCprDemanded ::
  IntSet ->
  IntMap Int ->
  IntMap ReturnConv ->
  IntMap [Int] ->
  Map XName A.WorkerFunction ->
  IR.CoreExpr ->
  IntSet
collectCprDemanded blockedIds arities candidateRets edges fs rootTerm =
  let blocked n = IS.member (IR.xNameId n) blockedIds || IM.member (IR.xNameId n) arities
      lookupArity callee = IM.lookup (IR.xNameId callee) arities
      lookupRet cid = IM.lookup cid candidateRets
      pushStrict f base xs =
        seq base (L.foldlStrict (\w x -> let w' = f x w in seq w' w') base (L.reverse xs))
      pushExprs xs rest = pushStrict (:) rest xs
      scan acc work =
        seq
          acc
          ( case work of
              [] -> acc
              expr : rest -> case expr of
                IR.CLet r _ rhs body ->
                  let nextAcc = case matchLetCprConsumer blocked lookupArity lookupRet r rhs body of
                        Just (LetCprMatch callee _ _ _) -> IS.insert (IR.xNameId callee) acc
                        Nothing -> acc
                   in scan nextAcc (rhs : body : rest)
                IR.CLetRec defs body ->
                  let nextWork = pushStrict (\(_, _, rhs) w -> rhs : w) (body : rest) defs
                   in seq nextWork (scan acc nextWork)
                IR.CLam _ _ body -> scan acc (body : rest)
                IR.CJoin _ _ _ rhs body -> scan acc (rhs : body : rest)
                IR.CJoinRec _ defs body ->
                  let nextWork = pushStrict (\(_, _, rhs) w -> rhs : w) (body : rest) defs
                   in seq nextWork (scan acc nextWork)
                IR.CJump _ args ->
                  let nextWork = pushExprs args rest
                   in seq nextWork (scan acc nextWork)
                IR.CCase scrut binder _ alts ->
                  let nextAcc = case IR.applications scrut of
                        (IR.CVar callee, args@(_ : _)) ->
                          let cid = IR.xNameId callee
                           in case (IM.lookup cid arities, IM.lookup cid candidateRets) of
                                (Just arity, Just retConv) ->
                                  if L.length args == arity && matchesReturnConv retConv binder alts
                                    then IS.insert cid acc
                                    else acc
                                _ -> acc
                        _ -> acc
                      armWork = pushStrict (\(IR.CoreAlt _ b) w -> b : w) rest alts
                   in seq armWork (scan nextAcc (scrut : armWork))
                IR.CApp f a -> scan acc (f : a : rest)
                _ -> scan acc rest
          )
      seeds =
        scan
          IS.empty
          (rootTerm : L.map A.functionBody (M.elems fs))
      propagate seen todo =
        seq
          seen
          ( case todo of
              [] -> seen
              u : rest ->
                let pushTarget (s, q) v =
                      if IS.member v s || L.not (IM.member v candidateRets)
                        then (s, q)
                        else
                          let s' = IS.insert v s
                              q' = v : q
                           in seq s' (seq q' (s', q'))
                    (nextSeen, nextTodo) = L.foldlStrict pushTarget (seen, rest) (IM.findWithDefault [] u edges)
                 in seq nextSeen (seq nextTodo (propagate nextSeen nextTodo))
          )
   in propagate seeds (IS.toList seeds)

-- Convert WW.ReturnLowering into Native B1 ReturnConv.
-- B1 policy (P1-4): production dual-return whitelist is [LGc, LGc] / [LI64, LGc]
-- plus single-return [LF64] / [LGc]. Two-field products keep [LGc, LGc] (all
-- RetProd fields stay LGc in B1; ReturnDouble remains single-return [LF64]).
lowerReturnConv :: Map String (Int, Int) -> WW.ReturnLowering -> ReturnConv
lowerReturnConv tags ret = case ret of
  WW.ReturnBoxed -> RetBoxed
  WW.ReturnDouble -> RetDouble
  WW.ReturnProd2 ctor fields ->
    let width = L.length fields
     in case M.lookup compareString ctor tags of
          Just (tag, arity) ->
            if arity == width && (width == 1 || width == 2) && tag >= 0
              then RetProd ctor tag width
              else RetBoxed
          Nothing -> RetBoxed
  WW.ReturnSum1 alts -> case alts of
    [(c1, (t1, a1)), (c2, (t2, a2))] ->
      if t1 /= t2 && a1 <= 1 && a2 <= 1 && a1 + a2 > 0
        then
          let ordered =
                if compareString c1 c2 <= 0
                  then [(c1, t1, a1), (c2, t2, a2)]
                  else [(c2, t2, a2), (c1, t1, a1)]
           in RetSum ordered
        else RetBoxed
    _ -> RetBoxed

lowerPrivateParam :: Map String (Int, Int) -> WW.ParamLowering -> PrivateParam
lowerPrivateParam tags pl = case pl of
  WW.ParamBoxedLazy idx p -> PBoxedLazy idx p
  WW.ParamBoxedStrict idx p -> PBoxedStrict idx p
  WW.ParamUnboxedDouble idx p -> PUnboxedDouble idx p
  WW.ParamAbsent idx p -> PAbsent idx p
  WW.ParamUnboxedProd idx p ctor fields ->
    case M.lookup compareString ctor tags of
      Just (_, arity) ->
        let toTy r = case r of
              IR.RepDouble -> LF64
              _ -> LGc
            live =
              L.mapMaybe
                ( \(fIdx, fDem, fRep) -> case fDem of
                    D.FAbs -> Nothing
                    _ -> Just (fIdx, fDem, toTy fRep)
                )
                fields
         in PUnboxedProd idx p ctor arity live
      Nothing -> PBoxedStrict idx p

-- Finalize ONE unified private table from a WW.WorkerWrapperPlan:
--   1. Build all saturated tail edges + SCCs (without excluding CPR workers).
--   2. Filter CPR returns to consumer-demanded workers (propagated along tail edges).
--   3. Unify ReturnConv per multi-node SCC (mixed-return SCC -> RetBoxed;
--      mixed-param SCC is retained and padded across all 4 ABIs!).
--   4. Equalize physical (GP, FP) parameter counts per multi-node SCC whenever
--      max_i (g_i + f_i) > 4; preserve exact mlf.parts.* and .tail symbols.
-- Precompute the full local tail-edge graph and multi-node SCCs once per unit
-- so 2-pass WW planning never recomputes workerComponents twice.
data TailGraph = TailGraph (IntMap Int) (IntMap [Int]) (IntMap [Int])

data GFCount = GFCount !Int !Int

data SCCMax = SCCMax !Int !Int !Int

buildTailGraph :: IntSet -> Map XName A.WorkerFunction -> TailGraph
buildTailGraph excludedWorkers locals =
  let arities = workerArities locals
      addEdges m name f =
        let key = IR.xNameId name
         in if IS.member key excludedWorkers
              then m
              else
                let targets = tailEdges excludedWorkers arities key (A.functionBody f)
                 in if L.null targets
                      then m
                      else let next = seq targets (IM.insert key targets m) in seq next next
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
      sccMembers =
        L.foldlStrict
          ( \acc (nid, rep) ->
              let prev = IM.findWithDefault [] rep acc
                  xs = nid : prev
                  next = seq prev (seq xs (IM.insert rep xs acc))
               in seq next next
          )
          IM.empty
          (IM.toList components)
   in TailGraph arities edges sccMembers

finalizePrivateEntries ::
  Map String (Int, Int) ->
  IntSet ->
  IntSet ->
  Map XName A.WorkerFunction ->
  IR.CoreExpr ->
  WW.WorkerWrapperPlan ->
  IntMap PrivateEntry
finalizePrivateEntries tags blockedIds lockedIds locals rootTerm wwPlan =
  finalizePrivateEntriesWith (buildTailGraph IS.empty locals) tags blockedIds lockedIds locals rootTerm wwPlan

finalizePrivateEntriesWith ::
  TailGraph ->
  Map String (Int, Int) ->
  IntSet ->
  IntSet ->
  Map XName A.WorkerFunction ->
  IR.CoreExpr ->
  WW.WorkerWrapperPlan ->
  IntMap PrivateEntry
finalizePrivateEntriesWith (TailGraph arities edges sccMembers) tags blockedIds lockedIds locals rootTerm wwPlan =
  let -- Step 2: candidate ReturnConv & PrivateParam per worker.
      rawSpecFor name = WW.lookupWorkerSpec wwPlan name
      rawCandidateRet name =
        if IS.member (IR.xNameId name) lockedIds
          then RetBoxed
          else case rawSpecFor name of
            Just spec -> lowerReturnConv tags (WW.wsReturn spec)
            Nothing -> RetBoxed
      rawCprMap =
        M.foldlWithKeyStrict
          ( \acc name _ ->
              case rawCandidateRet name of
                rc@(RetProd _ _ _) -> IM.insert (IR.xNameId name) rc acc
                rc@(RetSum _) -> IM.insert (IR.xNameId name) rc acc
                _ -> acc
          )
          IM.empty
          locals
      demandedCpr = collectCprDemanded blockedIds arities rawCprMap edges locals rootTerm
      initialRetFor name =
        let nid = IR.xNameId name
         in case rawCandidateRet name of
              RetDouble -> RetDouble
              rc@(RetProd _ _ _) -> if IS.member nid demandedCpr then rc else RetBoxed
              rc@(RetSum _) -> if IS.member nid demandedCpr then rc else RetBoxed
              RetBoxed -> RetBoxed
      initialRets =
        M.foldlWithKeyStrict
          (\acc name _ -> let r = initialRetFor name in seq r (IM.insert (IR.xNameId name) r acc))
          IM.empty
          locals
      -- Step 3: unify ReturnConv per multi-node SCC (mixed-return SCC demotes to RetBoxed).
      demotedReturnSccs =
        L.foldlStrict
          ( \bad (_, members) -> case members of
              first : rest ->
                let firstRet = IM.findWithDefault RetBoxed first initialRets
                    allSame = L.all (\m -> sameReturnConv firstRet (IM.findWithDefault RetBoxed m initialRets)) rest
                 in if allSame
                      then bad
                      else L.foldlStrict (\s m -> IS.insert m s) bad members
              [] -> bad
          )
          IS.empty
          (IM.toList sccMembers)
      finalRet nid =
        if IS.member nid demotedReturnSccs
          then RetBoxed
          else IM.findWithDefault RetBoxed nid initialRets
      -- Lower parameters and evalOrder per worker.
      -- For boxed fallback workers, ONLY A.entryOrder is guaranteed forced on entry
      -- (never A.strict, which can extend past a shared-root or un-ordered barrier).
      boxedParamsFor f =
        let entrySet = S.fromList IR.compareXName (A.entryOrder f)
            params = A.parameters f
            mk (idx, p) =
              if S.member IR.compareXName p entrySet
                then PBoxedStrict idx p
                else PBoxedLazy idx p
         in L.map mk (L.zip (L.range 0 (L.length params - 1)) params)
      boxedEvalOrder f =
        let caps = A.captures f
            params = A.parameters f
            capIdx = IM.fromList (L.zip (L.map IR.xNameId caps) (L.range 0 (L.length caps - 1)))
            paramIdx = IM.fromList (L.zip (L.map IR.xNameId params) (L.range 0 (L.length params - 1)))
            toStep name =
              let nid = IR.xNameId name
               in case IM.lookup nid paramIdx of
                    Just i -> Just (D.ForceParam i)
                    Nothing -> case IM.lookup nid capIdx of
                      Just ci -> Just (D.ForceCapture ci)
                      Nothing -> Nothing
         in L.mapMaybe toStep (A.entryOrder f)
      buildParams name f =
        let nid = IR.xNameId name
         in if IS.member nid lockedIds
              then (boxedParamsFor f, boxedEvalOrder f)
              else case rawSpecFor name of
                Just spec ->
                  (L.map (lowerPrivateParam tags) (WW.wsParams spec), WW.wsEvalOrder spec)
                Nothing -> (boxedParamsFor f, boxedEvalOrder f)
      -- Step 4: compute physical (g_i, f_i) counts and 4-ABI SCC padding.
      countGF tys =
        L.foldlStrict
          ( \(GFCount g fp) ty ->
              if sameType ty LF64
                then let fp1 = fp + 1 in seq fp1 (GFCount g fp1)
                else let g1 = g + 1 in seq g1 (GFCount g1 fp)
          )
          (GFCount 0 0)
          tys
      paramInfoMap =
        M.foldlWithKeyStrict
          ( \acc name f ->
              let nid = IR.xNameId name
                  (ps, eo) = buildParams name f
                  capCount = L.length (A.captures f)
                  flatTypes = L.concatMap paramLowTypes ps
                  GFCount pg pf = countGF flatTypes
                  gTotal = capCount + pg
                  entry = (ps, eo, flatTypes, gTotal, pf)
               in seq gTotal (seq pf (IM.insert nid entry acc))
          )
          IM.empty
          locals
      -- For each multi-node SCC: if max_i (g_i + f_i) <= 4, no padding needed on any ABI.
      -- Otherwise pad every member to (maxG, maxF).
      sccPads =
        L.foldlStrict
          ( \acc (_, members) ->
              let stats (SCCMax maxSum maxG maxF) nid = case IM.lookup nid paramInfoMap of
                    Just (_, _, _, g, fp) ->
                      let s1 = L.max maxSum (g + fp)
                          g1 = L.max maxG g
                          f1 = L.max maxF fp
                       in seq s1 (seq g1 (seq f1 (SCCMax s1 g1 f1)))
                    Nothing -> SCCMax maxSum maxG maxF
                  SCCMax maxSum maxG maxF = L.foldlStrict stats (SCCMax 0 0 0) members
               in if maxSum <= 4
                    then acc
                    else
                      L.foldlStrict
                        ( \m nid -> case IM.lookup nid paramInfoMap of
                            Just (_, _, _, g, fp) ->
                              let dg = maxG - g
                                  df = maxF - fp
                               in if dg > 0 || df > 0
                                    then seq dg (seq df (IM.insert nid (dg, df) m))
                                    else m
                            Nothing -> m
                        )
                        acc
                        members
          )
          IM.empty
          (IM.toList sccMembers)
      makeEntry acc name f =
        let nid = IR.xNameId name
            (ps, eo, flatTypes, _, _) =
              IM.findWithDefault (boxedParamsFor f, boxedEvalOrder f, L.replicate (L.length (A.parameters f)) LGc, L.length (A.captures f) + L.length (A.parameters f), 0) nid paramInfoMap
            (padGP, padFP) = IM.findWithDefault (0, 0) nid sccPads
            retConv = finalRet nid
            hasUnbox = L.any isParamUnboxed ps
            hasPad = padGP > 0 || padFP > 0
            capTypes = L.replicate (L.length (A.captures f)) LGc
            padTypes = L.append (L.replicate padGP LGc) (L.replicate padFP LF64)
            argTypes = L.concat [capTypes, flatTypes, padTypes]
            retTypes = returnTypesOf retConv
            strictCaps =
              L.mapMaybe
                ( \step -> case step of
                    D.ForceCapture ci -> Just ci
                    _ -> Nothing
                )
                eo
            caps = A.captures f
            capByIdx = IM.fromList (L.zip (L.range 0 (L.length caps - 1)) caps)
            paramStrictIds =
              L.foldlStrict
                ( \s pp -> case pp of
                    PBoxedStrict _ p -> IS.insert (IR.xNameId p) s
                    PUnboxedDouble _ p -> IS.insert (IR.xNameId p) s
                    PUnboxedProd _ p _ _ _ -> IS.insert (IR.xNameId p) s
                    _ -> s
                )
                IS.empty
                ps
            strictIds =
              L.foldlStrict
                ( \s ci -> case IM.lookup ci capByIdx of
                    Just cName -> IS.insert (IR.xNameId cName) s
                    Nothing -> s
                )
                paramStrictIds
                strictCaps
            orderIds = IS.fromList (L.map IR.xNameId (A.entryOrder f))
            extraStrict = L.not (IS.isSubsetOf strictIds orderIds)
            (privSym, needsAdapt) = case retConv of
              RetBoxed ->
                if hasUnbox || extraStrict
                  then (if hasPad then wwTailSymbol name else wwSymbol name, True)
                  else
                    if hasPad
                      then (tailSymbol name, True)
                      else (symbol name, False)
              _ -> (partsSymbol name, True)
            plainBoxed =
              L.not needsAdapt
                && IS.size strictIds
                == IS.size orderIds
                && IS.isSubsetOf orderIds strictIds
            entry = PrivateEntry privSym needsAdapt plainBoxed strictCaps ps eo argTypes padGP padFP retConv retTypes strictIds
         in seq entry (IM.insert nid entry acc)
   in M.foldlWithKeyStrict makeEntry IM.empty locals

-- Tighten A.strict and A.entryOrder on locals to the exact strictness
-- guaranteed by a finalized PrivateEntry table before closed-world field
-- inference (aligned with Codegen.hs:430-467 and P1-2).
tightenLocals :: IntSet -> IntMap PrivateEntry -> Map XName A.WorkerFunction -> Map XName A.WorkerFunction
tightenLocals lockedIds entries locals =
  let tighten name f =
        let nid = IR.xNameId name
            bodyHasJoin = IR.hasJoin (A.functionBody f)
            safeStrict = case IM.lookup nid entries of
              Just entry ->
                if IS.member nid lockedIds
                  then
                    if bodyHasJoin
                      then S.intersection IR.compareXName (A.strict f) (S.fromList IR.compareXName (A.entryOrder f))
                      else A.strict f
                  else
                    let gIds = peStrictIds entry
                     in S.filter (\x -> IS.member (IR.xNameId x) gIds) (A.strict f)
              Nothing ->
                if bodyHasJoin then S.empty else A.strict f
            safeOrder = L.takeWhile (\x -> S.member IR.compareXName x safeStrict) (A.entryOrder f)
            safeSummary = A.EntryDemand safeOrder (A.demandComplete (A.entrySummary f) && L.length safeOrder == L.length (A.entryOrder f))
         in A.WorkerFunction (A.parameters f) (A.functionBody f) (A.captures f) safeStrict safeSummary
   in M.mapWithKey tighten locals

strictnessMonotonic :: IntMap PrivateEntry -> IntMap PrivateEntry -> Bool
strictnessMonotonic prev next =
  L.all
    ( \(nid, oldEntry) -> case IM.lookup nid next of
        Nothing -> False
        Just newEntry -> IS.isSubsetOf (peStrictIds oldEntry) (peStrictIds newEntry)
    )
    (IM.toList prev)

-- Build the complete Native private worker & read-site canonical field plan.
-- Closed-world field inference runs ONLY for FusedEntry (never LibraryEntry or
-- RootEntry), excludes C-runtime constructors, and runs canonical read-field
-- inference on the FINALIZED tightened worker table so demotion can never leave
-- stale strictness facts.
planPrivate ::
  NativeEntry ->
  Map String (Int, Int) ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  WW.CodegenFacts ->
  IntSet ->
  IntSet ->
  IntMap Int ->
  IntMap (String, Int) ->
  Map XName A.WorkerFunction ->
  IR.CoreExpr ->
  PrivatePlan
planPrivate entry tags families directDemands facts whnf excluded roots factories locals core =
  case planPrivateWithHints entry tags families directDemands facts whnf excluded roots factories locals core of
    PrivatePlanWithHints entries canonicalRead _ _ -> PrivatePlan entries canonicalRead

planPrivateWithHints ::
  NativeEntry ->
  Map String (Int, Int) ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  WW.CodegenFacts ->
  IntSet ->
  IntSet ->
  IntMap Int ->
  IntMap (String, Int) ->
  Map XName A.WorkerFunction ->
  IR.CoreExpr ->
  PrivatePlanWithHints
planPrivateWithHints entry tags families directDemands facts whnf excluded roots factories locals core =
  let isClosed = case entry of
        FusedEntry _ -> True
        _ -> False
      declaredFacts = WW.cgfConstructorFacts facts
      strictWrappers = WW.cgfStrictWrappers facts
      rawHints = WW.cgfScalarHints facts
      exportIds = case entry of
        LibraryEntry _ _ _ _ _ slots -> IS.fromList (L.map (\(_, n) -> IR.xNameId n) slots)
        _ -> IS.empty
      -- Native has no LLVM @mlf.numeric.* emitter, so leave kernelIds empty
      -- and let WW/CPR and TailGraph plan all private local workers uniformly.
      kernelIds = IS.empty
      lockedIds = IS.union excluded (IM.keysSet strictWrappers)
      blockedIds = IS.union excluded (IM.keysSet roots)
      tailGraph@(TailGraph arities _ _) = buildTailGraph IS.empty locals
      scalars = WW.workerScalars facts tags families core
      -- Native private signatures, CPR and parameter plans can remove
      -- runtime checks. Only declared representations may seed that plan.
      -- Keep use-site hints for optimizations outside the calling convention.
      proven = SH.declaredHints (L.fst scalars)
      planWith eff = WW.planWithScalars proven eff tags families directDemands whnf excluded kernelIds exportIds locals core
      ww0 = planWith facts
      entries0 = finalizePrivateEntriesWith tailGraph tags blockedIds lockedIds locals core ww0
      tight0 = tightenLocals lockedIds entries0 locals
      hasNewStrictBits inferred =
        let strengthens (cname, bits) =
              let decl = CF.constructorStrictBits declaredFacts cname
                  check xs ys = case (xs, ys) of
                    (x : xr, y : yr) -> (x && L.not y) || check xr yr
                    (x : xr, []) -> x || check xr []
                    _ -> False
               in check bits decl
         in L.any strengthens (M.toList inferred)
      finalEntries =
        if L.not isClosed
          then entries0
          else
            let inferredEval =
                  inferNativeFields True tags declaredFacts strictWrappers whnf roots factories arities tight0 core
             in if L.not (hasNewStrictBits inferredEval)
                  then entries0
                  else
                    let effFacts = WW.CodegenFacts (CF.mergeFacts tags declaredFacts inferredEval) strictWrappers rawHints
                        ww1 = planWith effFacts
                        entries1 = finalizePrivateEntriesWith tailGraph tags blockedIds lockedIds locals core ww1
                     in if strictnessMonotonic entries0 entries1
                          then entries1
                          else entries0
      canonicalRead =
        if L.not isClosed
          then M.empty
          else
            let tightFinal = tightenLocals lockedIds finalEntries locals
             in inferNativeFields False tags declaredFacts strictWrappers whnf roots factories arities tightFinal core
   in case scalars of
        (declared, refined) -> PrivatePlanWithHints finalEntries canonicalRead refined declared
