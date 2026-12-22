-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.LLVM.Analysis where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Bootstrap.X.Syntax as X
import MLF.Primitive

-- Native worker information is computed by two monotone fixed points.
data WorkerFunction = WorkerFunction [XName] IR.CoreExpr [XName] (Set XName) EntryDemand

parameters :: WorkerFunction -> [XName]
parameters (WorkerFunction args body captured demanded entry) = args

functionBody :: WorkerFunction -> IR.CoreExpr
functionBody (WorkerFunction args body captured demanded entry) = body

captures :: WorkerFunction -> [XName]
captures (WorkerFunction args body captured demanded entry) = captured

strict :: WorkerFunction -> Set XName
strict (WorkerFunction args body captured demanded entry) = demanded

entrySummary :: WorkerFunction -> EntryDemand
entrySummary (WorkerFunction args body captured demanded entry) = entry

entryOrder :: WorkerFunction -> [XName]
entryOrder f = demandNames (entrySummary f)

-- The application collector already indexes free names in signed identity
-- order and keeps the first representative. Consumers here need a list,
-- so avoid building a Set just to traverse it again.
freeNames :: IR.CoreExpr -> [XName]
freeNames term = IM.elems (O.applicationFree IS.empty IM.empty term)

needed :: Map XName WorkerFunction -> IR.CoreExpr -> Set XName
needed = neededExcluding IS.empty

neededExcluding :: IntSet -> Map XName WorkerFunction -> IR.CoreExpr -> Set XName
neededExcluding excluded functions expression = neededNames excluded functions (freeNames expression)

neededFree functions names = neededFreeExcluding IS.empty functions names

neededFreeExcluding excluded functions names = neededNames excluded functions (S.toList names)

neededNames :: IntSet -> Map XName WorkerFunction -> [XName] -> Set XName
neededNames excluded functions names =
  let expand = if IS.null excluded then neededName functions else neededNameExcluding excluded functions
   in S.unions IR.compareXName (L.map expand names)

neededName :: Map XName WorkerFunction -> XName -> Set XName
neededName functions name =
  case M.lookup IR.compareXName name functions of
    Nothing -> S.singleton name
    Just f -> S.fromList IR.compareXName (captures f)

neededNameExcluding :: IntSet -> Map XName WorkerFunction -> XName -> Set XName
neededNameExcluding excluded functions name =
  if IS.member (IR.xNameId name) excluded
    then S.empty
    else neededName functions name

children :: IR.CoreExpr -> [IR.CoreExpr]
children expression = IR.subterms expression

collectBinding :: (XName, IR.CoreExpr) -> Map XName WorkerFunction -> Map XName WorkerFunction
collectBinding (name, rhs) fs =
  case IR.lambdas rhs of
    ([], _) -> fs
    (args, body) -> M.insert IR.compareXName name (WorkerFunction args body [] S.empty (EntryDemand [] False)) fs

-- Accumulate lambda bindings in reverse preorder, then insert them once.
-- This preserves the leftmost binder and spelling on duplicate identities,
-- including bindings in one recursive group. Traversing the tree with an
-- explicit stack avoids a partial worker map at every application node.
collect :: IR.CoreExpr -> Map XName WorkerFunction
collect expression =
  let remember stack name rhs = case rhs of
        IR.CLam _ _ _ -> (name, rhs) : stack
        _ -> stack
      visit stack pending = case pending of
        [] -> L.foldlStrict (\m pair -> collectBinding pair m) M.empty stack
        node : rest -> case node of
          IR.CLam _ _ body -> visit stack (body : rest)
          IR.CApp fn arg -> visit stack (fn : arg : rest)
          IR.CLet name _ rhs body ->
            let next = remember stack name rhs
             in seq next (visit next (rhs : body : rest))
          IR.CLetRec defs body ->
            let next = L.foldlStrict (\seen (name, _, rhs) -> remember seen name rhs) stack defs
             in seq next (visit next (L.foldr (\(_, _, rhs) todo -> rhs : todo) (body : rest) defs))
          _ -> visit stack (L.append (children node) rest)
   in visit [] [expression]

-- A callback may contain another callback as an argument. Analyze their
-- bodies inside out so outer lambdas can use the inner lexical free set.
-- Repeated binder identities in open input take the ordinary syntax path.
lambdaBodies pending reversed = case pending of
  [] -> reversed
  term : rest -> case term of
    IR.CLam binder _ body ->
      lambdaBodies (body : rest) ((binder, body) : reversed)
    _ -> lambdaBodies (L.append (children term) rest) reversed

lambdaFreeTable :: IR.CoreExpr -> Map XName (Maybe (Set XName))
lambdaFreeTable expression = L.foldlStrict addLambdaFree M.empty (lambdaBodies [expression] [])

addLambdaFree table (binder, body) = case M.lookup IR.compareXName binder table of
  Just _ -> M.insert IR.compareXName binder Nothing table
  Nothing ->
    let names = nestedFree table body
     in seq (S.size names) (M.insert IR.compareXName binder (Just names) table)

freeWith :: (IR.CoreExpr -> Set XName) -> IR.CoreExpr -> Set XName
freeWith descend expression = case expression of
  IR.CVar n -> S.singleton n
  IR.CLam p _ b ->
    S.delete IR.compareXName p (descend b)
  IR.CApp f a ->
    S.union IR.compareXName (descend f) (descend a)
  IR.CLet n _ a b ->
    S.union IR.compareXName (descend a) (S.delete IR.compareXName n (descend b))
  IR.CLetRec ds b ->
    S.difference
      IR.compareXName
      (S.unions IR.compareXName (descend b : L.map (\(_, _, rhs) -> descend rhs) ds))
      (S.fromList IR.compareXName (L.map (\(n, _, _) -> n) ds))
  IR.CJoin _ j ps rhs body ->
    S.union
      IR.compareXName
      ( S.difference
          IR.compareXName
          (descend rhs)
          (S.fromList IR.compareXName (L.map L.snd ps))
      )
      (S.delete IR.compareXName j (descend body))
  IR.CJoinRec _ ds body ->
    S.difference
      IR.compareXName
      ( S.unions
          IR.compareXName
          ( descend body
              : L.map
                ( \(_, ps, rhs) ->
                    S.difference
                      IR.compareXName
                      (descend rhs)
                      (S.fromList IR.compareXName (L.map L.snd ps))
                )
                ds
          )
      )
      (S.fromList IR.compareXName (L.map (\(j, _, _) -> j) ds))
  IR.CJump j args ->
    S.insert IR.compareXName j (S.unions IR.compareXName (L.map descend args))
  IR.CCase scrut mb _ branches ->
    let altBase = case mb of Nothing -> S.empty; Just n -> S.singleton n
        freeAlt (IR.CoreAlt pat body) =
          S.difference
            IR.compareXName
            (descend body)
            (S.union IR.compareXName altBase (S.fromList IR.compareXName (IR.patternNames pat)))
     in S.union
          IR.compareXName
          (descend scrut)
          (S.unions IR.compareXName (L.map freeAlt branches))
  _ -> S.empty

nestedFree table term = case term of
  IR.CLam binder _ body -> case M.lookup IR.compareXName binder table of
    Just (Just names) -> S.delete IR.compareXName binder names
    _ -> S.delete IR.compareXName binder (nestedFree table body)
  _ -> freeWith (nestedFree table) term

lambdaNeeded :: Map XName WorkerFunction -> Map XName (Maybe (Set XName)) -> XName -> IR.CoreExpr -> Set XName
lambdaNeeded functions table binder body =
  S.delete
    IR.compareXName
    binder
    ( case M.lookup IR.compareXName binder table of
        Just (Just names) -> neededFree functions names
        _ -> needed functions body
    )

lambdaNeededExcluding :: IntSet -> Map XName WorkerFunction -> Map XName (Maybe (Set XName)) -> XName -> IR.CoreExpr -> Set XName
lambdaNeededExcluding excluded functions table binder body =
  if IS.null excluded
    then lambdaNeeded functions table binder body
    else
      S.delete
        IR.compareXName
        binder
        ( case M.lookup IR.compareXName binder table of
            Just (Just names) -> neededFreeExcluding excluded functions names
            _ -> neededExcluding excluded functions body
        )

sameNames :: [XName] -> [XName] -> Bool
sameNames a b =
  case a of
    [] -> L.null b
    n : rest ->
      case b of
        [] -> False
        m : tail -> (IR.eqXName n m && sameNames rest tail)

sameFunction :: WorkerFunction -> WorkerFunction -> Bool
sameFunction (WorkerFunction args body captured demanded entry) (WorkerFunction args2 body2 captured2 demanded2 entry2) =
  ( sameNames args args2
      && ( sameNames captured captured2
             && ( sameNames (S.toList demanded) (S.toList demanded2)
                    && (sameDemand entry entry2 && X.equalErased body body2)
                )
         )
  )

sameFunctions :: [(XName, WorkerFunction)] -> [(XName, WorkerFunction)] -> Bool
sameFunctions a b =
  case a of
    [] -> L.null b
    (n, f) : rest ->
      case b of
        [] -> False
        (m, g) : tail -> (IR.eqXName n m && (sameFunction f g && sameFunctions rest tail))

-- Bodies and parameters stay fixed during capture propagation. Cache their
-- lexical free names once; each iteration only changes the capture lists.
captureFixed :: Map XName WorkerFunction -> Map XName WorkerFunction
captureFixed = captureFixedExcluding IS.empty

captureFixedExcluding :: IntSet -> Map XName WorkerFunction -> Map XName WorkerFunction
captureFixedExcluding excluded fs =
  -- Pre-seeded tables can lose captures. Use the general fixed point for
  -- those callers, and the monotone worklist for newly collected workers.
  if L.all (\f -> L.null (captures f)) (M.elems fs)
    then captureCollected excluded fs
    else
      captureIndexedExcluding
        excluded
        ( M.map
            (\f -> (freeNames (functionBody f), S.fromList IR.compareXName (parameters f)))
            fs
        )
        fs

-- Freshly collected workers start with no captures. Each local free name
-- seeds one set. A reference to another worker instead records a reverse
-- edge, including the parameters that stop propagation at this caller.
-- Send each newly discovered capture across each edge at most once.
captureCollected :: IntSet -> Map XName WorkerFunction -> Map XName WorkerFunction
captureCollected excluded fs =
  let ids = IS.fromDistinctAscList (L.map IR.xNameId (M.keys fs))
      seed (edges, known, pending) caller f =
        let key = IR.xNameId caller
            names = freeNames (functionBody f)
            params = S.fromList IR.compareXName (parameters f)
            visit (index, own) name =
              let ident = IR.xNameId name
               in if IS.member ident ids
                    then
                      if ident == key
                        then (index, own)
                        else
                          let next = IM.insertWith L.append ident [(key, params)] index
                           in seq next (next, own)
                    else
                      if IS.member ident excluded || S.member IR.compareXName name params
                        then (index, own)
                        else (index, name : own)
         in case L.foldlStrict visit (edges, []) names of
              (index, []) -> (index, known, pending)
              (index, own) ->
                let values = S.fromDistinctAscList (L.reverse own)
                    next = IM.insert key values known
                 in seq values (seq next (index, next, (key, values) : pending))
      propagate index known pending = case pending of
        [] -> known
        (key, values) : rest ->
          let delta = S.toList values
              update (current, stack) (caller, params) =
                let old = IM.findWithDefault S.empty caller current
                    wanted name = L.not (S.member IR.compareXName name params || S.member IR.compareXName name old)
                    new = S.fromDistinctAscList (L.filter wanted delta)
                 in if S.null new
                      then (current, stack)
                      else
                        let added = S.union IR.compareXName old new
                            next = IM.insert caller added current
                         in seq added (seq next (next, (caller, new) : stack))
           in case L.foldlStrict update (known, rest) (IM.findWithDefault [] key index) of
                (next, stack) -> propagate index next stack
      publish table name f = case IM.lookup (IR.xNameId name) table of
        Nothing -> f
        Just captured ->
          WorkerFunction
            (parameters f)
            (functionBody f)
            (S.toList captured)
            (strict f)
            (entrySummary f)
   in case M.foldlWithKeyStrict seed (IM.empty, IM.empty, []) fs of
        (index, known, pending) -> M.mapWithKey (publish (propagate index known pending)) fs

captureIndexed ::
  Map XName ([XName], Set XName) ->
  Map XName WorkerFunction ->
  Map XName WorkerFunction
captureIndexed = captureIndexedExcluding IS.empty

captureIndexedExcluding ::
  IntSet ->
  Map XName ([XName], Set XName) ->
  Map XName WorkerFunction ->
  Map XName WorkerFunction
captureIndexedExcluding excluded inputs fs =
  let callers = M.foldlWithKeyStrict addCaller M.empty inputs
      addCaller index caller (names, _) =
        L.foldlStrict
          ( \tree name ->
              if M.member IR.compareXName name fs
                then M.insertWith IR.compareXName L.append name [caller] tree
                else tree
          )
          index
          names
      -- Store only changed capture sets. Unchanged workers keep their initial
      -- captures; lexical names outside the worker table still capture themselves.
      neededSet previous name = case M.lookup IR.compareXName name previous of
        Just captured -> captured
        Nothing -> if IS.null excluded then neededName fs name else neededNameExcluding excluded fs name
      unchanged previous name captured = case M.lookup IR.compareXName name previous of
        Just old -> S.eqSet IR.eqXName old captured
        Nothing -> case captures (M.get IR.compareXName name fs) of
          [] -> S.null captured
          old -> sameNames old (S.toList captured)
      propagate previous pending =
        let update (current, dirty) name = case M.get IR.compareXName name inputs of
              (names, parameterNames) ->
                let captured =
                      S.difference
                        IR.compareXName
                        (S.unions IR.compareXName (L.map (neededSet previous) names))
                        parameterNames
                 in if unchanged previous name captured
                      then (current, dirty)
                      else
                        let next = M.insert IR.compareXName name captured current
                            dependents = M.findWithDefault IR.compareXName [] name callers
                            affected = L.foldlStrict (\set caller -> S.insert IR.compareXName caller set) dirty dependents
                         in seq next (seq affected (next, affected))
         in case L.foldlStrict update (previous, S.empty) pending of
              (current, dirty) -> if S.null dirty then current else propagate current (S.toList dirty)
      publish table name captured =
        M.adjust
          IR.compareXName
          ( \f ->
              WorkerFunction
                (parameters f)
                (functionBody f)
                (S.toList captured)
                (strict f)
                (entrySummary f)
          )
          name
          table
   in M.foldlWithKeyStrict publish fs (propagate M.empty (M.keys fs))

-- A dependency is recorded when a saturated call reads its callee's
-- summary. Later rounds can expose further calls in arguments and let
-- bindings; add those edges before scheduling the next round.
demandFixed :: Map XName WorkerFunction -> Map XName WorkerFunction
demandFixed = demandFixedWith IS.empty M.empty IM.empty

demandFixedWith :: IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Map XName WorkerFunction
demandFixedWith = demandFixedWithFacts CF.emptyFacts

demandFixedWithFacts :: CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Map XName WorkerFunction
demandFixedWithFacts ctorFacts staticWhnf families direct fs =
  let observe previous old =
        let direct' = L.foldlStrict (\m p -> IM.delete (IR.xNameId p) m) direct (parameters old)
            observation = entryDemandUsingWithFacts ctorFacts staticWhnf families direct' previous M.empty (functionBody old)
            demand = restrictWorkerDemand old (observedValue observation)
            fresh =
              WorkerFunction
                (parameters old)
                (functionBody old)
                (captures old)
                (S.fromList IR.compareXName (demandNames demand))
                demand
            different = L.not (sameDemand (entrySummary old) demand)
            -- Parameter hints never escape a call, but captured names can be
            -- forwarded verbatim even when the numeric prefix stays the same.
            forwardsCapture = L.not (L.null (demandNames demand)) && L.not (L.null (captures old))
         in (fresh, observedCalls observation, different, different || forwardsCapture)
      propagate previous callers observations publish =
        let record (index, changed, touched) name (_, callees, different, notify) =
              let addCaller tree callee = M.insertWith IR.compareXName (S.union IR.compareXName) callee (S.singleton name) tree
                  nextIndex = L.foldlStrict addCaller index (S.toList callees)
                  affected = if notify then name : touched else touched
                  advanced = different || changed
               in seq nextIndex (seq advanced (seq affected (nextIndex, advanced, affected)))
            next = publish (M.map (\(fresh, _, _, _) -> fresh) observations)
         in case M.foldlWithKeyStrict record (callers, False, []) observations of
              (index, changed, touched) ->
                if changed
                  then
                    let dirty =
                          L.foldlStrict
                            (\names callee -> S.union IR.compareXName names (M.findWithDefault IR.compareXName S.empty callee index))
                            S.empty
                            touched
                        pending =
                          M.fromDistinctAscList
                            ( L.map
                                (\name -> (name, observe next (M.get IR.compareXName name next)))
                                (S.toList dirty)
                            )
                     in if S.null dirty
                          then next
                          else
                            propagate next index pending (\updates -> M.union IR.compareXName updates next)
                  else previous
   in propagate fs M.empty (M.map (observe fs) fs) (\updates -> updates)

workerDemand :: Map XName WorkerFunction -> WorkerFunction -> EntryDemand
workerDemand fs f = restrictWorkerDemand f (entryDemand fs M.empty (functionBody f))

restrictWorkerDemand :: WorkerFunction -> EntryDemand -> EntryDemand
restrictWorkerDemand f demand =
  let allowed = S.fromList IR.compareXName (L.append (parameters f) (captures f))
      split = L.span (\name -> S.member IR.compareXName name allowed) (demandNames demand)
   in indexedDemand
        (nameSequence (L.fst split))
        (demandComplete demand && L.null (L.snd split))

analyze :: IR.CoreExpr -> Map XName WorkerFunction
analyze expression = demandFixed (captureFixed (collect expression))

analyzeExcluding :: IntSet -> IR.CoreExpr -> Map XName WorkerFunction
analyzeExcluding excluded expression = analyzeWithDirect excluded IS.empty M.empty IM.empty expression

analyzeWithDirect :: IntSet -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> IR.CoreExpr -> Map XName WorkerFunction
analyzeWithDirect = analyzeWithDirectFacts CF.emptyFacts

analyzeWithDirectFacts :: CF.ConstructorFieldFacts -> IntSet -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> IR.CoreExpr -> Map XName WorkerFunction
analyzeWithDirectFacts ctorFacts excluded staticWhnf families direct expression =
  let collected = collect expression
      captured = if IS.null excluded then captureFixed collected else captureFixedExcluding excluded collected
   in demandFixedWithFacts ctorFacts staticWhnf families direct captured

-- The prefix is an ordered sequence of variable forces, not an unordered
-- eventual-strictness set. Complete means the expression reaches WHNF after
-- these forces and certified total operations; otherwise the prefix stops
-- at a possibly failing operation, branch, or unknown call.
-- Concatenation preserves force order without copying the left prefix.
-- Lexical aliases share a flattened leaf, so traversing a concatenation
-- never expands their summary DAG. Identity sets are demanded only after
-- a leaf's names: asking for a prefix must not inspect a later summary.
-- Keep the list constructor for callers supplying a summary; its order
-- and duplicate entries survive.
data DemandSequence
  = DemandLeaf IntSet [XName]
  | DemandAppend DemandSequence DemandSequence

data EntryDemand
  = EntryDemand [XName] Bool
  | IndexedDemand DemandSequence [XName] Bool

demandNames :: EntryDemand -> [XName]
demandNames demand = case demand of
  EntryDemand names _ -> names
  IndexedDemand _ names _ -> names

demandComplete :: EntryDemand -> Bool
demandComplete demand = case demand of
  EntryDemand _ complete -> complete
  IndexedDemand _ _ complete -> complete

nameSequence :: [XName] -> DemandSequence
nameSequence names = DemandLeaf (IS.fromList (L.map IR.xNameId names)) names

demandSequence :: EntryDemand -> DemandSequence
demandSequence demand = case demand of
  EntryDemand names _ -> nameSequence names
  IndexedDemand sequence _ _ -> sequence

sharedDemand :: EntryDemand -> EntryDemand
sharedDemand demand = indexedDemand (nameSequence (demandNames demand)) (demandComplete demand)

indexedDemand :: DemandSequence -> Bool -> EntryDemand
indexedDemand sequence complete =
  IndexedDemand sequence (sequenceNames IS.empty [sequence]) complete

sequenceNames :: IntSet -> [DemandSequence] -> [XName]
sequenceNames seen pending = case pending of
  [] -> []
  sequence : rest -> case sequence of
    DemandAppend first next -> sequenceNames seen (first : next : rest)
    DemandLeaf identities names ->
      let -- Check this whole leaf against the earlier leaves, not against its
          -- own entries. This is exactly appendNames even for supplied repeats.
          emit remaining = case remaining of
            [] -> sequenceNames (IS.union seen identities) rest
            name : tail -> if IS.member (IR.xNameId name) seen then emit tail else name : emit tail
       in emit names

sameDemand :: EntryDemand -> EntryDemand -> Bool
sameDemand a b =
  sameNames (demandNames a) (demandNames b)
    && demandComplete a
    == demandComplete b

-- Let RHSs may be evaluated only at the next demand, not anywhere in a
-- worker prefix: doing so could cross an earlier failure in that prefix.
demanded :: Map XName WorkerFunction -> IR.CoreExpr -> Set XName
demanded fs expression = case demandNames (entryDemand fs M.empty expression) of
  first : rest -> S.singleton first
  [] -> S.empty

entryTotalPrimitive :: Primitive -> Bool
entryTotalPrimitive p = case p of
  PAddInt -> True
  PSubInt -> True
  PMulInt -> True
  PAndInt -> True
  POrInt -> True
  PXorInt -> True
  PEqInt -> True
  PLtInt -> True
  PUnsignedLtInt -> True
  PCountLeadingZerosInt -> True
  PCountTrailingZerosInt -> True
  PPopCountInt -> True
  _ -> False

barrierAfter :: EntryDemand -> EntryDemand
barrierAfter demand = case demand of
  EntryDemand names _ -> EntryDemand names False
  IndexedDemand sequence names _ -> IndexedDemand sequence names False

appendNames :: [XName] -> [XName] -> [XName]
appendNames first next =
  let identities = IS.fromList (L.map IR.xNameId first)
   in L.append first (L.filter (\name -> L.not (IS.member (IR.xNameId name) identities)) next)

appendDemand :: EntryDemand -> EntryDemand -> EntryDemand
appendDemand first next =
  if demandComplete first
    then
      let left = demandSequence first; right = demandSequence next
       in indexedDemand
            ( case left of
                -- Shared closed aliases must collapse without expanding their DAG.
                -- Inspect only the left sequence, so the first force stays lazy in
                -- the following summary and in its cached identity set.
                DemandLeaf _ [] -> right
                _ -> DemandAppend left right
            )
            (demandComplete next)
    else first

commonTwo :: [XName] -> [XName] -> [XName]
commonTwo xs ys = case (xs, ys) of
  (x : xr, y : yr) -> if IR.eqXName x y then x : commonTwo xr yr else []
  _ -> []

commonOrderedPrefix :: [[XName]] -> [XName]
commonOrderedPrefix lists = case lists of
  [] -> []
  first : rest -> L.foldlStrict commonTwo first rest

branchDemand :: EntryDemand -> [EntryDemand] -> EntryDemand
branchDemand head branches =
  if L.not (demandComplete head)
    then head
    else case branches of
      [] -> barrierAfter head
      _ ->
        let already = IS.fromList (L.map IR.xNameId (demandNames head))
            strip b = L.filter (\n -> L.not (IS.member (IR.xNameId n) already)) (demandNames b)
            rems = L.map strip branches
            prefix = commonOrderedPrefix rems
            allComplete = L.all (\(rem, b) -> sameNames rem prefix && demandComplete b) (L.zip rems branches)
         in appendDemand head (EntryDemand prefix allComplete)

isExhaustiveCase :: Map String (Int, Int) -> [IR.CoreAlt] -> Bool
isExhaustiveCase families alternatives = case alternatives of
  [] -> False
  _ ->
    if L.any (\(IR.CoreAlt pat _) -> case pat of XDefaultPattern _ -> True; _ -> False) alternatives
      then True
      else
        if M.null families
          then False
          else
            let checkArms expected seen alts = case alts of
                  [] -> case expected of
                    Just (_, fsize) -> S.size seen == fsize
                    Nothing -> False
                  IR.CoreAlt pat _ : rest -> case pat of
                    XConstructorPattern ctor _ -> case M.lookup compareString ctor families of
                      Nothing -> False
                      Just (fid, fsize) -> case expected of
                        Nothing -> checkArms (Just (fid, fsize)) (S.insert compareString ctor seen) rest
                        Just (efid, _) ->
                          if fid == efid
                            then checkArms expected (S.insert compareString ctor seen) rest
                            else False
                    XDefaultPattern _ -> True
             in checkArms Nothing S.empty alternatives

-- Share summaries only along this lexical let spine. Each summary describes
-- its body with open names, independent of the emitter's current WHNF facts.
data LetDemands = LetDemands EntryDemand (Maybe LetDemands)

letBodyDemands :: Map XName WorkerFunction -> IR.CoreExpr -> LetDemands
letBodyDemands = letBodyDemandsWith IS.empty M.empty IM.empty

letBodyDemandsWith :: IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> IR.CoreExpr -> LetDemands
letBodyDemandsWith staticWhnf families direct fs term = case term of
  IR.CLet binder _ rhs body ->
    let rest = letBodyDemandsWith staticWhnf families direct fs body
        entry = case rest of LetDemands demand _ -> demand
     in LetDemands (bindDemand binder (entryDemandWith staticWhnf families direct fs M.empty rhs) entry) (Just rest)
  _ -> LetDemands (entryDemandWith staticWhnf families direct fs M.empty term) Nothing

-- Substitute at the first force. A partial RHS cuts off later forces,
-- and appendDemand removes repeated names shared with either neighbor.
bindDemand :: XName -> EntryDemand -> EntryDemand -> EntryDemand
bindDemand binder rhs demand = case L.break (IR.eqXName binder) (demandNames demand) of
  (before, _ : after) ->
    appendDemand (EntryDemand before True) (appendDemand rhs (EntryDemand after (demandComplete demand)))
  _ -> demand

-- The ordinary analysis returns an ordered prefix. Fixed-point analysis
-- also records the worker summaries consulted to produce it. Both use
-- the same evaluator, including its barrier and lexical sharing rules.
class DemandOperations d where
  plainEntry :: [XName] -> Bool -> d
  shareEntry :: d -> d
  barrierEntry :: d -> d
  appendEntry :: d -> d -> d
  branchEntry :: d -> [d] -> d
  calledEntry :: XName -> d -> d

instance DemandOperations EntryDemand where
  plainEntry = EntryDemand
  shareEntry = sharedDemand
  barrierEntry = barrierAfter
  appendEntry = appendDemand
  branchEntry = branchDemand
  calledEntry _ demand = demand

data ObservedDemand = ObservedDemand EntryDemand (Set XName)

observedValue (ObservedDemand value _) = value

observedCalls (ObservedDemand _ calls) = calls

instance DemandOperations ObservedDemand where
  plainEntry names complete = ObservedDemand (EntryDemand names complete) S.empty
  shareEntry value = ObservedDemand (sharedDemand (observedValue value)) (observedCalls value)
  barrierEntry value = ObservedDemand (barrierAfter (observedValue value)) (observedCalls value)
  appendEntry first next =
    let demand = observedValue first
     in if demandComplete demand
          then
            ObservedDemand
              (appendDemand demand (observedValue next))
              (S.union IR.compareXName (observedCalls first) (observedCalls next))
          else first
  branchEntry head branches =
    let h = observedValue head
     in if L.not (demandComplete h)
          then head
          else
            ObservedDemand
              (branchDemand h (L.map observedValue branches))
              (L.foldlStrict (\acc b -> S.union IR.compareXName acc (observedCalls b)) (observedCalls head) branches)
  calledEntry name value = ObservedDemand (observedValue value) (S.insert IR.compareXName name (observedCalls value))

entryDemand :: Map XName WorkerFunction -> Map XName EntryDemand -> IR.CoreExpr -> EntryDemand
entryDemand = entryDemandWith IS.empty M.empty IM.empty

entryDemandWith :: IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Map XName EntryDemand -> IR.CoreExpr -> EntryDemand
entryDemandWith = entryDemandUsingWith

entryDemandUsing :: forall d. (DemandOperations d) => Map XName WorkerFunction -> Map XName d -> IR.CoreExpr -> d
entryDemandUsing = entryDemandUsingWith IS.empty M.empty IM.empty

entryDemandUsingWith :: forall d. (DemandOperations d) => IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Map XName d -> IR.CoreExpr -> d
entryDemandUsingWith = entryDemandUsingWithFacts CF.emptyFacts

entryDemandUsingWithFacts :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Map XName d -> IR.CoreExpr -> d
entryDemandUsingWithFacts ctorFacts staticWhnf families direct fs local expression =
  entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs IM.empty local expression

entryDemandJoinWith :: forall d. (DemandOperations d) => IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> IntMap [Int] -> Map XName d -> IR.CoreExpr -> d
entryDemandJoinWith = entryDemandJoinWithFacts CF.emptyFacts

bindAnalysisBarrier :: forall d. d -> Map XName d -> [Maybe XName] -> Map XName d
bindAnalysisBarrier barrierVal acc remaining =
  seq
    acc
    ( case remaining of
        [] -> acc
        fopt : restFields ->
          let nextAcc =
                case fopt of
                  Just n -> M.insert IR.compareXName n barrierVal acc
                  Nothing -> acc
           in bindAnalysisBarrier barrierVal nextAcc restFields
    )

bindAnalysisDeclared :: forall d. d -> d -> Map XName d -> [Bool] -> [Maybe XName] -> Map XName d
bindAnalysisDeclared whnfVal barrierVal acc bits remaining =
  seq
    acc
    ( case remaining of
        [] -> acc
        fopt : restFields ->
          case bits of
            b : restBits ->
              let nextAcc =
                    case fopt of
                      Just n -> M.insert IR.compareXName n (if b then whnfVal else barrierVal) acc
                      Nothing -> acc
               in bindAnalysisDeclared whnfVal barrierVal nextAcc restBits restFields
            [] -> bindAnalysisBarrier barrierVal acc remaining
    )

entryDemandJoinWithFacts :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> IntMap [Int] -> Map XName d -> IR.CoreExpr -> d
entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs joinStrict local expression =
  case expression of
    IR.CVar name ->
      if M.member IR.compareXName name fs || IS.member (IR.xNameId name) staticWhnf
        then plainEntry [] True
        else case M.lookup IR.compareXName name local of
          Just demand -> demand
          Nothing -> plainEntry [name] True
    IR.CInt _ -> plainEntry [] True
    IR.CDouble _ -> plainEntry [] True
    IR.CBool _ -> plainEntry [] True
    IR.CString _ -> plainEntry [] True
    IR.CPrim _ -> plainEntry [] True
    IR.CCon _ -> plainEntry [] True
    IR.CLam _ _ _ -> plainEntry [] True
    IR.CLet name _ rhs body ->
      -- Lazy shared summaries preserve aliases without reanalyzing a closed
      -- RHS at each use or visiting an unused binding.
      let nextJoin = if IM.null joinStrict then joinStrict else IM.delete (IR.xNameId name) joinStrict
          nextLocal =
            M.insert
              IR.compareXName
              name
              (shareEntry (entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs IM.empty local rhs))
              local
       in entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs nextJoin nextLocal body
    IR.CLetRec bindings body ->
      let nextJoin = if IM.null joinStrict then joinStrict else L.foldlStrict (\m (name, _, _) -> IM.delete (IR.xNameId name) m) joinStrict bindings
          barrierVal = plainEntry [] False
          nextLocal = L.foldlStrict (\acc (name, _, _) -> M.insert IR.compareXName name barrierVal acc) local bindings
       in entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs nextJoin nextLocal body
    IR.CJoin kind j ps rhs body ->
      let order = if IR.eqJoinKind kind IR.JoinPure then Core.joinStrictOrder (L.map L.snd ps) rhs else []
          nextJoin = IM.insert (IR.xNameId j) order joinStrict
       in barrierEntry (entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs nextJoin local body)
    IR.CJoinRec kind defs body ->
      let nextJoin =
            L.foldlStrict
              ( \m (j, ps, rhs) ->
                  let order = if IR.eqJoinKind kind IR.JoinPure then Core.joinStrictOrder (L.map L.snd ps) rhs else []
                   in IM.insert (IR.xNameId j) order m
              )
              joinStrict
              defs
       in barrierEntry (entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs nextJoin local body)
    IR.CJump j args ->
      entryJumpArgumentsWithFacts ctorFacts staticWhnf families direct fs local args (IM.findWithDefault [] (IR.xNameId j) joinStrict)
    IR.CCase subject mb _ alternatives ->
      case IR.isSeqCore expression of
        Just (first, second) ->
          appendEntry
            (entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs IM.empty local first)
            (entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs joinStrict local second)
        Nothing ->
          case alternatives of
            [] -> barrierEntry (entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs IM.empty local subject)
            [IR.CoreAlt (XDefaultPattern optional) body] ->
              let headDemand = entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs IM.empty local subject
                  join1 = if IM.null joinStrict then joinStrict else case mb of Nothing -> joinStrict; Just n -> IM.delete (IR.xNameId n) joinStrict
                  join2 = if IM.null join1 then join1 else case optional of Nothing -> join1; Just n -> IM.delete (IR.xNameId n) join1
                  local1 = case mb of Nothing -> local; Just n -> M.insert IR.compareXName n (plainEntry [] True) local
                  local2 = case optional of Nothing -> local1; Just n -> M.insert IR.compareXName n (plainEntry [] True) local1
               in appendEntry
                    headDemand
                    (entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs join2 local2 body)
            _ ->
              let headDemand = entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs IM.empty local subject
                  join1 = if IM.null joinStrict then joinStrict else case mb of Nothing -> joinStrict; Just n -> IM.delete (IR.xNameId n) joinStrict
                  local1 = case mb of Nothing -> local; Just n -> M.insert IR.compareXName n (plainEntry [] True) local
                  branchOf (IR.CoreAlt pat body) =
                    let branchJoin = if IM.null join1 then join1 else L.foldlStrict (\m n -> IM.delete (IR.xNameId n) m) join1 (IR.patternNames pat)
                        branchLocal = case pat of
                          XConstructorPattern cname fields ->
                            let declMap = CF.declaredFactMap ctorFacts
                             in if M.null declMap
                                  then bindAnalysisBarrier (plainEntry [] False) local1 fields
                                  else bindAnalysisDeclared (plainEntry [] True) (plainEntry [] False) local1 (M.findWithDefault compareString [] cname declMap) fields
                          XDefaultPattern (Just n) -> M.insert IR.compareXName n (plainEntry [] True) local1
                          XDefaultPattern Nothing -> local1
                     in entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs branchJoin branchLocal body
               in if isExhaustiveCase families alternatives
                    then branchEntry headDemand (L.map branchOf alternatives)
                    else barrierEntry headDemand
    IR.CApp _ _ -> entryApplicationJoinWithFacts ctorFacts staticWhnf families direct fs joinStrict local expression
    IR.CHole _ -> plainEntry [] False

entryJumpArguments ::
  forall d.
  (DemandOperations d) =>
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName WorkerFunction ->
  Map XName d ->
  [IR.CoreExpr] ->
  [Int] ->
  d
entryJumpArguments = entryJumpArgumentsWithFacts CF.emptyFacts

entryJumpArgumentsWithFacts ::
  forall d.
  (DemandOperations d) =>
  CF.ConstructorFieldFacts ->
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName WorkerFunction ->
  Map XName d ->
  [IR.CoreExpr] ->
  [Int] ->
  d
entryJumpArgumentsWithFacts ctorFacts staticWhnf families direct fs local arguments order = case order of
  [] -> plainEntry [] False
  idx : rest -> case L.at idx arguments of
    Just arg ->
      appendEntry
        (entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs IM.empty local arg)
        (entryJumpArgumentsWithFacts ctorFacts staticWhnf families direct fs local arguments rest)
    Nothing -> entryJumpArgumentsWithFacts ctorFacts staticWhnf families direct fs local arguments rest

entryArguments :: Map XName WorkerFunction -> Map XName EntryDemand -> [IR.CoreExpr] -> EntryDemand
entryArguments = entryArgumentsUsing

entryArgumentsUsing :: forall d. (DemandOperations d) => Map XName WorkerFunction -> Map XName d -> [IR.CoreExpr] -> d
entryArgumentsUsing = entryArgumentsUsingWith IS.empty M.empty IM.empty

entryArgumentsUsingWith :: forall d. (DemandOperations d) => IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Map XName d -> [IR.CoreExpr] -> d
entryArgumentsUsingWith = entryArgumentsUsingWithFacts CF.emptyFacts

entryArgumentsUsingWithFacts :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Map XName d -> [IR.CoreExpr] -> d
entryArgumentsUsingWithFacts ctorFacts staticWhnf families direct fs local arguments = case arguments of
  [] -> plainEntry [] True
  first : rest -> appendEntry (entryDemandUsingWithFacts ctorFacts staticWhnf families direct fs local first) (entryArgumentsUsingWithFacts ctorFacts staticWhnf families direct fs local rest)

entryWorkerArgument ::
  Map XName WorkerFunction ->
  Map XName EntryDemand ->
  WorkerFunction ->
  [IR.CoreExpr] ->
  XName ->
  EntryDemand
entryWorkerArgument = entryWorkerArgumentUsing

entryWorkerArgumentUsing ::
  forall d.
  (DemandOperations d) =>
  Map XName WorkerFunction ->
  Map XName d ->
  WorkerFunction ->
  [IR.CoreExpr] ->
  XName ->
  d
entryWorkerArgumentUsing = entryWorkerArgumentUsingWith IS.empty M.empty IM.empty

entryWorkerArgumentUsingWith ::
  forall d.
  (DemandOperations d) =>
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName WorkerFunction ->
  Map XName d ->
  WorkerFunction ->
  [IR.CoreExpr] ->
  XName ->
  d
entryWorkerArgumentUsingWith = entryWorkerArgumentUsingWithFacts CF.emptyFacts

entryWorkerArgumentUsingWithFacts ::
  forall d.
  (DemandOperations d) =>
  CF.ConstructorFieldFacts ->
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName WorkerFunction ->
  Map XName d ->
  WorkerFunction ->
  [IR.CoreExpr] ->
  XName ->
  d
entryWorkerArgumentUsingWithFacts ctorFacts staticWhnf families direct fs local function arguments selected =
  case L.find
    (\binding -> IR.eqXName selected (L.fst binding))
    (L.zip (parameters function) arguments) of
    Just (name, argument) -> entryDemandUsingWithFacts ctorFacts staticWhnf families direct fs local argument
    Nothing ->
      if L.elem IR.eqXName selected (captures function)
        then entryDemandUsingWithFacts ctorFacts staticWhnf families direct fs local (IR.CVar selected)
        else plainEntry [] False

entryWorkerArguments ::
  Map XName WorkerFunction ->
  Map XName EntryDemand ->
  WorkerFunction ->
  [IR.CoreExpr] ->
  [XName] ->
  EntryDemand
entryWorkerArguments = entryWorkerArgumentsUsing

entryWorkerArgumentsUsing ::
  forall d.
  (DemandOperations d) =>
  Map XName WorkerFunction ->
  Map XName d ->
  WorkerFunction ->
  [IR.CoreExpr] ->
  [XName] ->
  d
entryWorkerArgumentsUsing = entryWorkerArgumentsUsingWith IS.empty M.empty IM.empty

entryWorkerArgumentsUsingWith ::
  forall d.
  (DemandOperations d) =>
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName WorkerFunction ->
  Map XName d ->
  WorkerFunction ->
  [IR.CoreExpr] ->
  [XName] ->
  d
entryWorkerArgumentsUsingWith = entryWorkerArgumentsUsingWithFacts CF.emptyFacts

entryWorkerArgumentsUsingWithFacts ::
  forall d.
  (DemandOperations d) =>
  CF.ConstructorFieldFacts ->
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName WorkerFunction ->
  Map XName d ->
  WorkerFunction ->
  [IR.CoreExpr] ->
  [XName] ->
  d
entryWorkerArgumentsUsingWithFacts ctorFacts staticWhnf families direct fs local function arguments names = case names of
  [] -> plainEntry [] (demandComplete (entrySummary function))
  first : rest ->
    appendEntry
      (entryWorkerArgumentUsingWithFacts ctorFacts staticWhnf families direct fs local function arguments first)
      (entryWorkerArgumentsUsingWithFacts ctorFacts staticWhnf families direct fs local function arguments rest)

entryDirectArguments ::
  forall d.
  (DemandOperations d) =>
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName WorkerFunction ->
  Map XName d ->
  Int ->
  [IR.CoreExpr] ->
  [Int] ->
  d
entryDirectArguments = entryDirectArgumentsWithFacts CF.emptyFacts

entryDirectArgumentsWithFacts ::
  forall d.
  (DemandOperations d) =>
  CF.ConstructorFieldFacts ->
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName WorkerFunction ->
  Map XName d ->
  Int ->
  [IR.CoreExpr] ->
  [Int] ->
  d
entryDirectArgumentsWithFacts ctorFacts staticWhnf families direct fs local arity arguments order = case order of
  [] -> plainEntry [] False
  idx : rest ->
    if idx < 0 || idx >= arity
      then plainEntry [] False
      else case L.at idx arguments of
        Just arg ->
          appendEntry
            (entryDemandUsingWithFacts ctorFacts staticWhnf families direct fs local arg)
            (entryDirectArgumentsWithFacts ctorFacts staticWhnf families direct fs local arity arguments rest)
        Nothing -> plainEntry [] False

entryApplication :: Map XName WorkerFunction -> Map XName EntryDemand -> IR.CoreExpr -> EntryDemand
entryApplication = entryApplicationUsing

entryApplicationUsing :: forall d. (DemandOperations d) => Map XName WorkerFunction -> Map XName d -> IR.CoreExpr -> d
entryApplicationUsing = entryApplicationUsingWith IS.empty M.empty IM.empty

entryApplicationUsingWith :: forall d. (DemandOperations d) => IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Map XName d -> IR.CoreExpr -> d
entryApplicationUsingWith = entryApplicationUsingWithFacts CF.emptyFacts

entryApplicationUsingWithFacts :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Map XName d -> IR.CoreExpr -> d
entryApplicationUsingWithFacts ctorFacts staticWhnf families direct fs local expression =
  entryApplicationJoinWithFacts ctorFacts staticWhnf families direct fs IM.empty local expression

entryApplicationJoinWith :: forall d. (DemandOperations d) => IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> IntMap [Int] -> Map XName d -> IR.CoreExpr -> d
entryApplicationJoinWith = entryApplicationJoinWithFacts CF.emptyFacts

entryApplicationJoinWithFacts :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> IntMap [Int] -> Map XName d -> IR.CoreExpr -> d
entryApplicationJoinWithFacts ctorFacts staticWhnf families direct fs joinStrict local expression = case IR.applications expression of
  (IR.CPrim PIfThenElse, [condition, yes, no]) ->
    branchEntry
      (entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs IM.empty local condition)
      [ entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs joinStrict local yes,
        entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs joinStrict local no
      ]
  (IR.CPrim PSeq, [first, rest]) ->
    appendEntry
      (entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs IM.empty local first)
      (entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs joinStrict local rest)
  (IR.CPrim p, arguments) ->
    if L.length arguments < P.primitiveArity p
      then plainEntry [] True
      else
        if L.length arguments /= P.primitiveArity p
          then plainEntry [] False
          else
            if L.not (P.primitiveStrict p)
              then plainEntry [] False
              else
                let demand = entryArgumentsUsingWithFacts ctorFacts staticWhnf families direct fs local arguments
                 in if entryTotalPrimitive p then demand else barrierEntry demand
  (IR.CCon name, arguments) -> plainEntry [] True
  (IR.CVar name, arguments) -> case M.lookup IR.compareXName name fs of
    Just function ->
      if L.length arguments < L.length (parameters function)
        then plainEntry [] True
        else
          if L.length arguments /= L.length (parameters function)
            then plainEntry [] False
            else calledEntry name (entryWorkerArgumentsUsingWithFacts ctorFacts staticWhnf families direct fs local function arguments (entryOrder function))
    Nothing ->
      if IM.null direct || M.member IR.compareXName name local
        then barrierEntry (entryDemandUsingWithFacts ctorFacts staticWhnf families direct fs local (IR.CVar name))
        else case IM.lookup (IR.xNameId name) direct of
          Just (arity, order) ->
            if arity <= 0
              then barrierEntry (entryDemandUsingWithFacts ctorFacts staticWhnf families direct fs local (IR.CVar name))
              else
                if L.length arguments < arity
                  then plainEntry [] True
                  else entryDirectArgumentsWithFacts ctorFacts staticWhnf families direct fs local arity arguments order
          Nothing -> barrierEntry (entryDemandUsingWithFacts ctorFacts staticWhnf families direct fs local (IR.CVar name))
  (function, arguments) -> barrierEntry (entryDemandUsingWithFacts ctorFacts staticWhnf families direct fs local function)
