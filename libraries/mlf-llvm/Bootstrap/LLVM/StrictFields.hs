-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.LLVM.StrictFields where

import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Prove stored WHNF pointers without adding evaluation. Keep this traversal
-- aligned with LLVM.Codegen: strict workers/lets and non-hole local seqs have
-- canonical pointers; callback captures, globals, and recursive holes are unknown.
-- Partial or escaping constructors invalidate all fields; facts meet across sites.
data Work = Evaluate (Set XName) IR.CoreExpr | Suspend (Set XName) IR.CoreExpr

data ScopedWork = ScopedEval (Set XName) (Set XName) IR.CoreExpr | ScopedSusp (Set XName) (Set XName) IR.CoreExpr

toScopedWork :: Work -> ScopedWork
toScopedWork item =
  case item of
    Evaluate known expression -> ScopedEval S.empty known expression
    Suspend known expression -> ScopedSusp S.empty known expression

arity :: Map String Int -> String -> Int
arity cs c = M.findWithDefault compareString (0 - 1) c cs

meet :: [Bool] -> [Bool] -> [Bool]
meet xs ys =
  case xs of
    [] -> []
    x : rest ->
      case ys of
        [] -> []
        y : tail -> (x && y) : meet rest tail

record :: String -> [Bool] -> Map String [Bool] -> Map String [Bool]
record c flags facts = M.insertWith compareString meet c flags facts

falseFields :: Int -> [Bool]
falseFields count = if (count <= 0) then [] else False : falseFields (count - 1)

escape :: Map String Int -> String -> Map String [Bool] -> Map String [Bool]
escape cs c facts = record c (falseFields (arity cs c)) facts

atom :: Map String Int -> Map XName A.WorkerFunction -> Set XName -> IR.CoreExpr -> Bool
atom cs fs known expression =
  case expression of
    IR.CVar n -> (S.member IR.compareXName n known || M.member IR.compareXName n fs)
    IR.CInt _ -> True
    IR.CDouble _ -> True
    IR.CBool _ -> True
    IR.CString _ -> True
    IR.CPrim _ -> True
    IR.CCon _ -> True
    IR.CLam _ _ _ -> True
    _ ->
      case IR.applications expression of
        (IR.CCon c, args) -> (L.length args == arity cs c)
        _ -> False

caseWork :: Bool -> Set XName -> Set XName -> IR.CoreAlt -> ScopedWork
caseWork evaluated locals known (IR.CoreAlt pattern body) =
  case pattern of
    XDefaultPattern optional ->
      let nextLocals =
            if evaluated
              then S.empty
              else case optional of
                Nothing -> locals
                Just n -> S.insert IR.compareXName n locals
          nextKnown =
            case optional of
              Nothing -> known
              Just n -> S.insert IR.compareXName n known
       in seq nextLocals (seq nextKnown (ScopedEval nextLocals nextKnown body))
    _ ->
      let pSet = S.fromList IR.compareXName (IR.patternNames pattern)
          nextLocals = if evaluated then S.empty else S.union IR.compareXName locals pSet
          nextKnown = S.difference IR.compareXName known pSet
       in seq nextLocals (seq nextKnown (ScopedEval nextLocals nextKnown body))

recursiveWork ::
  Map XName A.WorkerFunction ->
  Set XName ->
  Set XName ->
  (XName, IR.RuntimeRep, IR.CoreExpr) ->
  [ScopedWork] ->
  [ScopedWork]
recursiveWork fs locals known (n, _, rhs) rest =
  if M.member IR.compareXName n fs then rest else ScopedSusp locals known rhs : rest

argumentWork :: Set XName -> Set XName -> Set XName -> (XName, IR.CoreExpr) -> ScopedWork
argumentWork locals known strict (n, arg) =
  if S.member IR.compareXName n strict then ScopedEval locals known arg else ScopedSusp locals known arg

readyBeforeLet :: XName -> [XName] -> Bool
readyBeforeLet binder names =
  case names of
    first : _ -> IR.eqXName binder first
    [] -> False

-- Inserting a field first demands the previous map. A bare constructor
-- first tests its arity. Force those decisions from the last site back
-- to the first, then replay the inserts without retaining a call stack.
-- Preserve the shape and field demand of the incoming map, including a
-- partially known subtree. A stored list is inspected only on lookup.
mapFieldPayload :: forall a b. (a -> b) -> Map String a -> Map String b
mapFieldPayload f tree = case tree of
  MapEmpty -> MapEmpty
  MapNode n k v left right ->
    MapNode
      n
      k
      (f v)
      (mapFieldPayload f left)
      (mapFieldPayload f right)

-- Each meet first needs the list spines from the newest site to the
-- oldest. Booleans are inspected in that same order only if the caller
-- demands the resulting field. An empty row terminates the column.
meetFieldRows :: [[Bool]] -> [Bool]
meetFieldRows rows = case rows of
  [] -> []
  [only] -> only
  _ ->
    let gather remaining heads tails = case remaining of
          [] -> L.all (\flag -> flag) (L.reverse heads) : meetFieldRows (L.reverse tails)
          row : rest -> case row of
            [] -> []
            flag : tail -> gather rest (flag : heads) (tail : tails)
     in gather rows [] []

finishFieldRecords :: Map String [Bool] -> [(String, [Bool])] -> Map String [Bool]
finishFieldRecords initial rows = case rows of
  [] -> initial
  _ ->
    let add facts (c, flags) = M.insertWith compareString (\_ prior -> flags : prior) c [flags] facts
        gather remaining ordered = case remaining of
          [] ->
            mapFieldPayload
              meetFieldRows
              (L.foldlStrict add (mapFieldPayload (\flags -> [flags]) initial) ordered)
          row : rest -> seq row (gather rest (row : ordered))
     in gather rows []

run ::
  Bool ->
  Map String Int ->
  Map XName A.WorkerFunction ->
  Map String [Bool] ->
  [Work] ->
  Map String [Bool]
run evaluated cs fs facts work = runFields evaluated cs fs facts [] (L.map toScopedWork work)

runScoped ::
  Bool ->
  Map String Int ->
  Map XName A.WorkerFunction ->
  Map String [Bool] ->
  [ScopedWork] ->
  Map String [Bool]
runScoped evaluated cs fs facts work = runFields evaluated cs fs facts [] work

application ::
  Bool ->
  Map String Int ->
  Map XName A.WorkerFunction ->
  Set XName ->
  Set XName ->
  IR.CoreExpr ->
  Map String [Bool] ->
  [ScopedWork] ->
  Map String [Bool]
application evaluated cs fs locals known expression facts rest = applicationFields evaluated cs fs locals known expression facts [] rest

dynamic ::
  Bool ->
  Map String Int ->
  Map XName A.WorkerFunction ->
  Set XName ->
  Set XName ->
  IR.CoreExpr ->
  Map String [Bool] ->
  [ScopedWork] ->
  Map String [Bool]
dynamic evaluated cs fs locals known expression facts rest = dynamicFields evaluated cs fs locals known expression facts [] rest

runFields ::
  Bool ->
  Map String Int ->
  Map XName A.WorkerFunction ->
  Map String [Bool] ->
  [(String, [Bool])] ->
  [ScopedWork] ->
  Map String [Bool]
runFields evaluated cs fs initial pending work =
  case work of
    [] -> finishFieldRecords initial pending
    ScopedSusp locals known expression : rest ->
      runFields
        evaluated
        cs
        fs
        initial
        pending
        (ScopedEval locals (if atom cs fs known expression then known else S.empty) expression : rest)
    ScopedEval locals known expression : rest ->
      seq
        locals
        ( seq
            known
            ( case expression of
                IR.CLam p _ body ->
                  let nextLocals = if evaluated then S.empty else S.insert IR.compareXName p locals
                   in seq
                        nextLocals
                        ( runFields
                            evaluated
                            cs
                            fs
                            initial
                            pending
                            (ScopedEval nextLocals S.empty body : rest)
                        )
                IR.CLet n _ rhs body ->
                  if M.member IR.compareXName n fs
                    then runFields evaluated cs fs initial pending (ScopedEval locals known body : rest)
                    else
                      let nextLocals = if evaluated then S.empty else S.insert IR.compareXName n locals
                          directReady = readyBeforeLet n (A.demandNames (A.entryDemand fs M.empty body))
                       in seq
                            nextLocals
                            ( if directReady
                                then
                                  let nextKnown = S.insert IR.compareXName n known
                                   in seq
                                        nextKnown
                                        ( runFields
                                            evaluated
                                            cs
                                            fs
                                            initial
                                            pending
                                            (ScopedEval locals known rhs : ScopedEval nextLocals nextKnown body : rest)
                                        )
                                else
                                  let nextKnown = S.delete IR.compareXName n known
                                   in seq
                                        nextKnown
                                        ( runFields
                                            evaluated
                                            cs
                                            fs
                                            initial
                                            pending
                                            (ScopedSusp locals known rhs : ScopedEval nextLocals nextKnown body : rest)
                                        )
                            )
                IR.CLetRec bindings body ->
                  let boundSet = S.fromList IR.compareXName (L.map (\(n, _, _) -> n) bindings)
                      local = S.difference IR.compareXName known boundSet
                      -- Recursive holes (CGSlot) are excluded from `locals` so `seq` of a
                      -- recursive hole never marks a canonical pointer in `infer`.
                      nextLocals = if evaluated then S.empty else S.difference IR.compareXName locals boundSet
                   in seq
                        nextLocals
                        ( seq
                            local
                            ( runFields
                                evaluated
                                cs
                                fs
                                initial
                                pending
                                (L.foldr (recursiveWork fs nextLocals local) (ScopedEval nextLocals local body : rest) bindings)
                            )
                        )
                IR.CJoin _ j params rhs body ->
                  let pSet = S.fromList IR.compareXName (L.map L.snd params)
                      rhsLocals = if evaluated then S.empty else S.union IR.compareXName locals pSet
                      rhsKnown = S.difference IR.compareXName known pSet
                      bodyLocals = if evaluated then S.empty else S.delete IR.compareXName j locals
                      bodyKnown = S.delete IR.compareXName j known
                   in seq
                        rhsLocals
                        ( seq
                            bodyLocals
                            ( runFields
                                evaluated
                                cs
                                fs
                                initial
                                pending
                                (ScopedEval rhsLocals rhsKnown rhs : ScopedEval bodyLocals bodyKnown body : rest)
                            )
                        )
                IR.CJoinRec _ defs body ->
                  let jSet = S.fromList IR.compareXName (L.map (\(j, _, _) -> j) defs)
                      bodyLocals = if evaluated then S.empty else S.difference IR.compareXName locals jSet
                      bodyKnown = S.difference IR.compareXName known jSet
                      pushDef (_, params, rhs) acc =
                        let pSet = S.fromList IR.compareXName (L.map L.snd params)
                            rhsLocals = if evaluated then S.empty else S.union IR.compareXName bodyLocals pSet
                            rhsKnown = S.difference IR.compareXName bodyKnown pSet
                         in seq rhsLocals (ScopedEval rhsLocals rhsKnown rhs : acc)
                   in seq
                        bodyLocals
                        ( runFields
                            evaluated
                            cs
                            fs
                            initial
                            pending
                            (L.foldr pushDef (ScopedEval bodyLocals bodyKnown body : rest) defs)
                        )
                IR.CJump _ args ->
                  runFields
                    evaluated
                    cs
                    fs
                    initial
                    pending
                    (L.append (L.map (ScopedSusp locals known) args) rest)
                IR.CCase scrutinee mb _ alternatives ->
                  case IR.isSeqCore expression of
                    Just (first, second) ->
                      let nextKnown = afterForceWith evaluated locals known first
                       in seq
                            nextKnown
                            ( runFields
                                evaluated
                                cs
                                fs
                                initial
                                pending
                                (ScopedEval locals known first : ScopedEval locals nextKnown second : rest)
                            )
                    Nothing ->
                      let altLocals =
                            if evaluated
                              then S.empty
                              else case mb of Nothing -> locals; Just n -> S.insert IR.compareXName n locals
                          altKnown = case mb of Nothing -> known; Just n -> S.insert IR.compareXName n known
                       in seq
                            altLocals
                            ( seq
                                altKnown
                                ( runFields
                                    evaluated
                                    cs
                                    fs
                                    initial
                                    pending
                                    (ScopedEval locals known scrutinee : L.append (L.map (caseWork evaluated altLocals altKnown) alternatives) rest)
                                )
                            )
                IR.CCon c ->
                  runFields
                    evaluated
                    cs
                    fs
                    initial
                    ( ( if arity cs c == 0
                          then (c, [])
                          else (c, falseFields (arity cs c))
                      )
                        : pending
                    )
                    rest
                IR.CApp _ _ -> applicationFields evaluated cs fs locals known expression initial pending rest
                _ -> runFields evaluated cs fs initial pending rest
            )
        )

applicationFields ::
  Bool ->
  Map String Int ->
  Map XName A.WorkerFunction ->
  Set XName ->
  Set XName ->
  IR.CoreExpr ->
  Map String [Bool] ->
  [(String, [Bool])] ->
  [ScopedWork] ->
  Map String [Bool]
applicationFields evaluated cs fs locals known expression initial pending rest =
  case IR.applications expression of
    (IR.CCon c, args) ->
      if (L.length args == arity cs c)
        then
          runFields
            evaluated
            cs
            fs
            initial
            ((c, L.map (atom cs fs known) args) : pending)
            (L.append (L.map (ScopedSusp locals known) args) rest)
        else dynamicFields evaluated cs fs locals known expression initial ((c, falseFields (arity cs c)) : pending) rest
    (IR.CPrim PIfThenElse, [condition, yes, no]) ->
      runFields
        evaluated
        cs
        fs
        initial
        pending
        (ScopedEval locals known condition : ScopedEval locals known yes : ScopedEval locals known no : rest)
    (IR.CPrim PSeq, [first, second]) ->
      let nextKnown = afterForceWith evaluated locals known first
       in seq
            nextKnown
            ( runFields
                evaluated
                cs
                fs
                initial
                pending
                (ScopedEval locals known first : ScopedEval locals nextKnown second : rest)
            )
    (IR.CPrim p, args) ->
      if (L.length args == P.primitiveArity p)
        then
          runFields
            evaluated
            cs
            fs
            initial
            pending
            ( L.append
                ( L.map
                    (\arg -> if P.primitiveStrict p then ScopedEval locals known arg else ScopedSusp locals known arg)
                    args
                )
                rest
            )
        else dynamicFields evaluated cs fs locals known expression initial pending rest
    (IR.CVar n, args) ->
      case M.lookup IR.compareXName n fs of
        Just function ->
          if (L.length args == L.length (A.parameters function))
            then
              runFields
                evaluated
                cs
                fs
                initial
                pending
                ( L.append
                    ( L.map
                        (argumentWork locals known (A.strict function))
                        (L.zip (A.parameters function) args)
                    )
                    rest
                )
            else dynamicFields evaluated cs fs locals known expression initial pending rest
        Nothing -> dynamicFields evaluated cs fs locals known expression initial pending rest
    _ -> dynamicFields evaluated cs fs locals known expression initial pending rest

dynamicFields ::
  Bool ->
  Map String Int ->
  Map XName A.WorkerFunction ->
  Set XName ->
  Set XName ->
  IR.CoreExpr ->
  Map String [Bool] ->
  [(String, [Bool])] ->
  [ScopedWork] ->
  Map String [Bool]
dynamicFields evaluated cs fs locals known expression initial pending rest =
  case expression of
    IR.CApp _ _ ->
      case IR.applications expression of
        (f, args) ->
          runFields
            evaluated
            cs
            fs
            initial
            pending
            (ScopedSusp locals known f : L.append (L.map (ScopedSusp locals known) args) rest)
    _ -> runFields evaluated cs fs initial pending rest

workerLocals :: A.WorkerFunction -> Set XName
workerLocals f = S.fromList IR.compareXName (L.append (A.parameters f) (A.captures f))

infer :: Map String Int -> Map XName A.WorkerFunction -> IR.CoreExpr -> Map String [Bool]
infer cs fs expression =
  runScoped
    False
    cs
    fs
    M.empty
    (ScopedEval S.empty S.empty expression : L.map (\f -> ScopedEval (workerLocals f) (A.strict f) (A.functionBody f)) (M.elems fs))

-- Representation proofs (`evaluated == True`) only need semantic WHNF.
-- Direct field loads (`evaluated == False`) require a canonical pointer:
-- `Codegen.markForcedExpr` updates lexical `scope` entries to canonical WHNF,
-- while recursive holes (`CGSlot`) and out-of-scope globals are excluded via `locals`.
afterForceWith :: Bool -> Set XName -> Set XName -> IR.CoreExpr -> Set XName
afterForceWith evaluated locals known expression =
  case expression of
    IR.CVar n ->
      if evaluated || S.member IR.compareXName n locals
        then S.insert IR.compareXName n known
        else known
    _ -> known

afterForce :: Set XName -> IR.CoreExpr -> Set XName
afterForce = afterForceWith True S.empty

inferEvaluated ::
  Map String Int ->
  Map XName A.WorkerFunction ->
  IR.CoreExpr ->
  Map String [Bool]
inferEvaluated cs fs expression =
  runScoped
    True
    cs
    fs
    M.empty
    (ScopedEval S.empty S.empty expression : L.map (\f -> ScopedEval S.empty (A.strict f) (A.functionBody f)) (M.elems fs))
