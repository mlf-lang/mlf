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

-- Private, non-recursive workers in an owned, uniquely renamed checked
-- program. A shape says what a successful evaluation produces. It never
-- says that evaluation succeeds.
-- In particular, don't trust an erased binder's representation, a use site,
-- or even the declared type of a field to prove a primitive total.
data PrefixValue
  = NoValue
  | ValueDouble
  | ValueBool
  | ValueInt
  | ValueProduct String [PrefixValue]

data PrefixFunction = PrefixFunction ![XName] !PrefixValue

data PrefixSites = Escapes | Calls [PrefixValue] !PrefixGuard

-- At most one Boolean split, in the analysis only. A split survives only
-- if every occurrence supplies a literal at this slot. Record parameters
-- that already denote values on each side, not actual expression trees.
data PrefixGuard = NoGuard | Guard XName IntSet IntSet

observeGuard :: CF.ConstructorFieldFacts -> [XName] -> [IR.CoreExpr] -> Maybe PrefixGuard -> PrefixGuard
observeGuard facts ps args prior =
  let pairs = L.zip ps args
      ready arg = valueKnown (prefixLiteral facts arg)
      refine known = L.foldlStrict (\m (n, e) -> if ready e then m else IS.delete (IR.xNameId n) m) known pairs
      add key yes no rows = case rows of
        [] -> NoGuard
        (p, arg) : rest ->
          if IR.eqXName p key
            then case arg of
              IR.CBool True -> let next = refine yes in seq next (Guard p next no)
              IR.CBool False -> let next = refine no in seq next (Guard p yes next)
              _ -> NoGuard
            else add key yes no rest
      all = IS.fromList (L.map IR.xNameId ps)
      start rows = case rows of
        [] -> NoGuard
        (p, IR.CBool _) : _ -> add p all all rows
        _ : rest -> start rest
   in case prior of
        Just NoGuard -> NoGuard
        Just (Guard key yes no) -> add key yes no pairs
        Nothing -> start pairs

-- Take the ordinary common prefix, also allowing a name whose actual
-- is already a value at every site on the opposite side. Both walks
-- stop on the first disagreement about a non-value; no body is copied.
guardDemand :: IntSet -> IntSet -> EntryDemand -> EntryDemand -> EntryDemand
guardDemand yes no a b =
  let go seen xs ys = case (xs, ys) of
        (x : xt, y : yt) ->
          let advance p left right = p : go (IS.insert (IR.xNameId p) seen) left right
           in if IS.member (IR.xNameId x) seen
                then go seen xt ys
                else
                  if IS.member (IR.xNameId y) seen
                    then go seen xs yt
                    else
                      if IR.eqXName x y
                        then advance x xt yt
                        else
                          if IS.member (IR.xNameId x) no
                            then advance x xt ys
                            else
                              if IS.member (IR.xNameId y) yes
                                then advance y xs yt
                                else []
        _ -> []
   in EntryDemand (go IS.empty (demandNames a) (demandNames b)) False

valueKnown :: PrefixValue -> Bool
valueKnown NoValue = False
valueKnown _ = True

sameValue :: PrefixValue -> PrefixValue -> Bool
sameValue a b = case (a, b) of
  (ValueDouble, ValueDouble) -> True
  (ValueBool, ValueBool) -> True
  (ValueInt, ValueInt) -> True
  (ValueProduct c xs, ValueProduct d ys) -> eqString c d && O.sameListLength xs ys && L.all (\(x, y) -> sameValue x y) (L.zip xs ys)
  _ -> False

valueOf :: IntMap PrefixValue -> XName -> PrefixValue
valueOf env n = IM.findWithDefault NoValue (IR.xNameId n) env

-- Only strict products already built out of literals or explicitly forced
-- scalars. Don't infer evaluated fields from constructor syntax alone. No
-- nesting through variables: the entire shape is bounded by this RHS.
manifestProduct :: CF.ConstructorFieldFacts -> IntMap PrefixValue -> IntSet -> String -> [IR.CoreExpr] -> PrefixValue
manifestProduct facts env ready ctor args =
  let bits = CF.declaredStrictBits facts ctor
      field arg = case arg of
        IR.CDouble _ -> ValueDouble
        IR.CBool _ -> ValueBool
        IR.CInt _ -> ValueInt
        IR.CVar n ->
          if IS.member (IR.xNameId n) ready
            then case valueOf env n of
              ValueProduct _ _ -> NoValue
              v -> v
            else NoValue
        IR.CApp _ _ -> case IR.applications arg of
          (IR.CCon c, xs) -> manifestProduct facts env ready c xs
          _ -> NoValue
        _ -> NoValue
      values = L.map field args
   in if O.sameListLength args bits && L.not (L.null bits) && L.all (\b -> b) bits && L.all valueKnown values
        then ValueProduct ctor values
        else NoValue

-- Validated strict wrappers can leave a seq of literal constructor
-- applications before an otherwise closed product. Require the entire
-- discarded computation to be a closed value, too.
prefixLiteral :: CF.ConstructorFieldFacts -> IR.CoreExpr -> PrefixValue
prefixLiteral facts root =
  let literal expr = case expr of
        IR.CDouble _ -> ValueDouble
        IR.CBool _ -> ValueBool
        IR.CInt _ -> ValueInt
        IR.CApp _ _ -> case IR.applications expr of
          (IR.CCon c, args) -> manifestProduct facts IM.empty IS.empty c args
          _ -> NoValue
        IR.CCase e Nothing _ [IR.CoreAlt (XDefaultPattern Nothing) body] ->
          if valueKnown (literal e) then literal body else NoValue
        _ -> NoValue
   in if IR.remainingSize 64 root >= 0 then literal root else NoValue

-- The result tag of a fully applied primitive is known on success, even
-- when its arguments aren't. Crossing the operation needs a separate proof.
prefixResult :: CF.ConstructorFieldFacts -> IntMap PrefixFunction -> IntMap PrefixValue -> IR.CoreExpr -> PrefixValue
prefixResult facts functions values expr =
  let walk env ready term = case term of
        IR.CDouble _ -> ValueDouble
        IR.CBool _ -> ValueBool
        IR.CInt _ -> ValueInt
        IR.CVar n -> valueOf env n
        IR.CLet n _ rhs body ->
          let v = walk env ready rhs
              next = IM.insert (IR.xNameId n) v env
           in seq v (seq next (walk next ready body))
        IR.CCase (IR.CVar n) Nothing _ [IR.CoreAlt _ body] ->
          let next = IS.insert (IR.xNameId n) ready
           in seq next (walk env next body)
        IR.CApp _ _ -> case IR.applications term of
          (IR.CCon c, xs) -> manifestProduct facts env ready c xs
          (IR.CVar n, xs) -> case IM.lookup (IR.xNameId n) functions of
            Just (PrefixFunction ps v) -> if O.sameListLength ps xs then v else NoValue
            Nothing -> NoValue
          (IR.CPrim PIfThenElse, [_, yes, no]) ->
            let y = walk env ready yes
                n = walk env ready no
             in if sameValue y n then y else NoValue
          (IR.CPrim p, xs) ->
            if L.length xs == P.primitiveArity p
              then case p of
                PAddDouble -> ValueDouble
                PSubDouble -> ValueDouble
                PMulDouble -> ValueDouble
                PDivDouble -> ValueDouble
                PSqrtDouble -> ValueDouble
                PIntToDouble -> ValueDouble
                PLtDouble -> ValueBool
                PQuotInt -> ValueInt
                PRemInt -> ValueInt
                _ -> NoValue
              else NoValue
          _ -> NoValue
        _ -> NoValue
   in walk values IS.empty expr

boundedPrefix :: IR.CoreExpr -> Bool
boundedPrefix rhs = IR.remainingSize 192 rhs >= 0 && O.productSlots 64 rhs >= 0

argumentValue :: CF.ConstructorFieldFacts -> IntMap PrefixFunction -> IntMap PrefixValue -> IR.CoreExpr -> PrefixValue
argumentValue facts functions env expr =
  if boundedPrefix expr then prefixResult facts functions env expr else NoValue

-- Both successors of a strict comparison follow successful integer
-- checks. Never move the quotient or remainder across a previous force.
integerSuccess :: IntMap PrefixValue -> IR.CoreExpr -> IntMap PrefixValue
integerSuccess env cond =
  let arg m expr = case expr of
        IR.CVar n -> IM.insert (IR.xNameId n) ValueInt m
        IR.CApp (IR.CApp (IR.CPrim p) x) y -> case p of
          PAddInt -> arg (arg m x) y
          PSubInt -> arg (arg m x) y
          PMulInt -> arg (arg m x) y
          _ -> m
        _ -> m
   in case cond of
        IR.CApp (IR.CApp (IR.CPrim PEqInt) x) y ->
          if IR.remainingSize 24 cond >= 0 then arg (arg env x) y else env
        _ -> env

-- Meet all direct calls, including those in code we cannot analyze. A
-- bare, partial or over-applied occurrence vetoes the entire worker.
prefixCalls :: CF.ConstructorFieldFacts -> IntMap PrefixFunction -> IntMap PrefixValue -> IntMap PrefixSites -> IR.CoreExpr -> IntMap PrefixSites
prefixCalls facts functions values sites expr =
  let record env seen n args =
        let ident = IR.xNameId n
            note entry = seq entry (IM.insert ident entry seen)
            merge ps guard prior =
              let one (arg, old) =
                    let v = argumentValue facts functions env arg
                     in case old of
                          Nothing -> v
                          Just expected -> if sameValue v expected then expected else NoValue
                  vs = L.map one (L.zip args prior)
               in seq (L.foldlStrict (\_ v -> seq v ()) () vs) (note (Calls vs (observeGuard facts ps args guard)))
         in case IM.lookup ident functions of
              Nothing -> seen
              Just (PrefixFunction ps _) ->
                if O.sameListLength ps args
                  then case IM.lookup ident seen of
                    Just Escapes -> seen
                    Just (Calls earlier guard) -> merge ps (Just guard) (L.map Just earlier)
                    Nothing -> merge ps Nothing (L.map (\_ -> Nothing) ps)
                  else note Escapes
      walk seen todo = case todo of
        [] -> seen
        (env, term) : rest ->
          let push args = L.foldlStrict (\stack item -> (env, item) : stack) rest args
              go next more = seq next (walk next more)
           in case term of
                IR.CVar n -> go (record env seen n []) rest
                IR.CApp _ _ -> case IR.applications term of
                  (IR.CPrim PIfThenElse, [test, yes, no]) ->
                    let next = integerSuccess env test
                     in seq next (walk seen ((env, test) : (next, yes) : (next, no) : rest))
                  (IR.CVar n, args) -> go (record env seen n args) (push args)
                  (f, args) -> walk seen ((env, f) : push args)
                IR.CLet n _ rhs body ->
                  let v = argumentValue facts functions env rhs
                      next = if valueKnown v then IM.insert (IR.xNameId n) v env else env
                   in seq next (walk seen ((env, rhs) : (next, body) : rest))
                _ -> walk seen (push (IR.subterms term))
   in walk sites [(values, expr)]

-- Analyze a bounded worker twice. With shared RHS summaries its entry
-- order is visible through aliases, even across a branch. With that order
-- established, leave local binders open until their definition, so we can
-- expose the exact prefix to the existing let/worker lowering.
data PrivatePrefix = PrivatePrefix [XName] EntryDemand

privateEntry ::
  CF.ConstructorFieldFacts ->
  IntMap PrefixFunction ->
  IntMap PrivatePrefix ->
  IntMap PrefixValue ->
  Maybe (XName, Bool) ->
  IntMap EntryDemand ->
  Bool ->
  IR.CoreExpr ->
  (EntryDemand, IntMap [XName])
privateEntry facts functions workers input choice initial expose root =
  let pureValue = EntryDemand [] True
      stop = EntryDemand [] False
      force n = EntryDemand [n] True
      walk env local expr =
        let done d = (d, IM.empty)
            demand e = L.fst (walk env local e)
            value e = prefixResult facts functions env e
            -- A bare operand is itself forced before its tag is checked.
            -- Never pass that check without a proof of the result tag.
            double e = case value e of
              ValueDouble -> demand e
              NoValue -> case e of IR.CVar n -> barrierAfter (var n); _ -> stop
              _ -> stop
            both x y = done (appendDemand (double x) (double y))
            var n = IM.findWithDefault stop (IR.xNameId n) local
            bind n v e = IM.insert (IR.xNameId n) v e
            enter n body =
              let after = bind n pureValue local
               in case walk env after body of
                    (d, out) -> (appendDemand (var n) d, out)
         in case expr of
              IR.CDouble _ -> done pureValue
              IR.CInt _ -> done pureValue
              IR.CBool _ -> done pureValue
              IR.CVar n -> done (var n)
              IR.CLet n _ rhs body ->
                let d = sharedDemand (demand rhs)
                    next = if expose then force n else d
                 in case walk (bind n (value rhs) env) (bind n next local) body of
                      (rest, out) ->
                        if expose
                          then
                            let result = bindDemand n d rest
                                forces = case L.break (IR.eqXName n) (demandNames rest) of
                                  (before, _ : _) -> IM.insert (IR.xNameId n) before out
                                  _ -> out
                             in (result, forces)
                          else done rest
              IR.CCase (IR.CVar n) Nothing _ [IR.CoreAlt pat body] ->
                let blocked = done (barrierAfter (var n))
                 in case pat of
                      XDefaultPattern Nothing -> case enter n body of
                        (d, out) -> (d, out)
                      XConstructorPattern ctor fields -> case valueOf env n of
                        ValueProduct c vs ->
                          if eqString ctor c && O.sameListLength fields vs
                            then
                              let field (values, demands) (opt, v) = case opt of
                                    Nothing -> (values, demands)
                                    Just p -> (bind p v values, bind p pureValue demands)
                               in case L.foldlStrict field (env, bind n pureValue local) (L.zip fields vs) of
                                    (values, demands) -> case walk values demands body of
                                      (d, out) -> (appendDemand (var n) d, out)
                            else blocked
                        _ -> blocked
                      _ -> blocked
              IR.CCase test _ _ _ -> done (barrierAfter (demand test))
              IR.CApp _ _ -> case IR.applications expr of
                (IR.CPrim PIfThenElse, [cond, yes, no]) ->
                  if sameValue ValueBool (value cond)
                    then
                      let bothBranches = branchDemand (demand cond) [demand yes, demand no]
                       in case (cond, choice) of
                            (IR.CVar n, Just (p, flag)) ->
                              if IR.eqXName n p then done (appendDemand (demand cond) (demand (if flag then yes else no))) else done bothBranches
                            _ -> done bothBranches
                    else done (barrierAfter (demand cond))
                (IR.CPrim PAddDouble, [x, y]) -> both x y
                (IR.CPrim PSubDouble, [x, y]) -> both x y
                (IR.CPrim PMulDouble, [x, y]) -> both x y
                (IR.CPrim PLtDouble, [x, y]) -> both x y
                (IR.CPrim PDivDouble, [x, y]) -> both x y
                (IR.CPrim PIntToDouble, [x]) ->
                  if sameValue ValueInt (value x) then done (demand x) else done stop
                (IR.CCon c, args) ->
                  let ready e = case e of
                        IR.CVar p -> demandComplete (var p) && L.null (demandNames (var p))
                        _ -> valueKnown (prefixLiteral facts e)
                   in if O.sameListLength args (CF.declaredStrictBits facts c) && L.all ready args then done pureValue else done stop
                (IR.CVar n, args) -> case IM.lookup (IR.xNameId n) workers of
                  Just (PrivatePrefix ps entry) ->
                    if O.sameListLength ps args
                      then
                        let actual = IM.fromList (L.zip (L.map IR.xNameId ps) args)
                            step acc p = case IM.lookup (IR.xNameId p) actual of
                              Just arg -> appendDemand acc (demand arg)
                              Nothing -> barrierAfter acc
                            result = L.foldlStrict step pureValue (demandNames entry)
                         in done (if demandComplete entry then result else barrierAfter result)
                      else done stop
                  Nothing -> done stop
                _ -> done stop
              _ -> done stop
   in walk input initial root

-- A local can be made strict only after every preceding force has
-- already been emitted. Missing rows (including barriers) block it.
forceLocals :: [IntMap [XName]] -> IntSet -> IR.CoreExpr -> IR.CoreExpr
forceLocals plans ready expr =
  let descend = forceLocals plans
   in case expr of
        IR.CLet n rep rhs body ->
          let clear m = case IM.lookup (IR.xNameId n) m of
                Nothing -> False
                Just before -> L.all (\p -> IS.member (IR.xNameId p) ready) before
              out = if L.all clear plans then forceNames [n] (descend (IS.insert (IR.xNameId n) ready) body) else descend ready body
           in IR.CLet n rep rhs out
        IR.CCase (IR.CVar n) Nothing r [IR.CoreAlt pat body] ->
          IR.CCase (IR.CVar n) Nothing r [IR.CoreAlt pat (descend (IS.insert (IR.xNameId n) ready) body)]
        _ -> expr

forceNames :: [XName] -> IR.CoreExpr -> IR.CoreExpr
forceNames names body = case names of
  [] -> body
  n : rest ->
    let insert = IR.mkSeqCore IR.RepPtr (IR.CVar n) (forceNames rest body)
     in case body of
          IR.CCase (IR.CVar p) Nothing rep [IR.CoreAlt pat arm] ->
            if IR.eqXName n p then IR.CCase (IR.CVar p) Nothing rep [IR.CoreAlt pat (forceNames rest arm)] else insert
          _ -> insert

-- Frames keep the top-level spine off the native stack. Result tags flow
-- forward, actual argument evidence flows backwards from every use, and
-- finally each worker can use the closed summaries of its predecessors.
-- No recursive definitions are candidates. A complete traversal of their
-- uses is nevertheless required for the meet.
data PrefixFrame
  = PrefixLet XName IR.RuntimeRep IR.CoreExpr
  | PrefixRec [(XName, IR.RuntimeRep, IR.CoreExpr)]

privateProductPrefixes :: CF.ConstructorFieldFacts -> IR.CoreExpr -> IR.CoreExpr
privateProductPrefixes facts = privateProductSpine facts (\_ frames leaf -> L.foldlStrict buildPrefix leaf (L.reverse frames))

buildPrefix :: IR.CoreExpr -> PrefixFrame -> IR.CoreExpr
buildPrefix body frame = case frame of
  PrefixLet n r rhs -> IR.CLet n r rhs body
  PrefixRec defs -> IR.CLetRec defs body

privateProductSpine ::
  CF.ConstructorFieldFacts ->
  (IntMap PrefixSites -> [PrefixFrame] -> IR.CoreExpr -> IR.CoreExpr) ->
  IR.CoreExpr ->
  IR.CoreExpr
privateProductSpine facts finish root =
  let pureValue = EntryDemand [] True
      bindings values names vs = L.foldlStrict (\m (n, v) -> IM.insert (IR.xNameId n) v m) values (L.zip names vs)
      -- A final case on a non-variable needs only its scrutinee. Do not
      -- inspect its arms or allocate slots for the continuation.
      spine left slots term =
        if left <= 0 || slots < 0
          then False
          else case term of
            IR.CLam _ _ body -> spine (left - 1) (slots - 1) body
            IR.CLet _ _ rhs body ->
              let budget = IR.remainingSize (left - 1) rhs
               in if budget < 0 then False else spine budget (O.productSlots (slots - 1) rhs) body
            IR.CCase (IR.CApp f arg) _ _ _ -> let test = IR.CApp f arg in IR.remainingSize left test >= 0 && O.productSlots slots test >= 0
            _ -> IR.remainingSize left term >= 0 && O.productSlots slots term >= 0
      register functions values stack expr = case expr of
        IR.CLet n r rhs body ->
          let more = PrefixLet n r rhs : stack
              go fs vs = seq fs (seq vs (register fs vs more body))
              ident = IR.xNameId n
           in if spine 192 64 rhs
                then case IR.lambdas rhs of
                  ([], _) -> case prefixLiteral facts rhs of
                    NoValue -> go functions values
                    v -> go functions (IM.insert ident v values)
                  (ps, inner) ->
                    let result = prefixResult facts functions values inner
                        fn = PrefixFunction ps result
                     in seq fn (go (IM.insert ident fn functions) values)
                else go functions values
        IR.CLetRec defs body -> register functions values (PrefixRec defs : stack) body
        _ ->
          if IM.null functions
            then root
            else
              let scan = prefixCalls facts functions
                  inputs sites frame = case frame of
                    PrefixRec defs -> L.foldlStrict (\m (_, _, rhs) -> scan values m rhs) sites defs
                    PrefixLet n _ rhs ->
                      let ident = IR.xNameId n
                          env = case (IM.lookup ident functions, IM.lookup ident sites) of
                            (Just (PrefixFunction ps _), Just (Calls vs _)) -> bindings values ps vs
                            _ -> values
                       in scan env sites rhs
                  uses = L.foldlStrict inputs (scan values IM.empty expr) stack
                  constants = IM.map (\_ -> pureValue) values
                  specialize (workers, acc) frame = case frame of
                    PrefixRec _ -> (workers, frame : acc)
                    PrefixLet n r rhs ->
                      let ident = IR.xNameId n
                       in case (IM.lookup ident functions, IM.lookup ident uses) of
                            (Just (PrefixFunction ps _), Just (Calls vs guard)) ->
                              let env = bindings values ps vs
                                  params = bindings constants ps (L.map (\p -> EntryDemand [p] True) ps)
                                  inner = L.snd (IR.lambdas rhs)
                                  proof = privateEntry facts functions workers env
                                  summary choice = L.fst (proof choice params False inner)
                                  entry =
                                    sharedDemand
                                      ( case guard of
                                          NoGuard -> summary Nothing
                                          Guard key yes no -> guardDemand yes no (summary (Just (key, True))) (summary (Just (key, False)))
                                      )
                                  order = demandNames entry
                                  ready = L.foldlStrict (\m p -> IM.insert (IR.xNameId p) pureValue m) params order
                                  plan choice = L.snd (proof choice ready True inner)
                                  plans = case guard of
                                    NoGuard -> [plan Nothing]
                                    Guard key _ _ -> [plan (Just (key, True)), plan (Just (key, False))]
                                  rewritten = forceLocals plans IS.empty inner
                                  strict = forceNames order rewritten
                                  output = IR.mkLam (L.fst (IR.lambdasWithRep rhs)) strict
                                  eligible v = case v of ValueProduct _ _ -> True; _ -> False
                                  consumes m e = case e of
                                    IR.CLet p _ v b -> let u = prefixResult facts functions m v in eligible u || consumes (IM.insert (IR.xNameId p) u m) b
                                    _ -> False
                                  next = IM.insert ident (PrivatePrefix ps entry) workers
                                  result = if L.any eligible vs || consumes env inner then PrefixLet n r output else frame
                               in seq (L.length order) (seq (demandComplete entry) (seq next (seq result (next, result : acc))))
                            _ -> (workers, frame : acc)
               in case L.foldlStrict specialize (IM.empty, []) (L.reverse stack) of
                    (_, frames) -> finish uses (L.reverse frames) expr
   in if M.null (CF.declaredFactMap facts) then root else register IM.empty IM.empty [] root

-- A checked, private composition keeps both original functions available.
-- The consumer's first argument must be forced at entry, possibly after
-- earlier unconditional forces of other parameters. Copy the producer into
-- that hole, not into its caller. Thus even a non-atomic actual has exactly
-- one binding, with the original representation and sharing.
data ProductReturn = ProductReturn (IR.CoreExpr -> IR.CoreExpr) String [(XName, IR.RuntimeRep)]

productReturn :: CF.ConstructorFieldFacts -> Map String (Int, Int) -> IR.CoreExpr -> Maybe ProductReturn
productReturn facts families root =
  let walk values ready wrap term = case term of
        IR.CCase s@(IR.CVar n) Nothing _ [IR.CoreAlt pat body] ->
          let next = IS.insert (IR.xNameId n) ready
           in seq next (walk values next (\e -> wrap (IR.CCase s Nothing IR.RepPtr [IR.CoreAlt pat e])) body)
        IR.CLet n r value body ->
          if O.scalarTree value
            then case IR.applications value of
              (IR.CPrim p, _) ->
                let next = IM.insert (IR.xNameId n) (X.primitiveReturnRep p) values
                 in seq next (walk next ready (\e -> wrap (IR.CLet n r value e)) body)
              _ -> Nothing
            else Nothing
        _ -> case IR.applications term of
          (IR.CCon tag, args) -> case M.lookup compareString tag families of
            Just (_, 1) ->
              let strict = CF.declaredStrictBits facts tag
                  field arg = case arg of
                    IR.CVar n ->
                      let key = IR.xNameId n
                       in if IS.member key ready then fmap (\r -> (n, r)) (IM.lookup key values) else Nothing
                    _ -> Nothing
               in if L.not (L.null args) && O.sameListLength args strict && L.all (\b -> b) strict
                    then case L.mapM field args of
                      Just fields ->
                        if IS.size (IS.fromList (L.map (\(n, _) -> IR.xNameId n) fields)) == L.length fields
                          then Just (ProductReturn wrap tag fields)
                          else Nothing
                      Nothing -> Nothing
                    else Nothing
            _ -> Nothing
          _ -> Nothing
   in walk IM.empty IS.empty (\e -> e) root

-- Eliminate only a case on the already forced value. In particular a
-- default case on another variable is still a sequence point. A residual
-- use (including a capture or a different tag) vetoes the entire plan.
productProjection :: XName -> String -> [IR.CoreExpr] -> IR.CoreExpr -> IR.CoreExpr
productProjection target tag args root =
  let con = IR.mkApp (IR.CCon tag) args
      walk term = case term of
        IR.CLam _ _ _ -> term
        IR.CCase (IR.CVar n) Nothing _ alts@[_] ->
          if IR.eqXName target n
            then case O.selectKnownConstructorCoreWithMbBlocked IS.empty con tag args Nothing alts of
              Just (body, _) -> walk body
              Nothing -> term
            else IR.mapCoreChildren walk term
        _ -> IR.mapCoreChildren walk term
   in walk root

-- Share one field-taking worker across repeated calls to the same
-- first-argument projection. Count the calls, not arbitrary occurrences
-- of the parameter. Never clone a callee into each call site.
sharedProjection ::
  IntMap IR.CoreExpr ->
  Int ->
  XName ->
  String ->
  [(XName, IR.RuntimeRep)] ->
  IR.CoreExpr ->
  Maybe (IR.CoreExpr, XName -> IR.CoreExpr)
sharedProjection workers producerId target tag fields root =
  let args = L.map (\(n, _) -> IR.CVar n) fields
      projected = productProjection target tag args root
      call t = case IR.applications t of
        (IR.CVar f, IR.CVar x : more) -> if IR.eqXName x target then Just (f, more) else Nothing
        _ -> Nothing
      scan seen term = case term of
        IR.CLam _ _ _ -> seen
        IR.CApp _ _ -> case call term of
          Just site@(_, more) -> L.foldlStrict scan (site : seen) more
          Nothing -> case IR.applications term of
            (h, xs) -> L.foldlStrict scan (scan seen h) xs
        _ -> L.foldlStrict scan seen (IR.subterms term)
      replace fresh term = case term of
        IR.CLam _ _ _ -> term
        IR.CApp _ _ -> case call term of
          Just (_, more) -> IR.mkApp (IR.CVar fresh) (L.append (L.map (replace fresh) more) args)
          Nothing -> case IR.applications term of
            (h, xs) -> IR.mkApp (replace fresh h) (L.map (replace fresh) xs)
        _ -> IR.mapCoreChildren (replace fresh) term
   in case scan [] projected of
        -- The field parameters reuse the producer's local names until
        -- copyProduct. A copy of the producer would shadow them.
        sites@((f, _) : _ : _) ->
          if IR.xNameId f == producerId
            then Nothing
            else case IM.lookup (IR.xNameId f) workers of
              Just rhs -> case IR.lambdasWithRep rhs of
                ((param, _) : rest, body) ->
                  -- Removing a case in function position can extend an
                  -- application. Check every resulting spine before moving
                  -- the fields past the remaining arguments.
                  let matches (g, more) = IR.eqXName f g && O.sameListLength more rest
                      used = productProjection param tag args body
                      forced = L.foldr (IR.mkSeqCore IR.RepPtr) used args
                   in if L.all matches sites && O.occurrences 1 param used == 0
                        then Just (IR.mkLam (L.append rest fields) forced, \fresh -> replace fresh projected)
                        else Nothing
                _ -> Nothing
              Nothing -> Nothing
        _ -> Nothing

-- The first case either dispatches directly to an existing product
-- receiver or forces a shared value before any of its projections.
data ProductUse = TailProduct IR.CoreExpr | SharedProduct IR.CoreExpr (XName -> IR.CoreExpr)

productUse ::
  IntMap IR.CoreExpr -> Int -> XName -> IR.CoreExpr -> [(XName, IR.RuntimeRep)] -> ProductReturn -> Maybe ProductUse
productUse workers producerId consumer rhs inputs (ProductReturn wrap tag fields) =
  let args = L.map (\(n, _) -> IR.CVar n) fields
      inspect target rest before term = case term of
        IR.CCase (IR.CVar n) Nothing r [IR.CoreAlt pat body] ->
          let build e = IR.mkLam (L.append rest inputs) (before (wrap e))
           in case pat of
                XConstructorPattern ctor slots ->
                  if L.null rest && IR.eqXName target n && eqString tag ctor && O.sameListLength slots fields && O.occurrences 1 n body == 0
                    then Just (TailProduct (build (IR.CApp (IR.CVar consumer) (IR.mkApp (IR.CCon tag) args))))
                    else Nothing
                XDefaultPattern Nothing ->
                  if IR.eqXName target n
                    then case sharedProjection workers producerId n tag fields body of
                      Just (helper, forward) ->
                        let result fresh = build (forward fresh)
                         in Just (SharedProduct helper result)
                      Nothing -> Nothing
                    else
                      if L.any (\(p, _) -> IR.eqXName p n) rest
                        then inspect target rest (\e -> before (IR.mkSeqCore r (IR.CVar n) e)) body
                        else Nothing
                _ -> Nothing
        _ -> Nothing
   in case IR.lambdasWithRep rhs of
        ((target, _) : rest, body) -> inspect target rest (\e -> e) body
        _ -> Nothing

-- Supply is the continuation of static-recursion specialization. Charge
-- all pattern slots (including wildcards) before each copy. New names
-- have no source origins. A rejected plan commits neither copy nor seed.
data Fusion = Fusion !Int !Int !(IntMap (IntMap (Maybe XName))) [PrefixFrame]

copyProduct :: Int -> Int -> [PrefixFrame] -> IR.CoreExpr -> Maybe (XName, Int, Int, [PrefixFrame])
copyProduct seed fuel stack rhs =
  let left = IR.remainingSize (fuel - 1) rhs
      slots = O.productSlots 64 rhs
   in if left < 0 || IR.remainingSize 192 rhs < 0 || slots < 0 || seed > 9223372036854775807 - (65 - slots)
        then Nothing
        else case O.runFresh O.freshName seed of
          (n, next) -> case O.copyIntAt IM.empty rhs next of
            (value, end) -> Just (n, end, left, PrefixLet n IR.RepPtr value : stack)

-- Only try actual edges, once per pair in lexical order. Both heads
-- passed the all-uses saturation check in prefixCalls. No hint, raw
-- identity order, erased representation or free-variable heuristic
-- participates in the decision.
fuseProducts :: CF.ConstructorFieldFacts -> Map String (Int, Int) -> Int -> IntMap PrefixSites -> [PrefixFrame] -> IR.CoreExpr -> IR.CoreExpr
fuseProducts facts families start uses frames leaf =
  let register env frame = case frame of
        PrefixLet n _ rhs@(IR.CLam _ _ _) -> case IM.lookup (IR.xNameId n) uses of
          Just (Calls _ _) -> if boundedPrefix rhs then IM.insert (IR.xNameId n) rhs env else env
          _ -> env
        _ -> env
      workers = L.foldlStrict register IM.empty frames
      attempt f g seed fuel stack = do
        producer <- IM.lookup g workers
        consumer <- IM.lookup (IR.xNameId f) workers
        if IR.remainingSize 64 producer < 0
          then Nothing
          else case IR.lambdasWithRep producer of
            (inputs, body) -> do
              product <- productReturn facts families body
              plan <- productUse workers g f consumer inputs product
              case plan of
                TailProduct value -> copyProduct seed fuel stack value
                SharedProduct helper forward -> case copyProduct seed fuel stack helper of
                  Nothing -> Nothing
                  Just (name, next, left, more) ->
                    let value = forward name
                     in case IR.lambdas consumer of
                          (target : _, _) -> if IR.remainingSize 192 value >= 0 && O.occurrences 1 target value == 0 then copyProduct next left more value else Nothing
                          _ -> Nothing
      propose state@(Fusion seed fuel plans stack) f g =
        let key = IR.xNameId f
            row = IM.findWithDefault IM.empty key plans
            save name end left more =
              let updated = IM.insert g name row
               in seq updated (Fusion end left (IM.insert key updated plans) more)
         in if fuel <= 0 || IM.member g row || L.not (IM.member key workers && IM.member g workers)
              then state
              else case attempt f g seed fuel stack of
                Nothing -> save Nothing seed fuel stack
                Just (n, after, remaining, acc) -> save (Just n) after remaining acc
      scan state term = case term of
        IR.CApp (IR.CVar f) a@(IR.CApp _ _) -> case IR.applications a of
          (IR.CVar g, _) -> scan (propose state f (IR.xNameId g)) a
          _ -> scan state a
        _ -> L.foldlStrict scan state (IR.subterms term)
      rewrite plans term = case term of
        IR.CApp _ _ -> case IR.applications term of
          (h, args) ->
            let visit = rewrite plans
                original = IR.mkApp (visit h) (L.map visit args)
             in case (h, args) of
                  (IR.CVar f, arg : more) -> case IM.lookup (IR.xNameId f) plans of
                    Just row -> case IR.applications arg of
                      (IR.CVar g, inputs) -> case IM.lookup (IR.xNameId g) row of
                        Just (Just n) -> IR.mkApp (IR.CVar n) (L.map visit (L.append more inputs))
                        _ -> original
                      _ -> original
                    _ -> original
                  _ -> original
        _ -> IR.mapCoreChildren (rewrite plans) term
      visit state term =
        if IR.remainingSize 256 term < 0
          then (state, term)
          else case scan state term of
            result@(Fusion _ _ plans _) -> (result, if IM.null plans then term else rewrite plans term)
      push (Fusion seed fuel plans stack) frame = Fusion seed fuel plans (frame : stack)
      process state frame = case frame of
        PrefixLet n r rhs -> case visit state rhs of
          (next, value) -> push next (PrefixLet n r value)
        _ -> push state frame
      initial = Fusion start 512 IM.empty []
   in case visit (L.foldlStrict process initial frames) leaf of
        (Fusion _ _ _ stack, result) -> L.foldlStrict buildPrefix result stack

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
                          else propagate next index pending (\updates -> M.union IR.compareXName updates next)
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
    DemandLeaf _ [] -> sequenceNames seen rest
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
      let left = demandSequence first
       in seq left (indexedDemand (DemandAppend left (demandSequence next)) (demandComplete next))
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
letBodyDemandsWith staticWhnf families direct fs term =
  let peel acc expr = case expr of
        IR.CLet binder _ rhs body -> peel ((binder, rhs) : acc) body
        _ ->
          let baseDemand = entryDemandWith staticWhnf families direct fs M.empty expr
              base = seq baseDemand (LetDemands baseDemand Nothing)
           in L.foldlStrict
                ( \rest (binder, rhs) ->
                    let entry = case rest of LetDemands demand _ -> demand
                        bound = bindDemand binder (entryDemandWith staticWhnf families direct fs M.empty rhs) entry
                     in seq bound (LetDemands bound (Just rest))
                )
                base
                acc
   in case term of
        IR.CLet binder _ rhs body ->
          let rest = peel [] body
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

-- Structured summary for a CJoin/CJoinRec body: outer free demands resolved
-- at the join definition site (immune to body shadowing) interleaved with
-- join parameter slots, plus a completion flag (False = hits barrier/diverges).
data JoinStep = JOuter XName | JParam !Int

data JoinSummary = JoinSummary [JoinStep] !Bool

joinSentinelBase :: Int
joinSentinelBase = 0 - 1073741824

joinSentinel :: Int -> Int -> XName
joinSentinel base k = XName (base - k) ""

joinStepOf :: Int -> Int -> XName -> JoinStep
joinStepOf base arity name@(XName i _) =
  if i <= base && i > base - arity then JParam (base - i) else JOuter name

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
  isCompleteEntry :: d -> Bool
  entryNames :: d -> [XName]
  entryCalls :: d -> Set XName
  withCalls :: Set XName -> d -> d

instance DemandOperations EntryDemand where
  plainEntry = EntryDemand
  shareEntry = sharedDemand
  barrierEntry = barrierAfter
  appendEntry = appendDemand
  branchEntry = branchDemand
  calledEntry _ demand = demand
  isCompleteEntry = demandComplete
  entryNames = demandNames
  entryCalls _ = S.empty
  withCalls _ demand = demand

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
  isCompleteEntry value = demandComplete (observedValue value)
  entryNames value = demandNames (observedValue value)
  entryCalls = observedCalls
  withCalls calls value =
    if S.null calls
      then value
      else ObservedDemand (observedValue value) (S.union IR.compareXName calls (observedCalls value))

data AnalysisJoin = AnalysisJoin JoinSummary (Set XName)

barrierAnalysisJoin :: AnalysisJoin
barrierAnalysisJoin = AnalysisJoin (JoinSummary [] False) S.empty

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
  entryDemandJoinSummaryWithFacts ctorFacts staticWhnf families direct fs joinSentinelBase IM.empty local expression

entryDemandJoinWith :: forall d. (DemandOperations d) => IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> IntMap [Int] -> Map XName d -> IR.CoreExpr -> d
entryDemandJoinWith = entryDemandJoinWithFacts CF.emptyFacts

-- Strict O(1)-push lexical environment for demand traversal.
-- Preserves exact Bootstrap.Map key evaluation order: empty inserts only force
-- the outer XName (LocalEnvOne); non-empty initial maps stay in LocalEnvMap;
-- 2+ bindings from empty buffer up to 64 keys in an O(1)-push spine and carry
-- each full chunk into a binary-ranked list of lazy IntMap blocks (newest-first,
-- left-biased IM.union) for O(log N) stack depth and O(N log N) worst-case work.
data LocalBlocks a
  = LocalBlocksEmpty
  | LocalBlocksCons !Int (IntMap a) (LocalBlocks a)

data LocalEnv a
  = LocalEnvEmpty
  | LocalEnvOne XName a
  | LocalEnvMap (Map XName a)
  | LocalEnvBlocks (LocalBlocks a)
  | LocalEnvBind !Int !Int a (LocalEnv a)

emptyLocalEnv :: forall a. LocalEnv a
emptyLocalEnv = LocalEnvEmpty

emptyLocalEnvBlocks :: forall a. LocalEnv a
emptyLocalEnvBlocks = LocalEnvBlocks LocalBlocksEmpty

localEnvFromMap :: forall a. Map XName a -> LocalEnv a
localEnvFromMap m =
  if M.null m
    then LocalEnvEmpty
    else LocalEnvMap m

dropLocalChunk :: forall a. LocalEnv a -> LocalBlocks a
dropLocalChunk env = case env of
  LocalEnvBlocks blocks -> blocks
  LocalEnvBind _ _ _ parent -> dropLocalChunk parent
  _ -> LocalBlocksEmpty

chunkToIntMap :: forall a. LocalEnv a -> IntMap a
chunkToIntMap env =
  let go acc cur = case cur of
        LocalEnvBind _ k v parent ->
          let next = if IM.member k acc then acc else IM.insert k v acc
           in seq next (go next parent)
        _ -> acc
   in go IM.empty env

pushLocalBlock :: forall a. Int -> IntMap a -> LocalBlocks a -> LocalBlocks a
pushLocalBlock rank block blocks =
  seq
    rank
    ( case blocks of
        LocalBlocksCons existingRank existingBlock rest ->
          if existingRank == rank
            then pushLocalBlock (rank + 1) (IM.union block existingBlock) rest
            else LocalBlocksCons rank block blocks
        LocalBlocksEmpty -> LocalBlocksCons rank block blocks
    )

insertLocalEnv :: forall a. XName -> a -> LocalEnv a -> LocalEnv a
insertLocalEnv name val env = case env of
  LocalEnvEmpty -> seq name (LocalEnvOne name val)
  LocalEnvOne prevName prevVal ->
    let curId = IR.xNameId name
        prevId = IR.xNameId prevName
     in seq
          curId
          ( seq
              prevId
              ( if curId == prevId
                  then LocalEnvBind 1 curId val emptyLocalEnvBlocks
                  else
                    let first = LocalEnvBind 1 prevId prevVal emptyLocalEnvBlocks
                     in seq first (LocalEnvBind 2 curId val first)
              )
          )
  LocalEnvMap m ->
    let next = M.insert IR.compareXName name val m
     in seq next (LocalEnvMap next)
  LocalEnvBlocks _ ->
    let curId = IR.xNameId name
     in seq curId (LocalEnvBind 1 curId val env)
  LocalEnvBind d _ _ _ ->
    let curId = IR.xNameId name
        nextDepth = d + 1
        bound = seq curId (seq nextDepth (LocalEnvBind nextDepth curId val env))
     in seq
          bound
          ( if nextDepth >= 64
              then
                let nextBlocks = pushLocalBlock 0 (chunkToIntMap bound) (dropLocalChunk bound)
                 in seq nextBlocks (LocalEnvBlocks nextBlocks)
              else bound
          )

lookupLocalBlocks :: forall a. Int -> LocalBlocks a -> Maybe a
lookupLocalBlocks target blocks = case blocks of
  LocalBlocksEmpty -> Nothing
  LocalBlocksCons _ m rest -> case IM.lookup target m of
    Just v -> Just v
    Nothing -> lookupLocalBlocks target rest

lookupLocalEnvId :: forall a. Int -> LocalEnv a -> Maybe a
lookupLocalEnvId targetId env = case env of
  LocalEnvBlocks blocks -> lookupLocalBlocks targetId blocks
  LocalEnvBind _ k v parent ->
    if k == targetId then Just v else lookupLocalEnvId targetId parent
  _ -> Nothing

lookupLocalEnv :: forall a. XName -> LocalEnv a -> Maybe a
lookupLocalEnv target env = case env of
  LocalEnvEmpty -> Nothing
  LocalEnvOne prevName prevVal ->
    if IR.compareXName target prevName == 0 then Just prevVal else Nothing
  LocalEnvMap m -> M.lookup IR.compareXName target m
  _ ->
    let targetId = IR.xNameId target
     in seq targetId (lookupLocalEnvId targetId env)

memberLocalEnv :: forall a. XName -> LocalEnv a -> Bool
memberLocalEnv target env = case lookupLocalEnv target env of
  Just _ -> True
  Nothing -> False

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

bindLocalBarrier :: forall d. d -> LocalEnv d -> [Maybe XName] -> LocalEnv d
bindLocalBarrier barrierVal acc remaining =
  seq
    acc
    ( case remaining of
        [] -> acc
        fopt : restFields ->
          let nextAcc =
                case fopt of
                  Just n -> insertLocalEnv n barrierVal acc
                  Nothing -> acc
           in bindLocalBarrier barrierVal nextAcc restFields
    )

bindLocalDeclared :: forall d. d -> d -> LocalEnv d -> [Bool] -> [Maybe XName] -> LocalEnv d
bindLocalDeclared whnfVal barrierVal acc bits remaining =
  seq
    acc
    ( case remaining of
        [] -> acc
        fopt : restFields ->
          case bits of
            b : restBits ->
              let nextAcc =
                    case fopt of
                      Just n -> insertLocalEnv n (if b then whnfVal else barrierVal) acc
                      Nothing -> acc
               in bindLocalDeclared whnfVal barrierVal nextAcc restBits restFields
            [] -> bindLocalBarrier barrierVal acc remaining
    )

entryDemandJoinWithFacts :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> IntMap [Int] -> Map XName d -> IR.CoreExpr -> d
entryDemandJoinWithFacts ctorFacts staticWhnf families direct fs joinStrict local expression =
  let joinMap = IM.map (\order -> AnalysisJoin (JoinSummary (L.map JParam order) False) S.empty) joinStrict
   in entryDemandJoinSummaryWithLocal ctorFacts staticWhnf families direct fs joinSentinelBase joinMap (localEnvFromMap local) expression

runJoinRounds :: forall a. Bool -> IntMap a -> a -> [(XName, [(IR.RuntimeRep, XName)], IR.CoreExpr)] -> (IntMap a -> (XName, [(IR.RuntimeRep, XName)], IR.CoreExpr) -> a) -> IntMap a
runJoinRounds isRec outerJoins bottom defs evalOne =
  let roundWith env =
        L.foldlStrict
          (\m def@(j, _, _) -> let next = IM.insert (IR.xNameId j) (evalOne env def) m in seq next next)
          env
          defs
   in if isRec
        then roundWith (roundWith (L.foldlStrict (\m (j, _, _) -> IM.insert (IR.xNameId j) bottom m) outerJoins defs))
        else roundWith outerJoins

summarizeAnalysisJoins :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Int -> IntMap AnalysisJoin -> LocalEnv d -> IR.JoinKind -> Bool -> [(XName, [(IR.RuntimeRep, XName)], IR.CoreExpr)] -> IntMap AnalysisJoin
summarizeAnalysisJoins ctorFacts staticWhnf families direct fs sentinelBase outerJoins local kind isRec defs =
  if L.not (IR.eqJoinKind kind IR.JoinPure)
    then L.foldlStrict (\m (j, _, _) -> IM.insert (IR.xNameId j) barrierAnalysisJoin m) outerJoins defs
    else
      runJoinRounds
        isRec
        outerJoins
        barrierAnalysisJoin
        defs
        ( \joinEnv (_, ps, rhs) ->
            let arity = L.length ps
                nextBase = sentinelBase - arity
                bindParam (env, whnf, idx) (_, p) =
                  let env' = insertLocalEnv p (plainEntry [joinSentinel sentinelBase idx] True) env
                      whnf' = IS.delete (IR.xNameId p) whnf
                      idx' = idx + 1
                   in seq env' (seq whnf' (seq idx' (env', whnf', idx')))
                (rhsLocal, rhsWhnf, _) = L.foldlStrict bindParam (local, staticWhnf, 0) ps
                rhsJoins = if IM.null joinEnv then joinEnv else L.foldlStrict (\m (_, p) -> IM.delete (IR.xNameId p) m) joinEnv ps
                res = entryDemandJoinSummaryWithLocal ctorFacts rhsWhnf families direct fs nextBase rhsJoins rhsLocal rhs
             in AnalysisJoin (JoinSummary (L.map (joinStepOf sentinelBase arity) (entryNames res)) (isCompleteEntry res)) (entryCalls res)
        )

expandAnalysisJoin :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Int -> LocalEnv d -> [IR.CoreExpr] -> AnalysisJoin -> d
expandAnalysisJoin ctorFacts staticWhnf families direct fs sentinelBase local arguments (AnalysisJoin (JoinSummary steps complete) calls) =
  let step acc item =
        if L.not (isCompleteEntry acc)
          then acc
          else case item of
            JOuter name -> appendEntry acc (plainEntry [name] True)
            JParam idx -> case L.at idx arguments of
              Just arg -> appendEntry acc (entryDemandJoinSummaryWithLocal ctorFacts staticWhnf families direct fs sentinelBase IM.empty local arg)
              Nothing -> barrierEntry acc
      withObserved = withCalls calls (L.foldlStrict step (plainEntry [] True) steps)
   in if complete then withObserved else barrierEntry withObserved

entryDemandJoinSummaryWithFacts :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Int -> IntMap AnalysisJoin -> Map XName d -> IR.CoreExpr -> d
entryDemandJoinSummaryWithFacts ctorFacts staticWhnf families direct fs sentinelBase initJoins initLocal rootExpr =
  entryDemandJoinSummaryWithLocal ctorFacts staticWhnf families direct fs sentinelBase initJoins (localEnvFromMap initLocal) rootExpr

entryDemandJoinSummaryWithLocal :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Int -> IntMap AnalysisJoin -> LocalEnv d -> IR.CoreExpr -> d
entryDemandJoinSummaryWithLocal ctorFacts staticWhnf families direct fs sentinelBase initJoins initLocal rootExpr =
  walk (plainEntry [] True) initJoins initLocal rootExpr
  where
    sub = entryDemandJoinSummaryWithLocal ctorFacts staticWhnf families direct fs sentinelBase
    walk acc joinMap local expression =
      seq
        acc
        ( if L.not (isCompleteEntry acc)
            then acc
            else case expression of
              IR.CVar name ->
                appendEntry
                  acc
                  ( case lookupLocalEnv name local of
                      Just demand -> demand
                      Nothing ->
                        if M.member IR.compareXName name fs || IS.member (IR.xNameId name) staticWhnf
                          then plainEntry [] True
                          else plainEntry [name] True
                  )
              IR.CInt _ -> acc
              IR.CDouble _ -> acc
              IR.CBool _ -> acc
              IR.CString _ -> acc
              IR.CPrim _ -> acc
              IR.CCon _ -> acc
              IR.CLam _ _ _ -> acc
              IR.CLet name _ rhs body ->
                -- Lazy shared summaries preserve aliases without reanalyzing a closed
                -- RHS at each use or visiting an unused binding.
                let nextJoin = if IM.null joinMap then joinMap else IM.delete (IR.xNameId name) joinMap
                    nextLocal =
                      insertLocalEnv
                        name
                        (shareEntry (sub IM.empty local rhs))
                        local
                 in seq nextJoin (seq nextLocal (walk acc nextJoin nextLocal body))
              IR.CLetRec bindings body ->
                let nextJoin = if IM.null joinMap then joinMap else L.foldlStrict (\m (name, _, _) -> IM.delete (IR.xNameId name) m) joinMap bindings
                    barrierVal = plainEntry [] False
                    nextLocal = L.foldlStrict (\m (name, _, _) -> insertLocalEnv name barrierVal m) local bindings
                 in seq nextJoin (seq nextLocal (walk acc nextJoin nextLocal body))
              IR.CJoin kind j ps rhs body ->
                let nextJoin = summarizeAnalysisJoins ctorFacts staticWhnf families direct fs sentinelBase joinMap local kind False [(j, ps, rhs)]
                 in seq
                      nextJoin
                      ( if IR.eqJoinKind kind IR.JoinPure
                          then walk acc nextJoin local body
                          else barrierEntry (appendEntry acc (sub nextJoin local body))
                      )
              IR.CJoinRec kind defs body ->
                let nextJoin = summarizeAnalysisJoins ctorFacts staticWhnf families direct fs sentinelBase joinMap local kind True defs
                 in seq
                      nextJoin
                      ( if IR.eqJoinKind kind IR.JoinPure
                          then walk acc nextJoin local body
                          else barrierEntry (appendEntry acc (sub nextJoin local body))
                      )
              IR.CJump j args ->
                appendEntry
                  acc
                  ( case IM.lookup (IR.xNameId j) joinMap of
                      Just summary -> expandAnalysisJoin ctorFacts staticWhnf families direct fs sentinelBase local args summary
                      Nothing -> plainEntry [] False
                  )
              IR.CCase subject mb _ alternatives ->
                case IR.isSeqCore expression of
                  Just (first, second) ->
                    let acc1 = appendEntry acc (sub IM.empty local first)
                     in seq acc1 (walk acc1 joinMap local second)
                  Nothing ->
                    case alternatives of
                      [] -> barrierEntry (appendEntry acc (sub IM.empty local subject))
                      [IR.CoreAlt (XDefaultPattern optional) body] ->
                        let acc1 = appendEntry acc (sub IM.empty local subject)
                            join1 = if IM.null joinMap then joinMap else case mb of Nothing -> joinMap; Just n -> IM.delete (IR.xNameId n) joinMap
                            join2 = if IM.null join1 then join1 else case optional of Nothing -> join1; Just n -> IM.delete (IR.xNameId n) join1
                            local1 = case mb of Nothing -> local; Just n -> insertLocalEnv n (plainEntry [] True) local
                            local2 = case optional of Nothing -> local1; Just n -> insertLocalEnv n (plainEntry [] True) local1
                         in seq acc1 (seq join2 (seq local2 (walk acc1 join2 local2 body)))
                      _ ->
                        let headDemand = appendEntry acc (sub IM.empty local subject)
                            join1 = if IM.null joinMap then joinMap else case mb of Nothing -> joinMap; Just n -> IM.delete (IR.xNameId n) joinMap
                            local1 = case mb of Nothing -> local; Just n -> insertLocalEnv n (plainEntry [] True) local
                            branchOf (IR.CoreAlt pat body) =
                              let branchJoin = if IM.null join1 then join1 else L.foldlStrict (\m n -> IM.delete (IR.xNameId n) m) join1 (IR.patternNames pat)
                                  branchLocal = case pat of
                                    XConstructorPattern cname fields ->
                                      let declMap = CF.declaredFactMap ctorFacts
                                       in if M.null declMap
                                            then bindLocalBarrier (plainEntry [] False) local1 fields
                                            else bindLocalDeclared (plainEntry [] True) (plainEntry [] False) local1 (M.findWithDefault compareString [] cname declMap) fields
                                    XDefaultPattern (Just n) -> insertLocalEnv n (plainEntry [] True) local1
                                    XDefaultPattern Nothing -> local1
                               in sub branchJoin branchLocal body
                         in if isExhaustiveCase families alternatives
                              then branchEntry headDemand (L.map branchOf alternatives)
                              else barrierEntry headDemand
              IR.CApp _ _ ->
                case IR.applications expression of
                  (IR.CPrim PSeq, [first, rest]) ->
                    let acc1 = appendEntry acc (sub IM.empty local first)
                     in seq acc1 (walk acc1 joinMap local rest)
                  _ -> appendEntry acc (entryApplicationJoinSummaryWithLocal ctorFacts staticWhnf families direct fs sentinelBase joinMap local expression)
              IR.CHole _ -> barrierEntry acc
        )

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
entryApplicationJoinWithFacts ctorFacts staticWhnf families direct fs joinStrict local expression =
  let joinMap = IM.map (\order -> AnalysisJoin (JoinSummary (L.map JParam order) False) S.empty) joinStrict
   in entryApplicationJoinSummaryWithFacts ctorFacts staticWhnf families direct fs joinSentinelBase joinMap local expression

entryApplicationJoinSummaryWithFacts :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Int -> IntMap AnalysisJoin -> Map XName d -> IR.CoreExpr -> d
entryApplicationJoinSummaryWithFacts ctorFacts staticWhnf families direct fs sentinelBase joinMap local expression =
  entryApplicationJoinSummaryWithLocal ctorFacts staticWhnf families direct fs sentinelBase joinMap (localEnvFromMap local) expression

entryApplicationJoinSummaryWithLocal :: forall d. (DemandOperations d) => CF.ConstructorFieldFacts -> IntSet -> Map String (Int, Int) -> IntMap (Int, [Int]) -> Map XName WorkerFunction -> Int -> IntMap AnalysisJoin -> LocalEnv d -> IR.CoreExpr -> d
entryApplicationJoinSummaryWithLocal ctorFacts staticWhnf families direct fs sentinelBase joinMap local expression =
  let evalArg = entryDemandJoinSummaryWithLocal ctorFacts staticWhnf families direct fs sentinelBase IM.empty local
      evalTail = entryDemandJoinSummaryWithLocal ctorFacts staticWhnf families direct fs sentinelBase joinMap local
   in case IR.applications expression of
        (IR.CPrim PIfThenElse, [condition, yes, no]) ->
          branchEntry (evalArg condition) [evalTail yes, evalTail no]
        (IR.CPrim PSeq, [first, rest]) ->
          appendEntry (evalArg first) (evalTail rest)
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
                      let demand = L.foldlStrict (\a arg -> appendEntry a (evalArg arg)) (plainEntry [] True) arguments
                       in if entryTotalPrimitive p then demand else barrierEntry demand
        (IR.CCon name, arguments) -> plainEntry [] True
        (IR.CVar name, arguments) -> case M.lookup IR.compareXName name fs of
          Just function ->
            if L.length arguments < L.length (parameters function)
              then plainEntry [] True
              else
                if L.length arguments /= L.length (parameters function)
                  then plainEntry [] False
                  else
                    let argByParam = IM.fromList (L.zip (L.map IR.xNameId (parameters function)) arguments)
                        step a selected =
                          case IM.lookup (IR.xNameId selected) argByParam of
                            Just arg -> appendEntry a (evalArg arg)
                            Nothing ->
                              if L.elem IR.eqXName selected (captures function)
                                then appendEntry a (evalArg (IR.CVar selected))
                                else barrierEntry a
                        res = L.foldlStrict step (plainEntry [] True) (entryOrder function)
                     in calledEntry name (if demandComplete (entrySummary function) then res else barrierEntry res)
          Nothing ->
            if IM.null direct || memberLocalEnv name local
              then barrierEntry (evalArg (IR.CVar name))
              else case IM.lookup (IR.xNameId name) direct of
                Just (arity, order) ->
                  if arity <= 0
                    then barrierEntry (evalArg (IR.CVar name))
                    else
                      if L.length arguments < arity
                        then plainEntry [] True
                        else
                          let step a idx =
                                if idx < 0 || idx >= arity
                                  then barrierEntry a
                                  else case L.at idx arguments of
                                    Just arg -> appendEntry a (evalArg arg)
                                    Nothing -> barrierEntry a
                           in barrierEntry (L.foldlStrict step (plainEntry [] True) order)
                Nothing -> barrierEntry (evalArg (IR.CVar name))
        (function, arguments) -> barrierEntry (evalArg function)
