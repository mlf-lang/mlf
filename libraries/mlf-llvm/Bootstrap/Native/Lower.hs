-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Lower where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Build as ABI
import qualified Bootstrap.LLVM.Codegen as CG
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG.Object as Obj
import Bootstrap.Native.Builder
import qualified Bootstrap.Native.Case as Case
import Bootstrap.Native.Closure
import qualified Bootstrap.Native.Effects as E
import qualified Bootstrap.Native.Entry as Entry
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import Bootstrap.Native.Prepare
import qualified Bootstrap.Native.Primitive as P
import qualified Bootstrap.Native.Results as Parts
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Workers as W
import qualified Bootstrap.Primitive as Prim
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- A tail expression terminates its block. An expression used in a demand
-- context can instead transfer the result to a typed continuation block.
data Exit = Return | ReturnParts XName Parts.Shape | Continue Int | StateResult StateDepth Exit | DirectResult Exit | IOAction (Maybe Int) Exit

data StateDepth = StateEntry | StateFrame Int LowValue

finish :: Exit -> LowValue -> Build Supply ()
finish dest value = case dest of
  Return -> close (LRet [value])
  ReturnParts _ _ -> failure "boxed return in a private result worker"
  Continue k -> jump k [value]
  StateResult _ outer -> finish outer value
  DirectResult outer -> finish outer value
  IOAction _ outer -> finish outer value

invoke :: Exit -> String -> [LowValue] -> Build Supply ()
invoke dest name args =
  let target = LSymbol name
      actual = L.map boxed args
   in case dest of
        Return -> close (LTail target actual)
        _ -> do
          v <- call LGc target actual
          finish dest v

-- A closure is suspended until the current function is consumed. Never
-- carry an SSA id or a local join label across a function boundary.
callback :: Context -> [XName] -> Maybe XName -> IR.CoreExpr -> Build Supply String
callback = callbackWith Return []

-- Intern short straight-line callback bodies by a prefix code. The key
-- includes the calling convention and every captured WHNF guarantee.
-- Local identities become slots, while global and closed worker references
-- retain their unit-local ids. A worker with implicit captures, a binder,
-- or unsupported syntax makes the whole callback ineligible.
callbackKey :: Context -> [Int] -> [XName] -> Maybe XName -> IR.CoreExpr -> Maybe [Int]
callbackKey ctx@(Context _ _ _ _ _ _ facts _) strict names param body =
  let width = L.length names
      count = width + (if L.isJust param then 1 else 0)
      slots = case param of
        Just x -> L.append names [x]
        Nothing -> names
      position n i rest = case rest of
        [] -> Nothing
        x : xs -> if nameId x == n then Just i else position n (i + 1) xs
      visit budget fields pending = case pending of
        [] -> Just fields
        x : xs ->
          if budget == 0
            then Nothing
            else
              let more key = visit (budget - 1) key xs
                  atom kind value = more (value : kind : fields)
               in case x of
                    IR.CApp f a -> visit (budget - 1) (0 : fields) (f : a : xs)
                    IR.CInt n -> atom 1 n
                    IR.CPrim p -> atom 2 (Prim.primitiveCode p)
                    IR.CBool b -> atom 3 (if b then 1 else 0)
                    IR.CDouble d -> atom 4 (doubleToBits d)
                    IR.CVar n ->
                      let id = nameId n
                       in case position id 0 slots of
                            Just slot ->
                              if IM.member id (WW.cgfStrictWrappers facts) || L.isJust (worker ctx n)
                                then Nothing
                                else atom 5 slot
                            Nothing -> case worker ctx n of
                              Just f -> if L.null (A.captures f) then atom 6 id else Nothing
                              Nothing -> atom 6 id
                    _ -> Nothing
      mask = L.foldlStrict (\bits i -> orInt bits (shiftLInt 1 i)) 0 strict
   in if width > 8 then Nothing else visit 32 [mask, count, width] [body]

callbackWith :: Exit -> [Int] -> Context -> [XName] -> Maybe XName -> IR.CoreExpr -> Build Supply String
callbackWith mode strict ctx names param body = do
  let enter args = case args of
        [env, arg] -> do
          values <- readEnv (L.isJust param) (L.length names) env
          let scope = localScope names values strict
              extended = case param of
                Just n -> addLocal scope n arg False
                Nothing -> scope
          lower ctx extended mode body
        _ -> failure "invalid callback signature"
      key = case mode of
        Return -> callbackKey ctx strict names param body
        _ -> Nothing
      compare = L.compareList L.compareInt
  supply <- state
  case supply of
    Supply serial jobs defs pool (EntryTable entries terminals states shared) refs ->
      let create table = do
            let code = "mlf.callback." ++ showInt serial
                job = Job code [LPtr, LGc] enter
                next = serial + 1
                cache = table code
                pending = EntryTable entries terminals states cache
            seq cache (seq next (set (Supply next (job : jobs) defs pool pending refs)))
            result code
       in case key of
            Nothing -> create (\_ -> shared)
            Just shape -> case M.lookup compare shape shared of
              Just code -> result code
              Nothing -> create (\code -> M.insert compare shape code shared)

-- A capture stores the current pointer. Keep a WHNF proof only when
-- that very pointer dominates allocation. The fixup path for recursive
-- groups deliberately passes an empty proof because it captures holes.
captureOrder :: Context -> Scope -> [XName] -> [Int]
captureOrder ctx scope names =
  let collect i pending = case pending of
        [] -> []
        n : rest -> if ready ctx scope n then i : collect (i + 1) rest else collect (i + 1) rest
   in collect 0 names

suspend :: Context -> Scope -> Maybe XName -> IR.CoreExpr -> IR.CoreExpr -> Build Supply LowValue
suspend ctx scope param whole body =
  let names = captureNames ctx whole
      strict = captureOrder ctx scope names
      ordinary = do
        code <- callbackWith Return strict ctx names param body
        values <- L.mapM (argument ctx scope) names
        closure (L.not (L.isJust param)) code values
   in case (param, body) of
        (Just first, IR.CLam _ _ _) ->
          let (params, inner) = CG.peelMultiLambda [first] body
              arity = L.length params
              allNames = L.append names params
           in if arity <= 4 && L.length names <= 1 && CG.distinctNames allNames && L.not (IR.hasJoin body)
                then do
                  code <- freshName "mlf.lambda."
                  let enter args = lower ctx (localScope allNames args strict) Return inner
                  enqueue (Job code (L.replicate (L.length allNames) LGc) enter)
                  values <- L.mapM (argument ctx scope) names
                  lambdaClosure code arity values
                else ordinary
        _ -> ordinary

-- First allocate every member of a recursive group. Filling is a separate
-- pass so a capture can refer to any member, including the thunk itself.
-- A write barrier is required even for a freshly allocated environment:
-- allocation of a sibling may already have promoted it.
data Fixup = Fixup LowValue [XName]

-- Initialize registered slots as bindings come into scope. A recursive
-- group publishes every handle before its first environment is filled.
publish :: Context -> Scope -> XName -> LowValue -> Bool -> Build Supply Scope
publish (Context _ _ _ _ _ _ _ (UnitInfo roots _ _ _ _ _)) scope name value ready =
  case IM.lookup (nameId name) roots of
    Nothing -> result (addLocal scope name value ready)
    Just index -> do
      emit (LStore LGc value (LSymbol rootName) (8 * index))
      result scope

registerGlobals :: IntMap Int -> Build Supply ()
registerGlobals roots =
  if IM.size roots == 0
    then result ()
    else do
      let size = 8 * IM.size roots
          base = LSymbol rootName
      staticData [Obj.Static rootName Obj.Local Obj.Writable 16 [Obj.Zeros size]]
      end <- binary LPtr LAdd base (LImm size)
      emit (LCall [] (LSymbol "mlf_register_roots") [(LPtr, base), (LPtr, end)])

recursive :: Context -> Scope -> [(XName, IR.RuntimeRep, IR.CoreExpr)] -> Build Supply Scope
recursive ctx scope defs = do
  let allocate (locals, pending) (name, _, rhs) = case worker ctx name of
        Just _ -> result (locals, pending)
        Nothing -> do
          let names = captureNames ctx rhs
          code <- callback ctx names Nothing rhs
          env <- newEnv (L.length names)
          value <- helper "mlf.thunk.inline" [LSymbol code, env]
          bound <- publish ctx locals name value False
          result (bound, Fixup env names : pending)
      populate locals (Fixup env names) = do
        values <- L.mapM (argument ctx locals) names
        fillEnv env values
  allocated <- L.foldM allocate (scope, []) defs
  L.mapM_ (populate (L.fst allocated)) (L.snd allocated)
  result (L.fst allocated)

-- Store the WHNF returned by force, not a thunk that may have been
-- updated to an indirection. A separately compiled consumer can read
-- a strict slot without entering the runtime again.
markForced :: Scope -> IR.CoreExpr -> LowValue -> Scope
markForced scope expr value = case expr of
  IR.CVar n -> addLocal scope n value True
  _ -> scope

fieldsWithStrictness :: Context -> Scope -> Int -> [Bool] -> [IR.CoreExpr] -> Build Supply LowValue
fieldsWithStrictness ctx scope tag bits args = do
  fields <- constructorFields ctx scope bits args
  construct tag fields

constructorFields :: Context -> Scope -> [Bool] -> [IR.CoreExpr] -> Build Supply [LowValue]
constructorFields ctx scope bits args =
  if L.any (\strict -> strict) bits
    then do
      if L.length bits == L.length args
        then result ()
        else failure "invalid strict constructor field count"
      let step (local, fields) (strict, expr) =
            if strict
              then do
                value <- evaluate ctx local expr
                result (markForced local expr value, value : fields)
              else do
                value <- delay ctx local expr
                result (local, value : fields)
      (_, fields) <- L.foldM step (scope, []) (L.zip bits args)
      result (L.reverse fields)
    else L.mapM (delay ctx scope) args

construct :: Int -> [LowValue] -> Build Supply LowValue
construct tag values = case values of
  [] -> result (LImm (tag * 8 + 4))
  _ -> do
    constants <- constantFields values
    case constants of
      Just fields -> do
        name <- constantConstructor tag fields
        handle name
      Nothing -> dynamicConstructor tag values

dynamicConstructor :: Int -> [LowValue] -> Build Supply LowValue
dynamicConstructor tag values = case values of
  [a] -> helper "mlf.construct.1" [LImm tag, a]
  [a, b] -> helper "mlf.construct.2" [LImm tag, a, b]
  _ -> do
    let n = L.length values
        offset = if n <= 255 then 0 else 8
        fill v (i, x) = emit (LStore LGc x v (offset + 8 * i))
    v <- runtime "mlf_constructor_new" [LImm tag, LImm n]
    L.mapM_ (fill v) (L.zip (L.range 0 (n - 1)) values)
    result v

conValue :: Int -> Int -> Build Supply LowValue
conValue tag arity = if arity == 0 then construct tag [] else runtime "mlf_constructor" [LImm tag, LImm arity]

knownConstructor :: Context -> Scope -> String -> [IR.CoreExpr] -> Build Supply LowValue
knownConstructor ctx@(Context _ _ _ _ _ _ facts _) scope name args = do
  desc <- constructor ctx name
  let tag = L.fst desc
      arity = L.snd desc
  if arity == L.length args
    then fieldsWithStrictness ctx scope tag (CF.constructorStrictBits (WW.cgfConstructorFacts facts) name) args
    else do
      fn <- conValue tag arity
      apply ctx scope fn args

-- A delayed strict constructor can be built immediately only if each
-- strict argument is already a value. Lazy fields remain delayed.
readyFields :: Context -> Scope -> [Bool] -> [IR.CoreExpr] -> Bool
readyFields ctx scope bits args = case bits of
  [] -> True
  strict : more -> case args of
    [] -> False
    arg : rest ->
      let known = case arg of
            IR.CVar name -> ready ctx scope name
            IR.CInt _ -> True
            IR.CDouble _ -> True
            IR.CBool _ -> True
            IR.CString _ -> True
            IR.CLam _ _ _ -> True
            _ -> False
       in (L.not strict || known) && readyFields ctx scope more rest

-- A runtime readiness test never evaluates an argument on the deferred
-- path. Both paths produce a single ordinary boxed value.
ifReady :: LowValue -> Build Supply LowValue -> Build Supply LowValue -> Build Supply LowValue
ifReady condition readyPath deferred = do
  fast <- label
  slow <- label
  done <- label
  branch condition fast slow
  begin fast []
  value <- readyPath
  jump done [value]
  begin slow []
  thunk <- deferred
  jump done [thunk]
  r <- fresh
  begin done [(r, LGc)]
  result (LReg r)

-- A private constructor can lose its strictness metadata at a split
-- boundary. Recognize the explicit seq spine only when every argument
-- names the corresponding forced local, in order. A failed readiness
-- test keeps the complete original suspension, including its demand order.
delayedRecord :: Context -> Scope -> IR.CoreExpr -> Build Supply LowValue
delayedRecord ctx scope@(Scope locals _) term =
  let ordinary = suspend ctx scope Nothing term term
      match names args = case (names, args) of
        ([], []) -> Just []
        (n : more, IR.CVar v : rest) ->
          if nameId n == nameId v
            then do
              place <- IM.lookup (nameId n) locals
              tail <- match more rest
              Just (place : tail)
            else Nothing
        _ -> Nothing
      check passed (place, value) =
        if knownBinding place
          then result passed
          else do
            base <- reserve 3
            L.mapM_ emit (H.readyTest base value)
            let ok = LReg (base + 2)
            case passed of
              Nothing -> result (Just ok)
              Just prior -> do
                both <- binary LI1 LAnd prior ok
                result (Just both)
      record name fields = do
        (tag, width) <- constructor ctx name
        if width == L.length fields
          then do
            values <- L.mapM operand fields
            test <- L.foldM check Nothing (L.zip fields values)
            case test of
              Nothing -> construct tag values
              Just condition -> ifReady condition (construct tag values) ordinary
          else ordinary
      collect remaining names expr = case IR.isSeqCore expr of
        Just (IR.CVar n, next) ->
          if remaining == 0 then ordinary else collect (remaining - 1) (n : names) next
        _ -> case IR.applications expr of
          (IR.CCon name, args) -> case match (L.reverse names) args of
            Just fields -> record name fields
            Nothing -> ordinary
          _ -> ordinary
   in collect 8 [] term

-- A known undersaturated call cannot enter its worker. Store its
-- captures and unforced arguments once. The original entry schedule
-- is run only when the final argument arrives.
partialWorker :: Context -> Scope -> XName -> A.WorkerFunction -> [IR.CoreExpr] -> Maybe (Build Supply LowValue)
partialWorker ctx@(Context _ _ _ _ _ _ facts _) scope n f args =
  let supplied = L.length args
      width = supplied + L.length (A.captures f)
      remaining = L.length (A.parameters f) - supplied
      total = width + remaining
      target = W.symbol n
      terminal = target ++ ".partial"
      build = do
        captured <- L.mapM (argument ctx scope) (A.captures f)
        raw <- L.mapM (delay ctx scope) args
        let values = L.append captured raw
        if remaining == 1
          then do
            shareEntry terminal (directTerminal terminal target width (W.order f)) []
            closure False terminal values
          else do
            _ <- workerEntry n f
            compactStart (compactEntry width total) (target ++ ".layout") values
      eligible = if remaining == 1 then width <= 255 else compactWorker remaining total
   in if supplied > 0 && eligible && L.not (IM.member (nameId n) (WW.cgfStrictWrappers facts))
        then Just build
        else Nothing

-- A simple integer expression often arrives as a deferred argument
-- even when its sole input is an immediate. Require the normal totality
-- proof under exactly that input's WHNF test, including bounds on shift
-- counts and divisors. Keep the original thunk for all other cases.
delayedPrimitive :: Context -> Scope -> IR.CoreExpr -> Build Supply LowValue
delayedPrimitive ctx@(Context _ _ _ constructors _ _ _ _) scope@(Scope locals _) term =
  let ordinary = suspend ctx scope Nothing term term
      input expr = case expr of
        IR.CVar n -> Just n
        IR.CApp (IR.CApp (IR.CPrim _) (IR.CVar n)) (IR.CInt _) -> Just n
        _ -> Nothing
      candidate = case term of
        IR.CApp (IR.CApp (IR.CPrim _) x) (IR.CInt _) -> input x
        IR.CApp (IR.CPrim _) (IR.CVar n) -> Just n
        _ -> Nothing
   in case candidate of
        Nothing -> ordinary
        Just name -> case IM.lookup (nameId name) locals of
          Nothing -> ordinary
          Just place ->
            if CG.readyTotalBy constructors (\n -> nameId n == nameId name) term
              then do
                v <- operand place
                base <- reserve 3
                L.mapM_ emit (H.readyTest base v)
                ifReady (LReg (base + 2)) (evaluate ctx (addLocal scope name v True) term) ordinary
              else ordinary

-- In the deferred case neither the record's source identity nor its
-- type is needed at runtime. Share a unary projection thunk per offset.
projectThunk :: LowValue -> Int -> Build Supply LowValue
projectThunk base offset = do
  let code = "mlf.project." ++ showInt offset
      enter args = case args of
        [env, _] -> do
          record <- load LGc env 8 >>= force
          field <- load LGc record offset >>= force
          close (LRet [field])
        _ -> failure "invalid projection callback"
  shareEntry code (Job code [LPtr, LGc] enter) []
  closure True code [base]

-- For a single-constructor family the only effect of delaying a field
-- projection is to defer the demand on its base. When the base is
-- already in WHNF, return the original field pointer without forcing it.
delayedProjection :: Context -> Scope -> IR.CoreExpr -> XName -> String -> [Maybe XName] -> XName -> Build Supply LowValue
delayedProjection ctx@(Context _ _ _ _ _ _ _ (UnitInfo _ _ layouts _ _ _)) scope@(Scope locals _) term base name fields selected =
  let ordinary = suspend ctx scope Nothing term term
      find i rest = case rest of
        [] -> Nothing
        field : more -> case field of
          Nothing -> find (i + 1) more
          Just n -> if nameId n == nameId selected then Just i else find (i + 1) more
   in case (IM.lookup (nameId base) locals, find 0 fields) of
        (Just place, Just index) -> do
          (tag, arity) <- constructor ctx name
          case M.lookup L.compareInt tag layouts of
            Just (_, 1, ABI.SingleCase) ->
              if arity == L.length fields
                then do
                  v <- operand place
                  let offset = Case.fieldOffset arity index
                      project = load LGc v offset
                  if knownBinding place
                    then project
                    else do
                      start <- reserve 3
                      L.mapM_ emit (H.readyTest start v)
                      ifReady (LReg (start + 2)) project (projectThunk v offset)
                else ordinary
            _ -> ordinary
        _ -> ordinary

-- Only form a lazy application node for a single application when the
-- function itself is already a value. Other spines get one shared thunk.
delay :: Context -> Scope -> IR.CoreExpr -> Build Supply LowValue
delay ctx@(Context _ _ _ _ (NativeBindings _ factories direct _) _ facts _) scope term = case term of
  IR.CVar n -> argument ctx scope n
  IR.CInt _ -> evaluate ctx scope term
  IR.CDouble _ -> evaluate ctx scope term
  IR.CBool _ -> evaluate ctx scope term
  IR.CString _ -> evaluate ctx scope term
  IR.CPrim _ -> evaluate ctx scope term
  IR.CCon _ -> evaluate ctx scope term
  IR.CLam _ _ _ -> evaluate ctx scope term
  IR.CApp (IR.CPrim PTextToChars) (IR.CString text) ->
    let count = stringLength text
     in if count <= 32 then constantChars text count else suspend ctx scope Nothing term term
  IR.CApp (IR.CPrim PTextFromChars) (IR.CApp (IR.CPrim PTextToChars) (IR.CString text)) -> stringValue text
  IR.CCase (IR.CVar _) Nothing _ [IR.CoreAlt (XDefaultPattern Nothing) _] -> delayedRecord ctx scope term
  IR.CCase (IR.CVar base) _ _ [IR.CoreAlt (XConstructorPattern name fields) (IR.CVar selected)] ->
    delayedProjection ctx scope term base name fields selected
  IR.CApp _ _ -> case IR.applications term of
    (IR.CPrim PIOBind, [act, IR.CLam _ _ body]) ->
      if directIO ctx act
        then ioDescriptor ctx scope term (directIO ctx body)
        else suspend ctx scope Nothing term term
    (IR.CPrim _, _) ->
      if totalValue ctx scope term then evaluate ctx scope term else delayedPrimitive ctx scope term
    (IR.CCon c, args) -> do
      desc <- constructor ctx c
      let bits = CF.constructorStrictBits (WW.cgfConstructorFacts facts) c
      if L.snd desc == L.length args && readyFields ctx scope bits args
        then fieldsWithStrictness ctx scope (L.fst desc) bits args
        else suspend ctx scope Nothing term term
    (IR.CVar n, args) ->
      let ordinary = suspend ctx scope Nothing term term
          generic = case args of
            [arg] ->
              let special = case IM.lookup (nameId n) direct of
                    Just dw -> ABI.directWorkerArity dw == 1
                    Nothing -> IM.member (nameId n) factories || IM.member (nameId n) (WW.cgfStrictWrappers facts)
               in if special
                    then ordinary
                    else do
                      f <- argument ctx scope n
                      x <- delay ctx scope arg
                      helper "mlf.application.inline" [f, x]
            _ -> ordinary
       in case worker ctx n of
            Just f -> case partialWorker ctx scope n f args of
              Just build -> build
              Nothing -> ordinary
            Nothing -> generic
    _ -> suspend ctx scope Nothing term term
  _ -> suspend ctx scope Nothing term term

-- IO and ST primitives construct the runtime's lazy action descriptors.
-- Only the runtime executes them. In particular a suspended continuation
-- cannot perform any effects during argument assembly.
primitive :: Context -> Scope -> Primitive -> [IR.CoreExpr] -> Build Supply LowValue
primitive ctx scope p args =
  let arity = Prim.primitiveArity p
   in if L.length args == arity
        then do
          values <- L.mapM (if Prim.primitiveStrict p then evaluate ctx scope else delay ctx scope) args
          emitPrimitive p values
        else do
          fn <- primitiveFunction p
          apply ctx scope fn args

emitPrimitive :: Primitive -> [LowValue] -> Build Supply LowValue
emitPrimitive p values = do
  reg <- fresh
  inst <- checked (P.primitiveCall reg p values)
  emit inst
  case p of
    PRunST -> force (LReg reg)
    _ -> result (LReg reg)

apply :: Context -> Scope -> LowValue -> [IR.CoreExpr] -> Build Supply LowValue
apply ctx scope fn args = case args of
  [] -> result fn
  _ -> do
    let split = L.splitAt 4 args
    values <- L.mapM (delay ctx scope) (L.fst split)
    v <- runtime ("mlf_apply" ++ showInt (L.length values)) (fn : values)
    apply ctx scope v (L.snd split)

scheduleArgs :: Context -> Scope -> [Int] -> [IR.CoreExpr] -> Build Supply [LowValue]
scheduleArgs ctx scope order args =
  schedule order (L.map (evaluate ctx scope) args) (L.map (delay ctx scope) args)

workerArgs :: Context -> Scope -> A.WorkerFunction -> [IR.CoreExpr] -> Build Supply [LowValue]
workerArgs ctx scope f args =
  let caps = A.captures f
      strict = L.append (L.map (lookupForced ctx scope) caps) (L.map (evaluate ctx scope) args)
      lazy = L.append (L.map (argument ctx scope) caps) (L.map (delay ctx scope) args)
   in schedule (W.order f) strict lazy

initialize :: Context -> Scope -> String -> [(Int, Int)] -> [IR.CoreExpr] -> Build Supply LowValue
initialize ctx scope prefix fallbacks args = do
  values <- L.mapM (delay ctx scope) args
  base <- reserve 2
  init <- checked (Entry.factoryCall prefix fallbacks values base)
  case init of
    (code, value, next) ->
      if next == base + 2
        then do
          L.mapM_ emit code
          result value
        else failure "invalid factory temporary count"

workerPadding :: Context -> XName -> Int
workerPadding (Context _ _ _ _ _ _ _ (UnitInfo _ _ _ _ _ padding)) name =
  IM.findWithDefault 0 (nameId name) padding

padArgs :: Int -> [LowValue] -> [LowValue]
padArgs extra values =
  if extra <= 0 then values else L.append values (L.replicate extra (LImm 0))

-- The same named application may occur at the end of a function or
-- inside a strict expression. A scalar result already dominates the
-- next instruction, so only branching expressions need a join there.
namedCall :: forall a. Context -> Scope -> IR.CoreExpr -> XName -> [IR.CoreExpr] -> (String -> [LowValue] -> Build Supply a) -> (LowValue -> Build Supply a) -> Build Supply a
namedCall ctx@(Context _ _ _ _ (NativeBindings _ factories direct fallbacks) _ facts _) scope term n args enter done =
  let id = nameId n
      count = L.length args
      wrappers = WW.cgfStrictWrappers facts
      matched = if IM.member id wrappers then WW.matchStrictWrapperCore wrappers term else Nothing
      generic = do
        fn <- lookupForced ctx scope n
        v <- apply ctx scope fn args
        done v
      saturated symbol values rest = case rest of
        [] -> enter symbol values
        _ -> do
          fn <- callWorker symbol values
          value <- apply ctx scope fn rest
          done value
   in case matched of
        Just (WW.StrictCtorCall name bits fields) -> do
          desc <- constructor ctx name
          if L.snd desc == L.length fields
            then do
              value <- fieldsWithStrictness ctx scope (L.fst desc) bits fields
              done value
            else failure "invalid strict constructor wrapper arity"
        Nothing -> case IM.lookup id factories of
          Just (prefix, arity) ->
            if count == arity
              then do
                let slots = case IM.lookup id fallbacks of
                      Just xs -> xs
                      Nothing -> []
                value <- initialize ctx scope prefix slots args
                done value
              else failure ("unsaturated crate factory " ++ prefix)
          Nothing -> case IM.lookup id direct of
            Just dw ->
              if count >= ABI.directWorkerArity dw
                then do
                  recordDirect dw
                  let split = L.splitAt (ABI.directWorkerArity dw) args
                  values <- scheduleArgs ctx scope (ABI.directWorkerStrictOrder dw) (L.fst split)
                  saturated (Entry.directSymbol dw) values (L.snd split)
                else generic
            Nothing -> case worker ctx n of
              Just f ->
                let arity = L.length (A.parameters f)
                    pad = workerPadding ctx n
                    target = if pad > 0 then W.tailSymbol n else W.symbol n
                 in if count < arity
                      then case partialWorker ctx scope n f args of
                        Just build -> do
                          value <- build
                          done value
                        Nothing -> generic
                      else
                        if count == arity
                          then do
                            actual <- workerArgs ctx scope f args
                            enter target (padArgs pad actual)
                          else do
                            let split = L.splitAt arity args
                            actual <- workerArgs ctx scope f (L.fst split)
                            saturated target (padArgs pad actual) (L.snd split)
              Nothing -> generic

callWorker :: String -> [LowValue] -> Build Supply LowValue
callWorker symbol values = call LGc (LSymbol symbol) (L.map boxed values)

-- All arguments of case and join continuations are boxed at this
-- boundary. A discarded scrutinee is still evaluated to WHNF.
optional :: Scope -> Maybe XName -> LowValue -> Scope
optional scope name value = case name of
  Nothing -> scope
  Just n -> addLocal scope n value True

bindFields :: Scope -> LowValue -> [Bool] -> [Maybe XName] -> Scope
bindFields scope value bits fields =
  let arity = L.length fields
      go local i strict names = case names of
        [] -> local
        field : rest ->
          let continue ready more = case field of
                Nothing -> go local (i + 1) more rest
                Just n ->
                  let next = addBinding local n (Projection value (Case.fieldOffset arity i) ready)
                   in seq next (go next (i + 1) more rest)
           in case strict of
                flag : more -> continue flag more
                [] -> continue False []
   in go scope 0 bits fields

data Alternative = Alternative Int Int [Bool] [Maybe XName] IR.CoreExpr

caseOf :: Context -> Scope -> Exit -> LowValue -> [IR.CoreAlt] -> Build Supply ()
caseOf ctx@(Context _ _ _ _ _ _ facts (UnitInfo _ _ layouts _ _ _)) scope dest value alternatives =
  let collect (arms, def) (IR.CoreAlt pat body) = case pat of
        XDefaultPattern name -> case def of
          Nothing -> result (arms, Just (name, body))
          Just _ -> failure "duplicate default alternative"
        XConstructorPattern name fields -> do
          pair <- constructor ctx name
          block <- label
          if L.snd pair == L.length fields
            then result (Alternative (L.fst pair) block (CF.constructorStrictBits (WW.cgfConstructorFacts facts) name) fields body : arms, def)
            else failure ("wrong number of fields for " ++ name)
      branchFor (Alternative tag i _ _ _) = (tag, i)
      generate (Alternative _ i bits fields body) = do
        begin i []
        let inner = bindFields scope value bits fields
        lower ctx inner dest body
      fallback def = case def of
        Just (name, body) -> lower ctx (optional scope name value) dest body
        Nothing -> do
          emit (R.runtimeCall 0 "mlf_match_failure" [])
          close LTrap
   in do
        all <- L.foldM collect ([], Nothing) alternatives
        case all of
          ([], def) -> fallback def
          (arms, def) -> do
            other <- label
            let ordered = L.reverse arms
            needsDefault <- Case.dispatch layouts value (L.isJust def) other (L.map branchFor ordered)
            L.mapM_ generate ordered
            if needsDefault then do begin other []; fallback def else result ()

data JoinBody = JoinBody Int [XName] [Int] IR.CoreExpr

joins :: Context -> Scope -> Exit -> Bool -> [(XName, [(IR.RuntimeRep, XName)], IR.CoreExpr)] -> IR.CoreExpr -> Build Supply ()
joins ctx scope dest recursiveGroup defs body =
  let prepare (outer, planned) (name, params, rhs) = do
        i <- label
        let names = L.map L.snd params
            order = Core.joinStrictOrder names rhs
            extended = setTarget outer name (Target i (L.length names) order)
        result (extended, JoinBody i names order rhs : planned)
      generate outer (JoinBody i names order rhs) = do
        ids <- L.mapM (\_ -> fresh) names
        let bindOne env (idx, (n, r)) = addLocal env n (LReg r) (L.any (\k -> k == idx) order)
            inner = L.foldlStrict bindOne outer (L.zip (L.range 0 (L.length names - 1)) (L.zip names ids))
        begin i (L.map (\r -> (r, LGc)) ids)
        lower ctx inner dest rhs
   in do
        planned <- L.foldM prepare (scope, []) defs
        let inner = L.fst planned
        lower ctx inner dest body
        L.mapM_ (generate (if recursiveGroup then inner else scope)) (L.reverse (L.snd planned))

transfer :: Context -> Scope -> XName -> [IR.CoreExpr] -> Build Supply ()
transfer ctx scope@(Scope _ targets) name@(XName i text) args =
  case IM.lookup i targets of
    Nothing -> failure ("out of scope jump " ++ text ++ " #" ++ showInt (nameId name))
    Just (Target target arity order) ->
      if arity == L.length args
        then do
          actual <- scheduleArgs ctx scope order args
          jump target actual
        else failure ("wrong jump arity for " ++ text)

isFactory :: Context -> IR.CoreExpr -> Bool
isFactory (Context _ _ _ _ (NativeBindings _ factories _ _) _ _ _) rhs =
  if IM.size factories == 0
    then False
    else case IR.applications rhs of
      (IR.CVar n, args) -> case IM.lookup (nameId n) factories of
        Just (_, arity) -> L.length args == arity
        Nothing -> False
      _ -> False

-- A successful force is valid only on paths dominated by its definition.
-- Static strings are already values. A registered root may still be a thunk.
ready :: Context -> Scope -> XName -> Bool
ready (Context _ _ strings _ _ _ _ _) (Scope locals _) name =
  case IM.lookup (nameId name) locals of
    Just place -> knownBinding place
    Nothing -> IM.member (nameId name) strings

totalValue :: Context -> Scope -> IR.CoreExpr -> Bool
totalValue ctx@(Context _ _ _ constructors _ _ _ _) scope term =
  CG.readyTotalBy constructors (ready ctx scope) term && L.not (IR.hasJoin term)

-- Do not move a force across another demanded name. If any predecessor
-- is unavailable, or evaluating this expression can be conditional, keep
-- the ordinary lazy binding.
forcePrefix :: Context -> Scope -> XName -> [XName] -> Maybe [XName]
forcePrefix ctx scope@(Scope locals _) binder names =
  let go count saved remaining = case remaining of
        [] -> Nothing
        name : more ->
          if nameId name == nameId binder
            then Just (L.reverse saved)
            else
              if ready ctx scope name
                then go count saved more
                else
                  if count < 8 && IM.member (nameId name) locals
                    then go (count + 1) (name : saved) more
                    else Nothing
   in go 0 [] names

skipLet :: Context -> XName -> Bool
skipLet ctx@(Context _ excluded _ _ _ _ _ (UnitInfo roots _ _ _ _ _)) name =
  (IS.member (nameId name) excluded && L.not (IM.member (nameId name) roots)) || L.isJust (worker ctx name)

bindLet :: Context -> Scope -> XName -> IR.CoreExpr -> Build Supply Scope
bindLet ctx scope name rhs =
  if skipLet ctx name
    then result scope
    else case rhs of
      IR.CVar n -> do
        place <- binding ctx scope n
        value <- operand place
        publish ctx scope name value (knownBinding place)
      _ -> do
        let known = case rhs of
              IR.CInt _ -> True
              IR.CBool _ -> True
              IR.CDouble _ -> True
              IR.CString _ -> True
              IR.CCon _ -> True
              IR.CPrim _ -> True
              IR.CLam _ _ _ -> True
              IR.CApp _ _ -> isFactory ctx rhs || totalValue ctx scope rhs
              _ -> False
        value <- if known then evaluate ctx scope rhs else delay ctx scope rhs
        publish ctx scope name value known

-- Consume one lexical demand spine. The suffix belongs to the next let
-- alone. Never re-use it in a branch, callback, join, or recursive group.
lowerLets :: Context -> Scope -> Exit -> Maybe A.LetDemands -> Int -> XName -> IR.CoreExpr -> IR.CoreExpr -> Build Supply ()
lowerLets ctx@(Context _ _ _ _ _ _ _ (UnitInfo roots analyze _ _ _ _)) scope dest pending skip name rhs body =
  let next local tail nextSkip =
        seq
          nextSkip
          ( case body of
              IR.CLet n _ value more -> lowerLets ctx local dest tail nextSkip n value more
              _ -> lower ctx local dest body
          )
      remaining = case pending of
        Just (A.LetDemands _ rest) -> rest
        Nothing -> Nothing
      ordinary rest nextSkip = do
        inner <- bindLet ctx scope name rhs
        next inner rest nextSkip
      demandable = case rhs of
        IR.CVar _ -> False
        IR.CInt _ -> False
        IR.CBool _ -> False
        IR.CDouble _ -> False
        IR.CString _ -> False
        IR.CCon _ -> False
        IR.CPrim _ -> False
        IR.CLam _ _ _ -> False
        _ -> True
      demand = case pending of
        Just saved -> saved
        Nothing -> analyze body
      blocked n = skipLet ctx n || IM.member (nameId n) roots
      (immediate, nextSkip) = case dest of
        Return ->
          if skip > 0
            then (Nothing, skip - 1)
            else case W.tailReturnForwardStep blocked (IR.CLet name IR.RepPtr rhs body) of
              W.ForwardTo inner -> (Just inner, 0)
              W.NoForward k -> (Nothing, k)
        StateResult _ _ ->
          (if IM.member (nameId name) roots then Nothing else singleStateUse name rhs body, 0)
        _ -> (Nothing, 0)
      enter local n = do
        value <- lookupForced ctx local n
        result (addLocal local n value True)
   in if skipLet ctx name
        then next scope remaining (if skip > 0 then skip - 1 else 0)
        else case immediate of
          Just action -> lower ctx scope dest action
          Nothing ->
            if L.not demandable || IM.member (nameId name) roots || isFactory ctx rhs
              then ordinary remaining nextSkip
              else case demand of
                A.LetDemands entry rest -> case forcePrefix ctx scope name (A.demandNames entry) of
                  Nothing -> ordinary rest nextSkip
                  Just prefix -> do
                    local <- L.foldM enter scope prefix
                    value <- evaluate ctx local rhs
                    next (addLocal local name value True) rest nextSkip

-- An action in administrative normal form is often named immediately
-- before it runs. Preserve the ordinary binding if the continuation
-- captures it or a bounded search cannot rule out a second use.
singleStateUse :: XName -> IR.CoreExpr -> IR.CoreExpr -> Maybe IR.CoreExpr
singleStateUse name rhs body = case body of
  IR.CVar use -> if nameId name == nameId use then Just rhs else Nothing
  IR.CApp (IR.CApp (IR.CPrim PSTBind) (IR.CVar use)) next ->
    if nameId name == nameId use
      then case CG.occursFreeInCoreBounded 2048 name next of
        Just False -> Just (IR.CApp (IR.CApp (IR.CPrim PSTBind) rhs) next)
        _ -> Nothing
      else Nothing
  _ -> Nothing

stateSymbol :: XName -> String
stateSymbol n = "mlf.st.worker." ++ showInt (nameId n)

-- Only a saturated call made while executing an action enters this
-- private worker. The ordinary entry still builds a reusable descriptor.
-- Limit the number of nested binds on the machine stack. On exhaustion
-- hand the unexecuted action to the runtime's explicit continuation stack.
stateJob :: Context -> XName -> A.WorkerFunction -> Job
stateJob ctx n f =
  let names = L.append (A.captures f) (A.parameters f)
      count = L.length names
      enter values = case values of
        [] -> failure "state worker missing depth"
        fuel : args -> do
          exhausted <- compareValue LI64 LEq fuel (LImm 0)
          slow <- label
          fast <- label
          branch exhausted slow fast
          begin slow []
          action <- call LGc (LSymbol (W.symbol n)) (L.map boxed args)
          value <- runtime "mlf_execute_st_lazy" [action]
          finish Return value
          begin fast []
          let local = localScope names args (W.order f)
          lower ctx local (StateResult (StateFrame count fuel) Return) (A.functionBody f)
   in Job (stateSymbol n) (LI64 : L.replicate count LGc) enter

callState :: Context -> Scope -> StateDepth -> Exit -> XName -> A.WorkerFunction -> [IR.CoreExpr] -> Build Supply ()
callState ctx scope depth next n f args = do
  supply <- state
  case supply of
    Supply serial jobs defs pool (EntryTable entries terminals states shared) refs ->
      if IS.member (nameId n) states
        then result ()
        else do
          let table = EntryTable entries terminals (IS.insert (nameId n) states) shared
          set (Supply serial (stateJob ctx n f : jobs) defs pool table refs)
  values <- workerArgs ctx scope f args
  -- Equal-width state frames always permit a real tail transfer, even
  -- with stack arguments. They need no additional depth allowance.
  fuel <- case depth of
    StateEntry -> result (LImm 512)
    StateFrame count current ->
      let step = binary LI64 LSub current (LImm 1)
       in case next of
            Return -> if count == L.length values then result current else step
            _ -> step
  let target = LSymbol (stateSymbol n)
      actual = (LI64, fuel) : L.map boxed values
  case next of
    Return -> close (LTail target actual)
    _ -> do
      v <- call LGc target actual
      finish next v

-- Reads and returns pass through arbitrary lazy payloads.
stateReady :: IR.CoreExpr -> Bool
stateReady action = case IR.applications action of
  (IR.CPrim PNewSTArray, [_, _]) -> True
  (IR.CPrim PWriteSTArray, [_, _, _]) -> True
  (IR.CPrim PLengthSTArray, [_]) -> True
  (IR.CPrim PFreezeSTArray, [_]) -> True
  _ -> False

-- Return an ST action's value without forcing it. Each continuation stays
-- inside the caller's CFG, including jumps back to a surrounding loop.
stepState :: Context -> Scope -> StateDepth -> Exit -> IR.CoreExpr -> Build Supply ()
stepState ctx scope depth next term =
  let ordinary = do
        action <- evaluate ctx scope term
        value <- runtime "mlf_execute_st_lazy" [action]
        finish next value
      follow local arg ready continuation = case continuation of
        IR.CLam name _ body -> lower ctx (addLocal local name arg ready) (StateResult depth next) body
        IR.CLet n _ rhs body -> do
          inner <- bindLet ctx local n rhs
          follow inner arg ready body
        IR.CLetRec defs body -> do
          inner <- recursive ctx local defs
          follow inner arg ready body
        _ -> do
          fn <- delay ctx local continuation
          action <- helper "mlf.application.inline" [fn, arg]
          value <- runtime "mlf_execute_st_lazy" [action]
          finish next value
   in case IR.applications term of
        (IR.CPrim PSTBind, [act, cont]) -> do
          v <- valueIn (StateResult depth) ctx scope act
          follow scope v (stateReady act) cont
        (IR.CVar n, args) -> case worker ctx n of
          Just f ->
            if L.length args == L.length (A.parameters f)
              then callState ctx scope depth next n f args
              else ordinary
          Nothing -> ordinary
        (IR.CPrim p, args) -> case E.stateOperation p (L.map (evaluate ctx scope) args) (L.map (delay ctx scope) args) of
          Just direct -> do
            value <- direct
            finish next value
          Nothing -> ordinary
        _ -> ordinary

-- Reuse the same stack-safety and productivity analysis as the LLVM
-- path. Use the private worker's actual capture count after root removal:
-- recursive value paths require equal total arity on every tail cycle.
ioPlan :: Map XName A.WorkerFunction -> IntMap (Int, Core.DirectIOMode)
ioPlan fs =
  let describe (n, f) =
        let count = L.length (A.parameters f)
         in (nameId n, count, count + L.length (A.captures f), A.functionBody f)
      candidates = L.map describe (M.toList fs)
      modes = Core.analyzeDirectIOWorkers candidates
      record table (key, count, _, _) = case IM.lookup key modes of
        Just mode -> IM.insert key (count, mode) table
        Nothing -> table
   in L.foldlStrict record IM.empty candidates

ioModes :: Context -> IntMap (Int, Core.DirectIOMode)
ioModes (Context _ _ _ _ _ _ _ (UnitInfo _ _ _ _ modes _)) = modes

directIO :: Context -> IR.CoreExpr -> Bool
directIO ctx = Core.isDirectIOActionWith (ioModes ctx)

ioSymbol :: XName -> String
ioSymbol n = "mlf.io.worker." ++ showInt (nameId n)

-- Generate an executing entry on demand. Its signature is identical to
-- that of the ordinary worker, but only explicitly executing callers can
-- use it. Other callers still receive a reusable action descriptor.
callIO :: Context -> Scope -> Exit -> XName -> A.WorkerFunction -> Core.DirectIOMode -> [IR.CoreExpr] -> Build Supply ()
callIO ctx scope next n f mode args = do
  let target = ioSymbol n
      names = L.append (A.captures f) (A.parameters f)
      count = L.length names
      dest = case mode of
        Core.DirectIOVal -> DirectResult Return
        Core.DirectIOAct -> IOAction (Just count) Return
      enter values =
        lower ctx (localScope names values (W.order f)) dest (A.functionBody f)
      job = Job target (L.replicate count LGc) enter
  shareEntry target job []
  values <- workerArgs ctx scope f args
  invoke next target values

returnIO :: Exit -> LowValue -> Build Supply ()
returnIO next value = do
  r <- fresh
  inst <- checked (P.primitiveCall r PIOReturn [value])
  emit inst
  finish next (LReg r)

-- A direct IO operation takes place on invocation of the continuation,
-- never while creating the enclosing action. A continuation may hand a
-- subsequent action back to the runtime loop for handlers and blocking IO.
stepIO :: Context -> Scope -> Maybe Int -> Exit -> Bool -> IR.CoreExpr -> Build Supply ()
stepIO ctx scope width next wantValue term =
  let ordinary =
        if wantValue then failure "expected a direct IO operation" else lower ctx scope next term
   in case IR.applications term of
        (IR.CPrim PIOBind, [act, IR.CLam x _ body]) ->
          if directIO ctx act
            then do
              v <- valueIn DirectResult ctx scope act
              let following = if wantValue then DirectResult next else IOAction width next
              lower ctx (addLocal scope x v (CG.ioActionProducesWhnf act)) following body
            else ordinary
        (IR.CVar n, args@(_ : _)) -> case IM.lookup (nameId n) (ioModes ctx) of
          Just (arity, mode) ->
            if arity == L.length args
              then case worker ctx n of
                Just f -> case mode of
                  Core.DirectIOVal ->
                    if wantValue
                      then callIO ctx scope next n f mode args
                      else do
                        k <- label
                        callIO ctx scope (Continue k) n f mode args
                        r <- fresh
                        begin k [(r, LGc)]
                        returnIO next (LReg r)
                  Core.DirectIOAct ->
                    -- An action worker may form a tail cycle of unequal
                    -- physical widths. In that case hand a descriptor back
                    -- to the runtime loop before entering the next worker.
                    let fits = case width of
                          Nothing -> True
                          Just size -> size == arity + L.length (A.captures f)
                     in if wantValue || L.not fits then ordinary else callIO ctx scope next n f mode args
                Nothing -> ordinary
              else ordinary
          Nothing -> ordinary
        (IR.CPrim p, args) ->
          if wantValue && Core.isDirectIOPrimitive p (L.length args)
            then do
              value <- E.ioOperation p (L.map (evaluate ctx scope) args) (L.map (delay ctx scope) args)
              finish next value
            else ordinary
        _ -> ordinary

-- Capture a whole bind without entering either action. Each invocation
-- gets a fresh continuation frame and an unchanged environment. For a
-- wholly direct chain the callback returns the lazy payload. Otherwise
-- it hands the next action to the runtime's exception/async loop.
ioDescriptor :: Context -> Scope -> IR.CoreExpr -> Bool -> Build Supply LowValue
ioDescriptor ctx scope term returns = do
  let names = captureNames ctx term
      strict = captureOrder ctx scope names
      mode = if returns then DirectResult Return else IOAction Nothing Return
      enter args = case args of
        [env, _] -> do
          saved <- readEnv True (L.length names) env
          lower ctx (localScope names saved strict) mode term
        _ -> failure "invalid IO callback signature"
  code <- freshName "mlf.io.entry."
  enqueue (Job code [LPtr, LGc] enter)
  values <- L.mapM (argument ctx scope) names
  env <- case values of
    [v] -> cast LGc LPtr v
    _ -> do
      block <- newEnv (L.length names)
      fillEnv block values
      result block
  runtime (if returns then "mlf_native_io_value" else "mlf_native_io") [LSymbol code, env]

ioBindValue :: Context -> Scope -> IR.CoreExpr -> XName -> IR.CoreExpr -> IR.CoreExpr -> Build Supply LowValue
ioBindValue ctx scope action x body lambda = do
  first <- delay ctx scope action
  let captures = captureNames ctx lambda
  code <- callbackWith (IOAction Nothing Return) (captureOrder ctx scope captures) ctx captures (Just x) body
  values <- L.mapM (argument ctx scope) captures
  fn <- closure False code values
  r <- fresh
  inst <- checked (P.primitiveCall r PIOBind [first, fn])
  emit inst
  result (LReg r)

valueIn :: (Exit -> Exit) -> Context -> Scope -> IR.CoreExpr -> Build Supply LowValue
valueIn mode ctx scope term = do
  k <- label
  lower ctx scope (mode (Continue k)) term
  r <- fresh
  begin k [(r, LGc)]
  result (LReg r)

-- Only a private, single-convention producer can enter this exit. No
-- constructor is created here. The caller receives the original lazy
-- field pointers, or the exact results of the ordered strict demands.
returnParts :: Context -> Scope -> XName -> Parts.Shape -> IR.CoreExpr -> Build Supply ()
returnParts ctx@(Context _ _ _ _ _ _ facts _) scope name shape expr =
  let fields c bits args = do
        values <- constructorFields ctx scope bits args
        case shape of
          Parts.Product (Parts.Part expected _ count) ->
            if eqString c expected && L.length values == count
              then close (LRet values)
              else failure "inconsistent private product result"
          Parts.Choice a b ->
            -- The arm index fits one instruction. Only the escaping
            -- wrapper needs the original, potentially wide constructor tag.
            let out key (Parts.Part expected _ width) =
                  if eqString expected c && L.length values == width
                    then case values of
                      [] -> close (LRet [LImm key, LImm 0])
                      [v] -> close (LRet [LImm key, v])
                      _ -> invalid
                    else invalid
             in if Parts.same c a then out 0 a else out 1 b
      invalid = failure "inconsistent private sum result"
   in case IR.applications expr of
        (IR.CCon c, args) -> fields c (CF.constructorStrictBits (WW.cgfConstructorFacts facts) c) args
        (IR.CVar n, args) ->
          if nameId n == nameId name
            then case worker ctx name of
              Just f -> do
                actual <- workerArgs ctx scope f args
                close (LTail (LSymbol (Parts.symbol name)) (L.map boxed actual))
              Nothing -> failure "missing recursive private worker"
            else case WW.matchStrictWrapperCore (WW.cgfStrictWrappers facts) expr of
              Just (WW.StrictCtorCall c bits actual) -> fields c bits actual
              Nothing -> invalid
        _ -> invalid

callParts :: XName -> Parts.Shape -> [LowValue] -> Build Supply [LowValue]
callParts n shape args = do
  let types = Parts.types shape
  ids <- L.mapM (\_ -> fresh) types
  emit (LCall (L.zip ids types) (LSymbol (Parts.symbol n)) (L.map boxed args))
  result (L.map LReg ids)

-- Reconstruct the public object for arbitrary consumers. This also keeps
-- partial applications, closure callbacks and exported workers boxed.
boxedParts :: XName -> Parts.Shape -> [LowValue] -> Build Supply ()
boxedParts n shape args = do
  values <- callParts n shape args
  let pack tag fields = do
        v <- construct tag fields
        finish Return v
      restore (Parts.Part _ tag width) field =
        pack tag (if width == 0 then [] else [field])
  case (shape, values) of
    (Parts.Product (Parts.Part _ tag _), xs) -> pack tag xs
    (Parts.Choice a b, [key, field]) -> do
      test <- compareValue LI64 LEq key (LImm 0)
      yes <- label
      no <- label
      branch test yes no
      begin yes []
      restore a field
      begin no []
      restore b field
    _ -> failure "bad private result wrapper"

partsCase :: Context -> Scope -> Exit -> IR.CoreExpr -> Maybe XName -> [IR.CoreAlt] -> Maybe (Build Supply ())
partsCase ctx@(Context _ _ _ _ _ _ facts (UnitInfo _ _ _ plans _ _)) scope dest scrutinee binder alts =
  let bind fields strict local values = case (fields, values) of
        ([], _) -> local
        (field : rest, v : more) ->
          let step known tail = case field of
                Nothing -> bind rest tail local more
                Just n -> bind rest tail (addLocal local n v known) more
           in case strict of
                [] -> step False []
                flag : tail -> step flag tail
        _ -> local
      consume (IR.CoreAlt pat body) values = case pat of
        XConstructorPattern c fields ->
          let strict = CF.constructorStrictBits (WW.cgfConstructorFacts facts) c
           in lower ctx (bind fields strict scope values) dest body
        _ -> failure "unexpected default on a private result"
      run n f args shape = do
        actual <- workerArgs ctx scope f args
        values <- callParts n shape actual
        case (shape, values, alts) of
          (Parts.Product _, xs, [alt]) -> consume alt xs
          (Parts.Choice (Parts.Part c _ _) _, [key, x], [a@(IR.CoreAlt (XConstructorPattern first _) _), b]) -> do
            test <- compareValue LI64 LEq key (LImm 0)
            yes <- label
            no <- label
            branch test yes no
            begin yes []
            consume (if eqString first c then a else b) [x]
            begin no []
            consume (if eqString first c then b else a) [x]
          _ -> failure "unexpected case on a private result"
   in case IR.applications scrutinee of
        (IR.CVar n, args@(_ : _)) -> case IM.lookup (nameId n) plans of
          Just shape -> case worker ctx n of
            Just f ->
              if L.length args == L.length (A.parameters f) && Parts.matches shape binder alts
                then Just (run n f args shape)
                else Nothing
            Nothing -> Nothing
          Nothing -> Nothing
        _ -> Nothing

-- A strict comparison often guards arithmetic on the same operands.
-- Keep each force result, including an updated pointer, in evaluation
-- order. Do not claim readiness for arguments of arbitrary applications.
testValue :: Context -> Scope -> IR.CoreExpr -> Build Supply (Scope, LowValue)
testValue ctx scope expr =
  let ordinary = do
        v <- evaluate ctx scope expr
        result (markForced scope expr v, v)
      enter (local, values) arg = do
        (after, value) <- testValue ctx local arg
        result (after, value : values)
   in case IR.applications expr of
        (IR.CPrim p, args) ->
          if CG.totalReadyPrimitive p && Prim.primitiveStrict p && L.length args == Prim.primitiveArity p
            then do
              (after, values) <- L.foldM enter (scope, []) args
              v <- emitPrimitive p (L.reverse values)
              result (after, v)
            else ordinary
        _ -> ordinary

-- Short-circuit conditions branch directly to their final labels.
-- Only an exclusively reached arm may use facts from the second test.
-- At a shared label keep the incoming scope, which dominates both edges.
testBranches :: Context -> Scope -> Int -> Int -> IR.CoreExpr -> Build Supply (Scope, Scope)
testBranches ctx scope yes no expr =
  let chain first rest direct answer = do
        k <- label
        let target = if answer then yes else no
        scopes <- if direct then testBranches ctx scope target k first else testBranches ctx scope k target first
        begin k []
        arms <- testBranches ctx (if direct then L.snd scopes else L.fst scopes) yes no rest
        result (if answer then (scope, L.snd arms) else (L.fst arms, scope))
      ordinary = do
        (after, tested) <- testValue ctx scope expr
        cond <- compareValue LGc LEq tested (LImm 6)
        branch cond yes no
        result (after, after)
   in case IR.applications expr of
        (IR.CPrim PIfThenElse, [c, IR.CBool True, IR.CBool False]) -> testBranches ctx scope yes no c
        (IR.CPrim PIfThenElse, [c, IR.CBool False, IR.CBool True]) -> do
          (y, n) <- testBranches ctx scope no yes c
          result (n, y)
        (IR.CPrim PIfThenElse, [c, IR.CBool b, n]) -> chain c n True b
        (IR.CPrim PIfThenElse, [c, y, IR.CBool b]) -> chain c y False b
        _ -> ordinary

lower :: Context -> Scope -> Exit -> IR.CoreExpr -> Build Supply ()
lower ctx scope dest term =
  let done expr = case dest of
        ReturnParts name shape -> returnParts ctx scope name shape expr
        StateResult depth next -> stepState ctx scope depth next expr
        IOAction width next -> stepIO ctx scope width next False expr
        DirectResult next -> stepIO ctx scope Nothing next True expr
        _ -> case IR.applications expr of
          (IR.CVar n, args@(_ : _)) -> namedCall ctx scope expr n args (invoke dest) (finish dest)
          _ -> do
            value <- evaluate ctx scope expr
            finish dest value
   in case term of
        IR.CLet n _ rhs body -> lowerLets ctx scope dest Nothing 0 n rhs body
        IR.CLetRec defs body -> do
          inner <- recursive ctx scope defs
          lower ctx inner dest body
        IR.CJoin _ n args rhs body -> joins ctx scope dest False [(n, args, rhs)] body
        IR.CJoinRec _ defs body -> joins ctx scope dest True defs body
        IR.CJump n args -> transfer ctx scope n args
        IR.CCase scrutinee binder _ alternatives ->
          let returnForwarded = case dest of
                Return -> case ctx of
                  Context _ _ _ _ _ _ _ (UnitInfo roots _ _ _ _ _) ->
                    W.tailReturnForward (\n -> skipLet ctx n || IM.member (nameId n) roots) term
                _ -> Nothing
           in case returnForwarded of
                Just inner -> lower ctx scope dest inner
                Nothing -> case partsCase ctx scope dest scrutinee binder alternatives of
                  Just emitParts -> emitParts
                  Nothing -> do
                    v <- evaluate ctx scope scrutinee
                    caseOf ctx (optional (markForced scope scrutinee v) binder v) dest v alternatives
        IR.CApp _ _ -> case IR.applications term of
          (IR.CPrim PIfThenElse, [c, y, n]) -> do
            yes <- label
            no <- label
            (passed, failed) <- testBranches ctx scope yes no c
            begin yes []
            lower ctx passed dest y
            begin no []
            lower ctx failed dest n
          (IR.CPrim PSeq, [first, next]) -> do
            value <- evaluate ctx scope first
            lower ctx (markForced scope first value) dest next
          _ -> done term
        _ -> done term

continuation :: Context -> Scope -> IR.CoreExpr -> Build Supply LowValue
continuation = valueIn (\dest -> dest)

evaluate :: Context -> Scope -> IR.CoreExpr -> Build Supply LowValue
evaluate ctx scope term = case term of
  IR.CVar name -> lookupForced ctx scope name
  IR.CInt n -> intValue n
  IR.CDouble d -> doubleValue d
  IR.CBool b -> result (LImm (if b then 6 else 2))
  IR.CString text -> stringValue text
  IR.CPrim p -> primitiveFunction p
  IR.CCon name -> do
    pair <- constructor ctx name
    conValue (L.fst pair) (L.snd pair)
  IR.CLam param _ body -> suspend ctx scope (Just param) term body
  IR.CApp (IR.CPrim PTextToChars) (IR.CString text) ->
    let count = stringLength text
     in if count <= 32 then constantChars text count else primitive ctx scope PTextToChars [IR.CString text]
  IR.CApp (IR.CPrim PTextFromChars) (IR.CApp (IR.CPrim PTextToChars) (IR.CString text)) -> stringValue text
  IR.CApp _ _ -> case IR.applications term of
    (IR.CPrim PIfThenElse, [_, _, _]) -> continuation ctx scope term
    (IR.CPrim PSeq, [_, _]) -> continuation ctx scope term
    (IR.CPrim PRunST, [action]) -> do
      value <- valueIn (StateResult StateEntry) ctx scope action
      force value
    (IR.CPrim PIOBind, [act, lambda@(IR.CLam x _ body)]) ->
      if directIO ctx act
        then ioDescriptor ctx scope term (directIO ctx body)
        else ioBindValue ctx scope act x body lambda
    (IR.CPrim p, args) -> primitive ctx scope p args
    (IR.CCon name, args) -> knownConstructor ctx scope name args
    (IR.CVar n, args) -> namedCall ctx scope term n args callWorker result
    (head, args) -> do
      fn <- evaluate ctx scope head
      apply ctx scope fn args
  IR.CHole index -> failure ("unresolved dictionary evidence " ++ showInt index)
  _ -> continuation ctx scope term

workerJob :: Context -> (XName, A.WorkerFunction) -> Job
workerJob ctx (name, f) =
  let names = L.append (A.captures f) (A.parameters f)
      enter values = lower ctx (localScope names values (W.order f)) Return (A.functionBody f)
   in Job (W.symbol name) (L.replicate (L.length names) LGc) enter

tailWorkerJob :: Context -> Int -> (XName, A.WorkerFunction) -> Job
tailWorkerJob ctx pad (name, f) =
  let names = L.append (A.captures f) (A.parameters f)
      enter values = lower ctx (localScope names values (W.order f)) Return (A.functionBody f)
   in Job (W.tailSymbol name) (L.replicate (L.length names + pad) LGc) enter

data Lowered a = Lowered a [Obj.Static] [CG.DirectWorkerExport] [(String, Int)]

-- Derive legal forward calls from definitions and the admitted import
-- contracts. A call site cannot manufacture a signature for itself.
declarations :: Context -> [LowFunction] -> Map String R.Signature
declarations (Context fs _ _ _ (NativeBindings _ factories direct _) entry _ (UnitInfo _ _ _ plans modes padding)) adapters =
  let boxedSignature n = R.Signature (L.replicate n LGc) [LGc]
      addWorker table n f =
        let logical = L.length (A.parameters f) + L.length (A.captures f)
            args = L.replicate logical LGc
            pad = IM.findWithDefault 0 (nameId n) padding
            ordinary = M.insert compareString (W.symbol n) (R.Signature args [LGc]) table
            withTail =
              if pad > 0
                then M.insert compareString (W.tailSymbol n) (R.Signature (L.replicate (logical + pad) LGc) [LGc]) ordinary
                else ordinary
            ioEntry = if IM.member (nameId n) modes then M.insert compareString (ioSymbol n) (R.Signature args [LGc]) withTail else withTail
            stateEntry = M.insert compareString (stateSymbol n) (R.Signature (LI64 : args) [LGc]) ioEntry
         in case IM.lookup (nameId n) plans of
              Just shape -> M.insert compareString (Parts.symbol n) (R.Signature args (Parts.types shape)) stateEntry
              Nothing -> stateEntry
      signature (LowFunction n _ args rets _) = (n, R.Signature (L.map L.snd args) rets)
      name dw = (Entry.directSymbol dw, boxedSignature (ABI.directWorkerArity dw))
      factory (prefix, _) = (prefix ++ "_init", R.Signature [LPtr] [LGc])
      roots = case entry of
        RootEntry _ _ _ _ imports -> L.map (\(prefix, _) -> (prefix ++ "_get", R.Signature [LI64] [LGc])) imports
        _ -> []
      table =
        M.fromList
          compareString
          ( L.concat
              [ [(Entry.bodySymbol, boxedSignature 0)],
                L.map signature adapters,
                L.map name (IM.elems direct),
                L.map factory (IM.elems factories),
                roots
              ]
          )
   in M.foldlWithKey addWorker table fs

-- A single lazy cursor is shared by production and optional phase
-- profiling. Advancing constructs one function. Do not hold the head of
-- the stream while consuming its tail: callbacks may close over a large
-- piece of source, but no completed function needs to stay resident.
data NativeStream = NativeStream (Map String R.Signature) (Either String Step)

data Step
  = Emit LowFunction (Either String Step)
  | Complete [Obj.Static] [CG.DirectWorkerExport] [(String, Int)]

streamNative :: PreparedNativeUnit -> Either String NativeStream
streamNative unit@(PreparedNativeUnit (NativeBody _ tags layouts families facts bindings@(NativeBindings _ _ direct _)) entry) = do
  prepared <- W.plan unit
  case prepared of
    W.WorkerPlan term fs excluded strings roots exports wrappers -> do
      adapters <- Entry.functions entry
      let demands = IM.map (\dw -> (ABI.directWorkerArity dw, ABI.directWorkerStrictOrder dw)) direct
          plans = Parts.plan tags (WW.cgfStrictWrappers facts) fs term
          padding = W.tailPadding (IM.keysSet plans) fs
          info = UnitInfo roots (A.letBodyDemandsWith (IM.keysSet strings) families demands fs) layouts plans (ioPlan fs) padding
          ctx = Context fs (IS.union excluded (IM.keysSet roots)) strings tags bindings entry facts info
          other = L.append wrappers adapters
          signatures = declarations ctx other
          body = Job Entry.bodySymbol [] (\_ -> do registerGlobals roots; lower ctx emptyScope Return term)
          next supply rest = case supply of
            Supply serial jobs static pool seen refs -> case jobs of
              job : pending -> generate (Supply serial pending static pool seen refs) rest job
              [] -> case rest of
                item@(n, f) : more -> case IM.lookup (nameId n) plans of
                  Nothing ->
                    let pad = workerPadding ctx n
                     in if pad == 0
                          then generate supply more (workerJob ctx item)
                          else do
                            let logical = L.length (A.captures f) + L.length (A.parameters f)
                                adapt values = close (LTail (LSymbol (W.tailSymbol n)) (L.map boxed (padArgs pad values)))
                            (fn, after) <- entryFunction (W.symbol n) False (L.replicate logical LGc) [LGc] adapt supply
                            Right (Emit fn (generate after more (tailWorkerJob ctx pad item)))
                  Just shape ->
                    if workerPadding ctx n > 0
                      then Left "padded private result worker"
                      else do
                        let names = L.append (A.captures f) (A.parameters f)
                            args = L.replicate (L.length names) LGc
                            enter values = lower ctx (localScope names values (W.order f)) (ReturnParts n shape) (A.functionBody f)
                            wrapper = Job (W.symbol n) args (boxedParts n shape)
                        (fn, after) <- entryFunction (Parts.symbol n) False args (Parts.types shape) enter supply
                        Right (Emit fn (generate after more wrapper))
                [] ->
                  let definitions = L.append (Entry.statics entry) (L.reverse static)
                      end = Right (Complete definitions exports (M.toList refs))
                   in L.foldr (\fn tail -> Right (Emit fn tail)) end other
          generate supply rest (Job name types build) = do
            pair <- entryFunction name False types [LGc] build supply
            case pair of
              (fn, after) -> Right (Emit fn (next after rest))
      return (NativeStream signatures (generate initial (M.toList fs) body))

foldNative :: forall a. (Map String R.Signature -> a -> LowFunction -> Either String a) -> a -> PreparedNativeUnit -> Either String (Lowered a)
foldNative makeConsumer start unit = do
  stream <- streamNative unit
  case stream of
    NativeStream signatures cursor ->
      let consume = makeConsumer signatures
          go acc next = case next of
            Left msg -> Left msg
            Right (Complete definitions exports refs) -> Right (Lowered acc definitions exports refs)
            Right (Emit fn rest) -> do
              after <- consume acc fn
              seq after (go after rest)
       in go start cursor
