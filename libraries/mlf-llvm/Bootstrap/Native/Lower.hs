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
import qualified Bootstrap.LLVM.Demand as D
import qualified Bootstrap.LLVM.Kernel as K
import qualified Bootstrap.LLVM.ScalarHint as SH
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
data Exit
  = Return
  | ReturnDouble
  | ReturnParts XName W.ReturnConv
  | Continue Int
  | ContinueDouble Int
  | StateResult StateDepth Exit
  | DirectResult Exit
  | DirectWorker
  | BoxedLoop XName Int [IR.RuntimeRep]
  | IOAction (Maybe Int) Exit

data StateDepth = StateEntry | StateFrame Int LowValue

finish :: Exit -> LowValue -> Build Supply ()
finish dest value = case dest of
  Return -> close (LRet [value])
  ReturnDouble -> do
    d <- unboxDouble value
    close (LRet [d])
  ReturnParts _ _ -> failure "boxed return in a private result worker"
  Continue k -> jump k [value]
  ContinueDouble k -> do
    d <- unboxDouble value
    jump k [d]
  StateResult _ outer -> finish outer value
  DirectResult outer -> finish outer value
  DirectWorker -> finish Return value
  BoxedLoop _ _ _ -> finish Return value
  IOAction _ outer -> finish outer value

finishDouble :: Exit -> LowValue -> Build Supply ()
finishDouble dest value = case dest of
  ReturnDouble -> close (LRet [value])
  ContinueDouble k -> jump k [value]
  _ -> do
    v <- boxDouble value
    finish dest v

invoke :: Exit -> String -> [LowValue] -> Build Supply ()
invoke dest name args =
  let target = LSymbol name
      actual = L.map boxed args
   in case dest of
        Return -> close (LTail target actual)
        _ -> do
          v <- call LGc target actual
          finish dest v

invokePrivate :: Exit -> String -> [(LowType, LowValue)] -> W.ReturnConv -> Build Supply ()
invokePrivate dest name actual retConv =
  let target = LSymbol name
   in case retConv of
        W.RetBoxed -> case dest of
          Return -> close (LTail target actual)
          _ -> do
            v <- call LGc target actual
            finish dest v
        W.RetDouble -> case dest of
          ReturnDouble -> close (LTail target actual)
          _ -> do
            d <- call LF64 target actual
            finishDouble dest d
        _ -> failure ("unexpected non-scalar invokePrivate for " ++ name)

-- A closure is suspended until the current function is consumed. Never
-- carry an SSA id or a local join label across a function boundary.
callback :: Context -> [XName] -> Maybe XName -> IR.CoreExpr -> Build Supply String
callback = callbackWith Return []

-- Intern short straight-line callback bodies by a prefix code. The key
-- records WHNF at entry and representation proofs at their use sites.
-- Ordinary slots must share even when their erased annotations differ.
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
      -- The application node encodes exactly the variable proofs read by
      -- doubleOperand. Compound arguments encode their own proofs below.
      proof rep arg = case arg of
        IR.CVar n -> if declaredRep ctx n rep then 1 else 0
        _ -> 0
      application f arg = case f of
        IR.CPrim PIntToDouble -> proof IR.RepInt arg
        IR.CPrim PSqrtDouble -> proof IR.RepDouble arg
        IR.CPrim PDoubleToBits -> proof IR.RepDouble arg
        IR.CApp (IR.CPrim p) a ->
          if SH.isDoubleOperandPrim p && Prim.primitiveArity p == 2
            then proof IR.RepDouble a + 2 * proof IR.RepDouble arg
            else 0
        _ -> 0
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
                    IR.CApp f a ->
                      let bits = application f a
                          tag = if bits == 0 then 0 else 6 + bits
                       in visit (budget - 1) (tag : fields) (f : a : xs)
                    IR.CInt n -> atom 1 n
                    -- A write barrier can depend on refined slot hints.
                    IR.CPrim PWriteSTArray -> Nothing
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
    Supply serial jobs defs pool (EntryTable entries terminals states shared promoted used) refs ->
      let create table = do
            let code = "mlf.callback." ++ showInt serial
                job = Job code [LPtr, LGc] enter
                next = serial + 1
                cache = table code
                pending = EntryTable entries terminals states cache promoted used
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
publish (Context _ _ _ _ _ _ _ (UnitInfo roots _ _ _ _ _ _)) scope name value ready =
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
  [a, b, c] -> helper "mlf.construct.3" [LImm tag, a, b, c]
  [a, b, c, d] -> helper "mlf.construct.4" [LImm tag, a, b, c, d]
  [a, b, c, d, e] -> helper "mlf.construct.5" [LImm tag, a, b, c, d, e]
  [a, b, c, d, e, f] -> helper "mlf.construct.6" [LImm tag, a, b, c, d, e, f]
  [a, b, c, d, e, f, g] -> helper "mlf.construct.7" [LImm tag, a, b, c, d, e, f, g]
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
      base = W.symbol n
      terminal = base ++ ".partial"
      build = do
        captured <- L.mapM (argument ctx scope) (A.captures f)
        raw <- L.mapM (delay ctx scope) args
        let values = L.append captured raw
        if remaining == 1
          then do
            target <- useWorkerSymbol n
            shareEntry terminal (directTerminal terminal target width (W.order f)) []
            closure False terminal values
          else do
            _ <- workerEntry n f
            compactStart (compactEntry width total) (base ++ ".layout") values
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

-- Every step must select the scrutinee of the next case, or the final
-- variable. Prove the whole path before emitting any loads or captures.
projectionPath :: Context -> IR.CoreExpr -> Maybe [Int]
projectionPath (Context _ _ _ tags _ _ _ (UnitInfo _ _ layouts _ _ _ _)) term =
  let find :: XName -> Int -> [Maybe XName] -> Maybe Int
      find selected i fields = case fields of
        [] -> Nothing
        field : rest ->
          let matches = case field of
                Just n -> nameId n == nameId selected
                Nothing -> False
              next = i + 1
           in if matches then Just i else seq next (find selected next rest)
      select name fields body = do
        (tag, arity) <- M.lookup compareString name tags
        case M.lookup L.compareInt tag layouts of
          Just (_, 1, ABI.SingleCase) ->
            if arity == L.length fields
              then case body of
                IR.CVar n -> find n 0 fields
                IR.CCase (IR.CVar n) _ _ _ -> find n 0 fields
                _ -> Nothing
              else Nothing
          _ -> Nothing
      walk acc expr = case expr of
        IR.CVar _ -> Just (L.reverse acc)
        IR.CCase (IR.CVar _) _ _ [IR.CoreAlt (XConstructorPattern name fields) body] ->
          case select name fields body of
            Just index -> walk (index : acc) body
            Nothing -> Nothing
        _ -> Nothing
   in walk [] term

-- Use the same interned static list representation as constantChars.
-- The two captures are the shared base and a list of tagged field indices.
-- Only handles cross force. mlf.field handles both packed and wide layouts.
projectThunk :: LowValue -> [Int] -> Build Supply LowValue
projectThunk base path = do
  let code = "mlf.project"
      nil = 20
      cons rest index = do
        name <- constantConstructor 3 [Immediate (2 * index + 1), rest]
        result (StaticValue name)
      enter args = case args of
        [env, _] -> do
          value <- load LGc env 8
          indices <- load LGc env 16
          loop <- label
          done <- label
          r <- reserve 2
          jump loop [value, indices]
          begin loop [(r, LGc), (r + 1, LGc)]
          record <- force (LReg r)
          let cursor = LReg (r + 1)
          tagged <- load LI64 cursor 0
          index <- binary LI64 LAShr tagged (LImm 1)
          field <- helper "mlf.field" [record, index]
          rest <- load LGc cursor 8
          end <- compareValue LGc LEq rest (LImm nil)
          close (LBranch end (edge done) (LowEdge loop [field, rest]))
          begin done []
          -- Leave the leaf to the iterative thunk update loop. Forcing it
          -- here would stack one callback per composed projection.
          close (LRet [field])
        _ -> failure "invalid projection callback"
  plan <- L.foldM cons (Immediate nil) (L.reverse path)
  case plan of
    Immediate _ -> result base
    StaticValue name -> do
      indices <- handle name
      shareEntry code (Job code [LPtr, LGc] enter) []
      closure True code [base, indices]

-- Peel a ready outer record without demanding the selected field. An
-- empty remaining path returns its original handle, even if it is bottom.
delayedProjection :: Context -> Scope -> IR.CoreExpr -> XName -> String -> [Maybe XName] -> Build Supply LowValue
delayedProjection ctx scope@(Scope locals _) term base name fields =
  let ordinary = suspend ctx scope Nothing term term
   in case (IM.lookup (nameId base) locals, projectionPath ctx term) of
        (Just (UnpackedProd ctor arity fieldMap), Just (index : rest)) ->
          if eqString ctor name && arity == L.length fields
            then case IM.lookup index fieldMap of
              Just (FieldBoxed fv _) -> projectThunk fv rest
              Just (FieldDouble d) -> if L.null rest then boxDouble d else ordinary
              Nothing -> ordinary
            else ordinary
        (Just place, Just path@(index : rest)) -> do
          v <- operand place
          let project = load LGc v (Case.fieldOffset (L.length fields) index) >>= (\field -> projectThunk field rest)
          if knownBinding place
            then project
            else do
              start <- reserve 3
              L.mapM_ emit (H.readyTest start v)
              ifReady (LReg (start + 2)) project (projectThunk v path)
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
  IR.CCase (IR.CVar base) _ _ [IR.CoreAlt (XConstructorPattern name fields) _] ->
    delayedProjection ctx scope term base name fields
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
    v <- case values of
      [a0] -> helper "mlf.apply.1" [fn, a0]
      [a0, a1] -> helper "mlf.apply.2" [fn, a0, a1]
      _ -> runtime ("mlf_apply" ++ showInt (L.length values)) (fn : values)
    apply ctx scope v (L.snd split)

scheduleArgs :: Context -> Scope -> [Int] -> [IR.CoreExpr] -> Build Supply [LowValue]
scheduleArgs ctx scope order args =
  schedule order (L.map (evaluate ctx scope) args) (L.map (delay ctx scope) args)

workerArgs :: Context -> Scope -> A.WorkerFunction -> [IR.CoreExpr] -> Build Supply [LowValue]
workerArgs = workerArgsWith False

workerArgsWith :: Bool -> Context -> Scope -> A.WorkerFunction -> [IR.CoreExpr] -> Build Supply [LowValue]
workerArgsWith eager ctx scope f args =
  let caps = A.captures f
      strict = L.append (L.map (lookupForced ctx scope) caps) (L.map (evaluate ctx scope) args)
      lazy = L.append (L.map (argument ctx scope) caps) (L.map (delay ctx scope) args)
   in schedule (W.order f) strict (if eager then strict else lazy)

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

privateEntry :: Context -> XName -> Maybe W.PrivateEntry
privateEntry (Context _ _ _ _ _ _ _ (UnitInfo _ _ _ entries _ _ _)) name =
  IM.lookup (nameId name) entries

readStrictBits :: Context -> String -> [Bool]
readStrictBits (Context _ _ _ _ _ _ facts (UnitInfo _ _ _ _ _ readFacts _)) cname =
  W.canonicalReadBits (WW.cgfConstructorFacts facts) readFacts cname

paramIndexOf :: W.PrivateParam -> Int
paramIndexOf pp = case pp of
  W.PBoxedLazy i _ -> i
  W.PBoxedStrict i _ -> i
  W.PUnboxedDouble i _ -> i
  W.PUnboxedProd i _ _ _ _ -> i
  W.PAbsent i _ -> i

isFieldStrictDem :: D.FieldDemand -> Bool
isFieldStrictDem fd = case fd of
  D.FStrict -> True
  _ -> False

isUnboxedBinding :: Scope -> XName -> Bool
isUnboxedBinding (Scope locals _) name = case IM.lookup (nameId name) locals of
  Just (UnboxedDouble _) -> True
  Just (UnboxedInt _) -> True
  Just (UnpackedProd _ _ _) -> True
  _ -> False

data PreparedArg
  = PrepBoxed LowValue Bool
  | PrepDouble LowValue
  | PrepProd (IntMap FieldBinding)

data PrepState = PrepState !Scope !(IntMap LowValue) !(IntMap PreparedArg)

coerceFieldBinding :: D.FieldDemand -> LowType -> FieldBinding -> Build Supply FieldBinding
coerceFieldBinding fDem ty fb =
  if sameType ty LF64
    then case fb of
      FieldDouble _ -> result fb
      FieldBoxed v known -> do
        readyVal <- if known then result v else force v
        d <- unboxDouble readyVal
        result (FieldDouble d)
    else
      if isFieldStrictDem fDem
        then case fb of
          FieldDouble d -> do
            v <- boxDouble d
            result (FieldBoxed v True)
          FieldBoxed v known ->
            if known
              then result fb
              else do
                readyVal <- force v
                result (FieldBoxed readyVal True)
        else case fb of
          FieldDouble d -> do
            v <- boxDouble d
            result (FieldBoxed v True)
          FieldBoxed _ _ -> result fb

coerceUnpackedFields ::
  [(Int, D.FieldDemand, LowType)] ->
  [Int] ->
  IntMap FieldBinding ->
  Build Supply (IntMap FieldBinding)
coerceUnpackedFields liveFields fieldOrder rawMap =
  let liveSpec = IM.fromList (L.map (\(i, d, t) -> (i, (d, t))) liveFields)
      step (done, acc) fIdx =
        if IS.member fIdx done
          then result (done, acc)
          else case IM.lookup fIdx liveSpec of
            Nothing -> result (done, acc)
            Just (fDem, ty) -> case IM.lookup fIdx acc of
              Nothing -> result (done, acc)
              Just fb -> do
                fb' <- coerceFieldBinding fDem ty fb
                result (IS.insert fIdx done, IM.insert fIdx fb' acc)
   in do
        (done1, map1) <- L.foldM step (IS.empty, rawMap) fieldOrder
        (_, map2) <- L.foldM (\(d, a) (i, _, _) -> step (d, a) i) (done1, map1) liveFields
        result map2

evalProdFieldByType :: Context -> Scope -> LowType -> IR.CoreExpr -> Build Supply FieldBinding
evalProdFieldByType ctx scope ty arg =
  if sameType ty LF64
    then do
      d <- evaluateDouble ctx scope arg
      result (FieldDouble d)
    else do
      v <- evaluate ctx scope arg
      result (FieldBoxed v True)

-- Three-phase product field evaluation matching Codegen.hs:2335-2380 and P1-2:
--   Phase 1: declared/wrapper strict bits left-to-right (including FAbs);
--   Phase 2: consumer-demanded lazy fields in exact fieldOrder (including FAbs);
--   Phase 3: remaining live fields (FLazy suspended via delay).
unpackProdFromArgs ::
  Context ->
  Scope ->
  [(Int, D.FieldDemand, LowType)] ->
  [Int] ->
  [Bool] ->
  [IR.CoreExpr] ->
  Build Supply (IntMap FieldBinding)
unpackProdFromArgs ctx scope liveFields fieldOrder strictBits cArgs =
  let liveSpec = IM.fromList (L.map (\(i, d, t) -> (i, (d, t))) liveFields)
      paddedBits = if L.null strictBits then L.replicate (L.length cArgs) False else strictBits
      indexed = L.zip (L.range 0 (L.length cArgs - 1)) (L.zip paddedBits cArgs)
      argByIdx = IM.fromList indexed
      phase1 acc (fIdx, (isStrict, cArg)) =
        if L.not isStrict
          then result acc
          else case IM.lookup fIdx liveSpec of
            Nothing -> do
              _ <- evaluate ctx scope cArg
              result acc
            Just (_, ty) -> do
              fb <- evalProdFieldByType ctx scope ty cArg
              result (IM.insert fIdx fb acc)
      phase2 acc fIdx =
        if IM.member fIdx acc
          then result acc
          else case IM.lookup fIdx argByIdx of
            Nothing -> result acc
            Just (_, cArg) -> case IM.lookup fIdx liveSpec of
              Nothing -> do
                _ <- evaluate ctx scope cArg
                result acc
              Just (_, ty) -> do
                fb <- evalProdFieldByType ctx scope ty cArg
                result (IM.insert fIdx fb acc)
      phase3 acc (fIdx, fDem, ty) =
        if IM.member fIdx acc
          then result acc
          else case IM.lookup fIdx argByIdx of
            Nothing -> result acc
            Just (_, cArg) ->
              if sameType ty LF64 || isFieldStrictDem fDem
                then do
                  fb <- evalProdFieldByType ctx scope ty cArg
                  result (IM.insert fIdx fb acc)
                else do
                  v <- delay ctx scope cArg
                  result (IM.insert fIdx (FieldBoxed v False) acc)
   in do
        m1 <- L.foldM phase1 IM.empty indexed
        m2 <- L.foldM phase2 m1 fieldOrder
        L.foldM phase3 m2 liveFields

unpackProdFromHeap ::
  Context ->
  String ->
  Int ->
  [(Int, D.FieldDemand, LowType)] ->
  [Int] ->
  LowValue ->
  Build Supply (IntMap FieldBinding)
unpackProdFromHeap ctx ctor arity liveFields fieldOrder val =
  let canonBits = readStrictBits ctx ctor
      loadOne acc (fIdx, _, _) = do
        raw <- load LGc val (Case.fieldOffset arity fIdx)
        let known = L.fromMaybe False (L.at fIdx canonBits)
        result (IM.insert fIdx (FieldBoxed raw known) acc)
   in do
        rawMap <- L.foldM loadOne IM.empty liveFields
        coerceUnpackedFields liveFields fieldOrder rawMap

-- Unpack a ParamUnboxedProd argument preserving exact scrutiny & panic order.
-- Even when liveFields == [] (all FAbs, e.g. `case p of Pair _ _ -> 42`),
-- the fallback ALWAYS evaluates `arg` so scrutiny of `p` is never skipped.
unpackProdArg ::
  Context ->
  Scope ->
  String ->
  Int ->
  [(Int, D.FieldDemand, LowType)] ->
  [Int] ->
  IR.CoreExpr ->
  Build Supply (IntMap FieldBinding)
unpackProdArg ctx@(Context _ _ _ _ _ _ facts (UnitInfo roots _ _ _ _ _ _)) scope@(Scope locals _) ctor arity liveFields fieldOrder arg =
  let fromHeap = do
        val <- evaluate ctx scope arg
        unpackProdFromHeap ctx ctor arity liveFields fieldOrder val
      stepSeq first next = case first of
        IR.CVar x ->
          if isUnboxedBinding scope x
            then unpackProdArg ctx scope ctor arity liveFields fieldOrder next
            else do
              v <- evaluate ctx scope first
              unpackProdArg ctx (markForced scope first v) ctor arity liveFields fieldOrder next
        _ -> do
          v <- evaluate ctx scope first
          unpackProdArg ctx (markForced scope first v) ctor arity liveFields fieldOrder next
   in case arg of
        IR.CVar v -> case IM.lookup (nameId v) locals of
          Just (UnpackedProd ctor' _ existingMap) ->
            if eqString ctor ctor'
              then do
                let pick acc (fIdx, _, _) = case IM.lookup fIdx existingMap of
                      Just fb -> result (IM.insert fIdx fb acc)
                      Nothing -> failure ("missing live field in unpacked product " ++ ctor)
                rawMap <- L.foldM pick IM.empty liveFields
                coerceUnpackedFields liveFields fieldOrder rawMap
              else fromHeap
          _ -> fromHeap
        -- A strict constructor can arrive as nested let/seq pairs after
        -- inlining. Enter only the named RHS that the very next step forces.
        -- Keep the binding local to this argument and preserve field order.
        IR.CLet n _ rhs body -> case IR.isSeqCore body of
          Just (IR.CVar used, next) ->
            if nameId n == nameId used && L.not (skipLet ctx n) && L.not (IM.member (nameId n) roots)
              then do
                value <- evaluate ctx scope rhs
                unpackProdArg ctx (addLocal scope n value True) ctor arity liveFields fieldOrder next
              else fromHeap
          _ -> fromHeap
        IR.CCase _ _ _ _ -> case IR.isSeqCore arg of
          Just (first, next) -> stepSeq first next
          Nothing -> fromHeap
        _ -> case WW.matchStrictWrapperCore (WW.cgfStrictWrappers facts) arg of
          Just (WW.StrictCtorCall ctor' bits cArgs) ->
            if eqString ctor ctor' && L.length cArgs == arity && L.length bits == arity
              then unpackProdFromArgs ctx scope liveFields fieldOrder bits cArgs
              else fromHeap
          Nothing -> case IR.applications arg of
            (IR.CPrim PSeq, [first, next]) -> stepSeq first next
            (IR.CCon ctor', cArgs) ->
              if eqString ctor ctor' && L.length cArgs == arity
                then
                  let declBits = CF.constructorStrictBits (WW.cgfConstructorFacts facts) ctor'
                   in unpackProdFromArgs ctx scope liveFields fieldOrder declBits cArgs
                else fromHeap
            _ -> fromHeap

emitUnpackedProdOperands :: [(Int, D.FieldDemand, LowType)] -> IntMap FieldBinding -> Build Supply [(LowType, LowValue)]
emitUnpackedProdOperands liveFields fMap =
  L.mapM
    ( \(fIdx, fDem, ty) -> case IM.lookup fIdx fMap of
        Nothing -> failure "missing unpacked product field at call site"
        Just fb -> do
          fb' <- coerceFieldBinding fDem ty fb
          case fb' of
            FieldDouble d -> result (LF64, d)
            FieldBoxed v _ -> result (LGc, v)
    )
    liveFields

-- Strictly execute wsEvalOrder (interleaving ForceCapture, ForceParam,
-- UnpackParam) BEFORE marshalling physical operands and 4-ABI tail padding.
-- All accumulator maps and operand-marshalling loops are strictly forced and
-- tail-recursive so wide private calls run in O(1) C stack (R6 P1).
preparePrivateArgs ::
  Context ->
  Scope ->
  A.WorkerFunction ->
  W.PrivateEntry ->
  [IR.CoreExpr] ->
  Build Supply [(LowType, LowValue)]
preparePrivateArgs ctx scope f entry args =
  let caps = A.captures f
      indexList xs =
        let go i acc rest =
              seq
                i
                ( seq
                    acc
                    ( case rest of
                        [] -> acc
                        x : more ->
                          let next = IM.insert i x acc
                              i1 = i + 1
                           in seq next (seq i1 (go i1 next more))
                    )
                )
         in go 0 IM.empty xs
      capByIdx = indexList caps
      argByIdx = indexList args
      specByIdx = IM.fromList (L.map (\pp -> (paramIndexOf pp, pp)) (W.peParams entry))
      mkState s fc pp =
        seq s (seq fc (seq pp (result (PrepState s fc pp))))
      runStep curScope fCaps pParams step = case step of
        D.ForceCapture ci -> case IM.lookup ci capByIdx of
          Nothing -> mkState curScope fCaps pParams
          Just capName -> do
            v <- lookupForced ctx curScope capName
            mkState (addLocal curScope capName v True) (IM.insert ci v fCaps) pParams
        D.ForceParam idx -> case IM.lookup idx argByIdx of
          Nothing -> mkState curScope fCaps pParams
          Just arg -> case IM.lookup idx specByIdx of
            Just (W.PUnboxedDouble _ _) -> do
              d <- evaluateDouble ctx curScope arg
              mkState curScope fCaps (IM.insert idx (PrepDouble d) pParams)
            Just (W.PUnboxedProd _ _ ctor arity fields) -> do
              fMap <- unpackProdArg ctx curScope ctor arity fields [] arg
              mkState curScope fCaps (IM.insert idx (PrepProd fMap) pParams)
            _ -> do
              v <- evaluate ctx curScope arg
              mkState (markForced curScope arg v) fCaps (IM.insert idx (PrepBoxed v True) pParams)
        D.UnpackParam idx _ _ fieldOrder -> case IM.lookup idx argByIdx of
          Nothing -> mkState curScope fCaps pParams
          Just arg -> case IM.lookup idx specByIdx of
            Just (W.PUnboxedProd _ _ ctor arity fields) -> do
              fMap <- unpackProdArg ctx curScope ctor arity fields fieldOrder arg
              mkState curScope fCaps (IM.insert idx (PrepProd fMap) pParams)
            _ -> do
              v <- evaluate ctx curScope arg
              mkState (markForced curScope arg v) fCaps (IM.insert idx (PrepBoxed v True) pParams)
      runSteps (PrepState curScope fCaps pParams) steps =
        seq
          curScope
          ( seq
              fCaps
              ( seq
                  pParams
                  ( case steps of
                      [] -> result (PrepState curScope fCaps pParams)
                      step : more -> do
                        next <- runStep curScope fCaps pParams step
                        runSteps next more
                  )
              )
          )
      marshalCap curScope forcedCaps ci capName = case IM.lookup ci forcedCaps of
        Just v -> result (LGc, v)
        Nothing -> do
          v <- argument ctx curScope capName
          result (LGc, v)
      marshalParam curScope preparedParams pp = case pp of
        W.PAbsent _ _ -> result []
        W.PBoxedLazy idx _ -> case IM.lookup idx preparedParams of
          Just (PrepBoxed v _) -> result [(LGc, v)]
          Just (PrepDouble d) -> do
            v <- boxDouble d
            result [(LGc, v)]
          _ -> case IM.lookup idx argByIdx of
            Nothing -> failure "missing WW lazy parameter"
            Just arg -> do
              v <- delay ctx curScope arg
              result [(LGc, v)]
        W.PBoxedStrict idx _ -> case IM.lookup idx preparedParams of
          Just (PrepBoxed v known) -> do
            v' <- if known then result v else force v
            result [(LGc, v')]
          Just (PrepDouble d) -> do
            v <- boxDouble d
            result [(LGc, v)]
          _ -> case IM.lookup idx argByIdx of
            Nothing -> failure "missing WW strict parameter"
            Just arg -> do
              v <- evaluate ctx curScope arg
              result [(LGc, v)]
        W.PUnboxedDouble idx _ -> case IM.lookup idx preparedParams of
          Just (PrepDouble d) -> result [(LF64, d)]
          Just (PrepBoxed v known) -> do
            v' <- if known then result v else force v
            d <- unboxDouble v'
            result [(LF64, d)]
          _ -> case IM.lookup idx argByIdx of
            Nothing -> failure "missing WW double parameter"
            Just arg -> do
              d <- evaluateDouble ctx curScope arg
              result [(LF64, d)]
        W.PUnboxedProd idx _ ctor arity fields -> case IM.lookup idx preparedParams of
          Just (PrepProd fMap) -> emitUnpackedProdOperands fields fMap
          _ -> case IM.lookup idx argByIdx of
            Nothing -> failure "missing WW product parameter"
            Just arg -> do
              fMap <- unpackProdArg ctx curScope ctor arity fields [] arg
              emitUnpackedProdOperands fields fMap
      prependSlots revAcc slots =
        L.foldlStrict (\acc slot -> let next = slot : acc in seq slot (seq next next)) revAcc slots
      marshalCaps afterScope forcedCaps ci revAcc remaining =
        seq
          ci
          ( seq
              revAcc
              ( case remaining of
                  [] -> result revAcc
                  capName : more -> do
                    slot <- marshalCap afterScope forcedCaps ci capName
                    let nextAcc = slot : revAcc
                        nextCi = ci + 1
                     in seq slot (seq nextAcc (seq nextCi (marshalCaps afterScope forcedCaps nextCi nextAcc more)))
              )
          )
      marshalParams afterScope preparedParams revAcc remaining =
        seq
          revAcc
          ( case remaining of
              [] -> result revAcc
              pp : more -> do
                slots <- marshalParam afterScope preparedParams pp
                let nextAcc = prependSlots revAcc slots
                 in seq nextAcc (marshalParams afterScope preparedParams nextAcc more)
          )
      appendPadding revAcc =
        let addMany n val acc =
              seq
                n
                ( seq
                    acc
                    ( if n <= 0
                        then acc
                        else
                          let next = val : acc
                           in seq next (addMany (n - 1) val next)
                    )
                )
            withGP = addMany (W.pePadGP entry) (LGc, LImm 0) revAcc
         in addMany (W.pePadFP entry) (LF64, LBits 0) withGP
   in do
        PrepState afterScope forcedCaps preparedParams <-
          runSteps (PrepState scope IM.empty IM.empty) (W.peEvalOrder entry)
        revCaps <- marshalCaps afterScope forcedCaps 0 [] caps
        revParams <- marshalParams afterScope preparedParams revCaps (W.peParams entry)
        let revAll = appendPadding revParams
         in seq revAll (result (L.reverse revAll))

-- The same named application may occur at the end of a function or
-- inside a strict expression. A scalar result already dominates the
-- next instruction, so only branching expressions need a join there.
namedCall ::
  forall a.
  Context ->
  Scope ->
  IR.CoreExpr ->
  XName ->
  [IR.CoreExpr] ->
  (String -> [(LowType, LowValue)] -> W.ReturnConv -> Build Supply a) ->
  (LowValue -> Build Supply a) ->
  Build Supply a
namedCall ctx@(Context _ _ _ _ (NativeBindings _ factories direct fallbacks) _ facts _) scope term n args enter done =
  let id = nameId n
      count = L.length args
      wrappers = WW.cgfStrictWrappers facts
      matched = if IM.member id wrappers then WW.matchStrictWrapperCore wrappers term else Nothing
      generic = do
        fn <- lookupForced ctx scope n
        v <- apply ctx scope fn args
        done v
      saturated symbol values retConv rest = case rest of
        [] -> enter symbol values retConv
        _ -> case retConv of
          W.RetBoxed -> do
            fn <- call LGc (LSymbol symbol) values
            value <- apply ctx scope fn rest
            done value
          _ -> failure ("oversaturated non-boxed worker " ++ symbol)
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
                  saturated (Entry.directSymbol dw) (L.map boxed values) W.RetBoxed (L.snd split)
                else generic
            Nothing -> case worker ctx n of
              Just f ->
                let arity = L.length (A.parameters f)
                    callBoxed actual rest = do
                      boxedArgs <- workerArgs ctx scope f actual
                      sym <- useWorkerSymbol n
                      saturated sym (L.map boxed boxedArgs) W.RetBoxed rest
                    callScalar actual rest = case privateEntry ctx n of
                      Just entry ->
                        if W.pePlainBoxed entry
                          then callBoxed actual rest
                          else case W.peReturn entry of
                            W.RetBoxed -> do
                              privArgs <- preparePrivateArgs ctx scope f entry actual
                              sym <- if W.peNeedsAdapter entry then result (W.peSymbol entry) else useWorkerSymbol n
                              saturated sym privArgs W.RetBoxed rest
                            W.RetDouble ->
                              if L.null rest
                                then do
                                  privArgs <- preparePrivateArgs ctx scope f entry actual
                                  enter (W.peSymbol entry) privArgs W.RetDouble
                                else callBoxed actual rest
                            _ ->
                              -- Escaping / non-case consumer of a CPR worker routes through its boxed adapter.
                              callBoxed actual rest
                      Nothing -> callBoxed actual rest
                 in if count < arity
                      then case partialWorker ctx scope n f args of
                        Just build -> do
                          value <- build
                          done value
                        Nothing -> generic
                      else
                        if count == arity
                          then callScalar args []
                          else
                            let split = L.splitAt arity args
                             in callScalar (L.fst split) (L.snd split)
              Nothing -> generic

callWorker :: String -> [(LowType, LowValue)] -> W.ReturnConv -> Build Supply LowValue
callWorker symbol values retConv = case retConv of
  W.RetBoxed -> call LGc (LSymbol symbol) values
  W.RetDouble -> do
    d <- call LF64 (LSymbol symbol) values
    boxDouble d
  _ -> failure ("unexpected boxed callWorker on " ++ symbol)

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
caseOf ctx@(Context _ _ _ _ _ _ _ (UnitInfo _ _ layouts _ _ _ _)) scope dest value alternatives =
  let collect (arms, def) (IR.CoreAlt pat body) = case pat of
        XDefaultPattern name -> case def of
          Nothing -> result (arms, Just (name, body))
          Just _ -> failure "duplicate default alternative"
        XConstructorPattern name fields -> do
          pair <- constructor ctx name
          block <- label
          if L.snd pair == L.length fields
            then result (Alternative (L.fst pair) block (readStrictBits ctx name) fields body : arms, def)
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
            plans <- casePlans
            let ordered = L.reverse arms
            needsDefault <- Case.dispatchPlanned plans layouts value (L.isJust def) other (L.map branchFor ordered)
            L.mapM_ generate ordered
            if needsDefault then do begin other []; fallback def else result ()

data JoinBody = JoinBody Int [XName] [Int] [LowType] IR.CoreExpr

joins :: Context -> Scope -> Exit -> IR.JoinKind -> Bool -> [(XName, [(IR.RuntimeRep, XName)], IR.CoreExpr)] -> IR.CoreExpr -> Build Supply ()
joins ctx@(Context fs _ strings tags (NativeBindings _ _ direct _) _ facts (UnitInfo _ _ layouts _ _ _ _)) scope@(Scope locals _) dest kind recursiveGroup defs body =
  let knownWhnf =
        L.foldlStrict
          (\s (k, b) -> if knownBinding b then IS.insert k s else s)
          (IM.keysSet strings)
          (IM.toList locals)
      lookupFamily cname = case M.lookup compareString cname tags of
        Just (tag, _) -> case M.lookup L.compareInt tag layouts of
          Just (fid, fsize, _) -> Just (fid, fsize)
          Nothing -> Nothing
        Nothing -> Nothing
      directDemands = IM.map (\dw -> (ABI.directWorkerArity dw, ABI.directWorkerStrictOrder dw)) direct
      orders =
        D.joinStrictOrderWithFacts
          (WW.cgfConstructorFacts facts)
          (WW.cgfStrictWrappers facts)
          (D.contextFromJoinKind kind)
          knownWhnf
          lookupFamily
          directDemands
          fs
          recursiveGroup
          defs
      prepare (outer, planned) (name, params, rhs) = do
        i <- label
        let names = L.map L.snd params
            order = IM.findWithDefault [] (nameId name) orders
            orderSet = IS.fromList order
            paramType (idx, (rep, p)) =
              if IS.member idx orderSet && isIntJoinParam facts scope name idx rep p rhs body defs
                then LI64
                else LGc
            paramTypes = L.map paramType (L.zip (L.range 0 (L.length params - 1)) params)
            extended = setTarget outer name (Target i (L.length names) order paramTypes)
        result (extended, JoinBody i names order paramTypes rhs : planned)
      generate outer (JoinBody i names order paramTypes rhs) = do
        ids <- L.mapM (\_ -> fresh) names
        let bindOne env (idx, ((n, r), ty)) =
              if sameType ty LI64
                then addBinding env n (UnboxedInt (LReg r))
                else addLocal env n (LReg r) (L.any (\k -> k == idx) order)
            inner = L.foldlStrict bindOne outer (L.zip (L.range 0 (L.length names - 1)) (L.zip (L.zip names ids) paramTypes))
        begin i (L.zip ids paramTypes)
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
    Just (Target target arity order paramTypes) ->
      if arity == L.length args
        then do
          let strictArg (ty, arg) = if sameType ty LI64 then evaluateInt 16 ctx scope arg else evaluate ctx scope arg
          actual <- schedule order (L.map strictArg (L.zip paramTypes args)) (L.map (delay ctx scope) args)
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
skipLet ctx@(Context _ excluded _ _ _ _ _ (UnitInfo roots _ _ _ _ _ _)) name =
  (IS.member (nameId name) excluded && L.not (IM.member (nameId name) roots)) || L.isJust (worker ctx name)

knownInScope :: Scope -> Int -> Bool
knownInScope (Scope locals _) nid = case IM.lookup nid locals of
  Just place -> knownBinding place
  Nothing -> False

directDoubleWorker :: Context -> XName -> [IR.CoreExpr] -> Maybe (A.WorkerFunction, W.PrivateEntry)
directDoubleWorker ctx callee args = case (worker ctx callee, privateEntry ctx callee) of
  (Just f, Just entry) -> case W.peReturn entry of
    W.RetDouble -> if L.length args == L.length (A.parameters f) then Just (f, entry) else Nothing
    _ -> Nothing
  _ -> Nothing

bindLet :: Context -> Scope -> XName -> IR.CoreExpr -> Build Supply Scope
bindLet ctx@(Context _ _ _ _ _ _ _ (UnitInfo roots _ _ _ _ _ _)) scope name rhs =
  if skipLet ctx name
    then result scope
    else case rhs of
      IR.CVar n -> do
        place <- binding ctx scope n
        case place of
          UnboxedDouble d ->
            if IM.member (nameId name) roots
              then do
                value <- boxDouble d
                publish ctx scope name value True
              else result (addBinding scope name (UnboxedDouble d))
          UnboxedInt w ->
            if IM.member (nameId name) roots
              then do
                value <- boxIntWord w
                publish ctx scope name value True
              else result (addBinding scope name (UnboxedInt w))
          _ -> do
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
lowerLets ctx@(Context _ _ _ _ _ _ _ (UnitInfo roots analyze _ _ _ _ _)) scope dest pending skip name rhs body =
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
      letCpr = case dest of
        StateResult _ _ -> Nothing
        DirectResult _ -> Nothing
        DirectWorker -> Nothing
        IOAction _ _ -> Nothing
        _ -> matchLetParts ctx scope dest name rhs body
      forwardTail =
        if skip > 0
          then (Nothing, skip - 1)
          else case W.tailReturnForwardStepWith blocked (knownInScope scope) (IR.CLet name IR.RepPtr rhs body) of
            W.ForwardTo inner -> (Just inner, 0)
            W.NoForward k -> (Nothing, k)
      (immediate, nextSkip) = case dest of
        Return -> forwardTail
        ReturnDouble -> forwardTail
        ReturnParts _ _ -> forwardTail
        StateResult _ _ ->
          (if IM.member (nameId name) roots then Nothing else singleStateUse name rhs body, 0)
        _ -> (Nothing, 0)
      enter local n = do
        value <- lookupForced ctx local n
        result (addLocal local n value True)
   in if skipLet ctx name
        then next scope remaining (if skip > 0 then skip - 1 else 0)
        else case letCpr of
          Just emitCpr -> emitCpr
          Nothing -> case immediate of
            Just action -> lower ctx scope dest action
            Nothing ->
              if L.not demandable || IM.member (nameId name) roots || isFactory ctx rhs
                then ordinary remaining nextSkip
                else case demand of
                  A.LetDemands entry rest -> case forcePrefix ctx scope name (A.demandNames entry) of
                    Nothing -> ordinary rest nextSkip
                    Just prefix -> do
                      local <- L.foldM enter scope prefix
                      if isWordExpr rhs && shouldUnboxLocalInt local name body
                        then do
                          w <- evaluateInt 16 ctx local rhs
                          next (addBinding local name (UnboxedInt w)) rest nextSkip
                        else do
                          operand <- doubleOperand ctx local rhs
                          case operand of
                            ScalarDouble d _ -> next (addBinding local name (UnboxedDouble d)) rest nextSkip
                            BoxedOperand v -> next (addLocal local name v True) rest nextSkip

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

statePartsSymbol :: XName -> String
statePartsSymbol n = "mlf.st.parts." ++ showInt (nameId n)

-- Inspect only the constructor at the end of the original let/seq spine.
-- Lowering still visits every binding and demand in its original order.
returnedProduct :: Context -> IR.CoreExpr -> Maybe W.ReturnConv
returnedProduct (Context _ _ _ tags _ _ facts (UnitInfo _ _ layouts _ _ _ _)) expr =
  let product c width = case M.lookup compareString c tags of
        Just (tag, arity) -> case M.lookup L.compareInt tag layouts of
          Just (_, 1, _) -> if arity == width && (arity == 1 || arity == 2) then Just (W.RetProd c tag arity) else Nothing
          _ -> Nothing
        _ -> Nothing
      returned val = case val of
        IR.CLet _ _ _ body -> returned body
        IR.CCase _ _ _ _ -> case IR.isSeqCore val of
          Just (_, body) -> returned body
          _ -> Nothing
        _ -> case IR.applications val of
          (IR.CCon c, args) -> product c (L.length args)
          _ -> case WW.matchStrictWrapperCore (WW.cgfStrictWrappers facts) val of
            Just (WW.StrictCtorCall c _ args) -> product c (L.length args)
            _ -> Nothing
   in returned expr

-- One concrete return identifies a candidate. The single-constructor
-- family and the immediately scrutinising caller justify the layout.
-- Other exits may still yield a lazy value, including the fuel fallback.
stateProduct :: Context -> A.WorkerFunction -> Maybe W.ReturnConv
stateProduct ctx f =
  let first a b = case a of
        Just _ -> a
        Nothing -> b
      alternatives arms = case arms of
        [] -> Nothing
        IR.CoreAlt _ body : rest -> first (walk body) (alternatives rest)
      walk term = case term of
        IR.CLet _ _ _ body -> walk body
        IR.CLetRec _ body -> walk body
        IR.CCase _ _ _ arms -> alternatives arms
        IR.CJoin IR.JoinST _ _ rhs body -> first (walk body) (walk rhs)
        IR.CApp (IR.CPrim PSTReturn) val -> returnedProduct ctx val
        IR.CApp (IR.CApp (IR.CPrim PSTBind) _) (IR.CLam _ _ body) -> walk body
        IR.CApp (IR.CApp (IR.CApp (IR.CPrim PIfThenElse) _) yes) no -> first (walk yes) (walk no)
        _ -> Nothing
   in walk (A.functionBody f)

finishState :: Context -> Exit -> LowValue -> Build Supply ()
finishState ctx next v = case next of
  ReturnParts _ shape -> do
    ready <- force v
    unpackBoxedReturn ctx shape ready
  _ -> finish next v

-- Only a saturated call made while executing an action enters this
-- private worker. The ordinary entry still builds a reusable descriptor.
-- Limit the number of nested binds on the machine stack. On exhaustion
-- hand the unexecuted action to the runtime's explicit continuation stack.
stateJob :: Context -> XName -> A.WorkerFunction -> String -> Exit -> Job
stateJob ctx n f symbol dest =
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
          sym <- useWorkerSymbol n
          action <- call LGc (LSymbol sym) (L.map boxed args)
          value <- runtime "mlf_execute_st_lazy" [action]
          finishState ctx dest value
          begin fast []
          let local = localScope names args (W.order f)
          lower ctx local (StateResult (StateFrame count fuel) dest) (A.functionBody f)
   in Job symbol (LI64 : L.replicate count LGc) enter

callState :: Context -> Scope -> StateDepth -> Exit -> XName -> A.WorkerFunction -> [IR.CoreExpr] -> Build Supply ()
callState ctx scope depth next n f args = do
  supply <- state
  case supply of
    Supply serial jobs defs pool (EntryTable entries terminals states shared promoted used) refs ->
      if IS.member (nameId n) states
        then result ()
        else do
          let table = EntryTable entries terminals (IS.insert (nameId n) states) shared promoted used
          set (Supply serial (stateJob ctx n f (stateSymbol n) Return : jobs) defs pool table refs)
  let tailCall = case next of
        Return -> True
        _ -> False
  actual <- stateArgs ctx scope depth tailCall f args
  let target = LSymbol (stateSymbol n)
  case next of
    Return -> close (LTail target actual)
    _ -> do
      v <- call LGc target actual
      finishState ctx next v

stateArgs :: Context -> Scope -> StateDepth -> Bool -> A.WorkerFunction -> [IR.CoreExpr] -> Build Supply [(LowType, LowValue)]
stateArgs ctx scope depth tailCall f args = do
  values <- workerArgs ctx scope f args
  -- Equal-width state frames always permit a real tail transfer, even
  -- with stack arguments. They need no additional depth allowance.
  fuel <- case depth of
    StateEntry -> result (LImm 512)
    StateFrame count current ->
      let step = binary LI64 LSub current (LImm 1)
       in if tailCall && count == L.length values then result current else step
  result ((LI64, fuel) : L.map boxed values)

-- Recursive calls at the same width transfer directly, using the same
-- depth rule as ordinary state jobs. A non-tail bind still consumes fuel.
statePartsCall :: Context -> Scope -> StateDepth -> Bool -> XName -> A.WorkerFunction -> W.ReturnConv -> [IR.CoreExpr] -> Build Supply [(LowType, LowValue)]
statePartsCall ctx scope depth tailCall n f shape args = do
  let symbol = statePartsSymbol n
  shareEntry symbol (stateJob ctx n f symbol (ReturnParts n shape)) []
  stateArgs ctx scope depth tailCall f args

-- Neither descriptor construction nor an escaping binder may use the
-- strict entry. Emit a single copy of the consumer in the caller's frame.
stateProductBind :: Context -> Scope -> StateDepth -> Exit -> IR.CoreExpr -> IR.CoreExpr -> Maybe (Build Supply ())
stateProductBind ctx scope depth next action cont = case cont of
  IR.CLam p _ (IR.CCase (IR.CVar scrut) Nothing _ alts@[IR.CoreAlt (XConstructorPattern ctor names) body]) ->
    case IR.applications action of
      (IR.CVar n, args@(_ : _)) -> case worker ctx n of
        Just f -> case stateProduct ctx f of
          Just shape ->
            if nameId p
              == nameId scrut
              && L.length args
              == L.length (A.parameters f)
              && W.matchesReturnConv shape Nothing alts
              && W.altBodiesFreeOfUnbounded p alts
              then
                Just
                  ( do
                      actual <- statePartsCall ctx scope depth False n f shape args
                      fields <- callPartsRaw (statePartsSymbol n) (W.returnTypesOf shape) actual
                      let inner = bindReturnedFields names (readStrictBits ctx ctor) scope fields
                      lower ctx inner (StateResult depth next) body
                  )
              else Nothing
          Nothing -> Nothing
        Nothing -> Nothing
      _ -> Nothing
  _ -> Nothing

-- Reads and returns pass through arbitrary lazy payloads.
stateReady :: IR.CoreExpr -> Bool
stateReady action = case IR.applications action of
  (IR.CPrim PNewSTArray, [_, _]) -> True
  (IR.CPrim PWriteSTArray, [_, _, _]) -> True
  (IR.CPrim PLengthSTArray, [_]) -> True
  (IR.CPrim PFreezeSTArray, [_]) -> True
  _ -> False

-- Decide whether `delay ctx scope valExpr` is guaranteed to produce a canonical
-- WHNF handle that can never live in the nursery. Respects local shadowing and
-- consumes final refined ww0/ww1 ScalarHints carried in Context's CodegenFacts.
canSkipNativeSTWriteBarrier :: Context -> Scope -> IR.CoreExpr -> Bool
canSkipNativeSTWriteBarrier ctx@(Context _ _ strings tags _ _ facts _) scope@(Scope locals _) valExpr =
  let hints = WW.cgfScalarHints facts
      hintExempt nid = case IM.lookup nid hints of
        Just h -> SH.isNurseryExemptHint h
        Nothing -> False
   in case valExpr of
        IR.CInt _ -> True
        IR.CBool _ -> True
        IR.CDouble _ -> True
        IR.CString _ -> True
        IR.CCon c -> case M.lookup compareString c tags of
          Just (tag, 0) -> tag >= 0 && tag < 1152921504606846976
          _ -> False
        IR.CVar n ->
          let nid = nameId n
           in case IM.lookup nid locals of
                Just place -> case place of
                  UnboxedDouble _ -> True
                  UnboxedInt _ -> False
                  Bound _ known -> known && hintExempt nid
                  Projection _ _ known -> known && hintExempt nid
                  UnpackedProd _ _ _ -> False
                Nothing ->
                  if L.isJust (worker ctx n)
                    then False
                    else IM.member nid strings
        IR.CApp (IR.CPrim PTextFromChars) (IR.CApp (IR.CPrim PTextToChars) (IR.CString _)) -> True
        IR.CApp _ _ -> case IR.applications valExpr of
          (IR.CPrim PIfThenElse, [_, yes, no]) ->
            totalValue ctx scope valExpr
              && canSkipNativeSTWriteBarrier ctx scope yes
              && canSkipNativeSTWriteBarrier ctx scope no
          (IR.CPrim PSeq, [_, next]) ->
            totalValue ctx scope valExpr
              && canSkipNativeSTWriteBarrier ctx scope next
          (IR.CPrim _, _) ->
            totalValue ctx scope valExpr
              && SH.canSkipWriteBarrier tags M.empty hints True valExpr
          _ -> False
        _ -> False

-- Ordinary actions return their lazy value. A private product exit carries
-- the immediate consumer's case demand. Keep all joins in the caller's CFG.
stepState :: Context -> Scope -> StateDepth -> Exit -> IR.CoreExpr -> Build Supply ()
stepState ctx scope depth next term =
  let ordinary = do
        action <- evaluate ctx scope term
        value <- runtime "mlf_execute_st_lazy" [action]
        finishState ctx next value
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
          finishState ctx next value
   in case IR.applications term of
        (IR.CPrim PSTBind, [act, cont]) -> case stateProductBind ctx scope depth next act cont of
          Just emitParts -> emitParts
          Nothing -> do
            v <- valueIn (StateResult depth) ctx scope act
            follow scope v (stateReady act) cont
        (IR.CPrim PSTReturn, [val]) -> case next of
          ReturnParts _ shape ->
            let opaque = do
                  ready <- evaluate ctx scope val
                  unpackBoxedReturn ctx shape ready
             in case returnedProduct ctx val of
                  Just other -> if W.sameReturnConv shape other then lower ctx scope next val else opaque
                  Nothing -> opaque
          _ -> do
            value <- delay ctx scope val
            finish next value
        (IR.CVar n, args) -> case worker ctx n of
          Just f ->
            if L.length args == L.length (A.parameters f)
              then case next of
                ReturnParts owner shape ->
                  let compatible = case stateProduct ctx f of
                        Just other -> W.sameReturnConv shape other
                        Nothing -> False
                   in if nameId n == nameId owner || compatible
                        then do
                          actual <- statePartsCall ctx scope depth True n f shape args
                          close (LTail (LSymbol (statePartsSymbol n)) actual)
                        else callState ctx scope depth next n f args
                _ -> callState ctx scope depth next n f args
              else ordinary
          Nothing -> ordinary
        (IR.CPrim p, args) ->
          let skipStWb = case (p, args) of
                (PWriteSTArray, [_, _, valExpr]) -> canSkipNativeSTWriteBarrier ctx scope valExpr
                _ -> False
           in case E.stateOperationWith skipStWb p (L.map (evaluate ctx scope) args) (L.map (delay ctx scope) args) of
                Just direct -> do
                  value <- direct
                  finishState ctx next value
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
ioModes (Context _ _ _ _ _ _ _ (UnitInfo _ _ _ _ modes _ _)) = modes

directIO :: Context -> IR.CoreExpr -> Bool
directIO ctx = Core.isDirectIOActionWith (ioModes ctx)

ioSymbol :: XName -> String
ioSymbol n = "mlf.io.worker." ++ showInt (nameId n)

readyIOSymbol :: XName -> String
readyIOSymbol n = "mlf.io.ready." ++ showInt (nameId n)

-- Restrict duplication to table operations, byte-array pipelines or a
-- byte read feeding a worker directly. A single-buffer fold can otherwise
-- pass a chain of suspended accumulators into the next worker. Count
-- distinct array operands in the erased syntax: ordinary binder
-- representations need not survive in the checked object cache key.
readyIO :: Context -> Core.DirectIOMode -> A.WorkerFunction -> Bool
readyIO (Context _ _ _ _ _ entry _ _) mode f = case (entry, mode) of
  (FusedEntry _, Core.DirectIOVal) ->
    let names = L.append (A.captures f) (A.parameters f)
        count = L.length names
        body = A.functionBody f
        arrays = [PReadByteArray, PWriteByteArray, PReadDoubleArray, PWriteDoubleArray, PReadIntArray, PWriteIntArray]
        -- A byte stage may hand off the buffers without indexing them
        -- itself. Look for two named actions sequenced by a bind.
        pipeline first pending = case pending of
          [] -> False
          IR.CApp (IR.CPrim p) (IR.CVar n) : rest ->
            if L.elem Prim.eqPrimitive p arrays
              then case first of
                Nothing -> pipeline (Just n) rest
                Just a -> if nameId a == nameId n then pipeline first rest else True
              else pipeline first rest
          IR.CApp (IR.CApp (IR.CPrim PIOBind) act) (IR.CLam _ _ next) : rest -> case (IR.applications act, IR.applications next) of
            ((IR.CVar _, _ : _), (IR.CVar _, _ : _)) -> True
            _ -> pipeline first (act : next : rest)
          term : rest -> pipeline first (L.append (IR.subterms term) rest)
        staged = pipeline Nothing [body]
        traffic term = case term of
          IR.CLet _ _ _ rest -> traffic rest
          IR.CCase _ _ _ alts -> L.any (\(IR.CoreAlt _ rhs) -> traffic rhs) alts
          _ -> case IR.applications term of
            (IR.CPrim PIOBind, [act, IR.CLam _ _ rest]) -> case (IR.applications act, IR.applications rest) of
              ((IR.CPrim PReadByteArray, _), (IR.CVar _, _ : _)) -> True
              _ -> traffic act || traffic rest
            (IR.CPrim PIfThenElse, [_, yes, no]) -> traffic yes || traffic no
            (IR.CPrim PSeq, [_, rest]) -> traffic rest
            (IR.CPrim PReadByteArray, _) -> staged
            (IR.CPrim PWriteByteArray, _) -> staged
            (IR.CPrim PNewIntTable, _) -> True
            (IR.CPrim PReadIntTable, _) -> True
            (IR.CPrim PWriteIntTable, _) -> True
            _ -> False
     in count
          <= 16
          && L.length (W.order f)
          < count
          && Core.remainingCoreSize 512 body
          >= 0
          && traffic body
  _ -> False

-- A successful peek yields the canonical handle, possibly through an
-- indirection. Test it before any other call. On a miss use the original
-- arguments, with precisely the original demand prefix.
guardIO :: String -> [Int] -> [LowValue] -> Build Supply () -> Build Supply ()
guardIO target order values fallback = do
  slow <- label
  let strict = IS.fromList order
      check (i, value) =
        if IS.member i strict
          then result value
          else do
            v <- runtime "mlf_peek" [value]
            bits <- cast LGc LI64 v
            ok <- compareValue LI64 LNe bits (LImm 0)
            yes <- label
            branch ok yes slow
            begin yes []
            result v
  actual <- L.mapM check (L.zip (L.range 0 (L.length values - 1)) values)
  invoke Return target actual
  begin slow []
  fallback

-- Both the chunk loop and the overlapping final word operate on
-- ordinary byte array storage. All four targets allow unaligned words.
copyCell :: LowType -> LowValue -> LowValue -> LowValue -> Build Supply ()
copyCell ty src dst i = do
  from <- binary LPtr LAdd src i
  x <- load ty from 0
  to <- binary LPtr LAdd dst i
  emit (LStore ty x to 0)

copyChunk :: LowType -> Int -> LowValue -> LowValue -> LowValue -> Build Supply ()
copyChunk ty width src dst limit = do
  loop <- label
  body <- label
  done <- label
  pos <- fresh
  jump loop [LImm 0]
  begin loop [(pos, LI64)]
  let i = LReg pos
  more <- compareValue LI64 LULt i limit
  branch more body done
  begin body []
  copyCell ty src dst i
  next <- binary LI64 LAdd i (LImm width)
  jump loop [next]
  begin done []

-- The kernel matcher checks references but raw Core can reuse a binder
-- id. A callback must not change the meaning of an address or back edge.
canCopyBytes :: XName -> A.WorkerFunction -> Bool
canCopyBytes self f = case K.byteCopy self f of
  Nothing -> False
  Just params -> case IR.applications (A.functionBody f) of
    (IR.CPrim PIfThenElse, [_, step, _]) -> case IR.applications step of
      (IR.CPrim PIOBind, [_, IR.CLam cell _ rest]) -> case IR.applications rest of
        (IR.CPrim PIOBind, [_, IR.CLam done _ _]) -> CG.distinctNames (self : cell : done : params)
        _ -> False
      _ -> False
    _ -> False

-- Forward iteration through overlapping cells can repeat a prefix. It
-- is neither memmove nor a word copy. Leave it and all exceptional paths
-- to the scalar body. Only original backing bases may cross a call.
copyBytes :: [LowValue] -> Build Supply () -> Build Supply ()
copyBytes values scalar = case values of
  [source, dest, end, offset, index] -> do
    slow <- label
    let require test = do
          yes <- label
          branch test yes slow
          begin yes []
        small bits = define (\r -> LUnary r LI1 (LTrunc LI64) bits)
        untag bits = binary LI64 LAShr bits (LImm 1)
    nb <- cast LGc LI64 end
    ob <- cast LGc LI64 offset
    ib <- cast LGc LI64 index
    s1 <- small nb
    s2 <- small ob
    s3 <- small ib
    both <- binary LI1 LAnd s1 s2
    binary LI1 LAnd both s3 >>= require
    n <- untag nb
    o <- untag ob
    i <- untag ib
    srcLen <- load LI64 source 0
    dstLen <- load LI64 dest 0
    src <- load LPtr source 8
    dst <- load LPtr dest 8
    nonnegative <- compareValue LI64 LSGe i (LImm 0)
    ordered <- compareValue LI64 LSGe n i
    fits <- compareValue LI64 LULe n srcLen
    validOffset <- compareValue LI64 LULe o dstLen
    space <- binary LI64 LSub dstLen o
    validDest <- compareValue LI64 LULe n space
    count <- binary LI64 LSub n i
    separate <- compareValue LPtr LNe src dst
    same <- compareValue LI64 LEq o (LImm 0)
    disjoint <- compareValue LI64 LUGe o count
    eitherSafe <- binary LI1 LOr separate same
    safe <- binary LI1 LOr eitherSafe disjoint
    L.foldM (binary LI1 LAnd) safe [nonnegative, ordered, fits, validOffset, validDest] >>= require
    first <- compareValue LI64 LEq i (LImm 0)
    bases <- binary LI1 LAnd first same
    bulk <- label
    partial <- label
    branch bases bulk partial
    begin bulk []
    _ <- runtime "memmove" [dst, src, count]
    finish Return (LImm 12)
    begin partial []
    start <- binary LI64 LAdd o i
    from <- binary LPtr LAdd src i
    to <- binary LPtr LAdd dst start
    -- Repeating up to seven stores is harmless for disjoint ranges
    -- and for an exact self-copy. Partial overlap already went slow.
    words <- label
    short <- label
    enough <- compareValue LI64 LUGe count (LImm 8)
    branch enough words short
    begin words []
    last <- binary LI64 LSub count (LImm 8)
    copyChunk LI64 8 from to last
    copyCell LI64 from to last
    finish Return (LImm 12)
    begin short []
    copyChunk LI8 1 from to count
    finish Return (LImm 12)
    begin slow []
    scalar
  _ -> failure "invalid byte copy arity"

-- Generate an executing entry on demand. Its signature is identical to
-- that of the ordinary worker, but only explicitly executing callers can
-- use it. Other callers still receive a reusable action descriptor.
callIO :: Context -> Scope -> Exit -> XName -> A.WorkerFunction -> Core.DirectIOMode -> [IR.CoreExpr] -> Build Supply ()
callIO ctx@(Context _ _ _ _ _ entry _ _) scope next n f mode args = do
  let target = ioSymbol n
      names = L.append (A.captures f) (A.parameters f)
      count = L.length names
      dest = case mode of
        Core.DirectIOVal -> case entry of
          FusedEntry _ -> DirectWorker
          _ -> DirectResult Return
        Core.DirectIOAct -> IOAction (Just count) Return
      targetReady = readyIOSymbol n
      order = W.order f
      slots = L.range 0 (count - 1)
      eligible = readyIO ctx mode f
      body forced values = lower ctx (localScope names values forced) dest (A.functionBody f)
      enter values =
        let original = body order values
         in if eligible then guardIO targetReady order values original else original
      enterReady values =
        let original = body slots values
         in if canCopyBytes n f then copyBytes values original else original
      enqueueIO symbol build = shareEntry symbol (Job symbol (L.replicate count LGc) build) []
      -- schedule still evaluates the strict arguments first in entry
      -- order. The remaining arguments cannot raise or perform effects.
      strict = IS.fromList order
      proven (i, arg) =
        IS.member i strict || case arg of
          IR.CLam _ _ _ -> True
          IR.CPrim _ -> True
          _ -> totalValue ctx scope arg
      eager =
        eligible
          && L.all (ready ctx scope) (A.captures f)
          && L.all proven (L.zip (L.range (L.length (A.captures f)) (count - 1)) args)
  case next of
    -- Only a fully proven recurrence can supply this destination. Retain
    -- the original boxed argument producers and demand order, then finish
    -- the total scalar thunks here, before a lazy accumulator can grow.
    BoxedLoop self header reps ->
      if nameId n == nameId self && L.length args == L.length reps && L.null (A.captures f)
        then do
          vs <- workerArgs ctx scope f args
          let readySlot (rep, v) = case rep of
                IR.RepPtr -> result v
                _ -> force v
          L.mapM readySlot (L.zip reps vs) >>= jump header
        else failure "invalid boxed loop edge"
    _ -> do
      if eligible then enqueueIO targetReady enterReady else result ()
      if eager then result () else enqueueIO target enter
      values <- workerArgsWith eager ctx scope f args
      invoke next (if eager then targetReady else target) values

-- One private entry per closed, saturated IO loop. The call into it is
-- always non-tail. Its self edges use block arguments, so even a loop with
-- more floating arguments than registers needs no tail-call padding.
loopSymbol :: XName -> String
loopSymbol n = "mlf.io.loop." ++ showInt (nameId n)

loopType :: IR.RuntimeRep -> LowType
loopType rep = case rep of
  IR.RepDouble -> LF64
  _ -> LGc

loopReps :: Context -> A.WorkerFunction -> [IR.RuntimeRep]
loopReps (Context _ _ _ _ _ _ _ (UnitInfo _ _ _ _ _ _ reps)) f =
  L.map (\p -> IM.findWithDefault IR.RepPtr (nameId p) reps) (A.parameters f)

-- A representation is not a demand. Only use variables in the ready
-- environment. A private result convention alone does not imply totality:
-- inspect one closed, nonrecursive arithmetic leaf, never its callees.
loopScalar :: Context -> Bool -> IntMap IR.RuntimeRep -> IR.RuntimeRep -> IR.CoreExpr -> Bool
loopScalar ctx calls env want expr =
  let is rep = IR.eqRuntimeRep want rep
      check = loopScalar ctx calls env
      both rep x y = check rep x && check rep y
      ints = is IR.RepInt
      doubles = is IR.RepDouble
      bools = is IR.RepBool
   in case expr of
        IR.CVar n -> case IM.lookup (nameId n) env of
          Just actual -> is actual
          Nothing -> False
        IR.CInt _ -> ints
        IR.CBool _ -> bools
        IR.CDouble d -> doubles && eqDouble d d
        IR.CLet n IR.RepDouble rhs rest ->
          declaredRep ctx n IR.RepDouble && L.not (IM.member (nameId n) env || skipLet ctx n) && check IR.RepDouble rhs && loopScalar ctx calls (IM.insert (nameId n) IR.RepDouble env) want rest
        _ -> case IR.applications expr of
          (IR.CPrim PIntToDouble, [x]) -> doubles && check IR.RepInt x
          (IR.CPrim PSqrtDouble, [x]) -> doubles && check IR.RepDouble x
          (IR.CPrim PIfThenElse, [c, x, y]) -> check IR.RepBool c && both want x y
          (IR.CPrim op, [x, y]) -> case op of
            PEqDouble -> bools && both IR.RepDouble x y
            PLtDouble -> bools && both IR.RepDouble x y
            _ ->
              if doubles
                then L.isJust (doubleBinOp op) && both IR.RepDouble x y
                else ((ints && L.isJust (wordBinOp op y)) || (bools && L.isJust (wordCmpOp op))) && both IR.RepInt x y
          (IR.CVar n, args) ->
            calls && doubles && case directDoubleWorker ctx n args of
              Just (f, _) ->
                let params = A.parameters f
                    inputs = IM.fromList (L.map (\p -> (nameId p, IR.RepInt)) params)
                 in L.null (A.captures f)
                      && L.all (\p -> declaredRep ctx p IR.RepInt) params
                      && L.all (check IR.RepInt) args
                      && Core.remainingCoreSize 128 (A.functionBody f)
                      >= 0
                      && loopScalar ctx False inputs IR.RepDouble (A.functionBody f)
              Nothing -> False
          _ -> False

-- Prove closure by syntax, independently of erased parameter hints.
-- Keep the private ABI's evaluation order and lazy slots. Only a handle
-- already known to be in WHNF at this call can skip the callee's force.
inlineDoubleLeaf :: Context -> A.WorkerFunction -> Bool
inlineDoubleLeaf ctx f =
  let ps = A.parameters f
      inputs = IM.fromList (L.map (\p -> (nameId p, IR.RepInt)) ps)
      body = A.functionBody f
   in L.null (A.captures f) && Core.remainingCoreSize 128 body >= 0 && CG.distinctNames ps && loopScalar ctx False inputs IR.RepDouble body

leafScope :: Context -> Scope -> W.PrivateEntry -> [IR.CoreExpr] -> Scope -> Scope
leafScope ctx outer entry args inner =
  let mark sc@(Scope env joins) param = case param of
        W.PBoxedLazy i p ->
          let known = case L.at i args of
                Just (IR.CInt _) -> True
                Just (IR.CVar v) -> ready ctx outer v
                _ -> False
           in case IM.lookup (nameId p) env of
                Just (Bound v _) -> if known then addLocal sc p v True else sc
                _ -> sc
        _ -> sc
   in L.foldlStrict mark inner (W.peParams entry)

-- The caller and all back edges use the very same strict prefix. Pointers
-- retain their original laziness. Only total, ready scalar slots can bypass
-- delay. Do not use this proof outside the loop.
loopArgs :: Context -> Scope -> A.WorkerFunction -> [IR.RuntimeRep] -> [IR.CoreExpr] -> Build Supply [LowValue]
loopArgs ctx scope f reps args =
  let one strict rep expr = case rep of
        IR.RepDouble -> evaluateDouble ctx scope expr
        IR.RepPtr -> if strict then evaluate ctx scope expr else delay ctx scope expr
        _ -> evaluate ctx scope expr
      actions strict = L.zipWith (one strict) reps args
   in schedule (W.order f) (actions True) (actions False)

-- In a direct IO destination lowerLets cannot forward or use CPR.
-- For a fresh local outside the demand prefix, forcePrefix always
-- returns Nothing, so bindLet preserves the ordinary scope exactly.
-- Even Just [] would eagerly evaluate the binder.
undemandedLet :: (IR.CoreExpr -> A.LetDemands) -> XName -> IR.CoreExpr -> Bool
undemandedLet analyze n body = case analyze body of
  A.LetDemands demand _ -> L.not (L.any (IR.eqXName n) (A.demandNames demand))

-- Build the proof and its emitter together. The only accepted effects are
-- checked array operations. An unordered read resumes the boxed suffix at
-- the current iteration, never replaying an action or a bounds check.
doubleLoop :: Context -> XName -> A.WorkerFunction -> [IR.RuntimeRep] -> Maybe Job
doubleLoop ctx@(Context _ excluded _ _ _ _ _ (UnitInfo roots analyze _ _ _ _ _)) name f reps =
  let params = A.parameters f
      types = L.map loopType reps
      root = A.functionBody f
      initial = IM.fromList (L.zip (L.map nameId params) reps)
      valid env n = L.not (IM.member (nameId n) roots || IM.member (nameId n) env || IS.member (nameId n) excluded || skipLet ctx n)
      checkedSlot env rep arg = case rep of
        IR.RepPtr -> case arg of
          IR.CVar _ -> loopScalar ctx False env IR.RepPtr arg
          _ -> False
        _ -> loopScalar ctx True env rep arg
      -- A spill across force can decide which NaN payload SSE2 keeps.
      -- In a loop with reads, keep potentially mixed arithmetic inside
      -- the original lazy callbacks. Decline strict Double accumulators.
      order = W.order f
      strict = IS.fromList order
      strictDouble (j, rep) = IS.member j strict && IR.eqRuntimeRep rep IR.RepDouble
      indexed = L.zip (L.range 0 (L.length params - 1)) reps
      -- Keep intervening lets pending across independent reads. On a
      -- miss bindLet must be exactly the ordinary lowering choice. Do not
      -- move a binding across a branch or a demand for its value.
      bindRaw sc (n, kind, rhs, _) = do
        place <- case kind of
          IR.RepDouble -> evaluateDouble ctx sc rhs >>= (\d -> result (UnboxedDouble d))
          _ -> do
            v <- evaluate ctx sc rhs
            result (Bound v True)
        result (addBinding sc n place)
      plan env pending term =
        let proof = loopScalar ctx True env
            flush sc = L.foldM bindRaw sc (L.reverse pending)
            at sc a i = do
              base <- evaluate ctx sc a
              ix <- evaluate ctx sc i
              k <- E.indexValue base ix
              result (base, k)
         in case term of
              IR.CLet n rep rhs rest -> do
                let kind = case rep of
                      IR.RepDouble -> IR.RepDouble
                      _ -> IR.RepBool
                if valid env n && (IR.eqRuntimeRep rep IR.RepPtr || IR.eqRuntimeRep kind rep) && proof kind rhs then Just () else Nothing
                plan (IM.insert (nameId n) kind env) ((n, kind, rhs, rest) : pending) rest
              _ -> case IR.applications term of
                (IR.CPrim PIfThenElse, [c, y, n]) -> do
                  if proof IR.RepBool c then Just () else Nothing
                  (left, yes) <- plan env [] y
                  (right, no) <- plan env [] n
                  if (left || right) && L.not (L.null pending) then Nothing else Just ()
                  Just
                    ( left || right,
                      \loop cold sc -> do
                        local <- flush sc
                        t <- label
                        e <- label
                        (passed, failed) <- testBranches ctx local t e c
                        begin t []
                        yes loop cold passed
                        begin e []
                        no loop cold failed
                    )
                (IR.CPrim PIOBind, [IR.CApp (IR.CApp (IR.CPrim PReadDoubleArray) a) i, IR.CLam n IR.RepDouble rest]) -> do
                  if valid env n && declaredRep ctx n IR.RepDouble && checkedSlot env IR.RepPtr a && proof IR.RepInt i then Just () else Nothing
                  let used = Core.freeCoreIds IS.empty IS.empty i
                      independent (v, _, _, body) = L.not (IS.member (nameId v) used) && undemandedLet analyze v body
                  if L.all independent pending && IS.member (nameId name) (Core.freeCoreIds IS.empty IS.empty rest) then Just () else Nothing
                  (_, next) <- plan (IM.insert (nameId n) IR.RepDouble env) pending rest
                  Just
                    ( True,
                      \loop cold sc -> do
                        (base, k) <- at sc a i
                        addr <- E.cell base k False
                        d <- load LF64 addr 0
                        ok <- compareValue LF64 LFOEq d d
                        fast <- label
                        slow <- label
                        branch ok fast slow
                        begin slow []
                        v <- boxDouble d
                        boxed <- rebox sc
                        restored <- L.foldM (\local (key, _, rhs, _) -> bindLet ctx local key rhs) boxed (L.reverse pending)
                        lower ctx (addLocal restored n v True) (DirectResult cold) rest
                        begin fast []
                        next loop cold (addBinding sc n (UnboxedDouble d))
                    )
                (IR.CPrim PWriteDoubleArray, [a, i, rhs]) ->
                  if checkedSlot env IR.RepPtr a && proof IR.RepInt i && proof IR.RepDouble rhs
                    then
                      Just
                        ( False,
                          \_ _ sc -> do
                            local <- flush sc
                            (base, k) <- at local a i
                            d <- evaluateDouble ctx local rhs
                            addr <- E.cell base k False
                            emit (LStore LF64 d addr 0)
                            finish Return (LImm 12)
                        )
                    else Nothing
                (IR.CPrim PIOReturn, [v]) ->
                  if proof IR.RepInt v || proof IR.RepBool v
                    then Just (False, \_ _ sc -> flush sc >>= (\local -> evaluate ctx local v >>= finish Return))
                    else Nothing
                (IR.CVar self, args) ->
                  if nameId self == nameId name && L.length args == L.length reps && L.and (L.zipWith (checkedSlot env) reps args)
                    then Just (False, \loop _ sc -> flush sc >>= (\local -> loopArgs ctx local f reps args >>= jump loop))
                    else Nothing
                _ -> Nothing
      -- Only Double parameters and prior reads can be raw here. Restore
      -- the parameter proofs from the ordinary worker, not from the fact
      -- that we now hold a value. Reads alone add fresh WHNF proofs.
      rebox (Scope values targets) = do
        let one (k, binding) = case binding of
              UnboxedDouble d -> do
                v <- boxDouble d
                result (k, Bound v (L.not (IM.member k initial)))
              _ -> result (k, binding)
        bound <- L.mapM one (IM.toList values)
        result (Scope (IM.fromList bound) targets)
      header k ts = do
        rs <- L.mapM (\_ -> fresh) ts
        begin k (L.zip rs ts)
        result (L.map LReg rs)
      enter (reads, body) args = do
        loop <- label
        jump loop args
        vs <- header loop types
        let bind sc (p, (rep, v)) = case rep of
              IR.RepDouble -> addBinding sc p (UnboxedDouble v)
              IR.RepPtr -> sc
              _ -> if reads then sc else addLocal sc p v True
            local = L.foldlStrict bind (localScope params vs order) (L.zip params (L.zip reps vs))
        if reads
          then do
            slow <- label
            let cold = BoxedLoop name slow reps
            body loop cold local
            boxed <- header slow (L.replicate (L.length params) LGc)
            lower ctx (localScope params boxed order) (DirectResult cold) root
          else body loop Return local
   in if L.null (A.captures f)
        && IM.size initial
        == L.length params
        && L.any (IR.eqRuntimeRep IR.RepDouble) reps
        && Core.remainingCoreSize 384 root
        >= 0
        && IS.member (nameId name) (Core.freeCoreIds IS.empty IS.empty root)
        then do
          body <- plan initial [] root
          if L.fst body && L.any strictDouble indexed
            then Nothing
            else Just (Job (loopSymbol name) types (enter body))
        else Nothing

-- Enter only from an executing worker, at an IO bind (never an escaping
-- action or a tail call). A small ANF producer may supply shared arithmetic
-- across the bind spine. Every other use, including implicit captures,
-- disqualifies the run. The guard is before the first effect.
loopProducer :: Context -> Scope -> IR.CoreExpr -> Maybe (Build Supply ())
loopProducer ctx@(Context _ excluded _ _ _ entry _ (UnitInfo roots analyze _ _ _ _ reps)) outer@(Scope locals _) root =
  let ids = Core.freeCoreIds IS.empty IS.empty root
      external k place = case place of
        Bound _ _ -> IS.member k ids && IR.eqRuntimeRep (IM.findWithDefault IR.RepPtr k reps) IR.RepInt
        _ -> False
      inputs = IM.filterWithKey external locals
      clean env expr = L.all (\n -> L.not (IM.member (nameId n) env)) (captureNames ctx expr)
      freshLocal env n = L.not (IM.member (nameId n) roots || IM.member (nameId n) env || IM.member (nameId n) locals || IS.member (nameId n) excluded || skipLet ctx n)
      solve env term =
        let proof = loopScalar ctx True (IM.union env (IM.map (\_ -> IR.RepInt) inputs))
            slot rep arg = case rep of
              IR.RepPtr -> case arg of
                IR.CVar n -> IM.member (nameId n) locals && L.not (IM.member (nameId n) env)
                _ -> False
              _ -> proof rep arg
            launch n args v body = do
              (arity, mode) <- IM.lookup (nameId n) (ioModes ctx)
              f <- worker ctx n
              let layout = loopReps ctx f
              case mode of
                Core.DirectIOVal -> if freshLocal env v && arity == L.length args && arity == L.length layout && L.and (L.zipWith slot layout args) && clean env body then Just () else Nothing
                _ -> Nothing
              job <- doubleLoop ctx n f layout
              Just
                ( \scalarScope sc -> do
                    let target = loopSymbol n
                    shareEntry target job []
                    vs <- loopArgs ctx (scalarScope sc) f layout args
                    value <- call LGc (LSymbol target) (L.zip (L.map loopType layout) vs)
                    lower ctx (addLocal sc v value False) (DirectResult Return) body
                )
         in case term of
              IR.CLet n IR.RepDouble rhs rest -> do
                if freshLocal env n && declaredRep ctx n IR.RepDouble && proof IR.RepDouble rhs && undemandedLet analyze n rest then Just () else Nothing
                next <- solve (IM.insert (nameId n) IR.RepDouble env) rest
                Just
                  ( \scalarScope sc -> do
                      arg <- doubleOperandWith True ctx (scalarScope sc) rhs
                      case arg of
                        ScalarDouble d _ -> next scalarScope (addBinding sc n (UnboxedDouble d))
                        BoxedOperand v -> unboxDouble v >>= (\d -> next scalarScope (addBinding sc n (UnboxedDouble d)))
                  )
              IR.CLet n _ rhs rest -> do
                if freshLocal env n && clean env rhs && undemandedLet analyze n rest then Just () else Nothing
                next <- solve env rest
                Just (\scalarScope sc -> bindLet ctx sc n rhs >>= next scalarScope)
              _ -> case IR.applications term of
                (IR.CPrim PIfThenElse, [c, y, n]) -> do
                  if clean env c then Just () else Nothing
                  yes <- solve env y
                  no <- solve env n
                  Just
                    ( \scalarScope sc -> do
                        t <- label
                        e <- label
                        (passed, failed) <- testBranches ctx sc t e c
                        begin t []
                        yes scalarScope passed
                        begin e []
                        no scalarScope failed
                    )
                (IR.CPrim PIOBind, [act, IR.CLam v _ body]) -> case IR.applications act of
                  (IR.CVar n, args) -> launch n args v body
                  _ -> do
                    if directIO ctx act && clean env act && freshLocal env v then Just () else Nothing
                    next <- solve env body
                    Just
                      ( \scalarScope sc -> do
                          x <- valueIn DirectResult ctx sc act
                          next scalarScope (addLocal sc v x (CG.ioActionProducesWhnf act))
                      )
                _ -> Nothing
      guard slow seen (k, place) = do
        raw <- operand place
        v <- runtime "mlf_peek" [raw]
        bits <- cast LGc LI64 v
        -- Low bit one proves a small Int. Null, thunks, other WHNFs and
        -- boxed wide Ints all take the original path without a payload load.
        small <- define (\r -> LUnary r LI1 (LTrunc LI64) bits)
        ok <- label
        branch small ok slow
        begin ok []
        result (IM.insert k (Bound v True) seen)
      -- Peek proves scalar inputs only. Publishing that fact to an
      -- ordinary let, condition or continuation can eliminate a force
      -- in a later callback and change the selected NaN payload.
      guarded run = case IM.toList inputs of
        [] -> run (\sc -> sc) outer
        xs -> do
          slow <- label
          seen <- L.foldM (guard slow) IM.empty xs
          let scalarScope (Scope values targets) = Scope (IM.union seen values) targets
          run scalarScope outer
          begin slow []
          lower ctx outer (DirectResult Return) root
      consider =
        if Core.remainingCoreSize 384 root >= 0
          then do
            run <- solve IM.empty root
            Just (guarded run)
          else Nothing
   in case entry of
        FusedEntry _ -> case root of
          IR.CLet _ IR.RepDouble _ _ -> consider
          IR.CApp (IR.CApp (IR.CPrim PIOBind) (IR.CApp _ _)) _ -> consider
          _ -> Nothing
        _ -> Nothing

-- A byte read may be used by later indices and stores, never by the
-- continuation. Keep the dependency graph in binding order, independently
-- of any binder hints that disappear from checked object keys.
data ByteIndex = ByteOffset Int Int | ByteLiteral Int | ByteLookup Int

data ByteSource = ByteConstant Int | ByteLocal Int

byteArrayRun :: Context -> Scope -> IR.CoreExpr -> Maybe (Build Supply ())
byteArrayRun ctx@(Context _ excluded _ _ _ _ _ (UnitInfo roots _ _ _ _ _ _)) outer@(Scope locals _) root =
  let outside n = IM.member (nameId n) locals
      local n = L.not (outside n || IS.member (nameId n) excluded || IM.member (nameId n) roots || L.isJust (worker ctx n))
      handle key = case IM.lookup key locals of
        Just (Bound (LReg _) True) -> True
        Just (Projection (LReg _) _ True) -> True
        _ -> False
      -- The true edge of a SmallInt test also refines aliases of the
      -- tested register. Never use that register as a GC load base.
      -- Two different fields of a known constructor are independent.
      uses r binding = case binding of
        Bound (LReg s) _ -> r == s
        Projection (LReg s) _ _ -> r == s
        UnboxedInt (LReg s) -> r == s
        _ -> False
      conflict a k =
        a == k || case (IM.get a locals, IM.get k locals) of
          (Projection (LReg r) i _, Projection (LReg s) j _) -> r == s && i == j
          (Projection (LReg r) _ _, b) -> uses r b
          (Bound (LReg r) _, b) -> uses r b
          _ -> True
      offset n k =
        let key = nameId n
            known = case IM.lookup key locals of
              Just (UnboxedInt _) -> True
              _ -> handle key
         in if known && k >= 0 - 1024 && k <= 1024 then Just (ByteOffset key k) else Nothing
      index reads ix = case ix of
        IR.CVar n -> if IM.member (nameId n) reads then Just (ByteLookup (nameId n)) else offset n 0
        IR.CInt n -> if n >= 0 && n < 4611686018427387904 then Just (ByteLiteral n) else Nothing
        IR.CApp (IR.CApp (IR.CPrim PAddInt) (IR.CVar n)) (IR.CInt k) -> offset n k
        IR.CApp (IR.CApp (IR.CPrim PAddInt) (IR.CInt k)) (IR.CVar n) -> offset n k
        IR.CApp (IR.CApp (IR.CPrim PSubInt) (IR.CVar n)) (IR.CInt k) -> offset n (0 - k)
        _ -> Nothing
      source reads value = case value of
        IR.CVar n -> if IM.member (nameId n) reads then Just (ByteLocal (nameId n)) else Nothing
        IR.CInt k -> if k >= 0 && k < 256 then Just (ByteConstant k) else Nothing
        _ -> Nothing
      atom arg = case arg of
        IR.CVar n -> outside n
        IR.CInt _ -> True
        _ -> False
      actual arg = case arg of
        IR.CApp (IR.CApp (IR.CPrim PAddInt) a) b -> atom a && atom b
        IR.CApp (IR.CApp (IR.CPrim PSubInt) a) b -> atom a && atom b
        _ -> atom arg
      terminal expr = case IR.applications expr of
        (IR.CPrim PIOReturn, [IR.CCon _]) -> True
        (IR.CVar n, args) -> case worker ctx n of
          Just f -> L.length args == L.length (A.parameters f) && L.all actual args && L.all outside (A.captures f)
          Nothing -> False
        _ -> False
      -- Keep the read/write alias guard set bounded even for short
      -- runs with many different buffers.
      arrays xs = IS.fromList (L.map L.fst xs)
      variable (_, ix) = case ix of
        ByteOffset k _ -> [k]
        _ -> []
      gather names reads writes expr = case expr of
        IR.CApp (IR.CApp (IR.CPrim PIOBind) act) (IR.CLam n _ rest) ->
          if local n
            then case IR.applications act of
              (IR.CPrim PReadByteArray, [IR.CVar a, i]) -> do
                ix <- index reads i
                if handle (nameId a) then gather (n : names) (IM.insert (nameId n) (nameId a, ix) reads) writes rest else Nothing
              (IR.CPrim PWriteByteArray, [IR.CVar a, i, v]) -> do
                ix <- index reads i
                b <- source reads v
                if handle (nameId a) then gather (n : names) reads (((nameId a, ix), b) : writes) rest else Nothing
              _ -> Nothing
            else Nothing
        _ ->
          let inputs = IM.elems reads
              outputs = L.map L.fst writes
              ins = arrays inputs
              outs = arrays outputs
              keys = IS.toList (IS.fromList (L.concatMap variable (L.append inputs outputs)))
              clashes a = L.any (conflict a) keys
           in if L.not (L.null writes)
                && CG.distinctNames names
                && terminal expr
                && IS.size ins
                * IS.size outs
                <= 32
                && L.not (L.any clashes (IS.toList (IS.union ins outs)))
                then Just (emitByteRun locals reads (L.reverse writes) (ins, outs, keys) (lower ctx outer (DirectResult Return) expr) (lower ctx outer (DirectResult Return) root))
                else Nothing
   in case root of
        IR.CApp (IR.CApp (IR.CPrim PIOBind) (IR.CApp (IR.CApp (IR.CPrim PReadByteArray) _) _)) _ ->
          if Core.remainingCoreSize 512 root >= 0 then gather [] IM.empty [] root else Nothing
        _ -> Nothing

-- Split off the tag proof before shifting. Known UnboxedInt bindings
-- already contain a signed word: check its range without reboxing it.
-- A SmallInt plus any admitted displacement fits in a signed word.
emitByteRun :: IntMap LocalBinding -> IntMap (Int, ByteIndex) -> [((Int, ByteIndex), ByteSource)] -> (IntSet, IntSet, [Int]) -> Build Supply () -> Build Supply () -> Build Supply ()
emitByteRun locals reads writes (ins, outs, keys) done scalar = do
  slow <- label
  let require tests = case tests of
        [] -> result ()
        t : ts -> do
          ok <- L.foldM (binary LI1 LAnd) t ts
          yes <- label
          branch ok yes slow
          begin yes []
      accesses = L.append (IM.elems reads) (L.map L.fst writes)
      tag key = case IM.get key locals of
        UnboxedInt w -> do
          biased <- binary LI64 LAdd w (LImm 4611686018427387904)
          ok <- compareValue LI64 LSGe biased (LImm 0)
          result (ok, result (key, w))
        binding -> do
          v <- operand binding
          bits <- cast LGc LI64 v
          small <- define (\r -> LUnary r LI1 (LTrunc LI64) bits)
          let unbox = do
                w <- binary LI64 LAShr bits (LImm 1)
                result (key, w)
          result (small, unbox)
      -- Ready values need no force but may still be immediates or
      -- unrelated objects. ABI v10 permits a header read only after
      -- the WHNF pointer test, and array fields only for BYTE_ARRAY.
      handle a = do
        arr <- operand (IM.get a locals)
        bits <- cast LGc LI64 arr
        low <- binary LI64 LAnd bits (LImm 15)
        heap <- compareValue LI64 LEq low (LImm 8)
        result (heap, (a, arr))
      byteArray (_, arr) = do
        kind <- load LI8 arr (0 - 8)
        compareValue LI8 LEq kind (LImm 20)
  tags <- L.mapM tag keys
  handles <- L.mapM handle (IS.toList (IS.union ins outs))
  require (L.append (L.map L.fst tags) (L.map L.fst handles))
  let arrays = L.map L.snd handles
  kinds <- L.mapM byteArray arrays
  require kinds
  bases <- L.mapM L.snd tags
  let base = IM.fromList bases
      plus x k = if k == 0 then result x else binary LI64 LAdd x (LImm k)
      bounds (a, ix) = case ix of
        ByteOffset k c -> [(a, IM.singleton k (c, c))]
        _ -> []
      merge (x, y) (u, v) = (L.min x u, L.max y v)
      ranges = IM.fromListWith (IM.unionWith merge) (L.concatMap bounds accesses)
      -- A lookup can select any cell from zero through 255.
      literal (a, ix) = case ix of
        ByteLiteral i -> [(a, i)]
        ByteLookup _ -> [(a, 255)]
        _ -> []
      limits = IM.fromListWith L.max (L.concatMap literal accesses)
      interval size (key, (lo, hi)) = do
        first <- plus (IM.get key base) lo
        last <- plus (IM.get key base) hi
        pos <- compareValue LI64 LSGe first (LImm 0)
        fits <- compareValue LI64 LULt last size
        ok <- binary LI1 LAnd pos fits
        result (ok, (key, (first, lo)))
      prepare (a, arr) = do
        size <- load LI64 arr 0
        ptr <- load LPtr arr 8
        checked <- L.mapM (interval size) (IM.toList (IM.findWithDefault IM.empty a ranges))
        let tests = L.map L.fst checked
        valid <- case IM.lookup a limits of
          Nothing -> result tests
          Just high -> do
            fits <- compareValue LI64 LULt (LImm high) size
            result (fits : tests)
        result (valid, (a, (ptr, L.map L.snd checked)))
  buffers <- L.mapM prepare arrays
  let cells = IM.fromList (L.map L.snd buffers)
      ptr k = L.fst (IM.get k cells)
      disjoint a = L.mapM (\b -> compareValue LPtr LNe (ptr a) (ptr b)) (IS.toList ins)
  separate <- L.mapM disjoint (IS.toList outs)
  require (L.append (L.concatMap L.fst buffers) (L.concatMap (\xs -> xs) separate))
  -- All guards precede all payload accesses. Byte arrays own their
  -- storage, so unequal backing bases exclude write/read overlap. Build
  -- each read chain at its first store, sharing fan-out by binder id.
  let start (key, (cellsBase, offsets)) = do
        let address (n, (i, delta)) = do
              p <- E.cellAt cellsBase i True
              result (n, (p, delta))
        addrs <- L.mapM address offsets
        result (key, IM.fromList addrs)
  starts <- L.mapM start (IM.toList cells)
  let positions = IM.fromList starts
      address cache (a, ix) = case ix of
        ByteOffset n k -> case IM.get n (IM.get a positions) of
          (p, delta) -> result (p, k - delta, cache)
        ByteLiteral k -> do
          p <- E.cellAt (ptr a) (LImm k) True
          result (p, 0, cache)
        ByteLookup n -> do
          (b, next) <- fetch cache n
          i <- define (\r -> LUnary r LI64 (LZExt LI8) b)
          p <- E.cellAt (ptr a) i True
          result (p, 0, next)
      fetch cache id = case IM.lookup id cache of
        Just value -> result (value, cache)
        Nothing -> do
          (p, off, next) <- address cache (IM.get id reads)
          b <- load LI8 p off
          result (b, IM.insert id b next)
      store cache (slot, value) = do
        (p, off, next) <- address cache slot
        (b, saved) <- case value of
          ByteConstant k -> result (LImm k, next)
          ByteLocal id -> fetch next id
        emit (LStore LI8 b p off)
        result saved
  _ <- L.foldM store IM.empty writes
  done
  begin slow []
  scalar

-- Only the executing entry may consume a straight-line run. All array
-- operands and the final transfer come from outside the run. The only
-- uses of the new names are strict arithmetic and stores: no new value
-- reaches a closure, callback, branch, join or worker argument.
doubleArrayRun :: Context -> Scope -> IR.CoreExpr -> Maybe (Build Supply ())
doubleArrayRun ctx@(Context _ excluded _ _ _ _ _ _) outer@(Scope locals _) root =
  let outside n = IM.member (nameId n) locals
      freshName n = L.not (outside n || IS.member (nameId n) excluded || L.isJust (worker ctx n))
      scalar n = freshName n && declaredRep ctx n IR.RepDouble
      simple expr = case expr of
        IR.CVar n -> outside n
        IR.CInt _ -> True
        _ -> False
      index expr = case expr of
        IR.CApp (IR.CApp (IR.CPrim PAddInt) a) b -> simple a && simple b
        _ -> simple expr
      terminal expr = case IR.applications expr of
        (IR.CPrim PIOReturn, [IR.CCon _]) -> True
        (IR.CVar n, args) -> case worker ctx n of
          Just f -> L.length args == L.length (A.parameters f) && L.all index args && L.all outside (A.captures f)
          Nothing -> False
        _ -> False
      total ready expr = case expr of
        IR.CVar n -> IS.member (nameId n) ready
        IR.CDouble d -> eqDouble d d
        IR.CApp (IR.CPrim PSqrtDouble) a -> total ready a
        IR.CApp (IR.CApp (IR.CPrim op) a) b -> L.isJust (doubleBinOp op) && total ready a && total ready b
        _ -> False
      write ready act =
        let check a i d = case a of
              IR.CVar n -> if outside n && index i && total ready d then Just (n, i, d) else Nothing
              _ -> Nothing
         in case act of
              IR.CApp (IR.CApp (IR.CApp (IR.CPrim PWriteDoubleArray) a) i) d -> check a i d
              IR.CLet n IR.RepDouble d (IR.CApp (IR.CApp (IR.CApp (IR.CPrim PWriteDoubleArray) a) i) (IR.CVar v)) ->
                if nameId n == nameId v && scalar n then check a i d else Nothing
              _ -> Nothing
      stores ready acc expr = case expr of
        IR.CApp (IR.CApp (IR.CPrim PIOBind) act) (IR.CLam unit _ body) ->
          if freshName unit
            then do
              step <- write ready act
              stores ready (step : acc) body
            else Nothing
        _ -> case write ready expr of
          Just step -> Just (L.reverse (step : acc), finish Return (LImm 12))
          Nothing ->
            if L.not (L.null acc) && terminal expr
              then Just (L.reverse acc, lower ctx outer (DirectResult Return) expr)
              else Nothing
      gather ready reads lets expr = case expr of
        IR.CApp (IR.CApp (IR.CPrim PIOBind) (IR.CApp (IR.CApp (IR.CPrim PReadDoubleArray) (IR.CVar a)) i)) (IR.CLam n IR.RepDouble body) ->
          if scalar n && outside a && index i
            then gather (IS.insert (nameId n) ready) ((n, a, i) : reads) lets body
            else Nothing
        IR.CLet n IR.RepDouble d body ->
          if scalar n && total ready d
            then gather (IS.insert (nameId n) ready) reads ((n, d) : lets) body
            else Nothing
        _ -> do
          plan <- stores ready [] expr
          case plan of
            (steps, done) -> Just (execute (L.reverse reads) lets expr steps done)
      -- SmallInt +/- 1024 fits Int64. A wide Int stays outside the
      -- DoubleArray length limit (2^60 - 1), even across signed wrap.
      normalized i =
        let offset n c = if c >= 0 - 1024 && c <= 1024 then Just (Just n, c, True) else Nothing
         in case i of
              IR.CInt k -> if k >= 0 && k < 4611686018427387904 then Just (Nothing, k, False) else Nothing
              IR.CVar n -> Just (Just n, 0, False)
              IR.CApp (IR.CApp (IR.CPrim PAddInt) (IR.CVar n)) (IR.CInt k) -> offset n k
              IR.CApp (IR.CApp (IR.CPrim PAddInt) (IR.CInt k)) (IR.CVar n) -> offset n k
              _ -> Nothing
      -- First use order is observable. Keep handles and scalars across
      -- forces, but forget all raw pointers before a possible safepoint.
      dropPointers = (IM.empty, [])
      across n ptrs = case IM.lookup (nameId n) locals of
        Just (Bound _ True) -> ptrs
        Just (Projection _ _ True) -> ptrs
        _ -> dropPointers
      checkedIndex (arrays, indices, ptrs) a i = do
        let key = nameId a
        (base, size, cache) <- case IM.lookup key arrays of
          Just (v, len) -> result (v, len, ptrs)
          Nothing -> do
            v <- lookupForced ctx outer a
            len <- load LI64 v 0
            result (v, len, across a ptrs)
        let saved = IM.insert key (base, size) arrays
        case normalized i of
          Nothing -> do
            ix <- evaluate ctx outer i
            k <- E.indexWithin size ix
            address <- E.cell base k False
            result (address, (saved, indices, dropPointers))
          Just (var, c, isAdd) -> do
            (raw, next, (cells, slots)) <- case var of
              Nothing -> result (Nothing, indices, cache)
              Just v -> case IM.lookup (nameId v) indices of
                Just w -> result (Just w, indices, cache)
                Nothing -> do
                  value <- lookupForced ctx outer v
                  bits <- cast LGc LI64 value
                  small <- define (\r -> LUnary r LI1 (LTrunc LI64) bits)
                  -- Even x + 0 must reject a non-Int before the bounds error.
                  -- The literal is already a value in either operand order.
                  if isAdd
                    then E.checkIndexWith small (runtime "mlf_add_int" [value, LImm (2 * c + 1)])
                    else E.checkIndex small
                  w <- binary LI64 LAShr bits (LImm 1)
                  result (Just w, IM.insert (nameId v) w indices, across v cache)
            let same (b, other, delta, _) =
                  b == key && delta == c && case (var, other) of
                    (Nothing, Nothing) -> True
                    (Just x, Just y) -> nameId x == nameId y
                    _ -> False
            case L.find same slots of
              Just (_, _, _, address) -> result (address, (saved, next, (cells, slots)))
              Nothing -> do
                k <- case raw of
                  Nothing -> result (LImm c)
                  Just w -> if c == 0 then result w else binary LI64 LAdd w (LImm c)
                _ <- E.boundedIndex size k
                p <- case IM.lookup key cells of
                  Just ptr -> result ptr
                  Nothing -> load LPtr base 8
                address <- E.cellAt p k False
                result (address, (saved, next, (IM.insert key p cells, (key, var, c, address) : slots)))
      readOne (values, ordered, cache) (n, a, i) = do
        (address, next) <- checkedIndex cache a i
        d <- load LF64 address 0
        ok <- compareValue LF64 LFOEq d d
        both <- case ordered of
          Nothing -> result ok
          Just prior -> binary LI1 LAnd prior ok
        result ((n, d) : values, Just both, next)
      -- A shared let is evaluated once, after the bounds check of its
      -- first demanding write. Walk definitions backwards for dependencies.
      demand (need, now, later) def@(n, rhs) =
        if IS.member (nameId n) need
          then (Core.freeCoreIds IS.empty need rhs, def : now, later)
          else (need, now, def : later)
      bind sc (n, rhs) = do
        d <- evaluateDouble ctx sc rhs
        result (addBinding sc n (UnboxedDouble d))
      storeOne (sc, pending, cache) (a, i, rhs) = do
        (address, next) <- checkedIndex cache a i
        case L.foldlStrict demand (Core.freeCoreIds IS.empty IS.empty rhs, [], []) pending of
          (_, now, later) -> do
            local <- L.foldM bind sc now
            d <- evaluateDouble ctx local rhs
            emit (LStore LF64 d address 0)
            result (local, L.reverse later, next)
      boxedRead sc (n, d) = do
        value <- boxDouble d
        result (addLocal sc n value True)
      -- SSE2 can exchange operands for add/mul. With ordered leaves,
      -- invalid operations can introduce only the target's default NaN.
      -- Otherwise resume the original boxed suffix, without replaying IO.
      execute reads lets suffix steps done = do
        loaded <- L.foldM readOne ([], Nothing, (IM.empty, IM.empty, dropPointers)) reads
        case loaded of
          (values, Just ok, cache) -> do
            fast <- label
            slow <- label
            branch ok fast slow
            begin slow []
            boxedScope <- L.foldM boxedRead outer (L.reverse values)
            lower ctx boxedScope (DirectResult Return) (L.foldlStrict (\body (n, d) -> IR.CLet n IR.RepDouble d body) suffix lets)
            begin fast []
            let raw = L.foldlStrict (\sc (n, d) -> addBinding sc n (UnboxedDouble d)) outer values
            _ <- L.foldM storeOne (raw, lets, cache) steps
            done
          _ -> failure "empty Double array run"
   in case root of
        IR.CApp (IR.CApp (IR.CPrim PIOBind) (IR.CApp (IR.CApp (IR.CPrim PReadDoubleArray) _) _)) _ ->
          if Core.remainingCoreSize 512 root >= 0 then gather IS.empty [] [] root else Nothing
        _ -> Nothing

returnIO :: Exit -> LowValue -> Build Supply ()
returnIO next value = do
  r <- fresh
  inst <- checked (P.primitiveCall r PIOReturn [value])
  emit inst
  finish next (LReg r)

-- Follow only the executing bind spine. A delayed argument can allocate
-- a callback even if its only use is a comparison. Check such subtrees
-- for *all* captures (including a named worker's implicit arguments).
-- Never carry a read through add/mul: SSE2 may exchange NaN payloads.
localDoubleRead :: Context -> Bool -> XName -> IR.CoreExpr -> Bool
localDoubleRead ctx@(Context _ excluded _ _ _ _ _ (UnitInfo roots _ _ _ _ _ _)) executing name body =
  let local n = L.not (IS.member (nameId n) excluded || IM.member (nameId n) roots || skipLet ctx n)
      hide ids n = IS.delete (nameId n) ids
      go ids direct term =
        let tracked n = IS.member (nameId n) ids
            alias arg = case arg of
              IR.CVar n -> tracked n
              _ -> False
            clear arg = L.not (L.any tracked (captureNames ctx arg))
            -- Both sides must lower as scalars. Otherwise checkedOperands
            -- would have to reconstruct a box for the read.
            scalar arg = case arg of
              IR.CVar n -> tracked n || (declaredRep ctx n IR.RepDouble && clear arg)
              IR.CDouble _ -> True
              IR.CApp (IR.CPrim PSqrtDouble) v -> scalar v
              IR.CApp (IR.CApp (IR.CPrim PSubDouble) a) b -> scalar a && scalar b
              IR.CApp (IR.CApp (IR.CPrim PDivDouble) a) b -> scalar a && scalar b
              _ -> False
            strict arg = case arg of
              IR.CApp (IR.CApp (IR.CPrim PLtDouble) a) b -> scalar a && scalar b || clear arg
              IR.CApp (IR.CApp (IR.CPrim PEqDouble) a) b -> scalar a && scalar b || clear arg
              IR.CApp (IR.CPrim PDoubleToBits) a -> scalar a || clear arg
              _ -> clear arg
            next = go ids direct
            seqUse a rest = (alias a || strict a) && next rest
         in IS.null ids || case term of
              IR.CLet n _ rhs rest ->
                if alias rhs
                  then local n && go (IS.insert (nameId n) ids) direct rest
                  else clear rhs && go (hide ids n) direct rest
              IR.CCase scrut binder _ alts -> case IR.isSeqCore term of
                Just (a, rest) -> seqUse a rest
                Nothing ->
                  let inner = case binder of
                        Just n -> hide ids n
                        Nothing -> ids
                      arm (IR.CoreAlt pat rhs) = go (L.foldlStrict hide inner (IR.patternNames pat)) direct rhs
                   in strict scrut && L.all arm alts
              IR.CApp (IR.CApp (IR.CPrim PSeq) a) rest -> seqUse a rest
              IR.CApp (IR.CApp (IR.CApp (IR.CPrim PIfThenElse) c) y) n -> strict c && next y && next n
              IR.CApp (IR.CApp (IR.CPrim PIOBind) act) (IR.CLam n _ rest) ->
                directIO ctx act && go ids True act && go (hide ids n) direct rest
              IR.CApp (IR.CApp (IR.CApp (IR.CPrim PWriteDoubleArray) a) i) v ->
                clear a && clear i && (direct && scalar v || clear v)
              IR.CApp (IR.CApp (IR.CApp (IR.CPrim PWriteIntArray) a) i) v ->
                clear a && clear i && (direct && strict v || clear v)
              _ -> clear term
   in local name && Core.remainingCoreSize 512 body >= 0 && go (IS.singleton (nameId name)) executing body

-- Only repeat variables or literal keys. The read binder must not
-- rebind either operand, and the increment must not need the snapshot
-- (even via an implicit worker capture). The runtime add takes evaluated
-- handles and returns the immutable value from before the write.
tableUpdate :: Context -> XName -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> Maybe (IR.CoreExpr, XName, IR.CoreExpr)
tableUpdate ctx old table key body =
  let same a b = case (a, b) of
        (IR.CVar x, IR.CVar y) -> IR.eqXName x y && L.not (IR.eqXName x old)
        (IR.CInt x, IR.CInt y) -> x == y
        _ -> False
      snapshot arg = case arg of
        IR.CVar n -> IR.eqXName n old
        _ -> False
   in case IR.applications body of
        (IR.CPrim PIOBind, [write, IR.CLam done _ rest]) -> case IR.applications write of
          (IR.CPrim PWriteIntTable, [dest, index, value]) ->
            if same table dest && same key index
              then case IR.applications value of
                (IR.CPrim PAddInt, [a, b]) ->
                  let delta = if snapshot a then b else a
                   in if (snapshot a || snapshot b)
                        && Core.remainingCoreSize 128 delta
                        >= 0
                        && L.not (IS.member (nameId old) (Core.freeCoreIds IS.empty IS.empty delta))
                        && L.not (L.any (IR.eqXName old) (captureNames ctx delta))
                        then Just (delta, done, rest)
                        else Nothing
                _ -> Nothing
              else Nothing
          _ -> Nothing
        _ -> Nothing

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
            then
              let following = if wantValue then DirectResult next else IOAction width next
                  boxedRead = do
                    v <- valueIn DirectResult ctx scope act
                    lower ctx (addLocal scope x v (CG.ioActionProducesWhnf act)) following body
               in case act of
                    IR.CApp (IR.CApp (IR.CPrim PReadIntTable) table) key ->
                      case if wantValue then tableUpdate ctx x table key body else Nothing of
                        Just (delta, done, rest) -> do
                          tv <- evaluate ctx scope table
                          kv <- evaluate ctx scope key
                          dv <- evaluate ctx scope delta
                          old <- runtime "mlf_add_int_table" [tv, kv, dv]
                          lower ctx (addLocal (addLocal scope x old True) done (LImm 12) True) following rest
                        Nothing -> boxedRead
                    IR.CApp (IR.CApp (IR.CPrim PReadDoubleArray) a) i ->
                      if localDoubleRead ctx wantValue x body
                        then do
                          base <- evaluate ctx scope a
                          ix <- evaluate ctx scope i
                          k <- E.indexValue base ix
                          address <- E.cell base k False
                          d <- load LF64 address 0
                          lower ctx (addBinding scope x (UnboxedDouble d)) following body
                        else boxedRead
                    _ -> boxedRead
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
        (IR.CPrim PWriteDoubleArray, [a, i, rhs]) ->
          if wantValue
            then do
              base <- evaluate ctx scope a
              ix <- evaluate ctx scope i
              k <- E.indexValue base ix
              arg <- doubleOperand ctx scope rhs
              d <- case arg of
                ScalarDouble v _ -> result v
                BoxedOperand v -> unboxDouble v
              E.storeCell base k LF64 False d >>= finish next
            else ordinary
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
          -- This callback is fresh and only runs when the action executes.
          -- The first invocation of a loop can arrive here before the
          -- recursive caller reaches its direct worker.
          let local = localScope names saved strict
              ordinary = lower ctx local mode term
          if returns
            then case loopProducer ctx local term of
              Just emitLoop -> emitLoop
              Nothing -> ordinary
            else ordinary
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

-- Unpack a boxed LGc value into a private ReturnConv when a non-CPR
-- callee or fallback expression sits in tail position of a CPR worker.
unpackBoxedReturn :: Context -> W.ReturnConv -> LowValue -> Build Supply ()
unpackBoxedReturn ctx@(Context _ _ _ _ _ _ _ (UnitInfo _ _ layouts _ _ _ _)) retConv value = case retConv of
  W.RetProd _ _ arity -> do
    fields <- L.mapM (\i -> load LGc value (Case.fieldOffset arity i)) (L.range 0 (arity - 1))
    close (LRet fields)
  W.RetSum [(_, t0, a0), (_, t1, a1)] -> do
    b0 <- label
    b1 <- label
    other <- label
    needsDefault <- Case.dispatch layouts value False other [(t0, b0), (t1, b1)]
    let emitArm key arity = do
          payload <- if arity == 0 then result (LImm 0) else load LGc value (Case.fieldOffset arity 0)
          close (LRet [LImm key, payload])
    begin b0 []
    emitArm 0 a0
    begin b1 []
    emitArm 1 a1
    if needsDefault
      then do
        begin other []
        emit (R.runtimeCall 0 "mlf_match_failure" [])
        close LTrap
      else result ()
  _ -> failure "invalid boxed return unpack shape"

callPartsRaw :: String -> [LowType] -> [(LowType, LowValue)] -> Build Supply [LowValue]
callPartsRaw sym retTypes actual = do
  ids <- L.mapM (\_ -> fresh) retTypes
  emit (LCall (L.zip ids retTypes) (LSymbol sym) actual)
  result (L.map LReg ids)

-- Only a private CPR producer enters ReturnParts. Constructor writes always
-- use declared strict bits (never inferred bits). Compatible worker calls
-- emit real LTail; narrower RetProd inside RetSum tags without allocating.
returnParts :: Context -> Scope -> XName -> W.ReturnConv -> IR.CoreExpr -> Build Supply ()
returnParts ctx@(Context _ _ _ _ _ _ facts _) scope _ shape expr =
  let fields c bits args = do
        values <- constructorFields ctx scope bits args
        case shape of
          W.RetProd expected _ count ->
            if eqString c expected && L.length values == count
              then close (LRet values)
              else failure "inconsistent private product result"
          W.RetSum [(c0, _, a0), (c1, _, a1)] ->
            let out key expected width =
                  if eqString c expected && L.length values == width
                    then case values of
                      [] -> close (LRet [LImm key, LImm 0])
                      [v] -> close (LRet [LImm key, v])
                      _ -> failure "inconsistent private sum result"
                    else failure "inconsistent private sum result"
             in if eqString c c0 then out 0 c0 a0 else out 1 c1 a1
          _ -> failure "inconsistent private result convention"
      fallbackBoxed = do
        v <- evaluate ctx scope expr
        unpackBoxedReturn ctx shape v
   in case expr of
        IR.CCon c -> fields c (CF.constructorStrictBits (WW.cgfConstructorFacts facts) c) []
        _ -> case IR.applications expr of
          (IR.CCon c, args) -> fields c (CF.constructorStrictBits (WW.cgfConstructorFacts facts) c) args
          (IR.CVar callee, args) -> case WW.matchStrictWrapperCore (WW.cgfStrictWrappers facts) expr of
            Just (WW.StrictCtorCall c bits actual) -> fields c bits actual
            Nothing -> case (worker ctx callee, privateEntry ctx callee) of
              (Just f, Just calleeEntry) ->
                if L.length args == L.length (A.parameters f)
                  then
                    if W.sameReturnConv shape (W.peReturn calleeEntry)
                      then do
                        actual <- preparePrivateArgs ctx scope f calleeEntry args
                        close (LTail (LSymbol (W.peSymbol calleeEntry)) actual)
                      else case (shape, W.peReturn calleeEntry) of
                        (W.RetSum [(c0, _, _), (c1, _, _)], W.RetProd pc _ pa) ->
                          let keyOpt = if eqString pc c0 then Just 0 else if eqString pc c1 then Just 1 else Nothing
                           in case keyOpt of
                                Just key ->
                                  if pa <= 1
                                    then do
                                      actual <- preparePrivateArgs ctx scope f calleeEntry args
                                      vs <- callPartsRaw (W.peSymbol calleeEntry) (W.peRetTypes calleeEntry) actual
                                      let payload = case vs of
                                            [v] -> v
                                            _ -> LImm 0
                                      close (LRet [LImm key, payload])
                                    else fallbackBoxed
                                Nothing -> fallbackBoxed
                        _ -> fallbackBoxed
                  else fallbackBoxed
              _ -> fallbackBoxed
          _ -> fallbackBoxed

-- Reconstruct the boxed entry `mlf.worker.<id>` for escaping closures,
-- partial applications, exports, ST fuel-exhaustion fallback, and non-case
-- consumers. Unpacks in exact wsEvalOrder via preparePrivateArgs.
boxedAdapter :: Context -> XName -> A.WorkerFunction -> W.PrivateEntry -> [LowValue] -> Build Supply ()
boxedAdapter ctx _ f entry values = do
  let names = L.append (A.captures f) (A.parameters f)
      adapterScope = localScope names values (W.order f)
  actual <- preparePrivateArgs ctx adapterScope f entry (L.map IR.CVar (A.parameters f))
  let sym = W.peSymbol entry
  case W.peReturn entry of
    W.RetBoxed -> close (LTail (LSymbol sym) actual)
    W.RetDouble -> do
      d <- call LF64 (LSymbol sym) actual
      v <- boxDouble d
      close (LRet [v])
    W.RetProd _ tag _ -> do
      vs <- callPartsRaw sym (W.peRetTypes entry) actual
      v <- construct tag vs
      close (LRet [v])
    W.RetSum [(_, t0, a0), (_, t1, a1)] -> do
      vs <- callPartsRaw sym [LI64, LGc] actual
      case vs of
        [key, field] -> do
          test <- compareValue LI64 LEq key (LImm 0)
          yes <- label
          no <- label
          branch test yes no
          begin yes []
          v0 <- construct t0 (if a0 == 0 then [] else [field])
          close (LRet [v0])
          begin no []
          v1 <- construct t1 (if a1 == 0 then [] else [field])
          close (LRet [v1])
        _ -> failure "bad private sum adapter"
    _ -> failure "bad private result adapter"

bindReturnedFields :: [Maybe XName] -> [Bool] -> Scope -> [LowValue] -> Scope
bindReturnedFields fields strict local values = case (fields, values) of
  ([], _) -> local
  (field : rest, v : more) ->
    let step known tail = case field of
          Nothing -> bindReturnedFields rest tail local more
          Just n -> bindReturnedFields rest tail (addLocal local n v known) more
     in case strict of
          [] -> step False []
          flag : tail -> step flag tail
  _ -> local

emitPartsCase ::
  Context ->
  Scope ->
  Exit ->
  XName ->
  A.WorkerFunction ->
  W.PrivateEntry ->
  [IR.CoreExpr] ->
  [IR.CoreAlt] ->
  Build Supply ()
emitPartsCase ctx scope dest _ f entry args alts =
  let findCtor expected remaining = case remaining of
        [] -> Nothing
        IR.CoreAlt (XConstructorPattern c fields) body : rest ->
          if eqString c expected then Just (fields, body) else findCtor expected rest
        _ : rest -> findCtor expected rest
      findDefault remaining = case remaining of
        [] -> Nothing
        IR.CoreAlt (XDefaultPattern _) body : _ -> Just body
        _ : rest -> findDefault rest
      defOpt = findDefault alts
      runArm ctor payloadOpt = case findCtor ctor alts of
        Just (fields, body) ->
          let strict = readStrictBits ctx ctor
              vals = case payloadOpt of
                Nothing -> []
                Just xs -> xs
           in lower ctx (bindReturnedFields fields strict scope vals) dest body
        Nothing -> case defOpt of
          Just body -> lower ctx scope dest body
          Nothing -> do
            emit (R.runtimeCall 0 "mlf_match_failure" [])
            close LTrap
   in do
        actual <- preparePrivateArgs ctx scope f entry args
        values <- callPartsRaw (W.peSymbol entry) (W.peRetTypes entry) actual
        case (W.peReturn entry, values) of
          (W.RetProd ctor _ arity, xs) ->
            if L.length xs == arity
              then runArm ctor (Just xs)
              else failure "unexpected product arity on private result"
          (W.RetSum [(c0, _, a0), (c1, _, a1)], [key, x]) -> do
            test <- compareValue LI64 LEq key (LImm 0)
            yes <- label
            no <- label
            branch test yes no
            begin yes []
            runArm c0 (if a0 == 0 then Nothing else Just [x])
            begin no []
            runArm c1 (if a1 == 0 then Nothing else Just [x])
          _ -> failure "unexpected case on private result"

partsCase :: Context -> Scope -> Exit -> IR.CoreExpr -> Maybe XName -> [IR.CoreAlt] -> Maybe (Build Supply ())
partsCase ctx scope dest scrutinee binder alts =
  case IR.applications scrutinee of
    (IR.CVar n, args@(_ : _)) -> case (worker ctx n, privateEntry ctx n) of
      (Just f, Just entry) ->
        let retConv = W.peReturn entry
         in case retConv of
              W.RetProd _ _ _ ->
                if L.length args == L.length (A.parameters f) && W.matchesReturnConv retConv binder alts
                  then Just (emitPartsCase ctx scope dest n f entry args alts)
                  else Nothing
              W.RetSum _ ->
                if L.length args == L.length (A.parameters f) && W.matchesReturnConv retConv binder alts
                  then Just (emitPartsCase ctx scope dest n f entry args alts)
                  else Nothing
              _ -> Nothing
      _ -> Nothing
    _ -> Nothing

matchLetParts :: Context -> Scope -> Exit -> XName -> IR.CoreExpr -> IR.CoreExpr -> Maybe (Build Supply ())
matchLetParts ctx@(Context _ _ _ _ _ _ _ (UnitInfo roots _ _ entries _ _ _)) scope dest r rhs body =
  let blocked n = skipLet ctx n || IM.member (nameId n) roots
      lookupRet cid = case IM.lookup cid entries of
        Just entry -> case W.peReturn entry of
          rc@(W.RetProd _ _ _) -> Just rc
          rc@(W.RetSum _) -> Just rc
          _ -> Nothing
        Nothing -> Nothing
      lookupArity callee = case worker ctx callee of
        Just f -> Just (L.length (A.parameters f))
        Nothing -> Nothing
   in case W.matchLetCprConsumer blocked lookupArity lookupRet r rhs body of
        Nothing -> Nothing
        Just (W.LetCprMatch callee args _ alts) -> case (worker ctx callee, privateEntry ctx callee) of
          (Just f, Just entry) -> Just (emitPartsCase ctx scope dest callee f entry args alts)
          _ -> Nothing

-- Zero-allocation pattern match on an already-unpacked ParamUnboxedProd binding.
-- Uses unbounded W.altBodiesFreeOfUnbounded (shared D.occursFreeId with Demand)
-- so planning and emission agree on all body sizes (P1-2).
unpackedProdCase :: Context -> Scope -> Exit -> IR.CoreExpr -> Maybe XName -> [IR.CoreAlt] -> Maybe (Build Supply ())
unpackedProdCase ctx scope@(Scope locals _) dest scrutinee binder alts =
  case scrutinee of
    IR.CVar v -> case IM.lookup (nameId v) locals of
      Just (UnpackedProd ctor arity fieldMap) ->
        let binderDead = case binder of
              Nothing -> True
              Just b -> W.altBodiesFreeOfUnbounded b alts
         in if L.not binderDead
              then Nothing
              else
                let bindPat local i remaining = case remaining of
                      [] -> local
                      mf : rest ->
                        let next = case mf of
                              Nothing -> local
                              Just n -> case IM.lookup i fieldMap of
                                Just (FieldBoxed val known) -> addLocal local n val known
                                Just (FieldDouble d) -> addBinding local n (UnboxedDouble d)
                                Nothing -> local
                            i1 = i + 1
                         in seq next (seq i1 (bindPat next i1 rest))
                    findArm remaining = case remaining of
                      [] -> Nothing
                      IR.CoreAlt (XConstructorPattern c fields) body : rest ->
                        if eqString c ctor && L.length fields == arity
                          then Just (lower ctx (bindPat scope 0 fields) dest body)
                          else findArm rest
                      IR.CoreAlt (XDefaultPattern Nothing) body : _ ->
                        Just (lower ctx scope dest body)
                      _ : rest -> findArm rest
                 in findArm alts
      _ -> Nothing
    _ -> Nothing

doubleBinOp :: Primitive -> Maybe LowBin
doubleBinOp p = case p of
  PAddDouble -> Just LFAdd
  PSubDouble -> Just LFSub
  PMulDouble -> Just LFMul
  PDivDouble -> Just LFDiv
  _ -> Nothing

-- Only the representation of a binder or constructor field is evidence.
-- In particular, a hint inferred from this use cannot remove a tag check.
declaredRep :: Context -> XName -> IR.RuntimeRep -> Bool
declaredRep (Context _ _ _ _ _ _ _ (UnitInfo _ _ _ _ _ _ reps)) n rep =
  IR.eqRuntimeRep (IM.findWithDefault IR.RepPtr (nameId n) reps) rep

-- Retain the original handle or static literal when a sibling lacks a
-- proof. Only a computed scalar needs a fresh box on the checked path.
data DoubleOperand = ScalarDouble LowValue (Build Supply LowValue) | BoxedOperand LowValue

boxedOperand :: DoubleOperand -> Build Supply LowValue
boxedOperand operand = case operand of
  ScalarDouble _ asBox -> asBox
  BoxedOperand v -> result v

checkedOperands :: Primitive -> DoubleOperand -> DoubleOperand -> Build Supply LowValue
checkedOperands p a b = do
  x <- boxedOperand a
  y <- boxedOperand b
  emitPrimitive p [x, y]

doubleComparison :: Context -> Scope -> Primitive -> IR.CoreExpr -> IR.CoreExpr -> Maybe (Build Supply LowValue)
doubleComparison ctx scope p a b =
  let compare cmp = do
        left <- doubleOperand ctx scope a
        right <- doubleOperand ctx scope b
        case (left, right) of
          (ScalarDouble x _, ScalarDouble y _) -> compareValue LF64 cmp x y
          _ -> do
            tested <- checkedOperands p left right
            compareValue LGc LEq tested (LImm 6)
   in case p of
        PEqDouble -> Just (compare LFOEq)
        PLtDouble -> Just (compare LFOLt)
        _ -> Nothing

isUnboxedLocalInt :: Scope -> IR.CoreExpr -> Bool
isUnboxedLocalInt (Scope locals _) expr = case expr of
  IR.CVar n -> case IM.lookup (nameId n) locals of
    Just (UnboxedInt _) -> True
    _ -> False
  _ -> False

wordBinOp :: Primitive -> IR.CoreExpr -> Maybe LowBin
wordBinOp p rhs =
  let shift op = case rhs of
        IR.CInt n -> if n >= 0 && n < 64 then Just op else Nothing
        _ -> Nothing
   in case p of
        PAddInt -> Just LAdd
        PSubInt -> Just LSub
        PMulInt -> Just LMul
        PAndInt -> Just LAnd
        POrInt -> Just LOr
        PXorInt -> Just LXor
        PShiftLInt -> shift LShl
        PShiftRInt -> shift LAShr
        PUnsignedShiftRInt -> shift LLShr
        _ -> Nothing

wordUnaryOp :: Primitive -> Maybe LowUnary
wordUnaryOp p = case p of
  PCountLeadingZerosInt -> Just LClz
  PCountTrailingZerosInt -> Just LCtz
  PPopCountInt -> Just LPopCount
  _ -> Nothing

wordCmpOp :: Primitive -> Maybe LowCmp
wordCmpOp p = case p of
  PEqInt -> Just LEq
  PLtInt -> Just LSLt
  PUnsignedLtInt -> Just LULt
  _ -> Nothing

isWideIntLit :: IR.CoreExpr -> Bool
isWideIntLit expr = case expr of
  IR.CInt n -> n < (0 - 4611686018427387904) || n >= 4611686018427387904
  _ -> False

isWordExpr :: IR.CoreExpr -> Bool
isWordExpr expr = case expr of
  IR.CApp (IR.CApp (IR.CPrim p) _) b -> L.isJust (wordBinOp p b)
  IR.CApp (IR.CPrim p) _ -> L.isJust (wordUnaryOp p)
  _ -> False

useWordChain :: Scope -> Primitive -> IR.CoreExpr -> IR.CoreExpr -> Bool
useWordChain scope p a b =
  isUnboxedLocalInt scope a
    || isUnboxedLocalInt scope b
    || isWordExpr a
    || isWordExpr b
    || isWideIntLit a
    || isWideIntLit b
    || Prim.eqPrimitive p PMulInt

evaluateInt :: Int -> Context -> Scope -> IR.CoreExpr -> Build Supply LowValue
evaluateInt depth ctx scope@(Scope locals _) expr =
  let fallback = do
        v <- evaluate ctx scope expr
        unboxIntWord v
   in case expr of
        IR.CInt n -> result (LImm n)
        IR.CVar n -> case IM.lookup (nameId n) locals of
          Just (UnboxedInt w) -> result w
          _ -> do
            v <- lookupForced ctx scope n
            unboxIntWord v
        _ ->
          if depth <= 0
            then fallback
            else case expr of
              IR.CApp (IR.CApp (IR.CPrim p) a) b -> case wordBinOp p b of
                Just op -> do
                  x <- evaluateInt (depth - 1) ctx scope a
                  y <- evaluateInt (depth - 1) ctx scope b
                  binary LI64 op x y
                Nothing -> fallback
              IR.CApp (IR.CPrim p) a -> case wordUnaryOp p of
                Just op -> do
                  x <- evaluateInt (depth - 1) ctx scope a
                  define (\r -> LUnary r LI64 op x)
                Nothing -> fallback
              _ -> fallback

-- Push child CoreExprs onto a worklist, omitting subtrees that shadow `skipId` (when `skipId >= 0`).
pushCoreChildren :: Int -> IR.CoreExpr -> [IR.CoreExpr] -> [IR.CoreExpr]
pushCoreChildren skipId term rest =
  let shadowed n = skipId >= 0 && nameId n == skipId
      anyShadowed = L.any shadowed
      pushAlt (IR.CoreAlt pat b) w = if anyShadowed (IR.patternNames pat) then w else b : w
   in case term of
        IR.CApp f a -> f : a : rest
        IR.CLam n _ b -> if shadowed n then rest else b : rest
        IR.CLet n _ rhs b -> if shadowed n then rhs : rest else rhs : b : rest
        IR.CLetRec defs b ->
          if L.any (\(n, _, _) -> shadowed n) defs
            then rest
            else L.foldr (\(_, _, r) w -> r : w) (b : rest) defs
        IR.CJoin _ _ ps rhs b -> if L.any (\(_, p) -> shadowed p) ps then b : rest else rhs : b : rest
        IR.CJoinRec _ defs b ->
          L.foldr (\(_, ps, rhs) w -> if L.any (\(_, p) -> shadowed p) ps then w else rhs : w) (b : rest) defs
        IR.CJump _ args -> L.append args rest
        IR.CCase scrut mb _ alts ->
          let alts' = case mb of
                Just n -> if shadowed n then rest else L.foldr pushAlt rest alts
                Nothing -> L.foldr pushAlt rest alts
           in scrut : alts'
        _ -> rest

-- Bounded O(1)-stack use classifier (budget 512 nodes) separating scalar Int uses from boxed uses.
scalarUseSummary :: Int -> IntMap Target -> Maybe (Int, Int) -> Int -> IR.CoreExpr -> (Bool, Int, Int)
scalarUseSummary budget targets selfSlot targetId root =
  go budget 0 0 [root]
  where
    isSelf e = case e of
      IR.CVar n -> nameId n == targetId
      _ -> False
    countScalar e = if isSelf e then (1, []) else (0, [e])
    go rem sc bx work =
      seq
        rem
        ( seq
            sc
            ( seq
                bx
                ( if rem <= 0
                    then (False, sc, bx)
                    else case work of
                      [] -> (True, sc, bx)
                      term : rest -> case term of
                        IR.CVar n -> go (rem - 1) sc (if nameId n == targetId then bx + 1 else bx) rest
                        IR.CJump j args ->
                          let jid = nameId j
                              unboxed idx = case IM.lookup jid targets of
                                Just (Target _ _ _ tys) -> case L.at idx tys of
                                  Just ty -> sameType ty LI64
                                  Nothing -> False
                                Nothing -> case selfSlot of
                                  Just (sj, sk) -> jid == sj && idx == sk
                                  Nothing -> False
                              step (sAcc, wAcc) (idx, arg) =
                                if unboxed idx && isSelf arg then (sAcc + 1, wAcc) else (sAcc, arg : wAcc)
                              (sc1, nextWork) = L.foldlStrict step (sc, rest) (L.zip (L.range 0 (L.length args - 1)) args)
                           in go (rem - 1) sc1 bx nextWork
                        IR.CCase _ _ _ _ -> case IR.isSeqCore term of
                          Just (first, second) ->
                            go (rem - 1) sc bx (if isSelf first then second : rest else first : second : rest)
                          Nothing -> go (rem - 1) sc bx (pushCoreChildren targetId term rest)
                        IR.CApp f a -> case f of
                          IR.CApp (IR.CPrim PSeq) first ->
                            go (rem - 1) sc bx (if isSelf first then a : rest else first : a : rest)
                          IR.CApp (IR.CPrim p) x ->
                            if L.isJust (wordBinOp p a) || L.isJust (wordCmpOp p)
                              then
                                let (d1, e1) = countScalar x
                                    (d2, e2) = countScalar a
                                 in go (rem - 1) (sc + d1 + d2) bx (L.append e1 (L.append e2 rest))
                              else go (rem - 1) sc bx (f : a : rest)
                          IR.CPrim p ->
                            if L.isJust (wordUnaryOp p)
                              then
                                let (d1, e1) = countScalar a
                                 in go (rem - 1) (sc + d1) bx (L.append e1 rest)
                              else go (rem - 1) sc bx (a : rest)
                          _ -> go (rem - 1) sc bx (f : a : rest)
                        _ -> go (rem - 1) sc bx (pushCoreChildren targetId term rest)
                )
            )
        )

shouldUnboxLocalInt :: Scope -> XName -> IR.CoreExpr -> Bool
shouldUnboxLocalInt (Scope _ targets) name body =
  case scalarUseSummary 512 targets Nothing (nameId name) body of
    (True, sc, bx) -> sc >= 1 && bx <= 1
    _ -> False

isIntJoinParam :: WW.CodegenFacts -> Scope -> XName -> Int -> IR.RuntimeRep -> XName -> IR.CoreExpr -> IR.CoreExpr -> [(XName, [(IR.RuntimeRep, XName)], IR.CoreExpr)] -> Bool
isIntJoinParam facts scope@(Scope _ targets) jName idx rep param rhs body defs =
  let isHintInt n = case IM.lookup (nameId n) (WW.cgfScalarHints facts) of
        Just SH.HintInt -> True
        _ -> False
      jid = nameId jName
      argIsInt e = case e of
        IR.CInt _ -> True
        IR.CVar n -> nameId n == nameId param || isHintInt n || isUnboxedLocalInt scope e
        _ -> isWordExpr e
      checkJumps rem work =
        seq
          rem
          ( if rem <= 0
              then False
              else case work of
                [] -> True
                t : rs -> case t of
                  IR.CJump target args ->
                    let ok =
                          nameId target /= jid || case L.at idx args of
                            Just a -> argIsInt a
                            Nothing -> False
                     in ok && checkJumps (rem - 1) (L.append args rs)
                  _ -> checkJumps (rem - 1) (pushCoreChildren (0 - 1) t rs)
          )
      provenInt = case rep of
        IR.RepInt -> True
        _ -> isHintInt param || checkJumps 512 (body : L.map (\(_, _, r) -> r) defs)
   in provenInt && case scalarUseSummary 512 targets (Just (jid, idx)) (nameId param) rhs of
        (True, sc, bx) -> sc >= 1 && bx == 0
        _ -> False

doubleBits :: DoubleOperand -> Build Supply LowValue
doubleBits operand = case operand of
  ScalarDouble x _ -> do
    bits <- define (\r -> LUnary r LI64 (LBitcast LF64) x)
    runtime "mlf_box_int64" [bits]
  BoxedOperand v -> emitPrimitive PDoubleToBits [v]

-- Prove and emit saturated arithmetic in a single postorder walk. A failed
-- proof carries the checked value up the same stack, never restarting the
-- walk at a child. Finish the left operand before entering the right.
data DoubleFrame
  = DoubleLeft Primitive LowBin IR.CoreExpr
  | DoubleRight Primitive LowBin DoubleOperand
  | DoubleSqrt
  | DoubleFromBits

doubleOperand :: Context -> Scope -> IR.CoreExpr -> Build Supply DoubleOperand
doubleOperand = doubleOperandWith False

doubleOperandWith :: Bool -> Context -> Scope -> IR.CoreExpr -> Build Supply DoubleOperand
doubleOperandWith readyInts ctx scope@(Scope locals _) term =
  let integer arg = case arg of
        IR.CInt _ -> True
        IR.CVar n -> declaredRep ctx n IR.RepInt
        _ -> False
      convert w = define (\r -> LUnary r LF64 LSIToFP w)
      fromInt stack proven x = do
        bits <- cast LGc LI64 x
        small <- define (\r -> LUnary r LI1 (LTrunc LI64) bits)
        let fast = binary LI64 LAShr bits (LImm 1) >>= convert
            slow =
              if proven
                then runtime "mlf_int_to_double" [x]
                else emitPrimitive PIntToDouble [x] >>= unboxDouble
        choice LF64 small fast slow >>= scalar stack
      resume stack value = case stack of
        [] -> result value
        DoubleFromBits : rest -> do
          bits <- doubleBits value
          fromInt rest (case value of ScalarDouble _ _ -> True; _ -> False) bits
        DoubleLeft p op rhs : rest -> enter (DoubleRight p op value : rest) rhs
        DoubleRight p op lhs : rest -> case (lhs, value) of
          (ScalarDouble x _, ScalarDouble y _) -> binary LF64 op x y >>= scalar rest
          _ -> checkedOperands p lhs value >>= boxed rest
        DoubleSqrt : rest -> case value of
          ScalarDouble d _ -> define (\r -> LUnary r LF64 LFSqrt d) >>= scalar rest
          BoxedOperand x -> emitPrimitive PSqrtDouble [x] >>= boxed rest
      scalar stack d = resume stack (ScalarDouble d (boxDouble d))
      boxed stack x = resume stack (BoxedOperand x)
      enter stack expr =
        let ordinary = evaluate ctx scope expr >>= boxed stack
         in case expr of
              IR.CDouble d -> resume stack (ScalarDouble (LBits (doubleToBits d)) (doubleValue d))
              IR.CVar n -> case IM.lookup (nameId n) locals of
                Just (UnboxedDouble d) -> scalar stack d
                _ ->
                  if declaredRep ctx n IR.RepDouble
                    then do
                      v <- lookupForced ctx scope n
                      d <- unboxDouble v
                      resume stack (ScalarDouble d (result v))
                    else ordinary
              IR.CApp _ _ -> case IR.applications expr of
                (IR.CPrim p, [a, b]) -> case doubleBinOp p of
                  Just op -> enter (DoubleLeft p op b : stack) a
                  Nothing -> ordinary
                (IR.CPrim PSqrtDouble, [a]) -> enter (DoubleSqrt : stack) a
                (IR.CPrim PIntToDouble, [IR.CApp (IR.CPrim PDoubleToBits) a]) -> enter (DoubleFromBits : stack) a
                (IR.CPrim PIntToDouble, [a]) ->
                  if isUnboxedLocalInt scope a
                    then evaluateInt 0 ctx scope a >>= convert >>= scalar stack
                    else evaluate ctx scope a >>= fromInt stack (readyInts || integer a)
                (IR.CVar callee, args) -> case directDoubleWorker ctx callee args of
                  Just (f, entry) -> do
                    actual <- preparePrivateArgs ctx scope f entry args
                    if inlineDoubleLeaf ctx f
                      then do
                        inner <- checked (privateScope ctx f entry (L.map L.snd actual))
                        evaluateDouble ctx (leafScope ctx scope entry args inner) (A.functionBody f) >>= scalar stack
                      else call LF64 (LSymbol (W.peSymbol entry)) actual >>= scalar stack
                  Nothing -> ordinary
                _ -> ordinary
              _ -> ordinary
   in enter [] term

-- Only a typed destination can request an unboxed control-flow join.
evaluateDouble :: Context -> Scope -> IR.CoreExpr -> Build Supply LowValue
evaluateDouble ctx scope term =
  let control = continuationDouble ctx scope term
      operand = do
        arg <- doubleOperand ctx scope term
        case arg of
          ScalarDouble d _ -> result d
          BoxedOperand v -> unboxDouble v
   in case term of
        IR.CLet _ _ _ _ -> control
        IR.CLetRec _ _ -> control
        IR.CJoin _ _ _ _ _ -> control
        IR.CJoinRec _ _ _ -> control
        IR.CCase _ _ _ _ -> control
        IR.CApp _ _ -> case IR.applications term of
          (IR.CPrim PIfThenElse, [_, _, _]) -> control
          (IR.CPrim PSeq, [_, _]) -> control
          _ -> operand
        _ -> operand

continuationDouble :: Context -> Scope -> IR.CoreExpr -> Build Supply LowValue
continuationDouble ctx scope term = do
  k <- label
  lower ctx scope (ContinueDouble k) term
  r <- fresh
  begin k [(r, LF64)]
  result (LReg r)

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
      intBranch cmp a b = do
        x <- evaluateInt 16 ctx scope a
        y <- evaluateInt 16 ctx scope b
        cond <- compareValue LI64 cmp x y
        branch cond yes no
        result (scope, scope)
   in case IR.applications expr of
        (IR.CPrim PIfThenElse, [c, IR.CBool True, IR.CBool False]) -> testBranches ctx scope yes no c
        (IR.CPrim PIfThenElse, [c, IR.CBool False, IR.CBool True]) -> do
          (y, n) <- testBranches ctx scope no yes c
          result (n, y)
        (IR.CPrim PIfThenElse, [c, IR.CBool b, n]) -> chain c n True b
        (IR.CPrim PIfThenElse, [c, y, IR.CBool b]) -> chain c y False b
        (IR.CPrim p, [a, b]) -> case doubleComparison ctx scope p a b of
          Just comparison -> do
            cond <- comparison
            branch cond yes no
            result (scope, scope)
          Nothing -> case wordCmpOp p of
            Just cmp -> if useWordChain scope p a b then intBranch cmp a b else ordinary
            Nothing -> ordinary
        _ -> ordinary

lower :: Context -> Scope -> Exit -> IR.CoreExpr -> Build Supply ()
lower ctx scope dest term =
  let ordinary = lowerOrdinary ctx scope dest term
   in case dest of
        DirectWorker -> case loopProducer ctx scope term of
          Just emitLoop -> emitLoop
          Nothing -> ordinary
        _ -> ordinary

lowerOrdinary :: Context -> Scope -> Exit -> IR.CoreExpr -> Build Supply ()
lowerOrdinary ctx scope dest term =
  let wantDouble = case dest of
        ReturnDouble -> True
        ContinueDouble _ -> True
        _ -> False
      done expr = case dest of
        ReturnParts name shape -> returnParts ctx scope name shape expr
        StateResult depth next -> stepState ctx scope depth next expr
        IOAction width next -> stepIO ctx scope width next False expr
        DirectResult next -> stepIO ctx scope Nothing next True expr
        DirectWorker -> case doubleArrayRun ctx scope expr of
          Just runArray -> runArray
          Nothing -> case byteArrayRun ctx scope expr of
            Just runBytes -> runBytes
            Nothing -> stepIO ctx scope Nothing Return True expr
        _ ->
          if wantDouble
            then case IR.applications expr of
              (IR.CVar n, args@(_ : _)) -> namedCall ctx scope expr n args (invokePrivate dest) (finish dest)
              _ -> do
                d <- evaluateDouble ctx scope expr
                finishDouble dest d
            else case IR.applications expr of
              (IR.CVar n, args@(_ : _)) -> namedCall ctx scope expr n args (invokePrivate dest) (finish dest)
              _ -> do
                value <- evaluate ctx scope expr
                finish dest value
   in case term of
        IR.CLet n _ rhs body -> lowerLets ctx scope dest Nothing 0 n rhs body
        IR.CLetRec defs body -> do
          inner <- recursive ctx scope defs
          lower ctx inner dest body
        IR.CJoin kind n args rhs body -> joins ctx scope dest kind False [(n, args, rhs)] body
        IR.CJoinRec kind defs body -> joins ctx scope dest kind True defs body
        IR.CJump n args -> transfer ctx scope n args
        IR.CCase scrutinee binder _ alternatives ->
          let checkForward = case ctx of
                Context _ _ _ _ _ _ _ (UnitInfo roots _ _ _ _ _ _) ->
                  W.tailReturnForwardWith (\n -> skipLet ctx n || IM.member (nameId n) roots) (knownInScope scope) term
              returnForwarded = case dest of
                Return -> checkForward
                ReturnDouble -> checkForward
                ReturnParts _ _ -> checkForward
                _ -> Nothing
              normalCase = case unpackedProdCase ctx scope dest scrutinee binder alternatives of
                Just emitUnpacked -> emitUnpacked
                Nothing -> case partsCase ctx scope dest scrutinee binder alternatives of
                  Just emitParts -> emitParts
                  Nothing -> do
                    v <- evaluate ctx scope scrutinee
                    caseOf ctx (optional (markForced scope scrutinee v) binder v) dest v alternatives
           in case returnForwarded of
                Just inner -> lower ctx scope dest inner
                Nothing -> case IR.isSeqCore term of
                  Just (IR.CVar first, next) ->
                    if isUnboxedBinding scope first
                      then lower ctx scope dest next
                      else normalCase
                  _ -> normalCase
        IR.CApp _ _ -> case IR.applications term of
          (IR.CPrim PIfThenElse, [c, y, n]) -> do
            yes <- label
            no <- label
            (passed, failed) <- testBranches ctx scope yes no c
            begin yes []
            lower ctx passed dest y
            begin no []
            lower ctx failed dest n
          (IR.CPrim PSeq, [first, next]) ->
            let evalSeq = do
                  value <- evaluate ctx scope first
                  lower ctx (markForced scope first value) dest next
             in case first of
                  IR.CVar x ->
                    if isUnboxedBinding scope x
                      then lower ctx scope dest next
                      else evalSeq
                  _ -> evalSeq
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
    (IR.CPrim p, args) ->
      let ordinary = primitive ctx scope p args
          floating = doubleOperand ctx scope term >>= boxedOperand
       in case args of
            [a] -> case p of
              PDoubleToBits -> doubleOperand ctx scope a >>= doubleBits
              PSqrtDouble -> floating
              PIntToDouble -> floating
              _ -> case wordUnaryOp p of
                Just op ->
                  if isUnboxedLocalInt scope a || isWordExpr a || isWideIntLit a
                    then do
                      x <- evaluateInt 16 ctx scope a
                      w <- define (\r -> LUnary r LI64 op x)
                      boxIntWord w
                    else ordinary
                Nothing -> ordinary
            [a, b] -> case doubleComparison ctx scope p a b of
              Just comparison -> do
                c <- comparison
                define (\r -> LSelect r LGc c (LImm 6) (LImm 2))
              Nothing -> case doubleBinOp p of
                Just _ -> floating
                Nothing ->
                  if useWordChain scope p a b
                    then case wordCmpOp p of
                      Just cmp -> do
                        x <- evaluateInt 16 ctx scope a
                        y <- evaluateInt 16 ctx scope b
                        c <- compareValue LI64 cmp x y
                        define (\r -> LSelect r LGc c (LImm 6) (LImm 2))
                      Nothing -> case wordBinOp p b of
                        Just op -> do
                          x <- evaluateInt 16 ctx scope a
                          y <- evaluateInt 16 ctx scope b
                          w <- binary LI64 op x y
                          boxIntWord w
                        Nothing -> ordinary
                    else ordinary
            _ -> ordinary
    (IR.CCon name, args) -> knownConstructor ctx scope name args
    (IR.CVar n, args) -> namedCall ctx scope term n args callWorker result
    (head, args) -> do
      fn <- evaluate ctx scope head
      apply ctx scope fn args
  IR.CHole index -> failure ("unresolved dictionary evidence " ++ showInt index)
  _ -> continuation ctx scope term

privateScope :: Context -> A.WorkerFunction -> W.PrivateEntry -> [LowValue] -> Either String Scope
privateScope ctx f entry values =
  let caps = A.captures f
      strictCapSet = IS.fromList (W.peStrictCaptures entry)
      bindCaps env idx capList vals =
        seq
          env
          ( seq
              idx
              ( case (capList, vals) of
                  ([], rest) -> Right (env, rest)
                  (c : cs, v : vs) ->
                    let env' = addLocal env c v (IS.member idx strictCapSet)
                        idx' = idx + 1
                     in seq env' (seq idx' (bindCaps env' idx' cs vs))
                  _ -> Left "insufficient values for private worker captures"
              )
          )
      takeN n xs =
        let go acc remCount remXs =
              seq
                remCount
                ( if remCount <= 0
                    then Right (L.reverse acc, remXs)
                    else case remXs of
                      [] -> Left "insufficient values for unpacked product parameter"
                      v : vs ->
                        let acc' = v : acc
                            rem1 = remCount - 1
                         in seq acc' (seq rem1 (go acc' rem1 vs))
                )
         in go [] n xs
      bindParams env paramList vals =
        seq
          env
          ( case paramList of
              [] -> Right env
              pp : more -> case pp of
                W.PAbsent _ _ -> bindParams env more vals
                W.PBoxedLazy _ p -> case vals of
                  v : vs ->
                    let env' = addLocal env p v False
                     in seq env' (bindParams env' more vs)
                  [] -> Left "missing boxed lazy parameter value"
                W.PBoxedStrict _ p -> case vals of
                  v : vs ->
                    let env' = addLocal env p v True
                     in seq env' (bindParams env' more vs)
                  [] -> Left "missing boxed strict parameter value"
                W.PUnboxedDouble _ p -> case vals of
                  d : vs ->
                    let env' = addBinding env p (UnboxedDouble d)
                     in seq env' (bindParams env' more vs)
                  [] -> Left "missing unboxed double parameter value"
                W.PUnboxedProd _ p ctor arity fields ->
                  case takeN (L.length fields) vals of
                    Left err -> Left err
                    Right (fVals, restVals) ->
                      let canonBits = readStrictBits ctx ctor
                          addField m ((fIdx, fDem, ty), fv) =
                            let fb =
                                  if sameType ty LF64
                                    then FieldDouble fv
                                    else FieldBoxed fv (isFieldStrictDem fDem || L.fromMaybe False (L.at fIdx canonBits))
                                m' = IM.insert fIdx fb m
                             in seq fb (seq m' m')
                          fMap = L.foldlStrict addField IM.empty (L.zip fields fVals)
                          env' = addBinding env p (UnpackedProd ctor arity fMap)
                       in seq fMap (seq env' (bindParams env' more restVals))
          )
   in case bindCaps emptyScope 0 caps values of
        Left err -> Left err
        Right (capScope, afterCaps) -> bindParams capScope (W.peParams entry) afterCaps

lowerForReturn :: Context -> Scope -> XName -> W.ReturnConv -> IR.CoreExpr -> Build Supply ()
lowerForReturn ctx scope name retConv body = case retConv of
  W.RetBoxed -> lower ctx scope Return body
  W.RetDouble -> lower ctx scope ReturnDouble body
  _ -> lower ctx scope (ReturnParts name retConv) body

workerJob :: Context -> (XName, A.WorkerFunction) -> Job
workerJob ctx (name, f) =
  let names = L.append (A.captures f) (A.parameters f)
      enter values = lower ctx (localScope names values (W.order f)) Return (A.functionBody f)
   in Job (W.symbol name) (L.replicate (L.length names) LGc) enter

data Lowered a = Lowered a [Obj.Static] [CG.DirectWorkerExport] [(String, Int)]

-- Derive legal forward calls from the single finalized PrivateEntry table
-- and the admitted import contracts. A call site cannot manufacture a signature.
declarations :: Context -> [LowFunction] -> Map String R.Signature
declarations = declarationsWithPromoted M.empty

declarationsWithPromoted :: Map String String -> Context -> [LowFunction] -> Map String R.Signature
declarationsWithPromoted promoted ctx@(Context fs _ _ _ (NativeBindings _ factories direct _) entry _ (UnitInfo _ _ _ entries modes _ _)) adapters =
  let boxedSignature n = R.Signature (L.replicate n LGc) [LGc]
      addWorker table n f =
        let logical = L.length (A.parameters f) + L.length (A.captures f)
            args = L.replicate logical LGc
            ordinary = M.insert compareString (resolveWorkerSymbol promoted (W.symbol n)) (R.Signature args [LGc]) table
            withPrivate = case IM.lookup (nameId n) entries of
              Just priv ->
                if W.peNeedsAdapter priv
                  then M.insert compareString (W.peSymbol priv) (R.Signature (W.peArgTypes priv) (W.peRetTypes priv)) ordinary
                  else ordinary
              Nothing -> ordinary
            ioEntry = case IM.lookup (nameId n) modes of
              Just (_, mode) ->
                let add name = M.insert compareString name (R.Signature args [LGc])
                    base = add (ioSymbol n) withPrivate
                 in if readyIO ctx mode f then add (readyIOSymbol n) base else base
              Nothing -> withPrivate
            loopEntry = case (entry, IM.lookup (nameId n) modes) of
              (FusedEntry _, Just (_, Core.DirectIOVal)) ->
                let reps = loopReps ctx f
                 in if L.null (A.captures f) && L.any (IR.eqRuntimeRep IR.RepDouble) reps
                      then M.insert compareString (loopSymbol n) (R.Signature (L.map loopType reps) [LGc]) ioEntry
                      else ioEntry
              _ -> ioEntry
            stEntry = M.insert compareString (stateSymbol n) (R.Signature (LI64 : args) [LGc]) loopEntry
         in case stateProduct ctx f of
              Nothing -> stEntry
              Just shape -> M.insert compareString (statePartsSymbol n) (R.Signature (LI64 : args) (W.returnTypesOf shape)) stEntry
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
   in M.foldlWithKeyStrict addWorker table fs

-- A single lazy cursor is shared by production and optional phase
-- profiling. Advancing constructs one function. Do not hold the head of
-- the stream while consuming its tail: callbacks may close over a large
-- piece of source, but no completed function needs to stay resident.
data NativeStream = NativeStream (Map String R.Signature) (Either String Step)

data Step
  = Emit LowFunction (Either String Step)
  | Complete [Obj.Static] [CG.DirectWorkerExport] [(String, Int)]

-- Identify pure 0-force forwarding export wrappers (`_w_<slot>` -> `mlf.worker.<id>`)
-- so the first eligible slot promotes `mlf.worker.<id>` directly to its public
-- symbol (matching LLVM/Codegen.hs:681-768) while alias slots stay 0-force
-- trampolines retargeted to the promoted symbol.
extractPromotedWrappers :: [LowFunction] -> (Map String String, [LowFunction])
extractPromotedWrappers wrappers =
  let matchesParams ps as = case (ps, as) of
        ([], []) -> True
        ((r, LGc) : pr, (LGc, LReg ar) : arRest) -> r == ar && matchesParams pr arRest
        _ -> False
      isPureForward fn = case fn of
        LowFunction pubSym True params [LGc] [LowBlock _ [] [] (LTail (LSymbol targetSym) args)] ->
          if L.not (L.null params) && matchesParams params args && L.not (eqString pubSym targetSym)
            then Just (targetSym, pubSym)
            else Nothing
        _ -> Nothing
      step (promoted, revKept) fn = case isPureForward fn of
        Just (targetSym, pubSym) ->
          if M.member compareString targetSym promoted
            then (promoted, fn : revKept)
            else
              let next = M.insert compareString targetSym pubSym promoted
               in seq next (next, revKept)
        Nothing -> (promoted, fn : revKept)
   in if L.null wrappers
        then (M.empty, wrappers)
        else case L.foldlStrict step (M.empty, []) wrappers of
          (promoted, revKept) -> (promoted, L.reverse revKept)

-- Retarget the tail call of a kept export wrapper (e.g. an alias slot) to
-- the promoted public symbol without walking instructions.
retargetWrapper :: Map String String -> LowFunction -> LowFunction
retargetWrapper promoted fn@(LowFunction name exported params rets blocks) =
  if M.null promoted
    then fn
    else case blocks of
      [LowBlock l ps ops (LTail (LSymbol tgt) args)] -> case M.lookup compareString tgt promoted of
        Just pubSym -> LowFunction name exported params rets [LowBlock l ps ops (LTail (LSymbol pubSym) args)]
        Nothing -> fn
      _ -> fn

streamNative :: PreparedNativeUnit -> Either String NativeStream
streamNative unit@(PreparedNativeUnit (NativeBody _ tags layouts families facts bindings@(NativeBindings _ factories direct _)) entry) = do
  prepared <- W.plan unit
  case prepared of
    W.WorkerPlan term fs excluded strings roots exports wrappers -> do
      adapters <- Entry.functions entry
      let demands = IM.map (\dw -> (ABI.directWorkerArity dw, ABI.directWorkerStrictOrder dw)) direct
          analyze = A.letBodyDemandsWith (IM.keysSet strings) families demands fs
          W.PrivatePlanWithHints entries readFacts refinedHints declared =
            W.planPrivateWithHints entry tags families demands facts (IM.keysSet strings) excluded roots factories fs term
          factsWithHints =
            WW.CodegenFacts (WW.cgfConstructorFacts facts) (WW.cgfStrictWrappers facts) refinedHints
          info = UnitInfo roots analyze layouts entries (ioPlan fs) readFacts declared
          ctx = Context fs (IS.union excluded (IM.keysSet roots)) strings tags bindings entry factsWithHints info
          (promotedMap, keptWrappers) = extractPromotedWrappers wrappers
          keptOther = L.append keptWrappers adapters
          signatures = declarationsWithPromoted promotedMap ctx keptOther
          -- Record all worker targets referenced by original wrappers before
          -- promotion drop so exported WW/CPR boxedAdapters stay live and are
          -- emitted directly as public @_w_<slot>.
          wrapperTargets =
            L.foldlStrict
              ( \acc fn -> case fn of
                  LowFunction _ _ _ _ [LowBlock _ _ _ (LTail (LSymbol tgt) _)] -> S.insert compareString tgt acc
                  _ -> acc
              )
              S.empty
              wrappers
          used0 =
            if S.null wrapperTargets
              then IS.empty
              else
                M.foldlWithKeyStrict
                  (\acc n _ -> if S.member compareString (W.symbol n) wrapperTargets then IS.insert (nameId n) acc else acc)
                  IS.empty
                  fs
          emitEntry rawName types rets build supply =
            if M.null promotedMap
              then entryFunction rawName False types rets build supply
              else case M.lookup compareString rawName promotedMap of
                Just pubSym -> entryFunction pubSym True types rets build supply
                Nothing -> entryFunction rawName False types rets build supply
          body = Job Entry.bodySymbol [] (\_ -> do registerGlobals roots; lower ctx emptyScope Return term)
          emitAdapterJobs supply pendingAdapters = case pendingAdapters of
            [] -> case supply of
              Supply _ _ static _ _ refs ->
                let definitions = L.append (Entry.statics entry) (L.reverse static)
                    end = Right (Complete definitions exports (M.toList refs))
                    drainAdapters fns = case fns of
                      [] -> end
                      fn : restOther -> Right (Emit fn (drainAdapters restOther))
                    drainWrappers fns = case fns of
                      [] -> drainAdapters adapters
                      fn : restOther -> Right (Emit (retargetWrapper promotedMap fn) (drainWrappers restOther))
                 in drainWrappers keptWrappers
            (wid, Job jName jTypes jBuild) : more -> case supply of
              Supply _ _ _ _ (EntryTable _ _ _ _ _ used) _ ->
                if IS.member wid used
                  then case emitEntry jName jTypes [LGc] jBuild supply of
                    Left msg -> Left msg
                    Right (fn, after) ->
                      -- An adapter never calls another worker adapter, only its own primary
                      -- private entry and runtime helpers; drain any helper jobs if queued.
                      Right (Emit fn (drainAdapterHelpers after more))
                  else emitAdapterJobs supply more
          drainAdapterHelpers supply more = case supply of
            Supply serial jobs static pool seen refs -> case jobs of
              Job jName jTypes jBuild : pending ->
                case emitEntry jName jTypes [LGc] jBuild (Supply serial pending static pool seen refs) of
                  Left msg -> Left msg
                  Right (fn, after) -> Right (Emit fn (drainAdapterHelpers after more))
              [] -> emitAdapterJobs supply more
          next supply deferredAdapters rest =
            seq
              deferredAdapters
              ( case supply of
                  Supply serial jobs static pool seen refs -> case jobs of
                    job : pending -> generate (Supply serial pending static pool seen refs) deferredAdapters rest job
                    [] -> case rest of
                      item@(n, f) : more -> case IM.lookup (nameId n) entries of
                        Nothing -> generate supply deferredAdapters more (workerJob ctx item)
                        Just priv ->
                          let enterPrivate values = do
                                local <- checked (privateScope ctx f priv values)
                                lowerForReturn ctx local n (W.peReturn priv) (A.functionBody f)
                              logical = L.length (A.captures f) + L.length (A.parameters f)
                              sym = W.symbol n
                              adapterJob = Job sym (L.replicate logical LGc) (boxedAdapter ctx n f priv)
                              nextDeferred =
                                if W.peNeedsAdapter priv
                                  then (nameId n, adapterJob) : deferredAdapters
                                  else deferredAdapters
                           in do
                                (fn, after) <- emitEntry (W.peSymbol priv) (W.peArgTypes priv) (W.peRetTypes priv) enterPrivate supply
                                seq nextDeferred (Right (Emit fn (next after nextDeferred more)))
                      [] -> emitAdapterJobs supply (L.reverse deferredAdapters)
              )
          generate supply deferredAdapters rest (Job name types build) = do
            -- Only state jobs have a leading fuel word. Their result
            -- signature was derived from the same producer as the call.
            returns <- case types of
              LI64 : _ -> case M.lookup compareString name signatures of
                Just (R.Signature _ results) -> Right results
                Nothing -> Left ("missing state job declaration for " ++ name)
              _ -> Right [LGc]
            pair <- emitEntry name types returns build supply
            case pair of
              (fn, after) -> Right (Emit fn (next after deferredAdapters rest))
      let startSupply = initialWithPromoted (Case.buildCasePlans tags families) promotedMap used0
      return (NativeStream signatures (generate startSupply [] (M.toList fs) body))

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
