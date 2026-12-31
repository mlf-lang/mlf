-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Closure where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Build as ABI
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG.Object as Obj
import Bootstrap.Native.Builder
import qualified Bootstrap.Native.Case as Case
import qualified Bootstrap.Native.Entry as Entry
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import Bootstrap.Native.Prepare
import qualified Bootstrap.Native.Primitive as P
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Static as Static
import qualified Bootstrap.Native.Workers as W
import qualified Bootstrap.Primitive as Prim
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

data Context
  = Context
      (Map XName A.WorkerFunction)
      IntSet
      (IntMap String)
      (Map String (Int, Int))
      NativeBindings
      NativeEntry
      WW.CodegenFacts
      UnitInfo

data UnitInfo
  = UnitInfo
      (IntMap Int)
      (IR.CoreExpr -> A.LetDemands)
      (Map Int (Int, Int, ABI.CaseDispatch))
      (IntMap W.PrivateEntry)
      (IntMap (Int, Core.DirectIOMode))
      (Map String [Bool])
      (IntMap IR.RuntimeRep)

rootName :: String
rootName = "mlf.unit.values"

data FieldBinding
  = FieldBoxed LowValue Bool
  | FieldDouble LowValue

data LocalBinding
  = Bound LowValue Bool
  | Projection LowValue Int Bool
  | UnboxedDouble LowValue
  | UnboxedInt LowValue
  | UnpackedProd String !Int (IntMap FieldBinding)

knownBinding :: LocalBinding -> Bool
knownBinding place = case place of
  Bound _ known -> known
  Projection _ _ known -> known
  UnboxedDouble _ -> True
  UnboxedInt _ -> True
  UnpackedProd _ _ _ -> True

data Target = Target Int Int [Int] [LowType]

data Scope = Scope (IntMap LocalBinding) (IntMap Target)

-- Jobs describe suspended *source* bodies. A job only constructs its
-- function when selected by the consumer. Its SSA registers and physical
-- code are released before the next body is started.
data Job = Job String [LowType] ([LowValue] -> Build Supply ())

-- Each job is scheduled at most once. The tables hold curry starts,
-- shared terminals and IO workers, state workers, callback bodies,
-- direct-promoted export symbol aliases, and referenced worker ids.
data EntryTable
  = EntryTable
      (IntMap String)
      (Set String)
      IntSet
      (Map [Int] String)
      (Map String String)
      IntSet

-- Text, constructor symbols and closed-family case plans live for the unit.
-- The register table only describes this job's SSA definitions and must be
-- cleared at each entry. Keep Supply's six-argument constructor unchanged.
data Constants = Constants (Map String String) (Map String String) (IntMap String) Case.CasePlans

data Supply = Supply Int [Job] [Obj.Static] Constants EntryTable (Map String Int)

initialWithPromoted :: Case.CasePlans -> Map String String -> IntSet -> Supply
initialWithPromoted plans promoted used =
  Supply 0 [] [] (Constants M.empty M.empty IM.empty plans) (EntryTable IM.empty S.empty IS.empty M.empty promoted used) M.empty

initialWithPlans :: Case.CasePlans -> Supply
initialWithPlans plans = initialWithPromoted plans M.empty IS.empty

initial :: Supply
initial = initialWithPlans Case.emptyPlans

resolveWorkerSymbol :: Map String String -> String -> String
resolveWorkerSymbol promoted sym =
  if M.null promoted then sym else M.findWithDefault compareString sym sym promoted

useWorkerSymbol :: XName -> Build Supply String
useWorkerSymbol name = do
  supply <- state
  case supply of
    Supply serial jobs defs pool (EntryTable entries terminals states shared promoted used) refs -> do
      let key = nameId name
          used' = IS.insert key used
          target = resolveWorkerSymbol promoted (W.symbol name)
          table = EntryTable entries terminals states shared promoted used'
      seq used' (set (Supply serial jobs defs pool table refs))
      result target

casePlans :: Build Supply Case.CasePlans
casePlans = do
  supply <- state
  case supply of
    Supply _ _ _ (Constants _ _ _ plans) _ _ -> result plans

-- Every function receives a fresh SSA namespace, including private
-- result workers. Only the unit-wide entries survive this transition.
entryFunction :: String -> Bool -> [LowType] -> [LowType] -> ([LowValue] -> Build Supply ()) -> Supply -> Either String (LowFunction, Supply)
entryFunction name public args returns build supply =
  function name public args returns build (startFunction supply)

startFunction :: Supply -> Supply
startFunction (Supply serial jobs defs (Constants texts ctors _ plans) curries refs) =
  Supply serial jobs defs (Constants texts ctors IM.empty plans) curries refs

emptyScope :: Scope
emptyScope = Scope IM.empty IM.empty

nameId :: XName -> Int
nameId = IR.xNameId

addLocal :: Scope -> XName -> LowValue -> Bool -> Scope
addLocal scope name v ready = addBinding scope name (Bound v ready)

addBinding :: Scope -> XName -> LocalBinding -> Scope
addBinding (Scope values targets) name value =
  let values' = IM.insert (nameId name) value values
   in seq values' (Scope values' targets)

setTarget :: Scope -> XName -> Target -> Scope
setTarget (Scope values targets) name target =
  let targets' = IM.insert (nameId name) target targets
   in seq targets' (Scope values targets')

localScope :: [XName] -> [LowValue] -> [Int] -> Scope
localScope names values order =
  let strict = IS.fromList order
      bindOne env (i, (n, v)) =
        let next = addLocal env n v (IS.member i strict)
         in seq next next
   in L.foldlStrict bindOne emptyScope (L.zip (L.range 0 (L.length names - 1)) (L.zip names values))

worker :: Context -> XName -> Maybe A.WorkerFunction
worker (Context fs _ _ _ _ _ _ _) name = M.lookup IR.compareXName name fs

constructor :: Context -> String -> Build Supply (Int, Int)
constructor (Context _ _ _ tags _ _ _ _) name =
  case M.lookup compareString name tags of
    Just pair -> result pair
    Nothing -> failure ("unknown constructor " ++ name)

captureNames :: Context -> IR.CoreExpr -> [XName]
captureNames (Context fs excluded _ _ _ _ _ _) term =
  S.toList (A.neededExcluding excluded fs term)

freshName :: String -> Build Supply String
freshName prefix = do
  supply <- state
  case supply of
    Supply serial jobs defs pool curries refs -> do
      let next = serial + 1
      seq next (set (Supply next jobs defs pool curries refs))
      result (prefix ++ showInt serial)

enqueue :: Job -> Build Supply ()
enqueue job = do
  supply <- state
  case supply of
    Supply serial jobs defs pool curries refs ->
      set (Supply serial (job : jobs) defs pool curries refs)

recordDirect :: ABI.DirectWorker -> Build Supply ()
recordDirect dw = do
  supply <- state
  let symbol = ABI.directWorkerSymbol dw
      arity = ABI.directWorkerArity dw
  case supply of
    Supply serial jobs defs pool curries refs ->
      case M.lookup compareString symbol refs of
        Just n -> if n == arity then result () else failure ("inconsistent direct reference " ++ symbol)
        Nothing ->
          let after = M.insert compareString symbol arity refs
           in seq after (set (Supply serial jobs defs pool curries after))

staticData :: [Obj.Static] -> Build Supply ()
staticData items = do
  supply <- state
  case supply of
    Supply serial jobs defs pool curries refs ->
      set (Supply serial jobs (L.foldlStrict (\ds item -> item : ds) defs items) pool curries refs)

handle :: String -> Build Supply LowValue
handle name = do
  r <- reserve 2
  L.mapM_ emit (Static.staticHandle r name)
  supply <- state
  case supply of
    Supply serial jobs defs (Constants texts ctors regs plans) curries refs -> do
      let known = IM.insert r name regs
      seq known (set (Supply serial jobs defs (Constants texts ctors known plans) curries refs))
  result (LReg r)

stringValue :: String -> Build Supply LowValue
stringValue text = do
  supply <- state
  case supply of
    Supply serial jobs defs (Constants pool ctors regs plans) curries refs ->
      case M.lookup compareString text pool of
        Just name -> handle name
        Nothing -> do
          let name = "mlf.text." ++ showInt serial
              after = M.insert compareString text name pool
              next = serial + 1
          seq after (seq next (set (Supply next jobs defs (Constants after ctors regs plans) curries refs)))
          staticData (Static.staticString name text)
          handle name

-- Runtime primitive application reads its input and allocates a new
-- environment for each partial application. A function with no saved
-- arguments can therefore be a constant field of a static dictionary.
-- Keep actions, state and nullary operations on the runtime path.
primitiveFunction :: Primitive -> Build Supply LowValue
primitiveFunction p =
  if Prim.primitiveArity p > 0 && Prim.primitiveStrict p && L.not (Prim.eqPrimitive p PRunST)
    then do
      let code = showInt (Prim.primitiveCode p)
          key = packStringFields ["primitive", code]
      supply <- state
      case supply of
        Supply serial jobs defs (Constants texts ctors regs plans) curries refs ->
          case M.lookup compareString key ctors of
            Just name -> handle name
            Nothing -> do
              let name = "mlf.primitive.const." ++ code
                  after = M.insert compareString key name ctors
              def <- checked (Static.staticPrimitive name p)
              seq after (set (Supply serial jobs (def : defs) (Constants texts after regs plans) curries refs))
              handle name
    else define (\r -> P.primitiveValue r p)

-- A symbol address is admissible only when emitted by 'handle'. Neither
-- loads of mutable root slots nor arbitrary raw symbol addresses qualify.
data ConstantField = Immediate Int | StaticValue String

constantFields :: [LowValue] -> Build Supply (Maybe [ConstantField])
constantFields fields = do
  supply <- state
  case supply of
    Supply _ _ _ (Constants _ _ regs _) _ _ ->
      let field value = case value of
            LImm n ->
              if andInt n 1 == 1 || andInt n 7 == 4 || n == 2 || n == 6 then Just (Immediate n) else Nothing
            LReg r -> case IM.lookup r regs of
              Just name -> Just (StaticValue name)
              Nothing -> Nothing
            _ -> Nothing
       in result (L.mapM field fields)

constantConstructor :: Int -> [ConstantField] -> Build Supply String
constantConstructor tag fields = do
  supply <- state
  case supply of
    Supply serial jobs defs (Constants texts ctors regs plans) curries refs ->
      let keyPart field = case field of
            Immediate n -> showInt n
            StaticValue name -> "@" ++ name
          datum field = case field of
            Immediate n -> Obj.Word64 n
            StaticValue name -> Obj.Pointer name 8
          key = packStringFields (showInt tag : L.map keyPart fields)
       in case M.lookup compareString key ctors of
            Just name -> result name
            Nothing -> do
              let name = "mlf.ctor.const." ++ showInt serial
                  after = M.insert compareString key name ctors
                  next = serial + 1
              def <- checked (Static.staticConstructor name tag (L.map datum fields))
              seq after (seq next (set (Supply next jobs (def : defs) (Constants texts after regs plans) curries refs)))
              result name

-- Match the bounded static textToChars representation of the LLVM path.
-- Intern each cons after its tail so later literals can share suffixes.
constantChars :: String -> Int -> Build Supply LowValue
constantChars text count =
  let build end rest =
        if end == 0
          then case rest of
            Immediate n -> result (LImm n)
            StaticValue name -> handle name
          else do
            let i = end - 1
                scalar = stringCodeAt text i
            _ <- checked (ABI.utf8 scalar)
            cell <- constantConstructor 3 [Immediate (2 * scalar + 1), rest]
            build i (StaticValue cell)
   in build count (Immediate 20)

intValue :: Int -> Build Supply LowValue
intValue n =
  if n >= (0 - 4611686018427387904) && n < 4611686018427387904
    then result (LImm (n * 2 + 1))
    else do
      name <- freshName "mlf.int."
      staticData [Static.staticInt name n]
      handle name

doubleValue :: Double -> Build Supply LowValue
doubleValue value = do
  name <- freshName "mlf.double."
  staticData [Static.staticDouble name value]
  handle name

runtime :: String -> [LowValue] -> Build Supply LowValue
runtime name args = define (\r -> R.runtimeCall r name args)

helper :: String -> [LowValue] -> Build Supply LowValue
helper name args = define (\r -> H.helperCall r name args)

force :: LowValue -> Build Supply LowValue
force v = helper "mlf.force" [v]

forceBound :: LocalBinding -> Build Supply LowValue
forceBound place = do
  value <- operand place
  if knownBinding place then result value else force value

boxDouble :: LowValue -> Build Supply LowValue
boxDouble d = call LGc (LSymbol "mlf_double") [(LF64, d)]

unboxDouble :: LowValue -> Build Supply LowValue
unboxDouble v = load LF64 v 0

boxIntWord :: LowValue -> Build Supply LowValue
boxIntWord w = helper "mlf.box.int64" [w]

unboxIntWord :: LowValue -> Build Supply LowValue
unboxIntWord v = helper "mlf.unbox.int64" [v]

-- The pattern has already selected the constructor. Its fields cannot
-- change, and retaining the tagged base keeps them live across calls.
-- A name never used in this arm never needs a physical register.
-- Any unboxed scalar is re-boxed before entering a heap slot, closure,
-- thunk, root table, ST/IO, or boxed API.
operand :: LocalBinding -> Build Supply LowValue
operand place = case place of
  Bound v _ -> result v
  Projection base offset _ -> load LGc base offset
  UnboxedDouble d -> boxDouble d
  UnboxedInt w -> boxIntWord w
  UnpackedProd ctor _ _ -> failure ("unexpected escaping unpacked product " ++ ctor)

boxed :: LowValue -> (LowType, LowValue)
boxed v = (LGc, v)

-- Ordinary environments begin with an eight byte count. Compact
-- environments pass a pseudo-environment with exactly the same offsets.
readEnv :: Bool -> Int -> LowValue -> Build Supply [LowValue]
readEnv direct width env =
  if direct && width == 1
    then do
      v <- cast LPtr LGc env
      result [v]
    else L.mapM (\i -> load LGc env (8 + 8 * i)) (L.range 0 (width - 1))

newEnv :: Int -> Build Supply LowValue
newEnv width =
  if width == 0
    then result (LImm 0)
    else runtime "mlf_env_new" [LImm width]

fillEnv :: LowValue -> [LowValue] -> Build Supply ()
fillEnv env values =
  let fill i vs = case vs of
        [] -> result ()
        v : rest -> do
          emit (R.runtimeCall 0 "mlf_env_set" [env, LImm i, v])
          fill (i + 1) rest
   in fill 0 values

-- All captures are live before allocating the compact object. The
-- allocator registers a fresh old object if it exceeds the nursery
-- threshold. Fill its slots without a call or safepoint in between.
wideClosure :: Bool -> String -> Int -> [LowValue] -> Build Supply LowValue
wideClosure thunk code width values = do
  let allocate = if thunk then "mlf.allocate.thunk" else "mlf.allocate.closure"
  obj <- helper allocate [LSymbol code, LImm width]
  L.mapM_ (\(i, v) -> emit (LStore LGc v obj (H.captureOffset thunk i))) (L.zip (L.range 1 width) values)
  result obj

-- A single ordinary closure capture can travel directly in the env
-- argument. Thunks may be updated in place, so they have distinct storage.
closure :: Bool -> String -> [LowValue] -> Build Supply LowValue
closure thunk code values =
  let width = L.length values
      finish env = helper (if thunk then "mlf.thunk.inline" else "mlf.closure.inline") [LSymbol code, env]
   in case values of
        [] ->
          if thunk
            then finish (LImm 0)
            else do
              name <- freshName "mlf.closed."
              staticData [Static.staticClosure name code]
              handle name
        [v] ->
          if thunk
            then helper (H.captureName True 1) [LSymbol code, v]
            else do
              env <- cast LGc LPtr v
              finish env
        _ ->
          if width <= 7
            then helper (H.captureName thunk width) (LSymbol code : values)
            else
              if width <= 65535
                then wideClosure thunk code width values
                else do
                  env <- newEnv width
                  fillEnv env values
                  finish env

-- Evaluate only the proved prefix, in its source order. This routine is
-- shared by worker closures, direct calls and local join transfers.
-- Thread Buffer explicitly inside one Build so both strict and lazy phases
-- compile to direct self-tail jumps (O(n log n) time, O(1) native stack).
schedule :: [Int] -> [Build Supply LowValue] -> [Build Supply LowValue] -> Build Supply [LowValue]
schedule order strict lazy =
  Build
    ( \buf0 ->
        let indexActions i acc remaining =
              seq
                i
                ( seq
                    acc
                    ( case remaining of
                        [] -> acc
                        action : more ->
                          let next = IM.insert i action acc
                              i1 = i + 1
                           in seq next (seq i1 (indexActions i1 next more))
                    )
                )
            runStrict strictMap prepared buf remaining =
              seq
                prepared
                ( seq
                    buf
                    ( case remaining of
                        [] -> Right (prepared, buf)
                        i : more -> case IM.lookup i strictMap of
                          Nothing -> Left ("invalid demand index " ++ showInt i)
                          Just action -> case run action buf of
                            Left err -> Left err
                            Right (v, buf1) ->
                              let next = IM.insert i v prepared
                               in seq next (seq buf1 (runStrict strictMap next buf1 more))
                    )
                )
            runLazy prepared i revAcc buf remaining =
              seq
                i
                ( seq
                    revAcc
                    ( seq
                        buf
                        ( case remaining of
                            [] -> Right (L.reverse revAcc, buf)
                            action : more -> case IM.lookup i prepared of
                              Just x ->
                                let nextAcc = x : revAcc
                                    i1 = i + 1
                                 in seq nextAcc (seq i1 (runLazy prepared i1 nextAcc buf more))
                              Nothing -> case run action buf of
                                Left err -> Left err
                                Right (v, buf1) ->
                                  let nextAcc = v : revAcc
                                      i1 = i + 1
                                   in seq nextAcc (seq i1 (seq buf1 (runLazy prepared i1 nextAcc buf1 more)))
                        )
                    )
                )
         in case order of
              [] -> runLazy IM.empty 0 [] buf0 lazy
              _ ->
                let strictMap = indexActions 0 IM.empty strict
                 in case runStrict strictMap IM.empty buf0 order of
                      Left err -> Left err
                      Right (prepared, buf1) -> runLazy prepared 0 [] buf1 lazy
    )

-- A saturated final callback receives the arguments accumulated in the
-- environment followed by its last argument. The worker always sees
-- captures before parameters, even when their demands interleave.
enterWorker :: LowValue -> [Int] -> [LowValue] -> Build Supply ()
enterWorker target order raw = do
  actual <- schedule order (L.map force raw) (L.map result raw)
  close (LTail target (L.map boxed actual))

directTerminal :: String -> String -> Int -> [Int] -> Job
directTerminal code target width order =
  let enter args = case args of
        [env, arg] -> do
          saved <- readEnv True width env
          enterWorker (LSymbol target) order (L.snoc saved arg)
        _ -> failure "invalid worker callback"
   in Job code [LPtr, LGc] enter

-- Small closures carry a private descriptor in slot zero. All workers
-- with the same final width and ordered demands share an entry point.
-- This also covers captured workers with different source arities.
sharedTerminal :: String -> Int -> [Int] -> Job
sharedTerminal code total order =
  let enter args = case args of
        [env, arg] -> do
          desc <- load LPtr env 8
          target <- load LPtr desc 0
          saved <- L.mapM (\i -> load LGc env ((i + 2) * 8)) (L.range 0 (total - 2))
          enterWorker target order (L.snoc saved arg)
        _ -> failure "invalid shared worker callback"
   in Job code [LPtr, LGc] enter

-- A closed worker has only the descriptor in its environment, so
-- apply2/3/4 can bypass the intermediate closures without changing any
-- captured representation. One entry and arity descriptor per signature.
multiTerminal :: String -> Int -> [Int] -> Job
multiTerminal code arity order =
  let enter args = case args of
        desc : values -> do
          target <- load LPtr desc 0
          enterWorker target order values
        _ -> failure "missing closed worker descriptor"
   in Job code (LPtr : L.replicate arity LGc) enter

-- The compact callback reads its size from the inline closure header,
-- so an initial environment wider than the fixed capture helpers must
-- also be inline. No allocation intervenes between its initial stores.
compactStart :: String -> String -> [LowValue] -> Build Supply LowValue
compactStart code desc captures = do
  layout <- cast LPtr LGc (LSymbol desc)
  let values = layout : captures
      width = L.length values
  if width <= 7
    then helper (H.captureName False width) (LSymbol code : values)
    else wideClosure False code width values

compactEntry :: Int -> Int -> String
compactEntry width total =
  if width == 0
    then
      if total == 2
        then "mlf.curry.step0.2"
        else if total <= 7 then "mlf.curry.step0.compact" else "mlf.curry.step0.env"
    else if total <= 7 then H.compactName (width + 1) else "mlf.curry.env.step"

shareEntry :: String -> Job -> [Obj.Static] -> Build Supply ()
shareEntry key job dataRows = do
  supply <- state
  case supply of
    Supply serial jobs defs pool (EntryTable entries terminals states shared promoted used) refs ->
      if S.member compareString key terminals
        then result ()
        else do
          let table = EntryTable entries (S.insert compareString key terminals) states shared promoted used
          set (Supply serial (job : jobs) defs pool table refs)
          staticData dataRows

-- The saturated and unary entries share a single lambda body. The unary
-- path stores the curry descriptor and any arguments until the final call.
-- In a closed lambda the descriptor itself doubles as the environment.
lambdaClosure :: String -> Int -> [LowValue] -> Build Supply LowValue
lambdaClosure target arity captures = do
  let total = L.length captures + arity
      layout = target ++ ".layout"
      terminal = "mlf.lambda.finish." ++ showInt total
      multi = "mlf.lambda.multi." ++ showInt arity
      desc = multi ++ ".desc"
  shareEntry terminal (sharedTerminal terminal total []) []
  staticData [Static.staticCurryDesc layout target terminal total]
  case captures of
    [] -> do
      let name = target ++ ".closed"
      shareEntry multi (multiTerminal multi arity []) [Static.staticMultiDesc desc arity multi]
      staticData [Static.staticMultiClosure name (compactEntry 0 arity) (Obj.Pointer layout 0) desc]
      handle name
    [value] -> do
      -- A lone captured value is passed directly in the environment
      -- register, so the fast entry has exactly the body's calling convention.
      let code = target ++ ".start"
          signature = target ++ ".desc"
          next = if arity == 2 then terminal else H.compactName 3
          start args = case args of
            [env, arg] -> do
              saved <- cast LPtr LGc env
              fn <- compactStart next layout [saved, arg]
              close (LRet [fn])
            _ -> failure "invalid unary lambda entry"
      enqueue (Job code [LPtr, LGc] start)
      staticData [Static.staticMultiDesc signature arity target]
      env <- cast LGc LPtr value
      helper "mlf.closure.multi.inline" [LSymbol code, env, LSymbol signature]
    _ -> failure "invalid multi-argument lambda environment"

-- Larger environments use the standalone chain. Its first entry knows
-- the capture count. The common middle step recovers the current width
-- from the environment, and the last step invokes the worker directly.
startChain :: String -> String -> Int -> Job
startChain code layout width =
  let enter args = case args of
        [env, arg] -> do
          let encoded = if width == 1 then 0 - 1 else width
          close (LTail (LSymbol "mlf.closure.chain") [(LPtr, env), (LGc, arg), (LI64, LImm encoded), (LPtr, LSymbol layout)])
        _ -> failure "invalid wide worker callback"
   in Job code [LPtr, LGc] enter

-- A compact closure includes its descriptor. At most 62 slots plus
-- the two header words fit the smallest 512-byte nursery limit.
compactWorker :: Int -> Int -> Bool
compactWorker arity total = arity > 1 && total <= 62

-- Register code and data without constructing the initial function value.
-- A known prefix can start later in exactly the same curry sequence.
workerEntry :: XName -> A.WorkerFunction -> Build Supply String
workerEntry name f = do
  let key = nameId name
      base = W.symbol name
      closed = base ++ ".closed"
      desc = base ++ ".layout"
      width = L.length (A.captures f)
      arity = L.length (A.parameters f)
      total = width + arity
      compact = compactWorker arity total
  supply <- state
  case supply of
    Supply serial jobs defs pool (EntryTable entries terminals states shared promoted used) refs -> case IM.lookup key entries of
      Just entry -> result entry
      Nothing -> do
        let target = resolveWorkerSymbol promoted base
            used' = IS.insert key used
            order = W.order f
            attach entry env statics =
              if width == 0 then Static.staticClosureWithEnv closed entry env : statics else statics
            publish entry statics pending known = do
              let table = EntryTable (IM.insert key entry entries) known states shared promoted used'
              seq used' (set (Supply serial (L.append pending jobs) defs pool table refs))
              staticData statics
              result entry
            finish = base ++ ".finish"
        if compact
          then do
            let terminal = "mlf.curry.finish." ++ showInt total ++ "." ++ L.intercalate "_" (L.map showInt order)
                layout = Static.staticCurryDesc desc target terminal total
                pending = if S.member compareString terminal terminals then [] else [sharedTerminal terminal total order]
                known = S.insert compareString terminal terminals
                entry = compactEntry width total
                env = Obj.Pointer desc 0
            if width == 0 && arity <= 4
              then do
                let multi = terminal ++ ".multi"
                    signature = multi ++ ".desc"
                    first = L.not (S.member compareString multi known)
                    callbacks = if first then multiTerminal multi arity order : pending else pending
                    statics = if first then [Static.staticMultiDesc signature arity multi, layout] else [layout]
                    object = Static.staticMultiClosure closed entry env signature
                publish entry (object : statics) callbacks (S.insert compareString multi known)
              else publish entry (attach entry env [layout]) pending known
          else
            if arity == 1
              then publish finish (attach finish (Obj.Word64 0) []) [directTerminal finish target width order] terminals
              else do
                let start = base ++ ".start"
                    layout = Static.staticChainDesc desc finish (total - 1)
                publish start (attach start (Obj.Word64 0) [layout]) [startChain start desc width, directTerminal finish target (total - 1) order] terminals

workerValue :: Context -> Scope -> XName -> A.WorkerFunction -> Build Supply LowValue
workerValue ctx scope name f = do
  let target = W.symbol name
      closed = target ++ ".closed"
      desc = target ++ ".layout"
      width = L.length (A.captures f)
      arity = L.length (A.parameters f)
      compact = compactWorker arity (width + arity)
  code <- workerEntry name f
  if width == 0
    then handle closed
    else do
      captured <- L.mapM (argument ctx scope) (A.captures f)
      if compact then compactStart code desc captured else closure False code captured

binding :: Context -> Scope -> XName -> Build Supply LocalBinding
binding ctx@(Context _ _ strings _ (NativeBindings imports _ _ _) entry _ (UnitInfo roots _ _ _ _ _ _)) scope@(Scope locals _) name@(XName i text) =
  case IM.lookup i locals of
    Just b -> result b
    Nothing -> case worker ctx name of
      Just f -> do
        v <- workerValue ctx scope name f
        result (Bound v True)
      Nothing -> case IM.lookup i strings of
        Just literal -> do
          v <- stringValue literal
          result (Bound v True)
        Nothing -> case IM.lookup i imports of
          Just slot -> do
            place <- checked (Entry.importSlot entry slot)
            v <- load LGc (LSymbol (L.fst place)) (L.snd place)
            result (Bound v False)
          Nothing -> case IM.lookup i roots of
            Just index -> do
              v <- load LGc (LSymbol rootName) (8 * index)
              result (Bound v False)
            Nothing -> failure ("unbound runtime name " ++ text ++ " #" ++ showInt i)

argument :: Context -> Scope -> XName -> Build Supply LowValue
argument ctx scope name = do
  b <- binding ctx scope name
  operand b

lookupForced :: Context -> Scope -> XName -> Build Supply LowValue
lookupForced ctx scope name = do
  b <- binding ctx scope name
  forceBound b
