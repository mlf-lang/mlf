{-# LANGUAGE OverloadedStrings #-}

module DevNative where

import qualified Bootstrap.CguPlan as Plan
import qualified Bootstrap.Constraint as Constraint
import qualified Bootstrap.CrateArtifact as A
import qualified Bootstrap.CrateCodegen as Codegen
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.LLVM.Library as ABI
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG as N
import Bootstrap.NCG.Target (Target (..))
import Bootstrap.Native.Builder
import qualified Bootstrap.Native.Entry as Entry
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Lower as Lower
import Bootstrap.Native.Prepare
import Bootstrap.Native.Runtime (Signature (..))
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as S
import qualified Bootstrap.Types as B
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Syntax as X
import Control.Monad (foldM, forM, forM_)
import qualified Data.Map.Strict as Map
import DevPlan
import qualified MLF.Primitive as T

target = TargetDarwinArm64

-- Relink just this subset against numbered, typed free parameters. Neither
-- optimizations nor the backend see any of the other CGUs' implementations.
prepare :: Source -> Job -> IO PreparedNativeUnit
prepare src job = do
  let ident = Plan.idHex (uid job)
      ordered = closure src
      ds = concatMap A.crateLoweredData ordered
      keys = map fst (needs job)
      count = num keys
      ty k = schemes src Map.! k
      hint = Constraint.targetNameHint
      ins = [(k, (B.XName i (hint k), ty k)) | (i, k) <- zip [0 ..] keys]
      outs = [(k, hint k, ty k) | (k, _) <- provides job]
      initial = A.FragmentState count (M.fromList T.compareString ins) [] (if count == 0 then [] else ds) S.empty
  logical <- must (ABI.prepareLayout ident outs ds)
  state <- linkGroup src (members job) initial
  let bindings = A.fragmentBindings state
  productTerm <- must (ABI.exportProduct logical bindings)
  body <- foldM (\rest spine -> must (Separate.graft spine rest)) productTerm (A.fragmentBodies state)
  closed <-
    if null keys
      then must (Checked.check (B.XWithData ds body)) >>= must . ABI.closeCrateTypes logical
      else do
        let k = T.concatString "mlf_crate_factory_" ident
            name = B.XName (A.fragmentSerial state) k
            factory = foldr (\(_, (n, t)) -> B.XAbs n t) body ins
            signature = foldr (B.XArrow . ty) (ABI.exportProductType logical) keys
        physical <- must (ABI.prepareLayout ident [(k, k, signature)] ds)
        outer <- must (ABI.exportProduct physical (M.singleton k (name, signature)))
        checked <- must (Checked.check (B.XWithData ds (B.XLet name factory outer)))
        must (ABI.closeCrateTypes physical checked)
  let locals = [(k, X.nameId n) | (k, (n, _)) <- M.toList bindings]
  PreparedNativeUnit native entry <-
    must
      ( ABI.prepareClosedCrateLibraryWithDirectAndFacts
          (Codegen.closureStrictRows ordered)
          (Codegen.closureNewtypeRows ordered)
          (IM.fromList (zip [0 ..] keys))
          locals
          count
          0
          (null keys)
          IM.empty
          closed
      )
  case entry of
    LibraryEntry prefix ni _ live _ []
      | ni == count ->
          pure (PreparedNativeUnit native (LibraryEntry prefix ni (num outs) live (zip [0 ..] (paths (length outs))) []))
    _ -> fail "unexpected direct worker in M1"

boxed = Signature [] [LGc]

-- Only the boot protocol changes. Roots are registered before any getter
-- may allocate. Projection loads the lazy field and never forces its value.
adapters :: Key -> Key -> [Key] -> [Key] -> Maybe (Key, Key) -> IO [LowFunction]
adapters prefix start imports exports probeGetters = do
  let globalsName = T.concatString prefix "_globals"
      globals = LSymbol globalsName
      status = LSymbol (T.concatString prefix "_state")
      width = num imports
      offset i = Entry.slotOffset (width + i)
  -- A probe returns the projected IO root, not the whole export product.
  -- Its slot is already published when state 2 becomes observable.
  readyOffset <- case probeGetters of
    Nothing -> pure 0
    Just (_, root) -> case lookup root (zip exports [0 ..]) of
      Just i -> pure (offset i)
      Nothing -> fail "missing cached probe root"
  initialize <- must $ Entry.adapter start [] LGc $ \_ -> do
    fresh <- label
    done <- label
    invalid <- label
    current <- load LI32 status 0
    close (LSwitch LI32 current [(0, edge fresh), (2, edge done)] (edge invalid))
    begin invalid []
    close LTrap
    begin fresh []
    emit (LStore LI32 (LImm 1) status 0)
    Entry.callVoid runtimeAbi []
    Entry.register globalsName (offset (num exports))
    forM_ (zip [0 ..] imports) $ \(i, k) -> do
      v <- call LGc (LSymbol k) []
      emit (LStore LGc v globals (Entry.slotOffset i))
    productValue <- call LGc (LSymbol Entry.bodySymbol) []
    emit (LStore LGc productValue globals 0)
    mapM_ (Entry.publishExport globals productValue width) (zip [0 ..] (paths (length exports)))
    emit (LStore LI32 (LImm 2) status 0)
    case probeGetters of
      Nothing -> jump done []
      Just (unused, root) -> do
        -- Only the first publication exercises the lazy slot and GC.
        _ <- call LGc (LSymbol unused) []
        Entry.callVoid "mlf_gc_collect" []
        value <- call LGc (LSymbol root) []
        close (LRet [value])
    begin done []
    saved <- load LGc globals readyOffset
    close (LRet [saved])
  getters <- forM (zip [0 ..] exports) $ \(i, k) ->
    must $ Entry.adapter k [] LGc $ \_ -> do
      ready <- label
      invalid <- label
      current <- load LI32 status 0
      close (LSwitch LI32 current [(2, edge ready)] (edge invalid))
      begin invalid []
      close LTrap
      begin ready []
      value <- load LGc globals (offset i)
      close (LRet [value])
  pure (initialize : getters)

describe (LowFunction k _ args results _) = (k, Signature (map snd args) results)

prepend functions rest = foldr (\fn more -> B.Right (Lower.Emit fn more)) rest functions

writeStream entry stream =
  N.writeCgu (N.cguPlanFor target (N.UnitStream (B.Just entry) (const False) stream)) >>= must

emitJob src job = do
  unit@(PreparedNativeUnit _ plan) <- prepare src job
  prefix <- case plan of
    LibraryEntry p _ _ _ _ _ -> pure p
    _ -> fail "expected library plan"
  Lower.NativeStream old cursor <- must (Lower.streamNative unit)
  let imports = map snd (needs job)
      start = Plan.initSymbol (uid job)
      probeGetters = (,) <$> lookup unusedKey (provides job) <*> lookup resultKey (provides job)
      replaced = map (T.concatString prefix) ["_init", "_get"]
  require ((members job == [probe]) == maybe False (const True) probeGetters) "validation getters"
  fresh <- adapters prefix start imports (map snd (provides job)) probeGetters
  let additions = map describe fresh ++ [(n, boxed) | n <- imports]
      clean = foldr (M.delete T.compareString) old replaced
      table = M.union T.compareString (M.fromList T.compareString additions) clean
      -- Consume one function at a time. Only the two trailing legacy
      -- adapters are skipped. Check both names and reject extra exports.
      replace (B.Right (Lower.Emit fn@(LowFunction _ False _ _ _) more)) = B.Right (Lower.Emit fn (replace more))
      replace (B.Right (Lower.Emit (LowFunction a True _ _ _) (B.Right (Lower.Emit (LowFunction b True _ _ _) end@(B.Right (Lower.Complete _ [] _))))))
        | [a, b] == replaced = prepend fresh end
      replace (B.Left msg) = B.Left msg
      replace _ = B.Left "unexpected legacy adapter tail"
  writeStream start (Lower.NativeStream table (replace cursor))

-- Obtain the trace from the actual instructions, independently of the
-- runtime order against which CguAdmission and CguLink validate it.
glueFunctions :: [Key] -> IO [LowFunction]
glueFunctions trace = do
  mainFn <- must (Entry.mainFunction True)
  root <- must $ Entry.adapter "mlf_entry" [] LGc $ \_ -> do
    values <- mapM (\n -> call LGc (LSymbol n) []) trace
    close (LRet [last values])
  let LowFunction _ _ _ _ blocks = root
      actual = [name | LowBlock _ _ ops _ <- blocks, LCall _ (LSymbol name) [] <- ops]
  require (not (null trace) && actual == trace) "invalid glue trace"
  pure [root, mainFn]

emitGlueFunctions :: [Key] -> [LowFunction] -> IO N.CguEmitResult
emitGlueFunctions trace functions = do
  let decls = map describe functions ++ [(n, boxed) | n <- trace]
      stream =
        Lower.NativeStream
          (M.fromList T.compareString decls)
          (prepend functions (B.Right (Lower.Complete [] [] [])))
  writeStream "mlf_entry" stream

-- Exercise the emitted guards directly, without deliberately crashing a
-- process. Follow the actual entry switch and require the terminal block.
selectState
  s
  ( LowFunction
      _
      True
      []
      [LGc]
      (LowBlock _ [] [LLoad r LI32 (LSymbol status) 0] (LSwitch LI32 (LReg test) arms other) : rest)
    )
    | r == test && status == "check_state",
      LowEdge next [] <- maybe other id (lookup s arms),
      [b] <- [b | b@(LowBlock l _ _ _) <- rest, l == next] =
        pure b
selectState _ _ = fail "invalid state guard"

checkAdapters = do
  [initialize, get] <- adapters "check" "start" ["provider"] ["get"] Nothing
  [consumer, _, _] <- adapters "check" "start" ["provider"] ["unused", "root"] (Just ("unused", "root"))
  forM_ [(consumer, 1), (consumer, 3), (initialize, 1), (initialize, 3), (get, 0), (get, 1), (get, 3)] $ \(fn, s) -> do
    LowBlock _ [] [] LTrap <- selectState s fn
    pure ()
  forM_ [(consumer, Entry.slotOffset 2), (initialize, 0), (get, Entry.slotOffset 1)] $ \(fn, expected) -> do
    LowBlock _ [] [LLoad r LGc (LSymbol "check_globals") off] (LRet [LReg n]) <- selectState 2 fn
    require (n == r && off == expected) "ready path forced a slot or re-ran the initializer"
  LowBlock _ [] ops (LJump _) <- selectState 0 initialize
  let effects = [k | LCall _ (LSymbol k) _ <- ops]
  case (ops, reverse ops) of
    (LStore LI32 (LImm 1) (LSymbol "check_state") 0 : _, LStore LI32 (LImm 2) (LSymbol "check_state") 0 : _) ->
      require (effects == [runtimeAbi, "mlf_register_roots", "provider", Entry.bodySymbol, "mlf_field"]) "early publication or force"
    _ -> fail "missing busy/ready transition"
  LowBlock _ [] first (LRet [LReg returned]) <- selectState 0 consumer
  case reverse first of
    LCall [(r, LGc)] (LSymbol "root") []
      : LCall [] (LSymbol "mlf_gc_collect") []
      : LCall [(_, LGc)] (LSymbol "unused") []
      : LStore LI32 (LImm 2) (LSymbol "check_state") 0
      : prior ->
        require (returned == r && null [k | LCall _ (LSymbol k) _ <- prior, k `elem` ["unused", "mlf_gc_collect", "root"]]) "probe ran before publication"
    _ -> fail "missing first-publication probe"
