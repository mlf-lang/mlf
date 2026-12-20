{-# LANGUAGE OverloadedStrings #-}
module NativePrepare (run, main) where

import Control.Monad (unless, forM_)
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Build as B
import qualified Bootstrap.LLVM.Codegen as C
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.Library as Lib
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Native.Lower as Lower
import qualified Bootstrap.Native.Builder as Build
import qualified Bootstrap.Native.Case as Case
import qualified Bootstrap.Native.Closure as Closure
import qualified Bootstrap.Map as M
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as Std
import qualified Bootstrap.Native.Prepare as N
import Bootstrap.Native.LowIR
import Bootstrap.Native.Runtime (Signature(..), runtimeSignature)
import Bootstrap.Native.Verify (verifyLow)
import qualified Bootstrap.Native.Workers as W
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Checked as Checked
import qualified MLF.Host.Base as H

checked :: T.Either H.String a -> IO a
checked (T.Right result) = pure result
checked (T.Left err) = fail (H.unpack err)

expectError :: T.Either H.String a -> IO String
expectError (T.Left err) = pure (H.unpack err)
expectError (T.Right _) = fail "a rejected input was accepted"

text :: [H.String] -> String
text = concatMap H.unpack

contract (chunks, workers, uses) =
  (text chunks,
   [(C.directExportSlot w, C.directExportArity w, C.directExportStrictOrder w) | w <- workers],
   map H.unpack (S.toList uses))

assert :: String -> Bool -> IO ()
assert label value = unless value (fail label)

main :: IO ()
main = run

caseSwitches :: IO ()
caseSwitches = do
  let runCase plan tags width hasDefault expectedMask expectedKeys = do
        let layouts = M.fromList Std.compareInt [(tag,(42,width,plan)) | tag <- tags]
            arms = zip tags [10..]
            block i = Build.begin i [] >> Build.close (LRet [])
            body [value] = do
              used <- Case.dispatch layouts value hasDefault 9 arms
              if used then block 9 else pure ()
              mapM_ (block . snd) arms
            body _ = Build.failure "expected one argument"
        (fn@(LowFunction _ _ _ _ blocks),()) <- checked (Build.function "cases" False [LGc] [] body ())
        checked (verifyLow runtimeSignature fn)
        let masks = [() | LowBlock _ _ ops _ <- blocks, LBin _ LI64 LAnd _ (LImm 4095) <- ops]
            switches = [map fst rows | LowBlock _ _ _ (LSwitch _ _ rows _) <- blocks]
        assert "case masks only complete injective families" ((not . null) masks == expectedMask)
        assert "case switches preserve explicit defaults and tag order" (switches == [expectedKeys])
      tags = [4097,8194,12291]
  runCase B.HeapCases tags 3 False True [2,3]
  runCase B.ImmediateCases tags 3 False True [20,28]
  runCase (B.NullaryAndHeap 99) (99:tags) 4 False True [2,3]
  runCase B.HeapCases tags 4 True False tags
  runCase B.HeapCases tags 3 True False tags
  -- The implicit destination participates in the injectivity check.
  runCase B.HeapCases [4097,8193,12291] 3 False False [8193,12291]
  runCase B.HeapCases [4097,8194,12290] 3 False False [8194,12290]
  runCase B.ImmediateCases [4097,4609,12291] 3 False False [36876,98332]

run :: IO ()
run = do
  caseSwitches
  callbackKeys
  let int = T.XCon "Int" []
      unit = T.XCon "()" []
      ioUnit = T.XCon "IO" [unit]
      fn = T.XArrow int int
      ret = T.XApp (T.XPrimitive T.PIOReturn [unit]) (T.XConstructor "()" [])
      use value = T.XApp (T.XApp (T.XPrimitive T.PSeq [int, ioUnit]) value) ret
      x = T.XName 1 "x"
      f = T.XName 2 "f"
      g = T.XName 3 "g"
      add left right = T.XApp (T.XApp (T.XPrimitive T.PAddInt []) left) right
      inc = T.XAbs x int (add (T.XVarTerm x) (T.XIntTerm 1))
      call a = T.XApp (T.XVarTerm a)
      sha ch = H.literal (replicate 64 ch)
      prefix ch = "mlf_crate_" ++ replicate 64 ch
      symbol = H.literal ("@" ++ prefix 'a' ++ "_w_0")
      direct = B.DirectWorker symbol 1 [0]
  pureChecked <- checked (Checked.check (add (T.XIntTerm 2) (T.XIntTerm 3)))
  ioChecked <- checked (Checked.check (use (T.XApp inc (T.XIntTerm 5))))
  purePrepared <- checked (LLVM.prepareChecked False pureChecked)
  ioPrepared <- checked (LLVM.prepareChecked True ioChecked)
  fused <- checked (LLVM.emitPreparedChunks purePrepared)
  fusedIO <- checked (LLVM.emitPreparedChunks ioPrepared)
  badFused <- expectError (LLVM.prepareChecked True pureChecked)

  layout <- checked (Lib.prepareLayout (sha 'a') [("A.f", "f", fn)] [])
  output <- checked (Lib.exportProduct layout (M.singleton "A.f" (f, fn)))
  provider <- checked (Checked.check (T.XLet f inc output))
  closed <- checked (Lib.closeCrateTypes layout provider)
  let hidden = T.XArrow (T.XCon "ZMissing" []) (T.XCon "IO" [T.XCon "AMissing" []])
  undeclared <- checked (Lib.prepareLayout (sha 'd') [("D.f", "f", hidden)] [])
  firstMissing <- expectError (Lib.closeCrateTypes undeclared provider)
  assert "all nominal references are checked in name order"
    (firstMissing == "native crate uses an undeclared nominal type: AMissing")
  let emitLib = Lib.emitClosedCrateLibraryWithDirectAndFacts [] [] IM.empty [] 0 1 False IM.empty
  plain <- checked (emitLib closed)
  invalid <- checked (Lib.closeCrateTypes layout pureChecked)
  badLib <- expectError (emitLib invalid)

  let factoryTy = T.XArrow fn (Lib.exportProductType layout)
      forward = T.XAbs x int (call g (T.XVarTerm x))
      factoryBody = T.XAbs g fn (T.XLet f forward output)
  factoryLayout <- checked (Lib.prepareLayout (sha 'b') [("B.factory", "factory", factoryTy)] [])
  factoryProduct <- checked (Lib.exportProduct factoryLayout (M.singleton "B.factory" (x, factoryTy)))
  factory <- checked (Checked.check (T.XLet x factoryBody factoryProduct))
  closedFactory <- checked (Lib.closeCrateTypes factoryLayout factory)
  let importKeys = IM.singleton 0 "A.f"
      directSlots = IM.singleton 0 direct
  factoryLib <- checked (Lib.emitClosedCrateLibraryWithDirectAndFacts [] [] importKeys [] 1 1 False directSlots closedFactory)

  consumer <- checked (Checked.check (T.XAbs f fn (use (call f (T.XIntTerm 11)))))
  let worker = IM.singleton 2 direct
      selected = [(layout, "A.f", 0)]
      emitRoot = Lib.emitCrateExecutableWithDirectWorkersAndFacts [] [] [] worker
  plainRoot <- checked (emitRoot selected [] M.empty consumer)
  badRoot <- expectError (emitRoot (selected ++ selected) [] M.empty consumer)

  second <- checked (Lib.prepareLayout (sha 'c') [("C.g", "g", fn)] [])
  mixed <- checked (Checked.check (T.XAbs f fn (T.XAbs g fn (use (call g (call f (T.XIntTerm 3)))))))
  let mixedImports = selected ++ [(second, "C.g", 1)]
      stubs = [(symbol, 1)]
      fallbacks = M.singleton (H.literal (prefix 'c')) [(0, 0)]
  mixedRoot <- checked (Lib.emitCrateExecutableWithDirectWorkersAndFacts [] [] [] IM.empty mixedImports stubs fallbacks mixed)

  -- Exercise all three preparations without going through an emitter.
  let fusedValue = LLVM.preparedNativeUnit purePrepared
      fusedAction = LLVM.preparedNativeUnit ioPrepared
      prepareLib = Lib.prepareClosedCrateLibraryWithDirectAndFacts [] [] IM.empty [] 0 1 False IM.empty
      prepareRoot = Lib.prepareCrateExecutableWithDirectWorkersAndFacts [] [] [] worker
  plainPlan <- checked (prepareLib closed)
  factoryPlan <- checked (Lib.prepareClosedCrateLibraryWithDirectAndFacts [] [] importKeys [] 1 1 False directSlots closedFactory)
  rootPlan <- checked (prepareRoot selected [] M.empty consumer)
  mixedPlan <- checked (Lib.prepareCrateExecutableWithDirectWorkersAndFacts [] [] [] IM.empty mixedImports stubs fallbacks mixed)
  forM_ [fusedValue, fusedAction, plainPlan, factoryPlan, rootPlan, mixedPlan] $ \plan ->
    LLVM.demandNativeUnit plan `seq` pure ()

  let isFused (N.PreparedNativeUnit _ (N.FusedEntry flag)) = Just flag
      isFused _ = Nothing
      binds (N.PreparedNativeUnit (N.NativeBody _ _ _ _ _ bs) _) = bs
      entry (N.PreparedNativeUnit _ plan) = plan
      directRows m = [(H.unpack (B.directWorkerSymbol dw), B.directWorkerArity dw, B.directWorkerStrictOrder dw)
                     | (_, dw) <- IM.toList m]
      expectedCall = [(H.unpack symbol, 1, [0])]
  assert "fused value and IO plans retain their respective entry modes"
    (isFused fusedValue == Just False && isFused fusedAction == Just True)
  assert "fused entry emission agrees with its checked wrapper" =<<
    ((== text fused) . text <$> checked (LLVM.emitCheckedChunks False pureChecked))
  assert "fused IO emission agrees with its checked wrapper" =<<
    ((== text fusedIO) . text <$> checked (LLVM.emitCheckedChunks True ioChecked))
  case entry plainPlan of
    N.LibraryEntry sym 0 1 [] [(0, [1])] [(0, _)] ->
      assert "provider prefix" (H.unpack sym == prefix 'a')
    _ -> fail "missing single-export envelope or direct worker candidate"
  case (entry factoryPlan, binds factoryPlan) of
    (N.LibraryEntry sym 1 1 [0] [(0, [])] [(0, _)], N.NativeBindings slots _ directMap _) ->
      assert "factory keeps its import index and remapped direct worker"
        (H.unpack sym == prefix 'b' && map snd (IM.toList slots) == [0]
         && map fst (IM.toList slots) == map fst (IM.toList directMap) && directRows directMap == expectedCall)
    _ -> fail "factory failed to unwrap its physical import binder"
  case (entry rootPlan, binds rootPlan) of
    (N.RootEntry True [getter] [] [] [(providerName, 0)], N.NativeBindings _ _ directMap _) ->
      assert "saturated root uses its canonical getter and direct import"
        (map H.unpack [getter, providerName] == replicate 2 (prefix 'a') && directRows directMap == expectedCall)
    _ -> fail "zero-arity import escaped root preparation"
  case (entry mixedPlan, binds mixedPlan) of
    (N.RootEntry True [getter] [initializer] [(stub, 1)] [(providerName, 0)], N.NativeBindings _ factories _ pairs) ->
      assert "factory imports retain order, fallback slot and initializer"
        (map H.unpack [getter, initializer, stub, providerName] ==
          [prefix 'a', prefix 'c', H.unpack symbol, prefix 'a']
         && [(H.unpack name, arity) | (_, (name, arity)) <- IM.toList factories] == [(prefix 'c', 1)]
         && map fst (IM.toList factories) == map fst (IM.toList pairs)
         && map snd (IM.toList pairs) == [[(0, 0)]])
    _ -> fail "mixed root lost getter, initializer or fallback"
  let (plainBody, exported, references) = contract plain
      (factoryBodyText, factoryExports, factoryReferences) = contract factoryLib
  assert "ordinary library confirms one strict direct export"
    (exported == [(0, 1, [0])] && null references)
  assert "factory confirms the imported symbol and strict demand order"
    (factoryExports == exported && factoryReferences == ["declare dso_local ptr " ++ H.unpack symbol ++ "(ptr)"])
  replayPlain <- checked (Lib.emitPreparedLibrary plainPlan)
  replayFactory <- checked (Lib.emitPreparedLibrary factoryPlan)
  replayRoot <- checked (Lib.emitPreparedRoot rootPlan)
  replayMixed <- checked (Lib.emitPreparedRoot mixedPlan)
  assert "prepared emission retains all bytes, exports and references"
    (contract replayPlain == (plainBody, exported, references)
     && contract replayFactory == (factoryBodyText, factoryExports, factoryReferences)
     && text replayRoot == text plainRoot && text replayMixed == text mixedRoot)
  badLibPlan <- expectError (prepareLib invalid)
  badRootPlan <- expectError (prepareRoot (selected ++ selected) [] M.empty consumer)
  assert "preparation preserves validation before emission"
    (badFused == "program must have type IO a to run"
     && badLib == "native crate export product type mismatch" && badLibPlan == badLib
     && badRoot == "duplicate native crate import" && badRootPlan == badRoot)

  -- Check actual wrapper metadata against the independently emitted LLVM
  -- contract. Merely copying the candidate list loses the demand order.
  let compareWorkers unit library = do
        W.WorkerPlan _ workers _ _ _ metadata wrappers <- checked (W.plan unit)
        let signature name =
              case [f' | (n, f') <- M.toList workers, H.unpack name == H.unpack (W.symbol n)] of
                [f'] -> T.Just (Signature (replicate (length (A.captures f') + length (A.parameters f')) LGc) [LGc])
                _ -> runtimeSignature name
            (_, actual, _) = contract ([], metadata, S.empty)
            (_, expected, _) = contract library
        assert "native wrapper slots and strict prefix agree with LLVM"
          (actual == expected && length wrappers == length expected)
        mapM_ (checked . verifyLow signature) wrappers
  compareWorkers plainPlan plain
  compareWorkers factoryPlan factoryLib
  forM_ [fusedValue, fusedAction, rootPlan, mixedPlan] $ \unit -> do
    W.WorkerPlan _ _ _ _ _ metadata wrappers <- checked (W.plan unit)
    assert "only libraries export direct workers" (null metadata && null wrappers)
  -- The registered fallback vector has only one pointer. A structurally
  -- valid store into the following word would otherwise pass LowIR checks.
  let badPairs = M.singleton (H.literal (prefix 'c')) [(0, 1)]
  pastEnd <- checked (Lib.prepareCrateExecutableWithDirectWorkersAndFacts [] [] [] IM.empty mixedImports stubs badPairs mixed)
  missing <- checked (Lib.prepareCrateExecutableWithDirectWorkersAndFacts [] [] [] IM.empty mixedImports [] fallbacks mixed)
  forM_ [pastEnd, missing] $ \plan -> do
    message <- expectError (W.plan plan)
    assert "reject fallback stores outside registered roots" (message == "invalid native direct fallback binding")
  let internal = A.WorkerFunction [f, g] (IR.CVar x) [x] S.empty (A.EntryDemand [g, x, f] True)
  assert "strict evaluation follows demand order across parameters and captures"
    (W.order internal == [2, 0, 1])
  let extra = T.XName 4 "extra"
      wide demands = A.WorkerFunction [f, g, extra] (IR.CVar x) [x] S.empty (A.EntryDemand demands True)
  assert "long demand schedules preserve the same capture offsets"
    (W.order (wide [extra, x, g, f]) == [3, 0, 2, 1])
  assert "a demand outside the worker signature invalidates the whole prefix"
    (null (W.order (wide [x, T.XName 5 "absent"])))
  checkSharedRoots
  checkDirectCalls
  checkStrictConstructors
  checkCaseLayouts

-- An executable direct import can have no local boxed closure at all.
-- Lowering a delayed unary application must still call its static target
-- inside the thunk. An oversaturated call applies only the surplus to
-- the worker's result. An unsaturated library import keeps its closure.
checkDirectCalls :: IO ()
checkDirectCalls = do
  let f = T.XName 1 "f"
      unary = IR.CApp (IR.CVar f) (IR.CInt 3)
      execute = N.RootEntry True [] [] [] []
      library = N.LibraryEntry "consumer" 1 1 [0] [(0, [])] []
      lower entry slots arity term = do
        let direct = IM.singleton 1 (B.DirectWorker "@provider_w_0" arity [0])
            bindings = N.NativeBindings slots IM.empty direct IM.empty
            body = N.prepareBody term M.empty [] WW.emptyCodegenFacts bindings
            collect _ acc fn = T.Right (fn : acc)
        Lower.Lowered fs _ _ refs <- checked (Lower.foldNative collect [] (N.PreparedNativeUnit body entry))
        let targets (LowBlock _ _ insts end) =
              [H.unpack name | LCall _ (LSymbol name) _ <- insts] ++
              case end of LTail (LSymbol name) _ -> [H.unpack name]; _ -> []
        pure ([(H.unpack name, concatMap targets blocks) | LowFunction name _ _ _ blocks <- fs],
              [(H.unpack name, ar) | (name, ar) <- refs])
      expected = [("@provider_w_0", 1)]
      bodyCalls fs = concat [calls | (name, calls) <- fs, name == "mlf.unit.body"]
  (later, delayedRefs) <- lower execute IM.empty 1 (IR.CApp (IR.CPrim T.PIOReturn) unary)
  assert "a delayed direct call lives in its callback"
    (delayedRefs == expected && "provider_w_0" `notElem` bodyCalls later &&
      any (elem "provider_w_0" . snd) later)
  (over, overRefs) <- lower execute IM.empty 1 (IR.CApp unary (IR.CInt 5))
  assert "apply only the surplus argument to the returned closure"
    (overRefs == expected && filter (`elem` ["provider_w_0", "mlf_apply1"]) (bodyCalls over)
     == ["provider_w_0", "mlf_apply1"])
  (under, underRefs) <- lower library (IM.singleton 1 0) 2 unary
  assert "a partial application uses the imported closure"
    (null underRefs && "mlf_apply1" `elem` bodyCalls under)

-- A strict field must contain the result of the force operation. Keeping
-- the original pointer can expose an indirection to a different crate
-- whose generated code reads the constructor directly.
checkStrictConstructors :: IO ()
checkStrictConstructors = do
  let ctor = "Record"
      bits = [True, False, True]
      x = IR.CVar (T.XName 1 "x")
      y = IR.CVar (T.XName 2 "y")
      z = IR.CVar (T.XName 3 "z")
      wrapper = IR.CVar (T.XName 9 "opaque")
      apply head = IR.mkApp head [x,y,z]
      raw = apply (IR.CCon ctor)
      tags = M.singleton ctor (17, 3)
      table = CF.fromFrontendMetadata tags [(ctor, bits, "wrapper")] []
      facts = WW.CodegenFacts table (IM.singleton 9 (ctor, bits)) IM.empty
      slots = IM.fromList [(1,0),(2,1),(3,2),(9,3)]
      bindings = N.NativeBindings slots IM.empty IM.empty IM.empty
      entry = N.LibraryEntry "consumer" 4 1 [0,1,2,3] [(0,[])] []
      lower term = do
        let body = N.prepareBody term tags [] facts bindings
            collect _ acc fn = T.Right (fn : acc)
        Lower.Lowered fs _ _ _ <- checked (Lower.foldNative collect [] (N.PreparedNativeUnit body entry))
        pure [(H.unpack name, concat [insts | LowBlock _ _ insts _ <- blocks])
             | LowFunction name False _ _ blocks <- fs]
      bodyCode fs = concat [insts | ("mlf.unit.body", insts) <- fs]
      calls code = [H.unpack target | LCall _ (LSymbol target) _ <- code]
      stored code = do
        let imported = [(offset, reg) | LLoad reg LGc (LSymbol _) offset <- code]
            forced = [(arg, result) | LCall [(result, LGc)] (LSymbol target) [(LGc, LReg arg)] <- code,
                                      H.unpack target == "mlf.force"]
            fields = [(offset,reg) | LStore LGc (LReg reg) _ offset <- code]
        case (lookup 8 imported, lookup 16 imported, lookup 24 imported, forced) of
          (Just a, Just b, Just c, [(a', left), (c', right)]) ->
            assert "strict fields keep ordered WHNF values and the lazy field keeps its original pointer"
              (a == a' && c == c' && fields == [(0,left),(8,b),(16,right)])
          _ -> fail "expected exactly two field demands"
  forM_ [raw, apply wrapper, IR.mkApp (IR.CPrim T.PSeq) [x, raw]] $ \term ->
    lower term >>= stored . bodyCode
  lazy <- lower (IR.CApp (IR.CPrim T.PIOReturn) raw)
  assert "suspended constructor fields cannot force in their enclosing body"
    ("mlf.force" `notElem` calls (bodyCode lazy))
  case [code | (_,code) <- lazy, "mlf_constructor_new" `elem` calls code] of
    [callback] -> stored callback
    _ -> fail "expected a single constructor callback"
  let field = T.XName 61 "field"
      project i expr = IR.CCase x T.Nothing IR.RepPtr
        [IR.CoreAlt (T.XConstructorPattern ctor [if i == j then T.Just field else T.Nothing | j <- [0..2]]) expr]
      forces = length . filter (== "mlf.force") . calls
      suspended = IR.CApp (IR.CPrim T.PIOReturn) (IR.mkApp (IR.CPrim T.PQuotInt) [IR.CVar field, y])
  forM_ [(0,1),(1,2),(2,1)] $ \(index,count) -> do
    projected <- lower (project index (IR.CVar field))
    assert "field strictness applies to the matching position only" (forces (bodyCode projected) == count)
    callback <- lower (project index suspended)
    assert "a thunk retains WHNF information only for captured evaluated fields"
      (forces (bodyCode callback) == 1 && sum [forces ops | (name,ops) <- callback, take 13 name == "mlf.callback."] == count)
  unused <- lower (project 1 (IR.CInt 100))
  assert "unused named fields keep the scrutinee demand but require no load"
    (forces (bodyCode unused) == 1 && null [r | LLoad r LGc (LReg _) _ <- bodyCode unused])
  partial <- lower (IR.mkApp wrapper [x,y])
  assert "a partial strict wrapper is a normal closure application"
    ("mlf_apply2" `elem` calls (bodyCode partial))
  -- The public prefix includes strict wrapper facts even when the private
  -- entry cannot see the constructor hidden behind an imported closure.
  let name = T.XName 10 "makeRecord"
      target = IR.mkApp wrapper [z,y,x]
      rhs = foldr (\n -> IR.CLam n IR.RepPtr) target [n | IR.CVar n <- [x,y,z]]
      term = IR.CLet name IR.RepPtr rhs (IR.CVar name)
      inputs = N.NativeBindings (IM.singleton 9 0) IM.empty IM.empty IM.empty
      body = N.prepareBody term tags [] facts inputs
      published = N.LibraryEntry "provider" 1 1 [0] [(0,[])] [(0,name)]
  W.WorkerPlan _ _ _ _ _ metadata _ <- checked (W.plan (N.PreparedNativeUnit body published))
  assert "published prefix preserves wrapper order and skips the lazy field"
    (map C.directExportStrictOrder metadata == [[2,0]])


-- A worker can capture both a top-level thunk and a fresh value belonging
-- to its invocation. Stop its demand prefix at the first global. Moving
-- the later forced parameter across that thunk would reorder failures.
checkSharedRoots :: IO ()
checkSharedRoots = do
  let top = T.XName 1 "shared"
      local = T.XName 2 "per call"
      f = T.XName 3 "f"
      g = T.XName 4 "g"
      arg = T.XName 5 "value"
      next = T.XName 6 "later"
      unused = T.XName 7 "unused"
      worker = A.WorkerFunction [arg,next] (IR.CVar local) [top,local] S.empty
                    (A.EntryDemand [arg,top,next] True)
      body = IR.CLam arg IR.RepPtr (IR.CLet local IR.RepPtr (IR.CVar arg) (IR.CVar local))
      expr = IR.CLetRec [(top,IR.RepPtr,IR.CInt 3)] $
                IR.CLet unused IR.RepPtr (IR.CInt 4) (IR.CLet f IR.RepPtr body (IR.CVar f))
      roots = W.sharedRoots expr (M.singleton g worker)
      projected = W.localWorker roots worker
  assert "only outer bindings captured by a worker get static root slots" (IM.toList roots == [(1,0)])
  assert "the invocation's captured value keeps its own private slot"
    (map IR.xNameId (A.captures projected) == [2])
  assert "a possibly failing static thunk terminates the force prefix"
    (W.order projected == [1] && not (A.demandComplete (A.entrySummary projected)))
  assert "a branch-local binding cannot become a static root"
    (IM.size (W.sharedRoots body (M.singleton g worker)) == 0)

-- Check pre-specialization LowIR. Retain a failure edge unless the
-- declaration proves exhaustiveness or the program supplies a default.
checkCaseLayouts :: IO ()
checkCaseLayouts = do
  let x = T.XName 1 "import"
      y = T.XName 2 "field"
      bindings = N.NativeBindings (IM.singleton 1 0) IM.empty IM.empty IM.empty
      entry = N.LibraryEntry "consumer" 1 1 [0] [(0,[])] []
      lower sizes groups selected def = do
        let records = zip (map (H.literal . show) [1::Int ..]) sizes
            tags = M.fromList H.v_compareString [(n,(k,fromIntegral sz)) | (k,(n,sz)) <- zip [1..] records]
            names indices = [fst (records !! i) | i <- indices]
            arm (n,sz) = IR.CoreAlt (T.XConstructorPattern n fields) term
              where fields = if sz == 0 then [] else replicate (sz-1) T.Nothing ++ [T.Just y]
                    term = if sz == 0 then IR.CInt 7 else IR.CVar y
            fallback = [IR.CoreAlt (T.XDefaultPattern T.Nothing) (IR.CInt 8) | def]
            term = IR.CCase (IR.CVar x) T.Nothing IR.RepPtr (map (arm . (records !!)) selected ++ fallback)
            body = N.prepareBody term tags (map names groups) WW.emptyCodegenFacts bindings
            collect _ acc fn = T.Right (fn : acc)
        Lower.Lowered fs _ _ _ <- checked (Lower.foldNative collect [] (N.PreparedNativeUnit body entry))
        let code = concat [ops | LowFunction n _ _ _ blocks <- fs, H.unpack n == "mlf.unit.body",
                                 LowBlock _ _ ops _ <- blocks]
            calls = [H.unpack n | LCall _ (LSymbol n) _ <- code]
        assert "pattern projection needs no dynamic field accessor" (notElem "mlf_field" calls)
        pure (elem "mlf_tag" calls, elem "mlf_match_failure" calls,
              [offset | LLoad _ LGc (LReg _) offset <- code],
              length [() | LLoad _ LI64 (LReg _) (-8) <- code])
  forM_ [1,2,255,256,257] $ \n -> do
    actual <- lower [n] [[0]] [0] False
    assert "packed and wide product payload offsets"
      (actual == (False,False,[8*fromIntegral (n-1) + if n > 255 then 8 else 0],0))
  forM_ [([0,0],0),([1,1],1),([0,1],0),([1,0,1],1)] $ \(sizes,reads) -> do
    let indices = [0 .. length sizes - 1]
    (tag,trap,_,headers) <- lower sizes [indices] indices False
    assert "complete homogeneous or one-immediate family" (not tag && not trap && headers == reads)
  binary <- lower [0,1] [[0,1]] [0] True
  assert "a partial binary family uses its explicit default" (binary == (False,False,[],0))
  forM_ [([], [0,1]), ([[0],[1]], [0,1]), ([[0,1]], [1])] $ \(families,indices) -> do
    (tag,trap,_,_) <- lower [0,1] families indices False
    assert "unknown, mixed and partial families retain checked failure" (tag && trap)

-- Code sharing must not identify independent environments, hints or workers.
callbackKeys :: IO ()
callbackKeys = do
  let [a,b,c,d,f,g] = [T.XName i "local" | i <- [1..6]]
      worker captures = A.WorkerFunction [d] (IR.CVar d) captures S.empty (A.EntryDemand [] True)
      table = M.fromList IR.compareXName [(f,worker [c]),(g,worker [])]
      info = Closure.UnitInfo IM.empty (A.letBodyDemands M.empty) M.empty IM.empty IM.empty
      ctx = Closure.Context table IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry False) WW.emptyCodegenFacts info
      key flags names param expr = case Lower.callbackKey ctx flags names param expr of
        T.Nothing -> Nothing
        T.Just xs -> Just xs
      sub x y = IR.CApp (IR.CApp (IR.CPrim T.PSubInt) (IR.CVar x)) (IR.CVar y)
      ref = key [1] [a,b] T.Nothing (sub a b)
  assert "same body and order with fresh identities" (ref /= Nothing && ref == key [1] [c,d] T.Nothing (sub c d))
  assert "different order, entry facts and capture modes stay distinct" $
    all (/= ref) [key [1] [b,a] T.Nothing (sub a b), key [0] [a,b] T.Nothing (sub a b),
                  key [] [a] (T.Just b) (sub a b)]
  assert "private implicit captures prevent sharing" (key [] [c] T.Nothing (IR.CVar f) == Nothing)
  assert "closed worker ids stay distinct from slots" $
    key [] [c] T.Nothing (IR.CVar g) /= key [] [c] T.Nothing (IR.CVar c)
  assert "different signed zeroes do not alias" $
    key [] [] T.Nothing (IR.CDouble (-0.0)) /= key [] [] T.Nothing (IR.CDouble 0.0)
  assert "budget rejects large trees" $
    key [] [] T.Nothing (foldl IR.CApp (IR.CPrim T.PAddInt) (replicate 32 (IR.CInt 1))) == Nothing
