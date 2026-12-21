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
import qualified Bootstrap.NCG as NCG
import qualified Bootstrap.NCG.Arm64.Frame as Arm64Frame
import qualified Bootstrap.NCG.Arm64.Lower as Arm64Lower
import qualified Bootstrap.NCG.Arm64.Physical as Arm64Phys
import qualified Bootstrap.NCG.X86_64.Lower as X64Lower
import qualified Bootstrap.NCG.X86_64.Physical as X64Phys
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
import qualified Bootstrap.Native.Specialize as Specialize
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
  checkTailPadding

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
      info = Closure.UnitInfo IM.empty (A.letBodyDemands M.empty) M.empty IM.empty IM.empty IM.empty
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

checkTailPadding :: IO ()
checkTailPadding = do
  let mkParams base count = [T.XName (base + i) "p" | i <- [0 .. count - 1]]
      mkWorker params body caps =
        A.WorkerFunction params body caps S.empty (A.EntryDemand [] True)
      -- 1. 9 <-> 12 / 11 SCC + unrelated non-cyclic helper of width 15
      resume = T.XName 100 "resume"
      visit = T.XName 101 "visit"
      visitTerm = T.XName 102 "visitTerm"
      helper = T.XName 103 "helper"
      p9 = mkParams 1000 9
      p12 = mkParams 2000 12
      p11 = mkParams 3000 11
      p15 = mkParams 4000 15
      call fn ps = IR.mkApp (IR.CVar fn) (map IR.CVar ps)
      cond = IR.CVar (T.XName 1000 "p")
      resumeBody =
        IR.mkApp
          (IR.CPrim T.PIfThenElse)
          [ cond,
            call visit (take 12 (cycle p9)),
            IR.mkApp
              (IR.CPrim T.PIfThenElse)
              [cond, call visitTerm (take 11 (cycle p9)), call helper (take 15 (cycle p9))]
          ]
      visitBody = call resume (take 9 p12)
      visitTermBody = call resume (take 9 p11)
      helperBody = IR.CInt 0
      table1 =
        M.fromList
          IR.compareXName
          [ (resume, mkWorker p9 resumeBody []),
            (visit, mkWorker p12 visitBody []),
            (visitTerm, mkWorker p11 visitTermBody []),
            (helper, mkWorker p15 helperBody [])
          ]
      pad1 = W.tailPadding IS.empty table1
      arities1 = W.workerArities table1
  assert "SCC pads narrower members to SCC max and leaves non-cyclic helper unpadded" $
    IM.toList pad1 == [(100, 3), (102, 1)]
  -- Excluded workers (e.g., Parts workers) are excluded independently on BOTH target and source sides
  assert "tailEdges filters excludedWorkers on target side directly (100 -> [102, 103] when 101 excluded)" $
    W.tailEdges IS.empty arities1 100 resumeBody == [101, 102, 103]
      && W.tailEdges (IS.singleton 101) arities1 100 resumeBody == [102, 103]
  assert "excludedWorkers excludes member from both source and target of SCC" $
    IM.null (W.tailPadding (IS.singleton 100) table1)
      && IM.toList (W.tailPadding (IS.singleton 101) table1) == [(100, 2)]

  -- 2. Return-alias `let r = wide ... in r` cycle (5 <-> 11)
  let a5 = T.XName 200 "alias5"
      a11 = T.XName 201 "alias11"
      tmp = T.XName 202 "r"
      pa5 = mkParams 5000 5
      pa11 = mkParams 6000 11
      a5Body = IR.CLet tmp IR.RepPtr (call a11 (take 11 (cycle pa5))) (IR.CVar tmp)
      a11Body = IR.CLet tmp IR.RepPtr (call a5 (take 5 pa11)) (IR.CVar tmp)
      pad2 =
        W.tailPadding IS.empty $
          M.fromList IR.compareXName [(a5, mkWorker pa5 a5Body []), (a11, mkWorker pa11 a11Body [])]
  assert "return-alias let r = f ... in r participates in tail SCC padding" $
    IM.toList pad2 == [(200, 6)]

  -- 3. PSTBind continuation is kept out of the ordinary boxed worker graph
  let stA = T.XName 300 "stA"
      stB = T.XName 301 "stB"
      pStA = mkParams 7000 4
      pStB = mkParams 8000 8
      u = T.XName 302 "u"
      stABody = IR.mkApp (IR.CPrim T.PSTBind) [IR.CInt 1, IR.CLam u IR.RepPtr (call stB (take 8 (cycle pStA)))]
      stBBody = IR.mkApp (IR.CPrim T.PSTBind) [IR.CInt 2, IR.CLam u IR.RepPtr (call stA (take 4 pStB))]
      pad3 =
        W.tailPadding IS.empty $
          M.fromList IR.compareXName [(stA, mkWorker pStA stABody []), (stB, mkWorker pStB stBBody [])]
  assert "PSTBind continuations stay out of ordinary worker tail padding" (IM.null pad3)

  -- 4. 5,000-node mixed-arity SCC stack-safety stress test (widths 3..10, max = 10)
  let nNodes :: Int
      nNodes = 5000
      mkNode i =
        let me = T.XName (fromIntegral (10000 + i)) "n"
            nxt = T.XName (fromIntegral (10000 + ((i + 1) `mod` nNodes))) "n"
            wMe = 3 + (i `mod` 8)
            wNxt = 3 + (((i + 1) `mod` nNodes) `mod` 8)
            ps = mkParams (fromIntegral (20000 + i * 16)) (fromIntegral wMe)
            body = call nxt (take wNxt (cycle ps))
         in (me, mkWorker ps body [])
      bigTable = M.fromList IR.compareXName [mkNode i | i <- [0 .. nNodes - 1]]
      bigPad = W.tailPadding IS.empty bigTable
      expectedNonMax = fromIntegral (length [i | i <- [0 .. nNodes - 1], 3 + (i `mod` 8) < 10])
  assert "5000-node mixed-arity SCC pads every single member accurately" $
    IM.size bigPad == expectedNonMax
      && all
        ( \i ->
            let expectedDelta = fromIntegral (10 - (3 + (i `mod` 8)))
             in IM.findWithDefault 0 (fromIntegral (10000 + i)) bigPad == expectedDelta
        )
        [0 .. nNodes - 1]

  -- 5. High fan-in hub SCC (1 hub of width 12 + 4,999 spokes of widths 4..9 all pointing to hub)
  let hubId :: Int
      hubId = 900000
      hubName = T.XName (fromIntegral hubId) "hub"
      spokeCount :: Int
      spokeCount = 4999
      spokeName i = T.XName (fromIntegral (hubId + 1 + i)) "spoke"
      spokeWidth i = 4 + (i `mod` 6)
      hubParams = mkParams 950000 12
      hubBody = call (spokeName 0) (take (spokeWidth 0) hubParams)
      mkSpoke i =
        let w = spokeWidth i
            ps = mkParams (fromIntegral (1000000 + i * 16)) (fromIntegral w)
            nxt = spokeName ((i + 1) `mod` spokeCount)
            nxtW = spokeWidth ((i + 1) `mod` spokeCount)
            body =
              IR.mkApp
                (IR.CPrim T.PIfThenElse)
                [IR.CVar (T.XName (fromIntegral (1000000 + i * 16)) "p"), call hubName (take 12 (cycle ps)), call nxt (take nxtW (cycle ps))]
         in (spokeName i, mkWorker ps body [])
      fanInTable = M.fromList IR.compareXName ((hubName, mkWorker hubParams hubBody []) : [mkSpoke i | i <- [0 .. spokeCount - 1]])
      fanInPad = W.tailPadding IS.empty fanInTable
  assert "high fan-in 5000-node hub SCC pads every spoke to hub width 12" $
    IM.size fanInPad == fromIntegral spokeCount
      && IM.findWithDefault 0 (fromIntegral hubId) fanInPad == 0
      && all
        (\i -> IM.findWithDefault 0 (fromIntegral (hubId + 1 + i)) fanInPad == fromIntegral (12 - spokeWidth i))
        [0 .. spokeCount - 1]

  -- 6. Captures + sharedRoots pruning + CJoin + strict CCase arms
  let rootName = T.XName 400 "topRoot"
      cap1 = T.XName 401 "cap1"
      cap2 = T.XName 402 "cap2"
      wNarrow = T.XName 403 "wNarrow"
      wWide = T.XName 404 "wWide"
      jName = T.XName 405 "j"
      pNarrow = mkParams 410 6
      pWide = mkParams 420 11
      joinBody =
        IR.CJoin
          IR.JoinPure
          jName
          [(IR.RepPtr, T.XName 450 "jx")]
          (call wWide (take 11 (cycle pNarrow)))
          ( IR.CCase
              (IR.CVar (T.XName 410 "p"))
              T.Nothing
              IR.RepPtr
              [ IR.CoreAlt (T.XConstructorPattern "A" []) (IR.CJump jName [IR.CInt 1]),
                IR.CoreAlt (T.XConstructorPattern "B" []) (IR.CInt 2)
              ]
          )
      origWorkers =
        M.fromList
          IR.compareXName
          [ (wNarrow, mkWorker pNarrow joinBody [rootName, cap1, cap2]),
            (wWide, mkWorker pWide (call wNarrow (take 6 pWide)) [])
          ]
      topSpine = IR.CLet rootName IR.RepPtr (IR.CInt 7) (IR.CInt 0)
      prunedRoots = W.sharedRoots topSpine origWorkers
      prunedLocals = M.map (W.localWorker prunedRoots) origWorkers
      prunedPad = W.tailPadding IS.empty prunedLocals
  assert "sharedRoots pruning reduces physical width before SCC padding (8 vs 11 -> +3, not +2)" $
    IM.toList prunedRoots == [(400, 0)]
      && IM.toList prunedPad == [(403, 3)]

  -- 7. Hand-crafted PreparedNativeUnit -> Lower.streamNative -> NCG.validate -> Specialize -> 4 ABIs.
  --    Direct end-to-end proof for pure return-forwarding shapes (including P1-1A strict case alias),
  --    known-value path-sensitive seq (P1-1B), pre-demand lazy let shapes, non-value-returning zero-pad
  --    negatives, and strict evaluation-order preservation checks.
  let mkCycleUnit buildNarrowCall =
        let nName = T.XName 700 "narrow5"
            wName = T.XName 701 "wide11"
            np = mkParams 710 5
            wp = mkParams 730 11
            n0 = IR.CVar (T.XName 710 "p")
            w0 = IR.CVar (T.XName 730 "p")
            decN = IR.mkApp (IR.CPrim T.PSubInt) [n0, IR.CInt 1]
            decW = IR.mkApp (IR.CPrim T.PSubInt) [w0, IR.CInt 1]
            wideCall = IR.mkApp (IR.CVar wName) (decN : map IR.CVar (take 10 (drop 1 (cycle np))))
            narrowCall = IR.mkApp (IR.CVar nName) (decW : map IR.CVar (take 4 (drop 1 wp)))
            narrowBody = IR.mkApp (IR.CPrim T.PIfThenElse) [IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, n0], buildNarrowCall n0 wideCall, n0]
            wideBody = IR.mkApp (IR.CPrim T.PIfThenElse) [IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, w0], narrowCall, w0]
            mkLam ps b = foldr (\p acc -> IR.CLam p IR.RepPtr acc) b ps
            rootCall = IR.mkApp (IR.CVar nName) (replicate 5 (IR.CInt 3))
            program =
              IR.CLetRec
                [ (nName, IR.RepPtr, mkLam np narrowBody),
                  (wName, IR.RepPtr, mkLam wp wideBody)
                ]
                rootCall
            body = N.prepareBody program (M.singleton "Just" (17, 1)) [] WW.emptyCodegenFacts N.emptyBindings
         in N.PreparedNativeUnit body (N.FusedEntry False)
      lowerAndVerify unit = do
        Lower.NativeStream decls firstStep <- checked (Lower.streamNative unit)
        let drain acc step = case step of
              T.Left err -> fail (H.unpack err)
              T.Right (Lower.Complete _ _ _) -> pure (reverse acc)
              T.Right (Lower.Emit fn rest) -> do
                checked (NCG.validate decls fn)
                drain (fn : acc) rest
        drain [] firstStep
      hasLowTail targetSym (LowFunction _ _ _ _ blocks) =
        any (\blk -> case blk of LowBlock _ _ _ (LTail (LSymbol s) _) -> H.unpack s == targetSym; _ -> False) blocks
      hasArm64Tail abi targetSym fn = do
        insts <- checked (Arm64Lower.lowerFunctionFor abi (Specialize.specialize fn))
        pure
          ( any (\i -> case i of Arm64Phys.ABTail s -> H.unpack s == targetSym; _ -> False) insts,
            any (\i -> case i of Arm64Phys.ABL s -> H.unpack s == targetSym; _ -> False) insts,
            insts
          )
      hasX64Tail cc targetSym fn = do
        insts <- checked (X64Lower.lowerFunction cc (\_ -> T.Nothing) (Specialize.specialize fn))
        pure
          ( any (\i -> case i of X64Phys.XJmpSym s -> H.unpack s == targetSym; _ -> False) insts,
            any (\i -> case i of X64Phys.XCallSym s -> H.unpack s == targetSym; _ -> False) insts,
            insts
          )
      findFn label fns = case [fn | fn@(LowFunction n _ _ _ _) <- fns, H.unpack n == label] of
        [fn] -> pure fn
        _ -> fail ("missing lowered function " ++ label)
      rVar = T.XName 760 "r"
      sVar = T.XName 761 "s"
      xVar = T.XName 762 "x"
      positiveShapes =
        [ ( "let r = wide ... in seq r r",
            \_ wideCall -> IR.CLet rVar IR.RepPtr wideCall (IR.mkSeqCore IR.RepPtr (IR.CVar rVar) (IR.CVar rVar))
          ),
          ( "let r = seq n (wide ...) in r",
            \n0Expr wideCall -> IR.CLet rVar IR.RepPtr (IR.mkSeqCore IR.RepPtr n0Expr wideCall) (IR.CVar rVar)
          ),
          ( "case wide ... of x -> x",
            \_ wideCall -> IR.CCase wideCall T.Nothing IR.RepPtr [IR.CoreAlt (T.XDefaultPattern (T.Just xVar)) (IR.CVar xVar)]
          ),
          ( "pure alias chain let r = wide ... in let s = r in s",
            \_ wideCall -> IR.CLet rVar IR.RepPtr wideCall (IR.CLet sVar IR.RepPtr (IR.CVar rVar) (IR.CVar sVar))
          ),
          ( "compositional let r = wide ... in let s = seq r r in s",
            \_ wideCall ->
              IR.CLet
                rVar
                IR.RepPtr
                wideCall
                (IR.CLet sVar IR.RepPtr (IR.mkSeqCore IR.RepPtr (IR.CVar rVar) (IR.CVar rVar)) (IR.CVar sVar))
          ),
          ( "strict case alias let r = wide ... in case r of x -> seq x r (P1-1A)",
            \_ wideCall ->
              IR.CLet
                rVar
                IR.RepPtr
                wideCall
                ( IR.CCase
                    (IR.CVar rVar)
                    T.Nothing
                    IR.RepPtr
                    [IR.CoreAlt (T.XDefaultPattern (T.Just xVar)) (IR.mkSeqCore IR.RepPtr (IR.CVar xVar) (IR.CVar rVar))]
                )
          )
        ]
  forM_ positiveShapes $ \(desc, builder) -> do
    let unit = mkCycleUnit builder
    W.WorkerPlan _ locals _ _ _ _ _ <- checked (W.plan unit)
    assert (desc ++ ": width delta == 6") (IM.toList (W.tailPadding IS.empty locals) == [(700, 6)])
    fns <- lowerAndVerify unit
    narrowAdapter <- findFn "mlf.worker.700" fns
    narrowTail <- findFn "mlf.worker.700.tail" fns
    wideFn <- findFn "mlf.worker.701" fns
    let paramCount (LowFunction _ _ ps _ _) = length ps
    assert (desc ++ ": adapter stays 5, tail entity is 11, wide is 11") $
      paramCount narrowAdapter == 5 && paramCount narrowTail == 11 && paramCount wideFn == 11
    assert (desc ++ ": LowIR has direct LTail in both directions") $
      hasLowTail "mlf.worker.701" narrowTail && hasLowTail "mlf.worker.700.tail" wideFn
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      (a1, a1bad, _) <- hasArm64Tail abi "mlf.worker.701" narrowTail
      (a2, a2bad, _) <- hasArm64Tail abi "mlf.worker.700.tail" wideFn
      assert (desc ++ ": Arm64 emits bidirectional ABTail with zero ABL") (a1 && not a1bad && a2 && not a2bad)
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      (x1, x1bad, _) <- hasX64Tail cc "mlf.worker.701" narrowTail
      (x2, x2bad, _) <- hasX64Tail cc "mlf.worker.700.tail" wideFn
      assert (desc ++ ": X86_64 emits bidirectional XJmpSym with zero XCallSym") (x1 && not x1bad && x2 && not x2bad)

  -- Also verify raw unoptimized Core (bypassing Core.optimizeProgramCore) through both W.tailPadding and Lower.tailWorkerJob
  forM_ positiveShapes $ \(desc, builder) -> do
    let nName = T.XName 800 "rawNarrow5"
        wName = T.XName 801 "rawWide11"
        np = mkParams 810 5
        wp = mkParams 830 11
        n0 = IR.CVar (T.XName 810 "p")
        w0 = IR.CVar (T.XName 830 "p")
        wideCall = call wName (take 11 (cycle np))
        narrowCall = call nName (take 5 wp)
        narrowBody = IR.mkApp (IR.CPrim T.PIfThenElse) [IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, n0], builder n0 wideCall, n0]
        wideBody = IR.mkApp (IR.CPrim T.PIfThenElse) [IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, w0], narrowCall, w0]
        rawFs = M.fromList IR.compareXName [(nName, mkWorker np narrowBody []), (wName, mkWorker wp wideBody [])]
        rawPad = W.tailPadding IS.empty rawFs
    assert ("raw Core " ++ desc ++ ": width delta == 6") (IM.toList rawPad == [(800, 6)])
    let info = Closure.UnitInfo IM.empty (A.letBodyDemands rawFs) M.empty IM.empty IM.empty rawPad
        ctx = Closure.Context rawFs IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry False) WW.emptyCodegenFacts info
        decls = Lower.declarations ctx []
        Closure.Job jName jArgs jEnter = Lower.tailWorkerJob ctx 6 (nName, mkWorker np narrowBody [])
    (narrowTail, _) <- checked (Closure.entryFunction jName False jArgs [LGc] jEnter Closure.initial)
    checked (NCG.validate decls narrowTail)
    assert ("raw Core " ++ desc ++ ": Lower emits direct LTail without Call+Jump") (hasLowTail "mlf.worker.801" narrowTail)
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      (a1, a1bad, _) <- hasArm64Tail abi "mlf.worker.801" narrowTail
      assert ("raw Core " ++ desc ++ ": Arm64 emits ABTail with zero ABL") (a1 && not a1bad)
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      (x1, x1bad, _) <- hasX64Tail cc "mlf.worker.801" narrowTail
      assert ("raw Core " ++ desc ++ ": X86_64 emits XJmpSym with zero XCallSym") (x1 && not x1bad)

  -- P1-1B: Path-sensitive known predecessor (`0 < n0` marks `n0` known before `let r = wide ... in seq r (seq n0 r)`).
  -- Lower emits same-block Call+Ret -> Select.complete fuses into bidirectional ABTail / XJmpSym across all 4 ABIs!
  do
    let nName = T.XName 840 "knownSeq5"
        wName = T.XName 841 "knownSeq11"
        np = mkParams 842 5
        wp = mkParams 848 11
        n0 = IR.CVar (T.XName 842 "p")
        w0 = IR.CVar (T.XName 848 "p")
        wideCall = IR.mkApp (IR.CVar wName) (IR.mkApp (IR.CPrim T.PSubInt) [n0, IR.CInt 1] : map IR.CVar (take 10 (drop 1 (cycle np))))
        narrowCall = IR.mkApp (IR.CVar nName) (IR.mkApp (IR.CPrim T.PSubInt) [w0, IR.CInt 1] : map IR.CVar (take 4 (drop 1 wp)))
        knownSeqExpr nExpr wCall =
          IR.CLet rVar IR.RepPtr wCall (IR.mkSeqCore IR.RepPtr (IR.CVar rVar) (IR.mkSeqCore IR.RepPtr nExpr (IR.CVar rVar)))
        narrowBody = IR.mkApp (IR.CPrim T.PIfThenElse) [IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, n0], knownSeqExpr n0 wideCall, n0]
        wideBody = IR.mkApp (IR.CPrim T.PIfThenElse) [IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, w0], narrowCall, w0]
        rawFs = M.fromList IR.compareXName [(nName, mkWorker np narrowBody []), (wName, mkWorker wp wideBody [])]
        rawPad = W.tailPadding IS.empty rawFs
    assert "raw P1-1B known-predecessor seq r (seq n0 r) pads narrow by +6" (IM.toList rawPad == [(840, 6)])
    let info = Closure.UnitInfo IM.empty (A.letBodyDemands rawFs) M.empty IM.empty IM.empty rawPad
        ctx = Closure.Context rawFs IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry False) WW.emptyCodegenFacts info
        decls = Lower.declarations ctx []
        Closure.Job jName jArgs jEnter = Lower.tailWorkerJob ctx 6 (nName, mkWorker np narrowBody [])
        Closure.Job wJName wJArgs wJEnter = Lower.workerJob ctx (wName, mkWorker wp wideBody [])
    (narrowTail, _) <- checked (Closure.entryFunction jName False jArgs [LGc] jEnter Closure.initial)
    (wideFn, _) <- checked (Closure.entryFunction wJName False wJArgs [LGc] wJEnter Closure.initial)
    checked (NCG.validate decls narrowTail)
    checked (NCG.validate decls wideFn)
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      (t1, c1, _) <- hasArm64Tail abi "mlf.worker.841" narrowTail
      (t2, c2, _) <- hasArm64Tail abi "mlf.worker.840.tail" wideFn
      assert "raw P1-1B known-predecessor seq Arm64 emits bidirectional ABTail with zero ABL" (t1 && not c1 && t2 && not c2)
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      (t1, c1, _) <- hasX64Tail cc "mlf.worker.841" narrowTail
      (t2, c2, _) <- hasX64Tail cc "mlf.worker.840.tail" wideFn
      assert "raw P1-1B known-predecessor seq X86_64 emits bidirectional XJmpSym with zero XCallSym" (t1 && not c1 && t2 && not c2)

    let unit = mkCycleUnit knownSeqExpr
    W.WorkerPlan _ locals _ _ _ _ _ <- checked (W.plan unit)
    assert "full P1-1B known-predecessor seq r (seq n0 r) pads narrow by +6" (IM.toList (W.tailPadding IS.empty locals) == [(700, 6)])
    fns <- lowerAndVerify unit
    narrowTailFull <- findFn "mlf.worker.700.tail" fns
    wideFnFull <- findFn "mlf.worker.701" fns
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      (t1, c1, _) <- hasArm64Tail abi "mlf.worker.701" narrowTailFull
      (t2, c2, _) <- hasArm64Tail abi "mlf.worker.700.tail" wideFnFull
      assert "full P1-1B known-predecessor seq Arm64 emits bidirectional ABTail with zero ABL" (t1 && not c1 && t2 && not c2)
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      (t1, c1, _) <- hasX64Tail cc "mlf.worker.701" narrowTailFull
      (t2, c2, _) <- hasX64Tail cc "mlf.worker.700.tail" wideFnFull
      assert "full P1-1B known-predecessor seq X86_64 emits bidirectional XJmpSym with zero XCallSym" (t1 && not c1 && t2 && not c2)

  -- Local worker binding penetration: `let r = wide ... in let f = \x -> x in r` with `f` in `fs`
  do
    let nName = T.XName 843 "penNarrow5"
        wName = T.XName 844 "penWide11"
        fName = T.XName 845 "localWorker"
        np = mkParams 846 5
        wp = mkParams 854 11
        fx = T.XName 847 "fx"
        wideCall = call wName (take 11 (cycle np))
        narrowCall = call nName (take 5 wp)
        narrowBody = IR.CLet rVar IR.RepPtr wideCall (IR.CLet fName IR.RepPtr (IR.CLam fx IR.RepPtr (IR.CVar fx)) (IR.CVar rVar))
        penFs =
          M.fromList
            IR.compareXName
            [ (nName, mkWorker np narrowBody []),
              (wName, mkWorker wp narrowCall []),
              (fName, mkWorker [fx] (IR.CVar fx) [])
            ]
    assert "tailEdges penetrates intervening local worker binding (f in fs) to pad narrow by +6" $
      IM.toList (W.tailPadding IS.empty penFs) == [(843, 6)]

  -- Direct unit check that strict Lower tailReturnForward never drops extra demand on `other`
  let otherVar = IR.CVar (T.XName 711 "p")
      tVar = T.XName 763 "t"
      t2Var = T.XName 764 "t2"
  forM_
    [ ( "let r = wide ... in seq other r",
        IR.CLet rVar IR.RepPtr (IR.CInt 1) (IR.mkSeqCore IR.RepPtr otherVar (IR.CVar rVar))
      ),
      ( "let r = wide ... in let s = seq other r in s",
        IR.CLet rVar IR.RepPtr (IR.CInt 1) (IR.CLet sVar IR.RepPtr (IR.mkSeqCore IR.RepPtr otherVar (IR.CVar rVar)) (IR.CVar sVar))
      ),
      ( "let r = wide ... in let t = other in let s = seq t r in s",
        IR.CLet
          rVar
          IR.RepPtr
          (IR.CInt 1)
          (IR.CLet tVar IR.RepPtr otherVar (IR.CLet sVar IR.RepPtr (IR.mkSeqCore IR.RepPtr (IR.CVar tVar) (IR.CVar rVar)) (IR.CVar sVar)))
      )
    ]
    $ \(desc, expr) ->
      assert ("strict Lower tailReturnForward rejects " ++ desc) $
        case W.tailReturnForward (\_ -> False) expr of
          T.Nothing -> True
          T.Just _ -> False

  -- Pre-demand lazy let shapes MUST:
  --   1. Preserve forcing `other` (2nd param, LReg 1) strictly BEFORE calling `wide`;
  --   2. Pad narrow -> +6 so both directions lower to true ABTail / XJmpSym across all 4 ABIs!
  -- Tested on BOTH raw unoptimized Core (850/851) AND full PreparedNativeUnit (700/701).
  let hasPreForceAndFusibleTail targetSym (LowFunction _ _ _ _ blocks) =
        any
          ( \blk -> case blk of
              LowBlock _ _ ops term ->
                let indexed = zip [0 :: Int ..] ops
                    force1 = [i | (i, LCall _ (LSymbol s) [(LGc, LReg 1)]) <- indexed, H.unpack s == "mlf.force"]
                    tailCall = case (reverse indexed, term) of
                      (_, LTail (LSymbol s) args) ->
                        if H.unpack s == targetSym && length args == 11 then Just (length ops) else Nothing
                      ((i, LCall [(v, LGc)] (LSymbol s) args) : _, LRet [LReg r]) ->
                        if H.unpack s == targetSym && length args == 11 && v == r then Just i else Nothing
                      _ -> Nothing
                 in case (force1, tailCall) of
                      (fIdx : _, Just tIdx) -> fIdx < tIdx
                      _ -> False
          )
          blocks
      preDemandShapes =
        [ ( "let r = wide ... in let s = seq other r in s",
            \otherExpr wCall ->
              IR.CLet rVar IR.RepPtr wCall (IR.CLet sVar IR.RepPtr (IR.mkSeqCore IR.RepPtr otherExpr (IR.CVar rVar)) (IR.CVar sVar))
          ),
          ( "let r = wide ... in let t = other in let s = seq t r in s",
            \otherExpr wCall ->
              IR.CLet
                rVar
                IR.RepPtr
                wCall
                (IR.CLet tVar IR.RepPtr otherExpr (IR.CLet sVar IR.RepPtr (IR.mkSeqCore IR.RepPtr (IR.CVar tVar) (IR.CVar rVar)) (IR.CVar sVar)))
          ),
          ( "let r = wide ... in let t1 = other in let t2 = t1 in let s = seq t2 r in s",
            \otherExpr wCall ->
              IR.CLet
                rVar
                IR.RepPtr
                wCall
                ( IR.CLet
                    tVar
                    IR.RepPtr
                    otherExpr
                    (IR.CLet t2Var IR.RepPtr (IR.CVar tVar) (IR.CLet sVar IR.RepPtr (IR.mkSeqCore IR.RepPtr (IR.CVar t2Var) (IR.CVar rVar)) (IR.CVar sVar)))
                )
          )
        ]
  forM_ preDemandShapes $ \(desc, buildPreSeq) -> do
    -- (a) Raw unoptimized Core (850 <-> 851)
    let nName = T.XName 850 "rawPreSeq5"
        wName = T.XName 851 "rawPreSeq11"
        np = mkParams 860 5
        wp = mkParams 880 11
        n0 = IR.CVar (T.XName 860 "p")
        n1 = IR.CVar (T.XName 861 "p")
        w0 = IR.CVar (T.XName 880 "p")
        wideCall = IR.mkApp (IR.CVar wName) (IR.mkApp (IR.CPrim T.PSubInt) [n0, IR.CInt 1] : map IR.CVar (take 10 (drop 1 (cycle np))))
        narrowCall = IR.mkApp (IR.CVar nName) (IR.mkApp (IR.CPrim T.PSubInt) [w0, IR.CInt 1] : map IR.CVar (take 4 (drop 1 wp)))
        preSeqExpr = buildPreSeq n1 wideCall
        narrowBody = IR.mkApp (IR.CPrim T.PIfThenElse) [IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, n0], preSeqExpr, n0]
        wideBody = IR.mkApp (IR.CPrim T.PIfThenElse) [IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, w0], narrowCall, w0]
        rawFs = M.fromList IR.compareXName [(nName, mkWorker np narrowBody []), (wName, mkWorker wp wideBody [])]
        rawPad = W.tailPadding IS.empty rawFs
    assert ("raw pre-demand (" ++ desc ++ ") pads narrow worker by +6") (IM.toList rawPad == [(850, 6)])
    let info = Closure.UnitInfo IM.empty (A.letBodyDemands rawFs) M.empty IM.empty IM.empty rawPad
        ctx = Closure.Context rawFs IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry False) WW.emptyCodegenFacts info
        decls = Lower.declarations ctx []
        Closure.Job jName jArgs jEnter = Lower.tailWorkerJob ctx 6 (nName, mkWorker np narrowBody [])
        Closure.Job wJName wJArgs wJEnter = Lower.workerJob ctx (wName, mkWorker wp wideBody [])
    (narrowTail, _) <- checked (Closure.entryFunction jName False jArgs [LGc] jEnter Closure.initial)
    (wideFn, _) <- checked (Closure.entryFunction wJName False wJArgs [LGc] wJEnter Closure.initial)
    checked (NCG.validate decls narrowTail)
    checked (NCG.validate decls wideFn)
    assert ("raw pre-demand (" ++ desc ++ ") forces 2nd param (LReg 1) strictly before fusible 11-arg call to 851") $
      hasPreForceAndFusibleTail "mlf.worker.851" narrowTail
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      (t1, c1, _) <- hasArm64Tail abi "mlf.worker.851" narrowTail
      (t2, c2, _) <- hasArm64Tail abi "mlf.worker.850.tail" wideFn
      assert ("raw pre-demand (" ++ desc ++ ") Arm64 emits bidirectional ABTail with zero ABL") (t1 && not c1 && t2 && not c2)
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      (t1, c1, _) <- hasX64Tail cc "mlf.worker.851" narrowTail
      (t2, c2, _) <- hasX64Tail cc "mlf.worker.850.tail" wideFn
      assert ("raw pre-demand (" ++ desc ++ ") X86_64 emits bidirectional XJmpSym with zero XCallSym") (t1 && not c1 && t2 && not c2)

    -- (b) Full PreparedNativeUnit (700 <-> 701) through W.plan -> Lower.streamNative -> 4 ABIs
    let unit = mkCycleUnit $ \_ wCall -> buildPreSeq otherVar wCall
    W.WorkerPlan _ locals _ _ _ _ _ <- checked (W.plan unit)
    assert ("full pre-demand (" ++ desc ++ ") pads narrow worker by +6") (IM.toList (W.tailPadding IS.empty locals) == [(700, 6)])
    fns <- lowerAndVerify unit
    narrowTailFull <- findFn "mlf.worker.700.tail" fns
    wideFnFull <- findFn "mlf.worker.701" fns
    assert ("full pre-demand (" ++ desc ++ ") forces 2nd param (LReg 1) strictly before tail transfer to 701") $
      hasPreForceAndFusibleTail "mlf.worker.701" narrowTailFull
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      (t1, c1, _) <- hasArm64Tail abi "mlf.worker.701" narrowTailFull
      (t2, c2, _) <- hasArm64Tail abi "mlf.worker.700.tail" wideFnFull
      assert ("full pre-demand (" ++ desc ++ ") Arm64 emits bidirectional ABTail with zero ABL") (t1 && not c1 && t2 && not c2)
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      (t1, c1, _) <- hasX64Tail cc "mlf.worker.701" narrowTailFull
      (t2, c2, _) <- hasX64Tail cc "mlf.worker.700.tail" wideFnFull
      assert ("full pre-demand (" ++ desc ++ ") X86_64 emits bidirectional XJmpSym with zero XCallSym") (t1 && not c1 && t2 && not c2)

  -- Stratified negative & strict-evaluation-order checks through PreparedNativeUnit -> 4 ABIs:
  -- (A) Non-value-returning shapes (`addInt r 1`, `42`, `Just r`): MUST receive ZERO padding,
  --     NO `.tail` symbol, and preserve non-tail LCall + ordered post-call work across all 4 ABIs.
  -- (B) Value-returning post-demand shapes with unknown `other`: `Workers.tailEdges` uses pure
  --     sound return-value flow over-approximation (never missing path-sensitive `known` tail calls
  --     like P1-1B), while strict `Lower.hs` `tailReturnForward` MUST reject them and preserve
  --     non-tail LCall + ordered post-call `mlf.force(other)` + 4-ABI `ABL`/`XCallSym`.
  let findIndices pred xs = [i | (i, x) <- zip [0 :: Int ..] xs, pred x]
      occursAfter predA predB xs =
        case (findIndices predA xs, findIndices predB xs) of
          (a : _, bs@(_ : _)) -> any (> a) bs
          _ -> False
      hasLowCall targetSym (LowFunction _ _ _ _ blocks) =
        any (\blk -> case blk of LowBlock _ _ ops _ -> any (\op -> case op of LCall _ (LSymbol s) _ -> H.unpack s == targetSym; _ -> False) ops) blocks
      hasOrderedLowAdd targetSym (LowFunction _ _ _ _ blocks) =
        any
          ( \blk -> case blk of
              LowBlock _ _ ops _ ->
                let indexed = zip [0 :: Int ..] ops
                 in any
                      ( \(i, op) -> case op of
                          LCall [(resReg, LGc)] (LSymbol s) _ ->
                            H.unpack s == targetSym
                              && any
                                ( \(j, op2) ->
                                    j > i && case op2 of
                                      LCall _ (LSymbol s2) [(LGc, LReg r2), (LGc, LImm 3)] ->
                                        H.unpack s2 == "mlf_add_int" && r2 == resReg
                                      _ -> False
                                )
                                indexed
                          _ -> False
                      )
                      indexed
          )
          blocks
      hasOrderedLowConstruct targetSym (LowFunction _ _ _ _ blocks) =
        any
          ( \blk -> case blk of
              LowBlock _ _ ops term ->
                let indexed = zip [0 :: Int ..] ops
                 in any
                      ( \(i, op) -> case op of
                          LCall [(resReg, LGc)] (LSymbol s) _ ->
                            H.unpack s == targetSym
                              && ( any
                                     ( \(j, op2) ->
                                         j > i && case op2 of
                                           LCall _ (LSymbol s2) [(LI64, LImm 17), (LGc, LReg r2)] ->
                                             H.unpack s2 == "mlf.construct.1" && r2 == resReg
                                           _ -> False
                                     )
                                     indexed
                                     || case term of
                                       LTail (LSymbol s2) [(LI64, LImm 17), (LGc, LReg r2)] ->
                                         H.unpack s2 == "mlf.construct.1" && r2 == resReg
                                       _ -> False
                                 )
                          _ -> False
                      )
                      indexed
          )
          blocks
      hasOrderedLowPostForce targetSym (LowFunction _ _ _ _ blocks) =
        any
          ( \blk -> case blk of
              LowBlock _ _ ops (LRet [LReg retReg]) ->
                let indexed = zip [0 :: Int ..] ops
                 in any
                      ( \(i, op) -> case op of
                          LCall [(resReg, LGc)] (LSymbol s) _ ->
                            H.unpack s == targetSym
                              && resReg == retReg
                              && any
                                ( \(j, op2) ->
                                    j > i && case op2 of
                                      LCall _ (LSymbol s2) [(LGc, LReg 1)] -> H.unpack s2 == "mlf.force"
                                      _ -> False
                                )
                                indexed
                          _ -> False
                      )
                      indexed
              _ -> False
          )
          blocks
      hasOrderedLowRetImm targetSym val (LowFunction _ _ _ _ blocks) =
        any
          ( \blk -> case blk of
              LowBlock _ _ ops (LRet [LImm k]) ->
                k == val && any (\op -> case op of LCall _ (LSymbol s) _ -> H.unpack s == targetSym; _ -> False) ops
              _ -> False
          )
          blocks
      isArm64Call sym i = case i of Arm64Phys.ABL s -> H.unpack s == sym; _ -> False
      isX64Call sym i = case i of X64Phys.XCallSym s -> H.unpack s == sym; _ -> False
      nonValueReturnNegatives =
        [ ( "let r = wide ... in addInt r 1",
            \_ wideCall -> IR.CLet rVar IR.RepPtr wideCall (IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar rVar, IR.CInt 1]),
            hasOrderedLowAdd "mlf.worker.701",
            occursAfter (isArm64Call "mlf.worker.701") (isArm64Call "mlf_add_int"),
            occursAfter (isX64Call "mlf.worker.701") (isX64Call "mlf_add_int")
          ),
          ( "case wide ... of r -> Just r",
            \_ wideCall ->
              IR.CCase
                wideCall
                T.Nothing
                IR.RepPtr
                [IR.CoreAlt (T.XDefaultPattern (T.Just rVar)) (IR.CApp (IR.CCon "Just") (IR.CVar rVar))],
            hasOrderedLowConstruct "mlf.worker.701",
            occursAfter (isArm64Call "mlf.worker.701") (\i -> case i of Arm64Phys.ABL s -> H.unpack s == "mlf.construct.1"; Arm64Phys.ABTail s -> H.unpack s == "mlf.construct.1"; _ -> False),
            occursAfter (isX64Call "mlf.worker.701") (\i -> case i of X64Phys.XCallSym s -> H.unpack s == "mlf.construct.1"; X64Phys.XJmpSym s -> H.unpack s == "mlf.construct.1"; _ -> False)
          ),
          ( "case wide ... of _ -> 42",
            \_ wideCall -> IR.CCase wideCall T.Nothing IR.RepPtr [IR.CoreAlt (T.XDefaultPattern T.Nothing) (IR.CInt 42)],
            hasOrderedLowRetImm "mlf.worker.701" 85,
            occursAfter (isArm64Call "mlf.worker.701") (\i -> case i of Arm64Phys.AMovZ _ 85 0 -> True; _ -> False),
            occursAfter (isX64Call "mlf.worker.701") (\i -> case i of X64Phys.XMovImm32 _ 85 -> True; _ -> False)
          )
        ]
      strictEvalOrderShapes =
        [ ( "let r = wide ... in seq r (seq other r)",
            \_ wideCall ->
              IR.CLet
                rVar
                IR.RepPtr
                wideCall
                (IR.mkSeqCore IR.RepPtr (IR.CVar rVar) (IR.mkSeqCore IR.RepPtr otherVar (IR.CVar rVar)))
          ),
          ( "let r = wide ... in let s = seq other r in seq r s",
            \_ wideCall ->
              IR.CLet
                rVar
                IR.RepPtr
                wideCall
                (IR.CLet sVar IR.RepPtr (IR.mkSeqCore IR.RepPtr otherVar (IR.CVar rVar)) (IR.mkSeqCore IR.RepPtr (IR.CVar rVar) (IR.CVar sVar)))
          ),
          ( "case wide ... of r -> seq other r",
            \_ wideCall ->
              IR.CCase
                wideCall
                T.Nothing
                IR.RepPtr
                [IR.CoreAlt (T.XDefaultPattern (T.Just rVar)) (IR.mkSeqCore IR.RepPtr otherVar (IR.CVar rVar))]
          ),
          ( "case wide ... of r -> let s = seq other r in s",
            \_ wideCall ->
              IR.CCase
                wideCall
                T.Nothing
                IR.RepPtr
                [IR.CoreAlt (T.XDefaultPattern (T.Just rVar)) (IR.CLet sVar IR.RepPtr (IR.mkSeqCore IR.RepPtr otherVar (IR.CVar rVar)) (IR.CVar sVar))]
          )
        ]
  forM_ nonValueReturnNegatives $ \(desc, builder, checkLowWork, checkArm64Work, checkX64Work) -> do
    let unit = mkCycleUnit builder
    W.WorkerPlan _ locals _ _ _ _ _ <- checked (W.plan unit)
    assert (desc ++ ": non-value-returning work receives zero padding") (IM.null (W.tailPadding IS.empty locals))
    fns <- lowerAndVerify unit
    assert (desc ++ ": no .tail symbol emitted") (all (\(LowFunction n _ _ _ _) -> H.unpack n /= "mlf.worker.700.tail") fns)
    narrowFn <- findFn "mlf.worker.700" fns
    assert (desc ++ ": LowIR keeps LCall to wide, no LTail, and preserves post-call work") $
      hasLowCall "mlf.worker.701" narrowFn && not (hasLowTail "mlf.worker.701" narrowFn) && checkLowWork narrowFn
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      (isTail, isCall, aInsts) <- hasArm64Tail abi "mlf.worker.701" narrowFn
      assert (desc ++ ": Arm64 keeps ABL (not ABTail) and post-call work") (not isTail && isCall && checkArm64Work aInsts)
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      (isTail, isCall, xInsts) <- hasX64Tail cc "mlf.worker.701" narrowFn
      assert (desc ++ ": X86_64 keeps XCallSym (not XJmpSym) and post-call work") (not isTail && isCall && checkX64Work xInsts)

  forM_ strictEvalOrderShapes $ \(desc, builder) -> do
    let exprSample = builder (IR.CVar (T.XName 710 "p")) (IR.CInt 1)
    assert (desc ++ ": strict Lower tailReturnForward refuses to drop post-call demand") $
      case W.tailReturnForward (\_ -> False) exprSample of
        T.Nothing -> True
        T.Just _ -> False
    let unit = mkCycleUnit builder
    W.WorkerPlan _ locals _ _ _ _ _ <- checked (W.plan unit)
    fns <- lowerAndVerify unit
    let narrowSym = if IM.member 700 (W.tailPadding IS.empty locals) then "mlf.worker.700.tail" else "mlf.worker.700"
    narrowBodyFn <- findFn narrowSym fns
    assert (desc ++ ": LowIR keeps non-tail LCall and ordered post-call mlf.force(other)") $
      hasLowCall "mlf.worker.701" narrowBodyFn
        && not (hasLowTail "mlf.worker.701" narrowBodyFn)
        && hasOrderedLowPostForce "mlf.worker.701" narrowBodyFn
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      (isTail, isCall, aInsts) <- hasArm64Tail abi "mlf.worker.701" narrowBodyFn
      assert (desc ++ ": Arm64 preserves ABL + post-call mlf.force.deferred") $
        not isTail && isCall && occursAfter (isArm64Call "mlf.worker.701") (isArm64Call "mlf.force.deferred") aInsts
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      (isTail, isCall, xInsts) <- hasX64Tail cc "mlf.worker.701" narrowBodyFn
      assert (desc ++ ": X86_64 preserves XCallSym + post-call mlf.force.deferred") $
        not isTail && isCall && occursAfter (isX64Call "mlf.worker.701") (isX64Call "mlf.force.deferred") xInsts

  -- Also verify `let r = wide ... in Just r` receives zero padding in raw Core
  do
    let nName = T.XName 855 "rawJust5"
        wName = T.XName 856 "rawJust11"
        np = mkParams 860 5
        wp = mkParams 880 11
        wideCall = call wName (take 11 (cycle np))
        narrowCall = call nName (take 5 wp)
        narrowBody = IR.CLet rVar IR.RepPtr wideCall (IR.CApp (IR.CCon "Just") (IR.CVar rVar))
        rawFs = M.fromList IR.compareXName [(nName, mkWorker np narrowBody []), (wName, mkWorker wp narrowCall [])]
    assert "raw let r = wide ... in Just r receives zero padding" (IM.null (W.tailPadding IS.empty rawFs))

  -- 8. O(n) time & O(1) C-stack stress tests under 2 MiB stack:
  --    (a) 5,000-let failing alias chain; (b) 5,000-let failing prefix + tail suffix;
  --    (c) 5,000-let succeeding alias chain; (d) P1-2 wide two-layer alias/seq chain (N=5000, both ti=r and ti=other).
  do
    let chainLen :: Int
        chainLen = 5000
        chainVar i = T.XName (fromIntegral (500000 + i)) "c"
        nName = T.XName 900 "chainNarrow5"
        wName = T.XName 901 "chainWide11"
        np = mkParams 910 5
        wp = mkParams 930 11
        wideCall = call wName (take 11 (cycle np))
        narrowCall = call nName (take 5 wp)
        mkStep i prevExpr
          | i `mod` 3 == 0 = IR.mkSeqCore IR.RepPtr prevExpr prevExpr
          | otherwise = prevExpr
        buildAliasChain startRhs endExpr =
          let step i acc = IR.CLet (chainVar i) IR.RepPtr (mkStep i (IR.CVar (chainVar (i - 1)))) acc
           in IR.CLet (chainVar 0) IR.RepPtr startRhs (foldr step endExpr [1 .. chainLen - 1])
        failingChain = buildAliasChain wideCall (IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar (chainVar (chainLen - 1)), IR.CInt 1])
    assert "5000-let failing alias chain reports exact skip count 4999 in one pass" $
      case W.tailReturnForwardStep (\_ -> False) failingChain of
        W.NoForward k -> k == fromIntegral (chainLen - 1)
        W.ForwardTo _ -> False
    let failFs = M.fromList IR.compareXName [(nName, mkWorker np failingChain []), (wName, mkWorker wp narrowCall [])]
    assert "5000-let failing alias chain produces zero padding in O(n)" (IM.null (W.tailPadding IS.empty failFs))
    -- Failing 5000-let prefix followed by a real tail-forwarding let at the end MUST still discover the tail edge!
    let finalVar = T.XName 599999 "finalR"
        succeedingTail = IR.CLet finalVar IR.RepPtr wideCall (IR.CVar finalVar)
        prefixThenTail = buildAliasChain (IR.CInt 1) succeedingTail
        succFs = M.fromList IR.compareXName [(nName, mkWorker np prefixThenTail []), (wName, mkWorker wp narrowCall [])]
        succPad = W.tailPadding IS.empty succFs
    assert "5000-let failing prefix does not overshoot and still forwards final tail let" $
      IM.toList succPad == [(900, 6)]
    let info = Closure.UnitInfo IM.empty (A.letBodyDemands succFs) M.empty IM.empty IM.empty succPad
        ctx = Closure.Context succFs IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry False) WW.emptyCodegenFacts info
        decls = Lower.declarations ctx []
        Closure.Job jName jArgs jEnter = Lower.tailWorkerJob ctx 6 (nName, mkWorker np prefixThenTail [])
    (loweredChain, _) <- checked (Closure.entryFunction jName False jArgs [LGc] jEnter Closure.initial)
    checked (NCG.validate decls loweredChain)
    assert "5000-let prefix + tail suffix lowers in O(n) with direct LTail" (hasLowTail "mlf.worker.901" loweredChain)
    -- 5000-let succeeding alias chain (c0 = wide ..., c1 = c0, ..., c4999) MUST succeed in O(n) and O(1) stack!
    let succeedingChain = buildAliasChain wideCall (IR.CVar (chainVar (chainLen - 1)))
        succChainFs = M.fromList IR.compareXName [(nName, mkWorker np succeedingChain []), (wName, mkWorker wp narrowCall [])]
    assert "5000-let succeeding alias chain pads narrow worker by +6 in O(n) under 2 MiB stack" $
      IM.toList (W.tailPadding IS.empty succChainFs) == [(900, 6)]
    -- P1-2: Wide two-layer alias/seq chain (N=5000):
    -- r = wide ...; t1 = target .. tN = target; a1 = seq t1 r; ai = seq ti a(i-1); return aN
    -- Tested with BOTH target = r (strict-forwardable) and target = other (lazy pre-demand), strictly O(N) & O(1) C stack!
    let tName i = T.XName (fromIntegral (600000 + i)) "t"
        aName i = T.XName (fromIntegral (610000 + i)) "a"
        rChain = T.XName 599998 "rWide"
        otherParam = IR.CVar (T.XName 911 "p")
        buildWideChain tRhs =
          let buildAs =
                foldr
                  ( \i acc ->
                      let prev = if i == 1 then IR.CVar rChain else IR.CVar (aName (i - 1))
                       in IR.CLet (aName i) IR.RepPtr (IR.mkSeqCore IR.RepPtr (IR.CVar (tName i)) prev) acc
                  )
                  (IR.CVar (aName chainLen))
                  [1 .. chainLen]
              buildTs =
                foldr (\i acc -> IR.CLet (tName i) IR.RepPtr tRhs acc) buildAs [1 .. chainLen]
           in IR.CLet rChain IR.RepPtr wideCall buildTs
        wideChainR = buildWideChain (IR.CVar rChain)
        wideChainOther = buildWideChain otherParam
        wideChainRFs = M.fromList IR.compareXName [(nName, mkWorker np wideChainR []), (wName, mkWorker wp narrowCall [])]
        wideChainOtherFs = M.fromList IR.compareXName [(nName, mkWorker np wideChainOther []), (wName, mkWorker wp narrowCall [])]
    assert "P1-2 N=5000 wide two-layer chain (ti = r) pads narrow by +6 in O(N) under 2 MiB stack" $
      IM.toList (W.tailPadding IS.empty wideChainRFs) == [(900, 6)]
    assert "P1-2 N=5000 wide two-layer chain (ti = other) pads narrow by +6 in O(N) under 2 MiB stack" $
      IM.toList (W.tailPadding IS.empty wideChainOtherFs) == [(900, 6)]

    -- R4 P1-1: 5,000 consecutive binderless IR.mkSeqCore layers (no ExitLet between layers)
    -- MUST NOT build a lazy base->base0->rest tail chain under 2 MiB stack!
    let deepSeqBody =
          foldr (\_ acc -> IR.mkSeqCore IR.RepPtr otherParam acc) wideCall [1 .. chainLen]
        deepSeqFs = M.fromList IR.compareXName [(nName, mkWorker np deepSeqBody []), (wName, mkWorker wp narrowCall [])]
    assert "R4 P1-1 5000 consecutive binderless mkSeqCore layers pad narrow by +6 under 2 MiB stack" $
      IM.toList (W.tailPadding IS.empty deepSeqFs) == [(900, 6)]
    -- Empty CJoinRec passes directly to body without lazy worklist wrapper
    let emptyJoinBody = IR.CJoinRec IR.JoinPure [] wideCall
        emptyJoinFs = M.fromList IR.compareXName [(nName, mkWorker np emptyJoinBody []), (wName, mkWorker wp narrowCall [])]
    assert "empty CJoinRec passes directly to body and pads narrow by +6" $
      IM.toList (W.tailPadding IS.empty emptyJoinFs) == [(900, 6)]

    -- R4 P1-2: N=2000 wide worker + N=2000 constructor arms each returning 1-arg partial application `wide xi`
    -- (MUST run in O(N) via precomputed arities IntMap and reject all partial apps with 0 padding),
    -- paired with a full N-arg saturated control (MUST record edge and pad caller by N-2).
    let wideArity :: Int
        wideArity = 2000
        pCallerName = T.XName 960 "partialCaller"
        pWideName = T.XName 961 "wide2000"
        pCallerParams = mkParams 962 2
        pWideParams = mkParams 700000 (fromIntegral wideArity)
        pScrut = IR.CVar (T.XName 962 "p")
        mkPartialAlt i =
          let field = T.XName (fromIntegral (710000 + i)) "x"
           in IR.CoreAlt
                (T.XConstructorPattern (H.literal ("Arm" ++ show i)) [T.Just field])
                (IR.CApp (IR.CVar pWideName) (IR.CVar field))
        partialCaseBody =
          IR.CCase pScrut T.Nothing IR.RepPtr [mkPartialAlt i | i <- [0 .. wideArity - 1]]
        wideBackBody = call pCallerName (take 2 pWideParams)
        partialFs =
          M.fromList
            IR.compareXName
            [ (pCallerName, mkWorker pCallerParams partialCaseBody []),
              (pWideName, mkWorker pWideParams wideBackBody [])
            ]
        partialArities = W.workerArities partialFs
    assert "R4 P1-2 2000 partial applications to 2000-arg wide worker produce zero edges and zero padding in O(N)" $
      null (W.tailEdges IS.empty partialArities 960 partialCaseBody)
        && IM.null (W.tailPadding IS.empty partialFs)
    let satCallBody = call pWideName (take wideArity (cycle pCallerParams))
        satFs =
          M.fromList
            IR.compareXName
            [ (pCallerName, mkWorker pCallerParams satCallBody []),
              (pWideName, mkWorker pWideParams wideBackBody [])
            ]
        satArities = W.workerArities satFs
    assert "R4 P1-2 saturated 2000-arg control records edge and pads caller by 1998" $
      W.tailEdges IS.empty satArities 960 satCallBody == [961]
        && IM.toList (W.tailPadding IS.empty satFs) == [(960, fromIntegral (wideArity - 2))]
