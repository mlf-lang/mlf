{-# LANGUAGE OverloadedStrings #-}

module NativePrepare (run, main) where

import qualified Bootstrap.CrateCodegen as Cache
import qualified Bootstrap.Host as Host
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Build as B
import qualified Bootstrap.LLVM.Codegen as C
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.Demand as D
import qualified Bootstrap.LLVM.Library as Lib
import qualified Bootstrap.LLVM.ScalarHint as SH
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG as NCG
import qualified Bootstrap.NCG.Arm64.Alloc as Arm64Alloc
import qualified Bootstrap.NCG.Arm64.Fixup as Arm64Fixup
import qualified Bootstrap.NCG.Arm64.Frame as Arm64Frame
import qualified Bootstrap.NCG.Arm64.Lower as Arm64Lower
import qualified Bootstrap.NCG.Arm64.Physical as Arm64Phys
import qualified Bootstrap.NCG.Arm64.Profile as Arm64Profile
import qualified Bootstrap.NCG.Arm64.Select as Arm64Select
import qualified Bootstrap.NCG.Machine as Arm64Machine
import qualified Bootstrap.NCG.MachineVerify as ArmVerify
import qualified Bootstrap.NCG.StackMap as SM
import qualified Bootstrap.NCG.X86_64.Alloc as X64Alloc
import qualified Bootstrap.NCG.X86_64.Fixup as X64Fixup
import qualified Bootstrap.NCG.X86_64.Frame as X64Frame
import qualified Bootstrap.NCG.X86_64.Lower as X64Lower
import qualified Bootstrap.NCG.X86_64.Machine as X64Machine
import qualified Bootstrap.NCG.X86_64.MachineVerify as X64Verify
import qualified Bootstrap.NCG.X86_64.Physical as X64Phys
import qualified Bootstrap.NCG.X86_64.Profile as X64Profile
import qualified Bootstrap.NCG.X86_64.Select as X64Select
import qualified Bootstrap.Native.Builder as Build
import qualified Bootstrap.Native.Case as Case
import qualified Bootstrap.Native.Closure as Closure
import qualified Bootstrap.Native.Helpers as NativeHelpers
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Lower as Lower
import qualified Bootstrap.Native.Prepare as N
import Bootstrap.Native.Runtime (Signature (..), runtimeSignature)
import qualified Bootstrap.Native.Specialize as Specialize
import Bootstrap.Native.Verify (verifyLow, verifyLowWithPolicy)
import qualified Bootstrap.Native.Verify as Verify
import qualified Bootstrap.Native.Workers as W
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as Std
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Checked as Checked
import Control.Exception (SomeException, bracket, evaluate, try)
import Control.Monad (forM_, unless)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.List (foldl', isInfixOf, isPrefixOf)
import qualified MLF.Host.Base as H
import qualified MLF.Primitive as P
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.IO (hClose, openBinaryTempFile)

checked :: T.Either H.String a -> IO a
checked (T.Right result) = pure result
checked (T.Left err) = fail (H.unpack err)

expectError :: T.Either H.String a -> IO String
expectError (T.Left err) = pure (H.unpack err)
expectError (T.Right _) = fail "a rejected input was accepted"

text :: [H.String] -> String
text = concatMap H.unpack

contract (chunks, workers, uses) =
  ( text chunks,
    [(C.directExportSlot w, C.directExportArity w, C.directExportStrictOrder w) | w <- workers],
    map H.unpack (S.toList uses)
  )

checkHelperPaths :: (LowFunction -> IO ()) -> LowFunction -> IO ()
checkHelperPaths verify rawFn =
  forM_ [NCG.helperInput rawFn, NCG.specializedInput (Specialize.specialize rawFn)] (checkInput verify)

checkInput :: (LowFunction -> IO ()) -> SM.Input -> IO ()
checkInput verify input = do
  verify (SM.inputFunction input)
  _ <- checked (Arm64Lower.lowerInput Arm64Frame.DarwinArm64ABI ArmVerify.OptInPublicPair input)
  _ <- checked (Arm64Lower.lowerInput Arm64Frame.LinuxAAPCS64 ArmVerify.OptInPublicPair input)
  _ <- checked (X64Lower.lowerInput X64Phys.ABISysV64 (X64Verify.StrictReturns (const T.Nothing)) input)
  _ <- checked (X64Lower.lowerInput X64Phys.ABIWin64 (X64Verify.StrictReturns (const T.Nothing)) input)
  pure ()

assert :: String -> Bool -> IO ()
assert label value = unless value (fail label)

main :: IO ()
main = run

caseSwitches :: IO ()
caseSwitches = do
  let runCase plan tags width hasDefault expectedMask expectedKeys = do
        let layouts = M.fromList Std.compareInt [(tag, (42, width, plan)) | tag <- tags]
            arms = zip tags [10 ..]
            block i = Build.begin i [] >> Build.close (LRet [])
            body [value] = do
              used <- Case.dispatch layouts value hasDefault 9 arms
              if used then block 9 else pure ()
              mapM_ (block . snd) arms
            body _ = Build.failure "expected one argument"
        (fn@(LowFunction _ _ _ _ blocks), ()) <- checked (Build.function "cases" False [LGc] [] body ())
        checked (verifyLow runtimeSignature fn)
        let masks = [() | LowBlock _ _ ops _ <- blocks, LBin _ LI64 LAnd _ (LImm 4095) <- ops]
            switches = [map fst rows | LowBlock _ _ _ (LSwitch _ _ rows _) <- blocks]
        assert "case masks only complete injective families" ((not . null) masks == expectedMask)
        assert "case switches preserve explicit defaults and tag order" (switches == [expectedKeys])
      tags = [4097, 8194, 12291]
  runCase B.HeapCases tags 3 False True [2, 3]
  runCase B.ImmediateCases tags 3 False True [20, 28]
  runCase (B.NullaryAndHeap 99) (99 : tags) 4 False True [2, 3]
  runCase B.HeapCases tags 4 True False tags
  runCase B.HeapCases tags 3 True False tags
  -- The implicit destination participates in the injectivity check.
  runCase B.HeapCases [4097, 8193, 12291] 3 False False [8193, 12291]
  runCase B.HeapCases [4097, 8194, 12290] 3 False False [8194, 12290]
  runCase B.ImmediateCases [4097, 4609, 12291] 3 False False [36876, 98332]

run :: IO ()
run = do
  caseSwitches
  callbackKeys
  callbackCache
  doublePrimitives
  doubleArrayWorkers
  directArrayOperands
  byteArrayRuns
  readyIOWorkers
  doubleTailWorkers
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
  assert
    "all nominal references are checked in name order"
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
      directRows m =
        [ (H.unpack (B.directWorkerSymbol dw), B.directWorkerArity dw, B.directWorkerStrictOrder dw)
        | (_, dw) <- IM.toList m
        ]
      expectedCall = [(H.unpack symbol, 1, [0])]
  assert
    "fused value and IO plans retain their respective entry modes"
    (isFused fusedValue == Just False && isFused fusedAction == Just True)
  assert "fused entry emission agrees with its checked wrapper"
    =<< ((== text fused) . text <$> checked (LLVM.emitCheckedChunks False pureChecked))
  assert "fused IO emission agrees with its checked wrapper"
    =<< ((== text fusedIO) . text <$> checked (LLVM.emitCheckedChunks True ioChecked))
  case entry plainPlan of
    N.LibraryEntry sym 0 1 [] [(0, [1])] [(0, _)] ->
      assert "provider prefix" (H.unpack sym == prefix 'a')
    _ -> fail "missing single-export envelope or direct worker candidate"
  case (entry factoryPlan, binds factoryPlan) of
    (N.LibraryEntry sym 1 1 [0] [(0, [])] [(0, _)], N.NativeBindings slots _ directMap _) ->
      assert
        "factory keeps its import index and remapped direct worker"
        ( H.unpack sym == prefix 'b'
            && map snd (IM.toList slots) == [0]
            && map fst (IM.toList slots) == map fst (IM.toList directMap)
            && directRows directMap == expectedCall
        )
    _ -> fail "factory failed to unwrap its physical import binder"
  case (entry rootPlan, binds rootPlan) of
    (N.RootEntry True [getter] [] [] [(providerName, 0)], N.NativeBindings _ _ directMap _) ->
      assert
        "saturated root uses its canonical getter and direct import"
        (map H.unpack [getter, providerName] == replicate 2 (prefix 'a') && directRows directMap == expectedCall)
    _ -> fail "zero-arity import escaped root preparation"
  case (entry mixedPlan, binds mixedPlan) of
    (N.RootEntry True [getter] [initializer] [(stub, 1)] [(providerName, 0)], N.NativeBindings _ factories _ pairs) ->
      assert
        "factory imports retain order, fallback slot and initializer"
        ( map H.unpack [getter, initializer, stub, providerName]
            == [prefix 'a', prefix 'c', H.unpack symbol, prefix 'a']
            && [(H.unpack name, arity) | (_, (name, arity)) <- IM.toList factories] == [(prefix 'c', 1)]
            && map fst (IM.toList factories) == map fst (IM.toList pairs)
            && map snd (IM.toList pairs) == [[(0, 0)]]
        )
    _ -> fail "mixed root lost getter, initializer or fallback"
  let (plainBody, exported, references) = contract plain
      (factoryBodyText, factoryExports, factoryReferences) = contract factoryLib
  assert
    "ordinary library confirms one strict direct export"
    (exported == [(0, 1, [0])] && null references)
  assert
    "factory confirms the imported symbol and strict demand order"
    (factoryExports == exported && factoryReferences == ["declare dso_local ptr " ++ H.unpack symbol ++ "(ptr)"])
  replayPlain <- checked (Lib.emitPreparedLibrary plainPlan)
  replayFactory <- checked (Lib.emitPreparedLibrary factoryPlan)
  replayRoot <- checked (Lib.emitPreparedRoot rootPlan)
  replayMixed <- checked (Lib.emitPreparedRoot mixedPlan)
  assert
    "prepared emission retains all bytes, exports and references"
    ( contract replayPlain == (plainBody, exported, references)
        && contract replayFactory == (factoryBodyText, factoryExports, factoryReferences)
        && text replayRoot == text plainRoot
        && text replayMixed == text mixedRoot
    )
  badLibPlan <- expectError (prepareLib invalid)
  badRootPlan <- expectError (prepareRoot (selected ++ selected) [] M.empty consumer)
  assert
    "preparation preserves validation before emission"
    ( badFused == "program must have type IO a to run"
        && badLib == "native crate export product type mismatch"
        && badLibPlan == badLib
        && badRoot == "duplicate native crate import"
        && badRootPlan == badRoot
    )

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
        assert
          "native wrapper slots and strict prefix agree with LLVM"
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
  assert
    "strict evaluation follows demand order across parameters and captures"
    (W.order internal == [2, 0, 1])
  let extra = T.XName 4 "extra"
      wide demands = A.WorkerFunction [f, g, extra] (IR.CVar x) [x] S.empty (A.EntryDemand demands True)
  assert
    "long demand schedules preserve the same capture offsets"
    (W.order (wide [extra, x, g, f]) == [3, 0, 2, 1])
  assert
    "a demand outside the worker signature invalidates the whole prefix"
    (null (W.order (wide [x, T.XName 5 "absent"])))
  checkSharedRoots
  checkDirectCalls
  checkStrictConstructors
  checkCaseLayouts
  checkTailPadding
  checkWaveB1Invariants
  checkWaveB2aInvariants
  checkWaveB2bShrinkWrap
  checkIsolatedLeafLift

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
              [H.unpack name | LCall _ (LSymbol name) _ <- insts]
                ++ case end of LTail (LSymbol name) _ -> [H.unpack name]; _ -> []
        pure
          ( [(H.unpack name, concatMap targets blocks) | LowFunction name _ _ _ blocks <- fs],
            [(H.unpack name, ar) | (name, ar) <- refs]
          )
      expected = [("@provider_w_0", 1)]
      bodyCalls fs = concat [calls | (name, calls) <- fs, name == "mlf.unit.body"]
  (later, delayedRefs) <- lower execute IM.empty 1 (IR.CApp (IR.CPrim T.PIOReturn) unary)
  assert
    "a delayed direct call lives in its callback"
    ( delayedRefs == expected
        && "provider_w_0" `notElem` bodyCalls later
        && any (elem "provider_w_0" . snd) later
    )
  (over, overRefs) <- lower execute IM.empty 1 (IR.CApp unary (IR.CInt 5))
  assert
    "apply only the surplus argument to the returned closure"
    ( overRefs == expected
        && filter (`elem` ["provider_w_0", "mlf.apply.1"]) (bodyCalls over)
          == ["provider_w_0", "mlf.apply.1"]
    )
  (under, underRefs) <- lower library (IM.singleton 1 0) 2 unary
  assert
    "a partial application uses the imported closure"
    (null underRefs && "mlf.apply.1" `elem` bodyCalls under)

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
      apply head = IR.mkApp head [x, y, z]
      raw = apply (IR.CCon ctor)
      tags = M.singleton ctor (17, 3)
      table = CF.fromFrontendMetadata tags [(ctor, bits, "wrapper")] []
      facts = WW.CodegenFacts table (IM.singleton 9 (ctor, bits)) IM.empty
      slots = IM.fromList [(1, 0), (2, 1), (3, 2), (9, 3)]
      bindings = N.NativeBindings slots IM.empty IM.empty IM.empty
      entry = N.LibraryEntry "consumer" 4 1 [0, 1, 2, 3] [(0, [])] []
      lower term = do
        let body = N.prepareBody term tags [] facts bindings
            collect _ acc fn = T.Right (fn : acc)
        Lower.Lowered fs _ _ _ <- checked (Lower.foldNative collect [] (N.PreparedNativeUnit body entry))
        pure
          [ (H.unpack name, concat [insts | LowBlock _ _ insts _ <- blocks])
          | LowFunction name False _ _ blocks <- fs
          ]
      bodyCode fs = concat [insts | ("mlf.unit.body", insts) <- fs]
      calls code = [H.unpack target | LCall _ (LSymbol target) _ <- code]
      stored code = do
        let imported = [(offset, reg) | LLoad reg LGc (LSymbol _) offset <- code]
            forced =
              [ (arg, result) | LCall [(result, LGc)] (LSymbol target) [(LGc, LReg arg)] <- code, H.unpack target == "mlf.force"
              ]
            constructed =
              [ [r0, r1, r2]
              | LCall _ (LSymbol target) [(LI64, LImm 17), (LGc, LReg r0), (LGc, LReg r1), (LGc, LReg r2)] <- code,
                H.unpack target == "mlf.construct.3"
              ]
        case (lookup 8 imported, lookup 16 imported, lookup 24 imported, forced) of
          (Just a, Just b, Just c, [(a', left), (c', right)]) ->
            assert
              "strict fields keep ordered WHNF values and the lazy field keeps its original pointer"
              (a == a' && c == c' && constructed == [[left, b, right]])
          _ -> fail "expected exactly two field demands"
  forM_ [raw, apply wrapper, IR.mkApp (IR.CPrim T.PSeq) [x, raw]] $ \term ->
    lower term >>= stored . bodyCode
  lazy <- lower (IR.CApp (IR.CPrim T.PIOReturn) raw)
  assert
    "suspended constructor fields cannot force in their enclosing body"
    ("mlf.force" `notElem` calls (bodyCode lazy))
  case [code | (_, code) <- lazy, "mlf.construct.3" `elem` calls code] of
    [callback] -> stored callback
    _ -> fail "expected a single constructor callback"
  let field = T.XName 61 "field"
      project i expr =
        IR.CCase
          x
          T.Nothing
          IR.RepPtr
          [IR.CoreAlt (T.XConstructorPattern ctor [if i == j then T.Just field else T.Nothing | j <- [0 .. 2]]) expr]
      forces = length . filter (== "mlf.force") . calls
      suspended = IR.CApp (IR.CPrim T.PIOReturn) (IR.mkApp (IR.CPrim T.PQuotInt) [IR.CVar field, y])
  forM_ [(0, 1), (1, 2), (2, 1)] $ \(index, count) -> do
    projected <- lower (project index (IR.CVar field))
    assert "field strictness applies to the matching position only" (forces (bodyCode projected) == count)
    callback <- lower (project index suspended)
    assert
      "a thunk retains WHNF information only for captured evaluated fields"
      (forces (bodyCode callback) == 1 && sum [forces ops | (name, ops) <- callback, take 13 name == "mlf.callback."] == count)
  unused <- lower (project 1 (IR.CInt 100))
  assert
    "unused named fields keep the scrutinee demand but require no load"
    (forces (bodyCode unused) == 1 && null [r | LLoad r LGc (LReg _) _ <- bodyCode unused])
  partial <- lower (IR.mkApp wrapper [x, y])
  assert
    "a partial strict wrapper is a normal closure application"
    ("mlf.apply.2" `elem` calls (bodyCode partial))
  -- The public prefix includes strict wrapper facts even when the private
  -- entry cannot see the constructor hidden behind an imported closure.
  let name = T.XName 10 "makeRecord"
      target = IR.mkApp wrapper [z, y, x]
      rhs = foldr (\n -> IR.CLam n IR.RepPtr) target [n | IR.CVar n <- [x, y, z]]
      term = IR.CLet name IR.RepPtr rhs (IR.CVar name)
      inputs = N.NativeBindings (IM.singleton 9 0) IM.empty IM.empty IM.empty
      body = N.prepareBody term tags [] facts inputs
      published = N.LibraryEntry "provider" 1 1 [0] [(0, [])] [(0, name)]
  W.WorkerPlan _ _ _ _ _ metadata _ <- checked (W.plan (N.PreparedNativeUnit body published))
  assert
    "published prefix preserves wrapper order and skips the lazy field"
    (map C.directExportStrictOrder metadata == [[2, 0]])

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
      worker =
        A.WorkerFunction
          [arg, next]
          (IR.CVar local)
          [top, local]
          S.empty
          (A.EntryDemand [arg, top, next] True)
      body = IR.CLam arg IR.RepPtr (IR.CLet local IR.RepPtr (IR.CVar arg) (IR.CVar local))
      expr =
        IR.CLetRec [(top, IR.RepPtr, IR.CInt 3)] $
          IR.CLet unused IR.RepPtr (IR.CInt 4) (IR.CLet f IR.RepPtr body (IR.CVar f))
      roots = W.sharedRoots expr (M.singleton g worker)
      projected = W.localWorker roots worker
  assert "only outer bindings captured by a worker get static root slots" (IM.toList roots == [(1, 0)])
  assert
    "the invocation's captured value keeps its own private slot"
    (map IR.xNameId (A.captures projected) == [2])
  assert
    "a possibly failing static thunk terminates the force prefix"
    (W.order projected == [1] && not (A.demandComplete (A.entrySummary projected)))
  assert
    "a branch-local binding cannot become a static root"
    (IM.size (W.sharedRoots body (M.singleton g worker)) == 0)

-- Check pre-specialization LowIR. Retain a failure edge unless the
-- declaration proves exhaustiveness or the program supplies a default.
checkCaseLayouts :: IO ()
checkCaseLayouts = do
  let x = T.XName 1 "import"
      y = T.XName 2 "field"
      bindings = N.NativeBindings (IM.singleton 1 0) IM.empty IM.empty IM.empty
      entry = N.LibraryEntry "consumer" 1 1 [0] [(0, [])] []
      lower sizes groups selected def = do
        let records = zip (map (H.literal . show) [1 :: Int ..]) sizes
            tags = M.fromList H.v_compareString [(n, (k, fromIntegral sz)) | (k, (n, sz)) <- zip [1 ..] records]
            names indices = [fst (records !! i) | i <- indices]
            arm (n, sz) = IR.CoreAlt (T.XConstructorPattern n fields) term
              where
                fields = if sz == 0 then [] else replicate (sz - 1) T.Nothing ++ [T.Just y]
                term = if sz == 0 then IR.CInt 7 else IR.CVar y
            fallback = [IR.CoreAlt (T.XDefaultPattern T.Nothing) (IR.CInt 8) | def]
            term = IR.CCase (IR.CVar x) T.Nothing IR.RepPtr (map (arm . (records !!)) selected ++ fallback)
            body = N.prepareBody term tags (map names groups) WW.emptyCodegenFacts bindings
            collect _ acc fn = T.Right (fn : acc)
        Lower.Lowered fs _ _ _ <- checked (Lower.foldNative collect [] (N.PreparedNativeUnit body entry))
        let code =
              concat
                [ ops | LowFunction n _ _ _ blocks <- fs, H.unpack n == "mlf.unit.body", LowBlock _ _ ops _ <- blocks
                ]
            calls = [H.unpack n | LCall _ (LSymbol n) _ <- code]
        assert "pattern projection needs no dynamic field accessor" (notElem "mlf_field" calls)
        pure
          ( elem "mlf_tag" calls,
            elem "mlf_match_failure" calls,
            [offset | LLoad _ LGc (LReg _) offset <- code],
            length [() | LLoad _ LI64 (LReg _) (-8) <- code]
          )
  forM_ [1, 2, 255, 256, 257] $ \n -> do
    actual <- lower [n] [[0]] [0] False
    assert
      "packed and wide product payload offsets"
      (actual == (False, False, [8 * fromIntegral (n - 1) + if n > 255 then 8 else 0], 0))
  forM_ [([0, 0], 0), ([1, 1], 1), ([0, 1], 0), ([1, 0, 1], 1)] $ \(sizes, reads) -> do
    let indices = [0 .. length sizes - 1]
    (tag, trap, _, headers) <- lower sizes [indices] indices False
    assert "complete homogeneous or one-immediate family" (not tag && not trap && headers == reads)
  binary <- lower [0, 1] [[0, 1]] [0] True
  assert "a partial binary family uses its explicit default" (binary == (False, False, [], 0))
  forM_ [([], [0, 1]), ([[0], [1]], [0, 1]), ([[0, 1]], [1])] $ \(families, indices) -> do
    (tag, trap, _, _) <- lower [0, 1] families indices False
    assert "unknown, mixed and partial families retain checked failure" (tag && trap)

-- Exercise untyped Core directly: a source type error would never reach
-- lowering. In particular a use-site hint must not license an unchecked load.
doublePrimitives :: IO ()
doublePrimitives = do
  let x = T.XName 1 "x"
      v = IR.CVar x
      one = IR.CDouble 1
      bad = IR.CString "bad"
      prim op = IR.mkApp (IR.CPrim op)
      plus a b = prim T.PAddDouble [a, b]
      root a = prim T.PSqrtDouble [a]
      convert a = prim T.PIntToDouble [a]
      bits a = prim T.PDoubleToBits [a]
      branch a b = prim T.PIfThenElse [prim T.PLtDouble [a, b], IR.CInt 1, IR.CInt 0]
      lower expr = do
        let facts = WW.CodegenFacts CF.emptyFacts IM.empty (IM.singleton 1 SH.HintDouble)
            body = N.prepareBody expr M.empty [] facts N.emptyBindings
            collect decls acc fn = do
              NCG.validate decls fn
              T.Right (fn : acc)
        Lower.Lowered fs _ _ _ <- checked (Lower.foldNative collect [] (N.PreparedNativeUnit body (N.FusedEntry False)))
        pure [op | LowFunction _ _ _ _ blocks <- fs, LowBlock _ _ ops _ <- blocks, op <- ops]
      calls sym ops = [() | LCall _ (LSymbol s) _ <- ops, H.unpack s == sym]
      unknown = IR.CLet x IR.RepPtr bad (plus one v)
      unboxed = IR.CLet x IR.RepDouble (plus one one) (plus v bad)
  forM_ [plus one bad, plus bad one, unknown, unboxed, branch one bad, prim T.PEqDouble [bad, one]] $ \expr -> do
    ops <- lower expr
    assert "both Double operands must have independent evidence" (not (null (calls "mlf_prim2" ops)))
  forM_ [plus one bad, plus bad one, branch one bad] $ \expr -> do
    ops <- lower expr
    assert "checked calls retain static Double operands" (null (calls "mlf_double" ops))
  forM_ [convert bad, root bad, bits bad] $ \expr -> do
    ops <- lower expr
    assert "unknown unary operand retains its tag check" (not (null (calls "mlf_prim1" ops)))
  let conflict = IR.CLam x IR.RepDouble (IR.CLam x IR.RepInt (IR.CLam x IR.RepDouble v))
      declarations = SH.collectDeclaredReps (CF.conTable CF.emptyFacts) conflict
  case IM.lookup (IR.xNameId x) declarations of
    T.Just IR.RepDouble -> fail "a third declaration restored a conflicting Double proof"
    _ -> pure ()
  let alt pat = IR.CoreAlt pat (root v)
      def = T.XDefaultPattern T.Nothing
      typed = IR.CLam x IR.RepDouble
      plain = IR.CLam x IR.RepPtr
      as = IR.CCase bad (T.Just x) IR.RepPtr [alt def]
      wildcard = IR.CCase bad T.Nothing IR.RepPtr [alt (T.XDefaultPattern (T.Just x))]
      patternVar = IR.CCase v T.Nothing IR.RepPtr [alt (T.XConstructorPattern "Unknown" [T.Just x])]
      declarationsOf = SH.collectDeclaredReps (CF.conTable CF.emptyFacts)
  forM_ [typed (plain v), plain (typed v), typed (IR.CLet x IR.RepPtr bad (root v)), typed as, typed wildcard, typed patternVar] $ \expr ->
    case IM.lookup (IR.xNameId x) (declarationsOf expr) of
      T.Just IR.RepPtr -> pure ()
      _ -> fail "a shadowed binder kept an unrelated representation"

  let f = T.XName 2 "worker"
      field = T.XName 3 "field"
      plan rep expr =
        let fn = A.WorkerFunction [x] expr [] (S.singleton x) (A.EntryDemand [x] True)
            fs = M.fromList IR.compareXName [(f, fn)]
            facts = WW.CodegenFacts CF.emptyFacts IM.empty (IM.fromList [(1, SH.HintDouble), (3, SH.HintDouble)])
            term = IR.CLet f IR.RepPtr (IR.CLam x rep expr) (IR.CApp (IR.CVar f) one)
            tags = M.fromList H.v_compareString [("Cell", (0, 1))]
            W.PrivatePlan entries _ = W.planPrivate (N.FusedEntry False) tags tags IM.empty facts IS.empty IS.empty IM.empty IM.empty fs term
         in IM.lookup (IR.xNameId f) entries
      unboxed rep = case plan rep (root v) of
        T.Just entry -> case W.peParams entry of
          [W.PUnboxedDouble _ _] -> True
          _ -> False
        _ -> False
      ret = prim T.PIfThenElse [IR.CBool True, root v, v]
      returnsDouble rep = case plan rep ret of
        T.Just entry -> case W.peReturn entry of W.RetDouble -> True; _ -> False
        _ -> False
      readField = IR.CCase v T.Nothing IR.RepPtr [IR.CoreAlt (T.XConstructorPattern "Cell" [T.Just field]) (root (IR.CVar field))]
  assert "only a declared strict parameter has a private Double slot" (unboxed IR.RepDouble && not (unboxed IR.RepPtr))
  assert "a use-site hint cannot justify a Double return" (returnsDouble IR.RepDouble && not (returnsDouble IR.RepPtr))
  case plan IR.RepPtr readField of
    T.Just entry -> assert "a use-site hint cannot unbox a polymorphic field" (not (any (sameType LF64) (W.peArgTypes entry)))
    _ -> fail "missing private product worker"
  let workerTerm = IR.CLet f IR.RepPtr (plain (root v)) (IR.CApp (IR.CVar f) bad)
  checkedWorker <- lower workerTerm
  assert "a private raw worker retains the checked primitive" (not (null (calls "mlf_prim1" checkedWorker)))
  let sumExpr = plus (root one) (convert (IR.CInt 9007199254740993))
  forM_ [bits sumExpr, branch sumExpr one, prim T.PEqDouble [one, sumExpr]] $ \expr -> do
    ops <- lower expr
    assert "nested saturated arithmetic stays scalar through its consumer" $
      length [() | LBin _ LF64 LFAdd _ _ <- ops] == 1
        && length [() | LUnary _ LF64 LFSqrt _ <- ops] == 1
        && length (calls "mlf_int_to_double" ops) == 1
        && all (\sym -> null (calls sym ops)) ["mlf_double", "mlf_prim1", "mlf_prim2"]

  let depth = 50000 :: Int
      chain = foldl' (\a _ -> plus a one) one [1 .. depth]
  deep <- lower (bits chain)
  assert "deep Double spine lowers without boxing intermediates" $
    length [() | LBin _ LF64 LFAdd _ _ <- deep] == depth
      && null (calls "mlf_double" deep)
  fallback <- lower (foldl' (\a _ -> root a) bad [1 .. depth])
  assert "a missing leaf proof keeps every check on the deep spine" $
    length (calls "mlf_prim1" fallback) == depth

  conversions <- lower (foldl' (\a _ -> convert (bits a)) one [1 .. depth])
  assert "alternating intToDouble and doubleToBits use the explicit stack" $
    length (calls "mlf_box_int64" conversions) == depth
      && length (calls "mlf_int_to_double" conversions) == depth
      && null (calls "mlf_prim1" conversions)

-- Check both complete paths of a read followed by a write, including
-- every trap edge. A NaN takes the original boxed path without a reread.
doubleArrayWorkers :: IO ()
doubleArrayWorkers = do
  let [a, x, y, z, u] = [T.XName i "slot" | i <- [1 .. 5]]
      var = IR.CVar
      op p = IR.mkApp (IR.CPrim p)
      bind act n rep body = op T.PIOBind [act, IR.CLam n rep body]
      readAt = op T.PReadDoubleArray [var a, IR.CInt 0]
      write i d = op T.PWriteDoubleArray [var a, IR.CInt i, d]
      start = bind readAt x IR.RepDouble
      copy = start (write 1 (var x))
      context rep =
        let reps = IM.fromList [(2, rep), (3, IR.RepDouble), (4, IR.RepDouble), (6, IR.RepDouble)]
            info = Closure.UnitInfo IM.empty (A.letBodyDemands M.empty) M.empty IM.empty IM.empty M.empty reps
         in Closure.Context M.empty IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry True) WW.emptyCodegenFacts info
      scope vs = Closure.localScope [a] vs [0]
      ctx = context IR.RepDouble
      plan c e = case Lower.doubleArrayRun c (scope [LReg 0]) e of
        T.Just _ -> True
        T.Nothing -> False
      lower e = checked (Closure.entryFunction "copy" False [LGc] [LGc] (\vs -> Lower.lower ctx (scope vs) Lower.DirectWorker e) Closure.initial)
      bounds = arrayBounds 0
      cell = arrayCell 0
      trap = arrayTrap
      cachedStore p d i xs = case xs of
        [add, LStore LF64 (LReg value) (LReg addr) 0] -> d == value && reusedCell p i addr [add]
        _ -> False
      store d ix ops = case splitAt 2 ops of
        (ptr, [LStore LF64 (LReg value) (LReg addr) 0]) -> value == d && cell ix addr ptr
        _ -> False
  (fn@(LowFunction _ _ _ _ blocks), _) <- lower copy
  checked (verifyLow runtimeSignature fn)
  checkHelperPaths (checked . verifyLow runtimeSignature) fn
  case blocks of
    [ LowBlock 0 [] rs (LBranch (LReg rc) (LowEdge r []) (LowEdge re [])),
      rt,
      LowBlock r1 [] load (LBranch (LReg ordered) (LowEdge fast []) (LowEdge slow [])),
      LowBlock s [] (LCall [(box, LGc)] (LSymbol wrap) [(LF64, LReg raw)] : bs) (LBranch (LReg bc) (LowEdge b []) (LowEdge be [])),
      bt,
      LowBlock b1 [] (LLoad d LF64 (LReg box1) 0 : boxed) (LRet [LImm 12]),
      LowBlock f [] fs (LBranch (LReg fc) (LowEdge w []) (LowEdge we [])),
      wt,
      LowBlock w1 [] unboxed (LRet [LImm 12])
      ] -> do
        assert "all three bounds failures terminate before deriving any address" $
          [r, slow, b, fast, w] == [r1, s, b1, f, w1] && trap re rt && trap be bt && trap we wt
        LLoad len LI64 _ 0 : _ <- pure rs
        LLoad cells LPtr _ 8 : _ <- pure load
        case splitAt 1 load of
          (ptr, [LLoad v LF64 (LReg addr) 0, LCmp ok LF64 LFOEq (LReg l) (LReg h)]) ->
            assert "one load, ordered self-test and original value on both edges" $
              [ok, l, h, raw] == [ordered, v, v, v]
                && H.unpack wrap == "mlf_double"
                && box1 == box
                && bounds 0 rc rs
                && cell 0 addr ptr
          _ -> fail "unexpected read or guard"
        assert "both stores use their own checked index and exact value" $
          bounds 1 bc bs && store d 1 boxed && reusedBounds len 1 fc fs && cachedStore cells raw 1 unboxed
    _ -> fail "unexpected Double array control flow"

  let shared = IR.CLet y IR.RepDouble (op T.PSqrtDouble [var x])
      first = IR.CLet z IR.RepDouble (op T.PSubDouble [var y, IR.CDouble (-0.0)]) (write 1 (var z))
      twice = start (shared (bind first u IR.RepPtr (write 2 (var y))))
      q = T.XName 6 "second"
      readAgain = bind (op T.PReadDoubleArray [var a, IR.CInt 3]) q IR.RepDouble
      mixed = start (shared (readAgain (bind (write 1 (op T.PAddDouble [var y, var q])) u IR.RepPtr (write 2 (var y)))))
      sig s = case runtimeSignature s of
        T.Nothing -> NativeHelpers.helperSignature s
        answer -> answer
      verify = checked . verifyLow sig
      readCell valid xs = case splitAt 1 xs of
        (ptr, LLoad v LF64 (LReg addr) 0 : LCmp ok LF64 LFOEq (LReg l) (LReg h) : more)
          | valid addr ptr && l == v && h == v -> pure (v, ok, more)
        _ -> fail "expected one read followed by its ordered self-test"
      box raw inst = case inst of
        LCall [(r, LGc)] (LSymbol f) [(LF64, LReg d)] | d == raw && H.unpack f == "mlf_double" -> pure r
        _ -> fail "expected box of the original read"
      thunk value inst = case inst of
        LCall [(r, LGc)] (LSymbol f) [(LPtr, LSymbol _), (LGc, LReg v)] | v == value && H.unpack f == "mlf.allocate.thunk.fill.1" -> pure r
        _ -> fail "expected shared deferred value"
      forced expected xs = case xs of
        LCall [(r, LGc)] (LSymbol f) [(LGc, LReg t)] : LLoad d LF64 (LReg v) 0 : rest
          | t == expected && r == v && H.unpack f == "mlf.force" -> pure (d, rest)
        _ -> fail "expected force and unbox after the bounds check"
  forM_ [(False, twice), (True, mixed)] $ \(two, term) -> do
    (rawFn@(LowFunction _ _ _ _ allBlocks), _) <- lower term
    verify rawFn
    checkHelperPaths verify rawFn
    (len, cells, x0, q0, fast, slow, rest) <- case allBlocks of
      LowBlock 0 [] rs (LBranch (LReg rc) (LowEdge r []) (LowEdge re [])) : rt
        : LowBlock r1 [] xs (LBranch (LReg c) (LowEdge t []) (LowEdge e []))
        : more -> do
          assert "first read or trap" (r == r1 && trap re rt)
          LLoad size LI64 _ 0 : _ <- pure rs
          LLoad ptr LPtr _ 8 : _ <- pure xs
          assert "checked literal zero" (bounds 0 rc rs)
          (v, ok, after) <- readCell (cell 0) xs
          if two
            then case more of
              err : LowBlock j [] ys (LBranch (LReg cond) (LowEdge yes []) (LowEdge no [])) : tailBlocks -> do
                assert "second read or trap" (j == t && trap e err)
                assert "reuse length" (reusedBounds size 3 c after)
                (w, ordered, ops) <- readCell (reusedCell ptr 3) ys
                case ops of
                  [LBin both LI1 LAnd (LReg l) (LReg h)] | (both, l, h) == (cond, ok, ordered) -> pure (size, ptr, v, Just w, yes, no, tailBlocks)
                  _ -> fail "branch must consume the conjunction of both ordered self-tests"
              _ -> fail "missing second read"
            else do
              assert "branch on exactly the ordered self-test" (null after && c == ok)
              pure (size, ptr, v, Nothing, t, e, more)
      _ -> fail "unexpected read prefix"
    case rest of
      [ LowBlock s [] (b0 : b1 : b2 : bs) (LBranch (LReg bc) (LowEdge w []) (LowEdge be [])),
        bt,
        LowBlock w1 [] boxed1 (LJump (LowEdge done [LImm 12])),
        LowBlock done1 [(_, LGc)] bs2 (LBranch (LReg bc2) (LowEdge w2 []) (LowEdge be2 [])),
        bt2,
        LowBlock w3 [] boxed2 (LRet [LImm 12]),
        LowBlock f [] fs (LBranch (LReg fc) (LowEdge p []) (LowEdge fe [])),
        ft,
        LowBlock p1 [] (addr1 : LUnary root LF64 LFSqrt (LReg source) : calc : ops) (LBranch (LReg fc2) (LowEdge p2 []) (LowEdge fe2 [])),
        ft2,
        LowBlock p3 [] final (LRet [LImm 12])
        ] -> do
          assert "both write paths and every failure edge reachable from the guard" $
            [s, w1, done1, w3, f, p1, p3] == [slow, w, done, w2, fast, p, p2] && trap be bt && trap be2 bt2 && trap fe ft && trap fe2 ft2
          let ix = 1
              iy = 2
          assert "both slow writes check their original index" (bounds ix bc bs && bounds iy bc2 bs2)
          bx <- box x0 b0
          saved <- case q0 of
            Nothing -> do
              h <- thunk bx b1
              z0 <- thunk h b2
              (v, ss) <- forced z0 boxed1
              assert "slow first write consumes the dependent thunk" (store v ix ss)
              pure h
            Just w0 -> do
              bw <- box w0 b1
              h <- thunk bx b2
              (v, ss) <- forced h boxed1
              case ss of
                LLoad u0 LF64 (LReg q1) 0 : LBin add LF64 LFAdd (LReg lhs) (LReg rhs) : savedOps ->
                  assert "slow path uses both saved boxes and stores the sum directly, with no reread" ((bw, v, u0) == (q1, lhs, rhs) && store add ix savedOps)
                _ -> fail "unexpected boxed sum"
              pure h
          (v2, ss2) <- forced saved boxed2
          assert "second write reuses the same thunk" (store v2 iy ss2)
          let (savedOps, second) = splitAt 1 ops
          assert "ordered checks reuse the first array length" (reusedBounds len ix fc fs && reusedBounds len iy fc2 second)
          result <- case (q0, calc) of
            (Nothing, LBin d LF64 LFSub (LReg lhs) (LBits bits)) | lhs == root && bits == P.doubleToBits (-0.0) -> pure d
            (Just w0, LBin d LF64 LFAdd (LReg lhs) (LReg rhs)) | lhs == root && rhs == w0 -> pure d
            _ -> fail "unexpected fast arithmetic"
          assert "shared dependency computed once after first write bounds and reused" $
            source == x0 && cachedStore cells result ix (addr1 : savedOps) && cachedStore cells root iy final
      _ -> fail "unexpected shared Double array control flow"
  assert "a hint or a different slot representation cannot prove a Double" $
    all (\rep -> not (plan (context rep) copy)) [IR.RepInt, IR.RepPtr]
  let bottom = op T.PPanic [IR.CString "bottom"]
      escape = op T.PIOReturn [var x]
  forM_
    [ bind readAt x IR.RepPtr (write 1 (var x)),
      start (IR.CLet y IR.RepDouble bottom (write 1 (var x))),
      start (write 1 (op T.PIfThenElse [IR.CBool True, var x, bottom])),
      start (write 1 (IR.CDouble (0 / 0))),
      start (write 1 (var z)),
      start (bind (write 1 (var x)) u IR.RepPtr escape),
      start (op T.PWriteDoubleArray [var a, var x, var x]),
      start (write 1 (foldl' (\d _ -> op T.PSqrtDouble [d]) (var x) [1 .. 50000 :: Int]))
    ]
    $ \term -> assert "reject unproved, escaping, conditional and deep runs" (not (plan ctx term))

arrayBounds :: H.Int -> H.Int -> H.Int -> [LowInst] -> Bool
arrayBounds base i test ops = case ops of
  LLoad len LI64 (LReg arr) 0 : rest -> arr == base && reusedBounds len i test rest
  _ -> False

reusedBounds len i test ops = case ops of
  [LCmp ok LI64 LULt (LImm k) (LReg size)] -> [ok, k, size] == [test, i, len]
  _ -> False

arrayCell :: H.Int -> H.Int -> H.Int -> [LowInst] -> Bool
arrayCell base i addr ops = case ops of
  LLoad ptr LPtr (LReg arr) 8 : rest -> arr == base && reusedCell ptr i addr rest
  _ -> False

reusedCell ptr i addr ops = case ops of
  [] -> i == 0 && ptr == addr
  [LBin dest LPtr LAdd (LReg cells) (LImm off)] -> i > 0 && [dest, cells, off] == [addr, ptr, i * 8]
  _ -> False

arrayTrap :: H.Int -> LowBlock -> Bool
arrayTrap label block = case block of
  LowBlock l [] [LCall [] (LSymbol f) []] LTrap -> l == label && H.unpack f == "mlf_bounds_failure"
  _ -> False

-- A boxed Int reaches exactly one signed conversion or the original checked
-- helper. Verify the edge arguments as well as the downstream value.
checkedConversion :: H.Int -> H.Int -> [LowBlock] -> IO (H.Int, [LowInst], LowTerm)
checkedConversion value start blocks = do
  let at k = case [b | b@(LowBlock i _ _ _) <- blocks, i == k] of
        [b] -> pure b
        _ -> fail "missing conversion block"
  LowBlock _ [] [LUnary bits LI64 (LBitcast LGc) (LReg v), LUnary tag LI1 (LTrunc LI64) (LReg a)] (LBranch (LReg c) (LowEdge yes []) (LowEdge no [])) <- at start
  LowBlock _ [] [LBin n LI64 LAShr (LReg b) (LImm 1), LUnary d LF64 LSIToFP (LReg w)] (LJump (LowEdge j [LReg u])) <- at yes
  LowBlock _ [] [LCall [(f, LF64)] (LSymbol sym) [(LGc, LReg x)]] (LJump (LowEdge k [LReg z])) <- at no
  LowBlock _ [(r, LF64)] ops done <- at j
  assert "small tag, signed payload and checked heap conversion" $
    H.unpack sym == "mlf_int_to_double" && [v, a, b, c, w, u, x, z, k] == [value, bits, bits, tag, n, d, value, f, j]
  pure (r, ops, done)

-- Bypass worker recognition to exercise execution of individual operations.
directArrayOperands :: IO ()
directArrayOperands = do
  let [arr, x, y, i, u] = [T.XName k "slot" | k <- [1 .. 5]]
      var = IR.CVar
      op p = IR.mkApp (IR.CPrim p)
      bind a n r b = op T.PIOBind [a, IR.CLam n r b]
      readAt = op T.PReadDoubleArray [var arr, IR.CInt 0]
      start = bind readAt x IR.RepDouble
      put p v = op p [var arr, IR.CInt 1, v]
      store = put T.PWriteDoubleArray
      one = IR.CDouble 1
      ret v = op T.PIOReturn [v]
      cond p = op T.PIfThenElse [op p [var x, one], ret (IR.CInt 1), ret (IR.CInt 2)]
      reps = IM.fromList [(2, IR.RepDouble), (3, IR.RepDouble), (4, IR.RepInt)]
      info = Closure.UnitInfo IM.empty (A.letBodyDemands M.empty) M.empty IM.empty IM.empty M.empty reps
      ctx = Closure.Context M.empty IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry True) WW.emptyCodegenFacts info
      sig s = case runtimeSignature s of
        T.Nothing -> NativeHelpers.helperSignature s
        found -> found
      verify = checked . verifyLow sig
      emit ts scope exit term = do
        let go vs = Lower.lower ctx (scope vs) exit term
        (fn, _) <- checked (Closure.entryFunction "exec" False ts [LGc] go Closure.initial)
        verify fn
        checkHelperPaths verify fn
        let (_, clean) = NCG.cleanLowResult (Specialize.specialize fn)
        checkInput verify (NCG.specializedInput clean)
        pure fn
      direct = emit [LGc, LGc] (\vs -> Closure.localScope [arr, i] vs [0, 1]) (Lower.DirectResult Lower.Return)
      code (LowFunction _ _ _ _ bs) = [o | LowBlock _ _ ops _ <- bs, o <- ops]
      calls fn = [H.unpack f | LCall _ (LSymbol f) _ <- code fn]
      raw fn = "mlf_double" `notElem` calls fn
      accept = Lower.localDoubleRead ctx True x
      seqCase = IR.mkSeqCore IR.RepPtr (var x)
      body = store (var x)
      strict = op T.PSeq [var x, body]
      copy = IR.CLet y IR.RepDouble (var x) (store (var y))
  forM_ [body, copy, strict, seqCase body, cond T.PLtDouble, cond T.PEqDouble, put T.PWriteIntArray (op T.PDoubleToBits [var x]), store (op T.PSqrtDouble [op T.PDivDouble [op T.PSubDouble [one, var x], var x]])] $ \b -> do
    fn <- direct (start b)
    assert "a strict local read never allocates a Double" $
      accept b && raw fn && length [() | LLoad _ LF64 _ _ <- code fn] == 1
  let cmp = cond T.PLtDouble
      scope vs = Closure.localScope [arr] vs [0]
  forM_ [Lower.DirectWorker, Lower.IOAction T.Nothing Lower.Return] $ \exit -> do
    fn <- emit [LGc] scope exit (start cmp)
    assert "strict branch works in workers and executing action callbacks" (raw fn)
  assert "a returned action descriptor keeps the saved value" $
    not (Lower.localDoubleRead ctx False x body) && Lower.localDoubleRead ctx False x (bind body u IR.RepPtr (ret (IR.CInt 0)))
  forM_ [T.PAddDouble, T.PMulDouble] $ \p ->
    forM_ [[var x, one], [one, var x]] $ \args -> do
      let b = store (op p args)
      fn <- direct (start b)
      assert "add/mul preserve the read box and never rebox the result" (not (accept b) && length (filter (== "mlf_double") (calls fn)) == 1)
  let escape = ret (var x)
      delayed = ret (op T.PDoubleToBits [var x])
      rec n = IR.CLetRec [(n, IR.RepDouble, var x)] (ret (var n))
      join n = IR.CJoin IR.JoinIO u [(IR.RepDouble, n)] escape (ret (IR.CInt 0))
      alt n = IR.CCase (IR.CInt 0) T.Nothing IR.RepPtr [IR.CoreAlt (T.XDefaultPattern (T.Just n)) escape]
      deep = foldl' (\b _ -> op T.PSqrtDouble [b]) (var x) [1 .. 50000 :: Int]
  forM_ [escape, delayed, IR.CApp (var y) (var x), IR.CApp (IR.CCon "Just") (var x), IR.CLam y IR.RepPtr escape, rec y, join y, alt y, IR.CLet y IR.RepDouble (var x) (ret (var y)), store deep] $ \b ->
    assert "reject escape, hidden uses, or an exhausted budget" (not (accept b))
  forM_ [IR.CLam x IR.RepPtr escape, rec x, join x, alt x, IR.CLet x IR.RepDouble one escape, bind readAt x IR.RepDouble escape] $ \b ->
    assert "a shadowed binder cannot use the read" (accept b)

  let useHidden captures =
        let f = A.WorkerFunction [i] (if null captures then var i else var x) captures S.empty (A.EntryDemand [] False)
            fs = M.singleton y f
            withWorker = Closure.Context fs IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry True) WW.emptyCodegenFacts info
         in Lower.localDoubleRead withWorker True x (ret (IR.CApp (var y) (IR.CInt 0)))
  assert "a named worker can capture an otherwise invisible read" (useHidden [] && not (useHidden [x]))

  let byte = put T.PWriteByteArray
  LowFunction _ _ _ _ bs <- direct (byte (var i))
  case bs of
    [ LowBlock 0 [] bounds (LBranch (LReg c) (LowEdge ok []) (LowEdge bad [])),
      err,
      LowBlock v [] [LUnary bits LI64 (LBitcast LGc) (LReg 1), LUnary small LI1 (LTrunc LI64) (LReg b), LCmp fits LI64 LULt (LReg w) (LImm 512), LBin both LI1 LAnd (LReg l) (LReg h)] (LBranch (LReg test) (LowEdge t []) (LowEdge e [])),
      LowBlock yes [] [LBin n LI64 LAShr (LReg a) (LImm 1), LUnary narrow LI8 (LTrunc LI64) (LReg source)] (LJump (LowEdge j [LReg fast])),
      LowBlock no [] [LCall [(slow, LI8)] (LSymbol name) [(LGc, LReg 1)]] (LJump (LowEdge k [LReg result])),
      LowBlock end [(value, LI8)] [LLoad ptr LPtr (LReg 0) 8, LBin dest LPtr LAdd (LReg base) (LImm 1), LStore LI8 (LReg payload) (LReg addr) 0] (LRet [LImm 12])
      ] ->
        assert "bounds before tag and unsigned range, same original handle on failure, derive address only after join" $
          arrayBounds 0 1 c bounds
            && arrayTrap bad err
            && H.unpack name == "mlf_byte"
            && [v, a, b, w, l, h, test, yes, no, source, fast, result, j, k, base, payload, addr] == [ok, bits, bits, bits, small, fits, both, t, e, n, narrow, slow, end, end, ptr, value, dest]
    _ -> fail "byte fast path"
  forM_ [0, 10, 255] $ \n -> do
    fn <- direct (byte (IR.CInt n))
    assert "constant byte still checks the address" $
      calls fn == ["mlf_bounds_failure"] && [k | LStore LI8 (LImm k) _ 0 <- code fn] == [n]
  forM_ [IR.CInt (-1), IR.CInt 256, IR.CInt 4611686018427387904, IR.CBool True] $ \v -> do
    fn <- direct (byte v)
    assert "type/range errors keep the runtime edge" (filter (== "mlf_byte") (calls fn) == ["mlf_byte"])
  let convert a = op T.PIntToDouble [a]
      writeWord = store (convert (var i))
      unboxed [a, w] = Closure.addBinding (scope [a]) i (Closure.UnboxedInt w)
      unboxed _ = error "arity"
  worker <- emit [LGc, LI64] unboxed (Lower.DirectResult Lower.Return) writeWord
  assert "an unboxed Int converts without a heap round trip" $
    raw worker && calls worker == ["mlf_bounds_failure"] && length [() | LUnary _ LF64 LSIToFP (LReg 1) <- code worker] == 1
  let (_, clean) = NCG.cleanLowResult (Specialize.specialize worker)
  forM_ [NCG.helperInput worker, NCG.specializedInput clean] $ \input -> do
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \abi -> do
      stream <- X64Fixup.stream <$> checked (X64Lower.lowerInput abi (X64Verify.StrictReturns (const T.Nothing)) input)
      assert "cvtsi2sd from 64-bit signed register" (length [() | X64Phys.XCvtsi2sd (X64Phys.XMM _) (X64Phys.R _) <- stream] == 1)
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      stream <- Arm64Fixup.stream <$> checked (Arm64Lower.lowerInput abi ArmVerify.OptInPublicPair input)
      assert "scvtf from 64-bit signed register" (length [() | Arm64Phys.ASCVTF (Arm64Phys.D _) (Arm64Phys.X _) <- stream] == 1)
  forM_ [0, -1, 9007199254740992, 9007199254740993, 9007199254740995, -9007199254740993, 4611686018427387903, -4611686018427387904, 4611686018427387904, minBound] $ \v -> do
    fn <- direct (store (convert (IR.CInt v)))
    assert "only small tags select signed conversion" $
      raw fn && length [() | LUnary _ LF64 LSIToFP _ <- code fn] == 1 && "mlf_int_to_double" `elem` calls fn

-- Follow the actual branch operands, including conjunctions. Each hot
-- successor must have only its preceding guard as a predecessor. The
-- shared scalar fallback deliberately retains the original load order.
byteGuards :: LowFunction -> IO ()
byteGuards (LowFunction _ _ _ _ blocks) = do
  let branchAt label = case [(ops, c, y, n) | LowBlock l _ ops (LBranch (LReg c) (LowEdge y []) (LowEdge n [])) <- blocks, l == label] of
        [one] -> one
        _ -> error "missing byte guard"
      (bits, first, kinds, slow) = branchAt 0
      (heads, second, limits, other) = branchAt kinds
      (fields, _, hot, lastMiss) = branchAt limits
      predecessors label = [l | LowBlock l _ _ t <- blocks, LowEdge j _ <- Verify.edges t, j == label]
      leaves ops r = case [(a, b) | LBin d LI1 LAnd (LReg a) (LReg b) <- ops, d == r] of
        [(a, b)] -> leaves ops a ++ leaves ops b
        _ -> [r]
      heaps = [v | LUnary x LI64 (LBitcast LGc) (LReg v) <- bits, LBin y LI64 LAnd (LReg r) (LImm 15) <- bits, x == r, LCmp c LI64 LEq (LReg t) (LImm 8) <- bits, y == t, c `elem` leaves bits first]
      arrays = [v | LLoad x LI8 (LReg v) (-8) <- heads, LCmp c LI8 LEq (LReg r) (LImm 20) <- heads, x == r, c `elem` leaves heads second]
      sizes = [v | LLoad _ LI64 (LReg v) 0 <- fields]
      cells = [v | LLoad _ LPtr (LReg v) 8 <- fields]
      loads ops = [typeCode ty | LLoad _ ty _ _ <- ops]
  assert "three byte guards dominate the hot path" $
    slow == other && slow == lastMiss && predecessors kinds == [0] && predecessors limits == [kinds] && predecessors hot == [limits]
  assert "only projection loads before WHNF, only headers before BYTE_ARRAY" $
    all (== typeCode LGc) (loads bits)
      && length (loads heads) == length arrays
      && not (null sizes)
      && heaps == arrays
      && arrays == sizes
      && sizes == cells
      && length (loads fields) == length sizes + length cells

-- Execute the small straight-line LowIR subset below on finite maps. The
-- trace includes stores *before* a failing operation as well as its name.
-- No native memory access is needed for malformed Core or short buffers.
-- The first result identifies which guard took the slow edge (1..3),
-- or zero on success. It is ignored for an unguarded scalar function.
byteTrace :: LowFunction -> [P.Int] -> [(P.Int, P.Int)] -> (Int, (String, [(P.Int, P.Int)]))
byteTrace (LowFunction _ _ params _ blocks) args memory =
  let get k xs = maybe (error ("missing byte test operand " ++ show k)) id (lookup k xs)
      table = [(l, (ps, ops, end)) | LowBlock l ps ops end <- blocks]
      slow = case blocks of
        LowBlock _ _ _ (LBranch _ _ (LowEdge l _)) : _ -> l
        _ -> -1
      step regs writes stage ops end =
        let val (LReg n) = get n regs
            val (LImm n) = n
            val _ = error "unexpected byte test value"
            goto (LowEdge l vs) = case get l table of
              (ps, body, term) ->
                let next = step (zip (map fst ps) (map val vs) ++ regs) writes (stage + 1) body term
                 in if l == slow then (stage, snd next) else next
            stop s = (0, (s, reverse writes))
            unsigned x = fromIntegral x :: Word
         in case ops of
              [] -> case end of
                LRet [LImm 12] -> stop "ok"
                LJump e -> goto e
                LBranch c t f -> goto (if val c == 0 then f else t)
                _ -> error "unexpected byte test terminator"
              inst : rest ->
                let put i x = x `seq` step ((i, x) : regs) writes stage rest end
                 in case inst of
                      LLoad i _ a off -> put i (get (val a + off) (writes ++ memory))
                      LStore LI8 b a off -> step regs ((val a + off, val b) : writes) stage rest end
                      LUnary i LI1 (LTrunc _) a -> put i (val a `mod` 2)
                      LUnary i LI8 (LTrunc _) a -> put i (val a `mod` 256)
                      LUnary i _ (LBitcast _) a -> put i (val a)
                      LUnary i _ (LZExt _) a -> put i (val a)
                      LBin i _ op a b -> put i $ case op of
                        LAdd -> val a + val b
                        LSub -> val a - val b
                        LAnd -> val a .&. val b
                        LOr -> val a .|. val b
                        LShl -> shiftL (val a) (fromIntegral (val b))
                        LAShr -> shiftR (val a) (fromIntegral (val b))
                        _ -> error "unexpected byte test binary"
                      LCmp i _ op a b -> put i . fromIntegral . fromEnum $ case op of
                        LEq -> val a == val b
                        LNe -> val a /= val b
                        LSGe -> val a >= val b
                        LULt -> unsigned (val a) < unsigned (val b)
                        _ -> error "unexpected byte test comparison"
                      -- Wide boxes are opaque even values to indexWithin.
                      LCall [(i, LGc)] (LSymbol f) [(LI64, a)]
                        | H.unpack f == "mlf.box.int64" ->
                            let w = val a in put i (if w >= -4611686018427387904 && w < 4611686018427387904 then 2 * w + 1 else 40)
                      LCall [(i, LGc)] (LSymbol f) [(LGc, a), (LGc, b)] ->
                        if even (val a) || even (val b)
                          then stop (H.unpack f)
                          else case H.unpack f of
                            "mlf_add_int" -> put i (val a + val b - 1)
                            "mlf_sub_int" -> put i (val a - val b + 1)
                            _ -> error ("unexpected byte test arithmetic " ++ H.unpack f)
                      LCall [] (LSymbol f) [] | H.unpack f == "mlf_bounds_failure" -> stop "mlf_bounds_failure"
                      _ -> error "unexpected byte test instruction"
   in case get 0 table of
        (_, ops, end) -> step (zip (map fst params) args) [] 1 ops end

byteArrayRuns :: IO ()
byteArrayRuns = do
  let [src, tab, dst, p, q, a, b, c, x, y, z, u, v, w] = [T.XName i "byte" | i <- [1 .. 14]]
      names = [src, tab, dst, p, q]
      op t = IR.mkApp (IR.CPrim t)
      bind act n rest = op T.PIOBind [act, IR.CLam n IR.RepPtr rest]
      get arr ix = bind (op T.PReadByteArray [IR.CVar arr, ix])
      store arr ix val = bind (op T.PWriteByteArray [IR.CVar arr, ix, val])
      put = store dst
      off t n k = op t [IR.CVar n, IR.CInt k]
      add = off T.PAddInt
      sub = off T.PSubInt
      done = op T.PIOReturn [IR.CCon "()"]
      body first =
        get src first a
          . get src (add p 1) b
          . get src (add p 2) c
          . get tab (IR.CVar a) x
          . get tab (IR.CVar b) y
          . get tab (IR.CVar c) z
          . put (sub q 0) (IR.CVar z) u
          . put (add q 1) (IR.CVar y) v
          . put (add q 2) (IR.CVar x) w
          $ done
      term = body (add p 0)
      info = Closure.UnitInfo IM.empty (A.letBodyDemands M.empty) M.empty IM.empty IM.empty M.empty IM.empty
      ctx = Closure.Context M.empty IS.empty IM.empty (M.singleton "()" (1, 0)) N.emptyBindings (N.FusedEntry True) WW.emptyCodegenFacts info
      sig s = case runtimeSignature s of
        T.Nothing -> NativeHelpers.helperSignature s
        found -> found
      verify = checked . verifyLow sig
      scope vs = Closure.localScope names vs [0 .. 4]
      build types env exit expr = do
        let lower vs = Lower.lower ctx (env vs) exit expr
        (fn, _) <- checked (Closure.entryFunction "bytes" False types [LGc] lower Closure.initial)
        checkHelperPaths verify fn
        checkInput verify (NCG.specializedInput (snd (NCG.cleanLowResult (Specialize.specialize fn))))
        pure fn
      accepted sc expr = Std.isJust (Lower.byteArrayRun ctx sc expr)
      vs = map LReg [0 .. 4]
      simple i n = get src i a (put (IR.CInt 0) (IR.CVar a) n done)
      gc = replicate 5 LGc
      pair matches types env expr = do
        assert "byte run eligibility" (accepted (env vs) expr == matches)
        fn <- build types env Lower.DirectWorker expr
        ref <- build types env (Lower.DirectResult Lower.Return) expr
        if matches then byteGuards fn else pure ()
        pure (fn, ref)
      guarded = pair True gc scope
      check (fn, ref) args mem stage expected = do
        let (actual, observed) = byteTrace fn args mem
            original = snd (byteTrace ref args mem)
        assert ("byte trace " ++ show (args, stage, expected, actual, observed, original)) $
          (stage < 0 || actual == stage) && observed == expected && original == expected
      zero = IR.CInt 0
      one = IR.CInt 1
      bounds = "mlf_bounds_failure"
      header h size = [(h - 8, 20), (h, size), (h + 8, h * 10)]
      buffer h size start = header h size ++ zip [h * 10 ..] (take (fromIntegral size) [start ..])
      params = [104, 200, 296, 1, 1]
      saved = [(2960, 45)]
      valid = buffer 104 1 45 ++ header 296 2
  assert "no shadowed unit, read, escaping byte or unforced parameter" $
    not (any (accepted (scope vs)) [simple (IR.CVar p) a, simple (IR.CVar p) src, get src (IR.CInt 1) a (simple (IR.CInt 2) u), get src (IR.CInt 1) a (put (IR.CInt 0) (IR.CVar a) u (op T.PIOReturn [IR.CVar a]))])
      && all (\j -> not (accepted (Closure.localScope names vs (filter (/= j) [0 .. 4])) term)) [0 .. 4]
  forM_ [-1025, -1024, 0, 1024, 1025] $ \k -> forM_ [add p k, sub p k, op T.PAddInt [IR.CInt k, IR.CVar p]] $ \ix ->
    assert "bounded displacement" (accepted (scope vs) (simple ix u) == (abs k <= 1024))
  runs@(LowFunction _ _ _ _ blocks, _) <- guarded term
  let prefix = takeWhile (\(LowBlock _ _ _ t) -> case t of LRet _ -> False; _ -> True) blocks
      hot = [i | LowBlock _ _ ops _ <- take (1 + length prefix) blocks, i <- ops]
  assert "checked once, then only unboxed loads and stores" $
    length [() | LLoad _ LI8 _ off <- hot, off >= 0] == 6
      && length [() | LStore LI8 _ _ _ <- hot] == 3
      && length [() | LLoad _ LPtr _ 8 <- hot] == 3
      && length [() | LCmp _ LPtr LNe _ _ <- hot] == 2
      && null [() | LCall {} <- hot]
  let test out m n len i j stage result count = do
        let memory = buffer 104 m 0 ++ buffer 200 len 10 ++ buffer 296 n 0
            args = [104, 200, out, i, j]
            expected = (result, zip [out * 10 ..] (take (fromIntegral count) [12, 11, 10]))
        check runs args memory stage expected
  test 296 3 3 256 1 1 0 "ok" 3
  forM_ [104, 200] $ \alias -> test alias 3 3 256 1 1 3 "ok" 3
  test 296 3 3 3 1 1 3 "ok" 3
  forM_ [0, 1, 2] $ \size -> do
    test 296 size 3 256 1 1 3 bounds 0
    test 296 3 size 256 1 1 3 bounds size
    test 296 3 3 size 1 1 3 bounds 0
  test 296 3 3 256 (-1) 1 3 bounds 0
  test 296 3 3 256 1 (-1) 3 bounds 0
  forM_ [2, 6] $ \bool -> do
    test 296 3 3 256 bool 1 1 "mlf_add_int" 0
    test 296 3 3 256 1 bool 1 "mlf_sub_int" 0
    test 296 0 3 256 1 bool 1 bounds 0
  let fan = get src zero a (put (IR.CVar a) (IR.CVar a) u (put (IR.CVar a) (IR.CInt 255) v done))
  shared <- guarded fan
  check shared params (buffer 104 1 45 ++ header 296 256) 0 ("ok", [(3005, 45), (3005, 255)])

  -- No length or cells for the second operand. Even an unused load
  -- from it would fail the finite map lookup before the first error.
  bare <- guarded (simple zero u)
  forM_ [0, 1, 2, 6, 12, 192] $ \bad ->
    check bare [104, 200, bad, 1, 1] (header 104 0) 1 (bounds, [])
  forM_ [12, 14, 8, 15] $ \kind ->
    check bare params ((288, kind) : header 104 0) 2 (bounds, [])
  let after = get src zero a . put zero (IR.CVar a) u
  late <- guarded (after (get src one b (get tab zero c done)))
  check late [104, 6, 296, 1, 1] valid 1 (bounds, saved)
  check late params ((192, 12) : valid) 2 (bounds, saved)
  dead <- guarded (after (get tab zero b done))
  check dead params (header 200 0 ++ valid) 3 (bounds, saved)
  -- A different WHNF's first word is zero. Only the original scalar
  -- access, following the store, may consult it. No cells are present.
  check dead params ([(192, 14), (200, 0)] ++ valid) 2 (bounds, saved)
  let interleave arr = after (get arr zero b (store q zero (IR.CVar b) v done))
      split = [104, 200, 296, 1, 392]
      memory = valid ++ buffer 200 1 54 ++ header 392 1
  mixed <- guarded (interleave tab)
  check mixed split memory 0 ("ok", saved ++ [(3920, 54)])
  check mixed [104, 296, 296, 1, 392] memory 3 ("ok", saved ++ [(3920, 45)])
  same <- guarded (interleave dst)
  check same split memory 3 ("ok", saved ++ [(3920, 45)])

  -- No SmallInt success edge may refine a load base, even when two
  -- different source names denote one register or one projection.
  let at key place env args = Closure.addBinding (env args) key place
      base = LReg 0
      field i = Closure.Projection base i True
      source = at src (field 8) scope
      role name = after (put (IR.CVar name) (IR.CVar a) v done)
      projected = (112, 200) : buffer 200 1 45 ++ header 296 2
      conflict env name mem = do
        f <- pair False gc env (role name)
        check f params mem (-1) (bounds, saved)
  raw <- pair False gc scope (get src zero a (put (IR.CVar src) (IR.CVar a) u done))
  check raw params valid (-1) (bounds, [])
  conflict scope src valid
  conflict (at p (Closure.Bound base True) scope) p valid
  conflict (at p (Closure.Bound base True) source) p projected
  conflict (at p (field 8) scope) p valid
  conflict (at p (field 8) source) p projected
  assert "no immediate handles or conflicting unboxed registers" $
    not (accepted (at src (Closure.Bound (LImm 2) True) scope vs) (simple zero u))
      && not (accepted (at src (Closure.Projection (LImm 2) 8 True) scope vs) (simple zero u))
      && not (accepted (at p (Closure.UnboxedInt base) source vs) (role p))
      && not (accepted (at p (Closure.UnboxedInt base) scope vs) (role p))
  slots <- pair True gc (at p (field 16) source) (role p)
  check slots params ([(112, 200), (120, 1)] ++ buffer 200 1 45 ++ header 296 2) 0 ("ok", saved ++ saved)

  -- Extreme SmallInts pass representation checks and fail bounds.
  -- Their immediate neighbours must fail the earlier word-range test.
  let unboxed = at p (Closure.UnboxedInt (LReg 3)) scope
  word <- pair True [LGc, LGc, LGc, LI64, LGc] unboxed (simple (IR.CVar p) u)
  check word [104, 200, 296, 0, 1] valid 0 ("ok", saved)
  forM_ [(-4611686018427387905, 1), (-4611686018427387904, 3), (4611686018427387903, 3), (4611686018427387904, 1)] $ \(i, stage) ->
    check word [104, 200, 296, i, 1] valid stage (bounds, [])
  spanRun@(LowFunction _ _ _ _ wide, _) <-
    guarded
      $ get src (sub p 1024) a . get src (add p 1024) b . put zero (IR.CVar a) u . put one (IR.CVar b) v
      $ done
  assert "full byte displacement reaches NCG" (not (null [() | LowBlock _ _ ops _ <- wide, LLoad _ LI8 _ 2048 <- ops]))
  check spanRun [104, 200, 296, 2049, 1] (header 104 2049 ++ [(1040, 45), (3088, 54)] ++ header 296 2) 0 ("ok", saved ++ [(2961, 54)])

-- Drive the actual entry jobs and declarations, including the miss path.
readyIOWorkers :: IO ()
readyIOWorkers = do
  let [self, src, dst, end, off, ix, cell, done, delta] = [T.XName k "io" | k <- [1 .. 9]]
      v = IR.CVar
      op p = IR.mkApp (IR.CPrim p)
      bind act name rep body = op T.PIOBind [act, IR.CLam name rep body]
      ret a = op T.PIOReturn [a]
      plus a b = op T.PAddInt [a, b]
      params = [src, dst, end, off, ix]
      args = map v params
      again = IR.mkApp (v self) (take 4 args ++ [plus (v ix) (IR.CInt 1)])
      readByte = op T.PReadByteArray [v src, v ix]
      put address byte = op T.PWriteByteArray [v dst, address, v byte]
      body byte written address = op T.PIfThenElse [op T.PLtInt [v ix, v end], bind readByte byte IR.RepInt (bind (put address byte) written IR.RepPtr again), ret (IR.CCon "()")]
      worker term ps caps order = A.WorkerFunction ps term caps (S.fromList IR.compareXName order) (A.EntryDemand order False)
      loop byte written = worker (body byte written (plus (v off) (v ix))) params [] [ix, end]
      copy = loop cell done
      unit = N.FusedEntry True
      mode = Core.DirectIOVal
      context = setup unit IM.empty
      setup entryMode reps f =
        let fs = M.singleton self f
            info = Closure.UnitInfo IM.empty (A.letBodyDemands fs) M.empty IM.empty (IM.singleton 1 (Std.length (A.parameters f), mode)) M.empty reps
         in Closure.Context fs IS.empty IM.empty (M.singleton "()" (1, 0)) N.emptyBindings entryMode WW.emptyCodegenFacts info
      checkedFn ctx fn = do
        let sig s = case M.lookup H.v_compareString s (Lower.declarations ctx []) of
              T.Nothing -> case runtimeSignature s of
                T.Nothing -> NativeHelpers.helperSignature s
                found -> found
              found -> found
            verify = checked . verifyLow sig
            (_, clean) = NCG.cleanLowResult (Specialize.specialize fn)
        checkHelperPaths verify fn
        checkInput verify (NCG.specializedInput clean)
      caller f known actual = do
        let ctx = context f
            emit vs = Lower.callIO ctx (Closure.localScope params vs known) Lower.Return self f mode actual
        (fn, supply) <- checked (Closure.entryFunction "caller" False (replicate 5 LGc) [LGc] emit Closure.initial)
        checkedFn ctx fn
        pure (fn, supply)
      entry f supply@(Closure.Supply _ jobs _ _ _ _) name = do
        [(s, ts, build)] <- pure [(sym, tys, b) | Closure.Job sym tys b <- jobs, H.unpack sym == name]
        (fn, _) <- checked (Closure.entryFunction s False ts [LGc] build supply)
        checkedFn (context f) fn
        pure fn
      blocks (LowFunction _ _ _ _ bs) = bs
      code fn = [o | LowBlock _ _ ops _ <- blocks fn, o <- ops]
      tails fn = [H.unpack name | LowBlock _ _ _ (LTail (LSymbol name) _) <- blocks fn]
      forced fn = [r | LCall _ (LSymbol name) [(LGc, LReg r)] <- code fn, H.unpack name == "mlf.force"]
      calls fn = [H.unpack name | LCall _ (LSymbol name) _ <- code fn]
      hot = H.unpack (Lower.readyIOSymbol self)
      cold = H.unpack (Lower.ioSymbol self)
      full = [0 .. 4]
  assert "only bounded, fused executing workers with a lazy slot" $
    Lower.readyIO (context copy) mode copy
      && not (Lower.readyIO (setup (N.RootEntry True [] [] [] []) IM.empty copy) mode copy)
      && not (Lower.readyIO (context copy) Core.DirectIOAct copy)
      && not (Lower.readyIO (context copy) mode (worker (bind (op T.PReadDoubleArray [v src, v ix]) cell IR.RepDouble (ret (v cell))) params [] []))
      && not (Lower.readyIO (context copy) mode (worker (A.functionBody copy) params [] params))
      && not (Lower.readyIO (context copy) mode (worker (foldl' (\b _ -> IR.CLet done IR.RepInt (IR.CInt 0) b) (A.functionBody copy) [1 .. 600 :: Int]) params [] []))
  (unknown, jobs) <- caller copy [] args
  assert "demand order precedes the lazy entry" (forced unknown == [4, 2] && tails unknown == [cold])
  guarded <- entry copy jobs cold
  let guards = [(x, y, slow) | LowBlock _ [] [LCall [(y, LGc)] (LSymbol s) [(LGc, LReg x)], LUnary bits LI64 (LBitcast LGc) (LReg r), LCmp test LI64 LNe (LReg b) (LImm 0)] (LBranch (LReg c) _ (LowEdge slow [])) <- blocks guarded, H.unpack s == "mlf_peek", r == y, b == bits, c == test]
  case guards of
    [(0, a, j), (1, b, k), (3, c, l)] ->
      assert "peek only lazy slots, branch immediately, pass canonical handles, keep originals on miss" $
        j == k
          && k == l
          && 0 `elem` forced guarded
          && 1 `elem` forced guarded
          && [[r | (LGc, LReg r) <- xs] | LowBlock _ _ _ (LTail (LSymbol name) xs) <- blocks guarded, H.unpack name == hot] == [[a, b, 2, c, 4]]
    _ -> fail "unexpected peek dispatch"
  ready <- entry copy jobs hot
  assert "ready self tail, base-only bulk copy and offset word loop" $
    tails ready == [hot]
      && null (forced ready)
      && "mlf_peek" `notElem` calls ready
      && length [() | LCall _ (LSymbol s) [(LPtr, _), (LPtr, _), (LI64, _)] <- code ready, H.unpack s == "memmove"] == 1
      && length [() | LStore LI64 _ _ 0 <- code ready] == 2
      && length [() | LStore LI8 _ _ 0 <- code ready] == 2
  (direct, _) <- caller copy [0, 1, 3] args
  assert "the strict slots are evaluated in order before a direct ready transfer" (forced direct == [4, 2] && tails direct == [hot])
  (bottom, _) <- caller copy full (take 3 args ++ [op T.PQuotInt [v off, IR.CInt 0], v ix])
  assert "a possibly failing lazy expression stays suspended" (tails bottom == [cold])
  let captured = worker (bind readByte cell IR.RepInt (put (v ix) cell)) (tail params) [src] [ix]
  (miss, _) <- caller captured (tail full) (tail args)
  (hit, _) <- caller captured full (tail args)
  assert "all implicit captures must be ready" (tails miss == [cold] && tails hit == [hot])
  let near = worker (body cell done (plus (v off) (IR.CInt 0))) params [] [ix, end]
      scalar fn = "memmove" `notElem` calls fn && null [() | LStore LI64 _ _ _ <- code fn]
  forM_ (near : [loop byte written | (byte, written) <- [(end, done), (off, done), (ix, done), (cell, end), (cell, off), (cell, ix), (cell, cell)]]) $ \f -> do
    (_, pending) <- caller f full args
    fn <- entry f pending hot
    let specialized = Specialize.specialize fn
        (_, clean) = NCG.cleanLowResult specialized
    assert "a different address or shadowed copy binder stays scalar" (all scalar [fn, specialized, clean])
  let reps = IM.fromList [(IR.xNameId p, IR.RepInt) | p <- tail params]
      single = worker (bind readByte cell IR.RepInt (op T.PWriteByteArray [v src, v ix, v cell])) params [] [ix]
      handoff = worker (bind readByte cell IR.RepInt again) params [] [ix, end]
      forward rest = worker (bind (put (v ix) ix) done IR.RepPtr rest) params [] [ix, end]
      stages = forward (bind (IR.mkApp (v delta) args) cell IR.RepPtr again)
  forM_ [IM.empty, reps] $ \hints -> do
    let eligible f = Lower.readyIO (setup unit hints f) mode f
    assert "count distinct array operands independently of slot representations" $
      eligible copy && eligible handoff && eligible stages && not (eligible single || eligible (forward again))
  let ctx = context copy
      readTable = op T.PReadIntTable [v src, v ix]
      write t key val = bind (op T.PWriteIntTable [t, key, val]) done IR.RepPtr (ret (v cell))
      update = write (v src) (v ix)
      emit want body' = do
        let exit = if want then Lower.DirectResult Lower.Return else Lower.IOAction T.Nothing Lower.Return
            go vs = Lower.lower ctx (Closure.localScope [src, ix, delta] vs []) exit (bind readTable cell IR.RepInt body')
        (fn, _) <- checked (Closure.entryFunction "update" False [LGc, LGc, LGc] [LGc] go Closure.initial)
        checkedFn ctx fn
        pure fn
      rejects t key term = case Lower.tableUpdate ctx cell t key term of
        T.Nothing -> True
        _ -> False
      sumExpr = plus (v cell) (v delta)
  forM_ [sumExpr, plus (v delta) (v cell)] $ \expr -> do
    fn <- emit True (update expr)
    assert "evaluate table, key and increment in order and return the previous value" $
      forced fn == [0, 1, 2]
        && calls fn == replicate 3 "mlf.force" ++ ["mlf_add_int_table"]
        && [r | LCall [(r, LGc)] (LSymbol s) _ <- code fn, H.unpack s == "mlf_add_int_table"] == [r | LowBlock _ _ _ (LRet [LReg r]) <- blocks fn]
  descriptor <- emit False (update sumExpr)
  assert "building the next action cannot perform an update" ("mlf_add_int_table" `notElem` calls descriptor)
  let complex = plus (v ix) (IR.CInt 1)
  assert "distinct, shadowed or computed keys, changed table, and dependencies on old are excluded" $
    all (rejects (v src) (v ix)) [write (v dst) (v ix) sumExpr, write (v src) (v off) sumExpr, update (plus (v cell) (plus (v cell) (IR.CInt 1)))]
      && rejects (v src) (v cell) (write (v src) (v cell) sumExpr)
      && rejects (v src) complex (write (v src) complex sumExpr)

  scalarWorkers

scalarWorkers :: IO ()
scalarWorkers = do
  let [f, a, b, x, y, p, q, z, r] = [T.XName k "leaf" | k <- [1 .. 9]]
      v = IR.CVar
      op t = IR.mkApp (IR.CPrim t)
      convert n = op T.PIntToDouble [v n]
      body = IR.CLet x IR.RepDouble (convert a) (IR.CLet y IR.RepDouble (convert b) (op T.PAddDouble [v x, v y]))
      work ps caps term = A.WorkerFunction ps term caps (S.singleton a) (A.EntryDemand [a] False)
      leaf = work [a, b] [] body
      fs = M.singleton f leaf
      entry = W.PrivateEntry "leaf" False False [] [W.PBoxedStrict 0 a, W.PBoxedLazy 1 b] [D.ForceParam 0] [LGc, LGc] 0 0 W.RetDouble [LF64] IS.empty
      reps = IM.fromList ([(k, IR.RepDouble) | k <- [4, 5, 8, 9]] ++ [(k, IR.RepInt) | k <- [2, 3, 6, 7]])
      info = Closure.UnitInfo IM.empty (A.letBodyDemands fs) M.empty (IM.singleton 1 entry) IM.empty M.empty reps
      ctx = Closure.Context fs IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry True) WW.emptyCodegenFacts info
      sig s = case runtimeSignature s of
        T.Nothing -> NativeHelpers.helperSignature s
        found -> found
      verify = checked . verifyLow sig
      emit tys outs fn = do
        (raw@(LowFunction _ _ _ _ bs), _) <- checked (Closure.entryFunction "caller" False tys outs fn Closure.initial)
        checkHelperPaths verify raw
        let (_, clean) = NCG.cleanLowResult (Specialize.specialize raw)
        checkInput verify (NCG.specializedInput clean)
        pure [i | LowBlock _ _ ops _ <- bs, i <- ops]
      forces ops = [i | LCall _ (LSymbol s) [(LGc, LReg i)] <- ops, H.unpack s == "mlf.force"]
  assert "closed scalar proof rejects shadowing, captures, recursion and excess depth" $
    Lower.inlineDoubleLeaf ctx leaf
      && not
        ( any
            (Lower.inlineDoubleLeaf ctx)
            [ work [a, a] [] body,
              work [a, b] [p] body,
              work [a, b] [] (IR.CLet b IR.RepDouble (convert a) (v b)),
              work [a, b] [] (IR.mkApp (v f) [v a, v b]),
              work [a, b] [] (foldl' (\d _ -> op T.PSqrtDouble [d]) body [1 .. 128 :: Int])
            ]
        )
  forM_ [([], v q, [0, 1]), ([1], v q, [0]), ([], IR.CInt 1, [0])] $ \(known, lastArg, expected) -> do
    ops <- emit [LGc, LGc] [LF64] $ \vs -> do
      d <- Lower.evaluateDouble ctx (Closure.localScope [p, q] vs known) (IR.mkApp (v f) [v p, lastArg])
      Build.close (LRet [d])
    assert "strict prefix first, lazy argument only at demand, no call or reboxing" $
      forces ops == expected
        && length [() | LBin _ LF64 LFAdd _ _ <- ops] == 1
        && null [() | LCall _ (LSymbol s) _ <- ops, H.unpack s `elem` ["leaf", "mlf_double"]]
  let plus i j = op T.PAddInt [i, j]
      readAt i n rest = op T.PIOBind [op T.PReadDoubleArray [v a, i], IR.CLam n IR.RepDouble rest]
      writeAt i d = op T.PWriteDoubleArray [v a, i, d]
      array known term = emit [LGc, LGc, LGc] [LGc] $ \vs -> Lower.lower ctx (Closure.localScope [a, p, q] vs known) Lower.DirectWorker term
  -- A ready Bool in raw Core must fail in (+), even for a zero offset.
  -- Specialization can add another tag test and a join on the cold path.
  forM_ [2, 6] $ \bits -> do
    let adds k = [(i, [("mlf_add_int", [bits, 2 * k + 1])]) | i <- [plus (v p) (IR.CInt k), plus (IR.CInt k) (v p)]]
    forM_ ((v p, []) : adds 1 ++ adds 0) $ \(ix, expected) -> do
      let term = readAt ix z (writeAt (IR.CInt 0) (v z))
          lower vs = Lower.lower ctx (Closure.addLocal (Closure.localScope [a] vs [0]) p (LImm bits) True) Lower.DirectWorker term
          check fn@(LowFunction _ _ _ _ bs) = do
            verify fn
            let cold l = case [b | b@(LowBlock j _ _ _) <- bs, j == l] of
                  [LowBlock _ _ ops exit] ->
                    [(H.unpack s, [n | (LGc, LImm n) <- args]) | LCall _ (LSymbol s) args <- ops] ++ case exit of
                      LBranch _ _ (LowEdge m _) -> cold m
                      LJump (LowEdge m _) -> cold m
                      LTrap -> []
                      _ -> error "missing index trap"
                  _ -> error "missing index block"
            assert "non-SmallInt index checks addition before bounds" (cold 0 == expected ++ [("mlf_bounds_failure", [])])
      (fn, _) <- checked (Closure.entryFunction "index" False [LGc] [LGc] lower Closure.initial)
      checkHelperPaths check fn
      checkInput check (NCG.specializedInput (snd (NCG.cleanLowResult (Specialize.specialize fn))))
  forM_ [-1024, 0, 1, 1024] $ \k -> do
    let ix = plus (v p) (IR.CInt k)
        term = readAt ix z (readAt (v p) r (writeAt (plus (IR.CInt k) (v p)) (op T.PAddDouble [v z, v r])))
    ops <- array [] term
    let (prefix, _) = break (\i -> case i of LCall _ (LSymbol s) _ -> H.unpack s == "mlf_double"; _ -> False) ops
        n = if k == 0 then 1 else 2
    assert "one handle, length, tag and backing store, reuse the checked read address" $
      forces prefix == [0, 1]
        && length [() | LLoad _ LI64 _ 0 <- prefix] == 1
        && length [() | LLoad _ LPtr _ 8 <- prefix] == 1
        && length [() | LBin _ LI64 LAShr _ _ <- prefix] == 1
        && length [() | LCmp _ LI64 LULt _ _ <- prefix] == n
        && case ([i | LLoad _ LF64 (LReg i) 0 <- prefix], [i | LStore LF64 _ (LReg i) 0 <- ops]) of
          ([i, _], [_, j]) -> i == j
          _ -> False
  -- A second lazy subscript may force between two accesses to the first.
  separated <- array [] (readAt (v p) z (readAt (v q) r (writeAt (v p) (v r))))
  assert "two index demands follow the array in order" (take 3 (forces separated) == [0, 1, 2])
  zero <- array [0] (readAt (IR.CInt 0) z (readAt (v q) r (writeAt (IR.CInt 0) (v r))))
  let (before, after) = break (\i -> forces [i] == [2]) zero
      cells ops = [d | LLoad d LPtr (LReg 0) 8 <- ops]
  assert "reload zero's backing store after forcing the second index" $
    case (cells before, cells after, [d | LStore LF64 _ (LReg d) 0 <- after]) of
      ([old], new : _, [_, dst]) -> old /= new && new == dst
      _ -> False
  forM_ [IR.CInt (-1), IR.CInt 4611686018427387904, plus (v p) (IR.CInt 1025), plus (v p) (IR.CInt minBound)] $ \i -> do
    ops <- array [0, 1] (readAt i z (writeAt i (v z)))
    assert "unsupported indices retain checked scalar lowering" (length [() | LCall _ (LSymbol s) _ <- ops, H.unpack s == "mlf_bounds_failure"] == 3)

-- z is unused in the scalar body. Its type can erase from the input key.
leafPair convert ty =
  let [f, x, z, y, w] = [T.XName k "leaf" | k <- [1160 .. 1164]]
      int = T.XCon "Int" []
      double = T.XCon "Double" []
      fn = T.XArrow int (T.XArrow ty double)
      decl = T.DataDecl "Pair" ["a", "b"] [T.ConstructorDecl "Pair" [T.Parameter "a", T.Parameter "b"]]
      lam a b = T.XAbs a int . T.XAbs b ty
      v = T.XVarTerm
      op p ts = foldl' T.XApp (T.XPrimitive p ts)
      test = op T.PLtInt [] [v x, T.XIntTerm 0]
      base = if convert then op T.PIntToDouble [] [v x] else op T.PIfThenElse [double] [test, T.XDoubleTerm 1, T.XDoubleTerm 2]
      -- Large enough to survive the earlier Core inliner.
      rhs = lam x z (foldl' (\d _ -> op T.PAddDouble [] [d, T.XDoubleTerm 1]) base [1 .. 9 :: Int])
      call = T.XApp (T.XApp (v f) (v y)) (v w)
      use = lam y w (op T.PMulDouble [] [call, call])
   in T.XWithData [decl] (T.XLetRec [(f, fn, rhs)] (T.XApp (T.XApp (T.XConstructor "Pair" [fn, fn]) (v f)) use))

-- Only the result of the boxed equality on this counter may choose
-- the exit edge. The decrement consumes the same incoming slot.
counterTest :: H.Int -> H.Int -> [LowInst] -> Bool
counterTest i cond ops = case ops of
  [LCall [(v, LGc)] (LSymbol f) [(LGc, LReg a), (LGc, LImm 1)], LCmp r LGc LEq (LReg x) (LImm 6)] ->
    H.unpack f == "mlf_eq_int" && (a, x, r) == (i, v, cond)
  _ -> False

decrement :: H.Int -> H.Int -> LowInst -> Bool
decrement i next inst = case inst of
  LCall [(r, LGc)] (LSymbol f) [(LGc, LReg a), (LGc, LImm 3)] -> H.unpack f == "mlf_sub_int" && (a, r) == (i, next)
  _ -> False

-- A wide call may spill incoming arguments. Its entire recurrence, including
-- the rotation of simultaneously live values, stays in a single CFG.
doubleTailWorkers :: IO ()
doubleTailWorkers = do
  let name i = T.XName i "slot"
      [self, n, arg, tmp, ans] = map name [1 .. 5]
      ds = map name [10 .. 20]
      params = n : ds
      var = IR.CVar
      op p = IR.mkApp (IR.CPrim p)
      ret x = op T.PIOReturn [x]
      test = op T.PEqInt [var n, IR.CInt 0]
      dec = op T.PSubInt [var n, IR.CInt 1]
      rotate = tail ds ++ [head ds]
      again xs = IR.mkApp (var self) (dec : xs)
      step = op T.PIfThenElse [test, ret (IR.CInt 17), again (map var rotate)]
      input = op T.PIntToDouble [var arg]
      actual = var arg : replicate 11 (var tmp)
      caller rhs args rest = IR.CLet tmp IR.RepDouble rhs (op T.PIOBind [IR.mkApp (var self) args, IR.CLam ans IR.RepInt rest])
      use = ret (var ans)
      context body rep captures mode =
        let f = A.WorkerFunction params body captures (S.singleton n) (A.EntryDemand [n] True)
            fs = M.singleton self f
            reps = IM.fromList ([(2, IR.RepInt), (3, rep), (4, IR.RepDouble)] ++ [(IR.xNameId p, IR.RepDouble) | p <- ds])
            info = Closure.UnitInfo IM.empty (A.letBodyDemands fs) M.empty IM.empty (IM.singleton 1 (12, mode)) M.empty reps
         in Closure.Context fs IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry True) WW.emptyCodegenFacts info
      ctx = context step IR.RepInt [] Core.DirectIOVal
      scope vs = Closure.localScope [arg] vs []
      source = caller input actual use
      plan c e = case Lower.loopProducer c (scope [LReg 0]) e of
        T.Nothing -> False
        T.Just _ -> True
      sig s = case M.lookup H.v_compareString s (Lower.declarations ctx []) of
        T.Nothing -> case runtimeSignature s of
          T.Nothing -> NativeHelpers.helperSignature s
          found -> found
        found -> found
      verify fn = checked (verifyLow sig fn)
      emit vs = Lower.lower ctx (scope vs) Lower.DirectWorker source
      loopName = H.unpack (Lower.loopSymbol self)
  assert "closed recurrence with a proven producer" (plan ctx source)
  (callerFn@(LowFunction _ _ _ _ cs), supply@(Closure.Supply _ jobs _ _ _ _)) <- checked (Closure.entryFunction "enter" False [LGc] [LGc] emit Closure.initial)
  verify callerFn
  checkHelperPaths verify callerFn
  case cs of
    LowBlock 0 [] [LCall [(v, LGc)] (LSymbol peek) [(LGc, LReg 0)], LUnary b LI64 (LBitcast LGc) (LReg a), LUnary c LI1 (LTrunc LI64) (LReg k)] (LBranch (LReg cond) (LowEdge ready []) (LowEdge slow [])) : more -> do
      assert "peek, then independently test the small Int tag before any force" (H.unpack peek == "mlf_peek" && [v, b, c] == [a, k, cond])
      (d, ops, _) <- checkedConversion v ready more
      case ops of
        [LCall [(_, LGc)] (LSymbol callee) ((LGc, LReg y) : args)] ->
          assert "only one coordinate computation before the typed call" $
            H.unpack callee == loopName && y == v && length args == 11 && [i | (LF64, LReg i) <- args] == replicate 11 d
        _ -> fail "unexpected typed call"
      assert "miss uses only the boxed worker" $
        [H.unpack s | LowBlock l _ ops _ <- more, l == slow, LCall _ (LSymbol s) _ <- ops, take 7 (H.unpack s) == "mlf.io."] == [H.unpack (Lower.ioSymbol self)]
    _ -> fail "unexpected readiness guard"
  case [(s, args, body) | Closure.Job s args body <- jobs, H.unpack s == loopName] of
    [(symbol, types, body)] -> do
      (fn@(LowFunction _ _ formals _ blocks), _) <- checked (Closure.entryFunction symbol False types [LGc] body supply)
      verify fn
      checkHelperPaths verify fn
      case blocks of
        [LowBlock 0 [] [] (LJump (LowEdge header vs)), LowBlock h ((i, LGc) : ps) headOps (LBranch (LReg cond) (LowEdge stop []) (LowEdge stepId [])), LowBlock end [] [] (LRet [LImm 35]), LowBlock back [] [sub] (LJump (LowEdge h1 (LReg next : xs)))] -> do
          let regs = [r | (r, LF64) <- ps]
          assert "all eleven LF64 arguments rotate simultaneously on one typed jump" $
            header == h
              && h == h1
              && end == stop
              && back == stepId
              && length ps == 11
              && length regs == 11
              && map (typeCode . snd) formals == map typeCode (LGc : replicate 11 LF64)
              && length vs == 12
              && length xs == 11
              && [r | LReg r <- vs] == map fst formals
              && [r | LReg r <- xs] == tail regs ++ [head regs]
              && counterTest i cond headOps
              && decrement i next sub
        _ -> fail "self edge must be a block jump"
    _ -> fail "expected exactly one private loop"
  let bottom = op T.PPanic [IR.CString "not demanded"]
      blocked = [caller bottom actual use, caller (IR.CDouble (0 / 0)) actual use, caller input (tail actual) use, caller input actual (ret (var tmp)), caller input (var arg : bottom : drop 2 actual) use, caller (foldl' (\v _ -> op T.PSqrtDouble [v]) input [1 .. 50000 :: Int]) actual use]
  forM_ blocked $ \term -> assert "reject missing evidence, escape, NaN, bottom and deep spines" (not (plan ctx term))
  forM_ [context step IR.RepPtr [] Core.DirectIOVal, context step IR.RepInt [arg] Core.DirectIOVal, context step IR.RepInt [] Core.DirectIOAct, context (again (map var (tail ds))) IR.RepInt [] Core.DirectIOVal, context (op T.PIfThenElse [test, ret (var (head ds)), step]) IR.RepInt [] Core.DirectIOVal] $ \c ->
    assert "no hints, captures, actions, partial calls or escaping doubles" (not (plan c source))

  -- sqrt (intToDouble k) can produce a default NaN before the first
  -- read of a different payload. Only the read is known WHNF in the
  -- ordinary update callback, regardless of operand order.
  forM_ [False, True] $ \mul -> forM_ [False, True] $ \left -> do
    let [src, a, d, x] = map name [21 .. 24]
        readAt = op T.PReadDoubleArray [var a, IR.CInt 0]
        write = op T.PWriteDoubleArray [var a, IR.CInt 1, var d]
        operands acc sample = if left then [sample, acc] else [acc, sample]
        update = op (if mul then T.PMulDouble else T.PAddDouble) (operands (var d) (var x))
        go = IR.mkApp (var self) [var a, dec, update]
        expr = op T.PIfThenElse [test, write, op T.PIOBind [readAt, IR.CLam x IR.RepDouble go]]
        work body order = A.WorkerFunction [a, n, d] body [] (S.fromList IR.compareXName order) (A.EntryDemand order True)
        f = work expr [n]
        fs = M.singleton self f
        reps = IM.fromList [(2, IR.RepInt), (3, IR.RepInt), (23, IR.RepDouble), (24, IR.RepDouble), (25, IR.RepDouble), (26, IR.RepDouble), (27, IR.RepDouble), (28, IR.RepDouble), (29, IR.RepInt), (30, IR.RepDouble)]
        info = Closure.UnitInfo IM.empty (A.letBodyDemands fs) M.empty IM.empty (IM.singleton 1 (3, Core.DirectIOVal)) M.empty reps
        cold = Closure.Context fs IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry True) WW.emptyCodegenFacts info
        loop worker = Lower.doubleLoop cold self worker (Lower.loopReps cold worker)
        check fn = do
          let findSig s = case M.lookup H.v_compareString s (Lower.declarations cold []) of
                T.Just decl -> T.Just decl
                T.Nothing -> sig s
              checkOne = checked . verifyLow findSig
          checkOne fn
          checkHelperPaths checkOne fn
        seed = op T.PSqrtDouble [input]
        start = op T.PIOBind [IR.mkApp (var self) [var src, IR.CInt 50000, seed], IR.CLam ans IR.RepPtr (ret (IR.CInt 17))]
        produce vs = Lower.lower cold (Closure.localScope [src, arg] vs []) Lower.DirectWorker start
        arithmetic code = case code of
          LFMul -> mul
          LFAdd -> not mul
          _ -> False
    case loop (work expr [n, d]) of
      T.Nothing -> pure ()
      _ -> fail "strict floating update must keep the ordinary path"
    (producer@(LowFunction _ _ _ _ entryBlocks), _) <- checked (Closure.entryFunction "seed" False [LGc, LGc] [LGc] produce Closure.initial)
    check producer
    case entryBlocks of
      LowBlock 0 [] [LCall [(k, LGc)] (LSymbol peek) [(LGc, LReg 1)], LUnary w LI64 (LBitcast LGc) (LReg p), LUnary tag LI1 (LTrunc LI64) (LReg w1)] (LBranch (LReg c) (LowEdge good []) (LowEdge miss [])) : remaining -> do
        assert "seed uses the independently checked Int" (H.unpack peek == "mlf_peek" && [p, w1, c] == [k, w, tag] && good /= miss)
        (v, ops, end) <- checkedConversion k good remaining
        case (ops, end) of
          ([LUnary z LF64 LFSqrt (LReg v1), LCall [(_, LGc)] (LSymbol target) [(LGc, LReg 0), (LGc, LImm 100001), (LF64, LReg z1)]], LRet [LImm 35]) ->
            assert "seed enters the LF64 slot without changing NaN bits" (H.unpack target == loopName && [v1, z1] == [v, z])
          _ -> fail "missing computed seed"
      _ -> fail "seed readiness guard"
    case loop f of
      T.Nothing -> fail "missing typed array loop"
      T.Just (Closure.Job sym tys body) -> do
        (fn, state@(Closure.Supply _ todo _ _ (Closure.EntryTable _ _ _ shared _ _) _)) <- checked (Closure.entryFunction sym False tys [LGc] body Closure.initial)
        check fn
        case (todo, M.toList shared, Lower.callbackKey cold [1] [d, x] T.Nothing update) of
          ([Closure.Job cb [LPtr, LGc] build], [(key, cached)], T.Just expected) -> do
            assert "only x is ready in the single interned callback" (H.unpack cb == H.unpack cached && key == expected && take 3 (reverse key) == [2, 2, 2])
            checkReadLoop operands arithmetic (H.unpack cb) fn
            (callback, _) <- checked (Closure.entryFunction cb False [LPtr, LGc] [LGc] build state)
            check callback
            checkUpdate left mul arithmetic callback
          _ -> fail "first miss and boxed recurrence must use one callback"

    -- The ordinary Int let demands d before bits. The comparison itself
    -- does not publish that force. Losing it changes the operand kept in
    -- the SSE2 destination of the lazy result after the non-tail call.
    let [outerD, outerX, bits, y, other] = map name [27 .. 31]
        after body = op T.PIOBind [op T.PReadDoubleArray [var src, IR.CInt 0], IR.CLam outerX IR.RepDouble body]
        call k v body = op T.PIOBind [IR.mkApp (var self) [var src, k, IR.CDouble 0], IR.CLam v IR.RepPtr body]
        combine v = op (if mul then T.PMulDouble else T.PAddDouble) (operands (var v) (var outerX))
        choose t = op T.PIfThenElse [op T.PLtDouble [var outerD, op T.PIntToDouble [t]], call (IR.CInt 1) other (ret (var outerX)), call (IR.CInt 1) ans (ret (combine outerD))]
        rhs = op T.PDoubleToBits [var outerX]
        branch = choose (var bits)
        sc = Closure.localScope [src, outerD] [LReg 0, LReg 1] []
        accepts e = case Lower.loopProducer cold sc (after e) of
          T.Just _ -> True
          T.Nothing -> False
    case A.letBodyDemands fs branch of
      A.LetDemands demand _ -> assert "d precedes the Int binder" (map IR.xNameId (A.demandNames demand) == [27, 29])
    assert "the same read and branches without a let still qualify" (accepts (choose rhs))
    assert "reject a producer that skips the force before the Int let" (not (accepts (IR.CLet bits IR.RepInt rhs branch)))

    -- A successful peek of the counter must not make pick eager after
    -- the call. Both edges must capture only x as ready, never y.
    let pick = op T.PIfThenElse [op T.PEqInt [var arg, IR.CInt 0], var outerD, var outerX]
        resultExpr = combine y
        guarded = after (call (var arg) ans (IR.CLet y IR.RepDouble pick (ret resultExpr)))
        emitGuard vs = Lower.lower cold (Closure.localScope [src, outerD, arg] vs [1]) Lower.DirectWorker guarded
    (outerFn@(LowFunction _ _ _ _ bs), Closure.Supply _ _ _ _ (Closure.EntryTable _ _ _ cache _ _) _) <- checked (Closure.entryFunction "guard" False [LGc, LGc, LGc] [LGc] emitGuard Closure.initial)
    check outerFn
    let calls = [(H.unpack target, args) | LowBlock _ _ ops _ <- bs, LCall _ (LSymbol target) args <- ops]
        thunks = [H.unpack cb | ("mlf.allocate.thunk.fill.2", (LPtr, LSymbol cb) : _) <- calls]
    case Lower.callbackKey cold [0] [outerX, y] T.Nothing resultExpr of
      T.Just key -> case [H.unpack cb | (k, cb) <- M.toList cache, k == key] of
        [cb] -> assert "peek must not escape into a lazy result" (length (filter ((== loopName) . fst) calls) == 1 && thunks == replicate 2 cb)
        _ -> fail "missing result callback"
      _ -> fail "missing result key"

    -- A second miss must rebuild the deferred let with exactly the
    -- earlier read, without promoting the accumulator or replaying IO.
    unless (mul || left) $ do
      let [u, y] = map name [25, 26]
          scaled = op T.PMulDouble [var x, var d]
          total = op T.PAddDouble [var y, var u]
          again2 = IR.mkApp (var self) [var a, dec, total]
          second = op T.PIOBind [op T.PReadDoubleArray [var a, IR.CInt 1], IR.CLam y IR.RepDouble again2]
          between = IR.CLet u IR.RepDouble scaled second
          two = op T.PIfThenElse [test, write, op T.PIOBind [readAt, IR.CLam x IR.RepDouble between]]
      case loop (work two [n]) of
        T.Nothing -> fail "missing two-read recurrence"
        T.Just (Closure.Job sym tys body) -> do
          (fn@(LowFunction _ _ _ _ bs), Closure.Supply _ cbs _ _ (Closure.EntryTable _ _ _ cache _ _) _) <- checked (Closure.entryFunction sym False tys [LGc] body Closure.initial)
          check fn
          let key ns e = case Lower.callbackKey cold [1] ns T.Nothing e of
                T.Just k -> [H.unpack v | (k1, v) <- M.toList cache, k == k1]
                _ -> []
              reads = [(v, t, f) | LowBlock _ [] ops (LBranch (LReg c) (LowEdge t []) (LowEdge f [])) <- bs, LLoad v LF64 _ 0 : LCmp r LF64 LFOEq (LReg l) (LReg h) : [] <- [drop (length ops - 2) ops], length ops `elem` [3, 4], [c, v, v] == [r, l, h]]
          case (reads, key [d, x] scaled, key [u, y] total) of
            ([(rx, _, _), (ry, fast, miss)], [scale], [add]) -> do
              assert "one thunk body for each expression" (length cbs == 2 && scale /= add)
              case ([(j, a0, i, acc) | LowBlock j [(a0, LGc), (i, LGc), (acc, LF64)] _ _ <- bs], [j | LowBlock j [(_, LGc), (_, LGc), (_, LGc)] _ _ <- bs], [(ops, k) | LowBlock j [] ops k <- bs, j == miss], [(ops, k) | LowBlock j [] ops k <- bs, j == fast]) of
                ( [(h, a0, i, acc)],
                  [coldHead],
                  [ ( [ LCall [(by, LGc)] (LSymbol fy) [(LF64, LReg ry1)],
                        LCall [(bd, LGc)] (LSymbol fd) [(LF64, LReg d1)],
                        LCall [(bx, LGc)] (LSymbol fx) [(LF64, LReg rx1)],
                        LCall [(th, LGc)] (LSymbol f) [(LPtr, LSymbol sc), (LGc, LReg d2), (LGc, LReg x2)],
                        sub,
                        LCall [(sum1, LGc)] (LSymbol g) [(LPtr, LSymbol ad), (LGc, LReg t), (LGc, LReg y2)],
                        LCall [(ni, LGc)] (LSymbol fi) [(LGc, LReg di)],
                        LCall [(nd, LGc)] (LSymbol fs1) [(LGc, LReg s1)]
                        ],
                      LJump (LowEdge toCold [LReg a1, LReg n1, LReg d4])
                      )
                    ],
                  [([LBin raw LF64 LFMul (LReg x3) (LReg d3), sub1, LBin final LF64 LFAdd (LReg y3) (LReg z)], LJump (LowEdge toHot [LReg a2, LReg n2, LReg d5]))]
                  ) -> do
                    assert "only rebox original leaves, preserve the shared thunk on the slow edge" $
                      map H.unpack [fy, fd, fx, f, g, fi, fs1] == replicate 3 "mlf_double" ++ replicate 2 "mlf.allocate.thunk.fill.2" ++ replicate 2 "mlf.force"
                        && map H.unpack [sc, ad] == [scale, add]
                        && [ry1, d1, rx1, d2, x2, t, y2, s1] == [ry, acc, rx, bd, bx, th, by, sum1]
                        && [x3, d3, y3, z] == [rx, acc, ry, raw]
                    assert "the two-read miss carries the forced update, the hit carries the sum" $
                      [toCold, a1, n1, d4, toHot, a2, d5] == [coldHead, a0, ni, nd, h, a0, final] && decrement i di sub && decrement i n2 sub1
                _ -> fail "unexpected two-read recovery"
            _ -> fail "ordinary lazy capture masks must also survive the second miss"

-- Check both loop headers and every successor. In particular, tie the
-- branch to the payload load, and both boxed jumps to the same closure.
checkReadLoop :: (H.Int -> H.Int -> [H.Int]) -> (LowBin -> Bool) -> String -> LowFunction -> IO ()
checkReadLoop operands arithmetic callback fn = do
  let bounds start arr index prefix failure = case prefix of
        LowBlock j [] (LCall [(base, LGc)] (LSymbol f) [(LGc, LReg a)] : ops) (LBranch (LReg c) (LowEdge ok []) (LowEdge bad []))
          | j == start && a == arr && H.unpack f == "mlf.force" && arrayTrap bad failure ->
              if arrayBounds base index c ops then pure (ok, base, index) else fail "unchecked index"
        _ -> fail "array force or trap"
      header isRaw start block stop trap store step err = case block of
        LowBlock j [(a, LGc), (i, LGc), (acc, ty)] ops (LBranch (LReg cond) (LowEdge done []) (LowEdge again [])) -> do
          assert "only a zero counter exits" (j == start && sameType ty (if isRaw then LF64 else LGc) && counterTest i cond ops)
          (w, base, k) <- bounds done a 1 stop trap
          case store of
            LowBlock w1 [] writes (LRet [LImm 12]) | w == w1 -> do
              (d, rest) <- case (isRaw, writes) of
                (True, xs) -> pure (acc, xs)
                (False, LCall [(r, LGc)] (LSymbol f) [(LGc, LReg v)] : LLoad z LF64 (LReg p) 0 : xs)
                  | H.unpack f == "mlf.force" && v == acc && r == p -> pure (z, xs)
                _ -> fail "missing boxed accumulator"
              case splitAt 2 rest of
                (addr, [LStore LF64 (LReg q) (LReg dest) 0]) | d == q && arrayCell base k dest addr -> pure ()
                _ -> fail "wrong accumulator store"
            _ -> fail "missing loop exit"
          (r, source, ix) <- bounds again a 0 step err
          pure (a, i, acc, r, source, ix)
        _ -> fail "loop header or slots"
      boxed a i acc x ops end = case (ops, end) of
        ( [ sub,
            LCall [(th, LGc)] (LSymbol alloc) [(LPtr, LSymbol cb), (LGc, LReg d), (LGc, LReg v)],
            LCall [(n1, LGc)] (LSymbol f) [(LGc, LReg next)],
            LCall [(d1, LGc)] (LSymbol g) [(LGc, LReg delayed)]
            ],
          LJump (LowEdge target [LReg a1, LReg n2, LReg d2])
          ) -> do
            assert "box callback captures, decrement and both forces feed the jump" $
              decrement i next sub
                && map H.unpack [alloc, cb, f, g] == ["mlf.allocate.thunk.fill.2", callback, "mlf.force", "mlf.force"]
                && [d, v, delayed, a1, n2, d2] == [acc, x, th, a, n1, d1]
            pure target
        _ -> fail "boxed update or back edge"
  case fn of
    LowFunction
      _
      False
      [(0, LGc), (1, LGc), (2, LF64)]
      [LGc]
      [ LowBlock 0 [] [] (LJump (LowEdge h [LReg 0, LReg 1, LReg 2])),
        head1,
        w1,
        e1,
        s1,
        r1,
        t1,
        LowBlock rd [] load (LBranch (LReg c) (LowEdge yes []) (LowEdge no [])),
        LowBlock miss [] (LCall [(x, LGc)] (LSymbol bx) [(LF64, LReg z)] : LCall [(d, LGc)] (LSymbol bd) [(LF64, LReg u)] : slow) slowEnd,
        LowBlock fast [] [sub, LBin sum1 LF64 code (LReg l) (LReg r)] (LJump (LowEdge j [LReg a1, LReg next, LReg result])),
        head2,
        w2,
        e2,
        s2,
        r2,
        t2,
        LowBlock rd2 [] load2 (LJump (LowEdge join [LReg obj])),
        LowBlock cont [(val, LGc)] back backEnd
        ] -> do
        (a, i, acc, k, base, ix) <- header True h head1 w1 e1 s1 r1 t1
        case splitAt 1 load of
          (addr, [LLoad raw LF64 (LReg ptr) 0, LCmp ok LF64 LFOEq (LReg lo) (LReg hi)]) ->
            assert "ordered branch, first miss and raw jump use this load" $
              arrayCell base ix ptr addr
                && [k, raw, raw, ok, yes, no, raw, acc] == [rd, lo, hi, c, fast, miss, z, u]
                && map H.unpack [bx, bd] == ["mlf_double", "mlf_double"]
                && decrement i next sub
                && arithmetic code
                && [l, r] == operands acc raw
                && [j, a1, result] == [h, a, sum1]
          _ -> fail "unexpected ordered read"
        target <- boxed a i d x slow slowEnd
        (b, m, acc2, k2, base2, ix2) <- header False target head2 w2 e2 s2 r2 t2
        case splitAt 1 load2 of
          (addr, [LLoad raw LF64 (LReg ptr) 0, LCall [(box, LGc)] (LSymbol f) [(LF64, LReg v)]]) ->
            assert "boxed read flows to the continuation" (arrayCell base2 ix2 ptr addr && H.unpack f == "mlf_double" && [k2, raw, box, join] == [rd2, v, obj, cont])
          _ -> fail "unexpected boxed read"
        target2 <- boxed b m acc2 val back backEnd
        assert "never re-enter the raw loop" (target == target2)
    _ -> fail "array loop control flow"

checkUpdate :: Bool -> Bool -> (LowBin -> Bool) -> LowFunction -> IO ()
checkUpdate left mul arithmetic fn = do
  case fn of
    LowFunction
      _
      False
      [(0, LPtr), (1, LGc)]
      [LGc]
      [LowBlock 0 [] [LLoad d LGc (LReg 0) 8, LLoad x LGc (LReg 0) 16, a, b, c, LBin out LF64 code (LReg lhs) (LReg rhs), LCall [(box, LGc)] (LSymbol wrap) [(LF64, LReg v)]] (LRet [LReg ret])] -> do
        assert "box exactly the ordered update" (arithmetic code && H.unpack wrap == "mlf_double" && [v, ret] == [out, box])
        case (if left then (b, c, a) else (a, b, c)) of
          (LCall [(r, LGc)] (LSymbol f) [(LGc, LReg captured)], LLoad acc LF64 (LReg p) 0, LLoad sample LF64 (LReg q) 0) ->
            assert "only d needs force, in source order" $
              H.unpack f == "mlf.force" && [captured, p, q] == [d, r, x] && [lhs, rhs] == (if left then [sample, acc] else [acc, sample])
          _ -> fail "expected one force between capture and payload loads"
    _ -> fail "unexpected update callback"
  -- On unspecialized mlf.force, x lives in a spill slot across force d, so
  -- SSE2 folds it as d op stack[x]. On specialized mlf.force.deferred, the
  -- cold-call FP saver keeps x in a register on the hot path and saves/reloads
  -- it only around the out-of-line cold call, emitting register-register x op d
  -- (dual-NaN payload selection is unspecified per IEEE-754-2008 §6.2.3 / tests/ncg-object/instructions.c:82).
  forM_ [(X64Phys.ABISysV64, 7, 0), (X64Phys.ABIWin64, 1, 32)] $ \(abi, env, slot) ->
    forM_ [("mlf.force", NCG.helperInput fn), ("mlf.force.deferred", NCG.specializedInput (Specialize.specialize fn))] $ \(forceName, input) -> do
      stream <- X64Fixup.stream <$> checked (X64Lower.lowerInput abi (X64Verify.StrictReturns (const T.Nothing)) input)
      let keep i = case i of
            X64Phys.XLoad {} -> True
            X64Phys.XStore {} -> True
            X64Phys.XAddSD {} -> True
            X64Phys.XMulSD {} -> True
            X64Phys.XAddSDM {} -> True
            X64Phys.XMulSDM {} -> True
            X64Phys.XMovSD {} -> True
            X64Phys.XJmpSym {} -> True
            _ -> False
          deferred = forceName == "mlf.force.deferred"
          op i = case i of
            X64Phys.XAddSD (X64Phys.XMM 0) (X64Phys.XMM 1) -> (not left || deferred) && not mul
            X64Phys.XMulSD (X64Phys.XMM 0) (X64Phys.XMM 1) -> (not left || deferred) && mul
            X64Phys.XAddSDM (X64Phys.XMM 0) (X64Phys.R 4) off -> left && not deferred && not mul && off == slot
            X64Phys.XMulSDM (X64Phys.XMM 0) (X64Phys.R 4) off -> left && not deferred && mul && off == slot
            _ -> False
      assert "force d remains in the physical callback" ([H.unpack f | X64Phys.XCallSym f <- stream] == [forceName])
      case filter keep stream of
        X64Phys.XLoad 64 (X64Phys.R 0) (X64Phys.R e) 8 : X64Phys.XLoad 64 (X64Phys.R x) (X64Phys.R e1) 16 : rest -> do
          assert "capture d in rax and x separately" (e == env && e1 == env && x /= 0)
          case rest of
            [X64Phys.XLoad 64 (X64Phys.XMM t) (X64Phys.R src) 0, X64Phys.XStore 64 (X64Phys.XMM u) (X64Phys.R 4) off, X64Phys.XLoad 64 (X64Phys.XMM 0) (X64Phys.R 0) 0, i, X64Phys.XJmpSym wrap] ->
              assert "d op stack[x]" (left && not deferred && src == x && t == u && off == slot && op i && H.unpack wrap == "mlf_double")
            [X64Phys.XLoad 64 (X64Phys.XMM 0) (X64Phys.R src) 0, X64Phys.XLoad 64 (X64Phys.XMM 1) (X64Phys.R 0) 0, i, X64Phys.XJmpSym wrap, X64Phys.XStore 64 (X64Phys.XMM 0) (X64Phys.R 4) off, X64Phys.XLoad 64 (X64Phys.XMM 0) (X64Phys.R 4) off1] ->
              assert "x op d with cold-call FP save" (left && deferred && src == x && off == slot && off1 == slot && op i && H.unpack wrap == "mlf_double")
            [X64Phys.XLoad 64 (X64Phys.XMM 0) (X64Phys.R 0) 0, X64Phys.XLoad 64 (X64Phys.XMM 1) (X64Phys.R src) 0, i, X64Phys.XJmpSym wrap] ->
              assert "d op x" (not left && src == x && op i && H.unpack wrap == "mlf_double")
            _ -> fail "unexpected SSE2 arithmetic"
        _ -> fail "unexpected x86 capture order"

-- Code sharing must not identify independent environments, hints or workers.
callbackKeys :: IO ()
callbackKeys = do
  let [a, b, c, d, f, g] = [T.XName i "local" | i <- [1 .. 6]]
      worker captures = A.WorkerFunction [d] (IR.CVar d) captures S.empty (A.EntryDemand [] True)
      table = M.fromList IR.compareXName [(f, worker [c]), (g, worker [])]
      info = Closure.UnitInfo IM.empty (A.letBodyDemands M.empty) M.empty IM.empty IM.empty M.empty IM.empty
      ctx = Closure.Context table IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry False) WW.emptyCodegenFacts info
      key flags names param expr = case Lower.callbackKey ctx flags names param expr of
        T.Nothing -> Nothing
        T.Just xs -> Just xs
      sub x y = IR.CApp (IR.CApp (IR.CPrim T.PSubInt) (IR.CVar x)) (IR.CVar y)
      ref = key [1] [a, b] T.Nothing (sub a b)
  assert "same body and order with fresh identities" (ref /= Nothing && ref == key [1] [c, d] T.Nothing (sub c d))
  assert "different order, entry facts and capture modes stay distinct" $
    all
      (/= ref)
      [ key [1] [b, a] T.Nothing (sub a b),
        key [0] [a, b] T.Nothing (sub a b),
        key [] [a] (T.Just b) (sub a b)
      ]
  assert "private implicit captures prevent sharing" (key [] [c] T.Nothing (IR.CVar f) == Nothing)
  assert "closed worker ids stay distinct from slots" $
    key [] [c] T.Nothing (IR.CVar g) /= key [] [c] T.Nothing (IR.CVar c)
  assert "different signed zeroes do not alias" $
    key [] [] T.Nothing (IR.CDouble (-0.0)) /= key [] [] T.Nothing (IR.CDouble 0.0)
  assert "budget rejects large trees" $
    key [] [] T.Nothing (foldl IR.CApp (IR.CPrim T.PAddInt) (replicate 32 (IR.CInt 1))) == Nothing

  -- Drive both registrations through the same unit's cache and inspect
  -- each callback separately, in both orders, for arguments and captures.
  let reps = IM.fromList [(1, IR.RepDouble), (2, IR.RepPtr)]
      unit = Closure.UnitInfo IM.empty (A.letBodyDemands M.empty) M.empty IM.empty IM.empty M.empty reps
      local = Closure.Context M.empty IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry False) WW.emptyCodegenFacts unit
      register captured x =
        let rhs = IR.CApp (IR.CPrim T.PSqrtDouble) (IR.CVar x)
         in if captured then Lower.callback local [x] (T.Just d) rhs else Lower.callback local [] (T.Just x) rhs
  forM_ [False, True] $ \captured ->
    forM_ [[a, b], [b, a]] $ \order -> do
      let emit _ = mapM_ (register captured) order >> Build.close (LRet [])
      (_, supply@(Closure.Supply _ jobs _ _ _ _)) <- checked (Closure.entryFunction "register" False [] [] emit Closure.initial)
      assert "distinct callback representations never share code" (length jobs == 2)
      forM_ (zip order (reverse jobs)) $ \(arg, Closure.Job name args body) -> do
        (LowFunction _ _ _ _ blocks, _) <- checked (Closure.entryFunction name False args [LGc] body supply)
        let ops = concat [xs | LowBlock _ _ xs _ <- blocks]
            checks = [() | LCall _ (LSymbol s) _ <- ops, H.unpack s == "mlf_prim1"]
            roots = [() | LUnary _ LF64 LFSqrt _ <- ops]
        assert "callback selects checks by its own slot" $
          if IR.xNameId arg == IR.xNameId a then length roots == 1 && null checks else null roots && length checks == 1

-- Native counterpart of OptimizationLLVM's checked Pair identities. XElim
-- also gives a legal Int argument whose binder still erases to RepPtr.
callbackCache :: IO ()
callbackCache = do
  let int = T.XCon "Int" []
      bool = T.XCon "Bool" []
      tv = T.XTyVar 1142
      poly = T.XForall tv int (T.XVar tv)
      decl = T.DataDecl "Pair" ["a", "b"] [T.ConstructorDecl "Pair" [T.Parameter "a", T.Parameter "b"]]
      pair result first second =
        let fn (ty, _) = T.XArrow ty (result ty)
            lam i (ty, body) = let n = T.XName i "x" in T.XAbs n ty (body (T.XVarTerm n))
            ctor = T.XConstructor "Pair" [fn first, fn second]
         in T.XWithData [decl] (T.XApp (T.XApp ctor (lam 1140 first)) (lam 1141 second))
      identities ty = pair id (int, id) (ty, id)
      convert v = T.XApp (T.XPrimitive T.PDoubleToBits []) (T.XApp (T.XPrimitive T.PIntToDouble []) v)
      conversions = pair (const int) (int, convert)
      -- Only the lazy, forwarded z changes representation. The two
      -- checked terms have the same erased input key and one array.
      ioPair withRun ty =
        let [f, a, n, z, u, b, m, w, y] = [T.XName i "arg" | i <- [1150 .. 1158]]
            array = T.XCon "ByteArray" []
            unit = T.XCon "()" []
            pairTy = T.XCon "Pair" [ty, ty]
            io t = T.XCon "IO" [t]
            [input, other, byte] = [T.XName i "byte" | i <- [1159 .. 1161]]
            extra i = if withRun then T.XAbs i array else id
            fn t = foldr T.XArrow (io t) ([array, int, ty] ++ [array | withRun])
            lam buf ix arg body = T.XAbs buf array (T.XAbs ix int (T.XAbs arg ty body))
            v = T.XVarTerm
            op p ts = foldl' T.XApp (T.XPrimitive p ts)
            both t t' x x' = T.XApp (T.XApp (T.XConstructor "Pair" [t, t']) x) x'
            one = T.XIntTerm 1
            next = foldl' T.XApp (v f) $ [v a, op T.PSubInt [] [v n, one], v z] ++ [v input | withRun]
            store value = op T.PIOBind [unit, ty] [op T.PWriteByteArray [] [v a, T.XIntTerm 0, value], T.XAbs u unit next]
            load = op T.PReadByteArray [] [v input, T.XIntTerm 0]
            step = if withRun then op T.PIOBind [int, ty] [load, T.XAbs byte int (store (v byte))] else store one
            rhs = lam a n z $ extra input (op T.PIfThenElse [io ty] [op T.PLtInt [] [v n, one], op T.PIOReturn [ty] [v z], step])
            call = foldl' T.XApp (v f) $ [v b, v m, v w] ++ [v other | withRun]
            finish = T.XAbs y ty (op T.PIOReturn [pairTy] [both ty ty (v y) (v y)])
            use = lam b m w $ extra other (op T.PIOBind [ty, pairTy] [call, finish])
         in T.XWithData [decl] (T.XLetRec [(f, fn ty, rhs)] (both (fn ty) (fn pairTy) (v f) use))
      inspect inspectBody expected term = do
        c <- checked (Checked.check term)
        k <- checked (LLVM.checkedInputKey False c)
        unit <- LLVM.preparedNativeUnit <$> checked (LLVM.prepareChecked False c)
        let collect _ acc (LowFunction n _ _ _ blocks) = T.Right ((H.unpack n, [i | LowBlock _ _ ops _ <- blocks, i <- ops]) : acc)
        Lower.Lowered functions _ _ _ <- checked (Lower.foldNative collect [] unit)
        let names = map fst functions
        inspectBody functions
        forM_ expected $ \(prefix, count) -> do
          let actual = length (filter (isPrefixOf prefix) names)
          assert ("cold entry count " ++ prefix ++ show (actual, count)) (actual == count)
        N.NativeObject bytes _ _ <- checked =<< NCG.emitObject unit
        digest <- P.byteArrayDigest bytes
        pure (c, k, bytes, digest)
      cold = inspect (const (pure ()))
      callbacks count = cold [("mlf.callback.", count)]
      ioWorker = cold [("mlf.io.worker.", 1), ("mlf.io.ready.", 0)] . ioPair False
      byteWorker = inspect checkRun [("mlf.io.ready.", 1)] . ioPair True
      checkRun functions =
        assert "erased checked worker reaches the guarded byte run" $
          not (null [() | (name, ops) <- functions, "mlf.io.ready." `isPrefixOf` name, LCmp _ LPtr LNe _ _ <- ops])
      verify dir hit (term, _, bytes, digest) = do
        let lower unit = if hit then fail "unexpected native cache miss" else NCG.emitObject unit
        Cache.ObjectResult obj hash reused prepared _ _ _ <-
          checked =<< Cache.emitCachedObject lower [] (H.literal (replicate 64 'a')) "callbacks" (H.literal dir) term
        assert "native cache hit level" (reused == hit && not prepared)
        assert "cached object digest differs from cold" (hash == digest)
        P.byteArrayEqual obj bytes >>= assert "cached object differs from cold"
      comparePair shared a@(_, k, bs, h) b@(_, k', bs', h') = do
        assert "native input keys" ((k == k') == shared)
        same <- P.byteArrayEqual bs bs'
        assert "native cold objects and digests" (same == shared && (h == h') == shared)
        base <- getTemporaryDirectory
        forM_ [(a, b), (b, a)] $ \(first, second) ->
          bracket (openBinaryTempFile base "mlf-callbacks") (removeFile . fst) $ \(path, handle) -> do
            hClose handle
            let dir = path ++ ".cache"
            bracket (createDirectory dir) (const (removeDirectoryRecursive dir)) $ \_ -> do
              verify dir False first
              verify dir shared second
              verify dir True first
              verify dir True second
  ii <- callbacks 1 (identities int)
  ib <- callbacks 1 (identities bool)
  comparePair True ii ib
  ci <- callbacks 1 (conversions (int, convert))
  cp <- callbacks 2 (conversions (poly, \v -> convert (T.XTypeApp v T.XElim)))
  comparePair False ci cp
  zi <- ioWorker int
  zs <- ioWorker (T.XCon "String" [])
  comparePair True zi zs
  bi <- byteWorker int
  bs <- byteWorker (T.XCon "String" [])
  comparePair True bi bs
  let leaf convert = inspect (checkLeaf convert) [("mlf.parts.", 1)] . leafPair convert
      checkLeaf convert functions = do
        let ops = concat [xs | (name, xs) <- functions, "mlf.lambda." `isPrefixOf` name]
            calls = [H.unpack f | LCall _ (LSymbol f) _ <- ops]
            adds = [() | LBin _ LF64 LFAdd _ _ <- ops]
        assert "both calls in the checked consumer inline" (not (null ops) && not (any (isPrefixOf "mlf.parts.") calls) && (not convert || length adds == 18))
      string = T.XCon "String" []
  -- An erased Int/Ptr difference, then a hint-bearing unit with two
  -- different pointer types and two calls inside the scalar consumer.
  forM_ [(False, int), (True, T.XCon "Pair" [int, int])] $ \(convert, ty) -> do
    li <- leaf convert ty
    ls <- leaf convert string
    comparePair True li ls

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
            sumVars xs = foldl1 (\a b -> IR.mkApp (IR.CPrim T.PAddInt) [a, b]) (map IR.CVar xs)
            lazyKeep p xs = IR.mkApp (IR.CPrim T.PIfThenElse) [IR.mkApp (IR.CPrim T.PLtInt) [p, IR.CInt (-1)], sumVars xs, p]
            narrowBody = IR.mkApp (IR.CPrim T.PIfThenElse) [IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, n0], buildNarrowCall n0 wideCall, lazyKeep n0 np]
            wideBody = IR.mkApp (IR.CPrim T.PIfThenElse) [IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, w0], narrowCall, lazyKeep w0 wp]
            mkLam ps b = foldr (\p acc -> IR.CLam p IR.RepPtr acc) b ps
            escName = T.XName 702 "esc5"
            escFn = T.XName 703 "fn"
            rootCall =
              IR.mkApp
                (IR.CPrim T.PAddInt)
                [ IR.mkApp (IR.CVar nName) (replicate 5 (IR.CInt 3)),
                  IR.CApp (IR.CVar escName) (IR.CVar nName)
                ]
            program =
              IR.CLetRec
                [ (nName, IR.RepPtr, mkLam np narrowBody),
                  (wName, IR.RepPtr, mkLam wp wideBody),
                  (escName, IR.RepPtr, IR.CLam escFn IR.RepPtr (IR.mkApp (IR.CVar escFn) (replicate 5 (IR.CInt 2))))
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
        insts <- Arm64Fixup.stream <$> checked (Arm64Lower.lowerInput abi ArmVerify.OptInPublicPair (NCG.specializedInput (Specialize.specialize fn)))
        pure
          ( any (\i -> case i of Arm64Phys.ABTail s -> H.unpack s == targetSym; _ -> False) insts,
            any (\i -> case i of Arm64Phys.ABL s -> H.unpack s == targetSym; _ -> False) insts,
            insts
          )
      hasX64Tail cc targetSym fn = do
        insts <- X64Fixup.stream <$> checked (X64Lower.lowerInput cc (X64Verify.StrictReturns (const T.Nothing)) (NCG.specializedInput (Specialize.specialize fn)))
        pure
          ( any (\i -> case i of X64Phys.XJmpSym s -> H.unpack s == targetSym; _ -> False) insts,
            any (\i -> case i of X64Phys.XCallSym s -> H.unpack s == targetSym; _ -> False) insts,
            insts
          )
      findFn label fns = case [fn | fn@(LowFunction n _ _ _ _) <- fns, H.unpack n == label] of
        [fn] -> pure fn
        _ -> fail ("missing lowered function " ++ label)
      emitProdPrivate rawFs targetName = do
        let entries = W.finalizePrivateEntries M.empty IS.empty IS.empty rawFs (IR.CInt 0) WW.emptyPlan
            info = Closure.UnitInfo IM.empty (A.letBodyDemands rawFs) M.empty entries IM.empty M.empty IM.empty
            ctx = Closure.Context rawFs IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry False) WW.emptyCodegenFacts info
            decls = Lower.declarations ctx []
        case (M.lookup IR.compareXName targetName rawFs, IM.lookup (IR.xNameId targetName) entries) of
          (T.Just f, T.Just priv) -> do
            let enter values = do
                  local <- Build.checked (Lower.privateScope ctx f priv values)
                  Lower.lowerForReturn ctx local targetName (W.peReturn priv) (A.functionBody f)
            (fn, _) <- checked (Closure.entryFunction (W.peSymbol priv) False (W.peArgTypes priv) (W.peRetTypes priv) enter Closure.initial)
            checked (NCG.validate decls fn)
            pure fn
          _ -> fail ("missing production private entry for " ++ show (IR.xNameId targetName))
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

  -- Also verify raw unoptimized Core (bypassing Core.optimizeProgramCore) through production W.finalizePrivateEntries + Lower.privateScope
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
    narrowTail <- emitProdPrivate rawFs nName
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
    narrowTail <- emitProdPrivate rawFs nName
    wideFn <- emitProdPrivate rawFs wName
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
    narrowTail <- emitProdPrivate rawFs nName
    wideFn <- emitProdPrivate rawFs wName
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
    loweredChain <- emitProdPrivate succFs nName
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

checkWaveB1Invariants :: IO ()
checkWaveB1Invariants = do
  -- 1. P1-1: FusedEntry vs LibraryEntry vs RootEntry closed-world canonical facts,
  --    C-runtime constructor exclusions (:, (,), MLFStackFrame), erased newtypes, and INDIRECT alias.
  let mkName i s = T.XName i s
      tags =
        M.fromList
          H.v_compareString
          [ ("Wrap", (17, 1)),
            ("BoxA", (18, 1)),
            ("BoxB", (19, 1)),
            (":", (3, 2)),
            ("(,)", (4, 2)),
            ("MLFStackFrame", (7, 2)),
            ("NewBox", (20, 1)),
            ("LeftC", (21, 1)),
            ("RightC", (22, 1))
          ]
      fams =
        M.fromList
          H.v_compareString
          [ ("Wrap", (1, 1)),
            ("BoxA", (2, 1)),
            ("BoxB", (3, 1)),
            ("LeftC", (4, 2)),
            ("RightC", (4, 2))
          ]
      ntFacts = CF.fromFrontendMetadata tags [] [("NewBoxTy", "NewBox", "")]
      cgFacts = WW.CodegenFacts ntFacts IM.empty IM.empty
      -- Closed program constructing Wrap 1, (:) 1 2, (,) 1 2, MLFStackFrame 1 2, NewBox 1 eagerly:
      x = mkName 10 "x"
      eagerRoot =
        IR.CLet
          (mkName 11 "w")
          IR.RepPtr
          (IR.CApp (IR.CCon "Wrap") (IR.CInt 1))
          ( IR.CLet
              (mkName 12 "c")
              IR.RepPtr
              (IR.mkApp (IR.CCon ":") [IR.CInt 1, IR.CInt 2])
              ( IR.CLet
                  (mkName 13 "t")
                  IR.RepPtr
                  (IR.mkApp (IR.CCon "(,)") [IR.CInt 1, IR.CInt 2])
                  ( IR.CLet
                      (mkName 14 "sf")
                      IR.RepPtr
                      (IR.mkApp (IR.CCon "MLFStackFrame") [IR.CInt 1, IR.CInt 2])
                      (IR.CApp (IR.CCon "NewBox") (IR.CInt 1))
                  )
              )
          )
      planFor entryKind =
        W.planPrivate entryKind tags fams IM.empty cgFacts IS.empty IS.empty IM.empty IM.empty M.empty eagerRoot
      W.PrivatePlan _ fusedCanon = planFor (N.FusedEntry False)
      W.PrivatePlan _ libCanon = planFor (N.LibraryEntry "libA" 0 1 [] [] [])
      W.PrivatePlan _ rootCanon = planFor (N.RootEntry False [] [] [] [])
      toMb (T.Just v) = Just v
      toMb T.Nothing = Nothing
  assert "P1-1 FusedEntry infers canonical strict bit for closed Wrap and excludes :, (,), MLFStackFrame, NewBox" $
    toMb (M.lookup H.v_compareString "Wrap" fusedCanon) == Just [True]
      && toMb (M.lookup H.v_compareString ":" fusedCanon) == Nothing
      && toMb (M.lookup H.v_compareString "(,)" fusedCanon) == Nothing
      && toMb (M.lookup H.v_compareString "MLFStackFrame" fusedCanon) == Nothing
      && toMb (M.lookup H.v_compareString "NewBox" fusedCanon) == Nothing
  assert "P1-1 LibraryEntry and RootEntry keep empty canonical inferred field facts" $
    M.null libCanon && M.null rootCanon
  -- INDIRECT alias counterexample: `a` is suspended as a lazy thunk (not demanded on else branch),
  -- `b = a` copies the thunk pointer, then the `then` branch forces `a` (updating heap thunk to INDIRECT)
  -- and stores the un-updated alias `b` into `Wrap b`. `inferNativeFields False` MUST NOT mark `Wrap` canonical strict.
  let p = mkName 20 "p"
      a = mkName 21 "a"
      b = mkName 22 "b"
      indirectBody =
        IR.CLet
          a
          IR.RepPtr
          (IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar p, IR.CInt 1])
          ( IR.CLet
              b
              IR.RepPtr
              (IR.CVar a)
              ( IR.mkApp
                  (IR.CPrim T.PIfThenElse)
                  [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, IR.CVar p],
                    IR.mkSeqCore IR.RepPtr (IR.CVar a) (IR.CApp (IR.CCon "Wrap") (IR.CVar b)),
                    IR.CApp (IR.CCon "Wrap") (IR.CInt 0)
                  ]
              )
          )
      fAlias = mkName 23 "fAlias"
      aliasFs = M.singleton fAlias (A.WorkerFunction [p] indirectBody [] S.empty (A.EntryDemand [] True))
      canonAlias = W.inferNativeFields False tags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty (W.workerArities aliasFs) aliasFs (IR.CInt 0)
  assert "P1-1 INDIRECT alias (suspended a, alias b=a, branch seq a (Wrap b)) must NOT be inferred canonical strict" $
    toMb (M.lookup H.v_compareString "Wrap" canonAlias) == Nothing

  -- 2. P1-3: Non-exhaustive CPR case on Choice2 lowers cleanly via emitPartsCase with mlf_match_failure + LTrap
  do
    let choiceFn = mkName 30 "mkChoice"
        p0 = mkName 31 "n"
        p1 = mkName 32 "x"
        choiceBody =
          IR.mkApp
            (IR.CPrim T.PIfThenElse)
            [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CVar p0, IR.CInt 1],
              IR.mkApp
                (IR.CPrim T.PIfThenElse)
                [IR.mkApp (IR.CPrim T.PLtInt) [IR.CVar p1, IR.CInt 0], IR.CApp (IR.CCon "LeftC") (IR.CVar p1), IR.CApp (IR.CCon "RightC") (IR.CVar p1)],
              IR.mkApp (IR.CVar choiceFn) [IR.mkApp (IR.CPrim T.PSubInt) [IR.CVar p0, IR.CInt 1], IR.CVar p1]
            ]
        lv = mkName 33 "v"
        rootExpr =
          IR.CLetRec
            [(choiceFn, IR.RepPtr, IR.CLam p0 IR.RepPtr (IR.CLam p1 IR.RepPtr choiceBody))]
            ( IR.CCase
                (IR.mkApp (IR.CVar choiceFn) [IR.CInt 2, IR.CInt 5])
                T.Nothing
                IR.RepPtr
                [IR.CoreAlt (T.XConstructorPattern "LeftC" [T.Just lv]) (IR.CVar lv)]
            )
        unit = N.PreparedNativeUnit (N.prepareBody rootExpr tags [["LeftC", "RightC"]] WW.emptyCodegenFacts N.emptyBindings) (N.FusedEntry False)
    Lower.NativeStream decls firstStep <- checked (Lower.streamNative unit)
    let drain acc step = case step of
          T.Left err -> fail (H.unpack err)
          T.Right (Lower.Complete _ _ _) -> pure (reverse acc)
          T.Right (Lower.Emit fn rest) -> do
            checked (NCG.validate decls fn)
            drain (fn : acc) rest
    fns <- drain [] firstStep
    let hasParts = any (\(LowFunction n _ _ _ _) -> H.unpack n == "mlf.parts.30") fns
        hasTrapInBody =
          any
            ( \(LowFunction n _ _ _ blocks) ->
                H.unpack n == "mlf.unit.body"
                  && any
                    ( \(LowBlock _ _ ops term) ->
                        case term of
                          LTrap -> any (\op -> case op of LCall _ (LSymbol s) _ -> H.unpack s == "mlf_match_failure"; _ -> False) ops
                          _ -> False
                    )
                    blocks
            )
            fns
    assert "P1-3 non-exhaustive CPR case keeps mlf.parts.30, traps via mlf_match_failure + LTrap, and omits zero-ref boxed adapter mlf.worker.30" $
      hasParts && hasTrapInBody && all (\(LowFunction n _ _ _ _) -> H.unpack n /= "mlf.worker.30") fns

  -- 3. P1-4: Same physical return [LGc] with DIFFERENT semantic ReturnConv demotes mutual SCC to RetBoxed
  --    (RetProd "BoxA" vs RetProd "BoxB", AND RetProd "BoxA" vs RetBoxed), while matching RetProd stays unboxed.
  do
    let mkSpec n p ret =
          WW.WorkerSpec
            n
            False
            (D.WorkerDemand [D.HeadStrict] [p] True D.CprTop)
            [WW.ParamBoxedStrict 0 p]
            [D.ForceParam 0]
            [IR.RepPtr]
            ret
            True
        fnA = mkName 40 "semA"
        fnB = mkName 41 "semB"
        fnC = mkName 42 "semC"
        fnD = mkName 43 "semD"
        fnE = mkName 44 "semE"
        fnF = mkName 45 "semF"
        pa = mkName 50 "pa"
        pb = mkName 51 "pb"
        pc = mkName 52 "pc"
        pd = mkName 53 "pd"
        pe = mkName 54 "pe"
        pf = mkName 55 "pf"
        mkMutual f1 p1 f2 ctor =
          IR.mkApp
            (IR.CPrim T.PIfThenElse)
            [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, IR.CVar p1],
              IR.CApp (IR.CVar f2) (IR.mkApp (IR.CPrim T.PSubInt) [IR.CVar p1, IR.CInt 1]),
              IR.CApp (IR.CCon ctor) (IR.CVar p1)
            ]
        semFs =
          M.fromList
            IR.compareXName
            [ (fnA, A.WorkerFunction [pa] (mkMutual fnA pa fnB "BoxA") [] S.empty (A.EntryDemand [pa] True)),
              (fnB, A.WorkerFunction [pb] (mkMutual fnB pb fnA "BoxB") [] S.empty (A.EntryDemand [pb] True)),
              (fnC, A.WorkerFunction [pc] (mkMutual fnC pc fnD "BoxA") [] S.empty (A.EntryDemand [pc] True)),
              (fnD, A.WorkerFunction [pd] (IR.CApp (IR.CVar fnC) (IR.CVar pd)) [] S.empty (A.EntryDemand [pd] True)),
              (fnE, A.WorkerFunction [pe] (mkMutual fnE pe fnF "BoxA") [] S.empty (A.EntryDemand [pe] True)),
              (fnF, A.WorkerFunction [pf] (mkMutual fnF pf fnE "BoxA") [] S.empty (A.EntryDemand [pf] True))
            ]
        x1 = mkName 56 "x1"
        semRoot =
          IR.CLet
            (mkName 57 "u1")
            IR.RepPtr
            (IR.CCase (IR.CApp (IR.CVar fnA) (IR.CInt 2)) T.Nothing IR.RepPtr [IR.CoreAlt (T.XConstructorPattern "BoxA" [T.Just x1]) (IR.CVar x1)])
            ( IR.CLet
                (mkName 58 "u2")
                IR.RepPtr
                (IR.CCase (IR.CApp (IR.CVar fnB) (IR.CInt 2)) T.Nothing IR.RepPtr [IR.CoreAlt (T.XConstructorPattern "BoxB" [T.Just x1]) (IR.CVar x1)])
                ( IR.CLet
                    (mkName 59 "u3")
                    IR.RepPtr
                    (IR.CCase (IR.CApp (IR.CVar fnC) (IR.CInt 2)) T.Nothing IR.RepPtr [IR.CoreAlt (T.XConstructorPattern "BoxA" [T.Just x1]) (IR.CVar x1)])
                    (IR.CCase (IR.CApp (IR.CVar fnE) (IR.CInt 2)) T.Nothing IR.RepPtr [IR.CoreAlt (T.XConstructorPattern "BoxA" [T.Just x1]) (IR.CVar x1)])
                )
            )
        retBoxA = WW.ReturnProd2 "BoxA" [(D.CprWhnf, IR.RepPtr)]
        retBoxB = WW.ReturnProd2 "BoxB" [(D.CprWhnf, IR.RepPtr)]
        specs =
          M.fromList
            IR.compareXName
            [ (fnA, mkSpec fnA pa retBoxA),
              (fnB, mkSpec fnB pb retBoxB),
              (fnC, mkSpec fnC pc retBoxA),
              (fnD, mkSpec fnD pd WW.ReturnBoxed),
              (fnE, mkSpec fnE pe retBoxA),
              (fnF, mkSpec fnF pf retBoxA)
            ]
        handPlan = WW.WorkerWrapperPlan specs M.empty CF.emptyFacts IM.empty IM.empty
        entries = W.finalizePrivateEntries tags IS.empty IS.empty semFs semRoot handPlan
        isBoxed nid = case IM.lookup nid entries of
          T.Just e -> case W.peReturn e of W.RetBoxed -> True; _ -> False
          T.Nothing -> False
        isBoxA nid = case IM.lookup nid entries of
          T.Just e -> case W.peReturn e of W.RetProd c _ 1 -> H.unpack c == "BoxA"; _ -> False
          T.Nothing -> False
    assert "P1-4 same physical [LGc] with distinct semantic constructors (BoxA vs BoxB, BoxA vs Boxed) demotes SCC to RetBoxed while matching BoxA<->BoxA stays RetProd" $
      isBoxed 40 && isBoxed 41 && isBoxed 42 && isBoxed 43 && isBoxA 44 && isBoxA 45

  -- 4. P1-4 / #702 Stage 3B: Native/Verify.hs (verifyLowWithPolicy True) & Arm64 MachineVerify
  --    (StrictReturns) admit all 9 symmetric 64-bit private dual-return shapes
  --    ({LGc, LI64, LF64} x {LGc, LI64, LF64}), while rejecting public dual-return,
  --    indirect dual-return, non-whitelisted shapes (LPtr, narrow ints), and undeclared defs.
  do
    let nineShapes =
          [ ("mlf.parts.gg", "mlf.parts.gg_call", [LGc, LGc]),
            ("mlf.parts.ig", "mlf.parts.ig_call", [LI64, LGc]),
            ("mlf.parts.gi", "mlf.parts.gi_call", [LGc, LI64]),
            ("mlf.parts.ii", "mlf.parts.ii_call", [LI64, LI64]),
            ("mlf.parts.gf", "mlf.parts.gf_call", [LGc, LF64]),
            ("mlf.parts.fg", "mlf.parts.fg_call", [LF64, LGc]),
            ("mlf.parts.if", "mlf.parts.if_call", [LI64, LF64]),
            ("mlf.parts.fi", "mlf.parts.fi_call", [LF64, LI64]),
            ("mlf.parts.ff", "mlf.parts.ff_call", [LF64, LF64])
          ]
        mkDualDef (nm, _, [t0, t1]) =
          LowFunction nm False [(0, t0), (1, t1)] [t0, t1] [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
        mkDualDef _ = error "expected dual shape"
        mkDualCaller (nm, callNm, [t0, t1]) =
          LowFunction
            callNm
            True
            [(0, t0), (1, t1)]
            [t0]
            [LowBlock 0 [] [LCall [(2, t0), (3, t1)] (LSymbol nm) [(t0, LReg 0), (t1, LReg 1)]] (LRet [LReg 2])]
        mkDualCaller _ = error "expected dual shape"
        pubDual =
          LowFunction "pub_pair" True [(0, LGc), (1, LGc)] [LGc, LGc] [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
        pubDualFP =
          LowFunction "pub_pair_fp" True [(0, LF64), (1, LF64)] [LF64, LF64] [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
        privDualOk = mkDualDef ("mlf.parts.gg", "mlf.parts.gg_call", [LGc, LGc])
        privDualOkFP = mkDualDef ("mlf.parts.ff", "mlf.parts.ff_call", [LF64, LF64])
        privDualBadPtr =
          LowFunction "mlf.parts.bad_ptr" False [(0, LPtr), (1, LGc)] [LPtr, LGc] [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
        privDualBadPtr2 =
          LowFunction "mlf.parts.bad_ptr2" False [(0, LGc), (1, LPtr)] [LGc, LPtr] [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
        privDualBadNarrow =
          LowFunction "mlf.parts.bad_i32" False [(0, LI32), (1, LF64)] [LI32, LF64] [LowBlock 0 [] [] (LRet [LReg 0, LReg 1])]
        indirectDualCall =
          LowFunction
            "call_ind_dual"
            False
            [(0, LPtr), (1, LGc)]
            [LGc]
            [LowBlock 0 [] [LCall [(2, LGc), (3, LGc)] (LReg 0) [(LGc, LReg 1)]] (LRet [LReg 2])]
        indirectDualCallFP =
          LowFunction
            "call_ind_dual_fp"
            False
            [(0, LPtr), (1, LF64)]
            [LF64]
            [LowBlock 0 [] [LCall [(2, LF64), (3, LF64)] (LReg 0) [(LF64, LReg 1)]] (LRet [LReg 2])]
        sigMap =
          M.fromList
            H.v_compareString
            ( [ ("pub_pair", Signature [LGc, LGc] [LGc, LGc]),
                ("pub_pair_fp", Signature [LF64, LF64] [LF64, LF64]),
                ("mlf.parts.bad_ptr", Signature [LPtr, LGc] [LPtr, LGc]),
                ("mlf.parts.bad_ptr2", Signature [LGc, LPtr] [LGc, LPtr]),
                ("mlf.parts.bad_i32", Signature [LI32, LF64] [LI32, LF64]),
                ("call_ind_dual", Signature [LPtr, LGc] [LGc]),
                ("call_ind_dual_fp", Signature [LPtr, LF64] [LF64])
              ]
                ++ concatMap
                  (\(nm, callNm, ts@(t0 : _)) -> [(nm, Signature ts ts), (callNm, Signature ts [t0])])
                  nineShapes
            )
        dualMap = M.fromList H.v_compareString (map (\(nm, _, ts) -> (nm, ts)) nineShapes)
        lookupSig s = case M.lookup H.v_compareString s sigMap of
          T.Just sig -> T.Just sig
          T.Nothing -> runtimeSignature s
        lookupDual s = M.lookup H.v_compareString s dualMap
        strictPol = ArmVerify.StrictReturns lookupDual
    -- Standalone ABI mode (False / OptInPublicPair) accepts pubDual:
    checked (verifyLow lookupSig pubDual)
    _ <- checked (Arm64Lower.lowerPositionedWith Arm64Frame.DarwinArm64ABI ArmVerify.OptInPublicPair pubDual)
    -- Production StrictReturns rejects public, non-whitelisted (LPtr / narrow), indirect, and undeclared duals:
    forM_ [pubDual, pubDualFP, privDualBadPtr, privDualBadPtr2, privDualBadNarrow, indirectDualCall, indirectDualCallFP] $ \bad ->
      expectError (verifyLowWithPolicy True lookupSig bad)
    _ <- expectError (verifyLowWithPolicy True runtimeSignature privDualOk)
    _ <- expectError (verifyLowWithPolicy True runtimeSignature privDualOkFP)
    -- All 9 symmetric {LGc, LI64, LF64} x {LGc, LI64, LF64} shapes pass Native/Verify & Arm64 MachineVerify:
    forM_ nineShapes $ \entry -> do
      checked (verifyLowWithPolicy True lookupSig (mkDualDef entry))
      checked (verifyLowWithPolicy True lookupSig (mkDualCaller entry))
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      forM_ [pubDual, pubDualFP, privDualBadPtr, privDualBadPtr2, privDualBadNarrow, indirectDualCall, indirectDualCallFP] $ \bad ->
        expectError (Arm64Lower.lowerPositionedWith abi strictPol bad)
      _ <- expectError (Arm64Lower.lowerPositionedWith abi (ArmVerify.StrictReturns (\_ -> T.Nothing)) privDualOk)
      _ <- expectError (Arm64Lower.lowerPositionedWith abi (ArmVerify.StrictReturns (\_ -> T.Nothing)) privDualOkFP)
      forM_ nineShapes $ \entry -> do
        _ <- checked (Arm64Lower.lowerPositionedWith abi strictPol (mkDualDef entry))
        _ <- checked (Arm64Lower.lowerPositionedWith abi strictPol (mkDualCaller entry))
        pure ()

  -- 5. P1-4: FrameIndex (LAlloca stack object) negative case refuses tail call across all 4 ABIs
  do
    let allocaTailFn =
          LowFunction
            "mlf.worker.alloca"
            False
            [(0, LGc), (1, LGc)]
            [LGc]
            [ LowBlock
                0
                []
                [LAlloca 2 16 8, LStore LGc (LReg 0) (LReg 2) 0, LLoad 3 LGc (LReg 2) 0]
                (LTail (LSymbol "mlf.worker.target") [(LGc, LReg 3), (LGc, LReg 1)])
            ]
        targetSig s =
          if H.unpack s == "mlf.worker.target" || H.unpack s == "mlf.worker.alloca"
            then T.Just (Signature [LGc, LGc] [LGc])
            else runtimeSignature s
    checked (verifyLowWithPolicy True targetSig allocaTailFn)
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      insts <- checked (Arm64Lower.lowerFunctionFor abi allocaTailFn)
      let hasTail = any (\i -> case i of Arm64Phys.ABTail s -> H.unpack s == "mlf.worker.target"; _ -> False) insts
          hasCall = any (\i -> case i of Arm64Phys.ABL s -> H.unpack s == "mlf.worker.target"; _ -> False) insts
      assert "P1-4 FrameIndex (LAlloca) demotes Arm64 LTail to ABL" (not hasTail && hasCall)
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      insts <- checked (X64Lower.lowerFunction cc (\_ -> T.Nothing) allocaTailFn)
      let hasTail = any (\i -> case i of X64Phys.XJmpSym s -> H.unpack s == "mlf.worker.target"; _ -> False) insts
          hasCall = any (\i -> case i of X64Phys.XCallSym s -> H.unpack s == "mlf.worker.target"; _ -> False) insts
      assert "P1-4 FrameIndex (LAlloca) demotes X86_64 LTail to XCallSym" (not hasTail && hasCall)

  -- 6. P1-5: Full W.planPrivate + Lower.streamNative + NCG.validate stress under 2 MiB stack:
  --    (a) 2,000-let chain (verifies inferNativeFields + Demand.collectFreeIds O(N) & O(1) C stack);
  --    (b) 64-parameter wide worker (verifies Demand.callSiteEvalPlanWithCaptures IntMap O(N)).
  do
    let chainLen :: Int
        chainLen = 2000
        v i = mkName (fromIntegral (800000 + i)) "lc"
        pStart = mkName 799999 "p0"
        letChain =
          foldr
            (\i acc -> IR.CLet (v i) IR.RepPtr (IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar (if i == 0 then pStart else v (i - 1)), IR.CInt 1]) acc)
            (IR.CVar (v (chainLen - 1)))
            [0 .. chainLen - 1]
        wide64Params = [mkName (fromIntegral (810000 + i)) "wp" | i <- [0 .. 63]]
        wide64Body = foldl1 (\acc p' -> IR.mkApp (IR.CPrim T.PAddInt) [acc, p']) (map IR.CVar wide64Params)
        wChainName = mkName 820000 "chainWorker"
        wWideName = mkName 820001 "wide64Worker"
        mkLam ps b = foldr (\p' acc -> IR.CLam p' IR.RepPtr acc) b ps
        stressRoot =
          IR.CLetRec
            [ (wChainName, IR.RepPtr, mkLam [pStart] letChain),
              (wWideName, IR.RepPtr, mkLam wide64Params wide64Body)
            ]
            ( IR.mkApp
                (IR.CPrim T.PAddInt)
                [ IR.CApp (IR.CVar wChainName) (IR.CInt 0),
                  IR.mkApp (IR.CVar wWideName) [IR.CInt (fromIntegral i) | i <- [0 .. 63]]
                ]
            )
        stressUnit = N.PreparedNativeUnit (N.prepareBody stressRoot M.empty [] WW.emptyCodegenFacts N.emptyBindings) (N.FusedEntry False)
    Lower.NativeStream decls firstStep <- checked (Lower.streamNative stressUnit)
    let drain n step = case step of
          T.Left err -> fail (H.unpack err)
          T.Right (Lower.Complete _ _ _) -> pure n
          T.Right (Lower.Emit fn rest) -> do
            checked (NCG.validate decls fn)
            drain (n + 1) rest
    emittedCount <- drain (0 :: Int) firstStep
    assert "P1-5 2000-let + 64-param stress lowers and validates cleanly under 2 MiB stack" (emittedCount >= 3)

  -- 7. Round 2 P1-1: Saturated bare CCon with unready declared-strict subfield (`Outer (Inner bad)`).
  --    BOTH `inferNativeFields False` (canonical) and `inferNativeFields True` (semantic WHNF) AND
  --    `planPrivate (FusedEntry False)` MUST keep `Outer[0]` lazy and never upgrade unpacked `x` to FStrict,
  --    while preserving semantic vs canonical distinction on shared roots and keeping ready `Outer (Inner 1)` strict.
  do
    let oiTags =
          M.fromList
            H.v_compareString
            [ ("Inner", (30, 1)),
              ("Outer", (31, 1)),
              ("Box", (32, 1)),
              ("Wrap", (33, 1))
            ]
        oiFams =
          M.fromList
            H.v_compareString
            [ ("Inner", (30, 1)),
              ("Outer", (31, 1)),
              ("Box", (32, 1)),
              ("Wrap", (33, 1))
            ]
        innerDecl = CF.mergeFacts oiTags CF.emptyFacts (M.singleton "Inner" [True])
        oiCg = WW.CodegenFacts innerDecl IM.empty IM.empty
        fnF = mkName 830001 "outerWorker"
        pO = mkName 830002 "p"
        xO = mkName 830003 "x"
        fnBody =
          IR.CCase
            (IR.CVar pO)
            T.Nothing
            IR.RepPtr
            [IR.CoreAlt (T.XConstructorPattern "Outer" [T.Just xO]) (IR.CApp (IR.CCon "Box") (IR.CVar xO))]
        badExpr = IR.mkApp (IR.CPrim T.PAddInt) [IR.CInt 1, IR.CApp (IR.CPrim T.PPanic) (IR.CString "boom")]
        outerBadRoot =
          IR.CLetRec
            [(fnF, IR.RepPtr, IR.CLam pO IR.RepPtr fnBody)]
            (IR.CApp (IR.CVar fnF) (IR.CApp (IR.CCon "Outer") (IR.CApp (IR.CCon "Inner") badExpr)))
        oiFs = M.singleton fnF (A.WorkerFunction [pO] fnBody [] (S.singleton pO) (A.EntryDemand [pO] True))
        oiArities = W.workerArities oiFs
        semInfer = W.inferNativeFields True oiTags innerDecl IM.empty IS.empty IM.empty IM.empty oiArities oiFs outerBadRoot
        canInfer = W.inferNativeFields False oiTags innerDecl IM.empty IS.empty IM.empty IM.empty oiArities oiFs outerBadRoot
        W.PrivatePlan oiEntries oiCanon =
          W.planPrivate (N.FusedEntry False) oiTags oiFams IM.empty oiCg IS.empty IS.empty IM.empty IM.empty oiFs outerBadRoot
        outerFieldStrict = case IM.lookup 830001 oiEntries of
          T.Just entry ->
            any
              ( \pp -> case pp of
                  W.PUnboxedProd _ _ _ _ flds -> any (\(_, d, _) -> case d of D.FLazy -> False; _ -> True) flds
                  _ -> False
              )
              (W.peParams entry)
          T.Nothing -> True
        -- Positive control: `Outer (Inner 1)` where declared-strict subfield IS ready (`CInt 1`).
        outerReadyRoot = IR.CApp (IR.CCon "Outer") (IR.CApp (IR.CCon "Inner") (IR.CInt 1))
        semReady = W.inferNativeFields True oiTags innerDecl IM.empty IS.empty IM.empty IM.empty IM.empty M.empty outerReadyRoot
        canReady = W.inferNativeFields False oiTags innerDecl IM.empty IS.empty IM.empty IM.empty IM.empty M.empty outerReadyRoot
        -- Semantic vs canonical distinction on a shared root: `seq root (Wrap root)` is semantic WHNF (True), NOT canonical direct ptr (False).
        rootVar = mkName 830010 "sharedRoot"
        rootSeqExpr = IR.mkSeqCore IR.RepPtr (IR.CVar rootVar) (IR.CApp (IR.CCon "Wrap") (IR.CVar rootVar))
        rootMap = IM.singleton 830010 0
        semRootOnly = W.inferNativeFields True oiTags CF.emptyFacts IM.empty IS.empty rootMap IM.empty IM.empty M.empty rootSeqExpr
        canRootOnly = W.inferNativeFields False oiTags CF.emptyFacts IM.empty IS.empty rootMap IM.empty IM.empty M.empty rootSeqExpr
    assert "R2 P1-1 Outer (Inner bad) keeps Outer[0] lazy in both inferNativeFields modes and FusedEntry planPrivate" $
      toMb (M.lookup H.v_compareString "Outer" semInfer) == Nothing
        && toMb (M.lookup H.v_compareString "Outer" canInfer) == Nothing
        && toMb (M.lookup H.v_compareString "Outer" oiCanon) == Nothing
        && not outerFieldStrict
    assert "R2 P1-1 Outer (Inner 1) with ready strict subfield still infers Outer[0] strict in both modes" $
      toMb (M.lookup H.v_compareString "Outer" semReady) == Just [True]
        && toMb (M.lookup H.v_compareString "Outer" canReady) == Just [True]
    assert "R2 P1-1 semantic vs canonical distinction preserved on shared-root seq root (Wrap root)" $
      toMb (M.lookup H.v_compareString "Wrap" semRootOnly) == Just [True]
        && toMb (M.lookup H.v_compareString "Wrap" canRootOnly) == Nothing

    -- R3 P1-1: Cyclic non-worker `letrec` RHS lowers via `callbackWith Return []` (empty `known`),
    -- so `seq x (letrec r = Outer2 (Inner x) r in case r of Outer2 k _ -> case k of Inner v -> v)`
    -- suspends `Inner x` as a thunk; `inferNativeFields` MUST NOT mark `Outer2[0]` canonical strict,
    -- and the lowered reader MUST emit `mlf.force` on the projected `k` slot!
    let cycTags =
          M.fromList
            H.v_compareString
            [ ("Inner", (30, 1)),
              ("Outer2", (34, 2))
            ]
        cycFams =
          M.fromList
            H.v_compareString
            [ ("Inner", (30, 1)),
              ("Outer2", (34, 1))
            ]
        cycDecl = CF.mergeFacts cycTags CF.emptyFacts (M.singleton "Inner" [True])
        cycCg = WW.CodegenFacts cycDecl IM.empty IM.empty
        cycFn = mkName 830020 "cycWorker"
        cycN = mkName 830025 "n"
        cycX = mkName 830021 "x"
        cycR = mkName 830022 "r"
        cycK = mkName 830023 "k"
        cycV = mkName 830024 "v"
        cycInner =
          IR.mkSeqCore
            IR.RepPtr
            (IR.CVar cycX)
            ( IR.CLetRec
                [(cycR, IR.RepPtr, IR.mkApp (IR.CCon "Outer2") [IR.CApp (IR.CCon "Inner") (IR.CVar cycX), IR.CVar cycR])]
                ( IR.CCase
                    (IR.CVar cycR)
                    T.Nothing
                    IR.RepPtr
                    [ IR.CoreAlt
                        (T.XConstructorPattern "Outer2" [T.Just cycK, T.Nothing])
                        ( IR.CCase
                            (IR.CVar cycK)
                            T.Nothing
                            IR.RepPtr
                            [IR.CoreAlt (T.XConstructorPattern "Inner" [T.Just cycV]) (IR.CVar cycV)]
                        )
                    ]
                )
            )
        cycBody =
          IR.mkApp
            (IR.CPrim T.PIfThenElse)
            [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, IR.CVar cycN],
              IR.mkApp (IR.CVar cycFn) [IR.mkApp (IR.CPrim T.PSubInt) [IR.CVar cycN, IR.CInt 1], IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar cycX, IR.CInt 1]],
              cycInner
            ]
        cycFs = M.singleton cycFn (A.WorkerFunction [cycN, cycX] cycBody [] (S.singleton cycN) (A.EntryDemand [cycN] True))
        cycRoot =
          IR.CLetRec
            [(cycFn, IR.RepPtr, IR.CLam cycN IR.RepPtr (IR.CLam cycX IR.RepPtr cycBody))]
            (IR.mkApp (IR.CVar cycFn) [IR.CInt 2, IR.CInt 7])
        cycAr = W.workerArities cycFs
        cycSem = W.inferNativeFields True cycTags cycDecl IM.empty IS.empty IM.empty IM.empty cycAr cycFs cycRoot
        cycCan = W.inferNativeFields False cycTags cycDecl IM.empty IS.empty IM.empty IM.empty cycAr cycFs cycRoot
        W.PrivatePlan _ cycPlanCan =
          W.planPrivate (N.FusedEntry False) cycTags cycFams IM.empty cycCg IS.empty IS.empty IM.empty IM.empty cycFs cycRoot
        firstSlotTrue m = case toMb (M.lookup H.v_compareString "Outer2" m) of
          Just (True : _) -> True
          _ -> False
    assert "R3 P1-1 cyclic letrec Outer2 (Inner x) r does NOT mark Outer2[0] strict in either mode or planPrivate" $
      not (firstSlotTrue cycSem) && not (firstSlotTrue cycCan) && not (firstSlotTrue cycPlanCan)
    let cycUnit = N.PreparedNativeUnit (N.prepareBody cycRoot cycTags [["Inner"], ["Outer2"]] cycCg N.emptyBindings) (N.FusedEntry False)
    Lower.NativeStream cycDecls cycStep <- checked (Lower.streamNative cycUnit)
    let drainCyc acc step = case step of
          T.Left err -> fail ("R3 P1-1 cycUnit: " ++ H.unpack err)
          T.Right (Lower.Complete _ _ _) -> pure (reverse acc)
          T.Right (Lower.Emit fn rest) -> do
            checked (NCG.validate cycDecls fn)
            drainCyc (fn : acc) rest
    cycFns <- drainCyc [] cycStep
    let cycWorkerFns = [fn | fn@(LowFunction n _ _ _ _) <- cycFns, H.unpack n `elem` ["mlf.worker.830020", "mlf.worker.830020.ww", "mlf.unit.body"]]
        -- R4 P2-1: Bind specifically to `r` thunk (`mlf.thunk.inline`) -> forced `Outer2` base pointer
        -- (via `mlf.force` and diamond join phi/block params) -> exact slot-0 load (`LLoad kReg LGc (LReg base) 0`)
        -- -> `mlf.force` on `kReg`, preventing any unrelated load from satisfying the assertion.
        forcesProjectedField (LowFunction _ _ _ _ blocks) =
          let blockParams = IM.fromList [(bid, map fst ps) | LowBlock bid ps _ _ <- blocks]
              thunkRegs = IS.fromList [dst | LowBlock _ _ ops _ <- blocks, LCall [(dst, LGc)] (LSymbol s) _ <- ops, H.unpack s == "mlf.thunk.inline"]
              stepRegs regs =
                let fromForce =
                      [ dst
                      | LowBlock _ _ ops _ <- blocks,
                        LCall [(dst, LGc)] (LSymbol s) [(_, LReg arg)] <- ops,
                        H.unpack s == "mlf.force",
                        IS.member arg regs
                      ]
                    fromCopy =
                      [ dst
                      | LowBlock _ _ ops _ <- blocks,
                        LCopy dst _ (LReg arg) <- ops,
                        IS.member arg regs
                      ]
                    edgesOf term = case term of
                      LJump e -> [e]
                      LBranch _ e1 e2 -> [e1, e2]
                      LSwitch _ _ rows defE -> defE : map snd rows
                      _ -> []
                    fromEdges =
                      [ pReg
                      | LowBlock _ _ _ term <- blocks,
                        LowEdge target args <- edgesOf term,
                        T.Just pList <- [IM.lookup target blockParams],
                        (pReg, LReg arg) <- zip pList args,
                        IS.member arg regs
                      ]
                 in foldr IS.insert regs (fromForce ++ fromCopy ++ fromEdges)
              fixpoint s =
                let s' = stepRegs s
                 in if IS.size s' == IS.size s then s else fixpoint s'
              outer2Bases = fixpoint thunkRegs
              slot0Loads =
                [ dst
                | LowBlock _ _ ops _ <- blocks,
                  LLoad dst LGc (LReg base) 0 <- ops,
                  IS.member base outer2Bases
                ]
              forcedRegs =
                IS.fromList
                  [ r
                  | LowBlock _ _ ops _ <- blocks,
                    LCall _ (LSymbol s) [(_, LReg r)] <- ops,
                    H.unpack s == "mlf.force"
                  ]
           in any (`IS.member` forcedRegs) slot0Loads
    assert "R3 P1-1 / R4 P2-1 lowered cyclic Outer2 reader emits mlf.force on Outer2 slot-0 projected field k" $
      not (null cycWorkerFns) && any forcesProjectedField cycWorkerFns

  -- 8. Round 2 P1-2: Unpacked product case with balanced non-foldable >= 2049-node body
  --    covering `Just dead`, `Nothing`, and `Just live` through full Lower.streamNative + NCG.validate.
  do
    let kTags = M.singleton "KBox" (40, 1)
        kFams = [["KBox"]]
        mkBalancedTree :: Int -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
        mkBalancedTree depth leafA leafB
          | depth <= 0 = leafA
          | otherwise =
              let sub = mkBalancedTree (depth - 1) leafA leafB
               in IR.mkApp (IR.CPrim T.PAddInt) [sub, if depth == 1 then leafB else sub]
        -- depth 11 -> 2^12 - 1 = 4095 AST nodes (> 2049!), non-foldable because leaves reference parameter `x` / `k`.
        runProdCaseTest label useBinder binderLive = do
          let wName = mkName 840001 "prodLarge"
              pN = mkName 840002 "n"
              pK = mkName 840003 "k"
              xV = mkName 840004 "x"
              bV = mkName 840005 "caseBinder"
              binderOpt = if useBinder then T.Just bV else T.Nothing
              liveLeaf =
                if binderLive
                  then
                    IR.CCase
                      (IR.CVar bV)
                      T.Nothing
                      IR.RepPtr
                      [IR.CoreAlt (T.XConstructorPattern "KBox" [T.Just (mkName 840006 "x2")]) (IR.CVar (mkName 840006 "x2"))]
                  else IR.CVar xV
              bigBody = mkBalancedTree 11 (IR.CVar xV) liveLeaf
              recBranch =
                IR.mkApp
                  (IR.CPrim T.PIfThenElse)
                  [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CVar pN, IR.CInt 1],
                    bigBody,
                    IR.mkApp (IR.CVar wName) [IR.mkApp (IR.CPrim T.PSubInt) [IR.CVar pN, IR.CInt 1], IR.CApp (IR.CCon "KBox") (IR.CVar xV)]
                  ]
              wBody =
                IR.CCase
                  (IR.CVar pK)
                  binderOpt
                  IR.RepPtr
                  [IR.CoreAlt (T.XConstructorPattern "KBox" [T.Just xV]) recBranch]
              rootProg =
                IR.CLetRec
                  [(wName, IR.RepPtr, IR.CLam pN IR.RepPtr (IR.CLam pK IR.RepPtr wBody))]
                  (IR.mkApp (IR.CVar wName) [IR.CInt 2, IR.CApp (IR.CCon "KBox") (IR.CInt 7)])
              unit = N.PreparedNativeUnit (N.prepareBody rootProg kTags kFams WW.emptyCodegenFacts N.emptyBindings) (N.FusedEntry False)
          W.WorkerPlan optCore optLocals optExcluded optStrings optRoots _ _ <- checked (W.plan unit)
          let kFamMap = M.singleton "KBox" (1, 1)
              optWhnf = IM.keysSet optStrings
              W.PrivatePlan optEntries _ =
                W.planPrivate (N.FusedEntry False) kTags kFamMap IM.empty WW.emptyCodegenFacts optWhnf optExcluded optRoots IM.empty optLocals optCore
              param1Shape = case IM.lookup 840001 optEntries of
                T.Just pe -> [pp | pp <- W.peParams pe, case pp of W.PUnboxedProd 1 _ "KBox" 1 _ -> True; W.PBoxedStrict 1 _ -> True; W.PBoxedLazy 1 _ -> True; _ -> False]
                T.Nothing -> []
          Lower.NativeStream decls firstStep <- checked (Lower.streamNative unit)
          let drain acc step = case step of
                T.Left err -> fail (label ++ ": " ++ H.unpack err)
                T.Right (Lower.Complete _ _ _) -> pure (reverse acc)
                T.Right (Lower.Emit fn rest) -> do
                  checked (NCG.validate decls fn)
                  drain (fn : acc) rest
          fns <- drain [] firstStep
          let hasWw = any (\(LowFunction n _ _ _ _) -> H.unpack n == "mlf.worker.840001.ww") fns
              plainFn = [fn | fn@(LowFunction n _ _ _ _) <- fns, H.unpack n == "mlf.worker.840001"]
              liveConsumesBoxed (LowFunction _ _ ps _ blocks) =
                length ps == 2
                  && length [() | LowBlock _ _ ops _ <- blocks, LLoad _ LGc _ _ <- ops] >= 2
          if binderLive
            then assert (label ++ ": live binder keeps pK PBoxedStrict (no .ww) and consumes boxed KBox") $
              case (param1Shape, plainFn) of
                ([W.PBoxedStrict 1 _], [fn]) -> not hasWw && liveConsumesBoxed fn
                _ -> False
            else assert (label ++ ": dead/Nothing binder unpacks pK as PUnboxedProd and emits .ww") $
              case param1Shape of
                [W.PUnboxedProd 1 _ "KBox" 1 _] -> hasWw
                _ -> False
    runProdCaseTest "R2 P1-2 Just dead (>2049 nodes)" True False
    runProdCaseTest "R2 P1-2 Nothing (>2049 nodes)" False False
    runProdCaseTest "R2 P1-2 Just live (>2049 nodes)" True True

  -- 9. Round 2 P1-3: RetDouble through strict RepDouble let + two-layer mkSeqCore (`seq r (seq n r)`),
  --    both self-recursive and mutual-recursive across ALL 4 ABIs (true tail jump / local loop, ZERO mlf_double,
  --    ZERO non-tail call), PLUS unknown `other` preserving post-call `mlf.force` order without `mlf_double`.
  do
    let hasArm64CallTo abi sym fn = do
          insts <- Arm64Fixup.stream <$> checked (Arm64Lower.lowerInput abi ArmVerify.OptInPublicPair (NCG.specializedInput (Specialize.specialize fn)))
          pure
            ( any (\i -> case i of Arm64Phys.ABTail s -> H.unpack s == sym; _ -> False) insts,
              any (\i -> case i of Arm64Phys.ABL s -> H.unpack s == sym; _ -> False) insts
            )
        hasX64CallTo cc sym fn = do
          insts <- X64Fixup.stream <$> checked (X64Lower.lowerInput cc (X64Verify.StrictReturns (const T.Nothing)) (NCG.specializedInput (Specialize.specialize fn)))
          pure
            ( any (\i -> case i of X64Phys.XJmpSym s -> H.unpack s == sym; _ -> False) insts,
              any (\i -> case i of X64Phys.XCallSym s -> H.unpack s == sym; _ -> False) insts
            )
        hasMlfDouble (LowFunction _ _ _ _ blocks) =
          any
            ( \(LowBlock _ _ ops _) ->
                any (\op -> case op of LCall _ (LSymbol s) _ -> H.unpack s == "mlf_double"; _ -> False) ops
            )
            blocks
        drainUnit unit = do
          Lower.NativeStream decls firstStep <- checked (Lower.streamNative unit)
          let go acc step = case step of
                T.Left err -> fail (H.unpack err)
                T.Right (Lower.Complete _ _ _) -> pure (reverse acc)
                T.Right (Lower.Emit fn rest) -> do
                  checked (NCG.validate decls fn)
                  go (fn : acc) rest
          go [] firstStep
        hasLowSelfTail sym (LowFunction _ _ _ _ blocks) =
          any (\blk -> case blk of LowBlock _ _ _ (LTail (LSymbol s) _) -> H.unpack s == sym; _ -> False) blocks
        -- Non-kernel guard (`CCase` is not a Kernel safeScalarPrimitive, while `RepDouble` preserves ReturnDouble).
        nonKernelBase nExpr valExpr =
          IR.CCase nExpr T.Nothing IR.RepDouble [IR.CoreAlt (T.XDefaultPattern T.Nothing) valExpr]
        -- (a) Self-recursive RetDouble: `f n = if 0 < n then let r = f (n-1) in seq r (seq n r) else 0.0`
        fSelf = mkName 850001 "rdSelf"
        pN = mkName 850002 "n"
        rSelf = mkName 850003 "r"
        selfBody =
          IR.mkApp
            (IR.CPrim T.PIfThenElse)
            [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, IR.CVar pN],
              IR.CLet
                rSelf
                IR.RepDouble
                (IR.CApp (IR.CVar fSelf) (IR.mkApp (IR.CPrim T.PSubInt) [IR.CVar pN, IR.CInt 1]))
                (IR.mkSeqCore IR.RepDouble (IR.CVar rSelf) (IR.mkSeqCore IR.RepDouble (IR.CVar pN) (IR.CVar rSelf))),
              nonKernelBase (IR.CVar pN) (IR.CDouble 0.0)
            ]
        selfRoot =
          IR.CLetRec
            [(fSelf, IR.RepPtr, IR.CLam pN IR.RepPtr selfBody)]
            (IR.CApp (IR.CVar fSelf) (IR.CInt 10))
        selfUnit = N.PreparedNativeUnit (N.prepareBody selfRoot M.empty [] WW.emptyCodegenFacts N.emptyBindings) (N.FusedEntry False)
    selfFns <- drainUnit selfUnit
    selfFn <- case [fn | fn@(LowFunction n _ _ [LF64] _) <- selfFns, H.unpack n == "mlf.parts.850001"] of
      [fn] -> pure fn
      _ -> fail ("R2 P1-3 expected RetDouble mlf.parts.850001, got " ++ show [(H.unpack n, length rs) | LowFunction n _ _ rs _ <- selfFns])
    assert "R2 P1-3 self RetDouble emits direct LTail to self and has zero mlf_double" $
      hasLowSelfTail "mlf.parts.850001" selfFn && not (hasMlfDouble selfFn)
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      (_, c) <- hasArm64CallTo abi "mlf.parts.850001" selfFn
      assert "R2 P1-3 self RetDouble Arm64 has zero ABL to self (tail/local loop)" (not c)
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      (_, c) <- hasX64CallTo cc "mlf.parts.850001" selfFn
      assert "R2 P1-3 self RetDouble X86_64 has zero XCallSym to self (tail/local loop)" (not c)

    -- (b) Mutual RetDouble (3 args <-> 9 args, pads narrower worker) with strict RepDouble let + `seq r (seq n r)`
    let mA = mkName 850010 "rdMutA"
        mB = mkName 850011 "rdMutB"
        a0N = mkName 850020 "a0"
        a1N = mkName 850021 "a1"
        a2N = mkName 850022 "a2"
        aPs = [a0N, a1N, a2N]
        b0N = mkName 850030 "b0"
        bRest = [mkName (fromIntegral (850030 + i)) "b" | i <- [1 .. 8]]
        bPs = b0N : bRest
        a0 = IR.CVar a0N
        b0 = IR.CVar b0N
        rA = mkName 850040 "ra"
        rB = mkName 850041 "rb"
        callB = IR.mkApp (IR.CVar mB) (IR.mkApp (IR.CPrim T.PSubInt) [a0, IR.CInt 1] : map IR.CVar (take 8 (cycle [a1N, a2N])))
        callA = IR.mkApp (IR.CVar mA) (IR.mkApp (IR.CPrim T.PSubInt) [b0, IR.CInt 1] : map IR.CVar (take 2 bRest))
        mABody =
          IR.mkApp
            (IR.CPrim T.PIfThenElse)
            [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, a0],
              IR.CLet rA IR.RepDouble callB (IR.mkSeqCore IR.RepDouble (IR.CVar rA) (IR.mkSeqCore IR.RepDouble a0 (IR.CVar rA))),
              nonKernelBase a0 (IR.CApp (IR.CPrim T.PIntToDouble) (IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar a1N, IR.CVar a2N]))
            ]
        mBBody =
          IR.mkApp
            (IR.CPrim T.PIfThenElse)
            [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, b0],
              IR.CLet rB IR.RepDouble callA (IR.mkSeqCore IR.RepDouble (IR.CVar rB) (IR.mkSeqCore IR.RepDouble b0 (IR.CVar rB))),
              nonKernelBase b0 (IR.CApp (IR.CPrim T.PIntToDouble) (foldl1 (\x y -> IR.mkApp (IR.CPrim T.PAddInt) [x, y]) (map IR.CVar bRest)))
            ]
        mkLam ps b = foldr (\p' acc -> IR.CLam p' IR.RepPtr acc) b ps
        mutRoot =
          IR.CLetRec
            [(mA, IR.RepPtr, mkLam aPs mABody), (mB, IR.RepPtr, mkLam bPs mBBody)]
            (IR.mkApp (IR.CVar mA) [IR.CInt 10, IR.CInt 1, IR.CInt 2])
        mutUnit = N.PreparedNativeUnit (N.prepareBody mutRoot M.empty [] WW.emptyCodegenFacts N.emptyBindings) (N.FusedEntry False)
    mutFns <- drainUnit mutUnit
    fnA <- case [fn | fn@(LowFunction n _ _ [LF64] _) <- mutFns, H.unpack n == "mlf.parts.850010"] of
      [fn] -> pure fn
      _ -> fail ("R2 P1-3 expected RetDouble mlf.parts.850010, got " ++ show [(H.unpack n, length rs) | LowFunction n _ _ rs _ <- mutFns])
    fnB <- case [fn | fn@(LowFunction n _ _ [LF64] _) <- mutFns, H.unpack n == "mlf.parts.850011"] of
      [fn] -> pure fn
      _ -> fail ("R2 P1-3 expected RetDouble mlf.parts.850011, got " ++ show [(H.unpack n, length rs) | LowFunction n _ _ rs _ <- mutFns])
    assert "R2 P1-3 mutual RetDouble has zero mlf_double" (not (hasMlfDouble fnA) && not (hasMlfDouble fnB))
    forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
      (t1, c1) <- hasArm64CallTo abi "mlf.parts.850011" fnA
      (t2, c2) <- hasArm64CallTo abi "mlf.parts.850010" fnB
      assert "R2 P1-3 mutual RetDouble Arm64 emits bidirectional ABTail with zero ABL" (t1 && not c1 && t2 && not c2)
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      (t1, c1) <- hasX64CallTo cc "mlf.parts.850011" fnA
      (t2, c2) <- hasX64CallTo cc "mlf.parts.850010" fnB
      assert "R2 P1-3 mutual RetDouble X86_64 emits bidirectional XJmpSym with zero XCallSym" (t1 && not c1 && t2 && not c2)

    -- (c) Unknown `other` counterexample: `let r = f (n-1) other in seq r (seq other r)` MUST keep post-call `mlf.force` order & zero `mlf_double`.
    let fOrd = mkName 850050 "rdOrd"
        oN = mkName 850051 "n"
        oOther = mkName 850052 "other"
        oR = mkName 850053 "r"
        ordBody =
          IR.mkApp
            (IR.CPrim T.PIfThenElse)
            [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, IR.CVar oN],
              IR.CLet
                oR
                IR.RepDouble
                (IR.mkApp (IR.CVar fOrd) [IR.mkApp (IR.CPrim T.PSubInt) [IR.CVar oN, IR.CInt 1], IR.CVar oOther])
                (IR.mkSeqCore IR.RepDouble (IR.CVar oR) (IR.mkSeqCore IR.RepDouble (IR.CVar oOther) (IR.CVar oR))),
              nonKernelBase (IR.CVar oN) (IR.CDouble 2.5)
            ]
        ordRoot =
          IR.CLetRec
            [(fOrd, IR.RepPtr, mkLam [oN, oOther] ordBody)]
            (IR.mkApp (IR.CVar fOrd) [IR.CInt 2, IR.CInt 9])
        ordUnit = N.PreparedNativeUnit (N.prepareBody ordRoot M.empty [] WW.emptyCodegenFacts N.emptyBindings) (N.FusedEntry False)
    ordFns <- drainUnit ordUnit
    fnOrd@(LowFunction _ _ ordParams _ ordBlocks) <- case [fn | fn@(LowFunction n _ _ [LF64] _) <- ordFns, H.unpack n == "mlf.parts.850050"] of
      [fn] -> pure fn
      _ -> fail ("R2 P1-3 expected RetDouble mlf.parts.850050, got " ++ show [(H.unpack n, length rs) | LowFunction n _ _ rs _ <- ordFns])
    otherReg <- case ordParams of
      _ : (rReg, LGc) : _ -> pure rReg
      _ -> fail "R3 P2-2 expected 2nd param (other) LGc register on mlf.parts.850050"
    let isForceOnOther op = case op of
          LCall _ (LSymbol s) [(_, LReg r)] -> H.unpack s == "mlf.force" && r == otherReg
          _ -> False
        isRecCall op = case op of
          LCall _ (LSymbol s) _ -> H.unpack s == "mlf.parts.850050"
          _ -> False
        -- No block may force `otherReg` before the recursive call (neither in entry/pre-branch nor earlier in the recursive block).
        earlyForceOnOther =
          any
            ( \(LowBlock _ _ ops _) ->
                let checkBefore [] = False
                    checkBefore (op : restOps)
                      | isRecCall op = False
                      | isForceOnOther op = True
                      | otherwise = checkBefore restOps
                 in checkBefore ops
            )
            ordBlocks
        hasOrderedCallThenForceOther =
          any
            ( \(LowBlock _ _ ops _) ->
                let findAfterRec [] = False
                    findAfterRec (op : restOps)
                      | isRecCall op = any isForceOnOther restOps
                      | otherwise = findAfterRec restOps
                 in findAfterRec ops
            )
            ordBlocks
    assert "R2 P1-3 / R3 P2-2 unknown-other RetDouble binds exact otherReg, excludes early force, forces other after rec call, and avoids mlf_double" $
      not earlyForceOnOther && hasOrderedCallThenForceOther && not (hasMlfDouble fnOrd)

  -- 10. Round 2 P1-4: Strictness stress tests under 2 MiB C stack:
  --     (a) 5,000 duplicate DupCtor [False, True, True, True] through inferNativeFields False/True (consume all columns);
  --     (b) 256-param wide worker + 1,000-node mutual SCC through finalizePrivateEntries & Lower.privateScope;
  --     (c) 3,000 plain no-adapter workers through full Lower.streamNative + NCG.validate.
  do
    let dupTags = M.singleton "DupCtor" (50, 4)
        pLazy = mkName 860000 "lazyArg"
        dupCtorExpr = IR.mkApp (IR.CCon "DupCtor") [IR.CVar pLazy, IR.CInt 1, IR.CInt 2, IR.CInt 3]
        dupCount :: Int
        dupCount = 5000
        dupChain =
          foldr
            (\i acc -> IR.CLet (mkName (fromIntegral (861000 + i)) "d") IR.RepPtr dupCtorExpr acc)
            (IR.CInt 0)
            [1 .. dupCount]
        dupF = mkName 860001 "dupW"
        dupFs = M.singleton dupF (A.WorkerFunction [pLazy] dupChain [] S.empty (A.EntryDemand [] True))
        dupAr = W.workerArities dupFs
        dupCan = W.inferNativeFields False dupTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty dupAr dupFs (IR.CInt 0)
        dupSem = W.inferNativeFields True dupTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty dupAr dupFs (IR.CInt 0)
    assert "R2 P1-4 5000x DupCtor [False,True,True,True] forces all columns in O(1) stack" $
      toMb (M.lookup H.v_compareString "DupCtor" dupCan) == Just [False, True, True, True]
        && toMb (M.lookup H.v_compareString "DupCtor" dupSem) == Just [False, True, True, True]

    -- (b) 256-param wide worker + 1,000-node SCC through finalizePrivateEntries & Lower.privateScope
    let w0N = mkName 870000 "w0"
        wide256 = w0N : [mkName (fromIntegral (870000 + i)) "w" | i <- [1 .. 255]]
        sccCount :: Int
        sccCount = 1000
        sccName i = mkName (fromIntegral (871000 + i)) "s"
        sccP i = mkName (fromIntegral (873000 + i)) "p"
        sccEntriesList =
          (sccName 0, A.WorkerFunction wide256 (IR.CApp (IR.CVar (sccName 1)) (IR.CVar w0N)) [] S.empty (A.EntryDemand [] True))
            : [ ( sccName i,
                  let nextTarget = if i == sccCount - 1 then sccName 0 else sccName (i + 1)
                      callArgs =
                        if i == sccCount - 1
                          then replicate 256 (IR.CVar (sccP i))
                          else [IR.CVar (sccP i)]
                   in A.WorkerFunction [sccP i] (IR.mkApp (IR.CVar nextTarget) callArgs) [] S.empty (A.EntryDemand [] True)
                )
              | i <- [1 .. sccCount - 1]
              ]
        sccFs = M.fromList IR.compareXName sccEntriesList
        sccPlan = W.finalizePrivateEntries M.empty IS.empty IS.empty sccFs (IR.CInt 0) WW.emptyPlan
        padSum = Std.foldlStrict (\acc (_, e) -> let s = acc + W.pePadGP e + Std.length (W.peArgTypes e) in seq s s) (0 :: H.Int) (IM.toList sccPlan)
        sccInfo = Closure.UnitInfo IM.empty (A.letBodyDemands sccFs) M.empty sccPlan IM.empty M.empty IM.empty
        sccCtx = Closure.Context sccFs IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry False) WW.emptyCodegenFacts sccInfo
    case (M.lookup IR.compareXName (sccName 0) sccFs, IM.lookup 871000 sccPlan) of
      (T.Just wf0, T.Just pe0) -> do
        _ <- checked (Lower.privateScope sccCtx wf0 pe0 [LReg (fromIntegral i) | i <- [0 .. 255]])
        assert "R2 P1-4 256-param + 1000-node SCC forces all pads & argTypes cleanly" $
          length (W.peArgTypes pe0) == 256 && W.pePadGP pe0 == 0 && padSum == 1000 * 256 + 999 * 255
      _ -> fail "R2 P1-4 missing sccName 0 entry"

    -- (c) 3,000 plain no-adapter workers through full Lower.streamNative + NCG.validate
    let plainCount :: Int
        plainCount = 3000
        pw i = mkName (fromIntegral (880000 + i)) "pw"
        pp i = mkName (fromIntegral (885000 + i)) "pp"
        plainDefs =
          [ (pw i, IR.RepPtr, IR.CLam (pp i) IR.RepPtr (IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar (pp i), IR.CInt (fromIntegral i)]))
          | i <- [1 .. plainCount]
          ]
        plainRoot = IR.CLetRec plainDefs (IR.CApp (IR.CVar (pw 1)) (IR.CInt 0))
        plainUnit = N.PreparedNativeUnit (N.prepareBody plainRoot M.empty [] WW.emptyCodegenFacts N.emptyBindings) (N.FusedEntry False)
    Lower.NativeStream plainDecls plainStep <- checked (Lower.streamNative plainUnit)
    let drainPlain acc step = case step of
          T.Left err -> fail (H.unpack err)
          T.Right (Lower.Complete _ _ _) -> pure acc
          T.Right (Lower.Emit fn rest) -> do
            checked (NCG.validate plainDecls fn)
            let acc1 = acc + 1
             in seq acc1 (drainPlain acc1 rest)
    plainEmitted <- drainPlain (0 :: Int) plainStep
    assert "R2 P1-4 3000 no-adapter workers stream and validate cleanly under 2 MiB stack" (plainEmitted >= plainCount + 1)

    -- (d) R3 P1-2: Deep 1-arg lazy constructor chain (`e0 = Z, e(i+1) = K ei`, N=15000)
    --     testing strict worklist tail in inferNativeFields False/True and collectCprDemanded.
    let deepLen :: Int
        deepLen = 15000
        kChainTags = M.fromList H.v_compareString [("Z", (60, 0)), ("K1", (61, 1))]
        buildKChain n acc
          | n <= 0 = acc
          | otherwise = let next = IR.CApp (IR.CCon "K1") acc in seq next (buildKChain (n - 1) next)
        deepK = buildKChain deepLen (IR.CCon "Z")
        deepKCan = W.inferNativeFields False kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty IM.empty M.empty deepK
        deepKSem = W.inferNativeFields True kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty IM.empty M.empty deepK
        deepKCpr = W.collectCprDemanded IS.empty IM.empty IM.empty IM.empty M.empty deepK
    assert "R3 P1-2 N=15000 single-arg K1 chain runs with O(1) worklist tail in inferNativeFields & collectCprDemanded" $
      toMb (M.lookup H.v_compareString "K1" deepKCan) == Just [True]
        && toMb (M.lookup H.v_compareString "K1" deepKSem) == Just [True]
        && IS.null deepKCpr

    -- (e) R3 P1-2 / R4 P2-1: Deep binderless `mkSeqCore` chain (`b0 = CVar q, b(i+1) = mkSeqCore RepPtr (CVar p) bi`, N=15000)
    --     with absent target ID: consumes full collectFreeIds set, absent occursFreeId, altBodiesFreeOfUnbounded,
    --     collectCprDemanded (exercises CCase armWork strict push), and inferNativeFields False/True under 2 MiB stack.
    let seqP = mkName 889001 "sp"
        seqQ = mkName 889002 "sq"
        seqAbs = mkName 889999 "sabs"
        buildSeqChain n acc
          | n <= 0 = acc
          | otherwise = let next = IR.mkSeqCore IR.RepPtr (IR.CVar seqP) acc in seq next (buildSeqChain (n - 1) next)
        deepSeq = buildSeqChain deepLen (IR.CVar seqQ)
        freeList = IS.toList (D.collectFreeIds deepSeq)
        absentOk = not (D.occursFreeId 889999 deepSeq) && W.altBodiesFreeOfUnbounded seqAbs [IR.CoreAlt (T.XDefaultPattern T.Nothing) deepSeq]
        deepSeqCan = W.inferNativeFields False kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty IM.empty M.empty deepSeq
        deepSeqSem = W.inferNativeFields True kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty IM.empty M.empty deepSeq
        deepSeqCpr = W.collectCprDemanded IS.empty IM.empty IM.empty IM.empty M.empty deepSeq
    assert "R3 P1-2 / R4 P2-1 N=15000 binderless mkSeqCore chain runs with O(1) worklist tail in collectFreeIds/occursFreeId/collectCprDemanded/inferNativeFields" $
      freeList == [889001, 889002] && absentOk && M.null deepSeqCan && M.null deepSeqSem && IS.null deepSeqCpr

    -- (f) R4 P1: Bidirectional N=20,000 non-recursive CLet alias chains (Direction A: aliases before K;
    --     Direction B: K before aliases) proving zero LetDemands/Analysis recursion in inferNativeFields False/True.
    let letLen :: Int
        letLen = 20000
        aVar i = mkName (fromIntegral (900000 + i)) "la"
        rDirA = mkName 950001 "rA"
        rDirB = mkName 950002 "rB"
        -- Direction A: let a0 = 1 in let a1 = a0 in ... in let aN = a(N-1) in let r = K1 aN in r
        buildDirA i acc
          | i <= 0 = IR.CLet (aVar 0) IR.RepPtr (IR.CInt 1) acc
          | otherwise =
              let next = IR.CLet (aVar i) IR.RepPtr (IR.CVar (aVar (i - 1))) acc
               in seq next (buildDirA (i - 1) next)
        dirACore = buildDirA letLen (IR.CLet rDirA IR.RepPtr (IR.CApp (IR.CCon "K1") (IR.CVar (aVar letLen))) (IR.CVar rDirA))
        dirACan = W.inferNativeFields False kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty IM.empty M.empty dirACore
        dirASem = W.inferNativeFields True kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty IM.empty M.empty dirACore
        -- Direction B: let r = K1 1 in let a1 = r in ... in let aN = a(N-1) in aN
        buildDirB i acc
          | i <= 1 = IR.CLet (aVar 1) IR.RepPtr (IR.CVar rDirB) acc
          | otherwise =
              let next = IR.CLet (aVar i) IR.RepPtr (IR.CVar (aVar (i - 1))) acc
               in seq next (buildDirB (i - 1) next)
        dirBCore = IR.CLet rDirB IR.RepPtr (IR.CApp (IR.CCon "K1") (IR.CInt 1)) (buildDirB letLen (IR.CVar (aVar letLen)))
        dirBCan = W.inferNativeFields False kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty IM.empty M.empty dirBCore
        dirBSem = W.inferNativeFields True kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty IM.empty M.empty dirBCore
    assert "R4 P1 Direction A & B N=20000 CLet alias chains run in O(1) C stack and infer K1=[True] in both modes" $
      toMb (M.lookup H.v_compareString "K1" dirACan) == Just [True]
        && toMb (M.lookup H.v_compareString "K1" dirASem) == Just [True]
        && toMb (M.lookup H.v_compareString "K1" dirBCan) == Just [True]
        && toMb (M.lookup H.v_compareString "K1" dirBSem) == Just [True]

    -- (g) R5 P1: Single wide worker with N=20,000 distinct ascending strict parameters
    --     (balanced PAddInt prefix + K1 pLast) vs same-width empty-strict control,
    --     proving workerStrictSet builds IntSet strictly without lazy S.foldl chain.
    let wideStrictLen :: Int
        wideStrictLen = 20000
        wParam i = mkName (fromIntegral (960000 + i)) "wp"
        wideParams = [wParam i | i <- [0 .. wideStrictLen - 1]]
        wideLastVar = IR.CVar (wParam (wideStrictLen - 1))
        buildBalancedAdd lo hi
          | lo >= hi = IR.CVar (wParam lo)
          | otherwise =
              let mid = (lo + hi) `div` 2
                  l = buildBalancedAdd lo mid
                  r = buildBalancedAdd (mid + 1) hi
               in seq l (seq r (IR.mkApp (IR.CPrim T.PAddInt) [l, r]))
        wideStrictSet = S.fromDistinctAscList wideParams
        wideStrictBody = IR.mkSeqCore IR.RepPtr (buildBalancedAdd 0 (wideStrictLen - 1)) (IR.CApp (IR.CCon "K1") wideLastVar)
        wideStrictFn = mkName 959998 "wideStrict20k"
        wideStrictFs =
          M.singleton wideStrictFn (A.WorkerFunction wideParams wideStrictBody [] wideStrictSet (A.EntryDemand wideParams True))
        wideStrictAr = W.workerArities wideStrictFs
        wideStrictCan = W.inferNativeFields False kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty wideStrictAr wideStrictFs (IR.CInt 0)
        wideStrictSem = W.inferNativeFields True kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty wideStrictAr wideStrictFs (IR.CInt 0)
        wideEmptyFn = mkName 959999 "wideEmpty20k"
        wideEmptyFs =
          M.singleton wideEmptyFn (A.WorkerFunction wideParams (IR.CApp (IR.CCon "K1") wideLastVar) [] S.empty (A.EntryDemand [] True))
        wideEmptyAr = W.workerArities wideEmptyFs
        wideEmptyCan = W.inferNativeFields False kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty wideEmptyAr wideEmptyFs (IR.CInt 0)
        wideEmptySem = W.inferNativeFields True kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty wideEmptyAr wideEmptyFs (IR.CInt 0)
    assert "R5 P1 N=20000 wide strict worker builds known IntSet strictly (K1=[True]) vs empty-strict control (Nothing)" $
      toMb (M.lookup H.v_compareString "K1" wideStrictCan) == Just [True]
        && toMb (M.lookup H.v_compareString "K1" wideStrictSem) == Just [True]
        && toMb (M.lookup H.v_compareString "K1" wideEmptyCan) == Nothing
        && toMb (M.lookup H.v_compareString "K1" wideEmptySem) == Nothing
    -- R5 P2-1 / R6 P2: exact per-CApp-node budget boundary (`budget = 16`) in directlyDemandsFirst:
    -- `let x = addInt 1 2 in if (nestAdd d x < 0) then K1 x else K1 0` peels `3 + 2 + 2*d` CApp nodes:
    -- d = 5 leaves budget 1 -> Just [True]; d = 6 exhausts budget -> Nothing (isolating per-node deduction),
    -- paired with the wide curried CApp smoke test.
    let p2X = mkName 959990 "p2x"
        nestAdd :: Int -> IR.CoreExpr -> IR.CoreExpr
        nestAdd d e
          | d <= 0 = e
          | otherwise = IR.mkApp (IR.CPrim T.PAddInt) [nestAdd (d - 1) e, IR.CInt 1]
        mkP2Depth d =
          IR.CLet
            p2X
            IR.RepPtr
            (IR.mkApp (IR.CPrim T.PAddInt) [IR.CInt 1, IR.CInt 2])
            ( IR.mkApp
                (IR.CPrim T.PIfThenElse)
                [ IR.mkApp (IR.CPrim T.PLtInt) [nestAdd d (IR.CVar p2X), IR.CInt 0],
                  IR.CApp (IR.CCon "K1") (IR.CVar p2X),
                  IR.CApp (IR.CCon "K1") (IR.CInt 0)
                ]
            )
        p2D5Can = W.inferNativeFields False kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty IM.empty M.empty (mkP2Depth 5)
        p2D6Can = W.inferNativeFields False kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty IM.empty M.empty (mkP2Depth 6)
        buildWideApp n acc
          | n <= 0 = acc
          | otherwise = let next = IR.CApp acc (IR.CInt (fromIntegral n)) in seq next (buildWideApp (n - 1) next)
        p2WideApp = buildWideApp (2000 :: Int) (IR.CVar (mkName 959991 "fWide"))
        p2Neg =
          foldr
            (\i acc -> IR.CLet (mkName (fromIntegral (950100 + i)) "lw") IR.RepPtr (IR.mkApp (IR.CPrim T.PAddInt) [IR.CInt 1, IR.CInt 2]) acc)
            (IR.mkSeqCore IR.RepPtr p2WideApp (IR.CApp (IR.CCon "K1") (IR.CVar (mkName 950101 "lw"))))
            [1 :: Int .. 2000]
        p2NegCan = W.inferNativeFields False kChainTags CF.emptyFacts IM.empty IS.empty IM.empty IM.empty IM.empty M.empty p2Neg
    assert "R5 P2-1 / R6 P2 directlyDemandsFirst exact budget boundary (d=5 Just [True], d=6 Nothing) + wide CApp smoke" $
      toMb (M.lookup H.v_compareString "K1" p2D5Can) == Just [True]
        && toMb (M.lookup H.v_compareString "K1" p2D6Can) == Nothing
        && toMb (M.lookup H.v_compareString "K1" p2NegCan) == Nothing

    -- (h) R6 P1: Direct call-site Lower.preparePrivateArgs O(1)-C-stack verification under 2 MiB stack
    --     via Closure.entryFunction + LTail operand consumption for BOTH independent forms (N=20,000):
    --     Form A: pePlainBoxed=False, N=20,000 ForceParam + 2 interleaved ForceCapture + 1 PAbsent + first-error order;
    --     Form B: peEvalOrder=[], N=20,000 PAbsent (0 physical slots) and N=20,000 PAbsent + 1 live PBoxedLazy (1 slot + padding).
    let prepN :: Int
        prepN = 20000
        prepHalf :: Int
        prepHalf = 10000
        prepInfo = Closure.UnitInfo IM.empty (A.letBodyDemands M.empty) M.empty IM.empty IM.empty M.empty IM.empty
        prepCtx = Closure.Context M.empty IS.empty IM.empty M.empty N.emptyBindings (N.FusedEntry False) WW.emptyCodegenFacts prepInfo
        cap0 = mkName 980000 "cap0"
        cap1 = mkName 980001 "cap1"
        capBad = mkName 980099 "cBad"
        pDead = mkName 980002 "pDead"
        pLive = mkName 980003 "pLive"
        argMid = mkName 980004 "argMid"
        buildPrepParams i acc
          | i < 0 = acc
          | otherwise =
              let nm = mkName (fromIntegral (990000 + i)) "pp"
                  next = nm : acc
               in seq nm (seq next (buildPrepParams (i - 1) next))
        buildStrictSpecs i acc
          | i < 0 = acc
          | otherwise =
              let sp = W.PBoxedStrict (fromIntegral i) (mkName (fromIntegral (990000 + i)) "pp")
                  next = sp : acc
               in seq sp (seq next (buildStrictSpecs (i - 1) next))
        buildAbsentSpecs i acc
          | i < 0 = acc
          | otherwise =
              let sp = W.PAbsent (fromIntegral i) (mkName (fromIntegral (990000 + i)) "pp")
                  next = sp : acc
               in seq sp (seq next (buildAbsentSpecs (i - 1) next))
        buildIntArgs i acc
          | i < 0 = acc
          | otherwise =
              let a = IR.CInt (fromIntegral (i + 1))
                  next = a : acc
               in seq a (seq next (buildIntArgs (i - 1) next))
        buildForceSteps lo hi tailSteps =
          let go i acc
                | i < lo = acc
                | otherwise =
                    let st = D.ForceParam (fromIntegral i)
                        next = st : acc
                     in seq st (seq next (go (i - 1) next))
           in go hi tailSteps
        runPrepTest sym callerArgTys mkCallerScope wf entry callArgs =
          Closure.entryFunction
            sym
            False
            callerArgTys
            [LGc]
            ( \vals -> do
                ops <- Lower.preparePrivateArgs prepCtx (mkCallerScope vals) wf entry callArgs
                Build.close (LTail (LSymbol "mlf.worker.980000.ww") ops)
            )
            Closure.initial
        extractTail (LowFunction _ _ _ _ blocks) = case blocks of
          [LowBlock _ _ insts (LTail _ ops)] -> pure (insts, ops)
          _ -> fail "R6 P1 expected single LTail block from preparePrivateArgs"
        isSubstr needle haystack =
          let startsWith [] _ = True
              startsWith _ [] = False
              startsWith (x : xs) (y : ys) = x == y && startsWith xs ys
              go [] = null needle
              go s@(_ : ys) = startsWith needle s || go ys
           in go haystack
        -- Form A: N=20,000 strict params + 1 PAbsent + 2 interleaved ForceCapture (cap0 before 0..9999, cap1 before 10000..19999)
        formAParams = buildPrepParams (prepN - 1) [pDead]
        formASpecs = buildStrictSpecs (prepN - 1) [W.PAbsent (fromIntegral prepN) pDead]
        formAEvalOrder =
          D.ForceCapture 0
            : buildForceSteps 0 (prepHalf - 1) (D.ForceCapture 1 : buildForceSteps prepHalf (prepN - 1) [])
        formAArgs = case buildIntArgs (prepN - 1) [IR.CInt 999999] of
          _ : restArgs -> IR.CVar argMid : restArgs
          [] -> []
        formAWf = A.WorkerFunction formAParams (IR.CInt 0) [cap0, cap1] S.empty (A.EntryDemand [] True)
        formAEntry = W.PrivateEntry "mlf.worker.980000.ww" True False [0, 1] formASpecs formAEvalOrder [] 0 0 W.RetBoxed [LGc] IS.empty
        mkFormAScope vals = case vals of
          [v0, v1, v2] ->
            Closure.addLocal (Closure.addLocal (Closure.addLocal Closure.emptyScope cap0 v0 False) cap1 v1 False) argMid v2 False
          _ -> Closure.emptyScope
    (formAFn, _) <- checked (runPrepTest "r6.prep.formA" [LGc, LGc, LGc] mkFormAScope formAWf formAEntry formAArgs)
    (formAInsts, formAOps) <- extractTail formAFn
    let forcedRegs =
          [ (argVal, dstReg)
          | LCall [(dstReg, LGc)] (LSymbol s) [(LGc, argVal)] <- formAInsts,
            H.unpack s == "mlf.force"
          ]
        lastOpOf xs = case xs of
          [] -> error "empty ops"
          y : ys -> Std.foldlStrict (\_ z -> z) y ys
        (capOp0, capOp1, paramOp0, paramOp1) = case formAOps of
          a : b : c : d : _ -> (a, b, c, d)
          _ -> error "expected >=4 ops"
        lastParamOp = lastOpOf formAOps
        eqLowOp (t1, v1) (t2, v2) = sameType t1 t2 && eqVal v1 v2
        eqVal a b = case (a, b) of
          (LReg x, LReg y) -> x == y
          (LImm x, LImm y) -> x == y
          (LBits x, LBits y) -> x == y
          _ -> False
    assert "R6 P1 Form A: pePlainBoxed=False, 20002 steps/ops, interleaved ForceCapture/ForceParam order, exact first & last values" $
      not (W.pePlainBoxed formAEntry)
        && length (W.peEvalOrder formAEntry) == prepN + 2
        && length formAOps == prepN + 2
        && case forcedRegs of
          [(LReg 0, r0), (LReg 2, r2), (LReg 1, r1)] ->
            eqLowOp capOp0 (LGc, LReg r0)
              && eqLowOp capOp1 (LGc, LReg r1)
              && eqLowOp paramOp0 (LGc, LReg r2)
              && eqLowOp paramOp1 (LGc, LImm 5)
              && eqLowOp lastParamOp (LGc, LImm (fromIntegral (prepN * 2 + 1)))
          _ -> False

    -- Form A first-error ordering: ForceCapture unbound fails before missing param; missing param 0 fails before missing param 1
    let errCapWf = A.WorkerFunction [pLive] (IR.CInt 0) [capBad] S.empty (A.EntryDemand [] True)
        errCapEntry = W.PrivateEntry "mlf.worker.980001.ww" True False [0] [W.PBoxedStrict 0 pLive] [D.ForceCapture 0] [] 0 0 W.RetBoxed [LGc] IS.empty
        errParamWf = A.WorkerFunction [pLive, pDead] (IR.CInt 0) [] S.empty (A.EntryDemand [] True)
        errParamEntry = W.PrivateEntry "mlf.worker.980002.ww" True False [] [W.PBoxedLazy 0 pLive, W.PBoxedStrict 1 pDead] [] [] 0 0 W.RetBoxed [LGc] IS.empty
        err1 = runPrepTest "r6.prep.err1" [] (\_ -> Closure.emptyScope) errCapWf errCapEntry []
        err2 = runPrepTest "r6.prep.err2" [] (\_ -> Closure.emptyScope) errParamWf errParamEntry []
        err3 = runPrepTest "r6.prep.err3" [] (\_ -> Closure.emptyScope) errParamWf errParamEntry [IR.CInt 1]
    assert "R6 P1 Form A first-error ordering (unbound ForceCapture -> missing lazy param 0 -> missing strict param 1)" $
      case (err1, err2, err3) of
        (T.Left m1, T.Left m2, T.Left m3) ->
          isSubstr "unbound runtime name cBad #980099" (H.unpack m1)
            && isSubstr "missing WW lazy parameter" (H.unpack m2)
            && isSubstr "missing WW strict parameter" (H.unpack m3)
        _ -> False

    -- Form B: peEvalOrder=[], N=20,000 PAbsent (B0: 0 physical slots; B1: +1 live PBoxedLazy + (2 GP, 1 FP) padding)
    let formB0Specs = buildAbsentSpecs (prepN - 1) []
        formB0Wf = A.WorkerFunction [] (IR.CInt 0) [] S.empty (A.EntryDemand [] True)
        formB0Entry = W.PrivateEntry "mlf.worker.980003.ww" True False [] formB0Specs [] [] 0 0 W.RetBoxed [LGc] IS.empty
        formB1Specs = buildAbsentSpecs (prepN - 1) [W.PBoxedLazy (fromIntegral prepN) pLive]
        formB1Args = buildIntArgs (prepN - 1) [IR.CInt 777]
        formB1Entry = W.PrivateEntry "mlf.worker.980004.ww" True False [] formB1Specs [] [] 2 1 W.RetBoxed [LGc] IS.empty
    (formB0Fn, _) <- checked (runPrepTest "r6.prep.formB0" [] (\_ -> Closure.emptyScope) formB0Wf formB0Entry [])
    (_, formB0Ops) <- extractTail formB0Fn
    (formB1Fn, _) <- checked (runPrepTest "r6.prep.formB1" [] (\_ -> Closure.emptyScope) formB0Wf formB1Entry formB1Args)
    (_, formB1Ops) <- extractTail formB1Fn
    assert "R6 P1 Form B: N=20000 PAbsent produces 0 slots (B0) and 1 live + 2 GP + 1 FP padding in exact order (B1)" $
      null formB0Ops
        && length formB1Ops == 4
        && case formB1Ops of
          [liveOp, gp0, gp1, fp0] ->
            eqLowOp liveOp (LGc, LImm 1555)
              && eqLowOp gp0 (LGc, LImm 0)
              && eqLowOp gp1 (LGc, LImm 0)
              && eqLowOp fp0 (LF64, LBits 0)
          _ -> False

  -- 11. Round 2 P2-2 & P2-3:
  --     (a) Genuine ParamAbsent physically drops unused slot (`PAbsent` & `length peArgTypes == 2`);
  --     (b) Varying-width mutual ST workers emit fuel decrement (`LSub _ 1`), `mlf.worker.*` slow fallback,
  --         and `mlf_execute_st_lazy`, with boxed `mlf.worker.*` preserved past dead-adapter pruning;
  --     (c) Direct 4-ABI MixedABI `(7,1)<->(2,9)` and `(4,0)<->(0,4)` peArgTypes / (padGP, padFP) proof.
  do
    let mkLam ps b = foldr (\p' acc -> IR.CLam p' IR.RepPtr acc) b ps
        -- (a) Genuine ParamAbsent
        uf = mkName 890001 "useFirst"
        uN = mkName 890002 "n"
        uA = mkName 890003 "a"
        uDead = mkName 890004 "unused"
        ufBody =
          IR.mkApp
            (IR.CPrim T.PIfThenElse)
            [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CVar uN, IR.CInt 1],
              IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar uA, IR.CInt 1],
              IR.mkApp (IR.CVar uf) [IR.mkApp (IR.CPrim T.PSubInt) [IR.CVar uN, IR.CInt 1], IR.CVar uA, IR.CInt 0]
            ]
        ufFs = M.singleton uf (A.WorkerFunction [uN, uA, uDead] ufBody [] (S.fromList IR.compareXName [uN, uA]) (A.EntryDemand [uN] True))
        W.PrivatePlan ufEntries _ =
          W.planPrivate (N.FusedEntry False) M.empty M.empty IM.empty WW.emptyCodegenFacts IS.empty IS.empty IM.empty IM.empty ufFs (IR.mkApp (IR.CVar uf) [IR.CInt 3, IR.CInt 41, IR.CInt 0])
    case IM.lookup 890001 ufEntries of
      T.Just pe ->
        let hasAbsent2 = any (\p' -> case p' of W.PAbsent 2 _ -> True; _ -> False) (W.peParams pe)
         in assert "R2 P2-2 genuine ParamAbsent drops physical slot (PAbsent 2, len peArgTypes == 2)" $
              hasAbsent2 && length (W.peArgTypes pe) == 2
      T.Nothing -> fail "R2 P2-2 missing useFirst entry"

    -- (b) Varying-width mutual ST loop (2-arg <-> 3-arg) lowers with fuel decrement + mlf.worker.* fallback + mlf_execute_st_lazy
    let stA = mkName 890010 "stA"
        stB = mkName 890011 "stB"
        sa0 = mkName 890012 "n"
        sa1 = mkName 890013 "acc"
        sb0 = mkName 890014 "n"
        sb1 = mkName 890015 "acc"
        sb2 = mkName 890016 "step"
        nxA = mkName 890017 "nxA"
        nxB = mkName 890018 "nxB"
        stABody =
          IR.mkApp
            (IR.CPrim T.PIfThenElse)
            [ IR.mkApp (IR.CPrim T.PEqInt) [IR.CVar sa0, IR.CInt 0],
              IR.CApp (IR.CPrim T.PSTReturn) (IR.CVar sa1),
              IR.mkApp
                (IR.CPrim T.PSTBind)
                [ IR.CApp (IR.CPrim T.PSTReturn) (IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar sa1, IR.CInt 1]),
                  IR.CLam nxA IR.RepPtr (IR.mkApp (IR.CVar stB) [IR.mkApp (IR.CPrim T.PSubInt) [IR.CVar sa0, IR.CInt 1], IR.CVar nxA, IR.CInt 1])
                ]
            ]
        stBBody =
          IR.mkApp
            (IR.CPrim T.PIfThenElse)
            [ IR.mkApp (IR.CPrim T.PEqInt) [IR.CVar sb0, IR.CInt 0],
              IR.CApp (IR.CPrim T.PSTReturn) (IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar sb1, IR.CVar sb2]),
              IR.mkApp
                (IR.CPrim T.PSTBind)
                [ IR.CApp (IR.CPrim T.PSTReturn) (IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar sb1, IR.CVar sb2]),
                  IR.CLam nxB IR.RepPtr (IR.mkApp (IR.CVar stA) [IR.mkApp (IR.CPrim T.PSubInt) [IR.CVar sb0, IR.CInt 1], IR.CVar nxB])
                ]
            ]
        stRoot =
          IR.CLetRec
            [(stA, IR.RepPtr, mkLam [sa0, sa1] stABody), (stB, IR.RepPtr, mkLam [sb0, sb1, sb2] stBBody)]
            (IR.CApp (IR.CPrim T.PRunST) (IR.mkApp (IR.CVar stA) [IR.CInt 600, IR.CInt 1]))
        stUnit = N.PreparedNativeUnit (N.prepareBody stRoot M.empty [] WW.emptyCodegenFacts N.emptyBindings) (N.FusedEntry False)
    Lower.NativeStream stDecls stStep <- checked (Lower.streamNative stUnit)
    let drainSt acc step = case step of
          T.Left err -> fail (H.unpack err)
          T.Right (Lower.Complete _ _ _) -> pure (reverse acc)
          T.Right (Lower.Emit fn rest) -> do
            checked (NCG.validate stDecls fn)
            drainSt (fn : acc) rest
    stFns <- drainSt [] stStep
    let fnNames = [H.unpack n | LowFunction n _ _ _ _ <- stFns]
        hasFuelDecAndFallback stSym wSym =
          any
            ( \(LowFunction n _ _ _ blocks) ->
                H.unpack n == stSym
                  && any (\(LowBlock _ _ ops _) -> any (\op -> case op of LBin _ LI64 LSub _ (LImm 1) -> True; _ -> False) ops) blocks
                  && any (\(LowBlock _ _ ops _) -> any (\op -> case op of LCall _ (LSymbol s) _ -> H.unpack s == wSym; _ -> False) ops) blocks
                  && any (\(LowBlock _ _ ops _) -> any (\op -> case op of LCall _ (LSymbol s) _ -> H.unpack s == "mlf_execute_st_lazy"; _ -> False) ops) blocks
            )
            stFns
    assert "R2 P2-2 varying-width ST workers emit fuel decrement, mlf.worker.* slow path, mlf_execute_st_lazy, and retain boxed fallbacks" $
      hasFuelDecAndFallback "mlf.st.worker.890010" "mlf.worker.890010"
        && hasFuelDecAndFallback "mlf.st.worker.890011" "mlf.worker.890011"
        && "mlf.worker.890010" `elem` fnNames
        && "mlf.worker.890011" `elem` fnNames

    -- (c) Direct 4-ABI MixedABI slot shape verification: (7,1)<->(2,9) and (4,0)<->(0,4)
    let g7f1 = mkName 890020 "g7f1"
        g2f9 = mkName 890021 "g2f9"
        gp7_0 = mkName 890030 "g0"
        gp7Rest = [mkName (fromIntegral (890030 + i)) "g" | i <- [1 .. 6]]
        gp7 = gp7_0 : gp7Rest
        fp1 = mkName 890037 "f"
        gp2_0 = mkName 890040 "g0"
        gp2_1 = mkName 890041 "g1"
        gp2 = [gp2_0, gp2_1]
        fp9 = [mkName (fromIntegral (890042 + i)) "f" | i <- [0 .. 8]]
        np40 = mkName 890060 "np40"
        np04 = mkName 890061 "np04"
        g4_0 = mkName 890070 "g0"
        g4 = g4_0 : [mkName (fromIntegral (890070 + i)) "g" | i <- [1 .. 3]]
        f4_0 = mkName 890074 "f0"
        f4 = f4_0 : [mkName (fromIntegral (890074 + i)) "f" | i <- [1 .. 3]]
        addD a b = IR.mkApp (IR.CPrim T.PAddDouble) [a, b]
        addI a b = IR.mkApp (IR.CPrim T.PAddInt) [a, b]
        -- Non-kernel guard (`CCase`) keeps all 4 workers eligible for WW Double parameter unboxing.
        nkGuard x e = IR.CCase x T.Nothing IR.RepPtr [IR.CoreAlt (T.XDefaultPattern T.Nothing) e]
        seqAll vars body = foldr (\v acc -> IR.mkSeqCore IR.RepPtr (IR.CVar v) acc) body vars
        g7Body =
          nkGuard
            (IR.CVar gp7_0)
            ( seqAll
                [fp1]
                ( IR.mkApp
                    (IR.CPrim T.PIfThenElse)
                    [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, IR.CVar gp7_0],
                      IR.mkApp (IR.CVar g2f9) ([IR.mkApp (IR.CPrim T.PSubInt) [IR.CVar gp7_0, IR.CInt 1], foldl1 addI (map IR.CVar gp7Rest)] ++ replicate 9 (addD (IR.CVar fp1) (IR.CDouble 1.0))),
                      addD (IR.CVar fp1) (IR.CApp (IR.CPrim T.PIntToDouble) (foldl1 addI (map IR.CVar gp7)))
                    ]
                )
            )
        g2Body =
          let fsumExpr = foldl1 addD (map IR.CVar fp9)
           in nkGuard
                (IR.CVar gp2_0)
                ( seqAll
                    fp9
                    ( IR.mkApp
                        (IR.CPrim T.PIfThenElse)
                        [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, IR.CVar gp2_0],
                          IR.mkApp (IR.CVar g7f1) ([IR.mkApp (IR.CPrim T.PSubInt) [IR.CVar gp2_0, IR.CInt 1]] ++ replicate 6 (IR.CVar gp2_1) ++ [fsumExpr]),
                          addD fsumExpr (IR.CApp (IR.CPrim T.PIntToDouble) (IR.CVar gp2_1))
                        ]
                    )
                )
        np40Body =
          nkGuard
            (IR.CVar g4_0)
            ( IR.mkApp
                (IR.CPrim T.PIfThenElse)
                [ IR.mkApp (IR.CPrim T.PLtInt) [IR.CInt 0, IR.CVar g4_0],
                  IR.mkApp (IR.CVar np04) (map (IR.CApp (IR.CPrim T.PIntToDouble) . IR.CVar) g4),
                  IR.CApp (IR.CPrim T.PIntToDouble) (foldl1 addI (map IR.CVar g4))
                ]
            )
        np04Body =
          let fsumExpr = foldl1 addD (map IR.CVar f4)
           in nkGuard
                (IR.CVar f4_0)
                ( seqAll
                    f4
                    ( IR.mkApp
                        (IR.CPrim T.PIfThenElse)
                        [ IR.mkApp (IR.CPrim T.PLtDouble) [IR.CDouble 0.5, IR.CVar f4_0],
                          IR.mkApp (IR.CVar np40) (replicate 4 (IR.CInt 0)),
                          fsumExpr
                        ]
                    )
                )
        mFs =
          M.fromList
            IR.compareXName
            [ (g7f1, A.WorkerFunction (gp7 ++ [fp1]) g7Body [] (S.fromList IR.compareXName (gp7 ++ [fp1])) (A.EntryDemand (gp7 ++ [fp1]) True)),
              (g2f9, A.WorkerFunction (gp2 ++ fp9) g2Body [] (S.fromList IR.compareXName (gp2 ++ fp9)) (A.EntryDemand (gp2 ++ fp9) True)),
              (np40, A.WorkerFunction g4 np40Body [] (S.fromList IR.compareXName g4) (A.EntryDemand g4 True)),
              (np04, A.WorkerFunction f4 np04Body [] (S.fromList IR.compareXName f4) (A.EntryDemand f4 True))
            ]
        mRoot =
          addD
            (IR.mkApp (IR.CVar g7f1) (replicate 7 (IR.CInt 1) ++ [IR.CDouble 0.5]))
            (IR.mkApp (IR.CVar np40) (replicate 4 (IR.CInt 1)))
        -- Supply the same declarations as the source-level MixedABI fixture.
        def n gp fp rhs = (n, IR.RepPtr, IR.mkLam ([(x, IR.RepPtr) | x <- gp] ++ [(x, IR.RepDouble) | x <- fp]) rhs)
        mCore = IR.CLetRec [def g7f1 gp7 [fp1] g7Body, def g2f9 gp2 fp9 g2Body, def np40 g4 [] np40Body, def np04 [] f4 np04Body] mRoot
        W.PrivatePlan mEntries _ =
          W.planPrivate (N.FusedEntry False) M.empty M.empty IM.empty WW.emptyCodegenFacts IS.empty IS.empty IM.empty IM.empty mFs mCore
        countTy target tys = length [() | t <- tys, sameType t target]
        shapeOf nid = case IM.lookup nid mEntries of
          T.Just pe -> Just (countTy LGc (W.peArgTypes pe), countTy LF64 (W.peArgTypes pe), W.pePadGP pe, W.pePadFP pe)
          T.Nothing -> Nothing
        gotShapes = (shapeOf 890020, shapeOf 890021, shapeOf 890060, shapeOf 890061)
    assert ("R2 P2-3 MixedABI exact slot shapes got=" ++ show gotShapes) $
      gotShapes == (Just (7, 9, 0, 8), Just (7, 9, 5, 0), Just (4, 0, 0, 0), Just (0, 4, 0, 0))

checkWaveB2aInvariants :: IO ()
checkWaveB2aInvariants = do
  let sig name = case runtimeSignature name of
        T.Nothing -> NativeHelpers.helperSignature name
        found -> found
      verifyFn fn = checked (verifyLow sig fn)
      countSym sym fn = length [() | s <- NativeHelpers.referencedSymbols fn, H.unpack s == sym]
      hasSelect (LowFunction _ _ _ _ blks) = any (\(LowBlock _ _ ops _) -> any (\op -> case op of LSelect {} -> True; _ -> False) ops) blks

  -- 1. P1-1: Cross-block dominator known elimination (diamond + nested branches)
  --    at both default budget and specializeWith 0.
  do
    let diamond =
          LowFunction
            "b2a.diamond"
            False
            [(0, LGc), (1, LI1)]
            [LGc]
            [ LowBlock 0 [] [NativeHelpers.helperCall 2 "mlf.force" [LReg 0]] (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock 1 [] [NativeHelpers.helperCall 3 "mlf.force" [LReg 0]] (LJump (LowEdge 3 [LReg 3])),
              LowBlock 2 [] [NativeHelpers.helperCall 4 "mlf.force" [LReg 0]] (LJump (LowEdge 3 [LReg 4])),
              LowBlock 3 [(5, LGc)] [NativeHelpers.helperCall 6 "mlf.force" [LReg 0]] (LRet [LReg 6])
            ]
        opt = Specialize.specialize diamond
        opt0 = Specialize.specializeWith 0 diamond
    mapM_ verifyFn [diamond, opt, opt0]
    assert "B2a diamond eliminates all 3 dominated forces (default budget)" (countSym "mlf.force.deferred" opt == 1 && countSym "mlf.force" opt == 0)
    assert "B2a diamond eliminates all 3 dominated forces (specializeWith 0)" (countSym "mlf.force" opt0 == 1 && countSym "mlf.force.deferred" opt0 == 0)

  -- 2. P1-1: Loop header must NOT inherit latch facts; backedge with block params.
  do
    let loopFn =
          LowFunction
            "b2a.loop"
            False
            [(0, LGc), (1, LGc), (2, LI1)]
            [LGc]
            [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 0])),
              LowBlock
                1
                [(3, LGc)]
                [ NativeHelpers.helperCall 4 "mlf.force" [LReg 0],
                  NativeHelpers.helperCall 5 "mlf.force" [LReg 1]
                ]
                (LBranch (LReg 2) (LowEdge 2 [LReg 5]) (LowEdge 3 [])),
              LowBlock 2 [(6, LGc)] [] (LRet [LReg 6]),
              LowBlock
                3
                []
                [ NativeHelpers.helperCall 7 "mlf.force" [LReg 0],
                  NativeHelpers.helperCall 8 "mlf.force" [LReg 1]
                ]
                (LJump (LowEdge 1 [LReg 7]))
            ]
        opt = Specialize.specialize loopFn
    mapM_ verifyFn [loopFn, opt]
    -- Entry 0 does not force; header 1 forces %0 and %1 (2 dynamic forces);
    -- latch 3 is dominated by header 1 so both forces in 3 are reused (0 extra forces).
    assert "B2a loop header forces both args and latch reuses both without leaking back" (countSym "mlf.force.deferred" opt == 2)

  -- 3. P1-1: Irreducible 2-entry loop + non-dominated sibling join.
  do
    let irred =
          LowFunction
            "b2a.irred"
            False
            [(0, LGc), (1, LGc), (2, LGc), (3, LI1)]
            [LGc]
            [ LowBlock 0 [] [NativeHelpers.helperCall 4 "mlf.force" [LReg 0]] (LBranch (LReg 3) (LowEdge 1 [LReg 4]) (LowEdge 2 [LReg 4])),
              LowBlock
                1
                [(5, LGc)]
                [ NativeHelpers.helperCall 6 "mlf.force" [LReg 0],
                  NativeHelpers.helperCall 7 "mlf.force" [LReg 1]
                ]
                (LBranch (LReg 3) (LowEdge 2 [LReg 7]) (LowEdge 3 [LReg 6])),
              LowBlock
                2
                [(8, LGc)]
                [ NativeHelpers.helperCall 9 "mlf.force" [LReg 0],
                  NativeHelpers.helperCall 10 "mlf.force" [LReg 2]
                ]
                (LBranch (LReg 3) (LowEdge 1 [LReg 10]) (LowEdge 3 [LReg 9])),
              LowBlock
                3
                [(11, LGc)]
                [ NativeHelpers.helperCall 12 "mlf.force" [LReg 1],
                  NativeHelpers.helperCall 13 "mlf.force" [LReg 0]
                ]
                (LRet [LReg 12])
            ]
        opt = Specialize.specialize irred
    mapM_ verifyFn [irred, opt]
    -- %0 forced once in 0 (reused in 1, 2, 3); %1 forced in 1 and 3 (not dominated); %2 forced in 2. Total = 4.
    assert "B2a irreducible CFG reuses entry dominator only and keeps non-dominated forces" (countSym "mlf.force.deferred" opt == 4)

  -- 4. P1-1: comparisonBranch exports ONLY pre-fusion known (no leak of dest/flag)
  --    and rejects fusion when comparison result or flag is passed as an edge arg.
  do
    let cmpDom =
          LowFunction
            "b2a.cmpDom"
            False
            [(0, LGc), (1, LGc)]
            [LGc]
            [ LowBlock
                0
                []
                [ NativeHelpers.helperCall 2 "mlf.force" [LReg 0],
                  LCall [(3, LGc)] (LSymbol "mlf_lt_int") [(LGc, LReg 2), (LGc, LReg 1)],
                  LCmp 4 LGc LEq (LReg 3) (LImm 6)
                ]
                (LBranch (LReg 4) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock 1 [] [NativeHelpers.helperCall 5 "mlf.force" [LReg 0]] (LRet [LReg 5]),
              LowBlock 2 [] [NativeHelpers.helperCall 6 "mlf.force" [LReg 2]] (LRet [LReg 6])
            ]
        cmpDomOpt = Specialize.specialize cmpDom
        cmpEdgeArg =
          LowFunction
            "b2a.cmpEdgeArg"
            False
            [(0, LGc), (1, LGc)]
            [LGc]
            [ LowBlock
                0
                []
                [ LCall [(2, LGc)] (LSymbol "mlf_lt_int") [(LGc, LReg 0), (LGc, LReg 1)],
                  LCmp 3 LGc LEq (LReg 2) (LImm 6)
                ]
                (LBranch (LReg 3) (LowEdge 1 [LReg 2]) (LowEdge 2 [])),
              LowBlock 1 [(4, LGc)] [] (LRet [LReg 4]),
              LowBlock 2 [] [] (LRet [LImm 2])
            ]
        cmpEdgeOpt = Specialize.specialize cmpEdgeArg
    mapM_ verifyFn [cmpDom, cmpDomOpt, cmpEdgeArg, cmpEdgeOpt]
    assert "B2a comparisonBranch fuses without leaking dest/flag while still propagating pre-fusion known" (not (hasSelect cmpDomOpt) && countSym "mlf.force.deferred" cmpDomOpt == 1)
    assert "B2a comparisonBranch refuses fusion when comparison result is an edge argument" (hasSelect cmpEdgeOpt)

  -- 5. P1-1 / R1 P1-A: Malformed / negative / duplicate / unreachable / missing-target CFGs
  --    (including single-block and multi-block dynamic force where missing label == next)
  --    are returned untouched so Specialize can never swallow missing edges into new blocks.
  do
    let blockShape (LowFunction _ _ _ _ blks) =
          [ (lbl, length ops, case t of LJump (LowEdge dst _) -> Just dst; _ -> Nothing)
          | LowBlock lbl _ ops t <- blks
          ]
        missingSingle =
          LowFunction
            "b2a.missingNextSingle"
            False
            [(0, LGc)]
            [LGc]
            [LowBlock 0 [] [NativeHelpers.helperCall 1 "mlf.force" [LReg 0]] (LJump (LowEdge 1 []))]
        missingMulti =
          LowFunction
            "b2a.missingNextMulti"
            False
            [(0, LGc)]
            [LGc]
            [ LowBlock 0 [] [NativeHelpers.helperCall 1 "mlf.force" [LReg 0]] (LJump (LowEdge 1 [])),
              LowBlock 1 [] [] (LJump (LowEdge 2 []))
            ]
        negSingle =
          LowFunction "b2a.negSingle" False [(0, LGc)] [LGc] [LowBlock (-1) [] [NativeHelpers.helperCall 1 "mlf.force" [LReg 0]] (LRet [LReg 1])]
        malformed =
          [ missingSingle,
            missingMulti,
            negSingle,
            LowFunction "b2a.negLbl" False [] [] [LowBlock (-1) [] [] (LRet []), LowBlock 0 [] [] (LRet [])],
            LowFunction "b2a.dupLbl" False [] [] [LowBlock 0 [] [] (LJump (LowEdge 1 [])), LowBlock 1 [] [] (LRet []), LowBlock 1 [] [] (LRet [])],
            LowFunction "b2a.unknown" False [] [] [LowBlock 0 [] [] (LJump (LowEdge 99 []))],
            LowFunction "b2a.unreach" False [] [] [LowBlock 0 [] [] (LRet []), LowBlock 5 [] [] (LRet [])]
          ]
    forM_ malformed $ \bad -> do
      let after = Specialize.specialize bad
      errBefore <- expectError (verifyLow sig bad)
      errAfter <- expectError (verifyLow sig after)
      assert "B2a malformed CFG is returned untouched by Specialize" (blockShape after == blockShape bad && errAfter == errBefore)
      pure ()
    let startsWith [] _ = True
        startsWith _ [] = False
        startsWith (a : as) (b : bs) = a == b && startsWith as bs
        hasSub needle [] = null needle
        hasSub needle hay@(_ : xs) = startsWith needle hay || hasSub needle xs
    forM_ [missingSingle, missingMulti] $ \bad -> do
      err <- expectError (verifyLow sig (Specialize.specialize bad))
      assert ("B2a missing-target-equals-next fails with unknown block: " ++ err) (hasSub "unknown block" err)

  -- 6. P1-1: Late-join deep chain (N=5000) + wide fan-out/fan-in (W=3000) under 2 MiB stack.
  do
    let n = 5000 :: H.Int
        joinLbl = n + 1
        chainBlocks =
          LowBlock 0 [] [NativeHelpers.helperCall 2 "mlf.force" [LReg 0]] (LBranch (LReg 1) (LowEdge 1 []) (LowEdge joinLbl []))
            : [LowBlock i [] [] (LJump (LowEdge (i + 1) [])) | i <- [1 .. n]]
            ++ [LowBlock joinLbl [] [NativeHelpers.helperCall 3 "mlf.force" [LReg 0]] (LRet [LReg 3])]
        chainFn = LowFunction "b2a.lateJoin" False [(0, LGc), (1, LI1)] [LGc] chainBlocks
        chainMap = IM.fromList [(i, b) | b@(LowBlock i _ _ _) <- chainBlocks]
    (rpo, inc) <- checked (Verify.domOrder 0 chainMap)
    let idoms = Verify.domParents 0 (drop 1 rpo) inc
        chainOpt = Specialize.specialize chainFn
    assert "B2a late-join deep chain idom(join) == 0 and rank forced" $
      case IM.lookup joinLbl idoms of
        T.Just (Verify.DomLink r p) -> p == 0 && r > 0
        T.Nothing -> False
    assert "B2a late-join deep chain eliminates dominated force at join" (countSym "mlf.force.deferred" chainOpt == 1)

    let w = 3000 :: H.Int
        fanJoin = w + 1
        fanBlocks =
          LowBlock 0 [] [NativeHelpers.helperCall 2 "mlf.force" [LReg 0]] (LSwitch LI64 (LReg 1) [(i, LowEdge i []) | i <- [1 .. w]] (LowEdge fanJoin []))
            : [LowBlock i [] [] (LJump (LowEdge fanJoin [])) | i <- [1 .. w]]
            ++ [LowBlock fanJoin [] [NativeHelpers.helperCall 3 "mlf.force" [LReg 0]] (LRet [LReg 3])]
        fanFn = LowFunction "b2a.wideFan" False [(0, LGc), (1, LI64)] [LGc] fanBlocks
        fanMap = IM.fromList [(i, b) | b@(LowBlock i _ _ _) <- fanBlocks]
    (fanRpo, fanInc) <- checked (Verify.domOrder 0 fanMap)
    let fanIdoms = Verify.domParents 0 (drop 1 fanRpo) fanInc
        fanOpt = Specialize.specialize fanFn
    assert "B2a wide fan-out/fan-in idom(join) == 0 and eliminates dominated force" $
      (case IM.lookup fanJoin fanIdoms of T.Just (Verify.DomLink r p) -> p == 0 && r > 0; T.Nothing -> False)
        && countSym "mlf.force.deferred" fanOpt == 1

  -- 7. P1-1 / R1 P2-2 / PR-B3a P1-5: Per-category Budget locks exact LTryBump batches
  --    (6+6+6+2 for 20 objects under allocFuel=64), LOverflow count (10), and exact boundary
  --    transitions at forceFuel=1024, scalarFuel=256, and allocFuel=64 (16/17 unbatched, 42/43 batched).
  do
    let tryBumps (LowFunction _ _ _ _ blks) = [(bytes, mask) | LowBlock _ _ _ (LTryBump bytes mask _ _) <- blks]
        addOverflows (LowFunction _ _ _ _ blks) =
          length [() | LowBlock _ _ ops _ <- blks, LOverflow _ _ LAdd _ _ <- ops]
        allocs = [NativeHelpers.helperCall (100 + i) "mlf.construct.1" [LImm 7, LReg 0] | i <- [0 .. 19]]
        forces = [NativeHelpers.helperCall (200 + i) "mlf.force" [LReg i] | i <- [0 .. 29]]
        adds = [LCall [(300 + i, LGc)] (LSymbol "mlf_add_int") [(LGc, LReg (200 + i)), (LGc, LImm 3)] | i <- [0 .. 9]]
        budgetFn =
          LowFunction
            "b2a.budget"
            False
            [(i, LGc) | i <- [0 .. 29]]
            [LGc]
            [LowBlock 0 [] (allocs ++ forces ++ adds) (LRet [LReg 309])]
        budgetOpt = Specialize.specialize budgetFn
    mapM_ verifyFn [budgetFn, budgetOpt]
    assert
      "B3a separate budgets lock exact 6+6+6+2 LTryBump batches, 30 inline forces, and 10 LOverflow LAdd"
      ( tryBumps budgetOpt == [(96, 63), (96, 63), (96, 63), (32, 3)]
          && addOverflows budgetOpt == 10
          && countSym "mlf.force.deferred" budgetOpt == 30
          && countSym "mlf.force" budgetOpt == 0
          && countSym "mlf.integer.8" budgetOpt == 0
      )
    -- Boundary check: allocFuel=64 unbatched (16 vs 17 separated sites, 4 fuel each)
    -- and batched (42 vs 43 consecutive mlf.construct.1 calls: 7*6 = 42, cost 7*9 = 63, rem 1 < 4).
    let mkUnbatched k =
          LowFunction
            "b3a.unbatched"
            False
            [(0, LGc), (1, LPtr)]
            [LGc]
            [ LowBlock
                0
                []
                ( concat
                    [ [ NativeHelpers.helperCall (10 + i) "mlf.construct.1" [LImm 7, LReg (if i == 0 then 0 else 10 + i - 1)],
                        LStore LGc (LReg (10 + i)) (LReg 1) 0
                      ]
                    | i <- [0 .. k - 1]
                    ]
                )
                (LRet [LReg (10 + k - 1)])
            ]
        u16 = Specialize.specialize (mkUnbatched 16)
        u17 = Specialize.specialize (mkUnbatched 17)
        mkBatched k =
          LowFunction
            "b3a.batched"
            False
            [(0, LGc)]
            [LGc]
            [ LowBlock
                0
                []
                [NativeHelpers.helperCall (10 + i) "mlf.construct.1" [LImm 7, LReg (if i == 0 then 0 else 10 + i - 1)] | i <- [0 .. k - 1]]
                (LRet [LReg (10 + k - 1)])
            ]
        b42 = Specialize.specialize (mkBatched 42)
        b43 = Specialize.specialize (mkBatched 43)
    mapM_ verifyFn [u16, u17, b42, b43]
    assert
      "B3a allocFuel=64 boundary: 16/17 unbatched and 42/43 batched"
      ( length (tryBumps u16) == 16
          && length (tryBumps u17) == 16
          && countSym "mlf.construct.1" u16 == 16
          && countSym "mlf.construct.1" u17 == 17
          && length (tryBumps b42) == 7
          && tryBumps b42 == replicate 7 (96, 63)
          && tryBumps b43 == replicate 7 (96, 63)
          && countSym "mlf.construct.1" b42 == 42
          && countSym "mlf.construct.1" b43 == 43
      )
    -- Boundary check: 1024 vs 1025 distinct dynamic forces (forceFuel = 1024).
    let mkForces k =
          LowFunction
            "b2a.forceBound"
            False
            [(i, LGc) | i <- [0 .. k - 1]]
            [LGc]
            [LowBlock 0 [] [NativeHelpers.helperCall (k + i) "mlf.force" [LReg i] | i <- [0 .. k - 1]] (LRet [LReg (2 * k - 1)])]
        f1024 = Specialize.specialize (mkForces 1024)
        f1025 = Specialize.specialize (mkForces 1025)
    assert
      "B2a forceFuel=1024 boundary: 1024 all inline, 1025 leaves 1 mlf.force"
      ( countSym "mlf.force.deferred" f1024 == 1024
          && countSym "mlf.force" f1024 == 0
          && countSym "mlf.force.deferred" f1025 == 1024
          && countSym "mlf.force" f1025 == 1
      )
    -- Boundary check: 128 vs 129 non-folding mlf_add_int calls (scalarFuel = 256, cost 2 each).
    let mkAdds k =
          LowFunction
            "b2a.scalarBound"
            False
            [(0, LGc)]
            [LGc]
            [LowBlock 0 [] [LCall [(i + 1, LGc)] (LSymbol "mlf_add_int") [(LGc, LReg i), (LGc, LImm 3)] | i <- [0 .. k - 1]] (LRet [LReg k])]
        a128 = Specialize.specialize (mkAdds 128)
        a129 = Specialize.specialize (mkAdds 129)
    assert
      "B2a scalarFuel=256 boundary: 128 all inline LOverflow, 129 leaves 1 mlf.integer.8"
      ( addOverflows a128 == 128
          && countSym "mlf.integer.8" a128 == 0
          && addOverflows a129 == 128
          && countSym "mlf.integer.8" a129 == 1
      )

  -- 8. P1-3 / R1 P2-1: Production raw helpers AND specialized helpers lower & verify across all 4 ABIs,
  --    and mlf.construct.{1,2} guard unsigned cursor <= limit against subtraction wraparound.
  do
    let targetNames = ["mlf.construct.1", "mlf.construct.2", "mlf.apply.1", "mlf.apply.2", "mlf.eq.string", "mlf.compare.string"]
        helpers = [fn | fn <- NativeHelpers.helperDefinitions, H.unpack (NativeHelpers.helperName fn) `elem` targetNames]
        hasCursorLeLimit (LowFunction _ _ _ _ blks) =
          any (\(LowBlock _ _ ops _) -> any (\op -> case op of LCmp _ LI64 LULe _ _ -> True; _ -> False) ops) blks
    assert "B2a found all 6 production helpers" (length helpers == 6)
    forM_ [fn | fn <- helpers, H.unpack (NativeHelpers.helperName fn) `elem` ["mlf.construct.1", "mlf.construct.2"]] $ \cfn ->
      assert "B2a mlf.construct.{1,2} includes unsigned cursor <= limit guard" (hasCursorLeLimit cfn)
    forM_ helpers $ \rawFn ->
      checkHelperPaths verifyFn rawFn

  -- 9. P1-5: Narrow bitwise/LLShr mask elimination on Arm64 & X86_64 while preserving
  --    masks on arithmetic/left-shift/AShr and ABI entry/return/load/trunc across all 4 ABIs.
  do
    let hasArmMask = any (\i -> case i of Arm64Machine.Native (Arm64Phys.AUBFX {}) -> True; _ -> False)
        hasX64Mask w =
          any
            ( \i -> case (w, i) of
                (8, X64Machine.Unary X64Machine.MTrunc8 _ _) -> True
                (16, X64Machine.Unary X64Machine.MTrunc16 _ _) -> True
                (1, X64Machine.AluImm X64Machine.MAnd _ _ 1) -> True
                _ -> False
            )
    forM_ [(LI1, 1), (LI8, 8), (LI16, 16)] $ \(ty, w) -> do
      forM_ [LAnd, LOr, LXor, LLShr] $ \op -> do
        let armOps = Arm64Select.binary (-1) 2 ty op (LReg 0) (LReg 1)
            x64Ops = X64Select.binary (-1) 2 ty op (LReg 0) (LReg 1)
        assert ("B2a Arm64 skips trailing AUBFX for narrow " ++ show w) (not (hasArmMask armOps))
        assert ("B2a X86_64 skips trailing truncNarrow for narrow " ++ show w) (not (hasX64Mask w x64Ops))
      forM_ [LAdd, LSub, LMul, LShl, LAShr] $ \op -> do
        let armOps = Arm64Select.binary (-1) 2 ty op (LReg 0) (LReg 1)
            x64Ops = X64Select.binary (-1) 2 ty op (LReg 0) (LReg 1)
        assert ("B2a Arm64 keeps trailing AUBFX for arithmetic/shift " ++ show w) (hasArmMask armOps)
        assert ("B2a X86_64 keeps trailing truncNarrow for arithmetic/shift " ++ show w) (hasX64Mask w x64Ops)

    -- Full 4-ABI lowering & MachineVerify for narrow edge cases:
    -- LI1 load (0xff byte), backedge narrow param, LOverflow flag, negative literal,
    -- shifts w-1 / w / 31 / 32 / 33 feeding LZExt and unsigned compare.
    let narrowEdge =
          LowFunction
            "b2a.narrowEdge"
            True
            [(0, LPtr), (1, LI8), (2, LI16), (3, LI1), (4, LI64)]
            [LI64]
            [ LowBlock
                0
                []
                [ LLoad 5 LI1 (LReg 0) 0,
                  LBin 6 LI1 LXor (LReg 5) (LReg 3),
                  LBin 7 LI1 LAnd (LReg 6) (LImm 1),
                  LOverflow 8 9 LAdd (LReg 4) (LImm 1),
                  LBin 10 LI1 LOr (LReg 7) (LReg 9),
                  LBin 11 LI8 LLShr (LReg 1) (LImm 7),
                  LBin 12 LI8 LLShr (LReg 1) (LImm 8),
                  LBin 13 LI8 LLShr (LReg 1) (LImm 31),
                  LBin 14 LI8 LLShr (LReg 1) (LImm 32),
                  LBin 15 LI8 LLShr (LReg 1) (LImm 33),
                  LBin 16 LI8 LOr (LReg 11) (LReg 12),
                  LBin 17 LI8 LXor (LReg 16) (LReg 13),
                  LBin 18 LI8 LOr (LReg 17) (LReg 14),
                  LBin 19 LI8 LOr (LReg 18) (LReg 15),
                  LBin 33 LI8 LAnd (LReg 19) (LImm (-1)),
                  LBin 20 LI16 LLShr (LReg 2) (LImm 15),
                  LBin 21 LI16 LAnd (LReg 20) (LImm (-1))
                ]
                (LJump (LowEdge 1 [LReg 10, LReg 33, LReg 21])),
              LowBlock
                1
                [(22, LI1), (23, LI8), (24, LI16)]
                [ LUnary 25 LI64 (LZExt LI1) (LReg 22),
                  LUnary 26 LI64 (LZExt LI8) (LReg 23),
                  LUnary 27 LI64 (LZExt LI16) (LReg 24),
                  LCmp 28 LI8 LULt (LReg 23) (LImm 255),
                  LBin 29 LI1 LAnd (LReg 22) (LReg 28),
                  LBin 30 LI64 LAdd (LReg 25) (LReg 26),
                  LBin 31 LI64 LAdd (LReg 30) (LReg 27)
                ]
                (LBranch (LReg 29) (LowEdge 1 [LImm 0, LReg 23, LReg 24]) (LowEdge 2 [LReg 31])),
              LowBlock 2 [(32, LI64)] [] (LRet [LReg 32])
            ]
    verifyFn narrowEdge
    _ <- checked (Arm64Lower.lowerFunctionFor Arm64Frame.DarwinArm64ABI narrowEdge)
    _ <- checked (Arm64Lower.lowerFunctionFor Arm64Frame.LinuxAAPCS64 narrowEdge)
    _ <- checked (X64Lower.lowerPositioned X64Phys.ABISysV64 (\_ -> T.Nothing) narrowEdge)
    _ <- checked (X64Lower.lowerPositioned X64Phys.ABIWin64 (\_ -> T.Nothing) narrowEdge)
    pure ()

checkWaveB2bShrinkWrap :: IO ()
checkWaveB2bShrinkWrap = do
  let armDeferred abi fn = do
        m <- checked (Arm64Select.selectFunction fn)
        a@(Arm64Lower.Assigned _ (Arm64Lower.Plan _ normal _ transient)) <- checked (Arm64Lower.assignMachineFor abi m)
        _ <- checked (Arm64Lower.emitAssignedFor abi m a)
        pure (not (IM.null transient), normal, transient)
      x64Deferred cc fn = do
        m <- checked (X64Select.selectFunction fn)
        a@(X64Lower.Assigned _ (X64Lower.Plan _ normal _ transient)) <- checked (X64Lower.assignMachineWith cc X64Verify.OptInPublicPair m)
        _ <- checked (X64Lower.emitAssigned m a)
        pure (not (IM.null transient), normal, transient)
      checkBothDeferred label expected fn = do
        (dDar, _, _) <- armDeferred Arm64Frame.DarwinArm64ABI fn
        (dLin, _, _) <- armDeferred Arm64Frame.LinuxAAPCS64 fn
        (dSysV, _, _) <- x64Deferred X64Phys.ABISysV64 fn
        (dWin, _, _) <- x64Deferred X64Phys.ABIWin64 fn
        assert ("B2b Darwin Arm64 " ++ label) (dDar == expected)
        assert ("B2b Linux Arm64 " ++ label) (dLin == expected)
        assert ("B2b SysV64 " ++ label) (dSysV == expected)
        assert ("B2b Win64 stays entry-framed for " ++ label) (not dWin)

  -- 1. Multi-site non-clobber & distinct per-site frame peaks + Win64 static transient invariants.
  do
    let twoSite =
          LowFunction
            "b2b.twoSite"
            False
            [(0, LI64), (1, LI64), (2, LI64), (3, LI64), (4, LI64), (5, LI64)]
            [LI64]
            [ LowBlock 0 [] [LCmp 6 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 6) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock
                1
                []
                [ LCall [(7, LI64)] (LSymbol "mlf_add_int") [(LI64, LReg 1), (LI64, LReg 2)],
                  LBin 8 LI64 LAdd (LReg 3) (LReg 4),
                  LBin 9 LI64 LAdd (LReg 8) (LReg 5),
                  LCall [(10, LI64)] (LSymbol "mlf_sub_int") [(LI64, LReg 7), (LI64, LReg 9)],
                  LBin 11 LI64 LAdd (LReg 7) (LReg 10)
                ]
                (LRet [LReg 11]),
              LowBlock 2 [] [LBin 12 LI64 LAdd (LReg 0) (LReg 1)] (LRet [LReg 12])
            ]
    checkBothDeferred "twoSite distinct peaks" True twoSite
    prof <- Host.newPhaseProfile Arm64Profile.labels
    Arm64Profile.Measured _ _ _ armPeak <- checked =<< Arm64Profile.profileMachine prof twoSite
    (X64Profile.Measured _ _ _ x64Peak, _) <- checked =<< X64Profile.profilePositionedWith X64Phys.ABISysV64 X64Verify.OptInPublicPair prof twoSite
    assert "B2b Arm64 multi-site peak == max (48, not 48+32)" (armPeak == 48)
    assert "B2b SysV64 multi-site peak == max (24, not 24+8)" (x64Peak == 24)

    -- Win64 static transientFrame invariants: 32B shadow, (depth+8)%16==0, < 4096, zero XMM6..15.
    forM_ [0, 32, 64, 512] $ \outBytes -> do
      let nArgs = if outBytes <= 32 then 4 else 4 + (outBytes - 32) `div` 8
          args = [(LI64, X64Machine.Literal i) | i <- [0 .. nArgs - 1]]
          mask = X64Alloc.bit 0 + X64Alloc.bit 1 + X64Alloc.bit 8
          tf@(X64Frame.Frame _ _ locals _ _ _ _ _) = X64Frame.transientFrame X64Phys.ABIWin64 outBytes mask
          code = X64Frame.prologue tf ++ [X64Phys.XCallSym "mlf_force"] ++ X64Frame.epilogue tf ++ [X64Phys.XRet]
      checked (X64Frame.transientSavedMask X64Phys.ABIWin64 args tf)
      checked (X64Verify.verifyStack X64Phys.ABIWin64 code)
      assert "B2b Win64 transient frame meets shadow/alignment/probe bounds" (locals >= 32 && locals < 4096 && (8 + X64Frame.frameSize tf) `mod` 16 == 0)
    let overArgs = [(LI64, X64Machine.Literal i) | i <- [0 .. 64]] -- 32 + 61*8 = 520 > 512
        badOver = X64Frame.transientFrame X64Phys.ABIWin64 520 0
        badShadow = X64Frame.Frame X64Phys.ABIWin64 [] 16 0 IM.empty 0 True (X64Alloc.FPSaves 32 0 IM.empty)
    _ <- expectError (X64Frame.transientSavedMask X64Phys.ABIWin64 overArgs badOver)
    _ <- expectError (X64Frame.transientSavedMask X64Phys.ABIWin64 [(LI64, X64Machine.Literal 0)] badShadow)

    -- SysV64 static transientFrame invariants (hasFP=False, no fixed FP, no RBP save in transient).
    forM_ [0, 16, 64, 512] $ \outBytes -> do
      let nArgs = 6 + outBytes `div` 8
          args = [(LI64, X64Machine.Literal i) | i <- [0 .. nArgs - 1]]
          mask = X64Alloc.bit 0 + X64Alloc.bit 1 + X64Alloc.bit 8
          tf@(X64Frame.Frame _ _ _ _ _ _ hasFP _) = X64Frame.transientFrame X64Phys.ABISysV64 outBytes mask
          code = X64Frame.prologue tf ++ [X64Phys.XCallSym "mlf_force"] ++ X64Frame.epilogue tf ++ [X64Phys.XRet]
      assert "PR-B3d-1 SysV64 transient frame omits fixed FP" (not hasFP)
      checked (X64Frame.transientSavedMask X64Phys.ABISysV64 args tf)
      checked (X64Verify.verifyStack X64Phys.ABISysV64 code)
      assert "PR-B3d-1 SysV64 transient frame preserves 16B alignment" ((8 + X64Frame.frameSize tf) `mod` 16 == 0)
    eSysNormFP0 <- expectError (X64Frame.normalSavedMask X64Phys.ABISysV64 (X64Frame.Frame X64Phys.ABISysV64 [] 0 0 IM.empty 0 True X64Alloc.emptyFP))
    eSysNormFP1 <- expectError (X64Frame.normalSavedMask X64Phys.ABISysV64 (X64Frame.Frame X64Phys.ABISysV64 [X64Phys.rbp] 8 0 IM.empty 0 True X64Alloc.emptyFP))
    eSysTransFP <- expectError (X64Frame.transientSavedMask X64Phys.ABISysV64 [(LI64, X64Machine.Literal 0)] (X64Frame.Frame X64Phys.ABISysV64 [] 0 0 IM.empty 0 True X64Alloc.emptyFP))
    eSysTransRbp <- expectError (X64Frame.transientSavedMask X64Phys.ABISysV64 [(LI64, X64Machine.Literal 0)] (X64Frame.Frame X64Phys.ABISysV64 [X64Phys.rbp] 0 0 IM.empty 0 False X64Alloc.emptyFP))
    assert "PR-B3d-1 SysV64 forged hasFP=True and transient RBP rejected" $
      eSysNormFP0 == "invalid fixed frame pointer flag for calling convention"
        && eSysNormFP1 == "invalid fixed frame pointer flag for calling convention"
        && eSysTransFP == "invalid transient frame layout"
        && eSysTransRbp == "invalid saved GP register in transient frame"
    -- O(1) stack regression for X86_64.MachineVerify.depthAt on 35,000-inst functions.
    let mkNops k acc =
          if k <= (0 :: Int)
            then acc
            else
              let next = X64Phys.XNop : acc
               in seq next (mkNops (k - 1) next)
        longNops = mkNops 35000
    checked (X64Verify.verifyStackSaved X64Phys.ABISysV64 0 False (X64Phys.XLabel 0 : longNops [X64Phys.XRet]))
    checked (X64Verify.verifyStackSaved X64Phys.ABISysV64 (X64Alloc.bit 5) False (X64Phys.XPush X64Phys.rbp : X64Phys.XLabel 0 : longNops [X64Phys.XPop X64Phys.rbp, X64Phys.XRet]))
    checked (X64Verify.verifyStackSaved X64Phys.ABISysV64 0 True (X64Phys.XLabel 0 : longNops [X64Phys.XRet]))
    checked (X64Verify.verifyStackSaved X64Phys.ABIWin64 0 False (X64Phys.XLabel 0 : longNops [X64Phys.XRet]))
    checked (X64Verify.verifyStackSaved X64Phys.ABIWin64 (X64Alloc.bit 3) False (X64Phys.XPush X64Phys.rbp : X64Phys.XMov X64Phys.rbp X64Phys.rsp : X64Phys.XPush X64Phys.rbx : X64Phys.XLabel 0 : longNops [X64Phys.XPop X64Phys.rbx, X64Phys.XPop X64Phys.rbp, X64Phys.XRet]))
    eLongLate <- expectError (X64Verify.verifyStackSaved X64Phys.ABISysV64 0 False (X64Phys.XLabel 0 : longNops [X64Phys.XMov X64Phys.rbp X64Phys.rax, X64Phys.XRet]))
    assert "X86_64.MachineVerify.depthAt detects late unsaved write on 35k-inst stream" (eLongLate == "instruction writes unsaved non-volatile GP register")
    pure ()

  -- 2. Call count boundaries: 0 (leaf) / 1 (Rule A) / 24 (Rule B max) / 25 (rejected).
  do
    let leaf0 = LowFunction "b2b.calls0" False [(0, LI64)] [LI64] [LowBlock 0 [] [LBin 1 LI64 LAdd (LReg 0) (LImm 1)] (LRet [LReg 1])]
        single1 =
          LowFunction
            "b2b.calls1"
            False
            [(0, LI64)]
            [LI64]
            [ LowBlock 0 [] [LCmp 1 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock 1 [] [LCall [(2, LI64)] (LSymbol "hostCall") [(LI64, LReg 0)], LBin 3 LI64 LAdd (LReg 2) (LImm 1)] (LRet [LReg 3]),
              LowBlock 2 [] [] (LRet [LReg 0])
            ]
        mkColdCalls k =
          LowFunction
            (H.literal ("b2b.calls" ++ show k))
            False
            [(0, LI64)]
            [LI64]
            [ LowBlock 0 [] [LCmp 1 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock 1 [] ([LCall [(10 + i, LI64)] (LSymbol "mlf_force") [(LI64, LReg (if i == 0 then 0 else 9 + i))] | i <- [0 .. k - 1]] ++ [LBin (10 + k) LI64 LAdd (LReg (9 + k)) (LImm 1)]) (LRet [LReg (10 + k)]),
              LowBlock 2 [] [] (LRet [LReg 0])
            ]
    checkBothDeferred "0 calls leaf" False leaf0
    checkBothDeferred "1 call Rule A" True single1
    checkBothDeferred "24 cold calls boundary" True (mkColdCalls 24)
    checkBothDeferred "25 cold calls over limit" False (mkColdCalls 25)

  -- 3. Outgoing argument bytes boundary: 512 B (deferred) vs 520 B (normal entry frame).
  do
    let mkWideCall name nArgs =
          LowFunction
            name
            False
            [(0, LI64)]
            [LI64]
            [ LowBlock 0 [] [LCmp 1 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 1) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock 1 [] [LCall [(2, LI64)] (LSymbol "mlf_force") [(LI64, LImm i) | i <- [0 .. nArgs - 1]], LBin 3 LI64 LAdd (LReg 2) (LReg 0)] (LRet [LReg 3]),
              LowBlock 2 [] [] (LRet [LReg 0])
            ]
    (a512, _, t512) <- armDeferred Arm64Frame.DarwinArm64ABI (mkWideCall "b2b.arm512" 72) -- 8 regs + 64*8 = 512 B
    (a520, _, _) <- armDeferred Arm64Frame.DarwinArm64ABI (mkWideCall "b2b.arm520" 73) -- 520 B
    (aLin512, _, _) <- armDeferred Arm64Frame.LinuxAAPCS64 (mkWideCall "b2b.armLin512" 72)
    (aLin520, _, _) <- armDeferred Arm64Frame.LinuxAAPCS64 (mkWideCall "b2b.armLin520" 73)
    (x512, _, _) <- x64Deferred X64Phys.ABISysV64 (mkWideCall "b2b.x64_512" 70) -- 6 regs + 64*8 = 512 B
    (x520, _, _) <- x64Deferred X64Phys.ABISysV64 (mkWideCall "b2b.x64_520" 71) -- 520 B
    assert "B2b Arm64 Darwin 512B deferred and locals==512" $
      a512 && case IM.lookup 1 t512 of T.Just [Arm64Frame.Frame _ loc _ _ _ _ _] -> loc == 512; _ -> False
    assert "B2b Arm64 Darwin 520B falls back" (not a520)
    assert "B2b Arm64 Linux 512B/520B boundary" (aLin512 && not aLin520)
    assert "B2b SysV64 512B/520B boundary" (x512 && not x520)

  -- 4. Wide-argument true Tail (deferred, incoming preserved) vs demoted Tail (rejected).
  --    Arm64 has 8 GP arg regs (9 params => 8B incoming stack, <= 14 volatile GPs);
  --    SysV64 has 6 GP arg regs (7 params => 8B incoming stack, <= 7 volatile GPs).
  do
    let mkWideTail name nIn nOut =
          LowFunction
            name
            False
            [(i, LI64) | i <- [0 .. nIn - 1]]
            [LI64]
            [ LowBlock 0 [] [LCmp 100 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 100) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock 1 [] [LCall [(101, LI64)] (LSymbol "mlf_force") [(LI64, LReg 0)], LBin 102 LI64 LAdd (LReg 101) (LReg 0)] (LRet [LReg 102]),
              LowBlock 2 [] [] (LTail (LSymbol "tailTarget") [(LI64, LImm i) | i <- [0 .. nOut - 1]])
            ]
    (aDarTrue, Arm64Frame.Frame _ _ _ _ armInc _ _, _) <- armDeferred Arm64Frame.DarwinArm64ABI (mkWideTail "b2b.trueTailArm" 9 9)
    (aLinTrue, _, _) <- armDeferred Arm64Frame.LinuxAAPCS64 (mkWideTail "b2b.trueTailArmLin" 9 9)
    (aDarDem, _, _) <- armDeferred Arm64Frame.DarwinArm64ABI (mkWideTail "b2b.demotedTailArm" 2 9)
    (xSysTrue, X64Frame.Frame _ _ _ _ _ x64Inc _ _, _) <- x64Deferred X64Phys.ABISysV64 (mkWideTail "b2b.trueTailX64" 7 7)
    (xSysDem, _, _) <- x64Deferred X64Phys.ABISysV64 (mkWideTail "b2b.demotedTailX64" 2 7)
    assert "B2b Arm64 wide true tail deferred and emptyFrame keeps incoming==8" (aDarTrue && aLinTrue && armInc == 8)
    assert "B2b Arm64 wide demoted tail falls back" (not aDarDem)
    assert "B2b SysV64 wide true tail deferred and emptyFrame keeps incoming==8" (xSysTrue && x64Inc == 8)
    assert "B2b SysV64 wide demoted tail falls back" (not xSysDem)

  -- 5. Interleaved GP / FP: both dead FP and live volatile FP across cold call defer (Arm64 & SysV64).
  do
    let deadFP =
          LowFunction
            "b2b.deadFP"
            False
            [(0, LI64), (1, LF64)]
            [LI64]
            [ LowBlock
                0
                []
                [ LBin 2 LF64 LFAdd (LReg 1) (LReg 1),
                  LCmp 3 LF64 LFOEq (LReg 2) (LReg 1)
                ]
                (LBranch (LReg 3) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock 1 [] [LCall [(4, LI64)] (LSymbol "mlf_force") [(LI64, LReg 0)], LBin 5 LI64 LAdd (LReg 4) (LReg 0)] (LRet [LReg 5]),
              LowBlock 2 [] [] (LRet [LReg 0])
            ]
        liveFP =
          LowFunction
            "b2b.liveFP"
            False
            [(0, LI64), (1, LF64)]
            [LF64]
            [ LowBlock 0 [] [LCmp 2 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock 1 [] [LCall [(3, LI64)] (LSymbol "mlf_force") [(LI64, LReg 0)], LUnary 4 LF64 LSIToFP (LReg 3), LBin 5 LF64 LFAdd (LReg 4) (LReg 1)] (LRet [LReg 5]),
              LowBlock 2 [] [] (LRet [LReg 1])
            ]
    checkBothDeferred "dead FP before cold call" True deadFP
    checkBothDeferred "live FP across cold call" True liveFP

  -- 6. Indirect targets: single non-cyclic (Rule A) deferred; multi-site or cyclic rejected.
  do
    let singleIndirect =
          LowFunction
            "b2b.indSingle"
            False
            [(0, LI64), (1, LPtr)]
            [LI64]
            [ LowBlock 0 [] [LCmp 2 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock 1 [] [LCall [(3, LI64)] (LReg 1) [(LI64, LReg 0)], LBin 4 LI64 LAdd (LReg 3) (LReg 0)] (LRet [LReg 4]),
              LowBlock 2 [] [] (LRet [LReg 0])
            ]
        multiIndirect =
          LowFunction
            "b2b.indMulti"
            False
            [(0, LI64), (1, LPtr)]
            [LI64]
            [ LowBlock 0 [] [LCmp 2 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock 1 [] [LCall [(3, LI64)] (LReg 1) [(LI64, LReg 0)], LCall [(4, LI64)] (LReg 1) [(LI64, LReg 3)], LBin 5 LI64 LAdd (LReg 4) (LReg 0)] (LRet [LReg 5]),
              LowBlock 2 [] [] (LRet [LReg 0])
            ]
    checkBothDeferred "single indirect Rule A" True singleIndirect
    checkBothDeferred "multi indirect Rule B rejected" False multiIndirect

  -- 7. P1-4 CFG & Bump.no tightening: cyclic cold + pure Bump.no accepted;
  --    mixed worker in Bump.no, non-pure Bump.no, duplicate Switch target,
  --    self-loop back to first, and unreachable blocks all rejected.
  do
    let cyclicBumpCold =
          LowFunction
            "b2b.cyclicBumpCold"
            False
            [(0, LI64), (1, LGc)]
            [LGc]
            [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 0, LReg 1])),
              LowBlock 1 [(2, LI64), (3, LGc)] [LCmp 4 LI64 LSLe (LReg 2) (LImm 0)] (LBranch (LReg 4) (LowEdge 7 []) (LowEdge 2 [])),
              LowBlock 2 [] [] (LTryBump 16 1 3 4),
              LowBlock 3 [(5, LPtr)] [LStore LI64 (LImm 268) (LReg 5) 0, LStore LGc (LReg 3) (LReg 5) 8, LUnary 6 LGc (LBitcast LPtr) (LReg 5)] (LJump (LowEdge 5 [LReg 6])),
              LowBlock 4 [] [LCall [(7, LGc)] (LSymbol "mlf.construct.1") [(LI64, LImm 0), (LGc, LReg 3)]] (LJump (LowEdge 5 [LReg 7])),
              LowBlock 5 [(8, LGc)] [LBin 9 LI64 LSub (LReg 2) (LImm 1), LCmp 10 LI64 LEq (LReg 9) (LImm 7)] (LBranch (LReg 10) (LowEdge 6 []) (LowEdge 1 [LReg 9, LReg 8])),
              LowBlock 6 [] [LCall [(11, LGc)] (LSymbol "mlf_prim2") [(LI64, LImm 0), (LGc, LReg 8), (LGc, LReg 3)]] (LJump (LowEdge 1 [LReg 9, LReg 11])),
              LowBlock 7 [] [] (LRet [LReg 3])
            ]
        cyclicBumpMixedWorker =
          LowFunction
            "b2b.cyclicBumpMixed"
            False
            [(0, LI64), (1, LGc)]
            [LGc]
            [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 0, LReg 1])),
              LowBlock 1 [(2, LI64), (3, LGc)] [LCmp 4 LI64 LSLe (LReg 2) (LImm 0)] (LBranch (LReg 4) (LowEdge 6 []) (LowEdge 2 [])),
              LowBlock 2 [] [] (LTryBump 16 1 3 4),
              LowBlock 3 [(5, LPtr)] [LStore LI64 (LImm 268) (LReg 5) 0, LStore LGc (LReg 3) (LReg 5) 8, LUnary 6 LGc (LBitcast LPtr) (LReg 5)] (LJump (LowEdge 5 [LReg 6])),
              LowBlock 4 [] [LCall [(7, LGc)] (LSymbol "mlf.construct.1") [(LI64, LImm 0), (LGc, LReg 3)], LCall [(12, LGc)] (LSymbol "mlf.worker.1") [(LGc, LReg 7)]] (LJump (LowEdge 5 [LReg 12])),
              LowBlock 5 [(8, LGc)] [LBin 9 LI64 LSub (LReg 2) (LImm 1)] (LJump (LowEdge 1 [LReg 9, LReg 8])),
              LowBlock 6 [] [] (LRet [LReg 3])
            ]
        cyclicNonPureBump =
          LowFunction
            "b2b.cyclicNonPureBump"
            False
            [(0, LI64), (1, LGc)]
            [LGc]
            [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 0, LReg 1])),
              LowBlock 1 [(2, LI64), (3, LGc)] [LCmp 4 LI64 LSLe (LReg 2) (LImm 0)] (LBranch (LReg 4) (LowEdge 6 []) (LowEdge 7 [])),
              LowBlock 7 [] [LCmp 12 LI64 LEq (LReg 2) (LImm 5)] (LBranch (LReg 12) (LowEdge 4 []) (LowEdge 2 [])),
              LowBlock 2 [] [] (LTryBump 16 1 3 4),
              LowBlock 3 [(5, LPtr)] [LStore LI64 (LImm 268) (LReg 5) 0, LStore LGc (LReg 3) (LReg 5) 8, LUnary 6 LGc (LBitcast LPtr) (LReg 5)] (LJump (LowEdge 5 [LReg 6])),
              LowBlock 4 [] [LCall [(7, LGc)] (LSymbol "mlf.construct.1") [(LI64, LImm 0), (LGc, LReg 3)]] (LJump (LowEdge 5 [LReg 7])),
              LowBlock 5 [(8, LGc)] [LBin 9 LI64 LSub (LReg 2) (LImm 1)] (LJump (LowEdge 1 [LReg 9, LReg 8])),
              LowBlock 6 [] [] (LRet [LReg 3])
            ]
        dupSwitchCyclic =
          LowFunction
            "b2b.dupSwitchCyclic"
            False
            [(0, LI64)]
            [LI64]
            [ LowBlock 0 [] [LCmp 1 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 1) (LowEdge 3 []) (LowEdge 1 [])),
              LowBlock 1 [] [] (LSwitch LI64 (LReg 0) [(1, LowEdge 2 [])] (LowEdge 2 [])),
              LowBlock 2 [] [LCall [(2, LI64)] (LSymbol "mlf_force") [(LI64, LReg 0)], LCmp 3 LI64 LEq (LReg 2) (LImm 0)] (LBranch (LReg 3) (LowEdge 3 []) (LowEdge 1 [])),
              LowBlock 3 [] [] (LRet [LReg 0])
            ]
        loopToFirst =
          LowFunction
            "b2b.loopToFirst"
            False
            [(0, LI64)]
            [LI64]
            [ LowBlock 0 [] [LCmp 1 LI64 LEq (LReg 0) (LImm 0)] (LBranch (LReg 1) (LowEdge 2 []) (LowEdge 1 [])),
              LowBlock 1 [] [LCall [(2, LI64)] (LSymbol "mlf_force") [(LI64, LReg 0)]] (LJump (LowEdge 0 [])),
              LowBlock 2 [] [] (LRet [LReg 0])
            ]
        unreachArm =
          Arm64Machine.MachineFunction
            "b2b.unreachArm"
            [(0, LI64)]
            [LI64]
            [ Arm64Machine.MachineBlock 0 [Arm64Machine.Native (Arm64Phys.ACBZ (Arm64Phys.VInt 0) 1), Arm64Machine.Native (Arm64Phys.AB 2)] [1, 2],
              Arm64Machine.MachineBlock 1 [Arm64Machine.Call [(1, LI64)] (Arm64Machine.Symbol "mlf_force") [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 0))], Arm64Machine.Return [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 1))]] [],
              Arm64Machine.MachineBlock 2 [Arm64Machine.Return [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 0))]] [],
              Arm64Machine.MachineBlock 99 [Arm64Machine.Return [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 0))]] []
            ]
        unreachX64 =
          X64Machine.MachineFunction
            "b2b.unreachX64"
            False
            [(0, LI64)]
            [LI64]
            [ X64Machine.MachineBlock 0 [X64Machine.BranchNZ (X64Phys.VInt 0) 2 1] [2, 1],
              X64Machine.MachineBlock 1 [X64Machine.Call [(1, LI64)] (X64Machine.Symbol "mlf_force") [(LI64, X64Machine.Reg (X64Phys.VInt 0))], X64Machine.Return [(LI64, X64Machine.Reg (X64Phys.VInt 1))]] [],
              X64Machine.MachineBlock 2 [X64Machine.Return [(LI64, X64Machine.Reg (X64Phys.VInt 0))]] [],
              X64Machine.MachineBlock 99 [X64Machine.Return [(LI64, X64Machine.Reg (X64Phys.VInt 0))]] []
            ]
    checkBothDeferred "cyclic cold + pure Bump.no" True cyclicBumpCold
    checkBothDeferred "cyclic Bump.no mixed worker rejected" False cyclicBumpMixedWorker
    checkBothDeferred "cyclic non-pure Bump.no rejected" False cyclicNonPureBump
    checkBothDeferred "cyclic Switch duplicate target rejected" False dupSwitchCyclic
    -- loopToFirst: block 1 has predecessor 0 with 2 distinct succs (2 and 1), and calls mlf_force (cold runtime);
    -- verify an unconditional entry to loopToFirst (single succ) is rejected instead:
    let uncondLoopToFirst =
          LowFunction
            "b2b.uncondLoopToFirst"
            False
            [(0, LI64)]
            [LI64]
            [ LowBlock 0 [] [] (LJump (LowEdge 1 [])),
              LowBlock 1 [] [LCall [(2, LI64)] (LSymbol "mlf_force") [(LI64, LReg 0)], LCmp 3 LI64 LEq (LReg 2) (LImm 0)] (LBranch (LReg 3) (LowEdge 2 []) (LowEdge 0 [])),
              LowBlock 2 [] [] (LRet [LReg 0])
            ]
    checkBothDeferred "loopToFirst conditional cold accepted" True loopToFirst
    checkBothDeferred "uncondLoopToFirst rejected" False uncondLoopToFirst
    assert "B2b Arm64 unreachable block rejected by canDeferFor" (not (Arm64Lower.canDeferFor Arm64Frame.DarwinArm64ABI unreachArm))
    assert "B2b SysV64 unreachable block rejected by canDefer" (not (X64Lower.canDefer X64Phys.ABISysV64 X64Frame.General unreachX64 IM.empty))

  -- 8. P1-3: X86_64 volatile-first GP allocation on SysV64 & Win64 + DivRem/ShiftVar/Bump preservation.
  do
    let clobberLeaf =
          LowFunction
            "b2b.x64Clobbers"
            False
            [(0, LI64), (1, LI64), (2, LI64), (3, LI64)]
            [LI64]
            [ LowBlock
                0
                []
                [ LBin 4 LI64 LSDiv (LReg 0) (LReg 1),
                  LBin 5 LI64 LShl (LReg 2) (LReg 3),
                  LBin 6 LI64 LAdd (LReg 4) (LReg 5),
                  LBin 7 LI64 LAdd (LReg 6) (LReg 3)
                ]
                (LRet [LReg 7])
            ]
    forM_ [X64Phys.ABISysV64, X64Phys.ABIWin64] $ \cc -> do
      m <- checked (X64Select.selectFunction clobberLeaf)
      r <- checked (X64Verify.verifyMachine cc X64Verify.OptInPublicPair m)
      let alloc@(X64Alloc.Allocation _ slots saved _) = X64Alloc.allocateRanges cc r
      checked (X64Verify.verifyAllocation cc r alloc)
      assert "B2b X86_64 volatile-first preserves DivRem/ShiftVar with 0 spills and 0 callee saves" (slots == 0 && saved == 0)

  -- 9. P1-1 Negative tampering tests for verifyDeferredCalls & emit (Arm64 & SysV64).
  do
    let twoSite =
          LowFunction
            "b2b.tamper"
            False
            [(0, LGc), (1, LGc), (2, LGc), (3, LGc), (4, LGc), (5, LGc)]
            [LGc]
            [ LowBlock 0 [] [LCmp 6 LGc LEq (LReg 0) (LImm 0)] (LBranch (LReg 6) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock
                1
                []
                [ LCall [(7, LGc)] (LSymbol "mlf_add_int") [(LGc, LReg 1), (LGc, LReg 2)],
                  LCall [(8, LGc)] (LSymbol "mlf_sub_int") [(LGc, LReg 3), (LGc, LReg 4)],
                  LCall [(9, LGc)] (LSymbol "mlf_eq_int") [(LGc, LReg 7), (LGc, LReg 8)],
                  LCall [(10, LGc)] (LSymbol "mlf_lt_int") [(LGc, LReg 9), (LGc, LReg 5)],
                  LUnary 11 LI64 (LBitcast LGc) (LReg 10),
                  LUnary 12 LI64 (LBitcast LGc) (LReg 5),
                  LBin 13 LI64 LOr (LReg 11) (LReg 12),
                  LUnary 14 LGc (LBitcast LI64) (LReg 13)
                ]
                (LRet [LReg 14]),
              LowBlock 2 [] [] (LRet [LReg 0])
            ]
    -- Arm64 tampering: swapped frames, dropped LGc save, extra frame, missing frame, stray key, wrong locals.
    armM <- checked (Arm64Select.selectFunction twoSite)
    Arm64Lower.Assigned armLive (Arm64Lower.Plan armAlloc armNorm _ armTrans) <- checked (Arm64Lower.assignMachineFor Arm64Frame.DarwinArm64ABI armM)
    let armOrd = Arm64Alloc.orderIntervals armLive
    case IM.lookup 1 armTrans of
      T.Just fs@[f1, f2, f3, f4] -> do
        -- Swapped frames in same block (f1 saves {3,4,5}; f4 saves {} -> swapping omits live LGc / clobbers result!)
        _ <- expectError (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI armM armLive armOrd armAlloc armNorm (IM.singleton 1 [f4, f2, f3, f1]))
        -- Missing LGc save in f1 (drop all GP saves, leave only (X29, X30))
        let emptyF = Arm64Frame.transientFrame 0 0
        _ <- expectError (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI armM armLive armOrd armAlloc armNorm (IM.singleton 1 [emptyF, f2, f3, f4]))
        -- Extra frame & missing frame in both verifyDeferredCalls and emitFor
        _ <- expectError (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI armM armLive armOrd armAlloc armNorm (IM.singleton 1 (f1 : fs)))
        _ <- expectError (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI armM armLive armOrd armAlloc armNorm (IM.singleton 1 [f1, f2, f3]))
        _ <- expectError (Arm64Lower.emitFor Arm64Frame.DarwinArm64ABI armLive armM armAlloc armNorm (IM.singleton 1 (f1 : fs)))
        _ <- expectError (Arm64Lower.emitFor Arm64Frame.DarwinArm64ABI armLive armM armAlloc armNorm (IM.singleton 1 [f1, f2, f3]))
        -- Stray key for call-free block 2 and unknown block 999
        _ <- expectError (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI armM armLive armOrd armAlloc armNorm (IM.insert 2 [emptyF] armTrans))
        _ <- expectError (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI armM armLive armOrd armAlloc armNorm (IM.insert 999 [emptyF] armTrans))
        _ <- expectError (Arm64Lower.emitFor Arm64Frame.DarwinArm64ABI armLive armM armAlloc armNorm (IM.insert 999 [emptyF] armTrans))
        -- Wrong locals (non-zero locals for register-only call)
        let badLoc = case f1 of Arm64Frame.Frame ps _ b o inc lr fp -> Arm64Frame.Frame ps 16 b o inc lr fp
        _ <- expectError (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI armM armLive armOrd armAlloc armNorm (IM.singleton 1 [badLoc, f2, f3, f4]))
        -- R2 P1-2: Dropping the entire transientMap (IM.empty) while keeping the empty entry frame
        -- MUST fail closed with exact entry-call-frame diagnostics in both verifyDeferredCalls /
        -- verifyDeferredCallsWith and emitFor (both ABIs, deferred alloc, normal alloc where
        -- verifyOrdered 0 alone would pass, and spilled slots>0 emitOps path).
        let armSiteLives = Arm64Alloc.callSiteLiveThrough armM
            armNormalAlloc = Arm64Alloc.allocateRanges armLive
            armSpilledAlloc = case armNormalAlloc of Arm64Alloc.Allocation hs _ sv svFP -> Arm64Alloc.Allocation hs 1 sv svFP
        checked (ArmVerify.verifyDeferredCallsWith Arm64Frame.DarwinArm64ABI armM armSiteLives armLive armOrd armAlloc armNorm armTrans)
        forM_ [Arm64Frame.DarwinArm64ABI, Arm64Frame.LinuxAAPCS64] $ \abi -> do
          e1 <- expectError (ArmVerify.verifyDeferredCalls abi armM armLive armOrd armAlloc armNorm IM.empty)
          e2 <- expectError (ArmVerify.verifyDeferredCalls abi armM armLive armOrd armNormalAlloc armNorm IM.empty)
          e3 <- expectError (ArmVerify.verifyDeferredCallsWith abi armM IM.empty armLive armOrd armNormalAlloc armNorm IM.empty)
          e4 <- expectError (Arm64Lower.emitFor abi armLive armM armAlloc armNorm IM.empty)
          e5 <- expectError (Arm64Lower.emitFor abi armLive armM armNormalAlloc armNorm IM.empty)
          e6 <- expectError (Arm64Lower.emitFor abi armLive armM armSpilledAlloc armNorm IM.empty)
          assert "R2 P1-2 Arm64 empty transientMap + empty frame fails with entry-call-frame error" $
            e1 == "non-deferred call requires an entry call frame"
              && e2 == "non-deferred call requires an entry call frame"
              && e3 == "non-deferred call requires an entry call frame"
              && e4 == "block 1: non-deferred call requires an entry call frame"
              && e5 == "block 1: non-deferred call requires an entry call frame"
              && e6 == "block 1: non-deferred call requires an entry call frame"
        -- R2 P1-2: Extra keys in siteLives (call-free block 2, unknown block 999, or non-empty siteLives with IM.empty transientMap).
        es1 <- expectError (ArmVerify.verifyDeferredCallsWith Arm64Frame.DarwinArm64ABI armM (IM.insert 2 [IS.empty] armSiteLives) armLive armOrd armAlloc armNorm armTrans)
        es2 <- expectError (ArmVerify.verifyDeferredCallsWith Arm64Frame.DarwinArm64ABI armM (IM.insert 2 [] armSiteLives) armLive armOrd armAlloc armNorm armTrans)
        es3 <- expectError (ArmVerify.verifyDeferredCallsWith Arm64Frame.DarwinArm64ABI armM (IM.insert 999 [IS.empty] armSiteLives) armLive armOrd armAlloc armNorm armTrans)
        es4 <- expectError (ArmVerify.verifyDeferredCallsWith Arm64Frame.DarwinArm64ABI armM (IM.insert 999 [] armSiteLives) armLive armOrd armAlloc armNorm armTrans)
        armNormalFrame <- checked (Arm64Frame.buildFrameFor Arm64Frame.DarwinArm64ABI armM armNormalAlloc)
        checked (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI armM armLive armOrd armNormalAlloc armNormalFrame IM.empty)
        _ <- checked (Arm64Lower.emitFor Arm64Frame.DarwinArm64ABI armLive armM armNormalAlloc armNormalFrame IM.empty)
        checked (ArmVerify.verifyDeferredCallsWith Arm64Frame.DarwinArm64ABI armM armSiteLives armLive armOrd armNormalAlloc armNormalFrame IM.empty)
        es5 <- expectError (ArmVerify.verifyDeferredCallsWith Arm64Frame.DarwinArm64ABI armM (IM.insert 999 [IS.empty] armSiteLives) armLive armOrd armNormalAlloc armNormalFrame IM.empty)
        assert "R2 P1-2 Arm64 extra siteLives keys rejected with exact diagnostics" $
          es1 == "block 2: extra call-site liveness"
            && es2 == "block 2: unexpected call-site liveness for call-free block"
            && es3 == "call-site liveness map contains unknown block label"
            && es4 == "call-site liveness map contains unknown block label"
            && es5 == "call-site FP audit disagrees with CFG"
        pure ()
      _ -> fail "B2b expected 4 transient frames in Arm64 tamper fixture"

    -- SysV64 tampering: swapped frames, dropped LGc save, extra/missing/stray/wrong locals.
    x64M <- checked (X64Select.selectFunction twoSite)
    X64Lower.Assigned x64Live (X64Lower.Plan x64Alloc x64Norm _ x64Trans) <- checked (X64Lower.assignMachineWith X64Phys.ABISysV64 X64Verify.OptInPublicPair x64M)
    let x64Ord = X64Alloc.orderIntervals x64Live
    case IM.lookup 1 x64Trans of
      T.Just fs@[f1, f2, f3, f4] -> do
        _ <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64Alloc x64Norm (IM.singleton 1 [f4, f2, f3, f1]))
        let emptyF = X64Frame.transientFrame X64Phys.ABISysV64 0 0
        _ <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64Alloc x64Norm (IM.singleton 1 [emptyF, f2, f3, f4]))
        _ <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64Alloc x64Norm (IM.singleton 1 (f1 : fs)))
        _ <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64Alloc x64Norm (IM.singleton 1 [f1, f2, f3]))
        _ <- expectError (X64Lower.emit x64Live x64M x64Alloc x64Norm (IM.singleton 1 (f1 : fs)))
        _ <- expectError (X64Lower.emit x64Live x64M x64Alloc x64Norm (IM.singleton 1 [f1, f2, f3]))
        _ <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64Alloc x64Norm (IM.insert 2 [emptyF] x64Trans))
        _ <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64Alloc x64Norm (IM.insert 999 [emptyF] x64Trans))
        _ <- expectError (X64Lower.emit x64Live x64M x64Alloc x64Norm (IM.insert 999 [emptyF] x64Trans))
        let badLoc = case f1 of X64Frame.Frame cc rs loc b o inc fp fps -> X64Frame.Frame cc rs (loc + 16) b o inc fp fps
        _ <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64Alloc x64Norm (IM.singleton 1 [badLoc, f2, f3, f4]))
        -- R2 P1-2: Dropping the entire transientMap (IM.empty) while keeping the empty entry frame
        -- MUST fail closed with exact entry-call-frame diagnostics in both verifyDeferredCalls /
        -- verifyDeferredCallsWith and emit (SysV64 & Win64, both deferred and normal alloc).
        let x64SiteLives = X64Alloc.callSiteLiveThrough x64M
            x64NormalAlloc = X64Alloc.allocateRanges X64Phys.ABISysV64 x64Live
        checked (X64Verify.verifyDeferredCallsWith X64Phys.ABISysV64 x64M x64SiteLives x64Live x64Ord x64Alloc x64Norm x64Trans)
        xe1 <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64Alloc x64Norm IM.empty)
        xe2 <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64NormalAlloc x64Norm IM.empty)
        xe3 <- expectError (X64Verify.verifyDeferredCallsWith X64Phys.ABISysV64 x64M IM.empty x64Live x64Ord x64NormalAlloc x64Norm IM.empty)
        xe4 <- expectError (X64Lower.emit x64Live x64M x64Alloc x64Norm IM.empty)
        xe5 <- expectError (X64Lower.emit x64Live x64M x64NormalAlloc x64Norm IM.empty)
        let win64Empty = X64Frame.emptyFrame X64Phys.ABIWin64 [(0, LGc), (1, LGc), (2, LGc), (3, LGc), (4, LGc), (5, LGc)]
        xe6 <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABIWin64 x64M x64Live x64Ord x64NormalAlloc win64Empty IM.empty)
        xe7 <- expectError (X64Lower.emit x64Live x64M x64NormalAlloc win64Empty IM.empty)
        assert "R2 P1-2 X86_64 empty transientMap + empty frame fails with entry-call-frame error" $
          xe1 == "non-deferred call requires an entry call frame"
            && xe2 == "non-deferred call requires an entry call frame"
            && xe3 == "non-deferred call requires an entry call frame"
            && xe4 == "block 1: non-deferred call requires an entry call frame"
            && xe5 == "block 1: non-deferred call requires an entry call frame"
            && xe6 == "non-deferred call requires an entry call frame"
            && xe7 == "block 1: non-deferred call requires an entry call frame"
        -- R2 P1-2: Extra keys in siteLives (call-free block 2, unknown block 999, or non-empty siteLives with IM.empty transientMap).
        xes1 <- expectError (X64Verify.verifyDeferredCallsWith X64Phys.ABISysV64 x64M (IM.insert 2 [IS.empty] x64SiteLives) x64Live x64Ord x64Alloc x64Norm x64Trans)
        xes2 <- expectError (X64Verify.verifyDeferredCallsWith X64Phys.ABISysV64 x64M (IM.insert 2 [] x64SiteLives) x64Live x64Ord x64Alloc x64Norm x64Trans)
        xes3 <- expectError (X64Verify.verifyDeferredCallsWith X64Phys.ABISysV64 x64M (IM.insert 999 [IS.empty] x64SiteLives) x64Live x64Ord x64Alloc x64Norm x64Trans)
        xes4 <- expectError (X64Verify.verifyDeferredCallsWith X64Phys.ABISysV64 x64M (IM.insert 999 [] x64SiteLives) x64Live x64Ord x64Alloc x64Norm x64Trans)
        x64NormalFrame <- checked (X64Frame.buildFrame X64Phys.ABISysV64 x64M x64NormalAlloc)
        checked (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64NormalAlloc x64NormalFrame IM.empty)
        _ <- checked (X64Lower.emit x64Live x64M x64NormalAlloc x64NormalFrame IM.empty)
        checked (X64Verify.verifyDeferredCallsWith X64Phys.ABISysV64 x64M x64SiteLives x64Live x64Ord x64NormalAlloc x64NormalFrame IM.empty)
        xes5 <- expectError (X64Verify.verifyDeferredCallsWith X64Phys.ABISysV64 x64M (IM.insert 999 [IS.empty] x64SiteLives) x64Live x64Ord x64NormalAlloc x64NormalFrame IM.empty)
        assert "R2 P1-2 X86_64 extra siteLives keys rejected with exact diagnostics" $
          xes1 == "block 2: extra call-site liveness"
            && xes2 == "block 2: unexpected call-site liveness for call-free block"
            && xes3 == "call-site liveness map contains unknown block label"
            && xes4 == "call-site liveness map contains unknown block label"
            && xes5 == "call-site FP audit disagrees with CFG"
        -- PR-B3d-1 P1-1: forged hasFP=True on SysV64 transient, normal, and deferred base frames.
        let adjustLoc loc = if loc >= 8 then loc - 8 else loc + 8
            badTransFP = case f1 of X64Frame.Frame cc rs loc b o inc _ fps -> X64Frame.Frame cc rs (adjustLoc loc) b o inc True fps
            badNormFP = case x64NormalFrame of X64Frame.Frame cc rs loc b o inc _ fps -> X64Frame.Frame cc rs (adjustLoc loc) b o inc True fps
            badDefNormFP = case x64Norm of X64Frame.Frame cc rs loc b o inc _ fps -> X64Frame.Frame cc rs loc b o inc True fps
        eBadTransFP <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64Alloc x64Norm (IM.singleton 1 [badTransFP, f2, f3, f4]))
        eEmitTransFP <- expectError (X64Lower.emit x64Live x64M x64Alloc x64Norm (IM.singleton 1 [badTransFP, f2, f3, f4]))
        eBadNormFP <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64NormalAlloc badNormFP IM.empty)
        eEmitNormFP <- expectError (X64Lower.emit x64Live x64M x64NormalAlloc (case x64NormalFrame of X64Frame.Frame cc rs loc b o inc _ fps -> X64Frame.Frame cc rs loc b o inc True fps) IM.empty)
        eBadDefNormFP <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 x64M x64Live x64Ord x64Alloc badDefNormFP x64Trans)
        eEmitDefNormFP <- expectError (X64Lower.emit x64Live x64M x64Alloc badDefNormFP x64Trans)
        assert "PR-B3d-1 P1-1 SysV64 forged hasFP=True rejected across transient, normal, and deferred base frames" $
          eBadTransFP == "block 1: invalid transient frame layout"
            && eEmitTransFP == "deferred transient frame pushed non-volatile register"
            && eBadNormFP == "non-deferred call requires an entry call frame"
            && eEmitNormFP == "block 1: non-deferred call requires an entry call frame"
            && eBadDefNormFP == "invalid base frame for deferred function"
            && eEmitDefNormFP == "deferred function cannot push in entry prologue"
        pure ()
      _ -> fail "B2b expected 4 transient frames in SysV64 tamper fixture"

    -- R2 P1-2: Demoted Tail (>8 args Arm64, >6 args SysV64) with empty entry frame & IM.empty transientMap
    -- MUST fail closed in both verify and emit; pure leaf and pure true Tail with emptyFrame MUST still pass.
    let demotedTailFn =
          LowFunction
            "b2b.demotedTail"
            False
            [(0, LI64)]
            [LI64]
            [LowBlock 0 [] [] (LTail (LSymbol "wideTarget") [(LI64, LReg 0) | _ <- [1 :: H.Int .. 9]])]
        pureLeafFn =
          LowFunction
            "b2b.pureLeaf"
            False
            [(0, LI64)]
            [LI64]
            [LowBlock 0 [] [LBin 1 LI64 LAdd (LReg 0) (LImm 1)] (LRet [LReg 1])]
        pureTailFn =
          LowFunction
            "b2b.pureTail"
            False
            [(0, LI64)]
            [LI64]
            [LowBlock 0 [] [] (LTail (LSymbol "sameTarget") [(LI64, LReg 0)])]
    dtArmM <- checked (Arm64Select.selectFunction demotedTailFn)
    Arm64Lower.Assigned dtArmLive (Arm64Lower.Plan dtArmAlloc _ _ _) <- checked (Arm64Lower.assignMachineFor Arm64Frame.DarwinArm64ABI dtArmM)
    let dtArmEmpty = Arm64Frame.emptyFrameFor Arm64Frame.DarwinArm64ABI [(0, LI64)]
    dta1 <- expectError (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI dtArmM dtArmLive (Arm64Alloc.orderIntervals dtArmLive) dtArmAlloc dtArmEmpty IM.empty)
    dta2 <- expectError (Arm64Lower.emitFor Arm64Frame.DarwinArm64ABI dtArmLive dtArmM dtArmAlloc dtArmEmpty IM.empty)
    assert "R2 P1-2 Arm64 demoted Tail + empty frame fails closed" $
      dta1 == "non-deferred call requires an entry call frame"
        && dta2 == "block 0: non-deferred demoted tail call requires an entry call frame"
    dtX64M <- checked (X64Select.selectFunction demotedTailFn)
    X64Lower.Assigned dtX64Live (X64Lower.Plan dtX64Alloc _ _ _) <- checked (X64Lower.assignMachineWith X64Phys.ABISysV64 X64Verify.OptInPublicPair dtX64M)
    let dtX64Empty = X64Frame.emptyFrame X64Phys.ABISysV64 [(0, LI64)]
    dtx1 <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 dtX64M dtX64Live (X64Alloc.orderIntervals dtX64Live) dtX64Alloc dtX64Empty IM.empty)
    dtx2 <- expectError (X64Lower.emit dtX64Live dtX64M dtX64Alloc dtX64Empty IM.empty)
    assert "R2 P1-2 X86_64 demoted Tail + empty frame fails closed" $
      dtx1 == "non-deferred call requires an entry call frame"
        && dtx2 == "block 0: non-deferred demoted tail call requires an entry call frame"
    forM_ [pureLeafFn, pureTailFn] $ \fn -> do
      am <- checked (Arm64Select.selectFunction fn)
      aa@(Arm64Lower.Assigned _ (Arm64Lower.Plan _ af _ at)) <- checked (Arm64Lower.assignMachineFor Arm64Frame.DarwinArm64ABI am)
      _ <- checked (Arm64Lower.emitAssignedFor Arm64Frame.DarwinArm64ABI am aa)
      assert "R2 P1-2 Arm64 pure leaf/true-tail stays frameless" (Arm64Frame.frameSize af == 0 && IM.null at)
      xm <- checked (X64Select.selectFunction fn)
      xa@(X64Lower.Assigned _ (X64Lower.Plan _ xf _ xt)) <- checked (X64Lower.assignMachineWith X64Phys.ABISysV64 X64Verify.OptInPublicPair xm)
      _ <- checked (X64Lower.emitAssigned xm xa)
      assert "R2 P1-2 SysV64 pure leaf/true-tail stays frameless" (X64Frame.frameSize xf == 0 && IM.null xt)

    -- Negative: same-numbered GP saved for live-across FP (both Arm64 & SysV64).
    let fpSameNumArm =
          Arm64Machine.MachineFunction
            "b2b.fpSameArm"
            [(0, LI64), (1, LF64)]
            [LF64]
            [ Arm64Machine.MachineBlock 0 [Arm64Machine.Native (Arm64Phys.ACBZ (Arm64Phys.VInt 0) 1), Arm64Machine.Native (Arm64Phys.AB 2)] [1, 2],
              Arm64Machine.MachineBlock 1 [Arm64Machine.Call [] (Arm64Machine.Symbol "mlf_force") [], Arm64Machine.Return [(LF64, Arm64Machine.Reg (Arm64Phys.VFloat 1))]] [],
              Arm64Machine.MachineBlock 2 [Arm64Machine.Return [(LF64, Arm64Machine.Reg (Arm64Phys.VFloat 1))]] []
            ]
    fpArmLive <- checked (ArmVerify.verifyMachine fpSameNumArm)
    let fpArmOrd = Arm64Alloc.orderIntervals fpArmLive
        fpArmAlloc = Arm64Alloc.Allocation (Arm64Alloc.Sparse (IM.fromList [(0, Arm64Alloc.GP 0), (1, Arm64Alloc.FP 2)])) 0 0 0
        fpArmFrame = Arm64Frame.transientFrame 0 (Arm64Alloc.bit 2) -- saves GP X2, NOT FP D2!
    _ <- expectError (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI fpSameNumArm fpArmLive fpArmOrd fpArmAlloc (Arm64Frame.emptyFrameFor Arm64Frame.DarwinArm64ABI [(0, LI64), (1, LF64)]) (IM.singleton 1 [fpArmFrame]))

    let fpSameNumX64 =
          X64Machine.MachineFunction
            "b2b.fpSameX64"
            False
            [(0, LI64), (1, LF64)]
            [LF64]
            [ X64Machine.MachineBlock 0 [X64Machine.BranchNZ (X64Phys.VInt 0) 2 1] [2, 1],
              X64Machine.MachineBlock 1 [X64Machine.Call [] (X64Machine.Symbol "mlf_force") [], X64Machine.Return [(LF64, X64Machine.Reg (X64Phys.VFloat 1))]] [],
              X64Machine.MachineBlock 2 [X64Machine.Return [(LF64, X64Machine.Reg (X64Phys.VFloat 1))]] []
            ]
    fpX64Live <- checked (X64Verify.verifyMachine X64Phys.ABISysV64 X64Verify.OptInPublicPair fpSameNumX64)
    let fpX64Ord = X64Alloc.orderIntervals fpX64Live
        fpX64Alloc = X64Alloc.Allocation (X64Alloc.Sparse (IM.fromList [(0, X64Alloc.GP 7), (1, X64Alloc.FP 2)])) 0 0 0
        fpX64Frame = X64Frame.transientFrame X64Phys.ABISysV64 0 (X64Alloc.bit 2) -- saves GP R2, NOT XMM2!
    _ <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 fpSameNumX64 fpX64Live fpX64Ord fpX64Alloc (X64Frame.emptyFrame X64Phys.ABISysV64 [(0, LI64), (1, LF64)]) (IM.singleton 1 [fpX64Frame]))

    -- Negative: dual-return second value conflict (both Arm64 & SysV64).
    let dualFn =
          LowFunction
            "b2b.dualConflict"
            False
            [(0, LGc), (1, LGc)]
            [LGc]
            [ LowBlock 0 [] [LCmp 2 LGc LEq (LReg 0) (LImm 0)] (LBranch (LReg 2) (LowEdge 1 []) (LowEdge 2 [])),
              LowBlock
                1
                []
                [ LCall [(3, LGc), (4, LGc)] (LSymbol "dualHelper") [(LGc, LReg 1)],
                  LUnary 5 LI64 (LBitcast LGc) (LReg 3),
                  LUnary 6 LI64 (LBitcast LGc) (LReg 4),
                  LBin 7 LI64 LOr (LReg 5) (LReg 6),
                  LUnary 8 LGc (LBitcast LI64) (LReg 7)
                ]
                (LRet [LReg 8]),
              LowBlock 2 [] [] (LRet [LReg 0])
            ]
    dualArmM <- checked (Arm64Select.selectFunction dualFn)
    Arm64Lower.Assigned dualArmLive (Arm64Lower.Plan dualArmAlloc@(Arm64Alloc.Allocation dualArmHomes _ _ _) dualArmNorm _ _) <- checked (Arm64Lower.assignMachineFor Arm64Frame.DarwinArm64ABI dualArmM)
    case Arm64Alloc.lookupReg 4 dualArmHomes of
      T.Just (Arm64Alloc.GP r1Reg) -> do
        let clobberSecond = Arm64Frame.transientFrame 0 (Arm64Alloc.bit r1Reg)
        _ <- expectError (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI dualArmM dualArmLive (Arm64Alloc.orderIntervals dualArmLive) dualArmAlloc dualArmNorm (IM.singleton 1 [clobberSecond]))
        pure ()
      _ -> fail "B2b expected GP home for Arm64 dual second return"

    dualX64M <- checked (X64Select.selectFunction dualFn)
    X64Lower.Assigned dualX64Live (X64Lower.Plan dualX64Alloc@(X64Alloc.Allocation dualX64Homes _ _ _) dualX64Norm _ _) <- checked (X64Lower.assignMachineWith X64Phys.ABISysV64 X64Verify.OptInPublicPair dualX64M)
    case X64Alloc.lookupReg 4 dualX64Homes of
      T.Just (X64Alloc.GP r1Reg) -> do
        let clobberSecond = X64Frame.transientFrame X64Phys.ABISysV64 0 (X64Alloc.bit r1Reg)
        _ <- expectError (X64Verify.verifyDeferredCalls X64Phys.ABISysV64 dualX64M dualX64Live (X64Alloc.orderIntervals dualX64Live) dualX64Alloc dualX64Norm (IM.singleton 1 [clobberSecond]))
        pure ()
      _ -> fail "B2b expected GP home for SysV64 dual second return"

    -- Negative: Arm64 redirect target conflict (`Call [(v, LGc)] : Parallel [(dst, Reg v)]`).
    let redirArm =
          Arm64Machine.MachineFunction
            "b2b.redirConflict"
            [(0, LGc), (1, LGc)]
            [LGc]
            [ Arm64Machine.MachineBlock 0 [Arm64Machine.Native (Arm64Phys.ACBZ (Arm64Phys.VInt 0) 1), Arm64Machine.Native (Arm64Phys.AB 2)] [1, 2],
              Arm64Machine.MachineBlock
                1
                [ Arm64Machine.Call [(2, LGc)] (Arm64Machine.Symbol "mlf_force") [(LGc, Arm64Machine.Reg (Arm64Phys.VInt 1))],
                  Arm64Machine.Parallel [(Arm64Phys.VInt 3, Arm64Machine.Reg (Arm64Phys.VInt 2))],
                  Arm64Machine.Native (Arm64Phys.AB 2)
                ]
                [2],
              Arm64Machine.MachineBlock 2 [Arm64Machine.Return [(LGc, Arm64Machine.Reg (Arm64Phys.VInt 3))]] []
            ]
        redirArmValid =
          Arm64Machine.MachineFunction
            "b2b.redirValid"
            [(0, LGc), (1, LGc)]
            [LGc]
            [ Arm64Machine.MachineBlock 0 [Arm64Machine.Native (Arm64Phys.ACBZ (Arm64Phys.VInt 0) 1), Arm64Machine.Parallel [(Arm64Phys.VInt 3, Arm64Machine.Reg (Arm64Phys.VInt 1))], Arm64Machine.Native (Arm64Phys.AB 2)] [1, 2],
              Arm64Machine.MachineBlock
                1
                [ Arm64Machine.Call [(2, LGc)] (Arm64Machine.Symbol "mlf_force") [(LGc, Arm64Machine.Reg (Arm64Phys.VInt 1))],
                  Arm64Machine.Parallel [(Arm64Phys.VInt 3, Arm64Machine.Reg (Arm64Phys.VInt 2))],
                  Arm64Machine.Native (Arm64Phys.AB 2)
                ]
                [2],
              Arm64Machine.MachineBlock 2 [Arm64Machine.Return [(LGc, Arm64Machine.Reg (Arm64Phys.VInt 3))]] []
            ]
    _ <- expectError (ArmVerify.verifyMachine redirArm) -- undominated sanity check
    Arm64Lower.Assigned rLive (Arm64Lower.Plan rAlloc@(Arm64Alloc.Allocation rHomes _ _ _) rNorm _ rTrans) <- checked (Arm64Lower.assignMachineFor Arm64Frame.DarwinArm64ABI redirArmValid)
    assert "B2b Arm64 redirect fixture defers cleanly" (not (IM.null rTrans))
    case Arm64Alloc.lookupReg 3 rHomes of
      T.Just (Arm64Alloc.GP dstReg) -> do
        let badRedir = Arm64Frame.transientFrame 0 (Arm64Alloc.bit dstReg)
        _ <- expectError (ArmVerify.verifyDeferredCalls Arm64Frame.DarwinArm64ABI redirArmValid rLive (Arm64Alloc.orderIntervals rLive) rAlloc rNorm (IM.singleton 1 [badRedir]))
        pure ()
      _ -> fail "B2b expected GP home for Arm64 redirect destination"

  -- 10. Large CFG with negative & sparse labels, deep chain, backedge, and wide fan-in/fan-out.
  do
    let n = 4000 :: H.Int
        chainArm =
          Arm64Machine.MachineFunction
            "b2b.deepArm"
            [(0, LI64)]
            [LI64]
            ( Arm64Machine.MachineBlock (-100000) [Arm64Machine.Native (Arm64Phys.ACBZ (Arm64Phys.VInt 0) (-99999)), Arm64Machine.Native (Arm64Phys.AB (-1))] [-99999, -1]
                : Arm64Machine.MachineBlock (-99999) [Arm64Machine.Call [(1, LI64)] (Arm64Machine.Symbol "mlf_force") [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 0))], Arm64Machine.Return [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 1))]] []
                : [Arm64Machine.MachineBlock (-i) [Arm64Machine.Native (Arm64Phys.AB (-(i + 1)))] [-(i + 1)] | i <- [1 .. n - 1]]
                ++ [Arm64Machine.MachineBlock (-n) [Arm64Machine.Return [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 0))]] []]
            )
        chainX64 =
          X64Machine.MachineFunction
            "b2b.deepX64"
            False
            [(0, LI64)]
            [LI64]
            ( X64Machine.MachineBlock (-100000) [X64Machine.BranchNZ (X64Phys.VInt 0) (-1) (-99999)] [-1, -99999]
                : X64Machine.MachineBlock (-99999) [X64Machine.Call [(1, LI64)] (X64Machine.Symbol "mlf_force") [(LI64, X64Machine.Reg (X64Phys.VInt 0))], X64Machine.Return [(LI64, X64Machine.Reg (X64Phys.VInt 1))]] []
                : [X64Machine.MachineBlock (-i) [X64Machine.Native (X64Phys.XJmp (-(i + 1)))] [-(i + 1)] | i <- [1 .. n - 1]]
                ++ [X64Machine.MachineBlock (-n) [X64Machine.Return [(LI64, X64Machine.Reg (X64Phys.VInt 0))]] []]
            )
    aArm@(Arm64Lower.Assigned _ (Arm64Lower.Plan _ _ _ tArm)) <- checked (Arm64Lower.assignMachineFor Arm64Frame.DarwinArm64ABI chainArm)
    _ <- checked (Arm64Lower.emitAssignedFor Arm64Frame.DarwinArm64ABI chainArm aArm)
    aX64@(X64Lower.Assigned _ (X64Lower.Plan _ _ _ tX64)) <- checked (X64Lower.assignMachineWith X64Phys.ABISysV64 X64Verify.OptInPublicPair chainX64)
    _ <- checked (X64Lower.emitAssigned chainX64 aX64)
    assert "B2b deep negative/sparse CFG defers cleanly on Arm64 & SysV64" (not (IM.null tArm) && not (IM.null tX64))

    -- R2 P1-1: Multi-call cold block + 4,000 forward call-free cold-tail blocks in topological order:
    -- (a) hot Return exit placed after cold tail -> deferred framing accepted;
    -- (b) no hot exit (both entry arms hit cold calls before the 4,000-block tail) -> normal entry frame.
    let coldTailN = 4000 :: H.Int
        armColdTailBlocks withHot =
          let entryBlk =
                if withHot
                  then Arm64Machine.MachineBlock 0 [Arm64Machine.Native (Arm64Phys.ACBZ (Arm64Phys.VInt 0) 1), Arm64Machine.Native (Arm64Phys.AB (coldTailN + 4))] [1, coldTailN + 4]
                  else Arm64Machine.MachineBlock 0 [Arm64Machine.Native (Arm64Phys.ACBZ (Arm64Phys.VInt 0) 1), Arm64Machine.Native (Arm64Phys.AB 2)] [1, 2]
              cold1 =
                Arm64Machine.MachineBlock
                  1
                  [ Arm64Machine.Call [(1, LI64)] (Arm64Machine.Symbol "mlf_force") [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 0))],
                    Arm64Machine.Call [(2, LI64)] (Arm64Machine.Symbol "mlf_add_int") [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 1)), (LI64, Arm64Machine.Reg (Arm64Phys.VInt 0))],
                    Arm64Machine.Native (Arm64Phys.AB 3)
                  ]
                  [3]
              cold2 =
                if withHot
                  then []
                  else
                    [ Arm64Machine.MachineBlock
                        2
                        [ Arm64Machine.Call [(2, LI64)] (Arm64Machine.Symbol "mlf_force") [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 0))],
                          Arm64Machine.Native (Arm64Phys.AB 3)
                        ]
                        [3]
                    ]
              chain = [Arm64Machine.MachineBlock i [Arm64Machine.Native (Arm64Phys.AB (i + 1))] [i + 1] | i <- [3 .. coldTailN + 2]]
              coldExit = Arm64Machine.MachineBlock (coldTailN + 3) [Arm64Machine.Return [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 2))]] []
              hotExit = if withHot then [Arm64Machine.MachineBlock (coldTailN + 4) [Arm64Machine.Return [(LI64, Arm64Machine.Reg (Arm64Phys.VInt 0))]] []] else []
           in entryBlk : cold1 : cold2 ++ chain ++ (coldExit : hotExit)
        x64ColdTailBlocks withHot =
          let entryBlk =
                if withHot
                  then X64Machine.MachineBlock 0 [X64Machine.BranchNZ (X64Phys.VInt 0) (coldTailN + 4) 1] [coldTailN + 4, 1]
                  else X64Machine.MachineBlock 0 [X64Machine.BranchNZ (X64Phys.VInt 0) 2 1] [2, 1]
              cold1 =
                X64Machine.MachineBlock
                  1
                  [ X64Machine.Call [(1, LI64)] (X64Machine.Symbol "mlf_force") [(LI64, X64Machine.Reg (X64Phys.VInt 0))],
                    X64Machine.Call [(2, LI64)] (X64Machine.Symbol "mlf_add_int") [(LI64, X64Machine.Reg (X64Phys.VInt 1)), (LI64, X64Machine.Reg (X64Phys.VInt 0))],
                    X64Machine.Native (X64Phys.XJmp 3)
                  ]
                  [3]
              cold2 =
                if withHot
                  then []
                  else
                    [ X64Machine.MachineBlock
                        2
                        [ X64Machine.Call [(2, LI64)] (X64Machine.Symbol "mlf_force") [(LI64, X64Machine.Reg (X64Phys.VInt 0))],
                          X64Machine.Native (X64Phys.XJmp 3)
                        ]
                        [3]
                    ]
              chain = [X64Machine.MachineBlock i [X64Machine.Native (X64Phys.XJmp (i + 1))] [i + 1] | i <- [3 .. coldTailN + 2]]
              coldExit = X64Machine.MachineBlock (coldTailN + 3) [X64Machine.Return [(LI64, X64Machine.Reg (X64Phys.VInt 2))]] []
              hotExit = if withHot then [X64Machine.MachineBlock (coldTailN + 4) [X64Machine.Return [(LI64, X64Machine.Reg (X64Phys.VInt 0))]] []] else []
           in entryBlk : cold1 : cold2 ++ chain ++ (coldExit : hotExit)
        armCTHot = Arm64Machine.MachineFunction "b2b.ctHotArm" [(0, LI64)] [LI64] (armColdTailBlocks True)
        armCTNoHot = Arm64Machine.MachineFunction "b2b.ctNoHotArm" [(0, LI64)] [LI64] (armColdTailBlocks False)
        x64CTHot = X64Machine.MachineFunction "b2b.ctHotX64" False [(0, LI64)] [LI64] (x64ColdTailBlocks True)
        x64CTNoHot = X64Machine.MachineFunction "b2b.ctNoHotX64" False [(0, LI64)] [LI64] (x64ColdTailBlocks False)
    ctAH@(Arm64Lower.Assigned _ (Arm64Lower.Plan _ _ _ ctAHT)) <- checked (Arm64Lower.assignMachineFor Arm64Frame.DarwinArm64ABI armCTHot)
    _ <- checked (Arm64Lower.emitAssignedFor Arm64Frame.DarwinArm64ABI armCTHot ctAH)
    ctAN@(Arm64Lower.Assigned _ (Arm64Lower.Plan _ ctANF _ ctANT)) <- checked (Arm64Lower.assignMachineFor Arm64Frame.DarwinArm64ABI armCTNoHot)
    _ <- checked (Arm64Lower.emitAssignedFor Arm64Frame.DarwinArm64ABI armCTNoHot ctAN)
    ctXH@(X64Lower.Assigned _ (X64Lower.Plan _ _ _ ctXHT)) <- checked (X64Lower.assignMachineWith X64Phys.ABISysV64 X64Verify.OptInPublicPair x64CTHot)
    _ <- checked (X64Lower.emitAssigned x64CTHot ctXH)
    ctXN@(X64Lower.Assigned _ (X64Lower.Plan _ ctXNF _ ctXNT)) <- checked (X64Lower.assignMachineWith X64Phys.ABISysV64 X64Verify.OptInPublicPair x64CTNoHot)
    _ <- checked (X64Lower.emitAssigned x64CTNoHot ctXN)
    assert "R2 P1-1 multi-call cold tail accepts deferred framing with hot exit and falls back to entry frame without hot exit" $
      not (IM.null ctAHT)
        && IM.null ctANT
        && Arm64Frame.frameSize ctANF > 0
        && not (IM.null ctXHT)
        && IM.null ctXNT
        && X64Frame.frameSize ctXNF > 0

  -- 11. Wave B PR-B3a (Lever D1): mlf.construct.{3..7} emission/batching without double-zeroing,
  --     Standard 41 (mlf.closure.multi.inline) non-inlining & dynamic-code preservation (P1-2),
  --     4-ABI verification & framing of all bump helpers (P1-3/P1-4), and bumpFallbackCallees (P1-5).
  do
    let mkName = T.XName
        countSymIn sym (LowFunction _ _ _ _ blks) =
          length
            [ ()
            | LowBlock _ _ ops term <- blks,
              s <-
                [n | LCall _ (LSymbol n) _ <- ops]
                  ++ [n | LTail (LSymbol n) _ <- [term]],
              H.unpack s == sym
            ]
        countBumps (LowFunction _ _ _ _ blks) =
          length [() | LowBlock _ _ _ (LTryBump {}) <- blks]
        lookupHelperSig name = case NativeHelpers.helperSignature name of
          T.Just s -> T.Just s
          T.Nothing -> runtimeSignature name
        verifyB3a fn = checked (verifyLow lookupHelperSig fn)

    -- 11a. Lower.streamNative emits mlf.construct.{3..7} for arity 3..7 (0 mlf_constructor_new,
    --      0 double-zero LStore 0 on payload fields) and keeps mlf_constructor_new for arity 8;
    --      consecutive 3..7-field constructors batch into a single LTryBump!
    let ctorTags =
          M.fromList
            H.v_compareString
            [ ("C3", (3, 3)),
              ("C4", (4, 4)),
              ("C7", (7, 7)),
              ("C8", (8, 8))
            ]
        px = mkName 910001 "px"
        mkC name n = IR.mkApp (IR.CCon name) (replicate n (IR.CVar px))
        c347Expr =
          IR.CLet
            (mkName 910002 "a")
            IR.RepPtr
            (mkC "C3" 3)
            ( IR.CLet
                (mkName 910003 "b")
                IR.RepPtr
                (mkC "C4" 4)
                (IR.mkApp (IR.CCon "C7") [IR.CVar (mkName 910002 "a"), IR.CVar (mkName 910003 "b"), IR.CVar px, IR.CVar px, IR.CVar px, IR.CVar px, IR.CVar px])
            )
        c8Expr = mkC "C8" 8
        c347Fn = mkName 910010 "build347"
        c8Fn = mkName 910011 "build8"
        rootB3a =
          IR.CLetRec
            [ (c347Fn, IR.RepPtr, IR.CLam px IR.RepPtr c347Expr),
              (c8Fn, IR.RepPtr, IR.CLam px IR.RepPtr c8Expr)
            ]
            (IR.mkApp (IR.CCon "C3") [IR.CApp (IR.CVar c347Fn) (IR.CInt 1), IR.CApp (IR.CVar c8Fn) (IR.CInt 2), IR.CInt 3])
        unitB3a = N.PreparedNativeUnit (N.prepareBody rootB3a ctorTags [] WW.emptyCodegenFacts N.emptyBindings) (N.FusedEntry False)
    Lower.NativeStream declsB3a firstB3a <- checked (Lower.streamNative unitB3a)
    let drainB3a acc step = case step of
          T.Left err -> fail (H.unpack err)
          T.Right (Lower.Complete _ _ _) -> pure (reverse acc)
          T.Right (Lower.Emit fn rest) -> do
            checked (NCG.validate declsB3a fn)
            drainB3a (fn : acc) rest
    b3aFns <- drainB3a [] firstB3a
    let findBySub sub = [fn | fn@(LowFunction n _ _ _ _) <- b3aFns, sub `isInfixOf` H.unpack n]
    case (findBySub "910010", findBySub "910011") of
      (f347 : _, f8 : _) -> do
        let opt347 = Specialize.specialize f347
        assert "PR-B3a 3..7-field constructors emit mlf.construct.{3,4,7} with 0 mlf_constructor_new and batch into 1 LTryBump" $
          countSymIn "mlf.construct.3" f347 >= 1
            && countSymIn "mlf.construct.4" f347 >= 1
            && countSymIn "mlf.construct.7" f347 >= 1
            && countSymIn "mlf_constructor_new" f347 == 0
            && countBumps opt347 == 1
        assert "PR-B3a 8-field constructor retains mlf_constructor_new" $
          countSymIn "mlf_constructor_new" f8 >= 1
      _ -> fail "PR-B3a expected lowered functions for build347 and build8"

    -- 11b. P1-2: mlf.closure.multi.inline MUST NOT inline LTryBump (standalone or mid-batch) even
    --      with static symbols, MUST split surrounding batch into exact [(16,1),(16,1)] LTryBumps,
    --      and MUST still mark result Ready (eliminating trailing mlf.force); dynamic code on
    --      thunk/closure/capture/allocate MUST stay as helper calls; static code thunk &
    --      application DO inline LTryBump.
    let bumpSpecs (LowFunction _ _ _ _ blks) =
          [(bytes, count) | LowBlock _ _ _ (LTryBump bytes count _ _) <- blks]
        multiMidBatch =
          LowFunction
            "b3a.multiMid"
            False
            [(0, LGc)]
            [LGc]
            [ LowBlock
                0
                []
                [ NativeHelpers.helperCall 1 "mlf.construct.1" [LImm 10, LReg 0],
                  NativeHelpers.helperCall 2 "mlf.closure.multi.inline" [LSymbol "some_code", LImm 0, LSymbol "bad_desc"],
                  NativeHelpers.helperCall 3 "mlf.force" [LReg 2],
                  NativeHelpers.helperCall 4 "mlf.construct.1" [LImm 11, LReg 3]
                ]
                (LRet [LReg 4])
            ]
        multiMidOpt = Specialize.specialize multiMidBatch
        multiOnlyFn =
          LowFunction
            "b3a.multiOnly"
            False
            [(0, LPtr)]
            [LGc]
            [ LowBlock
                0
                []
                [NativeHelpers.helperCall 1 "mlf.closure.multi.inline" [LSymbol "some_code", LReg 0, LSymbol "bad_desc"]]
                (LRet [LReg 1])
            ]
        multiOnlyOpt = Specialize.specialize multiOnlyFn
        dynCodeFn =
          LowFunction
            "b3a.dynCode"
            False
            [(0, LPtr), (1, LGc)]
            [LGc]
            [ LowBlock
                0
                []
                [ NativeHelpers.helperCall 2 "mlf.thunk.inline" [LImm 0, LImm 0],
                  NativeHelpers.helperCall 3 "mlf.closure.inline" [LReg 0, LImm 0],
                  NativeHelpers.helperCall 4 "mlf.closure.capture.1" [LReg 0, LReg 1],
                  NativeHelpers.helperCall 5 "mlf.allocate.thunk" [LReg 0, LImm 2],
                  NativeHelpers.helperCall 6 "mlf.allocate.closure" [LReg 0, LImm 2]
                ]
                (LRet [LReg 4])
            ]
        dynCodeOpt = Specialize.specialize dynCodeFn
        staticStdFn =
          LowFunction
            "b3a.staticStd"
            False
            [(0, LGc), (1, LGc)]
            [LGc]
            [ LowBlock
                0
                []
                [ NativeHelpers.helperCall 2 "mlf.thunk.inline" [LSymbol "fn_ok", LImm 0],
                  NativeHelpers.helperCall 3 "mlf.application.inline" [LReg 0, LReg 1]
                ]
                (LRet [LReg 3])
            ]
        staticStdOpt = Specialize.specialize staticStdFn
    mapM_ verifyB3a [multiMidBatch, multiMidOpt, multiOnlyFn, multiOnlyOpt, dynCodeFn, dynCodeOpt, staticStdFn, staticStdOpt]
    assert "PR-B3a P1-2 mlf.closure.multi.inline splits mid-batch into exact [(16,1),(16,1)] and stays Ready" $
      countSymIn "mlf.closure.multi.inline" multiMidOpt == 1
        && bumpSpecs multiMidOpt == [(16, 1), (16, 1)]
        && countSymIn "mlf.force" multiMidOpt == 0
        && countSymIn "mlf.force.deferred" multiMidOpt == 0
    assert "PR-B3a P1-2 standalone mlf.closure.multi.inline emits 0 LTryBump and retains 1 helper call" $
      bumpSpecs multiOnlyOpt == []
        && countSymIn "mlf.closure.multi.inline" multiOnlyOpt == 1
    assert "PR-B3a P1-2 dynamic/null code on thunk/closure/capture/allocate keeps hardened helper calls (0 LTryBump)" $
      countBumps dynCodeOpt == 0
        && countSymIn "mlf.thunk.inline" dynCodeOpt == 1
        && countSymIn "mlf.closure.inline" dynCodeOpt == 1
        && countSymIn "mlf.closure.capture.1" dynCodeOpt == 1
        && countSymIn "mlf.allocate.thunk" dynCodeOpt == 1
        && countSymIn "mlf.allocate.closure" dynCodeOpt == 1
    assert "PR-B3a P1-2 static-code thunk and application still batch into 1 LTryBump (64B, mask 0b101 = 5)" $
      bumpSpecs staticStdOpt == [(64, 5)]

    -- 11c. P1-3 + P1-4 + P2-1 + P2-3: All 25 bump helpers have hardened LULe cursor<=limit guard
    --      bound directly to mlf_nursery_fast cursor/limit and the fast publish edge; closure.multi
    --      short-circuits desc->enter behind valid arity; verify raw + specialized across all 4 ABIs;
    --      and assert actual per-ABI framing on DarwinArm64, LinuxAAPCS64, SysV64, and Win64.
    let bumpHelperNames =
          ["mlf.construct." ++ show i | i <- [1 :: H.Int .. 7]]
            ++ ["mlf.thunk.inline", "mlf.closure.inline", "mlf.application.inline", "mlf.closure.multi.inline"]
            ++ ["mlf.allocate.thunk.fill." ++ show i | i <- [1 :: H.Int .. 7]]
            ++ ["mlf.closure.capture." ++ show i | i <- [1 :: H.Int .. 7]]
        bumpHelpers = [fn | fn <- NativeHelpers.helperDefinitions, H.unpack (NativeHelpers.helperName fn) `elem` bumpHelperNames]
        andFeeds ops src dst
          | src == dst = True
          | otherwise =
              any
                ( \op -> case op of
                    LBin out LI1 LAnd (LReg a) (LReg b)
                      | a == src || b == src -> andFeeds ops out dst
                    _ -> False
                )
                ops
        hasGuardedCursorLeLimit (LowFunction _ _ _ _ blks) =
          let blkMap = M.fromList Std.compareInt [(bid, ops) | LowBlock bid _ ops _ <- blks]
              blockPublishes fastReg targetBid =
                case M.lookup Std.compareInt targetBid blkMap of
                  T.Just targetOps ->
                    any (\op -> case op of LStore LPtr _ (LReg r) 0 -> r == fastReg; _ -> False) targetOps
                  T.Nothing -> False
              checkBlock (LowBlock _ _ ops (LBranch (LReg condReg) (LowEdge trueTarget _) _)) =
                let fastRegs = [r | LCopy r LPtr (LSymbol "mlf_nursery_fast") <- ops]
                 in any
                      ( \fastReg ->
                          let curPtrs = [r | LLoad r LPtr (LReg b) 0 <- ops, b == fastReg]
                              limRegs = [r | LLoad r LI64 (LReg b) 8 <- ops, b == fastReg]
                              curI64s = [r | LUnary r LI64 (LBitcast LPtr) (LReg p) <- ops, p `elem` curPtrs]
                              leRegs = [r | LCmp r LI64 LULe (LReg c) (LReg l) <- ops, c `elem` curI64s, l `elem` limRegs]
                           in blockPublishes fastReg trueTarget && any (\leR -> andFeeds ops leR condReg) leRegs
                      )
                      fastRegs
              checkBlock _ = False
           in any checkBlock blks
    assert "PR-B3a found all 25 hardened bump helpers" (length bumpHelpers == 25)
    forM_ bumpHelpers $ \rawFn -> do
      assert ("PR-B3a hardened cursor<=limit guard bound to publish edge on " ++ H.unpack (NativeHelpers.helperName rawFn)) (hasGuardedCursorLeLimit rawFn)
      checkHelperPaths verifyB3a rawFn
    -- P2-1: mlf.closure.multi.inline must gate desc+8 (enter) load strictly behind valid arity branch.
    case [fn | fn <- bumpHelpers, H.unpack (NativeHelpers.helperName fn) == "mlf.closure.multi.inline"] of
      [LowFunction _ _ _ _ mBlks] -> do
        let enterLoadBlocks = [bid | LowBlock bid _ ops _ <- mBlks, LLoad _ LPtr (LReg 2) 8 <- ops]
            arityBranchTargets =
              [ tBid
              | LowBlock _ _ ops (LBranch (LReg c) (LowEdge tBid _) _) <- mBlks,
                LLoad _ LI64 (LReg 2) 0 <- ops,
                LCmp r LI64 LULe _ (LImm 2) <- ops,
                r == c
              ]
        assert "PR-B3a P2-1 closure.multi.inline loads desc+8 only in block dominated by valid arity branch" $
          length enterLoadBlocks == 1 && enterLoadBlocks == arityBranchTargets
      _ -> fail "missing helper mlf.closure.multi.inline"
    -- P1-4 + P2-3: Check actual framing separately for all 4 ABIs on mlf.construct.{3..7}:
    -- DarwinArm64 & LinuxAAPCS64 defer all 3..7 via Rule A; SysV64 takes normal entry frame on 7
    -- (and valid frame on 3..6); Win64 always uses normal entry frame (deferred frames disabled).
    forM_ [3 :: H.Int .. 7] $ \w -> do
      let cname = "mlf.construct." ++ show w
      case [fn | fn <- bumpHelpers, H.unpack (NativeHelpers.helperName fn) == cname] of
        [cfn] -> do
          am <- checked (Arm64Select.selectFunction cfn)
          aAss@(Arm64Lower.Assigned _ (Arm64Lower.Plan _ aNorm _ aTrans)) <- checked (Arm64Lower.assignMachineFor Arm64Frame.DarwinArm64ABI am)
          _ <- checked (Arm64Lower.emitAssignedFor Arm64Frame.DarwinArm64ABI am aAss)
          assert ("PR-B3a P1-4 DarwinArm64 Rule A defers " ++ cname) (Arm64Frame.frameSize aNorm == 0 && not (IM.null aTrans))
          lAss@(Arm64Lower.Assigned _ (Arm64Lower.Plan _ lNorm _ lTrans)) <- checked (Arm64Lower.assignMachineFor Arm64Frame.LinuxAAPCS64 am)
          _ <- checked (Arm64Lower.emitAssignedFor Arm64Frame.LinuxAAPCS64 am lAss)
          assert ("PR-B3a P2-3 LinuxAAPCS64 Rule A defers " ++ cname) (Arm64Frame.frameSize lNorm == 0 && not (IM.null lTrans))
          xm <- checked (X64Select.selectFunction cfn)
          xAss@(X64Lower.Assigned _ (X64Lower.Plan _ xNorm _ xTrans)) <- checked (X64Lower.assignMachineWith X64Phys.ABISysV64 X64Verify.OptInPublicPair xm)
          _ <- checked (X64Lower.emitAssigned xm xAss)
          if w == 7
            then assert "PR-B3a P1-4 SysV64 mlf.construct.7 uses normal entry frame (8 params > 7 volatile GPs)" (X64Frame.frameSize xNorm > 0 && IM.null xTrans)
            else assert ("PR-B3a P1-4 SysV64 valid frame on " ++ cname) ((X64Frame.frameSize xNorm > 0 && IM.null xTrans) || (X64Frame.frameSize xNorm == 0 && not (IM.null xTrans)))
          wAss@(X64Lower.Assigned _ (X64Lower.Plan _ wNorm _ wTrans)) <- checked (X64Lower.assignMachineWith X64Phys.ABIWin64 X64Verify.OptInPublicPair xm)
          _ <- checked (X64Lower.emitAssigned xm wAss)
          assert ("PR-B3a P2-3 Win64 uses normal entry frame on " ++ cname) (X64Frame.frameSize wNorm > 0 && IM.null wTrans)
        _ -> fail ("missing helper " ++ cname)

    -- 11d. P1-5: bumpFallbackCallees includes mlf.construct.{3..7} for pureBumpNo Rule B shrink-wrapping.
    let cyclicBumpC4 =
          LowFunction
            "b3a.cyclicC4"
            False
            [(0, LI64), (1, LGc)]
            [LGc]
            [ LowBlock 0 [] [] (LJump (LowEdge 1 [LReg 0, LReg 1])),
              LowBlock 1 [(2, LI64), (3, LGc)] [LCmp 4 LI64 LSLe (LReg 2) (LImm 0)] (LBranch (LReg 4) (LowEdge 6 []) (LowEdge 2 [])),
              LowBlock 2 [] [] (LTryBump 48 1 3 4),
              LowBlock
                3
                [(5, LPtr)]
                [ LStore LI64 (LImm 1036) (LReg 5) 0,
                  LStore LGc (LReg 3) (LReg 5) 8,
                  LStore LGc (LReg 3) (LReg 5) 16,
                  LStore LGc (LReg 3) (LReg 5) 24,
                  LStore LGc (LReg 3) (LReg 5) 32,
                  LStore LI64 (LImm 0) (LReg 5) 40,
                  LBin 11 LPtr LAdd (LReg 5) (LImm 8),
                  LUnary 6 LGc (LBitcast LPtr) (LReg 11)
                ]
                (LJump (LowEdge 5 [LReg 6])),
              LowBlock 4 [] [NativeHelpers.helperCall 7 "mlf.construct.4" [LImm 0, LReg 3, LReg 3, LReg 3, LReg 3]] (LJump (LowEdge 5 [LReg 7])),
              LowBlock 5 [(8, LGc)] [LBin 9 LI64 LSub (LReg 2) (LImm 1)] (LJump (LowEdge 1 [LReg 9, LReg 8])),
              LowBlock 6 [] [] (LRet [LReg 3])
            ]
    verifyB3a cyclicBumpC4
    am4 <- checked (Arm64Select.selectFunction cyclicBumpC4)
    Arm64Lower.Assigned _ (Arm64Lower.Plan _ _ _ aT4) <- checked (Arm64Lower.assignMachineFor Arm64Frame.DarwinArm64ABI am4)
    xm4 <- checked (X64Select.selectFunction cyclicBumpC4)
    X64Lower.Assigned _ (X64Lower.Plan _ _ _ xT4) <- checked (X64Lower.assignMachineWith X64Phys.ABISysV64 X64Verify.OptInPublicPair xm4)
    assert "PR-B3a P1-5 mlf.construct.4 inside pureBumpNo qualifies for cyclic Rule B shrink-wrapping on Arm64 & SysV64" $
      not (IM.null aT4) && not (IM.null xT4)

    -- Test 12 (Wave B PR-B3b-1): Fused strictRows -> prepareCheckedWithFacts -> NCG dual-backend
    -- (1) unary `!` constructor erased by StrictWrappers.optimizeOwned has its wrapper dropped cleanly
    --     by verifyStrictWrappersSpine and emits a valid NCG object;
    -- (2) boxed multi-field strict constructor SPair !Int Int preserves declaredStrictBits into
    --     NativeBody and unlocks declared-! demand in NCG Lower/W.plan across all 4 ABIs.
    let tyInt12 = T.XCon "Int" []
        tySPair12 = T.XCon "SPair12" []
        tySBox12 = T.XCon "SBox12" []
        sPairDecl12 = T.DataDecl "SPair12" [] [T.ConstructorDecl "SPair12" [T.Applied "Int" [], T.Applied "Int" []]]
        sBoxDecl12 = T.DataDecl "SBox12" [] [T.ConstructorDecl "SBox12" [T.Applied "Int" []]]
        add12 l r = T.XApp (T.XApp (T.XPrimitive T.PAddInt []) l) r
        mul12 l r = T.XApp (T.XApp (T.XPrimitive T.PMulInt []) l) r
        seq12 t1 t2 e1 e2 = T.XApp (T.XApp (T.XPrimitive T.PSeq [t1, t2]) e1) e2
        wBox = T.XName 92000 "Mod:$strict$SBox12"
        bp0 = T.XName 92001 "p0"
        bu = T.XName 92002 "u"
        boxTerm =
          T.XWithData
            [sBoxDecl12]
            ( T.XLet
                wBox
                (T.XAbs bp0 tyInt12 (seq12 tyInt12 tySBox12 (T.XVarTerm bp0) (T.XApp (T.XConstructor "SBox12" []) (T.XVarTerm bp0))))
                ( T.XCase
                    (T.XApp (T.XVarTerm wBox) (T.XIntTerm 7))
                    tyInt12
                    [T.XAlternative (T.XConstructorPattern "SBox12" [T.Just bu]) (T.XVarTerm bu)]
                )
            )
    boxChecked12 <- checked (Checked.check boxTerm)
    boxPrep12 <- checked (LLVM.prepareCheckedWithFacts [("SBox12", [True], "Mod:$strict$SBox12")] [] False boxChecked12)
    let N.PreparedNativeUnit (N.NativeBody _ _ _ _ boxFacts12 _) _ = LLVM.preparedNativeUnit boxPrep12
    assert "PR-B3b-1 P1-2: unary ! SBox12 erased by StrictWrappers has 0 surviving strictWrappers" (IM.null (WW.cgfStrictWrappers boxFacts12))
    boxObj12 <- checked =<< NCG.emitObject (LLVM.preparedNativeUnit boxPrep12)
    assert "PR-B3b-1 P1-2: unary ! SBox12 emits non-empty NCG object" (case boxObj12 of N.NativeObject _ _ _ -> True)

    let wPair = T.XName 92100 "Mod:$strict$SPair12"
        pp0 = T.XName 92101 "p0"
        pp1 = T.XName 92102 "p1"
        fPair = T.XName 92103 "fPair"
        argP = T.XName 92104 "pair"
        argY = T.XName 92105 "y"
        fa = T.XName 92106 "a"
        fb = T.XName 92107 "b"
        pairTerm =
          T.XWithData
            [sPairDecl12]
            ( T.XLet
                wPair
                ( T.XAbs
                    pp0
                    tyInt12
                    ( T.XAbs
                        pp1
                        tyInt12
                        (seq12 tyInt12 tySPair12 (T.XVarTerm pp0) (T.XApp (T.XApp (T.XConstructor "SPair12" []) (T.XVarTerm pp0)) (T.XVarTerm pp1)))
                    )
                )
                ( T.XLet
                    fPair
                    ( T.XAbs
                        argP
                        tySPair12
                        ( T.XAbs
                            argY
                            tyInt12
                            ( T.XCase
                                (T.XVarTerm argP)
                                tyInt12
                                [ T.XAlternative
                                    (T.XConstructorPattern "SPair12" [T.Just fa, T.Just fb])
                                    (add12 (mul12 (T.XVarTerm fa) (T.XIntTerm 5)) (T.XVarTerm argY))
                                ]
                            )
                        )
                    )
                    (T.XApp (T.XApp (T.XVarTerm fPair) (T.XApp (T.XApp (T.XVarTerm wPair) (T.XIntTerm 3)) (T.XIntTerm 4))) (T.XIntTerm 2))
                )
            )
    pairChecked12 <- checked (Checked.check pairTerm)
    pairPrep12 <- checked (LLVM.prepareCheckedWithFacts [("SPair12", [True, False], "Mod:$strict$SPair12")] [] False pairChecked12)
    let pairUnit12@(N.PreparedNativeUnit (N.NativeBody _ _ _ _ pairFacts12 _) _) = LLVM.preparedNativeUnit pairPrep12
    assert
      "PR-B3b-1 P1-3: fused NativeBody preserves declaredStrictBits for SPair12"
      (CF.declaredStrictBits (WW.cgfConstructorFacts pairFacts12) "SPair12" == [True, False])
    pairObj12 <- checked =<< NCG.emitObject pairUnit12
    assert "PR-B3b-1 P1-3: fused SPair12 emits valid NCG object" (case pairObj12 of N.NativeObject _ _ _ -> True)

    -- R2 P1-1a: contradicted strictRow ([False, True] against wPair forcing slot 0) and misbound
    -- wrapper key ("fShell") must purge declaredStrictBits, effective strictBits, wrapperMap, and
    -- cgfStrictWrappers in NCG too, AND a shell-only observation with `panic` in slot 1 must NEVER
    -- eagerly force slot 1 in lowered LowIR.
    pairContra12 <- checked (LLVM.prepareCheckedWithFacts [("SPair12", [False, True], "Mod:$strict$SPair12")] [] False pairChecked12)
    let N.PreparedNativeUnit (N.NativeBody _ _ _ _ contraFacts12 _) _ = LLVM.preparedNativeUnit pairContra12
        contraCtor12 = WW.cgfConstructorFacts contraFacts12
    assert
      "PR-B3b-1 R2 P1-1a: NCG contradicted strictRow purges declared/effective/wrapper/cgfStrictWrappers"
      ( null (CF.declaredStrictBits contraCtor12 "SPair12")
          && not (CF.hasStrictField contraCtor12 "SPair12")
          && IM.null (WW.cgfStrictWrappers contraFacts12)
      )
    let fShell12 = T.XName 92150 "fShell"
        sx12 = T.XName 92151 "sx"
        sy12 = T.XName 92152 "sy"
        sb12 = T.XName 92153 "sb"
        panic12 msg = T.XApp (T.XPrimitive T.PPanic [tyInt12]) (T.XStringTerm msg)
        mkShellOrForce12 wName forceSecond =
          let altPat =
                if forceSecond
                  then T.XConstructorPattern "SPair12" [T.Nothing, T.Just sb12]
                  else T.XConstructorPattern "SPair12" [T.Nothing, T.Nothing]
              altBody =
                if forceSecond
                  then add12 (T.XVarTerm sx12) (T.XVarTerm sb12)
                  else add12 (T.XVarTerm sx12) (T.XIntTerm 7)
           in T.XWithData
                [sPairDecl12]
                ( T.XLet
                    wName
                    ( T.XAbs
                        pp0
                        tyInt12
                        ( T.XAbs
                            pp1
                            tyInt12
                            (seq12 tyInt12 tySPair12 (T.XVarTerm pp0) (T.XApp (T.XApp (T.XConstructor "SPair12" []) (T.XVarTerm pp0)) (T.XVarTerm pp1)))
                        )
                    )
                    ( T.XLet
                        fShell12
                        ( T.XAbs
                            sx12
                            tyInt12
                            ( T.XAbs
                                sy12
                                tyInt12
                                ( T.XCase
                                    (T.XApp (T.XApp (T.XVarTerm wName) (T.XVarTerm sx12)) (T.XVarTerm sy12))
                                    tyInt12
                                    [T.XAlternative altPat altBody]
                                )
                            )
                        )
                        (T.XApp (T.XApp (T.XVarTerm fShell12) (T.XIntTerm 1)) (panic12 "contra-slot1-must-not-force"))
                    )
                )
        wOrd12 = T.XName 92160 "ordinary"
    shellChecked12 <- checked (Checked.check (mkShellOrForce12 wPair False))
    shellHomOrdChecked12 <- checked (Checked.check (mkShellOrForce12 wOrd12 False))
    force1Checked12 <- checked (Checked.check (mkShellOrForce12 wPair True))
    shellContra12 <- checked (LLVM.prepareCheckedWithFacts [("SPair12", [False, True], "Mod:$strict$SPair12")] [] False shellChecked12)
    shellMis12 <- checked (LLVM.prepareCheckedWithFacts [("SPair12", [True, False], "fShell")] [] False shellChecked12)
    shellHomOrd12 <- checked (LLVM.prepareCheckedWithFacts [("SPair12", [True, False], "ordinary")] [] False shellHomOrdChecked12)
    force1Prep12 <- checked (LLVM.prepareCheckedWithFacts [("SPair12", [True, False], "Mod:$strict$SPair12")] [] False force1Checked12)
    let shellUnit12@(N.PreparedNativeUnit (N.NativeBody _ _ _ _ scFacts12 _) _) = LLVM.preparedNativeUnit shellContra12
        shellMisUnit12@(N.PreparedNativeUnit (N.NativeBody _ _ _ _ smFacts12 _) _) = LLVM.preparedNativeUnit shellMis12
        shellHomOrdUnit12@(N.PreparedNativeUnit (N.NativeBody _ _ _ _ shFacts12 _) _) = LLVM.preparedNativeUnit shellHomOrd12
        force1Unit12 = LLVM.preparedNativeUnit force1Prep12
        allFourPurged facts wKey =
          let cf = WW.cgfConstructorFacts facts
           in null (CF.declaredStrictBits cf "SPair12")
                && not (CF.hasStrictField cf "SPair12")
                && (case CF.lookupWrapper cf wKey of T.Nothing -> True; _ -> False)
                && IM.null (WW.cgfStrictWrappers facts)
    assert
      "PR-B3b-1 R3 P1-1: shell-only panic program purges contradicted, misbound, and homomorphic ordinary rows across all 4 tables"
      ( allFourPurged scFacts12 "Mod:$strict$SPair12"
          && allFourPurged smFacts12 "fShell"
          && allFourPurged shFacts12 "ordinary"
      )
    let drainAndValidate streamUnit = do
          Lower.NativeStream decls firstStep <- checked (Lower.streamNative streamUnit)
          let go acc step = case step of
                T.Left err -> fail ("PR-B3b-1 R3 streamNative failed: " ++ H.unpack err)
                T.Right (Lower.Complete _ _ _) -> pure (reverse acc)
                T.Right (Lower.Emit fn rest) -> do
                  checked (NCG.validate decls fn)
                  go (fn : acc) rest
          go [] firstStep
        -- PPanic compiles to `mlf_prim1(55, ...)` (Bootstrap.Native.Primitive:76-88), not `mlf_panic`.
        hasPanic55InEntryOrWorkers fns =
          let isCallback name = take 13 name == "mlf.callback." || take 10 name == "mlf.thunk."
              opIsPanic55 op = case op of
                LCall _ (LSymbol sym) ((LI64, LImm 55) : _) -> H.unpack sym == "mlf_prim1"
                _ -> False
              termIsPanic55 term = case term of
                LTail (LSymbol sym) ((LI64, LImm 55) : _) -> H.unpack sym == "mlf_prim1"
                _ -> False
           in any
                ( \(LowFunction n _ _ _ blocks) ->
                    not (isCallback (H.unpack n))
                      && any (\(LowBlock _ _ ops term) -> any opIsPanic55 ops || termIsPanic55 term) blocks
                )
                fns
    shellContraFns12 <- drainAndValidate shellUnit12
    shellMisFns12 <- drainAndValidate shellMisUnit12
    shellHomOrdFns12 <- drainAndValidate shellHomOrdUnit12
    force1Fns12 <- drainAndValidate force1Unit12
    assert
      "PR-B3b-1 R3 P1-2: NCG contradicted shell-only observation emits 0 mlf_prim1(55) in entry/workers"
      (not (hasPanic55InEntryOrWorkers shellContraFns12))
    assert
      "PR-B3b-1 R3 P1-2: NCG misbound shell-only observation emits 0 mlf_prim1(55) in entry/workers"
      (not (hasPanic55InEntryOrWorkers shellMisFns12))
    assert
      "PR-B3b-1 R3 P1-2: NCG homomorphic ordinary shell-only observation emits 0 mlf_prim1(55) in entry/workers"
      (not (hasPanic55InEntryOrWorkers shellHomOrdFns12))
    assert
      "PR-B3b-1 R3 P1-2 positive control: NCG explicit slot-1 read DOES emit mlf_prim1(55) in entry/workers"
      (hasPanic55InEntryOrWorkers force1Fns12)

    -- R2 P2-2: P1-4 INDIRECT semantic-WHNF vs canonical distinction & projection force order.
    -- 1. Build Outer12 (lazy field) holding a seq-forced thunk `aliasThunk = wInner12 (addInt x 9) x`
    --    (which updates to INDIRECT at runtime) alongside a proven `Mod:$strict$Inner12` ([True, False])
    --    wrapper on the outer spine: verify Inner12 keeps declaredStrictBits=[True, False] while
    --    Outer12[0] is NOT marked canonical in W.planPrivate.
    -- 2. Verify via Lower.streamNative on an imported Outer12 holding Inner12 !Int Int that the
    --    emitted LowIR strictly orders:
    --      LLoad ox (Outer12[0]) -> LCall oxF = mlf.force(ox) -> LLoad iv (Inner12[0] via oxF)
    --    and NEVER emits mlf.force on `iv` (since Inner12[0] is declared strict!).
    let tyOuter12 = T.XCon "Outer12" []
        tyInner12 = T.XCon "Inner12" []
        innerDecl12 = T.DataDecl "Inner12" [] [T.ConstructorDecl "Inner12" [T.Applied "Int" [], T.Applied "Int" []]]
        outerDecl12 = T.DataDecl "Outer12" [] [T.ConstructorDecl "Outer12" [T.Applied "Inner12" []]]
        wInner12 = T.XName 92199 "Mod:$strict$Inner12"
        ip0 = T.XName 92198 "ip0"
        ip1 = T.XName 92197 "ip1"
        fInd = T.XName 92200 "fInd"
        argO = T.XName 92201 "o"
        ox = T.XName 92202 "ox"
        iv = T.XName 92203 "iv"
        mkInd = T.XName 92204 "mkInd"
        argX = T.XName 92205 "x"
        aliasThunk = T.XName 92206 "aliasThunk"
        indTerm =
          T.XWithData
            [innerDecl12, outerDecl12]
            ( T.XLet
                wInner12
                ( T.XAbs
                    ip0
                    tyInt12
                    ( T.XAbs
                        ip1
                        tyInt12
                        (seq12 tyInt12 tyInner12 (T.XVarTerm ip0) (T.XApp (T.XApp (T.XConstructor "Inner12" []) (T.XVarTerm ip0)) (T.XVarTerm ip1)))
                    )
                )
                ( T.XLet
                    fInd
                    ( T.XAbs
                        argO
                        tyOuter12
                        ( T.XCase
                            (T.XVarTerm argO)
                            tyInt12
                            [ T.XAlternative
                                (T.XConstructorPattern "Outer12" [T.Just ox])
                                ( T.XCase
                                    (T.XVarTerm ox)
                                    tyInt12
                                    [T.XAlternative (T.XConstructorPattern "Inner12" [T.Just iv, T.Nothing]) (add12 (T.XVarTerm iv) (T.XIntTerm 1))]
                                )
                            ]
                        )
                    )
                    ( T.XLet
                        mkInd
                        ( T.XAbs
                            argX
                            tyInt12
                            ( T.XLet
                                aliasThunk
                                (T.XApp (T.XApp (T.XVarTerm wInner12) (add12 (T.XVarTerm argX) (T.XIntTerm 9))) (T.XVarTerm argX))
                                (seq12 tyInner12 tyInt12 (T.XVarTerm aliasThunk) (T.XApp (T.XVarTerm fInd) (T.XApp (T.XConstructor "Outer12" []) (T.XVarTerm aliasThunk))))
                            )
                        )
                        (add12 (T.XApp (T.XVarTerm mkInd) (T.XIntTerm 10)) (T.XApp (T.XVarTerm mkInd) (T.XIntTerm 20)))
                    )
                )
            )
    indChecked12 <- checked (Checked.check indTerm)
    indPrep12 <- checked (LLVM.prepareCheckedWithFacts [("Inner12", [True, False], "Mod:$strict$Inner12")] [] False indChecked12)
    let indUnit12@(N.PreparedNativeUnit (N.NativeBody indCore12 indTags12 _ indFams12 indFacts12 _) _) = LLVM.preparedNativeUnit indPrep12
        W.PrivatePlan _ indPlanCan =
          W.planPrivate (N.FusedEntry False) indTags12 indFams12 IM.empty indFacts12 IS.empty IS.empty IM.empty IM.empty (A.analyzeWithDirectFacts (WW.cgfConstructorFacts indFacts12) IS.empty IS.empty indFams12 IM.empty indCore12) indCore12
    assert
      "PR-B3b-1 R2 P2-2: proven Inner12 keeps declaredStrictBits=[True,False] while Outer12[0] (INDIRECT alias) is NOT canonical"
      ( CF.declaredStrictBits (WW.cgfConstructorFacts indFacts12) "Inner12" == [True, False]
          && case M.lookup H.v_compareString "Outer12" indPlanCan of
            T.Just (True : _) -> False
            _ -> True
      )
    let indProjTags = M.fromList H.v_compareString [("Inner12", (70, 2)), ("Outer12", (71, 1))]
        indProjFams = [["Inner12"], ["Outer12"]]
        indProjFacts = WW.CodegenFacts (CF.fromFrontendMetadata indProjTags [("Inner12", [True, False], "Mod:$strict$Inner12")] []) IM.empty IM.empty
        indArgO = T.XName 92211 "o"
        indOx = T.XName 92212 "ox"
        indIv = T.XName 92213 "iv"
        indProjCore =
          IR.CCase
            (IR.CVar indArgO)
            T.Nothing
            IR.RepPtr
            [ IR.CoreAlt
                (T.XConstructorPattern "Outer12" [T.Just indOx])
                ( IR.CCase
                    (IR.CVar indOx)
                    T.Nothing
                    IR.RepPtr
                    [ IR.CoreAlt
                        (T.XConstructorPattern "Inner12" [T.Just indIv, T.Nothing])
                        (IR.mkApp (IR.CPrim T.PAddInt) [IR.CVar indIv, IR.CInt 1])
                    ]
                )
            ]
        indProjBindings = N.NativeBindings (IM.singleton 92211 0) IM.empty IM.empty IM.empty
        indProjEntry = N.LibraryEntry "indproj" 1 1 [0] [(0, [])] []
        indProjUnit = N.PreparedNativeUnit (N.prepareBody indProjCore indProjTags indProjFams indProjFacts indProjBindings) indProjEntry
    indFns12 <- drainAndValidate indProjUnit
    let indBodyOps =
          concat
            [ ops
            | LowFunction n _ _ _ blocks <- indFns12,
              H.unpack n == "mlf.unit.body",
              LowBlock _ _ ops _ <- blocks
            ]
        indexedIndOps = zip [0 :: Int ..] indBodyOps
        -- Strict instruction-order proof:
        --   i: LLoad ox LGc (LReg _) 0      (project Outer12[0])
        --   j > i: oxF = mlf.force(ox)      (MUST force projected lazy slot to follow INDIRECT!)
        --   k > j: LLoad iv LGc (LReg oxF) 0 (project Inner12[0] strictly AFTER force)
        --   and `iv` is NEVER passed to `mlf.force` (declaredStrictBits[0] == True).
        orderedIndChain =
          [ (oxReg, oxForced, ivReg)
          | (i, LLoad oxReg LGc (LReg _) 0) <- indexedIndOps,
            (j, LCall [(oxForced, LGc)] (LSymbol s) [(LGc, LReg r)]) <- indexedIndOps,
            j > i,
            H.unpack s == "mlf.force",
            r == oxReg,
            (k, LLoad ivReg LGc (LReg baseReg) 0) <- indexedIndOps,
            k > j,
            baseReg == oxForced
          ]
        forcedRegs =
          IS.fromList
            [ r
            | LCall _ (LSymbol s) [(LGc, LReg r)] <- indBodyOps,
              H.unpack s == "mlf.force"
            ]
    assert
      "PR-B3b-1 R2 P2-2: Outer12[0] projection strictly orders LLoad(ox) -> mlf.force(ox) -> LLoad(Inner12[0]) without forcing declared-! iv"
      (any (\(_, _, ivReg) -> not (IS.member ivReg forcedRegs)) orderedIndChain)
    indObj12 <- checked =<< NCG.emitObject indUnit12
    assert
      "PR-B3b-1 P1-4: Outer12 lazy wrapper over declared-! Inner12 lowers safely to valid NCG object"
      (case indObj12 of N.NativeObject _ _ _ -> True)
    pure ()

-- Under isolated boxed/3 emission, internal export-leaf lifting still runs so
-- anonymous multi-argument exported lambdas become named local workers (with
-- shared-root hoisting), while direct-worker ABI export slots remain empty on
-- both the NCG and LLVM backends.
checkIsolatedLeafLift :: IO ()
checkIsolatedLeafLift = do
  let int = T.XCon "Int" []
      fn1 = T.XArrow int int
      fn5 = T.XArrow int (T.XArrow int (T.XArrow int (T.XArrow int (T.XArrow int int))))
      add left right = T.XApp (T.XApp (T.XPrimitive T.PAddInt []) left) right
      sha ch = H.literal (replicate 64 ch)
      prefix ch = "mlf_crate_" ++ replicate 64 ch
      g = T.XName 1 "g"
      bias = T.XName 2 "bias"
      a = T.XName 3 "a"
      b = T.XName 4 "b"
      c = T.XName 5 "c"
      d = T.XName 6 "d"
      e = T.XName 7 "e"
      f = T.XName 8 "combine5"
      fac = T.XName 9 "factory"
      sum5 base =
        T.XAbs
          a
          int
          ( T.XAbs
              b
              int
              ( T.XAbs
                  c
                  int
                  ( T.XAbs
                      d
                      int
                      ( T.XAbs
                          e
                          int
                          (add (add (add (add (add base (T.XVarTerm a)) (T.XVarTerm b)) (T.XVarTerm c)) (T.XVarTerm d)) (T.XVarTerm e))
                      )
                  )
              )
          )
      verifyCase label importCount hasOuter importKeys closed expectedPrefix expectSharedRoot expectCompatDirect = do
        -- Control: logicalExportCount = 0 reproduces the unlifted bug (0 local workers).
        unliftedPlan <-
          checked
            (Lib.prepareClosedCrateLibraryWithDirectAndFactsExporting [] [] importKeys [] importCount 0 hasOuter False IM.empty closed)
        W.WorkerPlan _ unliftedWorkers _ _ _ unliftedMeta unliftedWrappers <- checked (W.plan unliftedPlan)
        unliftedLlvm <-
          checked
            (Lib.emitClosedCrateLibraryWithDirectAndFactsExporting [] [] importKeys [] importCount 0 hasOuter False IM.empty closed)
        let (unliftedText, unliftedLlvmExports, _) = contract unliftedLlvm
        assert
          (label ++ ": logicalExportCount=0 leaves anonymous multi-arg export unlifted")
          ( M.null unliftedWorkers
              && null unliftedMeta
              && null unliftedWrappers
              && null unliftedLlvmExports
              && not ("@mlf.worker." `isInfixOf` unliftedText)
          )

        -- Isolated fix: lift logical export leaves (count=1), suppress direct worker ABI (False).
        isoPlan <-
          checked
            (Lib.prepareClosedCrateLibraryWithDirectAndFactsExporting [] [] importKeys [] importCount 1 hasOuter False IM.empty closed)
        case isoPlan of
          N.PreparedNativeUnit _ (N.LibraryEntry sym _ _ _ _ slots) ->
            assert
              (label ++ ": isolated plan keeps crate prefix and empty direct-export slots")
              (H.unpack sym == expectedPrefix && null slots)
          _ -> fail (label ++ ": expected LibraryEntry")
        W.WorkerPlan _ isoWorkers _ _ isoRoots isoMeta isoWrappers <- checked (W.plan isoPlan)
        let workerList = map snd (M.toList isoWorkers)
        assert
          (label ++ ": NCG lifts anonymous 5-arg export leaf into local worker with shared-root hoisting and zero direct exports")
          ( null isoMeta
              && null isoWrappers
              && (not expectSharedRoot || IM.size isoRoots == 1)
              && any (\wf -> length (A.parameters wf) == 5 && null (A.captures wf)) workerList
          )
        isoObj <- checked =<< NCG.emitObject isoPlan
        case isoObj of
          N.NativeObject _ exportedDirect usedDirect ->
            assert
              (label ++ ": NCG object reports zero direct exports and references")
              (null exportedDirect && null usedDirect)
        isoLlvm <-
          checked
            (Lib.emitClosedCrateLibraryWithDirectAndFactsExporting [] [] importKeys [] importCount 1 hasOuter False IM.empty closed)
        isoLlvmReplay <- checked (Lib.emitPreparedLibrary isoPlan)
        let (isoText, isoLlvmExports, isoLlvmRefs) = contract isoLlvm
            privateWorkerLines =
              filter (\ln -> "define private " `isInfixOf` ln && "@mlf.worker." `isInfixOf` ln) (lines isoText)
        assert
          (label ++ ": LLVM lifts local worker as define private @mlf.worker.* without direct ABI symbol and agrees with prepared unit")
          ( null isoLlvmExports
              && null isoLlvmRefs
              && contract isoLlvmReplay == (isoText, isoLlvmExports, isoLlvmRefs)
              && not (null privateWorkerLines)
              && not ((expectedPrefix ++ "_w_") `isInfixOf` isoText)
          )

        -- Backward-compatible public API retains original direct-worker candidate slots and publication.
        compatPlan <-
          checked
            (Lib.prepareClosedCrateLibraryWithDirectAndFacts [] [] importKeys [] importCount 1 hasOuter IM.empty closed)
        case compatPlan of
          N.PreparedNativeUnit _ (N.LibraryEntry _ _ _ _ _ compatSlots) ->
            assert (label ++ ": legacy API retains direct-export candidate slot") (length compatSlots == 1)
          _ -> fail (label ++ ": expected LibraryEntry from legacy API")
        W.WorkerPlan _ _ _ _ _ compatMeta compatWrappers <- checked (W.plan compatPlan)
        (_, compatLlvmExports, _) <-
          checked
            (Lib.emitClosedCrateLibraryWithDirectAndFacts [] [] importKeys [] importCount 1 hasOuter IM.empty closed)
        let expectedDirectCount = if expectCompatDirect then 1 else 0
        assert
          (label ++ ": legacy API signature preserves direct-worker publication")
          ( length compatMeta == expectedDirectCount
              && length compatWrappers == expectedDirectCount
              && length compatLlvmExports == expectedDirectCount
          )

  -- Case 1: zero-import library (hasOuterFactory = True).
  zeroLayout <- checked (Lib.prepareLayout (sha 'e') [("E.combine5", "combine5", fn5)] [])
  zeroInner <- checked (Lib.exportProduct zeroLayout (M.singleton "E.combine5" (f, fn5)))
  let zeroBody = T.XLet f (sum5 (T.XIntTerm 10)) zeroInner
      zeroFacTy = Lib.exportProductType zeroLayout
  zeroOuterLayout <- checked (Lib.prepareLayout (sha 'e') [("E.factory", "factory", zeroFacTy)] [])
  zeroOuter <- checked (Lib.exportProduct zeroOuterLayout (M.singleton "E.factory" (fac, zeroFacTy)))
  zeroChecked <- checked (Checked.check (T.XLet fac zeroBody zeroOuter))
  zeroClosed <- checked (Lib.closeCrateTypes zeroOuterLayout zeroChecked)
  verifyCase "zero-import isolated leaf lift" 0 True IM.empty zeroClosed (prefix 'e') False True

  -- Case 1b: zero-import wide 64-leaf named factory WITH pre-binding bias
  -- (verifying P0-1: both pre-binding and all 64 lifted leaves hoist onto the
  -- top-level CLet spine ahead of fac so fac's RHS is a pure static product
  -- and Core.peel + Workers.sharedRoots handle all layers in O(1) stack).
  let fn2 = T.XArrow int (T.XArrow int int)
      fn3 = T.XArrow int (T.XArrow int (T.XArrow int int))
      leafCount = 64 :: Int
      zeroLoop = T.XName 40 "loop"
      zeroLoopArg = T.XName 41 "n"
      zeroBias = T.XName 42 "zero_bias"
      zeroFac = T.XName 43 "zero_factory"
      zeroLoopRhs =
        T.XAbs
          zeroLoopArg
          int
          ( T.XApp
              ( T.XApp
                  (T.XApp (T.XPrimitive T.PIfThenElse [int]) (T.XApp (T.XApp (T.XPrimitive T.PEqInt []) (T.XVarTerm zeroLoopArg)) (T.XIntTerm 0)))
                  (T.XIntTerm 10)
              )
              (add (T.XIntTerm 1) (T.XApp (T.XVarTerm zeroLoop) (T.XApp (T.XApp (T.XPrimitive T.PSubInt []) (T.XVarTerm zeroLoopArg)) (T.XIntTerm 1))))
          )
      mkZeroLeafSpec i =
        (H.literal ("Z.f" ++ show i), H.literal ("zf" ++ show i), fn2)
      mkZeroLeafBind i =
        let baseId = fromIntegral (600 + i * 4)
            fnName = T.XName baseId (H.literal ("zf" ++ show i))
            x = T.XName (baseId + 1) "x"
            y = T.XName (baseId + 2) "y"
            rhs = T.XAbs x int (T.XAbs y int (add (add (T.XVarTerm x) (T.XVarTerm y)) (add (T.XIntTerm (fromIntegral i)) (T.XVarTerm zeroBias))))
         in (H.literal ("Z.f" ++ show i), fnName, rhs)
      zeroLeafSpecs = map mkZeroLeafSpec [0 .. leafCount - 1]
      zeroLeafBinds = map mkZeroLeafBind [0 .. leafCount - 1]
  zeroWideLayout <- checked (Lib.prepareLayout (sha 'd') zeroLeafSpecs [])
  let zeroWideMap =
        foldl
          (\acc (k, n, _) -> M.insert H.v_compareString k (n, fn2) acc)
          M.empty
          zeroLeafBinds
  zeroWideInner <- checked (Lib.exportProduct zeroWideLayout zeroWideMap)
  let zeroWideWithLeaves = foldr (\(_, n, rhs) rest -> T.XLet n rhs rest) zeroWideInner zeroLeafBinds
      zeroWideFacBody =
        T.XLetRec
          [(zeroLoop, fn1, zeroLoopRhs)]
          (T.XLet zeroBias (T.XApp (T.XVarTerm zeroLoop) (T.XIntTerm 5)) zeroWideWithLeaves)
      zeroWideFacTy = Lib.exportProductType zeroWideLayout
  zeroWideOuterLayout <- checked (Lib.prepareLayout (sha 'd') [("Z.factory", "factory", zeroWideFacTy)] [])
  zeroWideOuter <- checked (Lib.exportProduct zeroWideOuterLayout (M.singleton "Z.factory" (zeroFac, zeroWideFacTy)))
  zeroWideChecked <- checked (Checked.check (T.XLet zeroFac zeroWideFacBody zeroWideOuter))
  zeroWideClosed <- checked (Lib.closeCrateTypes zeroWideOuterLayout zeroWideChecked)
  zeroWideIsoPlan <-
    checked
      (Lib.prepareClosedCrateLibraryWithDirectAndFactsExporting [] [] IM.empty [] 0 (fromIntegral leafCount) True False IM.empty zeroWideClosed)
  let topSpineHasNoNestedLetRhs expr =
        let go liftedCnt e = case e of
              IR.CLet _ _ rhs rest ->
                let isNestedLet = case rhs of
                      IR.CLet {} -> True
                      IR.CLetRec {} -> True
                      _ -> False
                    liftedCnt' = case rhs of
                      IR.CLam {} -> liftedCnt + 1
                      _ -> liftedCnt
                 in not isNestedLet && go liftedCnt' rest
              IR.CLetRec _ rest -> go liftedCnt rest
              _ -> liftedCnt >= leafCount
         in go (0 :: Int) expr
  case zeroWideIsoPlan of
    N.PreparedNativeUnit (N.NativeBody liftedTerm _ _ _ _ _) (N.LibraryEntry sym _ _ _ _ slots) ->
      assert
        "zero-import 64-leaf named factory hoists pre-bindings and lifted leaves to top-level spine with zero nested CLet inside fac RHS"
        (H.unpack sym == prefix 'd' && null slots && topSpineHasNoNestedLetRhs liftedTerm)
    _ -> fail "zero-import 64-leaf named factory: expected LibraryEntry"
  W.WorkerPlan _ zeroWideWorkers _ _ zeroWideRoots zeroWideMeta zeroWideWrappers <- checked (W.plan zeroWideIsoPlan)
  let zeroWideTwoArg = filter (\wf -> length (A.parameters wf) == 2 && null (A.captures wf)) (map snd (M.toList zeroWideWorkers))
  assert
    "zero-import 64-leaf named factory lifts all 64 2-arg capture-free workers with shared-root bias and zero direct exports"
    ( length zeroWideTwoArg == leafCount
        && IM.size zeroWideRoots == 1
        && null zeroWideMeta
        && null zeroWideWrappers
    )
  zeroWideObj <- checked =<< NCG.emitObject zeroWideIsoPlan
  case zeroWideObj of
    N.NativeObject _ exportedDirect usedDirect ->
      assert
        "zero-import 64-leaf NCG object reports zero direct exports and references"
        (null exportedDirect && null usedDirect)
  zeroWideLlvm <-
    checked
      (Lib.emitClosedCrateLibraryWithDirectAndFactsExporting [] [] IM.empty [] 0 (fromIntegral leafCount) True False IM.empty zeroWideClosed)
  zeroWideLlvmReplay <- checked (Lib.emitPreparedLibrary zeroWideIsoPlan)
  let (zeroWideText, zeroWideExports, zeroWideRefs) = contract zeroWideLlvm
      zeroWidePrivLines =
        filter (\ln -> "define private " `isInfixOf` ln && "@mlf.worker." `isInfixOf` ln) (lines zeroWideText)
  assert
    "zero-import 64-leaf LLVM emits private local workers without direct ABI symbols and matches prepared unit"
    ( null zeroWideExports
        && null zeroWideRefs
        && contract zeroWideLlvmReplay == (zeroWideText, zeroWideExports, zeroWideRefs)
        && length zeroWidePrivLines >= leafCount
        && not ((prefix 'd' ++ "_w_") `isInfixOf` zeroWideText)
    )

  -- Case 2: imported-factory library (hasOuterFactory = False, importCount = 1) with outer-spine capture.
  impLayout <- checked (Lib.prepareLayout (sha 'f') [("F.combine5", "combine5", fn5)] [])
  impInner <- checked (Lib.exportProduct impLayout (M.singleton "F.combine5" (f, fn5)))
  let impFacTy = T.XArrow fn1 (Lib.exportProductType impLayout)
      impFacBody = T.XAbs g fn1 (T.XLet bias (T.XApp (T.XVarTerm g) (T.XIntTerm 100)) (T.XLet f (sum5 (T.XVarTerm bias)) impInner))
  impOuterLayout <- checked (Lib.prepareLayout (sha 'f') [("F.factory", "factory", impFacTy)] [])
  impOuter <- checked (Lib.exportProduct impOuterLayout (M.singleton "F.factory" (fac, impFacTy)))
  impChecked <- checked (Checked.check (T.XLet fac impFacBody impOuter))
  impClosed <- checked (Lib.closeCrateTypes impOuterLayout impChecked)
  verifyCase "imported-factory isolated leaf lift" 1 False (IM.singleton 0 "A.g") impClosed (prefix 'f') True False

  -- Case 3: wide multi-leaf imported-factory isolated library (64 single-use
  -- anonymous exported lambdas sharing an outer-spine capture).
  let g3 = T.XName 1 "g3"
      wideBias = T.XName 2 "bias"
      wideFac = T.XName 3 "factory"
      mkLeafSpec i =
        let key = H.literal ("W.f" ++ show i)
            hint = H.literal ("f" ++ show i)
         in (key, hint, fn2)
      mkLeafBind i =
        let baseId = fromIntegral (100 + i * 4)
            fnName = T.XName baseId (H.literal ("f" ++ show i))
            x = T.XName (baseId + 1) "x"
            y = T.XName (baseId + 2) "y"
            callG3 = T.XApp (T.XApp (T.XApp (T.XVarTerm g3) (T.XVarTerm y)) (T.XIntTerm (fromIntegral i))) (T.XVarTerm x)
            rhs = T.XAbs x int (T.XAbs y int (add callG3 (T.XVarTerm wideBias)))
         in (H.literal ("W.f" ++ show i), fnName, rhs)
      leafSpecs = map mkLeafSpec [0 .. leafCount - 1]
      leafBinds = map mkLeafBind [0 .. leafCount - 1]
  wideLayout <- checked (Lib.prepareLayout (sha 'c') leafSpecs [])
  let wideMap =
        foldl
          (\acc (k, n, _) -> M.insert H.v_compareString k (n, fn2) acc)
          M.empty
          leafBinds
  wideInner <- checked (Lib.exportProduct wideLayout wideMap)
  let wideWithLeaves = foldr (\(_, n, rhs) rest -> T.XLet n rhs rest) wideInner leafBinds
      wideBiasRhs = T.XApp (T.XApp (T.XApp (T.XVarTerm g3) (T.XIntTerm 1)) (T.XIntTerm 2)) (T.XIntTerm 3)
      wideFacTy = T.XArrow fn3 (Lib.exportProductType wideLayout)
      wideFacBody = T.XAbs g3 fn3 (T.XLet wideBias wideBiasRhs wideWithLeaves)
  wideOuterLayout <- checked (Lib.prepareLayout (sha 'c') [("W.factory", "factory", wideFacTy)] [])
  wideOuter <- checked (Lib.exportProduct wideOuterLayout (M.singleton "W.factory" (wideFac, wideFacTy)))
  wideChecked <- checked (Checked.check (T.XLet wideFac wideFacBody wideOuter))
  wideClosed <- checked (Lib.closeCrateTypes wideOuterLayout wideChecked)
  wideUnliftedPlan <-
    checked
      (Lib.prepareClosedCrateLibraryWithDirectAndFactsExporting [] [] (IM.singleton 0 "A.g3") [] 1 0 False False IM.empty wideClosed)
  W.WorkerPlan _ wideUnliftedWorkers _ _ _ wideUnliftedMeta wideUnliftedWrappers <- checked (W.plan wideUnliftedPlan)
  wideUnliftedLlvm <-
    checked
      (Lib.emitClosedCrateLibraryWithDirectAndFactsExporting [] [] (IM.singleton 0 "A.g3") [] 1 0 False False IM.empty wideClosed)
  let (wideUnliftedText, wideUnliftedExports, _) = contract wideUnliftedLlvm
  assert
    "wide 64-leaf isolated control (logicalExportCount=0): leaves all anonymous exports unlifted"
    ( M.null wideUnliftedWorkers
        && null wideUnliftedMeta
        && null wideUnliftedWrappers
        && null wideUnliftedExports
        && not ("@mlf.worker." `isInfixOf` wideUnliftedText)
    )
  wideIsoPlan <-
    checked
      (Lib.prepareClosedCrateLibraryWithDirectAndFactsExporting [] [] (IM.singleton 0 "A.g3") [] 1 (fromIntegral leafCount) False False IM.empty wideClosed)
  case wideIsoPlan of
    N.PreparedNativeUnit _ (N.LibraryEntry sym _ _ _ _ slots) ->
      assert
        "wide 64-leaf isolated plan keeps prefix and empty direct-export slots"
        (H.unpack sym == prefix 'c' && null slots)
    _ -> fail "wide 64-leaf isolated plan: expected LibraryEntry"
  W.WorkerPlan _ wideIsoWorkers _ _ wideIsoRoots wideIsoMeta wideIsoWrappers <- checked (W.plan wideIsoPlan)
  let wideWorkerList = map snd (M.toList wideIsoWorkers)
  assert
    "wide 64-leaf isolated NCG lifts all 64 leaves into 2-arg capture-free local workers with shared-root hoisting"
    ( M.size wideIsoWorkers == fromIntegral leafCount
        && null wideIsoMeta
        && null wideIsoWrappers
        && IM.size wideIsoRoots == 1
        && all (\wf -> length (A.parameters wf) == 2 && null (A.captures wf)) wideWorkerList
    )
  wideIsoObj <- checked =<< NCG.emitObject wideIsoPlan
  case wideIsoObj of
    N.NativeObject _ exportedDirect usedDirect ->
      assert
        "wide 64-leaf isolated NCG object reports zero direct exports and references"
        (null exportedDirect && null usedDirect)
  wideIsoLlvm <-
    checked
      (Lib.emitClosedCrateLibraryWithDirectAndFactsExporting [] [] (IM.singleton 0 "A.g3") [] 1 (fromIntegral leafCount) False False IM.empty wideClosed)
  wideIsoLlvmReplay <- checked (Lib.emitPreparedLibrary wideIsoPlan)
  let (wideIsoText, wideIsoLlvmExports, wideIsoLlvmRefs) = contract wideIsoLlvm
      widePrivateWorkerLines =
        filter (\ln -> "define private " `isInfixOf` ln && "@mlf.worker." `isInfixOf` ln) (lines wideIsoText)
  assert
    "wide 64-leaf isolated LLVM emits 64 define private @mlf.worker.* definitions with zero direct ABI symbols"
    ( null wideIsoLlvmExports
        && null wideIsoLlvmRefs
        && contract wideIsoLlvmReplay == (wideIsoText, wideIsoLlvmExports, wideIsoLlvmRefs)
        && length widePrivateWorkerLines == leafCount
        && not ((prefix 'c' ++ "_w_") `isInfixOf` wideIsoText)
    )

  -- Case 4: deep top-level CLet/CLetRec spine regression proving O(1)-stack
  -- Core.optimizeCore (including innermost CCase(CVar) fusion) and
  -- A.letBodyDemandsWith across 4,096 bindings.
  let spineDepth = 4096 :: Int
      lastName = T.XName (fromIntegral spineDepth) "last_val"
      outerFree = T.XName 90000 "outer_arg"
      wrapSpine tailExpr =
        foldl
          ( \acc i ->
              let fnName = T.XName (fromIntegral i) (H.literal ("leaf_" ++ show i))
                  argName = T.XName (fromIntegral (50000 + i)) "p"
               in IR.CLet fnName IR.RepPtr (IR.CLam argName IR.RepPtr (IR.CVar argName)) acc
          )
          tailExpr
          [spineDepth - 1, spineDepth - 2 .. 1]
      deepCaseTail =
        IR.CLet
          lastName
          IR.RepPtr
          (IR.CCon "True")
          ( IR.CCase
              (IR.CVar lastName)
              T.Nothing
              IR.RepPtr
              [ IR.CoreAlt (T.XConstructorPattern "True" []) (IR.CVar outerFree),
                IR.CoreAlt (T.XConstructorPattern "False" []) (IR.CInt 0)
              ]
          )
      recDefs =
        map
          ( \i ->
              let fnName = T.XName (fromIntegral (20000 + i)) (H.literal ("rec_" ++ show i))
                  argName = T.XName (fromIntegral (30000 + i)) "q"
               in (fnName, IR.RepPtr, IR.CLam argName IR.RepPtr (IR.CVar argName))
          )
          [1 :: Int .. 512]
      deepWithRec = IR.CLetRec recDefs (wrapSpine deepCaseTail)
      optDeep = Core.optimizeCore IS.empty deepWithRec
      countTopLets expr =
        let go n e = case e of
              IR.CLet _ _ _ b -> go (n + 1) b
              IR.CLetRec ds b -> go (n + length ds) b
              _ -> (n, e)
         in go (0 :: Int) expr
      (optCount, optTail) = countTopLets optDeep
  assert
    "deep 4096-CLet + 512-CLetRec spine optimizes in O(1) stack and fuses innermost known CCase(CVar)"
    ( optCount == (spineDepth - 1) + 512
        && case optTail of
          IR.CVar v -> IR.xNameId v == IR.xNameId outerFree
          _ -> False
    )
  let deepDemandTail =
        IR.CLet
          lastName
          IR.RepPtr
          (IR.CApp (IR.CApp (IR.CPrim T.PAddInt) (IR.CVar outerFree)) (IR.CInt 2))
          (IR.CApp (IR.CApp (IR.CPrim T.PAddInt) (IR.CVar lastName)) (IR.CInt 1))
      A.LetDemands deepDemand _ = A.letBodyDemands M.empty (wrapSpine deepDemandTail)
  assert
    "deep 4096-CLet spine computes letBodyDemandsWith in O(1) stack with exact free demand"
    (map IR.xNameId (A.demandNames deepDemand) == [IR.xNameId outerFree])

  -- Case 5: P0-2 W.plan / sharedRoots deep 4,096-CLet spine with shared capture.
  let rootCap = T.XName 95000 "shared_bias"
      deepSharedWorkers =
        foldl
          ( \acc i ->
              let fnName = T.XName (fromIntegral i) (H.literal ("w_" ++ show i))
                  argName = T.XName (fromIntegral (60000 + i)) "x"
               in IR.CLet fnName IR.RepPtr (IR.CLam argName IR.RepPtr (IR.CApp (IR.CApp (IR.CPrim T.PAddInt) (IR.CVar argName)) (IR.CVar rootCap))) acc
          )
          (IR.CCon "()")
          [spineDepth, spineDepth - 1 .. 1]
      deepSharedTerm =
        IR.CLet
          rootCap
          IR.RepPtr
          (IR.CApp (IR.CApp (IR.CPrim T.PAddInt) (IR.CVar outerFree)) (IR.CInt 7))
          deepSharedWorkers
      deepSharedBindings = N.NativeBindings (IM.singleton (IR.xNameId outerFree) 0) IM.empty IM.empty IM.empty
      deepSharedBody = N.prepareBody deepSharedTerm M.empty [] WW.emptyCodegenFacts deepSharedBindings
      deepSharedUnit = N.PreparedNativeUnit deepSharedBody (N.LibraryEntry (H.literal (prefix '9')) 1 1 [0] [(0, [])] [])
  W.WorkerPlan _ deepSharedFs _ _ deepSharedRoots deepSharedMeta deepSharedWrappers <- checked (W.plan deepSharedUnit)
  assert
    "deep 4096-CLet W.plan/sharedRoots strictly collects shared root without lazy IntSet chain"
    ( M.size deepSharedFs == fromIntegral spineDepth
        && IM.size deepSharedRoots == 1
        && null deepSharedMeta
        && null deepSharedWrappers
    )

  -- Case 6: P1 Core.optimizeCore maxBound static/non-static seed laziness controls.
  let maxName = T.XName 9223372036854775807 "n"
      staticMaxTerm = IR.CLet maxName IR.RepPtr (IR.CInt 1) (IR.CVar maxName)
      optStaticMax = Core.optimizeCore IS.empty staticMaxTerm
  assert
    "Core.optimizeCore on all-static maxBound closed term never forces seed0"
    ( case optStaticMax of
        IR.CLet n _ (IR.CInt 1) (IR.CVar v) -> IR.xNameId n == IR.xNameId maxName && IR.xNameId v == IR.xNameId maxName
        _ -> False
    )
  let nonStaticMaxTerm =
        IR.CLet
          maxName
          IR.RepPtr
          (IR.CCon "True")
          ( IR.CCase
              (IR.CVar maxName)
              T.Nothing
              IR.RepPtr
              [ IR.CoreAlt (T.XConstructorPattern "True" []) (IR.CInt 1),
                IR.CoreAlt (T.XConstructorPattern "False" []) (IR.CInt 0)
              ]
          )
  nonStaticMaxRes <- try (evaluate (Core.optimizeCore IS.empty nonStaticMaxTerm)) :: IO (Either SomeException IR.CoreExpr)
  assert
    "Core.optimizeCore on non-static maxBound term preserves identity supply exhaustion guard"
    ( case nonStaticMaxRes of
        Left err -> "identity supply exhausted" `isInfixOf` show err
        Right _ -> False
    )

  -- Case 7: P2 Analysis.letBodyDemands preserves outer-shell and suffix laziness.
  let outerShellLazy =
        case A.letBodyDemands
          M.empty
          (IR.CLet (error "unused outer binder") IR.RepPtr (error "unused outer rhs") (error "unused body")) of
          A.LetDemands _ (T.Just _) -> True
          _ -> False
      suffixOnlyLazy =
        case A.letBodyDemands
          M.empty
          ( IR.CLet
              (error "unused outer binder")
              IR.RepPtr
              (error "unused outer rhs")
              (IR.CApp (IR.CApp (IR.CPrim T.PAddInt) (IR.CVar outerFree)) (IR.CInt 1))
          ) of
          A.LetDemands _ (T.Just (A.LetDemands d2 _)) ->
            map IR.xNameId (A.demandNames d2) == [IR.xNameId outerFree]
          _ -> False
  assert
    "A.letBodyDemands preserves lazy outer shell and suffix without forcing unused outer binder/rhs"
    (outerShellLazy && suffixOnlyLazy)
