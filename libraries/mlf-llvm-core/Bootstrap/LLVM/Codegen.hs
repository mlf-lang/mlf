-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.LLVM.Codegen where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Analysis as A
import Bootstrap.LLVM.Build
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.Demand as D
import qualified Bootstrap.LLVM.FunctionPolicy as Policy
import qualified Bootstrap.LLVM.Kernel as K
import qualified Bootstrap.LLVM.Native as N
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.LLVM.ScalarHint as SH
import qualified Bootstrap.LLVM.StrictFields as F
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Bootstrap.X.Syntax as X
import MLF.Primitive

splitLastApp :: IR.CoreExpr -> Maybe (IR.CoreExpr, IR.CoreExpr)
splitLastApp expression =
  case expression of
    IR.CApp fn arg -> Just (fn, arg)
    _ -> Nothing

generate :: Map String (Int, Int) -> IR.CoreExpr -> Either String (String, [String])
generate = generateWithClosedConstructors True

-- Separately compiled units can receive constructor fields allocated by
-- other units. Local construction sites cannot prove those fields are WHNF.
generateOpen :: Map String (Int, Int) -> IR.CoreExpr -> Either String (String, [String])
generateOpen = generateWithClosedConstructors False

generateWithClosedConstructors :: Bool -> Map String (Int, Int) -> IR.CoreExpr -> Either String (String, [String])
generateWithClosedConstructors closed = generateWithConstructorPolicy closed S.empty

-- Callers may close only constructors that cannot be created independently
-- outside this unit. Bare/partial constructor escapes still invalidate the
-- usual all-site field proof; this set does not itself prove field strictness.
generateWithPrivate :: Set String -> Map String (Int, Int) -> IR.CoreExpr -> Either String (String, [String])
generateWithPrivate names = generateWithConstructorPolicy False names

generateWithConstructorPolicy :: Bool -> Set String -> Map String (Int, Int) -> IR.CoreExpr -> Either String (String, [String])
generateWithConstructorPolicy closed names cs = generateProgram closed names cs M.empty

generateCheckedFamilies ::
  Map String (Int, Int) ->
  [[String]] ->
  IR.CoreExpr ->
  Either String (String, [String])
-- The family proof covers constructor dispatch and exhaustive case demand.
-- Raw erased terms may still shadow an outer binder identity.
generateCheckedFamilies cs groups =
  generateWorkerProgramWithStaticFamilies
    NoStaticBindings
    (familyExhaustiveness groups)
    False
    (\_ -> M.empty)
    True
    S.empty
    cs
    (familyPlans cs groups)

familyExhaustiveness :: [[String]] -> Map String (Int, Int)
familyExhaustiveness groups =
  let addGroup (fid, acc) group =
        let fsize = L.length group
            next =
              if fsize <= 0
                then acc
                else L.foldlStrict (\m ctor -> M.insert compareString ctor (fid, fsize) m) acc group
         in seq next (fid + 1, next)
   in L.snd (L.foldlStrict addGroup (0, M.empty) groups)

familyPlans :: Map String (Int, Int) -> [[String]] -> Map Int (Int, Int, CaseDispatch)
familyPlans cs groups = M.fromList L.compareInt (L.concatMap (familyDispatch cs) groups)

-- All names in each group come from one complete, checked declaration.
-- The runtime encodes a nullary constructor below 2^60 as (tag * 8 + 4).
familyDispatch :: Map String (Int, Int) -> [String] -> [(Int, (Int, Int, CaseDispatch))]
familyDispatch cs names = case L.mapM (\name -> M.lookup compareString name cs) names of
  Just (first : rest) ->
    let members = first : rest
        valid entry =
          L.fst entry
            >= 0
            && L.snd entry
            >= 0
            && (if L.snd entry == 0 then L.fst entry < 1152921504606846976 else L.fst entry < 140737488355328)
        select plan = L.map (\entry -> (L.fst entry, (L.fst first, L.length members, plan))) members
     in if L.not (L.all valid members)
          then []
          else case rest of
            [] -> select SingleCase
            _ -> case L.partition (\entry -> L.snd entry == 0) members of
              ([], _) -> select HeapCases
              (_, []) -> select ImmediateCases
              ([immediate], [boxed]) -> select (BinaryCase (L.fst immediate) (L.fst boxed))
              ([immediate], _) -> select (NullaryAndHeap (L.fst immediate))
              _ -> []
  _ -> []

generateProgram ::
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String])
generateProgram = generateWithWorkerAliases (\_ -> M.empty)

generateWithWorkerAliases ::
  (Output -> Map XName XName) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String])
generateWithWorkerAliases = generateWorkerProgram False

data DirectWorkerExport = DirectWorkerExport Int Int [Int]

directExportSlot :: DirectWorkerExport -> Int
directExportSlot (DirectWorkerExport slot _ _) = slot

directExportArity :: DirectWorkerExport -> Int
directExportArity (DirectWorkerExport _ arity _) = arity

directExportStrictOrder :: DirectWorkerExport -> [Int]
directExportStrictOrder (DirectWorkerExport _ _ order) = order

-- Only prepared checked terms have canonical binders. Raw clients keep their
-- established erased-term lowering and their original worker symbol policy.
generatePreparedProgram ::
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String])
generatePreparedProgram = generatePreparedProgramWithFamilies M.empty

generatePreparedProgramWithFamilies ::
  Map String (Int, Int) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String])
generatePreparedProgramWithFamilies = generatePreparedProgramWithFamiliesFacts WW.emptyCodegenFacts

generatePreparedProgramWithFamiliesFacts ::
  WW.CodegenFacts ->
  Map String (Int, Int) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String])
generatePreparedProgramWithFamiliesFacts facts families closed names cs plans term =
  L.mapEither
    (\(entry, code, _, _) -> (entry, code))
    (generateWorkerProgramWithLintFacts facts False NoStaticBindings families "" [] True recursiveWorkerAliases closed names cs plans term)

generatePreparedProgramWithStatic ::
  StaticBindings ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String])
generatePreparedProgramWithStatic static = generatePreparedProgramWithStaticFamilies static M.empty

generatePreparedProgramWithStaticFamilies ::
  StaticBindings ->
  Map String (Int, Int) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String])
generatePreparedProgramWithStaticFamilies = generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts

generatePreparedProgramWithStaticFamiliesFacts ::
  WW.CodegenFacts ->
  StaticBindings ->
  Map String (Int, Int) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String])
generatePreparedProgramWithStaticFamiliesFacts facts static families closed names cs plans term =
  L.mapEither
    (\(entry, code, _, _) -> (entry, code))
    (generateWorkerProgramWithLintFacts facts False static families "" [] True recursiveWorkerAliases closed names cs plans term)

generatePreparedProgramWithDirect ::
  StaticBindings ->
  String ->
  [(Int, XName)] ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String], [DirectWorkerExport], Set String)
generatePreparedProgramWithDirect static prefix exportSlots =
  generatePreparedProgramWithDirectFamilies static M.empty prefix exportSlots

generatePreparedProgramWithDirectFamilies ::
  StaticBindings ->
  Map String (Int, Int) ->
  String ->
  [(Int, XName)] ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String], [DirectWorkerExport], Set String)
generatePreparedProgramWithDirectFamilies = generatePreparedProgramWithDirectFamiliesFacts WW.emptyCodegenFacts

generatePreparedProgramWithDirectFamiliesFacts ::
  WW.CodegenFacts ->
  StaticBindings ->
  Map String (Int, Int) ->
  String ->
  [(Int, XName)] ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String], [DirectWorkerExport], Set String)
generatePreparedProgramWithDirectFamiliesFacts facts static families prefix exportSlots =
  generateWorkerProgramWithLintFacts facts False static families prefix exportSlots True recursiveWorkerAliases

generateWorkerProgram ::
  Bool ->
  (Output -> Map XName XName) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String])
generateWorkerProgram = generateWorkerProgramWithStatic NoStaticBindings

generateWorkerProgramWithStatic ::
  StaticBindings ->
  Bool ->
  (Output -> Map XName XName) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String])
generateWorkerProgramWithStatic static = generateWorkerProgramWithStaticFamilies static M.empty

generateWorkerProgramWithStaticFamilies ::
  StaticBindings ->
  Map String (Int, Int) ->
  Bool ->
  (Output -> Map XName XName) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String])
generateWorkerProgramWithStaticFamilies static families chains aliases closed names cs plans term =
  L.mapEither
    (\(entry, code, _, _) -> (entry, code))
    (generateWorkerProgramWithDirectFamilies static families "" [] chains aliases closed names cs plans term)

generateWorkerProgramWithDirect ::
  StaticBindings ->
  String ->
  [(Int, XName)] ->
  Bool ->
  (Output -> Map XName XName) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String], [DirectWorkerExport], Set String)
generateWorkerProgramWithDirect static = generateWorkerProgramWithDirectFamilies static M.empty

generateWorkerProgramWithDirectFamilies ::
  StaticBindings ->
  Map String (Int, Int) ->
  String ->
  [(Int, XName)] ->
  Bool ->
  (Output -> Map XName XName) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String], [DirectWorkerExport], Set String)
generateWorkerProgramWithDirectFamilies = generateWorkerProgramWithLint True

generateCoreLinted ::
  StaticBindings ->
  Map String (Int, Int) ->
  String ->
  [(Int, XName)] ->
  Bool ->
  (Output -> Map XName XName) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String], [DirectWorkerExport], Set String)
generateCoreLinted = generateWorkerProgramWithLint True

generateCoreLintedFacts ::
  WW.CodegenFacts ->
  StaticBindings ->
  Map String (Int, Int) ->
  String ->
  [(Int, XName)] ->
  Bool ->
  (Output -> Map XName XName) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String], [DirectWorkerExport], Set String)
generateCoreLintedFacts facts = generateWorkerProgramWithLintFacts facts True

generateWorkerProgramWithLint ::
  Bool ->
  StaticBindings ->
  Map String (Int, Int) ->
  String ->
  [(Int, XName)] ->
  Bool ->
  (Output -> Map XName XName) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String], [DirectWorkerExport], Set String)
generateWorkerProgramWithLint = generateWorkerProgramWithLintFacts WW.emptyCodegenFacts

mergeStrictFlags :: [Bool] -> [Bool] -> [Bool]
mergeStrictFlags left right =
  if L.length left == L.length right
    then L.zipWith (||) left right
    else if L.null left then right else left

generateWorkerProgramWithLintFacts ::
  WW.CodegenFacts ->
  Bool ->
  StaticBindings ->
  Map String (Int, Int) ->
  String ->
  [(Int, XName)] ->
  Bool ->
  (Output -> Map XName XName) ->
  Bool ->
  Set String ->
  Map String (Int, Int) ->
  Map Int (Int, Int, CaseDispatch) ->
  IR.CoreExpr ->
  Either String (String, [String], [DirectWorkerExport], Set String)
generateWorkerProgramWithLintFacts codegenFacts runLint static families directPrefix directExports chains aliases closed names cs plans term =
  let baseExcluded = staticExcludedSet static
      staticStrings = topLevelStaticStrings baseExcluded term
      static' = addStaticStrings staticStrings static
      excluded = staticExcludedSet static'
      whnf = staticWhnfSet static'
      nonWhnfStatic = IS.difference excluded whnf
      directDemands = directWorkerDemandsFrom static'
      rawCollected = A.collect term
      rawKs = K.kernelsExcluding nonWhnfStatic rawCollected
      exportIds = IS.fromList (L.map (\(_, n) -> O.nameId n) directExports)
      kernelIds = IS.fromList (L.map O.nameId (S.toList rawKs))
      protectedIds = IS.union excluded (IS.union kernelIds exportIds)
      coreResult = Core.optimizeProgramCore runLint protectedIds term
   in case coreResult of
        Left lintErr -> Left lintErr
        Right coreTerm ->
          let fs = A.analyzeWithDirectFacts (WW.cgfConstructorFacts codegenFacts) excluded whnf families directDemands coreTerm
              ks = K.kernelsExcluding nonWhnfStatic fs
              kernelIdsAfter = IS.fromList (L.map O.nameId (S.toList ks))
              rawWwPlan0 =
                WW.planWorkerWrapperWithFacts
                  codegenFacts
                  cs
                  families
                  directDemands
                  whnf
                  excluded
                  kernelIdsAfter
                  exportIds
                  fs
                  coreTerm
              wwPlan0 = demoteMixedTailSccWW fs ks rawWwPlan0
              wwGuaranteedStrict f spec =
                let paramStrict =
                      L.mapMaybe
                        ( \pl -> case pl of
                            WW.ParamBoxedStrict _ p -> Just p
                            WW.ParamUnboxedDouble _ p -> Just p
                            WW.ParamUnboxedProd _ p _ _ -> Just p
                            WW.ParamBoxedLazy _ _ -> Nothing
                            WW.ParamAbsent _ _ -> Nothing
                        )
                        (WW.wsParams spec)
                    capStrict =
                      L.mapMaybe
                        ( \st -> case st of
                            D.ForceCapture idx -> L.at idx (A.captures f)
                            _ -> Nothing
                        )
                        (WW.wsEvalOrder spec)
                 in S.fromList O.compareName (L.append paramStrict capStrict)
              tightenWorkerStrict name f =
                let bodyHasJoin = IR.hasJoin (A.functionBody f)
                    safeStrict =
                      case WW.lookupWorkerSpec wwPlan0 name of
                        Just spec ->
                          if IS.member (O.nameId name) kernelIdsAfter || IS.member (O.nameId name) excluded
                            then
                              if bodyHasJoin
                                then
                                  S.intersection
                                    O.compareName
                                    (A.strict f)
                                    (S.fromList O.compareName (D.wdOrderedPrefix (WW.wsDemand spec)))
                                else A.strict f
                            else S.intersection O.compareName (A.strict f) (wwGuaranteedStrict f spec)
                        Nothing ->
                          if bodyHasJoin then S.empty else A.strict f
                 in A.WorkerFunction (A.parameters f) (A.functionBody f) (A.captures f) safeStrict (A.entrySummary f)
              soundStrictFs = M.mapWithKey tightenWorkerStrict fs
              inferredFacts =
                if closed
                  then F.infer (M.map L.snd cs) soundStrictFs coreTerm
                  else
                    if S.null names
                      then M.empty
                      else
                        M.filterWithKey
                          (\name _ -> S.member compareString name names)
                          (F.infer (M.map L.snd cs) soundStrictFs coreTerm)
              inferredEvalFacts =
                if closed
                  then F.inferEvaluated (M.map L.snd cs) soundStrictFs coreTerm
                  else
                    if S.null names
                      then M.empty
                      else
                        M.filterWithKey
                          (\name _ -> S.member compareString name names)
                          (F.inferEvaluated (M.map L.snd cs) soundStrictFs coreTerm)
              wwPlan =
                if M.null inferredEvalFacts
                  then wwPlan0
                  else
                    let effectiveFacts =
                          WW.CodegenFacts
                            (CF.mergeFacts cs (WW.cgfConstructorFacts codegenFacts) inferredEvalFacts)
                            (WW.cgfStrictWrappers codegenFacts)
                            (WW.cgfScalarHints codegenFacts)
                        rawWwPlan =
                          WW.planWorkerWrapperWithFacts
                            effectiveFacts
                            cs
                            families
                            directDemands
                            whnf
                            excluded
                            kernelIdsAfter
                            exportIds
                            fs
                            coreTerm
                     in demoteMixedTailSccWW fs ks rawWwPlan
              mergedFacts =
                M.unionWith
                  compareString
                  mergeStrictFlags
                  (CF.factMap (WW.cgfConstructorFacts codegenFacts))
                  inferredFacts
              ioCandidates =
                L.mapMaybe
                  ( \(n, f) ->
                      if S.member O.compareName n ks
                        then Nothing
                        else Just (O.nameId n, L.length (A.parameters f), L.length (A.captures f) + L.length (A.parameters f), A.functionBody f)
                  )
                  (M.toList fs)
              localIoArities =
                L.foldlStrict
                  (\m (wid, pArity, _, _) -> let next = IM.insert wid pArity m in seq next next)
                  IM.empty
                  ioCandidates
              localIoModes = Core.analyzeDirectIOWorkers ioCandidates
              localIoWithArity =
                IM.mapWithKey
                  (\wid mode -> (IM.findWithDefault 0 wid localIoArities, mode))
                  localIoModes
              baseScope = FunctionScope fs (A.lambdaFreeTable coreTerm) Nothing
              withDirectIOScope = if IM.null localIoWithArity then baseScope else DirectIOScope localIoWithArity baseScope
              withFamiliesScope = if M.null families then withDirectIOScope else FamilyScope families withDirectIOScope
              scope = case static' of NoStaticBindings -> withFamiliesScope; _ -> StaticScope static' withFamiliesScope
              output =
                Output
                  0
                  (emptyInstructions "")
                  "entry"
                  []
                  []
                  (ConstructorLayout cs plans)
                  scope
                  S.empty
                  M.empty
                  ks
                  S.empty
                  (K.collecting fs ks)
                  M.empty
                  True
                  M.empty
                  M.empty
                  M.empty
                  M.empty
                  mergedFacts
                  S.empty
                  wwPlan
                  M.empty
              policy =
                if chains
                  then withWorkers (S.insert compareString closureChainPolicy (workers output)) output
                  else output
              canonical = aliases output
              planned = if chains then withWorkerPadding (workerTailPadding output canonical) policy else policy
              directSyms = directWorkerSymbols planned canonical directPrefix directExports
              initial = withCallbacks (workerSymbolsWithDirect canonical directSyms) planned
              run = do
                entry <- callback [] Nothing coreTerm
                exported <-
                  if eqString directPrefix "" || L.null directExports
                    then cgPure []
                    else emitDirectWorkerExports directPrefix directExports
                cgPure (entry, exported)
           in case runBuild run initial of
                Left error -> Left error
                Right ((entry, exported), out) ->
                  let needs symbol = S.member compareString symbol (workers out)
                      usedDirect = S.filter (startsWith "declare dso_local ptr @mlf_crate_") (workers out)
                      needsClosureStep02 = needs "@mlf.curry.step0.2"
                      needsClosureStep0Compact = needs "@mlf.curry.step0.compact"
                      needsClosureStep0Env = needs "@mlf.curry.step0.env"
                      needCompactStep2 = needs "@mlf.curry.compact.step.2" || needsClosureStep0Compact
                      needCompactStep3 = needs "@mlf.curry.compact.step.3" || needCompactStep2
                      needCompactStep4 = needs "@mlf.curry.compact.step.4" || needCompactStep3
                      needCompactStep5 = needs "@mlf.curry.compact.step.5" || needCompactStep4
                      needCompactStep6 = needs "@mlf.curry.compact.step.6" || needCompactStep5
                      needCurryEnvStep = needs "@mlf.curry.env.step" || needsClosureStep0Env
                      captureNeeds sym =
                        needs sym
                          || (eqString sym (closureCaptureHelper 2) && (needsClosureStep02 || needsClosureStep0Compact || needsClosureStep0Env))
                          || (eqString sym (closureCaptureHelper 3) && needCompactStep2)
                          || (eqString sym (closureCaptureHelper 4) && needCompactStep3)
                          || (eqString sym (closureCaptureHelper 5) && needCompactStep4)
                          || (eqString sym (closureCaptureHelper 6) && needCompactStep5)
                          || (eqString sym (closureCaptureHelper 7) && needCompactStep6)
                      clearDeclaration =
                        if needs clearSlotsIntrinsic
                          then ["declare void " ++ clearSlotsIntrinsic ++ "(ptr, i8, i64, i1 immarg)"]
                          else []
                      copyDeclaration =
                        if needs captureCopySymbol || needs "@mlf.closure.chain" || needCurryEnvStep
                          then ["declare void " ++ captureCopySymbol ++ "(ptr, ptr, i64, i1 immarg)"]
                          else []
                      needsEqString = needs "@mlf.eq.string"
                      needsCompareString = needs "@mlf.compare.string"
                      memcmpDeclaration =
                        if needsEqString || needsCompareString
                          then ["declare i32 @memcmp(ptr, ptr, i64)"]
                          else []
                      needsClosureInline = needs "@mlf.closure.inline" || needs "@mlf.closure.chain"
                      needsApplicationInline = needs "@mlf.application.inline" || needs forcedApplicationSymbol
                      needsBump32 =
                        needsClosureInline
                          || needs "@mlf.closure.multi.inline"
                          || needs "@mlf.thunk.inline"
                          || needsApplicationInline
                      needsClosureAllocate =
                        needCurryEnvStep
                          || needs "@mlf.allocate.closure"
                          || L.any (\w -> captureNeeds (closureCaptureHelper w)) (L.range 2 compactClosureWidth)
                      support =
                        L.concat
                          [ clearDeclaration,
                            copyDeclaration,
                            memcmpDeclaration,
                            S.toList usedDirect,
                            constructorDefinitions needs,
                            bump32Definition needsBump32,
                            closureInlineDefinition needsClosureInline,
                            closureMultiInlineDefinition (needs "@mlf.closure.multi.inline"),
                            thunkInlineDefinition (needs "@mlf.thunk.inline"),
                            applicationInlineDefinition needsApplicationInline,
                            eqStringDefinition needsEqString,
                            compareStringDefinition needsCompareString,
                            closureAllocationDefinition needsClosureAllocate,
                            closureCaptureDefinitions captureNeeds,
                            thunkAllocationDefinition,
                            thunkCaptureDefinitions needs,
                            closureChainDefinition needs,
                            sharedCurryDefinitions
                              needsClosureStep02
                              needsClosureStep0Compact
                              needsClosureStep0Env
                              needCompactStep2
                              needCompactStep3
                              needCompactStep4
                              needCompactStep5
                              needCompactStep6
                              needCurryEnvStep,
                            writeBarrierDefinition,
                            forceDefinition,
                            tailApplicationDefinitions needs,
                            if needs forcedApplicationSymbol then forcedApplicationDefinition else []
                          ]
                   in Right
                        ( entry,
                          L.concat
                            ( ("declare dso_local ptr @mlf_thunk_new(ptr, i64)" : "declare dso_local ptr @mlf_closure_new(ptr, i64)" : runtimeDeclarations)
                                : args4
                                  support
                                  aliasMetadata
                                  (L.reverse (constants out))
                                  (L.reverse (definitions out))
                            ),
                          exported,
                          usedDirect
                        )

workerStrictOrder :: A.WorkerFunction -> [Int]
workerStrictOrder f =
  let params = A.parameters f
      arity = L.length params
      paramIdx = M.fromList O.compareName (L.zip params (L.range 0 (arity - 1)))
      resolved = L.mapM (\p -> M.lookup O.compareName p paramIdx) (A.entryOrder f)
   in case resolved of
        Just indices -> if L.length indices == IS.size (IS.fromList indices) then indices else []
        Nothing -> []

directMustTailEligible :: Output -> XName -> A.WorkerFunction -> Bool
directMustTailEligible state name f =
  let params = A.parameters f
      arity = L.length params
      wOrder = workerStrictOrder f
      expOrder = WW.planDirectExportOrder (workerWrapperPlan state) name f
      expSet = IS.fromList expOrder
   in L.null (A.captures f)
        && arity
        > 0
        && L.length wOrder
        == L.length (A.entryOrder f)
        && L.all (\i -> IS.member i expSet) wOrder
        && L.not (S.member O.compareName name (numericKernels state))
        && workerPadding state (O.nameId name)
        == 0

-- Promote the first eligible exported slot for each canonical worker directly
-- to its public @_w_<slot> symbol so internal and cross-crate callers share
-- one definition with no intermediate musttail trampoline.
directWorkerSymbols :: Output -> Map XName XName -> String -> [(Int, XName)] -> Map XName String
directWorkerSymbols state canonical prefix entries =
  if eqString prefix "" || L.null entries
    then M.empty
    else
      L.foldl
        ( \assigned (slot, name) ->
            case M.lookup O.compareName name (functions state) of
              Nothing -> assigned
              Just f ->
                if L.not (directMustTailEligible state name f)
                  then assigned
                  else
                    let rep = M.findWithDefault O.compareName name name canonical
                     in if M.member O.compareName rep assigned
                          then assigned
                          else case M.lookup O.compareName rep (functions state) of
                            Nothing -> assigned
                            Just repF ->
                              if directMustTailEligible state rep repF
                                then M.insert O.compareName rep ("@" ++ prefix ++ "_w_" ++ showInt slot) assigned
                                else assigned
        )
        M.empty
        entries

emitDirectWorkerExports :: String -> [(Int, XName)] -> Build [DirectWorkerExport]
emitDirectWorkerExports prefix entries =
  let emitOne acc (slot, name) = do
        state <- get
        case M.lookup O.compareName name (functions state) of
          Nothing -> cgPure acc
          Just f ->
            let params = A.parameters f
                arity = L.length params
             in if L.not (L.null (A.captures f)) || arity <= 0
                  then cgPure acc
                  else do
                    let order = WW.planDirectExportOrder (workerWrapperPlan state) name f
                        canDirectMustTail = directMustTailEligible state name f
                        symbol = "@" ++ prefix ++ "_w_" ++ showInt slot
                        paramRegs = L.map (\i -> "%p" ++ showInt i) (L.range 0 (arity - 1))
                        formals = L.map pointer paramRegs
                    if canDirectMustTail
                      then do
                        target <- worker name f
                        if eqString target symbol
                          then cgPure ()
                          else
                            publicDefinitionBody
                              symbol
                              formals
                              ( do
                                  value <- mustTailPointer target (L.map pointer paramRegs)
                                  emit ("  ret ptr " ++ value)
                              )
                      else do
                        let strictSet = IS.fromList order
                            scope =
                              M.fromList
                                O.compareName
                                ( L.zipWith
                                    (\(idx, p) reg -> (p, CGBinding reg (IS.member idx strictSet)))
                                    (L.zip (L.range 0 (arity - 1)) params)
                                    paramRegs
                                )
                        publicDefinition symbol formals (invoke scope name f (L.map IR.CVar params))
                    cgPure (DirectWorkerExport slot arity order : acc)
   in do
        reversed <- L.foldM emitOne [] entries
        cgPure (L.reverse reversed)

lookupName :: Map XName CGBinding -> XName -> Build CGBinding
lookupName scope name =
  case M.lookup O.compareName name scope of
    Just (CGSlot slot forced) -> do value <- result ("load volatile ptr, ptr " ++ slot ++ ", align 8"); cgPure (CGBinding value forced)
    Just value -> cgPure value
    Nothing ->
      do
        state <- get
        case lookupStaticGlobal state name of
          Just slotAddr -> do
            value <- result ("load ptr, ptr " ++ slotAddr ++ ", align 8")
            cgPure (CGBinding value False)
          Nothing ->
            case lookupStaticString state name of
              Just text -> do
                value <- staticStringValue text
                cgPure (CGBinding value True)
              Nothing ->
                case M.lookup O.compareName name (functions state) of
                  Nothing -> failure ("LLVM unbound identity: " ++ showInt (O.nameId name))
                  Just f ->
                    do
                      current0 <- get
                      let captures = A.captures f
                          width = L.length captures
                          arity = L.length (A.parameters f)
                          totalArity = width + arity
                      case sharedCurryOrder current0 name f of
                        Just order -> do
                          target <- worker name f
                          current <- get
                          termSym <- sharedCurryTerminal False totalArity order
                          desc <- curryDescriptor target termSym totalArity
                          value <-
                            if L.null captures
                              then
                                let code = sharedCurryStep0 arity termSym
                                 in do
                                      markSharedCurryStep0 arity
                                      if multiWorkerAvailable current name f
                                        then do
                                          multiDesc <- workerMultiDesc name f
                                          staticClosureMultiConstantWithEnv code desc multiDesc
                                        else staticClosureConstantWithEnv code desc
                              else
                                if multiWorkerAvailable current name f
                                  then do
                                    code <- startCompactCurryWorker name width arity desc termSym
                                    env <- closureEnvironment scope captures
                                    multiDesc <- workerMultiDesc name f
                                    callPrivateHelper "@mlf.closure.multi.inline" (args3 (pointer code) (pointer env) (pointer multiDesc))
                                  else
                                    emitSharedCapturedCurry scope captures width arity totalArity desc termSym
                          cgPure (CGBinding value True)
                        Nothing -> do
                          code <- wrapper name f
                          current <- get
                          value <-
                            if L.null captures
                              then
                                if multiWorkerAvailable current name f
                                  then do
                                    desc <- workerMultiDesc name f
                                    staticClosureMultiConstant code desc
                                  else staticClosureConstant code
                              else
                                if multiWorkerAvailable current name f
                                  then do
                                    env <- closureEnvironment scope captures
                                    desc <- workerMultiDesc name f
                                    callPrivateHelper "@mlf.closure.multi.inline" (args3 (pointer code) (pointer env) (pointer desc))
                                  else emitClosure scope code captures
                          cgPure (CGBinding value True)

-- Function-valued primitives have no arguments yet. A module-local
-- immutable primitive can be stored directly in a static dictionary.
-- Nullary primitives still go through the runtime for actions and stacks.
primitiveValue :: Primitive -> Build String
primitiveValue p =
  if P.primitiveArity p == 0
    then call "@mlf_primitive" (args1 (number (P.primitiveCode p)))
    else do
      state <- get
      let code = showInt (P.primitiveCode p)
          key = packStringFields ["static-primitive", code]
      case M.lookup compareString key (callbacks state) of
        Just found -> cgPure found
        Nothing -> do
          let symbol = "@mlf.primitive.const." ++ code
              row =
                concatStringList
                  [ symbol,
                    " = private local_unnamed_addr constant { i64, i32, i32, ptr, i64 } { i64 10, i32 ",
                    code,
                    ", i32 0, ptr @mlf_static_empty_env, i64 0 }, align 16"
                  ]
              tagged = "getelementptr inbounds (i8, ptr " ++ symbol ++ ", i64 8)"
          modify
            ( \current ->
                withConstants
                  (row : constants current)
                  (withCallbacks (M.insert compareString key tagged (callbacks current)) current)
            )
          cgPure tagged

staticClosureConstant :: String -> Build String
staticClosureConstant code = staticClosureConstantWithEnv code "null"

staticClosureConstantWithEnv :: String -> String -> Build String
staticClosureConstantWithEnv code env = do
  state <- get
  let key = packStringFields ["static-closure", code, env]
  case M.lookup compareString key (callbacks state) of
    Just found -> cgPure found
    Nothing -> do
      symbol <- fresh "@mlf.closure.const."
      let row =
            symbol
              ++ " = private local_unnamed_addr constant { i32, i32, ptr, ptr, i64 } { i32 5, i32 0, ptr "
              ++ code
              ++ ", ptr "
              ++ env
              ++ ", i64 0 }, align 16"
          tagged = "getelementptr inbounds (i8, ptr " ++ symbol ++ ", i64 8)"
      modify
        ( \current ->
            withConstants
              (row : constants current)
              (withCallbacks (M.insert compareString key tagged (callbacks current)) current)
        )
      cgPure tagged

staticClosureMultiConstant :: String -> String -> Build String
staticClosureMultiConstant code desc = staticClosureMultiConstantWithEnv code "null" desc

staticClosureMultiConstantWithEnv :: String -> String -> String -> Build String
staticClosureMultiConstantWithEnv code env desc = do
  state <- get
  let key = packStringFields ["static-closure-multi", code, env, desc]
  case M.lookup compareString key (callbacks state) of
    Just found -> cgPure found
    Nothing -> do
      symbol <- fresh "@mlf.closure.const."
      let row =
            symbol
              ++ " = private local_unnamed_addr constant { i32, i32, ptr, ptr, ptr } { i32 41, i32 0, ptr "
              ++ code
              ++ ", ptr "
              ++ env
              ++ ", ptr "
              ++ desc
              ++ " }, align 16"
          tagged = "getelementptr inbounds (i8, ptr " ++ symbol ++ ", i64 8)"
      modify
        ( \current ->
            withConstants
              (row : constants current)
              (withCallbacks (M.insert compareString key tagged (callbacks current)) current)
        )
      cgPure tagged

prefixOf :: String -> String -> Bool
prefixOf prefix value =
  stringLength prefix
    <= stringLength value
    && eqString prefix (stringSlice value 0 (stringLength prefix))

suffixOf :: String -> String -> Bool
suffixOf suffix value =
  let n = stringLength suffix
      m = stringLength value
   in n <= m && eqString suffix (stringSlice value (m - n) n)

-- Pure link-time immutable WHNF/immediate closed set: only compact immediates
-- and Bit-3 (+8) handles to module-local align-16 static globals (never heap,
-- never nursery, never THUNK/APPLICATION/HOLE/BUSY/INDIRECT).
isStaticConstantOperand :: String -> Bool
isStaticConstantOperand value =
  (prefixOf "inttoptr (i64 " value && suffixOf " to ptr)" value)
    || ( suffixOf ", i64 8)" value
           && ( prefixOf "getelementptr inbounds (i8, ptr @mlf.ctor.const." value
                  || prefixOf "getelementptr inbounds (i8, ptr @mlf.closure.const." value
                  || prefixOf "getelementptr inbounds (i8, ptr @mlf.primitive.const." value
                  || prefixOf "getelementptr inbounds (i8, ptr @mlf.double.const." value
                  || (prefixOf "getelementptr inbounds (i8, ptr @mlf.bytes." value && suffixOf ".value, i64 8)" value)
              )
       )

staticStringLiteral :: IR.CoreExpr -> Maybe String
staticStringLiteral expression = case expression of
  IR.CString text -> Just text
  -- OverloadedStrings lowers string literals to PTextFromChars (PTextToChars "...")
  -- which is semantically identical to the literal UTF-8 String (invalid scalars
  -- are already rejected by stringConstant/utf8).
  IR.CApp (IR.CPrim PTextFromChars) (IR.CApp (IR.CPrim PTextToChars) (IR.CString text)) -> Just text
  _ -> Nothing

-- Build a bounded literal character spine in the immutable constant pool.
-- textToChars uses the runtime list ABI (SOURCE_NIL = 2, SOURCE_CONS = 3).
-- Non-literals and longer texts keep lazy decoding. Interning suffixes also
-- shares the tails of distinct constants without any per-process memo.
staticTextOperand :: IR.CoreExpr -> Maybe (Build String)
staticTextOperand expression = case expression of
  IR.CApp (IR.CPrim PTextToChars) (IR.CString text) ->
    let size = stringLength text
     in if size <= 32 then Just (literalCharacterSpine text size (immediate 20)) else Nothing
  _ -> case staticStringLiteral expression of
    Nothing -> Nothing
    Just text -> Just (staticStringValue text)

literalCharacterSpine :: String -> Int -> String -> Build String
literalCharacterSpine text end rest =
  if end == 0
    then cgPure rest
    else do
      let index = end - 1
          scalar = stringCodeAt text index
      _ <- liftBuild (utf8 scalar)
      cell <- staticConstructorConstant 3 [immediate (2 * scalar + 1), rest]
      literalCharacterSpine text index cell

-- Only top-level string literals can become static. Check these names for
-- shadowing in every binder position, without indexing unrelated binders.
-- The first occurrence marks the candidate and a second removes it for good.
observeStringBinder :: IntMap (Bool, String) -> XName -> IntMap (Bool, String)
observeStringBinder counts name =
  let identity = O.nameId name
   in case IM.lookup identity counts of
        Nothing -> counts
        Just (False, text) -> IM.insert identity (True, text) counts
        Just (True, _) -> IM.delete identity counts

uniqueStringBinders :: IntMap (Bool, String) -> IR.CoreExpr -> IntMap (Bool, String)
uniqueStringBinders counts expression =
  seq
    counts
    ( case expression of
        IR.CLam n _ body -> uniqueStringBinders (observeStringBinder counts n) body
        IR.CLet name _ rhs body -> uniqueStringBinders (uniqueStringBinders (observeStringBinder counts name) rhs) body
        IR.CLetRec bindings body ->
          let next = L.foldlStrict (\acc (name, _, rhs) -> uniqueStringBinders (observeStringBinder acc name) rhs) counts bindings
           in uniqueStringBinders next body
        IR.CJoin _ name params rhs body ->
          let withJoin = observeStringBinder counts name
              withParams = L.foldlStrict (\m (_, n) -> observeStringBinder m n) withJoin params
           in uniqueStringBinders (uniqueStringBinders withParams rhs) body
        IR.CJoinRec _ bindings body ->
          let step acc (name, params, rhs) =
                let withJoin = observeStringBinder acc name
                    withParams = L.foldlStrict (\m (_, n) -> observeStringBinder m n) withJoin params
                 in uniqueStringBinders withParams rhs
           in uniqueStringBinders (L.foldlStrict step counts bindings) body
        IR.CJump _ args -> L.foldlStrict uniqueStringBinders counts args
        IR.CCase subject mb _ alternatives ->
          let afterSubject = uniqueStringBinders counts subject
              afterMb = case mb of Just n -> observeStringBinder afterSubject n; Nothing -> afterSubject
              step acc (IR.CoreAlt pattern body) =
                let withPat = case pattern of
                      XConstructorPattern _ fields ->
                        L.foldlStrict (\m entry -> case entry of Just n -> observeStringBinder m n; Nothing -> m) acc fields
                      XDefaultPattern (Just n) -> observeStringBinder acc n
                      XDefaultPattern Nothing -> acc
                 in uniqueStringBinders withPat body
           in L.foldlStrict step afterMb alternatives
        IR.CApp f a -> uniqueStringBinders (uniqueStringBinders counts f) a
        _ -> counts
    )

topLevelStaticStrings :: IntSet -> IR.CoreExpr -> IntMap String
topLevelStaticStrings excluded expression =
  let admit acc name rhs = case staticStringLiteral rhs of
        Nothing -> acc
        Just text ->
          let identity = O.nameId name
           in if IS.member identity excluded then acc else IM.insert identity (False, text) acc
      walk acc term =
        seq
          acc
          ( case term of
              IR.CLet name _ rhs body -> walk (admit acc name rhs) body
              IR.CLetRec bindings body -> walk (L.foldlStrict (\m (n, _, r) -> admit m n r) acc bindings) body
              _ -> acc
          )
      candidates = walk IM.empty expression
   in if IM.null candidates then IM.empty else IM.map L.snd (uniqueStringBinders candidates expression)

staticStringValue :: String -> Build String
staticStringValue text = do
  state <- get
  let key = packStringFields ["static-string", text]
  case M.lookup compareString key (callbacks state) of
    Just found -> cgPure found
    Nothing -> do
      literal <- stringConstant text
      let name = L.fst literal ++ ".value"
          value =
            name
              ++ " = private global { i32, i32, i64, ptr, ptr } { i32 8, i32 0, i64 "
              ++ showInt (L.snd literal)
              ++ ", ptr "
              ++ L.fst literal
              ++ ", ptr null }, align 16"
          tagged = "getelementptr inbounds (i8, ptr " ++ name ++ ", i64 8)"
      modify
        ( \current ->
            withConstants
              (value : constants current)
              (withCallbacks (M.insert compareString key tagged (callbacks current)) current)
        )
      cgPure tagged

staticDoubleConstant :: Double -> Build String
staticDoubleConstant value = do
  state <- get
  let lit = doubleLiteral value
      key = packStringFields ["static-double", lit]
  case M.lookup compareString key (callbacks state) of
    Just found -> cgPure found
    Nothing -> do
      symbol <- fresh "@mlf.double.const."
      let row =
            symbol
              ++ " = private local_unnamed_addr constant { i32, i32, double, i64, i64 } { i32 14, i32 0, double "
              ++ lit
              ++ ", i64 0, i64 0 }, align 16"
          tagged = "getelementptr inbounds (i8, ptr " ++ symbol ++ ", i64 8)"
      modify
        ( \current ->
            withConstants
              (row : constants current)
              (withCallbacks (M.insert compareString key tagged (callbacks current)) current)
        )
      cgPure tagged

staticConstructorConstant :: Int -> [String] -> Build String
staticConstructorConstant tag fields = case fields of
  [] -> failure "LLVM empty static constructor"
  _ -> do
    state <- get
    let key = packStringFields ("static-ctor" : showInt tag : fields)
    case M.lookup compareString key (callbacks state) of
      Just found -> cgPure found
      Nothing -> do
        symbol <- fresh "@mlf.ctor.const."
        let row = case fields of
              [a] ->
                let hdr = showInt ((tag * 65536) + 268)
                 in concatStringList
                      [ symbol,
                        " = private local_unnamed_addr constant { i64, ptr } { i64 ",
                        hdr,
                        ", ptr ",
                        a,
                        " }, align 16"
                      ]
              [a, b] ->
                let hdr = showInt ((tag * 65536) + 524)
                 in concatStringList
                      [ symbol,
                        " = private local_unnamed_addr constant { i64, ptr, ptr, i64 } { i64 ",
                        hdr,
                        ", ptr ",
                        a,
                        ", ptr ",
                        b,
                        ", i64 0 }, align 16"
                      ]
              _ ->
                let count = L.length fields
                    countText = showInt count
                    elems = L.intercalate ", " (L.map (\field -> "ptr " ++ field) fields)
                 in if count <= 255
                      then
                        let hdr = showInt ((tag * 65536) + (count * 256) + 12)
                         in concatStringList
                              [ symbol,
                                " = private local_unnamed_addr constant { i64, [",
                                countText,
                                " x ptr] } { i64 ",
                                hdr,
                                ", [",
                                countText,
                                " x ptr] [",
                                elems,
                                "] }, align 16"
                              ]
                      else
                        let hdr = showInt ((tag * 65536) + 28)
                         in concatStringList
                              [ symbol,
                                " = private local_unnamed_addr constant { i64, i64, [",
                                countText,
                                " x ptr] } { i64 ",
                                hdr,
                                ", i64 ",
                                countText,
                                ", [",
                                countText,
                                " x ptr] [",
                                elems,
                                "] }, align 16"
                              ]
            tagged = "getelementptr inbounds (i8, ptr " ++ symbol ++ ", i64 8)"
        modify
          ( \current ->
              withConstants
                (row : constants current)
                (withCallbacks (M.insert compareString key tagged (callbacks current)) current)
          )
        cgPure tagged

staticOrDynamicConstructor :: Int -> [String] -> Build String
staticOrDynamicConstructor tag fields =
  if L.null fields
    then cgPure (immediate ((tag * 8) + 4))
    else
      if L.all isStaticConstantOperand fields
        then staticConstructorConstant tag fields
        else constructorValue tag fields

emitClosure :: Map XName CGBinding -> String -> [XName] -> Build String
emitClosure scope code captures =
  let width = L.length captures
   in if width >= 2 && width <= compactClosureWidth
        then do
          values <- L.mapM (\name -> do binding <- lookupName scope name; bindingOperand binding) captures
          callCompactAllocation (closureCaptureHelper width) (pointer code : L.map pointer values)
        else do
          env <- closureEnvironment scope captures
          callPrivateHelper "@mlf.closure.inline" (args2 (pointer code) (pointer env))

closureEnvironment :: Map XName CGBinding -> [XName] -> Build String
closureEnvironment scope names = case names of
  [only] -> do binding <- lookupName scope only; bindingOperand binding
  _ -> environment scope names

environment :: Map XName CGBinding -> [XName] -> Build String
environment scope names =
  if L.null names
    then cgPure "null"
    else do
      let width = L.length names
      known <- gets forcedValues
      if width >= 16 && sameImmutableFrame scope known width 0 names
        then useIncomingFrame
        else do
          env <- call "@mlf_env_new" (args1 (number width))
          storeCaptureNames scope env width names
          cgPure env

storeCaptureNames :: Map XName CGBinding -> String -> Int -> [XName] -> Build ()
storeCaptureNames scope destination width names = do
  let scalar index name = do
        binding <- lookupName scope name
        value <- bindingOperand binding
        storeEnvironment destination index value
      ordinary index fields = case fields of
        [] -> cgPure ()
        name : rest -> do scalar index name; ordinary (index + 1) rest
  enabled <- if width >= 8 then gets canSnapshot else cgPure False
  if L.not enabled
    then ordinary 0 names
    else do
      known <- gets forcedValues
      let raw name = case M.lookup O.compareName name scope of
            Just (CGFrameCapture value slot _) -> if M.notMember compareString value known then Just slot else Nothing
            _ -> Nothing
          lengthFrom next fields = case fields of
            [] -> 0
            name : rest -> case raw name of
              Just slot -> if slot == next then 1 + lengthFrom (next + 1) rest else 0
              Nothing -> 0
          plan index fields = case fields of
            [] -> cgPure ()
            name : rest -> case raw name of
              Nothing -> do scalar index name; plan (index + 1) rest
              Just first ->
                let span = 1 + lengthFrom (first + 1) rest
                 in do
                      selected <- if span >= 8 then reserveSnapshot first span else cgPure Nothing
                      case selected of
                        Nothing -> ordinary index (L.take span fields)
                        Just buffer -> do
                          modify
                            ( \st ->
                                withWorkers
                                  ( S.insert
                                      compareString
                                      clearSlotsIntrinsic
                                      (S.insert compareString captureCopySymbol (workers st))
                                  )
                                  st
                            )
                          to <- environmentSlot destination index
                          emit (captureCopy to buffer span)
                          emit
                            ( "  call void "
                                ++ clearSlotsIntrinsic
                                ++ "(ptr align 8 "
                                ++ buffer
                                ++ ", i8 0, i64 "
                                ++ buffer
                                ++ ".clear, i1 true)"
                            )
                          emit ("  call void @mlf_gc_check(i64 1, ptr " ++ buffer ++ ".root)")
                      plan (index + span) (L.drop span fields)
      plan 0 names

-- A matching entry is a separately rooted immutable frame. Match every
-- canonical pointer without reversing, permuting or retaining extra slots.
sameImmutableFrame scope known width index fields = case fields of
  [] -> True
  name : rest -> case M.lookup O.compareName name scope of
    Just (CGFrameCapture value slot count) ->
      count
        == width
        && index
        == slot
        && M.notMember compareString value known
        && sameImmutableFrame scope known width (index + 1) rest
    _ -> False

readEnvironment :: [XName] -> Build (Map XName CGBinding)
readEnvironment = readCallbackEnvironment False

readClosureEnvironment :: Bool -> [XName] -> Build (Map XName CGBinding)
readClosureEnvironment immutable names = case names of
  [only] -> cgPure (M.insert O.compareName only (CGBinding "%env" False) M.empty)
  _ -> readCallbackEnvironment immutable names

readCallbackEnvironment immutable names =
  do
    let width = L.length names
    entries <-
      L.mapM
        ( \entry ->
            case entry of
              (index, name) ->
                if immutable && width >= 16
                  then
                    cgPure (name, CGFrameCapture (frameRegister index) index width)
                  else do
                    value <- loadEnvironment "%env" index
                    cgPure (name, CGBinding value False)
        )
        (L.zip (L.range 0 (L.length names - 1)) names)
    cgPure (M.fromList O.compareName entries)

callback :: [XName] -> Maybe XName -> IR.CoreExpr -> Build String
callback captures argument body = callbackWithClear False captures argument body

-- A compiled suspended expression owns its capture environment and runs once.
-- Drop those slots after loading them, before entering its possibly long body.
-- Reusable function and IO environments must keep their captures intact.
callbackWithClear :: Bool -> [XName] -> Maybe XName -> IR.CoreExpr -> Build String
callbackWithClear private captures argument body = do
  state <- get
  let key = case callbackKey state private captures argument body of
        Nothing -> Nothing
        Just fields -> Just (packStringFields fields)
  case key of
    Just fields -> case M.lookup compareString fields (callbacks state) of
      Just name -> cgPure name
      Nothing -> do
        name <- callbackFresh private captures argument body
        modify
          ( \current ->
              withCallbacks
                (M.insert compareString fields name (callbacks current))
                current
          )
        cgPure name
    Nothing -> callbackFresh private captures argument body

-- Code alone is shared; every use still allocates its own closure/environment.
-- The key is an exact length-prefixed token stream. Local identities denote capture
-- slots or lexical binders, while static workers retain their identity AND
-- the slot mapping of their implicit captures. Definition entry resets all
-- flow facts; primitive inlining is the remaining variable emission mode.
-- Bound workers/producer recipes and recursive groups are deliberately
-- ineligible: their global analyses are indexed by original binder identity.
coreHasWriteSTArray :: IR.CoreExpr -> Bool
coreHasWriteSTArray root =
  let go work =
        case work of
          [] -> False
          expr : rest ->
            case expr of
              IR.CPrim PWriteSTArray -> True
              IR.CLam _ _ body -> go (body : rest)
              IR.CApp f a -> go (f : a : rest)
              IR.CLet _ _ rhs body -> go (rhs : body : rest)
              IR.CLetRec defs body ->
                go (L.foldr (\(_, _, rhs) w -> rhs : w) (body : rest) defs)
              IR.CJoin _ _ _ rhs body -> go (rhs : body : rest)
              IR.CJoinRec _ defs body ->
                go (L.foldr (\(_, _, rhs) w -> rhs : w) (body : rest) defs)
              IR.CJump _ args -> go (L.append args rest)
              IR.CCase scrut _ _ alts ->
                go (scrut : L.foldr (\(IR.CoreAlt _ b) w -> b : w) rest alts)
              _ -> go rest
   in go [root]

callbackHintTagFor :: Bool -> Output -> XName -> String
callbackHintTagFor includeWbHints state name =
  case IM.lookup (O.nameId name) (scalarHints state) of
    Nothing -> "_"
    Just SH.HintDouble -> "d"
    Just SH.HintInt -> if includeWbHints then "i" else "_"
    Just SH.HintBool -> if includeWbHints then "b" else "_"
    Just SH.HintImmCtor -> if includeWbHints then "c" else "_"
    Just (SH.HintSingleProd ctor arity) ->
      if includeWbHints then "p:" ++ ctor ++ ":" ++ showInt arity else "_"

callbackKey :: Output -> Bool -> [XName] -> Maybe XName -> IR.CoreExpr -> Maybe [String]
callbackKey state private captured argument body =
  if O.remainingSize 128 body
    < 0
    || L.any (\name -> M.member O.compareName name (functions state)) captured
    then Nothing
    else do
      let includeWbHints = coreHasWriteSTArray body
          scope =
            M.fromList
              O.compareName
              (L.zip captured (L.range 0 (L.length captured - 1)))
      local <- case argument of
        Nothing -> Just scope
        Just name -> callbackBind state scope name
      fields <- callbackTermWith includeWbHints state local body
      Just
        ( L.concat
            [ [ if private then "clear" else "keep",
                if inlinePrimitives state then "inline" else "calls",
                showInt (L.length captured),
                case argument of Nothing -> "thunk"; Just name -> "function:" ++ callbackHintTagFor includeWbHints state name
              ],
              L.map (callbackHintTagFor includeWbHints state) captured,
              fields
            ]
        )

callbackBind :: Output -> Map XName Int -> XName -> Maybe (Map XName Int)
callbackBind state scope name =
  if M.member O.compareName name (functions state)
    then Nothing
    else Just (M.insert O.compareName name (M.size scope) scope)

callbackVariable :: Map XName Int -> XName -> [String]
callbackVariable scope name = case M.lookup O.compareName name scope of
  Just slot -> ["local", showInt slot]
  Nothing -> ["global", showInt (O.nameId name)]

callbackTerm :: Output -> Map XName Int -> IR.CoreExpr -> Maybe [String]
callbackTerm state scope expression =
  callbackTermWith (coreHasWriteSTArray expression) state scope expression

callbackTermWith :: Bool -> Output -> Map XName Int -> IR.CoreExpr -> Maybe [String]
callbackTermWith includeWbHints state scope expression = case expression of
  IR.CVar name -> case M.lookup O.compareName name (functions state) of
    Nothing -> Just (callbackVariable scope name)
    Just worker ->
      Just
        ( L.append
            ["worker", showInt (O.nameId name), showInt (L.length (A.captures worker))]
            (L.concatMap (callbackVariable scope) (A.captures worker))
        )
  IR.CLam name _ body -> do
    local <- callbackBind state scope name
    fields <- callbackTermWith includeWbHints state local body
    Just (L.append ["lambda", callbackHintTagFor includeWbHints state name] fields)
  IR.CApp function argument -> do
    first <- callbackTermWith includeWbHints state scope function
    second <- callbackTermWith includeWbHints state scope argument
    Just ("apply" : L.append first second)
  IR.CLet name _ value body -> do
    local <- callbackBind state scope name
    first <- callbackTermWith includeWbHints state scope value
    second <- callbackTermWith includeWbHints state local body
    Just (L.append ["let", callbackHintTagFor includeWbHints state name] (L.append first second))
  IR.CLetRec _ _ -> Nothing
  IR.CJoin _ _ _ _ _ -> Nothing
  IR.CJoinRec _ _ _ -> Nothing
  IR.CJump _ _ -> Nothing
  IR.CInt value -> Just ["integer", showInt value]
  IR.CDouble value -> Just ["double", showInt (doubleToBits value)]
  IR.CBool value -> Just ["boolean", if value then "true" else "false"]
  IR.CString value -> Just ["string", value]
  IR.CPrim primitive -> Just ["primitive", showInt (P.primitiveCode primitive)]
  IR.CCon name -> Just ["constructor", name]
  IR.CHole _ -> Nothing
  IR.CCase subject mb _ alternatives ->
    case mb of
      Just _ -> Nothing
      Nothing -> do
        first <- callbackTermWith includeWbHints state scope subject
        rest <- L.mapM (callbackAlternativeWith includeWbHints state scope) alternatives
        Just (L.append ["case", showInt (L.length alternatives)] (L.append first (L.concat rest)))

callbackAlternativeWith :: Bool -> Output -> Map XName Int -> IR.CoreAlt -> Maybe [String]
callbackAlternativeWith includeWbHints state scope (IR.CoreAlt pattern body) = do
  let names = case pattern of
        XConstructorPattern _ fields -> fields
        XDefaultPattern name -> [name]
  local <-
    L.foldM
      ( \current optional -> case optional of
          Nothing -> Just current
          Just name -> callbackBind state current name
      )
      scope
      names
  fields <- callbackTermWith includeWbHints state local body
  let header = case pattern of
        XConstructorPattern name _ -> ["constructor-pattern", name, showInt (L.length names)]
        XDefaultPattern _ -> ["default-pattern"]
  Just
    ( L.append
        header
        ( L.append
            (L.map (\optional -> case optional of Nothing -> "ignored"; Just name -> "bound:" ++ callbackHintTagFor includeWbHints state name) names)
            fields
        )
    )

callbackFresh :: Bool -> [XName] -> Maybe XName -> IR.CoreExpr -> Build String
callbackFresh private captured argument body = case (private, argument, body) of
  (False, Just supplied, IR.CLam _ _ _) -> do
    state <- get
    if closureChainsEnabled state
      then case extensionTail state captured supplied body of
        (final, binder, terminal) ->
          let width = L.length captured; end = L.length final
           in if useClosureChain width (end - width)
                then do
                  symbol <- fresh "@mlf.code."
                  child <- callback final (Just binder) terminal
                  startClosureChain symbol width end child
                  cgPure symbol
                else callbackFreshWith evaluate private captured argument body
      else callbackFreshWith evaluate private captured argument body
  (True, Nothing, _) -> callbackFreshWith evaluateSuspension private captured argument body
  (False, Just _, _) -> callbackFreshBody (continuationClosure 2) private captured argument body
  _ -> callbackFreshWith evaluate private captured argument body

closureChainPolicy :: String
closureChainPolicy = "prepared closure chains"

closureChainsEnabled :: Output -> Bool
closureChainsEnabled state = S.member compareString closureChainPolicy (workers state)

useClosureChain :: Int -> Int -> Bool
useClosureChain _ stages = stages >= 2

-- Each accepted lambda adds just its supplied argument to the child's
-- complete ordered captures. Stop at the first change of layout.
extensionTail :: Output -> [XName] -> XName -> IR.CoreExpr -> ([XName], XName, IR.CoreExpr)
extensionTail state captures argument body = case body of
  IR.CLam next _ inner ->
    let fields = callbackNames state next inner
     in if L.eqList O.eqName fields (L.snoc captures argument)
          then extensionTail state fields next inner
          else (captures, argument, body)
  _ -> (captures, argument, body)

-- A private descriptor is shared by intermediate closures in this chain.
-- The first entry and the terminal callback use their ordinary environments.
startClosureChain :: String -> Int -> Int -> String -> Build ()
startClosureChain symbol width end terminal = do
  descriptor <- fresh "@mlf.curry.layout."
  let encodedWidth = if width == 1 then (-1) else width
      dataRow =
        descriptor
          ++ " = private unnamed_addr constant { ptr, i64 } { ptr "
          ++ terminal
          ++ ", i64 "
          ++ showInt end
          ++ " }, align 16"
  modify
    ( \state ->
        withConstants
          (dataRow : constants state)
          (withWorkers (S.insert compareString "@mlf.closure.chain" (workers state)) state)
    )
  definition
    symbol
    (args2 "ptr %env" "ptr %arg")
    ( result
        ("tail call ptr @mlf.closure.chain(ptr %env, ptr %arg, i64 " ++ showInt encodedWidth ++ ", ptr " ++ descriptor ++ ")")
    )

closureChainDefinition :: (String -> Bool) -> [String]
closureChainDefinition needs =
  if needs "@mlf.closure.chain"
    then
      [ "define private ptr @mlf.closure.chain.next(ptr %env, ptr %arg) {",
        "entry:",
        "  %raw = load i64, ptr %env, align 8",
        "  %size = and i64 %raw, 4294967295",
        "  %width = sub i64 %size, 1",
        "  %slot = getelementptr ptr, ptr %env, i64 %size",
        "  %layout = load ptr, ptr %slot, align 8",
        "  %closure = tail call ptr @mlf.closure.chain(ptr %env, ptr %arg, i64 %width, ptr %layout)",
        "  ret ptr %closure",
        "}",
        "define private ptr @mlf.closure.chain(ptr %parent, ptr %arg, i64 %width, ptr %layout) noinline {",
        "entry:",
        "  %direct1 = icmp slt i64 %width, 0",
        "  %eff = select i1 %direct1, i64 1, i64 %width",
        "  %endptr = getelementptr i8, ptr %layout, i64 8",
        "  %end = load i64, ptr %endptr, align 8",
        "  %count = add i64 %eff, 1",
        "  %last = icmp eq i64 %count, %end",
        "  %extra = add i64 %count, 1",
        "  %slots = select i1 %last, i64 %count, i64 %extra",
        "  %next = call ptr @mlf_env_new(i64 %slots)",
        "  %destination = getelementptr i8, ptr %next, i64 8",
        "  br i1 %direct1, label %copy1, label %env_check",
        "env_check:",
        "  %empty = icmp eq i64 %eff, 0",
        "  br i1 %empty, label %append, label %copy",
        "copy1:",
        "  store ptr %parent, ptr %destination, align 8",
        "  br label %append",
        "copy:",
        "  %source = getelementptr i8, ptr %parent, i64 8",
        "  %bytes = shl i64 %eff, 3",
        "  call void @llvm.memcpy.p0.p0.i64(ptr align 8 %destination, ptr align 8 %source, i64 %bytes, i1 false)",
        "  br label %append",
        "append:",
        "  %slot = getelementptr ptr, ptr %destination, i64 %eff",
        "  store ptr %arg, ptr %slot, align 8",
        "  br i1 %last, label %finish, label %continue",
        "finish:",
        "  %terminal = load ptr, ptr %layout, align 8",
        "  %final = tail call ptr @mlf.closure.inline(ptr %terminal, ptr %next)",
        "  ret ptr %final",
        "continue:",
        "  %descriptor = getelementptr ptr, ptr %destination, i64 %count",
        "  store ptr %layout, ptr %descriptor, align 8",
        "  %partial = tail call ptr @mlf.closure.inline(ptr @mlf.closure.chain.next, ptr %next)",
        "  ret ptr %partial",
        "}"
      ]
    else []

-- Data-driven shared currying (Step 3A-1a, 0 runtime changes, ABI v10):
-- Every align-16 .rodata descriptor { ptr target, ptr terminal, i64 endSlots }
-- stays strictly private to closure env/slot 0 and is ignored by minor/major GC.
-- Even the variable-width steps store captures directly in the closure. With
-- 62 slots plus its two header words it fits the smallest supported 512-byte
-- nursery object limit. Larger arities keep the unrestricted worker wrapper.
sharedCurryOrder :: Output -> XName -> A.WorkerFunction -> Maybe [Int]
sharedCurryOrder state name f =
  if L.not (closureChainsEnabled state)
    || S.member O.compareName name (numericKernels state)
    || workerPadding state (O.nameId name)
    /= 0
    || L.length (A.captures f)
    >= 16
    || L.length (A.captures f)
    + L.length (A.parameters f)
    > 62
    || L.null (A.parameters f)
    then Nothing
    else
      let allNames = L.append (A.captures f) (A.parameters f)
          idxMap = M.fromList O.compareName (L.zip allNames (L.range 0 (L.length allNames - 1)))
       in case L.mapM (\n -> M.lookup O.compareName n idxMap) (A.entryOrder f) of
            Just indices ->
              if L.length indices == IS.size (IS.fromList indices) then Just indices else Nothing
            Nothing -> Nothing

curryOrderKey :: [Int] -> String
curryOrderKey order = if L.null order then "lazy" else L.intercalate "_" (L.map showInt order)

curryDescriptor :: String -> String -> Int -> Build String
curryDescriptor target terminal endSlots = do
  state <- get
  let key = packStringFields ["curry-desc", target, terminal, showInt endSlots]
  case M.lookup compareString key (callbacks state) of
    Just found -> cgPure found
    Nothing -> do
      symbol <- fresh "@mlf.curry.desc."
      let row =
            symbol
              ++ " = private unnamed_addr constant { ptr, ptr, i64 } { ptr "
              ++ target
              ++ ", ptr "
              ++ terminal
              ++ ", i64 "
              ++ showInt endSlots
              ++ " }, align 16"
      modify
        ( \current ->
            withConstants
              (row : constants current)
              (withCallbacks (M.insert compareString key symbol (callbacks current)) current)
        )
      cgPure symbol

sharedCurryStep0 :: Int -> String -> String
sharedCurryStep0 arity termSym =
  if arity <= 1
    then termSym
    else
      if arity == 2
        then "@mlf.curry.step0.2"
        else
          if arity <= compactClosureWidth
            then "@mlf.curry.step0.compact"
            else "@mlf.curry.step0.env"

markSharedCurryWorker :: String -> Build ()
markSharedCurryWorker sym =
  modify (\state -> withWorkers (S.insert compareString sym (workers state)) state)

markSharedCurryStep0 :: Int -> Build ()
markSharedCurryStep0 arity =
  if arity <= 1
    then cgPure ()
    else
      if arity == 2
        then markSharedCurryWorker "@mlf.curry.step0.2"
        else
          if arity <= compactClosureWidth
            then markSharedCurryWorker "@mlf.curry.step0.compact"
            else markSharedCurryWorker "@mlf.curry.step0.env"

sharedCurryCompactStep :: Int -> String
sharedCurryCompactStep k = "@mlf.curry.compact.step." ++ showInt k

sharedCurryTerminal :: Bool -> Int -> [Int] -> Build String
sharedCurryTerminal passNullEnv totalArity order = do
  state <- get
  let oKey = curryOrderKey order
      sym =
        if passNullEnv
          then "@mlf.curry.term.nullenv." ++ showInt totalArity
          else "@mlf.curry.term." ++ showInt totalArity ++ "." ++ oKey
      key = packStringFields ["curry-term", sym]
  case M.lookup compareString key (callbacks state) of
    Just found -> cgPure found
    Nothing -> do
      modify (\current -> withCallbacks (M.insert compareString key sym (callbacks current)) current)
      definition
        sym
        (args2 "ptr %env" "ptr %arg")
        ( do
            if totalArity == 1 && L.not passNullEnv
              then do
                argVal <- if L.null order then cgPure "%arg" else call "@mlf.force" (args1 (pointer "%arg"))
                target <- result "load ptr, ptr %env, align 8"
                result ("tail call ptr " ++ target ++ "(ptr " ++ argVal ++ ")")
              else do
                desc <- loadEnvironment "%env" 0
                saved <- L.mapM (loadEnvironment "%env") (L.range 1 (totalArity - 1))
                let rawRegs = L.snoc saved "%arg"
                    rawRegMap = IM.fromList (L.zip (L.range 0 (totalArity - 1)) rawRegs)
                forcedMap <-
                  L.foldM
                    ( \acc idx ->
                        case IM.lookup idx rawRegMap of
                          Nothing -> failure "LLVM invalid shared curry demand index"
                          Just reg -> do
                            forced <- call "@mlf.force" (args1 (pointer reg))
                            let next = IM.insert idx forced acc
                            seq next (cgPure next)
                    )
                    IM.empty
                    order
                let finalRegs = L.zipWith (\idx reg -> IM.findWithDefault reg idx forcedMap) (L.range 0 (totalArity - 1)) rawRegs
                    argOperands = L.map pointer finalRegs
                    operands = if passNullEnv then "ptr null" : argOperands else argOperands
                target <- result ("load ptr, ptr " ++ desc ++ ", align 8")
                result ("tail call ptr " ++ target ++ "(" ++ L.intercalate ", " operands ++ ")")
        )
      cgPure sym

startCompactCurryWorker :: XName -> Int -> Int -> String -> String -> Build String
startCompactCurryWorker name width arity desc termSym = do
  state <- get
  let key = packStringFields ["compact-curry-entry", showInt (O.nameId name)]
  case M.lookup compareString key (callbacks state) of
    Just found -> cgPure found
    Nothing -> do
      sym <- fresh "@mlf.curry."
      modify (\current -> withCallbacks (M.insert compareString key sym (callbacks current)) current)
      emitCompactCurryEntry sym width arity desc termSym
      cgPure sym

emitCompactCurryEntry :: String -> Int -> Int -> String -> String -> Build ()
emitCompactCurryEntry sym width arity desc termSym = do
  let nextSlots = width + 2
      nextCode = if arity == 2 then termSym else sharedCurryCompactStep nextSlots
  if arity > 2 then markSharedCurryWorker nextCode else cgPure ()
  definition
    sym
    (args2 "ptr %env" "ptr %arg")
    ( do
        capRegs <- loadClosureRegisters width
        let allRegs = desc : L.snoc capRegs "%arg"
        callCompactAllocation (closureCaptureHelper nextSlots) (pointer nextCode : L.map pointer allRegs)
    )

emitSharedCapturedCurry :: Map XName CGBinding -> [XName] -> Int -> Int -> Int -> String -> String -> Build String
emitSharedCapturedCurry scope captures width arity totalArity desc termSym = do
  capVals <- L.mapM (\n -> do binding <- lookupName scope n; bindingOperand binding) captures
  let initSlots = width + 1
  if totalArity <= compactClosureWidth
    then do
      let code = if arity == 1 then termSym else sharedCurryCompactStep initSlots
      if arity > 1 then markSharedCurryWorker code else cgPure ()
      callCompactAllocation (closureCaptureHelper initSlots) (pointer code : pointer desc : L.map pointer capVals)
    else do
      let code = if arity == 1 then termSym else "@mlf.curry.env.step"
      if arity > 1 then markSharedCurryWorker "@mlf.curry.env.step" else cgPure ()
      env <- callCompactAllocation "@mlf.allocate.closure" (args2 (pointer code) (number initSlots))
      storeEnvironment env 0 desc
      L.mapM_ (\(idx, val) -> storeEnvironment env idx val) (L.zip (L.range 1 width) capVals)
      cgPure env

sharedCurryCompactStepDef :: Int -> [String]
sharedCurryCompactStepDef k =
  let nextK = k + 1
      indices = L.range 1 (k - 1)
      loadSlot i =
        [ "  %p" ++ showInt i ++ " = getelementptr inbounds i8, ptr %env, i64 " ++ showInt (8 * (i + 1)),
          "  %v" ++ showInt i ++ " = load ptr, ptr %p" ++ showInt i ++ ", align 8"
        ]
      forwarded = L.map (\i -> "ptr %v" ++ showInt i) indices
      callArgs codeReg = L.intercalate ", " (("ptr " ++ codeReg) : "ptr %desc" : L.snoc forwarded "ptr %arg")
      tailBody =
        if k >= compactClosureWidth - 1
          then
            [ "  %term.p = getelementptr inbounds i8, ptr %desc, i64 8",
              "  %term = load ptr, ptr %term.p, align 8",
              "  %cl = tail call ptr " ++ closureCaptureHelper nextK ++ "(" ++ callArgs "%term" ++ ")",
              "  ret ptr %cl",
              "}"
            ]
          else
            [ "  %end.p = getelementptr inbounds i8, ptr %desc, i64 16",
              "  %end = load i64, ptr %end.p, align 8",
              "  %last = icmp eq i64 " ++ showInt nextK ++ ", %end",
              "  %term.p = getelementptr inbounds i8, ptr %desc, i64 8",
              "  %term = load ptr, ptr %term.p, align 8",
              "  %next = select i1 %last, ptr %term, ptr " ++ sharedCurryCompactStep nextK,
              "  %cl = tail call ptr " ++ closureCaptureHelper nextK ++ "(" ++ callArgs "%next" ++ ")",
              "  ret ptr %cl",
              "}"
            ]
   in L.concat
        [ [ "define private ptr " ++ sharedCurryCompactStep k ++ "(ptr %env, ptr %arg) noinline {",
            "entry:",
            "  %p0 = getelementptr inbounds i8, ptr %env, i64 8",
            "  %desc = load ptr, ptr %p0, align 8"
          ],
          L.concatMap loadSlot indices,
          tailBody
        ]

sharedCurryDefinitions :: Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> Bool -> [String]
sharedCurryDefinitions s02 s0c s0e c2 c3 c4 c5 c6 envStep =
  L.concat
    [ if s02
        then
          [ "define private ptr @mlf.curry.step0.2(ptr %env, ptr %arg) noinline {",
            "entry:",
            "  %term.p = getelementptr inbounds i8, ptr %env, i64 8",
            "  %term = load ptr, ptr %term.p, align 8",
            "  %cl = tail call ptr @mlf.closure.capture.2(ptr %term, ptr %env, ptr %arg)",
            "  ret ptr %cl",
            "}"
          ]
        else [],
      if s0c
        then
          [ "define private ptr @mlf.curry.step0.compact(ptr %env, ptr %arg) noinline {",
            "entry:",
            "  %cl = tail call ptr @mlf.closure.capture.2(ptr @mlf.curry.compact.step.2, ptr %env, ptr %arg)",
            "  ret ptr %cl",
            "}"
          ]
        else [],
      if s0e
        then
          [ "define private ptr @mlf.curry.step0.env(ptr %env, ptr %arg) noinline {",
            "entry:",
            "  %cl = tail call ptr @mlf.closure.capture.2(ptr @mlf.curry.env.step, ptr %env, ptr %arg)",
            "  ret ptr %cl",
            "}"
          ]
        else [],
      if c2 then sharedCurryCompactStepDef 2 else [],
      if c3 then sharedCurryCompactStepDef 3 else [],
      if c4 then sharedCurryCompactStepDef 4 else [],
      if c5 then sharedCurryCompactStepDef 5 else [],
      if c6 then sharedCurryCompactStepDef 6 else [],
      if envStep
        then
          [ "define private ptr @mlf.curry.env.step(ptr %env, ptr %arg) noinline {",
            "entry:",
            "  %header = getelementptr inbounds i8, ptr %env, i64 -8",
            "  %raw = load i64, ptr %header, align 8",
            "  %aux = lshr i64 %raw, 16",
            "  %size = and i64 %aux, 65535",
            "  %desc.p = getelementptr inbounds i8, ptr %env, i64 8",
            "  %desc = load ptr, ptr %desc.p, align 8",
            "  %end.p = getelementptr inbounds i8, ptr %desc, i64 16",
            "  %end = load i64, ptr %end.p, align 8",
            "  %count = add i64 %size, 1",
            "  %last = icmp eq i64 %count, %end",
            "  %term.p = getelementptr inbounds i8, ptr %desc, i64 8",
            "  %term = load ptr, ptr %term.p, align 8",
            "  %code = select i1 %last, ptr %term, ptr @mlf.curry.env.step",
            "  %next = call ptr @mlf.allocate.closure(ptr %code, i64 %count)",
            "  %dst = getelementptr inbounds i8, ptr %next, i64 8",
            "  %bytes = shl i64 %size, 3",
            "  call void @llvm.memcpy.p0.p0.i64(ptr align 8 %dst, ptr align 8 %desc.p, i64 %bytes, i1 false)",
            "  %slot = getelementptr ptr, ptr %dst, i64 %size",
            "  store ptr %arg, ptr %slot, align 8",
            "  ret ptr %next",
            "}"
          ]
        else []
    ]

multiDescriptorNamed :: String -> Int -> String -> Build String
multiDescriptorNamed name arity enter = do
  let constant =
        name
          ++ " = private unnamed_addr constant { i64, ptr } { i64 "
          ++ showInt arity
          ++ ", ptr "
          ++ enter
          ++ " }, align 8"
  modify (\state -> withConstants (constant : constants state) state)
  cgPure name

-- A descriptor may enter only the ordinary boxed worker already selected by
-- its unary wrapper. Win64 tail-jumps hold whenever outgoing == incoming
-- (width == 1 via musttail) or outgoing <= 4 register arguments (width == 0
-- or width == 2, arity == 2 via tail call).
multiWorkerAvailable :: Output -> XName -> A.WorkerFunction -> Bool
multiWorkerAvailable state name f =
  let arity = L.length (A.parameters f)
      captures = A.captures f
      width = L.length captures
   in closureChainsEnabled state
        && arity
        >= 2
        && arity
        <= 4
        && (width <= 1 || width + arity <= 4)
        && 2
        * width
        + L.length (A.entryOrder f)
        <= 6
        && workerPadding state (O.nameId name)
        == 0
        && L.not (S.member O.compareName name (numericKernels state))
        && S.member compareString (canonicalWorkerSymbol state name) (workers state)

workerMultiDesc :: XName -> A.WorkerFunction -> Build String
workerMultiDesc name f = do
  state <- get
  let key = packStringFields ["multi-worker", showInt (O.nameId name)]
  case M.lookup compareString key (callbacks state) of
    Just found -> cgPure found
    Nothing -> do
      descName <- fresh "@mlf.multi.desc."
      modify
        ( \current ->
            withCallbacks
              (M.insert compareString key descName (callbacks current))
              current
        )
      let params = A.parameters f
          arity = L.length params
          target = canonicalWorkerSymbol state name
      -- A single-capture all-lazy worker already matches MlfMultiCode{2,3,4}
      -- (ptr %env, ptr %a0, ...) directly with zero trampoline.
      if L.length (A.captures f) == 1 && L.null (A.entryOrder f)
        then multiDescriptorNamed descName arity target
        else do
          enter <- fresh "@mlf.multi."
          let paramRegs = L.map (\i -> "%a" ++ showInt i) (L.range 0 (arity - 1))
              formals = "ptr %env" : L.map pointer paramRegs
          definition
            enter
            formals
            ( do
                saved <- readClosureEnvironment False (A.captures f)
                let scope =
                      L.foldl
                        ( \acc entry -> case entry of
                            (p, reg) -> M.insert O.compareName p (CGBinding reg False) acc
                        )
                        saved
                        (L.zip params paramRegs)
                prepared <- workerArguments scope f (L.map IR.CVar params)
                let operands = L.map pointer (L.append (L.fst prepared) (L.snd prepared))
                -- One capture replaces %env in the worker's all-pointer signature.
                -- Zero captures or (width=2, arity=2) pass at most 4 register args on Win64.
                if L.length (A.captures f) == 1
                  then mustTailPointer target operands
                  else result ("tail call ptr " ++ target ++ "(" ++ L.intercalate ", " operands ++ ")")
            )
          multiDescriptorNamed descName arity enter

peelMultiLambda :: [XName] -> IR.CoreExpr -> ([XName], IR.CoreExpr)
peelMultiLambda acc expression = case expression of
  IR.CLam param _ rest -> peelMultiLambda (param : acc) rest
  _ -> (L.reverse acc, expression)

distinctNames :: [XName] -> Bool
distinctNames names = S.size (S.fromList O.compareName names) == L.length names

loadClosureRegisters :: Int -> Build [String]
loadClosureRegisters count = case count of
  0 -> cgPure []
  1 -> cgPure ["%env"]
  _ -> L.mapM (loadEnvironment "%env") (L.range 0 (count - 1))

multiLambdaEntry :: String -> Int -> Int -> Build String
multiLambdaEntry bodySym capCount remArity =
  if capCount == 1
    then do
      descName <- fresh "@mlf.multi.desc."
      multiDescriptorNamed descName remArity bodySym
    else do
      enter <- fresh "@mlf.multi."
      let argRegs = L.map (\i -> "%a" ++ showInt i) (L.range 0 (remArity - 1))
          formals = "ptr %env" : L.map pointer argRegs
      definition
        enter
        formals
        ( do
            capRegs <- loadClosureRegisters capCount
            let operands = L.map pointer (L.append capRegs argRegs)
            result ("tail call ptr " ++ bodySym ++ "(" ++ L.intercalate ", " operands ++ ")")
        )
      descName <- fresh "@mlf.multi.desc."
      multiDescriptorNamed descName remArity enter

multiLambdaPair :: [XName] -> [XName] -> XName -> IR.CoreExpr -> IR.CoreExpr -> Build (String, String, String)
multiLambdaPair captures params firstParam firstBody inner = do
  state <- get
  let key = callbackKey state False captures (Just firstParam) firstBody
      buildPair = do
        bodySym <- fresh "@mlf.code."
        let width = L.length captures
            arity = L.length params
        if width == 0
          then do
            let argRegs = L.map (\i -> "%a" ++ showInt i) (L.range 0 (arity - 1))
                bodyScope =
                  M.fromList
                    O.compareName
                    (L.zipWith (\v reg -> (v, CGBinding reg False)) params argRegs)
            definitionBody bodySym ("ptr %env" : L.map pointer argRegs) (continuationClosure (arity + 1) bodyScope inner)
            termSym <- sharedCurryTerminal True arity []
            curryDesc <- curryDescriptor bodySym termSym arity
            let code0 = sharedCurryStep0 arity termSym
            markSharedCurryStep0 arity
            descName <- fresh "@mlf.multi.desc."
            desc0 <- multiDescriptorNamed descName arity bodySym
            cgPure (code0, curryDesc, desc0)
          else do
            let allNames = L.append captures params
                allRegs = L.map (\i -> "%a" ++ showInt i) (L.range 0 (L.length allNames - 1))
                bodyScope =
                  M.fromList
                    O.compareName
                    (L.zipWith (\v reg -> (v, CGBinding reg False)) allNames allRegs)
            definitionBody bodySym (L.map pointer allRegs) (continuationClosure (width + arity) bodyScope inner)
            termSym <- sharedCurryTerminal False (width + arity) []
            curryDesc <- curryDescriptor bodySym termSym (width + arity)
            code0 <- fresh "@mlf.code."
            emitCompactCurryEntry code0 width arity curryDesc termSym
            desc0 <- multiLambdaEntry bodySym width arity
            cgPure (code0, "", desc0)
  case key of
    Just fields ->
      let codeKey = packStringFields ("multi-abs-code" : fields)
          envKey = packStringFields ("multi-abs-env" : fields)
          descKey = packStringFields ("multi-abs-desc" : fields)
       in case (M.lookup compareString codeKey (callbacks state), M.lookup compareString envKey (callbacks state), M.lookup compareString descKey (callbacks state)) of
            (Just code0, Just env0, Just desc0) -> cgPure (code0, env0, desc0)
            _ -> do
              triple <- buildPair
              case triple of
                (code0, env0, desc0) -> do
                  modify
                    ( \current ->
                        withCallbacks
                          ( M.insert
                              compareString
                              codeKey
                              code0
                              ( M.insert
                                  compareString
                                  envKey
                                  env0
                                  (M.insert compareString descKey desc0 (callbacks current))
                              )
                          )
                          current
                    )
                  cgPure triple
    Nothing -> buildPair

clearSlotsIntrinsic :: String
clearSlotsIntrinsic = "@llvm.memset.p0.i64"

clearPrivateSlots :: Int -> Build ()
clearPrivateSlots count =
  if count < 8
    then L.mapM_ (\index -> storeEnvironment "%env" index "null") (L.range 0 (count - 1))
    else do
      -- Slot zero follows the count word. Clear precisely the pointer array
      -- after its last load, before any user code or allocation can run.
      modify (\state -> withWorkers (S.insert compareString clearSlotsIntrinsic (workers state)) state)
      first <- environmentSlot "%env" 0
      emit
        ( "  call void "
            ++ clearSlotsIntrinsic
            ++ "(ptr align 8 "
            ++ first
            ++ ", i8 0, i64 "
            ++ showInt (count * 8)
            ++ ", i1 false)"
        )

-- Discover forwarding at its actual code generation point. An unforwarded
-- private frame uses the ordinary compact allocation and eager root clear.
optionalFrameCallback captures body = do
  before <- get
  let build = do
        name <- fresh "@mlf.code."
        definition
          name
          (args2 "ptr %env" "ptr %arg")
          ( do
              scope <- readCallbackEnvironment True captures
              value <- evaluateSuspension scope body
              forwarded <- gets forwardedFrame
              if forwarded
                then modify (\state -> withWorkers (S.insert compareString (name ++ ".forwards.frame") (workers state)) state)
                else do
                  clearIncomingFrame (L.length captures)
                  modify (\state -> withWorkers (S.insert compareString clearSlotsIntrinsic (workers state)) state)
              cgPure value
          )
        cgPure name
  case callbackKey before True captures Nothing body of
    Nothing -> build
    Just fields ->
      let key = packStringFields ("optional-frame" : fields)
       in case M.lookup compareString key (callbacks before) of
            Just found -> cgPure found
            Nothing -> do
              found <- build
              modify (\current -> withCallbacks (M.insert compareString key found (callbacks current)) current)
              cgPure found

returnValue generate scope body = do
  value <- generate scope body
  retTyped "ptr" value

callbackFreshWith generate = callbackFreshBody (returnValue generate)

callbackFreshBody finish private captures argument body =
  do
    name <- fresh "@mlf.code."
    definitionBody
      name
      (args2 "ptr %env" "ptr %arg")
      ( do
          -- A single-entry thunk or single-capture closure receives its one
          -- capture directly in %env without an MlfEnv allocation.
          scope <- case (private, captures, argument) of
            (True, [only], Nothing) -> cgPure (M.insert O.compareName only (CGBinding "%env" False) M.empty)
            (False, [only], Just _) -> cgPure (M.insert O.compareName only (CGBinding "%env" False) M.empty)
            _ -> do
              incoming <- readCallbackEnvironment (L.not private) captures
              if private then clearPrivateSlots (L.length captures) else cgPure ()
              cgPure incoming
          let local =
                case argument of
                  Nothing -> scope
                  Just n -> M.insert O.compareName n (CGBinding "%arg" False) scope
          finish local body
      )
    cgPure name

-- =========================================================================
-- Pillar 3 M2/M2.5 Unified Worker-Wrapper / Unboxed Double / Unboxed Prod / CPR
-- Lowering (replaces legacy Result.hs & LazyProducer.hs; supports CoreExpr
-- join points with private @mlf.result.<id> workers while
-- keeping exportIds 100% ABI v9 boxed @_w_<slot>).
-- =========================================================================
wwSymbol :: XName -> String
wwSymbol name = "@mlf.result." ++ showInt (O.nameId name)

isLiveProdField :: (Int, D.FieldDemand, IR.RuntimeRep) -> Bool
isLiveProdField (_, fd, _) =
  case fd of
    D.FAbs -> False
    _ -> True

isFieldStrictDemand :: D.FieldDemand -> Bool
isFieldStrictDemand fd =
  case fd of
    D.FStrict -> True
    _ -> False

isFieldCprWhnf :: D.FieldCpr -> Bool
isFieldCprWhnf fc =
  case fc of
    D.CprWhnf -> True
    _ -> False

paramLoweringIndex :: WW.ParamLowering -> Int
paramLoweringIndex pl =
  case pl of
    WW.ParamBoxedLazy idx _ -> idx
    WW.ParamBoxedStrict idx _ -> idx
    WW.ParamUnboxedDouble idx _ -> idx
    WW.ParamUnboxedProd idx _ _ _ -> idx
    WW.ParamAbsent idx _ -> idx

hasWWSpecialization :: Output -> XName -> Bool
hasWWSpecialization state name =
  case WW.lookupWorkerSpec (workerWrapperPlan state) name of
    Just spec -> WW.isUnboxedWorker spec || WW.hasCprReturn spec
    Nothing -> False

-- Direct non-case callers route through @mlf.result.<id> for ReturnDouble or
-- unboxed-parameter ReturnBoxed workers. Pure CPR (ReturnProd2/ReturnSum1)
-- stays case-driven so zero-CPR callers never emit dead @mlf.result.* code.
lookupDirectWWSpec :: Output -> XName -> Maybe WW.WorkerSpec
lookupDirectWWSpec state name =
  case WW.lookupWorkerSpec (workerWrapperPlan state) name of
    Just spec ->
      case WW.wsReturn spec of
        WW.ReturnDouble -> Just spec
        WW.ReturnBoxed -> if WW.isUnboxedWorker spec then Just spec else Nothing
        _ -> Nothing
    Nothing -> Nothing

isDirectWWEntry :: Output -> XName -> Bool
isDirectWWEntry state name = L.isJust (lookupDirectWWSpec state name)

lookupCprWWSpec :: Output -> XName -> Maybe WW.WorkerSpec
lookupCprWWSpec state name =
  case WW.lookupWorkerSpec (workerWrapperPlan state) name of
    Just spec ->
      case WW.wsReturn spec of
        WW.ReturnProd2 _ _ -> Just spec
        WW.ReturnSum1 _ -> Just spec
        _ -> Nothing
    Nothing -> Nothing

wwFormalParams :: A.WorkerFunction -> WW.WorkerSpec -> [(String, String)]
wwFormalParams f spec =
  let caps = L.map (\i -> ("ptr", "%c" ++ showInt i)) (L.range 0 (L.length (A.captures f) - 1))
      lowerOne pl =
        case pl of
          WW.ParamBoxedLazy idx _ -> [("ptr", "%p" ++ showInt idx)]
          WW.ParamBoxedStrict idx _ -> [("ptr", "%p" ++ showInt idx)]
          WW.ParamUnboxedDouble idx _ -> [("double", "%d" ++ showInt idx)]
          WW.ParamUnboxedProd idx _ _ fields ->
            L.map
              ( \(fIdx, _, fRep) ->
                  (Core.coreRepLlvmType fRep, "%p" ++ showInt idx ++ ".f" ++ showInt fIdx)
              )
              (L.filter isLiveProdField fields)
          WW.ParamAbsent _ _ -> []
   in L.append caps (L.concatMap lowerOne (WW.wsParams spec))

wwInitialScope :: A.WorkerFunction -> WW.WorkerSpec -> Map XName CGBinding
wwInitialScope f spec =
  let forcedCapSet =
        IS.fromList
          (L.mapMaybe (\st -> case st of D.ForceCapture idx -> Just idx; _ -> Nothing) (WW.wsEvalOrder spec))
      capScope =
        M.fromList
          O.compareName
          ( L.zipWith
              (\c i -> (c, CGWorkerArgument ("%c" ++ showInt i) (IS.member i forcedCapSet)))
              (A.captures f)
              (L.range 0 (L.length (A.captures f) - 1))
          )
      bindOne acc pl =
        case pl of
          WW.ParamBoxedLazy idx pName ->
            M.insert O.compareName pName (CGWorkerArgument ("%p" ++ showInt idx) False) acc
          WW.ParamBoxedStrict idx pName ->
            M.insert O.compareName pName (CGWorkerArgument ("%p" ++ showInt idx) True) acc
          WW.ParamUnboxedDouble idx pName ->
            M.insert O.compareName pName (CGUnboxedDouble ("%d" ++ showInt idx)) acc
          WW.ParamUnboxedProd idx pName ctor fields ->
            let live = L.filter isLiveProdField fields
                fieldMap =
                  IM.fromList
                    ( L.map
                        ( \(fIdx, fDem, fRep) ->
                            let reg = "%p" ++ showInt idx ++ ".f" ++ showInt fIdx
                             in ( fIdx,
                                  case fRep of
                                    IR.RepDouble -> CGUnboxedDouble reg
                                    IR.RepInt -> CGUnboxedInt reg
                                    IR.RepPtr -> CGWorkerArgument reg (isFieldStrictDemand fDem)
                                    IR.RepBool -> CGWorkerArgument reg (isFieldStrictDemand fDem)
                                )
                        )
                        live
                    )
             in M.insert O.compareName pName (CGUnboxedProd ctor fieldMap) acc
          WW.ParamAbsent _ _ -> acc
   in L.foldlStrict bindOne capScope (WW.wsParams spec)

isUnboxedVarBinding :: Map XName CGBinding -> XName -> Bool
isUnboxedVarBinding scope name =
  case M.lookup O.compareName name scope of
    Just (CGUnboxedDouble _) -> True
    Just (CGUnboxedInt _) -> True
    Just (CGUnboxedProd _ _) -> True
    _ -> False

coerceFieldBinding :: D.FieldDemand -> IR.RuntimeRep -> CGBinding -> Build CGBinding
coerceFieldBinding fDem fRep binding =
  case fRep of
    IR.RepDouble ->
      case binding of
        CGUnboxedDouble _ -> cgPure binding
        _ -> do p <- forceBinding binding; d <- unboxDoublePtr p; cgPure (CGUnboxedDouble d)
    IR.RepInt ->
      case binding of
        CGUnboxedInt _ -> cgPure binding
        _ -> do p <- forceBinding binding; i <- unboxInt64Ptr p; cgPure (CGUnboxedInt i)
    _ ->
      if isFieldStrictDemand fDem
        then do
          p <- forceBinding binding
          cgPure (CGBinding p True)
        else cgPure binding

evalProdFieldByRep :: Map XName CGBinding -> IR.RuntimeRep -> IR.CoreExpr -> Build CGBinding
evalProdFieldByRep scope fRep cArg =
  case fRep of
    IR.RepDouble -> do d <- evaluateDouble scope cArg; cgPure (CGUnboxedDouble d)
    IR.RepInt -> do p <- evaluate scope cArg; i <- unboxInt64Ptr p; cgPure (CGUnboxedInt i)
    _ -> do p <- evaluate scope cArg; cgPure (CGBinding p True)

-- Strictly preserve 3-phase product field evaluation semantics:
--   Phase 1: declared strict (`!`) constructor fields left-to-right (including FAbs);
--   Phase 2: consumer-demanded lazy fields in exact `fieldOrder`;
--   Phase 3: remaining live FLazy fields suspended via `thunk`.
unpackProdFieldsFromArgs ::
  Map XName CGBinding ->
  [(Int, D.FieldDemand, IR.RuntimeRep)] ->
  [Int] ->
  [Bool] ->
  [IR.CoreExpr] ->
  Build (IntMap CGBinding)
unpackProdFieldsFromArgs scope fields fieldOrder strictBits cArgs =
  let liveFields = L.filter isLiveProdField fields
      liveSpec =
        IM.fromList
          (L.map (\(fIdx, fDem, fRep) -> (fIdx, (fDem, fRep))) liveFields)
      indexed = L.zip (L.range 0 (L.length cArgs - 1)) (L.zip strictBits cArgs)
      argByIdx = IM.fromList indexed
      phase1 acc (fIdx, (isStrict, cArg)) =
        if L.not isStrict
          then cgPure acc
          else case IM.lookup fIdx liveSpec of
            Nothing -> do _ <- evaluate scope cArg; cgPure acc
            Just (_, fRep) -> do
              b <- evalProdFieldByRep scope fRep cArg
              cgPure (IM.insert fIdx b acc)
      phase2 acc fIdx =
        if IM.member fIdx acc
          then cgPure acc
          else case IM.lookup fIdx argByIdx of
            Nothing -> cgPure acc
            Just (_, cArg) ->
              case IM.lookup fIdx liveSpec of
                Nothing -> do _ <- evaluate scope cArg; cgPure acc
                Just (_, fRep) -> do
                  b <- evalProdFieldByRep scope fRep cArg
                  cgPure (IM.insert fIdx b acc)
      phase3 acc (fIdx, fDem, fRep) =
        if IM.member fIdx acc
          then cgPure acc
          else case IM.lookup fIdx argByIdx of
            Nothing -> cgPure acc
            Just (_, cArg) ->
              case fRep of
                IR.RepDouble -> do
                  b <- evalProdFieldByRep scope fRep cArg
                  cgPure (IM.insert fIdx b acc)
                IR.RepInt -> do
                  b <- evalProdFieldByRep scope fRep cArg
                  cgPure (IM.insert fIdx b acc)
                _ ->
                  if isFieldStrictDemand fDem
                    then do
                      p <- evaluate scope cArg
                      cgPure (IM.insert fIdx (CGBinding p True) acc)
                    else do
                      p <- thunk scope cArg
                      cgPure (IM.insert fIdx (CGBinding p False) acc)
   in do
        m1 <- L.foldM phase1 IM.empty indexed
        m2 <- L.foldM phase2 m1 fieldOrder
        L.foldM phase3 m2 liveFields

coerceUnpackedFieldMap ::
  [(Int, D.FieldDemand, IR.RuntimeRep)] ->
  [Int] ->
  IntMap CGBinding ->
  Build (IntMap CGBinding)
coerceUnpackedFieldMap fields fieldOrder rawMap =
  let liveFields = L.filter isLiveProdField fields
      liveSpec =
        IM.fromList
          (L.map (\(fIdx, fDem, fRep) -> (fIdx, (fDem, fRep))) liveFields)
      coerceOne forced acc fIdx =
        if IS.member fIdx forced
          then cgPure (forced, acc)
          else case IM.lookup fIdx liveSpec of
            Nothing -> cgPure (forced, acc)
            Just (fDem, fRep) ->
              case IM.lookup fIdx acc of
                Nothing -> cgPure (forced, acc)
                Just b -> do
                  b' <- coerceFieldBinding fDem fRep b
                  cgPure (IS.insert fIdx forced, IM.insert fIdx b' acc)
   in do
        (done1, map1) <- L.foldM (\(forced, acc) fIdx -> coerceOne forced acc fIdx) (IS.empty, rawMap) fieldOrder
        (_, map2) <- L.foldM (\(forced, acc) (fIdx, _, _) -> coerceOne forced acc fIdx) (done1, map1) liveFields
        cgPure map2

unpackProdFromHeapVal ::
  String ->
  [(Int, D.FieldDemand, IR.RuntimeRep)] ->
  [Int] ->
  String ->
  Build (IntMap CGBinding)
unpackProdFromHeapVal ctor fields fieldOrder val = do
  state <- get
  (_, arity) <- lookupConstructor ctor
  let baseOffset = if arity <= 255 then 8 else 16
      ctorFlags = M.findWithDefault compareString [] ctor (constructorFacts state)
      live = L.filter isLiveProdField fields
      loadOne acc (fIdx, _, _) = do
        raw <- loadWhnfAt "ptr" val (baseOffset + 8 * fIdx)
        let knownStrict = L.fromMaybe False (L.at fIdx ctorFlags)
        cgPure (IM.insert fIdx (CGBinding raw knownStrict) acc)
  rawMap <- L.foldM loadOne IM.empty live
  coerceUnpackedFieldMap fields fieldOrder rawMap

unpackProdArg ::
  Map XName CGBinding ->
  String ->
  [(Int, D.FieldDemand, IR.RuntimeRep)] ->
  [Int] ->
  IR.CoreExpr ->
  Build (IntMap CGBinding)
unpackProdArg scope ctor fields fieldOrder arg = do
  state <- get
  let fromHeap = do
        val <- evaluate scope arg
        unpackProdFromHeapVal ctor fields fieldOrder val
  case arg of
    IR.CVar v ->
      case M.lookup O.compareName v scope of
        Just (CGUnboxedProd ctor' existingMap) ->
          if eqString ctor ctor'
            then do
              rawMap <-
                L.foldM
                  ( \acc (fIdx, _, _) ->
                      case IM.lookup fIdx existingMap of
                        Nothing -> failure ("LLVM unpacked product " ++ (ctor ++ " missing live field"))
                        Just b -> cgPure (IM.insert fIdx b acc)
                  )
                  IM.empty
                  (L.filter isLiveProdField fields)
              coerceUnpackedFieldMap fields fieldOrder rawMap
            else fromHeap
        _ -> fromHeap
    IR.CLet n _ rhs body ->
      let fs = functions state
       in if M.member O.compareName n fs
            then unpackProdArg scope ctor fields fieldOrder body
            else emitDemandedLet Nothing fs scope n rhs body (\_ s b -> unpackProdArg s ctor fields fieldOrder b)
    IR.CCase _ _ _ _ ->
      case IR.isSeqCore arg of
        Just (first, next) ->
          case first of
            IR.CVar x ->
              if isUnboxedVarBinding scope x
                then unpackProdArg scope ctor fields fieldOrder next
                else do
                  v <- evaluate scope first
                  scope' <- markForcedExpr first v scope
                  unpackProdArg scope' ctor fields fieldOrder next
            _ -> do
              v <- evaluate scope first
              scope' <- markForcedExpr first v scope
              unpackProdArg scope' ctor fields fieldOrder next
        Nothing -> fromHeap
    _ ->
      case WW.matchStrictWrapper (strictWrappers state) arg of
        Just (WW.StrictCtorCall ctor' strictBits cArgs) ->
          if eqString ctor ctor' && L.length strictBits == L.length cArgs
            then unpackProdFieldsFromArgs scope fields fieldOrder strictBits cArgs
            else fromHeap
        Nothing ->
          case O.applications arg of
            (IR.CPrim PSeq, [first, next]) ->
              case first of
                IR.CVar x ->
                  if isUnboxedVarBinding scope x
                    then unpackProdArg scope ctor fields fieldOrder next
                    else do
                      v <- evaluate scope first
                      scope' <- markForcedExpr first v scope
                      unpackProdArg scope' ctor fields fieldOrder next
                _ -> do
                  v <- evaluate scope first
                  scope' <- markForcedExpr first v scope
                  unpackProdArg scope' ctor fields fieldOrder next
            (IR.CCon ctor', cArgs) ->
              if eqString ctor ctor'
                then do
                  (_, arity) <- lookupConstructor ctor'
                  if L.length cArgs == arity
                    then unpackProdFieldsFromArgs scope fields fieldOrder (L.replicate arity False) cArgs
                    else fromHeap
                else fromHeap
            _ -> fromHeap

emitUnpackedProdOperands :: [(Int, D.FieldDemand, IR.RuntimeRep)] -> IntMap CGBinding -> Build [String]
emitUnpackedProdOperands fields fMap =
  L.mapM
    ( \(fIdx, fDem, fRep) ->
        case IM.lookup fIdx fMap of
          Nothing -> failure "LLVM missing unpacked product field at call site"
          Just b ->
            case fRep of
              IR.RepDouble ->
                case b of
                  CGUnboxedDouble d -> cgPure (floatingArg d)
                  _ -> do p <- forceBinding b; d <- unboxDoublePtr p; cgPure (floatingArg d)
              IR.RepInt ->
                case b of
                  CGUnboxedInt i -> cgPure ("i64 " ++ i)
                  _ -> do p <- forceBinding b; i <- unboxInt64Ptr p; cgPure ("i64 " ++ i)
              _ ->
                if isFieldStrictDemand fDem
                  then do
                    p <- forceBinding b
                    cgPure (pointer p)
                  else do
                    p <- bindingOperand b
                    cgPure (pointer p)
    )
    (L.filter isLiveProdField fields)

prepareWWArguments ::
  Map XName CGBinding ->
  A.WorkerFunction ->
  WW.WorkerSpec ->
  [IR.CoreExpr] ->
  Build [String]
prepareWWArguments scope f spec args = do
  let paramMap = IM.fromList (L.zip (L.range 0 (L.length args - 1)) args)
      specByIdx = IM.fromList (L.map (\pl -> (paramLoweringIndex pl, pl)) (WW.wsParams spec))
      capByIdx = IM.fromList (L.zip (L.range 0 (L.length (A.captures f) - 1)) (A.captures f))
      runStep (fCaps, pParams) step =
        case step of
          D.ForceCapture cIdx ->
            case IM.lookup cIdx capByIdx of
              Nothing -> cgPure (fCaps, pParams)
              Just capName -> do
                b <- lookupName scope capName
                v <- forceBinding b
                cgPure (M.insert O.compareName capName v fCaps, pParams)
          D.ForceParam idx ->
            case IM.lookup idx paramMap of
              Nothing -> cgPure (fCaps, pParams)
              Just arg ->
                case IM.lookup idx specByIdx of
                  Just (WW.ParamUnboxedDouble _ _) -> do
                    d <- evaluateDouble scope arg
                    cgPure (fCaps, IM.insert idx (CGUnboxedDouble d) pParams)
                  Just (WW.ParamUnboxedProd _ _ ctor fields) -> do
                    fMap <- unpackProdArg scope ctor fields [] arg
                    cgPure (fCaps, IM.insert idx (CGUnboxedProd ctor fMap) pParams)
                  _ -> do
                    v <- evaluate scope arg
                    cgPure (fCaps, IM.insert idx (CGBinding v True) pParams)
          D.UnpackParam idx _ _ fieldOrder ->
            case IM.lookup idx paramMap of
              Nothing -> cgPure (fCaps, pParams)
              Just arg ->
                case IM.lookup idx specByIdx of
                  Just (WW.ParamUnboxedProd _ _ ctor fields) -> do
                    fMap <- unpackProdArg scope ctor fields fieldOrder arg
                    cgPure (fCaps, IM.insert idx (CGUnboxedProd ctor fMap) pParams)
                  _ -> do
                    v <- evaluate scope arg
                    cgPure (fCaps, IM.insert idx (CGBinding v True) pParams)
  (forcedCaps, preparedParams) <- L.foldM runStep (M.empty, IM.empty) (WW.wsEvalOrder spec)
  capOps <-
    L.mapM
      ( \capName ->
          case M.lookup O.compareName capName forcedCaps of
            Just v -> cgPure (pointer v)
            Nothing -> do
              b <- lookupName scope capName
              v <- bindingOperand b
              cgPure (pointer v)
      )
      (A.captures f)
  let emitParam pl =
        case pl of
          WW.ParamAbsent _ _ -> cgPure []
          WW.ParamBoxedLazy idx _ ->
            case IM.lookup idx preparedParams of
              Just b -> do v <- bindingOperand b; cgPure [pointer v]
              Nothing ->
                case IM.lookup idx paramMap of
                  Nothing -> failure "LLVM missing WW lazy parameter"
                  Just arg -> do v <- thunk scope arg; cgPure [pointer v]
          WW.ParamBoxedStrict idx _ ->
            case IM.lookup idx preparedParams of
              Just b -> do v <- forceBinding b; cgPure [pointer v]
              Nothing ->
                case IM.lookup idx paramMap of
                  Nothing -> failure "LLVM missing WW strict parameter"
                  Just arg -> do v <- evaluate scope arg; cgPure [pointer v]
          WW.ParamUnboxedDouble idx _ ->
            case IM.lookup idx preparedParams of
              Just (CGUnboxedDouble d) -> cgPure [floatingArg d]
              Just b -> do p <- forceBinding b; d <- unboxDoublePtr p; cgPure [floatingArg d]
              Nothing ->
                case IM.lookup idx paramMap of
                  Nothing -> failure "LLVM missing WW double parameter"
                  Just arg -> do d <- evaluateDouble scope arg; cgPure [floatingArg d]
          WW.ParamUnboxedProd idx _ ctor fields -> do
            fMap <- case IM.lookup idx preparedParams of
              Just (CGUnboxedProd _ m) -> cgPure m
              _ ->
                case IM.lookup idx paramMap of
                  Nothing -> failure "LLVM missing WW product parameter"
                  Just arg -> unpackProdArg scope ctor fields [] arg
            emitUnpackedProdOperands fields fMap
  paramOps <- L.mapM emitParam (WW.wsParams spec)
  cgPure (L.append capOps (L.concat paramOps))

wwWorker :: XName -> A.WorkerFunction -> WW.WorkerSpec -> Build String
wwWorker name f spec = do
  let symbol = wwSymbol name
  seen <- gets (\state -> S.member compareString symbol (workers state))
  if seen
    then cgPure ()
    else do
      -- Mark before emitting body so recursive $w calls target this ABI directly.
      modify (\state -> withWorkers (S.insert compareString symbol (workers state)) state)
      let retTy = WW.cprLlvmType (WW.wsReturn spec)
          formalPairs = wwFormalParams f spec
          paramTypes = L.map L.fst formalPairs
          formals = L.map (\(ty, reg) -> typedOperand ty reg) formalPairs
          scope = wwInitialScope f spec
          callerSig = (retTy, paramTypes)
      definitionBodyTyped
        retTy
        symbol
        formals
        ( case WW.wsReturn spec of
            WW.ReturnBoxed -> finishWWBoxed callerSig scope (A.functionBody f)
            WW.ReturnDouble -> finishDouble (Just callerSig) (retTyped "double") scope (A.functionBody f)
            retShape -> finishCpr callerSig retShape scope (A.functionBody f)
        )
  cgPure symbol

invokeWW :: Map XName CGBinding -> XName -> A.WorkerFunction -> WW.WorkerSpec -> [IR.CoreExpr] -> Build String
invokeWW scope name f spec args = do
  symbol <- wwWorker name f spec
  operands <- prepareWWArguments scope f spec args
  callTyped (WW.cprLlvmType (WW.wsReturn spec)) symbol operands

invokeWWTail ::
  (String, [String]) ->
  Map XName CGBinding ->
  XName ->
  A.WorkerFunction ->
  WW.WorkerSpec ->
  [IR.CoreExpr] ->
  Build ()
invokeWWTail (callerRetTy, callerParamTypes) scope name f spec args = do
  symbol <- wwWorker name f spec
  operands <- prepareWWArguments scope f spec args
  let calleeRetTy = WW.cprLlvmType (WW.wsReturn spec)
      calleeParamTypes = L.map L.fst (wwFormalParams f spec)
      sameSig =
        eqString calleeRetTy callerRetTy
          && L.eqList eqString calleeParamTypes callerParamTypes
          && L.not (liveWorkerSlot scope)
  value <-
    if sameSig
      then mustTailTyped calleeRetTy symbol operands
      else tailCallTyped calleeRetTy symbol operands
  retTyped calleeRetTy value

-- Zero-load dispatch when scrutinizing a CGUnboxedProd variable.
dispatchUnboxedProd ::
  forall a.
  (Map XName CGBinding -> IR.CoreExpr -> Build a) ->
  Map XName CGBinding ->
  String ->
  IntMap CGBinding ->
  Maybe XName ->
  [IR.CoreAlt] ->
  Build a
dispatchUnboxedProd finishArm scope ctor fieldMap mb alts =
  let baseScope = bindOptional mb (CGUnboxedProd ctor fieldMap) scope
      findAlt remaining =
        case remaining of
          [] -> do
            emit "  call void @mlf_match_failure()"
            emit "  unreachable"
            failure ("LLVM no matching alternative for unpacked product " ++ ctor)
          IR.CoreAlt pat body : rest ->
            case pat of
              XConstructorPattern c fields ->
                if eqString c ctor
                  then do
                    fs <- gets functions
                    let needed = A.needed fs body
                    local <-
                      L.foldM
                        ( \acc (idx, opt) ->
                            case opt of
                              Nothing -> cgPure acc
                              Just n ->
                                if S.member O.compareName n needed
                                  then case IM.lookup idx fieldMap of
                                    Nothing -> failure ("LLVM unpacked product " ++ (ctor ++ " missing used field"))
                                    Just b -> cgPure (M.insert O.compareName n b acc)
                                  else cgPure acc
                        )
                        baseScope
                        (L.zip (L.range 0 (L.length fields - 1)) fields)
                    finishArm local body
                  else findAlt rest
              XDefaultPattern optional ->
                let local = bindOptional optional (CGUnboxedProd ctor fieldMap) baseScope
                 in finishArm local body
   in findAlt alts

lookupUnboxedProd :: Map XName CGBinding -> IR.CoreExpr -> Maybe (String, IntMap CGBinding)
lookupUnboxedProd scope expr =
  case expr of
    IR.CVar n ->
      case M.lookup O.compareName n scope of
        Just (CGUnboxedProd ctor fMap) -> Just (ctor, fMap)
        _ -> Nothing
    _ -> Nothing

-- Direct unboxed Double evaluation (zero @mlf_double allocation across arithmetic trees).
evaluateDouble :: Map XName CGBinding -> IR.CoreExpr -> Build String
evaluateDouble scope expr =
  if hasTailJoin expr
    then do
      saved <- get
      (exitId, exitLbl, exitReg) <- allocateJoinExitTyped "double"
      let jumpExit v = do
            predBlock <- gets block
            recordJoinIncoming exitId predBlock [v]
            emit ("  br label %" ++ exitLbl)
      finishDouble Nothing jumpExit scope expr
      modify (restoreBranchCaches saved)
      label exitLbl
      emitJoinPhiPlaceholder exitId
      cgPure exitReg
    else case expr of
      IR.CDouble d -> cgPure (doubleLiteral d)
      IR.CVar n ->
        case M.lookup O.compareName n scope of
          Just (CGUnboxedDouble reg) -> cgPure reg
          _ -> do p <- evaluate scope expr; unboxDoublePtr p
      IR.CLet n _ rhs body -> do
        state <- get
        let fs = functions state
        if M.member O.compareName n fs
          then evaluateDouble scope body
          else case matchLetCprCase state n rhs body of
            Just match -> evaluateLetCprCase "double" evaluateDouble scope match
            Nothing -> emitDemandedLet Nothing fs scope n rhs body (\_ s b -> evaluateDouble s b)
      IR.CLetRec bindings body -> do
        recursive <- recursiveBindings scope bindings body
        evaluateDouble recursive body
      IR.CCase scrutinee mb _ alternatives ->
        case IR.isSeqCore expr of
          Just (first, next) ->
            case first of
              IR.CVar x ->
                if isUnboxedVarBinding scope x
                  then evaluateDouble scope next
                  else do
                    v <- evaluate scope first
                    scope' <- markForcedExpr first v scope
                    evaluateDouble scope' next
              _ -> do
                v <- evaluate scope first
                scope' <- markForcedExpr first v scope
                evaluateDouble scope' next
          Nothing ->
            case lookupUnboxedProd scope scrutinee of
              Just (ctor, fMap) -> dispatchUnboxedProd evaluateDouble scope ctor fMap mb alternatives
              Nothing -> do
                state <- get
                case mb of
                  Nothing ->
                    case matchCprCase state scrutinee alternatives of
                      Just match -> evaluateScrutineeCprCase "double" evaluateDouble scope match alternatives
                      Nothing -> evaluateCaseTyped "double" evaluateDouble scope scrutinee Nothing alternatives
                  Just _ -> evaluateCaseTyped "double" evaluateDouble scope scrutinee mb alternatives
      _ ->
        case O.applications expr of
          (IR.CPrim PIfThenElse, [cond, yes, no]) -> do
            c <- evaluate scope cond
            test <- result ("icmp eq ptr " ++ (c ++ (", " ++ immediate 6)))
            choose "double" test (evaluateDouble scope yes) (evaluateDouble scope no)
          (IR.CPrim PSeq, [first, next]) ->
            case first of
              IR.CVar x ->
                if isUnboxedVarBinding scope x
                  then evaluateDouble scope next
                  else do
                    v <- evaluate scope first
                    scope' <- markForcedExpr first v scope
                    evaluateDouble scope' next
              _ -> do
                v <- evaluate scope first
                scope' <- markForcedExpr first v scope
                evaluateDouble scope' next
          (IR.CPrim p, [a, b]) ->
            case p of
              PAddDouble -> do x <- evaluateDouble scope a; y <- evaluateDouble scope b; doubleArithUnboxed p x y
              PSubDouble -> do x <- evaluateDouble scope a; y <- evaluateDouble scope b; doubleArithUnboxed p x y
              PMulDouble -> do x <- evaluateDouble scope a; y <- evaluateDouble scope b; doubleArithUnboxed p x y
              PDivDouble -> do x <- evaluateDouble scope a; y <- evaluateDouble scope b; doubleArithUnboxed p x y
              PAtan2Double -> do x <- evaluateDouble scope a; y <- evaluateDouble scope b; result ("call double @mlf_atan2(double " ++ (x ++ (", double " ++ (y ++ ")"))))
              _ -> do val <- evaluate scope expr; unboxDoublePtr val
          (IR.CPrim PSqrtDouble, [a]) -> do
            x <- evaluateDouble scope a
            result ("call double @llvm.sqrt.f64(double " ++ (x ++ ")"))
          (IR.CPrim PSinDouble, [a]) -> do
            x <- evaluateDouble scope a
            result ("call double @mlf_sin(double " ++ (x ++ ")"))
          (IR.CPrim PCosDouble, [a]) -> do
            x <- evaluateDouble scope a
            result ("call double @mlf_cos(double " ++ (x ++ ")"))
          (IR.CPrim PExpDouble, [a]) -> do
            x <- evaluateDouble scope a
            result ("call double @mlf_exp(double " ++ (x ++ ")"))
          (IR.CPrim PIntToDouble, [a]) -> do
            x <- evaluate scope a
            intToDoubleUnboxed x
          (IR.CVar callee, args) -> do
            state <- get
            case M.lookup O.compareName callee (functions state) of
              Just f ->
                if L.length args == L.length (A.parameters f)
                  then case WW.lookupWorkerSpec (workerWrapperPlan state) callee of
                    Just spec ->
                      case WW.wsReturn spec of
                        WW.ReturnDouble -> invokeWW scope callee f spec args
                        _ -> do p <- evaluate scope expr; unboxDoublePtr p
                    Nothing -> do p <- evaluate scope expr; unboxDoublePtr p
                  else do p <- evaluate scope expr; unboxDoublePtr p
              Nothing -> do p <- evaluate scope expr; unboxDoublePtr p
          _ -> do p <- evaluate scope expr; unboxDoublePtr p

isCoreReturnAlias :: XName -> IR.CoreExpr -> Bool
isCoreReturnAlias n body =
  case body of
    IR.CVar r -> O.eqName n r
    _ -> False

finishDouble ::
  Maybe (String, [String]) ->
  (String -> Build ()) ->
  Map XName CGBinding ->
  IR.CoreExpr ->
  Build ()
finishDouble mSig cont = finishDoubleWithDemands mSig cont Nothing

finishDoubleWithDemands ::
  Maybe (String, [String]) ->
  (String -> Build ()) ->
  Maybe A.LetDemands ->
  Map XName CGBinding ->
  IR.CoreExpr ->
  Build ()
finishDoubleWithDemands mSig cont demands scope expr =
  let finish = finishDouble mSig cont
   in case expr of
        IR.CJoin IR.JoinPure j params rhs body -> do
          saved <- get
          jLbl <- fresh "join."
          pRegs <- L.mapM (\_ -> fresh "%jp.") params
          let pNames = L.map L.snd params
              sOrder = Core.joinStrictOrder pNames rhs
              strictSet = IS.fromList sOrder
              typedParams = joinTypedParams strictSet params pRegs
          registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
          finish scope body
          cnt <- joinIncomingCount (O.nameId j)
          if cnt > 0
            then do
              modify (restoreBranchCaches saved)
              label jLbl
              if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
              let rhsScope = bindJoinParamsTyped scope params pRegs strictSet
              finish rhsScope rhs
            else cgPure ()
        IR.CJoinRec IR.JoinPure defs body -> do
          saved <- get
          plans <-
            L.mapM
              ( \(j, params, rhs) -> do
                  jLbl <- fresh "joinrec."
                  pRegs <- L.mapM (\_ -> fresh "%jp.") params
                  let pNames = L.map L.snd params
                      sOrder = Core.joinStrictOrder pNames rhs
                      typedParams = joinTypedParams (IS.fromList sOrder) params pRegs
                  registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
                  cgPure (j, params, rhs, jLbl, (pRegs, sOrder))
              )
              defs
          finish scope body
          L.mapM_
            ( \(j, params, rhs, jLbl, (pRegs, sOrder)) -> do
                modify (restoreBranchCaches saved)
                loopLabel jLbl
                if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
                let rhsScope = bindJoinParamsTyped scope params pRegs (IS.fromList sOrder)
                finish rhsScope rhs
            )
            plans
        IR.CJump j args -> emitCoreJump scope j args
        IR.CLet n _ rhs body -> do
          state <- get
          let fs = functions state
          if M.member O.compareName n fs
            then finish scope body
            else
              if isCoreReturnAlias n body
                then finish scope rhs
                else case matchLetCprCase state n rhs body of
                  Just match -> finishLetCprCase finish scope match
                  Nothing -> emitDemandedLet demands fs scope n rhs body (finishDoubleWithDemands mSig cont)
        IR.CLetRec bindings body -> do
          recursive <- recursiveBindings scope bindings body
          finish recursive body
        IR.CCase scrutinee mb _ alternatives ->
          case IR.isSeqCore expr of
            Just (first, next) ->
              case first of
                IR.CVar x ->
                  if isUnboxedVarBinding scope x
                    then finish scope next
                    else do
                      v <- evaluate scope first
                      scope' <- markForcedExpr first v scope
                      finish scope' next
                _ -> do
                  v <- evaluate scope first
                  scope' <- markForcedExpr first v scope
                  finish scope' next
            Nothing ->
              case lookupUnboxedProd scope scrutinee of
                Just (ctor, fMap) -> dispatchUnboxedProd finish scope ctor fMap mb alternatives
                Nothing -> do
                  state <- get
                  case mb of
                    Nothing ->
                      case matchCprCase state scrutinee alternatives of
                        Just match -> finishScrutineeCprCase finish scope match alternatives
                        Nothing -> finishCase finish scope scrutinee Nothing alternatives
                    Just _ -> finishCase finish scope scrutinee mb alternatives
        _ ->
          case O.applications expr of
            (IR.CPrim PIfThenElse, [cond, yes, no]) -> do
              c <- evaluate scope cond
              test <- result ("icmp eq ptr " ++ (c ++ (", " ++ immediate 6)))
              finishChoice test (finish scope yes) (finish scope no)
            (IR.CPrim PSeq, [first, next]) ->
              case first of
                IR.CVar x ->
                  if isUnboxedVarBinding scope x
                    then finish scope next
                    else do
                      v <- evaluate scope first
                      scope' <- markForcedExpr first v scope
                      finish scope' next
                _ -> do
                  v <- evaluate scope first
                  scope' <- markForcedExpr first v scope
                  finish scope' next
            (IR.CVar callee, args) ->
              case mSig of
                Just callerSig -> do
                  state <- get
                  case M.lookup O.compareName callee (functions state) of
                    Just f ->
                      if L.length args == L.length (A.parameters f)
                        then case WW.lookupWorkerSpec (workerWrapperPlan state) callee of
                          Just spec ->
                            case WW.wsReturn spec of
                              WW.ReturnDouble -> invokeWWTail callerSig scope callee f spec args
                              _ -> do d <- evaluateDouble scope expr; cont d
                          Nothing -> do d <- evaluateDouble scope expr; cont d
                        else do d <- evaluateDouble scope expr; cont d
                    Nothing -> do d <- evaluateDouble scope expr; cont d
                Nothing -> do d <- evaluateDouble scope expr; cont d
            _ -> do d <- evaluateDouble scope expr; cont d

-- Boxed-return unboxed-parameter $w worker lowering (ReturnBoxed with isUnboxedWorker == True).
finishWWBoxed :: (String, [String]) -> Map XName CGBinding -> IR.CoreExpr -> Build ()
finishWWBoxed callerSig = finishWWBoxedWithDemands callerSig Nothing

finishWWBoxedWithDemands ::
  (String, [String]) ->
  Maybe A.LetDemands ->
  Map XName CGBinding ->
  IR.CoreExpr ->
  Build ()
finishWWBoxedWithDemands callerSig demands scope expr =
  let finish = finishWWBoxed callerSig
   in case expr of
        IR.CJoin IR.JoinPure j params rhs body -> do
          saved <- get
          jLbl <- fresh "join."
          pRegs <- L.mapM (\_ -> fresh "%jp.") params
          let pNames = L.map L.snd params
              sOrder = Core.joinStrictOrder pNames rhs
              strictSet = IS.fromList sOrder
              typedParams = joinTypedParams strictSet params pRegs
          registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
          finish scope body
          cnt <- joinIncomingCount (O.nameId j)
          if cnt > 0
            then do
              modify (restoreBranchCaches saved)
              label jLbl
              if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
              let rhsScope = bindJoinParamsTyped scope params pRegs strictSet
              finish rhsScope rhs
            else cgPure ()
        IR.CJoinRec IR.JoinPure defs body -> do
          saved <- get
          plans <-
            L.mapM
              ( \(j, params, rhs) -> do
                  jLbl <- fresh "joinrec."
                  pRegs <- L.mapM (\_ -> fresh "%jp.") params
                  let pNames = L.map L.snd params
                      sOrder = Core.joinStrictOrder pNames rhs
                      typedParams = joinTypedParams (IS.fromList sOrder) params pRegs
                  registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
                  cgPure (j, params, rhs, jLbl, (pRegs, sOrder))
              )
              defs
          finish scope body
          L.mapM_
            ( \(j, params, rhs, jLbl, (pRegs, sOrder)) -> do
                modify (restoreBranchCaches saved)
                loopLabel jLbl
                if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
                let rhsScope = bindJoinParamsTyped scope params pRegs (IS.fromList sOrder)
                finish rhsScope rhs
            )
            plans
        IR.CJump j args -> emitCoreJump scope j args
        IR.CLet n _ rhs body -> do
          state <- get
          let fs = functions state
          if M.member O.compareName n fs
            then finish scope body
            else
              if isCoreReturnAlias n body
                then finish scope rhs
                else case matchLetCprCase state n rhs body of
                  Just match -> finishLetCprCase finish scope match
                  Nothing -> emitDemandedLet demands fs scope n rhs body (finishWWBoxedWithDemands callerSig)
        IR.CLetRec bindings body -> do
          recursive <- recursiveBindings scope bindings body
          finish recursive body
        IR.CCase scrutinee mb _ alternatives ->
          case IR.isSeqCore expr of
            Just (first, next) ->
              case first of
                IR.CVar x ->
                  if isUnboxedVarBinding scope x
                    then finish scope next
                    else do
                      v <- evaluate scope first
                      scope' <- markForcedExpr first v scope
                      finish scope' next
                _ -> do
                  v <- evaluate scope first
                  scope' <- markForcedExpr first v scope
                  finish scope' next
            Nothing ->
              case lookupUnboxedProd scope scrutinee of
                Just (ctor, fMap) -> dispatchUnboxedProd finish scope ctor fMap mb alternatives
                Nothing -> do
                  state <- get
                  case mb of
                    Nothing ->
                      case matchCprCase state scrutinee alternatives of
                        Just match -> finishScrutineeCprCase finish scope match alternatives
                        Nothing -> finishCase finish scope scrutinee Nothing alternatives
                    Just _ -> finishCase finish scope scrutinee mb alternatives
        _ ->
          case O.applications expr of
            (IR.CPrim PIfThenElse, [cond, yes, no]) -> do
              c <- evaluate scope cond
              test <- result ("icmp eq ptr " ++ (c ++ (", " ++ immediate 6)))
              finishChoice test (finish scope yes) (finish scope no)
            (IR.CPrim PSeq, [first, next]) ->
              case first of
                IR.CVar x ->
                  if isUnboxedVarBinding scope x
                    then finish scope next
                    else do
                      v <- evaluate scope first
                      scope' <- markForcedExpr first v scope
                      finish scope' next
                _ -> do
                  v <- evaluate scope first
                  scope' <- markForcedExpr first v scope
                  finish scope' next
            (IR.CVar callee, args) -> do
              state <- get
              case M.lookup O.compareName callee (functions state) of
                Just f ->
                  if L.length args == L.length (A.parameters f)
                    then case lookupDirectWWSpec state callee of
                      Just spec ->
                        case WW.wsReturn spec of
                          WW.ReturnBoxed -> invokeWWTail callerSig scope callee f spec args
                          _ -> do v <- evaluate scope expr; emit ("  ret ptr " ++ v)
                      Nothing -> do v <- evaluate scope expr; emit ("  ret ptr " ++ v)
                    else do v <- evaluate scope expr; emit ("  ret ptr " ++ v)
                Nothing -> do v <- evaluate scope expr; emit ("  ret ptr " ++ v)
            _ -> do v <- evaluate scope expr; emit ("  ret ptr " ++ v)

-- CPR packing helpers (ReturnProd2 with arbitrary RuntimeRep fields + ReturnSum1).
packCprProd2Field :: Map XName CGBinding -> Bool -> (D.FieldCpr, IR.RuntimeRep) -> IR.CoreExpr -> Build String
packCprProd2Field scope isStrict (_, rep) arg =
  case rep of
    IR.RepDouble -> evaluateDouble scope arg
    IR.RepInt -> do p <- evaluate scope arg; unboxInt64Ptr p
    _ -> if isStrict then evaluate scope arg else thunk scope arg

packBoxedIntoCpr :: WW.ReturnLowering -> String -> Build ()
packBoxedIntoCpr retShape val =
  case retShape of
    WW.ReturnProd2 _ [(_, r0)] -> do
      raw0 <- loadWhnfAt "ptr" val 8
      v0 <- case r0 of
        IR.RepDouble -> do f0 <- forceValue raw0; unboxDoublePtr f0
        IR.RepInt -> do f0 <- forceValue raw0; unboxInt64Ptr f0
        _ -> cgPure raw0
      retTyped (Core.coreRepLlvmType r0) v0
    WW.ReturnProd2 _ [(_, r0), (_, r1)] -> do
      raw0 <- loadWhnfAt "ptr" val 8
      raw1 <- loadWhnfAt "ptr" val 16
      v0 <- case r0 of
        IR.RepDouble -> do f0 <- forceValue raw0; unboxDoublePtr f0
        IR.RepInt -> do f0 <- forceValue raw0; unboxInt64Ptr f0
        _ -> cgPure raw0
      v1 <- case r1 of
        IR.RepDouble -> do f1 <- forceValue raw1; unboxDoublePtr f1
        IR.RepInt -> do f1 <- forceValue raw1; unboxInt64Ptr f1
        _ -> cgPure raw1
      packed <- cprPack2 (Core.coreRepLlvmType r0) v0 (Core.coreRepLlvmType r1) v1
      retTyped (WW.cprLlvmType retShape) packed
    WW.ReturnSum1 _ -> do
      bits <- result ("ptrtoint ptr " ++ (val ++ " to i64"))
      low <- result ("and i64 " ++ (bits ++ ", 7"))
      isNullary <- result ("icmp eq i64 " ++ (low ++ ", 4"))
      tag <- choose "i64" isNullary (result ("lshr i64 " ++ (bits ++ ", 3"))) (loadCtorIdentity val)
      payload <- choose "ptr" isNullary (cgPure "null") (loadWhnfAt "ptr" val 8)
      packed <- cprPack2 "i64" tag "ptr" payload
      retTyped "{ i64, ptr }" packed
    _ -> failure "LLVM invalid CPR return shape"

emitCprCtor :: Map XName CGBinding -> WW.ReturnLowering -> String -> [Bool] -> [IR.CoreExpr] -> Build ()
emitCprCtor scope retShape ctor strictBits args = do
  (tag, arity) <- lookupConstructor ctor
  case retShape of
    WW.ReturnSum1 _ ->
      if arity == 0 && L.null args
        then do
          packed <- cprPack2 "i64" (showInt tag) "ptr" "null"
          retTyped "{ i64, ptr }" packed
        else
          if arity == 1
            then case args of
              [field] -> do
                let isStrict = L.fromMaybe False (L.at 0 strictBits)
                payload <- if isStrict then evaluate scope field else thunk scope field
                packed <- cprPack2 "i64" (showInt tag) "ptr" payload
                retTyped "{ i64, ptr }" packed
              _ -> failure "LLVM invalid CPR unary sum constructor"
            else failure "LLVM unsupported CPR sum constructor arity"
    WW.ReturnProd2 _ [spec0] ->
      if arity == 1
        then case args of
          [arg0] -> do
            let s0 = L.fromMaybe False (L.at 0 strictBits)
            v0 <- packCprProd2Field scope s0 spec0 arg0
            retTyped (Core.coreRepLlvmType (L.snd spec0)) v0
          _ -> failure "LLVM invalid CPR unary product constructor arity"
        else failure "LLVM unsupported CPR unary product constructor arity"
    WW.ReturnProd2 _ [spec0, spec1] ->
      if arity == 2
        then case args of
          [arg0, arg1] -> do
            let s0 = L.fromMaybe False (L.at 0 strictBits); s1 = L.fromMaybe False (L.at 1 strictBits)
            v0 <- packCprProd2Field scope s0 spec0 arg0
            v1 <- packCprProd2Field scope s1 spec1 arg1
            packed <- cprPack2 (Core.coreRepLlvmType (L.snd spec0)) v0 (Core.coreRepLlvmType (L.snd spec1)) v1
            retTyped (WW.cprLlvmType retShape) packed
          _ -> failure "LLVM invalid CPR product constructor arity"
        else failure "LLVM unsupported CPR product constructor arity"
    _ -> failure "LLVM invalid CPR return lowering"

sameCprShape :: WW.ReturnLowering -> WW.ReturnLowering -> Bool
sameCprShape a b =
  eqString (WW.cprLlvmType a) (WW.cprLlvmType b)
    && case (a, b) of
      (WW.ReturnProd2 c1 _, WW.ReturnProd2 c2 _) -> eqString c1 c2
      (WW.ReturnSum1 _, WW.ReturnSum1 _) -> True
      _ -> False

finishCpr :: (String, [String]) -> WW.ReturnLowering -> Map XName CGBinding -> IR.CoreExpr -> Build ()
finishCpr callerSig retShape = finishCprWithDemands callerSig retShape Nothing

finishCprWithDemands ::
  (String, [String]) ->
  WW.ReturnLowering ->
  Maybe A.LetDemands ->
  Map XName CGBinding ->
  IR.CoreExpr ->
  Build ()
finishCprWithDemands callerSig retShape demands scope expression =
  let finish = finishCpr callerSig retShape
   in case expression of
        IR.CJoin IR.JoinPure j params rhs body -> do
          saved <- get
          jLbl <- fresh "join."
          pRegs <- L.mapM (\_ -> fresh "%jp.") params
          let pNames = L.map L.snd params
              sOrder = Core.joinStrictOrder pNames rhs
              strictSet = IS.fromList sOrder
              typedParams = joinTypedParams strictSet params pRegs
          registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
          finish scope body
          cnt <- joinIncomingCount (O.nameId j)
          if cnt > 0
            then do
              modify (restoreBranchCaches saved)
              label jLbl
              if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
              let rhsScope = bindJoinParamsTyped scope params pRegs strictSet
              finish rhsScope rhs
            else cgPure ()
        IR.CJoinRec IR.JoinPure defs body -> do
          saved <- get
          plans <-
            L.mapM
              ( \(j, params, rhs) -> do
                  jLbl <- fresh "joinrec."
                  pRegs <- L.mapM (\_ -> fresh "%jp.") params
                  let pNames = L.map L.snd params
                      sOrder = Core.joinStrictOrder pNames rhs
                      typedParams = joinTypedParams (IS.fromList sOrder) params pRegs
                  registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
                  cgPure (j, params, rhs, jLbl, (pRegs, sOrder))
              )
              defs
          finish scope body
          L.mapM_
            ( \(j, params, rhs, jLbl, (pRegs, sOrder)) -> do
                modify (restoreBranchCaches saved)
                loopLabel jLbl
                if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
                let rhsScope = bindJoinParamsTyped scope params pRegs (IS.fromList sOrder)
                finish rhsScope rhs
            )
            plans
        IR.CJump j args -> emitCoreJump scope j args
        IR.CLet n _ rhs body -> do
          state <- get
          let fs = functions state
          if M.member O.compareName n fs
            then finish scope body
            else
              if isCoreReturnAlias n body
                then finish scope rhs
                else case matchLetCprCase state n rhs body of
                  Just match -> finishLetCprCase finish scope match
                  Nothing -> emitDemandedLet demands fs scope n rhs body (finishCprWithDemands callerSig retShape)
        IR.CLetRec bindings body -> do
          recursive <- recursiveBindings scope bindings body
          finish recursive body
        IR.CCase subject mb _ alternatives ->
          case IR.isSeqCore expression of
            Just (first, next) ->
              case first of
                IR.CVar x ->
                  if isUnboxedVarBinding scope x
                    then finish scope next
                    else do
                      v <- evaluate scope first
                      scope' <- markForcedExpr first v scope
                      finish scope' next
                _ -> do
                  v <- evaluate scope first
                  scope' <- markForcedExpr first v scope
                  finish scope' next
            Nothing ->
              case lookupUnboxedProd scope subject of
                Just (ctor, fMap) -> dispatchUnboxedProd finish scope ctor fMap mb alternatives
                Nothing -> do
                  state <- get
                  case mb of
                    Nothing ->
                      case matchCprCase state subject alternatives of
                        Just match -> finishScrutineeCprCase finish scope match alternatives
                        Nothing -> finishCase finish scope subject Nothing alternatives
                    Just _ -> finishCase finish scope subject mb alternatives
        _ -> do
          state <- get
          case WW.matchStrictWrapper (strictWrappers state) expression of
            Just (WW.StrictCtorCall ctor strictBits cArgs) ->
              emitCprCtor scope retShape ctor strictBits cArgs
            Nothing ->
              case O.applications expression of
                (IR.CCon c, args) ->
                  emitCprCtor scope retShape c (L.replicate (L.length args) False) args
                (IR.CPrim PIfThenElse, [condition, yes, no]) -> do
                  value <- evaluate scope condition
                  test <- result ("icmp eq ptr " ++ (value ++ (", " ++ immediate 6)))
                  finishChoice test (finish scope yes) (finish scope no)
                (IR.CPrim PSeq, [first, next]) ->
                  case first of
                    IR.CVar x ->
                      if isUnboxedVarBinding scope x
                        then finish scope next
                        else do
                          v <- evaluate scope first
                          scope' <- markForcedExpr first v scope
                          finish scope' next
                    _ -> do
                      v <- evaluate scope first
                      scope' <- markForcedExpr first v scope
                      finish scope' next
                (IR.CVar name, args) ->
                  case M.lookup O.compareName name (functions state) of
                    Just f ->
                      if L.length args == L.length (A.parameters f)
                        then case WW.lookupWorkerSpec (workerWrapperPlan state) name of
                          Just calleeSpec ->
                            if sameCprShape retShape (WW.wsReturn calleeSpec)
                              then invokeWWTail callerSig scope name f calleeSpec args
                              else do v <- evaluate scope expression; packBoxedIntoCpr retShape v
                          Nothing -> do v <- evaluate scope expression; packBoxedIntoCpr retShape v
                        else do v <- evaluate scope expression; packBoxedIntoCpr retShape v
                    Nothing -> do v <- evaluate scope expression; packBoxedIntoCpr retShape v
                _ -> do v <- evaluate scope expression; packBoxedIntoCpr retShape v

-- Self-contained consumer-side CPR wrapper peeling & non-hoisting sinking
-- (replaces Bootstrap.LLVM.Result's WrapperFrame with zero external module).
data CprWrapperFrame
  = CprWrapperLet XName IR.CoreExpr IR.CoreExpr
  | CprWrapperLetRec [(XName, IR.RuntimeRep, IR.CoreExpr)] IR.CoreExpr
  | CprWrapperSeq IR.CoreExpr
  | CprWrapperCase IR.CoreExpr String [Maybe XName] IR.CoreExpr

cprPatternBinds :: XName -> XPattern -> Bool
cprPatternBinds target pat =
  case pat of
    XDefaultPattern optional ->
      case optional of
        Just n -> O.eqName target n
        Nothing -> False
    XConstructorPattern _ fields ->
      L.any (\optional -> case optional of Just n -> O.eqName target n; Nothing -> False) fields

occursFreeInCoreBounded :: Int -> XName -> IR.CoreExpr -> Maybe Bool
occursFreeInCoreBounded limit target root =
  let go budget stack = case stack of
        [] -> Just False
        e : rest ->
          if budget <= 0
            then Nothing
            else
              let b' = budget - 1
               in seq
                    b'
                    ( case e of
                        IR.CVar v -> if O.eqName target v then Just True else go b' rest
                        IR.CLam p _ body -> go b' (if O.eqName target p then rest else body : rest)
                        IR.CApp f a -> go b' (f : a : rest)
                        IR.CLet x _ r body -> go b' (r : (if O.eqName target x then rest else body : rest))
                        IR.CLetRec defs body ->
                          if L.any (\(x, _, _) -> O.eqName target x) defs
                            then go b' rest
                            else go b' (L.foldr (\(_, _, r) acc -> r : acc) (body : rest) defs)
                        IR.CJoin _ j ps r body ->
                          let s1 = if O.eqName target j then rest else body : rest
                           in go b' (if L.any (\(_, p) -> O.eqName target p) ps then s1 else r : s1)
                        IR.CJoinRec _ defs body ->
                          if L.any (\(j, _, _) -> O.eqName target j) defs
                            then go b' rest
                            else go b' (L.foldr (\(_, ps, r) acc -> if L.any (\(_, p) -> O.eqName target p) ps then acc else r : acc) (body : rest) defs)
                        IR.CJump j args -> if O.eqName target j then Just True else go b' (L.append args rest)
                        IR.CCase scrut mb _ alts ->
                          let s1 =
                                if (case mb of Just m -> O.eqName target m; Nothing -> False)
                                  then rest
                                  else L.foldr (\(IR.CoreAlt pat rhs) acc -> if cprPatternBinds target pat then acc else rhs : acc) rest alts
                           in go b' (scrut : s1)
                        _ -> go b' rest
                    )
   in go limit [root]

cprOccursFree :: XName -> IR.CoreExpr -> Bool
cprOccursFree target expr =
  case occursFreeInCoreBounded 4096 target expr of Just False -> False; _ -> True

cprOccursFreeInAlts :: XName -> [IR.CoreAlt] -> Bool
cprOccursFreeInAlts target alts =
  L.any (\(IR.CoreAlt pat body) -> L.not (cprPatternBinds target pat) && cprOccursFree target body) alts

cprMatchableAlts :: [IR.CoreAlt] -> Bool
cprMatchableAlts alts =
  case alts of
    [IR.CoreAlt (XConstructorPattern _ fields) _] ->
      L.length fields == 1 || L.length fields == 2
    [IR.CoreAlt (XConstructorPattern first firstFields) _, IR.CoreAlt (XConstructorPattern second secondFields) _] ->
      L.not (eqString first second) && L.length firstFields <= 1 && L.length secondFields <= 1
    [IR.CoreAlt (XConstructorPattern _ firstFields) _, IR.CoreAlt (XDefaultPattern optional) defaultBody] ->
      L.length firstFields
        <= 1
        && ( case optional of
               Nothing -> True
               Just bound -> L.not (cprOccursFree bound defaultBody)
           )
    _ -> False

cprPatternNoCapture :: XPattern -> [IR.CoreAlt] -> Bool
cprPatternNoCapture pat alts =
  case pat of
    XDefaultPattern optional ->
      case optional of
        Nothing -> True
        Just n -> L.not (cprOccursFreeInAlts n alts)
    XConstructorPattern _ fields ->
      L.all (\optional -> case optional of Nothing -> True; Just n -> L.not (cprOccursFreeInAlts n alts)) fields

unwrapCprScrutinee :: [IR.CoreAlt] -> IR.CoreExpr -> ([CprWrapperFrame], IR.CoreExpr)
unwrapCprScrutinee outerAlts expr = unwrapCprScrutineeFuel 32 outerAlts expr []

unwrapCprScrutineeFuel ::
  Int ->
  [IR.CoreAlt] ->
  IR.CoreExpr ->
  [CprWrapperFrame] ->
  ([CprWrapperFrame], IR.CoreExpr)
unwrapCprScrutineeFuel fuel outerAlts expr revFrames =
  if fuel <= 0
    then (L.reverse revFrames, expr)
    else case expr of
      IR.CLet n _ rhs body ->
        if L.null outerAlts || L.not (cprOccursFreeInAlts n outerAlts)
          then unwrapCprScrutineeFuel (fuel - 1) outerAlts body (CprWrapperLet n rhs body : revFrames)
          else (L.reverse revFrames, expr)
      IR.CLetRec bindings body ->
        if L.null outerAlts || L.all (\(n, _, _) -> L.not (cprOccursFreeInAlts n outerAlts)) bindings
          then unwrapCprScrutineeFuel (fuel - 1) outerAlts body (CprWrapperLetRec bindings body : revFrames)
          else (L.reverse revFrames, expr)
      IR.CCase inner Nothing _ alts ->
        case IR.isSeqCore expr of
          Just (first, next) ->
            unwrapCprScrutineeFuel (fuel - 1) outerAlts next (CprWrapperSeq first : revFrames)
          Nothing ->
            case alts of
              [IR.CoreAlt pat body] ->
                case pat of
                  XConstructorPattern c fields ->
                    if L.null outerAlts || cprPatternNoCapture pat outerAlts
                      then unwrapCprScrutineeFuel (fuel - 1) outerAlts body (CprWrapperCase inner c fields body : revFrames)
                      else (L.reverse revFrames, expr)
                  _ -> (L.reverse revFrames, expr)
              _ -> (L.reverse revFrames, expr)
      _ ->
        case O.applications expr of
          (IR.CPrim PSeq, [first, next]) ->
            unwrapCprScrutineeFuel (fuel - 1) outerAlts next (CprWrapperSeq first : revFrames)
          _ -> (L.reverse revFrames, expr)

unwrapCprConsumerCase :: XName -> IR.CoreExpr -> Maybe ([CprWrapperFrame], [IR.CoreAlt])
unwrapCprConsumerCase binder body = unwrapCprConsumerCaseFuel 32 binder body []

unwrapCprConsumerCaseFuel ::
  Int ->
  XName ->
  IR.CoreExpr ->
  [CprWrapperFrame] ->
  Maybe ([CprWrapperFrame], [IR.CoreAlt])
unwrapCprConsumerCaseFuel fuel binder expr revFrames =
  case expr of
    IR.CCase (IR.CVar subject) Nothing _ alts ->
      if O.eqName binder subject && cprMatchableAlts alts && L.not (cprOccursFreeInAlts binder alts)
        then Just (L.reverse revFrames, alts)
        else unwrapCprConsumerCaseStep fuel binder expr revFrames
    _ -> unwrapCprConsumerCaseStep fuel binder expr revFrames

unwrapCprConsumerCaseStep ::
  Int ->
  XName ->
  IR.CoreExpr ->
  [CprWrapperFrame] ->
  Maybe ([CprWrapperFrame], [IR.CoreAlt])
unwrapCprConsumerCaseStep fuel binder expr revFrames =
  if fuel <= 0
    then Nothing
    else case expr of
      IR.CLet x _ rhs inner ->
        if O.eqName binder x || cprOccursFree binder rhs
          then Nothing
          else unwrapCprConsumerCaseFuel (fuel - 1) binder inner (CprWrapperLet x rhs inner : revFrames)
      IR.CLetRec bindings inner ->
        if L.any (\(n, _, rhs) -> O.eqName binder n || cprOccursFree binder rhs) bindings
          then Nothing
          else unwrapCprConsumerCaseFuel (fuel - 1) binder inner (CprWrapperLetRec bindings inner : revFrames)
      IR.CCase innerScrut Nothing _ alts ->
        case IR.isSeqCore expr of
          Just (first, inner) ->
            if cprOccursFree binder first
              then Nothing
              else unwrapCprConsumerCaseFuel (fuel - 1) binder inner (CprWrapperSeq first : revFrames)
          Nothing ->
            case alts of
              [IR.CoreAlt pat inner] ->
                case pat of
                  XConstructorPattern c fields ->
                    if cprOccursFree binder innerScrut || cprPatternBinds binder pat
                      then Nothing
                      else unwrapCprConsumerCaseFuel (fuel - 1) binder inner (CprWrapperCase innerScrut c fields inner : revFrames)
                  _ -> Nothing
              _ -> Nothing
      _ ->
        case O.applications expr of
          (IR.CPrim PSeq, [first, inner]) ->
            if cprOccursFree binder first
              then Nothing
              else unwrapCprConsumerCaseFuel (fuel - 1) binder inner (CprWrapperSeq first : revFrames)
          _ -> Nothing

lookupSumCtor :: String -> [(String, (Int, Int))] -> Maybe (Int, Int)
lookupSumCtor name entries =
  case entries of
    [] -> Nothing
    (k, v) : rest -> if eqString name k then Just v else lookupSumCtor name rest

cprAlternativesMatch :: WW.ReturnLowering -> [IR.CoreAlt] -> Bool
cprAlternativesMatch retShape alternatives =
  case retShape of
    WW.ReturnProd2 ctor fieldSpecs ->
      case alternatives of
        [IR.CoreAlt (XConstructorPattern only fields) _] ->
          eqString only ctor
            && L.length fields
            == L.length fieldSpecs
            && (L.length fieldSpecs == 1 || L.length fieldSpecs == 2)
        _ -> False
    WW.ReturnSum1 sumAlts ->
      let patMatches c fs =
            case lookupSumCtor c sumAlts of
              Just (_, arity) -> L.length fs == arity
              Nothing -> False
       in case alternatives of
            [IR.CoreAlt (XConstructorPattern first firstFields) _, IR.CoreAlt (XConstructorPattern second secondFields) _] ->
              L.not (eqString first second) && patMatches first firstFields && patMatches second secondFields
            [IR.CoreAlt (XConstructorPattern first firstFields) _, IR.CoreAlt (XDefaultPattern optional) defaultBody] ->
              patMatches first firstFields
                && ( case optional of
                       Nothing -> True
                       Just bound -> L.not (cprOccursFree bound defaultBody)
                   )
            _ -> False
    _ -> False

data CprCaseMatch
  = CprCaseMatch [CprWrapperFrame] XName A.WorkerFunction WW.WorkerSpec [IR.CoreExpr]

data LetCprCaseMatch
  = LetCprCaseMatch [CprWrapperFrame] [CprWrapperFrame] XName A.WorkerFunction WW.WorkerSpec [IR.CoreExpr] [IR.CoreAlt]

matchCprCall ::
  Output ->
  IR.CoreExpr ->
  [IR.CoreAlt] ->
  Maybe (XName, A.WorkerFunction, WW.WorkerSpec, [IR.CoreExpr])
matchCprCall state expr alternatives =
  case O.applications expr of
    (IR.CVar name, args) ->
      case lookupCprWWSpec state name of
        Just spec ->
          case M.lookup O.compareName name (functions state) of
            Just f ->
              if L.length args == L.length (A.parameters f) && cprAlternativesMatch (WW.wsReturn spec) alternatives
                then Just (name, f, spec, args)
                else Nothing
            Nothing -> Nothing
        Nothing -> Nothing
    _ -> Nothing

matchCprCase :: Output -> IR.CoreExpr -> [IR.CoreAlt] -> Maybe CprCaseMatch
matchCprCase state scrutinee alternatives =
  if L.not (cprMatchableAlts alternatives)
    then Nothing
    else case unwrapCprScrutinee alternatives scrutinee of
      (frames, inner) ->
        case matchCprCall state inner alternatives of
          Just (name, f, spec, args) -> Just (CprCaseMatch frames name f spec args)
          Nothing -> Nothing

matchLetCprCase :: Output -> XName -> IR.CoreExpr -> IR.CoreExpr -> Maybe LetCprCaseMatch
matchLetCprCase state binder rhs body =
  if M.member O.compareName binder (functions state)
    then Nothing
    else case unwrapCprScrutinee [] rhs of
      (rhsFrames, innerRhs) ->
        case O.applications innerRhs of
          (IR.CVar name, args) ->
            case lookupCprWWSpec state name of
              Just spec ->
                case M.lookup O.compareName name (functions state) of
                  Just f ->
                    if L.length args /= L.length (A.parameters f)
                      then Nothing
                      else case unwrapCprConsumerCase binder body of
                        Just (consumerFrames, alternatives) ->
                          if cprAlternativesMatch (WW.wsReturn spec) alternatives
                            then Just (LetCprCaseMatch consumerFrames rhsFrames name f spec args alternatives)
                            else Nothing
                        Nothing -> Nothing
                  Nothing -> Nothing
              Nothing -> Nothing
          _ -> Nothing

emitCprWrapperFrames ::
  forall a.
  Map XName CGBinding ->
  [CprWrapperFrame] ->
  (Map XName CGBinding -> Build a) ->
  Build a
emitCprWrapperFrames scope frames cont =
  case frames of
    [] -> cont scope
    frame : rest ->
      case frame of
        CprWrapperLet n rhs body -> do
          fs <- gets functions
          if M.member O.compareName n fs
            then emitCprWrapperFrames scope rest cont
            else
              emitDemandedLet
                Nothing
                fs
                scope
                n
                rhs
                body
                (\_ nextScope _ -> emitCprWrapperFrames nextScope rest cont)
        CprWrapperLetRec bindings body -> do
          recursive <- recursiveBindings scope bindings body
          emitCprWrapperFrames recursive rest cont
        CprWrapperSeq first ->
          case first of
            IR.CVar x ->
              if isUnboxedVarBinding scope x
                then emitCprWrapperFrames scope rest cont
                else do
                  v <- evaluate scope first
                  scope' <- markForcedExpr first v scope
                  emitCprWrapperFrames scope' rest cont
            _ -> do
              v <- evaluate scope first
              scope' <- markForcedExpr first v scope
              emitCprWrapperFrames scope' rest cont
        CprWrapperCase innerScrut constructor fields body ->
          case lookupUnboxedProd scope innerScrut of
            Just (ctor', fMap) ->
              if eqString ctor' constructor
                then
                  dispatchUnboxedProd
                    (\local _ -> emitCprWrapperFrames local rest cont)
                    scope
                    ctor'
                    fMap
                    Nothing
                    [IR.CoreAlt (XConstructorPattern constructor fields) body]
                else do
                  emit "  call void @mlf_match_failure()"
                  emit "  unreachable"
                  failure "LLVM mismatched unpacked product in CPR wrapper"
            Nothing -> do
              val <- evaluate scope innerScrut
              entry <- fresh "case."
              missing <- fresh "case.missing."
              let pat = XConstructorPattern constructor fields
                  alt = IR.CoreAlt pat body
              mayMiss <- dispatchCase val missing [(entry, alt)]
              if mayMiss
                then do
                  label missing
                  emit "  call void @mlf_match_failure()"
                  emit "  unreachable"
                else cgPure ()
              label entry
              local <- caseScope scope val Nothing pat body
              emitCprWrapperFrames local rest cont

evaluateScrutineeCprCase ::
  String ->
  (Map XName CGBinding -> IR.CoreExpr -> Build String) ->
  Map XName CGBinding ->
  CprCaseMatch ->
  [IR.CoreAlt] ->
  Build String
evaluateScrutineeCprCase retTy finish scope (CprCaseMatch frames name f spec args) alternatives =
  emitCprWrapperFrames
    scope
    frames
    ( \callScope ->
        evaluateCprCase retTy finish callScope scope name f spec args alternatives
    )

evaluateLetCprCase ::
  String ->
  (Map XName CGBinding -> IR.CoreExpr -> Build String) ->
  Map XName CGBinding ->
  LetCprCaseMatch ->
  Build String
evaluateLetCprCase retTy finish scopeAtLet (LetCprCaseMatch consumerFrames rhsFrames name f spec args alternatives) =
  -- Sink invokeWW (evaluated in scopeAtLet) down through consumerFrames
  -- to the CCase site; never hoist it above consumerFrames.
  emitCprWrapperFrames
    scopeAtLet
    consumerFrames
    ( \scopeAtCase ->
        emitCprWrapperFrames
          scopeAtLet
          rhsFrames
          ( \callScope ->
              evaluateCprCase retTy finish callScope scopeAtCase name f spec args alternatives
          )
    )

finishScrutineeCprCase ::
  (Map XName CGBinding -> IR.CoreExpr -> Build ()) ->
  Map XName CGBinding ->
  CprCaseMatch ->
  [IR.CoreAlt] ->
  Build ()
finishScrutineeCprCase finish scope (CprCaseMatch frames name f spec args) alternatives =
  emitCprWrapperFrames
    scope
    frames
    ( \callScope ->
        finishCprCase finish callScope scope name f spec args alternatives
    )

finishLetCprCase ::
  (Map XName CGBinding -> IR.CoreExpr -> Build ()) ->
  Map XName CGBinding ->
  LetCprCaseMatch ->
  Build ()
finishLetCprCase finish scopeAtLet (LetCprCaseMatch consumerFrames rhsFrames name f spec args alternatives) =
  emitCprWrapperFrames
    scopeAtLet
    consumerFrames
    ( \scopeAtCase ->
        emitCprWrapperFrames
          scopeAtLet
          rhsFrames
          ( \callScope ->
              finishCprCase finish callScope scopeAtCase name f spec args alternatives
          )
    )

bindCprField ::
  Map XName A.WorkerFunction ->
  Map String [Bool] ->
  String ->
  Int ->
  (D.FieldCpr, IR.RuntimeRep) ->
  Maybe XName ->
  String ->
  IR.CoreExpr ->
  Map XName CGBinding ->
  Map XName CGBinding
bindCprField fs facts constructor index (fCpr, fRep) optional value body scope =
  case optional of
    Nothing -> scope
    Just name ->
      if S.member O.compareName name (A.needed fs body)
        then
          let flags = M.findWithDefault compareString [] constructor facts
              binding =
                case fRep of
                  IR.RepDouble -> CGUnboxedDouble value
                  IR.RepInt -> CGUnboxedInt value
                  _ -> CGBinding value (isFieldCprWhnf fCpr || L.fromMaybe False (L.at index flags))
           in M.insert O.compareName name binding scope
        else scope

cprSumCaseScope :: Map XName CGBinding -> String -> XPattern -> IR.CoreExpr -> Build (Map XName CGBinding)
cprSumCaseScope scope payload pattern body =
  case pattern of
    XDefaultPattern _ -> cgPure scope
    XConstructorPattern _ [] -> cgPure scope
    XConstructorPattern constructor [optional] -> do
      fs <- gets functions
      facts <- gets constructorFacts
      cgPure (bindCprField fs facts constructor 0 (D.CprUnknown, IR.RepPtr) optional payload body scope)
    _ -> failure "LLVM invalid admitted sum CPR pattern"

cprProd2CaseScope ::
  Map XName CGBinding ->
  (D.FieldCpr, IR.RuntimeRep) ->
  (D.FieldCpr, IR.RuntimeRep) ->
  String ->
  String ->
  XPattern ->
  IR.CoreExpr ->
  Build (Map XName CGBinding)
cprProd2CaseScope scope spec0 spec1 firstVal secondVal pattern body =
  case pattern of
    XConstructorPattern constructor [opt0, opt1] -> do
      fs <- gets functions
      facts <- gets constructorFacts
      let with0 = bindCprField fs facts constructor 0 spec0 opt0 firstVal body scope
          with1 = bindCprField fs facts constructor 1 spec1 opt1 secondVal body with0
      cgPure with1
    _ -> failure "LLVM invalid admitted product CPR pattern"

evaluateCprCase ::
  String ->
  (Map XName CGBinding -> IR.CoreExpr -> Build String) ->
  Map XName CGBinding ->
  Map XName CGBinding ->
  XName ->
  A.WorkerFunction ->
  WW.WorkerSpec ->
  [IR.CoreExpr] ->
  [IR.CoreAlt] ->
  Build String
evaluateCprCase retTy finish callScope altScope name f spec args alternatives =
  case WW.wsReturn spec of
    WW.ReturnProd2 _ [spec0] ->
      case alternatives of
        [IR.CoreAlt (XConstructorPattern constructor [opt0]) body] -> do
          onlyVal <- invokeWW callScope name f spec args
          fs <- gets functions
          facts <- gets constructorFacts
          let local = bindCprField fs facts constructor 0 spec0 opt0 onlyVal body altScope
          finish local body
        _ -> failure "LLVM invalid admitted unary product CPR alternatives"
    WW.ReturnProd2 _ [spec0, spec1] ->
      case alternatives of
        [IR.CoreAlt pattern body] -> do
          aggregate <- invokeWW callScope name f spec args
          let aggTy = WW.cprLlvmType (WW.wsReturn spec)
          firstVal <- cprExtract aggTy aggregate 0
          secondVal <- cprExtract aggTy aggregate 1
          local <- cprProd2CaseScope altScope spec0 spec1 firstVal secondVal pattern body
          finish local body
        _ -> failure "LLVM invalid admitted product CPR alternatives"
    WW.ReturnSum1 _ -> do
      aggregate <- invokeWW callScope name f spec args
      tag <- cprExtract "{ i64, ptr }" aggregate 0
      payload <- cprExtract "{ i64, ptr }" aggregate 1
      labelled <- L.mapM (\alternative -> do target <- fresh "result.case."; cgPure (target, alternative)) alternatives
      missing <- fresh "result.missing."
      join <- fresh "result.join."
      let fallback = L.fromMaybe missing (caseFallback labelled)
      entries <- L.mapM caseSwitchEntry labelled
      emit ("  switch i64 " ++ (tag ++ (", label %" ++ (fallback ++ " ["))))
      L.mapM_ emit (L.concat entries)
      emit "  ]"
      saved <- get
      incoming <-
        L.mapM
          ( \entry -> case entry of
              (target, IR.CoreAlt pattern body) -> do
                modify (restoreBranchCaches saved)
                label target
                local <- cprSumCaseScope altScope payload pattern body
                value <- finish local body
                from <- gets block
                emit ("  br label %" ++ join)
                cgPure (value, from)
          )
          labelled
      if eqString fallback missing
        then do
          label missing
          emit "  call void @mlf_match_failure()"
          emit "  unreachable"
        else cgPure ()
      label join
      modify (restoreBranchCaches saved)
      phi retTy incoming
    _ -> failure "LLVM invalid CPR return shape in evaluateCprCase"

finishCprCase ::
  (Map XName CGBinding -> IR.CoreExpr -> Build ()) ->
  Map XName CGBinding ->
  Map XName CGBinding ->
  XName ->
  A.WorkerFunction ->
  WW.WorkerSpec ->
  [IR.CoreExpr] ->
  [IR.CoreAlt] ->
  Build ()
finishCprCase finish callScope altScope name f spec args alternatives =
  case WW.wsReturn spec of
    WW.ReturnProd2 _ [spec0] ->
      case alternatives of
        [IR.CoreAlt (XConstructorPattern constructor [opt0]) body] -> do
          onlyVal <- invokeWW callScope name f spec args
          fs <- gets functions
          facts <- gets constructorFacts
          let local = bindCprField fs facts constructor 0 spec0 opt0 onlyVal body altScope
          finish local body
        _ -> failure "LLVM invalid admitted unary product CPR alternatives"
    WW.ReturnProd2 _ [spec0, spec1] ->
      case alternatives of
        [IR.CoreAlt pattern body] -> do
          aggregate <- invokeWW callScope name f spec args
          let aggTy = WW.cprLlvmType (WW.wsReturn spec)
          firstVal <- cprExtract aggTy aggregate 0
          secondVal <- cprExtract aggTy aggregate 1
          local <- cprProd2CaseScope altScope spec0 spec1 firstVal secondVal pattern body
          finish local body
        _ -> failure "LLVM invalid admitted product CPR alternatives"
    WW.ReturnSum1 _ -> do
      aggregate <- invokeWW callScope name f spec args
      tag <- cprExtract "{ i64, ptr }" aggregate 0
      payload <- cprExtract "{ i64, ptr }" aggregate 1
      labelled <- L.mapM (\alternative -> do target <- fresh "result.case."; cgPure (target, alternative)) alternatives
      missing <- fresh "result.missing."
      let fallback = L.fromMaybe missing (caseFallback labelled)
      entries <- L.mapM caseSwitchEntry labelled
      emit ("  switch i64 " ++ (tag ++ (", label %" ++ (fallback ++ " ["))))
      L.mapM_ emit (L.concat entries)
      emit "  ]"
      saved <- get
      L.mapM_
        ( \entry -> case entry of
            (target, IR.CoreAlt pattern body) -> do
              modify (restoreBranchCaches saved)
              label target
              local <- cprSumCaseScope altScope payload pattern body
              finish local body
        )
        labelled
      if eqString fallback missing
        then do
          label missing
          emit "  call void @mlf_match_failure()"
          emit "  unreachable"
        else cgPure ()
    _ -> failure "LLVM invalid CPR return shape in finishCprCase"

worker :: XName -> A.WorkerFunction -> Build String
worker name f = do
  state <- get
  emitWorkerAt (canonicalWorkerSymbol state name) name f

canonicalWorkerSymbol state name =
  let own = workerSymbol name
   in M.findWithDefault compareString own own (callbacks state)

workerSymbol name = "@mlf.worker." ++ showInt (O.nameId name)

-- Worker names begin with @, while packStringFields starts a nonempty
-- token sequence with a decimal length. Preseed all canonical symbols so
-- recursive and forward calls find the same private entry.
workerSymbols :: Map XName XName -> Map String String
workerSymbols canonical = workerSymbolsWithDirect canonical M.empty

workerSymbolsWithDirect :: Map XName XName -> Map XName String -> Map String String
workerSymbolsWithDirect canonical direct =
  let seeded =
        M.foldlWithKeyStrict
          (\table rep sym -> M.insert compareString (workerSymbol rep) sym table)
          M.empty
          direct
   in M.foldlWithKeyStrict
        ( \table name target ->
            M.insert
              compareString
              (workerSymbol name)
              (M.findWithDefault O.compareName (workerSymbol target) target direct)
              table
        )
        seeded
        canonical

-- The checked optimizer gives each binder a fresh identity before this
-- classifier runs. Only its private boxed entry is shared. Each function keeps its
-- own captures, wrapper and argument preparation. A self reference occupies
-- its own lexical slot. Other workers retain their exact identity and their
-- implicit capture mapping through the callback key.
recursiveWorkerAliases :: Output -> Map XName XName
recursiveWorkerAliases state =
  let add (known, aliases) name f = case recursiveWorkerKey state name f of
        Nothing -> (known, aliases)
        Just key -> case M.lookup (L.compareList compareString) key known of
          Nothing -> (M.insert (L.compareList compareString) key name known, aliases)
          Just representative -> (known, M.insert O.compareName name representative aliases)
   in L.snd (M.foldlWithKeyStrict add (M.empty, M.empty) (functions state))

recursiveWorkerKey :: Output -> XName -> A.WorkerFunction -> Maybe [String]
recursiveWorkerKey state name f =
  let body = A.functionBody f
      captured = A.captures f
      parameters = A.parameters f
      names = name : L.append captured parameters
      scope = M.fromList O.compareName (L.zip names (L.range 0 (L.length names - 1)))
      order = A.entryOrder f
   in if S.member O.compareName name (numericKernels state)
        || hasWWSpecialization state name
        || O.remainingSize 128 body
        < 0
        || O.occurrences 1 name body
        == 0
        || L.not (O.uniformStaticRecursion name (L.map (\n -> (n, Nothing)) parameters) body)
        || L.any (\n -> M.member O.compareName n (functions state)) (L.append captured parameters)
        then Nothing
        else do
          let includeWbHints = coreHasWriteSTArray body
          fields <- callbackTermWith includeWbHints (withFunctions (M.delete O.compareName name (functions state)) state) scope body
          slots <- L.mapM (\n -> M.lookup O.compareName n scope) order
          Just
            ( L.concat
                [ [ showInt (L.length captured),
                    showInt (L.length parameters),
                    if A.demandComplete (A.entrySummary f) then "total" else "barrier",
                    showInt (L.length slots)
                  ],
                  L.map showInt slots,
                  L.map (callbackHintTagFor includeWbHints state) captured,
                  L.map (callbackHintTagFor includeWbHints state) parameters,
                  fields
                ]
            )

-- Demote any mutual tail-recursion SCC (size >= 2) whose members do not share
-- one exact WW calling convention (or mix WW and ordinary boxed workers, or
-- share a CPR shape with differing parameter signatures) back to ordinary
-- boxed workers so workerTailPadding guarantees bidirectional O(1)-stack musttail.
rawTailTarget ::
  Map XName A.WorkerFunction ->
  Set XName ->
  IntMap (String, [Bool]) ->
  XName ->
  Int ->
  Maybe A.WorkerFunction
rawTailTarget fs kernels strictW name argCount =
  case M.lookup O.compareName name fs of
    Just f ->
      if argCount
        == L.length (A.parameters f)
        && L.not (IM.member (O.nameId name) strictW)
        && L.not (S.member O.compareName name kernels)
        then Just f
        else Nothing
    Nothing -> Nothing

unprunedTailEdges ::
  Map XName A.WorkerFunction ->
  Set XName ->
  IntMap (String, [Bool]) ->
  IR.CoreExpr ->
  [Int]
unprunedTailEdges fs kernels strictW expression =
  let visit term rest = case term of
        IR.CJoin _ _ _ rhs body -> visit rhs (visit body rest)
        IR.CJoinRec _ defs body -> L.foldr (\(_, _, rhs) more -> visit rhs more) (visit body rest) defs
        IR.CLet n _ rhs body ->
          if L.not (M.member O.compareName n fs) && isCoreReturnAlias n body
            then visit rhs rest
            else visit body rest
        IR.CLetRec _ body -> visit body rest
        IR.CCase _ _ _ alternatives ->
          L.foldr (\(IR.CoreAlt _ body) more -> visit body more) rest alternatives
        _ -> case O.applications term of
          (IR.CPrim PIfThenElse, [_, yes, no]) -> visit yes (visit no rest)
          (IR.CPrim PSeq, [_, next]) -> visit next rest
          (IR.CVar name, args) ->
            case rawTailTarget fs kernels strictW name (L.length args) of
              Just _ -> O.nameId name : rest
              Nothing -> rest
          _ -> rest
   in visit expression []

demoteWorkerSpecToBoxed :: A.WorkerFunction -> WW.WorkerSpec -> WW.WorkerSpec
demoteWorkerSpecToBoxed f spec =
  let params = A.parameters f
      demand = WW.wsDemand spec
      prefixIds = IS.fromList (L.map O.nameId (D.wdOrderedPrefix demand))
      boxedParams =
        L.zipWith
          ( \idx p ->
              if IS.member (O.nameId p) prefixIds
                then WW.ParamBoxedStrict idx p
                else WW.ParamBoxedLazy idx p
          )
          (L.range 0 (L.length params - 1))
          params
      boxedReps = L.replicate (L.length params) IR.RepPtr
   in WW.WorkerSpec
        (WW.wsName spec)
        (WW.wsIsPublicExport spec)
        demand
        boxedParams
        (WW.wsEvalOrder spec)
        boxedReps
        WW.ReturnBoxed
        (WW.wsHasCoreBody spec)

demoteMixedTailSccWW ::
  Map XName A.WorkerFunction ->
  Set XName ->
  WW.WorkerWrapperPlan ->
  WW.WorkerWrapperPlan
demoteMixedTailSccWW fs kernels plan =
  case plan of
    WW.WorkerWrapperPlan specs demands facts strictW hints ->
      let byId = M.foldlWithKeyStrict (\acc name f -> IM.insert (O.nameId name) (name, f) acc) IM.empty fs
          addEdges acc name f =
            let nid = O.nameId name
                targets =
                  if IM.member nid strictW || S.member O.compareName name kernels
                    then []
                    else unprunedTailEdges fs kernels strictW (A.functionBody f)
             in IM.insertWith L.append nid targets acc
          edges = M.foldlWithKeyStrict addEdges IM.empty fs
          transpose =
            IM.foldlWithKey
              (\m from targets -> L.foldlStrict (\rest to -> IM.insertWith L.append to [from] rest) m targets)
              IM.empty
              edges
          sccs = workerComponents edges transpose
          groups =
            IM.foldlWithKey
              (\acc nid rep -> IM.insertWith L.append rep [nid] acc)
              IM.empty
              sccs
          directSigOf nid =
            case IM.lookup nid byId of
              Nothing -> Nothing
              Just (name, f) ->
                case M.lookup O.compareName name specs of
                  Just spec ->
                    case WW.wsReturn spec of
                      WW.ReturnDouble -> Just ("double", L.map L.fst (wwFormalParams f spec))
                      WW.ReturnBoxed ->
                        if WW.isUnboxedWorker spec
                          then Just ("ptr", L.map L.fst (wwFormalParams f spec))
                          else Nothing
                      _ -> Nothing
                  Nothing -> Nothing
          cprSigOf nid =
            case IM.lookup nid byId of
              Nothing -> Nothing
              Just (name, f) ->
                case M.lookup O.compareName name specs of
                  Just spec ->
                    case WW.wsReturn spec of
                      WW.ReturnProd2 _ _ -> Just (WW.wsReturn spec, L.map L.fst (wwFormalParams f spec))
                      WW.ReturnSum1 _ -> Just (WW.wsReturn spec, L.map L.fst (wwFormalParams f spec))
                      _ -> Nothing
                  Nothing -> Nothing
          sameDirectSig a b =
            case (a, b) of
              (Just (r1, p1), Just (r2, p2)) -> eqString r1 r2 && L.eqList eqString p1 p2
              _ -> False
          hasMixedCprSigs cprSigs =
            L.any
              ( \(r1, p1) ->
                  L.any (\(r2, p2) -> sameCprShape r1 r2 && L.not (L.eqList eqString p1 p2)) cprSigs
              )
              cprSigs
          demoteSet =
            IM.foldlWithKey
              ( \acc _ members ->
                  case members of
                    first : _ : _ ->
                      let dSigs = L.map directSigOf members
                          firstD = directSigOf first
                          anyDirect = L.any L.isJust dSigs
                          allSameDirect = L.all (sameDirectSig firstD) dSigs
                          cSigs = L.mapMaybe cprSigOf members
                          mixedDirect = anyDirect && L.not allSameDirect
                          mixedCpr = hasMixedCprSigs cSigs
                       in if mixedDirect || mixedCpr
                            then L.foldlStrict (\s m -> IS.insert m s) acc members
                            else acc
                    _ -> acc
              )
              IS.empty
              groups
          updatedSpecs =
            if IS.null demoteSet
              then specs
              else
                M.mapWithKey
                  ( \name spec ->
                      if IS.member (O.nameId name) demoteSet
                        then case M.lookup O.compareName name fs of
                          Just f -> demoteWorkerSpecToBoxed f spec
                          Nothing -> spec
                        else spec
                  )
                  specs
       in WW.WorkerWrapperPlan updatedSpecs demands facts strictW hints

-- Only boxed worker calls are eligible. These are private functions whose
-- only LLVM uses are direct calls. Producers and numeric kernels have
-- separate entry protocols and their own tail-call checks.
workerTailEdges :: Output -> (XName -> Int) -> IR.CoreExpr -> [Int]
workerTailEdges state canonical expression =
  let fs = functions state
      visit term rest = case term of
        IR.CJoin _ _ _ rhs body -> visit rhs (visit body rest)
        IR.CJoinRec _ defs body -> L.foldr (\(_, _, rhs) more -> visit rhs more) (visit body rest) defs
        IR.CLet n _ rhs body ->
          if L.not (M.member O.compareName n fs) && isCoreReturnAlias n body
            then visit rhs rest
            else visit body rest
        IR.CLetRec _ body -> visit body rest
        IR.CCase _ _ _ alternatives ->
          L.foldr (\(IR.CoreAlt _ body) more -> visit body more) rest alternatives
        _ -> case O.applications term of
          (IR.CPrim PIfThenElse, [_, yes, no]) -> visit yes (visit no rest)
          (IR.CPrim PSeq, [_, next]) -> visit next rest
          (IR.CVar name, args) -> case boxedTailTarget state name args of
            Just _ -> canonical name : rest
            Nothing -> rest
          _ -> rest
   in visit expression []

-- Iterative DFS keeps the compiler stack bounded on large worker graphs.
-- Include every worker, including vertices without outgoing edges.
workerComponents :: IntMap [Int] -> IntMap [Int] -> IntMap Int
workerComponents rows reversed =
  let edges table key = IM.findWithDefault [] key table
      finish seen order todo = case todo of
        [] -> order
        Right key : rest -> finish seen (key : order) rest
        Left key : rest ->
          if IS.member key seen
            then finish seen order rest
            else
              finish
                (IS.insert key seen)
                order
                ( L.foldr
                    (\child more -> Left child : more)
                    (Right key : rest)
                    (edges rows key)
                )
      mark representative components todo = case todo of
        [] -> components
        key : rest ->
          if IM.member key components
            then mark representative components rest
            else
              let updated = IM.insert key representative components
               in seq
                    updated
                    (mark representative updated (L.append (edges reversed key) rest))
      assign components key = if IM.member key components then components else mark key components [key]
   in L.foldlStrict assign IM.empty (finish IS.empty [] (L.map Left (IM.keys rows)))

-- Equal-arity tail calls already carry musttail. Keep both ends at equal
-- physical widths even when only one belongs to a mixed-arity cycle.
workerTailPadding :: Output -> Map XName XName -> IntMap Int
workerTailPadding state aliases =
  let functionsHere = functions state
      canonical name = O.nameId (M.findWithDefault O.compareName name name aliases)
      logical f = L.length (A.captures f) + L.length (A.parameters f)
      widths = M.foldlWithKeyStrict (\m name f -> IM.insert (canonical name) (logical f) m) IM.empty functionsHere
      add m name f =
        let key = canonical name
         in if isDirectWWEntry state name
              then IM.insertWith L.append key [] m
              else IM.insertWith L.append key (workerTailEdges state canonical (A.functionBody f)) m
      edges = M.foldlWithKeyStrict add IM.empty functionsHere
      point m from to = IM.insertWith L.append from [to] m
      transpose =
        IM.foldlWithKey
          (\m from targets -> L.foldlStrict (\rest to -> point rest to from) m targets)
          IM.empty
          edges
      cycles = workerComponents edges transpose
      joined = joinWorkerEdges widths cycles (IM.toList edges) IM.empty
      raised = workerComponentWidths widths joined
   in publishWorkerWidths aliases widths raised (M.toList functionsHere) IM.empty

-- Carry the finished SCC and width tables through the traversal. Looking
-- up a vertex must take only a lookup in each table.
joinWorkerEdges ::
  IntMap Int ->
  IntMap Int ->
  [(Int, [Int])] ->
  IntMap [Int] ->
  IntMap [Int]
joinWorkerEdges widths cycles rows joined = case rows of
  [] -> joined
  (from, targets) : rest ->
    let width = IM.findWithDefault 0 from widths
        component = IM.findWithDefault from from cycles
        add edges to =
          if from == to
            then edges
            else
              if width
                == IM.findWithDefault 0 to widths
                || component
                == IM.findWithDefault to to cycles
                then IM.insertWith L.append to [from] (IM.insertWith L.append from [to] edges)
                else edges
        next = L.foldlStrict add joined targets
     in seq next (joinWorkerEdges widths cycles rest next)

-- Eligible edges are undirected. Visit each connected component once,
-- remembering only widths that exceed a member's own canonical width.
workerComponentWidths :: IntMap Int -> IntMap [Int] -> IntMap Int
workerComponentWidths widths edges =
  let gather pending seen members largest = case pending of
        [] -> (seen, members, largest)
        key : rest ->
          if IS.member key seen
            then gather rest seen members largest
            else
              let width = IM.findWithDefault 0 key widths
                  next = IS.insert key seen
                  size = L.max largest width
               in seq
                    next
                    ( seq
                        size
                        ( gather
                            (L.append (IM.findWithDefault [] key edges) rest)
                            next
                            ((key, width) : members)
                            size
                        )
                    )
      components pending seen raised = case pending of
        [] -> raised
        key : rest ->
          if IS.member key seen
            then components rest seen raised
            else case gather [key] seen [] 0 of
              (next, members, largest) ->
                let record result (member, width) =
                      if width == largest
                        then result
                        else IM.insert member largest result
                    result = L.foldlStrict record raised members
                 in seq result (components rest next result)
   in components (IM.keys edges) IS.empty IM.empty

publishWorkerWidths ::
  Map XName XName ->
  IntMap Int ->
  IntMap Int ->
  [(XName, A.WorkerFunction)] ->
  IntMap Int ->
  IntMap Int
publishWorkerWidths aliases widths raised pending sizes = case pending of
  [] -> sizes
  (name, f) : rest ->
    let key = O.nameId (M.findWithDefault O.compareName name name aliases)
        logical = L.length (A.captures f) + L.length (A.parameters f)
        desired = IM.findWithDefault (IM.findWithDefault logical key widths) key raised
        next = if desired == logical then sizes else IM.insert (O.nameId name) (desired - logical) sizes
     in seq next (publishWorkerWidths aliases widths raised rest next)

padWorker :: Output -> XName -> [String] -> [String]
padWorker state name values =
  let extra = workerPadding state (O.nameId name)
   in if extra == 0 then values else L.append values (L.replicate extra "ptr null")

liveWorkerSlot :: Map XName CGBinding -> Bool
liveWorkerSlot scope =
  M.foldr
    ( \binding found -> case binding of
        CGSlot _ _ -> True
        _ -> found
    )
    False
    scope

emitWorkerAt :: String -> XName -> A.WorkerFunction -> Build String
emitWorkerAt = emitWorkerEntry Nothing

emitWorkerEntry :: Maybe WorkerResume -> String -> XName -> A.WorkerFunction -> Build String
emitWorkerEntry deferred symbol name f =
  do
    let names = L.append (A.captures f) (A.parameters f)
    let registers = L.map (\i -> ("%a" ++ showInt i)) (L.range 0 (L.length names - 1))
    seen <- gets (\state -> S.member compareString symbol (workers state))
    if seen
      then cgPure ()
      else do
        modify (\state -> withWorkers (S.insert compareString symbol (workers state)) state)
        inline <- gets inlinePrimitives
        native <- gets (\state -> S.member O.compareName name (numericKernels state))
        if native then modify (withInlinePrimitives False) else cgPure ()
        let scope =
              M.fromList
                O.compareName
                ( L.zipWith
                    ( \n register ->
                        (n, CGWorkerArgument register (S.member O.compareName n (A.strict f)))
                    )
                    names
                    registers
                )
        state <- get
        let keepWorker =
              wrapsCapturedFunction state names (A.functionBody f)
                || ( largeWorkerModule state
                       && hasBranchTailTransfer state name (L.length names) (A.functionBody f)
                   )
        let logical = L.length names
            extra = workerPadding state (O.nameId name)
            formals =
              if extra == 0
                then L.map pointer registers
                else
                  L.append
                    (L.map pointer registers)
                    (L.map (\i -> "ptr %pad" ++ showInt i) (L.range 0 (extra - 1)))
            linkage = case deferred of
              Nothing -> if startsWith "@mlf.worker." symbol then "define private " else "define dso_local "
              Just _ -> "define private "
        definitionBodyForWorker
          linkage
          keepWorker
          "ptr"
          symbol
          formals
          ( case deferred of
              Nothing ->
                case lookupDirectWWSpec state name of
                  Just spec -> do
                    raw <- invokeWW scope name f spec (L.map IR.CVar (A.parameters f))
                    val <- case WW.wsReturn spec of
                      WW.ReturnDouble -> boxDoubleVal raw
                      _ -> cgPure raw
                    emit ("  ret ptr " ++ val)
                  Nothing ->
                    finishWorkerSized (logical, logical + extra) scope (A.functionBody f)
              Just parameter ->
                finishTransfer
                  (ResumeWorker name parameter symbol)
                  (logical, logical + extra)
                  Nothing
                  scope
                  (A.functionBody f)
          )
        modify (withInlinePrimitives inline)
    cgPure symbol

-- =========================================================================
-- Mini-STG First-Class Join Points Lowering (M1: CJoin / CJoinRec / CJump)
-- =========================================================================
-- Record that a bound variable has been forced to WHNF `val` on the current dominating path.
-- Preserves `CGSlot` so `liveWorkerSlot` keeps guarding extra-arity musttail transfers, while
-- storing the forced WHNF pointer into `slot` and marking `CGSlot slot True` so subsequent
-- `readyName` / `isProvenWhnf` / `lookupName` / `bindingOperand` see WHNF directly.
markForcedScope :: XName -> String -> Map XName CGBinding -> Build (Map XName CGBinding)
markForcedScope name val scope =
  case M.lookup O.compareName name scope of
    -- Imports live in static slots outside the lexical scope. A force
    -- can leave an updated thunk in the slot. Retain its result on this
    -- path so a strict field gets the WHNF pointer the reader expects.
    Nothing -> do
      state <- get
      case lookupStaticGlobal state name of
        Just _ -> cgPure (M.insert O.compareName name (CGBinding val True) scope)
        Nothing -> cgPure scope
    Just (CGSlot slot forced) ->
      if forced
        then cgPure scope
        else do
          emit ("  store volatile ptr " ++ val ++ ", ptr " ++ slot ++ ", align 8")
          cgPure (M.insert O.compareName name (CGSlot slot True) scope)
    Just (CGUnboxedDouble _) -> cgPure scope
    Just (CGUnboxedInt _) -> cgPure scope
    Just (CGUnboxedProd _ _) -> cgPure scope
    Just _ -> cgPure (M.insert O.compareName name (CGBinding val True) scope)

markForcedExpr :: IR.CoreExpr -> String -> Map XName CGBinding -> Build (Map XName CGBinding)
markForcedExpr expr val scope =
  case expr of
    IR.CVar x -> markForcedScope x val scope
    _ -> cgPure scope

-- Physical LLVM PHI representation for a join parameter.
-- Type-level RuntimeRep on CJoin/CJoinRec preserves RepInt/RepBool/RepDouble
-- for CoreLint and ScalarHint, while Codegen only unboxes join parameters
-- that are BOTH strictly demanded in joinStrictOrder AND RepDouble.
-- Lazy parameters and RepBool/RepInt stay boxed ptr (preserving laziness and
-- avoiding invalid `phi i1` on tagged-pointer Bool values).
joinPhysicalRep :: IntSet -> Int -> IR.RuntimeRep -> IR.RuntimeRep
joinPhysicalRep strictSet idx rep =
  case rep of
    IR.RepDouble -> if IS.member idx strictSet then IR.RepDouble else IR.RepPtr
    _ -> IR.RepPtr

joinTypedParams :: IntSet -> [(IR.RuntimeRep, XName)] -> [String] -> [(String, String)]
joinTypedParams strictSet params pRegs =
  L.zipWith
    ( \(idx, (rep, _)) reg ->
        (Core.coreRepLlvmType (joinPhysicalRep strictSet idx rep), reg)
    )
    (L.zip (L.range 0 (L.length params - 1)) params)
    pRegs

bindJoinParams :: Map XName CGBinding -> [XName] -> [String] -> IntSet -> Map XName CGBinding
bindJoinParams scope pNames pRegs strictSet =
  bindJoinParamsTyped scope (L.map (\p -> (IR.RepPtr, p)) pNames) pRegs strictSet

bindJoinParamsTyped :: Map XName CGBinding -> [(IR.RuntimeRep, XName)] -> [String] -> IntSet -> Map XName CGBinding
bindJoinParamsTyped scope params pRegs strictSet =
  L.foldlStrict
    ( \acc (idx, ((rep, p), reg)) ->
        let binding =
              case joinPhysicalRep strictSet idx rep of
                IR.RepDouble -> CGUnboxedDouble reg
                IR.RepInt -> CGUnboxedInt reg
                _ -> CGBinding reg (IS.member idx strictSet)
         in M.insert O.compareName p binding acc
    )
    scope
    (L.zip (L.range 0 (L.length params - 1)) (L.zip params pRegs))

prepareJoinArgsTyped :: Map XName CGBinding -> [String] -> [Int] -> [IR.CoreExpr] -> Build [String]
prepareJoinArgsTyped scope paramTypes strictOrder args = do
  let evalByType ty arg =
        if eqString ty "double"
          then evaluateDouble scope arg
          else
            if eqString ty "i64"
              then do p <- evaluate scope arg; unboxInt64Ptr p
              else evaluate scope arg
  evaluatedMap <-
    L.foldM
      ( \acc idx ->
          case L.at idx args of
            Just arg -> do
              let ty = L.fromMaybe "ptr" (L.at idx paramTypes)
              v <- evalByType ty arg
              cgPure (IM.insert idx v acc)
            Nothing -> cgPure acc
      )
      IM.empty
      strictOrder
  L.mapM
    ( \(idx, arg) ->
        case IM.lookup idx evaluatedMap of
          Just v -> cgPure v
          Nothing ->
            let ty = L.fromMaybe "ptr" (L.at idx paramTypes)
             in if eqString ty "double" || eqString ty "i64"
                  then evalByType ty arg
                  else thunk scope arg
    )
    (L.zip (L.range 0 (L.length args - 1)) args)

emitCoreJump :: Map XName CGBinding -> XName -> [IR.CoreExpr] -> Build ()
emitCoreJump scope j args = do
  target <- lookupJoinTarget (O.nameId j)
  case target of
    Nothing -> failure ("LLVM unbound join target " ++ showInt (O.nameId j))
    Just (JoinTarget jLbl typedParams sOrder) -> do
      vals <- prepareJoinArgsTyped scope (L.map L.fst typedParams) sOrder args
      predBlock <- gets block
      recordJoinIncoming (O.nameId j) predBlock vals
      emit ("  br label %" ++ jLbl)

allocateJoinExitTyped :: String -> Build (Int, String, String)
allocateJoinExitTyped ty = do
  n <- gets serial
  modify (withSerial (L.advanceIdentity n 1))
  let exitId = 0 - (n + 1)
  exitLbl <- fresh "join.exit."
  exitReg <- fresh "%jout."
  registerJoinTargetTyped exitId exitLbl [(ty, exitReg)] []
  cgPure (exitId, exitLbl, exitReg)

allocateJoinExit :: Build (Int, String, String)
allocateJoinExit = allocateJoinExitTyped "ptr"

popPendingDemands :: Maybe A.LetDemands -> Maybe A.LetDemands
popPendingDemands pending =
  case pending of
    Just (A.LetDemands _ rest) -> rest
    Nothing -> Nothing

-- True iff `expression` contains a join point or jump in its own control-flow
-- spine (never crossing into nested lambdas, let/letrec RHSs, or case scrutinees,
-- which evaluate independently).
hasTailJoin :: IR.CoreExpr -> Bool
hasTailJoin expression =
  case expression of
    IR.CJoin _ _ _ _ _ -> True
    IR.CJoinRec _ _ _ -> True
    IR.CJump _ _ -> True
    IR.CLet n _ rhs body ->
      if isCoreReturnAlias n body then hasTailJoin rhs else hasTailJoin body
    IR.CLetRec _ body -> hasTailJoin body
    IR.CCase _ _ _ alts -> L.any (\(IR.CoreAlt _ b) -> hasTailJoin b) alts
    IR.CApp _ _ ->
      case O.applications expression of
        (IR.CPrim PIfThenElse, [_, yes, no]) -> hasTailJoin yes || hasTailJoin no
        (IR.CPrim PSeq, [_, next]) -> hasTailJoin next
        _ -> False
    _ -> False

-- Lower join-bearing pure expressions in value position into a continuation `cont`.
finishJoinValue :: (String -> Build ()) -> Map XName CGBinding -> IR.CoreExpr -> Build ()
finishJoinValue cont = finishJoinValueWithDemands False cont Nothing

finishJoinValueWithDemands ::
  Bool ->
  (String -> Build ()) ->
  Maybe A.LetDemands ->
  Map XName CGBinding ->
  IR.CoreExpr ->
  Build ()
finishJoinValueWithDemands spineKnown cont demands scope expr =
  let finish = finishJoinValue cont
      finishKnown = finishJoinValueWithDemands True cont Nothing
   in if L.not spineKnown && L.not (hasTailJoin expr)
        then do
          v <- evaluateNoTailJoin scope expr
          cont v
        else case expr of
          IR.CJoin IR.JoinPure j params rhs body -> do
            saved <- get
            jLbl <- fresh "join."
            pRegs <- L.mapM (\_ -> fresh "%jp.") params
            let pNames = L.map L.snd params
                sOrder = Core.joinStrictOrder pNames rhs
                strictSet = IS.fromList sOrder
                typedParams = joinTypedParams strictSet params pRegs
            registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
            finish scope body
            cnt <- joinIncomingCount (O.nameId j)
            if cnt > 0
              then do
                modify (restoreBranchCaches saved)
                label jLbl
                if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
                let rhsScope = bindJoinParamsTyped scope params pRegs strictSet
                finish rhsScope rhs
              else cgPure ()
          IR.CJoinRec IR.JoinPure defs body -> do
            saved <- get
            plans <-
              L.mapM
                ( \(j, params, rhs) -> do
                    jLbl <- fresh "joinrec."
                    pRegs <- L.mapM (\_ -> fresh "%jp.") params
                    let pNames = L.map L.snd params
                        sOrder = Core.joinStrictOrder pNames rhs
                        typedParams = joinTypedParams (IS.fromList sOrder) params pRegs
                    registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
                    cgPure (j, params, rhs, jLbl, (pRegs, sOrder))
                )
                defs
            finish scope body
            L.mapM_
              ( \(j, params, rhs, jLbl, (pRegs, sOrder)) -> do
                  modify (restoreBranchCaches saved)
                  loopLabel jLbl
                  if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
                  let rhsScope = bindJoinParamsTyped scope params pRegs (IS.fromList sOrder)
                  finish rhsScope rhs
              )
              plans
          IR.CJoin IR.JoinST _ _ _ _ ->
            failure "LLVM internal error: JoinST outside runST context"
          IR.CJoinRec IR.JoinST _ _ ->
            failure "LLVM internal error: JoinRec ST outside runST context"
          IR.CJoin IR.JoinIO _ _ _ _ ->
            failure "LLVM internal error: JoinIO outside PIOBind continuation"
          IR.CJoinRec IR.JoinIO _ _ ->
            failure "LLVM internal error: JoinRec IO outside PIOBind continuation"
          IR.CJump j args -> emitCoreJump scope j args
          IR.CLet n _ rhs body -> do
            state <- get
            let fs = functions state
            if M.member O.compareName n fs
              then finishJoinValueWithDemands True cont (popPendingDemands demands) scope body
              else
                if isCoreReturnAlias n body
                  then finishKnown scope rhs
                  else case matchLetCprCase state n rhs body of
                    Just match -> finishLetCprCase finish scope match
                    Nothing -> emitDemandedLet demands fs scope n rhs body (finishJoinValueWithDemands True cont)
          IR.CLetRec defs body -> do
            recursive <- recursiveBindings scope defs body
            finishKnown recursive body
          IR.CCase scrut mb _ alts ->
            case IR.isSeqCore expr of
              Just (first, second) ->
                case first of
                  IR.CVar x ->
                    if isUnboxedVarBinding scope x
                      then finishKnown scope second
                      else do
                        v <- evaluate scope first
                        scope' <- markForcedExpr first v scope
                        finishKnown scope' second
                  _ -> do
                    v <- evaluate scope first
                    scope' <- markForcedExpr first v scope
                    finishKnown scope' second
              Nothing ->
                case lookupUnboxedProd scope scrut of
                  Just (ctor, fMap) -> dispatchUnboxedProd finish scope ctor fMap mb alts
                  Nothing -> do
                    state <- get
                    case mb of
                      Nothing ->
                        case matchCprCase state scrut alts of
                          Just match -> finishScrutineeCprCase finish scope match alts
                          Nothing -> finishCase finish scope scrut Nothing alts
                      Just _ -> finishCase finish scope scrut mb alts
          _ ->
            case O.applications expr of
              (IR.CPrim PIfThenElse, [cond, yes, no]) -> do
                v <- evaluate scope cond
                test <- result ("icmp eq ptr " ++ v ++ ", " ++ immediate 6)
                finishChoice test (finish scope yes) (finish scope no)
              (IR.CPrim PSeq, [first, second]) ->
                case first of
                  IR.CVar x ->
                    if isUnboxedVarBinding scope x
                      then finishKnown scope second
                      else do
                        v <- evaluate scope first
                        scope' <- markForcedExpr first v scope
                        finishKnown scope' second
                  _ -> do
                    v <- evaluate scope first
                    scope' <- markForcedExpr first v scope
                    finishKnown scope' second
              _ -> do
                v <- evaluate scope expr
                cont v

-- Unified immediate ST execution (JoinST/JoinPure, inline state-array helpers,
-- stateWorker musttail, let-peeled stBind continuations). Straight-line bind
-- LHSs chain directly in CPS; branching LHSs merge once via executeSTVal.
executeSTVal :: String -> Map XName CGBinding -> IR.CoreExpr -> Build String
executeSTVal fuel scope expr = do
  saved <- get
  (exitId, exitLbl, exitReg) <- allocateJoinExit
  let jumpExit v = do
        predBlock <- gets block
        recordJoinIncoming exitId predBlock [v]
        emit ("  br label %" ++ exitLbl)
  executeSTCoreCont Nothing fuel False Nothing jumpExit scope expr
  modify (restoreBranchCaches saved)
  label exitLbl
  emitJoinPhiPlaceholder exitId
  cgPure exitReg

isPeeledSTLam :: IR.CoreExpr -> Bool
isPeeledSTLam expr =
  case expr of
    IR.CLam _ _ _ -> True
    IR.CLet _ _ _ inner -> isPeeledSTLam inner
    IR.CLetRec _ inner -> isPeeledSTLam inner
    _ -> False

executeSTCoreCont ::
  Maybe (Int, String) ->
  String ->
  Bool ->
  Maybe A.LetDemands ->
  (String -> Build ()) ->
  Map XName CGBinding ->
  IR.CoreExpr ->
  Build ()
executeSTCoreCont tailInfo fuel joinOnBranch pending cont scope expr =
  case expr of
    IR.CJoin kind j params rhs body ->
      if joinOnBranch
        then do v <- executeSTVal fuel scope expr; cont v
        else case kind of
          IR.JoinIO -> failure "LLVM internal error: JoinIO inside runST context"
          _ -> do
            saved <- get
            jLbl <- fresh "join.st."
            pRegs <- L.mapM (\_ -> fresh "%jp.") params
            let sOrder = Core.joinStrictOrder (L.map L.snd params) rhs
                strictSet = IS.fromList sOrder
            registerJoinTargetTyped (O.nameId j) jLbl (joinTypedParams strictSet params pRegs) sOrder
            executeSTCoreCont tailInfo fuel False Nothing cont scope body
            cnt <- joinIncomingCount (O.nameId j)
            if cnt > 0
              then do
                modify (restoreBranchCaches saved)
                label jLbl
                if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
                executeSTCoreCont tailInfo fuel False Nothing cont (bindJoinParamsTyped scope params pRegs strictSet) rhs
              else cgPure ()
    IR.CJoinRec kind defs body ->
      if joinOnBranch
        then do v <- executeSTVal fuel scope expr; cont v
        else case kind of
          IR.JoinIO -> failure "LLVM internal error: JoinRec IO inside runST context"
          _ -> do
            saved <- get
            plans <-
              L.mapM
                ( \(j, params, rhs) -> do
                    jLbl <- fresh "joinrec.st."
                    pRegs <- L.mapM (\_ -> fresh "%jp.") params
                    let sOrder = Core.joinStrictOrder (L.map L.snd params) rhs
                    registerJoinTargetTyped (O.nameId j) jLbl (joinTypedParams (IS.fromList sOrder) params pRegs) sOrder
                    cgPure (j, params, rhs, jLbl, (pRegs, sOrder))
                )
                defs
            executeSTCoreCont tailInfo fuel False Nothing cont scope body
            L.mapM_
              ( \(j, params, rhs, jLbl, (pRegs, sOrder)) -> do
                  modify (restoreBranchCaches saved)
                  loopLabel jLbl
                  if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
                  executeSTCoreCont tailInfo fuel False Nothing cont (bindJoinParamsTyped scope params pRegs (IS.fromList sOrder)) rhs
              )
              plans
    IR.CJump j args -> emitCoreJump scope j args
    IR.CLet n _ rhs body ->
      let runLet = do
            fs <- gets functions
            if M.member O.compareName n fs
              then executeSTCoreCont tailInfo fuel joinOnBranch (popPendingDemands pending) cont scope body
              else
                emitDemandedLet
                  pending
                  fs
                  scope
                  n
                  rhs
                  body
                  (\rest sc b -> executeSTCoreCont tailInfo fuel joinOnBranch rest cont sc b)
       in case O.applications body of
            (IR.CPrim PSTBind, [IR.CVar use, next]) ->
              if O.eqName n use && (case occursFreeInCoreBounded 2048 n next of Just False -> True; _ -> False)
                then
                  executeSTCoreCont
                    tailInfo
                    fuel
                    joinOnBranch
                    Nothing
                    cont
                    scope
                    (IR.CApp (IR.CApp (IR.CPrim PSTBind) rhs) next)
                else runLet
            _ -> case body of
              IR.CVar use ->
                if O.eqName n use
                  then executeSTCoreCont tailInfo fuel joinOnBranch Nothing cont scope rhs
                  else runLet
              _ -> runLet
    IR.CLetRec defs body -> do
      recursive <- recursiveBindings scope defs body
      executeSTCoreCont tailInfo fuel joinOnBranch Nothing cont recursive body
    IR.CCase scrut mb _ alts ->
      case IR.isSeqCore expr of
        Just (first, second) -> do
          v <- evaluate scope first
          scope' <- markForcedExpr first v scope
          executeSTCoreCont tailInfo fuel joinOnBranch Nothing cont scope' second
        Nothing ->
          if joinOnBranch
            then do v <- executeSTVal fuel scope expr; cont v
            else finishCase (executeSTCoreCont tailInfo fuel False Nothing cont) scope scrut mb alts
    _ -> do
      fs <- gets functions
      let fallback = do
            action <- evaluate scope expr
            v <- call "@mlf_execute_st_lazy" (args1 (pointer action))
            cont v
      case O.applications expr of
        (IR.CPrim PIfThenElse, [cond, yes, no]) ->
          if joinOnBranch
            then do v <- executeSTVal fuel scope expr; cont v
            else do
              v <- evaluate scope cond
              test <- result ("icmp eq ptr " ++ v ++ ", " ++ immediate 6)
              finishChoice
                test
                (executeSTCoreCont tailInfo fuel False Nothing cont scope yes)
                (executeSTCoreCont tailInfo fuel False Nothing cont scope no)
        (IR.CPrim PSeq, [first, next]) -> do
          v <- evaluate scope first
          scope' <- markForcedExpr first v scope
          executeSTCoreCont tailInfo fuel joinOnBranch Nothing cont scope' next
        (IR.CPrim PSTBind, [act, contExpr]) ->
          let peelCont contScope v cExpr =
                case cExpr of
                  IR.CLam x _ next ->
                    let nextScope = M.insert O.compareName x (CGBinding v (stActionProducesWhnf act)) contScope
                     in seq nextScope (executeSTCoreCont tailInfo fuel joinOnBranch Nothing cont nextScope next)
                  IR.CLet n _ rhs inner ->
                    if M.member O.compareName n fs
                      then peelCont contScope v inner
                      else do
                        pair <- thunkWithReady contScope rhs
                        let rVal = L.fst pair
                            rReady = L.snd pair || isStaticConstantOperand rVal
                            nextScope = M.insert O.compareName n (CGBinding rVal rReady) contScope
                        seq nextScope (peelCont nextScope v inner)
                  IR.CLetRec defs inner -> do
                    recursive <- recursiveBindings contScope defs inner
                    seq recursive (peelCont recursive v inner)
                  _ -> failure "LLVM internal error: peeled ST continuation missing lambda"
              afterAct v =
                if isPeeledSTLam contExpr
                  then peelCont scope v contExpr
                  else do
                    continuation <- thunk scope contExpr
                    following <- callPrivateHelper "@mlf.application.inline" (args2 (pointer continuation) (pointer v))
                    r <- call "@mlf_execute_st_lazy" (args1 (pointer following))
                    cont r
           in executeSTCoreCont Nothing fuel True Nothing afterAct scope act
        (IR.CPrim PSTReturn, [val]) -> do v <- thunk scope val; cont v
        (IR.CVar n, args) ->
          case M.lookup O.compareName n fs of
            Just f ->
              if L.length args == L.length (A.parameters f)
                then do
                  symbol <- stateWorker n f
                  prepared <- workerArguments scope f args
                  let allArgs = L.append (L.fst prepared) (L.snd prepared)
                      argPtrs = L.map pointer allArgs
                      nonTail = do v <- call symbol (("i64 " ++ fuel) : argPtrs); cont v
                  case tailInfo of
                    Just (arity, tailFuel) ->
                      if L.length allArgs == arity
                        then do
                          v <- mustTailPointer symbol (("i64 " ++ tailFuel) : argPtrs)
                          emit ("  ret ptr " ++ v)
                        else nonTail
                    Nothing -> nonTail
                else fallback
            Nothing -> fallback
        (IR.CPrim p, args) ->
          case stateHelper p of
            Just (symbol, strict) ->
              if L.length args == L.length strict
                then do
                  values <-
                    L.mapM
                      (\(demanded, arg) -> if demanded then evaluate scope arg else thunk scope arg)
                      (L.zip strict args)
                  v <- case p of
                    PReadSTArray -> stateArray p values
                    PWriteSTArray -> do skipWb <- canSkipSTWriteBarrier scope args; stateArrayWithWb skipWb p values
                    PLengthSTArray -> stateArray p values
                    _ -> call symbol (L.map pointer values)
                  cont v
                else fallback
            Nothing -> fallback
        _ -> fallback

-- Multi-shot-safe environment builder for NATIVE_IO / NATIVE_IO_VALUE.
-- Paired with readClosureEnvironment True (never clears env slots).
nativeIOEnv :: Map XName CGBinding -> [XName] -> Build String
nativeIOEnv scope captures =
  case captures of
    [] -> cgPure "null"
    [only] -> do
      binding <- lookupName scope only
      bindingOperand binding
    _ -> environment scope captures

-- Mode 1 Direct-IO Value worker: executes direct-IO primitives / DirectIOVal
-- callees directly and returns the resulting value a (PIOReturn stays lazy).
ioValWorker :: XName -> A.WorkerFunction -> Build String
ioValWorker name f = do
  let symbol = "@mlf.io.val." ++ showInt (O.nameId name)
      names = L.append (A.captures f) (A.parameters f)
      registers = L.map (\i -> "%a" ++ showInt i) (L.range 0 (L.length names - 1))
  seen <- gets (\state -> S.member compareString symbol (workers state))
  if seen
    then cgPure ()
    else do
      modify (\state -> withWorkers (S.insert compareString symbol (workers state)) state)
      let scope =
            M.fromList
              O.compareName
              ( L.zipWith
                  ( \n register ->
                      (n, CGWorkerArgument register (S.member O.compareName n (A.strict f)))
                  )
                  names
                  registers
              )
      definitionBody
        symbol
        (L.map pointer registers)
        ( executeIOValCoreCont
            (Just (L.length names))
            Nothing
            (\v -> emit ("  ret ptr " ++ v))
            scope
            (A.functionBody f)
        )
  cgPure symbol

-- Mode 2 Direct-IO Action/CPS worker: executes leading direct-IO steps inline
-- (with equal-arity musttail) and returns the tail IO a action to mlf_run's
-- NATIVE_IO trampoline without modifying the IO exception stack.
ioActWorker :: XName -> A.WorkerFunction -> Build String
ioActWorker name f = do
  let symbol = "@mlf.io.act." ++ showInt (O.nameId name)
      names = L.append (A.captures f) (A.parameters f)
      registers = L.map (\i -> "%a" ++ showInt i) (L.range 0 (L.length names - 1))
  seen <- gets (\state -> S.member compareString symbol (workers state))
  if seen
    then cgPure ()
    else do
      modify (\state -> withWorkers (S.insert compareString symbol (workers state)) state)
      let scope =
            M.fromList
              O.compareName
              ( L.zipWith
                  ( \n register ->
                      (n, CGWorkerArgument register (S.member O.compareName n (A.strict f)))
                  )
                  names
                  registers
              )
      definitionBody
        symbol
        (L.map pointer registers)
        (executeIOActionCoreWith (Just (L.length names)) Nothing scope (A.functionBody f))
  cgPure symbol

-- Lower PIOBind act (\x -> next):
--   1) Both act and next are DirectIOVal -> 1 NATIVE_IO_VALUE (multi-shot safe)
--   2) act is DirectIOVal, next is general/CPS/JoinIO -> 1 NATIVE_IO (multi-shot safe)
--   3) act is non-direct (e.g. readFile / catchIOError) -> IO_BIND act (\x -> executeIOActionCore next)
emitIOBindCore :: Map XName CGBinding -> IR.CoreExpr -> XName -> IR.CoreExpr -> Build String
emitIOBindCore scope act x next = do
  state <- get
  let activeIds = joinTargetIds state
      ioModes = directIOModes state
  if Core.hasJumpTo activeIds act || Core.hasJumpTo activeIds next
    then failure "LLVM internal error: PIOBind continuation captures enclosing join target"
    else
      if Core.isDirectIOActionWith ioModes act
        then do
          let freeAll = S.union O.compareName (IR.free act) (S.delete O.compareName x (IR.free next))
              captures = S.toList (A.neededFreeExcluding (staticExcluded state) (functions state) freeAll)
          if Core.isDirectIOActionWith ioModes next
            then do
              code <- fresh "@mlf.io.val.entry."
              definitionBody
                code
                (args2 "ptr %env" "ptr %arg")
                ( do
                    savedScope <- readClosureEnvironment True captures
                    v <- executeIOValCoreVal savedScope act
                    let local = M.insert O.compareName x (CGBinding v False) savedScope
                    executeIOValCoreCont Nothing Nothing (\r -> emit ("  ret ptr " ++ r)) local next
                )
              env <- nativeIOEnv scope captures
              call "@mlf_native_io_value" (args2 (pointer code) (pointer env))
            else do
              code <- fresh "@mlf.io.act.entry."
              definitionBody
                code
                (args2 "ptr %env" "ptr %arg")
                ( do
                    savedScope <- readClosureEnvironment True captures
                    v <- executeIOValCoreVal savedScope act
                    let local = M.insert O.compareName x (CGBinding v False) savedScope
                    executeIOActionCoreWith Nothing Nothing local next
                )
              env <- nativeIOEnv scope captures
              call "@mlf_native_io" (args2 (pointer code) (pointer env))
        else do
          actVal <- thunk scope act
          let captures =
                S.toList
                  ( A.neededFreeExcluding
                      (staticExcluded state)
                      (functions state)
                      (S.delete O.compareName x (IR.free next))
                  )
          code <- fresh "@mlf.io."
          definitionBody
            code
            (args2 "ptr %env" "ptr %arg")
            ( do
                savedScope <- readClosureEnvironment True captures
                let local = M.insert O.compareName x (CGBinding "%arg" False) savedScope
                executeIOActionCoreWith Nothing Nothing local next
            )
          contClosure <-
            if L.null captures
              then staticClosureConstant code
              else emitClosure scope code captures
          call "@mlf_prim2" (args3 (number (P.primitiveCode PIOBind)) (pointer actVal) (pointer contClosure))

executeIOActionCore :: Map XName CGBinding -> IR.CoreExpr -> Build ()
executeIOActionCore = executeIOActionCoreWith Nothing Nothing

executeIOActionCoreWith :: Maybe Int -> Maybe A.LetDemands -> Map XName CGBinding -> IR.CoreExpr -> Build ()
executeIOActionCoreWith tailArity pending scope expr =
  case expr of
    IR.CJoin kind j params rhs body ->
      case kind of
        IR.JoinST -> failure "LLVM internal error: JoinST inside JoinIO context"
        _ -> do
          saved <- get
          jLbl <- fresh "join.io."
          pRegs <- L.mapM (\_ -> fresh "%jp.") params
          let pNames = L.map L.snd params
              sOrder = Core.joinStrictOrder pNames rhs
              strictSet = IS.fromList sOrder
              typedParams = joinTypedParams strictSet params pRegs
          registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
          executeIOActionCoreWith tailArity Nothing scope body
          cnt <- joinIncomingCount (O.nameId j)
          if cnt > 0
            then do
              modify (restoreBranchCaches saved)
              label jLbl
              if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
              let rhsScope = bindJoinParamsTyped scope params pRegs strictSet
              executeIOActionCoreWith tailArity Nothing rhsScope rhs
            else cgPure ()
    IR.CJoinRec kind defs body ->
      case kind of
        IR.JoinST -> failure "LLVM internal error: JoinRec ST inside JoinIO context"
        _ -> do
          saved <- get
          plans <-
            L.mapM
              ( \(j, params, rhs) -> do
                  jLbl <- fresh "joinrec.io."
                  pRegs <- L.mapM (\_ -> fresh "%jp.") params
                  let pNames = L.map L.snd params
                      sOrder = Core.joinStrictOrder pNames rhs
                      typedParams = joinTypedParams (IS.fromList sOrder) params pRegs
                  registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
                  cgPure (j, params, rhs, jLbl, (pRegs, sOrder))
              )
              defs
          executeIOActionCoreWith tailArity Nothing scope body
          L.mapM_
            ( \(j, params, rhs, jLbl, (pRegs, sOrder)) -> do
                modify (restoreBranchCaches saved)
                loopLabel jLbl
                if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
                let rhsScope = bindJoinParamsTyped scope params pRegs (IS.fromList sOrder)
                executeIOActionCoreWith tailArity Nothing rhsScope rhs
            )
            plans
    IR.CJump j args -> emitCoreJump scope j args
    IR.CLet n _ rhs body -> do
      fs <- gets functions
      if M.member O.compareName n fs
        then executeIOActionCoreWith tailArity (popPendingDemands pending) scope body
        else emitDemandedLet pending fs scope n rhs body (executeIOActionCoreWith tailArity)
    IR.CLetRec defs body -> do
      recursive <- recursiveBindings scope defs body
      executeIOActionCoreWith tailArity Nothing recursive body
    IR.CCase scrut mb _ alts ->
      case IR.isSeqCore expr of
        Just (first, second) -> do
          v <- evaluate scope first
          scope' <- markForcedExpr first v scope
          executeIOActionCoreWith tailArity Nothing scope' second
        Nothing -> finishCase (executeIOActionCoreWith tailArity Nothing) scope scrut mb alts
    IR.CPrim p ->
      if Core.isDirectIOPrimitive p 0
        then do
          v <- executeIOValPrim scope p []
          res <- call "@mlf_prim1" (args2 (number (P.primitiveCode PIOReturn)) (pointer v))
          emit ("  ret ptr " ++ res)
        else do
          actVal <- evaluate scope expr
          emit ("  ret ptr " ++ actVal)
    _ -> do
      state <- get
      let fs = functions state
          ioModes = directIOModes state
      case O.applications expr of
        (IR.CPrim PIfThenElse, [cond, yes, no]) -> do
          v <- evaluate scope cond
          test <- result ("icmp eq ptr " ++ v ++ ", " ++ immediate 6)
          finishChoice
            test
            (executeIOActionCoreWith tailArity Nothing scope yes)
            (executeIOActionCoreWith tailArity Nothing scope no)
        (IR.CPrim PSeq, [first, next]) -> do
          v <- evaluate scope first
          scope' <- markForcedExpr first v scope
          executeIOActionCoreWith tailArity Nothing scope' next
        (IR.CPrim PIOBind, [act, contExpr]) ->
          case contExpr of
            IR.CLam x _ next ->
              if Core.isDirectIOActionWith ioModes act
                then do
                  v <- executeIOValCoreVal scope act
                  executeIOActionCoreWith
                    tailArity
                    Nothing
                    (M.insert O.compareName x (CGBinding v (ioActionProducesWhnf act)) scope)
                    next
                else do
                  actVal <- emitIOBindCore scope act x next
                  emit ("  ret ptr " ++ actVal)
            _ -> do
              actVal <- evaluate scope expr
              emit ("  ret ptr " ++ actVal)
        (IR.CPrim PIOReturn, [val]) -> do
          v <- thunk scope val
          res <- call "@mlf_prim1" (args2 (number (P.primitiveCode PIOReturn)) (pointer v))
          emit ("  ret ptr " ++ res)
        (IR.CPrim p, args) ->
          if Core.isDirectIOPrimitive p (L.length args)
            then do
              v <- executeIOValPrim scope p args
              res <- call "@mlf_prim1" (args2 (number (P.primitiveCode PIOReturn)) (pointer v))
              emit ("  ret ptr " ++ res)
            else do
              actVal <- evaluate scope expr
              emit ("  ret ptr " ++ actVal)
        (IR.CVar n, args) ->
          case M.lookup O.compareName n fs of
            Just g ->
              if L.length args == L.length (A.parameters g)
                then case IM.lookup (O.nameId n) ioModes of
                  Just (_, Core.DirectIOAct) -> do
                    let total = L.length (A.captures g) + L.length args
                    case tailArity of
                      Just ar ->
                        if ar == total
                          then do
                            symbol <- ioActWorker n g
                            prepared <- workerArguments scope g args
                            let allArgs = L.map pointer (L.append (L.fst prepared) (L.snd prepared))
                            v <- mustTailPointer symbol allArgs
                            emit ("  ret ptr " ++ v)
                          else do
                            -- Unequal arity: return to mlf_run NATIVE_IO trampoline for O(1) stack.
                            actVal <- evaluate scope expr
                            emit ("  ret ptr " ++ actVal)
                      Nothing -> do
                        symbol <- ioActWorker n g
                        prepared <- workerArguments scope g args
                        let allArgs = L.map pointer (L.append (L.fst prepared) (L.snd prepared))
                        v <- call symbol allArgs
                        emit ("  ret ptr " ++ v)
                  Just (_, Core.DirectIOVal) -> do
                    symbol <- ioValWorker n g
                    prepared <- workerArguments scope g args
                    let allArgs = L.map pointer (L.append (L.fst prepared) (L.snd prepared))
                    v <- call symbol allArgs
                    res <- call "@mlf_prim1" (args2 (number (P.primitiveCode PIOReturn)) (pointer v))
                    emit ("  ret ptr " ++ res)
                  Nothing -> do
                    actVal <- evaluate scope expr
                    emit ("  ret ptr " ++ actVal)
                else do
                  actVal <- evaluate scope expr
                  emit ("  ret ptr " ++ actVal)
            Nothing -> do
              actVal <- evaluate scope expr
              emit ("  ret ptr " ++ actVal)
        _ -> do
          actVal <- evaluate scope expr
          emit ("  ret ptr " ++ actVal)

executeIOArrayCore :: Map XName CGBinding -> Primitive -> [IR.CoreExpr] -> Build String
executeIOArrayCore scope p args = do
  arr <- case args of
    a : _ -> evaluate scope a
    [] -> failure "LLVM missing IO array operand"
  view <- arrayView arr
  case view of
    (len, cells) ->
      if N.lengthOperation p
        then N.tagInteger len
        else case args of
          _ : idxExpr : rest -> do
            index <- evaluate scope idxExpr
            bits <- result ("ptrtoint ptr " ++ index ++ " to i64")
            i <- result ("ashr i64 " ++ bits ++ ", 1")
            low <- result ("and i64 " ++ bits ++ ", 1")
            tag <- result ("icmp ne i64 " ++ low ++ ", 0")
            bounds <- result ("icmp ult i64 " ++ i ++ ", " ++ len)
            ok <- result ("and i1 " ++ tag ++ ", " ++ bounds)
            valid <- fresh "io.array.valid."
            invalid <- fresh "io.array.invalid."
            emit ("  br i1 " ++ ok ++ ", label %" ++ valid ++ ", label %" ++ invalid)
            label invalid
            emit "  call void @mlf_bounds_failure()"
            emit "  unreachable"
            label valid
            let isByte = P.primitiveCode p == 36 || P.primitiveCode p == 37
            address <- result ("getelementptr " ++ (if isByte then "i8" else "i64") ++ ", ptr " ++ cells ++ ", i64 " ++ i)
            case p of
              PReadByteArray -> do
                x <- result ("load i8, ptr " ++ address ++ ", align 1, !tbaa !4")
                wide <- result ("zext i8 " ++ x ++ " to i64")
                N.tagInteger wide
              PWriteByteArray ->
                case rest of
                  [valExpr] -> do
                    v <- evaluate scope valExpr
                    b <- N.numericByte v
                    emit ("  store i8 " ++ b ++ ", ptr " ++ address ++ ", align 1, !tbaa !4")
                    cgPure (immediate 12)
                  _ -> failure "LLVM missing byte write value"
              PReadIntArray -> result ("load ptr, ptr " ++ address ++ ", align 8, !tbaa !4")
              PWriteIntArray ->
                case rest of
                  [valExpr] -> do
                    v <- evaluate scope valExpr
                    -- Int values are evaluated to WHNF (63-bit tagged immediates or
                    -- oldgen/BDWGC GMP ints), never nursery-allocated: zero write barrier.
                    emit ("  store ptr " ++ v ++ ", ptr " ++ address ++ ", align 8, !tbaa !4")
                    cgPure (immediate 12)
                  _ -> failure "LLVM missing int array write value"
              PReadDoubleArray -> do
                d <- result ("load double, ptr " ++ address ++ ", align 8, !tbaa !4")
                call "@mlf_double" (args1 ("double " ++ d))
              PWriteDoubleArray ->
                case rest of
                  [valExpr] -> do
                    v <- evaluate scope valExpr
                    d <- loadWhnfAt "double" v 8
                    emit ("  store double " ++ d ++ ", ptr " ++ address ++ ", align 8, !tbaa !4")
                    cgPure (immediate 12)
                  _ -> failure "LLVM missing double array write value"
              _ -> failure "LLVM unsupported IO array primitive"
          _ -> failure "LLVM missing IO array index"

executeIOValPrim :: Map XName CGBinding -> Primitive -> [IR.CoreExpr] -> Build String
executeIOValPrim scope p args =
  if N.arrayOperation p
    then executeIOArrayCore scope p args
    else case p of
      PGetByteLine -> call "@mlf_get_byte_line" []
      PNewIntTable -> call "@mlf_new_int_table" []
      PNewByteArray -> do vs <- L.mapM (thunk scope) args; call "@mlf_new_array" (number (P.primitiveCode p) : L.map pointer vs)
      PNewIntArray -> do vs <- L.mapM (thunk scope) args; call "@mlf_new_array" (number (P.primitiveCode p) : L.map pointer vs)
      PNewDoubleArray -> do vs <- L.mapM (thunk scope) args; call "@mlf_new_array" (number (P.primitiveCode p) : L.map pointer vs)
      PByteArrayFromString -> do vs <- L.mapM (evaluate scope) args; call "@mlf_bytes_from_string" (L.map pointer vs)
      PPutBytes -> do vs <- L.mapM (thunk scope) args; call "@mlf_put_bytes" (L.map pointer vs)
      PReadIntTable -> do vs <- L.mapM (thunk scope) args; call "@mlf_read_int_table" (L.map pointer vs)
      PWriteIntTable -> do vs <- L.mapM (thunk scope) args; call "@mlf_write_int_table" (L.map pointer vs)
      _ ->
        if P.isByteIOPrimitive p
          then do
            -- Copy forces the destination fields before the source tuple.
            vs <- case p of
              PCopyByteArraySliceOrError -> L.mapM (thunk scope) args
              _ -> L.mapM (evaluate scope) args
            call ("@mlf_io_exec" ++ showInt (P.primitiveArity p)) (number (P.primitiveCode p) : L.map pointer vs)
          else failure "LLVM unsupported direct IO primitive"

executeIOValCoreVal :: Map XName CGBinding -> IR.CoreExpr -> Build String
executeIOValCoreVal scope expr =
  if L.not (IR.hasJoin expr)
    then executeIOValCoreWith Nothing scope expr
    else do
      saved <- get
      (exitId, exitLbl, exitReg) <- allocateJoinExit
      let jumpExit v = do
            predBlock <- gets block
            recordJoinIncoming exitId predBlock [v]
            emit ("  br label %" ++ exitLbl)
      executeIOValCoreCont Nothing Nothing jumpExit scope expr
      modify (restoreBranchCaches saved)
      label exitLbl
      emitJoinPhiPlaceholder exitId
      cgPure exitReg

executeIOValCore :: Map XName CGBinding -> IR.CoreExpr -> Build String
executeIOValCore = executeIOValCoreVal

executeIOValCoreWith :: Maybe A.LetDemands -> Map XName CGBinding -> IR.CoreExpr -> Build String
executeIOValCoreWith pending scope expr =
  case expr of
    IR.CLet n _ rhs body -> do
      fs <- gets functions
      if M.member O.compareName n fs
        then executeIOValCoreWith (popPendingDemands pending) scope body
        else emitDemandedLet pending fs scope n rhs body executeIOValCoreWith
    IR.CLetRec defs body -> do
      recursive <- recursiveBindings scope defs body
      executeIOValCoreWith Nothing recursive body
    IR.CCase scrut mb _ alts ->
      case IR.isSeqCore expr of
        Just (first, second) -> do
          v <- evaluate scope first
          scope' <- markForcedExpr first v scope
          executeIOValCoreWith Nothing scope' second
        Nothing -> do
          saved <- get
          (exitId, exitLbl, exitReg) <- allocateJoinExit
          let jumpArm s b = do
                v <- executeIOValCoreWith Nothing s b
                predBlock <- gets block
                recordJoinIncoming exitId predBlock [v]
                emit ("  br label %" ++ exitLbl)
          finishCase jumpArm scope scrut mb alts
          modify (restoreBranchCaches saved)
          label exitLbl
          emitJoinPhiPlaceholder exitId
          cgPure exitReg
    IR.CPrim p -> executeIOValPrim scope p []
    _ -> do
      state <- get
      let fs = functions state
          ioModes = directIOModes state
      case O.applications expr of
        (IR.CPrim PIfThenElse, [cond, yes, no]) -> do
          v <- evaluate scope cond
          test <- result ("icmp eq ptr " ++ v ++ ", " ++ immediate 6)
          choose "ptr" test (executeIOValCoreWith Nothing scope yes) (executeIOValCoreWith Nothing scope no)
        (IR.CPrim PSeq, [first, next]) -> do
          v <- evaluate scope first
          scope' <- markForcedExpr first v scope
          executeIOValCoreWith Nothing scope' next
        (IR.CPrim PIOBind, [act, contExpr]) ->
          case contExpr of
            IR.CLam x _ next -> do
              v <- executeIOValCoreWith Nothing scope act
              executeIOValCoreWith Nothing (M.insert O.compareName x (CGBinding v (ioActionProducesWhnf act)) scope) next
            _ -> failure "LLVM unsupported direct IO bind continuation"
        -- Guardrail A: PIOReturn preserves lazy operand semantics (thunk, never eager evaluate).
        (IR.CPrim PIOReturn, [val]) -> thunk scope val
        (IR.CPrim p, args) -> executeIOValPrim scope p args
        (IR.CVar n, args) ->
          case M.lookup O.compareName n fs of
            Just g ->
              if L.length args == L.length (A.parameters g)
                then case IM.lookup (O.nameId n) ioModes of
                  Just (_, Core.DirectIOVal) -> do
                    symbol <- ioValWorker n g
                    prepared <- workerArguments scope g args
                    call symbol (L.map pointer (L.append (L.fst prepared) (L.snd prepared)))
                  _ -> failure "LLVM unsupported direct IO value call"
                else failure "LLVM unsaturated direct IO value call"
            Nothing -> failure "LLVM unsupported direct IO value expression"
        _ -> failure "LLVM unsupported direct IO value expression"

executeIOValCoreCont ::
  Maybe Int ->
  Maybe A.LetDemands ->
  (String -> Build ()) ->
  Map XName CGBinding ->
  IR.CoreExpr ->
  Build ()
executeIOValCoreCont tailArity pending cont scope expr =
  case expr of
    IR.CJoin kind j params rhs body ->
      case kind of
        IR.JoinST -> failure "LLVM internal error: JoinST inside direct IO value context"
        _ -> do
          saved <- get
          jLbl <- fresh "join.io."
          pRegs <- L.mapM (\_ -> fresh "%jp.") params
          let pNames = L.map L.snd params
              sOrder = Core.joinStrictOrder pNames rhs
              strictSet = IS.fromList sOrder
              typedParams = joinTypedParams strictSet params pRegs
          registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
          executeIOValCoreCont tailArity Nothing cont scope body
          cnt <- joinIncomingCount (O.nameId j)
          if cnt > 0
            then do
              modify (restoreBranchCaches saved)
              label jLbl
              if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
              let rhsScope = bindJoinParamsTyped scope params pRegs strictSet
              executeIOValCoreCont tailArity Nothing cont rhsScope rhs
            else cgPure ()
    IR.CJoinRec kind defs body ->
      case kind of
        IR.JoinST -> failure "LLVM internal error: JoinRec ST inside direct IO value context"
        _ -> do
          saved <- get
          plans <-
            L.mapM
              ( \(j, params, rhs) -> do
                  jLbl <- fresh "joinrec.io."
                  pRegs <- L.mapM (\_ -> fresh "%jp.") params
                  let pNames = L.map L.snd params
                      sOrder = Core.joinStrictOrder pNames rhs
                      typedParams = joinTypedParams (IS.fromList sOrder) params pRegs
                  registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
                  cgPure (j, params, rhs, jLbl, (pRegs, sOrder))
              )
              defs
          executeIOValCoreCont tailArity Nothing cont scope body
          L.mapM_
            ( \(j, params, rhs, jLbl, (pRegs, sOrder)) -> do
                modify (restoreBranchCaches saved)
                loopLabel jLbl
                if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
                let rhsScope = bindJoinParamsTyped scope params pRegs (IS.fromList sOrder)
                executeIOValCoreCont tailArity Nothing cont rhsScope rhs
            )
            plans
    IR.CJump j args -> emitCoreJump scope j args
    IR.CLet n _ rhs body -> do
      fs <- gets functions
      if M.member O.compareName n fs
        then executeIOValCoreCont tailArity (popPendingDemands pending) cont scope body
        else
          emitDemandedLet
            pending
            fs
            scope
            n
            rhs
            body
            (\rest sc b -> executeIOValCoreCont tailArity rest cont sc b)
    IR.CLetRec defs body -> do
      recursive <- recursiveBindings scope defs body
      executeIOValCoreCont tailArity Nothing cont recursive body
    IR.CCase scrut mb _ alts ->
      case IR.isSeqCore expr of
        Just (first, second) -> do
          v <- evaluate scope first
          scope' <- markForcedExpr first v scope
          executeIOValCoreCont tailArity Nothing cont scope' second
        Nothing -> finishCase (executeIOValCoreCont tailArity Nothing cont) scope scrut mb alts
    IR.CPrim p -> do
      v <- executeIOValPrim scope p []
      cont v
    _ -> do
      state <- get
      let fs = functions state
          ioModes = directIOModes state
      case O.applications expr of
        (IR.CPrim PIfThenElse, [cond, yes, no]) -> do
          v <- evaluate scope cond
          test <- result ("icmp eq ptr " ++ v ++ ", " ++ immediate 6)
          finishChoice
            test
            (executeIOValCoreCont tailArity Nothing cont scope yes)
            (executeIOValCoreCont tailArity Nothing cont scope no)
        (IR.CPrim PSeq, [first, next]) -> do
          v <- evaluate scope first
          scope' <- markForcedExpr first v scope
          executeIOValCoreCont tailArity Nothing cont scope' next
        (IR.CPrim PIOBind, [act, contExpr]) ->
          case contExpr of
            IR.CLam x _ next -> do
              v <- executeIOValCoreVal scope act
              executeIOValCoreCont
                tailArity
                Nothing
                cont
                (M.insert O.compareName x (CGBinding v (ioActionProducesWhnf act)) scope)
                next
            _ -> failure "LLVM unsupported direct IO bind continuation"
        -- Guardrail A: PIOReturn preserves lazy operand semantics (thunk, never eager evaluate).
        (IR.CPrim PIOReturn, [val]) -> do
          v <- thunk scope val
          cont v
        (IR.CPrim p, args) -> do
          v <- executeIOValPrim scope p args
          cont v
        (IR.CVar n, args) ->
          case M.lookup O.compareName n fs of
            Just g ->
              if L.length args == L.length (A.parameters g)
                then case IM.lookup (O.nameId n) ioModes of
                  Just (_, Core.DirectIOVal) -> do
                    symbol <- ioValWorker n g
                    prepared <- workerArguments scope g args
                    let allVals = L.append (L.fst prepared) (L.snd prepared)
                        total = L.length allVals
                    case tailArity of
                      Just ar ->
                        if ar == total
                          then do
                            v <- mustTailPointer symbol (L.map pointer allVals)
                            emit ("  ret ptr " ++ v)
                          else do
                            v <- call symbol (L.map pointer allVals)
                            cont v
                      Nothing -> do
                        v <- call symbol (L.map pointer allVals)
                        cont v
                  _ -> failure "LLVM unsupported direct IO value call"
                else failure "LLVM unsaturated direct IO value call"
            Nothing -> failure "LLVM unsupported direct IO value expression"
        _ -> failure "LLVM unsupported direct IO value expression"

-- Keep the environment, closure and unary constructor allocations together.
-- The exact factory takes every capture directly from its boxed worker ABI.
wrapsCapturedFunction :: Output -> [XName] -> IR.CoreExpr -> Bool
wrapsCapturedFunction state arguments expression = case O.applications expression of
  (IR.CCon constructor, [arg]) ->
    case arg of
      IR.CLam binder _ body ->
        case M.lookup compareString constructor (constructors state) of
          Just (_, 1) ->
            let captures = callbackNames state binder body
             in L.not (L.null captures)
                  && L.null (L.drop 4 captures)
                  && L.all (\name -> L.elem O.eqName name arguments) captures
          _ -> False
      _ -> False
  _ -> False

finishWorkerSized :: (Int, Int) -> Map XName CGBinding -> IR.CoreExpr -> Build ()
finishWorkerSized arity scope expression = do
  state <- get
  case integerReduction state scope expression of
    Nothing -> finishOrdinarySized arity scope expression
    Just (template, start, step, count) -> do
      value <- emitIntegerReduction scope template start step count
      emit ("  ret ptr " ++ value)

-- Wrapping Int addition permits a left fold. Evaluate the leaves in their
-- original order and share one loop body when only a compact literal varies
-- as a progression. The template preserves the leaves' lazy lets and calls.
reductionLiteral :: XName
reductionLiteral = XName (0 - 9223372036854775807 - 1) "reduction literal"

integerSumLeaves :: [IR.CoreExpr] -> [IR.CoreExpr]
integerSumLeaves pending = case pending of
  [] -> []
  expression : rest -> case O.applications expression of
    (IR.CPrim PAddInt, [left, right]) -> integerSumLeaves (left : right : rest)
    _ -> expression : integerSumLeaves rest

literalTemplate :: IR.CoreExpr -> Maybe (IR.CoreExpr, Maybe Int)
literalTemplate expression =
  let intact = Just (expression, Nothing)
      combineConst first second = case first of
        Nothing -> Just second
        Just _ -> case second of Nothing -> Just first; Just _ -> Nothing
      matchPair merge left right = do
        (a, first) <- literalTemplate left
        (b, second) <- literalTemplate right
        constant <- combineConst first second
        Just (merge a b, constant)
   in case expression of
        IR.CInt n ->
          if n >= (0 - 4611686018427387904) && n < 4611686018427387904
            then Just (IR.CVar reductionLiteral, Just n)
            else Nothing
        IR.CVar n -> if O.eqName n reductionLiteral then Nothing else intact
        IR.CPrim _ -> intact
        IR.CApp f a -> matchPair IR.CApp f a
        IR.CLet n rep a b -> if O.eqName n reductionLiteral then Nothing else matchPair (IR.CLet n rep) a b
        IR.CCase subject mb rep [IR.CoreAlt pattern body] ->
          if (case mb of Just m -> O.eqName reductionLiteral m; Nothing -> False)
            || L.any (O.eqName reductionLiteral) (X.patternNames pattern)
            then Nothing
            else matchPair (\value branch -> IR.CCase value mb rep [IR.CoreAlt pattern branch]) subject body
        _ -> Nothing

matchReductionLeaf :: Output -> IR.CoreExpr -> Maybe (IR.CoreExpr, [String], Int)
matchReductionLeaf state leaf = case literalTemplate leaf of
  Just (template, Just literal) -> do
    fields <- callbackTerm state M.empty template
    Just (template, fields, literal)
  _ -> Nothing

integerReduction :: Output -> Map XName CGBinding -> IR.CoreExpr -> Maybe (IR.CoreExpr, Int, Int, Int)
integerReduction state scope expression =
  if M.member O.compareName reductionLiteral scope
    || M.member O.compareName reductionLiteral (functions state)
    then Nothing
    else case integerSumLeaves [expression] of
      first : second : rest ->
        if L.null (L.drop 5 rest)
          then Nothing
          else do
            (template, key, start) <- matchReductionLeaf state first
            (_, other, next) <- matchReductionLeaf state second
            let step = next - start
                match (preceding, count) leaf = do
                  (_, keyHere, value) <- matchReductionLeaf state leaf
                  if value == preceding + step && L.eqList eqString key keyHere
                    then let size = count + 1 in seq size (Just (value, size))
                    else Nothing
            if L.not (L.eqList eqString key other)
              then Nothing
              else do
                (_, count) <- L.foldM match (next, 2) rest
                Just (template, start, step, count)
      _ -> Nothing

emitIntegerReduction :: Map XName CGBinding -> IR.CoreExpr -> Int -> Int -> Int -> Build String
emitIntegerReduction scope template start step count = do
  saved <- get
  origin <- gets block
  loop <- fresh "sum.loop."
  continue <- fresh "sum.next."
  done <- fresh "sum.done."
  nextBits <- fresh "%v"
  nextCount <- fresh "%v"
  nextSum <- fresh "%v"
  emit ("  br label %" ++ loop)
  loopLabel loop
  bits <- phi "i64" [(showInt (2 * start + 1), origin), (nextBits, continue)]
  remaining <- phi "i64" [(showInt count, origin), (nextCount, continue)]
  total <- phi "ptr" [(immediate 1, origin), (nextSum, continue)]
  literal <- result ("inttoptr i64 " ++ bits ++ " to ptr")
  term <- evaluate (M.insert O.compareName reductionLiteral (CGBinding literal True) scope) template
  emit ("  br label %" ++ continue)
  label continue
  emit ("  " ++ nextSum ++ " = call ptr @mlf_add_int(ptr " ++ total ++ ", ptr " ++ term ++ ")")
  emit ("  " ++ nextBits ++ " = add i64 " ++ bits ++ ", " ++ showInt (2 * step))
  emit ("  " ++ nextCount ++ " = sub i64 " ++ remaining ++ ", 1")
  test <- result ("icmp eq i64 " ++ nextCount ++ ", 0")
  emit ("  br i1 " ++ test ++ ", label %" ++ done ++ ", label %" ++ loop)
  label done
  modify (restoreBranchCaches saved)
  cgPure nextSum

-- In a large module, preserve a branching worker's tail transfer to a peer.
-- Inlining these workers into each other duplicates the branches along the
-- chain. Straight-line wrappers and calls with a different ABI stay eligible.
hasBranchTailTransfer :: Output -> XName -> Int -> IR.CoreExpr -> Bool
hasBranchTailTransfer state owner arity expression =
  let tailCall term = case O.applications term of
        (IR.CVar name, args) -> L.not (O.eqName owner name) && L.isJust (ordinaryTailTarget state (arity + workerPadding state (O.nameId owner)) name args)
        _ -> False
   in case expression of
        IR.CCase _ _ _ alternatives ->
          case IR.isSeqCore expression of
            Just _ -> False
            Nothing -> L.any (\(IR.CoreAlt _ branch) -> tailCall branch) alternatives
        _ -> case O.applications expression of
          (IR.CPrim PIfThenElse, [_, yes, no]) -> tailCall yes || tailCall no
          _ -> False

ordinaryTailTarget :: Output -> Int -> XName -> [IR.CoreExpr] -> Maybe A.WorkerFunction
ordinaryTailTarget state arity name args = case boxedTailTarget state name args of
  Just f ->
    if L.length (A.captures f) + L.length args + workerPadding state (O.nameId name) == arity
      then Just f
      else Nothing
  Nothing -> Nothing

boxedTailTarget :: Output -> XName -> [IR.CoreExpr] -> Maybe A.WorkerFunction
boxedTailTarget state name args = case M.lookup O.compareName name (functions state) of
  Just f ->
    if L.length args
      == L.length (A.parameters f)
      && L.not (IM.member (O.nameId name) (strictWrappers state))
      && L.not (S.member O.compareName name (numericKernels state))
      && L.not (isDirectWWEntry state name)
      then Just f
      else Nothing
  Nothing -> Nothing

data WorkerResume = ReturnParameter XName | ReturnApplication

data ReturnMode = ReturnWHNF | ResumeWorker XName WorkerResume String | ReturnClosure Bool

-- The function and argument stay rooted in an ordinary lazy application.
-- Its consumer already owns the iterative force loop and the update chain.
returnApplication scope function argument = do
  f <- thunk scope function
  a <- thunk scope argument
  callPrivateHelper "@mlf.application.inline" (args2 (pointer f) (pointer a))

dynamicResult state expression = case O.applications expression of
  -- A class method selected from a dictionary is a computed function.
  (IR.CCase _ _ _ _, _ : _) -> closureChainsEnabled state && L.not (IR.hasJoin expression)
  (IR.CVar name, args) ->
    L.not (L.null args)
      && ( case lookupDirectWorker state name of
             Just dw -> L.length args > directWorkerArity dw
             Nothing -> case M.lookup O.compareName name (functions state) of
               Nothing -> True
               Just f -> L.length args > L.length (A.parameters f)
         )
  _ -> False

-- Unlike a boxed worker, a closure callback may return a deferred value.
-- Its caller owns the final force. Keep that boundary across case arms and
-- lets instead of forcing each continuation on the way back out.
continuationClosure :: Int -> Map XName CGBinding -> IR.CoreExpr -> Build ()
continuationClosure arity scope expression =
  let selected = case expression of
        IR.CCase _ _ _ _ -> L.not (L.isJust (IR.isSeqCore expression))
        _ -> False
   in finishTransfer (ReturnClosure selected) (arity, arity) Nothing scope expression

finishClosureApplication :: (Int, Bool) -> Map XName CGBinding -> IR.CoreExpr -> [IR.CoreExpr] -> Build ()
finishClosureApplication mode scope expression args = do
  state <- get
  case splitLastApp expression of
    Just (f, a) ->
      if dynamicResult state expression
        then do
          resume <- case O.applications a of
            (IR.CVar next, fields) -> do
              target <- recursiveApplicationTarget state next fields
              cgPure (L.isJust target)
            _ -> cgPure False
          -- Preserve selected alternatives and recursive continuations
          -- that use the force loop. Other unsupported spines stay demanded.
          if closureChainsEnabled state && L.length args <= 2 && L.not resume && L.not (liveWorkerSlot scope)
            then returnValue (multiGenericApplicationWith (tailApplication (L.fst mode))) scope expression
            else
              if L.snd mode || resume
                then do
                  value <- returnApplication scope f a
                  retTyped "ptr" value
                else finishOrdinaryValue scope expression
        else finishOrdinaryValue scope expression
    Nothing -> finishOrdinaryValue scope expression

-- A worker can pass a recursive call under a higher-order tail continuation.
-- Entering that call from a memoizing thunk can return the next application
-- to its existing evaluator. Ordinary boxed worker callers still receive WHNF.
hasRecursiveContinuation state self expression =
  let look = hasRecursiveContinuation state self
   in case expression of
        IR.CJoin _ _ _ rhs body -> look rhs || look body
        IR.CJoinRec _ defs body -> L.any (\(_, _, rhs) -> look rhs) defs || look body
        IR.CLet n _ rhs body -> case body of
          IR.CVar v -> if O.eqName n v then look rhs else False
          _ -> look body
        IR.CLetRec _ body -> look body
        IR.CCase _ _ _ alts -> L.any (\(IR.CoreAlt _ branch) -> look branch) alts
        _ -> case O.applications expression of
          (IR.CPrim PIfThenElse, [_, yes, no]) -> look yes || look no
          (IR.CPrim PSeq, [_, next]) -> look next
          _ -> dynamicResult state expression && O.occurrences 1 self expression > 0

recursiveApplicationTarget state name args = case boxedTailTarget state name args of
  Just f -> do
    yields <- applicationResume state name f
    if yields then cgPure (Just f) else cgPure Nothing
  Nothing -> cgPure Nothing

applicationResumeEntry state name f =
  emitWorkerEntry (Just ReturnApplication) (canonicalWorkerSymbol state name ++ ".application.resume") name f

applicationResume state name f =
  let symbol = canonicalWorkerSymbol state name
      yes = symbol ++ ".application.resume"
      no = symbol ++ ".no.application.resume"
   in if S.member compareString yes (workers state)
        then cgPure True
        else
          if S.member compareString no (workers state)
            then cgPure False
            else
              if hasRecursiveContinuation state name (A.functionBody f)
                then cgPure True
                else do
                  modify (\s -> withWorkers (S.insert compareString no (workers s)) s)
                  cgPure False

-- Ordinary boxed workers also need a real tail transfer at O0. Values and
-- capture environments are heap objects; CGSlot operands load their values,
-- never addresses in the caller's frame. An extra-arity transfer also
-- declines while the lexical scope still owns a local stack slot.
-- Keep specialized entry selection, operand demand order and outlining rules.
hasOrdinaryTailTransfer :: Output -> Int -> IR.CoreExpr -> Bool
hasOrdinaryTailTransfer state arity expression = case expression of
  IR.CJoin _ _ _ rhs body ->
    hasOrdinaryTailTransfer state arity rhs || hasOrdinaryTailTransfer state arity body
  IR.CJoinRec _ defs body ->
    L.any (\(_, _, rhs) -> hasOrdinaryTailTransfer state arity rhs) defs
      || hasOrdinaryTailTransfer state arity body
  IR.CLet n _ rhs body ->
    if L.not (M.member O.compareName n (functions state)) && isCoreReturnAlias n body
      then hasOrdinaryTailTransfer state arity rhs
      else hasOrdinaryTailTransfer state arity body
  IR.CLetRec _ body -> hasOrdinaryTailTransfer state arity body
  IR.CCase _ _ _ alternatives ->
    L.any (\(IR.CoreAlt _ branch) -> hasOrdinaryTailTransfer state arity branch) alternatives
  _ -> case O.applications expression of
    (IR.CPrim PIfThenElse, [_, yes, no]) ->
      hasOrdinaryTailTransfer state arity yes || hasOrdinaryTailTransfer state arity no
    (IR.CPrim PSeq, [_, next]) -> hasOrdinaryTailTransfer state arity next
    (IR.CVar name, args) -> L.isJust (ordinaryTailTarget state arity name args)
    _ -> False

finishOrdinarySized :: (Int, Int) -> Map XName CGBinding -> IR.CoreExpr -> Build ()
finishOrdinarySized arity = finishOrdinaryWithDemandsSized arity Nothing

finishOrdinaryWithDemandsSized = finishTransfer ReturnWHNF

finishTransfer deferred arity demands scope expression = do
  prior <- gets emittedCount
  state <- get
  if O.remainingSize 128 expression
    < 0
    && prior
    >= 4097
    && (case deferred of ReturnWHNF -> True; _ -> False)
    && L.not (IR.hasJoin expression)
    && L.not (Core.hasJumpTo (joinTargetIds state) expression)
    && L.not (hasOrdinaryTailTransfer state (L.snd arity) expression)
    then do
      value <- evaluate scope expression
      emit ("  ret ptr " ++ value)
    else finishTransferBody deferred arity demands scope expression

finishOrdinaryValue :: Map XName CGBinding -> IR.CoreExpr -> Build ()
finishOrdinaryValue scope expression = do
  value <- evaluateBody scope expression
  emit ("  ret ptr " ++ value)

finishTransferBody deferred arity demands scope expression =
  let finish = finishTransfer deferred arity Nothing
      finishApplication args = case deferred of
        ReturnClosure selected -> finishClosureApplication (L.snd arity, selected) scope expression args
        ResumeWorker _ ReturnApplication _ -> do
          state <- get
          case splitLastApp expression of
            Just (f, a) ->
              if dynamicResult state expression
                then do
                  value <- returnApplication scope f a
                  retTyped "ptr" value
                else finishOrdinaryValue scope expression
            Nothing -> finishOrdinaryValue scope expression
        _ -> finishOrdinaryValue scope expression
   in case expression of
        IR.CJoin IR.JoinPure j params rhs body -> do
          saved <- get
          jLbl <- fresh "join."
          pRegs <- L.mapM (\_ -> fresh "%jp.") params
          let pNames = L.map L.snd params
              sOrder = Core.joinStrictOrder pNames rhs
              strictSet = IS.fromList sOrder
              typedParams = joinTypedParams strictSet params pRegs
          registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
          finish scope body
          cnt <- joinIncomingCount (O.nameId j)
          if cnt > 0
            then do
              modify (restoreBranchCaches saved)
              label jLbl
              if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
              let rhsScope = bindJoinParamsTyped scope params pRegs strictSet
              finish rhsScope rhs
            else cgPure ()
        IR.CJoinRec IR.JoinPure defs body -> do
          saved <- get
          plans <-
            L.mapM
              ( \(j, params, rhs) -> do
                  jLbl <- fresh "joinrec."
                  pRegs <- L.mapM (\_ -> fresh "%jp.") params
                  let pNames = L.map L.snd params
                      sOrder = Core.joinStrictOrder pNames rhs
                      typedParams = joinTypedParams (IS.fromList sOrder) params pRegs
                  registerJoinTargetTyped (O.nameId j) jLbl typedParams sOrder
                  cgPure (j, params, rhs, jLbl, (pRegs, sOrder))
              )
              defs
          finish scope body
          L.mapM_
            ( \(j, params, rhs, jLbl, (pRegs, sOrder)) -> do
                modify (restoreBranchCaches saved)
                loopLabel jLbl
                if L.not (L.null pRegs) then emitJoinPhiPlaceholder (O.nameId j) else cgPure ()
                let rhsScope = bindJoinParamsTyped scope params pRegs (IS.fromList sOrder)
                finish rhsScope rhs
            )
            plans
        IR.CJoin IR.JoinST _ _ _ _ ->
          failure "LLVM internal error: JoinST outside runST context"
        IR.CJoinRec IR.JoinST _ _ ->
          failure "LLVM internal error: JoinRec ST outside runST context"
        IR.CJoin IR.JoinIO _ _ _ _ ->
          failure "LLVM internal error: JoinIO outside PIOBind continuation"
        IR.CJoinRec IR.JoinIO _ _ ->
          failure "LLVM internal error: JoinRec IO outside PIOBind continuation"
        IR.CJump j args -> emitCoreJump scope j args
        IR.CVar name -> case deferred of
          ResumeWorker _ (ReturnParameter parameter) _ ->
            if O.eqName name parameter
              then do
                value <- thunk scope expression
                emit ("  ret ptr " ++ value)
              else finishOrdinaryValue scope expression
          ReturnWHNF -> finishOrdinaryValue scope expression
          _ -> returnValue thunk scope expression
        IR.CLet n _ rhs body -> do
          state <- get
          let fs = functions state
          if M.member O.compareName n fs
            then finish scope body
            else
              if isCoreReturnAlias n body
                then finish scope rhs
                else case matchLetCprCase state n rhs body of
                  Just match ->
                    finishLetCprCase finish scope match
                  Nothing ->
                    emitDemandedLet demands fs scope n rhs body (finishTransfer deferred arity)
        IR.CLetRec bindings body -> do
          recursive <- recursiveBindings scope bindings body
          finish recursive body
        IR.CCase scrutinee mb _ alternatives ->
          case IR.isSeqCore expression of
            Just (first, next) ->
              case first of
                IR.CVar x ->
                  if isUnboxedVarBinding scope x
                    then finish scope next
                    else do
                      v <- evaluate scope first
                      scope' <- markForcedExpr first v scope
                      finish scope' next
                _ -> do
                  v <- evaluate scope first
                  scope' <- markForcedExpr first v scope
                  finish scope' next
            Nothing ->
              case lookupUnboxedProd scope scrutinee of
                Just (ctor, fMap) -> dispatchUnboxedProd finish scope ctor fMap mb alternatives
                Nothing -> do
                  state <- get
                  case mb of
                    Nothing ->
                      case matchCprCase state scrutinee alternatives of
                        Just match ->
                          finishScrutineeCprCase finish scope match alternatives
                        Nothing -> finishCase finish scope scrutinee Nothing alternatives
                    Just _ -> finishCase finish scope scrutinee mb alternatives
        _ -> case O.applications expression of
          (IR.CPrim PIfThenElse, [condition, yes, no]) ->
            case integerCases condition yes no of
              Just (name, arms, fallback) -> finishIntegerCases finish scope name arms fallback
              Nothing -> do
                value <- evaluate scope condition
                test <- result ("icmp eq ptr " ++ value ++ ", " ++ immediate 6)
                finishChoice test (finish scope yes) (finish scope no)
          (IR.CPrim PSeq, [first, next]) ->
            case first of
              IR.CVar x ->
                if isUnboxedVarBinding scope x
                  then finish scope next
                  else do
                    v <- evaluate scope first
                    scope' <- markForcedExpr first v scope
                    finish scope' next
              _ -> do
                v <- evaluate scope first
                scope' <- markForcedExpr first v scope
                finish scope' next
          (IR.CVar name, args) -> do
            state <- get
            let width = L.snd arity
                transfer symbol f = do
                  prepared <- workerArguments scope f args
                  let operands = padWorker state name (L.map pointer (L.append (L.fst prepared) (L.snd prepared)))
                  value <- tailPointer width symbol operands
                  retTyped "ptr" value
            -- A callback may re-enter a worker that passes itself under a
            -- higher-order continuation (foldM). Its ordinary entry forces
            -- each bind result before returning. Use the same private resume
            -- entry as a suspension so the caller can run the force loop.
            resume <- case deferred of
              ReturnClosure _ ->
                if closureChainsEnabled state && L.not (liveWorkerSlot scope)
                  then recursiveApplicationTarget state name args
                  else cgPure Nothing
              _ -> cgPure Nothing
            case resume of
              Just f -> do
                entry <- applicationResumeEntry state name f
                transfer entry f
              Nothing -> case ordinaryTailTarget state width name args of
                Just f ->
                  if L.length (A.captures f) + L.length args /= L.fst arity && liveWorkerSlot scope
                    then finishOrdinaryValue scope expression
                    else do
                      symbol <- case deferred of
                        ResumeWorker self _ entry -> if O.eqName name self then cgPure entry else worker name f
                        _ -> worker name f
                      transfer symbol f
                Nothing -> finishApplication args
          (IR.CCase _ _ _ _, args) -> finishApplication args
          _ -> finishOrdinaryValue scope expression

wrapper :: XName -> A.WorkerFunction -> Build String
wrapper name f =
  do
    previous <- gets (\state -> M.lookup O.compareName name (wrappers state))
    case previous of
      Just symbol -> cgPure symbol
      Nothing ->
        do
          symbol <- fresh "@mlf.curry."
          modify
            (\state -> withWrappers (M.insert O.compareName name symbol (wrappers state)) state)
          buildWrapper name f symbol (A.captures f) (A.parameters f)
          cgPure symbol

buildWrapper :: XName -> A.WorkerFunction -> String -> [XName] -> [XName] -> Build ()
buildWrapper name f symbol captured remaining =
  case remaining of
    [] -> failure "LLVM empty function wrapper"
    arg : rest -> do
      enabled <- gets closureChainsEnabled
      let width = L.length captured
      if enabled && useClosureChain width (L.length rest)
        then case L.reverse rest of
          last : previous -> do
            child <- fresh "@mlf.curry."
            let fields = L.append captured (arg : L.reverse previous)
            buildWrapper name f child fields [last]
            startClosureChain symbol width (L.length fields) child
          [] -> failure "LLVM empty function wrapper"
        else
          definition
            symbol
            (args2 "ptr %env" "ptr %arg")
            ( do
                saved <- readClosureEnvironment False captured
                let scope = M.insert O.compareName arg (CGBinding "%arg" False) saved
                if L.null rest
                  then invokeWrapper scope name f (L.map IR.CVar (A.parameters f))
                  else do
                    next <- fresh "@mlf.curry."
                    buildWrapper name f next (L.snoc captured arg) rest
                    emitClosure scope next (L.snoc captured arg)
            )

invokeWrapper :: Map XName CGBinding -> XName -> A.WorkerFunction -> [IR.CoreExpr] -> Build String
invokeWrapper scope name f args =
  do
    native <- gets (\state -> S.member O.compareName name (numericKernels state))
    if native then kernelAction scope name f args else invokeBoxedWorker scope name f args

invoke :: Map XName CGBinding -> XName -> A.WorkerFunction -> [IR.CoreExpr] -> Build String
invoke scope name f args =
  do
    native <- gets (\state -> S.member O.compareName name (numericKernels state))
    if native then kernelAction scope name f args else invokeOrdinary scope name f args

-- All worker entry paths use this schedule. Force the combined capture and
-- formal prefix in semantic order before assembling normal ABI positions.
workerArguments ::
  Map XName CGBinding ->
  A.WorkerFunction ->
  [IR.CoreExpr] ->
  Build ([String], [String])
workerArguments scope f args = do
  let parameters = M.fromList O.compareName (L.zip (A.parameters f) args)
  prepared <-
    L.foldM
      ( \known name -> do
          value <- case M.lookup O.compareName name parameters of
            Just argument -> evaluate scope argument
            Nothing ->
              if L.elem O.eqName name (A.captures f)
                then do
                  binding <- lookupName scope name
                  forceBinding binding
                else failure "LLVM invalid worker demand prefix"
          cgPure (M.insert O.compareName name value known)
      )
      M.empty
      (A.entryOrder f)
  captured <-
    L.mapM
      ( \name -> case M.lookup O.compareName name prepared of
          Just value -> cgPure value
          Nothing -> do binding <- lookupName scope name; bindingOperand binding
      )
      (A.captures f)
  values <-
    L.mapM
      ( \binding -> case binding of
          (name, argument) -> case M.lookup O.compareName name prepared of
            Just value -> cgPure value
            Nothing -> thunk scope argument
      )
      (L.zip (A.parameters f) args)
  cgPure (captured, values)

-- Only returned values contribute. Ordered effects and failures keep their
-- original evaluation, and all possible returning branches must agree that
-- the result is a compact Int. This does not assume anything about operands.
boxedResultRange :: IR.CoreExpr -> Maybe (Int, Int)
boxedResultRange expression =
  let child = boxedResultRange
      combine range value = do
        current <- range
        found <- child value
        Just (rangeUnion current found)
      known value = if N.smallBounds value then Just value else Nothing
   in case expression of
        IR.CInt n -> known (n, n)
        IR.CLet _ _ _ body -> child body
        IR.CLetRec _ body -> child body
        IR.CCase _ _ _ alts ->
          case IR.isSeqCore expression of
            Just (_, body) -> child body
            Nothing ->
              case alts of
                IR.CoreAlt _ body : rest ->
                  L.foldl
                    (\range (IR.CoreAlt _ arm) -> combine range arm)
                    (child body)
                    rest
                [] -> Nothing
        IR.CApp _ _ -> case O.applications expression of
          (IR.CPrim PRemInt, [_, IR.CInt divisor]) ->
            if divisor > 0 && N.smallBounds (divisor, divisor)
              then Just (1 - divisor, divisor - 1)
              else Nothing
          (IR.CPrim PIfThenElse, [_, yes, no]) -> combine (child yes) no
          (IR.CPrim PSeq, [_, body]) -> child body
          (IR.CPrim primitive, [left, right]) -> case primitive of
            PAddInt -> do a <- child left; b <- child right; known (N.integerBounds primitive a b)
            PSubInt -> do a <- child left; b <- child right; known (N.integerBounds primitive a b)
            _ -> Nothing
          _ -> Nothing
        _ -> Nothing

invokeOrdinary ::
  Map XName CGBinding ->
  XName ->
  A.WorkerFunction ->
  [IR.CoreExpr] ->
  Build String
invokeOrdinary scope name f args =
  do
    state <- get
    case lookupDirectWWSpec state name of
      Just spec -> do
        raw <- invokeWW scope name f spec args
        case WW.wsReturn spec of
          WW.ReturnDouble -> boxDoubleVal raw
          _ -> do
            case boxedResultRange (A.functionBody f) of
              Nothing -> cgPure ()
              Just bounds -> recordRange raw bounds
            cgPure raw
      Nothing -> invokeBoxedWorker scope name f args

invokeBoxedWorker ::
  Map XName CGBinding ->
  XName ->
  A.WorkerFunction ->
  [IR.CoreExpr] ->
  Build String
invokeBoxedWorker scope name f args =
  do
    symbol <- worker name f
    preparedArguments <- workerArguments scope f args
    let captured = L.fst preparedArguments; values = L.snd preparedArguments
    state' <- get
    value <- call symbol (padWorker state' name (L.map pointer (L.append captured values)))
    case boxedResultRange (A.functionBody f) of
      Nothing -> cgPure ()
      Just bounds -> recordRange value bounds
    cgPure value

kernelAction :: Map XName CGBinding -> XName -> A.WorkerFunction -> [IR.CoreExpr] -> Build String
kernelAction scope name f args =
  do
    old <- gets (\state -> M.lookup O.compareName name (kernelEntries state))
    entry <-
      case old of
        Just symbol -> cgPure symbol
        Nothing ->
          do
            symbol <- fresh "@mlf.numeric.entry."
            modify
              ( \state ->
                  withKernelEntries
                    (M.insert O.compareName name symbol (kernelEntries state))
                    state
              )
            let names = L.append (A.captures f) (A.parameters f)
            definition
              symbol
              (args2 "ptr %env" "ptr %arg")
              ( do
                  saved <- readEnvironment names
                  values <-
                    L.mapM
                      ( \n ->
                          case M.lookup O.compareName n saved of
                            Nothing -> failure "LLVM native entry capture missing"
                            Just binding -> call "@mlf_peek" (args1 (pointer (operand binding)))
                      )
                      names
                  checks <- L.mapM (\v -> result ("icmp ne ptr " ++ (v ++ ", null"))) values
                  ready <-
                    L.foldM (\a b -> result ("and i1 " ++ (a ++ (", " ++ b)))) "true" checks
                  choose
                    "ptr"
                    ready
                    ( do
                        value <- N.invokeKernel name f (L.map Boxed values)
                        call "@mlf_prim1" (args2 (number 0) (pointer value))
                    )
                    (invokeOrdinary saved name f (L.map IR.CVar (A.parameters f)))
              )
            cgPure symbol
    preparedArguments <- workerArguments scope f args
    let captured = L.fst preparedArguments; values = L.snd preparedArguments
    let all = L.append captured values
    env <- call "@mlf_env_new" (args1 (number (L.length all)))
    L.mapM_
      ( \entry ->
          case entry of
            (i, value) -> storeEnvironment env i value
      )
      (L.zip (L.range 0 (L.length all - 1)) all)
    call "@mlf_native_io" (args2 (pointer entry) (pointer env))

-- Build memoizing application cells only from operands whose handles can
-- be obtained without forcing a user computation. Saturated workers and
-- primitives keep their ordinary specialized entry points.
cellOperands scope finish expression = case O.applications expression of
  (head, args) ->
    let inert term = case term of
          IR.CVar _ -> True
          IR.CInt _ -> True
          IR.CBool _ -> True
          IR.CString _ -> True
          IR.CPrim p -> P.primitiveArity p > 0
          _ -> False
        prepare available =
          let suffix = L.takeWhile inert (L.reverse (L.drop (L.length args - available) args))
              taken = L.length suffix
              prefix = IR.mkApp head (L.take (L.length args - taken) args)
           in if taken == 0
                then cgPure Nothing
                else do
                  f <- thunk scope prefix
                  value <- finish f (L.reverse suffix)
                  cgPure (Just value)
        offer arity =
          let n = L.length args
           in if arity == n then cgPure Nothing else prepare (if n < arity then n else n - arity)
     in if L.null args || L.not (L.null (L.drop 256 args))
          then cgPure Nothing
          else case head of
            IR.CVar n -> do
              state <- get
              case lookupCrateFactory state n of
                Just (_, arity) ->
                  if L.length args == arity
                    then cgPure Nothing
                    else failure "LLVM unsaturated crate factory"
                Nothing -> case lookupDirectWorker state n of
                  Just dw -> offer (directWorkerArity dw)
                  Nothing -> case M.lookup O.compareName n (functions state) of
                    Nothing -> prepare (L.length args)
                    Just f -> offer (L.length (A.parameters f))
            IR.CPrim p -> offer (P.primitiveArity p)
            _ -> cgPure Nothing

-- A tree fold may pass a suspended self call as the accumulator of its
-- next tail call. When that accumulator is returned, the force loop can
-- enter its thunk and resume the traversal without nesting another force.
-- Only a memoizing thunk uses this private entry; ordinary callers still
-- receive WHNF. Each entry prepares the same arguments and GC roots.
deferredResultParameter :: XName -> A.WorkerFunction -> Maybe XName
deferredResultParameter self f =
  let params = A.parameters f
      arity = L.length params
      body = A.functionBody f
      atReturn predicate term = case term of
        IR.CLet _ _ _ rest -> atReturn predicate rest
        IR.CLetRec _ rest -> atReturn predicate rest
        IR.CCase _ _ _ branches -> L.any (\(IR.CoreAlt _ branch) -> atReturn predicate branch) branches
        _ -> case O.applications term of
          (IR.CPrim PIfThenElse, [_, yes, no]) -> atReturn predicate yes || atReturn predicate no
          (IR.CPrim PSeq, [_, next]) -> atReturn predicate next
          _ -> predicate term
      selfArgs term = case O.applications term of
        (IR.CVar name, args) -> if O.eqName self name && L.length args == arity then Just args else Nothing
        _ -> Nothing
      accepts slot term = case selfArgs term of
        Just args -> case L.at slot args of Just arg -> L.isJust (selfArgs arg); Nothing -> False
        Nothing -> False
      select slot name =
        L.not (S.member O.compareName name (A.strict f))
          && atReturn (\term -> case term of IR.CVar v -> O.eqName v name; _ -> False) body
          && atReturn (accepts slot) body
   in if O.remainingSize 256 body < 0
        then Nothing
        else
          fmap L.snd (L.find (\(slot, name) -> select slot name) (L.zip (L.range 0 (arity - 1)) params))

evaluateSuspension :: Map XName CGBinding -> IR.CoreExpr -> Build String
evaluateSuspension scope expression = case O.applications expression of
  (IR.CVar name, args) -> do
    state <- get
    case boxedTailTarget state name args of
      Just f ->
        let enter buildEntry = do
              entry <- buildEntry
              prepared <- workerArguments scope f args
              call entry (padWorker state name (L.map pointer (L.append (L.fst prepared) (L.snd prepared))))
         in case deferredResultParameter name f of
              Just parameter -> enter (emitWorkerEntry (Just (ReturnParameter parameter)) (canonicalWorkerSymbol state name ++ ".resume") name f)
              Nothing -> do
                yields <- applicationResume state name f
                if yields then enter (applicationResumeEntry state name f) else evaluate scope expression
      Nothing -> evaluate scope expression
  _ -> evaluate scope expression

suspended :: Map XName CGBinding -> IR.CoreExpr -> Build String
suspended scope expression = do
  let next f arg = do
        a <- thunk scope arg
        callPrivateHelper "@mlf.application.inline" (args2 (pointer f) (pointer a))
  planned <- cellOperands scope (L.foldM next) expression
  case planned of { Nothing -> suspendedGeneral scope expression; Just cell -> cgPure cell }

suspendedGeneral :: Map XName CGBinding -> IR.CoreExpr -> Build String
suspendedGeneral scope expression =
  do
    state <- get
    if Core.hasJumpTo (joinTargetIds state) expression
      then failure "LLVM internal error: suspended thunk captures enclosing join target"
      else do
        let captures = S.toList (A.neededExcluding (staticExcluded state) (functions state) expression)
        let width = L.length captures
        known <- gets forcedValues
        if width >= 16 && sameImmutableFrame scope known width 0 captures
          then do
            code <- callback captures Nothing expression
            env <- useIncomingFrame
            callPrivateHelper "@mlf.thunk.inline" (args2 (pointer code) (pointer env))
          else do
            code <-
              if width >= 16
                then optionalFrameCallback captures expression
                else callbackWithClear True captures Nothing expression
            needsFrame <- if width < 16 then cgPure False else gets (\state -> S.member compareString (code ++ ".forwards.frame") (workers state))
            if needsFrame
              then do
                env <- environment scope captures
                callPrivateHelper "@mlf.thunk.inline" (args2 (pointer code) (pointer env))
              else case captures of
                [] -> callPrivateHelper "@mlf.thunk.inline" (args2 (pointer code) (pointer "null"))
                [only] -> do
                  binding <- lookupName scope only
                  value <- bindingOperand binding
                  callPrivateHelper "@mlf.thunk.inline" (args2 (pointer code) (pointer value))
                _ ->
                  let width = L.length captures
                      local name = case M.lookup O.compareName name scope of
                        Just (CGSlot _ _) -> Nothing
                        Just (CGUnboxedDouble _) -> Nothing
                        Just (CGUnboxedInt _) -> Nothing
                        Just (CGUnboxedProd _ _) -> Nothing
                        ready -> ready
                      compact = if width <= compactThunkWidth then L.mapM local captures else Nothing
                   in case compact of
                        -- Existing operands can be passed without emitting a load, closure
                        -- or force. Their references stay live until the helper fills its slots.
                        Just bindings -> do
                          values <- L.mapM bindingOperand bindings
                          callCompactAllocation (thunkCaptureHelper width) (pointer code : L.map pointer values)
                        Nothing -> do
                          value <-
                            call
                              (if width <= 28 then "@mlf.allocate.thunk" else "@mlf_thunk_new")
                              (args2 (pointer code) (number width))
                          env <- result ("getelementptr inbounds i8, ptr " ++ (value ++ ", i64 8"))
                          storeCaptureNames scope env width captures
                          cgPure value

-- Computing these operations cannot fail on checked, already evaluated
-- operands. In particular, arbitrary indexing, division by non-positive
-- divisors, negative shifts, Char validation, and heap-allocating or O(n)
-- string primitives are excluded here.
-- This is not a demand analysis: unknown operands still need a suspension.
totalReadyPrimitive :: Primitive -> Bool
totalReadyPrimitive primitive = case primitive of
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

readyStaticConstant :: Map String (Int, Int) -> Int -> IR.CoreExpr -> Bool
readyStaticConstant cs depth expression =
  if depth <= 0
    then False
    else case expression of
      IR.CInt n -> N.smallBounds (n, n)
      IR.CBool _ -> True
      IR.CString _ -> True
      IR.CDouble _ -> True
      IR.CCon c -> case M.lookup compareString c cs of
        Just (_, 0) -> True
        _ -> False
      _ -> case O.applications expression of
        (IR.CCon c, args) -> case M.lookup compareString c cs of
          Just (_, arity) ->
            L.length args == arity && L.all (readyStaticConstant cs (depth - 1)) args
          Nothing -> False
        _ -> False

readyTotal :: Map String (Int, Int) -> IntSet -> Map XName CGBinding -> Map String String -> IR.CoreExpr -> Bool
readyTotal cs whnf scope known = readyTotalBy cs (readyName whnf scope known)

-- The eligibility proof depends on ready names, never on an LLVM slot or
-- operand spelling. Both lowering paths use the same bounds and primitives.
readyTotalBy :: Map String (Int, Int) -> (XName -> Bool) -> IR.CoreExpr -> Bool
readyTotalBy cs known expression =
  O.remainingSize 32 expression >= 0 && readyTotalAt cs known 8 expression

readyTotalAt :: Map String (Int, Int) -> (XName -> Bool) -> Int -> IR.CoreExpr -> Bool
readyTotalAt cs known depth expression =
  if depth <= 0
    then False
    else
      let child = readyTotalAt cs known (depth - 1)
       in case expression of
            IR.CVar name -> known name
            IR.CInt _ -> True
            IR.CBool _ -> True
            IR.CString _ -> True
            IR.CDouble _ -> True
            IR.CCon c -> case M.lookup compareString c cs of
              Just (_, 0) -> True
              _ -> False
            _ -> case O.applications expression of
              (IR.CPrim PIfThenElse, [cond, yes, no]) ->
                O.remainingSize 24 expression >= 0 && child cond && child yes && child no
              (IR.CPrim PShiftLInt, [a, IR.CInt k]) -> k >= 0 && k <= 63 && child a
              (IR.CPrim PShiftRInt, [a, IR.CInt k]) -> k >= 0 && k <= 63 && child a
              (IR.CPrim PUnsignedShiftRInt, [a, IR.CInt k]) -> k >= 0 && k <= 63 && child a
              (IR.CPrim PQuotInt, [a, IR.CInt d]) -> d > 0 && N.smallBounds (d, d) && child a
              (IR.CPrim PRemInt, [a, IR.CInt d]) -> d > 0 && N.smallBounds (d, d) && child a
              (IR.CPrim primitive, args) ->
                totalReadyPrimitive primitive
                  && L.length args
                  == P.primitiveArity primitive
                  && L.all child args
              (IR.CCon c, args) -> case M.lookup compareString c cs of
                Just (_, arity) ->
                  L.length args == arity && L.all (readyStaticConstant cs 4) args
                Nothing -> False
              _ -> False

-- Among static bindings only strings are known WHNF. Look up individual
-- names in the current scope without evaluating the string payload.
isStaticString :: Output -> XName -> Bool
isStaticString state name = case lookupStaticString state name of
  Just _ -> True
  Nothing -> False

readyName :: IntSet -> Map XName CGBinding -> Map String String -> XName -> Bool
readyName whnf = readyNameBy (\name -> IS.member (O.nameId name) whnf)

readyNameBy :: (XName -> Bool) -> Map XName CGBinding -> Map String String -> XName -> Bool
readyNameBy isStatic scope known name =
  if isStatic name
    then True
    else case M.lookup O.compareName name scope of
      Nothing -> False
      Just (CGSlot _ forced) -> forced
      Just (CGUnboxedDouble _) -> True
      Just (CGUnboxedInt _) -> True
      Just (CGUnboxedProd _ _) -> True
      Just binding -> evaluated binding || M.member compareString (operand binding) known

-- Find the ordered non-ready local names that must be forced before `binder`
-- along the barrier-free demand prefix `entry`. Bounded to 8 names so a single
-- let never duplicates long force chains; every name must be in lexical `scope`.
demandForcePrefix :: IntSet -> Map XName CGBinding -> Map String String -> XName -> [XName] -> Maybe [XName]
demandForcePrefix whnf scope known = demandForcePrefixBy scope (readyName whnf scope known)

demandForcePrefixBy :: Map XName CGBinding -> (XName -> Bool) -> XName -> [XName] -> Maybe [XName]
demandForcePrefixBy scope ready binder names =
  let go count revAcc remaining =
        case remaining of
          [] -> Nothing
          first : rest ->
            if O.eqName binder first
              then Just (L.reverse revAcc)
              else
                if ready first
                  then go count revAcc rest
                  else
                    if count >= 8
                      then Nothing
                      else case M.lookup O.compareName first scope of
                        Nothing -> Nothing
                        Just _ -> go (count + 1) (first : revAcc) rest
   in go 0 [] names

forcePrefixInScope :: Map XName CGBinding -> [XName] -> Build (Map XName CGBinding)
forcePrefixInScope scope names =
  case names of
    [] -> cgPure scope
    p : rest ->
      case M.lookup O.compareName p scope of
        Nothing -> forcePrefixInScope scope rest
        Just binding -> do
          val <- forceBinding binding
          scope' <- markForcedScope p val scope
          forcePrefixInScope scope' rest

emitDemandedLet ::
  forall a.
  Maybe A.LetDemands ->
  Map XName A.WorkerFunction ->
  Map XName CGBinding ->
  XName ->
  IR.CoreExpr ->
  IR.CoreExpr ->
  (Maybe A.LetDemands -> Map XName CGBinding -> IR.CoreExpr -> Build a) ->
  Build a
emitDemandedLet pending fs scope binder rhs body continue = do
  state <- get
  let demands = case pending of
        Just saved -> saved
        -- Join parameters can shadow static names during demand analysis.
        Nothing -> A.letBodyDemandsWith (staticWhnf state) (constructorFamilies state) (directWorkerDemands state) fs body
      isFactory = case O.applications rhs of
        (IR.CVar n, args) -> case lookupCrateFactory state n of
          Just (_, arity) -> L.length args == arity
          Nothing -> False
        _ -> False
  case demands of
    A.LetDemands entry rest -> do
      known <- gets forcedValues
      -- Skip only earlier forces that succeeded on this dominating path, or
      -- force a bounded (<= 8) barrier-free local prefix in exact demand order.
      -- Crate factories only register roots and store unforced thunks; initializing
      -- them in dependency order ensures direct cross-crate workers see ready globals.
      let prefixOpt =
            if isFactory
              then Just []
              else demandForcePrefixBy scope (readyNameBy (isStaticString state) scope known) binder (A.demandNames entry)
      case prefixOpt of
        Just toForce -> do
          scope' <- forcePrefixInScope scope toForce
          if L.not isFactory && SH.canUnboxDoubleParam (scalarHints state) True (O.nameId binder)
            then do
              d <- evaluateDouble scope' rhs
              continue rest (M.insert O.compareName binder (CGUnboxedDouble d) scope') body
            else do
              v <- evaluate scope' rhs
              continue rest (M.insert O.compareName binder (CGBinding v True) scope') body
        Nothing -> do
          pair <- thunkWithReady scope rhs
          let value = L.fst pair; ready = L.snd pair || isStaticConstantOperand value
          continue rest (M.insert O.compareName binder (CGBinding value ready) scope) body

thunk :: Map XName CGBinding -> IR.CoreExpr -> Build String
thunk scope expression =
  do
    pair <- thunkWithReady scope expression
    cgPure (L.fst pair)

thunkWithReady :: Map XName CGBinding -> IR.CoreExpr -> Build (String, Bool)
thunkWithReady scope expression =
  case expression of
    IR.CVar n ->
      do
        state <- get
        binding <- lookupName scope n
        val <- bindingOperand binding
        cgPure (val, readyNameBy (isStaticString state) scope (forcedValues state) n)
    IR.CInt _ -> do val <- evaluate scope expression; cgPure (val, True)
    IR.CDouble _ -> do val <- evaluate scope expression; cgPure (val, True)
    IR.CBool _ -> do val <- evaluate scope expression; cgPure (val, True)
    IR.CString _ -> do val <- evaluate scope expression; cgPure (val, True)
    IR.CPrim _ -> do val <- evaluate scope expression; cgPure (val, True)
    IR.CCon _ -> do val <- evaluate scope expression; cgPure (val, True)
    IR.CLam _ _ _ -> do val <- evaluate scope expression; cgPure (val, True)
    IR.CHole _ -> failure "LLVM unresolved dictionary evidence"
    _ ->
      case staticTextOperand expression of
        Just literal -> do val <- literal; cgPure (val, True)
        Nothing ->
          case O.applications expression of
            (IR.CCon c, args) ->
              do
                constructor <- lookupConstructor c
                if (L.length args == L.snd constructor)
                  then do val <- evaluate scope expression; cgPure (val, True)
                  else do val <- suspended scope expression; cgPure (val, False)
            _ -> do
              state <- get
              let ready = readyNameBy (isStaticString state) scope (forcedValues state)
              -- Facts are scoped to dominated uses by Build's branch/definition
              -- boundaries. Reuse only those facts; never force another leaf.
              if readyTotalBy (constructors state) ready expression && L.not (IR.hasJoin expression)
                then do val <- evaluate scope expression; cgPure (val, True)
                else do val <- suspended scope expression; cgPure (val, False)

evaluate :: Map XName CGBinding -> IR.CoreExpr -> Build String
-- Large compiler-owned literals must not become one enormous machine
-- function. Outline only at an existing evaluation point, immediately call
-- the helper, and capture values so demand order and escaping closures stay
-- unchanged. Both the expression and instruction scans are bounded.
evaluate = evaluateSkippingCases 0

evaluateNoTailJoin :: Map XName CGBinding -> IR.CoreExpr -> Build String
evaluateNoTailJoin = evaluateWithDemands True 0 Nothing

evaluateSkippingCases skipped = evaluateWithDemands False skipped Nothing

evaluateWithDemands noTailJoin skipped demands scope expression = do
  prior <- gets emittedCount
  if O.remainingSize 128 expression < 0 && prior >= 4097
    then do
      state <- get
      if Core.hasJumpTo (joinTargetIds state) expression
        then evaluateBodySkippingCases noTailJoin skipped demands scope expression
        else do
          let names = S.toList (A.neededExcluding (staticExcluded state) (functions state) expression)
          -- Loading an oversized environment could itself cross the instruction
          -- budget and re-outline the same expression indefinitely. Descend in the
          -- current function until the required capture set is small enough.
          if L.length names > 1024
            then evaluateBodySkippingCases noTailJoin skipped demands scope expression
            else do
              -- The size guard also rules out callback interning. Keep the declined
              -- prefix when the ordinary instruction budget outlines this branch.
              code <- callbackFreshWith (evaluateWithDemands noTailJoin skipped demands) False names Nothing expression
              env <- environment scope names
              call code (args2 (pointer env) "ptr null")
    else evaluateBodySkippingCases noTailJoin skipped demands scope expression

evaluateBody :: Map XName CGBinding -> IR.CoreExpr -> Build String
evaluateBody = evaluateBodySkippingCases False 0 Nothing

evaluateWithJoinExit :: Map XName CGBinding -> IR.CoreExpr -> Build String
evaluateWithJoinExit scope expression = do
  saved <- get
  (exitId, exitLbl, exitReg) <- allocateJoinExit
  let jumpExit v = do
        predBlock <- gets block
        recordJoinIncoming exitId predBlock [v]
        emit ("  br label %" ++ exitLbl)
  finishJoinValueWithDemands True jumpExit Nothing scope expression
  modify (restoreBranchCaches saved)
  label exitLbl
  emitJoinPhiPlaceholder exitId
  cgPure exitReg

evaluateBodySkippingCases noTailJoin skipped demands scope expression =
  case expression of
    IR.CJoin IR.JoinPure _ _ _ _ -> evaluateWithJoinExit scope expression
    IR.CJoinRec IR.JoinPure _ _ -> evaluateWithJoinExit scope expression
    IR.CJoin IR.JoinST _ _ _ _ -> failure "LLVM internal error: JoinST outside runST context"
    IR.CJoinRec IR.JoinST _ _ -> failure "LLVM internal error: JoinRec ST outside runST context"
    IR.CJoin IR.JoinIO _ _ _ _ -> failure "LLVM internal error: JoinIO outside PIOBind continuation"
    IR.CJoinRec IR.JoinIO _ _ -> failure "LLVM internal error: JoinRec IO outside PIOBind continuation"
    IR.CJump _ _ -> evaluateWithJoinExit scope expression
    IR.CVar n ->
      do
        value <- lookupName scope n
        forceBinding value
    IR.CInt n -> literalInteger n
    IR.CDouble n -> staticDoubleConstant n
    IR.CBool b -> cgPure (immediate (if b then 6 else 2))
    IR.CString text -> staticStringValue text
    IR.CPrim p -> primitiveValue p
    IR.CCon c ->
      do
        constructor <- lookupConstructor c
        case constructor of
          (tag, arity) ->
            if (arity == 0)
              then cgPure (immediate ((tag * 8) + 4))
              else call "@mlf_constructor" (args2 (number tag) (number arity))
    IR.CLam n _ body -> do
      state <- get
      if Core.hasJumpTo (joinTargetIds state) body
        then failure "LLVM internal error: lambda closure captures enclosing join target"
        else do
          let captures = callbackNames state n body
              peeled = peelMultiLambda [n] body
              params = L.fst peeled
              inner = L.snd peeled
              arity = L.length params
              width = L.length captures
              useMulti =
                closureChainsEnabled state
                  && L.not (IR.hasJoin body)
                  && arity
                  >= 2
                  && arity
                  <= 4
                  && width
                  <= 1
                  && distinctNames (L.append captures params)
          if useMulti
            then do
              (code0, env0, desc0) <- multiLambdaPair captures params n body inner
              if L.null captures
                then staticClosureMultiConstantWithEnv code0 env0 desc0
                else do
                  env <- closureEnvironment scope captures
                  callPrivateHelper "@mlf.closure.multi.inline" (args3 (pointer code0) (pointer env) (pointer desc0))
            else do
              code <- callback captures (Just n) body
              if L.null captures
                then staticClosureConstant code
                else emitClosure scope code captures
    IR.CLet n _ rhs body ->
      if L.not noTailJoin && hasTailJoin expression
        then evaluateWithJoinExit scope expression
        else do
          fs <- gets functions
          if M.member O.compareName n fs
            then evaluateWithDemands True 0 (popPendingDemands demands) scope body
            else do
              state <- get
              case matchLetCprCase state n rhs body of
                Just match ->
                  evaluateLetCprCase "ptr" evaluateNoTailJoin scope match
                Nothing ->
                  emitDemandedLet demands fs scope n rhs body (evaluateWithDemands True 0)
    IR.CLetRec bindings body ->
      if L.not noTailJoin && hasTailJoin body
        then evaluateWithJoinExit scope expression
        else do
          recursive <- recursiveBindings scope bindings body
          evaluateNoTailJoin recursive body
    IR.CCase scrutinee mb _ alternatives ->
      if L.not noTailJoin && hasTailJoin expression
        then evaluateWithJoinExit scope expression
        else case IR.isSeqCore expression of
          Just (first, next) ->
            case first of
              IR.CVar x ->
                if isUnboxedVarBinding scope x
                  then evaluateNoTailJoin scope next
                  else do
                    v <- evaluate scope first
                    scope' <- markForcedExpr first v scope
                    evaluateNoTailJoin scope' next
              _ -> do
                v <- evaluate scope first
                scope' <- markForcedExpr first v scope
                evaluateNoTailJoin scope' next
          Nothing ->
            let ordinary remaining =
                  evaluateCase (\sc b -> evaluateWithDemands True remaining Nothing sc b) scope scrutinee mb alternatives
             in if skipped > 0 || L.isJust mb
                  then ordinary (if skipped > 0 then skipped - 1 else 0)
                  else case constructorSpine alternatives of
                    Right (constructor, depth, next, found, fallback) -> do
                      available <- gets constructors
                      case M.lookup compareString constructor available of
                        Just (tag, 2) -> evaluateConstructorSpine scope scrutinee constructor tag depth next found fallback
                        _ -> ordinary (depth - 1)
                    Left remaining -> ordinary remaining
    IR.CApp _ _ -> case staticTextOperand expression of
      Just literal -> literal
      Nothing ->
        case O.applications expression of
          (IR.CPrim PIfThenElse, [_, yes, no]) ->
            if L.not noTailJoin && (hasTailJoin yes || hasTailJoin no)
              then evaluateWithJoinExit scope expression
              else application scope expression
          (IR.CPrim PSeq, [_, next]) ->
            if L.not noTailJoin && hasTailJoin next
              then evaluateWithJoinExit scope expression
              else application scope expression
          _ -> application scope expression
    IR.CHole _ -> failure "LLVM unresolved dictionary evidence"

-- A saturated call to a known worker can bypass its boxed closure. Scan each
-- complete application spine once, including uses inside suspended arguments.
escapingWorkers :: Map XName A.WorkerFunction -> Set XName -> IR.CoreExpr -> Set XName
escapingWorkers fs found expression = case expression of
  IR.CApp _ _ -> case O.applications expression of
    (head, args) ->
      let inArgs = L.foldlStrict (escapingWorkers fs) found args
       in case head of
            IR.CVar name -> workerValueUse fs name args inArgs
            _ -> escapingWorkers fs inArgs head
  IR.CVar name -> workerValueUse fs name [] found
  _ -> L.foldlStrict (escapingWorkers fs) found (A.children expression)

workerValueUse :: Map XName A.WorkerFunction -> XName -> [IR.CoreExpr] -> Set XName -> Set XName
workerValueUse fs name args found = case M.lookup O.compareName name fs of
  Just f -> if L.length args == L.length (A.parameters f) then found else S.insert O.compareName name found
  Nothing -> found

-- A recursive group needs escape information only for its own captureless
-- workers. Collect these uses together as the syntax enters their groups.
-- A repeated recursive identity in raw input uses the scoped scan above.
indexWorkerEscapes :: Map XName A.WorkerFunction -> IR.CoreExpr -> WorkerEscapes
indexWorkerEscapes fs expression =
  observe
    fs
    IM.empty
    (WorkerEscapes IS.empty IS.empty IS.empty)
    expression

recursiveWorkerArity fs name = case M.lookup O.compareName name fs of
  Just f -> if L.null (A.captures f) then Just (L.length (A.parameters f)) else Nothing
  Nothing -> Nothing

enrollWorker fs (active, previous) (name, _, _) =
  case recursiveWorkerArity fs name of
    Just count -> case previous of
      WorkerEscapes entered repeated escaped ->
        let identity = O.nameId name
            duplicates = if IS.member identity entered then IS.insert identity repeated else repeated
         in (IM.insert identity count active, WorkerEscapes (IS.insert identity entered) duplicates escaped)
    Nothing -> (active, previous)

observeWorker active previous name arity =
  let identity = O.nameId name
   in case IM.lookup identity active of
        Just expected ->
          if arity == expected
            then previous
            else case previous of
              WorkerEscapes entered repeated escaped ->
                WorkerEscapes entered repeated (IS.insert identity escaped)
        Nothing -> previous

observeWorkerCall fs active previous expression =
  seq
    previous
    ( case O.applications expression of
        (head, args) ->
          let afterArgs = L.foldlStrict (observe fs active) previous args
           in case head of
                IR.CVar name -> observeWorker active afterArgs name (L.length args)
                _ -> observe fs active afterArgs head
    )

observe fs active previous expression =
  seq
    previous
    ( case expression of
        IR.CVar name -> observeWorker active previous name 0
        IR.CApp _ _ -> observeWorkerCall fs active previous expression
        IR.CLam _ _ body -> observe fs active previous body
        IR.CLet _ _ value body -> observe fs active (observe fs active previous value) body
        IR.CLetRec bindings body -> case L.foldlStrict (enrollWorker fs) (active, previous) bindings of
          (local, next) ->
            observe
              fs
              local
              (L.foldlStrict (\found (_, _, rhs) -> observe fs local found rhs) next bindings)
              body
        IR.CJoin _ _ _ rhs body -> observe fs active (observe fs active previous rhs) body
        IR.CJoinRec _ defs body ->
          observe
            fs
            active
            (L.foldlStrict (\found (_, _, rhs) -> observe fs active found rhs) previous defs)
            body
        IR.CJump _ args -> L.foldlStrict (observe fs active) previous args
        IR.CCase subject _ _ alternatives ->
          L.foldlStrict
            (\found (IR.CoreAlt _ body) -> observe fs active found body)
            (observe fs active previous subject)
            alternatives
        _ -> previous
    )

indexedWorkerEscape index fallback name = case index of
  Just (WorkerEscapes entered repeated escaped) ->
    let identity = O.nameId name
     in if IS.member identity entered && L.not (IS.member identity repeated)
          then IS.member identity escaped
          else S.member O.compareName name fallback
  Nothing -> S.member O.compareName name fallback

-- In a large recursive scope retain escaping function values once, rather than
-- rebuilding their environments at every lookup. Stack slots shorten the
-- SSA lifetimes of recursive roots; only entry-block slots are allowed.
-- Environments load their values and never capture addresses of these slots.
recursiveBindings :: Map XName CGBinding -> [(XName, IR.RuntimeRep, IR.CoreExpr)] -> IR.CoreExpr -> Build (Map XName CGBinding)
recursiveBindings scope bindings body = do
  state <- get
  let fs = functions state
      large = M.size scope + L.length bindings > 128 || O.remainingSize 16384 body < 0
      needsHole (name, _, _) =
        if isStaticString state name
          then False
          else case M.lookup O.compareName name fs of
            Nothing -> True
            Just f -> large && L.not (L.null (A.captures f))
      values = L.filter needsHole bindings
  current <- gets block
  holes <-
    L.mapM
      ( \(name, _, _) -> do
          hole <- call "@mlf_hole" []
          binding <-
            if large && eqString current "entry"
              then do
                slot <- result "alloca ptr, align 8"
                emit ("  store volatile ptr " ++ hole ++ ", ptr " ++ slot ++ ", align 8")
                cgPure (CGSlot slot False)
              else cgPure (CGBinding hole False)
          cgPure (name, binding)
      )
      values
  let recursive = M.union O.compareName (M.fromList O.compareName holes) scope
  L.mapM_
    ( \(name, _, rhs) -> do
        value <- thunk recursive rhs
        hole <- lookupName recursive name
        emit ("  call void @mlf_fill(ptr " ++ operand hole ++ ", ptr " ++ value ++ ")")
    )
    values
  cgPure recursive

-- A successful arm may only demand one of this constructor's fields as the
-- next subject. At the last constructor it returns a single field. Every
-- default has the same closed literal and binds nothing.
constructorSpine :: [IR.CoreAlt] -> Either Int (String, Int, Int, Int, Int)
constructorSpine alternatives =
  let matches n field = case field of Just other -> X.equalName n other; _ -> False
      selected n a b = case (matches n a, matches n b) of
        (True, False) -> Just 0
        (False, True) -> Just 1
        _ -> Nothing
      -- All prior levels matched this tag, field and literal. Their suffixes
      -- reach the same mismatch. The mismatching case can start another spine.
      scan constructor fallback step depth arms =
        let stop = Left (depth - 2)
         in case arms of
              [ IR.CoreAlt (XConstructorPattern name [a, b]) body,
                IR.CoreAlt (XDefaultPattern Nothing) (IR.CInt miss)
                ] ->
                  if L.not (eqString name constructor) || miss /= fallback
                    then stop
                    else case body of
                      IR.CCase (IR.CVar n) Nothing _ next -> case selected n a b of
                        Just field -> if field == step then scan constructor fallback step (depth + 1) next else stop
                        Nothing -> stop
                      IR.CVar n ->
                        if depth < 4
                          then stop
                          else case selected n a b of
                            Just field -> Right (constructor, depth, step, field, fallback)
                            Nothing -> stop
                      _ -> stop
              _ -> stop
   in case alternatives of
        [ IR.CoreAlt (XConstructorPattern constructor [a, b]) (IR.CCase (IR.CVar n) Nothing _ next),
          IR.CoreAlt (XDefaultPattern Nothing) (IR.CInt fallback)
          ] -> case selected n a b of
            Just step -> scan constructor fallback step 2 next
            Nothing -> Left 0
        _ -> Left 0

evaluateConstructorSpine scope subject constructor tag depth step found fallback = do
  first <- evaluate scope subject
  flags <- gets (\state -> M.findWithDefault compareString [] constructor (constructorFacts state))
  let strict field = L.fromMaybe False (L.at field flags)
      offset field = 8 + 8 * field
  saved <- get
  entry <- gets block
  loop <- fresh "spine.loop."
  matched <- fresh "spine.match."
  advance <- fresh "spine.tail."
  success <- fresh "spine.field."
  short <- fresh "spine.short."
  join <- fresh "spine.join."
  next <- fresh "%spine.next."
  decremented <- fresh "%spine.count."
  emit ("  br label %" ++ loop)
  loopLabel loop
  value <- phi "ptr" [(first, entry), (next, advance)]
  remaining <- phi "i64" [(showInt depth, entry), (decremented, advance)]
  actual <- constructorTag value
  same <- result ("icmp eq i64 " ++ actual ++ ", " ++ showInt tag)
  emit ("  br i1 " ++ same ++ ", label %" ++ matched ++ ", label %" ++ short)
  label matched
  last <- result ("icmp eq i64 " ++ remaining ++ ", 1")
  emit ("  br i1 " ++ last ++ ", label %" ++ success ++ ", label %" ++ advance)
  label advance
  address <- result ("getelementptr inbounds i8, ptr " ++ value ++ ", i64 " ++ showInt (offset step - 8))
  let load = "load ptr, ptr " ++ address ++ ", align 8, !tbaa !3"
  if strict step
    then emit ("  " ++ next ++ " = " ++ load)
    else do
      raw <- result load
      emit ("  " ++ next ++ " = call ptr @mlf.force(ptr " ++ raw ++ ")")
  emit ("  " ++ decremented ++ " = sub i64 " ++ remaining ++ ", 1")
  emit ("  br label %" ++ loop)
  label success
  field <- loadWhnfAt "ptr" value (offset found)
  answer <- if strict found then cgPure field else forceValue field
  emit ("  br label %" ++ join)
  label short
  modify (restoreBranchCaches saved)
  missed <- literalInteger fallback
  emit ("  br label %" ++ join)
  label join
  modify (restoreBranchCaches saved)
  phi "ptr" [(answer, success), (missed, short)]

evaluateCase ::
  (Map XName CGBinding -> IR.CoreExpr -> Build String) ->
  Map XName CGBinding ->
  IR.CoreExpr ->
  Maybe XName ->
  [IR.CoreAlt] ->
  Build String
evaluateCase finish scope scrutinee mb alternatives =
  case lookupUnboxedProd scope scrutinee of
    Just (ctor, fMap) -> dispatchUnboxedProd finish scope ctor fMap mb alternatives
    Nothing -> do
      state <- get
      case mb of
        Nothing ->
          case matchCprCase state scrutinee alternatives of
            Just match ->
              evaluateScrutineeCprCase "ptr" finish scope match alternatives
            Nothing -> evaluateCaseTyped "ptr" finish scope scrutinee Nothing alternatives
        Just _ -> evaluateCaseTyped "ptr" finish scope scrutinee mb alternatives

evaluateCaseTyped ::
  String ->
  (Map XName CGBinding -> IR.CoreExpr -> Build String) ->
  Map XName CGBinding ->
  IR.CoreExpr ->
  Maybe XName ->
  [IR.CoreAlt] ->
  Build String
evaluateCaseTyped ty finish scope scrutinee mb alternatives =
  case lookupUnboxedProd scope scrutinee of
    Just (ctor, fMap) -> dispatchUnboxedProd finish scope ctor fMap mb alternatives
    Nothing -> case alternatives of
      [IR.CoreAlt (XDefaultPattern optional) body] ->
        do
          value <- evaluate scope scrutinee
          scope' <- markForcedExpr scrutinee value scope
          let baseScope = bindOptional mb (CGBinding value True) scope'
              local = bindOptional optional (CGBinding value True) baseScope
          finish local body
      _ ->
        do
          value <- evaluate scope scrutinee
          single <- gets (singleCaseAlternative alternatives)
          case single of
            Just (IR.CoreAlt pattern body) -> do
              local <- caseScope scope value mb pattern body
              finish local body
            Nothing -> do
              labelled <-
                L.mapM
                  ( \alternative ->
                      do
                        name <- fresh "case."
                        cgPure (name, alternative)
                  )
                  alternatives
              missing <- fresh "case.missing."
              join <- fresh "case.join."
              let fallback = L.fromMaybe missing (caseFallback labelled)
              mayMiss <- dispatchCase value fallback labelled
              saved <- get
              incoming <-
                L.mapM
                  ( \alternative ->
                      do
                        modify (restoreBranchCaches saved)
                        evaluateAlternative finish scope value mb join alternative
                  )
                  labelled
              if mayMiss && eqString fallback missing
                then do
                  label missing
                  emit "  call void @mlf_match_failure()"
                  emit "  unreachable"
                else cgPure ()
              label join
              modify (restoreBranchCaches saved)
              phi ty incoming

bindOptional :: Maybe XName -> CGBinding -> Map XName CGBinding -> Map XName CGBinding
bindOptional optional value scope =
  case optional of
    Nothing -> scope
    Just name -> M.insert O.compareName name value scope

caseFallback :: [(String, IR.CoreAlt)] -> Maybe String
caseFallback entries =
  case entries of
    [] -> Nothing
    (label, IR.CoreAlt pattern _) : rest ->
      case pattern of
        XDefaultPattern _ -> Just label
        _ -> caseFallback rest

-- After evaluating the subject, a sole constructor of a checked product
-- can bind its fields directly in the current block, without an edge or phi.
singleCaseAlternative :: [IR.CoreAlt] -> Output -> Maybe IR.CoreAlt
singleCaseAlternative alternatives state = case alternatives of
  [alt@(IR.CoreAlt (XConstructorPattern name _) _)] ->
    case M.lookup compareString name (constructors state) of
      Just (tag, _) -> case M.lookup L.compareInt tag (caseDispatches state) of
        Just (_, 1, SingleCase) -> Just alt
        _ -> Nothing
      Nothing -> Nothing
  _ -> Nothing

-- Distinct arms from one checked family can use its representation
-- directly. A partial family must keep the original default for every
-- omitted tag. The caller still evaluates the scrutinee.
-- Return whether the emitted branches may refer to the fallback block.
dispatchCase :: String -> String -> [(String, IR.CoreAlt)] -> Build Bool
dispatchCase value fallback labelled = do
  entries <-
    L.mapM
      ( \(dest, IR.CoreAlt pat _) -> case pat of
          XDefaultPattern _ -> cgPure []
          XConstructorPattern name _ -> do
            descriptor <- lookupConstructor name
            cgPure [(L.fst descriptor, dest)]
      )
      labelled
  layouts <- gets caseDispatches
  let arms = L.concat entries
      generic = do tag <- constructorTag value; emitCaseSwitch tag fallback arms; cgPure True
      target tag = L.fromMaybe fallback (L.lookup eqInt tag arms)
  case arms of
    [] -> generic
    (tag, _) : rest -> case M.lookup L.compareInt tag layouts of
      Nothing -> generic
      Just (owner, width, plan) ->
        let member entry = case M.lookup L.compareInt (L.fst entry) layouts of
              Just (other, _, _) -> owner == other
              Nothing -> False
            distinct = S.size (S.fromList L.compareInt (L.map L.fst arms))
            complete = distinct == width
            switch key choices =
              if complete
                then emitExhaustiveSwitch key choices
                else emitArmSwitch key fallback choices
         in if distinct
              /= L.length arms
              || distinct
              > width
              || L.not (L.all member rest)
              || (L.not complete && L.not (L.isJust (caseFallback labelled)))
              then generic
              else do
                case plan of
                  SingleCase -> emit ("  br label %" ++ target tag)
                  HeapCases -> do key <- loadCtorIdentity value; switch key arms
                  ImmediateCases -> do
                    bits <- result ("ptrtoint ptr " ++ value ++ " to i64")
                    switch bits (L.map (\(n, dest) -> (n * 8 + 4, dest)) arms)
                  BinaryCase zero boxed -> do
                    empty <- result ("icmp eq ptr " ++ value ++ ", " ++ immediate (8 * zero + 4))
                    emit ("  br i1 " ++ empty ++ ", label %" ++ target zero ++ ", label %" ++ target boxed)
                  NullaryAndHeap zero -> do
                    let boxed = L.filter (\(n, _) -> n /= zero) arms
                    heap <- if L.null boxed then cgPure fallback else fresh "case.heap."
                    empty <- result ("icmp eq ptr " ++ value ++ ", " ++ immediate (8 * zero + 4))
                    emit ("  br i1 " ++ empty ++ ", label %" ++ target zero ++ ", label %" ++ heap)
                    if L.null boxed
                      then cgPure ()
                      else do
                        label heap
                        key <- loadCtorIdentity value
                        switch key boxed
                cgPure (L.not complete)

-- The family proof accounts for every possible tag. Use one real arm
-- as the default, and lower binary decisions to a single comparison.
emitExhaustiveSwitch :: String -> [(Int, String)] -> Build ()
emitExhaustiveSwitch key arms = case arms of
  [] -> failure "LLVM internal error: empty exhaustive constructor switch"
  [first, (_, otherwiseLabel)] -> emitArmSwitch key otherwiseLabel [first]
  (_, otherwiseLabel) : rest -> emitCaseSwitch key otherwiseLabel rest

emitArmSwitch :: String -> String -> [(Int, String)] -> Build ()
emitArmSwitch tag fallback [(n, yes)] = do
  hit <- result ("icmp eq i64 " ++ tag ++ ", " ++ showInt n)
  emit ("  br i1 " ++ hit ++ ", label %" ++ yes ++ ", label %" ++ fallback)
emitArmSwitch tag fallback arms = emitCaseSwitch tag fallback arms

emitCaseSwitch :: String -> String -> [(Int, String)] -> Build ()
emitCaseSwitch tag fallback arms = do
  emit ("  switch i64 " ++ tag ++ ", label %" ++ fallback ++ " [")
  L.mapM_ (\(n, dest) -> emit ("    i64 " ++ showInt n ++ ", label %" ++ dest)) arms
  emit "  ]"

caseSwitchEntry :: (String, IR.CoreAlt) -> Build [String]
caseSwitchEntry (label, IR.CoreAlt pattern _) =
  case pattern of
    XDefaultPattern _ -> cgPure []
    XConstructorPattern c _ ->
      do
        constructor <- lookupConstructor c
        cgPure (args1 ("    i64 " ++ (showInt (L.fst constructor) ++ (", label %" ++ label))))

evaluateAlternative ::
  (Map XName CGBinding -> IR.CoreExpr -> Build String) ->
  Map XName CGBinding ->
  String ->
  Maybe XName ->
  String ->
  (String, IR.CoreAlt) ->
  Build (String, String)
evaluateAlternative finish scope value mb join (entry, IR.CoreAlt pattern body) =
  do
    label entry
    local <- caseScope scope value mb pattern body
    result <- finish local body
    from <- gets block
    emit ("  br label %" ++ join)
    cgPure (result, from)

caseScope :: Map XName CGBinding -> String -> Maybe XName -> XPattern -> IR.CoreExpr -> Build (Map XName CGBinding)
-- The selected checked constructor is already a saturated WHNF.
-- One environment lookup suffices; field values remain lazy.
caseScope scope value mb pattern body =
  let baseScope = bindOptional mb (CGBinding value True) scope
   in case pattern of
        XDefaultPattern optional -> cgPure (bindOptional optional (CGBinding value True) baseScope)
        XConstructorPattern c names ->
          do
            constructor <- lookupConstructor c
            fs <- gets functions
            facts <- gets constructorFacts
            let flags = M.findWithDefault compareString [] c facts
            let needed = A.needed fs body
            let fields = L.filter (fieldNeeded needed) (L.zip (L.range 0 (L.length names - 1)) names)
            case constructor of
              (_, arity) ->
                if L.null fields
                  then cgPure baseScope
                  else do
                    L.foldM (bindField flags value (if arity <= 255 then 8 else 16)) baseScope fields

fieldNeeded :: Set XName -> (Int, Maybe XName) -> Bool
fieldNeeded needed (index, optional) =
  case optional of
    Nothing -> False
    Just name -> S.member O.compareName name needed

bindField ::
  [Bool] ->
  String ->
  Int ->
  Map XName CGBinding ->
  (Int, Maybe XName) ->
  Build (Map XName CGBinding)
bindField flags base offset env (index, optional) =
  case optional of
    Nothing -> cgPure env
    Just name ->
      do
        field <- loadWhnfAt "ptr" base (offset + (8 * index))
        cgPure
          ( M.insert
              O.compareName
              name
              (CGBinding field (L.fromMaybe False (L.at index flags)))
              env
          )

stActionProducesWhnf :: IR.CoreExpr -> Bool
stActionProducesWhnf action =
  case O.applications action of
    (IR.CPrim PLengthSTArray, [_]) -> True
    (IR.CPrim PNewSTArray, [_, _]) -> True
    (IR.CPrim PWriteSTArray, [_, _, _]) -> True
    (IR.CPrim PFreezeSTArray, [_]) -> True
    _ -> False

ioActionProducesWhnf :: IR.CoreExpr -> Bool
ioActionProducesWhnf action =
  case O.applications action of
    (IR.CPrim p, args) ->
      P.primitiveCode p
        /= P.primitiveCode PIOReturn
        && Core.isDirectIOPrimitive p (L.length args)
    _ -> False

stateHelper :: Primitive -> Maybe (String, [Bool])
stateHelper primitive =
  case primitive of
    PFreezeSTArray -> Just ("@mlf_st_freeze_array", args1 True)
    PNewSTArray -> Just ("@mlf_st_new_array", args2 True False)
    PReadSTArray -> Just ("@mlf_st_read_array", args2 True True)
    PWriteSTArray -> Just ("@mlf_st_write_array", args3 True True False)
    PLengthSTArray -> Just ("@mlf_st_length_array", args1 True)
    _ -> Nothing

-- Conditional zero write barrier for PWriteSTArray:
-- Only elide @mlf.wb.slot when the written value is BOTH proven WHNF on the dominating
-- path (never an unforced nursery thunk) AND nursery-exempt (tagged immediate Int/Bool/
-- nullary constructor, or oldgen/BDWGC GMP Int / Double / static String).
-- Ready to consume Track 2B-1's IntMap ScalarHint once wired.
isProvenWhnfErased :: Output -> Map XName CGBinding -> Map String String -> IR.CoreExpr -> Bool
isProvenWhnfErased state scope known expr =
  case expr of
    IR.CInt _ -> True
    IR.CDouble _ -> True
    IR.CBool _ -> True
    IR.CString _ -> True
    IR.CVar n -> readyNameBy (isStaticString state) scope known n
    IR.CCon c ->
      case M.lookup compareString c (constructors state) of
        Just (_, 0) -> True
        _ -> False
    _ -> False

isNurseryExemptErased :: Output -> Map XName CGBinding -> IR.CoreExpr -> Bool
isNurseryExemptErased state scope expr =
  case expr of
    IR.CInt _ -> True
    IR.CDouble _ -> True
    IR.CBool _ -> True
    IR.CString _ -> True
    IR.CCon c ->
      case M.lookup compareString c (constructors state) of
        Just (_, 0) -> True
        _ -> False
    IR.CVar n ->
      isStaticString state n
        || ( case M.lookup O.compareName n scope of
               Just (CGUnboxedDouble _) -> True
               _ -> False
           )
    _ -> False

canSkipSTWriteBarrier :: Map XName CGBinding -> [IR.CoreExpr] -> Build Bool
canSkipSTWriteBarrier scope args =
  case args of
    [_, _, valExpr] -> do
      state <- get
      known <- gets forcedValues
      let provenWhnf = isProvenWhnfErased state scope known valExpr
      cgPure
        ( provenWhnf
            && ( isNurseryExemptErased state scope valExpr
                   || WW.canSkipStArrayWriteBarrier
                     (constructors state)
                     (constructorFamilies state)
                     (workerWrapperPlan state)
                     provenWhnf
                     valExpr
               )
        )
    _ -> cgPure False

-- Execute checked state-array access directly, preserving bounds failures and
-- lazy cell values. The runtime still allocates arrays and handles opaque ST.
stateArray :: Primitive -> [String] -> Build String
stateArray = stateArrayWithWb False

stateArrayWithWb :: Bool -> Primitive -> [String] -> Build String
stateArrayWithWb skipWb p values =
  case values of
    [] -> failure "LLVM missing state array"
    array : rest ->
      do
        boundValueShared1 <- arrayView array
        case boundValueShared1 of
          (len, cells) ->
            do
              let lengthOnly =
                    case p of
                      PLengthSTArray -> True
                      _ -> False
              if lengthOnly
                then do
                  shifted <- result ("shl i64 " ++ (len ++ ", 1"))
                  bits <- result ("or i64 " ++ (shifted ++ ", 1"))
                  result ("inttoptr i64 " ++ (bits ++ " to ptr"))
                else case rest of
                  [] -> failure "LLVM missing state array index"
                  index : entries ->
                    do
                      bits <- result ("ptrtoint ptr " ++ (index ++ " to i64"))
                      i <- result ("ashr i64 " ++ (bits ++ ", 1"))
                      low <- result ("and i64 " ++ (bits ++ ", 1"))
                      tag <- result ("icmp ne i64 " ++ (low ++ ", 0"))
                      bounds <- result ("icmp ult i64 " ++ (i ++ (", " ++ len)))
                      ok <- result ("and i1 " ++ (tag ++ (", " ++ bounds)))
                      valid <- fresh "state.valid."
                      invalid <- fresh "state.invalid."
                      emit
                        ( "  br i1 "
                            ++ (ok ++ (", label %" ++ (valid ++ (", label %" ++ invalid))))
                        )
                      label invalid
                      emit "  call void @mlf_bounds_failure()"
                      emit "  unreachable"
                      label valid
                      address <-
                        result ("getelementptr ptr, ptr " ++ (cells ++ (", i64 " ++ i)))
                      let readOnly =
                            case p of
                              PReadSTArray -> True
                              _ -> False
                      if readOnly
                        then result ("load ptr, ptr " ++ (address ++ ", align 8, !tbaa !4"))
                        else case entries of
                          [entry] ->
                            do
                              emit
                                ( "  store ptr "
                                    ++ ( entry
                                           ++ (", ptr " ++ (address ++ ", align 8, !tbaa !4"))
                                       )
                                )
                              if skipWb
                                then cgPure ()
                                else
                                  emit
                                    ( "  call void @mlf.wb.slot(ptr "
                                        ++ ( cells
                                               ++ ( ", ptr "
                                                      ++ (address ++ (", ptr " ++ (entry ++ ")")))
                                                  )
                                           )
                                    )
                              cgPure (immediate 12)
                          _ -> failure "LLVM missing state array value"

-- Branch cache restore helper lives in Bootstrap.LLVM.Build (restoreBranchCaches).
-- Source literal cases are lowered to nested equalities. An Int in the
-- compact range has a canonical immediate representation, whose low bit
-- distinguishes it from heap-boxed Ints.
integerCaseKey :: IR.CoreExpr -> Maybe (XName, Int)
integerCaseKey condition = case O.applications condition of
  (IR.CPrim PEqInt, [IR.CVar name, IR.CInt value]) ->
    if N.smallBounds (value, value)
      then Just (name, 2 * value + 1)
      else Nothing
  _ -> Nothing

integerCases :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr -> Maybe (XName, [(Int, IR.CoreExpr)], IR.CoreExpr)
integerCases condition yes no = do
  (name, key) <- integerCaseKey condition
  let collect seen reversed next = case O.applications next of
        (IR.CPrim PIfThenElse, [test, branch, rest]) ->
          case integerCaseKey test of
            Just (use, bits) ->
              if O.eqName name use && L.not (S.member L.compareInt bits seen)
                then collect (S.insert L.compareInt bits seen) ((bits, branch) : reversed) rest
                else (reversed, next)
            Nothing -> (reversed, next)
        _ -> (reversed, next)
  case collect (S.singleton key) [(key, yes)] no of
    (arms, fallback) ->
      if L.null (L.drop 2 arms) then Nothing else Just (name, L.reverse arms, fallback)

finishIntegerCases ::
  (Map XName CGBinding -> IR.CoreExpr -> Build ()) ->
  Map XName CGBinding ->
  XName ->
  [(Int, IR.CoreExpr)] ->
  IR.CoreExpr ->
  Build ()
finishIntegerCases finish scope name arms fallback =
  let ordinary = finishIntegerSwitch finish scope name arms fallback
   in if M.member O.compareName caseString scope
        then ordinary
        else do
          state <- get
          case largestStringCaseRun state arms of
            Just run@(DenseStringRun offset start count body expected texts) ->
              let partial = finishPartialStringCase finish scope name arms fallback run
               in if offset /= 0 || L.not (L.null (L.drop count arms))
                    then partial
                    else case stringCaseKey state fallback of
                      Just (_, fields, defaultText) ->
                        if L.eqList eqString expected fields
                          then emitDenseStringCases finish scope name start body texts defaultText
                          else partial
                      Nothing -> partial
            Nothing -> ordinary

-- Replace one static string in each arm with a common operand. The exact
-- callback key checks the remaining expression, including worker captures.
-- Choosing the operand does not evaluate any part of the continuation.
caseString :: XName
caseString = XName (0 - 9223372036854775807) "case string"

stringCaseTemplate :: IR.CoreExpr -> Maybe (IR.CoreExpr, Maybe String)
stringCaseTemplate expression =
  let intact = Just (expression, Nothing)
      combineLit first second = case first of
        Nothing -> Just second
        Just _ -> case second of Nothing -> Just first; Just _ -> Nothing
      matchPair combine function argument = do
        (f, first) <- stringCaseTemplate function
        (a, second) <- stringCaseTemplate argument
        literal <- combineLit first second
        Just (combine f a, literal)
   in case expression of
        IR.CString value -> Just (IR.CVar caseString, Just value)
        IR.CVar name -> if O.eqName name caseString then Nothing else intact
        IR.CApp function argument -> matchPair IR.CApp function argument
        IR.CLet name rep rhs body ->
          if O.eqName name caseString then Nothing else matchPair (IR.CLet name rep) rhs body
        IR.CCase subject mb rep [IR.CoreAlt pattern body] ->
          if (case mb of Just m -> O.eqName caseString m; Nothing -> False)
            || L.any (O.eqName caseString) (X.patternNames pattern)
            then Nothing
            else matchPair (\value branch -> IR.CCase value mb rep [IR.CoreAlt pattern branch]) subject body
        IR.CPrim _ -> intact
        IR.CCon _ -> intact
        IR.CInt _ -> intact
        _ -> Nothing

stringCaseKey :: Output -> IR.CoreExpr -> Maybe (IR.CoreExpr, [String], String)
stringCaseKey state branch =
  if O.remainingSize 128 branch < 0
    then Nothing
    else case stringCaseTemplate branch of
      Just (template, Just literal) -> do
        key <- callbackTerm state M.empty template
        Just (template, key, literal)
      _ -> Nothing

data DenseStringRun = DenseStringRun Int Int Int IR.CoreExpr [String] [String]

-- Completed runs do not overlap. Consume each arm once except for the first
-- arm after a run, whose key also starts the next candidate.
largestStringCaseRun :: Output -> [(Int, IR.CoreExpr)] -> Maybe DenseStringRun
largestStringCaseRun state arms =
  let consume expected key count reversed remaining =
        let done = (count, reversed, remaining)
         in case remaining of
              (actual, arm) : rest ->
                if key /= actual
                  then done
                  else case stringCaseKey state arm of
                    Just (_, fields, literal) ->
                      if L.eqList eqString expected fields
                        then
                          let next = key + 2; size = count + 1
                           in seq
                                next
                                ( seq
                                    size
                                    (consume expected next size (literal : reversed) rest)
                                )
                        else done
                    Nothing -> done
              [] -> done
      scan offset largest best remaining = case remaining of
        [] -> best
        (start, arm) : rest -> case stringCaseKey state arm of
          Nothing -> scan (offset + 1) largest best rest
          Just (template, expected, literal) ->
            case consume expected (start + 2) 1 [literal] rest of
              (count, reversed, trailing) ->
                let next = offset + count
                 in seq
                      next
                      ( if count > largest
                          then scan next count (Just (DenseStringRun offset start count template expected (L.reverse reversed))) trailing
                          else scan next largest best trailing
                      )
   in if L.null (L.drop 7 arms) || M.member O.compareName caseString (functions state)
        then Nothing
        else scan 0 7 Nothing arms

finishPartialStringCase ::
  (Map XName CGBinding -> IR.CoreExpr -> Build ()) ->
  Map XName CGBinding ->
  XName ->
  [(Int, IR.CoreExpr)] ->
  IR.CoreExpr ->
  DenseStringRun ->
  Build ()
finishPartialStringCase finish scope name arms fallback (DenseStringRun offset start count body _ entries) = do
  value <- evaluate scope (IR.CVar name)
  let strict = M.insert O.compareName name (CGBinding value True) scope
  bits <- result ("ptrtoint ptr " ++ value ++ " to i64")
  (index, inside) <- denseStringIndex bits start count
  finishChoice
    inside
    ( do
        (tableType, table) <- denseStringTable strict count entries
        selected <- loadStringCase tableType table index
        finish (M.insert O.compareName caseString (CGBinding selected True) strict) body
    )
    ( emitIntegerSwitch
        finish
        strict
        bits
        (L.append (L.take offset arms) (L.drop (offset + count) arms))
        fallback
    )

emitDenseStringCases ::
  (Map XName CGBinding -> IR.CoreExpr -> Build ()) ->
  Map XName CGBinding ->
  XName ->
  Int ->
  IR.CoreExpr ->
  [String] ->
  String ->
  Build ()
emitDenseStringCases finish scope name start body entries defaultText = do
  value <- evaluate scope (IR.CVar name)
  let strict = M.insert O.compareName name (CGBinding value True) scope
      count = L.length entries
  (tableType, table) <- denseStringTable strict count entries
  fallback <- evaluateBody strict (IR.CString defaultText)
  bits <- result ("ptrtoint ptr " ++ value ++ " to i64")
  (index, inside) <- denseStringIndex bits start count
  selected <- choose "ptr" inside (loadStringCase tableType table index) (cgPure fallback)
  finish (M.insert O.compareName caseString (CGBinding selected True) strict) body

denseStringTable :: Map XName CGBinding -> Int -> [String] -> Build (String, String)
denseStringTable scope count entries = do
  literals <- L.mapM (\text -> evaluateBody scope (IR.CString text)) entries
  table <- fresh "@mlf.case.strings."
  let tableType = "[" ++ showInt count ++ " x ptr]"
      declaration =
        table
          ++ " = private unnamed_addr constant "
          ++ tableType
          ++ " ["
          ++ L.intercalate ", " (L.map pointer literals)
          ++ "], align 8"
  modify (\state -> withConstants (declaration : constants state) state)
  cgPure (tableType, table)

denseStringIndex :: String -> Int -> Int -> Build (String, String)
denseStringIndex bits start count = do
  -- Successive keys differ by two. Check the tag as well as the unsigned
  -- index before touching the table, so boxed Ints take the default.
  adjusted <- result ("sub i64 " ++ bits ++ ", " ++ showInt start)
  index <- result ("lshr i64 " ++ adjusted ++ ", 1")
  tagged <- result ("trunc i64 " ++ bits ++ " to i1")
  bounded <- result ("icmp ult i64 " ++ index ++ ", " ++ showInt count)
  inside <- result ("and i1 " ++ tagged ++ ", " ++ bounded)
  cgPure (index, inside)

loadStringCase :: String -> String -> String -> Build String
loadStringCase tableType table index = do
  slot <- result ("getelementptr inbounds " ++ tableType ++ ", ptr " ++ table ++ ", i64 0, i64 " ++ index)
  result ("load ptr, ptr " ++ slot ++ ", align 8")

finishIntegerSwitch ::
  (Map XName CGBinding -> IR.CoreExpr -> Build ()) ->
  Map XName CGBinding ->
  XName ->
  [(Int, IR.CoreExpr)] ->
  IR.CoreExpr ->
  Build ()
finishIntegerSwitch finish scope name arms fallback = do
  value <- evaluate scope (IR.CVar name)
  bits <- result ("ptrtoint ptr " ++ value ++ " to i64")
  let strict = M.insert O.compareName name (CGBinding value True) scope
  emitIntegerSwitch finish strict bits arms fallback

emitIntegerSwitch ::
  (Map XName CGBinding -> IR.CoreExpr -> Build ()) ->
  Map XName CGBinding ->
  String ->
  [(Int, IR.CoreExpr)] ->
  IR.CoreExpr ->
  Build ()
emitIntegerSwitch finish strict bits arms fallback = do
  saved <- get
  defaultLabel <- fresh "int.default."
  labelled <-
    L.mapM
      ( \(key, body) -> do
          entry <- fresh "int.case."
          cgPure (key, body, entry)
      )
      arms
  emit ("  switch i64 " ++ bits ++ ", label %" ++ defaultLabel ++ " [")
  L.mapM_ (\(key, _, entry) -> emit ("    i64 " ++ showInt key ++ ", label %" ++ entry)) labelled
  emit "  ]"
  L.mapM_
    ( \(_, body, entry) -> do
        modify (restoreBranchCaches saved)
        label entry
        finish strict body
    )
    labelled
  modify (restoreBranchCaches saved)
  label defaultLabel
  finish strict fallback

finishChoice :: String -> Build () -> Build () -> Build ()
finishChoice condition yes no =
  do
    saved <- get
    yesLabel <- fresh "yes."
    noLabel <- fresh "no."
    emit ("  br i1 " ++ (condition ++ (", label %" ++ (yesLabel ++ (", label %" ++ noLabel)))))
    label yesLabel
    yes
    modify (restoreBranchCaches saved)
    label noLabel
    no

finishCase ::
  (Map XName CGBinding -> IR.CoreExpr -> Build ()) ->
  Map XName CGBinding ->
  IR.CoreExpr ->
  Maybe XName ->
  [IR.CoreAlt] ->
  Build ()
finishCase finish scope scrutinee mb alternatives =
  case lookupUnboxedProd scope scrutinee of
    Just (ctor, fMap) -> dispatchUnboxedProd finish scope ctor fMap mb alternatives
    Nothing -> case alternatives of
      [IR.CoreAlt (XDefaultPattern name) body] ->
        do
          value <- evaluate scope scrutinee
          scope' <- markForcedExpr scrutinee value scope
          let baseScope = bindOptional mb (CGBinding value True) scope'
              local = bindOptional name (CGBinding value True) baseScope
          finish local body
      _ ->
        do
          value <- evaluate scope scrutinee
          single <- gets (singleCaseAlternative alternatives)
          case single of
            Just (IR.CoreAlt pattern body) -> do
              local <- caseScope scope value mb pattern body
              finish local body
            Nothing -> do
              labelled <-
                L.mapM
                  ( \a ->
                      do
                        entry <- fresh "case."
                        cgPure (entry, a)
                  )
                  alternatives
              missing <- fresh "case.missing."
              let fallback = L.fromMaybe missing (caseFallback labelled)
              mayMiss <- dispatchCase value fallback labelled
              saved <- get
              L.mapM_
                ( \entry ->
                    case entry of
                      (name, IR.CoreAlt pattern body) ->
                        do
                          modify (restoreBranchCaches saved)
                          label name
                          local <- caseScope scope value mb pattern body
                          finish local body
                )
                labelled
              if mayMiss && eqString fallback missing
                then do
                  label missing
                  emit "  call void @mlf_match_failure()"
                  emit "  unreachable"
                else cgPure ()

stateWorker :: XName -> A.WorkerFunction -> Build String
-- Preserve the explicit runtime stack for arbitrarily deep state binds.
stateWorker name f =
  do
    let symbol = ("@mlf.st.worker." ++ showInt (O.nameId name))
    let names = L.append (A.captures f) (A.parameters f)
    let registers = L.map (\i -> ("%a" ++ showInt i)) (L.range 0 (L.length names - 1))
    seen <- gets (\state -> S.member O.compareName name (stateWorkers state))
    if seen
      then cgPure ()
      else do
        modify
          ( \state ->
              withStateWorkers (S.insert O.compareName name (stateWorkers state)) state
          )
        let scope =
              M.fromList
                O.compareName
                ( L.zipWith
                    ( \n register ->
                        (n, CGWorkerArgument register (S.member O.compareName n (A.strict f)))
                    )
                    names
                    registers
                )
        definitionBody
          symbol
          ("i64 %st.fuel" : L.map pointer registers)
          ( do
              exhausted <- result "icmp eq i64 %st.fuel, 0"
              finishChoice
                exhausted
                ( do
                    action <- invokeBoxedWorker scope name f (L.map IR.CVar (A.parameters f))
                    value <- call "@mlf_execute_st_lazy" (args1 (pointer action))
                    emit ("  ret ptr " ++ value)
                )
                ( do
                    fuel <- result "sub i64 %st.fuel, 1"
                    executeSTCoreCont
                      (Just (L.length names, "%st.fuel"))
                      fuel
                      False
                      Nothing
                      (\v -> emit ("  ret ptr " ++ v))
                      scope
                      (A.functionBody f)
                )
          )
    cgPure symbol

-- The IO description captures its operands without entering them. Each IO
-- execution runs the checked ST action and returns its still-lazy result.
-- Keep the environment intact because the same IO action may run again.
stateIOAction :: Map XName CGBinding -> IR.CoreExpr -> Build String
stateIOAction scope action = do
  state <- get
  let captures = S.toList (A.neededExcluding (staticExcluded state) (functions state) action)
  name <- fresh "@mlf.st.io."
  definitionBody
    name
    (args2 "ptr %env" "ptr %arg")
    ( do
        saved <- readEnvironment captures
        executeSTCoreCont Nothing "512" False Nothing (\v -> emit ("  ret ptr " ++ v)) saved action
    )
  env <- environment scope captures
  call "@mlf_native_io_value" (args2 (pointer name) (pointer env))

emitCrateFactoryInit :: Map XName CGBinding -> XName -> String -> Int -> [IR.CoreExpr] -> Build String
emitCrateFactoryInit scope factoryName prefix arity args = do
  fallbacks <- gets (\state -> lookupFactoryFallbacks state factoryName)
  let arrTy = "[" ++ showInt arity ++ " x ptr]"
      invokeInit localScope = do
        buf <- result ("alloca " ++ arrTy ++ ", align 8")
        values <- L.mapM (thunk localScope) args
        L.mapM_
          ( \(index, value) -> do
              slot <- result ("getelementptr inbounds " ++ arrTy ++ ", ptr " ++ buf ++ ", i64 0, i64 " ++ showInt index)
              emit ("  store ptr " ++ value ++ ", ptr " ++ slot ++ ", align 8")
          )
          (L.zip (L.range 0 (arity - 1)) values)
        L.mapM_
          ( \(importSlot, fallbackIdx) -> case L.at importSlot values of
              Nothing -> failure "LLVM invalid direct fallback import slot"
              Just value -> do
                fbSlot <- result ("getelementptr ptr, ptr @mlf_direct_fallback, i64 " ++ showInt fallbackIdx)
                emit ("  store ptr " ++ value ++ ", ptr " ++ fbSlot ++ ", align 8")
          )
          fallbacks
        call ("@" ++ prefix ++ "_init") (args1 (pointer buf))
  current <- gets block
  if eqString current "entry"
    then invokeInit scope
    else do
      state <- get
      let excluded = staticExcluded state
          fs = functions state
          captures = S.toList (S.unions O.compareName (L.map (A.neededExcluding excluded fs) args))
      code <- callbackFreshWith (\local _ -> invokeInit local) False captures Nothing (IR.CInt 0)
      env <- environment scope captures
      call code (args2 (pointer env) "ptr null")

invokeDirectWorker :: Map XName CGBinding -> DirectWorker -> [IR.CoreExpr] -> Build String
invokeDirectWorker scope dw args = do
  let sym = directWorkerSymbol dw; arity = directWorkerArity dw; order = directWorkerStrictOrder dw
  recordDirectWorkerCall sym arity
  prepared <-
    L.foldM
      ( \known idx -> case L.at idx args of
          Nothing -> failure "LLVM invalid direct worker strict index"
          Just argument -> do
            value <- evaluate scope argument
            cgPure (IM.insert idx value known)
      )
      IM.empty
      order
  values <-
    L.mapM
      ( \(idx, argument) -> case IM.lookup idx prepared of
          Just value -> cgPure value
          Nothing -> thunk scope argument
      )
      (L.zip (L.range 0 (arity - 1)) args)
  call sym (L.map pointer values)

application :: Map XName CGBinding -> IR.CoreExpr -> Build String
-- Checked Bool values in WHNF use the canonical immediates 2 and 6.
application scope expression =
  do
    state <- get
    let fs = functions state
    case WW.matchStrictWrapper (strictWrappers state) expression of
      Just (WW.StrictCtorCall ctor strictBits cArgs) -> do
        constructor <- lookupConstructor ctor
        case constructor of
          (tag, arity) ->
            if L.length cArgs == arity && L.length strictBits == arity
              then constructFieldsWithStrict scope ctor tag strictBits cArgs
              else genericApplication scope expression
      Nothing -> case O.applications expression of
        (IR.CVar n, args) ->
          case lookupCrateFactory state n of
            Just (prefix, arity) ->
              if L.length args == arity
                then emitCrateFactoryInit scope n prefix arity args
                else failure "LLVM unsaturated crate factory"
            Nothing ->
              case lookupDirectWorker state n of
                Just dw ->
                  if L.length args == directWorkerArity dw
                    then invokeDirectWorker scope dw args
                    else genericApplication scope expression
                Nothing ->
                  case M.lookup O.compareName n fs of
                    Just f ->
                      if (L.length args == L.length (A.parameters f))
                        then invoke scope n f args
                        else genericApplication scope expression
                    Nothing -> genericApplication scope expression
        (IR.CPrim PIfThenElse, [c, a, b]) ->
          do
            condition <- evaluate scope c
            test <- result ("icmp eq ptr " ++ (condition ++ (", " ++ immediate 6)))
            choose "ptr" test (evaluate scope a) (evaluate scope b)
        (IR.CPrim PRunST, [action]) ->
          do
            value <- executeSTVal "512" scope action
            forceBinding (CGBinding value False)
        (IR.CPrim PIOBind, [act, contExpr]) ->
          case contExpr of
            IR.CLam x _ next ->
              if IR.hasJoin next || Core.isDirectIOActionWith (directIOModes state) act
                then emitIOBindCore scope act x next
                else primitiveApplication scope PIOBind [act, contExpr]
            _ -> primitiveApplication scope PIOBind [act, contExpr]
        (IR.CPrim PSTToIO, [action]) -> stateIOAction scope action
        (IR.CPrim PSeq, [a, b]) ->
          case a of
            IR.CVar x ->
              if isUnboxedVarBinding scope x
                then evaluate scope b
                else do
                  v <- evaluate scope a
                  scope' <- markForcedExpr a v scope
                  evaluate scope' b
            _ -> do
              v <- evaluate scope a
              scope' <- markForcedExpr a v scope
              evaluate scope' b
        (IR.CPrim p, args) ->
          if (L.length args == P.primitiveArity p)
            then primitiveApplication scope p args
            else genericApplication scope expression
        (IR.CCon c, args) ->
          do
            constructor <- lookupConstructor c
            case constructor of
              (tag, arity) ->
                if (L.length args == arity)
                  then constructFields scope c tag args
                  else genericApplication scope expression
        _ -> genericApplication scope expression

-- A compact constructor with immediate fields is closed and total. Its
-- allocation can be delayed until its parent consumes the value.
data LiteralRow = LiteralRow Int [Int]

literalRow :: Map String (Int, Int) -> IR.CoreExpr -> Maybe LiteralRow
literalRow cs expression =
  let word field = case field of
        IR.CInt n -> if N.smallBounds (n, n) then Just (2 * n + 1) else Nothing
        IR.CBool b -> Just (if b then 6 else 2)
        IR.CCon name -> case M.lookup compareString name cs of
          Just (tag, 0) -> Just (tag * 8 + 4)
          _ -> Nothing
        _ -> Nothing
      row name arity fields = case M.lookup compareString name cs of
        Just (tag, n) ->
          if arity == n
            then do
              words <- L.mapM word fields
              Just (LiteralRow tag words)
            else Nothing
        Nothing -> Nothing
   in case O.applications expression of
        (IR.CCon name, [a]) -> row name 1 [a]
        (IR.CCon name, [a, b]) -> row name 2 [a, b]
        _ -> Nothing

-- Compact words in successive rows can form one arithmetic progression per
-- field. Keep the last row and the backward strides so construction still
-- proceeds from the tail toward the head. Each step uses wrapping Int64.
data RowProgression = RowProgression Int [Int] [Int] IR.CoreExpr

rowProgression :: Map String (Int, Int) -> String -> LiteralRow -> IR.CoreExpr -> Maybe RowProgression
rowProgression cs name (LiteralRow tag first) rest =
  let next term = case O.applications term of
        (IR.CCon cell, [field, tail]) ->
          if eqString cell name
            then case literalRow cs field of
              Just (LiteralRow other words) -> if other == tag then Just (words, tail) else Nothing
              Nothing -> Nothing
            else Nothing
        _ -> Nothing
      follows stride last words = case (stride, last, words) of
        ([dx], [x], [a]) -> a + dx == x
        ([dx, dy], [x, y], [a, b]) -> a + dx == x && b + dy == y
        _ -> False
      collect stride count last term =
        let finish = if count >= 8 then Just (RowProgression count last stride term) else Nothing
         in seq
              count
              ( case next term of
                  Just (words, tail) ->
                    if follows stride last words
                      then collect stride (count + 1) words tail
                      else finish
                  Nothing -> finish
              )
   in case next rest of
        Just (second, tail) ->
          if L.length first == L.length second
            then
              collect (L.zipWith (-) first second) 2 second tail
            else Nothing
        Nothing -> Nothing

literalConstructorField :: Map String (Int, Int) -> IR.CoreExpr -> Bool
literalConstructorField cs expression = case literalRow cs expression of
  Just _ -> True
  Nothing -> False

-- Evaluate saturated strict constructor fields left-to-right (normalizing CGSlot
-- bindings as each strict field is forced) before emitting inline construction.
-- Ready to be driven directly by Track 2B-1's wrapperIds :: IntMap ((,) String ([] Bool)).
constructFieldsWithStrict :: Map XName CGBinding -> String -> Int -> [Bool] -> [IR.CoreExpr] -> Build String
constructFieldsWithStrict scope name tag strictFlags args =
  if L.not (L.any (\b -> b) strictFlags)
    then constructFields scope name tag args
    else do
      let step (sc, acc) (isStrict, arg) =
            if isStrict
              then do
                v <- evaluate sc arg
                sc' <- markForcedExpr arg v sc
                cgPure (sc', v : acc)
              else do
                v <- thunk sc arg
                cgPure (sc, v : acc)
      (_, revFields) <- L.foldM step (scope, []) (L.zip strictFlags args)
      staticOrDynamicConstructor tag (L.reverse revFields)

constructFields :: Map XName CGBinding -> String -> Int -> [IR.CoreExpr] -> Build String
constructFields scope name tag args =
  let ordinary = do fields <- L.mapM (thunk scope) args; staticOrDynamicConstructor tag fields
   in case args of
        [field, rest] ->
          case O.applications rest of
            (IR.CCon next, [_, _]) ->
              if eqString name next
                then do
                  cs <- gets constructors
                  case literalRow cs field of
                    Just row@(LiteralRow rowTag _) -> case rowProgression cs name row rest of
                      Just (RowProgression count words strides tail) -> do
                        suffix <- thunk scope tail
                        callConstructor
                          ("@mlf.construct.strides." ++ showInt (L.length words))
                          (L.append (L.map number (L.append words strides)) [number count, number rowTag, number tag, pointer suffix])
                      Nothing -> literalConstructorPrefix scope cs name tag (field, row) rest
                    Nothing -> ordinary
                else ordinary
            _ -> ordinary
        _ -> ordinary

-- Emit a run of closed fields from its tail toward its head, so each field
-- stays live only until the following cell. Outline full chunks as functions
-- of the tail alone; the caller builds an arbitrary lazy tail exactly once.
literalConstructorPrefix ::
  Map XName CGBinding ->
  Map String (Int, Int) ->
  String ->
  Int ->
  (IR.CoreExpr, LiteralRow) ->
  IR.CoreExpr ->
  Build String
literalConstructorPrefix scope cs name tag first rest =
  let capacity = 128
      prepend tail (field, _) = do
        value <- thunk M.empty field
        constructorValue tag [value, tail]
      emitRows tail fields = case fields of
        (_, LiteralRow rowTag firstWords) : _ ->
          let width = L.length firstWords
              same (_, LiteralRow other words) = rowTag == other && L.length words == width
              columns (_, LiteralRow _ words) = words
           in if L.not (L.null (L.drop 7 fields)) && L.all same fields
                then do
                  table <- fresh "@mlf.literal.rows."
                  let words = L.concatMap columns fields; count = L.length fields
                  let declaration =
                        L.concatStrings
                          [ table,
                            " = private unnamed_addr constant [",
                            showInt (count * width),
                            " x i64] [",
                            L.intercalate ", " (L.map number words),
                            "], align 8"
                          ]
                  modify (\state -> withConstants (declaration : constants state) state)
                  callConstructor
                    ("@mlf.construct.rows." ++ showInt width)
                    [pointer table, number count, number rowTag, number tag, pointer tail]
                else L.foldM prepend tail fields
        [] -> cgPure tail
      collect remaining fields chunks term =
        if remaining == 0
          then do
            symbol <- fresh "@mlf.constructor.prefix."
            definition symbol ["ptr %tail"] (emitRows "%tail" fields)
            collect capacity [] (symbol : chunks) term
          else
            let finish = do
                  tail <- thunk scope term
                  suffix <- emitRows tail fields
                  L.foldM (\value symbol -> call symbol [pointer value]) suffix chunks
             in case O.applications term of
                  (IR.CCon next, [field, tail]) ->
                    if eqString name next
                      then case literalRow cs field of
                        Just row -> collect (remaining - 1) ((field, row) : fields) chunks tail
                        Nothing -> finish
                      else finish
                  _ -> finish
   in collect (capacity - 1) [first] [] rest

-- Inside a strict expression Int operations wrap at 64 bits, independently of
-- the tagged representation. Keep the intermediate words raw and tag only
-- the result. Dynamic and out-of-range shifts retain the runtime's semantics.
wordOpcode :: Primitive -> IR.CoreExpr -> Maybe String
wordOpcode p rhs =
  let shift op = case rhs of
        IR.CInt n -> if n >= 0 && n < 64 then Just op else Nothing
        _ -> Nothing
   in case p of
        PAddInt -> Just "add"
        PSubInt -> Just "sub"
        PMulInt -> Just "mul"
        PAndInt -> Just "and"
        POrInt -> Just "or"
        PXorInt -> Just "xor"
        PShiftLInt -> shift "shl"
        PShiftRInt -> shift "ashr"
        PUnsignedShiftRInt -> shift "lshr"
        _ -> Nothing

wordExpression :: IR.CoreExpr -> Maybe (String, IR.CoreExpr, IR.CoreExpr)
wordExpression expression = case expression of
  IR.CApp (IR.CApp (IR.CPrim p) a) b -> case wordOpcode p b of
    Nothing -> Nothing
    Just op -> Just (op, a, b)
  _ -> Nothing

wordOperand :: Map XName CGBinding -> IR.CoreExpr -> Build String
wordOperand scope expr = case expr of
  IR.CInt n -> cgPure (showInt n)
  _ -> case wordExpression expr of
    Just (op, a, b) -> emitWordOperation scope op a b
    Nothing -> do
      value <- evaluate scope expr
      bits <- unboxInt64Ptr value
      facts <- gets scalarRanges
      N.unboxInt64Value facts value bits

emitWordOperation :: Map XName CGBinding -> String -> IR.CoreExpr -> IR.CoreExpr -> Build String
emitWordOperation scope op a b = do
  x <- wordOperand scope a
  y <- wordOperand scope b
  result (op ++ " i64 " ++ x ++ ", " ++ y)

-- A single primitive already has a compact tagged path. Require a nested
-- operation to avoid adding unboxing branches to ordinary comparisons.
wordChain :: Map XName CGBinding -> Primitive -> IR.CoreExpr -> IR.CoreExpr -> Build String -> Build String
wordChain scope p a b fallback =
  let nested e = case wordExpression e of
        Nothing -> False
        Just _ -> True
      compareWords predicate = do
        test <- emitWordOperation scope predicate a b
        result ("select i1 " ++ test ++ ", ptr " ++ immediate 6 ++ ", ptr " ++ immediate 2)
   in if nested a || nested b
        then case p of
          PEqInt -> compareWords "icmp eq"
          PLtInt -> compareWords "icmp slt"
          PUnsignedLtInt -> compareWords "icmp ult"
          _ -> case wordOpcode p b of
            Nothing -> fallback
            Just op -> do
              value <- emitWordOperation scope op a b
              N.tryTagInt64OrSlow value (call "@mlf_box_int64" (args1 ("i64 " ++ value)))
        else fallback

primitiveApplication :: Map XName CGBinding -> Primitive -> [IR.CoreExpr] -> Build String
primitiveApplication scope p args =
  do
    inline <- gets inlinePrimitives
    case (inline, args) of
      (True, [argA, argB]) ->
        case p of
          PAddDouble -> do x <- evaluateDouble scope argA; y <- evaluateDouble scope argB; r <- doubleArithUnboxed p x y; boxDoubleVal r
          PSubDouble -> do x <- evaluateDouble scope argA; y <- evaluateDouble scope argB; r <- doubleArithUnboxed p x y; boxDoubleVal r
          PMulDouble -> do x <- evaluateDouble scope argA; y <- evaluateDouble scope argB; r <- doubleArithUnboxed p x y; boxDoubleVal r
          PDivDouble -> do x <- evaluateDouble scope argA; y <- evaluateDouble scope argB; r <- doubleArithUnboxed p x y; boxDoubleVal r
          PAtan2Double -> do x <- evaluateDouble scope argA; y <- evaluateDouble scope argB; r <- result ("call double @mlf_atan2(double " ++ (x ++ (", double " ++ (y ++ ")")))); boxDoubleVal r
          PEqDouble -> do x <- evaluateDouble scope argA; y <- evaluateDouble scope argB; doubleCompareUnboxed p x y
          PLtDouble -> do x <- evaluateDouble scope argA; y <- evaluateDouble scope argB; doubleCompareUnboxed p x y
          _ -> wordChain scope p argA argB (primitiveApplicationBoxed inline scope p args)
      (True, [argA]) ->
        case p of
          PSqrtDouble -> do x <- evaluateDouble scope argA; r <- result ("call double @llvm.sqrt.f64(double " ++ (x ++ ")")); boxDoubleVal r
          PSinDouble -> do x <- evaluateDouble scope argA; r <- result ("call double @mlf_sin(double " ++ (x ++ ")")); boxDoubleVal r
          PCosDouble -> do x <- evaluateDouble scope argA; r <- result ("call double @mlf_cos(double " ++ (x ++ ")")); boxDoubleVal r
          PExpDouble -> do x <- evaluateDouble scope argA; r <- result ("call double @mlf_exp(double " ++ (x ++ ")")); boxDoubleVal r
          PIntToDouble -> do x <- evaluate scope argA; r <- intToDoubleUnboxed x; boxDoubleVal r
          _ -> primitiveApplicationBoxed inline scope p args
      _ -> primitiveApplicationBoxed inline scope p args

primitiveApplicationBoxed :: Bool -> Map XName CGBinding -> Primitive -> [IR.CoreExpr] -> Build String
primitiveApplicationBoxed inline scope p args =
  do
    values <- L.mapM (if P.primitiveStrict p then evaluate scope else thunk scope) args
    if L.not inline
      then primitiveCall p values
      else case values of
        [a, b] ->
          case p of
            PAddInt -> N.numericInteger p a b
            PSubInt -> N.numericInteger p a b
            PMulInt -> N.numericProduct p a b
            PQuotInt -> N.numericProduct p a b
            PRemInt -> N.numericProduct p a b
            PEqInt -> N.numericInteger p a b
            PLtInt -> N.numericInteger p a b
            PUnsignedLtInt -> N.numericUnsignedLt a b
            PAndInt -> N.numericBitwise p a b
            POrInt -> N.numericBitwise p a b
            PXorInt -> N.numericBitwise p a b
            PShiftLInt -> N.numericShift p a b
            PShiftRInt -> N.numericShift p a b
            PUnsignedShiftRInt -> N.numericShift p a b
            PAddDouble -> doubleOperation p a b
            PSubDouble -> doubleOperation p a b
            PMulDouble -> doubleOperation p a b
            PDivDouble -> doubleOperation p a b
            PAtan2Double -> do
              x <- loadWhnfAt "double" a 8
              y <- loadWhnfAt "double" b 8
              n <- result ("call double @mlf_atan2(double " ++ (x ++ (", double " ++ (y ++ ")"))))
              call "@mlf_double" (args1 ("double " ++ n))
            PEqDouble -> doubleOperation p a b
            PLtDouble -> doubleOperation p a b
            PEqString -> callPrivateHelper "@mlf.eq.string" (args2 (pointer a) (pointer b))
            PCompareString -> do
              value <- callPrivateHelper "@mlf.compare.string" (args2 (pointer a) (pointer b))
              recordRange value ((-1), 1)
              cgPure value
            PStringCodeAt -> do
              value <- stringCodeAtValue a b
              -- The checked Unicode helper can fail; every successful
              -- return is a scalar value representable as a compact Int.
              recordRange value (0, 1114111)
              cgPure value
            _ -> primitiveCall p values
        [a] ->
          case p of
            PConcatStringList -> call "@mlf_concat_string_list" (args1 (pointer a))
            PPackStringFields -> call "@mlf_pack_string_fields" (args1 (pointer a))
            PStringLength -> stringLengthValue a
            PStringUtf8Length -> stringUtf8LengthValue a
            PCharCode -> charCodeFast p a
            PCharFromCode -> charCodeFast p a
            PCountLeadingZerosInt -> N.numericBitCount p a
            PCountTrailingZerosInt -> N.numericBitCount p a
            PPopCountInt -> N.numericBitCount p a
            PSqrtDouble ->
              do
                x <- loadWhnfAt "double" a 8
                n <- result ("call double @llvm.sqrt.f64(double " ++ (x ++ ")"))
                call "@mlf_double" (args1 ("double " ++ n))
            PSinDouble ->
              do
                x <- loadWhnfAt "double" a 8
                n <- result ("call double @mlf_sin(double " ++ (x ++ ")"))
                call "@mlf_double" (args1 ("double " ++ n))
            PCosDouble ->
              do
                x <- loadWhnfAt "double" a 8
                n <- result ("call double @mlf_cos(double " ++ (x ++ ")"))
                call "@mlf_double" (args1 ("double " ++ n))
            PExpDouble ->
              do
                x <- loadWhnfAt "double" a 8
                n <- result ("call double @mlf_exp(double " ++ (x ++ ")"))
                call "@mlf_double" (args1 ("double " ++ n))
            _ -> primitiveCall p values
        _ -> primitiveCall p values

-- Demand-site ASCII fast path for Char codepoint conversion. Non-ASCII,
-- boxed integers, and out-of-range codepoints retain the checked runtime path.
charCodeFast :: Primitive -> String -> Build String
charCodeFast p a = do
  bits <- result ("ptrtoint ptr " ++ a ++ " to i64")
  low <- result ("and i64 " ++ bits ++ ", 1")
  small <- result ("icmp ne i64 " ++ low ++ ", 0")
  code <- result ("ashr i64 " ++ bits ++ ", 1")
  ascii <- result ("icmp ule i64 " ++ code ++ ", 127")
  fast <- result ("and i1 " ++ small ++ ", " ++ ascii)
  value <- choose "ptr" fast (cgPure a) (primitiveCall p [a])
  recordRange value (0, 1114111)
  cgPure value

-- Demand-site fast path for validated ASCII scalar length. Unvalidated or
-- non-ASCII strings retain the checked runtime helper.
stringLengthValue :: String -> Build String
stringLengthValue text = do
  indices <- loadWhnfAt "ptr" text 24
  ascii <- result ("icmp eq ptr " ++ indices ++ ", @mlf_ascii_string_indices")
  value <-
    choose
      "ptr"
      ascii
      ( do
          len <- loadWhnfAt "i64" text 8
          smallLen <- result ("icmp ule i64 " ++ len ++ ", 4611686018427387903")
          choose "ptr" smallLen (N.tagInteger len) (call "@mlf_string_length" (args1 (pointer text)))
      )
      (call "@mlf_string_length" (args1 (pointer text)))
  recordRange value (0, 4611686018427387903)
  cgPure value

-- Demand-site fast path for UTF-8 byte length once indices have been validated.
-- Unvalidated strings (indices == null) still call the runtime helper to preserve
-- UTF-8 validation.
stringUtf8LengthValue :: String -> Build String
stringUtf8LengthValue text = do
  indices <- loadWhnfAt "ptr" text 24
  validated <- result ("icmp ne ptr " ++ indices ++ ", null")
  value <-
    choose
      "ptr"
      validated
      ( do
          len <- loadWhnfAt "i64" text 8
          smallLen <- result ("icmp ule i64 " ++ len ++ ", 4611686018427387903")
          choose "ptr" smallLen (N.tagInteger len) (call "@mlf_string_utf8_length" (args1 (pointer text)))
      )
      (call "@mlf_string_utf8_length" (args1 (pointer text)))
  recordRange value (0, 4611686018427387903)
  cgPure value

-- Operands have already been evaluated in primitiveApplication's original
-- order. This is a value-position optimization, not permission to demand a
-- lazy let or an unexecuted IO action. The checked helper retains every
-- Unicode, large-integer, uninitialized-cache and bounds-error path.
stringCodeAtValue :: String -> String -> Build String
stringCodeAtValue text index = do
  indices <- loadWhnfAt "ptr" text 24
  ascii <- result ("icmp eq ptr " ++ indices ++ ", @mlf_ascii_string_indices")
  bits <- result ("ptrtoint ptr " ++ index ++ " to i64")
  low <- result ("and i64 " ++ bits ++ ", 1")
  small <- result ("icmp ne i64 " ++ low ++ ", 0")
  fast <- result ("and i1 " ++ ascii ++ ", " ++ small)
  choose
    "ptr"
    fast
    ( do
        offset <- result ("ashr i64 " ++ bits ++ ", 1")
        length <- loadWhnfAt "i64" text 8
        nonnegative <- result ("icmp sge i64 " ++ offset ++ ", 0")
        below <- result ("icmp ult i64 " ++ offset ++ ", " ++ length)
        inside <- result ("and i1 " ++ nonnegative ++ ", " ++ below)
        choose
          "ptr"
          inside
          ( do
              bytes <- loadWhnfAt "ptr" text 16
              address <- result ("getelementptr i8, ptr " ++ bytes ++ ", i64 " ++ offset)
              byte <- result ("load i8, ptr " ++ address ++ ", align 1")
              code <- result ("zext i8 " ++ byte ++ " to i64")
              shifted <- result ("shl i64 " ++ code ++ ", 1")
              tagged <- result ("or i64 " ++ shifted ++ ", 1")
              result ("inttoptr i64 " ++ tagged ++ " to ptr")
          )
          (call "@mlf_string_code_at" (args2 (pointer text) (pointer index)))
    )
    (call "@mlf_string_code_at" (args2 (pointer text) (pointer index)))

primitiveCall :: Primitive -> [String] -> Build String
primitiveCall p values =
  if L.null values
    then primitiveValue p
    else
      call
        ("@mlf_prim" ++ showInt (L.length values))
        (number (P.primitiveCode p) : L.map pointer values)

genericApplication :: Map XName CGBinding -> IR.CoreExpr -> Build String
genericApplication scope expression = do
  enabled <- gets closureChainsEnabled
  if enabled
    then multiGenericApplication scope expression
    else ordinaryGenericApplication scope expression

ordinaryGenericApplication :: Map XName CGBinding -> IR.CoreExpr -> Build String
ordinaryGenericApplication scope expression = do
  -- Materialize all inert handles in source order before demanding the
  -- function. Each intermediate application is used only by the next one.
  let demand f suffix = do
        arguments <- L.mapM (thunk scope) suffix
        L.foldM applyDemanded f arguments
  planned <- cellOperands scope demand expression
  case planned of { Just result -> cgPure result; Nothing -> genericOperands scope expression }

multiGenericApplication :: Map XName CGBinding -> IR.CoreExpr -> Build String
multiGenericApplication = multiGenericApplicationWith applyChunks

multiGenericApplicationWith applyValues scope expression =
  case O.applications expression of
    (head, args) ->
      if L.null args
        then ordinaryGenericApplication scope expression
        else do
          state <- get
          let fs = functions state
              splitArity arity =
                if arity > 0 && L.length args > arity
                  then (IR.mkApp head (L.take arity args), L.drop arity args)
                  else (head, args)
              plan = case head of
                IR.CVar n -> case lookupDirectWorker state n of
                  Just dw -> splitArity (directWorkerArity dw)
                  Nothing -> case M.lookup O.compareName n fs of
                    Just f -> splitArity (L.length (A.parameters f))
                    Nothing -> (head, args)
                IR.CPrim p -> splitArity (P.primitiveArity p)
                _ -> (head, args)
          case plan of
            (prefix, extra) -> do
              fn <- case prefix of
                IR.CVar _ -> thunk scope prefix
                _ -> evaluate scope prefix
              vals <- L.mapM (thunk scope) extra
              applyValues fn vals

tailPointer :: Int -> String -> [String] -> Build String
tailPointer arity target operands =
  if L.length operands == arity
    then mustTailPointer target operands
    else tailCallTyped "ptr" target operands

tailApplication :: Int -> String -> [String] -> Build String
tailApplication arity fn vals =
  let operands = L.map pointer (fn : vals)
      transfer target = do
        modify (\state -> withWorkers (S.insert compareString target (workers state)) state)
        tailPointer arity target operands
   in case vals of
        [_] -> transfer "@mlf.apply.1"
        [_, _] -> transfer "@mlf.apply.2"
        _ -> applyChunks fn vals

-- These entries are only for the last application returned by a closure.
-- Force the function before inspecting it. The final code/enter result,
-- like a returned argument, can itself be deferred. Non-tail calls still
-- use the runtime's WHNF-returning mlf_applyN. Only tag 5 can use the
-- compact object itself as its environment. Tag 41 always stores an
-- environment plus a descriptor, with a unary code entry for currying.
tailApplicationDefinitions :: (String -> Bool) -> [String]
tailApplicationDefinitions needs =
  let pair = needs "@mlf.apply.2"
      helper binary =
        let symbol = if binary then "@mlf.apply.2" else "@mlf.apply.1"
            args = if binary then ", ptr %a0, ptr %a1" else ", ptr %a0"
            fallback = if binary then "@mlf_apply2" else "@mlf_apply1"
         in L.concat
              [ [ "define private ptr " ++ symbol ++ "(ptr %fn" ++ args ++ ") noinline {",
                  "entry:",
                  "  %ready = call ptr @mlf.force(ptr %fn)",
                  "  %bits = ptrtoint ptr %ready to i64",
                  "  %kind = and i64 %bits, 15",
                  "  %heap = icmp eq i64 %kind, 8",
                  "  br i1 %heap, label %tagged, label %other",
                  "tagged:",
                  "  %header = getelementptr inbounds i8, ptr %ready, i64 -8",
                  "  %tag = load i8, ptr %header, align 1",
                  "  switch i8 %tag, label %other [ i8 5, label %closure i8 41, label %multi ]",
                  "closure:",
                  "  %aux.slot = getelementptr inbounds i8, ptr %ready, i64 -6",
                  "  %aux = load i16, ptr %aux.slot, align 2",
                  "  %compact = icmp ne i16 %aux, 0",
                  "  %slot = getelementptr inbounds i8, ptr %ready, i64 8",
                  "  %stored = load ptr, ptr %slot, align 8",
                  "  %ordinary = select i1 %compact, ptr %ready, ptr %stored",
                  "  br label %single",
                  "multi:",
                  "  %env.slot = getelementptr inbounds i8, ptr %ready, i64 8",
                  "  %shared = load ptr, ptr %env.slot, align 8"
                ],
                if binary
                  then
                    [ "  %desc.slot = getelementptr inbounds i8, ptr %ready, i64 16",
                      "  %desc = load ptr, ptr %desc.slot, align 8",
                      "  %arity = load i64, ptr %desc, align 8",
                      "  %exact = icmp eq i64 %arity, 2",
                      "  br i1 %exact, label %saturated, label %single",
                      "saturated:",
                      "  %enter.slot = getelementptr inbounds i8, ptr %desc, i64 8",
                      "  %enter = load ptr, ptr %enter.slot, align 8",
                      "  %both = musttail call ptr %enter(ptr %shared, ptr %a0, ptr %a1)",
                      "  ret ptr %both"
                    ]
                  else ["  br label %single"],
                [ "single:",
                  "  %env = phi ptr [ %ordinary, %closure ], [ %shared, %multi ]",
                  "  %code = load ptr, ptr %ready, align 8"
                ],
                if binary
                  then
                    [ "  %next = call ptr %code(ptr %env, ptr %a0)",
                      "  %result = tail call ptr @mlf.apply.1(ptr %next, ptr %a1)"
                    ]
                  else ["  %result = musttail call ptr %code(ptr %env, ptr %a0)"],
                [ "  ret ptr %result",
                  "other:",
                  "  %slow = musttail call ptr " ++ fallback ++ "(ptr %ready" ++ args ++ ")",
                  "  ret ptr %slow",
                  "}"
                ]
              ]
   in L.append
        (if pair || needs "@mlf.apply.1" then helper False else [])
        (if pair then helper True else [])

applyChunks :: String -> [String] -> Build String
applyChunks fn vals = case vals of
  [] -> cgPure fn
  [a0] -> call "@mlf_apply1" (args2 (pointer fn) (pointer a0))
  [a0, a1] -> call "@mlf_apply2" (args3 (pointer fn) (pointer a0) (pointer a1))
  [a0, a1, a2] -> call "@mlf_apply3" (args4 (pointer fn) (pointer a0) (pointer a1) (pointer a2))
  [a0, a1, a2, a3] ->
    call
      "@mlf_apply4"
      [pointer fn, pointer a0, pointer a1, pointer a2, pointer a3]
  _ -> do
    next <- applyChunks fn (L.take 4 vals)
    applyChunks next (L.drop 4 vals)

genericOperands scope expression =
  case splitLastApp expression of
    Just (f, a) ->
      do
        function <- thunk scope f
        argument <- thunk scope a
        applyDemanded function argument
    Nothing -> failure "LLVM expected application"

forcedApplicationSymbol :: String
forcedApplicationSymbol = "@mlf.force.application"

applyDemanded function argument =
  callPrivateHelper forcedApplicationSymbol (args2 (pointer function) (pointer argument))

-- A demanded application does not expose its update cell. Enter a ready
-- closure with its original lazy argument, then demand the returned value.
-- Primitive, constructor and invalid applications keep the runtime dispatch.
forcedApplicationDefinition :: [String]
forcedApplicationDefinition =
  [ "define private ptr @mlf.force.application(ptr %function, ptr %argument) noinline {",
    "entry:",
    "  %ready = call ptr @mlf.force(ptr %function)",
    "  %bits = ptrtoint ptr %ready to i64",
    "  %kind = and i64 %bits, 15",
    "  %heap = icmp eq i64 %kind, 8",
    "  br i1 %heap, label %tagged, label %ordinary",
    "tagged:",
    "  %tag.slot = getelementptr inbounds i8, ptr %ready, i64 -8",
    "  %tag = load i8, ptr %tag.slot, align 1",
    "  %closure = icmp eq i8 %tag, 5",
    "  %multi = icmp eq i8 %tag, 41",
    "  %callable = or i1 %closure, %multi",
    "  br i1 %callable, label %enter, label %ordinary",
    "enter:",
    "  %code = load ptr, ptr %ready, align 8",
    "  %aux.slot = getelementptr inbounds i8, ptr %ready, i64 -6",
    "  %aux = load i16, ptr %aux.slot, align 2",
    "  %compact = icmp ne i16 %aux, 0",
    "  %env.slot = getelementptr inbounds i8, ptr %ready, i64 8",
    "  %std_env = load ptr, ptr %env.slot, align 8",
    "  %env = select i1 %compact, ptr %ready, ptr %std_env",
    "  %returned = call ptr %code(ptr %env, ptr %argument)",
    "  %result = tail call ptr @mlf.force(ptr %returned)",
    "  ret ptr %result",
    "ordinary:",
    "  %cell = call ptr @mlf.application.inline(ptr %ready, ptr %argument)",
    "  %answer = tail call ptr @mlf_force(ptr %cell)",
    "  ret ptr %answer",
    "}"
  ]

-- Mirror the runtime's non-evaluating Bit-3 WHNF test for the v9 layout.
-- Any immediate (bits & 7 != 0) or WHNF heap object (base + 8, bits & 15 == 8)
-- satisfies (bits & 15) != 0 without a memory read or null check.
-- NULL and deferred cells (HOLE/BUSY/INDIRECT/THUNK/APPLICATION) have bits & 15 == 0
-- and share the cold deferred path.
-- Leave @mlf.force without alwaysinline/noinline so LLVM -O2 inlines the
-- 4-instruction Bit-3 fast path into hot non-optnone callers while leaving
-- optnone functions untouched (preventing AlwaysInliner CFG/RSS blowup).
-- Mark @mlf.force.deferred cold noinline with 2000:1 branch weights so slow
-- paths stay out of line and register spills sink to cold blocks.
forceDefinition :: [String]
forceDefinition =
  L.concat
    [ ["define private ptr @mlf.force(ptr %value) {"],
      forceReadyBlocks,
      [ "define private ptr @mlf.force.deferred(ptr %value) cold noinline {",
        "entry:",
        "  %null = icmp eq ptr %value, null",
        "  br i1 %null, label %slow, label %tagged",
        "tagged:",
        "  %tag = load i8, ptr %value, align 1"
      ],
      forceForwardingBlocks,
      forceEnterOrFallback,
      ["define private ptr @mlf.force.worker(ptr %value) alwaysinline {"],
      forceReadyBlocks,
      [ "define private ptr @mlf.force.enter(ptr %value) noinline {",
        "entry:",
        "  %code.slot = getelementptr inbounds i8, ptr %value, i64 8",
        "  %code = load ptr, ptr %code.slot, align 8",
        "  %aux.slot = getelementptr inbounds i8, ptr %value, i64 2",
        "  %aux = load i16, ptr %aux.slot, align 2",
        "  %compact = icmp ne i16 %aux, 0",
        "  br i1 %compact, label %enter_compact, label %enter_std",
        "enter_compact:",
        "  store i8 1, ptr %value, align 1",
        "  store ptr null, ptr %code.slot, align 8",
        "  %ret_c = call ptr %code(ptr %code.slot, ptr null)",
        "  br label %finish",
        "enter_std:",
        "  %env.slot = getelementptr inbounds i8, ptr %value, i64 16",
        "  %env = load ptr, ptr %env.slot, align 8",
        "  store i8 1, ptr %value, align 1",
        "  store ptr null, ptr %code.slot, align 8",
        "  store ptr null, ptr %env.slot, align 8",
        "  %ret_s = call ptr %code(ptr %env, ptr null)",
        "  br label %finish",
        "finish:",
        "  %returned = phi ptr [ %ret_c, %enter_compact ], [ %ret_s, %enter_std ]",
        "  %canonical = call ptr @mlf.force(ptr %returned)",
        "  store i64 2, ptr %value, align 8",
        "  store ptr %canonical, ptr %code.slot, align 8",
        "  call void @mlf.wb.slot(ptr %value, ptr %code.slot, ptr %canonical)",
        "  ret ptr %canonical",
        "}"
      ]
    ]

writeBarrierDefinition :: [String]
writeBarrierDefinition =
  [ "define private void @mlf.wb.slot(ptr %owner, ptr %slot, ptr %val) {",
    "entry:",
    "  %v = ptrtoint ptr %val to i64",
    "  %low = and i64 %v, 7",
    "  %imm = icmp ne i64 %low, 0",
    "  br i1 %imm, label %done, label %check_val",
    "check_val:",
    "  %base = load i64, ptr @mlf_nursery_base, align 8",
    "  %span = load i64, ptr @mlf_nursery_span, align 8",
    "  %voff = sub i64 %v, %base",
    "  %vnurs = icmp ult i64 %voff, %span",
    "  br i1 %vnurs, label %check_owner, label %done",
    "check_owner:",
    "  %o = ptrtoint ptr %owner to i64",
    "  %ooff = sub i64 %o, %base",
    "  %onurs = icmp ult i64 %ooff, %span",
    "  br i1 %onurs, label %done, label %slow",
    "slow:",
    "  tail call void @mlf_wb_slot_slow(ptr %owner, ptr %slot, ptr %val)",
    "  ret void",
    "done:",
    "  ret void",
    "}"
  ]

forceReadyBlocks :: [String]
forceReadyBlocks =
  [ "entry:",
    "  %bits = ptrtoint ptr %value to i64",
    "  %kind = and i64 %bits, 15",
    "  %ready = icmp ne i64 %kind, 0",
    "  br i1 %ready, label %done, label %deferred, !prof !5",
    "done:",
    "  ret ptr %value",
    "deferred:",
    "  %deferred.result = tail call ptr @mlf.force.deferred(ptr %value)",
    "  ret ptr %deferred.result",
    "}"
  ]

forceForwardingBlocks :: [String]
forceForwardingBlocks =
  [ "  %isthunk = icmp eq i8 %tag, 3",
    "  br i1 %isthunk, label %enter, label %indirect",
    "indirect:",
    "  %forwarded = icmp eq i8 %tag, 2",
    "  br i1 %forwarded, label %next, label %slow",
    "next:",
    "  %slot = getelementptr inbounds i8, ptr %value, i64 8",
    "  %p = load ptr, ptr %slot, align 8",
    "  %pbits = ptrtoint ptr %p to i64",
    "  %pkind = and i64 %pbits, 15",
    "  %pready = icmp ne i64 %pkind, 0",
    "  br i1 %pready, label %forward, label %slow",
    "forward:",
    "  ret ptr %p"
  ]

forceEnterOrFallback :: [String]
forceEnterOrFallback =
  [ "enter:",
    "  %entered = tail call ptr @mlf.force.enter(ptr %value)",
    "  ret ptr %entered",
    "slow:",
    "  %result = tail call ptr @mlf_force(ptr %value)",
    "  ret ptr %result",
    "}"
  ]

aliasMetadata :: [String]
aliasMetadata =
  ["!0 = !{!\"MLF storage\"}", "!1 = !{!\"managed object\", !0}", "!2 = !{!\"array cells\", !0}", "!3 = !{!1, !1, i64 0}", "!4 = !{!2, !2, i64 0}", "!5 = !{!\"branch_weights\", i32 2000, i32 1}"]

runtimeDeclarations :: [String]
runtimeDeclarations =
  L.append
    [ "declare void @llvm.sideeffect()",
      "declare dso_local ptr @mlf_box_int64(i64)",
      "declare dso_local ptr @mlf_st_freeze_array(ptr)",
      "@mlf_ascii_string_indices = external dso_local global i64",
      "@mlf_static_empty_env = external dso_local global i64",
      "@mlf_nursery_base = external dso_local global i64",
      "@mlf_nursery_span = external dso_local global i64",
      "@mlf_nursery_fast = external dso_local global { ptr, ptr, ptr, ptr }",
      "declare dso_local void @mlf_wb_slot_slow(ptr, ptr, ptr)",
      "declare dso_local ptr @mlf_string_utf8_length(ptr)",
      "declare dso_local ptr @mlf_string_length(ptr)",
      "declare dso_local ptr @mlf_string_code_at(ptr, ptr)",
      "declare dso_local ptr @mlf_concat_string_list(ptr)",
      "declare dso_local ptr @mlf_pack_string_fields(ptr)",
      "declare dso_local ptr @mlf_closure_multi(ptr, ptr, ptr)",
      "declare dso_local ptr @mlf_apply1(ptr, ptr)",
      "declare dso_local ptr @mlf_apply2(ptr, ptr, ptr)",
      "declare dso_local ptr @mlf_apply3(ptr, ptr, ptr, ptr)",
      "declare dso_local ptr @mlf_apply4(ptr, ptr, ptr, ptr, ptr)"
    ]
    runtimeBaseDeclarations

runtimeBaseDeclarations :: [String]
runtimeBaseDeclarations =
  [ "declare dso_local ptr @mlf_io_exec0(i64)",
    "declare dso_local ptr @mlf_io_exec1(i64, ptr)",
    "declare dso_local ptr @mlf_io_exec2(i64, ptr, ptr)",
    "declare dso_local ptr @mlf_io_exec3(i64, ptr, ptr, ptr)",
    "declare dso_local ptr @mlf_execute_st_lazy(ptr)",
    "declare dso_local ptr @mlf_st_new_array(ptr, ptr)",
    "declare dso_local ptr @mlf_st_read_array(ptr, ptr)",
    "declare dso_local ptr @mlf_st_write_array(ptr, ptr, ptr)",
    "declare dso_local ptr @mlf_st_length_array(ptr)",
    "declare dso_local void @mlf_set_args(i32, ptr)",
    "declare dso_local ptr @mlf_env_new(i64)",
    "declare dso_local void @mlf_env_set(ptr, i64, ptr)",
    "declare dso_local ptr @mlf_env_get(ptr, i64)",
    "declare dso_local ptr @mlf_thunk(ptr, ptr)",
    "declare dso_local ptr @mlf_closure(ptr, ptr)",
    "declare dso_local ptr @mlf_application(ptr, ptr)",
    "declare dso_local ptr @mlf_hole()",
    "declare dso_local void @mlf_fill(ptr, ptr)",
    "declare dso_local ptr @mlf_integer(ptr)",
    "declare dso_local ptr @mlf_string(ptr, i64)",
    "declare dso_local ptr @mlf_double(double)",
    "declare double @llvm.sqrt.f64(double)",
    "declare dso_local double @mlf_int_to_double(ptr)",
    "declare dso_local double @mlf_sin(double)",
    "declare dso_local double @mlf_cos(double)",
    "declare dso_local double @mlf_atan2(double, double)",
    "declare dso_local double @mlf_exp(double)",
    "declare dso_local ptr @mlf_read_int_table(ptr, ptr)",
    "declare dso_local ptr @mlf_write_int_table(ptr, ptr, ptr)",
    "declare dso_local ptr @mlf_add_int_table(ptr, ptr, ptr)",
    "declare dso_local void @mlf_roots_enter(ptr, i64, ptr)",
    "declare dso_local void @mlf_roots_leave(ptr)",
    "declare dso_local void @mlf_gc_check(i64, ptr)",
    "declare dso_local ptr @mlf_get_byte_line()",
    "declare dso_local ptr @mlf_new_array(i64, ptr, ptr)",
    "declare dso_local ptr @mlf_bytes_from_string(ptr)",
    "declare dso_local ptr @mlf_put_bytes(ptr, ptr, ptr)",
    "declare dso_local ptr @mlf_new_int_table()",
    "declare void @llvm.memmove.p0.p0.i64(ptr, ptr, i64, i1)",
    "declare dso_local i8 @mlf_byte(ptr)",
    "declare dso_local ptr @mlf_peek(ptr)",
    "declare dso_local ptr @mlf_native_io(ptr, ptr)\ndeclare dso_local ptr @mlf_native_io_value(ptr, ptr)",
    "declare dso_local void @mlf_bounds_failure() noreturn",
    "declare dso_local ptr @mlf_primitive(i64)",
    "declare dso_local ptr @mlf_prim1(i64, ptr)",
    "declare dso_local ptr @mlf_prim2(i64, ptr, ptr)",
    "declare dso_local i64 @mlf_truth(ptr)",
    "declare dso_local ptr @mlf_prim3(i64, ptr, ptr, ptr)",
    "declare dso_local ptr @mlf_force(ptr)",
    "declare dso_local ptr @mlf_add_int(ptr, ptr)",
    "declare dso_local ptr @mlf_sub_int(ptr, ptr)",
    "declare dso_local ptr @mlf_eq_int(ptr, ptr)",
    "declare dso_local ptr @mlf_lt_int(ptr, ptr)",
    "declare dso_local ptr @mlf_constructor(i64, i64)",
    "declare dso_local ptr @mlf_constructor1(i64, ptr)",
    "declare dso_local ptr @mlf_constructor2(i64, ptr, ptr)",
    "declare dso_local ptr @mlf_constructor_fields(i64, ptr)",
    "declare dso_local ptr @mlf_constructor_new(i64, i64)",
    "declare dso_local ptr @mlf_field(ptr, i64)",
    "declare dso_local void @mlf_match_failure() noreturn",
    "declare { i64, i1 } @llvm.sadd.with.overflow.i64(i64, i64)",
    "declare { i64, i1 } @llvm.smul.with.overflow.i64(i64, i64)",
    "declare { i64, i1 } @llvm.ssub.with.overflow.i64(i64, i64)",
    "declare i64 @llvm.ctlz.i64(i64, i1)",
    "declare i64 @llvm.cttz.i64(i64, i1)",
    "declare i64 @llvm.ctpop.i64(i64)",
    "declare dso_local i32 @mlf_run(ptr, i64)",
    ""
  ]

-- Share allocation and constructor initialization instead of duplicating
-- them at each construction site. Managed field parameters remain live
-- across allocation until the initialized object contains those fields.
allocationDefinition :: [String]
allocationDefinition = constructorDefinitions (\_ -> True)

constructorDefinitions :: (String -> Bool) -> [String]
constructorDefinitions needs =
  let unaryRows = needs "@mlf.construct.rows.1"
      binaryRows = needs "@mlf.construct.rows.2"
      unaryStride = needs "@mlf.construct.strides.1"
      binaryStride = needs "@mlf.construct.strides.2"
      unary = needs "@mlf.construct.1" || unaryRows || unaryStride
      binary = needs "@mlf.construct.2" || unaryRows || binaryRows || unaryStride || binaryStride
      wide = needs "@mlf.construct.wide"
   in if unary || binary || wide
        then
          L.concat
            [ constructorAllocator,
              if unary then unaryConstructor else [],
              if binary then binaryConstructor else [],
              if wide then wideConstructor else [],
              if unaryRows then literalRowDefinition False False else [],
              if binaryRows then literalRowDefinition True False else [],
              if unaryStride then literalRowDefinition False True else [],
              if binaryStride then literalRowDefinition True True else []
            ]
        else []

-- Each iteration reconstructs one row and one enclosing cell with the same
-- audited allocators. A strided run supplies immediate words in registers.
literalRowDefinition :: Bool -> Bool -> [String]
literalRowDefinition binary strided =
  let width = if binary then "2" else "1"
      header =
        if strided
          then
            if binary
              then "strides.2(i64 %startx, i64 %starty, i64 %dx, i64 %dy"
              else "strides.1(i64 %startx, i64 %dx"
          else "rows." ++ width ++ "(ptr %data"
   in L.concat
        [ [ "define private ptr @mlf.construct." ++ header ++ ", i64 %count, i64 %rowtag, i64 %celltag, ptr %tail) noinline {",
            "entry:",
            "  br label %loop",
            "loop:"
          ],
          if strided
            then
              L.append
                ["  %x = phi i64 [ %startx, %entry ], [ %nextx, %loop ]"]
                (if binary then ["  %y = phi i64 [ %starty, %entry ], [ %nexty, %loop ]"] else [])
            else ["  %pos = phi ptr [ %data, %entry ], [ %next, %loop ]"],
          [ "  %n = phi i64 [ %count, %entry ], [ %left, %loop ]",
            "  %suffix = phi ptr [ %tail, %entry ], [ %cell, %loop ]"
          ],
          if strided then [] else ["  %x = load i64, ptr %pos, align 8"],
          ["  %a = inttoptr i64 %x to ptr"],
          if binary && L.not strided
            then
              [ "  %second = getelementptr i64, ptr %pos, i64 1",
                "  %y = load i64, ptr %second, align 8"
              ]
            else [],
          if binary
            then
              [ "  %b = inttoptr i64 %y to ptr",
                "  %row = call ptr @mlf.construct.2(i64 %rowtag, ptr %a, ptr %b)"
              ]
            else ["  %row = call ptr @mlf.construct.1(i64 %rowtag, ptr %a)"],
          ["  %cell = call ptr @mlf.construct.2(i64 %celltag, ptr %row, ptr %suffix)"],
          if strided
            then
              L.append
                ["  %nextx = add i64 %x, %dx"]
                (if binary then ["  %nexty = add i64 %y, %dy"] else [])
            else ["  %next = getelementptr i64, ptr %pos, i64 " ++ width],
          [ "  %left = sub i64 %n, 1",
            "  %done = icmp eq i64 %left, 0",
            "  br i1 %done, label %exit, label %loop",
            "exit:",
            "  ret ptr %cell",
            "}"
          ]
        ]

constructorAllocator :: [String]
constructorAllocator =
  [ "declare dso_local ptr @mlf_constructor_allocate(i64, i64)",
    "define private ptr @mlf.allocate.constructor(i64 %identity, i64 %count, i64 %size) {",
    "entry:",
    "  %small = icmp ule i64 %size, 512",
    "  br i1 %small, label %fast_check, label %slow",
    "fast_check:",
    "  %sz_pad = add i64 %size, 15",
    "  %aligned = and i64 %sz_pad, -16",
    "  %cur = load ptr, ptr @mlf_nursery_fast, align 8",
    "  %lim_p = getelementptr i8, ptr @mlf_nursery_fast, i64 8",
    "  %lim = load ptr, ptr %lim_p, align 8",
    "  %cur_i = ptrtoint ptr %cur to i64",
    "  %lim_i = ptrtoint ptr %lim to i64",
    "  %avail = sub i64 %lim_i, %cur_i",
    "  %fits = icmp uge i64 %avail, %aligned",
    "  br i1 %fits, label %ready, label %slow",
    "ready:",
    "  %next = getelementptr i8, ptr %cur, i64 %aligned",
    "  store ptr %next, ptr @mlf_nursery_fast, align 8",
    "  %blk_p = getelementptr i8, ptr @mlf_nursery_fast, i64 16",
    "  %blk = load ptr, ptr %blk_p, align 8",
    "  %blk_i = ptrtoint ptr %blk to i64",
    "  %off = sub i64 %cur_i, %blk_i",
    "  %gran = lshr i64 %off, 4",
    "  %widx = lshr i64 %gran, 6",
    "  %bidx = and i64 %gran, 63",
    "  %mask = shl i64 1, %bidx",
    "  %bits_pp = getelementptr i8, ptr @mlf_nursery_fast, i64 24",
    "  %bits_p = load ptr, ptr %bits_pp, align 8",
    "  %word_p = getelementptr i64, ptr %bits_p, i64 %widx",
    "  %old_w = load i64, ptr %word_p, align 8",
    "  %new_w = or i64 %old_w, %mask",
    "  store i64 %new_w, ptr %word_p, align 8",
    "  %tail_o = sub i64 %aligned, 8",
    "  %tail_p = getelementptr i8, ptr %cur, i64 %tail_o",
    "  store i64 0, ptr %tail_p, align 8",
    "  ret ptr %cur",
    "slow:",
    "  %allocated = call ptr @mlf_constructor_allocate(i64 %identity, i64 %count)",
    "  ret ptr %allocated",
    "}"
  ]

unaryConstructor :: [String]
unaryConstructor =
  [ "define private ptr @mlf.construct.1(i64 %identity, ptr %a) noinline {",
    "entry:",
    "  %value = call ptr @mlf.allocate.constructor(i64 %identity, i64 1, i64 16)",
    "  %id_hi = shl i64 %identity, 16",
    "  %hdr = or i64 %id_hi, 268",
    "  store i64 %hdr, ptr %value, align 8",
    "  %first = getelementptr inbounds i8, ptr %value, i64 8",
    "  store ptr %a, ptr %first, align 8",
    "  ret ptr %first",
    "}"
  ]

binaryConstructor :: [String]
binaryConstructor =
  [ "define private ptr @mlf.construct.2(i64 %identity, ptr %a, ptr %b) noinline {",
    "entry:",
    "  %value = call ptr @mlf.allocate.constructor(i64 %identity, i64 2, i64 24)",
    "  %id_hi = shl i64 %identity, 16",
    "  %hdr = or i64 %id_hi, 524",
    "  store i64 %hdr, ptr %value, align 8",
    "  %first = getelementptr inbounds i8, ptr %value, i64 8",
    "  store ptr %a, ptr %first, align 8",
    "  %second = getelementptr inbounds i8, ptr %value, i64 16",
    "  store ptr %b, ptr %second, align 8",
    "  ret ptr %first",
    "}"
  ]

wideConstructor :: [String]
wideConstructor =
  [ "define private ptr @mlf.construct.wide(i64 %identity, i64 %count) noinline {",
    "entry:",
    "  %fields = shl i64 %count, 3",
    "  %size = add i64 %fields, 8",
    "  %value = call ptr @mlf.allocate.constructor(i64 %identity, i64 %count, i64 %size)",
    "  %arity_sh = shl i64 %count, 8",
    "  %id_sh = shl i64 %identity, 16",
    "  %h1 = or i64 %id_sh, %arity_sh",
    "  %hdr = or i64 %h1, 12",
    "  store i64 %hdr, ptr %value, align 8",
    "  %tagged = getelementptr inbounds i8, ptr %value, i64 8",
    "  ret ptr %tagged",
    "}"
  ]

-- Only positive capture counts up to 28 reach this helper (size <= 240B <= 512B).
-- ABI v10: 8B packed header (tag=3, aux=count) + 8B code + count*8B inline slots at +16.
thunkAllocationDefinition :: [String]
thunkAllocationDefinition =
  [ "define private ptr @mlf.allocate.thunk(ptr %code, i64 %count) {",
    "entry:",
    "  %cap_bytes = shl i64 %count, 3",
    "  %size = add i64 %cap_bytes, 16",
    "  %sz_pad = add i64 %size, 15",
    "  %aligned = and i64 %sz_pad, -16",
    "  %cur = load ptr, ptr @mlf_nursery_fast, align 8",
    "  %lim_p = getelementptr i8, ptr @mlf_nursery_fast, i64 8",
    "  %lim = load ptr, ptr %lim_p, align 8",
    "  %cur_i = ptrtoint ptr %cur to i64",
    "  %lim_i = ptrtoint ptr %lim to i64",
    "  %avail = sub i64 %lim_i, %cur_i",
    "  %fits = icmp uge i64 %avail, %aligned",
    "  br i1 %fits, label %ready, label %slow",
    "ready:",
    "  %next = getelementptr i8, ptr %cur, i64 %aligned",
    "  store ptr %next, ptr @mlf_nursery_fast, align 8",
    "  %blk_p = getelementptr i8, ptr @mlf_nursery_fast, i64 16",
    "  %blk = load ptr, ptr %blk_p, align 8",
    "  %blk_i = ptrtoint ptr %blk to i64",
    "  %off = sub i64 %cur_i, %blk_i",
    "  %gran = lshr i64 %off, 4",
    "  %widx = lshr i64 %gran, 6",
    "  %bidx = and i64 %gran, 63",
    "  %mask = shl i64 1, %bidx",
    "  %bits_pp = getelementptr i8, ptr @mlf_nursery_fast, i64 24",
    "  %bits_p = load ptr, ptr %bits_pp, align 8",
    "  %word_p = getelementptr i64, ptr %bits_p, i64 %widx",
    "  %old_w = load i64, ptr %word_p, align 8",
    "  %new_w = or i64 %old_w, %mask",
    "  store i64 %new_w, ptr %word_p, align 8",
    "  %tail_o = sub i64 %aligned, 8",
    "  %tail_p = getelementptr i8, ptr %cur, i64 %tail_o",
    "  store i64 0, ptr %tail_p, align 8",
    "  %w_sh = shl i64 %count, 16",
    "  %hdr = or i64 %w_sh, 3",
    "  store i64 %hdr, ptr %cur, align 8",
    "  %function = getelementptr i8, ptr %cur, i64 8",
    "  store ptr %code, ptr %function, align 8",
    "  ret ptr %cur",
    "slow:",
    "  %allocated = call ptr @mlf_thunk_new(ptr %code, i64 %count)",
    "  ret ptr %allocated",
    "}"
  ]

-- Wider frames can use the existing bulk-copy path at eight captures.
compactThunkWidth :: Int
compactThunkWidth = 7

thunkCaptureHelper :: Int -> String
thunkCaptureHelper width = "@mlf.allocate.thunk.fill." ++ showInt width

thunkCaptureDefinitions :: (String -> Bool) -> [String]
thunkCaptureDefinitions needs =
  L.concatMap
    ( \width ->
        if needs (thunkCaptureHelper width) then thunkCaptureDefinition width else []
    )
    (L.range 1 compactThunkWidth)

-- ABI v10: inline capture slots start directly at %thunk + 16 (no env pointer load).
thunkCaptureDefinition :: Int -> [String]
thunkCaptureDefinition width =
  let indices = L.range 1 width
      name prefix i = prefix ++ showInt i
      formals = L.intercalate ", " ("ptr %code" : L.map (\i -> pointer (name "%capture" i)) indices)
      store i =
        let slot = name "%slot" i; value = name "%capture" i
         in [ "  " ++ slot ++ " = getelementptr inbounds i8, ptr %thunk, i64 " ++ showInt (8 + 8 * i),
              "  store ptr " ++ value ++ ", ptr " ++ slot ++ ", align 8, !tbaa !3"
            ]
   in L.concat
        [ [ "define private ptr " ++ thunkCaptureHelper width ++ "(" ++ formals ++ ") noinline {",
            "entry:",
            "  %thunk = call ptr @mlf.allocate.thunk(ptr %code, i64 " ++ showInt width ++ ")"
          ],
          L.concatMap store indices,
          ["  ret ptr %thunk", "}"]
        ]

-- Shared 32-byte nursery fast-path bump used by inline closure, multi-closure,
-- thunk, and application helpers. Returns null when the slow runtime path is needed.
bump32Definition :: Bool -> [String]
bump32Definition needed =
  if L.not needed
    then []
    else
      [ "define private ptr @mlf.bump.32() {",
        "entry:",
        "  %cur = load ptr, ptr @mlf_nursery_fast, align 8",
        "  %lim_p = getelementptr i8, ptr @mlf_nursery_fast, i64 8",
        "  %lim = load ptr, ptr %lim_p, align 8",
        "  %cur_i = ptrtoint ptr %cur to i64",
        "  %lim_i = ptrtoint ptr %lim to i64",
        "  %avail = sub i64 %lim_i, %cur_i",
        "  %fits = icmp uge i64 %avail, 32",
        "  br i1 %fits, label %ready, label %slow",
        "ready:",
        "  %next = getelementptr i8, ptr %cur, i64 32",
        "  store ptr %next, ptr @mlf_nursery_fast, align 8",
        "  %blk_p = getelementptr i8, ptr @mlf_nursery_fast, i64 16",
        "  %blk = load ptr, ptr %blk_p, align 8",
        "  %blk_i = ptrtoint ptr %blk to i64",
        "  %off = sub i64 %cur_i, %blk_i",
        "  %gran = lshr i64 %off, 4",
        "  %widx = lshr i64 %gran, 6",
        "  %bidx = and i64 %gran, 63",
        "  %mask = shl i64 1, %bidx",
        "  %bits_pp = getelementptr i8, ptr @mlf_nursery_fast, i64 24",
        "  %bits_p = load ptr, ptr %bits_pp, align 8",
        "  %word_p = getelementptr i64, ptr %bits_p, i64 %widx",
        "  %old_w = load i64, ptr %word_p, align 8",
        "  %new_w = or i64 %old_w, %mask",
        "  store i64 %new_w, ptr %word_p, align 8",
        "  ret ptr %cur",
        "slow:",
        "  ret ptr null",
        "}"
      ]

closureInlineDefinition :: Bool -> [String]
closureInlineDefinition needed =
  if L.not needed
    then []
    else
      [ "define private ptr @mlf.closure.inline(ptr %code, ptr %env) noinline {",
        "entry:",
        "  %cur = call ptr @mlf.bump.32()",
        "  %ok = icmp ne ptr %cur, null",
        "  br i1 %ok, label %ready, label %slow",
        "ready:",
        "  store i64 5, ptr %cur, align 8",
        "  %p1 = getelementptr i8, ptr %cur, i64 8",
        "  store ptr %code, ptr %p1, align 8",
        "  %p2 = getelementptr i8, ptr %cur, i64 16",
        "  store ptr %env, ptr %p2, align 8",
        "  %p3 = getelementptr i8, ptr %cur, i64 24",
        "  store i64 0, ptr %p3, align 8",
        "  %tagged = getelementptr inbounds i8, ptr %cur, i64 8",
        "  ret ptr %tagged",
        "slow:",
        "  %allocated = tail call ptr @mlf_closure(ptr %code, ptr %env)",
        "  ret ptr %allocated",
        "}"
      ]

closureMultiInlineDefinition :: Bool -> [String]
closureMultiInlineDefinition needed =
  if L.not needed
    then []
    else
      [ "define private ptr @mlf.closure.multi.inline(ptr %code, ptr %env, ptr %desc) noinline {",
        "entry:",
        "  %cur = call ptr @mlf.bump.32()",
        "  %ok = icmp ne ptr %cur, null",
        "  br i1 %ok, label %ready, label %slow",
        "ready:",
        "  store i64 41, ptr %cur, align 8",
        "  %p1 = getelementptr i8, ptr %cur, i64 8",
        "  store ptr %code, ptr %p1, align 8",
        "  %p2 = getelementptr i8, ptr %cur, i64 16",
        "  store ptr %env, ptr %p2, align 8",
        "  %p3 = getelementptr i8, ptr %cur, i64 24",
        "  store ptr %desc, ptr %p3, align 8",
        "  %tagged = getelementptr inbounds i8, ptr %cur, i64 8",
        "  ret ptr %tagged",
        "slow:",
        "  %allocated = tail call ptr @mlf_closure_multi(ptr %code, ptr %env, ptr %desc)",
        "  ret ptr %allocated",
        "}"
      ]

thunkInlineDefinition :: Bool -> [String]
thunkInlineDefinition needed =
  if L.not needed
    then []
    else
      [ "define private ptr @mlf.thunk.inline(ptr %code, ptr %env) noinline {",
        "entry:",
        "  %cur = call ptr @mlf.bump.32()",
        "  %ok = icmp ne ptr %cur, null",
        "  br i1 %ok, label %ready, label %slow",
        "ready:",
        "  store i64 3, ptr %cur, align 8",
        "  %p1 = getelementptr i8, ptr %cur, i64 8",
        "  store ptr %code, ptr %p1, align 8",
        "  %p2 = getelementptr i8, ptr %cur, i64 16",
        "  store ptr %env, ptr %p2, align 8",
        "  %p3 = getelementptr i8, ptr %cur, i64 24",
        "  store i64 0, ptr %p3, align 8",
        "  ret ptr %cur",
        "slow:",
        "  %allocated = tail call ptr @mlf_thunk(ptr %code, ptr %env)",
        "  ret ptr %allocated",
        "}"
      ]

applicationInlineDefinition :: Bool -> [String]
applicationInlineDefinition needed =
  if L.not needed
    then []
    else
      [ "define private ptr @mlf.application.inline(ptr %fn, ptr %arg) noinline {",
        "entry:",
        "  %cur = call ptr @mlf.bump.32()",
        "  %ok = icmp ne ptr %cur, null",
        "  br i1 %ok, label %ready, label %slow",
        "ready:",
        "  store i64 4, ptr %cur, align 8",
        "  %p1 = getelementptr i8, ptr %cur, i64 8",
        "  store ptr %fn, ptr %p1, align 8",
        "  %p2 = getelementptr i8, ptr %cur, i64 16",
        "  store ptr %arg, ptr %p2, align 8",
        "  %p3 = getelementptr i8, ptr %cur, i64 24",
        "  store i64 0, ptr %p3, align 8",
        "  ret ptr %cur",
        "slow:",
        "  %allocated = tail call ptr @mlf_application(ptr %fn, ptr %arg)",
        "  ret ptr %allocated",
        "}"
      ]

eqStringDefinition :: Bool -> [String]
eqStringDefinition needed =
  if L.not needed
    then []
    else
      [ "define private ptr @mlf.eq.string(ptr %a, ptr %b) noinline {",
        "entry:",
        "  %same.ptr = icmp eq ptr %a, %b",
        "  br i1 %same.ptr, label %ret.true, label %load.len",
        "load.len:",
        "  %len.a = load i64, ptr %a, align 8, !tbaa !3",
        "  %len.b = load i64, ptr %b, align 8, !tbaa !3",
        "  %eq.len = icmp eq i64 %len.a, %len.b",
        "  br i1 %eq.len, label %check.empty, label %ret.false",
        "check.empty:",
        "  %empty = icmp eq i64 %len.a, 0",
        "  br i1 %empty, label %ret.true, label %check.first",
        "check.first:",
        "  %pa.p = getelementptr inbounds i8, ptr %a, i64 8",
        "  %pa = load ptr, ptr %pa.p, align 8, !tbaa !3",
        "  %pb.p = getelementptr inbounds i8, ptr %b, i64 8",
        "  %pb = load ptr, ptr %pb.p, align 8, !tbaa !3",
        "  %b0.a = load i8, ptr %pa, align 1",
        "  %b0.b = load i8, ptr %pb, align 1",
        "  %eq.b0 = icmp eq i8 %b0.a, %b0.b",
        "  br i1 %eq.b0, label %check.one, label %ret.false",
        "check.one:",
        "  %one = icmp eq i64 %len.a, 1",
        "  br i1 %one, label %ret.true, label %do.memcmp",
        "do.memcmp:",
        "  %rem = sub i64 %len.a, 1",
        "  %pa1 = getelementptr inbounds i8, ptr %pa, i64 1",
        "  %pb1 = getelementptr inbounds i8, ptr %pb, i64 1",
        "  %ord = call i32 @memcmp(ptr %pa1, ptr %pb1, i64 %rem)",
        "  %eq.m = icmp eq i32 %ord, 0",
        "  %res = select i1 %eq.m, ptr inttoptr (i64 6 to ptr), ptr inttoptr (i64 2 to ptr)",
        "  ret ptr %res",
        "ret.true:",
        "  ret ptr inttoptr (i64 6 to ptr)",
        "ret.false:",
        "  ret ptr inttoptr (i64 2 to ptr)",
        "}"
      ]

compareStringDefinition :: Bool -> [String]
compareStringDefinition needed =
  if L.not needed
    then []
    else
      [ "define private ptr @mlf.compare.string(ptr %a, ptr %b) noinline {",
        "entry:",
        "  %same.ptr = icmp eq ptr %a, %b",
        "  br i1 %same.ptr, label %ret.eq, label %load.len",
        "load.len:",
        "  %len.a = load i64, ptr %a, align 8, !tbaa !3",
        "  %len.b = load i64, ptr %b, align 8, !tbaa !3",
        "  %a.shorter = icmp ult i64 %len.a, %len.b",
        "  %common = select i1 %a.shorter, i64 %len.a, i64 %len.b",
        "  %no.bytes = icmp eq i64 %common, 0",
        "  br i1 %no.bytes, label %by.len, label %check.first",
        "check.first:",
        "  %pa.p = getelementptr inbounds i8, ptr %a, i64 8",
        "  %pa = load ptr, ptr %pa.p, align 8, !tbaa !3",
        "  %pb.p = getelementptr inbounds i8, ptr %b, i64 8",
        "  %pb = load ptr, ptr %pb.p, align 8, !tbaa !3",
        "  %b0.a = load i8, ptr %pa, align 1",
        "  %b0.b = load i8, ptr %pb, align 1",
        "  %same.b0 = icmp eq i8 %b0.a, %b0.b",
        "  br i1 %same.b0, label %check.rest, label %diff.first",
        "diff.first:",
        "  %gt0 = icmp ugt i8 %b0.a, %b0.b",
        "  %r0 = select i1 %gt0, ptr inttoptr (i64 3 to ptr), ptr inttoptr (i64 -1 to ptr)",
        "  ret ptr %r0",
        "check.rest:",
        "  %one = icmp eq i64 %common, 1",
        "  br i1 %one, label %by.len, label %do.memcmp",
        "do.memcmp:",
        "  %rem = sub i64 %common, 1",
        "  %pa1 = getelementptr inbounds i8, ptr %pa, i64 1",
        "  %pb1 = getelementptr inbounds i8, ptr %pb, i64 1",
        "  %ord = call i32 @memcmp(ptr %pa1, ptr %pb1, i64 %rem)",
        "  %eq.m = icmp eq i32 %ord, 0",
        "  br i1 %eq.m, label %by.len, label %diff.memcmp",
        "diff.memcmp:",
        "  %gtm = icmp sgt i32 %ord, 0",
        "  %rm = select i1 %gtm, ptr inttoptr (i64 3 to ptr), ptr inttoptr (i64 -1 to ptr)",
        "  ret ptr %rm",
        "by.len:",
        "  %eq.len = icmp eq i64 %len.a, %len.b",
        "  br i1 %eq.len, label %ret.eq, label %diff.len",
        "diff.len:",
        "  %gtl = icmp ugt i64 %len.a, %len.b",
        "  %rl = select i1 %gtl, ptr inttoptr (i64 3 to ptr), ptr inttoptr (i64 -1 to ptr)",
        "  ret ptr %rl",
        "ret.eq:",
        "  ret ptr inttoptr (i64 1 to ptr)",
        "}"
      ]

-- Compact multi-capture closure allocator (w = 2..7), ABI v10: 8B packed header
-- (tag=5, aux=count) + 8B code + count*8B inline slots at +16.
-- Returns canonical Bit-3 WHNF tagged pointer (raw + 8), which is also %env.
closureAllocationDefinition :: Bool -> [String]
closureAllocationDefinition needed =
  if L.not needed
    then []
    else
      [ "define private ptr @mlf.allocate.closure(ptr %code, i64 %count) {",
        "entry:",
        "  %cap_bytes = shl i64 %count, 3",
        "  %size = add i64 %cap_bytes, 16",
        "  %sz_pad = add i64 %size, 15",
        "  %aligned = and i64 %sz_pad, -16",
        "  %cur = load ptr, ptr @mlf_nursery_fast, align 8",
        "  %lim_p = getelementptr i8, ptr @mlf_nursery_fast, i64 8",
        "  %lim = load ptr, ptr %lim_p, align 8",
        "  %cur_i = ptrtoint ptr %cur to i64",
        "  %lim_i = ptrtoint ptr %lim to i64",
        "  %avail = sub i64 %lim_i, %cur_i",
        "  %fits = icmp uge i64 %avail, %aligned",
        "  br i1 %fits, label %ready, label %slow",
        "ready:",
        "  %next = getelementptr i8, ptr %cur, i64 %aligned",
        "  store ptr %next, ptr @mlf_nursery_fast, align 8",
        "  %blk_p = getelementptr i8, ptr @mlf_nursery_fast, i64 16",
        "  %blk = load ptr, ptr %blk_p, align 8",
        "  %blk_i = ptrtoint ptr %blk to i64",
        "  %off = sub i64 %cur_i, %blk_i",
        "  %gran = lshr i64 %off, 4",
        "  %widx = lshr i64 %gran, 6",
        "  %bidx = and i64 %gran, 63",
        "  %mask = shl i64 1, %bidx",
        "  %bits_pp = getelementptr i8, ptr @mlf_nursery_fast, i64 24",
        "  %bits_p = load ptr, ptr %bits_pp, align 8",
        "  %word_p = getelementptr i64, ptr %bits_p, i64 %widx",
        "  %old_w = load i64, ptr %word_p, align 8",
        "  %new_w = or i64 %old_w, %mask",
        "  store i64 %new_w, ptr %word_p, align 8",
        "  %tail_o = sub i64 %aligned, 8",
        "  %tail_p = getelementptr i8, ptr %cur, i64 %tail_o",
        "  store i64 0, ptr %tail_p, align 8",
        "  %w_sh = shl i64 %count, 16",
        "  %hdr = or i64 %w_sh, 5",
        "  store i64 %hdr, ptr %cur, align 8",
        "  %function = getelementptr inbounds i8, ptr %cur, i64 8",
        "  store ptr %code, ptr %function, align 8",
        "  ret ptr %function",
        "slow:",
        "  %allocated = call ptr @mlf_closure_new(ptr %code, i64 %count)",
        "  ret ptr %allocated",
        "}"
      ]

compactClosureWidth :: Int
compactClosureWidth = 7

closureCaptureHelper :: Int -> String
closureCaptureHelper width = "@mlf.closure.capture." ++ showInt width

closureCaptureDefinitions :: (String -> Bool) -> [String]
closureCaptureDefinitions needs =
  L.concatMap
    ( \width ->
        if needs (closureCaptureHelper width) then closureCaptureDefinition width else []
    )
    (L.range 2 compactClosureWidth)

closureCaptureDefinition :: Int -> [String]
closureCaptureDefinition width =
  let indices = L.range 1 width
      name prefix i = prefix ++ showInt i
      formals = L.intercalate ", " ("ptr %code" : L.map (\i -> pointer (name "%capture" i)) indices)
      store i =
        let slot = name "%slot" i; value = name "%capture" i
         in [ "  " ++ slot ++ " = getelementptr inbounds i8, ptr %closure, i64 " ++ showInt (8 * i),
              "  store ptr " ++ value ++ ", ptr " ++ slot ++ ", align 8, !tbaa !3"
            ]
   in L.concat
        [ [ "define private ptr " ++ closureCaptureHelper width ++ "(" ++ formals ++ ") noinline {",
            "entry:",
            "  %closure = call ptr @mlf.allocate.closure(ptr %code, i64 " ++ showInt width ++ ")"
          ],
          L.concatMap store indices,
          ["  ret ptr %closure", "}"]
        ]
