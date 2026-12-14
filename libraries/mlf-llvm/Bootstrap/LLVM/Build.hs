-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.Build where {
  import MLF.Primitive;
  import qualified Bootstrap.IntMap as IM;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.LLVM.FunctionPolicy as Policy;
  import qualified Bootstrap.LLVM.Analysis as A;
  import qualified Bootstrap.LLVM.Core as Core;
  import qualified Bootstrap.RuntimeIR as IR;
  import qualified Bootstrap.LLVM.Optimize as O;
  import qualified Bootstrap.LLVM.ScalarHint as SH;
  import qualified Bootstrap.LLVM.WorkerWrapper as WW;
  -- A boxed worker parameter can carry an evaluated indirection between calls.
  -- M2 extends CGBinding with unboxed Double/Int64 registers and unpacked single-constructor products.
  data CGBinding
    = CGBinding String Bool
    | CGWorkerArgument String Bool
    | CGSlot String Bool
    | CGFrameCapture String Int Int
    | CGUnboxedDouble String
    | CGUnboxedInt String
    | CGUnboxedProd String (IntMap CGBinding);
  data Scalar = Boxed String | Floating String;
  data NativeMode = General | UnboxedDouble | NonnegativeInt | SmallIndex;
  data WorkerEscapes = WorkerEscapes IntSet IntSet IntSet;
  data DirectCprReturn
    = DirectCprProd2 String Int
    | DirectCprSum1 String Int Int String Int Int;
  eqDirectCprReturn :: DirectCprReturn -> DirectCprReturn -> Bool;
  eqDirectCprReturn a b = case (,) a b of {
    (,) (DirectCprProd2 c1 t1) (DirectCprProd2 c2 t2) -> eqString c1 c2 && t1 == t2;
    (,) (DirectCprSum1 c1 t1 a1 d1 u1 b1) (DirectCprSum1 c2 t2 a2 d2 u2 b2) ->
      eqString c1 c2 && t1 == t2 && a1 == a2 && eqString d1 d2 && u1 == u2 && b1 == b2;
    _ -> False
  };
  directCprLlvmType :: DirectCprReturn -> String;
  directCprLlvmType cpr = case cpr of {
    DirectCprProd2 _ _ -> "{ ptr, ptr }";
    DirectCprSum1 _ _ _ _ _ _ -> "{ i64, ptr }"
  };
  data DirectWorker
    = DirectWorker String Int ([] Int)
    | DirectCprWorker String Int ([] Int) String DirectCprReturn;
  directWorkerSymbol :: DirectWorker -> String;
  directWorkerSymbol dw = case dw of {
    DirectWorker symbol _ _ -> symbol;
    DirectCprWorker symbol _ _ _ _ -> symbol
  };
  directWorkerArity :: DirectWorker -> Int;
  directWorkerArity dw = case dw of {
    DirectWorker _ arity _ -> arity;
    DirectCprWorker _ arity _ _ _ -> arity
  };
  directWorkerStrictOrder :: DirectWorker -> [] Int;
  directWorkerStrictOrder dw = case dw of {
    DirectWorker _ _ order -> order;
    DirectCprWorker _ _ order _ _ -> order
  };
  directWorkerCpr :: DirectWorker -> Maybe ((,) String DirectCprReturn);
  directWorkerCpr dw = case dw of {
    DirectWorker _ _ _ -> Nothing;
    DirectCprWorker _ _ _ cprSym cpr -> Just ((,) cprSym cpr)
  };
  data StaticBindings = NoStaticBindings
    | StaticBindings IntSet (IntMap String) (IntMap ((,) String Int))
      (IntMap DirectWorker) (IntMap ([] ((,) Int Int))) (IntMap String);
  staticBindingsFrom :: IntMap String -> IntMap ((,) String Int) -> StaticBindings;
  staticBindingsFrom globals factories = staticBindingsWithDirect globals factories IM.empty IM.empty;
  staticBindingsWithDirect :: IntMap String -> IntMap ((,) String Int) ->
    IntMap DirectWorker -> IntMap ([] ((,) Int Int)) -> StaticBindings;
  staticBindingsWithDirect globals factories direct fallbacks =
    if IM.null globals && IM.null factories && IM.null direct && IM.null fallbacks then NoStaticBindings
    else StaticBindings
      (IS.union (IS.fromList (IM.keys globals))
        (IS.union (IS.fromList (IM.keys factories)) (IS.fromList (IM.keys direct))))
      globals
      factories
      direct
      fallbacks
      IM.empty;
  addStaticStrings :: IntMap String -> StaticBindings -> StaticBindings;
  addStaticStrings strings bindings =
    if IM.null strings then bindings
    else let { keys = IS.fromList (IM.keys strings) } in case bindings of {
      NoStaticBindings -> StaticBindings keys IM.empty IM.empty IM.empty IM.empty strings;
      StaticBindings excluded globals factories direct fallbacks existing ->
        StaticBindings (IS.union excluded keys) globals factories direct fallbacks (IM.union strings existing)
    };
  staticExcludedSet :: StaticBindings -> IntSet;
  staticExcludedSet bindings = case bindings of {
    NoStaticBindings -> IS.empty;
    StaticBindings excluded _ _ _ _ _ -> excluded
  };
  staticWhnfSet :: StaticBindings -> IntSet;
  staticWhnfSet bindings = case bindings of {
    NoStaticBindings -> IS.empty;
    StaticBindings _ _ _ _ _ strings -> if IM.null strings then IS.empty else IS.fromList (IM.keys strings)
  };
  directWorkerDemandsFrom :: StaticBindings -> IntMap ((,) Int ([] Int));
  directWorkerDemandsFrom bindings = case bindings of {
    NoStaticBindings -> IM.empty;
    StaticBindings _ _ _ direct _ _ ->
      if IM.null direct then IM.empty
      else IM.map (\dw -> (,) (directWorkerArity dw) (directWorkerStrictOrder dw)) direct
  };
  data FunctionScope = FunctionScope (Map XName A.WorkerFunction)
    (Map XName (Maybe (Set XName))) (Maybe WorkerEscapes)
    | PaddedWorkerScope (IntMap Int) FunctionScope
    | StaticScope StaticBindings FunctionScope
    | FamilyScope (Map String ((,) Int Int)) FunctionScope
    | DirectIOScope (IntMap ((,) Int Core.DirectIOMode)) FunctionScope;
  workerPadding :: Output -> Int -> Int;
  workerPadding (Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) key = scopePadding scope key;
  scopePadding :: FunctionScope -> Int -> Int;
  scopePadding scope key = case scope of {
    PaddedWorkerScope sizes _ -> IM.findWithDefault 0 key sizes;
    StaticScope _ inner -> scopePadding inner key;
    FamilyScope _ inner -> scopePadding inner key;
    DirectIOScope _ inner -> scopePadding inner key;
    _ -> 0
  };
  withWorkerPadding :: IntMap Int -> Output -> Output;
  withWorkerPadding sizes (Output a b c d e f scope h i j k l m n o p q r s t u v) =
    Output a b c d e f (addScopePadding sizes scope) h i j k l m n o p q r s t u v;
  addScopePadding :: IntMap Int -> FunctionScope -> FunctionScope;
  addScopePadding sizes scope = case scope of {
    StaticScope bindings inner -> StaticScope bindings (addScopePadding sizes inner);
    FamilyScope families inner -> FamilyScope families (addScopePadding sizes inner);
    DirectIOScope ioModes inner -> DirectIOScope ioModes (addScopePadding sizes inner);
    _ -> PaddedWorkerScope sizes scope
  };
  directIOModes :: Output -> IntMap ((,) Int Core.DirectIOMode);
  directIOModes (Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) = scopeDirectIO scope;
  scopeDirectIO :: FunctionScope -> IntMap ((,) Int Core.DirectIOMode);
  scopeDirectIO scope = case scope of {
    DirectIOScope ioModes _ -> ioModes;
    StaticScope _ inner -> scopeDirectIO inner;
    PaddedWorkerScope _ inner -> scopeDirectIO inner;
    FamilyScope _ inner -> scopeDirectIO inner;
    _ -> IM.empty
  };
  withDirectIOModes :: IntMap ((,) Int Core.DirectIOMode) -> Output -> Output;
  withDirectIOModes ioModes state =
    if IM.null ioModes then state
    else case state of {
      Output a b c d e f scope h i j k l m n o p q r s t u v ->
        Output a b c d e f (DirectIOScope ioModes scope) h i j k l m n o p q r s t u v
    };
  withStaticBindings :: StaticBindings -> Output -> Output;
  withStaticBindings bindings state = case bindings of {
    NoStaticBindings -> state;
    _ -> case state of {
      Output a b c d e f scope h i j k l m n o p q r s t u v ->
        Output a b c d e f (StaticScope bindings scope) h i j k l m n o p q r s t u v
    }
  };
  staticBindings :: Output -> StaticBindings;
  staticBindings (Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) = scopeStatic scope;
  scopeStatic :: FunctionScope -> StaticBindings;
  scopeStatic scope = case scope of {
    StaticScope bindings _ -> bindings;
    PaddedWorkerScope _ inner -> scopeStatic inner;
    FamilyScope _ inner -> scopeStatic inner;
    DirectIOScope _ inner -> scopeStatic inner;
    _ -> NoStaticBindings
  };
  constructorFamilies :: Output -> Map String ((,) Int Int);
  constructorFamilies (Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) = scopeFamilies scope;
  scopeFamilies :: FunctionScope -> Map String ((,) Int Int);
  scopeFamilies scope = case scope of {
    FamilyScope families _ -> families;
    StaticScope _ inner -> scopeFamilies inner;
    PaddedWorkerScope _ inner -> scopeFamilies inner;
    DirectIOScope _ inner -> scopeFamilies inner;
    _ -> M.empty
  };
  staticExcluded :: Output -> IntSet;
  staticExcluded state = staticExcludedSet (staticBindings state);
  staticWhnf :: Output -> IntSet;
  staticWhnf state = staticWhnfSet (staticBindings state);
  lookupStaticGlobal :: Output -> XName -> Maybe String;
  lookupStaticGlobal state name = case staticBindings state of {
    NoStaticBindings -> Nothing;
    StaticBindings _ globals _ _ _ _ -> if IM.null globals then Nothing else IM.lookup (O.nameId name) globals
  };
  lookupStaticString :: Output -> XName -> Maybe String;
  lookupStaticString state name = case staticBindings state of {
    NoStaticBindings -> Nothing;
    StaticBindings _ _ _ _ _ strings -> if IM.null strings then Nothing else IM.lookup (O.nameId name) strings
  };
  lookupCrateFactory :: Output -> XName -> Maybe ((,) String Int);
  lookupCrateFactory state name = case staticBindings state of {
    NoStaticBindings -> Nothing;
    StaticBindings _ _ factories _ _ _ -> if IM.null factories then Nothing else IM.lookup (O.nameId name) factories
  };
  lookupDirectWorker :: Output -> XName -> Maybe DirectWorker;
  lookupDirectWorker state name = case staticBindings state of {
    NoStaticBindings -> Nothing;
    StaticBindings _ _ _ direct _ _ -> if IM.null direct then Nothing else IM.lookup (O.nameId name) direct
  };
  lookupFactoryFallbacks :: Output -> XName -> [] ((,) Int Int);
  lookupFactoryFallbacks state name = case staticBindings state of {
    NoStaticBindings -> [];
    StaticBindings _ _ _ _ fallbacks _ ->
      if IM.null fallbacks then [] else IM.findWithDefault [] (O.nameId name) fallbacks
  };
  directWorkerDemands :: Output -> IntMap ((,) Int ([] Int));
  directWorkerDemands state = directWorkerDemandsFrom (staticBindings state);
  directWorkerDeclaration :: String -> Int -> String;
  directWorkerDeclaration symbol arity =
    "declare ptr " ++ symbol ++ "(" ++ L.intercalate ", " (L.replicate arity "ptr") ++ ")";
  directCprDeclaration :: String -> DirectCprReturn -> Int -> String;
  directCprDeclaration symbol cpr arity =
    "declare " ++ directCprLlvmType cpr ++ " " ++ symbol ++ "(" ++ L.intercalate ", " (L.replicate arity "ptr") ++ ")";
  isDirectWorkerDeclaration :: String -> Bool;
  isDirectWorkerDeclaration decl =
    startsWith "declare ptr @mlf_crate_" decl ||
    startsWith "declare { i64, ptr } @mlf_crate_" decl ||
    startsWith "declare { ptr, ptr } @mlf_crate_" decl;
  recordDirectWorkerCall :: String -> Int -> Build ();
  recordDirectWorkerCall symbol arity = let {
    decl = directWorkerDeclaration symbol arity
  } in modify (\state -> let { known = workers state } in
    if S.member compareString decl known then state
    else withWorkers (S.insert compareString decl known) state);
  recordDirectCprCall :: String -> DirectCprReturn -> Int -> Build ();
  recordDirectCprCall symbol cpr arity = let {
    decl = directCprDeclaration symbol cpr arity
  } in modify (\state -> let { known = workers state } in
    if S.member compareString decl known then state
    else withWorkers (S.insert compareString decl known) state);
  data CaseDispatch = SingleCase | HeapCases | ImmediateCases | BinaryCase Int Int;
  data ConstructorLayout = ConstructorLayout (Map String ((,) Int Int)) (Map Int ((,,) Int Int CaseDispatch));
  data CaptureSnapshots = CaptureSnapshots Int ([] ((,,) Int Int Int));
  data CaptureUses = CaptureUses Bool IntSet (Maybe Int) CaptureSnapshots;
  -- Multi-representation join point targets: each parameter carries (llvmType, regName)
  -- supporting ptr, i64, double, and 2-register CPR aggregates ({ i64, ptr }, { ptr, ptr }, { i64, i64 }).
  data JoinTarget = JoinTarget String ([] ((,) String String)) ([] Int);
  joinTargetLabel :: JoinTarget -> String;
  joinTargetLabel (JoinTarget lbl _ _) = lbl;
  joinTargetTypedParams :: JoinTarget -> [] ((,) String String);
  joinTargetTypedParams (JoinTarget _ ps _) = ps;
  joinTargetParamTypes :: JoinTarget -> [] String;
  joinTargetParamTypes (JoinTarget _ ps _) = L.map L.fst ps;
  joinTargetParams :: JoinTarget -> [] String;
  joinTargetParams (JoinTarget _ ps _) = L.map L.snd ps;
  joinTargetStrictOrder :: JoinTarget -> [] Int;
  joinTargetStrictOrder (JoinTarget _ _ order) = order;
  zeroValueForType :: String -> String;
  zeroValueForType ty =
    if eqString ty "ptr" then "null"
    else if eqString ty "i64" then "0"
    else if eqString ty "double" then "0.0"
    else "zeroinitializer";
  llvmTypeForCoreRep :: IR.RuntimeRep -> String;
  llvmTypeForCoreRep = Core.coreRepLlvmType;
  data JoinState = JoinState (IntMap JoinTarget) (IntMap ([] ((,) String ([] String))));
  emptyJoinState :: JoinState;
  emptyJoinState = JoinState IM.empty IM.empty;
  data FunctionInstructions = FunctionInstructions Int ([] String) Policy.Facts CaptureUses JoinState;
  emptyInstructions name = FunctionInstructions 0 [] (Policy.empty name) (CaptureUses False IS.empty Nothing (CaptureSnapshots 0 [])) emptyJoinState;
  instructionFacts state = case functionInstructions state of { FunctionInstructions _ _ facts _ _ -> facts };
  markInstruction update = modify (\state -> case functionInstructions state of {
    FunctionInstructions slot lines facts forwarded joins -> let { next = update facts } in
      seq next (withInstructions (FunctionInstructions slot lines next forwarded joins) state)
  });
  captureUses state = case functionInstructions state of { FunctionInstructions _ _ _ uses _ -> uses };
  joinStateOf :: Output -> JoinState;
  joinStateOf state = case functionInstructions state of { FunctionInstructions _ _ _ _ joins -> joins };
  updateJoinState :: (JoinState -> JoinState) -> Build ();
  updateJoinState update = modify (\state -> case functionInstructions state of {
    FunctionInstructions slot lines facts forwarded joins -> let { next = update joins } in
      seq next (withInstructions (FunctionInstructions slot lines facts forwarded next) state)
  });
  registerJoinTarget :: Int -> String -> [] String -> [] Int -> Build ();
  registerJoinTarget jid lbl paramRegs strictOrder =
    registerJoinTargetTyped jid lbl (L.map (\r -> (,) "ptr" r) paramRegs) strictOrder;
  registerJoinTargetTyped :: Int -> String -> [] ((,) String String) -> [] Int -> Build ();
  registerJoinTargetTyped jid lbl typedParams strictOrder =
    updateJoinState (\(JoinState targets incoming) ->
      JoinState (IM.insert jid (JoinTarget lbl typedParams strictOrder) targets) incoming);
  lookupJoinTarget :: Int -> Build (Maybe JoinTarget);
  lookupJoinTarget jid = gets (\state -> case joinStateOf state of {
    JoinState targets _ -> IM.lookup jid targets
  });
  joinTargetIds :: Output -> IntSet;
  joinTargetIds state = case joinStateOf state of {
    JoinState targets _ -> IM.keysSet targets
  };
  recordJoinIncoming :: Int -> String -> [] String -> Build ();
  recordJoinIncoming jid predBlock argVals =
    updateJoinState (\(JoinState targets incoming) ->
      JoinState targets (IM.insertWith L.append jid ((:) ((,) predBlock argVals) []) incoming));
  joinIncomingCount :: Int -> Build Int;
  joinIncomingCount jid = gets (\state -> case joinStateOf state of {
    JoinState _ incoming -> L.length (IM.findWithDefault [] jid incoming)
  });
  emitJoinPhiPlaceholder :: Int -> Build ();
  emitJoinPhiPlaceholder jid = emit (";;JOIN_PHI:" ++ showInt jid);
  patchJoinPhis :: JoinState -> [] String -> [] String;
  patchJoinPhis (JoinState targets incoming) lines =
    if IM.null targets then lines
    else let {
      prefix = ";;JOIN_PHI:";
      prefixLen = stringLength prefix;
      expandLine line =
        if startsWith prefix line
        then case parseIdentity (stringSlice line prefixLen (stringLength line - prefixLen)) of {
          Nothing -> (:) line [];
          Just jid ->
            case IM.lookup jid targets of {
              Nothing -> [];
              Just (JoinTarget _ typedParams _) ->
                let {
                  edges = L.reverse (IM.findWithDefault [] jid incoming);
                  emitParam ((,) idx ((,) ty reg)) =
                    if L.null edges
                    then let { z = zeroValueForType ty } in
                      "  " ++ reg ++ " = select i1 true, " ++ ty ++ " " ++ z ++ ", " ++ ty ++ " " ++ z
                    else "  " ++ reg ++ " = phi " ++ ty ++ " " ++
                      L.intercalate ", "
                        (L.map (\((,) pred vals) ->
                          "[ " ++ L.index vals idx ++ ", %" ++ pred ++ " ]") edges)
                } in L.map emitParam (L.zip (L.range 0 (L.length typedParams - 1)) typedParams)
            }
        }
        else (:) line []
    } in L.concatMap expandLine lines;
  forwardedFrame state = case captureUses state of { CaptureUses forwarded _ _ _ -> forwarded };
  updateFrame action = modify (\state -> case functionInstructions state of {
    FunctionInstructions n lines facts (CaptureUses forwarded slots clear snapshots) joins ->
      withInstructions (FunctionInstructions n lines facts (action forwarded slots clear snapshots) joins) state
  });
  useIncomingFrame :: Build String;
  useIncomingFrame = do {
    updateFrame (\_ slots clear snaps -> CaptureUses True slots clear snaps);
    cgPure "%env"
  };
  clearIncomingFrame width = updateFrame (\forwarded slots _ snaps -> CaptureUses forwarded slots (Just width) snaps);
  frameRegister slot = "%c." ++ showInt slot;
  readFrameSlot key = modify (\state -> case functionInstructions state of {
    FunctionInstructions n lines facts (CaptureUses forwarded slots clear snaps) joins ->
      if IS.member key slots then state else let { next = Policy.instruction (Policy.instruction facts) } in
      seq next (withInstructions (FunctionInstructions n lines next
        (CaptureUses forwarded (IS.insert key slots) clear snaps) joins) state)
  });
  captureSnapshotName :: Int -> String;
  captureSnapshotName index = "%capture.stack." ++ showInt index;
  captureHeapName index = "%capture.heap." ++ showInt index;
  captureCopySymbol :: String;
  captureCopySymbol = "@llvm.memcpy.p0.p0.i64";
  captureCopy :: String -> String -> Int -> String;
  captureCopy to from slots = "  call void " ++ captureCopySymbol ++ "(ptr align 8 " ++ to ++
    ", ptr align 8 " ++ from ++ ", i64 " ++ showInt (8 * slots) ++ ", i1 true)";
  -- Restrict a temporary root to a straight-line entry in an optnone closure.
  -- It is populated before private captures are cleared and scrubbed directly
  -- after the owning destination receives the pointer values.
  canSnapshot state = eqString (block state) "entry" && case instructionFacts state of {
    Policy.Facts name _ _ _ _ _ -> Policy.startsWith "@mlf.code." name
  };
  reserveSnapshot :: Int -> Int -> Build (Maybe String);
  reserveSnapshot first width = do {
    state <- get;
    case captureUses state of {
      CaptureUses _ _ _ (CaptureSnapshots used spans) ->
        if used + width > 512 && width < 128 then cgPure Nothing else do {
          updateFrame (\forwarded slots clear _ -> CaptureUses forwarded slots clear
            (CaptureSnapshots (used + width) ((:) ((,,) used first width) spans)));
          cgPure (Just (if used + width <= 512 then captureSnapshotName used else captureHeapName used))
        }
    }
  };
  framePrologue (CaptureUses _ slots clear (CaptureSnapshots _ spans)) = let {
    load key = let { offset = 8 * (key + 1); addr = "%p." ++ showInt key } in
      ["  " ++ addr ++ " = getelementptr i8, ptr %env, i64 " ++ showInt offset,
       "  " ++ frameRegister key ++ " = load ptr, ptr " ++ addr ++ ", align 8, !tbaa !3"];
    -- A private entry-block transfer can leave its source rooted until
    -- the destination receives it. Two transfers can do the same when
    -- their slots are disjoint. Clear uncovered slots on entry.
    directIntervals = case spans of {
      [(,,) _ start count] -> if count >= 8 then [(,) start count] else [];
      [(,,) _ a ac,(,,) _ b bc] ->
        if a + ac <= b then [(,) a ac,(,) b bc]
        else if b + bc <= a then [(,) b bc,(,) a ac] else [];
      _ -> []
    };
    singleTransfer = L.not (L.null directIntervals);
    clearRange label start width = if width == 0 then [] else let {
      ptr = "%private.clear." ++ label
    } in ["  " ++ ptr ++ " = getelementptr i8, ptr %env, i64 " ++ showInt (8 * (start + 1)),
          "  call void @llvm.memset.p0.i64(ptr align 8 " ++ ptr ++ ", i8 0, i64 " ++ showInt (8 * width) ++ ", i1 false)"];
    save ((,,) index first count) = let {
      onStack = index + count <= 512;
      snapshot = if onStack then captureSnapshotName index else captureHeapName index;
      addr = snapshot ++ ".source";
      storage = if onStack then ["  " ++ snapshot ++ " = alloca [" ++ showInt count ++ " x ptr], align 8"]
        else ["  " ++ snapshot ++ ".owner = call ptr @mlf_env_new(i64 " ++ showInt count ++ ")",
              "  " ++ snapshot ++ " = getelementptr i8, ptr " ++ snapshot ++ ".owner, i64 8"];
      owned = L.concat [["  " ++ addr ++ " = getelementptr i8, ptr %env, i64 " ++ showInt (8 * (first + 1))],
                        storage, [captureCopy snapshot addr count]]
    } in case clear of {
      Nothing -> ["  " ++ snapshot ++ " = getelementptr i8, ptr %env, i64 " ++ showInt (8 * (first + 1)),
        "  " ++ snapshot ++ ".clear = add i64 0, 0",
        "  " ++ snapshot ++ ".root = getelementptr i8, ptr %env, i64 0"];
      Just _ -> if singleTransfer then
        ["  " ++ snapshot ++ " = getelementptr i8, ptr %env, i64 " ++ showInt (8 * (first + 1)),
         "  " ++ snapshot ++ ".clear = add i64 0, " ++ showInt (8 * count),
         "  " ++ snapshot ++ ".root = getelementptr i8, ptr %env, i64 0"]
        else L.append owned ["  " ++ snapshot ++ ".clear = add i64 0, " ++ showInt (8 * count),
        "  " ++ snapshot ++ ".root = getelementptr i8, ptr " ++ (if onStack then snapshot else snapshot ++ ".owner") ++ ", i64 0"]
    };
    release = case clear of {
      Nothing -> [];
      Just width -> if singleTransfer then case directIntervals of {
        [(,) first count] -> L.append (clearRange "before" 0 first)
          (clearRange "after" (first + count) (width - first - count));
        [(,) a ac,(,) b bc] -> L.concat [clearRange "before" 0 a,
          clearRange "between" (a + ac) (b - a - ac), clearRange "after" (b + bc) (width - b - bc)];
        _ -> []
      } else ["  %private.clear = getelementptr i8, ptr %env, i64 8",
        "  call void @llvm.memset.p0.i64(ptr align 8 %private.clear, i8 0, i64 " ++ showInt (8 * width) ++ ", i1 false)"]
    };
    anchor = if L.not singleTransfer && L.any (\((,,) index _ count) -> index + count > 512) spans then
      ["  call void @mlf_gc_check(i64 1, ptr %env)"] else []
  } in L.concat [L.concatMap load (IS.toList slots), L.concatMap save spans, anchor, release];
  emittedCount state = Policy.instructionCount (instructionFacts state);
  data Output =
    Output Int FunctionInstructions String ([] String) ([] String) ConstructorLayout FunctionScope (Set
                                                                                                                String) (Map
                                                                                                                        XName
                                                                                                                        String) (Set
                                                                                                                                 XName) (Set
                                                                                                                                         ((,)
                                                                                                                                          XName
                                                                                                                                          ([]
                                                                                                                                           NativeMode))) (Set
                                                                                                                                                          XName) (Map
                                                                                                                                                                  XName
                                                                                                                                                                  String) Bool (Map
                                                                                                                                                                                String
                                                                                                                                                                                ((,)
                                                                                                                                                                                 Int
                                                                                                                                                                                 Int)) (Map
                                                                                                                                                                                        String
                                                                                                                                                                                        ((,)
                                                                                                                                                                                         String
                                                                                                                                                                                         String)) (Map
                                                                                                                                                                                                   String
                                                                                                                                                                                                   String) (Map
                                                                                                                                                                                                            String
                                                                                                                                                                                                            String) (Map
                                                                                                                                                                                                                     String
                                                                                                                                                                                                                     ([]
                                                                                                                                                                                                                      Bool)) (Set
                                                                                                                                                                                                                              XName) WW.WorkerWrapperPlan (Map ([] String) String);
  callbacks :: Output -> Map ([] String) String;
  callbacks (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f21;
  withCallbacks :: Map ([] String) String -> Output -> Output;
  withCallbacks value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 value;
  workerWrapperPlan :: Output -> WW.WorkerWrapperPlan;
  workerWrapperPlan (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f20;
  strictWrappers :: Output -> IntMap ((,) String ([] Bool));
  strictWrappers state = WW.wwpStrictWrappers (workerWrapperPlan state);
  scalarHints :: Output -> IntMap SH.ScalarHint;
  scalarHints state = WW.wwpHints (workerWrapperPlan state);
  serial :: Output -> Int;
  serial (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f0;
  withSerial :: Int -> Output -> Output;
  withSerial value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    seq value (Output value f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21);
  instructions :: Output -> [] String;
  instructions state = case functionInstructions state of { FunctionInstructions _ lines _ _ _ -> lines };
  functionInstructions :: Output -> FunctionInstructions;
  functionInstructions (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f1;
  withInstructions :: FunctionInstructions -> Output -> Output;
  withInstructions value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 value f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21;
  block :: Output -> String;
  block (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f2;
  withBlock :: String -> Output -> Output;
  withBlock value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 value f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21;
  definitions :: Output -> [] String;
  definitions (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f3;
  withDefinitions :: [] String -> Output -> Output;
  withDefinitions value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 value f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21;
  constants :: Output -> [] String;
  constants (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f4;
  withConstants :: [] String -> Output -> Output;
  withConstants value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 value f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21;
  constructors :: Output -> Map String ((,) Int Int);
  constructors state = case constructorLayout state of { ConstructorLayout tags _ -> tags };
  caseDispatches :: Output -> Map Int ((,,) Int Int CaseDispatch);
  caseDispatches state = case constructorLayout state of { ConstructorLayout _ plans -> plans };
  constructorLayout :: Output -> ConstructorLayout;
  constructorLayout (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f5;
  withConstructors :: Map String ((,) Int Int) -> Output -> Output;
  withConstructors value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 (ConstructorLayout value M.empty) f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21;
  functions :: Output -> Map XName A.WorkerFunction;
  functions (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = functionMap f6;
  functionMap :: FunctionScope -> Map XName A.WorkerFunction;
  functionMap (FunctionScope fs _ _) = fs;
  functionMap (PaddedWorkerScope _ scope) = functionMap scope;
  functionMap (StaticScope _ scope) = functionMap scope;
  functionMap (FamilyScope _ scope) = functionMap scope;
  functionMap (DirectIOScope _ scope) = functionMap scope;
  largeWorkerModule state = M.size (functions state) > 128;
  withFunctions :: Map XName A.WorkerFunction -> Output -> Output;
  withFunctions value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 (replaceFunctionMap value f6) f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21;
  replaceFunctionMap :: Map XName A.WorkerFunction -> FunctionScope -> FunctionScope;
  replaceFunctionMap value (FunctionScope _ names _) = FunctionScope value names Nothing;
  replaceFunctionMap value (PaddedWorkerScope sizes scope) = PaddedWorkerScope sizes (replaceFunctionMap value scope);
  replaceFunctionMap value (StaticScope bindings scope) = StaticScope bindings (replaceFunctionMap value scope);
  replaceFunctionMap value (FamilyScope families scope) = FamilyScope families (replaceFunctionMap value scope);
  replaceFunctionMap value (DirectIOScope ioModes scope) = DirectIOScope ioModes (replaceFunctionMap value scope);
  workerEscapeIndex :: Output -> Maybe WorkerEscapes;
  workerEscapeIndex (Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) = escapeIndex scope;
  escapeIndex :: FunctionScope -> Maybe WorkerEscapes;
  escapeIndex (FunctionScope _ _ index) = index;
  escapeIndex (PaddedWorkerScope _ scope) = escapeIndex scope;
  escapeIndex (StaticScope _ scope) = escapeIndex scope;
  escapeIndex (FamilyScope _ scope) = escapeIndex scope;
  escapeIndex (DirectIOScope _ scope) = escapeIndex scope;
  callbackNames :: Output -> XName -> IR.CoreExpr -> [] XName;
  callbackNames (Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) binder body =
    scopeNames (scopeStatic scope) scope binder body;
  scopeNames :: StaticBindings -> FunctionScope -> XName -> IR.CoreExpr -> [] XName;
  scopeNames bindings (FunctionScope fs names _) binder body = case bindings of {
    NoStaticBindings -> S.toList (A.lambdaNeeded fs names binder body);
    StaticBindings excluded _ _ _ _ _ -> S.toList (A.lambdaNeededExcluding excluded fs names binder body)
  };
  scopeNames bindings (PaddedWorkerScope _ scope) binder body = scopeNames bindings scope binder body;
  scopeNames bindings (StaticScope _ scope) binder body = scopeNames bindings scope binder body;
  scopeNames bindings (FamilyScope _ scope) binder body = scopeNames bindings scope binder body;
  scopeNames bindings (DirectIOScope _ scope) binder body = scopeNames bindings scope binder body;

  workers :: Output -> Set String;
  workers (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f7;
  withWorkers :: Set String -> Output -> Output;
  withWorkers value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 value f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21;
  wrappers :: Output -> Map XName String;
  wrappers (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f8;
  withWrappers :: Map XName String -> Output -> Output;
  withWrappers value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 value f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21;
  numericKernels :: Output -> Set XName;
  numericKernels (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    f9;
  withNumericKernels :: Set XName -> Output -> Output;
  withNumericKernels value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 value f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21;
  kernelWorkers :: Output -> Set ((,) XName ([] NativeMode));
  kernelWorkers (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    f10;
  withKernelWorkers :: Set ((,) XName ([] NativeMode)) -> Output -> Output;
  withKernelWorkers value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 value f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21;
  collectingKernels :: Output -> Set XName;
  collectingKernels (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    f11;
  withCollectingKernels :: Set XName -> Output -> Output;
  withCollectingKernels value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 value f12 f13 f14 f15 f16 f17 f18 f19 f20 f21;
  kernelEntries :: Output -> Map XName String;
  kernelEntries (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    f12;
  withKernelEntries :: Map XName String -> Output -> Output;
  withKernelEntries value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 value f13 f14 f15 f16 f17 f18 f19 f20 f21;
  inlinePrimitives :: Output -> Bool;
  inlinePrimitives (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    f13;
  withInlinePrimitives :: Bool -> Output -> Output;
  withInlinePrimitives value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 value f14 f15 f16 f17 f18 f19 f20 f21;
  scalarRanges :: Output -> Map String ((,) Int Int);
  scalarRanges (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f14;
  withScalarRanges :: Map String ((,) Int Int) -> Output -> Output;
  withScalarRanges value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 value f15 f16 f17 f18 f19 f20 f21;
  arrayViews :: Output -> Map String ((,) String String);
  arrayViews (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f15;
  withArrayViews :: Map String ((,) String String) -> Output -> Output;
  withArrayViews value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 value f16 f17 f18 f19 f20 f21;
  unboxedDoubles :: Output -> Map String String;
  unboxedDoubles (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    f16;
  withUnboxedDoubles :: Map String String -> Output -> Output;
  withUnboxedDoubles value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 value f17 f18 f19 f20 f21;
  forcedValues :: Output -> Map String String;
  forcedValues (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f17;
  withForcedValues :: Map String String -> Output -> Output;
  withForcedValues value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 value f18 f19 f20 f21;
  constructorFacts :: Output -> Map String ([] Bool);
  constructorFacts (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    f18;
  stateWorkers :: Output -> Set XName;
  stateWorkers (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) = f19;
  withStateWorkers :: Set XName -> Output -> Output;
  withStateWorkers value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 value f20 f21;
  data Build a = Build (Output -> Either String ((,) a Output));
  runBuild :: forall a. Build a -> Output -> Either String ((,) a Output);
  runBuild (Build run) state = run state;
  cgPure :: forall a. a -> Build a;
  cgPure value = Build (\state -> Right ((,) value state));
  cgBind :: forall a b. Build a -> (a -> Build b) -> Build b;
  cgBind action next =
    Build
      (\state ->
         case runBuild action state of {
           Left error -> Left error;
           Right ((,) value after) -> runBuild (next value) after
         });
  instance Functor Build where {
    fmap function action = cgBind action (\value -> cgPure (function value))
  };
  instance Applicative Build where {
    pure = cgPure;
    (<*>) action argument =
      cgBind action (\function -> cgBind argument (\value -> cgPure (function value)))
  };
  instance Monad Build where {
    (>>=) = cgBind
  };
  failure :: forall a. String -> Build a;
  failure message = Build (\state -> Left message);
  liftBuild :: forall a. Either String a -> Build a;
  liftBuild value =
    case value of {
      Left error -> failure error;
      Right result -> cgPure result
    };
  get :: Build Output;
  get = Build (\state -> Right ((,) state state));
  put :: Output -> Build ();
  put state = Build (\ignored -> Right ((,) () state));
  gets :: forall a. (Output -> a) -> Build a;
  gets f = Build (\state -> Right ((,) (f state) state));
  modify :: (Output -> Output) -> Build ();
  -- Match the seed's modify' and strict serial field without forcing the lazy
  -- instruction and definition streams stored in the remaining Output fields.
  modify f =
    Build
      (\state ->
         let {
           after = f state
         } in
         seq after (Right ((,) () after)));
  modeCode :: NativeMode -> Int;
  modeCode mode =
    case mode of {
      General -> 0;
      UnboxedDouble -> 1;
      NonnegativeInt -> 2;
      SmallIndex -> 3
    };
  compareMode :: NativeMode -> NativeMode -> Int;
  compareMode a b = L.compareInt (modeCode a) (modeCode b);
  compareKernel :: (,) XName ([] NativeMode) -> (,) XName ([] NativeMode) -> Int;
  compareKernel = L.comparePair O.compareName (L.compareList compareMode);
  operand :: CGBinding -> String;
  operand binding =
    case binding of {
      CGFrameCapture value _ _ -> value;
      CGBinding value _ -> value;
      CGWorkerArgument value _ -> value;
      CGSlot _ _ -> panic "LLVM slot operand must be loaded";
      CGUnboxedDouble _ -> panic "LLVM unboxed double operand must be boxed";
      CGUnboxedInt _ -> panic "LLVM unboxed int operand must be boxed";
      CGUnboxedProd _ _ -> panic "LLVM unboxed product operand must be boxed"
    };
  evaluated :: CGBinding -> Bool;
  evaluated binding =
    case binding of {
      CGFrameCapture _ _ _ -> False;
      CGBinding _ forced -> forced;
      CGWorkerArgument _ forced -> forced;
      CGSlot _ forced -> forced;
      CGUnboxedDouble _ -> True;
      CGUnboxedInt _ -> True;
      CGUnboxedProd _ _ -> True
    };
  fresh :: String -> Build String;
  fresh prefix =
    do {
      n <- gets serial;
      modify (withSerial (L.advanceIdentity n 1));
      cgPure (prefix ++ showInt n)
    };
  emit :: String -> Build ();
  emit line = modify (\state -> case functionInstructions state of {
    FunctionInstructions next lines facts forwarded joins -> let { updated = Policy.instruction facts } in
      seq updated (withInstructions (FunctionInstructions next ((:) line lines) updated forwarded joins) state)
  });
  label :: String -> Build ();
  label name =
    do {
      emit (name ++ ":");
      modify (withBlock name)
    };
  loopLabel name = do { markInstruction Policy.markLoop; label name };
  mustTailPointer target arguments = do {
    markInstruction Policy.markTail;
    result ("musttail call ptr " ++ target ++ "(" ++ L.intercalate ", " arguments ++ ")")
  };
  result :: String -> Build String;
  result expression =
    Build (\state -> case functionInstructions state of {
      FunctionInstructions slot lines facts forwarded joins -> let {
        updated = Policy.instruction facts;
        register = "%" ++ showInt slot;
        line = concatStringList ["  ", register, " = ", expression];
        next = L.advanceIdentity slot 1;
        -- Keep module symbols stable when an instruction switches to a local slot.
        after = withSerial (L.advanceIdentity (serial state) 1)
          (withInstructions (FunctionInstructions next ((:) line lines) updated forwarded joins) state)
      } in seq updated (seq next (seq after (Right ((,) register after))))
    });
  appendCommaSeparated :: [] String -> [] String -> [] String;
  appendCommaSeparated items tail =
    case items of {
      [] -> tail;
      (:) first rest -> (:) first (L.foldr (\item more -> (:) ", " ((:) item more)) tail rest)
    };
  appendLines :: [] String -> [] String -> [] String;
  appendLines lines tail = L.foldr (\line rest -> (:) line ((:) "\n" rest)) tail lines;
  call :: String -> [] String -> Build String;
  call name arguments = callTyped "ptr" name arguments;
  callTyped :: String -> String -> [] String -> Build String;
  callTyped ty name arguments = do {
    if eqString ty "ptr" then markInstruction (Policy.pointerCall name) else cgPure ();
    result (concatStringList ((:) "call " ((:) ty ((:) " " ((:) name ((:) "(" (appendCommaSeparated arguments [")"])))))))
  };
  mustTailTyped :: String -> String -> [] String -> Build String;
  mustTailTyped ty target arguments = do {
    markInstruction Policy.markTail;
    result (concatStringList ((:) "musttail call " ((:) ty ((:) " " ((:) target ((:) "(" (appendCommaSeparated arguments [")"])))))))
  };
  tailCallTyped :: String -> String -> [] String -> Build String;
  tailCallTyped ty target arguments =
    result (concatStringList ((:) "tail call " ((:) ty ((:) " " ((:) target ((:) "(" (appendCommaSeparated arguments [")"])))))));
  retTyped :: String -> String -> Build ();
  retTyped ty value = emit ("  ret " ++ (ty ++ (" " ++ value)));
  cprAggregateType :: String -> String -> String;
  cprAggregateType ty0 ty1 = "{ " ++ ty0 ++ ", " ++ ty1 ++ " }";
  cprPack2 :: String -> String -> String -> String -> Build String;
  cprPack2 ty0 val0 ty1 val1 = do {
    let { aggTy = cprAggregateType ty0 ty1 };
    first <- result ("insertvalue " ++ aggTy ++ " zeroinitializer, " ++ ty0 ++ " " ++ val0 ++ ", 0");
    result ("insertvalue " ++ aggTy ++ " " ++ first ++ ", " ++ ty1 ++ " " ++ val1 ++ ", 1")
  };
  cprExtract :: String -> String -> Int -> Build String;
  cprExtract aggTy agg idx = result ("extractvalue " ++ aggTy ++ " " ++ agg ++ ", " ++ showInt idx);
  typedOperand :: String -> String -> String;
  typedOperand ty value = ty ++ (" " ++ value);
  floatingArg :: String -> String;
  floatingArg value = "double " ++ value;
  boxDoubleVal :: String -> Build String;
  boxDoubleVal val = call "@mlf_double" (args1 (floatingArg val));
  unboxDoublePtr :: String -> Build String;
  unboxDoublePtr ptrVal = do {
    cached <- gets (\state -> M.lookup compareString ptrVal (unboxedDoubles state));
    case cached of {
      Just reg -> cgPure reg;
      Nothing -> do {
        reg <- loadWhnfAt "double" ptrVal 8;
        modify (\state -> withUnboxedDoubles (M.insert compareString ptrVal reg (unboxedDoubles state)) state);
        cgPure reg
      }
    }
  };
  boxInt64Val :: String -> Build String;
  boxInt64Val val = result ("inttoptr i64 " ++ (val ++ " to ptr"));
  unboxInt64Ptr :: String -> Build String;
  unboxInt64Ptr ptrVal = result ("ptrtoint ptr " ++ (ptrVal ++ " to i64"));
  boxUnboxedProd :: String -> IntMap CGBinding -> Build String;
  boxUnboxedProd ctor fieldMap = do {
    (,) tag arity <- lookupConstructor ctor;
    fields <- L.mapM (\idx ->
      case IM.lookup idx fieldMap of {
        Nothing -> failure ("LLVM cannot box unpacked product " ++ (ctor ++ " with absent field"));
        Just binding -> bindingOperand binding
      }) (L.range 0 (arity - 1));
    constructorValue tag fields
  };
  doubleArithUnboxed :: Primitive -> String -> String -> Build String;
  doubleArithUnboxed p x y =
    let {
      opcode =
        case p of {
          PAddDouble -> "fadd";
          PSubDouble -> "fsub";
          PMulDouble -> "fmul";
          _ -> "fdiv"
        }
    } in result (opcode ++ (" double " ++ (x ++ (", " ++ y))));
  doubleCompareUnboxed :: Primitive -> String -> String -> Build String;
  doubleCompareUnboxed p x y = do {
    comparison <-
      result
        ("fcmp " ++
         ((if (P.primitiveCode p == 23) then "oeq" else "olt") ++
          (" double " ++ (x ++ (", " ++ y)))));
    result
      ("select i1 " ++
       (comparison ++ (", ptr " ++ (immediate 6 ++ (", ptr " ++ immediate 2)))))
  };
  intToDoubleUnboxed :: String -> Build String;
  intToDoubleUnboxed val = do {
    bits <- result ("ptrtoint ptr " ++ (val ++ " to i64"));
    low <- result ("and i64 " ++ (bits ++ ", 1"));
    small <- result ("icmp ne i64 " ++ (low ++ ", 0"));
    choose "double" small
      (do {
        untagged <- result ("ashr i64 " ++ (bits ++ ", 1"));
        result ("sitofp i64 " ++ (untagged ++ " to double"))
      })
      (callTyped "double" "@mlf_int_to_double" (args1 (pointer val)))
  };
  pointer :: String -> String;
  pointer value = ("ptr " ++ value);
  number :: Int -> String;
  number value = ("i64 " ++ showInt value);
  immediate :: Int -> String;
  immediate value = concatStringList ["inttoptr (i64 ", showInt value, " to ptr)"];
  -- Environments use exact layouts shared by their producer and callback.
  -- Loading or storing a known slot does not evaluate its lazy field pointer.
  environmentSlot :: String -> Int -> Build String;
  environmentSlot env index =
    do {
      result (concatStringList ["getelementptr i8, ptr ", env, ", i64 ", showInt (8 + (8 * index))])
    };
  loadEnvironment :: String -> Int -> Build String;
  loadEnvironment env index =
    do {
      address <- environmentSlot env index;
      result (concatStringList ["load ptr, ptr ", address, ", align 8, !tbaa !3"])
    };
  storeEnvironment :: String -> Int -> String -> Build ();
  storeEnvironment env index value =
    do {
      address <- environmentSlot env index;
      emit (concatStringList ["  store ptr ", value, ", ptr ", address, ", align 8, !tbaa !3"])
    };
  -- Store all fields at saturation without evaluating their lazy pointers.
  -- Both ordinary workers and numeric regions use the same constructor ABI.
  constructorValue :: Int -> [] String -> Build String;
  constructorValue tag fields =
    if L.null fields then cgPure (immediate ((tag * 8) + 4)) else compactConstructor tag fields;
  args1 :: forall a. a -> [] a;
  args1 a = (:) a [];
  args2 :: forall a. a -> a -> [] a;
  args2 a b = (:) a ((:) b []);
  args3 :: forall a. a -> a -> a -> [] a;
  args3 a b c = (:) a ((:) b ((:) c []));
  args4 :: forall a. a -> a -> a -> a -> [] a;
  args4 a b c d = (:) a ((:) b ((:) c ((:) d [])));
  lookupConstructor :: String -> Build ((,) Int Int);
  lookupConstructor name =
    do {
      cs <- gets constructors;
      case M.lookup compareString name cs of {
        Nothing -> failure ("LLVM unknown constructor: " ++ name);
        Just result -> cgPure result
      }
    };
  -- Keep the returned WHNF pointer, not the original updated thunk/hole.
  -- Definition and branch boundaries below restrict facts to dominated uses.
  forceBinding :: CGBinding -> Build String;
  forceBinding (CGFrameCapture value slot _) = do { readFrameSlot slot; forceBinding (CGBinding value False) };
  forceBinding (CGSlot slot forced) = do { value <- result ("load volatile ptr, ptr " ++ slot ++ ", align 8"); forceBinding (CGBinding value forced) };
  forceBinding (CGUnboxedDouble val) = boxDoubleVal val;
  forceBinding (CGUnboxedInt val) = boxInt64Val val;
  forceBinding (CGUnboxedProd ctor fields) = boxUnboxedProd ctor fields;
  forceBinding binding =
    let { value = operand binding } in
    if evaluated binding
    then cgPure value
    else do {
           previous <- gets (\state -> M.lookup compareString value (forcedValues state));
           case previous of {
             Just result -> cgPure result;
             Nothing ->
               do {
                 result <- case binding of {
                   CGWorkerArgument _ _ -> call "@mlf.force.worker" (args1 (pointer value));
                   _ -> forceValue value
                 };
                 modify
                   (\state ->
                      withForcedValues
                        (M.insert compareString value result
                           (M.insert compareString result result (forcedValues state)))
                        state);
                 cgPure result
               }
           }
         };
  forceValue :: String -> Build String;
  forceValue value =
    do {
      call "@mlf.force" (args1 (pointer value))
    };
  bindingOperand :: CGBinding -> Build String;
  bindingOperand (CGFrameCapture value slot _) = do { readFrameSlot slot; bindingOperand (CGBinding value False) };
  bindingOperand (CGSlot slot _) = result ("load volatile ptr, ptr " ++ slot ++ ", align 8");
  bindingOperand (CGUnboxedDouble val) = boxDoubleVal val;
  bindingOperand (CGUnboxedInt val) = boxInt64Val val;
  bindingOperand (CGUnboxedProd ctor fields) = boxUnboxedProd ctor fields;
  bindingOperand binding =
    let { value = operand binding } in gets (\state -> L.fromMaybe value (M.lookup compareString value (forcedValues state)));
  definition :: String -> [] String -> Build String -> Build ();
  definition name args body = definitionTyped "ptr" name args body;
  definitionTyped :: String -> String -> [] String -> Build String -> Build ();
  definitionTyped ty name args body =
    definitionBodyTyped ty name args
      (do {
         value <- body;
         emit ("  ret " ++ (ty ++ (" " ++ value)))
       });
  publicDefinition :: String -> [] String -> Build String -> Build ();
  publicDefinition name args body =
    publicDefinitionBody name args
      (do {
         value <- body;
         emit ("  ret ptr " ++ value)
       });
  publicDefinitionBody :: String -> [] String -> Build () -> Build ();
  publicDefinitionBody name args body = definitionBodyWithLinkage "define " False "ptr" name args body;
  publicDefinitionBodyTyped :: String -> String -> [] String -> Build () -> Build ();
  publicDefinitionBodyTyped = definitionBodyWithLinkage "define " False;
  definitionBody :: String -> [] String -> Build () -> Build ();
  definitionBody name args body = definitionBodyTyped "ptr" name args body;
  definitionBodyTyped :: String -> String -> [] String -> Build () -> Build ();
  definitionBodyTyped = definitionBodyWithPolicy False;
  definitionBodyWithPolicy :: Bool -> String -> String -> [] String -> Build () -> Build ();
  definitionBodyWithPolicy = definitionBodyWithLinkage "define private ";
  definitionBodyForWorker :: String -> Bool -> String -> String -> [] String -> Build () -> Build ();
  definitionBodyForWorker linkage = definitionBodyWithWorkerLinkage linkage True;
  definitionBodyWithLinkage :: String -> Bool -> String -> String -> [] String -> Build () -> Build ();
  definitionBodyWithLinkage linkage keepWorker ty name args body =
    definitionBodyWithWorkerLinkage linkage (startsWith "@mlf.worker." name) keepWorker ty name args body;
  definitionBodyWithWorkerLinkage :: String -> Bool -> Bool -> String -> String -> [] String -> Build () -> Build ();
  definitionBodyWithWorkerLinkage linkage isWorker keepWorker ty name args body =
    do {
      saved <- get;
      modify
        (\state ->
           withInstructions (emptyInstructions name)
             (withBlock "entry"
                (withScalarRanges M.empty
                   (withArrayViews M.empty
                      (withUnboxedDoubles M.empty (withForcedValues M.empty state))))));
      body;
      code <- gets (\state -> patchJoinPhis (joinStateOf state) (L.reverse (instructions state)));
      facts <- gets instructionFacts;
      captures <- gets captureUses;
      collectors <- gets collectingKernels;
      let {
        collectingWorker = isCollectingWorker collectors name
      };
      let {
        attributes = if isWorker
          then Policy.workerAttributes (largeWorkerModule saved) keepWorker facts
          else Policy.attributes (largeWorkerModule saved) keepWorker collectingWorker name facts;
        -- An optnone closure must execute even a pure worker that never returns.
        -- LLVM lowers sideeffect without a runtime call, while retaining the
        -- observable transfer during interprocedural optimization and codegen.
        workerCode = if isWorker
          then (:) "  call void @llvm.sideeffect()" code else code
      };
      let {
        bodyChunks = appendLines (framePrologue captures) (appendLines workerCode ["}\n"]);
        text =
          concatStringList
            ((:) linkage
               ((:) ty
                  ((:) " "
                     ((:) name
                        ((:) "("
                           (appendCommaSeparated args
                              ((:) ")"
                                 ((:) attributes ((:) " {\nentry:\n" bodyChunks)))))))))
      };
      -- Store the completed function text while its instruction stream is local.
      seq text (modify
        (\state ->
           withInstructions (functionInstructions saved)
             (withBlock (block saved)
                (withScalarRanges (scalarRanges saved)
                   (withArrayViews (arrayViews saved)
                      (withUnboxedDoubles (unboxedDoubles saved)
                         (withForcedValues (forcedValues saved)
                            (withDefinitions ((:) text (definitions state)) state))))))))
    };
  startsWith :: String -> String -> Bool;
  startsWith = Policy.startsWith;
  parseIdentity :: String -> Maybe Int;
  parseIdentity text =
    let {
      len = stringLength text;
      digits index acc =
        if index == len
        then Just acc
        else let { c = stringCodeAt text index } in
             if c >= 48 && c <= 57
             then let { next = (acc * 10) + (c - 48) } in seq next (digits (index + 1) next)
             else Nothing
    } in
    if len == 0
    then Nothing
    else if stringCodeAt text 0 == 45
         then if len == 1
              then Nothing
              else case digits 1 0 of {
                     Just n ->
                       let { value = 0 - n } in
                       if eqString (showInt value) text then Just value else Nothing;
                     Nothing -> Nothing
                   }
         else case digits 0 0 of {
                Just n -> if eqString (showInt n) text then Just n else Nothing;
                Nothing -> Nothing
              };
  isCollectingWorker :: Set XName -> String -> Bool;
  isCollectingWorker collectors name =
    if S.null collectors || L.not (startsWith "@mlf.numeric." name)
       || startsWith "@mlf.numeric.entry." name
    then False
    else case parseIdentity (symbolIdentity name) of {
           Just identity -> S.member O.compareName (XName identity "") collectors;
           Nothing -> False
         };
  symbolIdentity :: String -> String;
  symbolIdentity name = if (stringLength name < 13) then "" else symbolIdentityAt name 13 13;
  symbolIdentityAt :: String -> Int -> Int -> String;
  symbolIdentityAt name begin index =
    if (index == stringLength name)
    then stringSlice name begin (index - begin)
    else if (stringCodeAt name index == 46)
         then stringSlice name begin (index - begin)
         else symbolIdentityAt name begin (index + 1);
  phi :: String -> [] ((,) String String) -> Build String;
  phi ty incoming =
    result
      ("phi " ++
       (ty ++
        (" " ++
         L.intercalate ", "
           (L.map
              (\entry ->
                 case entry of {
                   (,) value label -> ("[ " ++ (value ++ (", %" ++ (label ++ " ]"))))
                 })
              incoming))));
  rangeUnion :: (,) Int Int -> (,) Int Int -> (,) Int Int;
  rangeUnion ((,) lo hi) ((,) lo2 hi2) = (,) (L.min lo lo2) (L.max hi hi2);
  rangeIntersection :: (,) Int Int -> (,) Int Int -> (,) Int Int;
  rangeIntersection ((,) lo hi) ((,) lo2 hi2) = (,) (L.max lo lo2) (L.min hi hi2);
  sameView :: (,) String String -> (,) String String -> Bool;
  sameView ((,) a b) ((,) x y) = (eqString a x && eqString b y);
  restoreBranchCaches :: Output -> Output -> Output;
  restoreBranchCaches saved state =
    withScalarRanges (scalarRanges saved)
      (withArrayViews (arrayViews saved)
         (withUnboxedDoubles (unboxedDoubles saved) (withForcedValues (forcedValues saved) state)));
  choose :: String -> String -> Build String -> Build String -> Build String;
  choose ty condition yes no =
    do {
      before <- get;
      yesLabel <- fresh "yes.";
      noLabel <- fresh "no.";
      join <- fresh "join.";
      emit ("  br i1 " ++ (condition ++ (", label %" ++ (yesLabel ++ (", label %" ++ noLabel)))));
      label yesLabel;
      a <- yes;
      afterYes <- get;
      emit ("  br label %" ++ join);
      label noLabel;
      modify (restoreBranchCaches before);
      b <- no;
      afterNo <- get;
      emit ("  br label %" ++ join);
      label join;
      let {
        ranges =
          M.intersectionWith compareString rangeUnion (scalarRanges afterYes) (scalarRanges afterNo)
      };
      let {
        views =
          M.filterWithKey
            (\key value ->
               L.eqMaybe sameView (M.lookup compareString key (arrayViews afterNo)) (Just value))
            (arrayViews afterYes)
      };
      let {
        doubles =
          M.filterWithKey
            (\key value ->
               L.eqMaybe eqString (M.lookup compareString key (unboxedDoubles afterNo))
                 (Just value))
            (unboxedDoubles afterYes)
      };
      modify
        (\state ->
           withScalarRanges ranges
             (withArrayViews views
                (withUnboxedDoubles doubles (withForcedValues (forcedValues before) state))));
      value <- phi ty (args2 ((,) a (block afterYes)) ((,) b (block afterNo)));
      if eqString ty "ptr"
      then case M.lookup compareString a (scalarRanges afterYes) of {
             Nothing -> cgPure ();
             Just bounds ->
               case M.lookup compareString b (scalarRanges afterNo) of {
                 Nothing -> cgPure ();
                 Just bounds2 -> recordRange value (rangeUnion bounds bounds2)
               }
           }
      else cgPure ();
      cgPure value
    };
  recordRange :: String -> (,) Int Int -> Build ();
  recordRange value bounds =
    modify
      (\state ->
         withScalarRanges
           (M.insertWith compareString rangeIntersection value bounds (scalarRanges state))
           state);
  loadWhnfAt :: String -> String -> Int -> Build String;
  loadWhnfAt ty value offset =
    let {
      effective = offset - 8
    } in
    if effective == 0
    then result (concatStringList ["load ", ty, ", ptr ", value, ", align 8, !tbaa !3"])
    else do {
      address <- result (concatStringList ["getelementptr inbounds i8, ptr ", value, ", i64 ", showInt effective]);
      result (concatStringList ["load ", ty, ", ptr ", address, ", align 8, !tbaa !3"])
    };
  loadRawAt :: String -> String -> Int -> Build String;
  loadRawAt ty value offset =
    if offset == 0
    then result (concatStringList ["load ", ty, ", ptr ", value, ", align 8, !tbaa !3"])
    else do {
      address <- result (concatStringList ["getelementptr inbounds i8, ptr ", value, ", i64 ", showInt offset]);
      result (concatStringList ["load ", ty, ", ptr ", address, ", align 8, !tbaa !3"])
    };
  arrayView :: String -> Build ((,) String String);
  arrayView array =
    do {
      known <- gets (\state -> M.lookup compareString array (arrayViews state));
      case known of {
        Just view -> cgPure view;
        Nothing ->
          do {
            len <- loadWhnfAt "i64" array 8;
            cells <- loadWhnfAt "ptr" array 16;
            let {
              view = (,) len cells
            };
            modify
              (\state ->
                 withArrayViews (M.insert compareString array view (arrayViews state)) state);
            cgPure view
          }
      }
    };
  loadCtorIdentity :: String -> Build String;
  loadCtorIdentity value =
    do {
      address <- result ("getelementptr inbounds i8, ptr " ++ (value ++ ", i64 -8"));
      hdr <- result ("load i64, ptr " ++ (address ++ ", align 8, !tbaa !3"));
      result ("lshr i64 " ++ (hdr ++ ", 16"))
    };
  constructorTag :: String -> Build String;
  constructorTag value =
    do {
      bits <- result ("ptrtoint ptr " ++ (value ++ " to i64"));
      low <- result ("and i64 " ++ (bits ++ ", 7"));
      nullary <- result ("icmp eq i64 " ++ (low ++ ", 4"));
      choose "i64" nullary (result ("lshr i64 " ++ (bits ++ ", 3"))) (loadCtorIdentity value)
    };
  integerOperation :: Primitive -> String -> String -> Build String;
  integerOperation p a b =
    do {
      x <- result ("ptrtoint ptr " ++ (a ++ " to i64"));
      y <- result ("ptrtoint ptr " ++ (b ++ " to i64"));
      both <- result ("and i64 " ++ (x ++ (", " ++ y)));
      low <- result ("and i64 " ++ (both ++ ", 1"));
      small <- result ("icmp ne i64 " ++ (low ++ ", 0"));
      choose "ptr" small (integerFast p a b x y) (integerSlow p a b)
    };
  integerSlow :: Primitive -> String -> String -> Build String;
  integerSlow p a b =
    let {
      symbol =
        case p of {
          PAddInt -> "@mlf_add_int";
          PSubInt -> "@mlf_sub_int";
          PEqInt -> "@mlf_eq_int";
          _ -> "@mlf_lt_int"
        }
    } in
    call symbol (args2 (pointer a) (pointer b));
  integerFast :: Primitive -> String -> String -> String -> String -> Build String;
  integerFast p a b x y =
    if ((P.primitiveCode p == 10) || (P.primitiveCode p == 11))
    then do {
           comparison <-
             result
               ("icmp " ++
                ((if (P.primitiveCode p == 10) then "eq" else "slt") ++
                 (" i64 " ++ (x ++ (", " ++ y)))));
           result
             ("select i1 " ++
              (comparison ++ (", ptr " ++ (immediate 6 ++ (", ptr " ++ immediate 2)))))
         }
    else do {
           untagged <- result ("sub i64 " ++ (y ++ ", 1"));
           pair <-
             result
               ("call { i64, i1 } @llvm.s" ++
                ((if (P.primitiveCode p == 8) then "add" else "sub") ++
                 (".with.overflow.i64(i64 " ++ (x ++ (", i64 " ++ (untagged ++ ")"))))));
           sum <- result ("extractvalue { i64, i1 } " ++ (pair ++ ", 0"));
           overflow <- result ("extractvalue { i64, i1 } " ++ (pair ++ ", 1"));
           choose "ptr" overflow (integerSlow p a b)
             (result ("inttoptr i64 " ++ (sum ++ " to ptr")))
         };
  doubleOperation :: Primitive -> String -> String -> Build String;
  doubleOperation p a b =
    do {
      x <- loadWhnfAt "double" a 8;
      y <- loadWhnfAt "double" b 8;
      if ((P.primitiveCode p == 23) || (P.primitiveCode p == 24))
      then do {
             comparison <-
               result
                 ("fcmp " ++
                  ((if (P.primitiveCode p == 23) then "oeq" else "olt") ++
                   (" double " ++ (x ++ (", " ++ y)))));
             result
               ("select i1 " ++
                (comparison ++ (", ptr " ++ (immediate 6 ++ (", ptr " ++ immediate 2)))))
           }
      else do {
             let {
               opcode =
                 case p of {
                   PAddDouble -> "fadd";
                   PSubDouble -> "fsub";
                   PMulDouble -> "fmul";
                   _ -> "fdiv"
                 }
             };
             n <- result (opcode ++ (" double " ++ (x ++ (", " ++ y))));
             call "@mlf_double" (args1 ("double " ++ n))
           }
    };
  hexDigit :: Int -> String;
  hexDigit n = stringSlice "0123456789abcdef" n 1;
  hex :: Int -> String;
  hex n = let { rest = unsignedShiftRInt n 4; digit = hexDigit (andInt n 15) } in
    if rest == 0 then digit else hex rest ++ digit;
  hexByteTable :: String;
  hexByteTable =
    concatStringList
      [ "\\00\\01\\02\\03\\04\\05\\06\\07\\08\\09\\0a\\0b\\0c\\0d\\0e\\0f"
      , "\\10\\11\\12\\13\\14\\15\\16\\17\\18\\19\\1a\\1b\\1c\\1d\\1e\\1f"
      , "\\20\\21\\22\\23\\24\\25\\26\\27\\28\\29\\2a\\2b\\2c\\2d\\2e\\2f"
      , "\\30\\31\\32\\33\\34\\35\\36\\37\\38\\39\\3a\\3b\\3c\\3d\\3e\\3f"
      , "\\40\\41\\42\\43\\44\\45\\46\\47\\48\\49\\4a\\4b\\4c\\4d\\4e\\4f"
      , "\\50\\51\\52\\53\\54\\55\\56\\57\\58\\59\\5a\\5b\\5c\\5d\\5e\\5f"
      , "\\60\\61\\62\\63\\64\\65\\66\\67\\68\\69\\6a\\6b\\6c\\6d\\6e\\6f"
      , "\\70\\71\\72\\73\\74\\75\\76\\77\\78\\79\\7a\\7b\\7c\\7d\\7e\\7f"
      , "\\80\\81\\82\\83\\84\\85\\86\\87\\88\\89\\8a\\8b\\8c\\8d\\8e\\8f"
      , "\\90\\91\\92\\93\\94\\95\\96\\97\\98\\99\\9a\\9b\\9c\\9d\\9e\\9f"
      , "\\a0\\a1\\a2\\a3\\a4\\a5\\a6\\a7\\a8\\a9\\aa\\ab\\ac\\ad\\ae\\af"
      , "\\b0\\b1\\b2\\b3\\b4\\b5\\b6\\b7\\b8\\b9\\ba\\bb\\bc\\bd\\be\\bf"
      , "\\c0\\c1\\c2\\c3\\c4\\c5\\c6\\c7\\c8\\c9\\ca\\cb\\cc\\cd\\ce\\cf"
      , "\\d0\\d1\\d2\\d3\\d4\\d5\\d6\\d7\\d8\\d9\\da\\db\\dc\\dd\\de\\df"
      , "\\e0\\e1\\e2\\e3\\e4\\e5\\e6\\e7\\e8\\e9\\ea\\eb\\ec\\ed\\ee\\ef"
      , "\\f0\\f1\\f2\\f3\\f4\\f5\\f6\\f7\\f8\\f9\\fa\\fb\\fc\\fd\\fe\\ff"
      ];
  hexByte :: Int -> String;
  hexByte n =
    if n >= 0 && n < 256
    then stringSlice hexByteTable (n * 3) 3
    else ("\\" ++ ((if (n < 16) then "0" else "") ++ hex n));
  repeatString :: Int -> String -> String;
  repeatString n value = if (n <= 0) then "" else (value ++ repeatString (n - 1) value);
  doubleLiteral :: Double -> String;
  doubleLiteral value =
    let {
      bits = hex (doubleToBits value)
    } in
    ("0x" ++ (repeatString (16 - stringLength bits) "0" ++ bits));
  utf8 :: Int -> Either String ([] Int);
  utf8 n =
    if ((n < 0) || ((n > 1114111) || ((n >= 55296) && (n <= 57343))))
    then Left "LLVM string contains an invalid Unicode scalar"
    else if (n < 128)
         then Right (args1 n)
         else if (n < 2048)
              then Right (args2 (192 + quotInt n 64) (128 + remInt n 64))
              else if (n < 65536)
                   then Right
                          (args3 (224 + quotInt n 4096) (128 + remInt (quotInt n 64) 64)
                             (128 + remInt n 64))
                   else Right
                          (args4 (240 + quotInt n 262144) (128 + remInt (quotInt n 4096) 64)
                             (128 + remInt (quotInt n 64) 64)
                             (128 + remInt n 64));
  encodeStringHex :: String -> Int -> Int -> Int -> [] String -> Either String ((,) Int ([] String));
  encodeStringHex text index len count chunks =
    if index == len
    then Right ((,) count (L.reverse ((:) "\", align 1" ((:) "\\00" chunks))))
    else let {
           n = stringCodeAt text index;
           nextIndex = index + 1
         } in
         if ((n < 0) || ((n > 1114111) || ((n >= 55296) && (n <= 57343))))
         then Left "LLVM string contains an invalid Unicode scalar"
         else if n < 128
              then let { nextCount = count + 1 } in
                   seq nextCount (encodeStringHex text nextIndex len nextCount ((:) (hexByte n) chunks))
              else if n < 2048
                   then let {
                          nextCount = count + 2;
                          b0 = 192 + quotInt n 64;
                          b1 = 128 + remInt n 64
                        } in
                        seq nextCount
                          (encodeStringHex text nextIndex len nextCount
                             ((:) (hexByte b1) ((:) (hexByte b0) chunks)))
                   else if n < 65536
                        then let {
                               nextCount = count + 3;
                               b0 = 224 + quotInt n 4096;
                               b1 = 128 + remInt (quotInt n 64) 64;
                               b2 = 128 + remInt n 64
                             } in
                             seq nextCount
                               (encodeStringHex text nextIndex len nextCount
                                  ((:) (hexByte b2) ((:) (hexByte b1) ((:) (hexByte b0) chunks))))
                        else let {
                               nextCount = count + 4;
                               b0 = 240 + quotInt n 262144;
                               b1 = 128 + remInt (quotInt n 4096) 64;
                               b2 = 128 + remInt (quotInt n 64) 64;
                               b3 = 128 + remInt n 64
                             } in
                             seq nextCount
                               (encodeStringHex text nextIndex len nextCount
                                  ((:) (hexByte b3)
                                     ((:) (hexByte b2) ((:) (hexByte b1) ((:) (hexByte b0) chunks)))));
  stringConstant :: String -> Build ((,) String Int);
  stringConstant text =
    do {
      (,) byteCount hexChunks <- liftBuild (encodeStringHex text 0 (stringLength text) 0 []);
      name <- fresh "@mlf.bytes.";
      let {
        textNext =
          concatStringList
            ((:) name
               ((:) " = private unnamed_addr constant ["
                  ((:) (showInt (byteCount + 1)) ((:) " x i8] c\"" hexChunks))))
      };
      modify (\state -> withConstants ((:) textNext (constants state)) state);
      cgPure ((,) name byteCount)
    };
  literalInteger :: Int -> Build String;
  -- A literal in the compact range is a proven immediate on this path.
  literalInteger value =
    if ((value >= (0 - 4611686018427387904)) && (value < 4611686018427387904))
    then do {
      let { operand = immediate ((2 * value) + 1) };
      recordRange operand ((,) value value);
      cgPure operand
    }
    else do {
           literal <- stringConstant (showInt value);
           call "@mlf_integer" (args1 (pointer (L.fst literal)))
         };
  -- Emit each referenced private helper once in this module.
  callCompactAllocation :: String -> [] String -> Build String;
  callCompactAllocation = callPrivateHelper;
  callPrivateHelper :: String -> [] String -> Build String;
  callPrivateHelper symbol arguments = do {
    modify (\state -> let { known = workers state } in if S.member compareString symbol known
      then state else withWorkers (S.insert compareString symbol known) state);
    call symbol arguments
  };
  callConstructor :: String -> [] String -> Build String;
  callConstructor = callCompactAllocation;
  compactConstructor :: Int -> [] String -> Build String;
  compactConstructor tag fields =
    case fields of {
      [] -> cgPure (immediate ((tag * 8) + 4));
      (:) a [] -> callConstructor "@mlf.construct.1" (args2 (number tag) (pointer a));
      (:) a ((:) b []) -> callConstructor "@mlf.construct.2" (args3 (number tag) (pointer a) (pointer b));
      _ ->
        let { count = L.length fields } in
        if count <= 255 then
          do {
            value <- callConstructor "@mlf.construct.wide" (args2 (number tag) (number count));
            L.mapM_
              (\entry ->
                 case entry of {
                   (,) index field ->
                     if index == 0 then
                       emit ("  store ptr " ++ (field ++ (", ptr " ++ (value ++ ", align 8, !tbaa !3"))))
                     else
                       do {
                         address <-
                           result
                             ("getelementptr inbounds i8, ptr " ++
                              (value ++ (", i64 " ++ showInt (8 * index))));
                         emit
                           ("  store ptr " ++
                            (field ++ (", ptr " ++ (address ++ ", align 8, !tbaa !3"))))
                       }
                 })
              (L.zip (L.range 0 (count - 1)) fields);
            cgPure value
          }
        else
          do {
            value <- call "@mlf_constructor_new" (args2 (number tag) (number count));
            L.mapM_
              (\entry ->
                 case entry of {
                   (,) index field ->
                     do {
                       address <-
                         result
                           ("getelementptr inbounds i8, ptr " ++
                            (value ++ (", i64 " ++ showInt (8 + (8 * index)))));
                       emit
                         ("  store ptr " ++
                          (field ++ (", ptr " ++ (address ++ ", align 8, !tbaa !3"))))
                     }
                 })
              (L.zip (L.range 0 (count - 1)) fields);
            cgPure value
          }
    }
}
