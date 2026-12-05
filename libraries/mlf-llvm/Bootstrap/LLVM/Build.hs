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
  import qualified Bootstrap.LLVM.Optimize as O;
  import qualified Bootstrap.LLVM.Result as R;
  import qualified Bootstrap.LLVM.LazyProducer as V;
  -- A boxed worker parameter can carry an evaluated indirection between calls.
  data CGBinding = CGBinding String Bool | CGWorkerArgument String Bool | CGSlot String Bool | CGFrameCapture String Int Int;
  data Scalar = Boxed String | Floating String;
  data NativeMode = General | UnboxedDouble | NonnegativeInt | SmallIndex;
  data WorkerEscapes = WorkerEscapes IntSet IntSet IntSet;
  -- Exact-live per-entity import bundles: each bundle holds its exact active
  -- import set S (|S| >= 2) plus child bundle pointers for strict subsets
  -- T \subset S directly needed by inner entities.
  data ImportBundle = ImportBundle Int IntSet ([] XName) (IntMap Int) (IntMap Int) ([] Int);
  bundleId :: ImportBundle -> Int;
  bundleId (ImportBundle bid _ _ _ _ _) = bid;
  bundleImportIds :: ImportBundle -> IntSet;
  bundleImportIds (ImportBundle _ ids _ _ _ _) = ids;
  bundleImports :: ImportBundle -> [] XName;
  bundleImports (ImportBundle _ _ imps _ _ _) = imps;
  bundleImportSlots :: ImportBundle -> IntMap Int;
  bundleImportSlots (ImportBundle _ _ _ slots _ _) = slots;
  bundleChildSlots :: ImportBundle -> IntMap Int;
  bundleChildSlots (ImportBundle _ _ _ _ slots _) = slots;
  bundleChildren :: ImportBundle -> [] Int;
  bundleChildren (ImportBundle _ _ _ _ _ rev) = L.reverse rev;
  data ImportBundleTable = ImportBundleTable Int Int (Set XName) IntSet (IntMap Int) (IntMap XName) Int (Map ([] Int) Int) (IntMap ImportBundle);
  emptyBundleTable :: Int -> [] XName -> ImportBundleTable;
  emptyBundleTable rootPoolId imports = ImportBundleTable rootPoolId (L.length imports)
    (S.fromList O.compareName imports)
    (IS.fromList (L.map O.nameId imports))
    (IM.fromList (L.zipWith (\imp index -> (,) (O.nameId imp) index) imports (L.range 0 (L.length imports - 1))))
    (IM.fromList (L.map (\imp -> (,) (O.nameId imp) imp) imports))
    0 M.empty IM.empty;
  bundleRootPoolId :: ImportBundleTable -> Int;
  bundleRootPoolId (ImportBundleTable rootId _ _ _ _ _ _ _ _) = rootId;
  bundleImportTotal :: ImportBundleTable -> Int;
  bundleImportTotal (ImportBundleTable _ count _ _ _ _ _ _ _) = count;
  bundleStaticNames :: ImportBundleTable -> Set XName;
  bundleStaticNames (ImportBundleTable _ _ names _ _ _ _ _ _) = names;
  bundleStaticIds :: ImportBundleTable -> IntSet;
  bundleStaticIds (ImportBundleTable _ _ _ idSet _ _ _ _ _) = idSet;
  bundleTableCount :: ImportBundleTable -> Int;
  bundleTableCount (ImportBundleTable _ _ _ _ _ _ nextId _ _) = nextId;
  bundleTableEntries :: ImportBundleTable -> [] ImportBundle;
  bundleTableEntries (ImportBundleTable _ _ _ _ _ _ _ _ byId) = IM.elems byId;
  rootPoolName :: ImportBundleTable -> XName;
  rootPoolName (ImportBundleTable rootId _ _ _ _ _ _ _ _) = XName rootId "cratePool";
  bundleXName :: ImportBundleTable -> Int -> XName;
  bundleXName (ImportBundleTable rootId _ _ _ _ _ _ _ _) bid = XName (rootId + 1 + bid) "crateBundle";
  isRootPoolName :: ImportBundleTable -> XName -> Bool;
  isRootPoolName (ImportBundleTable rootId _ _ _ _ _ _ _ _) name = O.nameId name == rootId;
  bundleIdOf :: ImportBundleTable -> XName -> Maybe Int;
  bundleIdOf (ImportBundleTable rootId _ _ _ _ _ _ _ _) name =
    if O.nameId name > rootId then Just (O.nameId name - rootId - 1) else Nothing;
  importIndexOf :: ImportBundleTable -> XName -> Maybe Int;
  importIndexOf (ImportBundleTable _ _ _ _ indices _ _ _ _) name = IM.lookup (O.nameId name) indices;
  lookupImportXName :: ImportBundleTable -> Int -> XName;
  lookupImportXName (ImportBundleTable _ _ _ _ _ byName _ _ _) nid =
    L.fromMaybe (XName nid "import") (IM.lookup nid byName);
  lookupBundleEntry :: ImportBundleTable -> Int -> Maybe ImportBundle;
  lookupBundleEntry (ImportBundleTable _ _ _ _ _ _ _ _ byId) bid = IM.lookup bid byId;
  lookupBundleImportSlot :: ImportBundleTable -> Int -> XName -> Maybe Int;
  lookupBundleImportSlot (ImportBundleTable _ _ _ _ _ _ _ _ byId) bid name =
    case IM.lookup bid byId of {
      Nothing -> Nothing;
      Just bundle -> IM.lookup (O.nameId name) (bundleImportSlots bundle)
    };
  internBundleIntSet :: IntSet -> ImportBundleTable -> (,) XName ImportBundleTable;
  internBundleIntSet idSet table = case table of {
    ImportBundleTable rootId count names staticIds indices byName nextId byKey byId -> let {
      key = IS.toList idSet
    } in case M.lookup (L.compareList L.compareInt) key byKey of {
      Just bid -> (,) (bundleXName table bid) table;
      Nothing -> let {
        imps = L.map (\nid -> L.fromMaybe (XName nid "import") (IM.lookup nid byName)) key;
        slots = IM.fromList (L.zip key (L.range 0 (L.length key - 1)));
        entry = ImportBundle nextId idSet imps slots IM.empty [];
        nextTable = ImportBundleTable rootId count names staticIds indices byName (nextId + 1)
          (M.insert (L.compareList L.compareInt) key nextId byKey)
          (IM.insert nextId entry byId)
      } in seq nextTable ((,) (bundleXName table nextId) nextTable)
    }
  };
  lookupBundleByIntSet :: IntSet -> ImportBundleTable -> Maybe XName;
  lookupBundleByIntSet idSet table = case table of {
    ImportBundleTable _ _ _ _ _ _ _ byKey _ ->
      case M.lookup (L.compareList L.compareInt) (IS.toList idSet) byKey of {
        Just bid -> Just (bundleXName table bid);
        Nothing -> Nothing
      }
  };
  -- Collapse a capture set produced from the already-collapsed worker map `fs`:
  -- fast-paths 0/1 raw imports and single-bundle sets with zero IntSet or Map work,
  -- and expands multiple bundles via bitmapped IntSet union.
  partitionCollapsed :: ImportBundleTable -> [] XName -> (,,) ([] XName) ([] Int) ([] Int);
  partitionCollapsed table names = let {
    rootId = bundleRootPoolId table;
    staticIds = bundleStaticIds table;
    step ((,,) locals rawImps bids) name = let { nid = O.nameId name } in
      if nid > rootId then (,,) locals rawImps ((:) (nid - rootId - 1) bids)
      else if IS.member nid staticIds then (,,) locals ((:) nid rawImps) bids
      else (,,) ((:) name locals) rawImps bids
  } in L.foldlStrict step ((,,) [] [] []) names;
  findCoveringBundle :: ImportBundleTable -> Int -> [] Int -> Maybe Int;
  findCoveringBundle table targetSize bids = case bids of {
    [] -> Nothing;
    (:) bid rest -> case lookupBundleEntry table bid of {
      Just entry -> if IS.size (bundleImportIds entry) == targetSize then Just bid else findCoveringBundle table targetSize rest;
      Nothing -> findCoveringBundle table targetSize rest
    }
  };
  unionCollapsedImports :: ImportBundleTable -> [] Int -> [] Int -> IntSet;
  unionCollapsedImports table rawImps bids = let {
    addBundle acc bid = case lookupBundleEntry table bid of {
      Just entry -> IS.union acc (bundleImportIds entry);
      Nothing -> acc
    }
  } in L.foldlStrict addBundle (IS.fromList rawImps) bids;
  collapseCollapsedSet :: Set XName -> ImportBundleTable -> (,) (Set XName) ImportBundleTable;
  collapseCollapsedSet raw table =
    case partitionCollapsed table (S.toList raw) of {
      (,,) _ [] [] -> (,) raw table;
      (,,) _ [_] [] -> (,) raw table;
      (,,) _ [] [_] -> (,) raw table;
      (,,) locals rawImps bids -> let {
        allImps = unionCollapsedImports table rawImps bids;
        localSet = S.fromList O.compareName locals
      } in case findCoveringBundle table (IS.size allImps) bids of {
        Just bid -> (,) (S.insert O.compareName (bundleXName table bid) localSet) table;
        Nothing -> case internBundleIntSet allImps table of {
          (,) bname nextTable -> (,) (S.insert O.compareName bname localSet) nextTable
        }
      }
    };
  collapseCollapsedSetPure :: Set XName -> ImportBundleTable -> Set XName;
  collapseCollapsedSetPure raw table =
    case partitionCollapsed table (S.toList raw) of {
      (,,) _ [] [] -> raw;
      (,,) _ [_] [] -> raw;
      (,,) _ [] [_] -> raw;
      (,,) locals rawImps bids -> let {
        allImps = unionCollapsedImports table rawImps bids;
        localSet = S.fromList O.compareName locals
      } in case findCoveringBundle table (IS.size allImps) bids of {
        Just bid -> S.insert O.compareName (bundleXName table bid) localSet;
        Nothing -> case lookupBundleByIntSet allImps table of {
          Just bname -> S.insert O.compareName bname localSet;
          Nothing -> raw
        }
      }
    };
  registerChildBundle :: Int -> Int -> ImportBundleTable -> Either String ((,) Int ImportBundleTable);
  registerChildBundle parentBid childBid table = case table of {
    ImportBundleTable rootId count names staticIds indices byName nextId byKey byId ->
      case (,) (IM.lookup parentBid byId) (IM.lookup childBid byId) of {
        (,) (Just (ImportBundle pid pids pimps pslots cslots crev)) (Just (ImportBundle _ cids _ _ _ _)) ->
          case IM.lookup childBid cslots of {
            Just slot -> Right ((,) slot table);
            Nothing ->
              if IS.isSubsetOf cids pids then let {
                slot = L.length pimps + IM.size cslots;
                updated = ImportBundle pid pids pimps pslots (IM.insert childBid slot cslots) ((:) childBid crev);
                nextTable = ImportBundleTable rootId count names staticIds indices byName nextId byKey (IM.insert parentBid updated byId)
              } in seq nextTable (Right ((,) slot nextTable))
              else Left "LLVM import bundle child is not a subset of parent"
          };
        _ -> Left "LLVM missing import bundle entry for child registration"
      }
  };
  -- Since synthetic bundle and root-pool identities are strictly above every
  -- AST identity and compareName orders by nameId, any active bundle in scope
  -- is always the rightmost (maximum) key in the Map.
  maxScopeEntry :: forall v. Map XName v -> Maybe ((,) XName v);
  maxScopeEntry tree = case tree of {
    MapEmpty -> Nothing;
    MapNode _ k v _ r -> case r of {
      MapEmpty -> Just ((,) k v);
      _ -> maxScopeEntry r
    }
  };
  data FunctionScope = FunctionScope (Map XName A.WorkerFunction)
    (Map XName (Maybe (Set XName))) (Maybe WorkerEscapes)
    | PaddedWorkerScope (IntMap Int) FunctionScope
    | StaticImportScope ImportBundleTable FunctionScope;
  workerPadding :: Output -> Int -> Int;
  workerPadding (Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) key = scopePadding scope key;
  scopePadding :: FunctionScope -> Int -> Int;
  scopePadding scope key = case scope of {
    PaddedWorkerScope sizes _ -> IM.findWithDefault 0 key sizes;
    StaticImportScope _ inner -> scopePadding inner key;
    _ -> 0
  };
  withWorkerPadding :: IntMap Int -> Output -> Output;
  withWorkerPadding sizes (Output a b c d e f scope h i j k l m n o p q r s t u v w) =
    Output a b c d e f (PaddedWorkerScope sizes scope) h i j k l m n o p q r s t u v w;
  staticImportNames :: Output -> Set XName;
  staticImportNames (Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) = scopeImportNames scope;
  scopeImportNames :: FunctionScope -> Set XName;
  scopeImportNames scope = case scope of {
    StaticImportScope table _ -> bundleStaticNames table;
    PaddedWorkerScope _ inner -> scopeImportNames inner;
    _ -> S.empty
  };
  importBundleTable :: Output -> Maybe ImportBundleTable;
  importBundleTable (Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) = scopeBundleTable scope;
  scopeBundleTable :: FunctionScope -> Maybe ImportBundleTable;
  scopeBundleTable scope = case scope of {
    StaticImportScope table _ -> Just table;
    PaddedWorkerScope _ inner -> scopeBundleTable inner;
    _ -> Nothing
  };
  withBundleTable :: ImportBundleTable -> Output -> Output;
  withBundleTable table (Output a b c d e f scope h i j k l m n o p q r s t u v w) =
    Output a b c d e f (replaceBundleTable table scope) h i j k l m n o p q r s t u v w;
  replaceBundleTable :: ImportBundleTable -> FunctionScope -> FunctionScope;
  replaceBundleTable table scope = case scope of {
    StaticImportScope _ inner -> StaticImportScope table inner;
    PaddedWorkerScope sizes inner -> PaddedWorkerScope sizes (replaceBundleTable table inner);
    other -> other
  };
  lambdaTableOf :: FunctionScope -> Map XName (Maybe (Set XName));
  lambdaTableOf scope = case scope of {
    FunctionScope _ names _ -> names;
    PaddedWorkerScope _ inner -> lambdaTableOf inner;
    StaticImportScope _ inner -> lambdaTableOf inner
  };
  neededRaw :: Output -> XErased -> Set XName;
  neededRaw state expression = A.needed (functions state) expression;
  neededNamesM :: XErased -> Build (Set XName);
  neededNamesM expression = do {
    state <- get;
    case importBundleTable state of {
      Nothing -> cgPure (A.needed (functions state) expression);
      Just table -> let {
        raw = A.needed (functions state) expression
      } in case collapseCollapsedSet raw table of {
        (,) collapsed nextTable -> do {
          put (withBundleTable nextTable state);
          cgPure collapsed
        }
      }
    }
  };
  callbackNamesM :: XName -> XErased -> Build ([] XName);
  callbackNamesM binder body = do {
    state <- get;
    case importBundleTable state of {
      Nothing -> cgPure (callbackNames state binder body);
      Just table -> let {
        lamTable = case state of { Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ -> lambdaTableOf scope };
        raw = A.lambdaNeeded (functions state) lamTable binder body
      } in case collapseCollapsedSet raw table of {
        (,) collapsed nextTable -> do {
          put (withBundleTable nextTable state);
          cgPure (S.toList collapsed)
        }
      }
    }
  };
  ensureChildBundleSlot :: Int -> Int -> Build Int;
  ensureChildBundleSlot parentBid childBid = do {
    state <- get;
    case importBundleTable state of {
      Nothing -> failure "LLVM missing import bundle table";
      Just table -> case registerChildBundle parentBid childBid table of {
        Left err -> failure err;
        Right ((,) slot nextTable) -> do {
          put (withBundleTable nextTable state);
          cgPure slot
        }
      }
    }
  };
  data CaseDispatch = SingleCase | HeapCases | ImmediateCases | BinaryCase Int Int;
  data ConstructorLayout = ConstructorLayout (Map String ((,) Int Int)) (Map Int ((,,) Int Int CaseDispatch));
  data CaptureSnapshots = CaptureSnapshots Int ([] ((,,) Int Int Int));
  data CaptureUses = CaptureUses Bool IntSet (Maybe Int) CaptureSnapshots;
  data FunctionInstructions = FunctionInstructions Int ([] String) Policy.Facts CaptureUses;
  emptyInstructions name = FunctionInstructions 0 [] (Policy.empty name) (CaptureUses False IS.empty Nothing (CaptureSnapshots 0 []));
  instructionFacts state = case functionInstructions state of { FunctionInstructions _ _ facts _ -> facts };
  markInstruction update = modify (\state -> case functionInstructions state of {
    FunctionInstructions slot lines facts forwarded -> let { next = update facts } in
      seq next (withInstructions (FunctionInstructions slot lines next forwarded) state)
  });
  captureUses state = case functionInstructions state of { FunctionInstructions _ _ _ uses -> uses };
  forwardedFrame state = case captureUses state of { CaptureUses forwarded _ _ _ -> forwarded };
  updateFrame action = modify (\state -> case functionInstructions state of {
    FunctionInstructions n lines facts (CaptureUses forwarded slots clear snapshots) ->
      withInstructions (FunctionInstructions n lines facts (action forwarded slots clear snapshots)) state
  });
  useIncomingFrame :: Build String;
  useIncomingFrame = do {
    updateFrame (\_ slots clear snaps -> CaptureUses True slots clear snaps);
    cgPure "%env"
  };
  clearIncomingFrame width = updateFrame (\forwarded slots _ snaps -> CaptureUses forwarded slots (Just width) snaps);
  frameRegister slot = "%c." ++ showInt slot;
  readFrameSlot key = modify (\state -> case functionInstructions state of {
    FunctionInstructions n lines facts (CaptureUses forwarded slots clear snaps) ->
      if IS.member key slots then state else let { next = Policy.instruction (Policy.instruction facts) } in
      seq next (withInstructions (FunctionInstructions n lines next
        (CaptureUses forwarded (IS.insert key slots) clear snaps)) state)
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
                                                                                                                                                                                                                              XName) (Map XName R.ResultInfo) (Map XName V.ProducerPlan) (Map ([] String) String);
  callbacks :: Output -> Map ([] String) String;
  callbacks (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f22;
  withCallbacks :: Map ([] String) String -> Output -> Output;
  withCallbacks value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 value;
  producerPlans :: Output -> Map XName V.ProducerPlan;
  producerPlans (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f21;
  resultPlans :: Output -> Map XName R.ResultInfo;
  resultPlans (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f20;
  serial :: Output -> Int;
  serial (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f0;
  withSerial :: Int -> Output -> Output;
  withSerial value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    seq value (Output value f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22);
  instructions :: Output -> [] String;
  instructions state = case functionInstructions state of { FunctionInstructions _ lines _ _ -> lines };
  functionInstructions :: Output -> FunctionInstructions;
  functionInstructions (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f1;
  withInstructions :: FunctionInstructions -> Output -> Output;
  withInstructions value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 value f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  block :: Output -> String;
  block (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f2;
  withBlock :: String -> Output -> Output;
  withBlock value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 value f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  definitions :: Output -> [] String;
  definitions (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f3;
  withDefinitions :: [] String -> Output -> Output;
  withDefinitions value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 value f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  constants :: Output -> [] String;
  constants (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f4;
  withConstants :: [] String -> Output -> Output;
  withConstants value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 value f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  constructors :: Output -> Map String ((,) Int Int);
  constructors state = case constructorLayout state of { ConstructorLayout tags _ -> tags };
  caseDispatches :: Output -> Map Int ((,,) Int Int CaseDispatch);
  caseDispatches state = case constructorLayout state of { ConstructorLayout _ plans -> plans };
  constructorLayout :: Output -> ConstructorLayout;
  constructorLayout (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f5;
  withConstructors :: Map String ((,) Int Int) -> Output -> Output;
  withConstructors value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 (ConstructorLayout value M.empty) f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  functions :: Output -> Map XName A.WorkerFunction;
  functions (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = functionMap f6;
  functionMap :: FunctionScope -> Map XName A.WorkerFunction;
  functionMap (FunctionScope fs _ _) = fs;
  functionMap (PaddedWorkerScope _ scope) = functionMap scope;
  functionMap (StaticImportScope _ scope) = functionMap scope;
  largeWorkerModule state = M.size (functions state) > 128;
  withFunctions :: Map XName A.WorkerFunction -> Output -> Output;
  withFunctions value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 (replaceFunctionMap value f6) f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  replaceFunctionMap :: Map XName A.WorkerFunction -> FunctionScope -> FunctionScope;
  replaceFunctionMap value (FunctionScope _ names _) = FunctionScope value names Nothing;
  replaceFunctionMap value (PaddedWorkerScope sizes scope) = PaddedWorkerScope sizes (replaceFunctionMap value scope);
  replaceFunctionMap value (StaticImportScope table scope) =
    StaticImportScope table (replaceFunctionMap value scope);
  workerEscapeIndex :: Output -> Maybe WorkerEscapes;
  workerEscapeIndex (Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) = escapeIndex scope;
  escapeIndex :: FunctionScope -> Maybe WorkerEscapes;
  escapeIndex (FunctionScope _ _ index) = index;
  escapeIndex (PaddedWorkerScope _ scope) = escapeIndex scope;
  escapeIndex (StaticImportScope _ scope) = escapeIndex scope;
  callbackNames :: Output -> XName -> XErased -> [] XName;
  callbackNames (Output _ _ _ _ _ _ scope _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _) binder body =
    scopeNames Nothing scope binder body;
  scopeNames :: Maybe ImportBundleTable -> FunctionScope -> XName -> XErased -> [] XName;
  scopeNames staticTable (FunctionScope fs names _) binder body = case staticTable of {
    Nothing -> S.toList (A.lambdaNeeded fs names binder body);
    Just table -> S.toList (collapseCollapsedSetPure (A.lambdaNeeded fs names binder body) table)
  };
  scopeNames staticTable (PaddedWorkerScope _ scope) binder body = scopeNames staticTable scope binder body;
  scopeNames _ (StaticImportScope table scope) binder body =
    scopeNames (Just table) scope binder body;

  workers :: Output -> Set String;
  workers (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f7;
  withWorkers :: Set String -> Output -> Output;
  withWorkers value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 value f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  wrappers :: Output -> Map XName String;
  wrappers (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f8;
  withWrappers :: Map XName String -> Output -> Output;
  withWrappers value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 value f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  numericKernels :: Output -> Set XName;
  numericKernels (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    f9;
  withNumericKernels :: Set XName -> Output -> Output;
  withNumericKernels value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 value f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  kernelWorkers :: Output -> Set ((,) XName ([] NativeMode));
  kernelWorkers (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    f10;
  withKernelWorkers :: Set ((,) XName ([] NativeMode)) -> Output -> Output;
  withKernelWorkers value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 value f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  collectingKernels :: Output -> Set XName;
  collectingKernels (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    f11;
  withCollectingKernels :: Set XName -> Output -> Output;
  withCollectingKernels value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 value f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  kernelEntries :: Output -> Map XName String;
  kernelEntries (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    f12;
  withKernelEntries :: Map XName String -> Output -> Output;
  withKernelEntries value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 value f13 f14 f15 f16 f17 f18 f19 f20 f21 f22;
  inlinePrimitives :: Output -> Bool;
  inlinePrimitives (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    f13;
  withInlinePrimitives :: Bool -> Output -> Output;
  withInlinePrimitives value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 value f14 f15 f16 f17 f18 f19 f20 f21 f22;
  scalarRanges :: Output -> Map String ((,) Int Int);
  scalarRanges (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f14;
  withScalarRanges :: Map String ((,) Int Int) -> Output -> Output;
  withScalarRanges value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 value f15 f16 f17 f18 f19 f20 f21 f22;
  arrayViews :: Output -> Map String ((,) String String);
  arrayViews (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f15;
  withArrayViews :: Map String ((,) String String) -> Output -> Output;
  withArrayViews value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 value f16 f17 f18 f19 f20 f21 f22;
  unboxedDoubles :: Output -> Map String String;
  unboxedDoubles (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    f16;
  withUnboxedDoubles :: Map String String -> Output -> Output;
  withUnboxedDoubles value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 value f17 f18 f19 f20 f21 f22;
  forcedValues :: Output -> Map String String;
  forcedValues (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f17;
  withForcedValues :: Map String String -> Output -> Output;
  withForcedValues value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 value f18 f19 f20 f21 f22;
  constructorFacts :: Output -> Map String ([] Bool);
  constructorFacts (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    f18;
  stateWorkers :: Output -> Set XName;
  stateWorkers (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) = f19;
  withStateWorkers :: Set XName -> Output -> Output;
  withStateWorkers value (Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20 f21 f22) =
    Output f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 value f20 f21 f22;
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
  operand binding = case binding of { CGFrameCapture value _ _ -> value; CGBinding value _ -> value; CGWorkerArgument value _ -> value; CGSlot _ _ -> panic "LLVM slot operand must be loaded" };
  evaluated :: CGBinding -> Bool;
  evaluated binding = case binding of { CGFrameCapture _ _ _ -> False; CGBinding _ forced -> forced; CGWorkerArgument _ forced -> forced; CGSlot _ forced -> forced };
  fresh :: String -> Build String;
  fresh prefix =
    do {
      n <- gets serial;
      modify (withSerial (L.advanceIdentity n 1));
      cgPure (prefix ++ showInt n)
    };
  emit :: String -> Build ();
  emit line = modify (\state -> case functionInstructions state of {
    FunctionInstructions next lines facts forwarded -> let { updated = Policy.instruction facts } in
      seq updated (withInstructions (FunctionInstructions next ((:) line lines) updated forwarded) state)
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
      FunctionInstructions slot lines facts forwarded -> let {
        updated = Policy.instruction facts;
        register = "%" ++ showInt slot;
        line = "  " ++ register ++ " = " ++ expression;
        next = L.advanceIdentity slot 1;
        -- Keep module symbols stable when an instruction switches to a local slot.
        after = withSerial (L.advanceIdentity (serial state) 1)
          (withInstructions (FunctionInstructions next ((:) line lines) updated forwarded) state)
      } in seq updated (seq next (seq after (Right ((,) register after))))
    });
  call :: String -> [] String -> Build String;
  call name arguments = callTyped "ptr" name arguments;
  callTyped :: String -> String -> [] String -> Build String;
  callTyped ty name arguments = do {
    if eqString ty "ptr" then markInstruction (Policy.pointerCall name) else cgPure ();
    result ("call " ++ (ty ++ (" " ++ (name ++ ("(" ++ (L.intercalate ", " arguments ++ ")"))))))
  };
  pointer :: String -> String;
  pointer value = ("ptr " ++ value);
  number :: Int -> String;
  number value = ("i64 " ++ showInt value);
  immediate :: Int -> String;
  immediate value = ("inttoptr (i64 " ++ (showInt value ++ " to ptr)"));
  -- Environments use exact layouts shared by their producer and callback.
  -- Loading or storing a known slot does not evaluate its lazy field pointer.
  environmentSlot :: String -> Int -> Build String;
  environmentSlot env index =
    do {
      result ("getelementptr i8, ptr " ++ (env ++ (", i64 " ++ showInt (8 + (8 * index)))))
    };
  loadEnvironment :: String -> Int -> Build String;
  loadEnvironment env index =
    do {
      address <- environmentSlot env index;
      result ("load ptr, ptr " ++ (address ++ ", align 8, !tbaa !3"))
    };
  storeEnvironment :: String -> Int -> String -> Build ();
  storeEnvironment env index value =
    do {
      address <- environmentSlot env index;
      emit ("  store ptr " ++ (value ++ (", ptr " ++ (address ++ ", align 8, !tbaa !3"))))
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
  definitionBody :: String -> [] String -> Build () -> Build ();
  definitionBody name args body = definitionBodyTyped "ptr" name args body;
  definitionBodyTyped :: String -> String -> [] String -> Build () -> Build ();
  definitionBodyTyped = definitionBodyWithPolicy False;
  definitionBodyWithPolicy :: Bool -> String -> String -> [] String -> Build () -> Build ();
  definitionBodyWithPolicy keepWorker ty name args body =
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
      code <- gets (\state -> L.reverse (instructions state));
      facts <- gets instructionFacts;
      captures <- gets captureUses;
      collectors <- gets collectingKernels;
      let {
        collectingWorker =
          L.any (\n -> eqString (showInt (O.nameId n)) (symbolIdentity name)) (S.toList collectors)
      };
      let {
        attributes = Policy.attributes (largeWorkerModule saved) keepWorker collectingWorker name facts;
        -- An optnone closure must execute even a pure worker that never returns.
        -- LLVM lowers sideeffect without a runtime call, while retaining the
        -- observable transfer during interprocedural optimization and codegen.
        workerCode = if startsWith "@mlf.worker." name
          then (:) "  call void @llvm.sideeffect()" code else code
      };
      let {
        text =
          L.unlines
            (L.append
               (args2
                  ("define private " ++ (ty ++ (" " ++
                   (name ++ ("(" ++ (L.intercalate ", " args ++ (")" ++ (attributes ++ " {"))))))))
                  "entry:")
               (L.append (framePrologue captures) (L.snoc workerCode "}")))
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
  definitionWithEnvelope :: String -> [] String -> (Output -> String -> (,) ([] String) ([] String)) -> Build String -> Build ();
  definitionWithEnvelope name args envelope body =
    do {
      saved <- get;
      modify
        (\state ->
           withInstructions (emptyInstructions name)
             (withBlock "entry"
                (withScalarRanges M.empty
                   (withArrayViews M.empty
                      (withUnboxedDoubles M.empty (withForcedValues M.empty state))))));
      resultVal <- body;
      finalState <- get;
      let {
        code = L.reverse (instructions finalState);
        wrapped = envelope finalState resultVal;
        prologue = L.fst wrapped;
        epilogue = L.snd wrapped;
        text =
          L.unlines
            (L.concat [args2 ("define private ptr " ++ (name ++ ("(" ++ (L.intercalate ", " args ++ ") {")))) "entry:",
              prologue, code, epilogue, ["}"]])
      };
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
      modify
        (\state ->
           withScalarRanges (scalarRanges before)
             (withArrayViews (arrayViews before)
                (withUnboxedDoubles (unboxedDoubles before)
                   (withForcedValues (forcedValues before) state))));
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
  loadAt :: String -> String -> Int -> Build String;
  loadAt ty value offset =
    do {
      address <- result ("getelementptr i8, ptr " ++ (value ++ (", i64 " ++ showInt offset)));
      result ("load " ++ (ty ++ (", ptr " ++ (address ++ ", align 8, !tbaa !3"))))
    };
  arrayView :: String -> Build ((,) String String);
  arrayView array =
    do {
      known <- gets (\state -> M.lookup compareString array (arrayViews state));
      case known of {
        Just view -> cgPure view;
        Nothing ->
          do {
            len <- loadAt "i64" array 8;
            cells <- loadAt "ptr" array 16;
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
  constructorTag :: String -> Build String;
  constructorTag value =
    do {
      bits <- result ("ptrtoint ptr " ++ (value ++ " to i64"));
      low <- result ("and i64 " ++ (bits ++ ", 7"));
      nullary <- result ("icmp eq i64 " ++ (low ++ ", 4"));
      choose "i64" nullary (result ("lshr i64 " ++ (bits ++ ", 3"))) (loadAt "i64" value 8)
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
      x <- loadAt "double" a 8;
      y <- loadAt "double" b 8;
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
  hexByte :: Int -> String;
  hexByte n = ("\\" ++ ((if (n < 16) then "0" else "") ++ hex n));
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
  stringConstant :: String -> Build ((,) String Int);
  stringConstant text =
    do {
      encoded <-
        liftBuild
          (L.traverseEither (\index -> utf8 (stringCodeAt text index))
             (L.range 0 (stringLength text - 1)));
      let {
        bytes = L.concat encoded
      };
      name <- fresh "@mlf.bytes.";
      let {
        textNext =
          (name ++
           (" = private unnamed_addr constant [" ++
            (showInt (L.length bytes + 1) ++
             (" x i8] c\"" ++
              (L.concatStrings (L.map hexByte (L.snoc bytes 0)) ++ "\", align 1")))))
      };
      modify (\state -> withConstants ((:) textNext (constants state)) state);
      cgPure ((,) name (L.length bytes))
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
  -- Record private allocation helpers alongside the module's worker definitions.
  callCompactAllocation :: String -> [] String -> Build String;
  callCompactAllocation symbol arguments = do {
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
        do {
          value <- callConstructor "@mlf.construct.wide" (args2 (number tag) (number (L.length fields)));
          L.mapM_
            (\entry ->
               case entry of {
                 (,) index field ->
                   do {
                     address <-
                       result
                         ("getelementptr i8, ptr " ++
                          (value ++ (", i64 " ++ showInt (24 + (8 * index)))));
                     emit
                       ("  store ptr " ++
                        (field ++ (", ptr " ++ (address ++ ", align 8, !tbaa !3"))))
                   }
               })
            (L.zip (L.range 0 (L.length fields - 1)) fields);
          cgPure value
        }
    }
}
