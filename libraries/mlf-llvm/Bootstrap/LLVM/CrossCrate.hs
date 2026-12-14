-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.CrossCrate
  (ImportDemandSummary(..), idsArity, idsStrictOrder,
   ImportedHofTemplate(..), ihtKey, ihtArity, ihtNodeCount,
   ihtStaticMask, ihtStaticPositions, ihtBody,
   CrossCrateStats(..), ccsSpecCount, ccsAddedNodes, ccsSkippedByBudget,
   maxTemplateNodes, maxStaticArgNodes, maxStaticArgCaptures,
   maxCrateAddedNodes, maxStaticParams, crateSpecCap, perTemplateCap,
   sanitizeImportDemandSummary, specializeCrossCrate) where {
  import MLF.Primitive;
  import Bootstrap.Types hiding (Core(..));
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.RuntimeIR as IR;
  import qualified Bootstrap.LLVM.Core as Core;

  -- Frozen cross-crate interfaces shared with Bootstrap.LLVM.Library and mlf-crates.
  -- Pure CoreExpr only: zero XTerm / Bootstrap.X.Check dependencies.
  data ImportDemandSummary = ImportDemandSummary Int ([] Int);

  idsArity :: ImportDemandSummary -> Int;
  idsArity (ImportDemandSummary arity _) = arity;

  idsStrictOrder :: ImportDemandSummary -> [] Int;
  idsStrictOrder (ImportDemandSummary _ order) = order;

  data ImportedHofTemplate =
    ImportedHofTemplate String Int Int IntSet IR.CoreExpr;

  ihtKey :: ImportedHofTemplate -> String;
  ihtKey (ImportedHofTemplate key _ _ _ _) = key;

  ihtArity :: ImportedHofTemplate -> Int;
  ihtArity (ImportedHofTemplate _ arity _ _ _) = arity;

  ihtNodeCount :: ImportedHofTemplate -> Int;
  ihtNodeCount (ImportedHofTemplate _ _ count _ _) = count;

  ihtStaticMask :: ImportedHofTemplate -> IntSet;
  ihtStaticMask (ImportedHofTemplate _ _ _ mask _) = mask;

  ihtStaticPositions :: ImportedHofTemplate -> [] Int;
  ihtStaticPositions (ImportedHofTemplate _ _ _ mask _) = IS.toAscList mask;

  ihtBody :: ImportedHofTemplate -> IR.CoreExpr;
  ihtBody (ImportedHofTemplate _ _ _ _ body) = body;

  data CrossCrateStats = CrossCrateStats Int Int Int;

  ccsSpecCount :: CrossCrateStats -> Int;
  ccsSpecCount (CrossCrateStats specs _ _) = specs;

  ccsAddedNodes :: CrossCrateStats -> Int;
  ccsAddedNodes (CrossCrateStats _ added _) = added;

  ccsSkippedByBudget :: CrossCrateStats -> Int;
  ccsSkippedByBudget (CrossCrateStats _ _ skipped) = skipped;

  maxTemplateNodes :: Int;
  maxTemplateNodes = 96;

  maxStaticArgNodes :: Int;
  maxStaticArgNodes = 48;

  maxStaticArgCaptures :: Int;
  maxStaticArgCaptures = 6;

  maxCrateAddedNodes :: Int;
  maxCrateAddedNodes = 4096;

  maxStaticParams :: Int;
  maxStaticParams = 2;

  crateSpecCap :: Int -> Int;
  crateSpecCap workerCount =
    L.min 64 (L.max 8 (quotInt (L.max 0 workerCount * 3) 100));

  perTemplateCap :: Int -> Int;
  perTemplateCap specCap =
    L.max 6 (quotInt specCap 4);

  -- Validate ImportDemandSummary fail-closed: arity must be > 0, and
  -- strict_order stops at the first invalid index (matching barrier semantics)
  -- while deduplicating repeated indices.
  sanitizeImportDemandSummary :: ImportDemandSummary -> Maybe ((,) Int ([] Int));
  sanitizeImportDemandSummary (ImportDemandSummary arity rawOrder) =
    if arity <= 0
    then Nothing
    else let {
      go seen rev remaining =
        case remaining of {
          [] -> L.reverse rev;
          (:) idx rest ->
            if idx < 0 || idx >= arity
            then L.reverse rev
            else if IS.member idx seen
                 then go seen rev rest
                 else go (IS.insert idx seen) ((:) idx rev) rest
        }
    } in Just ((,) arity (go IS.empty [] rawOrder));

  -- Peel at most `limit` leading CLam binders from a CoreExpr.
  peelLeadingLams :: Int -> IR.CoreExpr -> (,) ([] ((,) XName IR.RuntimeRep)) IR.CoreExpr;
  peelLeadingLams limit expr =
    let {
      go remaining rev current =
        if remaining <= 0
        then (,) (L.reverse rev) current
        else case current of {
          IR.CLam param rep inner ->
            go (remaining - 1) ((:) ((,) param rep) rev) inner;
          _ -> (,) (L.reverse rev) current
        }
    } in go limit [] expr;

  -- Count free occurrences of tracked param IDs in a template body (respecting shadowing).
  countTrackedUses :: IntSet -> IR.CoreExpr -> IntMap Int;
  countTrackedUses initialTargets root =
    let {
      dropIds ns targets =
        L.foldlStrict (\s n -> IS.delete (IR.xNameId n) s) targets ns;
      bump k counts = IM.insertWith (\a b -> a + b) k 1 counts;
      go targets counts expr =
        if IS.null targets
        then counts
        else case expr of {
          IR.CVar n ->
            let { nid = IR.xNameId n } in
            if IS.member nid targets then bump nid counts else counts;
          IR.CLam p _ body ->
            go (IS.delete (IR.xNameId p) targets) counts body;
          IR.CApp fn arg ->
            go targets (go targets counts fn) arg;
          IR.CLet n _ rhs body ->
            let { c1 = go targets counts rhs } in
            go (IS.delete (IR.xNameId n) targets) c1 body;
          IR.CLetRec defs body ->
            let {
              innerTargets = dropIds (L.map (\((,,) n _ _) -> n) defs) targets;
              c1 = L.foldlStrict (\acc ((,,) _ _ rhs) -> go innerTargets acc rhs) counts defs
            } in go innerTargets c1 body;
          IR.CJoin _ j ps rhs body ->
            let {
              rhsTargets = dropIds (L.map L.snd ps) targets;
              c1 = go rhsTargets counts rhs
            } in go (IS.delete (IR.xNameId j) targets) c1 body;
          IR.CJoinRec _ defs body ->
            let {
              baseTargets = dropIds (L.map (\((,,) j _ _) -> j) defs) targets;
              c1 = L.foldlStrict (\acc ((,,) _ ps rhs) -> go (dropIds (L.map L.snd ps) baseTargets) acc rhs) counts defs
            } in go baseTargets c1 body;
          IR.CJump _ args ->
            L.foldlStrict (go targets) counts args;
          IR.CCase scrut mb _ alts ->
            let {
              c1 = go targets counts scrut;
              baseTargets =
                case mb of {
                  Nothing -> targets;
                  Just n -> IS.delete (IR.xNameId n) targets
                }
            } in L.foldlStrict
              (\acc (IR.CoreAlt pat armBody) ->
                 go (dropIds (IR.patternNames pat) baseTargets) acc armBody)
              c1
              alts;
          _ -> counts
        }
    } in go initialTargets IM.empty root;

  -- Statically detect whether a validated template contains a tail-recursive
  -- CLetRec group (all recursive calls in tail position, contifiable to CJoinRec).
  -- Distinguishes folds/searches (foldlStrict, any, all, find, lookup) from
  -- non-tail list constructors (map, filter, foldr, zipWith).
  isTailRecGroup :: [] ((,,) XName IR.RuntimeRep IR.CoreExpr) -> Bool;
  isTailRecGroup defs =
    if L.null defs
    then False
    else let {
      dropIds ns ids = L.foldlStrict (\s n -> IS.delete (IR.xNameId n) s) ids ns;
      arities =
        IM.fromList
          (L.map
             (\((,,) n _ rhs) -> (,) (IR.xNameId n) (L.length (L.fst (IR.lambdasWithRep rhs))))
             defs);
      recIds = IM.keysSet arities;
      noRefs ids expr =
        if IS.null ids
        then True
        else case expr of {
          IR.CVar n -> L.not (IS.member (IR.xNameId n) ids);
          IR.CLam p _ b -> noRefs (IS.delete (IR.xNameId p) ids) b;
          IR.CApp fn arg -> noRefs ids fn && noRefs ids arg;
          IR.CLet n _ r b -> noRefs ids r && noRefs (IS.delete (IR.xNameId n) ids) b;
          IR.CLetRec innerDefs b ->
            let { innerIds = dropIds (L.map (\((,,) n _ _) -> n) innerDefs) ids } in
            L.all (\((,,) _ _ r) -> noRefs innerIds r) innerDefs && noRefs innerIds b;
          IR.CJoin _ j ps r b ->
            noRefs (dropIds (L.map L.snd ps) ids) r && noRefs (IS.delete (IR.xNameId j) ids) b;
          IR.CJoinRec _ jDefs b ->
            let { baseIds = dropIds (L.map (\((,,) j _ _) -> j) jDefs) ids } in
            L.all (\((,,) _ ps r) -> noRefs (dropIds (L.map L.snd ps) baseIds) r) jDefs && noRefs baseIds b;
          IR.CJump _ args -> L.all (noRefs ids) args;
          IR.CCase scrut mb _ alts ->
            let {
              baseIds =
                case mb of {
                  Nothing -> ids;
                  Just n -> IS.delete (IR.xNameId n) ids
                }
            } in noRefs ids scrut
              && L.all (\(IR.CoreAlt pat armB) -> noRefs (dropIds (IR.patternNames pat) baseIds) armB) alts;
          _ -> True
        };
      checkTail ids expr =
        if IS.null ids
        then (,) False True
        else case expr of {
          IR.CVar n ->
            if IS.member (IR.xNameId n) ids then (,) True False else (,) False True;
          IR.CApp _ _ ->
            case IR.applications expr of {
              (,) fn args ->
                if L.not (L.all (noRefs ids) args)
                then (,) True False
                else case fn of {
                  IR.CVar fName ->
                    let { fid = IR.xNameId fName } in
                    if IS.member fid ids
                    then let { need = IM.findWithDefault 1 fid arities } in
                      (,) True (need >= 1 && L.length args >= need)
                    else (,) False True;
                  _ ->
                    if noRefs ids fn then (,) False True else (,) True False
                }
            };
          IR.CLet n _ r b ->
            if L.not (noRefs ids r)
            then (,) True False
            else checkTail (IS.delete (IR.xNameId n) ids) b;
          IR.CLetRec innerDefs b ->
            let { innerIds = dropIds (L.map (\((,,) n _ _) -> n) innerDefs) ids } in
            if L.not (L.all (\((,,) _ _ r) -> noRefs innerIds r) innerDefs)
            then (,) True False
            else checkTail innerIds b;
          IR.CCase scrut mb _ alts ->
            if L.not (noRefs ids scrut)
            then (,) True False
            else let {
              baseIds =
                case mb of {
                  Nothing -> ids;
                  Just n -> IS.delete (IR.xNameId n) ids
                };
              step ((,) anySeen allOk) (IR.CoreAlt pat armB) =
                if L.not allOk
                then (,) anySeen False
                else case checkTail (dropIds (IR.patternNames pat) baseIds) armB of {
                  (,) a1 ok1 -> (,) (anySeen || a1) (allOk && ok1)
                }
            } in L.foldlStrict step ((,) False True) alts;
          _ ->
            if noRefs ids expr then (,) False True else (,) True False
        };
      checkDef ((,,) _ _ rhs) =
        case IR.lambdasWithRep rhs of {
          (,) ps lamBody ->
            if L.null ps
            then (,) False False
            else checkTail recIds lamBody
        };
      combined =
        L.foldlStrict
          (\((,) anySeen allOk) def ->
             if L.not allOk
             then (,) anySeen False
             else case checkDef def of {
               (,) a1 ok1 -> (,) (anySeen || a1) (allOk && ok1)
             })
          ((,) False True)
          defs
    } in L.fst combined && L.snd combined;

  templateIsTailRec :: IR.CoreExpr -> Bool;
  templateIsTailRec expr =
    case expr of {
      IR.CLam _ _ b -> templateIsTailRec b;
      IR.CLet _ _ r b -> templateIsTailRec r || templateIsTailRec b;
      IR.CLetRec defs b -> isTailRecGroup defs || templateIsTailRec b;
      IR.CCase _ _ _ alts -> L.any (\(IR.CoreAlt _ armB) -> templateIsTailRec armB) alts;
      _ -> False
    };

  -- Validated imported HOF template after fail-closed defense-in-depth checks.
  -- Fields: key, arity, effectiveNodeCount, staticMask, paramUsesByPos, isTailRec, body.
  data ValidTemplate =
    ValidTemplate String Int Int IntSet (IntMap Int) Bool IR.CoreExpr;

  vtKey :: ValidTemplate -> String;
  vtKey (ValidTemplate key _ _ _ _ _ _) = key;

  vtArity :: ValidTemplate -> Int;
  vtArity (ValidTemplate _ arity _ _ _ _ _) = arity;

  vtNodeCount :: ValidTemplate -> Int;
  vtNodeCount (ValidTemplate _ _ count _ _ _ _) = count;

  vtMask :: ValidTemplate -> IntSet;
  vtMask (ValidTemplate _ _ _ mask _ _ _) = mask;

  vtParamUses :: ValidTemplate -> IntMap Int;
  vtParamUses (ValidTemplate _ _ _ _ uses _ _) = uses;

  vtIsTailRec :: ValidTemplate -> Bool;
  vtIsTailRec (ValidTemplate _ _ _ _ _ isTail _) = isTail;

  vtBody :: ValidTemplate -> IR.CoreExpr;
  vtBody (ValidTemplate _ _ _ _ _ _ body) = body;

  validateTemplate :: ImportedHofTemplate -> Maybe ValidTemplate;
  validateTemplate (ImportedHofTemplate key arity claimedNodes mask body) =
    let {
      maskList = IS.toAscList mask;
      maskCount = L.length maskList;
      remBudget = IR.remainingSize maxTemplateNodes body;
      actualNodes = maxTemplateNodes - remBudget;
      effNodes = L.max claimedNodes actualNodes;
      maxMaskIdx = L.foldlStrict L.max (0 - 1) maskList
    } in
    if arity < 1
      || claimedNodes < 0
      || claimedNodes > maxTemplateNodes
      || remBudget < 0
      || maskCount < 1
      || maskCount > maxStaticParams
      || L.not (L.all (\idx -> idx >= 0 && idx < arity) maskList)
      || L.not (S.null (IR.free body))
      || IR.hasJoin body
    then Nothing
    else case peelLeadingLams arity body of {
      (,) peeledParams innerBody ->
        if L.length peeledParams <= maxMaskIdx
        then Nothing
        else let {
          indexedParams = L.zip (L.range 0 (L.length peeledParams - 1)) peeledParams;
          trackedStatic =
            L.filter (\((,) idx _) -> IS.member idx mask) indexedParams;
          trackedIds =
            IS.fromList (L.map (\((,) _ ((,) p _)) -> IR.xNameId p) trackedStatic);
          rawCounts = countTrackedUses trackedIds innerBody;
          usesByPos =
            IM.fromList
              (L.map
                 (\((,) idx ((,) p _)) ->
                    (,) idx (IM.findWithDefault 0 (IR.xNameId p) rawCounts))
                 trackedStatic);
          isTail = templateIsTailRec innerBody
        } in Just (ValidTemplate key arity effNodes mask usesByPos isTail body)
    };

  -- Lexical tracking for local WHNF functions, true local captures, and capture-avoidance generations.
  data LocalWhnf
    = LocalInlineAtom IR.CoreExpr
    | LocalInlineLam IR.CoreExpr Int IntSet Int
    | LocalWhnfOpaque;

  -- Fields: shadowed, gen, shadowGen, localWhnf, localBound, insideFn, inLoop.
  data ScanEnv =
    ScanEnv IntSet Int (IntMap Int) (IntMap LocalWhnf) IntSet Bool Bool;

  emptyScanEnv :: ScanEnv;
  emptyScanEnv = ScanEnv IS.empty 0 IM.empty IM.empty IS.empty False False;

  bindOpaqueNames :: [] XName -> ScanEnv -> ScanEnv;
  bindOpaqueNames names (ScanEnv shadowed gen shadowGen localWhnf localBound insideFn inLoop) =
    let {
      step ((,,,,) sh g sg lw lb) n =
        let {
          nid = IR.xNameId n;
          g1 = g + 1;
          sh1 = IS.insert nid sh;
          sg1 = IM.insert nid g1 sg;
          lw1 = IM.delete nid lw;
          lb1 = IS.insert nid lb
        } in seq g1 (seq sh1 (seq sg1 (seq lw1 (seq lb1 ((,,,,) sh1 g1 sg1 lw1 lb1)))))
    } in case L.foldlStrict step ((,,,,) shadowed gen shadowGen localWhnf localBound) names of {
      (,,,,) sh' g' sg' lw' lb' -> ScanEnv sh' g' sg' lw' lb' insideFn inLoop
    };

  bindLamParam :: XName -> ScanEnv -> ScanEnv;
  bindLamParam p (ScanEnv shadowed gen shadowGen localWhnf localBound _ inLoop) =
    let {
      nid = IR.xNameId p;
      g1 = gen + 1;
      sh1 = IS.insert nid shadowed;
      sg1 = IM.insert nid g1 shadowGen;
      lw1 = IM.delete nid localWhnf;
      lb1 = IS.insert nid localBound
    } in seq g1 (seq sh1 (seq sg1 (seq lw1 (seq lb1 (ScanEnv sh1 g1 sg1 lw1 lb1 True inLoop)))));

  bindLetName :: IntMap ImportDemandSummary -> XName -> IR.CoreExpr -> ScanEnv -> ScanEnv;
  bindLetName importDemands name rhs (ScanEnv shadowed gen shadowGen localWhnf localBound insideFn inLoop) =
    let {
      nid = IR.xNameId name;
      g1 = gen + 1;
      sh1 = IS.insert nid shadowed;
      sg1 = IM.insert nid g1 shadowGen;
      lb1 = if insideFn then IS.insert nid localBound else localBound;
      lw1 =
        case rhs of {
          IR.CPrim _ -> IM.insert nid (LocalInlineAtom rhs) localWhnf;
          IR.CCon _ -> IM.insert nid (LocalInlineAtom rhs) localWhnf;
          IR.CLam _ _ _ ->
            let {
              remBudget = IR.remainingSize maxStaticArgNodes rhs;
              fvs = Core.freeCoreIds IS.empty IS.empty rhs;
              localCaps = IS.intersection fvs localBound
            } in
            if remBudget >= 0 && IS.size localCaps <= maxStaticArgCaptures && L.not (IR.hasJoin rhs)
            then IM.insert nid (LocalInlineLam rhs (maxStaticArgNodes - remBudget) fvs gen) localWhnf
            else IM.insert nid LocalWhnfOpaque localWhnf;
          IR.CVar v ->
            let { vid = IR.xNameId v } in
            if IS.member vid shadowed
            then case IM.lookup vid localWhnf of {
              Just (LocalInlineAtom atom) -> IM.insert nid (LocalInlineAtom atom) localWhnf;
              Just LocalWhnfOpaque -> IM.insert nid LocalWhnfOpaque localWhnf;
              Just (LocalInlineLam lamExpr lamNodes fvs defGen) ->
                if L.all (\fv -> IM.findWithDefault 0 fv shadowGen <= defGen) (IS.toList fvs)
                then IM.insert nid (LocalInlineLam lamExpr lamNodes fvs defGen) localWhnf
                else IM.insert nid LocalWhnfOpaque localWhnf;
              Nothing -> IM.delete nid localWhnf
            }
            else case IM.lookup vid importDemands of {
              Just summary ->
                if idsArity summary >= 1
                then IM.insert nid LocalWhnfOpaque localWhnf
                else IM.delete nid localWhnf;
              Nothing -> IM.delete nid localWhnf
            };
          _ -> IM.delete nid localWhnf
        }
    } in seq g1 (seq sh1 (seq sg1 (seq lw1 (seq lb1 (ScanEnv sh1 g1 sg1 lw1 lb1 insideFn inLoop)))));

  bindLetRecNames :: [] ((,,) XName IR.RuntimeRep IR.CoreExpr) -> ScanEnv -> ScanEnv;
  bindLetRecNames defs (ScanEnv shadowed gen shadowGen localWhnf localBound insideFn inLoop) =
    let {
      step ((,,,,) sh g sg lw lb) ((,,) n _ rhs) =
        let {
          nid = IR.xNameId n;
          g1 = g + 1;
          sh1 = IS.insert nid sh;
          sg1 = IM.insert nid g1 sg;
          lb1 = if insideFn then IS.insert nid lb else lb;
          lw1 =
            case rhs of {
              IR.CLam _ _ _ -> IM.insert nid LocalWhnfOpaque lw;
              IR.CPrim _ -> IM.insert nid LocalWhnfOpaque lw;
              IR.CCon _ -> IM.insert nid LocalWhnfOpaque lw;
              _ -> IM.delete nid lw
            }
        } in seq g1 (seq sh1 (seq sg1 (seq lw1 (seq lb1 ((,,,,) sh1 g1 sg1 lw1 lb1)))))
    } in case L.foldlStrict step ((,,,,) shadowed gen shadowGen localWhnf localBound) defs of {
      (,,,,) sh' g' sg' lw' lb' -> ScanEnv sh' g' sg' lw' lb' insideFn inLoop
    };

  withInLoop :: Bool -> ScanEnv -> ScanEnv;
  withInLoop flag (ScanEnv shadowed gen shadowGen localWhnf localBound insideFn _) =
    ScanEnv shadowed gen shadowGen localWhnf localBound insideFn flag;

  -- Admissible WHNF static argument classification.
  data StaticArg
    = StaticAtom IR.CoreExpr
    | StaticInlineLam (Maybe XName) IR.CoreExpr Int
    | StaticOpaqueVar XName;

  classifyStaticArg :: ScanEnv -> IntMap ImportDemandSummary -> IR.CoreExpr -> Maybe StaticArg;
  classifyStaticArg (ScanEnv shadowed _ shadowGen localWhnf localBound _ _) importDemands arg =
    case arg of {
      IR.CPrim _ -> Just (StaticAtom arg);
      IR.CCon _ -> Just (StaticAtom arg);
      IR.CLam _ _ _ ->
        let {
          remBudget = IR.remainingSize maxStaticArgNodes arg;
          fvs = Core.freeCoreIds IS.empty IS.empty arg;
          localCaps = IS.intersection fvs localBound
        } in
        if remBudget >= 0 && IS.size localCaps <= maxStaticArgCaptures && L.not (IR.hasJoin arg)
        then Just (StaticInlineLam Nothing arg (maxStaticArgNodes - remBudget))
        else Nothing;
      IR.CVar v ->
        let { vid = IR.xNameId v } in
        if IS.member vid shadowed
        then case IM.lookup vid localWhnf of {
          Just (LocalInlineAtom atom) -> Just (StaticAtom atom);
          Just (LocalInlineLam lamExpr lamNodes fvs defGen) ->
            let {
              captureSafe =
                L.all (\fv -> IM.findWithDefault 0 fv shadowGen <= defGen) (IS.toList fvs)
            } in
            if captureSafe
            then Just (StaticInlineLam (Just v) lamExpr lamNodes)
            else Just (StaticOpaqueVar v);
          Just LocalWhnfOpaque -> Just (StaticOpaqueVar v);
          Nothing -> Nothing
        }
        else case IM.lookup vid importDemands of {
          Just summary ->
            if idsArity summary >= 1
            then Just (StaticOpaqueVar v)
            else Nothing;
          Nothing -> Nothing
        };
      _ -> Nothing
    };

  hasInlineLam :: IntMap StaticArg -> Bool;
  hasInlineLam matched =
    L.any
      (\sArg ->
         case sArg of {
           StaticInlineLam _ _ _ -> True;
           _ -> False
         })
      (IM.elems matched);

  countInlineLams :: IntMap StaticArg -> Int;
  countInlineLams matched =
    L.foldlStrict
      (\acc sArg ->
         case sArg of {
           StaticInlineLam _ _ _ -> acc + 1;
           _ -> acc
         })
      0
      (IM.elems matched);

  matchStaticArgs :: ScanEnv -> IntMap ImportDemandSummary -> ValidTemplate -> [] IR.CoreExpr -> IntMap StaticArg;
  matchStaticArgs env importDemands vtpl args =
    L.foldlStrict
      (\acc idx ->
         case L.at idx args of {
           Nothing -> acc;
           Just argExpr ->
             case classifyStaticArg env importDemands argExpr of {
               Nothing -> acc;
               Just sArg -> IM.insert idx sArg acc
             }
         })
      IM.empty
      (IS.toAscList (vtMask vtpl));

  estimateAddedNodes :: ValidTemplate -> IntMap StaticArg -> Int;
  estimateAddedNodes vtpl matchedStatics =
    let {
      inlineCost =
        IM.foldlWithKey
          (\acc idx sArg ->
             case sArg of {
               StaticInlineLam _ _ lamNodes ->
                 let { uses = L.max 1 (IM.findWithDefault 1 idx (vtParamUses vtpl)) } in
                 acc + uses * lamNodes;
               _ -> acc
             })
          0
          matchedStatics
    } in vtNodeCount vtpl + inlineCost;

  -- Pass 1 candidate: (preorderId, canonicalKey, score, estimatedAddedNodes).
  data Candidate = Candidate Int String Int Int;

  compareCandidate :: Candidate -> Candidate -> Int;
  compareCandidate (Candidate idA keyA scoreA _) (Candidate idB keyB scoreB _) =
    let { c1 = L.compareInt (L.negateInt scoreA) (L.negateInt scoreB) } in
    if c1 /= 0
    then c1
    else let { c2 = compareString keyA keyB } in
      if c2 /= 0
      then c2
      else L.compareInt idA idB;

  -- Pass 1: read-only deterministic preorder scan collecting all qualified call sites.
  collectCandidates :: IntMap ValidTemplate -> IntMap ImportDemandSummary -> IR.CoreExpr -> [] Candidate;
  collectCandidates validTemplates importDemands root =
    let {
      goList env nextId rev exprs =
        case exprs of {
          [] -> (,) nextId rev;
          (:) item rest ->
            case go env nextId rev item of {
              (,) id1 rev1 -> goList env id1 rev1 rest
            }
        };
      goAlts env nextId rev alts =
        case alts of {
          [] -> (,) nextId rev;
          (:) (IR.CoreAlt pat armBody) rest ->
            let { armEnv = bindOpaqueNames (IR.patternNames pat) env } in
            case go armEnv nextId rev armBody of {
              (,) id1 rev1 -> goAlts env id1 rev1 rest
            }
        };
      go env@(ScanEnv shadowed _ _ _ _ _ inLoop) nextId rev expr =
        case expr of {
          IR.CLam p _ body ->
            go (bindLamParam p env) nextId rev body;
          IR.CLet n _ rhs body ->
            case go env nextId rev rhs of {
              (,) id1 rev1 ->
                let { env1 = bindLetName importDemands n rhs env } in
                seq env1 (seq id1 (go env1 id1 rev1 body))
            };
          IR.CLetRec defs body ->
            let {
              recEnv = bindLetRecNames defs env;
              loopEnv = withInLoop True recEnv;
              goDefs curId curRev remaining =
                case remaining of {
                  [] -> (,) curId curRev;
                  (:) ((,,) _ _ rhs) rest ->
                    case go loopEnv curId curRev rhs of {
                      (,) id1 rev1 -> goDefs id1 rev1 rest
                    }
                }
            } in case goDefs nextId rev defs of {
              (,) id1 rev1 -> go recEnv id1 rev1 body
            };
          IR.CJoin _ j ps rhs body ->
            let { rhsEnv = bindOpaqueNames (L.map L.snd ps) env } in
            case go rhsEnv nextId rev rhs of {
              (,) id1 rev1 -> go (bindOpaqueNames [j] env) id1 rev1 body
            };
          IR.CJoinRec _ defs body ->
            let {
              baseEnv = bindOpaqueNames (L.map (\((,,) j _ _) -> j) defs) env;
              goDefs curId curRev remaining =
                case remaining of {
                  [] -> (,) curId curRev;
                  (:) ((,,) _ ps rhs) rest ->
                    let { rhsEnv = withInLoop True (bindOpaqueNames (L.map L.snd ps) baseEnv) } in
                    case go rhsEnv curId curRev rhs of {
                      (,) id1 rev1 -> goDefs id1 rev1 rest
                    }
                }
            } in case goDefs nextId rev defs of {
              (,) id1 rev1 -> go baseEnv id1 rev1 body
            };
          IR.CJump _ args -> goList env nextId rev args;
          IR.CCase scrut mb _ alts ->
            case go env nextId rev scrut of {
              (,) id1 rev1 ->
                let {
                  baseEnv =
                    case mb of {
                      Nothing -> env;
                      Just n -> bindOpaqueNames [n] env
                    }
                } in goAlts baseEnv id1 rev1 alts
            };
          IR.CApp _ _ ->
            case IR.applications expr of {
              (,) fn args ->
                case fn of {
                  IR.CVar fName ->
                    let { fid = IR.xNameId fName } in
                    if IS.member fid shadowed
                    then goList env nextId rev args
                    else case IM.lookup fid validTemplates of {
                      Just vtpl ->
                        if L.length args >= vtArity vtpl
                        then let { matched = matchStaticArgs env importDemands vtpl args } in
                          if L.not (hasInlineLam matched)
                          then goList env nextId rev args
                          else let {
                            loopWeight = if inLoop then 4 else 1;
                            tailBonus = if vtIsTailRec vtpl then 1000 else 100;
                            inlineLamBonus = 200 * countInlineLams matched;
                            multiPosBonus = if IM.size matched >= 2 then 300 else 0;
                            score = loopWeight * (tailBonus + inlineLamBonus + multiPosBonus);
                            estNodes = estimateAddedNodes vtpl matched;
                            cand = Candidate nextId (vtKey vtpl) score estNodes;
                            id1 = nextId + 1
                          } in seq id1 (goList env id1 ((:) cand rev) args)
                        else goList env nextId rev args;
                      Nothing -> goList env nextId rev args
                    };
                  _ ->
                    case go env nextId rev fn of {
                      (,) id1 rev1 -> goList env id1 rev1 args
                    }
                }
            };
          _ -> (,) nextId rev
        }
    } in L.reverse (L.snd (go emptyScanEnv 0 [] root));

  -- Targeted beta-reduction of specialized static params inside a freshly alpha-renamed template body.
  -- Returns (nextSeed, rewrittenExpr, escapedInlineParamIds).
  betaReduceStatics :: Int -> IntMap ((,) XName StaticArg) -> IR.CoreExpr -> (,,) Int IR.CoreExpr IntSet;
  betaReduceStatics initSeed initMap rootExpr =
    let {
      dropBound ns active =
        L.foldlStrict (\m n -> IM.delete (IR.xNameId n) m) active ns;
      goList s active xs =
        case xs of {
          [] -> (,,) s [] IS.empty;
          (:) item rest ->
            case go s active item of {
              (,,) s1 item' esc1 ->
                case goList s1 active rest of {
                  (,,) s2 rest' esc2 -> (,,) s2 ((:) item' rest') (IS.union esc1 esc2)
                }
            }
        };
      goDefs s active defs =
        case defs of {
          [] -> (,,) s [] IS.empty;
          (:) ((,,) n rep rhs) rest ->
            case go s active rhs of {
              (,,) s1 rhs' esc1 ->
                case goDefs s1 active rest of {
                  (,,) s2 rest' esc2 ->
                    (,,) s2 ((:) ((,,) n rep rhs') rest') (IS.union esc1 esc2)
                }
            }
        };
      goJoinDefs s active defs =
        case defs of {
          [] -> (,,) s [] IS.empty;
          (:) ((,,) j ps rhs) rest ->
            let { rhsActive = dropBound (L.map L.snd ps) active } in
            case go s rhsActive rhs of {
              (,,) s1 rhs' esc1 ->
                case goJoinDefs s1 active rest of {
                  (,,) s2 rest' esc2 ->
                    (,,) s2 ((:) ((,,) j ps rhs') rest') (IS.union esc1 esc2)
                }
            }
        };
      goAlts s active alts =
        case alts of {
          [] -> (,,) s [] IS.empty;
          (:) (IR.CoreAlt pat armBody) rest ->
            let { armActive = dropBound (IR.patternNames pat) active } in
            case go s armActive armBody of {
              (,,) s1 armBody' esc1 ->
                case goAlts s1 active rest of {
                  (,,) s2 rest' esc2 ->
                    (,,) s2 ((:) (IR.CoreAlt pat armBody') rest') (IS.union esc1 esc2)
                }
            }
        };
      go s active expr =
        if IM.null active
        then (,,) s expr IS.empty
        else case expr of {
          IR.CVar n ->
            let { nid = IR.xNameId n } in
            case IM.lookup nid active of {
              Nothing -> (,,) s expr IS.empty;
              Just ((,) paramName sArg) ->
                case sArg of {
                  StaticAtom atom -> (,,) s atom IS.empty;
                  StaticOpaqueVar originVar -> (,,) s (IR.CVar originVar) IS.empty;
                  StaticInlineLam (Just originVar) _ _ -> (,,) s (IR.CVar originVar) IS.empty;
                  StaticInlineLam Nothing _ _ ->
                    (,,) s (IR.CVar paramName) (IS.singleton (IR.xNameId paramName))
                }
            };
          IR.CLam p rep body ->
            case go s (IM.delete (IR.xNameId p) active) body of {
              (,,) s1 body' esc -> (,,) s1 (IR.CLam p rep body') esc
            };
          IR.CLet n rep rhs body ->
            case go s active rhs of {
              (,,) s1 rhs' esc1 ->
                case go s1 (IM.delete (IR.xNameId n) active) body of {
                  (,,) s2 body' esc2 ->
                    (,,) s2 (IR.CLet n rep rhs' body') (IS.union esc1 esc2)
                }
            };
          IR.CLetRec defs body ->
            let { innerActive = dropBound (L.map (\((,,) n _ _) -> n) defs) active } in
            case goDefs s innerActive defs of {
              (,,) s1 defs' esc1 ->
                case go s1 innerActive body of {
                  (,,) s2 body' esc2 ->
                    (,,) s2 (IR.CLetRec defs' body') (IS.union esc1 esc2)
                }
            };
          IR.CJoin kind j ps rhs body ->
            let { rhsActive = dropBound (L.map L.snd ps) active } in
            case go s rhsActive rhs of {
              (,,) s1 rhs' esc1 ->
                case go s1 (IM.delete (IR.xNameId j) active) body of {
                  (,,) s2 body' esc2 ->
                    (,,) s2 (IR.CJoin kind j ps rhs' body') (IS.union esc1 esc2)
                }
            };
          IR.CJoinRec kind defs body ->
            let { baseActive = dropBound (L.map (\((,,) j _ _) -> j) defs) active } in
            case goJoinDefs s baseActive defs of {
              (,,) s1 defs' esc1 ->
                case go s1 baseActive body of {
                  (,,) s2 body' esc2 ->
                    (,,) s2 (IR.CJoinRec kind defs' body') (IS.union esc1 esc2)
                }
            };
          IR.CJump j args ->
            case goList s active args of {
              (,,) s1 args' esc -> (,,) s1 (IR.CJump j args') esc
            };
          IR.CCase scrut mb resRep alts ->
            case go s active scrut of {
              (,,) s1 scrut' esc1 ->
                let {
                  baseActive =
                    case mb of {
                      Nothing -> active;
                      Just n -> IM.delete (IR.xNameId n) active
                    }
                } in case goAlts s1 baseActive alts of {
                  (,,) s2 alts' esc2 ->
                    (,,) s2 (IR.CCase scrut' mb resRep alts') (IS.union esc1 esc2)
                }
            };
          IR.CApp _ _ ->
            case IR.applications expr of {
              (,) fn callArgs ->
                case goList s active callArgs of {
                  (,,) s1 callArgs' escArgs ->
                    case fn of {
                      IR.CVar n ->
                        case IM.lookup (IR.xNameId n) active of {
                          Nothing -> (,,) s1 (IR.mkApp fn callArgs') escArgs;
                          Just ((,) paramName sArg) ->
                            case sArg of {
                              StaticAtom atom ->
                                (,,) s1 (IR.mkApp atom callArgs') escArgs;
                              StaticOpaqueVar originVar ->
                                (,,) s1 (IR.mkApp (IR.CVar originVar) callArgs') escArgs;
                              StaticInlineLam mbOrigin lamExpr _ ->
                                let { lamArity = L.length (L.fst (IR.lambdasWithRep lamExpr)) } in
                                if lamArity >= 1 && L.length callArgs' >= lamArity
                                then case Core.freshenCore s1 IM.empty lamExpr of {
                                  (,) s2 freshLam ->
                                    case peelLeadingLams lamArity freshLam of {
                                      (,) freshParams freshLamBody ->
                                        case L.splitAt lamArity callArgs' of {
                                          (,) satArgs extraArgs ->
                                            let {
                                              letChain =
                                                L.foldr
                                                  (\((,) ((,) p r) a) acc -> IR.CLet p r a acc)
                                                  freshLamBody
                                                  (L.zip freshParams satArgs)
                                            } in (,,) s2 (IR.mkApp letChain extraArgs) escArgs
                                        }
                                    }
                                }
                                else case mbOrigin of {
                                  Just originVar ->
                                    (,,) s1 (IR.mkApp (IR.CVar originVar) callArgs') escArgs;
                                  Nothing ->
                                    (,,) s1 (IR.mkApp (IR.CVar paramName) callArgs')
                                      (IS.insert (IR.xNameId paramName) escArgs)
                                }
                            }
                        };
                      _ ->
                        case go s1 active fn of {
                          (,,) s2 fn' escFn ->
                            (,,) s2 (IR.mkApp fn' callArgs') (IS.union escArgs escFn)
                        }
                    }
                }
            };
          _ -> (,,) s expr IS.empty
        }
    } in go initSeed initMap rootExpr;

  -- Push unpeeled arity arguments down a fresh CLet/CLetRec spine so prefix
  -- self-recursive templates (e.g. `CLetRec [(go, ...)] (CVar go)`) expose a
  -- saturated tail call `go arg1 arg2` for immediate Core.contifyCore CJoinRec fusion.
  -- Capture-free because every binder in the fresh spine has xNameId >= seed > maxCoreIdentity.
  applyTrailingIntoSpine :: IR.CoreExpr -> [] IR.CoreExpr -> IR.CoreExpr;
  applyTrailingIntoSpine expr trailing =
    if L.null trailing
    then expr
    else case expr of {
      IR.CLet n rep rhs body -> IR.CLet n rep rhs (applyTrailingIntoSpine body trailing);
      IR.CLetRec defs body -> IR.CLetRec defs (applyTrailingIntoSpine body trailing);
      _ -> IR.mkApp expr trailing
    };

  -- Bind escaped inline static lambdas once outside the specialized body.
  wrapEscaped :: Int -> [] ((,) XName IR.CoreExpr) -> IR.CoreExpr -> (,) Int IR.CoreExpr;
  wrapEscaped curSeed pairs innerExpr =
    case pairs of {
      [] -> (,) curSeed innerExpr;
      (:) ((,) pName lamExpr) rest ->
        case Core.freshenCore curSeed IM.empty lamExpr of {
          (,) sNext freshEscLam ->
            case wrapEscaped sNext rest innerExpr of {
              (,) sFinal wrapped ->
                (,) sFinal (IR.CLet pName IR.RepPtr freshEscLam wrapped)
            }
        }
    };

  maxAdapterArgNodes :: Int;
  maxAdapterArgNodes = 64;

  -- Classify an argument to a single-use forwarding helper inside a freshly instantiated template.
  classifyAdapterArg :: IntMap IR.CoreExpr -> IntSet -> IR.CoreExpr -> Maybe StaticArg;
  classifyAdapterArg localLams boundInPath arg =
    case arg of {
      IR.CPrim _ -> Just (StaticAtom arg);
      IR.CCon _ -> Just (StaticAtom arg);
      IR.CLam _ _ _ ->
        let { remBudget = IR.remainingSize maxAdapterArgNodes arg } in
        if remBudget >= 0 && L.not (IR.hasJoin arg)
        then Just (StaticInlineLam Nothing arg (maxAdapterArgNodes - remBudget))
        else Nothing;
      IR.CVar v ->
        let { vid = IR.xNameId v } in
        if IS.member vid boundInPath
        then Nothing
        else case IM.lookup vid localLams of {
          Nothing -> Nothing;
          Just boundExpr ->
            case boundExpr of {
              IR.CPrim _ -> Just (StaticAtom boundExpr);
              IR.CCon _ -> Just (StaticAtom boundExpr);
              IR.CLam _ _ _ ->
                let {
                  remBudget = IR.remainingSize maxAdapterArgNodes boundExpr;
                  fvs = Core.freeCoreIds IS.empty IS.empty boundExpr
                } in
                if remBudget >= 0
                  && L.not (IR.hasJoin boundExpr)
                  && IS.null (IS.intersection boundInPath fvs)
                then Just (StaticInlineLam (Just v) boundExpr (maxAdapterArgNodes - remBudget))
                else Nothing;
              _ -> Nothing
            }
        };
      _ -> Nothing
    };

  -- Inline one single-use non-recursive CLet helper when called saturated with an
  -- adapter CLam/CPrim/CCon (or tracked local lambda) argument (e.g. Map.foldl -> foldlWithKey).
  tryInlineSingleHelperCall ::
    Int ->
    IntMap IR.CoreExpr ->
    Int ->
    Int ->
    IR.CoreExpr ->
    IntSet ->
    IR.CoreExpr ->
    Maybe ((,) Int IR.CoreExpr);
  tryInlineSingleHelperCall initSeed localLams hId hArity hRhs hFvs bodyExpr =
    let {
      addNames s ns = L.foldlStrict (\acc n -> IS.insert (IR.xNameId n) acc) s ns;
      walkList bound found s xs =
        case xs of {
          [] -> Just ((,,) found s []);
          (:) item rest ->
            case walk bound found s item of {
              Nothing -> Nothing;
              Just ((,,) f1 s1 item') ->
                case walkList bound f1 s1 rest of {
                  Nothing -> Nothing;
                  Just ((,,) f2 s2 rest') -> Just ((,,) f2 s2 ((:) item' rest'))
                }
            }
        };
      walkDefs bound found s defs =
        case defs of {
          [] -> Just ((,,) found s []);
          (:) ((,,) n rep rhs) rest ->
            case walk bound found s rhs of {
              Nothing -> Nothing;
              Just ((,,) f1 s1 rhs') ->
                case walkDefs bound f1 s1 rest of {
                  Nothing -> Nothing;
                  Just ((,,) f2 s2 rest') -> Just ((,,) f2 s2 ((:) ((,,) n rep rhs') rest'))
                }
            }
        };
      walkJoinDefs baseBound found s defs =
        case defs of {
          [] -> Just ((,,) found s []);
          (:) ((,,) j ps rhs) rest ->
            let { rhsBound = addNames baseBound (L.map L.snd ps) } in
            case walk rhsBound found s rhs of {
              Nothing -> Nothing;
              Just ((,,) f1 s1 rhs') ->
                case walkJoinDefs baseBound f1 s1 rest of {
                  Nothing -> Nothing;
                  Just ((,,) f2 s2 rest') -> Just ((,,) f2 s2 ((:) ((,,) j ps rhs') rest'))
                }
            }
        };
      walkAlts baseBound found s alts =
        case alts of {
          [] -> Just ((,,) found s []);
          (:) (IR.CoreAlt pat armBody) rest ->
            let { armBound = addNames baseBound (IR.patternNames pat) } in
            case walk armBound found s armBody of {
              Nothing -> Nothing;
              Just ((,,) f1 s1 armBody') ->
                case walkAlts baseBound f1 s1 rest of {
                  Nothing -> Nothing;
                  Just ((,,) f2 s2 rest') -> Just ((,,) f2 s2 ((:) (IR.CoreAlt pat armBody') rest'))
                }
            }
        };
      walk bound found s expr =
        case expr of {
          IR.CVar n ->
            if IR.xNameId n == hId && L.not (IS.member hId bound)
            then Nothing
            else Just ((,,) found s expr);
          IR.CLam p rep b ->
            case walk (IS.insert (IR.xNameId p) bound) found s b of {
              Nothing -> Nothing;
              Just ((,,) f1 s1 b') -> Just ((,,) f1 s1 (IR.CLam p rep b'))
            };
          IR.CLet n rep r b ->
            case walk bound found s r of {
              Nothing -> Nothing;
              Just ((,,) f1 s1 r') ->
                case walk (IS.insert (IR.xNameId n) bound) f1 s1 b of {
                  Nothing -> Nothing;
                  Just ((,,) f2 s2 b') -> Just ((,,) f2 s2 (IR.CLet n rep r' b'))
                }
            };
          IR.CLetRec defs b ->
            let { innerBound = addNames bound (L.map (\((,,) n _ _) -> n) defs) } in
            case walkDefs innerBound found s defs of {
              Nothing -> Nothing;
              Just ((,,) f1 s1 defs') ->
                case walk innerBound f1 s1 b of {
                  Nothing -> Nothing;
                  Just ((,,) f2 s2 b') -> Just ((,,) f2 s2 (IR.CLetRec defs' b'))
                }
            };
          IR.CJoin kind j ps r b ->
            let { rhsBound = addNames bound (L.map L.snd ps) } in
            case walk rhsBound found s r of {
              Nothing -> Nothing;
              Just ((,,) f1 s1 r') ->
                case walk (IS.insert (IR.xNameId j) bound) f1 s1 b of {
                  Nothing -> Nothing;
                  Just ((,,) f2 s2 b') -> Just ((,,) f2 s2 (IR.CJoin kind j ps r' b'))
                }
            };
          IR.CJoinRec kind defs b ->
            let { baseBound = addNames bound (L.map (\((,,) j _ _) -> j) defs) } in
            case walkJoinDefs baseBound found s defs of {
              Nothing -> Nothing;
              Just ((,,) f1 s1 defs') ->
                case walk baseBound f1 s1 b of {
                  Nothing -> Nothing;
                  Just ((,,) f2 s2 b') -> Just ((,,) f2 s2 (IR.CJoinRec kind defs' b'))
                }
            };
          IR.CJump j args ->
            case walkList bound found s args of {
              Nothing -> Nothing;
              Just ((,,) f1 s1 args') -> Just ((,,) f1 s1 (IR.CJump j args'))
            };
          IR.CCase scrut mb resRep alts ->
            case walk bound found s scrut of {
              Nothing -> Nothing;
              Just ((,,) f1 s1 scrut') ->
                let {
                  baseBound =
                    case mb of {
                      Nothing -> bound;
                      Just n -> IS.insert (IR.xNameId n) bound
                    }
                } in case walkAlts baseBound f1 s1 alts of {
                  Nothing -> Nothing;
                  Just ((,,) f2 s2 alts') -> Just ((,,) f2 s2 (IR.CCase scrut' mb resRep alts'))
                }
            };
          IR.CApp _ _ ->
            case IR.applications expr of {
              (,) fn callArgs ->
                case fn of {
                  IR.CVar fName ->
                    if IR.xNameId fName == hId && L.not (IS.member hId bound)
                    then if found || L.length callArgs < hArity || L.not (IS.null (IS.intersection bound hFvs))
                         then Nothing
                         else case L.splitAt hArity callArgs of {
                           (,) satArgs extraArgs ->
                             let { classified = L.map (classifyAdapterArg localLams bound) satArgs } in
                             if L.not (L.any L.isJust classified)
                             then Nothing
                             else case Core.freshenCore s IM.empty hRhs of {
                               (,) s1 freshRhs ->
                                 case peelLeadingLams hArity freshRhs of {
                                   (,) freshParams freshInner ->
                                     if L.length freshParams /= hArity
                                     then Nothing
                                     else let {
                                       partitioned =
                                         L.foldr
                                           (\((,) ((,) pName pRep) ((,) argExpr mbSArg)) ((,) sMap dList) ->
                                              case mbSArg of {
                                                Just sArg ->
                                                  (,) (IM.insert (IR.xNameId pName) ((,) pName sArg) sMap) dList;
                                                Nothing ->
                                                  (,) sMap ((:) ((,,) pName pRep argExpr) dList)
                                              })
                                           ((,) IM.empty [])
                                           (L.zip freshParams (L.zip satArgs classified));
                                       staticByParamId = L.fst partitioned;
                                       dynBindings = L.snd partitioned
                                     } in case betaReduceStatics s1 staticByParamId freshInner of {
                                       (,,) s2 reducedInner escapedInlineIds ->
                                         let {
                                           appliedInner = applyTrailingIntoSpine reducedInner extraArgs;
                                           escInlineBindings =
                                             L.mapMaybe
                                               (\((,) _ ((,) pName sArg)) ->
                                                  case sArg of {
                                                    StaticInlineLam Nothing lamExpr _ ->
                                                      if IS.member (IR.xNameId pName) escapedInlineIds
                                                      then Just ((,) pName lamExpr)
                                                      else Nothing;
                                                    _ -> Nothing
                                                  })
                                               (IM.toAscList staticByParamId)
                                         } in case wrapEscaped s2 escInlineBindings appliedInner of {
                                           (,) s3 withEscaped ->
                                             let {
                                               withDyn =
                                                 L.foldr
                                                   (\((,,) dName dRep dArg) acc -> IR.CLet dName dRep dArg acc)
                                                   withEscaped
                                                   dynBindings
                                             } in Just ((,,) True s3 withDyn)
                                         }
                                     }
                                 }
                             }
                         }
                    else case walkList bound found s callArgs of {
                      Nothing -> Nothing;
                      Just ((,,) f1 s1 args') -> Just ((,,) f1 s1 (IR.mkApp fn args'))
                    };
                  _ ->
                    case walk bound found s fn of {
                      Nothing -> Nothing;
                      Just ((,,) f1 s1 fn') ->
                        case walkList bound f1 s1 callArgs of {
                          Nothing -> Nothing;
                          Just ((,,) f2 s2 args') -> Just ((,,) f2 s2 (IR.mkApp fn' args'))
                        }
                    }
                }
            };
          _ -> Just ((,,) found s expr)
        }
    } in case walk IS.empty False initSeed bodyExpr of {
      Just ((,,) True sFinal body') -> Just ((,) sFinal body');
      _ -> Nothing
    };

  -- Bounded forwarding-let elimination inside freshly instantiated templates (fuel <= 3).
  -- Catches CLam-adapter wrapper chains like Map.foldl -> foldlWithKey -> foldlTree.
  inlineForwardingTemplateLets :: Int -> Int -> IR.CoreExpr -> (,) Int IR.CoreExpr;
  inlineForwardingTemplateLets initFuel initSeed rootExpr =
    let {
      rememberLocalLam n rhs localLams =
        let { nid = IR.xNameId n } in
        case rhs of {
          IR.CPrim _ -> IM.insert nid rhs localLams;
          IR.CCon _ -> IM.insert nid rhs localLams;
          IR.CLam _ _ _ ->
            if IR.remainingSize maxAdapterArgNodes rhs >= 0 && L.not (IR.hasJoin rhs)
            then IM.insert nid rhs localLams
            else IM.delete nid localLams;
          _ -> IM.delete nid localLams
        };
      dropLams ns localLams =
        L.foldlStrict (\m n -> IM.delete (IR.xNameId n) m) localLams ns;
      goDefs fuel s localLams defs =
        case defs of {
          [] -> (,,) fuel s [];
          (:) ((,,) n rep rhs) rest ->
            case go fuel s localLams rhs of {
              (,,) f1 s1 rhs' ->
                case goDefs f1 s1 localLams rest of {
                  (,,) f2 s2 rest' -> (,,) f2 s2 ((:) ((,,) n rep rhs') rest')
                }
            }
        };
      goAlts fuel s localLams alts =
        case alts of {
          [] -> (,,) fuel s [];
          (:) (IR.CoreAlt pat armBody) rest ->
            let { armLams = dropLams (IR.patternNames pat) localLams } in
            case go fuel s armLams armBody of {
              (,,) f1 s1 armBody' ->
                case goAlts f1 s1 localLams rest of {
                  (,,) f2 s2 rest' -> (,,) f2 s2 ((:) (IR.CoreAlt pat armBody') rest')
                }
            }
        };
      go fuel s localLams expr =
        if fuel <= 0
        then (,,) fuel s expr
        else case expr of {
          IR.CLet h rep rhs body ->
            let {
              hId = IR.xNameId h;
              hArity = L.length (L.fst (IR.lambdasWithRep rhs));
              eligible =
                hArity >= 1
                  && IR.remainingSize maxTemplateNodes rhs >= 0
                  && L.not (IR.hasJoin rhs)
                  && IM.findWithDefault 0 hId (countTrackedUses (IS.singleton hId) body) == 1
            } in
            if eligible
            then case tryInlineSingleHelperCall s localLams hId hArity rhs (Core.freeCoreIds IS.empty IS.empty rhs) body of {
              Just ((,) s1 inlinedBody) ->
                go (fuel - 1) s1 localLams inlinedBody;
              Nothing ->
                case go fuel s localLams rhs of {
                  (,,) f1 s1 rhs' ->
                    case go f1 s1 (rememberLocalLam h rhs' localLams) body of {
                      (,,) f2 s2 body' -> (,,) f2 s2 (IR.CLet h rep rhs' body')
                    }
                }
            }
            else case go fuel s localLams rhs of {
              (,,) f1 s1 rhs' ->
                case go f1 s1 (rememberLocalLam h rhs' localLams) body of {
                  (,,) f2 s2 body' -> (,,) f2 s2 (IR.CLet h rep rhs' body')
                }
            };
          IR.CLam p rep b ->
            case go fuel s (IM.delete (IR.xNameId p) localLams) b of {
              (,,) f1 s1 b' -> (,,) f1 s1 (IR.CLam p rep b')
            };
          IR.CLetRec defs b ->
            let { innerLams = dropLams (L.map (\((,,) n _ _) -> n) defs) localLams } in
            case goDefs fuel s innerLams defs of {
              (,,) f1 s1 defs' ->
                case go f1 s1 innerLams b of {
                  (,,) f2 s2 b' -> (,,) f2 s2 (IR.CLetRec defs' b')
                }
            };
          IR.CApp fn arg ->
            case go fuel s localLams fn of {
              (,,) f1 s1 fn' ->
                case go f1 s1 localLams arg of {
                  (,,) f2 s2 arg' -> (,,) f2 s2 (IR.CApp fn' arg')
                }
            };
          IR.CCase scrut mb resRep alts ->
            case go fuel s localLams scrut of {
              (,,) f1 s1 scrut' ->
                let {
                  baseLams =
                    case mb of {
                      Nothing -> localLams;
                      Just n -> IM.delete (IR.xNameId n) localLams
                    }
                } in case goAlts f1 s1 baseLams alts of {
                  (,,) f2 s2 alts' -> (,,) f2 s2 (IR.CCase scrut' mb resRep alts')
                }
            };
          _ -> (,,) fuel s expr
        }
    } in case go initFuel initSeed IM.empty rootExpr of {
      (,,) _ sFinal exprFinal -> (,) sFinal exprFinal
    };

  -- Instantiate one validated template at a call site using already-visited args.
  instantiateTemplate :: Int -> ValidTemplate -> IntMap StaticArg -> [] IR.CoreExpr -> (,) Int IR.CoreExpr;
  instantiateTemplate seed0 vtpl matchedStatics args =
    case Core.freshenCore seed0 IM.empty (vtBody vtpl) of {
      (,) seed1 freshBody ->
        case peelLeadingLams (vtArity vtpl) freshBody of {
          (,) peeledParams coreBody ->
            let {
              m = L.length peeledParams;
              splitArgs = L.splitAt m args;
              peeledArgs = L.fst splitArgs;
              trailingArgs = L.snd splitArgs;
              remArity = L.max 0 (vtArity vtpl - m);
              splitTrailing = L.splitAt remArity trailingArgs;
              arityTrailing = L.fst splitTrailing;
              overTrailing = L.snd splitTrailing;
              triples = L.zip (L.range 0 (m - 1)) (L.zip peeledParams peeledArgs);
              partitioned =
                L.foldr
                  (\((,) idx ((,) ((,) pName pRep) argExpr)) ((,) sMap dList) ->
                     case IM.lookup idx matchedStatics of {
                       Just sArg ->
                         (,) (IM.insert (IR.xNameId pName) ((,) pName sArg) sMap) dList;
                       Nothing ->
                         (,) sMap ((:) ((,,) pName pRep argExpr) dList)
                     })
                  ((,) IM.empty [])
                  triples;
              staticByParamId = L.fst partitioned;
              dynBindings = L.snd partitioned
            } in case betaReduceStatics seed1 staticByParamId coreBody of {
              (,,) seed2 reducedBody escapedInlineIds ->
                let {
                  appliedCore = applyTrailingIntoSpine reducedBody arityTrailing;
                  escInlineBindings =
                    L.mapMaybe
                      (\((,) _ ((,) pName sArg)) ->
                         case sArg of {
                           StaticInlineLam Nothing lamExpr _ ->
                             if IS.member (IR.xNameId pName) escapedInlineIds
                             then Just ((,) pName lamExpr)
                             else Nothing;
                           _ -> Nothing
                         })
                      (IM.toAscList staticByParamId)
                } in case wrapEscaped seed2 escInlineBindings appliedCore of {
                  (,) seed3 withEscaped ->
                    case inlineForwardingTemplateLets 3 seed3 withEscaped of {
                      (,) seed4 forwarded ->
                        let {
                          withDyn =
                            L.foldr
                              (\((,,) dName dRep dArg) acc -> IR.CLet dName dRep dArg acc)
                              forwarded
                              dynBindings
                        } in (,) seed4 (IR.mkApp withDyn overTrailing)
                    }
                }
            }
        }
    };

  -- Pass 2 state: (nextPreorderId, nextFreshSeed, appliedSpecCount, addedNodeCount).
  data RewriteState = RewriteState Int Int Int Int;

  -- Explicit frame for O(1)-stack tail-recursive CLet unwinding in Pass 2 (#184).
  data LetFrame = LetFrame XName IR.RuntimeRep IR.CoreExpr;

  -- Public entry: two-pass cross-crate HOF specialization with hard anti-bloat budgets
  -- and pure deterministic tie-breaker (negate score, ihtKey, callSitePreorderId).
  specializeCrossCrate ::
    Int ->
    IntMap ImportedHofTemplate ->
    IntMap ImportDemandSummary ->
    IR.CoreExpr ->
    (,) IR.CoreExpr CrossCrateStats;
  specializeCrossCrate crateWorkerCount rawTemplates importDemands rootExpr =
    let {
      validTemplates = IM.mapMaybe validateTemplate rawTemplates
    } in
    if IM.null validTemplates
    then (,) rootExpr (CrossCrateStats 0 0 0)
    else let {
      candidates = collectCandidates validTemplates importDemands rootExpr
    } in
    if L.null candidates
    then (,) rootExpr (CrossCrateStats 0 0 0)
    else let {
      sorted = L.sortBy compareCandidate candidates;
      specCap = crateSpecCap crateWorkerCount;
      tplCap = perTemplateCap specCap;
      selectLoop specCount addedNodes skipped keyCounts selected remaining =
        seq specCount (seq addedNodes (seq skipped (seq keyCounts (seq selected (
          case remaining of {
            [] -> (,,) selected addedNodes skipped;
            (:) (Candidate siteId key _ estNodes) rest ->
              let { usedForKey = M.findWithDefault compareString 0 key keyCounts } in
              if specCount >= specCap
              then selectLoop specCount addedNodes (skipped + 1) keyCounts selected rest
              else if usedForKey >= tplCap
                   then selectLoop specCount addedNodes (skipped + 1) keyCounts selected rest
                   else if addedNodes + estNodes > maxCrateAddedNodes
                        then selectLoop specCount addedNodes (skipped + 1) keyCounts selected rest
                        else let {
                          nextKeyCounts = M.insert compareString key (usedForKey + 1) keyCounts
                        } in selectLoop (specCount + 1) (addedNodes + estNodes) skipped nextKeyCounts (IS.insert siteId selected) rest
          })))));
      selection = selectLoop 0 0 0 M.empty IS.empty sorted;
      selectedIds = case selection of { (,,) sel _ _ -> sel };
      skippedCount = case selection of { (,,) _ _ sk -> sk }
    } in
    if IS.null selectedIds
    then (,) rootExpr (CrossCrateStats 0 0 skippedCount)
    else let {
      seed0 = L.advanceIdentity (Core.maxCoreIdentity rootExpr) 1;
      -- Pass 2: single deterministic preorder rewrite sharing unselected subtrees untouched.
      -- Tracks preEnv (from original AST, locking preorder siteIds 1:1 with Pass 1) and
      -- postEnv (from rewritten bindings, ensuring inlined local lambdas stay <= 48 nodes).
      -- Never recurses into newly instantiated template bodies (depth <= 1 guaranteed).
      rwList preEnv postEnv st xs =
        case xs of {
          [] -> (,) st [];
          (:) item rest ->
            case rw preEnv postEnv st item of {
              (,) st1 item' ->
                case rwList preEnv postEnv st1 rest of {
                  (,) st2 rest' -> (,) st2 ((:) item' rest')
                }
            }
        };
      rwDefs preEnv postEnv st defs =
        case defs of {
          [] -> (,) st [];
          (:) ((,,) n rep rhs) rest ->
            case rw preEnv postEnv st rhs of {
              (,) st1 rhs' ->
                case rwDefs preEnv postEnv st1 rest of {
                  (,) st2 rest' -> (,) st2 ((:) ((,,) n rep rhs') rest')
                }
            }
        };
      rwJoinDefs preBase postBase st defs =
        case defs of {
          [] -> (,) st [];
          (:) ((,,) j ps rhs) rest ->
            let {
              pNames = L.map L.snd ps;
              preRhs = withInLoop True (bindOpaqueNames pNames preBase);
              postRhs = withInLoop True (bindOpaqueNames pNames postBase)
            } in case rw preRhs postRhs st rhs of {
              (,) st1 rhs' ->
                case rwJoinDefs preBase postBase st1 rest of {
                  (,) st2 rest' -> (,) st2 ((:) ((,,) j ps rhs') rest')
                }
            }
        };
      rwAlts preBase postBase st alts =
        case alts of {
          [] -> (,) st [];
          (:) (IR.CoreAlt pat armBody) rest ->
            let {
              pNames = IR.patternNames pat;
              preArm = bindOpaqueNames pNames preBase;
              postArm = bindOpaqueNames pNames postBase
            } in case rw preArm postArm st armBody of {
              (,) st1 armBody' ->
                case rwAlts preBase postBase st1 rest of {
                  (,) st2 rest' -> (,) st2 ((:) (IR.CoreAlt pat armBody') rest')
                }
            }
        };
      unwindLet curPre curPost curSt frames curExpr =
        case curExpr of {
          IR.CLet n rep rhs body ->
            case rw curPre curPost curSt rhs of {
              (,) st1 rhs' ->
                let {
                  pre1 = bindLetName importDemands n rhs curPre;
                  post1 = bindLetName importDemands n rhs' curPost;
                  frames1 = (:) (LetFrame n rep rhs') frames
                } in seq pre1 (seq post1 (seq st1 (unwindLet pre1 post1 st1 frames1 body)))
            };
          _ ->
            case rw curPre curPost curSt curExpr of {
              (,) stEnd body' ->
                (,) stEnd
                  (L.foldlStrict
                     (\acc (LetFrame n rep rhs') -> IR.CLet n rep rhs' acc)
                     body'
                     frames)
            }
        };
      rw preEnv@(ScanEnv shadowed _ _ _ _ _ _) postEnv st expr =
        case expr of {
          IR.CLam p rep body ->
            case rw (bindLamParam p preEnv) (bindLamParam p postEnv) st body of {
              (,) st1 body' -> (,) st1 (IR.CLam p rep body')
            };
          IR.CLet _ _ _ _ ->
            unwindLet preEnv postEnv st [] expr;
          IR.CLetRec defs body ->
            let {
              preRec = bindLetRecNames defs preEnv;
              postRec = bindLetRecNames defs postEnv
            } in case rwDefs (withInLoop True preRec) (withInLoop True postRec) st defs of {
              (,) st1 defs' ->
                case rw preRec (bindLetRecNames defs' postEnv) st1 body of {
                  (,) st2 body' -> (,) st2 (IR.CLetRec defs' body')
                }
            };
          IR.CJoin kind j ps rhs body ->
            let { pNames = L.map L.snd ps } in
            case rw (bindOpaqueNames pNames preEnv) (bindOpaqueNames pNames postEnv) st rhs of {
              (,) st1 rhs' ->
                case rw (bindOpaqueNames [j] preEnv) (bindOpaqueNames [j] postEnv) st1 body of {
                  (,) st2 body' -> (,) st2 (IR.CJoin kind j ps rhs' body')
                }
            };
          IR.CJoinRec kind defs body ->
            let {
              jNames = L.map (\((,,) j _ _) -> j) defs;
              preBase = bindOpaqueNames jNames preEnv;
              postBase = bindOpaqueNames jNames postEnv
            } in case rwJoinDefs preBase postBase st defs of {
              (,) st1 defs' ->
                case rw preBase postBase st1 body of {
                  (,) st2 body' -> (,) st2 (IR.CJoinRec kind defs' body')
                }
            };
          IR.CJump j args ->
            case rwList preEnv postEnv st args of {
              (,) st1 args' -> (,) st1 (IR.CJump j args')
            };
          IR.CCase scrut mb resRep alts ->
            case rw preEnv postEnv st scrut of {
              (,) st1 scrut' ->
                let {
                  preBase =
                    case mb of {
                      Nothing -> preEnv;
                      Just n -> bindOpaqueNames [n] preEnv
                    };
                  postBase =
                    case mb of {
                      Nothing -> postEnv;
                      Just n -> bindOpaqueNames [n] postEnv
                    }
                } in case rwAlts preBase postBase st1 alts of {
                  (,) st2 alts' -> (,) st2 (IR.CCase scrut' mb resRep alts')
                }
            };
          IR.CApp _ _ ->
            case IR.applications expr of {
              (,) fn args ->
                case fn of {
                  IR.CVar fName ->
                    let { fid = IR.xNameId fName } in
                    if IS.member fid shadowed
                    then case rwList preEnv postEnv st args of {
                      (,) st1 args' -> (,) st1 (IR.mkApp fn args')
                    }
                    else case IM.lookup fid validTemplates of {
                      Just vtpl ->
                        if L.length args >= vtArity vtpl
                        then let { preMatched = matchStaticArgs preEnv importDemands vtpl args } in
                          if L.not (hasInlineLam preMatched)
                          then case rwList preEnv postEnv st args of {
                            (,) st1 args' -> (,) st1 (IR.mkApp fn args')
                          }
                          else case st of {
                            RewriteState siteId curSeed curSpecs curAdded ->
                              let {
                                id1 = siteId + 1;
                                st1 = seq id1 (RewriteState id1 curSeed curSpecs curAdded)
                              } in case rwList preEnv postEnv st1 args of {
                                (,) (RewriteState id2 s2 sp2 ad2) args' ->
                                  if IS.member siteId selectedIds
                                  then let { postMatched = matchStaticArgs postEnv importDemands vtpl args' } in
                                    if L.not (hasInlineLam postMatched)
                                    then (,) (RewriteState id2 s2 sp2 ad2) (IR.mkApp fn args')
                                    else case instantiateTemplate s2 vtpl postMatched args' of {
                                      (,) s3 specExpr ->
                                        let {
                                          sp3 = sp2 + 1;
                                          ad3 = ad2 + estimateAddedNodes vtpl postMatched
                                        } in seq sp3 (seq ad3 ((,) (RewriteState id2 s3 sp3 ad3) specExpr))
                                    }
                                  else (,) (RewriteState id2 s2 sp2 ad2) (IR.mkApp fn args')
                              }
                          }
                        else case rwList preEnv postEnv st args of {
                          (,) st1 args' -> (,) st1 (IR.mkApp fn args')
                        };
                      Nothing ->
                        case rwList preEnv postEnv st args of {
                          (,) st1 args' -> (,) st1 (IR.mkApp fn args')
                        }
                    };
                  _ ->
                    case rw preEnv postEnv st fn of {
                      (,) st1 fn' ->
                        case rwList preEnv postEnv st1 args of {
                          (,) st2 args' -> (,) st2 (IR.mkApp fn' args')
                        }
                    }
                }
            };
          _ -> (,) st expr
        }
    } in case rw emptyScanEnv emptyScanEnv (RewriteState 0 seed0 0 0) rootExpr of {
      (,) (RewriteState _ _ finalSpecs finalAdded) finalExpr ->
        (,) finalExpr (CrossCrateStats finalSpecs finalAdded skippedCount)
    }
}
