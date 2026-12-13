-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.GroundProofEdit where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import Bootstrap.Std;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.Bitstream as Wire;
  import qualified Bootstrap.ArtifactStructure as Structure;
  nestedComposition computation = case computation of {
    XThen a b -> isComposition a || isComposition b || nestedComposition a || nestedComposition b;
    XInner a -> nestedComposition a; XOuter _ a -> nestedComposition a;
    _ -> False
  };
  isComposition computation = case computation of { XThen _ _ -> True; _ -> False };
  combineEdits build a b left right = case (,) left right of {
    (,) Nothing Nothing -> Nothing; _ -> Just (build (fromMaybe a left) (fromMaybe b right))
  };
  -- Checked open fragments can normalize complete ground arguments after the
  -- geometry scan certifies the expanded tree. The bounded proof editor also
  -- handles mixed arguments before the complete graph finalizer is needed.
  -- In the finalizer's height-ordered forest, Inner (Bottom (Con n []))
  -- has height four and Elim has height one. Before the next Inner, padding
  -- joins the preceding Inner and Elim. Each complete argument is therefore
  -- one block of equal height. The order and spelling of its leaves survive
  -- the same binary carries as the general forest.
  groundArgumentBlock :: XComputation -> Bool;
  groundArgumentBlock proof = case proof of {
    XThen (XInner (XBottom (XCon _ []))) XElim -> True;
    _ -> False
  };
  -- The outer option records whether the bounded editor handled this proof.
  groundProofEdit :: XComputation -> Maybe (Maybe XComputation);
  groundProofEdit source = let {
    carry height value stack = case stack of {
      (:) ((,) previous first) rest -> if previous == height
        then carry (height + 1) (XThen first value) rest else (:) ((,) height value) stack;
      [] -> [(,) height value]
    };
    -- collection has already established exactly the same leaves in order.
    sameShape a b = case (,) (groundArgumentBlock a) (groundArgumentBlock b) of {
      (,) True yes -> yes;
      (,) False True -> False;
      _ -> case (,) a b of {
        (,) (XThen al ar) (XThen bl br) -> sameShape al bl && sameShape ar br;
        _ -> False
      }
    };
    collect remaining pending stack = case pending of {
      [] -> case stack of {
        [] -> Nothing;
        (:) ((,) _ lastBlock) rest -> let {
          result = foldlStrict (\right block -> XThen (snd block) right) lastBlock rest
        } in Just (if sameShape source result then Nothing else Just result)
      };
      (:) first rest -> if remaining <= 0 then Nothing else
        if groundArgumentBlock first then let { next = carry 0 first stack } in seq next
          (collect (remaining - 1) rest next)
        else case first of {
          XThen a b -> collect (remaining - 1) ((:) a ((:) b rest)) stack;
          _ -> Nothing
        }
    }
  } in if nestedComposition source then collect 127 [source] [] else Just Nothing;
  -- Only a geometry-certified raw tree reaches this editor. Its right
  -- application spines use an explicit pending list. Left nesting and
  -- wrappers have a shallow bound; other shapes keep the graph finalizer.
  editGroundTerm :: Int -> XTerm -> Maybe (Maybe XTerm);
  editGroundTerm depth term = if depth > 128 then Nothing else let {
    child = editGroundTerm (depth + 1);
    one build body = mapOptional (mapOptional build) (child body);
    pair build a b = case child a of {
      Nothing -> Nothing;
      Just left -> mapOptional (combineEdits build a b left) (child b)
    };
    spine f a functions changed = case child f of {
      Nothing -> Nothing;
      Just replacement -> let {
        following = (:) (fromMaybe f replacement) functions;
        different = changed || isJust replacement
      } in seq different (case a of {
        XApp g b -> spine g b following different;
        _ -> case child a of {
          Nothing -> Nothing;
          Just tailEdit -> Just (if different || isJust tailEdit
            then Just (foldlStrict (\value operator -> XApp operator value) (fromMaybe a tailEdit) following)
            else Nothing)
        }
      })
    };
    editItems edit values acc changed = case values of {
      [] -> Just (if changed then Just (reverse acc) else Nothing);
      (:) x xs -> case edit x of {
        Nothing -> Nothing;
        Just Nothing -> editItems edit xs ((:) x acc) changed;
        Just (Just new) -> editItems edit xs ((:) new acc) True
      }
    };
    editBinding ((,,) n ty body) = mapOptional (mapOptional (\t -> (,,) n ty t)) (child body);
    editAlternative (XAlternative pattern body) = mapOptional (mapOptional (XAlternative pattern)) (child body)
  } in case term of {
    XApp f a -> spine f a [] False;
    XTypeApp f proof -> case child f of {
      Nothing -> Nothing;
      Just left -> mapOptional (combineEdits XTypeApp f proof left) (groundProofEdit proof)
    };
    XLet name a b -> pair (XLet name) a b;
    XLetRec bindings body -> case editItems editBinding bindings [] False of {
      Nothing -> Nothing;
      Just left -> mapOptional (combineEdits XLetRec bindings body left) (child body)
    };
    XCase subject ty alternatives -> case child subject of {
      Nothing -> Nothing;
      Just left -> mapOptional (combineEdits (\t alts -> XCase t ty alts) subject alternatives left)
        (editItems editAlternative alternatives [] False)
    };
    XAbs name ty body -> one (XAbs name ty) body;
    XTypeAbs name ty body -> one (XTypeAbs name ty) body;
    XWithData declarations body -> one (XWithData declarations) body;
    XProjection _ _ -> Just Nothing;
    XInstantiationSpine _ _ -> Just Nothing;
    XVarTerm _ -> Just Nothing; XIntTerm _ -> Just Nothing; XDoubleTerm _ -> Just Nothing;
    XBoolTerm _ -> Just Nothing; XStringTerm _ -> Just Nothing; XPrimitive _ _ -> Just Nothing;
    XConstructor _ _ -> Just Nothing
  };

  -- Only XThen chains with three or more atoms can change shape. On a
  -- small unshared tree we can prove both identity and all wire bounds in
  -- one bounded scan. Shared/deep inputs still use the exact DAG planner.
  smallFinalValue :: Wire.Value -> Maybe Bool;
  smallFinalValue = smallFinalTree False;
  smallFinalTree = finalTreeGeometry 256;
  finalTreeGeometry = finalTreeGeometryUsing False;
  finalTreeGeometryUsing spines depthLimit stored raw =
    finalTreeBounds depthLimit (\chargeText maxDepth -> finalGeometryUsing spines stored
      chargeText maxDepth [(,,) 1 False [raw]]);
  finalCheckedTreeGeometry depthLimit term =
    finalTreeBounds depthLimit (\chargeText maxDepth -> finalGeometryWalkUsing True True False
      chargeText maxDepth (GeometryTerm 1 term (GeometryRoots [])));
  finalTreeBounds depthLimit scan = let {
    limits = Wire.defaultLimits;
    -- Bound expanded nodes independently of text bytes. A symbol can occupy
    -- many bytes while contributing only one node and one symbol.
    nodes = min 1048576 (min (Wire.maxSymbols limits)
      (min (Wire.maxNodes limits / 4) (Wire.maxEdges limits / 4)));
    -- One unit per node and per UTF-8 byte covers at most 32 encoded bytes
    -- including entry tags and references. Keep the header/padding reserve.
    work = min (Wire.maxTotalSymbolBytes limits)
      (min (Wire.maxExpandedWork limits / 4) ((Wire.maxBytes limits - 96) / 32));
    -- A single large text still goes through the full planner.
    scalars = min ((nodes - 1) / 4) (Wire.maxSymbolBytes limits / 4);
    chargeText = \text available -> let { bytes = stringUtf8Length text } in
        if stringLength text > scalars || bytes > available then Nothing else Just (available - bytes)
  } in scan chargeText (min depthLimit (Wire.maxDepth limits)) nodes work False;
  -- Preserve the scalar-weighted budget of the existing task-list entry point.
  smallFinalTasks pending remaining maxDepth nested = let {
    chargeText = \text available -> let { count = stringLength text } in
      if count > available / 4 then Nothing else Just (available - 4 * count)
  } in finalGeometryTasks chargeText maxDepth pending remaining remaining nested;
  -- Ground instantiations have a single XThen with two atomic components.
  -- No template row contains a nested XThen. Charge every logical occurrence
  -- using the same depth, node, text and UTF-8 limits as the ordinary tree.
  -- This view comes only from a Fragment's own checked term.
  applicationGeometry = applicationGeometryUsing False;
  applicationGeometryUsing spines fields chargeText nodeLimit workLimit = case fields of {
    [Wire.VNode 1 rows,_,Wire.VInt root] -> let {
      collect i seen pending = case pending of {
        [] -> IM.lookup root seen;
        (:) row rest -> let {
          save d n w = if n > nodeLimit || w > workLimit then Nothing else
            let { next = IM.insert i ((,,) d n w) seen } in seq d (seq n (seq w (seq next (collect (i + 1) next rest))))
        } in case row of {
          Wire.VNode 87 [] -> save 2 2 2;
          Wire.VNode 70 [Wire.VNode 31 [Wire.VInt _,Wire.VText hint]] -> case chargeText hint (workLimit - 4) of {
            Just remaining -> save 3 4 (workLimit - remaining); Nothing -> Nothing
          };
          Wire.VNode 81 [Wire.VNode 32 [Wire.VInt _],Wire.VNode 1 []] -> save 3 4 4;
          Wire.VNode 85 [Wire.VInt _,Wire.VText hint,Wire.VText ty] -> case chargeText hint (workLimit - 12) of {
            Nothing -> Nothing;
            Just left -> case chargeText ty left of {
              Nothing -> Nothing; Just remaining -> save 6 12 (workLimit - remaining)
            }
          };
          Wire.VNode 82 [Wire.VText name,Wire.VNode 1 []] -> if not spines then Nothing else
            case chargeText name (workLimit - 3) of {
              Just remaining -> save 2 3 (workLimit - remaining); Nothing -> Nothing
            };
          -- A repeated head contributes one application, its complete syntax
          -- and its UTF-8 names each time. Prove the products fit first.
          Wire.VNode 88 [Wire.VInt l,Wire.VInt r,Wire.VInt count] -> if not spines || count < 2 then Nothing else
            case (,) (IM.lookup l seen) (IM.lookup r seen) of {
              (,) (Just ((,,) ld ln lw)) (Just ((,,) rd rn rw)) ->
                if count > Wire.maxDepth Wire.defaultLimits - max ld rd ||
                   count > (nodeLimit - rn) / (1 + ln) || count > (workLimit - rw) / (1 + lw)
                then Nothing else save (count + max ld rd) (rn + count * (1 + ln)) (rw + count * (1 + lw));
              _ -> Nothing
            };
          Wire.VNode 88 [Wire.VInt l,Wire.VInt r] -> case (,) (IM.lookup l seen) (IM.lookup r seen) of {
            (,) (Just ((,,) ld ln lw)) (Just ((,,) rd rn rw)) -> save (1 + max ld rd) (1 + ln + rn) (1 + lw + rw);
            _ -> Nothing
          };
          _ -> Nothing
        }
      }
    } in collect 0 IM.empty rows;
    _ -> Nothing
  };
  finalGeometryTasks :: (String -> Int -> Maybe Int) -> Int ->
    [] ((,,) Int Bool ([] Wire.Value)) -> Int -> Int -> Bool -> Maybe Bool;
  finalGeometryTasks = finalGeometryWith False;
  finalGeometryWith = finalGeometryUsing False;
  -- A cursor points directly into the current constructor's child list.
  -- Only descending into a nonempty constructor saves its remaining siblings.
  data GeometryFrame = GeometrySiblings Int Bool ([] Wire.Value) GeometryFrame |
    GeometryRoots ([] ((,,) Int Bool ([] Wire.Value))) |
    GeometryTerm Int XTerm GeometryFrame | GeometryProof Int Bool XComputation GeometryFrame |
    GeometryAfterHead Int XTerm XTerm Int Int GeometryFrame;
  finalGeometryUsing spines stored chargeText maxDepth roots =
    finalGeometryWalk spines stored chargeText maxDepth (GeometryRoots roots);
  -- A positive height also proves that this entire bounded, already-visited
  -- head is in the comparison grammar. Variable IDs are scalar nodes with
  -- no geometry cost or demand. Exact hints and constructor names determine
  -- the UTF-8 and scalar charges. Preserve every Then boundary.
  geometryHeadHeight term = let {
    pair a b = if a <= 0 || b <= 0 then 0 else 1 + max a b;
    proof value = case value of {
      XThen a b -> pair (proof a) (proof b);
      XInner (XBottom (XCon _ [])) -> 4;
      XElim -> 1;
      _ -> 0
    };
    visit value = case value of {
      XApp a b -> pair (visit a) (visit b);
      XTypeApp a p -> pair (visit a) (proof p);
      XVarTerm _ -> 3;
      _ -> 0
    }
  } in visit term;
  sameGeometryHead first other = let {
    proof a b = case a of {
      XThen p q -> case b of { XThen x y -> proof p x && proof q y; _ -> False };
      XInner (XBottom (XCon name _)) -> case b of {
        XInner (XBottom (XCon label args)) -> eqString name label && null args;
        _ -> False
      };
      XElim -> case b of { XElim -> True; _ -> False };
      _ -> False
    };
    visit a b = case a of {
      XApp f x -> case b of { XApp g y -> visit f g && visit x y; _ -> False };
      XTypeApp f p -> case b of { XTypeApp g q -> visit f g && proof p q; _ -> False };
      XVarTerm (XName _ hint) -> case b of {
        XVarTerm (XName _ label) -> eqString hint label; _ -> False
      };
      _ -> False
    }
  } in visit first other;
  -- Only the checked tree entry point supplies the additive UTF-8 charge
  -- that can be replayed. Ordinary wire and diagnostic callbacks run on
  -- each occurrence exactly as before.
  finalGeometryWalk = finalGeometryWalkUsing False;
  finalGeometryWalkUsing repeatHeads spines stored chargeText maxDepth = let {
    resume pending nodes work nested = case pending of {
      GeometrySiblings depth parentThen fields rest -> visit depth parentThen fields rest nodes work nested;
      GeometryRoots roots -> start roots nodes work nested;
      GeometryTerm depth term rest -> visitTerm depth term rest nodes work nested;
      GeometryProof depth parentThen proof rest -> visitProof depth parentThen proof rest nodes work nested;
      GeometryAfterHead depth head tail beforeNodes beforeWork rest -> let {
        size = beforeNodes - nodes; cost = beforeWork - work;
        -- Choose the repeat height before resuming. The ordinary walk is a
        -- tail call even across a long spine of different application heads.
        height = if size < 8 || size > 96 || cost > 8192 || nodes <= 0 || work <= 0 || depth > maxDepth
          then 0 else case tail of { XApp _ _ -> geometryHeadHeight head; _ -> 0 };
        matches height level value n w =
          if size >= n || cost >= w || level < 1 || level > maxDepth || height > maxDepth - level
          then visitTerm level value rest n w nested else case value of {
            XApp next more -> if sameGeometryHead head next then let {
              nextLevel = level + 1; left = n - 1 - size; available = w - 1 - cost
            } in seq nextLevel (seq left (seq available (matches height nextLevel more left available)))
              else visitTerm level value rest n w nested;
            _ -> visitTerm level value rest n w nested
          }
      } in if height <= 0 then visitTerm depth tail rest nodes work nested
        else matches height depth tail nodes work
    };
    start roots nodes work nested = case roots of {
      [] -> Just nested;
      (:) ((,,) depth parentThen fields) rest -> visit depth parentThen fields (GeometryRoots rest) nodes work nested
    };
    -- This cursor receives the immutable checked term. Off the supported
    -- path, resume on its exact wire projection with the same remaining
    -- budgets. Scalar payloads and binder IDs retain ordinary wire demand.
    visitTerm depth term rest nodes work nested =
      if nodes <= 0 || work <= 0 || depth > maxDepth then Nothing else let {
        d = depth + 1; n = nodes - 1; w = work - 1
      } in case term of {
        XLet name a b -> seq nested (visit d False [Structure.toXName name]
          (GeometryTerm d a (GeometryTerm d b rest)) n w nested);
        XAbs name ty body -> seq nested (visit d False [Structure.toXName name,Structure.toXType ty]
          (GeometryTerm d body rest) n w nested);
        XApp a b -> seq nested (visitTerm d a
          (if repeatHeads then GeometryAfterHead d a b n w rest else GeometryTerm d b rest) n w nested);
        XTypeApp a proof -> seq nested (visitTerm d a (GeometryProof d False proof rest) n w nested);
        XVarTerm name -> if nodes >= 4 && work >= 4 && depth >= 0 && maxDepth - depth >= 2
          then seq stored (seq nested (case name of {
            XName _ hint -> case chargeText hint (work - 4) of {
              Nothing -> Nothing; Just available -> resume rest (nodes - 4) available nested
            }
          })) else visit depth False [Structure.toXTerm term] rest nodes work nested;
        _ -> visit depth False [Structure.toXTerm term] rest nodes work nested
      };
    -- Then schedules its right proof after its left. Unary proof nodes have
    -- no siblings. Neither path changes proof grouping or constructs a term.
    visitProof depth parentThen proof rest nodes work nested =
      if nodes <= 0 || work <= 0 || depth > maxDepth then Nothing else let {
        d = depth + 1; n = nodes - 1; w = work - 1;
        changed = nested || (parentThen && isComposition proof)
      } in case proof of {
        XThen a b -> seq changed (let {
          ordinary = visitProof d True a (GeometryProof d True b rest) n w changed
        } in if nodes < 6 || work < 6 || depth < 0 || maxDepth - depth < 4 then ordinary
          else case a of {
            -- The guards cover Then, Inner, Bottom, Con, text and list.
            -- Text must be charged before looking at the list or right proof.
            XInner (XBottom (XCon name arguments)) -> case chargeText name (work - 5) of {
              Nothing -> Nothing;
              Just available -> if available <= 0 then Nothing else case arguments of {
                [] -> visitProof d True b rest (nodes - 6) (available - 1) changed;
                _ -> visit (depth + 5) False (map Structure.toXType arguments)
                  (GeometryProof d True b rest) (nodes - 6) (available - 1) changed
              }
            };
            _ -> ordinary
          });
        XInner a -> seq changed (visitProof d False a rest n w changed);
        XBottom ty -> seq changed (visitBottom d ty rest n w changed);
        XElim -> seq changed (resume rest n w changed);
        _ -> visit depth parentThen [Structure.toXComputation proof] rest nodes work nested
      };
    -- Con contains a text node and an argument-list node at the same
    -- depth. Charge the text before examining even the spine of that list.
    visitBottom depth ty rest nodes work nested =
      if nodes <= 0 || work <= 0 || depth > maxDepth then Nothing else case ty of {
        XCon name arguments -> if nodes < 2 || work < 2 || depth >= maxDepth then Nothing
          else case chargeText name (work - 2) of {
            Nothing -> Nothing;
            Just available -> if nodes < 3 || available <= 0 then Nothing
              else visit (depth + 2) False (map Structure.toXType arguments) rest
                (nodes - 3) (available - 1) nested
          };
        _ -> visit depth False [Structure.toXType ty] rest nodes work nested
      };
    visit depth parentThen fields rest nodes work nested = case fields of {
      [] -> resume rest nodes work nested;
      (:) value more -> if nodes <= 0 || work <= 0 || depth > maxDepth then Nothing else let {
        left = nodes - 1; next = work - 1
      } in case value of {
        Wire.VText text -> case chargeText text next of {
          Nothing -> Nothing; Just available -> visit depth parentThen more rest left available nested
        };
        Wire.VNode tag children -> if stored && tag == 86 then case applicationGeometryUsing spines children chargeText nodes work of {
          Just ((,,) height size cost) -> if height > maxDepth - depth + 1 then Nothing
            else visit depth parentThen more rest (nodes - size) (work - cost) nested;
          Nothing -> Nothing
        } else if tag < 0 || tag > 2147483647 then Nothing else let {
          changed = nested || (parentThen && tag == 58)
        } in seq changed (case children of {
          [] -> visit depth parentThen more rest left next changed;
          _ -> visit (depth + 1) (tag == 58) children (GeometrySiblings depth parentThen more rest) left next changed
        });
        _ -> visit depth parentThen more rest left next nested
      }
    }
  } in resume;

  -- Computation-only height-ordered proof forest, matching the exact wire
  -- depth, node/edge/visit limits and canonical grouping of finalSyntaxRun.
  data ProofResult = ProofResult Int Int (Maybe Int) XComputation;
  data ProofKey = ProofKey Int ([] ((,) Int Int));
  data ProofState = ProofState (Map ProofKey ProofResult) (IntMap ProofResult) Int Int Int;
  data ProofEdge = ProofOriginalEdge Int | ProofResultEdge ProofResult;
  data ProofBlock = ProofBlock Int ProofResult;
  data ProofTask = ProofVisit Int XComputation | ProofRemember Int |
    ProofClose Int XComputation ([] Int) Int |
    ProofChain Int XComputation ([] ((,) Int XComputation))
      (Map ((,) Int Int) ((,) Int XComputation)) ([] ProofBlock) |
    ProofChainAppend Int XComputation ([] ((,) Int XComputation))
      (Map ((,) Int Int) ((,) Int XComputation)) ([] ProofBlock);
  proofId (ProofResult identity _ _ _) = identity;
  proofDepth (ProofResult _ depth _ _) = depth;
  proofOrigin (ProofResult _ _ origin _) = origin;
  proofValue (ProofResult _ _ _ value) = value;
  proofUnchanged identity result = case proofOrigin result of {
    Just original -> original == identity; Nothing -> False
  };
  proofReuseOriginal identity original result@(ProofResult key depth origin _) =
    if proofUnchanged identity result then ProofResult key depth origin original else result;
  compareProofKey (ProofKey tag children) (ProofKey otherTag otherChildren) =
    let { a = compareInt tag otherTag } in
    if a /= 0 then a else compareList (comparePair compareInt compareInt) children otherChildren;
  proofEdgeKey :: ProofEdge -> (,) Int Int;
  proofEdgeKey edge = case edge of {
    ProofOriginalEdge identity -> (,) 0 identity;
    ProofResultEdge result -> (,) 1 (proofId result)
  };
  proofEdgeDepth graph edge = case edge of {
    ProofOriginalEdge identity -> Wire.graphNodeDepth graph identity;
    ProofResultEdge result -> Right (proofDepth result)
  };
  proofIntern tag edges depth origin value (ProofState entries memo count edgeCount visits) = do {
    ensure (depth >= 1 && depth <= Wire.maxDepth Wire.defaultLimits)
      "source finalization depth limit exceeded";
    let { key = ProofKey tag edges };
    case M.lookup compareProofKey key entries of {
      Just (ProofResult identity recordedDepth _ recorded) -> do {
        ensure (depth == recordedDepth) "source finalization intern invariant failure";
        Right ((,) (ProofResult identity depth origin
          (case origin of { Just _ -> value; Nothing -> recorded }))
          (ProofState entries memo count edgeCount visits))
      };
      Nothing -> do {
        ensure (count < Wire.maxNodes Wire.defaultLimits)
          "source finalization node limit exceeded";
        let { arity = length edges };
        ensure (arity <= Wire.maxEdges Wire.defaultLimits - edgeCount)
          "source finalization edge limit exceeded";
        let { result = ProofResult count depth origin value;
          following = M.insert compareProofKey key result entries;
          nextCount = count + 1; nextEdges = edgeCount + arity };
        seq following (seq nextCount (seq nextEdges (Right ((,) result
          (ProofState following memo nextCount nextEdges visits)))))
      }
    }
  };
  proofCharge (ProofState entries memo count edges visits) = do {
    ensure (visits < 2 * Wire.maxExpandedWork Wire.defaultLimits)
      "source finalization traversal limit exceeded";
    let { next = visits + 1 };
    seq next (Right (ProofState entries memo count edges next))
  };
  proofNode graph identity expected = do {
    node <- Wire.lookupGraphNode graph identity;
    case node of {
      Wire.GNode tag children -> do {
        ensure (tag == expected) "source finalization paired constructor mismatch";
        Right children
      };
      _ -> Left "source finalization expected a constructor node"
    }
  };
  proofEdges graph edges keys deepest count = case edges of {
    [] -> Right ((,) (reverse keys) deepest);
    (:) edge rest -> do {
      ensure (count < Wire.maxEdges Wire.defaultLimits)
        "source finalization edge-list limit exceeded";
      depth <- proofEdgeDepth graph edge;
      let { following = max deepest depth; nextCount = count + 1 };
      seq following (seq nextCount (proofEdges graph rest ((:) (proofEdgeKey edge) keys) following nextCount))
    }
  };
  proofFinish graph identity original tag edges candidate unchanged state = do {
    measured <- proofEdges graph edges [] 0 0;
    let { largest = snd measured };
    ensure (largest < Wire.maxDepth Wire.defaultLimits)
      "source finalization depth limit exceeded";
    let { depth = largest + 1 };
    before <- Wire.graphNodeDepth graph identity;
    ensure (depth <= before) "source finalization increased structural depth";
    proofIntern tag (fst measured) depth (if unchanged then Just identity else Nothing)
      (if unchanged then original else candidate) state
  };
  proofJoin originals left right state = do {
    let { a = proofValue left; b = proofValue right; deepest = max (proofDepth left) (proofDepth right) };
    ensure (deepest < Wire.maxDepth Wire.defaultLimits)
      "source finalization depth limit exceeded";
    let { found = case (,) (proofOrigin left) (proofOrigin right) of {
      (,) (Just l) (Just r) -> M.lookup (comparePair compareInt compareInt) ((,) l r) originals;
      _ -> Nothing
    }; value = case found of { Just ((,) _ original) -> original; Nothing -> XThen a b };
      origin = case found of { Just ((,) identity _) -> Just identity; Nothing -> Nothing } };
    proofIntern 58 [(,) 1 (proofId left),(,) 1 (proofId right)] (deepest + 1) origin value state
  };
  proofCarry originals height value forest state = case forest of {
    [] -> Right ((,) [ProofBlock height value] state);
    (:) (ProofBlock previous first) rest ->
      if height < previous then Right ((,) ((:) (ProofBlock height value) forest) state)
      else if height /= previous then Left "source finalization forest order mismatch"
      else do {
        ensure (height < Wire.maxDepth Wire.defaultLimits)
          "source finalization coverage limit exceeded";
        joined <- proofJoin originals first value state;
        proofCarry originals (height + 1) (fst joined) rest (snd joined)
      }
  };
  proofPad originals height accumulated forest state = case forest of {
    (:) (ProofBlock previous first) rest ->
      if previous < height then case accumulated of {
        Nothing -> proofPad originals height (Just first) rest state;
        Just right -> do {
          joined <- proofJoin originals first right state;
          proofPad originals height (Just (fst joined)) rest (snd joined)
        }
      } else proofPadded originals height accumulated forest state;
    [] -> proofPadded originals height accumulated [] state
  };
  proofPadded originals height accumulated forest state = case accumulated of {
    Nothing -> Right ((,) forest state);
    Just value -> do {
      ensure (proofDepth value <= height) "source finalization padding depth mismatch";
      proofCarry originals height value forest state
    }
  };
  proofAppend originals atom forest state = do {
    let { height = proofDepth atom };
    padded <- proofPad originals height Nothing forest state;
    proofCarry originals height atom (fst padded) (snd padded)
  };
  proofForest originals accumulated forest state = case forest of {
    [] -> case accumulated of {
      Nothing -> Left "source finalization empty computation sequence";
      Just value -> Right ((,) value state)
    };
    (:) (ProofBlock _ first) rest -> case accumulated of {
      Nothing -> proofForest originals (Just first) rest state;
      Just right -> do {
        joined <- proofJoin originals first right state;
        proofForest originals (Just (fst joined)) rest (snd joined)
      }
    }
  };
  proofTake :: forall a. Int -> [] a -> [] a -> Either String ((,) ([] a) ([] a));
  proofTake count values acc = if count == 0 then Right ((,) acc values)
    else case values of {
      [] -> Left "source finalization result stack underflow";
      (:) value rest -> proofTake (count - 1) rest ((:) value acc)
    };
  proofReference :: forall a. [] a -> Int -> Either String a;
  proofReference references position = case references of {
    [] -> Left "source finalization missing paired child";
    (:) first more -> if position == 0 then Right first else proofReference more (position - 1)
  };
  proofRun graph tasks values state = case tasks of {
    [] -> case values of {
      [result] -> Right result; _ -> Left "source finalization result stack mismatch"
    };
    (:) task rest -> case proofStep graph task rest values state of {
      Left problem -> Left problem;
      Right ((,,) pending results following) -> proofRun graph pending results following
    }
  };
  proofNext tasks values state = Right ((,,) tasks values state);
  proofLeaf graph identity original tag rest values state =
    case proofNode graph identity tag of {
      Left problem -> Left problem;
      Right references -> proofNext ((:) (ProofClose identity original references 0) rest) values state
    };
  proofChild graph identity original tag position body rest values state = do {
    references <- proofNode graph identity tag;
    child <- proofReference references position;
    proofNext ((:) (ProofVisit child body) ((:) (ProofClose identity original references 1) rest)) values state
  };
  proofVisit graph identity computation rest values state = case computation of {
    XRefl -> proofLeaf graph identity computation 50 rest values state;
    XBottom _ -> proofLeaf graph identity computation 51 rest values state;
    XHyp _ -> proofLeaf graph identity computation 52 rest values state;
    XInner child -> proofChild graph identity computation 53 0 child rest values state;
    XOuter _ child -> proofChild graph identity computation 54 1 child rest values state;
    XElim -> proofLeaf graph identity computation 55 rest values state;
    XIntro _ -> proofLeaf graph identity computation 56 rest values state;
    XIntroKind _ _ -> proofLeaf graph identity computation 57 rest values state;
    XThen _ _ -> proofNext
      ((:) (ProofChain identity computation [(,) identity computation] M.empty []) rest) values state
  };
  proofBuild graph identity computation references children state = let {
    finish = \tag edges candidate unchanged ->
      proofFinish graph identity computation tag edges candidate unchanged state;
    untouched = \tag -> finish tag (map ProofOriginalEdge references) computation True
  } in case (,,) computation references children of {
    (,,) XRefl [] [] -> untouched 50;
    (,,) (XBottom _) [_] [] -> untouched 51;
    (,,) (XHyp _) [_] [] -> untouched 52;
    (,,) (XInner _) [a] [child] ->
      finish 53 [ProofResultEdge child] (XInner (proofValue child)) (proofUnchanged a child);
    (,,) (XOuter variable _) [v,a] [child] ->
      finish 54 [ProofOriginalEdge v,ProofResultEdge child]
        (XOuter variable (proofValue child)) (proofUnchanged a child);
    (,,) XElim [] [] -> untouched 55;
    (,,) (XIntro _) [_] [] -> untouched 56;
    (,,) (XIntroKind _ _) [_,_] [] -> untouched 57;
    (,,) (XThen _ _) _ _ -> Left "source finalization chain bypassed forest";
    _ -> Left "source finalization computation constructor or arity mismatch"
  };
  proofStep graph task rest values state = case task of {
    ProofVisit identity original -> do {
      charged <- proofCharge state;
      case charged of { ProofState _ memo _ _ _ ->
        case IM.lookup identity memo of {
          Just result -> proofNext rest ((:) (proofReuseOriginal identity original result) values) charged;
          Nothing -> proofVisit graph identity original ((:) (ProofRemember identity) rest) values charged
        }
      }
    };
    ProofRemember identity -> case values of {
      [] -> Left "source finalization memo stack underflow";
      (:) result _ -> case state of { ProofState entries memo count edges visits ->
        let { following = IM.insert identity result memo } in seq following
          (proofNext rest values (ProofState entries following count edges visits))
      }
    };
    ProofClose identity original references count -> do {
      split <- proofTake count values [];
      built <- proofBuild graph identity original references (fst split) state;
      proofNext rest ((:) (fst built) (snd split)) (snd built)
    };
    ProofChain identity original pending originals forest -> case pending of {
      [] -> do {
        finished <- proofForest originals Nothing forest state;
        before <- Wire.graphNodeDepth graph identity;
        ensure (proofDepth (fst finished) <= before)
          "source finalization increased computation depth";
        proofNext rest ((:) (fst finished) values) (snd finished)
      };
      (:) ((,) current computation) more -> do {
        charged <- proofCharge state;
        case computation of {
          XThen a b -> do {
            references <- proofNode graph current 58;
            case references of {
              [left,right] -> let {
                following = M.insert (comparePair compareInt compareInt) ((,) left right)
                  ((,) current computation) originals
              } in seq following (proofNext
                ((:) (ProofChain identity original ((:) ((,) left a) ((:) ((,) right b) more))
                  following forest) rest) values charged);
              _ -> Left "source finalization XThen arity mismatch"
            }
          };
          _ -> proofNext
            ((:) (ProofVisit current computation)
              ((:) (ProofChainAppend identity original more originals forest) rest)) values charged
        }
      }
    };
    ProofChainAppend identity original pending originals forest -> case values of {
      [] -> Left "source finalization atom stack underflow";
      (:) atom previous -> do {
        appended <- proofAppend originals atom forest state;
        proofNext ((:) (ProofChain identity original pending originals (fst appended)) rest)
          previous (snd appended)
      }
    }
  };
  rewriteProof computation =
    if not (nestedComposition computation) then Right Nothing else do {
      graph <- Wire.planGraph Wire.defaultLimits [Structure.toXComputation computation];
      root <- case Wire.graphRoots graph of {
        [identity] -> Right identity; _ -> Left "source finalization computation root mismatch"
      };
      result <- proofRun graph [ProofVisit root computation] []
        (ProofState M.empty IM.empty 0 0 0);
      if proofUnchanged root result then Right Nothing else Right (Just (proofValue result))
    };
  editItems edit values = editItemsFrom edit values [] False;
  editItemsFrom edit values acc changed = case values of {
    [] -> Right (if changed then Just (reverse acc) else Nothing);
    (:) x xs -> do {
      replacement <- edit x;
      case replacement of {
        Nothing -> editItemsFrom edit xs ((:) x acc) changed;
        Just new -> editItemsFrom edit xs ((:) new acc) True
      }
    }
  };
  editBinding ((,,) n ty body) = mapEither (mapOptional (\t -> (,,) n ty t)) (editProofs body);
  editAlternative (XAlternative pattern body) = mapEither (mapOptional (XAlternative pattern)) (editProofs body);
  editProofs term = let {
    pair = \build a b -> do {
      x <- editProofs a; y <- editProofs b; Right (combineEdits build a b x y)
    }; one = \build a -> mapEither (mapOptional build) (editProofs a)
  } in case term of {
    XAbs n ty b -> one (XAbs n ty) b; XApp a b -> pair XApp a b;
    XTypeAbs n ty b -> one (XTypeAbs n ty) b;
    XTypeApp a phi -> do {
      x <- editProofs a;
      y <- case groundProofEdit phi of {
        Just edited -> Right edited;
        Nothing -> rewriteProof phi
      };
      Right (combineEdits XTypeApp a phi x y)
    };
    XLet n a b -> pair (XLet n) a b;
    XLetRec bs b -> do {
      x <- editItems editBinding bs; y <- editProofs b; Right (combineEdits XLetRec bs b x y)
    };
    XCase a ty bs -> do {
      x <- editProofs a; y <- editItems editAlternative bs;
      Right (combineEdits (\t alts -> XCase t ty alts) a bs x y)
    };
    XWithData ds b -> one (XWithData ds) b;
    XProjection _ _ -> Right Nothing;
    XInstantiationSpine _ _ -> Right Nothing;
    XVarTerm _ -> Right Nothing; XIntTerm _ -> Right Nothing; XDoubleTerm _ -> Right Nothing;
    XBoolTerm _ -> Right Nothing; XStringTerm _ -> Right Nothing; XPrimitive _ _ -> Right Nothing;
    XConstructor _ _ -> Right Nothing
  };
  -- Balance nested XThen proof chains on the exact geometry-certified domain
  -- before Open.check so canonicalCheckedOpen only performs an idempotent pass.
  prebalanceCheckedTerm :: XTerm -> Maybe XTerm;
  prebalanceCheckedTerm term = case finalCheckedTreeGeometry (Wire.maxDepth Wire.defaultLimits) term of {
    Just True -> case editGroundTerm 1 term of {
      Just (Just result) -> Just result;
      Just Nothing -> Nothing;
      Nothing -> case finalCheckedTreeGeometry 256 term of {
        Just True -> case editProofs term of {
          Right (Just result) -> case finalCheckedTreeGeometry (Wire.maxDepth Wire.defaultLimits) result of {
            Just _ -> Just result;
            Nothing -> Nothing
          };
          _ -> Nothing
        };
        _ -> Nothing
      }
    };
    _ -> Nothing
  };
}
