-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.ScalarHint
  (ScalarHint(..), eqScalarHint, meetHint, repToHint,
   isNurseryExemptHint, isImmediateHint,
   extractCheckedHints, remapHints, copyHint,
   primitiveReturnHint, primitiveActionResultHint,
   exprHint, collectCoreRepHints, inferErasedHintsWithConTable, inferErasedHints,
   canSkipWriteBarrier, isIntOperandPrim, canUnboxDoubleParam, canUnboxIntParam, canUnboxDoubleReturn) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.X.Syntax as X;
  import qualified Bootstrap.RuntimeIR as IR;

  -- Lightweight scalar & nursery-exemption facts built directly from in-place
  -- CoreExpr RuntimeRep + unit-level ConTable (M2.5b slimmed side-table).
  -- Polymorphic types (XVar/XForall/XApply/XBot) always stay IR.RepPtr -> Nothing.
  data ScalarHint
    = HintInt
    | HintBool
    | HintDouble
    | HintImmCtor
    | HintSingleProd String Int;

  eqScalarHint :: ScalarHint -> ScalarHint -> Bool;
  eqScalarHint left right =
    case left of {
      HintInt -> case right of { HintInt -> True; _ -> False };
      HintBool -> case right of { HintBool -> True; _ -> False };
      HintDouble -> case right of { HintDouble -> True; _ -> False };
      HintImmCtor -> case right of { HintImmCtor -> True; _ -> False };
      HintSingleProd c1 k1 ->
        case right of {
          HintSingleProd c2 k2 -> eqString c1 c2 && k1 == k2;
          _ -> False
        }
    };

  meetHint :: Maybe ScalarHint -> Maybe ScalarHint -> Maybe ScalarHint;
  meetHint left right =
    case left of {
      Nothing -> Nothing;
      Just a ->
        case right of {
          Nothing -> Nothing;
          Just b -> if eqScalarHint a b then Just a else Nothing
        }
    };

  repToHint :: IR.RuntimeRep -> Maybe ScalarHint;
  repToHint rep =
    case rep of {
      IR.RepPtr -> Nothing;
      IR.RepInt -> Just HintInt;
      IR.RepDouble -> Just HintDouble;
      IR.RepBool -> Just HintBool
    };

  -- Per runtime/mlf_runtime.c (tag_nursery_eligible == 0 for INTEGER,
  -- MLF_BOOLEAN, DOUBLE; immediates for small Int, Bool, nullary ctors),
  -- evaluated WHNF values with these hints can never reside in the bump nursery.
  -- Unforced thunks CAN reside in the nursery, so callers must pair this with
  -- a WHNF proof before omitting @mlf.wb.slot.
  isNurseryExemptHint :: ScalarHint -> Bool;
  isNurseryExemptHint hint =
    case hint of {
      HintInt -> True;
      HintBool -> True;
      HintDouble -> True;
      HintImmCtor -> True;
      HintSingleProd _ _ -> False
    };

  isImmediateHint :: ScalarHint -> Bool;
  isImmediateHint hint =
    case hint of {
      HintBool -> True;
      HintImmCtor -> True;
      _ -> False
    };

  -- Single source of truth with Bootstrap.X.Syntax.primitiveReturnRep.
  primitiveReturnHint :: Primitive -> Maybe ScalarHint;
  primitiveReturnHint p = repToHint (X.primitiveReturnRep p);

  -- Scalar hint of the value yielded when an IO/ST primitive action executes
  -- and feeds its continuation binder in ioBind / stBind.
  primitiveActionResultHint :: Primitive -> Maybe ScalarHint;
  primitiveActionResultHint p =
    case p of {
      PReadIntArray -> Just HintInt;
      PReadByteArray -> Just HintInt;
      PLengthIntArray -> Just HintInt;
      PLengthDoubleArray -> Just HintInt;
      PLengthByteArray -> Just HintInt;
      PLengthSTArray -> Just HintInt;
      PGetArgCount -> Just HintInt;
      PByteArrayCRC32 -> Just HintInt;
      PReadDoubleArray -> Just HintDouble;
      PFileExists -> Just HintBool;
      PDirectoryExists -> Just HintBool;
      PByteArrayEqual -> Just HintBool;
      PPutStr -> Just HintImmCtor;
      PPutStrLn -> Just HintImmCtor;
      PPrintInt -> Just HintImmCtor;
      PPutErr -> Just HintImmCtor;
      PPutBytes -> Just HintImmCtor;
      PWriteFile -> Just HintImmCtor;
      PWriteIntArray -> Just HintImmCtor;
      PWriteDoubleArray -> Just HintImmCtor;
      PWriteByteArray -> Just HintImmCtor;
      PWriteSTArray -> Just HintImmCtor;
      PWriteIntTable -> Just HintImmCtor;
      PSetEnv -> Just HintImmCtor;
      PUnsetEnv -> Just HintImmCtor;
      PReleaseFileLock -> Just HintImmCtor;
      _ -> Nothing
    };

  -- Record a binder hint with conflict detection: if the same identity is
  -- ever seen twice with disagreeing hints, conservatively drop it.
  data HintAcc = HintAcc (IntMap ScalarHint) IntSet;

  recordHint :: Int -> Maybe ScalarHint -> HintAcc -> HintAcc;
  recordHint ident maybeHint acc@(HintAcc hints seen) =
    case maybeHint of {
      Nothing ->
        if IM.member ident hints
        then let {
          hints' = IM.delete ident hints;
          seen' = IS.insert ident seen
        } in seq hints' (seq seen' (HintAcc hints' seen'))
        else if IS.member ident seen
             then acc
             else let { seen' = IS.insert ident seen } in seq seen' (HintAcc hints seen');
      Just h ->
        if IS.member ident seen
        then case IM.lookup ident hints of {
          Nothing -> acc;
          Just old ->
            if eqScalarHint old h
            then acc
            else let { hints' = IM.delete ident hints } in seq hints' (HintAcc hints' seen)
        }
        else let {
          hints' = IM.insert ident h hints;
          seen' = IS.insert ident seen
        } in seq hints' (seq seen' (HintAcc hints' seen'))
    };

  -- Thin compatibility wrapper delegating directly to X.erase (eraseWithRep)
  -- and unit-level ConTable; production LLVM/Library paths read RuntimeRep
  -- directly off CoreExpr without walking XTerm twice.
  extractCheckedHints :: [] DataDecl -> XTerm -> IntMap ScalarHint;
  extractCheckedHints initialDecls root =
    let {
      allDecls =
        case root of {
          XWithData ds _ -> L.append initialDecls ds;
          _ -> initialDecls
        };
      conTable = IR.buildConTable allDecls M.empty M.empty
    } in collectCoreRepHints conTable (X.erase root);

  remapHints :: IntMap Int -> IntMap ScalarHint -> IntMap ScalarHint;
  remapHints (IntMap tree) oldHints =
    if IM.null oldHints
    then IM.empty
    else let {
      walk acc node =
        seq acc
          (case node of {
             IntMapNil -> acc;
             IntMapTip newId oldId ->
               case IM.lookup oldId oldHints of {
                 Nothing -> acc;
                 Just h -> let { next = IM.insert newId h acc } in seq next next
               };
             IntMapBin _ _ left right ->
               let { acc1 = walk acc left } in seq acc1 (walk acc1 right)
           })
    } in walk IM.empty tree;

  copyHint :: Int -> Int -> IntMap ScalarHint -> IntMap ScalarHint;
  copyHint oldId newId hints =
    case IM.lookup oldId hints of {
      Nothing -> hints;
      Just h -> let { next = IM.insert newId h hints } in seq next next
    };

  maxImmediateTag :: Int;
  maxImmediateTag = 1152921504606846976;

  constructorHint :: Map String ((,) Int Int) ->
                     Map String ((,) Int Int) ->
                     String -> Int -> Maybe ScalarHint;
  constructorHint constructors families ctor argCount =
    case M.lookup compareString ctor constructors of {
      Nothing -> Nothing;
      Just ((,) tag arity) ->
        if arity /= argCount || tag < 0
        then Nothing
        else if arity == 0
             then if tag < maxImmediateTag then Just HintImmCtor else Nothing
             else if arity <= 4
                  then case M.lookup compareString ctor families of {
                    Just ((,) _ fsize) -> if fsize == 1 then Just (HintSingleProd ctor arity) else Nothing;
                    Nothing -> Nothing
                  }
                  else Nothing
    };

  actionYieldHint :: Map String ((,) Int Int) ->
                     Map String ((,) Int Int) ->
                     IntMap ScalarHint ->
                     IR.CoreExpr -> Maybe ScalarHint;
  actionYieldHint constructors families hints action =
    case IR.isSeqCore action of {
      Just ((,) _ next) -> actionYieldHint constructors families hints next;
      Nothing ->
        case IR.applications action of {
          (,) (IR.CPrim PIOReturn) [val] -> exprHint constructors families hints val;
          (,) (IR.CPrim PSTReturn) [val] -> exprHint constructors families hints val;
          (,) (IR.CPrim PSeq) [_, next] -> actionYieldHint constructors families hints next;
          (,) (IR.CPrim PIfThenElse) [_, yes, no] ->
            meetHint (actionYieldHint constructors families hints yes)
              (actionYieldHint constructors families hints no);
          (,) (IR.CPrim p) args ->
            if L.length args == P.primitiveArity p then primitiveActionResultHint p else Nothing;
          _ -> Nothing
        }
    };

  data ExitHint
    = ExitNoReturn
    | ExitKnown ScalarHint
    | ExitUnknown;

  maybeExit :: Maybe ScalarHint -> ExitHint;
  maybeExit mh =
    case mh of {
      Nothing -> ExitUnknown;
      Just h -> ExitKnown h
    };

  meetExit :: ExitHint -> ExitHint -> ExitHint;
  meetExit left right =
    case left of {
      ExitNoReturn -> right;
      ExitUnknown -> ExitUnknown;
      ExitKnown a ->
        case right of {
          ExitNoReturn -> left;
          ExitUnknown -> ExitUnknown;
          ExitKnown b -> maybeExit (meetHint (Just a) (Just b))
        }
    };

  exprHintExit :: Map String ((,) Int Int) ->
                  Map String ((,) Int Int) ->
                  IntMap ScalarHint ->
                  IR.CoreExpr -> ExitHint;
  exprHintExit constructors families hints term =
    let {
      applyFallback fb res =
        case res of {
          ExitUnknown -> maybeExit fb;
          _ -> res
        };
      go rhsFuel hMap fb expr =
        seq rhsFuel
          (seq fb
             (case expr of {
                IR.CVar n -> applyFallback fb (maybeExit (IM.lookup (X.nameId n) hMap));
                IR.CInt _ -> ExitKnown HintInt;
                IR.CDouble _ -> ExitKnown HintDouble;
                IR.CBool _ -> ExitKnown HintBool;
                IR.CCon c -> applyFallback fb (maybeExit (constructorHint constructors families c 0));
                IR.CLet n rep rhs body ->
                  case repToHint rep of {
                    Just h ->
                      let { nextHints = IM.insert (X.nameId n) h hMap } in
                      seq nextHints (go rhsFuel nextHints fb body);
                    Nothing ->
                      let {
                        nextHints =
                          if rhsFuel <= 0
                          then hMap
                          else
                            case go (rhsFuel - 1) hMap Nothing rhs of {
                              ExitKnown h -> IM.insert (X.nameId n) h hMap;
                              _ -> hMap
                            }
                      } in seq nextHints (go rhsFuel nextHints fb body)
                  };
                IR.CLetRec _ body -> go rhsFuel hMap fb body;
                IR.CJump _ _ -> ExitNoReturn;
                IR.CJoin _ _ _ rhs body ->
                  applyFallback fb (meetExit (go rhsFuel hMap Nothing rhs) (go rhsFuel hMap Nothing body));
                IR.CJoinRec _ defs body ->
                  applyFallback fb
                    (L.foldlStrict
                       (\acc ((,,) _ _ armBody) -> meetExit acc (go rhsFuel hMap Nothing armBody))
                       (go rhsFuel hMap Nothing body)
                       defs);
                IR.CCase _ _ resRep alts ->
                  case IR.isSeqCore expr of {
                    Just ((,) _ next) ->
                      let {
                        nextFb =
                          case repToHint resRep of {
                            Just h -> Just h;
                            Nothing -> fb
                          }
                      } in go rhsFuel hMap nextFb next;
                    Nothing ->
                      case repToHint resRep of {
                        Just h -> ExitKnown h;
                        Nothing ->
                          case alts of {
                            [] -> maybeExit fb;
                            _ ->
                              applyFallback fb
                                (L.foldlStrict
                                   (\acc (IR.CoreAlt _ armBody) -> meetExit acc (go rhsFuel hMap Nothing armBody))
                                   ExitNoReturn
                                   alts)
                          }
                      }
                  };
                IR.CApp _ _ ->
                  case IR.applications expr of {
                    (,) (IR.CCon c) args ->
                      applyFallback fb (maybeExit (constructorHint constructors families c (L.length args)));
                    (,) (IR.CPrim PIfThenElse) [_, yes, no] ->
                      applyFallback fb (meetExit (go rhsFuel hMap Nothing yes) (go rhsFuel hMap Nothing no));
                    (,) (IR.CPrim PSeq) [_, next] -> go rhsFuel hMap fb next;
                    (,) (IR.CPrim p) args ->
                      if L.length args == P.primitiveArity p
                      then applyFallback fb (maybeExit (primitiveReturnHint p))
                      else maybeExit fb;
                    _ -> maybeExit fb
                  };
                _ -> maybeExit fb
              }))
    } in go 32 hints Nothing term;

  exprHint :: Map String ((,) Int Int) ->
              Map String ((,) Int Int) ->
              IntMap ScalarHint ->
              IR.CoreExpr -> Maybe ScalarHint;
  exprHint constructors families hints term =
    case exprHintExit constructors families hints term of {
      ExitKnown h -> Just h;
      _ -> Nothing
    };

  -- O(1)-stack extraction of in-place RuntimeRep annotations on CoreExpr
  -- binders (CLam/CLet/CLetRec/CJoin/CJoinRec) plus ConTable constructor
  -- pattern field representations.
  collectCoreRepHints :: IR.ConTable -> IR.CoreExpr -> IntMap ScalarHint;
  collectCoreRepHints conTable root =
    let {
      recordRep ident rep acc =
        case repToHint rep of {
          Nothing -> acc;
          Just h -> recordHint ident (Just h) acc
        };
      bindPattern acc pat =
        case pat of {
          XConstructorPattern cname fields ->
            case IR.lookupConInfo conTable cname of {
              Nothing -> acc;
              Just info ->
                L.foldlStrict
                  (\st ((,) opt rep) ->
                     case opt of {
                       Nothing -> st;
                       Just n -> recordRep (X.nameId n) rep st
                     })
                  acc
                  (L.zip fields (IR.conInfoFieldReps info))
            };
          _ -> acc
        };
      go acc work =
        seq acc
          (case work of {
             [] -> case acc of { HintAcc hints _ -> hints };
             (:) term rest ->
               case term of {
                 IR.CLam n rep body ->
                   go (recordRep (X.nameId n) rep acc) ((:) body rest);
                 IR.CLet n rep rhs body ->
                   go (recordRep (X.nameId n) rep acc) ((:) rhs ((:) body rest));
                 IR.CLetRec defs body ->
                   let {
                     acc' = L.foldlStrict (\st ((,,) n rep _) -> recordRep (X.nameId n) rep st) acc defs;
                     work' = L.foldr (\((,,) _ _ rhs) w -> (:) rhs w) ((:) body rest) defs
                   } in go acc' work';
                 IR.CJoin _ _ ps rhs body ->
                   let { acc' = L.foldlStrict (\st ((,) rep n) -> recordRep (X.nameId n) rep st) acc ps } in
                   go acc' ((:) rhs ((:) body rest));
                 IR.CJoinRec _ defs body ->
                   let {
                     acc' =
                       L.foldlStrict
                         (\st ((,,) _ ps _) -> L.foldlStrict (\s ((,) rep n) -> recordRep (X.nameId n) rep s) st ps)
                         acc defs;
                     work' = L.foldr (\((,,) _ _ rhs) w -> (:) rhs w) ((:) body rest) defs
                   } in go acc' work';
                 IR.CJump _ args -> go acc (L.append args rest);
                 IR.CCase scrut _ _ alts ->
                   let {
                     acc' = L.foldlStrict (\st (IR.CoreAlt pat _) -> bindPattern st pat) acc alts;
                     work' = L.foldr (\(IR.CoreAlt _ b) w -> (:) b w) rest alts
                   } in go acc' ((:) scrut work');
                 IR.CApp f a -> go acc ((:) f ((:) a rest));
                 _ -> go acc rest
               }
           })
    } in go (HintAcc IM.empty IS.empty) ((:) root []);

  -- Monomorphic Double-operand primitives (recovers HintDouble when a polymorphic
  -- constructor field like Pair Double Double is unpacked and used in Double math).
  isDoubleOperandPrim :: Primitive -> Bool;
  isDoubleOperandPrim p =
    case p of {
      PAddDouble -> True;
      PSubDouble -> True;
      PMulDouble -> True;
      PDivDouble -> True;
      PEqDouble -> True;
      PLtDouble -> True;
      PSqrtDouble -> True;
      PDoubleToBits -> True;
      _ -> False
    };

  isIntOperandPrim :: Primitive -> Bool;
  isIntOperandPrim p =
    let { c = P.primitiveCode p } in
    (c >= 8 && c <= 11) || (c >= 14 && c <= 16) || c == 25 || c == 45 || (c >= 108 && c <= 115) || c == 128;

  -- Single O(1)-stack refinement pass over CoreExpr reading in-place RuntimeRep,
  -- ConTable field reps, monadic bind yields, and let/case propagation.
  inferErasedHintsWithConTable :: IR.ConTable ->
                                  Map String ((,) Int Int) ->
                                  Map String ((,) Int Int) ->
                                  IntMap ScalarHint ->
                                  IR.CoreExpr -> IntMap ScalarHint;
  inferErasedHintsWithConTable conTable constructors families seedHints root =
    let {
      addHint ident mh hints =
        case mh of {
          Nothing -> hints;
          Just h ->
            case IM.lookup ident hints of {
              Nothing -> let { next = IM.insert ident h hints } in seq next next;
              Just old ->
                if eqScalarHint old h
                then hints
                else let { next = IM.delete ident hints } in seq next next
            }
        };
      mergeSeeds base extra =
        L.foldlStrict (\h ((,) k v) -> addHint k (Just v) h) base (IM.toList extra);
      initialHints = mergeSeeds seedHints (collectCoreRepHints conTable root);
      go hints work =
        seq hints
          (case work of {
             [] -> hints;
             (:) term rest ->
               case term of {
                 IR.CLet n rep rhs body ->
                   let {
                     mh = case repToHint rep of { Just h -> Just h; Nothing -> exprHint constructors families hints rhs };
                     hints1 = addHint (X.nameId n) mh hints
                   } in go hints1 ((:) rhs ((:) body rest));
                 IR.CLetRec defs body ->
                   go hints (L.foldr (\((,,) _ _ rhs) w -> (:) rhs w) ((:) body rest) defs);
                 IR.CLam _ _ body -> go hints ((:) body rest);
                 IR.CJoin _ _ _ rhs body -> go hints ((:) rhs ((:) body rest));
                 IR.CJoinRec _ defs body ->
                   go hints (L.foldr (\((,,) _ _ rhs) w -> (:) rhs w) ((:) body rest) defs);
                 IR.CJump _ args -> go hints (L.append args rest);
                 IR.CCase scrut mb _ alts ->
                   let {
                     scrutHint = exprHint constructors families hints scrut;
                     hints0 =
                       case mb of {
                         Nothing -> hints;
                         Just n -> addHint (X.nameId n) scrutHint hints
                       };
                     hints1 =
                       L.foldlStrict
                         (\h (IR.CoreAlt pat _) ->
                            case pat of {
                              XDefaultPattern (Just n) -> addHint (X.nameId n) scrutHint h;
                              _ -> h
                            })
                         hints0
                         alts;
                     nextWork = L.foldr (\(IR.CoreAlt _ b) w -> (:) b w) rest alts
                   } in go hints1 ((:) scrut nextWork);
                 IR.CApp _ _ ->
                   case IR.applications term of {
                     (,) (IR.CPrim PIOBind) [act, lam] ->
                       case lam of {
                         IR.CLam n _ body ->
                           go (addHint (X.nameId n) (actionYieldHint constructors families hints act) hints)
                             ((:) act ((:) body rest));
                         _ -> go hints ((:) act ((:) lam rest))
                       };
                     (,) (IR.CPrim PSTBind) [act, lam] ->
                       case lam of {
                         IR.CLam n _ body ->
                           go (addHint (X.nameId n) (actionYieldHint constructors families hints act) hints)
                             ((:) act ((:) body rest));
                         _ -> go hints ((:) act ((:) lam rest))
                       };
                     (,) (IR.CPrim p) args ->
                       let {
                         oh = if L.length args /= P.primitiveArity p then Nothing
                              else if isDoubleOperandPrim p then Just HintDouble
                              else if isIntOperandPrim p then Just HintInt else Nothing;
                         hints1 = case oh of {
                           Just h0 -> L.foldlStrict (\h a -> case a of { IR.CVar n -> addHint (X.nameId n) (Just h0) h; _ -> h }) hints args;
                           Nothing -> hints
                         }
                       } in go hints1 (L.append args rest);
                     (,) head args ->
                       let {
                         nextWork =
                           case head of {
                             IR.CApp _ _ -> L.append args rest;
                             _ -> (:) head (L.append args rest)
                           }
                       } in go hints nextWork
                   };
                 _ -> go hints rest
               }
           })
    } in go initialHints ((:) root []);

  inferErasedHints :: Map String ((,) Int Int) ->
                      Map String ((,) Int Int) ->
                      IntMap ScalarHint ->
                      IR.CoreExpr -> IntMap ScalarHint;
  inferErasedHints = inferErasedHintsWithConTable IR.emptyConTable;

  canSkipWriteBarrier :: Map String ((,) Int Int) ->
                         Map String ((,) Int Int) ->
                         IntMap ScalarHint ->
                         Bool -> IR.CoreExpr -> Bool;
  canSkipWriteBarrier constructors families hints isProvenWhnf expr =
    if L.not isProvenWhnf
    then False
    else case exprHint constructors families hints expr of {
      Nothing -> False;
      Just hint -> isNurseryExemptHint hint
    };

  canUnboxScalarParam :: ScalarHint -> IntMap ScalarHint -> Bool -> Int -> Bool;
  canUnboxScalarParam expected hints isStrictInPrefix paramId =
    isStrictInPrefix && case IM.lookup paramId hints of { Just h -> eqScalarHint h expected; Nothing -> False };

  canUnboxDoubleParam :: IntMap ScalarHint -> Bool -> Int -> Bool;
  canUnboxDoubleParam = canUnboxScalarParam HintDouble;

  canUnboxIntParam :: IntMap ScalarHint -> Bool -> Int -> Bool;
  canUnboxIntParam = canUnboxScalarParam HintInt;

  canUnboxDoubleReturn :: Map String ((,) Int Int) ->
                          Map String ((,) Int Int) ->
                          IntMap ScalarHint ->
                          IR.CoreExpr -> Bool;
  canUnboxDoubleReturn constructors families hints body =
    case exprHint constructors families hints body of {
      Just HintDouble -> True;
      _ -> False
    }
}
