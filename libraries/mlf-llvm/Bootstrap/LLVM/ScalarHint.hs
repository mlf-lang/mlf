-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.ScalarHint
  (ScalarHint(..), eqScalarHint, meetHint,
   isNurseryExemptHint, isImmediateHint,
   extractCheckedHints, remapHints, copyHint,
   primitiveReturnHint, primitiveActionResultHint,
   exprHint, inferErasedHints,
   canSkipWriteBarrier, canUnboxDoubleParam, canUnboxDoubleReturn) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.Data as D;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.X.Syntax as X;
  import qualified Bootstrap.RuntimeIR as IR;

  -- Side-table representation hints keyed by XName identity.
  -- Preserves XErased, .mlfco, and canonicalErasedKey byte-for-byte.
  -- Polymorphic types (XVar/XForall/XApply/XBot) never receive a hint.
  data ScalarHint
    = HintInt
    | HintBool
    | HintDouble
    | HintImmCtor
    | HintSingleProd String Int;

  eqScalarHint :: ScalarHint -> ScalarHint -> Bool;
  eqScalarHint left right =
    case left of {
      HintInt ->
        case right of {
          HintInt -> True;
          _ -> False
        };
      HintBool ->
        case right of {
          HintBool -> True;
          _ -> False
        };
      HintDouble ->
        case right of {
          HintDouble -> True;
          _ -> False
        };
      HintImmCtor ->
        case right of {
          HintImmCtor -> True;
          _ -> False
        };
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

  -- Per runtime/mlf_runtime.c (tag_nursery_eligible == 0 for INTEGER,
  -- MLF_BOOLEAN, DOUBLE; immediates for small Int, Bool, nullary ctors),
  -- any evaluated WHNF value with one of these hints can never reside in
  -- the bump nursery. Unforced thunks CAN reside in the nursery, so callers
  -- must pair this with a WHNF proof before omitting @mlf.wb.slot.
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
      HintInt -> False;
      HintDouble -> False;
      HintSingleProd _ _ -> False
    };

  -- Pure value-producing primitives only. Monadic IO/ST primitives return
  -- action objects (NOT the yielded scalar) and therefore map to Nothing here.
  primitiveReturnHint :: Primitive -> Maybe ScalarHint;
  primitiveReturnHint p =
    case p of {
      PAddInt -> Just HintInt;
      PSubInt -> Just HintInt;
      PMulInt -> Just HintInt;
      PQuotInt -> Just HintInt;
      PRemInt -> Just HintInt;
      PAndInt -> Just HintInt;
      POrInt -> Just HintInt;
      PXorInt -> Just HintInt;
      PShiftLInt -> Just HintInt;
      PShiftRInt -> Just HintInt;
      PUnsignedShiftRInt -> Just HintInt;
      PCountLeadingZerosInt -> Just HintInt;
      PCountTrailingZerosInt -> Just HintInt;
      PPopCountInt -> Just HintInt;
      PReadInt -> Just HintInt;
      PStringLength -> Just HintInt;
      PStringUtf8Length -> Just HintInt;
      PStringCodeAt -> Just HintInt;
      PCharCode -> Just HintInt;
      PDoubleToBits -> Just HintInt;
      PIntegerToInt -> Just HintInt;
      PEqInt -> Just HintBool;
      PLtInt -> Just HintBool;
      PUnsignedLtInt -> Just HintBool;
      PEqString -> Just HintBool;
      PEqDouble -> Just HintBool;
      PLtDouble -> Just HintBool;
      PEqInteger -> Just HintBool;
      PLtInteger -> Just HintBool;
      PAddDouble -> Just HintDouble;
      PSubDouble -> Just HintDouble;
      PMulDouble -> Just HintDouble;
      PDivDouble -> Just HintDouble;
      PSqrtDouble -> Just HintDouble;
      PIntToDouble -> Just HintDouble;
      PReadDouble -> Just HintDouble;
      PDoubleFromBits -> Just HintDouble;
      PIntegerToDouble -> Just HintDouble;
      PIOReturn -> Nothing;
      PIOBind -> Nothing;
      PPutStr -> Nothing;
      PPutStrLn -> Nothing;
      PGetLine -> Nothing;
      PPrintInt -> Nothing;
      PConcatString -> Nothing;
      PShowInt -> Nothing;
      PIfThenElse -> Nothing;
      PFormatDouble -> Nothing;
      PNewIntArray -> Nothing;
      PReadIntArray -> Nothing;
      PWriteIntArray -> Nothing;
      PLengthIntArray -> Nothing;
      PNewDoubleArray -> Nothing;
      PReadDoubleArray -> Nothing;
      PWriteDoubleArray -> Nothing;
      PLengthDoubleArray -> Nothing;
      PNewByteArray -> Nothing;
      PReadByteArray -> Nothing;
      PWriteByteArray -> Nothing;
      PLengthByteArray -> Nothing;
      PByteArrayFromString -> Nothing;
      PPutBytes -> Nothing;
      PGetByteLine -> Nothing;
      PNewIntTable -> Nothing;
      PReadIntTable -> Nothing;
      PWriteIntTable -> Nothing;
      PStringSlice -> Nothing;
      PStringFromCode -> Nothing;
      PCompareString -> Nothing;
      PSeq -> Nothing;
      PPanic -> Nothing;
      PReadFile -> Nothing;
      PWriteFile -> Nothing;
      PFileExists -> Nothing;
      PCanonicalPath -> Nothing;
      PGetArgCount -> Nothing;
      PGetArg -> Nothing;
      PPutErr -> Nothing;
      PExitWith -> Nothing;
      PGetExecutablePath -> Nothing;
      PGetContents -> Nothing;
      PSTReturn -> Nothing;
      PSTBind -> Nothing;
      PRunST -> Nothing;
      PNewSTArray -> Nothing;
      PReadSTArray -> Nothing;
      PWriteSTArray -> Nothing;
      PLengthSTArray -> Nothing;
      PGetEnv -> Nothing;
      PSetEnv -> Nothing;
      PUnsetEnv -> Nothing;
      PRunProcess -> Nothing;
      PListDirectory -> Nothing;
      PDirectoryExists -> Nothing;
      PFileDigest -> Nothing;
      PAcquireFileLock -> Nothing;
      PReleaseFileLock -> Nothing;
      PProcessSupervisor -> Nothing;
      PAsyncScopeNew -> Nothing;
      PAsyncScopeClose -> Nothing;
      PAsyncNewCompletion -> Nothing;
      PAsyncResolveCompletion -> Nothing;
      PAsyncReadCompletion -> Nothing;
      PAsyncSubscribeCompletion -> Nothing;
      PAsyncSubscriptionStatus -> Nothing;
      PAsyncCancelSubscription -> Nothing;
      PAsyncStep -> Nothing;
      PAsyncEnqueue -> Nothing;
      PAsyncDelay -> Nothing;
      PAsyncWait -> Nothing;
      PTextToChars -> Nothing;
      PTextFromChars -> Nothing;
      PCharFromCode -> Nothing;
      PUserError -> Nothing;
      PIOError -> Nothing;
      PCatchIOError -> Nothing;
      PIOErrorString -> Nothing;
      PEmptyCallStack -> Nothing;
      PPushCallStack -> Nothing;
      PPrettyCallStack -> Nothing;
      PIOErrorWithStack -> Nothing;
      PConcatStringList -> Nothing;
      PIntToInteger -> Nothing;
      PAddInteger -> Nothing;
      PSubInteger -> Nothing;
      PMulInteger -> Nothing;
      PQuotInteger -> Nothing;
      PRemInteger -> Nothing;
      PShowInteger -> Nothing;
      PReadInteger -> Nothing;
      PReadByteFileOrError -> Nothing;
      PWriteByteFileOrError -> Nothing;
      PByteArrayDigest -> Nothing;
      PFreezeSTArray -> Nothing;
      PSTToIO -> Nothing;
      PByteArrayCRC32 -> Nothing;
      PPackStringFields -> Nothing;
      PByteArrayEqual -> Nothing
    };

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
      PIOReturn -> Nothing;
      PIOBind -> Nothing;
      PGetLine -> Nothing;
      PConcatString -> Nothing;
      PShowInt -> Nothing;
      PAddInt -> Nothing;
      PSubInt -> Nothing;
      PEqInt -> Nothing;
      PLtInt -> Nothing;
      PEqString -> Nothing;
      PIfThenElse -> Nothing;
      PMulInt -> Nothing;
      PQuotInt -> Nothing;
      PRemInt -> Nothing;
      PReadInt -> Nothing;
      PAddDouble -> Nothing;
      PSubDouble -> Nothing;
      PMulDouble -> Nothing;
      PDivDouble -> Nothing;
      PSqrtDouble -> Nothing;
      PEqDouble -> Nothing;
      PLtDouble -> Nothing;
      PIntToDouble -> Nothing;
      PFormatDouble -> Nothing;
      PNewIntArray -> Nothing;
      PNewDoubleArray -> Nothing;
      PNewByteArray -> Nothing;
      PByteArrayFromString -> Nothing;
      PGetByteLine -> Nothing;
      PNewIntTable -> Nothing;
      PReadIntTable -> Nothing;
      PAndInt -> Nothing;
      PStringLength -> Nothing;
      PStringCodeAt -> Nothing;
      PStringSlice -> Nothing;
      PStringFromCode -> Nothing;
      PCompareString -> Nothing;
      PReadDouble -> Nothing;
      PDoubleToBits -> Nothing;
      PDoubleFromBits -> Nothing;
      PSeq -> Nothing;
      PPanic -> Nothing;
      PReadFile -> Nothing;
      PCanonicalPath -> Nothing;
      PGetArg -> Nothing;
      PExitWith -> Nothing;
      PGetExecutablePath -> Nothing;
      PGetContents -> Nothing;
      PSTReturn -> Nothing;
      PSTBind -> Nothing;
      PRunST -> Nothing;
      PNewSTArray -> Nothing;
      PReadSTArray -> Nothing;
      PGetEnv -> Nothing;
      PRunProcess -> Nothing;
      PListDirectory -> Nothing;
      PFileDigest -> Nothing;
      PAcquireFileLock -> Nothing;
      PProcessSupervisor -> Nothing;
      PAsyncScopeNew -> Nothing;
      PAsyncScopeClose -> Nothing;
      PAsyncNewCompletion -> Nothing;
      PAsyncResolveCompletion -> Nothing;
      PAsyncReadCompletion -> Nothing;
      PAsyncSubscribeCompletion -> Nothing;
      PAsyncSubscriptionStatus -> Nothing;
      PAsyncCancelSubscription -> Nothing;
      PAsyncStep -> Nothing;
      PAsyncEnqueue -> Nothing;
      PAsyncDelay -> Nothing;
      PAsyncWait -> Nothing;
      PTextToChars -> Nothing;
      PTextFromChars -> Nothing;
      PCharCode -> Nothing;
      PCharFromCode -> Nothing;
      PUserError -> Nothing;
      PIOError -> Nothing;
      PCatchIOError -> Nothing;
      PIOErrorString -> Nothing;
      PEmptyCallStack -> Nothing;
      PPushCallStack -> Nothing;
      PPrettyCallStack -> Nothing;
      PIOErrorWithStack -> Nothing;
      PConcatStringList -> Nothing;
      POrInt -> Nothing;
      PXorInt -> Nothing;
      PShiftLInt -> Nothing;
      PShiftRInt -> Nothing;
      PUnsignedShiftRInt -> Nothing;
      PCountLeadingZerosInt -> Nothing;
      PCountTrailingZerosInt -> Nothing;
      PPopCountInt -> Nothing;
      PIntToInteger -> Nothing;
      PIntegerToInt -> Nothing;
      PAddInteger -> Nothing;
      PSubInteger -> Nothing;
      PMulInteger -> Nothing;
      PQuotInteger -> Nothing;
      PRemInteger -> Nothing;
      PEqInteger -> Nothing;
      PLtInteger -> Nothing;
      PShowInteger -> Nothing;
      PReadInteger -> Nothing;
      PIntegerToDouble -> Nothing;
      PUnsignedLtInt -> Nothing;
      PReadByteFileOrError -> Nothing;
      PWriteByteFileOrError -> Nothing;
      PByteArrayDigest -> Nothing;
      PFreezeSTArray -> Nothing;
      PSTToIO -> Nothing;
      PPackStringFields -> Nothing;
      PStringUtf8Length -> Nothing
    };

  data TypeHintIndex =
    TypeHintIndex
      (Map String ScalarHint)
      (Map String ([] (Maybe ScalarHint)));

  baseTypeHints :: Map String ScalarHint;
  baseTypeHints =
    M.fromList compareString
      [ (,) "Int" HintInt
      , (,) "Bool" HintBool
      , (,) "Double" HintDouble
      , (,) "()" HintImmCtor
      ];

  classifyDataDecl :: DataDecl -> Maybe ScalarHint;
  classifyDataDecl decl =
    let {
      ctors = D.datatypeConstructors decl
    } in
    case ctors of {
      [] -> Nothing;
      (:) (ConstructorDecl name fields) [] ->
        let { arity = L.length fields } in
        if arity == 0
        then Just HintImmCtor
        else if arity <= 4
             then Just (HintSingleProd name arity)
             else Nothing;
      _ ->
        if L.all (\c -> L.null (D.constructorFields c)) ctors
        then Just HintImmCtor
        else Nothing
    };

  classifyField :: Map String ScalarHint -> Field -> Maybe ScalarHint;
  classifyField typeHints field =
    case field of {
      Applied name _ -> M.lookup compareString name typeHints;
      Parameter _ -> Nothing;
      Function _ _ -> Nothing;
      Application _ _ -> Nothing;
      Quantified _ _ _ -> Nothing
    };

  buildTypeHintIndex :: [] DataDecl -> TypeHintIndex;
  buildTypeHintIndex userDecls =
    let {
      builtinNames =
        S.fromList compareString
          (L.append (M.keys D.primitiveKinds) (L.map D.datatypeName D.builtinDeclarations));
      allDecls =
        L.append D.builtinDeclarations
          (L.filter (\d -> L.not (S.member compareString (D.datatypeName d) builtinNames)) userDecls);
      typeHints =
        L.foldlStrict
          (\acc decl ->
             case classifyDataDecl decl of {
               Nothing -> acc;
               Just hint ->
                 let { next = M.insert compareString (D.datatypeName decl) hint acc } in
                 seq next next
             })
          baseTypeHints
          allDecls;
      ctorFieldHints =
        L.foldlStrict
          (\acc decl ->
             L.foldlStrict
               (\m (ConstructorDecl cname fields) ->
                  let {
                    hints = L.map (classifyField typeHints) fields;
                    next = M.insert compareString cname hints m
                  } in seq next next)
               acc
               (D.datatypeConstructors decl))
          M.empty
          allDecls
    } in TypeHintIndex typeHints ctorFieldHints;

  classifyXType :: Map String ScalarHint -> XType -> Maybe ScalarHint;
  classifyXType typeHints ty =
    case ty of {
      XCon name _ -> M.lookup compareString name typeHints;
      XVar _ -> Nothing;
      XBot -> Nothing;
      XBotKind _ -> Nothing;
      XArrow _ _ -> Nothing;
      XApply _ _ -> Nothing;
      XForall _ _ _ -> Nothing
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

  -- Tail-recursive worklist extraction over XTerm (O(1) stack on deep XLet spines).
  data ExtractWork = ExtractTerm TypeHintIndex XTerm;

  xTermAppHead :: XTerm -> [] XTerm -> (,) XTerm ([] XTerm);
  xTermAppHead term args =
    case term of {
      XApp f a -> xTermAppHead f ((:) a args);
      XTypeApp f _ -> xTermAppHead f args;
      XTypeAbs _ _ f -> xTermAppHead f args;
      _ -> (,) term args
    };

  quickXTermHint :: TypeHintIndex -> IntMap ScalarHint -> XTerm -> Maybe ScalarHint;
  quickXTermHint idx@(TypeHintIndex typeHints _) hints term =
    case term of {
      XVarTerm n -> IM.lookup (X.nameId n) hints;
      XIntTerm _ -> Just HintInt;
      XDoubleTerm _ -> Just HintDouble;
      XBoolTerm _ -> Just HintBool;
      XCase _ resultTy _ -> classifyXType typeHints resultTy;
      XTypeAbs _ _ body -> quickXTermHint idx hints body;
      XTypeApp body _ -> quickXTermHint idx hints body;
      XWithData _ body -> quickXTermHint idx hints body;
      XApp _ _ ->
        case xTermAppHead term [] of {
          (,) (XPrimitive PIfThenElse _) [_, yes, no] ->
            meetHint (quickXTermHint idx hints yes) (quickXTermHint idx hints no);
          (,) (XPrimitive PSeq _) [_, next] ->
            quickXTermHint idx hints next;
          (,) (XPrimitive p _) args ->
            if L.length args == P.primitiveArity p
            then primitiveReturnHint p
            else Nothing;
          _ -> Nothing
        };
      _ -> Nothing
    };

  extractCheckedHints :: [] DataDecl -> XTerm -> IntMap ScalarHint;
  extractCheckedHints initialDecls root =
    let {
      initialIndex = buildTypeHintIndex initialDecls;
      bindPattern ctorHints scrutHint pat acc =
        case pat of {
          XDefaultPattern Nothing -> acc;
          XDefaultPattern (Just n) -> recordHint (X.nameId n) scrutHint acc;
          XConstructorPattern cname fields ->
            let {
              fhints = M.findWithDefault compareString [] cname ctorHints
            } in
            L.foldlStrict
              (\st ((,) opt mh) ->
                 case opt of {
                   Nothing -> st;
                   Just n -> recordHint (X.nameId n) mh st
                 })
              acc
              (L.zip fields fhints)
        };
      go acc work =
        seq acc
          (case work of {
             [] ->
               case acc of {
                 HintAcc hints _ -> hints
               };
             (:) (ExtractTerm idx@(TypeHintIndex typeHints ctorHints) term) rest ->
               case term of {
                 XWithData ds body ->
                   let { nextIdx = buildTypeHintIndex (L.append initialDecls ds) } in
                   go acc ((:) (ExtractTerm nextIdx body) rest);
                 XAbs binder ty body ->
                   let { nextAcc = recordHint (X.nameId binder) (classifyXType typeHints ty) acc } in
                   go nextAcc ((:) (ExtractTerm idx body) rest);
                 XLet binder rhs body ->
                   let {
                     curHints = case acc of { HintAcc h _ -> h };
                     nextAcc = recordHint (X.nameId binder) (quickXTermHint idx curHints rhs) acc
                   } in
                   go nextAcc ((:) (ExtractTerm idx rhs) ((:) (ExtractTerm idx body) rest));
                 XLetRec defs body ->
                   let {
                     nextAcc =
                       L.foldlStrict
                         (\st ((,,) n ty _) -> recordHint (X.nameId n) (classifyXType typeHints ty) st)
                         acc
                         defs;
                     nextWork =
                       L.foldr
                         (\((,,) _ _ rhs) w -> (:) (ExtractTerm idx rhs) w)
                         ((:) (ExtractTerm idx body) rest)
                         defs
                   } in
                   go nextAcc nextWork;
                 XCase scrut _ alts ->
                   let {
                     curHints = case acc of { HintAcc h _ -> h };
                     scrutHint = quickXTermHint idx curHints scrut;
                     nextAcc =
                       L.foldlStrict
                         (\st (XAlternative pat _) -> bindPattern ctorHints scrutHint pat st)
                         acc
                         alts;
                     nextWork =
                       L.foldr
                         (\(XAlternative _ body) w -> (:) (ExtractTerm idx body) w)
                         rest
                         alts
                   } in
                   go nextAcc ((:) (ExtractTerm idx scrut) nextWork);
                 XApp f a ->
                   go acc ((:) (ExtractTerm idx f) ((:) (ExtractTerm idx a) rest));
                 XTypeAbs _ _ body ->
                   go acc ((:) (ExtractTerm idx body) rest);
                 XTypeApp body _ ->
                   go acc ((:) (ExtractTerm idx body) rest);
                 XInstantiationSpine _ rows ->
                   let {
                     nextWork =
                       L.foldr
                         (\((,,) _ _ arg) w -> (:) (ExtractTerm idx arg) w)
                         rest
                         rows
                   } in
                   go acc nextWork;
                 XProjection _ _ -> go acc rest;
                 XVarTerm _ -> go acc rest;
                 XIntTerm _ -> go acc rest;
                 XDoubleTerm _ -> go acc rest;
                 XBoolTerm _ -> go acc rest;
                 XStringTerm _ -> go acc rest;
                 XPrimitive _ _ -> go acc rest;
                 XConstructor _ _ -> go acc rest
               }
           })
    } in go (HintAcc IM.empty IS.empty) ((:) (ExtractTerm initialIndex root) []);

  -- Remap hints across Optimize.hs alpha-renaming / 0-based renumbering.
  -- newToOld maps each post-optimization binder identity to its source binder identity.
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

  -- Incremental helper for Optimize.hs Fresh/copyInt binder cloning.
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

  -- Monadic action expression -> scalar hint of the yielded value on bind.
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
            if L.length args == P.primitiveArity p
            then primitiveActionResultHint p
            else Nothing;
          _ -> Nothing
        }
    };

  exprHint :: Map String ((,) Int Int) ->
              Map String ((,) Int Int) ->
              IntMap ScalarHint ->
              IR.CoreExpr -> Maybe ScalarHint;
  exprHint constructors families hints term =
    case term of {
      IR.CVar n -> IM.lookup (X.nameId n) hints;
      IR.CInt _ -> Just HintInt;
      IR.CDouble _ -> Just HintDouble;
      IR.CBool _ -> Just HintBool;
      IR.CString _ -> Nothing;
      IR.CCon c -> constructorHint constructors families c 0;
      IR.CLet n _ rhs body ->
        let {
          nextHints =
            case exprHint constructors families hints rhs of {
              Nothing -> hints;
              Just h -> IM.insert (X.nameId n) h hints
            }
        } in exprHint constructors families nextHints body;
      IR.CLetRec _ body -> exprHint constructors families hints body;
      IR.CJoin _ _ _ rhs _ -> exprHint constructors families hints rhs;
      IR.CJoinRec _ defs _ ->
        case defs of {
          [] -> Nothing;
          (:) ((,,) _ _ firstBody) rest ->
            L.foldlStrict
              (\acc ((,,) _ _ armBody) ->
                 meetHint acc (exprHint constructors families hints armBody))
              (exprHint constructors families hints firstBody)
              rest
        };
      IR.CJump _ _ -> Nothing;
      IR.CCase scrut _ _ alts ->
        case IR.isSeqCore term of {
          Just ((,) _ next) -> exprHint constructors families hints next;
          Nothing ->
            case alts of {
              [] -> Nothing;
              (:) (IR.CoreAlt _ firstBody) rest ->
                L.foldlStrict
                  (\acc (IR.CoreAlt _ armBody) ->
                     meetHint acc (exprHint constructors families hints armBody))
                  (exprHint constructors families hints firstBody)
                  rest
            }
        };
      IR.CApp _ _ ->
        case IR.applications term of {
          (,) (IR.CCon c) args ->
            constructorHint constructors families c (L.length args);
          (,) (IR.CPrim PIfThenElse) [_, yes, no] ->
            meetHint (exprHint constructors families hints yes)
              (exprHint constructors families hints no);
          (,) (IR.CPrim PSeq) [_, next] ->
            exprHint constructors families hints next;
          (,) (IR.CPrim p) args ->
            if L.length args == P.primitiveArity p
            then primitiveReturnHint p
            else Nothing;
          _ -> Nothing
        };
      IR.CLam _ _ _ -> Nothing;
      IR.CPrim _ -> Nothing;
      IR.CHole _ -> Nothing
    };

  -- Monomorphic operand scalar hints for checked primitives.
  -- Polymorphic operand positions (e.g. PSeq, PIfThenElse branches, PWriteSTArray value,
  -- PIOReturn/PSTReturn) ALWAYS map to Nothing so polymorphic variables never receive a hint.
  primitiveArgHints :: Primitive -> [] (Maybe ScalarHint);
  primitiveArgHints p =
    case p of {
      PAddDouble -> [Just HintDouble, Just HintDouble];
      PSubDouble -> [Just HintDouble, Just HintDouble];
      PMulDouble -> [Just HintDouble, Just HintDouble];
      PDivDouble -> [Just HintDouble, Just HintDouble];
      PEqDouble -> [Just HintDouble, Just HintDouble];
      PLtDouble -> [Just HintDouble, Just HintDouble];
      PSqrtDouble -> [Just HintDouble];
      PDoubleToBits -> [Just HintDouble];
      PFormatDouble -> [Just HintInt, Just HintDouble];
      PNewDoubleArray -> [Just HintInt, Just HintDouble];
      PReadDoubleArray -> [Nothing, Just HintInt];
      PWriteDoubleArray -> [Nothing, Just HintInt, Just HintDouble];
      PAddInt -> [Just HintInt, Just HintInt];
      PSubInt -> [Just HintInt, Just HintInt];
      PMulInt -> [Just HintInt, Just HintInt];
      PQuotInt -> [Just HintInt, Just HintInt];
      PRemInt -> [Just HintInt, Just HintInt];
      PAndInt -> [Just HintInt, Just HintInt];
      POrInt -> [Just HintInt, Just HintInt];
      PXorInt -> [Just HintInt, Just HintInt];
      PShiftLInt -> [Just HintInt, Just HintInt];
      PShiftRInt -> [Just HintInt, Just HintInt];
      PUnsignedShiftRInt -> [Just HintInt, Just HintInt];
      PEqInt -> [Just HintInt, Just HintInt];
      PLtInt -> [Just HintInt, Just HintInt];
      PUnsignedLtInt -> [Just HintInt, Just HintInt];
      PCountLeadingZerosInt -> [Just HintInt];
      PCountTrailingZerosInt -> [Just HintInt];
      PPopCountInt -> [Just HintInt];
      PIntToDouble -> [Just HintInt];
      PIntToInteger -> [Just HintInt];
      PShowInt -> [Just HintInt];
      PPrintInt -> [Just HintInt];
      PCharFromCode -> [Just HintInt];
      PStringFromCode -> [Just HintInt];
      PDoubleFromBits -> [Just HintInt];
      PExitWith -> [Just HintInt];
      PNewIntArray -> [Just HintInt, Just HintInt];
      PReadIntArray -> [Nothing, Just HintInt];
      PWriteIntArray -> [Nothing, Just HintInt, Just HintInt];
      PNewByteArray -> [Just HintInt, Just HintInt];
      PReadByteArray -> [Nothing, Just HintInt];
      PWriteByteArray -> [Nothing, Just HintInt, Just HintInt];
      PNewSTArray -> [Just HintInt, Nothing];
      PReadSTArray -> [Nothing, Just HintInt];
      PWriteSTArray -> [Nothing, Just HintInt, Nothing];
      PReadIntTable -> [Nothing, Just HintInt];
      PWriteIntTable -> [Nothing, Just HintInt, Just HintInt];
      PIfThenElse -> [Just HintBool, Nothing, Nothing];
      _ -> []
    };

  -- O(1)-stack pass recovering monomorphic Double/Int/Bool hints for binders
  -- cloned by Optimize.hs when they flow into monomorphic primitive operands.
  collectPrimArgHints :: IntMap ScalarHint -> IR.CoreExpr -> IntMap ScalarHint;
  collectPrimArgHints seedHints root =
    let {
      seedAcc = HintAcc seedHints (IS.fromList (IM.keys seedHints));
      recordOperands acc primHints args =
        L.foldlStrict
          (\st ((,) mh arg) ->
             case (,) mh arg of {
               (,) (Just h) (IR.CVar n) -> recordHint (X.nameId n) (Just h) st;
               _ -> st
             })
          acc
          (L.zip primHints args);
      go acc work =
        seq acc
          (case work of {
             [] ->
               case acc of {
                 HintAcc hints _ -> hints
               };
             (:) term rest ->
               case term of {
                 IR.CLet _ _ rhs body -> go acc ((:) rhs ((:) body rest));
                 IR.CLetRec defs body ->
                   go acc (L.foldr (\((,,) _ _ rhs) w -> (:) rhs w) ((:) body rest) defs);
                 IR.CLam _ _ body -> go acc ((:) body rest);
                 IR.CJoin _ _ _ rhs body -> go acc ((:) rhs ((:) body rest));
                 IR.CJoinRec _ defs body ->
                   go acc (L.foldr (\((,,) _ _ rhs) w -> (:) rhs w) ((:) body rest) defs);
                 IR.CJump _ args -> go acc (L.append args rest);
                 IR.CCase scrut _ _ alts ->
                   go acc ((:) scrut (L.foldr (\(IR.CoreAlt _ b) w -> (:) b w) rest alts));
                 IR.CApp _ _ ->
                   case IR.applications term of {
                     (,) (IR.CPrim p) args ->
                       let {
                         pHints = primitiveArgHints p;
                         acc1 =
                           if L.not (L.null pHints) && L.length args == P.primitiveArity p
                           then recordOperands acc pHints args
                           else acc
                       } in go acc1 (L.append args rest);
                     (,) head args ->
                       let {
                         nextWork =
                           case head of {
                             IR.CApp _ _ -> L.append args rest;
                             _ -> (:) head (L.append args rest)
                           }
                       } in go acc nextWork
                   };
                 IR.CVar _ -> go acc rest;
                 IR.CInt _ -> go acc rest;
                 IR.CDouble _ -> go acc rest;
                 IR.CBool _ -> go acc rest;
                 IR.CString _ -> go acc rest;
                 IR.CPrim _ -> go acc rest;
                 IR.CHole _ -> go acc rest;
                 IR.CCon _ -> go acc rest
               }
           })
    } in go seedAcc ((:) root []);

  -- Post-optimization forward refinement over CoreExpr (strict worklist, O(1) stack).
  -- Never invents hints for polymorphic lambda parameters; only refines lets,
  -- monadic bind continuations, and monomorphic primitive operands.
  inferErasedHints :: Map String ((,) Int Int) ->
                      Map String ((,) Int Int) ->
                      IntMap ScalarHint ->
                      IR.CoreExpr -> IntMap ScalarHint;
  inferErasedHints constructors families seedHints root =
    let {
      seededHints = collectPrimArgHints seedHints root;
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
      go hints work =
        seq hints
          (case work of {
             [] -> hints;
             (:) term rest ->
               case term of {
                 IR.CLet n _ rhs body ->
                   let {
                     hints1 = addHint (X.nameId n) (exprHint constructors families hints rhs) hints
                   } in go hints1 ((:) rhs ((:) body rest));
                 IR.CLetRec defs body ->
                   let {
                     nextWork = L.foldr (\((,,) _ _ rhs) w -> (:) rhs w) ((:) body rest) defs
                   } in go hints nextWork;
                 IR.CLam _ _ body ->
                   go hints ((:) body rest);
                 IR.CJoin _ _ _ rhs body ->
                   go hints ((:) rhs ((:) body rest));
                 IR.CJoinRec _ defs body ->
                   go hints (L.foldr (\((,,) _ _ rhs) w -> (:) rhs w) ((:) body rest) defs);
                 IR.CJump _ args ->
                   go hints (L.append args rest);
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
                     nextWork =
                       L.foldr (\(IR.CoreAlt _ b) w -> (:) b w) rest alts
                   } in go hints1 ((:) scrut nextWork);
                 IR.CApp _ _ ->
                   case IR.applications term of {
                     (,) (IR.CPrim PIOBind) [act, lam] ->
                       case lam of {
                         IR.CLam n _ body ->
                           let {
                             hints1 = addHint (X.nameId n) (actionYieldHint constructors families hints act) hints
                           } in go hints1 ((:) act ((:) body rest));
                         _ -> go hints ((:) act ((:) lam rest))
                       };
                     (,) (IR.CPrim PSTBind) [act, lam] ->
                       case lam of {
                         IR.CLam n _ body ->
                           let {
                             hints1 = addHint (X.nameId n) (actionYieldHint constructors families hints act) hints
                           } in go hints1 ((:) act ((:) body rest));
                         _ -> go hints ((:) act ((:) lam rest))
                       };
                     (,) head args ->
                       let {
                         nextWork =
                           case head of {
                             IR.CApp _ _ -> L.append args rest;
                             _ -> (:) head (L.append args rest)
                           }
                       } in go hints nextWork
                   };
                 IR.CVar _ -> go hints rest;
                 IR.CInt _ -> go hints rest;
                 IR.CDouble _ -> go hints rest;
                 IR.CBool _ -> go hints rest;
                 IR.CString _ -> go hints rest;
                 IR.CPrim _ -> go hints rest;
                 IR.CHole _ -> go hints rest;
                 IR.CCon _ -> go hints rest
               }
           })
    } in go seededHints ((:) root []);

  -- Pure Codegen safety queries (zero-conflict seams for Phase 2B).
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

  canUnboxDoubleParam :: IntMap ScalarHint -> Bool -> Int -> Bool;
  canUnboxDoubleParam hints isStrictInPrefix paramId =
    if L.not isStrictInPrefix
    then False
    else case IM.lookup paramId hints of {
      Just HintDouble -> True;
      _ -> False
    };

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
