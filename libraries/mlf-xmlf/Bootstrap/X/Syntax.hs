-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.X.Syntax where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.RuntimeIR as IR;
  import Bootstrap.Kind;
  nameId (XName i _) = i;
  nameHint (XName _ hint) = hint;
  compareName a b =
    if (nameId a < nameId b) then (0 - 1) else if (nameId a == nameId b) then 0 else 1;
  equalName a b = (nameId a == nameId b);
  patternNames :: XPattern -> [] XName;
  patternNames (XConstructorPattern _ ns) = L.catMaybes ns;
  patternNames (XDefaultPattern n) = L.maybeToList n;
  compose :: XComputation -> XComputation -> XComputation;
  compose XRefl b = b;
  compose a XRefl = a;
  compose a b = XThen a b;
  instantiate :: XTerm -> XComputation -> XTerm;
  instantiate t XRefl = t;
  instantiate (XTypeApp t a) b = XTypeApp t (compose a b);
  instantiate t p = XTypeApp t p;
  typeApplication t = XThen (XInner (XBottom t)) XElim;
  -- A projection has independent argument types. A nonfinal lambda's
  -- result is abstracted at the exact type of the remaining projection.
  projectionParts :: [] ((,,) XName XTyVar (Maybe XTyVar)) -> XName -> Either String ((,) XType XTerm);
  projectionParts rows selected = case L.find (\((,,) n _ _) -> equalName n selected) rows of {
    Nothing -> Left "projection does not return one of its parameters";
    Just ((,,) _ chosen _) -> let {
      build binders = case binders of {
        [(,,) n a Nothing] -> Right ((,) (XForall a XBot (XArrow (XVar a) (XVar chosen)))
          (XTypeAbs a XBot (XAbs n (XVar a) (XVarTerm selected))));
        (:) ((,,) n a (Just r)) rest -> do {
          (,) ty body <- build rest;
          Right ((,) (XForall a XBot (XForall r ty (XArrow (XVar a) (XVar r))))
            (XTypeAbs a XBot (XTypeAbs r ty (XAbs n (XVar a) (XTypeApp body (XHyp r))))))
        };
        _ -> Left "malformed projection parameter spine"
      }
    } in build rows
  };
  expandProjection rows selected = case projectionParts rows selected of {
    Right ((,) _ term) -> term;
    Left e -> panic e
  };
  mapProjection name variable rows selected = XProjection (L.map
    (\((,,) n a r) -> (,,) (name n) (variable a) (L.mapOptional variable r)) rows) (name selected);
  foldProjectionIdentities :: forall a. (Int -> a -> a) ->
    [] ((,,) XName XTyVar (Maybe XTyVar)) -> XName -> a -> a;
  foldProjectionIdentities add rows selected initial = let {
    step seen ((,,) n arg result) = let { current = add ((\(XTyVar id) -> id) arg) (add (nameId n) seen) }
      in case result of { Nothing -> current; Just r -> add ((\(XTyVar id) -> id) r) current }
  } in add (nameId selected) (L.foldl step initial rows);
  expandInstantiationSpine :: XName -> [] ((,,) String Bool XTerm) -> XTerm;
  expandInstantiationSpine name rows = let {
    step head ((,,) constructor result arg) = let {
      first = XInner (XBottom (XCon constructor []));
      proof = XThen first (if result then XThen XElim XElim else XElim)
    } in XApp (XTypeApp head proof) arg
  } in L.foldl step (XVarTerm name) rows;
  -- The packed row carries exactly its own proof. Disallow nested operand
  -- proofs so graph readers need no second normalization pass over a row.
  plainSpineOperand :: XTerm -> Bool;
  plainSpineOperand term = case term of {
    XApp f a -> plainSpineOperand f && plainSpineOperand a;
    XVarTerm _ -> True;
    XIntTerm _ -> True; XDoubleTerm _ -> True;
    XBoolTerm _ -> True; XStringTerm _ -> True;
    XPrimitive _ _ -> True; XConstructor _ _ -> True;
    _ -> False
  };
  -- Polymorphic boundary guard (RFC Pillar 3 M2.5b): ONLY monomorphic nullary
  -- Int/Double/Bool map to scalar RuntimeRep. Every XVar, XForall (including
  -- bounded forall a >= Int), XBot, XBotKind, XArrow, XApply, parameterized
  -- XCon, or ADT conservatively stays IR.RepPtr.
  typeToRep :: XType -> IR.RuntimeRep;
  typeToRep ty =
    case ty of {
      XCon name [] ->
        if eqString name "Int"
        then IR.RepInt
        else if eqString name "Double"
             then IR.RepDouble
             else if eqString name "Bool"
                  then IR.RepBool
                  else IR.RepPtr;
      _ -> IR.RepPtr
    };

  -- Pure value-producing monomorphic scalar primitives only. Monadic IO/ST
  -- primitives return action values and therefore stay IR.RepPtr.
  primitiveReturnRep :: Primitive -> IR.RuntimeRep;
  primitiveReturnRep p =
    case p of {
      PAddInt -> IR.RepInt;
      PSubInt -> IR.RepInt;
      PMulInt -> IR.RepInt;
      PQuotInt -> IR.RepInt;
      PRemInt -> IR.RepInt;
      PAndInt -> IR.RepInt;
      POrInt -> IR.RepInt;
      PXorInt -> IR.RepInt;
      PShiftLInt -> IR.RepInt;
      PShiftRInt -> IR.RepInt;
      PUnsignedShiftRInt -> IR.RepInt;
      PCountLeadingZerosInt -> IR.RepInt;
      PCountTrailingZerosInt -> IR.RepInt;
      PPopCountInt -> IR.RepInt;
      PReadInt -> IR.RepInt;
      PStringLength -> IR.RepInt;
      PStringUtf8Length -> IR.RepInt;
      PStringCodeAt -> IR.RepInt;
      PCharCode -> IR.RepInt;
      PDoubleToBits -> IR.RepInt;
      PIntegerToInt -> IR.RepInt;
      PEqInt -> IR.RepBool;
      PLtInt -> IR.RepBool;
      PUnsignedLtInt -> IR.RepBool;
      PEqString -> IR.RepBool;
      PEqDouble -> IR.RepBool;
      PLtDouble -> IR.RepBool;
      PEqInteger -> IR.RepBool;
      PLtInteger -> IR.RepBool;
      PAddDouble -> IR.RepDouble;
      PSubDouble -> IR.RepDouble;
      PMulDouble -> IR.RepDouble;
      PDivDouble -> IR.RepDouble;
      PSqrtDouble -> IR.RepDouble;
      PIntToDouble -> IR.RepDouble;
      PReadDouble -> IR.RepDouble;
      PDoubleFromBits -> IR.RepDouble;
      PIntegerToDouble -> IR.RepDouble;
      _ -> IR.RepPtr
    };

  -- O(1) shallow rep inference for unannotated XLet bindings and PSeq results
  -- (never walks nested CLet spines so #184 deep spines stay linear).
  inferAtomRep :: IntMap IR.RuntimeRep -> IR.CoreExpr -> IR.RuntimeRep;
  inferAtomRep env expr =
    case expr of {
      IR.CVar n -> IM.findWithDefault IR.RepPtr (nameId n) env;
      IR.CInt _ -> IR.RepInt;
      IR.CDouble _ -> IR.RepDouble;
      IR.CBool _ -> IR.RepBool;
      IR.CCase _ _ resRep _ -> resRep;
      _ -> IR.RepPtr
    };

  inferLetRep :: IntMap IR.RuntimeRep -> IR.CoreExpr -> IR.RuntimeRep;
  inferLetRep env expr =
    case expr of {
      IR.CApp _ _ ->
        case IR.applications expr of {
          (,) (IR.CPrim PIfThenElse) ((:) _ ((:) yes ((:) no []))) ->
            let { rYes = inferAtomRep env yes; rNo = inferAtomRep env no } in
            if IR.eqRuntimeRep rYes rNo then rYes else IR.RepPtr;
          (,) (IR.CPrim PSeq) ((:) _ ((:) next [])) -> inferAtomRep env next;
          (,) (IR.CPrim p) args ->
            if L.length args == P.primitiveArity p
            then primitiveReturnRep p
            else IR.RepPtr;
          _ -> IR.RepPtr
        };
      _ -> inferAtomRep env expr
    };

  eraseWithRep :: Map XName IR.RuntimeRep -> XTerm -> IR.CoreExpr;
  eraseWithRep initialEnv root =
    let {
      bindRep n rep env =
        seq rep (let { env' = IM.insert (nameId n) rep env } in seq env' env');
      env0 =
        L.foldlStrict
          (\m ((,) n rep) -> bindRep n rep m)
          IM.empty
          (M.toList initialEnv);
      go env term =
        case term of {
          XVarTerm n -> IR.CVar n;
          XAbs n ty b ->
            let {
              r = typeToRep ty;
              env' = bindRep n r env
            } in seq env' (IR.CLam n r (go env' b));
          XApp f a ->
            let { f' = go env f; a' = go env a } in
            case f' of {
              IR.CApp (IR.CPrim PSeq) first ->
                IR.mkSeqCore (inferLetRep env a') first a';
              _ -> IR.CApp f' a'
            };
          -- Never specialize XVar a from bound (a >= Int may instantiate to XBot).
          XTypeAbs _ _ b -> go env b;
          -- Projection parameters are polymorphic XVar variables -> always RepPtr.
          XProjection rows selected ->
            L.foldr (\((,,) n _ _) acc -> IR.CLam n IR.RepPtr acc) (IR.CVar selected) rows;
          XTypeApp a _ -> go env a;
          XInstantiationSpine name rows ->
            L.foldl
              (\head ((,,) _ _ operand) ->
                 let { a' = go env operand } in
                 case head of {
                   IR.CApp (IR.CPrim PSeq) first ->
                     IR.mkSeqCore (inferLetRep env a') first a';
                   _ -> IR.CApp head a'
                 })
              (IR.CVar name)
              rows;
          XLet n a b ->
            let {
              a' = go env a;
              r = inferLetRep env a';
              env' = bindRep n r env
            } in seq env' (IR.CLet n r a' (go env' b));
          XLetRec ds b ->
            let {
              env' =
                L.foldlStrict
                  (\m ((,,) n ty _) -> bindRep n (typeToRep ty) m)
                  env
                  ds;
              defs' =
                L.map (\((,,) n ty a) -> (,,) n (typeToRep ty) (go env' a)) ds
            } in seq env' (IR.mkLetRec defs' (go env' b));
          XIntTerm i -> IR.CInt i;
          XDoubleTerm d -> IR.CDouble d;
          XBoolTerm b -> IR.CBool b;
          XStringTerm s -> IR.CString s;
          XPrimitive p _ -> IR.CPrim p;
          XConstructor c _ -> IR.CCon c;
          XCase a resTy alternatives ->
            let {
              a' = go env a;
              scrutRep = inferLetRep env a';
              resRep = typeToRep resTy;
              eraseAlt (XAlternative pat body) =
                let {
                  altEnv =
                    case pat of {
                      XDefaultPattern Nothing -> env;
                      XDefaultPattern (Just n) -> bindRep n scrutRep env;
                      XConstructorPattern _ fields ->
                        L.foldlStrict
                          (\m opt ->
                             case opt of {
                               Nothing -> m;
                               Just n -> bindRep n IR.RepPtr m
                             })
                          env
                          fields
                    }
                } in seq altEnv (IR.CoreAlt pat (go altEnv body))
            } in IR.mkCaseFromAltsWithScrutRep a' scrutRep resRep (L.map eraseAlt alternatives);
          XWithData _ b -> go env b
        }
    } in seq env0 (go env0 root);

  erase :: XTerm -> IR.CoreExpr;
  erase = eraseWithRep M.empty;

  -- Frozen M3 Phase 3B interface (RFC §4.3): erase cross-crate .mlfu templates
  -- with caller-supplied monomorphic global RuntimeRep environment.
  eraseImportedTemplate :: Map XName IR.RuntimeRep -> XTerm -> IR.CoreExpr;
  eraseImportedTemplate = eraseWithRep;
  equalMaybeName = IR.equalMaybeName;
  equalPattern :: XPattern -> XPattern -> Bool;
  equalPattern = IR.equalPattern;
  equalList :: forall a. (a -> a -> Bool) -> [] a -> [] a -> Bool;
  equalList = IR.equalList;
  equalPrimitive :: Primitive -> Primitive -> Bool;
  equalPrimitive p q = P.primitiveCode p == P.primitiveCode q;
  equalCore :: IR.CoreExpr -> IR.CoreExpr -> Bool;
  equalCore = IR.equalCoreWith equalPrimitive True;
  equalCoreIgnoringRep :: IR.CoreExpr -> IR.CoreExpr -> Bool;
  equalCoreIgnoringRep = IR.equalCoreWith equalPrimitive False;
  equalErased :: IR.CoreExpr -> IR.CoreExpr -> Bool;
  equalErased = equalCoreIgnoringRep;
  applications :: IR.CoreExpr -> (,) IR.CoreExpr ([] IR.CoreExpr);
  applications = IR.applications;
  lambdas :: IR.CoreExpr -> (,) ([] XName) IR.CoreExpr;
  lambdas = IR.lambdas;
  subterms :: IR.CoreExpr -> [] IR.CoreExpr;
  subterms = IR.subterms;
  mapErasedChildren :: (IR.CoreExpr -> IR.CoreExpr) -> IR.CoreExpr -> IR.CoreExpr;
  mapErasedChildren = IR.mapCoreChildren;
}
