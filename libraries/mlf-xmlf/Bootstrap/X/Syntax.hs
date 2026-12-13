-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.X.Syntax where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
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
  erase :: XTerm -> IR.CoreExpr;
  erase term =
    case term of {
      XVarTerm n -> IR.CVar n;
      XAbs n _ b -> IR.mkLam ((:) ((,) n IR.RepPtr) []) (erase b);
      XApp f a -> IR.mkErasedApp (erase f) (erase a);
      XTypeAbs _ _ b -> erase b;
      XProjection rows selected ->
        IR.mkLam (L.map (\((,,) n _ _) -> (,) n IR.RepPtr) rows) (IR.CVar selected);
      XTypeApp a _ -> erase a;
      XInstantiationSpine name rows ->
        L.foldl (\head ((,,) _ _ operand) -> IR.mkErasedApp head (erase operand)) (IR.CVar name) rows;
      XLet n a b -> IR.CLet n IR.RepPtr (erase a) (erase b);
      XLetRec ds b -> IR.mkLetRec (L.map eraseBinding ds) (erase b);
      XIntTerm i -> IR.CLit (IR.LitInt i);
      XDoubleTerm d -> IR.CLit (IR.LitDouble d);
      XBoolTerm b -> IR.CLit (IR.LitBool b);
      XStringTerm s -> IR.CLit (IR.LitString s);
      XPrimitive p _ -> IR.CPrim p;
      XConstructor c _ -> IR.CCon c;
      XCase a _ alternatives ->
        IR.mkCaseFromAlts (erase a) IR.RepPtr (L.map eraseAlternative alternatives);
      XWithData _ b -> erase b
    };
  eraseBinding :: (,,) XName XType XTerm -> (,,) XName IR.RuntimeRep IR.CoreExpr;
  eraseBinding ((,,) n _ a) = (,,) n IR.RepPtr (erase a);
  eraseAlternative :: XAlternative -> IR.CoreAlt;
  eraseAlternative (XAlternative p b) = IR.CoreAlt p (erase b);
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
