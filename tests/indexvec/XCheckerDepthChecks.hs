-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module XCheckerDepthChecks (run) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Data as D;
  import qualified Bootstrap.X.Check as Check;

  make :: Int -> Int -> XTerm;
  make shape level = if level == 0 then XIntTerm 7 else let {
    child = make shape (level - 1);
    name = XName level "v"
  } in if shape == 0 then XLet name (XIntTerm level) child
    else if shape == 1 then XAbs name (XCon "Int" []) child
    else if shape == 2 then XTypeAbs (XTyVar level) XBot child
    else XApp (XApp (XPrimitive PAddInt []) (XIntTerm level)) child;
  depth :: Int -> Int -> XType -> Either String Int;
  depth shape seen value = case value of {
    XCon name [] -> if eqString name "Int" then Right seen else Left "unexpected result type";
    XArrow (XCon name []) child -> if shape == 1 && eqString name "Int"
      then let { next = seen + 1 } in seq next (depth shape next child) else Left "unexpected arrow";
    XForall _ XBot child -> if shape == 2 then let { next = seen + 1 } in seq next (depth shape next child)
      else Left "unexpected quantifier";
    _ -> Left "unexpected nested type"
  };
  -- The admission action can carry any success payload; the checker needs
  -- only its success or first error before examining the type computation.
  admission :: forall a. Either String a -> XComputation -> Either String XType;
  admission checked proof = let {
    ty = XCon "Int" [];
    name = XName 123 "x";
    variable _ = Just ((,) checked (Check.InstantiatedType ty))
  } in Check.inferWithConstructors D.emptyDataEnv Check.emptyEnv variable (\_ -> Nothing)
    (XTypeApp (XVarTerm name) proof);
  mixed :: Int -> XTerm;
  mixed level = if level == 0 then XIntTerm 7 else let {
    name = XName level "v";
    ty = XCon "Int" [];
    body = mixed (level - 1)
  } in case remInt level 4 of {
    0 -> XAbs name ty body;
    1 -> XTypeAbs (XTyVar level) XBot body;
    2 -> XLet name (XIntTerm level) body;
    _ -> XLetRec [(,,) name ty (XIntTerm level)] body
  };
  mixedResult :: Int -> XType -> Either String Int;
  mixedResult level ty = if level == 0 then case ty of {
    XCon name [] -> if eqString name "Int" then Right 0 else Left "changed terminal type";
    _ -> Left "missing terminal type"
  } else case remInt level 4 of {
    0 -> case ty of {
      XArrow (XCon name []) body -> if eqString name "Int" then mixedResult (level - 1) body
        else Left "changed binder domain";
      _ -> Left "missing arrow"
    };
    1 -> case ty of {
      XForall (XTyVar binder) XBot body -> if binder == level then mixedResult (level - 1) body
        else Left "changed quantified variable";
      _ -> Left "missing quantifier"
    };
    _ -> mixedResult (level - 1) ty
  };
  binderChecks :: Either String ();
  binderChecks = let {
    infer = Check.inferIn D.emptyDataEnv Check.emptyEnv;
    x = XName 1 "x"; y = XName 2 "y"; z = XName 3 "z";
    a = XTyVar 4; ty = XVar a;
    rejected wanted result = case result of {
      Left msg -> if eqString wanted msg then Right () else Left msg;
      Right _ -> Left "accepted bad scoped binder"
    };
    untouched = panic "forced after first binder error";
    row = (,,) y (XCon "Int" []) untouched
  } in do {
    result <- infer (XTypeAbs a XBot (XAbs x ty (XLetRec [(,,) y ty (XVarTerm x)]
      (XLet z (XVarTerm y) (XVarTerm z)))));
    case result of {
      XForall (XTyVar v) XBot (XArrow (XVar (XTyVar p)) (XVar (XTyVar q))) ->
        if v == 4 && p == 4 && q == 4 then Right () else Left "changed bound variable";
      _ -> Left "changed lexical scope"
    };
    rejected "term binder already in scope" (infer (XLet x (XIntTerm 1) (XLet x untouched untouched)));
    rejected "type binder already in scope: 4" (infer (XTypeAbs a XBot (XTypeAbs a untouched untouched)));
    rejected "duplicate recursive binder" (infer (XLetRec [row,row] untouched));
    rejected "unbound term variable missing" (infer (XLet x (XVarTerm (XName 12 "missing")) untouched))
  };
  run :: Int -> Int -> Either String Int;
  run shape n = do {
    first <- admission (Right (7 :: Int)) XRefl;
    second <- admission (Right (panic "forced admission payload" :: Bool)) XRefl;
    case (,) first second of {
      (,) (XCon x []) (XCon y []) -> if eqString x "Int" && eqString y "Int" then Right ()
        else Left "changed admitted variable type";
      _ -> Left "changed admitted variable type"
    };
    case admission (Left "first admission") (panic "forced rejected type proof") of {
      Left msg -> if eqString msg "first admission" then Right () else Left msg;
      Right _ -> Left "accepted a failed admission"
    };
    binderChecks;
    if shape == 4 then do {
      ty <- Check.inferIn D.emptyDataEnv Check.emptyEnv (mixed n);
      mixedResult n ty
    } else do {
      ty <- Check.inferIn D.emptyDataEnv Check.emptyEnv (make shape n);
      depth shape 0 ty
    }
  }
}
