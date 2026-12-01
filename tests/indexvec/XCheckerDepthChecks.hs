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
    ty <- Check.inferIn D.emptyDataEnv Check.emptyEnv (make shape n);
    depth shape 0 ty
  }
}
