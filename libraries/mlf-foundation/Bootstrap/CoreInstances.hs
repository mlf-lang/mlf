-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.CoreInstances () where {
  import MLF.Primitive;
  import Bootstrap.Types;
  bindEitherCore :: forall e a b. Either e a -> (a -> Either e b) -> Either e b;
  bindEitherCore value next =
    case value of {
      Left message -> Left message;
      Right x -> next x
    };
  bindMaybeCore :: forall a b. Maybe a -> (a -> Maybe b) -> Maybe b;
  bindMaybeCore value next =
    case value of {
      Nothing -> Nothing;
      Just x -> next x
    };
  instance forall e. Functor (Either e) where {
    fmap function action = bindEitherCore action (\value -> Right (function value))
  };
  instance forall e. Applicative (Either e) where {
    pure = Right;
    (<*>) action argument =
      bindEitherCore action (\function -> bindEitherCore argument (\value -> Right (function value)))
  };
  instance forall e. Monad (Either e) where {
    (>>=) = bindEitherCore
  };
  instance Functor Maybe where {
    fmap function action = bindMaybeCore action (\value -> Just (function value))
  };
  instance Applicative Maybe where {
    pure = Just;
    (<*>) action argument =
      bindMaybeCore action (\function -> bindMaybeCore argument (\value -> Just (function value)))
  };
  instance Monad Maybe where {
    (>>=) = bindMaybeCore
  }
}
