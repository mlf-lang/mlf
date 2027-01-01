-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Formatter.Declarations where {
  import MLF.Primitive;
  pick, ignore :: Bool -> Int;
  class Empty a;
  pick True = 1;
  pick False = 0;
  data Marker = Marker;
  ignore _ = 2;
  instance Empty Int;
  class PairOps a where { firstOp, secondOp :: a -> Int };
  low, high :: Int;
  high = 5;
  bounded n = case n of { -1 -> [low..high]; _ -> [high,3..low] };
  low = 1;
  mixed = let { x, y :: Int; (y, _) = (2, 3); x = 40 } in x + y;
  local n = a + b where { b = high; a, b :: Int; a = n };
  action = do { let { x, y :: Int; y = 2; x = 40 }; ioReturn (x + y) };
}
