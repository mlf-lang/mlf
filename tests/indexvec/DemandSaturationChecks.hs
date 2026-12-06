-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module DemandSaturationChecks (run) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.ClassDemand as D;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Std as L;

  expectLeft :: forall a. String -> Either String a -> Either String ();
  expectLeft expected outcome = case outcome of {
    Left actual -> L.ensure (actual == expected) actual;
    Right _ -> Left "expected the demand equation to fail"
  };
  run :: Int -> Either String Int;
  run width = do {
    let {
      keys = L.range 0 (width - 1);
      table f = IM.fromDistinctAscList (L.map (\i -> (,) i (f i)) keys);
      work = IS.fromDistinctAscList keys;
      nodes = table D.SeedNode;
      emptySets = table (\_ -> IS.empty);
      seed = IS.singleton 0;
      grow _ _ = Right seed;
      one = IS.singleton 0;
      old = IM.singleton 0 seed;
      runOne f allowed initial = D.saturateWith f allowed (IM.singleton 0 D.Empty)
        (IM.singleton 0 IS.empty) one initial 0
    };
    ((,) sets count) <- D.saturateWith grow seed nodes emptySets work emptySets 17;
    L.ensure (IM.size sets == width && count == width + 17 &&
      IM.foldl (\n slots -> n + IS.size slots) 0 sets == width) "wrong growing fixed point";
    ((,) stable unchanged) <- D.saturateWith grow seed nodes emptySets work sets count;
    L.ensure (unchanged == count && IM.size stable == width) "unchanged equation counted as an update";
    expectLeft "class demand: nonmonotone demand equation"
      (runOne (\_ _ -> Right (IS.singleton 1)) IS.empty old);
    expectLeft "class demand: saturation escaped its immutable universe"
      (runOne (\_ _ -> Right seed) IS.empty (IM.singleton 0 IS.empty));
    expectLeft "first node" (D.saturateWith
      (\_ node -> case node of { D.SeedNode i -> if i == 0 then Left "first node" else panic "visited later node";
        _ -> panic "wrong node" }) seed nodes emptySets (IS.fromList [0,1]) emptySets (panic "forced count"));
    expectLeft "first element" (L.traverseEither (\_ -> Left "first element")
      ((:) 0 (panic "forced failed traversal tail")));
    lazy <- L.traverseEither (\_ -> Right (panic "forced traversal element")) [0,1];
    L.ensure (L.length lazy == 2) "lost a lazy traversal element";
    order <- L.traverseEither (\i -> Right i) keys;
    let { check i xs = case xs of {
      [] -> i == width;
      (:) x rest -> if x == i then check (i + 1) rest else False
    } };
    L.ensure (check 0 order) "changed traversal order";
    Right count
  }
}
