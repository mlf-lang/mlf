-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module MapComparisonChecks (run) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntTree as P;
  import qualified Bootstrap.Graph.Solver as Solver;

  controls :: Bool;
  controls = let {
    poison = panic "forced an unreachable map value" :: Int;
    before = IM.fromList [(,) 4 poison,(,) (-2) 10];
    after = IM.fromList [(,) (-2) 11,(,) 4 poison];
    onlyA = IM.fromList [(,) 8 poison];
    onlyB = IM.fromList [(,) 9 poison];
    left = IntMapTip 0 (19 :: Int);
    right = IntMapTip 1 (37 :: Int);
    -- Recorded subtree sizes and physical boundaries can be malformed.
    -- Compare the same ordered entries as toList, with the original
    -- size check first, even when the representations differ.
    normal = IntMap (IntMapBin 2 1 left right);
    shifted = IntMap (IntMapBin 2 1 (IntMapBin 8 1 left right) IntMapNil);
    wrongSize = IntMap (IntMapBin 3 1 left right);
    signed = IntMap (IntMapBin 2 P.signBit (IntMapTip 5 poison) (IntMapTip (-1) 4));
    reordered = IntMap (IntMapBin 2 1 (IntMapTip (-1) 7) (IntMapTip 5 poison));
    rejects = \x y -> if x == 10 then False else panic "visited the positive key before the negative key"
  } in
      -- The sign split spans the full unsigned domain. Split 2 covers
      -- [0,4), and crossing the sign bit alone must count as a mismatch.
      L.not (P.nomatch (-1) P.signBit)
      && L.not (P.nomatch 0 P.signBit)
      && L.not (P.nomatch 3 2)
      && P.nomatch 4 2
      && P.nomatch P.signBit 2
      && L.not (IM.eqIntMap rejects before after)
      && L.not (IM.eqIntMap (\_ _ -> panic "compared payloads at unequal keys") onlyA onlyB)
      && IM.eqIntMap eqInt normal shifted
      && L.not (IM.eqIntMap (\_ _ -> panic "ignored root sizes") normal wrongSize)
      && L.not (IM.eqIntMap eqInt signed reordered)
      && IM.allWithKey (\_ _ -> panic "visited empty map") (IM.empty :: IntMap Int)
      && L.not (IM.allWithKey (\k v -> if k < 0 then False else v == 0) signed)
      && IM.allWithKey (\key value -> key == 0 || value == 37) shifted
      && L.eqList eqInt [] []
      && L.not (L.eqList eqInt [1,poison] [2,poison])
      && L.not (L.eqList eqInt [] [poison]);
  run :: Int -> Int -> Either String Int;
  run mode width = let {
    keys = L.range (0 - quotInt width 2) (width - quotInt width 2 - 1);
    table = IM.fromDistinctAscList (L.map (\n -> (,) n n) keys);
    ordered = if mode == 0 then Solver.equalScopeLevel table table
      else if mode == 1 then IM.eqIntMap (\x y -> x + 1 == y) table
        (IM.mapWithKey (\k v -> v + 1) table)
      else if mode == 3 then IM.allWithKey eqInt table
      else L.eqList eqInt keys keys
  } in if controls then if ordered then Right width else Left "changed ordered comparison"
       else Left "ordered comparison forced too much or skipped a check"
}
