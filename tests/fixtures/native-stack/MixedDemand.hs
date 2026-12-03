-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Main (main) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as S;
  import qualified Bootstrap.IntMap as M;

  common :: (Int -> Either Int Int) -> [Int] -> Either Int [Int];
  common f xs = S.mapM f xs;
  mapped keep f n = if keep then
    case common f (S.range 1 n) of {
      Left err -> Left err;
      Right ys -> Right (S.foldlStrict (+) 0 ys)
    }
    else do { common f (S.range 1 n); if n == 4 then Left 9 else Right 71 };
  shared keep f n = let { job = S.mapM f (S.range 1 n) } in
    if keep then case job of {
      Left err -> Left err; Right ys -> Right (S.foldlStrict (+) 0 ys)
    } else do { job; if n == 4 then Left 9 else Right 71 };
  data Route = ReadList | DropList | SkipList;
  routed route f n = let { job = S.mapM f (S.range 1 n) } in case route of {
    ReadList -> case job of { Left e -> Left e; Right ys -> Right (S.foldlStrict (+) 0 ys) };
    DropList -> do { job; if n == 4 then Left 9 else Right 71 };
    SkipList -> Right 0
  };
  action mode x =
    if eqString mode "route-skip" then panic "skipped action"
    else if (eqString mode "map-error" || eqString mode "route-error") && x == 3 then Left 37
    else if eqString mode "map-read-poison" || eqString mode "map-drop-poison"
      then Right (panic "mapped payload") else Right (x + 1);

  tree mode n = let {
    value i = if i == 3 && (eqString mode "tree-short" || eqString mode "tree-poison")
      then panic "tree payload" else i - 1;
    nodes = M.fromDistinctAscList (S.map (\i -> (,) i (value i)) (S.range 1 n));
    visit i x rest = if i == 2 && eqString mode "tree-short" then False
      else x < i && rest
  } in if eqString mode "tree-size" then M.size nodes
       else if M.foldrWithKey visit True nodes then n else 0;

  main = do {
    mode <- getArg 0; raw <- getArg 1;
    let { n = readInt raw };
    if eqString mode "tree" || eqString mode "tree-short" ||
       eqString mode "tree-poison" || eqString mode "tree-size"
      then printInt (tree mode n)
      else let { result =
                   if eqString mode "route-read" || eqString mode "route-drop" ||
                      eqString mode "route-skip" || eqString mode "route-error" then
                     routed (if eqString mode "route-skip" then SkipList else
                       if eqString mode "route-read" then ReadList else DropList) (action mode) n
                   else if eqString mode "map-let-read" || eqString mode "map-let-drop"
                     then shared (eqString mode "map-let-read") (action mode) n
                     else mapped (eqString mode "map-read" || eqString mode "map-read-poison")
                            (action mode) n }
        in case result of {
        Left err -> printInt err; Right value -> printInt value
      }
  }
}
