-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Main (main) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as S;
  step :: Int -> Int -> Either Int Int;
  step _ x = Right x;
  main = do {
    arg <- getArg 0;
    case S.foldM step 0 (S.range 1 (readInt arg)) of {
      Left err -> printInt err;
      Right last -> printInt last
    }
  }
}
