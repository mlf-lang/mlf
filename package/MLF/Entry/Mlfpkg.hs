-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module MLF.Entry.Mlfpkg where

import Bootstrap.Types
import qualified Bootstrap.Version as Version
import MLF.Primitive
import qualified Package.Command as C
import qualified Package.OS as O

main =
  do
    args <- O.allArguments
    let matchValueShared1 = args
     in case matchValueShared1 of
          matchValueShared2 : matchValueShared3 ->
            if MLF.Primitive.eqString matchValueShared2 "--implementation-identity"
              then case matchValueShared3 of
                [] -> putStrLn ("MLF/shared-haskell-v1 " ++ implementationHost)
                _ -> C.run args
              else
                if MLF.Primitive.eqString matchValueShared2 "--version"
                  then case matchValueShared3 of
                    [] -> putStrLn ("mlfpkg " ++ Version.version)
                    _ -> C.run args
                  else C.run args
          _ -> C.run args
