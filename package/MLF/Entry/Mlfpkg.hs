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

import qualified Bootstrap.BuiltinPreludeContext as Context
import qualified Bootstrap.Crate as Crate
import Bootstrap.Types
import qualified Bootstrap.Version as Version
import qualified MLF.BuiltinPreludeData as Builtin
import MLF.Primitive
import qualified Package.Build as B
import qualified Package.Command as C
import qualified Package.OS as O

checkedPrelude = Context.checkCompilerPrelude Builtin.builtin

buildSource :: B.BuiltinSource
buildSource = B.BuiltinSource (\() -> case checkedPrelude of
  Left _ -> Nothing
  Right checked -> Just (checked, Builtin.objectImage))

-- Only the fixed, independently checked literal supplies the reference.
-- Keep the ordinary disk installation and graph admission on every check.
checkBuiltin :: B.Builder -> IO B.ModuleBuiltin
checkBuiltin b =
  if B.installedMode (B.config b)
    then B.moduleBuiltin b
    else case checkedPrelude of
      Left _ -> B.moduleBuiltin b
      Right checked ->
        let install = Crate.ensureBuiltinWith (Just (checked, Builtin.objectImage))
         in B.moduleBuiltinWith install (\() -> Just checked) b

main =
  do
    args <- O.allArguments
    let matchValueShared1 = args
     in case matchValueShared1 of
          matchValueShared2 : matchValueShared3 ->
            if MLF.Primitive.eqString matchValueShared2 "--implementation-identity"
              then case matchValueShared3 of
                [] -> putStrLn ("MLF/shared-haskell-v1 " ++ implementationHost)
                _ -> C.runWithSource buildSource checkBuiltin args
              else
                if MLF.Primitive.eqString matchValueShared2 "--version"
                  then case matchValueShared3 of
                    [] -> putStrLn ("mlfpkg " ++ Version.version)
                    _ -> C.runWithSource buildSource checkBuiltin args
                  else C.runWithSource buildSource checkBuiltin args
          _ -> C.runWithSource buildSource checkBuiltin args
