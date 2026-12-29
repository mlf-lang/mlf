-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module MLF.PreparedLibraryData (libraries, parseLibrary, moduleLibrary) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.PreparedLibraries as Libraries;
  import qualified Bootstrap.Parser as Parser;

  -- Admission remains disabled until ordinary-provenance generation and the
  -- independent source/native controls qualify a fixed library closure.
  libraries :: [Libraries.RawLibrary];
  libraries = [];
  -- A separate, compiler-owned module registration can pin the release,
  -- producer, provider order and exact (name, path, source digest) rows.
  -- No user-supplied release directory is a prepared-library registry.
  moduleLibrary :: Maybe (String, String, [String], [(String, String, String)]);
  moduleLibrary = Nothing;
  -- The disabled registry always uses the ordinary parser. Populated compiler
  -- builds independently regenerate the private exact-source parse inventory.
  parseLibrary :: String -> String -> Either String SourceModule;
  parseLibrary = Parser.parseModule
}
