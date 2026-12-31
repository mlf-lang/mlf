{-# LANGUAGE NoImplicitPrelude, OverloadedStrings #-}
module Main where

import Bootstrap.Types
import MLF.Primitive
import qualified MLF.Host.IO as Host
import qualified MLF.Entry.Mlfpkg as Entry
import qualified MLF.BuiltinPreludeData as Image
import qualified Bootstrap.BuiltinPreludeContext as Context
import qualified Package.Build as B
import qualified Package.Json as J
import qualified Package.Manifest as M

main :: IO ()
main = Host.runEntry probe

probe :: IO ()
probe = do
  digest <- getArg 0
  actual <- getArg 1
  expected <- getArg 2
  let pkg = M.Package "probe/mlf.toml" (B.obj1 "name" (J.str "probe")) []
      graph = M.buildPackageGraph (M.packageName pkg) [pkg] []
      tools = B.obj1 "compiler" (B.obj1 "sha256" (J.str digest))
      builder path = B.Builder graph J.empty path tools J.empty
  case Context.checkCompilerPrelude Image.builtin of
    Left err -> putStrLn err
    Right _ -> putStrLn "valid primitive ABI"
  value <- Entry.checkBuiltin (builder actual)
  case value of
    B.ModuleBuiltin (B.ModuleSupply _ _ Nothing) witness -> case witness () of
      Nothing -> putStrLn "no prior, no witness"
      Just _ -> putStrLn "no prior, verified witness"
    _ -> panic "ordinary check carried an installed prior"
  B.moduleBuiltin (builder expected)
  ioReturn ()
