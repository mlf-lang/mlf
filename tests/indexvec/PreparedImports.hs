{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (unless)

import System.Environment (getArgs)
import System.FilePath ((</>))
import qualified Bootstrap.CompilerCore as Core
import qualified Bootstrap.SourceCrate as Source
import qualified Bootstrap.CrateSession as Session
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Mod
import qualified Bootstrap.Parser as Parser
import qualified Bootstrap.PreparedLibraries as Prepared
import qualified Bootstrap.Runtime as Runtime
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Syntax as X
import qualified MLF.Host.Base as H
import qualified MLF.PreparedCompiler as PreparedCompiler
import qualified MLF.Primitive as P
import qualified Package.DependencyMode as Mode

ok (T.Left e) = error (H.unpack e)
ok (T.Right x) = pure x
compiled (T.Left e) = error (H.unpack (Core.prettyError e))
compiled (T.Right x) = pure x

samePhase :: T.Phase -> T.Phase -> Bool
samePhase T.Parsing T.Parsing = True
samePhase T.ModuleResolution T.ModuleResolution = True
samePhase T.Inference T.Inference = True
samePhase T.Resolution T.Resolution = True
samePhase T.Elaboration T.Elaboration = True
samePhase T.Verification T.Verification = True
samePhase _ _ = False

hasBuiltinCheckedIR :: [Mode.Decision] -> Bool
hasBuiltinCheckedIR = any isBuiltinChecked
  where
    isBuiltinChecked (Mode.Decision owner Mode.CheckedIR _) =
      H.unpack owner == H.unpack Artifact.builtinCrateIdentity
    isBuiltinChecked _ = False

mlfPreparedScriptChecks :: IO ()
mlfPreparedScriptChecks = do
  let mlf body = "-- mlf:syntax mlf-haskell-v1\n" ++ body
      checkScript label mode src wantVal wantReused wantCheckedIR = do
        (result, decisions) <-
          PreparedCompiler.compileSourceAndDecisions mode []
            (PreparedCompiler.SourceText (H.literal (label ++ ".emlf")) (H.literal src)) >>= compiled
        unless (PreparedCompiler.reused result == wantReused)
          (error (label ++ ": unexpected prepared Prelude reuse=" ++ show (PreparedCompiler.reused result)))
        unless (hasBuiltinCheckedIR decisions == wantCheckedIR)
          (error (label ++ ": unexpected builtin CheckedIR decision"))
        let term = PreparedCompiler.compiledTerm result
        (env, _) <- ok (Runtime.prepare False term)
        value <- ok (Runtime.evaluate env (Runtime.REnv M.empty) (X.erase term))
        case value of
          Runtime.RInteger n | fromIntegral n == wantVal -> pure ()
          _ -> error (label ++ ": unexpected script evaluation result")
      checkReject label mode src wantPhase = do
        res <- PreparedCompiler.compileSourceAndDecisions mode []
          (PreparedCompiler.SourceText (H.literal (label ++ ".emlf")) (H.literal src))
        case res of
          T.Left err | samePhase (Core.phase err) wantPhase -> pure ()
          T.Left err -> error (label ++ ": wrong rejection phase: " ++ H.unpack (Core.prettyError err))
          T.Right _ -> error (label ++ ": unexpectedly accepted")
  checkScript "mlf-infix-unary-section" T.ImplicitPrelude
    (mlf "inc = (+ 1)\nmain = inc (-1) + 2 * 21\n") 42 True True
  checkScript "mlf-guards-otherwise" T.ImplicitPrelude
    (mlf "f x | x > 0, x < 10 = 1\nf _ = 0\ng otherwise | True, otherwise = 1\ng _ = 40\nh x | MLF.Primitive.otherwise = x\nmain = h (f 1 + f 9 + f 0 + g False)\n")
    42 True True
  checkScript "mlf-deriving-eq" T.ImplicitPrelude
    (mlf "data Color = Red | Blue deriving Eq\nmain = if Red == Red && Red /= Blue then 42 else 0\n")
    42 True True
  checkScript "mlf-deriving-eq-field" T.ImplicitPrelude
    (mlf "data AuditBox a = AuditBox a deriving Eq\nmain = if AuditBox (42 :: Int) == AuditBox 42 then 42 else 0\n")
    42 True True
  checkScript "mlf-deriving-ord-show-field" T.ImplicitPrelude
    (mlf "data Phantom a = Phantom deriving (Eq, Ord, Show)\ndata Wrap a = Wrap (Phantom a) deriving (Eq, Ord, Show)\ndata NoInst = NoInst\ndata AuditBox a = AuditBox a deriving (Eq, Ord, Show)\nw :: Wrap NoInst\nw = Wrap Phantom\nmain = if compare (AuditBox (1 :: Int)) (AuditBox 2) == LT && eqString (textFromChars (show (AuditBox (42 :: Int)))) \"AuditBox 42\" && compare w w == EQ && eqString (textFromChars (show w)) \"Wrap Phantom\" then 42 else 0\n")
    42 True True
  checkScript "mlf-deriving-ord-zero-field-super" T.ImplicitPrelude
    (mlf "data Flag a = Flag deriving Ord\ninstance Eq a => Eq (Flag a) where\n  (==) _ _ = True\nmain = if compare (Flag :: Flag Int) Flag == EQ then 42 else 0\n")
    42 True True
  checkScript "mlf-where-ranges-strings" T.ImplicitPrelude
    (mlf "sumList xs = case xs of\n  [] -> 0\n  x : rest -> x + sumList rest\nmain = if \"ab\" ++ \"c\" == \"abc\" then sumList [1..9] - delta else 0 where\n  delta = 3\n")
    42 True True
  checkScript "mlf-only-otherwise" T.ImplicitPrelude
    (mlf "f x | otherwise = x\nmain = f 42\n") 42 True True
  checkScript "mlf-no-prelude-used" T.ImplicitPrelude
    (mlf "main = 42\n") 42 False False
  checkScript "default-mlf-primitive-script" T.ImplicitPrelude
    "main = 20 + 22\n" 42 True True
  let inline = PreparedCompiler.SourceExpr "<expression>" "f = 42; f"
      file = PreparedCompiler.SourceText "<expression>" "f = 42; f"
  _ <- PreparedCompiler.compileSource T.ImplicitPrelude [] inline >>= compiled
  rejected <- PreparedCompiler.compileSource T.ImplicitPrelude [] file
  case rejected of
    T.Left err | samePhase (Core.phase err) T.Parsing -> pure ()
    _ -> error "SourceText acquired inline syntax from a diagnostic label"
  checkReject "retired-legacy-header" T.ImplicitPrelude
    "-- mlf:syntax legacy-emlf-v1\nmain = 20 + 22\n" T.Parsing
  checkReject "mlf-redefine-false" T.ImplicitPrelude
    (mlf "data Bit = False | True\nmain = 0\n") T.ModuleResolution
  checkReject "mlf-unbound-var" T.ImplicitPrelude
    (mlf "main = missingName 1\n") T.ModuleResolution
  checkReject "mlf-unary-after-op" T.ImplicitPrelude
    (mlf "main = 1 + -2\n") T.ModuleResolution
  checkReject "mlf-no-prelude-op" T.NoImplicitPrelude
    (mlf "main = 1 + 2\n") T.ModuleResolution

main = do
  args <- getArgs
  case args of
    ["--scripts-only"] -> do
      mlfPreparedScriptChecks
      putStrLn "mlf-haskell-v1 prepared script controls passed"
    [dir] -> do
      let file = H.literal (dir </> "library.mlfci")
          sourcePath = H.literal (dir </> "ZLib.hs")
          key = Artifact.definitionName "lib" (Mod.Entity "ZLib" "value" Mod.Value)
      closure <- Artifact.loadInterfaces [file] >>= ok
      rawObjects <- mapM (\(path,iface) -> do
        let objectPath = Artifact.objectPath path
        obj <- Artifact.readObject objectPath iface >>= ok
        Prepared.LibraryObject <$> P.fileDigest path <*> P.fileDigest objectPath <*> pure obj) closure
      input <- P.readFile sourcePath
      library <- ok (Parser.parseModule sourcePath input)
      sourceHash <- P.fileDigest sourcePath
      identity <- P.fileDigest file
      let source = Prepared.LibrarySource "ZLib" sourcePath input sourceHash (Mod.sourceSyntax library)
          mode = T.NoImplicitPrelude
      raw <- Prepared.prepareFresh identity mode [source] rawObjects >>= ok
      let check label rhs answer imports = do
            let body = H.literal ("module Root where { import qualified ZLib as L; import MLF.Primitive; " ++
                    "value = 1; main = " ++ rhs ++ " }")
                path = H.literal (dir </> "Root.emlf")
            root <- ok (Parser.parseModule path body)
            let loaded = Mod.LoadedModules [Mod.LoadedModule library input,Mod.LoadedModule root body]
            result <- Prepared.compileLoaded [raw] mode loaded >>= compiled
            unless (Prepared.reused result) (error (label ++ ": prepared source route did not run"))
            let term = Checked.term (Prepared.checkedTerm result)
            (env,_) <- ok (Runtime.prepare False term)
            v <- ok (Runtime.evaluate env (Runtime.REnv M.empty) (X.erase term))
            case v of Runtime.RInteger n | n == answer -> pure (); _ -> error label
            (own,metadata) <- compiled (Prepared.nativeCrateInputsUsing Parser.parseModule raw mode loaded)
            rootObject <- Source.compile Session.MemoryQueries mode own metadata >>= compiled
            parameters <- case Session.rootObject rootObject of
              Artifact.OpenCrateObject _ package -> pure (concatMap (Open.parameters . snd) (Open.packageFragments package))
              _ -> error (label ++ ": unified source root did not produce checked declaration groups")
            let imported = M.keys (M.fromList P.compareString
                  [(X.nameHint name,ty) | (name,ty) <- parameters, X.nameHint name == key])
            unless (map H.unpack imported == map H.unpack imports)
              (error (label ++ ": wrong authenticated crate import bindings"))
      check "qualified + local same spelling" "let value = 1 in addInt L.value value" 42 [key]
      check "local binding only" "let value = 7 in value" 7 []
      mlfPreparedScriptChecks
      putStrLn "prepared source and checked crate import controls passed"
    _ -> error "expected CRATE-DIR or --scripts-only"
