-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.SourceCrate (Compilation, compile, compileChecked, compileClosed, compileScriptWith, compileScriptWithChecked, sourceProfileKey, needsBuiltin, close, finish, finishWithNewtypes, finishWithFacts, checkedTerm, sourceType, dictionaryIdentities, nameMap, frontendNewtypes, frontendStrictFields) where

import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.Crate as Crate
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateCodegen as CrateCodegen
import qualified Bootstrap.CrateGraph as CrateGraph
import qualified Bootstrap.CrateSession as Session
import qualified Bootstrap.ImportParameters as Parameters
import qualified Bootstrap.InferenceUnit as Inference
import qualified Bootstrap.Lexer as Lexer
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.Parser as Parser
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.SourceFrontend as Compiler
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.X.Checked as Checked
import MLF.Primitive

-- Discovery supplies one dependency-ordered closure, with the source entry
-- last. An anonymous root can also be supplied a checked Prelude by the
-- installation through compileScriptWith after checking source eligibility.
needsBuiltin :: PreludeMode -> [SourceModule] -> Bool
needsBuiltin mode sources = case sources of
  [source] -> not (Compiler.standalone source) && Crate.needsBuiltin mode sources
  _ -> Crate.needsBuiltin mode sources

sourceProfileKey sources =
  let row source = Separate.pack [Modules.moduleIdentity source, Lexer.sourceSyntaxName (Modules.sourceSyntax source)]
   in case reverse sources of
        [] -> Separate.pack []
        root : dependencies -> Separate.pack [row root, Separate.pack (sortBy compareString (map row dependencies))]

compile ::
  Session.QueryStorage ->
  PreludeMode ->
  [SourceModule] ->
  [(String, Artifact.CrateInterface)] ->
  IO (Either CompileError Session.SourceRoot)
compile storage mode sources interfaces = do
  result <- compileChecked storage mode sources interfaces
  ioReturn (mapLeft Session.sourceFailureError result)

compileChecked ::
  Session.QueryStorage ->
  PreludeMode ->
  [SourceModule] ->
  [(String, Artifact.CrateInterface)] ->
  IO (Either Session.SourceFailure Session.SourceRoot)
compileChecked storage mode sources interfaces = case sources of
  [] -> ioReturn (Left (Session.SourceCompileError (CompileError ModuleResolution "no entry module")))
  _ ->
    let root = last sources
        owner = Modules.moduleIdentity root
        identity = "emlf:source:" ++ owner
     in if null interfaces && Compiler.standalone root
          then
            compileScriptWithChecked
              storage
              root
              []
              ( \program -> do
                  (names, lowered) <- Compiler.lowerStandaloneWithProfile (Modules.sourceSyntax root) mode program
                  Right (fromMaybe M.empty names, Nothing, lowered)
              )
          else case Compiler.atPhase ModuleResolution (traverseEither Separate.cleanParsedSource sources) of
            Left error -> ioReturn (Left (Session.SourceCompileError error))
            Right cleaned -> Session.compileSourceRootChecked storage mode identity owner cleaned interfaces

compileClosed ::
  Session.QueryStorage ->
  PreludeMode ->
  [SourceModule] ->
  IO (Either CompileError Compilation)
compileClosed storage mode sources =
  let -- A caller may pass an MLF.Primitive source to stand in for the builtin
      -- module (the indexvec probes do this to control instance visibility).
      -- The checked Prelude already owns that module and crate validation
      -- refuses a second owner, so the builtin interface supplies it and the
      -- caller's placeholder is not compiled as an owned module.
      owned =
        filter
          ( \source ->
              not (Modules.isBuiltinModule (Modules.moduleIdentity source))
          )
          sources
      dependencies = do
        Compiler.atPhase ModuleResolution (Modules.checkBuiltinDefinitions sources)
        if needsBuiltin mode owned
          then do
            object <- Compiler.atPhase Verification Artifact.builtinPrelude
            Right [object]
          else Right []
   in case dependencies of
        Left err -> ioReturn (Left err)
        Right objects -> do
          let interfaces =
                map
                  ( \object ->
                      ("/builtin/prelude.mlfci", Artifact.objectInterface object)
                  )
                  objects
          result <- compile storage mode owned interfaces
          ioReturn (bindEither result (close objects))

-- Keep the final expression in its use-site class scope while lowering.
-- An empty recursive group introduces no binding or generalization and
-- preserves that boundary through lowering. Only then make the checked
-- entry a declaration; its RHS still contains all of the user's local lets.
compileScriptWith ::
  Session.QueryStorage ->
  SourceModule ->
  [(String, Artifact.CrateInterface)] ->
  (SProgram -> Either CompileError (Map String String, Maybe ([DataDecl], [SClassDecl]), (SProgram, Map String String))) ->
  IO (Either CompileError Session.SourceRoot)
compileScriptWith storage source interfaces lower = do
  result <- compileScriptWithChecked storage source interfaces lower
  ioReturn (mapLeft Session.sourceFailureError result)

compileScriptWithChecked ::
  Session.QueryStorage ->
  SourceModule ->
  [(String, Artifact.CrateInterface)] ->
  (SProgram -> Either CompileError (Map String String, Maybe ([DataDecl], [SClassDecl]), (SProgram, Map String String))) ->
  IO (Either Session.SourceFailure Session.SourceRoot)
compileScriptWithChecked storage source interfaces lower =
  let owner = Modules.moduleIdentity source
      used = Set.fromList compareString (Modules.sourceUsed source)
      choose index =
        let identity = "emlf:script:" ++ (owner ++ (":" ++ showInt index))
            entry = Artifact.definitionName identity (Modules.Entity owner "<crate-entry>" Modules.Value)
         in if Set.member compareString entry used then choose (index + 1) else (identity, entry)
   in case choose 0 of
        (identity, entry) -> case do
          program <-
            Compiler.atPhase
              Parsing
              ( Parser.standaloneProgramWith
                  (SLetRec [])
                  source
              )
          (names, headers, (lowered, dictionaries)) <-
            mapLeft
              ( \err -> case err of
                  CompileError ModuleResolution message -> CompileError ModuleResolution (Modules.sourcePath source ++ ": " ++ message)
                  CompileError Inference message ->
                    let path = Modules.sourcePath source
                     in if CrateGraph.isRealSourceFile path && not (CrateGraph.startsWithText (path ++ ":") message)
                          then CompileError Inference (path ++ (": " ++ message))
                          else err
                  _ -> err
              )
              (lower program)
          case lowered of
            SClassProgram _ _ _ _ -> Left (CompileError Inference "class translation did not produce a core program")
            SProgram declarations body -> do
              let imports = M.fromList compareString (concatMap (compose Artifact.crateBindings snd) interfaces)
              local <-
                Compiler.atPhase
                  Verification
                  ( if M.null imports
                      then Right body
                      else case Parameters.prefix body of
                        Just (Nothing, parameters, inner) -> do
                          ensure
                            (eqList eqString (map (\(name, _, _) -> name) parameters) (M.keys imports))
                            "script import parameter inventory mismatch"
                          Right inner
                        _ -> Left "script import parameters are missing from lowered declarations"
                  )
              body <- Compiler.atPhase Verification (insertScriptEntry entry local)
              members <- Compiler.atPhase Inference (Inference.extractLoweredDeclarations body)
              Right (names, fromMaybe (declarations, []) headers, Inference.ScriptDeclarations entry (Inference.LoweredDeclarations declarations members dictionaries)) of
          Left error -> ioReturn (Left (Session.SourceCompileError error))
          Right (names, headers, lowered) ->
            Session.compileExpressionRootWithPathChecked storage (Modules.sourcePath source) identity owner entry names interfaces headers lowered

insertScriptEntry :: String -> SExpr -> Either String SExpr
insertScriptEntry entry expression = case expression of
  SDeclScope ids body -> mapEither (SDeclScope ids) (insertScriptEntry entry body)
  SLet name value body -> mapEither (SLet name value) (insertScriptEntry entry body)
  SLetRec [] body -> Right (SLet entry body (SConstructor "()"))
  SLetRec members body -> mapEither (SLetRec members) (insertScriptEntry entry body)
  _ -> Left "class lowering lost the script expression boundary"

data Compilation = Compilation Checked.CheckedTerm String (Map String String) Modules.Names [(String, String, String)] [(String, [Bool], String)]

checkedTerm (Compilation checked _ _ _ _ _) = checked

sourceType (Compilation _ rendered _ _ _ _) = rendered

dictionaryIdentities (Compilation _ _ names _ _ _) = names

nameMap (Compilation _ _ _ (Modules.Names names) _ _) = names

frontendNewtypes (Compilation _ _ _ _ newtypes _) = newtypes

frontendStrictFields (Compilation _ _ _ _ _ stricts) = stricts

finish :: Session.SourceRoot -> Checked.CheckedTerm -> Compilation
finish root checked =
  let iface = Artifact.objectInterface (Session.rootObject root)
   in finishWithFacts (CrateCodegen.closureStrictRows [iface]) (CrateCodegen.interfaceNewtypeRows iface) root checked

finishWithNewtypes :: [(String, String, String)] -> Session.SourceRoot -> Checked.CheckedTerm -> Compilation
finishWithNewtypes = finishWithFacts []

finishWithFacts :: [(String, [Bool], String)] -> [(String, String, String)] -> Session.SourceRoot -> Checked.CheckedTerm -> Compilation
finishWithFacts stricts newtypes root checked =
  let display = Modules.displayNames (Session.rootDisplayNames root)
      dictionaries = Session.rootDictionaryNames root
   in Compilation
        checked
        (display (Classes.prettyQualified dictionaries (Checked.typeOf checked)))
        dictionaries
        (Session.rootNames root)
        newtypes
        stricts

close :: [Artifact.CrateObject] -> Session.SourceRoot -> Either CompileError Compilation
close dependencies root = do
  let object = Session.rootObject root
      iface = Artifact.objectInterface object
      objects = if null (Artifact.crateDependencies iface) then [object] else object : dependencies
      ifaces = map Artifact.objectInterface objects
      stricts = CrateCodegen.closureStrictRows ifaces
      newtypes = CrateCodegen.closureNewtypeRows ifaces
  checked <- Compiler.atPhase Verification (Artifact.linkCheckedObjects objects (Artifact.crateId iface))
  Right (finishWithFacts stricts newtypes root checked)
