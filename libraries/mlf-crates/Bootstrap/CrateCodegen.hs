-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.CrateCodegen where

import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateQuery as Query
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.NameEncoding as NameEncoding
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.X.Checked as Checked
import MLF.Primitive

-- Recover both publicly exported frontendNewtypes and owner-private newtypes
-- (hidden constructors in `module M (T, mk, un) where`) strictly from the
-- crate's own lowered DataDecls and owned binding keys without expanding
-- public .mlfci exports or leaking hidden wrappers into downstream scope.
interfaceNewtypeRows :: Artifact.CrateInterface -> [(String, String, String)]
interfaceNewtypeRows iface =
  let publicRows = Modules.frontendNewtypes (Artifact.crateFrontend iface)
      publicCtors = Set.fromList compareString (map (\(_, ctor, _) -> ctor) publicRows)
      encodedId = Separate.compactName (Artifact.crateId iface)
      definition = Artifact.definitionNameEncoded encodedId
      owners = Set.fromList compareString (Artifact.crateModules iface)
      tyPrefix = "Module_c1_" ++ encodedId ++ "_"
      prefixLen = stringLength tyPrefix
      ownBindingKeys = Set.fromList compareString (map fst (Artifact.crateBindings iface))
      checkCtor tyName ctorName =
        if Set.member compareString ctorName publicCtors || not (Artifact.startsWith tyPrefix ctorName)
          then Nothing
          else case NameEncoding.decodeCompactName (stringSlice ctorName prefixLen (stringLength ctorName - prefixLen)) of
            Nothing -> Nothing
            Just packed ->
              case Separate.decodeEntity packed of
                Right entity@(Modules.Entity owner rawCtor (Modules.Constructor parent)) ->
                  let wrapperKey = definition (Modules.Entity owner ("$newtype$" ++ rawCtor) Modules.Value)
                   in if Set.member compareString owner owners
                        && eqString (definition (Modules.Entity owner parent Modules.Datatype)) tyName
                        && eqString (definition entity) ctorName
                        && Set.member compareString wrapperKey ownBindingKeys
                        then Just (tyName, ctorName, wrapperKey)
                        else Nothing
                _ -> Nothing
      recover decl =
        case decl of
          DataDecl tyName _ [ConstructorDecl ctorName [_]] -> checkCtor tyName ctorName
          DataDeclK tyName _ [ConstructorDecl ctorName [_]] -> checkCtor tyName ctorName
          _ -> Nothing
      privateRows = mapMaybe recover (Artifact.crateLoweredData iface)
   in append publicRows privateRows

closureNewtypeRows :: [Artifact.CrateInterface] -> [(String, String, String)]
closureNewtypeRows interfaces =
  let step (seen, revRows) row@(_, ctor, _) =
        if Set.member compareString ctor seen
          then (seen, revRows)
          else
            let seen' = Set.insert compareString ctor seen
             in seq seen' (seen', row : revRows)
   in reverse (snd (foldlStrict step (Set.empty, []) (concatMap interfaceNewtypeRows interfaces)))

-- The producer checks its own implementation. Foreign factory arguments
-- and their data layouts need only the authenticated dependency interfaces.
loadNativeFile :: String -> IO (Either String ([(String, Artifact.CrateInterface)], Artifact.CrateObject))
loadNativeFile path = do
  loaded <- Artifact.loadInterfaces [path]
  case loaded of
    Left message -> ioReturn (Left message)
    Right rows -> case reverse rows of
      [] -> ioReturn (Left "no root crate metadata")
      root : _ -> do
        let headers = map snd rows
        result <- Artifact.readClosureObject Nothing M.empty headers root
        ioReturn (mapEither ((,) rows) result)

-- Both queries start from a checked linked program. The first erases types;
-- the second observes the existing whole-program optimizer's result. No
-- function-level optimization facts are replayed across unrelated programs.
data CodegenResult = CodegenResult [String] Bool Bool String String String

codeChunks (CodegenResult chunks _ _ _ _ _) = chunks

inputReused (CodegenResult _ reused _ _ _ _) = reused

optimizedReused (CodegenResult _ _ reused _ _ _) = reused

inputDigest (CodegenResult _ _ _ digest _ _) = digest

optimizedDigest (CodegenResult _ _ _ _ digest _) = digest

compilerDigest (CodegenResult _ _ _ _ _ digest) = digest

validDigestFrom :: String -> Int -> Bool
validDigestFrom value index =
  if (index == stringLength value)
    then True
    else
      let code = stringCodeAt value index
       in ( (((code >= 48) && (code <= 57)) || ((code >= 97) && (code <= 102)))
              && validDigestFrom value (index + 1)
          )

validDigest value = ((stringLength value == 64) && validDigestFrom value 0)

cacheFields :: String -> String -> String -> [String]
cacheFields key codeHash objectId =
  ["MLF-CODEGEN-CACHE-1", key, codeHash, objectId]

encodeCached key codeHash objectId =
  let fields = cacheFields key codeHash objectId
   in Separate.pack (snoc fields (Separate.fingerprint (Separate.pack fields)))

decodeCached key text =
  do
    fields <- Separate.unpack text
    let matchValueShared1 = fields
     in case matchValueShared1 of
          matchValueShared2 : matchValueShared3 ->
            if MLF.Primitive.eqString matchValueShared2 "MLF-CODEGEN-CACHE-1"
              then case matchValueShared3 of
                matchValueShared4 : matchValueShared5 ->
                  case matchValueShared5 of
                    matchValueShared6 : matchValueShared7 ->
                      case matchValueShared7 of
                        matchValueShared8 : matchValueShared9 ->
                          case matchValueShared9 of
                            matchValueShared10 : matchValueShared11 ->
                              case matchValueShared11 of
                                [] ->
                                  let savedKey = matchValueShared4
                                   in let codeHash = matchValueShared6
                                       in let objectId = matchValueShared8
                                           in let checksum = matchValueShared10
                                               in do
                                                    ensure
                                                      (eqString key savedKey)
                                                      "code generation cache key mismatch"
                                                    ensure
                                                      (validDigest codeHash && validDigest objectId)
                                                      "invalid code generation cache digest"
                                                    ensure
                                                      ( eqString
                                                          checksum
                                                          ( Separate.fingerprint
                                                              ( Separate.pack
                                                                  (cacheFields savedKey codeHash objectId)
                                                              )
                                                          )
                                                      )
                                                      "code generation cache metadata checksum mismatch"
                                                    ensure
                                                      (eqString text (encodeCached savedKey codeHash objectId))
                                                      "noncanonical code generation cache metadata"
                                                    Right (codeHash, objectId)
                                _ -> Left "unsupported code generation cache metadata"
                            _ -> Left "unsupported code generation cache metadata"
                        _ -> Left "unsupported code generation cache metadata"
                    _ -> Left "unsupported code generation cache metadata"
                _ -> Left "unsupported code generation cache metadata"
              else Left "unsupported code generation cache metadata"
          _ -> Left "unsupported code generation cache metadata"

readCached directory metadata key =
  do
    input <- Separate.readStrict metadata
    case bindEither input (decodeCached key) of
      Left error -> ioReturn (Left error)
      Right (expected, objectId) ->
        do
          let path = (directory ++ ("/objects/" ++ (objectId ++ ".ll")))
          present <- fileExists path
          if not present
            then ioReturn (Left "missing cached LLVM output")
            else do
              actual <- fileDigest path
              if not (eqString expected actual)
                then ioReturn (Left "cached LLVM output checksum mismatch")
                else do
                  code <- readFile path
                  ioReturn (Right ([code], actual, objectId))

digestKey directory key =
  do
    writeFile (directory ++ "/query-key.new") key
    fileDigest (directory ++ "/query-key.new")

saltedKey compiler key =
  Separate.pack ["MLF-CODEGEN-QUERY-1", compiler, key]

reportJSON result =
  ( "{\"format\":1,\"input_reused\":"
      ++ ( Query.boolean (inputReused result)
             ++ ( ",\"optimized_reused\":"
                    ++ ( Query.boolean (optimizedReused result)
                           ++ ( ",\"compiler\":"
                                  ++ ( Query.jsonString (compilerDigest result)
                                         ++ ( ",\"input_key\":"
                                                ++ ( Query.jsonString (inputDigest result)
                                                       ++ (",\"optimized_key\":" ++ (Query.jsonString (optimizedDigest result) ++ "}\n"))
                                                   )
                                            )
                                     )
                              )
                       )
                )
         )
  )

saveReport :: String -> CodegenResult -> IO (Either String CodegenResult)
saveReport path result =
  do
    saved <- Query.writeCache path (reportJSON result)
    ioReturn (mapEither (\_ -> result) saved)

emitLocked newtypeRows directory compiler requireIO checked inputKey =
  do
    let input = saltedKey compiler inputKey
    inputId <- digestKey directory input
    let inputPath = (directory ++ ("/inputs/" ++ (inputId ++ ".mlfcg")))
    cached <- readCached directory inputPath input
    case cached of
      Right (chunks, _, optimizedId) ->
        ioReturn (Right (CodegenResult chunks True False inputId optimizedId compiler))
      Left _ ->
        case LLVM.prepareCheckedWithNewtypes newtypeRows requireIO checked of
          Left error -> ioReturn (Left error)
          Right prepared ->
            do
              let optimized = saltedKey compiler (LLVM.preparedKey prepared)
              optimizedId <- digestKey directory optimized
              let optimizedPath = (directory ++ ("/prepared/" ++ (optimizedId ++ ".mlfcg")))
              rawPrior <- readCached directory optimizedPath optimized
              let prior =
                    bindEither
                      rawPrior
                      ( \(chunks, hash, objectId) ->
                          do
                            ensure
                              (eqString objectId optimizedId)
                              "prepared code generation object identity mismatch"
                            Right (chunks, hash, objectId)
                      )
              generated <-
                case prior of
                  Right (chunks, hash, objectId) ->
                    ioReturn (Right (True, chunks, hash))
                  Left _ ->
                    case LLVM.emitPreparedChunks prepared of
                      Left error -> ioReturn (Left error)
                      Right chunks ->
                        do
                          let output = (directory ++ ("/objects/" ++ (optimizedId ++ ".ll")))
                              text = concatStrings chunks
                          written <- Query.writeCache output text
                          case written of
                            Left error -> ioReturn (Left error)
                            Right _ ->
                              do
                                hash <- fileDigest output
                                saved <-
                                  Query.writeCache
                                    optimizedPath
                                    (encodeCached optimized hash optimizedId)
                                ioReturn (mapEither (\_ -> (False, [text], hash)) saved)
              case generated of
                Left error -> ioReturn (Left error)
                Right (hit, chunks, hash) ->
                  do
                    saved <- Query.writeCache inputPath (encodeCached input hash optimizedId)
                    case saved of
                      Left error -> ioReturn (Left error)
                      Right _ ->
                        ioReturn
                          (Right (CodegenResult chunks False hit inputId optimizedId compiler))

emitChecked :: String -> Bool -> Checked.CheckedTerm -> IO (Either String CodegenResult)
emitChecked = emitCheckedWithNewtypes []

emitCheckedWithNewtypes :: [(String, String, String)] -> String -> Bool -> Checked.CheckedTerm -> IO (Either String CodegenResult)
emitCheckedWithNewtypes newtypeRows directory requireIO checked =
  emitWithFacts newtypeRows (ioBind getExecutablePath fileDigest) directory requireIO checked (LLVM.checkedInputKeyWithNewtypes newtypeRows requireIO checked)

emitCrateChecked :: String -> Bool -> Checked.CheckedTerm -> IO (Either String CodegenResult)
emitCrateChecked = emitCrateCheckedWithNewtypes []

emitCrateCheckedWithNewtypes :: [(String, String, String)] -> String -> Bool -> Checked.CheckedTerm -> IO (Either String CodegenResult)
emitCrateCheckedWithNewtypes newtypeRows = emitCrateCheckedWithNewtypesUsing newtypeRows (ioBind getExecutablePath fileDigest)

emitCrateCheckedUsing compiler directory requireIO checked =
  emitCrateCheckedWithNewtypesUsing [] compiler directory requireIO checked

emitCrateCheckedWithNewtypesUsing newtypeRows compiler directory requireIO checked =
  emitWithFacts newtypeRows compiler directory requireIO checked (LLVM.crateInputKeyWithNewtypes newtypeRows requireIO checked)

emitWithKey ::
  String ->
  Bool ->
  Checked.CheckedTerm ->
  Either String String ->
  IO (Either String CodegenResult)
emitWithKey = emitWithKeyUsing (ioBind getExecutablePath fileDigest)

emitWithKeyUsing readCompiler directory requireIO checked key =
  emitWithFacts [] readCompiler directory requireIO checked key

emitWithFacts newtypeRows readCompiler directory requireIO checked key =
  case key of
    Left error -> ioReturn (Left error)
    Right inputKey ->
      if (stringLength directory == 0)
        then ioReturn (Left "code generation cache directory is empty")
        else do
          let cache = Query.cachePath directory
          made <-
            mapM
              Query.ensureDirectory
              [cache ++ "/inputs", cache ++ "/prepared", cache ++ "/objects"]
          if any isLeft made
            then ioReturn (Left "cannot create code generation query cache")
            else do
              compiler <- readCompiler
              lock <- acquireFileLock (cache ++ "/.lock")
              result <- emitLocked newtypeRows cache compiler requireIO checked inputKey
              releaseFileLock lock
              ioReturn result

emitCheckedChunks directory requireIO checked =
  do
    result <- emitChecked directory requireIO checked
    ioReturn (mapEither codeChunks result)

-- Reports are explicit invocation outputs. They are never mutable cache-wide
-- state: callers can emit different targets concurrently without attribution
-- races after the emission lock has been released.
emitFileResult directory requireIO path =
  do
    loaded <- Artifact.loadInterfaces [path]
    case loaded of
      Left error -> ioReturn (Left error)
      Right interfaces -> do
        let newtypeRows = closureNewtypeRows (map snd interfaces)
        checked <- Artifact.linkCheckedClosure Nothing (\_ _ -> ioReturn Nothing) M.empty interfaces Nothing
        case checked of
          Left error -> ioReturn (Left error)
          Right term ->
            emitCrateCheckedWithNewtypes newtypeRows directory requireIO term

emitFile directory requireIO path =
  do
    result <- emitFileResult directory requireIO path
    ioReturn (mapEither codeChunks result)

emitFileReport directory requireIO path report =
  do
    result <- emitFileResult directory requireIO path
    case result of
      Left error -> ioReturn (Left error)
      Right generated ->
        do
          saved <- saveReport report generated
          ioReturn (mapEither codeChunks saved)
