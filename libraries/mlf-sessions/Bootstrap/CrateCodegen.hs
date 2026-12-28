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

import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateQuery as Query
import qualified Bootstrap.Host as Host
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.LLVM.Build as Build
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.NCG.COFF as COFF
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.NameEncoding as NameEncoding
import qualified Bootstrap.Native.Prepare as Native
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

compareBoolList :: [Bool] -> [Bool] -> Int
compareBoolList xs ys =
  case (xs, ys) of
    ([], []) -> 0
    ([], _ : _) -> 0 - 1
    (_ : _, []) -> 1
    (a : ar, b : br) ->
      if a == b
        then compareBoolList ar br
        else if a then 1 else 0 - 1

compareStrictRow :: (String, [Bool], String) -> (String, [Bool], String) -> Int
compareStrictRow (c1, b1, w1) (c2, b2, w2) =
  let cCtor = compareString c1 c2
   in if cCtor /= 0
        then cCtor
        else
          let cBits = compareBoolList b1 b2
           in if cBits /= 0 then cBits else compareString w1 w2

-- Verify structurally that a CrateInterface's frontendStrictFields row names a
-- constructor owned by this crate and that its wrapperKey equals the exact
-- `$strict$` wrapper entity key independently derived per Module.hs:3683-3692
-- (no substring matching). Also checks ownBindings when bindings are present.
validInterfaceStrictRow ::
  String ->
  (Modules.Entity -> String) ->
  Set String ->
  Set String ->
  Bool ->
  String ->
  Int ->
  (String, [Bool], String) ->
  Bool
validInterfaceStrictRow encodedId definition owners ownBindings hasBindings tyPrefix prefixLen (ctorName, _, wrapperKey) =
  let hasOwnedWrapper expectedWrapper =
        eqString wrapperKey expectedWrapper
          && (not hasBindings || Set.member compareString expectedWrapper ownBindings)
   in if Artifact.startsWith tyPrefix ctorName
        then case NameEncoding.decodeCompactName (stringSlice ctorName prefixLen (stringLength ctorName - prefixLen)) of
          Nothing -> False
          Just packed ->
            case Separate.decodeEntity packed of
              Right entity@(Modules.Entity owner rawCtor (Modules.Constructor _)) ->
                let expectedWrapper = definition (Modules.Entity owner ("$strict$" ++ rawCtor) Modules.Value)
                 in Set.member compareString owner owners
                      && eqString (definition entity) ctorName
                      && hasOwnedWrapper expectedWrapper
              _ -> False
        else
          if Set.member compareString "Prelude" owners
            then
              let encPrelude = Separate.encoded "Prelude"
                  preludePrefix = "Module_" ++ encPrelude ++ "z_"
                  preludePrefixLen = stringLength preludePrefix
               in if Artifact.startsWith preludePrefix ctorName
                    then
                      let expectedWrapper =
                            "module_"
                              ++ encPrelude
                              ++ "z_"
                              ++ Separate.encoded "$strict$"
                              ++ stringSlice ctorName preludePrefixLen (stringLength ctorName - preludePrefixLen)
                       in stringLength ctorName > preludePrefixLen && hasOwnedWrapper expectedWrapper
                    else
                      let expectedWrapper = definition (Modules.Entity "Prelude" ("$strict$" ++ ctorName) Modules.Value)
                       in stringLength ctorName > 0 && hasOwnedWrapper expectedWrapper
            else False

-- Collect declared strict-field rows across the crate closure strictly from
-- authenticated frontendStrictFields metadata (never guessing private `!` from
-- lowered DataDecls). Every row is structurally verified against its owning
-- crate/module and independently derived canonical `$strict$` wrapper key;
-- any malformed/misbound row poisons its constructor and wrapper key across
-- the closure, while valid rows deduplicate ONLY exact-identical triples so
-- cross-crate conflicts reach ConstructorFacts without first-wins masking.
closureStrictRows :: [Artifact.CrateInterface] -> [(String, [Bool], String)]
closureStrictRows interfaces =
  let insertNonEmpty s set = if eqString s "" then set else Set.insert compareString s set
      stepIface acc iface =
        let rows = Modules.frontendStrictFields (Artifact.crateFrontend iface)
         in if null rows
              then acc
              else
                let encodedId = Separate.compactName (Artifact.crateId iface)
                    definition = Artifact.definitionNameEncoded encodedId
                    owners = Set.fromList compareString (Artifact.crateModules iface)
                    rawBindings = Artifact.crateBindings iface
                    hasBindings = not (null rawBindings)
                    ownBindings =
                      if hasBindings
                        then Set.fromList compareString (map fst rawBindings)
                        else Set.empty
                    tyPrefix = "Module_c1_" ++ encodedId ++ "_"
                    prefixLen = stringLength tyPrefix
                    stepRow (seen, revRows, badCtors, badWrappers) row@(ctorName, _, wrapperKey) =
                      if validInterfaceStrictRow encodedId definition owners ownBindings hasBindings tyPrefix prefixLen row
                        then
                          if Set.member compareString ctorName badCtors || Set.member compareString wrapperKey badWrappers
                            then (seen, revRows, badCtors, badWrappers)
                            else
                              if Set.member compareStrictRow row seen
                                then (seen, revRows, badCtors, badWrappers)
                                else
                                  let seen' = Set.insert compareStrictRow row seen
                                      revRows' = row : revRows
                                   in seq seen' (seq revRows' (seen', revRows', badCtors, badWrappers))
                        else
                          let badCtors' = insertNonEmpty ctorName badCtors
                              badWrappers' = insertNonEmpty wrapperKey badWrappers
                           in seq badCtors' (seq badWrappers' (seen, revRows, badCtors', badWrappers'))
                 in foldlStrict stepRow acc rows
      (_, rawRevRows, badCtors, badWrappers) =
        foldlStrict stepIface (Set.empty, [], Set.empty, Set.empty) interfaces
      filterClean acc row@(ctorName, _, wrapperKey) =
        if Set.member compareString ctorName badCtors || Set.member compareString wrapperKey badWrappers
          then acc
          else let next = row : acc in seq next next
   in if Set.null badCtors && Set.null badWrappers
        then reverse rawRevRows
        else foldlStrict filterClean [] rawRevRows

-- The producer checks its own implementation. Foreign factory arguments
-- and their data layouts need only the authenticated dependency interfaces.
loadNativeFile :: String -> IO (Either String ([(String, Artifact.CrateInterface)], Artifact.CrateObject))
loadNativeFile path = do
  loaded <- loadNativeFileSnapshot path
  ioReturn (mapEither snd loaded)

-- A native plan may pin the same interface again while opening providers
-- and unfolding tables. Retain the immutable reads for this command only.
-- Pin verification always rereads the file and compares every byte.
loadNativeFileSnapshot ::
  String ->
  IO (Either String (Map String Artifact.PublishedMetadata, ([(String, Artifact.CrateInterface)], Artifact.CrateObject)))
loadNativeFileSnapshot path = do
  prelude@(Artifact.PlanPrelude slot) <- Artifact.newPlanPrelude
  loaded <- Artifact.loadGraphWithPrelude (Just prelude) M.empty [] [] [path]
  case loaded of
    Left message -> ioReturn (Left message)
    Right rows -> case reverse rows of
      [] -> ioReturn (Left "no root crate metadata")
      root : _ -> do
        let headers = map snd rows
        result <- Artifact.readClosureObject Nothing M.empty headers root
        snapshots <- stToIO (readSTArray slot 0)
        ioReturn (mapEither (\object -> (snapshots, (rows, object))) result)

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

emitLocked strictRows newtypeRows directory compiler requireIO checked inputKey =
  do
    let input = saltedKey compiler inputKey
    inputId <- digestKey directory input
    let inputPath = (directory ++ ("/inputs/" ++ (inputId ++ ".mlfcg")))
    cached <- readCached directory inputPath input
    case cached of
      Right (chunks, _, optimizedId) ->
        ioReturn (Right (CodegenResult chunks True False inputId optimizedId compiler))
      Left _ ->
        case LLVM.prepareCheckedWithFacts strictRows newtypeRows requireIO checked of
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
emitChecked = emitCheckedWithFacts [] []

emitCheckedWithNewtypes :: [(String, String, String)] -> String -> Bool -> Checked.CheckedTerm -> IO (Either String CodegenResult)
emitCheckedWithNewtypes = emitCheckedWithFacts []

emitCheckedWithFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  String ->
  Bool ->
  Checked.CheckedTerm ->
  IO (Either String CodegenResult)
emitCheckedWithFacts strictRows newtypeRows directory requireIO checked =
  emitWithFacts strictRows newtypeRows (ioBind getExecutablePath fileDigest) directory requireIO checked (LLVM.checkedInputKeyWithFacts strictRows newtypeRows requireIO checked)

emitCrateChecked :: String -> Bool -> Checked.CheckedTerm -> IO (Either String CodegenResult)
emitCrateChecked = emitCrateCheckedWithFacts [] []

emitCrateCheckedWithNewtypes :: [(String, String, String)] -> String -> Bool -> Checked.CheckedTerm -> IO (Either String CodegenResult)
emitCrateCheckedWithNewtypes = emitCrateCheckedWithFacts []

emitCrateCheckedWithFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  String ->
  Bool ->
  Checked.CheckedTerm ->
  IO (Either String CodegenResult)
emitCrateCheckedWithFacts strictRows newtypeRows =
  emitCrateCheckedWithFactsUsing strictRows newtypeRows (ioBind getExecutablePath fileDigest)

emitCrateCheckedUsing compiler directory requireIO checked =
  emitCrateCheckedWithFactsUsing [] [] compiler directory requireIO checked

emitCrateCheckedWithNewtypesUsing newtypeRows =
  emitCrateCheckedWithFactsUsing [] newtypeRows

emitCrateCheckedWithFactsUsing strictRows newtypeRows compiler directory requireIO checked =
  emitWithFacts strictRows newtypeRows compiler directory requireIO checked (LLVM.crateInputKeyWithFacts strictRows newtypeRows requireIO checked)

emitWithKey ::
  String ->
  Bool ->
  Checked.CheckedTerm ->
  Either String String ->
  IO (Either String CodegenResult)
emitWithKey = emitWithKeyUsing (ioBind getExecutablePath fileDigest)

emitWithKeyUsing readCompiler directory requireIO checked key =
  emitWithFacts [] [] readCompiler directory requireIO checked key

emitWithFacts strictRows newtypeRows readCompiler directory requireIO checked key =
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
              result <- emitLocked strictRows newtypeRows cache compiler requireIO checked inputKey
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
        let ifaces = map snd interfaces
            strictRows = closureStrictRows ifaces
            newtypeRows = closureNewtypeRows ifaces
        checked <- Artifact.linkCheckedClosure Nothing (\_ _ -> ioReturn Nothing) M.empty interfaces Nothing
        case checked of
          Left error -> ioReturn (Left error)
          Right term ->
            emitCrateCheckedWithFacts strictRows newtypeRows directory requireIO term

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

-- Direct objects are final code, not a serialization of the prepared
-- program. Each target keeps its own immutable cache namespace.
objectBackend :: String
objectBackend = Target.objectBackend

objectCodegenFor :: Target.Target -> String
objectCodegenFor = Target.targetCodegen

objectTargetFor :: Target.Target -> String
objectTargetFor = Target.targetName

objectCPUFor :: Target.Target -> String
objectCPUFor = Target.targetCPU

objectLayoutFor :: Target.Target -> String
objectLayoutFor = Target.targetLayout

objectKeyFieldsFor :: Target.Target -> [String]
objectKeyFieldsFor target = Target.targetKeyFields target Native.runtimeAbi

objectCodegen :: String
objectCodegen = objectCodegenFor Target.defaultTarget

objectTarget :: String
objectTarget = objectTargetFor Target.defaultTarget

objectCPU :: String
objectCPU = objectCPUFor Target.defaultTarget

objectLayout :: String
objectLayout = objectLayoutFor Target.defaultTarget

objectKeyFields :: [String]
objectKeyFields = objectKeyFieldsFor Target.defaultTarget

-- Inspect the same byte snapshot that is hashed and eventually published.
-- The Mach-O format is a relocatable 64-bit little-endian arm64 object.
checkMachOArm64 :: ByteArray -> IO (Either String ())
checkMachOArm64 bytes = do
  size <- lengthByteArray bytes
  if size < 32 || size > Storage.maxBytes
    then ioReturn (Left "invalid native object size")
    else do
      let word offset = do
            a <- readByteArray bytes offset
            b <- readByteArray bytes (offset + 1)
            c <- readByteArray bytes (offset + 2)
            d <- readByteArray bytes (offset + 3)
            ioReturn (a + shiftLInt b 8 + shiftLInt c 16 + shiftLInt d 24)
      magic <- word 0
      cpu <- word 4
      kind <- word 12
      count <- word 16
      commands <- word 20
      let end = 32 + commands
          invalid = ioReturn (Left "invalid Mach-O load commands")
          walk offset remaining =
            if remaining == 0
              then ioReturn (ensure (offset == end) "Mach-O load command size mismatch")
              else
                if offset + 8 > end
                  then invalid
                  else do
                    width <- word (offset + 4)
                    if width < 8 || andInt width 7 /= 0 || width > end - offset
                      then invalid
                      else walk (offset + width) (remaining - 1)
      if magic == 4277009103 && cpu == 16777228 && kind == 1 && count > 0 && count * 8 <= commands && commands <= size - 32
        then walk 32 count
        else ioReturn (Left "expected a Darwin arm64 Mach-O object")

checkELF64 :: Int -> String -> ByteArray -> IO (Either String ())
checkELF64 expectedMachine description bytes = do
  size <- lengthByteArray bytes
  if size < 64 || size > Storage.maxBytes
    then ioReturn (Left ("expected a " ++ description ++ " ELF64 object"))
    else do
      let half offset = do
            a <- readByteArray bytes offset
            b <- readByteArray bytes (offset + 1)
            ioReturn (a + shiftLInt b 8)
          word offset = do
            a <- readByteArray bytes offset
            b <- readByteArray bytes (offset + 1)
            c <- readByteArray bytes (offset + 2)
            d <- readByteArray bytes (offset + 3)
            ioReturn (a + shiftLInt b 8 + shiftLInt c 16 + shiftLInt d 24)
          wide offset = do
            lo <- word offset
            hi <- word (offset + 4)
            ioReturn (if hi == 0 && lo >= 0 then lo else 0 - 1)
      magic <- word 0
      eiClass <- readByteArray bytes 4
      eiData <- readByteArray bytes 5
      eiVersion <- readByteArray bytes 6
      eType <- half 16
      eMachine <- half 18
      eVersion <- word 20
      eShOff <- wide 40
      eEhSize <- half 52
      eShEntSize <- half 58
      eShNum <- half 60
      eShStrNdx <- half 62
      let walk index =
            if index == eShNum
              then ioReturn (Right ())
              else do
                let p = eShOff + index * 64
                shType <- word (p + 4)
                shOff <- wide (p + 24)
                shSize <- wide (p + 32)
                shLink <- word (p + 40)
                shInfo <- word (p + 44)
                shEntSize <- wide (p + 56)
                if index == 0
                  then
                    if shType == 0 && shOff == 0 && shSize == 0
                      then walk 1
                      else ioReturn (Left "invalid ELF64 null section header")
                  else
                    if shType /= 0 && shType /= 8 && (shOff < 0 || shSize < 0 || shOff > size || shSize > size - shOff)
                      then ioReturn (Left "ELF64 section extends past object")
                      else
                        if index == eShStrNdx && (shType /= 3 || shSize <= 0)
                          then ioReturn (Left "invalid ELF64 section string table")
                          else
                            if shType == 2
                              then
                                if shEntSize /= 24 || shSize < 24 || remInt shSize 24 /= 0 || shLink == 0 || shLink >= eShNum || shInfo < 1 || shInfo > shSize / 24
                                  then ioReturn (Left "invalid ELF64 symbol table")
                                  else do
                                    linkType <- word (eShOff + shLink * 64 + 4)
                                    if linkType /= 3
                                      then ioReturn (Left "invalid ELF64 symbol table")
                                      else walk (index + 1)
                              else
                                if shType == 4
                                  then
                                    if shEntSize /= 24 || remInt shSize 24 /= 0 || shLink == 0 || shLink >= eShNum || shInfo == 0 || shInfo >= eShNum
                                      then ioReturn (Left "invalid ELF64 relocation table")
                                      else do
                                        linkType <- word (eShOff + shLink * 64 + 4)
                                        infoType <- word (eShOff + shInfo * 64 + 4)
                                        infoSize <- wide (eShOff + shInfo * 64 + 32)
                                        if linkType /= 2 || (infoType /= 1 && infoType /= 8) || (shSize > 0 && infoSize <= 0)
                                          then ioReturn (Left "invalid ELF64 relocation table")
                                          else walk (index + 1)
                                  else walk (index + 1)
      if magic
        == 0x464c457f
        && eiClass
        == 2
        && eiData
        == 1
        && eiVersion
        == 1
        && eType
        == 1
        && eMachine
        == expectedMachine
        && eVersion
        == 1
        && eEhSize
        == 64
        && eShEntSize
        == 64
        && eShNum
        > 0
        && eShStrNdx
        > 0
        && eShStrNdx
        < eShNum
        && eShOff
        >= 64
        && andInt eShOff 7
        == 0
        && eShOff
        <= size
        && eShNum
        <= (size - eShOff)
        / 64
        then walk 0
        else ioReturn (Left ("expected a " ++ description ++ " ELF64 object"))

checkCOFF64 :: ByteArray -> IO (Either String ())
checkCOFF64 bytes = COFF.validateCOFF64 Storage.maxBytes bytes

checkObjectFor :: Target.Target -> ByteArray -> IO (Either String ())
checkObjectFor target bytes = case target of
  Target.TargetDarwinArm64 -> checkMachOArm64 bytes
  Target.TargetLinuxArm64 -> checkELF64 183 "Linux arm64" bytes
  Target.TargetLinuxX86_64 -> checkELF64 62 "Linux x86_64" bytes
  Target.TargetWindowsX86_64 -> checkCOFF64 bytes

checkObject :: ByteArray -> IO (Either String ())
checkObject = checkObjectFor Target.defaultTarget

-- Reject a backend receipt wider than the checked unit even when the
-- backend did produce a structurally correct object file.
checkWorkers (Native.PreparedNativeUnit (Native.NativeBody _ _ _ _ _ bindings) entry) exports references =
  case bindings of
    Native.NativeBindings _ _ workers _ -> do
      let admitted =
            M.fromList
              compareString
              (map (\worker -> (Build.directWorkerSymbol worker, Build.directWorkerArity worker)) (IM.elems workers))
          valid (name, arity) = case M.lookup compareString name admitted of
            Just expected -> arity == expected
            Nothing -> False
      ensure (all valid references) "unadmitted direct worker reference from object emitter"
      case entry of
        Native.LibraryEntry _ _ _ _ _ candidates ->
          let slots = IM.fromList candidates
           in ensure
                (all (\worker -> IM.member (Codegen.directExportSlot worker) slots) exports)
                "object emitter exported a worker outside the approved library slots"
        _ -> ensure (null exports) "unexpected direct worker export from an executable root"

lowerObjectFor target lower unit = do
  result <- lower unit
  case result of
    Left message -> ioReturn (Left message)
    Right native@(Native.NativeObject bytes exports references) -> do
      checked <- checkObjectFor target bytes
      ioReturn
        ( do
            _ <- checked
            _ <- checkWorkers unit exports references
            Right native
        )

lowerObject = lowerObjectFor Target.defaultTarget

lowerRootObjectFor target lower unit = do
  result <- lowerObjectFor target lower unit
  ioReturn
    ( do
        Native.NativeObject bytes exports _ <- result
        ensure (null exports) "unexpected direct worker export from an executable root"
        Right bytes
    )

lowerRootObject = lowerRootObjectFor Target.defaultTarget

-- Exclusive markers for operations outside the in-process emitter. Use
-- fixed diagnostic keys only, and do not force pure data on normal builds.
nativePhase :: forall a. String -> (a -> ()) -> IO a -> IO a
nativePhase label demand action = do
  option <- getEnv "MLF_NCG_PROFILE"
  if eqString option "1"
    then do
      start <- Host.phaseClock
      result <- action
      seq (demand result) (ioReturn ())
      end <- Host.phaseClock
      putErr ("MLF_NCG_PHASE {\"" ++ label ++ "\":" ++ showInt (end - start) ++ "}\n")
      ioReturn result
    else action

emitCheckedObjectWithFactsFor target lower strictRows newtypes checked = do
  let prepare = LLVM.prepareCheckedWithFacts strictRows newtypes False checked
      demand entry = LLVM.demandNativeUnit (LLVM.preparedNativeUnit entry)
  result <- nativePhase "prepare_ms" (Host.phaseEither demand) (ioReturn prepare)
  case result of
    Left message -> ioReturn (Left message)
    Right prepared -> lowerRootObjectFor target lower (LLVM.preparedNativeUnit prepared)

emitCheckedObjectWithFacts = emitCheckedObjectWithFactsFor Target.defaultTarget

emitCheckedObjectFor target lower newtypes checked =
  emitCheckedObjectWithFactsFor target lower [] newtypes checked

emitCheckedObject = emitCheckedObjectFor Target.defaultTarget

data ObjectResult = ObjectResult ByteArray String Bool Bool String String String

objectBytes (ObjectResult bytes _ _ _ _ _ _) = bytes

reportObjectFor target (ObjectResult _ digest inputHit preparedHit input optimized compiler) =
  concatStringList
    [ "{\"format\":1,\"kind\":\"object\",\"backend\":",
      Query.jsonString objectBackend,
      ",\"target\":",
      Query.jsonString (objectTargetFor target),
      ",\"codegen_id\":",
      Query.jsonString (objectCodegenFor target),
      ",\"runtime_abi\":",
      Query.jsonString Native.runtimeAbi,
      ",\"object_sha256\":",
      Query.jsonString digest,
      ",\"input_reused\":",
      Query.boolean inputHit,
      ",\"optimized_reused\":",
      Query.boolean preparedHit,
      ",\"compiler\":",
      Query.jsonString compiler,
      ",\"input_key\":",
      Query.jsonString input,
      ",\"optimized_key\":",
      Query.jsonString optimized,
      "}\n"
    ]

reportObject = reportObjectFor Target.defaultTarget

-- The frontend input key and the optimized key both include the producer,
-- runtime ABI and target. The caller's context binds additional runtime,
-- toolchain, import contract and option digests for package builds.
objectCacheKeyFor target compiler context phase key =
  ioBind
    (byteArrayFromString (Separate.pack (append (objectKeyFieldsFor target) [compiler, context, phase, key])))
    byteArrayDigest

objectCacheKey = objectCacheKeyFor Target.defaultTarget

objectPath cache identity = cache ++ "/objects/" ++ identity ++ ".o"

objectIndex cache identity = cache ++ "/prepared/" ++ identity ++ ".mlfcgo"

readObjectIndex path key = do
  text <- Separate.readStrict path
  ioReturn (bindEither text (decodeCached key))

-- Authenticate both levels on an input hit. An altered pointer cannot
-- bypass the prepared record, even if it still names an existing file.
readPreparedObjectFor target cache identity expected = do
  index <- readObjectIndex (objectIndex cache identity) identity
  case index of
    Left message -> ioReturn (Left message)
    Right (digest, recorded) ->
      if not (eqString recorded identity && maybe True (eqString digest) expected)
        then ioReturn (Left "cached native object identity mismatch")
        else do
          raw <- Storage.readRaw (objectPath cache identity)
          case raw of
            Left message -> ioReturn (Left message)
            Right bytes -> do
              actual <- byteArrayDigest bytes
              if not (eqString actual digest)
                then ioReturn (Left "cached native object checksum mismatch")
                else do
                  checked <- checkObjectFor target bytes
                  ioReturn (mapEither (\_ -> (bytes, actual)) checked)

readPreparedObject = readPreparedObjectFor Target.defaultTarget

publishPreparedObject cache identity bytes = do
  digest <- byteArrayDigest bytes
  saved <- Storage.writeRawAtomic (objectPath cache identity) bytes
  case saved of
    Left message -> ioReturn (Left message)
    Right () -> do
      indexed <- Query.writeCache (objectIndex cache identity) (encodeCached identity digest identity)
      ioReturn (mapEither (\_ -> (bytes, digest)) indexed)

emitObjectLockedWithFactsFor target lower strictRows newtypes cache compiler context checked key = do
  input <- objectCacheKeyFor target compiler context "input" key
  let index = cache ++ "/inputs/" ++ input ++ ".mlfcgo"
      prepare = case LLVM.prepareCheckedWithFacts strictRows newtypes False checked of
        Left message -> ioReturn (Left message)
        Right prepared -> do
          optimized <- objectCacheKeyFor target compiler context "prepared" (LLVM.preparedKey prepared)
          prior <- readPreparedObjectFor target cache optimized Nothing
          result <- case prior of
            Right entry -> ioReturn (Right entry)
            Left _ -> do
              generated <- lowerRootObjectFor target lower (LLVM.preparedNativeUnit prepared)
              case generated of
                Left message -> ioReturn (Left message)
                Right bytes -> publishPreparedObject cache optimized bytes
          case result of
            Left message -> ioReturn (Left message)
            Right (bytes, digest) -> do
              saved <- Query.writeCache index (encodeCached input digest optimized)
              ioReturn (mapEither (\_ -> ObjectResult bytes digest False (not (isLeft prior)) input optimized compiler) saved)
  direct <- readObjectIndex index input
  case direct of
    Left _ -> prepare
    Right (digest, optimized) -> do
      prior <- readPreparedObjectFor target cache optimized (Just digest)
      case prior of
        Left _ -> prepare
        Right (bytes, _) -> ioReturn (Right (ObjectResult bytes digest True False input optimized compiler))

emitObjectLockedFor target lower newtypes = emitObjectLockedWithFactsFor target lower [] newtypes

emitObjectLocked = emitObjectLockedFor Target.defaultTarget

emitCachedObjectWithFactsFor target lower strictRows newtypes compiler context directory checked =
  case LLVM.checkedInputKeyWithFacts strictRows newtypes False checked of
    Left message -> ioReturn (Left message)
    Right key ->
      if eqString directory "" || not (validDigest compiler)
        then ioReturn (Left "invalid native object cache directory or producer digest")
        else do
          let cache = Query.cachePath directory ++ "/" ++ objectCodegenFor target
          made <- Host.mkdirNative [cache ++ "/inputs", cache ++ "/prepared", cache ++ "/objects"]
          if not made
            then ioReturn (Left "cannot create native object cache")
            else do
              lock <- acquireFileLock (cache ++ "/.lock")
              result <- emitObjectLockedWithFactsFor target lower strictRows newtypes cache compiler context checked key
              releaseFileLock lock
              ioReturn result

emitCachedObjectWithFacts = emitCachedObjectWithFactsFor Target.defaultTarget

emitCachedObjectFor target lower newtypes = emitCachedObjectWithFactsFor target lower [] newtypes

emitCachedObject = emitCachedObjectFor Target.defaultTarget
