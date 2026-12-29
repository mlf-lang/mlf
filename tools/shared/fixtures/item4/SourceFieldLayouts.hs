{-# LANGUAGE OverloadedStrings #-}
-- Focused host contract for the fresh-source/checked-layout boundary. This is
-- deliberately not a native, full-corpus, or compiler-publication receipt.
module Main where

import Prelude
import Control.Monad (unless, when, forM_, void)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Ascii
import Data.IORef (newIORef, modifyIORef', readIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.Environment (getArgs)
import System.Exit (exitSuccess)
import System.IO (hSetBuffering, stdout, BufferMode(LineBuffering))
import qualified Bootstrap.Types as T
import qualified Bootstrap.Data as D
import qualified Bootstrap.Crate as C
import qualified Bootstrap.CrateSession as Session
import qualified Bootstrap.CrateArtifact as A
import qualified Bootstrap.CrateQuery as Q
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.SourceInference as SI
import qualified Bootstrap.SourceEquality as E
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.Separate as U
import qualified Bootstrap.Map as M
import qualified Bootstrap.Runtime as R
import qualified Bootstrap.X.Check as Check
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Parser as XP
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as XT
import qualified Tests.IndependentCheck as Frozen
import qualified Tests.IndependentType as FrozenType
import qualified MLF.Host.Base as B

right label result = case result of
  T.Left message -> error (label ++ ": " ++ B.unpack message)
  T.Right value -> pure value
require label condition = unless condition (error label)
rejects fragment result = case result of
  T.Left message -> fragment `isInfixOf` B.unpack message
  T.Right _ -> False
sameData a b = map D.prettyDeclaration a == map D.prettyDeclaration b
sameInventory a b = sort (map (B.unpack . D.prettyDeclaration) a) ==
  sort (map (B.unpack . D.prettyDeclaration) b)
int = T.XCon "Int" []
unit = T.XCon "()" []
intField = T.Applied "Int" []
forallInt = T.XForall (T.XTyVar 0) T.XBot int
vacantField = T.Quantified "dead" T.Star intField
entity owner spelling role = Modules.Entity owner spelling role
symbol identity owner spelling role = A.definitionName identity (entity owner spelling role)
valueScheme iface owner spelling = case lookup
  (symbol (A.crateId iface) owner spelling Modules.Value) (A.crateBindings iface) of
    Just ty -> ty
    Nothing -> error ("missing exported scheme: " ++ B.unpack spelling)
layout name declarations = case filter ((== name) . D.datatypeName) declarations of
  [declaration] -> declaration
  _ -> error ("missing or duplicate layout: " ++ B.unpack name)
fieldOf declaration = case D.datatypeConstructors declaration of
  [T.ConstructorDecl _ [field]] -> field
  _ -> error "expected a one-field constructor"
-- This is the exact target wire contract, including every Quantified node.
-- DataDeclK with only Star parameters prints as the equivalent DataDecl.
containsLayout declaration declarations =
  any ((== D.prettyDeclaration declaration) . D.prettyDeclaration) declarations
one label values = case values of
  [value] -> value
  _ -> error (label ++ ": expected exactly one value")

-- The prescribed type is independent of inference. Check the emitted target,
-- its textual reload, and erasure with both production and frozen checkers.
checkedTarget label expected term = do
  current <- right (label ++ " production") (Check.checkClosed term)
  frozen <- right (label ++ " frozen") (Frozen.checkClosed term)
  require (label ++ " prescribed type")
    (XT.alphaEq current expected && FrozenType.alphaEq frozen expected)
  restored <- right (label ++ " target parse")
    (XP.parseTerm "<source-field-layout-roundtrip>" (Pretty.prettyTerm term))
  current2 <- right (label ++ " roundtrip production") (Check.checkClosed restored)
  frozen2 <- right (label ++ " roundtrip frozen") (Frozen.checkClosed restored)
  require (label ++ " roundtrip prescribed type")
    (XT.alphaEq current2 expected && FrozenType.alphaEq frozen2 expected)
  require (label ++ " roundtrip erasure")
    (X.equalErased (X.erase term) (X.erase restored))
openFragments object = case object of
  A.OpenCrateObject _ package -> map snd (Open.packageFragments package)
  _ -> error "expected the current open object format"

-- Reconstruct a checked fragment as a term only for the independent
-- checker and textual erasure oracle, not for serialization or linking.
checkFragments label object = do
  let fragments = openFragments object
  require (label ++ " must include checked declarations") (not (null fragments))
  forM_ fragments $ \fragment -> do
    let term = T.XWithData (Open.declarations (Open.context fragment))
          (foldr (uncurry T.XAbs) (Open.body fragment) (Open.parameters fragment))
        expected = foldr (T.XArrow . snd) unit (Open.parameters fragment)
    checkedTarget label expected term
    _ <- right (label ++ " open fragment audit") (Open.audit fragment)
    pure ()

source name body = B.literal ("module " ++ name ++ " where\n" ++ body ++ "\n")
prepare base name entry body dependencyPaths = do
  let path = B.literal (base ++ "/" ++ name ++ ".emlf")
      spec = C.CrateSpec (B.literal ("item4:source-fields:" ++ name))
        (B.literal entry) T.NoImplicitPrelude [(B.literal name,path)]
        dependencyPaths (B.literal (base ++ "/cache-" ++ name))
        (B.literal (base ++ "/builtin"))
  writeFile (B.unpack path) (B.unpack (source name body))
  imported <- A.loadInterfaces dependencyPaths >>= right "load saved metadata only"
  own <- C.loadSourcesInPackage (C.specIdentity spec) (C.specSources spec)
    >>= right "load own source only"
  bound <- right "bind the file source entry" (C.bindSourceEntry spec own)
  (ds,cs,plan) <- right "prepare current file layouts"
    (C.prepareFileCrate (\_ dataDecls classes _ planned _ _ -> (dataDecls,classes,planned)) bound imported own)
  pure (spec,imported,own,ds,cs,plan)

compile base name spec imported sources = do
  let out = base ++ "/" ++ name
      prefix = B.literal out
      metadata = B.v_concatString prefix ".mlfci"
  Session.compileSources spec sources imported prefix >>= right "compile and publish the file session"
  iface <- A.readInterface metadata >>= right "read the session's saved metadata"
  object <- A.readObject (B.v_concatString prefix ".mlfco") iface >>= right "read the session's saved checked object"
  report <- Ascii.unpack <$> Bytes.readFile (out ++ ".queries")
  metaBytes <- Bytes.readFile (out ++ ".mlfci")
  objectBytes <- Bytes.readFile (out ++ ".mlfco")
  pure (object,report,(metaBytes,objectBytes))

saveReload base name object = do
  let prefix = B.literal (base ++ "/" ++ name)
      metadata = B.v_concatString prefix ".mlfci"
  A.writeObjectEither prefix object >>= right "publish current checked fixture"
  iface <- A.readInterface metadata >>= right "reload fixture metadata"
  restored <- A.readObject (B.v_concatString prefix ".mlfco") iface >>= right "reload checked fixture"
  require "saved object bytes changed" (A.encodeObject restored == A.encodeObject object)
  pure (metadata,restored)

-- Verify both the counts and per-group flags against persisted fragments.
reportCounts inferred reused report =
  (",\"inferred_groups\":" ++ show inferred ++ ",\"reused_groups\":" ++ show reused ++ ",\"groups\":[")
    `isInfixOf` report
  && countToken "\"cached\":false," report == inferred
  && countToken "\"cached\":true," report == reused
  where
    countToken _ [] = 0 :: Int
    countToken token text@(_:rest)
      | token `isPrefixOf` text = 1 + countToken token (drop (length token) text)
      | otherwise = countToken token rest

cold object report = let n = length (openFragments object) in n > 0 && reportCounts n 0 report
warm object report = let n = length (openFragments object) in n > 0 && reportCounts 0 n report
metadataPath base name = B.literal (base ++ "/" ++ name ++ ".mlfci")

linkedInt label path = do
  checked <- A.linkCheckedFile path >>= right (label ++ " link saved objects")
  let term = Checked.term checked
  checkedTarget label int term
  (env,_) <- right (label ++ " runtime preparation") (R.prepare False term)
  result <- right (label ++ " erased runtime")
    (R.evaluate env (R.REnv M.empty) (X.erase term))
  require (label ++ " prescribed value") (case result of R.RInteger 42 -> True; _ -> False)

-- Compile an actual no-entry library instead of editing the authenticated
-- entry metadata of a finished object.
withoutEntry spec = case spec of
  C.CrateSpec identity _ mode sources deps cache prelude ->
    C.CrateSpec identity "" mode sources deps (B.v_concatString cache "-library") prelude
  C.AuthorizedBaseLibrary inner ->
    C.AuthorizedBaseLibrary (withoutEntry inner)

linkedLibrary label path expectedLayouts = do
  checked <- A.linkCheckedFile path >>= right (label ++ " exact library link")
  let term = Checked.term checked
  checkedTarget label unit term
  let layouts = case term of T.XWithData ds _ -> ds; _ -> []
  require (label ++ " preserves expected exact layouts")
    (all (`containsLayout` layouts) expectedLayouts)

-- This artifact is constructed and independently target-checked, never passed
-- through a source datatype canonicalizer. Its old nominal field and its old
-- class dictionary intentionally contain a vacuous universal. The selector is
-- already checked, so consumers must import it rather than regenerate its ABI.
legacyCrate retainMethodQuantifier = do
  let identity = "item4:source-fields:legacy"
      owner = "Legacy"
      dataName = symbol identity owner "Legacy" Modules.Datatype
      constructorName = symbol identity owner "Legacy" (Modules.Constructor "Legacy")
      className = symbol identity owner "LegacyTag" Modules.Class
      methodName = symbol identity owner "legacyMethod" (Modules.Method "LegacyTag")
      dictionaryName = B.v_concatString "Dict_" className
      dictionaryCtor = B.v_concatString "Make_" className
      selectorName = B.v_concatString "select_" methodName
      constructorValue = symbol identity owner "legacyConstructor" Modules.Value
      storedValue = symbol identity owner "legacyValue" Modules.Value
      declaration = T.DataDecl dataName [] [T.ConstructorDecl constructorName [vacantField]]
      ordinaryMethod = T.SArrow (T.STVar "a") (T.SCon "Int" [])
      methodType = if retainMethodQuantifier
        then T.SForall T.Flexible "dead" T.SBottom ordinaryMethod else ordinaryMethod
      klass = T.SClassDecl className [("a",T.Star)] [] [(methodName,methodType)]
      ordinaryField = T.Function (T.Parameter "a") intField
      methodField = if retainMethodQuantifier
        then T.Quantified "dead" T.Star ordinaryField else ordinaryField
      dictionary = T.DataDeclK dictionaryName [("a",T.Star)]
        [T.ConstructorDecl dictionaryCtor [methodField]]
      layouts = [declaration,dictionary]
      a = T.XTyVar 10
      d = T.XName 11 "dictionary"
      f = T.XName 12 "method"
      ordinarySelectedType = T.XArrow (T.XVar a) int
      selectedType = if retainMethodQuantifier
        then T.XForall (T.XTyVar 0) T.XBot ordinarySelectedType else ordinarySelectedType
      selector = T.XTypeAbs a T.XBot
        (T.XAbs d (T.XCon dictionaryName [T.XVar a])
          (T.XCase (T.XVarTerm d) selectedType
            [T.XAlternative (T.XConstructorPattern dictionaryCtor [T.Just f]) (T.XVarTerm f)]))
      value = T.XApp (T.XConstructor constructorName [])
        (T.XTypeAbs (T.XTyVar 1) T.XBot (T.XIntTerm 42))
      body = T.XLet (T.XName 20 constructorValue) (T.XConstructor constructorName [])
        (T.XLet (T.XName 21 storedValue) value
          (T.XLet (T.XName 22 selectorName) selector (T.XConstructor "()" [])))
      term = T.XWithData layouts body
  checkedTarget "manually checked legacy payload" unit term
  dataEnv <- right "legacy layout validation" (D.validateDeclarations layouts)
  found <- right "legacy checked binding inventory"
    (U.collectBindings dataEnv (T.XEnv M.empty M.empty) body)
  context <- right "handwritten checked attachment context" (Open.environment layouts)
  fragment <- right "independently authored open fragment" (Open.check context [] body)
  let binders rows = [(X.nameHint name,U.normalType ty) | (name,ty) <- rows]
      bindings = binders (Open.bindings fragment)
      expectedBindings = U.sortBindings (binders found)
      actualBindings = U.sortBindings bindings
      exports = [entity owner "Legacy" Modules.Datatype,
        entity owner "Legacy" (Modules.Constructor "Legacy"),
        entity owner "legacyConstructor" Modules.Value,
        entity owner "legacyValue" Modules.Value,
        entity owner "LegacyTag" Modules.Class,
        entity owner "legacyMethod" (Modules.Method "LegacyTag")]
      iface = A.CrateInterface identity [] [owner] [(owner,exports)] [(owner,[])]
        [declaration] [klass] [] layouts bindings "" "pending"
        [(name,False) | (name,_) <- bindings] Modules.emptyFrontendMetadata
  require "current wire order preserves the independently checked binding inventory"
    (length expectedBindings == length actualBindings &&
      and (zipWith U.sameSignature expectedBindings actualBindings))
  let ownerName = U.compactOpenGroupName identity (map fst bindings)
  object <- A.makeOpenObject iface [] [(ownerName,fragment)]
    >>= right "encode handwritten layouts in the current format"
  void (right "legacy interface validation" (A.validateInterface (A.objectInterface object)))
  void (right "legacy class ABI reconstruction" (A.validateLayouts [A.objectInterface object]))
  pure (object,declaration,dictionary,klass)

-- The payload remains well typed under either layout, so these failures cannot
-- be explained by an ill-typed body, a stale checksum, or a broken wire frame.
forgeryChecks base check selected = do
  let quantified = T.DataDecl "Forged" [] [T.ConstructorDecl "Forged" [vacantField]]
      canonical = T.DataDecl "Forged" [] [T.ConstructorDecl "Forged" [intField]]
      forged header payload =
        let term = T.XWithData [payload] (T.XConstructor "()" [])
            iface = U.UnitInterface "ForgedFragment" [] [] [header] [] [] []
              (U.fingerprint (Pretty.prettyTerm term))
        in U.UnitObject iface term
      crate header lowered fragments = A.makeObject
        (A.CrateInterface "item4:source-fields:forged" [] [] [] [] [header] [] []
          [lowered] [] "" "pending" [] Modules.emptyFrontendMetadata) fragments
  check "checked-layout key retains dead quantifiers"
    (Q.queryKey "forged" "compiler" [] [] [quantified] /=
      Q.queryKey "forged" "compiler" [] [] [canonical])
  forM_ [("quantified header / canonical payload",quantified,canonical),
         ("canonical header / quantified payload",canonical,quantified)] $ \(label,header,payload) ->
    when (maybe True ((label ++ ": ") `isPrefixOf`) selected) $ do
      let object = forged header payload
          key = Q.queryKey "forged" "compiler" [] [] [header]
          artifact = crate header header [object]
          matching = forged payload payload
      checkedTarget (label ++ " valid target control") unit (U.objectTerm object)
      check (label ++ ": exact cache context rejects")
        (rejects "cached datatype context mismatch"
          (Q.validateCached "ForgedFragment" [] [header] [] object))
      let path = B.literal (base ++ "/forged.mlfq")
      Q.writeLoweredCache path key object >>= right "write binary lowered cache"
      decoded <- Q.readLoweredCache key "ForgedFragment" [] [header] [] path
      check (label ++ ": encoded cache rejects") (rejects "cached datatype context mismatch" decoded)
      check (label ++ ": expected cache metadata rejects opposite layout")
        (rejects "cached datatype metadata mismatch"
          (Q.validateCached "ForgedFragment" [] [header] [] matching))
      check (label ++ ": pooled object rejects")
        (rejects "duplicate crate pooled datatype"
          (A.decodeObject (A.objectInterface artifact) (A.encodeObject artifact)))
      check (label ++ ": linker rejects exact header/payload mismatch")
        (rejects "inference fragment datatype context mismatch"
          (A.linkObjects [artifact] (A.crateId (A.objectInterface artifact))))
      check (label ++ ": source/lowered metadata mismatch rejects")
        (rejects "crate lowered datatype metadata mismatch"
          (A.validateLayouts [A.objectInterface (crate header payload [])]))

-- Fresh class ownership crosses the same real crate/metadata/cache boundaries
-- as fresh datatype ownership. Do not normalize these headers in the fixture:
-- The file plan must transform the original parsed source before computing
-- group keys, and the persisted open fragments must keep that exact layout.
freshSourceClassChecks check selected base builtinPath savedBuiltin = do
  let body = unlines
        ["import MLF.Primitive (Int)",
         "class SourceTag a where { leading :: forall dead. a -> Int; nested :: a -> (forall unused. Int) }",
         "instance SourceTag Int where { leading x = x; nested x = x }",
         "answer = leading (nested 42)"]
      ordinaryMethod = T.SArrow (T.STVar "a") (T.SCon "Int" [])
      rawClass = T.SClassDecl "SourceTag" [("a",T.Star)] []
        [("leading",T.SForall T.Flexible "dead" T.SBottom ordinaryMethod),
         ("nested",T.SArrow (T.STVar "a")
           (T.SForall T.Flexible "unused" T.SBottom (T.SCon "Int" [])))]
      builtinLayouts = A.crateLoweredData (A.objectInterface savedBuiltin)
  (spec,imports,sources,ownData,ownClasses,plan) <- prepare base "ClassProducer" "" body [builtinPath]
  rawSources <- C.loadSourcesInPackage (C.specIdentity spec) (C.specSources spec)
    >>= right "reload original fresh class source"
  check "fresh source class parser retains leading and nested dead method forall"
    (case concatMap Modules.sourceClasses rawSources of
      [actual] -> E.eqSClassDecl actual rawClass
      _ -> False)
  let className = symbol (C.specIdentity spec) "ClassProducer" "SourceTag" Modules.Class
      leadingName = symbol (C.specIdentity spec) "ClassProducer" "leading" (Modules.Method "SourceTag")
      nestedName = symbol (C.specIdentity spec) "ClassProducer" "nested" (Modules.Method "SourceTag")
      dictionaryName = B.v_concatString "Dict_" className
      dictionaryCtor = B.v_concatString "Make_" className
      canonicalClass = T.SClassDecl className [("a",T.Star)] []
        [(leadingName,ordinaryMethod),(nestedName,ordinaryMethod)]
      canonicalDictionary = T.DataDeclK dictionaryName [("a",T.Star)]
        [T.ConstructorDecl dictionaryCtor
          [T.Function (T.Parameter "a") intField,T.Function (T.Parameter "a") intField]]
      exactLayouts = builtinLayouts ++ [canonicalDictionary]
      canonicalHeader headers = case headers of
        [actual] -> E.eqSClassDecl actual canonicalClass
        _ -> False
  check "fresh source class own header is canonical before planning"
    (null ownData && canonicalHeader ownClasses)
  check "fresh source class plan dictionary is canonical before cache keys"
    (sameInventory (SI.planData plan) exactLayouts)
  (producer,coldProducer,producerBytes) <- compile base "ClassProducer" spec imports sources
  check "fresh source class open context retains the canonical dictionary"
    (all (containsLayout canonicalDictionary . Open.declarations . Open.context) (openFragments producer))
  when (maybe True (== "fresh source class producer cold/warm artifacts are byte-identical") selected) $ do
    (producerWarm,warmProducer,warmBytes) <- compile base "ClassProducer" spec imports sources
    check "fresh source class producer cold/warm artifacts are byte-identical"
      (cold producer coldProducer && warm producerWarm warmProducer && warmBytes == producerBytes)
  let iface = A.objectInterface producer
      a = T.XTyVar 0
      selectorType = T.XForall a T.XBot
        (T.XArrow (T.XCon dictionaryName [T.XVar a]) (T.XArrow (T.XVar a) int))
      selectorAgrees method = case lookup (B.v_concatString "select_" method) (A.crateBindings iface) of
        Just ty -> XT.alphaEq ty selectorType
        Nothing -> False
  when (maybe True (== "fresh source class emitted header dictionary and selector schemes agree") selected)
    (checkFragments "fresh source class producer fragments" producer)
  check "fresh source class emitted header dictionary and selector schemes agree"
    (canonicalHeader (A.crateClasses iface) &&
      sameData (A.crateLoweredData iface) [canonicalDictionary] &&
      selectorAgrees leadingName && selectorAgrees nestedName &&
      XT.alphaEq (valueScheme iface "ClassProducer" "answer") int)
  let producerPath = metadataPath base "ClassProducer"
  savedIface <- A.readInterface producerPath >>= right "reread saved class producer"
  check "fresh source class saved producer preserves canonical ABI"
    (canonicalHeader (A.crateClasses savedIface) &&
      sameData (A.crateLoweredData savedIface) [canonicalDictionary] &&
      A.semanticFingerprint savedIface == A.semanticFingerprint iface)
  removeFile (base ++ "/ClassProducer.emlf")
  (consumerSpec,consumerImports,consumerSources,consumerData,consumerClasses,consumerPlan) <-
    prepare base "ClassConsumer" "ClassConsumer"
      "import ClassProducer\nmain = leading (nested 42)\ncopied = answer\n" [producerPath]
  check "fresh source class metadata-only consumer retains canonical imported dictionary"
    (null consumerData && null consumerClasses && sameInventory (SI.planData consumerPlan) exactLayouts)
  (consumer,coldConsumer,consumerBytes) <- compile base "ClassConsumer" consumerSpec consumerImports consumerSources
  when (maybe True (== "fresh source class consumer cold/warm artifacts are byte-identical") selected) $ do
    (consumerWarm,warmConsumer,warmBytes) <- compile base "ClassConsumer" consumerSpec consumerImports consumerSources
    check "fresh source class consumer cold/warm artifacts are byte-identical"
      (cold consumer coldConsumer && warm consumerWarm warmConsumer && warmBytes == consumerBytes &&
        XT.alphaEq (valueScheme (A.objectInterface consumer) "ClassConsumer" "main") int &&
        XT.alphaEq (valueScheme (A.objectInterface consumer) "ClassConsumer" "copied") int)
  checkFragments "fresh source class consumer fragments" consumer
  linkedInt "fresh source class saved method applications" (metadataPath base "ClassConsumer")
  check "fresh source class saved method applications check and evaluate to 42" True

forgeryCase label =
  label == "checked-layout key retains dead quantifiers" ||
  any (`isPrefixOf` label)
    ["quantified header / canonical payload: ", "canonical header / quantified payload: "]

producerChecks check selected base builtinPath savedBuiltin = do
  let producerBody = unlines
        ["import MLF.Primitive (Int)",
         "data V = V (forall a. Int)",
         "made = V 42", "constructor = V",
         "extract v = case v of { V n -> n }",
         "extracted = extract made"]
  let builtinLayouts = A.crateLoweredData (A.objectInterface savedBuiltin)
  (producerSpec,producerImports,producerSources,producerData,_,plan) <-
    prepare base "Producer" "" producerBody [builtinPath]
  let canonical = one "producer layout" producerData
      expectedCanonical = T.DataDecl
        (symbol (C.specIdentity producerSpec) "Producer" "V" Modules.Datatype) []
        [T.ConstructorDecl
          (symbol (C.specIdentity producerSpec) "Producer" "V" (Modules.Constructor "V"))
          [intField]]
      vtype = T.XCon (D.datatypeName canonical) []
  require ("producer exact layout: expected " ++ B.unpack (D.prettyDeclaration expectedCanonical) ++
    "; actual " ++ B.unpack (D.prettyDeclaration canonical))
    (D.prettyDeclaration canonical == D.prettyDeclaration expectedCanonical)
  check "fresh producer ownData has exactly canonical Int field"
    (D.prettyDeclaration canonical == D.prettyDeclaration expectedCanonical)
  check "source plan uses identical canonical ownData"
    (sameInventory (SI.planData plan) (builtinLayouts ++ [canonical]))
  (producer,coldProducer,producerBytes) <- compile base "Producer" producerSpec producerImports producerSources
  check "open fragments use identical canonical ownData"
    (all (containsLayout canonical . Open.declarations . Open.context) (openFragments producer))
  check "producer source SCC cache is cold" (cold producer coldProducer)
  let producerIface = A.objectInterface producer
  check "producer public and lowered layouts agree exactly"
    (sameData (A.crateData producerIface) [canonical] &&
      sameData (A.crateLoweredData producerIface) [canonical])
  check "construction, constructor-as-value and extraction have canonical contracts"
    (XT.alphaEq (valueScheme producerIface "Producer" "made") vtype &&
      XT.alphaEq (valueScheme producerIface "Producer" "constructor") (T.XArrow int vtype) &&
      XT.alphaEq (valueScheme producerIface "Producer" "extract") (T.XArrow vtype int) &&
      XT.alphaEq (valueScheme producerIface "Producer" "extracted") int)
  when (maybe True (== "producer targets pass production/frozen/roundtrip/erasure") selected) (checkFragments "producer fragments" producer)
  check "producer targets pass production/frozen/roundtrip/erasure" True
  when (maybe True (`elem` ["producer warm source cache reuses every fragment", "producer cold/warm objects are byte-identical"]) selected) $ do
    (producerWarm,warmProducer,warmBytes) <- compile base "Producer" producerSpec producerImports producerSources
    check "producer warm source cache reuses every fragment" (warm producerWarm warmProducer)
    check "producer cold/warm objects are byte-identical" (warmBytes == producerBytes)
  let producerPath = metadataPath base "Producer"
  savedProducer <- A.readInterface producerPath >>= right "reread saved producer"
  check "saved producer preserves exact canonical layout"
    (sameData (A.crateData savedProducer) [canonical])
  when (maybe True producerReplayCase selected) $ do
    -- Repeat in a second empty cache with the same crate identity, instead
    -- of forcing a retired lowering route that current source cannot select.
    let withReplay spec = case spec of
          C.CrateSpec identity entry mode sources deps cache prelude ->
            C.CrateSpec identity entry mode sources deps (B.v_concatString cache "-replay") prelude
          C.AuthorizedBaseLibrary inner ->
            C.AuthorizedBaseLibrary (withReplay inner)
        replaySpec = withReplay producerSpec
    (replay,coldReplay,replayBytes) <- compile base "Producer-replay" replaySpec producerImports producerSources
    (replayWarm,warmReplay,replayWarmBytes) <- compile base "Producer-replay" replaySpec producerImports producerSources
    check "independent file-session replay is cold then warm"
      (cold replay coldReplay && warm replayWarm warmReplay)
    check "independent replay emits the same interface and object bytes" (replayBytes == producerBytes)
    check "independent replay warm bytes equal its own cold bytes" (replayBytes == replayWarmBytes)
    checkFragments "independent replay fragments" replay
    check "independent replay targets pass production/frozen/roundtrip/erasure" True
  removeFile (base ++ "/Producer.emlf")
  let consumerBody = "import Producer\nmain = extract (constructor 42)\ncopy = extracted\n"
  (consumerSpec,consumerImports,consumerSources,consumerData,_,consumerPlan) <-
    prepare base "Consumer" "Consumer" consumerBody [producerPath]
  check "metadata-only consumer uses unchanged imported layout"
    (null consumerData && containsLayout canonical (SI.planData consumerPlan))
  (consumer,coldConsumer,consumerBytes) <- compile base "Consumer" consumerSpec consumerImports consumerSources
  when (maybe True (`elem` ["consumer source SCC cache has cold/warm reuse",
                           "consumer cold/warm bytes and imported schemes remain exact"]) selected) $ do
    (consumerWarm,warmConsumer,warmBytes) <- compile base "Consumer" consumerSpec consumerImports consumerSources
    check "consumer source SCC cache has cold/warm reuse"
      (cold consumer coldConsumer && warm consumerWarm warmConsumer)
    check "consumer cold/warm bytes and imported schemes remain exact"
      (warmBytes == consumerBytes &&
        XT.alphaEq (valueScheme (A.objectInterface consumer) "Consumer" "main") int)
  when (maybe True (== "saved producer/consumer link, check, roundtrip and erase to 42") selected)
    (linkedInt "saved producer/consumer" (metadataPath base "Consumer"))
  check "saved producer/consumer link, check, roundtrip and erase to 42" True

legacyChecks check selected base builtinPath = do
  (legacy,legacyData,legacyDictionary,legacyClass) <- legacyCrate True
  (legacyPath,savedLegacy) <- saveReload base "Legacy" legacy
  let legacyIface = A.objectInterface savedLegacy
      legacyBytes = A.encodeInterface legacyIface
      legacyFingerprint = A.semanticFingerprint legacyIface
  check "manual legacy import retains quantified constructor contract"
    (XT.alphaEq (valueScheme legacyIface "Legacy" "legacyConstructor")
      (T.XArrow forallInt (T.XCon (D.datatypeName legacyData) [])) &&
      E.eqField (fieldOf (one "legacy public datatype" (A.crateData legacyIface))) vacantField)
  check "manual legacy class signature and dictionary preserve dead quantifier"
    (map U.prettyClass (A.crateClasses legacyIface) == [U.prettyClass legacyClass] &&
      containsLayout legacyDictionary (A.crateLoweredData legacyIface))
  let mixedBody = unlines
        ["import MLF.Primitive (Int)",
         "import Legacy", "data Local = Local (forall unused. Int)",
         "wrap = Local 42", "extractLocal v = case v of { Local n -> n }",
         "main = extractLocal wrap", "old = legacyValue"]
  (mixedSpec,mixedImports,mixedSources,mixedData,_,mixedPlan) <-
    prepare base "Mixed" "Mixed" mixedBody [legacyPath,builtinPath]
  let local = one "mixed local layout" mixedData
      expectedLocal = T.DataDecl
        (symbol (C.specIdentity mixedSpec) "Mixed" "Local" Modules.Datatype) []
        [T.ConstructorDecl
          (symbol (C.specIdentity mixedSpec) "Mixed" "Local" (Modules.Constructor "Local"))
          [intField]]
  check "mixed source boundary normalizes only its fresh local declaration"
    (D.prettyDeclaration local == D.prettyDeclaration expectedLocal &&
      containsLayout legacyData (SI.planData mixedPlan) &&
      containsLayout legacyDictionary (SI.planData mixedPlan))
  when (selected /= Nothing) (invalidContextCheck check local)
  (mixed,coldMixed,mixedBytes) <- compile base "Mixed" mixedSpec mixedImports mixedSources
  -- A persisted fragment transports only the layouts it actually retains.
  -- All present rows for these names must be exact; the unused dictionary
  -- also remains exact in the admitted dependency and final library closure.
  let actual = concatMap (Open.declarations . Open.context) (openFragments mixed)
      rowsMatch wanted = all (\d -> D.datatypeName d /= D.datatypeName wanted ||
        containsLayout wanted [d]) actual
  check "mixed open contexts retain exact imported dictionary and datatype"
    (all rowsMatch [legacyData,legacyDictionary,local] &&
      all (`containsLayout` actual) [legacyData,local] &&
      containsLayout legacyDictionary (A.crateLoweredData legacyIface))
  when (maybe True (== "mixed exact-context source cache has cold/warm reuse") selected) $ do
    (mixedWarm,warmMixed,warmBytes) <- compile base "Mixed" mixedSpec mixedImports mixedSources
    check "mixed exact-context source cache has cold/warm reuse"
      (cold mixed coldMixed && warm mixedWarm warmMixed && mixedBytes == warmBytes)
  check "mixed owned artifact does not re-export or rewrite imported layouts"
    (sameData (A.crateData (A.objectInterface mixed)) [local] &&
      sameData (A.crateLoweredData (A.objectInterface mixed)) [local])
  let legacyEntryReason = "entry parameter type mismatch: select_" ++
        B.unpack (symbol (A.crateId legacyIface) "Legacy" "legacyMethod" (Modules.Method "LegacyTag"))
  entryResult <- A.linkCheckedFile (metadataPath base "Mixed")
  check "legacy selector entry adaptation rejects instead of rewriting checked ABI"
    (rejects legacyEntryReason entryResult)
  let library = withoutEntry mixedSpec
  (lib,libCold,libBytes) <- compile base "MixedLibrary" library mixedImports mixedSources
  when (maybe True (== "legacy/local saved library links with both exact checked layouts") selected)
    (linkedLibrary "legacy/local saved library" (metadataPath base "MixedLibrary")
      [legacyData,legacyDictionary,local])
  check "legacy/local saved library links with both exact checked layouts" True
  (libWarm,libWarmReport,libWarmBytes) <- compile base "MixedLibrary" library mixedImports mixedSources
  check "mixed no-entry file-session has cold/warm reuse"
    (cold lib libCold && warm libWarm libWarmReport && libBytes == libWarmBytes)
  when (maybe True (== "mixed warm library preserves legacy ABI through checked linking") selected)
    (linkedLibrary "legacy/local warm library" (metadataPath base "MixedLibrary")
      [legacyData,legacyDictionary,local])
  check "mixed warm library preserves legacy ABI through checked linking" True
  reloadedLegacy <- A.readInterface legacyPath >>= right "reread unchanged legacy metadata"
  check "imported metadata, semantic fingerprint and class ABI remain byte-exact"
    (A.encodeInterface reloadedLegacy == legacyBytes &&
      A.semanticFingerprint reloadedLegacy == legacyFingerprint &&
      map U.prettyClass (A.crateClasses reloadedLegacy) == [U.prettyClass legacyClass])
  pure local

ordinaryChecks check base builtinPath = do
  -- A separate positive closure differs only in the imported method's dead
  -- quantifier. The original saved legacy metadata above is never rewritten.
  (ordinary,ordinaryData,ordinaryDictionary,ordinaryClass) <- legacyCrate False
  (ordinaryPath,savedOrdinary) <- saveReload base "OrdinaryLegacy" ordinary
  (ordinarySpec,ordinaryImports,ordinarySources,_,_,ordinaryPlan) <- prepare base "OrdinaryConsumer"
    "OrdinaryConsumer" "import Legacy\nmain = 42\nold = legacyValue\n" [ordinaryPath,builtinPath]
  (ordinaryConsumer,ordinaryCold,_) <- compile base "OrdinaryConsumer" ordinarySpec ordinaryImports ordinarySources
  linkedInt "ordinary imported-selector entry" (metadataPath base "OrdinaryConsumer")
  check "ordinary imported-selector entry adaptation succeeds with exact checked ABI"
    (cold ordinaryConsumer ordinaryCold && containsLayout ordinaryData (SI.planData ordinaryPlan) &&
      containsLayout ordinaryDictionary (SI.planData ordinaryPlan) &&
      map U.prettyClass (A.crateClasses (A.objectInterface savedOrdinary)) == [U.prettyClass ordinaryClass])

illKindedField = T.DataDecl "Invalid" [] [T.ConstructorDecl "Invalid"
  [T.Quantified "unused" T.Star (T.Applied "Int" [intField])]]

invalidFieldCheck check =
  check "fresh-source canonicalizer validates original ill-kinded fields"
    (case D.canonicalSourceDeclarations [] [illKindedField] of T.Left _ -> True; _ -> False)

invalidContextCheck check local =
  check "fresh-source canonicalizer validates original checked context"
    (case D.canonicalSourceDeclarations [illKindedField] [local] of T.Left _ -> True; _ -> False)

producerReplayCase label = "independent " `isPrefixOf` label

producerCase label = any (`isPrefixOf` label)
  [ "fresh producer ", "source plan ", "open fragments ", "producer "
  , "construction, ", "saved producer", "independent "
  , "metadata-only consumer ", "consumer ", "saved producer/consumer "
  ]

main = do
  hSetBuffering stdout LineBuffering
  args <- getArgs
  (base, selected) <- case args of
    [work] -> pure (work, Nothing)
    [work, "--exact", label] -> pure (work, Just label)
    _ -> fail "usage: source-field-layouts WORK [--exact LABEL]"
  createDirectoryIfMissing True base
  count <- newIORef (0 :: Int)
  let check label condition = when (maybe True (== label) selected) $ do
        require label condition
        modifyIORef' count (+1)
        putStrLn ("PASS " ++ label)
        when (selected /= Nothing) exitSuccess
  -- Forged source and payload fixtures have no dependency on checked crates.
  when (maybe False forgeryCase selected) (forgeryChecks base check selected >> fail "unknown forgery control")
  when (selected == Just "fresh-source canonicalizer validates original ill-kinded fields")
    (invalidFieldCheck check)
  builtin <- right "compile checked builtin dependency" A.builtinPrelude
  (builtinPath,savedBuiltin) <- saveReload base "Builtin" builtin
  when (maybe False ("fresh source class " `isPrefixOf`) selected)
    (freshSourceClassChecks check selected base builtinPath savedBuiltin >> fail "unknown source class control")
  case selected of
    Nothing -> do
      producerChecks check selected base builtinPath savedBuiltin
      local <- legacyChecks check selected base builtinPath
      ordinaryChecks check base builtinPath
      invalidFieldCheck check
      invalidContextCheck check local
      forgeryChecks base check selected
      freshSourceClassChecks check selected base builtinPath savedBuiltin
      total <- readIORef count
      require "source field-layout fixture check inventory changed" (total == 55)
      putStrLn "item4 source field layouts: passed (55 checks; current file session, saved imports, cold/warm, exact legacy ABI, bidirectional forgery rejection, fresh source classes)"
    Just label -> do
      if producerCase label then producerChecks check selected base builtinPath savedBuiltin
      else if label == "ordinary imported-selector entry adaptation succeeds with exact checked ABI"
      then ordinaryChecks check base builtinPath
      else do
        _ <- legacyChecks check selected base builtinPath
        pure ()
      fail ("unknown source-field-layouts case: " ++ label)
