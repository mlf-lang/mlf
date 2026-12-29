{-# LANGUAGE OverloadedStrings #-}
module SourceMetadataReview (runMetadataReview) where
import Prelude
import Data.List (isPrefixOf)
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.Classes as C
import qualified Bootstrap.Constraint as Constraint
import qualified Bootstrap.Crate as Crate
import qualified Bootstrap.CrateGraph as CG
import qualified Bootstrap.Data as D
import qualified Bootstrap.Evidence as Evidence
import qualified Bootstrap.X.Type as XT
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.Parsec as Parsec
import qualified Bootstrap.Parser as Parser
import qualified Bootstrap.Set as Set
import qualified Bootstrap.Surface as Surface
import qualified Bootstrap.CrateArtifact as A
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.SourceInference as SI
import qualified Bootstrap.Separate as U
import qualified Bootstrap.Types as T
import qualified Bootstrap.Map as M
import qualified Bootstrap.IntSet as I
import qualified MLF.Primitive as P
import qualified MLF.Host.Base as B

m = M.fromList P.compareString
int = T.XCon "Int" []
entity = Modules.Entity "ReviewA" "f" Modules.Value
name = A.definitionName "review-a" entity
private = A.definitionName "review-a" (Modules.Entity "ReviewA" "private" Modules.Value)
iface flag privateFlag = A.CrateInterface "review-a" [] ["ReviewA"] [("ReviewA",[entity])] [("ReviewA",[])] [] [] [] [] [(name,int),(private,int)] "" "body" [(name,flag),(private,privateFlag)] Modules.emptyFrontendMetadata
withProtection protection (A.CrateInterface a b c d e f g h i j k l _ n) = A.CrateInterface a b c d e f g h i j k l protection n
facade dep = A.CrateInterface "review-facade" [("review-a","/tmp/review-a.mlfci",A.semanticFingerprint dep)] ["ReviewFacade"] [("ReviewFacade",[entity])] [("ReviewFacade",["ReviewA"])] [] [] [] [] [] "" "facade-body" [] Modules.emptyFrontendMetadata
check label p = if p then putStrLn ("PASS METADATA REVIEW "++label) else error label
reject label x = check label (case x of T.Left _ -> True; T.Right _ -> False)
right label x = case x of T.Left e -> error(label++": "++B.unpack e); T.Right v -> v
replaceTag tag encoded = let fields=right "metadata fields" (U.unpack encoded); prefix=tag:tail(init fields) in U.pack (prefix++[U.fingerprint(U.pack prefix)])

-- Compile the compatibility surface under its pre-dependency call shapes.
legacyParser :: Parsec.Parser (T.SClassDecl, [T.FixityDecl], [(P.String, P.String, T.SExpr)])
legacyParser = Parser.classDeclaration

sameType :: a -> a -> ()
sameType _ _ = ()

legacyAPIs =
  [ sameType CG.startGroupWithRegistry (CG.startGroupWithRegistryWithDeps T.NoFunDeps),
    sameType CG.runCheckedGroupsWithFiles (CG.runCheckedGroupsWithFilesWithDeps T.NoFunDeps),
    sameType CG.runOneCheckedGroupWithFiles (CG.runOneCheckedGroupWithFilesWithDeps T.NoFunDeps),
    sameType CG.startDirectGroups (CG.startDirectGroupsWithDeps T.NoFunDeps),
    sameType CG.runDirectGroups (CG.runDirectGroupsWithDeps T.NoFunDeps),
    sameType CG.runOneCheckedGroupDirect (CG.runOneCheckedGroupDirectWithDeps T.NoFunDeps),
    sameType (SI.filePlanFromBodyWithNewtypes Set.empty) SI.filePlanFromBody,
    sameType C.canonicalSourceHeaders (C.canonicalSourceHeadersWithFunDeps M.empty),
    sameType
      (Modules.resolveModuleRowsWithFrontendDataWithReach Modules.emptyFrontendMetadata [] Modules.resolveOneWith Modules.fullResolutionWithFrontendWith)
      (Modules.resolvePlanWithKeyWithFrontendData Modules.emptyFrontendMetadata []),
    sameType
      (Modules.resolveModuleRowsWithFrontendData Modules.emptyFrontendMetadata [] Modules.resolveOneWith Modules.fullResolutionWithFrontend)
      (Modules.resolvePlanWithKeyWithFrontendData Modules.emptyFrontendMetadata [])
  ]

legacyFileResult :: T.Either P.String (Crate.CompilationModules, T.Set P.String, ())
legacyFileResult = Crate.resolveFileCrate (const ()) T.NoImplicitPrelude M.empty Modules.emptyFrontendMetadata [] (A.definitionName "legacy") []

legacyFileResultWith :: T.Either P.String (Crate.CompilationModules, T.Set P.String, ())
legacyFileResultWith = Crate.resolveFileCrateWith (const ()) False T.NoImplicitPrelude M.empty Modules.emptyFrontendMetadata [] (A.definitionName "legacy") []

leftWith label prefix result = case result of
  T.Left reason -> check (label ++ " (" ++ B.unpack reason ++ ")") (prefix `isPrefixOf` B.unpack reason)
  T.Right _ -> error (label ++ " unexpectedly succeeded")

renderControls cls good = do
  let limits = A.crateEnvelopeLimits
      limit = A.envelopeMaxRender limits
      metadata rows = Modules.FrontendMetadata [] [] [] [] [] [] rows
      test key scalars bytes = do
        let rows = [(key, deps) | (_, deps) <- good]
            meta = metadata rows
            task = A.envelopeFrontendMetadataTask meta
            bounds = right "measure" (Storage.v2Measure scalars bytes task)
            rendered = right "render" (Storage.v2Render bounds task)
            charge s b = A.envelopeChargeRender limits 2 bounds (A.EnvelopeRenderBudget 0 0 0 0 (limit - s) (limit - b))
            source = case iface False False of
              A.CrateInterface a b c d e f _ h i j k l m _ ->
                A.CrateInterface a b c d e f [cls key] h i j k l m meta
            (_, digest) = right "semantic" (A.envelopeSemanticFingerprint limits A.envelopeEmptyRenderBudget source)
        check
          "exact scalar and UTF-8 lengths"
          (Storage.renderBoundScalars bounds == scalars && Storage.renderBoundUtf8 bounds == bytes)
        check "ordinary and V2 frontend fingerprint" (A.envelopeDigest rendered == U.fingerprint (A.encodeFrontendMetadata meta))
        check "ordinary and V2 semantic fingerprint" (digest == A.semanticFingerprint source)
        leftWith "one scalar short" "v2 rendered scalar limit exceeded" (Storage.v2Measure (scalars - 1) bytes task)
        leftWith "one byte short" "v2 rendered UTF-8 limit exceeded" (Storage.v2Measure scalars (bytes - 1) task)
        check "cumulative exact" (case charge scalars bytes of T.Right _ -> True; _ -> False)
        leftWith "cumulative scalar first" "crate envelope metadata rendered scalar reservation" (charge (scalars - 1) (bytes - 1))
        leftWith "cumulative UTF8" "crate envelope metadata rendered UTF8 reservation" (charge scalars (bytes - 1))
  test "A" 64 64
  test "Aα" 65 66
  let sentinel = metadata [("A", [([], [error "premature index rendering"])])]
  leftWith
    "do not force the tail"
    "v2 rendered scalar limit exceeded"
    (Storage.v2Measure 12 12 (A.envelopeFrontendMetadataTask sentinel))

admissionControls = do
  let decl = T.SClassDecl "A" [("a", T.Star)] [] []
      withRows classes instances meta = case iface False False of
        A.CrateInterface a b c d e f _ _ i j k l m _ ->
          A.CrateInterface a b c d e f classes instances i j k l m meta
      emptyCase classes = do
        let source = withRows classes [] Modules.emptyFrontendMetadata
            verify entry result =
              if length classes == 2
                then leftWith entry "duplicate class declaration" result
                else check entry (case result of T.Right _ -> True; _ -> False)
        verify "empty metadata text" (A.decodeInterface (A.encodeInterface source))
        verify "empty metadata binary" (A.fromBinaryInterfaceFields (A.binaryInterfaceFields source))
        verify "empty metadata DC" (Modules.validateClassFunDeps classes [])
  mapM_ emptyCase [[], [decl], [decl, decl]]
  let classes = [T.SClassDecl "Convert" [("a", T.Star), ("b", T.Star)] [] [], decl]
      deps = [("Convert", [([0], [1])])]
      meta = Modules.FrontendMetadata [] [] [] [] [] [] deps
      bad expected inst = do
        let key = A.instanceName "review-a" "ReviewA" inst
            source = withRows classes [(key, inst)] meta
            admission = A.EnvelopeAdmission (A.EnvelopeCrateObject source []) A.envelopeEmptyDeclarationPool [] A.envelopeEmptyRenderBudget ""
            table = m [("review-a", A.EnvelopeLinkArtifact admission T.Nothing)]
            imports = m [(key, T.SCon "Int" [])]
        leftWith "checked layout" expected (A.validateLayouts [source])
        leftWith "envelope layout" expected (A.envelopeValidateLayouts table [source])
        leftWith
          "source import"
          expected
          ( C.lowerSeparateWithChecks
              (m deps)
              (C.SourceInstances [])
              Surface.lowerSurface
              M.empty
              imports
              [key]
              (T.SClassProgram [] classes [inst] (T.SConstructor "()"))
          )
  bad
    "functional dependency coverage condition fails"
    (T.SInstanceDecl [("b", T.Star)] [] "Convert" [T.SCon "Int" [], T.STVar "b"] [])
  bad
    "instance context has a variable absent from the head"
    (T.SInstanceDecl [("b", T.Star)] [T.SPredicate "A" [T.STVar "b"]] "Convert" [T.SCon "Int" [], T.SCon "Bool" []] [])

-- Initial solve has no equations. Only the dependency continuation can
-- discover the incompatible result, so both diagnostic modes are exercised.
continuationControls = do
  let node tag = T.Node tag (T.Just 0) T.Flexible
      graph =
        T.Graph
          ( IM.fromList
              [ (0, T.Node (T.GGen 1) T.Nothing T.Flexible),
                (1, node (T.GCon "Dict_C" [2, 3])),
                (2, node (T.GCon "Int" [])),
                (3, node (T.GCon "Int" []))
              ]
          )
          IM.empty
          4
      binding = T.DeclaredEvidenceBinding T.InstanceEvidence (T.XName 8 "witness") (T.XCon "Dict_C" [int, T.XCon "Bool" []])
      constraints = T.Constraints graph (T.Typed 0 (T.FEvidence [binding])) [] []
      deps = T.FunDepEnv (right "data" (D.validateDeclarations [])) (m [("Dict_C", [([0], [1])])]) []
      resolve pretty = Constraint.solveFileConstraintsWithDeps deps pretty Constraint.NoFlushCache constraints
  check
    "no conflict without dependencies"
    ( case Constraint.solveFileConstraintsWithDeps T.NoFunDeps False Constraint.NoFlushCache constraints of
        T.Right _ -> True
        _ -> False
    )
  leftWith "raw conflict" "type constructor mismatch: Con \"Int\" [] versus Con \"Bool\" []" (resolve False)
  leftWith "pretty conflict" "type constructor mismatch: Int versus Bool" (resolve True)

-- Force the first parameter after traversing a long, flat telescope.
-- The second determinant has an incompatible constructor, so no
-- improvement or subsequent XType substitution should be necessary.
telescopeControl = do
  let node tag = T.Node tag (T.Just 0) T.Flexible
      graph =
        T.Graph
          ( IM.fromList
              [ (0, T.Node (T.GGen 1) T.Nothing T.Flexible),
                (1, node (T.GCon "Dict_F" [2, 2, 3])),
                (2, node (T.GCon "Int" [])),
                (3, node (T.GCon "Bool" []))
              ]
          )
          IM.empty
          4
      variables = map T.XTyVar [2 .. 50000]
      scheme =
        foldr
          (\v -> T.XForall v T.XBot)
          (T.XCon "Dict_F" [T.XVar (T.XTyVar 1), T.XCon "Wide" (map T.XVar variables), T.XCon "Bool" []])
          (T.XTyVar 1 : variables)
      binding = T.DeclaredEvidenceBinding T.InstanceEvidence (T.XName 8 "witness") scheme
      constraints = T.Constraints graph (T.Typed 0 (T.FEvidence [binding])) [] []
      deps = T.FunDepEnv (right "data" (D.validateDeclarations [])) (m [("Dict_F", [([0, 1], [2])])]) []
  check
    "50000 flat quantifiers, incompatible second determinant"
    ( case Constraint.solveFileConstraintsWithDeps deps False Constraint.NoFlushCache constraints of
        T.Right _ -> True
        T.Left e -> error (B.unpack e)
    )

evidenceControls = do
  let unary n = T.DataDecl n ["a"] [T.ConstructorDecl n []]
      ds =
        right
          "evidence types"
          ( D.validateDeclarations
              (T.DataDecl "Pair" ["a", "b"] [T.ConstructorDecl "Pair" []] : map unary ["DS", "DC", "DD", "Box"])
          )
      big = iterate (\t -> T.XCon "Pair" [t, t]) int !! 12
      dc t = T.XCon "DC" [t]
      super t = T.XCon "DS" [t]
      box t = T.XCon "Box" [t]
      a = T.XTyVar 1
      b = T.XTyVar 2
      given = T.XName 1 "given"
      selector input = (T.SuperclassEvidence, T.XName 2 "selector", T.XForall a T.XBot (T.XArrow (super input) (dc (T.XVar a))))
      fallback =
        ( T.InstanceEvidence,
          T.XName 3 "fallback",
          T.XForall a T.XBot (T.XForall b T.XBot (dc (T.XCon "Pair" [T.XVar a, T.XVar b])))
        )
      project t pat =
        Evidence.resolveDictionaryDetailed
          ds
          M.empty
          [(T.GivenEvidence, given, super t), selector pat, fallback]
          (dc big)
  check
    "8192 + 8192 superclass projection wins over instance"
    ( case project big (T.XVar a) of
        T.Right (T.XApp (T.XTypeApp (T.XVarTerm (T.XName 2 _)) _) (T.XVarTerm (T.XName 1 _))) -> True
        T.Left e -> error (B.unpack (Evidence.evidenceFailureMessage e))
        _ -> False
    )
  check
    "8193 in selector cannot fall back to instance"
    ( case project (box big) (box (T.XVar a)) of
        T.Left (Evidence.InvalidEvidence _) -> True
        _ -> False
    )
  let growing =
        ( T.SuperclassEvidence,
          T.XName 6 "growing",
          T.XForall a T.XBot (T.XArrow (super (T.XVar a)) (dc (T.XCon "Pair" [T.XVar a, T.XVar a])))
        )
  check
    "oversized substituted superclass cannot fall back to instance"
    ( case Evidence.resolveDictionaryDetailed
        ds
        M.empty
        [(T.GivenEvidence, given, super big), growing, fallback]
        (dc big) of
        T.Left (Evidence.InvalidEvidence _) -> True
        _ -> False
    )
  let direct = (T.GivenEvidence, T.XName 7 "direct", dc int)
      seed = (T.GivenEvidence, given, super big)
      first = selector (T.XVar a)
      resolve rows = Evidence.resolveDictionaryDetailed ds M.empty rows
      selectedDirect result = case result of
        T.Right (T.XVarTerm (T.XName 7 _)) -> True
        _ -> False
      selectedFirst result = case result of
        T.Right (T.XApp (T.XTypeApp (T.XVarTerm (T.XName 2 _)) _) (T.XVarTerm (T.XName 1 _))) -> True
        _ -> False
      invalid result = case result of
        T.Left (Evidence.InvalidEvidence _) -> True
        _ -> False
  check "direct given precedes growing selector" (selectedDirect (resolve [seed, direct, growing] (dc int)))
  check "first projection precedes growing selector" (selectedFirst (resolve [seed, first, growing, fallback] (dc big)))
  check "growing selector fails without fallback" (invalid (resolve [seed, growing] (dc big)))
  check "growing selector fails before later match" (invalid (resolve [seed, growing, first, fallback] (dc big)))
  let rows = [seed, first]
      legacy = Evidence.closeGiven ds M.empty rows [] (Evidence.givenSeeds rows)
      (_, key, scheme) = first
      projected = Evidence.projectGiven ds M.empty (T.XVarTerm given) (super big) Set.empty (key, scheme)
  check "legacy closure feeds searchDetailed" (selectedFirst (Evidence.searchDetailed ds M.empty rows legacy [] (dc big)))
  check "legacy seen without selectors" (null (Evidence.closeGivenWith ds M.empty [] [super big] (Evidence.givenSeeds rows)))
  check "legacy duplicate seeds without selectors" (length (Evidence.closeGiven ds M.empty [seed, seed] [] (Evidence.givenSeeds [seed, seed])) == 1)
  check "legacy projectGiven returns Maybe" (case projected of T.Just (_, ty, _) -> XT.alphaEq ty (dc big); _ -> False)
  -- Taking the next seed or the first projection must not force a
  -- polymorphic selector whose argument would traverse the whole chain.
  let link i = (T.XTyVar i, T.XVar (T.XTyVar (i - 1)))
      deepGamma = M.fromList XT.compareTyVar ((T.XTyVar 0, T.XBot) : map link [1 .. 32768])
      deep = super (T.XVar (T.XTyVar 32768))
      root = (T.XVarTerm given, deep, Set.empty)
      later = (T.XVarTerm (T.XName 21 "later"), dc int, Set.empty)
      early = (T.XName 22 "early", T.XArrow deep (T.XCon "DD" [int]))
      second selectors inputs =
        snd (Evidence.closeGivenWith ds deepGamma selectors [] inputs !! 1)
  check "legacy second seed before deep selector" (XT.alphaEq (second [(key, scheme)] [root, later]) (dc int))
  check "legacy first projection before deep selector" (XT.alphaEq (second [early, (key, scheme)] [root]) (T.XCon "DD" [int]))
  -- A second seed's projection wins over a grandchild of the first.
  let dd t = T.XCon "DD" [t]
      other = (T.GivenEvidence, T.XName 8 "other", dd int)
      short = (T.SuperclassEvidence, T.XName 9 "short", T.XArrow (dd int) (dc big))
      middle = (T.SuperclassEvidence, T.XName 10 "middle", T.XArrow (super int) (super big))
      finish = (T.SuperclassEvidence, T.XName 11 "finish", T.XArrow (super big) (dc big))
  check
    "FIFO sibling before grandchild"
    ( case resolve [(T.GivenEvidence, given, super int), other, middle, short, finish] (dc big) of
        T.Right (T.XApp (T.XVarTerm (T.XName 9 _)) (T.XVarTerm (T.XName 8 _))) -> True
        _ -> False
    )
  let variables = [100 .. 4195]
      gamma = M.fromList XT.compareTyVar [(T.XTyVar i, T.XBot) | i <- variables]
      wide = [(T.GivenEvidence, T.XName i "wide", super (T.XVar (T.XTyVar i))) | i <- variables]
  check
    "4096 DS variables bypass closure"
    (selectedDirect (Evidence.resolveDictionaryDetailed ds gamma (direct : first : wide) (dc int)))
  -- Each branch records a distinct path. Level 12 alone has 4096 rows.
  let level i = B.literal ("S" ++ show (i :: P.Int))
      branch i j ty =
        ( T.SuperclassEvidence,
          T.XName (100 + 2 * i + j) "branch",
          T.XForall a T.XBot (T.XArrow (T.XCon (level i) [T.XVar a]) (T.XCon (level (i + 1)) [ty]))
        )
      fork i = [branch i 0 (box (T.XVar a)), branch i 1 (T.XCon "Pair" [int, T.XVar a])]
      tree = (T.GivenEvidence, given, T.XCon (level 0) [int]) : concatMap fork [0 .. 12]
      treeDs =
        right "tree types"
          (D.validateDeclarations
            (T.DataDecl "Pair" ["a", "b"] [T.ConstructorDecl "Pair" []] : map unary ("DC" : "Box" : map level [0 .. 13])))
      treeGoal cs = Evidence.resolveDictionaryDetailed treeDs M.empty cs (dc int)
  check "13 levels 26 selectors bypass closure" (selectedDirect (treeGoal (direct : tree)))
  check "visited scans exhaust work before fallback" (invalid (treeGoal ((T.InstanceEvidence, T.XName 12 "bottom", dc int) : tree)))
  let good = (T.InstanceEvidence, T.XName 4 "good", dc int)
      cases = [(T.InstanceEvidence, T.XName 5 "other", T.XCon n [box big]) | n <- ["DD", "DC"]]
      choose (label, gamma, rows) = do
        let selected result = case result of
              T.Right (T.XVarTerm (T.XName 4 _)) -> True
              T.Left e -> error (label ++ B.unpack (Evidence.evidenceFailureMessage e))
              _ -> False
            goal = dc int
        check
          ("irrelevant 8193 " ++ label)
          ( all
              selected
              [ Evidence.resolveDictionaryDetailed ds gamma rows goal,
                Evidence.indexedResolver ds gamma rows goal,
                Evidence.scopedResolver ds rows gamma [] goal,
                Evidence.scopedResolver ds [] gamma rows goal
              ]
          )
  let irrelevant = (T.GivenEvidence, given, dd (box big))
      wins rows = case resolve rows (dc int) of
        T.Right (T.XVarTerm (T.XName 4 _)) -> True
        _ -> False
  check "8193 given without selector" (wins [irrelevant, good])
  check "8193 given with unrelated selector" (wins [irrelevant, first, good])
  -- These two views agree under alphaEq. Only the compact one's
  -- growing projection fits, so the second seed must be deduplicated.
  let t10 = iterate (\t -> T.XCon "Pair" [t, t]) int !! 10
      pair t = T.XCon "Pair" [t, t]
      applied t = T.XApply (T.XCon "Pair" [t]) t
      compact = (T.GivenEvidence, given, super (pair t10))
      expanded = (T.GivenEvidence, T.XName 23 "expanded", super (applied t10))
  check "equal DS seeds at 4096 and 4097" (wins [compact, expanded, growing, good])
  -- An unprovable premise would produce a different NoEntailment
  -- message if the explicit history failed to detect this very edge.
  let edge = (T.InstanceEvidence, T.XName 24 "edge", T.XArrow (dd int) (dc (pair int)))
  check
    "mixed application cycle before premise"
    ( case Evidence.searchDetailed ds M.empty [edge] [] [dc (applied int)] (dc (pair int)) of
        T.Left (Evidence.NoEntailment message) -> "cyclic dictionary resolution:" `isPrefixOf` B.unpack message
        _ -> False
    )
  -- Test the proposal merge directly, before any declaration-level FD
  -- consistency check could hide a first-row or last-row choice.
  let pairOf x y = T.XCon "Pair" [x, y]
      goal = pairOf (T.XVar a) (T.XVar b)
      inst i t = (T.XName i "choice", pairOf int (T.XCon t []))
      choices = [inst 25 "Bool", inst 26 "Char"]
      params = M.fromList XT.compareTyVar [(a, T.Star), (b, T.Star)]
      witness = (T.InstanceEvidence, T.XName 27 "context", T.XForall a T.XBot (T.XForall b T.XBot (T.XArrow goal (dc int))))
      rejects options =
        case Evidence.contextArguments ds M.empty (const options) [] Evidence.evidenceFuel 0 2 params [goal] M.empty of
          T.Right (_, found) ->
            case (M.lookup XT.compareTyVar a found, M.lookup XT.compareTyVar b found) of
              (T.Just ty, T.Nothing) -> XT.alphaEq ty int &&
                case resolve (witness : [(T.InstanceEvidence, n, t) | (n, t) <- options]) (dc int) of
                  T.Left (Evidence.NoEntailment message) -> "no instance or given constraint" `isPrefixOf` B.unpack message
                  _ -> False
              _ -> False
          _ -> False
  check "common Int and conflicting Bool Char reject both orders" (all rejects [choices, reverse choices])
  mapM_
    choose
    [ (show (i, j, k), gamma, rows)
    | (i, bad) <- zip [1, 2 :: Int] cases,
      (j, gamma) <- zip [1, 2 :: Int] [M.empty, M.singleton (T.XTyVar 9) T.XBot],
      (k, rows) <- zip [1, 2 :: Int] [[good, bad], [bad, good]]
    ]

dependencyControls = do
  let cls n = T.SClassDecl n [(B.literal ("a" ++ show i), T.Star) | i <- [0 .. 10 :: Int]] [] []
      classes = [cls "A", cls "B"]
      good = [("A", [([], [1]), ([2], [1, 10]), ([10], [1])])]
      checkRows = Modules.validateClassFunDeps classes
      bad label rows = reject label (checkRows rows)
      row x = [("A", x)]
      decimal x = U.pack [U.pack ["A", U.pack [U.pack ["", U.pack [x]]]]]
  renderControls cls good
  admissionControls
  continuationControls
  telescopeControl
  evidenceControls
  check "numeric ordering including 2 before 10" (case checkRows good of T.Right () -> True; _ -> False)
  check "decimal dependency round trip" (right "table" (A.decodeClassFunDeps (A.encodeClassFunDeps good)) == good)
  mapM_
    (\x -> reject ("invalid decimal " ++ B.unpack x) (A.decodeClassFunDeps (decimal x)))
    ["", "00", "01", "-1", "+1", "1 ", "x", "１", "9223372036854775808", "18446744073709551616"]
  bad "negative VInt" (row [([-1], [1])])
  bad "empty dependency row" (row [])
  bad "empty RHS" (row [([0], [])])
  bad "index outside arity" (row [([], [11])])
  bad "descending left" (row [([10, 2], [1])])
  bad "descending right" (row [([], [10, 2])])
  bad "duplicate index" (row [([2, 2], [1])])
  bad "duplicate dependency" (row [([], [1]), ([], [1])])
  bad "descending dependency" (row [([10], [1]), ([2], [1])])
  bad "duplicate table key" (good ++ good)
  bad "descending table" ([("B", [([], [2])])] ++ good)
  bad "reexport without declaration" [("C", [([], [1])])]
  reject "class duplicated in one block" (Modules.validateClassFunDeps [cls "A", cls "A"] good)
  let meta = Modules.FrontendMetadata [] [] [] [] [] [] good
      withMeta (A.CrateInterface a b c d e f _ h i j k l m _) =
        A.CrateInterface a b c d e f classes h i j k l m meta
      original = iface False False
      updated = withMeta original
  check
    "dependency table changes semantic ABI"
    ( A.semanticFingerprint updated
        /= A.semanticFingerprint
          ( case updated of
              A.CrateInterface a b c d e f g h i j k l m _ ->
                A.CrateInterface a b c d e f g h i j k l m Modules.emptyFrontendMetadata
          )
    )

runMetadataReview = do
 dependencyControls
 let plain=iface False False; guarded=iface True False
 check "MLFCI7 roundtrip retains complete protection" (case A.decodeInterface(A.encodeInterface guarded) of T.Right decoded -> A.crateProtection decoded == A.crateProtection guarded; _ -> False)
 reject "missing binding protection rejects" (A.decodeInterface(A.encodeInterface(withProtection [(name,True)] guarded)))
 reject "duplicate binding protection rejects" (A.decodeInterface(A.encodeInterface(withProtection [(name,True),(private,False),(name,True)] guarded)))
 reject "foreign protection identity rejects" (A.decodeInterface(A.encodeInterface(withProtection [(name,True),("foreign",False)] guarded)))
 reject "stale MLFCI4 epoch rejects despite valid checksum" (A.decodeInterface(replaceTag "MLFCI-4" (A.encodeInterface guarded)))
 reject "stale MLFCI5 epoch rejects despite valid checksum" (A.decodeInterface(replaceTag "MLFCI-5" (A.encodeInterface guarded)))
 reject "stale MLFCI6 epoch rejects despite valid checksum" (A.decodeInterface(replaceTag "MLFCI-6" (A.encodeInterface guarded)))
 let fields = right "current metadata fields" (U.unpack (A.encodeInterface guarded))
     old = take 13 fields ++ [U.pack (replicate 6 "")]
 reject "six metadata sections under current header" (A.decodeInterface (U.pack (old ++ [U.fingerprint (U.pack old)])))
 check "public plain-Int protection changes semantic ABI" (A.semanticFingerprint plain /= A.semanticFingerprint guarded)
 check "unexported protection does not pollute public ABI" (A.semanticFingerprint plain == A.semanticFingerprint(iface False True))
 let oldFacade=facade plain; newFacade=facade guarded
 check "plain-type reexport semantic tracks upstream protection" (A.semanticFingerprint oldFacade /= A.semanticFingerprint newFacade)
 reject "old facade rejects changed upstream protection" (A.validateDependencies (m[("review-a",guarded)]) oldFacade)
 let external=m[(name,T.SCon "Int" [])]
     scopes=m[("localWrapper",I.empty)]
     prepared=right "source plan" (SI.prepareSourcePlan external [] [] [] scopes [] [("localWrapper",T.Nothing,T.SVar name)])
     plan=case prepared of T.Just p -> p; _ -> error "unexpected source-plan fallback"
     -- Simulate metadata-only load through a facade: the original owner supplies
     -- the typed binding/protection; the facade supplies no implementation body.
     contracts=right "import contracts" (SI.initialContracts plan (m[(name,int)]) (m(A.crateProtection guarded)))
     group=right "prepared wrapper" (SI.prepareGroup plan contracts ["localWrapper"])
 check "plain Int imported through facade protects local wrapper" (SI.groupContracts group == [("localWrapper",[],True)])
