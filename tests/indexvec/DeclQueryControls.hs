{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.ByteString as Bytes
import Data.List (nub, sort)
import qualified Package.Json as Json
import Control.Exception (ErrorCall (..), evaluate, try)
import Control.Monad (foldM, forM_, unless)
import System.Environment (getArgs)
import System.Directory (createDirectoryIfMissing, listDirectory, makeAbsolute)
import Data.List (isInfixOf)
import Data.String (fromString)
import qualified MLF.Host.Base as HostText
import qualified MLF.Host.IO as Host
import qualified MLF.Primitive as P
import qualified Bootstrap.ArtifactStructure as Structure
import qualified Bootstrap.Bitstream as Wire
import qualified Bootstrap.BuiltinPreludeLiteral as PreludeLiteral
import qualified Bootstrap.SourceEquality as Equality
import qualified Bootstrap.ClassDemand as Demand
import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.Fresh as Fresh
import qualified Bootstrap.Constraint as Constraint
import qualified Bootstrap.Compiler as Compiler
import qualified Bootstrap.CompilerCore as CompilerCore
import qualified Bootstrap.Crate as Crate
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateSession as Session
import qualified Bootstrap.BuiltinPreludeContext as Builtin
import qualified MLF.BuiltinPreludeData as Literal
import qualified Bootstrap.Parser as Parser
import qualified Bootstrap.CrateQuery as Q
import qualified Bootstrap.QueryGraph as G
import qualified Bootstrap.Resolved as R
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as XT
import qualified Bootstrap.Runtime as Runtime
import qualified Bootstrap.Desugar as Desugar
import qualified Bootstrap.EvidenceBoundary as Boundary
import qualified Bootstrap.Data as Datatypes
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.Set as Set
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.CrateGraph as CG
import qualified Bootstrap.Dependency as D
import qualified Bootstrap.InferenceUnit as Inference
import qualified Bootstrap.Surface as Surface
import qualified Bootstrap.Standalone as Standalone
import qualified Bootstrap.Prelude as PreludeMod
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.Map as M
import qualified Bootstrap.SourceInference as Source
import qualified Bootstrap.Std as Std
import qualified Bootstrap.Types as T

fixtureBinder slot = T.Binder (V.fromInt slot)

expect (T.Right x) = pure x
expect (T.Left message) = Host.v_putErr message >> fail "unexpected declaration error"
check message result = unless result (fail message)

makeSharedSpecCompiler sharedDir = do
  root <- makeAbsolute sharedDir
  createDirectoryIfMissing True root
  builtinMeta <- Crate.ensureBuiltin (fromString (root ++ "/builtin")) >>= expect
  builtinCanon <- P.canonicalPath builtinMeta
  builtinIface <- Artifact.readInterface builtinCanon >>= expect
  builtinObj <- Artifact.readObject (fromString (root ++ "/builtin.mlfco")) builtinIface >>= expect
  compiler <- Session.compilerImageDigest
  prelude <- Artifact.newPlanPrelude
  let inputs = Session.PlanInputs compiler M.empty prelude
      retained = M.singleton builtinCanon builtinObj
      install _ = pure (T.Right builtinMeta)
      compileSpec spec output = fmap (Std.mapEither (\_ -> ()))
        (Session.compileSpecFileRetainedInPlan inputs True install spec output)
      linkFile path = do
        loaded <- Artifact.loadGraphWithPrelude (T.Just prelude) M.empty [] [] [path]
        case loaded of
          T.Left err -> pure (T.Left err)
          T.Right ifaces -> do
            linked <- Artifact.linkCheckedClosure T.Nothing (\_ _ -> pure T.Nothing) retained ifaces T.Nothing
            pure (Std.mapEither Checked.term linked)
  pure (compileSpec, linkFile)

main = do
  let base = D.symbolsWithKeys [("inactive","I/inactive",False), ("x","Local/x",False),
                                ("y","y",False), ("x","Import/x",False)]
      scope = Source.declarationScope base [V.fromInt 1, V.fromInt 2] [] ["external"]
      contract = Source.SourceContract (T.XCon "Int" []) ["C"] True
      external = M.fromDistinctAscList [("external",contract)]
      members body = [("y", T.Nothing, body)]
      prepare body = Source.PreparedGroup (members body) (members body) [] M.empty [] T.Nothing []
      lookupId name = expect (Source.requireDecl scope name)
  x <- lookupId "x"
  y <- lookupId "y"
  ext <- lookupId "external"
  check "active declaration must shadow the inactive imported spelling" (V.toInt x == 1)
  checked <- expect (Source.installContracts scope external)
  case Source.slotPrepared checked [y] (prepare (T.SVar "x")) of
    T.Left _ -> pure ()
    _ -> fail "read of unfinished predecessor was admitted"
  case Source.slotPrepared checked [y] (prepare (T.SLam "x" T.Nothing (T.SVar "x"))) of
    T.Right (slots,_) -> check "local x has no predecessor" (null (Source.parameterIds slots))
    _ -> fail "local binder incorrectly read x"
  let next = Source.publishContracts checked [(x,contract)]
      body = T.SApp (T.SVar "Local/x") (T.SVar "external")
  (slots, prepared) <- expect (Source.slotPrepared next [y] (prepare body))
  check "name-sorted ABI order with ID-selected contracts" (map V.toInt (Source.parameterIds slots) == map V.toInt [x,ext])
  check "protection follows checked slot" (all snd (Source.groupParameterProtection prepared))
  xc <- expect (Source.checkedBinding next x)
  check "the slot retains predicate and protection" (Source.contractClasses xc == ["C"] && Source.contractProtected xc)
  let pair = Source.GroupSlots scope [x,y] [] []
      reversePair = Source.GroupSlots scope [y,x] [] []
      singleton = Source.GroupSlots scope [x] [] []
      keys = [CG.groupKey CG.PreparedQuery pair, CG.groupKey CG.ScopeInventoryQuery pair,
              CG.groupKey CG.ScopeQuery pair, CG.groupKey CG.InferQuery pair, CG.groupKey CG.FinishQuery pair,
              CG.groupKey CG.FinishQuery reversePair, CG.groupKey CG.FinishQuery singleton]
  check "distinct query kinds, membership and order" (and [k /= j | (i,k) <- zip [0..] keys, j <- drop (i+1) keys])
  let goal = T.XCon "C" [T.XCon "Int" []]
      evidence group site ty = CG.evidenceKey (CG.EvidenceQuery group site ty)
      e = evidence pair 0 goal
  check "evidence keys include kind, membership, site and normalized goal"
    (all (/= e) [CG.groupKey CG.InferQuery pair, evidence singleton 0 goal,
                 evidence pair 1 goal, evidence pair 0 (T.XCon "C" [T.XCon "Bool" []])])
  putStrLn "PASS evidence request group, site and goal identities"
  putStrLn "PASS typed SCC query kinds, ordered members and split identities"
  args <- getArgs
  case args of
    ["--equation-fields"] -> equationFieldSlots
    ["--recursive-members"] -> recursiveMemberSlots
    ["--shared-bind"] -> sharedBindSlots
    ["--pattern-fields"] -> patternFieldSlots
    ["--qualified-support",directory] -> qualifiedSupport directory
    ["--copied-owner",directory] -> copiedRoute directory
    ["--lexical-query",directory] -> lexicalQuery directory
    ["--file-plan",directory] -> parsedInstanceCycle directory
    ["--string-patterns",directory] -> parsedStringPatternSlots directory
    ["--file-query-reuse",directory] -> do
      shared <- makeSharedSpecCompiler (directory ++ "/shared-builtin")
      fileQueryReuse shared directory
    ["--declaration-fresh",directory] -> declarationFreshOrder directory
    ["--p0-audit",directory] -> p0AuditRegressions directory
    [directory] -> do
      shared <- makeSharedSpecCompiler (directory ++ "/shared-builtin")
      qualifiedSupport (directory ++ "/qualified-support")
      resolvedLexicalIdentities
      patternFieldSlots
      equationFieldSlots
      sharedBindSlots
      recursiveMemberSlots
      lexicalQueryWith shared (directory ++ "/lexical-query")
      packedLexicalKeys
      parsedLexicalKeysWith shared (directory ++ "/parsed-lexical")
      parsedStringPatternSlots (directory ++ "/string-patterns")
      queryDefinitions directory
      generatedEdges
      inventoryContinuation
      namedMixedRequests
      mixedInference (directory ++ "/mixed")
      parsedInstanceCycleWith shared (directory ++ "/parsed-instance-cycle")
      declarationFreshOrder (directory ++ "/declaration-fresh")
      copiedRoute (directory ++ "/top-copy")
      fileQueryReuse shared (directory ++ "/crate")
      mutualOrder (directory ++ "/mutual")
      typedInputs
      scopeMemo
      scopeTransitions (directory ++ "/scope")
      expectedReads
      directFinishReads
      inferredDictionaryPrefixWith shared (directory ++ "/dictionary-prefix")
      indexedEvidenceChecks (directory ++ "/indexed-evidence")
      indexedTemplateChecks
      mapM_ indexedDepthChecks [35000, 105000]
      recursiveScopeApiCheck
      projectionChecks
      canonicalBindingChecks
      packedDepthChecks
      groundRecursiveScopeWith shared (directory ++ "/ground-scc")
      recursiveStringArmsWith shared (directory ++ "/string-arms")
      p0AuditRegressions (directory ++ "/p0-audit")
    _ -> fail "expected a fresh cache directory"
  putStrLn "PASS declaration readers, sparse publication, local shadowing, ABI order and contract fields"

-- The same lowered binder is observable through both the raw query graph
-- and the older file cache. Each identity application adds three nodes.
indexedEvidenceChecks directory = do
  let owner = V.fromInt 0
      symbols = D.symbols [("f", False)]
      generation = D.generatedTable symbols [owner] [] [] M.empty
      indexed = Source.loweredScope generation [owner]
      named = Source.declarationScope symbols [owner] [] []
      box = T.DataDecl "Box" [] [T.ConstructorDecl "Box" [T.Applied "Int" []]]
      member body = ("f", T.Nothing, body)
      lowered body = Inference.IndexedDeclarations [box] generation [(owner, member body)] M.empty
      old = "wantedDictionary7"
      new = "wantedDictionary8"
      pad count body = foldr (\i e -> let b = fixtureBinder i "x" in T.SApp (T.SLocalLambda b T.Nothing (T.SLocalUse b)) e) body [1 .. count]
      large count d = T.SLam d T.Nothing (T.SApp (T.SConstructor "Box") (pad count (T.SVar d)))
      graph path body = do
        state <- CG.compileLoweredIn (lowered body) False "box" "compiler" (fromString path) [] >>= expect
        let (_, report, _, session) = CG.checkedResult state
        _ <- G.publish session >>= expect
        pure report
      file path body = snd <$> (Q.compileLoweredFileGroups "box" (fromString path) [] (lowered body) >>= expect)
      edit path run body = do
        before <- run path (body old)
        after <- run path (body new)
        clean <- run (path ++ "-clean") (body new)
        repeated <- run path (body new)
        check
          ("indexed lexical edit must miss once and reproduce the clean result " ++ path)
          ( map Q.reusedCount [before, after, clean, repeated] == [0, 0, 0, 1]
              && Q.queryKeys before /= Q.queryKeys after
              && Q.queryKeys after == Q.queryKeys clean
              && Q.queryKeys repeated == Q.queryKeys clean
          )
      keys scope body = do
        checked <- expect (Source.installContracts scope M.empty)
        let members = [member body]
        (slots, group) <- expect (Source.slotPrepared checked [owner] (Source.PreparedGroup members members [] M.empty [] T.Nothing []))
        let prepared owned = fst (CG.preparedReading owned Q.referenceTableUsing (\_ a b _ -> (a, b)) T.Nothing slots group)
        pure (prepared False, prepared True, Q.sourceQueryKey "box" "compiler" group M.empty [])
      identity d = T.SLam d T.Nothing (T.SVar d)
  forM_ [84, 85] $ \n -> do
    let nodes = 4 + 3 * n
    check "indexed relative key threshold" (CG.templateNodesLeft (nodes + 1) (large n old) == 1)
    edit (directory ++ "/graph-" ++ show nodes) graph (large n)
  edit (directory ++ "/file") file (large 0)
  let local = fixtureBinder 100 "inner"
      wrapped e = T.SApp (T.SConstructor "Box") (pad 85 e)
  forM_
    [ large 85,
      \d -> T.SBindDictionaries ["outer"] (large 85 d),
      \d -> wrapped (T.SLocalLet local (identity d) (T.SLocalUse local))
    ]
    $ \body -> do
      (a, b, _) <- keys indexed (body old)
      (x, y, _) <- keys indexed (body new)
      check "relative source and owned encoders preserve lexical lambdas" (a /= x && b /= y)
  let slot d = let b = fixtureBinder 99 d in T.SLocalLambda b T.Nothing (wrapped (T.SLocalUse b))
  (firstSlot, firstFile, firstKey) <- keys indexed (slot "a")
  (nextSlot, nextFile, nextKey) <- keys indexed (slot "b")
  check
    "an indexed slot rename keeps the compact file spelling and all three keys"
    (take 2 (HostText.unpack (fst firstFile)) == "P6" && (firstSlot, firstFile, firstKey) == (nextSlot, nextFile, nextKey))
  forM_ [(indexed, True), (named, False)] $ \(scope, changes) -> do
    (_, _, first) <- keys scope (identity old)
    (_, _, second) <- keys scope (identity new)
    check "legacy source key follows the slot origin" ((first /= second) == changes)

indexedTemplateChecks = do
  let int = T.SCon "Int" []
      signature = T.Just (T.SAnnotation [] (T.SArrow int int))
      xt = T.XCon "Int" []
      h = V.fromInt 0
      params = [(h, "h", T.XArrow xt xt)]
      apply = T.SApp (T.SGlobal h "h")
      lexical _ d = T.SLam d T.Nothing (apply (T.SVar d))
      local i d = let b = fixtureBinder i d in T.SLocalLambda b T.Nothing (apply (T.SLocalUse b))
      rows make i n d = [(V.fromInt i, (n, signature, make i d))]
  forM_ [(lexical, False), (local, True)] $ \(make, eligible) -> do
    let first = rows make 1 "f" "wantedDictionary7"
        second = rows make 2 "g" "wantedDictionary8"
        memo = CG.compileIndexedMemo "ctx"
        retained = case CG.retainedTemplateKey "ctx" params first of
          T.Left _ -> False
          T.Right _ -> True
    (_, cache) <- expect (memo M.empty "first" params [] first)
    let key = CG.inferenceTemplateKeyFor True "ctx" params second
        reject _ _ _ _ = T.Left "slot template was recompiled"
        compile = if eligible then CG.compileIndexedMemoUsing reject key else memo
    (fragment, next) <- expect (compile cache "second" params [] second)
    check
      "only slot lambdas can reuse a checked template"
      (retained == eligible && M.size cache == (if eligible then 1 else 0) && M.size next == M.size cache)
    unless eligible $ case Open.body fragment of
      T.XLet _ (T.XAbs binder _ _) _ -> check "second lexical binder retained its own spelling" (X.nameHint binder == "wantedDictionary8")
      _ -> fail "expected a checked lambda"

indexedDepthChecks n = do
  let lastBinder = T.SLocalLambda (fixtureBinder 1 "x") T.Nothing (T.SIntLit 0)
      lexical = T.SLam "evidence" T.Nothing
      dictionaries = T.SBindDictionaries ["evidence"]
      innermost (T.SLam name _ (T.SIntLit _)) = name
      innermost (T.SLam _ _ body) = innermost body
      innermost (T.SBindDictionaries _ body) = innermost body
      innermost _ = error "missing canonical slot"
  forM_ [lexical, dictionaries] $ \wrap -> do
    let chain = foldr ($) lastBinder (replicate n wrap)
        result = Q.canonicalExpressionFor True False False IM.empty False [] id M.empty 0 M.empty 0 chain
    check "deep indexed evidence before a slot" (HostText.unpack (innermost result) == "local:" ++ show n)
  let dictChain = foldr ($) lastBinder (replicate n dictionaries)
      lexChain = foldr ($) lastBinder (replicate n lexical)
      body = T.SApp (T.SConstructor "Box") lexChain
      members = [("f", T.Nothing, body)]
      owner = V.fromInt 0
      generation = D.generatedTable (D.symbols [("f", False)]) [owner] [] [] M.empty
      slots = Source.GroupSlots (Source.loweredScope generation [owner]) [owner] [] []
      group = Source.SlotPrepared slots (Source.PreparedGroup members members [] M.empty [] T.Nothing []) T.Nothing
      readTable = Q.referenceTableReading (const [])
      (text, descriptor) = fst (CG.preparedReading False readTable (\_ a b _ -> (a, b)) T.Nothing slots group)
  case Q.frameKeyFast maxBound (groupKey dictChain) of
    T.Just key -> check "public dictionary frame advances depth" (P.stringLength key > fromIntegral n)
    T.Nothing -> fail "public dictionary frame rejected"
  check "public lexical pair advances depth" (descriptor == "D1i" && P.stringLength text > fromIntegral n && P.stringSlice text 0 2 /= "P6")
  mixedDepthCheck n

groupKey body =
  let members = [("f", T.Nothing, body)]
   in Q.sourceGroupKey (Source.PreparedGroup members members [] M.empty [] T.Nothing [])

-- Pooling walks past the first scope and skips the names in the let
-- headers before the writer needs them. A lazy depth then grows unchecked.
mixedDepthCheck n = do
  let leaf = T.SLam "d" T.Nothing (T.SIntLit 1)
      chain = foldr (\i -> T.SLocalLet (fixtureBinder (fromIntegral i) "b") (T.SIntLit 0)) leaf [1 .. n]
      canonical = Q.canonicalExpressionFor True False False IM.empty False [] id M.empty 0 M.empty 0 chain
      key = Q.pooledSourceKey [Q.KeyScope [], Q.expressionKey Q.KeyScope canonical]
  check "pooled let chain followed by a lexical lambda" (P.stringLength key > fromIntegral n)

-- P6 admits a slot spine, but a final lexical lambda needs a spelling.
-- Force the complete relative pair, including a use of the outermost slot.
packedDepthChecks :: IO ()
packedDepthChecks = do
  let owner = V.fromInt 0
      generation = D.generatedTable (D.symbols [("f", False)]) [owner] [] [] M.empty
      slots = Source.GroupSlots (Source.loweredScope generation [owner]) [owner] [] []
      binder i = fixtureBinder i "b"
      chain n hint leaf = foldr (\i -> T.SLocalLambda (fixtureBinder i hint) T.Nothing) leaf [0 .. n - 1]
      key = keyWith (D.fileLastValueOccurrences True)
      keyWith refs body =
        let members = [("f", T.Nothing, body)]
            group = Source.SlotPrepared slots (Source.PreparedGroup members members [] M.empty [] T.Nothing []) T.Nothing
            readTable = Q.referenceTableReading refs
         in fst (CG.preparedReading True readTable (\_ a b _ -> (a, b)) T.Nothing slots group)
      version (a, b) =
        if P.stringLength a > 35000 && b == "D1i"
          then P.stringSlice a 0 2
          else error "missing relative key"
      use = T.SLocalUse (binder 0)
  forM_ [35000, 65535] $ \n -> check "pure slot spine keeps P6" (version (key (chain n "b" use)) == "P6")
  forM_ [T.SIntLit 1, use] $ \leaf -> do
    let a = key (chain 35000 "b" (T.SLam "d1" T.Nothing leaf))
        b = key (chain 35000 "b" (T.SLam "d2" T.Nothing leaf))
    check "deep lexical fallback retains spelling" (version a /= "P6" && version b /= "P6" && a /= b)
  let wrapped d hint = T.SLam d T.Nothing (chain 35000 hint (T.SLocalUse (fixtureBinder 0 hint)))
      outer = key (wrapped "d1" "b")
      other = key (wrapped "d2" "b")
      named = foldr (\i -> T.SLam (fromString ("d" ++ show i)) T.Nothing) (T.SVar "d0") [0 .. 34999 :: Int]
      local = T.SLocalLet (binder 35000) (T.SIntLit 0) (chain 35000 "b" use)
      canonical = Q.canonicalExpressionFor True True False IM.empty True [] id M.empty 0 M.empty 0
      pooled body = Q.pooledSourceKey [Q.KeyScope [], Q.expressionKey Q.KeyScope (canonical body)]
      scope = CG.SourceOrigin id M.empty 0 M.empty 0
      loc = T.SourceSpan "p" "M" "file" 1 1 1 1
  check "outer lexical spelling and inner slot identity" (version outer /= "P6" && version other /= "P6" && outer /= other && outer == key (wrapped "d1" "renamed"))
  -- The named chain is closed. Isolate the writer from the separate dependency walk.
  check "deep lexical lookup in both writers" (version (keyWith (const []) named) /= "P6" && P.stringLength (pooled named) > 35000)
  let padded = foldr (\i -> T.SLocalLambda (binder i) T.Nothing) local [35001 .. 35256]
  check "ordinary local let in a relative file key" (version (key padded) /= "P6")
  let lit = T.SIntLit 1
      shallow =
        [ T.SLet "x" lit (T.SVar "x"),
          T.SLam "x" T.Nothing lit,
          T.SApp (T.SVar "f") lit,
          T.SWantedRefs "Eq" [(T.GivenEvidence, T.LexicalRef "d")],
          T.SCase lit [T.SAlternative (T.SLocalVariablePattern (binder 0)) use],
          T.SLocalLet (binder 0) lit use
        ]
  forM_ shallow $ \e ->
    check "ordinary inline encoding agrees with the recursive encoder" (Q.renderKey M.empty (Q.expressionKey Q.inlineScopeKey e) == Q.encodeExpression e)
  forM_ [wrapped "d1" "b", named, local] $ \body ->
    case CG.packedFileOriginFor True True True scope loc 0 CG.preparedFieldLimit body "" of
      T.Just raw -> case CG.packedFileOriginFor False False True CG.WrittenOrigin loc 0 CG.preparedFieldLimit (canonical body) "" of
        T.Just written -> check "streamed and canonical deep keys agree" (P.stringLength raw > 35000 && raw == written)
        T.Nothing -> fail "canonical key rejected"
      T.Nothing -> fail "streamed key rejected"
  -- Independent lambdas re-enter the named writer at every element without
  -- making capture avoidance scan a long chain of shadowing binders.
  let buildWritten headExpr element n =
        foldr (\i acc -> T.SApp (T.SApp headExpr (element i)) acc) (T.SConstructor "[]") [1 .. n :: P.Int]
      literal _ = T.SStringLit "x"
      writtenLiterals = buildWritten (T.SConstructor ":") literal 35000
      writtenLocals = buildWritten (T.SConstructor ":") (\i -> T.SLocalLambda (binder i) T.Nothing (T.SIntLit 1)) 35000
      -- A non-constructor head takes the paired application path across a page.
      paired = buildWritten (T.SVar "f") literal 33
      encode strict = CG.packedFileOriginWithDepth strict True True True CG.WrittenOrigin loc 0 CG.preparedFieldLimit paired ""
  case (encode True, encode False) of
    (T.Just a, T.Just b) -> check "paired applications retain ordinary bytes" (a == b)
    _ -> fail "paired applications rejected"
  forM_ [(CG.WrittenOrigin, writtenLiterals), (scope, writtenLiterals), (CG.WrittenOrigin, writtenLocals)] $ \(originScope, body) ->
    case CG.packedFileOriginFor True True True originScope loc 0 CG.preparedFieldLimit body "" of
      T.Just written -> check "deep ordinary fallback stays flat" (P.stringLength written > 35000)
      T.Nothing -> fail "deep ordinary fallback rejected"

-- Ignore the headers until a lookup needs the whole prefix. The initial
-- depth is nonzero, and the last reference is outside the new bindings.
canonicalBindingChecks :: IO ()
canonicalBindingChecks = do
  let n = 32768
      name i = P.showInt i
      binder i = fixtureBinder i "x"
      slot = T.SLocalUse . binder
      lexUse = T.SVar . name
      readsOf use outer = T.SApp (T.SApp (use 1) (use n)) outer
      project strict depth =
        Q.canonicalExpressionWithDepth strict True False False (IM.singleton 0 "outer") False [] id (M.singleton "origin" "outer") depth M.empty 0
      walk 0 term = term
      walk k (T.SLam _ _ body) = walk (k - 1) body
      walk k (T.SLet _ _ body) = walk (k - 1) body
      walk _ _ = error "wrong canonical binding depth"
      deep wrap body = do
        let chain = foldr wrap body [1 .. n]
        case walk n (project False 9 chain) of
          T.SApp (T.SApp (T.SVar a) (T.SVar b)) (T.SVar c) ->
            check "canonical outer, inner and external references" (a == "local:9" && b == "local:32776" && c == "outer")
          _ -> fail "missing canonical references"
      lam key = T.SLam key T.Nothing
      local i = T.SLocalLambda (binder i) T.Nothing
      rhs = T.SIntLit 1
      names = readsOf lexUse (T.SVar "origin")
      slots = readsOf slot (slot 0)
  let repeated = foldr (\_ -> lam "x") (T.SVar "x") [1 .. n]
  case walk n (Q.canonicalExpression M.empty 0 M.empty 0 repeated) of
    T.SVar v -> check "canonical shadowing at depth 32768" (v == "local:32767")
    _ -> fail "missing innermost reference"
  deep (lam . name) names
  deep (\i -> T.SLet (name i) rhs) names
  deep local slots
  deep (\i -> T.SLocalLet (binder i) rhs) slots

  let lazy = project False (error "unused depth")
      unused = errorWithoutStackTrace "binder"
      origin = T.SVar "origin"
      readUse (T.SVar v) = P.stringLength v
      readUse _ = 0
      first term = do
        result <- try (evaluate (readUse (walk 2 term)))
        case result of
          Left (ErrorCall "binder") -> pure ()
          _ -> fail "canonical binder must fail first"
  case lazy (lam unused (local unused rhs)) of
    T.SLam _ _ (T.SLam _ _ (T.SIntLit 1)) -> pure ()
    _ -> fail "unused lexical and slot keys"
  forM_ [lam "x" origin, local 1 (slot 0)] $ \term ->
    case walk 1 (lazy term) of
      T.SVar v -> check "outer lookup leaves depth lazy" (v == "outer")
      _ -> fail "missing outer name"
  forM_ [False, True] $ \strict -> do
    let canonical = project strict 9
    case walk 3 (canonical (lam "origin" (lam "origin" (lam "y" origin)))) of
      T.SVar v -> check "nearest shadow in the preceding scope" (v == "local:10")
      _ -> fail "missing shadowed name"
    first (canonical (lam unused (lam "x" (T.SVar "x"))))
    first (canonical (local unused (local 1 (slot 1))))
  first (project True 9 (lam unused (errorWithoutStackTrace "body")))

projectionChecks :: IO ()
projectionChecks = do
  let m = ("f", T.Nothing, T.SLam (errorWithoutStackTrace "unused binder") T.Nothing (T.SIntLit 1))
      group = Source.PreparedGroup [m] [m] [("a", errorWithoutStackTrace "binding first")] M.empty [] T.Nothing []
      owner = V.fromInt 0
      generation = D.generatedTable (D.symbols [("f", False)]) [owner] [] [] M.empty
      slots = Source.GroupSlots (Source.loweredScope generation [owner]) [owner] [] []
      unused = T.Binder (errorWithoutStackTrace "unused slot") "b"
      values = [("f", T.Nothing, T.SLocalLambda unused T.Nothing (T.SIntLit 1))]
      prepared = Source.SlotPrepared slots (Source.PreparedGroup values values [] M.empty [] T.Nothing []) T.Nothing
  check "public keys leave unused binders lazy" (all ((> 0) . P.stringLength) [Q.queryKey "c" "v" [m] [] [], Q.encodeSourceGroup group, Q.pooledSourceKey [Q.sourceGroupKey group]])
  first <- try (evaluate (P.stringLength (Q.sourceQueryKeyWithContext "c" "v" group M.empty "context")))
  case first of
    Left (ErrorCall "binding first") -> pure ()
    _ -> fail "public binding error order changed"
  case CG.preparedValue slots prepared of
    Wire.VNode 421 [_, _, Wire.VText original, _, _] -> check "public prepared value leaves unused slot lazy" (P.stringLength original > 0)
    _ -> fail "missing prepared original"
  let bounded limit body = case Q.frameKeyFast limit (groupKey body) of
        T.Nothing -> True
        T.Just _ -> False
      signature body = T.SSignature body (errorWithoutStackTrace "ann")
      recursive = T.SLetRec (("x", T.InferRecursive, T.SIntLit 1) : errorWithoutStackTrace "tail") (T.SIntLit 0)
  check "short frame leaves signature annotation lazy" (bounded 54 (signature (T.SIntLit 1)))
  check "short frame leaves recursive tail lazy" (bounded 51 recursive)
  check "short frame leaves fixity recursive tail lazy" (bounded 51 (T.SFixityScope [] recursive))
  forM_ [T.InferRecursive, T.CheckRecursive (T.SAnnotation [] (T.SCon "Int" []))] $ \mode -> do
    let rhs = T.SLetRec (("x", mode, errorWithoutStackTrace "rhs") : errorWithoutStackTrace "tail") (T.SIntLit 0)
    rhsFirst <- try (evaluate (P.stringLength (Q.pooledSourceKey [Q.KeyScope [], groupKey rhs])))
    case rhsFirst of
      Left (ErrorCall "rhs") -> pure ()
      _ -> fail "recursive RHS must precede the group tail"
  bodyFirst <- try (evaluate (P.stringLength (Q.queryKey "c" "v" [("f", T.Nothing, signature (errorWithoutStackTrace "body"))] [] [])))
  case bodyFirst of
    Left (ErrorCall "body") -> pure ()
    _ -> fail "signature body must precede annotation"
  let project = Q.canonicalExpressionIn False False IM.empty False [] id M.empty (error "unused depth") M.empty 0
      scoped = Q.canonicalExpressionWithScopes T.emptyScopeOwnerTable False False IM.empty False [] id M.empty 0 M.empty 0
  case project (T.SLam "x" T.Nothing (T.SIntLit 1)) of
    T.SLam _ _ (T.SIntLit 1) -> pure ()
    _ -> fail "unexpected lambda projection"
  case scoped (T.SBindDictionaries (error "names") (T.SIntLit 1)) of
    T.SBindDictionaries _ (T.SIntLit 1) -> pure ()
    _ -> fail "unexpected dictionary projection"
  let member = Q.referenceFileMemberIn False False False (Q.ReferenceTable [] M.empty M.empty)
      scope = CG.SourceOrigin id M.empty (error "unused depth") M.empty 0
      loc = T.SourceSpan "p" "M" "file" 1 1 1 1
      packed (T.Just text) = P.stringLength text > 0
      packed T.Nothing = False
  case member ("f", error "ann", T.SIntLit 1) of
    (_, _, T.SIntLit 1) -> pure ()
    _ -> fail "unexpected member projection"
  case member ("f", T.Nothing, T.SBindDictionaries (error "names") (T.SIntLit 1)) of
    (_, _, T.SBindDictionaries _ (T.SIntLit 1)) -> pure ()
    _ -> fail "unexpected member dictionary projection"
  check "packed origin ignores unused depth" (packed (CG.packedOriginIn scope loc 0 4096 (T.SBoolLit True) ""))
  check "packed stack evidence ignores unused depth" (packed (CG.packedOriginReading True scope loc 0 4096 (T.SVar "$MLF.Stack.callStack") ""))

recursiveScopeApiCheck = do
  let entry = Q.canonicalRecursiveWithScopes T.emptyScopeOwnerTable False False IM.empty False [] id M.empty (error "unused depth") M.empty 0
  case entry ("f", T.InferRecursive, T.SIntLit 1) of
    (_, T.InferRecursive, T.SIntLit 1) -> pure ()
    _ -> fail "unexpected recursive scope projection"

-- Both definitions share a spelling and every occurrence carries a wrong
-- hint. Only the slot distinguishes the recursive edges and exports.
recursiveMemberSlots = do
  let member i = fixtureBinder i "same"
      use i = fixtureBinder i "wrong"
      local i = T.LocalRef (member i)
      edge i j = (local i,T.InferRecursive,T.CLocalLambda (member 50) (T.CLocalUse (use j)))
      groups definitions = [[V.toInt i | (T.LocalRef (T.Binder i _),_,_) <- group]
                             | group <- Constraint.recursiveGroups definitions]
      rhs value = T.SLocalLambda (member 50) T.Nothing value
      ref i = T.SLocalUse (use i)
      functions = [(member 2,T.InferRecursive,rhs (ref 9)),
                   (member 9,T.InferRecursive,rhs (T.SApp (ref 2) (T.SVar "score")))]
      environment = M.singleton "score" ("score",["Score"])
      resolution i = R.indexedExpr (const "unused") (R.LetRec
        [(member 2,T.InferRecursive,R.IntLit 35),(member 9,T.InferRecursive,R.IntLit 11)] (R.Local (use i)))
  -- Nested patterns introduce ordinary lets and lambdas during desugaring.
  -- Those bind spellings, so a read of a recursive slot remains free.
  let wrapped = T.SLet "same" (ref 9) (T.SLam "same" T.Nothing
        (T.SLetRec [("same",T.InferRecursive,ref 2)] (T.SLocalLambda (member 7) T.Nothing (ref 7))))
      reads = [V.toInt i | T.LocalRef (T.Binder i _) <- D.recursiveLocalReads wrapped]
  check "generated named bindings retain free slots and hide the bound local slot" (reads == [9,2])
  let owner = V.fromInt 3
      recursive = T.DeclRef owner "loop"
      planned = Classes.QualifiedExpr 5 (Classes.QualifiedVariable recursive 5 T.Nothing)
      plain = Classes.QualifiedExpr 8 (Classes.QualifiedPlain (T.SIntLit 7))
      unplanned = Classes.QualifiedExpr 9 (Classes.QualifiedPlain (T.SGlobal owner "loop"))
      worker binding value body = Classes.qualifiedWorkerUses owner 5
        (Classes.QualifiedExpr 10 (Classes.QualifiedLet binding (T.Just 4) value body))
  check "a recursive worker can redirect a planned read inside a slot-addressed let"
    (worker (local 2) planned plain && worker (local 2) plain planned)
  check "a worker still rejects unplanned recursion and declaration bindings"
    (not (worker (local 2) unplanned plain) && not (worker (local 2) plain unplanned)
      && not (worker recursive planned plain))
  let workerArg = member 11
      addOne x = T.SApp (T.SApp (T.SPrimitive T.PAddInt) x) (T.SIntLit 1)
      applyWorker function = T.SLetRec [("work",T.InferRecursive,function)]
        (T.SApp (T.SVar "work") (T.SIntLit 6))
      groundWorker body = do
        let dataEnv = Datatypes.emptyDataEnv
        (term,_,state) <- expect (Inference.groundInferIn
          (Inference.groundModuleContext dataEnv M.empty body) M.empty M.empty
          (Inference.GroundState 0 IM.empty IM.empty 0) body)
        closed <- expect (Inference.groundSeal state term)
        expect (Runtime.integer (Runtime.evaluate dataEnv (Runtime.REnv M.empty) (X.erase closed)))
  namedWorker <- groundWorker (applyWorker (T.SLam "x" T.Nothing (addOne (T.SVar "x"))))
  indexedWorker <- groundWorker (applyWorker (T.SLocalLambda workerArg T.Nothing (addOne (ref 11))))
  check "a local recursive worker checks its slot lambda against the closed function type"
    (namedWorker == 7 && indexedWorker == namedWorker)
  let polyId = T.SLocalLambda (member 12) T.Nothing (ref 12)
      nestedUse = T.SLocalLet (member 13) polyId
        (T.SApp (T.SLam "ignored" T.Nothing (T.SApp (ref 13) (T.SIntLit 7))) (T.SIntLit 0))
      shadowedUse = T.SCase (T.SIntLit 0)
        [T.SAlternative (T.SLocalVariablePattern (member 13)) (ref 13)]
      candidateOnly = T.SWantedRefs "Eq" [(T.GivenEvidence,T.LocalRef (member 13))]
      patternScope = T.SLocalLambda (member 14) T.Nothing
        (T.SCase (ref 14) [T.SAlternative (T.SLocalVariablePattern (member 15))
          (T.SLocalLet (member 16) (ref 15) (T.SApp (T.SApp (T.SPrimitive T.PAddInt) (ref 16)) (ref 16)))])
  check "localUses walks nested named scopes, separates candidates and respects case shadowing"
    (length (Desugar.localUses 13 (T.SLam "ignored" T.Nothing (T.SLet "k" (T.SIntLit 0) (ref 13)))) == 1 &&
     null (Desugar.localUses 13 shadowedUse) &&
     length (Desugar.localUsesWith True 13 candidateOnly) == 1 &&
     null (Desugar.localUsesWith False 13 candidateOnly))
  nestedValue <- groundWorker nestedUse
  patternValue <- groundWorker (T.SApp patternScope (T.SIntLit 3))
  check "ground specialization finds single-use local lets inside named lambdas and local pattern monotypes"
    (nestedValue == 7 && patternValue == 6)
  let eightClasses = [fromString ("C" ++ show i) | i <- [0..7 :: Int]]
      batchEnv classes = M.fromList P.compareString [("mix",("mix",classes))]
      lowerBatch classes expr = do
        (lowered,_) <- expect (Fresh.runFresh [] (Classes.lowerExprInAtWithOwner True (\_ -> T.Nothing)
          T.Nothing (D.NamedScopes M.empty) Datatypes.emptyDataEnv M.empty (batchEnv classes)
          (Classes.NamedEvidence []) expr))
        pure lowered
      batchRhs = T.SApp (T.SVar "mix") (T.SIntLit 1)
      namedBatch = T.SLet "helper" batchRhs (T.SVar "helper")
      localBatch = T.SLocalLet (member 21) batchRhs (ref 21)
      sevenClasses = take 7 eightClasses
  namedEight <- lowerBatch eightClasses namedBatch
  localEight <- lowerBatch eightClasses localBatch
  localSeven <- lowerBatch sevenClasses localBatch
  let batchShape expr = case expr of
        T.SLet _ (T.SBindDictionaries labels body) (T.SApplyDictionaries (T.LexicalRef _) args) ->
          Just (length labels, length args, body)
        T.SLocalLet (T.Binder b _) (T.SBindDictionaries labels body) (T.SApplyDictionaries (T.LocalRef (T.Binder u _)) args) ->
          if V.toInt b == 21 && V.toInt u == 21 then Just (length labels, length args, body) else Nothing
        _ -> Nothing
  case (batchShape namedEight, batchShape localEight) of
    (Just (nl,na,_), Just (ll,la,_)) -> check "local slot let batches 8+ owned dictionaries with SBindDictionaries like lexical let"
      (nl == 8 && na == 8 && ll == 8 && la == 8)
    _ -> fail "local slot let did not emit SBindDictionaries for 8 owned dictionary parameters"
  case localSeven of
    T.SLocalLet _ (T.SBindDictionaries _ _) _ -> fail "local slot let batched fewer than 8 dictionaries"
    T.SLocalLet _ (T.SLam _ _ _) _ -> pure ()
    _ -> fail "unexpected shape for 7-dictionary local slot let"
  let dictBinders = [fromString ("d" ++ show i) | i <- [0..7 :: Int]]
      sumDicts = foldl (\acc n -> T.SApp (T.SApp (T.SPrimitive T.PAddInt) acc) (T.SVar n)) (T.SIntLit 0) dictBinders
      mixDef = foldr (\n b -> T.SLam n T.Nothing b) (T.SLam "x" T.Nothing (T.SApp (T.SApp (T.SPrimitive T.PAddInt) sumDicts) (T.SVar "x"))) dictBinders
      wrapBatch lowered = T.SLet "mix" mixDef
        (foldl (\f i -> T.SApp f (T.SIntLit i))
          (foldr (\n b -> T.SLam n T.Nothing b) lowered
            (case lowered of { T.SLet _ _ (T.SApplyDictionaries _ args) -> args; T.SLocalLet _ _ (T.SApplyDictionaries _ args) -> args; _ -> [] }))
          [1..8])
      evalBatch expr = case CompilerCore.finishFileCompilation (T.SProgram [] expr, M.empty) of
        T.Right compiled -> expect (Runtime.integer (Runtime.evaluate Datatypes.emptyDataEnv (Runtime.REnv M.empty) (X.erase (CompilerCore.compiledTerm compiled))))
        T.Left (T.CompileError _ msg) -> Host.v_putErr msg >> fail "batched local dictionary compilation failed"
  namedVal <- evalBatch (wrapBatch namedEight)
  localVal <- evalBatch (wrapBatch localEight)
  check "batched SBindDictionaries on a local slot let evaluates identically to lexical let"
    (namedVal == 37 && localVal == namedVal)
  check "recursive edges follow the two slots" (groups [edge 2 9,edge 9 2] == [[2,9]])
  check "an unrelated slot cannot close a same-spelled cycle" (length (groups [edge 2 29,edge 9 2]) == 2)
  forM_ [(2,35),(9,11)] $ \(slot,answer) -> do
    (planTree,plan,_) <- expect (Fresh.runFresh [] (Classes.prepareQualified T.Nothing
      (D.NamedScopes M.empty) Datatypes.emptyDataEnv M.empty environment (Classes.NamedEvidence [])
      (T.SLocalRec functions (ref slot))))
    case planTree of
      Classes.QualifiedExpr _ (Classes.QualifiedRec []
        [Classes.QualifiedDefinition _ _ (T.Just (a,p)) _,Classes.QualifiedDefinition _ _ (T.Just (b,q)) _]
        (Classes.QualifiedExpr _ (Classes.QualifiedVariable (T.LocalRef (T.Binder chosen _)) n (T.Just _)))) -> do
          check "the recursive demand frame and continuation use member IDs"
            (a == b && p /= q && V.toInt chosen == slot && n == (if slot == 2 then p else q))
          forM_ [p,q] $ \node -> do
            slots <- expect (Demand.slotsAt plan node)
            classes <- mapM (expect . Demand.slotClass plan) slots
            check "Score propagates across both recursive edges" (classes == ["Score"])
      _ -> fail "missing slot-addressed recursive dictionary plan"
    let alias = T.SLocalLet (member 17) (ref slot) (ref 17)
    (aliasTree,aliasPlan,_) <- expect (Fresh.runFresh [] (Classes.prepareQualified T.Nothing
      (D.NamedScopes M.empty) Datatypes.emptyDataEnv M.empty environment (Classes.NamedEvidence [])
      (T.SLocalRec functions alias)))
    case aliasTree of
      Classes.QualifiedExpr _ (Classes.QualifiedRec _ _
        (Classes.QualifiedExpr _ (Classes.QualifiedLet (T.LocalRef _) (T.Just _)
          (Classes.QualifiedExpr target _) (Classes.QualifiedExpr _ (Classes.QualifiedVariable (T.LocalRef (T.Binder chosen _)) origin _))))) -> do
            demands <- expect (Demand.slotsAt aliasPlan target)
            classes <- mapM (expect . Demand.slotClass aliasPlan) demands
            check "a recursive member alias forwards its selected evidence"
              (V.toInt chosen == 17 && origin == target && classes == ["Score"])
      _ -> fail "missing recursive alias dictionary plan"
    case CompilerCore.finishFileCompilation (T.SProgram [] (resolution slot),M.empty) of
      T.Left (T.CompileError _ msg) -> fail (HostText.unpack msg)
      T.Right compiled -> do
        let term = X.erase (CompilerCore.compiledTerm compiled)
        value <- expect (Runtime.integer (Runtime.evaluate Datatypes.emptyDataEnv (Runtime.REnv M.empty) term))
        check "the selected recursive export retains its value" (value == answer)
  let outer = fixtureBinder 2 "member"
      inner = fixtureBinder 7 "member"
      readSlot i hint = R.Local (fixtureBinder i hint)
      group body = R.LetRec [(outer,T.InferRecursive,R.IntLit 35)] body
      projected body = R.indexedExpr (const "unused") (group body)
      finish body = CompilerCore.finishFileCompilation (T.SProgram [] (projected body),M.empty)
  forM_ ["member","missing"] $ \hint -> do
    let body = readSlot 29 hint
    case projected body of
      T.SLocalRec _ (T.SLocalUse (T.Binder i _)) -> check "unknown recursive slot survives projection" (V.toInt i == 29)
      _ -> fail "unknown recursive slot selected a named projection"
    case finish body of
      T.Left (T.CompileError _ message) -> check "matching hints cannot capture unknown slots"
        (HostText.unpack message == "unbound variable: " ++ HostText.unpack hint)
      T.Right _ -> fail "a recursive member captured an unknown slot"
    let rhsGroup = R.LetRec [(outer,T.InferRecursive,R.IntLit 35),
                             (inner,T.InferRecursive,body)] (readSlot 7 "reader")
    case CompilerCore.finishFileCompilation
        (T.SProgram [] (R.indexedExpr (const "unused") rhsGroup),M.empty) of
      T.Left (T.CompileError _ message) -> check "a recursive RHS cannot capture an unknown slot"
        (HostText.unpack message == "unbound variable: " ++ HostText.unpack hint)
      T.Right _ -> fail "a recursive RHS captured an unknown slot"
  forM_ [(2,35),(7,11)] $ \(i,expected) ->
    case finish (R.Let inner (R.IntLit 11) (readSlot i "wrong")) of
      T.Left (T.CompileError _ message) -> fail (HostText.unpack message)
      T.Right compiled -> do
        value <- expect (Runtime.integer (Runtime.evaluate Datatypes.emptyDataEnv (Runtime.REnv M.empty)
          (X.erase (CompilerCore.compiledTerm compiled))))
        check "a shadowing let preserves both recursive and inner slots" (value == expected)
  let int = T.SCon "Int" []
      signature = T.CheckRecursive (T.SAnnotation [] (T.SArrow int int))
      function n = R.Lam (member 60) T.Nothing (R.IntLit n)
      signedGroup mode slot = R.indexedExpr (const "unused") (R.LetRec
        [(member 2,signature,function 35),(member 9,mode,function 11)]
        (R.App (R.Local (use slot)) (R.IntLit 0)))
  forM_ [signature,T.InferRecursive] $ \mode ->
    forM_ [(2,35),(9,11)] $ \(slot,answer) -> do
      let expr = signedGroup mode slot
      case expr of
        T.SLocalRec ((_,T.CheckRecursive _,_):_) (T.SApp (T.SLocalUse (T.Binder i _)) _) ->
          check "closed recursive signature preserves the selected slot" (V.toInt i == slot)
        _ -> fail "closed recursive signature fell back to names"
      case CompilerCore.finishFileCompilation (T.SProgram [] expr,M.empty) of
        T.Left (T.CompileError _ message) -> fail (HostText.unpack message)
        T.Right compiled -> do
          value <- expect (Runtime.integer (Runtime.evaluate Datatypes.emptyDataEnv (Runtime.REnv M.empty)
            (X.erase (CompilerCore.compiledTerm compiled))))
          check "a signed group with coincident hints selects its actual member" (value == answer)
  putStrLn "PASS slot-addressed recursive members, evidence and continuation"

-- The named spelling is diagnostic data on an indexed occurrence. Construct
-- an outer read below an identically spelled inner binder and replay it
-- through the same checked group compiler that file preparation calls.
lexicalQuery directory = do
  shared <- makeSharedSpecCompiler (directory ++ "/shared-builtin")
  lexicalQueryWith shared directory

lexicalQueryWith (compileSpec, linkFile) directory = do
  let int = T.SCon "Int" []
      typed = T.Just (T.SAnnotation [] (T.SArrow int (T.SArrow int int)))
      symbols = D.symbols [("pick",False),("entry",False)]
      [pick,entry] = V.indices (D.symbolNodes symbols)
      local n hint = fixtureBinder n hint
      outer = local 0 "x"; inner = local 1 "x"
      rhs slot = R.Lam outer T.Nothing (R.Lam inner T.Nothing (R.Local (local slot "unrelated-use-hint")))
      caller = R.Lam (local 0 "other") T.Nothing
        (R.App (R.App (R.Global pick) (R.IntLit 35)) (R.IntLit 11))
      shadow = local 2 "x"
      letRhs slot = R.Lam outer T.Nothing (R.Lam inner T.Nothing
        (R.Let shadow (R.Local inner) (R.Local (local slot "irrelevant"))))
      run inLet slot = do
        let selectedRhs = if inLet then letRhs slot else rhs slot
            bindings = D.BoundValues symbols [D.Bound pick typed selectedRhs,D.Bound entry (T.Just (T.SAnnotation [] (T.SArrow int int))) caller]
            (source,graph) = Source.filePlanParts bindings
        body <- expect source
        plan <- expect (Source.filePlanFromBody M.empty body graph M.empty [] [] [] [] (D.indexedScopes symbols [(pick,IS.empty),(entry,IS.empty)]) [])
        case [r | ("pick",_,r) <- Source.planSourceInputs plan] of
          [T.SLocalLambda _ _ (T.SLocalLambda _ _ (T.SLocalUse (T.Binder id _)))] ->
            check "file preparation retained the resolved use" (V.toInt id == slot)
          [T.SLocalLambda _ _ (T.SLocalLambda _ _ (T.SLocalLet (T.Binder new _) (T.SLocalUse (T.Binder before _)) (T.SLocalUse (T.Binder after _))))] ->
            check "let RHS uses the old scope and the continuation uses its resolved slot"
              (inLet && V.toInt new == 2 && V.toInt before == 1 && V.toInt after == slot)
          _ -> fail "local identity was projected before file inference"
        state <- CG.compileFile True "local-query" "same" (fromString (directory ++ if inLet then "/let-graph" else "/graph")) [] M.empty plan >>= expect
        let (fragments,report,contracts,session) = CG.checkedResult state
        value <- evaluateMixed [] contracts fragments "entry"
        _ <- G.publish session >>= expect
        pure (value,Q.inferredCount report,Q.reusedCount report)
  let projected slot = R.indexedExpr (const "unreachable") (rhs slot)
      named slot = T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SVar (if slot == 0 then "a" else "b")))
      compileTerm term = CompilerCore.finishFileCompilation (T.SProgram [] term,M.empty)
      scheme term = case compileTerm term of
        T.Left (T.CompileError _ msg) -> fail (HostText.unpack msg)
        T.Right (CompilerCore.Compilation checked _ _) -> pure (Checked.typeOf checked)
      withType body = T.SSignature body (T.SAnnotation [] (T.SArrow int (T.SArrow int (T.SCon "Bool" []))))
      diagnostic term = case compileTerm (withType term) of
        T.Left (T.CompileError phase msg) -> pure (CompilerCore.prettyPhase phase,msg)
        _ -> fail "incorrect local result type was accepted"
  forM_ [0,1] $ \slot -> do
    ty <- scheme (projected slot)
    old <- scheme (named slot)
    check "local variable schemes match the alpha-renamed input" (XT.alphaEq ty old)
    bad <- diagnostic (projected slot)
    previous <- diagnostic (named slot)
    check "signed local result reports the same solver diagnostic" (bad == previous)
    case Constraint.desugar (projected slot) of
      T.CLocalLambda _ (T.CLocalLambda _ (T.CLocalUse (T.Binder used _))) ->
        check "constraint input carries the selected use ID" (V.toInt used == slot)
      _ -> fail "constraint desugaring lost the local IDs"
  forM_ [(0,35),(1,11)] $ \(slot,answer) -> do
    let annotation = T.SAnnotation [] int
        use = R.Ann (R.Local (local slot "wrong-use-hint")) annotation
        value = R.indexedExpr (const "unused") (R.Lam outer T.Nothing (R.Lam inner T.Nothing use))
        applied = T.SApp (T.SApp value (T.SIntLit 35)) (T.SIntLit 11)
    case value of
      T.SLocalLambda _ _ (T.SLocalLambda _ _ (T.SAnn (T.SLocalUse (T.Binder used _)) _)) ->
        check "expression ascription preserves the selected lexical slot" (V.toInt used == slot)
      _ -> fail "a closed expression ascription projected its local reference"
    case Desugar.namedLocalFunction value of
      T.SLam a _ (T.SLam b _ (T.SAnn (T.SVar spelling) _)) ->
        check "named projection retains the annotated capture"
          (if slot == 0 then spelling == a && a /= b else spelling == b)
      _ -> fail "named projection left an indexed ascription"
    let canonical = Q.canonicalExpressionReading True [] id M.empty 0 M.empty 0 value
    case canonical of
      T.SLam a _ (T.SLam b _ (T.SAnn (T.SVar selected) _)) ->
        check "the prepared annotation keys the selected binder" (a /= b && selected == (if slot == 0 then a else b))
      _ -> fail "prepared projection left an indexed ascription"
    case compileTerm applied of
      T.Left (T.CompileError _ msg) -> fail (HostText.unpack msg)
      T.Right result -> do
        let erased = X.erase (CompilerCore.compiledTerm result)
        actual <- expect (Runtime.integer (Runtime.evaluate Datatypes.emptyDataEnv (Runtime.REnv M.empty) erased))
        check "a monotype ascription reads the selected shadowed value" (actual == answer)
  let polyTy = T.SForall T.Flexible "a" T.SBottom (T.SArrow (T.STVar "a") int)
      polyParam = T.Just (T.SAnnotation [] polyTy)
      constantFunction n = T.SLam "x" T.Nothing (T.SIntLit n)
  forM_ [(0,35),(1,11)] $ \(slot,answer) -> do
    let use = R.App (R.Local (local slot "wrong-use-hint")) (R.BoolLit True)
        term = R.indexedExpr (const "unused") (R.Lam outer polyParam (R.Lam inner polyParam use))
        applied = T.SApp (T.SApp term (constantFunction 35)) (constantFunction 11)
    case term of
      T.SLocalLambda _ _ (T.SLocalLambda _ _ (T.SApp (T.SLocalUse (T.Binder used _)) _)) ->
        check "quantified parameter use retains its selected slot" (V.toInt used == slot)
      _ -> fail "quantified parameter projected to a spelling"
    case compileTerm applied of
      T.Left (T.CompileError _ msg) -> fail (HostText.unpack msg)
      T.Right result -> do
        let erased = X.erase (CompilerCore.compiledTerm result)
        actual <- expect (Runtime.integer (Runtime.evaluate Datatypes.emptyDataEnv (Runtime.REnv M.empty) erased))
        check "a shadowed polymorphic function is called by slot" (actual == answer)
  let nestedUse slot = R.App
        (R.Lam (local 2 "x") T.Nothing (R.Local (local slot "x"))) (R.IntLit 13)
      branchUse slot = R.Case (R.IntLit 0)
        [(R.IntPattern 0,nestedUse slot),(R.DefaultPattern T.Nothing,R.IntLit 99)]
      select slot = R.indexedExpr (const "unused") (R.App
        (R.App (R.Lam outer T.Nothing (R.Lam inner T.Nothing (branchUse slot))) (R.IntLit 35))
        (R.IntLit 11))
  forM_ [(0,35),(1,11),(2,13)] $ \(slot,answer) -> case compileTerm (select slot) of
    T.Left (T.CompileError _ msg) -> fail (HostText.unpack msg)
    T.Right result -> do
      let erased = X.erase (CompilerCore.compiledTerm result)
      actual <- expect (Runtime.integer (Runtime.evaluate Datatypes.emptyDataEnv (Runtime.REnv M.empty) erased))
      check "an application under a binder-free case reads the selected enclosing slot" (actual == answer)
  case compileTerm (select 29) of
    T.Left (T.CompileError _ msg) -> check "an unbound child slot cannot capture a matching hint"
      (msg == "unbound variable: x")
    _ -> fail "an out-of-scope application operand was accepted"
  let a = T.STVar "a"
      identityType = T.SAnnotation [] (T.SForall T.Flexible "a" T.SBottom (T.SArrow a a))
      arg = local 20 "arg"
      sibling = R.Ann (R.Lam arg T.Nothing (R.Local arg)) identityType
      selectSibling rhs slot hint = R.Let (local 2 "shadow") (R.IntLit 7)
        (R.Let (local 9 "shadow") (R.IntLit 35)
          (R.Let (local 15 "unused") rhs (R.Local (local slot hint))))
      withClosed slot hint = R.indexedExpr (const "unused") (selectSibling sibling slot hint)
      declared = T.SAnnotation [] (T.SForall T.Flexible "a" T.SBottom (T.SArrow a int))
      withScoped slot hint = let
        annotation = T.SAnnotation [] a
        expr = R.Lam arg (T.Just annotation) (selectSibling (R.Ann (R.Local arg) annotation) slot hint)
        member = R.indexedMember (const "unused") (T.Just declared) expr
        in T.SApp (T.SSignature member declared) (T.SIntLit 12)
  forM_ [withClosed, withScoped] $ \withSibling -> do
    forM_ [(2,"shadow",7),(9,"shadow",35),(2,"debug",7)] $ \(slot,hint,answer) ->
      case compileTerm (withSibling slot hint) of
        T.Left (T.CompileError _ msg) -> fail (HostText.unpack msg)
        T.Right result -> do
          let erased = X.erase (CompilerCore.compiledTerm result)
          actual <- expect (Runtime.integer (Runtime.evaluate Datatypes.emptyDataEnv (Runtime.REnv M.empty) erased))
          check "a sibling's quantified ascription preserves the selected enclosing slot" (actual == answer)
    forM_ ["shadow","debug"] $ \hint -> case compileTerm (withSibling 29 hint) of
      T.Left (T.CompileError _ msg) -> check "a quantified sibling cannot bind a missing slot"
        (HostText.unpack msg == "unbound variable: " ++ HostText.unpack hint)
      _ -> fail "a quantified sibling captured an out-of-scope slot"
  let template = CG.templateExpression (M.fromDistinctAscList [(0,0)]) M.empty 1
      originScope = CG.SourceOrigin id M.empty 0 M.empty 0
      span = T.SourceSpan "p" "M" "M.emlf" 1 1 1 1
      pack writer term = case writer originScope span 0 1048576 term "header" of
        T.Just bits -> pure bits
        T.Nothing -> fail "source writer refused a local lambda"
      checkedProjection encode = do
        first <- encode (projected 0)
        second <- encode (projected 1)
        a <- encode (named 0)
        b <- encode (named 1)
        check "both shadowed slots encode at their own lexical positions" (first == a && second == b && first /= second)
  checkedProjection (expect . template)
  checkedProjection (pack CG.simplePackedOrigin)
  checkedProjection (pack CG.packedOriginIn)
  let locatedUse selected display at = T.SLocalLambda outer T.Nothing (T.SLocalLambda inner T.Nothing
        (T.SCallSite display at (T.SLocalUse selected)))
      checkSites writer = do
        let encode selected display at = pack writer (locatedUse selected display at)
        old <- encode inner "x" span
        renamed <- encode inner "z" span
        captured <- encode outer "z" span
        moved <- encode inner "z" (T.SourceSpan "p" "M" "M.emlf" 1 2 1 2)
        check "compact keys retain explicit labels, binding identity and source positions"
          (old /= renamed && renamed /= captured && renamed /= moved)
        let relabel b = T.SLocalLambda b T.Nothing (T.SCallSite "fixed" span (T.SLocalUse b))
        alpha <- pack writer (relabel (fixtureBinder 2 "x"))
        alphaRenamed <- pack writer (relabel (fixtureBinder 7 "z"))
        check "compact keys ignore a pure binder rename with an unchanged explicit label" (alpha == alphaRenamed)
  checkSites CG.simplePackedOrigin
  checkSites (CG.packedOriginReading True)
  let global = T.SGlobal (V.fromInt 0) "x"
      applications inner = iterate (T.SApp global) inner !! 140
      typedLet = T.SLocalLambda outer T.Nothing (applications (T.SLocalLet inner (T.SLocalUse outer) (T.SLocalUse inner)))
      namedLet = T.SLam "a" T.Nothing (applications (T.SLet "b" (T.SVar "a") (T.SVar "b")))
  let located value = T.SCallSite "use" span value
      letBody wrap = T.SLocalLet inner (wrap (T.SLocalUse outer)) (T.SLocalUse inner)
  check "relative prepared reconstruction preserves call sites inside let"
    (CG.matchedLower (letBody located) (letBody located) &&
      not (CG.matchedLower (letBody located) (letBody id)))
  general <- pack CG.packedOriginIn typedLet
  previousGeneral <- pack CG.packedOriginIn namedLet
  check "a large open lambda with an inner let preserves the packed prepared input" (general == previousGeneral)
  declKey <- expect (template (T.SLocalLambda outer T.Nothing (T.SGlobal (V.fromInt 0) "x")))
  argKey <- expect (template (T.SLocalLambda outer T.Nothing (T.SLocalUse outer)))
  check "template distinguishes same-numbered declaration and lexical slots" (declKey /= argKey)
  check "lowered use of a different shadowed slot cannot reuse the source witness"
    (CG.matchedLower (projected 0) (projected 0) && not (CG.matchedLower (projected 0) (projected 1)))
  let rendered slot = Desugar.namedLocalFunction (projected slot)
  case (rendered 0,rendered 1) of
    (T.SLam a _ (T.SLam b _ (T.SVar u)),T.SLam c _ (T.SLam d _ (T.SVar v))) ->
      check "named projection freshens only when an outer reference would be captured"
        (a /= b && a == u && c == d && d == v)
    _ -> fail "named projection lost the local lambda spine"
  let missing = T.STVar "outside"
      annotated = R.Lam outer (T.Just (T.SAnnotation [] missing)) (R.Local outer)
      selected = R.indexedExpr (const "unreachable") annotated
      validate = Constraint.validateAnnotations Datatypes.emptyDataEnv
  let underSignature name = R.indexedMember (const "unused")
        (T.Just (T.SAnnotation [] (T.SForall T.Flexible name T.SBottom (T.SArrow (T.STVar name) (T.STVar name)))))
        annotated
  case (underSignature "outside", underSignature "different") of
    (T.SLocalLambda (T.Binder b _) _ (T.SLocalUse (T.Binder u _)), T.SLam _ _ _) ->
      check "only the enclosing signature introduces the annotation variable" (V.toInt b == V.toInt u)
    _ -> fail "type-variable scope leaked from another declaration"
  let signedCapture parameter ref =
        let arg = T.SAnnotation [] (T.STVar parameter)
            signature = T.SAnnotation [] (T.SForall T.Flexible "a" T.SBottom (T.SArrow (T.STVar "a") (T.STVar "a")))
        in R.indexedExpr (const "unused") (R.Lam outer T.Nothing
             (R.Signature (R.Lam inner (T.Just arg) (R.Local ref)) signature))
      captureKey = Q.canonicalExpressionReading True [] id M.empty 0 M.empty 0
      names value = case value of
        T.SLam outside _ (T.SSignature (T.SLam inside (T.Just (T.SAnnotation [] (T.STVar ty))) (T.SVar use)) _) ->
          Just (outside,inside,ty,use)
        _ -> Nothing
  check "a nested signature carries lexical slots and introduces its own type variable"
    (names (captureKey (signedCapture "a" outer)) == Just ("local:0","local:1","type:0","local:0") &&
     names (captureKey (signedCapture "a" inner)) == Just ("local:0","local:1","type:0","local:1"))
  let recursiveCapture ty ref =
        let variable = T.STVar ty
            signature = T.SAnnotation [] (T.SForall T.Flexible ty T.SBottom (T.SArrow variable variable))
            worker = fixtureBinder 18 "member"
            rhs = R.Lam inner (T.Just (T.SAnnotation [] variable)) (R.Local ref)
        in R.indexedExpr (const "unused") (R.Lam outer T.Nothing
             (R.LetRec [(worker,T.CheckRecursive signature,rhs)] (R.Local worker)))
      recursiveKey ty ref = case captureKey (recursiveCapture ty ref) of
        T.SLam a _ (T.SLetRec [(b,T.CheckRecursive (T.SAnnotation []
          (T.SForall _ t _ (T.SArrow (T.STVar l) (T.STVar r)))),
          T.SLam c (T.Just (T.SAnnotation [] (T.STVar arg))) (T.SVar use))] (T.SVar k)) ->
            Just (a,b,c,t,l,r,arg,use,k)
        _ -> Nothing
      expected use = Just ("local:0","local:1","local:2","type:0","type:0","type:0","type:0",use,"local:1")
  case recursiveCapture "a" outer of
    T.SLocalLambda _ _ (T.SLocalRec _ (T.SLocalUse _)) -> pure ()
    _ -> fail "local polymorphic recursion lost its declaration and continuation slots"
  check "a recursive signature scopes its quantified type over its own RHS and preserves shadowed captures"
    (recursiveKey "a" outer == expected "local:0" && recursiveKey "b" inner == expected "local:2")
  let existentialAnn = T.SAnnotation ["a"] (T.SArrow (T.STVar "a") (T.STVar "a"))
      qualifiedAnn = T.SAnnotation [] (T.SForall T.Flexible "a" T.SBottom
        (T.SQualified [T.SPredicate "Eq" [T.STVar "a"]] (T.SArrow (T.STVar "a") (T.STVar "a"))))
      existentialExpr = R.indexedExpr (const "unused") (R.Lam outer T.Nothing
        (R.App (R.Ann (R.Lam inner T.Nothing (R.Local inner)) existentialAnn) (R.Local outer)))
      existentialParam = R.indexedExpr (const "unused") (R.Lam inner (T.Just existentialAnn)
        (R.App (R.Local inner) (R.IntLit 6)))
      qualifiedParam = R.indexedExpr (const "unused") (R.Lam inner (T.Just qualifiedAnn) (R.IntLit 6))
      typedPatternCase ty ref = R.indexedMember (const "unused")
        (T.Just (T.SAnnotation [] (T.SForall T.Flexible "t" T.SBottom (T.SArrow (T.STVar "t") (T.STVar "t")))))
        (R.Lam outer T.Nothing (R.Case (R.Local outer)
          [(R.AnnotatedPattern inner (T.SAnnotation [] ty),R.Local ref)]))
      typedCaseInt = typedPatternCase int inner
      typedCaseScoped = typedPatternCase (T.STVar "t") inner
      typedCaseUnbound = typedPatternCase (T.STVar "missing") inner
  case (existentialExpr, existentialParam, qualifiedParam) of
    (T.SLocalLambda _ _ (T.SApp (T.SAnn (T.SLocalLambda _ _ (T.SLocalUse _)) _) (T.SLocalUse _)),
     T.SLocalLambda _ (T.Just _) (T.SApp (T.SLocalUse _) (T.SIntLit 6)),
     T.SLocalLambda _ (T.Just _) (T.SIntLit 6)) -> pure ()
    _ -> fail "existential or qualified annotation lost its lexical slots"
  case (typedCaseInt, typedCaseScoped, typedCaseUnbound) of
    (T.SLocalLambda _ _ (T.SCase (T.SLocalUse _) [T.SAlternative (T.SLocalAnnotatedPattern (T.Binder p _) _) (T.SLocalUse (T.Binder u _))]),
     T.SLocalLambda _ _ (T.SCase (T.SLocalUse _) [T.SAlternative (T.SLocalAnnotatedPattern _ _) (T.SLocalUse _)]),
     T.SLam _ _ _) -> check "typed patterns retain lexical slots inside declaring type scopes and reject free type variables"
       (V.toInt p == V.toInt u)
    _ -> fail "typed pattern lost its lexical slot or scope boundary"
  case Q.canonicalExpressionReading True [] id M.empty 0 (M.singleton "t" "type:0") 1 typedCaseScoped of
    T.SLam "local:0" T.Nothing (T.SCase (T.SVar "local:0")
      [T.SAlternative (T.SAnnotatedPattern "local:1" (T.SAnnotation [] (T.STVar "type:0"))) (T.SVar "local:1")]) -> pure ()
    _ -> fail "canonical key for local typed pattern did not project slot and annotation"
  loweredTyped <- expect (Surface.lowerExpressionWithData Datatypes.emptyDataEnv typedCaseInt)
  case loweredTyped of
    T.SLocalLambda _ _ (T.SLet _ (T.SLocalUse _) (T.SLocalLet (T.Binder p _) (T.SAnn (T.SVar _) _) (T.SLocalUse (T.Binder u _)))) ->
      check "lowering a local typed pattern preserves the binder slot through SLocalLet" (V.toInt p == V.toInt u)
    _ -> fail "lowering a local typed pattern lost its SLocalLet binder"
  let namedTypedCase = T.SLam "seed" T.Nothing (T.SCase (T.SVar "seed")
        [T.SAlternative (T.SAnnotatedPattern "seed" (T.SAnnotation [] int)) (T.SVar "seed")])
      slotTypedCase = R.indexedExpr (const "unused") (R.Lam (fixtureBinder 30 "seed") T.Nothing
        (R.Case (R.Local (fixtureBinder 30 "seed"))
          [(R.AnnotatedPattern (fixtureBinder 31 "seed") (T.SAnnotation [] int), R.Local (fixtureBinder 31 "seed"))]))
      encodedSExpr e = Wire.encode Wire.defaultLimits 8 [Structure.toSExpr e] >>= expect
  typedActual <- encodedSExpr slotTypedCase
  typedExpected <- encodedSExpr namedTypedCase
  sameTyped <- P.byteArrayEqual typedActual typedExpected
  typedDecoded <- Wire.decode Wire.defaultLimits 8 typedActual >>= expect >>= \roots -> case roots of
    [root] -> expect (Structure.fromSExpr root)
    _ -> fail "expected single typed pattern wire root"
  typedReencoded <- encodedSExpr typedDecoded
  stableTyped <- P.byteArrayEqual typedActual typedReencoded
  check "local typed pattern round-trips losslessly on wire and matches named query encoding"
    (not sameTyped && stableTyped &&
     Equality.eqSExprBits slotTypedCase typedDecoded && Equality.eqSExprBits typedDecoded slotTypedCase &&
     Q.encodeExpression slotTypedCase == Q.encodeExpression namedTypedCase &&
     isInfixOf "SLocalLambda" (HostText.unpack (PreludeLiteral.sourceExpression slotTypedCase)) &&
     isInfixOf "SLocalAnnotatedPattern" (HostText.unpack (PreludeLiteral.sourceExpression slotTypedCase)))
  case names (Desugar.namedLocalFunction (signedCapture "a" outer)) of
    Just (a,b,"a",used) -> check "named signature projection keeps the enclosing binder" (a /= b && used == a)
    _ -> fail "signed local projection lost its type annotation or capture"
  case signedCapture "missing" inner of
    T.SLam _ _ _ -> pure ()
    _ -> fail "a nested signature admitted an unrelated type variable"
  case selected of
    T.SLam _ (T.Just _) _ -> pure ()
    _ -> fail "source parameter with a free type variable lost its type-scope boundary"
  case (validate (Constraint.directed (T.SArrow int (T.SArrow missing int)) (projected 0)),
        validate (Constraint.directed (T.SArrow int (T.SArrow missing int)) (named 0))) of
    (T.Left a,T.Left b) -> check "directed nested local annotation reports the named scope error"
      (a == b && a == "unbound annotation type variable: outside")
    _ -> fail "invalid directed lambda annotation escaped validation"
  let constant = R.fileApplication (R.fileLeaf (R.Constructor "Box")) (R.fileLeaf (R.IntLit 35))
      closed = R.indexedExpr (const "unused") (R.Lam outer T.Nothing
        (R.App (R.Local outer) constant))
      contextual = R.indexedExpr (const "unused") (R.Lam outer T.Nothing
        (R.fileApplication (R.fileLeaf R.CallStack) (R.Local outer)))
  case closed of
    T.SLocalLambda _ _ (T.SApp (T.SLocalUse _) (T.SApp (T.SConstructor "Box") (T.SIntLit 35))) ->
      check "the constructor inside a closed local is an observed datatype dependency"
        (D.constructorNames (D.observeExpression closed) == ["Box"] &&
         snd (Q.fileMemberDataRoots [("closed",T.Nothing,closed)]) == ["Box"])
    _ -> fail "slot-independent constructor application discarded the enclosing binder"
  case contextual of
    T.SLocalLambda (T.Binder binder _) _ (T.SApp (T.SVar "$MLF.Stack.callStack") (T.SLocalUse (T.Binder use _))) ->
      check "contextual access retains its surrounding binder"
        (V.toInt binder == 0 && V.toInt use == 0 && Classes.managedExpression contextual)
    _ -> fail "implicit call stack bypassed contextual lowering"
  letCold <- run True 0
  letWarm <- run True 0
  letChange <- run True 2
  check "same-spelling let uses only the binder selected by its slot"
    (letCold == (35,2,0) && letWarm == (35,0,2) && case letChange of { (11,1,1) -> True; _ -> False })
  cold <- run False 0
  warm <- run False 0
  changed <- run False 1
  check "IDs select the outer or inner argument and changing the use invalidates its query"
    (cold == (35,2,0) && warm == (35,0,2) && case changed of { (11,n,_) -> n >= 1; _ -> False })
  root <- makeAbsolute (directory ++ "/parsed")
  createDirectoryIfMissing True root
  let name path = fromString (root ++ "/" ++ path)
      source = "module Main where\nimport MLF.Primitive (Int, Bool(..))\ndata Parcel = Parcel Int\nbox = \\x -> Parcel x\nopen (Parcel x) = x\nclass Score a where { score :: a -> Int }\ninstance Score Int where { score x = pick x 9 }\npick = \\outer -> \\inner -> outer\nsecond = \\x -> \\x -> x\ntwice = \\f -> \\x -> f (f x)\npoly = let id = \\x -> x in id id\napplyScore = \\arg -> score arg\nsignedLetScore :: Int -> Int\nsignedLetScore = \\x -> let v = x in score v\nsignedMethodAlias :: Int -> Int\nsignedMethodAlias = \\x -> let method = score in method x\nletScore = \\arg -> let v = arg in score v\ntypedScore = \\(v :: Int) -> score v\nscoped :: forall a. a -> a\nscoped = \\(v :: a) -> v\nmain = if scoped (poly True) then open (box (poly (typedScore (letScore (applyScore (twice (\\v -> v) (pick (signedMethodAlias (signedLetScore 35)) (second 5 11)))))))) else 0\n"
      capture _ _ _ _ plan _ _ = plan
      bodyTag (T.SCallSite _ _ body) = bodyTag body
      bodyTag (T.SSignature body _) = bodyTag body
      bodyTag (T.SLocalLambda (T.Binder first _) _ (T.SLocalLambda (T.Binder second _) _ inner)) = case eraseSite inner of
        T.SLocalUse (T.Binder used _) -> Just (V.toInt first,V.toInt second,V.toInt used)
        _ -> Nothing
      bodyTag _ = Nothing
      eraseSite (T.SCallSite _ _ value) = eraseSite value
      eraseSite value = value
  parsed <- expect (Parser.parseModule (name "Main.emlf") source)
  plan <- expect (Crate.prepareFileCrate capture (Crate.CrateSpec "lexical-source" "Main" T.NoImplicitPrelude [] [] "" "") [] [parsed])
  let owners = [Artifact.definitionName "lexical-source" (Modules.Entity "Main" n Modules.Value) | n <- ["pick","second"]]
      roots = [r | (n,_,body) <- Source.planSourceInputs plan, n `elem` owners, Just r <- [bodyTag body]]
  check "parsed first and shadowing second keep the selected source slots"
    (length roots == 2 && all (\(a,b,_) -> a /= b) roots &&
     any (\(a,_,u) -> a == u) roots && any (\(_,b,u) -> b == u) roots)
  let openName = Artifact.definitionName "lexical-source" (Modules.Entity "Main" "applyScore" Modules.Value)
  case [eraseSite val | (n,_,val) <- Source.planSourceInputs plan,n == openName] of
    [val@(T.SLocalLambda (T.Binder slot _) _ expr)] -> case eraseSite expr of
      T.SApp f arg -> case (eraseSite f,eraseSite arg,D.valueOccurrences True False val) of
        (T.SGlobal decl _,T.SLocalUse (T.Binder used _),[T.DeclRef dependency _]) ->
          check "the local operand and the class method keep different reference domains"
            (V.toInt slot == V.toInt used && V.toInt decl == V.toInt dependency)
        _ -> fail "open application lost its global dependency or local operand"
      _ -> fail "open lambda body is not the expected application"
    _ -> fail "file resolution discarded the open lambda binder"
  let letName = Artifact.definitionName "lexical-source" (Modules.Entity "Main" "letScore" Modules.Value)
  case [eraseSite val | (n,_,val) <- Source.planSourceInputs plan,n == letName] of
    [val@(T.SLocalLambda (T.Binder outer _) _ nested)] -> case eraseSite nested of
      T.SLocalLet (T.Binder inner _) rhs body -> case (eraseSite rhs,eraseSite body) of
        (T.SLocalUse (T.Binder before _),T.SApp f arg) ->
          case (eraseSite f,eraseSite arg,D.valueOccurrences True False val) of
            (T.SGlobal decl _,T.SLocalUse (T.Binder after _),[T.DeclRef dependency _]) ->
              check "open let reads its old binder on the RHS, its new binder in the call, and its method by declaration"
                (V.toInt outer /= V.toInt inner && V.toInt before == V.toInt outer &&
                 V.toInt after == V.toInt inner && V.toInt decl == V.toInt dependency)
            _ -> fail "open let lost the method dependency or the shadowing use"
        _ -> fail "expected a lexical RHS and a method call in the let body"
      _ -> fail "open let binder missing from the parsed file plan"
    _ -> fail "enclosing binder missing from the open let"
  let aliasName = Artifact.definitionName "lexical-source" (Modules.Entity "Main" "signedMethodAlias" Modules.Value)
      unwrap (T.SSignature inner _) = unwrap inner
      unwrap (T.SCallSite _ _ inner) = unwrap inner
      unwrap term = term
  case [unwrap val | (n,_,val) <- Source.planSourceInputs plan,n == aliasName] of
    [T.SLocalLambda (T.Binder arg _) _ nested] -> case unwrap nested of
      T.SLocalLet (T.Binder bound _) rhs body -> case (unwrap rhs,unwrap body) of
        (T.SGlobal _ _,T.SApp f x) -> case (unwrap f,unwrap x) of
          (T.SLocalUse (T.Binder use _),T.SLocalUse (T.Binder operand _)) ->
            check "the method alias and its argument use their own lexical slots"
              (V.toInt bound /= V.toInt arg && V.toInt use == V.toInt bound && V.toInt operand == V.toInt arg)
          _ -> fail "the method alias application lost an operand slot"
        _ -> fail "the let RHS lost its method declaration"
      _ -> fail "the method alias lost its local binding"
    _ -> fail "expected the signed method alias function"
  let typedName = Artifact.definitionName "lexical-source" (Modules.Entity "Main" "typedScore" Modules.Value)
  case [eraseSite val | (n,_,val) <- Source.planSourceInputs plan,n == typedName] of
    [T.SLocalLambda (T.Binder slot _) (T.Just (T.SAnnotation [] (T.SCon "Int" []))) expr] -> case eraseSite expr of
      T.SApp function operand -> case (eraseSite function,eraseSite operand) of
        (T.SGlobal _ _,T.SLocalUse (T.Binder used _)) ->
          check "the annotated parameter and method operand carry the same local identity" (V.toInt slot == V.toInt used)
        _ -> fail "annotated parameter use lost its lexical identity"
      _ -> fail "expected the annotated parameter to feed a method call"
    _ -> fail "ground parameter annotation or binder missing from the parsed file plan"
  let scopedName = Artifact.definitionName "lexical-source" (Modules.Entity "Main" "scoped" Modules.Value)
  case [eraseSite val | (n,_,val) <- Source.planSourceInputs plan,n == scopedName] of
    [T.SLocalLambda (T.Binder slot _) (T.Just (T.SAnnotation [] (T.STVar _))) body] -> case eraseSite body of
      T.SLocalUse (T.Binder use _) -> check "a declaration-scoped parameter is read by slot" (V.toInt use == V.toInt slot)
      _ -> fail "declaration-scoped parameter use lost its slot"
    _ -> fail "parameter annotation depending on a quantified declaration lost its type scope"
  let poly = Artifact.definitionName "lexical-source" (Modules.Entity "Main" "poly" Modules.Value)
  case [eraseSite val | (n,_,val) <- Source.planSourceInputs plan,n == poly] of
    [T.SLocalLet (T.Binder i _) value continuation] -> case (eraseSite value,eraseSite continuation) of
      (T.SLocalLambda _ _ _,T.SApp f x) -> case (eraseSite f,eraseSite x) of
        (T.SLocalUse (T.Binder a _),T.SLocalUse (T.Binder b _)) ->
          check "both polymorphic uses resolve to the same let binder" (V.toInt a == V.toInt i && V.toInt b == V.toInt i)
        _ -> fail "polymorphic let operands lost their slots"
      _ -> fail "expected a polymorphic identity let"
    _ -> fail "parsed let was projected to a named definition"
  Host.v_writeFile (name "Main.emlf") source
  Host.v_writeFile (name "spec") (Separate.pack ["MLF-CRATE-1","lexical-source","Main","true",
    Separate.pack [Separate.pack ["Main",name "Main.emlf"]],Separate.pack [],name "cache",name "builtin"])
  let fileRun = do
        _ <- compileSpec (name "spec") (name "checked") >>= expect
        program <- linkFile (name "checked.mlfci") >>= expect
        (ds,_) <- expect (Runtime.prepare False program)
        value <- expect (Runtime.integer (Runtime.evaluate ds (Runtime.REnv M.empty) (X.erase program)))
        report <- Host.v_readFile (name "checked.queries") >>= expect . Json.parse
        pure (value,map (Json.bool . Json.get "cached") (Json.values (Json.get "groups" report)))
  (first,coldFile) <- fileRun
  (second,warmFile) <- fileRun
  check "parsed lexical query evaluates 35, then reuses every group" (first==35 && second==35 && not (null coldFile) && not (or coldFile) && and warmFile)
  let headFile = root ++ "/cache/query-graph-v3/CURRENT"
      changedField line = if line == "data Parcel = Parcel Int" then "data Parcel = Parcel Bool" else line
  headBefore <- Bytes.readFile headFile
  Host.v_writeFile (name "Main.emlf") (fromString (unlines (map changedField (lines (HostText.unpack source)))))
  edited <- compileSpec (name "spec") (name "checked")
  case edited of
    T.Left msg -> check "the checked file revalidates constructor field types"
      (all (`isInfixOf` HostText.unpack msg) ["Int","Bool"])
    _ -> fail "a checked result using the old constructor layout was admitted"
  headAfter <- Bytes.readFile headFile
  check "a rejected layout change preserves the published graph" (headBefore == headAfter)
  Host.v_writeFile (name "Main.emlf") source
  (restored,reused) <- fileRun
  check "restoring the checked layout reuses the complete graph" (restored == 35 && and reused)
  let editedCall line = if line == "applyScore = \\arg -> score arg" then "applyScore :: Int -> Int\napplyScore = \\arg -> score False" else line
  Host.v_writeFile (name "Main.emlf") (fromString (unlines (map editedCall (lines (HostText.unpack source)))))
  badCall <- compileSpec (name "spec") (name "checked")
  case badCall of
    T.Left msg -> check "an open lambda checks the applied declaration's instance at its definition"
      (all (`isInfixOf` HostText.unpack msg) ["no instance","Bool"])
    _ -> fail "a Bool dictionary was accepted for the Int-only instance"
  afterBadCall <- Bytes.readFile headFile
  check "failed evidence selection preserves the last valid graph" (headAfter == afterBadCall)
  -- The case matrix gives its overloaded scrutinee a generated binding.
  -- The as-pattern reads that binding through its own lexical slot.
  writeFile (root ++ "/Main.emlf") (unlines
        [ "module Main where"
        , "import MLF.Primitive (Int)"
        , "data Parcel = Parcel Int"
        , "class Wrap a where { wrap :: a -> Parcel }"
        , "instance Wrap Int where { wrap x = Parcel x }"
        , "open (Parcel n) = n"
        , "choose :: Int -> Int"
        , "choose = \\x -> case wrap x of { p@(Parcel _) -> open p }"
        , "main = choose 35"
        ])
  (aliasValue,_) <- fileRun
  (aliasWarm,aliasHits) <- fileRun
  check "an indexed pattern alias instantiates its scrutinee evidence"
    (aliasValue == 35 && aliasWarm == 35 && and aliasHits)
  let writeProbe outer inner used = writeFile (root ++ "/Main.emlf") (unlines
        [ "module Main where"
        , "import MLF.Primitive (Int, addInt)"
        , "class Score a where { score :: a -> Int }"
        , "instance Score Int where { score n = n }"
        , "probe = \\step -> \\" ++ outer ++ " -> let " ++ inner ++ " = step " ++ outer ++ " in score " ++ used
        , "main = probe (\\n -> addInt n 24) (11 :: Int)"
        ])
      probe outer inner used = do
        writeProbe outer inner used
        (value,hits) <- fileRun
        pure (value,length (filter not hits))
  (initial,_) <- probe "a" "x" "x"
  both <- probe "b" "y" "y"
  inner <- probe "b" "z" "z"
  capture <- probe "b" "z" "b"
  replay <- probe "b" "z" "b"
  check "renamed local call sites reuse all groups and rebinding invalidates probe and main"
    (initial == 35 && [both,inner,capture,replay] == [(35,0),(35,0),(11,2),(11,0)])
  published <- Bytes.readFile headFile
  writeProbe "y" "z" "missingCurrent"
  invalid <- compileSpec (name "spec") (name "checked")
  case invalid of
    T.Left msg -> check "an unbound use reports the current source spelling"
      ("name is not in scope: missingCurrent" `isInfixOf` HostText.unpack msg)
    _ -> fail "an unbound use reused the previous checked group"
  retained <- Bytes.readFile headFile
  check "the failed edit preserves the last valid graph" (retained == published)
  putStrLn "PASS typed file query with shadowed spelling, distinct use IDs and warm reuse"

-- Read the resolver output before any spelling projection. Every use in
-- this closed expression has an independently identifiable defining binder.
resolvedLexicalIdentities = do
  let var = T.SVar
      lam x = T.SLam x T.Nothing
      app = T.SApp
      pattern = T.SAsPattern "pair" (T.SDefaultPattern (T.Just "x"))
      term = lam "x" (T.SLet "x" (var "x") (T.SLetRec
        [("f",T.InferRecursive,lam "x" (app (var "g") (var "x"))),
         ("g",T.InferRecursive,T.SCase (var "x") [T.SAlternative pattern
             (app (app (var "f") (var "pair")) (var "x"))])]
        (app (var "f") (var "x"))))
      names = Modules.resolveNames (Modules.Names M.empty)
      slot (T.Binder i _) = V.toInt i
      shape (R.Lam outer _ (R.Let inner (R.Local outerUse) (R.LetRec
        [(f,_,R.Lam arg _ (R.App (R.Local gUse) (R.Local argUse))),
         (g,_,R.Case (R.Local innerUse) [(R.AsPattern alias (R.DefaultPattern (T.Just field)),
             R.App (R.App (R.Local fUse) (R.Local aliasUse)) (R.Local fieldUse))])]
        (R.App (R.Local fEnd) (R.Local innerEnd))))) = do
          let ids = map slot [outer,inner,f,g,arg,alias,field]
          check "one fresh lexical slot per binder, including shadowing" (length (nub ids) == 7)
          check "lexical references keep their defining slots across application and pattern boundaries"
            (map slot [outerUse,gUse,argUse,innerUse,fUse,aliasUse,fieldUse,fEnd,innerEnd] ==
             map slot [outer,g,arg,inner,f,alias,field,f,inner])
      shape _ = fail "lexical identity was lost or packed into a named expression"
  forM_ [Modules.resolveExpr, Modules.resolveFileExpr] $ \resolve ->
    expect (resolve names Modules.emptyInterface term) >>= shape
  putStrLn "PASS lexical slots in both ordinary and file resolution"

-- Hold call-site metadata fixed while renaming lexical binders, including
-- the mutually recursive references and the binder inside the as-pattern.
packedLexicalKeys = do
  let tree apply leaf site (outer,step,again,whole,field) readName =
        let add = fixtureBinder 0 "add"
            combine = fixtureBinder 1 "combine"
            outside = fixtureBinder 2 outer
            recStep = fixtureBinder 3 step
            recAgain = fixtureBinder 4 again
            scrutinee = fixtureBinder 5 "box"
            alias = fixtureBinder 6 whole
            inside = fixtureBinder 7 field
            otherArg = fixtureBinder 8 "box"
            local = leaf . R.Local
            lam n = R.Lam n T.Nothing
            branch = R.AsPattern alias (R.ConstructorPattern "Box" [T.Just inside])
            readBinder = if readName == field then inside else outside
            sumFields = site "add" (T.SourceSpan "p" "Main" "Main.hs" 2 5 2 8)
                          (apply (local add) (local inside) (local readBinder))
            next = R.App (local recAgain) (local alias)
            rhs = lam scrutinee (R.Case (local scrutinee)
                    [(branch, apply (local add) sumFields next)])
            other = lam otherArg (R.App (local recStep)
                      (apply (local combine) (local otherArg) (R.Global (V.fromInt 12))))
        in lam add (lam combine (lam outside (R.LetRec
             [(recStep,T.InferRecursive,rhs),(recAgain,T.InferRecursive,other)] (local recAgain))))
      a = ("x","f","g","w","x")
      b = ("p","r","s","u","v")
      plain f x y = R.App (R.App f x) y
      original = tree plain id R.CallSite a "x"
      packed = tree R.fileApplicationPair R.fileLeaf R.fileCallSite a "x"
      renamed = tree R.fileApplicationPair R.fileLeaf R.fileCallSite b "v"
      captured = tree R.fileApplicationPair R.fileLeaf R.fileCallSite b "p"
      hint i = fromString ("global:" ++ show (V.toInt i))
      member rhs = ("owner",T.Nothing,R.indexedExpr hint rhs)
      key rhs = Q.encodeMember (Q.canonicalMember (member rhs))
  check "packing preserved projections and the adjacent declaration edge"
    (map V.toInt (R.references packed) == [12] &&
     Q.encodeMember (member packed) == Q.encodeMember (member original) &&
     Q.encodeExpression (R.namedExpr hint packed) == Q.encodeExpression (R.namedExpr hint original))
  check "packed recursive and as-pattern binders retain alpha-equivalent keys"
    (key original == key renamed && key renamed /= key captured)
  putStrLn "PASS packed lexical applications, adjacent global, recursive and as-pattern alpha keys"

-- A string pattern introduces two method dependencies. Its neighbours in the
-- equation and its enclosing case expression still have lexical binders.
parsedStringPatternSlots directory = do
  root <- makeAbsolute directory
  createDirectoryIfMissing True root
  let file = root ++ "/Main.hs"
      identity = "string-pattern-slots"
      sources = [("Main",fromString file)]
      spec = Crate.CrateSpec identity "Main" T.NoImplicitPrelude sources ["builtin.mlfci"] (fromString root) ""
      Builtin.RawPrelude _ _ builtin _ _ _ _ _ _ _ _ _ = Literal.builtin
      strip (T.SCallSite _ _ v) = strip v
      strip (T.SSignature v _) = strip v
      strip v = v
      owner n = Artifact.definitionName identity (Modules.Entity "Main" n Modules.Value)
  writeFile file (unlines
    [ "-- mlf:syntax shared-haskell-v1"
    , "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures,"
    , "             FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}"
    , "module Main where { import MLF.Primitive; data Box = Box Int;"
    , "  probe (Box x) \"key\" = x; probe _ _ = 19;"
    , "  choose :: Int -> String -> Int;"
    , "  choose = \\outer -> \\key -> case key of { \"ok\" -> outer; _ -> 19 };"
    , "  dispatch :: [String] -> Int -> Int;"
    , "  dispatch xs other = case xs of { (:) \"key\" _ -> other; _ -> 19 };"
    , "  main = choose (probe (Box 6) (\"key\" :: String)) (\"ok\" :: String) }" ])
  parsed <- Crate.loadSourcesInPackage identity sources >>= expect
  plan <- expect (Crate.prepareFileCrate (\_ _ _ _ p _ _ -> p) spec [("builtin.mlfci",builtin)] parsed)
  let bodies name = [strip rhs | (n,_,rhs) <- Source.planSourceInputs plan, n == owner name]
  (equal,convert) <- case bodies "probe" of
    [T.SEquations (([T.SLocalConstructorPattern _ [T.Just (T.Binder field _)],
                     T.SIndexedStringPattern _ (T.DeclRef e _) (T.DeclRef f _)],rhs):_)]
      | T.SLocalUse (T.Binder used _) <- strip rhs, V.toInt field == V.toInt used, V.toInt e /= V.toInt f -> pure (V.toInt e,V.toInt f)
    _ -> fail "string equation lost its constructor field, field occurrence or method references"
  case bodies "choose" of
    [T.SLocalLambda (T.Binder outer _) _ rest]
      | T.SLocalLambda (T.Binder key _) _ body <- strip rest
      , T.SCase subject (T.SAlternative (T.SIndexedStringPattern _ (T.DeclRef e _) (T.DeclRef f _)) rhs:_) <- strip body
      , T.SLocalUse (T.Binder scrutinee _) <- strip subject
      , T.SLocalUse (T.Binder value _) <- strip rhs ->
          check "string case uses the subject and enclosing binder in their own slots and reads the same two methods"
            (V.toInt outer /= V.toInt key && map V.toInt [scrutinee,value] == map V.toInt [key,outer]
             && (V.toInt e,V.toInt f) == (equal,convert))
    _ -> fail "string case lost its enclosing binders or method references"

  env <- expect (Datatypes.validateDeclarations (Source.planData plan))
  let int = T.SCon "Int" []
      signature = T.SAnnotation [] (T.SArrow (T.SCon "[]" [T.SCon "String" []]) (T.SArrow int int))
      dispatch = Surface.groundDispatchBody env signature
  case bodies "dispatch" of
    [parsedBody] -> do
      _ <- expect (dispatch parsedBody)
      let branchesOf value = case strip value of
            T.SLocalLambda _ _ body -> branchesOf body
            T.SEquations [(_,body)] -> branchesOf body
            T.SCase _ branches -> pure branches
            _ -> fail "missing parsed string-list dispatch"
      branches <- branchesOf parsedBody
      let bind i = fixtureBinder i "argument"
          value i = T.SCase (T.SLocalUse (fixtureBinder i "wrong")) branches
          row i = T.SEquations [([T.SLocalVariablePattern (bind 4),T.SLocalVariablePattern (bind 7)],value i)]
      _ <- expect (dispatch (row 4))
      case dispatch (row 7) of
        T.Left message -> check "same-hint integer argument cannot select string-list dispatch"
          (HostText.unpack message == "no grounded string dispatch")
        T.Right _ -> fail "typed dispatch accepted the integer slot"
    _ -> fail "missing signed string-list function"

  -- Matrix lowering binds constructor fields by generated names before
  -- installing the source alias. Even an empty class context has a demand
  -- node, which affects the names of subsequent dictionary parameters.
  let field = T.SVar "matchValue"
      binder = fixtureBinder 0 "x"
      supply alias = Fresh.runFreshState (do
        _ <- Classes.planQualified T.Nothing (D.NamedScopes M.empty) (T.DataEnv M.empty M.empty M.empty)
          M.empty 0 (Classes.QualifiedEnv M.empty (const T.Nothing)) (Classes.NamedEvidence [])
          (T.SCase (T.SConstructor "Box") [T.SAlternative (T.SConstructorPattern "Box" [T.Just "matchValue"]) alias])
        Fresh.freshName "wantedDictionary") 0 (Fresh.reservedNames [])
  (named,_,_) <- expect (supply (T.SLet "x" field (T.SVar "x")))
  (indexed,_,_) <- expect (supply (T.SLocalLet binder field (T.SLocalUse binder)))
  check "a resolved pattern alias preserves the next generated dictionary name" (named == indexed)

parsedLexicalKeys directory = do
  shared <- makeSharedSpecCompiler (directory ++ "/shared-builtin")
  parsedLexicalKeysWith shared directory

parsedLexicalKeysWith (compileSpec, linkFile) directory = do
  root <- makeAbsolute directory
  createDirectoryIfMissing True root
  let path name = root ++ "/" ++ name
      identity = "parsed-lexical"
      spec = fromString (path "spec")
      prefix = fromString (path "checked")
      owner = Artifact.definitionName identity (Modules.Entity "Main" "score" Modules.Value)
      source field spare = unlines
        [ "-- mlf:syntax shared-haskell-v1"
        , "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,"
        , "             KindSignatures, FlexibleContexts, FlexibleInstances,"
        , "             MultiParamTypeClasses, OverloadedStrings #-}"
        , "module Main (main) where {"
        , "import MLF.Primitive;"
        , "data Box = Box Int;"
        , "left = 7;"
        , "next a b = subInt a b;"
        , "score f box = let {"
        , "  loop wrap = case wrap of { hold@(Box " ++ field ++ ") ->"
        , "    (\\next " ++ spare ++ " -> f (next left left) (rest hold)) f 0 };"
        , "  rest (Box n) = if eqInt n 0 then left else loop (Box 0)"
        , "} in f (loop box) (next left left);"
        , "main = score addInt (Box 3)"
        , "}"
        ]
      run field spare expected = do
        writeFile (path "Main.hs") (source field spare)
        _ <- compileSpec spec prefix >>= expect
        term <- linkFile (fromString (path "checked.mlfci")) >>= expect
        (datatypes, _) <- expect (Runtime.prepare False term)
        n <- expect (Runtime.integer (Runtime.evaluate datatypes (Runtime.REnv M.empty) (X.erase term)))
        check ("score expected " ++ show expected ++ ", evaluated " ++ show n) (n == expected)
        report <- Host.v_readFile (fromString (path "checked.queries")) >>= expect . Json.parse
        case [row | row <- Json.values (Json.get "groups" report), Json.getStrings "members" row == [owner]] of
          [row] -> do
            let key = Json.text (Json.get "query_key" row)
                cached = Json.bool (Json.get "cached" row)
            putStrLn (unwords ["score", field, spare, show n, HostText.unpack key, "cached=" ++ show cached])
            pure (key,cached)
          _ -> fail "missing score query in compiler report"
  Host.v_writeFile spec (Separate.pack ["MLF-CRATE-1",identity,"Main","true",
    Separate.pack [Separate.pack ["Main",fromString (path "Main.hs")]],Separate.pack [],
    fromString (path "cache"),fromString (path "builtin")])
  -- Equal-width edits preserve all source positions. Renaming the unused
  -- lambda parameter also preserves occurrence labels, which carry diagnostics.
  -- With the field in scope loop 0 = 7 and loop 3 = 6 + 7. Reading
  -- top-level left instead makes loop 0 = 14 + 7 and loop 3 = 14 + 21.
  (cold,False) <- run "left" "spare" 13
  (alpha,True) <- run "left" "fresh" 13
  (capture,False) <- run "item" "fresh" 35
  (warm,True) <- run "item" "fresh" 35
  check "file query key distinguishes the field from the outer declaration"
    (cold == alpha && alpha /= capture && capture == warm)
  putStrLn "PASS parsed recursive let, as-pattern and lambda shadowing, checked query keys and warm reuse"

-- Run a resolver-issued Global through the source query driver. The external
-- and local are deliberately given the same display spelling. Reassign both
-- slots, rename a lambda binder, then switch the Global to the local entity.
queryDefinitions directory = do
  createDirectoryIfMissing True directory
  let config = "query-declaration-fixture"
      ambient = M.fromDistinctAscList [("externalX", T.SCon "Int" [])]
      external = Separate.UnitInterface "external" [] [] [] [] [] [("externalX",T.XCon "Int" [])] "metadata"
      program offset readExternal binder = do
        let entries = (if offset then [("other","otherUnused",False)] else []) ++
                [("x","externalX",False),("x","packageX",False),("consumer","consumer",False)]
            symbols = D.symbolsWithKeys entries
            i = V.fromInt (if offset then 1 else 0)
            local = V.fromInt (V.toInt i + 1)
            owner = V.fromInt (V.toInt local + 1)
            source = D.BoundValues symbols [D.Bound local T.Nothing (R.IntLit 4),
                        D.Bound owner T.Nothing (R.Lam (fixtureBinder 0 binder) T.Nothing (R.Global (if readExternal then i else local)))]
            visibility = D.indexedScopes symbols [(local,IS.empty),(owner,IS.empty)]
        (maybePlan,_) <- expect (Source.prepareResolvedSourcePlan source ambient [] [] [] [] visibility [])
        plan <- case maybePlan of T.Just p -> pure p; _ -> fail "resolved fixture unexpectedly lowered"
        -- Protect the import exactly as a checked interface would.
        result <- CG.compile False config "fixed-config-for-slot-reassignment" (fromString directory) [external] (M.fromDistinctAscList [("externalX",False)]) plan
        state <- expect result
        let (fragments,report,_,session) = CG.result state
        _ <- G.publish session >>= expect
        let owners = [(X.nameHint n, map (X.nameHint . fst) (Open.parameters fragment)) |
                      (_,fragment) <- fragments, (n,_) <- Open.bindings fragment]
        (pooled,standalone,_) <- Q.compileParsedSourceGroups config (fromString (directory ++ "/parsed"))
          [external] (M.fromDistinctAscList [("externalX",False)]) plan >>= expect
        check "standalone parsed query tracks the same edited group" (Q.inferredCount standalone == Q.inferredCount report)
        (ordinary,nonPooled,_) <- Q.compileSourceGroups config (fromString (directory ++ "/ordinary"))
          [external] (M.fromDistinctAscList [("externalX",False)]) plan >>= expect
        check "non-pooled query retains resolved import identity and reuse"
          (Q.inferredCount nonPooled == Q.inferredCount standalone &&
           map (Pretty.prettyTerm . Separate.objectTerm) ordinary ==
           map (Pretty.prettyTerm . Separate.objectTerm) pooled)
        pure (lookup "consumer" owners, Q.inferredCount report)
  (initial,inferred) <- program False True "u"
  check "external Global selects the external slot" (initial == Just ["externalX"] && inferred == 2)
  (shifted,misses) <- program True True "v"
  check "slot drift and local alpha edit preserve prepared inputs" (shifted == initial && misses == 0)
  (changed,dirty) <- program True False "v"
  check "rebinding the same spelling changes the selected slot" (changed == Just ["packageX"] && dirty == 1)
  putStrLn "PASS resolved Global, external/local collision, slot drift, local alpha and red/green reuse"

-- The dictionary has a reference to a declaration. One spelling names both
-- an inactive import and a local, and the local conservatively sees the
-- dictionary. Only a reference to the local closes the cycle.
generatedEdges = do
  let base = D.symbols [("method",True),("member",False),("importedSelector",False)]
      [method,member,imported] = V.indices (D.symbolNodes base)
      source = D.checkedSourceEdges (D.BoundValues base [D.Bound member T.Nothing (R.Global method)])
      inventory target = D.generatedTable base [member] [] [] (M.singleton "method" (target,["C"]))
      retain target candidates = D.preservesSourceEdges source (inventory target) (const candidates)
  check "inactive imported selectors and candidates preserve the source partition"
    (retain "importedSelector" [imported])
  check "changing a method read or candidate to the local member adds a cycle"
    (not (retain "member" []) && not (retain "importedSelector" [member]))
  let table = D.symbolsWithKeys [("duplicate","Import/duplicate",False),("duplicate","Local/duplicate",False)]
      [imported,local] = V.indices (D.symbolNodes table)
      generation = D.generatedTable table [local] ["dict"] [] M.empty
      [dictionary] = D.generatedSlots generation
      edges = D.checkedSourceEdges (D.BoundValues table [D.Bound local T.Nothing (R.IntLit 1)])
      plan body = D.resolvedSupportGroups edges generation [("dict",T.Nothing,body)] (const [dictionary])
      cycleWith body = do
        (_,groups) <- expect (plan body)
        pure (any (\group -> all (\i -> V.toInt i `elem` map (V.toInt . fst) group) [local,dictionary]) groups)
  absent <- cycleWith (T.SGlobal imported "duplicate")
  present <- cycleWith (T.SGlobal local "unrelated display")
  shadow <- cycleWith (T.SLam "duplicate" T.Nothing (T.SVar "duplicate"))
  check "only the selected global closes the generated cycle" (not absent && present && not shadow)
  case plan (T.SGlobal (V.fromInt 10) "duplicate") of
    T.Left reason -> check "invalid generated reference reports its domain error" (reason == "declaration slot out of bounds")
    _ -> fail "invalid generated declaration reference admitted"

-- Source selection must not inspect the separate lowering recipe. Only
-- demanding that recipe reads the managed calling conventions in this fixture.
inventoryContinuation = do
  let input = Source.NamedInput []
      (body,graph) = Source.sourcePlanParts input
      prepare conventions = do
        surface <- body
        Source.sourcePlanFromBody conventions surface graph M.empty [] [] [] [] (D.NamedScopes M.empty) []
  (route,_) <- expect (prepare (M.singleton "unused" (error "source route forced whole-crate lowering")))
  case route of
    Source.SourceRoute plan -> check "empty source plan has no groups" (null (Source.planGroups plan))
    _ -> fail "unmanaged source was rerouted"
  (_,managed) <- expect (prepare (M.singleton "external" ["MLFHasCallStack"]))
  declarations <- expect managed
  check "imported managed convention reaches whole-class lowering"
    (M.toList (Inference.loweredNames declarations) == [("MLFStackEvidence","MLFHasCallStack")])

namedMixedRequests = do
  let int = T.SCon "Int" []
      layout = T.SClassDecl "C" [("a",T.Star)] [] [("method",T.STVar "a")]
      scopes = M.singleton "root" IS.empty
      qualified = T.SQualified [T.SPredicate "C" [int]] int
      checkError label message result = case result of
        T.Left actual -> check label (actual == message)
        _ -> fail label
  forM_ [T.Nothing,T.Just (T.SAnnotation [] int),T.Just (T.SAnnotation [] qualified)] $ \header -> do
    maybePlan <- expect (Source.prepareSourcePlan M.empty [] [layout] [] scopes [] [("root",header,T.SIntLit 4)])
    plan <- case maybePlan of
      T.Just source -> expect (Source.initializeProtection source M.empty)
      _ -> fail "expected separate named source and selector groups"
    support <- case Source.planSupports plan of { [(name,_,_)] -> pure name; _ -> fail "unexpected selector count" }
    let names = ["root",support]
        request contracts selected = Source.prepareGroupOwned (Source.prepareOwnedSourceContext plan contracts) plan contracts selected
    checkError "named group cannot borrow indexed mixed eligibility" "mixed support/source SCC requires indexed planner ownership" (request M.empty names)
    checkError "group ownership error precedes mixed eligibility" "source SCC ownership mismatch" (request M.empty (names ++ ["missing"]))
    let prior = M.singleton "root" (Source.SourceContract (T.XCon "Int" []) [] False)
    checkError "predecessor error precedes mixed eligibility" "source SCC imports its own checked predecessor" (request prior names)

evaluateMixed decls contracts fragments entry = do
  let layouts = M.fromList P.compareString [(Datatypes.datatypeName d,Artifact.datatypePart d) | d <- decls]
      link state (group,fragment,owners) = do
        parameters <- mapM (expect . Source.requireDecl (Source.checkedScope contracts) . X.nameHint . fst) (Open.parameters fragment)
        expect (Artifact.linkOpenFragment layouts state (Artifact.IndexedFragment group fragment parameters owners))
  (_,linked) <- foldM link (IM.empty,Artifact.FragmentState 0 M.empty [] [] Set.empty) fragments
  let function = fst (M.get P.compareString entry (Artifact.fragmentBindings linked))
  program <- expect (Artifact.finishLinkedState linked (T.XApp (T.XVarTerm function) (T.XIntTerm 2)))
  let term = Checked.term program
  (datatypes,_) <- expect (Runtime.prepare False term)
  expect (Runtime.integer (Runtime.evaluate datatypes (Runtime.REnv M.empty) (X.erase term)))

mixedInference directory = do
  let int = T.SCon "Int" []
      fn = T.SArrow int int
      table = D.symbols [("method",True),("f",False),("independent",False),("g",False)]
      f = V.fromInt 1
      method = V.fromInt 0
      x = fixtureBinder 0 "x"
      independent = V.fromInt 2
      g = V.fromInt 3
      forward = D.Bound g (T.Just (T.SAnnotation [] fn)) (R.Lam x T.Nothing (R.App (R.Global f) (R.Local x)))
      makeSource literal annotation = D.BoundValues table [forward,D.Bound independent T.Nothing (R.IntLit literal), D.Bound f annotation
                 (R.Equations [([R.DefaultPattern (T.Just x)],R.App (R.Global method) (R.Local x))])]
      source = makeSource 73 (T.Just (T.SAnnotation [] fn))
      layout = T.SClassDecl "C" [("a",T.Star)] [] [("method",T.SArrow (T.STVar "a") int)]
      instanceWith base = ("dictC",T.SInstanceDecl [] [] "C" [int]
               [("method",T.SLam "x" T.Nothing (T.SCase (T.SVar "x") [
                  T.SAlternative (T.SIntPattern 0) base,
                  T.SAlternative (T.SDefaultPattern T.Nothing) (T.SApp (T.SGlobal g "g") (T.SIntLit 0))]))])
      inst = instanceWith (T.SIntLit 35)
      visible = IS.fromList [0]
      scopes = D.indexedScopes table [(f,visible),(g,IS.empty),(independent,IS.empty)]
  let overlapping = [inst,("secondDict",snd inst)]
  case Source.sourcePlanWith (Source.ResolvedInput source) M.empty [] [layout]
         overlapping overlapping scopes [visible,visible] of
    T.Left reason -> check "overlap is rejected before group planning" (reason == "overlapping instances for C")
    _ -> fail "accepted overlapping instances"
  case Source.sourcePlanWith (Source.ResolvedInput source) M.empty [] [layout,layout]
         overlapping overlapping scopes [visible] of
    T.Left reason -> check "positional mask error precedes class and instance errors" (reason == "module instance scope count mismatch")
    _ -> fail "accepted wrong number of instance masks"
  let beforeClosure = ("dictC",T.SInstanceDecl [] [] "C" [int]
                        [("method",error "whole-class lowering used the unclosed method")])
  let sourcePlan users = Source.sourcePlanWith (Source.ResolvedInput users) M.empty [] [layout] [inst] [inst] scopes [visible]
      requireSource route = case route of
        Source.SourceRoute value -> pure value
        _ -> fail "signed mixed group did not enter common source inference"
      compile plan = CG.compileFile True "mixed" "stable-mixed-config" (fromString (directory ++ "/source")) [] M.empty plan >>= expect
  (route,lowered) <- expect (sourcePlan source)
  plan <- requireSource route
  initialized <- expect (Source.initializeProtection plan M.empty)
  case Source.prepareGroup initialized M.empty ["f","g","dictC"] of
    T.Left message -> check "matching names alone cannot issue an indexed group" (message == "mixed support/source SCC requires indexed planner ownership")
    _ -> fail "accepted a manually selected mixed group on an indexed plan"
  sourceCold <- compile plan
  let (sourceFragments,sourceReport,contracts,sourceSession) = CG.checkedResult sourceCold
  fContract <- expect (Source.checkedBinding contracts f)
  independentContract <- expect (Source.checkedBinding contracts independent)
  check "mixed member keeps its signed contract and conservative protection"
    (XT.alphaEq (Source.contractType fContract) (T.XArrow (T.XCon "Int" []) (T.XCon "Int" [])) &&
     Source.contractProtected fContract && null (Source.contractClasses fContract))
  check "independent source retains its inferred contract" (not (Source.contractProtected independentContract))
  actual <- evaluateMixed (Source.planData plan) contracts sourceFragments "f"
  check "recursive call through its own instance returns 35" (actual == 35)
  _ <- G.publish sourceSession >>= expect
  sourceWarm <- compile plan
  let (_,warmSource,_,_) = CG.checkedResult sourceWarm
  check "warm mixed source groups retain exact checked contracts"
    (Q.inferredCount warmSource == 0 && Q.reusedCount warmSource == Q.inferredCount sourceReport)
  (edited,_) <- expect (sourcePlan (makeSource 74 (T.Just (T.SAnnotation [] fn))))
  changed <- requireSource edited >>= compile
  let (_,changedReport,_,_) = CG.checkedResult changed
  check "an independent edit reuses the recursive group"
    (Q.inferredCount changedReport == 1 && Q.reusedCount changedReport == Q.inferredCount sourceReport - 1)
  let bad = instanceWith (T.SBoolLit True)
      headFile = directory ++ "/source/query-graph-v3/CURRENT"
  previousHead <- Bytes.readFile headFile
  (invalid,badRecipe) <- expect (Source.sourcePlanWith (Source.ResolvedInput source) M.empty [] [layout] [bad] [bad] scopes [visible])
  invalidPlan <- requireSource invalid
  failed <- CG.compileFile True "mixed" "stable-mixed-config" (fromString (directory ++ "/source")) [] M.empty invalidPlan
  badDeclarations <- expect badRecipe
  loweredFailure <- CG.compileLoweredIn badDeclarations True "mixed" "stable-mixed-config" (fromString (directory ++ "/bad")) []
  case (failed,loweredFailure) of
    (T.Left actual,T.Left previous) -> check "bad method retains its typechecking diagnostic"
      (actual == previous && "mismatch" `isInfixOf` HostText.unpack actual)
    _ -> fail "accepted Bool in the Int-valued recursive instance"
  afterFailure <- Bytes.readFile headFile
  check "failed mixed inference retains the previous published generation" (afterFailure == previousHead)
  -- Construct the existential annotation directly in the resolved fixture.
  -- The calling convention is inferred even when the signature is present.
  let existential = T.Just (T.SAnnotation ["w"] (T.SArrow (T.STVar "w") int))
  forM_ [(T.Nothing,"/unsigned"),(existential,"/existential")] $ \(annotation,flavor) -> do
    let inferred = makeSource 73 annotation
        inferredRun mask instanceDecl = Source.sourcePlanWith (Source.ResolvedInput inferred) M.empty [] [layout]
          [instanceDecl] [instanceDecl] (D.indexedScopes table [(f,visible),(g,mask),(independent,IS.empty)]) [visible]
        runInferred path plan = CG.compileFile True "inferred" "mixed-control" (fromString (directory ++ flavor ++ path)) [] M.empty plan
        runLowered path ds = CG.compileLoweredIn ds True "inferred" "mixed-control" (fromString (directory ++ flavor ++ path)) []
    (inferredChoice,inferredRecipe) <- expect (inferredRun visible inst)
    inferredPlan <- requireSource inferredChoice
    ds <- expect inferredRecipe
    inferredCold <- runInferred "/inferred" inferredPlan >>= expect
    oldCold <- runLowered "/inferred-old" ds >>= expect
    let (newFs,newReport,newCs,newSession) = CG.checkedResult inferredCold
        (oldFs,_,oldCs,_) = CG.checkedResult oldCold
        membersOf = map (\(_,_,ids) -> map V.toInt ids)
    newF <- expect (Source.checkedBinding newCs f)
    oldF <- expect (Source.checkedBinding oldCs f)
    newG <- expect (Source.checkedBinding newCs g)
    oldG <- expect (Source.checkedBinding oldCs g)
    check "an inferred class parameter has the same checked type and conservative protection"
      (XT.alphaEq (Source.contractType newF) (Source.contractType oldF) &&
       Source.contractClasses newF == ["C"] && Source.contractProtected newF && Source.contractProtected oldF &&
       Source.contractProtected newG && Source.contractProtected oldG)
    check "actual evidence splits the inferred owner from its dictionary"
      ([V.toInt f] `elem` membersOf newFs && all (\ids -> ids `elem` membersOf oldFs) (membersOf newFs) &&
       length newFs == length oldFs)
    forM_ [(newCs,newFs),(oldCs,oldFs)] $ \(cs,fs) -> do
      value <- evaluateMixed (Inference.loweredData ds) cs fs "g"
      check "inferred method uses the recursive instance" (value == 35)
    _ <- G.publish newSession >>= expect
    warmInferred <- runInferred "/inferred" inferredPlan >>= expect
    let (_,newWarm,_,_) = CG.checkedResult warmInferred
    check "refined groups all reuse" (Q.inferredCount newWarm == 0 && Q.reusedCount newWarm == Q.inferredCount newReport)
    let missing = "Resolution: no instance or given constraint for Dict_C Int; ambiguous uses need a type annotation"
        mismatch = "Inference: type constructor mismatch: Int versus Bool"
        inferredHead = directory ++ flavor ++ "/inferred/query-graph-v3/CURRENT"
    committed <- Bytes.readFile inferredHead
    forM_ [(visible,bad,mismatch),(IS.empty,inst,missing),(IS.empty,bad,missing)] $ \(mask,definition,first) -> do
      (choice,recipe) <- expect (inferredRun mask definition)
      probed <- requireSource choice >>= runInferred "/inferred"
      previous <- expect recipe >>= runLowered "/inferred-old-error"
      case (probed,previous) of
        (T.Left actualError,T.Left previousError) -> check "inferred group preserves the first solver diagnostic"
          (actualError == first && previousError == first)
        _ -> fail "invalid inferred instance passed checking"
      Bytes.readFile inferredHead >>= check "failed inferred group never publishes" . (== committed)
    putStrLn ("PASS " ++ flavor ++ " source peer, checked dictionary arity, protected contracts, warm reuse and three first-error controls")
  let a = T.STVar "a"
      qualified = makeSource 73 (T.Just (T.SAnnotation [] (T.SForall T.Flexible "a" T.SBottom
                      (T.SQualified [T.SPredicate "C" [a]] (T.SArrow a int)))))
      maskForG allowed = D.indexedScopes table [(f,visible),(g,allowed),(independent,IS.empty)]
      qualifiedRecipe allowed = do
        (choice,_) <- expect (Source.sourcePlanWith (Source.ResolvedInput qualified)
          M.empty [] [layout] [inst] [inst] (maskForG allowed) [visible])
        requireSource choice
      compileQualified name plan = CG.compileFile True "mixed" "stable-mixed-config" (fromString (directory ++ name)) [] M.empty plan
  qualifiedPlan <- qualifiedRecipe visible
  qualifiedResult <- compileQualified "/qualified" qualifiedPlan >>= expect
  let (qualifiedFs,_,qualifiedContracts,_) = CG.checkedResult qualifiedResult
  qualifiedF <- expect (Source.checkedBinding qualifiedContracts f)
  case Source.contractType qualifiedF of
    T.XForall var T.XBot (T.XArrow (T.XCon "Dict_C" [T.XVar dictVar]) (T.XArrow (T.XVar argVar) (T.XCon "Int" []))) ->
      check "qualified peer takes one dictionary at its quantified argument" (XT.equalTyVar var dictVar && XT.equalTyVar var argVar)
    _ -> fail "qualified peer has an incorrect checked dictionary prefix"
  qualifiedValue <- evaluateMixed (Source.planData qualifiedPlan) qualifiedContracts qualifiedFs "g"
  check "qualified recursive peer receives the visible dictionary" (qualifiedValue == 35)
  hiddenQualified <- qualifiedRecipe IS.empty
  missingEvidence <- compileQualified "/qualified-hidden" hiddenQualified
  case missingEvidence of
    T.Left diagnostic -> check "qualified call rejects an invisible dictionary" (diagnostic == "Resolution: no instance or given constraint for Dict_C Int; ambiguous uses need a type annotation")
    _ -> fail "qualified call used a dictionary outside its defining scope"
  declarations <- expect lowered
  generated <- case Inference.loweredDeclarationTable declarations of
    T.Nothing -> fail "lost generating table"
    T.Just value -> pure value
  dictionary <- case D.generatedNameId generated "dictC" of
    T.Just i -> pure i
    _ -> fail "generated dictionary is absent"
  let candidateIds declarations = [V.toInt ref | (owner,(_,_,rhs)) <- Inference.loweredIdValues declarations,
                                   V.toInt owner == V.toInt f, ref <- D.expressionGlobalIds rhs]
      hidden = D.indexedScopes table [(f,IS.empty),(g,IS.empty),(independent,IS.empty)]
  (_,hiddenRecipe) <- expect (Source.sourcePlanWith (Source.ResolvedInput source)
                               M.empty [] [layout] [beforeClosure] [inst] hidden [visible])
  hiddenDeclarations <- expect hiddenRecipe
  check "dictionary references respect the source owner's defining visibility"
    (V.toInt dictionary `elem` candidateIds declarations && V.toInt dictionary `notElem` candidateIds hiddenDeclarations)
  groups <- expect (Surface.indexedMemberGroups (Inference.loweredIdValues declarations))
  let isMixed group = all (\i -> V.toInt i `elem` map V.toInt group) [f,g,dictionary]
  check "independent source value retains its own checked fragment"
    (any (\(_,_,owners) -> map V.toInt owners == [V.toInt independent]) sourceFragments)
  check "one checked recursive source group owns both source declarations and the dictionary"
    (any (\(_,_,owners) -> isMixed owners) sourceFragments)
  check "typed SCC includes source and generated dictionary" (any isMixed groups)
  let run = CG.compileLoweredIn declarations False "mixed" "stable-mixed-config" (fromString directory) [] >>= expect
  cold <- run
  let (fragments,coldReport,_,session) = CG.checkedResult cold
  check "fragment owners retain the generating slots" (any (\(_,_,owners) -> isMixed owners) fragments)
  check "all cold groups inferred" (Q.inferredCount coldReport == fromIntegral (length groups))
  _ <- G.publish session >>= expect
  warm <- run
  let (_,warmReport,_,_) = CG.checkedResult warm
  check "explicit lowered input reuses the checked group" (Q.inferredCount warmReport == 0 && Q.reusedCount warmReport == Q.inferredCount coldReport)
  let runFile = Q.compileLoweredFileGroups "mixed" (fromString (directory ++ "/file"))
                  [] declarations >>= expect
  (coldUnits,fileCold) <- runFile
  (warmUnits,fileWarm) <- runFile
  check "file-owned lowered compilation retains the mixed SCC and actual checked cache"
    (Q.inferredCount fileCold == Q.inferredCount coldReport &&
     Q.inferenceUnits fileCold == Q.inferenceUnits coldReport &&
     Q.inferredCount fileWarm == 0 && Q.reusedCount fileWarm == Q.inferredCount fileCold &&
     map Separate.encodeObject coldUnits == map Separate.encodeObject warmUnits)
  let named = Inference.LoweredDeclarations [] [("named", T.Nothing, T.SIntLit 3)] M.empty
  (namedUnits,namedCold) <- Q.compileLoweredFileGroups "named" (fromString (directory ++ "/named")) [] named >>= expect
  (namedLegacy,namedWarm) <- Q.compileGroups "named" (fromString (directory ++ "/named")) [] []
    (Inference.loweredValues named) >>= expect
  check "named adapter retains the existing cache namespace and bytes"
    (Q.inferredCount namedCold == 1 && Q.reusedCount namedWarm == 1 &&
     map Separate.encodeObject namedUnits == map Separate.encodeObject namedLegacy)
  putStrLn "PASS signed source/dictionary recursion evaluates to 35, independent edit, warm reuse and explicit lowered inputs"

-- This control uses only the common resolved input and checked query APIs,
-- so its source also builds against the compiler before the convention fix.
qualifiedSupport directory = do
  let int = T.SCon "Int" []
      a = T.STVar "a"
      table = D.symbols [("score",True),("offset",True),("f",False),("entry",False),("helper",False)]
      [score,offset,f,entry,helper] = V.indices (D.symbolNodes table)
      x = fixtureBinder 0 "x"
      call i = R.App (R.Global i) (R.Local x)
      namedClass cls method = T.SClassDecl cls [("a",T.Star)] [] [(method,T.SArrow a int)]
      declared predicates = T.Just (T.SAnnotation [] (T.SForall T.Flexible "a" T.SBottom
                              (T.SQualified [T.SPredicate cls [a] | cls <- predicates] (T.SArrow a int))))
      scoreInstance peer = ("dictScore",T.SInstanceDecl [] [] "Score" [int]
        [("score",T.SLam "x" T.Nothing (T.SCase (T.SVar "x")
          [T.SAlternative (T.SIntPattern 0) (T.SIntLit 73),
           T.SAlternative (T.SDefaultPattern T.Nothing) (T.SApp peer (T.SIntLit 0))]))])
      offsetInstance = ("dictOffset",T.SInstanceDecl [] [] "Offset" [int]
                        [("offset",T.SLam "ignored" T.Nothing (T.SIntLit 11))])
      prepare = prepareWith True False False Nothing
      prepareWith signed expressionHeader predecessor copied two methodVisibility = do
        let classes = if two then ["Offset","Score"] else ["Score"]
            layouts = namedClass "Score" "score" : [namedClass "Offset" "offset" | two]
            peer = T.SGlobal f (if two then "entry" else "f")
            intFn = T.SAnnotation [] (T.SArrow int int)
            use = case copied of
              Nothing -> peer
              Just _ -> T.SDeclScope [helper] (T.SLet "helper"
                (T.SSignature (T.SSourceDefinition (T.SLam "z" T.Nothing (T.SApp peer (T.SVar "z")))) intFn)
                (T.SGlobal helper "helper"))
            instances = scoreInstance use : [offsetInstance | two]
            both = IS.fromList (if two then [0,1] else [0])
            rhs = if two then R.App (R.App (R.Prim T.PSubInt) (call score)) (call offset) else call score
            lambda = R.Lam x T.Nothing rhs
            sourceBody = case declared classes of
              T.Just annotation | expressionHeader -> R.Ann lambda annotation
              _ -> lambda
            users = D.BoundValues table $ [D.Bound f (if signed then declared classes else T.Nothing) sourceBody,
                         D.Bound entry (T.Just (T.SAnnotation [] (T.SArrow int int))) (R.Lam x T.Nothing (call f))]
                         ++ [D.Bound helper (T.Just intFn) (R.Lam x T.Nothing (R.Local x)) | Just _ <- [copied]]
            scopes = D.indexedScopes table $ [(f,if predecessor then IS.empty else both),(entry,both)]
                         ++ [(helper,mask) | Just mask <- [copied]]
            masks = methodVisibility : [both | two]
            input = Source.ResolvedInput users
            explicit = do
              body <- fst (Source.sourcePlanParts input)
              Inference.lowerBoundInScopes M.empty [] layouts instances scopes masks body
        (route,recipe) <- expect (Source.sourcePlanWith input M.empty [] layouts instances instances scopes masks)
        pure (route,recipe,explicit)
      compile key route recipe = case route of
        Source.SourceRoute plan -> CG.compileFile True "peer" "peer-control" (fromString (directory ++ key)) [] M.empty plan
        Source.LoweredRoute _ -> case recipe of
          T.Left msg -> pure (T.Left msg)
          T.Right ds -> CG.compileLoweredIn ds True "peer" "peer-control" (fromString (directory ++ key)) []
      domains (T.XForall _ T.XBot t) = domains t
      domains (T.XArrow (T.XCon dict [T.XVar _]) t) = dict : domains t
      domains _ = []
  forM_ [(False,["Dict_Score"],73,"/single"),(True,["Dict_Offset","Dict_Score"],51,"/two")] $ \(two,expected,n,path) -> do
    (route,recipe,explicit) <- prepare two (IS.fromList (if two then [0,1] else [0]))
    checked <- compile path route recipe >>= expect
    ds <- expect recipe
    let verify state = do
          let (fragments,_,contracts,_) = CG.checkedResult state
          contract <- expect (Source.checkedBinding contracts f)
          check "quantified dictionaries retain their declared order" (domains (Source.contractType contract) == expected)
          value <- evaluateMixed (Inference.loweredData ds) contracts fragments "entry"
          check ("qualified method returned " ++ show value) (value == n)
    verify checked
    lowered <- CG.compileLoweredIn ds True "peer" "peer-control" (fromString (directory ++ path ++ "-lowered")) [] >>= expect
    verify lowered
    boundDs <- expect explicit
    fromBound <- CG.compileLoweredIn boundDs True "peer" "peer-control" (fromString (directory ++ path ++ "-bound")) [] >>= expect
    verify fromBound
    case route of { Source.SourceRoute _ -> pure (); _ -> fail "qualified component used whole-crate lowering" }
  (hidden,recipe,_) <- prepare True (IS.fromList [0])
  rejected <- compile "/hidden" hidden recipe
  case rejected of
    T.Left msg -> check "method evidence uses its definition-site visibility"
      (msg == "Resolution: no instance or given constraint for Dict_Offset Int; ambiguous uses need a type annotation")
    _ -> fail "method took an invisible Offset dictionary from its caller"
  let checkMethod expressionHeader two separate copied methodVisible path expected = do
        (choice,recipe,bound) <- prepareWith False expressionHeader separate copied two methodVisible
        case choice of { Source.SourceRoute _ -> pure (); _ -> fail "unsigned method call used whole-crate lowering" }
        ds <- expect recipe
        explicitlyBound <- expect bound
        source <- compile path choice recipe
        lowered <- CG.compileLoweredIn ds True "peer" "peer-control" (fromString (directory ++ path ++ "-old-api")) []
        fromBound <- CG.compileLoweredIn explicitlyBound True "peer" "peer-control" (fromString (directory ++ path ++ "-bound")) []
        let verify result = case expected of
              Left first -> case result of
                T.Left msg -> check "unsigned method failure follows its defining scope" (msg == first)
                T.Right _ -> fail "generated method used an invisible dictionary"
              Right value -> do
                state <- expect result
                let (fs,_,contracts,_) = CG.checkedResult state
                fc <- expect (Source.checkedBinding contracts f)
                let dictionaries = domains (Source.contractType fc)
                check "checked unsigned prefix has its class domains"
                  (length dictionaries == (if two then 2 else 1) && "Dict_Score" `elem` dictionaries &&
                   (not two || "Dict_Offset" `elem` dictionaries))
                actual <- evaluateMixed (Inference.loweredData ds) contracts fs "entry"
                check "generated method applies each inferred dictionary at its own argument" (actual == value)
        mapM_ verify [source,lowered,fromBound]
      inferredCase = checkMethod False
      both = IS.fromList [0,1]
      scoreOnly = IS.fromList [0]
      missingOffset = Left "Resolution: no instance or given constraint for Dict_Offset Int; ambiguous uses need a type annotation"
  inferredCase False False Nothing scoreOnly "/inferred-one" (Right 73)
  inferredCase True False Nothing both "/inferred-two" (Right 51)
  inferredCase True True Nothing both "/checked-peer" (Right 51)
  inferredCase True False Nothing scoreOnly "/inferred-hidden" missingOffset
  inferredCase True True (Just both) scoreOnly "/copied-visible" (Right 51)
  inferredCase True True (Just scoreOnly) both "/copied-hidden" missingOffset
  checkMethod True True False Nothing both "/rhs-qualified" (Right 51)
  checkMethod True True False Nothing scoreOnly "/rhs-qualified-hidden" missingOffset
  putStrLn "PASS inferred method conventions in source, lowered and bound inputs, predecessor and copied scope controls"
  forM_ [(False,73,"/named-one"),(True,51,"/named-two")] $ \(two,expected,path) -> do
    let callName n = T.SApp (T.SVar n) (T.SVar "x")
        rhs = if two then T.SApp (T.SApp (T.SPrimitive T.PSubInt) (callName "score")) (callName "offset") else callName "score"
        classes = if two then ["Offset","Score"] else ["Score"]
        members = [("f",declared classes,T.SLam "x" T.Nothing rhs),
                   ("entry",T.Just (T.SAnnotation [] (T.SArrow int int)),T.SLam "x" T.Nothing (callName "f"))]
        visible = IS.fromList (if two then [0,1] else [0])
        scope = M.fromList P.compareString [("f",visible),("entry",visible)]
        layouts = namedClass "Score" "score" : [namedClass "Offset" "offset" | two]
        instances = scoreInstance (T.SVar "f") : [offsetInstance | two]
    named <- expect (Inference.lowerDeclarations [] layouts instances scope (map (const visible) instances) members)
    state <- CG.compileLoweredIn named True "peer" "peer-control" (fromString (directory ++ path)) [] >>= expect
    let (fs,_,contracts,_) = CG.checkedResult state
    actual <- evaluateMixed (Inference.loweredData named) contracts fs "entry"
    check "public named input closes its helper and retains the ordered arguments" (actual == expected)
    let methodCall slot = R.App (R.Global slot) (R.Local x)
        body = if two then R.App (R.App (R.Prim T.PSubInt) (methodCall score)) (methodCall offset) else methodCall score
        bindings = D.BoundValues table [D.Bound f T.Nothing (R.Lam x T.Nothing body),
          D.Bound entry (T.Just (T.SAnnotation [] (T.SArrow int int))) (R.Lam x T.Nothing (methodCall f))]
        owners = D.indexedScopes table [(f,visible),(entry,visible)]
        masks = map (const visible) instances
        original = D.boundValues bindings
        byName = M.fromList P.compareString [(n,row) | row@(n,_,_) <- original]
    (unclosed,legacy) <- expect (Source.sourcePlanWith (Source.ResolvedInput bindings) M.empty [] layouts
                                  instances instances owners masks)
    case unclosed of
      Source.LoweredRoute _ -> pure ()
      _ -> fail "raw unclosed method was admitted as an indexed file"
    unavailable <- compile (path ++ "-unclosed") unclosed legacy
    case unavailable of
      T.Left msg -> check "raw unclosed method retains its dependency diagnostic" (msg == "query dependency is not available: f")
      _ -> fail "raw unclosed method found an unbound source peer"
    closed <- mapM (\(n,i) -> do { method <- expect (Surface.closeSourceInstance original byName i); pure (n,method) }) instances
    let (sourceBody,makeGraph) = Source.filePlanParts bindings
    bound <- expect sourceBody
    plan <- expect (Source.filePlanFromBody M.empty bound makeGraph M.empty [] layouts instances closed owners masks)
    file <- CG.compileFile True "peer" "peer-control" (fromString (directory ++ path ++ "-closed")) [] M.empty plan >>= expect
    let (fragments,_,checked,_) = CG.checkedResult file
    result <- evaluateMixed (Source.planData plan) checked fragments "entry"
    check "inherited method closure makes the defining peer available to the file plan" (result == expected)
  putStrLn "PASS direct qualified method, 73 with one dictionary, 51 with two ordered dictionaries, hidden Offset rejected"

-- File resolution copies the helper closure into this instance method.
-- Compare its actual published groups with the explicit resolved cycle above.
parsedInstanceCycle directory = do
  shared <- makeSharedSpecCompiler (directory ++ "/shared-builtin")
  parsedInstanceCycleWith shared directory

parsedInstanceCycleWith (compileSpec, linkFile) directory = do
  root <- makeAbsolute directory
  createDirectoryIfMissing True root
  let path name = fromString (root ++ "/" ++ name)
      identity = "recursive-instance"
  let writeMain argument = writeFile (root ++ "/Main.hs") (unlines
        [ "-- mlf:syntax shared-haskell-v1"
        , "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,"
        , " KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}"
        , "module Main (main) where { import MLF.Primitive; data Box = Box Int;"
        , "class Score a where { score :: a -> Int };"
        , "instance Score Box where { score (Box x) = if eqInt x 0 then 35 else forward (Box 0) };"
        , "forward :: Box -> Int; forward x = run x;"
        , "run :: Box -> Int; run x = score x; main = run (Box " ++ argument ++ ") }"
        ])
  writeMain "2"
  Host.v_writeFile (path "spec") (Separate.pack ["MLF-CRATE-1",identity,"Main","true",
    Separate.pack [Separate.pack ["Main",path "Main.hs"]],Separate.pack [],path "cache",path "builtin"])
  let compile = do
        _ <- compileSpec (path "spec") (path "checked") >>= expect
        term <- linkFile (path "checked.mlfci") >>= expect
        (ds,_) <- expect (Runtime.prepare False term)
        actual <- expect (Runtime.integer (Runtime.evaluate ds (Runtime.REnv M.empty) (X.erase term)))
        check "parsed recursive instance returns 35" (actual == 35)
        report <- Host.v_readFile (path "checked.queries") >>= expect . Json.parse
        pure (Json.values (Json.get "groups" report))
  cold <- compile
  warm <- compile
  let groups = map (Json.getStrings "members") cold
      owner n = Artifact.definitionName identity (Modules.Entity "Main" n Modules.Value)
      dictionary members = any (\name -> P.stringSlice name 0 9 == "instance_") members
  check "parsed helper closure keeps the dictionary and both source owners separate"
    ([owner "run"] `elem` groups && [owner "forward"] `elem` groups &&
     case filter dictionary groups of { [[_]] -> True; _ -> False })
  check "all parsed instance groups reuse the checked cold results"
    (length cold == length warm && all (not . Json.bool . Json.get "cached") cold &&
     all (Json.bool . Json.get "cached") warm)
  writeMain "3"
  edited <- compile
  let invalidated = [Json.getStrings "members" group | group <- edited, not (Json.bool (Json.get "cached" group))]
  check "changing only main reuses the method and copied helpers" (invalidated == [[owner "main"]])
  let current = root ++ "/cache/query-graph-v3/CURRENT"
  published <- Bytes.readFile current
  writeMain "True"
  failed <- compileSpec (path "spec") (path "checked")
  case failed of
    T.Left msg -> check "parsed main reports its argument type error"
      (all (`isInfixOf` HostText.unpack msg) ["Int","Bool"])
    _ -> fail "invalid parsed main was accepted"
  afterFailure <- Bytes.readFile current
  check "a failed file check leaves the previous query graph published" (published == afterFailure)
  putStrLn ("PASS parsed recursive method and copied helpers, 35 cold/warm, " ++ show (length groups) ++ " groups")

-- The lowering trigger examines a declaration's outer provenance. A helper
-- copied inside a lambda retains its scope without rerouting the whole crate.
copiedRoute directory = do
  let symbols = D.symbols [("keep",False),("helper",False)]
      keep = V.fromInt 0
      helper = V.fromInt 1
      scopes = D.indexedScopes symbols [(keep,IS.empty),(helper,IS.empty)]
      annotation = T.SAnnotation [] (T.SCon "Int" [])
      copied = R.Ann (R.SourceDefinition (R.IntLit 7)) annotation
      checkRoute rhs = do
        let bindings = D.BoundValues symbols [D.Bound keep T.Nothing (R.IntLit 0), D.Bound helper T.Nothing rhs]
        (route,_) <- expect (Source.sourcePlanWith (Source.ResolvedInput bindings) M.empty [] [] [] [] scopes [])
        pure route
  top <- checkRoute copied
  case top of
    Source.SourceRoute _ -> pure ()
    _ -> fail "resolved top-level provenance rerouted the source crate"
  -- A forced class-free lowering must use the normalized surface returned by
  -- preparation, strip provenance, and retain the empty dictionary display.
  let equations = R.Equations [([R.DefaultPattern (T.Just (fixtureBinder 0 "z"))], R.IntLit 7)]
      input = D.BoundValues symbols [D.Bound keep T.Nothing (R.IntLit 0),
                                    D.Bound helper T.Nothing (R.SourceDefinition equations)]
  (_,recipe) <- expect (Source.sourcePlanWith (Source.ResolvedInput input) M.empty [] [] [] [] scopes [])
  plain <- expect recipe
  check "class-free copied equations normalize with original owner and no dictionaries"
    (null (M.toList (Inference.loweredNames plain)) &&
     case [rhs | (owner,(_,_,rhs)) <- Inference.loweredIdValues plain, V.toInt owner == V.toInt helper] of
       [T.SLam _ _ _] -> True
       _ -> False)
  nested <- checkRoute (R.Lam (fixtureBinder 0 "x") T.Nothing copied)
  case nested of
    Source.SourceRoute _ -> pure ()
    _ -> fail "nested copied helper rerouted ordinary declarations"
  let int = T.SCon "Int" []
      fn = T.Just (T.SAnnotation [] (T.SArrow int int))
      layout = T.SClassDecl "C" [("a",T.Star)] [] [("method",T.SArrow (T.STVar "a") int)]
      dict = ("dictC",T.SInstanceDecl [] [] "C" [int] [("method",T.SLam "_" T.Nothing (T.SIntLit 35))])
      table = D.symbols [("method",True),("caller",False),("helper",False),("spare",False)]
      [selector,caller,owner,spare] = V.indices (D.symbolNodes table)
      x = fixtureBinder 0 "x"
      call target = R.Lam x T.Nothing (R.App (R.Global target) (R.Local x))
      values literal = D.BoundValues table [D.Bound owner fn (R.SourceDefinition (call selector)),
                                    D.Bound caller fn (call owner),D.Bound spare T.Nothing (R.IntLit literal)]
      visible = IS.fromList [0]
      choose literal a b = Source.sourcePlanWith (Source.ResolvedInput (values literal)) M.empty [] [layout] [dict] [dict]
        (D.indexedScopes table [(caller,b),(owner,a),(spare,IS.empty)]) [visible]
      runPlan path plan = CG.compileFile True "copy" "scope-control" (fromString (directory ++ path)) [] M.empty plan
  forM_ [(visible,IS.empty,True),(IS.empty,visible,False)] $ \(atOwner,atCaller,passes) -> do
    (choice,baseline) <- expect (choose 7 atOwner atCaller)
    plan <- case choice of { Source.SourceRoute p -> pure p; _ -> fail "copied owner did not use indexed inference" }
    ds <- expect baseline
    current <- runPlan (if passes then "/visible" else "/hidden") plan
    previous <- CG.compileLoweredIn ds True "copy" "scope-control"
      (fromString (directory ++ if passes then "/old-visible" else "/old-hidden")) []
    if passes then do
      cold <- expect current
      old <- expect previous
      forM_ [cold,old] $ \state -> do
        let (fs,_,cs,_) = CG.checkedResult state
        actual <- evaluateMixed (Inference.loweredData ds) cs fs "caller"
        check "copied method call uses the owner's visible instance" (actual == 35)
      let (_,coldReport,_,session) = CG.checkedResult cold
      _ <- G.publish session >>= expect
      warm <- runPlan "/visible" plan >>= expect
      let (_,warmReport,_,_) = CG.checkedResult warm
      check "copied source members reuse the checked cache"
        (Q.inferredCount warmReport == 0 && Q.reusedCount warmReport == Q.inferredCount coldReport)
      (edited,_) <- expect (choose 8 atOwner atCaller)
      case edited of
        Source.SourceRoute revised -> do
          result <- runPlan "/visible" revised >>= expect
          let (_,report,_,_) = CG.checkedResult result
          check "independent edit preserves copied helper and caller groups"
            (Q.inferredCount report == 1 && Q.reusedCount report == Q.inferredCount coldReport - 1)
        _ -> fail "editing an unrelated binding rerouted a copied definition"
    else case (current,previous) of
      (T.Left msg,T.Left oldMsg) -> check "caller's candidate cannot escape into a copied definition"
        (msg == oldMsg && msg == "Resolution: no instance or given constraint for Dict_C Int; ambiguous uses need a type annotation")
      _ -> fail "a copy used the caller's definition scope"
  putStrLn "PASS indexed copied owner, visible and hidden definition scope, warm reuse and lowered controls"

-- Swapping two independent definitions preserves the dependency traversal.
-- Overloaded list patterns and the constructor pattern reserve different
-- names, so a traversal in source order can agree on the count alone.
declarationFreshOrder directory = do
  root <- makeAbsolute directory
  createDirectoryIfMissing True root
  let identity = "inventory-order"
      file = root ++ "/Main.hs"
      sources = [("Main",fromString file)]
      Builtin.RawPrelude _ _ builtin _ _ _ _ _ _ _ _ _ = Literal.builtin
      spec = Crate.CrateSpec identity "Main" T.NoImplicitPrelude sources ["builtin.mlfci"] (fromString root) ""
      left = "  left (Box x) = x;"
      right = "  right xs = case xs of { [\"a\",\"first\"] -> 1; [\"b\",\"second\"] -> 2; _ -> 3 };"
      observe definitions = do
        writeFile file (unlines
          (["-- mlf:syntax shared-haskell-v1"
           ,"{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}"
           ,"module Main where {", "  import MLF.Primitive;", "  data Box = Box Int;"] ++ definitions ++
           ["  main = putStrLn (showInt (addInt (left (Box 40)) (right ([\"a\",\"first\"] :: [] String))))", "}"]))
        parsed <- Crate.loadSourcesInPackage identity sources >>= expect
        Source.SourcePlan _ _ count reserved _ _ _ <- expect
          (Crate.prepareFileCrate (\_ _ _ _ plan _ _ -> plan) spec [("builtin.mlfci",builtin)] parsed)
        pure (count, Set.toList reserved)
  first@(_,reserved) <- observe [left,right]
  second <- observe [right,left]
  check "independent declaration order preserves every reserved name and the fresh counter" (first == second)
  check "constructor and overloaded list matches keep their fresh reservations"
    (all (`elem` reserved) ["matchValue3","matchValue6","patternHit5","patternHit8"])

-- Exercise the same source-file session as the package build. Membership,
-- types and the erased entry result below come from the source, not another
-- compiler route. The warm run must publish the same bytes and hit the two definitions plus the synthesized entry SCC.
fileQueryReuse (compileSpec, linkFile) directory = do
  root <- makeAbsolute directory
  createDirectoryIfMissing True root
  let file name = root ++ "/" ++ name
      path = fromString . file
      identity = "file-query-reuse"
      owner n = Artifact.definitionName identity (Modules.Entity "Main" n Modules.Value)
      members = sort [[owner "first"], [owner "main"], [owner "<crate-entry>"]]
      a = T.XTyVar 0
      idScheme = T.XForall a T.XBot (T.XArrow (T.XVar a) (T.XVar a))
  writeFile (file "Main.emlf") "module Main (first, main) where\nfirst x = x\nmain = first 42\n"
  Host.v_writeFile (path "spec") (Separate.pack ["MLF-CRATE-1",identity,"Main","true",
    Separate.pack [Separate.pack ["Main",path "Main.emlf"]],Separate.pack [],path "cache",path "builtin"])
  let run cached = do
        _ <- compileSpec (path "spec") (path "checked") >>= expect
        report <- Host.v_readFile (path "checked.queries") >>= expect . Json.parse
        let rows = Json.values (Json.get "groups" report)
        check "two public definitions and the synthesized entry have separate named SCCs"
          (sort (map (Json.getStrings "members") rows) == members)
        check "all three SCCs are newly inferred on cold and reused on warm"
          (all ((== cached) . Json.bool . Json.get "cached") rows)
        iface <- Artifact.readInterface (path "checked.mlfci") >>= expect
        let binding n ty = maybe False (XT.alphaEq ty) (lookup (owner n) (Artifact.crateBindings iface))
        check "the public identity has its polymorphic scheme and main has Int"
          (binding "first" idScheme && binding "main" (T.XCon "Int" []))
        term <- linkFile (path "checked.mlfci") >>= expect
        (ds,_) <- expect (Runtime.prepare False term)
        result <- expect (Runtime.integer (Runtime.evaluate ds (Runtime.REnv M.empty) (X.erase term)))
        check "the erased published entry evaluates to 42" (result == 42)
        (,) <$> Bytes.readFile (file "checked.mlfci") <*> Bytes.readFile (file "checked.mlfco")
  cold <- run False
  warm <- run True
  check "cold and warm current-format interface and object are byte-identical" (cold == warm)
  putStrLn "PASS source-file crate, named cache reuse, public schemes and erased entry"

inferredDictionaryPrefix directory = do
  shared <- makeSharedSpecCompiler (directory ++ "/shared-builtin")
  inferredDictionaryPrefixWith shared directory

inferredDictionaryPrefixWith (compileSpec, linkFile) directory = do
  root <- makeAbsolute directory
  createDirectoryIfMissing True root
  let path name = root ++ "/" ++ name
      source = path "Main.hs"
      spec = fromString (path "spec")
      output = fromString (path "checked")
      metadata = fromString (path "checked.mlfci")
      identity = "inferred-dictionary-prefix"
  writeFile source (unlines
    [ "-- mlf:syntax shared-haskell-v1"
    , "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,"
    , "             KindSignatures, FlexibleContexts, FlexibleInstances,"
    , "             MultiParamTypeClasses, OverloadedStrings #-}"
    , "module Main (main) where {"
    , "import MLF.Primitive;"
    , "data Box = Box Int;"
    , "data Other = Other Int;"
    , "class Pass a where { pass :: a -> a };"
    , "instance Pass Box where { pass (Box x) = Box (addInt x 1) };"
    , "instance Pass Other where { pass (Other x) = Other (addInt x 3) };"
    , "twice x = pass (pass x);"
    , "both x y = (twice x, twice y);"
    , "bounded f x0 = " ++ concat ["case pass (Box x" ++ show i ++ ") of { Box x" ++ show (i+1) ++ " -> " | i <- [0..7::Int]]
        ++ "f x8" ++ replicate 8 '}' ++ ";"
    , "main = case both (Box 10) (Other 10) of { (Box x, Other y) -> bounded (addInt x) y }"
    , "}"
    ])
  Host.v_writeFile spec (Separate.pack ["MLF-CRATE-1", identity, "Main", "true",
    Separate.pack [Separate.pack ["Main", fromString source]], Separate.pack [],
    fromString (path "cache"), fromString (path "builtin")])
  let verify = do
        _ <- compileSpec spec output >>= expect
        iface <- Artifact.readInterface metadata >>= expect
        let name = Artifact.definitionName identity (Modules.Entity "Main" "twice" Modules.Value)
        case lookup name (Artifact.crateBindings iface) of
          Just (T.XForall a T.XBot (T.XArrow (T.XCon _ [T.XVar b]) (T.XArrow (T.XVar c) (T.XVar d)))) ->
            check "one dictionary for the operand type" (all (XT.equalTyVar a) [b,c,d])
          _ -> fail "twice did not export a single dictionary argument"
        let boundedName = Artifact.definitionName identity (Modules.Entity "Main" "bounded" Modules.Value)
        case lookup boundedName (Artifact.crateBindings iface) of
          Just (T.XForall a (T.XForall _ T.XBot _) (T.XArrow (T.XCon _ [_]) (T.XVar b))) ->
            check "one bounded result remains after the dictionary" (XT.equalTyVar a b)
          _ -> fail "bounded retained repeated dictionaries or lost the callback result scheme"
        term <- linkFile metadata >>= expect
        (datatypes, _) <- expect (Runtime.prepare False term)
        value <- expect (Runtime.integer (Runtime.evaluate datatypes (Runtime.REnv M.empty) (X.erase term)))
        check "separate instantiations use their own dictionaries" (value == 36)
  verify
  verify
  putStrLn "PASS repeated inferred dictionaries, separate types and cache reuse"

groundRecursiveScope directory = do
  shared <- makeSharedSpecCompiler (directory ++ "/shared-builtin")
  groundRecursiveScopeWith shared directory

groundRecursiveScopeWith (compileSpec, linkFile) directory = do
  root <- makeAbsolute directory
  createDirectoryIfMissing True root
  let path name = root ++ "/" ++ name
      header = ["-- mlf:syntax shared-haskell-v1"
        , "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,"
        , "             KindSignatures, FlexibleContexts, FlexibleInstances,"
        , "             MultiParamTypeClasses, OverloadedStrings #-}"
        ]
      writeModule name exports declarations = writeFile (path (name ++ ".hs")) (unlines
        (header ++ ["module " ++ name ++ " (" ++ exports ++ ") where {", "import MLF.Primitive;"]
          ++ declarations ++ ["}"]))
      writeScanner imports = writeModule "Scanner" "reader" (imports ++
        [ "import Ground;"
        , "collect n = if eqInt n 0 then shade (Mark 10) else resume (subInt n 1);"
        , "resume n = if eqInt n 0 then shade (Mark 20) else collect (subInt n 1);"
        , "reader :: Int -> Int;"
        , "reader n = collect n;"
        ])
      moduleSpec name = Separate.pack [fromString name, fromString (path (name ++ ".hs"))]
      identity = "ground-scc-fixture"
      spec = fromString (path "spec")
      output = fromString (path "checked")
      metadata = fromString (path "checked.mlfci")
      compile = compileSpec spec output
  writeModule "Ground" "Shade(..), Mark(..)"
    ["class Shade a where { shade :: a -> Int };", "data Mark = Mark Int;"]
  writeModule "Instance" ""
    ["import Ground;", "instance Shade Mark where { shade (Mark n) = addInt n 11 };"]
  writeModule "Main" "main"
    ["import Scanner;", "import Instance ();", "main = addInt (reader 2) (reader 3);"]
  Host.v_writeFile spec (Separate.pack ["MLF-CRATE-1", identity, "Main", "true",
    Separate.pack (map moduleSpec ["Ground", "Instance", "Main", "Scanner"]), Separate.pack [],
    fromString (path "cache"), fromString (path "builtin")])
  writeScanner ["import Instance ();"]
  _ <- compile >>= expect
  iface <- Artifact.readInterface metadata >>= expect
  let int = T.XCon "Int" []
      plainFunction name = case lookup (Artifact.definitionName identity (Modules.Entity "Scanner" name Modules.Value))
          (Artifact.crateBindings iface) of
        Just ty -> XT.alphaEq ty (T.XArrow int int)
        Nothing -> False
  check "the ground dictionary prefix is removed from both recursive members"
    (all plainFunction ["collect", "resume"])
  term <- linkFile metadata >>= expect
  (datatypes, _) <- expect (Runtime.prepare False term)
  value <- expect (Runtime.integer (Runtime.evaluate datatypes (Runtime.REnv M.empty) (X.erase term)))
  check "both recursive members use the expected ground dictionary" (value == 52)
  -- Keep the importer and the previous cache entries while removing the
  -- defining module's access to the instance.
  writeScanner []
  hidden <- compile
  case hidden of
    T.Left message -> check "the hidden instance must fail at evidence resolution"
      ("no instance or given constraint for Ground.Shade Ground.Mark" `isInfixOf` HostText.unpack message)
    T.Right _ -> fail "the importer supplied a dictionary outside the recursive group's defining scope"
  writeModule "Ground" "Shade(..), Mark(..)"
    ["class Shade a where { shade :: a -> Int };", "data Mark a = Mark a;"]
  writeModule "Instance" ""
    ["import Ground;", "instance Shade (Mark a) where { shade (Mark ignored) = 23 };"]
  writeScanner ["import Instance ();"]
  _ <- compile >>= expect
  _ <- compile >>= expect
  specialized <- Artifact.readInterface metadata >>= expect
  forM_ ["collect", "resume"] $ \name -> do
    let key = Artifact.definitionName identity (Modules.Entity "Scanner" name Modules.Value)
    check "type-instantiated ground evidence stays discharged on warm reuse"
      (maybe False (XT.alphaEq (T.XArrow int int)) (lookup key (Artifact.crateBindings specialized)))
  specializedTerm <- linkFile metadata >>= expect
  (types, _) <- expect (Runtime.prepare False specializedTerm)
  result <- expect (Runtime.integer (Runtime.evaluate types (Runtime.REnv M.empty) (X.erase specializedTerm)))
  check "polymorphic instance selected at its definition site" (result == 46)
  writeModule "Ground" "Shade(..), Mark(..)"
    ["class Shade a where { shade :: a -> Int };", "data Mark = Mark Int;"]
  writeModule "Instance" ""
    ["import Ground;", "instance Shade Mark where { shade (Mark n) = addInt n 11 };"]
  writeModule "Scanner" "reader"
    [ "import Instance ();", "import Ground;"
    , "collect direction fuel x = if eqInt fuel 0 then shade (Mark (if direction then x else subInt 0 x)) else resume (subInt fuel 1) x;"
    , "positive = collect True;", "negative = collect False;"
    , "resume fuel x = if eqInt fuel 0 then negative 0 x else positive (subInt fuel 1) x;"
    , "reader :: Int -> Int;", "reader x = addInt (positive 0 x) (negative 0 (mulInt 2 x));"
    ]
  _ <- compile >>= expect
  _ <- compile >>= expect
  aliases <- Artifact.readInterface metadata >>= expect
  forM_ ["positive", "negative"] $ \name -> do
    let key = Artifact.definitionName identity (Modules.Entity "Scanner" name Modules.Value)
    check "a partial peer application exports only the remaining value arguments"
      (maybe False (XT.alphaEq (T.XArrow int (T.XArrow int int))) (lookup key (Artifact.crateBindings aliases)))
  aliasTerm <- linkFile metadata >>= expect
  (aliasTypes, _) <- expect (Runtime.prepare False aliasTerm)
  aliasValue <- expect (Runtime.integer (Runtime.evaluate aliasTypes (Runtime.REnv M.empty) (X.erase aliasTerm)))
  -- reader x = (x + 11) + (11 - 2*x), main adds reader 2 and reader 3.
  check "recursive partial aliases retain distinct literal operands on warm reuse" (aliasValue == 39)
  putStrLn "PASS ground recursive dictionary prefix and definition-site scope"

recursiveStringArms directory = do
  shared <- makeSharedSpecCompiler (directory ++ "/shared-builtin")
  recursiveStringArmsWith shared directory

recursiveStringArmsWith (compileSpec, linkFile) directory = do
  root <- makeAbsolute directory
  createDirectoryIfMissing True root
  let path name = root ++ "/" ++ name
      source = path "Main.hs"
      spec = fromString (path "spec")
      output = fromString (path "checked")
      arms = [show key ++ " -> consume \"" ++ replicate (key + 1) 'x' ++ "\";" | key <- [0..7]]
  writeFile source (unlines
    [ "-- mlf:syntax shared-haskell-v1"
    , "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,"
    , "             KindSignatures, FlexibleContexts, FlexibleInstances,"
    , "             MultiParamTypeClasses, OverloadedStrings #-}"
    , "module Main (main) where {"
    , "import MLF.Primitive;"
    , "data Stamp = Stamp Int;"
    , "stampLength [] = 0;"
    , "stampLength (_ : tail) = addInt 1 (stampLength tail);"
    , "instance IsString Stamp where { fromString xs = Stamp (stampLength xs) };"
    , "selectRank consume key fuel = if ltInt fuel 1 then case key of {"
    , unlines arms
    , "  _ -> (\\_ -> 99) } else selectRank consume key (subInt fuel 1);"
    , "useStamp :: Stamp -> (forall t. t -> t) -> Int;"
    , "useStamp (Stamp n) callback = if callback True then callback (addInt n 10) else 98;"
    , "main = addInt (selectRank useStamp 7 1 (\\x -> x)) (selectRank useStamp 20 1 (panic \"unused callback\"));"
    , "}"
    ])
  Host.v_writeFile spec (Separate.pack ["MLF-CRATE-1", "recursive-string-arms", "Main", "true",
    Separate.pack [Separate.pack ["Main", fromString source]], Separate.pack [],
    fromString (path "cache"), fromString (path "builtin")])
  _ <- compileSpec spec output >>= expect
  term <- linkFile (fromString (path "checked.mlfci")) >>= expect
  (datatypes, _) <- expect (Runtime.prepare False term)
  value <- expect (Runtime.integer (Runtime.evaluate datatypes (Runtime.REnv M.empty) (X.erase term)))
  check "string arms retain their conversion, rank-two result and lazy fallback" (value == 117)
  putStrLn "PASS recursive string arms with higher-rank result and lazy fallback"

typedInputs = do
  let symbols = D.symbolsWithKeys [("n","firstN",False),("n","secondN",False),("f","f",False)]
      scope = Source.declarationScope symbols [V.fromInt 2] [] []
      owner = V.fromInt 2
      a = V.fromInt 0
      b = V.fromInt 1
      ty = T.XCon "Int" []
      contract = Source.SourceContract ty [] False
      allContracts = [(a,contract),(b,contract)]
      group body = let m = [("f", T.Nothing, body)] in Source.PreparedGroup m m [] M.empty [] T.Nothing []
      input body = do
        empty <- expect (Source.installContracts scope M.empty)
        (s,g) <- expect (Source.slotPrepared (Source.publishContracts empty allContracts) [owner] (group body))
        G.hashValue (CG.preparedValue s g) >>= expect
      val ids given hint = T.SLam given T.Nothing (T.SDeclScope [owner] (T.SLet "tmp" (T.SGlobal a hint)
        (T.SWantedRefs "D" ((T.GivenEvidence,T.LexicalRef given) : [(T.InstanceEvidence,T.DeclRef i hint) | i <- ids]))))
      pat i = T.SCase (T.SStringLit "a") [T.SAlternative
        (T.SIndexedStringPattern (T.ScalarString "a") (T.DeclRef i "same") (T.DeclRef b "same")) (T.SIntLit 1)]
  original <- input (val [a,b] "x" "wrong hint")
  renamed <- input (val [a,b] "y" "different hint")
  reordered <- input (val [b,a] "x" "wrong hint")
  left <- input (pat a)
  right <- input (pat b)
  check "typed globals and lexical givens alpha-normalize; candidate order remains observable"
    (original == renamed && original /= reordered && left /= right)
  let captured i = T.SDeclScope [i] (T.SLet "copied" (T.SIntLit 2) (T.SGlobal i "copied"))
  innerA <- input (captured a)
  innerB <- input (captured b)
  check "scoped declarations remain in the Prepared table, including copied local helpers" (innerA /= innerB)
  putStrLn "PASS typed hint independence, ordered candidate roles, implicit pattern references and lexical givens"

mutualOrder directory = do
  let int = T.SCon "Int" []; bool = T.SCon "Bool" []
      z = V.fromInt 0; a = V.fromInt 1
      symbols = D.symbols [("z", False), ("a", False)]
      app2 op x y = R.App (R.App (R.Prim op) x) y
      rhsZ = R.Lam (fixtureBinder 0 "x") T.Nothing (app2 T.PEqInt (R.App (R.Global a) (R.BoolLit False)) (R.Local (fixtureBinder 0 "x")))
      rhsA = R.Lam (fixtureBinder 0 "b") T.Nothing (R.App (app2 T.PIfThenElse (R.App (R.Global z) (R.IntLit 0)) (R.IntLit 1)) (R.IntLit 0))
      rows = D.BoundValues symbols [D.Bound z (T.Just (T.SAnnotation [] (T.SArrow int bool))) rhsZ,
                                    D.Bound a (T.Just (T.SAnnotation [] (T.SArrow bool int))) rhsA]
      scopes = D.indexedScopes symbols [(z, IS.empty),(a,IS.empty)]
  (maybePlan,_) <- expect (Source.prepareResolvedSourcePlan rows M.empty [] [] [] [] scopes [])
  plan <- case maybePlan of T.Just p -> pure p; _ -> fail "recursion lost source ownership"
  state <- CG.compile False "mutualOrder" "fixed" (fromString directory) [] M.empty plan >>= expect
  let (fragments,report,checked,session) = CG.checkedResult state
  _ <- G.publish session >>= expect
  check "mutual group retained" (Q.inferredCount report == 1 && length fragments == 1)
  ct <- expect (Source.checkedBinding checked a)
  cz <- expect (Source.checkedBinding checked z)
  let asArrow x y ty = case ty of T.XArrow (T.XCon n []) (T.XCon m []) -> n==x && m==y; _ -> False
  check "source-ordered z,a binders retain distinct types under lexical SCC order a,z"
    (asArrow "Bool" "Int" (Source.contractType ct) && asArrow "Int" "Bool" (Source.contractType cz))
  (_,legacy,_) <- Q.compileParsedSourceGroups "mutualOrder" (fromString (directory ++ "/parsed")) [] M.empty plan >>= expect
  check "standalone source-ordered group" (Q.inferredCount legacy == 1)
  putStrLn "PASS source-order member slots with distinct recursive calling conventions"


-- A large scope, two distinct read orders, and a changed provider. The
-- wire hash is the oracle; inspect both slots to distinguish reuse from
-- recomputing the same digest and to verify promotion on a second hit.
scopeMemo = do
  let inventory = Wire.VNode 422 (replicate 65 (Wire.VText (fromString (replicate 280 'x'))))
      provider name c = G.QueryNode name (fromString (replicate 64 c)) [] T.Nothing
      a = provider "a" 'a'
      b = provider "b" 'b'
      c = provider "b" 'c'
      scope nodes = CG.scopeValue inventory (map G.edge nodes)
      ab = scope [a,b]
      ba = scope [b,a]
      changed = scope [a,c]
      step m v = CG.hashRebuiltMemo False m v >>= expect
      slots (CG.RebuiltMemo pin first second) =
        [d | T.Just (CG.RebuiltHash _ d) <- [pin, first, second]]
  [ha,hb,hc] <- mapM (\v -> CG.hashRebuiltValue v >>= expect) [ab,ba,changed]
  (h1,m1) <- step CG.emptyRebuiltMemo ab
  (h2,m2) <- step m1 ba
  (empty,m3) <- CG.hashRebuiltMemo True m2 (Wire.VNode 422 []) >>= expect
  (hit,m4) <- step m3 ab
  (h3,m5) <- step m4 changed
  check "scope MRU pins empty, promotes the second hit and evicts the older order"
    (length (nub [ha,hb,hc]) == 3 && [h1,h2,hit,h3] == [ha,hb,ha,hc]
      && slots m3 == [empty,hb,ha] && slots m4 == [empty,ha,hb] && slots m5 == [empty,hc,ha])
  -- Only the cached result can return the marker. Never publish this test slot.
  let marked = CG.RebuiltMemo T.Nothing (T.Just (CG.RebuiltHash ba hb)) (T.Just (CG.RebuiltHash ab "hit"))
  (marker,promoted) <- step marked ab
  check "large exact scope takes the hit path" (marker == "hit" && slots promoted == ["hit",hb])
  forM_ [Wire.VNode 422 (replicate 512 (Wire.VText "")),
         Wire.VNode 422 [Wire.VText (fromString (replicate 65537 's'))]] $ \large -> do
    fresh <- CG.hashRebuiltValue large >>= expect
    (actual,m) <- step m5 large
    check "retention limits do not change admission or evict either slot" (fresh == actual && slots m == slots m5)
  -- As in ReplayOrdinary, discard the speculative session and memo together.
  start <- G.beginMemory "scope-memo" >>= expect
  let replay (memo,session) i = do
        let key = G.key "Scope" (fromString (show i))
            (value,edges,want,old) = if odd i then (ab,[G.edge a,G.edge b],ha,hc)
                                      else (changed,[G.edge a,G.edge c],hc,ha)
        ((_,trial),discarded) <- CG.recordScopeMemo False memo key [G.edge b,G.edge a] ba session >>= expect
        ((node,accepted),kept) <- CG.recordScopeMemo False memo key edges value session >>= expect
        check "replay uses committed slots and records only the current ordered reads"
          (slots discarded == [empty,hb,old] && slots kept == [empty,want,old]
            && G.nodeHash node == want && G.nodeKey node == key && G.nodeReads node == edges
            && M.size (G.currentNodes accepted) == i && M.size (G.currentNodes trial) == i
            && M.size (G.currentNodes session) == i-1)
        pure (kept,accepted)
  _ <- foldM replay (m5,start) [1..38 :: P.Int]
  putStrLn "PASS bounded two-entry scope memo, ordered reads and trial rollback"

-- Keep another empty group live while f acquires and loses a candidate.
-- Both transitions must recompute f; identical following runs must reuse it.
scopeTransitions directory = do
  let names = ["candidate", "stillEmpty", "f"]
      symbols = D.symbols [(n,False) | n <- names]
      available = V.fromInt 0; emptyOwner = V.fromInt 1; owner = V.fromInt 2
      scope = Source.declarationScope symbols [emptyOwner,owner] [] ["candidate"]
      int = T.XCon "Int" []; sint = T.SCon "Int" []
      contract = Source.SourceContract int [] False
      group name candidates =
        let member = (name,T.Just (T.SAnnotation [] (T.SArrow sint sint)),
                           T.SLam "x" T.Nothing (T.SVar "x"))
        in Source.PreparedGroup [member] [member] [] M.empty [(name,[],False)]
             (T.Just (Source.RootAuthority name [] False candidates [])) []
  initial <- expect (Source.installContracts scope (M.fromDistinctAscList [("candidate",contract)]))
  inventory <- expect (Q.prepareData [])
  let run present = do
        let candidates = if present then [(T.InstanceEvidence,"candidate",int)] else []
            steps = [([emptyOwner],\_ -> T.Right (group "stillEmpty" [])),
                     ([owner],\_ -> T.Right (group "f" candidates))]
        state <- CG.start True "scope-transition" "fixed" (fromString directory) "source"
                   inventory [] initial steps >>= expect
        let (_,report,_,session) = CG.result state
        _ <- G.publish session >>= expect
        let active = G.currentNodes session
        check "shared empty input and scope remain distinct authorities"
          (case (M.lookup P.compareString CG.emptyInventoryKey active,M.lookup P.compareString CG.emptyScopeKey active) of
            (T.Just _,T.Just _) -> True; _ -> False)
        check "only nonempty group owns a per-group scope"
          (case M.lookup P.compareString (CG.groupKey CG.ScopeQuery (Source.GroupSlots scope [owner] [] [])) active of T.Just _ -> present; _ -> not present)
        pure (Q.inferredCount report,Q.reusedCount report)
  results <- mapM run [False,False,True,True,False,False]
  check "candidate addition/deletion invalidation and stable warm reuse"
    (results == [(2,0),(0,2),(1,1),(0,2),(1,1),(0,2)])
  putStrLn "PASS shared empty scope, candidate addition/deletion and repeated warm reuse"

-- Old shared dependencies can remain green while the provider changes its
-- current authority or dependencies. Check exact current read order and hash.
expectedReads = do
  let h = fromString (replicate 64 'a'); h2 = fromString (replicate 64 'b')
      shared = G.QueryNode CG.emptyScopeKey h [] T.Nothing
      private = G.QueryNode (G.key "Scope" "private") h [] T.Nothing
      input = G.QueryNode (G.inputKey (G.key "Prepared" "f")) h [] T.Nothing
      wanted = G.key "InferScc" "f"
      oldReads = [G.edge input,G.edge shared]
      old = G.QueryNode wanted h oldReads (T.Just h)
      current = M.fromList P.compareString [(G.nodeKey n,n) | n <- [input,shared,private]]
      session = G.Session G.MemoryStore "cfg" "" (M.fromList P.compareString [(wanted,old)]) current M.empty
      hit result = case fst result of T.Just _ -> True; _ -> False
  check "old dependencies are green in transition counterexample" (hit (G.validate wanted session))
  check "same current dependency list reuses" (hit (G.validateExpected wanted oldReads session))
  check "route change invalidates even when old shared authority remains live"
    (not (hit (G.validateExpected wanted [G.edge input,G.edge private] session)))
  check "read reordering, repetition, omission and changed hash invalidate"
    (all (not . hit . (\reads -> G.validateExpected wanted reads session))
      [reverse oldReads,oldReads ++ [G.edge shared],[],[(G.nodeKey input,h2),G.edge shared]])
  putStrLn "PASS current authority/read-list guard independent of prepared input changes"


directFinishReads = do
  let h = fromString (replicate 64 'a'); h2 = fromString (replicate 64 'b')
      symbols = D.symbols [("f",False),("other",False)]
      owner = V.fromInt 0; other = V.fromInt 1
      scope = Source.declarationScope symbols [owner,other] [] []
      slots = Source.GroupSlots scope [owner] [] []
      key = CG.bindingKey scope owner
      fin = CG.groupKey CG.FinishQuery slots
      raw = G.QueryNode (CG.groupKey CG.InferQuery slots) h [] (T.Just h)
      source = G.QueryNode (G.inputKey (CG.groupKey CG.PreparedQuery slots)) h [] T.Nothing
      empty = G.QueryNode CG.emptyScopeKey h [] T.Nothing
      reads = [G.edge raw,G.edge source,G.edge empty]
      contract flag = Source.SourceContract (T.XArrow (T.XCon "Int" []) (T.XCon "Int" [])) [] flag
      session = G.Session G.MemoryStore "cfg" "" M.empty (M.fromList P.compareString [(G.nodeKey n,n) | n <- [raw,source,empty]]) M.empty
      run digest evidence delta = CG.recordCheckedFinish T.Nothing slots "g" digest Source.KeepRawBody raw [] [] evidence delta reads session >>= expect
      binding state = case M.lookup P.compareString key (G.currentNodes (fst state)) of
        T.Just row -> pure row; _ -> fail "missing direct Binding"
      hasFinish state = case M.lookup P.compareString fin (G.currentNodes (fst state)) of T.Just _ -> True; _ -> False
  plain <- run h [] [(owner,contract False)]
  protected <- run h [] [(owner,contract True)]
  a <- binding plain; b <- binding protected
  check "direct binding retains complete ordered finalization dependencies"
    (not (hasFinish plain) && G.nodeReads a == reads)
  check "metadata-only contract changes stay visible under the same raw hash"
    (G.nodeHash a /= G.nodeHash b && G.nodeReads b == reads)
  changedBody <- run h2 [] [(owner,contract False)]
  evidence <- run h [G.edge empty] [(owner,contract False)]
  multiple <- run h [] [(owner,contract False),(other,contract False)]
  check "different content, evidence and multi-output groups keep FinishScc"
    (all hasFinish [changedBody,evidence,multiple])
  putStrLn "PASS direct singleton finalization reads, contract metadata and fallback boundaries"

-- Both inference paths must select the field by slot even when an enclosing
-- argument has the same spelling and the occurrence has an unrelated hint.
patternFieldSlots = do
  let decls = [T.DataDecl "Choice" [] [T.ConstructorDecl "Box" [T.Applied "Int" []], T.ConstructorDecl "Empty" []]]
      outer = fixtureBinder 0 "x"
      field = fixtureBinder 1 "x"
      applied slot = T.SApp (R.indexedExpr (const "unused") (R.Lam outer T.Nothing
        (R.Case (R.App (R.Constructor "Box") (R.IntLit 7))
          [(R.ConstructorPattern "Box" [T.Just field], R.Local (fixtureBinder slot "different")),
           (R.ConstructorPattern "Empty" [], R.Local outer)]))) (T.SIntLit 40)
  check "relative lowering cannot substitute a different same-spelling pattern slot"
    (CG.matchedLower (applied 1) (applied 1) && not (CG.matchedLower (applied 1) (applied 0)))
  let standalone = R.indexedExpr (const "unused") (R.Case (R.App (R.Constructor "Box") (R.IntLit 17))
        [(R.ConstructorPattern "Box" [T.Just field],R.Local (fixtureBinder 1 "wrong-use-hint")),
         (R.ConstructorPattern "Empty" [],R.IntLit 0)])
      projected = Desugar.namedLocalFunction standalone
  let encoded body = Wire.encode Wire.defaultLimits 8 [Structure.toSExpr body] >>= expect
  namedBytes <- encoded projected
  localBytes <- encoded standalone
  identical <- P.byteArrayEqual namedBytes localBytes
  standaloneWire <- expect (Structure.fromSExpr (Structure.toSExpr standalone))
  check "standalone case round-trips losslessly on wire and selects by slot in named query encoding"
    (not identical &&
     Equality.eqSExprBits standalone standaloneWire && Equality.eqSExprBits standaloneWire standalone &&
     Q.encodeExpression standalone == Q.encodeExpression projected)
  env <- expect (Open.environment decls)
  let datatypes = Open.dataEnvironment env
      value term = expect (Runtime.integer (Runtime.evaluate datatypes (Runtime.REnv M.empty) (X.erase term)))
      ground body = do
        (term,_,solved) <- expect (Inference.groundInferIn
          (Inference.groundModuleContext datatypes M.empty body) M.empty M.empty
          (Inference.GroundState 0 IM.empty IM.empty 0) body)
        expect (Inference.groundSeal solved term) >>= value
      ordinary body = case CompilerCore.finishFileCompilation (T.SProgram decls body,M.empty) of
        T.Left (T.CompileError _ diagnostic) -> fail (HostText.unpack diagnostic)
        T.Right result -> value (CompilerCore.compiledTerm result)
  forM_ [(1,7),(0,40)] $ \(slot,wanted) -> do
    let body = applied slot
    fast <- ground body
    inferred <- ordinary body
    check "both ground and ordinary inference bind the selected constructor field in its own branch"
      (fast == wanted && inferred == wanted)

  let whole = fixtureBinder 2 "whole"
      member = fixtureBinder 1 "member"
      sibling = fixtureBinder 3 "member"
      fields = R.ConstructorPattern "Box" [T.Just member]
      namedFields = T.SConstructorPattern "Box" [T.Just "member"]
      subject = R.App (R.Constructor "Box") (R.IntLit 7)
      namedSubject = T.SApp (T.SConstructor "Box") (T.SIntLit 7)
      indexed p slot = R.indexedExpr (const "unused") (R.Lam outer T.Nothing (R.Case subject
        [(p,R.Local (fixtureBinder slot "member")),
         (R.AsPattern sibling (R.ConstructorPattern "Empty" []),R.IntLit 0)]))
      named p selected = T.SLam "x" T.Nothing (T.SCase namedSubject
        [T.SAlternative p (T.SVar selected),
         T.SAlternative (T.SAsPattern "member" (T.SConstructorPattern "Empty" [])) (T.SIntLit 0)])
      alias = R.AsPattern whole fields
      namedAlias = T.SAsPattern "whole" namedFields
      key e = Q.encodeExpression (Q.canonicalExpressionReading True [] id M.empty 0 M.empty 0 e)
  case indexed alias 0 of
    T.SLocalLambda _ _ (T.SCase _ (T.SAlternative (T.SLocalAsPattern _ (T.SLocalConstructorPattern _ _))
      (T.SLocalUse (T.Binder used _)):_)) -> check "the explicit case retains its outer reference" (V.toInt used == 0)
    _ -> fail "explicit case projected the alias or field before matching"
  forM_ [(alias,namedAlias),(R.LazyPattern alias,T.SLazyPattern namedAlias)] $ \(pat,expectedPat) ->
    forM_ [(0,"x"),(1,"member"),(2,"whole")] $ \(slot,selected) -> do
      let actual = indexed pat slot
          expected = named expectedPat selected
      actualBytes <- encoded actual
      expectedBytes <- encoded expected
      equal <- P.byteArrayEqual actualBytes expectedBytes
      actualWire <- expect (Structure.fromSExpr (Structure.toSExpr actual))
      check "case alias, field and outside reference round-trip losslessly and use their lexical binder in named query encoding"
        (not equal && Q.encodeExpression actual == Q.encodeExpression expected &&
         Equality.eqSExprBits actual actualWire && Equality.eqSExprBits actualWire actual)
  let only p = T.SCase (T.SConstructor "Empty") [T.SAlternative p (T.SIntLit 0)]
      emptyLocal = only (T.SLocalConstructorPattern "Empty" [])
      emptyNamed = only (T.SConstructorPattern "Empty" [])
  emptyLocalWire <- expect (Structure.fromSExpr (Structure.toSExpr emptyLocal))
  check "a local constructor without bindings round-trips losslessly as its own structural node"
    (not (Equality.eqSExprBits emptyLocal emptyNamed) &&
     Equality.eqSExprBits emptyLocal emptyLocalWire &&
     Q.encodeExpression emptyLocal == Q.encodeExpression emptyNamed)
  let lowerCase slot = expect (Surface.lowerExpressionWithData datatypes (T.SApp (indexed alias slot) (T.SIntLit 40)))
  forM_ [(0,40),(1,7)] $ \(slot,answer) -> do
    lowered <- lowerCase slot
    fast <- ground lowered
    inferred <- ordinary lowered
    check "ground and ordinary inference select the case field or outside value by slot"
      (fast == answer && inferred == answer)
  check "a case cannot reuse its field query for a reference into the other branch"
    (key (indexed alias 1) /= key (indexed alias 3))
  escaped <- lowerCase 3
  case CompilerCore.finishFileCompilation (T.SProgram decls escaped,M.empty) of
    T.Left (T.CompileError _ diagnostic) -> check "the explicit case rejects the other branch's same-spelling slot"
      (diagnostic == "unbound variable: member")
    T.Right _ -> fail "the explicit case captured a field from its sibling"

  let fallback = fixtureBinder 3 "rest"
      subjectCase slot = R.indexedExpr (const "unused") (R.Lam outer T.Nothing
        (R.Case (R.IntLit 11) [(R.DefaultPattern (T.Just fallback),R.Local (fixtureBinder slot "rest"))]))
      defaultCase slot = R.indexedExpr (const "unused") (R.Case subject
        [(fields,R.Local (fixtureBinder slot "member")),
         (R.DefaultPattern (T.Just (fixtureBinder 3 "member")),R.IntLit 11)])
  case subjectCase 0 of
    T.SLocalLambda _ _ (T.SCase _ [T.SAlternative (T.SLocalVariablePattern (T.Binder defined _))
      (T.SLocalUse (T.Binder used _))]) -> check "the default binder keeps its own slot beside the outer use"
        (V.toInt defined == 3 && V.toInt used == 0)
    _ -> fail "the named default projected back to a spelling"
  forM_ [(0,40,"x"),(3,11,"rest")] $ \(slot,answer,selected) -> do
    let expr = subjectCase slot
        body = T.SApp expr (T.SIntLit 40)
        namedCase = T.SLam "x" T.Nothing (T.SCase (T.SIntLit 11)
          [T.SAlternative (T.SDefaultPattern (T.Just "rest")) (T.SVar selected)])
    fast <- ground body
    inferred <- ordinary body
    exprWire <- expect (Structure.fromSExpr (Structure.toSExpr expr))
    check "both inference paths bind exactly the default slot and preserve lossless wire & canonical query key"
      (fast == answer && inferred == answer && Equality.eqSExprBits expr exprWire &&
       Equality.eqSExprBits exprWire expr && key expr == key namedCase)
  check "the default and a constructor field shared only by spelling have different query inputs"
    (key (defaultCase 1) /= key (defaultCase 3))
  case CompilerCore.finishFileCompilation (T.SProgram decls (defaultCase 3),M.empty) of
    T.Left (T.CompileError _ diagnostic) -> check "a constructor arm cannot read the sibling default binder"
      (diagnostic == "unbound variable: member")
    T.Right _ -> fail "an occurrence captured the default binder from the wrong branch"

-- Only the continuation is under the pattern. Action, bind method and
-- failure must keep any enclosing reference even when its hint names the
-- pattern. The hand-written named tree is independent of the projector.
sharedBindSlots = do
  let outer = fixtureBinder 0 "same"
      inner = fixtureBinder 1 "same"
      ref slot = R.Local (fixtureBinder slot "other")
      indexed term = R.indexedExpr (const "unused") (R.Lam outer T.Nothing term)
      bind p action continuation method failure = indexed (R.SharedBind p action continuation method failure)
      pat = R.DefaultPattern (T.Just inner)
      mixed = bind pat (ref 0) (R.App (ref 0) (ref 1)) (ref 0) (ref 0)
      outside = T.SVar "same"
      named = T.SLam "same" T.Nothing (T.SSharedBind (T.SDefaultPattern (T.Just "same'"))
                outside (T.SApp outside (T.SVar "same'")) outside outside)
      encoded term = Wire.encode Wire.defaultLimits 8 [Structure.toSExpr term] >>= expect
      key term = Q.encodeExpression (Q.canonicalExpressionReading True [] id M.empty 0 M.empty 0 term)
  case mixed of
    T.SLocalLambda _ _ (T.SSharedBind (T.SLocalVariablePattern (T.Binder i _)) (T.SLocalUse (T.Binder a _))
      (T.SApp (T.SLocalUse (T.Binder o _)) (T.SLocalUse (T.Binder b _)))
      (T.SLocalUse (T.Binder m _)) (T.SLocalUse (T.Binder f _))) ->
        check "shared bind scopes only its continuation" (map V.toInt [i,a,o,b,m,f] == [1,0,0,1,0,0])
    _ -> fail "shared bind dropped its resolved pattern or an operand"
  actualBytes <- encoded mixed
  namedBytes <- encoded named
  sameBytes <- P.byteArrayEqual actualBytes namedBytes
  mixedWire <- expect (Structure.fromSExpr (Structure.toSExpr mixed))
  check "a shared bind round-trips losslessly and preserves named query encoding"
    (not sameBytes && Q.encodeExpression mixed == Q.encodeExpression named &&
     Equality.eqSExprBits mixed mixedWire && Equality.eqSExprBits mixedWire mixed && key mixed == key named)
  let decls = [T.DataDecl "Box" [] [T.ConstructorDecl "Box" [T.Applied "Int" []], T.ConstructorDecl "Empty" []]]
      val = fixtureBinder 2 "value"
      next = fixtureBinder 3 "next"
      method = R.Lam val T.Nothing (R.Lam next T.Nothing (R.App (ref 3) (ref 2)))
      ctor = R.ConstructorPattern "Box" [T.Just inner]
      boxed = R.App (R.Constructor "Box") (R.IntLit 7)
      branch subj slot = bind ctor subj (ref slot) method (ref 0)
  env <- expect (Open.environment decls)
  let datatypes = Open.dataEnvironment env
      compile expr = do
        lowered <- expect (Surface.lowerExpressionWithData datatypes (T.SApp expr (T.SIntLit 40)))
        pure (CompilerCore.finishFileCompilation (T.SProgram decls lowered,M.empty))
      eval expr = do
        result <- compile expr
        case result of
          T.Left (T.CompileError _ diagnostic) -> fail (HostText.unpack diagnostic)
          T.Right compiled -> expect (Runtime.integer (Runtime.evaluate datatypes (Runtime.REnv M.empty)
              (X.erase (CompilerCore.compiledTerm compiled))))
  values <- sequence [eval (bind pat (R.IntLit 7) (ref 1) method (ref 0)),eval (branch boxed 1),
                      eval (branch boxed 0),eval (branch (R.Constructor "Empty") 1)]
  check "variable and constructor do patterns bind only the successful continuation" (values == [7,7,40,40])
  let escaped = R.Local (fixtureBinder 1 "same")
      illegal = bind pat escaped (ref 1) method (ref 0)
  check "Prepared keeps the action's out-of-scope slot separate from the enclosing argument"
    (key illegal /= key (bind pat (ref 0) (ref 1) method (ref 0)))
  rejected <- compile illegal
  case rejected of
    T.Left (T.CompileError _ diagnostic) -> check "future pattern cannot supply the action by spelling"
      (diagnostic == "unbound variable: same")
    T.Right _ -> fail "shared bind captured a future definition while checking its action"

-- The first two equations overlap at AB 0 0. A field and a later
-- argument in each row deliberately disagree with their use-site hints.
equationFieldSlots = do
  let arg i = R.DefaultPattern (T.Just (fixtureBinder i "same"))
      variableRows slot = R.indexedExpr (const "unused") (R.Equations
        [([R.IntPattern 0,arg 3],R.Local (fixtureBinder slot "same")),
         ([R.DefaultPattern T.Nothing,arg 6],R.Local (fixtureBinder 6 "same"))])
  let box = T.DataDecl "Piece" [] [T.ConstructorDecl "AB" [T.Applied "Int" [], T.Applied "Int" []],T.ConstructorDecl "Empty" []]
      field n = fixtureBinder n "field"
      other n = fixtureBinder n "outer"
      row first n selected = ([R.NestedPattern "AB" (if first
            then [R.DefaultPattern (T.Just (field n)), R.IntPattern 0]
            else [R.IntPattern 0, R.DefaultPattern (T.Just (field n))]),
          R.DefaultPattern (T.Just (other (n+1)))], R.Local (fixtureBinder selected "wrong"))
      fallback = ([R.DefaultPattern T.Nothing,R.DefaultPattern (T.Just (other 4))],R.IntLit 77)
      table swapped slot = R.indexedExpr (const "unused") (R.Equations
        ((if swapped then reverse else id) [row True 0 slot,row False 2 3] ++ [fallback]))
      argument a b = T.SApp (T.SApp (T.SConstructor "AB") (T.SIntLit a)) (T.SIntLit b)
  env <- expect (Open.environment [box])
  let datatypes = Open.dataEnvironment env
      evaluateRow rows subject = do
        lowered <- expect (Surface.lowerExpressionWithData datatypes rows)
        let expr = T.SApp (T.SApp lowered subject) (T.SIntLit 50)
        compiled <- case CompilerCore.finishFileCompilation (T.SProgram [box] expr,M.empty) of
          T.Left (T.CompileError _ diagnostic) -> fail (HostText.unpack diagnostic)
          T.Right result -> pure (CompilerCore.compiledTerm result)
        pure (Runtime.integer (Runtime.evaluate datatypes (Runtime.REnv M.empty) (X.erase compiled)))
      run rows a b = evaluateRow rows (argument a b) >>= expect
  let outer = fixtureBinder 2 "same"
      inner = fixtureBinder 5 "same"
      fallback = R.DefaultPattern T.Nothing
      inside = R.Equations [([R.IntPattern 0],R.Local outer),([fallback],R.Local inner)]
      nested = R.Equations [([fallback],R.Lam outer T.Nothing (R.Lam inner T.Nothing inside))]
  case R.indexedExpr (const "unused") nested of
    T.SEquations [(_,T.SLocalLambda _ _ (T.SLocalLambda _ _ (T.SEquations
      [(_,T.SLocalUse (T.Binder a _)),(_,T.SLocalUse (T.Binder b _))])))] ->
        check "nested equations keep enclosing slots even when the row patterns bind nothing"
          (V.toInt a == 2 && V.toInt b == 5)
    _ -> fail "an equation matrix erased its enclosing lexical scope"
  let canonical = Q.canonicalExpressionReading True [] id M.empty 0 M.empty 0
  case canonical (R.indexedExpr (const "unused") nested) of
    T.SEquations [(_,T.SLam a _ (T.SLam b _ (T.SEquations [(_,T.SVar x),(_,T.SVar y)])))] ->
      check "each nested equation key preserves the enclosing capture"
        (a == "local:0" && b == "local:1" && x == a && y == b)
    _ -> fail "nested equation lost an enclosing binder in its cache key"
  let withField = R.Lam outer T.Nothing (R.Equations
        [([R.DefaultPattern (T.Just inner)],R.App (R.Local outer) (R.Local inner))])
      eraseNames = Desugar.namedLocalFunction . R.indexedExpr (const "unused")
  case (eraseNames nested,eraseNames withField) of
    (T.SEquations [(_,T.SLam a _ (T.SLam b _ (T.SEquations [(_,T.SVar x),(_,T.SVar y)])))],
     T.SLam c _ (T.SEquations [([T.SDefaultPattern (T.Just d)],T.SApp (T.SVar fun) (T.SVar arg))])) ->
      check "named projection preserves enclosing and row captures with identical hints"
        (a /= b && x == a && y == b && c /= d && fun == c && arg == d)
    _ -> fail "nested equation changed shape in named projection"
  ordinary <- evaluateRow (variableRows 3) (T.SIntLit 0) >>= expect
  check "a variable argument beside a literal reads its own row" (ordinary == 50)
  stray <- expect (Surface.lowerExpressionWithData datatypes (variableRows 6))
  case CompilerCore.finishFileCompilation (T.SProgram [box] stray,M.empty) of
    T.Left (T.CompileError _ msg) -> check "another row's slot is out of scope despite an identical spelling"
      (msg == "unbound variable: same")
    T.Right _ -> fail "literal equation captured its sibling's argument"
  case table False 0 of
    T.SEquations (([T.SNestedPattern _ [T.SLocalVariablePattern (T.Binder defined _),_],_],
                    T.SLocalUse (T.Binder used _)):_) ->
      check "matrix preparation retains the first row field definition and selected occurrence"
        (V.toInt used == 0 && V.toInt defined == 0)
    _ -> fail "resolved equation field was projected before matrix specialization"
  let fieldOrFallback slot = R.indexedExpr (const "unused") (R.Equations
        [([R.ConstructorPattern "AB" [T.Just (field 0),T.Nothing]],R.Local (field slot)),
         ([R.DefaultPattern (T.Just (field 1))],R.IntLit 0)])
      canonical expr = Q.encodeExpression (Q.canonicalExpressionReading True [] id M.empty 0 M.empty 0 expr)
  check "the Prepared original distinguishes the sibling slot even with the same spelling"
    (canonical (fieldOrFallback 0) /= canonical (fieldOrFallback 1))
  invalid <- expect (Surface.lowerExpressionWithData datatypes (fieldOrFallback 1))
  case CompilerCore.finishFileCompilation (T.SProgram [box] (T.SApp invalid (argument 7 9)),M.empty) of
    T.Left (T.CompileError _ diagnostic) -> check "a sibling equation cannot supply an unbound field slot"
      (diagnostic == "unbound variable: field")
    T.Right _ -> fail "the occurrence captured a same-spelling field in the wrong equation"
  results <- sequence [run (table False 0) 0 0, run (table True 0) 0 0,
                       run (table False 0) 6 0, run (table False 1) 6 0,
                       run (table False 0) 4 2]
  check "overlapping rows preserve priority, field selection and the fallback" (results == [0,50,6,50,77])
  let whole = fixtureBinder 5 "whole"
      first = fixtureBinder 6 "first"
      second = fixtureBinder 7 "second"
      outer = fixtureBinder 8 "outer"
      fields = R.ConstructorPattern "AB" [T.Just first,T.Just second]
      namedFields = T.SConstructorPattern "AB" [T.Just "first",T.Just "second"]
      namedOuter = T.SDefaultPattern (T.Just "outer")
      indexed p slot = R.indexedExpr (const "unused") (R.Equations
        [([p,R.DefaultPattern (T.Just outer)],R.Local (fixtureBinder slot "wrong-occurrence"))])
      checkProjection p namedPattern slot expected = do
        let expr = indexed p slot
            named = T.SEquations [([namedPattern,namedOuter],T.SVar expected)]
            encoded e = Wire.encode Wire.defaultLimits 8 [Structure.toSExpr e] >>= expect
        actualBytes <- encoded expr
        expectedBytes <- encoded named
        sameBytes <- P.byteArrayEqual actualBytes expectedBytes
        exprWire <- expect (Structure.fromSExpr (Structure.toSExpr expr))
        check "equation alias and delayed fields round-trip losslessly and select the resolved slot in named query encoding"
          (not sameBytes && Q.encodeExpression expr == Q.encodeExpression named &&
           Equality.eqSExprBits expr exprWire && Equality.eqSExprBits exprWire expr)
  mapM_ (\(slot,n) -> checkProjection (R.AsPattern whole fields)
                      (T.SAsPattern "whole" namedFields) slot n)
        [(5,"whole"),(6,"first"),(7,"second"),(8,"outer")]
  mapM_ (\(slot,n) -> checkProjection (R.LazyPattern fields)
                      (T.SLazyPattern namedFields) slot n)
        [(6,"first"),(7,"second"),(8,"outer")]
  let aliasRows slot = R.indexedExpr (const "unused") (R.Equations
        [([R.AsPattern whole fields,R.DefaultPattern (T.Just outer)],R.Local (fixtureBinder slot "outer")),
         ([R.ConstructorPattern "Empty" [],R.DefaultPattern T.Nothing],R.IntLit 91)])
  aliasValues <- mapM (\slot -> run (aliasRows slot) 7 9) [6,7,8]
  check "normalizing an as-pattern keeps fields and the outside argument distinct" (aliasValues == [7,9,50])
  let delayed slot = indexed (R.LazyPattern (R.AsPattern whole fields)) slot
  delayedValues <- mapM (\slot -> run (delayed slot) 7 9) [6,7,8]
  check "delayed tuple projections preserve field order and the outer argument" (delayedValues == [7,9,50])
  ignored <- evaluateRow (delayed 8) (T.SConstructor "Empty") >>= expect
  demanded <- evaluateRow (delayed 7) (T.SConstructor "Empty")
  check "only a demanded mismatching lazy field reports the irrefutable-pattern error"
    (ignored == 50 && case demanded of { T.Left msg -> msg == "Irrefutable pattern failed"; _ -> False })

p0AuditRegressions directory = do
  createDirectoryIfMissing True directory
  let b n = fixtureBinder n "x"
      evalInt expr = do
        checked <- case CompilerCore.finishFileCompilation (T.SProgram [] expr, M.empty) of
          T.Right v -> pure v
          T.Left e -> fail (HostText.unpack (CompilerCore.prettyError e))
        let term = Checked.term (CompilerCore.checkedTerm checked)
        (env, _) <- expect (Runtime.prepare False term)
        val <- expect (Runtime.evaluate env (Runtime.REnv M.empty) (X.erase term))
        case val of
          Runtime.RInteger n -> pure n
          _ -> fail "expected integer evaluation result"
      pick n = T.SLocalLambda (b 0) T.Nothing
        (T.SLocalLambda (b 1) T.Nothing
          (T.SLam "tmp" T.Nothing (T.SLocalUse (b n))))
      pickSrc n = T.SLocalLambda (b 0) T.Nothing
        (T.SLocalLambda (b 1) T.Nothing
          (T.SSourceDefinition (T.SLocalUse (b n))))
      pickLet n = T.SLocalLambda (b 0) T.Nothing
        (T.SLocalLambda (b 1) T.Nothing
          (T.SLet "tmp" (T.SIntLit 0) (T.SLocalUse (b n))))
      ds = ["d0","d1","d2","d3","d4","d5","d6","d7"]
      withDicts n = T.SBindDictionaries ds
        (T.SLocalLambda (b n) T.Nothing (T.SApplyDictionaries (T.LocalRef (b n)) ds))
      withWanted n = T.SLocalLambda (b n) T.Nothing
        (T.SWantedScope "C" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 0))
          [(T.GivenEvidence, T.LocalRef (b n))]))
      withWantedRefs n = T.SLocalLambda (b n) T.Nothing
        (T.SWantedRefs "C" [(T.GivenEvidence, T.LocalRef (b n))])
      freeLocal n = T.SApplyDictionaries (T.LocalRef (b n)) []
      app3 e = T.SApp (T.SApp (T.SApp e (T.SIntLit 35)) (T.SIntLit 11)) (T.SIntLit 0)
      app2 e = T.SApp (T.SApp e (T.SIntLit 35)) (T.SIntLit 11)

  -- P0-1: Prepared digest preserves active local slots across mixed wrappers and never leaks raw BinderId
  let spec = Crate.CrateSpec "audit" "Main" T.NoImplicitPrelude [] [] "" ""
  raw <- expect (Parser.parseModule "Main.emlf" "module Main where\nf = \\x -> case x of { 0 -> x; _ -> x }\nmain = f 7\n")
  cleaned <- expect (Separate.cleanParsedReserving False raw)
  plan <- expect (Crate.prepareFileCrate (\_ _ _ _ p _ _ -> p) spec [] [cleaned])
  (_, open) <- expect (Source.protectedQueryPlanReading D.fileDeclarationOccurrences plan M.empty)
  (checked, steps) <- expect (open M.empty)
  let owner = Artifact.definitionName "audit" (Modules.Entity "Main" "f" Modules.Value)
      fStep = case [st | st@(ids, _) <- steps, any (\i -> Source.declName (Source.checkedScope checked) i == owner) ids] of
        st:_ -> st
        [] -> error "missing f step in p0AuditRegressions"
  prepared0 <- expect (snd fStep checked)
  (slot, _) <- expect (Source.slotPreparedWith (D.fileLastValueOccurrences False) checked (fst fStep) prepared0)
  let groupFor term = let rows = [(owner, T.Nothing, term)]
                      in Source.PreparedGroup rows rows [] M.empty [(owner, [], False)] T.Nothing []
      digest term = fst (CG.preparedReading True
        (Q.referenceTableReading (D.fileLastValueOccurrences True))
        CG.hashPrepared T.Nothing slot (groupFor term)) >>= expect

  v0 <- evalInt (app3 (pick 0))
  v1 <- evalInt (app3 (pick 1))
  check "pick 0 and pick 1 evaluate to 35 and 11" (v0 == 35 && v1 == 11)
  h0 <- digest (pick 0)
  h1 <- digest (pick 1)
  check "Prepared digest separates distinct local captures across SLam" (h0 /= h1)
  hs0 <- digest (pickSrc 0)
  hs1 <- digest (pickSrc 1)
  check "Prepared digest separates distinct local captures across SSourceDefinition" (hs0 /= hs1)
  hl0 <- digest (pickLet 0)
  hl1 <- digest (pickLet 1)
  check "Prepared digest separates distinct local captures across SLet" (hl0 /= hl1)
  hd1 <- digest (withDicts 1)
  hd77 <- digest (withDicts 77)
  check "Prepared digest is invariant to binder slot numbers in SBindDictionaries/SApplyDictionaries" (hd1 == hd77)
  hw1 <- digest (withWanted 1)
  hw77 <- digest (withWanted 77)
  check "Prepared digest is invariant to binder slot numbers in SWantedScope" (hw1 == hw77)
  hwr1 <- digest (withWantedRefs 1)
  hwr77 <- digest (withWantedRefs 77)
  check "Prepared digest is invariant to binder slot numbers in SWantedRefs" (hwr1 == hwr77)
  hf1 <- digest (freeLocal 1)
  hf77 <- digest (freeLocal 77)
  check "unbound LocalRef canonicalizes deterministically without raw slot numbers" (hf1 == hf77)

  -- P0-1 cold/warm cache isolation for pick 0 vs pick 1 in a shared query cache
  let cacheDir = fromString (directory ++ "/pick-cache")
      compilePick n = do
        let syms = D.symbols [("pick", False)]
            pickId = head (V.indices (D.symbolNodes syms))
            term = R.Lam (b 0) T.Nothing (R.Lam (b 1) T.Nothing
              (R.App (R.Lam (fixtureBinder 2 "tmp") T.Nothing (R.Local (b n))) (R.IntLit 0)))
            rows = D.BoundValues syms [D.Bound pickId T.Nothing term]
            (bodyE, makeGraph) = Source.filePlanParts rows
        body <- expect bodyE
        p <- expect (Source.filePlanFromBody M.empty body makeGraph M.empty [] [] [] [] (D.indexedScopes syms [(pickId, IS.empty)]) [])
        -- Inject pick n directly via NamedPlan to test mixed SLocalLambda + SLam through actual CG.compileFile
        pMixed <- expect (Source.prepareSourcePlan M.empty [] [] [] (M.singleton "pick" IS.empty) [] [("pick", T.Nothing, pick n)])
        let chosenPlan = case pMixed of { T.Just pm -> pm; T.Nothing -> p }
        CG.compileFile True "p0-pick" "p0-pick-compiler" cacheDir [] M.empty chosenPlan >>= expect
  st0 <- compilePick 0
  let (fs0, rep0, _, sess0) = CG.checkedResult st0
  _ <- G.publish sess0 >>= expect
  st1 <- compilePick 1
  let (fs1, rep1, _, sess1) = CG.checkedResult st1
  _ <- G.publish sess1 >>= expect
  st1Warm <- compilePick 1
  let (_, rep1Warm, _, _) = CG.checkedResult st1Warm
  check "mixed SLocalLambda/SLam cache never aliases pick 0 with pick 1 and reuses pick 1 warm"
    (Q.inferredCount rep0 == 1 && Q.reusedCount rep0 == 0 &&
     Q.inferredCount rep1 == 1 && Q.reusedCount rep1 == 0 &&
     Q.inferredCount rep1Warm == 0 && Q.reusedCount rep1Warm == 1 &&
     length fs0 == 1 && length fs1 == 1)

  -- P0-2: Capture-avoiding Desugar.namedLocalFunction / ArtifactStructure / SourceEquality / BuiltinPreludeLiteral
  let mixed = T.SLocalLambda (b 0) T.Nothing (T.SLam "x" T.Nothing (T.SLocalUse (b 0)))
      innerOnly = T.SLam "x" T.Nothing (T.SLam "x" T.Nothing (T.SVar "x"))
      mixedLet = T.SLocalLambda (b 0) T.Nothing (T.SLet "x" (T.SIntLit 11) (T.SLocalUse (b 0)))
      mixedCase = T.SLocalLambda (b 0) T.Nothing
        (T.SCase (T.SIntLit 11) [T.SAlternative (T.SDefaultPattern (T.Just "x")) (T.SLocalUse (b 0))])
  decoded <- expect (Structure.fromSExpr (Structure.toSExpr mixed))
  vOrig <- evalInt (app2 mixed)
  vDec <- evalInt (app2 decoded)
  check "ArtifactStructure roundtrip preserves outer local capture across inner SLam" (vOrig == 35 && vDec == 35)
  check "SourceEquality distinguishes outer local capture from inner SLam capture" (not (Equality.eqSExpr mixed innerOnly))
  check "BuiltinPreludeLiteral distinguishes outer local capture from inner SLam capture"
    (PreludeLiteral.sourceExpression mixed /= PreludeLiteral.sourceExpression innerOnly)
  decodedLet <- expect (Structure.fromSExpr (Structure.toSExpr mixedLet))
  vLet <- evalInt (T.SApp decodedLet (T.SIntLit 35))
  check "ArtifactStructure roundtrip preserves outer local capture across inner SLet" (vLet == 35)
  decodedCase <- expect (Structure.fromSExpr (Structure.toSExpr mixedCase))
  vCase <- evalInt (T.SApp decodedCase (T.SIntLit 35))
  check "ArtifactStructure roundtrip preserves outer local capture across inner named SCase" (vCase == 35)

  -- P0-3: ordinaryRecursiveSource and methodScopeReads cover SLocal* uniformly with named nodes
  raw3 <- expect (Parser.parseModule "Main.emlf" "module Main where\nimport MLF.Primitive (Int)\nf = \\x -> let { g :: Int -> Int; g y = y } in g x\nmain = f 7\n")
  clean3 <- expect (Separate.cleanParsedReserving False raw3)
  plan3 <- expect (Crate.prepareFileCrate (\_ _ _ _ p _ _ -> p) spec [] [clean3])
  let fRow@(_, _, fRhs) = case [r | r@(n, _, _) <- Source.planSourceInputs plan3, n == owner] of
        r:_ -> r
        [] -> error "missing f row in p0AuditRegressions"
      fRowNamed = (owner, T.Nothing, Desugar.namedLocalFunction fRhs)
      localRecSigned = (owner, T.Nothing, T.SLocalRec [(b 0, T.CheckRecursive (T.SAnnotation [] (T.SCon "Int" [])), T.SIntLit 1)] (T.SLocalUse (b 0)))
      localLamQual = (owner, T.Nothing, T.SLocalLambda (b 0) (T.Just (T.SAnnotation [] (T.SQualified [T.SPredicate "C" [T.STVar "a"]] (T.STVar "a")))) (T.SLocalUse (b 0)))
      localOrdinary = (owner, T.Nothing, T.SLocalLambda (b 0) T.Nothing (T.SLocalLet (b 1) (T.SIntLit 1) (T.SLocalUse (b 1))))
  check "ordinaryRecursiveSource rejects local signatures identically for SLocal* and named forms"
    (not (Classes.ordinaryRecursiveSource fRow) &&
     not (Classes.ordinaryRecursiveSource fRowNamed) &&
     not (Classes.ordinaryRecursiveSource localRecSigned) &&
     not (Classes.ordinaryRecursiveSource localLamQual) &&
     Classes.ordinaryRecursiveSource localOrdinary)

  let syms3 = D.symbols [("helper", False), ("dict", False)]
      (helperSlot, dictSlot) = case V.indices (D.symbolNodes syms3) of
        [h, d] -> (h, d)
        _ -> error "expected two symbols in p0AuditRegressions"
      cands3 = Classes.DeclEvidence [(T.InstanceEvidence, T.DeclRef dictSlot "dict")]
      scopes3 = D.indexedScopes syms3 [(helperSlot, cands3)]
      copiedBody = T.SDeclScope [helperSlot] (T.SLet "helper" (T.SSourceDefinition (T.SIntLit 1)) (T.SVar "helper"))
      emptyScope = Classes.DeclEvidence []
      readsNamed = Classes.methodScopeReads scopes3 emptyScope [T.SLam "x" T.Nothing copiedBody]
      readsLocalLam = Classes.methodScopeReads scopes3 emptyScope [T.SLocalLambda (b 0) T.Nothing copiedBody]
      readsLocalLet = Classes.methodScopeReads scopes3 emptyScope [T.SLocalLet (b 0) (T.SIntLit 0) copiedBody]
      readsLocalRec = Classes.methodScopeReads scopes3 emptyScope [T.SLocalRec [(b 0, T.InferRecursive, copiedBody)] (T.SLocalUse (b 0))]
      readsShared = Classes.methodScopeReads scopes3 emptyScope
        [T.SSharedBind (T.SLocalVariablePattern (b 0)) (T.SIntLit 0) copiedBody (T.SIntLit 0) (T.SIntLit 0)]
      readsEqs = Classes.methodScopeReads scopes3 emptyScope [T.SEquations [([T.SLocalVariablePattern (b 0)], copiedBody)]]
  check "methodScopeReads collects identical definition-site candidates across SLam and SLocal*/SSharedBind/SEquations"
    (length readsNamed == 1 &&
     length readsLocalLam == 1 &&
     length readsLocalLet == 1 &&
     length readsLocalRec == 1 &&
     length readsShared == 1 &&
     length readsEqs == 1)

  -- Slice A2 · Residual P0-1a: pattern string hooks resolve in outer scope, not pattern-bound scope
  let p0Span = T.SourceSpan "p" "M" "M.emlf" 1 1 1 2
      p0Origin = CG.SourceOrigin id M.empty 0 M.empty 0
      packWith writer ctx expr = case writer ctx p0Span 0 1048576 expr "header" of
        T.Just bits -> pure bits
        T.Nothing -> fail "packed writer refused Slice A2 fixture"
      packOrigin projected = packWith (CG.packedOriginReading projected) p0Origin
      packWritten projected expr = packWith CG.packedOriginIn CG.WrittenOrigin
        (Q.canonicalExpressionReading projected [] id M.empty 0 M.empty 0 expr)
      fun2 v = T.SLam "u" T.Nothing (T.SLam "v" T.Nothing (T.SBoolLit v))
      hookChoice indexed name = T.SLet "yes" (fun2 True) (T.SLet "no" (fun2 False)
        (T.SLet "convert" (T.SLam "u" T.Nothing (T.SIntLit 0))
          (T.SCase (T.SIntLit 1)
            [T.SAlternative (T.SAsPattern name
               (if indexed
                 then T.SIndexedStringPattern (T.ScalarString "z") (T.LexicalRef name) (T.LexicalRef "convert")
                 else T.SOverloadedStringPattern (T.ScalarString "z") name "convert"))
               (T.SIntLit 35),
             T.SAlternative (T.SDefaultPattern T.Nothing) (T.SIntLit 11)])))
  forM_ [False, True] $ \indexed -> do
    let yesExpr = hookChoice indexed "yes"
        noExpr = hookChoice indexed "no"
    vYes <- evalInt yesExpr
    vNo <- evalInt noExpr
    hYes <- digest yesExpr
    hNo <- digest noExpr
    check "pattern string hook evaluates in outer scope and separates Prepared digests"
      (vYes == 35 && vNo == 11 && hYes /= hNo)
    forM_ [False, True] $ \projected -> do
      pYes <- packOrigin projected yesExpr
      pNo <- packOrigin projected noExpr
      wYes <- packWritten projected yesExpr
      wNo <- packWritten projected noExpr
      check "packed writers separate pattern string hooks and agree with canonical written encoding"
        (pYes /= pNo && pYes == wYes && pNo == wNo)

  -- Slice A2 · Residual P0-1b: packedOriginIn (projected=False) separates free vs bound slots
  let freeLam = T.SLam "x" T.Nothing (T.SLocalUse (b 77))
      boundLam = T.SLam "x" T.Nothing (T.SVar "x")
      dictRef n = T.SLocalLambda (b 0) T.Nothing (T.SApplyDictionaries (T.LocalRef (b n)) [])
  pFree <- packOrigin False freeLam
  pBound <- packOrigin False boundLam
  wFree <- packWritten False freeLam
  pRef0 <- packOrigin False (dictRef 0)
  pRef77 <- packOrigin False (dictRef 77)
  wRef77 <- packWritten False (dictRef 77)
  check "packedOriginIn separates free vs bound local uses and LocalRef and matches canonical written stream"
    (pFree /= pBound && pFree == wFree && pRef0 /= pRef77 && pRef77 == wRef77)

  -- Slice A2 · Residual P0-2: SAsPattern wrapping local-slot patterns, top-level SDo local binds, and multi-construct wire roundtrip
  let mixAsPat = T.SAsPattern "whole" (T.SLocalVariablePattern (b 1))
      aCase = T.SLocalLambda (b 0) T.Nothing (T.SCase (T.SIntLit 11) [T.SAlternative mixAsPat (T.SLocalUse (b 0))])
      iCase = T.SLocalLambda (b 0) T.Nothing (T.SCase (T.SIntLit 11) [T.SAlternative mixAsPat (T.SLocalUse (b 1))])
      fnBinder = fixtureBinder 2 "fn"
      combinedMix = T.SLocalLambda (b 0) T.Nothing (T.SLet "named" (T.SIntLit 4)
        (T.SLocalRec [(fnBinder, T.InferRecursive, T.SLam "unused" T.Nothing
          (T.SDo [T.SDoLet "tmp" T.Nothing (T.SIntLit 9)]
            (T.SCase (T.SIntLit 11) [T.SAlternative mixAsPat (T.SApplyDictionaries (T.LocalRef (b 0)) [])])))]
          (T.SApp (T.SLocalUse fnBinder) (T.SIntLit 8))))
      topLocalDo = T.SDo [T.SDoBind mixAsPat (T.SIntLit 11)] (T.SLocalUse (b 1))
  check "equationBinders and hasPatternSlots recurse through named SAsPattern and SDo"
    (length (Desugar.equationBinders mixAsPat) == 1 && Desugar.hasPatternSlots mixAsPat && Desugar.hasLocalDo [T.SDoBind mixAsPat (T.SIntLit 11)])
  aCaseWire <- expect (Structure.fromSExpr (Structure.toSExpr aCase))
  iCaseWire <- expect (Structure.fromSExpr (Structure.toSExpr iCase))
  vACase <- evalInt (T.SApp aCase (T.SIntLit 35))
  vACaseWire <- evalInt (T.SApp aCaseWire (T.SIntLit 35))
  vICaseWire <- evalInt (T.SApp iCaseWire (T.SIntLit 35))
  check "named SAsPattern wrapping local slot preserves outer capture across ArtifactStructure, SourceEquality, and BuiltinPreludeLiteral"
    (vACase == 35 && vACaseWire == 35 && vICaseWire == 11 &&
     not (Equality.eqSExprBits aCase iCase) &&
     PreludeLiteral.sourceExpression aCase /= PreludeLiteral.sourceExpression iCase)
  pACase <- packOrigin False aCase
  pICase <- packOrigin False iCase
  wACase <- packWritten False aCase
  check "packedOriginIn separates valid SAsPattern local captures and agrees with canonical written stream"
    (pACase /= pICase && pACase == wACase)
  combinedWire <- expect (Structure.fromSExpr (Structure.toSExpr combinedMix))
  vComb <- evalInt (T.SApp combinedMix (T.SIntLit 35))
  vCombWire <- evalInt (T.SApp combinedWire (T.SIntLit 35))
  check "combined SLocalRec/SDoLet/SAsPattern/SApplyDictionaries roundtrip preserves outer capture"
    (vComb == 35 && vCombWire == 35)
  topDoWire <- expect (Structure.fromSExpr (Structure.toSExpr topLocalDo))
  case topDoWire of
    T.SDo [T.SDoBind (T.SAsPattern "whole" (T.SLocalVariablePattern boundBinder)) _] (T.SLocalUse useBinder) ->
      check "top-level SDo with local-slot SDoBind round-trips losslessly"
        (Equality.eqSExprBits topLocalDo topDoWire && Equality.eqBinder boundBinder useBinder)
    _ -> fail "top-level SDo with local-slot SDoBind lost lossless wire shape"

  -- Slice A2 · Residual P0-3: SBindDictionaries, SGivenScope, and managed pattern annotations
  let managedVar = T.SVar "$MLF.Stack.callStack"
      managedTy = T.SQualified [T.SPredicate Classes.callStackPredicate []] (T.SCon "Int" [])
      managedAnn = T.SAnnotation [] managedTy
      namedAnnPat = T.SAsPattern "whole" (T.SAnnotatedPattern "inner" managedAnn)
      localAnnPat = T.SLocalAsPattern (fixtureBinder 0 "whole") (T.SLocalAnnotatedPattern (fixtureBinder 1 "inner") managedAnn)
      expandedDicts = foldr (\n body -> T.SLam n T.Nothing body) managedVar ds
      batchedDicts = T.SBindDictionaries ds managedVar
      emptyGiven = T.SGivenScope [] managedVar
      unboundGiven = T.SGivenScope ["d"] managedVar
      checkSeparate expr = case Classes.lowerSeparateClasses M.empty [] (T.SProgram [] expr) of
        T.Left err -> Left (HostText.unpack err)
        T.Right prog -> case CompilerCore.finishFileCompilation prog of
          T.Left err -> Left (HostText.unpack (CompilerCore.prettyError err))
          T.Right _ -> Right ()
      checkGroup expr = case Inference.compileLoweredGroup "audit" [] [] [("f", T.Nothing, expr)] of
        T.Left err -> Left (HostText.unpack err)
        T.Right _ -> Right ()
  check "managedExpression sees SBindDictionaries, SGivenScope, and managed pattern annotations"
    (Classes.managedExpression batchedDicts &&
     Classes.managedExpression emptyGiven &&
     Classes.managedExpression unboundGiven &&
     Classes.managedExpression (T.SCase (T.SIntLit 1) [T.SAlternative namedAnnPat (T.SIntLit 0)]) &&
     Classes.managedExpression (T.SCase (T.SIntLit 1) [T.SAlternative localAnnPat (T.SIntLit 0)]))
  check "eraseCallSites recurses into SBindDictionaries and SGivenScope"
    (Equality.eqSExpr (Classes.eraseCallSites (T.SBindDictionaries ds (T.SCallSite "site" p0Span (T.SIntLit 1))))
       (T.SBindDictionaries ds (T.SIntLit 1)) &&
     Equality.eqSExpr (Classes.eraseCallSites (T.SGivenScope [] (T.SCallSite "site" p0Span (T.SIntLit 1))))
       (T.SGivenScope [] (T.SIntLit 1)))
  check "lowerSeparateClasses translates $MLF.Stack.callStack identically under SBindDictionaries and SGivenScope"
    (checkSeparate expandedDicts == Right () &&
     checkSeparate batchedDicts == Right () &&
     checkSeparate (T.SLam "arg" T.Nothing batchedDicts) == Right () &&
     checkSeparate emptyGiven == Right () &&
     (case checkSeparate unboundGiven of { Left msg -> isInfixOf "dictionary candidate is out of scope: d" msg; Right _ -> False }))
  check "compileLoweredGroup accepts SBindDictionaries and empty SGivenScope wrapping $MLF.Stack.callStack"
    (checkGroup expandedDicts == Right () &&
     checkGroup batchedDicts == Right () &&
     checkGroup managedVar == Right () &&
     checkGroup emptyGiven == Right ())

  -- Slice A3 · SGivenScope entry capture/validation, capture-avoiding expandWantedScopes across SLocalLet/SLocalRec, and function-position SGivenScope
  let boxDecl = T.DataDecl "BoxD" [] [T.ConstructorDecl "MkBoxD" [T.Applied "Int" []]]
      mkBox n = T.SApp (T.SConstructor "MkBoxD") (T.SIntLit n)
      boxWanted = T.SWantedScope "BoxD" (T.CandidateEnvironment T.GlobalScope [])
      boxField e = T.SCase e [T.SAlternative (T.SConstructorPattern "MkBoxD" [T.Just "payload"]) (T.SVar "payload")]
      givenShadow outer = T.SLet "d" (mkBox 35) (if outer
        then T.SGivenScope ["d"] (T.SLet "d" (mkBox 11) (boxField boxWanted))
        else T.SLet "d" (mkBox 11) (T.SGivenScope ["d"] (boxField boxWanted)))
      givenUnused name = T.SLet "d" (mkBox 35) (T.SGivenScope [name] (T.SIntLit 35))
      evalWithData ds' expr = case CompilerCore.finishFileCompilation (T.SProgram ds' expr, M.empty) of
        T.Left err -> Left (HostText.unpack (CompilerCore.prettyError err))
        T.Right out -> let term = Checked.term (CompilerCore.checkedTerm out) in
          case Runtime.prepare False term of
            T.Left msg -> Left (HostText.unpack msg)
            T.Right (rtEnv, _) -> case Runtime.evaluate rtEnv (Runtime.REnv M.empty) (X.erase term) of
              T.Left msg -> Left (HostText.unpack msg)
              T.Right (Runtime.RInteger n) -> Right n
              T.Right _ -> Left "expected integer"
      runGivenDisk prelowered dir expr = do
        let rows = [("entry", T.Nothing, expr)]
            produce = if prelowered
              then CG.compileLowered True "p0-given" "p0-given-compiler" (fromString dir) [] [boxDecl] rows
              else case Source.prepareSourcePlan M.empty [boxDecl] [] [] (M.singleton "entry" IS.empty) [] rows of
                T.Right (T.Just p) -> CG.compileFile True "p0-given" "p0-given-compiler" (fromString dir) [] M.empty p
                T.Left msg -> pure (T.Left msg)
                _ -> pure (T.Left "not admitted")
        out <- produce
        case out of
          T.Left err -> pure (Left (HostText.unpack err))
          T.Right st -> do
            let (fs, rep, contracts, sess) = CG.checkedResult st
            pub <- G.publish sess
            case pub of
              T.Left err -> pure (Left (HostText.unpack err))
              T.Right _ -> do
                let layouts = M.fromList P.compareString [(Datatypes.datatypeName boxDecl, Artifact.datatypePart boxDecl)]
                    link acc (gid, fr, owners) = do
                      ps <- mapM (\v -> Source.requireDecl (Source.checkedScope contracts) (X.nameHint (fst v))) (Open.parameters fr)
                      Artifact.linkOpenFragment layouts acc (Artifact.IndexedFragment gid fr ps owners)
                (_, linked) <- expect (foldM link (IM.empty, Artifact.FragmentState 0 M.empty [] [] Set.empty) fs)
                let entryFn = fst (M.get P.compareString "entry" (Artifact.fragmentBindings linked))
                checked <- expect (Artifact.finishLinkedState linked (T.XVarTerm entryFn))
                let term = Checked.term checked
                (rtEnv, _) <- expect (Runtime.prepare False term)
                val <- expect (Runtime.evaluate rtEnv (Runtime.REnv M.empty) (X.erase term))
                case val of
                  Runtime.RInteger n -> pure (Right (n, Q.inferredCount rep, Q.reusedCount rep))
                  _ -> fail "expected integer from linked SGivenScope fragment"
      shadowA = givenShadow True
      shadowB = givenShadow False
      unusedValid = givenUnused "d"
      unusedInvalid = givenUnused "missing"
  hShadowA <- digest shadowA
  hShadowB <- digest shadowB
  hUnusedOk <- digest unusedValid
  hUnusedBad <- digest unusedInvalid
  check "SGivenScope entry capture and validation separate Prepared digests"
    (hShadowA /= hShadowB && hUnusedOk /= hUnusedBad)
  forM_ [False, True] $ \projected -> do
    pA <- packOrigin projected shadowA
    pB <- packOrigin projected shadowB
    pOk <- packOrigin projected unusedValid
    pBad <- packOrigin projected unusedInvalid
    check "packed writers separate shadowed and unused SGivenScope frames"
      (pA /= pB && pOk /= pBad)
  forM_ [False, True] $ \prelowered -> do
    let tag = if prelowered then "lowered" else "file"
        abDir = directory ++ "/given-ab-" ++ tag
        baDir = directory ++ "/given-ba-" ++ tag
        invDir = directory ++ "/given-inv-" ++ tag
    rA1 <- runGivenDisk prelowered abDir shadowA
    rA2 <- runGivenDisk prelowered abDir shadowA
    rB <- runGivenDisk prelowered abDir shadowB
    rB1 <- runGivenDisk prelowered baDir shadowB
    rB2 <- runGivenDisk prelowered baDir shadowB
    rA <- runGivenDisk prelowered baDir shadowA
    rOk1 <- runGivenDisk prelowered invDir unusedValid
    rBad <- runGivenDisk prelowered invDir unusedInvalid
    check "SGivenScope disk cache isolates A<->B and rejects out-of-scope unused frames"
      (rA1 == Right (35, 1, 0) && rA2 == Right (35, 0, 1) && rB == Right (11, 1, 0) &&
       rB1 == Right (11, 1, 0) && rB2 == Right (11, 0, 1) && rA == Right (35, 1, 0) &&
       rOk1 == Right (35, 1, 0) &&
       (case rBad of { Left msg -> isInfixOf "dictionary candidate is out of scope: missing" msg; Right _ -> False }))
  shadowAWire <- expect (Structure.fromSExpr (Structure.toSExpr shadowA))
  shadowBWire <- expect (Structure.fromSExpr (Structure.toSExpr shadowB))
  check "expandWantedScopes preserves entry capture across shadowing and distinguishes A/B across consumers"
    (evalWithData [boxDecl] shadowA == Right 35 &&
     evalWithData [boxDecl] shadowB == Right 11 &&
     evalWithData [boxDecl] shadowAWire == Right 35 &&
     evalWithData [boxDecl] shadowBWire == Right 11 &&
     not (Equality.eqSExprBits shadowA shadowB) &&
     PreludeLiteral.sourceExpression shadowA /= PreludeLiteral.sourceExpression shadowB &&
     Q.encodeExpression shadowA /= Q.encodeExpression shadowB)
  let zLocal = fixtureBinder 0 "z"
      sumWanted rhs = T.SApp (T.SApp (T.SPrimitive T.PAddInt) (boxField boxWanted)) rhs
      givenLocalLet = T.SLet "d" (mkBox 35) (T.SGivenScope ["d"] (T.SLocalLet zLocal (T.SIntLit 0) (sumWanted (T.SLocalUse zLocal))))
      givenLocalRec = T.SLet "d" (mkBox 35) (T.SGivenScope ["d"] (T.SLocalRec [(zLocal, T.InferRecursive, T.SIntLit 0)] (sumWanted (T.SLocalUse zLocal))))
  givenLocalLetWire <- expect (Structure.fromSExpr (Structure.toSExpr givenLocalLet))
  givenLocalRecWire <- expect (Structure.fromSExpr (Structure.toSExpr givenLocalRec))
  check "expandWantedScopes traverses SLocalLet and SLocalRec beneath SGivenScope"
    (evalWithData [boxDecl] givenLocalLet == Right 35 &&
     evalWithData [boxDecl] givenLocalLetWire == Right 35 &&
     evalWithData [boxDecl] givenLocalRec == Right 35 &&
     evalWithData [boxDecl] givenLocalRecWire == Right 35)
  let signedStackFn = T.SAnn (T.SLam "x" T.Nothing (T.SVar "x"))
        (T.SAnnotation [] (T.SQualified [T.SPredicate Classes.callStackPredicate []] (T.SArrow (T.SCon "Int" []) (T.SCon "Int" []))))
      evalSeparate ds' expr = case Classes.lowerSeparateClasses M.empty [] (T.SProgram ds' expr) of
        T.Left err -> Left (HostText.unpack err)
        T.Right prog -> case CompilerCore.finishFileCompilation prog of
          T.Left err -> Left (HostText.unpack (CompilerCore.prettyError err))
          T.Right out -> let term = Checked.term (CompilerCore.checkedTerm out) in
            case Runtime.prepare False term of
              T.Left msg -> Left (HostText.unpack msg)
              T.Right (rtEnv, _) -> case Runtime.evaluate rtEnv (Runtime.REnv M.empty) (X.erase term) of
                T.Left msg -> Left (HostText.unpack msg)
                T.Right (Runtime.RInteger n) -> Right n
                T.Right _ -> Left "expected integer"
      checkGroupData ds' expr = case Inference.compileLoweredGroup "audit" [] ds' [("entry", T.Nothing, expr)] of
        T.Left err -> Left (HostText.unpack err)
        T.Right _ -> Right ()
      inGivenCallee f = T.SLet "d" (mkBox 35) (T.SApp f (T.SIntLit 35))
      calleeCases =
        [ inGivenCallee signedStackFn
        , inGivenCallee (T.SGivenScope [] signedStackFn)
        , inGivenCallee (T.SGivenScope ["d"] signedStackFn)
        , inGivenCallee (T.SGivenScope ["d"] (T.SGivenScope [] signedStackFn))
        ]
  check "planQualifiedFunction propagates function-position managed evidence across empty, nonempty, and nested SGivenScope"
    (all (\e -> evalSeparate [boxDecl] e == Right 35 && checkGroupData [boxDecl] e == Right ()) calleeCases)

  -- Slice A4 · SDeclScope domain isolation, straight-line observedGivens, declRenaming, duplicate binder validation, and SDo reserved-operator shadowing
  let declAlias n = T.SLet "d" (mkBox 35) (T.SLet "e" (mkBox 11)
        (T.SDeclScope [V.fromInt 0] (T.SLet n (mkBox 99) (T.SGivenScope [n] (boxField boxWanted)))))
      declD = declAlias "d"
      declE = declAlias "e"
      bindFn = T.SLam "a" T.Nothing (T.SLam "f" T.Nothing (T.SApp (T.SVar "f") (T.SVar "a")))
      deadFail failExpr = T.SSharedBind (T.SDefaultPattern T.Nothing) (T.SIntLit 35) (T.SIntLit 11) bindFn failExpr
      deadCases =
        [ ("dead-frame", deadFail (T.SGivenScope ["missing"] (T.SIntLit 7)))
        , ("dead-wanted", deadFail (boxField (T.SWantedRefs "BoxD" [(T.GivenEvidence, T.LexicalRef "missing")])))
        , ("dead-scope", deadFail (T.SGivenScope ["missing"] (boxField boxWanted)))
        , ("dead-named-wanted", deadFail (boxField (T.SWanted "BoxD" [(T.GivenEvidence, "missing")])))
        ]
  hDeclD <- digest declD
  hDeclE <- digest declE
  check "SDeclScope declaration binder does not alias lexical SGivenScope candidates in Prepared digests"
    (hDeclD /= hDeclE)
  forM_ [False, True] $ \prelowered -> do
    let tag = if prelowered then "lowered" else "file"
        deDir = directory ++ "/decl-alias-" ++ tag
        edDir = directory ++ "/decl-alias-rev-" ++ tag
    rD1 <- runGivenDisk prelowered deDir declD
    rD2 <- runGivenDisk prelowered deDir declD
    rE <- runGivenDisk prelowered deDir declE
    rE1 <- runGivenDisk prelowered edDir declE
    rE2 <- runGivenDisk prelowered edDir declE
    rD <- runGivenDisk prelowered edDir declD
    check "SDeclScope declaration alias stays isolated across A<->B disk cache"
      (rD1 == Right (35, 1, 0) && rD2 == Right (35, 0, 1) && rE == Right (11, 1, 0) &&
       rE1 == Right (11, 1, 0) && rE2 == Right (11, 0, 1) && rD == Right (35, 1, 0))
    forM_ deadCases $ \(label, deadA) -> do
      let deadB = T.SGivenScope ["missing"] deadA
          deadDir = directory ++ "/" ++ label ++ "-" ++ tag
      hA <- digest deadA
      hB <- digest deadB
      rA1 <- runGivenDisk prelowered deadDir deadA
      rA2 <- runGivenDisk prelowered deadDir deadA
      rB <- runGivenDisk prelowered deadDir deadB
      check ("unreachable SSharedBind failure branch never elides outer SGivenScope (" ++ label ++ ")")
        (hA /= hB && rA1 == Right (11, 1, 0) && rA2 == Right (11, 0, 1) &&
         (case rB of { Left msg -> isInfixOf "dictionary candidate is out of scope: missing" msg; Right _ -> False }))
  let declWire n = T.SLet n (mkBox 35) (T.SGivenScope [n]
        (T.SDeclScope [V.fromInt 0] (T.SLet n (mkBox 11) (boxField (T.SGlobal (V.fromInt 0) n)))))
      declCombined n = T.SLet n (mkBox 35) (T.SGivenScope [n]
        (T.SDeclScope [V.fromInt 0] (T.SLet n (mkBox 11)
          (T.SApp (T.SApp (T.SPrimitive T.PAddInt) (boxField boxWanted)) (boxField (T.SGlobal (V.fromInt 0) n))))))
  forM_ ["d", owner] $ \n -> do
    dw <- expect (Structure.fromSExpr (Structure.toSExpr (declWire n)))
    cw <- expect (Structure.fromSExpr (Structure.toSExpr (declCombined n)))
    check "expandWantedScopes tracks declRenaming independently and updates SGlobal spellings"
      (evalWithData [boxDecl] (declWire n) == Right 11 &&
       evalWithData [boxDecl] dw == Right 11 &&
       evalWithData [boxDecl] (declCombined n) == Right 46 &&
       evalWithData [boxDecl] cw == Right 46)
  let pairDecl = T.DataDecl "PairD" [] [T.ConstructorDecl "MkPairD" [T.Applied "Int" [], T.Applied "Int" []]]
      pairVal = T.SApp (T.SApp (T.SConstructor "MkPairD") (T.SIntLit 35)) (T.SIntLit 11)
      dupFields = T.SGivenScope [] (T.SCase pairVal [T.SAlternative (T.SConstructorPattern "MkPairD" [T.Just "x", T.Just "x"]) (T.SVar "x")])
      dupAs = T.SGivenScope [] (T.SCase pairVal [T.SAlternative (T.SAsPattern "x" (T.SConstructorPattern "MkPairD" [T.Just "x", T.Nothing])) (T.SVar "x")])
      dupRec = T.SGivenScope [] (T.SLetRec [("x", T.InferRecursive, T.SIntLit 35), ("x", T.InferRecursive, T.SIntLit 11)] (T.SVar "x"))
      hasErr needle e = case evalWithData [pairDecl] e of { Left msg -> isInfixOf needle msg; Right _ -> False }
  dupFieldsW <- expect (Structure.fromSExpr (Structure.toSExpr dupFields))
  dupAsW <- expect (Structure.fromSExpr (Structure.toSExpr dupAs))
  dupRecW <- expect (Structure.fromSExpr (Structure.toSExpr dupRec))
  check "expandWantedScopes preserves duplicate pattern and recursive binder rejections"
    (hasErr "duplicate pattern variable" dupFields && hasErr "duplicate pattern variable" dupFieldsW &&
     hasErr "duplicate pattern variable" dupAs && hasErr "duplicate pattern variable" dupAsW &&
     hasErr "duplicate recursive binder" dupRec && hasErr "duplicate recursive binder" dupRecW)
  let impDo op body = T.SLet op (mkBox 35) (T.SGivenScope [op]
        (T.SLet op (T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SIntLit 11))) body))
      impThen = impDo "$MLF.Primitive.>>" (T.SApp (T.SApp (T.SPrimitive T.PAddInt) (boxField boxWanted)) (T.SDo [T.SDoThen (T.SIntLit 1)] (T.SIntLit 2)))
      impBind = impDo "$MLF.Primitive.>>=" (T.SApp (T.SApp (T.SPrimitive T.PAddInt) (boxField boxWanted)) (T.SDo [T.SDoBind (T.SDefaultPattern T.Nothing) (T.SIntLit 1)] (T.SIntLit 2)))
      impUnused = impDo "$MLF.Primitive.>>" (T.SDo [T.SDoThen (T.SIntLit 1)] (T.SIntLit 2))
  impThenW <- expect (Structure.fromSExpr (Structure.toSExpr impThen))
  impBindW <- expect (Structure.fromSExpr (Structure.toSExpr impBind))
  impUnusedW <- expect (Structure.fromSExpr (Structure.toSExpr impUnused))
  check "expandWantedScopes preserves SDo implicit reserved operators under active SGivenScope shadowing"
    (evalWithData [boxDecl] impThen == Right 46 && evalWithData [boxDecl] impThenW == Right 46 &&
     evalWithData [boxDecl] impBind == Right 46 && evalWithData [boxDecl] impBindW == Right 46 &&
     evalWithData [boxDecl] impUnused == Right 11 && evalWithData [boxDecl] impUnusedW == Right 11)

  -- Slice A5 · capture-free SDeclScope erasure (ArtifactStructure + BuiltinPreludeLiteral) and DeclId-keyed recursive declaration groups
  let boxAnn = T.SAnnotation [] (T.SCon "BoxD" [])
      scopedKind kind n payload rhs = case kind of
        "let" -> T.SDeclScope [V.fromInt 0] (T.SLet n payload rhs)
        "lambda" -> T.SApp (T.SDeclScope [V.fromInt 0] (T.SLam n T.Nothing rhs)) payload
        "annotated-lambda" -> T.SApp (T.SDeclScope [V.fromInt 0] (T.SLam n (T.Just boxAnn) rhs)) payload
        "rec" -> T.SDeclScope [V.fromInt 0] (T.SLetRec [(n, T.InferRecursive, payload)] rhs)
        _ -> T.SDeclScope [V.fromInt 0] (T.SLetRec [(n, T.CheckRecursive boxAnn, payload)] rhs)
      lateKinds = ["let", "lambda", "annotated-lambda", "rec", "checked-rec"]
      lateFrame outer kind n same =
        let inner = scopedKind kind (if same then n else "otherDecl") (mkBox 99) (T.SGivenScope [n] (boxField boxWanted))
        in T.SLet "unrelated" (mkBox 7) (T.SLet n (mkBox 35) (if outer then T.SGivenScope ["unrelated"] inner else inner))
      roundtripSchema8 expr = do
        encoded <- expect =<< Wire.encode Wire.defaultLimits 8 [Structure.toSExpr expr]
        roots <- expect =<< Wire.decode Wire.defaultLimits 8 encoded
        case roots of
          [root] -> do
            decoded <- expect (Structure.fromSExpr root)
            pure (encoded, decoded)
          _ -> fail "expected single schema-8 expression root"
  forM_ lateKinds $ \kind ->
    forM_ [False, True] $ \outer ->
      forM_ ["d", owner] $ \n ->
        forM_ [False, True] $ \same -> do
          let term = lateFrame outer kind n same
          (_, wireTerm) <- roundtripSchema8 term
          check ("eraseDeclScopes preserves late-frame SGivenScope across " ++ kind)
            (evalWithData [boxDecl] term == Right 35 &&
             evalWithData [boxDecl] wireTerm == Right 35)
  forM_ ["d", owner] $ \n -> do
    let closedA = T.SLet n (mkBox 35) (T.SDeclScope [V.fromInt 0] (T.SLet n (mkBox 99) (T.SGivenScope [n] (boxField boxWanted))))
        closedB = T.SLet n (mkBox 35) (T.SLet n (mkBox 99) (T.SGivenScope [n] (boxField boxWanted)))
    (bytesA, wireA) <- roundtripSchema8 closedA
    (bytesB, wireB) <- roundtripSchema8 closedB
    sameBytes <- P.byteArrayEqual bytesA bytesB
    check "SDeclScope vs lexical let separates schema-8 bytes, decoded values, and BuiltinPreludeLiteral.sourceExpression"
      (evalWithData [boxDecl] closedA == Right 35 &&
       evalWithData [boxDecl] closedB == Right 99 &&
       evalWithData [boxDecl] wireA == Right 35 &&
       evalWithData [boxDecl] wireB == Right 99 &&
       not sameBytes &&
       not (Equality.eqSExprBits closedA closedB) &&
       PreludeLiteral.sourceExpression closedA /= PreludeLiteral.sourceExpression closedB)
  let noGivenForward = T.SLet "d" (T.SIntLit 35)
        (T.SDeclScope [V.fromInt 0] (T.SLet "d" (T.SIntLit 99) (T.SVar "d")))
      noGivenReverse = T.SDeclScope [V.fromInt 0]
        (T.SLet "d" (T.SIntLit 99) (T.SLet "d" (T.SIntLit 35) (T.SGlobal (V.fromInt 0) "d")))
      noGivenNested = T.SDeclScope [V.fromInt 0]
        (T.SLet "d" (T.SIntLit 99)
          (T.SDeclScope [V.fromInt 1]
            (T.SLet "d" (T.SIntLit 35)
              (T.SApp (T.SApp (T.SPrimitive T.PAddInt) (T.SGlobal (V.fromInt 0) "d")) (T.SGlobal (V.fromInt 1) "d")))))
      seqFn = T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SVar "b"))
      noGivenDo = T.SLet "$MLF.Primitive.>>" seqFn
        (T.SDeclScope [V.fromInt 0]
          (T.SLet "$MLF.Primitive.>>" (T.SIntLit 99) (T.SDo [T.SDoThen (T.SIntLit 1)] (T.SIntLit 2))))
  (_, noGivenForwardW) <- roundtripSchema8 noGivenForward
  (_, noGivenReverseW) <- roundtripSchema8 noGivenReverse
  (_, noGivenNestedW) <- roundtripSchema8 noGivenNested
  (_, noGivenDoW) <- roundtripSchema8 noGivenDo
  check "eraseDeclScopes prevents bidirectional, nested, and SDo capture without SGivenScope"
    (evalWithData [] noGivenForward == Right 35 && evalWithData [] noGivenForwardW == Right 35 &&
     evalWithData [] noGivenReverse == Right 99 && evalWithData [] noGivenReverseW == Right 99 &&
     evalWithData [] noGivenNested == Right 134 && evalWithData [] noGivenNestedW == Right 134 &&
     evalWithData [] noGivenDo == Right 2 && evalWithData [] noGivenDoW == Right 2)
  let sharedDisplayRec wrapGiven which =
        let body = T.SDeclScope [V.fromInt 0, V.fromInt 1]
              (T.SLetRec [("u", T.InferRecursive, T.SIntLit 35), ("u", T.InferRecursive, T.SIntLit 11)]
                (T.SGlobal (V.fromInt which) "u"))
        in if wrapGiven then T.SGivenScope [] body else body
      dupSameSlotRec = T.SDeclScope [V.fromInt 0, V.fromInt 0]
        (T.SLetRec [("u", T.InferRecursive, T.SIntLit 35), ("u", T.InferRecursive, T.SIntLit 11)]
          (T.SGlobal (V.fromInt 0) "u"))
  forM_ [False, True] $ \wrapGiven ->
    forM_ [(0, 35), (1, 11)] $ \(which, expected) -> do
      let term = sharedDisplayRec wrapGiven which
      (_, wireTerm) <- roundtripSchema8 term
      check "distinct DeclId slots sharing a display name in one SLetRec survive wire projection"
        (evalWithData [] term == Right expected && evalWithData [] wireTerm == Right expected)
  (_, dupSameSlotRecW) <- roundtripSchema8 dupSameSlotRec
  check "duplicate same-slot SDeclScope SLetRec preserves invalid declaration binder slots rejection across wire"
    (Equality.eqSExprBits dupSameSlotRec dupSameSlotRecW &&
     hasErr "invalid declaration binder slots" dupSameSlotRec &&
     hasErr "invalid declaration binder slots" dupSameSlotRecW)

  -- Slice A6 · Desugar.namedLocalFunction reserves non-empty SDo implicit operators ($MLF.Primitive.{>>,>>=,fail})
  let thenOp = "$MLF.Primitive.>>"
      bindOp = "$MLF.Primitive.>>="
      failOp = "$MLF.Primitive.fail"
      opLeft = T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SVar "a"))
      opRight = T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SVar "b"))
      fakeBind = T.SLam "a" T.Nothing (T.SLam "f" T.Nothing (T.SIntLit 99))
      failVal n = T.SLam "msg" T.Nothing (T.SIntLit n)
      wrapOp variant b n rhs body = case variant of
        "local-let" -> T.SLocalLet b rhs body
        "local-lambda" -> T.SApp (T.SLocalLambda b T.Nothing body) rhs
        "local-rec" -> T.SLocalRec [(b, T.InferRecursive, rhs)] body
        "local-pattern" -> T.SCase rhs [T.SAlternative (T.SLocalVariablePattern b) body]
        _ -> T.SLet n rhs body
      localDoThen variant =
        let b = fixtureBinder 7 thenOp
        in T.SLet thenOp opRight (T.SDeclScope [V.fromInt 0] (T.SLet "owned" (T.SIntLit 0)
             (wrapOp variant b thenOp opLeft (T.SDo [T.SDoThen (T.SIntLit 41)] (T.SIntLit 11)))))
      localDoBind variant =
        let b = fixtureBinder 7 bindOp
        in T.SLet bindOp bindFn (T.SDeclScope [V.fromInt 0] (T.SLet "owned" (T.SIntLit 0)
             (wrapOp variant b bindOp fakeBind (T.SDo [T.SDoBind (T.SDefaultPattern T.Nothing) (T.SIntLit 41)] (T.SIntLit 11)))))
      localDoFail variant arg =
        let b = fixtureBinder 7 failOp
        in T.SLet bindOp bindFn (T.SLet failOp (failVal 11) (T.SDeclScope [V.fromInt 0] (T.SLet "owned" (T.SIntLit 0)
             (wrapOp variant b failOp (failVal 99) (T.SDo [T.SDoBind (T.SIntPattern 9) (T.SIntLit arg)] (T.SIntLit 31))))))
      evalQual e = evalSeparate [] e
      localVariants = ["local-let", "local-lambda", "local-rec", "local-pattern"]
  forM_ localVariants $ \variant -> do
    let eThen = localDoThen variant
        eBind = localDoBind variant
        eFailHit = localDoFail variant 7
        eFailPass = localDoFail variant 9
    (_, wThen) <- roundtripSchema8 eThen
    (_, wBind) <- roundtripSchema8 eBind
    (_, wFailHit) <- roundtripSchema8 eFailHit
    (_, wFailPass) <- roundtripSchema8 eFailPass
    check ("namedLocalFunction avoids capturing non-empty SDo implicit operators (" ++ variant ++ ")")
      (evalWithData [] eThen == Right 11 && evalWithData [] wThen == Right 11 &&
       evalQual eBind == Right 11 && evalQual wBind == Right 11 &&
       evalQual eFailHit == Right 11 && evalQual wFailHit == Right 11 &&
       evalQual eFailPass == Right 31 && evalQual wFailPass == Right 31)
  let localThenCase = localDoThen "local-let"
      namedThenCase = localDoThen "named-let"
      namedBindCase = localDoBind "named-let"
      namedFailHit = localDoFail "named-let" 7
      activeDeclAndLocal =
        let b = fixtureBinder 7 thenOp
            body = T.SApp (T.SApp (T.SPrimitive T.PAddInt) (T.SGlobal (V.fromInt 0) thenOp))
              (T.SApp (T.SApp (T.SPrimitive T.PAddInt)
                (T.SApp (T.SApp (T.SLocalUse b) (T.SIntLit 5)) (T.SIntLit 7)))
                (T.SDo [T.SDoThen (T.SIntLit 41)] (T.SIntLit 11)))
        in T.SLet thenOp opRight (T.SDeclScope [V.fromInt 0] (T.SLet thenOp (T.SIntLit 35)
             (T.SLocalLet b opLeft body)))
  (localBytes, localThenW) <- roundtripSchema8 localThenCase
  (namedBytes, namedThenW) <- roundtripSchema8 namedThenCase
  (_, namedBindW) <- roundtripSchema8 namedBindCase
  (_, namedFailW) <- roundtripSchema8 namedFailHit
  (_, activeDeclAndLocalW) <- roundtripSchema8 activeDeclAndLocal
  sameLocalNamedBytes <- P.byteArrayEqual localBytes namedBytes
  check "local-slot vs named SDo shadowing separates schema-8 bytes, SourceEquality, and BuiltinPreludeLiteral while preserving named controls"
    (evalWithData [] localThenCase == Right 11 && evalWithData [] localThenW == Right 11 &&
     evalWithData [] namedThenCase == Right 41 && evalWithData [] namedThenW == Right 41 &&
     evalQual namedBindCase == Right 99 && evalQual namedBindW == Right 99 &&
     evalQual namedFailHit == Right 99 && evalQual namedFailW == Right 99 &&
     evalWithData [] activeDeclAndLocal == Right 51 && evalWithData [] activeDeclAndLocalW == Right 51 &&
     not sameLocalNamedBytes &&
     not (Equality.eqSExprBits localThenCase namedThenCase) &&
     PreludeLiteral.sourceExpression localThenCase /= PreludeLiteral.sourceExpression namedThenCase)
  -- Keep implicit frame spelling separate from the execution name chosen for
  -- hygiene. Test the full text as well as a value that survives publication.
  let stackAnn = T.SAnnotation [] (T.SQualified [T.SPredicate Classes.callStackPredicate []]
                   (T.SArrow (T.SCon "Int" []) (T.SCon "MLFCallStack" [])))
      stackFn = T.SSignature (T.SLam "unit" T.Nothing managedVar) stackAnn
      span = T.SourceSpan "p" "M" "M.emlf" 1 1 1 2
      stackCall decl name shadow locate =
        let slot = V.fromInt 0
            binder = fixtureBinder 0 name
            function = if decl then T.SGlobal slot name else T.SLocalUse binder
            call = T.SApp (locate function) (T.SIntLit 1)
            body = if shadow then T.SLet name (T.SIntLit 11) call else call
        in if decl then T.SDeclScope [slot] (T.SLet name stackFn body)
                   else T.SLocalLet binder stackFn body
      prettyStack e = T.SApp (T.SPrimitive T.PTextFromChars)
                        (T.SApp (T.SPrimitive T.PPrettyCallStack) e)
      stackSize = T.SApp (T.SPrimitive T.PStringLength) . prettyStack
      renderStack e = do
        prog <- expect (Classes.lowerSeparateClasses M.empty [] (T.SProgram [] (prettyStack e)))
        compiled <- case CompilerCore.finishFileCompilation prog of
          T.Left err -> fail (HostText.unpack (CompilerCore.prettyError err))
          T.Right result -> pure (CompilerCore.compiledTerm result)
        (rt,_) <- expect (Runtime.prepare False compiled)
        HostText.unpack <$> expect (Runtime.string (Runtime.evaluate rt (Runtime.REnv M.empty) (X.erase compiled)))
      header = "CallStack (from HasCallStack):\n  "
      plainFrame = header ++ "helper, called at <generated>:0:0 in :"
      markedFrame = header ++ "override, called at M.emlf:1:1 in p:M"
      mark = T.SCallSite "override" span
  forM_ [False, True] $ \decl -> do
    let call = stackCall decl "helper" True
    forM_ [(call id,plainFrame), (call mark,markedFrame), (mark (call id),markedFrame)] $ \(e,expected) -> do
      (_,decoded) <- roundtripSchema8 e
      before <- renderStack e
      after <- renderStack decoded
      check "indexed and named scope projection preserve the exact implicit or enclosing explicit stack frame"
        (before == expected && after == expected &&
         PreludeLiteral.sourceExpression e == PreludeLiteral.sourceExpression decoded)
    let intrinsic = "$MLF.Stack.callStack"
        slot = fixtureBinder 7 intrinsic
        integer = if decl then T.SDeclScope [V.fromInt 0] (T.SLet intrinsic (T.SIntLit 35) (T.SGlobal (V.fromInt 0) intrinsic))
                          else T.SLocalLet slot (T.SIntLit 35) (T.SLocalUse slot)
        asInt = T.SApp (T.SApp (T.SPrimitive T.PAddInt) integer) (T.SIntLit 0)
    (_, decoded) <- roundtripSchema8 asInt
    check "an integer slot with the intrinsic display name remains an integer"
      (evalSeparate [] asInt == Right 35 && evalSeparate [] decoded == Right 35)
  let sizeOf name = stackSize (stackCall False name False id)
      labelled n = stackSize (stackCall False "helper" True (T.SCallSite n span))
      bare n = let b = fixtureBinder 5 n in T.SLocalLet b (T.SIntLit 35) (T.SLocalUse b)
  forM_ [(sizeOf "helper", sizeOf "muchLongerHelper", False),
         (labelled "alpha", labelled "different-label", False),
         (bare "helper", bare "muchLongerHelper", True)] $ \(a,b,equal) -> do
    ha <- digest a
    hb <- digest b
    check "Prepared hashes track observable names and preserve ordinary alpha equivalence" ((ha == hb) == equal)
  forM_ [False,True] $ \lowered -> do
    let compareEdit label a b n m = do
          let cache = directory ++ "/a7-" ++ label ++ show lowered
          cold <- runGivenDisk lowered cache a
          warm <- runGivenDisk lowered cache a
          edited <- runGivenDisk lowered cache b
          independent <- runGivenDisk lowered (cache ++ "-cold") b
          check "published cache returns the new stack length and rechecks the edited group"
            (cold == Right (n,1,0) && warm == Right (n,0,1) && edited == Right (m,1,0) && edited == independent)
    compareEdit "hint-ab" (sizeOf "helper") (sizeOf "muchLongerHelper") 71 81
    compareEdit "hint-ba" (sizeOf "muchLongerHelper") (sizeOf "helper") 81 71
    compareEdit "label-ab" (labelled "alpha") (labelled "different-label") 67 77
    compareEdit "label-ba" (labelled "different-label") (labelled "alpha") 77 67
    let raw = stackCall False "helper" True id
    (_, decoded) <- roundtripSchema8 raw
    forM_ [("raw",raw,decoded),("wire",decoded,raw)] $ \(label,a,b) -> do
      let dir = directory ++ "/a7-" ++ label ++ show lowered
      aResult <- runGivenDisk lowered dir (stackSize a)
      bResult <- runGivenDisk lowered dir (stackSize b)
      coldB <- runGivenDisk lowered (dir ++ "-cold") (stackSize b)
      check "schema-8 edits preserve warm and independent cold stack lengths"
        (aResult == Right (71,1,0) && coldB == aResult && fmap (\(n,_,_) -> n) bResult == Right 71)
  let inner = "let { f :: forall a. C a => a -> a; f x = x } in 35"
      moduleFor e = fromString ("module Main where\nclass C a where { m :: a -> Int }\nmain = printInt (" ++ e ++ ")\n")
  forM_ [inner,"let result = (" ++ inner ++ ") in result",
         "let result = (let { f :: forall a. C a => a -> a; f x = if True then x else f x } in 35) in result",
         "let result = ((\\n -> n) (" ++ inner ++ ")) in result",
         "let apply = (\\u -> let result = (" ++ inner ++ ") in result) in apply 0"] $ \e -> do
    compiled <- Compiler.compile "Main.emlf" (moduleFor e)
    case compiled of
      T.Left err -> fail (HostText.unpack (Compiler.prettyError err))
      T.Right result -> check "ordinary source translates nested user-class signatures before kind checking"
        (XT.alphaEq (Compiler.inferredType result) (T.XCon "IO" [T.XCon "()" []]))
  let intTy = T.SCon "Int" []
      charsTy = T.SCon "[]" [T.SCon "Char" []]
      managed ty rhs = T.SSignature rhs (T.SAnnotation [] (T.SQualified [T.SPredicate Classes.callStackPredicate []] ty))
      lam name = T.SLam name T.Nothing
      lit = T.SIntLit
      eqInt = T.SPrimitive T.PEqInt
      wild = T.SDefaultPattern T.Nothing
      valueMatch p v = T.SCase v [T.SAlternative p (lit 35),T.SAlternative wild (lit 11)]
      hookCase decl conversion hint shadow match =
        let binder = fixtureBinder 17 hint
            slot = V.fromInt 0
            method = if decl then T.DeclRef slot hint else T.LocalRef binder
            (eq,conv,rhs) = if conversion
              then (T.LexicalRef "equal",method,managed (T.SArrow charsTy intTy) (lam "s" (stackSize managedVar)))
              else (method,T.LexicalRef "convert",managed (T.SArrow intTy (T.SArrow intTy (T.SCon "Bool" [])))
                     (lam "a" (lam "b" (T.SApp (T.SApp eqInt (T.SVar "a")) (stackSize managedVar)))))
            pat = T.SIndexedStringPattern (T.CharString [120]) eq conv
            body = if shadow then T.SLet hint (lit 19) (match pat) else match pat
        in T.SLet "equal" eqInt (T.SLet "convert" (lam "s" (lit 0))
          (if decl then T.SDeclScope [slot] (T.SLet hint rhs body) else T.SLocalLet binder rhs body))
      wireValue label expected expression = do
        (_,w) <- roundtripSchema8 expression
        let before = evalSeparate [boxDecl] expression
            after = evalSeparate [boxDecl] w
        check (label ++ " " ++ show (before,after))
          (before == Right expected && after == before && PreludeLiteral.sourceExpression expression == PreludeLiteral.sourceExpression w)
      rawDo p n = T.SLet bindOp bindFn (T.SLet failOp (lam "message" (lit 11)) (T.SDo [T.SDoBind p (lit n)] (lit 35)))
      shapes n = [("case",\p -> valueMatch p (lit n)),
                  ("as",\p -> valueMatch (T.SAsPattern "whole" p) (lit n)),
                  ("nested",\p -> valueMatch (T.SNestedPattern "MkBoxD" [p]) (mkBox n)),
                  ("equations",\p -> T.SApp (T.SEquations [([p],lit 35),([wild],lit 11)]) (lit n)),
                  ("shared bind",\p -> T.SSharedBind p (lit n) (lit 35) bindFn (lit 11)),
                  ("do bind",\p -> rawDo p n)]
  forM_ [False,True] $ \decl -> forM_ [False,True] $ \conv -> do
    let sample = hookCase decl conv "helper" True
    forM_ [(71,35),(72,11)] $ \(n,answer) -> forM_ (shapes n) $ \(name,matcher) ->
      wireValue (name ++ " preserves the projected method frame " ++ show (decl,conv,n)) answer (sample matcher)
    -- Demanding the as-bound variable forces the delayed projection.
    wireValue "lazy as-pattern keeps its successful delayed match" 71
      (sample (\p -> T.SCase (lit 71) [T.SAlternative (T.SLazyPattern (T.SAsPattern "v" p)) (T.SVar "v")]))
    wireValue "explicit outer match site wins" 35
      (mark (sample (\p -> valueMatch p (lit (fromIntegral (length markedFrame))))))
    let edit hint = hookCase decl conv hint False (\p -> valueMatch p (lit 71))
        short = edit "helper"
        long = edit "longerHelper"
    shortHash <- digest short
    longHash <- digest long
    check "Prepared includes each observable hook spelling alongside its target" (shortHash /= longHash)
    forM_ [False,True] $ \lowered -> forM_ [(short,long,35,11),(long,short,11,35)] $ \(a,b,x,y) -> do
      let cache = directory ++ "/hook-" ++ show (decl,conv,lowered,x)
      cold <- runGivenDisk lowered cache a
      warm <- runGivenDisk lowered cache a
      edited <- runGivenDisk lowered cache b
      independent <- runGivenDisk lowered (cache ++ "-cold") b
      check "editing only the hook spelling invalidates its group in both directions"
        ([cold,warm,edited,independent] == map Right [(x,1,0),(x,0,1),(y,1,0),(y,1,0)])
  -- A named hook can also be renamed by an active given, with no indexed
  -- pattern in the input. A user's binding may already occupy an alias name.
  let nameHook = "helper"
      occupied = "$MLF.Pattern.hook0"
      namedHook conversion =
        let (equal,convert,rhs) = if conversion
              then ("equal",nameHook,managed (T.SArrow charsTy intTy) (lam "s" (stackSize managedVar)))
              else (nameHook,"convert",managed (T.SArrow intTy (T.SArrow intTy (T.SCon "Bool" [])))
                       (lam "a" (lam "b" (T.SApp (T.SApp eqInt (T.SVar "a")) (stackSize managedVar)))))
            pat = T.SOverloadedStringPattern (T.ScalarString "x") equal convert
            matched = T.SCase (lit 71) [T.SAlternative pat (T.SVar occupied),T.SAlternative wild (lit 11)]
        in T.SLet occupied (lit 35) (T.SLet "equal" eqInt (T.SLet "convert" (lam "s" (lit 0))
             (T.SLet nameHook (lit 19) (T.SGivenScope [nameHook] (T.SLet nameHook rhs matched)))))
      hintOnly hint = T.SLet "conv" (lam "s" (lit 0))
        (T.SDeclScope [V.fromInt 0] (T.SLet nameHook
          (managed (T.SArrow intTy (T.SArrow intTy (T.SCon "Bool" [])))
             (lam "a" (lam "b" (T.SApp (T.SApp eqInt (T.SVar "a")) (stackSize managedVar)))))
          (valueMatch (T.SIndexedStringPattern (T.CharString [120]) (T.DeclRef (V.fromInt 0) hint) (T.LexicalRef "conv")) (lit 71))))
      shortUse = hintOnly nameHook
      longUse = hintOnly "longerHelper"
  forM_ [False,True] $ \conversion -> wireValue "named hook avoids alias capture" 35 (namedHook conversion)
  wireValue "declaration hook reads the occurrence hint" 11 longUse
  check "source equality preserves DeclRef hook hints structurally everywhere"
    (not (Equality.eqSExprBits shortUse longUse) && not (Equality.eqSExprBits (mark shortUse) (mark longUse)))
  let dictionaryArg = "dict"
      method = fixtureBinder 14 "dictionaryMethod"
      applied = T.SLocalLet method (lam "d" (T.SVar "d")) (T.SLet "dictionaryMethod" (lit 11)
        (T.SApplyDictionaries (T.LocalRef method) [dictionaryArg]))
  wireValue "explicit dictionary applications keep their target and ordered arguments" 35
    (T.SLet dictionaryArg (lit 35) (T.SLet "unusedStack" stackFn applied))
  let stackTy = T.SCon "MLFCallStack" []
      rebound name rhs body = T.SLet name (lit 11) (T.SGivenScope [name] (T.SLet name rhs body))
      thenBody = rebound thenOp (managed (T.SArrow intTy (T.SArrow intTy stackTy)) (lam "a" (lam "b" managedVar)))
        (T.SDo [T.SDoThen (lit 1)] (lit 3))
      bindBody = rebound bindOp (managed (T.SArrow intTy (T.SArrow (T.SArrow intTy intTy) stackTy)) (lam "a" (lam "k" managedVar)))
        (T.SDo [T.SDoBind wild (lit 1)] (lit 3))
      onFail body = T.SLet bindOp bindFn (rebound failOp (managed (T.SArrow charsTy stackTy) (lam "msg" managedVar)) body)
      miss = T.SIntPattern 9
      rawFailure = onFail (T.SDo [T.SDoBind miss (lit 1)] managedVar)
      explicitFailure = onFail (T.SSharedBind miss (lit 1) managedVar (T.SVar bindOp)
        (T.SApp (T.SVar failOp) (T.SConstructor "[]")))
      rawFailFrame = header ++ "a do statement, called at <generated>:0:0 in main:<direct-ast>"
  forM_ [(thenOp,thenBody),(bindOp,bindBody),(failOp,explicitFailure)] $ \(op,e) ->
    forM_ [(e,header ++ HostText.unpack op ++ ", called at <generated>:0:0 in :"),(mark e,markedFrame)] $ \(term,frame) -> do
      (_,w) <- roundtripSchema8 term
      before <- renderStack term
      after <- renderStack w
      check ("implicit operator and override retain exact frame " ++ show (HostText.unpack op,before,after)) (before == frame && after == frame)
  forM_ [rawFailure,mark rawFailure] $ \term -> do
    (_,w) <- roundtripSchema8 term
    before <- renderStack term
    after <- renderStack w
    check ("raw do failure retains its inner source location " ++ show (before,after)) (before == rawFailFrame && before == after)

  -- Slice A9 · Phase 1 audit regressions:
  -- (1) duplicate pattern variable & duplicate BinderId rejection across signedData/ground/ordinary
  -- (2) warm query-cache discrimination for duplicate pattern edits vs valid alpha-renaming
  -- (3) schema-8 preservation of duplicate pattern binders and non-capturing unbound local slots
  -- (4) strict lexical / declaration-slot / local-slot domain separation (signed, imports, unsigned)
  -- (5) single-build inferenceTemplateKey separation across SDeclScope vs lexical SLam (plain & SLocalLambda)
  do
    let duoBox = [T.DataDecl "Duo9" ["a"] [T.ConstructorDecl "DuoVal" [T.Parameter "a", T.Parameter "a"]]]
        duoSig = T.SForall T.Flexible "a" T.SBottom (T.SArrow (T.SCon "Duo9" [T.STVar "a"]) (T.STVar "a"))
        duoParam = fixtureBinder 10 "p"
        duoProj one two sel = T.SLocalLambda duoParam T.Nothing (T.SCase (T.SLocalUse duoParam)
          [T.SAlternative (T.SLocalConstructorPattern "DuoVal" [T.Just one, T.Just two]) (T.SLocalUse sel)])
        duoRows rhs = [(V.fromInt 42, ("proj", T.Just (T.SAnnotation [] duoSig), T.SChecked duoSig rhs))]
        runDuoRouted rs = Inference.compileOpenGroupIndexed "a9" [] duoBox rs
        runDuoOrdinary rs = do
          (ps, lowered) <- Inference.prepareIndexedGroup [] duoBox rs
          Inference.finishOpenGroup ps (map snd rs) lowered
        evalDuo res = case res of
          T.Left e -> Left (HostText.unpack e)
          T.Right fr -> case Open.body fr of
            T.XLet fn impl _ ->
              let xt = T.XCon "Int" []
                  pair = T.XApp (T.XApp (T.XConstructor "DuoVal" [xt]) (T.XIntTerm 35)) (T.XIntTerm 11)
                  use = T.XApp (T.XTypeApp (T.XVarTerm fn) (X.typeApplication xt)) pair
                  term = T.XWithData duoBox (T.XLet fn impl use)
              in case Runtime.integer (Runtime.evaluate (Open.dataEnvironment (Open.context fr)) (Runtime.REnv M.empty) (X.erase term)) of
                   T.Right n -> Right n
                   T.Left e -> Left (HostText.unpack e)
            _ -> Left "unexpected fragment"
        b20x = fixtureBinder 20 "x"
        b21y = fixtureBinder 21 "y"
        b21x = fixtureBinder 21 "x"
        b20y = fixtureBinder 20 "y"
    check "signed data projection accepts distinct binders and rejects duplicate spellings and duplicate BinderIds"
      (evalDuo (runDuoRouted (duoRows (duoProj b20x b21y b20x))) == Right 35 &&
       evalDuo (runDuoRouted (duoRows (duoProj b20x b21y b21y))) == Right 11 &&
       evalDuo (runDuoRouted (duoRows (duoProj b20x b21x b20x))) == Left "Inference: duplicate pattern variable" &&
       evalDuo (runDuoRouted (duoRows (duoProj b20x b21x b21x))) == Left "Inference: duplicate pattern variable" &&
       evalDuo (runDuoRouted (duoRows (duoProj b20x b20y b20x))) == Left "Inference: duplicate pattern variable" &&
       evalDuo (runDuoOrdinary (duoRows (duoProj b20x b20y b20x))) == Left "Inference: duplicate pattern variable")
    forM_ [b20x, b21x] $ \sel -> do
      let dupAst = duoProj b20x b21x sel
      (dupBytes, dupWire) <- roundtripSchema8 dupAst
      let legalNamed = T.SLam "p" T.Nothing (T.SCase (T.SVar "p")
            [T.SAlternative (T.SConstructorPattern "DuoVal" [T.Just "x", T.Just "x'"])
              (T.SVar (if V.toInt (case sel of T.Binder i _ -> i) == 20 then "x" else "x'"))])
      (legalBytes, _) <- roundtripSchema8 legalNamed
      sameWire <- P.byteArrayEqual dupBytes legalBytes
      check "schema 8 preserves duplicate local pattern rejection without aliasing legal named ASTs"
        (not sameWire &&
         evalDuo (runDuoOrdinary (duoRows dupWire)) == Left "Inference: duplicate pattern variable" &&
         evalDuo (runDuoRouted (duoRows dupWire)) == Left "Inference: duplicate pattern variable")
    forM_ ["x", "y", "noowner"] $ \hint -> do
      let missingAst = duoProj b20x b21y (fixtureBinder 99 hint)
          namedAst = T.SLam "p" T.Nothing (T.SCase (T.SVar "p")
            [T.SAlternative (T.SConstructorPattern "DuoVal" [T.Just "x", T.Just "y"]) (T.SVar hint)])
      (missBytes, missWire) <- roundtripSchema8 missingAst
      (namedBytes, _) <- roundtripSchema8 namedAst
      sameWire <- P.byteArrayEqual missBytes namedBytes
      check ("schema 8 keeps unbound local slot uncaptured for hint " ++ HostText.unpack hint)
        (not sameWire &&
         case evalDuo (runDuoOrdinary (duoRows missWire)) of { Left msg -> isInfixOf "unbound variable" msg; Right _ -> False } &&
         case evalDuo (runDuoRouted (duoRows missWire)) of { Left msg -> isInfixOf "unbound variable" msg; Right _ -> False })
    let runWarmDuo dir rhs = do
          let sym = D.symbols [("proj", False)]
              gen = D.generatedTable sym [V.fromInt 0] [] [] M.empty
              decl = Inference.IndexedDeclarations duoBox gen
                [(V.fromInt 0, ("proj", T.Just (T.SAnnotation [] duoSig), T.SChecked duoSig rhs))] M.empty
          res <- CG.compileLoweredIn decl True "file" "a9-warm" (fromString dir) []
          case res of
            T.Left e -> pure (Left (HostText.unpack e))
            T.Right st -> do
              let (_, counts, _, sess) = CG.checkedResult st
              _ <- G.publish sess >>= expect
              pure (Right (Q.inferredCount counts, Q.reusedCount counts))
        warmDir = directory ++ "/a9-warm-dup"
    w1 <- runWarmDuo warmDir (duoProj b20x b21y b21y)
    w2 <- runWarmDuo warmDir (duoProj (fixtureBinder 20 "a") (fixtureBinder 21 "b") (fixtureBinder 21 "b"))
    w3 <- runWarmDuo warmDir (duoProj b20x b21x b21x)
    w4 <- runWarmDuo warmDir (duoProj b20x b21y b20x)
    check "warm query cache reuses valid alpha-renamed pattern and rejects duplicate-spelling edits"
      (w1 == Right (1, 0) && w2 == Right (0, 1) &&
       w3 == Left "Inference: duplicate pattern variable" && w4 == Right (1, 0))
    let boolTy = T.SCon "Bool" []
        xt = T.XCon "Int" []
        monoSig = T.SArrow intTy (T.SArrow intTy (T.SArrow boolTy intTy))
        polySig = T.SForall T.Flexible "a" T.SBottom (T.SArrow (T.STVar "a") (T.SArrow (T.STVar "a") (T.SArrow boolTy (T.STVar "a"))))
        triBody ref = T.SLam "x" T.Nothing (T.SDeclScope [V.fromInt 9] (T.SLam "x" T.Nothing
          (T.SLocalLambda (fixtureBinder 7 "x") T.Nothing ref)))
        evalTri poly res = case res of
          T.Left e -> Left (HostText.unpack e)
          T.Right fr -> case Open.body fr of
            T.XLet fn impl _ ->
              let fterm = if poly then T.XTypeApp (T.XVarTerm fn) (X.typeApplication xt) else T.XVarTerm fn
                  app = T.XApp (T.XApp (T.XApp fterm (T.XIntTerm 35)) (T.XIntTerm 11)) (T.XBoolTerm True)
                  t = T.XLet fn impl app
              in case Runtime.integer (Runtime.evaluate (Open.dataEnvironment (Open.context fr)) (Runtime.REnv M.empty) (X.erase t)) of
                   T.Right n -> Right n
                   T.Left e -> Left (HostText.unpack e)
            _ -> Left "unexpected fragment"
    forM_ [(False, monoSig), (True, polySig)] $ \(poly, sig) ->
      forM_ [(T.SVar "x", Right 35), (T.SGlobal (V.fromInt 9) "x", Right 11)] $ \(leaf, expectedVal) -> do
        let rs = [(V.fromInt 42, ("f", T.Just (T.SAnnotation [] sig), triBody leaf))]
            routed = Inference.compileOpenGroupIndexed "a9-tri" [] [] rs
            ordinary = do { (ps, lw) <- Inference.prepareIndexedGroup [] [] rs; Inference.finishOpenGroup ps (map snd rs) lw }
        check "lexical SVar and declaration SGlobal resolve in disjoint domains across monomorphic and polymorphic fast paths"
          (evalTri poly routed == expectedVal && evalTri poly ordinary == expectedVal)
    let idPoly = T.XForall (T.XTyVar 9) T.XBot (T.XArrow (T.XVar (T.XTyVar 9)) (T.XVar (T.XTyVar 9)))
        idMono = T.XArrow xt xt
    forM_ [idMono, idPoly] $ \impTy -> do
      let imp = [(V.fromInt 6, "x", impTy)]
          slotArg = fixtureBinder 1 "x"
          mkMem fn = [(V.fromInt 30, ("f", T.Just (T.SAnnotation [] (T.SArrow intTy intTy)),
            T.SLocalLambda slotArg T.Nothing (T.SApp fn (T.SLocalUse slotArg))))]
          badRouted = Inference.compileOpenGroupIndexed "a9-imp" imp [] (mkMem (T.SVar "x"))
          goodRouted = Inference.compileOpenGroupIndexed "a9-imp" imp [] (mkMem (T.SGlobal (V.fromInt 6) "x"))
      check "indexed imports cannot be captured by lexical SVar in fast paths"
        ((case badRouted of { T.Left msg -> msg == "Inference: unbound variable: x"; _ -> False }) &&
         (case goodRouted of { T.Right _ -> True; _ -> False }))
    let wrapL ch = case ch of
          'n' -> T.SLam "x" T.Nothing
          'd' -> T.SDeclScope [V.fromInt 9] . T.SLam "x" T.Nothing
          _ -> T.SLocalLambda (fixtureBinder 7 "x") T.Nothing
        leafCh ch = case ch of { 'n' -> T.SVar "x"; 'd' -> T.SGlobal (V.fromInt 9) "x"; _ -> T.SLocalUse (fixtureBinder 7 "x") }
        evalU res = case res of
          T.Left e -> Left (HostText.unpack e)
          T.Right fr -> case Open.body fr of
            T.XLet fn impl _ ->
              let t = T.XLet fn impl (foldl T.XApp (T.XVarTerm fn) (map T.XIntTerm [35, 11, 7]))
              in case Runtime.integer (Runtime.evaluate (Open.dataEnvironment (Open.context fr)) (Runtime.REnv M.empty) (X.erase t)) of
                   T.Right n -> Right n
                   T.Left e -> Left (HostText.unpack e)
            _ -> Left "unexpected fragment"
    forM_ (["ndl","nld","dnl","dln","lnd","ldn"] :: [String]) $ \ord ->
      forM_ ("ndl" :: String) $ \rf -> do
        let rs = [(V.fromInt 42, ("f", T.Nothing, foldr wrapL (leafCh rf) ord))]
            routed = Inference.compileOpenGroupIndexed "a9-u" [] [] rs
            ordinary = do { (ps, lw) <- Inference.prepareIndexedGroup [] [] rs; Inference.finishOpenGroup ps (map snd rs) lw }
        check ("unsigned sourceProjection matches ordinary inference for " ++ show (ord, rf))
          (evalU routed == evalU ordinary)
    let depId = V.fromInt 0
        fId = V.fromInt 1
        gId = V.fromInt 2
        aliasId = V.fromInt 3
        depRow = (depId, ("dep", T.Just (T.SAnnotation [] (T.SArrow intTy intTy)), T.SLam "n" T.Nothing (T.SVar "n")))
        tmplSig wrapLocal = if wrapLocal then T.SArrow intTy (T.SArrow intTy (T.SArrow boolTy intTy)) else T.SArrow intTy (T.SArrow boolTy intTy)
        tmplRhs wrapLocal leaf =
          let core = T.SLam "x" T.Nothing (T.SDeclScope [aliasId] (T.SLam "x" T.Nothing (T.SApp (T.SGlobal depId "dep") leaf)))
          in if wrapLocal then T.SLocalLambda (fixtureBinder 7 "z") T.Nothing core else core
    forM_ [False, True] $ \wrapLocal -> do
      let sig = tmplSig wrapLocal
          goodRow i n = (i, (n, T.Just (T.SAnnotation [] sig), tmplRhs wrapLocal (T.SVar "x")))
          badRow i n = (i, (n, T.Just (T.SAnnotation [] sig), tmplRhs wrapLocal (T.SGlobal aliasId "x")))
          params = [(depId, "dep", T.XArrow xt xt)]
      kGood <- expect (CG.inferenceTemplateKey "ctx" params [goodRow fId "f"])
      kBad <- expect (CG.inferenceTemplateKey "ctx" params [badRow fId "f"])
      check "inferenceTemplateKey distinguishes lexical SVar from SDeclScope SGlobal"
        (kGood /= kBad)
      forM_ [("good-bad", [depRow, goodRow fId "f", badRow gId "g"]),
             ("bad-good", [depRow, badRow fId "f", goodRow gId "g"])] $ \(ordName, rows) -> do
        let sym = D.symbols [("dep", False), ("f", False), ("g", False), ("x", False)]
            gen = D.generatedTable sym (map fst rows) [] [] M.empty
            decl = Inference.IndexedDeclarations [] gen rows M.empty
            dir = directory ++ "/a9-tmpl-" ++ show wrapLocal ++ "-" ++ ordName
        res <- CG.compileLoweredIn decl True "file" "a9-tmpl" (fromString dir) []
        check ("single-build template memo rejects invalid group in order " ++ ordName)
          (case res of { T.Left msg -> isInfixOf "type constructor mismatch" (HostText.unpack msg); T.Right _ -> False })

  -- Slice A10 · Phase 2 audit regressions:
  -- (1) local pattern slots do not shadow lexical methods, evidence, dependencies, recursive SCCs,
  --     Surface.closeSourceMethod, Separate.hygiene, Prelude.freeNames, or Standalone Prelude rewriting
  -- (2) missing local slots under enclosing "free-local:..." bindings stay uncaptured across schema 8,
  --     BuiltinPreludeLiteral, SourceEquality, and CrateQuery / Prepared keys (incl. dicts & hooks)
  -- (3) external SGlobal declarations inside SInstanceDecl / SExpr stay uncaptured by inner lexical
  --     binders across schema 8 and BuiltinPreludeLiteral (bare and qualified definitionName)
  do
    let intTy10 = T.SCon "Int" []
        ar10 = T.SArrow
        box10 = T.DataDecl "Box10" [] [T.ConstructorDecl "K10" [T.Applied "Int" []]]
        evalOpen10 e =
          let rs = [(V.fromInt 0, ("entry", T.Just (T.SAnnotation [] intTy10), e))]
              obs res = case res of
                T.Left msg -> Left (HostText.unpack msg)
                T.Right fr -> case Open.body fr of
                  T.XLet nm rhs _ ->
                    let tr = T.XWithData [box10] (T.XLet nm rhs (T.XVarTerm nm))
                    in case Runtime.integer (Runtime.evaluate (Open.dataEnvironment (Open.context fr)) (Runtime.REnv M.empty) (X.erase tr)) of
                         T.Right n -> Right n
                         T.Left err -> Left (HostText.unpack err)
                  _ -> Left "unexpected fragment"
              ord = do { (p, l) <- Inference.prepareIndexedGroup [] [box10] rs; Inference.finishOpenGroup p (map snd rs) l }
          in (obs (Inference.compileOpenGroupIndexed "a10-ref" [] [box10] rs), obs ord)
    forM_ ["other", "provider"] $ \hint ->
      forM_ [True, False] $ \isSlot ->
        forM_ [False, True] $ \rev -> do
          let pat = if isSlot
                then T.SLocalConstructorPattern "K10" [T.Just (fixtureBinder 7 hint)]
                else T.SConstructorPattern "K10" [T.Just hint]
              e = T.SCase (T.SApp (T.SConstructor "K10") (T.SIntLit 11)) [T.SAlternative pat (T.SVar "provider")]
              defs = [("consumer", T.InferRecursive, e), ("provider", T.InferRecursive, T.SIntLit 35)]
              closed = T.SLetRec (if rev then reverse defs else defs) (T.SVar "consumer")
              expectedShadow = not isSlot && hint == "provider"
              expectedVal = if expectedShadow then Right 11 else Right 35
              refTag ref = case ref of
                T.LexicalRef n -> "N:" ++ HostText.unpack n
                T.LocalRef (T.Binder i _) -> "L:" ++ show (V.toInt i)
                T.DeclRef i _ -> "D:" ++ show (V.toInt i)
              expectedRefs = if expectedShadow then [] else ["N:provider"]
          check ("local pattern slot keeps lexical dependency and recursive SCC intact " ++ show (HostText.unpack hint, isSlot, rev))
            (map refTag (D.fileValueOccurrences False e) == expectedRefs &&
             map refTag (Constraint.recursiveRefs (Constraint.desugar e)) == expectedRefs &&
             evalOpen10 closed == (expectedVal, expectedVal) &&
             evalOpen10 (T.SLet "provider" (T.SIntLit 35) e) == (expectedVal, expectedVal))
    forM_ ["other", "provider"] $ \hint ->
      forM_ [True, False] $ \isSlot -> do
        let pat = if isSlot
              then T.SLocalConstructorPattern "K10" [T.Just (fixtureBinder 7 hint)]
              else T.SConstructorPattern "K10" [T.Just hint]
            e = T.SCase (T.SApp (T.SConstructor "K10") (T.SIntLit 11)) [T.SAlternative pat (T.SVar "provider")]
            def = ("provider", T.Nothing, T.SIntLit 35)
            expectedShadow = not isSlot && hint == "provider"
            expectedVal = if expectedShadow then Right 11 else Right 35
        closedMethod <- expect (Surface.closeSourceMethod [def] (M.fromList P.compareString [("provider", def)]) e)
        hygienic <- expect (Separate.hygiene (T.SLet "provider" (T.SIntLit 35) e))
        let facade = "pure"
            pName = if hint == "provider" then facade else "other"
            fld = if isSlot then T.SLocalVariablePattern (fixtureBinder 7 pName) else T.SDefaultPattern (T.Just pName)
            simple = T.SProgram [] (T.SCase (T.SIntLit 11) [T.SAlternative fld (T.SApp (T.SVar facade) (T.SIntLit 35))])
        (names, env, _) <- expect (Modules.standaloneBuiltinScope (Standalone.programNames simple))
        rewritten <- expect (Standalone.rewriteRootWithBindings T.ImplicitPrelude names env simple)
        let preludeFree = PreludeMod.freeNames e
        check ("Surface, Separate, Prelude, and Standalone isolate local pattern slots from lexical shadowing " ++ show (HostText.unpack hint, isSlot))
          ((Surface.freeNames e == (if expectedShadow then [] else ["provider"])) &&
           (Set.member P.compareString "provider" preludeFree == not expectedShadow) &&
           evalOpen10 closedMethod == (expectedVal, expectedVal) &&
           evalOpen10 hygienic == (expectedVal, expectedVal) &&
           Standalone.rewrittenNeeded rewritten == not expectedShadow)
    let qualMethodName = Artifact.definitionName "audit" (Modules.Entity "Api.Score" "score" (Modules.Method "Score"))
        runMethodProbe tag mName shape hint useDecl wire = do
          let grps = D.symbols [(mName, True), ("count", True), ("entry", False)]
              [_, countId, entryId] = V.indices (D.symbolNodes grps)
              clss = [T.SClassDecl "Score" [("a", T.Star)] [] [(mName, ar10 (T.STVar "a") intTy10)],
                      T.SClassDecl "Count" [("a", T.Star)] [] [("count", ar10 (T.STVar "a") intTy10)]]
              argB = fixtureBinder 10 "x"
              inp = Source.ResolvedInput (D.BoundValues grps [D.Bound entryId (T.Just (T.SAnnotation [] (ar10 intTy10 intTy10)))
                (R.Lam argB T.Nothing (R.App (R.Global countId) (R.Local argB)))])
              msk = IS.fromList [0, 1]
              scps = D.indexedScopes grps [(entryId, msk)]
              b7 = fixtureBinder 7 hint
              fnRef = if useDecl then T.SGlobal (V.fromInt 0) mName else T.SVar mName
              body = T.SLam "x" T.Nothing $ case shape of
                "case" -> T.SCase (T.SVar "x") [T.SAlternative (T.SLocalVariablePattern b7) (T.SApp fnRef (T.SLocalUse b7))]
                "case-local-class" ->
                  let ty = T.SForall T.Flexible "a" T.SBottom (T.SQualified [T.SPredicate "Score" [T.STVar "a"]] (ar10 (T.STVar "a") intTy10))
                      k = T.SSignature (T.SLam "arg" T.Nothing (T.SApp (T.SGlobal (V.fromInt 0) mName) (T.SVar "arg"))) (T.SAnnotation [] ty)
                  in T.SLet mName k (T.SCase (T.SVar "x") [T.SAlternative (T.SLocalVariablePattern b7) (T.SApp fnRef (T.SLocalUse b7))])
                "case-local-stack" ->
                  let ty = T.SQualified [T.SPredicate Classes.callStackPredicate []] (ar10 intTy10 intTy10)
                      k = T.SSignature (T.SLam "arg" T.Nothing (T.SIntLit 71)) (T.SAnnotation [] ty)
                  in T.SLet mName k (T.SCase (T.SVar "x") [T.SAlternative (T.SLocalVariablePattern b7) (T.SApp fnRef (T.SLocalUse b7))])
                "lexical" -> T.SLet mName (T.SLam "ignored" T.Nothing (T.SIntLit 71)) (T.SApp fnRef (T.SVar "x"))
                "case-name" -> T.SCase (T.SLam "ignored" T.Nothing (T.SIntLit 71))
                  [T.SAlternative (T.SDefaultPattern (T.Just mName)) (T.SApp fnRef (T.SVar "x"))]
                _ -> T.SApp fnRef (T.SVar "x")
              origInst = T.SInstanceDecl [] [] "Count" [intTy10] [("count", body)]
          countInst <- if not wire then pure origInst else do
            bytes <- expect =<< Wire.encode Wire.defaultLimits 8 [Structure.toSInstanceDecl origInst]
            nodes <- expect =<< Wire.decode Wire.defaultLimits 8 bytes
            case nodes of
              [node] -> expect (Structure.fromSInstanceDecl node)
              _ -> fail "expected single decoded instance"
          let insts = [("dictScore", T.SInstanceDecl [] [] "Score" [intTy10] [(mName, T.SLam "ignored" T.Nothing (T.SIntLit 35))]),
                       ("dictCount", countInst)]
          (route, recipe) <- expect (Source.sourcePlanWith inp M.empty [] clss insts insts scps [msk, msk])
          lowered <- expect recipe
          case route of
            Source.SourceRoute planned -> do
              out <- CG.compileFile True "a10m" "a10test" (fromString (directory ++ "/" ++ tag)) [] M.empty planned
              st <- expect out
              let (frags, qCnt, cScope, sess) = CG.checkedResult st
              _ <- G.publish sess >>= expect
              let layouts = M.fromList P.compareString [(Datatypes.datatypeName d, Artifact.datatypePart d) | d <- Inference.loweredData lowered]
                  linkFn state (grp, fr, owners) = do
                    ps <- mapM (Source.requireDecl (Source.checkedScope cScope) . X.nameHint . fst) (Open.parameters fr)
                    Artifact.linkOpenFragment layouts state (Artifact.IndexedFragment grp fr ps owners)
              (_, linked) <- expect (foldM linkFn (IM.empty, Artifact.FragmentState 0 M.empty [] [] Set.empty) frags)
              let fn = fst (M.get P.compareString "entry" (Artifact.fragmentBindings linked))
              chkd <- expect (Artifact.finishLinkedState linked (T.XApp (T.XVarTerm fn) (T.XIntTerm 11)))
              let trm = Checked.term chkd
              (de, _) <- expect (Runtime.prepare False trm)
              n <- expect (Runtime.integer (Runtime.evaluate de (Runtime.REnv M.empty) (X.erase trm)))
              pure (n, Q.inferredCount qCnt, Q.reusedCount qCnt)
            _ -> fail "expected SourceRoute"
    forM_ [("bare", "score"), ("qual", qualMethodName)] $ \(mTag, mName) -> do
      (n1, _, _) <- runMethodProbe ("a10-m-" ++ mTag ++ "-case") mName "case" "other" False False
      (n2, _, r2) <- runMethodProbe ("a10-m-" ++ mTag ++ "-case") mName "case" mName False False
      (n3, _, _) <- runMethodProbe ("a10-m-" ++ mTag ++ "-case-cold") mName "case" mName False False
      (n4, _, _) <- runMethodProbe ("a10-m-" ++ mTag ++ "-case-wire") mName "case" mName False True
      (nCls, _, _) <- runMethodProbe ("a10-m-" ++ mTag ++ "-cls") mName "case-local-class" mName False False
      (nStk, _, _) <- runMethodProbe ("a10-m-" ++ mTag ++ "-stk") mName "case-local-stack" mName False False
      (nLex, _, _) <- runMethodProbe ("a10-m-" ++ mTag ++ "-lex") mName "lexical" mName False True
      (nDecl, _, _) <- runMethodProbe ("a10-m-" ++ mTag ++ "-decl") mName "lexical" mName True True
      (nCNLex, _, _) <- runMethodProbe ("a10-m-" ++ mTag ++ "-cnlex") mName "case-name" mName False True
      (nCNDecl, _, _) <- runMethodProbe ("a10-m-" ++ mTag ++ "-cndecl") mName "case-name" mName True True
      let lexBody = T.SLam "x" T.Nothing (T.SLet mName (T.SLam "u" T.Nothing (T.SIntLit 71)) (T.SApp (T.SVar mName) (T.SVar "x")))
          declBody = T.SLam "x" T.Nothing (T.SLet mName (T.SLam "u" T.Nothing (T.SIntLit 71)) (T.SApp (T.SGlobal (V.fromInt 0) mName) (T.SVar "x")))
          lexInst = T.SInstanceDecl [] [] "Count" [intTy10] [("count", lexBody)]
          declInst = T.SInstanceDecl [] [] "Count" [intTy10] [("count", declBody)]
      bLex <- expect =<< Wire.encode Wire.defaultLimits 8 [Structure.toSInstanceDecl lexInst]
      bDecl <- expect =<< Wire.encode Wire.defaultLimits 8 [Structure.toSInstanceDecl declInst]
      sameInstBytes <- P.byteArrayEqual bLex bDecl
      check ("local pattern slot preserves class methods/evidence and schema 8 separates external SGlobal from lexical shadowing (" ++ mTag ++ ")")
        (n1 == 35 && n2 == 35 && r2 == 5 && n3 == 35 && n4 == 35 &&
         nCls == 35 && nStk == 71 &&
         nLex == 71 && nDecl == 35 && nCNLex == 71 && nCNDecl == 35 &&
         not sameInstBytes &&
         PreludeLiteral.sourceExpression lexBody /= PreludeLiteral.sourceExpression declBody &&
         not (Equality.eqSExprBits lexBody declBody))
    let sentinel = "free-local:x"
        missSlot = fixtureBinder 9 "x"
        missCases =
          [ ("standalone",
             T.SLet sentinel (T.SIntLit 35) (T.SLocalUse missSlot),
             T.SLet sentinel (T.SIntLit 35) (T.SVar sentinel), 35),
            ("named-lambda",
             T.SApp (T.SLam sentinel T.Nothing (T.SLocalUse missSlot)) (T.SIntLit 35),
             T.SApp (T.SLam sentinel T.Nothing (T.SVar sentinel)) (T.SIntLit 35), 35),
            ("outside-apostrophe",
             T.SLet "free-local:x'" (T.SIntLit 11) (T.SLet sentinel (T.SIntLit 35) (T.SLocalLet (fixtureBinder 0 sentinel) (T.SIntLit 23) (T.SLocalUse missSlot))),
             T.SLet "free-local:x'" (T.SIntLit 11) (T.SLet sentinel (T.SIntLit 35) (T.SLocalLet (fixtureBinder 0 sentinel) (T.SIntLit 23) (T.SVar "free-local:x'"))), 11),
            ("given",
             T.SLet sentinel (mkBox 35) (T.SApp (T.SLam "d" T.Nothing (T.SCase (T.SVar "d") [T.SAlternative (T.SConstructorPattern "MkBoxD" [T.Just "v"]) (T.SVar "v")])) (T.SWantedRefs "BoxD" [(T.GivenEvidence, T.LocalRef missSlot)])),
             T.SLet sentinel (mkBox 35) (T.SApp (T.SLam "d" T.Nothing (T.SCase (T.SVar "d") [T.SAlternative (T.SConstructorPattern "MkBoxD" [T.Just "v"]) (T.SVar "v")])) (T.SWantedRefs "BoxD" [(T.GivenEvidence, T.LexicalRef sentinel)])), 35),
            ("dictionaries",
             T.SLet sentinel (T.SLam "y" T.Nothing (T.SVar "y")) (T.SLet "d0" (T.SIntLit 35) (T.SApplyDictionaries (T.LocalRef missSlot) ["d0"])),
             T.SLet sentinel (T.SLam "y" T.Nothing (T.SVar "y")) (T.SLet "d0" (T.SIntLit 35) (T.SApplyDictionaries (T.LexicalRef sentinel) ["d0"])), 35),
            ("hook",
             T.SLet sentinel (T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SBoolLit True))) (T.SLet "from" (T.SLam "s" T.Nothing (T.SIntLit 0))
               (T.SCase (T.SIntLit 11) [T.SAlternative (T.SIndexedStringPattern (T.CharString [120]) (T.LocalRef missSlot) (T.LexicalRef "from")) (T.SIntLit 35), T.SAlternative wild (T.SIntLit 11)])),
             T.SLet sentinel (T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SBoolLit True))) (T.SLet "from" (T.SLam "s" T.Nothing (T.SIntLit 0))
               (T.SCase (T.SIntLit 11) [T.SAlternative (T.SOverloadedStringPattern (T.CharString [120]) sentinel "from") (T.SIntLit 35), T.SAlternative wild (T.SIntLit 11)])), 35)
          ]
    forM_ missCases $ \(cName, badExpr, ctrlExpr, expectedVal) -> do
      (badBytes, badWire) <- roundtripSchema8 badExpr
      (ctrlBytes, ctrlWire) <- roundtripSchema8 ctrlExpr
      sameBytes <- P.byteArrayEqual badBytes ctrlBytes
      dBad <- digest badExpr
      dCtrl <- digest ctrlExpr
      check ("missing local slot avoids free-local sentinel capture across wire, equality, literal, and Prepared (" ++ cName ++ ")")
        (not sameBytes &&
         not (Equality.eqSExprBits badExpr ctrlExpr) &&
         not (Equality.eqSExprBits ctrlExpr badExpr) &&
         PreludeLiteral.sourceExpression badExpr /= PreludeLiteral.sourceExpression ctrlExpr &&
         dBad /= dCtrl &&
         (case evalSeparate [boxDecl] badExpr of { Left _ -> True; Right _ -> False }) &&
         (case evalSeparate [boxDecl] badWire of { Left _ -> True; Right _ -> False }) &&
         evalSeparate [boxDecl] ctrlExpr == Right expectedVal &&
         evalSeparate [boxDecl] ctrlWire == Right expectedVal)
    check "CrateQuery canonical encoding separates unbound SLocalUse from free SVar free-local:x"
      (Q.encodeExpression (Q.canonicalExpression M.empty 0 M.empty 0 (T.SLocalUse missSlot)) /=
       Q.encodeExpression (Q.canonicalExpression M.empty 0 M.empty 0 (T.SVar sentinel)))
    -- Slice A11 · Phase 3 regression controls:
    -- (1) transient BinderId invariance for unreachable unbound SLocalUse across Prepared SHA,
    --     LoweredSyntax memo reuse, single-group and twin-group compileFile/compileLowered;
    -- (2) cross-module schema 8 unbound-slot isolation (explicit/open/hidden/instance imports)
    --     and exact SourceEquality across open expressions, SClassProgram, and SourceModule;
    -- (3) Separate.hygiene / cleanSource / cleanParsedSource outer-scope string-pattern hooks
    --     under local-slot lambdas and colliding as-pattern binders;
    -- (4) SDeclScope never hides lexical references in Surface, Prelude, and Standalone;
    -- (5) external free SGlobal display hints are not overwritten by unevaluated sibling hints.
    let deadBranch n =
          T.SSharedBind (T.SDefaultPattern T.Nothing) (T.SIntLit 11) (T.SIntLit 11)
            (T.SLam "v" T.Nothing (T.SLam "k" T.Nothing (T.SApp (T.SVar "k") (T.SVar "v"))))
            (T.SLocalUse (fixtureBinder n "x"))
        a11Slot = Source.GroupSlots (Source.declarationScope (D.symbols [("entry", False)]) [V.fromInt 0] [] []) [V.fromInt 0] [] []
        a11Group e = Source.PreparedGroup [("entry", T.Nothing, e)] [("entry", T.Nothing, e)] [] M.empty [] T.Nothing []
        readA11 prev e = CG.preparedReading True (Q.referenceTableReading (D.fileLastValueOccurrences True)) CG.hashPrepared prev a11Slot (a11Group e)
    forM_ [("bare", \n -> T.SLocalUse (fixtureBinder n "x")), ("dead", deadBranch)] $ \(lbl, mkE) -> do
      let e9 = mkE 9
          e77 = mkE 77
      d9 <- digest e9
      d77 <- digest e77
      let (act9, prev9) = readA11 T.Nothing e9
          (act77, prev77) = readA11 T.Nothing e77
      h9 <- expect =<< act9
      h77 <- expect =<< act77
      h77From9 <- expect =<< fst (readA11 prev9 e77)
      h9From77 <- expect =<< fst (readA11 prev77 e9)
      wE9 <- expect (Structure.fromSExpr (Structure.toSExpr e9))
      wE77 <- expect (Structure.fromSExpr (Structure.toSExpr e77))
      check ("Slice A11 unbound SLocalUse Prepared SHA ignores transient BinderId and LoweredSyntax cache (" ++ lbl ++ ")")
        (d9 == d77 && h9 == h77 && h77From9 == h77 && h9From77 == h9 &&
         not (Equality.eqSExprBits e9 e77) &&
         Equality.eqSExprBits e9 wE9 && Equality.eqSExprBits e77 wE77 &&
         not (Equality.eqSExprBits (T.SLocalUse (fixtureBinder 9 "x")) (T.SVar sentinel)) &&
         not (Equality.eqSExprBits (T.SVar sentinel) (T.SLocalUse (fixtureBinder 9 "x"))) &&
         not (Equality.eqSExprBits (T.SLocalUse (fixtureBinder 9 "x")) (T.SVar "$MLF.Primitive.free-local:x")))
    forM_ [False, True] $ \useLowered -> do
      let runTwins sub aN bN = do
            let ds = [("a", T.Nothing, deadBranch aN), ("b", T.Nothing, deadBranch bN)]
                loc = fromString (directory ++ "/a11-twins-" ++ show useLowered ++ "-" ++ sub)
            res <- if useLowered
              then CG.compileLowered True "a11tw" "fixed" loc [] [] ds
              else case Source.prepareSourcePlan M.empty [] [] []
                    (M.fromList P.compareString [("a", IS.empty), ("b", IS.empty)]) [] ds of
                T.Right (T.Just p) -> CG.compileFile True "a11tw" "fixed" loc [] M.empty p
                T.Left why -> pure (T.Left why)
                _ -> pure (T.Left "not admitted")
            st <- expect res
            let (_, rep, _, sess) = CG.checkedResult st
            _ <- G.publish sess >>= expect
            let prepB = [G.nodeHash n | (k, n) <- M.toList (G.currentNodes sess), isInfixOf "Prepared" (HostText.unpack k) && isInfixOf ":b" (HostText.unpack k)]
            pure (Q.inferredCount rep, Q.reusedCount rep, prepB)
      (i1, r1, b1) <- runTwins "same" 9 77
      (i2, r2, b2) <- runTwins "same" 77 77
      (i3, r3, b3) <- runTwins "fresh" 77 77
      check ("Slice A11 twin-group warm edit reuses 2/2 and keeps untouched group Prepared SHA (" ++ show useLowered ++ ")")
        (i1 == 2 && r1 == 0 && i2 == 0 && r2 == 2 && i3 == 2 && r3 == 0 && b1 == b2 && b2 == b3 && not (null b1))
    let mkMod mName imps cls insts vals body =
          T.SourceModule (fromString (HostText.unpack mName ++ ".emlf")) (T.Just mName) T.Nothing imps [] cls insts
            [(n, T.Nothing, e) | (n, e) <- vals] body T.MlfHaskellV1 T.emptySourceFrontendDecls
        libMod = mkMod "LibA11" [] [] [] [(sentinel, T.SIntLit 35)] T.Nothing
        libPrimMod = mkMod "LibA11P" [] [] [] [("$MLF.Primitive.free-local:x", T.SIntLit 35)] T.Nothing
        impLib sel = T.Import "LibA11" False T.Nothing sel
        impLibP sel = T.Import "LibA11P" False T.Nothing sel
        missA11 = T.SLocalUse (fixtureBinder 99 "x")
        lexA11 = T.SVar sentinel
        wireMod m = do
          bs <- expect =<< Wire.encode Wire.defaultLimits 8 [Structure.toSourceModule m]
          ns <- expect =<< Wire.decode Wire.defaultLimits 8 bs
          case ns of
            [one] -> do { dm <- expect (Structure.fromSourceModule one); pure (bs, dm) }
            _ -> fail "expected single decoded SourceModule"
        linkEval ms = do
          r <- Compiler.compileLinked T.NoImplicitPrelude ms
          pure $ case r of
            T.Left e -> Left (HostText.unpack (Compiler.prettyError e))
            T.Right out -> case Runtime.prepare False (Compiler.compiledTerm out) of
              T.Left e -> Left (HostText.unpack e)
              T.Right (de, _) -> case Runtime.integer (Runtime.evaluate de (Runtime.REnv M.empty) (X.erase (Compiler.compiledTerm out))) of
                T.Left e -> Left (HostText.unpack e)
                T.Right n -> Right n
        impPrim = T.Import "MLF.Primitive" False T.Nothing T.Everything
        clsA11 = T.SClassDecl "CA11" [("a", T.Star)] [] [(sentinel, ar10 (T.STVar "a") intTy10)]
        instA11 = T.SInstanceDecl [] [] "CA11" [intTy10] [(sentinel, T.SLam "u" T.Nothing (T.SIntLit 35))]
        extCls = T.SClassDecl "CA11E" [("a", T.Star)] [] [("pickA11", ar10 (T.STVar "a") intTy10)]
        libCls = mkMod "LibA11" [impPrim] [extCls] [] [(sentinel, T.SIntLit 35)] T.Nothing
        modCases =
          [ ("explicit-import", [libMod], \e -> mkMod "MainA11" [impLib (T.Only [T.ExportValue sentinel])] [] [] [] (T.Just e), True),
            ("open-import", [libMod], \e -> mkMod "MainA11" [impLib T.Everything] [] [] [] (T.Just e), True),
            ("hidden-import", [libMod], \e -> mkMod "MainA11" [impLib (T.Hiding [T.ExportValue sentinel])] [] [] [] (T.Just e), False),
            ("instance-import", [libCls], \e -> mkMod "MainA11" [impPrim, impLib T.Everything] [] [T.SInstanceDecl [] [] "CA11E" [intTy10] [("pickA11", T.SLam "p" T.Nothing e)]] [] (T.Just (T.SApp (T.SVar "pickA11") (T.SIntLit 0))), True),
            ("own-value", [], \e -> mkMod "MainA11" [] [] [] [(sentinel, T.SIntLit 35)] (T.Just e), True),
            ("own-class", [], \e -> mkMod "MainA11" [impPrim] [clsA11] [instA11] [] (T.Just (T.SApp e (T.SIntLit 0))), True)
          ]
    forM_ modCases $ \(tag, envMods, buildM, lexOk) -> do
      let mBad = buildM missA11
          mLex = buildM lexA11
      (bBad, dBad) <- wireMod mBad
      (bLex, dLex) <- wireMod mLex
      sameB <- P.byteArrayEqual bBad bLex
      rBad <- linkEval (envMods ++ [mBad])
      rBadW <- linkEval (envMods ++ [dBad])
      rLex <- linkEval (envMods ++ [mLex])
      rLexW <- linkEval (envMods ++ [dLex])
      let isLeft v = case v of { Left _ -> True; Right _ -> False }
      check ("Slice A11 cross-module schema 8 and SourceEquality keep unbound SLocalUse isolated (" ++ tag ++ ")")
        (not sameB &&
         not (Equality.eqSourceModule mBad mLex) &&
         not (Equality.eqSourceModule mLex mBad) &&
         PreludeLiteral.sourceModule mBad /= PreludeLiteral.sourceModule mLex &&
         isLeft rBad && isLeft rBadW &&
         (if lexOk then rLex == Right 35 && rLexW == Right 35 else isLeft rLex && isLeft rLexW))
    do
      let mPrimBad = mkMod "MainA11P" [impLibP T.Everything] [] [] [] (T.Just missA11)
      (_, dPrimBad) <- wireMod mPrimBad
      rPrimBadW <- linkEval [libPrimMod, dPrimBad]
      check "Slice A11 open import of $MLF.Primitive.free-local:x still cannot capture unbound SLocalUse"
        (case rPrimBadW of { Left _ -> True; Right _ -> False })
      let pgBad = T.SClassProgram [] [clsA11] [instA11] (T.SApp missA11 (T.SIntLit 0))
          pgLex = T.SClassProgram [] [clsA11] [instA11] (T.SApp lexA11 (T.SIntLit 0))
      bPB <- expect =<< Wire.encode Wire.defaultLimits 8 [Structure.toSProgram pgBad]
      bPL <- expect =<< Wire.encode Wire.defaultLimits 8 [Structure.toSProgram pgLex]
      samePB <- P.byteArrayEqual bPB bPL
      check "Slice A11 closed SClassProgram distinguishes unbound SLocalUse from free-local:x method in wire and eqSProgram"
        (not samePB &&
         not (Equality.eqSProgram pgBad pgLex) &&
         not (Equality.eqSProgram pgLex pgBad))
    forM_ [False, True] $ \legacyHook ->
      forM_ [False, True] $ \truthVal -> do
        let eqFn = T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SBoolLit truthVal))
            convFn = T.SLam "s" T.Nothing (T.SIntLit 7)
            strPat = if legacyHook
              then T.SOverloadedStringPattern (T.CharString [97]) "yes" "conv"
              else T.SIndexedStringPattern (T.CharString [97]) (T.LexicalRef "yes") (T.LexicalRef "conv")
            asPat = T.SLocalAsPattern (fixtureBinder 10 "z") (T.SAsPattern "yes" strPat)
            caseBody = T.SApp (T.SLocalLambda (fixtureBinder 11 "outer") T.Nothing
              (T.SLet "yes" eqFn (T.SLet "conv" convFn
                (T.SCase (T.SIntLit 7) [T.SAlternative asPat (T.SIntLit 35), T.SAlternative wild (T.SIntLit 11)])))) (T.SIntLit 0)
            eqBody = T.SApp (T.SLocalLambda (fixtureBinder 11 "outer") T.Nothing
              (T.SLet "yes" eqFn (T.SLet "conv" convFn
                (T.SApp (T.SEquations [([asPat], T.SIntLit 35), ([wild], T.SIntLit 11)]) (T.SIntLit 7))))) (T.SIntLit 0)
            srcMod = mkMod "HygieneA11" [] [] [] [] (T.Just caseBody)
            wantVal = if truthVal then Right 35 else Right 11
        hygCase <- expect (Separate.hygiene caseBody)
        hygEq <- expect (Separate.hygiene eqBody)
        cleaned <- expect (Separate.cleanSource srcMod)
        cleanedParsed <- expect (Separate.cleanParsedSource srcMod)
        let modBody m = case m of { T.SourceModule _ _ _ _ _ _ _ _ (T.Just b) _ _ -> b; _ -> T.SIntLit 0 }
        check ("Slice A11 Separate.hygiene/cleanSource keep string-pattern hooks in outer scope " ++ show (legacyHook, truthVal))
          (evalSeparate [] caseBody == wantVal &&
           evalSeparate [] hygCase == wantVal &&
           evalSeparate [] hygEq == wantVal &&
           evalSeparate [] (modBody cleaned) == wantVal &&
           evalSeparate [] (modBody cleanedParsed) == wantVal)
    forM_ ["other", "provider"] $ \dName ->
      forM_ ["lambda", "let", "rec"] $ \dShape ->
        forM_ [True, False] $ \useLex -> do
          let dSlot = V.fromInt 7
              dRef = if useLex then T.SVar "provider" else T.SGlobal dSlot dName
              dExpr = case dShape of
                "lambda" -> T.SApp (T.SDeclScope [dSlot] (T.SLam dName T.Nothing dRef)) (T.SIntLit 11)
                "let" -> T.SDeclScope [dSlot] (T.SLet dName (T.SIntLit 11) dRef)
                _ -> T.SDeclScope [dSlot] (T.SLetRec [(dName, T.InferRecursive, T.SIntLit 11)] dRef)
              pDef = ("provider", T.Nothing, T.SIntLit 35)
              want = if useLex then Right 35 else Right 11
          closedD <- expect (Surface.closeSourceMethod [pDef] (M.fromList P.compareString [("provider", pDef)]) dExpr)
          let pName = if dName == "provider" then "pure" else "other"
              pExpr = case dShape of
                "lambda" -> T.SApp (T.SDeclScope [dSlot] (T.SLam pName T.Nothing (T.SVar "pure"))) (T.SIntLit 11)
                "let" -> T.SDeclScope [dSlot] (T.SLet pName (T.SIntLit 11) (T.SVar "pure"))
                _ -> T.SDeclScope [dSlot] (T.SLetRec [(pName, T.InferRecursive, T.SIntLit 11)] (T.SVar "pure"))
              pProg = T.SProgram [] pExpr
          (saNames, saEnv, _) <- expect (Modules.standaloneBuiltinScope (Standalone.programNames pProg))
          saRoot <- expect (Standalone.rewriteRootWithBindings T.ImplicitPrelude saNames saEnv pProg)
          check ("Slice A11 SDeclScope never hides outer lexical bindings in Surface, Prelude, and Standalone " ++ show (HostText.unpack dName, dShape, useLex))
            (Surface.freeNames dExpr == (if useLex then ["provider"] else []) &&
             Set.toList (PreludeMod.freeNames dExpr) == (if useLex then ["provider"] else []) &&
             evalOpen10 closedD == (want, want) &&
             Standalone.rewrittenNeeded saRoot)
    do
      let extHintExpr = T.SLet "keep" (T.SApp (T.SGlobal (V.fromInt 0) "score") (T.SIntLit 1))
            (T.SLet "ignore" (T.SApp (T.SGlobal (V.fromInt 0) "other") (T.SIntLit 1)) (T.SVar "keep"))
      (_, extHintWire) <- roundtripSchema8 extHintExpr
      let extEnv e = T.SLet "score" (T.SLam "u" T.Nothing (T.SIntLit 35))
            (T.SLet "other" (T.SLam "u" T.Nothing (T.SIntLit 11)) e)
          declEnv e = T.SDeclScope [V.fromInt 0]
            (T.SLet "score" (T.SLam "u" T.Nothing (T.SIntLit 35))
              (T.SLet "other" (T.SLam "u" T.Nothing (T.SIntLit 11)) e))
      check "Slice A11 SGlobal preserves slot and hint losslessly across wire without collapsing to lexical SVar"
        (Equality.eqSExprBits extHintExpr extHintWire &&
         evalSeparate [] (extEnv extHintExpr) == evalSeparate [] (extEnv extHintWire) &&
         (case evalSeparate [] (extEnv extHintWire) of { Left _ -> True; Right _ -> False }) &&
         evalSeparate [] (declEnv extHintExpr) == Right 35 &&
         evalSeparate [] (declEnv extHintWire) == Right 35)
    -- Slice A12 · Full-module string-pattern hooks, schema 8 evidence-frame validation, Surface.freeNames separation, and Prepared memo exactness
    do
      let isLeft v = case v of { Left _ -> True; Right _ -> False }
          modCase pat scrut = T.SCase scrut [T.SAlternative pat (T.SIntLit 35), T.SAlternative wild (T.SIntLit 11)]
          sPat = T.SOverloadedStringPattern (T.CharString [120])
          iPat = T.SIndexedStringPattern (T.CharString [120])
          falseFn = T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SBoolLit False))
          constConv = T.SLam "s" T.Nothing (T.SStringLit "x")
          stdMatch = modCase (sPat "$MLF.Primitive.==" "$MLF.Primitive.fromString") (T.SStringLit "x")
          stdMiss = modCase (sPat "$MLF.Primitive.==" "$MLF.Primitive.fromString") (T.SStringLit "different")
          customIdx r = T.SLocalLet (fixtureBinder 8 "myEq") falseFn
            (T.SLet "myConv" constConv (modCase (iPat r (T.LexicalRef "myConv")) (T.SStringLit "x")))
          customNamed eqN = T.SLet "myEq" falseFn
            (T.SLet "myConv" constConv (modCase (sPat eqN "myConv") (T.SStringLit "x")))
          mkMain e = mkMod "MainA12" [] [] [] [] (T.Just e)
          linkRound e = do
            (_, wm) <- wireMod (mkMain e)
            rawR <- linkEval [mkMain e]
            wireR <- linkEval [wm]
            pure (rawR, wireR)
      (rStdM, wStdM) <- linkRound stdMatch
      (rStdN, wStdN) <- linkRound stdMiss
      (rIdxOk, wIdxOk) <- linkRound (customIdx (T.LocalRef (fixtureBinder 8 "arbitrary")))
      (rIdxBad, wIdxBad) <- linkRound (customIdx (T.LocalRef (fixtureBinder 99 "x")))
      (rNamOk, wNamOk) <- linkRound (customNamed "myEq")
      (rNamBad, wNamBad) <- linkRound (customNamed "absentEq")
      (_, wAbsFrom) <- wireMod (mkMain (modCase (iPat (T.LexicalRef "$MLF.Primitive.==") (T.LocalRef (fixtureBinder 99 "x"))) (T.SStringLit "x")))
      rAbsFrom <- linkEval [wAbsFrom]
      (_, wIdxExpr) <- roundtripSchema8 (customIdx (T.LocalRef (fixtureBinder 8 "arbitrary")))
      check "Slice A12 full SourceModule lossless wire preserves custom hooks and rejects missing string-pattern hooks identically"
        (rStdM == Right 35 && wStdM == Right 35 &&
         rStdN == Right 11 && wStdN == Right 11 &&
         isLeft rIdxOk && isLeft wIdxOk &&
         evalWithData [] (customIdx (T.LocalRef (fixtureBinder 8 "arbitrary"))) == Right 11 &&
         evalWithData [] wIdxExpr == Right 11 &&
         isLeft rIdxBad && isLeft wIdxBad &&
         rNamOk == Right 11 && wNamOk == Right 11 &&
         isLeft rNamBad && isLeft wNamBad &&
         isLeft rAbsFrom)
      let ok8 = T.SIntLit 8
          badGiven = T.SGivenScope ["missing"] ok8
          emptyG = T.SGivenScope [] ok8
      (_, wBadGiven) <- roundtripSchema8 badGiven
      (_, wEmptyG) <- roundtripSchema8 emptyG
      let slotD = fixtureBinder 8 "d"
          localFrame = T.SLocalLet slotD (mkBox 35) (T.SGivenScope ["d"] (boxField (T.SLocalUse slotD)))
          localNoFrame = T.SLocalLet slotD (mkBox 35) (boxField (T.SLocalUse slotD))
          lexFrame = T.SLet "d" (mkBox 35) (T.SGivenScope ["d"] (boxField (T.SVar "d")))
      (_, wLocalFrame) <- roundtripSchema8 localFrame
      (_, wLexFrame) <- roundtripSchema8 lexFrame
      check "Slice A12 lossless wire and SourceEquality preserve SGivenScope entry validation"
        (not (Equality.eqSExprBits ok8 badGiven) &&
         not (Equality.eqSExprBits ok8 emptyG) &&
         Equality.eqSExprBits emptyG wEmptyG &&
         Equality.eqSExprBits badGiven wBadGiven &&
         evalWithData [] ok8 == Right 8 &&
         isLeft (evalWithData [] badGiven) &&
         isLeft (evalWithData [] wBadGiven) &&
         evalWithData [] wEmptyG == Right 8 &&
         isLeft (evalWithData [boxDecl] localFrame) &&
         isLeft (evalWithData [boxDecl] wLocalFrame) &&
         not (Equality.eqSExprBits localFrame localNoFrame) &&
         evalWithData [boxDecl] lexFrame == Right 35 &&
         evalWithData [boxDecl] wLexFrame == Right 35)
      let bindScopeDecls e = T.SDeclScope [V.fromInt 0] (T.SLet "dictA" (mkBox 35)
            (T.SDeclScope [V.fromInt 1] (T.SLet "dictB" (mkBox 11)
              (T.SLocalLet (fixtureBinder 8 "lex") (mkBox 71) (T.SLet "lexLex" (mkBox 71) e)))))
          mkModScope r = bindScopeDecls (boxField (T.SWantedScope "BoxD" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.GivenEvidence, r)])))
          mkModRefs r = bindScopeDecls (boxField (T.SWantedRefs "BoxD" [(T.GivenEvidence, r)]))
          scA = mkModScope (T.DeclRef (V.fromInt 0) "dictA")
          scB = mkModScope (T.DeclRef (V.fromInt 1) "dictB")
          scInvLoc = mkModScope (T.LocalRef (fixtureBinder 8 "lex"))
          scInvLex = mkModScope (T.LexicalRef "lexLex")
          rfInvLoc = mkModRefs (T.LocalRef (fixtureBinder 8 "lex"))
      (_, wScA) <- roundtripSchema8 scA
      (_, wScB) <- roundtripSchema8 scB
      (_, wScInvLoc) <- roundtripSchema8 scInvLoc
      (_, wScInvLex) <- roundtripSchema8 scInvLex
      let scopeCacheDir = directory ++ "/slice-a12-wanted-scope"
          diskLocalBind e = T.SLocalLet (fixtureBinder 8 "lex") (mkBox 71) e
          diskValidExpr = diskLocalBind (boxField (T.SWantedRefs "BoxD" [(T.GivenEvidence, T.LocalRef (fixtureBinder 8 "lex"))]))
          diskInvalidExpr = diskLocalBind (boxField (T.SWantedScope "BoxD" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.GivenEvidence, T.LocalRef (fixtureBinder 8 "lex"))])))
      (_, wDiskInvalid) <- roundtripSchema8 diskInvalidExpr
      hDiskValid <- digest diskValidExpr
      hDiskInvalid <- digest diskInvalidExpr
      diskValid <- runGivenDisk False scopeCacheDir diskValidExpr
      diskInvalid <- runGivenDisk False scopeCacheDir diskInvalidExpr
      let openCacheDir = directory ++ "/slice-a12-wanted-scope-open"
      diskValidOpen <- runGivenDisk True openCacheDir diskValidExpr
      diskInvalidOpen <- runGivenDisk True openCacheDir diskInvalidExpr
      check "Slice A12 SWantedScope preserves decl-only module-base validation across lossless wire, SourceEquality, and disk cache"
        (evalWithData [boxDecl] scA == Right 35 && evalWithData [boxDecl] wScA == Right 35 &&
         evalWithData [boxDecl] scB == Right 11 && evalWithData [boxDecl] wScB == Right 11 &&
         Equality.eqSExprBits scA wScA &&
         not (Equality.eqSExprBits scA (mkModRefs (T.DeclRef (V.fromInt 0) "dictA"))) &&
         isLeft (evalWithData [boxDecl] scInvLoc) && isLeft (evalWithData [boxDecl] wScInvLoc) &&
         isLeft (evalWithData [boxDecl] scInvLex) && isLeft (evalWithData [boxDecl] wScInvLex) &&
         isLeft (evalWithData [boxDecl] diskInvalidExpr) && isLeft (evalWithData [boxDecl] wDiskInvalid) &&
         not (Equality.eqSExprBits scInvLoc rfInvLoc) &&
         not (Equality.eqSExprBits scInvLex (mkModRefs (T.LexicalRef "lexLex"))) &&
         hDiskValid /= hDiskInvalid &&
         diskValid == Right (71, 1, 0) &&
         isLeft diskInvalid &&
         diskValidOpen == Right (71, 1, 0) &&
         isLeft diskInvalidOpen)
      let extG = T.SGlobal (V.fromInt 8) "provider"
          letShadow = T.SLet "provider" (T.SIntLit 11) extG
          shadowCases =
            [ letShadow,
              T.SLam "provider" T.Nothing extG,
              T.SLetRec [("provider", T.InferRecursive, T.SIntLit 11)] extG,
              T.SCase (T.SIntLit 11) [T.SAlternative (T.SDefaultPattern (T.Just "provider")) extG],
              T.SEquations [([T.SDefaultPattern (T.Just "provider")], extG)],
              T.SBindDictionaries ["provider"] extG
            ]
          boundDecl = T.SDeclScope [V.fromInt 8] (T.SLet "provider" (T.SIntLit 35) (T.SLet "provider" (T.SIntLit 11) extG))
      check "Slice A12 Surface.freeNames separates lexical binders from free declaration references"
        (all (\e -> Surface.freeNames e == ["provider"]) shadowCases &&
         Surface.freeNames boundDecl == [] &&
         Classes.protectedSourceBody M.empty (M.fromList P.compareString [("provider", True)]) letShadow)
      let d8 = ["d1", "d2", "d3", "d4", "d5", "d6", "d7", "d8"]
          lits8 = map T.SIntLit [1 .. 8]
          abs8 packed = let b8 = T.SVar "d8" in if packed then T.SBindDictionaries d8 b8 else Std.dictionaryAbstraction d8 b8
          app8 packed = foldr (\(n, v) rest -> T.SLet n v rest)
            (T.SLet "fn" (abs8 False) (if packed then T.SApplyDictionaries (T.LexicalRef "fn") d8 else Std.dictionaryApplication (T.LexicalRef "fn") d8))
            (zip d8 lits8)
          formsDir = directory ++ "/slice-a12-forms"
      fCold <- expect =<< CG.compileLowered True "a12-forms" "a12-compiler" (fromString formsDir) [] [] [("a", T.Nothing, app8 True), ("b", T.Nothing, app8 False)]
      let (_, qFC, _, sFC) = CG.checkedResult fCold
      _ <- expect =<< G.publish sFC
      fWarm <- expect =<< CG.compileLowered True "a12-forms" "a12-compiler" (fromString formsDir) [] [] [("a", T.Nothing, app8 False), ("b", T.Nothing, app8 False)]
      let (_, qFW, _, sFW) = CG.checkedResult fWarm
      _ <- expect =<< G.publish sFW
      let prepHash sess tag = [G.nodeHash v | (k, v) <- M.toList (G.currentNodes sess), isInfixOf "Prepared" (HostText.unpack k) && isInfixOf tag (HostText.unpack k)]
      check "Slice A12 LoweredSyntax memo preserves Prepared digest independence across batched vs expanded dictionary forms"
        (not (Equality.eqPreparedSExprBits (app8 True) (app8 False)) &&
         Q.inferredCount qFC == 2 && Q.reusedCount qFC == 0 &&
         Q.inferredCount qFW == 1 && Q.reusedCount qFW == 1 &&
         prepHash sFC "1:b" == prepHash sFW "1:b")
    -- Slice A13 · Phase 5 controls: indexed fallback custom hooks + PrimitiveHook, SWanted-unit given validation,
    -- unreachable SSharedBind failures, uniform Constraint decl-only checks, empty-frame SourceEquality, and owner-free keys
    do
      let isLeft v = case v of { Left _ -> True; Right _ -> False }
          falseFn13 = T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SBoolLit False))
          constConv13 = T.SLam "s" T.Nothing (T.SIntLit 7)
          pat13 e c = T.SOverloadedStringPattern (T.CharString [120]) e c
          case7 p = T.SCase (T.SIntLit 7) [T.SAlternative p (T.SIntLit 35), T.SAlternative wild (T.SIntLit 11)]
          localWrap wrap = T.SLet "eq" falseFn13 (T.SLet "from" constConv13 (wrap (case7 (pat13 "eq" "from"))))
          openAnn13 = T.SAnnotation [] (T.SArrow (T.STVar "a") (T.STVar "a"))
          annWrap body = T.SLet "keep" (T.SAnn (T.SLam "n" T.Nothing (T.SVar "n")) openAnn13) body
          mkMain13 e = mkMod "MainA13" [] [] [] [] (T.Just e)
          linkBoth13 ms = do
            wms <- mapM (\m -> snd <$> wireMod m) ms
            r <- linkEval ms
            w <- linkEval wms
            pure (r, w)
      (rSrcDef, wSrcDef) <- linkBoth13 [mkMain13 (localWrap T.SSourceDefinition)]
      (rEmptyRec, wEmptyRec) <- linkBoth13 [mkMain13 (localWrap (T.SLetRec []))]
      (rOpenAnn, wOpenAnn) <- linkBoth13 [mkMain13 (localWrap annWrap)]
      let hasErr13 needle res = case res of { Left msg -> isInfixOf needle msg; Right _ -> False }
          bEq0 = fixtureBinder 0 "eq"
          bEq1 = fixtureBinder 1 "eq"
          bConv = fixtureBinder 2 "from"
          rShadow = R.Let bEq0 (R.Lam (fixtureBinder 3 "a") T.Nothing (R.Lam (fixtureBinder 4 "b") T.Nothing (R.BoolLit False)))
            (R.Let bConv (R.Lam (fixtureBinder 5 "s") T.Nothing (R.IntLit 7))
              (R.Let bEq1 (R.Lam (fixtureBinder 6 "a") T.Nothing (R.Lam (fixtureBinder 7 "b") T.Nothing (R.BoolLit True)))
                (R.Let (fixtureBinder 8 "keep") (R.Ann (R.Lam (fixtureBinder 9 "n") T.Nothing (R.Local (fixtureBinder 9 "n"))) openAnn13)
                  (R.Case (R.IntLit 7) [(R.CustomStringPattern (T.CharString [120]) (R.LocalHook bEq0) (R.LocalHook bConv), R.IntLit 35), (R.DefaultPattern T.Nothing, R.IntLit 11)]))))
          fallbackS = R.indexedExpr (\_ -> "unused") rShadow
          fallbackPreservesOuter = case fallbackS of
            T.SLet eqOuter _ (T.SLet convOuter _ (T.SLet eqInner _ (T.SLet _ _ (T.SCase _ [T.SAlternative (T.SIndexedStringPattern _ (T.LexicalRef eqHook) (T.LexicalRef convHook)) _, _])))) ->
              eqOuter /= eqInner && eqHook == eqOuter && convHook == convOuter
            _ -> False
      let primImp = T.Import "MLF.Primitive" False T.Nothing T.Everything
          primMod = mkMod "MainA13P" [primImp] [] [] [] (T.Just (T.SLet "from" constConv13 (case7 (pat13 "eqInt" "from"))))
      (rPrimHook, wPrimHook) <- linkBoth13 [primMod]
      check "Slice A13 indexedFallback preserves local custom string hooks and Module resolves primitive hooks"
        (rSrcDef == Right 11 && wSrcDef == Right 11 &&
         rEmptyRec == Right 11 && wEmptyRec == Right 11 &&
         hasErr13 "unbound annotation type variable: a" rOpenAnn &&
         hasErr13 "unbound annotation type variable: a" wOpenAnn &&
         fallbackPreservesOuter &&
         rPrimHook == Right 35 && wPrimHook == Right 35)
      let gPrim = T.SGivenScope ["printInt"] (T.SIntLit 35)
          gStack = T.SGivenScope ["$MLF.Stack.callStack"] (T.SIntLit 35)
          gPrimBound = T.SLet "printInt" (T.SIntLit 1) (T.SGivenScope ["printInt"] (T.SIntLit 35))
          gRecUnsigned = T.SLetRec [("f", T.InferRecursive, T.SLam "x" T.Nothing (T.SGivenScope ["f"] (T.SVar "x")))]
            (T.SApp (T.SVar "f") (T.SIntLit 35))
          intToInt = T.SAnnotation [] (T.SArrow (T.SCon "Int" []) (T.SCon "Int" []))
          gRecSigned = T.SLetRec [("f", T.CheckRecursive intToInt, T.SLam "x" T.Nothing (T.SGivenScope ["f"] (T.SVar "x")))]
            (T.SApp (T.SVar "f") (T.SIntLit 35))
      (_, wGPrim) <- roundtripSchema8 gPrim
      (_, wGStack) <- roundtripSchema8 gStack
      (_, wGPrimBound) <- roundtripSchema8 gPrimBound
      (_, wGRecUnsigned) <- roundtripSchema8 gRecUnsigned
      (_, wGRecSigned) <- roundtripSchema8 gRecSigned
      check "Slice A13 SGivenScope wire guard rejects unbound builtins and unsigned recursion while accepting valid controls"
        (isLeft (evalWithData [] gPrim) && isLeft (evalWithData [] wGPrim) &&
         isLeft (evalWithData [] gStack) && isLeft (evalWithData [] wGStack) &&
         evalWithData [] gPrimBound == Right 35 && evalWithData [] wGPrimBound == Right 35 &&
         isLeft (evalWithData [] gRecUnsigned) && isLeft (evalWithData [] wGRecUnsigned) &&
         evalWithData [] gRecSigned == Right 35 && evalWithData [] wGRecSigned == Right 35)
      let failWanted = boxField (T.SWantedRefs "BoxD" [(T.GivenEvidence, T.LexicalRef "g")])
          idBind = T.SLam "x" T.Nothing (T.SLam "k" T.Nothing (T.SApp (T.SVar "k") (T.SVar "x")))
          deadBind pat = T.SSharedBind pat (T.SIntLit 1) (T.SIntLit 35) idBind failWanted
          deadIrref pat = T.SGivenScope ["g"] (deadBind pat)
          irrefPats = [T.SDefaultPattern T.Nothing, T.SAsPattern "a" (T.SDefaultPattern T.Nothing), T.SLazyPattern (T.SDefaultPattern T.Nothing)]
      forM_ irrefPats $ \pat -> do
        let withF = deadIrref pat
            withoutF = deadBind pat
        (bWith, wWith) <- roundtripSchema8 withF
        (bWithout, wWithout) <- roundtripSchema8 withoutF
        sameBytes <- P.byteArrayEqual bWith bWithout
        check "Slice A13 unreachable SSharedBind failure branch never elides outer SGivenScope on schema 8"
          (isLeft (evalWithData [boxDecl] withF) &&
           isLeft (evalWithData [boxDecl] wWith) &&
           evalWithData [boxDecl] withoutF == Right 35 &&
           evalWithData [boxDecl] wWithout == Right 35 &&
           not sameBytes &&
           not (Equality.eqSExprBits withF withoutF))
      let memoBoth firstValid = T.SDeclScope [V.fromInt 0] (T.SLet "dictA" (mkBox 35)
            (T.SLocalLet (fixtureBinder 8 "loc") (mkBox 35)
              (let okS = boxField (T.SWantedScope "BoxD" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.GivenEvidence, T.DeclRef (V.fromInt 0) "dictA")]))
                   badS = boxField (T.SWantedScope "BoxD" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.GivenEvidence, T.LocalRef (fixtureBinder 8 "loc"))]))
               in if firstValid then T.SApp (T.SApp (T.SPrimitive T.PAddInt) okS) badS
                  else T.SApp (T.SApp (T.SPrimitive T.PAddInt) badS) okS)))
      check "Slice A13 repeated same-owner SWantedScope enforces decl-only check on shared-table hit in both orders"
        (isLeft (evalWithData [boxDecl] (memoBoth True)) &&
         isLeft (evalWithData [boxDecl] (memoBoth False)))
      let reservedLex = "$MLF.Primitive.module-evidence:x"
          eqLeft = T.SLet reservedLex (mkBox 35) (T.SGivenScope [] (boxField (T.SWantedScope "BoxD" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.GivenEvidence, T.LexicalRef "x")]))))
          eqRight = T.SLet reservedLex (mkBox 35) (boxField (T.SWantedRefs "BoxD" [(T.GivenEvidence, T.LexicalRef reservedLex)]))
      check "Slice A13 empty SGivenScope never equates invalid SWantedScope with valid SWantedRefs"
        (isLeft (evalWithData [boxDecl] eqLeft) &&
         evalWithData [boxDecl] eqRight == Right 35 &&
         not (Equality.eqSExprBits eqLeft eqRight) &&
         not (Equality.eqSExprBits eqRight eqLeft) &&
         not (Equality.eqSProgram (T.SProgram [boxDecl] eqLeft) (T.SProgram [boxDecl] eqRight)) &&
         not (Equality.eqSourceModule (mkMain13 eqLeft) (mkMain13 eqRight)))
      let ownerDead k = T.SLocalLet (fixtureBinder 8 "loc") (mkBox 71)
            (T.SSharedBind (T.SDefaultPattern T.Nothing) (T.SIntLit 1) (T.SIntLit 11) idBind
              (boxField (T.SWantedScope "BoxD" (T.CandidateEnvironment (T.ModuleScope (V.fromInt k)) [(T.GivenEvidence, T.LocalRef (fixtureBinder 8 "loc"))]))))
      hOwn4 <- digest (ownerDead 4)
      hOwn87 <- digest (ownerDead 87)
      let ownDir = directory ++ "/slice-a13-owner-key"
      o1 <- runGivenDisk True ownDir (ownerDead 4)
      o2 <- runGivenDisk True ownDir (ownerDead 87)
      check "Slice A13 transient ModuleScope owner on invalid SWantedScope never perturbs Prepared digest or warm reuse"
        (hOwn4 == hOwn87 && o1 == Right (11, 1, 0) && o2 == Right (11, 0, 1))
      -- Slice A14 (Phase 6 audit): qualified primitive string hooks under local shadowing across
      -- Module.linkModules / linkModulesForCompilation / fallback; lexical $MLF.Stack.callStack
      -- evidence cache keys; exact complete double-let generated guard admission in Classes;
      -- missing-slot & duplicate-slot handling in Resolved.indexedFallback; and entry-order
      -- first-error preservation across schema 8.
      let qPrimImport = T.Import "MLF.Primitive" True (T.Just "P") T.Everything
          mkQualPrimMod eqHook convHook extraLet fallback =
            let falseFn = T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SBoolLit False))
                matchExpr = T.SCase (T.SIntLit 7)
                  [T.SAlternative (T.SOverloadedStringPattern (T.CharString [55]) eqHook convHook) (T.SIntLit 35),
                   T.SAlternative (T.SDefaultPattern T.Nothing) (T.SIntLit 11)]
                body = if fallback
                  then T.SSharedBind (T.SDefaultPattern T.Nothing) (T.SIntLit 1) matchExpr idBind
                    (T.SAnn (T.SIntLit 0) (T.SAnnotation [] (T.STVar "a")))
                  else matchExpr
                withConv = T.SLet "conv" (T.SLam "s" T.Nothing (T.SIntLit 7)) body
                root = extraLet falseFn withConv
            in T.SourceModule "Main.emlf" (T.Just "Main") T.Nothing [qPrimImport] [] [] [] [] (T.Just root) T.MlfHaskellV1 T.emptySourceFrontendDecls
          evalLinkedProg lm lower = case Classes.canonicalSourceProgram Set.empty (Modules.linkedProgram lm) of
            T.Left err -> Left (HostText.unpack err)
            T.Right modCanonical -> case lower modCanonical of
              T.Left err -> Left (HostText.unpack err)
              T.Right lowered -> case CompilerCore.finishFileCompilation lowered of
                T.Left err -> Left (HostText.unpack (CompilerCore.prettyError err))
                T.Right compiled -> case Runtime.prepare False (CompilerCore.compiledTerm compiled) of
                  T.Left err -> Left (HostText.unpack err)
                  T.Right (den, _) -> case Runtime.integer (Runtime.evaluate den (Runtime.REnv M.empty) (X.erase (CompilerCore.compiledTerm compiled))) of
                    T.Left err -> Left (HostText.unpack err)
                    T.Right n -> Right n
          evalResolvedMod m = case Modules.resolveSourceRoot T.NoImplicitPrelude [m] of
            T.Left err -> (Left (HostText.unpack err), Left (HostText.unpack err))
            T.Right crate ->
              let sm = Modules.resolvedContents (last (Modules.resolvedCrateModules crate))
                  naming = D.symbolName (Modules.renamedSymbols sm)
              in case Modules.resolvedBody sm of
                T.Nothing -> (Left "no body", Left "no body")
                T.Just rBody -> (evalWithData [] (R.namedExpr naming rBody), evalWithData [] (R.indexedExpr naming rBody))
          evalFullMod m = do
            fullComp <- Compiler.compileLinked T.NoImplicitPrelude [m]
            let fullRes = case fullComp of
                  T.Left err -> Left (HostText.unpack (Compiler.prettyError err))
                  T.Right compiled -> case Runtime.prepare False (Compiler.compiledTerm compiled) of
                    T.Left err -> Left (HostText.unpack err)
                    T.Right (den, _) -> case Runtime.integer (Runtime.evaluate den (Runtime.REnv M.empty) (X.erase (Compiler.compiledTerm compiled))) of
                      T.Left err -> Left (HostText.unpack err)
                      T.Right n -> Right n
            pure (evalResolvedMod m, fullRes)
          sameLinkedProgs a b = case (Modules.linkModules T.NoImplicitPrelude [a], Modules.linkModules T.NoImplicitPrelude [b],
                                      Modules.linkModulesForCompilation T.NoImplicitPrelude [a], Modules.linkModulesForCompilation T.NoImplicitPrelude [b]) of
            (T.Right la, T.Right lb, T.Right (ia, _), T.Right (ib, _)) ->
              Equality.eqSProgram (Modules.linkedProgram la) (Modules.linkedProgram lb) &&
              Equality.eqSProgram (Modules.linkedProgram ia) (Modules.linkedProgram ib)
            _ -> False
          evalLinkedMod m = do
            let namedProg = case Modules.linkModules T.NoImplicitPrelude [m] of
                  T.Left err -> Left (HostText.unpack err)
                  T.Right lm -> evalLinkedProg lm (Classes.lowerClassesWithScopes (Modules.linkedValueScopes lm) (Modules.linkedInstanceScopes lm))
                indexedProg = case Modules.linkModulesForCompilation T.NoImplicitPrelude [m] of
                  T.Left err -> Left (HostText.unpack err)
                  T.Right (lm, scopes) -> evalLinkedProg lm (Classes.lowerClassesInScopes scopes (Modules.linkedInstanceScopes lm))
            (_, fullRes) <- evalFullMod m
            pure (namedProg, indexedProg, fullRes)
          evalClassProg insts p = case Classes.lowerSeparateClasses M.empty insts p of
            T.Left err -> Left (HostText.unpack err)
            T.Right lowered -> case CompilerCore.finishFileCompilation lowered of
              T.Left err -> Left (HostText.unpack (CompilerCore.prettyError err))
              T.Right compiled -> case Runtime.prepare False (CompilerCore.compiledTerm compiled) of
                T.Left err -> Left (HostText.unpack err)
                T.Right (den, _) -> case Runtime.integer (Runtime.evaluate den (Runtime.REnv M.empty) (X.erase (CompilerCore.compiledTerm compiled))) of
                  T.Left err -> Left (HostText.unpack err)
                  T.Right n -> Right n
          reqPure lbl e = case e of
            T.Left err -> fail (lbl ++ ": " ++ HostText.unpack err)
            T.Right x -> pure x
          reqIO lbl act = act >>= reqPure lbl
          rtMod m = do
            bs <- reqIO "encode A14 module" (Wire.encode Wire.defaultLimits 8 [Structure.toSourceModule m])
            vals <- reqIO "decode A14 module" (Wire.decode Wire.defaultLimits 8 bs)
            case vals of
              [v] -> reqPure "fromSourceModule A14" (Structure.fromSourceModule v)
              _ -> fail "A14 expected single module"
      let mQualLocal = mkQualPrimMod "P.eqInt" "conv" (\f -> T.SLet "eqInt" f) False
          mQualFallback = mkQualPrimMod "P.eqInt" "conv" (\f -> T.SLet "eqInt" f) True
          mLexLocal = mkQualPrimMod "eqInt" "conv" (\f -> T.SLet "eqInt" f) True
          mConvShadow =
            let badConv = T.SLam "s" T.Nothing (T.SStringLit "bad")
                body = T.SSharedBind (T.SDefaultPattern T.Nothing) (T.SIntLit 1)
                  (T.SCase (T.SStringLit "7")
                    [T.SAlternative (T.SOverloadedStringPattern (T.CharString [55]) "P.eqString" "P.textFromChars") (T.SIntLit 35),
                     T.SAlternative (T.SDefaultPattern T.Nothing) (T.SIntLit 11)])
                  idBind (T.SAnn (T.SIntLit 0) (T.SAnnotation [] (T.STVar "a")))
            in T.SourceModule "Main.emlf" (T.Just "Main") T.Nothing [qPrimImport] [] [] [] []
              (T.Just (T.SLet "textFromChars" badConv body)) T.MlfHaskellV1 T.emptySourceFrontendDecls
      mQualLocalW <- rtMod mQualLocal
      mQualFallbackW <- rtMod mQualFallback
      mConvShadowW <- rtMod mConvShadow
      rQualLocal <- evalFullMod mQualLocal
      rQualLocalW <- evalFullMod mQualLocalW
      rQualFb <- evalLinkedMod mQualFallback
      rQualFbW <- evalFullMod mQualFallbackW
      rLexLocal <- evalLinkedMod mLexLocal
      rConvShadow <- evalFullMod mConvShadow
      rConvShadowW <- evalFullMod mConvShadowW
      check "Slice A14 qualified primitive string hooks resist local shadowing across linkModules, indexed fallback and wire"
        (rQualLocal == ((Right 35, Right 35), Right 35) &&
         rQualLocalW == ((Right 35, Right 35), Right 35) &&
         rQualFb == (Right 35, Right 35, Right 35) &&
         rQualFbW == ((Right 35, Right 35), Right 35) &&
         rLexLocal == (Right 11, Right 11, Right 11) &&
         rConvShadow == ((Right 35, Right 35), Right 35) &&
         rConvShadowW == ((Right 35, Right 35), Right 35) &&
         sameLinkedProgs mQualLocal mQualLocalW &&
         sameLinkedProgs mQualFallback mQualFallbackW &&
         sameLinkedProgs mConvShadow mConvShadowW)
      let stackKey = "$MLF.Stack.callStack"
          stackEvOuter = T.SLet stackKey (mkBox 35) (T.SLet "other" (mkBox 11) (T.SGivenScope [stackKey] (boxField (T.SWantedScope "BoxD" (T.CandidateEnvironment T.GlobalScope [])))))
          stackEvInner = T.SLet "other" (mkBox 35) (T.SLet stackKey (mkBox 11) (T.SGivenScope [stackKey] (boxField (T.SWantedScope "BoxD" (T.CandidateEnvironment T.GlobalScope [])))))
          stackEvMissing = T.SLet "other" (mkBox 35) (T.SGivenScope [stackKey] (T.SIntLit 24))
          stackEvPresent = T.SLet stackKey (mkBox 35) (T.SGivenScope [stackKey] (T.SIntLit 24))
      hStOuter <- digest stackEvOuter
      hStInner <- digest stackEvInner
      hStPresent <- digest stackEvPresent
      hStMissing <- digest stackEvMissing
      let stDirA = directory ++ "/slice-a14-stack-ev-file"
          stDirB = directory ++ "/slice-a14-stack-ev-low"
          stDirMiss = directory ++ "/slice-a14-stack-ev-miss"
      sf1 <- runGivenDisk False stDirA stackEvOuter
      sf2 <- runGivenDisk False stDirA stackEvInner
      sf3 <- runGivenDisk False stDirA stackEvOuter
      sl1 <- runGivenDisk True stDirB stackEvOuter
      sl2 <- runGivenDisk True stDirB stackEvInner
      sm1 <- runGivenDisk True stDirMiss stackEvPresent
      sm2 <- runGivenDisk True stDirMiss stackEvMissing
      sm3 <- runGivenDisk True stDirMiss stackEvPresent
      check "Slice A14 lexical $MLF.Stack.callStack evidence candidates produce distinct Prepared keys and safe warm edits"
        (hStOuter /= hStInner && hStPresent /= hStMissing &&
         sf1 == Right (35, 1, 0) && sf2 == Right (11, 1, 0) && sf3 == Right (35, 1, 0) &&
         sl1 == Right (35, 1, 0) && sl2 == Right (11, 1, 0) &&
         sm1 == Right (24, 1, 0) && isLeft sm2 && sm3 == Right (24, 0, 1))
      let cDecl14 = T.SClassDecl "C14" [("a", T.Star)] [] [("pick14", T.SArrow (T.STVar "a") (T.SCon "Int" []))]
          iDecl14 = T.SInstanceDecl [] [] "C14" [T.SCon "Int" []] [("pick14", T.SLam "x" T.Nothing (T.SVar "x"))]
          forgedClass nm = T.SClassProgram [] [cDecl14] [iDecl14]
            (T.SLet nm (T.SIntLit 71) (T.SLet "real" (T.SConstructor "()")
              (T.SCase (T.SWanted "()" [(T.GivenEvidence, nm), (T.GivenEvidence, "real")])
                [T.SAlternative (T.SConstructorPattern "()" []) (T.SIntLit 35)])))
          nestedFrames = T.SLet "ev" (T.SConstructor "()") (T.SLet "u" (T.SConstructor "()")
            (T.SGivenScope ["ev"] (T.SGivenScope ["u"] (T.SIntLit 35))))
      (_, wNestedFrames) <- roundtripSchema8 nestedFrames
      nfFile <- runGivenDisk False (directory ++ "/slice-a14-nested-guard") wNestedFrames
      let forgedRejects = all (\nm -> isLeft (evalClassProg ["inst14"] (forgedClass nm)))
            ["$MLF.Given.0", "$MLF.Given.x", "$MLF.Given.", "ordinary"]
          realFrameClass = T.SClassProgram [] [cDecl14] [iDecl14]
            (T.SLet "real" (T.SConstructor "()") (T.SGivenScope ["real"] (T.SApp (T.SVar "pick14") (T.SIntLit 35))))
      bsRealFrame <- reqIO "encode A14 class prog" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram realFrameClass])
      wRealFrame <- do
        vs <- reqIO "decode A14 class prog" (Wire.decode Wire.defaultLimits 8 bsRealFrame)
        case vs of { [v] -> reqPure "fromSProgram A14" (Structure.fromSProgram v); _ -> fail "A14 class prog" }
      check "Slice A14 Classes rejects forged SWanted holes and admits complete nested generated guards"
        (forgedRejects &&
         evalClassProg ["inst14"] realFrameClass == Right 35 &&
         evalClassProg ["inst14"] wRealFrame == Right 35 &&
         nfFile == Right (35, 1, 0))
      let guardOpenFallback body = R.SharedBind (R.DefaultPattern (T.Just (fixtureBinder 80 "s"))) (R.IntLit 1) body
            (R.Lam (fixtureBinder 81 "a") T.Nothing (R.Lam (fixtureBinder 82 "k") T.Nothing
              (R.App (R.Local (fixtureBinder 82 "k")) (R.Local (fixtureBinder 81 "a")))))
            (R.Ann (R.IntLit 0) (T.SAnnotation [] (T.STVar "unknown")))
          bx0 = fixtureBinder 0 "x"
          by0 = fixtureBinder 0 "y"
          bMiss9 = fixtureBinder 9 "x"
          bConv6 = fixtureBinder 6 "conv"
          rFalse = R.Lam (fixtureBinder 2 "a") T.Nothing (R.Lam (fixtureBinder 3 "b") T.Nothing (R.BoolLit False))
          rConv = R.Lam (fixtureBinder 4 "s") T.Nothing (R.IntLit 7)
          rMissUse = R.Let bx0 (R.IntLit 35) (guardOpenFallback (R.Local bMiss9))
          rBoundAlt = R.Let bx0 (R.IntLit 35) (guardOpenFallback (R.Local (fixtureBinder 0 "alt")))
          rMissHook = R.Let bx0 rFalse (R.Let bConv6 rConv (guardOpenFallback
            (R.Case (R.IntLit 7)
              [(R.CustomStringPattern (T.CharString [55]) (R.LocalHook bMiss9) (R.LocalHook bConv6), R.IntLit 35),
               (R.DefaultPattern T.Nothing, R.IntLit 11)])))
          rDupSlotEq = R.App (R.App (R.Equations
            [([R.DefaultPattern (T.Just bx0), R.DefaultPattern (T.Just by0)], guardOpenFallback (R.IntLit 35))])
            (R.IntLit 3)) (R.IntLit 4)
          rDupSlotAs = R.Case (R.IntLit 7) [(R.AsPattern bx0 (R.DefaultPattern (T.Just by0)), guardOpenFallback (R.IntLit 35))]
          rDistinctEq = R.App (R.App (R.Equations
            [([R.DefaultPattern (T.Just bx0), R.DefaultPattern (T.Just (fixtureBinder 1 "y"))], guardOpenFallback (R.Local bx0))])
            (R.IntLit 3)) (R.IntLit 4)
          evalResolved r = evalWithData [] (R.indexedExpr (const "entry") r)
      check "Slice A14 Resolved.indexedFallback rejects missing slots and same-slot duplicates while preserving bound slots"
        (isLeft (evalResolved rMissUse) &&
         evalResolved rBoundAlt == Right 35 &&
         isLeft (evalResolved rMissHook) &&
         isLeft (evalResolved rDupSlotEq) &&
         isLeft (evalResolved rDupSlotAs) &&
         evalResolved rDistinctEq == Right 3)
      let ordAB = T.SGivenScope ["a", "b"] (boxField (T.SWantedRefs "BoxD" [(T.GivenEvidence, T.LexicalRef "a")]))
          ordBA = T.SGivenScope ["b", "a"] (boxField (T.SWantedRefs "BoxD" [(T.GivenEvidence, T.LexicalRef "a")]))
      (bsAB, wAB) <- roundtripSchema8 ordAB
      (bsBA, wBA) <- roundtripSchema8 ordBA
      sameOrdBytes <- P.byteArrayEqual bsAB bsBA
      check "Slice A14 SGivenScope preserves first-error candidate ordering across schema 8"
        (evalWithData [boxDecl] ordAB == Left "Inference: dictionary candidate is out of scope: a" &&
         evalWithData [boxDecl] wAB == Left "Inference: dictionary candidate is out of scope: a" &&
         evalWithData [boxDecl] ordBA == Left "Inference: dictionary candidate is out of scope: b" &&
         evalWithData [boxDecl] wBA == Left "Inference: dictionary candidate is out of scope: b" &&
         not sameOrdBytes &&
         not (Equality.eqSExprBits ordAB ordBA))
      -- Slice A15 (Phase 7 audit): SApplyDictionaries lexical callee key & schema 8 / SourceEquality
      -- separation, type-variable lexical Prepared keys, Resolved.indexedFallback external-interface
      -- isolation & non-wrapping Int64 primitive-hook slots, exact leading-prefix SGivenScope order,
      -- strict consecutive Classes.generatedGivenGuard admission, and deep nested frame encoding.
      let dictNames = ["d1", "d2", "d3", "d4", "d5", "d6", "d7", "d8"]
          constDict k = foldr (\d -> T.SLam d T.Nothing) (T.SIntLit k) dictNames
          packFn outer = foldr (\d -> T.SLet d (T.SIntLit 1))
            (T.SLet (if outer then stackKey else "outer") (constDict 35)
              (T.SLet (if outer then "inner" else stackKey) (constDict 11)
                (T.SApplyDictionaries (T.LexicalRef stackKey) dictNames)))
            dictNames
          packFnA = packFn True
          packFnB = packFn False
      hPackFnA <- digest packFnA
      hPackFnB <- digest packFnB
      pff1 <- runGivenDisk False (directory ++ "/slice-a15-packfn-file") packFnA
      pff2 <- runGivenDisk False (directory ++ "/slice-a15-packfn-file") packFnB
      pff3 <- runGivenDisk False (directory ++ "/slice-a15-packfn-file") packFnA
      pfl1 <- runGivenDisk True (directory ++ "/slice-a15-packfn-low") packFnB
      pfl2 <- runGivenDisk True (directory ++ "/slice-a15-packfn-low") packFnA
      check "Slice A15 SApplyDictionaries lexical callee $MLF.Stack.callStack isolates Prepared keys and bidirectional warm caches"
        (hPackFnA /= hPackFnB &&
         evalWithData [] packFnA == Right 35 &&
         evalWithData [] packFnB == Right 11 &&
         pff1 == Right (35, 1, 0) && pff2 == Right (11, 1, 0) && pff3 == Right (35, 1, 0) &&
         pfl1 == Right (11, 1, 0) && pfl2 == Right (35, 1, 0))
      let coerceInt e = T.SApp (T.SApp (T.SPrimitive T.PAddInt) e) (T.SIntLit 0)
          packCall isPacked callee =
            if callee
            then foldr (\d -> T.SLet d (T.SIntLit 1))
              (T.SLet stackKey (constDict 35)
                (coerceInt (if isPacked
                  then T.SApplyDictionaries (T.LexicalRef stackKey) dictNames
                  else foldl T.SApp (T.SVar stackKey) (map T.SVar dictNames))))
              dictNames
            else foldr (\d -> T.SLet d (T.SIntLit 1))
              (T.SLet stackKey (T.SIntLit 35)
                (T.SLet "fn" (foldr (\d -> T.SLam d T.Nothing) (T.SVar "d1") dictNames)
                  (coerceInt (if isPacked
                    then T.SApplyDictionaries (T.LexicalRef "fn") (stackKey : tail dictNames)
                    else foldl T.SApp (T.SVar "fn") (map T.SVar (stackKey : tail dictNames))))))
              (tail dictNames)
      forM_ [True, False] $ \isCallee -> do
        let rawPacked = packCall True isCallee
            rawExplicit = packCall False isCallee
        (bsPacked, wPacked) <- roundtripSchema8 rawPacked
        (bsExplicit, wExplicit) <- roundtripSchema8 rawExplicit
        samePair <- P.byteArrayEqual bsPacked bsExplicit
        check "Slice A15 schema 8, literal and SourceEquality separate lexical SApplyDictionaries from intrinsic SApp/SVar"
          (evalClassProg [] (T.SProgram [] rawPacked) == Right 35 &&
           evalClassProg [] (T.SProgram [] wPacked) == Right 35 &&
           isLeft (evalClassProg [] (T.SProgram [] rawExplicit)) &&
           isLeft (evalClassProg [] (T.SProgram [] wExplicit)) &&
           not samePair &&
           PreludeLiteral.sourceExpression rawPacked /= PreludeLiteral.sourceExpression rawExplicit &&
           not (Equality.eqSProgram (T.SProgram [] rawPacked) (T.SProgram [] rawExplicit)) &&
           not (Equality.eqSProgram (T.SProgram [] rawExplicit) (T.SProgram [] rawPacked)) &&
           Equality.eqSProgram (T.SProgram [] rawPacked) (T.SProgram [] wPacked) &&
           Equality.eqSProgram (T.SProgram [] wPacked) (T.SProgram [] rawPacked))
      let intTy15 = T.SCon "Int" []
          boolTy15 = T.SCon "Bool" []
          mkDoubleTy swap =
            let (outerN, innerN) = if swap then (stackKey, "unused") else ("unused", stackKey)
            in T.SSignature (T.SIntLit 35)
              (T.SAnnotation [] (T.SForall T.Flexible outerN intTy15
                (T.SForall T.Flexible innerN boolTy15 (T.STVar stackKey))))
          tyGood = mkDoubleTy True
          tyBad = mkDoubleTy False
          mkSingleTy bound =
            let sig = T.SAnnotation [] (T.SForall T.Flexible (if bound then stackKey else "absent") T.SBottom
                  (T.SArrow (T.STVar stackKey) (T.STVar stackKey)))
            in T.SLet "f" (T.SSignature (T.SLam "x" T.Nothing (T.SVar "x")) sig) (T.SApp (T.SVar "f") (T.SIntLit 35))
          dataFieldKey key = T.DataDecl "Wrapped15" []
            [T.ConstructorDecl "Wrap15" [T.Quantified key T.Star (T.Function (T.Parameter stackKey) (T.Parameter stackKey))]]
      hTyGood <- digest tyGood
      hTyBad <- digest tyBad
      hSingleOk <- digest (mkSingleTy True)
      hSingleBad <- digest (mkSingleTy False)
      tf1 <- runGivenDisk False (directory ++ "/slice-a15-tyvar-file") tyGood
      tf2 <- runGivenDisk False (directory ++ "/slice-a15-tyvar-file") tyBad
      tl1 <- runGivenDisk True (directory ++ "/slice-a15-tyvar-low") tyGood
      tl2 <- runGivenDisk True (directory ++ "/slice-a15-tyvar-low") tyBad
      check "Slice A15 type variables named $MLF.Stack.callStack use lexical Prepared keys across expressions and datatypes"
        (hTyGood /= hTyBad && hSingleOk /= hSingleBad &&
         Q.encodeDatatype (dataFieldKey stackKey) /= Q.encodeDatatype (dataFieldKey "other") &&
         evalWithData [] tyGood == Right 35 && isLeft (evalWithData [] tyBad) &&
         evalWithData [] (mkSingleTy True) == Right 35 && isLeft (evalWithData [] (mkSingleTy False)) &&
         tf1 == Right (35, 1, 0) && isLeft tf2 &&
         tl1 == Right (35, 1, 0) && isLeft tl2)
      let extFreeName = "$MLF.Primitive.free-local:x"
          runExtFallback isHook useGlobal = do
            let syms = D.symbols [(extFreeName, False), ("entry", False)]
                [extId, ownerId] = V.indices (D.symbolNodes syms)
                libConv = R.Lam (fixtureBinder 4 "s") T.Nothing (R.IntLit 7)
                body =
                  if isHook
                  then R.Let (fixtureBinder 3 "conv") libConv
                    (R.Case (R.IntLit 7)
                      [(R.CustomStringPattern (T.CharString [120])
                          (if useGlobal then R.GlobalHook extId else R.LocalHook bMiss9)
                          (R.LocalHook (fixtureBinder 3 "conv")),
                        R.IntLit 35),
                       (R.DefaultPattern T.Nothing, R.IntLit 11)])
                  else if useGlobal then R.Global extId else R.Local bMiss9
                srcTy = if isHook then T.SArrow intTy15 (T.SArrow intTy15 boolTy15) else intTy15
                xt = if isHook then T.XArrow (T.XCon "Int" []) (T.XArrow (T.XCon "Int" []) (T.XCon "Bool" [])) else T.XCon "Int" []
                imp = Separate.UnitInterface "Lib15" [] [] [] [] [] [(extFreeName, xt)] "fixture15"
                scopes = D.indexedScopes syms [(extId, IS.empty), (ownerId, IS.empty)]
                inp = Source.ResolvedInput (D.BoundValues syms [D.Bound ownerId (T.Just (T.SAnnotation [] intTy15)) (guardOpenFallback body)])
                storeDir = fromString (directory ++ "/slice-a15-ext-" ++ show isHook ++ "-" ++ show useGlobal)
            case Source.sourcePlanWith inp (M.singleton extFreeName srcTy) [] [] [] [] scopes [] of
              T.Right (Source.SourceRoute plan', T.Right _) -> do
                rCold <- CG.compileFile True "a15-ext" "a15-v1" storeDir [imp] (M.singleton extFreeName False) plan'
                case rCold of
                  T.Left err -> pure (Left (HostText.unpack err), Left (HostText.unpack err))
                  T.Right stCold -> do
                    let (_, _, _, sessCold) = CG.checkedResult stCold
                    _ <- G.publish sessCold
                    rWarm <- CG.compileFile True "a15-ext" "a15-v1" storeDir [imp] (M.singleton extFreeName False) plan'
                    pure (Right True, case rWarm of { T.Left e -> Left (HostText.unpack e); T.Right _ -> Right True })
              T.Left err -> pure (Left (HostText.unpack err), Left (HostText.unpack err))
              _ -> pure (Left "no plan", Left "no plan")
      (extReadMissC, extReadMissW) <- runExtFallback False False
      (extReadGlobC, extReadGlobW) <- runExtFallback False True
      (extHookMissC, extHookMissW) <- runExtFallback True False
      (extHookGlobC, extHookGlobW) <- runExtFallback True True
      let maxSlotMod = T.SourceModule "Main15Max.emlf" (T.Just "Main15Max") T.Nothing [qPrimImport] [] [] [] []
            (T.Just (T.SLet "answer" (T.SIntLit 35)
              (T.SCase (T.SStringLit "x")
                [T.SAlternative (T.SOverloadedStringPattern (T.CharString [120]) "P.eqString" "P.textFromChars") (T.SVar "answer"),
                 T.SAlternative (T.SDefaultPattern T.Nothing) (T.SIntLit 11)])))
            T.MlfHaskellV1 T.emptySourceFrontendDecls
          maxSlotCheck = case Modules.resolveSourceRoot T.NoImplicitPrelude [maxSlotMod] of
            T.Left _ -> False
            T.Right crate ->
              let sm = Modules.resolvedContents (last (Modules.resolvedCrateModules crate))
                  naming = D.symbolName (Modules.renamedSymbols sm)
              in case Modules.resolvedBody sm of
                T.Nothing -> False
                T.Just rBody -> case Fresh.runFreshState (R.relocateLocals rBody) 0 Set.empty of
                  T.Left _ -> False
                  T.Right (_, lim, _) -> case Fresh.runFreshState (R.relocateLocals rBody) (maxBound - lim) Set.empty of
                    T.Left _ -> False
                    T.Right (reloc, _, _) ->
                      let ix = R.indexedExpr naming reloc
                          primSlots t = case t of
                            T.SLocalLet (T.Binder j _) (T.SPrimitive _) rest -> V.toInt j : primSlots rest
                            _ -> []
                          ps = primSlots ix
                      in length ps == 2 && all (>= 0) ps && evalWithData [] ix == Right 35
      check "Slice A15 Resolved.indexedFallback isolates missing slots from external exports and avoids Int64 hook-slot wraparound"
        (isLeft extReadMissC && isLeft extReadMissW &&
         extReadGlobC == Right True && extReadGlobW == Right True &&
         isLeft extHookMissC && isLeft extHookMissW &&
         extHookGlobC == Right True && extHookGlobW == Right True &&
         maxSlotCheck)
      let wants15 ns = boxField (T.SWantedRefs "BoxD" [(T.GivenEvidence, T.LexicalRef n) | n <- ns])
          orderPairs15 =
            [("both-ab", wants15 ["a", "b"]),
             ("both-ba", wants15 ["b", "a"]),
             ("siblings", T.SApp (T.SApp (T.SPrimitive T.PAddInt) (wants15 ["b"])) (wants15 ["a"])),
             ("seen-plus-other", wants15 ["c", "a", "b"]),
             ("same-name", wants15 ["a", "a", "b"])]
      forM_ orderPairs15 $ \(lbl, body) -> do
        let x = T.SGivenScope ["a", "b"] body
            y = T.SGivenScope ["b", "a"] body
        (bx, wx) <- roundtripSchema8 x
        (by, wy) <- roundtripSchema8 y
        sameB <- P.byteArrayEqual bx by
        hx <- digest x
        hy <- digest y
        check ("Slice A15 SGivenScope preserves exact entry-order first error (" ++ lbl ++ ")")
          (evalWithData [boxDecl] x == Left "Inference: dictionary candidate is out of scope: a" &&
           evalWithData [boxDecl] wx == Left "Inference: dictionary candidate is out of scope: a" &&
           evalWithData [boxDecl] y == Left "Inference: dictionary candidate is out of scope: b" &&
           evalWithData [boxDecl] wy == Left "Inference: dictionary candidate is out of scope: b" &&
           not sameB &&
           not (Equality.eqSExprBits x y) && not (Equality.eqSExprBits y x) &&
           PreludeLiteral.sourceExpression x /= PreludeLiteral.sourceExpression y &&
           hx /= hy)
      let mixBody = wants15 ["missing", "f"]
          mixF = T.SLetRec [("f", T.InferRecursive, T.SLam "u" T.Nothing (T.SGivenScope ["f", "missing"] mixBody))] (T.SApp (T.SVar "f") (T.SIntLit 1))
          mixM = T.SLetRec [("f", T.InferRecursive, T.SLam "u" T.Nothing (T.SGivenScope ["missing", "f"] mixBody))] (T.SApp (T.SVar "f") (T.SIntLit 1))
      (_, wMixF) <- roundtripSchema8 mixF
      (_, wMixM) <- roundtripSchema8 mixM
      check "Slice A15 SGivenScope preserves mixed unsigned-recursion vs out-of-scope first error"
        (evalWithData [boxDecl] mixF == evalWithData [boxDecl] wMixF &&
         evalWithData [boxDecl] mixM == evalWithData [boxDecl] wMixM &&
         evalWithData [boxDecl] mixF /= evalWithData [boxDecl] mixM)
      let g0 = "$MLF.Given.0"
          g1 = "$MLF.Given.1"
          mkGuard w gr cs b = T.SClassProgram [] [cDecl14] [iDecl14]
            (T.SLet "e" (T.SConstructor "()")
              (T.SLet w (T.SConstructor "()") (T.SLet gr (T.SWanted "()" cs) b)))
          forgedGuards15 =
            [mkGuard "$MLF.Given.00" "$MLF.Given.000" [(T.GivenEvidence, "$MLF.Given.00"), (T.GivenEvidence, "e")] (T.SIntLit 35),
             mkGuard g1 g0 [(T.GivenEvidence, g1), (T.GivenEvidence, "e")] (T.SIntLit 35),
             mkGuard g0 g1 [(T.GivenEvidence, g0), (T.GivenEvidence, g0)] (T.SIntLit 35),
             mkGuard g0 g1 [(T.GivenEvidence, g0), (T.GivenEvidence, "e"), (T.GivenEvidence, "e")] (T.SIntLit 35),
             mkGuard g0 g1 [(T.GivenEvidence, g0), (T.GivenEvidence, g1)] (T.SIntLit 35)]
          ctorCollisionProg cName = T.SClassProgram
            [T.DataDecl "Ctor15" [] [T.ConstructorDecl cName [T.Applied "Int" []]]]
            [cDecl14] [iDecl14]
            (T.SLet "e" (T.SConstructor "()")
              (T.SGivenScope ["e"]
                (T.SCase (T.SApp (T.SConstructor cName) (T.SIntLit 35))
                  [T.SAlternative (T.SConstructorPattern cName [T.Just "x"]) (T.SApp (T.SVar "pick14") (T.SVar "x"))])))
          ctorExprLossless =
            let raw = T.SLet "e" (T.SConstructor "()") (T.SGivenScope ["e"] (T.SConstructor g0))
                lit = HostText.unpack (PreludeLiteral.sourceExpression raw)
            in isInfixOf "SGivenScope" lit && isInfixOf "$MLF.Given.0" lit
          deep96 = T.SLet "d" (T.SConstructor "()") (iterate (T.SGivenScope ["d"]) (T.SIntLit 35) !! 96)
      (_, wDeep96) <- roundtripSchema8 deep96
      ctorOk <- fmap and (mapM (\cn -> do
        let p = ctorCollisionProg cn
        bs <- reqIO "encode A15 ctor" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram p])
        vs <- reqIO "decode A15 ctor" (Wire.decode Wire.defaultLimits 8 bs)
        wp <- case vs of { [v] -> reqPure "fromSProgram A15 ctor" (Structure.fromSProgram v); _ -> fail "A15 ctor" }
        let rRaw = evalClassProg ["inst14"] p
            rWire = evalClassProg ["inst14"] wp
        pure (rRaw == rWire && Equality.eqSProgram p wp && (if cn == "Ordinary" then rRaw == Right 35 else isLeft rRaw)))
        ["Ordinary", g0, g1])
      check "Slice A15 rejects all hand-written SWanted double-lets, preserves constructor names losslessly, and round-trips 96-frame SGivenScope"
        (all (isLeft . evalClassProg ["inst14"]) forgedGuards15 &&
         isLeft (evalClassProg ["inst14"] (mkGuard g0 g1 [(T.GivenEvidence, g0), (T.GivenEvidence, "e")] (T.SIntLit 35))) &&
         ctorOk && ctorExprLossless &&
         evalWithData [] deep96 == Right 35 &&
         evalWithData [] wDeep96 == Right 35 &&
         Equality.eqSExprBits deep96 wDeep96)
      -- Slice A16 (Phase 8 audit): string-pattern hooks keep $MLF.Stack.callStack intrinsic
      -- beside SApplyDictionaries, open lexical $MLF.Stack.callStack uses $MLF.Lexical.N/(N+1)
      -- without sentinel collision and composes across compileFile/compileLowered, SGivenScope
      -- preserves first-error order on missing dictionary / leading DeclRef, and mixed manual
      -- double-let guard + inner raw SGivenScope agrees across raw and wire.
      let eqTrue16 = T.SLam "a" T.Nothing (T.SLam "b" T.Nothing (T.SBoolLit True))
          conv7_16 = T.SLam "s" T.Nothing (T.SIntLit 7)
          mkHook16 isEq isIdx nm =
            let eqN = if isEq then nm else "eq"
                cvN = if isEq then "cv" else nm
            in if isIdx
              then T.SIndexedStringPattern (T.CharString [120]) (T.LexicalRef eqN) (T.LexicalRef cvN)
              else T.SOverloadedStringPattern (T.CharString [120]) eqN cvN
          mkMixed16 isEq isIdx special =
            let binder = if special then stackKey else "custom16"
                val = if isEq then eqTrue16 else conv7_16
                trial = T.SLet "ignore8" (foldr (\d -> T.SLam d T.Nothing) (T.SIntLit 0) dictNames)
                  (T.SApplyDictionaries (T.LexicalRef "ignore8") (binder : replicate 7 "aa"))
                body = T.SCase (T.SIntLit 7)
                  [T.SAlternative (mkHook16 isEq isIdx binder) (T.SIntLit 35),
                   T.SAlternative (T.SDefaultPattern T.Nothing) (T.SIntLit 11)]
            in T.SLet binder val (T.SLet "cv" conv7_16 (T.SLet "eq" eqTrue16 (T.SLet "aa" (T.SIntLit 1)
                 (T.SLet "dd" trial body))))
          evalProg16 e = evalClassProg [] (T.SProgram [] e)
          rtProg16 e = do
            bs <- reqIO "encode A16 prog" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram (T.SProgram [] e)])
            vs <- reqIO "decode A16 prog" (Wire.decode Wire.defaultLimits 8 bs)
            case vs of
              [v] -> case Structure.fromSProgram v of
                T.Right (T.SProgram [] w) -> pure (bs, w)
                T.Left err -> fail ("fromSProgram A16: " ++ HostText.unpack err)
                _ -> fail "A16 unexpected program shape"
              _ -> fail "A16 expected single program"
      forM_ [(isEq, isIdx, sp) | isEq <- [True, False], isIdx <- [True, False], sp <- [True, False]] $ \(isEq, isIdx, sp) -> do
        let e = mkMixed16 isEq isIdx sp
        (b1, w) <- rtProg16 e
        (b2, _) <- rtProg16 w
        sameW <- P.byteArrayEqual b1 b2
        let rRaw = evalProg16 e
            rWire = evalProg16 w
        dFileR <- runGivenDisk False (directory ++ "/slice-a16-mix-f-" ++ show (isEq, isIdx, sp) ++ "-r") e
        dFileW <- runGivenDisk False (directory ++ "/slice-a16-mix-f-" ++ show (isEq, isIdx, sp) ++ "-w") w
        dLowR <- runGivenDisk True (directory ++ "/slice-a16-mix-l-" ++ show (isEq, isIdx, sp) ++ "-r") e
        dLowW <- runGivenDisk True (directory ++ "/slice-a16-mix-l-" ++ show (isEq, isIdx, sp) ++ "-w") w
        check ("Slice A16 mixed string-pattern hook + SApplyDictionaries (" ++ show (isEq, isIdx, sp) ++ ")")
          (sameW &&
           rRaw == rWire &&
           (if sp then isLeft rRaw else rRaw == Right 35) &&
           dFileR == dFileW && dLowR == dLowW &&
           (if sp then isLeft dFileR && isLeft dLowR else dFileR == Right (35, 1, 0) && dLowR == Right (35, 1, 0)))
      let sent16 = "$MLF.Primitive.free-lexical:$MLF.Stack.callStack"
          mkOpen16 callee nm =
            let expr = if callee
                  then T.SApplyDictionaries (T.LexicalRef nm) dictNames
                  else T.SLet "op16" (foldr (\d -> T.SLam d T.Nothing) (T.SVar (head dictNames)) dictNames)
                    (T.SApplyDictionaries (T.LexicalRef "op16") (nm : tail dictNames))
            in foldr (\d -> T.SLet d (T.SIntLit 1)) expr dictNames
          val16 callee k = if callee then constDict k else T.SIntLit k
      forM_ [True, False] $ \callee -> do
        let openA = mkOpen16 callee stackKey
            openB = mkOpen16 callee sent16
        (ba1, aw) <- roundtripSchema8 openA
        (ba2, _) <- roundtripSchema8 aw
        (bb1, bw) <- roundtripSchema8 openB
        sameOpen <- P.byteArrayEqual ba1 bb1
        idemOpen <- P.byteArrayEqual ba1 ba2
        let spliceBoth e = T.SLet stackKey (val16 callee 35) (T.SLet sent16 (val16 callee 11) e)
        (_, wholeA) <- roundtripSchema8 (spliceBoth openA)
        (_, wholeB) <- roundtripSchema8 (spliceBoth openB)
        let evals = map evalProg16 [spliceBoth openA, spliceBoth openB, spliceBoth aw, spliceBoth bw, wholeA, wholeB]
            expectedEvals = [Right 35, Right 11, Right 35, Right 11, Right 35, Right 11]
        dfA <- runGivenDisk False (directory ++ "/slice-a16-open-f-" ++ show callee ++ "-a") (spliceBoth openA)
        dfAw <- runGivenDisk False (directory ++ "/slice-a16-open-f-" ++ show callee ++ "-aw") (spliceBoth aw)
        dfBw <- runGivenDisk False (directory ++ "/slice-a16-open-f-" ++ show callee ++ "-bw") (spliceBoth bw)
        dlAw <- runGivenDisk True (directory ++ "/slice-a16-open-l-" ++ show callee ++ "-aw") (spliceBoth aw)
        let unboundA = T.SLet "ordinary" (val16 callee 35) openA
            unboundAw = T.SLet "ordinary" (val16 callee 35) aw
        check ("Slice A16 open lexical $MLF.Stack.callStack isolates sentinel and composes (" ++ show callee ++ ")")
          (not sameOpen && idemOpen &&
           not (Equality.eqSExprBits openA openB) && not (Equality.eqSExprBits openB openA) &&
           Equality.eqSExprBits openA aw && Equality.eqSExprBits aw openA &&
           PreludeLiteral.sourceExpression openA /= PreludeLiteral.sourceExpression openB &&
           evals == expectedEvals &&
           dfA == Right (35, 1, 0) && dfAw == Right (35, 1, 0) && dfBw == Right (11, 1, 0) && dlAw == Right (35, 1, 0) &&
           evalProg16 unboundA == Left "Inference: unbound variable: $MLF.Stack.callStack" &&
           evalProg16 unboundAw == Left "Inference: unbound variable: $MLF.Stack.callStack")
      let k16 x y = T.SApp (T.SApp (T.SLam "u1" T.Nothing (T.SLam "u2" T.Nothing (T.SIntLit 35))) x) y
          seen16 = T.SWantedRefs "BoxD" [(T.GivenEvidence, T.LexicalRef "a")]
          prefixCases16 =
            [("matched-missing-dict", T.SWantedRefs "NoSuchDict16" [(T.GivenEvidence, T.LexicalRef "a")], True, Left "Inference: dictionary candidate is out of scope: a"),
             ("scoped-missing-dict", T.SWantedScope "NoSuchDict16" (T.CandidateEnvironment T.GlobalScope []), False, Left "Inference: unknown data type: NoSuchDict16"),
             ("empty-unknown-dict", k16 (T.SWantedRefs "NoSuchDict16" []) seen16, False, Left "Inference: unknown data type: NoSuchDict16"),
             ("decl-unbound", k16 (T.SWantedRefs "BoxD" [(T.InstanceEvidence, T.DeclRef (V.fromInt 0) "missingDecl16")]) seen16, False, Left "Inference: dictionary candidate is out of scope: missingDecl16")]
      forM_ prefixCases16 $ \(lbl, body, expectSame, otherErr) -> do
        let withFrame = T.SGivenScope ["a"] body
        (bf, wf) <- roundtripSchema8 withFrame
        (bo, wo) <- roundtripSchema8 body
        sameB <- P.byteArrayEqual bf bo
        hf <- digest withFrame
        ho <- digest body
        check ("Slice A16 SGivenScope first-error prefix (" ++ lbl ++ ")")
          (evalWithData [boxDecl] withFrame == Left "Inference: dictionary candidate is out of scope: a" &&
           evalWithData [boxDecl] wf == Left "Inference: dictionary candidate is out of scope: a" &&
           evalWithData [boxDecl] body == otherErr &&
           evalWithData [boxDecl] wo == otherErr &&
           not sameB &&
           Equality.eqSExprBits withFrame wf &&
           Equality.eqSExprBits body wo &&
           not (Equality.eqSExprBits withFrame body) &&
           (hf == ho) == expectSame)
      let posFrame16 = T.SLet "a" (mkBox 11) (T.SGivenScope ["a"] (k16 (T.SIntLit 42) seen16))
          posPlain16 = T.SLet "a" (mkBox 11) (k16 (T.SIntLit 42) seen16)
      (bp1, wp1) <- roundtripSchema8 posFrame16
      (bp2, _) <- roundtripSchema8 posPlain16
      samePos16 <- P.byteArrayEqual bp1 bp2
      hp1 <- digest posFrame16
      hp2 <- digest posPlain16
      check "Slice A16 SGivenScope round-trips losslessly on wire while retaining query-key elision on clean leading prefix"
        (not samePos16 && Equality.eqSExprBits posFrame16 wp1 && hp1 == hp2 &&
         evalWithData [boxDecl] posFrame16 == Right 35 && evalWithData [boxDecl] wp1 == Right 35)
      let mixedFrames16 =
            [("frame-own-e", T.SGivenScope ["e"] (T.SIntLit 35), Right 35),
             ("frame-missing", T.SGivenScope ["missing16"] (T.SIntLit 35), Left "Inference: dictionary candidate is out of scope: missing16"),
             ("frame-witness", T.SGivenScope [g0] (T.SIntLit 35), Left "Inference: dictionary candidate is out of scope: $MLF.Given.0")]
      forM_ mixedFrames16 $ \(lbl, inner, expected) -> do
        let p = T.SClassProgram [] [cDecl14] [iDecl14]
              (T.SLet "e" (T.SConstructor "()") (T.SGivenScope ["e"] inner))
        bs <- reqIO "encode A16 frame" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram p])
        vs <- reqIO "decode A16 frame" (Wire.decode Wire.defaultLimits 8 bs)
        wp <- case vs of { [v] -> reqPure "fromSProgram A16 frame" (Structure.fromSProgram v); _ -> fail "A16 frame" }
        check ("Slice A16 nested SGivenScope lossless consistency (" ++ lbl ++ ")")
          (evalClassProg ["inst14"] p == expected &&
           evalClassProg ["inst14"] wp == expected &&
           Equality.eqSProgram p wp && Equality.eqSProgram wp p)
      -- Slice A17 (Phase 9 audit): explicit lossless wire tags round-trip MarkValue Case A
      -- (0 -> 0 instead of 0 -> 74 or 0 -> reject), reject bare SWanted, and separate
      -- SWantedRefs from SWanted in CrateQuery across compileFile and compileLowered.
      let oSpan17 = T.SourceSpan "p" "M" "M.emlf" 1 1 1 2
          capAnn17 = T.SAnnotation [] (T.SQualified [T.SPredicate Classes.callStackPredicate []]
            (T.SArrow intTy15 (T.SCon "MLFCallStack" [])))
          capture17 = T.SLet "captureStack" (T.SSignature (T.SLam "unit" T.Nothing (T.SVar stackKey)) capAnn17)
            (T.SApp (T.SCallSite "captureStack" oSpan17 (T.SVar "captureStack")) (T.SIntLit 1))
          stackLen17 e = T.SApp (T.SPrimitive T.PStringLength)
            (T.SApp (T.SPrimitive T.PTextFromChars) (T.SApp (T.SPrimitive T.PPrettyCallStack) e))
          lexW17 = "$MLF.Lexical.0"
          lexG17 = "$MLF.Lexical.1"
          mkMarkVal17 useRefs =
            let ev = if useRefs
                  then T.SWantedRefs "()" [(T.GivenEvidence, T.LexicalRef lexW17)]
                  else T.SWanted "()" [(T.GivenEvidence, lexW17)]
            in T.SLet stackKey capture17 (stackLen17
                 (T.SLet lexW17 (T.SGivenScope [] (T.SConstructor "()"))
                   (T.SLet lexG17 ev (T.SVar stackKey))))
          mvA17 = mkMarkVal17 True
          mvB17 = mkMarkVal17 False
      (mvBa1, mvWa) <- rtProg16 mvA17
      (mvBa2, _) <- rtProg16 mvWa
      (mvBb1, mvWb) <- rtProg16 mvB17
      (mvBb2, _) <- rtProg16 mvWb
      mvStableA <- P.byteArrayEqual mvBa1 mvBa2
      mvStableB <- P.byteArrayEqual mvBb1 mvBb2
      hMvA <- digest mvA17
      hMvB <- digest mvB17
      let mvDirF = directory ++ "/slice-a17-mv-file"
          mvDirL = directory ++ "/slice-a17-mv-low"
      mvF1 <- runGivenDisk False mvDirF mvA17
      mvF2 <- runGivenDisk False mvDirF mvB17
      mvFW <- runGivenDisk False (directory ++ "/slice-a17-mv-file-w") mvWa
      mvL1 <- runGivenDisk True mvDirL mvA17
      mvL2 <- runGivenDisk True mvDirL mvB17
      mvLW <- runGivenDisk True (directory ++ "/slice-a17-mv-low-w") mvWa
      check "Slice A17 MarkValue round-trips losslessly (0 -> 0) and isolates bare SWanted across warm/cold caches"
        (evalProg16 mvA17 == Right 0 && evalProg16 mvWa == Right 0 &&
         Equality.eqSExprBits mvA17 mvWa &&
         isLeft (evalProg16 mvB17) && isLeft (evalProg16 mvWb) &&
         mvStableA && mvStableB && hMvA /= hMvB &&
         mvF1 == Right (0, 1, 0) && isLeft mvF2 && mvFW == Right (0, 1, 0) &&
         mvL1 == Right (0, 1, 0) && isLeft mvL2 && mvLW == Right (0, 1, 0))
      let unit17 = T.SConstructor "()"
          empty17 = T.SGivenScope []
          idWant17 = T.SWanted "()" [(T.GivenEvidence, lexW17)]
          refWant17 = T.SWantedRefs "()" [(T.GivenEvidence, T.LexicalRef lexW17)]
          bareWanted17 =
            [("empty-val", T.SLet lexW17 (empty17 unit17) (T.SLet lexG17 idWant17 (T.SVar stackKey))),
             ("empty-ev", T.SLet lexW17 unit17 (T.SLet lexG17 (empty17 idWant17) (T.SVar stackKey))),
             ("empty-read", T.SLet lexW17 unit17 (T.SLet lexG17 idWant17 (empty17 (T.SVar stackKey)))),
             ("empty-inner", T.SLet lexW17 unit17 (empty17 (T.SLet lexG17 idWant17 (T.SVar stackKey)))),
             ("do-let", T.SDo [T.SDoLet lexW17 T.Nothing unit17, T.SDoLet lexG17 T.Nothing idWant17] (T.SVar stackKey))]
          givenEmpty17 = T.SLet g0 (empty17 unit17) (T.SLet g1 (T.SWanted "()" [(T.GivenEvidence, g0), (T.GivenEvidence, "e")]) (T.SIntLit 35))
          validRefs17 =
            [("refs", T.SLet lexW17 unit17 (T.SLet lexG17 refWant17 (T.SVar stackKey))),
             ("local-let", T.SLocalLet (fixtureBinder 0 lexW17) unit17
               (T.SLocalLet (fixtureBinder 1 lexG17) (T.SWantedRefs "()" [(T.GivenEvidence, T.LocalRef (fixtureBinder 0 lexW17))]) (T.SVar stackKey)))]
      forM_ bareWanted17 $ \(lbl, x) -> do
        (bx1, wx) <- roundtripSchema8 x
        (bx2, _) <- roundtripSchema8 wx
        st <- P.byteArrayEqual bx1 bx2
        check ("Slice A17 bare SWanted rejects identically raw and wire (" ++ lbl ++ ")")
          (st && Equality.eqSExprBits x wx &&
           isLeft (evalProg16 (T.SLet "e" unit17 (T.SLet stackKey (T.SIntLit 35) x))) &&
           isLeft (evalProg16 (T.SLet "e" unit17 (T.SLet stackKey (T.SIntLit 35) wx))))
      do
        (bg1, wg) <- roundtripSchema8 givenEmpty17
        (bg2, _) <- roundtripSchema8 wg
        st <- P.byteArrayEqual bg1 bg2
        let wrappedPlain e = T.SLet "e" unit17 (T.SLet stackKey (T.SIntLit 35) e)
            wrappedClass e = T.SClassProgram [] [cDecl14] [iDecl14] (wrappedPlain e)
        check "Slice A17 given-empty round-trips losslessly across plain and class-program paths"
          (st && Equality.eqSExprBits givenEmpty17 wg &&
           evalProg16 (wrappedPlain givenEmpty17) == Right 35 &&
           evalProg16 (wrappedPlain wg) == Right 35 &&
           isLeft (evalClassProg ["inst14"] (wrappedClass givenEmpty17)) &&
           isLeft (evalClassProg ["inst14"] (wrappedClass wg)))
      forM_ validRefs17 $ \(lbl, x) -> do
        (bx1, wx) <- roundtripSchema8 x
        (bx2, _) <- roundtripSchema8 wx
        st <- P.byteArrayEqual bx1 bx2
        let wrapped e = T.SLet stackKey (T.SIntLit 35) e
        check ("Slice A17 valid SWantedRefs round-trips losslessly (" ++ lbl ++ ")")
          (st && Equality.eqSExprBits x wx &&
           evalProg16 (wrapped x) == evalProg16 (wrapped wx))
      let plainGate17 useRefs = T.SLet "dictionary" unit17
            (T.SLet "evidence" (if useRefs
               then T.SWantedRefs "()" [(T.GivenEvidence, T.LexicalRef "dictionary")]
               else T.SWanted "()" [(T.GivenEvidence, "dictionary")])
              (T.SLet "stack" (T.SVar stackKey) (T.SIntLit 35)))
          pgA17 = plainGate17 True
          pgB17 = plainGate17 False
      hPgA <- digest pgA17
      hPgB <- digest pgB17
      let pgDirL = directory ++ "/slice-a17-pg-low"
          pgDirF = directory ++ "/slice-a17-pg-file"
      pgL1 <- runGivenDisk True pgDirL pgA17
      pgL2 <- runGivenDisk True pgDirL pgB17
      pgL3 <- runGivenDisk True (directory ++ "/slice-a17-pg-low-cold") pgB17
      pgF1 <- runGivenDisk False pgDirF pgA17
      pgF2 <- runGivenDisk False pgDirF pgB17
      check "Slice A17 P0-1 warm/cold consistency separates SWantedRefs from bare SWanted"
        (hPgA /= hPgB &&
         pgL1 == Right (35, 1, 0) && isLeft pgL2 && isLeft pgL3 &&
         pgF1 == Right (35, 1, 0) && isLeft pgF2)
      -- Slice A18 (Phase 10 audit + explicit lossless wire tags):
      -- (1) All 16 compiler-owned wire tags (250..275) round-trip losslessly via Value & Graph
      --     and reject negative index slots / bad arities;
      -- (2) SDo [] / SDoLet around SGivenScope, SWantedRefs, and SApplyDictionaries round-trip
      --     losslessly in scripts and full SClassPrograms and isolate warm caches;
      -- (3) Independent local slot 0 hinted "$MLF.Given.0" vs "$MLF.Given.0'" inside SGivenScope
      --     produce distinct lossless wire bytes and both evaluate to 35;
      -- (4) Nested SGivenScope frames around Int64 high indices (8999999999999999999,
      --     9000000000000000000, maxBound) stay lossless and byte-stable;
      -- (5) CrateQuery separates DeclRef/SGlobal from LexicalRef/SVar in BOTH directions
      --     (compileLoweredIn with IndexedDeclarations AND prepareSourcePlan -> compileFile).
      let b18 = fixtureBinder 4 "local18"
          cEnv18 = T.CandidateEnvironment (T.InstanceScope (V.fromInt 2))
            [(T.GivenEvidence, T.LexicalRef "g"),
             (T.SuperclassEvidence, T.LocalRef b18),
             (T.InstanceEvidence, T.DeclRef (V.fromInt 5) "inst18")]
          allNewExprs18 =
            [ T.SLocalLambda b18 T.Nothing (T.SLocalUse b18)
            , T.SLocalLet b18 (T.SIntLit 7) (T.SLocalUse b18)
            , T.SLocalRec [(b18, T.InferRecursive, T.SIntLit 9)] (T.SLocalUse b18)
            , T.SGlobal (V.fromInt 3) "glob18"
            , T.SDeclScope [V.fromInt 0, V.fromInt 2] (T.SGlobal (V.fromInt 2) "glob18")
            , T.SGivenScope ["a", "b"] (T.SWantedScope "BoxD" cEnv18)
            , T.SWantedRefs "BoxD" [(T.InstanceEvidence, T.DeclRef (V.fromInt 1) "d18")]
            , T.SBindDictionaries ["d1", "d2"] (T.SApplyDictionaries (T.DeclRef (V.fromInt 1) "f18") ["d1", "d2"])
            , T.SCase (T.SIntLit 1)
                [ T.SAlternative (T.SLocalConstructorPattern "Mk" [T.Just b18, T.Nothing]) (T.SLocalUse b18)
                , T.SAlternative (T.SLocalVariablePattern b18) (T.SLocalUse b18)
                , T.SAlternative (T.SLocalAnnotatedPattern b18 (T.SAnnotation [] intTy15)) (T.SLocalUse b18)
                , T.SAlternative (T.SLocalAsPattern b18 (T.SIndexedStringPattern (T.ScalarString "hi") (T.DeclRef (V.fromInt 0) "eq") (T.LocalRef b18))) (T.SLocalUse b18)
                ]
            ]
      forM_ allNewExprs18 $ \e -> do
        (bs1, w1) <- roundtripSchema8 e
        (bs2, _) <- roundtripSchema8 w1
        gr <- reqIO "decodeGraph A18" (Wire.decodeGraph Wire.defaultLimits 8 bs1)
        gDec <- case Wire.graphRoots gr of
          [r] -> reqPure "fromGraphSExpr A18" (Structure.fromGraphSExpr gr r)
          _ -> fail "expected single graph root in A18"
        st <- P.byteArrayEqual bs1 bs2
        check "Slice A18 explicit wire tags 250..275 round-trip losslessly via Value and Graph"
          (st && Equality.eqSExprBits e w1 && Equality.eqSExprBits e gDec)
      let badWireNodes18 =
            [ Wire.VNode 263 [Wire.VNode 250 [Wire.VInt (-1), Wire.VText "x"]]
            , Wire.VNode 264 [Wire.VInt (-1), Wire.VText "g"]
            , Wire.VNode 265 [Wire.VNode 1 [Wire.VInt (-1)], Wire.VNode 127 [Wire.VInt 0]]
            , Wire.VNode 267 [Wire.VText "D", Wire.VNode 257 [Wire.VNode 254 [Wire.VInt (-1)], Wire.VNode 1 []]]
            , Wire.VNode 267 [Wire.VText "D", Wire.VNode 257 [Wire.VNode 255 [Wire.VInt (-1)], Wire.VNode 1 []]]
            , Wire.VNode 268 [Wire.VText "D", Wire.VNode 1 [Wire.VNode 2 [Wire.VNode 116 [], Wire.VNode 253 [Wire.VInt (-1), Wire.VText "d"]]]]
            , Wire.VNode 260 [Wire.VNode 250 [Wire.VInt 0, Wire.VText "x"]]
            ]
      check "Slice A18 wire decoder rejects negative index slots and malformed arities"
        (all (\v -> case Structure.fromSExpr v of { T.Left _ -> True; T.Right _ -> False }) badWireNodes18)
      let doWrap18 mode inner = case mode of
            "empty-do" -> T.SLet "e" unit17 (T.SDo [] inner)
            _ -> T.SLet "e" unit17 (T.SDo [T.SDoLet "tmp" T.Nothing unit17] inner)
          doGiven18 mode = doWrap18 mode (T.SGivenScope ["e"] (T.SApp (T.SVar "pick14") (T.SIntLit 35)))
          doGivenScript18 mode = doWrap18 mode (T.SGivenScope ["e"] (T.SIntLit 35))
          doBad18 mode = doWrap18 mode (T.SLet "g" (T.SWanted "()" [(T.GivenEvidence, "missing18")]) (T.SIntLit 35))
          doBadGiven18 mode = doWrap18 mode (T.SGivenScope ["missing18"] (T.SIntLit 35))
          doStack18 mode useRefs = doWrap18 mode
            (T.SLet "g" (if useRefs
               then T.SWantedRefs "()" [(T.GivenEvidence, T.LexicalRef "e")]
               else T.SWanted "()" [(T.GivenEvidence, "e")])
              (T.SLet "s" (T.SVar stackKey) (T.SIntLit 35)))
      forM_ ["empty-do", "do-let"] $ \mode -> do
        let clsP = T.SClassProgram [] [cDecl14] [iDecl14] (doGiven18 mode)
            scrE = doGivenScript18 mode
            badE = doBad18 mode
            badGE = doBadGiven18 mode
            stOkE = doStack18 mode True
            stBadE = doStack18 mode False
        bsC1 <- reqIO "enc A18 do class" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram clsP])
        vsC <- reqIO "dec A18 do class" (Wire.decode Wire.defaultLimits 8 bsC1)
        wClsP <- case vsC of { [v] -> reqPure "fromSProgram A18 do" (Structure.fromSProgram v); _ -> fail "A18 do" }
        (bsS1, wScrE) <- roundtripSchema8 scrE
        (bsS2, _) <- roundtripSchema8 wScrE
        stS <- P.byteArrayEqual bsS1 bsS2
        dGoodL <- runGivenDisk True (directory ++ "/slice-a18-do-low-" ++ mode) scrE
        dBadL <- runGivenDisk True (directory ++ "/slice-a18-do-low-" ++ mode) badE
        dBadGL <- runGivenDisk True (directory ++ "/slice-a18-do-low-" ++ mode) badGE
        dBadLCold <- runGivenDisk True (directory ++ "/slice-a18-do-low-cold-" ++ mode) badE
        dGoodF <- runGivenDisk False (directory ++ "/slice-a18-do-file-" ++ mode) scrE
        dBadF <- runGivenDisk False (directory ++ "/slice-a18-do-file-" ++ mode) badE
        dBadGF <- runGivenDisk False (directory ++ "/slice-a18-do-file-" ++ mode) badGE
        dStOkL <- runGivenDisk True (directory ++ "/slice-a18-do-st-low-" ++ mode) stOkE
        dStBadL <- runGivenDisk True (directory ++ "/slice-a18-do-st-low-" ++ mode) stBadE
        dStOkF <- runGivenDisk False (directory ++ "/slice-a18-do-st-file-" ++ mode) stOkE
        dStBadF <- runGivenDisk False (directory ++ "/slice-a18-do-st-file-" ++ mode) stBadE
        check ("Slice A18 do-wrapped SGivenScope lossless round-trip and warm isolation (" ++ mode ++ ")")
          (stS && Equality.eqSProgram clsP wClsP &&
           evalClassProg ["inst14"] clsP == Right 35 &&
           evalClassProg ["inst14"] wClsP == Right 35 &&
           evalWithData [] scrE == Right 35 && evalWithData [] wScrE == Right 35 &&
           dGoodL == Right (35, 1, 0) && isLeft dBadL && isLeft dBadGL && isLeft dBadLCold &&
           dGoodF == Right (35, 1, 0) && isLeft dBadF && isLeft dBadGF &&
           dStOkL == Right (35, 1, 0) && isLeft dStBadL &&
           dStOkF == Right (35, 1, 0) && isLeft dStBadF)
      let localHint18 hint =
            let b0 = fixtureBinder 0 hint
            in T.SClassProgram [] [cDecl14] [iDecl14]
                 (T.SLet "e" unit17 (T.SGivenScope ["e"]
                   (T.SLocalLet b0 (T.SIntLit 35) (T.SApp (T.SVar "pick14") (T.SLocalUse b0)))))
          lh0 = localHint18 "$MLF.Given.0"
          lh1 = localHint18 "$MLF.Given.0'"
      bsLh0 <- reqIO "enc A18 lh0" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram lh0])
      bsLh1 <- reqIO "enc A18 lh1" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram lh1])
      sameLh <- P.byteArrayEqual bsLh0 bsLh1
      wLh0 <- Wire.decode Wire.defaultLimits 8 bsLh0 >>= expect >>= \vs -> case vs of { [v] -> expect (Structure.fromSProgram v); _ -> fail "lh0" }
      wLh1 <- Wire.decode Wire.defaultLimits 8 bsLh1 >>= expect >>= \vs -> case vs of { [v] -> expect (Structure.fromSProgram v); _ -> fail "lh1" }
      check "Slice A18 local slot 0 hinted $MLF.Given.0 vs .0' produce distinct lossless bytes and both evaluate to 35"
        (not sameLh && Equality.eqSProgram lh0 wLh0 && Equality.eqSProgram lh1 wLh1 &&
         evalClassProg ["inst14"] lh0 == Right 35 && evalClassProg ["inst14"] wLh0 == Right 35 &&
         evalClassProg ["inst14"] lh1 == Right 35 && evalClassProg ["inst14"] wLh1 == Right 35)
      forM_ ["$MLF.Given.8999999999999999999", "$MLF.Given.9000000000000000000", "$MLF.Given.9223372036854775807"] $ \hiName -> do
        let hiProg = T.SClassProgram [] [cDecl14] [iDecl14]
              (T.SLet hiName unit17 (T.SLet "e" unit17
                (T.SGivenScope ["e"] (T.SGivenScope [hiName] (T.SApp (T.SVar "pick14") (T.SIntLit 35))))))
        bs1 <- reqIO "enc A18 hi1" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram hiProg])
        w1 <- Wire.decode Wire.defaultLimits 8 bs1 >>= expect >>= \vs -> case vs of { [v] -> expect (Structure.fromSProgram v); _ -> fail "hi1" }
        bs2 <- reqIO "enc A18 hi2" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram w1])
        w2 <- Wire.decode Wire.defaultLimits 8 bs2 >>= expect >>= \vs -> case vs of { [v] -> expect (Structure.fromSProgram v); _ -> fail "hi2" }
        stHi <- P.byteArrayEqual bs1 bs2
        check ("Slice A18 high-index nested SGivenScope stays lossless and byte-stable (" ++ HostText.unpack hiName ++ ")")
          (stHi && Equality.eqSProgram hiProg w1 && Equality.eqSProgram hiProg w2 &&
           evalClassProg ["inst14"] hiProg == Right 35 &&
           evalClassProg ["inst14"] w1 == Right 35 &&
           evalClassProg ["inst14"] w2 == Right 35)
      -- Phase 10 Item 5 (both directions): DeclRef/SGlobal vs LexicalRef/SVar isolation
      let syms18 = D.symbols [("dictionary", False), ("entry", False)]
          dictId18 = V.fromInt 0
          entryId18 = V.fromInt 1
          gen18 = D.GeneratedTable syms18 [dictId18, entryId18]
                    (M.fromList P.compareString [("dictionary", dictId18), ("entry", entryId18)])
                    M.empty (V.fromList [T.Nothing, T.Nothing])
          mkIdx18 entryBody = Inference.IndexedDeclarations [boxDecl] gen18
            [(dictId18, ("dictionary", T.Nothing, mkBox 71)),
             (entryId18, ("entry", T.Nothing, entryBody))] M.empty
          runIdx18 dir body = do
            out <- CG.compileLoweredIn (mkIdx18 body) True "a18-item5" "a18-compiler" (fromString dir) []
            case out of
              T.Left err -> pure (Left (HostText.unpack err))
              T.Right st -> do
                let (fs, rep, contracts, sess) = CG.checkedResult st
                pub <- G.publish sess
                case pub of
                  T.Left err -> pure (Left (HostText.unpack err))
                  T.Right _ -> do
                    let layouts = M.fromList P.compareString [(Datatypes.datatypeName boxDecl, Artifact.datatypePart boxDecl)]
                        link acc (gid, fr, owners) = do
                          ps <- mapM (\v -> Source.requireDecl (Source.checkedScope contracts) (X.nameHint (fst v))) (Open.parameters fr)
                          Artifact.linkOpenFragment layouts acc (Artifact.IndexedFragment gid fr ps owners)
                    (_, linked) <- expect (foldM link (IM.empty, Artifact.FragmentState 0 M.empty [] [] Set.empty) fs)
                    let entryFn = fst (M.get P.compareString "entry" (Artifact.fragmentBindings linked))
                    checked <- expect (Artifact.finishLinkedState linked (T.XVarTerm entryFn))
                    let term = Checked.term checked
                    (rtEnv, _) <- expect (Runtime.prepare False term)
                    val <- expect (Runtime.evaluate rtEnv (Runtime.REnv M.empty) (X.erase term))
                    case val of
                      Runtime.RInteger n -> pure (Right (n, Q.inferredCount rep, Q.reusedCount rep))
                      _ -> fail "expected integer from Item 5 indexed check"
          idxDeclWanted = boxField (T.SWantedRefs "BoxD" [(T.InstanceEvidence, T.DeclRef dictId18 "dictionary")])
          idxLexWanted = boxField (T.SWantedRefs "BoxD" [(T.InstanceEvidence, T.LexicalRef "dictionary")])
          idxScopedWanted = boxField (T.SWantedScope "BoxD" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.InstanceEvidence, T.DeclRef dictId18 "dictionary")]))
          idxDeclGlobal = boxField (T.SGlobal dictId18 "dictionary")
          idxLexVar = boxField (T.SVar "dictionary")
          i5Dir1 = directory ++ "/slice-a18-item5-wanted"
          i5Dir2 = directory ++ "/slice-a18-item5-scoped"
          i5Dir3 = directory ++ "/slice-a18-item5-global"
      i5a1 <- runIdx18 i5Dir1 idxDeclWanted
      i5a2 <- runIdx18 i5Dir1 idxDeclWanted
      i5aBadWarm <- runIdx18 i5Dir1 idxLexWanted
      i5aBadCold <- runIdx18 (directory ++ "/slice-a18-item5-wanted-cold") idxLexWanted
      i5b1 <- runIdx18 i5Dir2 idxScopedWanted
      i5bBadWarm <- runIdx18 i5Dir2 idxLexWanted
      i5c1 <- runIdx18 i5Dir3 idxDeclGlobal
      i5cBadWarm <- runIdx18 i5Dir3 idxLexVar
      i5cBadCold <- runIdx18 (directory ++ "/slice-a18-item5-global-cold") idxLexVar
      let runNamed18 dir body = do
            let rows = [("dictionary", T.Nothing, mkBox 71), ("entry", T.Nothing, body)]
            case Source.prepareSourcePlan M.empty [boxDecl] [] []
                   (M.fromList P.compareString [("dictionary", IS.empty), ("entry", IS.empty)]) [] rows of
              T.Right (T.Just p) -> do
                out <- CG.compileFile True "a18-item5-rev" "a18-compiler" (fromString dir) [] M.empty p
                case out of
                  T.Left err -> pure (Left (HostText.unpack err))
                  T.Right st -> do
                    let (_, rep, _, sess) = CG.checkedResult st
                    pub <- G.publish sess
                    case pub of
                      T.Left err -> pure (Left (HostText.unpack err))
                      T.Right _ -> pure (Right (Q.inferredCount rep, Q.reusedCount rep))
              T.Left err -> pure (Left (HostText.unpack err))
              _ -> pure (Left "not admitted")
          i5RevDir = directory ++ "/slice-a18-item5-rev"
      i5r1 <- runNamed18 i5RevDir idxLexWanted
      i5r2 <- runNamed18 i5RevDir idxLexWanted
      i5rBadWarm <- runNamed18 i5RevDir idxDeclWanted
      i5rBadCold <- runNamed18 (directory ++ "/slice-a18-item5-rev-cold") idxDeclWanted
      check "Slice A18 Item 5 isolates DeclRef/SGlobal from LexicalRef/SVar in both compileLoweredIn and prepareSourcePlan -> compileFile"
        (i5a1 == Right (71, 2, 0) && i5a2 == Right (71, 0, 2) &&
         isLeft i5aBadWarm && isLeft i5aBadCold &&
         i5b1 == Right (71, 2, 0) && isLeft i5bBadWarm &&
         i5c1 == Right (71, 2, 0) && isLeft i5cBadWarm && isLeft i5cBadCold &&
         i5r1 == Right (2, 0) && i5r2 == Right (0, 2) &&
         isLeft i5rBadWarm && isLeft i5rBadCold)
      -- Slice A19 (Phase 11 audit):
      -- (1) ScopeOwnerTable / sameScopeOwner keep ModuleScope maxBound, InstanceScope maxBound,
      --     and GlobalScope strictly disjoint across Constraint, CrateQuery, Dependency, and wire;
      -- (2) Bit-exact equality (eqSExprBits / eqSInstanceDeclBits / eqSProgramBits / eqSourceModuleBits)
      --     distinguishes +0.0 vs -0.0 and matches identical NaN payloads while IEEE eqSExpr/eqSProgram/
      --     eqSourceModule retain numeric eqDouble semantics.
      let maxIdx19 = V.fromInt (maxBound :: HostText.Int)
          zeroIdx19 = V.fromInt 0
          owners19 =
            [ ("modMax-instMax", T.ModuleScope maxIdx19, T.InstanceScope maxIdx19, False)
            , ("instMax-modMax", T.InstanceScope maxIdx19, T.ModuleScope maxIdx19, False)
            , ("modMax-inst0", T.ModuleScope maxIdx19, T.InstanceScope zeroIdx19, False)
            , ("mod0-inst0", T.ModuleScope zeroIdx19, T.InstanceScope zeroIdx19, False)
            , ("mod0-mod0", T.ModuleScope zeroIdx19, T.ModuleScope zeroIdx19, True)
            , ("instMax-instMax", T.InstanceScope maxIdx19, T.InstanceScope maxIdx19, True)
            , ("modMax-global", T.ModuleScope maxIdx19, T.GlobalScope, False)
            , ("instMax-global", T.InstanceScope maxIdx19, T.GlobalScope, False)
            ]
          r19 i nm = (T.InstanceEvidence, T.DeclRef (V.fromInt i) nm)
          mkOwnerEntry19 ao bo edit =
            let a = T.SWantedScope "BoxD" (T.CandidateEnvironment ao [r19 0 "first"])
                b = T.SWantedScope "BoxD" (T.CandidateEnvironment bo [if edit then r19 1 "second" else r19 0 "first"])
            in T.SLet "a" (boxField a) (boxField b)
          mkOwnerProg19 ao bo = T.SProgram [boxDecl]
            (T.SDeclScope [V.fromInt 0] (T.SLet "first" (mkBox 35)
              (T.SDeclScope [V.fromInt 1] (T.SLet "second" (mkBox 71) (mkOwnerEntry19 ao bo True)))))
          evalCore19 runner prog = case runner (prog, M.empty) of
            T.Left err -> Left (HostText.unpack (CompilerCore.prettyError err))
            T.Right out -> let term = CompilerCore.compiledTerm out in
              case Runtime.prepare False term of
                T.Left err -> Left (HostText.unpack err)
                T.Right (rtEnv, _) -> case Runtime.evaluate rtEnv (Runtime.REnv M.empty) (X.erase term) of
                  T.Left err -> Left (HostText.unpack err)
                  T.Right (Runtime.RInteger n) -> Right n
                  T.Right _ -> Left "non-integer"
      forM_ owners19 $ \(lbl, ao, bo, sameOwner) -> do
        let keyOf e = Q.preparedKeyField 1048576
              (Q.expressionKeyWith True Q.KeyScope (Q.canonicalExpressionReading True [] id M.empty 0 M.empty 0 e))
            kSame = keyOf (mkOwnerEntry19 ao bo False) == keyOf (mkOwnerEntry19 ao bo True)
            prog = mkOwnerProg19 ao bo
            reads19 = D.fileLastDeclarationOccurrences (mkOwnerEntry19 ao bo True)
            hasFirst = any (\ref -> case ref of { T.DeclRef i _ -> V.toInt i == 0; _ -> False }) reads19
            hasSecond = any (\ref -> case ref of { T.DeclRef i _ -> V.toInt i == 1; _ -> False }) reads19
        bs <- reqIO "enc A19 owner" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram prog])
        vs <- reqIO "dec A19 owner" (Wire.decode Wire.defaultLimits 8 bs)
        wProg <- case vs of { [v] -> reqPure "fromSProgram A19 owner" (Structure.fromSProgram v); _ -> fail "A19 owner" }
        gr <- reqIO "decGraph A19 owner" (Wire.decodeGraph Wire.defaultLimits 8 bs)
        gProg <- case Wire.graphRoots gr of { [r] -> reqPure "fromGraphSProgram A19 owner" (Structure.fromGraphSProgram gr r); _ -> fail "A19 owner graph" }
        let rOrd = evalCore19 CompilerCore.finishCompilation prog
            rFile = evalCore19 CompilerCore.finishFileCompilation prog
            wOrd = evalCore19 CompilerCore.finishCompilation wProg
            wFile = evalCore19 CompilerCore.finishFileCompilation wProg
            gFile = evalCore19 CompilerCore.finishFileCompilation gProg
        check ("Slice A19 ScopeOwnerTable preserves distinct owners and same-owner reuse (" ++ lbl ++ ")")
          (kSame == sameOwner &&
           hasFirst == not sameOwner && hasSecond &&
           Equality.eqSProgramBits prog wProg && Equality.eqSProgramBits prog gProg &&
           rOrd == Right 71 && wOrd == Right 71 &&
           (if sameOwner then rFile == Right 35 && wFile == Right 35 && gFile == Right 35
            else rFile == Right 71 && wFile == Right 71 && gFile == Right 71))
      let posZ19 = P.doubleFromBits 0
          negZ19 = P.doubleFromBits (-9223372036854775808)
          nanA19 = P.doubleFromBits 9221120237041090561
          nanB19 = P.doubleFromBits 9221120237041090562
          mkFloatExpr19 d =
            let b = fixtureBinder 0 "z"
            in T.SLocalLet b (T.SDoubleLit d)
                 (T.SCase (T.SApp (T.SApp (T.SPrimitive T.PEqInt) (T.SApp (T.SPrimitive T.PDoubleToBits) (T.SLocalUse b))) (T.SIntLit 0))
                   [T.SAlternative (T.SBoolPattern True) (T.SIntLit 35),
                    T.SAlternative (T.SBoolPattern False) (T.SIntLit 71)])
          mkFloatProg19 d = T.SProgram [] (mkFloatExpr19 d)
          mkFloatMod19 d = mkMod "MainA19F" [] [] [] [] (T.Just (mkFloatExpr19 d))
          mkFloatInst19 d = T.SInstanceDecl [] [] "C19" [intTy15] [("m", mkFloatExpr19 d)]
          pPosZ = mkFloatProg19 posZ19
          pNegZ = mkFloatProg19 negZ19
          pNanA = mkFloatProg19 nanA19
          pNanB = mkFloatProg19 nanB19
          mPosZ = mkFloatMod19 posZ19
          mNegZ = mkFloatMod19 negZ19
          mNanA = mkFloatMod19 nanA19
          mNanB = mkFloatMod19 nanB19
      bsPz <- reqIO "enc A19 +0.0" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram pPosZ])
      bsNz <- reqIO "enc A19 -0.0" (Wire.encode Wire.defaultLimits 8 [Structure.toSProgram pNegZ])
      vsPz <- reqIO "dec A19 +0.0" (Wire.decode Wire.defaultLimits 8 bsPz)
      vsNz <- reqIO "dec A19 -0.0" (Wire.decode Wire.defaultLimits 8 bsNz)
      wPz <- case vsPz of { [v] -> reqPure "fromSProgram +0.0" (Structure.fromSProgram v); _ -> fail "+0.0" }
      wNz <- case vsNz of { [v] -> reqPure "fromSProgram -0.0" (Structure.fromSProgram v); _ -> fail "-0.0" }
      grPz <- reqIO "decGraph +0.0" (Wire.decodeGraph Wire.defaultLimits 8 bsPz)
      grNz <- reqIO "decGraph -0.0" (Wire.decodeGraph Wire.defaultLimits 8 bsNz)
      gPz <- case Wire.graphRoots grPz of { [r] -> reqPure "fromGraphSProgram +0.0" (Structure.fromGraphSProgram grPz r); _ -> fail "+0.0 g" }
      gNz <- case Wire.graphRoots grNz of { [r] -> reqPure "fromGraphSProgram -0.0" (Structure.fromGraphSProgram grNz r); _ -> fail "-0.0 g" }
      check "Slice A19 bit-exact program/module/instance equality distinguishes +0.0/-0.0 and matches identical NaN payloads"
        (evalCore19 CompilerCore.finishFileCompilation pPosZ == Right 35 &&
         evalCore19 CompilerCore.finishFileCompilation wPz == Right 35 &&
         evalCore19 CompilerCore.finishFileCompilation gPz == Right 35 &&
         evalCore19 CompilerCore.finishFileCompilation pNegZ == Right 71 &&
         evalCore19 CompilerCore.finishFileCompilation wNz == Right 71 &&
         evalCore19 CompilerCore.finishFileCompilation gNz == Right 71 &&
         Equality.eqSProgramBits pPosZ wPz && Equality.eqSProgramBits pPosZ gPz &&
         Equality.eqSProgramBits pNegZ wNz && Equality.eqSProgramBits pNegZ gNz &&
         not (Equality.eqSProgramBits pPosZ pNegZ) &&
         Equality.eqSProgramBits pNanA pNanA && not (Equality.eqSProgramBits pNanA pNanB) &&
         not (Equality.eqSourceModuleBits mPosZ mNegZ) &&
         Equality.eqSourceModuleBits mNanA mNanA && not (Equality.eqSourceModuleBits mNanA mNanB) &&
         not (Equality.eqSInstanceDeclBits (mkFloatInst19 posZ19) (mkFloatInst19 negZ19)) &&
         Equality.eqSInstanceDeclBits (mkFloatInst19 nanA19) (mkFloatInst19 nanA19) &&
         Equality.eqSProgram pPosZ pNegZ && not (Equality.eqSProgram pNanA pNanA) &&
         Equality.eqSourceModule mPosZ mNegZ && not (Equality.eqSourceModule mNanA mNanA))
      -- Slice A20 (PR #77 v13 memory fix regression):
      -- (1) canonicalModuleScopes + eqValidModuleRefs shares valid repeated ScopeOwner refs
      --     under canonicalExpressionReading True while preserving both-order invalid refs
      --     and distinct valid DeclRef lists under the same ScopeOwner;
      -- (2) packedFileOrigin streams SLocalLambda / SLocalUse / SApp (SLocalUse ...) /
      --     SCallSite (both derived=True/False and cached reuse) / shadowed BinderIds /
      --     nested SLocalLet / free SLocalUse identically to canonicalExpressionIn.
      let own20 = T.ModuleScope (V.fromInt 7)
          rank20 i = V.fromInt (V.toInt i + 10)
          okA20 = T.SWantedScope "BoxD" (T.CandidateEnvironment own20 [r19 0 "first", r19 1 "second"])
          okB20 = T.SWantedScope "BoxD" (T.CandidateEnvironment own20 [r19 2 "third"])
          badLoc20 = T.SWantedScope "BoxD" (T.CandidateEnvironment own20 [r19 0 "first", (T.GivenEvidence, T.LocalRef (fixtureBinder 3 "d"))])
          badLex20 = T.SWantedScope "BoxD" (T.CandidateEnvironment own20 [(T.GivenEvidence, T.LexicalRef "g")])
          canonProj20 = Q.canonicalExpressionReading True [] rank20 M.empty 0 M.empty 0
          pooled20 e = Q.pooledSourceKey [Q.expressionKeyWith True Q.KeyScope (canonProj20 e)]
          canonPair20 x y = canonProj20 (T.SApp x y)
          expectOkA20 = T.SGivenScope [] (T.SWantedScope "BoxD"
            (T.CandidateEnvironment own20
              [(T.InstanceEvidence, T.DeclRef (V.fromInt 10) (Q.ordinalToken (V.fromInt 10))),
               (T.InstanceEvidence, T.DeclRef (V.fromInt 11) (Q.ordinalToken (V.fromInt 11)))]))
          expectOkB20 = T.SGivenScope [] (T.SWantedScope "BoxD"
            (T.CandidateEnvironment own20
              [(T.InstanceEvidence, T.DeclRef (V.fromInt 12) (Q.ordinalToken (V.fromInt 12)))]))
          expectBadLoc20 = T.SGivenScope [] (T.SWantedScope "BoxD"
            (T.CandidateEnvironment own20
              [(T.InstanceEvidence, T.DeclRef (V.fromInt 10) (Q.ordinalToken (V.fromInt 10))),
               (T.GivenEvidence, T.LexicalRef "free-local:d")]))
          expectBadLex20 = T.SGivenScope [] (T.SWantedScope "BoxD"
            (T.CandidateEnvironment own20 [(T.GivenEvidence, T.LexicalRef "global:g")]))
      check "Slice A20 shared module scopes preserve distinct valid lists and both-order invalid refs"
        (Equality.eqSExprBits (canonPair20 okA20 okA20) (T.SApp expectOkA20 expectOkA20) &&
         Equality.eqSExprBits (canonPair20 okA20 okB20) (T.SApp expectOkA20 expectOkB20) &&
         Equality.eqSExprBits (canonPair20 okB20 okA20) (T.SApp expectOkB20 expectOkA20) &&
         pooled20 (T.SApp okA20 okA20) /= pooled20 (T.SApp okA20 okB20) &&
         Equality.eqSExprBits (canonPair20 okA20 badLoc20) (T.SApp expectOkA20 expectBadLoc20) &&
         Equality.eqSExprBits (canonPair20 badLoc20 okA20) (T.SApp expectBadLoc20 expectOkA20) &&
         Equality.eqSExprBits (canonPair20 okA20 badLex20) (T.SApp expectOkA20 expectBadLex20) &&
         Equality.eqSExprBits (canonPair20 badLex20 okA20) (T.SApp expectBadLex20 expectOkA20) &&
         pooled20 (T.SApp okA20 badLoc20) /= pooled20 (T.SApp okA20 okA20) &&
         pooled20 (T.SApp badLoc20 okA20) /= pooled20 (T.SApp okA20 okA20))
      let orig20 = T.SourceSpan "pkg20" "Mod20" "Mod20.hs" 1 1 1 1
          spSame20 = T.SourceSpan "pkg20" "Mod20" "Mod20.hs" 2 3 2 7
          spOther20 = T.SourceSpan "pkg20" "Other20" "Other20.hs" 4 1 4 5
          b0_20 = fixtureBinder 0 "x"
          b1_20 = fixtureBinder 1 "y"
          b2_20 = fixtureBinder 2 "z"
          bFree20 = fixtureBinder 99 "free"
          streamExpr20 =
            T.SLocalLambda b0_20 T.Nothing
              (T.SLocalLambda b1_20 T.Nothing
                (T.SApp
                  (T.SApp
                    (T.SApp (T.SLocalUse b0_20)
                      (T.SCallSite "x" spSame20 (T.SLocalUse b0_20)))
                    (T.SCallSite "x" spSame20 (T.SLocalUse b0_20)))
                  (T.SApp
                    (T.SCallSite "y" spOther20 (T.SLocalUse b1_20))
                    (T.SApp
                      (T.SLocalLambda b0_20 T.Nothing
                        (T.SLocalLet b2_20 (T.SLocalUse b0_20)
                          (T.SApp (T.SLocalUse b2_20) (T.SLocalUse b1_20))))
                      (T.SApp (T.SLocalUse bFree20) (T.SLocalUse b0_20))))))
          packMatch20 derived =
            let streamed = CG.packedFileOrigin derived False (CG.SourceOrigin rank20 M.empty 0 M.empty 0)
                  orig20 16 1048576 streamExpr20 ""
                oracle = CG.packedFileOrigin derived False CG.WrittenOrigin
                  orig20 16 1048576
                  (Q.canonicalExpressionIn derived False IM.empty False [] rank20 M.empty 0 M.empty 0 streamExpr20) ""
            in case (streamed, oracle) of
              (T.Just a, T.Just b) -> a == b
              _ -> False
      check "Slice A20 packedFileOrigin local streaming matches canonicalExpressionIn across derived, sites, shadowing and fallback"
        (packMatch20 False && packMatch20 True)
      -- Slice B2b: TAG=426 UTF-8 SHA-256 EvidenceReadsDigest (3-way compat, EmptyScope,
      -- cross-owner reuse vs scope change, framing-limit fallback, shrunk payload crossing
      -- 65536 memo admission) and SourcePlan groupRegistry metadata hoisting parity.
      let goalB2b = T.XCon "EqDict" [T.XCon "Int" []]
          eqDictDecl = T.DataDecl "EqDict" ["a"] [T.ConstructorDecl "MkEqDict" [T.Parameter "a"]]
          dictNameA = T.XName 42 "dictInt"
          dictNameB = T.XName 99 "dictInt"
          candA = Boundary.Candidate T.InstanceEvidence dictNameA goalB2b
          candB = Boundary.Candidate T.InstanceEvidence dictNameB goalB2b
          proofA = T.XVarTerm dictNameA
          proofB = T.XVarTerm dictNameB
          aliasesA = [(dictNameA, T.XName (0 - 1) "stable:dictInt")]
          aliasesB = [(dictNameB, T.XName (0 - 1) "stable:dictInt")]
          sha1B2b = "1111111111111111111111111111111111111111111111111111111111111111"
          sha2B2b = "2222222222222222222222222222222222222222222222222222222222222222"
          sha3B2b = "3333333333333333333333333333333333333333333333333333333333333333"
          dataEdges2 =
            [ (G.inputKey (CG.datatypeKey "EqDict"), sha2B2b),
              (G.inputKey (CG.datatypeKey "Int"), sha3B2b)
            ]
          depsOwnerA = (G.key "Scope" "ownerA", sha1B2b) : dataEdges2
          depsOwnerB = (G.key "Scope" "ownerB", sha1B2b) : dataEdges2
          depsChangedScope = (G.key "Scope" "ownerB", sha2B2b) : dataEdges2
          depsEmptyScope = (CG.emptyScopeKey, sha1B2b) : dataEdges2
          depsReordered = (G.key "Scope" "ownerA", sha1B2b) : reverse dataEdges2
          depsDropped = [(G.key "Scope" "ownerA", sha1B2b), head dataEdges2]
          depsAdded = depsOwnerA ++ [(G.inputKey (CG.datatypeKey "ExtraDict"), sha3B2b)]
          depsDuplicated = depsOwnerA ++ [head dataEdges2]
          depsValChanged = (G.key "Scope" "ownerA", sha1B2b) : [(G.inputKey (CG.datatypeKey "EqDict"), sha3B2b), (G.inputKey (CG.datatypeKey "Int"), sha3B2b)]
          depsKeyChanged = (G.key "Scope" "ownerA", sha1B2b) : [(G.inputKey (CG.datatypeKey "OtherDict"), sha2B2b), (G.inputKey (CG.datatypeKey "Int"), sha3B2b)]
          encodeGraphB2b val = do
            bs <- reqIO "encode B2b evidence" (Wire.encode Wire.defaultLimits 6 [val])
            reqIO "decodeGraph B2b evidence" (Wire.decodeGraph Wire.defaultLimits 6 bs)
          expectDigestMode label act = do
            m <- reqIO label act
            case m of
              CG.EvidenceReadsDigest d -> pure (m, [(CG.evidenceReadsDigestKey, d)])
              CG.EvidenceReadsLegacy -> fail (label ++ ": unexpected legacy fallback")
          isLegacyMode m = case m of { CG.EvidenceReadsLegacy -> True; _ -> False }
      envB2b <- expect (Open.environment [eqDictDecl])
      (modeOwnerA, digOwnerA) <- expectDigestMode "hash depsOwnerA" (CG.hashEvidenceReads (CG.evidencePayloadReads depsOwnerA))
      (modeOwnerB, digOwnerB) <- expectDigestMode "hash depsOwnerB" (CG.hashEvidenceReads (CG.evidencePayloadReads depsOwnerB))
      (modeChangedScope, digChangedScope) <- expectDigestMode "hash depsChangedScope" (CG.hashEvidenceReads (CG.evidencePayloadReads depsChangedScope))
      (modeEmptyScope, digEmptyScope) <- expectDigestMode "hash depsEmptyScope" (CG.hashEvidenceReads (CG.evidencePayloadReads depsEmptyScope))
      (modeReordered, digReordered) <- expectDigestMode "hash depsReordered" (CG.hashEvidenceReads (CG.evidencePayloadReads depsReordered))
      (modeDropped, digDropped) <- expectDigestMode "hash depsDropped" (CG.hashEvidenceReads (CG.evidencePayloadReads depsDropped))
      (modeAdded, digAdded) <- expectDigestMode "hash depsAdded" (CG.hashEvidenceReads (CG.evidencePayloadReads depsAdded))
      (modeDuplicated, digDuplicated) <- expectDigestMode "hash depsDuplicated" (CG.hashEvidenceReads (CG.evidencePayloadReads depsDuplicated))
      (modeValChanged, digValChanged) <- expectDigestMode "hash depsValChanged" (CG.hashEvidenceReads (CG.evidencePayloadReads depsValChanged))
      (modeKeyChanged, digKeyChanged) <- expectDigestMode "hash depsKeyChanged" (CG.hashEvidenceReads (CG.evidencePayloadReads depsKeyChanged))
      gLegacyRaw <- encodeGraphB2b (CG.evidenceValue goalB2b depsOwnerA aliasesA (T.Just proofA))
      gLegacyScope <- encodeGraphB2b (CG.evidenceValue goalB2b (CG.evidencePayloadReads depsOwnerA) aliasesA (T.Just proofA))
      gDigestA <- encodeGraphB2b (CG.evidenceValue goalB2b digOwnerA aliasesA (T.Just proofA))
      gDigestEmpty <- encodeGraphB2b (CG.evidenceValue goalB2b digEmptyScope aliasesA (T.Just proofA))
      gForged <- encodeGraphB2b (CG.evidenceValue goalB2b [(CG.evidenceReadsDigestKey, sha3B2b)] aliasesA (T.Just proofA))
      gLegacyRawNone <- encodeGraphB2b (CG.evidenceValue goalB2b depsOwnerA aliasesA T.Nothing)
      gLegacyScopeNone <- encodeGraphB2b (CG.evidenceValue goalB2b (CG.evidencePayloadReads depsOwnerA) aliasesA T.Nothing)
      gDigestNone <- encodeGraphB2b (CG.evidenceValue goalB2b digOwnerA aliasesA T.Nothing)
      let upperSha = "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
          shortSha = "1111"
          digPairA = head digOwnerA
      gUpperMarker <- encodeGraphB2b (CG.evidenceValue goalB2b [(CG.evidenceReadsDigestKey, upperSha)] aliasesA (T.Just proofA))
      gShortMarker <- encodeGraphB2b (CG.evidenceValue goalB2b [(CG.evidenceReadsDigestKey, shortSha)] aliasesA (T.Just proofA))
      gExtraMarker <- encodeGraphB2b (CG.evidenceValue goalB2b [digPairA, head dataEdges2] aliasesA (T.Just proofA))
      gSecondMarker <- encodeGraphB2b (CG.evidenceValue goalB2b [head dataEdges2, digPairA] aliasesA (T.Just proofA))
      gDupMarker <- encodeGraphB2b (CG.evidenceValue goalB2b [digPairA, digPairA] aliasesA (T.Just proofA))
      gBadRoot <- encodeGraphB2b (Wire.VNode 425 [Wire.VText "not-evidence"])
      gBadRefs <- encodeGraphB2b (Wire.VNode 426 [Structure.toXType (Separate.normalType goalB2b), Wire.VText "bad-refs", Structure.toMaybe Structure.toXTerm T.Nothing])
      gBadProof <- encodeGraphB2b (Wire.VNode 426 [Structure.toXType (Separate.normalType goalB2b), Structure.toList (Structure.toPair Structure.toText Structure.toText) digOwnerA, Wire.VText "bad-proof"])
      gEmptyEnv <- encodeGraphB2b (CG.evidenceValue goalB2b [] aliasesA (T.Just proofA))
      (modeEmptyEnv, digEmptyEnv) <- expectDigestMode "hash empty env" (CG.hashEvidenceReads [])
      gDigestEmptyEnv <- encodeGraphB2b (CG.evidenceValue goalB2b digEmptyEnv aliasesA (T.Just proofA))
      let eqXTerm a b = case (a, b) of { (T.XVarTerm x, T.XVarTerm y) -> X.equalName x y && P.eqString (X.nameHint x) (X.nameHint y); _ -> False }
          decOk res expected = case res of { T.Right (T.Just t) -> eqXTerm t expected; _ -> False }
          decNothing res = case res of { T.Right T.Nothing -> True; _ -> False }
          decErr res = case res of { T.Left msg -> msg == "evidence environment changed"; _ -> False }
          decAnyErr res = case res of { T.Left _ -> True; _ -> False }
          badGoalB2b = T.XCon "EqDict" [T.XCon "Bool" []]
      -- Special-character framing boundary & order assertions (empty, colon, NUL, multibyte UTF-8).
      let rawFieldsOracle refs = "MLF-EvidenceReads-v1" : concatMap (\(k, v) -> [k, v]) refs
          exactFramingLen refs =
            sum [fromIntegral (length (show (P.stringLength f))) + 1 + P.stringLength f | f <- rawFieldsOracle refs]
          specColonA = [("a:", "b")]
          specColonB = [("a", ":b")]
          specNulA = [("a\0b", "c")]
          specNulB = [("a", "b\0c")]
          specEmptyHead = [("", ""), ("a", "b")]
          specEmptyNone = [("a", "b")]
          specEmptyTail = [("a", "b"), ("", "")]
          specMultiA = [("λ:😀\0", "v1"), ("k2", "λ:😀\0")]
          specMultiSwap = [("k2", "λ:😀\0"), ("λ:😀\0", "v1")]
          specMultiShift = [("λ:😀", "\0v1"), ("k2", "λ:😀\0")]
          exactMultiLen = exactFramingLen specMultiA
      (_, digColonA) <- expectDigestMode "hash specColonA" (CG.hashEvidenceReads specColonA)
      (_, digColonB) <- expectDigestMode "hash specColonB" (CG.hashEvidenceReads specColonB)
      (_, digNulA) <- expectDigestMode "hash specNulA" (CG.hashEvidenceReads specNulA)
      (_, digNulB) <- expectDigestMode "hash specNulB" (CG.hashEvidenceReads specNulB)
      (_, digEmptyHead) <- expectDigestMode "hash specEmptyHead" (CG.hashEvidenceReads specEmptyHead)
      (_, digEmptyNone) <- expectDigestMode "hash specEmptyNone" (CG.hashEvidenceReads specEmptyNone)
      (_, digEmptyTail) <- expectDigestMode "hash specEmptyTail" (CG.hashEvidenceReads specEmptyTail)
      (modeMultiA, digMultiA) <- expectDigestMode "hash specMultiA" (CG.hashEvidenceReads specMultiA)
      (_, digMultiSwap) <- expectDigestMode "hash specMultiSwap" (CG.hashEvidenceReads specMultiSwap)
      (_, digMultiShift) <- expectDigestMode "hash specMultiShift" (CG.hashEvidenceReads specMultiShift)
      multiOracleSha <- Q.sourceInputHash (Separate.pack (rawFieldsOracle specMultiA))
      modeMultiExact <- reqIO "hash specMultiA exact" (CG.hashEvidenceReadsWith exactMultiLen specMultiA)
      modeMultiMinus1 <- reqIO "hash specMultiA exact-1" (CG.hashEvidenceReadsWith (exactMultiLen - 1) specMultiA)
      check "Slice B2b TAG=426 SHA-256 digest supports 3-way compatibility (Just/Nothing/empty), EmptyScope separation, cross-owner reuse, special-char framing, and strict marker/mutation rejection"
        (digOwnerA == digOwnerB &&
         digOwnerA /= digChangedScope &&
         digOwnerA /= digEmptyScope &&
         digOwnerA /= digEmptyEnv &&
         digOwnerA /= digReordered &&
         digOwnerA /= digDropped &&
         digOwnerA /= digAdded &&
         digOwnerA /= digDuplicated &&
         digOwnerA /= digValChanged &&
         digOwnerA /= digKeyChanged &&
         digColonA /= digColonB &&
         digNulA /= digNulB &&
         digEmptyHead /= digEmptyNone &&
         digEmptyHead /= digEmptyTail &&
         digEmptyNone /= digEmptyTail &&
         digMultiA /= digMultiSwap &&
         digMultiA /= digMultiShift &&
         digMultiSwap /= digMultiShift &&
         CG.sameEvidenceReadsMode modeMultiA (CG.EvidenceReadsDigest multiOracleSha) &&
         CG.sameEvidenceReadsMode modeMultiExact modeMultiA &&
         isLegacyMode modeMultiMinus1 &&
         decOk (CG.decodeEvidenceWith modeOwnerA gLegacyRaw goalB2b depsOwnerA aliasesA) proofA &&
         decOk (CG.decodeEvidenceWith modeOwnerA gLegacyScope goalB2b depsOwnerA aliasesA) proofA &&
         decOk (CG.decodeEvidenceWith modeOwnerB gLegacyScope goalB2b depsOwnerB aliasesB) proofB &&
         decErr (CG.decodeEvidenceWith modeOwnerB gLegacyRaw goalB2b depsOwnerB aliasesB) &&
         decOk (CG.decodeEvidenceWith modeOwnerA gDigestA goalB2b depsOwnerA aliasesA) proofA &&
         decOk (CG.decodeEvidenceWith modeOwnerB gDigestA goalB2b depsOwnerB aliasesB) proofB &&
         decOk (CG.decodeEvidenceWith modeEmptyScope gDigestEmpty goalB2b depsEmptyScope aliasesA) proofA &&
         decOk (CG.decodeEvidenceWith modeEmptyEnv gDigestEmptyEnv goalB2b [] aliasesA) proofA &&
         decOk (CG.decodeEvidenceWith modeEmptyEnv gEmptyEnv goalB2b [] aliasesA) proofA &&
         decNothing (CG.decodeEvidenceWith modeOwnerA gLegacyRawNone goalB2b depsOwnerA aliasesA) &&
         decNothing (CG.decodeEvidenceWith modeOwnerA gLegacyScopeNone goalB2b depsOwnerA aliasesA) &&
         decNothing (CG.decodeEvidenceWith modeOwnerA gDigestNone goalB2b depsOwnerA aliasesA) &&
         decOk (CG.decodeEvidenceWith CG.EvidenceReadsLegacy gLegacyRaw goalB2b depsOwnerA aliasesA) proofA &&
         decOk (CG.decodeEvidenceWith CG.EvidenceReadsLegacy gLegacyScope goalB2b depsOwnerB aliasesB) proofB &&
         decNothing (CG.decodeEvidenceWith CG.EvidenceReadsLegacy gLegacyRawNone goalB2b depsOwnerA aliasesA) &&
         decNothing (CG.decodeEvidenceWith CG.EvidenceReadsLegacy gLegacyScopeNone goalB2b depsOwnerA aliasesA) &&
         decErr (CG.decodeEvidence gDigestA goalB2b depsOwnerA aliasesA) &&
         decErr (CG.decodeEvidenceWith CG.EvidenceReadsLegacy gDigestNone goalB2b depsOwnerA aliasesA) &&
         decErr (CG.decodeEvidenceWith modeChangedScope gDigestA goalB2b depsChangedScope aliasesB) &&
         decErr (CG.decodeEvidenceWith modeEmptyScope gDigestA goalB2b depsEmptyScope aliasesA) &&
         decErr (CG.decodeEvidenceWith modeOwnerA gDigestEmpty goalB2b depsOwnerA aliasesA) &&
         decErr (CG.decodeEvidenceWith modeOwnerA gDigestEmptyEnv goalB2b depsOwnerA aliasesA) &&
         decErr (CG.decodeEvidenceWith modeReordered gDigestA goalB2b depsReordered aliasesA) &&
         decErr (CG.decodeEvidenceWith modeDropped gDigestA goalB2b depsDropped aliasesA) &&
         decErr (CG.decodeEvidenceWith modeAdded gDigestA goalB2b depsAdded aliasesA) &&
         decErr (CG.decodeEvidenceWith modeDuplicated gDigestA goalB2b depsDuplicated aliasesA) &&
         decErr (CG.decodeEvidenceWith modeValChanged gDigestA goalB2b depsValChanged aliasesA) &&
         decErr (CG.decodeEvidenceWith modeKeyChanged gDigestA goalB2b depsKeyChanged aliasesA) &&
         decErr (CG.decodeEvidenceWith modeAdded gLegacyRaw goalB2b depsAdded aliasesA) &&
         decErr (CG.decodeEvidenceWith modeAdded gLegacyScope goalB2b depsAdded aliasesA) &&
         decErr (CG.decodeEvidenceWith modeOwnerA gForged goalB2b depsOwnerA aliasesA) &&
         decErr (CG.decodeEvidenceWith (CG.EvidenceReadsDigest upperSha) gUpperMarker goalB2b [(CG.evidenceReadsDigestKey, upperSha)] aliasesA) &&
         decErr (CG.decodeEvidenceWith (CG.EvidenceReadsDigest shortSha) gShortMarker goalB2b [(CG.evidenceReadsDigestKey, shortSha)] aliasesA) &&
         decErr (CG.decodeEvidenceWith modeOwnerA gExtraMarker goalB2b [digPairA, head dataEdges2] aliasesA) &&
         decErr (CG.decodeEvidenceWith modeOwnerA gSecondMarker goalB2b [head dataEdges2, digPairA] aliasesA) &&
         decErr (CG.decodeEvidenceWith modeOwnerA gDupMarker goalB2b [digPairA, digPairA] aliasesA) &&
         decAnyErr (CG.decodeEvidenceWith modeOwnerA gBadRoot goalB2b depsOwnerA aliasesA) &&
         decAnyErr (CG.decodeEvidenceWith modeOwnerA gBadRefs goalB2b depsOwnerA aliasesA) &&
         decAnyErr (CG.decodeEvidenceWith modeOwnerA gBadProof goalB2b depsOwnerA aliasesA) &&
         decAnyErr (CG.decodeEvidenceWith modeOwnerA gDigestA badGoalB2b depsOwnerA aliasesA) &&
         decAnyErr (CG.decodeEvidenceWith modeOwnerA gLegacyRaw badGoalB2b depsOwnerA aliasesA) &&
         decAnyErr (CG.decodeEvidenceWith modeOwnerA gLegacyScope badGoalB2b depsOwnerA aliasesA))
      -- Shrunk payload crossing the 65536-byte EvidenceMemo admission boundary.
      let syms700 = D.symbolsWithKeys
            [ ("ownerA", "stable:ownerA", False),
              ("ownerB", "stable:ownerB", False),
              ("dictInt", "stable:dictInt", False)
            ]
          scope700 = Source.declarationScope syms700 (V.indices (D.symbolNodes syms700)) [] []
          idOwnerA = V.fromInt 0
          idOwnerB = V.fromInt 1
          idDict = V.fromInt 2
          slots700A = Source.GroupSlots scope700 [idOwnerA] [] [idDict]
          slots700B = Source.GroupSlots scope700 [idOwnerB] [] [idDict]
          mkSha700 k =
            let s = show k
             in fromString (replicate (64 - length s) 'a' ++ s)
          dataEdges700 =
            [ (G.inputKey (CG.datatypeKey ("B2b.DataTypeLongNameModule.Type" `P.concatString` P.showInt k)), mkSha700 k)
            | k <- [0 .. 699 :: P.Int]
            ]
          deps700A = (CG.groupKey CG.ScopeQuery slots700A, sha1B2b) : dataEdges700
          deps700B = (CG.groupKey CG.ScopeQuery slots700B, sha1B2b) : dataEdges700
          deps700Mut =
            (CG.groupKey CG.ScopeQuery slots700B, sha1B2b)
              : (G.inputKey (CG.datatypeKey "B2b.DataTypeLongNameModule.Type0"), sha3B2b)
              : tail dataEdges700
          deps700ScopeMut = (CG.groupKey CG.ScopeQuery slots700B, sha2B2b) : dataEdges700
          batch700A = Boundary.RequestBatch [candA] [(0, goalB2b)]
          batch700B = Boundary.RequestBatch [candB] [(0, goalB2b)]
          b2bCacheDir = fromString (directory ++ "/slice-b2b-ev-memo")
      (_, oldBytes700) <- reqIO "encode full 700-edge evidence" (G.encodeHashed (CG.evidenceValue goalB2b (CG.evidencePayloadReads deps700A) aliasesA (T.Just proofA)))
      oldLen700 <- P.lengthByteArray oldBytes700
      let seedInputs deps s0 = foldl (\s (k, h) -> snd (G.recordDigest k [] T.Nothing h T.Nothing s)) s0 deps
      sess700_raw <- reqIO "begin b2b session" (G.begin b2bCacheDir "b2b-memo-config")
      let sess700_0 = seedInputs (deps700A ++ [head deps700B]) sess700_raw
      (ansA, edgesA, sess700_1, memo1) <- reqIO "resolve 700A" (CG.resolveRequestsBatch T.Nothing False envB2b slots700A deps700A batch700A sess700_0)
      (ansB, edgesB, sess700_2, _) <- reqIO "resolve 700B memo hit" (CG.resolveRequestsBatch memo1 False envB2b slots700B deps700B batch700B sess700_1)
      (ansMut, edgesMut, sess700_3, _) <- reqIO "resolve 700Mut miss" (CG.resolveRequestsBatch memo1 False envB2b slots700B deps700Mut batch700B sess700_2)
      (_, edgesScopeMut, _, _) <- reqIO "resolve 700ScopeMut miss" (CG.resolveRequestsBatch memo1 False envB2b slots700B deps700ScopeMut batch700B sess700_2)
      _ <- reqIO "publish b2b session" (G.publish sess700_1)
      warmSess700_raw <- reqIO "reopen b2b session" (G.begin b2bCacheDir "b2b-memo-config")
      let warmSess700 = seedInputs (deps700A ++ [head deps700B]) warmSess700_raw
          evKeyA = CG.evidenceKey (CG.EvidenceQuery slots700A 0 goalB2b)
          evKeyB = CG.evidenceKey (CG.EvidenceQuery slots700B 0 goalB2b)
          valSameOwner = fst (G.validateExpected evKeyA deps700A warmSess700)
          valDiffOwnerKey = fst (G.validateExpected evKeyA deps700B warmSess700)
      (ansWarmA, edgesWarmA, _, _) <- reqIO "warm disk decode 700A" (CG.resolveRequestsBatch T.Nothing False envB2b slots700A deps700A batch700A warmSess700)
      let node700A = M.lookup P.compareString evKeyA (G.currentNodes sess700_1)
          node700B = M.lookup P.compareString evKeyB (G.currentNodes sess700_2)
          evPayloadPath = case node700A of
            T.Just n -> case G.nodePayload n of
              T.Just d -> b2bCacheDir `P.concatString` "/results/" `P.concatString` d `P.concatString` ".mlfqr"
              T.Nothing -> ""
            T.Nothing -> ""
      evFilePresentBefore <- P.fileExists evPayloadPath
      _ <- Q.cacheCommand ["/bin/rm", "-f", evPayloadPath]
      evFileGone <- fmap not (P.fileExists evPayloadPath)
      repairSess700_raw <- reqIO "reopen after unlink b2b" (G.begin b2bCacheDir "b2b-memo-config")
      let repairSess700 = seedInputs deps700A repairSess700_raw
      (ansRepairA, edgesRepairA, repairSess700_1, _) <- reqIO "repair unlinked 700A" (CG.resolveRequestsBatch T.Nothing False envB2b slots700A deps700A batch700A repairSess700)
      _ <- reqIO "republish repaired b2b" (G.publish repairSess700_1)
      evFileRestored <- P.fileExists evPayloadPath
      let newLen700 = case memo1 of
            T.Just (CG.EvidenceMemo _ _ _ _ (CG.StoredEvidence _ _ _ bs)) -> P.lengthByteArray bs
            T.Nothing -> pure 999999
          ansMatches ans expected = case ans of
            [(0, T.Just t)] -> eqXTerm t expected
            _ -> False
      shrunkLen700 <- newLen700
      let shaA700 = case edgesA of { [(_, h)] -> h; _ -> "" }
          shaB700 = case edgesB of { [(_, h)] -> h; _ -> "" }
          shaMut700 = case edgesMut of { [(_, h)] -> h; _ -> "" }
          shaScopeMut700 = case edgesScopeMut of { [(_, h)] -> h; _ -> "" }
          shaWarmA700 = case edgesWarmA of { [(_, h)] -> h; _ -> "" }
          shaRepairA700 = case edgesRepairA of { [(_, h)] -> h; _ -> "" }
          readsPreserved node expected = case node of
            T.Just n -> CG.sameEvidenceReads (G.nodeReads n) expected
            T.Nothing -> False
          isJustV v = case v of { T.Just _ -> True; T.Nothing -> False }
      -- Direct EvidenceMemo hit/miss (role, type, mode, reads) and trial=True non-install / non-read proof.
      (mode700B, _) <- expectDigestMode "hash deps700B" (CG.hashEvidenceReads (CG.evidencePayloadReads deps700B))
      let refs700B = CG.evidencePayloadReads deps700B
          candRoleDiff = Boundary.Candidate T.GivenEvidence dictNameB goalB2b
          candTypeDiff = Boundary.Candidate T.InstanceEvidence dictNameB badGoalB2b
          directHit700B = CG.evidenceForBatch mode700B memo1 refs700B [candB] aliasesB
          directMissRole = CG.evidenceForBatch mode700B memo1 refs700B [candRoleDiff] aliasesB
          directMissType = CG.evidenceForBatch mode700B memo1 refs700B [candTypeDiff] aliasesB
          directMissMode = CG.evidenceForBatch CG.EvidenceReadsLegacy memo1 refs700B [candB] aliasesB
          directMissReads = CG.evidenceForBatch mode700B memo1 (CG.evidencePayloadReads deps700Mut) [candB] aliasesB
          poisonName = T.XName 777 "poison"
          poisonProof = T.XVarTerm poisonName
      (poisonDig, poisonBytes) <- reqIO "encode poisoned evidence"
        (G.encodeHashed (CG.evidenceValue goalB2b (CG.evidencePayloadRefs mode700B refs700B) aliasesB (T.Just poisonProof)))
      let poisonMemo = T.Just (CG.persistEvidenceMemo mode700B refs700B [candB] aliasesB
            (CG.StoredEvidence (Structure.toXType (Separate.normalType goalB2b)) poisonProof poisonDig poisonBytes))
      (ansPoisonUsed, _, _, _) <- reqIO "non-trial reads poisonMemo"
        (CG.resolveRequestsBatch poisonMemo False envB2b slots700B deps700B batch700B sess700_0)
      (ansTrialNoInstall, _, _, memoTrialNoInstall) <- reqIO "trial non-install on solvable goal"
        (CG.resolveRequestsBatch T.Nothing True envB2b slots700B deps700B batch700B sess700_0)
      (ansTrialNoRead, edgesTrialNoRead, _, memoTrialNoRead) <- reqIO "trial non-read on poisoned memo"
        (CG.resolveRequestsBatch poisonMemo True envB2b slots700B deps700B batch700B sess700_0)
      let shaTrialNoRead = case edgesTrialNoRead of { [(_, h)] -> h; _ -> "" }
          trialPoisonPreserved = case memoTrialNoRead of
            T.Just (CG.EvidenceMemo _ _ _ _ (CG.StoredEvidence _ _ d _)) -> d == poisonDig
            T.Nothing -> False
          directHitOk = case directHit700B of
            T.Just (CG.StoredEvidence _ p d _) -> eqXTerm p proofB && d == shaA700
            T.Nothing -> False
      check "Slice B2b shrunk TAG=426 crosses 65536 EvidenceMemo boundary safely with direct hit/miss, trial non-install/non-read, full QueryGraph edges, owner-key validateExpected separation, and .mlfqr unlink repair"
        (oldLen700 > 65536 &&
         shrunkLen700 <= 65536 &&
         isJustV valSameOwner &&
         not (isJustV valDiffOwnerKey) &&
         evFilePresentBefore &&
         evFileGone &&
         evFileRestored &&
         ansMatches ansA proofA &&
         ansMatches ansB proofB &&
         ansMatches ansMut proofB &&
         ansMatches ansWarmA proofA &&
         ansMatches ansRepairA proofA &&
         shaA700 == shaB700 &&
         shaA700 == shaWarmA700 &&
         shaA700 == shaRepairA700 &&
         shaA700 /= shaMut700 &&
         shaA700 /= shaScopeMut700 &&
         readsPreserved node700A deps700A &&
         readsPreserved node700B deps700B &&
         directHitOk &&
         not (isJustV directMissRole) &&
         not (isJustV directMissType) &&
         not (isJustV directMissMode) &&
         not (isJustV directMissReads) &&
         ansMatches ansPoisonUsed poisonProof &&
         ansMatches ansTrialNoInstall proofB &&
         not (isJustV memoTrialNoInstall) &&
         ansMatches ansTrialNoRead proofB &&
         shaTrialNoRead == shaA700 &&
         shaTrialNoRead /= poisonDig &&
         trialPoisonPreserved)
      -- Parameterized framing-limit boundary (exact, exact+1, exact-1, 0): fallback to legacy
      -- canonical encoding/decoding, legacy raw/canonical/new-digest reuse vs rewrite, empty batch,
      -- alias error precedence, trial, Just/Nothing replay, cross-mode memo isolation, and hard
      -- propagation when legacy G.encodeHashed itself exceeds W.defaultLimits.
      let depsSmallA = (CG.groupKey CG.ScopeQuery slots700A, sha1B2b) : dataEdges2
          refsSmallA = CG.evidencePayloadReads depsSmallA
          exactSmallA = exactFramingLen refsSmallA
          batchSmallBoth = Boundary.RequestBatch [candA] [(0, goalB2b), (1, badGoalB2b)]
          wrongNameCand = Boundary.Candidate T.InstanceEvidence (T.XName 42 "wrongName") goalB2b
          sessionPendingEmpty (G.Session _ _ _ _ _ pending) = M.null pending
          b2bFbDir = fromString (directory ++ "/slice-b2b-framing-fallback")
      (modeSmallFull, _) <- expectDigestMode "hash small full" (CG.hashEvidenceReads refsSmallA)
      modeSmallExact <- reqIO "hash small exact" (CG.hashEvidenceReadsWith exactSmallA refsSmallA)
      modeSmallPlus1 <- reqIO "hash small exact+1" (CG.hashEvidenceReadsWith (exactSmallA + 1) refsSmallA)
      modeSmallMinus1 <- reqIO "hash small exact-1" (CG.hashEvidenceReadsWith (exactSmallA - 1) refsSmallA)
      modeSmallZero <- reqIO "hash small 0" (CG.hashEvidenceReadsWith 0 refsSmallA)
      (canonDigJust, canonBytesJust) <- reqIO "encode canonical Just"
        (G.encodeHashed (CG.evidenceValue goalB2b refsSmallA aliasesA (T.Just proofA)))
      (canonDigNone, canonBytesNone) <- reqIO "encode canonical Nothing"
        (G.encodeHashed (CG.evidenceValue badGoalB2b refsSmallA aliasesA T.Nothing))
      (rawDigJust, rawBytesJust) <- reqIO "encode raw Just"
        (G.encodeHashed (CG.evidenceValue goalB2b depsSmallA aliasesA (T.Just proofA)))
      (rawDigNone, rawBytesNone) <- reqIO "encode raw Nothing"
        (G.encodeHashed (CG.evidenceValue badGoalB2b depsSmallA aliasesA T.Nothing))
      -- 1) Pre-seeded legacy raw & legacy canonical records on disk hit cleanly in BOTH fallback (exact-1) and digest (exact) modes
      --    with zero pending rewrites (sessionPendingEmpty == True).
      let evSmallKey0 = CG.evidenceKey (CG.EvidenceQuery slots700A 0 goalB2b)
          evSmallKey1 = CG.evidenceKey (CG.EvidenceQuery slots700A 1 badGoalB2b)
          prepareLegacyDisk sub (d0, b0) (d1, b1) = do
            let dir = fromString (directory ++ sub)
            s0 <- reqIO ("begin " ++ sub) (G.begin dir "fb-cfg")
            let s1 = seedInputs depsSmallA s0
                s2 = snd (G.recordDigest evSmallKey0 depsSmallA (T.Just d0) d0 (T.Just b0) s1)
                s3 = snd (G.recordDigest evSmallKey1 depsSmallA (T.Just d1) d1 (T.Just b1) s2)
            _ <- reqIO ("publish " ++ sub) (G.publish s3)
            sWarm <- reqIO ("reopen " ++ sub) (G.begin dir "fb-cfg")
            pure (seedInputs depsSmallA sWarm)
          ansBothOk ans = case ans of
            [(0, T.Just t), (1, T.Nothing)] -> eqXTerm t proofA
            _ -> False
      diskRawSess <- prepareLegacyDisk "/slice-b2b-legacy-raw" (rawDigJust, rawBytesJust) (rawDigNone, rawBytesNone)
      diskCanonSess <- prepareLegacyDisk "/slice-b2b-legacy-canon" (canonDigJust, canonBytesJust) (canonDigNone, canonBytesNone)
      (ansRawFb, edgesRawFb, sessRawFb, _) <- reqIO "legacy raw in fallback"
        (CG.resolveRequestsBatchWith (exactSmallA - 1) T.Nothing False envB2b slots700A depsSmallA batchSmallBoth diskRawSess)
      (ansRawDig, edgesRawDig, sessRawDig, _) <- reqIO "legacy raw in digest"
        (CG.resolveRequestsBatchWith exactSmallA T.Nothing False envB2b slots700A depsSmallA batchSmallBoth diskRawSess)
      (ansCanonFb, edgesCanonFb, sessCanonFb, _) <- reqIO "legacy canon in fallback"
        (CG.resolveRequestsBatchWith (exactSmallA - 1) T.Nothing False envB2b slots700A depsSmallA batchSmallBoth diskCanonSess)
      (ansCanonDig, edgesCanonDig, sessCanonDig, _) <- reqIO "legacy canon in digest"
        (CG.resolveRequestsBatchWith exactSmallA T.Nothing False envB2b slots700A depsSmallA batchSmallBoth diskCanonSess)
      -- 2) Disk lifecycle: cold digest write (exact), warm digest hit, fallback (exact-1) rejects digest
      --    and rewrites canonical Just+Nothing, publish, then warm fallback replay hits with zero pending writes.
      fbSessRaw0 <- reqIO "begin fb disk session" (G.begin b2bFbDir "b2b-fb-config")
      let fbSess0 = seedInputs depsSmallA fbSessRaw0
      (ansDigCold, edgesDigCold, fbSessDig1, memoSmallDig) <- reqIO "cold digest exact"
        (CG.resolveRequestsBatchWith exactSmallA T.Nothing False envB2b slots700A depsSmallA batchSmallBoth fbSess0)
      _ <- reqIO "publish cold digest" (G.publish fbSessDig1)
      fbSessWarmDigRaw <- reqIO "reopen warm digest" (G.begin b2bFbDir "b2b-fb-config")
      let fbSessWarmDig = seedInputs depsSmallA fbSessWarmDigRaw
      (ansDigWarm, edgesDigWarm, fbSessWarmDig1, _) <- reqIO "warm digest exact"
        (CG.resolveRequestsBatchWith exactSmallA T.Nothing False envB2b slots700A depsSmallA batchSmallBoth fbSessWarmDig)
      -- Fallback mode sees digest payload on disk -> rejects digest marker, recomputes & writes canonical.
      -- Passing memoSmallDig also proves cross-mode memo isolation (digest memo is NOT reused in legacy mode).
      (ansFbRewrite, edgesFbRewrite, fbSessFb1, memoSmallFb) <- reqIO "fallback rejects digest and rewrites canonical"
        (CG.resolveRequestsBatchWith (exactSmallA - 1) memoSmallDig False envB2b slots700A depsSmallA batchSmallBoth fbSessWarmDig)
      _ <- reqIO "publish fallback canonical" (G.publish fbSessFb1)
      fbSessWarmFbRaw <- reqIO "reopen warm fallback" (G.begin b2bFbDir "b2b-fb-config")
      let fbSessWarmFb = seedInputs depsSmallA fbSessWarmFbRaw
      (ansFbWarm, edgesFbWarm, fbSessWarmFb1, _) <- reqIO "warm fallback replay"
        (CG.resolveRequestsBatchWith (exactSmallA - 1) T.Nothing False envB2b slots700A depsSmallA batchSmallBoth fbSessWarmFb)
      -- 3) Empty batch & alias error precedence at limit=0; trial=True non-install/non-read in fallback mode.
      (ansEmpty0, edgesEmpty0, _, memoEmpty0) <- reqIO "empty batch at limit 0"
        (CG.resolveRequestsBatchWith 0 memoSmallFb False envB2b slots700A depsSmallA (Boundary.RequestBatch [wrongNameCand] []) fbSess0)
      aliasErr0 <- CG.resolveRequestsBatchWith 0 T.Nothing False envB2b slots700A depsSmallA (Boundary.RequestBatch [wrongNameCand] [(0, goalB2b)]) fbSess0
      (poisonFbDig, poisonFbBytes) <- reqIO "encode fallback poison"
        (G.encodeHashed (CG.evidenceValue goalB2b refsSmallA aliasesA (T.Just poisonProof)))
      let poisonFbMemo = T.Just (CG.persistEvidenceMemo CG.EvidenceReadsLegacy refsSmallA [candA] aliasesA
            (CG.StoredEvidence (Structure.toXType (Separate.normalType goalB2b)) poisonProof poisonFbDig poisonFbBytes))
      (ansTrialFb0, _, _, memoTrialFb0) <- reqIO "fallback trial non-install"
        (CG.resolveRequestsBatchWith (exactSmallA - 1) T.Nothing True envB2b slots700A depsSmallA batchSmallBoth fbSess0)
      (ansTrialFbPoison, edgesTrialFbPoison, _, memoTrialFbPoison) <- reqIO "fallback trial non-read"
        (CG.resolveRequestsBatchWith (exactSmallA - 1) poisonFbMemo True envB2b slots700A depsSmallA batchSmallBoth fbSess0)
      -- 4) Legacy G.encodeHashed itself exceeding W.defaultLimits (shared 1KB key x 70000 -> ~2MB RAM, >67M expanded work).
      let sharedBigKey = G.inputKey (CG.datatypeKey (fromString (replicate 1000 'x')))
          depsLegacyOverflow = (CG.groupKey CG.ScopeQuery slots700A, sha1B2b) : replicate 70000 (sharedBigKey, sha1B2b)
      memOvSess <- reqIO "begin memory overflow session" (G.beginMemory "b2b-ov-cfg")
      legacyOvMode <- reqIO "hash overflow falls back to legacy" (CG.hashEvidenceReads (CG.evidencePayloadReads depsLegacyOverflow))
      legacyOvRes <- CG.resolveRequestsBatch T.Nothing False envB2b slots700A depsLegacyOverflow (Boundary.RequestBatch [candA] [(0, goalB2b)]) memOvSess
      let edgeShas es = map snd es
          fbMemoIsLegacy = case memoSmallFb of
            T.Just (CG.EvidenceMemo m _ _ _ (CG.StoredEvidence _ _ d _)) -> isLegacyMode m && d == canonDigJust
            T.Nothing -> False
          trialFbPoisonPreserved = case memoTrialFbPoison of
            T.Just (CG.EvidenceMemo _ _ _ _ (CG.StoredEvidence _ _ d _)) -> d == poisonFbDig
            T.Nothing -> False
          aliasErrMatches = case aliasErr0 of
            T.Left msg -> msg == "evidence candidate declaration mismatch"
            _ -> False
          legacyOvFailed = case legacyOvRes of
            T.Left msg -> isInfixOf "limit exceeded" (HostText.unpack msg)
            _ -> False
      check "Slice B2b framing-limit fallback handles exact/+-1/0, legacy raw/canonical/new-digest, empty batch, alias precedence, trial, Just/Nothing replay, cross-mode memo isolation, and legacy encode overflow"
        (CG.sameEvidenceReadsMode modeSmallExact modeSmallFull &&
         CG.sameEvidenceReadsMode modeSmallPlus1 modeSmallFull &&
         isLegacyMode modeSmallMinus1 &&
         isLegacyMode modeSmallZero &&
         CG.evidencePayloadRefs modeSmallFull refsSmallA /= refsSmallA &&
         CG.evidencePayloadRefs CG.EvidenceReadsLegacy refsSmallA == refsSmallA &&
         ansBothOk ansRawFb && edgeShas edgesRawFb == [rawDigJust, rawDigNone] && sessionPendingEmpty sessRawFb &&
         ansBothOk ansRawDig && edgeShas edgesRawDig == [rawDigJust, rawDigNone] && sessionPendingEmpty sessRawDig &&
         ansBothOk ansCanonFb && edgeShas edgesCanonFb == [canonDigJust, canonDigNone] && sessionPendingEmpty sessCanonFb &&
         ansBothOk ansCanonDig && edgeShas edgesCanonDig == [canonDigJust, canonDigNone] && sessionPendingEmpty sessCanonDig &&
         ansBothOk ansDigCold && edgeShas edgesDigCold /= [canonDigJust, canonDigNone] &&
         ansBothOk ansDigWarm && edgeShas edgesDigWarm == edgeShas edgesDigCold && sessionPendingEmpty fbSessWarmDig1 &&
         ansBothOk ansFbRewrite && edgeShas edgesFbRewrite == [canonDigJust, canonDigNone] && not (sessionPendingEmpty fbSessFb1) && fbMemoIsLegacy &&
         ansBothOk ansFbWarm && edgeShas edgesFbWarm == [canonDigJust, canonDigNone] && sessionPendingEmpty fbSessWarmFb1 &&
         null ansEmpty0 && null edgesEmpty0 && isJustV memoEmpty0 &&
         aliasErrMatches &&
         ansBothOk ansTrialFb0 && not (isJustV memoTrialFb0) &&
         ansBothOk ansTrialFbPoison && edgeShas edgesTrialFbPoison == [canonDigJust, canonDigNone] && trialFbPoisonPreserved &&
         isLegacyMode legacyOvMode &&
         legacyOvFailed)
      -- B2b-2a: groupRegistry metadata hoist parity, independent handwritten wire oracle,
      -- & external PreparedGroup sensitivity.
      let regA = M.fromList P.compareString [("Eq", "EqDict"), ("Ord", "OrdDict"), ("Show", "ShowDict")]
          regB = M.fromList P.compareString [("Eq", "EqDict"), ("Ord", "OrdDictV2"), ("Show", "ShowDict")]
          prepWithReg reg = Source.PreparedGroup [("ownerA", T.Nothing, T.SIntLit 1)] [("ownerA", T.Nothing, T.SIntLit 1)] [] reg [] T.Nothing []
          pRegA = prepWithReg regA
          pRegB = prepWithReg regB
          candEnc _ _ = "c"
          regAOracle = "31:16:class-dictionary2:Eq6:EqDict33:16:class-dictionary3:Ord7:OrdDict35:16:class-dictionary4:Show8:ShowDict"
          metaHandwritten = [regAOracle, "", "27:unchanged-source-or-support", ""]
          metaDirect = Q.sourceGroupMetadataWith id candEnc pRegA
          metaHoisted = Q.sourceGroupMetadataWithRegistry (Q.encodeRegistryMetadata regA) id candEnc pRegA
          slotsReg = Source.GroupSlots scope700 [idOwnerA] [] []
      hRegA <- reqIO "prepared regA" (fst (CG.preparedReading True (Q.referenceTableReading (D.fileLastValueOccurrences True)) CG.hashPrepared T.Nothing slotsReg pRegA))
      hRegB <- reqIO "prepared regB" (fst (CG.preparedReading True (Q.referenceTableReading (D.fileLastValueOccurrences True)) CG.hashPrepared T.Nothing slotsReg pRegB))
      hRegHoist <- reqIO "prepared hoisted regA" (fst (CG.preparedReadingWithRegistry (T.Just (Q.encodeRegistryMetadata regA)) True (Q.referenceTableReading (D.fileLastValueOccurrences True)) CG.hashPrepared T.Nothing slotsReg pRegA))
      check "Slice B2b groupRegistry hoist matches handwritten wire oracle and sourceGroupMetadataWith, and external preparedReading stays per-group sensitive"
        (Q.encodeRegistryMetadata regA == regAOracle &&
         metaDirect == metaHandwritten &&
         metaDirect == metaHoisted &&
         hRegA == hRegHoist &&
         hRegA /= hRegB)
      -- Bad alias rejection, MemoryStore Evidence-key authority guard (:2070-2090 style), and trial=True fallback.
      let badAliasCount = CG.evidenceNames slots700A [candA, candA]
          badAliasName = CG.evidenceNames slots700A [wrongNameCand]
          memSharedScope = G.QueryNode CG.emptyScopeKey sha1B2b [] T.Nothing
          memScopeA = G.QueryNode (G.key "Scope" "ownerA") sha1B2b [] T.Nothing
          memScopeB = G.QueryNode (G.key "Scope" "ownerB") sha1B2b [] T.Nothing
          memData0 = G.QueryNode (G.inputKey (CG.datatypeKey "EqDict")) sha2B2b [] T.Nothing
          memEvKey = CG.evidenceKey (CG.EvidenceQuery slots700A 0 goalB2b)
          memOldReads = [G.edge memScopeA, G.edge memData0]
          memOldNode = G.QueryNode memEvKey sha3B2b memOldReads (T.Just sha3B2b)
          memCur = M.fromList P.compareString [(G.nodeKey n, n) | n <- [memSharedScope, memScopeA, memScopeB, memData0]]
          memSess = G.Session G.MemoryStore "cfg" "" (M.fromList P.compareString [(memEvKey, memOldNode)]) memCur M.empty
          memHit res = isJustV (fst res)
      (trialAns, _, _, trialMemo) <- reqIO "trial resolveRequestsBatch"
        (CG.resolveRequestsBatch memo1 True envB2b slots700B deps700B (Boundary.RequestBatch [candB] [(0, badGoalB2b)]) sess700_2)
      check "Slice B2b bad alias rejection, old-authority-green Evidence validateExpected guard, and trial=True fallback"
        (decAnyErr badAliasCount &&
         decAnyErr badAliasName &&
         memHit (G.validate memEvKey memSess) &&
         memHit (G.validateExpected memEvKey memOldReads memSess) &&
         not (memHit (G.validateExpected memEvKey [G.edge memScopeB, G.edge memData0] memSess)) &&
         not (memHit (G.validateExpected memEvKey [G.edge memSharedScope, G.edge memData0] memSess)) &&
         not (memHit (G.validateExpected memEvKey (reverse memOldReads) memSess)) &&
         (case trialAns of { [(0, T.Nothing)] -> True; _ -> False }) &&
         isJustV trialMemo)
      -- End-to-end compileFile class+instance Evidence positive presence, delete/corrupt repair (inferred==0),
      -- exact repaired SHA + CURRENT + zero re-repair pending map, and same-syntax changed-registry invalidation.
      let b2bInt = T.SCon "Int" []
          b2bFn = T.Just (T.SAnnotation [] (T.SArrow b2bInt b2bInt))
          b2bCls = T.SClassDecl "B2bCls" [("a", T.Star)] [] [("b2bMeth", T.SArrow (T.STVar "a") b2bInt)]
          b2bExtraCls = T.SClassDecl "B2bExtra" [("a", T.Star)] [] []
          b2bInst = ("dictB2b", T.SInstanceDecl [] [] "B2bCls" [b2bInt] [("b2bMeth", T.SLam "v" T.Nothing (T.SApp (T.SApp (T.SPrimitive T.PAddInt) (T.SVar "v")) (T.SIntLit 1)))])
          b2bTbl = D.symbols [("b2bMeth", True), ("user1", False), ("user2", False), ("plain", False)]
          [b2bSel, b2bU1, b2bU2, b2bPlain] = V.indices (D.symbolNodes b2bTbl)
          b2bX = fixtureBinder 0 "x"
          b2bCall = R.Lam b2bX T.Nothing (R.App (R.Global b2bSel) (R.App (R.App (R.Prim T.PAddInt) (R.Local b2bX)) (R.IntLit 0)))
          b2bVals = D.BoundValues b2bTbl
            [ D.Bound b2bU1 T.Nothing b2bCall,
              D.Bound b2bU2 T.Nothing b2bCall,
              D.Bound b2bPlain T.Nothing (R.IntLit 11)
            ]
          b2bVis = IS.fromList [0]
          b2bScopes = D.indexedScopes b2bTbl [(b2bU1, b2bVis), (b2bU2, b2bVis), (b2bPlain, IS.empty)]
          makeB2bPlan extra = do
            let layouts = if extra then [b2bCls, b2bExtraCls] else [b2bCls]
            (choice, _) <- expect (Source.sourcePlanWith (Source.ResolvedInput b2bVals) M.empty [] layouts [b2bInst] [b2bInst] b2bScopes [b2bVis])
            case choice of { Source.SourceRoute p -> pure p; _ -> fail "B2b class plan did not use SourceRoute" }
          b2bE2eDir = fromString (directory ++ "/slice-b2b-e2e")
          b2bCurrentFile = directory ++ "/slice-b2b-e2e/query-graph-v3/CURRENT"
          runB2bPlan p = CG.compileFile True "b2b-e2e" "b2b-e2e-compiler" b2bE2eDir [] M.empty p >>= expect
          evalB2b p st entry = do
            let (fs, _, cs, _) = CG.checkedResult st
            evaluateMixed (Source.planData p) cs fs entry
      planB2bBase <- makeB2bPlan False
      planB2bExtra <- makeB2bPlan True
      stColdB2b <- runB2bPlan planB2bBase
      let (_, repColdB2b, _, sessColdB2b) = CG.checkedResult stColdB2b
      _ <- G.publish sessColdB2b >>= expect
      u1Cold <- evalB2b planB2bBase stColdB2b "user1"
      u2Cold <- evalB2b planB2bBase stColdB2b "user2"
      let evPayloadsB2b =
            [ b2bE2eDir `P.concatString` "/query-graph-v3/results/" `P.concatString` d `P.concatString` ".mlfqr"
            | (k, n) <- M.toList (G.currentNodes sessColdB2b),
              isInfixOf "Evidence" (HostText.unpack k),
              T.Just d <- [G.nodePayload n]
            ]
          plainPrepHash sess =
            [ G.nodeHash n
            | (k, n) <- M.toList (G.currentNodes sess),
              isInfixOf "Prepared" (HostText.unpack k),
              isInfixOf "plain" (HostText.unpack k)
            ]
      evFilesExistB2b <- fmap and (mapM P.fileExists evPayloadsB2b)
      stWarmB2b <- runB2bPlan planB2bBase
      let (_, repWarmB2b, _, sessWarmB2b) = CG.checkedResult stWarmB2b
      -- Delete first Evidence .mlfqr and repair: must keep inferred == 0 and restore exact SHA + CURRENT.
      let targetEvFile = head evPayloadsB2b
      origEvSha <- P.fileDigest targetEvFile
      origCurrentB2b <- Bytes.readFile b2bCurrentFile
      _ <- Q.cacheCommand ["/bin/rm", "-f", targetEvFile]
      evDeletedB2b <- fmap not (P.fileExists targetEvFile)
      stRepDelB2b <- runB2bPlan planB2bBase
      let (_, repDelB2b, _, sessRepDelB2b) = CG.checkedResult stRepDelB2b
      _ <- G.publish sessRepDelB2b >>= expect
      evRestoredDel <- P.fileExists targetEvFile
      delEvSha <- P.fileDigest targetEvFile
      delCurrentB2b <- Bytes.readFile b2bCurrentFile
      -- Corrupt first Evidence .mlfqr (unlink read-only file first, then write corrupt bytes) and repair:
      -- must keep inferred == 0, restore exact SHA + CURRENT, and subsequent warm run must have empty pending map.
      _ <- Q.cacheCommand ["/bin/rm", "-f", targetEvFile]
      Host.v_writeFile targetEvFile "corrupted-evidence-bytes"
      stRepCorB2b <- runB2bPlan planB2bBase
      let (_, repCorB2b, _, sessRepCorB2b) = CG.checkedResult stRepCorB2b
      _ <- G.publish sessRepCorB2b >>= expect
      corEvSha <- P.fileDigest targetEvFile
      corCurrentB2b <- Bytes.readFile b2bCurrentFile
      stPostRepWarm <- runB2bPlan planB2bBase
      let (_, repPostWarm, _, sessPostWarm) = CG.checkedResult stPostRepWarm
      u1Post <- evalB2b planB2bBase stPostRepWarm "user1"
      u2Post <- evalB2b planB2bBase stPostRepWarm "user2"
      -- Same syntax, different class registry -> Prepared hash of plain MUST change and re-infer.
      stExtraReg <- runB2bPlan planB2bExtra
      let (_, repExtraReg, _, sessExtraReg) = CG.checkedResult stExtraReg
      check "Slice B2b compileFile Evidence positive presence, delete/corrupt repair (exact SHA, CURRENT, zero re-repair), site rebinding and changed-registry invalidation"
        (not (null evPayloadsB2b) &&
         evFilesExistB2b &&
         G.validHash origEvSha &&
         evDeletedB2b &&
         evRestoredDel &&
         delEvSha == origEvSha &&
         delCurrentB2b == origCurrentB2b &&
         corEvSha == origEvSha &&
         corCurrentB2b == origCurrentB2b &&
         sessionPendingEmpty sessWarmB2b &&
         sessionPendingEmpty sessPostWarm &&
         u1Cold == 3 && u2Cold == 3 && u1Post == 3 && u2Post == 3 &&
         Q.inferredCount repColdB2b > 0 &&
         Q.inferredCount repWarmB2b == 0 && Q.reusedCount repWarmB2b == Q.inferredCount repColdB2b &&
         Q.inferredCount repDelB2b == 0 && Q.reusedCount repDelB2b == Q.inferredCount repColdB2b &&
         Q.inferredCount repCorB2b == 0 && Q.reusedCount repCorB2b == Q.inferredCount repColdB2b &&
         Q.inferredCount repPostWarm == 0 && Q.reusedCount repPostWarm == Q.inferredCount repColdB2b &&
         Q.inferredCount repExtraReg > 0 &&
         not (null (plainPrepHash sessColdB2b)) &&
         plainPrepHash sessColdB2b /= plainPrepHash sessExtraReg)
      -- Slice B2c: ScopeOwner (Module/Instance/Global) + distinct ordered givens isolation
      -- under both admitted and F6 spill limits, plus fixed-config .mlfqg byte parity & warm reuse.
      let b2cOwners = [T.ModuleScope (V.fromInt 3), T.InstanceScope (V.fromInt 5), T.GlobalScope]
          b2cRefs = [r19 0 "first", r19 1 "second"]
          b2cGivensCases = [[], ["g"], ["g", "h"], ["h", "g"]]
          mkB2cOwned own gs = T.SGivenScope gs (T.SWantedScope "BoxD" (T.CandidateEnvironment own b2cRefs))
          mkB2cRaw gs = T.SWantedRefs "BoxD" (map (\g -> (T.GivenEvidence, T.LexicalRef g)) gs ++ b2cRefs)
          b2cCanon proj e = Q.expressionKeyWith proj Q.KeyScope (Q.canonicalExpressionReading proj [] id M.empty 0 M.empty 0 e)
      forM_ b2cOwners $ \own -> do
        let combinedOwned = T.SApp (T.SApp (mkB2cOwned own []) (mkB2cOwned own ["g"])) (T.SApp (mkB2cOwned own ["g", "h"]) (mkB2cOwned own ["h", "g"]))
            combinedRaw = T.SApp (T.SApp (mkB2cRaw []) (mkB2cRaw ["g"])) (T.SApp (mkB2cRaw ["g", "h"]) (mkB2cRaw ["h", "g"]))
            kOwned = b2cCanon True combinedOwned
            kRaw = b2cCanon False combinedRaw
            admittedOwned = Q.preparedKeyField 1048576 kOwned
            admittedRaw = Q.preparedKeyField 1048576 kRaw
            admittedBytes = P.stringUtf8Length admittedOwned
            spilledOwned = Q.preparedKeyField (admittedBytes - 1) kOwned
            spilledRaw = Q.preparedKeyField (admittedBytes - 1) kRaw
            zeroOwned = Q.preparedKeyField 0 kOwned
            zeroRaw = Q.preparedKeyField 0 kRaw
        check "Slice B2c ScopeOwner distinct givens match unprojected on admitted, bytes-1 spill and zero-limit spill"
          (admittedOwned == admittedRaw &&
           spilledOwned == spilledRaw &&
           zeroOwned == zeroRaw &&
           take 2 (HostText.unpack spilledOwned) == "F6" &&
           length (nub [Q.preparedKeyField 1048576 (b2cCanon True (mkB2cOwned own gs)) | gs <- b2cGivensCases]) == length b2cGivensCases)
      -- Mixed ScopeOwners with identical givens and distinct candidate contents under forced F6 spill:
      let mixRefsA = [r19 0 "alpha"]
          mixRefsB = [r19 1 "beta"]
          mixRefsC = [r19 2 "gamma"]
          mkMixOwned own refs = T.SGivenScope ["g"] (T.SWantedScope "BoxD" (T.CandidateEnvironment own refs))
          mkMixRaw refs = T.SWantedRefs "BoxD" ((T.GivenEvidence, T.LexicalRef "g") : refs)
          mixExprOwned =
            T.SApp
              (T.SApp (mkMixOwned (T.ModuleScope (V.fromInt 3)) mixRefsA) (mkMixOwned (T.InstanceScope (V.fromInt 3)) mixRefsB))
              (T.SApp (mkMixOwned T.GlobalScope mixRefsC) (mkMixOwned (T.ModuleScope (V.fromInt 3)) mixRefsA))
          mixExprRaw =
            T.SApp
              (T.SApp (mkMixRaw mixRefsA) (mkMixRaw mixRefsB))
              (T.SApp (mkMixRaw mixRefsC) (mkMixRaw mixRefsA))
          kMixOwned = b2cCanon True mixExprOwned
          kMixRaw = b2cCanon False mixExprRaw
          mixAdmittedOwned = Q.preparedKeyField 1048576 kMixOwned
          mixAdmittedRaw = Q.preparedKeyField 1048576 kMixRaw
          mixBytes = P.stringUtf8Length mixAdmittedOwned
          mixSpilledOwned = Q.preparedKeyField (mixBytes - 1) kMixOwned
          mixSpilledRaw = Q.preparedKeyField (mixBytes - 1) kMixRaw
          mixZeroOwned = Q.preparedKeyField 0 kMixOwned
          mixZeroRaw = Q.preparedKeyField 0 kMixRaw
      check "Slice B2c mixed ScopeOwners with identical givens stay isolated under admitted and forced F6 spill"
        (mixAdmittedOwned == mixAdmittedRaw &&
         mixSpilledOwned == mixSpilledRaw &&
         mixZeroOwned == mixZeroRaw &&
         take 2 (HostText.unpack mixSpilledOwned) == "F6" &&
         mixSpilledOwned /= Q.preparedKeyField 0 (b2cCanon True (T.SApp (T.SApp (mkMixOwned (T.ModuleScope (V.fromInt 3)) mixRefsA) (mkMixOwned (T.ModuleScope (V.fromInt 3)) mixRefsA)) (T.SApp (mkMixOwned (T.ModuleScope (V.fromInt 3)) mixRefsA) (mkMixOwned (T.ModuleScope (V.fromInt 3)) mixRefsA)))))
      -- Fixed-config isolated .mlfqg byte-identity and warm reuse check (revised INV-B2c-5):
      let b2cDir = fromString (directory ++ "/slice-b2c-mlfqg")
          b2cRun = CG.compileFile True "b2c-e2e" "b2c-fixed-compiler-v1" b2cDir [] M.empty planB2bBase >>= expect
          b2cGenDir = directory ++ "/slice-b2c-mlfqg/query-graph-v3/generations"
      stB2cCold <- b2cRun
      let (_, repB2cCold, _, sessB2cCold) = CG.checkedResult stB2cCold
      _ <- G.publish sessB2cCold >>= expect
      curB2cCold <- Bytes.readFile (directory ++ "/slice-b2c-mlfqg/query-graph-v3/CURRENT")
      genFilesCold <- fmap sort (listDirectory b2cGenDir)
      mlfqgBytesCold <- case genFilesCold of
        [f] -> Bytes.readFile (b2cGenDir ++ "/" ++ f)
        _ -> fail ("expected 1 .mlfqg after cold, got " ++ show genFilesCold)
      stB2cWarm <- b2cRun
      let (_, repB2cWarm, _, sessB2cWarm) = CG.checkedResult stB2cWarm
      _ <- G.publish sessB2cWarm >>= expect
      curB2cWarm <- Bytes.readFile (directory ++ "/slice-b2c-mlfqg/query-graph-v3/CURRENT")
      genFilesWarm <- fmap sort (listDirectory b2cGenDir)
      mlfqgBytesWarm <- case genFilesWarm of
        [f] -> Bytes.readFile (b2cGenDir ++ "/" ++ f)
        _ -> fail ("expected 1 .mlfqg after warm, got " ++ show genFilesWarm)
      check "Slice B2c fixed-config .mlfqg byte-identical and warm reuse 0 inferred"
        (Q.inferredCount repB2cCold > 0 &&
         Q.inferredCount repB2cWarm == 0 &&
         Q.reusedCount repB2cWarm == Q.inferredCount repB2cCold &&
         genFilesCold == genFilesWarm &&
         curB2cCold == curB2cWarm &&
         mlfqgBytesCold == mlfqgBytesWarm &&
         sessionPendingEmpty sessB2cWarm)
      -- Slice 4B-1: TAG=425 RawReadsDigest 3-way compatibility / forgery / special-char framing /
      -- framing-limit fallback, compact tag 444/445 decode parity, EvidenceTable multi-goal/multi-scope
      -- & trial=True non-read/non-install, RebuiltMemo EmptyScope pinning, ContractHashTable parity,
      -- and cross-version session isolation.
      let rawRefs0 = []
          rawRefs1 = [("Input:Binding:0", sha1B2b)]
          rawRefs2 = [("Input:Binding:0", sha1B2b), ("Input:Data:EqDict", sha2B2b)]
          rawRefs3 = [("Input:Binding:0", sha1B2b), ("Input:Data:EqDict", sha2B2b), ("Input:Data:Int", sha3B2b)]
          rawRefsReordered = [("Input:Data:EqDict", sha2B2b), ("Input:Binding:0", sha1B2b), ("Input:Data:Int", sha3B2b)]
          rawRefsValMut = [("Input:Binding:0", sha1B2b), ("Input:Data:EqDict", sha3B2b), ("Input:Data:Int", sha3B2b)]
          rawRefsKeyMut = [("Input:Binding:0", sha1B2b), ("Input:Data:Other", sha2B2b), ("Input:Data:Int", sha3B2b)]
          rawSpecColonA = [("a:", "b"), ("c", "d")]
          rawSpecColonB = [("a", ":b"), ("c", "d")]
          rawSpecNulA = [("a\0b", "c"), ("d", "e")]
          rawSpecNulB = [("a", "b\0c"), ("d", "e")]
          rawSpecEmptyA = [("", ""), ("a", "b")]
          rawSpecEmptyB = [("a", "b"), ("", "")]
          rawSpecUtf8A = [("λ:😀\0", "v1"), ("k2", "λ:😀\0")]
          rawSpecUtf8B = [("λ:😀", "\0v1"), ("k2", "λ:😀\0")]
          rawOracleLen refs =
            sum [fromIntegral (length (show (P.stringLength f))) + 1 + P.stringLength f | f <- CG.rawReadsFields refs]
          isRawLegacy m = case m of { CG.RawReadsLegacy -> True; CG.RawReadsDigest _ -> False }
          expectRawDig label act = do
            m <- reqIO label act
            case m of
              CG.RawReadsDigest d -> pure (m, d)
              CG.RawReadsLegacy -> fail (label ++ ": expected RawReadsDigest")
      rawM0 <- reqIO "raw reads 0" (CG.hashRawReads rawRefs0)
      rawM1 <- reqIO "raw reads 1" (CG.hashRawReads rawRefs1)
      (rawM2, rawD2) <- expectRawDig "raw reads 2" (CG.hashRawReads rawRefs2)
      (rawM3, rawD3) <- expectRawDig "raw reads 3" (CG.hashRawReads rawRefs3)
      (_, rawDReord) <- expectRawDig "raw reads reordered" (CG.hashRawReads rawRefsReordered)
      (_, rawDValMut) <- expectRawDig "raw reads valMut" (CG.hashRawReads rawRefsValMut)
      (_, rawDKeyMut) <- expectRawDig "raw reads keyMut" (CG.hashRawReads rawRefsKeyMut)
      (_, rawDColA) <- expectRawDig "raw spec colonA" (CG.hashRawReads rawSpecColonA)
      (_, rawDColB) <- expectRawDig "raw spec colonB" (CG.hashRawReads rawSpecColonB)
      (_, rawDNulA) <- expectRawDig "raw spec nulA" (CG.hashRawReads rawSpecNulA)
      (_, rawDNulB) <- expectRawDig "raw spec nulB" (CG.hashRawReads rawSpecNulB)
      (_, rawDEmpA) <- expectRawDig "raw spec emptyA" (CG.hashRawReads rawSpecEmptyA)
      (_, rawDEmpB) <- expectRawDig "raw spec emptyB" (CG.hashRawReads rawSpecEmptyB)
      (_, rawDUtfA) <- expectRawDig "raw spec utf8A" (CG.hashRawReads rawSpecUtf8A)
      (_, rawDUtfB) <- expectRawDig "raw spec utf8B" (CG.hashRawReads rawSpecUtf8B)
      let exactRawLen3 = rawOracleLen rawRefs3
      rawMExact <- reqIO "raw reads exact limit" (CG.hashRawReadsWith exactRawLen3 rawRefs3)
      rawMMinus1 <- reqIO "raw reads exact-1" (CG.hashRawReadsWith (exactRawLen3 - 1) rawRefs3)
      rawMZero <- reqIO "raw reads limit 0" (CG.hashRawReadsWith 0 rawRefs3)
      let rawExactMatch = case rawMExact of { CG.RawReadsDigest d -> d == rawD3; _ -> False }
      -- Build checked fragments for both tag 445 (ordinary spines=True) and tag 444 (compactCheckedBody=True).
      let p4bName = T.XName 301 "paramX"
          p4bType = T.XCon "Int" []
          b4bName = T.XName 302 "bindF"
          term445 = T.XLet b4bName (T.XVarTerm p4bName) (T.XConstructor "()" [])
          term444 = T.XLet b4bName (T.XInstantiationSpine p4bName []) (T.XConstructor "()" [])
          encRefList = Structure.toList (Structure.toPair Structure.toText Structure.toText)
      frag445 <- expect (Open.check envB2b [(p4bName, p4bType)] term445)
      frag444 <- expect (Open.check envB2b [(p4bName, p4bType)] term444)
      let rawVal445Dig = Open.encodeCheckedRaw (encRefList (CG.rawPayloadRefs rawM3 rawRefs3)) "raw" "g445" frag445
          rawVal445Leg = Open.encodeCheckedRaw (encRefList rawRefs3) "raw" "g445" frag445
          rawVal444Dig = Open.encodeCheckedRaw (encRefList (CG.rawPayloadRefs rawM3 rawRefs3)) "raw" "g444" frag444
          rawVal444Leg = Open.encodeCheckedRaw (encRefList rawRefs3) "raw" "g444" frag444
          rawVal445Forged = Open.encodeCheckedRaw (encRefList [(Open.rawReadsDigestKey, sha3B2b)]) "raw" "g445" frag445
          rawVal445Upper = Open.encodeCheckedRaw (encRefList [(Open.rawReadsDigestKey, upperSha)]) "raw" "g445" frag445
          rawVal445Short = Open.encodeCheckedRaw (encRefList [(Open.rawReadsDigestKey, shortSha)]) "raw" "g445" frag445
          rawVal445Extra = Open.encodeCheckedRaw (encRefList [(Open.rawReadsDigestKey, rawD3), head rawRefs3]) "raw" "g445" frag445
          rawVal445Second = Open.encodeCheckedRaw (encRefList [head rawRefs3, (Open.rawReadsDigestKey, rawD3)]) "raw" "g445" frag445
          rawVal445Dup = Open.encodeCheckedRaw (encRefList [(Open.rawReadsDigestKey, rawD3), (Open.rawReadsDigestKey, rawD3)]) "raw" "g445" frag445
          isTag expected val = case val of
            Wire.VNode 425 [_, Wire.VNode tag _] -> tag == expected
            _ -> False
          encRaw4b1 val = reqIO "encode 4b1 raw" (G.encodeHashedUsing Wire.indexedTextLimits val)
          decRaw4b1 expectedMode (dig, bs) refs grp expParams frag = do
            res <- Open.decodeTrustedIdsWithModeFrom expectedMode (pure (T.Right bs)) dig refs "raw" grp envB2b expParams [(V.fromInt 302, "bindF")]
            pure $ case res of
              T.Right loaded -> P.eqString (Open.fingerprint loaded) (Open.fingerprint frag)
              T.Left _ -> False
          decRaw4b1Fail expectedMode (dig, bs) refs grp expParams = do
            res <- Open.decodeTrustedIdsWithModeFrom expectedMode (pure (T.Right bs)) dig refs "raw" grp envB2b expParams [(V.fromInt 302, "bindF")]
            pure $ case res of { T.Left _ -> True; T.Right _ -> False }
      enc445Dig <- encRaw4b1 rawVal445Dig
      enc445Leg <- encRaw4b1 rawVal445Leg
      enc444Dig <- encRaw4b1 rawVal444Dig
      enc444Leg <- encRaw4b1 rawVal444Leg
      enc445Forged <- encRaw4b1 rawVal445Forged
      enc445Upper <- encRaw4b1 rawVal445Upper
      enc445Short <- encRaw4b1 rawVal445Short
      enc445Extra <- encRaw4b1 rawVal445Extra
      enc445Second <- encRaw4b1 rawVal445Second
      enc445Dup <- encRaw4b1 rawVal445Dup
      ok445Dig <- decRaw4b1 (T.Just rawD3) enc445Dig rawRefs3 "g445" [(V.fromInt 301, "paramX", p4bType)] frag445
      ok445LegInDig <- decRaw4b1 (T.Just rawD3) enc445Leg rawRefs3 "g445" [(V.fromInt 301, "paramX", p4bType)] frag445
      ok445LegInLeg <- decRaw4b1 T.Nothing enc445Leg rawRefs3 "g445" [(V.fromInt 301, "paramX", p4bType)] frag445
      ok444Dig <- decRaw4b1 (T.Just rawD3) enc444Dig rawRefs3 "g444" [(V.fromInt 301, "paramX", p4bType)] frag444
      ok444Leg <- decRaw4b1 (T.Just rawD3) enc444Leg rawRefs3 "g444" [(V.fromInt 301, "paramX", p4bType)] frag444
      rej445DigInLeg <- decRaw4b1Fail T.Nothing enc445Dig rawRefs3 "g445" [(V.fromInt 301, "paramX", p4bType)]
      rej445Forged <- decRaw4b1Fail (T.Just rawD3) enc445Forged rawRefs3 "g445" [(V.fromInt 301, "paramX", p4bType)]
      rej445Upper <- decRaw4b1Fail (T.Just upperSha) enc445Upper [(Open.rawReadsDigestKey, upperSha)] "g445" [(V.fromInt 301, "paramX", p4bType)]
      rej445Short <- decRaw4b1Fail (T.Just shortSha) enc445Short [(Open.rawReadsDigestKey, shortSha)] "g445" [(V.fromInt 301, "paramX", p4bType)]
      rej445Extra <- decRaw4b1Fail (T.Just rawD3) enc445Extra rawRefs3 "g445" [(V.fromInt 301, "paramX", p4bType)]
      rej445Second <- decRaw4b1Fail (T.Just rawD3) enc445Second rawRefs3 "g445" [(V.fromInt 301, "paramX", p4bType)]
      rej445Dup <- decRaw4b1Fail (T.Just rawD3) enc445Dup rawRefs3 "g445" [(V.fromInt 301, "paramX", p4bType)]
      rej445WrongParam <- decRaw4b1Fail (T.Just rawD3) enc445Dig rawRefs3 "g445" [(V.fromInt 301, "wrongParam", p4bType)]
      rej444WrongLen <- decRaw4b1Fail (T.Just rawD3) enc444Dig rawRefs3 "g444" []
      check "Slice 4B-1 RawReadsDigest 3-way compat, special-char framing, framing-limit fallback, tag 444/445 parity, and strict forgery/downgrade rejection"
        (isRawLegacy rawM0 &&
         isRawLegacy rawM1 &&
         not (isRawLegacy rawM2) &&
         not (isRawLegacy rawM3) &&
         rawD2 /= rawD3 &&
         rawD3 /= rawDReord &&
         rawD3 /= rawDValMut &&
         rawD3 /= rawDKeyMut &&
         rawDColA /= rawDColB &&
         rawDNulA /= rawDNulB &&
         rawDEmpA /= rawDEmpB &&
         rawDUtfA /= rawDUtfB &&
         rawExactMatch &&
         isRawLegacy rawMMinus1 &&
         isRawLegacy rawMZero &&
         isTag 445 rawVal445Dig &&
         isTag 444 rawVal444Dig &&
         ok445Dig && ok445LegInDig && ok445LegInLeg &&
         ok444Dig && ok444Leg &&
         rej445DigInLeg && rej445Forged && rej445Upper && rej445Short &&
         rej445Extra && rej445Second && rej445Dup &&
         rej445WrongParam && rej444WrongLen)
      -- EvidenceTable multi-goal/multi-scope interleaving, readsMemo length/content isolation, and trial=True non-read/non-install.
      let goal4bInt = goalB2b
          goal4bBool = T.XCon "EqDict" [T.XCon "Bool" []]
          dictBoolA = T.XName 43 "dictBool"
          dictBoolB = T.XName 100 "dictBool"
          syms4b = D.symbolsWithKeys
            [ ("ownerA", "stable:ownerA", False),
              ("ownerB", "stable:ownerB", False),
              ("dictInt", "stable:dictInt", False),
              ("dictBool", "stable:dictBool", False)
            ]
          scope4b = Source.declarationScope syms4b (V.indices (D.symbolNodes syms4b)) [] []
          slots4bA = Source.GroupSlots scope4b [V.fromInt 0] [] [V.fromInt 2, V.fromInt 3]
          slots4bB = Source.GroupSlots scope4b [V.fromInt 1] [] [V.fromInt 2, V.fromInt 3]
          candBoolA = Boundary.Candidate T.InstanceEvidence dictBoolA goal4bBool
          candBoolB = Boundary.Candidate T.InstanceEvidence dictBoolB goal4bBool
          deps4bA = (CG.groupKey CG.ScopeQuery slots4bA, sha1B2b) : dataEdges2
          deps4bB = (CG.groupKey CG.ScopeQuery slots4bB, sha1B2b) : dataEdges2
          deps4bDiffLen = (CG.groupKey CG.ScopeQuery slots4bB, sha1B2b) : take 1 dataEdges2
          batch4bA = Boundary.RequestBatch [candA, candBoolA] [(0, goal4bInt), (1, goal4bBool)]
          batch4bB = Boundary.RequestBatch [candB, candBoolB] [(0, goal4bInt), (1, goal4bBool)]
      sess4bRaw <- reqIO "begin 4b1 ev table session" (G.beginMemory "4b1-ev-table")
      let sess4b0 = seedInputs (deps4bA ++ [head deps4bB]) sess4bRaw
      (ansT1, edgesT1, sess4b1, evTab1) <- reqIO "evTable 4bA"
        (CG.resolveRequestsBatchTable CG.evidenceReadsFramingLimit CG.emptyEvidenceTable False envB2b slots4bA deps4bA sha1B2b batch4bA sess4b0)
      (ansT2, edgesT2, sess4b2, evTab2) <- reqIO "evTable 4bB multi-goal hit"
        (CG.resolveRequestsBatchTable CG.evidenceReadsFramingLimit evTab1 False envB2b slots4bB deps4bB sha1B2b batch4bB sess4b1)
      (ansT3, edgesT3, sess4b3, evTab3) <- reqIO "evTable diff-len reads miss"
        (CG.resolveRequestsBatchTable CG.evidenceReadsFramingLimit evTab2 False envB2b slots4bB deps4bDiffLen sha1B2b batch4bB sess4b2)
      (ansTTrialEmpty, edgesTTrialEmpty, _, evTabTrialEmpty) <- reqIO "evTable trial non-install"
        (CG.resolveRequestsBatchTable CG.evidenceReadsFramingLimit CG.emptyEvidenceTable True envB2b slots4bA deps4bA sha1B2b batch4bA sess4b0)
      (ansTrialBase, edgesTrialBase, _, _) <- reqIO "evTable trial no-memo baseline"
        (CG.resolveRequestsBatchWith CG.evidenceReadsFramingLimit T.Nothing True envB2b slots4bA deps4bA batch4bA sess4b0)
      let refs4bA = CG.evidencePayloadReads deps4bA
          refLen4bA = fromIntegral (length refs4bA) :: P.Int
          seedLegacyEntry = CG.ReadsDigestEntry sha1B2b refLen4bA refs4bA CG.EvidenceReadsLegacy
          seededLegacyTab = CG.EvidenceTable 0 [] [seedLegacyEntry]
          full8Entries =
            [ CG.ReadsDigestEntry ("pad-scope-" `P.concatString` P.showInt k) refLen4bA refs4bA (CG.EvidenceReadsDigest sha2B2b)
            | k <- [1 .. 8 :: P.Int]
            ]
          full8Tab = CG.EvidenceTable 0 [] full8Entries
          sameReadsEntry (CG.ReadsDigestEntry s1 l1 r1 m1) (CG.ReadsDigestEntry s2 l2 r2 m2) =
            P.eqString s1 s2 && l1 == l2 && r1 == r2 && CG.sameEvidenceReadsMode m1 m2
      (ansTTrialSeeded, edgesTTrialSeeded, _, evTabTrialSeeded) <- reqIO "evTable trial ignores pre-seeded legacy mode"
        (CG.resolveRequestsBatchTable CG.evidenceReadsFramingLimit seededLegacyTab True envB2b slots4bA deps4bA sha1B2b batch4bA sess4b0)
      (ansTTrialFull8, edgesTTrialFull8, _, evTabTrialFull8) <- reqIO "evTable trial preserves full 8 readsMemo"
        (CG.resolveRequestsBatchTable CG.evidenceReadsFramingLimit full8Tab True envB2b slots4bA deps4bA sha1B2b batch4bA sess4b0)
      -- Confirm the pre-seeded legacy entry really differs from digest mode (via framingLimit=0 legacy baseline).
      (_, edgesTrialLegacyBase, _, _) <- reqIO "evTable trial legacy baseline"
        (CG.resolveRequestsBatchWith 0 T.Nothing True envB2b slots4bA deps4bA batch4bA sess4b0)
      let CG.EvidenceTable evCnt1 _ _ = evTab1
          CG.EvidenceTable evCntTrial evBucketsTrial evReadsTrial = evTabTrialEmpty
          CG.EvidenceTable evCntSeeded evBucketsSeeded evReadsSeeded = evTabTrialSeeded
          CG.EvidenceTable evCntFull8 evBucketsFull8 evReadsFull8 = evTabTrialFull8
          bothMatch ans p1 p2 = case ans of
            [(0, T.Just t1), (1, T.Just t2)] -> eqXTerm t1 p1 && eqXTerm t2 p2
            _ -> False
      -- RebuiltMemo EmptyScope pinning + ContractHashTable parity with G.hashValue.
      (empDig0, rMemo1) <- reqIO "rebuilt empty 0" (CG.hashRebuiltMemo True CG.emptyRebuiltMemo (Wire.VNode 422 []))
      rMemoAfter50 <- foldM
        (\m k -> do
          let v = Wire.VNode 422 [Wire.VText ("scope-" `P.concatString` P.showInt k)]
          (_, m') <- reqIO "rebuilt non-empty" (CG.hashRebuiltMemo False m v)
          pure m')
        rMemo1
        [1 .. 50 :: P.Int]
      (empDig1, _) <- reqIO "rebuilt empty still pinned" (CG.hashRebuiltMemo True rMemoAfter50 (Wire.VNode 422 []))
      let cValA = Wire.VNode 410 [Wire.VText "contract-A", Wire.VInt 1]
          cValB = Wire.VNode 410 [Wire.VText "contract-B", Wire.VInt 2]
      cDirectA <- reqIO "direct hash A" (G.hashValue cValA)
      cDirectB <- reqIO "direct hash B" (G.hashValue cValB)
      (cTabA1, cTab1) <- reqIO "table hash A1" (CG.hashContractTable CG.emptyContractHashTable cValA)
      (cTabB1, cTab2) <- reqIO "table hash B1" (CG.hashContractTable cTab1 cValB)
      (cTabA2, _) <- reqIO "table hash A2 hit" (CG.hashContractTable cTab2 cValA)
      -- P1-2 differential tests on warmed ContractHashTable and RebuiltMemo:
      -- invalid tag / deep / wide with undefined tails must match direct planner error order.
      let nestNode 0 leaf = leaf
          nestNode d leaf = Wire.VNode 422 [nestNode (d - 1) leaf]
          badTagLate = Wire.VNode (-1) [error "late"]
          badTagWithSib = Wire.VNode 422 [Wire.VNode (-1) [error "late"], error "sib"]
          deep17BadTail = Wire.VNode 422 [nestNode 17 (Wire.VNode (-1) [error "late"]), error "tail"]
          wide100BadTail = Wire.VNode 422 (replicate 100 (Wire.VInt 7) ++ [Wire.VNode (-1) [error "late"], error "tail"])
          deep10RebuiltBadTail = Wire.VNode 422 [nestNode 10 (Wire.VNode (-1) [error "late"]), error "tail"]
          wide70RebuiltBadTail = Wire.VNode 422 (replicate 70 (Wire.VText "x") ++ [Wire.VNode (-1) [error "late"], error "tail"])
          lazyIntBeforeBadTag = Wire.VNode 422 [Wire.VInt (error "early"), Wire.VNode (-1) []]
          lazyBitsBeforeBadTag = Wire.VNode 422 [Wire.VBits (error "early"), Wire.VNode (-1) []]
          secondIntForcesFirst = Wire.VNode 422 [Wire.VInt (error "first-int"), Wire.VInt (error "second-int")]
          secondBitsForcesFirst = Wire.VNode 422 [Wire.VBits (error "first-bits"), Wire.VBits (error "second-bits")]
          crossBitsThenInt = Wire.VNode 422 [Wire.VBits (error "lazy-bits"), Wire.VInt (error "lazy-int")]
          expectSameErr :: T.Either P.String a -> T.Either P.String b -> Bool
          expectSameErr a b = case (a, b) of
            (T.Left ma, T.Left mb) -> P.eqString ma mb
            _ -> False
          catchFirstError :: IO a -> IO (Either String ())
          catchFirstError act = do
            r <- try (act >>= evaluate)
            pure $ case r of
              Left (ErrorCall msg) -> Left msg
              Right _ -> Right ()
          sameBoom :: String -> IO a -> IO b -> IO Bool
          sameBoom want actA actB = do
            ea <- catchFirstError actA
            eb <- catchFirstError actB
            pure (ea == Left want && eb == Left want)
      contractDiffOk <- foldM
        (\acc val -> do
          rTab <- CG.hashContractTable cTab2 val
          rDir <- G.hashValue val
          pure (acc && expectSameErr rTab rDir))
        True
        [badTagLate, badTagWithSib, deep17BadTail, wide100BadTail, lazyIntBeforeBadTag, lazyBitsBeforeBadTag]
      rebuiltDiffOk <- foldM
        (\acc val -> do
          rTab <- CG.hashRebuiltMemo False rMemoAfter50 val
          rDir <- CG.hashRebuiltValue val
          pure (acc && expectSameErr rTab rDir))
        True
        [badTagLate, badTagWithSib, deep10RebuiltBadTail, wide70RebuiltBadTail, lazyIntBeforeBadTag, lazyBitsBeforeBadTag]
      cBoomInt <- sameBoom "first-int" (CG.hashContractTable cTab2 secondIntForcesFirst) (G.hashValue secondIntForcesFirst)
      cBoomBits <- sameBoom "first-bits" (CG.hashContractTable cTab2 secondBitsForcesFirst) (G.hashValue secondBitsForcesFirst)
      cBoomCross <- sameBoom "lazy-int" (CG.hashContractTable cTab2 crossBitsThenInt) (G.hashValue crossBitsThenInt)
      check "Slice 4B-1 EvidenceTable trial isolation (empty/seeded/full-8/no-memo edges), RebuiltMemo/ContractHashTable parity, and warmed strict error-order & deferred-scalar differential checks"
        (bothMatch ansT1 proofA (T.XVarTerm dictBoolA) &&
         bothMatch ansT2 proofB (T.XVarTerm dictBoolB) &&
         bothMatch ansT3 proofB (T.XVarTerm dictBoolB) &&
         bothMatch ansTTrialEmpty proofA (T.XVarTerm dictBoolA) &&
         bothMatch ansTTrialSeeded proofA (T.XVarTerm dictBoolA) &&
         bothMatch ansTTrialFull8 proofA (T.XVarTerm dictBoolA) &&
         map snd edgesT1 == map snd edgesT2 &&
         map snd edgesT2 /= map snd edgesT3 &&
         edgesTTrialEmpty == edgesTrialBase &&
         edgesTTrialSeeded == edgesTrialBase &&
         edgesTTrialFull8 == edgesTrialBase &&
         edgesTrialBase /= edgesTrialLegacyBase &&
         evCnt1 == 2 &&
         evCntTrial == 0 && null evBucketsTrial && null evReadsTrial &&
         evCntSeeded == 0 && null evBucketsSeeded &&
         length evReadsSeeded == 1 && all (uncurry sameReadsEntry) (zip evReadsSeeded [seedLegacyEntry]) &&
         evCntFull8 == 0 && null evBucketsFull8 &&
         length evReadsFull8 == 8 && all (uncurry sameReadsEntry) (zip evReadsFull8 full8Entries) &&
         empDig0 == empDig1 &&
         cTabA1 == cDirectA &&
         cTabB1 == cDirectB &&
         cTabA2 == cDirectA &&
         cTabA1 /= cTabB1 &&
         contractDiffOk &&
         rebuiltDiffOk &&
         cBoomInt &&
         cBoomBits &&
         cBoomCross)
  putStrLn "PASS P0-1/2/3 mixed-scope Prepared keys, lossless internal wire tags and local evidence barriers (incl. Slice A2+A3+A4+A5+A6+A7+A8+A9+A10+A11+A12+A13+A14+A15+A16+A17+A18+A19+A20+B2b+B2c+4B1)"
