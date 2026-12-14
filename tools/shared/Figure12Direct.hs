-- Test-only direct host entry. Never translates implementation or guest source.
-- Fixture data comes from the fail-closed decoder of the maintained legacy suite.
module Main where
import qualified Prelude as P
import Prelude
import qualified Data.List as L
import qualified Data.Set as Set
import qualified Data.Map.Strict as Map
import qualified System.Environment as Env
import qualified System.Exit as Exit
import qualified System.IO as IO
import qualified System.Timeout as Timeout
import qualified Control.Exception as Exception
import qualified Bootstrap.IndexVec as V
import qualified MLF.Host.Base as H
import qualified Bootstrap.Types as T
import qualified Bootstrap.Parser as Parser
import qualified Bootstrap.Desugar as Desugar
import qualified Bootstrap.Compiler as C
import qualified Bootstrap.X.Parser as XP
import qualified Bootstrap.X.Check as XC
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Type as XT
import qualified Bootstrap.X.Syntax as XS
import qualified Package.Json as J

list :: [] a -> [a]
list [] = []
list ((:) x xs) = x:list xs
mlist :: [a] -> [] a
mlist = foldr (:) []
text = H.unpack . J.text
field key = J.get (H.literal key)
items key = list . J.values . field key
str key = text . field key
boolean key = J.bool . field key
right :: T.Either H.String a -> IO a
right (T.Left e) = fail (H.unpack e)
right (T.Right x) = return x
ensure True _ = return ()
ensure False s = fail s
pairs = map pair . list . J.values where
  pair x = case list (J.values x) of
    [a,b] -> (text a,text b)
    _ -> error "fixture pair arity"

-- Only trusted, unlexable compiler-generated syntax hooks are constants.
-- Ordinary source variables with the same basenames remain paper assumptions.
referenceFreeNames :: H.String -> Set.Set String
referenceFreeNames x =
  if H.unpack x `elem`
       ["$MLF.Primitive.fromString", "$MLF.Primitive.>>=", "$MLF.Primitive.>>",
        "$MLF.Primitive.fail", "$MLF.Primitive.=="]
  then Set.empty else Set.singleton (H.unpack x)

-- Same structural free-name contract as Tests.Figure12.freeNames, including
-- sorted set order, constructors excluded and right-biased signature bindings.
freeNames :: T.SExpr -> Set.Set String
freeNames expression = case expression of
  T.SSourceDefinition body -> freeNames body
  T.SCallSite _ _ body -> freeNames body
  T.SVar x -> referenceFreeNames x
  T.SLocalUse _ -> error "Figure12 signature oracle received SLocalUse"
  T.SLocalLambda _ _ _ -> error "Figure12 signature oracle received SLocalLambda"
  T.SLocalLet _ _ _ -> error "Figure12 signature oracle received SLocalLet"
  T.SLocalRec _ _ -> error "Figure12 signature oracle received SLocalRec"
  T.SGlobal _ _ -> error "Figure12 signature oracle received a resolved global"
  T.SDeclScope _ _ -> error "Figure12 signature oracle received a declaration scope"
  T.SGivenScope _ _ -> error "Figure12 signature oracle received a given scope"
  T.SApplyDictionaries _ _ -> error "Figure12 signature oracle received a dictionary application"
  T.SBindDictionaries _ _ -> error "Figure12 signature oracle received dictionary binders"
  T.SWantedScope _ _ -> error "Figure12 signature oracle received resolved evidence"
  T.SWantedRefs _ _ -> error "Figure12 signature oracle received resolved evidence"
  T.SConstructor _ -> Set.empty
  T.SLam x _ b -> Set.delete (H.unpack x) (freeNames b)
  T.SApp a b -> Set.union (freeNames a) (freeNames b)
  T.SLet x a b -> Set.union (freeNames a) (Set.delete (H.unpack x) (freeNames b))
  T.SAnn a _ -> freeNames a
  T.SSignature a _ -> freeNames a
  T.SIntLit _ -> Set.empty
  T.SDoubleLit _ -> Set.empty
  T.SBoolLit _ -> Set.empty
  T.SStringLit _ -> Set.empty
  T.SPrimitive _ -> Set.empty
  T.SWanted _ candidates -> Set.fromList [H.unpack n | (,) _ n <- list candidates]
  T.SChecked _ a -> freeNames a
  T.SEquations equations -> Set.unions
    [(freeNames body Set.\\ Set.unions (map bound (list ps))) `Set.union`
       Set.unions (map references (list ps)) | (,) ps body <- list equations]
  T.SDo _ _ -> freeNames (Desugar.desugarDo expression)
  T.SSharedBind pattern action continuation binding failure -> Set.unions
    [freeNames action, freeNames continuation Set.\\ bound pattern,
     freeNames binding, freeNames failure, references pattern]
  T.SInfixChain headExpr items -> Set.unions
    (freeNames headExpr :
      [Set.union (if isCon then Set.empty else referenceFreeNames op) (freeNames rhs)
      | (,) (T.SInfixItem op isCon _) rhs <- list items])
  T.SLeftSection lhs (T.SInfixItem op isCon _) ->
    Set.union (freeNames lhs) (if isCon then Set.empty else referenceFreeNames op)
  T.SRightSection (T.SInfixItem op isCon _) rhs ->
    Set.union (if isCon then Set.empty else referenceFreeNames op) (freeNames rhs)
  T.SUnaryNeg inner -> freeNames inner
  T.SRecordConstruct _ fields -> Set.unions [freeNames val | (,) _ val <- list fields]
  T.SRecordUpdate base fields -> Set.unions (freeNames base : [freeNames val | (,) _ val <- list fields])
  T.SGuard cond thn els -> Set.unions [freeNames cond, freeNames thn, freeNames els]
  T.SGuardFail -> Set.empty
  T.SFixityScope _ body -> freeNames body
  T.SLetRec ds b -> Set.unions (freeNames b:[freeNames a | (,,) _ _ a <- list ds])
    Set.\\ Set.fromList [H.unpack n | (,,) n _ _ <- list ds]
  T.SCase a bs -> Set.union (freeNames a) (Set.unions
    [(freeNames b Set.\\ bound p) `Set.union` references p | T.SAlternative p b <- list bs])
  where
    bound (T.SLocalConstructorPattern _ _) = error "Figure12 signature oracle received SLocalConstructorPattern"
    bound (T.SLocalVariablePattern _) = error "Figure12 signature oracle received SLocalVariablePattern"
    bound (T.SLocalAsPattern _ _) = error "Figure12 signature oracle received SLocalAsPattern"
    bound (T.SLocalAnnotatedPattern _ _) = error "Figure12 signature oracle received SLocalAnnotatedPattern"
    bound (T.SConstructorPattern _ ns) = Set.fromList [H.unpack n | T.Just n <- list ns]
    bound (T.SDefaultPattern n) = case n of T.Just x -> Set.singleton (H.unpack x); T.Nothing -> Set.empty
    bound (T.SNestedPattern _ ps) = Set.unions (map bound (list ps))
    bound (T.SAnnotatedPattern n _) = Set.singleton (H.unpack n)
    bound (T.SIntPattern _) = Set.empty
    bound (T.SStringPattern _) = Set.empty
    bound (T.SBoolPattern _) = Set.empty
    bound (T.SOverloadedStringPattern _ _ _) = Set.empty
    bound (T.SIndexedStringPattern _ _ _) = Set.empty
    bound (T.SAsPattern n p) = Set.insert (H.unpack n) (bound p)
    bound (T.SLazyPattern p) = bound p
    bound (T.SInfixPatternChain headPat items) =
      Set.unions (bound headPat : [bound p | (,) _ p <- list items])
    bound (T.SRecordPattern _ fields) = Set.unions [bound p | (,) _ p <- list fields]
    references (T.SLocalConstructorPattern _ _) = error "Figure12 signature oracle received SLocalConstructorPattern"
    references (T.SLocalVariablePattern _) = error "Figure12 signature oracle received SLocalVariablePattern"
    references (T.SLocalAsPattern _ _) = error "Figure12 signature oracle received SLocalAsPattern"
    references (T.SLocalAnnotatedPattern _ _) = error "Figure12 signature oracle received SLocalAnnotatedPattern"
    references (T.SIndexedStringPattern _ _ _) =
      error "Figure12 signature oracle received a resolved string pattern"
    references (T.SOverloadedStringPattern _ equality conversion) =
      Set.union (referenceFreeNames equality) (referenceFreeNames conversion)
    references (T.SNestedPattern _ ps) = Set.unions (map references (list ps))
    references (T.SAsPattern _ p) = references p
    references (T.SLazyPattern p) = references p
    references (T.SInfixPatternChain headPat items) =
      Set.unions (references headPat : [references p | (,) _ p <- list items])
    references (T.SRecordPattern _ fields) = Set.unions [references p | (,) _ p <- list fields]
    references _ = Set.empty

-- The direct visitor is independent of the maintained guest visitor. These
-- controls enforce its source-only phase boundary without trusting ID hints.
oracleControls :: [(String, IO ())]
oracleControls =
  let t = H.literal
      slot = V.fromInt 7
      variable = T.SVar . t
      indexed = T.SIndexedStringPattern (T.ScalarString (t "text"))
        (T.DeclRef slot (t "eq")) (T.LexicalRef (t "from"))
      match pattern = T.SCase (variable "scrutinee")
        [T.SAlternative pattern (variable "body")]
      legacy equality conversion = T.SOverloadedStringPattern
        (T.ScalarString (t "text")) (t equality) (t conversion)
      positive label expression expected =
        (label, ensure (Set.toAscList (freeNames expression) == expected) label)
      reject label expression reason = (label, do
        result <- Exception.try (Exception.evaluate (Set.size (freeNames expression)))
          :: IO (Either Exception.ErrorCall Int)
        case result of
          Left failure -> ensure (reason `L.isInfixOf` Exception.displayException failure)
            "source-only oracle rejected at the wrong boundary"
          Right _ -> fail "source-only oracle accepted a resolved node")
      rejectPattern label expression =
        reject label expression "Figure12 signature oracle received a resolved string pattern"
  in
    [ positive "lexical-binder" (T.SLam (t "bound") T.Nothing
        (T.SApp (variable "bound") (variable "free"))) ["free"]
    , positive "legacy-pattern" (match (legacy "eq" "from")) ["body", "eq", "from", "scrutinee"]
    , positive "builtin-pattern" (match (legacy "$MLF.Primitive.==" "$MLF.Primitive.fromString"))
        ["body", "scrutinee"]
    , positive "legacy-evidence" (T.SWanted (t "wanted")
        [(,) T.GivenEvidence (t "local"), (,) T.InstanceEvidence (t "instance")]) ["instance", "local"]
    , reject "resolved-global" (T.SLam (t "hint") T.Nothing (T.SGlobal slot (t "hint")))
        "Figure12 signature oracle received a resolved global"
    , reject "declaration-scope" (T.SDeclScope [slot] (variable "free"))
        "Figure12 signature oracle received a declaration scope"
    , reject "given-scope" (T.SGivenScope [] (variable "free"))
        "Figure12 signature oracle received a given scope"
    , reject "wanted-scope" (T.SWantedScope (t "wanted") (T.CandidateEnvironment (T.ModuleScope (V.fromInt 5)) []))
        "Figure12 signature oracle received resolved evidence"
    , reject "wanted-refs" (T.SWantedRefs (t "wanted") [(,) T.GivenEvidence (T.LexicalRef (t "local")),
        (,) T.InstanceEvidence (T.DeclRef slot (t "hint"))])
        "Figure12 signature oracle received resolved evidence"
    , rejectPattern "indexed-pattern" (match indexed)
    , rejectPattern "nested-indexed-pattern" (match (T.SNestedPattern (t "Wrap")
        [T.SAsPattern (t "whole") (T.SLazyPattern indexed)]))
    , rejectPattern "indexed-equation" (T.SEquations [(,) [indexed] (variable "body")])
    , rejectPattern "indexed-shared-bind" (T.SSharedBind indexed (variable "action")
        (variable "continuation") (variable "binding") (variable "failure"))
    ]

assumptions fixture c = do
  e <- right (Parser.parseExpr (H.literal (str "id" c)) (H.literal (str "expression" c)))
  let env = reverse (pairs (field "signatures" fixture) ++ pairs (field "local_signatures" c))
  mapM (\n -> maybe (fail ("fixture has no signature for " ++ n)) (\s -> return (n,s)) (lookup n env))
    (Set.toAscList (freeNames e))
program fixture c = do
  ss <- assumptions fixture c
  return (foldr (\(n,s) b -> "\\(" ++ n ++ " :: " ++ s ++ ") ->\n" ++ b) (str "expression" c) ss)
checkOutput result = do
  parsed <- right (XP.parseTerm (H.literal "<Figure12 xMLF>") (Pretty.prettyTerm (C.compiledTerm result)))
  ty <- right (XC.checkClosed parsed)
  ensure (XT.alphaEq ty (C.inferredType result)) "Figure12 target roundtrip changed type"
  ensure (XS.equalErased (XS.erase parsed) (XS.erase (C.compiledTerm result))) "Figure12 target roundtrip changed erasure"
compileSource source = C.compile (H.literal "<Figure12 direct host>") (H.literal source) >>= \outcome -> case outcome of
  T.Left e -> fail (H.unpack (C.prettyError e))
  T.Right result -> checkOutput result >> return result
checkCase fixture c = do
  source <- program fixture c
  outcome <- C.compile (H.literal ("<Figure12 " ++ str "id" c ++ ">")) (H.literal source)
  case outcome of
    T.Left e -> do
      ensure (not (boolean "expected_acceptance" c)) (H.unpack (C.prettyError e))
      ensure (case C.phase e of T.Inference -> True; _ -> False) "wrong rejection phase"
      let protected = str "id" c `elem` ["A8","E1a"]
          reason = if protected then "cannot raise a protected type variable" else "type constructor mismatch:"
          diagnostic = H.unpack (C.diagnostic e)
      ensure (reason `L.isInfixOf` diagnostic) ("wrong rejection reason: " ++ diagnostic)
      ensure (protected || ("Bool" `L.isInfixOf` diagnostic && "Int" `L.isInfixOf` diagnostic && not ("Con \"" `L.isInfixOf` diagnostic))) "expected Int/Bool conflict"
    T.Right result -> ensure (boolean "expected_acceptance" c) "expected rejection" >> checkOutput result
xtype j = case list (J.values j) of
  [tag] | text tag == "XBot" -> T.XBot
  [tag,v] | text tag == "XVar" -> T.XVar (variable v)
  [tag,a,b] | text tag == "XArrow" -> T.XArrow (xtype a) (xtype b)
  [tag,v,a,b] | text tag == "XForall" -> T.XForall (variable v) (xtype a) (xtype b)
  _ -> error "unsupported fixture XType data"
  where variable v = case list (J.values v) of
          [tag,J.Number n] | text tag == "XTyVar" -> T.XTyVar (read (H.unpack n))
          _ -> error "unsupported fixture XTyVar data"
jsonString = J.String . H.literal
jsonArray = J.Array . mlist
jsonPair (a,b) = jsonArray [jsonString a,jsonString b]
object xs = J.Object (mlist [(,) (H.literal k) v | (k,v) <- xs])
main = do
  IO.hSetBuffering IO.stdout IO.LineBuffering
  args <- Env.getArgs
  case args of
    [path,mode,request] -> do
      raw <- readFile path
      fixture <- right (J.parse (H.literal raw))
      let cases = items "cases" fixture
      ss <- fmap (L.nub . concat) (mapM (assumptions fixture) cases)
      programs <- mapM (program fixture) cases
      let keys = zipWith (\c p -> (boolean "expected_acceptance" c,p)) cases programs
          aliases = [(str "id" c,str "id" (cases !! first)) | (n,(c,k)) <- zip [0..] (zip cases keys), let Just first = L.elemIndex k keys, first < n]
          types = zip ["A1-principal", "A2-principal", "A4-result", "A4-signature"] (items "type_checks" fixture)
          oracleCases = [("oracle/" ++ label, action) | (label, action) <- oracleControls]
          signatureCases = [("assumption/" ++ show n, compileSource ("\\(" ++ a ++ " :: " ++ t ++ ") -> " ++ a) >> return ())
                           | (n,(a,t)) <- zip [0 :: Int ..] ss]
          typeCases = [("type/" ++ name, do
                        result <- compileSource (str "source" fixtureCase)
                        ensure (XT.alphaEq (C.inferredType result) (xtype (field "expected" fixtureCase))) "principal type differs")
                      | (name,fixtureCase) <- types]
          repairCases = [("repair/" ++ str "id" c, checkCase fixture c) | c <- items "repairs" fixture]
          paperCases = [("paper/" ++ str "id" c, checkCase fixture c) | c <- cases]
          registry = Map.fromList (oracleCases ++ signatureCases ++ typeCases ++ repairCases ++ paperCases)
          canonicalId name
            | Just label <- L.stripPrefix "paper/" name
            , Just original <- lookup label aliases = "paper/" ++ original
            | otherwise = name
      ensure (length cases == 43 && length (L.nub keys) == 41 && length ss == 29) "Figure12 inventory changed"
      ensure (aliases == [("A12.1","A10.1"),("E3a","A12.2")]) "Figure12 execution sharing changed"
      ensure (Map.size registry == 92) "Figure12 registry size changed"
      let emitInventory = putStrLn (H.unpack (J.render (object
            [("assumptions",jsonArray (map jsonPair ss)),("programs",jsonArray (map jsonString programs)),
             ("aliases",jsonArray (map jsonPair aliases))])))
      case mode of
        "inventory" -> emitInventory
        "batch" -> do
          selected <- fmap lines (readFile request)
          ensure (not (null selected) && length selected == length (L.nub selected)
                  && all (`Map.member` registry) selected) "invalid selected Figure12 cases"
          emitInventory
          success <- runBatch registry canonicalId Map.empty True selected
          if success then return () else Exit.exitFailure
        _ -> fail "unknown mode"
    _ -> fail "usage: figure12-direct FIXTURE.json (inventory 0 | batch REQUEST)"

runBatch registry canonicalId seen allPassed selected = case selected of
  [] -> return allPassed
  label : rest -> do
    let canonical = canonicalId label
    result <- case Map.lookup canonical seen of
      Just saved -> return saved
      Nothing -> Exception.tryJust recoverable (Timeout.timeout 120000000 (registry Map.! canonical))
    let (status, detail) = case result of
          Left failure -> ("fail", Exception.displayException failure)
          Right Nothing -> ("timeout", "case exceeded 120 seconds")
          Right (Just ()) -> ("pass", "")
        attributes = [("id",jsonString ("figure12-direct/" ++ label)),
                      ("status",jsonString status),("detail",jsonString detail)]
    putStrLn (H.unpack (J.render (object attributes)))
    runBatch registry canonicalId (Map.insert canonical result seen) (allPassed && status == "pass") rest
  where
    recoverable failure = case Exception.fromException failure :: Maybe Exception.AsyncException of
      Just _ -> Nothing
      Nothing -> Just failure
