-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Standalone independent checking. A selected closure has no operation
-- that can recover a checked package, even if every group was requested.
module Bootstrap.ArtifactAdmission
  ( Environment (..), Update (..), Rebuild (..), CheckedGroups, Package, Proof,
    readSelected, readAll, readFinal, readSource, readIdentity, readPending, readIndexed, writeIndexed,
    writeSource, writeResolvedViews, writeIdentityViews, complete, selection, groups, source, checked, binding,
  )
where

import qualified Bootstrap.ArtifactDeclarations as D
import qualified Bootstrap.ArtifactFinal as F
import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactManifest as M
import qualified Bootstrap.ArtifactOwners as O
import Bootstrap.ArtifactPair (need, attempt)
import qualified Bootstrap.ArtifactPair as P
import qualified Bootstrap.ArtifactReader as R
import qualified Bootstrap.ArtifactTypes as T
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.Data as Data
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.IntSet as S
import qualified Bootstrap.Map as Map
import qualified Bootstrap.Primitive as Prim
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.X.Check as Check
import qualified Bootstrap.X.Type as Type
import qualified Bootstrap.X.Checked as X
import MLF.Primitive

-- Supplied in module order by the independent resolver. The block and DC
-- describe the complete local contract. Imported lowered layouts extend
-- its kind environment. Presence of a layout never grants constructor use.
-- As for M.Context, providers must already have been admitted separately.
data Environment = Environment O.Block D.Declarations [DataDecl] [String] [Primitive] [Update]

-- Field selection permits one particular reconstruction, never arbitrary
-- elimination or construction. Keep this authority outside the layout.
data Rebuild = Plain | Strict | Newtype
data Update = Update String String Rebuild [(String,Bool)]

-- A proof retains the original open body, the checker's closed witness
-- and its actual declaration result, with the authorized protection bit.
data Proof = Proof G.Body X.CheckedTerm (XName,XType,Bool)
data CheckedGroups = CheckedGroups [(G.Group,[Proof])]
data Package = Package P.Complete CheckedGroups

source (Proof body _ _) = body
checked (Proof _ witness _) = witness
binding (Proof _ _ result) = result
groups (CheckedGroups rows) = rows
complete (Package pair _) = pair
selection (Package _ result) = result

data Scope = Scope [DataDecl] (Maybe X.ContextPool) !(Set String) !IntSet !(Map String (Update,DataDecl))
data Row = Row Scope G.Body
data Table = Table O.Inventory !(Map G.Root Int) !(IntMap Row)

-- Compare the entire resolved contract, including private slots, roles,
-- exact TY identities, guards and all DC fields. Do not compare digests.
-- Replaying the same contract has only its own measured allowance.
contract :: T.Budget -> O.Block -> D.Declarations -> IO (Either String (ByteArray,T.Budget))
contract budget block dc =
  T.writeLinear budget (D.put M.part (M.Part block dc []))

compareBytes :: String -> ByteArray -> Either String (ByteArray,T.Budget) -> IO ()
compareBytes message original candidate = case candidate of
  Left _ -> need (Left message)
  Right (actual,_) -> byteArrayEqual original actual >>= \ok -> R.require ok message

data Layouts = PerModule | PackageLayouts [DataDecl] DataEnv (Maybe X.ContextPool)

-- One complete checked layout environment for the entire compilation
-- unit. Constructor and primitive authority stays local to each module.
prepareLayouts _ Nothing budget = ioReturn (PerModule,budget)
prepareLayouts origin (Just declarations) budget = do
  after <- account origin budget (D.put (D.list D.declaration) declarations)
  case origin of
    Fresh _ -> do
      ds <- need (Data.validateDeclarations declarations)
      ioReturn (PackageLayouts declarations ds Nothing,after)
    _ -> do
      (ds,pool) <- need (X.singleContext declarations)
      ioReturn (PackageLayouts declarations ds (Just pool),after)

validateScope :: Layouts -> Environment -> Either String Scope
validateScope layouts (Environment (O.Block _ members) (D.Declarations _ _ _ own _) imported cs ps updates) = do
  (declarations,ds,pool) <- case layouts of
    PerModule -> do
      let declarations = append imported own
      (ds,pool) <- X.singleContext declarations
      Right (declarations,ds,Just pool)
    PackageLayouts all ds pool -> do
      ensure (null imported) "mixed artifact layout scopes"
      Right (all,ds,pool)
  let validate item = case item of
        O.Shared _ O.Nominal -> Right ()
        O.Shared _ (O.Scheme ty _) -> Check.termType ds Map.empty ty
        O.Private _ _ ty _ -> Check.termType ds Map.empty ty
        O.Entry ty _ -> Check.termType ds Map.empty ty
  _ <- traverseEither validate members
  _ <- traverseEither (Data.lookupConstructor ds) cs
  let add index u@(Update name _ kind bits) = do
        (d,ctor) <- Data.lookupConstructor ds name
        ensure (not (Map.member compareString name index) && any snd bits &&
                length bits == length (Data.constructorFields ctor)) "artifact record authority"
        case kind of
          Newtype -> ensure (length bits == 1) "artifact newtype fields"
          _ -> Right ()
        Right (Map.insert compareString name (u,d) index)
  index <- foldEither add Map.empty updates
  let scope = Scope declarations pool (Set.fromList compareString cs) (S.fromList (map Prim.primitiveCode ps)) index
  seq scope (Right scope)

data Origin = FromPair | FromSource | Fresh [T.CostRecord]

account (Fresh _) budget writer = T.measurePayload budget writer
account _ budget writer = do
  (_,after) <- T.writeLinear budget writer >>= need
  ioReturn after

prepare :: Origin -> Layouts -> T.Budget -> [Environment] -> [M.Part] -> IntMap Row -> IO (IntMap Row,T.Budget)
prepare origin layouts budget environments parts rows = case (environments,parts) of
  ([],[]) -> case origin of
    Fresh (_ : _) -> need (Left "artifact prefix coverage")
    _ -> ioReturn (rows,budget)
  (env@(Environment expected dc imported cs ps updates) : more,M.Part block saved bodies : rest) -> do
    next <- case origin of
      FromPair -> do
        (bytes,after) <- contract budget block saved >>= need
        match <- contract (T.replayLimit budget after) expected dc
        compareBytes "artifact checking environment" bytes match
        ioReturn after
      -- The object prefix includes Roots 1 and its one-byte v1 tag.
      -- The no-version checking payload has the same Roots and ends with
      -- the one-byte count 0 instead. No body count was visited at capture.
      Fresh [] -> need (Left "missing artifact prefix")
      Fresh (cost : _) -> case T.repeatCost cost budget of
        Just remaining -> ioReturn remaining
        Nothing -> account origin budget (D.put M.part (M.Part block saved []))
      FromSource -> account origin budget (D.put M.part (M.Part block saved []))
    let authorities = D.triple (D.list D.declaration) (D.list D.name) (D.list (D.Codec T.putWord T.getWord))
        inputs = (imported,cs,map Prim.primitiveCode ps)
    charged <- account origin next (D.put authorities inputs)
    let word = D.Codec T.putWord T.getWord
        slots = D.list (D.pair D.name word)
        rules = D.list (D.triple (D.pair D.name D.name) word slots)
        code (Update name parent kind bits) =
          let tag = case kind of
                Plain -> 0
                Strict -> 1
                Newtype -> 2
           in ((name,parent),tag,map (\(n,b) -> (n,if b then 1 else 0)) bits)
    after <- if null updates then ioReturn charged
      else account origin charged (D.put rules (map code updates))
    scope <- need (validateScope layouts env)
    let add acc (i,body) = I.insert i (Row scope body) acc
        current = foldlStrict add rows bodies
    let following = case origin of
          Fresh (_ : costs) -> Fresh costs
          _ -> origin
    seq current (prepare following layouts after more rest current)
  _ -> need (Left "artifact checking modules")

-- Walk direct constructor and primitive uses, including patterns and
-- operands of packed forms. X.Check checks kinds, arities and evidence.
permissions :: Scope -> [(XName,O.Reference)] -> XTerm -> Either String ()
permissions (Scope _ _ constructors primitives updates) ports term =
  let visible name = Set.member compareString name constructors
      wrapper (XName i _,O.Link (O.Restricted (O.Wrapper (O.Key pkg e)))) =
        Just (i,Artifact.definitionName pkg e)
      wrapper _ = Nothing
      wrappers = I.fromList (mapMaybe wrapper ports)
      blocked (XName i _) = maybe False (compose not visible) (I.lookup i wrappers)
      same (XName i _) (XName j _) = i == j
      -- Follow type applications to the actual port, never its hint.
      -- X.Check enforces fresh binders throughout the enclosing scope.
      rebuild (Update name _ kind fields) slots excluded rhs = do
        let old = S.fromList (map (\(XName i _) -> i) (append excluded (catMaybes slots)))
            -- The update let can generalize a replacement. Only the new
            -- field may instantiate it. Keep every type application for
            -- comparison across all arms, even for equal result types.
            replacement label allowed value proofs = case value of
              XTypeApp x proof -> replacement label allowed x (proof : proofs)
              XVarTerm arg@(XName i _) -> do
                ensure (allowed && not (blocked arg || S.member i old)) "artifact update field"
                Right (Just (label,(i,proofs)))
              _ -> Left "artifact update field"
            field ((label,allowed),(slot,arg)) = case slot of
              Just n -> case arg of
                XVarTerm v -> do
                  ensure (same n v) "artifact update binder"
                  Right Nothing
                _ -> Left "artifact update binder"
              Nothing -> replacement label allowed arg []
            headOK t = case t of
              XTypeApp x _ -> headOK x
              XConstructor c _ -> case kind of
                Plain -> eqString c name
                _ -> False
              XVarTerm (XName i _) -> case kind of
                Plain -> False
                _ -> maybe False (eqString name) (I.lookup i wrappers)
              _ -> False
            spine t args = case t of
              XApp f x -> spine f (x : args)
              _ -> do
                ensure (headOK t && length fields == length args) "artifact update constructor"
                traverseEither field (zip fields (zip slots args))
            prefix t binders = case t of
              XTypeAbs v bound body -> prefix body ((v,bound) : binders)
              _ -> do
                changes <- spine t []
                Right (reverse binders,sortBy (\a b -> compareString (fst a) (fst b)) (catMaybes changes))
        ensure (length fields == length slots && any isNothing slots) "artifact update shape"
        prefix rhs []
      -- Newtype matching extracts a single field, then applies a witness
      -- lambda. Neither the payload nor the witness may supply the update.
      rewrap n name field result body = case (Map.lookup compareString name updates,body) of
        (Just (u@(Update _ _ Newtype _),_),XApp (XAbs w _ rhs) (XVarTerm use)) ->
          same field result && same n use && isRight (rebuild u [Nothing] [n,w] rhs)
        _ -> False
      allowed (XAlternative pat _) = case pat of
        XDefaultPattern _ -> True
        XConstructorPattern name _ -> visible name
      arm (XAlternative pat rhs) = case pat of
        XConstructorPattern name slots -> case Map.lookup compareString name updates of
          Just (u@(Update _ parent kind _),d) -> do
            case kind of
              Newtype -> Left "artifact pattern permission"
              _ -> Right ()
            changes <- rebuild u slots [] rhs
            Right (name,parent,d,changes)
          _ -> Left "artifact pattern permission"
        _ -> Left "artifact update branch"
      -- A polymorphic failure can abstract and instantiate the panic
      -- primitive and its result. No term-level wrappers are permitted.
      termHead t = case t of
        XTypeAbs _ _ x -> termHead x
        XTypeApp x _ -> termHead x
        _ -> t
      failure parent t = case termHead t of
        XApp f (XStringTerm msg) -> case termHead f of
          XPrimitive PPanic _ -> eqString msg ("record update failed for " ++ parent)
          _ -> False
        _ -> False
      -- A hidden constructor must not be testable by adding, removing
      -- or changing one branch. Match all constructors sharing the fields.
      update alts = do
        let (arms,rest) = span (\(XAlternative pat _) -> case pat of
              XConstructorPattern _ _ -> True
              _ -> False) alts
        rows <- traverseEither arm arms
        case rows of
          [] -> Left "artifact pattern permission"
          (_,parent,d,(binders,changes)) : others -> do
            let equal (_,_,_,(bs,xs)) = case O.matchBinders binders bs of
                  Nothing -> False
                  Just proof ->
                    let match (i,ps) (j,qs) = i == j && eqList proof ps qs
                     in eqList (eqPair eqString match) changes xs
                present name = case Map.lookup compareString name updates of
                  Nothing -> False
                  Just (Update _ _ _ fs,_) -> all (\(f,_) -> fromMaybe False (lookup eqString f fs)) changes
                constructorsOf = map Data.constructorName (Data.datatypeConstructors d)
                wanted = filter present constructorsOf
                actual = map (\(name,_,_,_) -> name) rows
            ensure (all equal others && eqList eqString (sortBy compareString wanted) (sortBy compareString actual))
                   "artifact update coverage"
            if length wanted == length constructorsOf then ensure (null rest) "artifact update default"
              else case rest of
                [XAlternative (XDefaultPattern Nothing) t] -> do
                  ensure (failure parent t) "artifact update failure"
                  ensure (S.member (Prim.primitiveCode PPanic) primitives) "artifact primitive permission"
                _ -> Left "artifact update failure"
      pending xs = case xs of
        [] -> Right ()
        t : rest -> case t of
          XVarTerm n -> if blocked n then Left "artifact wrapper permission" else pending rest
          XAbs _ _ body -> pending (body : rest)
          XApp f arg -> pending (f : arg : rest)
          XTypeAbs _ _ body -> pending (body : rest)
          XTypeApp body _ -> pending (body : rest)
          XProjection _ _ -> pending rest
          XInstantiationSpine n args ->
            if blocked n then Left "artifact wrapper permission" else pending (append (map (\(_,_,x) -> x) args) rest)
          XLet n rhs body -> case rhs of
            XCase subject _ [XAlternative (XConstructorPattern c [Just f]) (XVarTerm value)] ->
              if not (visible c) && rewrap n c f value body then pending (subject : rest)
                else pending (rhs : body : rest)
            _ -> pending (rhs : body : rest)
          XLetRec defs body -> pending (append (map (\(_,_,x) -> x) defs) (body : rest))
          XCase subject _ alts ->
            if all allowed alts
              then pending (subject : append (map (\(XAlternative _ x) -> x) alts) rest)
              else do
                update alts
                pending (subject : rest)
          XWithData _ _ -> Left "artifact nested declarations"
          XIntTerm _ -> pending rest
          XDoubleTerm _ -> pending rest
          XBoolTerm _ -> pending rest
          XStringTerm _ -> pending rest
          XPrimitive p _ ->
            if S.member (Prim.primitiveCode p) primitives then pending rest
            else Left "artifact primitive permission"
          XConstructor name _ ->
            if visible name then pending rest else Left "artifact constructor permission"
   in pending [term]

-- P.readPair has already tied every ordinal and actual parameter to this
-- context and verified the schedule from the decoded free occurrences.
indexRows :: M.Context -> O.Inventory -> IntMap Row -> Either String Table
indexRows (M.Context _ _ _ _ definitions _) inventory rows = do
  let indices = Map.fromList G.compareRoot (mapIndexed (\i (M.Definition r _) -> (r,i)) definitions)
  ensure (Map.size indices == I.size rows) "artifact checking coverage"
  Right (Table inventory indices rows)

fetch :: Table -> Int -> Either String Row
fetch (Table _ _ rows) i = case I.lookup i rows of
  Nothing -> Left "missing artifact checking row"
  Just row -> Right row

-- A single reverse pass closes demands under whole recursive groups and
-- earlier groups. A provider in a different package has no local ordinal.
choose :: Table -> [G.Group] -> [G.Root] -> Either String [G.Group]
choose table@(Table _ indices _) schedule requested = do
  -- foldEither forces the Either constructor only. Force the set after
  -- each request and each member, including duplicates within a group.
  let demand next = seq next (Right next)
      seed seen root = case Map.lookup G.compareRoot root indices of
        Nothing -> Left "unknown artifact demand"
        Just i -> demand (S.insert i seen)
      mark wanted (_,ref) = case Map.lookup G.compareRoot (G.Bound ref) indices of
        Just i -> S.insert i wanted
        Nothing -> wanted
      expand wanted i = do
        Row _ (G.Body _ ps _ _) <- fetch table i
        demand (foldlStrict mark wanted ps)
      step state@(wanted,result) group =
        let members = G.groupMembers group
         in if any (\i -> S.member i wanted) members
              then do
                next <- foldEither expand wanted members
                Right (next,group : result)
              else Right state
  initial <- foldEither seed S.empty requested
  (_,selected) <- foldEither step (initial,[]) (reverse schedule)
  Right selected

scheme :: O.Contract -> Either String (XType,Bool)
scheme contract = case contract of
  O.Scheme ty flag -> Right (ty,flag)
  O.Nominal -> Left "artifact nominal value"

declared :: O.Inventory -> O.Owner -> G.Root -> Either String (XType,Bool)
declared inventory owner root = case root of
  G.Bound target -> O.resolveValue inventory owner target >>= scheme
  G.Program (O.Owner p _) -> case O.entry inventory p of
    Just (who,contract) -> do
      ensure (O.compareOwner owner who == 0) "artifact entry owner"
      scheme contract
    Nothing -> Left "missing artifact entry"

parameter :: Table -> IntSet -> O.Owner -> (XName,O.Reference) -> Either String (XName,XType)
parameter (Table inventory indices _) available owner@(O.Owner package _) (name,target) = do
  let root = G.Bound target
      O.Owner p _ = G.rootOwner root
  if eqString p package
    then case Map.lookup G.compareRoot root indices of
      Just i -> ensure (S.member i available) "unchecked artifact predecessor"
      Nothing -> Left "missing artifact predecessor"
    else Right ()
  (ty,_) <- declared inventory owner root
  Right (name,ty)

-- Wrap just one RHS. The result binder is not in scope in its own RHS.
-- Using a non-recursive let obtains the inferred type even for members
-- of a recursive group, where the checker's letrec inventory would
-- otherwise return the annotation. All peer assumptions must be proved
-- before the group can supply a single successor.
freshName :: [(XName,XType)] -> XName
freshName params =
  let taken = S.fromList (map (\(XName i _,_) -> i) params)
      find i = if S.member i taken then find (i + 1) else XName i "result"
   in find 0

prepareRow meter originals table@(Table inventory _ _) available budget i = do
  Row scope@(Scope layouts pool _ _ _) body@(G.Body root ports term _) <- need (fetch table i)
  let owner = G.rootOwner root
  (annotation,flag) <- need (declared inventory owner root)
  let original = I.lookup i originals
  expected <- case original of
    Just (_,Just ty) -> do
      R.require (Type.alphaEq annotation ty) "artifact recursive annotation"
      ioReturn ty
    _ -> ioReturn annotation
  params <- need (traverseEither (parameter table available owner) ports)
  need (permissions scope ports term)
  let binder@(XName tag _) = freshName params
      wrap (expr,result) (name,ty) =
        let next = XAbs name ty expr
            arrow = XArrow ty result
         in seq next (seq arrow (next,arrow))
      core = XLet binder term (XConstructor "()" [])
      (closed,signature) = if meter
        then (term,foldlStrict (\acc (_,ty) -> let t = XArrow ty acc in seq t t) (XCon "()" []) (reverse params))
        else foldlStrict wrap (core,XCon "()" []) (reverse params)
  -- Charge the full spine once. The canonical TY program is injective
  -- on valid inputs. Check both outputs against this already bounded
  -- shape, including all binder IDs and every type representation tag.
  next <- if meter then T.measureTypes budget [signature,expected] else do
    (_,after) <- T.encode budget [signature,expected] >>= need
    ioReturn after
  -- The inferred result need not mention a parameter. Tie the complete
  -- charged spine to the types of the actual uses in the source group.
  case original of
    Nothing -> ioReturn ()
    Just (types,_) -> R.require (eqList F.exact types (map snd params)) "final artifact parameter type"
  ioReturn ((layouts,pool,closed,signature,tag,expected,body,flag),next)

checkRow originals table available budget i = do
  ((layouts,pool,closed,signature,tag,expected,body,flag),next) <- prepareRow False originals table available budget i
  contexts <- case pool of
    Just p -> ioReturn p
    Nothing -> need (Left "missing artifact checking context")
  witness <- need (X.checkWithContexts contexts (XWithData layouts closed))
  bindings <- need (X.declarationBindings witness)
  case bindings of
    [(name@(XName n hint),actual)] -> do
      R.require (n == tag && eqString hint "result") "artifact checked name"
      R.require (F.exact signature (X.typeOf witness) && F.exact expected actual) "artifact checked type"
      ioReturn (Proof body witness (name,actual,flag),next)
    _ -> need (Left "artifact checked inventory")

walkGroups visit finish initial schedule start =
  let check available budget members acc = case members of
        [] -> ioReturn (reverse acc,budget)
        i : rest -> do
          (item,next) <- visit available budget i
          check available next rest (item : acc)
      loop installed budget pending acc = case pending of
        [] -> ioReturn (acc,budget)
        group : rest -> do
          let members = G.groupMembers group
              next = foldlStrict (\s i -> S.insert i s) installed members
              available = case group of
                G.Single _ -> installed
                G.Recursive _ -> next
          (proofs,after) <- check available budget members []
          let saved = finish acc group proofs
          seq next (seq saved (loop next after rest saved))
   in loop S.empty start schedule initial

checkGroups originals table schedule start = do
  (rev,next) <- walkGroups (checkRow originals table) (\acc group proofs -> (group,proofs) : acc) [] schedule start
  ioReturn (CheckedGroups (reverse rev),next)

-- Structural validation of the encoding of already checked source.
-- No CheckedGroups, Proof or Package can be made by this traversal.
checkPorts meter originals table schedule start =
  let visit available budget i = do
        (_,after) <- prepareRow meter originals table available budget i
        ioReturn ((),after)
   in walkGroups visit (\total _ units -> total + length units) 0 schedule start

-- Checking and structural admission must use the same trusted resolution
-- and the same decoded snapshot. No caller can substitute a second context
-- after pair validation. The continuing budget covers contracts, imported
-- layouts, permissions and each selected signature in addition to both file envelopes.
readForCheck :: Maybe M.Edges -> Maybe [G.Body] -> T.Budget -> M.Context -> [Environment] -> String -> String ->
                IO (P.Complete,Table,T.Budget)
readForCheck = readUsing Nothing

readUsing shared extra originals budget context environments ci co = do
  (pair,next) <- P.readWith extra originals budget context ci co >>= need
  preparePair shared context environments pair next

preparePair shared context environments pair next = do
  let parts = P.contents pair
  (layouts,start) <- prepareLayouts FromPair shared next
  (rows,remaining) <- prepare FromPair layouts start environments parts I.empty
  table <- need (indexRows context (P.inventory pair) rows)
  ioReturn (pair,table,remaining)

readSelected :: T.Budget -> M.Context -> [Environment] -> [G.Root] -> String -> String ->
                IO (Either String (CheckedGroups,T.Budget))
readSelected budget context environments requested ci co = attempt (do
  (pair,table,next) <- readForCheck Nothing Nothing budget context environments ci co
  selected <- need (choose table (P.schedule pair) requested)
  checkGroups I.empty table selected next)

readAll :: T.Budget -> M.Context -> [Environment] -> String -> String ->
           IO (Either String (Package,T.Budget))
readAll budget context environments ci co = attempt (do
  (pair,table,next) <- readForCheck Nothing Nothing budget context environments ci co
  (result,after) <- checkGroups I.empty table (P.schedule pair) next
  ioReturn (Package pair result,after))

-- Projection came from the resolved groups before scheduling. Their
-- members may now be in different SCCs. P.readProjected has compared the
-- complete terms and ordered references, including each local binder.
compareProjection :: F.Projection -> Table -> Either String (IntMap ([XType],Maybe XType))
compareProjection projection table@(Table inventory _ rows) = do
  let check checked (i,(G.Body expected _ _ _,ty,result)) = do
        Row _ (G.Body actual _ _ _) <- fetch table i
        ensure (G.compareRoot actual expected == 0) "final artifact definition"
        (annotation,_) <- declared inventory (G.rootOwner actual) actual
        ensure (F.exact ty annotation) "final artifact annotation"
        let updated = I.insert i result checked
        seq updated (Right updated)
      originals = F.originals projection
  ensure (length originals == I.size rows) "final artifact coverage"
  foldEither check I.empty (mapIndexed (,) originals)

readFinal :: F.Projection -> T.Budget -> M.Context -> [Environment] -> String -> String ->
             IO (Either String (Package,T.Budget))
readFinal = readSource Nothing

readSource :: Maybe M.Edges -> F.Projection -> T.Budget -> M.Context -> [Environment] -> String -> String ->
              IO (Either String (Package,T.Budget))
readSource = readAgainst Nothing

-- All arguments except the file names come from the same independent
-- source resolution. A decoded metadata candidate supplies none of them.
readIdentity :: [DataDecl] -> M.Edges -> F.Projection -> T.Budget -> P.Identity -> [Environment] -> String -> String ->
                IO (Either String (Package,T.Budget))
readIdentity layouts edges projection budget shape =
  readAgainst (Just layouts) (Just edges) projection budget (P.identityContext shape)

readAgainst shared extra projection budget context environments ci co = attempt (do
  inputs <- readUsing shared extra (Just (F.bodies projection)) budget context environments ci co
  checkProjection projection inputs)

-- As for readIdentity, all five resolver inputs must come from the same
-- independent source. Discovery supplies only the interface snapshot and
-- its remaining budget. Check every group, including unreachable ones.
readPending :: [DataDecl] -> M.Edges -> F.Projection -> P.Identity -> [Environment] -> P.Pending -> String ->
               IO (Either String (Package,T.Budget))
readPending layouts edges projection shape environments pending co = attempt (do
  (pair,left) <- P.readPending edges (F.bodies projection) shape pending co >>= need
  inputs <- preparePair (Just layouts) (P.identityContext shape) environments pair left
  checkProjection projection inputs)

readIndexed expected layouts edges projection shape environments object = attempt (do
  ((pair,left),indexed) <- P.readIndexed expected edges (F.bodies projection) shape object >>= need
  inputs <- preparePair (Just layouts) (P.identityContext shape) environments pair left
  result <- checkProjection projection inputs
  ioReturn (result,indexed))

checkProjection projection (pair,table,next) = do
  originals <- need (compareProjection projection table)
  (result,after) <- checkGroups originals table (P.schedule pair) next
  ioReturn (Package pair result,after)

-- Only the opaque source projection supplies executable rows. Keep their
-- original ordinals when bucketing by physical owner. A missing owner or
-- any duplicate block must still fail complete assembly.
writeSource :: Maybe M.Edges -> F.Projection -> T.Budget -> M.Context -> [Environment] -> String -> String ->
               IO (Either String ((String,String),Int,T.Budget))
writeSource extra projection budget context environments ci co = do
  result <- writeSourceViews Nothing extra projection budget context environments ci co
  ioReturn (mapEither (\(pins,count,_,after) -> (pins,count,after)) result)

writeSourceViews :: Maybe [DataDecl] -> Maybe M.Edges -> F.Projection -> T.Budget -> M.Context -> [Environment] -> String -> String ->
                    IO (Either String ((String,String),Int,[M.Surface],T.Budget))
writeSourceViews = writeOriginals (\_ -> FromSource) (\c -> c) writeOrdinary audit
  where
    audit originals table schedule remaining = do
      (result,after) <- checkGroups originals table schedule remaining
      let count = foldlStrict (\n (_,proofs) -> n + length proofs) 0 (groups result)
      seq count (ioReturn (count,after))

-- A structural writer only. The caller owns the original Open.check.
-- Candidate metadata is never a body certificate.
writeResolvedViews :: Maybe [DataDecl] -> Maybe M.Edges -> F.Projection -> T.Budget -> M.Context -> [Environment] -> String -> String ->
                      IO (Either String ((String,String),Int,[M.Surface],T.Budget))
writeResolvedViews = writeOriginals (\_ -> FromSource) (\c -> c) writeOrdinary (checkPorts False)

-- Does not accept an arbitrary projection or issue a checked package.
writeIdentityViews = writeOriginals Fresh P.identityContext P.writeRecorded (checkPorts True)

writeIndexed index = writeOriginals Fresh P.identityContext (P.writeIndexed index) (checkPorts True)

writeOrdinary extra budget context parts ci co verify =
  P.writeViews extra budget context parts ci co (verify [])

writeOriginals choose resolve write validate shared extra projection budget context environments ci co = attempt (do
  let add acc row@(_,G.Body root _ _ _) =
        Map.insertWith O.compareOwner append (G.rootOwner root) [row] acc
      byOwner = foldlStrict add Map.empty (mapIndexed (,) (F.bodies projection))
      part (Environment block@(O.Block owner _) dc _ _ _ _) =
        M.Part block dc (reverse (Map.findWithDefault O.compareOwner [] owner byOwner))
      parts = map part environments
      verify costs inventory schedule next = do
        let origin = choose costs
        (layouts,start) <- prepareLayouts origin shared next
        (rows,remaining) <- prepare origin layouts start environments parts I.empty
        table <- need (indexRows (resolve context) inventory rows)
        originals <- need (compareProjection projection table)
        validate originals table schedule remaining
  write extra budget context parts ci co verify)
