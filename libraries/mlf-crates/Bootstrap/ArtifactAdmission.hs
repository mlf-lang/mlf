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
  ( Environment (..), CheckedGroups, Package, Proof,
    readSelected, readAll, readFinal, readSource, writeSource, complete, selection, groups, source, checked, binding,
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
data Environment = Environment O.Block D.Declarations [DataDecl] [String] [Primitive]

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

data Scope = Scope [DataDecl] X.ContextPool !(Set String) !IntSet
data Row = Row Scope G.Body
data Table = Table O.Inventory !(Map G.Root Int) !(IntMap Row)

-- Compare the entire resolved contract, including private slots, roles,
-- exact TY identities, guards and all DC fields. Do not compare digests.
-- Replaying the same contract has only its own measured allowance.
contract :: T.Budget -> O.Block -> D.Declarations -> IO (Either String (ByteArray,T.Budget))
contract budget block dc =
  T.writePayload budget (D.put M.part (M.Part block dc []))

compareBytes :: String -> ByteArray -> Either String (ByteArray,T.Budget) -> IO ()
compareBytes message original candidate = case candidate of
  Left _ -> need (Left message)
  Right (actual,_) -> byteArrayEqual original actual >>= \ok -> R.require ok message

validateScope :: Environment -> Either String Scope
validateScope (Environment (O.Block _ members) (D.Declarations _ _ _ own _) imported cs ps) = do
  let declarations = append imported own
  (ds,pool) <- X.singleContext declarations
  let validate item = case item of
        O.Shared _ O.Nominal -> Right ()
        O.Shared _ (O.Scheme ty _) -> Check.termType ds Map.empty ty
        O.Private _ _ ty _ -> Check.termType ds Map.empty ty
        O.Entry ty _ -> Check.termType ds Map.empty ty
  _ <- traverseEither validate members
  _ <- traverseEither (Data.lookupConstructor ds) cs
  let scope = Scope declarations pool (Set.fromList compareString cs) (S.fromList (map Prim.primitiveCode ps))
  seq scope (Right scope)

prepare :: T.Budget -> [Environment] -> [M.Part] -> IntMap Row -> IO (IntMap Row,T.Budget)
prepare budget environments parts rows = case (environments,parts) of
  ([],[]) -> ioReturn (rows,budget)
  (env@(Environment expected dc imported cs ps) : more,M.Part block saved bodies : rest) -> do
    (bytes,next) <- contract budget block saved >>= need
    match <- contract (T.replayLimit budget next) expected dc
    compareBytes "artifact checking environment" bytes match
    let authorities = D.triple (D.list D.declaration) (D.list D.name) (D.list (D.Codec T.putWord T.getWord))
        inputs = (imported,cs,map Prim.primitiveCode ps)
    (_,after) <- T.writePayload next (D.put authorities inputs) >>= need
    scope <- need (validateScope env)
    let add acc (i,body) = I.insert i (Row scope body) acc
        current = foldlStrict add rows bodies
    seq current (prepare after more rest current)
  _ -> need (Left "artifact checking modules")

-- Walk direct constructor and primitive uses, including patterns and
-- operands of packed forms. X.Check checks kinds, arities and evidence.
permissions :: Scope -> XTerm -> Either String ()
permissions (Scope _ _ constructors primitives) term =
  let visible name = Set.member compareString name constructors
      patternAllowed (XAlternative pat _) = case pat of
        XDefaultPattern _ -> True
        XConstructorPattern name _ -> visible name
      pending xs = case xs of
        [] -> Right ()
        t : rest -> case t of
          XVarTerm _ -> pending rest
          XAbs _ _ body -> pending (body : rest)
          XApp f arg -> pending (f : arg : rest)
          XTypeAbs _ _ body -> pending (body : rest)
          XTypeApp body _ -> pending (body : rest)
          XProjection _ _ -> pending rest
          XInstantiationSpine _ args -> pending (append (map (\(_,_,x) -> x) args) rest)
          XLet _ rhs body -> pending (rhs : body : rest)
          XLetRec defs body -> pending (append (map (\(_,_,x) -> x) defs) (body : rest))
          XCase subject _ alts ->
            if all patternAllowed alts
              then pending (subject : append (map (\(XAlternative _ x) -> x) alts) rest)
              else Left "artifact pattern permission"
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

checkRow :: IntMap ([XType],Maybe XType) -> Table -> IntSet -> T.Budget -> Int -> IO (Proof,T.Budget)
checkRow originals table@(Table inventory _ _) available budget i = do
  Row scope@(Scope layouts pool _ _) body@(G.Body root ports term _) <- need (fetch table i)
  let owner = G.rootOwner root
  (annotation,flag) <- need (declared inventory owner root)
  let original = I.lookup i originals
  expected <- case original of
    Just (_,Just ty) -> do
      R.require (Type.alphaEq annotation ty) "artifact recursive annotation"
      ioReturn ty
    _ -> ioReturn annotation
  params <- need (traverseEither (parameter table available owner) ports)
  need (permissions scope term)
  let binder@(XName tag _) = freshName params
      wrap (expr,result) (name,ty) =
        let next = XAbs name ty expr
            arrow = XArrow ty result
         in seq next (seq arrow (next,arrow))
      core = XLet binder term (XConstructor "()" [])
      (closed,signature) = foldlStrict wrap (core,XCon "()" []) (reverse params)
  -- Bound the full parameter spine before checking. Then compare both
  -- actual results with exact TY bytes, including all bound IDs.
  (bytes,next) <- T.encode budget [signature,expected] >>= need
  -- The inferred result need not mention a parameter. Tie the complete
  -- charged spine to the types of the actual uses in the source group.
  case original of
    Nothing -> ioReturn ()
    Just (types,_) -> R.require (eqList F.exact types (map snd params)) "final artifact parameter type"
  witness <- need (X.checkWithContexts pool (XWithData layouts closed))
  bindings <- need (X.declarationBindings witness)
  case bindings of
    [(name@(XName n hint),actual)] -> do
      R.require (n == tag && eqString hint "result") "artifact checked name"
      replay <- T.encode (T.replayLimit budget next) [X.typeOf witness,actual]
      compareBytes "artifact checked type" bytes replay
      ioReturn (Proof body witness (name,actual,flag),next)
    _ -> need (Left "artifact checked inventory")

checkGroups :: IntMap ([XType],Maybe XType) -> Table -> [G.Group] -> T.Budget -> IO (CheckedGroups,T.Budget)
checkGroups originals table schedule start =
  let check available budget members acc = case members of
        [] -> ioReturn (reverse acc,budget)
        i : rest -> do
          (proof,next) <- checkRow originals table available budget i
          check available next rest (proof : acc)
      loop installed budget pending acc = case pending of
        [] -> ioReturn (CheckedGroups (reverse acc),budget)
        group : rest -> do
          let members = G.groupMembers group
              next = foldlStrict (\s i -> S.insert i s) installed members
              available = case group of
                G.Single _ -> installed
                G.Recursive _ -> next
          (proofs,after) <- check available budget members []
          seq next (loop next after rest ((group,proofs) : acc))
   in loop S.empty start schedule []

-- Checking and structural admission must use the same trusted resolution
-- and the same decoded snapshot. No caller can substitute a second context
-- after pair validation. The continuing budget covers contracts, imported
-- layouts, permissions and each selected signature in addition to both file envelopes.
readForCheck :: Maybe M.Edges -> Maybe [G.Body] -> T.Budget -> M.Context -> [Environment] -> String -> String ->
                IO (P.Complete,Table,T.Budget)
readForCheck extra originals budget context environments ci co = do
  (pair,next) <- P.readWith extra originals budget context ci co >>= need
  let parts = P.contents pair
  (rows,remaining) <- prepare next environments parts I.empty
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
readSource extra projection budget context environments ci co = attempt (do
  (pair,table,next) <- readForCheck extra (Just (F.bodies projection)) budget context environments ci co
  originals <- need (compareProjection projection table)
  (result,after) <- checkGroups originals table (P.schedule pair) next
  ioReturn (Package pair result,after))

-- Only the opaque source projection supplies executable rows. Keep their
-- original ordinals when bucketing by physical owner. A missing owner or
-- any duplicate block must still fail complete assembly.
writeSource :: Maybe M.Edges -> F.Projection -> T.Budget -> M.Context -> [Environment] -> String -> String ->
               IO (Either String ((String,String),Int,T.Budget))
writeSource extra projection budget context environments ci co = attempt (do
  let add acc row@(_,G.Body root _ _ _) =
        Map.insertWith O.compareOwner append (G.rootOwner root) [row] acc
      byOwner = foldlStrict add Map.empty (mapIndexed (,) (F.bodies projection))
      part (Environment block@(O.Block owner _) dc _ _ _) =
        M.Part block dc (reverse (Map.findWithDefault O.compareOwner [] owner byOwner))
      parts = map part environments
      verify inventory schedule next = do
        (rows,remaining) <- prepare next environments parts I.empty
        table <- need (indexRows context inventory rows)
        originals <- need (compareProjection projection table)
        (result,after) <- checkGroups originals table schedule remaining
        let count = foldlStrict (\n (_,proofs) -> n + length proofs) 0 (groups result)
        seq count (ioReturn (count,after))
  P.writeResolved extra budget context parts ci co verify)
