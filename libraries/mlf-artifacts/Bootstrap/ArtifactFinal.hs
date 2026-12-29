-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- The declaration IDs supplied by finish are transient. Only references
-- resolved against their defining modules may cross the file boundary.
module Bootstrap.ArtifactFinal
  ( Input (..), Group, split, members, exact, Row (..), Projection, project, bodies, originals,
    Values (..), planValues, arrangeValues, signature )
where

import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.Data as D
import qualified Bootstrap.Primitive as Prim
import qualified Bootstrap.EvidenceBoundary as Boundary
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as F
import qualified Bootstrap.Set as S
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.X.Check as Check
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Traversal as Traverse
import qualified Bootstrap.X.Type as T
import MLF.Primitive

-- The resolver supplies the unpruned group in its own parameter scope.
-- Target and owner IDs are transient, even for unused parameters.
data Input = Input DataEnv [(XName,XType)] XTerm [(XName,XType)] [V.Index Declaration] [V.Index Declaration]
data Row = Row (V.Index Declaration) XName XType XTerm [(XName,V.Index Declaration,XType)] [XName]
data Group = Group [Row] [Maybe XType]

members (Group rows _) = rows

-- Keep declaration identity and the independently inferred RHS result
-- together with the term and first-use port types. Only split can
-- establish that a row belongs to an original recursive declaration.
data Projection = Projection [(G.Body,XType,([XType],Maybe XType))]

originals (Projection xs) = xs
bodies (Projection xs) = map (\(body,_,_) -> body) xs

exact :: XType -> XType -> Bool
exact = O.exact

sameBinder (XName i x) (XName j y) = i == j && eqString x y

-- Parameters are the complete authorized environment, often much larger
-- than the actual uses. A recursive RHS can additionally mention any peer.
-- Local XName numbers have meaning only inside this particular fragment.
split :: (V.Index Declaration -> Either String XType) -> Input -> Either String Group
split signatureOf (Input ds parameters term binders owners targets) = do
  let confirm xs ys = case (xs,ys) of
        (i : is, (_,ty) : ts) -> do
          supplied <- signatureOf i
          ensure (exact ty supplied) "final artifact slot type"
          confirm is ts
        ([],[]) -> Right ()
        _ -> Left "final artifact slot count"
      slot i (name,ty) = (X.nameId name,(i,ty))
      external = zipWith slot targets parameters
      names = zip owners binders
      select ids name =
        case I.lookup (X.nameId name) ids of
          Nothing -> Left "unbound final artifact parameter"
          Just (i,ty) -> Right (name,i,ty)
      member ids ((i,(name,ty)),(binder,signature,rhs)) = do
        ensure (sameBinder name binder) "final artifact binding order"
        case signature of
          Nothing -> Right ()
          Just declared -> ensure (exact ty declared) "final artifact recursive type"
        let occurrences = Traverse.freeNamesDecoded rhs
        used <- traverseEither (select ids) (Boundary.nubNames occurrences)
        Right (Row i name ty rhs used occurrences)
      -- Extend a plain binding only after its RHS. For a recursive
      -- layer, install exactly its peers before resolving any RHS.
      extend ids (owner,pair) = do
        let (key,entry) = slot owner pair
        ensure (not (I.member key ids)) "duplicate final artifact binder"
        Right (I.insert key entry ids)
      declare (ids,left,acc) (binder,ty,rhs) = case left of
        [] -> Left "final artifact binding count"
        entry : more -> do
          next <- extend ids entry
          seq next (Right (next,more,(entry,(binder,Just ty,rhs)) : acc))
      infer ids scope (values,results) pair@(_,(_,signature,rhs)) = do
        row <- member ids pair
        actual <- Check.inferIn ds scope rhs
        case signature of
          Nothing -> Left "final artifact recursive type"
          Just ty -> ensure (T.alphaEq ty actual) "final artifact recursive result"
        Right (row : values,Just actual : results)
      plain ids env checked entry@(_,(_,ty)) rest binder rhs = do
        next <- extend ids entry
        row <- member ids (entry,(binder,Nothing,rhs))
        if checked then Check.termType ds M.empty ty else Right ()
        -- A last plain declaration has no successor. In particular, a
        -- single let needs only the ID table, never the checker map.
        if null rest
          then Right (ids,env,row)
          else
            let terms = M.insert X.compareName binder ty (Check.termEnv env)
             in seq next (seq terms (Right (next,XEnv M.empty terms,row)))
      recursive ids env checked left values results defs = do
        (next,rest,rev) <- foldEither declare (ids,left,[]) defs
        scope <- Check.recursiveScope ds env defs
        -- Validate the starting environment once. recursiveScope
        -- and the sequential case check every subsequent addition.
        if checked then Right () else do
          _ <- Check.checkerIn ds scope
          Right ()
        (rows,types) <- foldEither (infer next scope) (values,results) (reverse rev)
        Right (next,scope,rest,rows,types)
      -- Keep the tail calls outside Either continuations on long spines.
      walk ids env checked left values results source = case source of
        XLet binder rhs body -> case left of
          [] -> Left "final artifact binding count"
          entry : rest -> case plain ids env checked entry rest binder rhs of
            Left err -> Left err
            Right (next,scope,row) ->
              walk next scope checked rest (row : values) (Nothing : results) body
        XLetRec [] _ -> Left "empty artifact recursion"
        XLetRec defs body -> case recursive ids env checked left values results defs of
          Left err -> Left err
          Right (next,scope,rest,rows,types) -> walk next scope True rest rows types body
        XConstructor "()" [] -> do
          ensure (null left && not (null values)) "final artifact binding count"
          Right (Group (reverse values) (reverse results))
        _ -> Left "final artifact group shape"
  ensure (length targets == length parameters) "final artifact parameter count"
  ensure (length owners == length binders) "final artifact owner count"
  confirm targets parameters
  confirm owners binders
  let ids = I.fromList external
      env = XEnv M.empty (M.fromList X.compareName parameters)
  ensure (I.size ids == length targets) "duplicate final artifact binder"
  walk ids env False names [] [] term

project :: (V.Index Declaration -> Either String G.Root) -> [Group] -> Either String Projection
project locate groups = do
  let one (row@(Row _ _ declared _ uses _),result) = do
        body <- resolve locate row
        Right (body,declared,(map (\(_,_,ty) -> ty) uses,result))
      paired (Group rows results) = zip rows results
  entries <- traverseEither one (concatMap paired groups)
  Right (Projection entries)

-- Resolve by checked declaration slot. The occurrence hint is for diagnostics
-- only, including when it differs from an earlier use of the same binder.
resolve :: (V.Index Declaration -> Either String G.Root) -> Row -> Either String G.Body
resolve locate (Row i _ _ rhs uses occurrences) = do
  root <- locate i
  let argument (name,j,_) = do
        target <- locate j
        case target of
          G.Program _ -> Left "final artifact entry as parameter"
          G.Bound ref -> case ref of
            O.Local owner _ -> do
              ensure (O.compareOwner owner (G.rootOwner root) == 0) "foreign artifact private slot"
              Right (name,ref)
            O.Link _ -> Right (name,ref)
  ports <- traverseEither argument uses
  Right (G.Body root ports rhs occurrences)

-- Keep declarations in their independent definition order while grouping
-- physical rows by their defining module. Every local block is present,
-- including modules with no value definitions.
data Values = Values [O.Scope] [O.Block] [(O.Block,[(Int,G.Body)])] [G.Group]

port :: O.Symbol -> O.Port
port symbol = case symbol of
  O.Exposed key@(O.Key _ entity) -> O.Alias (F.spelling entity) key
  O.Restricted support -> O.Grant support

-- Constructors and primitives have no checked value definition. Materialize
-- their contracts from the layout or ABI, in declaration-parameter order.
signature :: Map String (DataDecl,ConstructorDecl) -> String -> F.Entity -> Either String O.Contract
signature constructors name entity =
  let instantiate params fields = do
        let binders = mapIndexed (\i (n,k) -> (n,(XTyVar i,k))) params
            env = M.fromList compareString (map (\(n,(v,_)) -> (n,XVar v)) binders)
            close (_,(v,k)) t = XForall v (T.bottomKind k) t
        body <- T.instantiateField env fields
        Right (O.Scheme (foldr close body binders) False)
   in case F.role entity of
        F.Primitive p -> uncurry instantiate (Prim.primitiveSignature p)
        F.Boolean _ -> Right (O.Scheme (XCon "Bool" []) False)
        F.Constructor _ -> case M.lookup compareString name constructors of
          Nothing -> Left ("missing artifact constructor " ++ name)
          Just (d,c) ->
            let result = Applied (D.datatypeName d) (map Parameter (D.datatypeParameters d))
             in instantiate (D.datatypeBinders d) (foldr Function result (D.constructorFields c))
        _ -> Right O.Nominal

planValues :: String -> [(O.Owner,[O.Symbol])] -> [(G.Body,O.Member)] ->
              [(O.Symbol,O.Contract)] -> Either String Values
planValues package surfaces entries dependencies = do
  let (scopes,external,local) = arrangeValues package surfaces entries dependencies
      bodies = map fst entries
      roots = map (\(G.Body root _ _ _) -> root) bodies
  inventory <- O.assemble scopes (append external (map fst local))
  schedule <- G.plan inventory package roots bodies
  Right (Values scopes external local schedule)

arrangeValues package surfaces entries dependencies =
  let add table (i,(body@(G.Body root _ _ _),item)) =
        M.insertWith O.compareOwner append (G.rootOwner root) [(item,(i,body))] table
      index = foldlStrict add M.empty (mapIndexed (,) entries)
      provider table (target,contract) =
        M.insertWith O.compareOwner append (O.origin target) [O.Shared target contract] table
      supplied = M.fromList O.compareSymbol dependencies
      additional = foldlStrict provider M.empty (M.toList supplied)
      block (owner,_) =
        let rows = reverse (M.findWithDefault O.compareOwner [] owner index)
            other = reverse (M.findWithDefault O.compareOwner [] owner additional)
         in (O.Block owner (append (map fst rows) other),map snd rows)
      local = map block surfaces
      remote (O.Owner p _,_) = not (eqString p package)
      external = map (\(o,ms) -> O.Block o (reverse ms)) (filter remote (M.toList additional))
      outgoing member = case member of
        O.Shared symbol _ -> Just symbol
        _ -> Nothing
      demand who acc symbol =
        if O.compareOwner who (O.origin symbol) == 0 then acc
        else S.insert O.compareSymbol symbol acc
      visit who set (_,G.Body _ params _ _) =
        let use acc (_,ref) = case ref of
              O.Local _ _ -> acc
              O.Link symbol -> demand who acc symbol
         in foldlStrict use set params
      scope (O.Block who members,rows) forwarded =
        let used = foldlStrict (visit who) S.empty rows
            required = foldlStrict (demand who) used forwarded
            rights = map (\s -> (O.origin s,port s)) (S.toList required)
            offers = append (mapMaybe outgoing members) forwarded
         in O.Scope who rights (map port offers)
      scopes = append (map (\b -> scope (b,[]) []) external) (zipWith scope local (map snd surfaces))
   in (scopes,external,local)
