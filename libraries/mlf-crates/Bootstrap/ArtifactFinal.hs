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
  ( Input (..), Group, split, members, exact, Row (..), Projection, project, bodies, originals )
where

import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.EvidenceBoundary as Boundary
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.Map as M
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

-- Equality of the TY programs. In particular, retain literal binder IDs,
-- the representation of bottom and the distinction between Con and Apply.
data Compare = Types XType XType | Kinds Kind Kind | Arguments [XType] [XType]

exact :: XType -> XType -> Bool
exact a b =
  let loop work = case work of
        [] -> True
        job : rest -> case job of
          Kinds x y -> case (x,y) of
            (Star,Star) -> loop rest
            (KArrow l r,KArrow u v) -> loop (Kinds l u : Kinds r v : rest)
            _ -> False
          Arguments xs ys -> case (xs,ys) of
            ([],[]) -> loop rest
            (x : us,y : vs) -> loop (Types x y : Arguments us vs : rest)
            _ -> False
          Types x y -> case (x,y) of
            (XVar (XTyVar i),XVar (XTyVar j)) -> i == j && loop rest
            (XBot,XBot) -> loop rest
            (XBotKind k,XBotKind l) -> loop (Kinds k l : rest)
            (XArrow l r,XArrow u v) -> loop (Types l u : Types r v : rest)
            (XApply l r,XApply u v) -> loop (Types l u : Types r v : rest)
            (XCon n xs,XCon m ys) -> eqString n m && loop (Arguments xs ys : rest)
            (XForall (XTyVar i) t z,XForall (XTyVar j) u w) ->
              i == j && loop (Types t u : Types z w : rest)
            _ -> False
   in loop [Types a b]

sameBinder (XName i x) (XName j y) = i == j && eqString x y

-- Parameters are the complete authorized environment, often much larger
-- than the actual uses. A recursive RHS can additionally mention any peer.
-- Local XName numbers have meaning only inside this particular fragment.
split :: (V.Index Declaration -> Either String XType) -> Input -> Either String Group
split signatureOf (Input ds parameters term binders owners targets) = do
  let confirm (i,(_,ty)) = do
        supplied <- signatureOf i
        ensure (exact ty supplied) "final artifact slot type"
      slot i (name,ty) = (X.nameId name,(i,ty))
      external = zipWith slot targets parameters
      names = zip owners binders
      peers = zipWith slot owners binders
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
      rows recursive defs = do
        ensure (length defs == length owners) "final artifact binding count"
        let ids = I.fromList (if recursive then append peers external else external)
            expected = length targets + (if recursive then length owners else 0)
        ensure (I.size ids == expected) "duplicate final artifact binder"
        -- A plain binder must be fresh but cannot scope over its own RHS.
        ensure (recursive || all (\(name,_) -> not (I.member (X.nameId name) ids)) binders)
          "duplicate final artifact binder"
        traverseEither (member ids) (zip names defs)
  ensure (length targets == length parameters) "final artifact parameter count"
  ensure (length owners == length binders) "final artifact owner count"
  _ <- traverseEither confirm (zip targets parameters)
  _ <- traverseEither confirm names
  case term of
    XLet binder rhs (XConstructor "()" []) -> do
      values <- rows False [(binder,Nothing,rhs)]
      Right (Group values [Nothing])
    XLetRec defs (XConstructor "()" []) -> do
      values <- rows True (map (\(binder,ty,rhs) -> (binder,Just ty,rhs)) defs)
      let params = M.fromList X.compareName parameters
          infer check (_,ty,rhs) = do
            actual <- check rhs
            ensure (T.alphaEq ty actual) "final artifact recursive result"
            Right (Just actual)
      env <- Check.recursiveScope ds (XEnv M.empty params) defs
      check <- Check.checkerIn ds env
      results <- traverseEither (infer check) defs
      Right (Group values results)
    _ -> Left "final artifact group shape"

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
