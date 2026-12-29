-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Join resolved visibility with the complete, module-local binding lists.
-- Scope is the independent result of resolution, including implicit imports.
-- An object alone cannot supply that authority. This layer neither resolves
-- source names nor certifies declarations, schemes or checked bodies.
module Bootstrap.ArtifactOwners
  ( Owner (..), Key (..), Support (..), Symbol (..), Port (..),
    Contract (..), Member (..), Scope (..), Block (..), Reference (..),
    Inventory, assemble, validatePorts, project, resolve, entry, exact, matchBinders,
    compareOwner, compareSymbol, origin, valueCount, hasBinding, resolveValue,
  )
where

import qualified Bootstrap.IntMap as I
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as F
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- Package and defining module. A Key adds the original spelling, namespace,
-- role and parent from the frontend. Aliases belong only to the surface.
data Owner = Owner String String
data Key = Key String F.Entity
data Support
  = Layout Key
  | Wrapper Key
  | DefaultMethod Key
  | Superclass Key !Int
  | Dictionary Owner String
  | MethodSelector Key

data Symbol = Exposed Key | Restricted Support
data Port = Alias String Key | Grant Support

-- Nominal contracts identify declarations in the accompanying DC inventory.
-- A term additionally carries its exact TY scheme and protection bit.
data Contract = Nominal | Scheme XType !Bool

-- Short numbers and debug names occur only in their defining block. The
-- entry is a generated root, independent of the number of callable exports.
data Member = Shared Symbol Contract | Private !Int String XType !Bool | Entry XType !Bool
data Block = Block Owner [Member]

-- Imports name the immediate provider and the exact port seen there.
-- Exports are already in interface order. A re-export can change spelling
-- but must be reachable from the original definition, even inside a cycle.
data Scope = Scope Owner [(Owner, Port)] [Port]

-- A local reference is qualified in memory during joint assembly. Only its
-- short number is stored inside the owner block. It cannot be a Port.
data Reference = Local Owner !Int | Link Symbol

compareOwner :: Owner -> Owner -> Int
compareOwner (Owner a b) (Owner x y) = comparePair compareString compareString (a,b) (x,y)

compareKey :: Key -> Key -> Int
compareKey (Key a e) (Key b f) =
  let order = compareString a b
   in if order == 0 then F.compareEntity e f else order

keyOwner (Key package entity) = Owner package (F.supplyingModule entity)

origin :: Symbol -> Owner
origin symbol = case symbol of
  Exposed key -> keyOwner key
  Restricted support -> case support of
    Layout key -> keyOwner key
    Wrapper key -> keyOwner key
    DefaultMethod key -> keyOwner key
    Superclass key _ -> keyOwner key
    Dictionary owner _ -> owner
    MethodSelector key -> keyOwner key

supportCode :: Support -> Int
supportCode support = case support of
  Layout _ -> 0
  Wrapper _ -> 1
  DefaultMethod _ -> 2
  Superclass _ _ -> 3
  Dictionary _ _ -> 4
  MethodSelector _ -> 5

compareSupport :: Support -> Support -> Int
compareSupport a b = case (a,b) of
  (Layout x, Layout y) -> compareKey x y
  (Wrapper x, Wrapper y) -> compareKey x y
  (DefaultMethod x, DefaultMethod y) -> compareKey x y
  (Superclass x i, Superclass y j) -> comparePair compareKey compareInt (x,i) (y,j)
  (Dictionary x s, Dictionary y t) -> comparePair compareOwner compareString (x,s) (y,t)
  (MethodSelector x, MethodSelector y) -> compareKey x y
  _ -> compareInt (supportCode a) (supportCode b)

compareSymbol :: Symbol -> Symbol -> Int
compareSymbol a b = case (a,b) of
  (Exposed x, Exposed y) -> compareKey x y
  (Restricted x, Restricted y) -> compareSupport x y
  (Exposed _, Restricted _) -> 0 - 1
  (Restricted _, Exposed _) -> 1

symbolOf port = case port of
  Alias _ key -> Exposed key
  Grant support -> Restricted support

-- Same spelling may occur in different namespaces. Within one namespace
-- even two different roles or parents compete for the same public name.
comparePort :: Port -> Port -> Int
comparePort left right = case (left,right) of
  (Alias a (Key _ x), Alias b (Key _ y)) -> F.compareKey (F.space x,a) (F.space y,b)
  (Grant x, Grant y) -> compareSupport x y
  (Alias _ _, Grant _) -> 0 - 1
  (Grant _, Alias _ _) -> 1

validOwner (Owner package name) = stringLength package > 0 && stringLength name > 0

validKey (Key package entity) =
  validOwner (Owner package (F.supplyingModule entity)) && stringLength (F.spelling entity) > 0 &&
    case F.parent entity of
      Nothing -> True
      Just (_,name) -> stringLength name > 0

validSupport :: Support -> Bool
validSupport support = case support of
  Layout key@(Key _ e) -> validKey key && F.isRole F.Datatype e
  Wrapper key@(Key _ e) -> validKey key && (case F.role e of
    F.Constructor _ -> True
    _ -> False)
  DefaultMethod key -> methodKey key
  MethodSelector key -> methodKey key
  Superclass key@(Key _ e) slot -> validKey key && F.isRole F.Class e && slot >= 0
  Dictionary owner name -> validOwner owner && stringLength name > 0
  where
    methodKey key@(Key _ e) = validKey key && (case F.role e of
      F.Method _ -> True
      _ -> False)

validPort port = case port of
  Alias name key -> stringLength name > 0 && validKey key
  Grant support -> validSupport support

termSymbol symbol = case symbol of
  Exposed (Key _ entity) -> F.compareSpace (F.space entity) F.Terms == 0
  Restricted (Layout _) -> False
  Restricted _ -> True

-- Equality of the TY programs. In particular, retain literal binder IDs,
-- the representation of bottom and the distinction between Con and Apply.
-- Descend into the next child directly. Only a right sibling or the
-- remaining arguments need a frame, even on very deep arrow chains.
data Compare
  = Done
  | Types XType XType Compare
  | Kinds Kind Kind Compare
  | Arguments [XType] [XType] Compare
  | Proofs XComputation XComputation Compare
  | Restore Names Compare
  | Under Int XType XType Compare

-- Only leading type abstractions of corresponding update arms
-- may choose different binder IDs. Everything else stays literal.
data Names = Literal | Paired !(IntMap Int) !(IntMap Int)

variable Literal i j = i == j
variable (Paired left right) i j = case (I.lookup i left,I.lookup j right) of
  (Nothing,Nothing) -> i == j
  (Just a,Just b) -> a == j && b == i
  _ -> False

bindName Literal i j = Paired (I.insert i j I.empty) (I.insert j i I.empty)
bindName (Paired left right) i j = Paired (I.insert i j left) (I.insert j i right)

exact :: XType -> XType -> Bool
exact a b = sameType Literal a b Done

resume names work = case work of
  Done -> True
  Types x y rest -> sameType names x y rest
  Kinds x y rest -> sameKind names x y rest
  Arguments xs ys rest -> sameArgs names xs ys rest
  Proofs x y rest -> sameProof names x y rest
  Restore outer rest -> resume outer rest
  Under i x y rest -> sameType (bindName names i i) x y (Restore names rest)

sameArgs names xs ys rest = case (xs,ys) of
  ([],[]) -> resume names rest
  (x : us,y : vs) -> sameType names x y (Arguments us vs rest)
  _ -> False

sameKind names x y rest = case (x,y) of
  (Star,Star) -> resume names rest
  (KArrow l r,KArrow u v) -> sameKind names l u (Kinds r v rest)
  _ -> False

sameType names x y rest = case (x,y) of
  (XVar (XTyVar i),XVar (XTyVar j)) -> variable names i j && resume names rest
  (XBot,XBot) -> resume names rest
  (XBotKind k,XBotKind l) -> sameKind names k l rest
  (XArrow l r,XArrow u v) -> sameType names l u (Types r v rest)
  (XApply l r,XApply u v) -> sameType names l u (Types r v rest)
  (XCon n xs,XCon m ys) -> eqString n m && sameArgs names xs ys rest
  (XForall (XTyVar i) t z,XForall (XTyVar j) u w) ->
    i == j && sameType names t u (case names of
      Literal -> Types z w rest
      Paired _ _ -> Under i z w rest)
  _ -> False

-- Compare each bound before extending its scope. Use the resulting
-- correspondence for every instantiation of the same update, never
-- for a term binder or for the package's TY contracts.
matchBinders :: [(XTyVar,XType)] -> [(XTyVar,XType)] -> Maybe (XComputation -> XComputation -> Bool)
matchBinders = walk Literal
  where
    walk names xs ys = case (xs,ys) of
      ([],[]) -> Just (\p q -> sameProof names p q Done)
      ((XTyVar i,t) : us,(XTyVar j,u) : vs) ->
        if sameType names t u Done then walk (bindName names i j) us vs else Nothing
      _ -> Nothing

sameProof names x y rest = case (x,y) of
  (XRefl,XRefl) -> resume names rest
  (XBottom t,XBottom u) -> sameType names t u rest
  (XHyp (XTyVar i),XHyp (XTyVar j)) -> variable names i j && resume names rest
  (XInner a,XInner b) -> sameProof names a b rest
  (XOuter (XTyVar i) a,XOuter (XTyVar j) b) ->
    i == j && sameProof (bindName names i i) a b (Restore names rest)
  (XElim,XElim) -> resume names rest
  (XIntro (XTyVar i),XIntro (XTyVar j)) -> i == j && resume names rest
  (XIntroKind (XTyVar i) k,XIntroKind (XTyVar j) l) -> i == j && sameKind names k l rest
  (XThen a b,XThen c d) -> sameProof names a c (Proofs b d rest)
  _ -> False

data Surface = Surface !(Map Port Symbol) !(Set Symbol)

addPort (Surface ports symbols) port = do
  ensure (validPort port) "invalid artifact port"
  ensure (M.notMember comparePort port ports) "duplicate artifact port"
  let symbol = symbolOf port
  Right (Surface (M.insert comparePort port symbol ports) (Set.insert compareSymbol symbol symbols))

-- The temporary name set enforces uniqueness of local declarations. Only
-- shared symbols go into the cross-module graph below.
data Locals = Locals !(IntMap Contract) !(Map Symbol Contract) !(Maybe Contract)
data Building = Building !Locals !(Set (F.ModuleSpace,String))

addName names name = do
  ensure (Set.notMember F.compareKey name names) "duplicate artifact declaration"
  Right (Set.insert F.compareKey name names)

addMember owner (Surface _ own) (Building (Locals slots shared root) names) member =
  case member of
    Private slot name ty protected -> do
      ensure (slot == I.size slots) "artifact private slot"
      ensure (stringLength name > 0) "empty artifact private name"
      next <- addName names (F.Terms,name)
      Right (Building (Locals (I.insert slot (Scheme ty protected) slots) shared root) next)
    Entry ty protected -> do
      ensure (isNothing root) "duplicate artifact entry"
      Right (Building (Locals slots shared (Just (Scheme ty protected))) names)
    Shared symbol contract -> do
      ensure (compareOwner owner (origin symbol) == 0) "wrong artifact owner"
      ensure (Set.member compareSymbol symbol own) "unadvertised artifact symbol"
      ensure (M.notMember compareSymbol symbol shared) "duplicate artifact symbol"
      ensure (case contract of
        Nominal -> not (termSymbol symbol)
        Scheme _ _ -> termSymbol symbol) "artifact contract kind"
      next <- case symbol of
        Exposed (Key _ entity) -> addName names (F.space entity,F.spelling entity)
        Restricted _ -> Right names
      Right (Building (Locals slots (M.insert compareSymbol symbol contract shared) root) next)

-- Interface-only reads have no local slots or body inventory. Still
-- enforce the same namespaces and contract kinds at the defining owner.
validatePorts owner rows = do
  surface <- foldEither addPort (Surface M.empty Set.empty) (map fst rows)
  let check seen (port,contract) =
        let symbol = symbolOf port
         in if compareOwner owner (origin symbol) == 0
              then addMember owner surface seen (Shared symbol contract)
              else Right seen
  _ <- foldEither check (Building (Locals I.empty M.empty Nothing) Set.empty) rows
  Right ()

data Region = Region !Locals !Surface
data PackageValues = PackageValues !Int !(Maybe (Owner,Contract))
data Inventory = Inventory !(Map Owner Region) !(Set (Owner,Symbol)) !(Map String PackageValues) !(Map Owner [(Port,Contract)])

compareRight :: (Owner,Symbol) -> (Owner,Symbol) -> Int
compareRight = comparePair compareOwner compareSymbol

requireAt :: forall a. String -> Maybe a -> Either String a
requireAt message item = case item of
  Just value -> Right value
  Nothing -> Left message

-- A block occurs exactly once, including for an empty module. The two
-- inventories must have identical owner sets, independent of physical order.
indexBlock blocks (Block owner members) = do
  ensure (validOwner owner) "invalid artifact owner"
  ensure (M.notMember compareOwner owner blocks) "duplicate artifact block"
  let next = M.insert compareOwner owner members blocks
  seq next (Right next)

data Regions = Regions !(Map Owner Region) !(Map String PackageValues) ![(Owner,Symbol)]

addScope blocks (Regions regions entries seeds) (Scope owner@(Owner package _) _ exports) = do
  ensure (M.notMember compareOwner owner regions) "duplicate artifact scope"
  members <- requireAt "missing artifact block" (M.lookup compareOwner owner blocks)
  surface <- foldEither addPort (Surface M.empty Set.empty) exports
  Building locals@(Locals slots shared root) _ <-
    foldEither (addMember owner surface) (Building (Locals I.empty M.empty Nothing) Set.empty) members
  let PackageValues previous program =
        M.findWithDefault compareString (PackageValues 0 Nothing) package entries
  current <- case root of
    Nothing -> Right program
    Just contract -> do
      ensure (isNothing program) "duplicate artifact entry"
      Right (Just (owner,contract))
  let count n sym _ = if hasBinding sym then n + 1 else n
      total = previous + I.size slots + M.foldlWithKeyStrict count 0 shared + (if isNothing root then 0 else 1)
      values = PackageValues total current
      next = M.insert compareString package values entries
      fresh = foldlStrict (\rest sym -> (owner,sym) : rest) seeds (M.keys shared)
  seq values (Right (Regions (M.insert compareOwner owner (Region locals surface) regions) next fresh))

addEdge :: Map Owner Region -> Owner -> Map (Owner,Symbol) [Owner] -> (Owner,Port) -> Either String (Map (Owner,Symbol) [Owner])
addEdge regions consumer arcs (provider,port) = do
  Region _ (Surface ports _) <- requireAt "missing artifact provider" (M.lookup compareOwner provider regions)
  offered <- requireAt "missing artifact port" (M.lookup comparePort port ports)
  ensure (compareSymbol offered (symbolOf port) == 0) "artifact import identity"
  let next = M.insertWith compareRight append (provider,offered) [consumer] arcs
  seq next (Right next)

-- Propagate each (consumer, original symbol) once. Only actual definitions
-- seed the queue. Mutually forwarded claims cannot authorize one another.
propagate :: Map (Owner,Symbol) [Owner] -> [(Owner,Symbol)] -> Set (Owner,Symbol) -> Set (Owner,Symbol)
propagate arcs todo seen = case todo of
  [] -> seen
  item@(_,sym) : rest ->
    if Set.member compareRight item seen then propagate arcs rest seen
    else
      let consumers = M.findWithDefault compareRight [] item arcs
          pending = foldlStrict (\more who -> (who,sym) : more) rest consumers
          next = Set.insert compareRight item seen
       in seq next (seq pending (propagate arcs pending next))

sharedContract regions sym = do
  Region (Locals _ shared _) _ <- requireAt "missing artifact origin" (M.lookup compareOwner (origin sym) regions)
  requireAt "missing artifact symbol" (M.lookup compareSymbol sym shared)

projectOne regions rights surfaces (Scope owner _ exports) = do
  let row port = do
        let sym = symbolOf port
        ensure (Set.member compareRight (owner,sym) rights) "unreachable artifact export"
        contract <- sharedContract regions sym
        Right (port,contract)
  rows <- traverseEither row exports
  let next = M.insert compareOwner owner rows surfaces
  seq next (Right next)

assemble :: [Scope] -> [Block] -> Either String Inventory
assemble scopes blocks = do
  indexed <- foldEither indexBlock M.empty blocks
  Regions regions entries seeds <- foldEither (addScope indexed) (Regions M.empty M.empty []) scopes
  ensure (M.size regions == M.size indexed) "unexpected artifact block"
  arcs <- foldEither (\acc (Scope consumer imports _) -> foldEither (addEdge regions consumer) acc imports) M.empty scopes
  let rights = propagate arcs seeds Set.empty
  surfaces <- foldEither (projectOne regions rights) M.empty scopes
  Right (Inventory regions rights entries surfaces)

project :: Inventory -> Owner -> Either String [(Port,Contract)]
project (Inventory _ _ _ surfaces) owner =
  requireAt "missing artifact scope" (M.lookup compareOwner owner surfaces)

entry :: Inventory -> String -> Maybe (Owner,Contract)
entry (Inventory _ _ entries _) package = case M.lookup compareString package entries of
  Just (PackageValues _ program) -> program
  Nothing -> Nothing

-- The caller supplies the current owner from the enclosing block. Check
-- authority before looking up the contract, even for equal-typed targets.
resolve :: Inventory -> Owner -> Reference -> Either String Contract
resolve (Inventory regions rights _ _) caller ref = do
  Region (Locals slots _ _) _ <- requireAt "missing artifact scope" (M.lookup compareOwner caller regions)
  case ref of
    Local owner slot -> do
      ensure (compareOwner caller owner == 0) "foreign artifact private slot"
      requireAt "missing artifact private slot" (I.lookup slot slots)
    Link sym -> do
      ensure (Set.member compareRight (caller,sym) rights) "unavailable artifact symbol"
      sharedContract regions sym

-- Constructors and intrinsics occur directly in XT, not as open parameters.
-- A generated wrapper is a separate restricted binding.
hasBinding :: Symbol -> Bool
hasBinding symbol = case symbol of
  Exposed (Key _ entity) -> case F.role entity of
    F.Value -> True
    F.FieldSelector _ -> True
    F.Method _ -> True
    _ -> False
  Restricted (Layout _) -> False
  Restricted _ -> True

resolveValue :: Inventory -> Owner -> Reference -> Either String Contract
resolveValue inventory caller ref = do
  contract <- resolve inventory caller ref
  case ref of
    Link symbol -> ensure (hasBinding symbol) "artifact reference has no binding"
    Local _ _ -> Right ()
  Right contract

-- Definition count excludes re-exports but includes private values and
-- the entry. Even zero-binding modules register their package. A completely
-- empty inventory has no module from which to derive the package name.
valueCount :: Inventory -> String -> Either String Int
valueCount (Inventory _ _ packages _) package = do
  ensure (stringLength package > 0) "empty artifact package"
  case M.lookup compareString package packages of
    Just (PackageValues total _) -> Right total
    Nothing -> if M.null packages then Right 0 else Left "unknown artifact package"
