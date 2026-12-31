-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Package assembly for the standalone pair codec. Resolution, declaration
-- projection, definition order and argument targets come from the caller.
-- Neither a directory nor the body naming a root establishes its owner.
module Bootstrap.ArtifactManifest
  ( Context (..), Definition (..), Dependency (..), Part (..), Surface (..),
    outline, Edges (..), header, versioned, word, flag, symbol, choice, unit, providerPaths, objectHeader, interfaceHeader, part, surface, recordingPart, sameSurface, assemble, assembleResolved, checkView, checkIdentity, validDigest,
  )
where

import Bootstrap.ArtifactDeclarations (Codec (..), via, name, pair, triple, list, get, put)
import qualified Bootstrap.ArtifactDeclarations as D
import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.ArtifactTerms as X
import qualified Bootstrap.ArtifactTypes as T
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.Map as M
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- Dependency package, logical contract digest, location and file digest.
-- Projection must be idempotent on the declaration surface.
-- External scopes and blocks are supplied by already admitted providers.
-- Providers require a local module. A completely empty package with no
-- providers and a local module with no bindings are both supported.
data Dependency = Dependency String String String String
data Definition = Definition G.Root [(XName,O.Reference)]
data Context = Context String [Dependency] [O.Scope] [O.Block] [Definition]
                       (O.Owner -> D.Declarations -> Either String D.Declarations)

-- Body ordinals index the independent definition order. Storage order is
-- local to the module. Private slots are never written to a package table.
data Part = Part O.Block D.Declarations [(Int,G.Body)]
data Surface = Surface O.Owner [(O.Port,O.Contract)] D.Declarations

word = Codec T.putWord T.getWord
flag :: Codec Bool
flag = Codec (\yes -> T.putWord (if yes then 1 else 0)) (\input -> do
  (n,next) <- T.getWord input
  W.checkRead (n <= 1) "manifest tag"
  W.returnRead (n == 1,next))

choice :: forall a b. Codec a -> Codec b -> Codec (Either a b)
choice left right = Codec write read
  where
    write value out = case value of
      Left x -> T.putWord 0 out >>= put left x
      Right y -> T.putWord 1 out >>= put right y
    read input = do
      (second,next) <- get flag input
      case second of
        True -> do
          (y,after) <- get right next
          W.returnRead (Right y,after)
        False -> do
          (x,after) <- get left next
          W.returnRead (Left x,after)

unit :: Codec ()
unit = Codec (\() out -> ioReturn out) (\input -> W.returnRead ((),input))

section :: forall a. (T.Budget -> a -> IO (Either String (ByteArray,T.Budget))) ->
                     (T.Budget -> ByteArray -> IO (Either String (a,T.Budget))) -> Codec a
section encode decode = Codec (\v -> T.putSection (\budget -> encode budget v)) (T.getSection decode)

-- Preserve exact binder IDs in TY and exact hints even for repeated IDs.
scheme :: Codec XType
scheme = Codec (\ty -> T.sizedSection (\budget -> T.measureTypes budget [ty]) (\budget -> T.encode budget [ty])) (\input -> do
  (types,next) <- T.getSection T.decode input
  case types of
    [ty] -> W.returnRead (ty,next)
    _ -> W.failRead "manifest scheme count")

hint = via (\n -> if eqString n "" then Left () else Right n) (either (const "") id) (choice unit name)
binder = via (\(XName i n) -> (i,n)) (\(i,n) -> XName i n) (pair (Codec T.putFixed T.getFixed) hint)
owner = via (\(O.Owner p m) -> (p,m)) (\(p,m) -> O.Owner p m) (pair name name)
key = via (\(O.Key p e) -> (p,e)) (\(p,e) -> O.Key p e) (pair name D.entity)

keyFields (O.Key p e) rest = T.LabelField p (D.entityFields e rest)

supportFields value rest = case value of
  O.Layout k -> T.CodeField 0 (keyFields k rest)
  O.Wrapper k -> T.CodeField 1 (keyFields k rest)
  O.DefaultMethod k -> T.CodeField 2 (keyFields k rest)
  O.Superclass k n -> T.CodeField 3 (keyFields k (T.CodeField n rest))
  O.Dictionary o s -> T.CodeField 4 (ownerFields o (T.LabelField s rest))
  O.MethodSelector k -> T.CodeField 5 (keyFields k rest)
  where
    ownerFields (O.Owner p m) more = T.LabelField p (T.LabelField m more)

support :: Codec O.Support
support = Codec write read
  where
    write value = T.putFields (supportFields value T.EndFields)
    read input = do
      (tag,next) <- T.getWord input
      let simple build = do
            (k,after) <- get key next
            W.returnRead (build k,after)
      case tag of
        0 -> simple O.Layout
        1 -> simple O.Wrapper
        2 -> simple O.DefaultMethod
        3 -> do
          ((k,n),after) <- get (pair key word) next
          W.returnRead (O.Superclass k n,after)
        4 -> do
          ((o,s),after) <- get (pair owner name) next
          W.returnRead (O.Dictionary o s,after)
        5 -> simple O.MethodSelector
        _ -> W.failRead "manifest support"

symbol = via (\v -> case v of
  O.Exposed k -> Left k
  O.Restricted s -> Right s) (either O.Exposed O.Restricted) (choice key support)

port = via (\v -> case v of
  O.Alias n k -> Left (n,k)
  O.Grant s -> Right s) (either (uncurry O.Alias) O.Grant) (choice (pair name key) support)

binding = pair scheme flag
contract = via (\v -> case v of
  O.Nominal -> Left ()
  O.Scheme t b -> Right (t,b)) (either (const O.Nominal) (uncurry O.Scheme)) (choice unit binding)

member :: Codec O.Member
member = via lower raise (choice (pair symbol contract) (choice (triple word name binding) binding))
  where
    lower v = case v of
      O.Shared k c -> Left (k,c)
      O.Private i n t b -> Right (Left (i,n,(t,b)))
      O.Entry t b -> Right (Right (t,b))
    raise = either (uncurry O.Shared) (either (\(i,n,(t,b)) -> O.Private i n t b) (uncurry O.Entry))

referenceFields who ref rest = case ref of
  O.Link sym -> T.CodeField 1 (symbolFields sym)
  O.Local actual i ->
    if O.compareOwner who actual == 0 then T.CodeField 0 (T.CodeField i rest)
    else T.InvalidField "foreign artifact private slot"
  where
    symbolFields sym = case sym of
      O.Exposed k -> T.CodeField 0 (keyFields k rest)
      O.Restricted s -> T.CodeField 1 (supportFields s rest)

reference :: O.Owner -> Codec O.Reference
reference who = Codec write read
  where
    wire = choice word symbol
    write ref = T.putFields (referenceFields who ref T.EndFields)
    read input = do
      (value,next) <- get wire input
      W.returnRead (either (O.Local who) O.Link value,next)

-- Fixed IDs and optional hints belong to the enclosing module. Count each
-- list at its own position, with the ordinary reader and remaining limits.
binderFields (XName i n) rest =
  T.FixedField i (if eqString n "" then T.CodeField 0 rest else T.CodeField 1 (T.LabelField n rest))

fieldList :: forall a. (a -> T.Fields -> T.Fields) -> Codec a -> Codec [a]
fieldList lower item = Codec write (get (list item))
  where
    fields xs = case xs of
      [] -> T.EndFields
      v : vs -> lower v (fields vs)
    write xs out = do
      count <- T.outputCount xs out
      T.putFields (T.CodeField count (fields xs)) out

portRows who = fieldList (\(n,r) rest -> binderFields n (referenceFields who r rest)) (pair binder (reference who))
occurrences = fieldList binderFields binder

body :: O.Owner -> Codec G.Body
body who = via (\(G.Body r ps x ns) -> ((r,ps),(x,ns)))
               (\((r,ps),(x,ns)) -> G.Body r ps x ns)
               (pair (pair root (portRows who)) (pair (section X.encode X.decode) occurrences))
  where
    root = via (\v -> case v of
      G.Bound ref -> Left ref
      G.Program o -> Right o) (either G.Bound G.Program) (choice (reference who) owner)

declarations = Codec (\dc -> T.sizedSection (\b -> D.measure b dc) (\b -> D.encode b dc)) (T.getSection D.decode)

part :: Codec Part
part = partUsing declarations

-- Record only during this ordered assembly, before writing the body count.
recordingPart start remember = partUsing (Codec (\dc -> T.rememberSection start (\b -> D.encode b dc) remember) (T.getSection D.decode))

partUsing section = Codec write read
  where
    fields o = triple (list member) section (list (pair word (body o)))
    write (Part (O.Block o ms) dc xs) out = put owner o out >>= put (fields o) (ms,dc,xs)
    read input = do
      (o,next) <- get owner input
      ((ms,dc,xs),after) <- get (fields o) next
      W.returnRead (Part (O.Block o ms) dc xs,after)

surface :: Codec Surface
surface = surfaceUsing declarations

-- Only for the unchanged DC value of the corresponding Part from the
-- same assembly. Neither owner identity nor length establishes this.
sameSurface child = surfaceUsing (Codec (\dc -> T.repeatSection child (\b -> D.encode b dc)) (T.getSection D.decode))

surfaceUsing section = via (\(Surface o ps dc) -> (o,ps,dc)) (\(o,ps,dc) -> Surface o ps dc)
              (triple owner (list (pair port contract)) section)

group = via (\v -> case v of
  G.Single i -> Left i
  G.Recursive is -> Right is) (either G.Single G.Recursive) (choice word (list word))

-- The object commits to the ordered logical contracts only. The interface
-- additionally pins the complete object and the real prerequisite files.
logical = triple name (list (pair name name)) (list name)
objectHeader = pair logical (list group)
interfaceHeader = triple logical (list (pair name name)) name

validDigest :: String -> Bool
validDigest s =
  let digit c = (c >= 48 && c <= 57) || (c >= 97 && c <= 102)
   in stringLength s == 64 && all (\i -> digit (stringCodeAt s i)) (range 0 63)

sameOwner a b = O.compareOwner a b == 0
localTo p (O.Owner q _) = eqString p q
ownerOf (O.Block o _) = o
partBlock (Part block _ _) = block
portSymbol p = case p of
  O.Alias _ k -> O.Exposed k
  O.Grant s -> O.Restricted s

-- Direct dependency order is distinct from the transitive provider table.
-- A direct edge carries the existing semantic fingerprint. Paths come only
-- from the interface's physical inventory, never from the object header.
-- Trusted ordered input from the resolver. The codec binds these values
-- to both files. It does not derive visibility, grants or entry authority
-- from a metadata read. Check reads against independent resolver inputs.
data Edges = Edges [(String,String)] [(String,[String])] (Maybe (String,XType,Bool))

edges :: Codec Edges
edges = via lower raise (triple (list (pair name name)) (list (pair name (list name)))
                            (choice unit (triple name scheme flag)))
  where
    lower (Edges deps reach entry) = (deps,reach,maybe (Left ()) Right entry)
    raise (deps,reach,entry) = Edges deps reach (either (const Nothing) Just entry)

-- Both production headers carry the same checker and builtin dictionary
-- identity. Check it even for an interface-only read. Standalone headers
-- end before the extension and still consume their entire bounded section.
header :: forall a. Maybe String -> Codec a -> Codec (a,Maybe Edges)
header = versioned 3

versioned :: forall a. Int -> Maybe String -> Codec a -> Codec (a,Maybe Edges)
versioned version checker base = Codec write read
  where
    write (value,extra) out = do
      next <- put base value out
      case (checker,extra) of
        (Nothing,Nothing) -> ioReturn next
        (Just expected,Just row) -> T.putWord version next >>= put edges row >>= put name expected
        (Just _,Nothing) -> ioError (userError (textToChars "missing artifact edges"))
        _ -> ioError (userError (textToChars "unexpected artifact edges"))
    read input = do
      (value,next) <- get base input
      case checker of
        Nothing -> W.returnRead ((value,Nothing),next)
        Just expected -> do
          (tag,more) <- T.getWord next
          W.checkRead (tag == version) "artifact edges version"
          (extra,after) <- get edges more
          (actual,final) <- get name after
          W.checkRead (eqString expected actual) "artifact checker identity"
          W.returnRead ((value,Just extra),final)

providerPaths pkg deps = do
  ensure (stringLength pkg > 0) "empty artifact package"
  let add names (Dependency p logicalId path pin) = do
        ensure (stringLength p > 0 && p /= pkg && M.notMember compareString p names) "artifact dependency"
        ensure (stringLength path > 0 && validDigest logicalId && validDigest pin) "artifact dependency pin"
        let updated = M.insert compareString p path names
        seq updated (Right updated)
  foldEither add M.empty deps

-- Scope order determines stable storage order. A dependency is addressed
-- by package, never by its path. Empty imports still require a provider.
inventory :: Context -> [O.Block] -> Either String O.Inventory
inventory (Context pkg deps scopes providers _ _) blocks = do
  let current (O.Scope o _ _) = localTo pkg o
      expected = map (\(O.Scope o _ _) -> o) (filter current scopes)
      addProvider names (O.Block (O.Owner p _) _) = M.insert compareString p () names
  ensure (eqList sameOwner expected (map ownerOf blocks)) "artifact module order"
  ensure (null providers || not (null blocks)) "artifact providers without local module"
  declared <- providerPaths pkg deps
  let supplied = foldlStrict addProvider M.empty providers
  ensure (eqList eqString (M.keys declared) (M.keys supplied)) "artifact provider set"
  O.assemble scopes (append providers blocks)

-- Recover only definitions offered by their original owner. Multiple local
-- aliases may name one definition. The caller compares *all* projected
-- rows, including any second alias and any re-export, to the encoded bytes.
checkView :: Context -> [Surface] -> Either String [Surface]
checkView context@(Context _ _ _ _ _ expose) views = do
  let block (Surface o rows _) =
        let add table (p,c) =
              let s = portSymbol p
               in if sameOwner o (O.origin s) then M.insert O.compareSymbol s (O.Shared s c) table else table
         in O.Block o (M.elems (foldlStrict add M.empty rows))
  table <- inventory context (map block views)
  let project (Surface o _ dc) = do
        ports <- O.project table o
        visible <- expose o dc
        Right (Surface o ports visible)
  traverseEither project views

-- Only for the identity projection returned directly by assembleResolved.
-- Every Shared member has a local export and a unique defining symbol.
-- Removing private slots and entries cannot change any seed or import edge.
-- Match the original ordered scopes, including aliases and empty modules,
-- and resolve each export at its consumer against the full inventory.
checkIdentity :: Context -> O.Inventory -> [Part] -> [Surface] -> Either String ()
checkIdentity (Context pkg _ scopes _ _ _) table parts views = do
  let current (O.Scope o _ _) = localTo pkg o
  walk (filter current scopes) parts views
  where
    walk [] [] [] = Right ()
    walk (O.Scope o _ exports : more) (Part block _ _ : rest) (Surface actual rows _ : later) = do
      ensure (sameOwner o (ownerOf block) && sameOwner o actual) "artifact module order"
      check o exports rows
      walk more rest later
    walk _ _ _ = Left "artifact module order"

    check _ [] [] = Right ()
    check o (p : ps) ((q,c) : qs) = do
      let sym = portSymbol p
      ensure (alias p q && O.compareSymbol sym (portSymbol q) == 0) "artifact export identity"
      expected <- O.resolve table o (O.Link sym)
      ensure (same expected c) "artifact export contract"
      check o ps qs
    check _ _ _ = Left "artifact export coverage"

    alias (O.Alias a _) (O.Alias b _) = eqString a b
    alias (O.Grant _) (O.Grant _) = True
    alias _ _ = False

    same O.Nominal O.Nominal = True
    same (O.Scheme a x) (O.Scheme b y) = x == y && O.exact a b
    same _ _ = False

sameRef a b = case (a,b) of
  (O.Local x i,O.Local y j) -> i == j && sameOwner x y
  (O.Link x,O.Link y) -> O.compareSymbol x y == 0
  _ -> False

sameParam (XName i a,x) (XName j b,y) = i == j && eqString a b && sameRef x y

-- Before flattening, require three independent owners to agree: enclosing
-- module, body root, and definition at this ordinal. Local 0 is not global.
bindBody :: O.Owner -> IntMap Definition -> (Int,G.Body) -> Either String G.Body
bindBody o definitions (index,row@(G.Body actual ps _ _)) =
  case I.lookup index definitions of
    Nothing -> Left "artifact definition index"
    Just (Definition expected targets) -> do
      let matches = case (actual,expected) of
            (G.Program x,G.Program y) -> sameOwner o x && sameOwner x y
            (G.Bound a,G.Bound b) ->
              let who = case a of
                    O.Local x _ -> x
                    O.Link s -> O.origin s
               in sameOwner o who && sameRef a b
            _ -> False
      ensure matches "artifact body owner"
      ensure (eqList sameParam ps targets) "artifact parameter target"
      Right row

assemble :: Context -> [Part] -> Either String ([Surface],[G.Group])
assemble context parts = do
  (views,groups,_) <- assembleResolved context parts
  Right (views,groups)

-- Keep the exact resolution already used by the pair reader for X.Check.
assembleResolved :: Context -> [Part] -> Either String ([Surface],[G.Group],O.Inventory)
assembleResolved context@(Context pkg _ _ _ defs expose) parts = do
  table <- inventory context (map partBlock parts)
  let indexed = I.fromList (mapIndexed (\i d -> (i,d)) defs)
      one (Part (O.Block o _) dc rows) = do
        bound <- traverseEither (bindBody o indexed) rows
        ports <- O.project table o
        visible <- expose o dc
        Right (Surface o ports visible,bound)
  regions <- traverseEither one parts
  groups <- G.plan table pkg (map (\(Definition r _) -> r) defs) (concatMap snd regions)
  Right (map fst regions,groups,table)

-- Read exactly the owner, checked contracts, ordinals and open ports.
-- Neither the declaration nor the term section is interpreted here.
outline input = do
  (who,start) <- get owner input
  let skip = Codec (\() out -> ioReturn out) T.skipChild
      root = choice (reference who) owner
      bindingRow = pair (pair root (portRows who)) (pair skip occurrences)
      values = triple (list member) skip (list (pair word bindingRow))
  ((ms,(),rows),end) <- get values start
  let item (i,((target,ps),_)) = (i,(either G.Bound G.Program target,map snd ps))
  W.returnRead ((O.Block who ms,map item rows),end)
