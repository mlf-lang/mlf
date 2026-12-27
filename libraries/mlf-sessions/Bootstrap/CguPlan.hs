-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Planning only. The caller supplies checked module dependencies (imports,
-- grants and free definitions) separately from actual run-time references.
module Bootstrap.CguPlan
  ( CguId,
    cguId,
    idHex,
    members,
    initSymbol,
    plan,
    runtimeInitOrder,
    Entity,
    entitySymbol,
    rootSymbol,
    original,
    callerOf,
    arityOf,
    protectedOf,
    getter,
    canonical,
    worker,
    checkCollisions,
    AdapterPolicy (..),
    canonicalArity,
    adapterArity,
    KeyField (..),
    compareFields,
    uniqueFields,
    fieldsDigest,
    attempt,
    need,
  )
where

import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.ArtifactReader as R
import qualified Bootstrap.Dependency as D
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.IntSet as S
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as F
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- Only the fixed identity schemas below construct untagged wire values. Count and measure a frame once, then stream
-- its fields to one bounded buffer. All widths are in bytes, including
-- those of nested frames. A negative length propagates overflow.
data Encoding = TextBytes !Int String | Number !Int | Flag !Bool | Frame !Int !Int [Encoding]

utf8 :: String -> Encoding
utf8 s = TextBytes (stringUtf8Length s) s

number :: Int -> Encoding
number = Number

flag :: Bool -> Encoding
flag = Flag

width :: Encoding -> Int
width item = case item of
  TextBytes n _ -> n
  Number _ -> 8
  Flag _ -> 1
  Frame n _ _ -> n

frame :: [Encoding] -> Encoding
frame items =
  let add n item =
        let k = width item
         in if n < 0 || k < 0 || k > 4294967291 - n then 0 - 1 else n + 4 + k
   in Frame (foldlStrict add 4 items) (length items) items

-- Sort by the actual wire order, including the length before each child.
-- Only compare values of the same schema. Variant tags precede payloads.
compareEncoding :: Encoding -> Encoding -> Int
compareEncoding left right = case (left, right) of
  (TextBytes _ s, TextBytes _ t) -> compareString s t
  (Number a, Number b) -> compareInt a b
  (Flag a, Flag b) -> compareInt (if a then 1 else 0) (if b then 1 else 0)
  (Frame _ n xs, Frame _ m ys) -> comparePair compareInt (compareList fieldOrder) (n, xs) (m, ys)
  _ -> panic "unlike CGU wire schemas"

fieldOrder x y =
  let order = compareInt (width x) (width y)
   in if order == 0 then compareEncoding x y else order

put32 :: Int -> Int -> IO ()
put32 buf n = do
  R.require (n >= 0 && n <= 4294967295) "CGU unsigned word"
  byteBufPutU8 buf (unsignedShiftRInt n 24)
  byteBufPutU8 buf (andInt (unsignedShiftRInt n 16) 255)
  byteBufPutU8 buf (andInt (unsignedShiftRInt n 8) 255)
  byteBufPutU8 buf (andInt n 255)

emit :: Int -> Encoding -> IO ()
emit buf item = case item of
  TextBytes _ s -> byteBufPutUtf8 buf s
  -- Lengths/counts are u32. Payload integers need 64 bits, in
  -- particular LLVM.Library.crateConstructorTags uses a 47-bit modulus.
  Number n -> do
    R.require (n >= 0) "CGU negative integer"
    put32 buf (unsignedShiftRInt n 32)
    put32 buf (andInt n 4294967295)
  Flag yes -> byteBufPutU8 buf (if yes then 1 else 0)
  Frame _ count fields -> do
    put32 buf count
    emitFields buf fields

emitFields :: Int -> [Encoding] -> IO ()
emitFields buf fields = case fields of
  [] -> ioReturn ()
  x : xs -> do
    put32 buf (width x)
    emit buf x
    emitFields buf xs

attempt :: forall a. IO a -> IO (Either String a)
attempt action =
  catchIOError
    (action >>= \v -> ioReturn (Right v))
    (\e -> ioReturn (Left (textFromChars (ioeGetErrorString e))))

need :: forall a. Either String a -> IO a
need = either (\e -> ioError (userError (textToChars e))) ioReturn

digest :: Encoding -> IO String
digest item = do
  let size = width item
  R.require (size >= 0 && size <= 268435456) "CGU frame size"
  buf <- R.checked (newByteBufOrError 0 size)
  catchIOError
    ( do
        emit buf item
        actual <- R.checked (byteBufLengthOrError buf)
        R.require (actual == size) "CGU frame length"
        h <- R.checked sha256StartOrError
        result <-
          catchIOError
            ( do
                err <- sha256FeedByteBufOrError h buf
                R.require (eqString err "") err
                R.checked (sha256FinishOrError h)
            )
            ( \e -> do
                sha256Abort h
                ioError e
            )
        byteBufAbort buf
        ioReturn result
    )
    ( \e -> do
        byteBufAbort buf
        ioError e
    )

ownerKey :: O.Owner -> Encoding
ownerKey (O.Owner p m) = frame [utf8 p, utf8 m]

validOwner (O.Owner p m) = stringLength p > 0 && stringLength m > 0

data CguId = CguId String [O.Owner]

idHex (CguId key _) = key

members (CguId _ owners) = owners

initSymbol unit = "mlf_u_" ++ idHex unit ++ "_init"

cguId :: [O.Owner] -> IO (Either String CguId)
cguId owners =
  attempt
    ( do
        R.require (not (null owners) && all validOwner owners) "invalid CGU owners"
        let cmp a b = compareEncoding (ownerKey a) (ownerKey b)
            ordered = Set.toAscList (Set.fromList cmp owners)
        key <- digest (frame [utf8 "mlf.cgu.id/v1", frame (map ownerKey ordered)])
        ioReturn (CguId key ordered)
    )

-- No spelling introduced by a forwarding scope participates in this key.
-- Inventory resolution checks the exact grant and rejects non-bindings.
data Entity = Entity O.Owner O.Symbol !Int !Bool Encoding String

callerOf (Entity owner _ _ _ _ _) = owner

arityOf (Entity _ _ n _ _ _) = n

protectedOf (Entity _ _ _ protected _ _) = protected

original (Entity _ sym _ _ _ _) = sym

entityKey (Entity _ _ _ _ key _) = key

getter (Entity _ _ _ _ _ h) = "mlf_g_" ++ h

canonical (Entity _ _ _ _ _ h) = "mlf_c_" ++ h

worker (Entity _ _ _ _ _ h) = "mlf_w_" ++ h

-- The extensible work-product schema uses explicitly typed fields. Check
-- the budget before inspecting children (even for a lazy, unbounded tree).
-- The private untagged CGU and symbol v1 encodings remain byte-for-byte stable.
data KeyField
  = TextField String
  | WordField !Int
  | BitField !Bool
  | OwnerField O.Owner
  | EntityField Entity
  | Fields [KeyField]

encodeField :: KeyField -> Either String Encoding
encodeField = descend 16
  where
    descend remaining item = do
      ensure (remaining > 0) "CGU field depth"
      case item of
        TextField s -> Right (frame [utf8 "s", utf8 s])
        WordField n -> do
          ensure (n >= 0) "CGU negative integer"
          Right (frame [utf8 "n", number n])
        BitField b -> Right (frame [utf8 "b", flag b])
        OwnerField owner -> Right (frame [utf8 "o", ownerKey owner])
        EntityField entity -> Right (frame [utf8 "e", entityKey entity])
        Fields children -> do
          encoded <- traverseEither (descend (remaining - 1)) children
          Right (frame (utf8 "r" : encoded))

fieldsDigest :: KeyField -> IO (Either String String)
fieldsDigest field = attempt (need (encodeField field) >>= digest)

compareFields :: KeyField -> KeyField -> Either String Int
compareFields x y = do
  a <- encodeField x
  b <- encodeField y
  Right (compareEncoding a b)

uniqueFields :: [KeyField] -> Either String [KeyField]
uniqueFields fields = do
  keys <- traverseEither encodeField fields
  Right (M.elems (M.fromList compareEncoding (zip keys fields)))

identity (O.Owner p m) space role spelling parent detail =
  frame [utf8 "mlf.cgu.sym/v1", utf8 p, utf8 m, utf8 space, utf8 role, utf8 spelling, utf8 parent, detail]

definition :: O.Symbol -> Either String Encoding
definition sym =
  let make = identity (O.origin sym)
      ordinary k role parent = case k of
        O.Key _ e -> do
          ensure (F.spelling e /= "<crate-entry>") "reserved CGU entry"
          Right (make "term" role (F.spelling e) parent (utf8 ""))
      service k role = case k of
        O.Key _ e ->
          ordinary
            k
            role
            ( case F.parent e of
                Just (_, name) -> name
                Nothing -> ""
            )
   in case sym of
        O.Exposed k@(O.Key _ e) -> case F.role e of
          F.Value -> ordinary k "value" ""
          F.FieldSelector parent -> ordinary k "field" parent
          F.Method parent -> ordinary k "method" parent
          _ -> Left "non-binding CGU entity"
        O.Restricted support -> case support of
          O.Layout _ -> Left "non-binding CGU layout"
          O.Wrapper k -> service k "wrapper"
          O.DefaultMethod k -> service k "default"
          O.MethodSelector k -> service k "selector"
          O.Superclass (O.Key _ e) slot -> Right (make "type" "superclass" (F.spelling e) "" (number slot))
          O.Dictionary _ instanceKey -> Right (make "term" "dictionary" "" "" (utf8 instanceKey))

entitySymbol :: O.Inventory -> O.Owner -> G.Root -> IO (Either String Entity)
entitySymbol table caller root = case root of
  G.Bound ref@(O.Link sym) ->
    attempt
      ( do
          contract <- need (O.resolveValue table caller ref)
          key <- need (definition sym)
          h <- digest key
          case contract of
            O.Scheme ty protected -> ioReturn (Entity caller sym (canonicalArity ty) protected key h)
            O.Nominal -> need (Left "nominal CGU symbol")
      )
  G.Bound (O.Local _ _) -> ioReturn (Left "private CGU symbol")
  G.Program _ -> ioReturn (Left "entry requires root glue")

-- Glue is deliberately not an Entity and cannot be placed in a PortFact.
rootSymbol :: O.Inventory -> O.Owner -> IO (Either String String)
rootSymbol table owner@(O.Owner pkg _) = case O.entry table pkg of
  Just (who, _) ->
    attempt
      ( do
          R.require (O.compareOwner who owner == 0) "wrong CGU entry owner"
          h <- digest (identity owner "root" "entry" "<crate-entry>" "" (utf8 ""))
          ioReturn ("mlf_g_" ++ h)
      )
  Nothing -> ioReturn (Left "missing CGU entry")

-- Compare original keys even across kinds of entry point. This function
-- also accepts independently observed object identities for replay.
checkCollisions :: [(String, O.Symbol)] -> Either String ()
checkCollisions rows = do
  let step seen (h, sym) = case M.lookup compareString h seen of
        Nothing -> let next = M.insert compareString h sym seen in seq next (Right next)
        Just other -> do
          ensure (O.compareSymbol other sym == 0) "CGU symbol collision"
          Right seen
  _ <- foldEither step M.empty rows
  Right ()

data AdapterPolicy = AdapterCap !Int

-- This is a saturation criterion only. It supplies no WHNF or demand fact.
canonicalArity :: XType -> Int
canonicalArity ty = case ty of
  XForall _ _ body -> canonicalArity body
  _ -> arrows 0 ty

arrows :: Int -> XType -> Int
arrows n ty = case ty of
  XArrow _ result -> let next = n + 1 in seq next (arrows next result)
  _ -> n

-- A larger function falls back to its getter, never a partial adapter.
adapterArity :: AdapterPolicy -> XType -> Int
adapterArity (AdapterCap cap) ty =
  let n = canonicalArity ty in if n <= cap then n else 0

-- Kosaraju over sorted dense IDs. Dependency.finishOrder uses explicit
-- Enter/Leave tasks. The transpose pass only needs a work list. Dense
-- IDs and traversal order never enter a CGU name.

graph :: [(O.Owner, [O.Owner])] -> Either String (V.IndexVec D.ModuleVertex O.Owner, D.Rows D.ModuleVertex)
graph input = do
  let cmp = O.compareOwner
      table = M.fromList cmp input
      vertices = V.fromList (M.keys table)
      index = M.fromList cmp (zip (V.toList vertices) (V.indices vertices))
      lookupIndex key = case M.lookup cmp key index of
        Just i -> Right (V.toInt i)
        Nothing -> Left "missing CGU provider"
      row deps = do
        ids <- traverseEither lookupIndex deps
        Right (V.fromList (map V.fromInt (S.toAscList (S.fromList ids))))
  ensure (M.size table == length input) "duplicate CGU owner"
  edges <- traverseEither row (M.elems table)
  Right (vertices, D.Rows (V.fromList edges))

dependencies :: D.Rows D.ModuleVertex -> Int -> [Int]
dependencies rows i = map V.toInt (D.neighbors rows (V.fromInt i))

data Partition = Partition !IntSet [[Int]]

flood :: IntMap [Int] -> IntSet -> [Int] -> [Int] -> (IntSet, [Int])
flood back seen pending acc = case pending of
  [] -> (seen, S.toAscList (S.fromList acc))
  i : rest ->
    if S.member i seen
      then flood back seen rest acc
      else
        let next = S.insert i seen
            todo = foldlStrict (\more j -> j : more) rest (I.findWithDefault [] i back)
         in seq next (seq todo (flood back next todo (i : acc)))

component back state@(Partition seen groups) root =
  let i = V.toInt root
   in if S.member i seen
        then state
        else case flood back seen [i] [] of
          (next, group) -> Partition next (group : groups)

-- A dependency must already have been closed or be in this component.
certify :: D.Rows D.ModuleVertex -> IntSet -> [Int] -> Either String IntSet
certify rows closed group = do
  let next = foldlStrict (\seen i -> S.insert i seen) closed group
      available j = S.member j next
  ensure (all (\i -> all available (dependencies rows i)) group) "cyclic CGU dependencies"
  seq next (Right next)

plan :: [(O.Owner, [O.Owner])] -> Either String [[O.Owner]]
plan input = do
  ensure (all (\row -> validOwner (fst row)) input) "invalid CGU owner"
  (nodes, rows) <- graph input
  let roots = V.indices nodes
      transpose back vertex =
        let i = V.toInt vertex
         in foldlStrict (\acc j -> I.insertWith append j [i] acc) back (dependencies rows i)
      back = foldlStrict transpose I.empty roots
      Partition _ groups = foldlStrict (component back) (Partition S.empty []) (D.finishOrder rows roots)
  seen <- foldEither (certify rows) S.empty groups
  ensure (S.size seen == V.count nodes) "incomplete CGU plan"
  Right (map (map (\i -> V.at nodes (V.fromInt i))) groups)

-- Edges are only actual references (including direct and fallback calls).
-- The row key, not its position in a previous compile plan, is the ID.
runtimeInitOrder :: String -> [(String, [String])] -> Either String [String]
runtimeInitOrder entry input = do
  -- Keep original names alongside the dense edges. Missing names are
  -- checked only for reached rows, including edges omitted by buildGraph.
  let normalize (k, ds) = (k, Set.toAscList (Set.fromList compareString ds))
      dag = D.buildGraph fst snd (\_ -> Nothing) (map normalize input)
      D.NamedGraph index nodes rows = dag
      check closed (k, deps) = do
        ensure (all (\d -> M.member compareString d index) deps) "missing CGU provider"
        ensure (all (\d -> Set.member compareString d closed) deps) "cyclic CGU dependencies"
        let next = Set.insert compareString k closed
        seq next (Right next)
  ensure (M.size index == length input) "duplicate CGU owner"
  case D.graphId dag entry of
    Nothing -> Left "missing CGU entry"
    Just start -> do
      let ordered = map (V.at nodes) (reverse (D.finishOrder rows [start]))
      _ <- foldEither check Set.empty ordered
      Right (map fst ordered)
