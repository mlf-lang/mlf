-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- The private KeyIndex lookup/insertion below is adapted from Bootstrap.IntMap.
-- Adapted from containers-0.8.1 Data.IntMap.Internal (lazy values).
-- Copyright (c) Daan Leijen 2002; Andriy Palamarchuk 2008; wren romano 2016.
-- BSD-3-Clause; see tools/release/licenses/containers-0.8.1.txt.
-- The Glasgow Haskell Compiler License
--
-- Copyright 2004, The University Court of the University of Glasgow.
-- All rights reserved.
--
-- Redistribution and use in source and binary forms, with or without
-- modification, are permitted provided that the following conditions are met:
--
-- - Redistributions of source code must retain the above copyright notice,
-- this list of conditions and the following disclaimer.
--
-- - Redistributions in binary form must reproduce the above copyright notice,
-- this list of conditions and the following disclaimer in the documentation
-- and/or other materials provided with the distribution.
--
-- - Neither name of the University nor the names of its contributors may be
-- used to endorse or promote products derived from this software without
-- specific prior written permission.
--
-- THIS SOFTWARE IS PROVIDED BY THE UNIVERSITY COURT OF THE UNIVERSITY OF
-- GLASGOW AND THE CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES,
-- INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND
-- FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
-- UNIVERSITY COURT OF THE UNIVERSITY OF GLASGOW OR THE CONTRIBUTORS BE LIABLE
-- FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
-- DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
-- SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
-- CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
-- LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY
-- OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH
-- DAMAGE.
module Bootstrap.Bitstream
  ( Value (..),
    AtomShapes (..),
    encodeAtoms,
    encodeRootsWithAtoms,
    encodeMappedRootsWithAtoms,
    Limits (..),
    Entry (..),
    Symbol (..),
    Tables (..),
    PlannedTables (..),
    Layout (..),
    Cursor (..),
    Read (..),
    Header (..),
    Parsed (..),
    CanonicalTask (..),
    planRootBounded,
    planLayoutRootBounded,
    encodeRootBounded,
    encodeRootBoundedWithWork,
    decodeGraphRootBounded,
    defaultLimits,
    indexedTextLimits,
    maxBytes,
    maxSymbols,
    maxSymbolBytes,
    maxTotalSymbolBytes,
    maxNodes,
    maxEdges,
    maxDepth,
    maxExpandedWork,
    validLimits,
    magic,
    hasMagicPrefix,
    hasMagic,
    matchMagic,
    entryKind,
    compareIds,
    compareEntry,
    charge,
    boundedLength,
    boundedLengthAt,
    scalar,
    scalarBytes,
    utf8Size,
    utf8SizeAt,
    entryEdges,
    takeIds,
    plan,
    zigzag,
    unzigzag,
    varBytes,
    referenceWidth,
    bytesForBits,
    symbolSize,
    nodeBits,
    layout,
    putBits,
    putVar,
    putScalar,
    putText,
    putSymbols,
    putReferences,
    putEntry,
    putEntries,
    putWords,
    putHeader,
    crcNibble,
    crcByte,
    checksum,
    checksumAt,
    encode,
    encodeChecked,
    encodeTables,
    encodeTablesOwned,
    returnRead,
    bindRead,
    failRead,
    checkRead,
    liftEither,
    getBits,
    getBitsAt,
    remainingBits,
    getVar,
    getVarAt,
    getNat,
    finishSection,
    runSection,
    getHeader,
    getContinuation,
    getUtf8,
    getUtf8At,
    strictUtf8,
    strictUtf8Checked,
    strictUtf8Prefix,
    strictUtf8PrefixChecked,
    getSymbols,
    getSymbolsAt,
    parsedEntry,
    parsedValue,
    parsedDepth,
    parsedWork,
    getChildIds,
    getEntry,
    buildChildren,
    buildParsed,
    getNodes,
    getNodesAt,
    getRoots,
    getRootsAt,
    canonicalGraph,
    canonicalTasks,
    collectRoots,
    decode,
    decodeChecked,
    decodeTables,
    Graph,
    GraphNode (..),
    decodeGraph,
    decodeGraphWithText,
    decodeGraphWithGate,
    firstShortTextMatches,
    graphRoots,
    graphNodeCount,
    lookupGraphNode,
    ResourceStats,
    planMeasured,
    planGraph,
    GraphPlan,
    prepareGraphPlan,
    prepareGraphPlanWithAtoms,
    realizeGraphPlan,
    graphNodeDepth,
    graphResourceStats,
    graphExpandedWork,
    graphAdmittedWork,
    resourceBytes,
    resourceNodes,
    resourceEdges,
    resourceSymbols,
    resourceSymbolBytes,
    resourceDepth,
    resourceMaxSymbolBytes,
    resourceExpandedNodes,
    resourceExpandedTextBytes,
    resourceExpandedWork,
  )
where

import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntTree as KeyBits
import qualified Bootstrap.Map as M
import Bootstrap.Std
import Bootstrap.Types hiding (Graph (..))
import MLF.Primitive

-- The schema above this layer owns constructor tags and field types. VBits
-- is an arbitrary Int64 bit pattern, not a nonnegative numeric quantity.
data Value = VInt Int | VBits Int | VText String | VNode Int [Value]

data Limits = Limits Int Int Int Int Int Int Int Int | IndexedText Limits

defaultLimits :: Limits
defaultLimits =
  Limits
    268435456
    1048576
    16777216
    134217728
    4194304
    16777216
    16384
    67108864

-- Typed graph readers retain text from the symbol table by index. Charge
-- physical UTF-8 bytes in that table and bound expanded node visits
-- independently. Generic expansion keeps charging text at each occurrence.
indexedTextLimits :: Limits
indexedTextLimits = IndexedText defaultLimits

indexesText :: Limits -> Bool
indexesText (IndexedText _) = True
indexesText _ = False

expandedLimits :: Limits -> Limits
expandedLimits (IndexedText limits) = expandedLimits limits
expandedLimits limits = limits

textOccurrenceWork :: Limits -> Int -> Int
textOccurrenceWork (IndexedText _) _ = 0
textOccurrenceWork _ bytes = bytes

subtreeOccurrenceWork :: Limits -> Int -> Int -> Int
subtreeOccurrenceWork (IndexedText _) nodes _ = nodes
subtreeOccurrenceWork _ _ work = work

maxBytes :: Limits -> Int
maxBytes (Limits x _ _ _ _ _ _ _) = x
maxBytes (IndexedText limits) = maxBytes limits

maxSymbols :: Limits -> Int
maxSymbols (Limits _ x _ _ _ _ _ _) = x
maxSymbols (IndexedText limits) = maxSymbols limits

maxSymbolBytes :: Limits -> Int
maxSymbolBytes (Limits _ _ x _ _ _ _ _) = x
maxSymbolBytes (IndexedText limits) = maxSymbolBytes limits

maxTotalSymbolBytes :: Limits -> Int
maxTotalSymbolBytes (Limits _ _ _ x _ _ _ _) = x
maxTotalSymbolBytes (IndexedText limits) = maxTotalSymbolBytes limits

maxNodes :: Limits -> Int
maxNodes (Limits _ _ _ _ x _ _ _) = x
maxNodes (IndexedText limits) = maxNodes limits

maxEdges :: Limits -> Int
maxEdges (Limits _ _ _ _ _ x _ _) = x
maxEdges (IndexedText limits) = maxEdges limits

maxDepth :: Limits -> Int
maxDepth (Limits _ _ _ _ _ _ x _) = x
maxDepth (IndexedText limits) = maxDepth limits

maxExpandedWork :: Limits -> Int
maxExpandedWork (Limits _ _ _ _ _ _ _ x) = x
maxExpandedWork (IndexedText limits) = maxExpandedWork limits

validLimits :: Limits -> Bool
validLimits (Limits bytes symbols single total nodes edges depth work) =
  bytes
    >= 80
    && bytes
    <= 2147483647
    && symbols
    >= 0
    && symbols
    <= 2147483647
    && single
    >= 0
    && single
    <= total
    && total
    <= bytes
    && nodes
    >= 0
    && nodes
    <= 2147483647
    && edges
    >= 0
    && edges
    <= 2147483647
    && depth
    >= 1
    && depth
    <= 65536
    && work
    >= 0
    && work
    <= 2147483647
validLimits (IndexedText limits) = validLimits limits

-- Aggregate root work is an explicit caller policy. Keep it in the
-- same narrow nonnegative range as the existing codec work limit.
validRootBudget :: Int -> Bool
validRootBudget work = work >= 0 && work <= 2147483647

withExpandedWork :: Limits -> Int -> Limits
withExpandedWork (Limits bytes symbols single total nodes edges depth _) work =
  Limits bytes symbols single total nodes edges depth work
withExpandedWork (IndexedText limits) work = IndexedText (withExpandedWork limits work)

magic :: String
magic = "MLFBIN\r\n"

hasMagicPrefix :: String -> Bool
hasMagicPrefix text = stringLength text >= 8 && eqString (stringSlice text 0 8) magic

hasMagic :: ByteArray -> IO Bool
hasMagic bytes = do
  size <- lengthByteArray bytes
  if size < 8 then ioReturn False else matchMagic bytes 0

matchMagic :: ByteArray -> Int -> IO Bool
matchMagic bytes position =
  if position == 8
    then ioReturn True
    else do
      byte <- readByteArray bytes position
      if byte == stringCodeAt magic position
        then matchMagic bytes (position + 1)
        else ioReturn False

-- Full shallow keys, never hash-only admission. IDs in an ENode are
-- already interned child IDs, so key equality is structural equality.
data Entry = EInt Int | EBits Int | EText Int | ENode Int [Int]

data Symbol = Symbol String Int

entryKind :: Entry -> Int
entryKind entry = case entry of
  EInt _ -> 0
  EBits _ -> 1
  EText _ -> 2
  ENode _ _ -> 3

compareIds :: [Int] -> [Int] -> Int
compareIds left right = case left of
  [] -> case right of [] -> 0; _ -> (-1)
  a : more -> case right of
    [] -> 1
    b : rest ->
      let c = compareInt a b
       in if c == 0 then compareIds more rest else c

compareEntry :: Entry -> Entry -> Int
compareEntry left right =
  let kind = compareInt (entryKind left) (entryKind right)
   in if kind /= 0
        then kind
        else case left of
          EInt a -> case right of EInt b -> compareInt a b; _ -> 0
          EBits a -> case right of EBits b -> compareInt a b; _ -> 0
          EText a -> case right of EText b -> compareInt a b; _ -> 0
          ENode tag ids -> case right of
            ENode other rest ->
              let c = compareInt tag other
               in if c == 0 then compareIds ids rest else c
            _ -> 0

-- These counts are checked and forced before publication. Keep that fact
-- visible to the native workers that unpack the state on each visit.
data SymbolState = Symbols (Map String (Int, Int)) [Symbol] !Int !Int

data NodeState = Nodes NodeIndex [Entry] !Int !Int AtomIds (KeyIndex (V.IndexVec Int Entry))

-- Descriptors name common generated shapes. A hit reuses only a
-- completely admitted node with the same tags and scalar payloads.
data AtomShapes
  = AtomShapes Int Int Int Int Int
  | NamedAtomShapes Int Int Int Int Int Int
  | WithGroundProofTags AtomShapes Int Int Int Int Int
  | WithProofCompositions AtomShapes

data ProofAtoms = NoProofAtoms | ProofAtoms Int Int Int Int Int (Maybe (String, Int, Int)) ProofCache

data NamedAtoms = NoNamedAtoms | NamedAtoms Int (Map String (Int, Int))

data AtomIds
  = NoAtomIds
  | AtomIds
      Int
      Int
      Int
      Int
      Int
      (Maybe (Int, Int))
      (IntMap (String, Int, Int))
      NamedAtoms
      ProofAtoms

emptyAtomIds shapes = case shapes of
  AtomShapes n pair p opcode empty -> AtomIds n pair p opcode empty Nothing IM.empty NoNamedAtoms NoProofAtoms
  NamedAtomShapes n pair p opcode empty named ->
    AtomIds n pair p opcode empty Nothing IM.empty (NamedAtoms named M.empty) NoProofAtoms
  WithGroundProofTags other thenTag inner bottom ctor elim -> case emptyAtomIds other of
    AtomIds n pair p opcode empty prim names named _ ->
      AtomIds
        n
        pair
        p
        opcode
        empty
        prim
        names
        named
        (ProofAtoms thenTag inner bottom ctor elim Nothing NoProofCache)
    NoAtomIds -> NoAtomIds
  -- A legacy descriptor keeps its original demand for every field.
  WithProofCompositions shapes -> case emptyAtomIds shapes of
    AtomIds n np p op empty prim names named (ProofAtoms t i b c e previous _) ->
      AtomIds n np p op empty prim names named (ProofAtoms t i b c e previous EmptyProofCache)
    other -> other

-- A hash narrows structural lookup; it never establishes equality. Exact
-- collisions use the original balanced map, so even deliberately colliding
-- inputs retain logarithmic bucket lookup instead of a linear chain.
data EntryBucket = UniqueEntry Entry Int | CollidingEntries (Map Entry Int)

-- Canonical-node interning needs exact lookup and insertion, never rank or
-- cardinality. Keep only Patricia prefixes and lazy payloads in this private
-- index; physical node counts remain in NodeState and the codec limits.
data KeyIndex a = KeyEmpty | KeyTip !Int a | KeyBranch !Int !(KeyIndex a) !(KeyIndex a)

keyTip :: forall a. Int -> a -> KeyIndex a
keyTip key value = seq key (KeyTip key value)

keyBranch :: forall a. Int -> KeyIndex a -> KeyIndex a -> KeyIndex a
keyBranch prefix left right = seq prefix (seq left (seq right (KeyBranch prefix left right)))

keyLink :: forall a. Int -> KeyIndex a -> Int -> KeyIndex a -> KeyIndex a
keyLink a left b right =
  let prefix = KeyBits.mask a (KeyBits.branchMask a b)
   in if KeyBits.left a prefix then keyBranch prefix left right else keyBranch prefix right left

keyLookup :: forall a. Int -> KeyIndex a -> Maybe a
keyLookup key tree = case tree of
  KeyEmpty -> Nothing
  KeyTip previous value -> if key == previous then Just value else Nothing
  KeyBranch prefix left right ->
    if KeyBits.left key prefix then keyLookup key left else keyLookup key right

keyInsert :: forall a. Int -> a -> KeyIndex a -> KeyIndex a
keyInsert key value tree = case tree of
  KeyEmpty -> keyTip key value
  KeyTip previous old ->
    if key == previous
      then keyTip key value
      else keyLink key (keyTip key value) previous tree
  KeyBranch prefix left right ->
    if KeyBits.nomatch key prefix
      then keyLink key (keyTip key value) prefix tree
      else
        if KeyBits.left key prefix
          then keyBranch prefix (keyInsert key value left) right
          else keyBranch prefix left (keyInsert key value right)

data EntryIndex = EntryIndex (KeyIndex EntryBucket)

emptyEntryIndex = EntryIndex KeyEmpty

mixEntry hash word = xorInt (hash * 1099511628211) word

entryHash entry = case entry of
  EInt value -> mixEntry 1 value
  EBits value -> mixEntry 2 value
  EText value -> mixEntry 3 value
  ENode tag children -> foldlStrict mixEntry (mixEntry 4 tag) children

keyLookupInt :: Int -> KeyIndex Int -> Int
keyLookupInt key tree = case tree of
  KeyEmpty -> 0 - 1
  KeyTip previous value -> if key == previous then value else 0 - 1
  KeyBranch prefix left right ->
    if KeyBits.left key prefix then keyLookupInt key left else keyLookupInt key right

lookupBucketInt :: Int -> Entry -> KeyIndex EntryBucket -> Int
lookupBucketInt hash entry tree = case tree of
  KeyEmpty -> 0 - 1
  KeyTip previous bucket ->
    if hash /= previous
      then 0 - 1
      else case bucket of
        UniqueEntry old value -> if compareEntry entry old == 0 then value else 0 - 1
        CollidingEntries entries -> case M.lookup compareEntry entry entries of
          Nothing -> 0 - 1
          Just value -> value
  KeyBranch prefix left right ->
    if KeyBits.left hash prefix then lookupBucketInt hash entry left else lookupBucketInt hash entry right

insertBucket :: Int -> Entry -> Int -> KeyIndex EntryBucket -> KeyIndex EntryBucket
insertBucket hash entry index tree = case tree of
  KeyEmpty -> keyTip hash (UniqueEntry entry index)
  KeyTip previous bucket ->
    if hash /= previous
      then keyLink hash (keyTip hash (UniqueEntry entry index)) previous tree
      else case bucket of
        UniqueEntry old value ->
          if compareEntry entry old == 0
            then keyTip hash (UniqueEntry entry index)
            else
              keyTip
                hash
                ( CollidingEntries
                    (M.insert compareEntry entry index (M.singleton old value))
                )
        CollidingEntries entries ->
          keyTip hash (CollidingEntries (M.insert compareEntry entry index entries))
  KeyBranch prefix left right ->
    if KeyBits.nomatch hash prefix
      then keyLink hash (keyTip hash (UniqueEntry entry index)) prefix tree
      else
        if KeyBits.left hash prefix
          then keyBranch prefix (insertBucket hash entry index left) right
          else keyBranch prefix left (insertBucket hash entry index right)

internIndexedInsert :: Entry -> Int -> EntryIndex -> Either Int EntryIndex
internIndexedInsert entry index (EntryIndex buckets) =
  let hash = entryHash entry; found = seq hash (lookupBucketInt hash entry buckets)
   in if found >= 0
        then Left found
        else Right (EntryIndex (insertBucket hash entry index buckets))

-- Scalar keys and bounded shallow constructors have an exact integer
-- identity. Other constructors keep hash-narrowed, full-key comparison.
-- Packed keys use two arity bits, disjoint fixed-width tag/child fields,
-- and at most 63 bits. These are indexes only; wire entries are unchanged.
-- Nullary constructors recur throughout otherwise unrelated trees.
-- Keep their exact tag index shallow and independent of child IDs.
data NodeIndex = NodeIndex (KeyIndex Int) (KeyIndex Int) (KeyIndex Int) (KeyIndex Int) EntryIndex

emptyNodeIndex = NodeIndex KeyEmpty KeyEmpty KeyEmpty KeyEmpty emptyEntryIndex

shortNodeKey tag children =
  if tag < 0 || tag >= 65536
    then Nothing
    else case children of
      [a] ->
        if a >= 0 && a < 4194304
          then Just (orInt 1 (orInt (shiftLInt tag 2) (shiftLInt a 18)))
          else Nothing
      [a, b] ->
        if a >= 0 && a < 4194304 && b >= 0 && b < 4194304
          then Just (orInt 2 (orInt (shiftLInt tag 2) (orInt (shiftLInt a 18) (shiftLInt b 40))))
          else Nothing
      [a, b, c] ->
        if tag < 1024 && a >= 0 && a < 131072 && b >= 0 && b < 131072 && c >= 0 && c < 131072
          then
            Just
              ( orInt
                  3
                  ( orInt
                      (shiftLInt tag 2)
                      (orInt (shiftLInt a 12) (orInt (shiftLInt b 29) (shiftLInt c 46)))
                  )
              )
          else Nothing
      _ -> Nothing

internNodeInsert :: Entry -> Int -> NodeIndex -> Either Int NodeIndex
internNodeInsert entry value (NodeIndex ints bits nullary short constructors) = case entry of
  EInt key ->
    let found = keyLookupInt key ints
     in if found >= 0
          then Left found
          else Right (NodeIndex (keyInsert key value ints) bits nullary short constructors)
  EBits key ->
    let found = keyLookupInt key bits
     in if found >= 0
          then Left found
          else Right (NodeIndex ints (keyInsert key value bits) nullary short constructors)
  -- Text occupies its own symbol slot in both planners. Keep the
  -- general index total for an explicitly supplied EText entry.
  EText _ -> case internIndexedInsert entry value constructors of
    Left old -> Left old
    Right next -> Right (NodeIndex ints bits nullary short next)
  ENode key [] ->
    let found = keyLookupInt key nullary
     in if found >= 0
          then Left found
          else Right (NodeIndex ints bits (keyInsert key value nullary) short constructors)
  ENode tag children -> case shortNodeKey tag children of
    Just key ->
      let found = keyLookupInt key short
       in if found >= 0
            then Left found
            else Right (NodeIndex ints bits nullary (keyInsert key value short) constructors)
    Nothing -> case internIndexedInsert entry value constructors of
      Left old -> Left old
      Right next -> Right (NodeIndex ints bits nullary short next)

data PlanState = PlanState !SymbolState !NodeState !Int

data Tables = Tables [Symbol] [Entry] [Int] Int Int Int Int

-- Link pending tasks directly. Tags, depths, arities and completed IDs have
-- already been checked by the planner, so storing them needs no new force.
-- Pending values and the continuation stay lazy until their turn.
data EncodeTask
  = EncodeDone
  | EncodeValues Int [Value] EncodeTask
  | EncodeClose Int Int EncodeTask
  | EncodeRemember Int [Value] EncodeTask
  | EncodeRight Int Int Value EncodeTask
  | EncodePair Int Int EncodeTask
  | EncodeComposition [Value] EncodeTask

charge :: Limits -> Int -> PlanState -> Either String PlanState
charge limits amount (PlanState symbols nodes work) =
  if amount < 0 || amount > maxExpandedWork limits - work
    then Left "binary expanded-work limit exceeded"
    else let next = work + amount in seq next (Right (PlanState symbols nodes next))

boundedLength :: forall a. Int -> [a] -> Either String Int
boundedLength limit values = boundedLengthAt limit 0 values

boundedLengthAt :: forall a. Int -> Int -> [a] -> Either String Int
boundedLengthAt limit count values = case values of
  [] -> Right count
  _ : rest ->
    if count >= limit
      then Left "binary list count limit exceeded"
      else let next = count + 1 in seq next (boundedLengthAt limit next rest)

scalar :: Int -> Bool
scalar code = code >= 0 && code <= 1114111 && (code < 55296 || code > 57343)

scalarBytes :: Int -> Int
scalarBytes code =
  if code < 128
    then 1
    else
      if code < 2048
        then 2
        else if code < 65536 then 3 else 4

utf8Size :: Int -> String -> Either String Int
utf8Size limit text =
  if stringLength text > limit
    then Left "binary symbol byte limit exceeded"
    else
      let bytes = stringUtf8Length text
       in if bytes > limit then Left "binary symbol byte limit exceeded" else Right bytes

utf8SizeAt :: Int -> String -> Int -> Int -> Either String Int
utf8SizeAt limit text position size =
  if position == stringLength text
    then Right size
    else
      let code = stringCodeAt text position
       in if not (scalar code)
            then Left "binary symbol contains a non-scalar code point"
            else
              let count = scalarBytes code
               in if count > limit - size
                    then Left "binary symbol byte limit exceeded"
                    else
                      let next = size + count
                       in seq next (utf8SizeAt limit text (position + 1) next)

-- One search returns the existing value or the map extended at its actual
-- insertion point. Both trees use the same total comparison as the reader.
-- Supply the candidate up front so the return path can rebalance each
-- ancestor directly instead of allocating a chain of pending insertions.
data Interned k v = Found v | Inserted !(Map k v)

intern :: forall k v. (k -> k -> Int) -> k -> v -> Map k v -> Interned k v
intern cmp key value tree = case tree of
  MapEmpty -> Inserted (M.singleton key value)
  MapNode _ k v l r ->
    let order = cmp key k
     in if order < 0
          then case intern cmp key value l of
            Found old -> Found old
            Inserted updated -> Inserted (M.balance k v updated r)
          else
            if order > 0
              then case intern cmp key value r of
                Found old -> Found old
                Inserted updated -> Inserted (M.balance k v l updated)
              else Found v

entryEdges :: Entry -> Int
entryEdges entry = case entry of ENode _ children -> length children; _ -> 0

-- For a nonempty constructor, every identical occurrence has the same
-- newest child. Its first possible slot is therefore shared by the writer
-- and the dense reader. Scalars and nullary nodes use the full index.
newestChild :: Entry -> Int
newestChild entry = case entry of
  ENode _ [a] -> a
  ENode _ [a, b] -> max a b
  ENode _ [a, b, c] -> max a (max b c)
  ENode _ (a : rest) -> foldlStrict max a rest
  _ -> 0 - 1

takeIds :: Int -> [Int] -> [Int] -> Either String ([Int], [Int])
takeIds count stack acc =
  if count == 0
    then Right (acc, stack)
    else case stack of
      [] -> Left "binary encoder internal reference stack underflow"
      index : rest -> takeIds (count - 1) rest (index : acc)

-- Strict unboxing helpers so ST tail calls never sit behind pseq's lazy
-- barrier under GHC -fpedantic-bottoms -fno-state-hack.
data StrictInt = StrictInt !Int

data Strict2 = Strict2 !Int !Int

data StrictAtom = StrictAtom !AtomIds

data StrictSymOv = StrictSymOv !(Map String Int)

data StrictNodeOv = StrictNodeOv !(Map Entry Int)

-- Unpacked planning limits; maxBytes stays strictly inside layout/layoutPacked.
data PlanLimits
  = PlanLimits !Int !Int !Int !Int !Int !Int !Int !Bool

packPlanLimits :: Limits -> PlanLimits
packPlanLimits limits =
  PlanLimits
    (maxSymbols limits)
    (maxSymbolBytes limits)
    (maxTotalSymbolBytes limits)
    (maxNodes limits)
    (maxEdges limits)
    (maxDepth limits)
    (maxExpandedWork limits)
    (indexesText limits)

withPlanWork :: PlanLimits -> Int -> PlanLimits
withPlanWork (PlanLimits ms msb mts mn me md _ it) w =
  PlanLimits ms msb mts mn me md w it

planErrorText :: Int -> String
planErrorText code =
  if code == (0 - 1)
    then "binary node count limit exceeded"
    else
      if code == (0 - 2)
        then "binary edge count limit exceeded"
        else
          if code == (0 - 3)
            then "binary symbol count limit exceeded"
            else
              if code == (0 - 4)
                then "binary symbol byte limit exceeded"
                else
                  if code == (0 - 5)
                    then "binary total symbol byte limit exceeded"
                    else
                      if code == (0 - 6)
                        then "binary expanded-work limit exceeded"
                        else
                          if code == (0 - 7)
                            then "binary encoder internal deferred int invariant"
                            else "binary encoder internal deferred bits invariant"

-- Non-strict FInt and FBits payloads preserve exact baseline laziness for
-- first-admitted scalars across plan and layout stages.
data FlatEntry
  = FInt Int
  | FBits Int
  | FText !Int
  | FNode0 !Int
  | FNode1 !Int !Int
  | FNode2 !Int !Int !Int
  | FNode3 !Int !Int !Int !Int
  | FNodeN !Int !Int [Int]

data DeferredInt = NoDeferredInt | DeferredInt Int

layoutCounts :: Limits -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> DeferredInt -> Either String Layout
layoutCounts limits symbolCount nodeCount rootCount edges symbolLength textNodeCount fixedNodeBits deferredInt =
  let extraBits = case deferredInt of
        NoDeferredInt -> 0
        DeferredInt v0 -> 2 + 8 * varBytes (zigzag v0)
      nodeWidth = referenceWidth nodeCount
      symbolWidth = referenceWidth symbolCount
      nodeLength = bytesForBits (fixedNodeBits + extraBits + textNodeCount * symbolWidth + edges * nodeWidth)
      rootLength = bytesForBits (rootCount * nodeWidth)
      nodeOffset = 80 + symbolLength
      rootOffset = nodeOffset + nodeLength
      total = rootOffset + rootLength
   in if total > maxBytes limits
        then Left "binary file byte limit exceeded"
        else
          Right
            ( Layout
                total
                symbolCount
                symbolLength
                nodeCount
                nodeOffset
                nodeLength
                edges
                rootCount
                rootOffset
                rootLength
                nodeWidth
                symbolWidth
            )

-- Combined symbol slot caches (text, utf8Bytes, nodeId, hash62) in one array
-- so hits do 1 read instead of 3 and resizes never re-hash strings.
data SymSlot = SymSlot String !Int !Int !Int

-- Split cold resize/overflow metadata from hot counters so hits and in-place
-- admissions reuse existing metadata pointers without wrapper allocation.
data SymMeta s
  = SymMeta !Int (STArray s SymSlot) !Int (STArray s Int) !Bool !(Map String Int)

data SymStore s
  = SymStore !Int !Int !Int !Int !Int !(SymMeta s)

-- nullarySmall maps nullary tags 0..127 directly to node IDs (-1 = absent),
-- bypassing hashing, probing, and nodeVals lookup on common nullary tags.
data NodeMeta s
  = NodeMeta !Int (STArray s FlatEntry) !Int (STArray s Int) (STArray s Int) !Bool !(Map Entry Int) !Int !Int

data NodeStore s
  = NodeStore !Int !Int !Int !Int !(NodeMeta s)

data NodeStep s = NodeStep !Int !(NodeStore s)

data TextStep s = TextStep !Int !Int !(SymStore s) !(NodeStore s)

data SymHTRes s = SymHTRes !Int (STArray s Int) !Int !Bool !(Map String Int)

data NodeHTRes s = NodeHTRes !Int (STArray s Int) !Int !Bool !(Map Entry Int)

data RehashSymRes = RehashSymRes !Int !Bool !(Map String Int)

data RehashNodeRes = RehashNodeRes !Int !Bool !(Map Entry Int)

data CapNodeRes s = CapNodeRes !Int (STArray s FlatEntry)

data CapSymRes s = CapSymRes !Int (STArray s SymSlot)

dummySymSlot :: SymSlot
dummySymSlot = SymSlot "" 0 0 0

dummyFlatEntry :: FlatEntry
dummyFlatEntry = FNode0 0

dummyValue :: Value
dummyValue = VInt 0

hashMask62 :: Int
hashMask62 = 4611686018427387903

mix62 :: Int -> Int -> Int
mix62 h w = andInt (xorInt (h * 1099511628211) w) hashMask62

hashInt62 :: Int -> Int
hashInt62 v = mix62 1 v

hashBits62 :: Int -> Int
hashBits62 b = mix62 2 b

hashText62 :: Int -> Int
hashText62 s = mix62 3 s

hashNode0_62 :: Int -> Int
hashNode0_62 tag = mix62 4 tag

hashNode1_62 :: Int -> Int -> Int
hashNode1_62 tag a = mix62 (mix62 4 tag) a

hashNode2_62 :: Int -> Int -> Int -> Int
hashNode2_62 tag a b = mix62 (mix62 (mix62 4 tag) a) b

hashNode3_62 :: Int -> Int -> Int -> Int -> Int
hashNode3_62 tag a b c = mix62 (mix62 (mix62 (mix62 4 tag) a) b) c

hashIds62 :: Int -> [Int] -> Int
hashIds62 h ids = case ids of
  [] -> h
  x : rest ->
    let next = mix62 h x
     in seq next (hashIds62 next rest)

hashFlatEntry62 :: FlatEntry -> Int
hashFlatEntry62 entry = case entry of
  FInt v -> hashInt62 v
  FBits b -> hashBits62 b
  FText s -> hashText62 s
  FNode0 tag -> hashNode0_62 tag
  FNode1 tag a -> hashNode1_62 tag a
  FNode2 tag a b -> hashNode2_62 tag a b
  FNode3 tag a b c -> hashNode3_62 tag a b c
  FNodeN tag _ cs -> hashIds62 (mix62 4 tag) cs

-- Straight-line O(1) scalar-position hash (max 8 stringCodeAt calls, never
-- forces stringUtf8Length before symbol count checks).
stringHash62 :: String -> Int -> Int
stringHash62 text len =
  if len <= 0
    then mix62 7 0
    else
      let h0 = mix62 (mix62 7 len) (stringCodeAt text 0)
       in if len == 1
            then h0
            else
              let h1 = mix62 h0 (stringCodeAt text (len - 1))
               in if len == 2
                    then h1
                    else
                      let h2 = mix62 h1 (stringCodeAt text 1)
                       in if len == 3
                            then h2
                            else
                              let h3 = mix62 h2 (stringCodeAt text (len - 2))
                               in if len == 4
                                    then h3
                                    else
                                      let mid = unsignedShiftRInt len 1
                                          h4 = mix62 h3 (stringCodeAt text mid)
                                       in if len <= 6
                                            then mix62 h4 (stringCodeAt text (len - 3))
                                            else
                                              let q = unsignedShiftRInt mid 1
                                                  h5 = mix62 (mix62 h4 (stringCodeAt text (len - 3))) (stringCodeAt text q)
                                               in mix62 h5 (stringCodeAt text (mid + q))

flatToEntry :: FlatEntry -> Entry
flatToEntry entry = case entry of
  FInt v -> EInt v
  FBits b -> EBits b
  FText s -> EText s
  FNode0 tag -> ENode tag []
  FNode1 tag a -> ENode tag [a]
  FNode2 tag a b -> ENode tag [a, b]
  FNode3 tag a b c -> ENode tag [a, b, c]
  FNodeN tag _ cs -> ENode tag cs

eqIds :: [Int] -> [Int] -> Bool
eqIds xs ys = case xs of
  [] -> case ys of [] -> True; _ -> False
  a : as -> case ys of
    [] -> False
    b : bs -> if a == b then eqIds as bs else False

eqFlatEntry :: FlatEntry -> FlatEntry -> Bool
eqFlatEntry a b = case a of
  FInt x -> case b of FInt y -> x == y; _ -> False
  FBits x -> case b of FBits y -> x == y; _ -> False
  FText x -> case b of FText y -> x == y; _ -> False
  FNode0 t1 -> case b of FNode0 t2 -> t1 == t2; _ -> False
  FNode1 t1 a1 -> case b of FNode1 t2 a2 -> t1 == t2 && a1 == a2; _ -> False
  FNode2 t1 a1 b1 -> case b of FNode2 t2 a2 b2 -> t1 == t2 && a1 == a2 && b1 == b2; _ -> False
  FNode3 t1 a1 b1 c1 -> case b of FNode3 t2 a2 b2 c2 -> t1 == t2 && a1 == a2 && b1 == b2 && c1 == c2; _ -> False
  FNodeN t1 n1 cs1 -> case b of FNodeN t2 n2 cs2 -> t1 == t2 && n1 == n2 && eqIds cs1 cs2; _ -> False

maxIds :: Int -> [Int] -> Int
maxIds cur xs = case xs of
  [] -> cur
  x : rest ->
    let next = if x > cur then x else cur
     in seq next (maxIds next rest)

nextBackingCap :: Int -> Int
nextBackingCap cap = if cap <= 1073741824 then cap * 2 else 2147483647

smallTagNodeBits :: Int -> Int
smallTagNodeBits tag = if unsignedLtInt tag 128 then 18 else 2 + 8 * (varBytes tag + 1)

copySTArray :: forall s a. Int -> Int -> STArray s a -> STArray s a -> ST s ()
copySTArray i n src dst =
  stBind
    (stReturn ())
    ( \_ ->
        if i >= n
          then stReturn ()
          else
            stBind
              (readSTArray src i)
              ( \v ->
                  stBind
                    (writeSTArray dst i v)
                    (\_ -> case StrictInt (i + 1) of StrictInt next -> copySTArray next n src dst)
              )
    )

-- All probe loops start at probe = 0 with an immediate readSTArray so GHC
-- keeps State# s unboxed and compiles them as zero-allocation join loops.
probeSymHTST :: forall s. STArray s Int -> STArray s SymSlot -> Int -> Int -> Int -> Int -> String -> Int -> ST s Int
probeSymHTST ht vals mask slot probe h text len =
  stBind
    (readSTArray ht slot)
    ( \entryId ->
        if entryId < 0
          then stReturn ((0 - 2) - slot)
          else
            stBind
              (readSTArray vals entryId)
              ( \sym -> case sym of
                  SymSlot existing _ _ existingHash ->
                    if existingHash == h && stringLength existing == len && eqString existing text
                      then stReturn entryId
                      else
                        if probe >= 15
                          then stReturn (0 - 1)
                          else case Strict2 (andInt (slot + 1) mask) (probe + 1) of
                            Strict2 nextSlot nextProbe -> probeSymHTST ht vals mask nextSlot nextProbe h text len
              )
    )

probeInsertHTST :: forall s. STArray s Int -> Int -> Int -> Int -> Int -> ST s Int
probeInsertHTST ht mask slot probe entryId =
  stBind
    (readSTArray ht slot)
    ( \cur ->
        if cur < 0
          then stBind (writeSTArray ht slot entryId) (\_ -> stReturn 1)
          else
            if probe >= 15
              then stReturn 0
              else case Strict2 (andInt (slot + 1) mask) (probe + 1) of
                Strict2 nextSlot nextProbe -> probeInsertHTST ht mask nextSlot nextProbe entryId
    )

findEmptyHTSlotST :: forall s. STArray s Int -> Int -> Int -> Int -> ST s Int
findEmptyHTSlotST ht mask slot probe =
  stBind
    (readSTArray ht slot)
    ( \cur ->
        if cur < 0
          then stReturn slot
          else
            if probe >= 15
              then stReturn (0 - 1)
              else case Strict2 (andInt (slot + 1) mask) (probe + 1) of
                Strict2 nextSlot nextProbe -> findEmptyHTSlotST ht mask nextSlot nextProbe
    )

rehashSymHTST ::
  forall s.
  Int ->
  Int ->
  STArray s Int ->
  Int ->
  STArray s Int ->
  Int ->
  Bool ->
  Map String Int ->
  STArray s SymSlot ->
  ST s RehashSymRes
rehashSymHTST i oldCap oldHT newMask newHT used ovUsed ov vals =
  stBind
    (stReturn ())
    ( \_ ->
        if i >= oldCap
          then stReturn (RehashSymRes used ovUsed ov)
          else
            stBind
              (readSTArray oldHT i)
              ( \oldId ->
                  case StrictInt (i + 1) of
                    StrictInt nextI ->
                      if oldId < 0
                        then rehashSymHTST nextI oldCap oldHT newMask newHT used ovUsed ov vals
                        else
                          stBind
                            (readSTArray vals oldId)
                            ( \sym -> case sym of
                                SymSlot text _ _ h ->
                                  case StrictInt (andInt h newMask) of
                                    StrictInt startSlot ->
                                      stBind
                                        (probeInsertHTST newHT newMask startSlot 0 oldId)
                                        ( \ok ->
                                            if ok == 1
                                              then case StrictInt (used + 1) of
                                                StrictInt nextUsed -> rehashSymHTST nextI oldCap oldHT newMask newHT nextUsed ovUsed ov vals
                                              else case StrictSymOv (M.insert compareString text oldId ov) of
                                                StrictSymOv nextOv -> rehashSymHTST nextI oldCap oldHT newMask newHT used True nextOv vals
                                        )
                            )
              )
    )

insertSymHTST ::
  forall s.
  Int ->
  String ->
  Int ->
  Int ->
  Int ->
  STArray s Int ->
  Int ->
  Bool ->
  Map String Int ->
  STArray s SymSlot ->
  ST s (SymHTRes s)
insertSymHTST h text newId emptySlot htCap ht htUsed ovUsed ov vals =
  stBind
    (stReturn ())
    ( \_ ->
        if (htUsed + 1) * 2 >= htCap && htCap <= 1073741824
          then case StrictInt (htCap * 2) of
            StrictInt newCap ->
              case StrictInt (newCap - 1) of
                StrictInt newMask ->
                  stBind
                    (newSTArray newCap (0 - 1))
                    ( \newHT ->
                        stBind
                          (rehashSymHTST 0 htCap ht newMask newHT 0 ovUsed ov vals)
                          ( \rehashed -> case rehashed of
                              RehashSymRes used1 ovUsed1 ov1 ->
                                case StrictInt (andInt h newMask) of
                                  StrictInt startSlot ->
                                    stBind
                                      (probeInsertHTST newHT newMask startSlot 0 newId)
                                      ( \ok ->
                                          if ok == 1
                                            then stReturn (SymHTRes newCap newHT (used1 + 1) ovUsed1 ov1)
                                            else stReturn (SymHTRes newCap newHT used1 True (M.insert compareString text newId ov1))
                                      )
                          )
                    )
          else
            if emptySlot >= 0
              then
                stBind
                  (writeSTArray ht emptySlot newId)
                  (\_ -> stReturn (SymHTRes htCap ht (htUsed + 1) ovUsed ov))
              else stReturn (SymHTRes htCap ht htUsed True (M.insert compareString text newId ov))
    )

probeIntHTST :: forall s. STArray s Int -> STArray s FlatEntry -> Int -> Int -> Int -> Int -> ST s Int
probeIntHTST ht vals mask slot probe target =
  stBind
    (readSTArray ht slot)
    ( \entryId ->
        if entryId < 0
          then stReturn ((0 - 2) - slot)
          else
            stBind
              (readSTArray vals entryId)
              ( \existing -> case existing of
                  FInt x ->
                    if x == target
                      then stReturn entryId
                      else
                        if probe >= 15
                          then stReturn (0 - 1)
                          else case Strict2 (andInt (slot + 1) mask) (probe + 1) of
                            Strict2 s1 p1 -> probeIntHTST ht vals mask s1 p1 target
                  _ ->
                    if probe >= 15
                      then stReturn (0 - 1)
                      else case Strict2 (andInt (slot + 1) mask) (probe + 1) of
                        Strict2 s1 p1 -> probeIntHTST ht vals mask s1 p1 target
              )
    )

probeNode1HTST :: forall s. STArray s Int -> STArray s FlatEntry -> Int -> Int -> Int -> Int -> Int -> ST s Int
probeNode1HTST ht vals mask slot probe tag a =
  stBind
    (readSTArray ht slot)
    ( \entryId ->
        if entryId < 0
          then stReturn ((0 - 2) - slot)
          else
            stBind
              (readSTArray vals entryId)
              ( \existing -> case existing of
                  FNode1 t x ->
                    if t == tag && x == a
                      then stReturn entryId
                      else
                        if probe >= 15
                          then stReturn (0 - 1)
                          else case Strict2 (andInt (slot + 1) mask) (probe + 1) of
                            Strict2 s1 p1 -> probeNode1HTST ht vals mask s1 p1 tag a
                  _ ->
                    if probe >= 15
                      then stReturn (0 - 1)
                      else case Strict2 (andInt (slot + 1) mask) (probe + 1) of
                        Strict2 s1 p1 -> probeNode1HTST ht vals mask s1 p1 tag a
              )
    )

probeNode2HTST :: forall s. STArray s Int -> STArray s FlatEntry -> Int -> Int -> Int -> Int -> Int -> Int -> ST s Int
probeNode2HTST ht vals mask slot probe tag a b =
  stBind
    (readSTArray ht slot)
    ( \entryId ->
        if entryId < 0
          then stReturn ((0 - 2) - slot)
          else
            stBind
              (readSTArray vals entryId)
              ( \existing -> case existing of
                  FNode2 t x y ->
                    if t == tag && x == a && y == b
                      then stReturn entryId
                      else
                        if probe >= 15
                          then stReturn (0 - 1)
                          else case Strict2 (andInt (slot + 1) mask) (probe + 1) of
                            Strict2 s1 p1 -> probeNode2HTST ht vals mask s1 p1 tag a b
                  _ ->
                    if probe >= 15
                      then stReturn (0 - 1)
                      else case Strict2 (andInt (slot + 1) mask) (probe + 1) of
                        Strict2 s1 p1 -> probeNode2HTST ht vals mask s1 p1 tag a b
              )
    )

probeNodeHTST :: forall s. STArray s Int -> STArray s FlatEntry -> Int -> Int -> Int -> FlatEntry -> ST s Int
probeNodeHTST ht vals mask slot probe target =
  stBind
    (readSTArray ht slot)
    ( \entryId ->
        if entryId < 0
          then stReturn ((0 - 2) - slot)
          else
            stBind
              (readSTArray vals entryId)
              ( \existing ->
                  if eqFlatEntry existing target
                    then stReturn entryId
                    else
                      if probe >= 15
                        then stReturn (0 - 1)
                        else case Strict2 (andInt (slot + 1) mask) (probe + 1) of
                          Strict2 s1 p1 -> probeNodeHTST ht vals mask s1 p1 target
              )
    )

rehashNodeHTST ::
  forall s.
  Int ->
  Int ->
  STArray s Int ->
  Int ->
  STArray s Int ->
  Int ->
  Bool ->
  Map Entry Int ->
  STArray s FlatEntry ->
  ST s RehashNodeRes
rehashNodeHTST i oldCap oldHT newMask newHT used ovUsed ov vals =
  stBind
    (stReturn ())
    ( \_ ->
        if i >= oldCap
          then stReturn (RehashNodeRes used ovUsed ov)
          else
            stBind
              (readSTArray oldHT i)
              ( \oldId ->
                  case StrictInt (i + 1) of
                    StrictInt nextI ->
                      if oldId < 0
                        then rehashNodeHTST nextI oldCap oldHT newMask newHT used ovUsed ov vals
                        else
                          stBind
                            (readSTArray vals oldId)
                            ( \oldEntry ->
                                case StrictInt (andInt (hashFlatEntry62 oldEntry) newMask) of
                                  StrictInt startSlot ->
                                    stBind
                                      (probeInsertHTST newHT newMask startSlot 0 oldId)
                                      ( \ok ->
                                          if ok == 1
                                            then case StrictInt (used + 1) of
                                              StrictInt nextUsed -> rehashNodeHTST nextI oldCap oldHT newMask newHT nextUsed ovUsed ov vals
                                            else case StrictNodeOv (M.insert compareEntry (flatToEntry oldEntry) oldId ov) of
                                              StrictNodeOv nextOv -> rehashNodeHTST nextI oldCap oldHT newMask newHT used True nextOv vals
                                      )
                            )
              )
    )

insertNodeHTST ::
  forall s.
  Int ->
  FlatEntry ->
  Int ->
  Int ->
  Int ->
  STArray s Int ->
  Int ->
  Bool ->
  Map Entry Int ->
  STArray s FlatEntry ->
  ST s (NodeHTRes s)
insertNodeHTST h entry newId emptySlot htCap ht htUsed ovUsed ov vals =
  stBind
    (stReturn ())
    ( \_ ->
        if (htUsed + 1) * 2 >= htCap && htCap <= 1073741824
          then case StrictInt (htCap * 2) of
            StrictInt newCap ->
              case StrictInt (newCap - 1) of
                StrictInt newMask ->
                  stBind
                    (newSTArray newCap (0 - 1))
                    ( \newHT ->
                        stBind
                          (rehashNodeHTST 0 htCap ht newMask newHT 0 ovUsed ov vals)
                          ( \rehashed -> case rehashed of
                              RehashNodeRes used1 ovUsed1 ov1 ->
                                case StrictInt (andInt h newMask) of
                                  StrictInt startSlot ->
                                    stBind
                                      (probeInsertHTST newHT newMask startSlot 0 newId)
                                      ( \ok ->
                                          if ok == 1
                                            then stReturn (NodeHTRes newCap newHT (used1 + 1) ovUsed1 ov1)
                                            else stReturn (NodeHTRes newCap newHT used1 True (M.insert compareEntry (flatToEntry entry) newId ov1))
                                      )
                          )
                    )
          else
            if emptySlot >= 0
              then
                stBind
                  (writeSTArray ht emptySlot newId)
                  (\_ -> stReturn (NodeHTRes htCap ht (htUsed + 1) ovUsed ov))
              else stReturn (NodeHTRes htCap ht htUsed True (M.insert compareEntry (flatToEntry entry) newId ov))
    )

placeNodeHTST ::
  forall s.
  Int ->
  FlatEntry ->
  Int ->
  Int ->
  STArray s Int ->
  Int ->
  Bool ->
  Map Entry Int ->
  STArray s FlatEntry ->
  ST s (NodeHTRes s)
placeNodeHTST h entry newId htCap ht htUsed ovUsed ov vals =
  stBind
    (stReturn ())
    ( \_ ->
        case StrictInt (htCap - 1) of
          StrictInt mask ->
            case StrictInt (andInt h mask) of
              StrictInt startSlot ->
                stBind
                  (findEmptyHTSlotST ht mask startSlot 0)
                  (\emptySlot -> insertNodeHTST h entry newId emptySlot htCap ht htUsed ovUsed ov vals)
    )

ensureNodeCapST :: forall s. Int -> Int -> STArray s FlatEntry -> ST s (CapNodeRes s)
ensureNodeCapST count cap vals =
  stBind
    (stReturn ())
    ( \_ ->
        if count < cap
          then stReturn (CapNodeRes cap vals)
          else case StrictInt (nextBackingCap cap) of
            StrictInt newCap ->
              stBind
                (newSTArray newCap dummyFlatEntry)
                (\nextVals -> stBind (copySTArray 0 count vals nextVals) (\_ -> stReturn (CapNodeRes newCap nextVals)))
    )

ensureSymCapST :: forall s. Int -> Int -> STArray s SymSlot -> ST s (CapSymRes s)
ensureSymCapST count cap vals =
  stBind
    (stReturn ())
    ( \_ ->
        if count < cap
          then stReturn (CapSymRes cap vals)
          else case StrictInt (nextBackingCap cap) of
            StrictInt newCap ->
              stBind
                (newSTArray newCap dummySymSlot)
                (\nextVals -> stBind (copySTArray 0 count vals nextVals) (\_ -> stReturn (CapSymRes newCap nextVals)))
    )

admitNodeDirectST :: forall s. PlanLimits -> Int -> Int -> FlatEntry -> NodeStore s -> ST s (NodeStep s)
admitNodeDirectST pl arity bits entry ns =
  stBind
    (stReturn ())
    ( \_ -> case pl of
        PlanLimits _ _ _ mNodes mEdges _ _ _ -> case ns of
          NodeStore count edges fixedBits htUsed meta@(NodeMeta cap vals htCap ht nullSmall ovUsed ov fInt fBits) ->
            if count >= mNodes
              then stReturn (NodeStep (0 - 1) ns)
              else
                if arity > mEdges - edges
                  then stReturn (NodeStep (0 - 2) ns)
                  else
                    if count < cap
                      then
                        stBind
                          (writeSTArray vals count entry)
                          (\_ -> stReturn (NodeStep count (NodeStore (count + 1) (edges + arity) (fixedBits + bits) htUsed meta)))
                      else
                        stBind
                          (ensureNodeCapST count cap vals)
                          ( \grown -> case grown of
                              CapNodeRes cap1 vals1 ->
                                stBind
                                  (writeSTArray vals1 count entry)
                                  (\_ -> stReturn (NodeStep count (NodeStore (count + 1) (edges + arity) (fixedBits + bits) htUsed (NodeMeta cap1 vals1 htCap ht nullSmall ovUsed ov fInt fBits))))
                          )
    )

admitNodeHTST :: forall s. PlanLimits -> Int -> Int -> Int -> Int -> FlatEntry -> NodeStore s -> ST s (NodeStep s)
admitNodeHTST pl h probeRes arity bits entry ns =
  stBind
    (stReturn ())
    ( \_ -> case pl of
        PlanLimits _ _ _ mNodes mEdges _ _ _ -> case ns of
          NodeStore count edges fixedBits htUsed meta@(NodeMeta cap vals htCap ht nullSmall ovUsed ov fInt fBits) ->
            if count >= mNodes
              then stReturn (NodeStep (0 - 1) ns)
              else
                if arity > mEdges - edges
                  then stReturn (NodeStep (0 - 2) ns)
                  else
                    let emptySlot = if probeRes == (0 - 1) then 0 - 1 else (0 - 2) - probeRes
                     in if count < cap && emptySlot >= 0 && (htUsed + 1) * 2 < htCap
                          then
                            -- In-place fast path: zero CapNodeRes/NodeHTRes/NodeMeta allocation.
                            stBind
                              (writeSTArray vals count entry)
                              ( \_ ->
                                  stBind
                                    (writeSTArray ht emptySlot count)
                                    (\_ -> stReturn (NodeStep count (NodeStore (count + 1) (edges + arity) (fixedBits + bits) (htUsed + 1) meta)))
                              )
                          else
                            stBind
                              (ensureNodeCapST count cap vals)
                              ( \grown -> case grown of
                                  CapNodeRes cap1 vals1 ->
                                    stBind
                                      (writeSTArray vals1 count entry)
                                      ( \_ ->
                                          stBind
                                            (insertNodeHTST h entry count emptySlot htCap ht htUsed ovUsed ov vals1)
                                            ( \ins -> case ins of
                                                NodeHTRes htCap1 ht1 htUsed1 ovUsed1 ov1 ->
                                                  stReturn
                                                    ( NodeStep
                                                        count
                                                        (NodeStore (count + 1) (edges + arity) (fixedBits + bits) htUsed1 (NodeMeta cap1 vals1 htCap1 ht1 nullSmall ovUsed1 ov1 fInt fBits))
                                                    )
                                            )
                                      )
                              )
    )

internNode0ST :: forall s. PlanLimits -> Int -> NodeStore s -> ST s (NodeStep s)
internNode0ST pl tag ns =
  stBind
    (stReturn ())
    ( \_ -> case pl of
        PlanLimits _ _ _ mNodes _ _ _ _ -> case ns of
          NodeStore count edges fixedBits htUsed meta@(NodeMeta cap vals htCap ht nullSmall ovUsed ov fInt fBits) ->
            if tag < 128
              then
                stBind
                  (readSTArray nullSmall tag)
                  ( \found ->
                      if found >= 0
                        then stReturn (NodeStep found ns)
                        else
                          if count >= mNodes
                            then stReturn (NodeStep (0 - 1) ns)
                            else
                              if count < cap
                                then
                                  stBind
                                    (writeSTArray vals count (FNode0 tag))
                                    ( \_ ->
                                        stBind
                                          (writeSTArray nullSmall tag count)
                                          (\_ -> stReturn (NodeStep count (NodeStore (count + 1) edges (fixedBits + 18) htUsed meta)))
                                    )
                                else
                                  stBind
                                    (ensureNodeCapST count cap vals)
                                    ( \grown -> case grown of
                                        CapNodeRes cap1 vals1 ->
                                          stBind
                                            (writeSTArray vals1 count (FNode0 tag))
                                            ( \_ ->
                                                stBind
                                                  (writeSTArray nullSmall tag count)
                                                  (\_ -> stReturn (NodeStep count (NodeStore (count + 1) edges (fixedBits + 18) htUsed (NodeMeta cap1 vals1 htCap ht nullSmall ovUsed ov fInt fBits))))
                                            )
                                    )
                  )
              else case StrictInt (hashNode0_62 tag) of
                StrictInt h ->
                  case StrictInt (htCap - 1) of
                    StrictInt mask ->
                      case StrictInt (andInt h mask) of
                        StrictInt startSlot ->
                          let target = FNode0 tag
                           in stBind
                                (probeNodeHTST ht vals mask startSlot 0 target)
                                ( \res ->
                                    if res >= 0
                                      then stReturn (NodeStep res ns)
                                      else
                                        if ovUsed
                                          then case M.lookup compareEntry (ENode tag []) ov of
                                            Just found -> stReturn (NodeStep found ns)
                                            Nothing -> admitNodeHTST pl h res 0 (smallTagNodeBits tag) target ns
                                          else admitNodeHTST pl h res 0 (smallTagNodeBits tag) target ns
                                )
    )

internNode1HTST :: forall s. PlanLimits -> Int -> Int -> NodeStore s -> ST s (NodeStep s)
internNode1HTST pl tag a ns =
  stBind
    (stReturn ())
    ( \_ -> case ns of
        NodeStore _ _ _ _ (NodeMeta _ vals htCap ht _ ovUsed ov _ _) ->
          case StrictInt (hashNode1_62 tag a) of
            StrictInt h ->
              case StrictInt (htCap - 1) of
                StrictInt mask ->
                  case StrictInt (andInt h mask) of
                    StrictInt startSlot ->
                      stBind
                        (probeNode1HTST ht vals mask startSlot 0 tag a)
                        ( \res ->
                            if res >= 0
                              then stReturn (NodeStep res ns)
                              else
                                if ovUsed
                                  then case M.lookup compareEntry (ENode tag [a]) ov of
                                    Just found -> stReturn (NodeStep found ns)
                                    Nothing -> admitNodeHTST pl h res 1 (smallTagNodeBits tag) (FNode1 tag a) ns
                                  else admitNodeHTST pl h res 1 (smallTagNodeBits tag) (FNode1 tag a) ns
                        )
    )

internNode2HTST :: forall s. PlanLimits -> Int -> Int -> Int -> NodeStore s -> ST s (NodeStep s)
internNode2HTST pl tag a b ns =
  stBind
    (stReturn ())
    ( \_ -> case ns of
        NodeStore _ _ _ _ (NodeMeta _ vals htCap ht _ ovUsed ov _ _) ->
          case StrictInt (hashNode2_62 tag a b) of
            StrictInt h ->
              case StrictInt (htCap - 1) of
                StrictInt mask ->
                  case StrictInt (andInt h mask) of
                    StrictInt startSlot ->
                      stBind
                        (probeNode2HTST ht vals mask startSlot 0 tag a b)
                        ( \res ->
                            if res >= 0
                              then stReturn (NodeStep res ns)
                              else
                                if ovUsed
                                  then case M.lookup compareEntry (ENode tag [a, b]) ov of
                                    Just found -> stReturn (NodeStep found ns)
                                    Nothing -> admitNodeHTST pl h res 2 (smallTagNodeBits tag) (FNode2 tag a b) ns
                                  else admitNodeHTST pl h res 2 (smallTagNodeBits tag) (FNode2 tag a b) ns
                        )
    )

internFlatNodeST :: forall s. PlanLimits -> Int -> Int -> Int -> FlatEntry -> NodeStore s -> ST s (NodeStep s)
internFlatNodeST pl tag arity newest entry ns =
  stBind
    (stReturn ())
    ( \_ -> case ns of
        NodeStore count _ _ _ (NodeMeta _ vals htCap ht _ ovUsed ov _ _) ->
          case StrictInt (newest + 1) of
            StrictInt ordinal ->
              if ordinal == count
                then admitNodeDirectST pl arity (2 + 8 * (varBytes tag + varBytes arity)) entry ns
                else
                  stBind
                    (readSTArray vals ordinal)
                    ( \existing ->
                        if eqFlatEntry existing entry
                          then stReturn (NodeStep ordinal ns)
                          else case StrictInt (hashFlatEntry62 entry) of
                            StrictInt h ->
                              case StrictInt (htCap - 1) of
                                StrictInt mask ->
                                  case StrictInt (andInt h mask) of
                                    StrictInt startSlot ->
                                      stBind
                                        (probeNodeHTST ht vals mask startSlot 0 entry)
                                        ( \res ->
                                            if res >= 0
                                              then stReturn (NodeStep res ns)
                                              else
                                                if ovUsed
                                                  then case M.lookup compareEntry (flatToEntry entry) ov of
                                                    Just found -> stReturn (NodeStep found ns)
                                                    Nothing -> admitNodeHTST pl h res arity (2 + 8 * (varBytes tag + varBytes arity)) entry ns
                                                  else admitNodeHTST pl h res arity (2 + 8 * (varBytes tag + varBytes arity)) entry ns
                                        )
                    )
    )

promoteScalarST ::
  forall s.
  Int ->
  FlatEntry ->
  Int ->
  Int ->
  FlatEntry ->
  Int ->
  Int ->
  Int ->
  NodeStore s ->
  ST s (NodeStep s)
promoteScalarST oldId oldEntry h0 h1 newEntry bitsDelta nextFInt nextFBits (NodeStore count edges fixedBits htUsed (NodeMeta cap vals htCap ht nullSmall ovUsed ov _ _)) =
  stBind
    (ensureNodeCapST count cap vals)
    ( \grown -> case grown of
        CapNodeRes cap1 vals1 ->
          stBind
            (writeSTArray vals1 count newEntry)
            ( \_ ->
                stBind
                  (placeNodeHTST h0 oldEntry oldId htCap ht htUsed ovUsed ov vals1)
                  ( \ins0 -> case ins0 of
                      NodeHTRes htCap1 ht1 htUsed1 ovUsed1 ov1 ->
                        stBind
                          (placeNodeHTST h1 newEntry count htCap1 ht1 htUsed1 ovUsed1 ov1 vals1)
                          ( \ins1 -> case ins1 of
                              NodeHTRes htCap2 ht2 htUsed2 ovUsed2 ov2 ->
                                stReturn
                                  ( NodeStep
                                      count
                                      (NodeStore (count + 1) edges (fixedBits + bitsDelta) htUsed2 (NodeMeta cap1 vals1 htCap2 ht2 nullSmall ovUsed2 ov2 nextFInt nextFBits))
                                  )
                          )
                  )
            )
    )

-- First VInt stays lazy until a second VInt is queried (which forces the old
-- deferred key before comparing the new key) or until layoutPacked runs.
internIntST :: forall s. PlanLimits -> Int -> NodeStore s -> ST s (NodeStep s)
internIntST pl v ns =
  stBind
    (stReturn ())
    ( \_ -> case pl of
        PlanLimits _ _ _ mNodes _ _ _ _ -> case ns of
          NodeStore count edges fixedBits htUsed (NodeMeta cap vals htCap ht nullSmall ovUsed ov fInt fBits) ->
            if fInt == (0 - 1)
              then
                if count >= mNodes
                  then stReturn (NodeStep (0 - 1) ns)
                  else
                    stBind
                      (ensureNodeCapST count cap vals)
                      ( \grown -> case grown of
                          CapNodeRes cap1 vals1 ->
                            stBind
                              (writeSTArray vals1 count (FInt v))
                              (\_ -> stReturn (NodeStep count (NodeStore (count + 1) edges fixedBits htUsed (NodeMeta cap1 vals1 htCap ht nullSmall ovUsed ov count fBits))))
                      )
              else
                if fInt >= 0
                  then
                    stBind
                      (readSTArray vals fInt)
                      ( \oldEntry -> case oldEntry of
                          FInt v0 ->
                            case StrictInt v0 of
                              StrictInt v0' ->
                                if v0' == v
                                  then stReturn (NodeStep fInt ns)
                                  else
                                    if count >= mNodes
                                      then stReturn (NodeStep (0 - 1) ns)
                                      else
                                        let bitsDelta = 4 + 8 * (varBytes (zigzag v0') + varBytes (zigzag v))
                                         in case Strict2 (hashInt62 v0') (hashInt62 v) of
                                              Strict2 h0 h1 ->
                                                promoteScalarST fInt (FInt v0') h0 h1 (FInt v) bitsDelta (0 - 2) fBits ns
                          _ -> stReturn (NodeStep (0 - 7) ns)
                      )
                  else case StrictInt v of
                    StrictInt v' ->
                      case StrictInt (hashInt62 v') of
                        StrictInt h ->
                          case StrictInt (htCap - 1) of
                            StrictInt mask ->
                              case StrictInt (andInt h mask) of
                                StrictInt startSlot ->
                                  stBind
                                    (probeIntHTST ht vals mask startSlot 0 v')
                                    ( \res ->
                                        if res >= 0
                                          then stReturn (NodeStep res ns)
                                          else
                                            if ovUsed
                                              then case M.lookup compareEntry (EInt v') ov of
                                                Just found -> stReturn (NodeStep found ns)
                                                Nothing -> admitNodeHTST pl h res 0 (2 + 8 * varBytes (zigzag v')) (FInt v') ns
                                              else admitNodeHTST pl h res 0 (2 + 8 * varBytes (zigzag v')) (FInt v') ns
                                    )
    )

-- First VBits stays lazy across both plan and layout (constant 66 bits).
internBitsST :: forall s. PlanLimits -> Int -> NodeStore s -> ST s (NodeStep s)
internBitsST pl b ns =
  stBind
    (stReturn ())
    ( \_ -> case pl of
        PlanLimits _ _ _ mNodes _ _ _ _ -> case ns of
          NodeStore count edges fixedBits htUsed (NodeMeta cap vals htCap ht nullSmall ovUsed ov fInt fBits) ->
            if fBits == (0 - 1)
              then
                if count >= mNodes
                  then stReturn (NodeStep (0 - 1) ns)
                  else
                    stBind
                      (ensureNodeCapST count cap vals)
                      ( \grown -> case grown of
                          CapNodeRes cap1 vals1 ->
                            stBind
                              (writeSTArray vals1 count (FBits b))
                              (\_ -> stReturn (NodeStep count (NodeStore (count + 1) edges (fixedBits + 66) htUsed (NodeMeta cap1 vals1 htCap ht nullSmall ovUsed ov fInt count))))
                      )
              else
                if fBits >= 0
                  then
                    stBind
                      (readSTArray vals fBits)
                      ( \oldEntry -> case oldEntry of
                          FBits b0 ->
                            case StrictInt b0 of
                              StrictInt b0' ->
                                if b0' == b
                                  then stReturn (NodeStep fBits ns)
                                  else
                                    if count >= mNodes
                                      then stReturn (NodeStep (0 - 1) ns)
                                      else case Strict2 (hashBits62 b0') (hashBits62 b) of
                                        Strict2 h0 h1 ->
                                          promoteScalarST fBits (FBits b0') h0 h1 (FBits b) 66 fInt (0 - 2) ns
                          _ -> stReturn (NodeStep (0 - 8) ns)
                      )
                  else case StrictInt b of
                    StrictInt b' ->
                      case StrictInt (hashBits62 b') of
                        StrictInt h ->
                          case StrictInt (htCap - 1) of
                            StrictInt mask ->
                              case StrictInt (andInt h mask) of
                                StrictInt startSlot ->
                                  let target = FBits b'
                                   in stBind
                                        (probeNodeHTST ht vals mask startSlot 0 target)
                                        ( \res ->
                                            if res >= 0
                                              then stReturn (NodeStep res ns)
                                              else
                                                if ovUsed
                                                  then case M.lookup compareEntry (EBits b') ov of
                                                    Just found -> stReturn (NodeStep found ns)
                                                    Nothing -> admitNodeHTST pl h res 0 66 target ns
                                                  else admitNodeHTST pl h res 0 66 target ns
                                        )
    )

admitTextST ::
  forall s.
  PlanLimits ->
  Int ->
  Int ->
  String ->
  Int ->
  SymStore s ->
  NodeStore s ->
  ST s (TextStep s)
admitTextST pl h probeRes text work ss ns =
  stBind
    (stReturn ())
    ( \_ -> case pl of
        PlanLimits mSyms mSymBytes mTotalSym mNodes _ _ mWork isIdx -> case ss of
          SymStore symCount symTotal symWire symHTUsed textNodes symMeta@(SymMeta symCap symVals symHTCap symHT symOvUsed symOv) -> case ns of
            NodeStore nCount nEdges nFixed nHTUsed nMeta@(NodeMeta nCap nVals nHTCap nHT nullSmall nOvUsed nOv fInt fBits) ->
              if symCount >= mSyms
                then stReturn (TextStep (0 - 3) work ss ns)
                else case StrictInt (stringUtf8Length text) of
                  StrictInt size ->
                    if size > mSymBytes
                      then stReturn (TextStep (0 - 4) work ss ns)
                      else
                        if size > mTotalSym - symTotal
                          then stReturn (TextStep (0 - 5) work ss ns)
                          else
                            let amount = if isIdx then 0 else size
                             in if amount > mWork - work
                                  then stReturn (TextStep (0 - 6) work ss ns)
                                  else
                                    if nCount >= mNodes
                                      then stReturn (TextStep (0 - 1) work ss ns)
                                      else
                                        let emptySlot = if probeRes == (0 - 1) then 0 - 1 else (0 - 2) - probeRes
                                            nextWork = work + amount
                                            nextSymWire = symWire + varBytes size + size
                                         in if symCount < symCap && emptySlot >= 0 && (symHTUsed + 1) * 2 < symHTCap && nCount < nCap
                                              then
                                                -- In-place fast path: zero CapSymRes/SymHTRes/SymMeta/NodeMeta allocation.
                                                stBind
                                                  (writeSTArray symVals symCount (SymSlot text size nCount h))
                                                  ( \_ ->
                                                      stBind
                                                        (writeSTArray symHT emptySlot symCount)
                                                        ( \_ ->
                                                            stBind
                                                              (writeSTArray nVals nCount (FText symCount))
                                                              ( \_ ->
                                                                  stReturn
                                                                    ( TextStep
                                                                        nCount
                                                                        nextWork
                                                                        (SymStore (symCount + 1) (symTotal + size) nextSymWire (symHTUsed + 1) (textNodes + 1) symMeta)
                                                                        (NodeStore (nCount + 1) nEdges (nFixed + 2) nHTUsed nMeta)
                                                                    )
                                                              )
                                                        )
                                                  )
                                              else
                                                stBind
                                                  (ensureSymCapST symCount symCap symVals)
                                                  ( \sGrown -> case sGrown of
                                                      CapSymRes sCap1 sVals1 ->
                                                        stBind
                                                          (writeSTArray sVals1 symCount (SymSlot text size nCount h))
                                                          ( \_ ->
                                                              stBind
                                                                (insertSymHTST h text symCount emptySlot symHTCap symHT symHTUsed symOvUsed symOv sVals1)
                                                                ( \sIns -> case sIns of
                                                                    SymHTRes sHTCap1 sHT1 sHTUsed1 sOvUsed1 sOv1 ->
                                                                      let nextSS =
                                                                            SymStore
                                                                              (symCount + 1)
                                                                              (symTotal + size)
                                                                              nextSymWire
                                                                              sHTUsed1
                                                                              (textNodes + 1)
                                                                              (SymMeta sCap1 sVals1 sHTCap1 sHT1 sOvUsed1 sOv1)
                                                                       in if nCount < nCap
                                                                            then
                                                                              stBind
                                                                                (writeSTArray nVals nCount (FText symCount))
                                                                                (\_ -> stReturn (TextStep nCount nextWork nextSS (NodeStore (nCount + 1) nEdges (nFixed + 2) nHTUsed nMeta)))
                                                                            else
                                                                              stBind
                                                                                (ensureNodeCapST nCount nCap nVals)
                                                                                ( \nGrown -> case nGrown of
                                                                                    CapNodeRes nCap1 nVals1 ->
                                                                                      stBind
                                                                                        (writeSTArray nVals1 nCount (FText symCount))
                                                                                        (\_ -> stReturn (TextStep nCount nextWork nextSS (NodeStore (nCount + 1) nEdges (nFixed + 2) nHTUsed (NodeMeta nCap1 nVals1 nHTCap nHT nullSmall nOvUsed nOv fInt fBits))))
                                                                                )
                                                                )
                                                          )
                                                  )
    )

internTextST :: forall s. PlanLimits -> String -> Int -> SymStore s -> NodeStore s -> ST s (TextStep s)
internTextST pl text work ss ns =
  stBind
    (stReturn ())
    ( \_ -> case pl of
        PlanLimits _ mSymBytes _ _ _ _ mWork isIdx -> case ss of
          SymStore _ _ _ _ _ (SymMeta _ symVals symHTCap symHT symOvUsed symOv) ->
            case StrictInt (stringLength text) of
              StrictInt len ->
                if len > mSymBytes
                  then stReturn (TextStep (0 - 4) work ss ns)
                  else case StrictInt (stringHash62 text len) of
                    StrictInt h ->
                      case StrictInt (symHTCap - 1) of
                        StrictInt mask ->
                          case StrictInt (andInt h mask) of
                            StrictInt startSlot ->
                              stBind
                                (probeSymHTST symHT symVals mask startSlot 0 h text len)
                                ( \res ->
                                    if res >= 0
                                      then
                                        stBind
                                          (readSTArray symVals res)
                                          ( \slot -> case slot of
                                              SymSlot _ bytes nodeId _ ->
                                                if isIdx || bytes == 0
                                                  then stReturn (TextStep nodeId work ss ns)
                                                  else
                                                    if bytes > mWork - work
                                                      then stReturn (TextStep (0 - 6) work ss ns)
                                                      else stReturn (TextStep nodeId (work + bytes) ss ns)
                                          )
                                      else
                                        if symOvUsed
                                          then case M.lookup compareString text symOv of
                                            Just symId ->
                                              stBind
                                                (readSTArray symVals symId)
                                                ( \slot -> case slot of
                                                    SymSlot _ bytes nodeId _ ->
                                                      if isIdx || bytes == 0
                                                        then stReturn (TextStep nodeId work ss ns)
                                                        else
                                                          if bytes > mWork - work
                                                            then stReturn (TextStep (0 - 6) work ss ns)
                                                            else stReturn (TextStep nodeId (work + bytes) ss ns)
                                                )
                                            Nothing -> admitTextST pl h res text work ss ns
                                          else admitTextST pl h res text work ss ns
                                )
    )

-- Read-only column peeks matching legacy NodeIndex short/nullary/int sets.
peekIntST :: forall s. Bool -> Int -> NodeStore s -> ST s Int
peekIntST forceEmpty n (NodeStore _ _ _ _ (NodeMeta _ vals htCap ht _ ovUsed ov fInt _)) =
  stBind
    (stReturn ())
    ( \_ ->
        if fInt == (0 - 1)
          then if forceEmpty then case StrictInt n of StrictInt _ -> stReturn (0 - 1) else stReturn (0 - 1)
          else
            if fInt >= 0
              then
                if forceEmpty
                  then case StrictInt n of
                    StrictInt n' ->
                      stBind
                        (readSTArray vals fInt)
                        ( \oldEntry -> case oldEntry of
                            FInt v0 -> case StrictInt v0 of StrictInt v0' -> if v0' == n' then stReturn fInt else stReturn (0 - 1)
                            _ -> stReturn (0 - 1)
                        )
                  else
                    stBind
                      (readSTArray vals fInt)
                      ( \oldEntry -> case oldEntry of
                          FInt v0 -> case StrictInt v0 of StrictInt v0' -> if v0' == n then stReturn fInt else stReturn (0 - 1)
                          _ -> stReturn (0 - 1)
                      )
              else case StrictInt n of
                StrictInt n' ->
                  case StrictInt (hashInt62 n') of
                    StrictInt h ->
                      case StrictInt (htCap - 1) of
                        StrictInt mask ->
                          case StrictInt (andInt h mask) of
                            StrictInt startSlot ->
                              stBind
                                (probeIntHTST ht vals mask startSlot 0 n')
                                ( \res ->
                                    if res >= 0
                                      then stReturn res
                                      else
                                        if ovUsed
                                          then case M.lookup compareEntry (EInt n') ov of
                                            Just found -> stReturn found
                                            Nothing -> stReturn (0 - 1)
                                          else stReturn (0 - 1)
                                )
    )

peekNode0ST :: forall s. Int -> NodeStore s -> ST s Int
peekNode0ST tag (NodeStore _ _ _ _ (NodeMeta _ vals htCap ht nullSmall ovUsed ov _ _)) =
  stBind
    (stReturn ())
    ( \_ ->
        if tag < 128
          then readSTArray nullSmall tag
          else case StrictInt (hashNode0_62 tag) of
            StrictInt h ->
              case StrictInt (htCap - 1) of
                StrictInt mask ->
                  case StrictInt (andInt h mask) of
                    StrictInt startSlot ->
                      stBind
                        (probeNodeHTST ht vals mask startSlot 0 (FNode0 tag))
                        ( \res ->
                            if res >= 0
                              then stReturn res
                              else
                                if ovUsed
                                  then case M.lookup compareEntry (ENode tag []) ov of
                                    Just found -> stReturn found
                                    Nothing -> stReturn (0 - 1)
                                  else stReturn (0 - 1)
                        )
    )

peekNode1ST :: forall s. Int -> Int -> NodeStore s -> ST s Int
peekNode1ST tag a (NodeStore _ _ _ _ (NodeMeta _ vals htCap ht _ ovUsed ov _ _)) =
  stBind
    (stReturn ())
    ( \_ ->
        case StrictInt (hashNode1_62 tag a) of
          StrictInt h ->
            case StrictInt (htCap - 1) of
              StrictInt mask ->
                case StrictInt (andInt h mask) of
                  StrictInt startSlot ->
                    stBind
                      (probeNode1HTST ht vals mask startSlot 0 tag a)
                      ( \res ->
                          if res >= 0
                            then stReturn res
                            else
                              if ovUsed
                                then case M.lookup compareEntry (ENode tag [a]) ov of
                                  Just found -> stReturn found
                                  Nothing -> stReturn (0 - 1)
                                else stReturn (0 - 1)
                      )
    )

data ColumnResult
  = ColDone [Int] !Int
  | ColMiss Value [Value] [Int] !Int

planColumnST ::
  forall s.
  PlanLimits ->
  Int ->
  Int ->
  [Value] ->
  [Int] ->
  Int ->
  NodeStore s ->
  ST s ColumnResult
planColumnST pl room startWork pending acc used ns =
  stBind
    (stReturn ())
    ( \_ -> case pl of
        PlanLimits _ _ _ _ _ _ budget _ -> case pending of
          [] -> stReturn (ColDone acc used)
          value : more ->
            if room < 1 || used > budget - 2
              then stReturn (ColMiss value more acc used)
              else
                let longRun = used - startWork >= 1024
                 in case value of
                      VInt n ->
                        stBind
                          (peekIntST longRun n ns)
                          ( \idx ->
                              if idx < 0
                                then stReturn (ColMiss value more acc used)
                                else case StrictInt (used + 1) of
                                  StrictInt next -> planColumnST pl room startWork more (idx : acc) next ns
                          )
                      VNode tag children ->
                        if tag < 0 || tag >= 65536
                          then stReturn (ColMiss value more acc used)
                          else case children of
                            [] ->
                              stBind
                                (peekNode0ST tag ns)
                                ( \idx ->
                                    if idx < 0
                                      then stReturn (ColMiss value more acc used)
                                      else case StrictInt (used + 1) of
                                        StrictInt next -> planColumnST pl room startWork more (idx : acc) next ns
                                )
                            child : moreChildren -> case child of
                              VInt n -> case moreChildren of
                                [] ->
                                  if longRun
                                    then case StrictInt n of
                                      StrictInt n' ->
                                        stBind
                                          (peekIntST True n' ns)
                                          ( \intId ->
                                              if intId < 0 || intId >= 4194304
                                                then stReturn (ColMiss value more acc used)
                                                else
                                                  stBind
                                                    (peekNode1ST tag intId ns)
                                                    ( \idx ->
                                                        if idx < 0
                                                          then stReturn (ColMiss value more acc used)
                                                          else case StrictInt (used + 2) of
                                                            StrictInt next -> planColumnST pl room startWork more (idx : acc) next ns
                                                    )
                                          )
                                    else
                                      stBind
                                        (peekIntST False n ns)
                                        ( \intId ->
                                            if intId < 0 || intId >= 4194304
                                              then stReturn (ColMiss value more acc used)
                                              else
                                                stBind
                                                  (peekNode1ST tag intId ns)
                                                  ( \idx ->
                                                      if idx < 0
                                                        then stReturn (ColMiss value more acc used)
                                                        else case StrictInt (used + 2) of
                                                          StrictInt next -> planColumnST pl room startWork more (idx : acc) next ns
                                                  )
                                        )
                                _ -> stReturn (ColMiss value more acc used)
                              _ -> stReturn (ColMiss value more acc used)
                      _ -> stReturn (ColMiss value more acc used)
    )

data StrictSymbol = StrictSymbol !Symbol

materializeSymsST :: forall s. Int -> STArray s SymSlot -> [Symbol] -> ST s [Symbol]
materializeSymsST i arr acc =
  stBind
    (stReturn ())
    ( \_ ->
        if i < 0
          then stReturn acc
          else
            stBind
              (readSTArray arr i)
              ( \slot -> case slot of
                  SymSlot text size _ _ ->
                    case StrictSymbol (Symbol text size) of
                      StrictSymbol sym ->
                        case StrictInt (i - 1) of
                          StrictInt nextI -> materializeSymsST nextI arr (sym : acc)
              )
    )

materializeEntriesST :: forall s. Int -> STArray s FlatEntry -> [Entry] -> ST s [Entry]
materializeEntriesST i arr acc =
  stBind
    (stReturn ())
    ( \_ ->
        if i < 0
          then stReturn acc
          else
            stBind
              (readSTArray arr i)
              ( \entry ->
                  case StrictInt (i - 1) of
                    StrictInt nextI -> materializeEntriesST nextI arr (flatToEntry entry : acc)
              )
    )

finishTablesST ::
  forall s.
  Int ->
  [Int] ->
  SymStore s ->
  NodeStore s ->
  ST s Tables
finishTablesST rootCount revRoots (SymStore symCount _ _ _ _ (SymMeta _ symVals _ _ _ _)) (NodeStore nodeCount edges _ _ (NodeMeta _ nodeVals _ _ _ _ _ _ _)) =
  stBind
    (materializeSymsST (symCount - 1) symVals [])
    ( \syms ->
        stBind
          (materializeEntriesST (nodeCount - 1) nodeVals [])
          (\entries -> stReturn (Tables syms entries (reverse revRoots) symCount nodeCount rootCount edges))
    )

data PlannedTables = PlannedTables !Layout !Tables

finishLayoutTablesST ::
  forall s.
  Limits ->
  Int ->
  [Int] ->
  Int ->
  Int ->
  Int ->
  STArray s SymSlot ->
  Int ->
  Int ->
  Int ->
  STArray s FlatEntry ->
  DeferredInt ->
  ST s (Either String PlannedTables)
finishLayoutTablesST limits rootCount revRoots symCount symWire textNodes symVals nodeCount edges fixedBits nodeVals deferred =
  stBind
    (stReturn ())
    ( \_ -> case layoutCounts limits symCount nodeCount rootCount edges symWire textNodes fixedBits deferred of
        Left message -> stReturn (Left message)
        Right geometry ->
          stBind
            (materializeSymsST (symCount - 1) symVals [])
            ( \syms ->
                stBind
                  (materializeEntriesST (nodeCount - 1) nodeVals [])
                  (\entries -> stReturn (Right (PlannedTables geometry (Tables syms entries (reverse revRoots) symCount nodeCount rootCount edges))))
            )
    )

planLayoutDoneST ::
  forall s.
  Limits ->
  Int ->
  PlanLoopRes s ->
  ST s (Either String PlannedTables)
planLayoutDoneST limits rootCount planned =
  stBind
    (stReturn ())
    ( \_ -> case planned of
        PlanErr message -> stReturn (Left message)
        PlanOk revRoots _ _ (SymStore symCount _ symWire _ textNodes (SymMeta _ symVals _ _ _ _)) (NodeStore nodeCount edges fixedBits _ (NodeMeta _ nodeVals _ _ _ _ _ fInt _)) ->
          if fInt >= 0
            then
              stBind
                (readSTArray nodeVals fInt)
                ( \e -> case e of
                    FInt v0 -> finishLayoutTablesST limits rootCount revRoots symCount symWire textNodes symVals nodeCount edges fixedBits nodeVals (DeferredInt v0)
                    _ -> finishLayoutTablesST limits rootCount revRoots symCount symWire textNodes symVals nodeCount edges fixedBits nodeVals NoDeferredInt
                )
            else finishLayoutTablesST limits rootCount revRoots symCount symWire textNodes symVals nodeCount edges fixedBits nodeVals NoDeferredInt
    )

planLayoutWith :: AtomIds -> Limits -> [Value] -> Either String PlannedTables
planLayoutWith initial limits roots = do
  ensure (validLimits limits) "invalid binary codec limits"
  rootCount <- boundedLength (min (maxEdges limits) (maxExpandedWork limits)) roots
  if rootCount == 0
    then case layoutCounts limits 0 0 0 0 0 0 0 NoDeferredInt of
      Left message -> Left message
      Right geometry -> Right (PlannedTables geometry (Tables [] [] [] 0 0 0 0))
    else
      let pl = packPlanLimits limits
       in runST
            ( stBind
                (newPlanStoresForRootsST limits rootCount)
                ( \initS -> case initS of
                    InitStores ss ns ->
                      stBind
                        (planLoopST pl ss ns 0 0 dummyValue (EncodeValues 1 roots EncodeDone) [] 0 initial)
                        (\planned -> planLayoutDoneST limits rootCount planned)
                )
            )

planLayoutRootsWith :: forall a. (a -> Value) -> AtomIds -> Limits -> Int -> [a] -> Either String PlannedTables
planLayoutRootsWith project initial limits aggregate roots = do
  ensure (validLimits limits) "invalid binary codec limits"
  ensure (validRootBudget aggregate) "invalid binary root-work budget"
  rootCount <- boundedLength (min (maxEdges limits) aggregate) roots
  if rootCount == 0
    then case layoutCounts limits 0 0 0 0 0 0 0 NoDeferredInt of
      Left message -> Left message
      Right geometry -> Right (PlannedTables geometry (Tables [] [] [] 0 0 0 0))
    else
      let pl = packPlanLimits limits
       in runST
            ( stBind
                (newPlanStoresForRootsST limits rootCount)
                ( \initS -> case initS of
                    InitStores ss ns ->
                      stBind
                        (planRootsST project pl aggregate roots [] initial ss ns)
                        (\planned -> planLayoutDoneST limits rootCount planned)
                )
            )

planLayoutRootBounded :: Limits -> Int -> [Value] -> Either String (PlannedTables, Int)
planLayoutRootBounded limits aggregate roots = do
  ensure (validLimits limits) "invalid binary codec limits"
  ensure (validRootBudget aggregate) "invalid binary root-work budget"
  rootCount <- boundedLength (min (maxEdges limits) aggregate) roots
  if rootCount == 0
    then case layoutCounts limits 0 0 0 0 0 0 0 NoDeferredInt of
      Left message -> Left message
      Right geometry -> Right (PlannedTables geometry (Tables [] [] [] 0 0 0 0), 0)
    else
      let pl = packPlanLimits limits
       in runST
            ( stBind
                (newPlanStoresForRootsST limits rootCount)
                ( \initS -> case initS of
                    InitStores ss ns ->
                      stBind
                        (planRootsST (\root -> root) pl aggregate roots [] NoAtomIds ss ns)
                        ( \planned -> case planned of
                            PlanErr message -> stReturn (Left message)
                            PlanOk _ remaining _ _ _ ->
                              case StrictInt (aggregate - remaining) of
                                StrictInt used ->
                                  stBind
                                    (planLayoutDoneST limits rootCount planned)
                                    (\built -> stReturn (mapEither (\pt -> (pt, used)) built))
                        )
                )
            )

data InitStores s = InitStores !(SymStore s) !(NodeStore s)

nextPow2Bounded :: Int -> Int -> Int -> Int
nextPow2Bounded cap limit target =
  if cap >= target || cap >= limit
    then cap
    else
      let doubled = cap + cap
       in if doubled > limit then cap else seq doubled (nextPow2Bounded doubled limit target)

newPlanStoresForRootsST :: forall s. Limits -> Int -> ST s (InitStores s)
newPlanStoresForRootsST limits rootCount =
  if rootCount <= 4
    then newPlanStoresST ()
    else
      let symLimit = min 16384 (max 16 (maxSymbols limits))
          symCap = nextPow2Bounded 16 symLimit (rootCount * 4)
          symHTCap = symCap + symCap
          nodeLimit = min 65536 (max 32 (maxNodes limits))
          nodeCap = nextPow2Bounded 32 nodeLimit (rootCount * 32)
          nodeHTCap = nodeCap + nodeCap
       in seq
            symCap
            ( seq
                symHTCap
                ( seq
                    nodeCap
                    ( seq
                        nodeHTCap
                        ( stBind
                            (newSTArray symCap dummySymSlot)
                            ( \symVals ->
                                stBind
                                  (newSTArray symHTCap (0 - 1))
                                  ( \symHT ->
                                      stBind
                                        (newSTArray nodeCap dummyFlatEntry)
                                        ( \nodeVals ->
                                            stBind
                                              (newSTArray nodeHTCap (0 - 1))
                                              ( \nodeHT ->
                                                  stBind
                                                    (newSTArray 128 (0 - 1))
                                                    ( \nullSmall ->
                                                        stReturn
                                                          ( InitStores
                                                              (SymStore 0 0 0 0 0 (SymMeta symCap symVals symHTCap symHT False M.empty))
                                                              (NodeStore 0 0 0 0 (NodeMeta nodeCap nodeVals nodeHTCap nodeHT nullSmall False M.empty (0 - 1) (0 - 1)))
                                                          )
                                                    )
                                              )
                                        )
                                  )
                            )
                        )
                    )
                )
            )

newPlanStoresST :: forall s. () -> ST s (InitStores s)
newPlanStoresST () =
  stBind
    (newSTArray 16 dummySymSlot)
    ( \symVals ->
        stBind
          (newSTArray 32 (0 - 1))
          ( \symHT ->
              stBind
                (newSTArray 32 dummyFlatEntry)
                ( \nodeVals ->
                    stBind
                      (newSTArray 64 (0 - 1))
                      ( \nodeHT ->
                          stBind
                            (newSTArray 128 (0 - 1))
                            ( \nullSmall ->
                                stReturn
                                  ( InitStores
                                      (SymStore 0 0 0 0 0 (SymMeta 16 symVals 32 symHT False M.empty))
                                      (NodeStore 0 0 0 0 (NodeMeta 32 nodeVals 64 nodeHT nullSmall False M.empty (0 - 1) (0 - 1)))
                                  )
                            )
                      )
                )
          )
    )

plan :: Limits -> [Value] -> Either String Tables
plan = planWith NoAtomIds

planWith :: AtomIds -> Limits -> [Value] -> Either String Tables
planWith initial limits roots = do
  ensure (validLimits limits) "invalid binary codec limits"
  rootCount <- boundedLength (min (maxEdges limits) (maxExpandedWork limits)) roots
  if rootCount == 0
    then Right (Tables [] [] [] 0 0 0 0)
    else
      let pl = packPlanLimits limits
       in runST
            ( stBind
                (newPlanStoresForRootsST limits rootCount)
                ( \initS -> case initS of
                    InitStores ss ns ->
                      stBind
                        (planLoopST pl ss ns 0 0 dummyValue (EncodeValues 1 roots EncodeDone) [] 0 initial)
                        ( \planned -> case planned of
                            PlanErr message -> stReturn (Left message)
                            PlanOk stack _ _ ss1 ns1 ->
                              stBind (finishTablesST rootCount stack ss1 ns1) (\tables -> stReturn (Right tables))
                        )
                )
            )

-- Each root keeps the original subtree-work limit. Symbol/node
-- interning and all physical counts remain global across the whole plan.
-- The second result is exact expanded work, including every repeated root,
-- child and text occurrence. This does not materialize an auxiliary Graph.
planRootBounded :: Limits -> Int -> [Value] -> Either String (Tables, Int)
planRootBounded = planRootsWith NoAtomIds

planRootsWith :: AtomIds -> Limits -> Int -> [Value] -> Either String (Tables, Int)
planRootsWith initial limits aggregate roots = do
  ensure (validLimits limits) "invalid binary codec limits"
  ensure (validRootBudget aggregate) "invalid binary root-work budget"
  rootCount <- boundedLength (min (maxEdges limits) aggregate) roots
  if rootCount == 0
    then Right (Tables [] [] [] 0 0 0 0, 0)
    else
      let pl = packPlanLimits limits
       in runST
            ( stBind
                (newPlanStoresForRootsST limits rootCount)
                ( \initS -> case initS of
                    InitStores ss ns ->
                      stBind
                        (planRootsST (\root -> root) pl aggregate roots [] initial ss ns)
                        ( \planned -> case planned of
                            PlanErr message -> stReturn (Left message)
                            PlanOk stack remaining _ ss1 ns1 ->
                              case StrictInt (aggregate - remaining) of
                                StrictInt used ->
                                  stBind (finishTablesST rootCount stack ss1 ns1) (\tables -> stReturn (Right (tables, used)))
                        )
                )
            )

data PlanLoopRes s
  = PlanErr String
  | PlanOk [Int] !Int AtomIds !(SymStore s) !(NodeStore s)

planRootsST ::
  forall a s.
  (a -> Value) ->
  PlanLimits ->
  Int ->
  [a] ->
  [Int] ->
  AtomIds ->
  SymStore s ->
  NodeStore s ->
  ST s (PlanLoopRes s)
planRootsST project pl remaining roots stack atoms ss ns =
  stBind
    (stReturn ())
    ( \_ -> case pl of
        PlanLimits _ _ _ _ _ _ mWork _ -> case roots of
          [] -> stReturn (PlanOk stack remaining atoms ss ns)
          root : rest ->
            let rootPl = withPlanWork pl (min mWork remaining)
             in stBind
                  (planLoopST rootPl ss ns 1 1 (project root) EncodeDone stack 0 atoms)
                  ( \planned -> case planned of
                      PlanErr message -> stReturn (PlanErr message)
                      PlanOk nextStack used nextAtoms ss1 ns1 ->
                        case StrictInt (remaining - used) of
                          StrictInt nextRemaining -> planRootsST project pl nextRemaining rest nextStack nextAtoms ss1 ns1
                  )
    )

rememberAtom tag children index saved = case saved of
  NoAtomIds -> saved
  AtomIds nameTag namePair primTag opcodeTag emptyTag prim names named proofs ->
    let save primitive bindings atoms = AtomIds nameTag namePair primTag opcodeTag emptyTag primitive bindings atoms proofs
        ordinary =
          if tag == primTag
            then case children of
              [VNode inner [VInt code], VNode tailTag []] ->
                if inner == opcodeTag && tailTag == emptyTag
                  then save (Just (code, index)) names named
                  else saved
              _ -> saved
            else
              if tag == nameTag
                then case children of
                  [VNode inner [VInt binding, VText hint]] ->
                    if inner /= namePair || binding < 0 || binding >= 64
                      then saved
                      else save prim (IM.insert binding (hint, stringUtf8Length hint, index) names) named
                  _ -> saved
                else case named of
                  NamedAtoms namedTag table ->
                    if tag /= namedTag || M.size table >= 64
                      then saved
                      else case children of
                        [VText text, VNode tailTag []] ->
                          if tailTag == emptyTag
                            then
                              save
                                prim
                                names
                                (NamedAtoms namedTag (M.insert compareString text (stringUtf8Length text, index) table))
                            else saved
                        _ -> saved
                  NoNamedAtoms -> saved
     in case proofs of
          ProofAtoms thenTag inner bottom ctor elim _ cache ->
            if tag /= thenTag
              then ordinary
              else case children of
                [first, end] -> case proofField inner bottom ctor first of
                  Just (text, args) ->
                    if atomEmpty emptyTag args && atomEmpty elim end
                      then
                        AtomIds
                          nameTag
                          namePair
                          primTag
                          opcodeTag
                          emptyTag
                          prim
                          names
                          named
                          (ProofAtoms thenTag inner bottom ctor elim (Just (text, stringUtf8Length text, index)) cache)
                      else ordinary
                  Nothing -> ordinary
                _ -> ordinary
          NoProofAtoms -> ordinary

-- A miss follows ordinary planning. Keeping the shape tests separate also
-- preserves its demand order on an ill-formed nested value: check the tag,
-- then the complete field spine, then the fields from left to right.
atomInteger tag node = case node of
  VNode actual args ->
    if actual /= tag
      then Nothing
      else case args of
        [field] -> case field of VInt code -> Just code; _ -> Nothing
        _ -> Nothing
  _ -> Nothing

atomEmpty tag node = case node of
  VNode actual fields -> actual == tag && null fields
  _ -> False

atomNameFields tag node = case node of
  VNode actual args ->
    if actual /= tag
      then Nothing
      else case args of
        [left, right] -> case left of VInt binding -> Just (binding, right); _ -> Nothing
        _ -> Nothing
  _ -> Nothing

-- A ground argument is encoded as Then (Inner (Bottom (Con name []))) Elim.
-- Return the name and its still-lazy argument-list node. The writer must
-- account for the UTF-8 payload before it can examine either trailing node.
proofField inner bottom ctor first =
  let child expected value next = case value of
        VNode tag args ->
          if tag /= expected || tag < 0 || tag > 2147483647
            then Nothing
            else case args of
              [field] -> next field
              _ -> Nothing
        _ -> Nothing
   in child
        inner
        first
        ( \p ->
            child
              bottom
              p
              ( \ty -> case ty of
                  VNode tag fields ->
                    if tag /= ctor || tag < 0 || tag > 2147483647
                      then Nothing
                      else case fields of
                        [field, args] -> case field of VText name -> Just (name, args); _ -> Nothing
                        _ -> Nothing
                  _ -> Nothing
              )
        )

-- Describe only a previously admitted subtree, up to three composition
-- levels (eight complete arguments). Cache both the exact grouping and
-- the last elementary atom the ordinary traversal would leave available.
data ProofKey = ProofLeaf String | ProofPair ProofKey ProofKey

data ProofSize = ProofSize ProofKey Int Int Int String

data ProofCache
  = NoProofCache
  | EmptyProofCache
  | LastProof ProofKey Int Int Int Int (String, Int, Int)

captureProof thenTag inner bottom ctor empty elim =
  let child room node = case node of
        VNode tag fields -> if tag == thenTag then capture room fields else Nothing
        _ -> Nothing
      capture room fields = case fields of
        [a, b] -> case proofField inner bottom ctor a of
          Just (name, args) ->
            if atomEmpty empty args && atomEmpty elim b
              then
                Just (ProofSize (ProofLeaf name) 5 7 (7 + stringUtf8Length name) name)
              else Nothing
          Nothing ->
            if room == 0
              then Nothing
              else case child (room - 1) a of
                Nothing -> Nothing
                Just (ProofSize x dx nx wx _) -> case child (room - 1) b of
                  Nothing -> Nothing
                  Just (ProofSize y dy ny wy last) ->
                    Just (ProofSize (ProofPair x y) (1 + max dx dy) (1 + nx + ny) (1 + wx + wy) last)
        _ -> Nothing
   in capture 3

matchesProof thenTag inner bottom ctor empty elim =
  let child key node = case node of
        VNode actual fields -> actual == thenTag && same key fields
        _ -> False
      same key fields = case fields of
        [a, b] -> case key of
          ProofPair x y -> child x a && child y b
          ProofLeaf expected -> case proofField inner bottom ctor a of
            Just (name, args) -> eqString expected name && atomEmpty empty args && atomEmpty elim b
            Nothing -> False
        _ -> False
   in same

rememberComposition children identity saved = case saved of
  AtomIds n np p op empty prim names named (ProofAtoms t i b c e previous cache) -> case previous of
    -- An admitted leaf has already demanded all six proof tags. With
    -- distinct tags, at least three descendant tags took the ordinary
    -- atom path on its first admission, so its root descriptors are also
    -- known. A colliding schema stays on the original traversal.
    Just last@(lastName, _, _) ->
      let roles = [t, i, b, c, e, empty]
          allowed role =
            role
              /= n
              && role
              /= p
              && (case named of NoNamedAtoms -> True; NamedAtoms k _ -> role /= k)
          usable = length (nubBy (==) roles) == 6 && all allowed roles
          store value = AtomIds n np p op empty prim names named (ProofAtoms t i b c e previous value)
       in if not usable
            then store NoProofCache
            else case captureProof t i b c empty e children of
              Just (ProofSize key@(ProofPair _ _) height nodes work lastLeaf) ->
                if eqString lastName lastLeaf then store (LastProof key height nodes work identity last) else saved
              _ -> saved
    Nothing -> saved
  _ -> saved

-- Most constructors are unrelated to any cached atom. Inspect only the
-- active descriptor tags before building the speculative matcher's state.
-- This preserves proof precedence even when descriptors share a tag.
atomCandidateTag :: Int -> AtomIds -> Bool
atomCandidateTag tag saved = case saved of
  NoAtomIds -> False
  AtomIds name _ primitive _ _ _ _ named proofs ->
    (case proofs of ProofAtoms first _ _ _ _ _ _ -> tag == first; NoProofAtoms -> False)
      || tag
      == primitive
      || tag
      == name
      || (case named of NamedAtoms key _ -> tag == key; NoNamedAtoms -> False)

data AtomDecision
  = AtomFail String
  | AtomReuse !Int !Int AtomIds
  | AtomDescend EncodeTask

tryAtomDecision :: PlanLimits -> Int -> Int -> [Value] -> EncodeTask -> Int -> Int -> Int -> AtomIds -> AtomDecision
tryAtomDecision (PlanLimits _ _ _ mNodes mEdges mDepth mWork isIdx) depth tag children rest count edges work saved = case saved of
  NoAtomIds -> AtomDescend rest
  AtomIds nameTag namePair primitiveTag opcodeTag emptyTag primitive names named proofs ->
    let isNamed = case named of NamedAtoms namedTag _ -> tag == namedTag; NoNamedAtoms -> False
        available = mWork - work
        enoughRoom =
          mDepth
            >= 2
            && depth
            <= mDepth
            - 2
            && available
            >= 3
            && mNodes
            - count
            >= 4
            && mEdges
            - edges
            >= 3
        remember = AtomDescend (EncodeRemember tag children rest)
        reuseWith amount index nextAtoms =
          if amount < 0 || amount > available
            then AtomFail "binary expanded-work limit exceeded"
            else let next = work + amount in seq next (AtomReuse index next nextAtoms)
        reuse amount index = reuseWith amount index saved
        usePrimitive first second = case primitive of
          Nothing -> remember
          Just (expected, index) -> case atomInteger opcodeTag first of
            Just code -> if code == expected && atomEmpty emptyTag second then reuse 3 index else remember
            Nothing -> remember
        useName first = case atomNameFields namePair first of
          Nothing -> remember
          Just (binding, text) -> case IM.lookup binding names of
            Nothing -> remember
            Just (expected, bytes, index) ->
              let textWork = if isIdx then 0 else bytes
               in if textWork > available - 3
                    then AtomDescend rest
                    else case text of
                      VText hint -> if eqString expected hint then reuse (3 + textWork) index else remember
                      _ -> remember
        useNamed first second = case first of
          VText text -> case named of
            NamedAtoms _ table -> case M.lookup compareString text table of
              Nothing -> remember
              Just (bytes, index) ->
                let textWork = if isIdx then 0 else bytes
                 in if textWork > available - 2
                      then AtomDescend rest
                      else if atomEmpty emptyTag second then reuse (2 + textWork) index else remember
            NoNamedAtoms -> AtomDescend rest
          _ -> remember
        compound inner bottom ctor elim cache first = case cache of
          NoProofCache -> AtomDescend rest
          _ -> case first of
            VNode firstTag _ ->
              if firstTag /= tag
                then AtomDescend rest
                else
                  let record = AtomDescend (EncodeComposition children rest)
                   in case cache of
                        LastProof key height size cost identity last ->
                          let proofWork = if isIdx then size else cost
                           in if height
                                > mDepth
                                - depth
                                + 1
                                || size
                                > mNodes
                                - count
                                || size
                                - 1
                                > mEdges
                                - edges
                                || proofWork
                                - 1
                                > available
                                then AtomDescend rest
                                else
                                  if matchesProof tag inner bottom ctor emptyTag elim key children
                                    then
                                      let atoms =
                                            AtomIds
                                              nameTag
                                              namePair
                                              primitiveTag
                                              opcodeTag
                                              emptyTag
                                              primitive
                                              names
                                              named
                                              (ProofAtoms tag inner bottom ctor elim (Just last) cache)
                                       in reuseWith (proofWork - 1) identity atoms
                                    else record
                        _ -> record
            _ -> AtomDescend rest
        tryProof inner bottom ctor elim previous cache = case children of
          [first, end] -> case proofField inner bottom ctor first of
            Nothing -> compound inner bottom ctor elim cache first
            Just (name, args) -> case previous of
              Nothing -> remember
              Just (expected, bytes, index) ->
                let textWork = if isIdx then 0 else bytes
                 in if textWork > available - 6
                      then AtomDescend rest
                      else
                        if not (eqString expected name)
                          then remember
                          else
                            if atomEmpty emptyTag args && atomEmpty elim end
                              then reuse (6 + textWork) index
                              else AtomDescend rest
          _ -> AtomDescend rest
        ordinaryAtoms =
          if (tag /= primitiveTag && tag /= nameTag && not isNamed) || not enoughRoom
            then AtomDescend rest
            else case boundedLength (min mEdges (mWork - 1)) children of
              Left message -> AtomFail message
              Right arity ->
                if tag == primitiveTag && arity == 2
                  then case children of
                    [first, second] -> usePrimitive first second
                    _ -> AtomDescend rest
                  else
                    if tag == nameTag && arity == 1
                      then case children of
                        [first] -> useName first
                        _ -> AtomDescend rest
                      else
                        if isNamed && arity == 2
                          then case children of
                            [first, second] -> useNamed first second
                            _ -> AtomDescend rest
                          else AtomDescend rest
     in case proofs of
          ProofAtoms thenTag inner bottom ctor elim previous cache ->
            if tag
              == thenTag
              && depth
              <= mDepth
              - 4
              && available
              >= 6
              && mNodes
              - count
              >= 7
              && mEdges
              - edges
              >= 6
              then tryProof inner bottom ctor elim previous cache
              else ordinaryAtoms
          NoProofAtoms -> ordinaryAtoms

-- Single self-tail-recursive ST planner loop with inline nullarySmall and
-- direct-slot fast paths for unary/binary closes (zero NodeStep boxing on
-- ~67% of all node visits).
planLoopST ::
  forall s.
  PlanLimits ->
  SymStore s ->
  NodeStore s ->
  Int ->
  Int ->
  Value ->
  EncodeTask ->
  [Int] ->
  Int ->
  AtomIds ->
  ST s (PlanLoopRes s)
planLoopST pl ss ns mode depthOrId val tasks stack work atoms =
  stBind
    (stReturn ())
    ( \_ -> case pl of
        PlanLimits _ _ _ mNodes mEdges mDepth mWork _ -> case Strict2 depthOrId work of
          Strict2 depthOrId work ->
            if mode == 0
              then case tasks of
                EncodeDone -> stReturn (PlanOk stack work atoms ss ns)
                EncodeComposition children rest -> case stack of
                  index : _ -> case StrictAtom (rememberComposition children index atoms) of
                    StrictAtom nextAtoms -> planLoopST pl ss ns 0 0 dummyValue rest stack work nextAtoms
                  [] -> stReturn (PlanErr "binary reference stack underflow")
                EncodeRemember tag children rest -> case stack of
                  index : _ -> case StrictAtom (rememberAtom tag children index atoms) of
                    StrictAtom nextAtoms -> planLoopST pl ss ns 0 0 dummyValue rest stack work nextAtoms
                  [] -> stReturn (PlanErr "binary reference stack underflow")
                EncodeValues depth values rest -> case values of
                  [] -> planLoopST pl ss ns 0 0 dummyValue rest stack work atoms
                  value : more -> case rest of
                    EncodeClose _ n _ ->
                      if n >= 32 && mDepth - depth >= 1 && work <= mWork - 2
                        then case value of
                          VInt _ ->
                            stBind
                              (planColumnST pl (mDepth - depth) work values stack work ns)
                              ( \col -> case col of
                                  ColDone acc used -> planLoopST pl ss ns 0 0 dummyValue rest acc used atoms
                                  ColMiss missVal rem acc used ->
                                    planLoopST pl ss ns 1 depth missVal (EncodeValues depth rem rest) acc used atoms
                              )
                          VNode ctag cchildren ->
                            let tryCol =
                                  ctag
                                    >= 0
                                    && ctag
                                    < 65536
                                    && case cchildren of
                                      [] -> True
                                      child : moreChildren -> case child of
                                        VInt _ -> case moreChildren of
                                          [] -> True
                                          _ -> False
                                        _ -> False
                             in if tryCol
                                  then
                                    stBind
                                      (planColumnST pl (mDepth - depth) work values stack work ns)
                                      ( \col -> case col of
                                          ColDone acc used -> planLoopST pl ss ns 0 0 dummyValue rest acc used atoms
                                          ColMiss missVal rem acc used ->
                                            planLoopST pl ss ns 1 depth missVal (EncodeValues depth rem rest) acc used atoms
                                      )
                                  else planLoopST pl ss ns 1 depth value (EncodeValues depth more rest) stack work atoms
                          _ -> planLoopST pl ss ns 1 depth value (EncodeValues depth more rest) stack work atoms
                        else planLoopST pl ss ns 1 depth value (EncodeValues depth more rest) stack work atoms
                    _ -> planLoopST pl ss ns 1 depth value (EncodeValues depth more rest) stack work atoms
                EncodeClose tag 0 rest ->
                  stBind
                    (internNode0ST pl tag ns)
                    ( \step -> case step of
                        NodeStep idx ns1 ->
                          if idx < 0
                            then stReturn (PlanErr (planErrorText idx))
                            else planLoopST pl ss ns1 2 idx dummyValue rest stack work atoms
                    )
                EncodeClose tag 1 rest -> case stack of
                  child : restStack ->
                    stBind
                      (internFlatNodeST pl tag 1 child (FNode1 tag child) ns)
                      ( \step -> case step of
                          NodeStep idx ns1 ->
                            if idx < 0
                              then stReturn (PlanErr (planErrorText idx))
                              else planLoopST pl ss ns1 2 idx dummyValue rest restStack work atoms
                      )
                  [] -> stReturn (PlanErr "binary encoder internal reference stack underflow")
                EncodeClose tag 2 rest -> case stack of
                  right : left : restStack ->
                    let newest = if left > right then left else right
                     in stBind
                          (internFlatNodeST pl tag 2 newest (FNode2 tag left right) ns)
                          ( \step -> case step of
                              NodeStep idx ns1 ->
                                if idx < 0
                                  then stReturn (PlanErr (planErrorText idx))
                                  else planLoopST pl ss ns1 2 idx dummyValue rest restStack work atoms
                          )
                  _ -> stReturn (PlanErr "binary encoder internal reference stack underflow")
                EncodeClose tag 3 rest -> case stack of
                  c : b : a : restStack ->
                    let newest = max a (max b c)
                     in stBind
                          (internFlatNodeST pl tag 3 newest (FNode3 tag a b c) ns)
                          ( \step -> case step of
                              NodeStep idx ns1 ->
                                if idx < 0
                                  then stReturn (PlanErr (planErrorText idx))
                                  else planLoopST pl ss ns1 2 idx dummyValue rest restStack work atoms
                          )
                  _ -> stReturn (PlanErr "binary encoder internal reference stack underflow")
                EncodeClose tag arity rest -> case takeIds arity stack [] of
                  Left message -> stReturn (PlanErr message)
                  Right (children, remaining) ->
                    let newest = case children of [] -> 0 - 1; x : xs -> maxIds x xs
                     in stBind
                          (internFlatNodeST pl tag arity newest (FNodeN tag arity children) ns)
                          ( \step -> case step of
                              NodeStep idx ns1 ->
                                if idx < 0
                                  then stReturn (PlanErr (planErrorText idx))
                                  else planLoopST pl ss ns1 2 idx dummyValue rest remaining work atoms
                          )
                EncodeRight _ _ _ _ -> case stack of
                  index : remaining -> planLoopST pl ss ns 2 index dummyValue tasks remaining work atoms
                  [] -> stReturn (PlanErr "binary encoder internal reference stack underflow")
                EncodePair _ _ _ -> case stack of
                  index : remaining -> planLoopST pl ss ns 2 index dummyValue tasks remaining work atoms
                  [] -> stReturn (PlanErr "binary encoder internal reference stack underflow")
              else
                if mode == 2
                  then case tasks of
                    EncodeRight depth tag right rest ->
                      planLoopST pl ss ns 1 depth right (EncodePair tag depthOrId rest) stack work atoms
                    EncodePair tag left rest -> case ns of
                      NodeStore count edges fixedBits htUsed meta@(NodeMeta cap vals _ _ _ _ _ _ _) ->
                        case StrictInt ((if left > depthOrId then left else depthOrId) + 1) of
                          StrictInt ordinal ->
                            if ordinal == count
                              then
                                if count < mNodes && 2 <= mEdges - edges && count < cap
                                  then
                                    stBind
                                      (writeSTArray vals count (FNode2 tag left depthOrId))
                                      ( \_ ->
                                          case StrictInt (fixedBits + smallTagNodeBits tag) of
                                            StrictInt nextFixed ->
                                              case NodeStore (count + 1) (edges + 2) nextFixed htUsed meta of
                                                ns1@(NodeStore _ _ _ _ _) -> planLoopST pl ss ns1 2 count dummyValue rest stack work atoms
                                      )
                                  else
                                    stBind
                                      (admitNodeDirectST pl 2 (smallTagNodeBits tag) (FNode2 tag left depthOrId) ns)
                                      ( \step -> case step of
                                          NodeStep idx ns1 ->
                                            if idx < 0
                                              then stReturn (PlanErr (planErrorText idx))
                                              else planLoopST pl ss ns1 2 idx dummyValue rest stack work atoms
                                      )
                              else
                                stBind
                                  (readSTArray vals ordinal)
                                  ( \existing ->
                                      let hit = case existing of FNode2 t x y -> t == tag && x == left && y == depthOrId; _ -> False
                                       in if hit
                                            then planLoopST pl ss ns 2 ordinal dummyValue rest stack work atoms
                                            else
                                              stBind
                                                (internNode2HTST pl tag left depthOrId ns)
                                                ( \step -> case step of
                                                    NodeStep idx ns1 ->
                                                      if idx < 0
                                                        then stReturn (PlanErr (planErrorText idx))
                                                        else planLoopST pl ss ns1 2 idx dummyValue rest stack work atoms
                                                )
                                  )
                    EncodeClose tag 1 rest -> case ns of
                      NodeStore count edges fixedBits htUsed meta@(NodeMeta cap vals _ _ _ _ _ _ _) ->
                        case StrictInt (depthOrId + 1) of
                          StrictInt ordinal ->
                            if ordinal == count
                              then
                                if count < mNodes && 1 <= mEdges - edges && count < cap
                                  then
                                    stBind
                                      (writeSTArray vals count (FNode1 tag depthOrId))
                                      ( \_ ->
                                          case StrictInt (fixedBits + smallTagNodeBits tag) of
                                            StrictInt nextFixed ->
                                              case NodeStore (count + 1) (edges + 1) nextFixed htUsed meta of
                                                ns1@(NodeStore _ _ _ _ _) -> planLoopST pl ss ns1 2 count dummyValue rest stack work atoms
                                      )
                                  else
                                    stBind
                                      (admitNodeDirectST pl 1 (smallTagNodeBits tag) (FNode1 tag depthOrId) ns)
                                      ( \step -> case step of
                                          NodeStep idx ns1 ->
                                            if idx < 0
                                              then stReturn (PlanErr (planErrorText idx))
                                              else planLoopST pl ss ns1 2 idx dummyValue rest stack work atoms
                                      )
                              else
                                stBind
                                  (readSTArray vals ordinal)
                                  ( \existing ->
                                      let hit = case existing of FNode1 t x -> t == tag && x == depthOrId; _ -> False
                                       in if hit
                                            then planLoopST pl ss ns 2 ordinal dummyValue rest stack work atoms
                                            else
                                              stBind
                                                (internNode1HTST pl tag depthOrId ns)
                                                ( \step -> case step of
                                                    NodeStep idx ns1 ->
                                                      if idx < 0
                                                        then stReturn (PlanErr (planErrorText idx))
                                                        else planLoopST pl ss ns1 2 idx dummyValue rest stack work atoms
                                                )
                                  )
                    _ -> planLoopST pl ss ns 0 0 dummyValue tasks (depthOrId : stack) work atoms
                  else
                    if depthOrId > mDepth
                      then stReturn (PlanErr "binary graph depth limit exceeded")
                      else
                        if work >= mWork
                          then stReturn (PlanErr "binary expanded-work limit exceeded")
                          else case StrictInt (work + 1) of
                            StrictInt nextWork -> case val of
                              VNode tag children ->
                                if tag < 0 || tag > 2147483647
                                  then stReturn (PlanErr "binary constructor tag out of range")
                                  else
                                    let descend following =
                                          let cap = min mEdges (mWork - 1)
                                           in case StrictInt (depthOrId + 1) of
                                                StrictInt childDepth ->
                                                  if cap < 2
                                                    then case boundedLength cap children of
                                                      Left message -> stReturn (PlanErr message)
                                                      Right arity ->
                                                        planLoopST pl ss ns 0 0 dummyValue (EncodeValues childDepth children (EncodeClose tag arity following)) stack nextWork atoms
                                                    else case children of
                                                      -- A cold nullary close uses the same intern path as a
                                                      -- bounded list. Keep that action out of every descent.
                                                      [] ->
                                                        if tag < 128
                                                          then case ns of
                                                            NodeStore _ _ _ _ (NodeMeta _ _ _ _ nullSmall _ _ _ _) ->
                                                              stBind
                                                                (readSTArray nullSmall tag)
                                                                ( \found ->
                                                                    if found >= 0
                                                                      then planLoopST pl ss ns 2 found dummyValue following stack nextWork atoms
                                                                      else planLoopST pl ss ns 0 0 dummyValue (EncodeClose tag 0 following) stack nextWork atoms
                                                                )
                                                          else planLoopST pl ss ns 0 0 dummyValue (EncodeClose tag 0 following) stack nextWork atoms
                                                      [a] ->
                                                        planLoopST pl ss ns 1 childDepth a (EncodeClose tag 1 following) stack nextWork atoms
                                                      [a, b] ->
                                                        planLoopST pl ss ns 1 childDepth a (EncodeRight childDepth tag b following) stack nextWork atoms
                                                      _ : _ : _ : more ->
                                                        if cap == 2
                                                          then stReturn (PlanErr "binary list count limit exceeded")
                                                          else case boundedLengthAt cap 3 more of
                                                            Left message -> stReturn (PlanErr message)
                                                            Right arity ->
                                                              planLoopST pl ss ns 0 0 dummyValue (EncodeValues childDepth children (EncodeClose tag arity following)) stack nextWork atoms
                                     in if atomCandidateTag tag atoms
                                          then case ns of
                                            NodeStore count edges _ _ _ -> case tryAtomDecision pl depthOrId tag children tasks count edges nextWork atoms of
                                              AtomFail message -> stReturn (PlanErr message)
                                              AtomReuse idx reusedWork nextAtoms ->
                                                planLoopST pl ss ns 2 idx dummyValue tasks stack reusedWork nextAtoms
                                              AtomDescend following -> descend following
                                          else descend tasks
                              VText text ->
                                stBind
                                  (internTextST pl text nextWork ss ns)
                                  ( \step -> case step of
                                      TextStep idx textWork ss1 ns1 ->
                                        if idx < 0
                                          then stReturn (PlanErr (planErrorText idx))
                                          else planLoopST pl ss1 ns1 2 idx dummyValue tasks stack textWork atoms
                                  )
                              VInt valueInt ->
                                stBind
                                  (internIntST pl valueInt ns)
                                  ( \step -> case step of
                                      NodeStep idx ns1 ->
                                        if idx < 0
                                          then stReturn (PlanErr (planErrorText idx))
                                          else planLoopST pl ss ns1 2 idx dummyValue tasks stack nextWork atoms
                                  )
                              VBits bits ->
                                stBind
                                  (internBitsST pl bits ns)
                                  ( \step -> case step of
                                      NodeStep idx ns1 ->
                                        if idx < 0
                                          then stReturn (PlanErr (planErrorText idx))
                                          else planLoopST pl ss ns1 2 idx dummyValue tasks stack nextWork atoms
                                  )
    )

zigzag :: Int -> Int
zigzag value = xorInt (shiftLInt value 1) (shiftRInt value 63)

unzigzag :: Int -> Int
unzigzag bits = xorInt (unsignedShiftRInt bits 1) (0 - andInt bits 1)

varBytes :: Int -> Int
varBytes bits = if unsignedLtInt bits 128 then 1 else 1 + varBytes (unsignedShiftRInt bits 7)

referenceWidth :: Int -> Int
referenceWidth count = if count <= 1 then 1 else 64 - countLeadingZerosInt (count - 1)

bytesForBits :: Int -> Int
bytesForBits bits = (bits + 7) / 8

symbolSize :: Symbol -> Int
symbolSize (Symbol _ size) = varBytes size + size

nodeBits :: Int -> Int -> Entry -> Int
nodeBits nodeWidth symbolWidth entry =
  2 + case entry of
    EInt value -> 8 * varBytes (zigzag value)
    EBits _ -> 64
    EText _ -> symbolWidth
    ENode tag children ->
      let count = length children
       in 8 * (varBytes tag + varBytes count) + count * nodeWidth

-- All measurement intermediates are <= 2^40 under validLimits. The final
-- allocation is checked against maxBytes before newByteArray is called.
data Layout = Layout Int Int Int Int Int Int Int Int Int Int Int Int

layout :: Limits -> Tables -> Either String Layout
layout limits (Tables symbols nodes roots symbolCount nodeCount rootCount edges) =
  let nodeWidth = referenceWidth nodeCount
      symbolWidth = referenceWidth symbolCount
      symbolLength = foldlStrict (\total symbol -> total + symbolSize symbol) 0 symbols
      nodeLength = bytesForBits (foldlStrict (\total entry -> total + nodeBits nodeWidth symbolWidth entry) 0 nodes)
      rootLength = bytesForBits (rootCount * nodeWidth)
      nodeOffset = 80 + symbolLength
      rootOffset = nodeOffset + nodeLength
      total = rootOffset + rootLength
   in if total > maxBytes limits
        then Left "binary file byte limit exceeded"
        else
          Right
            ( Layout
                total
                symbolCount
                symbolLength
                nodeCount
                nodeOffset
                nodeLength
                edges
                rootCount
                rootOffset
                rootLength
                nodeWidth
                symbolWidth
            )

-- The writer owns its zero-filled buffer exclusively. Bits are little-endian
-- within bytes; no intermediate list of output bytes or textual envelope.
putBits :: ByteArray -> Int -> Int -> Int -> IO Int
putBits bytes position width bits =
  if width == 0
    then ioReturn position
    else do
      let offset = position % 8
          take = min width (8 - offset)
          mask = shiftLInt 1 take - 1
          piece = shiftLInt (andInt bits mask) offset
          byteIndex = position / 8
      if take == 8
        then writeByteArray bytes byteIndex piece
        else do
          previous <- readByteArray bytes byteIndex
          writeByteArray bytes byteIndex (orInt previous piece)
      putBits bytes (position + take) (width - take) (unsignedShiftRInt bits take)

putVar :: ByteArray -> Int -> Int -> IO Int
putVar bytes position bits = do
  let final = unsignedLtInt bits 128; byte = orInt (andInt bits 127) (if final then 0 else 128)
  next <- putBits bytes position 8 byte
  if final then ioReturn next else putVar bytes next (unsignedShiftRInt bits 7)

putScalar :: ByteArray -> Int -> Int -> IO Int
putScalar bytes position code =
  if code < 128
    then putBits bytes position 8 code
    else
      if code < 2048
        then do
          next <- putBits bytes position 8 (orInt 192 (unsignedShiftRInt code 6))
          putBits bytes next 8 (orInt 128 (andInt code 63))
        else
          if code < 65536
            then do
              next <- putBits bytes position 8 (orInt 224 (unsignedShiftRInt code 12))
              more <- putBits bytes next 8 (orInt 128 (andInt (unsignedShiftRInt code 6) 63))
              putBits bytes more 8 (orInt 128 (andInt code 63))
            else do
              next <- putBits bytes position 8 (orInt 240 (unsignedShiftRInt code 18))
              more <- putBits bytes next 8 (orInt 128 (andInt (unsignedShiftRInt code 12) 63))
              last <- putBits bytes more 8 (orInt 128 (andInt (unsignedShiftRInt code 6) 63))
              putBits bytes last 8 (orInt 128 (andInt code 63))

putText :: ByteArray -> Int -> String -> Int -> IO Int
putText bytes position text index =
  if position >= 0 && position % 8 == 0
    then putAlignedText bytes (position / 8) text index
    else
      if index == stringLength text
        then ioReturn position
        else do
          next <- putScalar bytes position (stringCodeAt text index)
          putText bytes next text (index + 1)

putAlignedText bytes byteIndex text index =
  if index == stringLength text
    then ioReturn (byteIndex * 8)
    else
      let code = stringCodeAt text index
       in if code < 128
            then do
              writeByteArray bytes byteIndex code
              putAlignedText bytes (byteIndex + 1) text (index + 1)
            else do
              next <- putScalar bytes (byteIndex * 8) code
              putAlignedText bytes (next / 8) text (index + 1)

putSymbols :: ByteArray -> Int -> [Symbol] -> IO Int
putSymbols bytes position symbols = case symbols of
  [] -> ioReturn position
  Symbol text size : rest -> do
    next <- putVar bytes position size
    more <- putText bytes next text 0
    putSymbols bytes more rest

putReferences :: ByteArray -> Int -> Int -> [Int] -> IO Int
putReferences bytes position width references = case references of
  [] -> ioReturn position
  index : rest -> do
    next <- putBits bytes position width index
    putReferences bytes next width rest

putEntry :: ByteArray -> Int -> Int -> Int -> Entry -> IO Int
putEntry bytes position nodeWidth symbolWidth entry = do
  next <- putBits bytes position 2 (entryKind entry)
  case entry of
    EInt value -> putVar bytes next (zigzag value)
    EBits bits -> putBits bytes next 64 bits
    EText index -> putBits bytes next symbolWidth index
    ENode tag children -> do
      more <- putVar bytes next tag
      last <- putVar bytes more (length children)
      putReferences bytes last nodeWidth children

putEntries :: ByteArray -> Int -> Int -> Int -> [Entry] -> IO Int
putEntries bytes position nodeWidth symbolWidth entries = case entries of
  [] -> ioReturn position
  entry : rest -> do
    next <- putEntry bytes position nodeWidth symbolWidth entry
    putEntries bytes next nodeWidth symbolWidth rest

putWords :: ByteArray -> Int -> [Int] -> IO Int
putWords bytes position words = case words of
  [] -> ioReturn position
  word : rest -> do
    next <- putBits bytes position 32 word
    putWords bytes next rest

putHeader :: ByteArray -> Int -> Layout -> IO Int
putHeader
  bytes
  schema
  ( Layout
      total
      symbols
      symbolLength
      nodes
      nodeOffset
      nodeLength
      edges
      roots
      rootOffset
      rootLength
      nodeWidth
      symbolWidth
    ) = do
    next <- putText bytes 0 magic 0
    putWords bytes next [1, 0, schema, 80, total, symbols, 80, symbolLength, nodes, nodeOffset, nodeLength, edges, roots, rootOffset, rootLength, nodeWidth, symbolWidth, 0]

-- CRC32/ISO-HDLC. This detects corruption only; it is not a signature,
-- MAC or content-addressing substitute. Header checksum bytes 76..79 are
-- treated as zero, binding every other header byte and every payload byte.
crcNibble :: Int -> Int
crcNibble value = case andInt value 15 of
  0 -> 0
  1 -> 498536548
  2 -> 997073096
  3 -> 651767980
  4 -> 1994146192
  5 -> 1802195444
  6 -> 1303535960
  7 -> 1342533948
  8 -> 3988292384
  9 -> 4027552580
  10 -> 3604390888
  11 -> 3412177804
  12 -> 2607071920
  13 -> 2262029012
  14 -> 2685067896
  _ -> 3183342108

crcByte :: Int -> Int -> Int
crcByte previous byte =
  let start = xorInt previous byte
      first = xorInt (unsignedShiftRInt start 4) (crcNibble start)
   in xorInt (unsignedShiftRInt first 4) (crcNibble first)

checksum :: ByteArray -> Int -> IO Int
checksum bytes size =
  if size >= 16384
    then checksumFour bytes size
    else
      if size < 1024
        then checksumAt bytes size 0 4294967295
        else do
          table <- newIntArray 256 0
          buildCRCTable table 0
          checksumBytes table bytes size 0 4294967295

-- Four reflected CRC tables advance four bytes at once. Each table is
-- derived from the existing byte recurrence, and the wire checksum field
-- remains logically zero. Small buffers keep their cheaper one-table path.
checksumFour bytes size = do
  table <- newIntArray 1024 0
  buildCRCFour table 0
  crc <- crcFourRange table bytes size 0 4294967295
  ioReturn (xorInt crc 4294967295)

buildCRCFour table index =
  if index == 256
    then ioReturn ()
    else do
      let a = crcByte 0 index; b = crcByte a 0; c = crcByte b 0; d = crcByte c 0
      writeIntArray table index a
      writeIntArray table (256 + index) b
      writeIntArray table (512 + index) c
      writeIntArray table (768 + index) d
      buildCRCFour table (index + 1)

crcFourWord bytes position =
  if position == 76
    then ioReturn 0
    else do
      a <- readByteArray bytes position
      b <- readByteArray bytes (position + 1)
      c <- readByteArray bytes (position + 2)
      d <- readByteArray bytes (position + 3)
      ioReturn (orInt a (orInt (shiftLInt b 8) (orInt (shiftLInt c 16) (shiftLInt d 24))))

crcFourRange table bytes size position crc =
  if size - position < 4
    then crcRange table bytes size position crc
    else do
      word <- crcFourWord bytes position
      let value = xorInt crc word
      a <- readIntArray table (768 + andInt value 255)
      b <- readIntArray table (512 + andInt (unsignedShiftRInt value 8) 255)
      c <- readIntArray table (256 + andInt (unsignedShiftRInt value 16) 255)
      d <- readIntArray table (unsignedShiftRInt value 24)
      let next = xorInt a (xorInt b (xorInt c d))
      seq next (crcFourRange table bytes size (position + 4) next)

-- CRC is linear over XOR. The one-byte remainder is crcByte 0 index,
-- while every higher input bit shifts down by eight positions.
buildCRCTable table index =
  if index == 256
    then ioReturn ()
    else do
      writeIntArray table index (crcByte 0 index)
      buildCRCTable table (index + 1)

advanceCRC :: IntArray -> Int -> Int -> IO Int
advanceCRC table crc byte = do
  remainder <- readIntArray table (andInt (xorInt crc byte) 255)
  ioReturn (xorInt (unsignedShiftRInt crc 8) remainder)

checksumBytes table bytes size position crc = do
  rest <- crcRange table bytes size position crc
  ioReturn (xorInt rest 4294967295)

crcRange :: IntArray -> ByteArray -> Int -> Int -> Int -> IO Int
crcRange table bytes end position crc =
  if position == end
    then ioReturn crc
    else do
      byte <- if position >= 76 && position < 80 then ioReturn 0 else readByteArray bytes position
      next <- advanceCRC table crc byte
      seq next (crcRange table bytes end (position + 1) next)

checksumAt :: ByteArray -> Int -> Int -> Int -> IO Int
checksumAt bytes size position crc =
  if position == size
    then ioReturn (xorInt crc 4294967295)
    else do
      byte <- if position >= 76 && position < 80 then ioReturn 0 else readByteArray bytes position
      let next = crcByte crc byte
      seq next (checksumAt bytes size (position + 1) next)

encode :: Limits -> Int -> [Value] -> IO (Either String ByteArray)
encode = encodeUsing NoAtomIds

encodeAtoms shapes = encodeUsing (emptyAtomIds shapes)

encodeUsing initial limits schema roots =
  catchIOError
    (encodeCheckedWith initial limits schema roots)
    (\error -> ioReturn (Left ("binary encode IO failure: " ++ textFromChars (ioeGetErrorString error))))

encodeRootBounded :: Limits -> Int -> Int -> [Value] -> IO (Either String ByteArray)
encodeRootBounded = encodeRootsUsing (\root -> root) NoAtomIds

encodeRootsWithAtoms shapes = encodeMappedRootsWithAtoms (\root -> root) shapes

-- Count the source rows before touching any root. Project a row only while
-- planning it, so retaining the input spine does not retain every wire tree.
encodeMappedRootsWithAtoms :: forall a. (a -> Value) -> AtomShapes -> Limits -> Int -> Int -> [a] -> IO (Either String ByteArray)
encodeMappedRootsWithAtoms project shapes = encodeRootsUsing project (emptyAtomIds shapes)

encodeRootsUsing project initial limits aggregate schema roots =
  catchIOError
    (encodeRootCheckedWith project initial limits aggregate schema roots)
    (\error -> ioReturn (Left ("binary encode IO failure: " ++ textFromChars (ioeGetErrorString error))))

encodeRootBoundedChecked :: Limits -> Int -> Int -> [Value] -> IO (Either String ByteArray)
encodeRootBoundedChecked = encodeRootCheckedWith (\root -> root) NoAtomIds

data FlatPlan
  = FlatPlan Layout [SymSlot] [FlatEntry] [Int]

materializeSymSlotsST :: forall s. Int -> STArray s SymSlot -> [SymSlot] -> ST s [SymSlot]
materializeSymSlotsST i arr acc =
  if i < 0
    then stReturn acc
    else
      stBind
        (readSTArray arr i)
        ( \slot ->
            case StrictInt (i - 1) of
              StrictInt nextI -> materializeSymSlotsST nextI arr (slot : acc)
        )

materializeFlatEntriesST :: forall s. Int -> STArray s FlatEntry -> [FlatEntry] -> ST s [FlatEntry]
materializeFlatEntriesST i arr acc =
  if i < 0
    then stReturn acc
    else
      stBind
        (readSTArray arr i)
        ( \entry ->
            case StrictInt (i - 1) of
              StrictInt nextI -> materializeFlatEntriesST nextI arr (entry : acc)
        )

freezePlanST :: forall s. Limits -> Int -> PlanLoopRes s -> ST s (Either String (FlatPlan, Int))
freezePlanST limits rootCount planned = case planned of
  PlanErr message -> stReturn (Left message)
  PlanOk revRoots remaining _ (SymStore symCount _ symWire _ textNodes (SymMeta _ symVals _ _ _ _)) (NodeStore nodeCount edges fixedBits _ (NodeMeta _ nodeVals _ _ _ _ _ fInt _)) ->
    stBind
      (if fInt >= 0 then readSTArray nodeVals fInt else stReturn dummyFlatEntry)
      ( \defEntry ->
          let deferred =
                if fInt >= 0
                  then case defEntry of
                    FInt v0 -> DeferredInt v0
                    _ -> NoDeferredInt
                  else NoDeferredInt
           in case layoutCounts limits symCount nodeCount rootCount edges symWire textNodes fixedBits deferred of
                Left message -> stReturn (Left message)
                Right geometry ->
                  stBind
                    (materializeSymSlotsST (symCount - 1) symVals [])
                    ( \syms ->
                        stBind
                          (materializeFlatEntriesST (nodeCount - 1) nodeVals [])
                          (\entries -> stReturn (Right (FlatPlan geometry syms entries (reverse revRoots), remaining)))
                    )
      )

planFrozenWith :: AtomIds -> Limits -> Int -> [Value] -> Either String FlatPlan
planFrozenWith initial limits rootCount roots =
  let pl = packPlanLimits limits
   in case runST
        ( stBind
            (newPlanStoresForRootsST limits rootCount)
            ( \initS -> case initS of
                InitStores ss ns ->
                  stBind
                    (planLoopST pl ss ns 0 0 dummyValue (EncodeValues 1 roots EncodeDone) [] 0 initial)
                    (\planned -> freezePlanST limits rootCount planned)
            )
        ) of
        Left message -> Left message
        Right (frozen, _) -> Right frozen

planFrozenRootsWith :: forall a. (a -> Value) -> AtomIds -> Limits -> Int -> Int -> [a] -> Either String (FlatPlan, Int)
planFrozenRootsWith project initial limits aggregate rootCount roots =
  let pl = packPlanLimits limits
   in runST
        ( stBind
            (newPlanStoresForRootsST limits rootCount)
            ( \initS -> case initS of
                InitStores ss ns ->
                  stBind
                    (planRootsST project pl aggregate roots [] initial ss ns)
                    (\planned -> freezePlanST limits rootCount planned)
            )
        )

encodeRootCheckedWith project initial limits aggregate schema roots =
  if schema < 0 || schema > 2147483647
    then ioReturn (Left "binary schema ID out of range")
    else
      if not (validLimits limits)
        then ioReturn (Left "invalid binary codec limits")
        else
          if not (validRootBudget aggregate)
            then ioReturn (Left "invalid binary root-work budget")
            else case boundedLength (min (maxEdges limits) aggregate) roots of
              Left message -> ioReturn (Left message)
              Right rootCount ->
                if rootCount == 0
                  then case layoutCounts limits 0 0 0 0 0 0 0 NoDeferredInt of
                    Left message -> ioReturn (Left message)
                    Right geometry -> encodeTablesOwned schema geometry (Tables [] [] [] 0 0 0 0)
                  else case planFrozenRootsWith project initial limits aggregate rootCount roots of
                    Left message -> ioReturn (Left message)
                    Right (frozen, _) -> encodeFrozenPlanIO schema frozen

encodeRootBoundedWithWork :: Limits -> Int -> Int -> [Value] -> IO (Either String (ByteArray, Int))
encodeRootBoundedWithWork limits aggregate schema roots =
  if schema < 0 || schema > 2147483647
    then ioReturn (Left "binary schema ID out of range")
    else
      if not (validLimits limits)
        then ioReturn (Left "invalid binary codec limits")
        else
          if not (validRootBudget aggregate)
            then ioReturn (Left "invalid binary root-work budget")
            else case boundedLength (min (maxEdges limits) aggregate) roots of
              Left message -> ioReturn (Left message)
              Right rootCount ->
                if rootCount == 0
                  then case layoutCounts limits 0 0 0 0 0 0 0 NoDeferredInt of
                    Left message -> ioReturn (Left message)
                    Right geometry -> do
                      encoded <- encodeTablesOwned schema geometry (Tables [] [] [] 0 0 0 0)
                      ioReturn (mapEither (\bytes -> (bytes, 0)) encoded)
                  else case planFrozenRootsWith (\root -> root) NoAtomIds limits aggregate rootCount roots of
                    Left message -> ioReturn (Left message)
                    Right (frozen, remaining) ->
                      let used = aggregate - remaining
                       in seq
                            used
                            ( do
                                encoded <- encodeFrozenPlanIO schema frozen
                                ioReturn (mapEither (\bytes -> (bytes, used)) encoded)
                            )

encodeChecked :: Limits -> Int -> [Value] -> IO (Either String ByteArray)
encodeChecked = encodeCheckedWith NoAtomIds

encodeCheckedWith initial limits schema roots =
  if schema < 0 || schema > 2147483647
    then ioReturn (Left "binary schema ID out of range")
    else
      if not (validLimits limits)
        then ioReturn (Left "invalid binary codec limits")
        else case boundedLength (min (maxEdges limits) (maxExpandedWork limits)) roots of
          Left message -> ioReturn (Left message)
          Right rootCount ->
            if rootCount == 0
              then case layoutCounts limits 0 0 0 0 0 0 0 NoDeferredInt of
                Left message -> ioReturn (Left message)
                Right geometry -> encodeTablesOwned schema geometry (Tables [] [] [] 0 0 0 0)
              else case planFrozenWith initial limits rootCount roots of
                Left message -> ioReturn (Left message)
                Right frozen -> encodeFrozenPlanIO schema frozen

writeWord32LE :: ByteArray -> Int -> Int -> IO ()
writeWord32LE bytes offset word = do
  writeByteArray bytes offset (andInt word 255)
  writeByteArray bytes (offset + 1) (andInt (unsignedShiftRInt word 8) 255)
  writeByteArray bytes (offset + 2) (andInt (unsignedShiftRInt word 16) 255)
  writeByteArray bytes (offset + 3) (andInt (unsignedShiftRInt word 24) 255)

putHeaderOwnedIO :: ByteArray -> Int -> Layout -> IO ()
putHeaderOwnedIO
  bytes
  schema
  ( Layout
      total
      symbols
      symbolLength
      nodes
      nodeOffset
      nodeLength
      edges
      roots
      rootOffset
      rootLength
      nodeWidth
      symbolWidth
    ) = do
    writeByteArray bytes 0 77
    writeByteArray bytes 1 76
    writeByteArray bytes 2 70
    writeByteArray bytes 3 66
    writeByteArray bytes 4 73
    writeByteArray bytes 5 78
    writeByteArray bytes 6 13
    writeByteArray bytes 7 10
    writeWord32LE bytes 8 1
    writeWord32LE bytes 12 0
    writeWord32LE bytes 16 schema
    writeWord32LE bytes 20 80
    writeWord32LE bytes 24 total
    writeWord32LE bytes 28 symbols
    writeWord32LE bytes 32 80
    writeWord32LE bytes 36 symbolLength
    writeWord32LE bytes 40 nodes
    writeWord32LE bytes 44 nodeOffset
    writeWord32LE bytes 48 nodeLength
    writeWord32LE bytes 52 edges
    writeWord32LE bytes 56 roots
    writeWord32LE bytes 60 rootOffset
    writeWord32LE bytes 64 rootLength
    writeWord32LE bytes 68 nodeWidth
    writeWord32LE bytes 72 symbolWidth
    writeWord32LE bytes 76 0

putAsciiTailIO :: ByteArray -> Int -> String -> Int -> Int -> IO Int
putAsciiTailIO bytes bytePos text i len =
  if i == len
    then ioReturn bytePos
    else do
      writeByteArray bytes bytePos (stringCodeAt text i)
      case Strict2 (bytePos + 1) (i + 1) of
        Strict2 nextPos nextI -> putAsciiTailIO bytes nextPos text nextI len

putAsciiText4IO :: ByteArray -> Int -> String -> Int -> Int -> IO Int
putAsciiText4IO bytes bytePos text i len =
  if len - i < 4
    then putAsciiTailIO bytes bytePos text i len
    else do
      writeByteArray bytes bytePos (stringCodeAt text i)
      writeByteArray bytes (bytePos + 1) (stringCodeAt text (i + 1))
      writeByteArray bytes (bytePos + 2) (stringCodeAt text (i + 2))
      writeByteArray bytes (bytePos + 3) (stringCodeAt text (i + 3))
      case Strict2 (bytePos + 4) (i + 4) of
        Strict2 nextPos nextI -> putAsciiText4IO bytes nextPos text nextI len

symSlotChunks :: [SymSlot] -> [String] -> [String]
symSlotChunks symbols tailChunks =
  symSlotChunksRev (reverse symbols) tailChunks

symSlotChunksRev :: [SymSlot] -> [String] -> [String]
symSlotChunksRev revSymbols acc = case revSymbols of
  [] -> acc
  SymSlot text size _ _ : rest ->
    symSlotChunksRev rest (zeroSmall (varBytes size) : text : acc)

putOwnedSymSlotSizes :: ByteArray -> Int -> [SymSlot] -> IO Int
putOwnedSymSlotSizes bytes bytePos symbols = case symbols of
  [] -> ioReturn bytePos
  SymSlot _ size _ _ : rest -> do
    st <- writeVarIO bytes bytePos 0 0 size
    case StrictInt (writerIndex st + size) of
      StrictInt nextByte -> putOwnedSymSlotSizes bytes nextByte rest

putFlatSymbolsIO :: ByteArray -> Int -> [SymSlot] -> IO Int
putFlatSymbolsIO bytes bytePos symbols = case symbols of
  [] -> ioReturn bytePos
  SymSlot text size _ _ : rest -> do
    st <- writeVarIO bytes bytePos 0 0 size
    let startPos = writerIndex st
    nextPos <-
      if stringLength text == size
        then putAsciiText4IO bytes startPos text 0 size
        else do
          bitsEnd <- putOwnedText bytes startPos text 0
          ioReturn (unsignedShiftRInt bitsEnd 3)
    case StrictInt nextPos of
      StrictInt pos' -> putFlatSymbolsIO bytes pos' rest

writeFlatNodeHeaderIO :: ByteArray -> Int -> Int -> Int -> Int -> Int -> IO Int
writeFlatNodeHeaderIO bytes tag arity index used pending =
  if unsignedLtInt tag 16384 && arity < 128
    then
      let single = tag < 128
          arityShift = if single then 10 else 18
          encoded =
            if single
              then tag
              else orInt (orInt (andInt tag 127) 128) (shiftLInt (unsignedShiftRInt tag 7) 8)
          header = orInt 3 (orInt (shiftLInt encoded 2) (shiftLInt arity arityShift))
       in seq header (writeBitsIO bytes index used pending (arityShift + 8) header)
    else do
      st1 <- writeBitsIO bytes index used pending 2 3
      st2 <- writeVarIO bytes (writerIndex st1) (writerUsed st1) (writerPending st1) tag
      writeVarIO bytes (writerIndex st2) (writerUsed st2) (writerPending st2) arity

writeFlatEntryIO :: ByteArray -> Int -> Int -> FlatEntry -> Int -> Int -> Int -> IO Int
writeFlatEntryIO bytes nodeWidth symbolWidth entry index used pending =
  let field width value = writeBitsIO bytes index used pending width value
      var2 x = orInt (orInt (andInt x 127) 128) (shiftLInt (unsignedShiftRInt x 7) 8)
      node tag arity = orInt 3 (orInt (shiftLInt tag 2) (shiftLInt arity 10))
   in case entry of
        FNode0 tag ->
          if unsignedLtInt tag 128
            then field 18 (node tag 0)
            else writeFlatNodeHeaderIO bytes tag 0 index used pending
        FNode1 tag a ->
          if unsignedLtInt tag 128 && nodeWidth <= 38
            then field (18 + nodeWidth) (orInt (node tag 1) (shiftLInt a 18))
            else do
              st1 <- writeFlatNodeHeaderIO bytes tag 1 index used pending
              writeBitsIO bytes (writerIndex st1) (writerUsed st1) (writerPending st1) nodeWidth a
        FNode2 tag a b ->
          if unsignedLtInt tag 128 && nodeWidth <= 19
            then
              let mask = shiftLInt 1 nodeWidth - 1
                  refs = orInt (andInt a mask) (shiftLInt b nodeWidth)
               in field (18 + nodeWidth + nodeWidth) (orInt (node tag 2) (shiftLInt refs 18))
            else do
              st1 <- writeFlatNodeHeaderIO bytes tag 2 index used pending
              st2 <- writeBitsIO bytes (writerIndex st1) (writerUsed st1) (writerPending st1) nodeWidth a
              writeBitsIO bytes (writerIndex st2) (writerUsed st2) (writerPending st2) nodeWidth b
        FNode3 tag a b c ->
          if unsignedLtInt tag 128 && nodeWidth <= 12
            then
              let mask = shiftLInt 1 nodeWidth - 1
                  refs =
                    orInt
                      (andInt a mask)
                      (orInt (shiftLInt (andInt b mask) nodeWidth) (shiftLInt c (nodeWidth + nodeWidth)))
               in field (18 + nodeWidth + nodeWidth + nodeWidth) (orInt (node tag 3) (shiftLInt refs 18))
            else
              if unsignedLtInt tag 128 && nodeWidth <= 19
                then
                  let mask = shiftLInt 1 nodeWidth - 1
                      refs = orInt (andInt a mask) (shiftLInt b nodeWidth)
                   in do
                        st1 <- field (18 + nodeWidth + nodeWidth) (orInt (node tag 3) (shiftLInt refs 18))
                        writeBitsIO bytes (writerIndex st1) (writerUsed st1) (writerPending st1) nodeWidth c
                else do
                  st1 <- writeFlatNodeHeaderIO bytes tag 3 index used pending
                  st2 <- writeBitsIO bytes (writerIndex st1) (writerUsed st1) (writerPending st1) nodeWidth a
                  st3 <- writeBitsIO bytes (writerIndex st2) (writerUsed st2) (writerPending st2) nodeWidth b
                  writeBitsIO bytes (writerIndex st3) (writerUsed st3) (writerPending st3) nodeWidth c
        FNodeN tag arity children -> do
          st1 <- writeFlatNodeHeaderIO bytes tag arity index used pending
          packedRefs bytes nodeWidth children st1
        FInt value ->
          let x = zigzag value
           in if unsignedLtInt x 128
                then field 10 (shiftLInt x 2)
                else
                  if unsignedLtInt x 16384
                    then field 18 (shiftLInt (var2 x) 2)
                    else do
                      st1 <- field 2 0
                      writeVarIO bytes (writerIndex st1) (writerUsed st1) (writerPending st1) x
        FText symbol -> field (2 + symbolWidth) (orInt 2 (shiftLInt symbol 2))
        FBits bits -> do
          st1 <- field 2 1
          writeBitsIO bytes (writerIndex st1) (writerUsed st1) (writerPending st1) 64 bits

packedFlatEntriesIO :: ByteArray -> Int -> Int -> [FlatEntry] -> Int -> IO Int
packedFlatEntriesIO bytes nodeWidth symbolWidth entries st = case entries of
  [] -> ioReturn st
  entry : rest -> do
    nextSt <- writeFlatEntryIO bytes nodeWidth symbolWidth entry (writerIndex st) (writerUsed st) (writerPending st)
    case StrictInt nextSt of
      StrictInt st' -> packedFlatEntriesIO bytes nodeWidth symbolWidth rest st'

encodeFrozenPlanIO :: Int -> FlatPlan -> IO (Either String ByteArray)
encodeFrozenPlanIO schema (FlatPlan geometry@(Layout total _ _ _ nodeOffset _ _ _ rootOffset _ nodeWidth symbolWidth) syms entries roots) = do
  let bulk = total <= 4194304
  bytes <-
    if bulk
      then
        byteArrayFromString
          ( concatStringList
              (zero80 : symSlotChunks syms (zeroChunks (total - nodeOffset)))
          )
      else newByteArray total 0
  putHeaderOwnedIO bytes schema geometry
  symbolEndByte <-
    if bulk
      then putOwnedSymSlotSizes bytes 80 syms
      else putFlatSymbolsIO bytes 80 syms
  nodeSt <- packedFlatEntriesIO bytes nodeWidth symbolWidth entries (packWriterState nodeOffset 0 0)
  nodeEnd <- writeFinishIO bytes nodeSt
  rootSt <- packedRefs bytes nodeWidth roots (packWriterState rootOffset 0 0)
  rootEnd <- writeFinishIO bytes rootSt
  if symbolEndByte
    /= nodeOffset
    || bytesForBits nodeEnd
    /= rootOffset
    || bytesForBits rootEnd
    /= total
    then ioReturn (Left "binary encoder internal measured-size mismatch")
    else do
      crc <- if total >= 80 then byteArrayCRC32 bytes 76 4 else checksum bytes total
      writeWord32LE bytes 76 crc
      ioReturn (Right bytes)

-- The owned encoder retains a partially filled byte across fields without
-- CPS closures or IO tuples by packing (byteIndex, usedBits, pendingByte)
-- into a single nonnegative Int: (index << 11) | (used << 8) | pending.
-- This keeps every hot write loop strictly inside Core.isDirectIOPrimitive
-- (writeByteArray / ioReturn / ioBind) on both GHC and native MLF.
-- Thin CPS wrappers packedBits/packedByte/packedVar/packedEntry/packedFinish
-- delegate directly to the flat Direct-IO writers for test compatibility.
packedBits ::
  forall a.
  ByteArray ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  (Int -> Int -> Int -> IO a) ->
  IO a
packedBits bytes index used pending width bits next = do
  st <- writeBitsIO bytes index used pending width bits
  next (writerIndex st) (writerUsed st) (writerPending st)

packedByte ::
  forall a.
  ByteArray ->
  Int ->
  Int ->
  Int ->
  Int ->
  (Int -> Int -> Int -> IO a) ->
  IO a
packedByte bytes index used pending bits next = do
  st <- writeByteIO bytes index used pending bits
  next (writerIndex st) (writerUsed st) (writerPending st)

packedVar ::
  forall a.
  ByteArray ->
  Int ->
  Int ->
  Int ->
  Int ->
  (Int -> Int -> Int -> IO a) ->
  IO a
packedVar bytes index used pending bits next = do
  st <- writeVarIO bytes index used pending bits
  next (writerIndex st) (writerUsed st) (writerPending st)

packWriterState :: Int -> Int -> Int -> Int
packWriterState index used pending =
  orInt (shiftLInt index 11) (orInt (shiftLInt used 8) pending)

writerIndex :: Int -> Int
writerIndex st = unsignedShiftRInt st 11

writerUsed :: Int -> Int
writerUsed st = andInt (unsignedShiftRInt st 8) 7

writerPending :: Int -> Int
writerPending st = andInt st 255

writeFieldIO :: ByteArray -> Int -> Int -> Int -> IO Int
writeFieldIO bytes index width bits =
  if width >= 16
    then do
      writeByteArray bytes index (andInt bits 255)
      writeByteArray bytes (index + 1) (andInt (unsignedShiftRInt bits 8) 255)
      case Strict2 (index + 2) (width - 16) of
        Strict2 nextIdx nextW ->
          case StrictInt (unsignedShiftRInt bits 16) of
            StrictInt rest -> writeFieldIO bytes nextIdx nextW rest
    else
      if width < 8
        then case StrictInt (packWriterState index width bits) of
          StrictInt st -> ioReturn st
        else do
          writeByteArray bytes index (andInt bits 255)
          case StrictInt (packWriterState (index + 1) (width - 8) (unsignedShiftRInt bits 8)) of
            StrictInt st -> ioReturn st

writeBitsIO :: ByteArray -> Int -> Int -> Int -> Int -> Int -> IO Int
writeBitsIO bytes index used pending width bits =
  if width == 0
    then case StrictInt (packWriterState index used pending) of
      StrictInt st -> ioReturn st
    else
      if width <= 56
        then
          let mask = shiftLInt 1 width - 1
           in case Strict2 (orInt pending (shiftLInt (andInt bits mask) used)) (used + width) of
                Strict2 field totalWidth -> writeFieldIO bytes index totalWidth field
        else
          let room = 8 - used
              amount = min room width
              mask = shiftLInt 1 amount - 1
           in case StrictInt (orInt pending (shiftLInt (andInt bits mask) used)) of
                StrictInt byte ->
                  if width < room
                    then case StrictInt (packWriterState index (used + width) byte) of
                      StrictInt st -> ioReturn st
                    else do
                      writeByteArray bytes index byte
                      case Strict2 (index + 1) (width - room) of
                        Strict2 nextIdx nextW ->
                          case StrictInt (unsignedShiftRInt bits room) of
                            StrictInt nextBits -> writeBitsIO bytes nextIdx 0 0 nextW nextBits

writeByteIO :: ByteArray -> Int -> Int -> Int -> Int -> IO Int
writeByteIO bytes index used pending bits =
  case Strict2
    (andInt (orInt pending (shiftLInt bits used)) 255)
    (packWriterState (index + 1) used (unsignedShiftRInt bits (8 - used))) of
    Strict2 byte st -> do
      writeByteArray bytes index byte
      ioReturn st

writeVarIO :: ByteArray -> Int -> Int -> Int -> Int -> IO Int
writeVarIO bytes index used pending bits =
  if unsignedLtInt bits 128
    then writeByteIO bytes index used pending bits
    else do
      st <- writeByteIO bytes index used pending (orInt (andInt bits 127) 128)
      case StrictInt (unsignedShiftRInt bits 7) of
        StrictInt rest -> writeVarIO bytes (writerIndex st) (writerUsed st) (writerPending st) rest

writeFinishIO :: ByteArray -> Int -> IO Int
writeFinishIO bytes st =
  case Strict2 (writerIndex st) (writerUsed st) of
    Strict2 index used ->
      case StrictInt (writerPending st) of
        StrictInt pending -> do
          if used == 0 then ioReturn () else writeByteArray bytes index pending
          ioReturn (index * 8 + used)

packedRefs :: ByteArray -> Int -> [Int] -> Int -> IO Int
packedRefs bytes width references st = case references of
  [] -> ioReturn st
  first : more -> case more of
    [] -> writeBitsIO bytes (writerIndex st) (writerUsed st) (writerPending st) width first
    second : rest ->
      if width > 0 && width <= 28
        then
          let low = andInt first (shiftLInt 1 width - 1)
           in case StrictInt (orInt low (shiftLInt second width)) of
                StrictInt pair -> do
                  nextSt <- writeBitsIO bytes (writerIndex st) (writerUsed st) (writerPending st) (width + width) pair
                  packedRefs bytes width rest nextSt
        else do
          nextSt <- writeBitsIO bytes (writerIndex st) (writerUsed st) (writerPending st) width first
          packedRefs bytes width more nextSt

writeEntryIO :: ByteArray -> Int -> Int -> Entry -> Int -> Int -> Int -> IO Int
writeEntryIO bytes nodeWidth symbolWidth entry index used pending =
  let field width value = writeBitsIO bytes index used pending width value
      old = writeEntryFieldsIO bytes nodeWidth symbolWidth entry index used pending
      var x = orInt (orInt (andInt x 127) 128) (shiftLInt (unsignedShiftRInt x 7) 8)
      node tag arity = orInt 3 (orInt (shiftLInt tag 2) (shiftLInt arity 10))
   in case entry of
        ENode tag children ->
          if unsignedLtInt tag 128
            then case children of
              [] -> field 18 (node tag 0)
              [a, b] ->
                if nodeWidth <= 19
                  then
                    let mask = shiftLInt 1 nodeWidth - 1
                        refs = orInt (andInt a mask) (shiftLInt b nodeWidth)
                     in field
                          (18 + nodeWidth + nodeWidth)
                          (orInt (node tag 2) (shiftLInt refs 18))
                  else old
              [a] -> if nodeWidth <= 38 then field (18 + nodeWidth) (orInt (node tag 1) (shiftLInt a 18)) else old
              _ -> old
            else old
        EInt value ->
          let x = zigzag value
           in if unsignedLtInt x 128
                then field 10 (shiftLInt x 2)
                else if unsignedLtInt x 16384 then field 18 (shiftLInt (var x) 2) else old
        EText symbol -> field (2 + symbolWidth) (orInt 2 (shiftLInt symbol 2))
        EBits _ -> old

packedEntry ::
  forall a.
  ByteArray ->
  Int ->
  Int ->
  Entry ->
  Int ->
  Int ->
  Int ->
  (Int -> Int -> Int -> IO a) ->
  IO a
packedEntry bytes nodeWidth symbolWidth entry index used pending next = do
  st <- writeEntryIO bytes nodeWidth symbolWidth entry index used pending
  next (writerIndex st) (writerUsed st) (writerPending st)

writeEntryFieldsIO :: ByteArray -> Int -> Int -> Entry -> Int -> Int -> Int -> IO Int
writeEntryFieldsIO bytes nodeWidth symbolWidth entry index used pending = case entry of
  ENode tag children ->
    let arity = length children
     in if unsignedLtInt tag 16384 && arity < 128
          then
            let single = tag < 128
                arityShift = if single then 10 else 18
                encoded =
                  if single
                    then tag
                    else
                      orInt (orInt (andInt tag 127) 128) (shiftLInt (unsignedShiftRInt tag 7) 8)
                header = orInt 3 (orInt (shiftLInt encoded 2) (shiftLInt arity arityShift))
             in do
                  st1 <- writeBitsIO bytes index used pending (arityShift + 8) header
                  packedRefs bytes nodeWidth children st1
          else do
            st1 <- writeBitsIO bytes index used pending 2 3
            st2 <- writeVarIO bytes (writerIndex st1) (writerUsed st1) (writerPending st1) tag
            st3 <- writeVarIO bytes (writerIndex st2) (writerUsed st2) (writerPending st2) arity
            packedRefs bytes nodeWidth children st3
  EInt value -> do
    st1 <- writeBitsIO bytes index used pending 2 0
    writeVarIO bytes (writerIndex st1) (writerUsed st1) (writerPending st1) (zigzag value)
  EBits bits -> do
    st1 <- writeBitsIO bytes index used pending 2 1
    writeBitsIO bytes (writerIndex st1) (writerUsed st1) (writerPending st1) 64 bits
  EText symbol -> do
    st1 <- writeBitsIO bytes index used pending 2 2
    writeBitsIO bytes (writerIndex st1) (writerUsed st1) (writerPending st1) symbolWidth symbol

packedEntries :: ByteArray -> Int -> Int -> [Entry] -> Int -> IO Int
packedEntries bytes nodeWidth symbolWidth entries st = case entries of
  [] -> ioReturn st
  entry : rest -> do
    nextSt <- writeEntryIO bytes nodeWidth symbolWidth entry (writerIndex st) (writerUsed st) (writerPending st)
    packedEntries bytes nodeWidth symbolWidth rest nextSt

packedFinish bytes index used pending =
  writeFinishIO bytes (packWriterState index used pending)

encodeTables :: Int -> Layout -> Tables -> IO (Either String ByteArray)
encodeTables schema geometry tables = case geometry of
  Layout total _ _ _ nodeOffset _ _ _ rootOffset _ nodeWidth symbolWidth ->
    case tables of
      Tables symbols entries roots _ _ _ _ ->
        if total
          <= 2147483647
          && total
          >= rootOffset
          && rootOffset
          >= nodeOffset
          && nodeOffset
          >= 80
          && nodeWidth
          >= 0
          && nodeWidth
          <= 56
          && symbolWidth
          >= 0
          && symbolWidth
          <= 54
          && ownedSymbolsMatch 80 symbols nodeOffset
          then encodeTablesOwned schema geometry tables
          else do
            bytes <- newByteArray total 0
            headerEnd <- putHeader bytes schema geometry
            symbolEnd <- putSymbols bytes 640 symbols
            nodeEnd <- putEntries bytes (nodeOffset * 8) nodeWidth symbolWidth entries
            rootEnd <- putReferences bytes (rootOffset * 8) nodeWidth roots
            if headerEnd
              /= 640
              || symbolEnd
              /= nodeOffset
              * 8
              || bytesForBits nodeEnd
              /= rootOffset
              || bytesForBits rootEnd
              /= total
              then ioReturn (Left "binary encoder internal measured-size mismatch")
              else do
                crc <- if total >= 80 then byteArrayCRC32 bytes 76 4 else checksum bytes total
                end <- putBits bytes 608 32 crc
                ioReturn (Right bytes)

ownedSymbolsMatch :: Int -> [Symbol] -> Int -> Bool
ownedSymbolsMatch offset symbols expected =
  seq
    offset
    ( case symbols of
        [] -> offset == expected
        Symbol text size : rest ->
          if size >= 0 && size == stringUtf8Length text
            then
              let next = offset + varBytes size + size
               in if next <= expected then ownedSymbolsMatch next rest expected else False
            else False
    )

encodeTablesOwned :: Int -> Layout -> Tables -> IO (Either String ByteArray)
encodeTablesOwned schema geometry tables = case geometry of
  Layout total _ _ _ nodeOffset _ _ _ rootOffset _ nodeWidth symbolWidth ->
    case tables of
      Tables symbols entries roots _ _ _ _ -> do
        let bulk = total <= 4194304
        bytes <-
          if bulk
            then
              byteArrayFromString
                ( concatStringList
                    (zero80 : symbolChunks symbols (zeroChunks (total - nodeOffset)))
                )
            else newByteArray total 0
        headerEnd <- putHeader bytes schema geometry
        symbolEnd <-
          if bulk
            then putOwnedSymbolSizes bytes 80 symbols
            else putOwnedSymbols bytes 80 symbols
        nodeSt <- packedEntries bytes nodeWidth symbolWidth entries (packWriterState nodeOffset 0 0)
        nodeEnd <- writeFinishIO bytes nodeSt
        rootSt <- packedRefs bytes nodeWidth roots (packWriterState rootOffset 0 0)
        rootEnd <- writeFinishIO bytes rootSt
        if headerEnd
          /= 640
          || symbolEnd
          /= nodeOffset
          * 8
          || bytesForBits nodeEnd
          /= rootOffset
          || bytesForBits rootEnd
          /= total
          then ioReturn (Left "binary encoder internal measured-size mismatch")
          else do
            -- This private plan owns an array of exactly total bytes. The raw
            -- checksum entry still supports caller-specified prefix lengths.
            crc <- if total >= 80 then byteArrayCRC32 bytes 76 4 else checksum bytes total
            end <- putBits bytes 608 32 crc
            ioReturn (Right bytes)

-- A completed plan owns valid scalar text and its exact UTF-8 lengths.
-- Encode that text in one bulk conversion using shared zero-byte chunks so
-- neither symbol prefixes nor node padding allocate intermediate strings.
zeroText :: Int -> String
zeroText count =
  if count <= 0
    then ""
    else
      if count == 1
        then stringFromCode 0
        else
          let half = zeroText (count / 2); both = half ++ half
           in if count % 2 == 0 then both else both ++ stringFromCode 0

zero1 :: String
zero1 = zeroText 1

zero2 :: String
zero2 = zeroText 2

zero3 :: String
zero3 = zeroText 3

zero4 :: String
zero4 = zeroText 4

zero80 :: String
zero80 = zeroText 80

zero4096 :: String
zero4096 = zeroText 4096

zeroSmall :: Int -> String
zeroSmall count = case count of
  0 -> ""
  1 -> zero1
  2 -> zero2
  3 -> zero3
  4 -> zero4
  _ -> zeroText count

zeroChunks :: Int -> [String]
zeroChunks remaining =
  if remaining <= 0
    then []
    else
      if remaining >= 4096
        then zero4096 : zeroChunks (remaining - 4096)
        else [stringSlice zero4096 0 remaining]

symbolChunks :: [Symbol] -> [String] -> [String]
symbolChunks symbols tailChunks = case symbols of
  [] -> tailChunks
  Symbol text size : rest -> zeroSmall (varBytes size) : text : symbolChunks rest tailChunks

putOwnedSymbolSizes :: ByteArray -> Int -> [Symbol] -> IO Int
putOwnedSymbolSizes bytes bytePos symbols = case symbols of
  [] -> ioReturn (bytePos * 8)
  Symbol _ size : rest -> do
    st <- writeVarIO bytes bytePos 0 0 size
    let nextByte = writerIndex st + size
    seq nextByte (putOwnedSymbolSizes bytes nextByte rest)

-- The owned writer follows a completed finite plan. Keep its loop decisions
-- inside the IO action, so the host can tail-call through the state token.
-- The exported raw writers retain their action-construction demand behavior.
putOwnedText bytes byteIndex text index =
  ioBind
    (ioReturn ())
    ( \_ ->
        if index == stringLength text
          then ioReturn (byteIndex * 8)
          else
            let code = stringCodeAt text index
             in if code < 128
                  then do
                    writeByteArray bytes byteIndex code
                    putOwnedText bytes (byteIndex + 1) text (index + 1)
                  else do
                    next <- putScalar bytes (byteIndex * 8) code
                    putOwnedText bytes (next / 8) text (index + 1)
    )

putOwnedSymbols :: ByteArray -> Int -> [Symbol] -> IO Int
putOwnedSymbols bytes bytePos symbols = case symbols of
  [] -> ioReturn (bytePos * 8)
  Symbol text size : rest -> do
    st <- writeVarIO bytes bytePos 0 0 size
    more <- putOwnedText bytes (writerIndex st) text 0
    let nextByte = unsignedShiftRInt more 3
    seq nextByte (putOwnedSymbols bytes nextByte rest)

data Cursor = Cursor ByteArray Int Int

data Read a = Read (Cursor -> IO (Either String (a, Cursor)))

returnRead :: forall a. a -> Read a
returnRead value = Read (\cursor -> ioReturn (Right (value, cursor)))

bindRead :: forall a b. Read a -> (a -> Read b) -> Read b
bindRead (Read action) next =
  Read
    ( \cursor -> do
        result <- action cursor
        case result of
          Left message -> ioReturn (Left message)
          Right (value, more) -> case next value of Read following -> following more
    )

instance Functor Read where
  fmap function action = bindRead action (\value -> returnRead (function value))

instance Applicative Read where
  pure = returnRead
  (<*>) action argument =
    bindRead
      action
      ( \function ->
          bindRead argument (\value -> returnRead (function value))
      )

instance Monad Read where (>>=) = bindRead

failRead :: forall a. String -> Read a
failRead message = Read (\_ -> ioReturn (Left message))

checkRead :: Bool -> String -> Read ()
checkRead condition message = if condition then returnRead () else failRead message

liftEither :: forall a. Either String a -> Read a
liftEither result = case result of Left message -> failRead message; Right value -> returnRead value

getBits :: Int -> Read Int
getBits width =
  Read
    ( \cursor -> case cursor of
        Cursor bytes position end ->
          if width < 0 || width > 64 || width > end - position
            then ioReturn (Left "truncated binary bitstream")
            else
              if position >= 0 && width > 0 && width <= 24
                then getSmallBits bytes position end width
                else getBitsAt bytes position end width 0 0
    )

-- Tags, varint bytes and ordinary node IDs occupy at most three bytes.
-- Keep the section check above and read exactly the same bytes in order,
-- branching on byte span so aligned/single-byte reads avoid extra IO binds.
readBits1IO :: ByteArray -> Int -> Int -> Int -> IO Int
readBits1IO bytes index offset mask = do
  first <- readByteArray bytes index
  let shifted = unsignedShiftRInt first offset
  seq shifted (let result = andInt shifted mask in seq result (ioReturn result))

readBits2IO :: ByteArray -> Int -> Int -> Int -> Int -> IO Int
readBits2IO bytes index offset available mask = do
  first <- readByteArray bytes index
  let index1 = index + 1
  seq
    index1
    ( do
        second <- readByteArray bytes index1
        let s1 = unsignedShiftRInt first offset; s2 = shiftLInt second available
        seq
          s1
          ( seq
              s2
              ( let bits = orInt s1 s2
                 in seq bits (let result = andInt bits mask in seq result (ioReturn result))
              )
          )
    )

readBits3IO :: ByteArray -> Int -> Int -> Int -> Int -> IO Int
readBits3IO bytes index offset available mask = do
  first <- readByteArray bytes index
  let index1 = index + 1; index2 = index + 2; shift3 = available + 8
  seq
    index1
    ( seq
        index2
        ( seq
            shift3
            ( do
                second <- readByteArray bytes index1
                third <- readByteArray bytes index2
                let s1 = unsignedShiftRInt first offset; s2 = shiftLInt second available; s3 = shiftLInt third shift3
                seq
                  s1
                  ( seq
                      s2
                      ( seq
                          s3
                          ( let low = orInt s2 s3
                             in seq
                                  low
                                  ( let bits = orInt s1 low
                                     in seq bits (let result = andInt bits mask in seq result (ioReturn result))
                                  )
                          )
                      )
                  )
            )
        )
    )

readSmallBitsIO :: ByteArray -> Int -> Int -> IO Int
readSmallBitsIO bytes position width =
  let index = unsignedShiftRInt position 3
      offset = andInt position 7
      available = 8 - offset
      mask = shiftLInt 1 width - 1
   in seq
        index
        ( seq
            offset
            ( seq
                available
                ( seq
                    mask
                    ( if width <= available
                        then readBits1IO bytes index offset mask
                        else
                          if width <= available + 8
                            then readBits2IO bytes index offset available mask
                            else readBits3IO bytes index offset available mask
                    )
                )
            )
        )

readByteBitsIO :: ByteArray -> Int -> IO Int
readByteBitsIO bytes position =
  let index = unsignedShiftRInt position 3; offset = andInt position 7
   in seq
        index
        ( seq
            offset
            ( if offset == 0
                then readByteArray bytes index
                else do
                  first <- readByteArray bytes index
                  let index1 = index + 1; avail = 8 - offset
                  seq
                    index1
                    ( seq
                        avail
                        ( do
                            second <- readByteArray bytes index1
                            let s1 = unsignedShiftRInt first offset; s2 = shiftLInt second avail
                            seq s1 (seq s2 (let res = andInt (orInt s1 s2) 255 in seq res (ioReturn res)))
                        )
                    )
            )
        )

readBitsAtRawIO :: ByteArray -> Int -> Int -> Int -> Int -> IO Int
readBitsAtRawIO bytes position remaining consumed result =
  if remaining == 0
    then ioReturn result
    else do
      let offset = andInt position 7
          take = min remaining (8 - offset)
          mask = shiftLInt 1 take - 1
          byteIndex = unsignedShiftRInt position 3
      seq
        offset
        ( seq
            take
            ( seq
                mask
                ( seq
                    byteIndex
                    ( do
                        byte <- readByteArray bytes byteIndex
                        let shifted = unsignedShiftRInt byte offset
                        seq
                          shifted
                          ( let piece = andInt shifted mask
                             in seq
                                  piece
                                  ( let placed = shiftLInt piece consumed
                                     in seq
                                          placed
                                          ( let next = orInt result placed
                                                nextPos = position + take
                                                nextRem = remaining - take
                                                nextCons = consumed + take
                                             in seq
                                                  next
                                                  ( seq
                                                      nextPos
                                                      ( seq
                                                          nextRem
                                                          ( seq
                                                              nextCons
                                                              (readBitsAtRawIO bytes nextPos nextRem nextCons next)
                                                          )
                                                      )
                                                  )
                                          )
                                  )
                          )
                    )
                )
            )
        )

-- Tables above 65536 nodes need more than two bytes for every
-- reference. A 17..24 bit field spans exactly three or four bytes.
-- The section checks cover its actual width, so only fetch the fourth
-- byte if the field itself crosses that boundary.
readMediumBitsIO :: ByteArray -> Int -> Int -> IO Int
readMediumBitsIO bytes position width = do
  let index = unsignedShiftRInt position 3
      offset = andInt position 7
      mask = shiftLInt 1 width - 1
      available = 8 - offset
  seq
    index
    ( seq
        available
        ( seq
            mask
            ( do
                low <- readBits3IO bytes index offset available mask
                if width <= available + 16
                  then ioReturn low
                  else do
                    d <- readByteArray bytes (index + 3)
                    let bits = orInt low (shiftLInt d (available + 16))
                        result = andInt bits mask
                    seq result (ioReturn result)
            )
        )
    )

readBitsRawIO :: ByteArray -> Int -> Int -> IO Int
readBitsRawIO bytes position width =
  if width == 0
    then ioReturn 0
    else
      if position >= 0 && width <= 16
        then readSmallBitsIO bytes position width
        else
          if position >= 0 && width <= 24
            then readMediumBitsIO bytes position width
            else readBitsAtRawIO bytes position width 0 0

getSmallBits bytes position end width = do
  result <- readBitsRawIO bytes position width
  let nextPos = position + width
  seq nextPos (ioReturn (Right (result, Cursor bytes nextPos end)))

getBitsAt :: ByteArray -> Int -> Int -> Int -> Int -> Int -> IO (Either String (Int, Cursor))
getBitsAt bytes position end remaining consumed result =
  if remaining == 0
    then ioReturn (Right (result, Cursor bytes position end))
    else do
      let offset = position % 8; take = min remaining (8 - offset); mask = shiftLInt 1 take - 1
      byte <- readByteArray bytes (position / 8)
      let piece = andInt (unsignedShiftRInt byte offset) mask
          next = orInt result (shiftLInt piece consumed)
      seq next (getBitsAt bytes (position + take) end (remaining - take) (consumed + take) next)

remainingBits :: Read Int
remainingBits =
  Read
    ( \cursor -> case cursor of
        Cursor _ position end -> ioReturn (Right (end - position, cursor))
    )

getVar :: Read Int
getVar = getVarAt 0 0

getVarAt :: Int -> Int -> Read Int
getVarAt index result = do
  byte <- getBits 8
  let payload = andInt byte 127; continuing = andInt byte 128 /= 0
  checkRead (index < 9 || (not continuing && payload <= 1)) "binary varint overflows 64 bits"
  checkRead (continuing || index == 0 || payload /= 0) "noncanonical binary varint"
  let next = orInt result (shiftLInt payload (index * 7))
  if continuing then seq next (getVarAt (index + 1) next) else returnRead next

getNat :: Int -> Read Int
getNat bound = do
  value <- getVar
  checkRead (value >= 0 && value <= bound) "binary unsigned quantity exceeds its limit"
  returnRead value

finishSection :: Read ()
finishSection = do
  remaining <- remainingBits
  checkRead (remaining < 8) "binary section length/count mismatch"
  padding <- getBits remaining
  checkRead (padding == 0) "nonzero binary section padding"

runSection :: forall a. ByteArray -> Int -> Int -> Read a -> IO (Either String a)
runSection bytes offset size action = case bindRead
  action
  ( \value -> do
      finishSection
      returnRead value
  ) of
  Read parse -> do
    result <- parse (Cursor bytes (offset * 8) ((offset + size) * 8))
    ioReturn (mapEither fst result)

data Header = Header Layout Int

getHeader :: Limits -> Int -> Int -> Read Header
getHeader limits schema actualSize = do
  version <- getBits 32
  flags <- getBits 32
  storedSchema <- getBits 32
  headerSize <- getBits 32
  total <- getBits 32
  symbols <- getBits 32
  symbolOffset <- getBits 32
  symbolLength <- getBits 32
  nodes <- getBits 32
  nodeOffset <- getBits 32
  nodeLength <- getBits 32
  edges <- getBits 32
  roots <- getBits 32
  rootOffset <- getBits 32
  rootLength <- getBits 32
  nodeWidth <- getBits 32
  symbolWidth <- getBits 32
  crc <- getBits 32
  checkRead (version == 1) "unsupported binary format version"
  checkRead (flags == 0) "unknown binary mandatory flags"
  checkRead (storedSchema == schema) "binary artifact schema mismatch"
  checkRead (headerSize == 80 && total == actualSize) "binary file/header length mismatch"
  checkRead
    ( symbols
        <= maxSymbols limits
        && nodes
        <= maxNodes limits
        && edges
        <= maxEdges limits
        && roots
        <= maxEdges limits
    )
    "binary table count limit exceeded"
  checkRead
    ( symbolOffset
        == 80
        && nodeOffset
        == 80
        + symbolLength
        && rootOffset
        == nodeOffset
        + nodeLength
        && total
        == rootOffset
        + rootLength
    )
    "binary sections overlap, have gaps, or contain trailing bytes"
  checkRead
    (symbols <= symbolLength && bytesForBits (nodes * 2) <= nodeLength)
    "binary section count exceeds its byte length"
  checkRead
    (nodeWidth == referenceWidth nodes && symbolWidth == referenceWidth symbols)
    "noncanonical binary reference width"
  checkRead (rootLength == bytesForBits (roots * nodeWidth)) "binary root section length mismatch"
  returnRead
    ( Header
        ( Layout
            total
            symbols
            symbolLength
            nodes
            nodeOffset
            nodeLength
            edges
            roots
            rootOffset
            rootLength
            nodeWidth
            symbolWidth
        )
        crc
    )

readWord32LEIO :: ByteArray -> Int -> IO Int
readWord32LEIO bytes offset = do
  b0 <- readByteArray bytes offset
  b1 <- readByteArray bytes (offset + 1)
  b2 <- readByteArray bytes (offset + 2)
  b3 <- readByteArray bytes (offset + 3)
  let w = orInt b0 (orInt (shiftLInt b1 8) (orInt (shiftLInt b2 16) (shiftLInt b3 24)))
  seq w (ioReturn w)

readHeaderIO :: Limits -> Int -> Int -> ByteArray -> IO (Either String Header)
readHeaderIO limits schema actualSize bytes = do
  version <- readWord32LEIO bytes 8
  flags <- readWord32LEIO bytes 12
  storedSchema <- readWord32LEIO bytes 16
  headerSize <- readWord32LEIO bytes 20
  total <- readWord32LEIO bytes 24
  symbols <- readWord32LEIO bytes 28
  symbolOffset <- readWord32LEIO bytes 32
  symbolLength <- readWord32LEIO bytes 36
  nodes <- readWord32LEIO bytes 40
  nodeOffset <- readWord32LEIO bytes 44
  nodeLength <- readWord32LEIO bytes 48
  edges <- readWord32LEIO bytes 52
  roots <- readWord32LEIO bytes 56
  rootOffset <- readWord32LEIO bytes 60
  rootLength <- readWord32LEIO bytes 64
  nodeWidth <- readWord32LEIO bytes 68
  symbolWidth <- readWord32LEIO bytes 72
  crc <- readWord32LEIO bytes 76
  if not (version == 1)
    then ioReturn (Left "unsupported binary format version")
    else
      if not (flags == 0)
        then ioReturn (Left "unknown binary mandatory flags")
        else
          if not (storedSchema == schema)
            then ioReturn (Left "binary artifact schema mismatch")
            else
              if not (headerSize == 80 && total == actualSize)
                then ioReturn (Left "binary file/header length mismatch")
                else
                  if not
                    ( symbols
                        <= maxSymbols limits
                        && nodes
                        <= maxNodes limits
                        && edges
                        <= maxEdges limits
                        && roots
                        <= maxEdges limits
                    )
                    then ioReturn (Left "binary table count limit exceeded")
                    else
                      if not
                        ( symbolOffset
                            == 80
                            && nodeOffset
                            == 80
                            + symbolLength
                            && rootOffset
                            == nodeOffset
                            + nodeLength
                            && total
                            == rootOffset
                            + rootLength
                        )
                        then ioReturn (Left "binary sections overlap, have gaps, or contain trailing bytes")
                        else
                          if not (symbols <= symbolLength && bytesForBits (nodes * 2) <= nodeLength)
                            then ioReturn (Left "binary section count exceeds its byte length")
                            else
                              if not (nodeWidth == referenceWidth nodes && symbolWidth == referenceWidth symbols)
                                then ioReturn (Left "noncanonical binary reference width")
                                else
                                  if not (rootLength == bytesForBits (roots * nodeWidth))
                                    then ioReturn (Left "binary root section length mismatch")
                                    else
                                      ioReturn
                                        ( Right
                                            ( Header
                                                ( Layout
                                                    total
                                                    symbols
                                                    symbolLength
                                                    nodes
                                                    nodeOffset
                                                    nodeLength
                                                    edges
                                                    roots
                                                    rootOffset
                                                    rootLength
                                                    nodeWidth
                                                    symbolWidth
                                                )
                                                crc
                                            )
                                        )

-- UTF-8 is decoded without a permissive host replacement-character path.
-- Reject overlong encodings, isolated continuations, surrogates and >U+10FFFF.
getContinuation :: Int -> Int -> Read Int
getContinuation remaining code =
  if remaining == 0
    then returnRead code
    else do
      byte <- getBits 8
      checkRead (byte >= 128 && byte <= 191) "invalid binary UTF-8 continuation"
      getContinuation (remaining - 1) (orInt (shiftLInt code 6) (andInt byte 63))

getUtf8 :: Int -> Read String
getUtf8 size = getUtf8At size []

getUtf8With hints size =
  Read
    ( \cursor -> case cursor of
        Cursor bytes position end ->
          let ordinary = \ignored -> case getUtf8At size [] of Read parse -> parse cursor
           in if position < 0 || position % 8 /= 0 || size < 0 || size > (end - position) / 8
                then ordinary ()
                else do
                  let start = position / 8
                  text <- case find (\hint -> stringLength hint == size) hints of
                    Just hint -> do
                      matches <- sameAscii bytes start hint size 0
                      if matches then ioReturn (Just hint) else alignedAscii bytes start (start + size) []
                    Nothing -> alignedAscii bytes start (start + size) []
                  case text of
                    Nothing -> ordinary ()
                    Just value -> ioReturn (Right (value, Cursor bytes (position + size * 8) end))
    )

-- A hint only supplies storage. Every byte must equal a canonical ASCII
-- scalar from that text; a mismatch takes the independent ordinary path.
sameAscii bytes start hint size index =
  if index == size
    then ioReturn True
    else do
      byte <- readByteArray bytes (start + index)
      if byte < 128 && byte == stringCodeAt hint index
        then sameAscii bytes start hint size (index + 1)
        else ioReturn False

-- Scan in wire order. A malformed prefix cannot allocate a list for an
-- unread suffix. Non-ASCII falls back to the strict scalar decoder.
alignedAscii bytes index end chars =
  if index == end
    then ioReturn (Just (textFromChars (reverse chars)))
    else do
      code <- readByteArray bytes index
      if code < 128
        then
          let ch = charFromCode code; nextIndex = index + 1; nextChars = ch : chars
           in seq ch (seq nextIndex (seq nextChars (alignedAscii bytes nextIndex end nextChars)))
        else ioReturn Nothing

-- Both readers use the same scalar widths, leading-bit masks and canonical
-- range checks. Continuations must be 10xxxxxx and stay inside this symbol.
utf8Width :: Int -> Int
utf8Width byte =
  if byte < 128
    then 1
    else
      if byte >= 194 && byte <= 223
        then 2
        else if byte >= 224 && byte <= 239 then 3 else if byte >= 240 && byte <= 244 then 4 else 0

utf8Lead :: Int -> Int -> Int
utf8Lead byte width = andInt byte (unsignedShiftRInt 127 width)

canonicalScalar :: Int -> Int -> Bool
canonicalScalar width code = (width < 3 || code >= 2048) && (width < 4 || code >= 65536) && scalar code

getUtf8At :: Int -> [Char] -> Read String
getUtf8At remaining chars =
  if remaining == 0
    then returnRead (textFromChars (reverse chars))
    else do
      first <- getBits 8
      if first < 128
        then let ch = charFromCode first in seq ch (getUtf8At (remaining - 1) (ch : chars))
        else do
          let width = utf8Width first
          checkRead (width > 0) "invalid binary UTF-8 leading byte"
          checkRead (remaining >= width) "truncated binary UTF-8 scalar"
          code <- getContinuation (width - 1) (utf8Lead first width)
          checkRead (canonicalScalar width code) "noncanonical binary UTF-8 scalar"
          let ch = charFromCode code
          seq ch (getUtf8At (remaining - width) (ch : chars))

readUtf8ContIO :: ByteArray -> Int -> Int -> Int -> IO Int
readUtf8ContIO bytes index remaining code =
  if remaining == 0
    then ioReturn code
    else do
      byte <- readByteArray bytes index
      if byte >= 128 && byte <= 191
        then
          let nextCode = orInt (shiftLInt code 6) (andInt byte 63); nextIdx = index + 1; nextRem = remaining - 1
           in seq nextCode (seq nextIdx (seq nextRem (readUtf8ContIO bytes nextIdx nextRem nextCode)))
        else ioReturn (0 - 1)

-- Decode at most one chunk of complete Unicode scalars in source order.
-- Return the byte cursor, since the next boundary may have moved.
readUtf8ChunkIO :: ByteArray -> Int -> Int -> [Char] -> Int -> IO (Either String (Int, [Char]))
readUtf8ChunkIO bytes index stop chars count =
  readUtf8ChunkWithSizeIO bytes index stop stop chars count

readUtf8ChunkWithSizeIO :: ByteArray -> Int -> Int -> Int -> [Char] -> Int -> IO (Either String (Int, [Char]))
readUtf8ChunkWithSizeIO bytes index stop totalSize chars count =
  if index == stop || count >= 4096
    then ioReturn (Right (index, reverse chars))
    else do
      first <- readByteArray bytes index
      if first < 128
        then
          let nextIdx = index + 1; nextChars = charFromCode first : chars; nextCnt = count + 1
           in seq nextIdx (seq nextChars (seq nextCnt (readUtf8ChunkWithSizeIO bytes nextIdx stop totalSize nextChars nextCnt)))
        else
          let width = utf8Width first; remaining = stop - index
           in if not (width > 0)
                then ioReturn (Left "invalid binary UTF-8 leading byte")
                else
                  if not (remaining >= width)
                    then
                      if totalSize - index < width
                        then ioReturn (Left "truncated binary UTF-8 scalar")
                        else do
                          code <- readUtf8ContIO bytes (index + 1) (width - 1) (utf8Lead first width)
                          if code < 0
                            then ioReturn (Left "invalid binary UTF-8 continuation")
                            else
                              if not (canonicalScalar width code)
                                then ioReturn (Left "noncanonical binary UTF-8 scalar")
                                else ioReturn (Left "truncated binary UTF-8 scalar")
                    else do
                      code <- readUtf8ContIO bytes (index + 1) (width - 1) (utf8Lead first width)
                      if code < 0
                        then ioReturn (Left "invalid binary UTF-8 continuation")
                        else
                          if not (canonicalScalar width code)
                            then ioReturn (Left "noncanonical binary UTF-8 scalar")
                            else
                              let nextIdx = index + width; nextChars = charFromCode code : chars; nextCnt = count + 1
                               in seq nextIdx (seq nextChars (seq nextCnt (readUtf8ChunkWithSizeIO bytes nextIdx stop totalSize nextChars nextCnt)))

-- Read each ASCII byte once. A bounded backward pass builds the character
-- list in order. Any non-ASCII byte restarts the strict decoder at the
-- beginning of this chunk, preserving first-error order even if a scalar
-- straddles the boundary. Resume the fast path after each Unicode chunk.
asciiChunkBackIO :: ByteArray -> Int -> Int -> [Char] -> IO (Maybe String)
asciiChunkBackIO bytes lo hi chars =
  if hi < lo
    then ioReturn (Just (textFromChars chars))
    else do
      code <- readByteArray bytes hi
      if code >= 128
        then ioReturn Nothing
        else
          let ch = charFromCode code; previous = hi - 1; acc = ch : chars
           in seq ch (seq previous (seq acc (asciiChunkBackIO bytes lo previous acc)))

asciiChunksStrictIO :: ByteArray -> Int -> Int -> [String] -> IO (Either String String)
asciiChunksStrictIO bytes pos stop chunks =
  asciiChunksStrictWithSizeIO bytes pos stop stop chunks

asciiChunksStrictWithSizeIO :: ByteArray -> Int -> Int -> Int -> [String] -> IO (Either String String)
asciiChunksStrictWithSizeIO bytes pos stop totalSize chunks =
  if pos >= stop
    then case chunks of
      [] -> ioReturn (Right "")
      [single] -> ioReturn (Right single)
      _ -> ioReturn (Right (concatStringList (reverse chunks)))
    else do
      let end = min stop (pos + 4096)
      ascii <- asciiChunkBackIO bytes pos (end - 1) []
      case ascii of
        Just chunk ->
          let pending = chunk : chunks
           in seq chunk (seq pending (asciiChunksStrictWithSizeIO bytes end stop totalSize pending))
        Nothing -> do
          result <- readUtf8ChunkWithSizeIO bytes pos stop totalSize [] 0
          case result of
            Left message -> ioReturn (Left message)
            Right (next, completed) ->
              let chunk = textFromChars completed; pending = chunk : chunks
               in seq chunk (seq pending (asciiChunksStrictWithSizeIO bytes next stop totalSize pending))

readUtf8StrictIO :: ByteArray -> Int -> Int -> IO (Either String String)
readUtf8StrictIO bytes start stop =
  if stop <= start
    then ioReturn (Right "")
    else asciiChunksStrictWithSizeIO bytes start stop stop []

-- Used for bounded text inputs such as package manifests, not as an
-- alternative decoder for binary crate or cache files.
strictUtf8 :: Int -> ByteArray -> IO (Either String String)
strictUtf8 limit bytes =
  catchIOError
    (strictUtf8Checked limit bytes)
    (\error -> ioReturn (Left ("binary UTF-8 IO failure: " ++ textFromChars (ioeGetErrorString error))))

strictUtf8Checked :: Int -> ByteArray -> IO (Either String String)
strictUtf8Checked limit bytes =
  if limit < 0 || limit > 2147483647
    then ioReturn (Left "invalid UTF-8 byte limit")
    else do
      size <- lengthByteArray bytes
      if size > limit
        then ioReturn (Left "UTF-8 file byte limit exceeded")
        else readUtf8StrictIO bytes 0 size

alignUtf8LeadBack :: ByteArray -> Int -> Int -> Int -> IO Int
alignUtf8LeadBack bytes start rawStop pos = do
  b <- readByteArray bytes pos
  if b >= 128 && b <= 191 && pos > start && rawStop - pos < 4
    then alignUtf8LeadBack bytes start rawStop (pos - 1)
    else
      let width = utf8Width b
       in if width > 1 && pos + width > rawStop
            then ioReturn (pos + width)
            else ioReturn rawStop

alignUtf8Stop :: ByteArray -> Int -> Int -> Int -> IO Int
alignUtf8Stop bytes start size rawStop =
  if rawStop >= size || rawStop <= start
    then ioReturn (min size rawStop)
    else do
      prev <- readByteArray bytes (rawStop - 1)
      if prev < 128
        then ioReturn rawStop
        else do
          aligned <- alignUtf8LeadBack bytes start rawStop (rawStop - 1)
          ioReturn (min size aligned)

-- Decode a bounded UTF-8 byte range without splitting a valid multi-byte
-- scalar across the chunk end. Returns the aligned next byte offset.
strictUtf8Prefix :: Int -> ByteArray -> Int -> Int -> IO (Either String (Int, String))
strictUtf8Prefix limit bytes start targetStop =
  catchIOError
    (strictUtf8PrefixChecked limit bytes start targetStop)
    (\error -> ioReturn (Left ("binary UTF-8 IO failure: " ++ textFromChars (ioeGetErrorString error))))

strictUtf8PrefixChecked :: Int -> ByteArray -> Int -> Int -> IO (Either String (Int, String))
strictUtf8PrefixChecked limit bytes start targetStop =
  if limit < 0 || limit > 2147483647
    then ioReturn (Left "invalid UTF-8 byte limit")
    else do
      size <- lengthByteArray bytes
      if size > limit
        then ioReturn (Left "UTF-8 file byte limit exceeded")
        else
          if start < 0 || targetStop < start
            then ioReturn (Left "invalid UTF-8 byte range")
            else
              if start >= size || targetStop <= start
                then ioReturn (Right (min size start, ""))
                else do
                  stop <- alignUtf8Stop bytes start size (min size targetStop)
                  decoded <- asciiChunksStrictWithSizeIO bytes start stop size []
                  case decoded of
                    Left message -> ioReturn (Left message)
                    Right text -> ioReturn (Right (stop, text))

getSymbols :: Limits -> Int -> Read (IntMap Symbol)
getSymbols limits count = getSymbolsAt limits count 0 0 M.empty IM.empty

getSymbolsAt :: Limits -> Int -> Int -> Int -> Map String Int -> IntMap Symbol -> Read (IntMap Symbol)
getSymbolsAt = getSymbolsWith []

getSymbolsWith hints limits count index total names symbols =
  if index == count
    then returnRead symbols
    else do
      size <- getNat (maxSymbolBytes limits)
      remaining <- remainingBits
      checkRead (size <= remaining / 8) "truncated binary symbol"
      checkRead (size <= maxTotalSymbolBytes limits - total) "binary total symbol byte limit exceeded"
      text <- getUtf8With hints size
      nextNames <- case intern compareString text index names of
        Found _ -> failRead "duplicate binary symbol"
        Inserted updated -> returnRead updated
      let nextTotal = total + size
          nextSymbols = IM.insert index (Symbol text size) symbols
      seq
        nextTotal
        ( seq
            nextNames
            ( seq
                nextSymbols
                (getSymbolsWith hints limits count (index + 1) nextTotal nextNames nextSymbols)
            )
        )

-- Resource summaries are separate from codec limits. In particular these
-- helpers do not change defaultLimits or the legacy expanded-work policy.
-- N counts every expanded node occurrence; T counts UTF-8 text bytes at
-- every occurrence. The validated legacy work measure is exactly N + T.
data ResourceStats = ResourceStats Int Int Int Int Int Int Int Int Int Int

resourceBytes :: ResourceStats -> Int
resourceBytes (ResourceStats x _ _ _ _ _ _ _ _ _) = x

resourceNodes :: ResourceStats -> Int
resourceNodes (ResourceStats _ x _ _ _ _ _ _ _ _) = x

resourceEdges :: ResourceStats -> Int
resourceEdges (ResourceStats _ _ x _ _ _ _ _ _ _) = x

resourceSymbols :: ResourceStats -> Int
resourceSymbols (ResourceStats _ _ _ x _ _ _ _ _ _) = x

resourceSymbolBytes :: ResourceStats -> Int
resourceSymbolBytes (ResourceStats _ _ _ _ x _ _ _ _ _) = x

resourceDepth :: ResourceStats -> Int
resourceDepth (ResourceStats _ _ _ _ _ x _ _ _ _) = x

resourceMaxSymbolBytes :: ResourceStats -> Int
resourceMaxSymbolBytes (ResourceStats _ _ _ _ _ _ x _ _ _) = x

resourceExpandedNodes :: ResourceStats -> Int
resourceExpandedNodes (ResourceStats _ _ _ _ _ _ _ x _ _) = x

resourceExpandedTextBytes :: ResourceStats -> Int
resourceExpandedTextBytes (ResourceStats _ _ _ _ _ _ _ _ x _) = x

resourceExpandedWork :: ResourceStats -> Int
resourceExpandedWork (ResourceStats _ _ _ _ _ _ _ _ _ x) = x

-- Int is the same signed Int64 on both hosts. Check before arithmetic,
-- including layout bit totals, rather than relying on host Integer or a
-- particular default limit. A Graph accepted under ANY validLimits is
-- supported: counts/work <= 2^31-1, depth <= 65536, layout bits < 2^40.
measuredAdd :: Int -> Int -> Either String Int
measuredAdd left right =
  if left < 0 || right < 0 || right > 9223372036854775807 - left
    then Left "binary resource addition overflow"
    else let result = left + right in seq result (Right result)

measuredMultiply :: Int -> Int -> Either String Int
measuredMultiply left right =
  if left < 0 || right < 0
    then Left "binary resource multiplication overflow"
    else
      if left == 0 || right == 0
        then Right 0
        else
          if left > 9223372036854775807 / right
            then Left "binary resource multiplication overflow"
            else let result = left * right in seq result (Right result)

measuredBytesForBits :: Int -> Either String Int
measuredBytesForBits bits = do
  padded <- measuredAdd bits 7
  Right (padded / 8)

-- These two entry points own the original planner and layout. No public
-- Tables value is admitted as a Graph: the table-to-graph helper is private
-- and receives only the canonical, bounded output of this planner.
planMeasured :: Limits -> [Value] -> Either String (Tables, ResourceStats)
planMeasured limits roots = do
  tables <- plan limits roots
  geometry <- layout limits tables
  graph <- graphFromPlan limits tables
  stats <- graphResourceStats graph
  case geometry of
    Layout total _ _ _ _ _ _ _ _ _ _ _ -> do
      ensure (resourceBytes stats == total) "binary resource layout mismatch"
      Right (tables, stats)

planGraph :: Limits -> [Value] -> Either String Graph
planGraph limits roots = bindEither (prepareGraphPlan limits roots) realizeGraphPlan

-- The constructor stays private. Only a successful plan and layout can
-- supply the exact tables subsequently used for canonical graph admission.
data GraphPlan = GraphPlan Limits Tables

prepareGraphPlan :: Limits -> [Value] -> Either String GraphPlan
prepareGraphPlan = prepareGraphWith NoAtomIds

prepareGraphPlanWithAtoms :: AtomShapes -> Limits -> [Value] -> Either String GraphPlan
prepareGraphPlanWithAtoms shapes = prepareGraphWith (emptyAtomIds shapes)

prepareGraphWith initial limits roots = do
  tables <- planWith initial limits roots
  geometry <- layout limits tables
  seq geometry (Right (GraphPlan limits tables))

realizeGraphPlan :: GraphPlan -> Either String Graph
realizeGraphPlan (GraphPlan limits tables) = graphFromPlan limits tables

graphNodeDepth :: Graph -> Int -> Either String Int
graphNodeDepth graph index = case graph of
  Graph _ nodes _ -> case IM.lookup index nodes of
    Nothing -> Left "binary graph node index out of range"
    Just parsed -> Right (parsedDepth parsed)
  DenseGraph _ nodes _ -> case denseLookup nodes index of
    Nothing -> Left "binary graph node index out of range"
    Just node -> Right (denseInputDepth node)

-- Only plan/prepareGraphPlan can call this private path. Their first-use
-- traversal interns each symbol and entry once, creates a node only after
-- its children, charges every expanded occurrence, and checks depth, table
-- counts and byte limits. Disk bytes always go through the separate decoder.
graphFromPlan :: Limits -> Tables -> Either String Graph
graphFromPlan limits (Tables symbols entries roots _ nodeCount rootCount _) = do
  nodes <-
    runST
      ( stBind
          (V.fixedFilled nodeCount (panic "uninitialized binary graph node"))
          ( \builder ->
              materializePlanEntries limits symbols builder entries 0
          )
      )
  graphPlanRoots limits nodes rootCount roots 0 0
  Right (DenseGraph (indexesText limits) nodes roots)

-- Planner entries have the same dense postorder as decoded wire entries.
-- Each child is initialized before its parent. Freeze after all entries
-- pass the shared depth and work checks; retain lazy Value materialization.
materializePlanEntries ::
  forall s.
  Limits ->
  [Symbol] ->
  V.FixedBuilder s DecodeId DenseInput ->
  [Entry] ->
  Int ->
  ST s (Either String (V.IndexVec DecodeId DenseInput))
materializePlanEntries limits symbols builder entries index = case entries of
  [] -> stBind (V.fixedFreeze builder) (\nodes -> stReturn (Right nodes))
  entry : rest ->
    stBind
      (denseInsert limits symbols builder index entry)
      ( \result -> case result of
          Left message -> stReturn (Left message)
          Right () ->
            let next = index + 1
                pending = case entry of EText _ -> tail symbols; _ -> symbols
             in seq pending (seq next (materializePlanEntries limits pending builder rest next))
      )

graphPlanRoots :: Limits -> V.IndexVec DecodeId DenseInput -> Int -> [Int] -> Int -> Int -> Either String ()
graphPlanRoots limits nodes count roots index work = case roots of
  [] -> ensure (index == count) "binary root count mismatch"
  root : rest -> do
    ensure (index < count) "binary root count mismatch"
    case denseLookup nodes root of
      Nothing -> Left "binary root reference out of range"
      Just node ->
        let used = denseInputWork node
         in do
              ensure (used <= maxExpandedWork limits - work) "binary expanded root-work limit exceeded"
              nextIndex <- measuredAdd index 1
              nextWork <- measuredAdd work used
              graphPlanRoots limits nodes count rest nextIndex nextWork

-- One memo entry per physical node; each edge occurrence adds that child's
-- memo once. The Value field is inspected only for a physical text leaf,
-- never recursively. Repeated roots are counted just like repeated edges.
data NodeResources = NodeResources Int Int

-- Expanded N/T; physical edges/symbols/text bytes/symbol-section bytes;
-- node bits excluding text-reference payloads (whose width is known later).
data NodeMeasurement = NodeMeasurement Int Int Int Int Int Int Int

-- Memo; physical edges/symbols/text bytes/largest text/symbol-section bytes;
-- node bits excluding text-reference payloads; maximum validated depth.
data ResourceState = ResourceState (IntMap NodeResources) Int Int Int Int Int Int Int

measureReferences :: IntMap NodeResources -> [Int] -> Int -> Int -> Int -> Either String (Int, Int, Int)
measureReferences memo references nodes text count = case references of
  [] -> Right (nodes, text, count)
  index : rest -> case IM.lookup index memo of
    Nothing -> Left "binary resource reference has no preceding node"
    Just (NodeResources childNodes childText) -> do
      nextNodes <- measuredAdd nodes childNodes
      nextText <- measuredAdd text childText
      nextCount <- measuredAdd count 1
      measureReferences memo rest nextNodes nextText nextCount

measureParsed :: Int -> IntMap NodeResources -> Parsed -> Either String NodeMeasurement
measureParsed nodeWidth memo (Parsed entry value _ _) = case entry of
  EInt integer -> do
    payload <- measuredMultiply 8 (varBytes (zigzag integer))
    bits <- measuredAdd 2 payload
    Right (NodeMeasurement 1 0 0 0 0 0 bits)
  EBits _ -> Right (NodeMeasurement 1 0 0 0 0 0 66)
  EText _ -> case value of
    VText text -> do
      size <- utf8Size 2147483647 text
      symbolLength <- measuredAdd (varBytes size) size
      Right (NodeMeasurement 1 size 0 1 size symbolLength 2)
    VInt _ -> Left "binary graph internal text-node invariant failure"
    VBits _ -> Left "binary graph internal text-node invariant failure"
    VNode _ _ -> Left "binary graph internal text-node invariant failure"
  ENode tag children -> do
    totals <- measureReferences memo children 1 0 0
    case totals of
      (nodes, text, arity) -> do
        prefixBytes <- measuredAdd (varBytes tag) (varBytes arity)
        prefixBits <- measuredMultiply 8 prefixBytes
        childBits <- measuredMultiply arity nodeWidth
        payload <- measuredAdd prefixBits childBits
        bits <- measuredAdd 2 payload
        Right (NodeMeasurement nodes text arity 0 0 0 bits)

measureGraphNodes :: Bool -> IntMap Parsed -> Int -> Int -> Int -> ResourceState -> Either String ResourceState
measureGraphNodes indexed nodes count nodeWidth index state =
  if index == count
    then Right state
    else case state of
      ResourceState memo edges symbols symbolBytes largest symbolLength nodeBits depth ->
        case IM.lookup index nodes of
          Nothing -> Left "binary resource graph node index gap"
          Just parsed -> do
            measurement <- measureParsed nodeWidth memo parsed
            case measurement of
              NodeMeasurement expandedNodes expandedText arity texts bytes wireBytes bits -> do
                work <- measuredAdd expandedNodes expandedText
                ensure
                  ((if indexed then expandedNodes else work) == parsedWork parsed)
                  "binary resource expanded-work mismatch"
                nextEdges <- measuredAdd edges arity
                nextSymbols <- measuredAdd symbols texts
                nextSymbolBytes <- measuredAdd symbolBytes bytes
                nextSymbolLength <- measuredAdd symbolLength wireBytes
                nextNodeBits <- measuredAdd nodeBits bits
                nextIndex <- measuredAdd index 1
                let nextLargest = max largest bytes
                    nextDepth = max depth (parsedDepth parsed)
                    nextMemo = IM.insert index (NodeResources expandedNodes expandedText) memo
                seq
                  nextLargest
                  ( seq
                      nextDepth
                      ( seq
                          nextMemo
                          ( measureGraphNodes
                              indexed
                              nodes
                              count
                              nodeWidth
                              nextIndex
                              ( ResourceState
                                  nextMemo
                                  nextEdges
                                  nextSymbols
                                  nextSymbolBytes
                                  nextLargest
                                  nextSymbolLength
                                  nextNodeBits
                                  nextDepth
                              )
                          )
                      )
                  )

-- The accepted graph's budget can be read from its root summaries.
-- A full resource report still measures text for every occurrence.
graphAdmittedWork :: Graph -> Either String Int
graphAdmittedWork graph = graphRootWork graph (graphRoots graph) 0

graphExpandedWork :: Graph -> Either String Int
graphExpandedWork graph =
  if graphIndexesText graph
    then mapEither resourceExpandedWork (graphResourceStats graph)
    else graphAdmittedWork graph

graphRootWork graph roots total = case roots of
  [] -> Right total
  index : rest -> do
    work <- case graph of
      Graph _ nodes _ -> case IM.lookup index nodes of
        Nothing -> Left "binary resource root has no node"
        Just parsed -> Right (parsedWork parsed)
      DenseGraph _ nodes _ -> case denseLookup nodes index of
        Nothing -> Left "binary resource root has no node"
        Just node -> Right (denseInputWork node)
    next <- measuredAdd total work
    graphRootWork graph rest next

graphResourceStats :: Graph -> Either String ResourceStats
graphResourceStats graph = graphResourceStatsFrom (graphIndexesText graph) (graphMap graph) (graphRoots graph)

graphResourceStatsFrom :: Bool -> IntMap Parsed -> [Int] -> Either String ResourceStats
graphResourceStatsFrom indexed nodes roots = do
  let count = IM.size nodes; nodeWidth = referenceWidth count
  measured <-
    measureGraphNodes
      indexed
      nodes
      count
      nodeWidth
      0
      (ResourceState IM.empty 0 0 0 0 0 0 0)
  case measured of
    ResourceState memo edges symbols symbolBytes largest symbolLength nodeBits depth -> do
      rootTotals <- measureReferences memo roots 0 0 0
      case rootTotals of
        (expandedNodes, expandedText, rootCount) -> do
          work <- measuredAdd expandedNodes expandedText
          textBits <- measuredMultiply symbols (referenceWidth symbols)
          allNodeBits <- measuredAdd nodeBits textBits
          nodeLength <- measuredBytesForBits allNodeBits
          rootBits <- measuredMultiply rootCount nodeWidth
          rootLength <- measuredBytesForBits rootBits
          nodeOffset <- measuredAdd 80 symbolLength
          rootOffset <- measuredAdd nodeOffset nodeLength
          total <- measuredAdd rootOffset rootLength
          Right
            ( ResourceStats
                total
                count
                edges
                symbols
                symbolBytes
                depth
                largest
                expandedNodes
                expandedText
                work
            )

-- Parsed values share their children. Depth/work summaries are computed
-- once per node and checked before exposing any root to an AST adapter.
data Parsed = Parsed Entry Value Int Int

-- A Graph is validated raw syntax, never checked typing evidence. Its
-- constructor is deliberately hidden. Typed adapters memoize by their
-- expected shape and these canonical node IDs, preserving actual sharing
-- instead of repeatedly reconstructing a shared subtree through Value.
data DecodeId = DecodeId

data Graph
  = Graph Bool (IntMap Parsed) [Int]
  | DenseGraph Bool (V.IndexVec DecodeId DenseInput) [Int]

graphIndexesText :: Graph -> Bool
graphIndexesText graph = case graph of Graph indexed _ _ -> indexed; DenseGraph indexed _ _ -> indexed

data GraphNode = GInt Int | GBits Int | GText String | GNode Int [Int]

graphRoots :: Graph -> [Int]
graphRoots graph = case graph of Graph _ _ roots -> roots; DenseGraph _ _ roots -> roots

graphNodeCount :: Graph -> Int
graphNodeCount graph = case graph of Graph _ nodes _ -> IM.size nodes; DenseGraph _ nodes _ -> V.count nodes

graphMap :: Graph -> IntMap Parsed
graphMap graph = case graph of
  Graph _ nodes _ -> nodes
  DenseGraph _ inputs _ ->
    let nodes = denseMaterialize (V.toList inputs)
     in IM.fromDistinctAscList (zip (range 0 (V.count nodes - 1)) (V.toList nodes))

denseLookup :: forall a. V.IndexVec DecodeId a -> Int -> Maybe a
denseLookup nodes index =
  if index < 0 || index >= V.count nodes then Nothing else Just (V.at nodes (V.fromInt index))

graphParsed :: Graph -> Int -> Maybe Parsed
graphParsed graph index = case graph of
  Graph _ nodes _ -> IM.lookup index nodes
  DenseGraph _ inputs _ -> denseLookup (denseMaterialize (V.toList inputs)) index

lookupGraphNode :: Graph -> Int -> Either String GraphNode
lookupGraphNode graph index = case graph of
  Graph _ _ _ -> case graphParsed graph index of
    Nothing -> Left "binary graph node index out of range"
    Just (Parsed entry value _ _) -> case entry of
      EInt integer -> Right (GInt integer)
      EBits bits -> Right (GBits bits)
      ENode tag children -> Right (GNode tag children)
      EText _ -> case value of
        VText text -> Right (GText text)
        _ -> Left "binary graph internal text-node invariant failure"
  DenseGraph _ nodes _ -> case denseLookup nodes index of
    Nothing -> Left "binary graph node index out of range"
    Just node -> case node of
      DenseNode entry _ _ -> case entry of
        EInt integer -> Right (GInt integer)
        EBits bits -> Right (GBits bits)
        ENode tag children -> Right (GNode tag children)
        EText _ -> Left "binary graph internal text-node invariant failure"
      DenseText _ _ _ text -> Right (GText text)

parsedEntry :: Parsed -> Entry
parsedEntry (Parsed entry _ _ _) = entry

parsedValue :: Parsed -> Value
parsedValue (Parsed _ value _ _) = value

parsedDepth :: Parsed -> Int
parsedDepth (Parsed _ _ depth _) = depth

parsedWork :: Parsed -> Int
parsedWork (Parsed _ _ _ work) = work

getChildIds :: Int -> Int -> Int -> [Int] -> Read [Int]
getChildIds width parent remaining acc =
  if remaining == 0
    then returnRead (reverse acc)
    else do
      index <- getChildId width parent
      getChildIds width parent (remaining - 1) (index : acc)

getChildId width parent = do
  index <- getBits width
  checkRead (index < parent) "binary node has a forward, cyclic, or out-of-range reference"
  returnRead index

getEntry :: Limits -> Int -> Int -> Int -> Int -> Int -> Read Entry
getEntry limits nodeWidth symbolWidth parent symbols remainingEdges = do
  kind <- getBits 2
  if kind == 0
    then do bits <- getVar; returnRead (EInt (unzigzag bits))
    else
      if kind == 1
        then do bits <- getBits 64; returnRead (EBits bits)
        else
          if kind == 2
            then do
              symbol <- getBits symbolWidth
              checkRead (symbol < symbols) "binary symbol reference out of range"
              returnRead (EText symbol)
            else do
              tag <- getNat 2147483647
              arity <- getNat remainingEdges
              remaining <- remainingBits
              checkRead (arity <= remaining / nodeWidth) "truncated binary child references"
              -- Short nodes can build the final list in wire order. Each reference
              -- must pass its backward bound before reading the following field.
              let child = getChildId nodeWidth parent
              case arity of
                0 -> returnRead (ENode tag [])
                1 -> do a <- child; returnRead (ENode tag [a])
                2 -> do a <- child; b <- child; returnRead (ENode tag [a, b])
                3 -> do a <- child; b <- child; c <- child; returnRead (ENode tag [a, b, c])
                _ -> do children <- getChildIds nodeWidth parent arity []; returnRead (ENode tag children)

buildChildren :: Limits -> IntMap Parsed -> [Int] -> [Value] -> Int -> Int -> Either String ([Value], Int, Int)
buildChildren limits nodes children values depth work = case children of
  [] -> Right (reverse values, depth, work)
  index : rest -> case IM.lookup index nodes of
    Nothing -> Left "binary child reference has no preceding node"
    Just child -> do
      ensure (parsedWork child <= maxExpandedWork limits - work) "binary expanded-work limit exceeded"
      let nextDepth = max depth (parsedDepth child + 1); nextWork = work + parsedWork child
      ensure (nextDepth <= maxDepth limits) "binary graph depth limit exceeded"
      seq
        nextDepth
        ( seq
            nextWork
            ( buildChildren
                limits
                nodes
                rest
                (parsedValue child : values)
                nextDepth
                nextWork
            )
        )

buildParsed :: Limits -> IntMap Symbol -> IntMap Parsed -> Entry -> Either String Parsed
buildParsed limits symbols nodes entry = case entry of
  EInt value ->
    if maxExpandedWork limits < 1
      then Left "binary expanded-work limit exceeded"
      else Right (Parsed entry (VInt value) 1 1)
  EBits bits ->
    if maxExpandedWork limits < 1
      then Left "binary expanded-work limit exceeded"
      else Right (Parsed entry (VBits bits) 1 1)
  EText index -> case IM.lookup index symbols of
    Nothing -> Left "binary symbol reference has no symbol"
    Just (Symbol text size) ->
      let textWork = textOccurrenceWork limits size
       in if textWork >= maxExpandedWork limits
            then Left "binary expanded-work limit exceeded"
            else Right (Parsed entry (VText text) 1 (1 + textWork))
  ENode tag children -> do
    ensure (maxExpandedWork limits >= 1) "binary expanded-work limit exceeded"
    built <- buildChildren limits nodes children [] 1 1
    case built of { (values, depth, work) -> Right (Parsed entry (VNode tag values) depth work) }

getNodes :: Limits -> Layout -> IntMap Symbol -> Read (IntMap Parsed)
getNodes limits (Layout _ symbolCount _ count _ _ edges _ _ _ nodeWidth symbolWidth) symbols =
  getNodesAt limits symbols symbolCount count nodeWidth symbolWidth 0 0 edges M.empty IM.empty

getNodesAt :: Limits -> IntMap Symbol -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Map Entry Int -> IntMap Parsed -> Read (IntMap Parsed)
getNodesAt limits symbols symbolCount count nodeWidth symbolWidth index nextSymbol remainingEdges keys nodes =
  if index == count
    then do
      checkRead (remainingEdges == 0) "binary edge count mismatch"
      checkRead (nextSymbol == symbolCount) "unused binary symbol table entries"
      returnRead nodes
    else do
      entry <- getEntry limits nodeWidth symbolWidth index symbolCount remainingEdges
      nextKeys <- case intern compareEntry entry index keys of
        Found _ -> failRead "duplicate binary structural node"
        Inserted updated -> returnRead updated
      followingSymbol <- case entry of
        EText symbol -> do
          checkRead (symbol == nextSymbol) "noncanonical binary symbol first-use order"
          returnRead (nextSymbol + 1)
        _ -> returnRead nextSymbol
      parsed <- liftEither (buildParsed limits symbols nodes entry)
      let nextNodes = IM.insert index parsed nodes
          nextEdges = remainingEdges - entryEdges entry
      seq
        nextKeys
        ( seq
            nextNodes
            ( seq
                nextEdges
                ( getNodesAt
                    limits
                    symbols
                    symbolCount
                    count
                    nodeWidth
                    symbolWidth
                    (index + 1)
                    followingSymbol
                    nextEdges
                    nextKeys
                    nextNodes
                )
            )
        )

getRoots :: Limits -> IntMap Parsed -> Int -> Int -> Read [Int]
getRoots limits nodes width count = getRootsAt limits nodes width count 0 []

getRootsAt :: Limits -> IntMap Parsed -> Int -> Int -> Int -> [Int] -> Read [Int]
getRootsAt limits nodes width remaining work roots =
  if remaining == 0
    then returnRead (reverse roots)
    else do
      index <- getBits width
      case IM.lookup index nodes of
        Nothing -> failRead "binary root reference out of range"
        Just root -> do
          checkRead (parsedWork root <= maxExpandedWork limits - work) "binary expanded root-work limit exceeded"
          let nextWork = work + parsedWork root
          seq nextWork (getRootsAt limits nodes width (remaining - 1) nextWork (index : roots))

data CanonicalTask = WalkIds [Int] | CloseId Int

canonicalGraph :: IntMap Parsed -> Int -> [Int] -> Either String ()
canonicalGraph nodes count roots = canonicalTasks nodes count 0 [WalkIds roots]

canonicalTasks :: IntMap Parsed -> Int -> Int -> [CanonicalTask] -> Either String ()
canonicalTasks nodes count next tasks = case tasks of
  [] -> ensure (next == count) "unused binary node table entries"
  task : rest -> case task of
    CloseId index ->
      if index /= next
        then Left "noncanonical binary node postorder"
        else canonicalTasks nodes count (next + 1) rest
    WalkIds references -> case references of
      [] -> canonicalTasks nodes count next rest
      index : more ->
        if index < next
          then canonicalTasks nodes count next (WalkIds more : rest)
          else case IM.lookup index nodes of
            Nothing -> Left "binary graph contains an absent node"
            Just parsed -> case parsedEntry parsed of
              ENode _ children ->
                canonicalTasks
                  nodes
                  count
                  next
                  (WalkIds children : CloseId index : WalkIds more : rest)
              _ -> canonicalTasks nodes count next (CloseId index : WalkIds more : rest)

collectRoots :: IntMap Parsed -> [Int] -> [Value] -> Either String [Value]
collectRoots nodes roots values = case roots of
  [] -> Right (reverse values)
  index : rest -> case IM.lookup index nodes of
    Nothing -> Left "binary root has no decoded node"
    Just parsed -> collectRoots nodes rest (parsedValue parsed : values)

collectDenseRoots :: V.IndexVec DecodeId Parsed -> [Int] -> [Value] -> Either String [Value]
collectDenseRoots nodes roots values = case roots of
  [] -> Right (reverse values)
  index : rest -> case denseLookup nodes index of
    Nothing -> Left "binary root has no decoded node"
    Just parsed -> collectDenseRoots nodes rest (parsedValue parsed : values)

collectGraphRoots :: Graph -> [Int] -> [Value] -> Either String [Value]
collectGraphRoots graph roots values = case graph of
  Graph _ nodes _ -> collectRoots nodes roots values
  DenseGraph _ inputs _ -> collectDenseRoots (denseMaterialize (V.toList inputs)) roots values

decode :: Limits -> Int -> ByteArray -> IO (Either String [Value])
decode limits schema bytes =
  catchIOError
    (decodeChecked limits schema bytes)
    (\error -> ioReturn (Left ("binary decode IO failure: " ++ textFromChars (ioeGetErrorString error))))

decodeChecked :: Limits -> Int -> ByteArray -> IO (Either String [Value])
decodeChecked limits schema bytes = do
  graph <- decodeGraphChecked [] (expandedLimits limits) schema bytes
  ioReturn (bindEither graph (\value -> collectGraphRoots value (graphRoots value) []))

decodeGraph :: Limits -> Int -> ByteArray -> IO (Either String Graph)
decodeGraph = decodeGraphWithText []

-- Node summaries still use the original per-root limit. Only the
-- root-section sum uses aggregate, before any Graph reaches an adapter.
decodeGraphRootBounded :: Limits -> Int -> Int -> ByteArray -> IO (Either String Graph)
decodeGraphRootBounded limits aggregate schema bytes =
  catchIOError
    ( decodeGraphAfterHeaderRootBounded
        []
        limits
        aggregate
        schema
        (\_ _ -> ioReturn (Right ()))
        bytes
    )
    (\error -> ioReturn (Left ("binary decode IO failure: " ++ textFromChars (ioeGetErrorString error))))

decodeGraphWithText :: [String] -> Limits -> Int -> ByteArray -> IO (Either String Graph)
decodeGraphWithText hints limits schema bytes =
  catchIOError
    (decodeGraphChecked hints limits schema bytes)
    (\error -> ioReturn (Left ("binary decode IO failure: " ++ textFromChars (ioeGetErrorString error))))

-- The header bounds the complete input, including its four-byte checksum
-- field. Check integrity before allocating symbol or node tables. Public
-- prefix checksums can also operate on a portion of a larger byte array.
checkedGraphTables :: [String] -> Limits -> Int -> ByteArray -> Int -> Layout -> Int -> IO (Either String Graph)
checkedGraphTables hints limits aggregate bytes size geometry expectedCRC =
  seq
    hints
    ( do
        actualLen <- lengthByteArray bytes
        actual <- if size >= 80 && size == actualLen then byteArrayCRC32 bytes 76 4 else checksum bytes size
        if actual /= expectedCRC
          then ioReturn (Left "binary checksum mismatch")
          else decodeGraphTables hints limits aggregate bytes geometry
    )

decodeGraphChecked :: [String] -> Limits -> Int -> ByteArray -> IO (Either String Graph)
decodeGraphChecked hints limits schema bytes =
  decodeGraphAfterHeader hints limits schema (\_ _ -> ioReturn (Right ())) bytes

-- A schema can reject from bounded framing before CRC/table allocation.
-- Passing the gate still runs the ordinary checksum and canonical graph reader.
decodeGraphWithGate ::
  Limits ->
  Int ->
  (ByteArray -> Layout -> IO (Either String ())) ->
  ByteArray ->
  IO (Either String Graph)
decodeGraphWithGate limits schema gate bytes =
  catchIOError
    (decodeGraphAfterHeader [] limits schema gate bytes)
    (\error -> ioReturn (Left ("binary decode IO failure: " ++ textFromChars (ioeGetErrorString error))))

-- The geometry comes from getHeader. A short symbol has a one-byte length.
firstShortTextMatches :: ByteArray -> Layout -> String -> IO Bool
firstShortTextMatches bytes (Layout _ count section _ _ _ _ _ _ _ _ _) expected =
  let n = stringLength expected
   in if count == 0 || n >= 128 || section < n + 1
        then ioReturn False
        else do
          size <- readByteArray bytes 80
          if size == n then sameAscii bytes 81 expected n 0 else ioReturn False

decodeGraphAfterHeader hints limits schema gate bytes =
  decodeGraphAfterHeaderRootBounded hints limits (maxExpandedWork limits) schema gate bytes

decodeGraphAfterHeaderRootBounded ::
  [String] ->
  Limits ->
  Int ->
  Int ->
  (ByteArray -> Layout -> IO (Either String ())) ->
  ByteArray ->
  IO (Either String Graph)
decodeGraphAfterHeaderRootBounded hints limits aggregate schema gate bytes =
  if not (validLimits limits)
    then ioReturn (Left "invalid binary codec limits")
    else
      if not (validRootBudget aggregate)
        then ioReturn (Left "invalid binary root-work budget")
        else
          if schema < 0 || schema > 2147483647
            then ioReturn (Left "binary schema ID out of range")
            else do
              size <- lengthByteArray bytes
              if size < 80 || size > maxBytes limits
                then ioReturn (Left "binary file byte limit exceeded or truncated header")
                else do
                  recognized <- hasMagic bytes
                  if not recognized
                    then ioReturn (Left "binary magic mismatch")
                    else do
                      header <- readHeaderIO limits schema size bytes
                      case header of
                        Left message -> ioReturn (Left message)
                        Right (Header geometry expectedCRC) -> do
                          allowed <- gate bytes geometry
                          case allowed of
                            Left message -> ioReturn (Left message)
                            Right () -> checkedGraphTables hints limits aggregate bytes size geometry expectedCRC

decodeTables :: Limits -> ByteArray -> Layout -> IO (Either String [Value])
-- This low-level compatibility API accepts caller-supplied Layout values.
-- Keep its historical incremental checks and allocation behavior.
decodeTables limits bytes geometry = do
  let ordinary = expandedLimits limits
  graph <- decodeGraphTablesUsing decodeNodesAndRoots [] ordinary (maxExpandedWork ordinary) bytes geometry
  ioReturn (bindEither graph (\value -> collectGraphRoots value (graphRoots value) []))

-- Direct cursor-threading IO readers for dense graph decoding. Public Read
-- helpers and decodeTables keep their original wrappers unchanged while
-- sharing the exact bit extraction, error order and section-padding rules.
-- A single 1-slot IntArray bit-cursor eliminates per-field Either/tuple
-- boxing on the hot decode path while staying strictly inside Direct-IO.
natErrorMessage :: Int -> String
natErrorMessage code =
  if code == (0 - 1)
    then "truncated binary bitstream"
    else
      if code == (0 - 2)
        then "binary varint overflows 64 bits"
        else
          if code == (0 - 3)
            then "noncanonical binary varint"
            else "binary unsigned quantity exceeds its limit"

readNatVarLoopIO :: ByteArray -> IntArray -> Int -> Int -> Int -> Int -> Int -> IO Int
readNatVarLoopIO bytes posRef position end bound index result =
  if 8 > end - position
    then ioReturn (0 - 1)
    else do
      byte <- readByteBitsIO bytes position
      let nextPos = position + 8; payload = andInt byte 127; continuing = andInt byte 128 /= 0
      seq
        nextPos
        ( seq
            payload
            ( if not (index < 9 || (not continuing && payload <= 1))
                then ioReturn (0 - 2)
                else
                  if not (continuing || index == 0 || payload /= 0)
                    then ioReturn (0 - 3)
                    else
                      if index == 9
                        then do
                          writeIntArray posRef 0 nextPos
                          ioReturn (0 - 4)
                        else
                          let shiftAmt = index * 7
                           in seq
                                shiftAmt
                                ( let shifted = shiftLInt payload shiftAmt
                                   in seq
                                        shifted
                                        ( let next = orInt result shifted; nextIndex = index + 1
                                           in seq
                                                next
                                                ( seq
                                                    nextIndex
                                                    ( if continuing
                                                        then readNatVarLoopIO bytes posRef nextPos end bound nextIndex next
                                                        else do
                                                          writeIntArray posRef 0 nextPos
                                                          if next >= 0 && next <= bound then ioReturn next else ioReturn (0 - 4)
                                                    )
                                                )
                                        )
                                )
            )
        )

readNatAtIO :: ByteArray -> IntArray -> Int -> Int -> Int -> IO Int
readNatAtIO bytes posRef position end bound =
  if 8 > end - position
    then ioReturn (0 - 1)
    else do
      byte <- readByteBitsIO bytes position
      let nextPos = position + 8
      seq
        nextPos
        ( if byte < 128
            then do
              writeIntArray posRef 0 nextPos
              if byte <= bound then ioReturn byte else ioReturn (0 - 4)
            else
              let payload = andInt byte 127
               in seq payload (readNatVarLoopIO bytes posRef nextPos end bound 1 payload)
        )

readVarIO :: ByteArray -> Int -> Int -> Int -> Int -> IO (Either String (Int, Int))
readVarIO bytes position end index result =
  if 8 > end - position
    then ioReturn (Left "truncated binary bitstream")
    else do
      byte <- readByteBitsIO bytes position
      let nextPos = position + 8
      seq
        nextPos
        ( if index == 0 && byte < 128
            then ioReturn (Right (byte, nextPos))
            else
              let payload = andInt byte 127; continuing = andInt byte 128 /= 0
               in seq
                    payload
                    ( if not (index < 9 || (not continuing && payload <= 1))
                        then ioReturn (Left "binary varint overflows 64 bits")
                        else
                          if not (continuing || index == 0 || payload /= 0)
                            then ioReturn (Left "noncanonical binary varint")
                            else
                              let shiftAmt = index * 7
                               in seq
                                    shiftAmt
                                    ( let shifted = shiftLInt payload shiftAmt
                                       in seq
                                            shifted
                                            ( let next = orInt result shifted; nextIndex = index + 1
                                               in seq
                                                    next
                                                    ( seq
                                                        nextIndex
                                                        ( if continuing
                                                            then readVarIO bytes nextPos end nextIndex next
                                                            else ioReturn (Right (next, nextPos))
                                                        )
                                                    )
                                            )
                                    )
                    )
        )

finishSectionIO :: ByteArray -> Int -> Int -> IO (Either String ())
finishSectionIO bytes position end =
  let remaining = end - position
   in seq
        remaining
        ( if not (remaining < 8)
            then ioReturn (Left "binary section length/count mismatch")
            else
              if remaining < 0 || remaining > 64
                then ioReturn (Left "truncated binary bitstream")
                else
                  if remaining == 0
                    then ioReturn (Right ())
                    else do
                      padding <- readBitsRawIO bytes position remaining
                      if padding == 0 then ioReturn (Right ()) else ioReturn (Left "nonzero binary section padding")
        )

runSectionIO ::
  forall a.
  ByteArray ->
  Int ->
  Int ->
  (Int -> Int -> IO (Either String (a, Int))) ->
  IO (Either String a)
runSectionIO bytes offset size action =
  let start = offset * 8; end = (offset + size) * 8
   in seq
        start
        ( seq
            end
            ( do
                parsed <- action start end
                case parsed of
                  Left message -> ioReturn (Left message)
                  Right (value, afterPos) -> do
                    done <- finishSectionIO bytes afterPos end
                    case done of
                      Left message -> ioReturn (Left message)
                      Right () -> ioReturn (Right value)
            )
        )

readUtf8WithIO :: ByteArray -> Int -> Int -> [String] -> Int -> IO (Either String String)
readUtf8WithIO bytes position end hints size =
  if position < 0 || position > end || andInt position 7 /= 0 || size < 0 || size > unsignedShiftRInt (end - position) 3
    then case getUtf8At size [] of
      Read parse -> do
        res <- parse (Cursor bytes position end)
        case res of
          Left message -> ioReturn (Left message)
          Right (value, _) -> ioReturn (Right value)
    else
      let start = unsignedShiftRInt position 3; stop = start + size
       in seq
            start
            ( seq
                stop
                ( case find (\hint -> stringLength hint == size) hints of
                    Just hint -> do
                      matches <- sameAscii bytes start hint size 0
                      if matches then ioReturn (Right hint) else readUtf8StrictIO bytes start stop
                    Nothing -> readUtf8StrictIO bytes start stop
                )
            )

getSymbolsIO ::
  [String] ->
  Limits ->
  ByteArray ->
  IntArray ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Map String Int ->
  [Symbol] ->
  IO (Either String ([Symbol], Int))
getSymbolsIO hints limits bytes posRef position end count index total names symbols =
  if index == count
    then ioReturn (Right (reverse symbols, position))
    else do
      size <- readNatAtIO bytes posRef position end (maxSymbolBytes limits)
      if size < 0
        then ioReturn (Left (natErrorMessage size))
        else do
          pos1 <- readIntArray posRef 0
          let remaining = end - pos1
          seq
            remaining
            ( if not (remaining >= 0 && size <= unsignedShiftRInt remaining 3)
                then ioReturn (Left "truncated binary symbol")
                else
                  if not (size <= maxTotalSymbolBytes limits - total)
                    then ioReturn (Left "binary total symbol byte limit exceeded")
                    else do
                      textResult <- readUtf8WithIO bytes pos1 end hints size
                      case textResult of
                        Left message -> ioReturn (Left message)
                        Right text -> case intern compareString text index names of
                          Found _ -> ioReturn (Left "duplicate binary symbol")
                          Inserted nextNames ->
                            let pos2 = pos1 + shiftLInt size 3
                                nextTotal = total + size
                                nextIndex = index + 1
                                nextSymbols = Symbol text size : symbols
                             in seq
                                  pos2
                                  ( seq
                                      nextTotal
                                      ( seq
                                          nextNames
                                          ( seq
                                              nextSymbols
                                              ( seq
                                                  nextIndex
                                                  (getSymbolsIO hints limits bytes posRef pos2 end count nextIndex nextTotal nextNames nextSymbols)
                                              )
                                          )
                                      )
                                  )
            )

readChildIdsCursorIO :: ByteArray -> IntArray -> Int -> Int -> Int -> Int -> Int -> [Int] -> IO (Either String [Int])
readChildIdsCursorIO bytes posRef position end width parent remaining acc =
  if remaining == 0
    then do
      writeIntArray posRef 0 position
      ioReturn (Right (reverse acc))
    else
      if width < 0 || width > 64 || width > end - position
        then ioReturn (Left "truncated binary bitstream")
        else do
          index <- readBitsRawIO bytes position width
          if not (index < parent)
            then ioReturn (Left "binary node has a forward, cyclic, or out-of-range reference")
            else
              let nextPos = position + width; nextRem = remaining - 1; nextAcc = index : acc
               in seq
                    nextPos
                    ( seq
                        nextRem
                        ( seq
                            nextAcc
                            (readChildIdsCursorIO bytes posRef nextPos end width parent nextRem nextAcc)
                        )
                    )

readNodeChildrenAfterArityIO :: ByteArray -> IntArray -> Int -> Int -> Int -> Int -> Int -> Int -> IO (Either String Entry)
readNodeChildrenAfterArityIO bytes posRef pos3 end nodeWidth parent tag arity =
  let remaining = end - pos3
   in seq
        remaining
        ( if not (arity <= remaining / nodeWidth)
            then ioReturn (Left "truncated binary child references")
            else case arity of
              0 -> do
                writeIntArray posRef 0 pos3
                ioReturn (Right (ENode tag []))
              1 ->
                if nodeWidth < 0 || nodeWidth > 64 || nodeWidth > remaining
                  then ioReturn (Left "truncated binary bitstream")
                  else do
                    a <- readBitsRawIO bytes pos3 nodeWidth
                    if not (a < parent)
                      then ioReturn (Left "binary node has a forward, cyclic, or out-of-range reference")
                      else do
                        let pos4 = pos3 + nodeWidth
                        seq pos4 (writeIntArray posRef 0 pos4)
                        ioReturn (Right (ENode tag [a]))
              2 ->
                if nodeWidth < 0 || nodeWidth > 64 || nodeWidth > remaining
                  then ioReturn (Left "truncated binary bitstream")
                  else do
                    a <- readBitsRawIO bytes pos3 nodeWidth
                    if not (a < parent)
                      then ioReturn (Left "binary node has a forward, cyclic, or out-of-range reference")
                      else
                        let pos4 = pos3 + nodeWidth
                         in seq
                              pos4
                              ( if nodeWidth > end - pos4
                                  then ioReturn (Left "truncated binary bitstream")
                                  else do
                                    b <- readBitsRawIO bytes pos4 nodeWidth
                                    if not (b < parent)
                                      then ioReturn (Left "binary node has a forward, cyclic, or out-of-range reference")
                                      else do
                                        let pos5 = pos4 + nodeWidth
                                        seq pos5 (writeIntArray posRef 0 pos5)
                                        ioReturn (Right (ENode tag [a, b]))
                              )
              3 ->
                if nodeWidth < 0 || nodeWidth > 64 || nodeWidth > remaining
                  then ioReturn (Left "truncated binary bitstream")
                  else do
                    a <- readBitsRawIO bytes pos3 nodeWidth
                    if not (a < parent)
                      then ioReturn (Left "binary node has a forward, cyclic, or out-of-range reference")
                      else
                        let pos4 = pos3 + nodeWidth
                         in seq
                              pos4
                              ( if nodeWidth > end - pos4
                                  then ioReturn (Left "truncated binary bitstream")
                                  else do
                                    b <- readBitsRawIO bytes pos4 nodeWidth
                                    if not (b < parent)
                                      then ioReturn (Left "binary node has a forward, cyclic, or out-of-range reference")
                                      else
                                        let pos5 = pos4 + nodeWidth
                                         in seq
                                              pos5
                                              ( if nodeWidth > end - pos5
                                                  then ioReturn (Left "truncated binary bitstream")
                                                  else do
                                                    c <- readBitsRawIO bytes pos5 nodeWidth
                                                    if not (c < parent)
                                                      then ioReturn (Left "binary node has a forward, cyclic, or out-of-range reference")
                                                      else do
                                                        let pos6 = pos5 + nodeWidth
                                                        seq pos6 (writeIntArray posRef 0 pos6)
                                                        ioReturn (Right (ENode tag [a, b, c]))
                                              )
                              )
              _ -> do
                childrenResult <- readChildIdsCursorIO bytes posRef pos3 end nodeWidth parent arity []
                case childrenResult of
                  Left message -> ioReturn (Left message)
                  Right children -> ioReturn (Right (ENode tag children))
        )

readNodeAfterTagIO :: ByteArray -> IntArray -> Int -> Int -> Int -> Int -> Int -> Int -> IO (Either String Entry)
readNodeAfterTagIO bytes posRef pos2 end nodeWidth parent remainingEdges tag =
  if 8 > end - pos2
    then ioReturn (Left "truncated binary bitstream")
    else do
      ab <- readByteBitsIO bytes pos2
      if ab < 128
        then
          if ab <= remainingEdges
            then let pos3 = pos2 + 8 in seq pos3 (readNodeChildrenAfterArityIO bytes posRef pos3 end nodeWidth parent tag ab)
            else ioReturn (Left "binary unsigned quantity exceeds its limit")
        else do
          arity <- readNatVarLoopIO bytes posRef (pos2 + 8) end remainingEdges 1 (andInt ab 127)
          if arity < 0
            then ioReturn (Left (natErrorMessage arity))
            else do
              pos3 <- readIntArray posRef 0
              readNodeChildrenAfterArityIO bytes posRef pos3 end nodeWidth parent tag arity

readNodeEntryCursorIO :: ByteArray -> IntArray -> Int -> Int -> Int -> Int -> Int -> IO (Either String Entry)
readNodeEntryCursorIO bytes posRef pos1 end nodeWidth parent remainingEdges =
  if 8 > end - pos1
    then ioReturn (Left "truncated binary bitstream")
    else do
      tb <- readByteBitsIO bytes pos1
      if tb < 128
        then
          let pos2 = pos1 + 8 in seq pos2 (readNodeAfterTagIO bytes posRef pos2 end nodeWidth parent remainingEdges tb)
        else do
          tag <- readNatVarLoopIO bytes posRef (pos1 + 8) end 2147483647 1 (andInt tb 127)
          if tag < 0
            then ioReturn (Left (natErrorMessage tag))
            else do
              pos2 <- readIntArray posRef 0
              readNodeAfterTagIO bytes posRef pos2 end nodeWidth parent remainingEdges tag

readEntryCursorIO :: ByteArray -> IntArray -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> IO (Either String Entry)
readEntryCursorIO bytes posRef position end nodeWidth symbolWidth parent symbols remainingEdges =
  if end - position >= 18
    then do
      -- Most entries start with a two-bit node marker, followed by a
      -- single-byte tag and arity. Test the marker and both continuation
      -- bits (9 and 17) in the same section-bounded read.
      header <- readMediumBitsIO bytes position 18
      if andInt header 131587 == 3
        then
          let tag = andInt (unsignedShiftRInt header 2) 127
              arity = unsignedShiftRInt header 10
           in if arity <= remainingEdges
                then
                  let pos3 = position + 18
                   in seq tag (seq pos3 (readNodeChildrenAfterArityIO bytes posRef pos3 end nodeWidth parent tag arity))
                else ioReturn (Left "binary unsigned quantity exceeds its limit")
        else readEntryOfKindIO bytes posRef position end nodeWidth symbolWidth parent symbols remainingEdges (andInt header 3)
    else
      if 2 > end - position
        then ioReturn (Left "truncated binary bitstream")
        else do
          kind <- readSmallBitsIO bytes position 2
          readEntryOfKindIO bytes posRef position end nodeWidth symbolWidth parent symbols remainingEdges kind

readEntryOfKindIO :: ByteArray -> IntArray -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> IO (Either String Entry)
readEntryOfKindIO bytes posRef position end nodeWidth symbolWidth parent symbols remainingEdges kind = do
  let pos1 = position + 2
  seq
    pos1
    ( if kind == 3
        then readNodeEntryCursorIO bytes posRef pos1 end nodeWidth parent remainingEdges
        else
          if kind == 2
            then
              if symbolWidth < 0 || symbolWidth > 64 || symbolWidth > end - pos1
                then ioReturn (Left "truncated binary bitstream")
                else do
                  symbol <- readBitsRawIO bytes pos1 symbolWidth
                  if not (symbol < symbols)
                    then ioReturn (Left "binary symbol reference out of range")
                    else do
                      let pos2 = pos1 + symbolWidth
                      seq pos2 (writeIntArray posRef 0 pos2)
                      ioReturn (Right (EText symbol))
            else
              if kind == 0
                then do
                  varResult <- readVarIO bytes pos1 end 0 0
                  case varResult of
                    Left message -> ioReturn (Left message)
                    Right (bits, pos2) -> do
                      writeIntArray posRef 0 pos2
                      let value = unzigzag bits
                      seq value (ioReturn (Right (EInt value)))
                else
                  if 64 > end - pos1
                    then ioReturn (Left "truncated binary bitstream")
                    else do
                      bits <- readBitsAtRawIO bytes pos1 64 0 0
                      let pos2 = pos1 + 64
                      seq pos2 (writeIntArray posRef 0 pos2)
                      ioReturn (Right (EBits bits))
    )

decodeGraphTables :: [String] -> Limits -> Int -> ByteArray -> Layout -> IO (Either String Graph)
decodeGraphTables hints limits aggregate bytes geometry = case geometry of
  Layout _ symbolCount symbolLength _ _ _ _ _ _ _ _ _ -> do
    posRef <- newIntArray 1 0
    symbolResult <-
      runSectionIO
        bytes
        80
        symbolLength
        ( \start end ->
            getSymbolsIO (filter (\t -> stringLength t >= 256) (take 9 hints)) limits bytes posRef start end symbolCount 0 0 M.empty []
        )
    case symbolResult of
      Left message -> ioReturn (Left message)
      Right symbols -> decodeDenseNodesAndRoots limits aggregate bytes geometry symbols

decodeGraphTablesUsing ::
  (Limits -> Int -> ByteArray -> Layout -> IntMap Symbol -> IO (Either String Graph)) ->
  [String] ->
  Limits ->
  Int ->
  ByteArray ->
  Layout ->
  IO (Either String Graph)
decodeGraphTablesUsing decodeNodes hints limits aggregate bytes geometry = case geometry of
  Layout _ symbolCount symbolLength _ _ _ _ _ _ _ _ _ -> do
    symbolResult <- runSection bytes 80 symbolLength (getSymbolsWith (filter (\t -> stringLength t >= 256) (take 9 hints)) limits symbolCount 0 0 M.empty IM.empty)
    case symbolResult of
      Left message -> ioReturn (Left message)
      Right symbols -> decodeNodes limits aggregate bytes geometry symbols

decodeNodesAndRoots :: Limits -> Int -> ByteArray -> Layout -> IntMap Symbol -> IO (Either String Graph)
decodeNodesAndRoots limits aggregate bytes geometry symbols = case geometry of
  Layout _ _ _ nodeCount nodeOffset nodeLength _ rootCount rootOffset rootLength nodeWidth _ -> do
    nodeResult <- runSection bytes nodeOffset nodeLength (getNodes limits geometry symbols)
    case nodeResult of
      Left message -> ioReturn (Left message)
      Right nodes -> do
        rootResult <- runSection bytes rootOffset rootLength (getRoots (withExpandedWork limits aggregate) nodes nodeWidth rootCount)
        case rootResult of
          Left message -> ioReturn (Left message)
          Right roots ->
            ioReturn
              ( do
                  canonicalGraph nodes nodeCount roots
                  Right (Graph (indexesText limits) nodes roots)
              )

-- The verified wire layout supplies exact dense slots. Keep the mutable
-- builder inside decoding and publish only its frozen, checked snapshot.
-- Non-text nodes omit the empty String slot (saving one word per node while
-- preserving unboxed/shared small Int depth and work fields).
data DenseInput
  = DenseNode !Entry !Int !Int
  | DenseText !Entry !Int !Int String

denseInputEntry :: DenseInput -> Entry
denseInputEntry node = case node of
  DenseNode entry _ _ -> entry
  DenseText entry _ _ _ -> entry

denseInputDepth :: DenseInput -> Int
denseInputDepth node = case node of
  DenseNode _ depth _ -> depth
  DenseText _ depth _ _ -> depth

denseInputWork :: DenseInput -> Int
denseInputWork node = case node of
  DenseNode _ _ work -> work
  DenseText _ _ work _ -> work

-- Keep every read of one entry and its write in the same world-state
-- action, rather than crossing the IO boundary for each child edge.
denseChildrenMeta :: forall s. Limits -> V.FixedBuilder s DecodeId DenseInput -> [Int] -> Int -> Int -> ST s (Either String (Int, Int))
denseChildrenMeta limits nodes children depth work = case children of
  [] -> stReturn (Right (depth, work))
  index : rest ->
    stBind
      (V.fixedGet nodes (V.fromInt index))
      ( \checked ->
          let childDepth = denseInputDepth checked; childWork = denseInputWork checked
           in if childWork > maxExpandedWork limits - work
                then stReturn (Left "binary expanded-work limit exceeded")
                else
                  let nextDepth = max depth (childDepth + 1); nextWork = work + childWork
                   in if nextDepth > maxDepth limits
                        then stReturn (Left "binary graph depth limit exceeded")
                        else seq nextDepth (seq nextWork (denseChildrenMeta limits nodes rest nextDepth nextWork))
      )

-- Each canonical EText consumes one symbol, in first-use order. The plan
-- constructs this order directly. The disk reader checks it against the
-- encoded symbol index before inserting, including on duplicate entries.
denseInsert :: forall s. Limits -> [Symbol] -> V.FixedBuilder s DecodeId DenseInput -> Int -> Entry -> ST s (Either String ())
denseInsert limits symbols nodes index entry =
  let maxWork = maxExpandedWork limits
      maxD = maxDepth limits
      writeNode depth work =
        seq
          depth
          ( seq
              work
              ( stBind
                  (V.fixedSet nodes (V.fromInt index) (DenseNode entry depth work))
                  (\_ -> stReturn (Right ()))
              )
          )
   in case entry of
        EInt _ -> if maxWork < 1 then stReturn (Left "binary expanded-work limit exceeded") else writeNode 1 1
        EBits _ -> if maxWork < 1 then stReturn (Left "binary expanded-work limit exceeded") else writeNode 1 1
        EText _ -> case symbols of
          [] -> stReturn (Left "binary symbol reference has no symbol")
          Symbol text size : _ ->
            let textWork = textOccurrenceWork limits size
             in if textWork >= maxWork
                  then stReturn (Left "binary expanded-work limit exceeded")
                  else
                    let work = 1 + textWork
                     in seq
                          work
                          ( stBind
                              (V.fixedSet nodes (V.fromInt index) (DenseText entry 1 work text))
                              (\_ -> stReturn (Right ()))
                          )
        ENode _ children ->
          if maxWork < 1
            then stReturn (Left "binary expanded-work limit exceeded")
            else case children of
              [] -> writeNode 1 1
              [a] ->
                stBind
                  (V.fixedGet nodes (V.fromInt a))
                  ( \ca ->
                      let da = denseInputDepth ca; wa = denseInputWork ca
                       in if wa > maxWork - 1
                            then stReturn (Left "binary expanded-work limit exceeded")
                            else
                              let d = da + 1; w = 1 + wa
                               in if d > maxD
                                    then stReturn (Left "binary graph depth limit exceeded")
                                    else writeNode d w
                  )
              [a, b] ->
                stBind
                  (V.fixedGet nodes (V.fromInt a))
                  ( \ca ->
                      let da = denseInputDepth ca; wa = denseInputWork ca
                       in if wa > maxWork - 1
                            then stReturn (Left "binary expanded-work limit exceeded")
                            else
                              let d1 = da + 1; w1 = 1 + wa
                               in if d1 > maxD
                                    then stReturn (Left "binary graph depth limit exceeded")
                                    else
                                      stBind
                                        (V.fixedGet nodes (V.fromInt b))
                                        ( \cb ->
                                            let db = denseInputDepth cb; wb = denseInputWork cb
                                             in if wb > maxWork - w1
                                                  then stReturn (Left "binary expanded-work limit exceeded")
                                                  else
                                                    let d2 = max d1 (db + 1); w2 = w1 + wb
                                                     in if d2 > maxD
                                                          then stReturn (Left "binary graph depth limit exceeded")
                                                          else writeNode d2 w2
                                        )
                  )
              _ ->
                stBind
                  (denseChildrenMeta limits nodes children 1 1)
                  ( \measured -> case measured of
                      Left message -> stReturn (Left message)
                      Right (depth, work) -> writeNode depth work
                  )

denseChildren :: forall s. V.Builder s DecodeId Parsed -> [Int] -> [Value] -> ST s [Value]
denseChildren nodes children acc = case children of
  [] -> stReturn (reverse acc)
  index : rest ->
    stBind
      (V.get nodes (V.fromInt index))
      ( \child ->
          seq child (denseChildren nodes rest (parsedValue child : acc))
      )

denseFill :: forall s. V.Builder s DecodeId Parsed -> Int -> [DenseInput] -> ST s ()
denseFill nodes index entries = case entries of
  [] -> stReturn ()
  item : rest ->
    let entry = denseInputEntry item
        depth = denseInputDepth item
        work = denseInputWork item
        finish value =
          stBind
            (V.set nodes (V.fromInt index) (Parsed entry value depth work))
            ( \_ ->
                denseFill nodes (index + 1) rest
            )
     in case item of
          DenseText _ _ _ text -> finish (VText text)
          DenseNode _ _ _ -> case entry of
            EInt n -> finish (VInt n)
            EBits n -> finish (VBits n)
            EText _ -> finish (VText "")
            ENode tag children -> stBind (denseChildren nodes children []) (\values -> finish (VNode tag values))

denseMaterialize :: [DenseInput] -> V.IndexVec DecodeId Parsed
denseMaterialize entries =
  runST
    ( stBind
        (V.filled (length entries) (panic "uninitialized binary graph node"))
        ( \nodes ->
            stBind (denseFill nodes 0 entries) (\_ -> V.freeze nodes)
        )
    )

-- Retain a frame only while descending into fresh children. Scalar
-- leaves, empty constructors and shared subgraphs need no pending work.
canonicalDense :: V.IndexVec DecodeId DenseInput -> [Int] -> Either String ()
canonicalDense nodes roots =
  let close next index siblings stack =
        if index /= next
          then Left "noncanonical binary node postorder"
          else visit (next + 1) siblings stack
      visit next references stack = case references of
        [] -> case stack of
          [] -> ensure (next == V.count nodes) "unused binary node table entries"
          (index, siblings) : rest -> close next index siblings rest
        index : more ->
          if index < next
            then visit next more stack
            else case denseLookup nodes index of
              Nothing -> Left "binary graph contains an absent node"
              Just item -> case denseInputEntry item of
                ENode _ children@(_ : _) -> visit next children ((index, more) : stack)
                _ -> close next index more stack
   in visit 0 roots []

-- Every child was checked to precede this entry. At newestChild + 1 the
-- constructor is necessarily fresh, so the dense slot itself is its index.
-- Later occurrences must check that slot *and* the ordinary full-key index.
-- Symbol IDs below nextSymbol have already appeared exactly once, in order.
-- Keep the first node ID per hash in a bounded directory. Slots never
-- change owners. Distinct entries sharing a slot use the ordinary full
-- key index, including its balanced collision buckets. A hit always
-- checks the complete node in the already initialized dense prefix.
internDecodedEntry ::
  V.FixedBuilder IOWorld DecodeId DenseInput ->
  IntArray ->
  Int ->
  Int ->
  Int ->
  Entry ->
  NodeIndex ->
  IO (Either Int NodeIndex)
internDecodedEntry builder directory mask index nextSymbol entry keys = case entry of
  EText symbol -> ioReturn (if symbol < nextSymbol then Left symbol else Right keys)
  _ ->
    let child = newestChild entry
        ordinal = child + 1
        ordinary = do
          let hash = entryHash entry
              slot = andInt (xorInt hash (unsignedShiftRInt hash 32)) mask
          old <- readIntArray directory slot
          if old < 0
            then do
              writeIntArray directory slot index
              ioReturn (Right keys)
            else do
              prior <- stToIO (V.fixedGet builder (V.fromInt old))
              ioReturn (if compareEntry (denseInputEntry prior) entry == 0 then Left old else internNodeInsert entry index keys)
     in if child < 0
          then ordinary
          else
            if ordinal == index
              then ioReturn (Right keys)
              else do
                prior <- stToIO (V.fixedGet builder (V.fromInt ordinal))
                if compareEntry (denseInputEntry prior) entry == 0 then ioReturn (Left ordinal) else ordinary

getDenseNodesIO ::
  IntArray ->
  Int ->
  Limits ->
  [Symbol] ->
  V.FixedBuilder IOWorld DecodeId DenseInput ->
  IntArray ->
  ByteArray ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  NodeIndex ->
  IO (Either String ((), Int))
getDenseNodesIO directory mask limits symbols builder posRef bytes position end symbolCount count nodeWidth symbolWidth index nextSymbol remainingEdges keys =
  if index == count
    then
      if remainingEdges /= 0
        then ioReturn (Left "binary edge count mismatch")
        else
          if nextSymbol /= symbolCount
            then ioReturn (Left "unused binary symbol table entries")
            else ioReturn (Right ((), position))
    else do
      entryResult <- readEntryCursorIO bytes posRef position end nodeWidth symbolWidth index symbolCount remainingEdges
      case entryResult of
        Left message -> ioReturn (Left message)
        Right entry -> do
          interned <- internDecodedEntry builder directory mask index nextSymbol entry keys
          case interned of
            Left _ -> ioReturn (Left "duplicate binary structural node")
            Right nextKeys -> do
              nextPos <- readIntArray posRef 0
              let nextEdges = remainingEdges - entryEdges entry
                  step followingSymbol pending = do
                    stored <- stToIO (denseInsert limits symbols builder index entry)
                    case stored of
                      Left message -> ioReturn (Left message)
                      Right _ ->
                        let nextIndex = index + 1
                         in seq
                              nextKeys
                              ( seq
                                  followingSymbol
                                  ( seq
                                      nextEdges
                                      ( seq
                                          nextIndex
                                          ( seq
                                              nextPos
                                              ( getDenseNodesIO
                                                  directory
                                                  mask
                                                  limits
                                                  pending
                                                  builder
                                                  posRef
                                                  bytes
                                                  nextPos
                                                  end
                                                  symbolCount
                                                  count
                                                  nodeWidth
                                                  symbolWidth
                                                  nextIndex
                                                  followingSymbol
                                                  nextEdges
                                                  nextKeys
                                              )
                                          )
                                      )
                                  )
                              )
              case entry of
                EText symbol ->
                  if symbol /= nextSymbol
                    then ioReturn (Left "noncanonical binary symbol first-use order")
                    else step (nextSymbol + 1) (tail symbols)
                _ -> step nextSymbol symbols

getDenseRootsIO ::
  Limits ->
  V.IndexVec DecodeId DenseInput ->
  ByteArray ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  [Int] ->
  IO (Either String ([Int], Int))
getDenseRootsIO limits nodes bytes position end width remaining work roots =
  if remaining == 0
    then ioReturn (Right (reverse roots, position))
    else
      if width < 0 || width > 64 || width > end - position
        then ioReturn (Left "truncated binary bitstream")
        else do
          index <- readBitsRawIO bytes position width
          let nextPos = position + width
          case denseLookup nodes index of
            Nothing -> ioReturn (Left "binary root reference out of range")
            Just node ->
              let rootWork = denseInputWork node
               in if not (rootWork <= maxExpandedWork limits - work)
                    then ioReturn (Left "binary expanded root-work limit exceeded")
                    else
                      let nextWork = work + rootWork; nextRem = remaining - 1; nextRoots = index : roots
                       in seq
                            nextWork
                            ( seq
                                nextPos
                                ( seq
                                    nextRem
                                    ( seq
                                        nextRoots
                                        (getDenseRootsIO limits nodes bytes nextPos end width nextRem nextWork nextRoots)
                                    )
                                )
                            )

decodeDenseNodesAndRoots :: Limits -> Int -> ByteArray -> Layout -> [Symbol] -> IO (Either String Graph)
decodeDenseNodesAndRoots limits aggregate bytes geometry symbols = case geometry of
  Layout _ symbolCount _ nodeCount nodeOffset nodeLength edges rootCount rootOffset rootLength nodeWidth symbolWidth -> do
    posRef <- newIntArray 1 0
    -- At most one MiB of temporary IDs. Only a fresh, fully decoded
    -- node can populate a slot, and the directory dies before return.
    let capacity n = if n >= nodeCount || n >= 131072 then n else capacity (n + n)
        size = capacity 1
        mask = size - 1
    directory <- newIntArray size (0 - 1)
    builder <- stToIO (V.fixedFilled nodeCount (panic "uninitialized binary graph node"))
    result <-
      runSectionIO
        bytes
        nodeOffset
        nodeLength
        ( \start end ->
            getDenseNodesIO directory mask limits symbols builder posRef bytes start end symbolCount nodeCount nodeWidth symbolWidth 0 0 edges emptyNodeIndex
        )
    case result of
      Left message -> ioReturn (Left message)
      Right _ -> do
        inputs <- stToIO (V.fixedFreeze builder)
        rootResult <-
          runSectionIO
            bytes
            rootOffset
            rootLength
            ( \start end ->
                getDenseRootsIO (withExpandedWork limits aggregate) inputs bytes start end nodeWidth rootCount 0 []
            )
        case rootResult of
          Left message -> ioReturn (Left message)
          Right roots ->
            ioReturn
              ( do
                  canonicalDense inputs roots
                  Right (DenseGraph (indexesText limits) inputs roots)
              )
