-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.StackMap
  ( RootKinds (..),
    emptyRootKinds,
    rootKindsOf,
    rootKindsForSites,
    Input,
    ordinaryInput,
    inputFunction,
    compilerInputs,
    rootKindsForInput,
    AllocaRange (..),
    emptyAllocaRange,
    hasAllocaRange,
    allocaRangeOf,
    CallSiteDesc (..),
    siteFrameBytes,
    siteSavedMask,
    siteHasFP,
    siteIsArm64,
    siteTransient,
    siteGcRegMask,
    sitePtrRegMask,
    siteGcSlots,
    sitePtrSlots,
    siteAllocaRange,
    CallSiteRecord (..),
    FunctionStackMapPlan (..),
    FunctionStackMap (..),
    StackMapSection (..),
    emptyStackMapSection,
    addFunctionStackMap,
    hasStackMaps,
    sortUniqueSlots,
    encodeArm64DenseReg,
    encodeArm64DenseMask,
    stackMapMagic,
    stackMapVersion,
    smAbiSysV64,
    smAbiWin64,
    smAbiDarwinArm64,
    smAbiLinuxAapcs64,
    fnFlagHasFP,
    fnFlagArm64,
    siteFlagOverflow,
    siteFlagTransient,
    siteFlagHasPtr,
    EncodedStackMap (..),
    encodeStackMapSection,
    objectWithStats,
    copyByteArraySlice,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.Binary (DataFixups (..), alignTo, putHalf, putWide, putWord)
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Verify as NativeVerify
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Locked #495 Phase 2 binary ABI constants ("MSM1", 0x4D534D31), matched 1:1
-- with runtime/mlf_stackmap.h:
--   MlfStackMapUnitHeader (32 B, 8B-aligned, unit_bytes % 8 == 0):
--     +0  u32 magic        = 0x4D534D31 ("MSM1")
--     +4  u16 version      = 1
--     +6  u16 target_abi   = 1 SysV64 | 2 Win64 | 3 DarwinArm64 | 4 LinuxAAPCS64
--     +8  u32 func_count
--     +12 u32 site_count
--     +16 u32 pool_bytes   (8B-aligned)
--     +20 u32 unit_bytes   (32 + func_count*24 + site_count*8 + pool_bytes)
--     +24 u64 reserved     = 0
--   MlfStackMapFunc (24 B):
--     +0  u64 fn_addr      (64-bit reloc to function symbol)
--     +8  u32 fn_size
--     +12 u32 frame_bytes_and_flags  (bits[23:0]=frame_bytes, bits[31:24]=func_flags)
--     +16 u16 saved_reg_mask         (x86_64: physical 1<<r; Arm64: bits 0..9 = X19..X28)
--     +18 u16 site_count
--     +20 u32 first_site
--   MlfStackMapSite (8 B, sorted strictly ascending by ret_off per function):
--     +0  u32 ret_off_and_flags      (bits[23:0]=ret_off, bits[31:24]=site_flags)
--     +4  u32 payload:
--           inline  (!OVERFLOW): bits[15:0]=inline_gc_mask, bits[23:16]=base_slot_word,
--                                bits[31:24]=compact_gc_reg_mask
--           overflow (OVERFLOW): 4B-aligned byte offset into pool[]
--   Overflow pool entry at pool_ptr + payload:
--     MlfStackMapOverflowHead (12 B):
--       +0 u16 gc_reg_mask, +2 u16 ptr_reg_mask, +4 u16 gc_slot_words,
--       +6 u16 ptr_slot_words, +8 u32 base_slot_word
--     Optional MlfStackMapTransientExt (8 B, present iff SITE_TRANSIENT):
--       +12 u32 transient_frame_bytes, +16 u16 transient_saved_mask, +18 u16 transient_flags
--     gc_bitmap[gc_slot_words]   (u32[] bitmaps, bit w*32+b => SP + (base_slot_word+w*32+b)*8)
--     ptr_bitmap[ptr_slot_words] (u32[] bitmaps, same base_slot_word)
stackMapMagic :: Int
stackMapMagic = 0x4D534D31

stackMapVersion :: Int
stackMapVersion = 1

smAbiSysV64 :: Int
smAbiSysV64 = 1

smAbiWin64 :: Int
smAbiWin64 = 2

smAbiDarwinArm64 :: Int
smAbiDarwinArm64 = 3

smAbiLinuxAapcs64 :: Int
smAbiLinuxAapcs64 = 4

fnFlagHasFP :: Int
fnFlagHasFP = 0x01

fnFlagArm64 :: Int
fnFlagArm64 = 0x02

siteFlagOverflow :: Int
siteFlagOverflow = 0x01

siteFlagTransient :: Int
siteFlagTransient = 0x02

siteFlagHasPtr :: Int
siteFlagHasPtr = 0x04

-- These are selector register numbers. Only exact MLF handles can be
-- updated. Aliases that may contain frozen bits must stay read-only.
data RootKinds = RootKinds !IntSet !IntSet !IntSet

emptyRootKinds :: RootKinds
emptyRootKinds = RootKinds IS.empty IS.empty IS.empty

lowIsDouble :: LowType -> Bool
lowIsDouble = sameType LF64

lowIsGcOrPtr :: LowType -> Bool
lowIsGcOrPtr ty = sameType ty LGc || sameType ty LPtr

-- Mirror Select.hs aliasOf exactly so alias equivalence classes match
-- post-Select virtual register IDs identically on X86_64 and Arm64.
aliasOfInst :: LowInst -> Maybe (Int, Int)
aliasOfInst i = case i of
  LCopy d _ (LReg v) -> Just (d, v)
  LUnary d dest (LBitcast src) (LReg v) ->
    if NativeVerify.width src == NativeVerify.width dest && lowIsDouble src == lowIsDouble dest
      then Just (d, v)
      else Nothing
  LUnary d dest (LZExt src) (LReg v) ->
    if NativeVerify.width src < NativeVerify.width dest && NativeVerify.integer dest then Just (d, v) else Nothing
  LBin d LPtr LAdd (LReg v) (LImm 0) -> Just (d, v)
  _ -> Nothing

rememberAlias :: IntMap Int -> LowInst -> IntMap Int
rememberAlias table inst = case aliasOfInst inst of
  Nothing -> table
  Just (d, v) -> if v < d then IM.insert d v table else table

resolveAlias :: IntMap Int -> Int -> Int
resolveAlias table v = IM.findWithDefault v v table

-- Nonnegative IDs and v < d give a topological order independent of the
-- block layout. Resolve each link once, even for a reversed alias chain.
collectAliases :: [LowBlock] -> IntMap Int
collectAliases blocks =
  let collect table (LowBlock _ _ body _) = L.foldlStrict rememberAlias table body
      flatten table (d, v) =
        let root = resolveAlias table v
         in seq root (IM.insert d root table)
      links = L.foldlStrict collect IM.empty blocks
   in L.foldlStrict flatten IM.empty (IM.toAscList links)

-- Stack address provenance and stored values are separate. Keep the exact
-- SP byte offset when possible. At joins two different offsets may still
-- prove the same residue. A negative field means that fact is unknown.
-- Nothing means no fact yet. A known external alternative survives a
-- join even when it contributes no alloca origins. Position and residue
-- describe the stack alternatives only.
data StackAddr = StackAddr !Int !Int !IntSet !Bool

externalAddr :: StackAddr
externalAddr = StackAddr (0 - 1) (0 - 1) IS.empty True

obscureAddr :: StackAddr -> StackAddr
obscureAddr (StackAddr _ _ origins external) = StackAddr (0 - 1) (0 - 1) origins external

offsetAddr :: StackAddr -> Int -> StackAddr
offsetAddr (StackAddr pos residue origins external) delta =
  let exact = pos >= 0 && delta >= 0 - pos && delta <= 0xFFFFFFFF - pos
      next = if residue < 0 then 0 - 1 else andInt (residue + delta) 7
   in StackAddr (if exact then pos + delta else 0 - 1) next origins external

mergeAddr :: StackAddr -> StackAddr -> StackAddr
mergeAddr (StackAddr x a left extX) (StackAddr y b right extY) =
  let join u v = if IS.null left then v else if IS.null right || u == v then u else 0 - 1
   in StackAddr (join x y) (join a b) (IS.union left right) (extX || extY)

-- Stack addresses, like other values, are facts about original SSA ids.
insertAddr :: Int -> StackAddr -> IntMap StackAddr -> (IntMap StackAddr, Bool)
insertAddr v m table = case IM.lookup v table of
  Nothing -> seq m (IM.insert v m table, True)
  Just old@(StackAddr x a left wasExternal) -> case mergeAddr old m of
    merged@(StackAddr y b both external) ->
      if x == y && a == b && wasExternal == external && IS.size left == IS.size both then (table, False) else (IM.insert v merged table, True)

lookupFact :: IntMap StackAddr -> LowValue -> Maybe StackAddr
lookupFact table val = case val of
  LReg v -> IM.lookup v table
  _ -> Just externalAddr

onStack :: IntMap StackAddr -> LowValue -> Bool
onStack table val = case lookupFact table val of
  Just (StackAddr _ _ origins _) -> L.not (IS.null origins)
  Nothing -> False

data PropCtx = PropCtx !(IntMap [(Int, LowType)]) !String [(Int, LowType)]

data AllocaPropState = AllocaPropState !(IntMap StackAddr) !Bool

-- A private store is visible through its destination object only.
-- Negative keys keep stored cursors separate from SSA addresses.
escapedAddr :: Int
escapedAddr = 0 - 1

storedAddr :: Int -> Int
storedAddr v = (0 - 2) - v

exposedAddr :: IntMap StackAddr -> StackAddr -> Bool
exposedAddr table (StackAddr _ _ bases external) =
  external || case IM.lookup escapedAddr table of
    Just (StackAddr _ _ escaped _) -> L.not (IS.disjoint bases escaped)
    Nothing -> False

propAllocaInst :: Contract -> AllocaPropState -> LowInst -> AllocaPropState
propAllocaInst contract st@(AllocaPropState table _) inst =
  let record (AllocaPropState cur changed) d m = case insertAddr d m cur of
        (next, dirty) -> seq next (AllocaPropState next (changed || dirty))
      get = lookupFact table
      copy acc d x = case get x of
        Nothing -> acc
        Just m -> record acc d m
      offset d x k = case get x of
        Nothing -> st
        Just a -> record st d (offsetAddr a k)
      publish acc x = case get x of
        Just a -> if onStack table x then record acc escapedAddr (obscureAddr a) else acc
        Nothing -> acc
      -- Entry.initializer copies imports into global roots without
      -- retaining the vector. Recheck privacy as the store facts grow.
      privateVector arg = case get arg of
        Just addr@(StackAddr _ 0 bases False) ->
          let clean v = case IM.lookup (storedAddr v) table of
                Just (StackAddr _ _ origins _) -> IS.null origins
                Nothing -> True
           in L.not (IS.null bases) && L.not (exposedAddr table addr) && L.all clean (IS.toList bases)
        _ -> False
      -- Only the factory ABI promises an MLF value. Any full-word
      -- reload from exposed memory can recover a published address.
      opaque acc@(AllocaPropState cur _) d = case IM.lookup escapedAddr cur of
        Just (StackAddr _ _ escaped _) -> record acc d (StackAddr (0 - 1) (0 - 1) escaped True)
        Nothing -> record acc d externalAddr
      result acc (d, ty) = if sameType ty LPtr || sameType ty LI64 then opaque acc d else record acc d externalAddr
   in case inst of
        LStore _ x base _ -> case (get base, get x) of
          (Just addr@(StackAddr _ _ bases _), Just (StackAddr _ residue origins external)) ->
            let save acc v = record acc (storedAddr v) (StackAddr (0 - 1) residue origins external)
                saved = L.foldlStrict save st (IS.toList bases)
             in if exposedAddr table addr then publish saved x else saved
          _ -> st
        LLoad d ty base _ -> case get base of
          Just addr@(StackAddr _ _ bases _) ->
            let load acc v = case IM.lookup (storedAddr v) table of
                  Just a -> record acc d a
                  Nothing -> acc
                copied = L.foldlStrict load st (IS.toList bases)
             in if L.not (lowIsGcOrPtr ty) then record st d externalAddr else if exposedAddr table addr then opaque copied d else copied
          Nothing -> st
        LCall results target args ->
          let published = case (contract, results, target, args) of
                (Specialized _ factory, [(_, LGc)], LSymbol sym, [(LPtr, arg)]) ->
                  if factory sym && privateVector arg then st else publish st arg
                _ -> L.foldlStrict (\acc (_, x) -> publish acc x) st args
           in L.foldlStrict result published results
        LAlloca d _ _ -> if IM.member d table then st else record st d (StackAddr (0 - 1) (0 - 1) (IS.singleton d) False)
        LCopy d _ x -> copy st d x
        LUnary d _ (LBitcast _) x -> copy st d x
        LBin d LPtr LAdd x (LImm k) -> offset d x k
        LBin d LPtr LSub x (LImm k) -> offset d x (0 - k)
        LBin d LPtr _ x _ -> case get x of
          Just a -> record st d (obscureAddr a)
          Nothing -> st
        LSelect d _ _ x y -> copy (copy st d x) d y
        _ -> L.foldlStrict (\acc (d, _) -> record acc d externalAddr) st (NativeVerify.definitions inst)

selfTail :: PropCtx -> LowValue -> [(LowType, LowValue)] -> Bool
selfTail (PropCtx _ name params) target args = case target of
  LSymbol sym -> eqString name sym && L.length params == L.length args
  _ -> False

-- The same block-argument and self-tail copies feed both analyses. Force
-- each edge before following the next one, even across a very wide switch.
propCopies :: forall a. PropCtx -> (a -> (Int, LowType) -> LowValue -> a) -> a -> LowTerm -> a
propCopies ctx@(PropCtx bParams _ fnParams) step body term =
  let walk ps vs cur = case (ps, vs) of
        (p : moreP, val : moreV) ->
          let next = step cur p val
           in seq next (walk moreP moreV next)
        _ -> cur
      edge acc (LowEdge label vals) = walk (IM.findWithDefault [] label bParams) vals acc
   in case term of
        LJump e -> edge body e
        LBranch _ e1 e2 -> edge (edge body e1) e2
        LSwitch _ _ arms def -> edge (L.foldlStrict (\acc (_, e) -> edge acc e) body arms) def
        LTail target args ->
          if selfTail ctx target args
            then walk fnParams (L.map L.snd args) body
            else body
        _ -> body

bumpBase :: PropCtx -> Int -> Maybe Int
bumpBase (PropCtx labels _ _) yes = case IM.lookup yes labels of
  Just [(d, LPtr)] -> Just d
  _ -> Nothing

propAllocaBlock :: Contract -> PropCtx -> AllocaPropState -> LowBlock -> AllocaPropState
propAllocaBlock contract ctx st (LowBlock _ _ insts term) =
  let step cur@(AllocaPropState modMap changed) (p, _) val = case lookupFact modMap val of
        Nothing -> cur
        Just m -> case insertAddr p m modMap of
          (m1, c1) -> seq m1 (AllocaPropState m1 (changed || c1))
      out@(AllocaPropState table changed) = L.foldlStrict (propAllocaInst contract) st insts
   in case term of
        LTryBump _ _ yes _ -> case bumpBase ctx yes of
          Just d -> case insertAddr d externalAddr table of
            (more, dirty) -> AllocaPropState more (changed || dirty)
          Nothing -> out
        _ -> propCopies ctx step out term

computeStackAddrs :: Contract -> PropCtx -> IntMap Int -> [LowBlock] -> IntMap StackAddr
computeStackAddrs contract ctx@(PropCtx _ _ params) allocaOffsets blocks =
  let seed acc (v, spOff) = L.fst (insertAddr v (StackAddr spOff (andInt spOff 7) (IS.singleton v) False) acc)
      param acc (v, _) = IM.insert v externalAddr acc
      initMap = L.foldlStrict seed (L.foldlStrict param IM.empty params) (IM.toList allocaOffsets)
      revBlocks = L.reverse blocks
      fixpoint cur = case L.foldlStrict (propAllocaBlock contract ctx) (AllocaPropState cur False) blocks of
        AllocaPropState mid ch1 ->
          case L.foldlStrict (propAllocaBlock contract ctx) (AllocaPropState mid ch1) revBlocks of
            AllocaPropState next True -> seq next (fixpoint next)
            AllocaPropState next False -> next
   in fixpoint initMap

isAlloca :: LowInst -> Bool
isAlloca inst = case inst of
  LAlloca _ _ _ -> True
  _ -> False

-- Pointer and scalar accesses to the same stack word are incompatible.
-- Retain exact words for disjoint fields. An unknown position can
-- overlap any word of its originating object.
data Access = Access !IntSet !Int !Int !Bool

checkMemory :: IntMap StackAddr -> [LowBlock] -> Either String ()
checkMemory stack blocks =
  let access seen (ty, load) base off =
        let pointer = lowIsGcOrPtr ty
         in if sameType ty LGc && andInt off 7 /= 0
              then Left "stackmap requires word-aligned LGc offsets"
              else case lookupFact stack base of
                Just addr@(StackAddr _ _ bases _) -> case offsetAddr addr off of
                  StackAddr pos residue _ _ ->
                    let first = shiftRInt pos 3
                        lastWord = shiftRInt (pos + quotInt (NativeVerify.width ty + 7) 8 - 1) 3
                        clash (Access ids lo hi ptr) = ptr /= pointer && L.not (IS.disjoint ids bases) && (lo < 0 || pos < 0 || (first <= hi && lo <= lastWord))
                     in if IS.null bases
                          then Right seen
                          else
                            if pointer && residue /= 0
                              then Left "stackmap requires aligned stack pointers"
                              else
                                if L.any clash seen || (load && sameType ty LF64 && exposedAddr stack addr)
                                  then Left "stackmap cannot mix pointer and scalar stack slots"
                                  else Right (Access bases first lastWord pointer : seen)
                Nothing -> Right seen
      step seen inst = case inst of
        LStore ty _ base off -> access seen (ty, False) base off
        LLoad _ ty base off -> access seen (ty, True) base off
        _ -> Right seen
   in case L.foldEither (\acc (LowBlock _ _ body _) -> L.foldEither step acc body) [] blocks of
        Left err -> Left err
        Right _ -> Right ()

-- Contracts are attached to the registered definitions, never inferred
-- from a symbol on an arbitrary input.
data Contract = Ordinary | Specialized (String -> [(LowType, LowValue)] -> Bool) (String -> Bool) | Builtin | ThunkEntry | Rows | Link | MemoryLeaf !IntSet

data Input = Input !Contract !LowFunction

ordinaryInput :: LowFunction -> Input
ordinaryInput = Input Ordinary

inputFunction :: Input -> LowFunction
inputFunction (Input _ fn) = fn

compilerInputs :: (String -> Maybe LowFunction) -> ([LowBlock] -> [Int]) -> (String -> [(LowType, LowValue)] -> Bool) -> (LowFunction -> Input, (String -> Bool) -> LowFunction -> Input)
compilerInputs registered references small =
  let helper fn@(LowFunction name _ _ _ _) = case registered name of
        Nothing -> ordinaryInput fn
        Just body@(LowFunction _ _ _ _ blocks) ->
          let is = eqString name
              contract =
                if is "mlf.force.enter"
                  then ThunkEntry
                  else
                    if is "mlf.curry.env.step" || is "mlf.closure.chain"
                      then MemoryLeaf (IS.fromList (references blocks))
                      else
                        if is "mlf.closure.chain.link"
                          then Link
                          else
                            if L.any is ["mlf.construct.rows.1", "mlf.construct.rows.2", "mlf.construct.strides.1", "mlf.construct.strides.2"]
                              then Rows
                              else Builtin
           in Input contract body
   in (helper, \factory -> Input (Specialized small factory))

-- Absence from the table is bottom. PPlain records the low bit (0, 1,
-- or unknown). A static symbol plus a scalar still addresses static data.
-- PGc keeps SSA owners separate from possible immediate alternatives:
-- bit 0 for nullary constructors, bit 1 for SmallInts, null and booleans.
-- These bits restrict address use without changing root classification.
-- Reloads from exposed memory can be used as integers but give no
-- tag proof or permission to reinterpret the word as floating point.
reloadBit :: Int
reloadBit = 0 - 2

data Prov = PPlain !Int | PGc !IntSet !Int | PRaw !Bool | PStatic | PNullable | PDerivedGc !Int | POpaque

plain :: Prov
plain = PPlain (0 - 1)

isPlain :: Prov -> Bool
isPlain p = case p of
  PPlain _ -> True
  _ -> False

-- Only an unmodified word supports a scalar low-bit projection.
cleanWord :: Prov -> Bool
cleanWord p = case p of
  PPlain _ -> True
  PGc _ _ -> True
  PStatic -> True
  PRaw False -> True
  _ -> False

-- A null pointer can be compared or forwarded. Joining it with an
-- address permits read-only scanning but cannot justify a dereference.
joinProv :: Bool -> Prov -> Prov -> Prov
joinProv ptr a b = case (a, b) of
  (PPlain x, PPlain y) -> if x == y then a else if x == reloadBit || y == reloadBit then PPlain reloadBit else plain
  (PGc xs f, PGc ys g) -> PGc (IS.union xs ys) (orInt f g)
  -- A full-width integer alternative is not an MLF handle. Keep it
  -- read-only unless that alternative is itself a proven SmallInt.
  (PPlain 1, PGc ys f) -> if ptr then PNullable else PGc ys (orInt f 2)
  (PGc xs f, PPlain 1) -> if ptr then PNullable else PGc xs (orInt f 2)
  (PStatic, PStatic) -> a
  (PRaw x, PRaw y) -> PRaw (x || y)
  (PNullable, PNullable) -> a
  (PNullable, _) -> if cleanWord b then a else POpaque
  (_, PNullable) -> if cleanWord a then b else POpaque
  (PDerivedGc x, PDerivedGc y) -> if x == y then a else POpaque
  _ -> if cleanWord a && cleanWord b then if ptr && (isPlain a || isPlain b) then PNullable else PRaw False else POpaque

-- Called only on an old fact and its join, so size suffices for sets.
sameProv :: Prov -> Prov -> Bool
sameProv a b = case (a, b) of
  (PPlain x, PPlain y) -> x == y
  (PGc x f, PGc y g) -> IS.size x == IS.size y && f == g
  (PRaw x, PRaw y) -> if x then y else L.not y
  (PStatic, PStatic) -> True
  (PNullable, PNullable) -> True
  (PDerivedGc x, PDerivedGc y) -> x == y
  (POpaque, POpaque) -> True
  _ -> False

data Facts = Facts !(IntMap Prov) !Bool

recordProv :: Facts -> Int -> Prov -> Facts
recordProv = recordValue False

recordValue :: Bool -> Facts -> Int -> Prov -> Facts
recordValue ptr st@(Facts table _) d p =
  let set v = seq v (Facts (IM.insert d v table) True)
   in case IM.lookup d table of
        Nothing -> set p
        Just old -> let next = joinProv ptr old p in if sameProv old next then st else set next

source :: (Int, LowType) -> Prov
source (d, ty) = case ty of
  LGc -> PGc (IS.singleton d) 0
  LPtr -> PRaw False
  _ -> plain

validLiteral :: LowType -> LowValue -> Bool
validLiteral ty x = case (ty, x) of
  (LPtr, LImm n) -> n == 0
  (LGc, LImm n) -> n == 0 || n == 2 || n == 6 || andInt n 1 == 1 || (n >= 4 && andInt n 7 == 4 && unsignedLtInt n (shiftLInt 1 50))
  _ -> True

valueProv :: IntMap Prov -> LowValue -> Maybe Prov
valueProv table val = case val of
  LReg v -> IM.lookup v table
  LImm n -> Just (PPlain (andInt n 1))
  LSymbol _ -> Just PStatic
  _ -> Just plain

-- The true arm must have a unique predecessor. Expand conjunctions
-- only. In particular, the low bit of (x | y) proves neither operand.
data Guard = Guard !Int !Int !Int | Heap !Int !Int | BoxTag !Int | BoxValue !Int

heapProof :: Guard -> Bool
heapProof g = case g of
  Heap _ _ -> True
  _ -> False

boxTagOf :: Int -> Guard -> Bool
boxTagOf v g = case g of
  BoxTag x -> x == v
  _ -> False

data Proofs = Proofs !IntSet !(IntMap Int) [Guard]

-- Keep proofs on individual taken edges, even when the destination
-- has another predecessor. Only a unique predecessor can refine the
-- destination's other uses of the original SSA register.
data Guards = Guards !(IntMap [Guard]) !(IntMap [Guard])

immediateInputs :: Contract -> IntMap LowInst -> [LowBlock] -> Guards
immediateInputs contract defs blocks =
  let tested body cond =
        let step st@(Proofs needed masks proofs) inst = case inst of
              LBin d LI1 LAnd (LReg x) (LReg y) ->
                if IS.member d needed then Proofs (IS.insert x (IS.insert y needed)) masks proofs else st
              LCmp c LI64 op (LReg v) (LImm k) ->
                let add n = if IS.member c needed then IM.insert v n masks else masks
                    more = case (op, k) of
                      (LNe, 0) -> add 1
                      (LEq, 4) -> add 7
                      (LEq, 8) -> add 15
                      _ -> masks
                 in Proofs needed more proofs
              LBin d LI64 LAnd (LReg a) (LImm m) ->
                let more =
                      if m /= IM.findWithDefault (0 - 1) d masks
                        then proofs
                        else case m of
                          1 -> Guard a a 1 : proofs
                          7 -> Guard a a 0 : proofs
                          15 -> case IM.lookup a defs of
                            Just (LUnary _ LI64 (LBitcast LGc) (LReg v)) -> BoxTag v : Heap v 0 : proofs
                            _ -> proofs
                          _ -> proofs
                 in Proofs needed masks more
              LUnary d LI1 (LTrunc LI64) (LReg x) -> if IS.member d needed then Proofs needed masks (Guard x x 1 : proofs) else st
              _ -> st
            expand g@(Guard a _ bit) = case IM.lookup a defs of
              Just (LBin _ LI64 LAnd (LReg x) (LReg y)) -> if bit == 1 then Guard x y 1 else g
              -- The proven-dead even-mask arm still contributes SSA
              -- arguments to a live join. Its low-bit test implies x is odd.
              Just (LBin _ LI64 LAnd (LReg x) (LImm k)) -> case contract of
                Specialized _ _ -> if bit == 1 && andInt k 1 == 0 then Guard x a 1 else g
                _ -> g
              _ -> g
            expand g = g
         in case L.foldlStrict step (Proofs (IS.singleton cond) IM.empty []) (L.reverse body) of
              Proofs _ _ proofs -> L.map expand proofs
      index known (LowBlock label _ body term) = case term of
        LBranch (LReg c) _ _ -> case tested body c of
          [] -> known
          gs -> IM.insert label gs known
        _ -> known
      taken = L.foldlStrict index IM.empty blocks
      -- Only the false edge of the comparison itself excludes nullary
      -- constructors. The false edge of a conjunction proves nothing.
      missed c prior = case definition defs c of
        Just (LCmp _ LI64 LNe flag (LImm 0)) -> case definition defs flag of
          Just (LBin _ LI64 LAnd bits (LImm 4)) -> case definition defs bits of
            Just (LUnary _ LI64 (LBitcast LGc) (LReg v)) -> Heap v 2 : prior
            _ -> prior
          _ -> prior
        _ -> prior
      -- Only tested and missed introduce proofs. Without either, even
      -- the unique-predecessor and heap meets can only produce [].
      noMiss (LowBlock _ _ _ term) = case term of
        LBranch c _ _ -> L.null (missed c [])
        _ -> True
      collect record incoming known (LowBlock label _ body term) =
        let prior = L.filter persistent incoming
            persistent g = case g of
              Guard _ _ _ -> True
              _ -> heapProof g
            -- The payload read follows only the successful INTEGER tag test.
            success c = case (body, c) of
              ([LLoad d LI8 (LReg v) off, LCmp t LI8 LEq (LReg u) (LImm 6)], LReg r) ->
                if off == 0 - 8 && d == u && t == r && L.any (boxTagOf v) incoming then BoxValue v : prior else prior
              _ -> prior
         in case term of
              LBranch c yes no -> record (missed c prior) (record (L.append (IM.findWithDefault [] label taken) (success c)) known yes) no
              _ -> L.foldlStrict (record prior) known (NativeVerify.edges term)
   in case (blocks, IM.null taken && L.all noMiss blocks) of
        (LowBlock entry _ _ _ : _, False) ->
          let unique gs table (LowEdge target _) = IM.insertWith (\_ _ -> []) target gs table
              pass prior =
                let step acc block@(LowBlock i _ _ _) = collect unique (IM.findWithDefault [] i prior) acc block
                 in L.foldlStrict step (IM.singleton entry []) blocks
              local = pass (pass IM.empty)
              -- Specialization inserts force diamonds between field reads.
              -- Only heap exclusions survive a merge, and only if every
              -- path proves them for the same SSA value. Missing is top.
              add acc (Heap v mask) = IM.insertWith andInt v mask acc
              add acc _ = acc
              send facts gs st@(table, _) (LowEdge target _) =
                let next = L.foldlStrict add facts gs
                    put x = let t = IM.insert target x table in seq x (seq t (t, True))
                 in case IM.lookup target table of
                      Nothing -> put next
                      Just old ->
                        let both = IM.intersectionWith orInt old next
                            same ok v mask = ok && IM.get v old == mask
                         in if IM.size both == IM.size old && IM.foldlWithKey same True both then st else put both
              visit st@(table, _) block@(LowBlock i _ _ _) = case IM.lookup i table of
                Nothing -> st
                Just facts -> collect (send facts) [] st block
              loop table = case L.foldlStrict visit (table, False) blocks of
                (after, True) -> loop after
                (after, False) -> after
              extend acc i facts = IM.insert i (IM.foldlWithKey (\gs v mask -> Heap v mask : gs) (IM.findWithDefault [] i local) facts) acc
           in Guards
                taken
                ( case contract of
                    Specialized _ _ -> IM.foldlWithKey extend local (loop (IM.singleton entry IM.empty))
                    _ -> local
                )
        _ -> Guards taken IM.empty

-- Effects.indexValue shifts before checking the tag. Match the whole
-- suffix, including the unsigned bound on that same result. No call or
-- other use may intervene and the failure edge must go straight to a trap.
checkedUnboxes :: [LowBlock] -> IntSet
checkedUnboxes blocks =
  let noInputs inst = case inst of
        LCall _ (LSymbol _) [] -> True
        _ -> False
      dead seen (LowBlock label _ body term) = case term of
        LTrap -> if L.all noInputs body then IS.insert label seen else seen
        _ -> seen
      traps = L.foldlStrict dead IS.empty blocks
      check seen (LowBlock _ _ body term) = case term of
        LBranch (LReg c) _ (LowEdge failLabel []) -> case L.reverse body of
          LBin t LI1 LAnd (LReg a) (LReg b) : LCmp cmp LI64 LULt (LReg q) _ : LUnary tag LI1 (LTrunc LI64) (LReg x) : LBin d LI64 LAShr (LReg y) (LImm 1) : _ ->
            if c == t && a == tag && b == cmp && q == d && x == y && IS.member failLabel traps then IS.insert d seen else seen
          _ -> seen
        _ -> seen
   in L.foldlStrict check IS.empty blocks

-- Only an original handle (or a value already scalar) can be refined.
-- Wait for both sources before making either side of a pair available.
refine :: IntMap LowInst -> [Guard] -> IntMap Prov -> IntMap (Maybe Prov)
refine defs guards table =
  let set v fact acc =
        let next = IM.insert v fact acc
         in case IM.lookup v defs of
              Just (LUnary _ LI64 (LBitcast LGc) (LReg src)) -> case IM.lookup src table of
                Just p -> if clean p then IM.insert src fact next else next
                Nothing -> IM.insert src Nothing next
              _ -> next
      step acc (Guard x y bit) = case (IM.lookup x table, IM.lookup y table) of
        (Just a, Just b) -> if clean a && clean b then set x (Just (PPlain bit)) (set y (Just (PPlain bit)) acc) else acc
        _ -> set x Nothing (set y Nothing acc)
      step acc (Heap v keep) = case IM.findWithDefault (IM.lookup v table) v acc of
        Just (PGc xs f) -> if IS.null xs then acc else IM.insert v (Just (PGc xs (andInt f keep))) acc
        _ -> acc
      step acc _ = acc
      clean p = case p of
        PGc _ _ -> True
        PPlain n -> n /= reloadBit
        _ -> False
   in L.foldlStrict step IM.empty guards

guardedValue :: IntMap (Maybe Prov) -> IntMap Prov -> LowValue -> Maybe Prov
guardedValue local table x = case x of
  LReg v -> IM.findWithDefault (IM.lookup v table) v local
  _ -> valueProv table x

scalarBin :: LowBin -> LowValue -> Int -> Int -> Prov
scalarBin op y a b =
  let both = a >= 0 && b >= 0
      parity = if both then PPlain (xorInt a b) else plain
      productBit = if a == 0 || b == 0 then PPlain 0 else if both then PPlain 1 else plain
   in case op of
        LOr -> if a == 1 || b == 1 then PPlain 1 else if both then PPlain 0 else plain
        LAnd -> productBit
        LMul -> productBit
        LXor -> parity
        LAdd -> parity
        LSub -> parity
        LShl -> case y of
          LImm n -> if n > 0 && n < 64 then PPlain 0 else plain
          _ -> plain
        _ -> plain

narrowMask :: LowValue -> Bool
narrowMask x = case x of
  LImm k -> k >= 0 && k <= 63
  _ -> False

-- A register containing a literal zero also preserves the original bits.
definition :: IntMap LowInst -> LowValue -> Maybe LowInst
definition defs x = case x of
  LReg v -> IM.lookup v defs
  _ -> Nothing

data Analysis = Analysis !Contract !(IntMap LowInst) !(IntMap StackAddr) !IntSet

binaryProv :: Analysis -> (Int, LowType, LowBin) -> (LowValue, Prov) -> (LowValue, Prov) -> Prov
binaryProv analysis@(Analysis contract defs _ indices) (d, ty, op) (x, a) (y, b) =
  let zero z = case z of
        LImm 0 -> True
        _ -> case definition defs z of
          Just (LCopy _ LI64 (LImm 0)) -> True
          _ -> False
      cursor = case (contract, op, x, y) of
        (Rows, LAdd, _, _) -> True
        (ThunkEntry, LAdd, LReg 4, LImm 8) -> True
        _ -> False
      aligned = case y of
        LImm k -> andInt k 7 == 0
        _ -> case definition defs y of
          Just (LBin _ LI64 LShl _ (LImm s)) -> s >= 3 && s < 64
          _ -> False
      -- Helpers.bumpPosition computes a byte count within this nursery.
      position = case (definition defs x, definition defs y) of
        (Just (LUnary _ LI64 (LBitcast LPtr) cur), Just (LLoad _ LI64 cell 16)) -> nurseryCursor analysis cur && nurseryCell defs cell
        _ -> False
      offset = case a of
        PStatic -> case op of
          LAdd -> PStatic
          _ -> PRaw True
        PRaw _ -> PRaw True
        PGc ids 0 ->
          if aligned && L.not (IS.null ids)
            then case (contract, x) of
              (MemoryLeaf _, LReg 38) -> PDerivedGc 38
              _ -> if IS.size ids == 1 then PDerivedGc (IS.findMin ids) else POpaque
            else POpaque
        PDerivedGc _ -> case contract of
          MemoryLeaf _ -> if aligned then a else POpaque
          _ -> POpaque
        _ -> POpaque
      arithmetic = case (a, b) of
        (PPlain u, PPlain v) ->
          if u /= reloadBit && v /= reloadBit
            then scalarBin op y u v
            else case op of
              LAnd -> if narrowMask x || narrowMask y then plain else PPlain reloadBit
              _ -> PPlain reloadBit
        _ -> case op of
          LAnd -> if (narrowMask x && cleanWord b) || (narrowMask y && cleanWord a) then plain else POpaque
          LAShr -> case a of
            PGc _ _ -> if IS.member d indices then plain else POpaque
            _ -> POpaque
          LAdd -> if zero y then a else if zero x then b else POpaque
          LSub -> if zero y then a else if position then plain else POpaque
          _ -> POpaque
   in case ty of
        LPtr -> if L.not (isPlain b && validLiteral LPtr x) then POpaque else if zero y then a else if cursor then PRaw False else offset
        LI64 -> arithmetic
        _ -> case (a, b) of
          (PPlain u, PPlain v) -> if u == reloadBit || v == reloadBit then PPlain reloadBit else plain
          _ -> POpaque

-- Evaluate instructions with the local proofs, writing only their new
-- definitions to the global table. Block arguments (including loop
-- backedges) and selects join each incoming value independently.
data Flow = Flow !Analysis !PropCtx !Guards

transfer :: Flow -> Facts -> LowBlock -> Facts
transfer (Flow analysis@(Analysis contract defs stack _) ctx (Guards taken guards)) start@(Facts initial _) (LowBlock label _ body term) =
  let local = refine defs (IM.findWithDefault [] label guards) initial
      get (Facts table _) x = guardedValue local table x
      copy env acc@(Facts t _) (d, ty) x = case guardedValue env t x of
        Nothing -> acc
        Just p ->
          let fact =
                if validLiteral ty x
                  then case (ty, x, p) of
                    (LGc, LImm n, PPlain 0) -> PGc IS.empty (if andInt n 7 == 4 then 1 else 2)
                    _ -> p
                  else POpaque
           in recordValue (sameType ty LPtr) acc d fact
      seed acc pair@(d, _) = recordProv acc d (source pair)
      step acc inst =
        let put = recordProv acc
            binary d ty op x y = case (get acc x, get acc y) of
              (Just a, Just b) -> put d (binaryProv analysis (d, ty, op) (x, a) (y, b))
              _ -> acc
         in case inst of
              LCopy d ty x -> copy local acc (d, ty) x
              LSelect d ty _ x y -> copy local (copy local acc (d, ty) x) (d, ty) y
              LBin d ty op x y -> binary d ty op x y
              LOverflow d flag op x y -> recordProv (binary d LI64 op x y) flag plain
              LUnary d LI64 (LBitcast LPtr) x -> case get acc x of
                Nothing -> acc
                Just p -> case p of
                  PGc _ _ -> put d p
                  _ -> put d POpaque
              LUnary d LGc (LBitcast LPtr) x -> case get acc x of
                Nothing -> acc
                Just p -> case p of
                  PRaw _ -> seed acc (d, LGc)
                  PStatic -> seed acc (d, LGc)
                  _ -> put d p
              -- An inline closure environment may carry a tagged literal.
              -- Its source is LGc. It never proves a dereferenceable address.
              LUnary d LPtr (LBitcast LGc) x@(LImm n) -> put d (if validLiteral LGc x then PPlain (andInt n 1) else POpaque)
              LUnary d ty (LBitcast _) x -> copy local acc (d, ty) x
              LUnary d ty op x -> case get acc x of
                Just (PPlain bit) -> put d (if bit == reloadBit then PPlain reloadBit else plain)
                Just p -> case (ty, op) of
                  (LI1, LTrunc _) -> put d (if cleanWord p then plain else POpaque)
                  _ -> put d POpaque
                Nothing -> acc
              LLoad d ty base _ -> case lookupFact stack base of
                Just addr -> if NativeVerify.integer ty && IM.member escapedAddr stack && exposedAddr stack addr then put d (PPlain reloadBit) else seed acc (d, ty)
                Nothing -> seed acc (d, ty)
              LCall [(d, LGc)] (LSymbol sym) args -> case contract of
                Specialized small _ -> if small sym args then put d (PPlain 1) else seed acc (d, LGc)
                _ -> seed acc (d, LGc)
              _ -> L.foldlStrict seed acc (NativeVerify.definitions inst)
      out@(Facts current _) = L.foldlStrict step start body
   in case term of
        LTryBump _ _ yes _ -> case bumpBase ctx yes of
          Just d -> recordValue True out d (PRaw False)
          Nothing -> out
        LBranch _ yes no ->
          let edge acc extra e@(LowEdge target args) =
                if L.null args
                  then acc
                  else
                    let heap = L.filter heapProof (IM.findWithDefault [] target guards)
                        proofs = L.append extra (L.append heap (IM.findWithDefault [] label guards))
                     in propCopies ctx (copy (refine defs proofs current)) acc (LJump e)
              scalar = L.filter (\g -> L.not (heapProof g)) (IM.findWithDefault [] label taken)
           in edge (edge out scalar yes) [] no
        _ -> propCopies ctx (copy local) out term

solve :: Flow -> [LowBlock] -> IntMap Prov
solve flow@(Flow _ (PropCtx _ _ params) _) blocks =
  let seed table pair@(d, _) = IM.insert d (source pair) table
      step = transfer flow
      backwards = L.reverse blocks
      loop table = case L.foldlStrict step (Facts table False) blocks of
        Facts result False -> result
        Facts mid True -> case L.foldlStrict step (Facts mid False) backwards of
          Facts result False -> result
          Facts result True -> loop result
   in loop (L.foldlStrict seed IM.empty params)

instUses :: (IntSet -> LowValue -> IntSet) -> IntSet -> LowInst -> IntSet
instUses add acc inst =
  let pair x y = add (add acc x) y
   in case inst of
        LUnary _ _ _ x -> add acc x
        LBin _ _ _ x y -> pair x y
        LOverflow _ _ _ x y -> pair x y
        LSelect _ _ c x y -> add (pair x y) c
        LCmp _ _ _ x y -> pair x y
        LStore _ x y _ -> pair x y
        LLoad _ _ x _ -> add acc x
        LCall _ fn args -> L.foldlStrict (\st val -> add st (L.snd val)) (add acc fn) args
        LCopy _ _ x -> add acc x
        LAlloca _ _ _ -> acc

-- Check the original SSA value live through each call. A dead cursor
-- and a later handle may share a selector id. When machine sites are
-- absent these sets must also supply the live owner of a derived value.
data Live = Live !(IntMap IntSet) !(IntMap [IntSet]) !Bool

data Scan = Scan !IntSet ![IntSet]

ssaSites :: IntMap Prov -> [LowBlock] -> IntMap [IntSet]
ssaSites facts blocks =
  let safe _ p = case p of
        POpaque -> False
        PRaw True -> False
        PDerivedGc _ -> False
        _ -> True
      use acc x = case x of
        LReg v -> IS.insert v acc
        _ -> acc
      kill acc (v, _) = IS.delete v acc
      step (Scan live calls) inst =
        let through = L.foldlStrict kill live (NativeVerify.definitions inst)
            dead = case aliasOfInst inst of
              Just (d, v) -> v < d && IS.notMember d live
              Nothing -> False
            next = if dead then through else instUses use through inst
         in case inst of
              LCall _ _ _ -> Scan next (through : calls)
              _ -> Scan next calls
      block first (Live table sites changed) (LowBlock label ps body term) =
        let inputs b = IM.findWithDefault IS.empty b table
            edge acc (LowEdge b xs) = L.foldlStrict use (IS.union acc (inputs b)) xs
            start = case term of
              LRet xs -> L.foldlStrict use IS.empty xs
              LBranch c _ _ -> use IS.empty c
              LSwitch _ x _ _ -> use IS.empty x
              LTail fn args -> L.foldlStrict (\acc pair -> use acc (L.snd pair)) (use IS.empty fn) args
              _ -> IS.empty
            edges = NativeVerify.edges term
            out = L.foldlStrict edge start edges
            known (LowEdge b _) = IM.member b table
         in case L.foldlStrict step (Scan out []) (L.reverse body) of
              Scan live calls ->
                let next = L.foldlStrict kill live ps
                    more = if L.null calls then sites else IM.insert label calls sites
                    -- In reverse topological order every successor is
                    -- already final. Keep empty entries to distinguish them
                    -- from unresolved edges. Revisit loops and duplicate labels.
                    complete = L.all known edges
                 in case IM.lookup label table of
                      Nothing -> Live (IM.insert label next table) more (changed || L.not complete)
                      Just prior ->
                        if IS.size next == IS.size prior
                          then Live table more (changed || first)
                          else Live (IM.insert label next table) more True
      reverseBlocks = L.reverse blocks
      loop first table = case L.foldlStrict (block first) (Live table IM.empty False) reverseBlocks of
        Live more _ True -> loop False more
        Live _ sites False -> sites
   in if IM.allWithKey safe facts then IM.empty else loop True IM.empty

-- A one-capture env is an exact handle if converted in the entry
-- prefix, with no raw uses except an identical eliminated self tail.
exactEnvs :: PropCtx -> [LowBlock] -> IntSet
exactEnvs ctx@(PropCtx _ _ params) blocks =
  let rawArgs = L.foldlStrict (\acc (v, ty) -> if sameType ty LPtr then IS.insert v acc else acc) IS.empty params
      prefix seen body = case body of
        [] -> seen
        LCall _ _ _ : _ -> seen
        LUnary d LGc (LBitcast LPtr) (LReg v) : rest -> let more = if v < d && IS.member v rawArgs then IS.insert v seen else seen in seq more (prefix more rest)
        _ : rest -> prefix seen rest
      remove seen x = case x of
        LReg v -> IS.delete v seen
        _ -> seen
      arg seen (_, x) = remove seen x
      use seen inst = case inst of
        LUnary d LGc (LBitcast LPtr) (LReg v) -> if d > v then seen else IS.delete v seen
        _ -> instUses remove seen inst
      step seen (LowBlock _ _ body term) =
        let next = L.foldlStrict use seen body
            back acc (v, _) x = case x of
              LReg r -> if r == v then acc else remove (IS.delete v acc) x
              _ -> IS.delete v acc
         in case term of
              LTail fn args -> if selfTail ctx fn args then propCopies ctx back next term else L.foldlStrict arg (remove next fn) args
              LRet xs -> L.foldlStrict remove next xs
              _ -> propCopies ctx (\acc _ x -> remove acc x) next term
   in case blocks of
        [] -> IS.empty
        LowBlock _ _ body _ : _ ->
          let candidates = prefix IS.empty body
           in if IS.null candidates then IS.empty else L.foldlStrict step candidates blocks

-- Read-only classification follows all views of a frozen word, including
-- separate physical copies and the original handles of joined values.
classify :: IntMap Int -> IntMap LowType -> IntSet -> IntMap Prov -> RootKinds
classify aliases types envs facts =
  let root = resolveAlias aliases
      mark set v = IS.insert (root v) set
      frozen acc (v, p) = case p of
        PPlain _ -> acc
        PGc owners _ -> if sameType (IM.get v types) LGc then acc else L.foldlStrict mark (mark acc v) (IS.toList owners)
        PRaw False -> if IS.member v envs then acc else mark acc v
        _ -> mark acc v
      entries = IM.toList facts
      pins = L.foldlStrict frozen IS.empty entries
      kind (RootKinds gc ptr scalar) (v, p) =
        if IS.member (root v) pins
          then RootKinds gc (IS.insert v ptr) scalar
          else
            if isPlain p
              then RootKinds gc ptr (IS.insert v scalar)
              else RootKinds (IS.insert v gc) ptr scalar
   in L.foldlStrict kind emptyRootKinds entries

-- Only a unique success edge proves that the block parameter is the
-- start of a fresh allocation batch. Any other incoming edge cancels it.
bumpTargets :: Contract -> [LowBlock] -> IntMap (Int, Int)
bumpTargets contract blocks =
  let add label pair = IM.insertWith (\_ _ -> (0, 0)) label pair
      edge acc (LowEdge label _) = add label (0, 0) acc
      visit acc (LowBlock _ _ _ term) = case term of
        LTryBump bytes mask yes no -> add yes (bytes, mask) (add no (0, 0) acc)
        _ -> L.foldlStrict edge acc (NativeVerify.edges term)
      bump (LowBlock _ _ _ term) = case term of
        LTryBump _ _ _ _ -> True
        _ -> False
   in case (contract, blocks) of
        (Specialized _ _, LowBlock entry _ _ _ : _) -> if L.any bump blocks then L.foldlStrict visit (IM.singleton entry (0, 0)) blocks else IM.empty
        _ -> IM.empty

-- Helpers load the nursery cursor directly. Publication updates that
-- exact cell, whereas only the +8 WHNF handle may become an LGc.
nurseryCell :: IntMap LowInst -> LowValue -> Bool
nurseryCell defs x = case x of
  LSymbol name -> eqString name "mlf_nursery_fast"
  _ -> case definition defs x of
    Just (LCopy _ LPtr (LSymbol name)) -> eqString name "mlf_nursery_fast"
    _ -> False

nurseryCursor :: Analysis -> LowValue -> Bool
nurseryCursor (Analysis contract defs stack _) cursor = case contract of
  Ordinary -> False
  _ -> case definition defs cursor of
    Just (LLoad _ LPtr src 0) -> nurseryCell defs src && L.not (onStack stack cursor)
    _ -> False

data Check = Check !Flow !(IntMap Prov) !(IntMap Int) !RootKinds !(Maybe (IntMap [IntSet])) !(IntMap [IntSet]) !(IntMap (Int, Int)) [LowType]

checkBlock :: Check -> LowBlock -> Either String ()
checkBlock (Check (Flow analysis@(Analysis contract defs stack _) ctx@(PropCtx _ name _) (Guards _ guards)) facts aliases (RootKinds gc ptr _) sites original bumps returns) block@(LowBlock label params body term) =
  let local = refine defs (IM.findWithDefault [] label guards) facts
      get x = case guardedValue local facts x of
        Just p -> p
        Nothing -> POpaque
      siteId v = case sites of
        Nothing -> v
        Just _ -> resolveAlias aliases v
      allowed x = case get x of
        POpaque -> False
        PDerivedGc _ -> False
        PRaw True -> False
        _ -> True
      canEscape (ty, x) = validLiteral ty x && (if sameType ty LI64 then isPlain (get x) else allowed x)
      validBase x = case get x of
        PGc xs 0 -> L.not (IS.null xs)
        PDerivedGc _ -> True
        PStatic -> True
        PRaw _ -> True
        _ -> False
      -- Specialization can leave boxed reads of a known SmallInt or field
      -- reads of a nullary constructor behind an impossible heap guard.
      deadRead ty x off = case (contract, x, get x) of
        (Specialized _ _, LReg v, PPlain 1) ->
          let matches g = case (ty, off, g) of
                (LI8, _, BoxTag u) -> u == v && off == 0 - 8
                (LI64, 0, BoxValue u) -> u == v
                _ -> False
           in L.any matches (IM.findWithDefault [] label guards)
        (Specialized _ _, LReg v, PGc xs 1) ->
          let matches g = case g of
                Heap u keep -> u == v && andInt 1 keep == 0
                _ -> False
           in IS.null xs && (sameType ty LGc || off == 0 - 8) && L.any matches (IM.findWithDefault [] label guards)
        _ -> False
      publication value base = case (get value, definition defs value) of
        (PRaw True, Just (LBin _ LPtr LAdd cursor _)) -> nurseryCursor analysis cursor && nurseryCell defs base
        _ -> False
      batch = case (params, IM.lookup label bumps) of
        ([(base, LPtr)], Just (bytes, mask)) -> if validBumpInit bytes mask block then Just (base, bytes, mask) else Nothing
        _ -> Nothing
      handle x = case definition defs x of
        Just (LBin _ LPtr LAdd cursor@(LReg v) (LImm off)) ->
          (off == 8 && nurseryCursor analysis cursor) || case batch of
            Just (base, bytes, mask) -> v == base && L.not (onStack stack cursor) && off >= 0 && off < bytes && andInt off 7 == 0 && andInt (shiftRInt mask (shiftRInt off 4)) 1 == 1
            Nothing -> False
        _ -> False
      box x = case get x of
        PGc _ _ -> True
        PPlain bit -> case contract of
          Rows -> True
          Link -> True
          _ -> bit == 1
        _ -> False
      cast ty src x = case (src, ty) of
        (LI64, LPtr) -> False
        (LI64, LGc) -> box x
        (LI64, LF64) -> case get x of
          PPlain bit -> bit /= reloadBit
          _ -> False
        (LPtr, LGc) ->
          L.not (onStack stack x) && case get x of
            PRaw True -> handle x
            PRaw False -> True
            PGc _ _ -> True
            PStatic -> True
            _ -> False
        (LPtr, LI64) ->
          L.not (onStack stack x) && case get x of
            PDerivedGc _ -> False
            _ -> True
        (LGc, LI64) -> L.not (onStack stack x)
        _ -> L.not ((lowIsGcOrPtr src && lowIsDouble ty) || (lowIsDouble src && lowIsGcOrPtr ty))
      witnessed live v = let r = siteId v in IS.member r live && (IS.member r ptr || IS.member r gc)
      safe live copy v = case IM.lookup v facts of
        Just POpaque -> False
        Just (PRaw True) -> case copy of
          Just dst -> v == dst
          Nothing -> False
        Just (PDerivedGc base) -> witnessed live base
        _ -> True
      -- The two registered environment helpers discard memcpy's result.
      -- Their destination base must survive this very call.
      leaf live results target args = case (contract, results, target, args) of
        (MemoryLeaf used, [(v, LPtr)], LSymbol name, [(LPtr, dst), (LPtr, src), (LI64, n)]) ->
          case (definition defs dst, definition defs src) of
            (Just (LBin d LPtr LAdd (LReg base) (LImm 8)), Just (LBin _ LPtr LAdd (LReg 0) (LImm 8))) ->
              if eqString name "memcpy" && IS.notMember v used && witnessed live base && isPlain (get n) then Just d else Nothing
            _ -> Nothing
        _ -> Nothing
      barrier live results target args previous = case (contract, results, target, args, previous) of
        (Specialized _ _, [], LSymbol name, [(LPtr, LReg base), (LPtr, LReg slot), (LGc, value)], Just (LStore LGc _ (LReg addr) 0)) ->
          case (definition defs (LReg slot), get (LReg base), get (LReg slot)) of
            (Just (LBin _ LPtr LAdd (LReg origin) _), PRaw False, PRaw True) ->
              eqString name "mlf.wb.slot" && base == origin && addr == slot && IS.notMember (siteId slot) live && L.not (onStack stack (LReg base)) && canEscape (LGc, value)
            _ -> False
        _ -> False
      failure msg = Left (name ++ " stackmap block " ++ showInt label ++ ": " ++ msg)
      walk raw lives previous insts = case insts of
        [] -> case term of
          LRet xs -> if L.all canEscape (L.zip returns xs) then Right () else failure "invalid return"
          LTail target args ->
            let ok = if selfTail ctx target args then (\(ty, x) -> validLiteral ty x) else canEscape
             in if canEscape (LPtr, target) && L.all ok args then Right () else failure "invalid tail call"
          _ -> Right ()
        inst : rest -> case inst of
          LCall results target args ->
            let ordinary = canEscape (LPtr, target) && L.all canEscape args
                atCall through remaining = case lives of
                  [] -> if ordinary && IS.null through then walk remaining [] (Just inst) rest else failure "invalid call without a site"
                  live : later ->
                    let copy = leaf live results target args
                        valid = case copy of
                          Just _ -> True
                          Nothing -> ordinary || barrier live results target args previous
                     in if L.not valid
                          then failure "invalid call argument"
                          else if L.all (safe live copy) (IS.toList through) then walk remaining later (Just inst) rest else failure "unprotected live cursor"
             in case raw of
                  xs : more -> atCall xs more
                  [] -> atCall IS.empty []
          LLoad _ ty base off -> if validBase base || deadRead ty base off then walk raw lives (Just inst) rest else failure "invalid load base"
          LStore ty value base off ->
            if validBase base && (canEscape (ty, value) || (sameType ty LPtr && off == 0 && publication value base))
              then walk raw lives (Just inst) rest
              else failure "invalid store base or value"
          LUnary d ty (LBitcast src) x ->
            if validLiteral src x && cast ty src x then walk raw lives (Just inst) rest else failure ("invalid bitcast %" ++ showInt d)
          _ -> walk raw lives (Just inst) rest
      rawSites = IM.findWithDefault [] label original
      points = case sites of
        Nothing -> rawSites
        Just table -> IM.findWithDefault [] label table
   in walk rawSites points Nothing body

-- Only validation may omit a statically cold arm. The selectors still emit
-- both arms, so all SSA facts, roots and call sites must cover both too.
checkedBlocks :: Contract -> IntMap LowInst -> [LowBlock] -> [LowBlock]
checkedBlocks contract defs blocks = case (contract, blocks) of
  (Specialized _ _, LowBlock entry _ _ _ : _ : _) ->
    let graph = L.foldlStrict (\m b@(LowBlock i _ _ _) -> IM.insert i b m) IM.empty blocks
        -- The SmallInt fast path tests ((x & k) & 1) /= 0 even
        -- when the second operand is an even literal.
        step table inst = case inst of
          LBin d ty LAnd x (LImm m) -> case definition defs x of
            Just (LBin _ inner LAnd _ (LImm k)) ->
              if NativeVerify.integer ty && sameType ty inner && andInt (maskInt ty k) (maskInt ty m) == 0
                then IM.insert d 0 table
                else constantStep table inst
            _ -> constantStep table inst
          _ -> constantStep table inst
        -- In verified SSA, definitions dominate uses. Visit a block once,
        -- leaving parameters and all non-constant results unknown.
        walk constInts seen pending = case pending of
          [] -> seen
          i : rest ->
            if IS.member i seen
              then walk constInts seen rest
              else case IM.get i graph of
                LowBlock _ _ body term ->
                  let next = L.foldlStrict step constInts body
                      edges = case term of
                        LBranch c yes no -> case constOf next c of
                          Just 1 -> [yes]
                          Just 0 -> [no]
                          _ -> [yes, no]
                        LSwitch ty x arms def -> case constOf next x of
                          Just k -> [L.fromMaybe def (L.lookup (\a b -> maskInt ty a == maskInt ty b) k arms)]
                          Nothing -> NativeVerify.edges term
                        _ -> NativeVerify.edges term
                      more = L.foldlStrict (\xs (LowEdge j _) -> j : xs) rest edges
                   in seq next (seq more (walk next (IS.insert i seen) more))
        reachable = walk IM.empty IS.empty [entry]
     in L.filter (\(LowBlock i _ _ _) -> IS.member i reachable) blocks
  _ -> blocks

constOf :: IntMap Int -> LowValue -> Maybe Int
constOf table x = case x of
  LImm n -> Just n
  LReg v -> IM.lookup v table
  _ -> Nothing

maskInt :: LowType -> Int -> Int
maskInt ty x = andInt x (unsignedShiftRInt (0 - 1) (64 - NativeVerify.width ty))

constantStep :: IntMap Int -> LowInst -> IntMap Int
constantStep m inst =
  let put d k = seq k (IM.insert d k m)
      pair ty x y = case (constOf m x, constOf m y) of
        (Just a, Just b) -> Just (maskInt ty a, maskInt ty b)
        _ -> Nothing
      signed ty k = let s = 64 - NativeVerify.width ty in shiftRInt (shiftLInt k s) s
   in case inst of
        LCopy d ty x -> L.maybe m (\k -> put d (maskInt ty k)) (constOf m x)
        LUnary d ty (LBitcast _) (LImm k) -> put d (maskInt ty k)
        LUnary d LI1 (LTrunc _) (LImm k) -> put d (andInt k 1)
        LBin d ty op x y -> case pair ty x y of
          Nothing -> m
          Just (a, b) ->
            let save k = if NativeVerify.integer ty then put d (maskInt ty k) else m
                shift f k = if unsignedLtInt b (NativeVerify.width ty) then save (f k b) else m
                divide f = if b == 0 || (signed ty b == 0 - 1 && a == shiftLInt 1 (NativeVerify.width ty - 1)) then m else save (f (signed ty a) (signed ty b))
             in case op of
                  LAdd -> save (a + b)
                  LSub -> save (a - b)
                  LMul -> save (a * b)
                  LSDiv -> divide quotInt
                  LSRem -> divide remInt
                  LAnd -> save (andInt a b)
                  LOr -> save (orInt a b)
                  LXor -> save (xorInt a b)
                  LShl -> shift shiftLInt a
                  LLShr -> shift unsignedShiftRInt a
                  LAShr -> shift shiftRInt (signed ty a)
                  _ -> m
        LCmp d ty op x y -> case pair ty x y of
          Nothing -> m
          Just (a, b) ->
            let test ok = put d (if ok then 1 else 0)
             in case op of
                  LEq -> test (a == b)
                  LNe -> test (a /= b)
                  LSLt -> test (signed ty a < signed ty b)
                  LSLe -> test (signed ty a <= signed ty b)
                  LSGt -> test (signed ty a > signed ty b)
                  LSGe -> test (signed ty a >= signed ty b)
                  LULt -> test (unsignedLtInt a b)
                  LULe -> test (L.not (unsignedLtInt b a))
                  LUGt -> test (unsignedLtInt b a)
                  LUGe -> test (L.not (unsignedLtInt a b))
                  _ -> m
        _ -> m

rootKindsOf :: LowFunction -> IntMap Int -> Either String RootKinds
rootKindsOf = rootKindsForSites Nothing

rootKindsForSites :: Maybe (IntMap [IntSet]) -> LowFunction -> IntMap Int -> Either String RootKinds
rootKindsForSites sites fn = rootKindsForInput sites (ordinaryInput fn)

rootKindsForInput :: Maybe (IntMap [IntSet]) -> Input -> IntMap Int -> Either String RootKinds
rootKindsForInput sites (Input contract (LowFunction name _ params returns blocks)) offsets =
  let aliases = collectAliases blocks
      labels = L.foldlStrict (\acc (LowBlock label ps _ _) -> if L.null ps then acc else IM.insert label ps acc) IM.empty blocks
      hasStack = L.not (IM.null offsets) || L.any (\(LowBlock _ _ body _) -> L.any isAlloca body) blocks
      ctx = PropCtx labels (if hasStack then "" else name) params
      stack = if hasStack then computeStackAddrs contract ctx offsets blocks else IM.empty
      bind acc (d, t) = IM.insert d t acc
      index (tys, ops) inst =
        let ds = NativeVerify.definitions inst
            ts = L.foldlStrict bind tys ds
            os = L.foldlStrict (\acc (v, _) -> IM.insert v inst acc) ops ds
         in seq ts (seq os (ts, os))
      block (tys, ops) (LowBlock _ ps body _) = L.foldlStrict index (L.foldlStrict bind tys ps, ops) body
   in case L.foldlStrict block (IM.fromList params, IM.empty) blocks of
        (types, defs) ->
          let flow = Flow (Analysis contract defs stack (checkedUnboxes blocks)) ctx (immediateInputs contract defs blocks)
              facts = solve flow blocks
              kinds = classify aliases types (exactEnvs ctx blocks) facts
              checks = Check flow facts aliases kinds sites (ssaSites facts blocks) (bumpTargets contract blocks) returns
           in if IM.size facts /= IM.size types
                then Left "stackmap has unresolved SSA definitions"
                else do
                  let checked = checkedBlocks contract defs blocks
                  checkMemory stack checked
                  _ <- L.foldEither (\_ b -> checkBlock checks b) () checked
                  Right kinds

-- Compact half-open 8-byte-aligned SP byte range [lo, hi) covering all
-- LAlloca stack objects in a Frame (lo >= hi means empty). Avoids per-call-site
-- O(N) list materialization for large legal LAlloca frames (e.g. 1 MiB+).
data AllocaRange = AllocaRange !Int !Int

emptyAllocaRange :: AllocaRange
emptyAllocaRange = AllocaRange 0 0

hasAllocaRange :: AllocaRange -> Bool
hasAllocaRange (AllocaRange lo hi) = lo < hi

allocaRangeOf :: Int -> IntMap Int -> AllocaRange
allocaRangeOf base offsets =
  if IM.null offsets
    then emptyAllocaRange
    else
      let minOff = L.foldlStrict (\best (_, off) -> if off < best then off else best) base (IM.toList offsets)
       in if minOff < 0 || minOff >= base || andInt minOff 7 /= 0 || andInt base 7 /= 0
            then emptyAllocaRange
            else AllocaRange minOff base

-- Arm64 callee-saved GP bit indexing (bits 0..9 = X19..X28).
-- On x86_64, saved_reg_mask / gc_reg_mask / ptr_reg_mask use physical register
-- bit numbers (1<<r) directly; inline 8B sites compact them per target_abi.
encodeArm64DenseReg :: Int -> Int
encodeArm64DenseReg r =
  if r >= 19 && r <= 28 then r - 19 else 0 - 1

encodeArm64DenseMask :: Int -> Int
encodeArm64DenseMask physMask = go physMask 0
  where
    go m acc =
      seq
        m
        ( seq
            acc
            ( if m == 0
                then acc
                else
                  let r = countTrailingZerosInt m
                      bitIdx = encodeArm64DenseReg r
                      acc1 = if bitIdx >= 0 then orInt acc (shiftLInt 1 bitIdx) else acc
                   in go (andInt m (m - 1)) acc1
            )
        )

-- Compact 16-bit gc_reg_mask into the 8-bit inline payload[31:24] encoding
-- matching mlf_sm_expand_compact_regs() in runtime/mlf_stackmap.h.
-- Returns Nothing if an Arm64 register above X26 (X27/X28) or unexpected bit
-- requires the 16-bit overflow header.
compactInlineRegMask :: Int -> Int -> Maybe Int
compactInlineRegMask targetAbi mask =
  if targetAbi == smAbiSysV64
    then
      let allowed = orInt (shiftLInt 1 3) (orInt (shiftLInt 1 5) (orInt (shiftLInt 1 12) (orInt (shiftLInt 1 13) (orInt (shiftLInt 1 14) (shiftLInt 1 15)))))
       in if andInt mask allowed /= mask
            then Nothing
            else
              let c0 = if andInt mask (shiftLInt 1 3) /= 0 then 0x01 else 0
                  c1 = if andInt mask (shiftLInt 1 5) /= 0 then orInt c0 0x02 else c0
                  c2 = if andInt mask (shiftLInt 1 12) /= 0 then orInt c1 0x04 else c1
                  c3 = if andInt mask (shiftLInt 1 13) /= 0 then orInt c2 0x08 else c2
                  c4 = if andInt mask (shiftLInt 1 14) /= 0 then orInt c3 0x10 else c3
                  c5 = if andInt mask (shiftLInt 1 15) /= 0 then orInt c4 0x20 else c4
               in Just c5
    else
      if targetAbi == smAbiWin64
        then
          -- Compact bit 1 belongs to RBP in the decoder and stays clear.
          -- RBX maps to bit 0, RSI/RDI to 2..3 and R12..R15 to 4..7.
          if validMask targetAbi mask
            then
              let rbxBit = unsignedShiftRInt (andInt mask 0x08) 3
                  indexBits = unsignedShiftRInt (andInt mask 0xC0) 4
                  highBits = unsignedShiftRInt (andInt mask 0xF000) 8
               in Just (orInt rbxBit (orInt indexBits highBits))
            else Nothing
        else
          -- Arm64 bits 0..7 (X19..X26) fit inline. X27 and X28 need overflow.
          if mask >= 0 && mask <= 255
            then Just mask
            else Nothing

-- Per-call-site abstract root metadata before PC resolution.
--   siteFrameBytes  : exact sp -> caller_sp delta at this call site
--   siteSavedMask   : x86_64: physical GP bitmask (Win64 excludes RBP);
--                     Arm64: bits 0..9 = X19..X28. Transient frames use 0.
--   siteHasFP       : True on Win64 call frames & all Arm64 call frames
--   siteIsArm64     : True on DarwinArm64/LinuxAAPCS64
--   siteTransient   : True for Defer.hs cold transient frames (always emits
--                     SITE_OVERFLOW | SITE_TRANSIENT + MlfStackMapTransientExt)
--   siteGcRegMask   : x86_64: physical 1<<r; Arm64: bits 0..9 = X19..X28
--   sitePtrRegMask  : same bit numbering, strictly read-only conservative
--   siteGcSlots     : strictly ascending 8-byte aligned SP offsets of LGc slots
--   sitePtrSlots    : strictly ascending 8-byte aligned SP offsets of LPtr slots
--   siteAllocaRange : compact [lo, hi) 8-byte-aligned SP range for LAlloca objects
data CallSiteDesc = CallSiteDesc !Int !Int !Bool !Bool !Bool !Int !Int [Int] [Int] !AllocaRange

siteFrameBytes :: CallSiteDesc -> Int
siteFrameBytes (CallSiteDesc x _ _ _ _ _ _ _ _ _) = x

siteSavedMask :: CallSiteDesc -> Int
siteSavedMask (CallSiteDesc _ x _ _ _ _ _ _ _ _) = x

siteHasFP :: CallSiteDesc -> Bool
siteHasFP (CallSiteDesc _ _ x _ _ _ _ _ _ _) = x

siteIsArm64 :: CallSiteDesc -> Bool
siteIsArm64 (CallSiteDesc _ _ _ x _ _ _ _ _ _) = x

siteTransient :: CallSiteDesc -> Bool
siteTransient (CallSiteDesc _ _ _ _ x _ _ _ _ _) = x

siteGcRegMask :: CallSiteDesc -> Int
siteGcRegMask (CallSiteDesc _ _ _ _ _ x _ _ _ _) = x

sitePtrRegMask :: CallSiteDesc -> Int
sitePtrRegMask (CallSiteDesc _ _ _ _ _ _ x _ _ _) = x

siteGcSlots :: CallSiteDesc -> [Int]
siteGcSlots (CallSiteDesc _ _ _ _ _ _ _ x _ _) = x

sitePtrSlots :: CallSiteDesc -> [Int]
sitePtrSlots (CallSiteDesc _ _ _ _ _ _ _ _ x _) = x

siteAllocaRange :: CallSiteDesc -> AllocaRange
siteAllocaRange (CallSiteDesc _ _ _ _ _ _ _ _ _ x) = x

-- Unresolved per-function stack-map plan carried by Positioned until Fixup
-- resolves each CallSiteDesc 1:1 with its physical call instruction return PC.
data FunctionStackMapPlan = FunctionStackMapPlan !Bool !Bool !Bool !Int !Int [CallSiteDesc]

-- Resolved call site paired 1:1 with its physical call instruction:
--   recRetOffset : return PC byte offset relative to function start
data CallSiteRecord = CallSiteRecord !Int !CallSiteDesc

-- Per-function stack-map bundle (only emitted for functions with >= 1 call site).
data FunctionStackMap = FunctionStackMap !String !Int !Bool !Bool !Bool !Int !Int [CallSiteRecord]

-- Accumulated stack-map functions in reverse emission order + running counts.
data StackMapSection = StackMapSection !Int !Int [FunctionStackMap]

emptyStackMapSection :: StackMapSection
emptyStackMapSection = StackMapSection 0 0 []

hasStackMaps :: StackMapSection -> Bool
hasStackMaps (StackMapSection fnCount _ _) = fnCount > 0

addFunctionStackMap :: FunctionStackMap -> StackMapSection -> StackMapSection
addFunctionStackMap fn@(FunctionStackMap _ _ _ _ _ _ _ sites) sec@(StackMapSection fnCount siteCount revFns) =
  let n = L.length sites
   in if n == 0
        then sec
        else
          let fnCount1 = fnCount + 1
              siteCount1 = siteCount + n
              revFns1 = fn : revFns
           in seq fnCount1 (seq siteCount1 (seq revFns1 (StackMapSection fnCount1 siteCount1 revFns1)))

-- Strict O(N log N) bottom-up merge sort with deduplication and natural-run
-- detection (O(N) on already-sorted/reverse-sorted lists, strictly O(1) stack
-- depth — safe on MLF native 2 MiB stack for arbitrarily large slot lists).
mergeUniqueAsc :: [Int] -> [Int] -> [Int] -> [Int]
mergeUniqueAsc rev xs ys =
  seq
    rev
    ( case (xs, ys) of
        ([], []) -> L.reverse rev
        ([], y : yr) -> mergeUniqueAsc (y : rev) [] yr
        (x : xr, []) -> mergeUniqueAsc (x : rev) xr []
        (x : xr, y : yr) ->
          if x < y
            then mergeUniqueAsc (x : rev) xr ys
            else
              if y < x
                then mergeUniqueAsc (y : rev) xs yr
                else mergeUniqueAsc (x : rev) xr yr
    )

mergeRunPairs :: [[Int]] -> [[Int]] -> [[Int]]
mergeRunPairs acc runs =
  seq
    acc
    ( case runs of
        [] -> acc
        [r] -> r : acc
        r1 : r2 : rest ->
          let merged = mergeUniqueAsc [] r1 r2
           in seq merged (mergeRunPairs (merged : acc) rest)
    )

mergeAllRuns :: [[Int]] -> [Int]
mergeAllRuns runs = case runs of
  [] -> []
  [sorted] -> sorted
  _ -> mergeAllRuns (mergeRunPairs [] runs)

takeAscRun :: Int -> [Int] -> [Int] -> ([Int], [Int])
takeAscRun prev rev rem =
  seq
    prev
    ( seq
        rev
        ( case rem of
            [] -> (L.reverse rev, [])
            x : more ->
              if x > prev
                then takeAscRun x (x : rev) more
                else
                  if x == prev
                    then takeAscRun prev rev more
                    else (L.reverse rev, rem)
        )
    )

takeDescRun :: Int -> [Int] -> [Int] -> ([Int], [Int])
takeDescRun prev asc rem =
  seq
    prev
    ( seq
        asc
        ( case rem of
            [] -> (asc, [])
            x : more ->
              if x < prev
                then takeDescRun x (x : asc) more
                else
                  if x == prev
                    then takeDescRun prev asc more
                    else (asc, rem)
        )
    )

splitRuns :: [[Int]] -> [Int] -> [[Int]]
splitRuns acc xs =
  seq
    acc
    ( case xs of
        [] -> acc
        [x] -> [x] : acc
        x : y : more ->
          if x < y
            then case takeAscRun y [y, x] more of
              (run, rest) -> seq run (splitRuns (run : acc) rest)
            else
              if x > y
                then case takeDescRun y [y, x] more of
                  (run, rest) -> seq run (splitRuns (run : acc) rest)
                else splitRuns acc (y : more)
    )

sortUniqueSlots :: [Int] -> [Int]
sortUniqueSlots xs = mergeAllRuns (splitRuns [] xs)

-- Check whether all gcSlots fit inline in 8-bit base_slot_word (0..255) + 16-bit mask.
tryInlineGcSlots :: [Int] -> Maybe (Int, Int)
tryInlineGcSlots slots = case slots of
  [] -> Just (0, 0)
  firstOff : _ ->
    if firstOff < 0 || andInt firstOff 7 /= 0
      then Nothing
      else
        let baseWord = unsignedShiftRInt firstOff 3
         in if baseWord > 255
              then Nothing
              else packMask baseWord 0 slots
  where
    packMask baseWord mask xs =
      seq
        mask
        ( case xs of
            [] -> Just (baseWord, mask)
            off : rest ->
              if off < 0 || andInt off 7 /= 0
                then Nothing
                else
                  let w = unsignedShiftRInt off 3
                      rel = w - baseWord
                   in if rel < 0 || rel >= 16
                        then Nothing
                        else packMask baseWord (orInt mask (shiftLInt 1 rel)) rest
        )

-- Build 32-bit slot bitmap words from a strictly ascending list of 8-byte SP
-- offsets relative to baseWord. Strict 3-arg tail recursion (Win64 safe).
data BitmapAcc = BitmapAcc !Int !Int [Int]

bitmapLoop :: Int -> BitmapAcc -> [Int] -> Either String (Int, [Int])
bitmapLoop baseWord acc@(BitmapAcc curIdx curWord revWords) slots =
  seq
    curIdx
    ( seq
        curWord
        ( case slots of
            [] ->
              let finalWords = L.reverse (curWord : revWords)
                  wordCnt = curIdx + 1
               in if wordCnt > 65535
                    then Left "stackmap overflow bitmap exceeds 65535 words"
                    else Right (wordCnt, finalWords)
            off : rest ->
              if off < 0 || andInt off 7 /= 0
                then Left "stackmap slot offset is negative or unaligned"
                else
                  let rel = unsignedShiftRInt off 3 - baseWord
                   in if rel < 0
                        then Left "stackmap slot offset precedes base_slot_word"
                        else
                          let wIdx = unsignedShiftRInt rel 5
                              bitIdx = andInt rel 31
                           in if wIdx == curIdx
                                then
                                  let w1 = orInt curWord (shiftLInt 1 bitIdx)
                                   in seq w1 (bitmapLoop baseWord (BitmapAcc curIdx w1 revWords) rest)
                                else
                                  if wIdx < curIdx
                                    then Left "stackmap slot offsets not sorted ascending"
                                    else
                                      if wIdx >= 65535
                                        then Left "stackmap overflow bitmap exceeds 65535 words"
                                        else
                                          let padded = pushZeros (wIdx - curIdx - 1) (curWord : revWords)
                                              w1 = shiftLInt 1 bitIdx
                                           in seq padded (seq w1 (bitmapLoop baseWord (BitmapAcc wIdx w1 padded) rest))
        )
    )
  where
    pushZeros n rev =
      seq
        n
        ( if n <= 0
            then rev
            else pushZeros (n - 1) (0 : rev)
        )

buildBitmap :: Int -> [Int] -> Either String (Int, [Int])
buildBitmap baseWord slots = case slots of
  [] -> Right (0, [])
  _ -> bitmapLoop baseWord (BitmapAcc 0 0 []) slots

-- Validate sorted ptrSlots and return maximum bit index relative to baseWord.
scanPtrSlotsMax :: Int -> Int -> Int -> [Int] -> Either String Int
scanPtrSlotsMax baseWord prevOff maxBit slots =
  seq
    prevOff
    ( seq
        maxBit
        ( case slots of
            [] -> Right maxBit
            off : rest ->
              if off < 0 || andInt off 7 /= 0
                then Left "stackmap slot offset is negative or unaligned"
                else
                  if off <= prevOff
                    then Left "stackmap slot offsets not sorted ascending"
                    else
                      let rel = unsignedShiftRInt off 3 - baseWord
                       in if rel < 0
                            then Left "stackmap slot offset precedes base_slot_word"
                            else
                              let nextMax = if rel > maxBit then rel else maxBit
                               in seq nextMax (scanPtrSlotsMax baseWord off nextMax rest)
        )
    )

data PtrBmpCtx = PtrBmpCtx !Int !Int !Int !Int

data PtrBmpAcc = PtrBmpAcc !Int [Int] [Int]

orWordSlots :: Int -> Int -> Int -> [Int] -> (Int, [Int])
orWordSlots baseWord wIdx word slots =
  seq
    word
    ( case slots of
        [] -> (word, [])
        off : rest ->
          let rel = unsignedShiftRInt off 3 - baseWord
              slotWord = unsignedShiftRInt rel 5
           in if slotWord == wIdx
                then
                  let w1 = orInt word (shiftLInt 1 (andInt rel 31))
                   in seq w1 (orWordSlots baseWord wIdx w1 rest)
                else (word, slots)
    )

-- Strict 3-arg tail-recursive bitmap builder merging a contiguous LAlloca
-- range [startBit, endBit) directly as bulk 32-bit words with sorted ptrSlots
-- (O(words + |ptrSlots|) time, O(1) stack depth).
ptrBitmapLoop :: PtrBmpCtx -> PtrBmpAcc -> Either String (Int, [Int])
ptrBitmapLoop ctx@(PtrBmpCtx baseWord startBit endBit maxWord) (PtrBmpAcc wIdx remSlots revWords) =
  seq
    wIdx
    ( seq
        revWords
        ( if wIdx > maxWord
            then Right (maxWord + 1, L.reverse revWords)
            else
              let wLo = shiftLInt wIdx 5
                  wHi = wLo + 32
                  allocaWord =
                    if endBit <= wLo || startBit >= wHi
                      then 0
                      else
                        let lo = if startBit > wLo then startBit - wLo else 0
                            hi = if endBit < wHi then endBit - wLo else 32
                            len = hi - lo
                         in if len == 32
                              then 0xFFFFFFFF
                              else shiftLInt (shiftLInt 1 len - 1) lo
               in case orWordSlots baseWord wIdx allocaWord remSlots of
                    (finalWord, nextSlots) ->
                      let nextRev = seq finalWord (finalWord : revWords)
                          nextW = wIdx + 1
                       in seq nextRev (seq nextW (ptrBitmapLoop ctx (PtrBmpAcc nextW nextSlots nextRev)))
        )
    )

buildPtrBitmap :: Int -> AllocaRange -> [Int] -> Either String (Int, [Int])
buildPtrBitmap baseWord (AllocaRange aLo aHi) ptrSlots =
  if aLo >= aHi
    then buildBitmap baseWord ptrSlots
    else
      if aLo < 0 || andInt aLo 7 /= 0 || andInt aHi 7 /= 0
        then Left "stackmap alloca range is negative or unaligned"
        else
          let startBit = unsignedShiftRInt aLo 3 - baseWord
              endBit = unsignedShiftRInt aHi 3 - baseWord
           in if startBit < 0 || endBit <= startBit
                then Left "stackmap alloca range precedes base_slot_word"
                else case scanPtrSlotsMax baseWord (0 - 1) (endBit - 1) ptrSlots of
                  Left err -> Left err
                  Right maxBit ->
                    let maxWord = unsignedShiftRInt maxBit 5
                     in if maxWord >= 65535
                          then Left "stackmap overflow bitmap exceeds 65535 words"
                          else ptrBitmapLoop (PtrBmpCtx baseWord startBit endBit maxWord) (PtrBmpAcc 0 ptrSlots [])

minSlotOff :: Maybe Int -> Int -> Either String (Maybe Int)
minSlotOff cur off =
  if off < 0 || andInt off 7 /= 0
    then Left "invalid slot offset"
    else case cur of
      Nothing -> Right (Just off)
      Just best -> Right (Just (if off < best then off else best))

chooseBaseWord :: [Int] -> [Int] -> AllocaRange -> Either String Int
chooseBaseWord gcSlots ptrSlots (AllocaRange aLo aHi) =
  let step1 = case gcSlots of
        [] -> Right Nothing
        g : _ -> minSlotOff Nothing g
      step2 = case step1 of
        Left err -> Left err
        Right m1 -> case ptrSlots of
          [] -> Right m1
          p : _ -> minSlotOff m1 p
      step3 = case step2 of
        Left err -> Left err
        Right m2 ->
          if aLo < aHi
            then
              if andInt aHi 7 /= 0
                then Left "invalid alloca range offset"
                else minSlotOff m2 aLo
            else Right m2
   in case step3 of
        Left err -> Left err
        Right Nothing -> Right 0
        Right (Just off) ->
          let bw = unsignedShiftRInt off 3
           in if bw > 0xFFFFFFFF
                then Left "stackmap base_slot_word exceeds 32-bit range"
                else Right bw

-- Pre-encoded site & overflow pool entry so layout and serialization stay 1-pass.
-- Fields: poolOff, desc, writeTransientExt, baseWord, gcWordCnt, ptrWordCnt, gcWords, ptrWords
data PoolEntry = PoolEntry !Int !CallSiteDesc !Bool !Int !Int !Int [Int] [Int]

data EncodedSite = EncodedSite !Int !Int

-- Fields: name, size, frameAndFl, savedMask, siteCnt, firstSite
data EncodedFn = EncodedFn !String !Int !Int !Int !Int !Int

data PackAcc = PackAcc !Int !Int [EncodedFn] [EncodedSite] [PoolEntry]

-- Use the fields that the decoder sees. An ordinary site's saved area
-- comes from its function header, not from the per-call description.
data SitePackCtx = SitePackCtx !Int !Bool !Int !Int !Int

frameFlags :: Bool -> Bool -> Int
frameFlags fp arm =
  orInt (if fp then fnFlagHasFP else 0) (if arm then fnFlagArm64 else 0)

validFlags :: Int -> Bool -> Int -> Bool
validFlags abi final flags =
  if abi == smAbiSysV64
    then flags == 0
    else
      if abi == smAbiWin64
        then flags == fnFlagHasFP || (L.not final && flags == 0)
        else
          (abi == smAbiDarwinArm64 || abi == smAbiLinuxAapcs64)
            && (flags == orInt fnFlagArm64 fnFlagHasFP || (L.not final && flags == fnFlagArm64))

-- Win64 always uses RBP as the frame pointer. It cannot carry a root
-- or occupy an additional slot in the callee-saved register mask.
validMask :: Int -> Int -> Bool
validMask abi mask =
  let allowed = if abi == smAbiSysV64 then 0xF028 else if abi == smAbiWin64 then 0xF0C8 else 0x03FF
   in andInt mask allowed == mask

-- mlf_sm_usable_frame_bytes excludes the return address and saved
-- registers. Arm64 always saves FP/LR and rounds GP saves up to pairs.
usableFrameBytes :: Int -> Int -> Int -> Int
usableFrameBytes bytes flags saved =
  let count = popCountInt saved
      reserved =
        if andInt flags fnFlagArm64 /= 0
          then 16 * (1 + unsignedShiftRInt (count + 1) 1)
          else 8 * (1 + (if andInt flags fnFlagHasFP /= 0 then 1 else 0) + count)
   in bytes - reserved

validSiteFields :: SitePackCtx -> CallSiteDesc -> Bool
validSiteFields (SitePackCtx abi forceExt frame hdrFlags hdrSaved) (CallSiteDesc bytes saved fp arm transient gc ptr gcSlots ptrSlots (AllocaRange lo hi)) =
  let ext = transient || forceExt
      flags = frameFlags fp arm
      effectiveFlags = if ext then orInt hdrFlags flags else hdrFlags
      effectiveSaved = if ext then saved else hdrSaved
      usable = usableFrameBytes bytes effectiveFlags effectiveSaved
      -- The Win64 callee owns the first four words at every call.
      minSlot = if abi == smAbiWin64 then 32 else 0
      validFrame =
        bytes
          > 0
          && bytes
          <= 0xFFFFFFFF
          && andInt bytes 15
          == 0
          && usable
          >= minSlot
          && (ext || bytes == frame)
          && validFlags abi True flags
          && validFlags abi True effectiveFlags
      roots = orInt gc ptr
      validRegs = validMask abi saved && validMask abi roots && andInt gc ptr == 0
      inside off = off >= minSlot && off < usable && andInt off 7 == 0
      validRange = lo == hi || (lo < hi && inside lo && hi <= usable && andInt hi 7 == 0)
   in validFrame && validRegs && validRange && L.all inside gcSlots && L.all inside ptrSlots

-- Both bitmaps use the same base word. Test the merged pointer bitmap,
-- including all implicit alloca slots, before committing any pool entry.
disjointWords :: [Int] -> [Int] -> Bool
disjointWords gc ptr = case (gc, ptr) of
  (g : gs, p : ps) -> if andInt g p /= 0 then False else disjointWords gs ps
  _ -> True

data SitePackAcc = SitePackAcc !Int !Int !Int [EncodedSite] [PoolEntry]

-- Strictly 3-arg tail-recursive site packer (<= 4 args, Win64 musttail safe).
packSite :: SitePackCtx -> SitePackAcc -> [CallSiteRecord] -> Either String SitePackAcc
packSite ctx@(SitePackCtx targetAbi fnForcedExt _ _ _) acc@(SitePackAcc poolOff count prevRet revSites revPool) records =
  seq
    poolOff
    ( seq
        count
        ( seq
            prevRet
            ( case records of
                [] -> Right acc
                CallSiteRecord retOff desc : rest ->
                  if retOff <= 0 || retOff > 0x00FFFFFF
                    then Left "stackmap return PC offset exceeds 24-bit range"
                    else
                      if retOff <= prevRet
                        then Left "stackmap call site return PC offsets not strictly ascending"
                        else
                          if L.not (validSiteFields ctx desc)
                            then Left "stackmap invalid site frame, register mask or slot"
                            else
                              let isTrans = siteTransient desc || fnForcedExt
                                  hasPtr =
                                    sitePtrRegMask desc
                                      /= 0
                                      || L.not (L.null (sitePtrSlots desc))
                                      || hasAllocaRange (siteAllocaRange desc)
                                  needOverflow =
                                    isTrans || hasPtr
                                  emitOverflow = case chooseBaseWord (siteGcSlots desc) (sitePtrSlots desc) (siteAllocaRange desc) of
                                    Left err -> Left err
                                    Right baseWord -> case buildBitmap baseWord (siteGcSlots desc) of
                                      Left err -> Left err
                                      Right (gcWordsCnt, gcWords) -> case buildPtrBitmap baseWord (siteAllocaRange desc) (sitePtrSlots desc) of
                                        Left err -> Left err
                                        Right (ptrWordsCnt, ptrWords) ->
                                          if L.not (disjointWords gcWords ptrWords)
                                            then Left "stackmap overlapping GC and pointer slots"
                                            else
                                              let sFlags =
                                                    orInt
                                                      siteFlagOverflow
                                                      (orInt (if isTrans then siteFlagTransient else 0) (if hasPtr then siteFlagHasPtr else 0))
                                                  word0 = orInt retOff (shiftLInt sFlags 24)
                                                  site = EncodedSite word0 poolOff
                                                  entry = PoolEntry poolOff desc isTrans baseWord gcWordsCnt ptrWordsCnt gcWords ptrWords
                                                  headBytes = if isTrans then 20 else 12
                                                  nextPoolOff = poolOff + headBytes + 4 * (gcWordsCnt + ptrWordsCnt)
                                                  revSites1 = seq site (site : revSites)
                                                  revPool1 = seq entry (entry : revPool)
                                                  nextAcc = seq nextPoolOff (seq revSites1 (seq revPool1 (SitePackAcc nextPoolOff (count + 1) retOff revSites1 revPool1)))
                                               in seq nextAcc (packSite ctx nextAcc rest)
                               in if needOverflow
                                    then emitOverflow
                                    else case compactInlineRegMask targetAbi (siteGcRegMask desc) of
                                      Nothing -> emitOverflow
                                      Just compactReg -> case tryInlineGcSlots (siteGcSlots desc) of
                                        Nothing -> emitOverflow
                                        Just (baseWord, slotMask) ->
                                          let payload = orInt (andInt slotMask 0xFFFF) (orInt (shiftLInt (andInt baseWord 0xFF) 16) (shiftLInt (andInt compactReg 0xFF) 24))
                                              site = EncodedSite retOff payload
                                              revSites1 = seq site (site : revSites)
                                              nextAcc = seq revSites1 (SitePackAcc poolOff (count + 1) retOff revSites1 revPool)
                                           in seq nextAcc (packSite ctx nextAcc rest)
            )
        )
    )

packFunctions :: Int -> PackAcc -> [FunctionStackMap] -> Either String PackAcc
packFunctions targetAbi acc@(PackAcc siteIdx poolOff revFns revSites revPool) fns =
  seq
    siteIdx
    ( seq
        poolOff
        ( case fns of
            [] -> Right acc
            FunctionStackMap name size isDef hasFP isArm64 frameBytes savedMask sites : rest ->
              if size <= 0 || size > 0xFFFFFFFF || frameBytes < 0 || frameBytes > 0xFFFFFFFF || L.not (validFlags targetAbi False (frameFlags hasFP isArm64)) || L.not (validMask targetAbi savedMask)
                then Left ("function " ++ name ++ " stackmap header field out of range")
                else
                  let forceExt = isDef || frameBytes > 0x00FFFFFF
                      fnFlags = frameFlags hasFP isArm64
                      hdrFrame = if forceExt then 0 else frameBytes
                      hdrSaved = if forceExt then 0 else savedMask
                   in case packSite (SitePackCtx targetAbi forceExt hdrFrame fnFlags hdrSaved) (SitePackAcc poolOff 0 0 revSites revPool) sites of
                        Left err -> Left err
                        Right (SitePackAcc nextPoolOff scnt lastRet revSites1 revPool1) ->
                          if scnt == 0 || scnt > 65535 || lastRet > size
                            then Left ("function " ++ name ++ " stackmap site count or return PC out of range")
                            else
                              let frameAndFl = orInt hdrFrame (shiftLInt fnFlags 24)
                                  efn = EncodedFn name size frameAndFl hdrSaved scnt siteIdx
                                  revFns1 = seq efn (efn : revFns)
                                  nextSiteIdx = siteIdx + scnt
                               in seq nextSiteIdx (seq revFns1 (packFunctions targetAbi (PackAcc nextSiteIdx nextPoolOff revFns1 revSites1 revPool1) rest))
        )
    )

-- Complete serialized MlfStackMapUnit + exact 64-bit fn_addr relocations
-- (reuses Binary.DataFixups so ELF64, Mach-O64, and COFF64 resolve relocations
-- with their existing fast data-reloc paths).
data EncodedStackMap = EncodedStackMap !ByteArray !Int !DataFixups !Int

writeWords :: ByteArray -> Int -> [Int] -> IO Int
writeWords buf pos ws = case ws of
  [] -> ioReturn pos
  w : rest -> do
    putWord buf pos w
    writeWords buf (pos + 4) rest

writePoolEntries :: ByteArray -> Int -> [PoolEntry] -> IO ()
writePoolEntries buf poolBase entries = case entries of
  [] -> ioReturn ()
  PoolEntry off desc hasTransExt baseWord gcCnt ptrCnt gcWords ptrWords : rest -> do
    let p = poolBase + off
    putHalf buf p (siteGcRegMask desc)
    putHalf buf (p + 2) (sitePtrRegMask desc)
    putHalf buf (p + 4) gcCnt
    putHalf buf (p + 6) ptrCnt
    putWord buf (p + 8) baseWord
    pBits <-
      if hasTransExt
        then do
          let trFlags = frameFlags (siteHasFP desc) (siteIsArm64 desc)
          putWord buf (p + 12) (siteFrameBytes desc)
          putHalf buf (p + 16) (siteSavedMask desc)
          putHalf buf (p + 18) trFlags
          ioReturn (p + 20)
        else ioReturn (p + 12)
    p1 <- writeWords buf pBits gcWords
    _ <- writeWords buf p1 ptrWords
    writePoolEntries buf poolBase rest

writeSites :: ByteArray -> Int -> [EncodedSite] -> IO ()
writeSites buf pos sites = case sites of
  [] -> ioReturn ()
  EncodedSite w0 w1 : rest -> do
    putWord buf pos w0
    putWord buf (pos + 4) w1
    writeSites buf (pos + 8) rest

data FnWriteAcc = FnWriteAcc !Int !DataFixups

writeFns :: ByteArray -> FnWriteAcc -> [EncodedFn] -> IO DataFixups
writeFns buf (FnWriteAcc pos relocs) fns =
  seq
    pos
    ( seq
        relocs
        ( case fns of
            [] -> ioReturn relocs
            EncodedFn name size frameAndFl savedMask siteCnt siteFirst : rest -> do
              -- fn_addr slot at +0 is left zeroed; linker fills it via 64-bit reloc.
              putWide buf pos 0
              putWord buf (pos + 8) size
              putWord buf (pos + 12) frameAndFl
              putHalf buf (pos + 16) savedMask
              putHalf buf (pos + 18) siteCnt
              putWord buf (pos + 20) siteFirst
              writeFns buf (FnWriteAcc (pos + 24) (DataFixup pos name 0 relocs)) rest
        )
    )

-- The CGU manifest describes the exact bytes supplied to the object writer.
-- Keep packing, ABI checks and the empty-section convention in one place.
objectWithStats :: Int -> StackMapSection -> (Either String EncodedStackMap -> IO (Either String ByteArray)) -> IO (Either String (ByteArray, Int, Int))
objectWithStats abi section write = do
  result <- encodeStackMapSection abi section
  case result of
    Left err -> ioReturn (Left err)
    Right (EncodedStackMap _ size _ count) -> do
      emitted <- write result
      ioReturn (L.mapEither (\bytes -> (bytes, count, size)) emitted)

-- Serialize an accumulated StackMapSection into one 8-byte aligned MSM1 unit.
-- targetAbi: smAbiSysV64 (1), smAbiWin64 (2), smAbiDarwinArm64 (3), smAbiLinuxAapcs64 (4).
encodeStackMapSection :: Int -> StackMapSection -> IO (Either String EncodedStackMap)
encodeStackMapSection targetAbi (StackMapSection fnCount siteCount revFns) =
  if targetAbi < smAbiSysV64 || targetAbi > smAbiLinuxAapcs64
    then ioReturn (Left "invalid stackmap target ABI")
    else
      if fnCount < 0 || fnCount > 0xFFFFFFFF || siteCount < 0 || siteCount > 0xFFFFFFFF || fnCount /= L.length revFns || (fnCount == 0 && siteCount /= 0)
        then ioReturn (Left "invalid stackmap section counts")
        else
          if fnCount == 0
            then do
              empty <- newByteArray 0 0
              ioReturn (Right (EncodedStackMap empty 0 NoDataFixups 0))
            else
              let orderedFns = L.reverse revFns
               in case packFunctions targetAbi (PackAcc 0 0 [] [] []) orderedFns of
                    Left err -> ioReturn (Left err)
                    Right (PackAcc totalSites rawPoolBytes revEncFns revEncSites revPool) ->
                      let poolBytes = alignTo rawPoolBytes 8
                          fnsOff = 32
                          sitesOff = fnsOff + fnCount * 24
                          poolOff = sitesOff + totalSites * 8
                          unitBytes = poolOff + poolBytes
                       in if totalSites /= siteCount || unitBytes > 2147483647
                            then ioReturn (Left "stackmap site count mismatch or section exceeds 2 GiB")
                            else do
                              buf <- newByteArray unitBytes 0
                              putWord buf 0 stackMapMagic
                              putHalf buf 4 stackMapVersion
                              putHalf buf 6 targetAbi
                              putWord buf 8 fnCount
                              putWord buf 12 totalSites
                              putWord buf 16 poolBytes
                              putWord buf 20 unitBytes
                              putWide buf 24 0
                              relocs <- writeFns buf (FnWriteAcc fnsOff NoDataFixups) (L.reverse revEncFns)
                              writeSites buf sitesOff (L.reverse revEncSites)
                              writePoolEntries buf poolOff (L.reverse revPool)
                              ioReturn (Right (EncodedStackMap buf unitBytes relocs fnCount))

data CopyCtx = CopyCtx !ByteArray !ByteArray !Int

-- 3-argument unrolled DirectIO ByteArray slice copier (O(1) stack, Win64 safe).
copySliceLoop :: CopyCtx -> Int -> Int -> IO ()
copySliceLoop ctx@(CopyCtx src dst dstOff) len i =
  if i >= len
    then ioReturn ()
    else
      if len - i >= 4
        then do
          a <- readByteArray src i
          writeByteArray dst (dstOff + i) a
          b <- readByteArray src (i + 1)
          writeByteArray dst (dstOff + i + 1) b
          c <- readByteArray src (i + 2)
          writeByteArray dst (dstOff + i + 2) c
          d <- readByteArray src (i + 3)
          writeByteArray dst (dstOff + i + 3) d
          copySliceLoop ctx len (i + 4)
        else do
          x <- readByteArray src i
          writeByteArray dst (dstOff + i) x
          copySliceLoop ctx len (i + 1)

copyByteArraySlice :: ByteArray -> ByteArray -> Int -> Int -> IO ()
copyByteArraySlice src dst dstOff len = copySliceLoop (CopyCtx src dst dstOff) len 0
