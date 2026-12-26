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
    allocaSlotsOf,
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
    copyByteArraySlice,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.Binary (DataFixups (..), alignTo, putHalf, putWide, putWord)
import Bootstrap.Native.LowIR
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

-- Virtual register pointer classification extracted from LowFunction,
-- synchronized with Select.hs alias collapsing (`aliasOf` with v < d):
--   gcRegs     : exact LGc MlfValue* (movable & updatable in-place; includes
--                1-capture closure `env :: LPtr` used solely via LBitcast LPtr->LGc)
--   ptrRegs    : LPtr + any alias class used as LPtr (e.g. mlf.force.enter
--                thunk pointer, MlfEnv*, compact-closure MlfObj+16 pseudo-env,
--                LAlloca, or non-aliased LBitcast LGc|LPtr <-> LI64) — strictly
--                read-only conservative pin/mark, NEVER rewritten in-place!
--   scalarRegs : all other defined LowIR virtuals (LI*/LF64) for strict
--                closed-world completeness checking at every call site.
data RootKinds = RootKinds !IntSet !IntSet !IntSet

emptyRootKinds :: RootKinds
emptyRootKinds = RootKinds IS.empty IS.empty IS.empty

lowBitWidth :: LowType -> Int
lowBitWidth ty = case ty of
  LI1 -> 1
  LI8 -> 8
  LI16 -> 16
  LI32 -> 32
  _ -> 64

lowIsDouble :: LowType -> Bool
lowIsDouble ty = case ty of
  LF64 -> True
  _ -> False

lowIsInt :: LowType -> Bool
lowIsInt ty = case ty of
  LI1 -> True
  LI8 -> True
  LI16 -> True
  LI32 -> True
  LI64 -> True
  _ -> False

-- Mirror Select.hs aliasOf exactly so alias equivalence classes match
-- post-Select virtual register IDs identically on X86_64 and Arm64.
aliasOfInst :: LowInst -> Maybe (Int, Int)
aliasOfInst i = case i of
  LCopy d _ (LReg v) -> Just (d, v)
  LUnary d dest (LBitcast src) (LReg v) ->
    if lowBitWidth src == lowBitWidth dest && lowIsDouble src == lowIsDouble dest
      then Just (d, v)
      else Nothing
  LUnary d dest (LZExt src) (LReg v) ->
    if lowBitWidth src < lowBitWidth dest && lowIsInt dest then Just (d, v) else Nothing
  LBin d LPtr LAdd (LReg v) (LImm 0) -> Just (d, v)
  _ -> Nothing

rememberAlias :: IntMap Int -> LowInst -> IntMap Int
rememberAlias table i = case aliasOfInst i of
  Nothing -> table
  Just (d, v) ->
    if v >= d
      then table
      else
        let root = IM.findWithDefault v v table
            next = IM.insert d root table
         in seq root (seq next next)

resolveAlias :: IntMap Int -> Int -> Int
resolveAlias table v = case IM.lookup v table of
  Just n -> if n == v then v else resolveAlias table n
  Nothing -> v

collectAliases :: IntMap Int -> [LowBlock] -> IntMap Int
collectAliases acc blocks =
  seq
    acc
    ( case blocks of
        [] -> acc
        LowBlock _ _ body _ : rest ->
          let acc1 = L.foldlStrict rememberAlias acc body
           in seq acc1 (collectAliases acc1 rest)
    )

data KindSets = KindSets !IntSet !IntSet !IntSet !IntSet

addDefKind :: IntMap Int -> KindSets -> Int -> LowType -> KindSets
addDefKind aliases (KindSets hasGc hasPtr ptrUsed allDefs) v ty =
  let r = resolveAlias aliases v
      defs1 = IS.insert v (IS.insert r allDefs)
   in seq
        r
        ( seq
            defs1
            ( case ty of
                LGc ->
                  let gc1 = IS.insert r hasGc
                   in seq gc1 (KindSets gc1 hasPtr ptrUsed defs1)
                LPtr ->
                  let p1 = IS.insert r hasPtr
                   in seq p1 (KindSets hasGc p1 ptrUsed defs1)
                _ -> KindSets hasGc hasPtr ptrUsed defs1
            )
        )

markPtrVal :: IntMap Int -> KindSets -> LowValue -> KindSets
markPtrVal aliases ks@(KindSets hasGc hasPtr ptrUsed allDefs) val = case val of
  LReg v ->
    let r = resolveAlias aliases v
        pu1 = IS.insert r ptrUsed
     in seq r (seq pu1 (KindSets hasGc hasPtr pu1 allDefs))
  _ -> ks

markPtrIfType :: IntMap Int -> LowType -> KindSets -> LowValue -> KindSets
markPtrIfType aliases ty ks val = case ty of
  LPtr -> markPtrVal aliases ks val
  _ -> ks

addTypedBindings :: IntMap Int -> KindSets -> [(Int, LowType)] -> KindSets
addTypedBindings aliases ks bindings = case bindings of
  [] -> ks
  (v, ty) : rest ->
    let ks1 = addDefKind aliases ks v ty
     in seq ks1 (addTypedBindings aliases ks1 rest)

scanPtrArgs :: IntMap Int -> KindSets -> [(LowType, LowValue)] -> KindSets
scanPtrArgs aliases ks args = case args of
  [] -> ks
  (ty, val) : rest ->
    let ks1 = markPtrIfType aliases ty ks val
     in seq ks1 (scanPtrArgs aliases ks1 rest)

scanPtrRetVals :: IntMap Int -> [LowType] -> KindSets -> [LowValue] -> KindSets
scanPtrRetVals aliases tys ks vals = case (tys, vals) of
  (ty : moreTys, val : moreVals) ->
    let ks1 = markPtrIfType aliases ty ks val
     in seq ks1 (scanPtrRetVals aliases moreTys ks1 moreVals)
  _ -> ks

scanPtrEdge :: IntMap Int -> IntMap [(Int, LowType)] -> KindSets -> LowEdge -> KindSets
scanPtrEdge aliases blockParams ks (LowEdge target vals) =
  let walk params vs acc = case (params, vs) of
        ((_, ty) : moreP, val : moreV) ->
          let acc1 = markPtrIfType aliases ty acc val
           in seq acc1 (walk moreP moreV acc1)
        _ -> acc
   in walk (IM.findWithDefault [] target blockParams) vals ks

scanPtrArms :: IntMap Int -> IntMap [(Int, LowType)] -> KindSets -> [(Int, LowEdge)] -> KindSets
scanPtrArms aliases blockParams ks arms = case arms of
  [] -> ks
  (_, edge) : rest ->
    let ks1 = scanPtrEdge aliases blockParams ks edge
     in seq ks1 (scanPtrArms aliases blockParams ks1 rest)

scanInstKind :: IntMap Int -> KindSets -> LowInst -> KindSets
scanInstKind aliases ks inst = case inst of
  LCopy d ty x ->
    let ks1 = addDefKind aliases ks d ty
     in markPtrIfType aliases ty ks1 x
  LBin d ty _ x y ->
    let ks1 = addDefKind aliases ks d ty
        ks2 = markPtrIfType aliases ty ks1 x
     in markPtrIfType aliases ty ks2 y
  LCmp d ty _ x y ->
    let ks1 = addDefKind aliases ks d LI1
        ks2 = markPtrIfType aliases ty ks1 x
     in markPtrIfType aliases ty ks2 y
  LSelect d ty _ x y ->
    let ks1 = addDefKind aliases ks d ty
        ks2 = markPtrIfType aliases ty ks1 x
     in markPtrIfType aliases ty ks2 y
  LUnary d ty op x ->
    let ks1 = addDefKind aliases ks d ty
     in case op of
          LBitcast LPtr -> case ty of
            -- LBitcast LPtr -> LGc does NOT mark the source as ptrUsed so
            -- 1-capture closure `env :: LPtr` (used solely via cast to LGc)
            -- stays exact movable LGc.
            LGc -> ks1
            _ ->
              let ks2 = markPtrVal aliases ks1 x
               in markPtrVal aliases ks2 (LReg d)
          LBitcast LGc -> case ty of
            LI64 -> case x of
              -- If not aliased (s >= d), mark d conservatively in ptrUsed.
              LReg s -> if s >= d then markPtrVal aliases ks1 (LReg d) else ks1
              _ -> ks1
            _ -> ks1
          LBitcast LI64 -> case ty of
            LGc -> case x of
              -- Unaliased LI64 -> LGc: pin source conservatively so a live
              -- raw bit-copy across an earlier call is never missed.
              LReg s -> if s >= d then markPtrVal aliases ks1 x else ks1
              _ -> ks1
            LPtr -> markPtrVal aliases ks1 x
            _ -> ks1
          _ -> ks1
  LOverflow d f _ _ _ -> addDefKind aliases (addDefKind aliases ks d LI64) f LI1
  LLoad d ty base _ ->
    let ks1 = addDefKind aliases ks d ty
     in markPtrVal aliases ks1 base
  LStore ty val base _ ->
    let ks1 = markPtrVal aliases ks base
     in markPtrIfType aliases ty ks1 val
  LAlloca d _ _ ->
    let ks1 = addDefKind aliases ks d LPtr
     in markPtrVal aliases ks1 (LReg d)
  LCall rets fn args ->
    let ks1 = addTypedBindings aliases ks rets
        ks2 = markPtrVal aliases ks1 fn
     in scanPtrArgs aliases ks2 args

scanInstsKind :: IntMap Int -> KindSets -> [LowInst] -> KindSets
scanInstsKind aliases ks insts = case insts of
  [] -> ks
  i : rest ->
    let ks1 = scanInstKind aliases ks i
     in seq ks1 (scanInstsKind aliases ks1 rest)

data TermCtx = TermCtx !(IntMap Int) !(IntMap [(Int, LowType)]) [LowType]

scanTermKind :: TermCtx -> KindSets -> LowTerm -> KindSets
scanTermKind (TermCtx aliases blockParams retTypes) ks term = case term of
  LRet vals -> scanPtrRetVals aliases retTypes ks vals
  LJump e -> scanPtrEdge aliases blockParams ks e
  LBranch _ e1 e2 -> scanPtrEdge aliases blockParams (scanPtrEdge aliases blockParams ks e1) e2
  LSwitch _ _ arms def -> scanPtrEdge aliases blockParams (scanPtrArms aliases blockParams ks arms) def
  LTail fn args -> scanPtrArgs aliases (markPtrVal aliases ks fn) args
  LTryBump _ _ _ _ -> ks
  LTrap -> ks

scanBlocksKind :: TermCtx -> KindSets -> [LowBlock] -> KindSets
scanBlocksKind ctx@(TermCtx aliases _ _) ks blocks = case blocks of
  [] -> ks
  LowBlock _ bparams insts term : rest ->
    let ks1 = addTypedBindings aliases ks bparams
        ks2 = seq ks1 (scanInstsKind aliases ks1 insts)
        ks3 = seq ks2 (scanTermKind ctx ks2 term)
     in seq ks3 (scanBlocksKind ctx ks3 rest)

buildBlockParamMap :: IntMap [(Int, LowType)] -> [LowBlock] -> IntMap [(Int, LowType)]
buildBlockParamMap acc blocks =
  seq
    acc
    ( case blocks of
        [] -> acc
        LowBlock lbl bparams _ _ : rest ->
          if L.null bparams
            then buildBlockParamMap acc rest
            else
              let acc1 = IM.insert lbl bparams acc
               in seq acc1 (buildBlockParamMap acc1 rest)
    )

-- Partition all defined virtual IDs (and their alias roots) into disjoint
-- (gcRegs, ptrRegs, scalarRegs) sets.
finalizeKinds :: IntMap Int -> KindSets -> RootKinds
finalizeKinds aliases (KindSets hasGc hasPtr ptrUsed allDefs) =
  let step acc@(RootKinds gc ptr sc) v =
        let r = resolveAlias aliases v
         in if IS.member r ptrUsed
              then let ptr1 = IS.insert v ptr in seq ptr1 (RootKinds gc ptr1 sc)
              else
                if IS.member r hasGc
                  then let gc1 = IS.insert v gc in seq gc1 (RootKinds gc1 ptr sc)
                  else
                    if IS.member r hasPtr
                      then let ptr1 = IS.insert v ptr in seq ptr1 (RootKinds gc ptr1 sc)
                      else let sc1 = IS.insert v sc in seq sc1 (RootKinds gc ptr sc1)
   in L.foldlStrict step emptyRootKinds (IS.toList allDefs)

-- Strict alias-aware extraction of LGc / LPtr / scalar virtual register sets
-- directly from a verified LowFunction (every worker <= 3 args, O(1) stack).
rootKindsOf :: LowFunction -> RootKinds
rootKindsOf (LowFunction _ _ params retTypes blocks) =
  let aliases = collectAliases IM.empty blocks
      blockParams = buildBlockParamMap IM.empty blocks
      ctx = TermCtx aliases blockParams retTypes
      ks0 = addTypedBindings aliases (KindSets IS.empty IS.empty IS.empty IS.empty) params
      ks1 = seq ks0 (scanBlocksKind ctx ks0 blocks)
   in finalizeKinds aliases ks1

-- Extract every 8-byte SP slot offset covering LAlloca stack objects in a Frame:
-- when `offsets` is non-empty, `min(offsets)` equals `area` (16B-aligned) and
-- `base` equals `area + alignUp totalAllocaSize 8`.
allocaSlotsOf :: Int -> IntMap Int -> [Int]
allocaSlotsOf base offsets =
  if IM.null offsets
    then []
    else
      let minOff = IM.foldlWithKey (\best _ off -> if off < best then off else best) base offsets
          build cur rev =
            seq
              cur
              ( seq
                  rev
                  ( if cur >= base
                      then L.reverse rev
                      else build (cur + 8) (cur : rev)
                  )
              )
       in if minOff < 0 || minOff >= base || andInt minOff 7 /= 0 || andInt base 7 /= 0
            then []
            else build minOff []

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
          let allowed =
                orInt
                  (shiftLInt 1 3)
                  ( orInt
                      (shiftLInt 1 5)
                      ( orInt
                          (shiftLInt 1 6)
                          (orInt (shiftLInt 1 7) (orInt (shiftLInt 1 12) (orInt (shiftLInt 1 13) (orInt (shiftLInt 1 14) (shiftLInt 1 15)))))
                      )
                  )
           in if andInt mask allowed /= mask
                then Nothing
                else
                  let c0 = if andInt mask (shiftLInt 1 3) /= 0 then 0x01 else 0
                      c1 = if andInt mask (shiftLInt 1 5) /= 0 then orInt c0 0x02 else c0
                      c2 = if andInt mask (shiftLInt 1 6) /= 0 then orInt c1 0x04 else c1
                      c3 = if andInt mask (shiftLInt 1 7) /= 0 then orInt c2 0x08 else c2
                      c4 = if andInt mask (shiftLInt 1 12) /= 0 then orInt c3 0x10 else c3
                      c5 = if andInt mask (shiftLInt 1 13) /= 0 then orInt c4 0x20 else c4
                      c6 = if andInt mask (shiftLInt 1 14) /= 0 then orInt c5 0x40 else c5
                      c7 = if andInt mask (shiftLInt 1 15) /= 0 then orInt c6 0x80 else c6
                   in Just c7
        else
          -- Arm64 (DarwinArm64 / LinuxAAPCS64): bits 0..7 = X19..X26 fit inline;
          -- X27 (bit 8) or X28 (bit 9) falls back to overflow 16-bit gc_reg_mask.
          if mask >= 0 && mask <= 255
            then Just mask
            else Nothing

-- Per-call-site abstract root metadata before PC resolution.
--   siteFrameBytes : exact sp -> caller_sp delta at this call site
--   siteSavedMask  : x86_64: physical GP bitmask (Win64 excludes RBP);
--                    Arm64: bits 0..9 = X19..X28. Transient frames use 0.
--   siteHasFP      : True on Win64 call frames & all Arm64 call frames
--   siteIsArm64    : True on DarwinArm64/LinuxAAPCS64
--   siteTransient  : True for Defer.hs cold transient frames (always emits
--                    SITE_OVERFLOW | SITE_TRANSIENT + MlfStackMapTransientExt)
--   siteGcRegMask  : x86_64: physical 1<<r; Arm64: bits 0..9 = X19..X28
--   sitePtrRegMask : same bit numbering, strictly read-only conservative
--   siteGcSlots    : strictly ascending 8-byte aligned SP offsets of LGc slots
--   sitePtrSlots   : strictly ascending 8-byte aligned SP offsets of LPtr/LAlloca slots
data CallSiteDesc = CallSiteDesc !Int !Int !Bool !Bool !Bool !Int !Int [Int] [Int]

siteFrameBytes :: CallSiteDesc -> Int
siteFrameBytes (CallSiteDesc x _ _ _ _ _ _ _ _) = x

siteSavedMask :: CallSiteDesc -> Int
siteSavedMask (CallSiteDesc _ x _ _ _ _ _ _ _) = x

siteHasFP :: CallSiteDesc -> Bool
siteHasFP (CallSiteDesc _ _ x _ _ _ _ _ _) = x

siteIsArm64 :: CallSiteDesc -> Bool
siteIsArm64 (CallSiteDesc _ _ _ x _ _ _ _ _) = x

siteTransient :: CallSiteDesc -> Bool
siteTransient (CallSiteDesc _ _ _ _ x _ _ _ _) = x

siteGcRegMask :: CallSiteDesc -> Int
siteGcRegMask (CallSiteDesc _ _ _ _ _ x _ _ _) = x

sitePtrRegMask :: CallSiteDesc -> Int
sitePtrRegMask (CallSiteDesc _ _ _ _ _ _ x _ _) = x

siteGcSlots :: CallSiteDesc -> [Int]
siteGcSlots (CallSiteDesc _ _ _ _ _ _ _ x _) = x

sitePtrSlots :: CallSiteDesc -> [Int]
sitePtrSlots (CallSiteDesc _ _ _ _ _ _ _ _ x) = x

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

-- Insert into a strictly ascending unique list of 8-byte SP slot offsets.
insertSlot :: Int -> [Int] -> [Int]
insertSlot x xs = case xs of
  [] -> [x]
  y : ys ->
    if x < y
      then x : y : ys
      else
        if x == y
          then y : ys
          else y : insertSlot x ys

sortUniqueSlots :: [Int] -> [Int]
sortUniqueSlots = L.foldlStrict (\acc x -> insertSlot x acc) []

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

chooseBaseWord :: [Int] -> [Int] -> Either String Int
chooseBaseWord gcSlots ptrSlots = case (gcSlots, ptrSlots) of
  ([], []) -> Right 0
  (g : _, []) ->
    if g < 0 || andInt g 7 /= 0 then Left "invalid gc slot offset" else Right (unsignedShiftRInt g 3)
  ([], p : _) ->
    if p < 0 || andInt p 7 /= 0 then Left "invalid ptr slot offset" else Right (unsignedShiftRInt p 3)
  (g : _, p : _) ->
    let m = if g < p then g else p
     in if m < 0 || andInt m 7 /= 0 then Left "invalid slot offset" else Right (unsignedShiftRInt m 3)

-- Pre-encoded site & overflow pool entry so layout and serialization stay 1-pass.
-- Fields: poolOff, desc, writeTransientExt, baseWord, gcWordCnt, ptrWordCnt, gcWords, ptrWords
data PoolEntry = PoolEntry !Int !CallSiteDesc !Bool !Int !Int !Int [Int] [Int]

data EncodedSite = EncodedSite !Int !Int

-- Fields: name, size, frameAndFl, savedMask, siteCnt, firstSite
data EncodedFn = EncodedFn !String !Int !Int !Int !Int !Int

data PackAcc = PackAcc !Int !Int [EncodedFn] [EncodedSite] [PoolEntry]

data SitePackCtx = SitePackCtx !Int !Bool

data SitePackAcc = SitePackAcc !Int !Int !Int [EncodedSite] [PoolEntry]

-- Strictly 3-arg tail-recursive site packer (<= 4 args, Win64 musttail safe).
packSite :: SitePackCtx -> SitePackAcc -> [CallSiteRecord] -> Either String SitePackAcc
packSite ctx@(SitePackCtx targetAbi fnForcedExt) acc@(SitePackAcc poolOff count prevRet revSites revPool) records =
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
                          let isTrans = siteTransient desc || fnForcedExt
                              hasPtr = sitePtrRegMask desc /= 0 || L.not (L.null (sitePtrSlots desc))
                              needOverflow =
                                isTrans
                                  || hasPtr
                                  || siteFrameBytes desc
                                  > 0x00FFFFFF
                              emitOverflow = case chooseBaseWord (siteGcSlots desc) (sitePtrSlots desc) of
                                Left err -> Left err
                                Right baseWord -> case buildBitmap baseWord (siteGcSlots desc) of
                                  Left err -> Left err
                                  Right (gcWordsCnt, gcWords) -> case buildBitmap baseWord (sitePtrSlots desc) of
                                    Left err -> Left err
                                    Right (ptrWordsCnt, ptrWords) ->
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
              let forceExt = isDef || frameBytes > 0x00FFFFFF
               in case packSite (SitePackCtx targetAbi forceExt) (SitePackAcc poolOff 0 0 revSites revPool) sites of
                    Left err -> Left err
                    Right (SitePackAcc nextPoolOff scnt _ revSites1 revPool1) ->
                      if scnt > 65535
                        then Left ("function " ++ name ++ " exceeds 65535 stackmap call sites")
                        else
                          let fnFlags =
                                orInt
                                  (if hasFP then fnFlagHasFP else 0)
                                  (if isArm64 then fnFlagArm64 else 0)
                              hdrFrame = if forceExt then 0 else frameBytes
                              frameAndFl = orInt (andInt hdrFrame 0x00FFFFFF) (shiftLInt fnFlags 24)
                              hdrSaved = if forceExt then 0 else savedMask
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
          let trFlags =
                orInt
                  (if siteHasFP desc then fnFlagHasFP else 0)
                  (if siteIsArm64 desc then fnFlagArm64 else 0)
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

-- Serialize an accumulated StackMapSection into one 8-byte aligned MSM1 unit.
-- targetAbi: smAbiSysV64 (1), smAbiWin64 (2), smAbiDarwinArm64 (3), smAbiLinuxAapcs64 (4).
encodeStackMapSection :: Int -> StackMapSection -> IO (Either String EncodedStackMap)
encodeStackMapSection targetAbi (StackMapSection fnCount _ revFns) =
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
               in if unitBytes > 2147483647
                    then ioReturn (Left "stackmap section exceeds 2 GiB")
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
