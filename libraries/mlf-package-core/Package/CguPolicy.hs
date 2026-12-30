-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.CguPolicy where

import qualified Bootstrap.CguPlan as Plan
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Decide before constructing either plan. The authorization predicate belongs
-- to the checked-block producer. Neither a directory nor a WP grants access.
data Track = ReleaseWholeCrate | DevCguIncremental

data Profile = Release | Dev

data Mode = M1 | M2 | M3

data HelperPolicy = LocalHelpers | SharedHelpers

cacheDomain :: String
cacheDomain = "dev-cgu-v1"

-- Emission is gated by the NCG parser. A linker dialect alone never adds a
-- target. Collapse aliases (including versioned Darwin) before hashing.
canonical :: String -> Either String String
canonical triple = case Target.parseTriple triple of
  Nothing -> Left ("unsupported CGU target: " ++ triple)
  Just target -> Right (Target.targetTriple target)

windows :: String -> Bool
windows triple = case Target.parseTriple triple of
  Just Target.TargetWindowsX86_64 -> True
  _ -> False

darwin :: String -> Bool
darwin triple = case Target.parseTriple triple of
  Just Target.TargetDarwinArm64 -> True
  _ -> False

supported :: String -> Bool
supported triple = L.isJust (Target.parseTriple triple)

choose :: Profile -> Bool -> String -> String -> Bool -> Either String Track
choose profile noIncremental incrementalEnv triple authorized =
  if L.not (L.elem eqString incrementalEnv ["", "0", "1"])
    then Left ("invalid MLF_INCREMENTAL value (expected 0 or 1): " ++ incrementalEnv)
    else
      Right
        ( case profile of
            Release -> ReleaseWholeCrate
            Dev ->
              if noIncremental || eqString incrementalEnv "0" || L.not (supported triple) || L.not authorized
                then ReleaseWholeCrate
                else DevCguIncremental
        )

dispatch :: forall a. Track -> IO a -> IO a -> IO a
dispatch track whole incremental =
  case track of
    ReleaseWholeCrate -> whole
    DevCguIncremental -> incremental

modeName :: Mode -> String
modeName mode = case mode of
  M1 -> "M1"
  M2 -> "M2"
  M3 -> "M3"

helperName :: HelperPolicy -> String
helperName policy = case policy of
  LocalHelpers -> "LocalHelpers"
  SharedHelpers -> "SharedHelpers"

-- Call selection only. This is never a demand or strictness fact.
adapterCap :: String -> Int
adapterCap triple = if windows triple then 3 else 4

canonicalArity :: String -> Int -> Bool
canonicalArity triple k = supported triple && k > 0 && k <= adapterCap triple

-- The checked scheme, use site and ABI must all agree. Zero arguments
-- include a bare value occurrence. Neither a prefix nor an oversaturated
-- use is a canonical call.
canonicalCall :: String -> XType -> Int -> Bool
canonicalCall triple ty supplied =
  canonicalArity triple supplied && Plan.adapterArity (Plan.AdapterCap (adapterCap triple)) ty == supplied

adapterPolicy :: String -> String
adapterPolicy triple = "M2-k1-" ++ showInt (adapterCap triple)

-- Charge a conservative peak MiB estimate per chunk, independent of the
-- estimated codegen work (bytes). Reserve the linker's memory upstream.
data Budget = Budget Int Int

data Chunk a = Chunk Int Int a

memory :: forall a. Chunk a -> Int
memory (Chunk _ peak _) = peak

-- Longest jobs first, plan position as the stable tie break.
compareJob :: forall a. (Int, Chunk a) -> (Int, Chunk a) -> Int
compareJob (i, Chunk left _ _) (j, Chunk right _ _) =
  if left == right then L.compareInt i j else L.compareInt right left

admit :: forall a. Budget -> [Chunk a] -> Either String Int
admit (Budget workers limit) chunks =
  let valid (Chunk weight peak _) = weight >= 0 && peak > 0 && peak <= limit
   in if workers < 1 || limit < 1 || L.not (L.all valid chunks)
        then Left "invalid CGU budget or oversized chunk"
        else Right (L.min workers (L.length chunks))

-- Take the longest remaining job that fits each available slot. Subtract
-- from a nonnegative balance so even near-maxInt estimates cannot wrap.
batch :: forall a. Budget -> [(Int, Chunk a)] -> ([(Int, Chunk a)], [(Int, Chunk a)])
batch (Budget workers limit) pending =
  let takeJobs slots free (selected, deferred) rest =
        if slots == 0 || free == 0
          then (L.reverse selected, L.foldlStrict (\xs x -> x : xs) rest deferred)
          else case rest of
            [] -> (L.reverse selected, L.reverse deferred)
            job@(_, chunk) : more ->
              let charge = memory chunk
               in if charge > free
                    then takeJobs slots free (selected, job : deferred) more
                    else takeJobs (slots - 1) (free - charge) (job : selected, deferred) more
   in takeJobs workers limit ([], []) pending
