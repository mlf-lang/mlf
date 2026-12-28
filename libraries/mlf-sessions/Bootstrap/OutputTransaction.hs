-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- All paths are derived from the locked canonical prefix. Recovery neither
-- follows paths supplied by the journal nor opens a private query store.
module Bootstrap.OutputTransaction
  ( pathKind, plainOrAbsent, scratch, replace, check, stamp,
    reserved, recover, install )
where

import Bootstrap.ArtifactPair (attempt, need)
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.Host as Host
import qualified Bootstrap.Separate as Separate
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- Probe the leaf itself. fileExists follows links and cannot distinguish
-- dangling links, FIFOs or an inaccessible parent from absence.
pathKind :: String -> IO (Either String String)
pathKind path =
  let failed = Left ("cannot inspect path: " ++ path)
   in if Host.hasNul path 0
        then ioReturn failed
        else do
          reply <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "path-kind", path])
          ioReturn
            ( case reply of
                "0\0regular\0" -> Right "regular"
                "0\0missing\0" -> Right "missing"
                "0\0directory\0" -> Right "directory"
                "0\0other\0" -> Right "other"
                _ -> failed
            )

-- Return the existing regular files for the physical input checks.
plainOrAbsent :: String -> IO (Either String [String])
plainOrAbsent path = do
  kind <- pathKind path
  let unsafe = Left ("unsafe crate output path: " ++ path)
  case kind of
    Right "missing" -> ioReturn (Right [])
    Right "regular" -> do
      actual <- canonicalPath path
      ioReturn (if eqString actual path then Right [path] else unsafe)
    _ -> ioReturn unsafe

check :: Bool -> String -> IO ()
check good msg = need (if good then Right () else Left msg)

replace :: String -> String -> IO ()
replace src dst = do
  message <- Host.renameNative src dst
  check (eqString message "") ("cannot replace " ++ dst ++ ": " ++ message)

-- Only ever recursively retire the directory just created by this call.
-- Nothing needed for recovery may depend on its continued existence.
scratch :: forall a. String -> (String -> IO a) -> IO a
scratch stem use = do
  let request args = processSupervisor (Host.packProcessFields ("MLF-PROCESS-1" : args))
      size = stringLength stem
  raw <- request ["mkdtemp", stem]
  let dir = stringSlice raw 2 (size + 12)
      hex i = let n = stringCodeAt dir (size + i) in (n >= 48 && n <= 57) || (n >= 97 && n <= 102)
  check (stringLength raw == size + 15 && eqString (stringSlice raw 0 (size + 2)) ("0\0" ++ stem)
      && stringCodeAt raw (size + 14) == 0 && all hex (range 0 11)) "cannot stage crate output"
  result <- attempt (use dir)
  removed <- request ["remove-tree", dir]
  if eqString removed "0\0"
    then need result
    else need (Left (either (\e -> e ++ "\n") (\_ -> "") result ++ "cannot retire crate staging directory " ++ dir))

-- The ticket precedes both reserved files. Retire it last. The staged
-- interface is consumed by the commit rename itself, even when its bytes
-- equal the old interface. Absence of an old file is a distinct state.
reserved :: [String]
reserved = [".mlf-txn", ".mlf-next", ".mlf-previous"]

present file = do
  paths <- plainOrAbsent file >>= need
  ioReturn (not (null paths))

stamp :: ByteArray -> IO String
stamp bytes = do
  n <- lengthByteArray bytes
  digest <- byteArrayDigest bytes
  ioReturn (showInt n ++ ":" ++ digest)

snapshot path = do
  exists <- present path
  if exists then Storage.readRaw path >>= need >>= stamp else ioReturn "-"

ticket prefix oldCI oldCO newCI newCO = do
  name <- byteArrayFromString prefix >>= byteArrayDigest
  let text = Separate.pack ["MLF-PAIR-1",name,oldCI,oldCO,newCI,newCO]
  digest <- byteArrayFromString text >>= byteArrayDigest
  byteArrayFromString (digest ++ text)

readTicket prefix path = do
  -- All six fields together fit in 512 bytes, including the checksum.
  (message,bytes) <- readByteFileOrError path 512
  check (eqString message "") ("cannot read output transaction: " ++ path)
  text <- W.strictUtf8 512 bytes >>= need
  let bad = "invalid output transaction: " ++ path
  check (stringLength text > 64) bad
  case Separate.unpack (stringSlice text 64 (stringLength text - 64)) of
    Right ["MLF-PAIR-1",_,oldCI,oldCO,newCI,newCO] -> do
      expected <- ticket prefix oldCI oldCO newCI newCO
      same <- Storage.sameBytes bytes expected
      check (same && not (eqString newCI "-" || eqString newCO "-")) bad
      ioReturn (oldCI,oldCO,newCI,newCO)
    _ -> need (Left bad)

-- Recovery is idempotent, including interruption while retiring the
-- backup. A different formal pair, a missing rollback source, or a
-- changed staged file is a conflict. Never use a ticket as admission.
settle prefix dir = do
  let marker = prefix ++ ".mlf-txn"
      staging = prefix ++ ".mlf-next"
      backup = prefix ++ ".mlf-previous"
      ci = prefix ++ ".mlfci"
      co = prefix ++ ".mlfco"
      conflict = "inconsistent output transaction: " ++ prefix
      retire path leaf = replace path (dir ++ leaf)
  (oldCI,oldCO,newCI,newCO) <- readTicket prefix marker
  i <- snapshot ci
  o <- snapshot co
  next <- snapshot staging
  prior <- snapshot backup
  let moved = eqString next "-"
      complete = moved && eqString i newCI && eqString o newCO
      -- With next still present and equal old/new objects, the
      -- unchanged pair cannot prove a rollback. Its backup must exist.
      previous = eqString i oldCI && eqString o oldCO
        && (moved || not (eqString oldCO newCO) || eqString prior oldCO)
      partial = not moved && eqString i oldCI && eqString o newCO && eqString prior oldCO
  check ((moved || eqString next newCI) && (eqString prior "-" || eqString prior oldCO)
      && (complete || previous || partial)) conflict
  if complete || previous
    then ioReturn ()
    else if eqString oldCO "-" then retire co "/uncommitted" else replace backup co
  if moved then ioReturn () else retire staging "/unused"
  remains <- present backup
  if remains then retire backup "/retired" else ioReturn ()
  retire marker "/finished"

-- Every cooperating writer runs this in P, even if it does not use Q.
recover :: String -> IO ()
recover prefix = do
  pending <- present (prefix ++ ".mlf-txn")
  if pending
    then scratch (prefix ++ ".recover-") (settle prefix)
    else do
      next <- present (prefix ++ ".mlf-next")
      old <- present (prefix ++ ".mlf-previous")
      check (not (next || old)) ("unowned output transaction files: " ++ prefix)

-- Requires P, a successful recovery and exclusive snapshots. No
-- generation pin is committed here. A late failure is still an error.
install :: String -> ByteArray -> ByteArray -> IO ()
install prefix ci co = scratch (prefix ++ ".install-") (\dir -> do
  let finalCI = prefix ++ ".mlfci"
      finalCO = prefix ++ ".mlfco"
      next = prefix ++ ".mlf-next"
      backup = prefix ++ ".mlf-previous"
      marker = prefix ++ ".mlf-txn"
      write leaf bytes = do
        Storage.writeRaw (dir ++ leaf) bytes >>= need
        actual <- Storage.readRaw (dir ++ leaf) >>= need
        same <- Storage.sameBytes bytes actual
        check same "changed staged output"
      move leaf = replace (dir ++ leaf)
  recover prefix
  oldCI <- snapshot finalCI
  haveCO <- present finalCO
  oldCO <- if haveCO
    then do
      old <- Storage.readRaw finalCO >>= need
      write "/old" old
      stamp old
    else ioReturn "-"
  newCI <- stamp ci
  newCO <- stamp co
  write "/ci" ci
  write "/co" co
  ticket prefix oldCI oldCO newCI newCO >>= write "/ticket"
  move "/ticket" marker
  result <- attempt (do
    if haveCO then move "/old" backup else ioReturn ()
    move "/ci" next
    move "/co" finalCO
    replace next finalCI)
  settled <- attempt (settle prefix dir)
  case (result,settled) of
    (Left e,Left r) -> need (Left (e ++ "\n" ++ r))
    (_,Left r) -> need (Left r)
    _ -> need result)
