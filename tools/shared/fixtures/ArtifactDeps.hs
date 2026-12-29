-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Main where

import qualified Bootstrap.ArtifactDeps as D
import qualified Bootstrap.ArtifactOwners as O
import Bootstrap.ArtifactReader (checked, require)
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.Module as F
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

owner = O.Owner "p" "M"

key = O.Key "p" (F.Entity "M" "x" F.Value)

link = O.Exposed key

facet = D.Observed D.Scheme "Int" True ""

use = D.Use link facet

candidate = D.Candidate D.Dictionary link "eq" True True

record group probes uses sites =
  D.DepSet (D.Guard owner "v" "s" group) D.KeepRaw probes uses sites (D.Relay "r") (D.Emission "e")

simple group = record group [] [] []

probe = D.Probe 0 D.Ordinary F.Terms "x" (D.Hit key facet)

miss = D.Probe 1 D.Implicit F.Terms "y" D.Miss

site = D.Site "a" "δ" ["g"] [candidate] (D.Chosen 0)

sample = record "a" [probe, miss] [use] [site]

need :: forall a. Either String a -> IO a
need = L.either panic ioReturn

expectLeft :: forall a. String -> Either String a -> IO ()
expectLeft message value = case value of
  Left why -> require (eqString message why) why
  Right _ -> panic message

reject :: forall a. String -> Either String a -> IO ()
reject why value = case value of
  Left _ -> ioReturn ()
  Right _ -> panic why

snapshot = D.Snapshot D.Admitted D.ValidSelectors D.Coherent

decision :: D.Decision -> Int
decision result = case result of
  D.Green D.SamePorts D.SameOutput -> 0
  D.Green D.RefreshPorts D.Repack -> 1
  D.Red D.LookupChanged -> 2
  D.Red D.ContractChanged -> 3
  D.Red D.EvidenceChanged -> 4
  D.Red D.GuardChanged -> 5
  D.Red D.StaleRecord -> 6
  D.Red D.Inconsistent -> 7
  D.Red D.SelectorFailed -> 8
  D.Red D.AuthorityChanged -> 9
  D.Red D.NeedsAdaptation -> 10
  D.Red D.MissingProof -> 11
  _ -> panic "unexpected decision"

semantics :: IO ()
semantics = do
  let surface = O.Alias "x" key
      port = O.Shared link (O.Scheme XBot True)
      current s = D.compareDepSet sample (snapshot sample) s
      verify n d = require (decision d == n) "cutoff decision"
      edit n row = verify n (current (snapshot row))
      guard = D.Guard owner "v" "s" "a"
      adapted = D.DepSet guard D.AdaptedBody [probe] [use] [site] (D.Relay "r") (D.Emission "e")
  table <- need (O.assemble [O.Scope owner [] [surface]] [O.Block owner [port]])
  need (D.checkDemand table sample)
  reject "authority" (D.checkLinks table (O.Owner "q" "M") [use])
  reject "protection" (D.checkLinks table owner [D.Use link (D.Observed D.Scheme "Int" False "")])
  let stale = O.Exposed (O.Key "p" (F.Entity "M" "gone" F.Value))
      trace active = record "a" [] [] [D.Site "a" "v" [] [D.Candidate D.Derived stale "t" True active] D.Absent]
  need (D.checkDemand table (trace False))
  reject "active missing candidate" (D.checkDemand table (trace True))
  edit 0 sample
  edit 1 (D.DepSet guard D.KeepRaw [probe, miss] [use] [site] (D.Relay "n") (D.Emission "o"))
  edit 2 (record "a" [probe] [use] [site])
  edit 3 (record "a" [probe, miss] [D.Use link D.Identity] [site])
  edit 4 (record "a" [probe, miss] [use] [D.Site "a" "δ" ["g"] [candidate] (D.Given 0)])
  edit 5 (simple "b")
  verify 6 (D.compareDepSet (simple "b") (snapshot sample) (snapshot sample))
  verify 7 (current (D.Snapshot D.Denied D.InvalidSelectors D.Overlap sample))
  verify 8 (current (D.Snapshot D.Denied D.InvalidSelectors D.Coherent sample))
  verify 9 (current (D.Snapshot D.Denied D.ValidSelectors D.Coherent sample))
  edit 10 adapted
  verify 11 (current (D.Snapshot D.Incomplete D.ValidSelectors D.Coherent sample))
  case D.retain adapted of
    D.DepSet _ D.AdaptedBody [] [] [] _ _ -> ioReturn ()
    _ -> panic "reused adapted body"

produce :: [D.DepSet] -> IO (Either String (Maybe (D.DepSet, [D.DepSet])))
produce rows = case rows of
  [] -> ioReturn (Right Nothing)
  x : xs -> ioReturn (Right (Just (x, xs)))

count :: Int -> D.DepSet -> Either String Int
count n _ = Right (n + 1)

-- A producer that completes immediately could otherwise replace a
-- destination before cleanup reports that the path was relative.
invalidPath budget path = do
  called <- newByteArray 1 0
  let next _ = do
        writeByteArray called 0 1
        ioReturn (Right Nothing)
  result <- D.writeStream budget 1024 path next ()
  seen <- readByteArray called 0
  require (seen == 0) "producer called for invalid output"
  expectLeft "DP output path" result

siteLimits = do
  -- The site consumes one cell, leaving two for both nested vectors.
  -- A strict fold over the entire spine would force the panic tails.
  budget <- need (D.start (W.Limits 65536 3 4096 65536 20 20 100 65536) 65536)
  let encodeSite gs cs = D.encode budget (record "a" [] [] [D.Site "a" "ctx" gs cs D.Absent])
      over = expectLeft "DP order, selection or count"
  _ <- encodeSite ["g"] [candidate] >>= need
  _ <- encodeSite ["g", "h"] [] >>= need
  encodeSite ("g" : "h" : "i" : panic "past givens") (panic "after givens") >>= over
  encodeSite ["g"] (candidate : candidate : panic "past candidates") >>= over
  putStrLn "PASS site limits"

controls path budget = do
  semantics
  let a = simple "a"
      b = simple "b"
      bad row = D.encode budget row >>= reject "invalid block"
      write limit xs = D.writeStream budget limit path produce xs
      failAfter first = if first then ioReturn (Right (Just (a, False))) else ioReturn (Left "stopped")
      throwAfter first = if first then ioReturn (Right (Just (a, False))) else ioError (userError (textToChars "IO stopped"))
  reject "negative bytes" (D.start W.defaultLimits (0 - 1))
  reject "invalid limits" (D.start (W.Limits 65536 1 20 19 20 20 100 65536) 65536)
  bad (simple "")
  bad (record "a" [miss, probe] [] [])
  bad (record "a" [probe, probe] [] [])
  bad (record "a" [] [use, use] [])
  bad (record "a" [] [] [site, site])
  bad (record "a" [] [] [D.Site "a" "ctx" [] [candidate] (D.Chosen 1)])
  bad (record "a" [] [] [D.Site "a" "ctx" [] [D.Candidate D.Default link "d" False True] (D.Chosen 0)])
  bad (record "a" [] [D.Use (O.Restricted (O.MethodSelector key)) D.Identity] [])
  bad (record "a" [D.Probe 0 D.Ordinary F.Terms "x" (D.Multiple [key] 1)] [] [])
  bad (record "a" [] [] [D.Site "a" "ctx" ["g"] [] (D.Given 1)])
  D.encodeMany budget [b, a] >>= reject "batch order"
  (blocks, _) <- D.encodeMany budget [sample, b] >>= need
  (rows, _) <- D.decodeMany budget blocks >>= need
  case rows of
    [x, y] -> do
      require (decision (D.compareDepSet sample (snapshot sample) (snapshot x)) == 0) "rich block"
      require (decision (D.compareDepSet b (snapshot b) (snapshot y)) == 0) "plain block"
    _ -> panic "wrong block count"
  D.decodeMany budget (L.reverse blocks) >>= reject "decoded order"
  small <- need (D.start (W.Limits 65536 1 4096 65536 20 20 100 65536) 65536)
  D.encodeMany small [a, b] >>= reject "item budget"
  D.decodeMany small blocks >>= reject "item decode budget"
  _ <- write 1024 [] >>= need
  (zero, _) <- D.foldStream budget 1024 path count 0 >>= need
  require (zero == 0) "empty file"
  -- Two 4-byte lengths plus the fixed header and trailer. Neither frame
  -- can reset the other one's allowance. Spend the exact balance once.
  (x, _) <- D.encode budget sample >>= need
  (y, _) <- D.encode budget b >>= need
  size <- lengthByteArray x
  second <- lengthByteArray y
  exact <- need (D.start W.defaultLimits (96 + size + second))
  short <- need (D.start W.defaultLimits (95 + size + second))
  empty <- need (D.start W.defaultLimits 87)
  left <- D.writeStream exact size path produce rows >>= need
  (_, after) <- D.foldStream exact size path count 0 >>= need
  D.encode left b >>= reject "write charged full stream"
  D.encode after b >>= reject "read charged full stream"
  D.writeStream empty size path produce [] >>= reject "short header"
  D.writeStream short size path produce rows >>= reject "stream byte budget"
  D.foldStream short size path count 0 >>= reject "stream read budget"
  D.writeStream budget (size - 1) path produce rows >>= reject "short frame"
  D.foldStream budget (size - 1) path count 0 >>= reject "short read frame"
  D.writeStream budget 67108865 path produce [] >>= reject "excessive cap"
  D.foldStream budget 0 path count 0 >>= reject "zero cap"
  invalidPath budget ""
  invalidPath budget (concatString path "\0tail")
  (n, _) <- D.foldStream budget 1024 path count 0 >>= need
  require (n == 2) "read stream"
  D.foldStream small 1024 path count 0 >>= reject "read budget"
  D.foldStream budget 1 path count 0 >>= reject "read frame cap"
  D.foldStream budget 1024 path (\_ _ -> Left "stop") 0 >>= reject "reducer failure"
  write 1024 [a, a] >>= reject "duplicate slot"
  write 1024 [b, a] >>= reject "write order"
  write 1024 [a, simple ""] >>= reject "bad record"
  write 1 rows >>= reject "write frame cap"
  D.writeStream budget 1024 path failAfter True >>= expectLeft "stopped"
  D.writeStream budget 1024 path throwAfter True >>= expectLeft "IO stopped"
  D.writeStream small 1024 path produce [a, b] >>= reject "write budget"
  putStrLn "PASS controls"

badFiles budget n = do
  file <- getLine
  if eqString file ""
    then printInt n
    else do
      D.foldStream budget 1048576 file count 0 >>= reject file
      let more = n + 1
      seq more (badFiles budget more)

-- Produce only the next observation. A deferred fold or a non-tail call
-- per frame would build a long chain before the count is printed.
stress budget path = do
  let next i =
        if i == 8192
          then ioReturn (Right Nothing)
          else ioReturn (Right (Just (simple (showInt (1000000 + i)), i + 1)))
  _ <- D.writeStream budget 1024 path next 0 >>= need
  (n, _) <- D.foldStream budget 1024 path count 0 >>= need
  printInt n

copyBlocks budget path = do
  let next _ = do
        name <- getLine
        if eqString name ""
          then ioReturn (Right Nothing)
          else do
            bytes <- checked (readByteFileOrError name 1048576)
            (row, _) <- D.decode budget bytes >>= need
            ioReturn (Right (Just (row, ())))
  _ <- D.writeStream budget 1048576 path next () >>= need
  (n, _) <- D.foldStream budget 1048576 path count 0 >>= need
  printInt n

main :: IO ()
main = do
  mode <- getArg 0
  path <- getArg 1
  budget <- need (D.start W.defaultLimits 268435456)
  case L.lookup
    eqString
    mode
    [ ("controls", controls path budget),
      ("reject", badFiles budget 0),
      ("site-limits", siteLimits),
      ( "invalid-path",
        do
          invalidPath budget path
          putStrLn "PASS invalid path"
      ),
      ( "publish-error",
        do
          D.writeStream budget 1024 path produce [sample] >>= reject "publish"
          putStrLn "PASS publish error"
      ),
      ("stress", stress budget path),
      ("copy", copyBlocks budget path)
    ] of
    Just action -> action
    Nothing -> panic "unknown mode"
