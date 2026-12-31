-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- A generation has one byte image. The caller separately commits its
-- length and digest in a trusted directory. There is no lookup of loose
-- payload files, including when preparing the first generation.
module Bootstrap.GenerationImage
  ( pack, open, packModules, openModules )
where

import Bootstrap.ArtifactPair (need)
import Bootstrap.ArtifactReader (checked)
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.Bitstream as B
import qualified Bootstrap.Map as M
import Bootstrap.OutputTransaction (check, stamp)
import qualified Bootstrap.QueryGraph as G
import qualified Bootstrap.Set as S
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

buffer put = do
  handle <- checked (newByteBufOrError 0 Storage.maxBytes)
  catchIOError
    (do
      put handle
      checked (byteBufFinishOrError handle))
    (\e -> do
      byteBufAbort handle
      ioError e)

putFrame h raw = do
  n <- lengthByteArray raw
  byteBufPutVarInt h n
  byteBufPutSlice h raw (0,n)

putText h text = do
  byteBufPutVarInt h (stringUtf8Length text)
  byteBufPutUtf8 h text

-- The index defines order and payload addresses. Duplicate addresses
-- share one body at first use. Only nodes in the *final* graph count.
-- A forgotten or replaced key can still have an entry in pending.
putGraph h session@(G.Session store config previous old nodes _) = do
  case store of
    G.MemoryStore -> check (eqString previous "" && M.size old == 0) "generation requires fresh queries"
    _ -> check False "generation cannot adopt a file query store"
  check (all (\(k,row) -> eqString k (G.nodeKey row)) (M.toList nodes)) "inconsistent query key"
  index <- need (G.encodeIndex config nodes)
  (pin,bytes) <- G.encodeHashed index >>= need
  graph <- G.decodeValue (Just pin) (Right bytes) >>= need
  (decoded,canonical) <- need (G.admitIndex config graph)
  check (canonical && eqList G.sameNode (M.elems nodes) (M.elems decoded)) "generation graph roundtrip"
  putFrame h bytes
  -- A body is stored once. If two address classes share the same
  -- digest, each must pass its own codec's work bound independently.
  let visit indexed ordinary rest = case rest of
        [] -> ioReturn ()
        node : more -> case G.nodePayload node of
          Nothing -> visit indexed ordinary more
          Just digest -> do
            address <- need (G.parseAddress (G.nodeKey node))
            let infer = G.addressTag address == G.inferTag
                seen = if infer then indexed else ordinary
                other = if infer then ordinary else indexed
            if S.member compareString digest seen
              then visit indexed ordinary more
              else do
                payload <- G.readPayloadBytes session digest >>= need
                actual <- byteArrayDigest payload
                check (eqString actual digest) "query graph checksum mismatch"
                let limits = if infer then B.indexedTextLimits else B.defaultLimits
                _ <- B.decodeGraph limits 6 payload >>= need
                if S.member compareString digest other then ioReturn () else putFrame h payload
                let next = S.insert compareString digest seen
                if infer
                  then seq next (visit next ordinary more)
                  else seq next (visit indexed next more)
  visit S.empty S.empty (M.elems nodes)

-- Six canonical length-prefixed fields. The last one is an index
-- followed by all reachable payload frames, with no external references.
pack :: String -> ByteArray -> ByteArray -> String -> String -> G.Session -> IO ByteArray
pack identity ci co row groups session = do
  graph <- buffer (\h -> putGraph h session)
  frame identity ci co row groups (\h -> putFrame h graph)

-- This private module receipt is independent of both public wire formats.
-- If the optional stream cannot fit beside the pair, leave its frame
-- empty. This generation can still serve an exact hit.
packModules identity ci co (receipt,dp) =
  frame identity ci co "MLF-MODULES-3" receipt (\h -> do
    used <- checked (byteBufLengthOrError h)
    n <- lengthByteArray dp
    if W.varBytes n + n <= Storage.maxBytes - used then putFrame h dp else byteBufPutVarInt h 0)

frame identity ci co row groups finish =
  buffer (\h -> do
    putText h identity
    putFrame h ci
    putFrame h co
    putText h row
    putText h groups
    finish h)

-- Accumulate field spans without creating views into a writable array.
spanOf :: W.Read (Int,Int)
spanOf = do
  n <- W.getNat Storage.maxBytes
  W.Read (\(W.Cursor raw at stop) ->
    if remInt at 8 /= 0 || n > quotInt (stop - at) 8
      then ioReturn (Left "truncated generation image")
      else ioReturn (Right ((quotInt at 8,n),W.Cursor raw (at + 8 * n) stop)))

readFrame raw (pos,n) = do
  result <- newByteArray n 0
  message <- copyByteArraySliceOrError (result,0) (raw,pos) n
  check (eqString message "") message
  ioReturn result

textFrame raw span = do
  bytes <- readFrame raw span
  W.strictUtf8 Storage.maxBytes bytes >>= need

-- Only the separately committed stamp permits skipping graph decoding.
-- Rehash the exact snapshot from which we extract the replay fields.
open :: String -> String -> ByteArray -> IO (ByteArray,ByteArray,String,String)
open identity expected raw = do
  (i,o,r,g,_) <- openImage False identity expected raw
  ioReturn (i,o,r,g)

openModules identity expected raw = do
  (i,o,r,g,span) <- openImage True identity expected raw
  stream <- readFrame raw span
  ioReturn (i,o,r,(g,stream))

openImage modules identity expected raw = do
  actual <- stamp raw
  check (eqString actual expected) "generation image changed"
  size <- lengthByteArray raw
  let layout = do
        binding <- spanOf
        ci <- spanOf
        co <- spanOf
        row <- spanOf
        groups <- spanOf
        extra <- spanOf
        W.checkRead (modules || snd extra > 0) "empty generation graph"
        W.returnRead (binding,ci,co,row,groups,extra)
  (binding,ci,co,row,groups,extra) <- W.runSection raw 0 size layout >>= need
  recorded <- textFrame raw binding
  check (eqString recorded identity) "generation identity mismatch"
  i <- readFrame raw ci
  o <- readFrame raw co
  r <- textFrame raw row
  g <- textFrame raw groups
  check (not modules || (eqString r "MLF-MODULES-3" && not (eqString g ""))) "invalid module generation"
  ioReturn (i,o,r,g,extra)
