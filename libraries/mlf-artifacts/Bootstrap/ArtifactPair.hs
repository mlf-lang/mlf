-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Standalone physical pair. No cache or publication path is involved.
-- Both output paths must be fresh private staging names. On any failure
-- discard both, even when a close error follows a successful write.
module Bootstrap.ArtifactPair
  ( Interface, Complete, surfaces, contents, schedule, inventory, need, attempt,
    writeWith, writeResolved, writeViews, Identity (..), identityContext, writeFresh, writeRecorded,
    readWith, Metadata (..), readMetadata, writePair, readInterface, readInterfaceBytes, readPair, readProjected,
    writeIndexed, Indexed, openIndexed, checkIndexedImage, snapshotIndexed, verifyResults, sameBlocks, indexParts, meterIndexed, readIndexed, snapshot, reseal, relocate,
    relayCosts, openRelay, Rebound, reboundMetadata, Pending, discover, pendingMetadata, interfacePin, readPending )
where

import qualified Bootstrap.ArtifactDeclarations as D
import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactIndex as Index
import qualified Bootstrap.ArtifactManifest as M
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.ArtifactReader as R
import qualified Bootstrap.ArtifactTypes as T
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.OpenFragment as Open
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- An interface grants no right to use bodies. Even Complete only attests
-- to the pairing and structure. Independent X checking is a later step.
data Interface = Interface [M.Surface]
data Complete = Complete Interface [M.Part] [G.Group] O.Inventory

surfaces (Interface rows) = rows
contents (Complete _ parts _ _) = parts
schedule (Complete _ _ groups _) = groups
inventory (Complete _ _ _ table) = table

need :: forall a. Either String a -> IO a
need = either (\e -> ioError (userError (textToChars e))) (\x -> seq x (ioReturn x))

attempt :: forall a. IO a -> IO (Either String a)
attempt act = catchIOError (act >>= \v -> ioReturn (Right v))
               (\err -> ioReturn (Left (textFromChars (ioeGetErrorString err))))

buffer :: Int -> (Int -> IO ()) -> IO ByteArray
buffer cap fill = do
  buf <- R.checked (newByteBufOrError 0 cap)
  catchIOError
    (do
        fill buf
        actual <- R.checked (byteBufLengthOrError buf)
        R.require (actual == cap) "artifact envelope accounting"
        R.checked (byteBufFinishOrError buf))
    (\err -> do
        byteBufAbort buf
        ioError err)

little :: Int -> Int -> Int -> IO ()
little buf n left =
  if left == 0 then ioReturn () else do
    byteBufPutU8 buf (andInt n 255)
    little buf (unsignedShiftRInt n 8) (left - 1)

rawHash :: Int -> String -> IO ()
rawHash buf digest = do
  R.require (M.validDigest digest) "artifact digest"
  let digit i = let c = stringCodeAt digest i in if c <= 57 then c - 48 else c - 87
      emit i = if i == 64 then ioReturn () else do
        byteBufPutU8 buf (16 * digit i + digit (i + 1))
        emit (i + 2)
  emit 0

feed h bytes n = do
  message <- sha256FeedOrError h bytes (0,n)
  R.require (eqString message "") message

-- Position 0 is the package manifest. Positions 1..N follow scope order.
-- Fixed width keeps UTF-8 key order identical to numeric order. The
-- document's symbol cap is smaller than the eight-digit index space.
rowKey :: Int -> String
rowKey i =
  let digits = showInt i
   in textFromChars (replicate (8 - stringLength digits) (charFromCode 48)) ++ digits

data Image = Image String [ByteArray]

envelope :: R.FileKind -> T.Budget -> [ByteArray] -> IO (Image,T.Budget)
envelope kind budget pieces = do
  let (magic,role) = R.signature kind
      count = length pieces
      prefix buf text = do
        byteBufPutUtf8 buf text
        little buf 1 4
        little buf role 4
  initial <- need (T.frame (80 + W.varBytes count) budget)
  header <- buffer 16 (\buf -> prefix buf magic)
  let collect pos index remaining acc blobs = case blobs of
        [] -> ioReturn (pos,reverse acc,remaining)
        bytes : rest -> do
          n <- lengthByteArray bytes
          let key = rowKey index
          next <- need (T.directoryKey key remaining >>= T.frame (W.varBytes pos + W.varBytes n + 41))
          (_,digest) <- R.withDigest "MLF.BLOCK.1\n" header (\h -> feed h bytes n)
          let row = R.Block key pos n digest
          seq row (collect (pos + n) (index + 1) next (row : acc) rest)
  (start,rows,final) <- collect 16 0 initial [] pieces
  let putRows buf pending = case pending of
        [] -> ioReturn ()
        R.Block key pos n digest : rest -> do
          byteBufPutVarInt buf pos
          byteBufPutVarInt buf n
          byteBufPutVarInt buf 8
          byteBufPutUtf8 buf key
          rawHash buf digest
          putRows buf rest
      (before,_) = T.allowance budget
      (after,_) = T.allowance final
      size = W.maxBytes before - W.maxBytes after - 80
      location buf = do
        prefix buf "MLFEND\r\n"
        little buf start 8
        little buf size 8
  directory <- buffer size (\buf -> byteBufPutVarInt buf count >>= \_ -> putRows buf rows)
  locator <- buffer 32 location
  (_,digest) <- R.withDigest "MLF.DIR.1\n" header (\h -> feed h locator 32 >>= \_ -> feed h directory size)
  footer <- buffer 64 (\buf -> location buf >>= \_ -> rawHash buf digest)
  let rest = append pieces [directory,footer]
      hash h pending = case pending of
        [] -> ioReturn ()
        bytes : more -> do
          n <- lengthByteArray bytes
          feed h bytes n
          hash h more
  (_,pin) <- R.withDigest "" header (\h -> hash h rest)
  ioReturn (Image pin (header : rest),final)

-- Only the writer owns these image slices. The source writer checks the
-- pair before opening either path. The original API saves the object first.
save :: String -> Image -> IO ()
save path (Image _ buffers) = do
  file <- R.checked (openByteWriterOrError path)
  let send parts = case parts of
        [] -> ioReturn ()
        bytes : rest -> do
          n <- lengthByteArray bytes
          err <- writeByteSliceOrError file bytes (0,n)
          R.require (eqString err "") err
          send rest
  result <- attempt (send buffers)
  closed <- closeByteHandleOrError file
  _ <- need result
  R.require (eqString closed "") closed

-- The caller retains an immutable snapshot throughout admission.
data Input = File String | Snapshot ByteArray

-- Reserve exactly the outer overhead. The section decoders themselves
-- prepay their slices. No budgets are reset between modules or files.
readEnvelope :: R.FileKind -> Input -> Maybe String -> T.Budget -> IO (ByteArray,[ByteArray],T.Budget)
readEnvelope kind source expected budget = do
  let (limits,work) = T.allowance budget
  R.require (W.maxBytes limits >= 80 && work >= 80) "artifact envelope limit"
  (image,rows) <- case source of
    File path -> R.readImage kind limits work path
    Snapshot bytes -> do
      blocks <- R.readSnapshot kind limits work bytes
      ioReturn (bytes,blocks)
  case expected of
    Nothing -> ioReturn ()
    Just pin -> byteArrayDigest image >>= checkPin pin
  size <- lengthByteArray image
  (slices,final) <- envelopeRows (Just image) size rows budget
  ioReturn (image,slices,final)

checkPin :: String -> String -> IO ()
checkPin pin actual = R.require (M.validDigest pin && eqString actual pin) "artifact object pin"

-- Both paths charge the same envelope overhead and ordered directory keys.
envelopeRows :: Maybe ByteArray -> Int -> [R.Block] -> T.Budget -> IO ([ByteArray],T.Budget)
envelopeRows source size rows budget = do
  let payload = foldlStrict (\n (R.Block _ _ len _) -> n + len) 0 rows
      takeRows i left acc blocks = case blocks of
        [] -> ioReturn (reverse acc,left)
        R.Block key pos n _ : rest -> do
          R.require (eqString key (rowKey i)) "artifact block index"
          next <- need (T.directoryKey key left)
          case source of
            Nothing -> takeRows (i + 1) next acc rest
            Just image -> do
              raw <- newByteArray n 0
              message <- copyByteArraySliceOrError (raw,0) (image,pos) n
              R.require (eqString message "") message
              takeRows (i + 1) next (raw : acc) rest
  initial <- need (T.frame (size - payload) budget)
  takeRows 0 initial [] rows

-- A flat sequence of independently bounded, versioned payloads. The
-- directory distinguishes file kind. Each module gets fresh local slots.
encode :: forall a. D.Codec a -> T.Budget -> a -> IO (ByteArray,T.Budget)
encode codec budget value =
  T.writeLinear budget (\out -> T.putWord 1 out >>= D.put codec value) >>= need

decode :: forall a. D.Codec a -> T.Budget -> ByteArray -> IO (a,T.Budget)
decode codec budget bytes =
  T.readPayload budget bytes (\input -> do
    (version,next) <- T.getWord input
    W.checkRead (version == 1) "artifact payload version"
    D.get codec next) >>= need

many :: forall a b. (T.Budget -> a -> IO (b,T.Budget)) -> T.Budget -> [a] -> IO ([b],T.Budget)
many action start items =
  let walk budget acc xs = case xs of
        [] -> ioReturn (reverse acc,budget)
        x : rest -> do
          (v,next) <- action budget x
          seq next (walk next (v : acc) rest)
   in walk start [] items

-- Retain a comparison allowance for exactly the bytes and logical work
-- charged to each part of this file. Reprojection cannot mint quota.
data Saved = Saved ByteArray T.Budget [ByteArray] T.Budget

load :: forall a b. R.FileKind -> D.Codec a -> D.Codec b -> Input -> Maybe String ->
                    T.Budget -> IO ((a,[b]),Saved,T.Budget)
load kind metadata item source pin start = do
  (_,blocks,initial) <- readEnvelope kind source pin start
  decodeBlocks metadata item blocks initial

-- The envelope has copied the blocks. Decoding never needs the whole
-- file, even when discovery must also retain its digest.
decodeBlocks metadata item blocks initial =
  case blocks of
    [] -> need (Left "missing artifact manifest")
    header : rest -> do
      (value,next) <- decode metadata initial header
      (rows,final) <- many (decode item) next rest
      let saved = Saved header (T.replayLimit initial next) rest (T.replayLimit next final)
      ioReturn ((value,rows),saved,final)

compareRow :: forall a. D.Codec a -> String -> T.Budget -> ByteArray -> a -> IO T.Budget
compareRow codec message budget raw value = do
  result <- attempt (encode codec budget value)
  case result of
    Left _ -> need (Left message)
    Right (actual,after) -> do
      same <- byteArrayEqual actual raw
      R.require same message
      ioReturn after

compareViews :: Saved -> [M.Surface] -> IO ()
compareViews (Saved _ _ raw budget) projected =
  let message = "artifact interface projection"
      walk remaining xs ys = case (xs,ys) of
        ([],[]) -> ioReturn ()
        (bytes : rest,row : rows) -> do
          next <- compareRow M.surface message remaining bytes row
          walk next rest rows
        _ -> need (Left message)
   in walk budget raw projected

blockHashes images =
  let collect acc pending = case pending of
        [] -> ioReturn (reverse acc)
        bytes : rest -> do
          digest <- byteArrayDigest bytes
          seq digest (collect (digest : acc) rest)
   in collect [] images

logicalDependency (M.Dependency pkg stamp _ _) = (pkg,stamp)
physicalDependency (M.Dependency _ _ path pin) = (path,pin)

contract (M.Context pkg deps _ _ _ _) images = do
  ids <- blockHashes images
  ioReturn (pkg,map logicalDependency deps,ids)

locations (M.Context _ deps _ _ _ _) = map physicalDependency deps

-- Path arguments and returned digests are in interface, object order.
-- Only the final interface records physical locations and the object pin.
writePair :: T.Budget -> M.Context -> [M.Part] -> String -> String -> IO (Either String ((String,String),T.Budget))
writePair = writeWith Nothing

checkerFor extra = case extra of
  Nothing -> ioReturn Nothing
  Just _ -> do
    identity <- Open.compatibilityIdentity >>= need
    ioReturn (Just identity)

objectCodec checker = M.header checker M.objectHeader
interfaceCodec checker = M.header checker M.interfaceHeader

writeWith :: Maybe M.Edges -> T.Budget -> M.Context -> [M.Part] -> String -> String ->
             IO (Either String ((String,String),T.Budget))
writeWith extra budget context parts ci co = attempt (do
  (pins,_,_,after) <- buildPair False Nothing extra budget context parts ci co Nothing
  ioReturn (pins,after))

-- The callback sees the same inventory and schedule as the encoder. Its
-- result is a count, never a Complete or a certificate for a file on disk.
writeResolved extra budget context parts ci co verify = do
  (pins,count,_,after) <- writeViews extra budget context parts ci co verify
  ioReturn (pins,count,after)

-- Only the checked same-process writer can reuse this projection. A
-- future reader still has to admit its own complete snapshot.
writeViews extra budget context parts ci co verify = do
  (pins,(count,_),views,after) <- buildPair False Nothing extra budget context parts ci co (Just (\_ -> verify))
  ioReturn (pins,count,views,after)

-- Identity is fixed here. The private source path uses exactly the same
-- ordered surfaces, original DCs and resolved owners for hashes and output.
data Identity = Identity String [M.Dependency] [O.Scope] [O.Block] [M.Definition]

identityContext (Identity pkg deps rights providers defs) =
  M.Context pkg deps rights providers defs (\_ dc -> Right dc)

writeFresh extra budget shape parts ci co verify =
  writeRecorded extra budget shape parts ci co (\_ -> verify)

writeRecorded extra budget shape parts ci co verify =
  buildPair True Nothing extra budget (identityContext shape) parts ci co (Just verify)

writeIndexed index extra budget shape parts ci co verify =
  buildPair True (Just index) extra budget (identityContext shape) parts ci co (Just verify)

-- Record the successful declaration sections in physical module order.
-- The only consumer is the identity projection of these very parts.
-- The checker needs costs, never a saved declaration image.
recordParts budget parts =
  let loop left files costs children xs = case xs of
        [] -> ioReturn (reverse files,reverse costs,reverse children,left)
        x : rest -> do
          cell <- stToIO (newSTArray 1 Nothing)
          let savePart cost child = stToIO (writeSTArray cell 0 (Just (cost,child)))
          (bytes,next) <- encode (M.recordingPart left savePart) left x
          result <- stToIO (readSTArray cell 0)
          case result of
            Nothing -> need (Left "missing artifact declaration section")
            Just (cost,child) ->
              seq cost (seq child (loop next (bytes : files) (cost : costs) (child : children) rest))
   in loop budget [] [] [] parts

recordViews budget children views =
  let loop left files cs xs = case (cs,xs) of
        ([],[]) -> ioReturn (reverse files,left)
        (child : rest,x : more) -> do
          (bytes,next) <- encode (M.sameSurface child) left x
          seq next (loop next (bytes : files) rest more)
        _ -> need (Left "artifact declaration coverage")
   in loop budget [] children views

buildPair :: Bool -> Maybe Index.Source -> Maybe M.Edges -> T.Budget -> M.Context -> [M.Part] -> String -> String ->
             Maybe ([T.CostRecord] -> O.Inventory -> [G.Group] -> T.Budget -> IO (Int,T.Budget)) ->
             IO ((String,String),(Int,Int),[M.Surface],T.Budget)
buildPair fresh index extra budget context parts ci co verify = do
  R.require (ci /= co) "artifact path collision"
  (bodies,costs,children,b1) <- if fresh then recordParts budget parts else do
    (files,next) <- many (encode M.part) budget parts
    ioReturn (files,[],[],next)
  (views,groups,table) <- need (M.assembleResolved context parts)
  (public,b2) <- if fresh then recordViews b1 children views else many (encode M.surface) b1 views
  logical <- contract context public
  checker <- checkerFor extra
  (pieces,b3) <- case index of
    Nothing -> do
      (object,next) <- encode (objectCodec checker) b2 ((logical,groups),extra)
      ioReturn (object : bodies,next)
    Just source@(Index.Source rows _ _ _) -> do
      R.require (isJust checker) "artifact object checker"
      (object,next) <- encode (M.versioned 4 checker M.objectHeader) b2 ((logical,groups),extra)
      (indices,after) <- encode Index.codec next rows
      charged <- need (Index.charge rows after) >>= Index.meter source
      ioReturn (object : indices : bodies,charged)
  (dataFile@(Image pin _),b4) <- envelope R.ObjectFile b3 pieces
  -- Preserve the original first error, including an object I/O failure
  -- combined with insufficient remaining allowance for the interface.
  case verify of
    Nothing -> save co dataFile
    Just _ -> ioReturn ()
  (header,b5) <- encode (interfaceCodec checker) b4 ((logical,locations context,pin),extra)
  (surfaceFile@(Image digest _),next) <- envelope R.InterfaceFile b5 (header : public)
  (count,final) <- case verify of
    Nothing -> ioReturn (0,next)
    Just check -> do
      if fresh then need (M.checkIdentity context table parts views) else do
        projected <- need (M.checkView context views)
        compareViews (Saved header (T.replayLimit b4 b5) public (T.replayLimit b1 b2)) projected
      result <- check costs table groups next
      save co dataFile
      ioReturn result
  save ci surfaceFile
  ioReturn ((digest,pin),(count,length groups),views,final)

-- Candidate metadata has no authority over bodies or dependency grants.
-- It is sufficient for discovering the dependency graph. Its digest
-- field names the object. The interface itself has a separate pin.
data Metadata = Metadata String [M.Dependency] M.Edges String [M.Surface]

-- The independent resolver can take time to supply the actual context.
-- Keep the decoded candidate, private comparison blocks and their limits,
-- and the one remaining allowance. We never reopen the source path or
-- expose the buffers used for comparison.
data Pending = Pending String Metadata Saved T.Budget String

pendingMetadata :: Pending -> Metadata
pendingMetadata (Pending _ candidate _ _ _) = candidate

interfacePin :: Pending -> String
interfacePin (Pending digest _ _ _ _) = digest

discover :: T.Budget -> String -> IO (Either String Pending)
discover budget path = discoverFrom budget (File path)

snapshot budget bytes pin name = attempt (do
  actual <- byteArrayDigest bytes
  R.require (eqString pin actual) ("installed artifact pin " ++ name)
  (_,blocks,initial) <- readEnvelope R.InterfaceFile (Snapshot bytes) Nothing budget
  (candidate,saved,final,checker) <- readCandidate blocks initial
  ioReturn (Pending pin candidate saved final checker))

-- Re-encode only the location pins of a bounded snapshot. Keep its
-- ordered identities, paths, surface blocks, edges and object pin. The
-- new frame must fit the original size and the header's replay limit.
-- This produces bytes, never an admission.
reseal limit bytes (Pending _ (Metadata pkg deps edges object _) (Saved _ cap raw _) after checker) pins = do
  R.require (length pins == length deps && all M.validDigest pins) "artifact replacement pins"
  hashes <- blockHashes raw
  let locate (M.Dependency _ _ path _) pin = (path,pin)
      row = ((pkg,map logicalDependency deps,hashes),zipWith locate deps pins,object)
  (header,_) <- encode (interfaceCodec (Just checker)) cap (row,Just edges)
  (Image _ chunks,_) <- envelope R.InterfaceFile (T.replayLimit limit after) (header : raw)
  size <- lengthByteArray bytes
  joinImage size chunks

-- Release-only relocation, in a fresh *output* budget. A path can
-- change length, unlike reseal. Consume the original surface blocks
-- verbatim, charging their physical bytes before assembling the frame.
-- Rewriting the header never supplies admission of either pair.
relocate :: T.Budget -> Pending -> [(String,String)] -> IO ByteArray
relocate limit (Pending _ (Metadata pkg deps edges object _) (Saved _ _ raw _) _ checker) locations = do
  let valid (path,pin) = stringLength path > 0 && M.validDigest pin
      account left chunks = case chunks of
        [] -> ioReturn left
        bytes : more -> do
          size <- lengthByteArray bytes
          next <- need (T.frame size left)
          account next more
  R.require (length deps == length locations && all valid locations) "artifact relocation rows"
  afterViews <- account limit raw
  hashes <- blockHashes raw
  let row = ((pkg,map logicalDependency deps,hashes),locations,object)
  (header,afterHeader) <- encode (interfaceCodec (Just checker)) afterViews (row,Just edges)
  (Image _ chunks,final) <- envelope R.InterfaceFile afterHeader (header : raw)
  let available left = W.maxBytes (fst (T.allowance left))
  joinImage (available limit - available final) chunks

joinImage :: Int -> [ByteArray] -> IO ByteArray
joinImage size chunks =
  buffer size (\buf -> do
    let copy pending = case pending of
          [] -> ioReturn ()
          block : more -> do
            n <- lengthByteArray block
            byteBufPutSlice buf block (0,n)
            copy more
    copy chunks)

discoverFrom budget input = attempt (do
  (image,blocks,initial) <- readEnvelope R.InterfaceFile input Nothing budget
  digest <- byteArrayDigest image
  (candidate,saved,final,checker) <- readCandidate blocks initial
  ioReturn (Pending digest candidate saved final checker))

readMetadata :: T.Budget -> ByteArray -> IO (Either String (Metadata,T.Budget))
readMetadata budget bytes = attempt (do
  (_,blocks,initial) <- readEnvelope R.InterfaceFile (Snapshot bytes) Nothing budget
  (candidate,_,final,_) <- readCandidate blocks initial
  ioReturn (candidate,final))

readCandidate blocks initial = do
  checker <- Open.compatibilityIdentity >>= need
  (((((pkg,ids,hashes),paths,pin),extra),views),saved@(Saved _ _ raw _),final) <-
    decodeBlocks (interfaceCodec (Just checker)) M.surface blocks initial
  R.require (M.validDigest pin) "artifact object pin"
  R.require (length ids == length paths) "artifact dependency locations"
  let combine (p,identity) (path,file) = M.Dependency p identity path file
      deps = zipWith combine ids paths
  _ <- need (M.providerPaths pkg deps)
  actual <- blockHashes raw
  R.require (eqList eqString hashes actual) "artifact interface manifest"
  case extra of
    Nothing -> need (Left "missing artifact edges")
    Just edges -> ioReturn (Metadata pkg deps edges pin views,saved,final,checker)

inspect :: Maybe String -> Maybe M.Edges -> T.Budget -> M.Context -> Input -> IO ((Interface,String),Saved,T.Budget)
inspect checker extra budget context source = do
  ((((_,_,pin),_),views),saved,final) <-
    load R.InterfaceFile (interfaceCodec checker) M.surface source Nothing budget
  R.require (M.validDigest pin) "artifact object pin"
  inspectSaved checker extra context pin views saved final

inspectSaved checker extra context pin views saved@(Saved header cap raw _) final = do
  logical <- contract context raw
  _ <- compareRow (interfaceCodec checker) "artifact interface manifest" cap header ((logical,locations context,pin),extra)
  projected <- need (M.checkView context views)
  compareViews saved projected
  ioReturn ((Interface projected,pin),saved,final)

readInterface :: T.Budget -> M.Context -> String -> IO (Either String (Interface,T.Budget))
readInterface budget context path = readView budget context (File path)

readInterfaceBytes :: T.Budget -> M.Context -> ByteArray -> IO (Either String (Interface,T.Budget))
readInterfaceBytes budget context bytes = readView budget context (Snapshot bytes)

readView :: T.Budget -> M.Context -> Input -> IO (Either String (Interface,T.Budget))
readView budget context source = attempt (do
  ((view,_),_,final) <- inspect Nothing Nothing budget context source
  ioReturn (view,final))

readPair :: T.Budget -> M.Context -> String -> String -> IO (Either String (Complete,T.Budget))
readPair = readProjected Nothing

-- Reconstruct the original rows in physical order, independently of
-- their claimed contents. Replay against the same snapshot and only
-- within the allowance debited by its decoder.
matchBodies :: [G.Body] -> [M.Part] -> Saved -> IO ()
matchBodies bodies parts (Saved _ _ chunks budget) =
  let source = I.fromList (mapIndexed (,) bodies)
      original (i,_) = case I.lookup i source of
        Nothing -> Left "final artifact definition"
        Just body -> Right (i,body)
      loop left count pending bytes = case (pending,bytes) of
        ([],[]) -> R.require (count == I.size source) "final artifact coverage"
        (M.Part owner dc rows : rest,raw : more) -> do
          expected <- need (traverseEither original rows)
          next <- compareRow M.part "final artifact body" left raw (M.Part owner dc expected)
          let total = count + length rows
          seq total (loop next total rest more)
        _ -> need (Left "final artifact coverage")
   in loop budget 0 parts chunks

readProjected :: Maybe [G.Body] -> T.Budget -> M.Context -> String -> String ->
                 IO (Either String (Complete,T.Budget))
readProjected = readWith Nothing

readWith :: Maybe M.Edges -> Maybe [G.Body] -> T.Budget -> M.Context -> String -> String ->
            IO (Either String (Complete,T.Budget))
readWith extra originals budget context ci co = attempt (do
  checker <- checkerFor extra
  inspected <- inspect checker extra budget context (File ci)
  readObject checker extra originals context inspected co)

-- Each call validates the original snapshot, even if the path now names
-- another interface. Reusing a Pending repeats the work from its saved
-- allowance. Only the higher-level reader checks all the terms.
readPending :: M.Edges -> [G.Body] -> Identity -> Pending -> String -> IO (Either String (Complete,T.Budget))
readPending edges bodies shape (Pending _ (Metadata _ _ _ pin views) saved next checker) co = attempt (do
  let context = identityContext shape
  inspected <- inspectSaved (Just checker) (Just edges) context pin views saved next
  readObject (Just checker) (Just edges) (Just bodies) context inspected co)

readObject checker extra originals context ((view,pin),saved,next) co = do
  ((_,parts),object,final) <- load R.ObjectFile (objectCodec checker) M.part (File co) (Just pin) next
  finishRead (objectCodec checker) extra originals context view saved parts object final

-- Keep the complete checked input extent private until the caller has
-- supplied its contexts. No reopen, even when resolving an installed pair.
data Indexed = Indexed Pending Index.Index ByteArray T.Budget [M.Part] Saved T.Budget

indexParts (Indexed _ index _ _ parts _ _) = (index,parts)

openIndexed pending co = indexedInput pending (File co)

-- A previously admitted object needs a fresh pin under the remaining
-- allowance, but no payload slices. Keep the same framing and row checks.
checkIndexedImage :: Pending -> String -> IO ()
checkIndexedImage (Pending _ (Metadata _ _ _ pin _) _ next _) file = do
  let (limits,work) = T.allowance next
  R.require (W.maxBytes limits >= 80 && work >= 80) "artifact envelope limit"
  (size,rows,actual) <- R.readPinned R.ObjectFile limits work file
  checkPin pin actual
  _ <- envelopeRows Nothing size rows next
  ioReturn ()

snapshotIndexed pending co = indexedInput pending (Snapshot co)

-- Both pairs have passed admission. Compare the ordered interface surfaces
-- and the untouched module payloads, independently of the rebuilt directory,
-- the global object index, and the two headers.
sameBlocks (Indexed (Pending _ _ (Saved _ _ views _) _ _) _ _ _ parts (Saved _ _ bodies _) _) keep limit ci co = do
  (_,interfaces,_) <- readEnvelope R.InterfaceFile (Snapshot ci) Nothing limit
  (_,objects,_) <- readEnvelope R.ObjectFile (Snapshot co) Nothing limit
  let unchanged (M.Part (O.Block (O.Owner _ who) _) _ _) = keep who
      selected xs = map snd (filter (compose unchanged fst) (zip parts xs))
      same before after = do
        old <- blockHashes before
        new <- blockHashes after
        ioReturn (eqList eqString old new)
  case (interfaces,objects) of
    (_ : current,_ : _ : fresh) -> do
      equal <- same views current
      stable <- same (selected bodies) (selected fresh)
      ioReturn (equal && stable && length parts == length fresh && length parts == length bodies)
    _ -> ioReturn False

indexedInput pending source = attempt (do
  (_,indexed) <- decodeIndexed pending source
  ioReturn indexed)

decodeIndexed pending@(Pending _ (Metadata _ _ _ pin _) _ next checker) source = do
  (_,blocks,initial) <- readEnvelope R.ObjectFile source (Just pin) next
  case blocks of
    header : raw : rest -> do
      (((_,groups),_),after) <- decode (M.versioned 4 (Just checker) M.objectHeader) initial header
      (index,left) <- decode Index.codec after raw
      charged <- need (Index.charge index left)
      (parts,final) <- many (decode M.part) charged rest
      let saved = Saved header (T.replayLimit initial after) rest (T.replayLimit charged final)
      ioReturn (groups,Indexed pending index raw (T.replayLimit after left) parts saved final)
    _ -> need (Left "missing artifact object index")

-- The original SCC index and the final bodies share a single object.
-- Recompute both pins from the decoded results, with each block bounded
-- by its own read charge. This checks content, never grants admission.
verifyResults :: T.Budget -> ByteArray -> ByteArray -> IO (Either String ())
verifyResults limit ci co = attempt (do
  pending@(Pending pin (Metadata pkg deps edges object views) (Saved _ front _ public) next checker) <-
    discoverFrom limit (Snapshot ci) >>= need
  (groups,Indexed _ index _ table parts (Saved _ header _ bodies) final) <- decodeIndexed pending (Snapshot co)
  (surfaces,_) <- many (encode M.surface) public views
  hashes <- blockHashes surfaces
  let identity = (pkg,map logicalDependency deps,hashes)
  (payloads,_) <- many (encode M.part) bodies parts
  (wire,_) <- encode Index.codec table index
  (manifest,_) <- encode (M.versioned 4 (Just checker) M.objectHeader) header ((identity,groups),Just edges)
  (Image actual _,_) <- envelope R.ObjectFile (T.replayLimit next final) (manifest : wire : payloads)
  checkPin object actual
  (row,_) <- encode (interfaceCodec (Just checker)) front ((identity,map physicalDependency deps,actual),Just edges)
  (Image digest _,_) <- envelope R.InterfaceFile (T.replayLimit limit next) (row : surfaces)
  R.require (eqString digest pin) "artifact result fingerprint")

meterIndexed sizes layouts types (Indexed pending index bytes cap parts saved left) = do
  next <- Index.meter (Index.Source index layouts types sizes) left
  ioReturn (Indexed pending index bytes cap parts saved next)

-- A source-backed reader already knows the complete context. Check
-- that CI before any CO I/O, even if the object is missing. The installed
-- reader needs the object to derive its context and reuses that snapshot.
readIndexed expected edges bodies shape input = attempt (do
    let context = identityContext shape
        (Pending _ (Metadata _ _ _ pin views) saved next checker,open) = case input of
          Left (pending,co) -> (pending,\() -> openIndexed pending co >>= need)
          Right indexed@(Indexed pending _ _ _ _ _ _) -> (pending,\() -> ioReturn indexed)
    ((view,_),_,_) <- inspectSaved (Just checker) (Just edges) context pin views saved next
    indexed@(Indexed _ _ bytes budget parts object final) <- open ()
    left <- case expected of
      Nothing -> ioReturn final
      Just source@(Index.Source rows _ _ _) -> do
        _ <- compareRow Index.codec "artifact original index" budget bytes rows
        Index.meter source final
    result <- finishRead (M.versioned 4 (Just checker) M.objectHeader) (Just edges) (Just bodies)
                context view saved parts object left
    let Indexed p q r t u v _ = indexed
    ioReturn (result,Indexed p q r t u v left))

finishRead codec extra originals context view saved@(Saved _ _ raw _) parts object@(Saved header cap _ _) final = do
  (projected,groups,table) <- need (M.assembleResolved context parts)
  logical <- contract context raw
  _ <- compareRow codec "artifact object manifest" cap header ((logical,groups),extra)
  compareViews saved projected
  case originals of
    Nothing -> ioReturn ()
    Just bodies -> matchBodies bodies parts object
  ioReturn (Complete view parts groups table,final)

-- Keep the successful aggregate charge of the opaque part sections
-- and independent checks. Recompute the dynamic meter on every relay.
relayCosts (Indexed _ _ _ _ _ (Saved _ _ _ body) before) after =
  append (T.costs body) (T.costs (T.replayLimit before after))

-- Only the checked envelope writer can produce the binding below.
data Rebound = Rebound String Metadata

reboundMetadata (Rebound pin metadata) = (pin,metadata)

openRelay limit pending@(Pending _ (Metadata pkg saved oldEdges object views)
              (Saved _ _ raw surfaceCost) remaining checker) co package charges = do
  (_,blocks,initial) <- readEnvelope R.ObjectFile (Snapshot co) (Just object) remaining
  let refuse = "incomplete relay metadata"
      spend costs budget = case T.debit costs budget of
        Just after -> ioReturn after
        Nothing -> need (Left refuse)
      outline left bytes = T.readPayload left bytes (\input -> do
        (version,next) <- T.getWord input
        W.checkRead (version == 1) "artifact payload version"
        M.outline next) >>= need
      codec = M.versioned 4 (Just checker) M.objectHeader
      join kind left parts = do
        (Image actual chunks,after) <- envelope kind left parts
        let free budget = W.maxBytes (fst (T.allowance budget))
        let total acc xs = case xs of
              [] -> ioReturn acc
              x : rest -> do
                n <- lengthByteArray x
                let next = acc + n
                seq next (total next rest)
        n <- total (free left - free after) parts
        bytes <- joinImage n chunks
        ioReturn (actual,bytes,after)
  hashes <- blockHashes raw
  case blocks of
    header : wire : bodies -> do
      (((_,schedule),_),second) <- decode codec initial header
      _ <- compareRow codec refuse (T.replayLimit initial second) header
            (((pkg,map logicalDependency saved,hashes),schedule),Just oldEdges)
      (index,third) <- decode Index.codec second wire
      checked <- need (Index.charge index third)
      (outlines,_) <- many outline checked bodies
      let validate = eqString pkg package && length views == length bodies && length charges == 18
      R.require validate refuse
      let rebind current direct layouts types widths = do
            let M.Edges _ reach entry = oldEdges
                edges = Just (M.Edges direct reach entry)
                identity = (pkg,map logicalDependency current,hashes)
                unchanged (M.Dependency p _ path _) (M.Dependency q _ file _) =
                  eqString p q && eqString path file
            R.require (eqList unchanged saved current) refuse
            _ <- need (M.providerPaths pkg current)
            let partsCost = take 9 charges
                checks = drop 9 charges
            b1 <- spend partsCost limit
            b2 <- spend (T.costs surfaceCost) b1
            (h,b3) <- encode codec b2 ((identity,schedule),edges)
            b4 <- spend (T.costs (T.replayLimit second third)) b3
            b5 <- need (Index.charge index b4) >>= Index.meter (Index.Source index layouts types widths)
            (newObject,newCo,b6) <- join R.ObjectFile b5 (h : wire : bodies)
            (front,b7) <- encode (interfaceCodec (Just checker)) b6 ((identity,map physicalDependency current,newObject),edges)
            (newPin,newCi,b8) <- join R.InterfaceFile b7 (front : raw)
            _ <- spend checks b8
            let bound = Metadata pkg current (M.Edges direct reach entry) newObject views
            ioReturn (newCi,newCo,Rebound newPin bound)
      ioReturn (pendingMetadata pending,index,outlines,rebind)
    _ -> need (Left refuse)
