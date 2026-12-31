-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Closed XType payloads, independent of the outer file and its directory.
-- Closure here is lexical. Kinding and checked admission still need the
-- owner's environment. Neither spelling nor binder IDs are normalized.
module Bootstrap.ArtifactTypes
  ( Budget,
    start, allowance, sameBudget, replayLimit, expand, expandBy, expandedWork, frame, directoryKey, putSection, getSection,
    encode,
    digestTypes,
    decode,
    Output, Input,
    writePayload, writeLinear, readPayload, measurePayload, measureTypes, sizedSection,
    skipChild, costs, debit, CostRecord, repeatCost, Child, rememberSection, repeatSection,
    Fields (..), putFields,
    Direct, runDirect, directSection, directWord, directFixed, directName, directLocal, directDepth, stopped,
    Stream, writeProgram, streamWord, streamFixed, streamName, streamLocal,
    streamDepth, streamSection,
    putFixed, getFixed, putLocal, getLocal,
    putWord, getWord, putSymbol, getSymbol,
    outputDepth, inputDepth, outputCount,
    putNested, getNested, recordHeight,
  )
where

import qualified Bootstrap.ArtifactReader as Reader
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- TY, byte version 1, root count. Each root is a postorder program ending
-- in 0 with exactly one type on its stack. Kinds use 10/11, types 40..46
-- as in ArtifactStructure. Variables and forall carry the exact signed LE64
-- identity. Con carries arity and block-local slot. The next unused slot
-- defines a nonempty length-prefixed UTF-8 name, all earlier slots refer
-- back to the first occurrence. All counts and slots are minimal ULEB128.
--
-- Carry the returned budget across blocks. Only symbol numbering restarts.
-- Each node has one incoming edge (including a root) and consumes one visit.
-- Constructor references cost one more edge and the referenced UTF-8 size
-- on every occurrence. Package work adds physical bytes and root count.
data Budget = Budget !Int !Int !Int !Int !Int !Int !Int !Int !Int

sameBudget :: Budget -> Budget -> Bool
sameBudget (Budget a b c d e f g h i) (Budget j k l m n o p q r) =
  a == j && b == k && c == l && d == m && e == n && f == o && g == p && h == q && i == r

start :: W.Limits -> Int -> Either String Budget
start limits package =
  if Reader.withinLimits limits && package >= 0 && package <= 268435456
    then Right (Budget (W.maxBytes limits) (W.maxSymbols limits) (W.maxSymbolBytes limits)
                 (W.maxTotalSymbolBytes limits) (W.maxNodes limits) (W.maxEdges limits)
                 (W.maxDepth limits) (W.maxExpandedWork limits) package)
    else Left "invalid type limits"

-- Remaining document limits for the next physical envelope. A symbol's
-- per-item ceiling never needs to exceed the remaining pool or file size.
allowance :: Budget -> (W.Limits,Int)
allowance (Budget bytes count single total nodes edges depth work package) =
  let pool = min total bytes
   in (W.Limits bytes count (min single pool) pool nodes edges depth work,package)

-- An independent comparison may reproduce at most what was already
-- admitted. The result is a scratch limit, never the continuing budget.
replayLimit :: Budget -> Budget -> Budget
replayLimit (Budget b n s t v e d w p) (Budget b1 n1 _ t1 v1 e1 _ w1 p1) =
  let delta x y = if y > x then 0 else x - y
   in Budget (delta b b1) (delta n n1) s (delta t t1) (delta v v1) (delta e e1) d (delta w w1) (delta p p1)

-- Index expansion visits already interned values, with no symbol or
-- byte stream to decode. Pay one work unit per visited node or name
-- reference, and the full expanded weight (including every UTF-8 name
-- occurrence) from the aggregate package allowance. Never refund or
-- replenish the decoder's own wire work.
expandedWork :: Budget -> Budget -> (Int,Int)
expandedWork (Budget _ _ _ _ _ edges _ w _) (Budget _ _ _ _ _ after _ left _) =
  (edges - after,w - left)

expand :: (Int,Int) -> Budget -> Either String Budget
expand (visits,weight) (Budget b c s t v e d w p) = do
  ensure (visits >= 0 && visits <= w && weight >= visits && weight <= p) "artifact expanded work"
  Right (Budget b c s t v e d (w - visits) (p - weight))

expandBy :: Int -> Int -> Budget -> Either String Budget
expandBy n width left@(Budget _ _ _ _ _ _ _ work package) = do
  ensure (width > 0 && n >= 0 && n <= quotInt (min work package) width) "artifact expanded work"
  let cost = n * width
  expand (cost,cost) left

frame :: Int -> Budget -> Either String Budget
frame n budget = do
  ensure (n >= 0) "artifact framing"
  charge budget n (Roots 0)

-- One directory row is a single node with an incoming edge, and a key.
-- Charge that edge once. Key storage and key expansion are both cumulative.
directoryKey :: String -> Budget -> Either String Budget
directoryKey key (Budget bytes count single total nodes edges depth work package) = do
  let n = stringUtf8Length key
  ensure (count > 0 && n > 0 && n <= single && n <= total) "artifact directory symbols"
  ensure (nodes > 0 && edges > 0) "artifact directory rows"
  ensure (n < work && n < package) "artifact directory work"
  Right (Budget bytes (count - 1) single (total - n) (nodes - 1) (edges - 1) depth (work - n - 1) (package - n - 1))

data Cost = Roots !Int | TypeNode !Int | Name !Bool !Int

-- The reader pays for its whole slice up front. The writer reserves the
-- exact wire bytes before each append, including delayed postorder tags.
charge :: Budget -> Int -> Cost -> Either String Budget
charge (Budget bytes symbols single total nodes edges depth work package) size cost = do
  ensure (size <= bytes) "type bytes"
  ensure (size <= package) "type package work"
  let left = bytes - size
      rest = package - size
  case cost of
    Roots count -> do
      ensure (count <= nodes) "type nodes"
      ensure (count <= edges) "type edges"
      ensure (count <= work) "type work"
      ensure (count <= rest) "type package work"
      Right (Budget left symbols single total nodes edges depth work (rest - count))
    TypeNode level -> do
      ensure (nodes > 0) "type nodes"
      ensure (edges > 0) "type edges"
      ensure (level <= depth) "type depth"
      ensure (work > 0) "type work"
      ensure (rest > 0) "type package work"
      Right (Budget left symbols single total (nodes - 1) (edges - 1) depth (work - 1) (rest - 1))
    Name fresh n -> do
      ensure (not fresh || symbols > 0) "type symbols"
      ensure (n > 0 && n <= single) "type symbol bytes"
      ensure (not fresh || n <= total) "type total symbol bytes"
      ensure (edges > 0) "type edges"
      ensure (n <= work) "type work"
      ensure (n <= rest) "type package work"
      Right (Budget left (if fresh then symbols - 1 else symbols) single
               (if fresh then total - n else total) nodes (edges - 1) depth (work - n) (rest - n))

-- Keep siblings in their original list. A wide constructor needs only one
-- pending frame, and a forall introduces its binder in the body alone.
data Task
  = MoreTypes [XType]
  | Visit !Int !IntSet XType Task
  | VisitKind !Int Kind Task
  | Args !Int !IntSet String !Int [XType] Task
  | Emit !Int Task
  | Bind !Int Task

demand :: forall a. Either String a -> IO a
demand result = case result of
  Left message -> ioError (userError (textToChars message))
  Right value -> seq value (ioReturn value)

checked :: forall a. IO (String, a) -> IO a
checked action = do
  (message, value) <- action
  if eqString message "" then ioReturn value else demand (Left message)

putId :: Int -> Int -> IO ()
putId buf value = do
  byteBufPutU8 buf (andInt 255 value)
  byteBufPutU8 buf (andInt 255 (unsignedShiftRInt value 8))
  byteBufPutU8 buf (andInt 255 (unsignedShiftRInt value 16))
  byteBufPutU8 buf (andInt 255 (unsignedShiftRInt value 24))
  byteBufPutU8 buf (andInt 255 (unsignedShiftRInt value 32))
  byteBufPutU8 buf (andInt 255 (unsignedShiftRInt value 40))
  byteBufPutU8 buf (andInt 255 (unsignedShiftRInt value 48))
  byteBufPutU8 buf (andInt 255 (unsignedShiftRInt value 56))

-- Measurement traverses the same representation and preserves the same
-- first error and all nine charges. There is no buffer in this mode.
data Sink = Store !Int | Measure

writeByte (Store buf) n = byteBufPutU8 buf n
writeByte Measure _ = ioReturn ()
writeWord (Store buf) n = byteBufPutVarInt buf n
writeWord Measure _ = ioReturn ()
writeText (Store buf) s = byteBufPutUtf8 buf s
writeText Measure _ = ioReturn ()
writeId (Store buf) n = putId buf n
writeId Measure n = seq n (ioReturn ())

-- Both the real writer and the private meter consume this program.
-- Charge a visit on descent, even though its opcode is written on ascent.
-- A kind is inspected only after its one-byte visit has been admitted.
putRoots :: Sink -> Budget -> [XType] -> IO Budget
putRoots sink budget roots = do
  a <- newIntArray 9 0
  install a budget
  done <- putTree sink a M.empty (MoreTypes roots)
  case done of
    Left message -> demand (Left message)
    Right _ -> snapshot a

typeFailure :: IntArray -> Int -> Cost -> IO (Either String ())
typeFailure a size cost = do
  before <- snapshot a
  case charge before size cost of
    Left message -> ioReturn (Left message)
    Right _ -> ioReturn (Left "type byte accounting")

putTree :: Sink -> IntArray -> Map String Int -> Task -> IO (Either String ())
putTree sink a names task = case task of
  MoreTypes roots -> case roots of
    [] -> ioReturn (Right ())
    root : rest -> putTree sink a names (Visit 1 IS.empty root (Emit 0 (MoreTypes rest)))
  Emit tag more -> do
    writeByte sink tag
    putTree sink a names more
  Bind i more -> do
    writeByte sink 46
    writeId sink i
    putTree sink a names more
  VisitKind level kind more -> do
    ok <- tryNode a 1 level
    if not ok then typeFailure a 1 (TypeNode level)
      else case kind of
        Star -> do
          writeByte sink 10
          putTree sink a names more
        KArrow left right ->
          putTree sink a names (VisitKind (level + 1) left (VisitKind (level + 1) right (Emit 11 more)))
  Visit level scope ty more -> do
    let width = case ty of
          XVar _ -> 9
          XForall _ _ _ -> 9
          _ -> 1
        deeper = level + 1
    ok <- tryNode a width level
    if not ok then typeFailure a width (TypeNode level)
      else case ty of
        XVar (XTyVar i) ->
          if IS.member i scope
            then do
              writeByte sink 40
              writeId sink i
              putTree sink a names more
            else ioReturn (Left "free type variable")
        XBot -> do
          writeByte sink 41
          putTree sink a names more
        XBotKind k -> putTree sink a names (VisitKind deeper k (Emit 42 more))
        XArrow l r -> putTree sink a names (Visit deeper scope l (Visit deeper scope r (Emit 43 more)))
        XCon name args -> putTree sink a names (Args deeper scope name 0 args more)
        XApply l r -> putTree sink a names (Visit deeper scope l (Visit deeper scope r (Emit 45 more)))
        XForall (XTyVar i) bound body ->
          putTree sink a names (Visit deeper scope bound (Visit deeper (IS.insert i scope) body (Bind i more)))
  Args level scope name count args more -> case args of
    arg : rest ->
      putTree sink a names (Visit level scope arg (Args level scope name (count + 1) rest more))
    [] -> do
      let available = M.size names
          slot = fromMaybe available (M.lookup compareString name names)
          fresh = slot == available
          n = stringUtf8Length name
          size = W.varBytes count + W.varBytes slot + (if fresh then W.varBytes n + n else 0)
      ok <- tryName a size fresh n
      if not ok then typeFailure a size (Name fresh n)
        else do
          writeByte sink 44
          writeWord sink count
          writeWord sink slot
          if fresh
            then do
              writeWord sink n
              writeText sink name
              let updated = M.insert compareString name slot names
              seq updated (putTree sink a updated more)
            else putTree sink a names more

data Slots = Sparse !(STArray IOWorld (IntMap Int)) | Dense !IntTable

data Output = Output !Int !Budget !(Map String Int) !(IntMap Int)
            | Linear !Sink !IntArray !(STArray IOWorld (Map String Int)) !Slots
data Input = Input !Budget !Names !(IntMap Int) !IntSet !Int

emitName :: Sink -> Budget -> Map String Int -> String -> IO (Budget, Map String Int)
emitName buf budget names name = do
  let available = M.size names
      slot = fromMaybe available (M.lookup compareString name names)
      fresh = slot == available
      n = stringUtf8Length name
      size = W.varBytes slot + (if fresh then W.varBytes n + n else 0)
  next <- demand (charge budget size (Name fresh n))
  writeWord buf slot
  if fresh
    then do
      writeWord buf n
      writeText buf name
      let updated = M.insert compareString name slot names
      seq updated (ioReturn (next,updated))
    else ioReturn (next,names)

measureTypes :: Budget -> [XType] -> IO Budget
measureTypes budget@(Budget _ _ _ _ nodes _ _ _ _) roots =
  case W.boundedLength nodes roots of
    Left _ -> demand (Left "type nodes")
    Right count -> do
      initial <- demand (charge budget (3 + W.varBytes count + count) (Roots count))
      putRoots Measure initial roots

encodeInto :: Int -> Budget -> Int -> [XType] -> IO Budget
encodeInto buf initial count roots = do
  byteBufPutUtf8 buf "TY"
  byteBufPutU8 buf 1
  byteBufPutVarInt buf count
  putRoots (Store buf) initial roots

encode :: Budget -> [XType] -> IO (Either String (ByteArray, Budget))
encode budget@(Budget _ _ _ _ nodes _ _ _ _) roots =
  -- Keep the spine traversal inside the action, before buffer acquisition.
  ioBind (ioReturn ()) (\_ ->
    case W.boundedLength nodes roots of
      Left _ -> ioReturn (Left "type nodes")
      Right count -> withBuffer budget (3 + W.varBytes count + count) count (\buf initial -> encodeInto buf initial count roots))

digestTypes :: Budget -> [XType] -> IO (Either String (String, Budget))
digestTypes budget@(Budget bytes _ _ _ nodes _ _ _ package) roots =
  ioBind (ioReturn ()) (\_ ->
    case W.boundedLength nodes roots of
      Left _ -> ioReturn (Left "type nodes")
      Right count ->
        catchIOError
          (do
              initial <- demand (charge budget (3 + W.varBytes count + count) (Roots count))
              buf <- checked (newByteBufOrError 0 (min bytes package))
              catchIOError
                (do
                    final@(Budget left _ _ _ _ _ _ _ _) <- encodeInto buf initial count roots
                    written <- checked (byteBufLengthOrError buf)
                    if written /= bytes - left
                      then demand (Left "type byte accounting")
                      else do
                        h <- checked sha256StartOrError
                        hex <- catchIOError
                          (do
                              err <- sha256FeedByteBufOrError h buf
                              if eqString err "" then checked (sha256FinishOrError h) else demand (Left err))
                          (\err -> do
                              sha256Abort h
                              ioError err)
                        byteBufAbort buf
                        ioReturn (Right (hex, final)))
                (\err -> do
                    byteBufAbort buf
                    ioError err))
          (\err -> ioReturn (Left (textFromChars (ioeGetErrorString err)))))

withBuffer :: Budget -> Int -> Int -> (Int -> Budget -> IO Budget) -> IO (Either String (ByteArray, Budget))
withBuffer budget@(Budget bytes _ _ _ _ _ _ _ package) size count action =
  catchIOError
    (do
        initial <- demand (charge budget size (Roots count))
        buf <- checked (newByteBufOrError 0 (min bytes package))
        catchIOError
          (do
              final@(Budget left _ _ _ _ _ _ _ _) <- action buf initial
              written <- checked (byteBufLengthOrError buf)
              if written /= bytes - left
                then demand (Left "type byte accounting")
                else do
                  blob <- checked (byteBufFinishOrError buf)
                  ioReturn (Right (blob, final))
          )
          (\err -> do
              byteBufAbort buf
              ioError err
          )
    )
    (\err -> ioReturn (Left (textFromChars (ioeGetErrorString err))))

-- The decoder computes free variables bottom up. In particular the
-- binder cannot remove a free occurrence from its own bound.
data Operand = K !Int !Kind | T !Int !IntSet !XType

data Names = Names !(Map String ()) !(IntMap (String, Int))

-- All artifact payload fields are byte-aligned. Give the existing
-- strict reader the exact symbol boundary, including for its final scalar.
readText :: Int -> W.Read String
readText size = W.Read (\(W.Cursor bytes pos end) ->
  if size > quotInt (end - pos) 8
    then ioReturn (Left "truncated type symbol")
    else do
      let start = quotInt pos 8
      result <- W.readUtf8StrictIO bytes start (start + size)
      ioReturn (mapEither (\text -> (text, W.Cursor bytes (pos + size * 8) end)) result))

readName :: Budget -> Names -> W.Read (Budget, Names, String)
readName budget names@(Names used slots) = do
  let fresh = IM.size slots
  slot <- W.getNat fresh
  case IM.lookup slot slots of
    Just (name, size) -> do
      next <- W.liftEither (charge budget 0 (Name False size))
      W.returnRead (next, names, name)
    Nothing -> do
      size <- W.getNat (W.maxSymbolBytes W.defaultLimits)
      next <- W.liftEither (charge budget 0 (Name True size))
      name <- readText size
      W.checkRead (not (M.member compareString name used)) "duplicate type symbol"
      let more = Names (M.insert compareString name () used) (IM.insert slot (name, size) slots)
      seq more (W.returnRead (next, more, name))

-- Pop only already-checked type operands, restoring argument order.
popArgs :: Int -> [Operand] -> [XType] -> Int -> IntSet -> Either String (([XType], Int, IntSet), [Operand])
popArgs count stack args height free =
  if count == 0
    then Right ((args, height, free), stack)
    else case stack of
      T level vars arg : rest ->
        let taller = max height level
            allVars = IS.union vars free
            more = arg : args
         in seq taller (seq allVars (seq more (popArgs (count - 1) rest more taller allVars)))
      _ -> Left "type arguments"

readNodes :: Budget -> Names -> Int -> [Operand] -> [XType] -> W.Read ([XType], Budget)
readNodes budget names count stack roots =
  if count == 0
    then W.returnRead (reverse roots, budget)
    else do
      tag <- W.getBits 8
      let push level value rest = do
            next <- W.liftEither (charge budget 0 (TypeNode level))
            seq value (readNodes next names count (value : rest) roots)
      case tag of
        0 -> case stack of
          [T _ vars ty] -> do
            W.checkRead (IS.null vars) "free type variable"
            let more = ty : roots
            seq more (readNodes budget names (count - 1) [] more)
          _ -> W.failRead "type root"
        10 -> push 1 (K 1 Star) stack
        11 -> case stack of
          K r b : K l a : rest ->
            let level = 1 + max l r
             in push level (K level (KArrow a b)) rest
          _ -> W.failRead "kind operands"
        40 -> do
          i <- W.getBits 64
          push 1 (T 1 (IS.singleton i) (XVar (XTyVar i))) stack
        41 -> push 1 (T 1 IS.empty XBot) stack
        42 -> case stack of
          K depth kind : rest -> push (depth + 1) (T (depth + 1) IS.empty (XBotKind kind)) rest
          _ -> W.failRead "bottom kind"
        44 -> do
          arity <- W.getNat (W.maxNodes W.defaultLimits)
          ((args, height, free), rest) <- W.liftEither (popArgs arity stack [] 0 IS.empty)
          next <- W.liftEither (charge budget 0 (TypeNode (height + 1)))
          (paid, updated, name) <- readName next names
          let value = T (height + 1) free (XCon name args)
          seq value (readNodes paid updated count (value : rest) roots)
        _ ->
          if tag == 43 || tag == 45 || tag == 46
            then case stack of
              T r ys b : T l xs a : rest ->
                let level = 1 + max l r
                 in if tag == 46
                      then do
                        i <- W.getBits 64
                        push level (T level (IS.union xs (IS.delete i ys)) (XForall (XTyVar i) a b)) rest
                      else push level (T level (IS.union xs ys) (if tag == 43 then XArrow a b else XApply a b)) rest
              _ -> W.failRead "type operands"
            else W.failRead "type tag"

readBlock :: Budget -> W.Read ([XType], Budget)
readBlock budget = do
  magic <- W.getBits 16
  W.checkRead (magic == 22868) "type magic"
  version <- W.getBits 8
  W.checkRead (version == 1) "type version"
  count <- W.getNat (W.maxNodes W.defaultLimits)
  remaining <- W.remainingBits
  W.checkRead (count <= quotInt remaining 16) "type root count"
  initial <- W.liftEither (charge budget 0 (Roots count))
  readNodes initial (Names M.empty IM.empty) count [] []

decode :: Budget -> ByteArray -> IO (Either String ([XType], Budget))
decode budget bytes = do
  size <- lengthByteArray bytes
  case charge budget size (Roots 0) of
    Left message -> ioReturn (Left message)
    Right next -> W.runSection bytes 0 size (readBlock next)

-- Other typed sections share the remaining quotas, never the local slots.
-- Charge every structural word as one node, edge and visit. Names pay the
-- same reference and text costs as constructor symbols in TY.
writePayload :: Budget -> (Output -> IO Output) -> IO (Either String (ByteArray, Budget))
writePayload budget action = withBuffer budget 0 1 (\buf initial -> do
  result <- action (Output buf initial M.empty IM.empty)
  case result of
    Output _ final _ _ -> ioReturn final
    Linear _ _ _ _ -> demand (Left "internal output mode"))

-- One cursor for a closed, single-threaded encoder. The public callback
-- above retains its immutable cursors even after subsequent output.
-- Thread the current result through every call. On failure discard
-- the entire stream. Never catch and resume or reuse an old handle.
writeLinear :: Budget -> (Output -> IO Output) -> IO (Either String (ByteArray, Budget))
writeLinear budget action = writeProgram budget (streamSection action)

-- Programs pass this one handle unchanged. Only the generic codecs
-- need the Output representation.
data Stream = Stream !Sink !IntArray !(STArray IOWorld (Map String Int)) !(STArray IOWorld (IntMap Int))

streamSection :: (Output -> IO Output) -> Stream -> IO ()
streamSection action (Stream buf a names slots) = do
  _ <- action (Linear buf a names (Sparse slots))
  ioReturn ()

writeProgram :: Budget -> (Stream -> IO ()) -> IO (Either String (ByteArray, Budget))
writeProgram budget action = withBuffer budget 0 1 (\buf initial ->
  withStream (Store buf) initial action)

measurePayload :: Budget -> (Output -> IO Output) -> IO Budget
measurePayload budget action = do
  initial <- demand (charge budget 0 (Roots 1))
  withStream Measure initial (streamSection action)

withStream buf initial action = do
  a <- newIntArray 9 0
  install a initial
  names <- stToIO (newSTArray 1 M.empty)
  slots <- stToIO (newSTArray 1 IM.empty)
  action (Stream buf a names slots)
  snapshot a

streamDepth :: Int -> Stream -> IO ()
streamDepth level (Stream _ a _ _) = do
  depth <- readIntArray a 6
  if level <= depth then ioReturn () else demand (Left "term depth")

install :: IntArray -> Budget -> IO ()
install a (Budget b s k t n e d w p) = do
  writeIntArray a 0 b
  writeIntArray a 1 s
  writeIntArray a 2 k
  writeIntArray a 3 t
  writeIntArray a 4 n
  writeIntArray a 5 e
  writeIntArray a 6 d
  writeIntArray a 7 w
  writeIntArray a 8 p

snapshot :: IntArray -> IO Budget
snapshot a = do
  b <- readIntArray a 0
  s <- readIntArray a 1
  k <- readIntArray a 2
  t <- readIntArray a 3
  n <- readIntArray a 4
  e <- readIntArray a 5
  d <- readIntArray a 6
  w <- readIntArray a 7
  p <- readIntArray a 8
  ioReturn (Budget b s k t n e d w p)

readPayload :: forall a. Budget -> ByteArray -> (Input -> W.Read (a, Input)) -> IO (Either String (a, Budget))
readPayload budget bytes action = do
  size <- lengthByteArray bytes
  case charge budget size (Roots 1) of
    Left message -> ioReturn (Left message)
    Right next -> W.runSection bytes 0 size (do
      (value, Input final _ _ _ _) <- action (Input next (Names M.empty IM.empty) IM.empty IS.empty 0)
      W.returnRead (value, final))

-- On failure defer to the original checker for the precise first error.
over :: IntArray -> Int -> Cost -> IO ()
over a size cost = do
  before <- snapshot a
  _ <- demand (charge before size cost)
  demand (Left "type byte accounting")

scalar :: IntArray -> Int -> IO ()
scalar a width = do
  ok <- tryScalar a width
  if ok then ioReturn () else over a width (TypeNode 1)

tryScalar :: IntArray -> Int -> IO Bool
tryScalar a width = tryNode a width 1

tryNode :: IntArray -> Int -> Int -> IO Bool
tryNode a width level = do
  b <- readIntArray a 0
  n <- readIntArray a 4
  e <- readIntArray a 5
  d <- readIntArray a 6
  w <- readIntArray a 7
  p <- readIntArray a 8
  if width <= b && n > 0 && e > 0 && d >= level && w > 0 && p > width
    then do
      writeIntArray a 0 (b - width)
      writeIntArray a 4 (n - 1)
      writeIntArray a 5 (e - 1)
      writeIntArray a 7 (w - 1)
      writeIntArray a 8 (p - width - 1)
      ioReturn True
    else ioReturn False

chargeName :: IntArray -> Int -> Bool -> Int -> IO ()
chargeName a width fresh len = do
  ok <- tryName a width fresh len
  if ok then ioReturn () else over a width (Name fresh len)

tryName :: IntArray -> Int -> Bool -> Int -> IO Bool
tryName a width fresh len = do
  b <- readIntArray a 0
  s <- readIntArray a 1
  k <- readIntArray a 2
  t <- readIntArray a 3
  e <- readIntArray a 5
  w <- readIntArray a 7
  p <- readIntArray a 8
  if width <= b && (not fresh || (s > 0 && len <= t)) && len > 0 && len <= k && e > 0 && len <= w && width <= p && len <= p - width
    then do
      writeIntArray a 0 (b - width)
      writeIntArray a 5 (e - 1)
      writeIntArray a 7 (w - len)
      writeIntArray a 8 (p - width - len)
      if fresh
        then do
          writeIntArray a 1 (s - 1)
          writeIntArray a 3 (t - len)
        else ioReturn ()
      ioReturn True
    else ioReturn False

putWord :: Int -> Output -> IO Output
putWord value (Output buf budget names slots) = do
  demand (ensure (value >= 0 && value <= W.maxEdges W.defaultLimits) "declaration word")
  next <- demand (charge budget (W.varBytes value) (TypeNode 1))
  byteBufPutVarInt buf value
  ioReturn (Output buf next names slots)
putWord value out@(Linear buf a _ _) = do
  scalarWord buf a value
  ioReturn out

streamWord :: Int -> Stream -> IO ()
streamWord value (Stream buf a _ _) = scalarWord buf a value

scalarWord :: Sink -> IntArray -> Int -> IO ()
scalarWord buf a value =
  if value >= 0 && value <= W.maxEdges W.defaultLimits
    then do
      scalar a (W.varBytes value)
      writeWord buf value
    else demand (Left "declaration word")

getWord :: Input -> W.Read (Int, Input)
getWord (Input budget names slots ids height) = do
  -- A flat list of symbol references can have more edges than nodes.
  value <- W.getNat (W.maxEdges W.defaultLimits)
  next <- W.liftEither (charge budget 0 (TypeNode 1))
  W.returnRead (value, Input next names slots ids height)

putSymbol :: String -> Output -> IO Output
putSymbol name (Output buf budget names slots) = do
  (next,more) <- emitName (Store buf) budget names name
  ioReturn (Output buf next more slots)
putSymbol name out@(Linear buf a store _) = do
  linearName name buf a store
  ioReturn out

streamName :: String -> Stream -> IO ()
streamName name (Stream buf a store _) = linearName name buf a store

linearName :: String -> Sink -> IntArray -> STArray IOWorld (Map String Int) -> IO ()
linearName name buf a store = do
  names <- stToIO (readSTArray store 0)
  let available = M.size names
      slot = fromMaybe available (M.lookup compareString name names)
      fresh = slot == available
      n = stringUtf8Length name
      width = W.varBytes slot + (if fresh then W.varBytes n + n else 0)
  chargeName a width fresh n
  writeWord buf slot
  if fresh
    then do
      writeWord buf n
      writeText buf name
      let more = M.insert compareString name slot names
      seq more (stToIO (writeSTArray store 0 more))
    else ioReturn ()

getSymbol :: Input -> W.Read (String, Input)
getSymbol (Input budget names slots ids height) = do
  (next, more, name) <- readName budget names
  W.returnRead (name, Input next more slots ids height)

outputDepth :: String -> Int -> Output -> IO ()
outputDepth message level (Output _ (Budget _ _ _ _ _ _ depth _ _) _ _) =
  if level <= depth then ioReturn () else demand (Left message)
outputDepth message level (Linear _ a _ _) = do
  depth <- readIntArray a 6
  if level <= depth then ioReturn () else demand (Left message)

inputDepth :: String -> Int -> Input -> W.Read ()
inputDepth message level (Input (Budget _ _ _ _ _ _ depth _ _) _ _ _ _) =
  W.checkRead (level <= depth) message

outputCount :: forall a. [a] -> Output -> IO Int
outputCount values (Output _ (Budget bytes _ _ _ _ edges _ work package) _ _) =
  demand (W.boundedLength (min (min bytes edges) (min work package)) values)
outputCount values (Linear _ a _ _) = do
  b <- readIntArray a 0
  e <- readIntArray a 5
  w <- readIntArray a 7
  p <- readIntArray a 8
  demand (W.boundedLength (min (min b e) (min w p)) values)

-- Signed integers and IEEE bit patterns use the same LE64 representation.
putFixed :: Int -> Output -> IO Output
putFixed n (Output buf budget names slots) = do
  next <- demand (charge budget 8 (TypeNode 1))
  putId buf n
  ioReturn (Output buf next names slots)
putFixed n out@(Linear buf a _ _) = do
  scalar a 8
  writeId buf n
  ioReturn out

streamFixed :: Int -> Stream -> IO ()
streamFixed n (Stream buf a _ _) = do
  scalar a 8
  writeId buf n

getFixed :: Input -> W.Read (Int, Input)
getFixed (Input budget names slots ids height) = do
  value <- W.getBits 64
  next <- W.liftEither (charge budget 0 (TypeNode 1))
  W.returnRead (value, Input next names slots ids height)

-- Term identities are local to one payload. An occurrence's spelling is
-- encoded separately, even if its numeric ID has already been seen.
putLocal :: Int -> Output -> IO Output
putLocal i out@(Output _ _ _ slots) = case IM.lookup i slots of
  Just slot -> putWord slot out
  Nothing -> do
    let slot = IM.size slots
    next <- putWord slot out
    after <- putFixed i next
    case after of
      Output buf budget names _ -> ioReturn (Output buf budget names (IM.insert i slot slots))
      Linear _ _ _ _ -> demand (Left "internal output mode")
putLocal i out@(Linear (Store buf) a _ (Dense slots)) = do
  next <- directLocal i (Live buf a M.empty (Dense slots))
  case next of
    Stopped reason -> demand (Left reason)
    Live _ _ _ _ -> ioReturn out
putLocal _ (Linear Measure _ _ (Dense _)) = demand (Left "invalid measurement")
putLocal i out@(Linear buf a _ (Sparse store)) = do
  linearLocal i buf a store
  ioReturn out

streamLocal :: Int -> Stream -> IO ()
streamLocal i (Stream buf a _ store) = linearLocal i buf a store

linearLocal :: Int -> Sink -> IntArray -> STArray IOWorld (IntMap Int) -> IO ()
linearLocal i buf a store = do
  slots <- stToIO (readSTArray store 0)
  case IM.lookup i slots of
    Just slot -> scalarWord buf a slot
    Nothing -> do
      let slot = IM.size slots
      scalarWord buf a slot
      scalar a 8
      writeId buf i
      let more = IM.insert i slot slots
      seq more (stToIO (writeSTArray store 0 more))

getLocal :: Input -> W.Read (Int, Input)
getLocal input = do
  (slot, next@(Input _ _ slots ids _)) <- getWord input
  case IM.lookup slot slots of
    Just i -> W.returnRead (i, next)
    Nothing -> do
      W.checkRead (slot == IM.size slots) "term local slot"
      (i, Input budget names _ _ height) <- getFixed next
      W.checkRead (not (IS.member i ids)) "duplicate term identity"
      W.returnRead (i, Input budget names (IM.insert slot i slots) (IS.insert i ids) height)

-- A nested sequence of declaration programs is a child of XWithData.
-- On descent lend it only the remaining depth, restoring the ceiling but
-- keeping all spent resources. On reduction use the tallest completed root.
putNested :: Int -> (Output -> IO Output) -> Output -> IO Output
putNested level action (Output buf budget@(Budget _ _ _ _ _ _ depth _ _) names slots) = do
  let at d (Budget bytes count single total nodes edges _ work package) =
        Budget bytes count single total nodes edges d work package
  demand (ensure (level >= 0 && level < depth) "term depth")
  result <- action (Output buf (at (depth - level) budget) names slots)
  case result of
    Output target final more ids -> ioReturn (Output target (at depth final) more ids)
    Linear _ _ _ _ -> demand (Left "internal output mode")
putNested level action out@(Linear _ a _ _) = do
  depth <- readIntArray a 6
  demand (ensure (level >= 0 && level < depth) "term depth")
  writeIntArray a 6 (depth - level)
  _ <- action out
  writeIntArray a 6 depth
  ioReturn out

recordHeight :: Int -> Input -> Input
recordHeight h (Input budget names slots ids old) = Input budget names slots ids (max old h)

getNested :: forall a. (Input -> W.Read (a, Input)) -> Input -> W.Read (a, Int, Input)
getNested action (Input budget names slots ids old) = do
  (value, Input final more table used h) <- action (Input budget names slots ids 0)
  W.returnRead (value, h, Input final more table used old)

-- Exact differences are usable only on the same successful path, with
-- the same per-symbol and nesting limits. A failed attempt changes no
-- column. The caller replays the original codec for its first diagnostic.
data CostRecord = NoCost | Paid !Budget

recordCost (Budget b n s t v e d w p) (Budget b1 n1 s1 t1 v1 e1 d1 w1 p1) =
  if b1 <= b && n1 <= n && s1 == s && t1 <= t && v1 <= v &&
     e1 <= e && d1 == d && w1 <= w && p1 <= p
    then Paid (Budget (b - b1) (n - n1) s (t - t1) (v - v1) (e - e1) d (w - w1) (p - p1))
    else NoCost

repeatCost :: CostRecord -> Budget -> Maybe Budget
repeatCost NoCost _ = Nothing
repeatCost (Paid used) current = case recordCost current used of
  NoCost -> Nothing
  Paid left -> Just left

-- The child has a fresh name table. Only the parent section length is
-- charged after it, by the ordinary putSection implementation below.
data Child = Child !ByteArray !CostRecord

rememberSection start encodeOne remember out@(Linear (Store buf) a _ _) = do
  before <- snapshot a
  (bytes,after) <- encodeOne before >>= demand
  final <- appendSection buf bytes after
  install a final
  remember (recordCost start final) (Child bytes (recordCost before after))
  ioReturn out
rememberSection _ encodeOne _ out = putSection encodeOne out

repeatSection (Child bytes used) encodeOne = putSection send
  where
    send budget@(Budget b _ _ _ _ _ _ _ _) = case repeatCost used budget of
      Nothing -> encodeOne budget
      Just after@(Budget left _ _ _ _ _ _ _ _) -> do
        n <- lengthByteArray bytes
        if n == b - left then ioReturn (Right (bytes,after)) else encodeOne budget

appendSection buf bytes after = do
  n <- lengthByteArray bytes
  final <- demand (charge after (W.varBytes n) (TypeNode 1))
  byteBufPutVarInt buf n
  byteBufPutSlice buf bytes (0,n)
  ioReturn final

-- A length-delimited typed payload owns fresh slots. The enclosing reader
-- already paid for all physical bytes. Lend exactly n to the nested decoder
-- and reclaim its exhausted byte column, retaining every logical charge.
putSection :: (Budget -> IO (Either String (ByteArray,Budget))) -> Output -> IO Output
putSection encodeOne (Output buf budget names slots) = do
  (bytes,after) <- encodeOne budget >>= demand
  final <- appendSection buf bytes after
  ioReturn (Output buf final names slots)
putSection _ (Linear Measure _ _ _) = demand (Left "unmetered nested section")
putSection encodeOne out@(Linear (Store buf) a _ _) = do
  left <- snapshot a
  (bytes,after) <- encodeOne left >>= demand
  final <- appendSection buf bytes after
  install a final
  ioReturn out

sizedSection :: (Budget -> IO Budget) -> (Budget -> IO (Either String (ByteArray,Budget))) -> Output -> IO Output
sizedSection meter _ out@(Linear Measure a _ _) = do
  before@(Budget bytes _ _ _ _ _ _ _ _) <- snapshot a
  after@(Budget left _ _ _ _ _ _ _ _) <- meter before
  final <- demand (charge after (W.varBytes (bytes - left)) (TypeNode 1))
  install a final
  ioReturn out
sizedSection _ encodeOne out = putSection encodeOne out

getSection :: forall a. (Budget -> ByteArray -> IO (Either String (a,Budget))) -> Input -> W.Read (a,Input)
getSection decodeOne (Input budget names slots ids h) = do
  n <- W.getNat (W.maxBytes W.defaultLimits)
  bits <- W.remainingBits
  W.checkRead (remInt bits 8 == 0 && n > 0 && n <= quotInt bits 8) "artifact section length"
  Budget left count single total nodes edges depth work package <- W.liftEither (charge budget 0 (TypeNode 1))
  W.Read (\(W.Cursor bytes pos end) -> do
    raw <- newByteArray n 0
    message <- copyByteArraySliceOrError (raw,0) (bytes,quotInt pos 8) n
    if not (eqString message "") then ioReturn (Left message) else do
      result <- decodeOne (Budget n count single total nodes edges depth work (package+n)) raw
      ioReturn (do
        (value,Budget remaining c s t v e d w p) <- result
        ensure (remaining == 0 && p <= package) "artifact section accounting"
        let next = Input (Budget left c s t v e d w p) names slots ids h
        Right ((value,next),W.Cursor bytes (pos + n * 8) end)))

-- Internal single-use cursor for the XT encoder. Thread every returned
-- value exactly once, stop on failure and discard the entire run. Never
-- retain, replay, resume twice or pass a cursor between runs, including
-- during a section callback. General writers must use writePayload.
-- The closed XT loop has no arbitrary IO. Channel the first error to
-- its driver. A suspended ordinary codec shares both numbering spaces.
data Direct = Live !Int !IntArray !(Map String Int) !Slots | Stopped String

runDirect :: Budget -> (Direct -> IO Direct) -> IO (Either String (ByteArray,Budget))
runDirect budget action = withBuffer budget 0 1 (\buf initial -> do
  a <- newIntArray 10 0
  install a initial
  slots <- newIntTable
  result <- action (Live buf a M.empty (Dense slots))
  case result of
    Stopped reason -> demand (Left reason)
    Live _ _ _ _ -> snapshot a)

directSection :: (Output -> IO Output) -> Direct -> IO Direct
directSection _ out@(Stopped _) = ioReturn out
directSection action (Live buf a names slots) = do
  store <- stToIO (newSTArray 1 names)
  _ <- action (Linear (Store buf) a store slots)
  more <- stToIO (readSTArray store 0)
  ioReturn (Live buf a more slots)

stopped (Stopped _) = True
stopped _ = False

directDepth :: Int -> Direct -> IO Direct
directDepth _ out@(Stopped _) = ioReturn out
directDepth level out@(Live _ a _ _) = do
  d <- readIntArray a 6
  if level <= d then ioReturn out else ioReturn (Stopped "term depth")

exhausted :: IntArray -> Int -> Cost -> IO Direct
exhausted a bytes cost = do
  previous <- snapshot a
  case charge previous bytes cost of
    Left reason -> ioReturn (Stopped reason)
    Right _ -> ioReturn (Stopped "type byte accounting")

directWord :: Int -> Direct -> IO Direct
directWord _ out@(Stopped _) = ioReturn out
directWord n out@(Live buf a _ _) =
  if n >= 0 && n <= W.maxEdges W.defaultLimits
    then do
      let size = W.varBytes n
      ok <- tryScalar a size
      if ok
        then do
          byteBufPutVarInt buf n
          ioReturn out
        else exhausted a size (TypeNode 1)
    else ioReturn (Stopped "declaration word")

directFixed :: Int -> Direct -> IO Direct
directFixed _ out@(Stopped _) = ioReturn out
directFixed n out@(Live buf a _ _) = do
  ok <- tryScalar a 8
  if ok
    then do
      putId buf n
      ioReturn out
    else exhausted a 8 (TypeNode 1)

directName :: String -> Direct -> IO Direct
directName _ out@(Stopped _) = ioReturn out
directName name out@(Live buf a names slots) = do
  let available = M.size names
      slot = fromMaybe available (M.lookup compareString name names)
      fresh = slot == available
      n = stringUtf8Length name
      width = W.varBytes slot + (if fresh then W.varBytes n + n else 0)
  ok <- tryName a width fresh n
  if ok
    then do
      byteBufPutVarInt buf slot
      if fresh
        then do
          byteBufPutVarInt buf n
          byteBufPutUtf8 buf name
          ioReturn (Live buf a (M.insert compareString name slot names) slots)
        else ioReturn out
    else exhausted a width (Name fresh n)

-- Values are one-based so both zero and negative XName IDs are ordinary keys.
-- Counter 9 is separate from the nine remaining allowances (0..8).
directLocal :: Int -> Direct -> IO Direct
directLocal _ out@(Stopped _) = ioReturn out
directLocal _ (Live _ _ _ (Sparse _)) = ioReturn (Stopped "internal local cursor")
directLocal i out@(Live _ a _ (Dense table)) = do
  index <- readIntArray a 9
  old <- if index == 0 then ioReturn 0 else readIntTable table i
  if old > 0 then directWord (old - 1) out else do
    one <- directWord index out
    next <- directFixed i one
    if stopped next then ioReturn next else do
      writeIntTable table i (index + 1)
      writeIntArray a 9 (index + 1)
      ioReturn next

-- A flat sequence of scalar fields, with no local IDs or nested sections.
-- The tail stays lazy so a rejected field never inspects its successor.
data Fields = EndFields | CodeField Int Fields | FixedField Int Fields | LabelField String Fields | InvalidField String

-- In a linear stream the symbol table is committed at the end of the
-- sequence. A failing prefix cannot be used for recovery.
putFields :: Fields -> Output -> IO Output
putFields fields out@(Linear (Store buf) a names slots) = do
  previous <- stToIO (readSTArray names 0)
  result <- sendFields fields (Live buf a previous slots)
  case result of
    Stopped reason -> demand (Left reason)
    Live _ _ current _ -> do
      stToIO (writeSTArray names 0 current)
      ioReturn out
putFields fields out = case fields of
  EndFields -> ioReturn out
  CodeField n rest -> putWord n out >>= putFields rest
  FixedField n rest -> putFixed n out >>= putFields rest
  LabelField name rest -> putSymbol name out >>= putFields rest
  InvalidField reason -> demand (Left reason)

sendFields :: Fields -> Direct -> IO Direct
sendFields _ out@(Stopped _) = ioReturn out
sendFields fields out = case fields of
  EndFields -> ioReturn out
  CodeField n rest -> do
    next <- directWord n out
    sendFields rest next
  FixedField n rest -> do
    next <- directFixed n out
    sendFields rest next
  LabelField name rest -> do
    next <- directName name out
    sendFields rest next
  InvalidField reason -> ioReturn (Stopped reason)

-- Skip an opaque child in a previously verified image. The outer slice
-- has already been paid for. The committed meter charges the whole part
-- to the new pair, independently of this bounded metadata walk.
skipChild (Input budget names slots ids h) = do
  n <- W.getNat (W.maxBytes W.defaultLimits)
  bits <- W.remainingBits
  W.checkRead (remInt bits 8 == 0 && n > 0 && n <= quotInt bits 8) "artifact child span"
  next <- W.liftEither (charge budget 0 (TypeNode 1))
  W.Read (\(W.Cursor bytes pos end) ->
    ioReturn (Right (((),Input next names slots ids h),W.Cursor bytes (pos + n * 8) end)))

costs (Budget b n s t v e d w p) = [b,n,s,t,v,e,d,w,p]

debit values left = case values of
  [b,n,s,t,v,e,d,w,p] ->
    if all (\x -> x >= 0) values then repeatCost (Paid (Budget b n s t v e d w p)) left else Nothing
  _ -> Nothing
