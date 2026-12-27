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
    start, allowance, replayLimit, frame, directoryKey, putSection, getSection,
    encode,
    decode,
    Output, Input,
    writePayload, readPayload,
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
  = Visit !Int !IntSet XType
  | VisitKind !Int Kind
  | Args !Int !IntSet String !Int [XType]
  | Emit !Int
  | Bind !Int

demand :: forall a. Either String a -> IO a
demand result = case result of
  Left message -> ioError (userError (textToChars message))
  Right value -> seq value (ioReturn value)

checked :: forall a. IO (String, a) -> IO a
checked action = do
  (message, value) <- action
  if eqString message "" then ioReturn value else demand (Left message)

putId :: Int -> Int -> Int -> IO ()
putId buf value shift =
  if shift == 64
    then ioReturn ()
    else do
      byteBufPutU8 buf (andInt 255 (unsignedShiftRInt value shift))
      putId buf value (shift + 8)

putRoots :: Int -> Budget -> Map String Int -> [XType] -> IO Budget
putRoots buf budget names roots = case roots of
  [] -> ioReturn budget
  root : rest -> put buf budget names [Visit 1 IS.empty root] rest

put :: Int -> Budget -> Map String Int -> [Task] -> [XType] -> IO Budget
put buf budget names tasks roots = case tasks of
  [] -> do
    byteBufPutU8 buf 0
    putRoots buf budget names roots
  task : more -> case task of
    Emit tag -> do
      byteBufPutU8 buf tag
      put buf budget names more roots
    Bind i -> do
      byteBufPutU8 buf 46
      putId buf i 0
      put buf budget names more roots
    VisitKind level kind -> do
      next <- demand (charge budget 1 (TypeNode level))
      case kind of
        Star -> put buf next names (Emit 10 : more) roots
        KArrow a b -> put buf next names (VisitKind (level + 1) a : VisitKind (level + 1) b : Emit 11 : more) roots
    Visit level scope ty -> do
      let width = case ty of
            XVar _ -> 9
            XForall _ _ _ -> 9
            _ -> 1
          visit = Visit (level + 1) scope
      next <- demand (charge budget width (TypeNode level))
      case ty of
        XVar (XTyVar i) ->
          if IS.member i scope
            then do
              byteBufPutU8 buf 40
              putId buf i 0
              put buf next names more roots
            else demand (Left "free type variable")
        XBot -> put buf next names (Emit 41 : more) roots
        XBotKind k -> put buf next names (VisitKind (level + 1) k : Emit 42 : more) roots
        XArrow a b -> put buf next names (visit a : visit b : Emit 43 : more) roots
        XCon name args -> put buf next names (Args (level + 1) scope name 0 args : more) roots
        XApply a b -> put buf next names (visit a : visit b : Emit 45 : more) roots
        XForall (XTyVar i) bound body ->
          put buf next names (visit bound : Visit (level + 1) (IS.insert i scope) body : Bind i : more) roots
    Args level scope name count args -> case args of
      arg : rest ->
        put buf budget names (Visit level scope arg : Args level scope name (count + 1) rest : more) roots
      [] -> do
        Output _ next updated _ <- emitName (Just count) name (Output buf budget names IM.empty)
        put buf next updated more roots

data Output = Output !Int !Budget !(Map String Int) !(IntMap Int)
data Input = Input !Budget !Names !(IntMap Int) !IntSet !Int

emitName :: Maybe Int -> String -> Output -> IO Output
emitName arity name (Output buf budget names slots) = do
  let available = M.size names
      slot = fromMaybe available (M.lookup compareString name names)
      fresh = slot == available
      n = stringUtf8Length name
      prefix = case arity of
        Nothing -> 0
        Just count -> W.varBytes count
      size = prefix + W.varBytes slot + (if fresh then W.varBytes n + n else 0)
  next <- demand (charge budget size (Name fresh n))
  case arity of
    Nothing -> ioReturn ()
    Just count -> do
      byteBufPutU8 buf 44
      byteBufPutVarInt buf count
  byteBufPutVarInt buf slot
  if fresh
    then do
      byteBufPutVarInt buf n
      byteBufPutUtf8 buf name
      let updated = Output buf next (M.insert compareString name slot names) slots
      seq updated (ioReturn updated)
    else ioReturn (Output buf next names slots)

encode :: Budget -> [XType] -> IO (Either String (ByteArray, Budget))
encode budget@(Budget _ _ _ _ nodes _ _ _ _) roots =
  -- Keep the spine traversal inside the action, before buffer acquisition.
  ioBind (ioReturn ()) (\_ ->
    case W.boundedLength nodes roots of
      Left _ -> ioReturn (Left "type nodes")
      Right count -> withBuffer budget (3 + W.varBytes count + count) count (\buf initial -> do
        byteBufPutUtf8 buf "TY"
        byteBufPutU8 buf 1
        byteBufPutVarInt buf count
        putRoots buf initial M.empty roots))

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

-- Keep the small-name path in place. For larger names isolate exactly
-- the charged field for the chunked decoder. A final partial scalar must
-- never consume a byte from the next instruction.
readText :: Int -> W.Read String
readText size = do
  remaining <- W.remainingBits
  W.checkRead (size <= quotInt remaining 8) "truncated type symbol"
  if size <= 4096
    then W.getUtf8 size
    else W.Read (\(W.Cursor bytes position end) -> do
      raw <- newByteArray size 0
      message <- copyByteArraySliceOrError (raw, 0) (bytes, quotInt position 8) size
      if eqString message ""
        then do
          text <- W.strictUtf8 size raw
          ioReturn (mapEither (\value -> (value, W.Cursor bytes (position + size * 8) end)) text)
        else ioReturn (Left message))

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
  Output _ final _ _ <- action (Output buf initial M.empty IM.empty)
  ioReturn final)

readPayload :: forall a. Budget -> ByteArray -> (Input -> W.Read (a, Input)) -> IO (Either String (a, Budget))
readPayload budget bytes action = do
  size <- lengthByteArray bytes
  case charge budget size (Roots 1) of
    Left message -> ioReturn (Left message)
    Right next -> W.runSection bytes 0 size (do
      (value, Input final _ _ _ _) <- action (Input next (Names M.empty IM.empty) IM.empty IS.empty 0)
      W.returnRead (value, final))

putWord :: Int -> Output -> IO Output
putWord value (Output buf budget names slots) = do
  demand (ensure (value >= 0 && value <= W.maxEdges W.defaultLimits) "declaration word")
  next <- demand (charge budget (W.varBytes value) (TypeNode 1))
  byteBufPutVarInt buf value
  ioReturn (Output buf next names slots)

getWord :: Input -> W.Read (Int, Input)
getWord (Input budget names slots ids height) = do
  -- A flat list of symbol references can have more edges than nodes.
  value <- W.getNat (W.maxEdges W.defaultLimits)
  next <- W.liftEither (charge budget 0 (TypeNode 1))
  W.returnRead (value, Input next names slots ids height)

putSymbol :: String -> Output -> IO Output
putSymbol = emitName Nothing

getSymbol :: Input -> W.Read (String, Input)
getSymbol (Input budget names slots ids height) = do
  (next, more, name) <- readName budget names
  W.returnRead (name, Input next more slots ids height)

outputDepth :: String -> Int -> Output -> IO ()
outputDepth message level (Output _ (Budget _ _ _ _ _ _ depth _ _) _ _) =
  demand (ensure (level <= depth) message)

inputDepth :: String -> Int -> Input -> W.Read ()
inputDepth message level (Input (Budget _ _ _ _ _ _ depth _ _) _ _ _ _) =
  W.checkRead (level <= depth) message

outputCount :: forall a. [a] -> Output -> IO Int
outputCount values (Output _ (Budget bytes _ _ _ _ edges _ work package) _ _) =
  demand (W.boundedLength (min (min bytes edges) (min work package)) values)

-- Signed integers and IEEE bit patterns use the same LE64 representation.
putFixed :: Int -> Output -> IO Output
putFixed n (Output buf budget names slots) = do
  next <- demand (charge budget 8 (TypeNode 1))
  putId buf n 0
  ioReturn (Output buf next names slots)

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
    Output buf budget names _ <- putFixed i next
    ioReturn (Output buf budget names (IM.insert i slot slots))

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
  Output target final more ids <- action (Output buf (at (depth - level) budget) names slots)
  ioReturn (Output target (at depth final) more ids)

recordHeight :: Int -> Input -> Input
recordHeight h (Input budget names slots ids old) = Input budget names slots ids (max old h)

getNested :: forall a. (Input -> W.Read (a, Input)) -> Input -> W.Read (a, Int, Input)
getNested action (Input budget names slots ids old) = do
  (value, Input final more table used h) <- action (Input budget names slots ids 0)
  W.returnRead (value, h, Input final more table used old)

-- A length-delimited typed payload owns fresh slots. The enclosing reader
-- already paid for all physical bytes. Lend exactly n to the nested decoder
-- and reclaim its exhausted byte column, retaining every logical charge.
putSection :: (Budget -> IO (Either String (ByteArray,Budget))) -> Output -> IO Output
putSection encodeOne (Output buf budget names slots) = do
  (bytes,after) <- encodeOne budget >>= demand
  n <- lengthByteArray bytes
  final <- demand (charge after (W.varBytes n) (TypeNode 1))
  byteBufPutVarInt buf n
  byteBufPutSlice buf bytes (0,n)
  ioReturn (Output buf final names slots)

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
