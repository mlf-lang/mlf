-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.CguCache
  ( FrameField (..),
    frameWidth,
    encodeFrame,
    frameDigest,
    texts,
    Environment (..),
    Port (..),
    Local (..),
    Key,
    workProductKey,
    helperKey,
    keyDigest,
    keyTarget,
    sharedRoots,
    compatible,
    compatibleHelper,
    sharesHelpers,
    privateHelper,
    publicRoots,
    Symbol (..),
    Definition (..),
    Linkage (..),
    Emission (..),
    Receipt (..),
    describe,
    manifest,
    objectPath,
    lookupObject,
    publishObject,
    collect,
    requireIO,
    attempt,
    regular,
    readBytes,
    writeChecked,
    replace,
    withSlot,
    withStage,
  )
where

import qualified Bootstrap.Host as Host
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive
import qualified Package.CguPolicy as P
import qualified Package.OS as O
import qualified Package.RuntimeLibs as R

-- No textual concatenation, locale conversion or character-count lengths in
-- the WP protocol. Every nested vector is itself a length-delimited field.
data FrameField = Text String | Word Int | Flag Bool | Frame [FrameField]

texts :: [String] -> FrameField
texts values = Frame (L.map Text values)

requireIO :: Bool -> String -> IO ()
requireIO ok message = if ok then ioReturn () else ioError (userError (textToChars message))

attempt :: forall a. IO a -> IO (Either String a)
attempt action =
  catchIOError
    (ioBind action (\value -> ioReturn (Right value)))
    (\err -> ioReturn (Left (textFromChars (ioeGetErrorString err))))

checked :: forall a. (String, a) -> IO a
checked (err, value) = do
  requireIO (eqString err "") err
  ioReturn value

-- The byte buffer is append-only. Measure each field once and retain its
-- payload writer so parents can prefix it without walking the subtree again.
data FieldPlan = FieldPlan Int (Int -> IO ())

-- Reserve the count and each length before descending. The remaining
-- balance bounds both total bytes and vector lengths before allocating.
planFrame :: Int -> [FrameField] -> Either String FieldPlan
planFrame budget fields =
  let oversize = Left "oversize CGU frame"
      leaf n remaining write = if n < 0 || n > remaining then oversize else Right (FieldPlan n write)
      measure depth remaining field = case field of
        Text text -> leaf (stringUtf8Length text) remaining (\buf -> byteBufPutUtf8 buf text)
        Word n -> leaf 4 remaining (\buf -> putWord buf n)
        Flag bit -> leaf 1 remaining (\buf -> byteBufPutU8 buf (if bit then 1 else 0))
        Frame children ->
          if depth == 0
            then Left "CGU frame nesting exceeds 64"
            else
              if remaining < 4
                then oversize
                else vector (depth - 1) remaining (remaining - 4) 0 [] children
      vector depth limit remaining count acc pending = case pending of
        [] ->
          let size = limit - remaining
           in seq size (Right (FieldPlan size (putVector count acc)))
        child : rest ->
          if remaining < 4
            then oversize
            else case measure depth (remaining - 4) child of
              Left err -> Left err
              Right item@(FieldPlan n _) ->
                let next = remaining - 4 - n
                    count' = count + 1
                 in seq next (seq count' (vector depth limit next count' (item : acc) rest))
   in if budget < 4 || budget > 2147483647
        then oversize
        else measure 64 budget (Frame fields)

frameWidth :: Int -> [FrameField] -> Either String Int
frameWidth budget fields = L.mapEither (\(FieldPlan n _) -> n) (planFrame budget fields)

putWord :: Int -> Int -> IO ()
putWord buf n = do
  requireIO (n >= 0 && n <= 4294967295) "CGU frame integer out of range"
  byteBufPutU8 buf (unsignedShiftRInt n 24)
  byteBufPutU8 buf (andInt (unsignedShiftRInt n 16) 255)
  byteBufPutU8 buf (andInt (unsignedShiftRInt n 8) 255)
  byteBufPutU8 buf (andInt n 255)

putVector :: Int -> [FieldPlan] -> Int -> IO ()
putVector count reversed buf = do
  putWord buf count
  let write rest = case rest of
        [] -> ioReturn ()
        FieldPlan n payload : more -> do
          putWord buf n
          payload buf
          write more
  write (L.reverse reversed)

encodeFrame :: [FrameField] -> IO ByteArray
encodeFrame fields = case planFrame 2147483647 fields of
  Left err -> ioError (userError (textToChars err))
  Right (FieldPlan n payload) -> do
    buf <- newByteBufOrError 0 n >>= checked
    catchIOError
      (payload buf)
      ( \err -> do
          byteBufAbort buf
          ioError err
      )
    byteBufFinishOrError buf >>= checked

frameDigest :: [FrameField] -> IO String
frameDigest fields = encodeFrame fields >>= byteArrayDigest

-- S7 §2.2. The producer supplies canonical checked facts (including negative
-- lookups), never source paths, enumeration IDs or a package-wide hash.
-- Schema, producer image, checker, backend, triple, object format, layout,
-- endian, features, relocations, ordered flags, GC/stack-map policy.
data Environment = Environment String String String String String String String String [String] String [String] String P.HelperPolicy P.Mode

-- Full origin, symbol, alpha scheme, role, evidence, visibility, grant path,
-- nominal kinds, authorized family facts, wrapper hit/miss, call contract.
data Port = Port String String String String [String] String [String] [String] [String] String [String]

-- Owner, ordered SCCs, typed body digest, facts, parameter and export maps.
data Local = Local String [String] String [String] [(Int, Port)] [(Int, Port, [Int])]

portFields :: Port -> FrameField
portFields (Port origin symbol scheme role evidence visibility grants kinds families wrapper calls) =
  Frame [Text origin, Text symbol, Text scheme, Text role, texts evidence, Text visibility, texts grants, texts kinds, texts families, Text wrapper, texts calls]

portOrder :: Port -> Port -> Int
portOrder (Port a b c d e f g h i j k) (Port l m n o p q r s t u v) =
  L.compareList
    compareString
    [a, b, c, d, packStringFields e, f, packStringFields g, packStringFields h, packStringFields i, j, packStringFields k]
    [l, m, n, o, packStringFields p, q, packStringFields r, packStringFields s, packStringFields t, u, packStringFields v]

localFields :: Local -> FrameField
localFields (Local owner scc digest facts inputs outputs) =
  Frame
    [ Text owner,
      texts scc,
      Text digest,
      texts facts,
      Frame (L.map (\(i, port) -> Frame [Word i, portFields port]) inputs),
      Frame (L.map (\(i, port, path) -> Frame [Word i, portFields port, Frame (L.map Word path)]) outputs)
    ]

-- Keep an environment witness alongside the digest. All CGUs and glue
-- within one link plan must agree, even when their public signatures match.
data Key = WorkProductKey String String String String P.HelperPolicy | HelperKey String String String [String]

compatible :: Key -> Key -> Bool
compatible left right = case (left, right) of
  (WorkProductKey _ _ a _ _, WorkProductKey _ _ b _ _) -> eqString a b
  _ -> False

compatibleHelper :: Key -> Key -> Bool
compatibleHelper glue helpers = case (glue, helpers) of
  (WorkProductKey _ _ _ a P.SharedHelpers, HelperKey _ _ b _) -> eqString a b
  _ -> False

sharesHelpers :: Key -> Bool
sharesHelpers key = case key of
  WorkProductKey _ _ _ _ P.SharedHelpers -> True
  _ -> False

keyDigest :: Key -> String
keyDigest key = case key of
  WorkProductKey _ digest _ _ _ -> digest
  HelperKey _ digest _ _ -> digest

keyTarget :: Key -> String
keyTarget key = case key of
  WorkProductKey triple _ _ _ _ -> triple
  HelperKey triple _ _ _ -> triple

sharedRoots :: Key -> Maybe [String]
sharedRoots key = case key of
  WorkProductKey _ _ _ _ _ -> Nothing
  HelperKey _ _ _ roots -> Just roots

-- Compute exactly the same producer witness for glue and shared code.
-- No bucket, checked business body, helper roots or call mode enters it.
producer :: Environment -> IO (String, [FrameField], String)
producer (Environment schema image checker backend input format layout endian features reloc flags gc _ _) = do
  triple <- case Target.parseTriple input of
    Nothing -> ioError (userError (textToChars ("unsupported CGU target: " ++ input)))
    Just target -> do
      let expected = case Target.targetFormat target of
            Target.FormatELF -> "ELF"
            Target.FormatMachO -> "MachO"
            Target.FormatCOFF -> "COFF"
      requireIO (eqString format expected) "CGU object format mismatch"
      ioReturn (Target.targetTriple target)
  requireIO (R.validDigest image && L.all (\s -> stringLength s > 0) [schema, checker, backend, layout, endian, reloc, gc]) "invalid CGU producer"
  let fields = [Text schema, Text image, Text checker, Text backend, Text triple, Text format, Text layout, Text endian, texts features, Text reloc, texts flags, Text "v10", Text gc]
  witness <- frameDigest [Text "mlf.helper-producer/v1", Frame fields]
  ioReturn (triple, fields, witness)

workProductKey :: Environment -> String -> [Local] -> IO (Either String Key)
workProductKey environment@(Environment _ _ _ _ _ _ _ _ _ _ _ _ helpers mode) identity locals =
  attempt
    ( do
        (triple, fields, helperWitness) <- producer environment
        let validLocal (Local _ _ digest _ _ _) = R.validDigest digest
        requireIO (R.validDigest identity && L.all validLocal locals) "invalid CGU environment or identity"
        let env = Frame (L.append fields [Text (P.helperName helpers), Text (P.modeName mode), Text (P.adapterPolicy triple)])
            used (Local _ _ _ _ inputs _) = L.map L.snd inputs
            ports = Set.toList (Set.fromList portOrder (L.concatMap used locals))
        digest <- frameDigest [Text "mlf.wp/v1", env, Text identity, Frame (L.map localFields locals), Frame (L.map portFields ports)]
        witness <- frameDigest [env]
        ioReturn (WorkProductKey triple digest witness helperWitness helpers)
    )

privateHelper :: String -> Bool
privateHelper name = L.elem eqString name ["mlf.force.enter", "mlf.force.spine", "mlf.apply.2.multi", "mlf.apply.2.closure"]

publicRoots :: [String] -> Either String [String]
publicRoots roots =
  let invalid name = eqString name "" || Host.hasNul name 0 || privateHelper name
   in if L.any invalid roots
        then Left "private or invalid shared helper root"
        else Right (Set.toList (Set.fromList compareString roots))

-- Only call roots enter this union. Address roots stay local to the emitter.
helperKey :: Environment -> [[String]] -> IO (Either String Key)
helperKey environment@(Environment _ _ _ _ _ _ _ _ _ _ _ _ policy _) groups =
  case publicRoots (L.concat groups) of
    Left err -> ioReturn (Left err)
    Right [] -> ioReturn (Left "empty shared helper roots")
    Right roots ->
      attempt
        ( do
            case policy of
              P.LocalHelpers -> requireIO False "local helper policy"
              P.SharedHelpers -> ioReturn ()
            (triple, _, helperWitness) <- producer environment
            digest <- frameDigest [Text "mlf.helpers/v1", Text helperWitness, texts roots]
            ioReturn (HelperKey triple digest helperWitness roots)
        )

-- The full origin and exact LowIR parameter/result vectors travel with every
-- call, even if the linker itself only sees the undecorated symbol name.
data Symbol = Symbol String String [String] [String]

data Linkage = LocalCode | PublicCode

data Definition = Definition Linkage Symbol

-- Definitions, external calls, helper call/address roots, MSM1 counts,
-- verified entry, fallback/getter uses, dependencies, external data, tags.
-- Units record sorted provider IDs. Glue records actual ordered init calls.
data Emission = Emission [Definition] [Symbol] [String] [String] Int Int (Maybe String) [String] [String] [String] [(String, String)]

-- Obtain expected metadata and SHA from the current checked producer or a
-- trusted publication record, never by trusting the candidate's own manifest.
data Receipt = Receipt Key String String Int Emission

describe :: Key -> String -> Emission -> ByteArray -> IO Receipt
describe key certificate emission bytes = do
  n <- lengthByteArray bytes
  digest <- byteArrayDigest bytes
  ioReturn (Receipt key certificate digest n emission)

symbolField :: Symbol -> FrameField
symbolField (Symbol name origin args results) = Frame [Text name, Text origin, texts args, texts results]

definitionField :: Definition -> FrameField
definitionField (Definition linkage symbol) =
  let kind = case linkage of
        LocalCode -> "Local"
        PublicCode -> "Public"
   in Frame [Text kind, symbolField symbol]

manifest :: Receipt -> IO ByteArray
manifest (Receipt key certificate digest n (Emission defs calls roots addresses functions bytes entry fallback edges external tags)) = do
  requireIO (R.validDigest certificate && R.validDigest digest && n > 0) "invalid checked CGU receipt"
  let exposed (Definition linkage (Symbol name _ _ _)) = case linkage of
        LocalCode -> Nothing
        PublicCode -> Just name
      exports = L.mapMaybe exposed defs
  requireIO (L.not (L.any privateHelper exports)) "private helper cannot be public"
  case sharedRoots key of
    Nothing -> ioReturn ()
    Just names -> requireIO (L.eqList eqString names (L.sortBy compareString exports) && L.null roots && L.isNothing entry) "invalid shared helper receipt"
  let origin = case key of
        WorkProductKey _ _ _ _ _ -> Text "mlf.wp/v1"
        HelperKey _ _ _ names -> Frame [Text "mlf.helpers/v1", texts names]
  encodeFrame
    [ Text "mlf.object/v1",
      origin,
      Text (keyDigest key),
      Text certificate,
      Text digest,
      Word n,
      Frame (L.map definitionField defs),
      Frame (L.map symbolField calls),
      texts roots,
      texts addresses,
      Word functions,
      Word bytes,
      texts (L.maybeToList entry),
      texts fallback,
      texts edges,
      texts external,
      Frame (L.map (\(tag, owner) -> Frame [Text tag, Text owner]) tags),
      Text (keyTarget key),
      Text "MSM1",
      Text "v10"
    ]

-- One permanent lock per slot. No nested lock acquisition, including in GC.
-- The caller owns the canonical cache root and supplies protected inputs.
kind :: String -> IO String
kind path = do
  requireIO (O.absolute path && L.not (Host.hasNul path 0)) ("invalid CGU path: " ++ path)
  reply <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "path-kind", path])
  case reply of
    "0\0regular\0" -> ioReturn "regular"
    "0\0missing\0" -> ioReturn "missing"
    "0\0directory\0" -> ioReturn "directory"
    _ -> ioError (userError (textToChars ("unsafe CGU path: " ++ path)))

regular :: String -> IO Bool
regular path = do
  state <- kind path
  requireIO (L.not (eqString state "directory")) ("expected CGU file: " ++ path)
  ioReturn (eqString state "regular")

directory :: String -> IO ()
directory path = do
  state <- kind path
  if eqString state "missing"
    then do
      -- Before mkdir-p, reject a missing leaf below a symlinked parent.
      let parent = O.parent path
          leaf = O.base path
      requireIO (L.not (eqString parent path || L.elem eqString leaf ["", ".", ".."])) "invalid CGU directory"
      directory parent
      ok <- Host.mkdirNative [path]
      requireIO ok ("cannot create CGU directory: " ++ path)
    else ioReturn ()
  actual <- kind path
  requireIO (eqString actual "directory") ("expected CGU directory: " ++ path)
  canonical <- canonicalPath path
  requireIO (eqString (O.normalize canonical) path) ("noncanonical CGU directory: " ++ path)

apart :: String -> [String] -> IO ()
apart path inputs = case inputs of
  [] -> ioReturn ()
  peer : rest -> do
    requireIO (L.not (Host.hasNul peer 0 || eqString path peer)) ("CGU path collision: " ++ path)
    answer <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "same-file", path, peer])
    requireIO (eqString answer (Host.packProcessFields ["0", "0"])) ("CGU file collision: " ++ path)
    apart path rest

checkFiles :: [String] -> [String] -> IO ()
checkFiles inputs paths = case paths of
  [] -> ioReturn ()
  path : rest -> do
    _ <- regular path
    apart path (L.append rest inputs)
    checkFiles inputs rest

acquire :: String -> IO Int
acquire path = do
  exists <- regular path
  if exists
    then do
      (handle, size) <- openByteReaderOrError path 0 >>= checked
      closed <- closeByteHandleOrError handle
      requireIO (eqString closed "" && size == 0) "invalid CGU lock"
    else ioReturn ()
  reply <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "acquire-file-lock", path])
  let n = stringLength reply
      field = stringSlice reply 2 (n - 3)
  requireIO
    ( n
        > 3
        && n
        <= 22
        && O.starts "0\0" reply
        && stringCodeAt reply (n - 1)
        == 0
        && Separate.digitEnd field 0
        == n
        - 3
        && (n < 22 || compareString field "9223372036854775807" <= 0)
        && eqString (showInt (readInt field)) field
    )
    ("cannot acquire CGU lock: " ++ path)
  ioReturn (readInt field)

-- Closing any descriptor on a POSIX lock inode may release the lock.
-- Only stat/same-file may inspect the lock after acquisition.
finallyIO :: forall a. IO a -> IO () -> IO a
finallyIO action cleanup = do
  result <- attempt action
  closed <- attempt cleanup
  case (result, closed) of
    (Right value, Right ()) -> ioReturn value
    (Left primary, Left secondary) -> ioError (userError (textToChars (primary ++ "\n" ++ secondary)))
    (Left primary, _) -> ioError (userError (textToChars primary))
    (_, Left secondary) -> ioError (userError (textToChars secondary))

removeOwned :: String -> IO ()
removeOwned path = do
  reply <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "remove-tree", path])
  requireIO (eqString reply "0\0") ("cannot remove CGU file: " ++ path)

-- mkdtemp in the slot's filesystem gives each writer an unshared namespace.
withStage :: forall a. String -> (String -> IO a) -> IO a
withStage slot action = do
  let prefix = O.join slot ".stage-"
  reply <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "mkdtemp", prefix])
  requireIO (O.starts "0\0" reply && O.ends "\0" reply && stringLength reply > 3) "cannot stage CGU"
  let path = O.normalize (stringSlice reply 2 (stringLength reply - 3))
  requireIO (eqString (O.parent path) slot && stageName (O.base path)) "invalid CGU staging path"
  finallyIO (action path) (removeOwned path)

stageName :: String -> Bool
stageName name =
  stringLength name
    == 19
    && O.starts ".stage-" name
    && L.all (\i -> let c = stringCodeAt name i in (c >= 48 && c <= 57) || (c >= 97 && c <= 102)) (L.range 7 18)

-- A stage name alone is not a deletion capability. Only regular files
-- belonging to this kind of slot may be reclaimed. Check their inodes too.
recover :: String -> [String] -> [String] -> IO ()
recover slot allowed protected = do
  names <- O.entries slot
  let clean pending = case pending of
        [] -> ioReturn ()
        name : rest -> do
          let path = O.join slot name
          state <- kind path
          requireIO (eqString state "directory") ("invalid stale CGU stage: " ++ path)
          children <- O.entries path
          requireIO (L.all (\child -> L.elem eqString child allowed) children) ("unrecognized CGU staging contents: " ++ path)
          checkFiles protected (L.map (O.join path) children)
          removeOwned path
          clean rest
  clean (L.filter stageName names)

-- OS.entries in recover uses listDirectory. It has no error-returning
-- variant. Enumeration HostError is a fatal host boundary outside attempt,
-- so a later holder must still recover any abandoned stage under the lock.
withSlot :: forall a. String -> [String] -> [String] -> IO a -> IO (Either String a)
withSlot slot names inputs action =
  attempt
    ( do
        directory slot
        let lock = O.join slot ".lock"
            paths = lock : L.map (O.join slot) names
        checkFiles inputs paths
        handle <- acquire lock
        finallyIO
          ( do
              checkFiles inputs paths
              recover slot names (L.append paths inputs)
              action
          )
          (releaseFileLock handle)
    )

readBytes :: String -> IO ByteArray
readBytes path = do
  exists <- regular path
  requireIO exists ("missing CGU file: " ++ path)
  readByteFileOrError path 2147483647 >>= checked

writeChecked :: String -> ByteArray -> IO ()
writeChecked path bytes = do
  _ <- writeVerified path bytes
  ioReturn ()

writeVerified :: String -> ByteArray -> IO ByteArray
writeVerified path bytes = do
  status <- writeByteFileOrError path bytes
  requireIO (eqString status "") ("CGU write failed: " ++ status)
  copy <- readBytes path
  equal <- byteArrayEqual copy bytes
  requireIO equal ("CGU readback mismatch: " ++ path)
  ioReturn copy

replace :: String -> String -> IO ()
replace source destination = do
  status <- Host.renameNative source destination
  requireIO (eqString status "") ("CGU rename failed: " ++ destination)

slotPath :: String -> Key -> String
slotPath root key =
  let pool = case key of
        WorkProductKey _ _ _ _ _ -> "objects"
        HelperKey _ _ _ _ -> "helpers"
   in O.join (O.join (O.join root P.cacheDomain) pool) (keyDigest key)

objectName :: Key -> String
objectName key = case key of
  WorkProductKey _ _ _ _ _ -> "unit.o"
  HelperKey _ _ _ _ -> "mlf_helpers.o"

objectPath :: String -> Key -> String
objectPath root key = O.join (slotPath root key) (objectName key)

withObject :: forall a. String -> [String] -> Key -> IO a -> IO (Either String a)
withObject root inputs key action = do
  let slot = slotPath root key
  prepared <-
    attempt
      ( do
          directory root
          directory (O.join root P.cacheDomain)
          directory (O.parent slot)
      )
  case prepared of
    Left err -> ioReturn (Left err)
    Right () -> withSlot slot [objectName key, "manifest"] inputs action

matches :: Receipt -> ByteArray -> IO Bool
matches (Receipt _ _ digest expected _) bytes = do
  n <- lengthByteArray bytes
  actual <- byteArrayDigest bytes
  ioReturn (n == expected && eqString digest actual)

-- Exact comparison with a canonical encoding rejects extra, reordered and
-- truncated fields as well as stale signatures. No parser of untrusted data.
lookupObject :: String -> [String] -> Receipt -> IO (Either String (Maybe ByteArray))
lookupObject root inputs receipt@(Receipt key _ _ _ _) =
  withObject
    root
    inputs
    key
    ( do
        expected <- manifest receipt
        let record = O.join (slotPath root key) "manifest"
            path = objectPath root key
        committed <- regular record
        exists <- regular path
        if committed && exists
          then do
            actual <- readBytes record
            same <- byteArrayEqual expected actual
            if same
              then do
                bytes <- readBytes path
                ok <- matches receipt bytes
                ioReturn (if ok then Just bytes else Nothing)
              else ioReturn Nothing
          else ioReturn Nothing
    )

publishObject :: String -> [String] -> Receipt -> ByteArray -> IO (Either String ())
publishObject root inputs receipt@(Receipt key _ _ _ _) bytes =
  let slot = slotPath root key
   in withObject
        root
        inputs
        key
        ( withStage
            slot
            ( \stage -> do
                expected <- manifest receipt
                let path = O.join stage (objectName key)
                    record = O.join stage "manifest"
                copy <- writeVerified path bytes
                ok <- matches receipt copy
                requireIO ok "CGU object does not match checked receipt"
                writeChecked record expected
                replace path (objectPath root key)
                replace record (O.join slot "manifest")
            )
        )

-- The coordinator gives a candidate inventory and refreshes the active
-- leases *under* the same slot lock as publication. Invalidate first.
collect :: String -> [String] -> IO [Key] -> [Key] -> IO (Either String ())
collect root inputs active candidates =
  let sweep pending = case pending of
        [] -> ioReturn (Right ())
        key : more -> do
          result <-
            withObject
              root
              inputs
              key
              ( do
                  live <- active
                  if L.any (\other -> eqString (slotPath root other) (slotPath root key)) live
                    then ioReturn ()
                    else do
                      removeOwned (O.join (slotPath root key) "manifest")
                      removeOwned (objectPath root key)
              )
          case result of
            Left err -> ioReturn (Left err)
            Right () -> sweep more
   in sweep candidates
