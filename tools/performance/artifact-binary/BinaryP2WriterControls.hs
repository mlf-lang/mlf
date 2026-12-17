{-# LANGUAGE OverloadedStrings #-}
-- Current binary publication, public readers and rejection of scalar files.
module BinaryP2WriterControls where
import Prelude
import Control.Exception (SomeException, displayException, try)
import Control.Monad (forM_, unless)
import Data.Bits
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.IORef
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Word (Word32)
import System.Directory (canonicalizePath, createDirectory, doesFileExist, doesPathExist)
import System.Environment (getArgs)
import System.FilePath ((</>))
import qualified Bootstrap.CrateArtifact as A
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactStructure as Structure
import qualified Bootstrap.Bitstream as Wire
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.Types as T
import qualified Bootstrap.Separate as S
import qualified MLF.Host.Base as H
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Checked as Checked
import qualified FingerprintReference as Reference

base :: H.String -> A.CrateInterface
base identity = A.CrateInterface identity [] ["Fixture"] [("Fixture",[])]
  [("Fixture",[])] [] [] [] [] [] "" "pending" [] Modules.emptyFrontendMetadata

declA, declB :: T.DataDecl
declA = T.DataDecl "Alpha" [] [T.ConstructorDecl "A" []]
declB = T.DataDecl "Beta" [] [T.ConstructorDecl "B" []]

unit :: H.String -> [T.DataDecl] -> [T.DataDecl] -> T.XTerm -> S.UnitObject
unit name header body term =
  let payload = if null body then term else T.XWithData body term
      iface = S.UnitInterface name [] [] header [] [] []
        (referenceDigest (Pretty.prettyTerm payload))
  in S.UnitObject iface payload

checkedUnit :: S.UnitObject
checkedUnit =
  let term = T.XStringTerm "checked: λ\x1f642\0\n"
      checked = case Checked.check term of
        T.Left message -> error (H.unpack message)
        T.Right value -> value
      iface = S.UnitInterface "Checked" [] [] [] [] [] []
        (referenceDigest (Pretty.prettyTerm term))
  in S.CheckedUnitObject iface checked

fragmentCases :: [(String,[S.UnitObject])]
fragmentCases =
  [ ("empty",[])
  , ("int",[unit "One" [] [] (T.XIntTerm 7)])
  , ("unicode",[unit "Unicode" [] [] (T.XStringTerm "ASCII λ 中文 \x1f642 e\x0301\0\n")])
  , ("shared-layout",[unit "One" [declA] [declA] (T.XIntTerm 1),
                       unit "Two" [declA] [declA] (T.XIntTerm 2)])
  , ("different-header-body",[unit "Different" [declA] [declB] (T.XIntTerm 3)])
  , ("header-only",[unit "Header" [declA] [] (T.XIntTerm 4)])
  , ("body-only",[unit "Body" [] [declB] (T.XIntTerm 5)])
  , ("checked",[checkedUnit])
  ]

referenceDigest :: H.String -> H.String
referenceDigest = H.literal . Reference.fingerprint . H.unpack

expectedObject iface fragments =
 A.CrateObject (A.withObjectFingerprint iface (referenceDigest (A.encodePooledPayload fragments))) fragments

check ref group label ok = do
 unless ok (fail ("binary P2 writer: " ++ label))
 modifyIORef' ref (Map.insertWith (+) group (1::Int))
right label result = case result of
 T.Left message -> fail (label ++ ": " ++ H.unpack message)
 T.Right value -> pure value
crc32 :: BS.ByteString -> Word32
crc32 bytes = complement (BS.foldl' step 0xffffffff bytes)
 where
 step crc byte = bits 8 (crc `xor` fromIntegral byte)
 bits 0 crc = crc
 bits n crc = bits (n-1) (if crc .&. 1 == 1 then (crc `shiftR` 1) `xor` 0xedb88320 else crc `shiftR` 1)
word raw offset = sum [toInteger (BS.index raw (offset+i)) `shiftL` (8*i) | i <- [0..3]]
width count = max 1 (go (count-1)) where go n = if n <= 0 then 0 else 1 + go (n `div` 2)
envelope schema raw = BS.length raw >= 80 && BS.take 8 raw == BC.pack "MLFBIN\r\n" &&
 word raw 8 == 1 && word raw 12 == 0 && word raw 16 == schema && word raw 20 == 80 &&
 word raw 24 == toInteger (BS.length raw) && word raw 32 == 80 &&
 word raw 44 == 80 + word raw 36 && word raw 60 == word raw 44 + word raw 48 &&
 word raw 24 == word raw 60 + word raw 64 && word raw 56 == 1 &&
 word raw 68 == width (word raw 40) && word raw 72 == width (word raw 28) &&
 word raw 64 == (word raw 56 * word raw 68 + 7) `div` 8 &&
 toInteger (crc32 (BS.take 76 raw <> BS.replicate 4 0 <> BS.drop 80 raw)) == word raw 76
frame ref label schema raw = check ref "independent-envelope" label (envelope schema raw)
graph schema path = do
 bytes <- Storage.readRaw (H.literal path) >>= right "read raw bytes"
 Wire.decodeGraph Wire.defaultLimits schema bytes >>= right "canonical production graph decode"
rawInterface ref path expected = do
 g <- graph 3 path
 roots <- case Wire.graphRoots g of [v] -> pure v; _ -> fail "interface roots"
 fields <- right "typed raw interface" (Structure.fromGraphCrateInterfaceFields g roots)
 iface <- right "interface fields" (A.fromBinaryInterfaceFields fields)
 check ref "raw-interface" path (H.utf8 (A.encodeInterface iface) == H.utf8 (A.encodeInterface expected))
rawObject ref path expected = do
 g <- graph 4 path
 root <- case Wire.graphRoots g of [v] -> pure v; _ -> fail "object roots"
 fields <- right "typed raw object" (Structure.fromGraphCrateObjectFields g root)
 object <- case fields of
  Structure.CrateObjectFields reserved metadata fragments -> do
   unless (not reserved) (fail "writer set a reserved crate object bit")
   iface <- right "raw metadata" (A.fromBinaryInterfaceFields metadata)
   pure (A.CrateObject iface fragments)
 check ref "raw-object" path (H.utf8 (A.encodeObject object) == H.utf8 (A.encodeObject expected))
publicRead ref prefix expected = do
 iface <- A.readInterface (H.literal (prefix ++ ".mlfci")) >>= right "public interface"
 check ref "public-interface" prefix (H.utf8 (A.encodeInterface iface) == H.utf8 (A.encodeInterface (A.objectInterface expected)))
 object <- A.readObject (H.literal (prefix ++ ".mlfco")) iface >>= right "public object"
 check ref "public-object" prefix (H.utf8 (A.encodeObject object) == H.utf8 (A.encodeObject expected))
write mode prefix object = if mode == (0::Int) then A.writeObject (H.literal prefix) object
 else A.writeObjectWithPayload (H.literal prefix) object (error "binary paired writer forced unused text payload")
reject ref label wanted result = check ref "corruption-rejection" label $ case result of
 T.Left message -> H.unpack message == wanted
 T.Right _ -> False
-- Raw scalar encodings still pin semantics, never the transport. A
-- current partner must not route a retired file through a text decoder.
rejectTextPairs ref root textPrefix expected = do
 let path = textPrefix ++ ".mlfci"
     body = textPrefix ++ ".mlfco"
     magic file = file ++ ": binary magic mismatch"
 A.readInterface (H.literal path) >>= reject ref "text metadata" (magic path)
 A.readObject (H.literal body) (A.objectInterface expected) >>= reject ref "text object" (magic body)
 forM_ [("text-text",True,True),("text-binary",True,False),("binary-text",False,True)] $
  \(variant,metaText,bodyText) -> do
   let prefix = root ++ "-" ++ variant
       copy suffix isText = BS.readFile ((if isText then textPrefix else root ++ "-0") ++ suffix)
                            >>= BS.writeFile (prefix ++ suffix)
       bad = prefix ++ (if metaText then ".mlfci" else ".mlfco")
   copy ".mlfci" metaText
   copy ".mlfco" bodyText
   -- The graph reader canonicalizes its input before reading either file.
   absolute <- canonicalizePath bad
   A.linkCheckedFile (H.literal (prefix ++ ".mlfci")) >>= reject ref variant (magic absolute)
expectFailure ref label reason action = do
 result <- try action :: IO (Either SomeException ())
 check ref "publication-failure" label $ case result of
  Left err -> reason `isInfixOf` displayException err
  Right _ -> False
-- A valid schema and checksum, but a retired built-in identity. Confirm
-- both immediate admission and a fresh disk read reach the ownership check.
staleIdentity ref directory = do
 let path = directory </> "stale-builtin8.mlfci"
     reason = "stale or forged builtin crate identity"
     stale = base "mlf:builtin-shared-haskell-v1:8"
 A.PublishedMetadata _ admitted <- A.publishMetadata (H.literal path) stale >>= right "publish stale metadata"
 BS.readFile path >>= frame ref "stale metadata" 3
 reject ref "stale metadata admission" reason admitted
 A.readInterface (H.literal path) >>= reject ref "stale metadata disk read" (path ++ ": " ++ reason)

-- The raw structural codec still represents the Boolean slot, but a set
-- bit is no longer a semantic object. Use the original empty inventory's
-- actual scalar checksum, not a broken metadata/body association.
retiredModes ref directory = do
 let iface = A.withObjectFingerprint (base "retired") (referenceDigest "")
     text = S.pack ["MLFCO-1", A.crateId iface, referenceDigest (A.encodeInterface iface), ""]
     raw = Structure.CrateObjectFields True (A.binaryInterfaceFields iface) []
     path = directory </> "retired-flag.mlfco"
 reject ref "retired text" "unsupported or malformed crate object (expected MLFCO-2)" (A.decodeObject iface text)
 bytes <- Storage.encode 4 [Structure.toCrateObjectFields raw] >>= right "encode retired raw flag"
 Storage.writeRaw (H.literal path) bytes >>= right "save retired raw flag"
 rejected <- A.readObject (H.literal path) iface
 reject ref "retired binary flag" (path ++ ": unsupported crate object mode") rejected

-- Also force the bounded envelope on a non-empty shared declaration pool.
-- Repair the CRC after each mode mutation to isolate the header check.
envelopeModes ref root object = do
 let path = root ++ "-envelope.mlfco"
     iface = A.objectInterface object
     replace raw at value = BS.take at raw <> value <> BS.drop (at+BS.length value) raw
     le32 n = BS.pack [fromIntegral (n `shiftR` i) | i <- [0,8,16,24]]
     checksum raw = crc32 (replace raw 60 (BS.replicate 4 0))
 bytes <- A.envelopeEncode A.crateEnvelopeLimits object >>= right "encode pooled envelope"
 Storage.writeRaw (H.literal path) bytes >>= right "save pooled envelope"
 raw <- BS.readFile path
 check ref "current-envelope" "header and checksum"
  (BS.take 8 raw == BC.pack "MLFCR2\r\n" && word raw 52 == 0 && word raw 60 == toInteger (checksum raw))
 decoded <- A.readObject (H.literal path) iface >>= right "read pooled envelope"
 check ref "current-envelope" "semantic round trip" (A.envelopeMarked decoded && H.utf8 (A.encodeObject decoded) == H.utf8 (A.encodeObject object))
 A.writeObject (H.literal (root ++ "-rewrite")) decoded
 rewrite <- BS.readFile (root ++ "-rewrite.mlfco")
 check ref "current-envelope" "byte round trip" (rewrite == raw)
 forM_ [1,2 :: Word32] $ \mode -> do
  let changed = replace raw 52 (le32 mode)
      output = root ++ "-retired-mode-" ++ show mode
  BS.writeFile output (replace changed 60 (le32 (checksum changed)))
  rejected <- A.readObject (H.literal output) iface
  reject ref ("retired envelope mode " ++ show mode) (output ++ ": unsupported crate envelope object mode") rejected

main = do
 args <- getArgs
 output <- case args of [path] -> pure path; _ -> fail "binary writer output argument"
 createDirectory output
 let directory = output </> "binary-public"
 createDirectory directory
 count <- newIORef Map.empty
 check count "crc-vector" "independent standard CRC vector" (crc32 (BC.pack "123456789") == 0xcbf43926)
 retiredModes count directory
 staleIdentity count directory
 let iface = base "write:λ\x1f642"
     independent = [unit "First" [declA] [declA] (T.XIntTerm 10),
                    unit "Second" [declB] [declB] (T.XIntTerm 20)]
     allCases = [(label, expectedObject iface fragments, A.makeObject iface fragments)
                | (label,fragments) <- fragmentCases ++ [("independent-layouts",independent)]]
     ordinary = ["empty","int","unicode","shared-layout","checked","independent-layouts"]
     mismatched = ["different-header-body","header-only","body-only"]
 forM_ (zip [0::Int ..] allCases) $ \(i,(label,expected,actual)) -> do
  let root = directory </> show i
      textPrefix = root ++ "-text"
  if label == "shared-layout" then envelopeModes count root actual else pure ()
  BS.writeFile (textPrefix ++ ".mlfco") (H.utf8 (A.encodeObject expected))
  BS.writeFile (textPrefix ++ ".mlfci") (H.utf8 (A.encodeInterface (A.objectInterface expected)))
  forM_ [0::Int,1] $ \mode -> do
   let prefix = root ++ "-" ++ show mode
   write mode prefix actual
   forM_ [(".mlfci",3),(".mlfco",4)] $ \(suffix,schema) -> do
    bytes <- BS.readFile (prefix ++ suffix)
    old <- BS.readFile (textPrefix ++ suffix)
    frame count (label ++ suffix) schema bytes
    check count "new-wire-not-legacy" (label ++ suffix) (bytes /= old)
   rawInterface count (prefix ++ ".mlfci") (A.objectInterface expected)
   rawObject count (prefix ++ ".mlfco") expected
  forM_ [".mlfci",".mlfco"] $ \suffix -> do
   first <- BS.readFile (root ++ "-0" ++ suffix)
   second <- BS.readFile (root ++ "-1" ++ suffix)
   check count "paired-byte-equality" label (first == second)
  if label `elem` ordinary
   then do
    forM_ [root ++ "-0",root ++ "-1"] $ \prefix -> publicRead count prefix expected
    rejectTextPairs count root textPrefix expected
   else do
    unless (label `elem` mismatched) (fail ("unclassified public object: " ++ label))
    -- Both writers emitted identical bytes. Read them through the public
    -- path before proving that only the linker rejects the inconsistent data.
    let prefix = root ++ "-0"
    publicRead count prefix expected
    linked <- A.linkCheckedFile (H.literal (prefix ++ ".mlfci"))
    reject count label "inference fragment datatype context mismatch" linked
 let expected = expectedObject iface []
     actual = A.makeObject iface []
     baseline = directory </> "0-0"
 forM_ [0::Int,1] $ \mode -> do
  let blocked = directory </> ("blocked-object-" ++ show mode)
  createDirectory (blocked ++ ".mlfco")
  expectFailure count "first write" "artifact destination is a directory"
   (write mode blocked (error "blocked first file forced object"))
  exists <- doesFileExist (blocked ++ ".mlfci")
  check count "first-write-no-interface" blocked (not exists)
  temporary <- doesPathExist (blocked ++ ".mlfco.new")
  check count "temporary-cleanup" blocked (not temporary)
  let second = directory </> ("blocked-interface-" ++ show mode)
  createDirectory (second ++ ".mlfci")
  expectFailure count "second write" "artifact destination is a directory" (write mode second actual)
  bytes <- BS.readFile (second ++ ".mlfco")
  frame count "complete first file after second failure" 4 bytes
  rawObject count (second ++ ".mlfco") expected
  temporary2 <- doesPathExist (second ++ ".mlfci.new")
  check count "temporary-cleanup" second (not temporary2)
  expectFailure count "NUL before object/payload demand" "file path contains NUL"
   (write mode (directory ++ "/bad\0path") (error "NUL path forced object"))
 input <- BS.readFile (baseline ++ ".mlfci")
 let mutate at value = BS.take at input <> BS.singleton value <> BS.drop (at+1) input
 forM_ [("version",mutate 8 2,"unsupported binary format version"),
        ("crc",mutate 76 (BS.index input 76 `xor` 1),"binary checksum mismatch")] $ \(label,bytes,reason) -> do
  let path = directory </> label
  BS.writeFile path bytes
  result <- A.readInterface (H.literal path)
  reject count label (path ++ ": " ++ reason) result
 schema <- A.readInterface (H.literal (baseline ++ ".mlfco"))
 reject count "schema" (baseline ++ ".mlfco: binary artifact schema mismatch") schema
 let wrongIface = A.withObjectFingerprint (A.objectInterface actual) "wrong-body-fingerprint"
     wrong = A.CrateObject wrongIface []
     wrongPrefix = directory </> "wrong-pair"
 A.writeObject (H.literal wrongPrefix) wrong
 paired <- A.readObject (H.literal (wrongPrefix ++ ".mlfco")) (A.objectInterface actual)
 reject count "metadata pairing" (wrongPrefix ++ ".mlfco: crate object metadata mismatch") paired
 body <- A.readObject (H.literal (wrongPrefix ++ ".mlfco")) wrongIface
 reject count "body fingerprint" (wrongPrefix ++ ".mlfco: crate object checksum mismatch") body
 observed <- readIORef count
 let expectedCounts = Map.fromList [("crc-vector",1),("independent-envelope",39),("raw-interface",18),
       ("raw-object",20),("new-wire-not-legacy",36),("paired-byte-equality",18),
       ("public-interface",15),("public-object",15),("corruption-rejection",44),("current-envelope",3),
       ("publication-failure",6),("first-write-no-interface",2),("temporary-cleanup",4)]
 unless (observed == expectedCounts) (fail ("binary writer control inventory: " ++ show observed))
 putStrLn "PASS actual binary P2 writers: 221 checks; 9 raw cases, 9 binary public-reader successes, 44 rejections, 6 publication failures; envelope/CRC and semantic round trips"
