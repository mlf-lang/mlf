{-# LANGUAGE OverloadedStrings #-}
-- Frozen schema-conformance fixture. Generated from the published contract,
-- not from target to/from implementations or observed successful outputs.
module Main where
import Prelude
import Control.Monad (unless, forM_, zipWithM_)
import Control.Exception (try, evaluate, bracket, SomeException, displayException)
import System.Mem.StableName (makeStableName, eqStableName)
import System.Environment (getArgs, getExecutablePath)
import System.Directory (doesPathExist, createDirectory, renameFile)
import qualified Bootstrap.ArtifactDeclarations as DC
import qualified Bootstrap.ArtifactTypes as AT
import qualified Bootstrap.Types as T
import qualified Bootstrap.Module as M
import qualified Bootstrap.Separate as U
import qualified Bootstrap.ArtifactStructure as A
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.CrateQuery as Q
import qualified Bootstrap.InferenceUnit as InferenceUnit
import qualified Bootstrap.SourceInference as Source
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.Data as D
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.CrateSession as Session
import qualified Bootstrap.CrateArtifact as CrateArtifact
import qualified Package.Distribution as Distribution
import qualified Package.Release as Release
import qualified Package.Json as Json
import qualified MLF.Primitive as P
import qualified MLF.Host.Base as B

need label value = unless value (error label)
expect label value = case value of T.Left e -> error (label ++ ": " ++ B.unpack e); T.Right v -> pure v
reject label value = case value of T.Left _ -> pure (); T.Right _ -> error ("accepted " ++ label)
same (W.VInt a) (W.VInt b) = a == b
same (W.VBits a) (W.VBits b) = a == b
same (W.VText a) (W.VText b) = a == b
same (W.VNode a xs) (W.VNode b ys) = a == b && length xs == length ys && and (zipWith same xs ys)
same _ _ = False
sameValues xs ys = length xs == length ys && and (zipWith same xs ys)
sampleString n = B.literal ("field-" ++ show n ++ "-α😀\NUL")
expectString n = W.VText (sampleString n)
sampleInt n = fromIntegral (negate (3*n+7)) :: P.Int
expectInt n = W.VInt (sampleInt n)
sampleDouble n = P.doubleFromBits (fromIntegral n)
expectDouble n = W.VBits (fromIntegral n)
sampleBool n = odd n
expectBool n = W.VNode (if odd n then 7 else 6) []
sampleList f n = [f (3*n+1), f (3*n+2), f (3*n+1)]
expectList f n = W.VNode 1 (sampleList f n)
sampleMaybe f n = if even n then T.Nothing else T.Just (f n)
expectMaybe f n = if even n then W.VNode 4 [] else W.VNode 5 [f n]
samplePrimitive _ = T.PByteArrayDigest
expectPrimitive _ = W.VNode 32 [W.VInt 131]
sampleInterfaceInstance n = T.SInstanceDecl [(sampleString n,T.Star)] [] (sampleString (n+1)) [T.STVar (sampleString (n+2))] [(sampleString (n+3),T.SIntLit (sampleInt n))]
expectInterfaceInstance n = W.VNode 173 [W.VNode 1 [W.VNode 2 [expectString n,W.VNode 10 []]],W.VNode 1 [],expectString (n+1),W.VNode 1 [W.VNode 100 [expectString (n+2)]],W.VNode 1 [expectString (n+3)]]
sampleRawUnitObject n = U.UnitObject (sampleUnitInterface n) (sampleXTerm (n+1))
expectRawUnitObject n = W.VNode 241 [expectUnitInterface n,expectXTerm (n+1)]

-- Changing a product's arity must reject both the retired six-field
-- wire and every truncation, even when adjacent fields have the same type.
frontendTruncations tag xs =
  if tag == 220 || tag == 228
    then W.VNode tag (take 6 xs) : [W.VNode tag (take i xs ++ drop (i + 1) xs) | i <- [0 .. length xs - 1]]
    else []

checkCase label encode decode value expected = do
  need (label ++ " exact published tag/ordered fields") (same (encode value) expected)
  restored <- expect (label ++ " decode explicit expected shape") (decode expected)
  need (label ++ " typed roundtrip") (same (encode restored) expected)
  reject (label ++ " wrong leaf kind") (decode (W.VBits 0))
  reject (label ++ " unknown tag") (decode (W.VNode 2147483647 []))
  case expected of
    W.VNode tag children -> do
      forM_ (frontendTruncations tag children) $ \bad -> reject (label ++ " short frontend shape") (decode bad)
      reject (label ++ " extra field") (decode (W.VNode tag (children ++ [W.VInt 0])))
      case children of
        [] -> pure ()
        _:rest -> do
          reject (label ++ " missing field") (decode (W.VNode tag rest))
          reject (label ++ " malformed recursive field") (decode (W.VNode tag (W.VNode 2147483647 []:rest)))
    _ -> pure ()
  pure expected

byteList a = do
  n <- P.lengthByteArray a
  mapM (P.readByteArray a) [0..n-1]
fromBytes xs = do
  array <- P.newByteArray (fromIntegral (length xs)) 0
  forM_ (zip [0..] xs) (\(i,x) -> P.writeByteArray array i x)
  pure array
saveBytes path bytes = do
  diagnostic <- P.writeByteFileOrError (B.literal path) bytes
  need ("raw binary write " ++ path ++ ": " ++ B.unpack diagnostic) (diagnostic == "")
wireCheck path roots = do
  bytes <- W.encode W.defaultLimits 7 roots >>= expect "wire encode all constructors"
  decoded <- W.decode W.defaultLimits 7 bytes >>= expect "wire decode all constructors"
  need "whole typed corpus preserves every root and order" (sameValues decoded roots)
  bytes2 <- W.encode W.defaultLimits 7 decoded >>= expect "deterministic reencode"
  a <- byteList bytes; b <- byteList bytes2
  need "deterministic byte-for-byte encoding" (a == b)
  saveBytes path bytes

sampleKind n = (T.Star )
expectKind n = W.VNode 10 []
sampleFlag n = (T.Flexible )
expectFlag n = W.VNode 12 []
sampleField n = (T.Parameter (sampleString ((n) * 7 + 1)))
expectField n = W.VNode 20 [expectString ((n) * 7 + 1)]
sampleConstructorDecl n = (T.ConstructorDecl (sampleString ((n) * 7 + 1)) (sampleList (\z -> sampleField (z)) ((n) * 7 + 2)))
expectConstructorDecl n = W.VNode 25 [expectString ((n) * 7 + 1), expectList (\z -> expectField (z)) ((n) * 7 + 2)]
sampleDataDecl n = (T.DataDecl (sampleString ((n) * 7 + 1)) (sampleList (\z -> sampleString (z)) ((n) * 7 + 2)) (sampleList (\z -> sampleConstructorDecl (z)) ((n) * 7 + 3)))
expectDataDecl n = W.VNode 26 [expectString ((n) * 7 + 1), expectList (\z -> expectString (z)) ((n) * 7 + 2), expectList (\z -> expectConstructorDecl (z)) ((n) * 7 + 3)]
sampleXTyVar n = (T.XTyVar (sampleInt ((n) * 7 + 1)))
expectXTyVar n = W.VNode 30 [expectInt ((n) * 7 + 1)]
sampleXName n = (T.XName (sampleInt ((n) * 7 + 1)) (sampleString ((n) * 7 + 2)))
expectXName n = W.VNode 31 [expectInt ((n) * 7 + 1), expectString ((n) * 7 + 2)]
sampleXType n = (T.XVar (sampleXTyVar ((n) * 7 + 1)))
expectXType n = W.VNode 40 [expectXTyVar ((n) * 7 + 1)]
sampleXComputation n = (T.XRefl )
expectXComputation n = W.VNode 50 []
sampleXTerm n = (T.XVarTerm (sampleXName ((n) * 7 + 1)))
expectXTerm n = W.VNode 70 [expectXName ((n) * 7 + 1)]
sampleXPattern n = (T.XConstructorPattern (sampleString ((n) * 7 + 1)) (sampleList (\z -> sampleMaybe (\z -> sampleXName (z)) (z)) ((n) * 7 + 2)))
expectXPattern n = W.VNode 90 [expectString ((n) * 7 + 1), expectList (\z -> expectMaybe (\z -> expectXName (z)) (z)) ((n) * 7 + 2)]
sampleXAlternative n = (T.XAlternative (sampleXPattern ((n) * 7 + 1)) (sampleXTerm ((n) * 7 + 2)))
expectXAlternative n = W.VNode 92 [expectXPattern ((n) * 7 + 1), expectXTerm ((n) * 7 + 2)]
sampleSType n = (T.STVar (sampleString ((n) * 7 + 1)))
expectSType n = W.VNode 100 [expectString ((n) * 7 + 1)]
sampleSAnnotation n = (T.SAnnotation (sampleList (\z -> sampleString (z)) ((n) * 7 + 1)) (sampleSType ((n) * 7 + 2)))
expectSAnnotation n = W.VNode 110 [expectList (\z -> expectString (z)) ((n) * 7 + 1), expectSType ((n) * 7 + 2)]
sampleRecursiveMode n = (T.InferRecursive )
expectRecursiveMode n = W.VNode 111 []
sampleSourceSpan n = (T.SourceSpan (sampleString ((n) * 7 + 1)) (sampleString ((n) * 7 + 2)) (sampleString ((n) * 7 + 3)) (sampleInt ((n) * 7 + 4)) (sampleInt ((n) * 7 + 5)) (sampleInt ((n) * 7 + 6)) (sampleInt ((n) * 7 + 7)))
expectSourceSpan n = W.VNode 113 [expectString ((n) * 7 + 1), expectString ((n) * 7 + 2), expectString ((n) * 7 + 3), expectInt ((n) * 7 + 4), expectInt ((n) * 7 + 5), expectInt ((n) * 7 + 6), expectInt ((n) * 7 + 7)]
sampleSourceString n = (T.ScalarString (sampleString ((n) * 7 + 1)))
expectSourceString n = W.VNode 114 [expectString ((n) * 7 + 1)]
sampleEvidenceRole n = (T.GivenEvidence )
expectEvidenceRole n = W.VNode 116 []
sampleSExpr n = (T.SVar (sampleString ((n) * 7 + 1)))
expectSExpr n = W.VNode 120 [expectString ((n) * 7 + 1)]
sampleSPattern n = (T.SConstructorPattern (sampleString ((n) * 7 + 1)) (sampleList (\z -> sampleMaybe (\z -> sampleString (z)) (z)) ((n) * 7 + 2)))
expectSPattern n = W.VNode 150 [expectString ((n) * 7 + 1), expectList (\z -> expectMaybe (\z -> expectString (z)) (z)) ((n) * 7 + 2)]
sampleSAlternative n = (T.SAlternative (sampleSPattern ((n) * 7 + 1)) (sampleSExpr ((n) * 7 + 2)))
expectSAlternative n = W.VNode 160 [expectSPattern ((n) * 7 + 1), expectSExpr ((n) * 7 + 2)]
sampleSStatement n = (T.SDoBind (sampleSPattern ((n) * 7 + 1)) (sampleSExpr ((n) * 7 + 2)))
expectSStatement n = W.VNode 161 [expectSPattern ((n) * 7 + 1), expectSExpr ((n) * 7 + 2)]
sampleSPredicate n = (T.SPredicate (sampleString ((n) * 7 + 1)) (sampleList (\z -> sampleSType (z)) ((n) * 7 + 2)))
expectSPredicate n = W.VNode 170 [expectString ((n) * 7 + 1), expectList (\z -> expectSType (z)) ((n) * 7 + 2)]
sampleSClassDecl n = (T.SClassDecl (sampleString ((n) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleKind ((z) * 5 + 2))) ((n) * 7 + 2)) (sampleList (\z -> sampleSPredicate (z)) ((n) * 7 + 3)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleSType ((z) * 5 + 2))) ((n) * 7 + 4)))
expectSClassDecl n = W.VNode 171 [expectString ((n) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectKind ((z) * 5 + 2)]) ((n) * 7 + 2), expectList (\z -> expectSPredicate (z)) ((n) * 7 + 3), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSType ((z) * 5 + 2)]) ((n) * 7 + 4)]
sampleSInstanceDecl n = (T.SInstanceDecl (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleKind ((z) * 5 + 2))) ((n) * 7 + 1)) (sampleList (\z -> sampleSPredicate (z)) ((n) * 7 + 2)) (sampleString ((n) * 7 + 3)) (sampleList (\z -> sampleSType (z)) ((n) * 7 + 4)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleSExpr ((z) * 5 + 2))) ((n) * 7 + 5)))
expectSInstanceDecl n = W.VNode 172 [expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectKind ((z) * 5 + 2)]) ((n) * 7 + 1), expectList (\z -> expectSPredicate (z)) ((n) * 7 + 2), expectString ((n) * 7 + 3), expectList (\z -> expectSType (z)) ((n) * 7 + 4), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSExpr ((z) * 5 + 2)]) ((n) * 7 + 5)]
sampleRole n = (M.Value )
expectRole n = W.VNode 180 []
sampleEntity n = (M.Entity (sampleString ((n) * 7 + 1)) (sampleString ((n) * 7 + 2)) (sampleRole ((n) * 7 + 3)))
expectEntity n = W.VNode 189 [expectString ((n) * 7 + 1), expectString ((n) * 7 + 2), expectRole ((n) * 7 + 3)]
sampleSourceSyntax n = (T.MlfHaskellV1 )
expectSourceSyntax n = W.VNode 216 []
sampleSelection n = (T.Everything )
expectSelection n = W.VNode 203 []
sampleExport n = (T.ExportValue (sampleString ((n) * 7 + 1)))
expectExport n = W.VNode 206 [expectString ((n) * 7 + 1)]
sampleMembers n = (T.Abstract )
expectMembers n = W.VNode 209 []
sampleImport n = (T.Import (sampleString ((n) * 7 + 1)) (sampleBool ((n) * 7 + 2)) (sampleMaybe (\z -> sampleString (z)) ((n) * 7 + 3)) (sampleSelection ((n) * 7 + 4)))
expectImport n = W.VNode 212 [expectString ((n) * 7 + 1), expectBool ((n) * 7 + 2), expectMaybe (\z -> expectString (z)) ((n) * 7 + 3), expectSelection ((n) * 7 + 4)]
sampleSourceModule n = (T.SourceModule (sampleString ((n) * 7 + 1)) (sampleMaybe (\z -> sampleString (z)) ((n) * 7 + 2)) (sampleMaybe (\z -> sampleList (\z -> sampleExport (z)) (z)) ((n) * 7 + 3)) (sampleList (\z -> sampleImport (z)) ((n) * 7 + 4)) (sampleList (\z -> sampleDataDecl (z)) ((n) * 7 + 5)) (sampleList (\z -> sampleSClassDecl (z)) ((n) * 7 + 6)) (sampleList (\z -> sampleSInstanceDecl (z)) ((n) * 7 + 7)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleMaybe (\z -> sampleSAnnotation (z)) ((z) * 5 + 2), sampleSExpr ((z) * 5 + 3))) ((n) * 7 + 8)) (sampleMaybe (\z -> sampleSExpr (z)) ((n) * 7 + 9)) (sampleSourceSyntax ((n) * 7 + 10)) (sampleSourceFrontendDecls ((n) * 7 + 11)))
expectSourceModule n = W.VNode 213 [expectString ((n) * 7 + 1), expectMaybe (\z -> expectString (z)) ((n) * 7 + 2), expectMaybe (\z -> expectList (\z -> expectExport (z)) (z)) ((n) * 7 + 3), expectList (\z -> expectImport (z)) ((n) * 7 + 4), expectList (\z -> expectDataDecl (z)) ((n) * 7 + 5), expectList (\z -> expectSClassDecl (z)) ((n) * 7 + 6), expectList (\z -> expectSInstanceDecl (z)) ((n) * 7 + 7), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectMaybe (\z -> expectSAnnotation (z)) ((z) * 5 + 2), expectSExpr ((z) * 5 + 3)]) ((n) * 7 + 8), expectMaybe (\z -> expectSExpr (z)) ((n) * 7 + 9), expectSourceSyntax ((n) * 7 + 10), expectSourceFrontendDecls ((n) * 7 + 11)]
sampleSProgram n = (T.SProgram (sampleList (\z -> sampleDataDecl (z)) ((n) * 7 + 1)) (sampleSExpr ((n) * 7 + 2)))
expectSProgram n = W.VNode 214 [expectList (\z -> expectDataDecl (z)) ((n) * 7 + 1), expectSExpr ((n) * 7 + 2)]
sampleUnitInterface n = (U.UnitInterface (sampleString ((n) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2))) ((n) * 7 + 2)) (sampleList (\z -> sampleEntity (z)) ((n) * 7 + 3)) (sampleList (\z -> sampleDataDecl (z)) ((n) * 7 + 4)) (sampleList (\z -> sampleSClassDecl (z)) ((n) * 7 + 5)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleInterfaceInstance ((z) * 5 + 2))) ((n) * 7 + 6)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleXType ((z) * 5 + 2))) ((n) * 7 + 7)) (sampleString ((n) * 7 + 8)))
expectUnitInterface n = W.VNode 240 [expectString ((n) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2)]) ((n) * 7 + 2), expectList (\z -> expectEntity (z)) ((n) * 7 + 3), expectList (\z -> expectDataDecl (z)) ((n) * 7 + 4), expectList (\z -> expectSClassDecl (z)) ((n) * 7 + 5), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectInterfaceInstance ((z) * 5 + 2)]) ((n) * 7 + 6), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectXType ((z) * 5 + 2)]) ((n) * 7 + 7), expectString ((n) * 7 + 8)]
sampleCrateInterfaceFields n = (A.CrateInterfaceFields (sampleString ((n) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2), sampleString ((z) * 5 + 3))) ((n) * 7 + 2)) (sampleList (\z -> sampleString (z)) ((n) * 7 + 3)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> sampleEntity (z)) ((z) * 5 + 2))) ((n) * 7 + 4)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> sampleString (z)) ((z) * 5 + 2))) ((n) * 7 + 5)) (sampleList (\z -> sampleDataDecl (z)) ((n) * 7 + 6)) (sampleList (\z -> sampleSClassDecl (z)) ((n) * 7 + 7)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleInterfaceInstance ((z) * 5 + 2))) ((n) * 7 + 8)) (sampleList (\z -> sampleDataDecl (z)) ((n) * 7 + 9)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleXType ((z) * 5 + 2))) ((n) * 7 + 10)) (sampleString ((n) * 7 + 11)) (sampleString ((n) * 7 + 12)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleBool ((z) * 5 + 2))) ((n) * 7 + 13)) (sampleFrontendMetadata ((n) * 7 + 14)))
expectCrateInterfaceFields n = W.VNode 242 [expectString ((n) * 7 + 1), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((n) * 7 + 2), expectList (\z -> expectString (z)) ((n) * 7 + 3), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> expectEntity (z)) ((z) * 5 + 2)]) ((n) * 7 + 4), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> expectString (z)) ((z) * 5 + 2)]) ((n) * 7 + 5), expectList (\z -> expectDataDecl (z)) ((n) * 7 + 6), expectList (\z -> expectSClassDecl (z)) ((n) * 7 + 7), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectInterfaceInstance ((z) * 5 + 2)]) ((n) * 7 + 8), expectList (\z -> expectDataDecl (z)) ((n) * 7 + 9), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectXType ((z) * 5 + 2)]) ((n) * 7 + 10), expectString ((n) * 7 + 11), expectString ((n) * 7 + 12), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectBool ((z) * 5 + 2)]) ((n) * 7 + 13), expectFrontendMetadata ((n) * 7 + 14)]
sampleCrateObjectFields n = (A.CrateObjectFields (sampleBool ((n) * 7 + 1)) (sampleCrateInterfaceFields ((n) * 7 + 2)) (sampleList (\z -> sampleRawUnitObject (z)) ((n) * 7 + 3)))
expectCrateObjectFields n = W.VNode 243 [expectBool ((n) * 7 + 1), expectCrateInterfaceFields ((n) * 7 + 2), expectList (\z -> expectRawUnitObject (z)) ((n) * 7 + 3)]
sampleFixity n = (T.InfixLeft (sampleInt ((n) * 7 + 1)))
expectFixity n = W.VNode 221 [expectInt ((n) * 7 + 1)]
sampleTypeSynonymDecl n = (T.TypeSynonymDecl (sampleString ((n) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleKind ((z) * 5 + 2))) ((n) * 7 + 2)) (sampleSType ((n) * 7 + 3)))
expectTypeSynonymDecl n = W.VNode 224 [expectString ((n) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectKind ((z) * 5 + 2)]) ((n) * 7 + 2), expectSType ((n) * 7 + 3)]
sampleSInfixItem n = (T.SInfixItem (sampleString ((n) * 7 + 1)) (sampleBool ((n) * 7 + 2)) (sampleMaybe (\z -> sampleSourceSpan (z)) ((n) * 7 + 3)))
expectSInfixItem n = W.VNode 225 [expectString ((n) * 7 + 1), expectBool ((n) * 7 + 2), expectMaybe (\z -> expectSourceSpan (z)) ((n) * 7 + 3)]
sampleFixityDecl n = (T.FixityDecl (sampleFixity ((n) * 7 + 1)) (sampleList (\z -> sampleString (z)) ((n) * 7 + 2)))
expectFixityDecl n = W.VNode 226 [expectFixity ((n) * 7 + 1), expectList (\z -> expectString (z)) ((n) * 7 + 2)]
sampleRecordFieldDecl n = (T.RecordFieldDecl (sampleString ((n) * 7 + 1)) (sampleString ((n) * 7 + 2)) (sampleList (\z -> sampleString (z)) ((n) * 7 + 3)))
expectRecordFieldDecl n = W.VNode 227 [expectString ((n) * 7 + 1), expectString ((n) * 7 + 2), expectList (\z -> expectString (z)) ((n) * 7 + 3)]
sampleSourceFrontendDecls n = (T.SourceFrontendDecls (sampleList (\z -> sampleFixityDecl (z)) ((n) * 7 + 1)) (sampleList (\z -> sampleTypeSynonymDecl (z)) ((n) * 7 + 2)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2))) ((n) * 7 + 3)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> sampleBool (z)) ((z) * 5 + 2))) ((n) * 7 + 4)) (sampleList (\z -> sampleRecordFieldDecl (z)) ((n) * 7 + 5)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2), sampleSExpr ((z) * 5 + 3))) ((n) * 7 + 6)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> (sampleList (\z -> sampleInt (z)) ((z) * 5 + 1), sampleList (\z -> sampleInt (z)) ((z) * 5 + 2))) ((z) * 5 + 2))) ((n) * 7 + 7)) (sampleBool ((n) * 7 + 8)))
expectSourceFrontendDecls n = W.VNode 228 [expectList (\z -> expectFixityDecl (z)) ((n) * 7 + 1), expectList (\z -> expectTypeSynonymDecl (z)) ((n) * 7 + 2), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2)]) ((n) * 7 + 3), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> expectBool (z)) ((z) * 5 + 2)]) ((n) * 7 + 4), expectList (\z -> expectRecordFieldDecl (z)) ((n) * 7 + 5), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectSExpr ((z) * 5 + 3)]) ((n) * 7 + 6), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> W.VNode 2 [expectList (\z -> expectInt (z)) ((z) * 5 + 1), expectList (\z -> expectInt (z)) ((z) * 5 + 2)]) ((z) * 5 + 2)]) ((n) * 7 + 7), expectBool ((n) * 7 + 8)]
sampleFrontendMetadata n = (M.FrontendMetadata (sampleList (\z -> (sampleEntity ((z) * 5 + 1), sampleFixity ((z) * 5 + 2))) ((n) * 7 + 1)) (sampleList (\z -> sampleTypeSynonymDecl (z)) ((n) * 7 + 2)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2), sampleString ((z) * 5 + 3))) ((n) * 7 + 3)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2), sampleList (\z -> sampleString (z)) ((z) * 5 + 3))) ((n) * 7 + 4)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2), sampleString ((z) * 5 + 3))) ((n) * 7 + 5)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> sampleBool (z)) ((z) * 5 + 2), sampleString ((z) * 5 + 3))) ((n) * 7 + 6)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> (sampleList (\z -> sampleInt (z)) ((z) * 5 + 1), sampleList (\z -> sampleInt (z)) ((z) * 5 + 2))) ((z) * 5 + 2))) ((n) * 7 + 7)))
expectFrontendMetadata n = W.VNode 220 [expectList (\z -> W.VNode 2 [expectEntity ((z) * 5 + 1), expectFixity ((z) * 5 + 2)]) ((n) * 7 + 1), expectList (\z -> expectTypeSynonymDecl (z)) ((n) * 7 + 2), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((n) * 7 + 3), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectList (\z -> expectString (z)) ((z) * 5 + 3)]) ((n) * 7 + 4), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((n) * 7 + 5), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectList (\z -> expectBool (z)) ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((n) * 7 + 6), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> W.VNode 2 [expectList (\z -> expectInt (z)) ((z) * 5 + 1), expectList (\z -> expectInt (z)) ((z) * 5 + 2)]) ((z) * 5 + 2)]) ((n) * 7 + 7)]

constructorTests = sequence [
  checkCase "Star" A.toKind A.fromKind (T.Star ) (W.VNode 10 []),
  checkCase "KArrow" A.toKind A.fromKind (T.KArrow (sampleKind ((2) * 7 + 1)) (sampleKind ((2) * 7 + 2))) (W.VNode 11 [expectKind ((2) * 7 + 1), expectKind ((2) * 7 + 2)]),
  checkCase "Flexible" A.toFlag A.fromFlag (T.Flexible ) (W.VNode 12 []),
  checkCase "Rigid" A.toFlag A.fromFlag (T.Rigid ) (W.VNode 13 []),
  checkCase "Parameter" A.toField A.fromField (T.Parameter (sampleString ((5) * 7 + 1))) (W.VNode 20 [expectString ((5) * 7 + 1)]),
  checkCase "Function" A.toField A.fromField (T.Function (sampleField ((6) * 7 + 1)) (sampleField ((6) * 7 + 2))) (W.VNode 21 [expectField ((6) * 7 + 1), expectField ((6) * 7 + 2)]),
  checkCase "Applied" A.toField A.fromField (T.Applied (sampleString ((7) * 7 + 1)) (sampleList (\z -> sampleField (z)) ((7) * 7 + 2))) (W.VNode 22 [expectString ((7) * 7 + 1), expectList (\z -> expectField (z)) ((7) * 7 + 2)]),
  checkCase "Application" A.toField A.fromField (T.Application (sampleField ((8) * 7 + 1)) (sampleField ((8) * 7 + 2))) (W.VNode 23 [expectField ((8) * 7 + 1), expectField ((8) * 7 + 2)]),
  checkCase "Quantified" A.toField A.fromField (T.Quantified (sampleString ((9) * 7 + 1)) (sampleKind ((9) * 7 + 2)) (sampleField ((9) * 7 + 3))) (W.VNode 24 [expectString ((9) * 7 + 1), expectKind ((9) * 7 + 2), expectField ((9) * 7 + 3)]),
  checkCase "ConstructorDecl" A.toConstructorDecl A.fromConstructorDecl (T.ConstructorDecl (sampleString ((10) * 7 + 1)) (sampleList (\z -> sampleField (z)) ((10) * 7 + 2))) (W.VNode 25 [expectString ((10) * 7 + 1), expectList (\z -> expectField (z)) ((10) * 7 + 2)]),
  checkCase "DataDecl" A.toDataDecl A.fromDataDecl (T.DataDecl (sampleString ((11) * 7 + 1)) (sampleList (\z -> sampleString (z)) ((11) * 7 + 2)) (sampleList (\z -> sampleConstructorDecl (z)) ((11) * 7 + 3))) (W.VNode 26 [expectString ((11) * 7 + 1), expectList (\z -> expectString (z)) ((11) * 7 + 2), expectList (\z -> expectConstructorDecl (z)) ((11) * 7 + 3)]),
  checkCase "DataDeclK" A.toDataDecl A.fromDataDecl (T.DataDeclK (sampleString ((12) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleKind ((z) * 5 + 2))) ((12) * 7 + 2)) (sampleList (\z -> sampleConstructorDecl (z)) ((12) * 7 + 3))) (W.VNode 27 [expectString ((12) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectKind ((z) * 5 + 2)]) ((12) * 7 + 2), expectList (\z -> expectConstructorDecl (z)) ((12) * 7 + 3)]),
  checkCase "XTyVar" A.toXTyVar A.fromXTyVar (T.XTyVar (sampleInt ((13) * 7 + 1))) (W.VNode 30 [expectInt ((13) * 7 + 1)]),
  checkCase "XName" A.toXName A.fromXName (T.XName (sampleInt ((14) * 7 + 1)) (sampleString ((14) * 7 + 2))) (W.VNode 31 [expectInt ((14) * 7 + 1), expectString ((14) * 7 + 2)]),
  checkCase "XVar" A.toXType A.fromXType (T.XVar (sampleXTyVar ((15) * 7 + 1))) (W.VNode 40 [expectXTyVar ((15) * 7 + 1)]),
  checkCase "XBot" A.toXType A.fromXType (T.XBot ) (W.VNode 41 []),
  checkCase "XBotKind" A.toXType A.fromXType (T.XBotKind (sampleKind ((17) * 7 + 1))) (W.VNode 42 [expectKind ((17) * 7 + 1)]),
  checkCase "XArrow" A.toXType A.fromXType (T.XArrow (sampleXType ((18) * 7 + 1)) (sampleXType ((18) * 7 + 2))) (W.VNode 43 [expectXType ((18) * 7 + 1), expectXType ((18) * 7 + 2)]),
  checkCase "XCon" A.toXType A.fromXType (T.XCon (sampleString ((19) * 7 + 1)) (sampleList (\z -> sampleXType (z)) ((19) * 7 + 2))) (W.VNode 44 [expectString ((19) * 7 + 1), expectList (\z -> expectXType (z)) ((19) * 7 + 2)]),
  checkCase "XApply" A.toXType A.fromXType (T.XApply (sampleXType ((20) * 7 + 1)) (sampleXType ((20) * 7 + 2))) (W.VNode 45 [expectXType ((20) * 7 + 1), expectXType ((20) * 7 + 2)]),
  checkCase "XForall" A.toXType A.fromXType (T.XForall (sampleXTyVar ((21) * 7 + 1)) (sampleXType ((21) * 7 + 2)) (sampleXType ((21) * 7 + 3))) (W.VNode 46 [expectXTyVar ((21) * 7 + 1), expectXType ((21) * 7 + 2), expectXType ((21) * 7 + 3)]),
  checkCase "XRefl" A.toXComputation A.fromXComputation (T.XRefl ) (W.VNode 50 []),
  checkCase "XBottom" A.toXComputation A.fromXComputation (T.XBottom (sampleXType ((23) * 7 + 1))) (W.VNode 51 [expectXType ((23) * 7 + 1)]),
  checkCase "XHyp" A.toXComputation A.fromXComputation (T.XHyp (sampleXTyVar ((24) * 7 + 1))) (W.VNode 52 [expectXTyVar ((24) * 7 + 1)]),
  checkCase "XInner" A.toXComputation A.fromXComputation (T.XInner (sampleXComputation ((25) * 7 + 1))) (W.VNode 53 [expectXComputation ((25) * 7 + 1)]),
  checkCase "XOuter" A.toXComputation A.fromXComputation (T.XOuter (sampleXTyVar ((26) * 7 + 1)) (sampleXComputation ((26) * 7 + 2))) (W.VNode 54 [expectXTyVar ((26) * 7 + 1), expectXComputation ((26) * 7 + 2)]),
  checkCase "XElim" A.toXComputation A.fromXComputation (T.XElim ) (W.VNode 55 []),
  checkCase "XIntro" A.toXComputation A.fromXComputation (T.XIntro (sampleXTyVar ((28) * 7 + 1))) (W.VNode 56 [expectXTyVar ((28) * 7 + 1)]),
  checkCase "XIntroKind" A.toXComputation A.fromXComputation (T.XIntroKind (sampleXTyVar ((29) * 7 + 1)) (sampleKind ((29) * 7 + 2))) (W.VNode 57 [expectXTyVar ((29) * 7 + 1), expectKind ((29) * 7 + 2)]),
  checkCase "XThen" A.toXComputation A.fromXComputation (T.XThen (sampleXComputation ((30) * 7 + 1)) (sampleXComputation ((30) * 7 + 2))) (W.VNode 58 [expectXComputation ((30) * 7 + 1), expectXComputation ((30) * 7 + 2)]),
  checkCase "XVarTerm" A.toXTerm A.fromXTerm (T.XVarTerm (sampleXName ((31) * 7 + 1))) (W.VNode 70 [expectXName ((31) * 7 + 1)]),
  checkCase "XAbs" A.toXTerm A.fromXTerm (T.XAbs (sampleXName ((32) * 7 + 1)) (sampleXType ((32) * 7 + 2)) (sampleXTerm ((32) * 7 + 3))) (W.VNode 71 [expectXName ((32) * 7 + 1), expectXType ((32) * 7 + 2), expectXTerm ((32) * 7 + 3)]),
  checkCase "XApp" A.toXTerm A.fromXTerm (T.XApp (sampleXTerm ((33) * 7 + 1)) (sampleXTerm ((33) * 7 + 2))) (W.VNode 72 [expectXTerm ((33) * 7 + 1), expectXTerm ((33) * 7 + 2)]),
  checkCase "XTypeAbs" A.toXTerm A.fromXTerm (T.XTypeAbs (sampleXTyVar ((34) * 7 + 1)) (sampleXType ((34) * 7 + 2)) (sampleXTerm ((34) * 7 + 3))) (W.VNode 73 [expectXTyVar ((34) * 7 + 1), expectXType ((34) * 7 + 2), expectXTerm ((34) * 7 + 3)]),
  checkCase "XTypeApp" A.toXTerm A.fromXTerm (T.XTypeApp (sampleXTerm ((35) * 7 + 1)) (sampleXComputation ((35) * 7 + 2))) (W.VNode 74 [expectXTerm ((35) * 7 + 1), expectXComputation ((35) * 7 + 2)]),
  checkCase "XLet" A.toXTerm A.fromXTerm (T.XLet (sampleXName ((36) * 7 + 1)) (sampleXTerm ((36) * 7 + 2)) (sampleXTerm ((36) * 7 + 3))) (W.VNode 75 [expectXName ((36) * 7 + 1), expectXTerm ((36) * 7 + 2), expectXTerm ((36) * 7 + 3)]),
  checkCase "XLetRec" A.toXTerm A.fromXTerm (T.XLetRec (sampleList (\z -> (sampleXName ((z) * 5 + 1), sampleXType ((z) * 5 + 2), sampleXTerm ((z) * 5 + 3))) ((37) * 7 + 1)) (sampleXTerm ((37) * 7 + 2))) (W.VNode 76 [expectList (\z -> W.VNode 3 [expectXName ((z) * 5 + 1), expectXType ((z) * 5 + 2), expectXTerm ((z) * 5 + 3)]) ((37) * 7 + 1), expectXTerm ((37) * 7 + 2)]),
  checkCase "XIntTerm" A.toXTerm A.fromXTerm (T.XIntTerm (sampleInt ((38) * 7 + 1))) (W.VNode 77 [expectInt ((38) * 7 + 1)]),
  checkCase "XDoubleTerm" A.toXTerm A.fromXTerm (T.XDoubleTerm (sampleDouble ((39) * 7 + 1))) (W.VNode 78 [expectDouble ((39) * 7 + 1)]),
  checkCase "XBoolTerm" A.toXTerm A.fromXTerm (T.XBoolTerm (sampleBool ((40) * 7 + 1))) (W.VNode 79 [expectBool ((40) * 7 + 1)]),
  checkCase "XStringTerm" A.toXTerm A.fromXTerm (T.XStringTerm (sampleString ((41) * 7 + 1))) (W.VNode 80 [expectString ((41) * 7 + 1)]),
  checkCase "XPrimitive" A.toXTerm A.fromXTerm (T.XPrimitive (samplePrimitive ((42) * 7 + 1)) (sampleList (\z -> sampleXType (z)) ((42) * 7 + 2))) (W.VNode 81 [expectPrimitive ((42) * 7 + 1), expectList (\z -> expectXType (z)) ((42) * 7 + 2)]),
  checkCase "XConstructor" A.toXTerm A.fromXTerm (T.XConstructor (sampleString ((43) * 7 + 1)) (sampleList (\z -> sampleXType (z)) ((43) * 7 + 2))) (W.VNode 82 [expectString ((43) * 7 + 1), expectList (\z -> expectXType (z)) ((43) * 7 + 2)]),
  checkCase "XCase" A.toXTerm A.fromXTerm (T.XCase (sampleXTerm ((44) * 7 + 1)) (sampleXType ((44) * 7 + 2)) (sampleList (\z -> sampleXAlternative (z)) ((44) * 7 + 3))) (W.VNode 83 [expectXTerm ((44) * 7 + 1), expectXType ((44) * 7 + 2), expectList (\z -> expectXAlternative (z)) ((44) * 7 + 3)]),
  checkCase "XWithData" A.toXTerm A.fromXTerm (T.XWithData (sampleList (\z -> sampleDataDecl (z)) ((45) * 7 + 1)) (sampleXTerm ((45) * 7 + 2))) (W.VNode 84 [expectList (\z -> expectDataDecl (z)) ((45) * 7 + 1), expectXTerm ((45) * 7 + 2)]),
  checkCase "XConstructorPattern" A.toXPattern A.fromXPattern (T.XConstructorPattern (sampleString ((46) * 7 + 1)) (sampleList (\z -> sampleMaybe (\z -> sampleXName (z)) (z)) ((46) * 7 + 2))) (W.VNode 90 [expectString ((46) * 7 + 1), expectList (\z -> expectMaybe (\z -> expectXName (z)) (z)) ((46) * 7 + 2)]),
  checkCase "XDefaultPattern" A.toXPattern A.fromXPattern (T.XDefaultPattern (sampleMaybe (\z -> sampleXName (z)) ((47) * 7 + 1))) (W.VNode 91 [expectMaybe (\z -> expectXName (z)) ((47) * 7 + 1)]),
  checkCase "XAlternative" A.toXAlternative A.fromXAlternative (T.XAlternative (sampleXPattern ((48) * 7 + 1)) (sampleXTerm ((48) * 7 + 2))) (W.VNode 92 [expectXPattern ((48) * 7 + 1), expectXTerm ((48) * 7 + 2)]),
  checkCase "STVar" A.toSType A.fromSType (T.STVar (sampleString ((49) * 7 + 1))) (W.VNode 100 [expectString ((49) * 7 + 1)]),
  checkCase "SBottom" A.toSType A.fromSType (T.SBottom ) (W.VNode 101 []),
  checkCase "SBottomKind" A.toSType A.fromSType (T.SBottomKind (sampleKind ((51) * 7 + 1))) (W.VNode 102 [expectKind ((51) * 7 + 1)]),
  checkCase "SArrow" A.toSType A.fromSType (T.SArrow (sampleSType ((52) * 7 + 1)) (sampleSType ((52) * 7 + 2))) (W.VNode 103 [expectSType ((52) * 7 + 1), expectSType ((52) * 7 + 2)]),
  checkCase "SCon" A.toSType A.fromSType (T.SCon (sampleString ((53) * 7 + 1)) (sampleList (\z -> sampleSType (z)) ((53) * 7 + 2))) (W.VNode 104 [expectString ((53) * 7 + 1), expectList (\z -> expectSType (z)) ((53) * 7 + 2)]),
  checkCase "STypeApp" A.toSType A.fromSType (T.STypeApp (sampleSType ((54) * 7 + 1)) (sampleSType ((54) * 7 + 2))) (W.VNode 105 [expectSType ((54) * 7 + 1), expectSType ((54) * 7 + 2)]),
  checkCase "SForall" A.toSType A.fromSType (T.SForall (sampleFlag ((55) * 7 + 1)) (sampleString ((55) * 7 + 2)) (sampleSType ((55) * 7 + 3)) (sampleSType ((55) * 7 + 4))) (W.VNode 106 [expectFlag ((55) * 7 + 1), expectString ((55) * 7 + 2), expectSType ((55) * 7 + 3), expectSType ((55) * 7 + 4)]),
  checkCase "SQualified" A.toSType A.fromSType (T.SQualified (sampleList (\z -> sampleSPredicate (z)) ((56) * 7 + 1)) (sampleSType ((56) * 7 + 2))) (W.VNode 107 [expectList (\z -> expectSPredicate (z)) ((56) * 7 + 1), expectSType ((56) * 7 + 2)]),
  checkCase "SAnnotation" A.toSAnnotation A.fromSAnnotation (T.SAnnotation (sampleList (\z -> sampleString (z)) ((57) * 7 + 1)) (sampleSType ((57) * 7 + 2))) (W.VNode 110 [expectList (\z -> expectString (z)) ((57) * 7 + 1), expectSType ((57) * 7 + 2)]),
  checkCase "InferRecursive" A.toRecursiveMode A.fromRecursiveMode (T.InferRecursive ) (W.VNode 111 []),
  checkCase "CheckRecursive" A.toRecursiveMode A.fromRecursiveMode (T.CheckRecursive (sampleSAnnotation ((59) * 7 + 1))) (W.VNode 112 [expectSAnnotation ((59) * 7 + 1)]),
  checkCase "SourceSpan" A.toSourceSpan A.fromSourceSpan (T.SourceSpan (sampleString ((60) * 7 + 1)) (sampleString ((60) * 7 + 2)) (sampleString ((60) * 7 + 3)) (sampleInt ((60) * 7 + 4)) (sampleInt ((60) * 7 + 5)) (sampleInt ((60) * 7 + 6)) (sampleInt ((60) * 7 + 7))) (W.VNode 113 [expectString ((60) * 7 + 1), expectString ((60) * 7 + 2), expectString ((60) * 7 + 3), expectInt ((60) * 7 + 4), expectInt ((60) * 7 + 5), expectInt ((60) * 7 + 6), expectInt ((60) * 7 + 7)]),
  checkCase "ScalarString" A.toSourceString A.fromSourceString (T.ScalarString (sampleString ((61) * 7 + 1))) (W.VNode 114 [expectString ((61) * 7 + 1)]),
  checkCase "CharString" A.toSourceString A.fromSourceString (T.CharString (sampleList (\z -> sampleInt (z)) ((62) * 7 + 1))) (W.VNode 115 [expectList (\z -> expectInt (z)) ((62) * 7 + 1)]),
  checkCase "GivenEvidence" A.toEvidenceRole A.fromEvidenceRole (T.GivenEvidence ) (W.VNode 116 []),
  checkCase "SuperclassEvidence" A.toEvidenceRole A.fromEvidenceRole (T.SuperclassEvidence ) (W.VNode 117 []),
  checkCase "InstanceEvidence" A.toEvidenceRole A.fromEvidenceRole (T.InstanceEvidence ) (W.VNode 118 []),
  checkCase "SVar" A.toSExpr A.fromSExpr (T.SVar (sampleString ((66) * 7 + 1))) (W.VNode 120 [expectString ((66) * 7 + 1)]),
  checkCase "SConstructor" A.toSExpr A.fromSExpr (T.SConstructor (sampleString ((67) * 7 + 1))) (W.VNode 121 [expectString ((67) * 7 + 1)]),
  checkCase "SLam" A.toSExpr A.fromSExpr (T.SLam (sampleString ((68) * 7 + 1)) (sampleMaybe (\z -> sampleSAnnotation (z)) ((68) * 7 + 2)) (sampleSExpr ((68) * 7 + 3))) (W.VNode 122 [expectString ((68) * 7 + 1), expectMaybe (\z -> expectSAnnotation (z)) ((68) * 7 + 2), expectSExpr ((68) * 7 + 3)]),
  checkCase "SApp" A.toSExpr A.fromSExpr (T.SApp (sampleSExpr ((69) * 7 + 1)) (sampleSExpr ((69) * 7 + 2))) (W.VNode 123 [expectSExpr ((69) * 7 + 1), expectSExpr ((69) * 7 + 2)]),
  checkCase "SLet" A.toSExpr A.fromSExpr (T.SLet (sampleString ((70) * 7 + 1)) (sampleSExpr ((70) * 7 + 2)) (sampleSExpr ((70) * 7 + 3))) (W.VNode 124 [expectString ((70) * 7 + 1), expectSExpr ((70) * 7 + 2), expectSExpr ((70) * 7 + 3)]),
  checkCase "SAnn" A.toSExpr A.fromSExpr (T.SAnn (sampleSExpr ((71) * 7 + 1)) (sampleSAnnotation ((71) * 7 + 2))) (W.VNode 125 [expectSExpr ((71) * 7 + 1), expectSAnnotation ((71) * 7 + 2)]),
  checkCase "SSignature" A.toSExpr A.fromSExpr (T.SSignature (sampleSExpr ((72) * 7 + 1)) (sampleSAnnotation ((72) * 7 + 2))) (W.VNode 126 [expectSExpr ((72) * 7 + 1), expectSAnnotation ((72) * 7 + 2)]),
  checkCase "SIntLit" A.toSExpr A.fromSExpr (T.SIntLit (sampleInt ((73) * 7 + 1))) (W.VNode 127 [expectInt ((73) * 7 + 1)]),
  checkCase "SDoubleLit" A.toSExpr A.fromSExpr (T.SDoubleLit (sampleDouble ((74) * 7 + 1))) (W.VNode 128 [expectDouble ((74) * 7 + 1)]),
  checkCase "SBoolLit" A.toSExpr A.fromSExpr (T.SBoolLit (sampleBool ((75) * 7 + 1))) (W.VNode 129 [expectBool ((75) * 7 + 1)]),
  checkCase "SStringLit" A.toSExpr A.fromSExpr (T.SStringLit (sampleString ((76) * 7 + 1))) (W.VNode 130 [expectString ((76) * 7 + 1)]),
  checkCase "SPrimitive" A.toSExpr A.fromSExpr (T.SPrimitive (samplePrimitive ((77) * 7 + 1))) (W.VNode 131 [expectPrimitive ((77) * 7 + 1)]),
  checkCase "SCase" A.toSExpr A.fromSExpr (T.SCase (sampleSExpr ((78) * 7 + 1)) (sampleList (\z -> sampleSAlternative (z)) ((78) * 7 + 2))) (W.VNode 132 [expectSExpr ((78) * 7 + 1), expectList (\z -> expectSAlternative (z)) ((78) * 7 + 2)]),
  checkCase "SDo" A.toSExpr A.fromSExpr (T.SDo (sampleList (\z -> sampleSStatement (z)) ((79) * 7 + 1)) (sampleSExpr ((79) * 7 + 2))) (W.VNode 133 [expectList (\z -> expectSStatement (z)) ((79) * 7 + 1), expectSExpr ((79) * 7 + 2)]),
  checkCase "SEquations" A.toSExpr A.fromSExpr (T.SEquations (sampleList (\z -> (sampleList (\z -> sampleSPattern (z)) ((z) * 5 + 1), sampleSExpr ((z) * 5 + 2))) ((80) * 7 + 1))) (W.VNode 134 [expectList (\z -> W.VNode 2 [expectList (\z -> expectSPattern (z)) ((z) * 5 + 1), expectSExpr ((z) * 5 + 2)]) ((80) * 7 + 1)]),
  checkCase "SLetRec" A.toSExpr A.fromSExpr (T.SLetRec (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleRecursiveMode ((z) * 5 + 2), sampleSExpr ((z) * 5 + 3))) ((81) * 7 + 1)) (sampleSExpr ((81) * 7 + 2))) (W.VNode 135 [expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectRecursiveMode ((z) * 5 + 2), expectSExpr ((z) * 5 + 3)]) ((81) * 7 + 1), expectSExpr ((81) * 7 + 2)]),
  checkCase "SWanted" A.toSExpr A.fromSExpr (T.SWanted (sampleString ((82) * 7 + 1)) (sampleList (\z -> (sampleEvidenceRole ((z) * 5 + 1), sampleString ((z) * 5 + 2))) ((82) * 7 + 2))) (W.VNode 136 [expectString ((82) * 7 + 1), expectList (\z -> W.VNode 2 [expectEvidenceRole ((z) * 5 + 1), expectString ((z) * 5 + 2)]) ((82) * 7 + 2)]),
  checkCase "SChecked" A.toSExpr A.fromSExpr (T.SChecked (sampleSType ((83) * 7 + 1)) (sampleSExpr ((83) * 7 + 2))) (W.VNode 137 [expectSType ((83) * 7 + 1), expectSExpr ((83) * 7 + 2)]),
  checkCase "SSourceDefinition" A.toSExpr A.fromSExpr (T.SSourceDefinition (sampleSExpr ((84) * 7 + 1))) (W.VNode 138 [expectSExpr ((84) * 7 + 1)]),
  checkCase "SCallSite" A.toSExpr A.fromSExpr (T.SCallSite (sampleString ((85) * 7 + 1)) (sampleSourceSpan ((85) * 7 + 2)) (sampleSExpr ((85) * 7 + 3))) (W.VNode 139 [expectString ((85) * 7 + 1), expectSourceSpan ((85) * 7 + 2), expectSExpr ((85) * 7 + 3)]),
  checkCase "SSharedBind" A.toSExpr A.fromSExpr (T.SSharedBind (sampleSPattern ((86) * 7 + 1)) (sampleSExpr ((86) * 7 + 2)) (sampleSExpr ((86) * 7 + 3)) (sampleSExpr ((86) * 7 + 4)) (sampleSExpr ((86) * 7 + 5))) (W.VNode 140 [expectSPattern ((86) * 7 + 1), expectSExpr ((86) * 7 + 2), expectSExpr ((86) * 7 + 3), expectSExpr ((86) * 7 + 4), expectSExpr ((86) * 7 + 5)]),
  checkCase "SConstructorPattern" A.toSPattern A.fromSPattern (T.SConstructorPattern (sampleString ((87) * 7 + 1)) (sampleList (\z -> sampleMaybe (\z -> sampleString (z)) (z)) ((87) * 7 + 2))) (W.VNode 150 [expectString ((87) * 7 + 1), expectList (\z -> expectMaybe (\z -> expectString (z)) (z)) ((87) * 7 + 2)]),
  checkCase "SDefaultPattern" A.toSPattern A.fromSPattern (T.SDefaultPattern (sampleMaybe (\z -> sampleString (z)) ((88) * 7 + 1))) (W.VNode 151 [expectMaybe (\z -> expectString (z)) ((88) * 7 + 1)]),
  checkCase "SNestedPattern" A.toSPattern A.fromSPattern (T.SNestedPattern (sampleString ((89) * 7 + 1)) (sampleList (\z -> sampleSPattern (z)) ((89) * 7 + 2))) (W.VNode 152 [expectString ((89) * 7 + 1), expectList (\z -> expectSPattern (z)) ((89) * 7 + 2)]),
  checkCase "SAnnotatedPattern" A.toSPattern A.fromSPattern (T.SAnnotatedPattern (sampleString ((90) * 7 + 1)) (sampleSAnnotation ((90) * 7 + 2))) (W.VNode 153 [expectString ((90) * 7 + 1), expectSAnnotation ((90) * 7 + 2)]),
  checkCase "SIntPattern" A.toSPattern A.fromSPattern (T.SIntPattern (sampleInt ((91) * 7 + 1))) (W.VNode 154 [expectInt ((91) * 7 + 1)]),
  checkCase "SStringPattern" A.toSPattern A.fromSPattern (T.SStringPattern (sampleString ((92) * 7 + 1))) (W.VNode 155 [expectString ((92) * 7 + 1)]),
  checkCase "SOverloadedStringPattern" A.toSPattern A.fromSPattern (T.SOverloadedStringPattern (sampleSourceString ((93) * 7 + 1)) (sampleString ((93) * 7 + 2)) (sampleString ((93) * 7 + 3))) (W.VNode 156 [expectSourceString ((93) * 7 + 1), expectString ((93) * 7 + 2), expectString ((93) * 7 + 3)]),
  checkCase "SBoolPattern" A.toSPattern A.fromSPattern (T.SBoolPattern (sampleBool ((94) * 7 + 1))) (W.VNode 157 [expectBool ((94) * 7 + 1)]),
  checkCase "SAsPattern" A.toSPattern A.fromSPattern (T.SAsPattern (sampleString ((95) * 7 + 1)) (sampleSPattern ((95) * 7 + 2))) (W.VNode 158 [expectString ((95) * 7 + 1), expectSPattern ((95) * 7 + 2)]),
  checkCase "SLazyPattern" A.toSPattern A.fromSPattern (T.SLazyPattern (sampleSPattern ((96) * 7 + 1))) (W.VNode 159 [expectSPattern ((96) * 7 + 1)]),
  checkCase "SAlternative" A.toSAlternative A.fromSAlternative (T.SAlternative (sampleSPattern ((97) * 7 + 1)) (sampleSExpr ((97) * 7 + 2))) (W.VNode 160 [expectSPattern ((97) * 7 + 1), expectSExpr ((97) * 7 + 2)]),
  checkCase "SDoBind" A.toSStatement A.fromSStatement (T.SDoBind (sampleSPattern ((98) * 7 + 1)) (sampleSExpr ((98) * 7 + 2))) (W.VNode 161 [expectSPattern ((98) * 7 + 1), expectSExpr ((98) * 7 + 2)]),
  checkCase "SDoThen" A.toSStatement A.fromSStatement (T.SDoThen (sampleSExpr ((99) * 7 + 1))) (W.VNode 162 [expectSExpr ((99) * 7 + 1)]),
  checkCase "SDoLet" A.toSStatement A.fromSStatement (T.SDoLet (sampleString ((100) * 7 + 1)) (sampleMaybe (\z -> sampleSAnnotation (z)) ((100) * 7 + 2)) (sampleSExpr ((100) * 7 + 3))) (W.VNode 163 [expectString ((100) * 7 + 1), expectMaybe (\z -> expectSAnnotation (z)) ((100) * 7 + 2), expectSExpr ((100) * 7 + 3)]),
  checkCase "SDoLetRec" A.toSStatement A.fromSStatement (T.SDoLetRec (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleRecursiveMode ((z) * 5 + 2), sampleSExpr ((z) * 5 + 3))) ((101) * 7 + 1))) (W.VNode 164 [expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectRecursiveMode ((z) * 5 + 2), expectSExpr ((z) * 5 + 3)]) ((101) * 7 + 1)]),
  checkCase "SPredicate" A.toSPredicate A.fromSPredicate (T.SPredicate (sampleString ((102) * 7 + 1)) (sampleList (\z -> sampleSType (z)) ((102) * 7 + 2))) (W.VNode 170 [expectString ((102) * 7 + 1), expectList (\z -> expectSType (z)) ((102) * 7 + 2)]),
  checkCase "SClassDecl" A.toSClassDecl A.fromSClassDecl (T.SClassDecl (sampleString ((103) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleKind ((z) * 5 + 2))) ((103) * 7 + 2)) (sampleList (\z -> sampleSPredicate (z)) ((103) * 7 + 3)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleSType ((z) * 5 + 2))) ((103) * 7 + 4))) (W.VNode 171 [expectString ((103) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectKind ((z) * 5 + 2)]) ((103) * 7 + 2), expectList (\z -> expectSPredicate (z)) ((103) * 7 + 3), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSType ((z) * 5 + 2)]) ((103) * 7 + 4)]),
  checkCase "SInstanceDecl" A.toSInstanceDecl A.fromSInstanceDecl (T.SInstanceDecl (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleKind ((z) * 5 + 2))) ((104) * 7 + 1)) (sampleList (\z -> sampleSPredicate (z)) ((104) * 7 + 2)) (sampleString ((104) * 7 + 3)) (sampleList (\z -> sampleSType (z)) ((104) * 7 + 4)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleSExpr ((z) * 5 + 2))) ((104) * 7 + 5))) (W.VNode 172 [expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectKind ((z) * 5 + 2)]) ((104) * 7 + 1), expectList (\z -> expectSPredicate (z)) ((104) * 7 + 2), expectString ((104) * 7 + 3), expectList (\z -> expectSType (z)) ((104) * 7 + 4), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSExpr ((z) * 5 + 2)]) ((104) * 7 + 5)]),
  checkCase "Modules.Value" A.toRole A.fromRole (M.Value ) (W.VNode 180 []),
  checkCase "Modules.Datatype" A.toRole A.fromRole (M.Datatype ) (W.VNode 181 []),
  checkCase "Modules.Class" A.toRole A.fromRole (M.Class ) (W.VNode 182 []),
  checkCase "Modules.Constructor" A.toRole A.fromRole (M.Constructor (sampleString ((108) * 7 + 1))) (W.VNode 183 [expectString ((108) * 7 + 1)]),
  checkCase "Modules.Method" A.toRole A.fromRole (M.Method (sampleString ((109) * 7 + 1))) (W.VNode 184 [expectString ((109) * 7 + 1)]),
  checkCase "Modules.BuiltinType" A.toRole A.fromRole (M.BuiltinType ) (W.VNode 185 []),
  checkCase "Modules.Primitive" A.toRole A.fromRole (M.Primitive (samplePrimitive ((111) * 7 + 1))) (W.VNode 186 [expectPrimitive ((111) * 7 + 1)]),
  checkCase "Modules.Boolean" A.toRole A.fromRole (M.Boolean (sampleBool ((112) * 7 + 1))) (W.VNode 187 [expectBool ((112) * 7 + 1)]),
  checkCase "Modules.ManagedConstraint" A.toRole A.fromRole (M.ManagedConstraint ) (W.VNode 188 []),
  checkCase "Modules.Entity" A.toEntity A.fromEntity (M.Entity (sampleString ((114) * 7 + 1)) (sampleString ((114) * 7 + 2)) (sampleRole ((114) * 7 + 3))) (W.VNode 189 [expectString ((114) * 7 + 1), expectString ((114) * 7 + 2), expectRole ((114) * 7 + 3)]),
  checkCase "SharedHaskellV1" A.toSourceSyntax A.fromSourceSyntax (T.SharedHaskellV1 ) (W.VNode 201 []),
  checkCase "MetadataSyntax" A.toSourceSyntax A.fromSourceSyntax (T.MetadataSyntax ) (W.VNode 202 []),
  checkCase "Everything" A.toSelection A.fromSelection (T.Everything ) (W.VNode 203 []),
  checkCase "Only" A.toSelection A.fromSelection (T.Only (sampleList (\z -> sampleExport (z)) ((118) * 7 + 1))) (W.VNode 204 [expectList (\z -> expectExport (z)) ((118) * 7 + 1)]),
  checkCase "Hiding" A.toSelection A.fromSelection (T.Hiding (sampleList (\z -> sampleExport (z)) ((119) * 7 + 1))) (W.VNode 205 [expectList (\z -> expectExport (z)) ((119) * 7 + 1)]),
  checkCase "ExportValue" A.toExport A.fromExport (T.ExportValue (sampleString ((120) * 7 + 1))) (W.VNode 206 [expectString ((120) * 7 + 1)]),
  checkCase "ExportType" A.toExport A.fromExport (T.ExportType (sampleString ((121) * 7 + 1)) (sampleMembers ((121) * 7 + 2))) (W.VNode 207 [expectString ((121) * 7 + 1), expectMembers ((121) * 7 + 2)]),
  checkCase "ExportModule" A.toExport A.fromExport (T.ExportModule (sampleString ((122) * 7 + 1))) (W.VNode 208 [expectString ((122) * 7 + 1)]),
  checkCase "Abstract" A.toMembers A.fromMembers (T.Abstract ) (W.VNode 209 []),
  checkCase "AllMembers" A.toMembers A.fromMembers (T.AllMembers ) (W.VNode 210 []),
  checkCase "Members" A.toMembers A.fromMembers (T.Members (sampleList (\z -> sampleString (z)) ((125) * 7 + 1))) (W.VNode 211 [expectList (\z -> expectString (z)) ((125) * 7 + 1)]),
  checkCase "Import" A.toImport A.fromImport (T.Import (sampleString ((126) * 7 + 1)) (sampleBool ((126) * 7 + 2)) (sampleMaybe (\z -> sampleString (z)) ((126) * 7 + 3)) (sampleSelection ((126) * 7 + 4))) (W.VNode 212 [expectString ((126) * 7 + 1), expectBool ((126) * 7 + 2), expectMaybe (\z -> expectString (z)) ((126) * 7 + 3), expectSelection ((126) * 7 + 4)]),
  checkCase "SourceModule" A.toSourceModule A.fromSourceModule (T.SourceModule (sampleString ((127) * 7 + 1)) (sampleMaybe (\z -> sampleString (z)) ((127) * 7 + 2)) (sampleMaybe (\z -> sampleList (\z -> sampleExport (z)) (z)) ((127) * 7 + 3)) (sampleList (\z -> sampleImport (z)) ((127) * 7 + 4)) (sampleList (\z -> sampleDataDecl (z)) ((127) * 7 + 5)) (sampleList (\z -> sampleSClassDecl (z)) ((127) * 7 + 6)) (sampleList (\z -> sampleSInstanceDecl (z)) ((127) * 7 + 7)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleMaybe (\z -> sampleSAnnotation (z)) ((z) * 5 + 2), sampleSExpr ((z) * 5 + 3))) ((127) * 7 + 8)) (sampleMaybe (\z -> sampleSExpr (z)) ((127) * 7 + 9)) (sampleSourceSyntax ((127) * 7 + 10)) (sampleSourceFrontendDecls ((127) * 7 + 11))) (W.VNode 213 [expectString ((127) * 7 + 1), expectMaybe (\z -> expectString (z)) ((127) * 7 + 2), expectMaybe (\z -> expectList (\z -> expectExport (z)) (z)) ((127) * 7 + 3), expectList (\z -> expectImport (z)) ((127) * 7 + 4), expectList (\z -> expectDataDecl (z)) ((127) * 7 + 5), expectList (\z -> expectSClassDecl (z)) ((127) * 7 + 6), expectList (\z -> expectSInstanceDecl (z)) ((127) * 7 + 7), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectMaybe (\z -> expectSAnnotation (z)) ((z) * 5 + 2), expectSExpr ((z) * 5 + 3)]) ((127) * 7 + 8), expectMaybe (\z -> expectSExpr (z)) ((127) * 7 + 9), expectSourceSyntax ((127) * 7 + 10), expectSourceFrontendDecls ((127) * 7 + 11)]),
  checkCase "SProgram" A.toSProgram A.fromSProgram (T.SProgram (sampleList (\z -> sampleDataDecl (z)) ((128) * 7 + 1)) (sampleSExpr ((128) * 7 + 2))) (W.VNode 214 [expectList (\z -> expectDataDecl (z)) ((128) * 7 + 1), expectSExpr ((128) * 7 + 2)]),
  checkCase "SClassProgram" A.toSProgram A.fromSProgram (T.SClassProgram (sampleList (\z -> sampleDataDecl (z)) ((129) * 7 + 1)) (sampleList (\z -> sampleSClassDecl (z)) ((129) * 7 + 2)) (sampleList (\z -> sampleSInstanceDecl (z)) ((129) * 7 + 3)) (sampleSExpr ((129) * 7 + 4))) (W.VNode 215 [expectList (\z -> expectDataDecl (z)) ((129) * 7 + 1), expectList (\z -> expectSClassDecl (z)) ((129) * 7 + 2), expectList (\z -> expectSInstanceDecl (z)) ((129) * 7 + 3), expectSExpr ((129) * 7 + 4)]),
  checkCase "Separate.UnitInterface" A.toUnitInterface A.fromUnitInterface (U.UnitInterface (sampleString ((130) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2))) ((130) * 7 + 2)) (sampleList (\z -> sampleEntity (z)) ((130) * 7 + 3)) (sampleList (\z -> sampleDataDecl (z)) ((130) * 7 + 4)) (sampleList (\z -> sampleSClassDecl (z)) ((130) * 7 + 5)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleInterfaceInstance ((z) * 5 + 2))) ((130) * 7 + 6)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleXType ((z) * 5 + 2))) ((130) * 7 + 7)) (sampleString ((130) * 7 + 8))) (W.VNode 240 [expectString ((130) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2)]) ((130) * 7 + 2), expectList (\z -> expectEntity (z)) ((130) * 7 + 3), expectList (\z -> expectDataDecl (z)) ((130) * 7 + 4), expectList (\z -> expectSClassDecl (z)) ((130) * 7 + 5), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectInterfaceInstance ((z) * 5 + 2)]) ((130) * 7 + 6), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectXType ((z) * 5 + 2)]) ((130) * 7 + 7), expectString ((130) * 7 + 8)]),
  checkCase "CrateInterfaceFields" A.toCrateInterfaceFields A.fromCrateInterfaceFields (A.CrateInterfaceFields (sampleString ((131) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2), sampleString ((z) * 5 + 3))) ((131) * 7 + 2)) (sampleList (\z -> sampleString (z)) ((131) * 7 + 3)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> sampleEntity (z)) ((z) * 5 + 2))) ((131) * 7 + 4)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> sampleString (z)) ((z) * 5 + 2))) ((131) * 7 + 5)) (sampleList (\z -> sampleDataDecl (z)) ((131) * 7 + 6)) (sampleList (\z -> sampleSClassDecl (z)) ((131) * 7 + 7)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleInterfaceInstance ((z) * 5 + 2))) ((131) * 7 + 8)) (sampleList (\z -> sampleDataDecl (z)) ((131) * 7 + 9)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleXType ((z) * 5 + 2))) ((131) * 7 + 10)) (sampleString ((131) * 7 + 11)) (sampleString ((131) * 7 + 12)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleBool ((z) * 5 + 2))) ((131) * 7 + 13)) (sampleFrontendMetadata ((131) * 7 + 14))) (W.VNode 242 [expectString ((131) * 7 + 1), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((131) * 7 + 2), expectList (\z -> expectString (z)) ((131) * 7 + 3), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> expectEntity (z)) ((z) * 5 + 2)]) ((131) * 7 + 4), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> expectString (z)) ((z) * 5 + 2)]) ((131) * 7 + 5), expectList (\z -> expectDataDecl (z)) ((131) * 7 + 6), expectList (\z -> expectSClassDecl (z)) ((131) * 7 + 7), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectInterfaceInstance ((z) * 5 + 2)]) ((131) * 7 + 8), expectList (\z -> expectDataDecl (z)) ((131) * 7 + 9), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectXType ((z) * 5 + 2)]) ((131) * 7 + 10), expectString ((131) * 7 + 11), expectString ((131) * 7 + 12), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectBool ((z) * 5 + 2)]) ((131) * 7 + 13), expectFrontendMetadata ((131) * 7 + 14)]),
  checkCase "CrateObjectFields" A.toCrateObjectFields A.fromCrateObjectFields (A.CrateObjectFields (sampleBool ((132) * 7 + 1)) (sampleCrateInterfaceFields ((132) * 7 + 2)) (sampleList (\z -> sampleRawUnitObject (z)) ((132) * 7 + 3))) (W.VNode 243 [expectBool ((132) * 7 + 1), expectCrateInterfaceFields ((132) * 7 + 2), expectList (\z -> expectRawUnitObject (z)) ((132) * 7 + 3)]),
  checkCase "MlfHaskellV1" A.toSourceSyntax A.fromSourceSyntax (T.MlfHaskellV1 ) (W.VNode 216 []),
  checkCase "InfixLeft" A.toFixity A.fromFixity (T.InfixLeft (sampleInt ((134) * 7 + 1))) (W.VNode 221 [expectInt ((134) * 7 + 1)]),
  checkCase "InfixRight" A.toFixity A.fromFixity (T.InfixRight (sampleInt ((135) * 7 + 1))) (W.VNode 222 [expectInt ((135) * 7 + 1)]),
  checkCase "InfixNone" A.toFixity A.fromFixity (T.InfixNone (sampleInt ((136) * 7 + 1))) (W.VNode 223 [expectInt ((136) * 7 + 1)]),
  checkCase "TypeSynonymDecl" A.toTypeSynonymDecl A.fromTypeSynonymDecl (T.TypeSynonymDecl (sampleString ((137) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleKind ((z) * 5 + 2))) ((137) * 7 + 2)) (sampleSType ((137) * 7 + 3))) (W.VNode 224 [expectString ((137) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectKind ((z) * 5 + 2)]) ((137) * 7 + 2), expectSType ((137) * 7 + 3)]),
  checkCase "SInfixItem" A.toSInfixItem A.fromSInfixItem (T.SInfixItem (sampleString ((138) * 7 + 1)) (sampleBool ((138) * 7 + 2)) (sampleMaybe (\z -> sampleSourceSpan (z)) ((138) * 7 + 3))) (W.VNode 225 [expectString ((138) * 7 + 1), expectBool ((138) * 7 + 2), expectMaybe (\z -> expectSourceSpan (z)) ((138) * 7 + 3)]),
  checkCase "FixityDecl" A.toFixityDecl A.fromFixityDecl (T.FixityDecl (sampleFixity ((139) * 7 + 1)) (sampleList (\z -> sampleString (z)) ((139) * 7 + 2))) (W.VNode 226 [expectFixity ((139) * 7 + 1), expectList (\z -> expectString (z)) ((139) * 7 + 2)]),
  checkCase "RecordFieldDecl" A.toRecordFieldDecl A.fromRecordFieldDecl (T.RecordFieldDecl (sampleString ((140) * 7 + 1)) (sampleString ((140) * 7 + 2)) (sampleList (\z -> sampleString (z)) ((140) * 7 + 3))) (W.VNode 227 [expectString ((140) * 7 + 1), expectString ((140) * 7 + 2), expectList (\z -> expectString (z)) ((140) * 7 + 3)]),
  checkCase "SourceFrontendDecls" A.toSourceFrontendDecls A.fromSourceFrontendDecls (T.SourceFrontendDecls (sampleList (\z -> sampleFixityDecl (z)) ((141) * 7 + 1)) (sampleList (\z -> sampleTypeSynonymDecl (z)) ((141) * 7 + 2)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2))) ((141) * 7 + 3)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> sampleBool (z)) ((z) * 5 + 2))) ((141) * 7 + 4)) (sampleList (\z -> sampleRecordFieldDecl (z)) ((141) * 7 + 5)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2), sampleSExpr ((z) * 5 + 3))) ((141) * 7 + 6)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> (sampleList (\z -> sampleInt (z)) ((z) * 5 + 1), sampleList (\z -> sampleInt (z)) ((z) * 5 + 2))) ((z) * 5 + 2))) ((141) * 7 + 7)) (sampleBool ((141) * 7 + 8))) (W.VNode 228 [expectList (\z -> expectFixityDecl (z)) ((141) * 7 + 1), expectList (\z -> expectTypeSynonymDecl (z)) ((141) * 7 + 2), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2)]) ((141) * 7 + 3), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> expectBool (z)) ((z) * 5 + 2)]) ((141) * 7 + 4), expectList (\z -> expectRecordFieldDecl (z)) ((141) * 7 + 5), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectSExpr ((z) * 5 + 3)]) ((141) * 7 + 6), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> W.VNode 2 [expectList (\z -> expectInt (z)) ((z) * 5 + 1), expectList (\z -> expectInt (z)) ((z) * 5 + 2)]) ((z) * 5 + 2)]) ((141) * 7 + 7), expectBool ((141) * 7 + 8)]),
  checkCase "Modules.FrontendMetadata" A.toFrontendMetadata A.fromFrontendMetadata (M.FrontendMetadata (sampleList (\z -> (sampleEntity ((z) * 5 + 1), sampleFixity ((z) * 5 + 2))) ((142) * 7 + 1)) (sampleList (\z -> sampleTypeSynonymDecl (z)) ((142) * 7 + 2)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2), sampleString ((z) * 5 + 3))) ((142) * 7 + 3)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2), sampleList (\z -> sampleString (z)) ((z) * 5 + 3))) ((142) * 7 + 4)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleString ((z) * 5 + 2), sampleString ((z) * 5 + 3))) ((142) * 7 + 5)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> sampleBool (z)) ((z) * 5 + 2), sampleString ((z) * 5 + 3))) ((142) * 7 + 6)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleList (\z -> (sampleList (\z -> sampleInt (z)) ((z) * 5 + 1), sampleList (\z -> sampleInt (z)) ((z) * 5 + 2))) ((z) * 5 + 2))) ((142) * 7 + 7))) (W.VNode 220 [expectList (\z -> W.VNode 2 [expectEntity ((z) * 5 + 1), expectFixity ((z) * 5 + 2)]) ((142) * 7 + 1), expectList (\z -> expectTypeSynonymDecl (z)) ((142) * 7 + 2), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((142) * 7 + 3), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectList (\z -> expectString (z)) ((z) * 5 + 3)]) ((142) * 7 + 4), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((142) * 7 + 5), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectList (\z -> expectBool (z)) ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((142) * 7 + 6), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> W.VNode 2 [expectList (\z -> expectInt (z)) ((z) * 5 + 1), expectList (\z -> expectInt (z)) ((z) * 5 + 2)]) ((z) * 5 + 2)]) ((142) * 7 + 7)]),
  checkCase "SInfixChain" A.toSExpr A.fromSExpr (T.SInfixChain (sampleSExpr ((143) * 7 + 1)) (sampleList (\z -> (sampleSInfixItem ((z) * 5 + 1), sampleSExpr ((z) * 5 + 2))) ((143) * 7 + 2))) (W.VNode 141 [expectSExpr ((143) * 7 + 1), expectList (\z -> W.VNode 2 [expectSInfixItem ((z) * 5 + 1), expectSExpr ((z) * 5 + 2)]) ((143) * 7 + 2)]),
  checkCase "SLeftSection" A.toSExpr A.fromSExpr (T.SLeftSection (sampleSExpr ((144) * 7 + 1)) (sampleSInfixItem ((144) * 7 + 2))) (W.VNode 142 [expectSExpr ((144) * 7 + 1), expectSInfixItem ((144) * 7 + 2)]),
  checkCase "SRightSection" A.toSExpr A.fromSExpr (T.SRightSection (sampleSInfixItem ((145) * 7 + 1)) (sampleSExpr ((145) * 7 + 2))) (W.VNode 143 [expectSInfixItem ((145) * 7 + 1), expectSExpr ((145) * 7 + 2)]),
  checkCase "SUnaryNeg" A.toSExpr A.fromSExpr (T.SUnaryNeg (sampleSExpr ((146) * 7 + 1))) (W.VNode 144 [expectSExpr ((146) * 7 + 1)]),
  checkCase "SRecordConstruct" A.toSExpr A.fromSExpr (T.SRecordConstruct (sampleString ((147) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleSExpr ((z) * 5 + 2))) ((147) * 7 + 2))) (W.VNode 145 [expectString ((147) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSExpr ((z) * 5 + 2)]) ((147) * 7 + 2)]),
  checkCase "SRecordUpdate" A.toSExpr A.fromSExpr (T.SRecordUpdate (sampleSExpr ((148) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleSExpr ((z) * 5 + 2))) ((148) * 7 + 2))) (W.VNode 146 [expectSExpr ((148) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSExpr ((z) * 5 + 2)]) ((148) * 7 + 2)]),
  checkCase "SGuard" A.toSExpr A.fromSExpr (T.SGuard (sampleSExpr ((149) * 7 + 1)) (sampleSExpr ((149) * 7 + 2)) (sampleSExpr ((149) * 7 + 3))) (W.VNode 147 [expectSExpr ((149) * 7 + 1), expectSExpr ((149) * 7 + 2), expectSExpr ((149) * 7 + 3)]),
  checkCase "SGuardFail" A.toSExpr A.fromSExpr (T.SGuardFail ) (W.VNode 148 []),
  checkCase "SFixityScope" A.toSExpr A.fromSExpr (T.SFixityScope (sampleList (\z -> sampleFixityDecl (z)) ((151) * 7 + 1)) (sampleSExpr ((151) * 7 + 2))) (W.VNode 149 [expectList (\z -> expectFixityDecl (z)) ((151) * 7 + 1), expectSExpr ((151) * 7 + 2)]),
  checkCase "SInfixPatternChain" A.toSPattern A.fromSPattern (T.SInfixPatternChain (sampleSPattern ((152) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleSPattern ((z) * 5 + 2))) ((152) * 7 + 2))) (W.VNode 165 [expectSPattern ((152) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSPattern ((z) * 5 + 2)]) ((152) * 7 + 2)]),
  checkCase "SRecordPattern" A.toSPattern A.fromSPattern (T.SRecordPattern (sampleString ((153) * 7 + 1)) (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleSPattern ((z) * 5 + 2))) ((153) * 7 + 2))) (W.VNode 166 [expectString ((153) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSPattern ((z) * 5 + 2)]) ((153) * 7 + 2)]),
  checkCase "Modules.TypeSynonym" A.toRole A.fromRole (M.TypeSynonym ) (W.VNode 190 []),
  checkCase "Modules.FieldSelector" A.toRole A.fromRole (M.FieldSelector (sampleString ((155) * 7 + 1))) (W.VNode 191 [expectString ((155) * 7 + 1)]),
  checkCase "SQuantifiedPredicate" A.toSPredicate A.fromSPredicate (T.SQuantifiedPredicate (sampleList (\z -> (sampleString ((z) * 5 + 1), sampleMaybe (\z -> sampleKind (z)) ((z) * 5 + 2))) ((156) * 7 + 1)) (sampleList (\z -> sampleSPredicate (z)) ((156) * 7 + 2)) (sampleString ((156) * 7 + 3)) (sampleList (\z -> sampleSType (z)) ((156) * 7 + 4))) (W.VNode 174 [expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectMaybe (\z -> expectKind (z)) ((z) * 5 + 2)]) ((156) * 7 + 1), expectList (\z -> expectSPredicate (z)) ((156) * 7 + 2), expectString ((156) * 7 + 3), expectList (\z -> expectSType (z)) ((156) * 7 + 4)]),
  checkCase "PIOReturn" A.toPrimitive A.fromPrimitive T.PIOReturn (W.VNode 32 [W.VInt 0]),
  checkCase "PIOBind" A.toPrimitive A.fromPrimitive T.PIOBind (W.VNode 32 [W.VInt 1]),
  checkCase "PPutStr" A.toPrimitive A.fromPrimitive T.PPutStr (W.VNode 32 [W.VInt 2]),
  checkCase "PPutStrLn" A.toPrimitive A.fromPrimitive T.PPutStrLn (W.VNode 32 [W.VInt 3]),
  checkCase "PGetLine" A.toPrimitive A.fromPrimitive T.PGetLine (W.VNode 32 [W.VInt 4]),
  checkCase "PPrintInt" A.toPrimitive A.fromPrimitive T.PPrintInt (W.VNode 32 [W.VInt 5]),
  checkCase "PConcatString" A.toPrimitive A.fromPrimitive T.PConcatString (W.VNode 32 [W.VInt 6]),
  checkCase "PShowInt" A.toPrimitive A.fromPrimitive T.PShowInt (W.VNode 32 [W.VInt 7]),
  checkCase "PAddInt" A.toPrimitive A.fromPrimitive T.PAddInt (W.VNode 32 [W.VInt 8]),
  checkCase "PSubInt" A.toPrimitive A.fromPrimitive T.PSubInt (W.VNode 32 [W.VInt 9]),
  checkCase "PEqInt" A.toPrimitive A.fromPrimitive T.PEqInt (W.VNode 32 [W.VInt 10]),
  checkCase "PLtInt" A.toPrimitive A.fromPrimitive T.PLtInt (W.VNode 32 [W.VInt 11]),
  checkCase "PEqString" A.toPrimitive A.fromPrimitive T.PEqString (W.VNode 32 [W.VInt 12]),
  checkCase "PIfThenElse" A.toPrimitive A.fromPrimitive T.PIfThenElse (W.VNode 32 [W.VInt 13]),
  checkCase "PMulInt" A.toPrimitive A.fromPrimitive T.PMulInt (W.VNode 32 [W.VInt 14]),
  checkCase "PQuotInt" A.toPrimitive A.fromPrimitive T.PQuotInt (W.VNode 32 [W.VInt 15]),
  checkCase "PRemInt" A.toPrimitive A.fromPrimitive T.PRemInt (W.VNode 32 [W.VInt 16]),
  checkCase "PReadInt" A.toPrimitive A.fromPrimitive T.PReadInt (W.VNode 32 [W.VInt 17]),
  checkCase "PAddDouble" A.toPrimitive A.fromPrimitive T.PAddDouble (W.VNode 32 [W.VInt 18]),
  checkCase "PSubDouble" A.toPrimitive A.fromPrimitive T.PSubDouble (W.VNode 32 [W.VInt 19]),
  checkCase "PMulDouble" A.toPrimitive A.fromPrimitive T.PMulDouble (W.VNode 32 [W.VInt 20]),
  checkCase "PDivDouble" A.toPrimitive A.fromPrimitive T.PDivDouble (W.VNode 32 [W.VInt 21]),
  checkCase "PSqrtDouble" A.toPrimitive A.fromPrimitive T.PSqrtDouble (W.VNode 32 [W.VInt 22]),
  checkCase "PEqDouble" A.toPrimitive A.fromPrimitive T.PEqDouble (W.VNode 32 [W.VInt 23]),
  checkCase "PLtDouble" A.toPrimitive A.fromPrimitive T.PLtDouble (W.VNode 32 [W.VInt 24]),
  checkCase "PIntToDouble" A.toPrimitive A.fromPrimitive T.PIntToDouble (W.VNode 32 [W.VInt 25]),
  checkCase "PFormatDouble" A.toPrimitive A.fromPrimitive T.PFormatDouble (W.VNode 32 [W.VInt 26]),
  checkCase "PNewIntArray" A.toPrimitive A.fromPrimitive T.PNewIntArray (W.VNode 32 [W.VInt 27]),
  checkCase "PReadIntArray" A.toPrimitive A.fromPrimitive T.PReadIntArray (W.VNode 32 [W.VInt 28]),
  checkCase "PWriteIntArray" A.toPrimitive A.fromPrimitive T.PWriteIntArray (W.VNode 32 [W.VInt 29]),
  checkCase "PLengthIntArray" A.toPrimitive A.fromPrimitive T.PLengthIntArray (W.VNode 32 [W.VInt 30]),
  checkCase "PNewDoubleArray" A.toPrimitive A.fromPrimitive T.PNewDoubleArray (W.VNode 32 [W.VInt 31]),
  checkCase "PReadDoubleArray" A.toPrimitive A.fromPrimitive T.PReadDoubleArray (W.VNode 32 [W.VInt 32]),
  checkCase "PWriteDoubleArray" A.toPrimitive A.fromPrimitive T.PWriteDoubleArray (W.VNode 32 [W.VInt 33]),
  checkCase "PLengthDoubleArray" A.toPrimitive A.fromPrimitive T.PLengthDoubleArray (W.VNode 32 [W.VInt 34]),
  checkCase "PNewByteArray" A.toPrimitive A.fromPrimitive T.PNewByteArray (W.VNode 32 [W.VInt 35]),
  checkCase "PReadByteArray" A.toPrimitive A.fromPrimitive T.PReadByteArray (W.VNode 32 [W.VInt 36]),
  checkCase "PWriteByteArray" A.toPrimitive A.fromPrimitive T.PWriteByteArray (W.VNode 32 [W.VInt 37]),
  checkCase "PLengthByteArray" A.toPrimitive A.fromPrimitive T.PLengthByteArray (W.VNode 32 [W.VInt 38]),
  checkCase "PByteArrayFromString" A.toPrimitive A.fromPrimitive T.PByteArrayFromString (W.VNode 32 [W.VInt 39]),
  checkCase "PPutBytes" A.toPrimitive A.fromPrimitive T.PPutBytes (W.VNode 32 [W.VInt 40]),
  checkCase "PGetByteLine" A.toPrimitive A.fromPrimitive T.PGetByteLine (W.VNode 32 [W.VInt 41]),
  checkCase "PNewIntTable" A.toPrimitive A.fromPrimitive T.PNewIntTable (W.VNode 32 [W.VInt 42]),
  checkCase "PReadIntTable" A.toPrimitive A.fromPrimitive T.PReadIntTable (W.VNode 32 [W.VInt 43]),
  checkCase "PWriteIntTable" A.toPrimitive A.fromPrimitive T.PWriteIntTable (W.VNode 32 [W.VInt 44]),
  checkCase "PAndInt" A.toPrimitive A.fromPrimitive T.PAndInt (W.VNode 32 [W.VInt 45]),
  checkCase "PStringLength" A.toPrimitive A.fromPrimitive T.PStringLength (W.VNode 32 [W.VInt 46]),
  checkCase "PStringCodeAt" A.toPrimitive A.fromPrimitive T.PStringCodeAt (W.VNode 32 [W.VInt 47]),
  checkCase "PStringSlice" A.toPrimitive A.fromPrimitive T.PStringSlice (W.VNode 32 [W.VInt 48]),
  checkCase "PStringFromCode" A.toPrimitive A.fromPrimitive T.PStringFromCode (W.VNode 32 [W.VInt 49]),
  checkCase "PCompareString" A.toPrimitive A.fromPrimitive T.PCompareString (W.VNode 32 [W.VInt 50]),
  checkCase "PReadDouble" A.toPrimitive A.fromPrimitive T.PReadDouble (W.VNode 32 [W.VInt 51]),
  checkCase "PDoubleToBits" A.toPrimitive A.fromPrimitive T.PDoubleToBits (W.VNode 32 [W.VInt 52]),
  checkCase "PDoubleFromBits" A.toPrimitive A.fromPrimitive T.PDoubleFromBits (W.VNode 32 [W.VInt 53]),
  checkCase "PSeq" A.toPrimitive A.fromPrimitive T.PSeq (W.VNode 32 [W.VInt 54]),
  checkCase "PPanic" A.toPrimitive A.fromPrimitive T.PPanic (W.VNode 32 [W.VInt 55]),
  checkCase "PReadFile" A.toPrimitive A.fromPrimitive T.PReadFile (W.VNode 32 [W.VInt 56]),
  checkCase "PWriteFile" A.toPrimitive A.fromPrimitive T.PWriteFile (W.VNode 32 [W.VInt 57]),
  checkCase "PFileExists" A.toPrimitive A.fromPrimitive T.PFileExists (W.VNode 32 [W.VInt 58]),
  checkCase "PCanonicalPath" A.toPrimitive A.fromPrimitive T.PCanonicalPath (W.VNode 32 [W.VInt 59]),
  checkCase "PGetArgCount" A.toPrimitive A.fromPrimitive T.PGetArgCount (W.VNode 32 [W.VInt 60]),
  checkCase "PGetArg" A.toPrimitive A.fromPrimitive T.PGetArg (W.VNode 32 [W.VInt 61]),
  checkCase "PPutErr" A.toPrimitive A.fromPrimitive T.PPutErr (W.VNode 32 [W.VInt 62]),
  checkCase "PExitWith" A.toPrimitive A.fromPrimitive T.PExitWith (W.VNode 32 [W.VInt 63]),
  checkCase "PGetExecutablePath" A.toPrimitive A.fromPrimitive T.PGetExecutablePath (W.VNode 32 [W.VInt 64]),
  checkCase "PGetContents" A.toPrimitive A.fromPrimitive T.PGetContents (W.VNode 32 [W.VInt 65]),
  checkCase "PSTReturn" A.toPrimitive A.fromPrimitive T.PSTReturn (W.VNode 32 [W.VInt 66]),
  checkCase "PSTBind" A.toPrimitive A.fromPrimitive T.PSTBind (W.VNode 32 [W.VInt 67]),
  checkCase "PRunST" A.toPrimitive A.fromPrimitive T.PRunST (W.VNode 32 [W.VInt 68]),
  checkCase "PNewSTArray" A.toPrimitive A.fromPrimitive T.PNewSTArray (W.VNode 32 [W.VInt 69]),
  checkCase "PReadSTArray" A.toPrimitive A.fromPrimitive T.PReadSTArray (W.VNode 32 [W.VInt 70]),
  checkCase "PWriteSTArray" A.toPrimitive A.fromPrimitive T.PWriteSTArray (W.VNode 32 [W.VInt 71]),
  checkCase "PLengthSTArray" A.toPrimitive A.fromPrimitive T.PLengthSTArray (W.VNode 32 [W.VInt 72]),
  checkCase "PGetEnv" A.toPrimitive A.fromPrimitive T.PGetEnv (W.VNode 32 [W.VInt 73]),
  checkCase "PSetEnv" A.toPrimitive A.fromPrimitive T.PSetEnv (W.VNode 32 [W.VInt 74]),
  checkCase "PUnsetEnv" A.toPrimitive A.fromPrimitive T.PUnsetEnv (W.VNode 32 [W.VInt 75]),
  checkCase "PRunProcess" A.toPrimitive A.fromPrimitive T.PRunProcess (W.VNode 32 [W.VInt 76]),
  checkCase "PListDirectory" A.toPrimitive A.fromPrimitive T.PListDirectory (W.VNode 32 [W.VInt 77]),
  checkCase "PDirectoryExists" A.toPrimitive A.fromPrimitive T.PDirectoryExists (W.VNode 32 [W.VInt 78]),
  checkCase "PFileDigest" A.toPrimitive A.fromPrimitive T.PFileDigest (W.VNode 32 [W.VInt 79]),
  checkCase "PAcquireFileLock" A.toPrimitive A.fromPrimitive T.PAcquireFileLock (W.VNode 32 [W.VInt 80]),
  checkCase "PReleaseFileLock" A.toPrimitive A.fromPrimitive T.PReleaseFileLock (W.VNode 32 [W.VInt 81]),
  checkCase "PProcessSupervisor" A.toPrimitive A.fromPrimitive T.PProcessSupervisor (W.VNode 32 [W.VInt 82]),
  checkCase "PAsyncScopeNew" A.toPrimitive A.fromPrimitive T.PAsyncScopeNew (W.VNode 32 [W.VInt 83]),
  checkCase "PAsyncScopeClose" A.toPrimitive A.fromPrimitive T.PAsyncScopeClose (W.VNode 32 [W.VInt 84]),
  checkCase "PAsyncNewCompletion" A.toPrimitive A.fromPrimitive T.PAsyncNewCompletion (W.VNode 32 [W.VInt 85]),
  checkCase "PAsyncResolveCompletion" A.toPrimitive A.fromPrimitive T.PAsyncResolveCompletion (W.VNode 32 [W.VInt 86]),
  checkCase "PAsyncReadCompletion" A.toPrimitive A.fromPrimitive T.PAsyncReadCompletion (W.VNode 32 [W.VInt 87]),
  checkCase "PAsyncSubscribeCompletion" A.toPrimitive A.fromPrimitive T.PAsyncSubscribeCompletion (W.VNode 32 [W.VInt 88]),
  checkCase "PAsyncSubscriptionStatus" A.toPrimitive A.fromPrimitive T.PAsyncSubscriptionStatus (W.VNode 32 [W.VInt 89]),
  checkCase "PAsyncCancelSubscription" A.toPrimitive A.fromPrimitive T.PAsyncCancelSubscription (W.VNode 32 [W.VInt 90]),
  checkCase "PAsyncStep" A.toPrimitive A.fromPrimitive T.PAsyncStep (W.VNode 32 [W.VInt 91]),
  checkCase "PAsyncEnqueue" A.toPrimitive A.fromPrimitive T.PAsyncEnqueue (W.VNode 32 [W.VInt 92]),
  checkCase "PAsyncDelay" A.toPrimitive A.fromPrimitive T.PAsyncDelay (W.VNode 32 [W.VInt 93]),
  checkCase "PAsyncWait" A.toPrimitive A.fromPrimitive T.PAsyncWait (W.VNode 32 [W.VInt 94]),
  checkCase "PTextToChars" A.toPrimitive A.fromPrimitive T.PTextToChars (W.VNode 32 [W.VInt 95]),
  checkCase "PTextFromChars" A.toPrimitive A.fromPrimitive T.PTextFromChars (W.VNode 32 [W.VInt 96]),
  checkCase "PCharCode" A.toPrimitive A.fromPrimitive T.PCharCode (W.VNode 32 [W.VInt 97]),
  checkCase "PCharFromCode" A.toPrimitive A.fromPrimitive T.PCharFromCode (W.VNode 32 [W.VInt 98]),
  checkCase "PUserError" A.toPrimitive A.fromPrimitive T.PUserError (W.VNode 32 [W.VInt 99]),
  checkCase "PIOError" A.toPrimitive A.fromPrimitive T.PIOError (W.VNode 32 [W.VInt 100]),
  checkCase "PCatchIOError" A.toPrimitive A.fromPrimitive T.PCatchIOError (W.VNode 32 [W.VInt 101]),
  checkCase "PIOErrorString" A.toPrimitive A.fromPrimitive T.PIOErrorString (W.VNode 32 [W.VInt 102]),
  checkCase "PEmptyCallStack" A.toPrimitive A.fromPrimitive T.PEmptyCallStack (W.VNode 32 [W.VInt 103]),
  checkCase "PPushCallStack" A.toPrimitive A.fromPrimitive T.PPushCallStack (W.VNode 32 [W.VInt 104]),
  checkCase "PPrettyCallStack" A.toPrimitive A.fromPrimitive T.PPrettyCallStack (W.VNode 32 [W.VInt 105]),
  checkCase "PIOErrorWithStack" A.toPrimitive A.fromPrimitive T.PIOErrorWithStack (W.VNode 32 [W.VInt 106]),
  checkCase "PConcatStringList" A.toPrimitive A.fromPrimitive T.PConcatStringList (W.VNode 32 [W.VInt 107]),
  checkCase "POrInt" A.toPrimitive A.fromPrimitive T.POrInt (W.VNode 32 [W.VInt 108]),
  checkCase "PXorInt" A.toPrimitive A.fromPrimitive T.PXorInt (W.VNode 32 [W.VInt 109]),
  checkCase "PShiftLInt" A.toPrimitive A.fromPrimitive T.PShiftLInt (W.VNode 32 [W.VInt 110]),
  checkCase "PShiftRInt" A.toPrimitive A.fromPrimitive T.PShiftRInt (W.VNode 32 [W.VInt 111]),
  checkCase "PUnsignedShiftRInt" A.toPrimitive A.fromPrimitive T.PUnsignedShiftRInt (W.VNode 32 [W.VInt 112]),
  checkCase "PCountLeadingZerosInt" A.toPrimitive A.fromPrimitive T.PCountLeadingZerosInt (W.VNode 32 [W.VInt 113]),
  checkCase "PCountTrailingZerosInt" A.toPrimitive A.fromPrimitive T.PCountTrailingZerosInt (W.VNode 32 [W.VInt 114]),
  checkCase "PPopCountInt" A.toPrimitive A.fromPrimitive T.PPopCountInt (W.VNode 32 [W.VInt 115]),
  checkCase "PIntToInteger" A.toPrimitive A.fromPrimitive T.PIntToInteger (W.VNode 32 [W.VInt 116]),
  checkCase "PIntegerToInt" A.toPrimitive A.fromPrimitive T.PIntegerToInt (W.VNode 32 [W.VInt 117]),
  checkCase "PAddInteger" A.toPrimitive A.fromPrimitive T.PAddInteger (W.VNode 32 [W.VInt 118]),
  checkCase "PSubInteger" A.toPrimitive A.fromPrimitive T.PSubInteger (W.VNode 32 [W.VInt 119]),
  checkCase "PMulInteger" A.toPrimitive A.fromPrimitive T.PMulInteger (W.VNode 32 [W.VInt 120]),
  checkCase "PQuotInteger" A.toPrimitive A.fromPrimitive T.PQuotInteger (W.VNode 32 [W.VInt 121]),
  checkCase "PRemInteger" A.toPrimitive A.fromPrimitive T.PRemInteger (W.VNode 32 [W.VInt 122]),
  checkCase "PEqInteger" A.toPrimitive A.fromPrimitive T.PEqInteger (W.VNode 32 [W.VInt 123]),
  checkCase "PLtInteger" A.toPrimitive A.fromPrimitive T.PLtInteger (W.VNode 32 [W.VInt 124]),
  checkCase "PShowInteger" A.toPrimitive A.fromPrimitive T.PShowInteger (W.VNode 32 [W.VInt 125]),
  checkCase "PReadInteger" A.toPrimitive A.fromPrimitive T.PReadInteger (W.VNode 32 [W.VInt 126]),
  checkCase "PIntegerToDouble" A.toPrimitive A.fromPrimitive T.PIntegerToDouble (W.VNode 32 [W.VInt 127]),
  checkCase "PUnsignedLtInt" A.toPrimitive A.fromPrimitive T.PUnsignedLtInt (W.VNode 32 [W.VInt 128]),
  checkCase "PReadByteFileOrError" A.toPrimitive A.fromPrimitive T.PReadByteFileOrError (W.VNode 32 [W.VInt 129]),
  checkCase "PWriteByteFileOrError" A.toPrimitive A.fromPrimitive T.PWriteByteFileOrError (W.VNode 32 [W.VInt 130]),
  checkCase "PByteArrayDigest" A.toPrimitive A.fromPrimitive T.PByteArrayDigest (W.VNode 32 [W.VInt 131]),
  checkCase "PFreezeSTArray" A.toPrimitive A.fromPrimitive T.PFreezeSTArray (W.VNode 32 [W.VInt 132]),
  checkCase "PSTToIO" A.toPrimitive A.fromPrimitive T.PSTToIO (W.VNode 32 [W.VInt 133]),
  checkCase "PByteArrayCRC32" A.toPrimitive A.fromPrimitive T.PByteArrayCRC32 (W.VNode 32 [W.VInt 134]),
  checkCase "PPackStringFields" A.toPrimitive A.fromPrimitive T.PPackStringFields (W.VNode 32 [W.VInt 135]),
  checkCase "PStringUtf8Length" A.toPrimitive A.fromPrimitive T.PStringUtf8Length (W.VNode 32 [W.VInt 136]),
  checkCase "PByteArrayEqual" A.toPrimitive A.fromPrimitive T.PByteArrayEqual (W.VNode 32 [W.VInt 137]),
  checkCase "POpenByteReaderOrError" A.toPrimitive A.fromPrimitive T.POpenByteReaderOrError (W.VNode 32 [W.VInt 138]),
  checkCase "PReadByteRangeOrError" A.toPrimitive A.fromPrimitive T.PReadByteRangeOrError (W.VNode 32 [W.VInt 139]),
  checkCase "POpenByteWriterOrError" A.toPrimitive A.fromPrimitive T.POpenByteWriterOrError (W.VNode 32 [W.VInt 140]),
  checkCase "PWriteByteSliceOrError" A.toPrimitive A.fromPrimitive T.PWriteByteSliceOrError (W.VNode 32 [W.VInt 141]),
  checkCase "PCloseByteHandleOrError" A.toPrimitive A.fromPrimitive T.PCloseByteHandleOrError (W.VNode 32 [W.VInt 142]),
  checkCase "PSha256StartOrError" A.toPrimitive A.fromPrimitive T.PSha256StartOrError (W.VNode 32 [W.VInt 143]),
  checkCase "PSha256FeedOrError" A.toPrimitive A.fromPrimitive T.PSha256FeedOrError (W.VNode 32 [W.VInt 144]),
  checkCase "PSha256FeedByteBufOrError" A.toPrimitive A.fromPrimitive T.PSha256FeedByteBufOrError (W.VNode 32 [W.VInt 145]),
  checkCase "PSha256FinishOrError" A.toPrimitive A.fromPrimitive T.PSha256FinishOrError (W.VNode 32 [W.VInt 146]),
  checkCase "PSha256Abort" A.toPrimitive A.fromPrimitive T.PSha256Abort (W.VNode 32 [W.VInt 147]),
  checkCase "PNewByteBufOrError" A.toPrimitive A.fromPrimitive T.PNewByteBufOrError (W.VNode 32 [W.VInt 148]),
  checkCase "PByteBufPutU8" A.toPrimitive A.fromPrimitive T.PByteBufPutU8 (W.VNode 32 [W.VInt 149]),
  checkCase "PByteBufPutVarInt" A.toPrimitive A.fromPrimitive T.PByteBufPutVarInt (W.VNode 32 [W.VInt 150]),
  checkCase "PByteBufPutUtf8" A.toPrimitive A.fromPrimitive T.PByteBufPutUtf8 (W.VNode 32 [W.VInt 151]),
  checkCase "PByteBufPutSlice" A.toPrimitive A.fromPrimitive T.PByteBufPutSlice (W.VNode 32 [W.VInt 152]),
  checkCase "PByteBufLengthOrError" A.toPrimitive A.fromPrimitive T.PByteBufLengthOrError (W.VNode 32 [W.VInt 153]),
  checkCase "PByteBufFinishOrError" A.toPrimitive A.fromPrimitive T.PByteBufFinishOrError (W.VNode 32 [W.VInt 154]),
  checkCase "PByteBufAbort" A.toPrimitive A.fromPrimitive T.PByteBufAbort (W.VNode 32 [W.VInt 155]),
  checkCase "PWriteByteBufOrError" A.toPrimitive A.fromPrimitive T.PWriteByteBufOrError (W.VNode 32 [W.VInt 156]),
  checkCase "PCopyByteArraySliceOrError" A.toPrimitive A.fromPrimitive T.PCopyByteArraySliceOrError (W.VNode 32 [W.VInt 157]),
  checkCase "PSinDouble" A.toPrimitive A.fromPrimitive T.PSinDouble (W.VNode 32 [W.VInt 158]),
  checkCase "PCosDouble" A.toPrimitive A.fromPrimitive T.PCosDouble (W.VNode 32 [W.VInt 159]),
  checkCase "PAtan2Double" A.toPrimitive A.fromPrimitive T.PAtan2Double (W.VNode 32 [W.VInt 160]),
  checkCase "PExpDouble" A.toPrimitive A.fromPrimitive T.PExpDouble (W.VNode 32 [W.VInt 161]),
  checkCase "PGpuQuote" A.toPrimitive A.fromPrimitive T.PGpuQuote (W.VNode 32 [W.VInt 162]),
  checkCase "PGpuDeviceNewOrError" A.toPrimitive A.fromPrimitive T.PGpuDeviceNewOrError (W.VNode 32 [W.VInt 163]),
  checkCase "PGpuBufferOrError" A.toPrimitive A.fromPrimitive T.PGpuBufferOrError (W.VNode 32 [W.VInt 164]),
  checkCase "PGpuTextureOrError" A.toPrimitive A.fromPrimitive T.PGpuTextureOrError (W.VNode 32 [W.VInt 165]),
  checkCase "PGpuPipelineOrError" A.toPrimitive A.fromPrimitive T.PGpuPipelineOrError (W.VNode 32 [W.VInt 166]),
  checkCase "PGpuSubmitGraphOrError" A.toPrimitive A.fromPrimitive T.PGpuSubmitGraphOrError (W.VNode 32 [W.VInt 167]),
  checkCase "PGpuReleaseOrError" A.toPrimitive A.fromPrimitive T.PGpuReleaseOrError (W.VNode 32 [W.VInt 168]),
  checkCase "PDecodeImageRgbaOrError" A.toPrimitive A.fromPrimitive T.PDecodeImageRgbaOrError (W.VNode 32 [W.VInt 169])
  ]

graphChecks = [
  \g root -> checkGraph "Star" A.toKind A.fromGraphKind g root (W.VNode 10 []),
  \g root -> checkGraph "KArrow" A.toKind A.fromGraphKind g root (W.VNode 11 [expectKind ((2) * 7 + 1), expectKind ((2) * 7 + 2)]),
  \g root -> checkGraph "Flexible" A.toFlag A.fromGraphFlag g root (W.VNode 12 []),
  \g root -> checkGraph "Rigid" A.toFlag A.fromGraphFlag g root (W.VNode 13 []),
  \g root -> checkGraph "Parameter" A.toField A.fromGraphField g root (W.VNode 20 [expectString ((5) * 7 + 1)]),
  \g root -> checkGraph "Function" A.toField A.fromGraphField g root (W.VNode 21 [expectField ((6) * 7 + 1), expectField ((6) * 7 + 2)]),
  \g root -> checkGraph "Applied" A.toField A.fromGraphField g root (W.VNode 22 [expectString ((7) * 7 + 1), expectList (\z -> expectField (z)) ((7) * 7 + 2)]),
  \g root -> checkGraph "Application" A.toField A.fromGraphField g root (W.VNode 23 [expectField ((8) * 7 + 1), expectField ((8) * 7 + 2)]),
  \g root -> checkGraph "Quantified" A.toField A.fromGraphField g root (W.VNode 24 [expectString ((9) * 7 + 1), expectKind ((9) * 7 + 2), expectField ((9) * 7 + 3)]),
  \g root -> checkGraph "ConstructorDecl" A.toConstructorDecl A.fromGraphConstructorDecl g root (W.VNode 25 [expectString ((10) * 7 + 1), expectList (\z -> expectField (z)) ((10) * 7 + 2)]),
  \g root -> checkGraph "DataDecl" A.toDataDecl A.fromGraphDataDecl g root (W.VNode 26 [expectString ((11) * 7 + 1), expectList (\z -> expectString (z)) ((11) * 7 + 2), expectList (\z -> expectConstructorDecl (z)) ((11) * 7 + 3)]),
  \g root -> checkGraph "DataDeclK" A.toDataDecl A.fromGraphDataDecl g root (W.VNode 27 [expectString ((12) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectKind ((z) * 5 + 2)]) ((12) * 7 + 2), expectList (\z -> expectConstructorDecl (z)) ((12) * 7 + 3)]),
  \g root -> checkGraph "XTyVar" A.toXTyVar A.fromGraphXTyVar g root (W.VNode 30 [expectInt ((13) * 7 + 1)]),
  \g root -> checkGraph "XName" A.toXName A.fromGraphXName g root (W.VNode 31 [expectInt ((14) * 7 + 1), expectString ((14) * 7 + 2)]),
  \g root -> checkGraph "XVar" A.toXType A.fromGraphXType g root (W.VNode 40 [expectXTyVar ((15) * 7 + 1)]),
  \g root -> checkGraph "XBot" A.toXType A.fromGraphXType g root (W.VNode 41 []),
  \g root -> checkGraph "XBotKind" A.toXType A.fromGraphXType g root (W.VNode 42 [expectKind ((17) * 7 + 1)]),
  \g root -> checkGraph "XArrow" A.toXType A.fromGraphXType g root (W.VNode 43 [expectXType ((18) * 7 + 1), expectXType ((18) * 7 + 2)]),
  \g root -> checkGraph "XCon" A.toXType A.fromGraphXType g root (W.VNode 44 [expectString ((19) * 7 + 1), expectList (\z -> expectXType (z)) ((19) * 7 + 2)]),
  \g root -> checkGraph "XApply" A.toXType A.fromGraphXType g root (W.VNode 45 [expectXType ((20) * 7 + 1), expectXType ((20) * 7 + 2)]),
  \g root -> checkGraph "XForall" A.toXType A.fromGraphXType g root (W.VNode 46 [expectXTyVar ((21) * 7 + 1), expectXType ((21) * 7 + 2), expectXType ((21) * 7 + 3)]),
  \g root -> checkGraph "XRefl" A.toXComputation A.fromGraphXComputation g root (W.VNode 50 []),
  \g root -> checkGraph "XBottom" A.toXComputation A.fromGraphXComputation g root (W.VNode 51 [expectXType ((23) * 7 + 1)]),
  \g root -> checkGraph "XHyp" A.toXComputation A.fromGraphXComputation g root (W.VNode 52 [expectXTyVar ((24) * 7 + 1)]),
  \g root -> checkGraph "XInner" A.toXComputation A.fromGraphXComputation g root (W.VNode 53 [expectXComputation ((25) * 7 + 1)]),
  \g root -> checkGraph "XOuter" A.toXComputation A.fromGraphXComputation g root (W.VNode 54 [expectXTyVar ((26) * 7 + 1), expectXComputation ((26) * 7 + 2)]),
  \g root -> checkGraph "XElim" A.toXComputation A.fromGraphXComputation g root (W.VNode 55 []),
  \g root -> checkGraph "XIntro" A.toXComputation A.fromGraphXComputation g root (W.VNode 56 [expectXTyVar ((28) * 7 + 1)]),
  \g root -> checkGraph "XIntroKind" A.toXComputation A.fromGraphXComputation g root (W.VNode 57 [expectXTyVar ((29) * 7 + 1), expectKind ((29) * 7 + 2)]),
  \g root -> checkGraph "XThen" A.toXComputation A.fromGraphXComputation g root (W.VNode 58 [expectXComputation ((30) * 7 + 1), expectXComputation ((30) * 7 + 2)]),
  \g root -> checkGraph "XVarTerm" A.toXTerm A.fromGraphXTerm g root (W.VNode 70 [expectXName ((31) * 7 + 1)]),
  \g root -> checkGraph "XAbs" A.toXTerm A.fromGraphXTerm g root (W.VNode 71 [expectXName ((32) * 7 + 1), expectXType ((32) * 7 + 2), expectXTerm ((32) * 7 + 3)]),
  \g root -> checkGraph "XApp" A.toXTerm A.fromGraphXTerm g root (W.VNode 72 [expectXTerm ((33) * 7 + 1), expectXTerm ((33) * 7 + 2)]),
  \g root -> checkGraph "XTypeAbs" A.toXTerm A.fromGraphXTerm g root (W.VNode 73 [expectXTyVar ((34) * 7 + 1), expectXType ((34) * 7 + 2), expectXTerm ((34) * 7 + 3)]),
  \g root -> checkGraph "XTypeApp" A.toXTerm A.fromGraphXTerm g root (W.VNode 74 [expectXTerm ((35) * 7 + 1), expectXComputation ((35) * 7 + 2)]),
  \g root -> checkGraph "XLet" A.toXTerm A.fromGraphXTerm g root (W.VNode 75 [expectXName ((36) * 7 + 1), expectXTerm ((36) * 7 + 2), expectXTerm ((36) * 7 + 3)]),
  \g root -> checkGraph "XLetRec" A.toXTerm A.fromGraphXTerm g root (W.VNode 76 [expectList (\z -> W.VNode 3 [expectXName ((z) * 5 + 1), expectXType ((z) * 5 + 2), expectXTerm ((z) * 5 + 3)]) ((37) * 7 + 1), expectXTerm ((37) * 7 + 2)]),
  \g root -> checkGraph "XIntTerm" A.toXTerm A.fromGraphXTerm g root (W.VNode 77 [expectInt ((38) * 7 + 1)]),
  \g root -> checkGraph "XDoubleTerm" A.toXTerm A.fromGraphXTerm g root (W.VNode 78 [expectDouble ((39) * 7 + 1)]),
  \g root -> checkGraph "XBoolTerm" A.toXTerm A.fromGraphXTerm g root (W.VNode 79 [expectBool ((40) * 7 + 1)]),
  \g root -> checkGraph "XStringTerm" A.toXTerm A.fromGraphXTerm g root (W.VNode 80 [expectString ((41) * 7 + 1)]),
  \g root -> checkGraph "XPrimitive" A.toXTerm A.fromGraphXTerm g root (W.VNode 81 [expectPrimitive ((42) * 7 + 1), expectList (\z -> expectXType (z)) ((42) * 7 + 2)]),
  \g root -> checkGraph "XConstructor" A.toXTerm A.fromGraphXTerm g root (W.VNode 82 [expectString ((43) * 7 + 1), expectList (\z -> expectXType (z)) ((43) * 7 + 2)]),
  \g root -> checkGraph "XCase" A.toXTerm A.fromGraphXTerm g root (W.VNode 83 [expectXTerm ((44) * 7 + 1), expectXType ((44) * 7 + 2), expectList (\z -> expectXAlternative (z)) ((44) * 7 + 3)]),
  \g root -> checkGraph "XWithData" A.toXTerm A.fromGraphXTerm g root (W.VNode 84 [expectList (\z -> expectDataDecl (z)) ((45) * 7 + 1), expectXTerm ((45) * 7 + 2)]),
  \g root -> checkGraph "XConstructorPattern" A.toXPattern A.fromGraphXPattern g root (W.VNode 90 [expectString ((46) * 7 + 1), expectList (\z -> expectMaybe (\z -> expectXName (z)) (z)) ((46) * 7 + 2)]),
  \g root -> checkGraph "XDefaultPattern" A.toXPattern A.fromGraphXPattern g root (W.VNode 91 [expectMaybe (\z -> expectXName (z)) ((47) * 7 + 1)]),
  \g root -> checkGraph "XAlternative" A.toXAlternative A.fromGraphXAlternative g root (W.VNode 92 [expectXPattern ((48) * 7 + 1), expectXTerm ((48) * 7 + 2)]),
  \g root -> checkGraph "STVar" A.toSType A.fromGraphSType g root (W.VNode 100 [expectString ((49) * 7 + 1)]),
  \g root -> checkGraph "SBottom" A.toSType A.fromGraphSType g root (W.VNode 101 []),
  \g root -> checkGraph "SBottomKind" A.toSType A.fromGraphSType g root (W.VNode 102 [expectKind ((51) * 7 + 1)]),
  \g root -> checkGraph "SArrow" A.toSType A.fromGraphSType g root (W.VNode 103 [expectSType ((52) * 7 + 1), expectSType ((52) * 7 + 2)]),
  \g root -> checkGraph "SCon" A.toSType A.fromGraphSType g root (W.VNode 104 [expectString ((53) * 7 + 1), expectList (\z -> expectSType (z)) ((53) * 7 + 2)]),
  \g root -> checkGraph "STypeApp" A.toSType A.fromGraphSType g root (W.VNode 105 [expectSType ((54) * 7 + 1), expectSType ((54) * 7 + 2)]),
  \g root -> checkGraph "SForall" A.toSType A.fromGraphSType g root (W.VNode 106 [expectFlag ((55) * 7 + 1), expectString ((55) * 7 + 2), expectSType ((55) * 7 + 3), expectSType ((55) * 7 + 4)]),
  \g root -> checkGraph "SQualified" A.toSType A.fromGraphSType g root (W.VNode 107 [expectList (\z -> expectSPredicate (z)) ((56) * 7 + 1), expectSType ((56) * 7 + 2)]),
  \g root -> checkGraph "SAnnotation" A.toSAnnotation A.fromGraphSAnnotation g root (W.VNode 110 [expectList (\z -> expectString (z)) ((57) * 7 + 1), expectSType ((57) * 7 + 2)]),
  \g root -> checkGraph "InferRecursive" A.toRecursiveMode A.fromGraphRecursiveMode g root (W.VNode 111 []),
  \g root -> checkGraph "CheckRecursive" A.toRecursiveMode A.fromGraphRecursiveMode g root (W.VNode 112 [expectSAnnotation ((59) * 7 + 1)]),
  \g root -> checkGraph "SourceSpan" A.toSourceSpan A.fromGraphSourceSpan g root (W.VNode 113 [expectString ((60) * 7 + 1), expectString ((60) * 7 + 2), expectString ((60) * 7 + 3), expectInt ((60) * 7 + 4), expectInt ((60) * 7 + 5), expectInt ((60) * 7 + 6), expectInt ((60) * 7 + 7)]),
  \g root -> checkGraph "ScalarString" A.toSourceString A.fromGraphSourceString g root (W.VNode 114 [expectString ((61) * 7 + 1)]),
  \g root -> checkGraph "CharString" A.toSourceString A.fromGraphSourceString g root (W.VNode 115 [expectList (\z -> expectInt (z)) ((62) * 7 + 1)]),
  \g root -> checkGraph "GivenEvidence" A.toEvidenceRole A.fromGraphEvidenceRole g root (W.VNode 116 []),
  \g root -> checkGraph "SuperclassEvidence" A.toEvidenceRole A.fromGraphEvidenceRole g root (W.VNode 117 []),
  \g root -> checkGraph "InstanceEvidence" A.toEvidenceRole A.fromGraphEvidenceRole g root (W.VNode 118 []),
  \g root -> checkGraph "SVar" A.toSExpr A.fromGraphSExpr g root (W.VNode 120 [expectString ((66) * 7 + 1)]),
  \g root -> checkGraph "SConstructor" A.toSExpr A.fromGraphSExpr g root (W.VNode 121 [expectString ((67) * 7 + 1)]),
  \g root -> checkGraph "SLam" A.toSExpr A.fromGraphSExpr g root (W.VNode 122 [expectString ((68) * 7 + 1), expectMaybe (\z -> expectSAnnotation (z)) ((68) * 7 + 2), expectSExpr ((68) * 7 + 3)]),
  \g root -> checkGraph "SApp" A.toSExpr A.fromGraphSExpr g root (W.VNode 123 [expectSExpr ((69) * 7 + 1), expectSExpr ((69) * 7 + 2)]),
  \g root -> checkGraph "SLet" A.toSExpr A.fromGraphSExpr g root (W.VNode 124 [expectString ((70) * 7 + 1), expectSExpr ((70) * 7 + 2), expectSExpr ((70) * 7 + 3)]),
  \g root -> checkGraph "SAnn" A.toSExpr A.fromGraphSExpr g root (W.VNode 125 [expectSExpr ((71) * 7 + 1), expectSAnnotation ((71) * 7 + 2)]),
  \g root -> checkGraph "SSignature" A.toSExpr A.fromGraphSExpr g root (W.VNode 126 [expectSExpr ((72) * 7 + 1), expectSAnnotation ((72) * 7 + 2)]),
  \g root -> checkGraph "SIntLit" A.toSExpr A.fromGraphSExpr g root (W.VNode 127 [expectInt ((73) * 7 + 1)]),
  \g root -> checkGraph "SDoubleLit" A.toSExpr A.fromGraphSExpr g root (W.VNode 128 [expectDouble ((74) * 7 + 1)]),
  \g root -> checkGraph "SBoolLit" A.toSExpr A.fromGraphSExpr g root (W.VNode 129 [expectBool ((75) * 7 + 1)]),
  \g root -> checkGraph "SStringLit" A.toSExpr A.fromGraphSExpr g root (W.VNode 130 [expectString ((76) * 7 + 1)]),
  \g root -> checkGraph "SPrimitive" A.toSExpr A.fromGraphSExpr g root (W.VNode 131 [expectPrimitive ((77) * 7 + 1)]),
  \g root -> checkGraph "SCase" A.toSExpr A.fromGraphSExpr g root (W.VNode 132 [expectSExpr ((78) * 7 + 1), expectList (\z -> expectSAlternative (z)) ((78) * 7 + 2)]),
  \g root -> checkGraph "SDo" A.toSExpr A.fromGraphSExpr g root (W.VNode 133 [expectList (\z -> expectSStatement (z)) ((79) * 7 + 1), expectSExpr ((79) * 7 + 2)]),
  \g root -> checkGraph "SEquations" A.toSExpr A.fromGraphSExpr g root (W.VNode 134 [expectList (\z -> W.VNode 2 [expectList (\z -> expectSPattern (z)) ((z) * 5 + 1), expectSExpr ((z) * 5 + 2)]) ((80) * 7 + 1)]),
  \g root -> checkGraph "SLetRec" A.toSExpr A.fromGraphSExpr g root (W.VNode 135 [expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectRecursiveMode ((z) * 5 + 2), expectSExpr ((z) * 5 + 3)]) ((81) * 7 + 1), expectSExpr ((81) * 7 + 2)]),
  \g root -> checkGraph "SWanted" A.toSExpr A.fromGraphSExpr g root (W.VNode 136 [expectString ((82) * 7 + 1), expectList (\z -> W.VNode 2 [expectEvidenceRole ((z) * 5 + 1), expectString ((z) * 5 + 2)]) ((82) * 7 + 2)]),
  \g root -> checkGraph "SChecked" A.toSExpr A.fromGraphSExpr g root (W.VNode 137 [expectSType ((83) * 7 + 1), expectSExpr ((83) * 7 + 2)]),
  \g root -> checkGraph "SSourceDefinition" A.toSExpr A.fromGraphSExpr g root (W.VNode 138 [expectSExpr ((84) * 7 + 1)]),
  \g root -> checkGraph "SCallSite" A.toSExpr A.fromGraphSExpr g root (W.VNode 139 [expectString ((85) * 7 + 1), expectSourceSpan ((85) * 7 + 2), expectSExpr ((85) * 7 + 3)]),
  \g root -> checkGraph "SSharedBind" A.toSExpr A.fromGraphSExpr g root (W.VNode 140 [expectSPattern ((86) * 7 + 1), expectSExpr ((86) * 7 + 2), expectSExpr ((86) * 7 + 3), expectSExpr ((86) * 7 + 4), expectSExpr ((86) * 7 + 5)]),
  \g root -> checkGraph "SConstructorPattern" A.toSPattern A.fromGraphSPattern g root (W.VNode 150 [expectString ((87) * 7 + 1), expectList (\z -> expectMaybe (\z -> expectString (z)) (z)) ((87) * 7 + 2)]),
  \g root -> checkGraph "SDefaultPattern" A.toSPattern A.fromGraphSPattern g root (W.VNode 151 [expectMaybe (\z -> expectString (z)) ((88) * 7 + 1)]),
  \g root -> checkGraph "SNestedPattern" A.toSPattern A.fromGraphSPattern g root (W.VNode 152 [expectString ((89) * 7 + 1), expectList (\z -> expectSPattern (z)) ((89) * 7 + 2)]),
  \g root -> checkGraph "SAnnotatedPattern" A.toSPattern A.fromGraphSPattern g root (W.VNode 153 [expectString ((90) * 7 + 1), expectSAnnotation ((90) * 7 + 2)]),
  \g root -> checkGraph "SIntPattern" A.toSPattern A.fromGraphSPattern g root (W.VNode 154 [expectInt ((91) * 7 + 1)]),
  \g root -> checkGraph "SStringPattern" A.toSPattern A.fromGraphSPattern g root (W.VNode 155 [expectString ((92) * 7 + 1)]),
  \g root -> checkGraph "SOverloadedStringPattern" A.toSPattern A.fromGraphSPattern g root (W.VNode 156 [expectSourceString ((93) * 7 + 1), expectString ((93) * 7 + 2), expectString ((93) * 7 + 3)]),
  \g root -> checkGraph "SBoolPattern" A.toSPattern A.fromGraphSPattern g root (W.VNode 157 [expectBool ((94) * 7 + 1)]),
  \g root -> checkGraph "SAsPattern" A.toSPattern A.fromGraphSPattern g root (W.VNode 158 [expectString ((95) * 7 + 1), expectSPattern ((95) * 7 + 2)]),
  \g root -> checkGraph "SLazyPattern" A.toSPattern A.fromGraphSPattern g root (W.VNode 159 [expectSPattern ((96) * 7 + 1)]),
  \g root -> checkGraph "SAlternative" A.toSAlternative A.fromGraphSAlternative g root (W.VNode 160 [expectSPattern ((97) * 7 + 1), expectSExpr ((97) * 7 + 2)]),
  \g root -> checkGraph "SDoBind" A.toSStatement A.fromGraphSStatement g root (W.VNode 161 [expectSPattern ((98) * 7 + 1), expectSExpr ((98) * 7 + 2)]),
  \g root -> checkGraph "SDoThen" A.toSStatement A.fromGraphSStatement g root (W.VNode 162 [expectSExpr ((99) * 7 + 1)]),
  \g root -> checkGraph "SDoLet" A.toSStatement A.fromGraphSStatement g root (W.VNode 163 [expectString ((100) * 7 + 1), expectMaybe (\z -> expectSAnnotation (z)) ((100) * 7 + 2), expectSExpr ((100) * 7 + 3)]),
  \g root -> checkGraph "SDoLetRec" A.toSStatement A.fromGraphSStatement g root (W.VNode 164 [expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectRecursiveMode ((z) * 5 + 2), expectSExpr ((z) * 5 + 3)]) ((101) * 7 + 1)]),
  \g root -> checkGraph "SPredicate" A.toSPredicate A.fromGraphSPredicate g root (W.VNode 170 [expectString ((102) * 7 + 1), expectList (\z -> expectSType (z)) ((102) * 7 + 2)]),
  \g root -> checkGraph "SClassDecl" A.toSClassDecl A.fromGraphSClassDecl g root (W.VNode 171 [expectString ((103) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectKind ((z) * 5 + 2)]) ((103) * 7 + 2), expectList (\z -> expectSPredicate (z)) ((103) * 7 + 3), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSType ((z) * 5 + 2)]) ((103) * 7 + 4)]),
  \g root -> checkGraph "SInstanceDecl" A.toSInstanceDecl A.fromGraphSInstanceDecl g root (W.VNode 172 [expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectKind ((z) * 5 + 2)]) ((104) * 7 + 1), expectList (\z -> expectSPredicate (z)) ((104) * 7 + 2), expectString ((104) * 7 + 3), expectList (\z -> expectSType (z)) ((104) * 7 + 4), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSExpr ((z) * 5 + 2)]) ((104) * 7 + 5)]),
  \g root -> checkGraph "Modules.Value" A.toRole A.fromGraphRole g root (W.VNode 180 []),
  \g root -> checkGraph "Modules.Datatype" A.toRole A.fromGraphRole g root (W.VNode 181 []),
  \g root -> checkGraph "Modules.Class" A.toRole A.fromGraphRole g root (W.VNode 182 []),
  \g root -> checkGraph "Modules.Constructor" A.toRole A.fromGraphRole g root (W.VNode 183 [expectString ((108) * 7 + 1)]),
  \g root -> checkGraph "Modules.Method" A.toRole A.fromGraphRole g root (W.VNode 184 [expectString ((109) * 7 + 1)]),
  \g root -> checkGraph "Modules.BuiltinType" A.toRole A.fromGraphRole g root (W.VNode 185 []),
  \g root -> checkGraph "Modules.Primitive" A.toRole A.fromGraphRole g root (W.VNode 186 [expectPrimitive ((111) * 7 + 1)]),
  \g root -> checkGraph "Modules.Boolean" A.toRole A.fromGraphRole g root (W.VNode 187 [expectBool ((112) * 7 + 1)]),
  \g root -> checkGraph "Modules.ManagedConstraint" A.toRole A.fromGraphRole g root (W.VNode 188 []),
  \g root -> checkGraph "Modules.Entity" A.toEntity A.fromGraphEntity g root (W.VNode 189 [expectString ((114) * 7 + 1), expectString ((114) * 7 + 2), expectRole ((114) * 7 + 3)]),
  \g root -> checkGraph "SharedHaskellV1" A.toSourceSyntax A.fromGraphSourceSyntax g root (W.VNode 201 []),
  \g root -> checkGraph "MetadataSyntax" A.toSourceSyntax A.fromGraphSourceSyntax g root (W.VNode 202 []),
  \g root -> checkGraph "Everything" A.toSelection A.fromGraphSelection g root (W.VNode 203 []),
  \g root -> checkGraph "Only" A.toSelection A.fromGraphSelection g root (W.VNode 204 [expectList (\z -> expectExport (z)) ((118) * 7 + 1)]),
  \g root -> checkGraph "Hiding" A.toSelection A.fromGraphSelection g root (W.VNode 205 [expectList (\z -> expectExport (z)) ((119) * 7 + 1)]),
  \g root -> checkGraph "ExportValue" A.toExport A.fromGraphExport g root (W.VNode 206 [expectString ((120) * 7 + 1)]),
  \g root -> checkGraph "ExportType" A.toExport A.fromGraphExport g root (W.VNode 207 [expectString ((121) * 7 + 1), expectMembers ((121) * 7 + 2)]),
  \g root -> checkGraph "ExportModule" A.toExport A.fromGraphExport g root (W.VNode 208 [expectString ((122) * 7 + 1)]),
  \g root -> checkGraph "Abstract" A.toMembers A.fromGraphMembers g root (W.VNode 209 []),
  \g root -> checkGraph "AllMembers" A.toMembers A.fromGraphMembers g root (W.VNode 210 []),
  \g root -> checkGraph "Members" A.toMembers A.fromGraphMembers g root (W.VNode 211 [expectList (\z -> expectString (z)) ((125) * 7 + 1)]),
  \g root -> checkGraph "Import" A.toImport A.fromGraphImport g root (W.VNode 212 [expectString ((126) * 7 + 1), expectBool ((126) * 7 + 2), expectMaybe (\z -> expectString (z)) ((126) * 7 + 3), expectSelection ((126) * 7 + 4)]),
  \g root -> checkGraph "SourceModule" A.toSourceModule A.fromGraphSourceModule g root (W.VNode 213 [expectString ((127) * 7 + 1), expectMaybe (\z -> expectString (z)) ((127) * 7 + 2), expectMaybe (\z -> expectList (\z -> expectExport (z)) (z)) ((127) * 7 + 3), expectList (\z -> expectImport (z)) ((127) * 7 + 4), expectList (\z -> expectDataDecl (z)) ((127) * 7 + 5), expectList (\z -> expectSClassDecl (z)) ((127) * 7 + 6), expectList (\z -> expectSInstanceDecl (z)) ((127) * 7 + 7), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectMaybe (\z -> expectSAnnotation (z)) ((z) * 5 + 2), expectSExpr ((z) * 5 + 3)]) ((127) * 7 + 8), expectMaybe (\z -> expectSExpr (z)) ((127) * 7 + 9), expectSourceSyntax ((127) * 7 + 10), expectSourceFrontendDecls ((127) * 7 + 11)]),
  \g root -> checkGraph "SProgram" A.toSProgram A.fromGraphSProgram g root (W.VNode 214 [expectList (\z -> expectDataDecl (z)) ((128) * 7 + 1), expectSExpr ((128) * 7 + 2)]),
  \g root -> checkGraph "SClassProgram" A.toSProgram A.fromGraphSProgram g root (W.VNode 215 [expectList (\z -> expectDataDecl (z)) ((129) * 7 + 1), expectList (\z -> expectSClassDecl (z)) ((129) * 7 + 2), expectList (\z -> expectSInstanceDecl (z)) ((129) * 7 + 3), expectSExpr ((129) * 7 + 4)]),
  \g root -> checkGraph "Separate.UnitInterface" A.toUnitInterface A.fromGraphUnitInterface g root (W.VNode 240 [expectString ((130) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2)]) ((130) * 7 + 2), expectList (\z -> expectEntity (z)) ((130) * 7 + 3), expectList (\z -> expectDataDecl (z)) ((130) * 7 + 4), expectList (\z -> expectSClassDecl (z)) ((130) * 7 + 5), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectInterfaceInstance ((z) * 5 + 2)]) ((130) * 7 + 6), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectXType ((z) * 5 + 2)]) ((130) * 7 + 7), expectString ((130) * 7 + 8)]),
  \g root -> checkGraph "CrateInterfaceFields" A.toCrateInterfaceFields A.fromGraphCrateInterfaceFields g root (W.VNode 242 [expectString ((131) * 7 + 1), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((131) * 7 + 2), expectList (\z -> expectString (z)) ((131) * 7 + 3), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> expectEntity (z)) ((z) * 5 + 2)]) ((131) * 7 + 4), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> expectString (z)) ((z) * 5 + 2)]) ((131) * 7 + 5), expectList (\z -> expectDataDecl (z)) ((131) * 7 + 6), expectList (\z -> expectSClassDecl (z)) ((131) * 7 + 7), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectInterfaceInstance ((z) * 5 + 2)]) ((131) * 7 + 8), expectList (\z -> expectDataDecl (z)) ((131) * 7 + 9), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectXType ((z) * 5 + 2)]) ((131) * 7 + 10), expectString ((131) * 7 + 11), expectString ((131) * 7 + 12), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectBool ((z) * 5 + 2)]) ((131) * 7 + 13), expectFrontendMetadata ((131) * 7 + 14)]),
  \g root -> checkGraph "CrateObjectFields" A.toCrateObjectFields A.fromGraphCrateObjectFields g root (W.VNode 243 [expectBool ((132) * 7 + 1), expectCrateInterfaceFields ((132) * 7 + 2), expectList (\z -> expectRawUnitObject (z)) ((132) * 7 + 3)]),
  \g root -> checkGraph "MlfHaskellV1" A.toSourceSyntax A.fromGraphSourceSyntax g root (W.VNode 216 []),
  \g root -> checkGraph "InfixLeft" A.toFixity A.fromGraphFixity g root (W.VNode 221 [expectInt ((134) * 7 + 1)]),
  \g root -> checkGraph "InfixRight" A.toFixity A.fromGraphFixity g root (W.VNode 222 [expectInt ((135) * 7 + 1)]),
  \g root -> checkGraph "InfixNone" A.toFixity A.fromGraphFixity g root (W.VNode 223 [expectInt ((136) * 7 + 1)]),
  \g root -> checkGraph "TypeSynonymDecl" A.toTypeSynonymDecl A.fromGraphTypeSynonymDecl g root (W.VNode 224 [expectString ((137) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectKind ((z) * 5 + 2)]) ((137) * 7 + 2), expectSType ((137) * 7 + 3)]),
  \g root -> checkGraph "SInfixItem" A.toSInfixItem A.fromGraphSInfixItem g root (W.VNode 225 [expectString ((138) * 7 + 1), expectBool ((138) * 7 + 2), expectMaybe (\z -> expectSourceSpan (z)) ((138) * 7 + 3)]),
  \g root -> checkGraph "FixityDecl" A.toFixityDecl A.fromGraphFixityDecl g root (W.VNode 226 [expectFixity ((139) * 7 + 1), expectList (\z -> expectString (z)) ((139) * 7 + 2)]),
  \g root -> checkGraph "RecordFieldDecl" A.toRecordFieldDecl A.fromGraphRecordFieldDecl g root (W.VNode 227 [expectString ((140) * 7 + 1), expectString ((140) * 7 + 2), expectList (\z -> expectString (z)) ((140) * 7 + 3)]),
  \g root -> checkGraph "SourceFrontendDecls" A.toSourceFrontendDecls A.fromGraphSourceFrontendDecls g root (W.VNode 228 [expectList (\z -> expectFixityDecl (z)) ((141) * 7 + 1), expectList (\z -> expectTypeSynonymDecl (z)) ((141) * 7 + 2), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2)]) ((141) * 7 + 3), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> expectBool (z)) ((z) * 5 + 2)]) ((141) * 7 + 4), expectList (\z -> expectRecordFieldDecl (z)) ((141) * 7 + 5), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectSExpr ((z) * 5 + 3)]) ((141) * 7 + 6), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> W.VNode 2 [expectList (\z -> expectInt (z)) ((z) * 5 + 1), expectList (\z -> expectInt (z)) ((z) * 5 + 2)]) ((z) * 5 + 2)]) ((141) * 7 + 7), expectBool ((141) * 7 + 8)]),
  \g root -> checkGraph "Modules.FrontendMetadata" A.toFrontendMetadata A.fromGraphFrontendMetadata g root (W.VNode 220 [expectList (\z -> W.VNode 2 [expectEntity ((z) * 5 + 1), expectFixity ((z) * 5 + 2)]) ((142) * 7 + 1), expectList (\z -> expectTypeSynonymDecl (z)) ((142) * 7 + 2), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((142) * 7 + 3), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectList (\z -> expectString (z)) ((z) * 5 + 3)]) ((142) * 7 + 4), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectString ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((142) * 7 + 5), expectList (\z -> W.VNode 3 [expectString ((z) * 5 + 1), expectList (\z -> expectBool (z)) ((z) * 5 + 2), expectString ((z) * 5 + 3)]) ((142) * 7 + 6), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectList (\z -> W.VNode 2 [expectList (\z -> expectInt (z)) ((z) * 5 + 1), expectList (\z -> expectInt (z)) ((z) * 5 + 2)]) ((z) * 5 + 2)]) ((142) * 7 + 7)]),
  \g root -> checkGraph "SInfixChain" A.toSExpr A.fromGraphSExpr g root (W.VNode 141 [expectSExpr ((143) * 7 + 1), expectList (\z -> W.VNode 2 [expectSInfixItem ((z) * 5 + 1), expectSExpr ((z) * 5 + 2)]) ((143) * 7 + 2)]),
  \g root -> checkGraph "SLeftSection" A.toSExpr A.fromGraphSExpr g root (W.VNode 142 [expectSExpr ((144) * 7 + 1), expectSInfixItem ((144) * 7 + 2)]),
  \g root -> checkGraph "SRightSection" A.toSExpr A.fromGraphSExpr g root (W.VNode 143 [expectSInfixItem ((145) * 7 + 1), expectSExpr ((145) * 7 + 2)]),
  \g root -> checkGraph "SUnaryNeg" A.toSExpr A.fromGraphSExpr g root (W.VNode 144 [expectSExpr ((146) * 7 + 1)]),
  \g root -> checkGraph "SRecordConstruct" A.toSExpr A.fromGraphSExpr g root (W.VNode 145 [expectString ((147) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSExpr ((z) * 5 + 2)]) ((147) * 7 + 2)]),
  \g root -> checkGraph "SRecordUpdate" A.toSExpr A.fromGraphSExpr g root (W.VNode 146 [expectSExpr ((148) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSExpr ((z) * 5 + 2)]) ((148) * 7 + 2)]),
  \g root -> checkGraph "SGuard" A.toSExpr A.fromGraphSExpr g root (W.VNode 147 [expectSExpr ((149) * 7 + 1), expectSExpr ((149) * 7 + 2), expectSExpr ((149) * 7 + 3)]),
  \g root -> checkGraph "SGuardFail" A.toSExpr A.fromGraphSExpr g root (W.VNode 148 []),
  \g root -> checkGraph "SFixityScope" A.toSExpr A.fromGraphSExpr g root (W.VNode 149 [expectList (\z -> expectFixityDecl (z)) ((151) * 7 + 1), expectSExpr ((151) * 7 + 2)]),
  \g root -> checkGraph "SInfixPatternChain" A.toSPattern A.fromGraphSPattern g root (W.VNode 165 [expectSPattern ((152) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSPattern ((z) * 5 + 2)]) ((152) * 7 + 2)]),
  \g root -> checkGraph "SRecordPattern" A.toSPattern A.fromGraphSPattern g root (W.VNode 166 [expectString ((153) * 7 + 1), expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectSPattern ((z) * 5 + 2)]) ((153) * 7 + 2)]),
  \g root -> checkGraph "Modules.TypeSynonym" A.toRole A.fromGraphRole g root (W.VNode 190 []),
  \g root -> checkGraph "Modules.FieldSelector" A.toRole A.fromGraphRole g root (W.VNode 191 [expectString ((155) * 7 + 1)]),
  \g root -> checkGraph "SQuantifiedPredicate" A.toSPredicate A.fromGraphSPredicate g root (W.VNode 174 [expectList (\z -> W.VNode 2 [expectString ((z) * 5 + 1), expectMaybe (\z -> expectKind (z)) ((z) * 5 + 2)]) ((156) * 7 + 1), expectList (\z -> expectSPredicate (z)) ((156) * 7 + 2), expectString ((156) * 7 + 3), expectList (\z -> expectSType (z)) ((156) * 7 + 4)]),
  \g root -> checkGraph "PIOReturn" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 0]),
  \g root -> checkGraph "PIOBind" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 1]),
  \g root -> checkGraph "PPutStr" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 2]),
  \g root -> checkGraph "PPutStrLn" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 3]),
  \g root -> checkGraph "PGetLine" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 4]),
  \g root -> checkGraph "PPrintInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 5]),
  \g root -> checkGraph "PConcatString" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 6]),
  \g root -> checkGraph "PShowInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 7]),
  \g root -> checkGraph "PAddInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 8]),
  \g root -> checkGraph "PSubInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 9]),
  \g root -> checkGraph "PEqInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 10]),
  \g root -> checkGraph "PLtInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 11]),
  \g root -> checkGraph "PEqString" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 12]),
  \g root -> checkGraph "PIfThenElse" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 13]),
  \g root -> checkGraph "PMulInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 14]),
  \g root -> checkGraph "PQuotInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 15]),
  \g root -> checkGraph "PRemInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 16]),
  \g root -> checkGraph "PReadInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 17]),
  \g root -> checkGraph "PAddDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 18]),
  \g root -> checkGraph "PSubDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 19]),
  \g root -> checkGraph "PMulDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 20]),
  \g root -> checkGraph "PDivDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 21]),
  \g root -> checkGraph "PSqrtDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 22]),
  \g root -> checkGraph "PEqDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 23]),
  \g root -> checkGraph "PLtDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 24]),
  \g root -> checkGraph "PIntToDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 25]),
  \g root -> checkGraph "PFormatDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 26]),
  \g root -> checkGraph "PNewIntArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 27]),
  \g root -> checkGraph "PReadIntArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 28]),
  \g root -> checkGraph "PWriteIntArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 29]),
  \g root -> checkGraph "PLengthIntArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 30]),
  \g root -> checkGraph "PNewDoubleArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 31]),
  \g root -> checkGraph "PReadDoubleArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 32]),
  \g root -> checkGraph "PWriteDoubleArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 33]),
  \g root -> checkGraph "PLengthDoubleArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 34]),
  \g root -> checkGraph "PNewByteArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 35]),
  \g root -> checkGraph "PReadByteArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 36]),
  \g root -> checkGraph "PWriteByteArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 37]),
  \g root -> checkGraph "PLengthByteArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 38]),
  \g root -> checkGraph "PByteArrayFromString" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 39]),
  \g root -> checkGraph "PPutBytes" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 40]),
  \g root -> checkGraph "PGetByteLine" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 41]),
  \g root -> checkGraph "PNewIntTable" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 42]),
  \g root -> checkGraph "PReadIntTable" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 43]),
  \g root -> checkGraph "PWriteIntTable" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 44]),
  \g root -> checkGraph "PAndInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 45]),
  \g root -> checkGraph "PStringLength" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 46]),
  \g root -> checkGraph "PStringCodeAt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 47]),
  \g root -> checkGraph "PStringSlice" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 48]),
  \g root -> checkGraph "PStringFromCode" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 49]),
  \g root -> checkGraph "PCompareString" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 50]),
  \g root -> checkGraph "PReadDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 51]),
  \g root -> checkGraph "PDoubleToBits" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 52]),
  \g root -> checkGraph "PDoubleFromBits" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 53]),
  \g root -> checkGraph "PSeq" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 54]),
  \g root -> checkGraph "PPanic" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 55]),
  \g root -> checkGraph "PReadFile" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 56]),
  \g root -> checkGraph "PWriteFile" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 57]),
  \g root -> checkGraph "PFileExists" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 58]),
  \g root -> checkGraph "PCanonicalPath" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 59]),
  \g root -> checkGraph "PGetArgCount" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 60]),
  \g root -> checkGraph "PGetArg" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 61]),
  \g root -> checkGraph "PPutErr" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 62]),
  \g root -> checkGraph "PExitWith" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 63]),
  \g root -> checkGraph "PGetExecutablePath" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 64]),
  \g root -> checkGraph "PGetContents" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 65]),
  \g root -> checkGraph "PSTReturn" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 66]),
  \g root -> checkGraph "PSTBind" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 67]),
  \g root -> checkGraph "PRunST" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 68]),
  \g root -> checkGraph "PNewSTArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 69]),
  \g root -> checkGraph "PReadSTArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 70]),
  \g root -> checkGraph "PWriteSTArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 71]),
  \g root -> checkGraph "PLengthSTArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 72]),
  \g root -> checkGraph "PGetEnv" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 73]),
  \g root -> checkGraph "PSetEnv" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 74]),
  \g root -> checkGraph "PUnsetEnv" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 75]),
  \g root -> checkGraph "PRunProcess" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 76]),
  \g root -> checkGraph "PListDirectory" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 77]),
  \g root -> checkGraph "PDirectoryExists" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 78]),
  \g root -> checkGraph "PFileDigest" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 79]),
  \g root -> checkGraph "PAcquireFileLock" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 80]),
  \g root -> checkGraph "PReleaseFileLock" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 81]),
  \g root -> checkGraph "PProcessSupervisor" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 82]),
  \g root -> checkGraph "PAsyncScopeNew" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 83]),
  \g root -> checkGraph "PAsyncScopeClose" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 84]),
  \g root -> checkGraph "PAsyncNewCompletion" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 85]),
  \g root -> checkGraph "PAsyncResolveCompletion" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 86]),
  \g root -> checkGraph "PAsyncReadCompletion" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 87]),
  \g root -> checkGraph "PAsyncSubscribeCompletion" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 88]),
  \g root -> checkGraph "PAsyncSubscriptionStatus" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 89]),
  \g root -> checkGraph "PAsyncCancelSubscription" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 90]),
  \g root -> checkGraph "PAsyncStep" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 91]),
  \g root -> checkGraph "PAsyncEnqueue" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 92]),
  \g root -> checkGraph "PAsyncDelay" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 93]),
  \g root -> checkGraph "PAsyncWait" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 94]),
  \g root -> checkGraph "PTextToChars" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 95]),
  \g root -> checkGraph "PTextFromChars" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 96]),
  \g root -> checkGraph "PCharCode" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 97]),
  \g root -> checkGraph "PCharFromCode" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 98]),
  \g root -> checkGraph "PUserError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 99]),
  \g root -> checkGraph "PIOError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 100]),
  \g root -> checkGraph "PCatchIOError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 101]),
  \g root -> checkGraph "PIOErrorString" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 102]),
  \g root -> checkGraph "PEmptyCallStack" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 103]),
  \g root -> checkGraph "PPushCallStack" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 104]),
  \g root -> checkGraph "PPrettyCallStack" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 105]),
  \g root -> checkGraph "PIOErrorWithStack" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 106]),
  \g root -> checkGraph "PConcatStringList" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 107]),
  \g root -> checkGraph "POrInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 108]),
  \g root -> checkGraph "PXorInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 109]),
  \g root -> checkGraph "PShiftLInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 110]),
  \g root -> checkGraph "PShiftRInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 111]),
  \g root -> checkGraph "PUnsignedShiftRInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 112]),
  \g root -> checkGraph "PCountLeadingZerosInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 113]),
  \g root -> checkGraph "PCountTrailingZerosInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 114]),
  \g root -> checkGraph "PPopCountInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 115]),
  \g root -> checkGraph "PIntToInteger" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 116]),
  \g root -> checkGraph "PIntegerToInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 117]),
  \g root -> checkGraph "PAddInteger" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 118]),
  \g root -> checkGraph "PSubInteger" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 119]),
  \g root -> checkGraph "PMulInteger" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 120]),
  \g root -> checkGraph "PQuotInteger" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 121]),
  \g root -> checkGraph "PRemInteger" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 122]),
  \g root -> checkGraph "PEqInteger" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 123]),
  \g root -> checkGraph "PLtInteger" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 124]),
  \g root -> checkGraph "PShowInteger" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 125]),
  \g root -> checkGraph "PReadInteger" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 126]),
  \g root -> checkGraph "PIntegerToDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 127]),
  \g root -> checkGraph "PUnsignedLtInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 128]),
  \g root -> checkGraph "PReadByteFileOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 129]),
  \g root -> checkGraph "PWriteByteFileOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 130]),
  \g root -> checkGraph "PByteArrayDigest" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 131]),
  \g root -> checkGraph "PFreezeSTArray" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 132]),
  \g root -> checkGraph "PSTToIO" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 133]),
  \g root -> checkGraph "PByteArrayCRC32" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 134]),
  \g root -> checkGraph "PPackStringFields" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 135]),
  \g root -> checkGraph "PStringUtf8Length" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 136]),
  \g root -> checkGraph "PByteArrayEqual" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 137]),
  \g root -> checkGraph "POpenByteReaderOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 138]),
  \g root -> checkGraph "PReadByteRangeOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 139]),
  \g root -> checkGraph "POpenByteWriterOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 140]),
  \g root -> checkGraph "PWriteByteSliceOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 141]),
  \g root -> checkGraph "PCloseByteHandleOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 142]),
  \g root -> checkGraph "PSha256StartOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 143]),
  \g root -> checkGraph "PSha256FeedOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 144]),
  \g root -> checkGraph "PSha256FeedByteBufOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 145]),
  \g root -> checkGraph "PSha256FinishOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 146]),
  \g root -> checkGraph "PSha256Abort" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 147]),
  \g root -> checkGraph "PNewByteBufOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 148]),
  \g root -> checkGraph "PByteBufPutU8" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 149]),
  \g root -> checkGraph "PByteBufPutVarInt" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 150]),
  \g root -> checkGraph "PByteBufPutUtf8" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 151]),
  \g root -> checkGraph "PByteBufPutSlice" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 152]),
  \g root -> checkGraph "PByteBufLengthOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 153]),
  \g root -> checkGraph "PByteBufFinishOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 154]),
  \g root -> checkGraph "PByteBufAbort" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 155]),
  \g root -> checkGraph "PWriteByteBufOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 156]),
  \g root -> checkGraph "PCopyByteArraySliceOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 157]),
  \g root -> checkGraph "PSinDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 158]),
  \g root -> checkGraph "PCosDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 159]),
  \g root -> checkGraph "PAtan2Double" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 160]),
  \g root -> checkGraph "PExpDouble" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 161]),
  \g root -> checkGraph "PGpuQuote" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 162]),
  \g root -> checkGraph "PGpuDeviceNewOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 163]),
  \g root -> checkGraph "PGpuBufferOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 164]),
  \g root -> checkGraph "PGpuTextureOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 165]),
  \g root -> checkGraph "PGpuPipelineOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 166]),
  \g root -> checkGraph "PGpuSubmitGraphOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 167]),
  \g root -> checkGraph "PGpuReleaseOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 168]),
  \g root -> checkGraph "PDecodeImageRgbaOrError" A.toPrimitive A.fromGraphPrimitive g root (W.VNode 32 [W.VInt 169])
  ]

checkGraph label encode decode graph root expected = do
  restored <- expect (label ++ " graph decode") (decode graph root)
  need (label ++ " graph typed semantics") (same (encode restored) expected)
  let malformed = [W.VBits 0,W.VNode 2147483647 []] ++ case expected of
        W.VNode tag children -> frontendTruncations tag children ++ [W.VNode tag (children ++ [W.VInt 0])] ++ case children of
          [] -> []
          _:rest -> [W.VNode tag rest,W.VNode tag (W.VNode 2147483647 []:rest)]
        _ -> []
  badBytes <- W.encode W.defaultLimits 7 malformed >>= expect "malformed typed shapes are valid wire"
  badGraph <- W.decodeGraph W.defaultLimits 7 badBytes >>= expect "malformed typed graph wire"
  forM_ (W.graphRoots badGraph) (\index -> reject (label ++ " Graph shape rejection") (decode badGraph index))

graphConstructorTests bytes = do
  graph <- W.decodeGraph W.defaultLimits 7 bytes >>= expect "whole constructor graph"
  need "all constructor graph roots" (length (W.graphRoots graph) == length graphChecks)
  zipWithM_ (\check root -> check graph root) graphChecks (W.graphRoots graph)
  reject "negative graph index" (W.lookupGraphNode graph (-1))
  reject "out-of-range graph index" (W.lookupGraphNode graph 2147483647)

-- Hand-authored semantic edges beyond the generated closed-shape inventory.
scalarRoots = map W.VInt [-9223372036854775808,-65536,-129,-128,-1,0,1,63,64,127,128,65535,9223372036854775807]
  ++ map W.VBits [0,-9223372036854775808,1,4503599627370495,4503599627370496,4607182418800017408,9218868437227405311,9218868437227405312,-4503599627370496,9221120237041090561,9218868437227405313,-2251799813685247]
  ++ map (W.VText . B.literal) ["","\NUL","ASCII","α😀","\x7f\x80\x7ff\x800\xd7ff\xe000\xffff\x10000\x10ffff","a\NULb"]
sharedLeaf = W.VNode 31 [W.VInt (-7),W.VText "same hint\NUL😀"]
sharedRoots = [W.VNode 70 [sharedLeaf],W.VNode 72 [sharedLeaf,sharedLeaf],W.VNode 72 [sharedLeaf,sharedLeaf],W.VText "same hint\NUL😀"]

-- A representation is metadata, never a class premise. Keep the ordinary
-- tree and byte stream frozen, even when a via instance has the same head.
originChecks = do
  let a = T.STVar "a"
      real = T.SPredicate "C" [a]
      via n = T.SCon n [a]
      origin n = T.SPredicate "$MLF.DerivingVia" [via n]
      derived = T.SPredicate "$MLF.Derived" []
      inst ps = T.SInstanceDecl [("a",T.Star)] ps "C" [via "N"] [("m",T.SStringLit "source")]
      plain = inst [real]
      adapter n = inst [origin n,real]
      unit i = U.UnitInterface "Provider" [] [] [] [] [("method",i)] [] "object"
      identity i = CrateArtifact.instanceName "Library" "Provider" i
      iface i = CrateArtifact.CrateInterface "Library" [] ["Provider"] [] [] [] []
                  [("same-key",U.stripInstance i)] [] [] "" "same-object" [] M.emptyFrontendMetadata
      fields ps = [W.VNode 1 [W.VNode 2 [W.VText "a",W.VNode 10 []]],
                   W.VNode 1 (map A.toSPredicate ps), W.VText "C",
                   W.VNode 1 [A.toSType (via "N")],W.VNode 1 [W.VText "m"]]
      extra = [A.toSType (via "B")]
      actual i = A.toInterfaceInstance i
      expected = W.VNode 175 (fields [real] ++ extra)
  need "ordinary tag and fields" (same (actual plain) (W.VNode 173 (fields [real])))
  need "via separate sixth field" (same (actual (inst [origin "B",derived,real])) expected)
  forM_ [plain,adapter "B",adapter "D"] $ \i -> do
    back <- expect "metadata binary" (A.fromInterfaceInstance (actual i))
    need "metadata roundtrip" (same (A.toSInstanceDecl back) (A.toSInstanceDecl (U.stripInstance i)))
    let encoded = U.encodeInterface (unit i)
    roundtrip <- expect "metadata text" (U.decodeInterface encoded)
    need "metadata text roundtrip" (encoded == U.encodeInterface roundtrip)
    let task = Storage.V2Instance i
    bounds <- expect "render reservation" (Storage.v2Measure 100000 100000 task)
    (_, buffer) <- expect "render instance" (Storage.v2Evaluate False True bounds task)
    need "render instance matches canonical text" (Storage.v2FinishBuffer buffer == U.prettyInstance i)
  forM_ [(plain,adapter "B"),(adapter "B",adapter "D")] $ \(x,y) -> do
    need "distinct dictionary names" (identity x /= identity y)
    need "semantic cache split" (CrateArtifact.semanticFingerprint (iface x) /= CrateArtifact.semanticFingerprint (iface y))
    need "typed interface equality" (not (CrateArtifact.sameAdmittedInterface (iface x) (iface y)))
  forM_ [origin "B",derived,T.SPredicate "$MLF.DerivingVia" []] $ \p -> do
    let source = inst [p,real]
    restored <- expect "lossless source origin" (A.fromSInstanceDecl (A.toSInstanceDecl source))
    need "source tag 172 preserves origins and method bodies" (same (A.toSInstanceDecl restored) (A.toSInstanceDecl source))
    let nested = T.SQualified [p] a
        quantified = T.SQuantifiedPredicate [("b",T.Just T.Star)] [p] "C" [a]
        badClass = T.SClassDecl "D" [] [quantified] []
        badUnit = U.UnitInterface "Provider" [] [] [] [badClass] [] [] "object"
    reject "interface class premise" (A.fromUnitInterface (A.toUnitInterface badUnit))
    reject "nested interface premise" (A.fromInterfaceInstance (W.VNode 173 (fields [T.SPredicate "C" [nested]])))
    reject "qualified representation" (A.fromInterfaceInstance (W.VNode 175 (fields [real] ++ [A.toSType nested])))
    reject "origin in tag 173" (A.fromInterfaceInstance (W.VNode 173 (fields [p])))
    reject "origin in tag 175 context" (A.fromInterfaceInstance (W.VNode 175 (fields [p] ++ extra)))
    reject "origin in superclass" (U.admitInterfaceQuantifiedPredicates [T.SClassDecl "C" [] [p] []] [])
    reject "origin in qualified type" (U.admitQuantifiedInterfaceSurface (T.SQualified [p] a))
  reject "tag 175 outside an instance" (A.fromSPredicate expected)
  forM_ [[derived],[real,origin "B"],[origin "B",origin "D"],[T.SPredicate "$MLF.DerivingVia" []],
         [T.SPredicate "$MLF.DerivingVia" [T.SQualified [real] a]]] $ \ps -> do
    reject "instance prefix" (U.admitInterfaceQuantifiedPredicates [] [("i",inst ps)])
    reject "binary instance prefix" (Storage.admitUnitSignatures (unit (inst ps)))
  declarationOriginChecks

-- Independent DC v2 frames use the same symbol table and depth accounting
-- as production but choose the predicate tags and positions explicitly.
declarationOriginChecks = do
  budget <- expect "budget" (AT.start W.defaultLimits 268435456)
  let word = AT.putWord
      name = AT.putSymbol
      put xs out = foldl (>>=) (pure out) xs
      zero n = replicate n (word 0)
      arg = [word 100,name "a"]
      predTag n = arg ++ [word 170,word 1,name n,word 0]
      viaTag = arg ++ [word 175,word 0]
      frame steps = AT.writeLinear budget (put (map word [68,67,2,0] ++ steps ++ zero 8)) >>= expect "DC fixture"
      instanceFrame ps = frame ([word 0,word 1,name "i",word 0,word (fromIntegral (length ps))] ++
                                 concat ps ++ [name "C",word 1] ++ arg ++ [word 0,word 0])
      ordinary = predTag "C"
      ctx = T.SPredicate "C" [T.STVar "a"]
      origin = T.SPredicate "$MLF.DerivingVia" [T.STVar "a"]
      dc ps = DC.Declarations [] [] [DC.InstanceHead "i" [] ps "C" [T.STVar "a"] []] [] M.emptyFrontendMetadata
  forM_ [([ordinary],[ctx]),([viaTag,ordinary],[origin,ctx])] $ \(raw,ps) -> do
    (bytes,_) <- instanceFrame raw
    (encoded,_) <- DC.encode budget (dc ps) >>= expect "DC encode"
    expected <- byteList bytes
    byteList encoded >>= need "DC exact bytes" . (==expected)
    (decoded,_) <- DC.decode budget bytes >>= expect "DC decode"
    (again,_) <- DC.encode budget decoded >>= expect "DC reencode"
    byteList again >>= need "DC roundtrip" . (==expected)
  forM_ [[viaTag,viaTag],[ordinary,viaTag],[predTag "$MLF.DerivingVia"],[predTag "$MLF.Derived"]] $ \ps -> do
    (bad,_) <- instanceFrame ps
    DC.decode budget bad >>= reject "DC forged or misplaced origin"
  (bad,_) <- frame ([word 1,name "D",word 0,word 1] ++ viaTag ++ [word 0,word 0])
  DC.decode budget bad >>= reject "DC origin in superclass"

semanticEdges directory = do
  originChecks
  forM_ [-9223372036854775808,-1,0,1,9223372036854775807] $ \x -> do
    restored <- expect "Int64 boundary" (A.fromInt (A.toInt x)); need "Int64 exact" (restored == x)
    let name = T.XName x "full hint\NULα😀"
    decoded <- expect "full name" (A.fromXName (A.toXName name))
    case decoded of T.XName identity hint -> need "name identity and hint exact" (identity == x && hint == "full hint\NULα😀")
  forM_ [0,-9223372036854775808,1,4503599627370495,4503599627370496,9218868437227405311,9218868437227405312,-4503599627370496,9221120237041090561,9218868437227405313,-2251799813685247] $ \bits -> do
    value <- expect "IEEE decode" (A.fromDouble (W.VBits bits))
    need "IEEE exact signed bits; not numeric equality" (P.doubleToBits value == bits && same (A.toDouble value) (W.VBits bits))
    term <- expect "IEEE term decode" (A.fromXTerm (W.VNode 78 [W.VBits bits]))
    case term of T.XDoubleTerm d -> need "IEEE term exact" (P.doubleToBits d == bits); _ -> error "IEEE wrong constructor"
  forM_ [-1,170,2147483647] $ \code -> do
    let value=W.VNode 32 [W.VInt code]
    reject "unknown primitive ABI code" (A.fromPrimitive value)
    bytes <- W.encode W.defaultLimits 7 [value] >>= expect "unknown primitive is valid wire"
    graph <- W.decodeGraph W.defaultLimits 7 bytes >>= expect "unknown primitive graph"
    case W.graphRoots graph of
      [root] -> reject "unknown primitive Graph ABI code" (A.fromGraphPrimitive graph root)
      _ -> error "unknown primitive root inventory"
  reject "primitive wrong scalar" (A.fromPrimitive (W.VNode 32 [W.VBits 0]))
  need "empty Maybe" (same (A.toMaybe A.toInt T.Nothing) (W.VNode 4 []))
  need "present Maybe" (same (A.toMaybe A.toInt (T.Just 42)) (W.VNode 5 [W.VInt 42]))
  need "list order and duplicates" (same (A.toList A.toInt [2,1,2]) (W.VNode 1 [W.VInt 2,W.VInt 1,W.VInt 2]))
  _ <- checkCase "raw UnitObject" A.toRawUnitObject A.fromRawUnitObject (sampleRawUnitObject 31) (expectRawUnitObject 31)
  raw <- expect "raw unit decoder" (A.fromRawUnitObject (expectRawUnitObject 31))
  case raw of U.UnitObject _ _ -> pure (); U.CheckedUnitObject _ _ -> error "deserialized checked evidence"
  iface <- expect "interface old semantic roundtrip" (A.fromUnitInterface (A.toUnitInterface (sampleUnitInterface 31)))
  need "old interface meaning retained" (U.encodeInterface iface == U.encodeInterface (sampleUnitInterface 31))
  let original = sampleInterfaceInstance 45
  metadata <- expect "interface metadata" (A.fromInterfaceInstance (A.toInterfaceInstance original))
  need "interface body stripping matches existing contract" (same (A.toSInstanceDecl metadata) (A.toSInstanceDecl (U.stripInstance original)))
  full <- expect "full source instance" (A.fromSInstanceDecl (A.toSInstanceDecl original))
  need "full source method bodies survive" (same (A.toSInstanceDecl full) (A.toSInstanceDecl original))
  reject "fullsource tag not interface metadata" (A.fromInterfaceInstance (A.toSInstanceDecl original))
  reject "interface metadata tag not fullsource" (A.fromSInstanceDecl (A.toInterfaceInstance original))
  -- This is a structural round trip, not crate admission. The production
  -- reader must reject a set bit even when the rest of the object is valid.
  forM_ [False,True] $ \reserved -> do
    let value = A.CrateObjectFields reserved (sampleCrateInterfaceFields 9) [sampleRawUnitObject 1,sampleRawUnitObject 2]
    restored <- expect "raw crate mode bit" (A.fromCrateObjectFields (A.toCrateObjectFields value))
    case restored of A.CrateObjectFields actual _ _ -> need "raw crate bit exact" (actual == reserved)
  let ds = [sampleDataDecl 1,sampleDataDecl 2,sampleDataDecl 1]
  context <- expect "data context" (A.fromDataContext (A.toDataContext ds))
  need "context order and duplicates" (same (A.toDataContext context) (W.VNode 244 [W.VNode 1 (map A.toDataDecl ds)]))
  contextBytes <- W.encode W.defaultLimits 1 [A.toDataContext ds] >>= expect "DataContext schema1 encode"
  contextGraph <- W.decodeGraph W.defaultLimits 1 contextBytes >>= expect "DataContext schema1 Graph"
  case W.graphRoots contextGraph of
    [root] -> do
      restored <- expect "Graph DataContext typed adapter" (A.fromGraphDataContext contextGraph root)
      need "Graph DataContext order and duplicates" (same (A.toDataContext restored) (A.toDataContext ds))
    _ -> error "DataContext one-root family contract"

  -- Invalid Unicode is never normalized to replacement characters.
  forM_ [0xd800,0xdfff] $ \point -> do
    result <- try (evaluate (B.literal [toEnum point])) :: IO (Either B.HostError P.String)
    case result of
      Left (B.HostError message) -> need "surrogate rejected at existing scalar constructor" (message == "invalid Unicode scalar")
      Right _ -> error "surrogate scalar constructed"
  wireCheck (directory ++ "/scalars.bin") scalarRoots
  scalarBytes <- readBounded (directory ++ "/scalars.bin")
  scalarGraph <- W.decodeGraph W.defaultLimits 7 scalarBytes >>= expect "scalar Graph fixture"
  need "all scalar Graph roots retained" (length (W.graphRoots scalarGraph) == length scalarRoots)
  zipWithM_ (\root value -> case value of
    W.VInt number -> do
      actual <- expect "Graph Int64 boundary" (A.fromGraphInt scalarGraph root)
      need "Graph exact Int64" (actual == number)
    W.VBits bits -> do
      actual <- expect "Graph IEEE boundary" (A.fromGraphDouble scalarGraph root)
      need "Graph exact IEEE bits" (P.doubleToBits actual == bits)
    W.VText text -> do
      actual <- expect "Graph Unicode boundary" (A.fromGraphText scalarGraph root)
      need "Graph exact scalar text" (actual == text)
    _ -> error "unexpected scalar fixture constructor") (W.graphRoots scalarGraph) scalarRoots
  wireCheck (directory ++ "/sharing.bin") sharedRoots

readBounded path = do
  (diagnostic,bytes) <- P.readByteFileOrError (B.literal path) (256*1024*1024)
  need ("fixture input " ++ path ++ ": " ++ B.unpack diagnostic) (diagnostic == "")
  pure bytes
splitTabs line = case break (=='\t') line of (a,[]) -> [a]; (a,_:b) -> a:splitTabs b
wireCorpus manifest = do
  bytes <- P.newByteArray 5 0
  let value = B.literal "Aé"; W.Read parse = W.getUtf8 3
  end <- W.putText bytes 3 value 0
  need "unaligned UTF-8 write extent" (end == 27)
  result <- parse (W.Cursor bytes 3 end) >>= expect "unaligned UTF-8 read"
  case result of
    (text,W.Cursor _ next _) -> need "unaligned UTF-8 roundtrip" (text == value && next == end)
  -- A poisoned suffix makes backward scanning observable without large
  -- allocations. The first invalid scalar must fail before touching it.
  prefixBytes <- fromBytes [128,32,255]
  let W.Read readSymbols = W.getSymbols W.defaultLimits 1
  rejected <- readSymbols (W.Cursor prefixBytes 0 (4098 * 8))
  case rejected of
    T.Left msg -> need "invalid prefix short circuits symbol allocation" (msg == "invalid binary UTF-8 leading byte")
    T.Right _ -> error "invalid symbol prefix admitted"
  input <- readFile manifest
  forM_ (lines input) $ \line -> case splitTabs line of
    [name,path,expected,schema,b,s,one,total,n,e,d,w] -> do
      bytes <- readBounded path
      result <- W.decode (W.Limits (read b) (read s) (read one) (read total) (read n) (read e) (read d) (read w)) (read schema) bytes
      case (expected,result) of
        ("accept",T.Right values) -> do
          -- Positive corpus inputs are canonical: encoder must produce exactly
          -- these independently authored bytes under the same limits.
          again <- W.encode (W.Limits (read b) (read s) (read one) (read total) (read n) (read e) (read d) (read w)) (read schema) values >>= expect (name ++ " reencode")
          a <- byteList bytes; b2 <- byteList again; need (name ++ " canonical exact bytes") (a == b2)
        ("reject",T.Left _) -> pure ()
        _ -> error ("wire outcome disagrees with fixed oracle: " ++ name)
      graphResult <- W.decodeGraph (W.Limits (read b) (read s) (read one) (read total) (read n) (read e) (read d) (read w)) (read schema) bytes
      rbGraphResult <- W.decodeGraphRootBounded (W.Limits (read b) (read s) (read one) (read total) (read n) (read e) (read d) (read w)) (read w) (read schema) bytes
      rbCompareGraph name graphResult rbGraphResult
      case (expected,graphResult,result) of
        ("accept",T.Right graph,T.Right values) -> do
          need (name ++ " graph root inventory") (length (W.graphRoots graph) == length values)
          zipWithM_ (sameGraphValue graph) (W.graphRoots graph) values
        ("reject",T.Left _,T.Left _) -> pure ()
        _ -> error ("graph decoder outcome disagrees with fixed oracle: " ++ name)
      let hints = [B.literal (replicate 1100 'A')]
      hinted <- W.decodeGraphWithText hints (W.Limits (read b) (read s) (read one) (read total) (read n) (read e) (read d) (read w)) (read schema) bytes
      case (result,hinted) of
        (T.Right values,T.Right graph) -> do
          need (name ++ " hinted graph roots") (length values == length (W.graphRoots graph))
          zipWithM_ (sameGraphValue graph) (W.graphRoots graph) values
        (T.Left ordinary,T.Left withHint) -> need (name ++ " hinted rejection") (ordinary == withHint)
        _ -> error ("hint changed wire admission: " ++ name)
      putStrLn ("PASS " ++ name)
    _ -> error "bad corpus manifest shape"

sameGraphValue graph index value = do
  node <- expect "graph child lookup" (W.lookupGraphNode graph index)
  case (node,value) of
    (W.GInt a,W.VInt b) -> need "graph int bits" (a == b)
    (W.GBits a,W.VBits b) -> need "graph raw bits" (a == b)
    (W.GText a,W.VText b) -> need "graph text scalar bytes" (a == b)
    (W.GNode a xs,W.VNode b ys) -> do
      need "graph node tag/arity" (a == b && length xs == length ys)
      zipWithM_ (sameGraphValue graph) xs ys
    _ -> error "graph node kind disagrees with Value decode"


rawIO directory = do
  -- Constructing a byte action must not force its array before execution.
  _ <- evaluate (P.byteArrayDigest (error "forced digest array while constructing action"))
  _ <- evaluate (P.writeByteFileOrError "unused" (error "forced file array while constructing action"))
  exists <- doesPathExist directory; need "fresh raw fixture directory" (not exists); createDirectory directory
  empty <- fromBytes []
  bytes <- fromBytes [0..255]
  let p x = B.literal (directory ++ "/" ++ x)
      readOK label path limit expected = do
        (diagnostic,array) <- P.readByteFileOrError path limit
        actual <- byteList array
        need label (diagnostic == "" && actual == expected)
      readBad label path limit expected = do
        (diagnostic,array) <- P.readByteFileOrError path limit
        actual <- byteList array
        need label (diagnostic == expected && null actual)
  saveBytes (directory ++ "/empty.bin") empty
  saveBytes (directory ++ "/allbytes.bin") bytes
  readOK "empty with zero limit" (p "empty.bin") 0 []
  readOK "all raw byte values exact boundary" (p "allbytes.bin") 256 [0..255]
  readOK "raw exact larger limit" (p "allbytes.bin") 257 [0..255]
  readBad "nonempty zero cap" (p "allbytes.bin") 0 "byte file exceeds limit"
  readBad "discard partial read" (p "allbytes.bin") 255 "byte file exceeds limit"
  readBad "missing path diagnostic" (p "missing.bin") 256 "IO error: byte file read failed"
  readBad "negative limit" (p "allbytes.bin") (-1) "invalid byte file limit"
  readBad "overflow-prone limit" (p "allbytes.bin") 9223372036854775807 "invalid byte file limit"
  readBad "path NUL has priority" (p "allbytes.bin\NULsuffix") (-1) "file path contains NUL"
  diagnostic <- P.writeByteFileOrError (p "nul-created.bin\NULsuffix") bytes
  need "write NUL diagnostic" (diagnostic == "file path contains NUL")
  nulExists <- doesPathExist (directory ++ "/nul-created.bin"); need "NUL path not truncated/opened" (not nulExists)
  noParent <- P.writeByteFileOrError (p "missing-parent/file") bytes
  need "missing parent write ordinary failure" (noParent == "IO error: byte file write failed")
  directoryFailure <- P.writeByteFileOrError (B.literal directory) bytes
  need "directory write ordinary failure" (directoryFailure == "IO error: byte file write failed")
  digestEmpty <- P.byteArrayDigest empty
  digestAll <- P.byteArrayDigest bytes
  P.writeByteArray bytes 0 255
  changed <- P.byteArrayDigest bytes
  saveBytes (directory ++ "/changed.bin") bytes
  writeFile (directory ++ "/digests.tsv") ("empty.bin\t" ++ B.unpack digestEmpty ++ "\nallbytes.bin\t" ++ B.unpack digestAll ++ "\nchanged.bin\t" ++ B.unpack changed ++ "\n")
  forM_ [1,55,56,63,64,65,127,128,129,4095,4096,4097] $ \size -> do
    boundary <- fromBytes [i `mod` 256 | i <- [0..size-1]]
    let leaf="sha-" ++ show size ++ ".bin"
    saveBytes (directory ++ "/" ++ leaf) boundary
    fingerprint <- P.byteArrayDigest boundary
    appendFile (directory ++ "/digests.tsv") (leaf ++ "\t" ++ B.unpack fingerprint ++ "\n")
  need "digest changes with mutable byte snapshot" (digestAll /= changed)
  -- Snapshot digest must not depend on the current contents of the source path.
  saveBytes (directory ++ "/allbytes.bin") empty
  retained <- P.byteArrayDigest bytes
  need "byte digest is array snapshot not reopened path" (retained == changed)
  saveBytes (directory ++ "/allbytes.bin") =<< fromBytes [0..255]
  putStrLn "PASS raw-byte-io-and-digest"

partialWrite sink = do
  bytes <- P.newByteArray 8192 255
  diagnostic <- P.writeByteFileOrError (B.literal sink) bytes
  need "short write or close failure must not report success" (diagnostic == "IO error: byte file write failed")
  putStrLn "PASS raw-write-failure"

main = do
  args <- getArgs
  case args of
    ["constructors",directory] -> do
      exists <- doesPathExist directory; need "fresh constructor directory" (not exists); createDirectory directory
      roots <- constructorTests
      -- Permanently retired tag 200 (former LegacyEmlfV1) must stay rejected in both decoders.
      case A.fromSourceSyntax (W.VNode 200 []) of
        T.Left msg -> need "retired tag 200 value message" (msg == "legacy-emlf-v1 artifacts are retired (reserved tag 200)")
        T.Right _ -> error "retired tag 200 accepted by fromSourceSyntax"
      retiredWire <- W.encode W.defaultLimits 7 [W.VNode 200 []] >>= expect "encode retired tag 200"
      retiredGraph <- W.decodeGraph W.defaultLimits 7 retiredWire >>= expect "decode retired tag 200 graph"
      case W.graphRoots retiredGraph of
        [root200] -> case A.fromGraphSourceSyntax retiredGraph root200 of
          T.Left msg -> need "retired tag 200 graph message" (msg == "legacy-emlf-v1 artifacts are retired (reserved tag 200)")
          T.Right _ -> error "retired tag 200 accepted by fromGraphSourceSyntax"
        _ -> error "retired tag 200 root count"
      wireCheck (directory ++ "/constructors.bin") roots
      readBounded (directory ++ "/constructors.bin") >>= graphConstructorTests
      semanticEdges directory
      phaseReaderControls
      interfaceEqualityControls
      interfaceInventoryControls
      rbSelfTests
      putStrLn ("PASS constructors " ++ show (length roots))
    ["source-admission",directory] -> sourceAdmissionTests directory
    ["admission"] -> admissionTests
    ["base64",directory] -> base64Tests directory
    ["lowered-query",directory,resultFile,value] -> loweredQuery directory resultFile (read value)
    ["lowered-unsupported",path] -> writeFile path "MLF-QUERY-CACHE-UNSUPPORTED" >> putStrLn "PASS lowered-install-unsupported"
    ["distribution-seed",directory] -> distributionSeed directory
    ["release-builtin-branches",directory] -> releaseBuiltinBranches directory
    ["release-forged-current",directory] -> releaseForgedCurrent directory
    ["release-materialize",directory,digest,cache,compiler] ->
      Release.materializePinned (B.literal directory) (B.literal digest) (B.literal cache) (B.literal compiler) True >>= putStrLn . B.unpack
    ["distribution-pack",directory,asset] -> Distribution.pack (B.literal directory) (B.literal asset) >>= putStrLn . B.unpack . Json.render
    ["distribution-unpack",asset,destination,expectedSHA] -> Distribution.unpack (B.literal asset) (B.literal destination) (B.literal expectedSHA) >>= putStrLn . B.unpack . Json.render
    ["distribution-asset",path,expectedSHA,expected] -> do
      actual <- Distribution.validAsset (B.literal path) (B.literal expectedSHA)
      need "actual release asset SHA pin" (actual == (expected == "valid"))
      putStrLn "PASS distribution-asset-pin"
    ["formal-check",prefix,expected] -> formalCheck prefix expected
    ["formal-bundle-check",directory] -> formalBundleCheck directory
    ["open-interface-controls",directory] -> openInterfaceControls directory
    ["formal-error",prefix,message] -> formalError prefix message
    ["audit-stamp",prefix] -> auditStamp prefix
    ["formal-bundle",directory,digest] -> formalBundle directory digest
    ["typed-bounds",directory] -> typedBounds directory
    ["root-bounds"] -> rbSelfTests >> putStrLn "PASS root-bounds"
    ["wire-corpus",manifest] -> wireCorpus manifest
    ["raw-io",directory] -> rawIO directory
    ["partial-write",sink] -> partialWrite sink
    _ -> error "expected constructors DIR | wire-corpus MANIFEST | raw-io DIR | partial-write FAILURE-SINK"

-- Finite stress cases cover the *typed* graph boundary, not just wire parsing.
-- They intentionally do not imply the old semantic fingerprinting pass is O(DAG).
typedBounds directory = do
  exists <- doesPathExist directory; need "fresh typed bounds directory" (not exists); createDirectory directory
  let wide = W.VNode 1 [W.VText (B.literal ("field-" ++ show i)) | i <- [0..4095 :: Int]]
      chain 0 = W.VNode 10 []
      chain depth = W.VNode 11 [W.VNode 10 [],chain (depth-1)]
      bomb 0 = W.VNode 10 []
      bomb depth = let child=bomb (depth-1) in W.VNode 11 [child,child]
      graphFrom limits value = do
        bytes <- W.encode limits 7 [value] >>= expect "typed stress encode"
        graph <- W.decodeGraph limits 7 bytes >>= expect "typed stress graph decode"
        root <- case W.graphRoots graph of [r] -> pure r; _ -> error "typed stress roots"
        pure (bytes,graph,root)
  (wideBytes,wideGraph,wideRoot) <- graphFrom W.defaultLimits wide
  strings <- expect "wide typed list" (A.fromGraphTextList wideGraph wideRoot)
  need "wide list exact length/order" (map B.unpack strings == ["field-" ++ show i | i <- [0..4095 :: Int]])
  saveBytes (directory ++ "/wide.bin") wideBytes
  let deep=chain (2048 :: Int)
  (deepBytes,deepGraph,deepRoot) <- graphFrom W.defaultLimits deep
  kind <- expect "deep typed Kind" (A.fromGraphKind deepGraph deepRoot)
  let depth T.Star = 0 :: Int
      depth (T.KArrow T.Star rest) = 1 + depth rest
      depth _ = error "deep Kind shape changed"
  need "deep typed chain survives" (depth kind == 2048)
  direct <- expect "deep Value adapter explicit stack" (A.fromKind deep)
  need "deep Value adapter result" (depth direct == 2048)
  saveBytes (directory ++ "/deep.bin") deepBytes
  let limits=W.Limits 1048576 16 1024 4096 64 128 64 524287
      tooSmall=W.Limits 1048576 16 1024 4096 64 128 64 524286
      exponential=bomb (18 :: Int)
  (bombBytes,bombGraph,bombRoot) <- graphFrom limits exponential
  W.decodeGraph tooSmall 7 bombBytes >>= reject "typed graph exponential work preflight"
  W.decode tooSmall 7 bombBytes >>= reject "Value decode same exponential work preflight"
  shared <- expect "typed graph bounded KArrow DAG" (A.fromGraphKind bombGraph bombRoot)
  let sharing 0 T.Star = pure ()
      sharing remaining (T.KArrow a b) = do
        a' <- evaluate a; b' <- evaluate b
        left <- makeStableName a'; right <- makeStableName b'
        need "Graph decoder retains raw syntax child identity" (eqStableName left right)
        sharing (remaining-1) a'
      sharing _ _ = error "typed shared Kind shape changed"
  sharing (18 :: Int) shared
  saveBytes (directory ++ "/exponential.bin") bombBytes
  let rawValue=W.VNode 241 [expectUnitInterface 1, W.VNode 77 [W.VInt 1]]
  (_,rawGraph,rawRoot) <- graphFrom W.defaultLimits rawValue
  raw <- expect "typed graph raw unit" (A.fromGraphRawUnitObject rawGraph rawRoot)
  case raw of U.UnitObject _ _ -> pure (); U.CheckedUnitObject _ _ -> error "Graph reused/deserialized proof evidence"
  putStrLn "PASS typed-wide-deep-shared-raw"

base64Tests directory = do
  exists <- doesPathExist directory; need "fresh base64 directory" (not exists); createDirectory directory
  forM_ [("",""),("f","Zg=="),("fo","Zm8="),("foo","Zm9v"),("foob","Zm9vYg=="),("fooba","Zm9vYmE="),("foobar","Zm9vYmFy")] $ \(source,expected) -> do
    bytes <- P.byteArrayFromString (B.literal source)
    encoded <- Storage.encodeBase64 bytes >>= expect "RFC4648 base64 encode"
    need "fixed RFC4648 golden" (encoded == B.literal expected)
    decoded <- Storage.decodeBase64 (B.literal expected) >>= expect "RFC4648 base64 decode"
    original <- byteList bytes; actual <- byteList decoded; need "base64 byte roundtrip" (original == actual)
  forM_ ["Z","Zg","Zg=","Zg===","Zh==","Zm9=","Zg==AAAA","Z=g=","====","____","Zg==\n","αααα","AA A"] $ \bad ->
    Storage.decodeBase64 (B.literal bad) >>= reject "noncanonical release base64"
  bytes <- fromBytes [0..255]
  encoded <- Storage.encodeBase64 bytes >>= expect "all-byte base64"
  writeFile (directory ++ "/allbytes.base64") (B.unpack encoded)
  decoded <- Storage.decodeBase64 encoded >>= expect "all-byte decode"
  actual <- byteList decoded; need "all-byte base64 exact" (actual == [0..255])
  putStrLn "PASS canonical-base64"

loweredQuery directory resultFile value = do
  let members=[("first",T.Nothing,T.SIntLit value),("second",T.Nothing,T.SIntLit 99)]
  (objects,report) <- Q.compileGroups "binary-lowered" (B.literal directory) [] [] members >>= expect "actual lowered QUERY4 driver"
  writeFile resultFile (B.unpack (U.pack (map U.encodeObject objects)))
  putStrLn (B.unpack (Q.reportJSON "binary-lowered" "test" report))

-- Preserve the pure scalar round trip used by semantic fingerprints.
-- Exercise it on an admitted binary pair, not as a public file decoder.
scalarProjection object = do
  let metadata = CrateArtifact.encodeInterface (CrateArtifact.objectInterface object)
      body = CrateArtifact.encodeObject object
  iface <- expect "scalar interface" (CrateArtifact.decodeInterface metadata)
  projected <- expect "complete scalar payload" (CrateArtifact.decodeObject iface body)
  need "complete scalar projection"
    (CrateArtifact.encodeInterface iface == metadata && CrateArtifact.encodeObject projected == body)
  pure projected

formalCheck prefix expected = do
  result <- CrateArtifact.readInterface (B.literal (prefix ++ ".mlfci"))
  combined <- case result of
    T.Left message -> pure (T.Left message)
    T.Right iface -> CrateArtifact.readObject (B.literal (prefix ++ ".mlfco")) iface
  case (expected,combined) of
    ("accept",T.Right _) -> putStrLn "PASS formal-accept"
    ("accept-scalar",T.Right object) -> scalarProjection object >> putStrLn "PASS formal-accept"
    ("retired-interface",T.Left message) -> do
      need "text metadata reaches interface transport refusal" (message == B.literal (prefix ++ ".mlfci: binary magic mismatch"))
      putStrLn "PASS formal-text-reject"
    ("retired-object",T.Left message) -> do
      need "text object reaches object transport refusal" (message == B.literal (prefix ++ ".mlfco: binary magic mismatch"))
      putStrLn "PASS formal-text-reject"
    ("reject-interface-version",T.Left message) -> do
      need "recognized interface magic uses exact binary version refusal" (message == B.literal (prefix ++ ".mlfci: unsupported binary format version"))
      putStrLn "PASS formal-interface-version-reject"
    ("reject-object-version",T.Left message) -> do
      need "recognized object magic uses exact binary version refusal" (message == B.literal (prefix ++ ".mlfco: unsupported binary format version"))
      putStrLn "PASS formal-object-version-reject"
    _ -> error "actual formal artifact reader disagrees with fixed expectation"


formalBundleCheck directory = do
  let root = B.literal directory
  manifest <- Release.readManifest root
  interfaces <- Release.bundleInterfaces root manifest
  objects <- Release.readObjects root manifest interfaces
  _ <- expect "portable bundle full checked linking" (CrateArtifact.linkCheckedObjects objects (Release.libraryIdentity manifest))
  Release.verifyBundle root manifest
  putStrLn "PASS formal-accept"

openInterfaceControls directory = do
  let empty name deps = CrateArtifact.CrateInterface name deps [] [] [] [] [] [] [] [] "" "empty" [] M.emptyFrontendMetadata
      dependency iface = (CrateArtifact.crateId iface,"/portable/" P.++ CrateArtifact.crateId iface,CrateArtifact.semanticFingerprint iface)
      withDeps deps (CrateArtifact.CrateInterface name _ modules exports imports datatypes classes instances layouts bindings entry fingerprint protection frontend) =
        CrateArtifact.CrateInterface name deps modules exports imports datatypes classes instances layouts bindings entry fingerprint protection frontend
      refusal label message result = case result of
        T.Left actual -> need label (actual == message)
        T.Right _ -> error ("accepted " ++ label)
      leaf = empty "leaf" []
      middle = empty "middle" [dependency leaf]
      root = empty "root" [dependency middle]
      unrelated = empty "unrelated" [("unavailable","/not-read","not-read")]
      known = CrateArtifact.openInterfaceDependencies
  reached <- expect "transitive supplied metadata" (known [unrelated,root,leaf,middle] root)
  need "only transitive dependencies are retained in order" (map CrateArtifact.crateId reached == ["leaf","middle"])
  refusal "duplicate supplied identity" "duplicate crate supplied crate identity" (known [root,middle,leaf,leaf] root)
  refusal "missing transitive dependency" "missing crate metadata: leaf" (known [root,middle] root)
  let staleMiddle = withDeps [("leaf","/portable/leaf","wrong-semantic")] middle
      staleRoot = withDeps [dependency staleMiddle] root
  refusal "stale transitive semantic dependency" "stale crate dependency interface: middle requires a different leaf; recompile middle"
    (known [staleRoot,staleMiddle,leaf] staleRoot)
  let cycleA = empty "cycle-a" [("cycle-b","/portable/b","irrelevant")]
      cycleB = empty "cycle-b" [("cycle-a","/portable/a","irrelevant")]
  refusal "indirect metadata cycle" "cyclic crate dependencies: cycle-a -> cycle-b -> cycle-a" (known [cycleA,cycleB] cycleA)
  let prefix = B.literal (directory ++ "/seed")
      path = prefix P.++ ".mlfco"
  iface <- CrateArtifact.readInterface (prefix P.++ ".mlfci") >>= expect "actual supplied root"
  builtin <- CrateArtifact.readInterface (B.literal (directory ++ "/builtin.mlfci")) >>= expect "actual supplied builtin"
  accepted <- CrateArtifact.readObjectWithInterfaces [unrelated,iface,builtin] path iface >>= expect "actual open object with unrelated supplied sibling"
  need "supplied reader retains exact expected root" (CrateArtifact.encodeInterface (CrateArtifact.objectInterface accepted) == CrateArtifact.encodeInterface iface)
  CrateArtifact.readObjectWithInterfaces [iface] path iface >>= refusal "actual missing supplied dependency"
    (path P.++ ": missing crate metadata: " P.++ CrateArtifact.crateId builtin)
  CrateArtifact.readObjectWithInterfaces [iface,builtin,builtin] path iface >>= refusal "actual duplicate supplied identity"
    (path P.++ ": duplicate crate supplied crate identity")
  let relocated = withDeps [(CrateArtifact.crateId builtin,"/never-read/relocated.mlfci",CrateArtifact.semanticFingerprint builtin)] iface
  CrateArtifact.readObjectWithInterfaces [relocated,builtin] path iface >>= refusal "same-ID altered supplied root path"
    (path P.++ ": open crate supplied root metadata mismatch")
  relocatedObject <- CrateArtifact.readObjectWithInterfaces [unrelated,relocated,builtin] path relocated >>= expect "actual path-independent open admission"
  need "explicit relocated root retained" (CrateArtifact.encodeInterface (CrateArtifact.objectInterface relocatedObject) == CrateArtifact.encodeInterface relocated)
  builtinObject <- CrateArtifact.readObject (B.literal (directory ++ "/builtin.mlfco")) builtin >>= expect "actual supplied builtin object"
  _ <- expect "relocated supplied closure complete checked linking" (CrateArtifact.linkCheckedObjects [builtinObject,relocatedObject] (CrateArtifact.crateId relocated))
  putStrLn "PASS open-interface-context-closure-and-portable-paths"
-- Portable objects are admitted with the exact authenticated bundle context.
-- Never fabricate their virtual dependency paths or turn open objects closed.
formalBundle directory digest = do
  manifest <- Release.readPinnedManifest (B.literal directory) (B.literal digest)
  interfaces <- Release.bundleInterfaces (B.literal directory) manifest
  objects <- Release.readObjects (B.literal directory) manifest interfaces
  _ <- expect "complete checked portable closure"
    (CrateArtifact.linkCheckedObjects objects (Release.libraryIdentity manifest))
  putStrLn "PASS formal-accept"

formalError prefix message = do
  iface <- CrateArtifact.readInterface (B.literal (prefix ++ ".mlfci")) >>= expect "negative interface"
  result <- CrateArtifact.readObject (B.literal (prefix ++ ".mlfco")) iface
  case result of
    T.Left actual -> need "exact open rejection, not fallback"
      (actual == B.literal (prefix ++ ".mlfco: " ++ message))
    T.Right _ -> error "invalid open object accepted"
  putStrLn "PASS formal-open-reject"

-- Exercise both publication routes before any interface or object bytes escape.
refuseOpenWrites target expected iface package = do
  let prefix = B.literal target
      refused label outcome = do
        case outcome of
          T.Left reason -> need (label ++ ": " ++ B.unpack reason) (reason == B.literal expected)
          T.Right _ -> error (label ++ ": invalid open package accepted")
        forM_ [".mlfco",".mlfci"] $ \ext ->
          doesPathExist (target ++ ext) >>= need (label ++ ": published " ++ ext) . not
  CrateArtifact.writeOpenObject prefix iface package >>= refused "raw open publication"
  CrateArtifact.writeOpenObjectRetaining prefix (CrateArtifact.OpenCrateObject iface package)
    >>= refused "retained open publication"

ownerWriterControls directory = do
  env <- expect "owner environment" (Open.environment [])
  let cid = "owner-fixture"
      name key = CrateArtifact.definitionName cid (M.Entity "Main" key M.Value)
      z = name "z"
      a = name "a"
      end = T.XConstructor "()" []
      group n i = do
        fragment <- expect "owned fragment" (Open.check env [] (T.XLet (T.XName i n) (T.XIntTerm i) end))
        pure (U.compactOpenGroupName cid [n], fragment)
      typed ty members rows = do
        let iface = CrateArtifact.CrateInterface cid [] ["Main"] [("Main",[])] [("Main",[])]
              [] [] [] [] [(n,ty) | n <- members] "" "pending"
              [(n,False) | n <- members] M.emptyFrontendMetadata
        object <- CrateArtifact.makeOpenObject iface [] rows >>= expect "construct fresh checked open package"
        case object of
          CrateArtifact.OpenCrateObject admitted package -> pure (admitted, package)
          _ -> error "expected an open object"
      make = typed (T.XCon "Int" [])
      check label members rows = do
        (iface,package) <- make members rows
        let readPair target = do
              actual <- CrateArtifact.readInterface (B.literal (target ++ ".mlfci")) >>= expect "owner interface"
              need "writer preserves binding order" (map fst (CrateArtifact.crateBindings actual) == members)
              restored <- CrateArtifact.readObject (B.literal (target ++ ".mlfco")) actual >>= expect "owner object"
              case restored of
                CrateArtifact.OpenCrateObject _ decoded ->
                  Storage.sameBytes (Open.packageBytes decoded) (Open.packageBytes package)
                    >>= need "unchanged open package bytes"
                _ -> error "expected a current open object"
            raw = directory ++ "/" ++ label ++ "-raw"
            retained = directory ++ "/" ++ label ++ "-retained"
        _ <- CrateArtifact.writeOpenObject (B.literal raw) iface package >>= expect "ordinary publication"
        readPair raw
        _ <- CrateArtifact.writeOpenObjectRetaining (B.literal retained) (CrateArtifact.OpenCrateObject iface package)
          >>= expect "retaining publication"
        readPair retained
      refuse label reason members rows = do
        (iface,package) <- make members rows
        refuseOpenWrites (directory ++ "/" ++ label) reason iface package
      mismatch = "open crate binding inventory mismatch"
  first <- group z 1
  second <- group a 2
  empty <- expect "unowned fragment" (Open.check env [] end)
  -- Zero groups is valid. A group with zero bindings is not.
  check "empty-library" [] []
  check "ordered-library" [z,a] [first,second]
  -- Names alone are not type admission. Keep the Int body and owner but
  -- recompute both the metadata and the outer SHA for a Bool interface.
  (wrong,repinned) <- typed (T.XCon "Bool" []) [z] [first]
  CrateArtifact.decodeOpenObject (Open.packageBytes repinned) wrong (T.Right []) >>= \outcome ->
    case outcome of
      T.Left message -> need "wrong type must reach reference validation"
        (B.unpack message == "open crate dependency changed: " ++ B.unpack z)
      T.Right _ -> error "open reader accepted a repinned binding with a different type"
  refuse "empty-fragment" "open crate fragment owner mismatch" [] [(U.compactOpenGroupName cid [],empty)]
  refuse "missing-binding" mismatch [z,a] [first]
  refuse "duplicate-binding" mismatch [z,a] [first,first]
  refuse "reordered-bindings" mismatch [z,a] [second,first]

-- Structural envelope negatives do not need a separate copy of the whole
-- Prelude in every asset. Retain a smaller, *real* two-crate positive here:
-- the ordered open library plus a closed library with one portable dependency.
-- Both must be admitted and linked before any single-fault mutations.
structuralRelease directory compiler = do
  let local file = B.literal (directory ++ "/" ++ file)
      wrap = local "syntax-root"
      published = local "syntax-published"
      asset = local "syntax.mlfr"
      bundle = local "syntax-unpacked"
  path <- P.canonicalPath (local "ordered-library-raw.mlfci")
  leaf <- CrateArtifact.readInterface path >>= expect "structural leaf"
  let dependency = (CrateArtifact.crateId leaf,path,CrateArtifact.semanticFingerprint leaf)
      root = CrateArtifact.CrateInterface "syntax-package/1/library" [dependency]
        ["SyntaxWrapper"] [("SyntaxWrapper",[])] [("SyntaxWrapper",[])]
        [] [] [] [] [] "" "pending" [] M.emptyFrontendMetadata
  CrateArtifact.writeObjectEither wrap (CrateArtifact.makeObject root [])
    >>= expect "structural release root"
  Release.publish (local "syntax-root.mlfci") compiler True "syntax-package" "1" published
  digest <- P.fileDigest (local "syntax-published/release.json")
  _ <- Distribution.pack published asset
  _ <- Distribution.unpack asset bundle digest
  manifest <- Release.readPinnedManifest bundle digest
  interfaces <- Release.bundleInterfaces bundle manifest
  objects <- Release.readObjects bundle manifest interfaces
  _ <- expect "checked structural release"
    (CrateArtifact.linkCheckedObjects objects (Release.libraryIdentity manifest))
  pure ()

distributionSeed directory = do
  exists <- doesPathExist directory; need "fresh distribution seed" (not exists); createDirectory directory
  let sourcePath=directory ++ "/BinaryPackage.hs"
      specPath=directory ++ "/seed.spec"
      prefix=directory ++ "/seed"
      source="-- mlf:syntax shared-haskell-v1\n{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\nmodule BinaryPackage where { import MLF.Primitive; value :: Int; value = 41 }\n"
      spec=U.pack ["MLF-CRATE-1","binary-package/1/library","","true",U.pack [U.pack ["BinaryPackage",B.literal sourcePath]],U.pack [],B.literal (directory ++ "/cache"),B.literal (directory ++ "/builtin")]
  writeFile sourcePath source
  writeFile specPath (B.unpack spec)
  Session.compileSpecFile (B.literal specPath) (B.literal prefix) >>= expect "real library Session producer"
  iface <- CrateArtifact.readInterface (B.literal (prefix ++ ".mlfci")) >>= expect "new complete binary interface reader"
  object <- CrateArtifact.readObject (B.literal (prefix ++ ".mlfco")) iface >>= expect "new complete binary object reader"
  builtinPath <- P.canonicalPath (B.literal (directory ++ "/builtin.mlfci"))
  builtinIface <- CrateArtifact.readInterface builtinPath >>= expect "actual Session builtin interface"
  builtinObject <- CrateArtifact.readObject (CrateArtifact.objectPath builtinPath) builtinIface >>= expect "actual Session builtin object"
  canonicalBuiltin <- expect "canonical builtin fixture" CrateArtifact.builtinPrelude
  need "Session dependency is exact canonical builtin pair"
    (CrateArtifact.encodeInterface builtinIface == CrateArtifact.encodeInterface (CrateArtifact.objectInterface canonicalBuiltin) &&
     CrateArtifact.encodeObject builtinObject == CrateArtifact.encodeObject canonicalBuiltin)
  need "release fixture exact builtin dependency and no entry"
    (CrateArtifact.crateDependencies iface == [("mlf:builtin-shared-haskell-v1:16",builtinPath,CrateArtifact.semanticFingerprint builtinIface)] &&
     CrateArtifact.crateEntry iface == "")
  need "builtin leaf has no dependencies or entry"
    (CrateArtifact.crateId builtinIface == "mlf:builtin-shared-haskell-v1:16" && null (CrateArtifact.crateDependencies builtinIface) && CrateArtifact.crateEntry builtinIface == "")
  need "release fixture exact identity/module" (CrateArtifact.crateId iface == "binary-package/1/library" && CrateArtifact.crateModules iface == ["BinaryPackage"])
  need "actual Session keeps the open primary" (CrateArtifact.openMarked object)
  ownerWriterControls directory
  -- A repinned object and a matching interface are not proof of ownership.
  -- Neither publication route may write a file on this failure.
  case object of
    CrateArtifact.OpenCrateObject _ package -> case Open.packageFragments package of
      (_,fragment) : rest -> do
        let members = CrateArtifact.sortStrings (map (X.nameHint . fst) (Open.bindings fragment))
            stale = U.pack ["MLF-OPEN-GROUP-1",CrateArtifact.crateId iface,U.pack members]
            target = directory ++ "/retired-owner"
        compiler <- Open.compatibilityIdentity >>= expect "open identity for stale owner control"
        bad <- Open.makeCheckedPackage compiler (Open.packageMetadata package) ((stale,fragment) : rest)
          >>= expect "repin stale owner without corrupting the fragment"
        let badIface = CrateArtifact.withObjectFingerprint iface (Open.packageHash bad)
        refuseOpenWrites target "open crate fragment owner mismatch" badIface bad
      [] -> error "empty current open package"
    _ -> error "expected a current open object"
  -- The explicit companion exercises the current closed representation. The original Session
  -- object remains the public-storage and binary-distribution primary.
  let closed = CrateArtifact.closedObjectProjection object
      closedIface = CrateArtifact.objectInterface closed
  need "explicit companion is closed" (not (CrateArtifact.openMarked closed))
  _ <- expect "complete primary open linking"
    (CrateArtifact.linkCheckedObjects [builtinObject,object] (CrateArtifact.crateId iface))
  _ <- expect "complete closed companion linking"
    (CrateArtifact.linkCheckedObjects [builtinObject,closed] (CrateArtifact.crateId closedIface))
  CrateArtifact.writeObjectEither (B.literal (directory ++ "/closed")) closed
    >>= expect "ordinary closed binary companion"
  closedReadIface <- CrateArtifact.readInterface (B.literal (directory ++ "/closed.mlfci"))
    >>= expect "closed companion interface reader"
  closedRead <- CrateArtifact.readObject (B.literal (directory ++ "/closed.mlfco")) closedReadIface
    >>= expect "closed companion checked reader"
  need "closed public pair complete roundtrip"
    (CrateArtifact.encodeInterface closedIface == CrateArtifact.encodeInterface closedReadIface &&
     CrateArtifact.encodeObject closed == CrateArtifact.encodeObject closedRead)
  writeFile (directory ++ "/legacy.mlfci") (B.unpack (CrateArtifact.encodeInterface closedIface))
  writeFile (directory ++ "/legacy.mlfco") (B.unpack (CrateArtifact.encodeObject closed))
  scalar <- scalarProjection closedRead
  _ <- expect "complete scalar linking"
    (CrateArtifact.linkCheckedObjects [builtinObject,scalar] (CrateArtifact.crateId closedIface))
  -- Keep the original Session pair for the formal/public-pair oracles. Real
  -- Release.publish separately writes the complete binary portable closure.
  executable <- getExecutablePath
  compiler <- P.fileDigest (B.literal executable)
  structuralRelease directory compiler
  Release.publish (B.literal (prefix ++ ".mlfci")) compiler True "binary-package" "1" (B.literal (directory ++ "/release-binary"))
  -- Current closed representations must both remain publishable with a
  -- real, portable dependency edge to the exact current binary leaf.
  currentMeta <- P.fileDigest builtinPath
  currentBody <- P.fileDigest (CrateArtifact.objectPath builtinPath)
  let currentPath = Release.virtualPath (Release.pairKey currentMeta currentBody)
  portable <- expect "current root relocation"
    (Release.relocateObject [(CrateArtifact.builtinCrateIdentity,currentPath)] closed)
  let portableIface = CrateArtifact.objectInterface portable
      envelope = CrateArtifact.EnvelopeCrateObject portableIface (CrateArtifact.objectFragments portable)
  CrateArtifact.writeObjectEither (B.literal (directory ++ "/release-closed-root")) portable
    >>= expect "ordinary closed release root"
  CrateArtifact.writeObjectEither (B.literal (directory ++ "/release-envelope-root")) envelope
    >>= expect "bounded closed release root"
  -- Only the physical representation varies in the mixed transport probes.
  writeFile (directory ++ "/release-retired-root.mlfci") (B.unpack (CrateArtifact.encodeInterface portableIface))
  writeFile (directory ++ "/release-retired-root.mlfco") (B.unpack (CrateArtifact.encodeObject portable))
  -- The all-text negative needs different digest keys. Encode the leaf first,
  -- then relocate the unchanged root through the production relocation helper.
  let legacyBuiltinPrefix = directory ++ "/release-legacy-builtin"
  writeFile (legacyBuiltinPrefix ++ ".mlfci") (B.unpack (CrateArtifact.encodeInterface builtinIface))
  writeFile (legacyBuiltinPrefix ++ ".mlfco") (B.unpack (CrateArtifact.encodeObject builtinObject))
  legacyMetadata <- P.fileDigest (B.literal (legacyBuiltinPrefix ++ ".mlfci"))
  legacyBody <- P.fileDigest (B.literal (legacyBuiltinPrefix ++ ".mlfco"))
  let legacyPath = Release.virtualPath (Release.pairKey legacyMetadata legacyBody)
  portableLegacy <- expect "legacy root relocation" (Release.relocateObject [("mlf:builtin-shared-haskell-v1:16",legacyPath)] closed)
  need "legacy closure exact relocated dependency"
    (CrateArtifact.crateDependencies (CrateArtifact.objectInterface portableLegacy) ==
      [("mlf:builtin-shared-haskell-v1:16",legacyPath,CrateArtifact.semanticFingerprint builtinIface)])
  writeFile (directory ++ "/release-legacy-root.mlfci") (B.unpack (CrateArtifact.encodeInterface (CrateArtifact.objectInterface portableLegacy)))
  writeFile (directory ++ "/release-legacy-root.mlfco") (B.unpack (CrateArtifact.encodeObject portableLegacy))
  putStrLn "PASS actual-binary-library-and-scalar-projection"

-- Raw structural fidelity is intentionally broader than production parser
-- admission. These negatives invoke the actual production checker with a
-- correct outer term fingerprint; they cannot pass via an unrelated hash error.
admissionTests = do
  let bad label reason tasks = case Storage.admit tasks of
        T.Left message -> need label (message == "binary artifact syntax admission: " P.++ B.literal reason)
        T.Right _ -> error ("production syntax accepted " ++ label)
  bad "class empty parameters" "invalid class name or empty parameters" [Storage.AdmitClasses [T.SClassDecl "Eq" [] [] []]]
  bad "class illegal name" "invalid class name or empty parameters" [Storage.AdmitClasses [T.SClassDecl "bad name" [("a",T.Star)] [] []]]
  bad "instance empty head" "invalid instance class or empty head" [Storage.AdmitInstances [("opaque ID",T.SInstanceDecl [] [] "Eq" [] [])]]
  bad "instance illegal class name" "invalid instance class or empty head" [Storage.AdmitInstances [("opaque ID",T.SInstanceDecl [] [] "bad name" [T.SCon "Int" []] [])]]
  bad "field quantified binder" "invalid quantified field binder" [Storage.AdmitField True (T.Quantified "Upper" T.Star (T.Parameter "Upper"))]
  bad "field variable binder" "invalid field parameter" [Storage.AdmitField True (T.Parameter "Upper")]
  bad "negative term name ID" "invalid term identity or hint" [Storage.AdmitName (T.XName (-1) "x")]
  bad "illegal term hint" "invalid term identity or hint" [Storage.AdmitName (T.XName 0 "bad space")]
  bad "min type variable ID" "type identity outside legacy decimal domain" [Storage.AdmitVariable (T.XTyVar (-9223372036854775808))]
  bad "class method name" "invalid class method name" [Storage.AdmitMethods [("bad space",T.SCon "Int" [])]]
  bad "instance method name" "invalid instance method name" [Storage.AdmitMethodNames [("bad space",T.SIntLit 0)]]
  bad "predicate empty arguments" "invalid predicate class or empty arguments" [Storage.AdmitPredicates [T.SPredicate "Eq" []]]
  bad "surface binder" "invalid surface type binder" [Storage.AdmitSurface (T.SForall T.Flexible "Upper" T.SBottom (T.STVar "Upper"))]
  forM_ ["True.T","False.T","M.True.T","M.False.T"] $ \name -> do
    bad "reserved boolean cannot be a qualified prefix" "invalid surface type constructor" [Storage.AdmitSurface (T.SCon name [])]
    bad "reserved boolean cannot prefix metadata field type" "invalid field constructor" [Storage.AdmitField True (T.Applied name [])]
  bad "metadata colon surface type" "invalid surface type constructor" [Storage.AdmitSurface (T.SCon ":" [])]
  bad "metadata colon field type" "invalid field constructor" [Storage.AdmitField True (T.Applied ":" [])]
  forM_ ["M.True","M.False","True","False"] $ \name -> do
    _ <- expect "boolean spelling is allowed as the terminal metadata component" (Storage.admit [Storage.AdmitSurface (T.SCon name []),Storage.AdmitField True (T.Applied name [])])
    pure ()
  _ <- expect "xMLF field profile retains legal builtin colon" (Storage.admit [Storage.AdmitField False (T.Applied ":" [])])

  let box=T.DataDeclK "Box" [("a",T.Star)] [T.ConstructorDecl "Box" [T.Parameter "a"]]
      application=T.Application (T.Applied "Box" []) (T.Applied "Int" [])
  _ <- expect "all-Star DataDeclK is a legal representation" (Storage.admit [Storage.AdmitData True [box]])
  _ <- expect "Application is a legal field representation" (Storage.admit [Storage.AdmitField True application])
  _ <- expect "ordinary class/instance syntax" (Storage.admit [
    Storage.AdmitClasses [T.SClassDecl "Eq" [("a",T.Star)] [] [("eq",T.SArrow (T.STVar "a") (T.STVar "a"))]],
    Storage.AdmitInstances [("opaque ID",T.SInstanceDecl [] [] "Eq" [T.SCon "Int" []] [("eq",T.SIntLit 0)])],
    Storage.AdmitVariable (T.XTyVar (-9223372036854775807)),Storage.AdmitName (T.XName 9223372036854775807 "x"),
    Storage.AdmitPredicates [T.SPredicate "HasCallStack" []]])
  -- The raw codec must not normalize away the representational differences.
  restoredBox <- expect "raw all-Star DataDeclK" (A.fromDataDecl (A.toDataDecl box))
  need "raw DataDeclK tag retained" (case restoredBox of T.DataDeclK _ _ _ -> True; _ -> False)
  restoredField <- expect "raw Application" (A.fromField (A.toField application))
  need "raw Application tag retained" (case restoredField of T.Application _ _ -> True; _ -> False)
  let checkBadUnit term reason = do
        let iface=U.UnitInterface "AdmissionProbe" [] [] [] [] [] [] (U.fingerprint (Pretty.prettyTerm term))
            object=U.UnitObject iface term
        bytes <- W.encode W.defaultLimits 7 [A.toRawUnitObject object] >>= expect "invalid-admission raw syntax encodes"
        graph <- W.decodeGraph W.defaultLimits 7 bytes >>= expect "invalid-admission wire graph decodes"
        root <- case W.graphRoots graph of [r] -> pure r; _ -> error "admission raw root"
        raw <- expect "invalid-admission typed raw syntax decodes" (A.fromGraphRawUnitObject graph root)
        case Storage.checkUnit raw of
          T.Left message -> need "actual checkUnit correct admission boundary, not outer checksum" (message == "binary artifact syntax admission: " P.++ B.literal reason)
          T.Right _ -> error "production admitted malformed raw term syntax"
  checkBadUnit (T.XVarTerm (T.XName (-1) "x")) "invalid term identity or hint"
  checkBadUnit (T.XVarTerm (T.XName 0 "bad space")) "invalid term identity or hint"
  checkBadUnit (T.XTypeAbs (T.XTyVar (-9223372036854775808)) T.XBot (T.XIntTerm 0)) "type identity outside legacy decimal domain"
  let goodTerm=T.XIntTerm 41
      goodIface=U.UnitInterface "AdmissionProbe" [] [] [] [] [] [] (U.fingerprint (Pretty.prettyTerm goodTerm))
  accepted <- expect "production checker still admits valid raw syntax" (Storage.checkUnit (U.UnitObject goodIface goodTerm))
  case accepted of U.CheckedUnitObject _ _ -> pure (); U.UnitObject _ _ -> error "production failed to establish checked evidence"
  putStrLn "PASS production-admission-distinct-from-raw-codec"


-- Keep the source key and the actual shared binary empty
-- context/int-only raw body fixed. Only the caller's expected datatype list
-- changes. A body that does not mention Other must not bypass key/context
-- binding, including after a genuine invocation-local memo was established.
-- Compare the localized proof edit to the full canonical graph traversal.
-- Pretty output intentionally forgets XThen association; compare formal nodes.
sourceNormalizationControls = do
  let var = T.XTyVar 3
      chain n = foldl T.XThen T.XRefl (replicate n T.XRefl)
      term phi = T.XTypeApp (T.XIntTerm 0) phi
      x = T.XName 4 "x"
      ty = T.XCon "Int" []
      trees = [term (T.XOuter var (T.XInner (chain n))) | n <- [0..48]]
        ++ [ T.XAbs x ty (term (chain 7))
           , T.XApp (term (chain 8)) (term (chain 8))
           , T.XWithData [] (T.XLet x (term (chain 5)) (term (chain 6)))
           , T.XLetRec [(x,ty,term (chain 9))] (term (chain 3))
           , T.XCase (term (chain 6)) ty [T.XAlternative (T.XDefaultPattern T.Nothing) (term (chain 4))]
           ]
  forM_ trees $ \input -> do
    graph <- expect "complete reference syntax graph" (W.planGraph W.defaultLimits [A.toXTerm input])
    [root] <- pure (W.graphRoots graph)
    full <- expect "whole-graph normalization"
      (Source.finalSyntaxRun graph [Source.FinalVisit root (Source.FinalTerm input)] []
        (Source.FinalSyntaxState T.MapEmpty T.MapEmpty 0 0 0))
    original <- expect "reference term" (Source.finalSyntaxTerm full)
    edit <- expect "localized normalization" (Source.editProofs input)
    let candidate = case edit of T.Nothing -> input; T.Just changed -> changed
    a <- W.encode W.defaultLimits 2 [A.toXTerm original] >>= expect "normalized reference shape"
    b <- W.encode W.defaultLimits 2 [A.toXTerm candidate] >>= expect "normalized candidate shape"
    same <- Storage.sameBytes a b; need "localized normalization changed exact syntax" same
  let near = foldr (\_ inside -> W.VNode 8 [inside]) (W.VInt 0) [1..255::Int]
  case (Source.smallFinalValue near, Source.smallFinalValue (W.VNode 8 [near]),
        Source.smallFinalValue (W.VNode (-1) []), Source.smallFinalValue (W.VNode 58 [W.VNode 58 []])) of
    (T.Just False,T.Nothing,T.Nothing,T.Just True) -> pure ()
    _ -> error "small-source geometry did not respect depth/tag/nested boundaries"
  case Source.smallFinalValue (W.VText (B.literal (replicate 262145 'a'))) of
    T.Nothing -> pure (); _ -> error "small-source geometry failed to cap text work"

sourceAdmissionTests directory = do
  sourceNormalizationControls
  exists <- doesPathExist directory; need "fresh source-admission directory" (not exists); createDirectory directory
  bracket (P.acquireFileLock (B.literal (directory ++ "/.lock"))) P.releaseFileLock $ \_ -> do
    object <- expect "actual int-only empty-context raw inference" (InferenceUnit.compileLoweredGroup "RawGroup" [] [] [("value",T.Nothing,T.SIntLit 41)])
    let encoded=Q.encodeSourceDatatypes []
        key=U.pack ["MLF-SOURCE-CRATE-QUERY-7","binary-source-admission","compiler","member","bindings",encoded,"source-group","contracts","scope"]
        path=directory ++ "/record.mlfq"
        other=[T.DataDecl "Other" [] [T.ConstructorDecl "Other" []]]
        mismatch="cached source query datatype context mismatch"
        missing="source query context cache miss"
        invalid="invalid source query context reference"
        readCurrent previous declarations = Q.readSourceCacheFileWithWindow previous (B.literal directory) key "RawGroup" [] declarations ["value"] (B.literal path)
        rejected label expected (next,reused,result) = do
          need (label ++ " structural miss clears memo") (null next && not reused)
          case result of
            T.Left message -> need (label ++ " exact error precedence") (message == expected)
            T.Right _ -> error ("accepted " ++ label)
        accepted label expectedReuse (next,reused,result) = do
          raw <- expect label result
          need (label ++ " actual verified memo") (not (null next) && reused == expectedReuse)
          need (label ++ " exact complete object") (U.encodeObject raw == U.encodeObject object && U.encodeInterface (U.objectInterface raw) == U.encodeInterface (U.objectInterface object))
          pure next
    Storage.write 2 (B.literal path) [W.VNode 300 [W.VText key,A.toRawUnitObject object]]
      >>= expect "write old source record with the exact current key"
    originalSha <- P.byteArrayFromString key >>= P.byteArrayDigest
    forM_ [False,True] $ \strict -> do
      old <- Q.readLocalSourceFile strict [] (B.literal directory)
        originalSha encoded "RawGroup" [] [] ["value"] (B.literal path)
      rejected "unaddressed source record is a miss" "unsupported source query cache format" old
    Q.writeSourceCached T.Nothing (B.literal directory) (B.literal path) key object
      >>= expect "publish current source record"

    -- Fixed complete inputs guarantee both sample arms on every executable and
    -- checkout path. Damage only the ICH, with a valid canonical CRC and body.
    forM_ [("0","f6af59bc522f44fbb7a149eb635a732a674008f58115d49889207325aef2f6eb",False),
           ("61","07b64870cd2a03ed8e27d6174b0195fd0d7370e0775b69ca8e79c452e3753b22",True)] $
      \(crate,expected,sampled) -> do
        let full = U.pack ["MLF-SOURCE-CRATE-QUERY-7",crate,"compiler","member","bindings",
                           encoded,"source-group","contracts","scope"]
            target = B.literal (directory ++ "/audit-" ++ B.unpack crate ++ ".mlfq")
        sha <- P.byteArrayFromString full >>= P.byteArrayDigest
        need "independent full-input SHA selects expected sample arm" (sha == expected && Q.sampledSourceInput sha == sampled)
        Q.writeSourceCached T.Nothing (B.literal directory) target full object >>= expect "write fingerprint record"
        rawBytes <- Storage.readRaw target >>= expect "actual fingerprint record bytes"
        roots <- W.decode W.defaultLimits 2 rawBytes >>= expect "actual fingerprint record"
        let loadInput digest strict = Q.readLocalSourceFile strict [] (B.literal directory)
              digest encoded "RawGroup" [] [] ["value"] target
            tryAudit = loadInput sha
            other = B.literal (replicate 64 '0')
            address = W.VText sha
        raw <- byteList rawBytes
        case splitAt 76 raw of
          (before,crc:after) -> fromBytes (before ++ (P.xorInt crc 1 : after)) >>= \bad ->
            Storage.writeRaw target bad >>= expect "damage outer CRC"
          _ -> error "missing CRC in source fixture"
        -- Wrong address wins even when full decoding would have failed the CRC.
        forM_ [False,True] $ \strict -> do
          loadInput other strict >>= rejected "wrong address before CRC" "cached query key mismatch"
          tryAudit strict >>= rejected "matching address still checks CRC" "binary checksum mismatch"
        Storage.write 2 target [W.VText "",W.VInt 1] >>= expect "short symbol area"
        tryAudit False >>= rejected "short address safely misses" "cached query key mismatch"
        let inline = Q.localPayloadFields T.Nothing object
        emitted <- Q.encodeLocalRecord sha inline >>= expect "single-plan inline record"
        slot <- Q.slotResultHash sha inline >>= expect "reference slot hash"
        expectedBytes <- W.encode W.defaultLimits 2 [address,W.VNode 305 ([address,W.VText slot] ++ inline)]
          >>= expect "independently encode final slot"
        same <- Storage.sameBytes emitted expectedBytes
        need "patched record is the exact canonical encoding" same
        damagedSlot <- byteList emitted >>= \raw -> case splitAt 76 raw of
          (prefix,c:rest) -> fromBytes (prefix ++ (P.xorInt c 1 : rest))
          _ -> error "truncated result slot fixture"
        Storage.writeRaw target damagedSlot >>= expect "damage slot CRC"
        loadInput other True >>= rejected "slot address rejects before CRC" "cached query key mismatch"
        tryAudit True >>= rejected "slot address hit still checks CRC" "binary checksum mismatch"
        Storage.writeRaw target emitted >>= expect "write inline slot"
        (_,_,checkedSlot) <- tryAudit True
        actualSlot <- expect "verified inline slot" checkedSlot
        need "inline slot retained full raw body" (U.encodeObject actualSlot == U.encodeObject object)
        forM_ [[W.VText Q.resultSlot],[W.VNode 42 [W.VText Q.resultSlot]]] $ \aliased -> do
          safe <- Q.encodeLocalRecord sha aliased >>= expect "literal placeholder alias"
          fallback <- Q.encodeFallbackLocalRecord sha aliased >>= expect "independent result hash encoder"
          equal <- Storage.sameBytes safe fallback
          need "placeholder alias wrote through a semantic field" equal
        need "colliding stored digest must use the independent encoder"
          (Q.slotConflicts sha [W.Symbol Q.resultSlot 64,W.Symbol sha 64])
        ich <- Q.localResultHash sha inline >>= expect "inline raw ICH"
        Storage.write 2 target [address,W.VNode 302 ([address,W.VText ich] ++ inline)]
          >>= expect "two-root inline source record"
        (_,_,inlineHit) <- tryAudit True
        checkedInline <- expect "inline checked hit" inlineHit
        need "inline raw body preserved" (U.encodeObject checkedInline == U.encodeObject object)
        case roots of
          [W.VText prefix,payload@(W.VNode 303 [ref,W.VText seen,result,header,body])] | prefix == sha && seen == sha -> do
            (_,stats) <- expect "single-root resource demand" (W.planMeasured W.defaultLimits [payload])
            let work = W.resourceExpandedWork stats
                cap n = case W.defaultLimits of
                  W.Limits z c t total nodes edges depth _ -> W.Limits z c t total nodes edges depth n
                  W.IndexedText _ -> error "expected ordinary default wire limits"
            W.encode (cap work) 2 [address,payload] >>= reject "address exceeds exact single-root work cap"
            fallback <- Q.encodeAddressedSource (cap work) address payload >>= expect "preserve prior wire budget"
            legacy <- W.decode (cap work) 2 fallback >>= expect "budget fallback checked under original cap"
            need "only the original single-root representation fits" (sameValues legacy [payload])
            Q.encodeAddressedSource (cap (work-1)) address payload >>= reject "fallback cannot bypass resource cap"
            let byteCap = case W.defaultLimits of
                  W.Limits _ c t total nodes edges depth limit ->
                    let size = W.resourceBytes stats
                    in W.Limits size c (min size t) (min size total) nodes edges depth limit
                  W.IndexedText _ -> error "expected ordinary default wire limits"
            W.encode byteCap 2 [address,payload] >>= reject "extra root exceeds exact single-root file size"
            fallbackBytes <- Q.encodeAddressedSource byteCap address payload >>= expect "exact file-size fallback"
            oldBytes <- W.encode byteCap 2 [payload] >>= expect "original size-limited encoding"
            sameBytes <- Storage.sameBytes fallbackBytes oldBytes
            need "file-size fallback preserves exact prior bytes" sameBytes
            Storage.write 2 target [address,W.VNode 303 [ref,W.VText other,result,header,body]]
              >>= expect "valid CRC with detached address"
            tryAudit False >>= rejected "matching prefix cannot authorize another payload"
              "source query address disagrees with payload"
            Storage.write 2 target [address,W.VNode 303 [ref,address,W.VText other,header,body]]
              >>= expect "mutate only result hash, with a correct CRC"
          _ -> error "expected published addressed source fingerprint"
        (_,_,ordinary) <- tryAudit False
        case ordinary of
          T.Left message -> need "sampled default rejects wrong ICH" (sampled && message == "cached source result fingerprint mismatch")
          T.Right _ -> need "unsampled default accepts checked value" (not sampled)
        tryAudit True >>= rejected "full mode always detects wrong ICH" "cached source result fingerprint mismatch"
    bytes <- readBounded path
    graph <- W.decodeGraph W.defaultLimits 2 bytes >>= expect "actual binary source record"
    reference <- case W.graphRoots graph of
      [_,root] -> do
        value <- expect "actual source root" (W.lookupGraphNode graph root)
        case value of
          W.GNode 303 [ref,_,_,_,_] -> expect "current source context reference" (A.fromGraphText graph ref)
          W.GNode 306 [_,_,ref,_,_] -> expect "current source context reference" (A.fromGraphText graph ref)
          _ -> error "source-admission fixture did not publish a current shared record"
      _ -> error "source-admission root inventory"
    let contextPath=B.unpack (Q.sourceContextPath (B.literal directory) reference)
    contextBytes <- readBounded contextPath
    digest <- P.byteArrayDigest contextBytes
    need "source-admission content address is exact physical binary bytes" (digest == reference)
    contextGraph <- W.decodeGraph W.defaultLimits 1 contextBytes >>= expect "actual source context schema"
    declarations <- case W.graphRoots contextGraph of
      [root] -> expect "actual source typed context" (A.fromGraphDataContext contextGraph root)
      _ -> error "source context root inventory"
    need "source-admission actual context is empty" (null declarations)
    readCurrent [] other >>= rejected "cold unchanged key but wrong expectedDS" mismatch
    memo <- readCurrent [] [] >>= accepted "establish real empty-context memo" False
    _ <- readCurrent memo [] >>= accepted "same context genuine memo hit" True
    readCurrent memo other >>= rejected "warm unchanged key wrong expectedDS with carrier present" mismatch
    -- A cooperating private fixture owns the actual lock throughout these
    -- visibility tests. This is not a guarantee for lock-ignoring mutation.
    bracket (renameFile contextPath (contextPath ++ ".held")) (\_ -> renameFile (contextPath ++ ".held") contextPath) $ \_ -> do
      readCurrent [] other >>= rejected "cold missing carrier precedes expectedDS mismatch" missing
      readCurrent memo other >>= rejected "warm structural miss needs actual carrier" missing
      _ <- readCurrent memo [] >>= accepted "unchanged verified memo is independent of subsequent carrier IO" True
      pure ()
    broken <- fromBytes [0,1,2]
    bracket (saveBytes contextPath broken) (\_ -> saveBytes contextPath contextBytes) $ \_ -> do
      readCurrent [] other >>= rejected "corrupt carrier digest precedes expectedDS mismatch" invalid
      readCurrent memo other >>= rejected "warm structural miss validates carrier digest first" invalid
    readCurrent memo other >>= rejected "restored carrier still rejects wrong expectedDS" mismatch
    keyFields <- expect "source key fields" (U.unpack key)
    let compactFields=take 5 keyFields ++ drop 6 keyFields
        retiredBinaryPath=B.literal (directory ++ "/retired-shared.mlfq")
    case Q.localPayloadFields (T.Just reference) object of
      [ref,header,body] -> Storage.write 2 retiredBinaryPath
        [W.VNode 301 [ref,W.VNode 1 (map W.VText compactFields),header,body]]
        >>= expect "install retired shared binary with its actual carrier"
      _ -> error "expected a shared source payload"
    forM_ [False,True] $ \strict ->
      Q.readLocalSourceFile strict memo (B.literal directory) originalSha encoded "RawGroup" [] [] ["value"] retiredBinaryPath
      >>= rejected "retired shared binary clears verified memo" "unsupported source query cache format"
    let unsupportedPath=directory ++ "/unsupported.mlfq"
    writeFile unsupportedPath "MLF-QUERY-CACHE-UNSUPPORTED"
    Q.readSourceCacheFileWithWindow [] (B.literal directory) key "RawGroup" [] [] ["value"] (B.literal unsupportedPath)
      >>= rejected "unsupported source format is a miss" "unsupported source query cache format"
    putStrLn "PASS source-key-context-admission-and-priority"

-- Regression controls for all three canonical builtin authority branches.
releaseReadPair prefix = do
  iface <- CrateArtifact.readInterface (B.literal (prefix ++ ".mlfci")) >>= expect "release control checked interface"
  object <- CrateArtifact.readObject (B.literal (prefix ++ ".mlfco")) iface >>= expect "release control checked object"
  pure object

releaseBuiltinBranches directory = do
  binary <- releaseReadPair (directory ++ "/builtin")
  scalar <- scalarProjection binary
  root <- releaseReadPair (directory ++ "/seed")
  let current = CrateArtifact.builtinCrateIdentity
      compiler = B.literal (replicate 64 'c')
      key = B.literal (replicate 128 'd')
      row identity = Json.Object [("identity",Json.str identity),("key",Json.str key)]
      builtin = CrateArtifact.objectInterface binary
      replaceIdentityModules identity modules iface = case iface of
        CrateArtifact.CrateInterface _ dependencies _ exports imports datatypes classes instances layouts bindings entry fingerprint protection frontend ->
          CrateArtifact.CrateInterface identity dependencies modules exports imports datatypes classes instances layouts bindings entry fingerprint protection frontend
      ownership label identity modules expected = case CrateArtifact.validateBuiltinOwnership (replaceIdentityModules identity modules builtin) of
        T.Left message -> need label (message == expected)
        T.Right _ -> error ("accepted ownership regression: " ++ label)
  need "fixed current builtin authority" (current == "mlf:builtin-shared-haskell-v1:16")
  need "builtin localPrefix uses canonical compiler cache"
    (Release.localPrefix "/cache" compiler (row current) == ("/cache/.queries/builtin-prelude/" P.++ compiler P.++ "/unit"))
  need "ordinary localPrefix keeps release key cache"
    (Release.localPrefix "/cache" compiler (row "binary-package/1/library") == ("/cache/.releases/" P.++ compiler P.++ "/" P.++ key P.++ "/unit"))
  Release.verifyPrelude binary
  Release.verifyPrelude scalar
  Release.verifyPrelude root
  ownership "obsolete prelude owner" "mlf:builtin-prelude:1" ["MLF.Primitive"] "stale or forged builtin crate identity"
  ownership "stale shared ABI owner" "mlf:builtin-shared-haskell-v1:10" ["MLF.Primitive"] "stale or forged builtin crate identity"
  ownership "preceding shared ABI owner" "mlf:builtin-shared-haskell-v1:15" ["MLF.Primitive","Prelude"] "stale or forged builtin crate identity"
  ownership "ordinary forged owner" "other/library" ["MLF.Primitive"] "stale or forged builtin crate identity"
  ownership "retired prelude ownership" current ["Prelude"] "builtin crate must own exactly MLF.Primitive"
  ownership "extra builtin module" current ["MLF.Primitive","Prelude"] "builtin crate must own exactly MLF.Primitive"
  putStrLn "PASS release-canonical-builtin-paths-ownership-binary-scalar"

releaseForgedCurrent directory = do
  canonical <- releaseReadPair (directory ++ "/builtin")
  fragments <- case CrateArtifact.objectFragments canonical of
    [] -> error "canonical builtin must have a typed fragment"
    first:rest -> do
      let changedInterface = case U.objectInterface first of
            U.UnitInterface name dependencies exports datatypes classes instances bindings fingerprint ->
              U.UnitInterface (name P.++ ".noncanonical-release-control") dependencies exports datatypes classes instances bindings fingerprint
          -- Terms, types and bindings remain exact. Change only the checked
          -- fragment inventory label, then recompute its real pooled checksum.
          changed = U.UnitObject changedInterface (U.objectTerm first)
      pure (changed:rest)
  let forged = CrateArtifact.makeObject (CrateArtifact.objectInterface canonical) fragments
      iface = CrateArtifact.objectInterface forged
  need "forged control retains exact current identity and ownership"
    (CrateArtifact.crateId iface == "mlf:builtin-shared-haskell-v1:16" &&
     CrateArtifact.crateModules iface == CrateArtifact.crateModules (CrateArtifact.objectInterface canonical))
  _ <- expect "forged control passes complete ordinary typed linking" (CrateArtifact.linkCheckedObjects [forged] (CrateArtifact.crateId iface))
  need "forged control is genuinely noncanonical" (CrateArtifact.encodeObject forged /= CrateArtifact.encodeObject canonical)
  putStrLn "PASS release-forged-current-fully-typed"
  Release.verifyPrelude forged
  error "accepted noncanonical current builtin"

-- Bounded-root codec regression helpers. Keep this block dependency-free:
-- it uses only ArtifactBinary.hs's existing W/A/T/P/B aliases and imports.
-- rbSelfTests is silent so the constructors command's stdout stays unchanged.
rbNeed :: String -> Bool -> IO ()
rbNeed name ok = unless ok (error name)
rbExpect :: String -> T.Either P.String a -> IO a
rbExpect name result = case result of
  T.Left message -> error (name ++ ": " ++ B.unpack message)
  T.Right value -> pure value
rbContains :: String -> String -> Bool
rbContains wanted actual = take (length wanted) actual == wanted ||
  case actual of [] -> False; _:rest -> rbContains wanted rest
rbReject :: String -> T.Either P.String a -> IO ()
rbReject name result = case result of
  T.Left _ -> pure ()
  T.Right _ -> error (name ++ ": unexpectedly accepted")
rbRejectWith :: String -> String -> T.Either P.String a -> IO ()
rbRejectWith name wanted result = case result of
  T.Left message -> rbNeed (name ++ ": " ++ B.unpack message) (rbContains wanted (B.unpack message))
  T.Right _ -> error (name ++ ": unexpectedly accepted")
rbLeft :: String -> T.Either P.String a -> IO P.String
rbLeft name result = case result of
  T.Left message -> pure message
  T.Right _ -> error (name ++ ": unexpectedly accepted")

rbLimits :: P.Int -> W.Limits
rbLimits work = W.Limits 200000 4096 100000 150000 4096 16384 64 work
rbWork, rbNodes, rbEdges, rbSymbols, rbSingle, rbTotal, rbDepth
  :: P.Int -> W.Limits -> W.Limits
rbWork x (W.Limits a b c d e f g _) = W.Limits a b c d e f g x
rbWork _ (W.IndexedText _) = error "expected ordinary wire limits"
rbNodes x (W.Limits a b c d _ f g h) = W.Limits a b c d x f g h
rbNodes _ (W.IndexedText _) = error "expected ordinary wire limits"
rbEdges x (W.Limits a b c d e _ g h) = W.Limits a b c d e x g h
rbEdges _ (W.IndexedText _) = error "expected ordinary wire limits"
rbSymbols x (W.Limits a _ c d e f g h) = W.Limits a x c d e f g h
rbSymbols _ (W.IndexedText _) = error "expected ordinary wire limits"
rbSingle x (W.Limits a b _ d e f g h) = W.Limits a b x d e f g h
rbSingle _ (W.IndexedText _) = error "expected ordinary wire limits"
rbTotal x (W.Limits a b c _ e f g h) = W.Limits a b (min c x) x e f g h
rbTotal _ (W.IndexedText _) = error "expected ordinary wire limits"
rbDepth x (W.Limits a b c d e f _ h) = W.Limits a b c d e f x h
rbDepth _ (W.IndexedText _) = error "expected ordinary wire limits"

rbBytes :: P.ByteArray -> IO [P.Int]
rbBytes bytes = P.lengthByteArray bytes >>= \n -> mapM (P.readByteArray bytes) [0..n-1]
rbFromBytes :: [P.Int] -> IO P.ByteArray
rbFromBytes values = do
  bytes <- P.newByteArray (fromIntegral (length values)) 0
  forM_ (zip [0..] values) $ \(i,v) -> P.writeByteArray bytes i v
  pure bytes
rbCRC :: P.ByteArray -> IO ()
rbCRC bytes = do
  n <- P.lengthByteArray bytes
  crc <- W.checksum bytes n
  _ <- W.putBits bytes 608 32 crc
  pure ()
-- Clear existing bits before replacement; ordinary putBits ORs partial bytes.
rbOverwrite :: P.ByteArray -> P.Int -> P.Int -> P.Int -> IO ()
rbOverwrite bytes position width value =
  forM_ [0..width-1] $ \i -> do
    let bit = position+i
        index = div bit 8
        mask = P.shiftLInt 1 (mod bit 8)
    old <- P.readByteArray bytes index
    let cleared = P.andInt old (P.xorInt 255 mask)
        next = if P.andInt (P.unsignedShiftRInt value i) 1 == 0
               then cleared else P.orInt cleared mask
    P.writeByteArray bytes index next
rbChanged :: P.ByteArray -> (P.ByteArray -> IO ()) -> Bool -> IO P.ByteArray
rbChanged original edit refresh = do
  bytes <- rbBytes original >>= rbFromBytes
  edit bytes
  if refresh then rbCRC bytes else pure ()
  pure bytes

rbTextBytes :: P.String -> P.Int
rbTextBytes = sum . map width . B.unpack
  where
    width c | P.charCode c < 128 = 1
            | P.charCode c < 2048 = 2
            | P.charCode c < 65536 = 3
            | otherwise = 4
rbExpanded :: W.Value -> (P.Int,P.Int)
rbExpanded value = case value of
  W.VInt _ -> (1,0)
  W.VBits _ -> (1,0)
  W.VText text -> (1,rbTextBytes text)
  W.VNode _ children -> let pairs = map rbExpanded children
    in (1 + sum (map fst pairs),sum (map snd pairs))
rbTotals :: [W.Value] -> (P.Int,P.Int)
rbTotals roots = let pairs = map rbExpanded roots
  in (sum (map fst pairs),sum (map snd pairs))
rbSame :: W.Value -> W.Value -> Bool
rbSame (W.VInt a) (W.VInt b) = a == b
rbSame (W.VBits a) (W.VBits b) = a == b
rbSame (W.VText a) (W.VText b) = a == b
rbSame (W.VNode a xs) (W.VNode b ys) =
  a == b && length xs == length ys && and (zipWith rbSame xs ys)
rbSame _ _ = False
rbValues :: [W.Value] -> [W.Value] -> Bool
rbValues xs ys = length xs == length ys && and (zipWith rbSame xs ys)
rbGraphValue :: W.Graph -> P.Int -> W.Value -> IO ()
rbGraphValue graph index value = do
  node <- rbExpect "graph lookup" (W.lookupGraphNode graph index)
  case (node,value) of
    (W.GInt a,W.VInt b) -> rbNeed "graph integer" (a == b)
    (W.GBits a,W.VBits b) -> rbNeed "graph bits" (a == b)
    (W.GText a,W.VText b) -> rbNeed "graph text" (a == b)
    (W.GNode a xs,W.VNode b ys) -> do
      rbNeed "graph constructor/arity" (a == b && length xs == length ys)
      zipWithM_ (rbGraphValue graph) xs ys
    _ -> error "graph/value kind mismatch"

rbRoundtrip :: String -> W.Limits -> P.Int -> [W.Value] -> IO (P.ByteArray,W.Graph)
rbRoundtrip name lim aggregate roots = do
  (tables,used) <- rbExpect (name ++ " plan") (W.planRootBounded lim aggregate roots)
  geometry <- rbExpect (name ++ " layout") (W.layout lim tables)
  let (expandedNodes,expandedText) = rbTotals roots
  rbNeed (name ++ " exact work") (used == expandedNodes+expandedText)
  bytes <- W.encodeRootBounded lim aggregate 7 roots >>= rbExpect (name ++ " encode")
  planned <- W.encodeTables 7 geometry tables >>= rbExpect (name ++ " exact-plan encoding")
  xs <- rbBytes bytes
  ys <- rbBytes planned
  rbNeed (name ++ " same-plan bytes") (xs == ys)
  graph <- W.decodeGraphRootBounded lim aggregate 7 bytes >>= rbExpect (name ++ " decode")
  rbNeed (name ++ " root count") (length (W.graphRoots graph) == length roots)
  zipWithM_ (rbGraphValue graph) (W.graphRoots graph) roots
  stats <- rbExpect (name ++ " stats") (W.graphResourceStats graph)
  size <- P.lengthByteArray bytes
  summarized <- rbExpect (name ++ " retained work summaries") (W.graphExpandedWork graph)
  rbNeed (name ++ " exact retained work including repeated roots") (summarized == used)
  plannedGraph <- rbExpect (name ++ " planned graph") (W.planGraph (rbWork aggregate lim) roots)
  plannedWork <- rbExpect (name ++ " planned retained work") (W.graphExpandedWork plannedGraph)
  rbNeed (name ++ " planned graph charges the same expanded forest") (plannedWork == used)
  rbNeed (name ++ " resource expansion")
    (W.resourceExpandedNodes stats == expandedNodes &&
     W.resourceExpandedTextBytes stats == expandedText &&
     W.resourceExpandedWork stats == used && W.resourceBytes stats == size)
  case tables of
    W.Tables symbols entries ids sy no ro ed -> do
      rbNeed (name ++ " physical counts")
        (W.resourceSymbols stats == sy && W.resourceNodes stats == no &&
         W.resourceEdges stats == ed && ro == fromIntegral (length roots) &&
         no == fromIntegral (length entries) && sy == fromIntegral (length symbols) &&
         ids == W.graphRoots graph)
      rbNeed (name ++ " physical text")
        (W.resourceSymbolBytes stats == sum [n | W.Symbol _ n <- symbols])
  pure (bytes,graph)

rbScaled :: IO ()
rbScaled = do
  let bomb 0 = W.VInt 0
      bomb n = let c = bomb (n-1) in W.VNode 9 [c,c]
  forM_ [0..8 :: Int] $ \depth -> do
    let root = bomb depth
        work = 2 ^ (depth+1) - 1 :: P.Int
        lim = rbLimits work
        roots = replicate 3 root
    (bytes,_) <- rbRoundtrip ("scaled DAG " ++ show depth) lim (3*work) roots
    rbReject "aggregate-minus-one" (W.planRootBounded lim (3*work-1) roots)
    W.decodeGraphRootBounded lim (3*work-1) 7 bytes >>= rbReject "reader aggregate"
    rbReject "subtree-minus-one" (W.planRootBounded (rbWork (work-1) lim) (3*work) roots)
    W.decodeGraphRootBounded (rbWork (work-1) lim) (3*work) 7 bytes >>= rbReject "reader subtree"
    rbReject "ordinary plan policy" (W.plan lim roots)
    W.decodeGraph lim 7 bytes >>= rbReject "ordinary graph policy"
    W.decode lim 7 bytes >>= rbReject "ordinary Value policy"
  let text = B.literal "\NULéα😀"
      root = W.VNode 7 [W.VText text,W.VText text]
  (tables,used) <- rbExpect "unicode plan" (W.planRootBounded (rbLimits 21) 63 (replicate 3 root))
  rbNeed "unicode exact work" (used == 63)
  case tables of
    W.Tables _ _ ids sy no ro ed ->
      rbNeed "unicode sharing" (sy == 1 && no == 2 && ro == 3 && ed == 2 && ids == [1,1,1])
  _ <- rbRoundtrip "repeated unicode" (rbLimits 21) 63 (replicate 3 root)
  let chain 0 = W.VInt 0
      chain n = W.VNode 1 [chain (n-1)]
  (deep,_) <- rbRoundtrip "depth exact" (rbDepth 4 (rbLimits 4)) 8 [chain (3::Int),chain 3]
  W.decodeGraphRootBounded (rbDepth 3 (rbLimits 4)) 8 7 deep >>= rbRejectWith "reader depth" "depth"
  rbRejectWith "writer depth" "depth" (W.planRootBounded (rbDepth 3 (rbLimits 4)) 8 [chain (3::Int)])

rbPhysical :: IO ()
rbPhysical = do
  let ample = rbLimits 100
      cap name tight aggregate roots = do
        rbNeed (name ++ " valid test limits") (W.validLimits tight)
        rbReject (name ++ " plan") (W.planRootBounded tight aggregate roots)
        W.encodeRootBounded tight aggregate 7 roots >>= rbReject (name ++ " encode")
        (wire,_) <- rbRoundtrip (name ++ " ample") ample aggregate roots
        W.decodeGraphRootBounded tight aggregate 7 wire >>= rbReject (name ++ " decode")
  cap "global nodes" (rbNodes 1 ample) 2 [W.VInt 1,W.VInt 2]
  cap "global symbols" (rbSymbols 1 ample) 4 [W.VText "a",W.VText "b"]
  cap "global symbol bytes" (rbTotal 3 ample) 6 [W.VText "ab",W.VText "cd"]
  cap "single symbol" (rbSingle 3 ample) 5 [W.VText "abcd"]
  cap "global edges" (rbEdges 2 ample) 5
    [W.VNode 1 [W.VInt 0,W.VInt 0],W.VNode 2 [W.VInt 0]]
  cap "root count" (rbEdges 2 ample) 3 (replicate 3 (W.VInt 0))
  let shared = rbEdges 2 (rbNodes 2 (rbSymbols 1 (rbTotal 1 ample)))
  _ <- rbRoundtrip "shared physical caps" shared 10
    (replicate 2 (W.VNode 1 [W.VText "x",W.VText "x"]))
  let byte80 = W.Limits 80 0 0 0 16 16 64 100
  (empty,_) <- rbRoundtrip "minimum file" byte80 0 []
  size <- P.lengthByteArray empty
  rbNeed "minimum size" (size == 80)
  (planned,_) <- rbExpect "legacy plan/layout separation" (W.planRootBounded byte80 1 [W.VInt 0])
  rbRejectWith "layout byte cap" "file byte limit" (W.layout byte80 planned)
  W.encodeRootBounded byte80 1 7 [W.VInt 0] >>= rbRejectWith "encoder byte cap" "file byte limit"
  (wire,_) <- rbRoundtrip "ample byte cap" ample 1 [W.VInt 0]
  W.decodeGraphRootBounded byte80 1 7 wire >>= rbReject "reader byte cap"

rbOrdinary :: IO ()
rbOrdinary = do
  let lim = rbLimits 1000
  (empty,_) <- rbRoundtrip "empty zero" (rbLimits 0) 0 []
  rbReject "nonempty zero aggregate" (W.planRootBounded lim 0 [W.VInt 0])
  rbReject "nonempty zero subtree" (W.planRootBounded (rbLimits 0) 1 [W.VInt 0])
  forM_ [-1,2147483648,minBound,maxBound :: P.Int] $ \aggregate -> do
    rbRejectWith "invalid aggregate plan" "invalid binary root-work budget" (W.planRootBounded lim aggregate [])
    W.encodeRootBounded lim aggregate 7 [] >>= rbRejectWith "invalid aggregate encode" "invalid binary root-work budget"
    W.decodeGraphRootBounded lim aggregate 7 empty >>= rbRejectWith "invalid aggregate decode" "invalid binary root-work budget"
  _ <- rbRoundtrip "maximum aggregate" lim 2147483647 [W.VInt 42]
  (one,_) <- rbRoundtrip "one root" lim 1 [W.VInt 1]
  W.decodeGraphRootBounded lim 0 7 one >>= rbReject "reader zero aggregate"
  forM_ [-1,2147483648 :: P.Int] $ \schema -> do
    W.encodeRootBounded lim 1 schema [W.VInt 1] >>= rbRejectWith "encoder schema" "schema"
    W.decodeGraphRootBounded lim 1 schema one >>= rbRejectWith "decoder schema" "schema"
  let invalid = W.Limits 79 0 0 0 1 1 1 1
  rbRejectWith "invalid limits plan" "invalid binary codec limits" (W.planRootBounded invalid 1 [])
  W.decodeGraphRootBounded invalid 1 7 empty >>= rbRejectWith "invalid limits decode" "invalid binary codec limits"
  rbNeed "defaults unchanged"
    (W.maxExpandedWork W.defaultLimits == 67108864 && W.maxBytes W.defaultLimits == 268435456 &&
     W.maxSymbols W.defaultLimits == 1048576 && W.maxSymbolBytes W.defaultLimits == 16777216 &&
     W.maxTotalSymbolBytes W.defaultLimits == 134217728 && W.maxNodes W.defaultLimits == 4194304 &&
     W.maxEdges W.defaultLimits == 16777216 && W.maxDepth W.defaultLimits == 16384)
  let scalars = [W.VInt minBound,W.VInt maxBound,W.VInt (-1),W.VInt 0,
        W.VBits minBound,W.VBits maxBound,W.VBits (-1),W.VBits 0,
        W.VText "",W.VText (B.literal "Aé😀\NUL")]
      samples = [[],scalars,[W.VNode 0 [],W.VNode 2147483647 [W.VInt 0,W.VText "x"]],
        replicate 3 (W.VNode 2 [W.VText "same",W.VText "same"]),
        -- Seventeen nodes give five-bit IDs. Each 23-bit unary node
        -- moves the following header back one bit modulo eight.
        [W.VNode tag [W.VInt 0] | tag <- [112..127]],
        [W.VNode tag (replicate n (W.VInt 0)) | tag <- [127,128], n <- [127,128]]]
  forM_ samples $ \roots -> do
    old <- W.encode lim 7 roots >>= rbExpect "ordinary encode"
    (new,graph) <- rbRoundtrip "ordinary parity" lim (W.maxExpandedWork lim) roots
    xs <- rbBytes old
    ys <- rbBytes new
    rbNeed "ordinary byte identity" (xs == ys)
    values <- W.decode lim 7 new >>= rbExpect "ordinary decode"
    rbNeed "ordinary Value identity" (rbValues values roots)
    ordinary <- W.decodeGraph lim 7 new >>= rbExpect "ordinary graph"
    rbNeed "ordinary IDs" (W.graphRoots ordinary == W.graphRoots graph)

rbCRCBranches :: IO ()
rbCRCBranches = do
  forM_ [939,940 :: Int] $ \n -> do
    let work = fromIntegral n+1
        roots = replicate 2 (W.VText (B.literal (replicate n 'x')))
        lim = rbLimits work
    (wire,_) <- rbRoundtrip ("CRC threshold " ++ show n) lim (2*work) roots
    size <- P.lengthByteArray wire
    rbNeed "1023/1024 exact threshold" (size == fromIntegral n+84)
    W.decodeGraphRootBounded lim (2*work-1) 7 wire >>= rbReject "CRC aggregate"
    W.decodeGraph lim 7 wire >>= rbReject "CRC ordinary aggregate"
    corrupted <- rbChanged wire (\b -> P.writeByteArray b 82 121) False
    W.decodeGraphRootBounded lim (2*work) 7 corrupted >>= rbRejectWith "CRC corrupt" "checksum mismatch"
    bad <- rbChanged wire (\b -> P.writeByteArray b 82 192) False
    W.decodeGraphRootBounded lim (2*work) 7 bad >>= rbRejectWith "malformed stale CRC" "checksum mismatch"
    rbCRC bad
    W.decodeGraphRootBounded lim (2*work) 7 bad >>= rbRejectWith "malformed repaired CRC" "UTF-8"
  let long = W.VText (B.literal (replicate 65535 'q'))
  _ <- rbRoundtrip "symbol-section fallback" (rbLimits 65536) 131072 [long,long]
  let many = [W.VText (B.literal ("s" ++ show n)) | n <- [0..1024 :: Int]]
      (n,t) = rbTotals many
  _ <- rbRoundtrip "symbol-count fallback" (rbLimits 6) (n+t) many
  _ <- rbRoundtrip "zero-symbol fallback" (rbLimits 1) 150 [W.VBits i | i <- [0..149]]
  pure ()

rbGeometry :: P.ByteArray -> IO W.Layout
rbGeometry bytes = do
  size <- P.lengthByteArray bytes
  header <- W.runSection bytes 8 72 (W.getHeader (rbLimits 100000) 7 size) >>= rbExpect "geometry"
  case header of W.Header geometry _ -> pure geometry
rbRawTables :: W.Tables -> IO P.ByteArray
rbRawTables tables = do
  geometry <- rbExpect "explicit table geometry" (W.layout (rbLimits 100000) tables)
  W.encodeTables 7 geometry tables >>= rbExpect "explicit table wire"
rbRejectParity :: String -> String -> P.ByteArray -> IO ()
rbRejectParity name fragment bytes = do
  let lim = rbLimits 100000
  ordinary <- W.decodeGraph lim 7 bytes >>= rbLeft (name ++ " ordinary")
  values <- W.decode lim 7 bytes >>= rbLeft (name ++ " values")
  bounded <- W.decodeGraphRootBounded lim 100000 7 bytes >>= rbLeft (name ++ " bounded")
  larger <- W.decodeGraphRootBounded lim 2147483647 7 bytes >>= rbLeft (name ++ " larger")
  hinted <- W.decodeGraphWithText [B.literal (replicate 1100 'A')] lim 7 bytes >>= rbLeft (name ++ " hinted")
  rbNeed (name ++ " diagnostics") (ordinary == values && ordinary == bounded &&
                                 ordinary == larger && ordinary == hinted)
  rbNeed (name ++ " expected diagnostic: " ++ B.unpack ordinary) (rbContains fragment (B.unpack ordinary))

rbMalformed :: IO ()
rbMalformed = do
  let cases =
        [("duplicate symbol","duplicate binary symbol",
          W.Tables [W.Symbol "a" 1,W.Symbol "a" 1] [W.EText 0,W.EText 1] [0,1] 2 2 2 0),
         ("duplicate node","duplicate binary structural node",
          W.Tables [] [W.EInt 1,W.EInt 1] [0,1] 0 2 2 0),
         ("unused symbol","unused binary symbol",
          W.Tables [W.Symbol "a" 1,W.Symbol "b" 1] [W.EText 0] [0] 2 1 1 0),
         ("unused node","unused binary node",
          W.Tables [] [W.EInt 1,W.EInt 2] [0] 0 2 1 0),
         ("symbol order","symbol first-use order",
          W.Tables [W.Symbol "a" 1,W.Symbol "b" 1] [W.EText 1,W.EText 0] [0,1] 2 2 2 0),
         ("node order","node postorder",
          W.Tables [] [W.EInt 1,W.EInt 2] [1,0] 0 2 2 0),
         ("self reference","forward, cyclic, or out-of-range",
          W.Tables [] [W.ENode 0 [0]] [0] 0 1 1 1),
         ("forward reference","forward, cyclic, or out-of-range",
          W.Tables [] [W.ENode 0 [1],W.EInt 1] [0] 0 2 1 1),
         ("root reference","root reference out of range",
          W.Tables [] [W.EInt 0,W.EInt 1,W.EInt 2] [3] 0 3 1 0),
         ("symbol reference","symbol reference out of range",
          W.Tables [W.Symbol "a" 1,W.Symbol "b" 1,W.Symbol "c" 1] [W.EText 3] [0] 3 1 1 0),
         ("constructor overflow","unsigned quantity",
          W.Tables [] [W.ENode 2147483648 []] [0] 0 1 1 0),
         ("edge mismatch","edge count mismatch",
          W.Tables [] [W.EInt 0] [0] 0 1 1 1)]
  forM_ cases $ \(name,wanted,tables) -> rbRawTables tables >>= rbRejectParity name wanted
  (base,_) <- rbRoundtrip "malformed scalar base" (rbLimits 100) 1 [W.VInt 0]
  geometry <- rbGeometry base
  case geometry of
    W.Layout _ _ _ _ nodeOffset _ _ _ rootOffset _ _ _ -> do
      n <- rbChanged base (\b -> rbOverwrite b (nodeOffset*8+15) 1 1) True
      rbRejectParity "node padding" "nonzero binary section padding" n
      r <- rbChanged base (\b -> rbOverwrite b (rootOffset*8+7) 1 1) True
      rbRejectParity "root padding" "nonzero binary section padding" r
  forM_ [(8,2,"version"),(12,1,"mandatory flags"),(16,8,"schema mismatch"),
         (20,81,"header length"),(24,80,"header length"),(32,81,"sections overlap"),
         (68,2,"reference width"),(72,2,"reference width")] $ \(offset,value,wanted) -> do
    bad <- rbChanged base (\b -> rbOverwrite b (offset*8) 32 value) True
    rbRejectParity ("header " ++ show offset) wanted bad
  magic <- rbChanged base (\b -> P.writeByteArray b 0 0) False
  rbRejectParity "magic" "magic mismatch" magic
  raw <- rbBytes base
  rbFromBytes (take 79 raw) >>= rbRejectParity "short header" "truncated header"
  rbFromBytes (raw ++ [0]) >>= rbRejectParity "trailing" "header length"
  (short,_) <- rbRoundtrip "short header" (rbLimits 100) 1 [W.VNode 127 []]
  shortGeometry <- rbGeometry short
  case shortGeometry of
    W.Layout _ _ _ _ nodeOffset _ _ _ _ _ _ _ -> do
      bad <- rbChanged short (\b -> rbOverwrite b (nodeOffset*8+10) 8 127) True
      rbRejectParity "short header arity beyond edges" "unsigned quantity exceeds its limit" bad
  (tagged,_) <- rbRoundtrip "tag varint base" (rbLimits 100) 1 [W.VNode 128 []]
  tagGeometry <- rbGeometry tagged
  case tagGeometry of
    W.Layout _ _ _ _ nodeOffset _ _ _ _ _ _ _ -> do
      bad <- rbChanged tagged (\b -> rbOverwrite b (nodeOffset*8+2) 16 128) True
      rbRejectParity "noncanonical varint" "noncanonical binary varint" bad
  (large,_) <- rbRoundtrip "overflow varint base" (rbLimits 100) 1 [W.VInt minBound]
  intGeometry <- rbGeometry large
  case intGeometry of
    W.Layout _ _ _ _ nodeOffset _ _ _ _ _ _ _ -> do
      bad <- rbChanged large (\b -> rbOverwrite b (nodeOffset*8+2+9*8) 8 2) True
      rbRejectParity "overflow varint" "overflows 64 bits" bad
  (textWire,_) <- rbRoundtrip "UTF8 base" (rbLimits 1000) 941
    [W.VText (B.literal (replicate 940 'x'))]
  forM_ [("continuation",[128]),("overlong leading",[192,128]),
         ("overlong scalar",[224,128,128]),("surrogate",[237,160,128]),
         ("above Unicode",[244,144,128,128]),("invalid lead",[245,128,128,128])]
    $ \(name,prefix) -> do
      bad <- rbChanged textWire
        (\b -> forM_ (zip [82..] prefix) $ \(i,v) -> P.writeByteArray b i v) True
      rbRejectParity name "UTF-8" bad
  bad <- rbChanged textWire (\b -> P.writeByteArray b (82+939) 194) True
  rbRejectParity "truncated scalar" "truncated binary UTF-8 scalar" bad

rbSameObject :: String -> a -> a -> IO ()
rbSameObject name x y = do
  x' <- evaluate x
  y' <- evaluate y
  sx <- makeStableName x'
  sy <- makeStableName y'
  rbNeed name (eqStableName sx sy)
rbTypedBatch :: IO ()
rbTypedBatch = do
  let k1 = T.KArrow T.Star T.Star
      k2 = T.KArrow k1 k1
      roots = map A.toKind [k2,k1,k2]
  (_,graph) <- rbRoundtrip "typed graph" (rbLimits 7) 17 roots
  rbNeed "typed IDs" (W.graphRoots graph == [2,1,2])
  decoded <- rbExpect "typed batch" (A.decodeGraphMany A.ShapeKind graph (W.graphRoots graph))
  kinds <- mapM (rbExpect "typed extraction" . A.expectKind) decoded
  case (decoded,kinds) of
    ([d0,_,d2],[a,b,c]) -> do
      rbSameObject "duplicate root Decoded identity" d0 d2
      rbSameObject "duplicate root payload identity" a c
      case a of
        T.KArrow left right -> do
          rbSameObject "duplicate child identity" left right
          rbSameObject "cross-root child/root identity" left b
          case left of
            T.KArrow first second -> rbSameObject "nested child identity" first second
            _ -> error "nested Kind shape"
        _ -> error "Kind shape"
      rbNeed "typed order/values" (rbValues (map A.toKind kinds) roots)
    _ -> error "typed batch shape/count"
  let forest = concat (replicate 32 (W.graphRoots graph))
  dense <- rbExpect "dense typed batch" (A.decodeGraphMany A.ShapeKind graph forest)
  rbNeed "dense typed batch count" (length dense == length forest)
  case dense of
    d0:d1:d2:rest -> do
      rbSameObject "dense duplicate root" d0 d2
      rbSameObject "dense distant root" d0 (last rest)
      first <- rbExpect "dense tree" (A.expectKind d0)
      child <- rbExpect "dense child" (A.expectKind d1)
      case first of
        T.KArrow left right -> do
          rbSameObject "dense cross-root sharing" left child
          rbSameObject "dense sibling sharing" left right
        _ -> error "dense Kind shape"
    _ -> error "dense batch shape/count"
  rbReject "dense invalid later ID" (A.decodeGraphMany A.ShapeKind graph (forest ++ [100]))
  rbReject "dense negative ID" (A.decodeGraphMany A.ShapeKind graph ((-1):forest))
  empty <- rbExpect "empty batch" (A.decodeGraphMany A.ShapeKind graph [])
  rbNeed "empty batch count" (null empty)
  rbReject "negative ID" (A.decodeGraphMany A.ShapeKind graph [-1])
  rbReject "invalid later ID" (A.decodeGraphMany A.ShapeKind graph [2,100])
  rbReject "wrong shape" (A.decodeGraphMany A.ShapeField graph [2])
  -- Same raw ID is used under two shapes within one invocation-local memo.
  let emptyList = W.VNode 1 []
      pair = W.VNode 2 [emptyList,emptyList]
  (_,pg) <- rbRoundtrip "shape memo graph" (rbLimits 3) 3 [pair]
  good <- rbExpect "typed shape-specific pair"
    (A.decodeGraphMany (A.ShapePair (A.ShapeList A.ShapeInt) (A.ShapeList A.ShapeText)) pg (W.graphRoots pg))
  case good of
    [A.DecodedPair (A.DecodedList []) (A.DecodedList [])] -> pure ()
    _ -> error "shape-specific pair changed"
  rbReject "memo cannot reuse list as Int"
    (A.decodeGraphMany (A.ShapePair (A.ShapeList A.ShapeInt) A.ShapeInt) pg (W.graphRoots pg))
  let repeated = concat (replicate 32 (W.graphRoots pg))
  varied <- rbExpect "dense shape-specific pair"
    (A.decodeGraphMany (A.ShapePair (A.ShapeList A.ShapeInt) (A.ShapeList A.ShapeText)) pg repeated)
  rbNeed "dense shape-specific result count" (length varied == length repeated)
  rbReject "dense memo cannot reuse list as Int"
    (A.decodeGraphMany (A.ShapePair (A.ShapeList A.ShapeInt) A.ShapeInt) pg repeated)
  let fieldGraph text = do
        (_,g) <- rbRoundtrip ("field graph " ++ B.unpack text) (rbLimits 7) 14
          (replicate 2 (A.toField (T.Parameter text)))
        rbNeed "same IDs across graphs" (W.graphRoots g == [1,1])
        pure g
      fields name g = do
        ds <- rbExpect name (A.decodeGraphMany A.ShapeField g (W.graphRoots g))
        fs <- mapM (rbExpect (name ++ " extraction") . A.expectField) ds
        case fs of
          [x,y] -> rbSameObject (name ++ " intra-graph sharing") x y
          _ -> error "field batch count"
        pure fs
      names fs = [B.unpack text | T.Parameter text <- fs]
  ga <- fieldGraph "alpha"
  gb <- fieldGraph "omega"
  fa <- fields "first graph" ga
  fb <- fields "second graph" gb
  fa2 <- fields "first graph again" ga
  rbNeed "same-ID graph-local isolation"
    (names fa == ["alpha","alpha"] && names fb == ["omega","omega"] &&
     names fa2 == ["alpha","alpha"])

rbSelfTests :: IO ()
rbSelfTests = do
  rbScaled
  rbPhysical
  rbOrdinary
  rbCRCBranches
  rbMalformed
  rbTypedBatch

-- This is the only helper needed for the minimal wireCorpus integration.
-- The original oracle still decides accept/reject independently.
rbCompareGraph :: String -> T.Either P.String W.Graph -> T.Either P.String W.Graph -> IO ()
rbCompareGraph name original bounded = case (original,bounded) of
  (T.Left a,T.Left b) -> rbNeed (name ++ " bounded-root rejection parity") (a == b)
  (T.Right a,T.Right b) -> do
    rbNeed (name ++ " bounded-root root IDs") (W.graphRoots a == W.graphRoots b)
    sa <- rbExpect (name ++ " ordinary graph stats") (W.graphResourceStats a)
    sb <- rbExpect (name ++ " bounded graph stats") (W.graphResourceStats b)
    wa <- rbExpect (name ++ " ordinary work summary") (W.graphExpandedWork a)
    wb <- rbExpect (name ++ " bounded work summary") (W.graphExpandedWork b)
    rbNeed (name ++ " both decoder routes preserve exact root charging")
      (wa == W.resourceExpandedWork sa && wb == W.resourceExpandedWork sb)
    rbNeed (name ++ " bounded-root exact work")
      (W.resourceExpandedWork sa == W.resourceExpandedWork sb &&
       W.resourceBytes sa == W.resourceBytes sb)
  _ -> error (name ++ ": bounded-root decoder changed ordinary admission")

-- Fixture-only semantic forgery. Public canonicalization helpers and an exact
-- original-stamp check bind this copied serialization expression to its input.
auditStamp prefix = do
  iface <- CrateArtifact.readInterface (B.literal (prefix ++ ".mlfci")) >>= expect "audit seed interface"
  object <- CrateArtifact.readObject (B.literal (prefix ++ ".mlfco")) iface >>= expect "audit seed object"
  fragment <- case object of
    CrateArtifact.OpenCrateObject _ package -> case Open.packageFragments package of
      [(_, value)] -> pure value
      _ -> error "audit seed requires exactly one fragment"
    _ -> error "audit seed requires an open object"
  declarations <- mapM (expect "canonical audit declaration" . A.fromDataDecl . Open.declarationValue)
    (Open.declarations (Open.context fragment))
  let parameters = Open.parameters fragment
      owned = Open.bindings fragment
      stamp term = U.fingerprint (U.pack
        [U.pack (map D.prettyDeclaration declarations),
         U.pack (map (\(n,ty) -> U.pack [P.showInt (X.nameId n), X.nameHint n, Pretty.prettyType (U.normalType ty)]) parameters),
         Pretty.prettyTerm term,
         U.pack (map (\(n,ty) -> U.pack [X.nameHint n, Pretty.prettyType (U.normalType ty)]) owned)])
  need "fixture stamp matches original checked receipt" (stamp (Open.body fragment) == Open.fingerprint fragment)
  binder <- case owned of
    [(n,ty)] -> do
      need "audit seed owner is Int" (Pretty.prettyType (U.normalType ty) == "Int")
      need "audit owner is not a parameter" (all (\(p,_) -> X.nameId p /= X.nameId n) parameters)
      pure n
    _ -> error "audit seed requires one Int owner"
  let forged = T.XLet binder (T.XBoolTerm True) (T.XConstructor "()" [])
  putStrLn (B.unpack (stamp forged))

-- Differential controls retain the original exported recurrence as oracle.
observeBitRead action = do
 result <- try (action >>= evaluate)
 case result of
  Left e -> pure (Left (takeWhile (/='\n') (displayException (e :: SomeException))))
  Right (T.Left m) -> pure (Left (B.unpack m))
  Right (T.Right (value,W.Cursor _ pos end)) -> evaluate (value+pos+end) >> pure (Right (value,pos,end))
phaseReaderControls = do
 array <- P.newByteArray 137 0
 forM_ [0..136] $ \i -> P.writeByteArray array i ((37*i+11) `mod` 256)
 forM_ [-1..64] $ \width -> forM_ [-9,-1,0,1,2,3,4,5,6,7,8,31,32,63,64,1031,1087,1095,1096] $ \pos ->
  forM_ [pos-1,pos,pos+width-1,pos+width,1096,1104] $ \end -> do
   let old = if width < 0 || width > 64 || width > end-pos then pure (T.Left "truncated binary bitstream") else W.getBitsAt array pos end width 0 0
   a <- observeBitRead old
   let W.Read read = W.getBits width
   b <- observeBitRead (read (W.Cursor array pos end))
   unless (a==b) (fail (show (width,pos,end,a,b)))
 pure ()

interfaceEqualityControls = do
  let fromFields (A.CrateInterfaceFields a b c d e f g h i j k l m n) =
        CrateArtifact.CrateInterface a b c d e f g h i j k l m n
      base = fromFields (sampleCrateInterfaceFields 3)
      CrateArtifact.CrateInterface a b c d e f g h i j k l m n = base
      make = CrateArtifact.CrateInterface
      variants = [base, fromFields (sampleCrateInterfaceFields 4),
        make "changed" b c d e f g h i j k l m n,
        make a [] c d e f g h i j k l m n,
        make a b [] d e f g h i j k l m n,
        make a b c [] e f g h i j k l m n,
        make a b c d [] f g h i j k l m n,
        make a b c d e [] g h i j k l m n,
        make a b c d e f [] h i j k l m n,
        make a b c d e f g [] i j k l m n,
        make a b c d e f g h [] j k l m n,
        make a b c d e f g h i [] k l m n,
        make a b c d e f g h i j "changed" l m n,
        make a b c d e f g h i j k "changed" m n,
        make a b c d e f g h i j k l [] n,
        make a b c d e f g h i j k l m M.emptyFrontendMetadata,
        make a (reverse b) (reverse c) (reverse d) (reverse e)
          (reverse f) (reverse g) (reverse h) (reverse i) (reverse j) k l (reverse m) n]
  forM_ variants $ \left -> forM_ variants $ \right ->
    need "canonical interface field comparison equals full encoding comparison"
      (CrateArtifact.sameInterface left right ==
        (CrateArtifact.encodeInterface left == CrateArtifact.encodeInterface right))

interfaceInventoryControls = do
  let key n = CrateArtifact.definitionName "inventory" (M.Entity "Main" n M.Value)
      entry = key "<crate-entry>"
      bindings = [(key "a", T.XCon "Int" []), (entry, T.XCon "Int" [])]
      protection = [(key "a", False), (entry, True)]
      make bs ps e = CrateArtifact.CrateInterface "inventory" [] ["Main"]
        [("Main",[])] [("Main",[])] [] [] [] [] bs e "object" ps M.emptyFrontendMetadata
      good label iface = CrateArtifact.validateInterface iface >>= \_ -> T.Right label
      bad label wanted iface = case CrateArtifact.validateInterface iface of
        T.Left message -> need label (message == wanted)
        T.Right _ -> error ("accepted " ++ label)
  expect "valid binding and entry inventory" (good "valid" (make bindings protection entry))
  expect "protection order is not binding order" (good "reordered" (make bindings (reverse protection) entry))
  expect "empty library inventory" (good "empty" (make [] [] ""))
  bad "duplicate binding before inventory mismatch" "duplicate crate binding"
    (make (bindings ++ [(key "a", T.XCon "Int" [])]) [] entry)
  bad "duplicate protection before inventory mismatch" "duplicate crate binding protection"
    (make bindings (protection ++ [(key "a", False)]) entry)
  bad "missing protection" "crate protection inventory differs from owned bindings"
    (make bindings [(entry, True)] entry)
  bad "extra protection" "crate protection inventory differs from owned bindings"
    (make bindings (protection ++ [(key "extra", False)]) entry)
  bad "entry must be an admitted binding" "crate entry is not an owned binding"
    (make bindings protection (key "missing"))
