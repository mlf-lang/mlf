{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -O0 #-}
-- Test-only views. The public readers, linker and checker remain unchanged.
module Main where
import Prelude
import Control.Monad (unless)
import System.Environment (getArgs)
import qualified MLF.Host.Base as B
import qualified Bootstrap.Types as T
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactTerms as XT
import qualified Bootstrap.ArtifactTypes as Types
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.X.Checked as Checked

right :: String -> T.Either B.String a -> IO a
right label answer = case answer of
  T.Left message -> errorWithoutStackTrace (label ++ ": " ++ B.unpack message)
  T.Right value -> pure value

readObject :: String -> IO Artifact.CrateObject
readObject prefix = do
  iface <- Artifact.readInterface (B.literal (prefix ++ ".mlfci")) >>= right "read interface"
  Artifact.readObject (B.literal (prefix ++ ".mlfco")) iface >>= right "read object"

saveLinked :: FilePath -> String -> Checked.CheckedTerm -> IO ()
saveLinked directory name checked = do
  budget <- right "linked limits" (Types.start W.defaultLimits 268435456)
  (raw, _) <- XT.encode budget (Checked.term checked) >>= right "encode complete linked XT"
  Storage.writeRawAtomic (B.literal (directory ++ "/" ++ name ++ ".xt-v1.bin")) raw
    >>= right "save complete linked XT"

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    [openPrefix, destination] -> do
      opened <- readObject openPrefix
      unless (Artifact.openMarked opened)
        (errorWithoutStackTrace "expected a current open artifact")
      linked <- Artifact.linkCheckedFile (B.literal (openPrefix ++ ".mlfci")) >>= right "link open candidate"
      saveLinked destination "session" linked
      case opened of
        Artifact.OpenCrateObject iface package -> do
          imported <- Artifact.loadInterfaces
            (map Artifact.dependencyPath (Artifact.crateDependencies iface)) >>= right "load complete dependency interfaces"
          -- Retain the returned checked fragments. Discarding them would fail
          -- to test the exact used-reference inventory in the rebuilt bytes.
          audited <- mapM (\(name, fragment) -> do
            checked <- right "audit complete open fragment" (Open.audit fragment)
            pure (name, checked)) (Open.packageFragments package)
          rebuilt <- Artifact.makeOpenObject iface (map snd imported) audited >>= right "rebuild audited object"
          Artifact.writeObjectEither (B.literal (destination ++ "/" ++ "audited-open"))
            rebuilt >>= right "write audited object"
          mapM_ (\(index, (path, _)) -> do
            bytes <- Storage.readRaw path >>= right "read actual dependency bytes"
            Storage.writeRawAtomic
              (B.literal (destination ++ "/" ++ ("dependency-" ++ show index ++ ".mlfci")))
              bytes >>= right "save actual dependency bytes") (zip ([0..] :: [Int]) imported)
          putStrLn ("PASS C4 public views " ++ show (length audited) ++ " " ++ show (length imported))
        _ -> errorWithoutStackTrace "unreachable non-open candidate"
    _ -> errorWithoutStackTrace "usage: open-prefix fresh-view-directory"
