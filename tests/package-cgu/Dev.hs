{-# LANGUAGE OverloadedStrings #-}

-- Explicit host-only pilot. A run owns a fresh directory and retains its
-- trusted receipts only until the cold, warm and edited phases finish.
-- Every unit, optional helper object and entry glue passes Package.CguAdmission
-- (including WorkProduct.admitGlue and verifyWithGlue) before publication.
module Main where

import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.CguPlan as Plan
import qualified Bootstrap.CrateArtifact as A
import qualified Bootstrap.Data as D
import qualified Bootstrap.LLVM.Library as ABI
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG as N
import Bootstrap.NCG.Target
import Bootstrap.Native.LowIR
import Bootstrap.Native.Runtime (runtimeGlobals)
import qualified Bootstrap.Types as B
import qualified Bootstrap.WorkProduct as W
import Control.Monad (forM, unless)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import Data.Maybe (maybeToList)
import DevNative
import DevPlan
import GHC.Clock (getMonotonicTimeNSec)
import qualified MLF.Primitive as T
import qualified Package.CguAdmission as Admission
import qualified Package.CguBridge as Bridge
import qualified Package.CguCache as C
import qualified Package.CguLink as Link
import qualified Package.CguPolicy as P
import qualified Package.CguSchedule as Schedule
import System.Directory (copyFile)
import System.Environment (getArgs)
import System.FilePath ((</>))
import System.IO (BufferMode (..), hSetBuffering, stdout)
import System.Mem (performGC)
import System.Process (readProcess)

data Context = Context
  { dir :: FilePath,
    nm :: FilePath,
    wp :: W.Env,
    driver :: Link.Driver,
    runtime :: Link.Runtime,
    reserved :: [Key],
    tags :: [(Key, Key, Id)]
  }

-- A receipt is not recovered from a cache file. Its authority comes from
-- the checked producer and the admitted 7B emission in this process.
data Saved = Saved Key W.Evidence W.WorkProductManifest C.Receipt

type Prior = Table Saved

data Request
  = Business Job
  | Glue [O.Scope] [O.Block] [Job] Key [LowFunction]
  | Helpers [Key]

data Loaded = Loaded
  { loadedRequest :: Request,
    loadedWork :: Key,
    loadedEvidence :: W.Evidence,
    loadedManifest :: W.WorkProductManifest,
    loadedCand :: Admission.Candidate,
    loadedHit :: Bool
  }

unitId :: Job -> Key
unitId = Plan.idHex . uid

unitInit :: Job -> Key
unitInit = Plan.initSymbol . uid

receiptKey :: C.Receipt -> C.Key
receiptKey (C.Receipt k _ _ _ _) = k

cache :: Context -> Key
cache ctx = txt (dir ctx </> "cache")

fileFor :: Context -> C.Receipt -> Link.ObjectFile
fileFor ctx r@(C.Receipt k _ _ _ _) = Link.ObjectFile (C.objectPath (cache ctx) k) r

event :: [String] -> IO ()
event fields = do
  time <- getMonotonicTimeNSec
  putStrLn (intercalate "|" (show time : fields))

category :: Request -> String
category (Business j)
  | members j == [support] = "support"
  | members j == [probe] = "probe"
  | otherwise = "business"
category (Glue _ _ _ _ _) = "glue"
category (Helpers _) = "helpers"

identity :: Request -> String
identity (Business j) = str (unitId j)
identity r = category r

membersOf :: Request -> [Key]
membersOf (Business j) = members j
membersOf _ = []

inputOf :: Request -> Admission.Input
inputOf (Business j) = Admission.UnitInput (uid j) (chunks j)
inputOf (Glue scopes blocks js body fns) =
  Admission.GlueInput scopes blocks (owner probe) (uid (last js)) body fns
inputOf (Helpers ns) = Admission.SharedInput ns

linkEdgesOf :: Request -> [Key]
linkEdgesOf (Business j) = edges j
linkEdgesOf _ = []

loadedRoots :: Loaded -> [Key]
loadedRoots item = case loadedManifest item of
  W.WorkProductManifest _ _ _ _ (W.LinkFacts _ _ calls _ _ _ _ _ _ _) -> calls

obtain :: Context -> Source -> Prior -> Request -> IO Loaded
obtain ctx src prior request = do
  event ["job", category request, identity request]
  let input = inputOf request
  (workKey, cacheKey) <- Admission.keys (wp ctx) input >>= must
  loaded <- case Map.lookup (C.keyDigest cacheKey) prior of
    Just (Saved savedWork trusted manifest priorReceipt)
      | savedWork == workKey -> do
          cand <- Admission.reload (cache ctx) (reserved ctx) input trusted manifest priorReceipt >>= must
          pure (Loaded request workKey trusted manifest cand True)
    _ -> do
      result@(N.CguEmitResult bytes defs refs calls addrs count size entry) <- case request of
        Business j -> emitJob src j
        Glue _ _ js _ fns -> emitGlueFunctions (map unitInit js) fns
        Helpers ns -> N.emitSharedHelpersObject target ns >>= must
      let obj = dir ctx </> "inspect.o"
      C.writeChecked (txt obj) bytes
      undefineds <- words <$> readProcess (nm ctx) ["-u", "-j", obj] ""
      let external = [n | n <- runtimeGlobals, ("_" ++ str n) `elem` undefineds]
          observed = case request of Business _ -> tags ctx; _ -> []
          facts = W.LinkFacts defs refs calls addrs external (linkEdgesOf request) observed count size entry
      objectDigest <- T.byteArrayDigest bytes
      envHash <- W.envDigest (wp ctx) >>= must
      cert <- hash ["admitted-checked-input", workKey, envHash]
      let item = W.WorkProductManifest workKey cert objectDigest envHash facts
      pin <- W.encodeManifest item >>= must >>= T.byteArrayDigest
      let ev = W.Evidence cert pin
      cand <- Admission.fresh input ev item result >>= must
      pure (Loaded request workKey ev item cand False)
  event ["built", category request, identity request, if loadedHit loaded then "hit" else "new"]
  pure loaded

publishOne :: Context -> Loaded -> (C.Receipt, T.ByteArray) -> IO (Key, Saved)
publishOne ctx loaded (receipt@(C.Receipt rk cert sha width emission), bytes) = do
  let req = loadedRequest loaded
      isHit = loadedHit loaded
  unless isHit $ do
    C.publishObject (cache ctx) (reserved ctx) receipt bytes >>= must
    pure ()
  restored <- C.lookupObject (cache ctx) (reserved ctx) receipt >>= must
  case restored of
    B.Nothing -> fail "missing or stale object after admission"
    B.Just _ -> pure ()
  let C.Emission defs refs calls addresses n size _ _ _ external _ = emission
      names = intercalate "," . map str
      public = [k | C.Definition C.PublicCode (C.Symbol k _ _ _) <- defs]
  event
    [ "object",
      category req,
      identity req,
      if isHit then "hit" else "new",
      names (membersOf req),
      str (C.objectPath (cache ctx) rk),
      str sha,
      show width,
      show n,
      show size,
      names calls,
      names addresses,
      names public,
      names [k | C.Symbol k _ _ _ <- refs],
      names external,
      str (C.keyDigest rk),
      str cert
    ]
  pure (C.keyDigest rk, Saved (loadedWork loaded) (loadedEvidence loaded) (loadedManifest loaded) receipt)

phase :: Context -> String -> String -> Source -> [[Key]] -> Prior -> IO Prior
phase ctx mode label src frozen prior = do
  performGC
  event ["begin", mode, label]
  Plan work scopes blocks <- jobs src frozen
  let inline j = B.Right <$> obtain ctx src prior (Business j)
      chunksFor = [P.Chunk (num (provides j)) 4096 j | j <- work]
      off _ = error "the pilot is serial"
  event ["planned"]
  units <- Schedule.runJobs (P.Budget 1 4096) inline off off chunksFor >>= must
  let initOrder = map unitInit work
  glueFns <- glueFunctions initOrder
  glueBody <- hash ("dev-glue-body/v1" : initOrder)
  glue <- obtain ctx src prior (Glue scopes blocks work glueBody glueFns)
  sharedRoots <- must (C.publicRoots (concatMap loadedRoots (glue : units)))
  shared <-
    if null sharedRoots
      then pure Nothing
      else Just <$> obtain ctx src prior (Helpers sharedRoots)
  verified <-
    Admission.admitSet
      (wp ctx)
      (map loadedCand units)
      (maybe B.Nothing (B.Just . loadedCand) shared)
      (loadedCand glue)
      >>= must
  projected <- Admission.project verified >>= must
  let ordered = units ++ maybeToList shared ++ [glue]
  require (length ordered == length projected) "incomplete admission projection"
  savedRows <- forM (zip ordered projected) (uncurry (publishOne ctx))
  let receipts = map fst projected
      unitCount = length units
      unitReceipts = take unitCount receipts
      glueReceipt = last receipts
      sharedReceipt = case shared of
        Nothing -> B.Nothing
        Just _ -> B.Just (receipts !! unitCount)
      headers = [(n, size) | C.Receipt _ _ _ _ (C.Emission _ _ _ _ n size _ _ _ _ _) <- receipts]
      n = sum (map fst headers)
      size = sum (map snd headers)
      plan =
        Link.Plan
          (targetTriple target)
          (map (fileFor ctx) unitReceipts)
          (case sharedReceipt of B.Nothing -> B.Nothing; B.Just r -> B.Just (fileFor ctx r))
          (fileFor ctx glueReceipt)
          (runtime ctx)
          (Link.StackMaps ["__DATA,__mlf_stackmap"] n size)
      slot = dir ctx </> "link"
  event ["verified", show n, show size]
  must (Link.validate plan)
  result <- Link.link Link.GnuResponse (txt slot) (driver ctx) plan >>= must
  case result of
    Link.Retained _ -> require (label == "warm") "stale executable"
    Link.Relinked _ -> require (label /= "warm") "warm miss"
  event ["linked"]
  copyFile (slot </> "program") (dir ctx </> label ++ ".image")
  copyFile (slot </> "objects.rsp") (dir ctx </> label ++ ".rsp")
  pure (Map.fromList savedRows)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  (inputs : out : mode : tool : producer : cc : identityHash : rt : libs) <- getArgs
  checkGraph
  checkAdapters
  event ["loading"]
  a <- loadSource (inputs </> "probe/unit.mlfci")
  b <- loadSource (inputs </> "probe-edit/unit.mlfci")
  frozen <- verifyEdit a b
  Just parts <- pure (lookup mode frozen)
  let triple = targetTriple target
      code = targetCodegen target
      layout = targetLayout target
      cpu = [targetCPU target]
      image = txt producer
      flags = ["M1", "dev-checked-v1"]
      certEnv = W.Env "v1" image "open" code triple "mach-o" layout "le" cpu "pic" flags "v10" "MSM1" "hybrid" W.ModeM1 (Plan.AdapterCap (P.adapterCap triple))
      linker = Link.Driver (txt cc) (txt identityHash) [] (map txt libs)
      ds = concatMap A.crateLoweredData (closure a)
  _ <- must (Admission.normalize certEnv)
  rtDigest <- C.readBytes (txt rt) >>= T.byteArrayDigest
  table <- must (ABI.crateConstructorTags ds)
  let families = Map.fromList [(D.constructorName c, D.datatypeName d) | d <- ds, c <- D.datatypeConstructors d]
      observed = [(Map.findWithDefault "builtin" c families, c, t) | (c, (t, _)) <- M.toList table]
      ctx =
        Context
          out
          tool
          certEnv
          linker
          (Link.RuntimeObject (txt rt) rtDigest Bridge.runtimeSymbols)
          [txt cc, txt rt]
          observed
  event ["checked", str (A.semanticFingerprint (interface a)), str (layoutHash a), show (length parts)]
  prior <- phase ctx mode "cold" a parts Map.empty
  _ <- phase ctx mode "warm" a parts prior
  _ <- phase ctx mode "edit" b parts prior
  event ["done"]
