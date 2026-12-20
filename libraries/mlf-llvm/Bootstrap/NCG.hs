-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG where

import qualified Bootstrap.Host as Host
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.Map as M
import Bootstrap.NCG.Arm64.Fixup (Positioned)
import qualified Bootstrap.NCG.Arm64.Frame as Frame
import qualified Bootstrap.NCG.Arm64.Lower as Arm64
import qualified Bootstrap.NCG.Arm64.Profile as P
import qualified Bootstrap.NCG.ELF as ELF
import qualified Bootstrap.NCG.MachO as MachO
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.Profile as Stats
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Lower as Lower
import Bootstrap.Native.Prepare
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Specialize as Specialize
import qualified Bootstrap.Native.Verify as Verify
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- The object accumulates encoded words, symbols and fixups only. The
-- helper set tracks reachable private runtime routines as functions leave
-- the pipeline. No textual or external code generator is involved.
data Assembly = Assembly MachO.Object (Set String)

support :: Map String R.Signature
support = M.fromList compareString (L.append R.runtimeFunctions H.helperFunctions)

validate :: Map String R.Signature -> LowFunction -> Either String ()
validate declarations fn =
  let signature target = case M.lookup compareString target support of
        Just s -> Just s
        Nothing -> M.lookup compareString target declarations
   in Verify.verifyLow signature fn

encode :: Assembly -> LowFunction -> Positioned -> Either String Assembly
encode (Assembly obj needed) fn@(LowFunction name public _ _ _) code =
  let visibility = if public then Exported else Local
   in case MachO.addPositioned name visibility code obj of
        Left err -> Left (name ++ ": object emission: " ++ err)
        Right after ->
          let used = L.foldlStrict H.includeHelper needed (H.referencedSymbols fn)
           in seq used (seq after (Right (Assembly after used)))

emitFunction :: Map String R.Signature -> Assembly -> LowFunction -> Either String Assembly
emitFunction declarations assembly fn@(LowFunction name _ _ _ _) = do
  validate declarations fn
  case Arm64.lowerPositioned fn of
    Left err -> Left (name ++ ": machine lowering: " ++ err)
    Right code -> encode assembly fn code

reachable :: Assembly -> [Static] -> [LowFunction]
reachable (Assembly _ needed) definitions =
  let used = L.foldlStrict H.includeHelper needed (L.concatMap H.staticSymbols definitions)
   in L.filter (\fn -> S.member compareString (H.helperName fn) used) H.helperDefinitions

addStatics :: Assembly -> [Static] -> Either String MachO.Object
addStatics (Assembly obj _) definitions =
  L.foldM (\o item -> MachO.addStatic item o) obj definitions

finishUnit :: Assembly -> [Static] -> Either String MachO.Object
finishUnit assembly definitions = do
  emitted <- L.foldM (emitFunction M.empty) assembly (reachable assembly definitions)
  addStatics emitted definitions

start :: Assembly
start = Assembly MachO.emptyObject S.empty

emitObject :: PreparedNativeUnit -> IO (Either String NativeObject)
emitObject = emitObjectFor Target.defaultTarget

emitObjectFor :: Target.Target -> PreparedNativeUnit -> IO (Either String NativeObject)
emitObjectFor target unit = do
  option <- getEnv "MLF_NCG_PROFILE"
  if eqString option "1" then profileObjectFor target unit else emitNormalFor target unit

emitNormalFor :: Target.Target -> PreparedNativeUnit -> IO (Either String NativeObject)
emitNormalFor target unit = case target of
  Target.TargetDarwinArm64 -> emitNormal unit
  Target.TargetLinuxArm64 -> emitElfNormal unit

profileObjectFor :: Target.Target -> PreparedNativeUnit -> IO (Either String NativeObject)
profileObjectFor target unit = case target of
  Target.TargetDarwinArm64 -> profileObject unit
  Target.TargetLinuxArm64 -> profileElfObject unit

emitNormal :: PreparedNativeUnit -> IO (Either String NativeObject)
emitNormal unit =
  case Lower.foldNative (\s acc fn -> emitFunction s acc (Specialize.specialize fn)) start unit of
    Left msg -> ioReturn (Left msg)
    Right (Lower.Lowered assembly definitions exports refs) ->
      case finishUnit assembly definitions of
        Left msg -> ioReturn (Left msg)
        Right obj -> do
          answer <- MachO.objectBytes obj
          ioReturn (L.mapEither (\bytes -> NativeObject bytes exports refs) answer)

-- Timing uses the same stream, specializer, checkers and object writer.
-- The tally includes private helpers. They already contain LowIR and must
-- not be run through helper specialization again.
data Progress = Progress !Assembly !Stats.Tally

profileFunction :: Maybe Host.PhaseProfile -> Map String R.Signature -> Progress -> LowFunction -> IO (Either String Progress)
profileFunction profile signatures (Progress assembly stats) fn = do
  checked <- Host.phaseValue profile "verify_ms" (Host.phaseEither P.force) (validate signatures fn)
  case checked of
    Left msg -> ioReturn (Left msg)
    Right () -> do
      result <- P.profilePositioned profile fn
      case result of
        Left msg -> ioReturn (Left msg)
        Right (measured, code) -> do
          made <- Host.phaseValue profile "encode_ms" (Host.phaseEither P.force) (encode assembly fn code)
          case made of
            Left msg -> ioReturn (Left msg)
            Right obj -> let after = Progress obj (Stats.record stats fn measured) in seq after (ioReturn (Right after))

profileHelpers :: Maybe Host.PhaseProfile -> Progress -> [LowFunction] -> IO (Either String Progress)
profileHelpers profile progress helpers = case helpers of
  [] -> ioReturn (Right progress)
  fn : more -> do
    result <- profileFunction profile M.empty progress fn
    case result of
      Left msg -> ioReturn (Left msg)
      Right after -> profileHelpers profile after more

profileFinish :: Maybe Host.PhaseProfile -> Progress -> [Static] -> IO (Either String ByteArray)
profileFinish profile state@(Progress assembly _) definitions = do
  helpers <- Host.phaseValue profile "low_ms" (P.demandList Stats.low) (reachable assembly definitions)
  done <- profileHelpers profile state helpers
  case done of
    Left msg -> ioReturn (Left msg)
    Right (Progress functions stats) -> do
      obj <- Host.phaseValue profile "statics_ms" (Host.phaseEither P.force) (addStatics functions definitions)
      case obj of
        Left msg -> ioReturn (Left msg)
        Right complete -> do
          answer <- Host.phaseIO profile "object_ms" (MachO.objectBytes complete)
          case answer of
            Left msg -> ioReturn (Left msg)
            Right bytes -> do
              size <- lengthByteArray bytes
              Stats.report profile stats (L.length definitions) size
              ioReturn (Right bytes)

profileStream :: Maybe Host.PhaseProfile -> Map String R.Signature -> Progress -> Either String Lower.Step -> IO (Either String NativeObject)
profileStream profile signatures state next = do
  result <- Host.phaseValue profile "low_ms" (Host.phaseEither Stats.step) next
  case result of
    Left msg -> ioReturn (Left msg)
    Right (Lower.Complete definitions exports refs) -> do
      answer <- profileFinish profile state definitions
      ioReturn (L.mapEither (\bytes -> NativeObject bytes exports refs) answer)
    Right (Lower.Emit fn rest) -> do
      specialized <- Host.phaseValue profile "specialize_ms" Stats.low (Specialize.specialize fn)
      made <- profileFunction profile signatures state specialized
      case made of
        Left msg -> ioReturn (Left msg)
        Right after -> profileStream profile signatures after rest

profileObject :: PreparedNativeUnit -> IO (Either String NativeObject)
profileObject unit = do
  profile <- Host.newPhaseProfile Stats.labels
  ready <- Host.phaseValue profile "force_prepared_ms" LLVM.demandNativeUnit unit
  lowered <- Host.phaseValue profile "workers_ms" (Host.phaseEither Stats.stream) (Lower.streamNative ready)
  case lowered of
    Left msg -> ioReturn (Left msg)
    Right (Lower.NativeStream signatures cursor) -> profileStream profile signatures (Progress start Stats.empty) cursor

-- Monomorphic Linux ARM64 ELF64 pipeline (no cross-ISA or cross-format dispatch overhead).
data ElfAssembly = ElfAssembly ELF.Object (Set String)

encodeElf :: ElfAssembly -> LowFunction -> Positioned -> Either String ElfAssembly
encodeElf (ElfAssembly obj needed) fn@(LowFunction name public _ _ _) code =
  let visibility = if public then Exported else Local
   in case ELF.addPositioned name visibility code obj of
        Left err -> Left (name ++ ": object emission: " ++ err)
        Right after ->
          let used = L.foldlStrict H.includeHelper needed (H.referencedSymbols fn)
           in seq used (seq after (Right (ElfAssembly after used)))

emitElfFunction :: Map String R.Signature -> ElfAssembly -> LowFunction -> Either String ElfAssembly
emitElfFunction declarations assembly fn@(LowFunction name _ _ _ _) = do
  validate declarations fn
  case Arm64.lowerPositionedFor Frame.LinuxAAPCS64 fn of
    Left err -> Left (name ++ ": machine lowering: " ++ err)
    Right code -> encodeElf assembly fn code

reachableElf :: ElfAssembly -> [Static] -> [LowFunction]
reachableElf (ElfAssembly _ needed) definitions =
  let used = L.foldlStrict H.includeHelper needed (L.concatMap H.staticSymbols definitions)
   in L.filter (\fn -> S.member compareString (H.helperName fn) used) H.helperDefinitions

addElfStatics :: ElfAssembly -> [Static] -> Either String ELF.Object
addElfStatics (ElfAssembly obj _) definitions =
  L.foldM (\o item -> ELF.addStatic item o) obj definitions

finishElfUnit :: ElfAssembly -> [Static] -> Either String ELF.Object
finishElfUnit assembly definitions = do
  emitted <- L.foldM (emitElfFunction M.empty) assembly (reachableElf assembly definitions)
  addElfStatics emitted definitions

startElf :: ElfAssembly
startElf = ElfAssembly ELF.emptyObject S.empty

emitElfNormal :: PreparedNativeUnit -> IO (Either String NativeObject)
emitElfNormal unit =
  case Lower.foldNative (\s acc fn -> emitElfFunction s acc (Specialize.specialize fn)) startElf unit of
    Left msg -> ioReturn (Left msg)
    Right (Lower.Lowered assembly definitions exports refs) ->
      case finishElfUnit assembly definitions of
        Left msg -> ioReturn (Left msg)
        Right obj -> do
          answer <- ELF.objectBytes obj
          ioReturn (L.mapEither (\bytes -> NativeObject bytes exports refs) answer)

data ElfProgress = ElfProgress !ElfAssembly !Stats.Tally

profileElfFunction :: Maybe Host.PhaseProfile -> Map String R.Signature -> ElfProgress -> LowFunction -> IO (Either String ElfProgress)
profileElfFunction profile signatures (ElfProgress assembly stats) fn = do
  checked <- Host.phaseValue profile "verify_ms" (Host.phaseEither P.force) (validate signatures fn)
  case checked of
    Left msg -> ioReturn (Left msg)
    Right () -> do
      result <- P.profilePositionedFor Frame.LinuxAAPCS64 profile fn
      case result of
        Left msg -> ioReturn (Left msg)
        Right (measured, code) -> do
          made <- Host.phaseValue profile "encode_ms" (Host.phaseEither P.force) (encodeElf assembly fn code)
          case made of
            Left msg -> ioReturn (Left msg)
            Right obj -> let after = ElfProgress obj (Stats.record stats fn measured) in seq after (ioReturn (Right after))

profileElfHelpers :: Maybe Host.PhaseProfile -> ElfProgress -> [LowFunction] -> IO (Either String ElfProgress)
profileElfHelpers profile progress helpers = case helpers of
  [] -> ioReturn (Right progress)
  fn : more -> do
    result <- profileElfFunction profile M.empty progress fn
    case result of
      Left msg -> ioReturn (Left msg)
      Right after -> profileElfHelpers profile after more

profileElfFinish :: Maybe Host.PhaseProfile -> ElfProgress -> [Static] -> IO (Either String ByteArray)
profileElfFinish profile state@(ElfProgress assembly _) definitions = do
  helpers <- Host.phaseValue profile "low_ms" (P.demandList Stats.low) (reachableElf assembly definitions)
  done <- profileElfHelpers profile state helpers
  case done of
    Left msg -> ioReturn (Left msg)
    Right (ElfProgress functions stats) -> do
      obj <- Host.phaseValue profile "statics_ms" (Host.phaseEither P.force) (addElfStatics functions definitions)
      case obj of
        Left msg -> ioReturn (Left msg)
        Right complete -> do
          answer <- Host.phaseIO profile "object_ms" (ELF.objectBytes complete)
          case answer of
            Left msg -> ioReturn (Left msg)
            Right bytes -> do
              size <- lengthByteArray bytes
              Stats.report profile stats (L.length definitions) size
              ioReturn (Right bytes)

profileElfStream :: Maybe Host.PhaseProfile -> Map String R.Signature -> ElfProgress -> Either String Lower.Step -> IO (Either String NativeObject)
profileElfStream profile signatures state next = do
  result <- Host.phaseValue profile "low_ms" (Host.phaseEither Stats.step) next
  case result of
    Left msg -> ioReturn (Left msg)
    Right (Lower.Complete definitions exports refs) -> do
      answer <- profileElfFinish profile state definitions
      ioReturn (L.mapEither (\bytes -> NativeObject bytes exports refs) answer)
    Right (Lower.Emit fn rest) -> do
      specialized <- Host.phaseValue profile "specialize_ms" Stats.low (Specialize.specialize fn)
      made <- profileElfFunction profile signatures state specialized
      case made of
        Left msg -> ioReturn (Left msg)
        Right after -> profileElfStream profile signatures after rest

profileElfObject :: PreparedNativeUnit -> IO (Either String NativeObject)
profileElfObject unit = do
  profile <- Host.newPhaseProfile Stats.labels
  ready <- Host.phaseValue profile "force_prepared_ms" LLVM.demandNativeUnit unit
  lowered <- Host.phaseValue profile "workers_ms" (Host.phaseEither Stats.stream) (Lower.streamNative ready)
  case lowered of
    Left msg -> ioReturn (Left msg)
    Right (Lower.NativeStream signatures cursor) -> profileElfStream profile signatures (ElfProgress startElf Stats.empty) cursor
