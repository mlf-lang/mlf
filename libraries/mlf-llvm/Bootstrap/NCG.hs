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
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.Map as M
import Bootstrap.NCG.Arm64.Fixup (Code (..), Fixups (..), Positioned)
import qualified Bootstrap.NCG.Arm64.Frame as Frame
import qualified Bootstrap.NCG.Arm64.Lower as Arm64
import qualified Bootstrap.NCG.Arm64.Profile as P
import qualified Bootstrap.NCG.COFF as COFF
import qualified Bootstrap.NCG.ELF as ELF
import qualified Bootstrap.NCG.MachO as MachO
import qualified Bootstrap.NCG.MachineVerify as ArmVerify
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.Profile as Stats
import qualified Bootstrap.NCG.StackMap as SM
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.NCG.X86_64.Fixup as X64F
import qualified Bootstrap.NCG.X86_64.Lower as X86
import qualified Bootstrap.NCG.X86_64.MachineVerify as X86Verify
import qualified Bootstrap.NCG.X86_64.Physical as X64
import qualified Bootstrap.NCG.X86_64.Profile as X86P
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Lower as Lower
import Bootstrap.Native.Prepare
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Specialize as Specialize
import qualified Bootstrap.Native.Verify as Verify
import qualified Bootstrap.Primitive as Prim
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Each production pipeline keeps a monomorphic object accumulator and
-- lowering path so there is zero cross-ISA typeclass overhead.
-- Helper reachability is derived once per unit directly from accumulated
-- code fixups + static pointer items (avoiding per-function LowFunction
-- re-walks via H.referencedSymbols).
data Assembly = Assembly !MachO.Object

data ElfAssembly = ElfAssembly !ELF.Object

data X86ElfAssembly = X86ElfAssembly !ELF.X86_64Object

data X86CoffAssembly = X86CoffAssembly !COFF.X86_64Object

support :: Map String R.Signature
support = M.fromList compareString (L.append R.runtimeFunctions H.helperFunctions)

validate :: Map String R.Signature -> LowFunction -> Either String ()
validate declarations fn =
  let signature target = case M.lookup compareString target support of
        Just s -> Just s
        Nothing -> M.lookup compareString target declarations
   in Verify.verifyLowWithPolicy True signature fn

-- Derive the unit's declared private dual-return workers directly from
-- Native.Lower's declaration table (never by symbol prefix). Only
-- validPrivateDualShape ([LGc, LGc] or [LI64, LGc]) entries are admitted.
privateDualReturns :: Map String R.Signature -> String -> Maybe [LowType]
privateDualReturns declarations name = case M.lookup compareString name declarations of
  Just (R.Signature _ rets) ->
    if X86Verify.validPrivateDualShape rets then Just rets else Nothing
  Nothing -> Nothing

-- Verified against H.helperDefinitions once: all helper names begin with "mlf.".
allHelpersDotPrefixed :: Bool
allHelpersDotPrefixed =
  L.all
    (\fn -> let s = H.helperName fn in stringLength s > 4 && stringCodeAt s 0 == 109 && stringCodeAt s 3 == 46)
    H.helperDefinitions

includeHelperFast :: Set String -> String -> Set String
includeHelperFast seen name =
  if allHelpersDotPrefixed && L.not (stringLength name > 4 && stringCodeAt name 0 == 109 && stringCodeAt name 3 == 46)
    then seen
    else H.includeHelper seen name

includeArm64Fixups :: Set String -> Fixups -> Set String
includeArm64Fixups seen refs =
  seq
    seen
    ( case refs of
        NoFixups -> seen
        Fixup _ name _ rest -> includeArm64Fixups (includeHelperFast seen name) rest
    )

includeX86Fixups :: Set String -> X64F.Fixups -> Set String
includeX86Fixups seen refs =
  seq
    seen
    ( case refs of
        X64F.NoFixups -> seen
        X64F.Fixup _ name _ rest -> includeX86Fixups (includeHelperFast seen name) rest
    )

includeStaticData :: Set String -> [Datum] -> Set String
includeStaticData seen items =
  seq
    seen
    ( case items of
        [] -> seen
        item : rest -> case item of
          Pointer name _ -> includeStaticData (includeHelperFast seen name) rest
          _ -> includeStaticData seen rest
    )

includeStatics :: Set String -> [Static] -> Set String
includeStatics seen definitions =
  seq
    seen
    ( case definitions of
        [] -> seen
        Static _ _ _ _ items : rest -> includeStatics (includeStaticData seen items) rest
    )

reachableFor :: Set String -> [Static] -> [LowFunction]
reachableFor needed definitions =
  let used = includeStatics needed definitions
   in L.filter (\fn -> S.member compareString (H.helperName fn) used) H.helperDefinitions

-- Keep the privileged helper bodies and specialization facts together.
-- In particular, a user LowFunction can never supply the body of a
-- helper, even if it claims the same private symbol.
compilerInputs :: (LowFunction -> SM.Input, (String -> Bool) -> LowFunction -> SM.Input)
compilerInputs =
  let register x = case x of
        LReg v -> [v]
        _ -> []
      -- Mirror Specialize.markSmall on the slow arms of the same
      -- primitives. The unary set belongs to the specializer.
      small name args =
        Specialize.smallReturningName name || case args of
          [(LI64, LImm c), (LGc, _)] -> eqString name "mlf_prim1" && Specialize.smallReturningName ("mlf.unary." ++ showInt c)
          [(LI64, LImm 50), (LGc, _), (LGc, _)] -> eqString name "mlf_prim2"
          -- Specialize.maskedProduct also marks its slow result small.
          [(LI64, LImm c), (LGc, _), (LGc, LImm m)] -> eqString name "mlf_prim2" && c == Prim.primitiveCode PAndInt && m >= 0 && andInt m 1 == 1
          _ -> False
   in SM.compilerInputs (\name -> M.lookup compareString name H.helperTable) (H.references register) small

helperInput :: LowFunction -> SM.Input
helperInput = L.fst compilerInputs

specializedInput :: LowFunction -> SM.Input
specializedInput = specializedInputFor (\_ -> False)

specializedInputFor :: (String -> Bool) -> LowFunction -> SM.Input
specializedInputFor = L.snd compilerInputs

-- Only a root's declared, positive-arity factory bindings use the
-- import-vector ABI. Neither an initializer suffix nor a getter suffices.
factoryInitializers :: PreparedNativeUnit -> String -> Bool
factoryInitializers (PreparedNativeUnit (NativeBody _ _ _ _ _ (NativeBindings _ factories _ _)) entry) =
  case entry of
    RootEntry _ _ inits _ _ ->
      let declared = S.fromList compareString inits
          add names (prefix, arity) =
            if arity > 0 && S.member compareString prefix declared then S.insert compareString (prefix ++ "_init") names else names
          names = L.foldlStrict add S.empty (IM.elems factories)
       in \sym -> S.member compareString sym names
    _ -> \_ -> False

foldSpecialized :: forall a. (Map String R.Signature -> a -> SM.Input -> Either String a) -> a -> PreparedNativeUnit -> Either String (Lower.Lowered a)
foldSpecialized emit initial unit =
  let input = specializedInputFor (factoryInitializers unit)
   in Lower.foldNative (\s acc fn -> emit s acc (input (Specialize.specialize fn))) initial unit

-- Monomorphic Darwin ARM64 Mach-O pipeline.
encode :: Assembly -> LowFunction -> Positioned -> Either String Assembly
encode (Assembly obj) (LowFunction name public _ _ _) code =
  let visibility = if public then Exported else Local
   in case MachO.addPositioned name visibility code obj of
        Left err -> Left (name ++ ": object emission: " ++ err)
        Right after -> seq after (Right (Assembly after))

emitFunction :: Map String R.Signature -> Assembly -> LowFunction -> Either String Assembly
emitFunction declarations assembly fn =
  emitFunctionInput declarations assembly (specializedInput fn)

emitFunctionInput :: Map String R.Signature -> Assembly -> SM.Input -> Either String Assembly
emitFunctionInput declarations assembly input = do
  let fn = SM.inputFunction input
      name = H.helperName fn
  validate declarations fn
  case Arm64.lowerInput Frame.DarwinArm64ABI (ArmVerify.StrictReturns (privateDualReturns declarations)) input of
    Left err -> Left (name ++ ": machine lowering: " ++ err)
    Right code -> encode assembly fn code

reachable :: Assembly -> [Static] -> [LowFunction]
reachable (Assembly (MachO.Object _ (Code _ _ refs) _ _ _)) =
  reachableFor (includeArm64Fixups S.empty refs)

addStatics :: Assembly -> [Static] -> Either String MachO.Object
addStatics (Assembly obj) definitions =
  L.foldM (\o item -> MachO.addStatic item o) obj definitions

finishUnit :: Assembly -> [Static] -> Either String MachO.Object
finishUnit assembly definitions = do
  emitted <- L.foldM (\a fn -> emitFunctionInput M.empty a (helperInput fn)) assembly (reachable assembly definitions)
  addStatics emitted definitions

start :: Assembly
start = Assembly MachO.emptyObject

emitNormal :: PreparedNativeUnit -> IO (Either String NativeObject)
emitNormal unit =
  case foldSpecialized emitFunctionInput start unit of
    Left msg -> ioReturn (Left msg)
    Right (Lower.Lowered assembly definitions exports refs) ->
      case finishUnit assembly definitions of
        Left msg -> ioReturn (Left msg)
        Right obj -> do
          answer <- MachO.objectBytes obj
          ioReturn (L.mapEither (\bytes -> NativeObject bytes exports refs) answer)

-- Monomorphic Linux ARM64 ELF64 pipeline.
encodeElf :: ElfAssembly -> LowFunction -> Positioned -> Either String ElfAssembly
encodeElf (ElfAssembly obj) (LowFunction name public _ _ _) code =
  let visibility = if public then Exported else Local
   in case ELF.addPositioned name visibility code obj of
        Left err -> Left (name ++ ": object emission: " ++ err)
        Right after -> seq after (Right (ElfAssembly after))

emitElfFunction :: Map String R.Signature -> ElfAssembly -> LowFunction -> Either String ElfAssembly
emitElfFunction declarations assembly fn =
  emitElfFunctionInput declarations assembly (specializedInput fn)

emitElfFunctionInput :: Map String R.Signature -> ElfAssembly -> SM.Input -> Either String ElfAssembly
emitElfFunctionInput declarations assembly input = do
  let fn = SM.inputFunction input
      name = H.helperName fn
  validate declarations fn
  case Arm64.lowerInput Frame.LinuxAAPCS64 (ArmVerify.StrictReturns (privateDualReturns declarations)) input of
    Left err -> Left (name ++ ": machine lowering: " ++ err)
    Right code -> encodeElf assembly fn code

reachableElf :: ElfAssembly -> [Static] -> [LowFunction]
reachableElf (ElfAssembly (ELF.Object _ (Code _ _ refs) _ _ _)) =
  reachableFor (includeArm64Fixups S.empty refs)

addElfStatics :: ElfAssembly -> [Static] -> Either String ELF.Object
addElfStatics (ElfAssembly obj) definitions =
  L.foldM (\o item -> ELF.addStatic item o) obj definitions

finishElfUnit :: ElfAssembly -> [Static] -> Either String ELF.Object
finishElfUnit assembly definitions = do
  emitted <- L.foldM (\a fn -> emitElfFunctionInput M.empty a (helperInput fn)) assembly (reachableElf assembly definitions)
  addElfStatics emitted definitions

startElf :: ElfAssembly
startElf = ElfAssembly ELF.emptyObject

emitElfNormal :: PreparedNativeUnit -> IO (Either String NativeObject)
emitElfNormal unit =
  case foldSpecialized emitElfFunctionInput startElf unit of
    Left msg -> ioReturn (Left msg)
    Right (Lower.Lowered assembly definitions exports refs) ->
      case finishElfUnit assembly definitions of
        Left msg -> ioReturn (Left msg)
        Right obj -> do
          answer <- ELF.objectBytes obj
          ioReturn (L.mapEither (\bytes -> NativeObject bytes exports refs) answer)

-- Monomorphic Linux x86_64 SysV64 ELF64 pipeline.
encodeX86Elf :: X86ElfAssembly -> LowFunction -> X64F.Positioned -> Either String X86ElfAssembly
encodeX86Elf (X86ElfAssembly obj) (LowFunction name public _ _ _) code =
  let visibility = if public then Exported else Local
   in case ELF.addX86_64Positioned name visibility code obj of
        Left err -> Left (name ++ ": object emission: " ++ err)
        Right after -> seq after (Right (X86ElfAssembly after))

emitX86ElfFunction :: Map String R.Signature -> X86ElfAssembly -> LowFunction -> Either String X86ElfAssembly
emitX86ElfFunction declarations assembly fn =
  emitX86ElfFunctionInput declarations assembly (specializedInput fn)

emitX86ElfFunctionInput :: Map String R.Signature -> X86ElfAssembly -> SM.Input -> Either String X86ElfAssembly
emitX86ElfFunctionInput declarations assembly input = do
  let fn = SM.inputFunction input
      name = H.helperName fn
  validate declarations fn
  case X86.lowerInput X64.ABISysV64 (X86Verify.StrictReturns (privateDualReturns declarations)) input of
    Left err -> Left (name ++ ": machine lowering: " ++ err)
    Right code -> encodeX86Elf assembly fn code

reachableX86Elf :: X86ElfAssembly -> [Static] -> [LowFunction]
reachableX86Elf (X86ElfAssembly (ELF.X86_64Object _ (X64F.Code _ _ refs) _ _ _)) =
  reachableFor (includeX86Fixups S.empty refs)

addX86ElfStatics :: X86ElfAssembly -> [Static] -> Either String ELF.X86_64Object
addX86ElfStatics (X86ElfAssembly obj) definitions =
  L.foldM (\o item -> ELF.addX86_64Static item o) obj definitions

finishX86ElfUnit :: X86ElfAssembly -> [Static] -> Either String ELF.X86_64Object
finishX86ElfUnit assembly definitions = do
  emitted <- L.foldM (\a fn -> emitX86ElfFunctionInput M.empty a (helperInput fn)) assembly (reachableX86Elf assembly definitions)
  addX86ElfStatics emitted definitions

startX86Elf :: X86ElfAssembly
startX86Elf = X86ElfAssembly ELF.emptyX86_64Object

emitX86ElfNormal :: PreparedNativeUnit -> IO (Either String NativeObject)
emitX86ElfNormal unit =
  case foldSpecialized emitX86ElfFunctionInput startX86Elf unit of
    Left msg -> ioReturn (Left msg)
    Right (Lower.Lowered assembly definitions exports refs) ->
      case finishX86ElfUnit assembly definitions of
        Left msg -> ioReturn (Left msg)
        Right obj -> do
          answer <- ELF.x86_64ObjectBytes obj
          ioReturn (L.mapEither (\bytes -> NativeObject bytes exports refs) answer)

-- Monomorphic Windows x86_64 Win64 COFF64 pipeline.
encodeX86Coff :: X86CoffAssembly -> LowFunction -> X64F.Positioned -> Either String X86CoffAssembly
encodeX86Coff (X86CoffAssembly obj) (LowFunction name public _ _ _) code =
  let visibility = if public then Exported else Local
   in case COFF.addX86_64Positioned name visibility code obj of
        Left err -> Left (name ++ ": object emission: " ++ err)
        Right after -> seq after (Right (X86CoffAssembly after))

emitX86CoffFunction :: Map String R.Signature -> X86CoffAssembly -> LowFunction -> Either String X86CoffAssembly
emitX86CoffFunction declarations assembly fn =
  emitX86CoffFunctionInput declarations assembly (specializedInput fn)

emitX86CoffFunctionInput :: Map String R.Signature -> X86CoffAssembly -> SM.Input -> Either String X86CoffAssembly
emitX86CoffFunctionInput declarations assembly input = do
  let fn = SM.inputFunction input
      name = H.helperName fn
  validate declarations fn
  case X86.lowerInput X64.ABIWin64 (X86Verify.StrictReturns (privateDualReturns declarations)) input of
    Left err -> Left (name ++ ": machine lowering: " ++ err)
    Right code -> encodeX86Coff assembly fn code

reachableX86Coff :: X86CoffAssembly -> [Static] -> [LowFunction]
reachableX86Coff (X86CoffAssembly (COFF.X86_64Object _ (X64F.Code _ _ refs) _ _ _)) =
  reachableFor (includeX86Fixups S.empty refs)

addX86CoffStatics :: X86CoffAssembly -> [Static] -> Either String COFF.X86_64Object
addX86CoffStatics (X86CoffAssembly obj) definitions =
  L.foldM (\o item -> COFF.addX86_64Static item o) obj definitions

finishX86CoffUnit :: X86CoffAssembly -> [Static] -> Either String COFF.X86_64Object
finishX86CoffUnit assembly definitions = do
  emitted <- L.foldM (\a fn -> emitX86CoffFunctionInput M.empty a (helperInput fn)) assembly (reachableX86Coff assembly definitions)
  addX86CoffStatics emitted definitions

startX86Coff :: X86CoffAssembly
startX86Coff = X86CoffAssembly COFF.emptyX86_64Object

emitX86CoffNormal :: PreparedNativeUnit -> IO (Either String NativeObject)
emitX86CoffNormal unit =
  case foldSpecialized emitX86CoffFunctionInput startX86Coff unit of
    Left msg -> ioReturn (Left msg)
    Right (Lower.Lowered assembly definitions exports refs) ->
      case finishX86CoffUnit assembly definitions of
        Left msg -> ioReturn (Left msg)
        Right obj -> do
          answer <- COFF.x86_64ObjectBytes obj
          ioReturn (L.mapEither (\bytes -> NativeObject bytes exports refs) answer)

-- Shared diagnostic profile driver (only active when MLF_NCG_PROFILE=1).
-- Timing uses the same stream, specializer, checkers and object writer.
-- Private helpers already contain LowIR and skip helper specialization.
data ProfileStats code = ProfileStats !Int !Int !Int !Int code

data ProfileProgress asm = ProfileProgress !asm !Stats.Tally

data ProfileBackend asm obj code
  = ProfileBackend
      asm
      (Map String R.Signature -> Maybe Host.PhaseProfile -> SM.Input -> IO (Either String (ProfileStats code)))
      (asm -> LowFunction -> code -> Either String asm)
      (asm -> [Static] -> [LowFunction])
      (asm -> [Static] -> Either String obj)
      (obj -> IO (Either String ByteArray))

runProfile :: forall asm obj code. ProfileBackend asm obj code -> PreparedNativeUnit -> IO (Either String NativeObject)
runProfile (ProfileBackend initial lowerFn encodeFn helpersFn staticsFn bytesFn) unit = do
  profile <- Host.newPhaseProfile Stats.labels
  ready <- Host.phaseValue profile "force_prepared_ms" LLVM.demandNativeUnit unit
  lowered <- Host.phaseValue profile "workers_ms" (Host.phaseEither Stats.stream) (Lower.streamNative ready)
  let inputFor = specializedInputFor (factoryInitializers ready)
      profileOne signatures (ProfileProgress assembly stats) input = do
        let fn = SM.inputFunction input
        checked <- Host.phaseValue profile "verify_ms" (Host.phaseEither P.force) (validate signatures fn)
        case checked of
          Left msg -> ioReturn (Left msg)
          Right () -> do
            result <- lowerFn signatures profile input
            case result of
              Left msg -> ioReturn (Left msg)
              Right (ProfileStats instCount stores loads frame code) -> do
                made <- Host.phaseValue profile "encode_ms" (Host.phaseEither P.force) (encodeFn assembly fn code)
                case made of
                  Left msg -> ioReturn (Left msg)
                  Right obj ->
                    let after = ProfileProgress obj (Stats.recordCounts stats fn instCount stores loads frame)
                     in seq after (ioReturn (Right after))
      profileHelpers progress helpers = case helpers of
        [] -> ioReturn (Right progress)
        fn : more -> do
          result <- profileOne M.empty progress (helperInput fn)
          case result of
            Left msg -> ioReturn (Left msg)
            Right after -> profileHelpers after more
      profileFinish state@(ProfileProgress assembly _) definitions = do
        helpers <- Host.phaseValue profile "low_ms" (P.demandList Stats.low) (helpersFn assembly definitions)
        done <- profileHelpers state helpers
        case done of
          Left msg -> ioReturn (Left msg)
          Right (ProfileProgress functions stats) -> do
            obj <- Host.phaseValue profile "statics_ms" (Host.phaseEither P.force) (staticsFn functions definitions)
            case obj of
              Left msg -> ioReturn (Left msg)
              Right complete -> do
                answer <- Host.phaseIO profile "object_ms" (bytesFn complete)
                case answer of
                  Left msg -> ioReturn (Left msg)
                  Right bytes -> do
                    size <- lengthByteArray bytes
                    Stats.report profile stats (L.length definitions) size
                    ioReturn (Right bytes)
      profileStream signatures state next = do
        result <- Host.phaseValue profile "low_ms" (Host.phaseEither Stats.step) next
        case result of
          Left msg -> ioReturn (Left msg)
          Right (Lower.Complete definitions exports refs) -> do
            answer <- profileFinish state definitions
            ioReturn (L.mapEither (\bytes -> NativeObject bytes exports refs) answer)
          Right (Lower.Emit fn rest) -> do
            specialized <- Host.phaseValue profile "specialize_ms" Stats.low (Specialize.specialize fn)
            made <- profileOne signatures state (inputFor specialized)
            case made of
              Left msg -> ioReturn (Left msg)
              Right after -> profileStream signatures after rest
  case lowered of
    Left msg -> ioReturn (Left msg)
    Right (Lower.NativeStream signatures cursor) -> profileStream signatures (ProfileProgress initial Stats.empty) cursor

arm64ProfileStep :: Frame.Arm64ABI -> Map String R.Signature -> Maybe Host.PhaseProfile -> SM.Input -> IO (Either String (ProfileStats Positioned))
arm64ProfileStep variant declarations profile fn = do
  res <- P.profileInput variant (ArmVerify.StrictReturns (privateDualReturns declarations)) profile fn
  ioReturn (L.mapEither (\(P.Measured code stores loads frame, ready) -> ProfileStats (L.length code) stores loads frame ready) res)

x86ProfileStep :: X64.CallingConv -> Map String R.Signature -> Maybe Host.PhaseProfile -> SM.Input -> IO (Either String (ProfileStats X64F.Positioned))
x86ProfileStep cc declarations profile fn = do
  res <- X86P.profileInput cc (X86Verify.StrictReturns (privateDualReturns declarations)) profile fn
  ioReturn (L.mapEither (\(X86P.Measured code stores loads frame, ready) -> ProfileStats (L.length code) stores loads frame ready) res)

profileObject :: PreparedNativeUnit -> IO (Either String NativeObject)
profileObject =
  runProfile (ProfileBackend start (arm64ProfileStep Frame.DarwinArm64ABI) encode reachable addStatics MachO.objectBytes)

profileElfObject :: PreparedNativeUnit -> IO (Either String NativeObject)
profileElfObject =
  runProfile (ProfileBackend startElf (arm64ProfileStep Frame.LinuxAAPCS64) encodeElf reachableElf addElfStatics ELF.objectBytes)

profileX86ElfObject :: PreparedNativeUnit -> IO (Either String NativeObject)
profileX86ElfObject =
  runProfile (ProfileBackend startX86Elf (x86ProfileStep X64.ABISysV64) encodeX86Elf reachableX86Elf addX86ElfStatics ELF.x86_64ObjectBytes)

profileX86CoffObject :: PreparedNativeUnit -> IO (Either String NativeObject)
profileX86CoffObject =
  runProfile (ProfileBackend startX86Coff (x86ProfileStep X64.ABIWin64) encodeX86Coff reachableX86Coff addX86CoffStatics COFF.x86_64ObjectBytes)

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
  Target.TargetLinuxX86_64 -> emitX86ElfNormal unit
  Target.TargetWindowsX86_64 -> emitX86CoffNormal unit

profileObjectFor :: Target.Target -> PreparedNativeUnit -> IO (Either String NativeObject)
profileObjectFor target unit = case target of
  Target.TargetDarwinArm64 -> profileObject unit
  Target.TargetLinuxArm64 -> profileElfObject unit
  Target.TargetLinuxX86_64 -> profileX86ElfObject unit
  Target.TargetWindowsX86_64 -> profileX86CoffObject unit
