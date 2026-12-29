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
import Bootstrap.NCG.Arm64.Fixup (Code (..), Fixups (..), Positioned, Relocation (..))
import qualified Bootstrap.NCG.Arm64.Frame as Frame
import qualified Bootstrap.NCG.Arm64.Lower as Arm64
import qualified Bootstrap.NCG.Arm64.Profile as P
import Bootstrap.NCG.Binary (Blob (..), DataFixups (..), Symbol (..))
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
  L.foldEither (\o item -> MachO.addStatic item o) obj definitions

finishUnit :: Assembly -> [Static] -> Either String MachO.Object
finishUnit assembly definitions = do
  emitted <- L.foldEither (\a fn -> emitFunctionInput M.empty a (helperInput fn)) assembly (reachable assembly definitions)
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
  L.foldEither (\o item -> ELF.addStatic item o) obj definitions

finishElfUnit :: ElfAssembly -> [Static] -> Either String ELF.Object
finishElfUnit assembly definitions = do
  emitted <- L.foldEither (\a fn -> emitElfFunctionInput M.empty a (helperInput fn)) assembly (reachableElf assembly definitions)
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
  L.foldEither (\o item -> ELF.addX86_64Static item o) obj definitions

finishX86ElfUnit :: X86ElfAssembly -> [Static] -> Either String ELF.X86_64Object
finishX86ElfUnit assembly definitions = do
  emitted <- L.foldEither (\a fn -> emitX86ElfFunctionInput M.empty a (helperInput fn)) assembly (reachableX86Elf assembly definitions)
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
  L.foldEither (\o item -> COFF.addX86_64Static item o) obj definitions

finishX86CoffUnit :: X86CoffAssembly -> [Static] -> Either String COFF.X86_64Object
finishX86CoffUnit assembly definitions = do
  emitted <- L.foldEither (\a fn -> emitX86CoffFunctionInput M.empty a (helperInput fn)) assembly (reachableX86Coff assembly definitions)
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

-- The optional symbol is the unit's public initializer or glue entry. The
-- caller supplies its identity, never a list of trusted external symbols.
data CguEmitOptions = CguEmitOptions Target.Target (Maybe String)

-- Code definitions with final linkage, actual external calls (including
-- runtime calls), direct helper calls C, direct helper addresses D, MSM1
-- function count and byte size, and the checked entry. All lists are sorted
-- by the unprefixed symbol. No paths or process settings enter the result.
data CguEmitResult
  = CguEmitResult
      ByteArray
      [(String, Visibility, R.Signature)]
      [(String, R.Signature)]
      [String]
      [String]
      !Int
      !Int
      (Maybe String)

helperCallRoots :: CguEmitResult -> [String]
helperCallRoots (CguEmitResult _ _ _ calls _ _ _ _) = calls

helperAddrRoots :: CguEmitResult -> [String]
helperAddrRoots (CguEmitResult _ _ _ _ addresses _ _ _) = addresses

-- Keep the assembler's distinction between a direct branch and a symbol
-- address. Both eventually become REL32 on COFF. Looking at undefined
-- symbols alone also loses a second, different use of the same name.
data CguRefs = CguRefs !(Set String) !(Set String)

cguRef :: CguRefs -> Bool -> String -> CguRefs
cguRef (CguRefs calls addresses) direct name =
  if direct
    then CguRefs (S.insert compareString name calls) addresses
    else CguRefs calls (S.insert compareString name addresses)

armRefs :: Code -> CguRefs
armRefs (Code _ _ refs) =
  let loop acc xs = case xs of
        NoFixups -> acc
        Fixup _ name kind rest ->
          let branch = case kind of
                Call26 -> True
                Jump26 -> True
                PagePair _ -> False
                Absolute64 -> False
              next = cguRef acc branch name
           in seq next (loop next rest)
   in loop (CguRefs S.empty S.empty) refs

x86Refs :: X64F.Code -> CguRefs
x86Refs (X64F.Code _ _ refs) =
  let loop acc xs = case xs of
        X64F.NoFixups -> acc
        X64F.Fixup _ name kind rest ->
          let branch = case kind of
                X64F.RelPC32 -> True
                X64F.RipRel32 -> False
                X64F.GotRel32 -> False
                X64F.Absolute64 -> False
              next = cguRef acc branch name
           in seq next (loop next rest)
   in loop (CguRefs S.empty S.empty) refs

-- The view exposes the definitive relocation streams, before the writers
-- allocate undefined symbol IDs or consult either resolver cache.
data CguImage
  = CguImage
      (Map String Symbol)
      CguRefs
      Blob
      Blob
      (Map String Symbol -> IO (Either String (ByteArray, Int, Int)))

data CguBackend asm
  = CguBackend
      asm
      (Map String R.Signature -> asm -> SM.Input -> Either String asm)
      (asm -> [Static] -> Either String asm)
      (asm -> CguImage)

isHelper :: String -> Bool
isHelper name = M.member compareString name H.helperTable

runtimeGlobal :: String -> Bool
runtimeGlobal name = L.elem eqString name R.runtimeGlobals

-- Win64 frame lowering synthesizes this call after LowIR verification.
-- Keep it out of both user declarations and the runtime signature table.
stackProbe :: String
stackProbe = "___chkstk_ms"

checkUnitName :: String -> Either String ()
checkUnitName name =
  Verify.check (M.notMember compareString name support && L.not (runtimeGlobal name || eqString name stackProbe)) ("CGU definition shadows reserved symbol " ++ name)

-- These continuations are entered with state prepared by another helper.
-- They may be in a helper closure, never in the shared export set.
checkSharedRoot :: String -> Either String ()
checkSharedRoot name = do
  Verify.check (isHelper name) ("unknown shared helper " ++ name)
  let private = ["mlf.force.enter", "mlf.force.spine", "mlf.apply.2.multi", "mlf.apply.2.closure"]
  Verify.check (L.notElem eqString name private) ("private helper continuation " ++ name)

-- A load/store displacement is folded into the instruction, not the
-- relocation addend. Check it before instruction selection loses that fact.
checkGlobalOffsets :: LowFunction -> Either String ()
checkGlobalOffsets (LowFunction _ _ _ _ blocks) =
  let valid name offset = Verify.check (offset == 0 || L.not (runtimeGlobal name)) ("nonzero CGU runtime offset " ++ name)
      check inst = case inst of
        LLoad _ _ (LSymbol name) offset -> valid name offset
        LStore _ _ (LSymbol name) offset -> valid name offset
        _ -> Right ()
   in L.foldEither (\_ (LowBlock _ _ code _) -> L.foldEither (\_ -> check) () code) () blocks

-- Do not deduplicate data references before checking their addends. In
-- particular, a preceding valid reference cannot authorize the next one.
staticRoots :: Map String Symbol -> Set String -> Blob -> Either String (Set String)
staticRoots defs initial (Blob _ _ _ fields) =
  let scan roots refs = case refs of
        NoDataFixups -> Right roots
        DataFixup _ name offset rest ->
          if M.member compareString name defs || (eqString name "mlf_static_empty_env" && offset == 0)
            then scan roots rest
            else
              if offset == 0 && isHelper name
                then
                  let next = S.insert compareString name roots
                   in seq next (scan next rest)
                else Left ("invalid CGU static reference " ++ name)
   in scan initial fields

addressRoots :: CguImage -> Either String (Set String)
addressRoots (CguImage defs (CguRefs _ addresses) ro rw _) = do
  let checkAddress roots name =
        if M.member compareString name defs || runtimeGlobal name
          then Right roots
          else
            if isHelper name
              then let next = S.insert compareString name roots in seq next (Right next)
              else Left ("external CGU address " ++ name)
  codeRoots <- L.foldEither checkAddress S.empty (S.toAscList addresses)
  roRoots <- staticRoots defs codeRoots ro
  staticRoots defs roRoots rw

-- Each call was verified against this exact environment before selection.
-- An addressable data symbol is never a callable definition. Private
-- multi-result conventions must stay inside the defining object.
externalCalls :: Target.Target -> Map String R.Signature -> Map String Symbol -> Set String -> Either String [(String, R.Signature)]
externalCalls target declarations defs refs =
  let lookupCall name =
        if eqString name stackProbe
          then case target of
            Target.TargetWindowsX86_64 -> Just (R.Signature [] [])
            _ -> Nothing
          else case M.lookup compareString name support of
            Just sig -> Just sig
            Nothing -> M.lookup compareString name declarations
      collect acc names = case names of
        [] -> Right (L.reverse acc)
        name : rest -> case M.lookup compareString name defs of
          Just (Defined _ 1 _) -> collect acc rest
          Just _ -> Left ("CGU call to data " ++ name)
          Nothing ->
            case lookupCall name of
              Just sig@(R.Signature _ results) ->
                if runtimeGlobal name || L.length results > 1
                  then Left ("invalid external CGU call " ++ name)
                  else let next = (name, sig) : acc in seq next (collect next rest)
              Nothing -> Left ("undeclared CGU call " ++ name)
   in collect [] (S.toAscList refs)

-- All registry bodies go through helperInput, including dependencies of
-- address-taken helpers. Only the requested shared roots change binding,
-- after validation, lowering, stack-map planning and code placement.
data CguSource
  = UnitStream (Maybe String) (String -> Bool) Lower.NativeStream
  | SharedHelpers [String]

data CguPlan
  = CguPlan
      (IO (Either String (ByteArray, Int, Int)))
      [(String, Visibility, R.Signature)]
      [(String, R.Signature)]
      [String]
      [String]
      (Maybe String)

planCgu :: forall asm. Target.Target -> CguBackend asm -> CguSource -> Either String CguPlan
planCgu target (CguBackend startAsm emit place view) source =
  let remember table (LowFunction name public args results _) =
        let binding = if public then Exported else Local
            signature = R.Signature (L.map L.snd args) results
         in M.insert compareString name (binding, signature) table
      user env@(declarations, factories) table assembly cursor = case cursor of
        Left err -> Left err
        Right (Lower.Complete statics _ _) -> do
          let private (Static name visibility _ _ _) = case visibility of
                Local -> checkUnitName name
                Exported -> Left ("exported CGU data " ++ name)
          L.foldEither (\_ -> private) () statics
          ready <- place assembly statics
          addresses <- addressRoots (view ready)
          Right (table, ready, addresses)
        Right (Lower.Emit raw rest) -> do
          checkUnitName (H.helperName raw)
          let input = specializedInputFor factories (Specialize.specialize raw)
          checkGlobalOffsets (SM.inputFunction input)
          next <- emit declarations assembly input
          let names = remember table (SM.inputFunction input)
          seq names (seq next (user env names next rest))
      helper assembly fn = emit M.empty assembly (helperInput fn)
      finish declarations entry publish initial =
        case initial of
          (table, assembly, addresses) -> do
            let roots = S.toAscList (S.union compareString addresses publish)
                bodies = H.helpersFor roots
            complete <- L.foldEither helper assembly bodies
            case view complete of
              CguImage defs (CguRefs calls operands) _ _ write -> do
                -- Check the actual post-helper code too. A new registry
                -- dependency must never become a foreign address by accident.
                let bound name = M.member compareString name defs || runtimeGlobal name
                    expose name symbol = case symbol of
                      Defined Local 1 pos -> if S.member compareString name publish then Defined Exported 1 pos else symbol
                      _ -> symbol
                    symbols = if S.null publish then defs else M.mapWithKey expose defs
                    describe item = case item of
                      (name, (visibility, signature)) ->
                        (name, if S.member compareString name publish then Exported else visibility, signature)
                Verify.check (L.all bound (S.toAscList operands) && L.all bound roots) "unresolved CGU code address"
                case entry of
                  Nothing -> Right ()
                  Just name -> case M.lookup compareString name symbols of
                    Just (Defined Exported 1 _) -> Right ()
                    _ -> Left ("missing public CGU entry " ++ name)
                imports <- externalCalls target declarations symbols calls
                let exported = L.map describe (M.toAscList (L.foldlStrict remember table bodies))
                    direct = L.filter isHelper (L.map L.fst imports)
                Verify.check (S.null publish || L.null direct) "incomplete shared helper closure"
                L.foldEither (\_ -> checkSharedRoot) () direct
                Right (CguPlan (write symbols) exported imports direct (S.toAscList addresses) entry)
   in case source of
        UnitStream entry factories (Lower.NativeStream declarations cursor) -> do
          Verify.check (M.notMember compareString stackProbe declarations) "reserved CGU stack probe declaration"
          ready <- user (declarations, factories) M.empty startAsm cursor
          finish declarations entry S.empty ready
        SharedHelpers names -> do
          L.foldEither (\_ -> checkSharedRoot) () names
          finish M.empty Nothing (S.fromList compareString names) (M.empty, startAsm, S.empty)

-- Keep the target-specific encoders identical to the whole-unit path.
-- Rebuilding the object here changes only the (possibly promoted) table.
cguPlanFor :: Target.Target -> CguSource -> Either String CguPlan
cguPlanFor target = case target of
  Target.TargetDarwinArm64 ->
    let place a ds = L.mapEither Assembly (addStatics a ds)
        view (Assembly (MachO.Object defs code ro rw sm)) =
          CguImage defs (armRefs code) ro rw (\table -> MachO.objectBytesWithStats (MachO.Object table code ro rw sm))
     in planCgu target (CguBackend start emitFunctionInput place view)
  Target.TargetLinuxArm64 ->
    let place a ds = L.mapEither ElfAssembly (addElfStatics a ds)
        view (ElfAssembly (ELF.Object defs code ro rw sm)) =
          CguImage defs (armRefs code) ro rw (\table -> ELF.objectBytesWithStats (ELF.Object table code ro rw sm))
     in planCgu target (CguBackend startElf emitElfFunctionInput place view)
  Target.TargetLinuxX86_64 ->
    let place a ds = L.mapEither X86ElfAssembly (addX86ElfStatics a ds)
        view (X86ElfAssembly (ELF.X86_64Object defs code ro rw sm)) =
          CguImage defs (x86Refs code) ro rw (\table -> ELF.x86_64ObjectBytesWithStats (ELF.X86_64Object table code ro rw sm))
     in planCgu target (CguBackend startX86Elf emitX86ElfFunctionInput place view)
  Target.TargetWindowsX86_64 ->
    let place a ds = L.mapEither X86CoffAssembly (addX86CoffStatics a ds)
        view (X86CoffAssembly (COFF.X86_64Object defs code ro rw sm)) =
          CguImage defs (x86Refs code) ro rw (\table -> COFF.x86_64ObjectBytesWithStats (COFF.X86_64Object table code ro rw sm))
     in planCgu target (CguBackend startX86Coff emitX86CoffFunctionInput place view)

writeCgu :: Either String CguPlan -> IO (Either String CguEmitResult)
writeCgu plan = case plan of
  Left err -> ioReturn (Left err)
  Right (CguPlan write definitions imports calls addresses entry) -> do
    result <- write
    let finish payload = case payload of
          (bytes, count, size) -> CguEmitResult bytes definitions imports calls addresses count size entry
    ioReturn (L.mapEither finish result)

emitUnitExternalHelpers :: CguEmitOptions -> PreparedNativeUnit -> IO (Either String CguEmitResult)
emitUnitExternalHelpers (CguEmitOptions target entry) unit =
  writeCgu
    ( case Lower.streamNative unit of
        Left err -> Left err
        Right stream -> cguPlanFor target (UnitStream entry (factoryInitializers unit) stream)
    )

-- Pure planning. The only IO in emission is the existing byte-array writer.
-- An empty union produces a valid empty object with no MSM1 section.
emitSharedHelpersObject :: Target.Target -> [String] -> IO (Either String CguEmitResult)
emitSharedHelpersObject target names = writeCgu (cguPlanFor target (SharedHelpers names))
