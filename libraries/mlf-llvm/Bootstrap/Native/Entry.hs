-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Entry where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.LLVM.Build as ABI
import qualified Bootstrap.NCG.Object as Object
import Bootstrap.Native.Builder
import Bootstrap.Native.LowIR
import Bootstrap.Native.Prepare
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- One private body per object. The only calls across objects are to
-- exported getters, initializers and confirmed boxed worker entries.
bodySymbol :: String
bodySymbol = "mlf.unit.body"

fallbackSymbol :: String
fallbackSymbol = "mlf_direct_fallback"

workerSymbol :: String -> Int -> String
workerSymbol prefix slot = prefix ++ "_w_" ++ showInt slot

-- Direct references arrive in the spelling used by the installed contract.
externalName :: String -> String
externalName symbol =
  let n = stringLength symbol
   in if n > 0 && eqString (stringSlice symbol 0 1) "@"
        then stringSlice symbol 1 (n - 1)
        else symbol

directSymbol :: ABI.DirectWorker -> String
directSymbol worker = externalName (ABI.directWorkerSymbol worker)

-- The globals object is one vector of GC roots. It starts with the
-- complete export product, followed by imports, then projected exports.
slotOffset :: Int -> Int
slotOffset index = (1 + index) * 8

importSlot :: NativeEntry -> Int -> Either String (String, Int)
importSlot entry slot = case entry of
  LibraryEntry prefix imports _ live _ _ ->
    if slot >= 0 && slot < imports && L.any (\i -> i == slot) live
      then Right (prefix ++ "_globals", slotOffset slot)
      else Left "invalid native library import slot"
  _ -> Left "native import slot outside a library"

statics :: NativeEntry -> [Object.Static]
statics entry =
  let mutable name align bytes = Object.Static name Object.Local Object.Writable align [Object.Zeros bytes]
   in case entry of
        FusedEntry _ -> []
        LibraryEntry prefix imports exports _ _ _ ->
          [ mutable (prefix ++ "_globals") 16 (slotOffset (imports + exports)),
            mutable (prefix ++ "_state") 4 4
          ]
        RootEntry _ _ _ stubs _ ->
          if L.null stubs then [] else [mutable fallbackSymbol 8 (8 * L.length stubs)]

-- A fallback publication writes a pointer into a registered global. A
-- call site alone knows the import vector but cannot check the size of
-- that global, which belongs to the enclosing executable.
validateFallbacks :: NativeEntry -> NativeBindings -> Either String ()
validateFallbacks entry (NativeBindings _ factories _ fallbacks) =
  let count = case entry of
        RootEntry _ _ _ stubs _ -> L.length stubs
        _ -> 0
      valid (binder, entries) = case IM.lookup binder factories of
        Nothing -> False
        Just (_, arity) ->
          L.all (\(slot, index) -> slot >= 0 && slot < arity && index >= 0 && index < count) entries
   in L.ensure (L.all valid (IM.toList fallbacks)) "invalid native direct fallback binding"

-- Values supplied by the caller are lazy arguments. Build the complete
-- vector before publishing any fallback. The initializer copies all live
-- imports into registered slots before the body can trigger collection.
factoryCall ::
  String ->
  [(Int, Int)] ->
  [LowValue] ->
  Int ->
  Either String ([LowInst], LowValue, Int)
factoryCall prefix fallbacks values next = do
  let arity = L.length values
      buffer = LReg next
      output = next + 1
      fill index value = LStore LGc value buffer (index * 8)
      remember (slot, index) = case L.at slot values of
        Just value ->
          if index >= 0
            then Right (LStore LGc value (LSymbol fallbackSymbol) (index * 8))
            else Left "invalid native direct fallback index"
        Nothing -> Left "invalid native direct fallback import slot"
  L.ensure (arity > 0) "native factory requires an import vector"
  copies <- L.traverseEither remember fallbacks
  let invoke = LCall [(output, LGc)] (LSymbol (prefix ++ "_init")) [(LPtr, buffer)]
      stores = L.zipWith fill (L.range 0 (arity - 1)) values
      code = LAlloca next (arity * 8) 8 : L.append stores (L.append copies [invoke])
  Right (code, LReg output, output + 1)

-- All adapters use the platform C convention, including main's 32-bit
-- arguments and status. The program body itself takes no arguments.
adapter ::
  String ->
  [LowType] ->
  LowType ->
  ([LowValue] -> Build () ()) ->
  Either String LowFunction
adapter name params output action =
  L.mapEither L.fst (function name True params [output] action ())

callVoid :: String -> [(LowType, LowValue)] -> Build () ()
callVoid target args = emit (LCall [] (LSymbol target) args)

register :: String -> Int -> Build () ()
register name size = do
  let base = LSymbol name
  end <- binary LPtr LAdd base (LImm size)
  callVoid "mlf_register_roots" [(LPtr, base), (LPtr, end)]

mainFunction :: Bool -> Either String LowFunction
mainFunction execute =
  adapter
    "main"
    [LI32, LPtr]
    LI32
    ( \args -> case args of
        [argc, argv] -> do
          callVoid "mlf_set_args" [(LI32, argc), (LPtr, argv)]
          root <- call LGc (LSymbol "mlf_entry") []
          status <- call LI32 (LSymbol "mlf_run") [(LGc, root), (LI64, LImm (if execute then 1 else 0))]
          close (LRet [status])
        _ -> failure "expected argc and argv"
    )

applyImport :: LowValue -> (String, Int) -> Build () LowValue
applyImport fn (prefix, slot) = do
  value <- call LGc (LSymbol (prefix ++ "_get")) [(LI64, LImm slot)]
  call LGc (LSymbol "mlf_application") [(LGc, fn), (LGc, value)]

programEntry :: Bool -> Int -> [(String, Int)] -> Either String LowFunction
programEntry split count imports =
  let start _ = do
        callVoid runtimeAbi []
        if count > 0 then register fallbackSymbol (8 * count) else result ()
        body <- call LGc (LSymbol bodySymbol) []
        applied <- L.foldM applyImport body imports
        value <- if split then call LGc (LSymbol "mlf_force") [(LGc, applied)] else result applied
        close (LRet [value])
   in adapter "mlf_entry" [] LGc start

-- The runtime apply entries handle up to four arguments. Earlier chunks
-- can return a partial application; only the last invocation is in tail
-- position. Each stub looks up its own registered slot on every call.
applyFallback :: LowValue -> [LowValue] -> Build () ()
applyFallback fn args = case args of
  [] -> close (LRet [fn])
  _ ->
    let part = L.take 4 args
        rest = L.drop 4 args
        target = LSymbol ("mlf_apply" ++ showInt (L.length part))
        values = L.map (\v -> (LGc, v)) (fn : part)
     in if L.null rest
          then close (LTail target values)
          else do
            partial <- call LGc target values
            applyFallback partial rest

fallbackStub :: (Int, (String, Int)) -> Either String LowFunction
fallbackStub (index, (symbol, arity)) = do
  let invoke args = do
        fn <- load LGc (LSymbol fallbackSymbol) (index * 8)
        applyFallback fn args
  L.ensure (arity > 0) "invalid native direct fallback arity"
  adapter (externalName symbol) (L.replicate arity LGc) LGc invoke

copyImport :: LowValue -> LowValue -> Int -> Build () ()
copyImport globals imports slot = do
  value <- load LGc imports (slot * 8)
  emit (LStore LGc value globals (slotOffset slot))

publishExport :: LowValue -> LowValue -> Int -> (Int, [Int]) -> Build () ()
publishExport globals root imports (slot, path) = do
  let project value index = call LGc (LSymbol "mlf_field") [(LGc, value), (LI64, LImm index)]
  field <- L.foldM project root path
  emit (LStore LGc field globals (slotOffset (imports + slot)))

-- Preserve the three-state initialization protocol across the ABI. Loading
-- a ready crate returns its saved product; re-entering a busy crate traps.
initializer :: String -> Int -> Int -> [Int] -> [(Int, [Int])] -> Either String LowFunction
initializer prefix imports exports live paths =
  let globalsName = prefix ++ "_globals"
      globals = LSymbol globalsName
      status = LSymbol (prefix ++ "_state")
      start input = do
        freshState <- label
        invalid <- label
        done <- label
        current <- load LI32 status 0
        close (LSwitch LI32 current [(0, edge freshState), (2, edge done)] (edge invalid))
        begin invalid []
        close LTrap
        begin freshState []
        if imports > 0
          then do
            setup <- label
            missing <- compareValue LPtr LEq input (LImm 0)
            branch missing invalid setup
            begin setup []
          else result ()
        emit (LStore LI32 (LImm 1) status 0)
        callVoid runtimeAbi []
        register globalsName (slotOffset (imports + exports))
        L.mapM_ (copyImport globals input) live
        root <- call LGc (LSymbol bodySymbol) []
        emit (LStore LGc root globals 0)
        L.mapM_ (publishExport globals root imports) paths
        emit (LStore LI32 (LImm 2) status 0)
        jump done []
        begin done []
        saved <- load LGc globals 0
        close (LRet [saved])
   in adapter
        (prefix ++ "_init")
        [LPtr]
        LGc
        ( \args -> case args of
            [input] -> start input
            _ -> failure "expected import vector"
        )

getter :: String -> Int -> Int -> Either String LowFunction
getter prefix imports exports =
  let readSlot slot = do
        invalid <- label
        valid <- label
        if imports > 0
          then do
            bounds <- label
            status <- load LI32 (LSymbol (prefix ++ "_state")) 0
            ready <- compareValue LI32 LEq status (LImm 2)
            branch ready bounds invalid
            begin bounds []
          else do
            ignored <- call LGc (LSymbol (prefix ++ "_init")) [(LPtr, LImm 0)]
            result ()
        within <- compareValue LI64 LULt slot (LImm exports)
        branch within valid invalid
        begin invalid []
        close LTrap
        begin valid []
        bytes <- binary LI64 LShl slot (LImm 3)
        base <- binary LPtr LAdd (LSymbol (prefix ++ "_globals")) bytes
        value <- load LGc base (slotOffset imports)
        close (LRet [value])
   in adapter
        (prefix ++ "_get")
        [LI64]
        LGc
        ( \args -> case args of
            [slot] -> readSlot slot
            _ -> failure "expected export slot"
        )

functions :: NativeEntry -> Either String [LowFunction]
functions entry = case entry of
  FusedEntry execute -> do
    start <- programEntry False 0 []
    main <- mainFunction execute
    Right [start, main]
  LibraryEntry prefix imports exports live paths _ -> do
    L.ensure (imports >= 0 && exports >= 0) "invalid native library width"
    L.ensure (L.all (\i -> i >= 0 && i < imports) live) "invalid native library import slot"
    L.ensure (L.all (\(i, path) -> i >= 0 && i < exports && L.all (\n -> n == 0 || n == 1) path) paths) "invalid native library export path"
    initialize <- initializer prefix imports exports live paths
    get <- getter prefix imports exports
    Right [initialize, get]
  RootEntry execute _ _ stubs imports -> do
    let count = L.length stubs
    L.ensure (L.all (\(_, i) -> i >= 0) imports) "invalid native root import slot"
    fallback <- L.traverseEither fallbackStub (L.zip (L.range 0 (count - 1)) stubs)
    start <- programEntry True count imports
    main <- mainFunction execute
    Right (L.append fallback [start, main])
