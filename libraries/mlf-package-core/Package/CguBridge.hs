-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.CguBridge
  ( Role (..),
    PortBinding (..),
    Evidence (..),
    runtimeSymbols,
    adapt,
  )
where

import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG as N
import Bootstrap.NCG.Object (Visibility (..))
import qualified Bootstrap.NCG.Target as T
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import Bootstrap.Native.Prepare (runtimeAbi)
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Verify as V
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive
import qualified Package.CguCache as C
import qualified Package.CguPolicy as P
import qualified Package.OS as O

-- The checked plan supplies the unit's initializer or the glue's entry.
-- Neither the object nor its cache manifest can authorize a business port.
data Role = Unit String | Glue String | Shared

data PortBinding = PortBinding String String R.Signature

-- Exact business exports and calls, fallback uses, ordered initializer
-- calls, external data and tag ownership. Keep the trace in producer order.
data Evidence = Evidence [PortBinding] [PortBinding] [String] [String] [String] [(String, String)]

low :: LowType -> String
low t = case t of
  LGc -> "LGc"
  LPtr -> "LPtr"
  LI1 -> "LI1"
  LI8 -> "LI8"
  LI16 -> "LI16"
  LI32 -> "LI32"
  LI64 -> "LI64"
  LF64 -> "LF64"

symbol :: String -> String -> R.Signature -> C.Symbol
symbol name origin (R.Signature args results) = C.Symbol name origin (L.map low args) (L.map low results)

runtimeSymbols :: [C.Symbol]
runtimeSymbols = L.map (\(name, sig) -> symbol name runtimeAbi sig) R.runtimeFunctions

checked :: String -> String -> R.Signature -> R.Signature -> Either String C.Symbol
checked name origin (R.Signature xs ys) sig@(R.Signature args results) = do
  L.ensure (stringLength origin > 0 && V.sameTypes xs args && V.sameTypes ys results) ("CGU signature or origin mismatch: " ++ name)
  Right (symbol name origin sig)

-- Refuse missing and superfluous bindings, including attempts to provide
-- an origin for a reserved name. The registry owns runtime/helper ABIs.
bindings :: [PortBinding] -> [String] -> Either String (Map String (String, R.Signature))
bindings expected actual = do
  let entries = L.map (\(PortBinding n origin sig) -> (n, (origin, sig))) expected
      table = M.fromList compareString entries
  L.ensure (M.size table == L.length expected && L.eqList eqString (M.keys table) actual) "CGU business port coverage"
  Right table

-- Feed this function the result of the indicated target's emitter. The
-- caller still checks the bytes, certificate and full link plan separately.
adapt :: T.Target -> C.Key -> Role -> Evidence -> N.CguEmitResult -> Either String (ByteArray, C.Emission)
adapt target key role (Evidence exports uses fallback edges external tags) result@(N.CguEmitResult bytes defs refs _ _ count size entry) = do
  let triple = T.targetTriple target
      calls = N.helperCallRoots result
      addresses = N.helperAddrRoots result
      names = L.map (\(n, _, _) -> n) defs
      defined = S.fromList compareString names
      imports = L.map L.fst refs
      canonical xs = S.toAscList (S.fromList compareString xs)
      ordered xs = L.eqList eqString xs (canonical xs)
      visible (n, v, _) = case v of
        Local -> Nothing
        Exported -> Just n
      published = L.mapMaybe visible defs
      inits = L.filter (O.starts "mlf_u_") published
      runtime n = L.isJust (R.runtimeSignature n) || L.elem eqString n R.runtimeGlobals || eqString n N.stackProbe
      business n = L.not (N.isHelper n || runtime n)
      unitEntry n = L.ensure (C.sharesHelpers key && L.eqMaybe eqString entry (Just n) && L.elem eqString n published) "CGU entry mismatch"
  L.ensure (eqString triple (C.keyTarget key)) "CGU target mismatch"
  L.ensure (L.all ordered [names, imports, calls, addresses] && L.all (\n -> S.notMember compareString n defined) imports) "noncanonical CGU tables"
  L.ensure (L.all (\n -> L.not (runtime n)) names && L.all (\n -> L.elem eqString n R.runtimeGlobals) external) "reserved CGU definition or foreign data"
  L.ensure (count >= 0 && count <= L.length defs) "CGU function count"
  L.ensure (L.eqList eqString calls (L.filter N.isHelper imports) && L.all N.isHelper addresses) "CGU helper roots"
  _ <- C.publicRoots calls
  (root, roots) <- case role of
    Unit init -> do
      unitEntry init
      L.ensure (L.eqList eqString inits [init]) "CGU initializer mismatch"
      Right (Just init, [])
    Glue start -> do
      unitEntry start
      L.ensure (eqString start "mlf_entry" && L.null inits) "invalid CGU glue entry"
      Right (Just start, [])
    Shared -> case C.sharedRoots key of
      Nothing -> Left "expected shared helper key"
      Just required -> do
        L.ensure (L.isNothing entry && L.null addresses && L.null calls && L.null edges && L.null fallback && L.null tags && L.null uses && L.all N.isHelper names) "invalid shared helper object"
        L.ensure (L.eqList eqString published required) "CGU helper exports"
        Right (Nothing, required)
  let closure = L.map H.helperName (H.helpersFor (L.append addresses roots))
  L.ensure (L.eqList eqString (canonical closure) (L.filter N.isHelper names) && L.eqList eqString roots (L.filter N.isHelper published)) "CGU helper closure"
  offers <- bindings exports (L.filter business published)
  needs <- bindings uses (L.filter business imports)
  let port table n sig = case M.lookup compareString n table of
        Just (origin, expected) -> checked n origin expected sig
        Nothing -> Left ("missing checked CGU port: " ++ n)
      resolve table n sig = case H.helperSignature n of
        Just expected -> checked n "Bootstrap.Native.Helpers" expected sig
        Nothing -> port table n sig
      definition (n, v, sig) = case v of
        Local -> do
          local <- if N.isHelper n then resolve offers n sig else Right (symbol n (C.keyDigest key) sig)
          Right (C.Definition C.LocalCode local)
        Exported -> L.mapEither (C.Definition C.PublicCode) (resolve offers n sig)
      reference (n, sig) = case R.runtimeSignature n of
        Just expected -> checked n runtimeAbi expected sig
        Nothing -> if eqString n N.stackProbe && P.windows triple then checked n "win64" (R.Signature [] []) sig else resolve needs n sig
  definitions <- L.traverseEither definition defs
  symbols <- L.traverseEither reference refs
  Right (bytes, C.Emission definitions symbols calls addresses count size root fallback edges external tags)
