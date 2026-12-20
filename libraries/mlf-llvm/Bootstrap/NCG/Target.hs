-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Target where

import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Zero-overhead target metadata shared by NCG emitters, cache keys,
-- object validators and CLI/package drivers. Kept free of mlf-xmlf
-- imports so standalone NCG unit tests compile directly.
data Arch = ArchArm64 | ArchX86_64

data TargetOS = OSDarwin | OSLinux | OSWindows

data ObjFormat = FormatMachO | FormatELF | FormatCOFF

data CallingConv = ABIDarwinArm64 | ABILinuxArm64 | ABISysV64 | ABIWin64

data Target = TargetDarwinArm64

defaultTarget :: Target
defaultTarget = TargetDarwinArm64

supportedTargets :: [Target]
supportedTargets = [TargetDarwinArm64]

objectBackend :: String
objectBackend = "mlf-ncg"

eqArch :: Arch -> Arch -> Bool
eqArch a b = case a of
  ArchArm64 -> case b of ArchArm64 -> True; _ -> False
  ArchX86_64 -> case b of ArchX86_64 -> True; _ -> False

eqTargetOS :: TargetOS -> TargetOS -> Bool
eqTargetOS a b = case a of
  OSDarwin -> case b of OSDarwin -> True; _ -> False
  OSLinux -> case b of OSLinux -> True; _ -> False
  OSWindows -> case b of OSWindows -> True; _ -> False

eqObjFormat :: ObjFormat -> ObjFormat -> Bool
eqObjFormat a b = case a of
  FormatMachO -> case b of FormatMachO -> True; _ -> False
  FormatELF -> case b of FormatELF -> True; _ -> False
  FormatCOFF -> case b of FormatCOFF -> True; _ -> False

eqCallingConv :: CallingConv -> CallingConv -> Bool
eqCallingConv a b = case a of
  ABIDarwinArm64 -> case b of ABIDarwinArm64 -> True; _ -> False
  ABILinuxArm64 -> case b of ABILinuxArm64 -> True; _ -> False
  ABISysV64 -> case b of ABISysV64 -> True; _ -> False
  ABIWin64 -> case b of ABIWin64 -> True; _ -> False

eqTarget :: Target -> Target -> Bool
eqTarget a b = case a of
  TargetDarwinArm64 -> case b of TargetDarwinArm64 -> True

targetArch :: Target -> Arch
targetArch target = case target of
  TargetDarwinArm64 -> ArchArm64

targetOS :: Target -> TargetOS
targetOS target = case target of
  TargetDarwinArm64 -> OSDarwin

targetFormat :: Target -> ObjFormat
targetFormat target = case target of
  TargetDarwinArm64 -> FormatMachO

targetABI :: Target -> CallingConv
targetABI target = case target of
  TargetDarwinArm64 -> ABIDarwinArm64

targetCapability :: Target -> String
targetCapability target = case target of
  TargetDarwinArm64 -> "mlf-ncg-darwin-arm64-v1"

targetCodegen :: Target -> String
targetCodegen = targetCapability

targetName :: Target -> String
targetName target = case target of
  TargetDarwinArm64 -> "darwin-arm64"

targetCPU :: Target -> String
targetCPU target = case target of
  TargetDarwinArm64 -> "arm64-generic"

targetLayout :: Target -> String
targetLayout target = case target of
  TargetDarwinArm64 -> "mach-o-64-le-mh-object-v1"

targetKeyFields :: Target -> String -> [String]
targetKeyFields target runtimeAbi =
  [objectBackend, targetCodegen target, targetName target, targetCPU target, runtimeAbi, targetLayout target]

targetDescription :: Target -> String
targetDescription target = case target of
  TargetDarwinArm64 -> "Darwin arm64"

targetSymbolPrefix :: Target -> String
targetSymbolPrefix target = case target of
  TargetDarwinArm64 -> "_"

targetDataLayoutPrefix :: Target -> String
targetDataLayoutPrefix target = case target of
  TargetDarwinArm64 -> "e-"

capabilitiesText :: String
capabilitiesText = L.intercalate " " (L.map targetCapability supportedTargets)

isAsciiDigit :: Int -> Bool
isAsciiDigit code = code >= 48 && code <= 57

-- Accept empty suffix or dotted decimal version segments ([0-9]+(\.[0-9]+)*).
validVersionSuffix :: String -> Bool
validVersionSuffix suffix =
  let end = stringLength suffix
      scan i needDigit =
        if i == end
          then L.not needDigit
          else
            let c = stringCodeAt suffix i
             in if isAsciiDigit c
                  then scan (i + 1) False
                  else
                    if c == 46 && L.not needDigit
                      then scan (i + 1) True
                      else False
   in end == 0 || scan 0 True

hasPrefixWithVersion :: String -> String -> Bool
hasPrefixWithVersion prefix text =
  let n = stringLength prefix
   in stringLength text >= n
        && eqString (stringSlice text 0 n) prefix
        && validVersionSuffix (stringSlice text n (stringLength text - n))

-- Darwin aliases: "darwin" (clang -dumpmachine), "macosx" (Clang LLVM IR),
-- and "macos" (canonical alias), with optional dotted numeric OS version.
parseTriple :: String -> Maybe Target
parseTriple triple =
  if hasPrefixWithVersion "arm64-apple-darwin" triple
    || hasPrefixWithVersion "arm64-apple-macosx" triple
    || hasPrefixWithVersion "arm64-apple-macos" triple
    || hasPrefixWithVersion "aarch64-apple-darwin" triple
    || hasPrefixWithVersion "aarch64-apple-macosx" triple
    || hasPrefixWithVersion "aarch64-apple-macos" triple
    then Just TargetDarwinArm64
    else Nothing

matchesTargetTriple :: Target -> String -> Bool
matchesTargetTriple expected triple = case parseTriple triple of
  Just actual -> eqTarget expected actual
  Nothing -> False

hostTarget :: String -> String -> Maybe Target
hostTarget system machine =
  if eqString system "Darwin" && (eqString machine "arm64" || eqString machine "aarch64")
    then Just TargetDarwinArm64
    else Nothing

unsupportedHostMessage :: String
unsupportedHostMessage = "mlf-ncg requires Darwin arm64"

unsupportedTripleMessage :: String -> String
unsupportedTripleMessage triple = "mlf-ncg requires Darwin arm64, requested " ++ triple
