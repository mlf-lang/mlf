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

data Target = TargetDarwinArm64 | TargetLinuxArm64 | TargetLinuxX86_64 | TargetWindowsX86_64

defaultTarget :: Target
defaultTarget = TargetDarwinArm64

supportedTargets :: [Target]
supportedTargets = [TargetDarwinArm64, TargetLinuxArm64, TargetLinuxX86_64, TargetWindowsX86_64]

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
  TargetDarwinArm64 -> case b of TargetDarwinArm64 -> True; _ -> False
  TargetLinuxArm64 -> case b of TargetLinuxArm64 -> True; _ -> False
  TargetLinuxX86_64 -> case b of TargetLinuxX86_64 -> True; _ -> False
  TargetWindowsX86_64 -> case b of TargetWindowsX86_64 -> True; _ -> False

targetArch :: Target -> Arch
targetArch target = case target of
  TargetDarwinArm64 -> ArchArm64
  TargetLinuxArm64 -> ArchArm64
  TargetLinuxX86_64 -> ArchX86_64
  TargetWindowsX86_64 -> ArchX86_64

targetOS :: Target -> TargetOS
targetOS target = case target of
  TargetDarwinArm64 -> OSDarwin
  TargetLinuxArm64 -> OSLinux
  TargetLinuxX86_64 -> OSLinux
  TargetWindowsX86_64 -> OSWindows

targetFormat :: Target -> ObjFormat
targetFormat target = case target of
  TargetDarwinArm64 -> FormatMachO
  TargetLinuxArm64 -> FormatELF
  TargetLinuxX86_64 -> FormatELF
  TargetWindowsX86_64 -> FormatCOFF

targetABI :: Target -> CallingConv
targetABI target = case target of
  TargetDarwinArm64 -> ABIDarwinArm64
  TargetLinuxArm64 -> ABILinuxArm64
  TargetLinuxX86_64 -> ABISysV64
  TargetWindowsX86_64 -> ABIWin64

targetCapability :: Target -> String
targetCapability target = case target of
  TargetDarwinArm64 -> "mlf-ncg-darwin-arm64-v1"
  TargetLinuxArm64 -> "mlf-ncg-linux-arm64-v1"
  TargetLinuxX86_64 -> "mlf-ncg-linux-x86_64-v1"
  TargetWindowsX86_64 -> "mlf-ncg-windows-x86_64-v1"

targetCodegen :: Target -> String
targetCodegen = targetCapability

targetName :: Target -> String
targetName target = case target of
  TargetDarwinArm64 -> "darwin-arm64"
  TargetLinuxArm64 -> "linux-arm64"
  TargetLinuxX86_64 -> "linux-x86_64"
  TargetWindowsX86_64 -> "windows-x86_64"

targetCPU :: Target -> String
targetCPU target = case target of
  TargetDarwinArm64 -> "arm64-generic"
  TargetLinuxArm64 -> "arm64-generic"
  TargetLinuxX86_64 -> "x86-64-v2"
  TargetWindowsX86_64 -> "x86-64-v2"

targetLayout :: Target -> String
targetLayout target = case target of
  TargetDarwinArm64 -> "mach-o-64-le-mh-object-v1"
  TargetLinuxArm64 -> "elf-64-le-et-rel-v1"
  TargetLinuxX86_64 -> "elf-64-le-et-rel-v1"
  TargetWindowsX86_64 -> "coff-64-le-amd64-v1"

targetTriple :: Target -> String
targetTriple target = case target of
  TargetDarwinArm64 -> "arm64-apple-macos"
  TargetLinuxArm64 -> "aarch64-unknown-linux-gnu"
  TargetLinuxX86_64 -> "x86_64-unknown-linux-gnu"
  TargetWindowsX86_64 -> "x86_64-pc-windows-gnu"

targetKeyFields :: Target -> String -> [String]
targetKeyFields target runtimeAbi =
  [objectBackend, targetCodegen target, targetName target, targetCPU target, runtimeAbi, targetLayout target]

targetDescription :: Target -> String
targetDescription target = case target of
  TargetDarwinArm64 -> "Darwin arm64"
  TargetLinuxArm64 -> "Linux arm64"
  TargetLinuxX86_64 -> "Linux x86_64"
  TargetWindowsX86_64 -> "Windows x86_64"

targetSymbolPrefix :: Target -> String
targetSymbolPrefix target = case target of
  TargetDarwinArm64 -> "_"
  TargetLinuxArm64 -> ""
  TargetLinuxX86_64 -> ""
  TargetWindowsX86_64 -> ""

targetDataLayoutPrefix :: Target -> String
targetDataLayoutPrefix target = case target of
  TargetDarwinArm64 -> "e-"
  TargetLinuxArm64 -> "e-"
  TargetLinuxX86_64 -> "e-"
  TargetWindowsX86_64 -> "e-"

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
   in stringLength text
        >= n
        && eqString (stringSlice text 0 n) prefix
        && validVersionSuffix (stringSlice text n (stringLength text - n))

-- Darwin aliases: "darwin" (clang -dumpmachine), "macosx" (Clang LLVM IR),
-- and "macos" (canonical alias), with optional dotted numeric OS version.
-- Linux ARM64 and x86_64 accept exact gnu/musl triples without arbitrary suffixes.
parseTriple :: String -> Maybe Target
parseTriple triple =
  if hasPrefixWithVersion "arm64-apple-darwin" triple
    || hasPrefixWithVersion "arm64-apple-macosx" triple
    || hasPrefixWithVersion "arm64-apple-macos" triple
    || hasPrefixWithVersion "aarch64-apple-darwin" triple
    || hasPrefixWithVersion "aarch64-apple-macosx" triple
    || hasPrefixWithVersion "aarch64-apple-macos" triple
    then Just TargetDarwinArm64
    else
      if eqString triple "aarch64-unknown-linux-gnu"
        || eqString triple "aarch64-linux-gnu"
        || eqString triple "aarch64-unknown-linux-musl"
        || eqString triple "aarch64-linux-musl"
        || eqString triple "arm64-unknown-linux-gnu"
        || eqString triple "arm64-linux-gnu"
        || eqString triple "arm64-unknown-linux-musl"
        || eqString triple "arm64-linux-musl"
        then Just TargetLinuxArm64
        else
          if eqString triple "x86_64-unknown-linux-gnu"
            || eqString triple "x86_64-pc-linux-gnu"
            || eqString triple "x86_64-linux-gnu"
            || eqString triple "x86_64-unknown-linux-musl"
            || eqString triple "x86_64-pc-linux-musl"
            || eqString triple "x86_64-linux-musl"
            || eqString triple "amd64-unknown-linux-gnu"
            || eqString triple "amd64-pc-linux-gnu"
            || eqString triple "amd64-linux-gnu"
            || eqString triple "amd64-unknown-linux-musl"
            || eqString triple "amd64-pc-linux-musl"
            || eqString triple "amd64-linux-musl"
            then Just TargetLinuxX86_64
            else
              if eqString triple "x86_64-pc-windows-gnu"
                || eqString triple "x86_64-w64-windows-gnu"
                || eqString triple "x86_64-w64-mingw32"
                || eqString triple "x86_64-unknown-windows-gnu"
                || eqString triple "x86_64-windows-gnu"
                || eqString triple "amd64-pc-windows-gnu"
                || eqString triple "amd64-w64-windows-gnu"
                || eqString triple "amd64-w64-mingw32"
                || eqString triple "amd64-unknown-windows-gnu"
                || eqString triple "amd64-windows-gnu"
                then Just TargetWindowsX86_64
                else Nothing

matchesTargetTriple :: Target -> String -> Bool
matchesTargetTriple expected triple = case parseTriple triple of
  Just actual -> eqTarget expected actual
  Nothing -> False

hostTarget :: String -> String -> Maybe Target
hostTarget system machine =
  if eqString system "Darwin" && (eqString machine "arm64" || eqString machine "aarch64")
    then Just TargetDarwinArm64
    else
      if eqString system "Linux" && (eqString machine "aarch64" || eqString machine "arm64")
        then Just TargetLinuxArm64
        else
          if eqString system "Linux" && (eqString machine "x86_64" || eqString machine "amd64")
            then Just TargetLinuxX86_64
            else
              if eqString system "Windows"
                && (eqString machine "x86_64" || eqString machine "amd64" || eqString machine "AMD64")
                then Just TargetWindowsX86_64
                else Nothing

unsupportedHostMessage :: String
unsupportedHostMessage = "mlf-ncg requires Darwin arm64, Linux arm64, Linux x86_64 or Windows x86_64"

unsupportedTripleMessage :: String -> String
unsupportedTripleMessage triple = "mlf-ncg requires Darwin arm64, Linux arm64, Linux x86_64 or Windows x86_64, requested " ++ triple

unsupportedTripleForMessage :: Target -> String -> String
unsupportedTripleForMessage expected triple =
  "mlf-ncg requires " ++ targetDescription expected ++ ", requested " ++ triple
