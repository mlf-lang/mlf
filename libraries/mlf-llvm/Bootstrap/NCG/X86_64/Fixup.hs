-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Fixup
  ( Relocation (..),
    Fixups (..),
    CodeChunks (..),
    Code (..),
    emptyCode,
    codeBytesSize,
    layout,
    relative,
    resolve,
    encodeFunction,
    Positioned,
    position,
    positionBranches,
    codeSize,
    labelTable,
    stream,
    stackMapPlan,
    withStackMapPlan,
    encodePositioned,
    encodePositionedWithStackMap,
    codeToBytes,
    writeCodeToByteArray,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.NCG.StackMap as SM
import qualified Bootstrap.NCG.X86_64.Encode as E
import Bootstrap.NCG.X86_64.Physical
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Relocation offsets are always the exact byte offset of the 4-byte
-- (or 8-byte for Absolute64) patch field within the section.
-- RelPC32 (call/jmp rel32): addend -4 (ELF: R_X86_64_PLT32).
-- RipRel32 (lea r64, [rip+disp32]): addend -4 (ELF: R_X86_64_PC32;
--   opcode byte at offset - 2 can be relaxed to 0x8B + REX_GOTPCRELX).
-- GotRel32 (mov r64, [rip+disp32]): addend -4 (ELF: R_X86_64_REX_GOTPCRELX).
-- Absolute64: 8-byte static pointer (ELF: R_X86_64_64).
data Relocation = RelPC32 | RipRel32 | GotRel32 | Absolute64

data Fixups = NoFixups | Fixup !Int !String !Relocation !Fixups

-- Encoded instruction bytes accumulate in reverse without per-byte list
-- cells. Each packed integer holds at most 6 bytes (48 bits), staying a
-- small nonnegative unboxed tagged Int under native MLF.
data CodeChunks
  = CodeEnd
  | CodeSmall !Int !Int !CodeChunks
  | CodeWide !Int !Int !Int !CodeChunks

data Code = Code !Int !CodeChunks !Fixups

emptyCode :: Code
emptyCode = Code 0 CodeEnd NoFixups

codeBytesSize :: Code -> Int
codeBytesSize (Code n _ _) = n

layout :: Int -> IntMap Int -> [X64Inst] -> Either String (Int, IntMap Int)
layout start labels instructions =
  case layoutWide False start labels instructions of
    Left err -> Left err
    Right (WideLayout size table _ _) -> Right (size, table)

-- Total size, labels, number of recorded local branches and their
-- all-rel32 PCs in reverse order. Only positionBranches records sites.
data WideLayout = WideLayout !Int !(IntMap Int) !Int [Int]

layoutWide :: Bool -> Int -> IntMap Int -> [X64Inst] -> Either String WideLayout
layoutWide track start initial instructions =
  let scan pc labels count sites remaining = case remaining of
        [] -> Right (WideLayout pc labels count sites)
        XLabel tag : rest ->
          let next = IM.insert tag pc labels
           in if IM.size next == IM.size labels
                then Left ("duplicate label " ++ showInt tag)
                else seq next (scan pc next count sites rest)
        i : rest ->
          let nextPC = pc + instSize i
              local = case i of
                XJmp _ -> track
                XJcc _ _ -> track
                _ -> False
           in if nextPC > 2147483647
                then Left "text section exceeds 2 GiB"
                else
                  if local
                    then
                      let more = pc : sites
                          index = count + 1
                       in seq more (seq index (scan nextPC labels index more rest))
                    else scan nextPC labels count sites rest
   in scan start initial 0 [] instructions

-- On x86_64, PC-relative displacements are measured from the end of the
-- branch instruction (pc + size).
relative :: IntMap Int -> Int -> Int -> Int -> Int -> Either String Int
relative labels end pc size tag = case IM.lookup tag labels of
  Nothing -> Left ("undefined label " ++ showInt tag)
  Just target ->
    if target >= end
      then Left ("branch past function at label " ++ showInt tag)
      else Right (target - (pc + size))

resolve :: IntMap Int -> Int -> Int -> X64Inst -> Either String E.Encoded
resolve labels end pc i =
  let local size tag = case relative labels end pc size tag of
        Left err -> Left err
        Right delta -> E.encode i delta
   in case i of
        XJmp tag -> local 5 tag
        XJcc _ tag -> local 6 tag
        _ -> E.encode i 0

resolveShort :: IntMap Int -> Int -> Int -> X64Inst -> Either String E.Encoded
resolveShort labels end pc i =
  let local tag = case relative labels end pc 2 tag of
        Left err -> Left err
        Right delta -> E.encodeShort i delta
   in case i of
        XJmp tag -> local tag
        XJcc _ tag -> local tag
        _ -> Left "short branch PC does not name a local branch"

-- The stream remains symbolic for stack verification. The fourth field
-- records the final PCs of the local branches to emit in two bytes.
-- The optional fifth field carries unresolved per-call-site stack-map
-- metadata paired 1:1 with emitted XCallSym/XCallReg instructions.
data Positioned = Positioned !Int !(IntMap Int) [X64Inst] [Int] !(Maybe SM.FunctionStackMapPlan)

codeSize :: Positioned -> Int
codeSize (Positioned size _ _ _ _) = size

labelTable :: Positioned -> IntMap Int
labelTable (Positioned _ labels _ _ _) = labels

stream :: Positioned -> [X64Inst]
stream (Positioned _ _ code _ _) = code

stackMapPlan :: Positioned -> Maybe SM.FunctionStackMapPlan
stackMapPlan (Positioned _ _ _ _ plan) = plan

withStackMapPlan :: SM.FunctionStackMapPlan -> Positioned -> Positioned
withStackMapPlan plan (Positioned size labels code shorts _) =
  Positioned size labels code shorts (Just plan)

position :: [X64Inst] -> Either String Positioned
position code = case layout 0 IM.empty code of
  Left err -> Left err
  Right (size, labels) -> Right (Positioned size labels code [] Nothing)

data PlaceCtx = PlaceCtx !Int !(IntMap Int) [X64Inst]

data PlaceState = PlaceState !Int !(IntMap Int) [Int] [Int]

-- Pure 3-argument tail-recursive branch placement (O(1) stack, Win64 musttail
-- safe, zero STArray and zero full-map rebuild).
placeBranches :: PlaceCtx -> PlaceState -> [X64Inst] -> Either String Positioned
placeBranches ctx@(PlaceCtx size wideLabels code) state@(PlaceState saved finalLabels shorts sites) remaining =
  case remaining of
    [] ->
      let revShorts = L.reverse shorts
          finalSize = size - saved
       in seq revShorts (seq finalSize (Right (Positioned finalSize finalLabels code revShorts Nothing)))
    XLabel tag : rest ->
      if saved == 0
        then placeBranches ctx state rest
        else case IM.lookup tag wideLabels of
          Nothing -> placeBranches ctx state rest
          Just widePC ->
            let adjusted = widePC - saved
                nextLabels = seq adjusted (IM.insert tag adjusted finalLabels)
                nextState = seq nextLabels (PlaceState saved nextLabels shorts sites)
             in seq nextState (placeBranches ctx nextState rest)
    i : rest ->
      let local width tag = case IM.lookup tag wideLabels of
            Nothing -> Left ("unbound machine label " ++ showInt tag)
            Just target ->
              if target >= size
                then Left "branch beyond function"
                else case sites of
                  [] -> Left "internal branch site underflow"
                  old : moreSites ->
                    let delta = if target > old then target - (old + width) else target - (old + 2)
                     in if fitsImm8 delta
                          then
                            let here = old - saved
                                nextSaved = saved + width - 2
                                nextShorts = seq here (here : shorts)
                                nextState = seq nextSaved (seq nextShorts (PlaceState nextSaved finalLabels nextShorts moreSites))
                             in seq nextState (placeBranches ctx nextState rest)
                          else
                            let nextState = PlaceState saved finalLabels shorts moreSites
                             in seq nextState (placeBranches ctx nextState rest)
       in case i of
            XJmp tag -> local 5 tag
            XJcc _ tag -> local 6 tag
            _ -> placeBranches ctx state rest

-- A forward branch's own shrink moves both its end and its target.
-- For a backward branch only its end moves. Further intervening shrinks
-- can only reduce either distance, so test once against the wide layout.
positionBranches :: [X64Inst] -> Either String Positioned
positionBranches code = case layoutWide True 0 IM.empty code of
  Left err -> Left err
  Right (WideLayout size labels count sites) ->
    if count == 0
      then Right (Positioned size labels code [] Nothing)
      else
        let forwardSites = L.reverse sites
         in seq forwardSites (placeBranches (PlaceCtx size labels code) (PlaceState 0 labels [] forwardSites) code)

encodeFunction :: Code -> [X64Inst] -> Either String Code
encodeFunction code instructions = case position instructions of
  Left err -> Left err
  Right ready -> encodePositioned code ready

pushChunk :: E.Encoded -> CodeChunks -> CodeChunks
pushChunk (E.Encoded len lo hi) prev =
  if len <= 6
    then CodeSmall len lo prev
    else CodeWide len lo hi prev

encodePositioned :: Code -> Positioned -> Either String Code
encodePositioned (Code start prior oldRefs) (Positioned size targets instructions offsets _) =
  if size == 0
    then Left "empty function"
    else
      if start < 0 || start > 2147483647 - size
        then Left "text section exceeds 2 GiB"
        else emit 0 prior oldRefs offsets instructions
  where
    emit pc chunks refs shorts remaining =
      seq
        chunks
        ( seq
            refs
            ( case remaining of
                [] -> case shorts of
                  [] -> if pc == size then Right (Code (start + pc) chunks refs) else Left "internal function size mismatch"
                  _ -> Left "unconsumed short branch"
                XLabel _ : rest -> emit pc chunks refs shorts rest
                i : rest ->
                  let short = case shorts of
                        [] -> False
                        at : _ -> at == pc
                      resolved = if short then resolveShort targets size pc i else resolve targets size pc i
                   in case resolved of
                        Left err -> Left ("at byte " ++ showInt pc ++ ": " ++ err)
                        Right enc ->
                          let actual = E.encodedLen enc
                              nextChunks = pushChunk enc chunks
                              nextPC = pc + actual
                              nextRefs = case i of
                                XCallSym name -> Fixup (start + pc + 1) name RelPC32 refs
                                XJmpSym name -> Fixup (start + pc + 1) name RelPC32 refs
                                XLeaSym _ name -> Fixup (start + pc + 3) name RipRel32 refs
                                XLoadGotSym _ name -> Fixup (start + pc + 3) name GotRel32 refs
                                _ -> refs
                              more = case shorts of
                                [] -> []
                                _ : later -> if short then later else shorts
                           in seq more (seq nextPC (emit nextPC nextChunks nextRefs more rest))
            )
        )

data EmitSmCtx = EmitSmCtx !Int !Int !(IntMap Int)

data EmitSmState = EmitSmState !Int !CodeChunks !Fixups [Int] [SM.CallSiteDesc] [SM.CallSiteRecord]

-- 3-argument tail-recursive encoder with strict 1:1 call-site stack-map pairing
-- (O(1) stack, Win64 musttail safe). Skips Win64 prologue ___chkstk_ms probes.
emitWithStackMap :: EmitSmCtx -> EmitSmState -> [X64Inst] -> Either String (Code, [SM.CallSiteRecord])
emitWithStackMap ctx@(EmitSmCtx start size targets) (EmitSmState pc chunks refs shorts sites revRecs) remaining =
  seq
    chunks
    ( seq
        refs
        ( seq
            revRecs
            ( case remaining of
                [] -> case shorts of
                  [] ->
                    if pc /= size
                      then Left "internal function size mismatch"
                      else
                        if L.not (L.null sites)
                          then Left "x86_64 stackmap overflow: unused call-site descriptors"
                          else Right (Code (start + pc) chunks refs, L.reverse revRecs)
                  _ -> Left "unconsumed short branch"
                XLabel _ : rest -> emitWithStackMap ctx (EmitSmState pc chunks refs shorts sites revRecs) rest
                i : rest ->
                  let short = case shorts of
                        [] -> False
                        at : _ -> at == pc
                      resolved = if short then resolveShort targets size pc i else resolve targets size pc i
                   in case resolved of
                        Left err -> Left ("at byte " ++ showInt pc ++ ": " ++ err)
                        Right enc ->
                          let actual = E.encodedLen enc
                              nextChunks = pushChunk enc chunks
                              nextPC = pc + actual
                              nextRefs = case i of
                                XCallSym name -> Fixup (start + pc + 1) name RelPC32 refs
                                XJmpSym name -> Fixup (start + pc + 1) name RelPC32 refs
                                XLeaSym _ name -> Fixup (start + pc + 3) name RipRel32 refs
                                XLoadGotSym _ name -> Fixup (start + pc + 3) name GotRel32 refs
                                _ -> refs
                              moreShorts = case shorts of
                                [] -> []
                                _ : later -> if short then later else shorts
                              isGcCall = case i of
                                XCallSym name -> L.not (eqString name "___chkstk_ms")
                                XCallReg _ -> True
                                _ -> False
                           in if isGcCall
                                then case sites of
                                  [] -> Left "x86_64 stackmap underflow: more call instructions than call-site descriptors"
                                  desc : moreSites ->
                                    let siteRec = SM.CallSiteRecord nextPC desc
                                        nextRecs = seq siteRec (siteRec : revRecs)
                                        nextState = seq moreShorts (seq nextPC (seq nextRecs (EmitSmState nextPC nextChunks nextRefs moreShorts moreSites nextRecs)))
                                     in seq nextState (emitWithStackMap ctx nextState rest)
                                else
                                  let nextState = seq moreShorts (seq nextPC (EmitSmState nextPC nextChunks nextRefs moreShorts sites revRecs))
                                   in seq nextState (emitWithStackMap ctx nextState rest)
            )
        )
    )

encodePositionedWithStackMap :: String -> Code -> Positioned -> Either String (Code, Maybe SM.FunctionStackMap)
encodePositionedWithStackMap fnName code@(Code start prior oldRefs) ready@(Positioned size targets instructions offsets maybePlan) =
  case maybePlan of
    Nothing -> case encodePositioned code ready of
      Left err -> Left err
      Right nextCode -> Right (nextCode, Nothing)
    Just (SM.FunctionStackMapPlan isDef hasFP isArm64 frameBytes savedMask sites) ->
      if size == 0
        then Left "empty function"
        else
          if start < 0 || start > 2147483647 - size
            then Left "text section exceeds 2 GiB"
            else case emitWithStackMap (EmitSmCtx start size targets) (EmitSmState 0 prior oldRefs offsets sites []) instructions of
              Left err -> Left err
              Right (nextCode, records) ->
                if L.null records
                  then Right (nextCode, Nothing)
                  else Right (nextCode, Just (SM.FunctionStackMap fnName size isDef hasFP isArm64 frameBytes savedMask records))

-- Materialize the accumulated reverse chunks into forward byte order.
-- Tail-recursive and strict to stay safe on an 8 MiB native stack.
codeToBytes :: Code -> [Int]
codeToBytes (Code _ chunks _) = walk chunks []
  where
    unpackBytes len lo hi acc =
      let loop i out =
            if i < 0
              then out
              else
                let b =
                      if i < 6
                        then andInt (unsignedShiftRInt lo (i * 8)) 255
                        else andInt (unsignedShiftRInt hi ((i - 6) * 8)) 255
                 in seq b (loop (i - 1) (b : out))
       in loop (len - 1) acc
    walk cs acc = case cs of
      CodeEnd -> acc
      CodeSmall len lo rest -> walk rest (unpackBytes len lo 0 acc)
      CodeWide len lo hi rest -> walk rest (unpackBytes len lo hi acc)

-- Unrolled 3-argument tail-recursive DirectIO chunk writer (O(1) stack,
-- zero per-byte loop calls, full byte overwrite).
writeCodeChunks :: ByteArray -> Int -> CodeChunks -> IO ()
writeCodeChunks buf cursor cs = case cs of
  CodeEnd -> ioReturn ()
  CodeSmall len lo rest ->
    let pos = cursor - len
     in case len of
          1 -> do
            writeByteArray buf pos (andInt lo 255)
            writeCodeChunks buf pos rest
          2 -> do
            writeByteArray buf pos (andInt lo 255)
            writeByteArray buf (pos + 1) (andInt (unsignedShiftRInt lo 8) 255)
            writeCodeChunks buf pos rest
          3 -> do
            writeByteArray buf pos (andInt lo 255)
            writeByteArray buf (pos + 1) (andInt (unsignedShiftRInt lo 8) 255)
            writeByteArray buf (pos + 2) (andInt (unsignedShiftRInt lo 16) 255)
            writeCodeChunks buf pos rest
          4 -> do
            writeByteArray buf pos (andInt lo 255)
            writeByteArray buf (pos + 1) (andInt (unsignedShiftRInt lo 8) 255)
            writeByteArray buf (pos + 2) (andInt (unsignedShiftRInt lo 16) 255)
            writeByteArray buf (pos + 3) (andInt (unsignedShiftRInt lo 24) 255)
            writeCodeChunks buf pos rest
          5 -> do
            writeByteArray buf pos (andInt lo 255)
            writeByteArray buf (pos + 1) (andInt (unsignedShiftRInt lo 8) 255)
            writeByteArray buf (pos + 2) (andInt (unsignedShiftRInt lo 16) 255)
            writeByteArray buf (pos + 3) (andInt (unsignedShiftRInt lo 24) 255)
            writeByteArray buf (pos + 4) (andInt (unsignedShiftRInt lo 32) 255)
            writeCodeChunks buf pos rest
          6 -> do
            writeByteArray buf pos (andInt lo 255)
            writeByteArray buf (pos + 1) (andInt (unsignedShiftRInt lo 8) 255)
            writeByteArray buf (pos + 2) (andInt (unsignedShiftRInt lo 16) 255)
            writeByteArray buf (pos + 3) (andInt (unsignedShiftRInt lo 24) 255)
            writeByteArray buf (pos + 4) (andInt (unsignedShiftRInt lo 32) 255)
            writeByteArray buf (pos + 5) (andInt (unsignedShiftRInt lo 40) 255)
            writeCodeChunks buf pos rest
          _ -> writeCodeChunks buf pos rest
  CodeWide len lo hi rest ->
    let pos = cursor - len
     in do
          writeByteArray buf pos (andInt lo 255)
          writeByteArray buf (pos + 1) (andInt (unsignedShiftRInt lo 8) 255)
          writeByteArray buf (pos + 2) (andInt (unsignedShiftRInt lo 16) 255)
          writeByteArray buf (pos + 3) (andInt (unsignedShiftRInt lo 24) 255)
          writeByteArray buf (pos + 4) (andInt (unsignedShiftRInt lo 32) 255)
          writeByteArray buf (pos + 5) (andInt (unsignedShiftRInt lo 40) 255)
          case len of
            7 -> do
              writeByteArray buf (pos + 6) (andInt hi 255)
              writeCodeChunks buf pos rest
            8 -> do
              writeByteArray buf (pos + 6) (andInt hi 255)
              writeByteArray buf (pos + 7) (andInt (unsignedShiftRInt hi 8) 255)
              writeCodeChunks buf pos rest
            9 -> do
              writeByteArray buf (pos + 6) (andInt hi 255)
              writeByteArray buf (pos + 7) (andInt (unsignedShiftRInt hi 8) 255)
              writeByteArray buf (pos + 8) (andInt (unsignedShiftRInt hi 16) 255)
              writeCodeChunks buf pos rest
            10 -> do
              writeByteArray buf (pos + 6) (andInt hi 255)
              writeByteArray buf (pos + 7) (andInt (unsignedShiftRInt hi 8) 255)
              writeByteArray buf (pos + 8) (andInt (unsignedShiftRInt hi 16) 255)
              writeByteArray buf (pos + 9) (andInt (unsignedShiftRInt hi 24) 255)
              writeCodeChunks buf pos rest
            11 -> do
              writeByteArray buf (pos + 6) (andInt hi 255)
              writeByteArray buf (pos + 7) (andInt (unsignedShiftRInt hi 8) 255)
              writeByteArray buf (pos + 8) (andInt (unsignedShiftRInt hi 16) 255)
              writeByteArray buf (pos + 9) (andInt (unsignedShiftRInt hi 24) 255)
              writeByteArray buf (pos + 10) (andInt (unsignedShiftRInt hi 32) 255)
              writeCodeChunks buf pos rest
            12 -> do
              writeByteArray buf (pos + 6) (andInt hi 255)
              writeByteArray buf (pos + 7) (andInt (unsignedShiftRInt hi 8) 255)
              writeByteArray buf (pos + 8) (andInt (unsignedShiftRInt hi 16) 255)
              writeByteArray buf (pos + 9) (andInt (unsignedShiftRInt hi 24) 255)
              writeByteArray buf (pos + 10) (andInt (unsignedShiftRInt hi 32) 255)
              writeByteArray buf (pos + 11) (andInt (unsignedShiftRInt hi 40) 255)
              writeCodeChunks buf pos rest
            _ -> writeCodeChunks buf pos rest

-- Write accumulated code directly into a ByteArray starting at baseOffset.
writeCodeToByteArray :: ByteArray -> Int -> Code -> IO ()
writeCodeToByteArray buf baseOffset (Code total chunks _) = writeCodeChunks buf (baseOffset + total) chunks
