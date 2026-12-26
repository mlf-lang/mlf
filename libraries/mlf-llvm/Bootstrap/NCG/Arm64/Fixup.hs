{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.Fixup
  ( Relocation (..),
    Fixups (..),
    CodeWords (..),
    Code (..),
    emptyCode,
    layout,
    relative,
    resolve,
    encodeFunction,
    Positioned,
    position,
    codeSize,
    labelTable,
    stream,
    stackMapPlan,
    withStackMapPlan,
    encodePositioned,
    encodePositionedWithStackMap,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.NCG.Arm64.Encode as E
import Bootstrap.NCG.Arm64.Physical
import qualified Bootstrap.NCG.StackMap as SM
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- AAddress owns two consecutive instruction words and two relocations.
-- Preserve the pair until the writer has resolved the destination once.
data Relocation = Call26 | Jump26 | PagePair !Int | Absolute64

-- Keep one strict node per reference so that adding a symbol does not
-- retain a list cell and a suspended record for each use.
data Fixups = NoFixups | Fixup !Int !String !Relocation !Fixups

-- Words and fixups accumulate in reverse, with section-relative offsets.
-- No label table or instruction needs to outlive its function.
-- Two adjacent words fit in one three-field heap node. Keep them as
-- separate small integers to avoid boxing arbitrary 64-bit bit patterns.
data CodeWords = CodeEnd | CodeWord !Int !CodeWords | CodePair !Int !Int !CodeWords

data Code = Code !Int !CodeWords !Fixups

emptyCode :: Code
emptyCode = Code 0 CodeEnd NoFixups

layout :: Int -> IntMap Int -> [A64Inst] -> Either String (Int, IntMap Int)
layout pc labels instructions = case instructions of
  [] -> Right (pc, labels)
  i : rest -> case i of
    ALabel tag ->
      let next = IM.insert tag pc labels
       in if IM.size next == IM.size labels
            then Left ("duplicate label " ++ showInt tag)
            else layout pc next rest
    _ ->
      let nextPC = pc + instSize i
       in if nextPC > 2147483647
            then Left "text section exceeds 2 GiB"
            else layout nextPC labels rest

relative :: IntMap Int -> Int -> Int -> Int -> Either String Int
relative labels end pc tag = case IM.lookup tag labels of
  Nothing -> Left ("undefined label " ++ showInt tag)
  Just target ->
    if target >= end
      then Left ("branch past function at label " ++ showInt tag)
      else Right (target - pc)

resolve :: IntMap Int -> Int -> Int -> A64Inst -> Either String Int
resolve labels end pc i =
  let local tag = case relative labels end pc tag of
        Left err -> Left err
        Right delta -> E.encode i delta
   in case i of
        AB tag -> local tag
        ACond _ tag -> local tag
        ACBZ _ tag -> local tag
        ACBNZ _ tag -> local tag
        ATBZ _ _ tag -> local tag
        ATBNZ _ _ tag -> local tag
        _ -> E.encode i 0

-- A layout always travels with its own stream. Its constructor stays
-- private so the encoder cannot be handed offsets for different code.
-- Local labels are relative to the function; fixups remain relative
-- to the text section regardless of the final function placement.
-- The optional fourth field carries unresolved per-call-site stack-map
-- metadata paired 1:1 with emitted ABL/ABLR instructions.
data Positioned = Positioned !Int !(IntMap Int) [A64Inst] !(Maybe SM.FunctionStackMapPlan)

codeSize :: Positioned -> Int
codeSize (Positioned size _ _ _) = size

labelTable :: Positioned -> IntMap Int
labelTable (Positioned _ labels _ _) = labels

stream :: Positioned -> [A64Inst]
stream (Positioned _ _ code _) = code

stackMapPlan :: Positioned -> Maybe SM.FunctionStackMapPlan
stackMapPlan (Positioned _ _ _ plan) = plan

withStackMapPlan :: SM.FunctionStackMapPlan -> Positioned -> Positioned
withStackMapPlan plan (Positioned size labels code _) =
  Positioned size labels code (Just plan)

position :: [A64Inst] -> Either String Positioned
position code = case layout 0 IM.empty code of
  Left err -> Left err
  Right (size, labels) -> Right (Positioned size labels code Nothing)

encodeFunction :: Code -> [A64Inst] -> Either String Code
encodeFunction code instructions = case position instructions of
  Left err -> Left err
  Right ready -> encodePositioned code ready

encodePositioned :: Code -> Positioned -> Either String Code
encodePositioned (Code start prior oldRefs) (Positioned size targets instructions _) =
  if size == 0
    then Left "empty function"
    else
      if start < 0 || start > 2147483647 - size
        then Left "text section exceeds 2 GiB"
        else emit targets size 0 prior (0 - 1) oldRefs instructions
  where
    -- A pending word is always an unsigned 32-bit integer, with -1
    -- denoting an empty pair.
    -- Bound pending constructor evaluations on long basic blocks. Check
    -- both words at each 4 KiB boundary because AAddress advances by 8.
    emit labels end pc words pending refs remaining =
      seq
        (if andInt pc 0xff8 == 0 then seq refs words else CodeEnd)
        ( case remaining of
            [] -> Right (Code (start + pc) (if pending < 0 then words else CodeWord pending words) refs)
            ALabel _ : rest -> emit labels end pc words pending refs rest
            i : rest -> case resolve labels end pc i of
              Left err -> Left ("at byte " ++ showInt pc ++ ": " ++ err)
              Right word ->
                let next rs =
                      if pending < 0
                        then emit labels end (pc + 4) words word rs rest
                        else emit labels end (pc + 4) (CodePair word pending words) (0 - 1) rs rest
                 in seq
                      word
                      ( case i of
                          ABL name -> next (Fixup (start + pc) name Call26 refs)
                          ABTail name -> next (Fixup (start + pc) name Jump26 refs)
                          AAddress d name ->
                            let reg = E.index d
                                load = 0xf9400000 + 33 * reg
                                newRefs = Fixup (start + pc) name (PagePair reg) refs
                             in if pending < 0
                                  then emit labels end (pc + 8) (CodePair load word words) (0 - 1) newRefs rest
                                  else emit labels end (pc + 8) (CodePair word pending words) load newRefs rest
                          _ -> next refs
                      )
        )

data ArmSmCtx = ArmSmCtx !Int !Int !(IntMap Int)

data ArmSmState = ArmSmState !Int !CodeWords !Int !Fixups [SM.CallSiteDesc] [SM.CallSiteRecord]

-- 3-argument tail-recursive Arm64 encoder with strict 1:1 ABL/ABLR stack-map pairing.
emitArmWithStackMap :: ArmSmCtx -> ArmSmState -> [A64Inst] -> Either String (Code, [SM.CallSiteRecord])
emitArmWithStackMap ctx@(ArmSmCtx start end labels) (ArmSmState pc words pending refs sites revRecs) remaining =
  seq
    (if andInt pc 0xff8 == 0 then seq refs (seq revRecs words) else CodeEnd)
    ( case remaining of
        [] ->
          if L.not (L.null sites)
            then Left "arm64 stackmap overflow: unused call-site descriptors"
            else Right (Code (start + pc) (if pending < 0 then words else CodeWord pending words) refs, L.reverse revRecs)
        ALabel _ : rest -> emitArmWithStackMap ctx (ArmSmState pc words pending refs sites revRecs) rest
        i : rest -> case resolve labels end pc i of
          Left err -> Left ("at byte " ++ showInt pc ++ ": " ++ err)
          Right word ->
            let step nextRefs nextSites nextRecs =
                  let nextState =
                        if pending < 0
                          then ArmSmState (pc + 4) words word nextRefs nextSites nextRecs
                          else ArmSmState (pc + 4) (CodePair word pending words) (0 - 1) nextRefs nextSites nextRecs
                   in seq nextState (emitArmWithStackMap ctx nextState rest)
                stepCall nextRefs = case sites of
                  [] -> Left "arm64 stackmap underflow: more call instructions than call-site descriptors"
                  desc : moreSites ->
                    let siteRec = SM.CallSiteRecord (pc + 4) desc
                        nextRecs = seq siteRec (siteRec : revRecs)
                     in seq nextRecs (step nextRefs moreSites nextRecs)
             in seq
                  word
                  ( case i of
                      ABL name -> stepCall (Fixup (start + pc) name Call26 refs)
                      ABLR _ -> stepCall refs
                      ABTail name -> step (Fixup (start + pc) name Jump26 refs) sites revRecs
                      AAddress d name ->
                        let reg = E.index d
                            load = 0xf9400000 + 33 * reg
                            newRefs = Fixup (start + pc) name (PagePair reg) refs
                            nextState =
                              if pending < 0
                                then ArmSmState (pc + 8) (CodePair load word words) (0 - 1) newRefs sites revRecs
                                else ArmSmState (pc + 8) (CodePair word pending words) load newRefs sites revRecs
                         in seq nextState (emitArmWithStackMap ctx nextState rest)
                      _ -> step refs sites revRecs
                  )
    )

encodePositionedWithStackMap :: String -> Code -> Positioned -> Either String (Code, Maybe SM.FunctionStackMap)
encodePositionedWithStackMap fnName code@(Code start prior oldRefs) ready@(Positioned size targets instructions maybePlan) =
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
            else case emitArmWithStackMap (ArmSmCtx start size targets) (ArmSmState 0 prior (0 - 1) oldRefs sites []) instructions of
              Left err -> Left err
              Right (nextCode, records) ->
                if L.null records
                  then Right (nextCode, Nothing)
                  else Right (nextCode, Just (SM.FunctionStackMap fnName size isDef hasFP isArm64 frameBytes savedMask records))
