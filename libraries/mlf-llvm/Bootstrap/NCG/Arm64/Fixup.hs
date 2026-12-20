-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.NCG.Arm64.Fixup
  ( Relocation (..), Fixups (..), CodeWords (..), Code (..), emptyCode,
    layout, relative, resolve, encodeFunction,
    Positioned, position, codeSize, labelTable, stream, encodePositioned
  ) where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.NCG.Arm64.Encode as E
import Bootstrap.NCG.Arm64.Physical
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
       in if IM.size next == IM.size labels then Left ("duplicate label " ++ showInt tag)
          else layout pc next rest
    _ ->
      let nextPC = pc + instSize i
       in if nextPC > 2147483647 then Left "text section exceeds 2 GiB"
          else layout nextPC labels rest

relative :: IntMap Int -> Int -> Int -> Int -> Either String Int
relative labels end pc tag = case IM.lookup tag labels of
  Nothing -> Left ("undefined label " ++ showInt tag)
  Just target -> if target >= end then Left ("branch past function at label " ++ showInt tag)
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
data Positioned = Positioned !Int !(IntMap Int) [A64Inst]

codeSize :: Positioned -> Int
codeSize (Positioned size _ _) = size

labelTable :: Positioned -> IntMap Int
labelTable (Positioned _ labels _) = labels

stream :: Positioned -> [A64Inst]
stream (Positioned _ _ code) = code

position :: [A64Inst] -> Either String Positioned
position code = case layout 0 IM.empty code of
  Left err -> Left err
  Right (size, labels) -> Right (Positioned size labels code)

encodeFunction :: Code -> [A64Inst] -> Either String Code
encodeFunction code instructions = case position instructions of
  Left err -> Left err
  Right ready -> encodePositioned code ready

encodePositioned :: Code -> Positioned -> Either String Code
encodePositioned (Code start prior oldRefs) (Positioned size targets instructions) =
  if size == 0 then Left "empty function"
  else if start < 0 || start > 2147483647 - size then Left "text section exceeds 2 GiB"
  else emit targets size 0 prior (0 - 1) oldRefs instructions
  where
    -- A pending word is always an unsigned 32-bit integer, with -1
    -- denoting an empty pair.
    -- Bound pending constructor evaluations on long basic blocks. Check
    -- both words at each 4 KiB boundary because AAddress advances by 8.
    emit labels end pc words pending refs remaining =
      seq (if andInt pc 0xff8 == 0 then seq refs words else CodeEnd) (case remaining of
        [] -> Right (Code (start + pc) (if pending < 0 then words else CodeWord pending words) refs)
        ALabel _ : rest -> emit labels end pc words pending refs rest
        i : rest -> case resolve labels end pc i of
          Left err -> Left ("at byte " ++ showInt pc ++ ": " ++ err)
          Right word ->
            let next rs = if pending < 0 then emit labels end (pc + 4) words word rs rest
                          else emit labels end (pc + 4) (CodePair word pending words) (0 - 1) rs rest
             in seq word (case i of
                  ABL name -> next (Fixup (start + pc) name Call26 refs)
                  ABTail name -> next (Fixup (start + pc) name Jump26 refs)
                  AAddress d name ->
                    let reg = E.index d
                        load = 0xf9400000 + 33 * reg
                        newRefs = Fixup (start + pc) name (PagePair reg) refs
                     in if pending < 0
                          then emit labels end (pc + 8) (CodePair load word words) (0 - 1) newRefs rest
                          else emit labels end (pc + 8) (CodePair word pending words) load newRefs rest
                  _ -> next refs))
