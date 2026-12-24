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
    encodePositioned,
    codeToBytes,
    writeCodeToByteArray,
  )
where

import qualified Bootstrap.IntMap as IM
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
data WideLayout = WideLayout Int (IntMap Int) !Int [Int]

-- During branch selection, attach the number of preceding local branches
-- to each label PC. A PC occupies 31 bits, and every local branch takes
-- at least five bytes in this layout. The pair fits in 60 bits.
layoutWide :: Bool -> Int -> IntMap Int -> [X64Inst] -> Either String WideLayout
layoutWide track start initial instructions =
  let scan pc labels count sites remaining = case remaining of
        [] -> Right (WideLayout pc labels count sites)
        XLabel tag : rest ->
          let next =
                if track
                  then let entry = orInt pc (shiftLInt count 31) in seq entry (IM.insert tag entry labels)
                  else IM.insert tag pc labels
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

-- The stream remains symbolic for stack verification. The last field
-- records the final PCs of the local branches to emit in two bytes.
data Positioned = Positioned !Int !(IntMap Int) [X64Inst] [Int]

codeSize :: Positioned -> Int
codeSize (Positioned size _ _ _) = size

labelTable :: Positioned -> IntMap Int
labelTable (Positioned _ labels _ _) = labels

stream :: Positioned -> [X64Inst]
stream (Positioned _ _ code _) = code

position :: [X64Inst] -> Either String Positioned
position code = case layout 0 IM.empty code of
  Left err -> Left err
  Right (size, labels) -> Right (Positioned size labels code [])

-- A forward branch's own shrink moves both its end and its target.
-- For a backward branch only its end moves. Further intervening shrinks
-- can only reduce either distance, so test once against the wide layout.
positionBranches :: [X64Inst] -> Either String Positioned
positionBranches code = case layoutWide True 0 IM.empty code of
  Left err -> Left err
  Right (WideLayout size labels count sites) ->
    if count == 0
      then Right (Positioned size labels code [])
      else runST (stBind (newSTArray (count + 1) 0) (\offsets -> seed size labels offsets count sites))
  where
    -- Slot i starts with the wide PC of branch i. Scan targets in source
    -- order for diagnostics, replacing each PC with the bytes removed
    -- through that branch. Slot zero remains zero for leading labels.
    seed size labels offsets index sites = case sites of
      [] -> place size labels offsets 1 0 [] code
      pc : more -> stBind (writeSTArray offsets index pc) (\_ -> seed size labels offsets (index - 1) more)
    place size labels offsets index saved shorts instructions =
      seq
        shorts
        ( case instructions of
            [] ->
              stBind
                (freezeSTArray offsets)
                ( \at ->
                    -- IntMap values are lazy. Force each corrected PC before
                    -- storing it so the labels do not retain the offset array.
                    let relocate entry =
                          let pc = andInt entry 2147483647 - at (unsignedShiftRInt entry 31)
                           in seq pc (Just pc)
                        table = IM.mapMaybe relocate labels
                     in seq table (stReturn (Right (Positioned (size - saved) table code (L.reverse shorts))))
                )
            i : rest ->
              let advance total next =
                    seq total (stBind (writeSTArray offsets index total) (\_ -> place size labels offsets (index + 1) total next rest))
                  local width tag = case IM.lookup tag labels of
                    Nothing -> stReturn (Left ("unbound machine label " ++ showInt tag))
                    Just entry ->
                      let target = andInt entry 2147483647
                       in if target >= size
                            then stReturn (Left "branch beyond function")
                            else
                              stBind
                                (readSTArray offsets index)
                                ( \old ->
                                    let delta = if target > old then target - (old + width) else target - (old + 2)
                                     in if fitsImm8 delta
                                          then let here = old - saved in seq here (advance (saved + width - 2) (here : shorts))
                                          else advance saved shorts
                                )
               in case i of
                    XJmp tag -> local 5 tag
                    XJcc _ tag -> local 6 tag
                    _ -> place size labels offsets index saved shorts rest
        )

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
encodePositioned (Code start prior oldRefs) (Positioned size targets instructions offsets) =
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
                  let short = case shorts of { [] -> False; at : _ -> at == pc }; resolved = if short then resolveShort targets size pc i else resolve targets size pc i
                   in case resolved of
                        Left err -> Left ("at byte " ++ showInt pc ++ ": " ++ err)
                        Right enc ->
                          let expected = if short then 2 else instSize i
                              actual = E.encodedLen enc
                              nextChunks = pushChunk enc chunks
                              nextPC = pc + actual
                              nextRefs = case i of
                                XCallSym name -> Fixup (start + pc + 1) name RelPC32 refs
                                XJmpSym name -> Fixup (start + pc + 1) name RelPC32 refs
                                XLeaSym _ name -> Fixup (start + pc + 3) name RipRel32 refs
                                XLoadGotSym _ name -> Fixup (start + pc + 3) name GotRel32 refs
                                _ -> refs
                           in if actual /= expected
                                then Left ("at byte " ++ showInt pc ++ ": internal size mismatch")
                                else
                                  let more = case shorts of
                                        [] -> []
                                        _ : later -> if short then later else shorts
                                   in seq more (seq nextPC (emit nextPC nextChunks nextRefs more rest))
            )
        )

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

-- Write accumulated code directly into a ByteArray starting at baseOffset.
writeCodeToByteArray :: ByteArray -> Int -> Code -> IO ()
writeCodeToByteArray buf baseOffset (Code total chunks _) = walk (baseOffset + total) chunks
  where
    writeRange start len lo hi =
      let loop i =
            if i == len
              then ioReturn ()
              else
                let b =
                      if i < 6
                        then andInt (unsignedShiftRInt lo (i * 8)) 255
                        else andInt (unsignedShiftRInt hi ((i - 6) * 8)) 255
                 in ioBind (writeByteArray buf (start + i) b) (\_ -> loop (i + 1))
       in loop 0
    walk cursor cs = case cs of
      CodeEnd -> ioReturn ()
      CodeSmall len lo rest ->
        let pos = cursor - len
         in ioBind (writeRange pos len lo 0) (\_ -> walk pos rest)
      CodeWide len lo hi rest ->
        let pos = cursor - len
         in ioBind (writeRange pos len lo hi) (\_ -> walk pos rest)
