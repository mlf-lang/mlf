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
layout pc labels instructions = case instructions of
  [] -> Right (pc, labels)
  i : rest -> case i of
    XLabel tag ->
      let next = IM.insert tag pc labels
       in if IM.size next == IM.size labels
            then Left ("duplicate label " ++ showInt tag)
            else seq next (layout pc next rest)
    _ ->
      let nextPC = pc + instSize i
       in if nextPC > 2147483647
            then Left "text section exceeds 2 GiB"
            else seq nextPC (layout nextPC labels rest)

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

data Positioned = Positioned !Int !(IntMap Int) [X64Inst]

codeSize :: Positioned -> Int
codeSize (Positioned size _ _) = size

labelTable :: Positioned -> IntMap Int
labelTable (Positioned _ labels _) = labels

stream :: Positioned -> [X64Inst]
stream (Positioned _ _ code) = code

position :: [X64Inst] -> Either String Positioned
position code = case layout 0 IM.empty code of
  Left err -> Left err
  Right (size, labels) -> Right (Positioned size labels code)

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
encodePositioned (Code start prior oldRefs) (Positioned size targets instructions) =
  if size == 0
    then Left "empty function"
    else
      if start < 0 || start > 2147483647 - size
        then Left "text section exceeds 2 GiB"
        else emit targets size 0 prior oldRefs instructions
  where
    emit labels end pc chunks refs remaining =
      seq
        chunks
        ( seq
            refs
            ( case remaining of
                [] -> Right (Code (start + pc) chunks refs)
                XLabel _ : rest -> emit labels end pc chunks refs rest
                i : rest -> case resolve labels end pc i of
                  Left err -> Left ("at byte " ++ showInt pc ++ ": " ++ err)
                  Right enc ->
                    let expected = instSize i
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
                          else seq nextPC (emit labels end nextPC nextChunks nextRefs rest)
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
