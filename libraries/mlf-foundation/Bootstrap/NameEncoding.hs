-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NameEncoding where

import Bootstrap.Types
import MLF.Primitive

-- Versioned, injective identifier components. The result has only ASCII
-- letters/digits; underscore separates whole components. z introduces a
-- lowercase scalar hex escape terminated by z; a literal z is doubled.
escapedZ :: String
escapedZ = "zz"

escapedColon :: String
escapedColon = "z3az"

escapedMarker :: String
escapedMarker = "z"

compactNameCode :: Int -> Bool
compactNameCode code =
  if code >= 97
    then code < 122
    else
      if code >= 65
        then code <= 90
        else
          if code >= 48
            then code <= 57
            else False

compactNameHex :: Int -> String
compactNameHex code =
  if code < 16
    then
      stringFromCode
        (if code < 10 then 48 + code else 87 + code)
    else compactNameHex (unsignedShiftRInt code 4) ++ compactNameHex (andInt code 15)

compactNameChunks :: String -> Int -> Int -> Int -> Int -> [String]
compactNameChunks text limit start chunkEnd position =
  if position == chunkEnd
    then
      if position == limit
        then
          if start == 0 || position == start
            then []
            else [stringSlice text start (position - start)]
        -- Produce a list cell after a bounded ASCII run. Native O0 evaluation
        -- need not tail-call the scan; never traverse an arbitrary name before
        -- giving the consuming concat loop its next finite fragment.
        else
          let candidate = position + 256
              nextEnd = if candidate < limit then candidate else limit
           in stringSlice text start (position - start) : compactNameChunks text limit position nextEnd position
    else
      let code = stringCodeAt text position
       in if ( if code >= 97
                 then code < 122
                 else
                   if code >= 65
                     then code <= 90
                     else
                       if code >= 48
                         then code <= 57
                         else False
             )
            then compactNameChunks text limit start chunkEnd (position + 1)
            else
              let escaped =
                    if code == 122
                      then escapedZ
                      else
                        if code == 58
                          then escapedColon
                          else concatStringList [escapedMarker, compactNameHex code, escapedMarker]
                  nextStart = position + 1
                  candidate = nextStart + 256
                  nextEnd = if candidate < limit then candidate else limit
                  rest = compactNameChunks text limit nextStart nextEnd nextStart
               in if position == start
                    then escaped : rest
                    else stringSlice text start (position - start) : escaped : rest

compactName :: String -> String
compactName text =
  let limit = stringLength text
      chunkEnd = if 256 < limit then 256 else limit
   in case compactNameChunks text limit 0 chunkEnd 0 of
        [] -> text
        chunks -> concatStringList chunks

compactHexDigit :: Int -> Maybe Int
compactHexDigit code =
  if code >= 48 && code <= 57
    then Just (code - 48)
    else
      if code >= 97 && code <= 102
        then Just (code - 87)
        else Nothing

reverseStrings :: [String] -> [String] -> [String]
reverseStrings xs acc = case xs of
  [] -> acc
  x : rest -> reverseStrings rest (x : acc)

decodeCompactHex :: String -> Int -> Int -> Int -> Int -> Maybe (Int, Int)
decodeCompactHex text limit index digits acc =
  if index >= limit
    then Nothing
    else
      let code = stringCodeAt text index
       in if code == 122
            then
              if digits
                == 0
                || acc
                > 1114111
                || (acc >= 55296 && acc <= 57343)
                || compactNameCode acc
                || acc
                == 122
                then Nothing
                else Just (acc, index + 1)
            else case compactHexDigit code of
              Nothing -> Nothing
              Just d ->
                if (digits > 0 && acc == 0) || digits >= 6
                  then Nothing
                  else
                    let nextIndex = index + 1
                        nextDigits = digits + 1
                        nextAcc = acc * 16 + d
                     in seq
                          nextIndex
                          ( seq
                              nextDigits
                              ( seq
                                  nextAcc
                                  (decodeCompactHex text limit nextIndex nextDigits nextAcc)
                              )
                          )

decodeCompactChunks :: String -> Int -> Int -> Int -> [String] -> Maybe [String]
decodeCompactChunks text limit start position revChunks =
  if position >= limit
    then
      Just
        ( if start == position
            then revChunks
            else stringSlice text start (position - start) : revChunks
        )
    else
      let code = stringCodeAt text position
       in if compactNameCode code
            then
              let nextPos = position + 1
               in seq nextPos (decodeCompactChunks text limit start nextPos revChunks)
            else
              if code == 122
                then
                  if position + 1 >= limit
                    then Nothing
                    else
                      if stringCodeAt text (position + 1) == 122
                        then
                          let nextPos = position + 2
                              nextChunks =
                                if position == start
                                  then "z" : revChunks
                                  else "z" : stringSlice text start (position - start) : revChunks
                           in seq
                                nextPos
                                ( seq
                                    nextChunks
                                    (decodeCompactChunks text limit nextPos nextPos nextChunks)
                                )
                        else case decodeCompactHex text limit (position + 1) 0 0 of
                          Nothing -> Nothing
                          Just (scalar, next) ->
                            let piece = stringFromCode scalar
                                nextChunks =
                                  if position == start
                                    then piece : revChunks
                                    else piece : stringSlice text start (position - start) : revChunks
                             in seq nextChunks (decodeCompactChunks text limit next next nextChunks)
                else Nothing

decodeCompactName :: String -> Maybe String
decodeCompactName text =
  case decodeCompactChunks text (stringLength text) 0 0 [] of
    Nothing -> Nothing
    Just [] -> Just ""
    Just [only] -> Just only
    Just revChunks -> Just (concatStringList (reverseStrings revChunks []))
