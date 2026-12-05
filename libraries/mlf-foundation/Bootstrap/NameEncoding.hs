-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.NameEncoding where {
  import MLF.Primitive;
  import Bootstrap.Types;
  -- Versioned, injective identifier components. The result has only ASCII
  -- letters/digits; underscore separates whole components. z introduces a
  -- lowercase scalar hex escape terminated by z; a literal z is doubled.
  escapedZ :: String;
  escapedZ = "zz";
  escapedColon :: String;
  escapedColon = "z3az";
  escapedMarker :: String;
  escapedMarker = "z";
  compactNameCode :: Int -> Bool;
  compactNameCode code =
    if code >= 97 then code < 122
    else if code >= 65 then code <= 90
    else if code >= 48 then code <= 57
    else False;
  compactNameHex :: Int -> String;
  compactNameHex code = if code < 16 then stringFromCode
    (if code < 10 then 48 + code else 87 + code)
    else compactNameHex (unsignedShiftRInt code 4) ++ compactNameHex (andInt code 15);
  compactNameChunks :: String -> Int -> Int -> Int -> Int -> [] String;
  compactNameChunks text limit start chunkEnd position =
    if position == chunkEnd then
      if position == limit then
        if start == 0 || position == start then []
        else [stringSlice text start (position - start)]
      -- Produce a list cell after a bounded ASCII run. Native O0 evaluation
      -- need not tail-call the scan; never traverse an arbitrary name before
      -- giving the consuming concat loop its next finite fragment.
      else let {
        candidate = position + 256;
        nextEnd = if candidate < limit then candidate else limit
      } in (:) (stringSlice text start (position - start))
        (compactNameChunks text limit position nextEnd position)
    else let { code = stringCodeAt text position } in
      if (if code >= 97 then code < 122
          else if code >= 65 then code <= 90
          else if code >= 48 then code <= 57
          else False)
      then compactNameChunks text limit start chunkEnd (position + 1)
      else let {
        escaped = if code == 122 then escapedZ else if code == 58 then escapedColon
          else concatStringList [escapedMarker, compactNameHex code, escapedMarker];
        nextStart = position + 1;
        candidate = nextStart + 256;
        nextEnd = if candidate < limit then candidate else limit;
        rest = compactNameChunks text limit nextStart nextEnd nextStart
      } in if position == start then (:) escaped rest
        else (:) (stringSlice text start (position - start)) ((:) escaped rest);
  compactName :: String -> String;
  compactName text = let {
    limit = stringLength text;
    chunkEnd = if 256 < limit then 256 else limit
  } in case compactNameChunks text limit 0 chunkEnd 0 of {
    [] -> text;
    chunks -> concatStringList chunks
  };
}
