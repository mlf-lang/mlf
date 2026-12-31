{-# LANGUAGE CPP, NoImplicitPrelude, OverloadedStrings #-}
-- Private replacement only for the two manager entry links.
module MLF.BuiltinPreludeData (builtin, objectImage) where

import Bootstrap.Types
import MLF.Primitive
import qualified Bootstrap.BuiltinPreludeContext as Context

builtin :: Context.RawPrelude
builtin = case Context.prepareFresh "manager-entry" of
  Left err -> panic err
#ifdef STALE_COUNT
  Right (Context.RawPrelude ident n a b c d e f g h i j) ->
    Context.RawPrelude ident (n + 1) a b c d e f g h i j
#else
  Right raw -> raw
#endif

objectImage :: String
#ifdef STALE_COUNT
objectImage = panic "stale builtin object was evaluated"
#else
objectImage = ""
#endif
