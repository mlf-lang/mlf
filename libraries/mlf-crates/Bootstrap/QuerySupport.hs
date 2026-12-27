-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.QuerySupport where

import qualified Bootstrap.Separate as Separate
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

key kind identity = Separate.pack [kind, identity]

validHash text = stringLength text == 64 && validHashFrom text 0

validHashFrom text index =
  if index == 64
    then True
    else
      let c = stringCodeAt text index
       in ((c >= 48 && c <= 57) || (c >= 97 && c <= 102)) && validHashFrom text (index + 1)

existingHash path = do
  exists <- fileExists path
  if exists then fileDigest path else ioReturn ""

-- Optional phase clocks are kept outside deterministic output/query hashes.
profile = do
  enabled <- getEnv "MLF_QUERY_PROFILE"
  if eqString enabled "1"
    then do counters <- newIntArray 6 0; ioReturn (Just counters)
    else ioReturn Nothing

clock settings = case settings of
  Nothing -> ioReturn 0
  Just _ -> do
    reply <- processSupervisor "MLF-PROCESS-1\0clock\0"
    if stringLength reply >= 4 && eqString (stringSlice reply 0 2) "0\0"
      then ioReturn (readInt (stringSlice reply 2 (stringLength reply - 3)))
      else panic "query profiling clock unavailable"

elapsed settings index start = case settings of
  Nothing -> ioReturn ()
  Just counters -> do
    finish <- clock settings
    previous <- readIntArray counters index
    writeIntArray counters index (previous + finish - start)

writeProfile path settings = case settings of
  Nothing -> ioReturn ()
  Just counters -> do
    values <- mapM (readIntArray counters) [0, 1, 2, 3, 4, 5]
    writeFile
      path
      ( "{"
          ++ intercalate
            ","
            ( map
                ( \(name, value) ->
                    "\"" ++ name ++ "\":" ++ showInt value
                )
                (zip ["graph_ms", "load_ms", "infer_ms", "finish_ms", "output_ms", "publish_ms"] values)
            )
          ++ "}\n"
      )
