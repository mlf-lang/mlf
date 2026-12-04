{-# LANGUAGE OverloadedStrings #-}
module NamedQueryControls (checkBuiltinDictionary, checkRejections) where

import Prelude
import Control.Exception (SomeException, displayException, evaluate, fromException, try)
import Control.Monad (unless)
import MLF.Host.Base (HostError(..))
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactStructure as Structure
import qualified Bootstrap.Data as D
import qualified Bootstrap.Types as T
import qualified MLF.Primitive as P

-- The short v7 tag represents this exact ordered dictionary, including binder
-- names and constructor fields. The schema-1 bytes were independently generated.
checkBuiltinDictionary :: IO ()
checkBuiltinDictionary = do
  encoded <- Storage.encode 1 [Structure.toDataContext D.builtinDeclarations]
  case encoded of
    T.Left message -> fail (P.textToChars message)
    T.Right bytes -> do
      digest <- P.byteArrayDigest bytes
      unless (digest == "8769bc0f30eed0ef497f2b414239f9c8facc1dde749de6dcd7251da1a495224f")
        (fail "named v7 query oracle requires the specified builtin dictionary")

-- Exercise the reference model’s named syntax boundary. Undefined payloads ensure the named oracle
-- refuses these forms itself, before touching data it cannot interpret.
checkRejections :: (T.SExpr -> a) -> (T.SExpr -> b) -> (T.SExpr -> c)
                -> (T.SPattern -> d) -> (T.SPattern -> e) -> IO Int
checkRejections encode key canonical encodePattern canonicalPattern = do
  let payload = errorWithoutStackTrace "unsupported constructor payload was forced"
      expressions =
        [ T.SLocalLambda payload payload payload
        , T.SLocalLet payload payload payload
        , T.SLocalRec payload payload
        , T.SLocalUse payload
        , T.SGlobal payload payload
        , T.SDeclScope payload payload
        , T.SWantedRefs payload payload
        , T.SWantedScope payload payload
        , T.SGivenScope payload payload
        , T.SApplyDictionaries payload payload
        , T.SBindDictionaries payload payload
        ]
      patterns =
        [ T.SIndexedStringPattern payload payload payload
        , T.SLocalAsPattern payload payload
        , T.SLocalVariablePattern payload
        , T.SLocalConstructorPattern payload payload
        , T.SLocalAnnotatedPattern payload payload
        ]
      expressionChecks expression =
        [rejects (encode expression), rejects (key expression), rejects (canonical expression)]
      patternChecks pattern =
        [rejects (encodePattern pattern), rejects (canonicalPattern pattern)]
  length <$> sequence (concatMap expressionChecks expressions ++ concatMap patternChecks patterns)

rejects :: a -> IO ()
rejects value = do
  outcome <- try (evaluate value >> pure ()) :: IO (Either SomeException ())
  case outcome of
    Left exception
      | Just (HostError message) <- fromException exception
      , message == "indexed syntax outside named query domain" -> pure ()
      | otherwise -> fail ("wrong query oracle rejection: " ++ displayException exception)
    Right () -> fail "named query oracle accepted an unsupported constructor"
