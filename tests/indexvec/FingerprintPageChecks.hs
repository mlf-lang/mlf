{-# LANGUAGE OverloadedStrings #-}
module FingerprintPageChecks (run) where

import Control.Monad (forM_, unless)
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Pretty as Pretty
import qualified MLF.Host.Base as H

run :: IO ()
run = do
  let checked (T.Right value) = pure value
      checked (T.Left message) = fail (H.unpack message)
      var label = T.XVarTerm (T.XName 19 (H.literal label))
      sumTree [] = T.XIntTerm 0
      sumTree [value] = value
      sumTree values =
        let (left, right) = splitAt (length values `div` 2) values
        in T.XApp (T.XApp (T.XPrimitive T.PAddInt []) (sumTree left)) (sumTree right)
      hints width = [take width (cycle (show (n `mod` 37) ++ "λ漢")) | n <- [1..160 :: Int]]
      inputs = [sumTree (map var (hints w)) | w <- [1,31,32,33,4095,4096,4097]] ++
               [sumTree (replicate n (var (replicate 47 'λ'))) | n <- [1,31,32,33,127,128,129,511,512]]
  env <- checked (Open.environment [])
  forM_ inputs $ \value -> do
    let body = T.XLet (T.XName 20 "output") value (T.XConstructor "()" [])
        framed = Separate.pack [Separate.pack [], Separate.pack [Separate.pack ["19","input","Int"]],
                               Pretty.prettyTerm body, Separate.pack [Separate.pack ["output","Int"]]]
    fragment <- checked (Open.check env [(T.XName 19 "input", T.XCon "Int" [])] body)
    unless (H.unpack (Open.fingerprint fragment) == H.unpack (Separate.fingerprint framed)) $
      fail "fragment fingerprint differs from its canonical scalar text"
