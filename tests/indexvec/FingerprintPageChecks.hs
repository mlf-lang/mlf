{-# LANGUAGE OverloadedStrings #-}
module FingerprintPageChecks (run) where

import Control.Exception (SomeException, evaluate, try)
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
  -- Shift-fold modular reduction & ASCII tail/block boundary controls against
  -- exact reference polynomial arithmetic across canonical and signed seeds.
  let refStep (a, b) c =
        let x = fromIntegral (fromEnum c) :: H.Int
        in ((a * 65599 + x) `rem` 2147483647, (b * 131 + x) `rem` 2147483629)
      refState seed s = foldl refStep seed s
      refGrouped (a, b) (c0:c1:c2:c3:rest) =
        let x0 = fromIntegral (fromEnum c0) :: H.Int
            x1 = fromIntegral (fromEnum c1) :: H.Int
            x2 = fromIntegral (fromEnum c2) :: H.Int
            x3 = fromIntegral (fromEnum c3) :: H.Int
            na = (a * 1172642095 + x0 * 780718649 + x1 * 8261507 + x2 * 65599 + x3) `rem` 2147483647
            nb = (b * 294499921 + x0 * 2248091 + x1 * 17161 + x2 * 131 + x3) `rem` 2147483629
        in refGrouped (na, nb) rest
      refGrouped seed rest = refState seed rest
      maxUnicode = replicate 17 '\x10FFFF'
      boundaryStrings =
        [ take n (cycle "abcdefghijklmnopqrstuvwxyz0123456789") | n <- [0..17] ] ++
        [ "\NUL\NUL\NUL\NUL\NUL"
        , "\NUL\x7f\x01\x7e\x02"
        , "λ", "aλ", "abλ", "abcλ", "abcdλ", "abcdeλ", "abcdefλ", "abcdefgλ"
        , "λbcd", "aλcd", "abλd", "abcλ"
        , "wxyzλbcd", "wxyzaλcd", "wxyzabλd", "wxyzabcλ"
        , "abcd" ++ maxUnicode ++ "xyz"
        , maxUnicode
        , replicate 1023 'a', replicate 1024 'a', replicate 1025 'a'
        , replicate 1024 'a' ++ "λ" ++ replicate 7 'b'
        , replicate 4097 'z'
        ]
      canonicalSeeds :: [(H.Int, H.Int)]
      canonicalSeeds =
        [ (0, 1)
        , (0, 0)
        , (2147483646, 2147483628)
        , (1234567890, 987654321)
        ]
      nonCanonicalSeeds :: [(H.Int, H.Int)]
      nonCanonicalSeeds =
        [ (-1, -1)
        , (2147483647, 2147483629)
        ]
  forM_ boundaryStrings $ \raw -> do
    let text = H.literal raw
        len = H.v_stringLength text
        (expA0, expB0) = refState (0, 1) raw
        expectedFp = show expA0 ++ "-" ++ show expB0
    unless (H.unpack (Separate.fingerprint text) == expectedFp) $
      fail ("canonical fingerprint mismatch on boundary input of length " ++ show (length raw))
    forM_ canonicalSeeds $ \(sa, sb) -> do
      let expected = refState (sa, sb) raw
          actualChars = Separate.canonicalFingerprintState raw sa sb
          actualBlock = Separate.canonicalFingerprintBlock text 0 len sa sb
      unless (actualChars == expected) $
        fail ("canonicalFingerprintState mismatch for canonical seed " ++ show (sa, sb) ++ " len=" ++ show (length raw))
      unless (actualBlock == expected) $
        fail ("canonicalFingerprintBlock mismatch for canonical seed " ++ show (sa, sb) ++ " len=" ++ show (length raw))
    forM_ nonCanonicalSeeds $ \(sa, sb) -> do
      let expectedGrouped = refGrouped (sa, sb) raw
          (expA, expB) = refState (sa, sb) raw
          expectedSigned = show expA ++ "-" ++ show expB
          actualChars = Separate.canonicalFingerprintState raw sa sb
          actualBlock = Separate.canonicalFingerprintBlock text 0 len sa sb
          actualIndexed = H.unpack (Separate.fingerprintIndexedFrom text 0 sa sb)
          actualSignedChars = H.unpack (Separate.fingerprintChars raw sa sb)
      unless (actualChars == expectedGrouped) $
        fail ("canonicalFingerprintState mismatch for non-canonical seed " ++ show (sa, sb) ++ " len=" ++ show (length raw))
      unless (actualBlock == expectedGrouped) $
        fail ("canonicalFingerprintBlock mismatch for non-canonical seed " ++ show (sa, sb) ++ " len=" ++ show (length raw))
      unless (actualIndexed == expectedSigned && actualSignedChars == expectedSigned) $
        fail ("signed fingerprint recurrence mismatch for seed " ++ show (sa, sb) ++ " len=" ++ show (length raw))
  -- Entry bounds guard controls: valid sub-slices match refState/refGrouped,
  -- and out-of-bounds index/size raise the exact same stringSlice error
  -- (never a premature stringCodeAt error or silent divergence).
  let subText = H.literal "abcdefghij"
      validSlices = [(0, 0), (10, 10), (1, 9), (2, 6), (3, 7), (4, 10), (0, 3)]
  forM_ validSlices $ \(idx, sz) -> do
    let rawSlice = take (fromIntegral (sz - idx)) (drop (fromIntegral idx) "abcdefghij")
    forM_ canonicalSeeds $ \(sa, sb) -> do
      let expected = refState (sa, sb) rawSlice
          actual = Separate.canonicalFingerprintBlock subText idx sz sa sb
      unless (actual == expected) $
        fail ("canonicalFingerprintBlock sub-slice mismatch for (" ++ show idx ++ "," ++ show sz ++ ") seed=" ++ show (sa, sb))
    forM_ nonCanonicalSeeds $ \(sa, sb) -> do
      let expected = refGrouped (sa, sb) rawSlice
          actual = Separate.canonicalFingerprintBlock subText idx sz sa sb
      unless (actual == expected) $
        fail ("canonicalFingerprintBlock non-canonical sub-slice mismatch for (" ++ show idx ++ "," ++ show sz ++ ") seed=" ++ show (sa, sb))
  let oobSlices = [(-2, 6), (-1, 10), (5, 2), (0, 15), (4, 15), (12, 20)]
  forM_ oobSlices $ \(idx, sz) ->
    forM_ (canonicalSeeds ++ nonCanonicalSeeds) $ \(sa, sb) -> do
      expRes <- try (evaluate (length (H.v_textToChars (H.v_stringSlice subText idx (sz - idx))))) :: IO (Either SomeException Int)
      actRes <- try (evaluate (case Separate.canonicalFingerprintBlock subText idx sz sa sb of (a, b) -> a `seq` b `seq` (a, b))) :: IO (Either SomeException (H.Int, H.Int))
      case (expRes, actRes) of
        (Left e1, Left e2) ->
          unless (takeWhile (/= '\n') (show e1) == takeWhile (/= '\n') (show e2)) $
            fail ("canonicalFingerprintBlock OOB error mismatch: expected " ++ show e1 ++ ", got " ++ show e2)
        _ ->
          fail ("canonicalFingerprintBlock OOB expected exception for (" ++ show idx ++ "," ++ show sz ++ ") seed=" ++ show (sa, sb))
