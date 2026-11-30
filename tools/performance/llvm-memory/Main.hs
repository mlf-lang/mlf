module Main where

import Prelude
import Control.Exception (displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.Char (ord)
import qualified MLF.Host.Base as C

assert label value = unless value (errorWithoutStackTrace label)

texts :: [String]
texts =
  [ replicate n 'a' ++ mark ++ replicate (1025 - n) 'z'
  | n <- [0,1,254,255,256,257,510,511,512,513,767,768,1023,1024,1025]
  , mark <- ["é","λ","中","😀","e\x0301","é中😀"]
  ] ++ ["","ascii","é中😀",concat (replicate 300 "aé中😀")]

expectHostError :: String -> String -> a -> IO ()
expectHostError label message value = do
  result <- try (evaluate value >> pure ())
  case result of
    Left exception@(C.HostError actual) ->
      assert (label ++ ": " ++ displayException exception)
        (actual == message && displayException exception == "HostError " ++ show message)
    Right () -> errorWithoutStackTrace (label ++ ": unexpectedly returned a value")

checkText :: String -> IO ()
checkText text = do
  let current = C.literal text
      size = length text
  assert "scalar length" (C.v_stringLength current == fromIntegral size)
  forM_ (zip [0..] text) $ \(i,c) ->
    assert "scalar against independent list" (C.v_stringCodeAt current i == fromIntegral (ord c))
  forM_ (filter (<=size) [0,1,254,255,256,257,511,512,513,size]) $ \start ->
    forM_ (filter (<=size-start) [0,1,2,255,256,size-start]) $ \count -> do
      let slice = C.v_stringSlice current (fromIntegral start) (fromIntegral count)
      assert "Unicode slice" (C.unpack slice == take count (drop start text))
  forM_ [-1,fromIntegral size] $ \i ->
    expectHostError ("codeAt " ++ show (size,i)) "string index out of bounds"
      (toInteger (C.v_stringCodeAt current i))
  forM_ [(-1,0),(0,-1),(size,1),(size+1,0)] $ \(start,count) ->
    expectHostError ("slice " ++ show (size,start,count)) "string slice out of bounds"
      (toInteger (C.v_stringLength (C.v_stringSlice current (fromIntegral start) (fromIntegral count))))

checkDemand :: IO ()
checkDemand = do
  let text = C.literal "λ"
      badText = C.failure "text"
      badIndex = C.failure "index"
      badCount = C.failure "count"
  expectHostError "codeAt demands text first" "text" (C.v_stringCodeAt badText badIndex)
  expectHostError "codeAt demands index" "index" (C.v_stringCodeAt text badIndex)
  expectHostError "slice demands text first" "text" (C.v_stringSlice badText badIndex badCount)
  expectHostError "slice demands start before count" "index" (C.v_stringSlice text badIndex badCount)
  expectHostError "slice demands count before checking start" "count" (C.v_stringSlice text (-1) badCount)
  expectHostError "bounds checked when demanding slice constructor" "string slice out of bounds"
    (C.v_stringSlice text 1 1)

main :: IO ()
main = do
  assert "94 independent Unicode fixtures" (length texts == 94)
  mapM_ checkText texts
  checkDemand
  putStrLn "PASS 94 Unicode fixtures: every scalar, block-boundary slices, exact bounds errors"
