module Main where
import Control.Monad (unless)
import qualified Data.Set as S
import Data.List (subsequences)
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.Types as T

main :: IO ()
main = do
  let edge = [minBound, minBound+1, -(2^40), -1, 0, 2^40, 2^40+1, maxBound]
      sets = subsequences edge
      left = [(S.fromList xs, I.fromList [(k,error "left payload" :: ()) | k <- reverse xs]) | xs <- sets]
      right = [(S.fromList xs, I.fromList [(k,error "right payload" :: Bool) | k <- xs]) | xs <- sets]
      ok = and [I.disjoint a b == S.null (S.intersection x y) | (x,a) <- left, (y,b) <- right]
  unless ok (fail "signed overlap differs from signed Data.Set reference")
  let partial k = T.IntMap (T.IntMapBin (error "size") 1 (T.IntMapTip k (error "left value")) (error "unobserved right subtree"))
  unless (not (I.disjoint (partial 0) (partial 0))) (fail "known overlap traversed a later subtree")
  putStrLn "PASS 65536 signed set pairs with bottom payloads; known overlap does not force cached size or right child"
