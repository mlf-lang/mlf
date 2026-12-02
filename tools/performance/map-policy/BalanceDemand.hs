module BalanceDemand (cases, headOnly, observe) where
import Data.Int (Int64)
import Prelude
import qualified Bootstrap.Types as T
import Control.Exception (ErrorCall, catch, displayException, evaluate)

leaf :: Int64 -> T.Map Int64 Int64
leaf k = T.MapNode 1 k (k*3) T.MapEmpty T.MapEmpty
mk :: Int64 -> Int -> Int64 -> T.Map Int64 Int64
mk n style k = case style of
  0 -> T.MapNode n k 7 T.MapEmpty T.MapEmpty
  1 -> T.MapNode n k 7 (leaf (k-10)) T.MapEmpty
  2 -> T.MapNode n k 7 T.MapEmpty (T.MapNode 3 (k+10) 8 (leaf (k+5)) (leaf (k+15)))
  _ -> T.MapNode n k 7 (T.MapNode 7 (k-10) 8 (leaf (k-15)) (leaf (k-5))) (leaf (k+10))
type Tree=T.Map Int64 Int64
type Balance=Int64 -> Int64 -> Tree -> Tree -> Tree
bottom :: String -> a
bottom=errorWithoutStackTrace
{-# NOINLINE bottom #-}
headOnly :: Tree -> Bool
headOnly T.MapEmpty=False
headOnly (T.MapNode _ _ _ _ _)=True
node :: Int64 -> Int64 -> Tree -> Tree -> Tree
node n k=T.MapNode n k (bottom "unused payload")
cases :: [(String,Either String Bool,Balance -> Bool)]
cases =
  [ ("empty children",Right True,\f->headOnly(f 0 1 T.MapEmpty T.MapEmpty))
  , ("root payload lazy",Right True,\f->headOnly(f 0 (bottom "value") T.MapEmpty T.MapEmpty))
  , ("root key required",Left "root",\f->headOnly(f (bottom "root") 1 T.MapEmpty T.MapEmpty))
  , ("left before right",Left "left",\f->headOnly(f 0 1 (bottom "left") (bottom "right")))
  , ("right required",Left "right",\f->headOnly(f 0 1 T.MapEmpty (bottom "right")))
  , ("left count before right",Left "left-count",\f->headOnly(f 0 1 (node (bottom "left-count") 1 T.MapEmpty T.MapEmpty) (node (bottom "right-count") 2 T.MapEmpty T.MapEmpty)))
  , ("right count required",Left "right-count",\f->headOnly(f 0 1 (leaf 1) (node (bottom "right-count") 2 T.MapEmpty T.MapEmpty)))
  , ("balanced left key lazy",Right True,\f->headOnly(f 0 1 (node 2 (bottom "left-key") T.MapEmpty T.MapEmpty) (mk 2 0 2)))
  , ("balanced right key lazy",Right True,\f->headOnly(f 0 1 (mk 2 0 (-2)) (node 2 (bottom "right-key") T.MapEmpty T.MapEmpty)))
  , ("balanced descendants lazy",Right True,\f->headOnly(f 0 1 (node 2 1 (bottom "ll") (bottom "lr")) (node 2 2 (bottom "rl") (bottom "rr"))))
  , ("signed cancelling sizes",Right True,\f->headOnly(f 0 1 (node (2^128) 1 (bottom "ll") (bottom "lr")) (node (1-2^128) 2 (bottom "rl") (bottom "rr"))))
  , ("right rotation child order",Left "rl",\f->headOnly(f 0 1 T.MapEmpty (node 3 2 (bottom "rl") (bottom "rr"))))
  , ("left rotation child order",Left "lr",\f->headOnly(f 0 1 (node 3 (-2) (bottom "ll") (bottom "lr")) T.MapEmpty))
  , ("right rotation root before promotion",Left "root",\f->headOnly(f (bottom "root") 1 T.MapEmpty (node 3 (bottom "promoted") T.MapEmpty T.MapEmpty)))
  , ("left rotation root before promotion",Left "root",\f->headOnly(f (bottom "root") 1 (node 3 (bottom "promoted") T.MapEmpty T.MapEmpty) T.MapEmpty))
  , ("right promotion key required",Left "promoted",\f->headOnly(f 0 1 T.MapEmpty (node 3 (bottom "promoted") T.MapEmpty T.MapEmpty)))
  , ("left promotion key required",Left "promoted",\f->headOnly(f 0 1 (node 3 (bottom "promoted") T.MapEmpty T.MapEmpty) T.MapEmpty))
  , ("right rotation payloads lazy",Right True,\f->headOnly(f 0 (bottom "root-value") T.MapEmpty (node 3 2 T.MapEmpty T.MapEmpty)))
  , ("left rotation payloads lazy",Right True,\f->headOnly(f 0 (bottom "root-value") (node 3 (-2) T.MapEmpty T.MapEmpty) T.MapEmpty))
  , ("right double pivot required",Left "pivot",\f->headOnly(f 0 1 T.MapEmpty (node 3 3 (node 1 (bottom "pivot") T.MapEmpty T.MapEmpty) T.MapEmpty)))
  , ("left double pivot required",Left "pivot",\f->headOnly(f 0 1 (node 3 (-3) T.MapEmpty (node 1 (bottom "pivot") T.MapEmpty T.MapEmpty)) T.MapEmpty))
  , ("right double descendant order",Left "rll",\f->headOnly(f 0 1 T.MapEmpty (node 3 3 (node 1 2 (bottom "rll") (bottom "rlr")) T.MapEmpty)))
  , ("left double descendant order",Left "lrl",\f->headOnly(f 0 1 (node 3 (-3) T.MapEmpty (node 1 (-2) (bottom "lrl") (bottom "lrr"))) T.MapEmpty))
  , ("negative metadata leaves child key lazy",Right True,\f->headOnly(f 0 1 (node (-3) (bottom "unused-key") T.MapEmpty T.MapEmpty) (node 6 3 T.MapEmpty T.MapEmpty)))
  , ("initial left tree before root key",Left "left",\f->headOnly(f (bottom "root") 1 (bottom "left") (bottom "right")))
  , ("initial right tree before root key",Left "right",\f->headOnly(f (bottom "root") 1 T.MapEmpty (bottom "right")))
  , ("initial left count before root key",Left "left-count",\f->headOnly(f (bottom "root") 1 (node (bottom "left-count") 1 T.MapEmpty T.MapEmpty) T.MapEmpty))
  , ("initial right count before root key",Left "right-count",\f->headOnly(f (bottom "root") 1 (leaf 1) (node (bottom "right-count") 2 T.MapEmpty T.MapEmpty)))
  , ("right child order before root key",Left "rl",\f->headOnly(f (bottom "root") 1 T.MapEmpty (node 3 2 (bottom "rl") (bottom "rr"))))
  , ("left child order before root key",Left "lr",\f->headOnly(f (bottom "root") 1 (node 3 (-2) (bottom "ll") (bottom "lr")) T.MapEmpty))
  ]
observe :: Bool -> IO (Either String Bool)
observe x=(Right <$> evaluate x) `catch` \e->return(Left(displayException(e::ErrorCall)))
