module CurrentMapPolicyControls where

import Prelude
import Data.Int (Int64)
import Data.List (foldl')
import Control.Monad (forM_, unless)
import qualified Bootstrap.Map as C
import qualified Bootstrap.Types as T
import qualified BalanceDemand as R

type Tree = T.Map Int64 Int64
check :: (Eq a, Show a) => String -> a -> a -> IO ()
check label expected actual = unless (expected == actual) $
  error (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
cmp :: Ord a => a -> a -> Int64
cmp a b = case compare a b of LT -> -1; EQ -> 0; GT -> 1

-- Independent sorted association-list specification; no Map operation used.
put :: (k -> k -> Int64) -> (v -> v -> v) -> k -> v -> [(k,v)] -> [(k,v)]
put order combine k v [] = [(k,v)]
put order combine k v xs@((q,w):rest)
  | order k q < 0 = (k,v):xs
  | order k q == 0 = (k,combine v w):rest
  | otherwise = (q,w):put order combine k v rest
modelFrom :: (k -> k -> Int64) -> (v -> v -> v) -> [(k,v)] -> [(k,v)]
modelFrom order combine = foldl' (\xs (k,v) -> put order combine k v xs) []
-- On equivalent keys, union keeps the left key and combines left then right.
modelUnion :: (k -> k -> Int64) -> (v -> v -> v) -> [(k,v)] -> [(k,v)] -> [(k,v)]
modelUnion _ _ [] ys = ys
modelUnion _ _ xs [] = xs
modelUnion order f xs@((k,v):ks) ys@((q,w):qs)
  | order k q < 0 = (k,v):modelUnion order f ks ys
  | order k q > 0 = (q,w):modelUnion order f xs qs
  | otherwise = (k,f v w):modelUnion order f ks qs

-- Traverse the representation independently of Map.toList/size/valid.
entries :: T.Map k v -> [(k,v)]
entries T.MapEmpty = []
entries (T.MapNode _ k v l r) = entries l ++ [(k,v)] ++ entries r
audit :: (k -> k -> Int64) -> T.Map k v -> Either String Int64
audit order = go Nothing Nothing
  where
    go _ _ T.MapEmpty = Right 0
    go lo hi (T.MapNode n k _ l r) = do
      a <- go lo (Just k) l
      b <- go (Just k) hi r
      if maybe False (\q -> order q k >= 0) lo || maybe False (\q -> order k q >= 0) hi
        then Left "ordering" else
        if n /= 1+a+b then Left "cached count" else
        if a+b > 1 && (a > 3*b || b > 3*a) then Left "balance" else Right n
qualify :: (Eq k, Show k, Eq v, Show v) => String -> (k -> k -> Int64) -> [(k,v)] -> T.Map k v -> IO ()
qualify label order expected tree = do
  check (label ++ " content") expected (entries tree)
  check (label ++ " independent audit") (Right (fromIntegral (length expected))) (audit order tree)
  check (label ++ " live size") (fromIntegral (length expected)) (C.size tree)
  check (label ++ " live valid") True (C.valid order tree)

step :: Int -> Tree -> Tree
step i m = let k=fromIntegral ((i*37) `mod` 97-48); v=fromIntegral i in
  case i `mod` 6 of
    0 -> C.delete cmp k m
    1 -> C.insertWith cmp (+) k v m
    2 -> C.adjust cmp (+3) k m
    3 -> C.unionWith cmp (+) m (C.fromList cmp [(k,v),(k+1,v+7)])
    _ -> C.insert cmp k v m
modelStep :: Int -> [(Int64,Int64)] -> [(Int64,Int64)]
modelStep i xs = let k=fromIntegral ((i*37) `mod` 97-48); v=fromIntegral i in
  case i `mod` 6 of
    0 -> filter ((/=k).fst) xs
    1 -> put cmp (+) k v xs
    2 -> map (\(q,w) -> (q,if q==k then w+3 else w)) xs
    3 -> modelUnion cmp (+) xs [(k,v),(k+1,v+7)]
    _ -> put cmp const k v xs

traceControls :: IO ()
traceControls = go 0 [] C.empty
  where
    go 400 _ _ = return ()
    go i model current = do
      let expected = modelStep i model
          next = step i current
      qualify ("mutation " ++ show i) cmp expected next
      go (i+1) expected next

combine :: Int64 -> Int64 -> Int64
combine a b = a*17-b*3 -- deliberately noncommutative and nonassociative
datasets :: [[(Int64,Int64)]]
datasets = [[],[(0,9)],[(k,k*3) | k<-[-40..40]],[(k,k*3) | k<-[40,39..(-40)]],
  [(k,fromIntegral i) | (i,k)<-zip [0::Int ..] ([0..20]++[30,29..10]++[-9..3]++[2,2,1,0])],
  [(0,11),(0,7),(0,5),(1,2),(0,3)],[(minBound,1),(maxBound,2),(0,3),(minBound,4)]]
contentControls :: IO ()
contentControls = do
  forM_ (zip [0::Int ..] datasets) $ \(i,xs) -> do
    qualify ("fromList " ++ show i) cmp (modelFrom cmp const xs) (C.fromList cmp xs)
    qualify ("fromListWith " ++ show i) cmp (modelFrom cmp combine xs) (C.fromListWith cmp combine xs)
    forM_ (zip [0::Int ..] datasets) $ \(j,ys) -> do
      let expected=modelUnion cmp combine (modelFrom cmp const xs) (modelFrom cmp const ys)
      qualify ("live union "++show(i,j)) cmp expected (C.unionWith cmp combine (C.fromList cmp xs) (C.fromList cmp ys))
  let order (a,_) (b,_) = cmp (a::Int64) b
      xs=[((1,11::Int64),3),((2,20),4),((1,12),7),((0,0),8)]
      ys=[((1,99),9),((3,30),10),((2,29),6)]
  qualify "representative fromList" order (modelFrom order const xs) (C.fromList order xs)
  qualify "representative fromListWith" order (modelFrom order combine xs) (C.fromListWith order combine xs)
  let expected=modelUnion order combine (modelFrom order const xs) (modelFrom order const ys)
  qualify "live representative union" order expected (C.unionWith order combine (C.fromList order xs) (C.fromList order ys))
  forM_ [(xs,take 1 ys),(take 1 xs,ys),(ys,xs),([],ys),(xs,[])] $ \(as,bs) -> do
    let want=modelUnion order combine (modelFrom order const as) (modelFrom order const bs)
    qualify ("live representative union boundaries "++show(as,bs)) order want
      (C.unionWith order combine (C.fromList order as) (C.fromList order bs))
bot :: String -> a
bot = errorWithoutStackTrace
{-# NOINLINE bot #-}
forceValues :: Tree -> Bool
forceValues t = foldr (\(_,v) rest -> v `seq` rest) True (entries t)
demandCases :: [(String, Bool)]
demandCases =
  [("empty ignores comparator",C.size (from (bot "cmp") []) == 0),
   ("singleton ignores comparator and payload",C.size (from (bot "cmp") [(1,bot "payload")]) == 1),
   ("singleton forces key",C.size (from cmp [(bot "key",bot "payload")]) == 1),
   ("duplicates keep last lazy value",forceValues (from cmp [(1,bot "old-value"),(1,7)])),
   ("list tail versus key",C.size (from cmp ((bot "key",1):bot "tail")) > 0),
   ("comparator versus later key",C.size (from (\_ _ -> bot "cmp") [(1,1),(2,2),(bot "later-key",3)]) > 0),
   ("ascending run lazy values",C.size (from cmp [(1,bot "one"),(2,bot "two"),(3,bot "three")])==3),
   ("descending run lazy values",C.size (from cmp [(3,bot "three"),(2,bot "two"),(1,bot "one")])==3),
   ("mixed run first demanded value",forceValues (from cmp [(3,bot "three"),(1,bot "one"),(2,bot "two")])) ,
   ("fromListWith duplicate lazy combine",C.size (fromWith cmp (\_ _ -> bot "combine") [(1,bot "old"),(1,bot "new")])==1),
   ("fromListWith demanded combine",forceValues (fromWith cmp (\_ _ -> bot "combine") [(1,bot "old"),(1,bot "new")])) ,
   ("fromListWith select new discard old",forceValues (fromWith cmp (\new _ -> new) [(1,bot "old"),(1,7)])),
   ("fromListWith select old discard new",forceValues (fromWith cmp (\_ old -> old) [(1,7),(1,bot "new")])),
   ("fromListWith new before old",forceValues (fromWith cmp (+) [(1,bot "old"),(1,bot "new")])) ,
   ("fromListWith distinct ignores combiner",forceValues (fromWith cmp (bot "combine") [(1,7),(2,8),(3,9)])),
   ("both tree bottoms",R.headOnly (union cmp (+) (bot "left") (bot "right"))),
   ("empty left right bottom",R.headOnly (union cmp (+) T.MapEmpty (bot "right"))),
   ("union empty ignores comparator and combine",C.size (union (bot "cmp") (bot "combine") (from cmp [(1,bot "payload")]) T.MapEmpty)==1),
   ("union lazy combine",C.size (union cmp (\_ _ -> bot "combine") (from cmp [(1,bot "left-value")]) (from cmp [(1,bot "right-value")]))==1),
   ("union demanded combine",forceValues (union cmp (\_ _ -> bot "combine") (from cmp [(1,bot "left-value")]) (from cmp [(1,bot "right-value")]))),
   ("union comparator versus values",forceValues (union (\_ _ -> bot "cmp") (+) (from cmp [(1,bot "left-value")]) (from cmp [(2,bot "right-value")]))),
   ("union left value before right",forceValues (union cmp (+) (from cmp [(1,bot "left-value")]) (from cmp [(1,bot "right-value")]))),
   ("union right value selected",forceValues (union cmp (\_ r -> r) (from cmp [(1,bot "left-value")]) (from cmp [(1,bot "right-value")]))),
   ("multi-node union lazy values",C.size (union cmp (\_ _ -> bot "combine") (from cmp [(1,bot "one"),(3,bot "three"),(5,bot "five")]) (from cmp [(2,bot "two"),(3,bot "rhs-three"),(4,bot "four")]))==5),
   ("multi-node comparator versus values",forceValues (union (\_ _ -> bot "cmp") (+) (from cmp [(1,bot "one"),(3,bot "three"),(5,bot "five")]) (from cmp [(2,bot "two"),(3,bot "rhs-three"),(4,bot "four")])))]
  where
    from :: (Int64 -> Int64 -> Int64) -> [(Int64,Int64)] -> Tree
    from = C.fromList
    fromWith :: (Int64 -> Int64 -> Int64) -> (Int64 -> Int64 -> Int64) -> [(Int64,Int64)] -> Tree
    fromWith = C.fromListWith
    union :: (Int64 -> Int64 -> Int64) -> (Int64 -> Int64 -> Int64) -> Tree -> Tree -> Tree
    union = C.unionWith

main :: IO ()
main = do
  forM_ R.cases $ \(label, expected, action) ->
    R.observe (action C.balance) >>= check label expected
  putStrLn ("PASS balance demand " ++ show (length R.cases))
  traceControls
  putStrLn "PASS 400 model mutation steps"
  contentControls
  putStrLn "PASS contents and key representatives"
  forM_ demandCases $ \(label, action) -> do
    result <- R.observe action
    putStrLn ("Demand observation " ++ label ++ ": " ++ show result)
  putStrLn "Current Map policy controls passed"
