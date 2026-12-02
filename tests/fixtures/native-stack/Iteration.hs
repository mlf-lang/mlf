-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Main (main) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as S;

  pick :: Int -> Either Int Int;
  pick x = Right x;
  outcome action = case action of { Left err -> err; Right _ -> 71 };
  lastValue action = case action of { Left err -> err; Right x -> x };
  firstError x = if x == 3 then Left 31 else if x == 4 then Left 41 else pick x;
  unused x = Right (panic "payload" :: Int);
  eitherWalk :: Int -> Either Int Int;
  eitherWalk n = if n <= 0 then Right 7 else pick n >>= (\x -> eitherWalk (x - 1));

  -- Both the callback and its captured environment outlive this bind call.
  data Later a = Later (Int -> a);
  runLater (Later f) s = f s;
  instance Functor Later where {
    fmap f a = Later (\s -> f (runLater a s))
  };
  instance Applicative Later where {
    pure x = Later (\s -> x);
    (<*>) f a = Later (\s -> (runLater f s) (runLater a s))
  };
  instance Monad Later where {
    (>>=) a k = Later (\s -> runLater (k (runLater a s)) (s + 1))
  };
  delayedStep acc x = Later (\s -> acc + x + s);

  -- Bind and return are observable. Eliminating list construction must not
  -- silently replace mapM's schedule with the schedule of mapM_.
  data Count a = Count (Int -> Int -> Int) Int a;
  ordinary u v = u + v + 1;
  extra u v = u + v + 11;
  instance Functor Count where {
    fmap f (Count op w x) = Count op w (f x)
  };
  instance Applicative Count where {
    pure x = Count ordinary 7 x;
    (<*>) (Count op u f) (Count other v x) = Count op (u + v) (f x)
  };
  instance Monad Count where {
    (>>=) (Count op u x) k =
      case k x of { Count other v y -> Count op (op u v) y }
  };
  weight (Count op w _) = w;
  tally x = Count ordinary 2 x;
  discard :: forall (m :: (* -> *)) a b. Monad m => (a -> m b) -> [a] -> m ();
  discard f xs = do { _ <- S.mapM f xs; return () };

  -- The selected callback supplies the operation that bind must call.
  dynamic n xs = let { op = if remInt n 2 == 0 then ordinary else extra }
    in weight (discard (\x -> Count op 2 x) xs);

  mutualLeft :: Int -> Int;
  mutualLeft n = if n <= 0 then 7 else mutualRight (n - 1);
  mutualRight :: Int -> Int;
  mutualRight n = if n <= 0 then 9 else mutualLeft (n - 1);

  stWalk :: forall s. Int -> ST s Int;
  stWalk n = do {
    a <- newSTArray 1 0;
    S.mapM_ (\x -> writeSTArray a 0 x) (S.range 1 n);
    readSTArray a 0
  };
  ioWalk :: Int -> IO Int;
  ioWalk n = do {
    a <- newIntArray 1 0;
    S.mapM_ (\x -> writeIntArray a 0 x) (S.range 1 n);
    readIntArray a 0
  };

  ioBindWalk :: Int -> IO Int;
  ioBindWalk n = if n <= 0 then return 7 else return (n - 1) >>= ioBindWalk;
  stBindWalk :: forall s. Int -> ST s Int;
  stBindWalk n = if n <= 0 then return 7 else return (n - 1) >>= stBindWalk;

  -- Keep a heap graph alive across later allocations and read its elements.
  gcWalk :: forall s. Int -> ST s String;
  gcWalk n = do {
    a <- newSTArray 2 "";
    S.mapM_ (\x -> writeSTArray a (remInt x 2) (concatString "v" (showInt x)))
      (S.range 1 n);
    x <- readSTArray a 0;
    y <- readSTArray a 1;
    return (concatString x y)
  };
  select mode n = let { xs = S.range 1 n } in
    if eqString mode "mapM_" then printInt (outcome (S.mapM_ pick xs))
    else if eqString mode "discard" then printInt (outcome (discard pick xs))
    else if eqString mode "early" then printInt (outcome (discard firstError xs))
    else if eqString mode "unused" then printInt (outcome (discard unused xs))
    else if eqString mode "demand" then case S.mapM unused xs of {
      Left e -> printInt e; Right [] -> printInt 0; Right ((:) y ys) -> printInt y
    }
    else if eqString mode "either" then printInt (lastValue (eitherWalk n))
    else if eqString mode "st-bind" then printInt (runST (stBindWalk n))
    else if eqString mode "io-bind" then ioBindWalk n >>= printInt
    else if eqString mode "st" then printInt (runST (stWalk n))
    else if eqString mode "io" then ioWalk n >>= printInt
    else if eqString mode "poison-tail" then
      printInt (outcome (discard firstError ((:) 3 (panic "unreachable tail"))))
    else if eqString mode "dynamic" then printInt (dynamic n xs)
    else if eqString mode "discard-order" then discard printInt xs
    else if eqString mode "order" then S.mapM_ printInt xs
    else if eqString mode "fold" then printInt (S.foldlStrict (+) 0 xs)
    else if eqString mode "non-tail" then printInt (S.foldr (+) 0 xs)
    else if eqString mode "mutual" then printInt (mutualLeft n)
    else if eqString mode "custom" then printInt (weight (discard tally xs))
    else if eqString mode "escape" then let { saved = S.foldM delayedStep 0 xs } in
      do { printInt (runLater saved 0); printInt (runLater saved 10) }
    else if eqString mode "poly" then do {
      printInt (outcome (discard firstError xs)); printInt (weight (discard tally xs))
    }
    else if eqString mode "gc" then putStrLn (runST (gcWalk n))
    else panic "unknown mode";
  main = do { mode <- getArg 0; size <- getArg 1; select mode (readInt size) }
}
