-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.Std where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.IndexVec as V;
  closedSourceMonotype :: SType -> Bool;
  closedSourceMonotype = sourceMonotypeWith (\_ -> False);
  sourceMonotypeWith :: (String -> Bool) -> SType -> Bool;
  sourceMonotypeWith variable ty = case ty of {
    STVar name -> variable name;
    SArrow a b -> sourceMonotypeWith variable a && sourceMonotypeWith variable b;
    SCon _ args -> all (sourceMonotypeWith variable) args;
    STypeApp a b -> sourceMonotypeWith variable a && sourceMonotypeWith variable b;
    _ -> False
  };
  localParameterAnnotation :: Maybe SAnnotation -> Bool;
  localParameterAnnotation annotation = case annotation of {
    Nothing -> True; Just (SAnnotation [] ty) -> closedSourceMonotype ty; _ -> False
  };
  -- The declaration owns outer type names. Nested quantifiers extend that scope.
  localLambdaAnnotationIn :: (String -> Bool) -> Maybe SAnnotation -> Bool;
  localLambdaAnnotationIn variable annotation = let {
    closed names t = case t of {
      STVar n -> elem eqString n names || variable n;
      SForall _ n lower body -> closed names lower && closed ((:) n names) body;
      SArrow a b -> closed names a && closed names b;
      SCon _ args -> all (closed names) args;
      STypeApp a b -> closed names a && closed names b;
      SQualified predicates body -> all (\(SPredicate _ args) -> all (closed names) args) predicates && closed names body;
      _ -> True
    }
  } in case annotation of {
    Nothing -> True;
    Just (SAnnotation names ty) -> closed names ty
  };
  leadingSignatureVariables :: SType -> [] String;
  leadingSignatureVariables ty =
    case ty of {
      SForall Flexible n SBottom body -> (:) n (leadingSignatureVariables body);
      SForall Flexible n (SBottomKind _) body -> (:) n (leadingSignatureVariables body);
      _ -> []
    };
  compareTermRef a b = case (,) a b of {
    (,) (LexicalRef x) (LexicalRef y) -> compareString x y;
    (,) (LexicalRef _) _ -> 0 - 1;
    (,) _ (LexicalRef _) -> 1;
    (,) (LocalRef (Binder i _)) (LocalRef (Binder j _)) -> compareInt (V.toInt i) (V.toInt j);
    (,) (LocalRef _) _ -> 0 - 1;
    (,) _ (LocalRef _) -> 1;
    (,) (DeclRef i _) (DeclRef j _) -> compareInt (V.toInt i) (V.toInt j)
  };
  eqTermRef a b = compareTermRef a b == 0;
  projectedRefName ref = case ref of { LexicalRef n -> n; LocalRef b -> "$MLF.Primitive.free-local:" ++ binderSpelling b; DeclRef _ n -> n };
  namedCandidates xs = map (\((,) role ref) -> (,) role (projectedRefName ref)) xs;
  termRefName ref = case ref of { LexicalRef n -> n; LocalRef b -> binderSpelling b; DeclRef _ n -> n };
  referenceExpr ref = case ref of { LexicalRef n -> SVar n; LocalRef b -> SLocalUse b; DeclRef i n -> SGlobal i n };
  dictionaryAbstraction :: [] String -> SExpr -> SExpr;
  dictionaryAbstraction names body = foldr (\name rest -> SLam name Nothing rest) body names;
  dictionaryApplication :: TermRef -> [] String -> SExpr;
  dictionaryApplication function arguments = foldl SApp (referenceExpr function) (map SVar arguments);
  id :: forall a. a -> a;
  id x = x;
  const :: forall a b. a -> b -> a;
  const x y = x;
  flip :: forall a b c. (a -> b -> c) -> b -> a -> c;
  flip f y x = f x y;
  compose :: forall b c a. (b -> c) -> (a -> b) -> a -> c;
  compose f g x = f (g x);
  fst :: forall a b. (,) a b -> a;
  fst ((,) a b) = a;
  snd :: forall a b. (,) a b -> b;
  snd ((,) a b) = b;
  uncurry :: forall a b c. (a -> b -> c) -> (,) a b -> c;
  uncurry f ((,) a b) = f a b;
  curry :: forall a b c. ((,) a b -> c) -> a -> b -> c;
  curry f a b = f ((,) a b);
  first :: forall a b c. (a -> b) -> (,) a c -> (,) b c;
  first f ((,) a c) = (,) (f a) c;
  second :: forall a b c. (a -> b) -> (,) c a -> (,) c b;
  second f ((,) c a) = (,) c (f a);
  not :: Bool -> Bool;
  not x = if x then False else True;
  and :: [] Bool -> Bool;
  and xs =
    case xs of {
      [] -> True;
      (:) x rest -> (x && and rest)
    };
  or :: [] Bool -> Bool;
  or xs =
    case xs of {
      [] -> False;
      (:) x rest -> (x || or rest)
    };
  compareInt :: Int -> Int -> Int;
  compareInt a b = if (a < b) then (0 - 1) else if (a == b) then 0 else 1;
  min :: Int -> Int -> Int;
  min a b = if (a < b) then a else b;
  max :: Int -> Int -> Int;
  max a b = if (a < b) then b else a;
  abs :: Int -> Int;
  abs a = if (a < 0) then (0 - a) else a;
  negateInt :: Int -> Int;
  negateInt a = (0 - a);
  signum :: Int -> Int;
  signum a = compareInt a 0;
  null :: forall a. [] a -> Bool;
  null xs =
    case xs of {
      [] -> True;
      (:) x rest -> False
    };
  length :: forall a. [] a -> Int;
  length xs = lengthAcc 0 xs;
  lengthAcc :: forall a. Int -> [] a -> Int;
  lengthAcc n xs =
    case xs of {
      [] -> n;
      (:) x rest ->
        let {
          next = (n + 1)
        } in
        seq next (lengthAcc next rest)
    };
  singleton :: forall a. a -> [] a;
  singleton x = (:) x [];
  append :: forall a. [] a -> [] a -> [] a;
  append xs ys =
    case xs of {
      [] -> ys;
      (:) x rest -> (:) x (append rest ys)
    };
  snoc :: forall a. [] a -> a -> [] a;
  snoc xs x = append xs ((:) x []);
  map :: forall a b. (a -> b) -> [] a -> [] b;
  map f xs =
    case xs of {
      [] -> [];
      (:) x rest -> (:) (f x) (map f rest)
    };
  foldr :: forall a b. (a -> b -> b) -> b -> [] a -> b;
  foldr f z xs =
    case xs of {
      [] -> z;
      (:) x rest -> f x (foldr f z rest)
    };
  foldl :: forall b a. (b -> a -> b) -> b -> [] a -> b;
  foldl f z xs =
    case xs of {
      [] -> z;
      (:) x rest -> foldl f (f z x) rest
    };
  foldlStrict :: forall b a. (b -> a -> b) -> b -> [] a -> b;
  foldlStrict f z xs =
    case xs of {
      [] -> z;
      (:) x rest ->
        let {
          next = f z x
        } in
        seq next (foldlStrict f next rest)
    };
  reverse :: forall a. [] a -> [] a;
  reverse xs = let {
    collect reversed rest = case rest of {
      [] -> reversed;
      (:) x more -> collect ((:) x reversed) more
    }
  } in collect [] xs;
  concat :: forall a. [] ([] a) -> [] a;
  concat xs = foldr append [] xs;
  concatMap :: forall a b. (a -> [] b) -> [] a -> [] b;
  concatMap f xs = foldr (\x rest -> append (f x) rest) [] xs;
  filter :: forall a. (a -> Bool) -> [] a -> [] a;
  filter p xs =
    case xs of {
      [] -> [];
      (:) x rest -> if p x then (:) x (filter p rest) else filter p rest
    };
  partition :: forall a. (a -> Bool) -> [] a -> (,) ([] a) ([] a);
  partition p xs =
    case xs of {
      [] -> (,) [] [];
      (:) x rest ->
        case partition p rest of {
          (,) yes no -> if p x then (,) ((:) x yes) no else (,) yes ((:) x no)
        }
    };
  any :: forall a. (a -> Bool) -> [] a -> Bool;
  any f xs =
    case xs of {
      [] -> False;
      (:) x rest -> (f x || any f rest)
    };
  all :: forall a. (a -> Bool) -> [] a -> Bool;
  all f xs =
    case xs of {
      [] -> True;
      (:) x rest -> (f x && all f rest)
    };
  find :: forall a. (a -> Bool) -> [] a -> Maybe a;
  find p xs =
    case xs of {
      [] -> Nothing;
      (:) x rest -> if p x then Just x else find p rest
    };
  elem :: forall a. (a -> a -> Bool) -> a -> [] a -> Bool;
  elem eq x xs = any (eq x) xs;
  notElem :: forall a. (a -> a -> Bool) -> a -> [] a -> Bool;
  notElem eq x xs = not (elem eq x xs);
  lookup :: forall a b. (a -> a -> Bool) -> a -> [] ((,) a b) -> Maybe b;
  lookup eq k xs =
    case xs of {
      [] -> Nothing;
      (:) ((,) key value) rest -> if eq k key then Just value else lookup eq k rest
    };
  head :: forall a. [] a -> a;
  head xs =
    case xs of {
      [] -> panic "head: empty list";
      (:) x rest -> x
    };
  tail :: forall a. [] a -> [] a;
  tail xs =
    case xs of {
      [] -> panic "tail: empty list";
      (:) x rest -> rest
    };
  last :: forall a. [] a -> a;
  last xs =
    case xs of {
      [] -> panic "last: empty list";
      (:) x rest -> if null rest then x else last rest
    };
  init :: forall a. [] a -> [] a;
  init xs =
    case xs of {
      [] -> panic "init: empty list";
      (:) x rest -> if null rest then [] else (:) x (init rest)
    };
  index :: forall a. [] a -> Int -> a;
  index xs n =
    if (n < 0)
    then panic "index: negative index"
    else case xs of {
           [] -> panic "index: out of bounds";
           (:) x rest -> if (n == 0) then x else index rest (n - 1)
         };
  at :: forall a. Int -> [] a -> Maybe a;
  at n xs =
    if (n < 0)
    then Nothing
    else case xs of {
           [] -> Nothing;
           (:) x rest -> if (n == 0) then Just x else at (n - 1) rest
         };
  take :: forall a. Int -> [] a -> [] a;
  take n xs =
    if (n <= 0)
    then []
    else case xs of {
           [] -> [];
           (:) x rest -> (:) x (take (n - 1) rest)
         };
  drop :: forall a. Int -> [] a -> [] a;
  drop n xs =
    if (n <= 0)
    then xs
    else case xs of {
           [] -> [];
           (:) x rest -> drop (n - 1) rest
         };
  splitAt :: forall a. Int -> [] a -> (,) ([] a) ([] a);
  splitAt n xs =
    if (n <= 0)
    then (,) [] xs
    else case xs of {
           [] -> (,) [] [];
           (:) x rest ->
             case splitAt (n - 1) rest of {
               (,) before after -> (,) ((:) x before) after
             }
         };
  takeWhile :: forall a. (a -> Bool) -> [] a -> [] a;
  takeWhile p xs =
    case xs of {
      [] -> [];
      (:) x rest -> if p x then (:) x (takeWhile p rest) else []
    };
  dropWhile :: forall a. (a -> Bool) -> [] a -> [] a;
  dropWhile p xs =
    case xs of {
      [] -> [];
      (:) x rest -> if p x then dropWhile p rest else xs
    };
  span :: forall a. (a -> Bool) -> [] a -> (,) ([] a) ([] a);
  span p xs =
    case xs of {
      [] -> (,) [] [];
      (:) x rest ->
        if p x
        then case span p rest of {
               (,) before after -> (,) ((:) x before) after
             }
        else (,) [] xs
    };
  break :: forall a. (a -> Bool) -> [] a -> (,) ([] a) ([] a);
  break p xs = span (\x -> not (p x)) xs;
  replicate :: forall a. Int -> a -> [] a;
  replicate n x = if (n <= 0) then [] else (:) x (replicate (n - 1) x);
  -- Language arithmetic wraps; identity allocation must fail before reusing
  -- an identity. Keep the same operand demand order as ordinary addition.
  advanceIdentity :: Int -> Int -> Int;
  advanceIdentity current amount = seq current (seq amount
    (if (amount > 0 && current > 9223372036854775807 - amount) ||
        (amount < 0 && current < (-9223372036854775808) - amount)
     then panic "identity supply exhausted" else current + amount));
  range :: Int -> Int -> [] Int;
  range first last = if (first > last) then [] else (:) first
    (if first == last then [] else range (first + 1) last);
  iterate :: forall a. (a -> a) -> a -> [] a;
  iterate f x = (:) x (iterate f (f x));
  repeat :: forall a. a -> [] a;
  repeat x = (:) x (repeat x);
  zip :: forall a b. [] a -> [] b -> [] ((,) a b);
  zip xs ys =
    case xs of {
      [] -> [];
      (:) x rest ->
        case ys of {
          [] -> [];
          (:) y resty -> (:) ((,) x y) (zip rest resty)
        }
    };
  zipWith :: forall a b c. (a -> b -> c) -> [] a -> [] b -> [] c;
  zipWith f xs ys =
    case xs of {
      [] -> [];
      (:) x rest ->
        case ys of {
          [] -> [];
          (:) y resty -> (:) (f x y) (zipWith f rest resty)
        }
    };
  unzip :: forall a b. [] ((,) a b) -> (,) ([] a) ([] b);
  unzip xs =
    foldr
      (\p result ->
         case p of {
           (,) a b ->
             case result of {
               (,) as bs -> (,) ((:) a as) ((:) b bs)
             }
         })
      ((,) [] [])
      xs;
  mapIndexed :: forall a b. (Int -> a -> b) -> [] a -> [] b;
  mapIndexed f xs = zipWith f (range 0 (length xs - 1)) xs;
  intersperse :: forall a. a -> [] a -> [] a;
  intersperse sep xs =
    case xs of {
      [] -> [];
      (:) x rest ->
        case rest of {
          [] -> (:) x [];
          (:) y ys -> (:) x ((:) sep (intersperse sep rest))
        }
    };
  intercalate :: String -> [] String -> String;
  intercalate sep xs = concatStrings (intersperse sep xs);
  -- Join through the general primitive so contiguous UTF-8 fragments are
  -- copied once. It preserves the original head-before-tail demand order.
  concatStrings :: [] String -> String;
  concatStrings xs = concatStringList xs;
  concatStringPairs :: [] String -> [] String;
  concatStringPairs xs =
    case xs of {
      [] -> [];
      (:) first rest ->
        seq first
          (case rest of {
             [] -> (:) first [];
             (:) second tail ->
               let {
                 joined = concatString first second
               } in
               seq joined ((:) joined (concatStringPairs tail))
           })
    };
  unwords :: [] String -> String;
  unwords xs = intercalate " " xs;
  unlines :: [] String -> String;
  unlines xs = concatStrings (map (\s -> (s ++ "\n")) xs);
  sum :: [] Int -> Int;
  sum xs = foldl addInt 0 xs;
  product :: [] Int -> Int;
  product xs = foldl mulInt 1 xs;
  nubBy :: forall a. (a -> a -> Bool) -> [] a -> [] a;
  nubBy eq xs = nubSeen eq [] xs;
  nubSeen :: forall a. (a -> a -> Bool) -> [] a -> [] a -> [] a;
  nubSeen eq seen xs =
    case xs of {
      [] -> [];
      (:) x rest ->
        if elem eq x seen then nubSeen eq seen rest else (:) x (nubSeen eq ((:) x seen) rest)
    };
  deleteBy :: forall a. (a -> a -> Bool) -> a -> [] a -> [] a;
  deleteBy eq wanted xs =
    case xs of {
      [] -> [];
      (:) x rest -> if eq wanted x then rest else (:) x (deleteBy eq wanted rest)
    };
  sortBy :: forall a. (a -> a -> Int) -> [] a -> [] a;
  sortBy cmp xs =
    if (length xs < 2)
    then xs
    else case splitAt (quotInt (length xs) 2) xs of {
           (,) as bs -> mergeBy cmp (sortBy cmp as) (sortBy cmp bs)
         };
  mergeBy :: forall a. (a -> a -> Int) -> [] a -> [] a -> [] a;
  mergeBy cmp xs ys =
    case xs of {
      [] -> ys;
      (:) x restx ->
        case ys of {
          [] -> xs;
          (:) y resty ->
            if (cmp x y <= 0) then (:) x (mergeBy cmp restx ys) else (:) y (mergeBy cmp xs resty)
        }
    };
  eqList :: forall a. (a -> a -> Bool) -> [] a -> [] a -> Bool;
  eqList eq xs ys =
    case xs of {
      [] -> null ys;
      (:) x rest ->
        case ys of {
          [] -> False;
          (:) y resty -> if eq x y then eqList eq rest resty else False
        }
    };
  compareList :: forall a. (a -> a -> Int) -> [] a -> [] a -> Int;
  compareList cmp xs ys =
    case xs of {
      [] -> if null ys then 0 else (0 - 1);
      (:) x rest ->
        case ys of {
          [] -> 1;
          (:) y resty ->
            let {
              c = cmp x y
            } in
            if (c == 0) then compareList cmp rest resty else c
        }
    };
  maybe :: forall b a. b -> (a -> b) -> Maybe a -> b;
  maybe fallback f value =
    case value of {
      Nothing -> fallback;
      Just x -> f x
    };
  fromMaybe :: forall a. a -> Maybe a -> a;
  fromMaybe fallback value = maybe fallback id value;
  isJust :: forall a. Maybe a -> Bool;
  isJust value =
    case value of {
      Nothing -> False;
      Just x -> True
    };
  isNothing :: forall a. Maybe a -> Bool;
  isNothing value = not (isJust value);
  fromJust :: forall a. Maybe a -> a;
  fromJust value =
    case value of {
      Nothing -> panic "fromJust: Nothing";
      Just x -> x
    };
  maybeToList :: forall a. Maybe a -> [] a;
  maybeToList value = maybe [] singleton value;
  listToMaybe :: forall a. [] a -> Maybe a;
  listToMaybe xs =
    case xs of {
      [] -> Nothing;
      (:) x rest -> Just x
    };
  mapMaybe :: forall a b. (a -> Maybe b) -> [] a -> [] b;
  mapMaybe f xs = concatMap (\x -> maybeToList (f x)) xs;
  catMaybes :: forall a. [] (Maybe a) -> [] a;
  catMaybes xs = mapMaybe id xs;
  mapOptional :: forall a b. (a -> b) -> Maybe a -> Maybe b;
  mapOptional f x = maybe Nothing (\a -> Just (f a)) x;
  bindMaybe :: forall a b. Maybe a -> (a -> Maybe b) -> Maybe b;
  bindMaybe x f = maybe Nothing f x;
  eqMaybe :: forall a. (a -> a -> Bool) -> Maybe a -> Maybe a -> Bool;
  eqMaybe eq a b =
    case a of {
      Nothing -> isNothing b;
      Just x ->
        case b of {
          Nothing -> False;
          Just y -> eq x y
        }
    };
  compareMaybe :: forall a. (a -> a -> Int) -> Maybe a -> Maybe a -> Int;
  compareMaybe cmp a b =
    case a of {
      Nothing -> if isNothing b then 0 else (0 - 1);
      Just x ->
        case b of {
          Nothing -> 1;
          Just y -> cmp x y
        }
    };
  either :: forall e b a. (e -> b) -> (a -> b) -> Either e a -> b;
  either failure success value =
    case value of {
      Left e -> failure e;
      Right x -> success x
    };
  bindEither :: forall e a b. Either e a -> (a -> Either e b) -> Either e b;
  bindEither value next =
    case value of {
      Left e -> Left e;
      Right x -> next x
    };
  eitherBind :: forall e a b. Either e a -> (a -> Either e b) -> Either e b;
  eitherBind value next = bindEither value next;
  mapEither :: forall a b e. (a -> b) -> Either e a -> Either e b;
  mapEither f value = bindEither value (\x -> Right (f x));
  mapLeft :: forall e f a. (e -> f) -> Either e a -> Either f a;
  mapLeft f value =
    case value of {
      Left e -> Left (f e);
      Right x -> Right x
    };
  isLeft :: forall e a. Either e a -> Bool;
  isLeft value =
    case value of {
      Left e -> True;
      Right x -> False
    };
  isRight :: forall e a. Either e a -> Bool;
  isRight value = not (isLeft value);
  traverseEither :: forall a e b. (a -> Either e b) -> [] a -> Either e ([] b);
  -- The outer Either is known only after every effect succeeds. Accumulate
  -- its lazy elements without retaining a continuation per list cell.
  traverseEither f xs = let {
    walk remaining results = case remaining of {
      [] -> Right (reverse results);
      (:) x rest -> case f x of {
        Left message -> Left message;
        Right value -> walk rest ((:) value results)
      }
    }
  } in walk xs [];
  foldEither :: forall b a e. (b -> a -> Either e b) -> b -> [] a -> Either e b;
  foldEither f z xs =
    case xs of {
      [] -> Right z;
      (:) x rest -> bindEither (f z x) (\next -> foldEither f next rest)
    };
  sequenceEither :: forall e a. [] (Either e a) -> Either e ([] a);
  sequenceEither xs = traverseEither id xs;
  ensure :: Bool -> String -> Either String ();
  ensure condition message = if condition then Right () else Left message;
  instance forall e. Functor (Either e) where {
    fmap function action = bindEither action (\value -> Right (function value))
  };
  instance forall e. Applicative (Either e) where {
    pure = Right;
    (<*>) action argument =
      bindEither action (\function -> bindEither argument (\value -> Right (function value)))
  };
  instance forall e. Monad (Either e) where {
    (>>=) = bindEither
  };
  instance Functor Maybe where {
    fmap function action = bindMaybe action (\value -> Just (function value))
  };
  instance Applicative Maybe where {
    pure = Just;
    (<*>) action argument =
      bindMaybe action (\function -> bindMaybe argument (\value -> Just (function value)))
  };
  instance Monad Maybe where {
    (>>=) = bindMaybe
  };
  mapM :: forall (m :: (* -> *)) a b. (Monad m) => (a -> m b) -> [] a -> m ([] b);
  mapM f xs =
    case xs of {
      [] -> return [];
      (:) x rest ->
        do {
          y <- f x;
          ys <- mapM f rest;
          return ((:) y ys)
        }
    };
  mapM_ :: forall (m :: (* -> *)) a b. (Monad m) => (a -> m b) -> [] a -> m ();
  mapM_ f xs =
    case xs of {
      [] -> return ();
      (:) x rest ->
        do {
          f x;
          mapM_ f rest
        }
    };
  forM :: forall (m :: (* -> *)) a b. (Monad m) => [] a -> (a -> m b) -> m ([] b);
  forM xs f = mapM f xs;
  forM_ :: forall (m :: (* -> *)) a b. (Monad m) => [] a -> (a -> m b) -> m ();
  forM_ xs f = mapM_ f xs;
  foldM :: forall (m :: (* -> *)) b a. (Monad m) => (b -> a -> m b) -> b -> [] a -> m b;
  foldM f z xs =
    case xs of {
      [] -> return z;
      (:) x rest ->
        do {
          next <- f z x;
          foldM f next rest
        }
    };
  sequence :: forall (m :: (* -> *)) a. (Monad m) => [] (m a) -> m ([] a);
  sequence xs = mapM id xs;
  when :: forall (m :: (* -> *)). (Monad m) => Bool -> m () -> m ();
  when condition action = if condition then action else return ();
  unless :: forall (m :: (* -> *)). (Monad m) => Bool -> m () -> m ();
  unless condition action = when (not condition) action;
  compareKind :: Kind -> Kind -> Int;
  compareKind a b =
    case a of {
      Star ->
        case b of {
          Star -> 0;
          KArrow x y -> (0 - 1)
        };
      KArrow x y ->
        case b of {
          Star -> 1;
          KArrow z w ->
            let {
              c = compareKind x z
            } in
            if (c == 0) then compareKind y w else c
        }
    };
  eqKind :: Kind -> Kind -> Bool;
  eqKind a b = (compareKind a b == 0);
  equalKind :: Kind -> Kind -> Bool;
  equalKind a b = eqKind a b;
  compareFlag :: Flag -> Flag -> Int;
  compareFlag a b =
    case a of {
      Flexible ->
        case b of {
          Flexible -> 0;
          Rigid -> (0 - 1)
        };
      Rigid ->
        case b of {
          Flexible -> 1;
          Rigid -> 0
        }
    };
  eqFlag :: Flag -> Flag -> Bool;
  eqFlag a b = (compareFlag a b == 0);
  equalFlag :: Flag -> Flag -> Bool;
  equalFlag a b = eqFlag a b;
  nameId :: XName -> Int;
  nameId (XName i hint) = i;
  nameHint :: XName -> String;
  nameHint (XName i hint) = hint;
  tyVarId :: XTyVar -> Int;
  tyVarId (XTyVar i) = i;
  compareName :: XName -> XName -> Int;
  compareName a b = compareInt (nameId a) (nameId b);
  eqName :: XName -> XName -> Bool;
  eqName a b = (nameId a == nameId b);
  compareTyVar :: XTyVar -> XTyVar -> Int;
  compareTyVar a b = compareInt (tyVarId a) (tyVarId b);
  eqTyVar :: XTyVar -> XTyVar -> Bool;
  eqTyVar a b = (tyVarId a == tyVarId b);
  comparePair :: forall a b. (a -> a -> Int) -> (b -> b -> Int) -> (,) a b -> (,) a b -> Int;
  comparePair ca cb ((,) a b) ((,) x y) =
    let {
      c = ca a x
    } in
    if (c == 0) then cb b y else c;
  eqPair :: forall a b. (a -> a -> Bool) -> (b -> b -> Bool) -> (,) a b -> (,) a b -> Bool;
  eqPair ea eb ((,) a b) ((,) x y) = (ea a x && eb b y);
  concatMapString :: forall a. (a -> String) -> [] a -> String;
  concatMapString f xs = concatStrings (map f xs);
  negateDouble :: Double -> Double;
  negateDouble value =
    let {
      bits = doubleToBits value
    } in
    doubleFromBits
      (xorInt bits (-9223372036854775808));
  -- These tests are shared by class planning, query identity and named projection.
  stackIntrinsic :: String;
  stackIntrinsic = "$MLF.Stack.callStack";
  stackPredicateName :: String;
  stackPredicateName = "MLFHasCallStack";
  isStackType :: SType -> Bool;
  isStackType ty = case ty of {
    SQualified predicates body -> any (\(SPredicate name _) -> eqString name stackPredicateName) predicates || isStackType body;
    SForall _ _ bound body -> isStackType bound || isStackType body;
    SArrow a b -> isStackType a || isStackType b;
    STypeApp a b -> isStackType a || isStackType b;
    SCon _ args -> any isStackType args;
    _ -> False
  };
  isLexicalStackRef :: TermRef -> Bool;
  isLexicalStackRef ref = case ref of {
    LexicalRef n -> eqString n stackIntrinsic;
    _ -> False
  };
  evidencePattern :: (SType -> Bool) -> SPattern -> Bool;
  evidencePattern matches pat = case pat of {
    SOverloadedStringPattern _ eq conv -> eqString eq stackIntrinsic || eqString conv stackIntrinsic;
    SIndexedStringPattern _ eq conv -> isLexicalStackRef eq || isLexicalStackRef conv;
    SAnnotatedPattern _ (SAnnotation _ ty) -> matches ty;
    SLocalAnnotatedPattern _ (SAnnotation _ ty) -> matches ty;
    SAsPattern _ inner -> evidencePattern matches inner;
    SLocalAsPattern _ inner -> evidencePattern matches inner;
    SLazyPattern inner -> evidencePattern matches inner;
    SNestedPattern _ fields -> any (evidencePattern matches) fields;
    SInfixPatternChain first rest ->
      evidencePattern matches first || any (\((,) _ p) -> evidencePattern matches p) rest;
    SRecordPattern _ fields -> any (\((,) _ p) -> evidencePattern matches p) fields;
    _ -> False
  };
  evidenceAnnotation :: (SType -> Bool) -> Maybe SAnnotation -> Bool;
  evidenceAnnotation matches ann = case ann of { Nothing -> False; Just (SAnnotation _ ty) -> matches ty };
  evidenceRecursive :: (SType -> Bool) -> RecursiveMode -> SExpr -> Bool;
  evidenceRecursive matches mode rhs = (case mode of {
    InferRecursive -> False; CheckRecursive (SAnnotation _ ty) -> matches ty
  }) || evidenceExpression matches rhs;
  evidenceStatement :: (SType -> Bool) -> SStatement -> Bool;
  evidenceStatement matches statement = case statement of {
    SDoThen e -> evidenceExpression matches e;
    SDoBind pat e -> evidencePattern matches pat || evidenceExpression matches e;
    SDoLet _ ann e -> evidenceAnnotation matches ann || evidenceExpression matches e;
    SDoLetRec defs -> any (\((,,) _ mode e) -> evidenceRecursive matches mode e) defs
  };
  evidenceInfixItem :: SInfixItem -> Bool;
  evidenceInfixItem item = case item of {
    SInfixItem name isCon _ -> not isCon && eqString name stackIntrinsic
  };
  evidenceExpression :: (SType -> Bool) -> SExpr -> Bool;
  evidenceExpression matches expression = let { visit = evidenceExpression matches } in case expression of {
    SVar name -> eqString name stackIntrinsic;
    SDeclScope _ body -> visit body;
    SSourceDefinition body -> visit body;
    SCallSite _ _ body -> visit body;
    SBindDictionaries _ body -> visit body;
    SGivenScope _ body -> visit body;
    SLam _ ann body -> evidenceAnnotation matches ann || visit body;
    SLocalLambda _ ann body -> evidenceAnnotation matches ann || visit body;
    SApp a b -> visit a || visit b;
    SLet _ a b -> visit a || visit b;
    SLocalLet _ a b -> visit a || visit b;
    SAnn body (SAnnotation _ ty) -> matches ty || visit body;
    SSignature body (SAnnotation _ ty) -> matches ty || visit body;
    SCase body arms -> visit body || any (\(SAlternative p e) -> evidencePattern matches p || visit e) arms;
    SLocalRec defs body -> visit body || any (\((,,) _ mode e) -> evidenceRecursive matches mode e) defs;
    SLetRec defs body -> visit body || any (\((,,) _ mode e) -> evidenceRecursive matches mode e) defs;
    SChecked ty body -> matches ty || visit body;
    SDo stmts body -> any (evidenceStatement matches) stmts || visit body;
    SSharedBind p action body method failure -> evidencePattern matches p || any visit [action, body, method, failure];
    SEquations rows -> any (\((,) ps rhs) -> any (evidencePattern matches) ps || visit rhs) rows;
    SInfixChain first rest -> visit first || any (\((,) op rhs) -> evidenceInfixItem op || visit rhs) rest;
    SLeftSection e op -> visit e || evidenceInfixItem op;
    SRightSection op e -> evidenceInfixItem op || visit e;
    SUnaryNeg e -> visit e;
    SRecordConstruct _ fields -> any (\((,) _ e) -> visit e) fields;
    SRecordUpdate e fields -> visit e || any (\((,) _ v) -> visit v) fields;
    SGuard cond body fallback -> visit cond || visit body || visit fallback;
    SGuardFail -> False;
    SFixityScope _ body -> visit body;
    _ -> False
  };
  fallbackSpan :: SourceSpan;
  fallbackSpan = SourceSpan "" "" "<generated>" 0 0 0 0;
  projectedReference :: Bool -> String -> String -> SExpr -> SExpr;
  projectedReference observable original name ref =
    if not (eqString original name) && observable then SCallSite original fallbackSpan ref else ref;
  -- Schema 8 names both string-pattern methods. Bind a fresh alias at the
  -- match site when hygiene changes an implicit call's observable spelling.
  -- Its RHS supplies that call site; the original pattern matrix still owns
  -- failure, laziness, argument order and the binding scopes of every row.
  patternHooks :: SPattern -> [] TermRef;
  patternHooks pat = case pat of {
    SIndexedStringPattern _ e c -> [e,c];
    SOverloadedStringPattern _ e c -> [LexicalRef e,LexicalRef c];
    SAsPattern _ p -> patternHooks p;
    SLocalAsPattern _ p -> patternHooks p;
    SLazyPattern p -> patternHooks p;
    SNestedPattern _ ps -> concatMap patternHooks ps;
    SInfixPatternChain first rest -> append (patternHooks first) (concatMap (\((,) _ p) -> patternHooks p) rest);
    SRecordPattern _ fields -> concatMap (\((,) _ p) -> patternHooks p) fields;
    _ -> []
  };
  sameHook :: TermRef -> TermRef -> Bool;
  sameHook a b = eqTermRef a b && eqString (termRefName a) (termRefName b);
  freshHookName :: [] String -> Int -> String;
  freshHookName used n = let { name = "$MLF.Pattern.hook" ++ showInt n } in
    if elem eqString name used then freshHookName used (n + 1) else name;
  hookAliases :: (TermRef -> TermRef) -> [] String -> [] SPattern -> [] ((,) TermRef String);
  hookAliases project reserved patterns = foldl (\aliases ref ->
    if eqString (termRefName ref) (termRefName (project ref)) || isJust (lookup sameHook ref aliases) then aliases
    else (:) ((,) ref (freshHookName (append (map snd aliases) reserved) (length aliases))) aliases)
    [] (concatMap patternHooks patterns);
  namedStringPattern :: SourceString -> TermRef -> TermRef -> SPattern;
  namedStringPattern text equality conversion =
    SOverloadedStringPattern text (termRefName equality) (termRefName conversion);
  aliasPattern :: [] ((,) TermRef String) -> SPattern -> SPattern;
  aliasPattern aliases pat = let {
    hook ref = case lookup sameHook ref aliases of { Just n -> LexicalRef n; Nothing -> ref };
    nested = aliasPattern aliases
  } in case pat of {
    SIndexedStringPattern text e c -> SIndexedStringPattern text (hook e) (hook c);
    SOverloadedStringPattern text e c -> namedStringPattern text (hook (LexicalRef e)) (hook (LexicalRef c));
    SAsPattern n p -> SAsPattern n (nested p);
    SLocalAsPattern b p -> SLocalAsPattern b (nested p);
    SLazyPattern p -> SLazyPattern (nested p);
    SNestedPattern n ps -> SNestedPattern n (map nested ps);
    SInfixPatternChain first rest -> SInfixPatternChain (nested first) (map (\((,) op p) -> (,) op (nested p)) rest);
    SRecordPattern con fields -> SRecordPattern con (map (\((,) f p) -> (,) f (nested p)) fields);
    _ -> pat
  };
  hookValue :: TermRef -> SExpr;
  hookValue ref = SCallSite (termRefName ref) fallbackSpan (referenceExpr ref);
  bindHookSites :: [] ((,) TermRef String) -> SExpr -> SExpr;
  bindHookSites aliases body = foldr (\((,) ref name) -> SLet name (hookValue ref)) body aliases;
  matchHookSites :: Bool -> [] String -> (TermRef -> TermRef) -> SExpr -> SExpr;
  matchHookSites observable reserved project term = if observable then let {
    protect ps rebuild = case hookAliases project reserved ps of {
      [] -> term; aliases -> bindHookSites aliases (rebuild (aliasPattern aliases))
    }
  } in case term of {
    SCase subject arms -> protect (map (\(SAlternative p _) -> p) arms)
      (\rename -> SCase subject (map (\(SAlternative p b) -> SAlternative (rename p) b) arms));
    SEquations rows -> protect (concatMap fst rows)
      (\rename -> SEquations (map (\((,) ps b) -> (,) (map rename ps) b) rows));
    SSharedBind p action body bind fail -> protect [p] (\rename -> SSharedBind (rename p) action body bind fail);
    _ -> term
  } else term;
  doHookSites :: Bool -> [] String -> (TermRef -> TermRef) -> [] SStatement -> [] SStatement;
  doHookSites observable reserved project stmts = if observable then case stmts of {
    (:) (SDoBind p action) more -> case hookAliases project reserved [p] of {
      [] -> stmts;
      aliases -> foldr (\((,) ref n) rest -> (:) (SDoLet n Nothing (hookValue ref)) rest)
        ((:) (SDoBind (aliasPattern aliases p) action) more) aliases
    };
    _ -> stmts
  } else stmts;
  -- Project compiler-owned evidence regions and declaration scopes into the legacy
  -- source vocabulary. A nested evidence region replaces the outer list, while
  -- erasing SDeclScope alpha-renames colliding declaration slots (including
  -- distinct slots sharing a display name in one recursive group) without
  -- capturing lexical references, lexical binders, or implicit SDo operators.
  -- Helpers are top-level with explicit signatures so MLF checks them independently.
  scopeRefNames :: TermRef -> [] String -> [] String;
  scopeRefNames ref rest = case ref of {
    LocalRef binder -> (:) (binderSpelling binder) rest;
    LexicalRef name -> (:) name rest;
    DeclRef _ name -> (:) name rest
  };
  scopePatternNames :: SPattern -> [] String -> [] String;
  scopePatternNames pattern rest = case pattern of {
    SAsPattern n inner -> (:) n (scopePatternNames inner rest);
    SDefaultPattern n -> case n of { Nothing -> rest; Just x -> (:) x rest };
    SConstructorPattern tag names -> (:) tag (foldr (\entry acc -> case entry of { Nothing -> acc; Just x -> (:) x acc }) rest names);
    SLocalConstructorPattern tag fields -> (:) tag (foldr (\entry acc -> case entry of { Nothing -> acc; Just b -> (:) (binderSpelling b) acc }) rest fields);
    SLocalVariablePattern binder -> (:) (binderSpelling binder) rest;
    SAnnotatedPattern n _ -> (:) n rest;
    SLocalAnnotatedPattern binder _ -> (:) (binderSpelling binder) rest;
    SOverloadedStringPattern _ eq conv -> (:) eq ((:) conv rest);
    SIndexedStringPattern _ eq conv -> scopeRefNames eq (scopeRefNames conv rest);
    SLocalAsPattern binder inner -> (:) (binderSpelling binder) (scopePatternNames inner rest);
    SLazyPattern inner -> scopePatternNames inner rest;
    SNestedPattern tag fields -> (:) tag (foldr scopePatternNames rest fields);
    SInfixPatternChain first tailItems ->
      scopePatternNames first (foldr (\((,) op p) acc -> (:) op (scopePatternNames p acc)) rest tailItems);
    SRecordPattern con fields ->
      (:) con (foldr (\((,) f p) acc -> (:) f (scopePatternNames p acc)) rest fields);
    _ -> rest
  };
  scopeStatementNames :: SStatement -> [] String -> [] String;
  scopeStatementNames item rest = case item of {
    SDoBind pat e -> scopePatternNames pat (scopeExprNames e rest);
    SDoThen e -> scopeExprNames e rest;
    SDoLet n _ e -> (:) n (scopeExprNames e rest);
    SDoLetRec defs -> foldr (\((,,) n _ e) acc -> (:) n (scopeExprNames e acc)) rest defs
  };
  scopeExprNames :: SExpr -> [] String -> [] String;
  scopeExprNames term rest = case term of {
    SVar n -> (:) n rest;
    SConstructor n -> (:) n rest;
    SGlobal _ n -> (:) n rest;
    SLocalUse binder -> (:) (binderSpelling binder) rest;
    SLam n _ body -> (:) n (scopeExprNames body rest);
    SLet n a b -> (:) n (scopeExprNames a (scopeExprNames b rest));
    SLetRec defs body -> foldr (\((,,) n _ e) acc -> (:) n (scopeExprNames e acc)) (scopeExprNames body rest) defs;
    SBindDictionaries names body -> append names (scopeExprNames body rest);
    SApplyDictionaries ref names -> scopeRefNames ref (append names rest);
    SGivenScope names body -> append names (scopeExprNames body rest);
    SWantedRefs d refs -> (:) d (foldr (\((,) _ ref) -> scopeRefNames ref) rest refs);
    SWantedScope d (CandidateEnvironment _ refs) -> (:) d (foldr (\((,) _ ref) -> scopeRefNames ref) rest refs);
    SWanted d candidates -> (:) d (foldr (\((,) _ n) acc -> (:) n acc) rest candidates);
    SLocalLambda binder _ body -> (:) (binderSpelling binder) (scopeExprNames body rest);
    SLocalLet binder a b -> (:) (binderSpelling binder) (scopeExprNames a (scopeExprNames b rest));
    SLocalRec defs body -> foldr (\((,,) binder _ e) acc -> (:) (binderSpelling binder) (scopeExprNames e acc)) (scopeExprNames body rest) defs;
    SCase e alts -> scopeExprNames e (foldr (\(SAlternative p rhs) acc -> scopePatternNames p (scopeExprNames rhs acc)) rest alts);
    SDo stmts e -> if null stmts then scopeExprNames e rest
      else (:) "$MLF.Primitive.>>" ((:) "$MLF.Primitive.>>=" ((:) "$MLF.Primitive.fail"
        (foldr scopeStatementNames (scopeExprNames e rest) stmts)));
    SEquations rows -> foldr (\((,) ps rhs) acc -> foldr scopePatternNames (scopeExprNames rhs acc) ps) rest rows;
    SSharedBind p e k bind fail -> scopePatternNames p (scopeExprNames e (scopeExprNames k (scopeExprNames bind (scopeExprNames fail rest))));
    SApp f a -> scopeExprNames f (scopeExprNames a rest);
    SAnn e _ -> scopeExprNames e rest;
    SSignature e _ -> scopeExprNames e rest;
    SChecked _ e -> scopeExprNames e rest;
    SDeclScope _ e -> scopeExprNames e rest;
    SSourceDefinition e -> scopeExprNames e rest;
    SCallSite _ _ e -> scopeExprNames e rest;
    SInfixChain first tailItems ->
      scopeExprNames first (foldr (\((,) (SInfixItem op _ _) rhs) acc -> (:) op (scopeExprNames rhs acc)) rest tailItems);
    SLeftSection e (SInfixItem op _ _) -> (:) op (scopeExprNames e rest);
    SRightSection (SInfixItem op _ _) e -> (:) op (scopeExprNames e rest);
    SUnaryNeg e -> scopeExprNames e rest;
    SRecordConstruct con fields ->
      (:) con (foldr (\((,) f e) acc -> (:) f (scopeExprNames e acc)) rest fields);
    SRecordUpdate e fields ->
      scopeExprNames e (foldr (\((,) f v) acc -> (:) f (scopeExprNames v acc)) rest fields);
    SGuard cond body fallback -> scopeExprNames cond (scopeExprNames body (scopeExprNames fallback rest));
    SGuardFail -> rest;
    SFixityScope _ body -> scopeExprNames body rest;
    _ -> rest
  };
  hasDeclRef :: TermRef -> Bool;
  hasDeclRef ref = case ref of { DeclRef _ _ -> True; _ -> False };
  validModuleEvidence :: CandidateEnvironment -> Bool;
  validModuleEvidence (CandidateEnvironment _ refs) = all (\((,) _ ref) -> hasDeclRef ref) refs;
  matchesGivenNamesPrefix :: [] String -> [] String -> [] String -> Bool;
  matchesGivenNamesPrefix seen remaining candidates = case remaining of {
    [] -> True;
    (:) expected more -> case candidates of {
      [] -> False;
      (:) name rest ->
        if eqString name expected then matchesGivenNamesPrefix ((:) expected seen) more rest
        else if elem eqString name seen then matchesGivenNamesPrefix seen remaining rest
        else False
    }
  };
  matchesNamedGivenPrefix :: [] String -> [] String -> [] ((,) EvidenceRole String) -> Bool;
  matchesNamedGivenPrefix seen remaining candidates = case remaining of {
    [] -> True;
    (:) expected more -> case candidates of {
      [] -> False;
      (:) ((,) role name) rest -> case role of {
        GivenEvidence ->
          if eqString name expected then matchesNamedGivenPrefix ((:) expected seen) more rest
          else if elem eqString name seen then matchesNamedGivenPrefix seen remaining rest
          else False;
        _ -> False
      }
    }
  };
  matchesRefGivenPrefix :: [] String -> [] String -> [] ((,) EvidenceRole TermRef) -> Bool;
  matchesRefGivenPrefix seen remaining candidates = case remaining of {
    [] -> True;
    (:) expected more -> case candidates of {
      [] -> False;
      (:) ((,) role ref) rest -> case role of {
        GivenEvidence -> case ref of {
          LexicalRef name ->
            if eqString name expected then matchesRefGivenPrefix ((:) expected seen) more rest
            else if elem eqString name seen then matchesRefGivenPrefix seen remaining rest
            else False;
          _ -> False
        };
        _ -> False
      }
    }
  };
  data GivenPrefix = GivenMatched | GivenClean | GivenBlocked;
  -- Only an unconditional leading wanted site whose prefix validates every
  -- entry given in exact left-to-right order before any earlier failing term
  -- can replace a SGivenScope frame while preserving first-error order.
  leadingGivenPrefix :: [] String -> SExpr -> GivenPrefix;
  leadingGivenPrefix ordered term = let {
    seqPrefix first second = case leadingGivenPrefix ordered first of {
      GivenMatched -> GivenMatched;
      GivenClean -> leadingGivenPrefix ordered second;
      GivenBlocked -> GivenBlocked
    }
  } in case term of {
    SIntLit _ -> GivenClean;
    SDoubleLit _ -> GivenClean;
    SBoolLit _ -> GivenClean;
    SStringLit _ -> GivenClean;
    SPrimitive _ -> GivenClean;
    SGivenScope innerNames (SWantedScope _ _) ->
      if matchesGivenNamesPrefix [] ordered innerNames then GivenMatched
      else GivenBlocked;
    SWanted _ candidates ->
      if matchesNamedGivenPrefix [] ordered candidates then GivenMatched
      else GivenBlocked;
    SWantedRefs _ refs ->
      if matchesRefGivenPrefix [] ordered refs then GivenMatched
      else GivenBlocked;
    SApp f a -> seqPrefix f a;
    SLet _ a _ -> case leadingGivenPrefix ordered a of {
      GivenMatched -> GivenMatched;
      _ -> GivenBlocked
    };
    SLocalLet _ a _ -> case leadingGivenPrefix ordered a of {
      GivenMatched -> GivenMatched;
      _ -> GivenBlocked
    };
    SCase e _ -> case leadingGivenPrefix ordered e of {
      GivenMatched -> GivenMatched;
      _ -> GivenBlocked
    };
    SSharedBind _ e _ bind _ -> seqPrefix bind e;
    SSourceDefinition e -> leadingGivenPrefix ordered e;
    SCallSite _ _ e -> leadingGivenPrefix ordered e;
    SLam _ Nothing b -> case leadingGivenPrefix ordered b of {
      GivenClean -> GivenClean;
      _ -> GivenBlocked
    };
    _ -> GivenBlocked
  };
  leadingGivenObserved :: [] String -> SExpr -> Bool;
  leadingGivenObserved ordered term = case leadingGivenPrefix ordered term of {
    GivenMatched -> True;
    _ -> False
  }
}
