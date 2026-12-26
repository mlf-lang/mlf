-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.Regex (Regex, compile, find, countMatches, replaceAll) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import Bootstrap.CoreInstances;
  -- Self-contained list and integer helpers so Bootstrap.Regex does not pull
  -- Bootstrap.Std (1,068 lines) into standalone regex compilation closures.
  notBool :: Bool -> Bool;
  notBool x = if x then False else True;
  minInt :: Int -> Int -> Int;
  minInt a b = if a < b then a else b;
  maxInt :: Int -> Int -> Int;
  maxInt a b = if a < b then b else a;
  listNull :: forall a. [a] -> Bool;
  listNull xs = case xs of { [] -> True; _ : _ -> False };
  listLength :: forall a. [a] -> Int;
  listLength xs =
    let {
      go acc rest = case rest of {
        [] -> acc;
        _ : more -> let { next = acc + 1 } in seq next (go next more)
      }
    } in go 0 xs;
  listAppend :: forall a. [a] -> [a] -> [a];
  listAppend xs ys = case xs of { [] -> ys; x : rest -> x : listAppend rest ys };
  listSnoc :: forall a. [a] -> a -> [a];
  listSnoc xs x = listAppend xs [x];
  listMap :: forall a b. (a -> b) -> [a] -> [b];
  listMap f xs = case xs of { [] -> []; x : rest -> f x : listMap f rest };
  listFoldlStrict :: forall b a. (b -> a -> b) -> b -> [a] -> b;
  listFoldlStrict f z xs =
    case xs of {
      [] -> z;
      x : rest -> let { next = f z x } in seq next (listFoldlStrict f next rest)
    };
  listReverse :: forall a. [a] -> [a];
  listReverse xs =
    let {
      collect reversed rest = case rest of {
        [] -> reversed;
        x : more -> collect (x : reversed) more
      }
    } in collect [] xs;
  listConcat :: forall a. [[a]] -> [a];
  listConcat xs =
    let {
      emit ys more = case ys of {
        [] -> listConcat more;
        y : rest -> y : emit rest more
      }
    } in case xs of { [] -> []; first : rest -> emit first rest };
  listConcatMap :: forall a b. (a -> [b]) -> [a] -> [b];
  listConcatMap f xs =
    case xs of {
      [] -> [];
      x : more -> case f x of { [] -> listConcatMap f more; ys -> listAppend ys (listConcatMap f more) }
    };
  listFilter :: forall a. (a -> Bool) -> [a] -> [a];
  listFilter p xs =
    case xs of { [] -> []; x : rest -> if p x then x : listFilter p rest else listFilter p rest };
  listAny :: forall a. (a -> Bool) -> [a] -> Bool;
  listAny f xs = case xs of { [] -> False; x : rest -> f x || listAny f rest };
  listAll :: forall a. (a -> Bool) -> [a] -> Bool;
  listAll f xs = case xs of { [] -> True; x : rest -> f x && listAll f rest };
  listFind :: forall a. (a -> Bool) -> [a] -> Maybe a;
  listFind p xs = case xs of { [] -> Nothing; x : rest -> if p x then Just x else listFind p rest };
  elemInt :: Int -> [Int] -> Bool;
  elemInt target xs = case xs of { [] -> False; x : rest -> x == target || elemInt target rest };
  eqInts :: [Int] -> [Int] -> Bool;
  eqInts xs ys =
    case xs of {
      [] -> listNull ys;
      x : rest -> case ys of { [] -> False; y : resty -> if x == y then eqInts rest resty else False }
    };
  listHead :: forall a. [a] -> a;
  listHead xs = case xs of { [] -> panic "head: empty list"; x : _ -> x };
  listTail :: forall a. [a] -> [a];
  listTail xs = case xs of { [] -> panic "tail: empty list"; _ : rest -> rest };
  listIndex :: forall a. [a] -> Int -> a;
  listIndex xs n =
    if n < 0 then panic "index: negative index"
    else case xs of {
      [] -> panic "index: out of bounds";
      x : rest -> if n == 0 then x else listIndex rest (n - 1)
    };
  listTake :: forall a. Int -> [a] -> [a];
  listTake n xs =
    if n <= 0 then []
    else case xs of { [] -> []; x : rest -> x : listTake (n - 1) rest };
  intRange :: Int -> Int -> [Int];
  intRange first last =
    let {
      go k acc =
        let { next = k : acc } in
        seq next (if k == first then next else go (k - 1) next)
    } in if first > last then [] else go last [];
  listZip :: forall a b. [a] -> [b] -> [(a, b)];
  listZip xs ys =
    case xs of {
      [] -> [];
      x : rest -> case ys of { [] -> []; y : resty -> (x, y) : listZip rest resty }
    };
  listZipWith :: forall a b c. (a -> b -> c) -> [a] -> [b] -> [c];
  listZipWith f xs ys =
    case xs of {
      [] -> [];
      x : rest -> case ys of { [] -> []; y : resty -> f x y : listZipWith f rest resty }
    };
  concatMapString :: forall a. (a -> String) -> [a] -> String;
  concatMapString f xs = concatStringList (listMap f xs);
  mapMaybe :: forall a b. (a -> b) -> Maybe a -> Maybe b;
  mapMaybe f value = case value of { Nothing -> Nothing; Just x -> Just (f x) };
  splitInts :: [Int] -> [Int] -> [Int] -> ([Int], [Int]);
  splitInts xs left right =
    case xs of { [] -> (left, right); x : rest -> splitInts rest right (x : left) };
  mergeDistinctInts :: [Int] -> [Int] -> [Int];
  mergeDistinctInts xs ys =
    case xs of {
      [] -> ys;
      x : restx ->
        case ys of {
          [] -> xs;
          y : resty ->
            if x < y then x : mergeDistinctInts restx ys
            else if x == y then x : mergeDistinctInts restx resty
            else y : mergeDistinctInts xs resty
        }
    };
  -- Ordered Thompson NFA. Consuming states are deduplicated at each input
  -- position; nullable loops terminate without recursive backtracking.
  -- Offsets and character classes use Unicode scalar values, like String itself.
  data CharacterSet =
    Ranges Bool [(Int, Int)] |
    Union [CharacterSet] |
    Complement CharacterSet |
    AnyCharacter;
  data Pattern =
    Empty |
    Character CharacterSet |
    Begin |
    End |
    Sequence Pattern Pattern |
    Alternative Pattern Pattern |
    Repeat Pattern Int (Maybe Int);
  data Instruction =
    Consume CharacterSet Int | Fork Int Int | Loop Int Int | AtBegin Int | AtEnd Int | Accept;
  data SearchPlan = GeneralPlan | FixedPlan Int String |
    SkipPlan Int String String String | SpanPlan String [Span];
  data Span = Single CharacterSet | Delimited CharacterSet Int CharacterSet String CharacterSet String;
  data Instructions a = Instructions (Int -> a);
  data Regex = Regex Int (Instructions Instruction) SearchPlan;
  data Parsed = Parsed Pattern Int | ParseError String;
  data ClassAtom = ClassAtom CharacterSet (Maybe Int) Int;
  data Build = Build Int [(Int, Instruction)];
  data Thread = Thread Int Int;
  at :: String -> Int -> Int;
  at text offset = if (offset < stringLength text) then stringCodeAt text offset else (-1);
  failure :: Int -> String -> Parsed;
  failure offset message = ParseError (message ++ (" at character " ++ showInt offset));
  literal :: Int -> CharacterSet;
  literal code = Ranges False [(code, code)];
  digit :: Int -> Bool;
  digit code = ((code >= 48) && (code <= 57));
  asciiLetter :: Int -> Bool;
  asciiLetter code = (((code >= 65) && (code <= 90)) || ((code >= 97) && (code <= 122)));
  escaped :: String -> Int -> Either String ClassAtom;
  escaped text offset =
    let {
      code = at text offset
    } in
    let {
      ranges =
        if ((code == 100) || (code == 68))
        then [(48, 57)]
        else if ((code == 119) || (code == 87))
             then [(48, 57), (65, 90), (95, 95), (97, 122)]
             else [(9, 13), (32, 32)]
    } in
    if (code == (-1))
    then Left "trailing regular-expression escape"
    else if ((code == 100) || ((code == 68) || ((code == 119) || ((code == 87) || ((code == 115) || (code == 83))))))
         then Right
                (ClassAtom (Ranges ((code == 68) || ((code == 87) || (code == 83))) ranges) Nothing
                   (offset + 1))
         else if (asciiLetter code && ((code /= 110) && ((code /= 114) && (code /= 116))))
              then Left ("unsupported regular-expression escape at character " ++ showInt offset)
              else if digit code
                   then Left "regular-expression backreferences are unsupported"
                   else let {
                          value =
                            if (code == 110)
                            then 10
                            else if (code == 114) then 13 else if (code == 116) then 9 else code
                        } in
                        Right (ClassAtom (literal value) (Just value) (offset + 1));
  classAtom :: String -> Int -> Either String ClassAtom;
  classAtom text offset =
    let {
      code = at text offset
    } in
    if (code == 92)
    then escaped text (offset + 1)
    else if (code == (-1))
         then Left "unterminated character class"
         else Right (ClassAtom (literal code) (Just code) (offset + 1));
  -- A union of touching ordinary ranges has no gap. Coalesce only
  -- consecutive members, without sorting or reordering the class.
  mergeClassPart :: CharacterSet -> [CharacterSet] -> [CharacterSet];
  mergeClassPart part parts =
    case (part, parts) of {
      (Ranges False [(low, high)], Ranges False [(a, b)] : rest) ->
        if low >= a && high <= b
        then parts
        else if low > b + 1 || high + 1 < a
             then part : parts
             else let { first = minInt low a; last = maxInt high b } in
               seq first (seq last (Ranges False [(first, last)] : rest));
      _ -> part : parts
    };
  parseClass :: String -> Int -> Bool -> Bool -> [CharacterSet] -> Parsed;
  parseClass text offset inverted previousPlain parts =
    let {
      -- Plain literals and ranges consume one and three scalars.
      -- Escaping either endpoint adds a backslash, even when its set
      -- could otherwise have the same representation as an ordinary range.
      add part end width =
        if inverted || end /= offset + width
        then parseClass text end inverted False (part : parts)
        else let {
          updated = if previousPlain then mergeClassPart part parts else part : parts
        } in seq updated (parseClass text end False True updated);
      code = at text offset
    } in
    if (code == (-1))
    then failure offset "unterminated character class"
    else if (code == 93)
         then if listNull parts
              then failure offset "empty character class"
              else Parsed
                     (Character
                        (if inverted
                         then Complement (Union (listReverse parts))
                         else Union (listReverse parts)))
                     (offset + 1)
         else case classAtom text offset of {
                Left message -> ParseError message;
                Right (ClassAtom first value next) ->
                  let {
                    isRange =
                      if (at text next == 45)
                      then let { afterDash = at text (next + 1) } in
                           ((afterDash /= 93) && (afterDash /= (-1)))
                      else False
                  } in
                  if isRange
                  then case classAtom text (next + 1) of {
                         Left message -> ParseError message;
                         Right (ClassAtom last upper after) ->
                           case value of {
                             Nothing ->
                               failure next "character-class range requires literal endpoints";
                             Just low ->
                               case upper of {
                                 Nothing ->
                                   failure next "character-class range requires literal endpoints";
                                 Just high ->
                                   if (low > high)
                                   then failure next "descending character-class range"
                                   else add (Ranges False [(low, high)]) after 3
                               }
                           }
                       }
                  else add first next 1
              };
  parseAtom :: String -> Int -> Parsed;
  parseAtom text offset =
    let {
      code = at text offset
    } in
    if (code == 40)
    then case parseAlternative text (offset + 1) of {
           ParseError message -> ParseError message;
           Parsed body next ->
             if (at text next == 41)
             then Parsed body (next + 1)
             else failure next "unterminated group"
         }
    else if (code == 91)
         then let {
                inverted = (at text (offset + 1) == 94)
              } in
              parseClass text (offset + (if inverted then 2 else 1)) inverted False []
         else if (code == 92)
              then case escaped text (offset + 1) of {
                     Left message -> ParseError message;
                     Right (ClassAtom set value next) -> Parsed (Character set) next
                   }
              else if (code == 46)
                   then Parsed (Character AnyCharacter) (offset + 1)
                   else if (code == 94)
                        then Parsed Begin (offset + 1)
                        else if (code == 36)
                             then Parsed End (offset + 1)
                             else if ((code == 42) || ((code == 43) || ((code == 63) || ((code == 123) || ((code == 125) || (code == 93))))))
                                  then failure offset "unexpected regular-expression operator"
                                  else Parsed (Character (literal code)) (offset + 1);
  number :: String -> Int -> Int -> (Int, Int);
  number text offset value =
    let {
      code = at text offset
    } in
    if (digit code && (value <= 1000))
    then number text (offset + 1) (((value * 10) + code) - 48)
    else (value, offset);
  parseBound :: String -> Pattern -> Int -> Parsed;
  parseBound text body offset =
    if notBool (digit (at text offset))
    then failure offset "expected repetition count"
    else case number text offset 0 of {
           (minimum, next) ->
             if (minimum > 1000)
             then failure offset "repetition count exceeds 1000"
             else let { nextCode = at text next } in
                  if (nextCode == 125)
                  then Parsed (Repeat body minimum (Just minimum)) (next + 1)
                  else if (nextCode /= 44)
                       then failure next "expected comma or closing repetition brace"
                       else let { afterComma = at text (next + 1) } in
                            if (afterComma == 125)
                            then Parsed (Repeat body minimum Nothing) (next + 2)
                            else if notBool (digit afterComma)
                                 then failure (next + 1) "expected repetition count"
                                 else case number text (next + 1) 0 of {
                                        (maximum, after) ->
                                          if ((maximum > 1000) || (maximum < minimum))
                                          then failure next "invalid repetition bounds"
                                          else if (at text after /= 125)
                                               then failure after
                                                      "expected closing repetition brace"
                                               else Parsed (Repeat body minimum (Just maximum))
                                                      (after + 1)
                                      }
         };
  parseRepeated :: String -> Int -> Parsed;
  parseRepeated text offset =
    case parseAtom text offset of {
      ParseError message -> ParseError message;
      Parsed body next ->
        let {
          code = at text next
        } in
        if (code == 42)
        then Parsed (Repeat body 0 Nothing) (next + 1)
        else if (code == 43)
             then Parsed (Repeat body 1 Nothing) (next + 1)
             else if (code == 63)
                  then Parsed (Repeat body 0 (Just 1)) (next + 1)
                  else if (code == 123) then parseBound text body (next + 1) else Parsed body next
    };
  parseSequence :: String -> Int -> Pattern -> Parsed;
  parseSequence text offset prefix =
    let {
      code = at text offset
    } in
    if ((code == (-1)) || ((code == 41) || (code == 124)))
    then Parsed prefix offset
    else case parseRepeated text offset of {
           ParseError message -> ParseError message;
           Parsed body next -> parseSequence text next (Sequence prefix body)
         };
  parseAlternative :: String -> Int -> Parsed;
  parseAlternative text offset =
    case parseSequence text offset Empty of {
      ParseError message -> ParseError message;
      Parsed left next ->
        if (at text next /= 124)
        then Parsed left next
        else case parseAlternative text (next + 1) of {
               ParseError message -> ParseError message;
               Parsed right after -> Parsed (Alternative left right) after
             }
    };
  -- Assembly keeps consecutive slots, including the back edge of each
  -- retained repetition. It fills each slot exactly once. The table accepts
  -- pairs in any order and freezes the cells once, shared by all lookups.
  fillInstructions :: forall s a. STArray s a -> [(Int, a)] -> ST s ();
  fillInstructions slots entries =
    case entries of {
      [] -> stReturn ();
      (index, value) : rest ->
        stBind (writeSTArray slots index value) (\_ -> fillInstructions slots rest)
    };
  instructionTable :: forall a. Int -> [(Int, a)] -> Instructions a;
  instructionTable size entries =
    runST (stBind (newSTArray size (panic "unfilled regular-expression instruction"))
      (\slots -> stBind (fillInstructions slots entries)
        (\_ -> stBind (freezeSTArray slots) (\read -> stReturn (Instructions read)))));
  instructionAt :: forall a. Instructions a -> Int -> a;
  instructionAt (Instructions read) index = read index;
  emit :: Instruction -> Build -> (Int, Build);
  emit instruction (Build next code) =
    let { after = next + 1 } in seq after (next, Build after ((next, instruction) : code));
  assemble :: Pattern -> Int -> Build -> (Int, Build);
  assemble pattern continuation state =
    case pattern of {
      Empty -> (continuation, state);
      Character set -> emit (Consume set continuation) state;
      Begin -> emit (AtBegin continuation) state;
      End -> emit (AtEnd continuation) state;
      Sequence first second ->
        case assemble second continuation state of {
          (next, after) -> assemble first next after
        };
      Alternative first second ->
        case assemble second continuation state of {
          (right, afterRight) ->
            case assemble first continuation afterRight of {
              (left, afterLeft) -> emit (Fork left right) afterLeft
            }
        };
      Repeat body minimum maximum ->
        if (minimum > 0)
        then case assemble (Repeat body (minimum - 1) (mapMaybe (\n -> (n - 1)) maximum))
                    continuation
                    state of {
               (next, after) -> assemble body next after
             }
        else case maximum of {
               Just remaining ->
                 if (remaining == 0)
                 then (continuation, state)
                 else case assemble (Repeat body 0 (Just (remaining - 1))) continuation state of {
                        (next, after) ->
                          case assemble body next after of {
                            (first, final) -> emit (Fork first continuation) final
                          }
                      };
               Nothing ->
                 case state of {
                   Build loop code ->
                     case assemble body loop (Build (loop + 1) code) of {
                       (first, Build next final) ->
                         -- With no body instructions, the loop only re-enters
                         -- itself and takes the same exit twice. Drop its slot.
                         -- Even a zero-width assertion must keep its instruction.
                         -- The budget already charged the original pattern.
                         if first == loop && next == loop + 1
                         then (continuation, state)
                         else (loop, Build next ((loop, Loop first continuation) : final))
                     }
                 }
             }
    };
  compile :: String -> Either String Regex;
  compile text =
    case parseAlternative text 0 of {
      ParseError message -> Left message;
      Parsed pattern end ->
        if (end /= stringLength text)
        then Left ("unexpected closing group at character " ++ showInt end)
        else if (patternSize pattern >= 10000)
             then Left "regular expression exceeds compilation budget"
             else case assemble pattern 0 (Build 1 [(0, Accept)]) of {
                    (start, Build size code) -> Right (Regex start (instructionTable size code) (searchPlan pattern))
                  }
    };
  -- This bounds construction work as well as emitted states: an empty body costs
  -- one unit so nested bounded empty repetitions cannot bypass the budget.
  patternSize :: Pattern -> Int;
  patternSize pattern =
    minInt 10000
      (case pattern of {
         Empty -> 1;
         Sequence first second -> (patternSize first + patternSize second);
         Alternative first second -> ((1 + patternSize first) + patternSize second);
         Repeat body minimum maximum ->
           case maximum of {
             Nothing -> (((minimum + 1) * patternSize body) + 1);
             Just limit -> (((limit * patternSize body) + limit) - minimum)
           };
         _ -> 1
       });
  contains :: CharacterSet -> Int -> Bool;
  contains set code =
    case set of {
      AnyCharacter -> (code /= 10);
      Ranges inverted ranges ->
        let {
          present = listAny (\(low, high) -> ((code >= low) && (code <= high))) ranges
        } in
        if inverted then notBool present else present;
      Union parts -> listAny (\part -> contains part code) parts;
      Complement inner -> notBool (contains inner code)
    };
  -- These accelerators are compiled from the regular-expression structure.
  -- Equal-width alternatives have no competing end positions: the first
  -- accepting DFA transition is precisely the ordered NFA's leftmost match.
  -- Other expressions retain the ordered Thompson machine below.
  -- Force a compiled lookup table before storing it in the plan. The hot
  -- scanners can then read the same string directly on every iteration.
  searchPlan :: Pattern -> SearchPlan;
  searchPlan pattern =
    case fixedPlan pattern of {
      Just plan -> plan;
      Nothing -> case spanAlternatives pattern of {
        Just spans -> if safeSpans spans then let {
          table = spanDispatch spans
        } in seq table (SpanPlan table spans) else GeneralPlan;
        Nothing -> GeneralPlan
      }
    };
  fixedWords :: Pattern -> Maybe [[CharacterSet]];
  fixedWords pattern =
    case pattern of {
      Empty -> Just [[]];
      Character set -> Just [[set]];
      Sequence first second -> case fixedWords first of {
        Nothing -> Nothing;
        Just left -> case fixedWords second of {
          Nothing -> Nothing;
          Just right -> if listLength left * listLength right > 64 then Nothing
            else Just (listConcatMap (\prefix -> listMap (listAppend prefix) right) left)
        }
      };
      Alternative first second -> case fixedWords first of {
        Nothing -> Nothing;
        Just left -> case fixedWords second of {
          Nothing -> Nothing;
          Just right -> if listLength left + listLength right > 64 then Nothing
            else Just (listAppend left right)
        }
      };
      _ -> Nothing
    };
  boundaries :: CharacterSet -> [Int];
  boundaries set = case set of {
    AnyCharacter -> [10,11];
    Ranges _ ranges -> listConcatMap (\(low, high) -> [low, high + 1]) ranges;
    Union parts -> listConcatMap boundaries parts;
    Complement inner -> boundaries inner
  };
  -- Preserve signed ascending order for both scalar interval boundaries
  -- and DFA states, where -1 means acceptance. Equal states must have the
  -- same list representation regardless of the order of their transitions.
  orderedValues :: [Int] -> [Int];
  orderedValues values =
    case values of {
      [] -> [];
      [_] -> values;
      _ -> case splitInts values [] [] of {
             (as, bs) -> mergeDistinctInts (orderedValues as) (orderedValues bs)
           }
    };
  partitionPoints :: [CharacterSet] -> [Int];
  partitionPoints sets = orderedValues (listAppend [0,1114112] (listConcatMap boundaries sets));
  -- Check 128 once, then one representative of each remaining non-ASCII
  -- interval. Testing every duplicate can rescan an entire character class
  -- for each occurrence of its last ASCII member.
  asciiSet :: CharacterSet -> Bool;
  asciiSet set = let {
    later = listFilter (\code -> code > 128 && code < 1114112) (boundaries set)
  } in listAll (\code -> notBool (contains set code)) (128 : orderedValues later);
  disjointSets :: CharacterSet -> CharacterSet -> Bool;
  disjointSets first second = listAll
    (\code -> code >= 1114112 || notBool (contains first code && contains second code))
    (partitionPoints [first,second]);
  -- fixedPlan has checked a common positive width and at most 256 slots.
  -- The accepting sentinel is a transition result, never a table index.
  fixedInstructions :: [[CharacterSet]] -> Instructions (CharacterSet, Int);
  fixedInstructions words = let {
    width = listLength (listHead words);
    count = listLength words;
    row n word = let { base = n * width } in
      listZipWith (\index set -> (index, (set, if index + 1 == base + width then (-1) else index + 1)))
        (intRange base (base + width - 1)) word
  } in instructionTable (count * width) (listConcat (listZipWith row (intRange 0 (count - 1)) words));
  intervalIndex :: [Int] -> Int -> Int -> Int;
  intervalIndex points code index = case points of {
    [] -> index;
    boundary : rest -> if code < boundary then index else intervalIndex rest code (index + 1)
  };
  stateIndex :: [Int] -> [[Int]] -> Int -> Maybe Int;
  stateIndex state known index = case known of {
    [] -> Nothing;
    first : rest -> if eqInts state first then Just index else stateIndex state rest (index + 1)
  };
  fixedStep :: Instructions (CharacterSet, Int) -> [Int] -> Int -> [Int];
  fixedStep instructions active code = orderedValues (listConcatMap
    (\index -> case instructionAt instructions index of {
      (set, next) -> if contains set code then [next] else []
    }) active);
  fixedRow :: Instructions (CharacterSet, Int) -> [Int] -> [Int] -> [Int] -> [[Int]] ->
              [Int] -> Maybe ([[Int]], [Int]);
  fixedRow instructions starts state alphabet known row = case alphabet of {
    [] -> Just (known, listReverse row);
    character : rest -> let {
      next = fixedStep instructions (listAppend starts state) character
    } in if elemInt (-1) next
      then fixedRow instructions starts state rest known (0 : row)
      else case stateIndex next known 0 of {
        Just index -> fixedRow instructions starts state rest known (index + 1 : row);
        -- Keep every encoded transition in ASCII, including the state + 1
        -- representation; larger automata retain the general matcher.
        Nothing -> if listLength known >= 127 then Nothing
          else fixedRow instructions starts state rest (listSnoc known next) (listLength known + 1 : row)
      }
  };
  fixedRows :: Instructions (CharacterSet, Int) -> [Int] -> [Int] -> [Int] -> Int -> [[Int]] ->
               [String] -> Maybe String;
  fixedRows instructions starts alphabet columns index known rows =
    if index == listLength known
    then let { table = concatStringList (listReverse rows) } in seq table (Just table)
    else case fixedRow instructions starts (listIndex known index) alphabet known [] of {
      Nothing -> Nothing;
      -- Determinize one representative per character interval, then expand its
      -- row to direct ASCII columns. At most 127 * 128 bytes per table avoid a
      -- second dependent alphabet lookup in every subject-character step.
      Just (expanded, row) -> let {
        encoded = concatMapString stringFromCode row;
        direct = concatMapString (\column -> stringFromCode (stringCodeAt encoded column)) columns
      } in fixedRows instructions starts alphabet columns (index + 1) expanded (direct : rows)
    };
  fixedPlan :: Pattern -> Maybe SearchPlan;
  fixedPlan pattern = case fixedWords pattern of {
    Nothing -> Nothing;
    Just words -> let {
      width = listLength (listHead words);
      sets = listConcat words
    } in if width <= 0 || width > 64 || listLength sets > 256 ||
      notBool (listAll (\word -> listLength word == width) words) || notBool (listAll asciiSet sets)
      then Nothing
      else let {
        points = orderedValues (listAppend [0] (listFilter (\n -> n > 0 && n < 128)
          (listConcatMap boundaries sets)));
        columns = listMap (\code -> intervalIndex (listTail points) code 0) (intRange 0 127);
        starts = listMap (\n -> n * width) (intRange 0 (listLength words - 1))
      } in case fixedRows (fixedInstructions words) starts points columns 0 [[]] [] of {
        Nothing -> Nothing;
        Just table ->
          if width < 2 then Just (FixedPlan width table)
          else case fixedRows (fixedInstructions (listMap listReverse words)) [] points columns 0 [[],starts] [] of {
            Nothing -> Just (FixedPlan width table);
            Just backward -> let {
              shifts = concatMapString (\code -> stringFromCode (fixedShift words width code)) (intRange 0 127)
            } in seq shifts (Just (SkipPlan width table backward shifts))
          }
      }
  };
  -- One bad-character table serves every equal-width alternative. Its shift
  -- is the minimum licensed by any alternative, so no possible start is
  -- skipped. The last position is excluded, as in Horspool's rule.
  fixedShift :: [[CharacterSet]] -> Int -> Int -> Int;
  fixedShift words width code = listFoldlStrict
    (\shift word -> listFoldlStrict (\current (index, set) ->
      if contains set code then minInt current (width - index - 1) else current)
      shift (listZip (intRange 0 (width - 2)) (listTake (width - 1) word))) width words;
  -- Flatten only concatenation; nullable/ambiguous regex operators are never
  -- discarded. The delimiter path requires a body/suffix partition, so there
  -- is exactly one possible end for each start and no greedy backtracking.
  sequenceParts :: Pattern -> [Pattern];
  sequenceParts pattern = case pattern of {
    Empty -> [];
    Sequence left right -> listAppend (sequenceParts left) (sequenceParts right);
    _ -> [pattern]
  };
  spanAlternative :: Pattern -> Maybe Span;
  spanAlternative pattern = case sequenceParts pattern of {
    [Character set] -> Just (Single set);
    [Character prefix, Repeat (Character body) minimum Nothing, Character suffix] ->
      if minimum <= 1 && disjointSets body suffix
      then Just (Delimited prefix minimum body (asciiMembership body) suffix (asciiMembership suffix)) else Nothing;
    [Character prefix, Character required, Repeat (Character body) 0 Nothing, Character suffix] ->
      if sameSet required body && disjointSets body suffix
      then Just (Delimited prefix 1 body (asciiMembership body) suffix (asciiMembership suffix)) else Nothing;
    _ -> Nothing
  };
  sameSet :: CharacterSet -> CharacterSet -> Bool;
  sameSet first second = listAll (\code -> code >= 1114112 || contains first code == contains second code)
    (partitionPoints [first,second]);
  spanAlternatives :: Pattern -> Maybe [Span];
  spanAlternatives pattern = case pattern of {
    Alternative first second -> case spanAlternatives first of {
      Nothing -> Nothing;
      Just left -> case spanAlternatives second of {
        Nothing -> Nothing;
        Just right -> if listLength left + listLength right > 64 then Nothing else Just (listAppend left right)
      }
    };
    _ -> mapMaybe (\span -> [span]) (spanAlternative pattern)
  };
  spanPrefix :: Span -> CharacterSet;
  spanPrefix span = case span of { Single set -> set; Delimited prefix _ _ _ _ _ -> prefix };
  safeSpans :: [Span] -> Bool;
  safeSpans spans = listLength spans <= 64 && safeSpanPairs spans spans;
  safeSpanPairs :: [Span] -> [Span] -> Bool;
  safeSpanPairs all remaining = case remaining of {
    [] -> True;
    first : rest -> listAll (\second -> disjointSets (spanPrefix first) (spanPrefix second)) rest &&
      (case first of {
        Single _ -> True;
        Delimited prefix _ body _ _ _ -> listAll (\other ->
          sameSet prefix (spanPrefix other) || disjointSets body (spanPrefix other)) all
      }) && safeSpanPairs all rest
  };
  asciiMembership :: CharacterSet -> String;
  asciiMembership set = concatMapString (\code -> stringFromCode (if contains set code then 1 else 0))
    (intRange 0 127);
  spanOrdinal :: [Span] -> Int -> Int -> Int;
  spanOrdinal spans code index = case spans of {
    [] -> 0;
    span : rest -> if contains (spanPrefix span) code then index else spanOrdinal rest code (index + 1)
  };
  spanDispatch :: [Span] -> String;
  -- Disjoint prefixes let one ASCII lookup choose an alternative without
  -- allocating a predicate closure for every input character. Non-ASCII
  -- scalars still use the original character-set predicates, at scalar offsets.
  spanDispatch spans = concatMapString (\code -> stringFromCode (spanOrdinal spans code 1)) (intRange 0 127);
  spanAt :: String -> [Span] -> Int -> Maybe Span;
  spanAt dispatch spans code =
    if code < 128 then let { index = stringCodeAt dispatch code } in
      if index == 0 then Nothing else Just (listIndex spans (index - 1))
    else listFind (\span -> contains (spanPrefix span) code) spans;
  scanFixed :: String -> String -> Int -> Int -> Int -> Int;
  scanFixed table subject size offset state =
    if offset >= size then (-1) else let {
      character = stringCodeAt subject offset;
      next = if character >= 128 then 1 else stringCodeAt table
        (state * 128 + character)
    } in if next == 0 then offset + 1 else scanFixed table subject size (offset + 1) (next - 1);
  countFixed :: String -> String -> Int -> Int -> Int -> Int -> Int;
  countFixed table subject size offset state count =
    if offset >= size then count else let {
      character = stringCodeAt subject offset;
      next = if character >= 128 then 1 else stringCodeAt table
        (state * 128 + character);
      total = if next == 0 then count + 1 else count
    } in seq total (countFixed table subject size (offset + 1)
      (if next == 0 then 0 else next - 1) total);
  -- The reverse DFA is anchored: it does not inject fresh starts. Row zero is
  -- the dead state, row one its initial state; transition zero accepts. A
  -- failed match returns the remaining width, recording exact comparison work.
  backwardMatch :: String -> String -> Int -> Int -> Int -> Int;
  backwardMatch table subject offset state remaining =
    if remaining <= 0 then 0 else let {
      character = stringCodeAt subject offset;
      next = if character >= 128 then 1 else stringCodeAt table
        (state * 128 + character)
    } in if next == 0 then 0 else if next == 1 then remaining
      else backwardMatch table subject (offset - 1) (next - 1) (remaining - 1);
  backwardFirst :: String -> String -> Int -> Int -> Int -> Int;
  backwardFirst table subject end width character = let {
    next = if character >= 128 then 1 else stringCodeAt table (128 + character)
  } in if next == 0 then 0 else if next == 1 then width
    else backwardMatch table subject (end - 1) (next - 1) (width - 1);
  -- Adversarial subjects can defeat a bad-character heuristic. Charge both
  -- subject/table reads for every reverse comparison and the shift-table read
  -- against the two reads a forward DFA would spend per advanced scalar.
  -- A capped credit balance permits only bounded excess work before resuming
  -- the forward DFA at the next unexamined start. Accepting matches advance a
  -- full positive width, so resetting their credit also retains linear work.
  -- Credits and counters are forced on every iteration.
  scanSkip :: Int -> String -> String -> String -> String -> Int -> Int -> Int -> Int;
  scanSkip width forward backward shifts subject size end credit =
    if end >= size then (-1) else let {
      character = stringCodeAt subject end;
      -- Keep this small reverse-entry expression in the scanning worker so
      -- its already-forced subject/end facts survive the first backward step.
      remaining = let {
        reverseNext = if character >= 128 then 1 else stringCodeAt backward (128 + character)
      } in if reverseNext == 0 then 0 else if reverseNext == 1 then width
        else backwardMatch backward subject (end - 1) (reverseNext - 1) (width - 1)
    } in if remaining == 0 then end + 1 else let { cap = 2 * width } in
      -- min first demands its cap, then the credit expression demands credit
      -- before shift. Keep that order explicit, and construct the next offset
      -- only after balance is known, avoiding deferred arithmetic each step.
      seq cap (seq credit (let {
        shift = if character >= 128 then width else stringCodeAt shifts character
      } in seq shift (let {
        raw = credit + 2 * shift - (2 * (width - remaining + 1) + 1)
      } in seq raw (let { balance = minInt cap raw } in seq balance (let { next = end + shift } in if balance < 0
        then scanFixed forward subject size (next - width + 1) 0
        else scanSkip width forward backward shifts subject size next balance)))));
  countSkip :: Int -> String -> String -> String -> String -> Int -> Int -> Int -> Int -> Int;
  countSkip width forward backward shifts subject size end credit count =
    if end >= size then count else let {
      character = stringCodeAt subject end;
      -- Keep this small reverse-entry expression in the scanning worker so
      -- its already-forced subject/end facts survive the first backward step.
      remaining = let {
        reverseNext = if character >= 128 then 1 else stringCodeAt backward (128 + character)
      } in if reverseNext == 0 then 0 else if reverseNext == 1 then width
        else backwardMatch backward subject (end - 1) (reverseNext - 1) (width - 1)
    } in if remaining == 0 then let { total = count + 1 } in
      seq total (countSkip width forward backward shifts subject size (end + width) (2 * width) total)
    else let { cap = 2 * width } in seq cap (seq credit (let {
      shift = if character >= 128 then width else stringCodeAt shifts character
    } in seq shift (let {
      raw = credit + 2 * shift - (2 * (width - remaining + 1) + 1)
    } in seq raw (let { balance = minInt cap raw } in seq balance (let { next = end + shift } in if balance < 0
      then countFixed forward subject size (next - width + 1) 0 count
      else countSkip width forward backward shifts subject size next balance count)))));
  spanBodyEnd :: CharacterSet -> String -> String -> Int -> Int -> Int;
  spanBodyEnd body membership subject size offset =
    if offset >= size then offset else let { code = stringCodeAt subject offset } in
      if (if code < 128 then stringCodeAt membership code /= 0 else contains body code)
      then spanBodyEnd body membership subject size (offset + 1) else offset;
  scanSpans :: String -> [Span] -> String -> Int -> Int -> Maybe (Int, Int);
  scanSpans dispatch spans subject size offset =
    if offset >= size then Nothing else case spanAt dispatch spans (stringCodeAt subject offset) of {
      Nothing -> scanSpans dispatch spans subject size (offset + 1);
      Just (Single _) -> Just (offset, offset + 1);
      Just (Delimited _ minimum body membership suffix suffixMembership) -> let {
        end = spanBodyEnd body membership subject size (offset + 1)
      } in if end < size && end - offset - 1 >= minimum &&
           (let { code = stringCodeAt subject end } in
            if code < 128 then stringCodeAt suffixMembership code /= 0 else contains suffix code)
        then Just (offset, end + 1) else scanSpans dispatch spans subject size end
    };
  -- Each closure visits a sparse subset of nonnegative instruction IDs.
  -- Keep a single 64-bit word until two distinct blocks are reached. A
  -- split tests one bit where those blocks differ. Each side agrees
  -- on that bit, so it cannot be tested again on this path. At most eight
  -- bits distinguish all blocks within the compilation budget.
  data Visits = Unvisited | VisitWord !Int !Int | VisitSplit !Int !Visits !Visits;
  -- A successful insertion always has at least one bit. The empty result
  -- signals a duplicate so a repeated Loop can take its continuation at
  -- the current priority without allocating a wrapper on every branch.
  markBlock :: Int -> Int -> Visits -> Visits;
  markBlock block bit seen =
    case seen of {
      Unvisited -> VisitWord block bit;
      VisitWord previous bits ->
        if block == previous
        then if andInt bits bit /= 0
             then Unvisited
             else VisitWord block (orInt bits bit)
        else let {
               different = xorInt block previous;
               mask = andInt different (0 - different);
               added = VisitWord block bit
             } in if andInt block mask == 0
                  then VisitSplit mask added seen
                  else VisitSplit mask seen added;
      VisitSplit mask low high ->
        if andInt block mask == 0
        then case markBlock block bit low of {
               Unvisited -> Unvisited;
               marked -> VisitSplit mask marked high
             }
        else case markBlock block bit high of {
               Unvisited -> Unvisited;
               marked -> VisitSplit mask low marked
             }
    };
  closure :: Instructions Instruction ->
             Int ->
             Int ->
             [Thread] ->
             Visits -> [Thread] -> ([Thread], Visits, Maybe (Int, Int));
  -- Returning to a repetition without consuming a character terminates that
  -- iteration at its current priority, before alternatives still on the stack.
  closure code size offset pending seen ready =
    case pending of {
      [] -> (listReverse ready, seen, Nothing);
      Thread instruction start : rest ->
        case markBlock (unsignedShiftRInt instruction 6) (shiftLInt 1 (andInt instruction 63)) seen of {
          Unvisited -> case instructionAt code instruction of {
            Loop body next -> closure code size offset (Thread next start : rest) seen ready;
            _ -> closure code size offset rest seen ready
          };
          visited -> case instructionAt code instruction of {
            Accept -> (listReverse ready, visited, Just (start, offset));
            Consume set next ->
              closure code size offset rest visited (Thread instruction start : ready);
            Fork first second ->
              closure code size offset
                (Thread first start : Thread second start : rest)
                visited
                ready;
            Loop first second ->
              closure code size offset
                (Thread first start : Thread second start : rest)
                visited
                ready;
            AtBegin next ->
              closure code size offset
                (if (offset == 0) then Thread next start : rest else rest)
                visited
                ready;
            AtEnd next ->
              closure code size offset
                (if (offset == size) then Thread next start : rest else rest)
                visited
                ready
          }
        }
    };
  advance :: Instructions Instruction -> Int -> [Thread] -> [Thread];
  advance code character threads =
    case threads of {
      [] -> [];
      Thread instruction start : rest ->
        case instructionAt code instruction of {
          Consume set next ->
            if contains set character
            then Thread next start : advance code character rest
            else advance code character rest;
          _ -> panic "invalid consuming regular-expression state"
        }
    };
  search :: Regex ->
            String -> Int -> Int -> [Thread] -> Maybe (Int, Int) -> Maybe (Int, Int);
  search regex subject size offset pending fallback =
    case regex of {
      Regex start code _ ->
        let {
          candidates =
            case fallback of {
              Nothing -> listSnoc pending (Thread start offset);
              Just result -> pending
            }
        } in
        case closure code size offset candidates Unvisited [] of {
          (ready, visited, accepted) ->
            let {
              best =
                case accepted of {
                  Nothing -> fallback;
                  Just result -> accepted
                };
              hasBest =
                case best of {
                  Nothing -> False;
                  Just _ -> True
                }
            } in
            if ((offset == size) || (listNull ready && hasBest))
            then best
            else search regex subject size (offset + 1)
                   (advance code (stringCodeAt subject offset) ready)
                   best
        }
    };
  find :: Regex -> String -> Int -> Maybe (Int, Int);
  find regex subject offset =
    if ((offset < 0) || (offset > stringLength subject))
    then Nothing
    else case regex of {
      Regex _ _ (FixedPlan width table) ->
        let { end = scanFixed table subject (stringLength subject) offset 0 } in
        if end < 0 then Nothing else Just (end - width, end);
      Regex _ _ (SkipPlan width forward backward shifts) ->
        let { end = scanSkip width forward backward shifts subject (stringLength subject)
          (offset + width - 1) (2 * width) } in
        if end < 0 then Nothing else Just (end - width, end);
      Regex _ _ (SpanPlan dispatch spans) -> scanSpans dispatch spans subject (stringLength subject) offset;
      Regex _ _ GeneralPlan -> search regex subject (stringLength subject) offset [] Nothing
    };
  countFrom :: Regex -> String -> Int -> Int -> Int;
  countFrom regex subject offset count =
    case find regex subject offset of {
      Nothing -> count;
      Just (start, end) ->
        let {
          total = (count + 1)
        } in
        seq total
          (if ((start == end) && (end == stringLength subject))
           then total
           else countFrom regex subject (if (start == end) then (end + 1) else end) total)
    };
  countMatches :: Regex -> String -> Int;
  countMatches regex subject = let { size = stringLength subject } in
    -- The original countFrom enters find's bounds check before inspecting the
    -- regex. Keep that demand order even when selecting a compiled fast plan.
    seq size (case regex of {
      Regex _ _ (FixedPlan _ table) -> countFixed table subject size 0 0 0;
      Regex _ _ (SkipPlan width forward backward shifts) ->
        countSkip width forward backward shifts subject size (width - 1) (2 * width) 0;
      _ -> countFrom regex subject 0 0
    });
  -- For dense short replacements, retaining each prefix until the last
  -- match keeps its slice thunk live across collections. Evaluate each
  -- slice and flush at most two pieces per match into bounded blocks.
  replacementBlockSize :: Int;
  replacementBlockSize = 512;
  finishBlocks :: [String] -> [String] -> String;
  finishBlocks pieces blocks = let { block = concatStringList (listReverse pieces) } in
    case blocks of {
      [] -> block;
      _ -> concatStringList (listReverse (block : blocks))
    };
  replaceFrom :: Regex -> String -> String -> Int -> Int -> Int -> [String] -> [String] -> String;
  replaceFrom regex replacement subject offset copied remaining pieces blocks =
    case find regex subject offset of {
      Nothing ->
        finishBlocks (if copied == stringLength subject then pieces
          else stringSlice subject copied (stringLength subject - copied) : pieces) blocks;
      Just (start, end) ->
        let {
          -- Preserve the scalar skipped after a zero-width match. Only the
          -- search offset advances past that scalar, never the copy cursor.
          searchFrom = if start == end then end + 1 else end;
          prefix = if start == copied then pieces else let {
            slice = stringSlice subject copied (start - copied)
          } in seq slice (slice : pieces);
          -- Keep unused replacements lazy, including for empty subjects.
          next = if stringLength replacement == 0 then prefix else replacement : prefix
        } in
        seq prefix (seq next (
          if start == end && end == stringLength subject
          then finishBlocks next blocks
          else if remaining == 1 then let {
            block = concatStringList (listReverse next)
          } in seq block (replaceFrom regex replacement subject searchFrom end
               replacementBlockSize [] (block : blocks))
          else replaceFrom regex replacement subject searchFrom end (remaining - 1) next blocks))
    };
  replaceAll :: Regex -> String -> String -> String;
  replaceAll regex replacement subject =
    -- At 128 UTF-8 bytes or more, sharing the replacement through the final
    -- join costs less space than copying it into every intermediate block.
    -- Each nonterminal match advances the search by at least one scalar.
    -- Do not demand the counter until the first match.
    let {
      limit = if stringUtf8Length replacement >= 128
        then stringLength subject + 1 else replacementBlockSize
    } in
    replaceFrom regex replacement subject 0 0 limit [] []
}
