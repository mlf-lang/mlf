-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Lexer where

import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.Unicode as U
import MLF.Primitive

data Token = Token String Int Int Int Int

data Cursor = Cursor Int Int Int

data Scanned = Scanned [Token] Token

tokenText :: Token -> String
tokenText (Token s _ _ _ _) = s

tokenLine :: Token -> Int
tokenLine (Token _ n _ _ _) = n

tokenColumn :: Token -> Int
tokenColumn (Token _ _ n _ _) = n

tokenEndLine :: Token -> Int
tokenEndLine (Token _ _ _ n _) = n

tokenEndColumn :: Token -> Int
tokenEndColumn (Token _ _ _ _ n) = n

cursorIndex :: Cursor -> Int
cursorIndex (Cursor n _ _) = n

advance :: Int -> Cursor -> Cursor
advance c (Cursor i l n) =
  let nextIndex = (i + 1)
   in let nextLine = if (c == 10) then (l + 1) else l
       in let nextColumn = if (c == 10) then 1 else if (c == 9) then ((n + 8) - ((n - 1) % 8)) else (n + 1)
           in seq nextIndex (seq nextLine (seq nextColumn (Cursor nextIndex nextLine nextColumn)))

lexError :: String -> Cursor -> String -> String
lexError file (Cursor _ line column) message =
  (file ++ (":" ++ (showInt line ++ (":" ++ (showInt column ++ (": " ++ message))))))

codeAt :: String -> Int -> Int -> Int
codeAt source size i = if (i < size) then stringCodeAt source i else (-1)

isDigit :: Int -> Bool
isDigit c = ((c >= 48) && (c <= 57))

isHexDigit :: Int -> Bool
isHexDigit c = (isDigit c || (((c >= 65) && (c <= 70)) || ((c >= 97) && (c <= 102))))

isIdentChar :: Int -> Bool
isIdentChar c = (U.isAlphaNum c || ((c == 95) || (c == 39)))

isOperator :: Int -> Bool
-- This finite alphabet is independent of source size. Direct dispatch avoids
-- repeated linear searches for each scanned character.
isOperator c = case c of
  33 -> True
  35 -> True
  36 -> True
  37 -> True
  38 -> True
  42 -> True
  43 -> True
  45 -> True
  46 -> True
  47 -> True
  58 -> True
  60 -> True
  61 -> True
  62 -> True
  63 -> True
  64 -> True
  92 -> True
  94 -> True
  124 -> True
  126 -> True
  _ -> False

starts :: String -> Int -> Int -> Int -> Bool
starts source size i c = (codeAt source size i == c)

skipLine :: String -> Int -> Cursor -> Cursor
skipLine source size cursor =
  let i = cursorIndex cursor
   in if ((i >= size) || (codeAt source size i == 10))
        then cursor
        else skipLine source size (advance (codeAt source size i) cursor)

skipComment :: String -> String -> Int -> Int -> Cursor -> Either String Cursor
skipComment file source size depth cursor =
  case skipCommentPartial False file source size depth cursor of
    Left err -> Left err
    Right Nothing -> Left (lexError file cursor "unterminated comment")
    Right (Just end) -> Right end

skipCommentPartial :: Bool -> String -> String -> Int -> Int -> Cursor -> Either String (Maybe Cursor)
skipCommentPartial isPartial file source size depth cursor =
  let i = cursorIndex cursor
   in if (i >= size)
        then if isPartial then Right Nothing else Left (lexError file cursor "unterminated comment")
        else
          if isPartial && i + 1 >= size && (stringCodeAt source i == 123 || stringCodeAt source i == 45)
            then Right Nothing
            else
              if (starts source size i 123 && starts source size (i + 1) 45)
                then
                  let nextDepth = (depth + 1)
                   in seq
                        nextDepth
                        (skipCommentPartial isPartial file source size nextDepth (advance 45 (advance 123 cursor)))
                else
                  if (starts source size i 45 && starts source size (i + 1) 125)
                    then
                      let next = advance 125 (advance 45 cursor)
                       in if (depth == 1)
                            then Right (Just next)
                            else
                              let nextDepth = (depth - 1)
                               in seq nextDepth (skipCommentPartial isPartial file source size nextDepth next)
                    else skipCommentPartial isPartial file source size depth (advance (codeAt source size i) cursor)

skipWhite :: String -> String -> Int -> Cursor -> Either String Cursor
skipWhite file source size cursor =
  skipWhiteFrom (cursorIndex cursor /= 0) file source size cursor

-- A fast scan can consume leading spaces before handing off a comment.
-- The prologue boundary distinguishes that case from a late declaration.
skipWhiteFrom checkPosition file source size cursor =
  skipWhiteFromCached checkPosition Nothing file source size cursor

skipWhiteFromCached :: Bool -> Maybe SourcePrologue -> String -> String -> Int -> Cursor -> Either String Cursor
skipWhiteFromCached checkPosition cached file source size cursor =
  let getPrologue =
        case cached of
          Just prologue -> Right prologue
          Nothing -> inspectPrologue file source
      i = cursorIndex cursor
   in if (i >= size)
        then Right cursor
        else
          if U.isSpace (codeAt source size i)
            then skipWhiteFromCached checkPosition cached file source size (advance (codeAt source size i) cursor)
            else
              if (starts source size i 45 && starts source size (i + 1) 45)
                then
                  let end = skipLine source size cursor
                      start =
                        cursorIndex
                          ( consumeWhile
                              (\c -> U.isSpace c && c /= 10)
                              source
                              size
                              (advance 45 (advance 45 cursor))
                          )
                   in if checkPosition && textStartsAt source start "mlf:syntax"
                        then do
                          prologue@(SourcePrologue _ _ boundary) <- getPrologue
                          when
                            (i >= cursorIndex boundary)
                            (Left (lexError file cursor "source syntax marker must occur in the prologue"))
                          skipWhiteFromCached checkPosition (Just prologue) file source size end
                        else skipWhiteFromCached checkPosition cached file source size end
                else
                  if (starts source size i 123 && starts source size (i + 1) 45)
                    then do
                      next <- skipComment file source size 1 (advance 45 (advance 123 cursor))
                      if checkPosition
                        && starts source size (i + 2) 35
                        && not (isGuestSkippablePragma source i (cursorIndex next))
                        then do
                          prologue@(SourcePrologue selected _ boundary) <- getPrologue
                          when
                            (i >= cursorIndex boundary && maybe True isMlfHaskellSyntax selected)
                            (Left (lexError file cursor "source pragma must occur in the prologue"))
                          skipWhiteFromCached checkPosition (Just prologue) file source size next
                        else skipWhiteFromCached checkPosition cached file source size next
                    else Right cursor

consumeWhile :: (Int -> Bool) -> String -> Int -> Cursor -> Cursor
consumeWhile predicate source size cursor =
  let i = cursorIndex cursor
   in if ((i < size) && predicate (codeAt source size i))
        then consumeWhile predicate source size (advance (codeAt source size i) cursor)
        else cursor

scanQuoted :: String -> String -> Int -> Cursor -> Either String Cursor
scanQuoted file source size cursor =
  let i = cursorIndex cursor
   in if (i >= size)
        then Left (lexError file cursor "unterminated string")
        else
          if starts source size i 34
            then Right (advance 34 cursor)
            else
              if starts source size i 92
                then
                  let next = advance 92 cursor
                   in let j = cursorIndex next
                       in if (j >= size)
                            then Left (lexError file next "unterminated string escape")
                            else
                              if U.isSpace (codeAt source size j)
                                then
                                  let gap = consumeWhile U.isSpace source size next
                                   in if starts source size (cursorIndex gap) 92
                                        then scanQuoted file source size (advance 92 gap)
                                        else Left (lexError file gap "string gap must end with backslash")
                                else scanQuoted file source size (advance (codeAt source size j) next)
                else
                  if (codeAt source size i <= 26)
                    then Left (lexError file cursor "unescaped control character in string")
                    else scanQuoted file source size (advance (codeAt source size i) cursor)

-- Source scanning consumes complete control/numeric/gap escapes. The opaque
-- IR/metadata scanner above retains its existing grammar and representation.
scanSourceQuoted :: String -> String -> Int -> Cursor -> Either String Cursor
scanSourceQuoted file source size cursor@(Cursor start line column) =
  -- Every printable scalar and every non-gap escape advances one column
  -- per source character. Only gaps can contain a tab or a newline.
  -- Force line then column once on the first step, matching advance, while
  -- keeping zero-step outcomes lazy in the outer Either.
  let position i = if i == start then cursor else Cursor i line (column + (i - start))
      step i next = if i == start then seq line (seq column (loop next)) else loop next
      loop i =
        if i >= size
          then Left (lexError file (position i) "unterminated string")
          else
            let c = stringCodeAt source i
             in if c == 34
                  then Right (advance c (position i))
                  else
                    if c == 92
                      then case sourceEscapeCode source (i + 1) size of
                        Left error -> Left (lexError file (position i) error)
                        Right (_, next) ->
                          if sourceGapSpace (stringCodeAt source (i + 1))
                            then scanSourceQuoted file source size (advanceSourceTo source next (position i))
                            else step i next
                      else
                        if not (U.isPrint c)
                          then Left (lexError file (position i) "unescaped non-printable character in source string")
                          else step i (i + 1)
   in loop start

advanceSourceTo :: String -> Int -> Cursor -> Cursor
advanceSourceTo source end cursor =
  if cursorIndex cursor >= end
    then cursor
    else advanceSourceTo source end (advance (stringCodeAt source (cursorIndex cursor)) cursor)

-- Identifier, number and operator characters always advance one source
-- column. Keep only the scalar index while scanning an uninterrupted run.
consumeRun predicate source size (Cursor start line column) =
  let endAt i = if i < size && predicate (stringCodeAt source i) then endAt (i + 1) else i
      end = endAt start
      lastColumn = column + (end - start)
   in seq end (seq lastColumn (Cursor end line lastColumn))

scanNumber :: String -> Int -> Cursor -> Cursor
scanNumber source size cursor =
  let i = cursorIndex cursor
   in if ( starts source size i 48
             && (starts source size (i + 1) 120 || starts source size (i + 1) 88)
         )
        then
          consumeRun
            isHexDigit
            source
            size
            (advance (codeAt source size (i + 1)) (advance 48 cursor))
        else
          if ( starts source size i 48
                 && (starts source size (i + 1) 111 || starts source size (i + 1) 79)
             )
            then
              consumeRun
                (\c -> ((c >= 48) && (c <= 55)))
                source
                size
                (advance (codeAt source size (i + 1)) (advance 48 cursor))
            else
              let digits = consumeRun isDigit source size cursor
               in let j = cursorIndex digits
                   in let fraction =
                            if (starts source size j 46 && isDigit (codeAt source size (j + 1)))
                              then consumeRun isDigit source size (advance 46 digits)
                              else digits
                       in let k = cursorIndex fraction
                           in if (starts source size k 101 || starts source size k 69)
                                then
                                  let exponent = advance (codeAt source size k) fraction
                                   in let q = cursorIndex exponent
                                       in let signed =
                                                if (starts source size q 43 || starts source size q 45)
                                                  then advance (codeAt source size q) exponent
                                                  else exponent
                                           in if isDigit (codeAt source size (cursorIndex signed))
                                                then consumeRun isDigit source size signed
                                                else fraction
                                else fraction

-- Every one-scalar ASCII token can share its immutable spelling.
singleAsciiTokens :: V.IndexVec Int String
singleAsciiTokens = V.fromList (map stringFromCode (range 0 127))

tokenSpelling source i end code =
  if end - i == 1 && code >= 0 && code < 128
    then V.at singleAsciiTokens (V.fromInt code)
    else stringSlice source i (end - i)

scanTokens :: String -> String -> Either String Scanned
scanTokens file source = scanMore file source (stringLength source) (Cursor 0 1 1)

scanSourceTokens :: String -> String -> Either String Scanned
scanSourceTokens file source = scanMoreWith scanSourceQuoted file source (stringLength source) (Cursor 0 1 1)

scanMore :: String -> String -> Int -> Cursor -> Either String Scanned
scanMore = scanMoreWith scanQuoted

sharedSpelling source start end first known =
  let width = end - start
      matches name position =
        if position >= width
          then True
          else
            stringCodeAt name position == stringCodeAt source (start + position) && matches name (position + 1)
      key = (width - 2) * 128 + first
      fresh = tokenSpelling source start end first
      store = seq fresh (fresh, IM.insert key fresh known)
   in if width < 2 || width > 32 || first < 65 || first > 122
        then (fresh, known)
        else case IM.lookup key known of
          Just name -> if matches name 0 then (name, known) else store
          Nothing -> store

-- A scanner consumer chooses how to collect ordinary ASCII words, decimal
-- tokens, punctuation and the full lexer branch. The public raw scanner
-- retains its lazy token list, including an explicitly supplied prefix.
data TokenOutput h
  = TokenOutput
      (Int -> Token -> h -> h)
      (Int -> Token -> h -> h)
      (Token -> h -> h)
      (Token -> h -> h)
      (h -> Token -> Either String Scanned)

rawTokenOutput =
  TokenOutput
    (\_ -> (:))
    (\_ -> (:))
    (:)
    (:)
    (\seen end -> Right (Scanned (reverse seen) end))

-- Fast lowercase words and single punctuation have no shared-grammar
-- lookahead. A plain decimal needs it only before a letter or dot. Other
-- tokens retain the full spelling and neighbor checks. Lexing reaches EOF
-- first, so a later scanner failure still takes precedence.
data SharedTokenHistory
  = NoSharedTokens
  | PlainSharedToken Token SharedTokenHistory
  | CheckedSharedToken Token SharedTokenHistory
  | CapitalSharedToken Token SharedTokenHistory
  | PossibleLayoutWord Token SharedTokenHistory

data SharedTokenChecks = NoSharedChecks | SharedTokenCheck Token [Token] SharedTokenChecks

scanValidatedSharedTokens = scanSharedWithLayout (\tokens end _ -> Right (Scanned tokens end))

sharedLayoutKeyword text = case stringLength text of
  2 -> eqString text "of" || eqString text "do"
  3 -> eqString text "let"
  5 -> eqString text "where"
  _ -> False

scanSharedWithLayout complete file source =
  let word first =
        if first == 100 || first == 108 || first == 111 || first == 119
          then PossibleLayoutWord
          else
            if first >= 97 && first <= 122
              then PlainSharedToken
              else if first >= 65 && first <= 90 then CapitalSharedToken else CheckedSharedToken
      number next = if sharedIdentifierFirst next || next == 46 then CheckedSharedToken else PlainSharedToken
      validate todo = case todo of
        NoSharedChecks -> Right ()
        SharedTokenCheck token following rest -> case validateSharedAt file token following of
          Left err -> Left err
          Right _ -> validate rest
      -- Reverse the scanner's history once. Each deferred check sees its real
      -- following tokens, and validation still visits them in source order.
      -- During reversal the following token is already available. Only a
      -- keyword can open an implicit block. Full-scanner tokens can follow
      -- comments or tabs and must be checked as well.
      braced token following rest =
        if sharedLayoutKeyword (tokenText token)
          then case following of
            next : _ -> eqString (tokenText next) "{" && rest
            [] -> False
          else rest
      finish end history ordered checks blocks = case history of
        NoSharedTokens -> do validate checks; complete ordered end blocks
        PlainSharedToken token rest -> finish end rest (token : ordered) checks blocks
        PossibleLayoutWord token rest -> finish end rest (token : ordered) checks (braced token ordered blocks)
        -- Only a token from the full-check branch can start with a dot.
        -- While reversing it, schedule a preceding capital's qualification
        -- check before this token's own check.
        CheckedSharedToken token rest ->
          let following = token : ordered
              pending = SharedTokenCheck token ordered checks
              explicit = braced token ordered blocks
           in case rest of
                CapitalSharedToken prefix more ->
                  let name = tokenText token
                      startsDot = stringLength name > 0 && stringCodeAt name 0 == 46
                   in finish
                        end
                        more
                        (prefix : following)
                        (if startsDot then SharedTokenCheck prefix following pending else pending)
                        explicit
                _ -> finish end rest following pending explicit
        CapitalSharedToken token rest -> finish end rest (token : ordered) checks blocks
      output =
        TokenOutput
          word
          number
          PlainSharedToken
          CheckedSharedToken
          (\history end -> finish end history [] NoSharedChecks True)
   in collectTokensWith output scanSourceQuoted file source (stringLength source) IM.empty NoSharedTokens (Cursor 0 1 1)

scanMoreWith ::
  (String -> String -> Int -> Cursor -> Either String Cursor) ->
  String ->
  String ->
  Int ->
  Cursor ->
  Either String Scanned
scanMoreWith quoted file source size = collectTokens quoted file source size IM.empty []

-- Plain ASCII tokens and whitespace remain on the same indexed input.
-- Fall back at comments, quoted forms, numeric prefixes or a Unicode
-- continuation, where the full lexer owns the decision and diagnostic.
collectTokens = collectTokensWith rawTokenOutput

collectTokensWith output = collectTokenRuns False output

collectFullToken = collectFullTokenWith rawTokenOutput

collectFullTokenWith output = collectTokenRuns True output

-- A fast run returns its cursor and history before the full scanner consumes
-- the next token. Alternating scanner paths therefore uses one driver frame.
collectTokenRuns ::
  forall h.
  Bool ->
  TokenOutput h ->
  (String -> String -> Int -> Cursor -> Either String Cursor) ->
  String ->
  String ->
  Int ->
  IntMap String ->
  h ->
  Cursor ->
  Either String Scanned
collectTokenRuns fullFirst (TokenOutput word number punctuation save finish) quoted file source size table tokens initial =
  let letter c = (c >= 65 && c <= 90) || (c >= 97 && c <= 122) || c == 95 || c == 39
      identEnd i =
        if i >= size
          then i
          else
            let c = stringCodeAt source i
             in if letter c || isDigit c then identEnd (i + 1) else i
      digitsEnd i = if i < size && isDigit (stringCodeAt source i) then digitsEnd (i + 1) else i
      -- The scanner supplies the scalar separately so a word or decimal
      -- consumer receives all its arguments directly at each token.
      punctuationAt _ token seen = punctuation token seen
      loop i line column known seen =
        if i >= size
          then (known, (seen, Cursor i line column))
          else
            let c = stringCodeAt source i
                next = i + 1
                slow = (known, (seen, Cursor i line column))
                emit save scalar end names spelling =
                  let lastColumn = column + (end - i)
                      token = Token spelling line column line lastColumn
                      more = save scalar token seen
                   in seq lastColumn (seq more (loop end line lastColumn names more))
                found end = case sharedSpelling source i end c known of (spelling, names) -> emit word c end names spelling
                decimal =
                  let end = digitsEnd next; after = codeAt source size end
                   in if after
                        == 46
                        || after
                        == 69
                        || after
                        == 101
                        || (c == 48 && end == next && (after == 88 || after == 120 || after == 79 || after == 111))
                        then slow
                        else emit number after end known (tokenSpelling source i end c)
                -- Dispatch supplies the immutable spelling directly. Only an opening
                -- brace needs lookahead, since it can introduce a block comment.
                punct spelling = emit punctuationAt c next known spelling
             in if c == 32
                  then let colNext = column + 1 in seq colNext (loop next line colNext known seen)
                  else
                    if c == 10
                      then let rowNext = line + 1 in seq rowNext (loop next rowNext 1 known seen)
                      else
                        if letter c
                          then
                            let end = identEnd next
                             in if end < size && stringCodeAt source end >= 128
                                  then slow
                                  else
                                    if end == next
                                      then emit word c next known (V.at singleAsciiTokens (V.fromInt c))
                                      else found end
                          else
                            if isDigit c
                              then decimal
                              else case c of
                                40 -> punct "("
                                41 -> punct ")"
                                44 -> punct ","
                                59 -> punct ";"
                                91 -> punct "["
                                93 -> punct "]"
                                125 -> punct "}"
                                123 -> if codeAt source size next == 45 then slow else punct "{"
                                _ -> slow
      drive (known, (seen, cursor)) =
        case skipWhite file source size cursor of
          Left e -> Left e
          Right begin ->
            case begin of
              Cursor i line column ->
                if (i >= size)
                  then finish seen (Token "" line column line column)
                  else
                    let c = codeAt source size i
                     in let next =
                              if (c == 34)
                                then quoted file source size (advance c begin)
                                else
                                  Right
                                    ( if (U.isAlpha c || ((c == 95) || (c == 39)))
                                        then consumeRun isIdentChar source size begin
                                        else
                                          if isDigit c
                                            then scanNumber source size begin
                                            else
                                              if isOperator c
                                                then consumeRun isOperator source size begin
                                                else advance c begin
                                    )
                         in case next of
                              Left e -> Left e
                              Right end ->
                                case end of
                                  Cursor j lastLine lastColumn ->
                                    case sharedSpelling source i j c known of
                                      (spelling, nextKnown) ->
                                        let token = Token spelling line column lastLine lastColumn
                                            more = save token seen
                                         in seq more (drive (loop j lastLine lastColumn nextKnown more))
   in case initial of
        Cursor start row col ->
          drive (if fullFirst then (table, (tokens, initial)) else loop start row col table tokens)

digitValue :: Int -> Int
digitValue c =
  if ((c >= 48) && (c <= 57))
    then (c - 48)
    else
      if ((c >= 65) && (c <= 70))
        then (c - 55)
        else if ((c >= 97) && (c <= 102)) then (c - 87) else (-1)

readBase :: Int -> String -> Int -> Int -> Either String Int
readBase base source index value =
  if (index == stringLength source)
    then Right value
    else
      let digit = digitValue (stringCodeAt source index)
       in if ((digit < 0) || (digit >= base))
            then Left "invalid integer literal"
            else
              let nextValue = ((value * base) + digit)
               in seq nextValue (readBase base source (index + 1) nextValue)

naturalValue :: String -> Either String Int
naturalValue source =
  let size = stringLength source
   in if ( (size >= 2)
             && ( (stringCodeAt source 0 == 48)
                    && ((stringCodeAt source 1 == 120) || (stringCodeAt source 1 == 88))
                )
         )
        then if (size == 2) then Left "empty hexadecimal literal" else readBase 16 source 2 0
        else
          if ( (size >= 2)
                 && ( (stringCodeAt source 0 == 48)
                        && ((stringCodeAt source 1 == 111) || (stringCodeAt source 1 == 79))
                    )
             )
            then if (size == 2) then Left "empty octal literal" else readBase 8 source 2 0
            else readBase 10 source 0 0

isFloating :: String -> Bool
isFloating source = stringAny (\c -> ((c == 46) || ((c == 101) || (c == 69)))) source

stringAny :: (Int -> Bool) -> String -> Bool
stringAny predicate source = stringAnyAt predicate source 0 (stringLength source)

stringAnyAt :: (Int -> Bool) -> String -> Int -> Int -> Bool
stringAnyAt predicate source i size =
  ( (i < size)
      && (predicate (stringCodeAt source i) || stringAnyAt predicate source (i + 1) size)
  )

-- Source literals carry full Haskell Char values, not opaque UTF-8 Text.
-- Keep stringValue and its scalar-only clients (metadata/X) unchanged.
sourceStringValue :: String -> Either String SourceString
sourceStringValue source = mapEither joinSourceString (sourceStringChunks source 1 (stringLength source - 1))

joinSourceString :: [SourceString] -> SourceString
joinSourceString chunks =
  if any sourceStringHasCodes chunks
    then CharString (concatMap sourceStringCodes chunks)
    else ScalarString (concatStrings (map sourceStringText chunks))

sourceStringHasCodes :: SourceString -> Bool
sourceStringHasCodes value = case value of ScalarString _ -> False; CharString _ -> True

sourceStringText :: SourceString -> String
sourceStringText value = case value of ScalarString text -> text; CharString _ -> ""

sourceStringCodes :: SourceString -> [Int]
sourceStringCodes value = case value of
  CharString codes -> codes
  ScalarString text -> sourceTextCodes text 0 (stringLength text)

sourceTextCodes :: String -> Int -> Int -> [Int]
sourceTextCodes text i size =
  if i >= size then [] else stringCodeAt text i : sourceTextCodes text (i + 1) size

sourceStringChunks :: String -> Int -> Int -> Either String [SourceString]
sourceStringChunks source i size =
  if i >= size
    then Right []
    else
      if stringCodeAt source i == 92
        then do
          escaped <- sourceEscapeCode source (i + 1) size
          case escaped of
            (code, next) -> do
              rest <- sourceStringChunks source next size
              case code of
                Nothing -> Right rest
                Just value ->
                  Right
                    ( ( if value >= 55296 && value <= 57343
                          then CharString [value]
                          else ScalarString (stringFromCode value)
                      )
                        : rest
                    )
        else
          let end = unescapedEnd source i size; text = stringSlice source i (end - i)
           in if stringAny (\c -> not (U.isPrint c)) text
                then Left "unescaped non-printable character in source string"
                else mapEither (ScalarString text :) (sourceStringChunks source end size)

sourceEscapeCode :: String -> Int -> Int -> Either String (Maybe Int, Int)
sourceEscapeCode source i size =
  if i >= size
    then Left "unterminated string escape"
    else
      let c = stringCodeAt source i
       in if sourceGapSpace c
            then
              -- Only the scanner needs line and column information.
              let gapEnd j =
                    if j < size && sourceGapSpace (stringCodeAt source j)
                      then gapEnd (j + 1)
                      else j
                  end = gapEnd (i + 1)
               in if end < size && stringCodeAt source end == 92
                    then Right (Nothing, end + 1)
                    else Left "string gaps support ASCII whitespace and must end with backslash"
            else
              if U.isSpace c
                then Left "string gaps support ASCII whitespace only"
                else
                  if isDigit c
                    then sourceEscapedNumber 10 source i size
                    else
                      if c == 111
                        then sourceEscapedNumber 8 source (i + 1) size
                        else
                          if c == 120
                            then sourceEscapedNumber 16 source (i + 1) size
                            else
                              -- Keep empty and simple escapes in code-point form.
                              if c == 38
                                then Right (Nothing, i + 1)
                                else case simpleEscape c of
                                  Just code -> Right (Just code, i + 1)
                                  Nothing ->
                                    mapEither
                                      (\(text, next) -> (if stringLength text == 0 then Nothing else Just (stringCodeAt text 0), next))
                                      (decodeEscape source i size)

-- Pinned GHC accepts these gaps; Unicode separator gaps are not supported.
sourceGapSpace :: Int -> Bool
sourceGapSpace c = c == 32 || (c >= 9 && c <= 13)

-- Bound before multiplication: Int wraparound must never admit out-of-range escapes.
sourceEscapedNumber :: Int -> String -> Int -> Int -> Either String (Maybe Int, Int)
sourceEscapedNumber base source i size =
  if i >= size || digitValue (stringCodeAt source i) < 0 || digitValue (stringCodeAt source i) >= base
    then Left "empty numeric escape"
    else sourceEscapeDigits base source i size 0

sourceEscapeDigits :: Int -> String -> Int -> Int -> Int -> Either String (Maybe Int, Int)
sourceEscapeDigits base source i size value =
  if i >= size
    then Right (Just value, i)
    else
      let digit = digitValue (stringCodeAt source i)
       in if digit < 0 || digit >= base
            then Right (Just value, i)
            else
              if value > ((1114111 - digit) / base)
                then Left "character escape out of range"
                else
                  let next = value * base + digit
                   in seq next (sourceEscapeDigits base source (i + 1) size next)

stringValue :: String -> Either String String
stringValue source = decodeString source 1 (stringLength source - 1)

decodeString :: String -> Int -> Int -> Either String String
decodeString source i size = mapEither concatStrings (decodeStringChunks source i size)

decodeStringChunks :: String -> Int -> Int -> Either String [String]
decodeStringChunks source i size =
  if (i >= size)
    then Right []
    else
      if (stringCodeAt source i == 92)
        then case decodeEscape source (i + 1) size of
          Left e -> Left e
          Right (text, next) ->
            case decodeStringChunks source next size of
              Left e -> Left e
              Right rest -> Right (if (stringLength text == 0) then rest else text : rest)
        else
          let end = unescapedEnd source i size
           in case decodeStringChunks source end size of
                Left e -> Left e
                Right rest -> Right (stringSlice source i (end - i) : rest)

unescapedEnd :: String -> Int -> Int -> Int
unescapedEnd source i size =
  if ((i >= size) || (stringCodeAt source i == 92)) then i else unescapedEnd source (i + 1) size

decodeEscape :: String -> Int -> Int -> Either String (String, Int)
decodeEscape source i size =
  if (i >= size)
    then Left "unterminated string escape"
    else
      let c = stringCodeAt source i
       in if U.isSpace c
            then
              let end = cursorIndex (consumeWhile U.isSpace source size (Cursor i 1 1))
               in if ((end < size) && (stringCodeAt source end == 92))
                    then Right ("", end + 1)
                    else Left "invalid string gap"
            else
              if (c == 38)
                then Right ("", i + 1)
                else
                  if (c == 94)
                    then
                      if ((i + 1) < size)
                        then
                          let control = stringCodeAt source (i + 1)
                           in if ((control >= 64) && (control <= 95))
                                then Right (stringFromCode (control - 64), i + 2)
                                else Left "invalid control escape"
                        else Left "incomplete control escape"
                    else
                      if isDigit c
                        then escapedNumber 10 source i size
                        else
                          if (c == 111)
                            then escapedNumber 8 source (i + 1) size
                            else
                              if (c == 120)
                                then escapedNumber 16 source (i + 1) size
                                else case simpleEscape c of
                                  Just result ->
                                    Right (stringFromCode result, i + 1)
                                  Nothing -> namedEscape source i size asciiEscapes

simpleEscape :: Int -> Maybe Int
simpleEscape c =
  if (c == 97)
    then Just 7
    else
      if (c == 98)
        then Just 8
        else
          if (c == 102)
            then Just 12
            else
              if (c == 110)
                then Just 10
                else
                  if (c == 114)
                    then Just 13
                    else
                      if (c == 116)
                        then Just 9
                        else
                          if (c == 118)
                            then Just 11
                            else
                              if ((c == 92) || ((c == 34) || (c == 39)))
                                then Just c
                                else Nothing

escapedNumber :: Int -> String -> Int -> Int -> Either String (String, Int)
escapedNumber base source i size =
  let end =
        cursorIndex
          ( consumeWhile
              (\c -> ((digitValue c >= 0) && (digitValue c < base)))
              source
              size
              (Cursor i 1 1)
          )
   in if (end == i)
        then Left "empty numeric escape"
        else case readBase base (stringSlice source i (end - i)) 0 0 of
          Left e -> Left e
          Right value ->
            if ((value > 1114111) || ((value >= 55296) && (value <= 57343)))
              then Left "invalid Unicode scalar escape"
              else Right (stringFromCode value, end)

namedEscape :: String -> Int -> Int -> [(String, Int)] -> Either String (String, Int)
namedEscape source i size names =
  case names of
    [] -> Left "unknown string escape"
    (name, value) : rest ->
      let count = stringLength name
       in if (((i + count) <= size) && eqString name (stringSlice source i count))
            then Right (stringFromCode value, i + count)
            else namedEscape source i size rest

asciiEscapes :: [(String, Int)]
asciiEscapes =
  [("NUL", 0), ("SOH", 1), ("STX", 2), ("ETX", 3), ("EOT", 4), ("ENQ", 5), ("ACK", 6), ("BEL", 7), ("DLE", 16), ("DC1", 17), ("DC2", 18), ("DC3", 19), ("DC4", 20), ("NAK", 21), ("SYN", 22), ("ETB", 23), ("CAN", 24), ("SUB", 26), ("ESC", 27), ("DEL", 127), ("BS", 8), ("HT", 9), ("LF", 10), ("VT", 11), ("FF", 12), ("CR", 13), ("SO", 14), ("SI", 15), ("EM", 25), ("FS", 28), ("GS", 29), ("RS", 30), ("US", 31), ("SP", 32)]

-- Syntax selection is per file and precedes ordinary comment elision. The
-- prologue is inspected without rewriting bytes or moving source positions.
data SourcePrologue = SourcePrologue (Maybe SourceSyntax) [String] Cursor

sourceSyntaxName :: SourceSyntax -> String
sourceSyntaxName syntax =
  case syntax of
    SharedHaskellV1 -> "shared-haskell-v1"
    MlfHaskellV1 -> "mlf-haskell-v1"
    MetadataSyntax -> "internal-metadata-v2"

isSharedSyntax :: SourceSyntax -> Bool
isSharedSyntax syntax =
  case syntax of
    SharedHaskellV1 -> True
    _ -> False

isMlfHaskellSyntax :: SourceSyntax -> Bool
isMlfHaskellSyntax syntax = case syntax of MlfHaskellV1 -> True; _ -> False

isHaskellSurfaceSyntax :: SourceSyntax -> Bool
isHaskellSurfaceSyntax syntax = isSharedSyntax syntax || isMlfHaskellSyntax syntax

textStartsAt :: String -> Int -> String -> Bool
textStartsAt text index prefix =
  ( ((index + stringLength prefix) <= stringLength text)
      && eqString prefix (stringSlice text index (stringLength prefix))
  )

trimSourceSpace :: String -> String
trimSourceSpace text =
  let begin = cursorIndex (consumeWhile U.isSpace text (stringLength text) (Cursor 0 1 1))
   in let end = trimSourceEnd text (stringLength text)
       in stringSlice text begin (if (end < begin) then 0 else (end - begin))

trimSourceEnd :: String -> Int -> Int
trimSourceEnd text end =
  if ((end > 0) && U.isSpace (stringCodeAt text (end - 1)))
    then trimSourceEnd text (end - 1)
    else end

sourceHasSuffix :: String -> String -> Bool
sourceHasSuffix text suffix =
  ( (stringLength text >= stringLength suffix)
      && eqString
        suffix
        (stringSlice text (stringLength text - stringLength suffix) (stringLength suffix))
  )

sourceProfile :: String -> Either String SourceSyntax
sourceProfile name =
  if eqString name "legacy-emlf-v1"
    then Left "legacy-emlf-v1 is retired; use mlf-haskell-v1 or shared-haskell-v1"
    else
      if eqString name "shared-haskell-v1"
        then Right SharedHaskellV1
        else
          if eqString name "mlf-haskell-v1"
            then Right MlfHaskellV1
            else Left ("unknown source syntax profile: " ++ name)

sourceSyntax :: String -> String -> Either String SourceSyntax
sourceSyntax = sourceSyntaxFor False

sourceSyntaxFor :: Bool -> String -> String -> Either String SourceSyntax
sourceSyntaxFor allowGuestHs file source = do
  (syntax, _, end) <- selectSourcePrologueDetailsFor allowGuestHs file source
  checkSourceDirectives syntax file source end
  Right syntax

sourceDeclaresCpp :: String -> String -> Either String Bool
sourceDeclaresCpp file source = do
  PrologueDetails declared extensions _ _ <- inspectPrologueDetails file source
  Right (not (maybe False isSharedSyntax declared) && elem eqString "CPP" extensions)

checkSourceDirectives :: SourceSyntax -> String -> String -> Cursor -> Either String ()
checkSourceDirectives syntax file source end =
  -- Profile-only clients (package assertions and cache identity) must see
  -- the same misplaced directives as a complete module parse without
  -- allocating a token stream on valid non-shared sources.
  unless
    (isSharedSyntax syntax)
    (validateNonSharedSource syntax file source (stringLength source) (cursorIndex end))

selectSourcePrologue :: String -> String -> Either String SourceSyntax
selectSourcePrologue file source = mapEither fst (selectSourcePrologueWithEnd file source)

selectSourcePrologueWithEnd :: String -> String -> Either String (SourceSyntax, Cursor)
selectSourcePrologueWithEnd file source =
  mapEither (\(syntax, _, end) -> (syntax, end)) (selectSourcePrologueDetails file source)

selectSourcePrologueDetails :: String -> String -> Either String (SourceSyntax, [String], Cursor)
selectSourcePrologueDetails = selectSourcePrologueDetailsFor False

selectSourcePrologueDetailsFor :: Bool -> String -> String -> Either String (SourceSyntax, [String], Cursor)
selectSourcePrologueDetailsFor allowGuestHs file source =
  do
    PrologueDetails declared extensions seenGuestSkip end <- inspectPrologueDetails file source
    syntax <-
      case declared of
        Just syntax -> Right syntax
        Nothing ->
          if sourceHasSuffix file ".hs" && not allowGuestHs
            then Left (file ++ ": .hs source requires -- mlf:syntax shared-haskell-v1")
            else Right MlfHaskellV1
    when
      (sourceHasSuffix file ".hs" && not allowGuestHs && not (isSharedSyntax syntax))
      (Left (file ++ ": .hs sources require shared-haskell-v1"))
    validateSourceProfileDetails syntax file source extensions seenGuestSkip end
    Right (syntax, extensions, end)

mlfSyntaxPrefix :: String
mlfSyntaxPrefix = "mlf:syntax"

mlfHaskellProfileName :: String
mlfHaskellProfileName = "mlf-haskell-v1"

cursorAt :: String -> Int -> Cursor
cursorAt source target = advanceSourceTo source target (Cursor 0 1 1)

validateNonSharedSource :: SourceSyntax -> String -> String -> Int -> Int -> Either String ()
validateNonSharedSource syntax file source size startIndex =
  let mlf = isMlfHaskellSyntax syntax
      skipLineAt i = if i >= size || stringCodeAt source i == 10 then i else skipLineAt (i + 1)
      skipInlineSpace i =
        if i < size
          then
            let c = stringCodeAt source i
             in if c /= 10 && U.isSpace c then skipInlineSpace (i + 1) else i
          else i
      skipOperator i =
        if i < size && isOperator (stringCodeAt source i) then skipOperator (i + 1) else i
      skipPlain i =
        if i >= size
          then i
          else
            let c = stringCodeAt source i
             in if c == 34 || c == 123 || isOperator c then i else skipPlain (i + 1)
      matchAt i limit target k targetSize =
        if k >= targetSize
          then True
          else
            if i >= limit || stringCodeAt source i /= stringCodeAt target k
              then False
              else matchAt (i + 1) limit target (k + 1) targetSize
      skipBlockEnd depth j =
        if depth <= 0 || j >= size
          then Left (lexError file (cursorAt source j) "unterminated comment")
          else
            let c = stringCodeAt source j
             in if c == 123 && (j + 1) < size && stringCodeAt source (j + 1) == 45
                  then
                    let nextDepth = depth + 1
                     in seq nextDepth (skipBlockEnd nextDepth (j + 2))
                  else
                    if c == 45 && (j + 1) < size && stringCodeAt source (j + 1) == 125
                      then
                        if depth == 1
                          then Right (j + 2)
                          else
                            let nextDepth = depth - 1
                             in seq nextDepth (skipBlockEnd nextDepth (j + 2))
                      else skipBlockEnd depth (j + 1)
      skipBlock depth j =
        if depth <= 0 || j >= size
          then Left (lexError file (cursorAt source j) "unterminated comment")
          else
            let c = stringCodeAt source j
             in if c == 123 && (j + 1) < size && stringCodeAt source (j + 1) == 45
                  then
                    let nextDepth = depth + 1
                     in seq nextDepth (skipBlock nextDepth (j + 2))
                  else
                    if c == 45 && (j + 1) < size && stringCodeAt source (j + 1) == 125
                      then
                        if depth == 1
                          then go (j + 2)
                          else
                            let nextDepth = depth - 1
                             in seq nextDepth (skipBlock nextDepth (j + 2))
                      else skipBlock depth (j + 1)
      scanString j =
        if j >= size
          then Left (lexError file (cursorAt source j) "unterminated string")
          else
            let c = stringCodeAt source j
             in if c == 34
                  then go (j + 1)
                  else
                    if c == 92
                      then case sourceEscapeCode source (j + 1) size of
                        Left error -> Left (lexError file (cursorAt source j) error)
                        Right (_, next) -> scanString next
                      else
                        if not (U.isPrint c)
                          then Left (lexError file (cursorAt source j) "unescaped non-printable character in source string")
                          else scanString (j + 1)
      checkLineComment commentStart start =
        if commentStart
          >= 0
          && start
          < size
          && stringCodeAt source start
          == 109
          && matchAt start size mlfSyntaxPrefix 0 10
          then
            let lineEnd = skipLineAt (start + 10)
                marker = trimSourceSpace (stringSlice source (start + 10) (lineEnd - start - 10))
             in if mlf || eqString marker mlfHaskellProfileName
                  then Left (lexError file (cursorAt source commentStart) "source syntax marker must occur in the prologue")
                  else go lineEnd
          else go (skipLineAt start)
      go i =
        if i >= size
          then Right ()
          else
            let c = stringCodeAt source i
             in if c == 34
                  then scanString (i + 1)
                  else
                    if c == 123 && (i + 1) < size && stringCodeAt source (i + 1) == 45
                      then
                        if mlf && (i + 2) < size && stringCodeAt source (i + 2) == 35
                          then case skipBlockEnd 1 (i + 2) of
                            Left err -> Left err
                            Right endIdx ->
                              if isGuestSkippablePragma source i endIdx
                                then go endIdx
                                else Left (lexError file (cursorAt source i) "source pragma must occur in the prologue")
                          else skipBlock 1 (i + 2)
                      else
                        if c == 45 && (i + 1) < size && stringCodeAt source (i + 1) == 45
                          then checkLineComment i (skipInlineSpace (i + 2))
                          else
                            if isOperator c
                              then go (skipOperator (i + 1))
                              else go (skipPlain (i + 1))
   in go startIndex

validateProfileSelection :: SourceSyntax -> String -> String -> Either String ()
validateProfileSelection syntax file source =
  do
    actual <- sourceSyntax file source
    checkSelectedProfile syntax actual file

checkSelectedProfile expected actual file =
  unless
    (eqString (sourceSyntaxName expected) (sourceSyntaxName actual))
    (Left (file ++ ": requested syntax disagrees with source marker"))

sharedExtensions :: [String]
sharedExtensions = ["NoImplicitPrelude", "NoMonomorphismRestriction", "RankNTypes", "KindSignatures", "FlexibleContexts", "FlexibleInstances", "MultiParamTypeClasses", "OverloadedStrings"]

sharedOptionalExtensions :: [String]
sharedOptionalExtensions = ["TupleSections"]

sharedAllowedExtensions :: [String]
sharedAllowedExtensions = append sharedExtensions sharedOptionalExtensions

guestExtraExtensions :: [String]
guestExtraExtensions =
  [ "Safe",
    "Trustworthy",
    "FunctionalDependencies",
    "UndecidableInstances",
    "TypeSynonymInstances",
    "ScopedTypeVariables",
    "PolyKinds",
    "QuantifiedConstraints",
    "DerivingVia",
    "StandaloneDeriving",
    "GeneralizedNewtypeDeriving",
    "DeriveGeneric",
    "AutoDeriveTypeable",
    "DeriveDataTypeable",
    "EmptyDataDecls",
    "CPP"
  ]

mlfAllowedExtensions :: [String]
mlfAllowedExtensions = append sharedAllowedExtensions guestExtraExtensions

data ProloguePragma
  = PrologueLanguage [String]
  | PrologueGuestSkip
  | PrologueInvalid String

data PrologueDetails
  = PrologueDetails (Maybe SourceSyntax) [String] Bool Cursor

guestSpacePragmas :: [String]
guestSpacePragmas = ["OPTIONS_GHC", "MINIMAL"]

guestPhasePragmas :: [String]
guestPhasePragmas = ["INLINE", "INLINABLE", "INLINEABLE", "NOINLINE"]

pragmaHeadEnd :: String -> Int -> Int -> Int
pragmaHeadEnd text i size =
  if i < size
    then
      let c = stringCodeAt text i
       in if U.isAlphaNum c || c == 95 then pragmaHeadEnd text (i + 1) size else i
    else i

isGuestSkippablePragmaBody :: String -> Bool
isGuestSkippablePragmaBody body =
  let size = stringLength body
      end = pragmaHeadEnd body 0 size
      headWord = stringSlice body 0 end
   in if elem eqString headWord guestSpacePragmas
        then end == size || U.isSpace (stringCodeAt body end)
        else
          if elem eqString headWord guestPhasePragmas
            then
              end
                == size
                || let next = stringCodeAt body end
                    in U.isSpace next || next == 91 || next == 126
            else False

isGuestSkippablePragma :: String -> Int -> Int -> Bool
isGuestSkippablePragma source start end =
  if end - start < 6
    then False
    else
      let raw = stringSlice source start (end - start)
       in sourceHasSuffix raw "#-}"
            && isGuestSkippablePragmaBody (trimSourceSpace (stringSlice raw 3 (stringLength raw - 6)))

classifyProloguePragma :: String -> ProloguePragma
classifyProloguePragma raw =
  if stringLength raw < 6 || not (sourceHasSuffix raw "#-}")
    then PrologueInvalid "<invalid pragma>"
    else
      let body = trimSourceSpace (stringSlice raw 3 (stringLength raw - 6))
       in if textStartsAt body 0 "LANGUAGE " || textStartsAt body 0 "LANGUAGE\n"
            then case pragmaExtensions (stringSlice body 8 (stringLength body - 8)) of
              Left _ -> PrologueInvalid "<invalid LANGUAGE pragma>"
              Right ns -> PrologueLanguage ns
            else
              if isGuestSkippablePragmaBody body
                then PrologueGuestSkip
                else PrologueInvalid "<invalid pragma>"

noDuplicateStrings :: [String] -> Bool
noDuplicateStrings xs =
  case xs of
    [] -> True
    x : rest -> not (elem eqString x rest) && noDuplicateStrings rest

atMostOne :: String -> [String] -> Bool
atMostOne target =
  let loop seen xs =
        case xs of
          [] -> True
          x : rest ->
            if eqString x target
              then if seen then False else loop True rest
              else loop seen rest
   in loop False

validateSourcePrologueDetails :: SourceSyntax -> String -> [String] -> Bool -> Either String ()
validateSourcePrologueDetails syntax file extensions seenGuestSkip =
  if isMlfHaskellSyntax syntax
    then do
      unless
        (all (\extension -> elem eqString extension mlfAllowedExtensions) extensions)
        (Left (file ++ ": unsupported LANGUAGE pragma in mlf-haskell-v1"))
      unless
        (all (\extension -> atMostOne extension extensions) sharedOptionalExtensions)
        (Left (file ++ ": duplicate optional LANGUAGE pragma in mlf-haskell-v1"))
    else
      if not (isSharedSyntax syntax)
        then Right ()
        else
          unless
            ( not seenGuestSkip
                && length extensions
                <= length sharedAllowedExtensions
                && noDuplicateStrings extensions
                && all (\extension -> elem eqString extension extensions) sharedExtensions
                && all (\extension -> elem eqString extension sharedAllowedExtensions) extensions
            )
            ( Left
                ( file
                    ++ ": shared-haskell-v1 requires exactly the approved LANGUAGE extension set"
                )
            )

validateSourcePrologueExtensions :: SourceSyntax -> String -> [String] -> Either String ()
validateSourcePrologueExtensions syntax file extensions =
  validateSourcePrologueDetails syntax file extensions False

validateSourceProfileDetails :: SourceSyntax -> String -> String -> [String] -> Bool -> Cursor -> Either String ()
validateSourceProfileDetails syntax file source extensions seenGuestSkip end =
  do
    validateSourcePrologueDetails syntax file extensions seenGuestSkip
    when
      (isSharedSyntax syntax)
      (validateSharedSource file source (stringLength source) (Cursor 0 1 1) (cursorIndex end))

validateSourceProfile :: SourceSyntax -> String -> String -> SourcePrologue -> Either String ()
validateSourceProfile syntax file source (SourcePrologue _ extensions end) =
  if isSharedSyntax syntax
    then do
      PrologueDetails _ _ seenGuestSkip _ <- inspectPrologueDetails file source
      validateSourceProfileDetails syntax file source extensions seenGuestSkip end
    else validateSourceProfileDetails syntax file source extensions False end

data PartialPrologue
  = PrologueNeedMore
  | PrologueReady SourceSyntax [String] Cursor

data NextHeaderToken
  = HeaderTokNeedMore
  | HeaderTokEof Cursor
  | HeaderTokFound Cursor Token Cursor

selectSourcePrologueHeader :: Bool -> String -> String -> Either String PartialPrologue
selectSourcePrologueHeader = selectSourcePrologueHeaderFor False

selectSourcePrologueHeaderFor :: Bool -> Bool -> String -> String -> Either String PartialPrologue
selectSourcePrologueHeaderFor allowGuestHs isPartial file source =
  case inspectPrologueDetailsPartial isPartial file source of
    Left err -> Left err
    Right Nothing -> Right PrologueNeedMore
    Right (Just (PrologueDetails declared extensions seenGuestSkip end)) ->
      do
        syntax <-
          case declared of
            Just syntax -> Right syntax
            Nothing ->
              if sourceHasSuffix file ".hs" && not allowGuestHs
                then Left (file ++ ": .hs source requires -- mlf:syntax shared-haskell-v1")
                else Right MlfHaskellV1
        when
          (sourceHasSuffix file ".hs" && not allowGuestHs && not (isSharedSyntax syntax))
          (Left (file ++ ": .hs sources require shared-haskell-v1"))
        validateSourcePrologueDetails syntax file extensions seenGuestSkip
        Right (PrologueReady syntax extensions end)

inspectPrologueDetails :: String -> String -> Either String PrologueDetails
inspectPrologueDetails file source =
  case inspectPrologueDetailsPartial False file source of
    Left err -> Left err
    Right Nothing -> Left (lexError file (Cursor 0 1 1) "unexpected incomplete prologue")
    Right (Just details) -> Right details

inspectPrologueDetailsPartial :: Bool -> String -> String -> Either String (Maybe PrologueDetails)
inspectPrologueDetailsPartial isPartial file source =
  prologueDetailsAtPartial isPartial file source (stringLength source) (Cursor 0 1 1) Nothing [] False

projectSourcePrologue :: PrologueDetails -> SourcePrologue
projectSourcePrologue (PrologueDetails declared extensions seenGuestSkip end) =
  let projected =
        if seenGuestSkip && maybe False isSharedSyntax declared
          then "<invalid pragma>" : extensions
          else extensions
   in SourcePrologue declared projected end

inspectPrologue :: String -> String -> Either String SourcePrologue
inspectPrologue file source =
  case inspectPrologueDetails file source of
    Left err -> Left err
    Right details -> Right (projectSourcePrologue details)

inspectProloguePartial :: Bool -> String -> String -> Either String (Maybe SourcePrologue)
inspectProloguePartial isPartial file source =
  case inspectPrologueDetailsPartial isPartial file source of
    Left err -> Left err
    Right Nothing -> Right Nothing
    Right (Just details) -> Right (Just (projectSourcePrologue details))

prologueAt ::
  String ->
  String ->
  Int ->
  Cursor ->
  Maybe SourceSyntax ->
  [String] ->
  Either String SourcePrologue
prologueAt file source size cursor declared extensions =
  case prologueAtPartial False file source size cursor declared extensions of
    Left err -> Left err
    Right Nothing -> Left (lexError file cursor "unexpected incomplete prologue")
    Right (Just prologue) -> Right prologue

prologueAtPartial ::
  Bool ->
  String ->
  String ->
  Int ->
  Cursor ->
  Maybe SourceSyntax ->
  [String] ->
  Either String (Maybe SourcePrologue)
prologueAtPartial isPartial file source size cursor declared extensions =
  case prologueDetailsAtPartial isPartial file source size cursor declared (reverse extensions) False of
    Left err -> Left err
    Right Nothing -> Right Nothing
    Right (Just details) -> Right (Just (projectSourcePrologue details))

prependReversed :: [String] -> [String] -> [String]
prependReversed = foldlStrict (\acc item -> item : acc)

prologueDetailsAtPartial ::
  Bool ->
  String ->
  String ->
  Int ->
  Cursor ->
  Maybe SourceSyntax ->
  [String] ->
  Bool ->
  Either String (Maybe PrologueDetails)
-- Collect prologue directives and LANGUAGE pragmas permissively in strict
-- reverse order; validateSourcePrologueDetails enforces each profile contract.
prologueDetailsAtPartial isPartial file source size cursor declared revExtensions seenGuestSkip =
  let finish = Right (Just (PrologueDetails declared (reverse revExtensions) seenGuestSkip cursor))
      i = cursorIndex cursor
   in if (i >= size)
        then if isPartial then Right Nothing else finish
        else
          let c = stringCodeAt source i
           in if U.isSpace c
                then
                  prologueDetailsAtPartial
                    isPartial
                    file
                    source
                    size
                    (advance c cursor)
                    declared
                    revExtensions
                    seenGuestSkip
                else
                  if c == 45
                    then
                      if isPartial && i + 1 >= size
                        then Right Nothing
                        else
                          if starts source size (i + 1) 45
                            then
                              let end = skipLine source size cursor
                               in if isPartial && cursorIndex end >= size
                                    then Right Nothing
                                    else
                                      let text = trimSourceSpace (stringSlice source (i + 2) ((cursorIndex end - i) - 2))
                                       in if textStartsAt text 0 "mlf:syntax"
                                            then
                                              if isJust declared
                                                then Left (lexError file cursor "duplicate source syntax marker")
                                                else case sourceProfile
                                                  (trimSourceSpace (stringSlice text 10 (stringLength text - 10))) of
                                                  Left err -> Left err
                                                  Right syntax ->
                                                    prologueDetailsAtPartial isPartial file source size end (Just syntax) revExtensions seenGuestSkip
                                            else prologueDetailsAtPartial isPartial file source size end declared revExtensions seenGuestSkip
                            else finish
                    else
                      if c == 123
                        then
                          if isPartial && i + 1 >= size
                            then Right Nothing
                            else
                              if starts source size (i + 1) 45
                                then
                                  if isPartial && i + 2 >= size
                                    then Right Nothing
                                    else
                                      let isPragma = starts source size (i + 2) 35
                                       in case skipCommentPartial isPartial file source size 1 (advance 45 (advance 123 cursor)) of
                                            Left err -> Left err
                                            Right Nothing -> Right Nothing
                                            Right (Just end) ->
                                              if isPragma
                                                then
                                                  let raw = stringSlice source i (cursorIndex end - i)
                                                   in case classifyProloguePragma raw of
                                                        PrologueLanguage names ->
                                                          let nextRev = prependReversed revExtensions names
                                                           in seq
                                                                nextRev
                                                                ( prologueDetailsAtPartial
                                                                    isPartial
                                                                    file
                                                                    source
                                                                    size
                                                                    end
                                                                    declared
                                                                    nextRev
                                                                    seenGuestSkip
                                                                )
                                                        PrologueGuestSkip ->
                                                          prologueDetailsAtPartial
                                                            isPartial
                                                            file
                                                            source
                                                            size
                                                            end
                                                            declared
                                                            revExtensions
                                                            True
                                                        PrologueInvalid tag ->
                                                          let nextRev = tag : revExtensions
                                                           in seq
                                                                nextRev
                                                                ( prologueDetailsAtPartial
                                                                    isPartial
                                                                    file
                                                                    source
                                                                    size
                                                                    end
                                                                    declared
                                                                    nextRev
                                                                    seenGuestSkip
                                                                )
                                                else prologueDetailsAtPartial isPartial file source size end declared revExtensions seenGuestSkip
                                else finish
                        else finish

partialEscapeIncomplete :: String -> Int -> Int -> Bool
partialEscapeIncomplete source j size =
  if j >= size
    then True
    else
      let c = stringCodeAt source j
          scanDigits pred k =
            if k < size && pred (stringCodeAt source k)
              then scanDigits pred (k + 1)
              else k >= size
          isOctal ch = ch >= 48 && ch <= 55
          isHex ch = isDigit ch || (ch >= 65 && ch <= 70) || (ch >= 97 && ch <= 102)
       in if c == 94
            then j + 1 >= size
            else
              if c == 120
                then scanDigits isHex (j + 1)
                else
                  if c == 111
                    then scanDigits isOctal (j + 1)
                    else
                      if isDigit c
                        then scanDigits isDigit j
                        else
                          if c >= 65 && c <= 90
                            then j + 3 >= size
                            else False

scanSourceQuotedPartial :: Bool -> String -> String -> Int -> Cursor -> Either String (Maybe Cursor)
scanSourceQuotedPartial isPartial file source size cursor@(Cursor start line column) =
  let position i = if i == start then cursor else Cursor i line (column + (i - start))
      step i next = if i == start then seq line (seq column (loop next)) else loop next
      gapEnd j =
        if j < size && sourceGapSpace (stringCodeAt source j)
          then gapEnd (j + 1)
          else j
      loop i =
        if i >= size
          then if isPartial then Right Nothing else Left (lexError file (position i) "unterminated string")
          else
            let c = stringCodeAt source i
             in if c == 34
                  then Right (Just (advance c (position i)))
                  else
                    if c == 92
                      then
                        if i + 1 >= size
                          then
                            if isPartial
                              then Right Nothing
                              else Left (lexError file (position i) "unterminated string escape")
                          else
                            if sourceGapSpace (stringCodeAt source (i + 1))
                              then
                                let end = gapEnd (i + 2)
                                 in if end >= size
                                      then
                                        if isPartial
                                          then Right Nothing
                                          else Left (lexError file (position i) "string gaps support ASCII whitespace and must end with backslash")
                                      else
                                        if stringCodeAt source end == 92
                                          then scanSourceQuotedPartial isPartial file source size (advanceSourceTo source (end + 1) (position i))
                                          else Left (lexError file (position i) "string gaps support ASCII whitespace and must end with backslash")
                              else case sourceEscapeCode source (i + 1) size of
                                Left error ->
                                  if isPartial && partialEscapeIncomplete source (i + 1) size
                                    then Right Nothing
                                    else Left (lexError file (position i) error)
                                Right (_, next) ->
                                  if isPartial && next >= size
                                    then Right Nothing
                                    else step i next
                      else
                        if not (U.isPrint c)
                          then Left (lexError file (position i) "unescaped non-printable character in source string")
                          else step i (i + 1)
   in loop start

-- Skip whitespace and comments without re-parsing the prologue, then scan a
-- single header token. Under shared-haskell-v1, validateSharedSource is the
-- sole source of truth for lexical profile rules; only non-shared profiles
-- enforce post-prologue directive checks here to match skipWhite.
scanOneHeaderToken ::
  Bool ->
  SourceSyntax ->
  Int ->
  String ->
  String ->
  Int ->
  Cursor ->
  Either String NextHeaderToken
scanOneHeaderToken isPartial syntax prologueEndIndex file source size initial =
  let skipWhiteLoop cursor =
        let i = cursorIndex cursor
         in if i >= size
              then Right (if isPartial then HeaderTokNeedMore else HeaderTokEof cursor)
              else
                let c = stringCodeAt source i
                 in if U.isSpace c
                      then skipWhiteLoop (advance c cursor)
                      else
                        if c == 45
                          then
                            if isPartial && i + 1 >= size
                              then Right HeaderTokNeedMore
                              else
                                if starts source size (i + 1) 45
                                  then
                                    let end = skipLine source size cursor
                                     in if isPartial && cursorIndex end >= size
                                          then Right HeaderTokNeedMore
                                          else
                                            if not (isSharedSyntax syntax) && i >= prologueEndIndex
                                              then
                                                let start =
                                                      cursorIndex
                                                        ( consumeWhile
                                                            (\ch -> U.isSpace ch && ch /= 10)
                                                            source
                                                            size
                                                            (advance 45 (advance 45 cursor))
                                                        )
                                                 in if textStartsAt source start "mlf:syntax"
                                                      then Left (lexError file cursor "source syntax marker must occur in the prologue")
                                                      else skipWhiteLoop end
                                              else skipWhiteLoop end
                                  else scanTokenAt cursor i c
                          else
                            if c == 123
                              then
                                if isPartial && i + 1 >= size
                                  then Right HeaderTokNeedMore
                                  else
                                    if starts source size (i + 1) 45
                                      then
                                        if isPartial && i + 2 >= size
                                          then Right HeaderTokNeedMore
                                          else case skipCommentPartial isPartial file source size 1 (advance 45 (advance 123 cursor)) of
                                            Left err -> Left err
                                            Right Nothing -> Right HeaderTokNeedMore
                                            Right (Just next) ->
                                              if isMlfHaskellSyntax syntax
                                                && i
                                                >= prologueEndIndex
                                                && starts source size (i + 2) 35
                                                && not (isGuestSkippablePragma source i (cursorIndex next))
                                                then Left (lexError file cursor "source pragma must occur in the prologue")
                                                else skipWhiteLoop next
                                      else scanTokenAt cursor i c
                              else scanTokenAt cursor i c
      finishToken begin@(Cursor i line col) c end@(Cursor j lastLine lastCol) =
        let spelling = tokenSpelling source i j c
            tok = Token spelling line col lastLine lastCol
         in seq tok (Right (HeaderTokFound begin tok end))
      scanTokenAt begin i c =
        if c == 34
          then case scanSourceQuotedPartial isPartial file source size (advance c begin) of
            Left err -> Left err
            Right Nothing -> Right HeaderTokNeedMore
            Right (Just end) -> finishToken begin c end
          else
            if U.isAlpha c || c == 95 || c == 39
              then
                let end = consumeRun isIdentChar source size begin
                 in if isPartial && cursorIndex end >= size
                      then Right HeaderTokNeedMore
                      else finishToken begin c end
              else
                if isDigit c
                  then
                    let end = scanNumber source size begin
                     in if isPartial && cursorIndex end >= size
                          then Right HeaderTokNeedMore
                          else finishToken begin c end
                  else
                    if isOperator c
                      then
                        let end = consumeRun isOperator source size begin
                         in if isPartial && cursorIndex end >= size
                              then Right HeaderTokNeedMore
                              else finishToken begin c end
                      else finishToken begin c (advance c begin)
   in skipWhiteLoop initial

pragmaEnd :: String -> String -> Int -> Cursor -> Either String Cursor
pragmaEnd file source size cursor =
  let i = cursorIndex cursor
   in if (i >= size)
        then Left (lexError file cursor "unterminated source pragma")
        else
          if textStartsAt source i "#-}"
            then Right (advance 125 (advance 45 (advance 35 cursor)))
            else pragmaEnd file source size (advance (codeAt source size i) cursor)

validExtensionName :: String -> Bool
validExtensionName name =
  let size = stringLength name
      isHead c = c >= 65 && c <= 90
      isTail c = (c >= 65 && c <= 90) || (c >= 97 && c <= 122) || isDigit c || c == 95
      loop i =
        if i >= size
          then True
          else isTail (stringCodeAt name i) && loop (i + 1)
   in size > 0 && isHead (stringCodeAt name 0) && loop 1

pragmaExtensions :: String -> Either String [String]
pragmaExtensions text = pragmaExtensionsAt text (stringLength text) 0 0 []

pragmaExtensionsAt :: String -> Int -> Int -> Int -> [String] -> Either String [String]
pragmaExtensionsAt text size begin i revAcc =
  if (i >= size) || (stringCodeAt text i == 44)
    then
      let name = trimSourceSpace (stringSlice text begin (i - begin))
       in if eqString name ""
            then Left "empty LANGUAGE extension"
            else
              if not (validExtensionName name)
                then Left ("invalid LANGUAGE extension: " ++ name)
                else
                  let nextAcc = name : revAcc
                   in if i >= size
                        then Right (reverse nextAcc)
                        else seq nextAcc (pragmaExtensionsAt text size (i + 1) (i + 1) nextAcc)
    else pragmaExtensionsAt text size begin (i + 1) revAcc

-- Printable ASCII with no quote or comment opener stays on the same line.
-- Walk a run with a scalar index and advance the source column once.
plainSharedChar :: Int -> Bool
plainSharedChar c = c >= 32 && c < 127 && c /= 34 && c /= 45 && c /= 123

plainSharedEnd :: String -> Int -> Int -> Int
plainSharedEnd source size index =
  if index < size && plainSharedChar (stringCodeAt source index)
    then plainSharedEnd source size (index + 1)
    else index

validateSharedSource :: String -> String -> Int -> Cursor -> Int -> Either String ()
-- Complete each fallible scan before advancing so a native Either continuation
-- cannot retain one caller frame per quoted string or comment.
validateSharedSource file source size cursor prologueEnd =
  let i = cursorIndex cursor
   in if (i >= size)
        then Right ()
        else
          let c = codeAt source size i
           in if plainSharedChar c
                then case advance c cursor of
                  Cursor start line column ->
                    let end = plainSharedEnd source size start
                        nextColumn = column + (end - start)
                     in seq nextColumn (validateSharedSource file source size (Cursor end line nextColumn) prologueEnd)
                else
                  if c == 10
                    then validateSharedSource file source size (advance c cursor) prologueEnd
                    else
                      if U.isSpace c
                        then
                          Left
                            (lexError file cursor "shared source requires LF and spaces-only whitespace")
                        else
                          if starts source size i 45 && starts source size (i + 1) 45
                            then
                              if ( ((i + 2) < size)
                                     && ( (codeAt source size (i + 2) /= 32)
                                            && (codeAt source size (i + 2) /= 10)
                                        )
                                 )
                                then
                                  Left
                                    ( lexError
                                        file
                                        cursor
                                        "shared line comments require a space after --"
                                    )
                                else
                                  let end = skipLine source size cursor
                                   in let text =
                                            trimSourceSpace
                                              (stringSlice source (i + 2) ((cursorIndex end - i) - 2))
                                       in if ((i >= prologueEnd) && textStartsAt text 0 "mlf:syntax")
                                            then
                                              Left
                                                ( lexError
                                                    file
                                                    cursor
                                                    "source syntax marker must occur in the prologue"
                                                )
                                            else validateSharedSource file source size end prologueEnd
                            else
                              if starts source size i 123 && starts source size (i + 1) 45 && starts source size (i + 2) 35
                                then
                                  if (i >= prologueEnd)
                                    then
                                      Left
                                        ( lexError
                                            file
                                            cursor
                                            "shared pragmas must occur in the prologue"
                                        )
                                    else case pragmaEnd
                                      file
                                      source
                                      size
                                      (advance 35 (advance 45 (advance 123 cursor))) of
                                      Left err -> Left err
                                      Right end -> validateSharedSource file source size end prologueEnd
                                else
                                  if starts source size i 123 && starts source size (i + 1) 45
                                    then case skipComment
                                      file
                                      source
                                      size
                                      1
                                      (advance 45 (advance 123 cursor)) of
                                      Left err -> Left err
                                      Right end -> validateSharedSource file source size end prologueEnd
                                    else
                                      if (c == 34)
                                        then case scanSourceQuoted file source size (advance c cursor) of
                                          Left err -> Left err
                                          -- The scanner has already checked every raw
                                          -- scalar with isPrint and every escape with
                                          -- sourceEscapeCode. Decoding the same span into
                                          -- SourceString chunks is needed only by the parser.
                                          Right end -> validateSharedSource file source size end prologueEnd
                                        else
                                          validateSharedSource
                                            file
                                            source
                                            size
                                            (advance c cursor)
                                            prologueEnd

sharedIdentifier :: String -> Bool
sharedIdentifier text =
  let size = stringLength text
      invalid c = not (sharedIdentifierFirst c || isDigit c || c == 95 || c == 39)
   in size
        > 0
        && sharedIdentifierFirst (stringCodeAt text 0)
        && not (stringAnyAt invalid text 1 size)

sharedIdentifierFirst :: Int -> Bool
sharedIdentifierFirst c = (((c >= 65) && (c <= 90)) || ((c >= 97) && (c <= 122)))

sharedValueOperators :: [String]
sharedValueOperators =
  [ "$",
    "+",
    "-",
    "*",
    "/",
    "%",
    "++",
    "==",
    "/=",
    "<",
    "<=",
    ">",
    ">=",
    "&&",
    "||",
    ">>=",
    ">>",
    "<*>",
    "<$",
    "*>",
    "<*"
  ]

-- Metadata stores unqualified method spellings. Use exactly the source
-- value-symbol alphabet, including dots inside a symbol such as <.>.
mlfValueOperator text =
  let size = stringLength text
   in size
        > 0
        && stringCodeAt text 0
        /= 58
        && not (textStartsAt text 0 "--")
        && not (stringAnyAt (\c -> not (isOperator c)) text 0 size)
        && not (elem eqString text ["::", "->", "<-", "=>", "=", "|", "\\", "..", "@", "~"])

adjacentTokens a b = tokenEndLine a == tokenLine b && tokenEndColumn a == tokenColumn b

scanMlfTokens file source = do
  scanned@(Scanned tokens _) <- scanSourceTokens file source
  validateSurfaceTokens True file tokens
  Right scanned

sharedPunctuation :: [String]
sharedPunctuation = append ("@" : "~" : "!" : "[" : "]" : ":" : sharedValueOperators) ["::", "->", "<-", "=>", "=", "|", ".", "..", "\\", "(", ")", "{", "}", ";", ",", "_"]

sharedValueOperatorSet :: Set String
sharedValueOperatorSet = Set.fromList compareString sharedValueOperators

sharedPunctuationSet :: Set String
sharedPunctuationSet = Set.fromList compareString sharedPunctuation

sharedQualifiedOperator text =
  stringLength text > 1 && stringCodeAt text 0 == 46 && Set.member compareString (stringSlice text 1 (stringLength text - 1)) sharedValueOperatorSet

-- The finite punctuation vocabulary is also the source of the ASCII
-- dispatch table. Boundary checks and their diagnostics still use token spans.
simpleSharedToken :: V.IndexVec Int Bool
simpleSharedToken =
  V.fromList
    ( map
        ( \c ->
            sharedIdentifierFirst c
              || isDigit c
              || c
              == 34
              || Set.member compareString (stringFromCode c) sharedPunctuationSet
        )
        (range 0 127)
    )

sharedTokenAllowed :: String -> Int -> Int -> Bool
sharedTokenAllowed text size first =
  if size == 0
    then False
    else
      if size == 1 && first >= 0 && first < 128
        then V.at simpleSharedToken (V.fromInt first)
        else
          if isDigit first || first == 34
            then True
            else
              if sharedIdentifierFirst first
                then sharedIdentifier text
                else Set.member compareString text sharedPunctuationSet || sharedQualifiedOperator text

validateSharedTokens :: String -> [Token] -> Either String ()
validateSharedTokens = validateSurfaceTokens False

validateSurfaceTokens :: Bool -> String -> [Token] -> Either String ()
validateSurfaceTokens mlf file tokens = case tokens of
  [] -> Right ()
  token : rest -> case validateSurfaceToken mlf file token rest of
    Left err -> Left err
    Right _ -> validateSurfaceTokens mlf file rest

validateSharedAt = validateSurfaceToken False

validateSurfaceToken mlf file token rest = do
  let text = tokenText token
      size = stringLength text
      first = if size > 0 then stringCodeAt text 0 else (0 - 1)
  unless
    (sharedTokenAllowed text size first || (mlf && (mlfValueOperator text || eqString text "`")))
    ( Left
        ( file
            ++ ( ":"
                   ++ ( showInt (tokenLine token)
                          ++ ( ":"
                                 ++ ( showInt (tokenColumn token)
                                        ++ ((if mlf then ": token is outside mlf-haskell-v1: " else ": token is outside shared-haskell-v1: ") ++ text)
                                    )
                             )
                      )
               )
        )
    )
  case rest of
    next : following ->
      let nextText = tokenText next
       in do
            when
              (first >= 65 && first <= 90)
              ( if not mlf
                  then
                    when
                      (eqString nextText "." || sharedQualifiedOperator nextText)
                      ( do
                          unless (adjacentTokens token next) (Left (file ++ ": qualified names must not contain whitespace before the dot"))
                          when
                            (eqString nextText ".")
                            ( case following of
                                final : _ -> unless (adjacentTokens next final) (Left (file ++ ": qualified names must not contain whitespace after the dot"))
                                [] -> Left (file ++ ": incomplete qualified name")
                            )
                      )
                  else
                    when
                      (eqString nextText ".")
                      ( if adjacentTokens token next
                          then case following of
                            final : _ -> unless (adjacentTokens next final) (Left (file ++ ": qualified names must not contain whitespace after the dot"))
                            [] -> Left (file ++ ": incomplete qualified name")
                          else case following of
                            final : _ ->
                              when
                                (adjacentTokens next final && sharedIdentifier (tokenText final))
                                (Left (file ++ ": qualified names must not contain whitespace before the dot"))
                            [] -> Right ()
                      )
              )
            when
              ( isDigit first
                  && adjacentTokens token next
                  && (sharedIdentifier nextText || eqString nextText ".")
              )
              (Left (file ++ ": malformed numeric token boundary"))
    _ -> Right ()

-- Cache consumers must bind this semantic identity as well as raw source bytes.
frontendSemanticVersion :: String
frontendSemanticVersion = "mlf-frontend/shared-haskell-v1/21"

builtinInterfaceVersion :: String
builtinInterfaceVersion = "mlf-primitive/shared-haskell-v1/20"

primitiveAbi :: String
primitiveAbi = "mlf-primitive-158-v14"
