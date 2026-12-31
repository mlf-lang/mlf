-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.Toml
  ( maxNestingDepth,
    parse,
    read,
  )
where

import qualified Bootstrap.Map as Map
import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive
import qualified Package.Json as J
import qualified Package.OS as O

maxNestingDepth :: Int
maxNestingDepth = 64

intMin64 :: Int
intMin64 = (0 - 9223372036854775807) - 1

data TableKind
  = TImplicit
  | TDotted
  | TExplicit
  | TInline

data TomlNode
  = NTable TableKind (Map String TomlNode)
  | NArrayTable [TomlNode]
  | NValue J.Json

parse :: String -> Either String J.Json
parse source =
  case parseDocument source 0 [] Map.empty of
    Left err -> Left err
    Right rootMap -> Right (nodeToJson (NTable TExplicit rootMap))

read :: String -> IO J.Json
read path =
  do
    present <- fileExists path
    O.require present ("missing TOML file: " ++ path)
    source <- readFile path
    case parse source of
      Left err -> O.fatal (path ++ (": " ++ err))
      Right value -> ioReturn value

-- Strict tail-recursive helpers for 2 MiB hard stack safety.

mapStrictRev :: forall a b. (a -> b) -> [a] -> [b] -> [b]
mapStrictRev f xs acc =
  case xs of
    [] -> S.reverse acc
    x : rest ->
      let y = f x
       in seq y (mapStrictRev f rest (y : acc))

mapStrict :: forall a b. (a -> b) -> [a] -> [b]
mapStrict f xs = mapStrictRev f xs []

nodeToJson :: TomlNode -> J.Json
nodeToJson node =
  case node of
    NValue value -> value
    NTable _ entries ->
      J.Object
        ( mapStrict
            (\entry -> case entry of (k, v) -> (k, nodeToJson v))
            (Map.toList entries)
        )
    NArrayTable revElems ->
      J.Array (mapStrict nodeToJson (S.reverse revElems))

freezeInline :: TomlNode -> TomlNode
freezeInline node =
  case node of
    NValue _ -> node
    NArrayTable _ -> node
    NTable kind entries ->
      case kind of
        TInline -> node
        _ -> NTable TInline (Map.map freezeInline entries)

-- Accurate 1-based line and column diagnostics computed on the cold error path.

failAt :: forall a. String -> Int -> String -> Either String a
failAt source offset message =
  let len = stringLength source
      target = if offset < 0 then 0 else if offset > len then len else offset
   in case lineColAt source target 0 1 1 of
        (line, col) ->
          Left
            ( "invalid TOML at line "
                ++ showInt line
                ++ ", column "
                ++ showInt col
                ++ ": "
                ++ message
            )

lineColAt :: String -> Int -> Int -> Int -> Int -> (Int, Int)
lineColAt source target i line col =
  if i >= target
    then (line, col)
    else
      let c = stringCodeAt source i
       in if c == 10
            then
              let nextLine = line + 1
               in seq nextLine (lineColAt source target (i + 1) nextLine 1)
            else
              if c == 13 && i + 1 < stringLength source && stringCodeAt source (i + 1) == 10
                then
                  if i + 1 == target
                    then (line, col)
                    else
                      let nextLine = line + 1
                       in seq nextLine (lineColAt source target (i + 2) nextLine 1)
                else
                  let nextCol = col + 1
                   in seq nextCol (lineColAt source target (i + 1) line nextCol)

-- Low-level character predicates and scanning helpers.

at :: String -> Int -> Int -> Bool
at source i code = i < stringLength source && stringCodeAt source i == code

startsAt :: String -> Int -> String -> Bool
startsAt source i token = startsAtFrom source i token 0

startsAtFrom :: String -> Int -> String -> Int -> Bool
startsAtFrom source i token j =
  j >= stringLength token
    || (at source (i + j) (stringCodeAt token j) && startsAtFrom source i token (j + 1))

isHorizSpace :: Int -> Bool
isHorizSpace c = c == 32 || c == 9

isBareKeyChar :: Int -> Bool
isBareKeyChar c =
  (c >= 65 && c <= 90)
    || (c >= 97 && c <= 122)
    || (c >= 48 && c <= 57)
    || c == 95
    || c == 45

isDecimalDigit :: Int -> Bool
isDecimalDigit c = c >= 48 && c <= 57

isOctalDigit :: Int -> Bool
isOctalDigit c = c >= 48 && c <= 55

isBinaryDigit :: Int -> Bool
isBinaryDigit c = c == 48 || c == 49

hexDigitValue :: Int -> Int
hexDigitValue c =
  if c >= 48 && c <= 57
    then c - 48
    else
      if c >= 65 && c <= 70
        then c - 55
        else if c >= 97 && c <= 102 then c - 87 else (0 - 1)

isForbiddenSingleLineControl :: Int -> Bool
isForbiddenSingleLineControl c =
  (c >= 0 && c <= 8) || (c >= 10 && c <= 31) || c == 127

isForbiddenMultilineControl :: Int -> Bool
isForbiddenMultilineControl c =
  (c >= 0 && c <= 8) || c == 11 || c == 12 || (c >= 14 && c <= 31) || c == 127

isValueDelimiter :: String -> Int -> Bool
isValueDelimiter source i =
  if i >= stringLength source
    then True
    else
      let c = stringCodeAt source i
       in c == 32
            || c == 9
            || c == 10
            || c == 13
            || c == 35
            || c == 44
            || c == 93
            || c == 125

skipHorizWs :: String -> Int -> Int
skipHorizWs source i =
  if i < stringLength source && isHorizSpace (stringCodeAt source i)
    then skipHorizWs source (i + 1)
    else i

skipComment :: String -> Int -> Either String Int
skipComment source i =
  if i >= stringLength source
    then Right i
    else
      let c = stringCodeAt source i
       in if c == 10
            then Right i
            else
              if c == 13
                then
                  if at source (i + 1) 10
                    then Right i
                    else failAt source i "bare carriage return is not allowed in comment"
                else
                  if isForbiddenSingleLineControl c
                    then failAt source i "control character is not allowed in comment"
                    else skipComment source (i + 1)

skipNewlinesAndComments :: String -> Int -> Either String Int
skipNewlinesAndComments source i =
  let j = skipHorizWs source i
   in if j >= stringLength source
        then Right j
        else
          let c = stringCodeAt source j
           in if c == 10
                then skipNewlinesAndComments source (j + 1)
                else
                  if c == 13
                    then
                      if at source (j + 1) 10
                        then skipNewlinesAndComments source (j + 2)
                        else failAt source j "bare carriage return is not allowed"
                    else
                      if c == 35
                        then case skipComment source (j + 1) of
                          Left err -> Left err
                          Right endComment -> skipNewlinesAndComments source endComment
                        else Right j

consumeStatementEnd :: String -> Int -> Either String Int
consumeStatementEnd source i =
  let j = skipHorizWs source i
   in if j >= stringLength source
        then Right j
        else
          let c = stringCodeAt source j
           in if c == 10
                then Right (j + 1)
                else
                  if c == 13
                    then
                      if at source (j + 1) 10
                        then Right (j + 2)
                        else failAt source j "bare carriage return is not allowed"
                    else
                      if c == 35
                        then case skipComment source (j + 1) of
                          Left err -> Left err
                          Right endComment ->
                            if endComment >= stringLength source
                              then Right endComment
                              else
                                if at source endComment 10
                                  then Right (endComment + 1)
                                  else
                                    if at source endComment 13 && at source (endComment + 1) 10
                                      then Right (endComment + 2)
                                      else failAt source endComment "bare carriage return is not allowed"
                        else failAt source j "expected newline or comment after statement"

-- Document-level parser loop (tail-recursive).

parseDocument ::
  String ->
  Int ->
  [String] ->
  Map String TomlNode ->
  Either String (Map String TomlNode)
parseDocument source i curPath rootMap =
  case skipNewlinesAndComments source i of
    Left err -> Left err
    Right j ->
      if j >= stringLength source
        then Right rootMap
        else
          let c = stringCodeAt source j
           in if c == 91
                then parseTableHeader source j rootMap
                else parseKeyValueStmt source j curPath rootMap

parseTableHeader ::
  String ->
  Int ->
  Map String TomlNode ->
  Either String (Map String TomlNode)
parseTableHeader source i rootMap =
  let isArrayTable = at source (i + 1) 91
      keyStart = skipHorizWs source (if isArrayTable then i + 2 else i + 1)
   in case parseKeyPath source keyStart maxNestingDepth of
        Left err -> Left err
        Right (path, afterKey) ->
          let closePos = skipHorizWs source afterKey
           in if isArrayTable
                then
                  if at source closePos 93 && at source (closePos + 1) 93
                    then case consumeStatementEnd source (closePos + 2) of
                      Left err -> Left err
                      Right nextPos ->
                        case openArrayTable source i path rootMap of
                          Left err -> Left err
                          Right nextRoot -> parseDocument source nextPos path nextRoot
                    else failAt source closePos "expected ']]' to close array-of-tables header"
                else
                  if at source closePos 93
                    then case consumeStatementEnd source (closePos + 1) of
                      Left err -> Left err
                      Right nextPos ->
                        case openTable source i path rootMap of
                          Left err -> Left err
                          Right nextRoot -> parseDocument source nextPos path nextRoot
                    else failAt source closePos "expected ']' to close table header"

parseKeyValueStmt ::
  String ->
  Int ->
  [String] ->
  Map String TomlNode ->
  Either String (Map String TomlNode)
parseKeyValueStmt source i curPath rootMap =
  let baseDepth = S.length curPath
   in case parseKeyPath source i (maxNestingDepth - baseDepth) of
        Left err -> Left err
        Right (relPath, afterKey) ->
          let eqPos = skipHorizWs source afterKey
           in if S.not (at source eqPos 61)
                then failAt source eqPos "expected '=' after key"
                else
                  let valPos = skipHorizWs source (eqPos + 1)
                      valDepth = baseDepth + S.length relPath
                   in case parseValue source valPos valDepth of
                        Left err -> Left err
                        Right (valNode, afterVal) ->
                          case consumeStatementEnd source afterVal of
                            Left err -> Left err
                            Right nextPos ->
                              case insertAtCur source i curPath relPath valNode rootMap of
                                Left err -> Left err
                                Right nextRoot -> parseDocument source nextPos curPath nextRoot

-- Table and key-path mutation semantics (strict TOML v1.0.0).

openTable ::
  String ->
  Int ->
  [String] ->
  Map String TomlNode ->
  Either String (Map String TomlNode)
openTable source pos path entries =
  case path of
    [] -> failAt source pos "empty table header"
    [k] ->
      case Map.lookup compareString k entries of
        Nothing -> Right (Map.insert compareString k (NTable TExplicit Map.empty) entries)
        Just existing ->
          case existing of
            NTable TImplicit sub ->
              Right (Map.insert compareString k (NTable TExplicit sub) entries)
            NTable TDotted _ ->
              failAt source pos ("cannot redefine table created via dotted key: " ++ k)
            NTable TExplicit _ ->
              failAt source pos ("cannot redefine table: " ++ k)
            NTable TInline _ ->
              failAt source pos ("cannot redefine inline table: " ++ k)
            NArrayTable _ ->
              failAt source pos ("cannot redefine array of tables as table: " ++ k)
            NValue _ ->
              failAt source pos ("cannot redefine value as table: " ++ k)
    k : rest ->
      case Map.lookup compareString k entries of
        Nothing ->
          case openTable source pos rest Map.empty of
            Left err -> Left err
            Right sub' ->
              Right (Map.insert compareString k (NTable TImplicit sub') entries)
        Just existing ->
          case existing of
            NTable TInline _ ->
              failAt source pos ("cannot extend inline table: " ++ k)
            NTable kind sub ->
              case openTable source pos rest sub of
                Left err -> Left err
                Right sub' ->
                  Right (Map.insert compareString k (NTable kind sub') entries)
            NArrayTable elems ->
              case elems of
                NTable kind sub : tailElems ->
                  case openTable source pos rest sub of
                    Left err -> Left err
                    Right sub' ->
                      Right
                        ( Map.insert
                            compareString
                            k
                            (NArrayTable (NTable kind sub' : tailElems))
                            entries
                        )
                _ -> failAt source pos ("invalid array-of-tables state: " ++ k)
            NValue _ ->
              failAt source pos ("cannot traverse non-table key: " ++ k)

openArrayTable ::
  String ->
  Int ->
  [String] ->
  Map String TomlNode ->
  Either String (Map String TomlNode)
openArrayTable source pos path entries =
  case path of
    [] -> failAt source pos "empty array-of-tables header"
    [k] ->
      case Map.lookup compareString k entries of
        Nothing ->
          Right
            ( Map.insert
                compareString
                k
                (NArrayTable [NTable TExplicit Map.empty])
                entries
            )
        Just existing ->
          case existing of
            NArrayTable elems ->
              Right
                ( Map.insert
                    compareString
                    k
                    (NArrayTable (NTable TExplicit Map.empty : elems))
                    entries
                )
            NTable _ _ ->
              failAt source pos ("cannot redefine table as array of tables: " ++ k)
            NValue _ ->
              failAt source pos ("cannot redefine value as array of tables: " ++ k)
    k : rest ->
      case Map.lookup compareString k entries of
        Nothing ->
          case openArrayTable source pos rest Map.empty of
            Left err -> Left err
            Right sub' ->
              Right (Map.insert compareString k (NTable TImplicit sub') entries)
        Just existing ->
          case existing of
            NTable TInline _ ->
              failAt source pos ("cannot extend inline table: " ++ k)
            NTable kind sub ->
              case openArrayTable source pos rest sub of
                Left err -> Left err
                Right sub' ->
                  Right (Map.insert compareString k (NTable kind sub') entries)
            NArrayTable elems ->
              case elems of
                NTable kind sub : tailElems ->
                  case openArrayTable source pos rest sub of
                    Left err -> Left err
                    Right sub' ->
                      Right
                        ( Map.insert
                            compareString
                            k
                            (NArrayTable (NTable kind sub' : tailElems))
                            entries
                        )
                _ -> failAt source pos ("invalid array-of-tables state: " ++ k)
            NValue _ ->
              failAt source pos ("cannot traverse non-table key: " ++ k)

insertAtCur ::
  String ->
  Int ->
  [String] ->
  [String] ->
  TomlNode ->
  Map String TomlNode ->
  Either String (Map String TomlNode)
insertAtCur source pos curPath relPath valNode entries =
  case curPath of
    [] -> insertDotted source pos relPath valNode entries
    c : cs ->
      case Map.lookup compareString c entries of
        Just (NTable kind sub) ->
          case insertAtCur source pos cs relPath valNode sub of
            Left err -> Left err
            Right sub' ->
              Right (Map.insert compareString c (NTable kind sub') entries)
        Just (NArrayTable elems) ->
          case elems of
            NTable kind sub : tailElems ->
              case insertAtCur source pos cs relPath valNode sub of
                Left err -> Left err
                Right sub' ->
                  Right
                    ( Map.insert
                        compareString
                        c
                        (NArrayTable (NTable kind sub' : tailElems))
                        entries
                    )
            _ -> failAt source pos ("invalid array-of-tables state: " ++ c)
        _ -> failAt source pos ("missing active table path segment: " ++ c)

insertDotted ::
  String ->
  Int ->
  [String] ->
  TomlNode ->
  Map String TomlNode ->
  Either String (Map String TomlNode)
insertDotted source pos path valNode entries =
  case path of
    [] -> failAt source pos "empty key path"
    [k] ->
      case Map.lookup compareString k entries of
        Nothing -> Right (Map.insert compareString k valNode entries)
        Just _ -> failAt source pos ("duplicate key: " ++ k)
    k : rest ->
      case Map.lookup compareString k entries of
        Nothing ->
          case insertDotted source pos rest valNode Map.empty of
            Left err -> Left err
            Right sub' ->
              Right (Map.insert compareString k (NTable TDotted sub') entries)
        Just existing ->
          case existing of
            NTable TDotted sub ->
              case insertDotted source pos rest valNode sub of
                Left err -> Left err
                Right sub' ->
                  Right (Map.insert compareString k (NTable TDotted sub') entries)
            NTable TImplicit sub ->
              case insertDotted source pos rest valNode sub of
                Left err -> Left err
                Right sub' ->
                  Right (Map.insert compareString k (NTable TDotted sub') entries)
            NTable TExplicit _ ->
              failAt source pos ("cannot extend explicit table via dotted key: " ++ k)
            NTable TInline _ ->
              failAt source pos ("cannot mutate inline table: " ++ k)
            NArrayTable _ ->
              failAt source pos ("cannot extend array of tables via dotted key: " ++ k)
            NValue _ ->
              failAt source pos ("cannot traverse non-table key: " ++ k)

-- Key path parsing.

parseKeyPath :: String -> Int -> Int -> Either String ([String], Int)
parseKeyPath source i remainingDepth =
  if remainingDepth <= 0
    then failAt source i "maximum nesting depth exceeded"
    else case parseKeySegment source i of
      Left err -> Left err
      Right (seg, afterSeg) ->
        parseKeyPathMore source afterSeg (remainingDepth - 1) [seg]

parseKeyPathMore :: String -> Int -> Int -> [String] -> Either String ([String], Int)
parseKeyPathMore source i remainingDepth revAcc =
  let j = skipHorizWs source i
   in if at source j 46
        then
          let nextStart = skipHorizWs source (j + 1)
           in if remainingDepth <= 0
                then failAt source nextStart "maximum nesting depth exceeded"
                else case parseKeySegment source nextStart of
                  Left err -> Left err
                  Right (seg, afterSeg) ->
                    parseKeyPathMore source afterSeg (remainingDepth - 1) (seg : revAcc)
        else Right (S.reverse revAcc, j)

parseKeySegment :: String -> Int -> Either String (String, Int)
parseKeySegment source i =
  if i >= stringLength source
    then failAt source i "expected key"
    else
      let c = stringCodeAt source i
       in if c == 34
            then
              if startsAt source i "\"\"\""
                then failAt source i "multiline string is not allowed as a key"
                else parseBasicString source (i + 1)
            else
              if c == 39
                then
                  if startsAt source i "'''"
                    then failAt source i "multiline literal string is not allowed as a key"
                    else parseLiteralString source (i + 1)
                else
                  if isBareKeyChar c
                    then
                      let end = scanBareKey source (i + 1)
                       in Right (stringSlice source i (end - i), end)
                    else failAt source i "expected bare or quoted key"

scanBareKey :: String -> Int -> Int
scanBareKey source i =
  if i < stringLength source && isBareKeyChar (stringCodeAt source i)
    then scanBareKey source (i + 1)
    else i

-- Value parsing (strings, arrays, inline tables, booleans, 64-bit signed ints).

parseValue :: String -> Int -> Int -> Either String (TomlNode, Int)
parseValue source i depth =
  if i >= stringLength source
    then failAt source i "expected value"
    else
      let c = stringCodeAt source i
       in if c == 10 || c == 13 || c == 35
            then failAt source i "expected value"
            else parseValueToken source i depth c

parseValueToken :: String -> Int -> Int -> Int -> Either String (TomlNode, Int)
parseValueToken source i depth c =
  if c == 34
            then
              if startsAt source i "\"\"\""
                then case parseMultilineBasicString source (i + 3) of
                  Left err -> Left err
                  Right (text, next) -> Right (NValue (J.String text), next)
                else case parseBasicString source (i + 1) of
                  Left err -> Left err
                  Right (text, next) -> Right (NValue (J.String text), next)
            else
              if c == 39
                then
                  if startsAt source i "'''"
                    then case parseMultilineLiteralString source (i + 3) of
                      Left err -> Left err
                      Right (text, next) -> Right (NValue (J.String text), next)
                    else case parseLiteralString source (i + 1) of
                      Left err -> Left err
                      Right (text, next) -> Right (NValue (J.String text), next)
                else
                  if c == 91
                    then
                      if depth >= maxNestingDepth
                        then failAt source i "maximum nesting depth exceeded"
                        else case parseArray source (i + 1) (depth + 1) of
                          Left err -> Left err
                          Right (arr, next) -> Right (NValue arr, next)
                    else
                      if c == 123
                        then
                          if depth >= maxNestingDepth
                            then failAt source i "maximum nesting depth exceeded"
                            else parseInlineTable source (i + 1) (depth + 1)
                        else
                          if c == 116 && startsAt source i "true" && isValueDelimiter source (i + 4)
                            then Right (NValue (J.Boolean True), i + 4)
                            else
                              if c == 102 && startsAt source i "false" && isValueDelimiter source (i + 5)
                                then Right (NValue (J.Boolean False), i + 5)
                                else
                                  if (c == 105 && startsAt source i "inf" && isValueDelimiter source (i + 3))
                                    || (c == 110 && startsAt source i "nan" && isValueDelimiter source (i + 3))
                                    then failAt source i "unsupported TOML float value"
                                    else
                                      if c == 43 || c == 45 || isDecimalDigit c
                                        then case parseInteger source i of
                                          Left err -> Left err
                                          Right (numVal, next) -> Right (NValue numVal, next)
                                        else failAt source i "unexpected token while parsing value"

-- String parsers (all 4 TOML v1.0.0 forms, chunked and tail-recursive).

finishChunks :: String -> Int -> Int -> [String] -> String
finishChunks source start end chunks =
  case chunks of
    [] -> stringSlice source start (end - start)
    _ ->
      let tailSlice = stringSlice source start (end - start)
          allChunks = if stringLength tailSlice == 0 then chunks else tailSlice : chunks
       in concatStringList (S.reverse allChunks)

pushSlice :: String -> Int -> Int -> [String] -> [String]
pushSlice source start end chunks =
  if end <= start
    then chunks
    else stringSlice source start (end - start) : chunks

parseBasicString :: String -> Int -> Either String (String, Int)
parseBasicString source start = parseBasicChunks source start start []

parseBasicChunks :: String -> Int -> Int -> [String] -> Either String (String, Int)
parseBasicChunks source start i chunks =
  if i >= stringLength source
    then failAt source i "unterminated basic string"
    else
      let c = stringCodeAt source i
       in if c == 34
            then Right (finishChunks source start i chunks, i + 1)
            else
              if c == 92
                then case parseEscape source (i + 1) of
                  Left err -> Left err
                  Right (esc, next) ->
                    let chunks' = esc : pushSlice source start i chunks
                     in parseBasicChunks source next next chunks'
                else
                  if isForbiddenSingleLineControl c
                    then
                      if c == 10 || c == 13
                        then failAt source i "newline is not allowed in single-line basic string"
                        else failAt source i "control character is not allowed in basic string"
                    else parseBasicChunks source start (i + 1) chunks

parseLiteralString :: String -> Int -> Either String (String, Int)
parseLiteralString source start = parseLiteralScan source start start

parseLiteralScan :: String -> Int -> Int -> Either String (String, Int)
parseLiteralScan source start i =
  if i >= stringLength source
    then failAt source i "unterminated literal string"
    else
      let c = stringCodeAt source i
       in if c == 39
            then Right (stringSlice source start (i - start), i + 1)
            else
              if isForbiddenSingleLineControl c
                then
                  if c == 10 || c == 13
                    then failAt source i "newline is not allowed in single-line literal string"
                    else failAt source i "control character is not allowed in literal string"
                else parseLiteralScan source start (i + 1)

trimLeadingNewline :: String -> Int -> Either String Int
trimLeadingNewline source i =
  if at source i 10
    then Right (i + 1)
    else
      if at source i 13
        then
          if at source (i + 1) 10
            then Right (i + 2)
            else failAt source i "bare carriage return is not allowed"
        else Right i

countSameChar :: String -> Int -> Int -> Int
countSameChar source i code =
  if i < stringLength source && stringCodeAt source i == code
    then countSameChar source (i + 1) code
    else i

parseMultilineBasicString :: String -> Int -> Either String (String, Int)
parseMultilineBasicString source i =
  case trimLeadingNewline source i of
    Left err -> Left err
    Right start -> parseMlBasicChunks source start start []

parseMlBasicChunks :: String -> Int -> Int -> [String] -> Either String (String, Int)
parseMlBasicChunks source start i chunks =
  if i >= stringLength source
    then failAt source i "unterminated multiline basic string"
    else
      let c = stringCodeAt source i
       in if c == 34
            then
              let endQ = countSameChar source i 34
                  runLen = endQ - i
               in if runLen < 3
                    then parseMlBasicChunks source start endQ chunks
                    else
                      if runLen <= 5
                        then Right (finishChunks source start (i + (runLen - 3)) chunks, endQ)
                        else failAt source i "too many consecutive quotes in multiline basic string"
            else
              if c == 92
                then
                  if i + 1 >= stringLength source
                    then failAt source (i + 1) "unterminated escape in multiline basic string"
                    else
                      let nextC = stringCodeAt source (i + 1)
                          chunks' = pushSlice source start i chunks
                       in if nextC == 32 || nextC == 9 || nextC == 10 || nextC == 13
                            then case skipLineEndingBackslash source (i + 1) of
                              Left err -> Left err
                              Right afterTrim -> parseMlBasicChunks source afterTrim afterTrim chunks'
                            else case parseEscape source (i + 1) of
                              Left err -> Left err
                              Right (esc, next) ->
                                parseMlBasicChunks source next next (esc : chunks')
                else
                  if c == 13
                    then
                      if at source (i + 1) 10
                        then
                          let chunks' = "\n" : pushSlice source start i chunks
                           in parseMlBasicChunks source (i + 2) (i + 2) chunks'
                        else failAt source i "bare carriage return is not allowed in multiline string"
                    else
                      if isForbiddenMultilineControl c
                        then failAt source i "control character is not allowed in multiline basic string"
                        else parseMlBasicChunks source start (i + 1) chunks

skipLineEndingBackslash :: String -> Int -> Either String Int
skipLineEndingBackslash source i =
  let j = skipHorizWs source i
   in if at source j 10
        then skipTrimmedWs source (j + 1)
        else
          if at source j 13
            then
              if at source (j + 1) 10
                then skipTrimmedWs source (j + 2)
                else failAt source j "bare carriage return is not allowed in line-ending backslash"
            else failAt source i "invalid escape sequence"

skipTrimmedWs :: String -> Int -> Either String Int
skipTrimmedWs source i =
  if i >= stringLength source
    then Right i
    else
      let c = stringCodeAt source i
       in if c == 32 || c == 9 || c == 10
            then skipTrimmedWs source (i + 1)
            else
              if c == 13
                then
                  if at source (i + 1) 10
                    then skipTrimmedWs source (i + 2)
                    else failAt source i "bare carriage return is not allowed in multiline string"
                else Right i

parseMultilineLiteralString :: String -> Int -> Either String (String, Int)
parseMultilineLiteralString source i =
  case trimLeadingNewline source i of
    Left err -> Left err
    Right start -> parseMlLiteralChunks source start start []

parseMlLiteralChunks :: String -> Int -> Int -> [String] -> Either String (String, Int)
parseMlLiteralChunks source start i chunks =
  if i >= stringLength source
    then failAt source i "unterminated multiline literal string"
    else
      let c = stringCodeAt source i
       in if c == 39
            then
              let endQ = countSameChar source i 39
                  runLen = endQ - i
               in if runLen < 3
                    then parseMlLiteralChunks source start endQ chunks
                    else
                      if runLen <= 5
                        then Right (finishChunks source start (i + (runLen - 3)) chunks, endQ)
                        else failAt source i "too many consecutive quotes in multiline literal string"
            else
              if c == 13
                then
                  if at source (i + 1) 10
                    then
                      let chunks' = "\n" : pushSlice source start i chunks
                       in parseMlLiteralChunks source (i + 2) (i + 2) chunks'
                    else failAt source i "bare carriage return is not allowed in multiline literal string"
                else
                  if isForbiddenMultilineControl c
                    then failAt source i "control character is not allowed in multiline literal string"
                    else parseMlLiteralChunks source start (i + 1) chunks

parseEscape :: String -> Int -> Either String (String, Int)
parseEscape source i =
  if i >= stringLength source
    then failAt source i "unterminated escape sequence"
    else
      let c = stringCodeAt source i
       in if c == 98
            then Right (stringFromCode 8, i + 1)
            else
              if c == 116
                then Right (stringFromCode 9, i + 1)
                else
                  if c == 110
                    then Right (stringFromCode 10, i + 1)
                    else
                      if c == 102
                        then Right (stringFromCode 12, i + 1)
                        else
                          if c == 114
                            then Right (stringFromCode 13, i + 1)
                            else
                              if c == 34
                                then Right ("\"", i + 1)
                                else
                                  if c == 92
                                    then Right ("\\", i + 1)
                                    else
                                      if c == 117
                                        then parseUnicodeEscape source (i + 1) 4
                                        else
                                          if c == 85
                                            then parseUnicodeEscape source (i + 1) 8
                                            else failAt source i "invalid escape sequence"

parseUnicodeEscape :: String -> Int -> Int -> Either String (String, Int)
parseUnicodeEscape source start digitsNeeded =
  case parseHexFixed source start digitsNeeded 0 of
    Left err -> Left err
    Right code ->
      if code > 1114111 || (code >= 55296 && code <= 57343)
        then failAt source start "invalid Unicode scalar value in escape"
        else Right (stringFromCode code, start + digitsNeeded)

parseHexFixed :: String -> Int -> Int -> Int -> Either String Int
parseHexFixed source i remaining acc =
  if remaining == 0
    then Right acc
    else
      if i >= stringLength source
        then failAt source i "truncated Unicode escape"
        else
          let d = hexDigitValue (stringCodeAt source i)
           in if d < 0
                then failAt source i "invalid hex digit in Unicode escape"
                else
                  let nextAcc = (acc * 16) + d
                   in seq nextAcc (parseHexFixed source (i + 1) (remaining - 1) nextAcc)

-- 64-bit signed integer parser (decimal, 0x, 0o, 0b; strict overflow & float/datetime rejection).

intToDecimal :: Int -> String
intToDecimal n =
  if n == intMin64 then "-9223372036854775808" else showInt n

parseInteger :: String -> Int -> Either String (J.Json, Int)
parseInteger source i =
  let c = stringCodeAt source i
   in if c == 43 || c == 45
        then
          let isNeg = c == 45
              p = i + 1
           in if p >= stringLength source
                then failAt source i "expected digits after sign"
                else
                  if (startsAt source p "inf" && isValueDelimiter source (p + 3))
                    || (startsAt source p "nan" && isValueDelimiter source (p + 3))
                    then failAt source i "unsupported TOML float value"
                    else
                      if at source p 48
                        && p + 1 < stringLength source
                        && ( at source (p + 1) 120
                               || at source (p + 1) 111
                               || at source (p + 1) 98
                               || at source (p + 1) 88
                               || at source (p + 1) 79
                               || at source (p + 1) 66
                           )
                        then failAt source i "sign is not allowed on prefixed integer"
                        else parseDecimalBody source i p isNeg
        else
          if c == 48 && i + 1 < stringLength source
            then
              let c2 = stringCodeAt source (i + 1)
               in if c2 == 120
                    then parseRadixInt source i (i + 2) 16 576460752303423487 15
                    else
                      if c2 == 111
                        then parseRadixInt source i (i + 2) 8 1152921504606846975 7
                        else
                          if c2 == 98
                            then parseRadixInt source i (i + 2) 2 4611686018427387903 1
                            else parseDecimalBody source i i False
            else parseDecimalBody source i i False

parseDecimalBody :: String -> Int -> Int -> Bool -> Either String (J.Json, Int)
parseDecimalBody source tokenStart p isNeg =
  if p >= stringLength source || S.not (isDecimalDigit (stringCodeAt source p))
    then failAt source p "expected decimal digit"
    else
      let d0 = stringCodeAt source p - 48
       in if d0 == 0
            then
              let next = p + 1
               in if next < stringLength source
                    && (isDecimalDigit (stringCodeAt source next) || stringCodeAt source next == 95)
                    then failAt source next "leading zero is not allowed in decimal integer"
                    else checkPostInt source tokenStart next 0
            else
              let initAcc = if isNeg then 0 - d0 else d0
               in seq initAcc (parseDecimalLoop source tokenStart (p + 1) isNeg initAcc)

parseDecimalLoop :: String -> Int -> Int -> Bool -> Int -> Either String (J.Json, Int)
parseDecimalLoop source tokenStart i isNeg acc =
  if i >= stringLength source
    then Right (J.Number (intToDecimal acc), i)
    else
      let c = stringCodeAt source i
       in if c == 95
            then
              if i + 1 < stringLength source && isDecimalDigit (stringCodeAt source (i + 1))
                then parseDecimalDigit source tokenStart (i + 1) isNeg acc
                else failAt source i "underscore in integer must be followed by a digit"
            else
              if isDecimalDigit c
                then parseDecimalDigit source tokenStart i isNeg acc
                else checkPostInt source tokenStart i acc

parseDecimalDigit :: String -> Int -> Int -> Bool -> Int -> Either String (J.Json, Int)
parseDecimalDigit source tokenStart i isNeg acc =
  let d = stringCodeAt source i - 48
   in if isNeg
        then
          if acc < (0 - 922337203685477580)
            || (acc == (0 - 922337203685477580) && d > 8)
            then failAt source tokenStart "integer underflow (64-bit signed range exceeded)"
            else
              let nextAcc = (acc * 10) - d
               in seq nextAcc (parseDecimalLoop source tokenStart (i + 1) True nextAcc)
        else
          if acc > 922337203685477580
            || (acc == 922337203685477580 && d > 7)
            then failAt source tokenStart "integer overflow (64-bit signed range exceeded)"
            else
              let nextAcc = (acc * 10) + d
               in seq nextAcc (parseDecimalLoop source tokenStart (i + 1) False nextAcc)

checkPostInt :: String -> Int -> Int -> Int -> Either String (J.Json, Int)
checkPostInt source tokenStart i acc =
  if i >= stringLength source
    then Right (J.Number (intToDecimal acc), i)
    else
      let c = stringCodeAt source i
       in if c == 46 || c == 101 || c == 69
            then failAt source tokenStart "unsupported TOML float value"
            else
              if c == 45 || c == 58
                then failAt source tokenStart "unsupported TOML datetime/time value"
                else
                  if isValueDelimiter source i
                    then Right (J.Number (intToDecimal acc), i)
                    else failAt source i "invalid character in integer literal"

radixDigitValue :: Int -> Int -> Int
radixDigitValue base c =
  if base == 16
    then hexDigitValue c
    else
      if base == 8
        then if isOctalDigit c then c - 48 else (0 - 1)
        else if isBinaryDigit c then c - 48 else (0 - 1)

parseRadixInt :: String -> Int -> Int -> Int -> Int -> Int -> Either String (J.Json, Int)
parseRadixInt source tokenStart p base maxDiv maxRem =
  if p >= stringLength source || isValueDelimiter source p
    then failAt source p "expected digit after integer base prefix"
    else
      let d0 = radixDigitValue base (stringCodeAt source p)
       in if d0 < 0
            then failAt source p "expected valid digit after integer base prefix"
            else parseRadixLoop source tokenStart (p + 1) base maxDiv maxRem d0

parseRadixLoop :: String -> Int -> Int -> Int -> Int -> Int -> Int -> Either String (J.Json, Int)
parseRadixLoop source tokenStart i base maxDiv maxRem acc =
  if i >= stringLength source
    then Right (J.Number (intToDecimal acc), i)
    else
      let c = stringCodeAt source i
       in if c == 95
            then
              if i + 1 < stringLength source && radixDigitValue base (stringCodeAt source (i + 1)) >= 0
                then parseRadixDigit source tokenStart (i + 1) base maxDiv maxRem acc
                else failAt source i "underscore in prefixed integer must be followed by a valid digit"
            else
              let d = radixDigitValue base c
               in if d >= 0
                    then parseRadixDigit source tokenStart i base maxDiv maxRem acc
                    else
                      if isValueDelimiter source i
                        then Right (J.Number (intToDecimal acc), i)
                        else failAt source i "invalid character in prefixed integer literal"

parseRadixDigit :: String -> Int -> Int -> Int -> Int -> Int -> Int -> Either String (J.Json, Int)
parseRadixDigit source tokenStart i base maxDiv maxRem acc =
  let d = radixDigitValue base (stringCodeAt source i)
   in if acc > maxDiv || (acc == maxDiv && d > maxRem)
        then failAt source tokenStart "integer overflow (64-bit signed range exceeded)"
        else
          let nextAcc = (acc * base) + d
           in seq nextAcc (parseRadixLoop source tokenStart (i + 1) base maxDiv maxRem nextAcc)

-- Array parser (multi-line, comments and trailing comma allowed, tail-recursive loop).

parseArray :: String -> Int -> Int -> Either String (J.Json, Int)
parseArray source i depth =
  case skipNewlinesAndComments source i of
    Left err -> Left err
    Right j ->
      if at source j 93
        then Right (J.Array [], j + 1)
        else parseArrayElems source j depth []

parseArrayElems :: String -> Int -> Int -> [J.Json] -> Either String (J.Json, Int)
parseArrayElems source i depth revAcc =
  case parseValue source i depth of
    Left err -> Left err
    Right (valNode, afterVal) ->
      let elemJson = nodeToJson valNode
       in seq
            elemJson
            ( case skipNewlinesAndComments source afterVal of
                Left err -> Left err
                Right sepPos ->
                  if at source sepPos 93
                    then Right (J.Array (S.reverse (elemJson : revAcc)), sepPos + 1)
                    else
                      if at source sepPos 44
                        then case skipNewlinesAndComments source (sepPos + 1) of
                          Left err -> Left err
                          Right nextPos ->
                            if at source nextPos 93
                              then Right (J.Array (S.reverse (elemJson : revAcc)), nextPos + 1)
                              else parseArrayElems source nextPos depth (elemJson : revAcc)
                        else failAt source sepPos "expected ',' or ']' in array"
            )

-- Inline table parser (single-line only, no comments, no trailing comma, frozen on close).

parseInlineTable :: String -> Int -> Int -> Either String (TomlNode, Int)
parseInlineTable source i depth =
  let j = skipHorizWs source i
   in if at source j 125
        then Right (NTable TInline Map.empty, j + 1)
        else parseInlineEntries source j depth Map.empty

parseInlineEntries ::
  String ->
  Int ->
  Int ->
  Map String TomlNode ->
  Either String (TomlNode, Int)
parseInlineEntries source i depth entries =
  let j = skipHorizWs source i
   in case parseKeyPath source j (maxNestingDepth - depth) of
        Left err -> Left err
        Right (keyPath, afterKey) ->
          let eqPos = skipHorizWs source afterKey
           in if S.not (at source eqPos 61)
                then failAt source eqPos "expected '=' in inline table entry"
                else
                  let valPos = skipHorizWs source (eqPos + 1)
                      valDepth = depth + S.length keyPath
                   in case parseValue source valPos valDepth of
                        Left err -> Left err
                        Right (valNode, afterVal) ->
                          case insertDotted source j keyPath valNode entries of
                            Left err -> Left err
                            Right entries' ->
                              let sepPos = skipHorizWs source afterVal
                               in if at source sepPos 125
                                    then Right (freezeInline (NTable TInline entries'), sepPos + 1)
                                    else
                                      if at source sepPos 44
                                        then
                                          let nextPos = skipHorizWs source (sepPos + 1)
                                           in if at source nextPos 125
                                                then failAt source sepPos "trailing comma is not allowed in inline table"
                                                else parseInlineEntries source nextPos depth entries'
                                        else failAt source sepPos "expected ',' or '}' in inline table"
