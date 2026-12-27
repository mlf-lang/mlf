-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Parsec where

import Bootstrap.Lexer
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- While measuring a span, keep the input cell of its last whole token.
-- A split symbol leaves a suffix in the same slot. Reusing the input
-- cell needs no counter or extra allocation for each consumed token.
data ParseState = ParseState String [Token] Token SourceSyntax Bool String String [Token]

-- Static per-module parser context shared across direct-style cursors.
-- Keep fields lazy so directToParser matches ParseState laziness on unused fields.
data ParseEnv = ParseEnv String Token SourceSyntax Bool String String

-- Direct-style parser result carrying only the advancing cursor and
-- strict consumed flag, avoiding per-token 8-field ParseState copies.
data CResult a
  = COk a [Token] [Token] !Bool
  | CErr String [Token] [Token] !Bool

envWithModule :: String -> ParseEnv -> ParseEnv
envWithModule name (ParseEnv file finish syntax allowTupleSections _ packageName) =
  ParseEnv file finish syntax allowTupleSections name packageName

peSyntax :: ParseEnv -> SourceSyntax
peSyntax (ParseEnv _ _ syntax _ _ _) = syntax

peAllowTupleSections :: ParseEnv -> Bool
peAllowTupleSections (ParseEnv _ _ _ allow _ _) = allow

cursorToken :: ParseEnv -> [Token] -> Token
cursorToken (ParseEnv _ finish _ _ _ _) tokens =
  case tokens of
    [] -> finish
    t : _ -> t

cursorOffset :: ParseEnv -> [Token] -> Int
cursorOffset env tokens =
  let token = cursorToken env tokens
   in ((tokenLine token * 1000000) + tokenColumn token)

cursorError :: ParseEnv -> [Token] -> String -> String
cursorError (ParseEnv file finish _ _ _ _) tokens message =
  let token =
        case tokens of
          [] -> finish
          t : _ -> t
   in ( file
          ++ ( ":"
                 ++ (showInt (tokenLine token) ++ (":" ++ (showInt (tokenColumn token) ++ (": " ++ message))))
             )
      )

directToParser :: forall a. (ParseEnv -> [Token] -> [Token] -> CResult a) -> Parser a
directToParser run =
  Parser
    ( \state -> case state of
        ParseState file tokens finish syntax allowTupleSections owner packageName previous ->
          let env = ParseEnv file finish syntax allowTupleSections owner packageName
           in case run env tokens previous of
                COk value rest endPrev used ->
                  PSuccess value (ParseState file rest finish syntax allowTupleSections owner packageName endPrev) used
                CErr message rest endPrev used ->
                  PFailure message (ParseState file rest finish syntax allowTupleSections owner packageName endPrev) used
    )

parserToDirect :: forall a. Parser a -> ParseEnv -> [Token] -> [Token] -> CResult a
parserToDirect parser (ParseEnv file finish syntax allowTupleSections owner packageName) tokens previous =
  case pRun parser (ParseState file tokens finish syntax allowTupleSections owner packageName previous) of
    PSuccess value (ParseState _ rest _ _ _ _ _ endPrev) used -> COk value rest endPrev used
    PFailure message (ParseState _ rest _ _ _ _ _ endPrev) used -> CErr message rest endPrev used

cToken :: String -> ParseEnv -> [Token] -> [Token] -> CResult String
cToken spelling _ tokens previous =
  case tokens of
    [] -> CErr ("unexpected end of input; expected " ++ spelling) tokens previous False
    t : rest ->
      if eqString spelling (tokenText t)
        then COk (tokenText t) rest tokens True
        else CErr ("unexpected " ++ (tokenText t ++ ("; expected " ++ spelling))) tokens previous False

cSymbolPrefix :: String -> ParseEnv -> [Token] -> [Token] -> CResult String
cSymbolPrefix symbol _ tokens previous =
  case tokens of
    Token text line column endLine endColumn : rest ->
      let size = stringLength symbol
       in if ((stringLength text >= size) && eqString symbol (stringSlice text 0 size))
            then
              if stringLength text == size
                then COk symbol rest tokens True
                else
                  COk
                    symbol
                    ( Token
                        (stringSlice text size (stringLength text - size))
                        line
                        (column + size)
                        endLine
                        endColumn
                        : rest
                    )
                    previous
                    True
            else CErr ("expected " ++ symbol) tokens previous False
    [] -> CErr ("expected " ++ symbol) tokens previous False

cTry :: forall a. (ParseEnv -> [Token] -> [Token] -> CResult a) -> ParseEnv -> [Token] -> [Token] -> CResult a
cTry run env tokens previous =
  case run env tokens previous of
    CErr message rest endPrev _ -> CErr message rest endPrev False
    result -> result

cChoice ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult a
cChoice first second env tokens previous =
  case first env tokens previous of
    a@(CErr _ firstTokens _ False) ->
      case second env tokens previous of
        b@(CErr _ secondTokens _ False) ->
          if cursorOffset env firstTokens > cursorOffset env secondTokens
            then a
            else b
        result -> result
    result -> result

cSpanStartingAt ::
  forall a.
  [Token] ->
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult (SourceSpan, a)
cSpanStartingAt originalTokens run env tokens previous =
  case run env tokens [] of
    CErr message rest endPrev used ->
      let restored = case endPrev of [] -> previous; _ -> endPrev
       in CErr message rest restored used
    COk value rest endPrev used ->
      case env of
        ParseEnv path eof _ _ name pkg ->
          case originalTokens of
            Token _ sl sc el1 ec1 : _ ->
              case endPrev of
                Token _ _ _ el ec : _ ->
                  let loc = SourceSpan pkg name path sl sc el ec
                   in seq loc (COk (loc, value) rest endPrev used)
                [] ->
                  let loc = SourceSpan pkg name path sl sc el1 ec1
                   in seq loc (COk (loc, value) rest previous used)
            [] ->
              case endPrev of
                Token _ _ _ el ec : _ ->
                  let loc = SourceSpan pkg name path (tokenLine eof) (tokenColumn eof) el ec
                   in seq loc (COk (loc, value) rest endPrev used)
                [] ->
                  let loc = SourceSpan pkg name path (tokenLine eof) (tokenColumn eof) (tokenEndLine eof) (tokenEndColumn eof)
                   in seq loc (COk (loc, value) rest previous used)

cWithSpan ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult (SourceSpan, a)
cWithSpan run env tokens previous = cSpanStartingAt tokens run env tokens previous

cDelimited ::
  forall a.
  String ->
  String ->
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult a
cDelimited open close run env tokens previous =
  case tokens of
    [] -> CErr ("unexpected end of input; expected " ++ open) tokens previous False
    t : rest ->
      if eqString open (tokenText t)
        then case run env rest tokens of
          CErr message endTokens endPrev _ -> CErr message endTokens endPrev True
          COk value s2 prev2 _ ->
            case s2 of
              [] -> CErr ("unexpected end of input; expected " ++ close) s2 prev2 True
              t2 : rest2 ->
                if eqString close (tokenText t2)
                  then COk value rest2 s2 True
                  else CErr ("unexpected " ++ (tokenText t2 ++ ("; expected " ++ close))) s2 prev2 True
        else CErr ("unexpected " ++ (tokenText t ++ ("; expected " ++ open))) tokens previous False

cParens ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult a
cParens = cDelimited "(" ")"

cBraces ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult a
cBraces = cDelimited "{" "}"

cManyLoop ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [a] ->
  [Token] ->
  [Token] ->
  Bool ->
  CResult [a]
cManyLoop run env acc tokens previous consumed =
  case run env tokens previous of
    COk value next nextPrev step ->
      let acc' = value : acc
          consumed' = consumed || step
       in seq acc' (seq consumed' (cManyLoop run env acc' next nextPrev consumed'))
    CErr message endTokens endPrev True -> CErr message endTokens endPrev True
    CErr _ _ _ False ->
      let out = reverse acc
       in seq out (COk out tokens previous consumed)

cMany ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult [a]
cMany run env tokens previous = cManyLoop run env [] tokens previous False

cSome ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult [a]
cSome run env tokens previous =
  case run env tokens previous of
    CErr message endTokens endPrev consumed -> CErr message endTokens endPrev consumed
    COk value next nextPrev consumed -> cManyLoop run env [value] next nextPrev consumed

cSepByToken1 ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  String ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult [a]
cSepByToken1 run sep env tokens previous =
  case run env tokens previous of
    CErr message endTokens endPrev consumed -> CErr message endTokens endPrev consumed
    COk first next nextPrev consumed -> cSepByTokenTail run sep env [first] next nextPrev consumed

cSepByToken ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  String ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult [a]
cSepByToken run sep env tokens previous =
  case run env tokens previous of
    COk first next nextPrev consumed -> cSepByTokenTail run sep env [first] next nextPrev consumed
    CErr _ _ _ False -> COk [] tokens previous False
    CErr message endTokens endPrev True -> CErr message endTokens endPrev True

cSepByTokenTail ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  String ->
  ParseEnv ->
  [a] ->
  [Token] ->
  [Token] ->
  Bool ->
  CResult [a]
cSepByTokenTail run sep env acc tokens previous consumed =
  case tokens of
    t : rest ->
      if eqString sep (tokenText t)
        then case run env rest tokens of
          COk value next nextPrev _ ->
            let acc' = value : acc
             in seq acc' (cSepByTokenTail run sep env acc' next nextPrev True)
          CErr message endTokens endPrev _ -> CErr message endTokens endPrev True
        else
          let out = reverse acc
           in seq out (COk out tokens previous consumed)
    [] ->
      let out = reverse acc
       in seq out (COk out tokens previous consumed)

cSepEndByToken1 ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  String ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult [a]
cSepEndByToken1 run sep env tokens previous =
  case run env tokens previous of
    CErr message endTokens endPrev consumed -> CErr message endTokens endPrev consumed
    COk first next nextPrev consumed -> cSepEndByTokenTail run sep env [first] next nextPrev consumed

cSepEndByToken ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  String ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult [a]
cSepEndByToken run sep env tokens previous =
  case run env tokens previous of
    COk first next nextPrev consumed -> cSepEndByTokenTail run sep env [first] next nextPrev consumed
    CErr _ _ _ False -> COk [] tokens previous False
    CErr message endTokens endPrev True -> CErr message endTokens endPrev True

cSepEndByTokenTail ::
  forall a.
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  String ->
  ParseEnv ->
  [a] ->
  [Token] ->
  [Token] ->
  Bool ->
  CResult [a]
cSepEndByTokenTail run sep env acc tokens previous consumed =
  case tokens of
    t : rest ->
      if eqString sep (tokenText t)
        then case run env rest tokens of
          COk value next nextPrev _ ->
            let acc' = value : acc
             in seq acc' (cSepEndByTokenTail run sep env acc' next nextPrev True)
          CErr _ _ _ False ->
            let out = reverse acc
             in seq out (COk out rest tokens True)
          CErr message endTokens endPrev True -> CErr message endTokens endPrev True
        else
          let out = reverse acc
           in seq out (COk out tokens previous consumed)
    [] ->
      let out = reverse acc
       in seq out (COk out tokens previous consumed)

runDirectWithProfileAndTupleSectionsInPackage ::
  forall a.
  String ->
  SourceSyntax ->
  Bool ->
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  String ->
  Scanned ->
  Either String a
runDirectWithProfileAndTupleSectionsInPackage sourcePackage syntax allowTupleSections run file (Scanned tokens finish) =
  let env = ParseEnv file finish syntax allowTupleSections "Main" sourcePackage
   in case run env tokens [] of
        CErr message endTokens _ _ -> Left (cursorError env endTokens message)
        COk value rest _ _ ->
          case rest of
            [] -> Right value
            t : _ -> Left (cursorError env rest ("unexpected " ++ (tokenText t ++ "; expected end of input")))

initialParseState :: String -> [Token] -> Token -> SourceSyntax -> String -> String -> ParseState
initialParseState file tokens finish syntax owner packageName =
  initialParseStateWithTupleSections file tokens finish syntax True owner packageName

initialParseStateWithTupleSections :: String -> [Token] -> Token -> SourceSyntax -> Bool -> String -> String -> ParseState
initialParseStateWithTupleSections file tokens finish syntax allowTupleSections owner packageName =
  ParseState file tokens finish syntax allowTupleSections owner packageName []

data PResult a = PSuccess a ParseState Bool | PFailure String ParseState Bool

data Parser a = Parser (ParseState -> PResult a)

pRun :: forall a. Parser a -> ParseState -> PResult a
pRun (Parser action) state = action state

pPure :: forall a. a -> Parser a
pPure value = Parser (\state -> PSuccess value state False)

pBind :: forall a b. Parser a -> (a -> Parser b) -> Parser b
pBind parser next =
  Parser
    ( \state ->
        case pRun parser state of
          PFailure message end consumed -> PFailure message end consumed
          PSuccess value middle consumed ->
            case pRun (next value) middle of
              PSuccess result end consumedNext -> PSuccess result end (consumed || consumedNext)
              PFailure message end consumedNext -> PFailure message end (consumed || consumedNext)
    )

pMap :: forall a b. (a -> b) -> Parser a -> Parser b
pMap f parser =
  Parser
    ( \state ->
        case pRun parser state of
          PSuccess value end consumed -> PSuccess (f value) end consumed
          PFailure message end consumed -> PFailure message end consumed
    )

pThen :: forall a b. Parser a -> Parser b -> Parser b
pThen first second =
  Parser
    ( \state ->
        case pRun first state of
          PFailure message end consumed -> PFailure message end consumed
          PSuccess _ middle consumed ->
            case pRun second middle of
              PSuccess result end consumedNext -> PSuccess result end (consumed || consumedNext)
              PFailure message end consumedNext -> PFailure message end (consumed || consumedNext)
    )

pBefore :: forall a b. Parser a -> Parser b -> Parser a
pBefore first second =
  Parser
    ( \state ->
        case pRun first state of
          PFailure message end consumed -> PFailure message end consumed
          PSuccess a middle consumed ->
            case pRun second middle of
              PSuccess _ end consumedNext -> PSuccess a end (consumed || consumedNext)
              PFailure message end consumedNext -> PFailure message end (consumed || consumedNext)
    )

pFail :: forall a. String -> Parser a
pFail message = Parser (\state -> PFailure message state False)

pChoice :: forall a. Parser a -> Parser a -> Parser a
pChoice first second =
  Parser
    ( \state ->
        case pRun first state of
          a@(PFailure _ firstState False) ->
            case pRun second state of
              b@(PFailure _ secondState False) ->
                if (stateOffset firstState > stateOffset secondState)
                  then a
                  else b
              result -> result
          result -> result
    )

pChoices :: forall a. [Parser a] -> Parser a
pChoices parsers =
  case parsers of
    [] -> pFail "no matching alternative"
    [parser] -> parser
    _ ->
      Parser
        ( \state ->
            let pick best failed =
                  case failed of
                    [] -> best
                    prev : rest ->
                      case best of
                        b@(PFailure _ secondState False) ->
                          case prev of
                            a@(PFailure _ firstState False) ->
                              let chosen =
                                    if stateOffset firstState > stateOffset secondState
                                      then a
                                      else b
                               in seq chosen (pick chosen rest)
                            _ -> pick best rest
                        _ -> best
                go failed remaining =
                  case remaining of
                    [] ->
                      case failed of
                        lastFail : rest -> pick lastFail rest
                        [] -> PFailure "no matching alternative" state False
                    next : more ->
                      case pRun next state of
                        f@(PFailure _ _ False) ->
                          let failed' = f : failed
                           in seq failed' (go failed' more)
                        result -> result
             in go [] parsers
        )

pTry :: forall a. Parser a -> Parser a
pTry parser =
  Parser
    ( \state ->
        case pRun parser state of
          PFailure message end _ -> PFailure message end False
          result -> result
    )

pLook :: forall a. Parser a -> Parser a
pLook parser =
  Parser
    ( \state ->
        case pRun parser state of
          PSuccess value _ _ -> PSuccess value state False
          result -> result
    )

pNot :: forall a. Parser a -> Parser ()
pNot parser =
  Parser
    ( \state ->
        case pRun parser state of
          PSuccess _ _ _ -> PFailure "unexpected token" state False
          PFailure _ _ _ -> PSuccess () state False
    )

pManyLoop :: forall a. Parser a -> [a] -> ParseState -> Bool -> PResult [a]
pManyLoop parser acc state consumed =
  case pRun parser state of
    PSuccess value next step ->
      let acc' = value : acc
          consumed' = consumed || step
       in seq acc' (pManyLoop parser acc' next consumed')
    PFailure message end True -> PFailure message end True
    PFailure _ _ False -> PSuccess (reverse acc) state consumed

pMany :: forall a. Parser a -> Parser [a]
pMany parser = Parser (\initial -> pManyLoop parser [] initial False)

pSome :: forall a. Parser a -> Parser [a]
pSome parser =
  Parser
    ( \initial ->
        case pRun parser initial of
          PFailure message end consumed -> PFailure message end consumed
          PSuccess value next consumed -> pManyLoop parser [value] next consumed
    )

pOptional :: forall a. Parser a -> Parser (Maybe a)
pOptional parser =
  Parser
    ( \state ->
        case pRun parser state of
          PSuccess value end consumed -> PSuccess (Just value) end consumed
          PFailure _ _ False -> PSuccess Nothing state False
          PFailure message end True -> PFailure message end True
    )

pOption :: forall a. a -> Parser a -> Parser a
pOption value parser =
  Parser
    ( \state ->
        case pRun parser state of
          PFailure _ _ False -> PSuccess value state False
          result -> result
    )

pSepByTail :: forall a b. Parser a -> Parser b -> [a] -> ParseState -> Bool -> PResult [a]
pSepByTail parser separator acc state consumed =
  case pRun separator state of
    PFailure _ _ False -> PSuccess (reverse acc) state consumed
    PFailure message end True -> PFailure message end True
    PSuccess _ afterSep sepConsumed ->
      case pRun parser afterSep of
        PSuccess value next itemConsumed ->
          let acc' = value : acc
              consumed' = consumed || sepConsumed || itemConsumed
           in seq acc' (pSepByTail parser separator acc' next consumed')
        PFailure message end itemConsumed ->
          if sepConsumed || itemConsumed
            then PFailure message end True
            else PSuccess (reverse acc) state consumed

pSepBy :: forall a b. Parser a -> Parser b -> Parser [a]
pSepBy parser separator =
  Parser
    ( \state ->
        case pRun parser state of
          PSuccess first next consumed -> pSepByTail parser separator [first] next consumed
          PFailure _ _ False -> PSuccess [] state False
          PFailure message end True -> PFailure message end True
    )

pSepBy1 :: forall a b. Parser a -> Parser b -> Parser [a]
pSepBy1 parser separator =
  Parser
    ( \state ->
        case pRun parser state of
          PSuccess first next consumed -> pSepByTail parser separator [first] next consumed
          PFailure message end consumed -> PFailure message end consumed
    )

pSepEndByTail :: forall a b. Parser a -> Parser b -> [a] -> ParseState -> Bool -> PResult [a]
pSepEndByTail parser separator acc state consumed =
  case pRun separator state of
    PFailure _ _ False -> PSuccess (reverse acc) state consumed
    PFailure message end True -> PFailure message end True
    PSuccess _ afterSep sepConsumed ->
      let consumed1 = consumed || sepConsumed
       in case pRun parser afterSep of
            PSuccess value next itemConsumed ->
              let acc' = value : acc
                  consumed2 = consumed1 || itemConsumed
               in seq acc' (pSepEndByTail parser separator acc' next consumed2)
            PFailure _ _ False -> PSuccess (reverse acc) afterSep consumed1
            PFailure message end True -> PFailure message end True

pSepEndBy :: forall a b. Parser a -> Parser b -> Parser [a]
pSepEndBy parser separator =
  Parser
    ( \state ->
        case pRun parser state of
          PSuccess first next consumed -> pSepEndByTail parser separator [first] next consumed
          PFailure _ _ False -> PSuccess [] state False
          PFailure message end True -> PFailure message end True
    )

pSepEndBy1 :: forall a b. Parser a -> Parser b -> Parser [a]
pSepEndBy1 parser separator =
  Parser
    ( \state ->
        case pRun parser state of
          PSuccess first next consumed -> pSepEndByTail parser separator [first] next consumed
          PFailure message end consumed -> PFailure message end consumed
    )

pBetween :: forall a b c. Parser a -> Parser b -> Parser c -> Parser c
pBetween begin end parser =
  Parser
    ( \state ->
        case pRun begin state of
          PFailure message s1 c1 -> PFailure message s1 c1
          PSuccess _ s1 c1 ->
            case pRun parser s1 of
              PFailure message s2 c2 -> PFailure message s2 (c1 || c2)
              PSuccess a s2 c2 ->
                let c12 = c1 || c2
                 in case pRun end s2 of
                      PSuccess _ s3 c3 -> PSuccess a s3 (c12 || c3)
                      PFailure message s3 c3 -> PFailure message s3 (c12 || c3)
    )

pDelimited :: forall a. String -> String -> Parser a -> Parser a
pDelimited open close parser =
  Parser
    ( \state ->
        case pTokenState open state of
          PFailure message s1 c1 -> PFailure message s1 c1
          PSuccess _ s1 c1 ->
            case pRun parser s1 of
              PFailure message s2 c2 -> PFailure message s2 (c1 || c2)
              PSuccess a s2 c2 ->
                let c12 = c1 || c2
                 in case pTokenState close s2 of
                      PSuccess _ s3 c3 -> PSuccess a s3 (c12 || c3)
                      PFailure message s3 c3 -> PFailure message s3 (c12 || c3)
    )

pParens :: forall a. Parser a -> Parser a
pParens parser = pDelimited "(" ")" parser

pBraces :: forall a. Parser a -> Parser a
pBraces parser = pDelimited "{" "}" parser

pState :: Parser ParseState
pState = Parser (\state -> PSuccess state state False)

stateToken :: ParseState -> Token
stateToken (ParseState _ tokens finish _ _ _ _ _) =
  case tokens of
    [] -> finish
    t : _ -> t

stateOffset :: ParseState -> Int
stateOffset state =
  let token = stateToken state
   in ((tokenLine token * 1000000) + tokenColumn token)

stateError :: ParseState -> String -> String
stateError (ParseState file tokens finish _ _ _ _ _) message =
  let token =
        case tokens of
          [] -> finish
          t : _ -> t
   in ( file
          ++ ( ":"
                 ++ (showInt (tokenLine token) ++ (":" ++ (showInt (tokenColumn token) ++ (": " ++ message))))
             )
      )

pSatisfy :: (String -> Bool) -> String -> Parser String
pSatisfy predicate expected = Parser (pSatisfyState predicate expected)

-- Keep token dispatch in a saturated worker. Its failure messages remain
-- lazy; constructing a parser need not allocate both diagnostic prefixes.
pSatisfyState :: (String -> Bool) -> String -> ParseState -> PResult String
pSatisfyState predicate expected state =
  case state of
    ParseState file tokens finish syntax allowTupleSections sourceModule sourcePackage _ ->
      case tokens of
        [] -> PFailure ("unexpected end of input; expected " ++ expected) state False
        t : rest ->
          if predicate (tokenText t)
            then PSuccess (tokenText t) (ParseState file rest finish syntax allowTupleSections sourceModule sourcePackage tokens) True
            else
              PFailure
                ("unexpected " ++ (tokenText t ++ ("; expected " ++ expected)))
                state
                False

pToken :: String -> Parser String
pToken spelling = Parser (pTokenState spelling)

pTokenState :: String -> ParseState -> PResult String
pTokenState spelling state =
  case state of
    ParseState file tokens finish syntax allowTupleSections sourceModule sourcePackage _ ->
      case tokens of
        [] -> PFailure ("unexpected end of input; expected " ++ spelling) state False
        t : rest ->
          if eqString spelling (tokenText t)
            then PSuccess (tokenText t) (ParseState file rest finish syntax allowTupleSections sourceModule sourcePackage tokens) True
            else
              PFailure
                ("unexpected " ++ (tokenText t ++ ("; expected " ++ spelling)))
                state
                False

-- Replace a zero-consumption failure at the parser's entry offset with a
-- clearer expected description, while preserving deeper errors unchanged.
pExpecting :: forall a. String -> Parser a -> Parser a
pExpecting expected parser =
  Parser
    ( \state ->
        case pRun parser state of
          PFailure message end False ->
            if stateOffset end == stateOffset state
              then case state of
                ParseState _ tokens _ _ _ _ _ _ ->
                  case tokens of
                    [] -> PFailure ("unexpected end of input; expected " ++ expected) state False
                    t : _ ->
                      PFailure ("unexpected " ++ (tokenText t ++ ("; expected " ++ expected))) state False
              else PFailure message end False
          result -> result
    )

pEof :: Parser ()
pEof =
  Parser
    ( \state ->
        case state of
          ParseState _ tokens _ _ _ _ _ _ ->
            case tokens of
              [] -> PSuccess () state False
              t : _ ->
                PFailure ("unexpected " ++ (tokenText t ++ "; expected end of input")) state False
    )

pEither :: forall a. Either String a -> Parser a
pEither result =
  case result of
    Left message -> pFail message
    Right a -> pPure a

runParser :: forall a. Parser a -> String -> Scanned -> Either String a
runParser = runParserWithProfile MlfHaskellV1

runParserWithProfile ::
  forall a.
  SourceSyntax ->
  Parser a ->
  String ->
  Scanned ->
  Either String a
runParserWithProfile = runParserWithProfileInPackage "main"

runParserWithProfileInPackage ::
  forall a.
  String ->
  SourceSyntax ->
  Parser a ->
  String ->
  Scanned ->
  Either String a
runParserWithProfileInPackage sourcePackage syntax =
  runParserWithProfileAndTupleSectionsInPackage sourcePackage syntax True

runParserWithProfileAndTupleSectionsInPackage ::
  forall a.
  String ->
  SourceSyntax ->
  Bool ->
  Parser a ->
  String ->
  Scanned ->
  Either String a
runParserWithProfileAndTupleSectionsInPackage sourcePackage syntax allowTupleSections parser file (Scanned tokens finish) =
  case pRun (pBefore parser pEof) (initialParseStateWithTupleSections file tokens finish syntax allowTupleSections "Main" sourcePackage) of
    PFailure message state _ -> Left (stateError state message)
    PSuccess a _ _ -> Right a

pChainlLoop :: forall a. Parser a -> Parser (a -> a -> a) -> a -> ParseState -> Bool -> PResult a
pChainlLoop parser operator acc state consumed =
  case pRun operator state of
    PFailure _ _ False -> PSuccess acc state consumed
    PFailure message end True -> PFailure message end True
    PSuccess f afterOp opConsumed ->
      case pRun parser afterOp of
        PSuccess b next itemConsumed ->
          let consumed' = consumed || opConsumed || itemConsumed
           in pChainlLoop parser operator (f acc b) next consumed'
        PFailure message end itemConsumed ->
          if opConsumed || itemConsumed
            then PFailure message end True
            else PSuccess acc state consumed

pChainl :: forall a. Parser a -> Parser (a -> a -> a) -> Parser a
pChainl parser operator =
  Parser
    ( \state ->
        case pRun parser state of
          PFailure message end consumed -> PFailure message end consumed
          PSuccess first next consumed -> pChainlLoop parser operator first next consumed
    )

pChainlRest :: forall a. Parser a -> Parser (a -> a -> a) -> a -> Parser a
pChainlRest parser operator a = Parser (\state -> pChainlLoop parser operator a state False)

pChainrFold :: forall a. a -> [(a -> a -> a, a)] -> a
pChainrFold acc frames =
  case frames of
    [] -> acc
    (op, left) : rest -> pChainrFold (op left acc) rest

pChainrLoop :: forall a. Parser a -> Parser (a -> a -> a) -> [(a -> a -> a, a)] -> a -> ParseState -> Bool -> PResult a
pChainrLoop parser operator frames current state consumed =
  case pRun operator state of
    PFailure _ _ False ->
      PSuccess (pChainrFold current frames) state consumed
    PFailure message end True -> PFailure message end True
    PSuccess f afterOp opConsumed ->
      case pRun parser afterOp of
        PSuccess nextVal next itemConsumed ->
          let frames' = (f, current) : frames
              consumed' = consumed || opConsumed || itemConsumed
           in seq frames' (pChainrLoop parser operator frames' nextVal next consumed')
        PFailure message end itemConsumed ->
          if opConsumed || itemConsumed
            then PFailure message end True
            else PSuccess (pChainrFold current frames) state consumed

pChainr :: forall a. Parser a -> Parser (a -> a -> a) -> Parser a
pChainr parser operator =
  Parser
    ( \state ->
        case pRun parser state of
          PFailure message end consumed -> PFailure message end consumed
          PSuccess first next consumed -> pChainrLoop parser operator [] first next consumed
    )

instance Functor Parser where
  fmap = pMap

instance Applicative Parser where
  pure = pPure
  (<*>) action argument =
    Parser
      ( \state ->
          case pRun action state of
            PFailure message end consumed -> PFailure message end consumed
            PSuccess function middle consumed ->
              case pRun argument middle of
                PSuccess value end consumedNext -> PSuccess (function value) end (consumed || consumedNext)
                PFailure message end consumedNext -> PFailure message end (consumed || consumedNext)
      )

instance Monad Parser where
  (>>=) = pBind

-- Literal symbols in the seed's grammar may consume an operator prefix.
-- This preserves compact lambdas such as lambda-dot-minus without changing
-- the reserved-operator boundary rules used by arithmetic and case arrows.
pSymbolPrefix :: String -> Parser String
pSymbolPrefix symbol =
  Parser
    ( \state ->
        case state of
          ParseState file tokens finish syntax allowTupleSections sourceModule sourcePackage previous ->
            case tokens of
              Token text line column endLine endColumn : rest ->
                let size = stringLength symbol
                 in if ((stringLength text >= size) && eqString symbol (stringSlice text 0 size))
                      then
                        let accept remaining endpoint =
                              PSuccess
                                symbol
                                (ParseState file remaining finish syntax allowTupleSections sourceModule sourcePackage endpoint)
                                True
                         in if stringLength text == size
                              then accept rest tokens
                              else
                                accept
                                  ( Token
                                      (stringSlice text size (stringLength text - size))
                                      line
                                      (column + size)
                                      endLine
                                      endColumn
                                      : rest
                                  )
                                  previous
                      else PFailure ("expected " ++ symbol) state False
              [] -> PFailure ("expected " ++ symbol) state False
    )

pSetSourceModule :: String -> Parser ()
pSetSourceModule name =
  Parser
    ( \state -> case state of
        ParseState file tokens finish syntax allowTupleSections _ sourcePackage previous ->
          PSuccess () (ParseState file tokens finish syntax allowTupleSections name sourcePackage previous) False
    )

-- Empty and prefix-only spans end at their first token (or EOF). Restore
-- the enclosing endpoint when a nested parser advances no whole token.
pWithSpan :: forall a. Parser a -> Parser (SourceSpan, a)
pWithSpan parser = Parser (\state -> pRun (pSpanStartingAt state parser) state)

pSpanStartingAt :: forall a. ParseState -> Parser a -> Parser (SourceSpan, a)
pSpanStartingAt original parser =
  Parser
    ( \state -> case state of
        ParseState file tokens finish syntax allowTupleSections owner packageName previous ->
          let start = ParseState file tokens finish syntax allowTupleSections owner packageName []
              restore end = case end of
                ParseState path rest eof profile allow name pkg [] -> ParseState path rest eof profile allow name pkg previous
                _ -> end
           in case pRun parser start of
                PFailure message end used -> PFailure message (restore end) used
                PSuccess value end used -> case original of
                  ParseState path originalTokens eof _ _ name pkg _ ->
                    let located first final result =
                          PSuccess
                            ( SourceSpan
                                pkg
                                name
                                path
                                (tokenLine first)
                                (tokenColumn first)
                                (tokenEndLine final)
                                (tokenEndColumn final),
                              value
                            )
                            result
                            used
                     in case end of
                          ParseState _ _ _ _ _ _ _ (final : _) -> case originalTokens of
                            first : _ -> located first final end
                            [] -> located eof final end
                          _ -> let first = stateToken original in located first first (restore end)
    )

pSourceSyntax :: Parser SourceSyntax
pSourceSyntax =
  Parser
    ( \state ->
        case state of
          ParseState _ _ _ syntax _ _ _ _ -> PSuccess syntax state False
    )

pAllowTupleSections :: Parser Bool
pAllowTupleSections =
  Parser
    ( \state ->
        case state of
          ParseState _ _ _ _ allowTupleSections _ _ _ -> PSuccess allowTupleSections state False
    )

pBySyntax :: forall a. Parser a -> Parser a -> Parser a
pBySyntax shared other =
  byProfile isSharedSyntax shared other

byProfile :: forall a. (SourceSyntax -> Bool) -> Parser a -> Parser a -> Parser a
byProfile predicate yes no =
  Parser
    ( \state ->
        case state of
          ParseState _ _ _ syntax _ _ _ _ ->
            pRun (if predicate syntax then yes else no) state
    )

byMlfHaskell :: forall a. Parser a -> Parser a -> Parser a
byMlfHaskell = byProfile isMlfHaskellSyntax
