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
pMap f parser = pBind parser (\a -> pPure (f a))

pThen :: forall a b. Parser a -> Parser b -> Parser b
pThen first second = pBind first (\ignored -> second)

pBefore :: forall a b. Parser a -> Parser b -> Parser a
pBefore first second = pBind first (\a -> pThen second (pPure a))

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
    parser : rest -> pChoice parser (pChoices rest)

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

pMany :: forall a. Parser a -> Parser [a]
pMany parser = pChoice (pBind parser (\a -> pMap (a :) (pMany parser))) (pPure [])

pSome :: forall a. Parser a -> Parser [a]
pSome parser = pBind parser (\a -> pMap (a :) (pMany parser))

pOptional :: forall a. Parser a -> Parser (Maybe a)
pOptional parser = pChoice (pMap Just parser) (pPure Nothing)

pOption :: forall a. a -> Parser a -> Parser a
pOption value parser = pChoice parser (pPure value)

pSepBy :: forall a b. Parser a -> Parser b -> Parser [a]
pSepBy parser separator = pChoice (pSepBy1 parser separator) (pPure [])

pSepBy1 :: forall a b. Parser a -> Parser b -> Parser [a]
pSepBy1 parser separator = pBind parser (\a -> pMap (a :) (pMany (pThen separator parser)))

pSepEndBy :: forall a b. Parser a -> Parser b -> Parser [a]
pSepEndBy parser separator = pChoice (pSepEndBy1 parser separator) (pPure [])

pSepEndBy1 :: forall a b. Parser a -> Parser b -> Parser [a]
pSepEndBy1 parser separator =
  pBind
    parser
    ( \a ->
        pChoice
          (pThen separator (pMap (a :) (pSepEndBy parser separator)))
          (pPure [a])
    )

pBetween :: forall a b c. Parser a -> Parser b -> Parser c -> Parser c
pBetween begin end parser = pThen begin (pBefore parser end)

pParens :: forall a. Parser a -> Parser a
pParens parser = pBetween (pToken "(") (pToken ")") parser

pBraces :: forall a. Parser a -> Parser a
pBraces parser = pBetween (pToken "{") (pToken "}") parser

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

pChainl :: forall a. Parser a -> Parser (a -> a -> a) -> Parser a
pChainl parser operator = pBind parser (\a -> pChainlRest parser operator a)

pChainlRest :: forall a. Parser a -> Parser (a -> a -> a) -> a -> Parser a
pChainlRest parser operator a =
  pChoice
    (pBind operator (\f -> pBind parser (\b -> pChainlRest parser operator (f a b))))
    (pPure a)

pChainr :: forall a. Parser a -> Parser (a -> a -> a) -> Parser a
pChainr parser operator =
  pBind
    parser
    (\a -> pChoice (pBind operator (\f -> pMap (f a) (pChainr parser operator))) (pPure a))

instance Functor Parser where
  fmap function action = pBind action (\value -> pPure (function value))

instance Applicative Parser where
  pure = pPure
  (<*>) action argument =
    pBind action (\function -> pBind argument (\value -> pPure (function value)))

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
  pBind pSourceSyntax (\syntax -> if predicate syntax then yes else no)

byMlfHaskell :: forall a. Parser a -> Parser a -> Parser a
byMlfHaskell = byProfile isMlfHaskellSyntax
