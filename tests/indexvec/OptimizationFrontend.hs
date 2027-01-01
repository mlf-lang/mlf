{-# LANGUAGE OverloadedStrings #-}
module OptimizationFrontend (run) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.List (intercalate, isPrefixOf, mapAccumL)
import qualified Bootstrap.Data as Data
import qualified Bootstrap.Fresh as Fresh
import qualified Bootstrap.Map as Map
import qualified Bootstrap.Layout as Layout
import qualified Bootstrap.Lexer as Lexer
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.Parsec as Parsec
import qualified Bootstrap.Parser as Parser
import qualified Bootstrap.Set as Set
import qualified Bootstrap.SourceEquality as Equality
import qualified Bootstrap.Std as Std
import qualified Bootstrap.Surface as Surface
import qualified Bootstrap.Types as T
import qualified MLF.Host.Base as H
import qualified MLF.Primitive as Prim

check :: String -> Bool -> IO ()
check label passed = unless passed (fail label)

tokenView (Lexer.Token text sl sc el ec) = (H.unpack text,sl,sc,el,ec)
stateView (Parsec.ParseState file tokens finish syntax allowTupleSections owner packageName endpoint) =
  (H.unpack file,map tokenView tokens,tokenView finish,profile syntax,allowTupleSections,H.unpack owner,H.unpack packageName,
   map tokenView (take 1 endpoint))
  where
    profile T.SharedHaskellV1 = (1 :: Int)
    profile T.MetadataSyntax = 2
    profile T.MlfHaskellV1 = 3

sameResult (Parsec.PSuccess a end consumed) (Parsec.PSuccess b other consumedOther) =
  Equality.eqSExpr a b && stateView end == stateView other && consumed == consumedOther
sameResult (Parsec.PFailure a end consumed) (Parsec.PFailure b other consumedOther) =
  H.unpack a == H.unpack b && stateView end == stateView other && consumed == consumedOther
sameResult _ _ = False

tokensFor :: [String] -> [Lexer.Token]
tokensFor = snd . mapAccumL token 5
  where
    token column spelling =
      let end = column + fromIntegral (length spelling)
      in (end+1, Lexer.Token (H.literal spelling) 3 column 3 end)

adjacentTokensFor :: [String] -> [Lexer.Token]
adjacentTokensFor = snd . mapAccumL token 5
  where
    token column spelling =
      let end = column + fromIntegral (length spelling)
      in (end, Lexer.Token (H.literal spelling) 3 column 3 end)

stateFor syntax spellings = Parsec.initialParseState "Operators.hs" (tokensFor spellings)
  (Lexer.Token "<end>" 9 7 9 7) syntax "Operators" "span-package"

adjacentStateFor syntax spellings = Parsec.initialParseState "Operators.hs" (adjacentTokensFor spellings)
  (Lexer.Token "<end>" 9 7 9 7) syntax "Operators" "span-package"

-- Reconstruct spans from the consumed prefix as the original parser did.
-- This oracle uses only the token streams, independently of the endpoint cursor.
oldSpan parser = Parsec.Parser $ \state@(Parsec.ParseState file tokens _ _ _ owner packageName _) ->
  case Parsec.pRun parser state of
    Parsec.PFailure message end consumed -> Parsec.PFailure message end consumed
    Parsec.PSuccess value end@(Parsec.ParseState _ rest _ _ _ _ _ _) consumed ->
      let first = Parsec.stateToken state
          count = length tokens - length rest
          final = if count == 0 then first else last (take count tokens)
          location = T.SourceSpan packageName owner file (Lexer.tokenLine first) (Lexer.tokenColumn first)
                       (Lexer.tokenEndLine final) (Lexer.tokenEndColumn final)
      in Parsec.PSuccess (location,value) end consumed

spanChecks :: IO ()
spanChecks = do
  let unit = fmap (const ())
      token value = unit (Parsec.pToken value)
      prefix = unit (Parsec.pSymbolPrefix ".")
      cases spanOf =
        [ ("empty span at EOF", [], pure ())
        , ("empty span before another token", ["a"], pure ())
        , ("lookahead", ["a","b"], Parsec.pLook (token "a" >> token "b"))
        , ("negative lookahead after a token", ["a","b"], token "a" >> Parsec.pNot (token "c"))
        , ("partial symbol", [".+"], prefix)
        , ("partial symbol after a whole token", ["a",".+"], token "a" >> prefix)
        , ("repeated partial symbols", ["..+"], prefix >> prefix)
        , ("completing a split token", ["..+"], prefix >> prefix >> token "+")
        , ("whole symbol prefix", ["a","."], token "a" >> prefix)
        , ("inner empty span preserves outer endpoint", ["a","b"], token "a" >> unit (spanOf (pure ())))
        , ("inner prefix preserves outer endpoint", ["a",".+"], token "a" >> unit (spanOf prefix))
        , ("inner lookahead preserves outer endpoint", ["a","b"], token "a" >> unit (spanOf (Parsec.pLook (token "b"))))
        , ("source module changes inside span", ["a"], Parsec.pSetSourceModule "New" >> token "a")
        , ("recover after consuming failure", ["a","b"], Parsec.pChoice (Parsec.pTry (token "a" >> token "z")) (token "a"))
        , ("failed inner prefix restores outer cursor", ["a",".+"], token "a" >> unit (spanOf (prefix >> Parsec.pFail "fail")))
        , ("consuming failure state", ["a","b"], token "a" >> token "z")
        , ("tried failure state", ["a","b"], Parsec.pTry (token "a" >> token "z"))
        , ("quick nested equation at delimiter", ["f","(","x","(","y",")",")",";"], unit (Parser.equationExpressionWith True))
        , ("quick nested equation at EOF", ["f","(","x","(","y",")",")"], unit (Parser.equationExpressionWith True))
        , ("quick variable pattern", ["x","tail"], unit Parser.sharedPatternAtom)
        ]
      same (Parsec.PSuccess (a,()) end used) (Parsec.PSuccess (b,()) other usedOther) =
        Equality.eqSourceSpan a b && stateView end == stateView other && used == usedOther
      same (Parsec.PFailure a end used) (Parsec.PFailure b other usedOther) =
        H.unpack a == H.unpack b && stateView end == stateView other && used == usedOther
      same _ _ = False
      compareSpan label state expected actual =
        check label (same (Parsec.pRun (oldSpan expected) state) (Parsec.pRun (Parsec.pWithSpan actual) state))
  forM_ (zip (cases oldSpan) (cases Parsec.pWithSpan)) $ \((label,names,expected),(_,_,actual)) ->
    compareSpan label (stateFor T.SharedHaskellV1 names) expected actual
  -- Layout can insert several zero-width tokens at identical coordinates.
  let virtual name = Lexer.Token name 2 3 2 3
      initial tokens = Parsec.initialParseState "Layout.hs" tokens (virtual "") T.SharedHaskellV1 "Layout" "pkg"
      layout = initial [virtual ";",virtual "}",Lexer.Token "a" 2 3 2 4]
  compareSpan "virtual tokens at the same location" layout (token ";" >> token "}") (token ";" >> token "}")
  let signature = initial [Lexer.Token "source" 3 5 3 11, Lexer.Token "::" 3 12 3 14,
                    Lexer.Token "HasCallStack" 4 7 4 19, Lexer.Token "=>" 4 20 4 22,
                    Lexer.Token "Int" 5 10 5 13, virtual ";"]
  case Parsec.pRun Parser.expr signature of
    Parsec.PSuccess (T.SCallSite label location (T.SAnn _ _)) _ True ->
      check "managed expression signature covers the expression and the full type"
        (H.unpack label == "an expression type signature" &&
         Equality.eqSourceSpan location (T.SourceSpan "pkg" "Layout" "Layout.hs" 3 5 5 13))
    _ -> fail "managed expression signature span"
  case Parsec.pRun Parser.sharedStatement (stateFor T.SharedHaskellV1 ["x","<-","f",";"]) of
    Parsec.PSuccess (Parser.SharedBind _ _ location) _ True ->
      check "do binding span ends at the action before the delimiter"
        (Equality.eqSourceSpan location (T.SourceSpan "span-package" "Operators" "Operators.hs" 3 5 3 11))
    _ -> fail "do binding span"
  -- Reading the end of a short span must leave all later input lazy.
  case Parsec.pRun (Parsec.pWithSpan (token "x")) (initial (Lexer.Token "x" 2 3 2 4 : error "span forced suffix")) of
    Parsec.PSuccess (T.SourceSpan _ _ _ _ _ 2 4,()) _ True -> pure ()
    _ -> fail "span endpoint of one complete token"

oldPrefix = Parsec.pBind
  (oldSpan (Parsec.pBefore Parser.operatorReference (Parsec.pLook (Parsec.pToken ")")))) Parser.referenceAt
oldInfix = Parsec.pChoice
  (Parsec.pThen (Parsec.pToken ":") (Parsec.pPure (T.SInfixItem ":" True T.Nothing)))
  (do
    (location, operator) <- oldSpan Parser.operatorReference
    Parsec.pPure (T.SInfixItem operator False (T.Just location)))

operatorChecks :: IO ()
operatorChecks = do
  let operators = map H.unpack Lexer.sharedValueOperators
      references = concatMap (\op -> [[op],["M",".",op],["M","."++op],
        ["M",".","N","."++op]]) operators
      errors = [[],[")"],["M"],["M","."],["M",".","bad"],["M",".?"] ,
        ["+","bad"],["M",".+","bad"],["++"],["x",")"],[":",")"]]
      inputs = errors ++ [reference ++ [")"] ++ replicate n "tail"
        | reference <- references, n <- [0,1,256]]
  forM_ [T.SharedHaskellV1,T.MetadataSyntax, T.MlfHaskellV1] $ \syntax ->
    forM_ [stateFor syntax, adjacentStateFor syntax] $ \mkState ->
      forM_ inputs $ \input -> do
        let state = mkState input
        forM_ [id,Parsec.pTry] $ \attempt ->
          check ("operator prefix preserves full parse result: " ++ show (take 8 input))
            (sameResult (Parsec.pRun (attempt oldPrefix) state)
              (Parsec.pRun (attempt Parser.parenthesizedOperatorReference) state))
        let applied parser = Parsec.pMap Parser.infixItemExpr parser
        check ("infix endpoints preserve item spans: " ++ show (take 8 input))
          (sameResult (Parsec.pRun (applied oldInfix) state)
            (Parsec.pRun (applied Parser.mlfInfixItem) state))

  -- Independently pin the original whole-token endpoint when pSymbolPrefix
  -- splits a qualifier's dot from the final '.++' token.
  let adjacentQual =
        [ Lexer.Token "M" 3 5 3 6
        , Lexer.Token "." 3 6 3 7
        , Lexer.Token "N" 3 7 3 8
        , Lexer.Token ".++" 3 8 3 11
        , Lexer.Token ")" 3 11 3 12
        , Lexer.Token "tail" 3 13 3 17
        ]
      state = Parsec.initialParseState "Operators.hs" adjacentQual (Lexer.Token "<end>" 9 7 9 7) T.SharedHaskellV1 "Operators" "span-package"
      expected = T.SCallSite "++"
        (T.SourceSpan "span-package" "Operators" "Operators.hs" 3 5 3 11)
        (T.SVar "M.N.++")
  case Parsec.pRun Parser.parenthesizedOperatorReference state of
    Parsec.PSuccess tree (Parsec.ParseState _ rest _ _ _ _ _ _) True -> do
      check "qualified prefix has exact package/module/file and token endpoints"
        (Equality.eqSExpr expected tree)
      check "prefix leaves closing delimiter and continuation untouched"
        (map (H.unpack . Lexer.tokenText) rest == [")","tail"])
    _ -> fail "qualified prefix did not parse"
  -- Spaced qualifiers are rejected uniformly across profiles even without lexer validation.
  forM_ [T.SharedHaskellV1, T.MlfHaskellV1] $ \syntax ->
    case Parsec.pRun Parser.parenthesizedOperatorReference (stateFor syntax ["M",".","N",".++",")","tail"]) of
      Parsec.PFailure _ _ _ -> pure ()
      Parsec.PSuccess _ _ _ -> fail "spaced qualified operator unexpectedly parsed"

atomChecks :: IO ()
atomChecks = do
  -- The ordinary alternatives form an oracle for direct token dispatch.
  -- Compare consumed flags, failure locations and the unconsumed stream too.
  let operands = Parsec.pChoices [Parser.letExpr,Parser.lambda,Parser.caseExpr,Parser.ifExpr,Parser.application]
      args = Parsec.pBind Parser.atom (\first -> Parsec.pMap (foldl T.SApp first) (Parsec.pMany Parser.atom))
      examples = [ [], ["Node"], ["True","."], ["False"], ["Z9'","x"], ["Node","{"]
                 , ["M",".","leaf"], ["M",".","if"], ["M",".","N",".","leaf"], ["M",".","Leaf"]
                 , ["M",".+"], ["M",".","-"], ["M","."], ["M",".."], ["\"k\""], ["\"bad\\x\""]
                 , ["if","x","then","a","else","b"], ["case","x","of"], ["let"], ["\\","x","->"]
                 , ["do","{"], ["("], ["-","1"], ["x","::","Int"] ]
      endings = [[x] | x <- ["in","of","then","else","where",";",")","}","]",","] ++ map H.unpack Lexer.sharedValueOperators]
  forM_ [T.SharedHaskellV1,T.MlfHaskellV1,T.MetadataSyntax] $ \syntax ->
    forM_ [stateFor syntax, adjacentStateFor syntax] $ \mkState -> do
      let compareParsers reference actual input =
            let state = mkState input
            in check ("direct atom dispatch " ++ show input)
                 (sameResult (Parsec.pRun reference state) (Parsec.pRun actual state))
      forM_ examples $ \input -> do
        compareParsers Parser.sharedAtomChoices Parser.sharedAtom input
        compareParsers operands Parser.operand input
        compareParsers Parser.mlfParenthesizedAtomChoices Parser.mlfParenthesizedAtom (input ++ [")","tail"])
      forM_ endings $ \ending -> compareParsers args Parser.application ("Node" : "x" : ending)
  let manual tokens end = Parsec.initialParseState "Rows.hs" tokens end T.SharedHaskellV1 "Rows" "rows"
      eof = Lexer.Token (error "operand inspected EOF text") 1 1 1 1
      qualifiedOp = Lexer.Token "M" 1 1 1 2 : Lexer.Token ".+" 1 2 1 4 : error "forced operator suffix"
  case Parsec.pRun Parser.operand (manual [] eof) of
    Parsec.PFailure _ _ False -> pure ()
    _ -> fail "expected an uncommitted failure at EOF"
  case Parsec.pRun Parser.sharedAtom (manual qualifiedOp eof) of
    Parsec.PFailure _ _ False -> pure ()
    _ -> fail "a qualified operator is not an ordinary atom"
  forM_ [T.MlfHaskellV1, T.SharedHaskellV1] $ \syntax -> do
    let manualProfile tokens = Parsec.initialParseState "Rows.hs" tokens eof syntax "Rows" "rows"
        lazyTrue = Lexer.Token "True" 1 1 1 5 : error "forced True suffix"
        lazyFalse = Lexer.Token "False" 1 1 1 6 : error "forced False suffix"
        lazyQualTrue =
          Lexer.Token "M" 1 1 1 2
            : Lexer.Token "." 1 2 1 3
            : Lexer.Token "True" 1 3 1 7
            : error "forced M.True suffix"
        lazyNodeEnd =
          [ Lexer.Token "Node" 1 1 (error "forced Node endLine") 5
          , Lexer.Token ";" 1 5 1 6
          ]
        lazyParenNodeEnd =
          [ Lexer.Token "Node" 1 1 (error "forced paren Node endLine") 5
          , Lexer.Token ")" 1 5 1 6
          ]
    case Parsec.pRun Parser.sharedAtom (manualProfile qualifiedOp) of
      Parsec.PFailure _ _ False -> pure ()
      _ -> fail "a qualified operator is not an ordinary atom"
    case Parsec.pRun Parser.sharedAtom (manualProfile lazyNodeEnd) of
      Parsec.PSuccess value _ True ->
        check "sharedAtom constructor keeps endLine lazy before non-dot" (Equality.eqSExpr value (T.SConstructor "Node"))
      _ -> fail "sharedAtom failed on lazy Node endLine"
    case Parsec.pRun Parser.mlfParenthesizedAtom (manualProfile lazyParenNodeEnd) of
      Parsec.PSuccess value _ True ->
        check "mlfParenthesizedAtom constructor keeps endLine lazy before )" (Equality.eqSExpr value (T.SConstructor "Node"))
      _ -> fail "mlfParenthesizedAtom failed on lazy Node endLine"
    case Parsec.pRun Parser.upperReference (manualProfile lazyTrue) of
      Parsec.PSuccess name _ True -> check "upperReference True stays lazy" (H.unpack name == "True")
      _ -> fail "upperReference failed on lazy True"
    case Parsec.pRun Parser.upperReference (manualProfile lazyFalse) of
      Parsec.PSuccess name _ True -> check "upperReference False stays lazy" (H.unpack name == "False")
      _ -> fail "upperReference failed on lazy False"
    case Parsec.pRun Parser.upperReference (manualProfile lazyQualTrue) of
      Parsec.PSuccess name _ True -> check "upperReference M.True stays lazy" (H.unpack name == "M.True")
      _ -> fail "upperReference failed on lazy M.True"
  let sharedLazyNode =
        [ Lexer.Token "Node" 1 1 (error "forced Shared Node endLine") 5
        , Lexer.Token ";" 1 5 1 6
        ]
      sharedLazyParenNode =
        [ Lexer.Token "Node" 1 1 (error "forced Shared paren Node endLine") 5
        , Lexer.Token ")" 1 5 1 6
        ]
      sharedLazyQualNode =
        [ Lexer.Token "M" 1 1 1 2
        , Lexer.Token "." 1 2 1 3
        , Lexer.Token "Node" 1 3 (error "forced Shared M.Node endLine") 7
        , Lexer.Token ";" 1 7 1 8
        ]
      sharedLazyQualParenNode =
        [ Lexer.Token "M" 1 1 1 2
        , Lexer.Token "." 1 2 1 3
        , Lexer.Token "Node" 1 3 (error "forced Shared paren M.Node endLine") 7
        , Lexer.Token ")" 1 7 1 8
        ]
      mlfNonAdjacentText =
        [ Lexer.Token "Node" 1 1 1 5
        , Lexer.Token (error "forced non-adjacent token text") 1 7 1 8
        ]
      metaOpTokens =
        [ Lexer.Token "M" 1 1 1 2
        , Lexer.Token ".+" 1 2 1 4
        ]
      metaSpacedDot =
        [ Lexer.Token "M" 1 1 1 2
        , Lexer.Token "." 1 3 1 4
        , Lexer.Token "X" 1 4 1 5
        ]
  case Parsec.pRun Parser.upperReference (manual sharedLazyNode eof) of
    Parsec.PSuccess name _ True -> check "Shared upperReference keeps endLine lazy before non-dot" (H.unpack name == "Node")
    _ -> fail "Shared upperReference failed on lazy Node endLine"
  case Parsec.pRun Parser.sharedAtom (manual sharedLazyQualNode eof) of
    Parsec.PSuccess value _ True ->
      check "Shared sharedAtom M.Node keeps endLine lazy before non-dot" (Equality.eqSExpr value (T.SConstructor "M.Node"))
    _ -> fail "Shared sharedAtom failed on lazy M.Node endLine"
  case Parsec.pRun Parser.sharedAtomChoices (manual sharedLazyNode eof) of
    Parsec.PSuccess value _ True ->
      check "Shared sharedAtomChoices Node keeps endLine lazy before non-dot" (Equality.eqSExpr value (T.SConstructor "Node"))
    _ -> fail "Shared sharedAtomChoices failed on lazy Node endLine"
  case Parsec.pRun Parser.sharedAtomChoices (manual sharedLazyQualNode eof) of
    Parsec.PSuccess value _ True ->
      check "Shared sharedAtomChoices M.Node keeps endLine lazy before non-dot" (Equality.eqSExpr value (T.SConstructor "M.Node"))
    _ -> fail "Shared sharedAtomChoices failed on lazy M.Node endLine"
  case Parsec.pRun Parser.mlfParenthesizedAtomChoices (manual sharedLazyParenNode eof) of
    Parsec.PSuccess value _ True ->
      check "Shared mlfParenthesizedAtomChoices Node keeps endLine lazy before )" (Equality.eqSExpr value (T.SConstructor "Node"))
    _ -> fail "Shared mlfParenthesizedAtomChoices failed on lazy Node endLine"
  case Parsec.pRun Parser.mlfParenthesizedAtomChoices (manual sharedLazyQualParenNode eof) of
    Parsec.PSuccess value _ True ->
      check "Shared mlfParenthesizedAtomChoices M.Node keeps endLine lazy before )" (Equality.eqSExpr value (T.SConstructor "M.Node"))
    _ -> fail "Shared mlfParenthesizedAtomChoices failed on lazy M.Node endLine"
  case Parsec.pRun (Parser.qualified Parser.upperIdentifier) (manual sharedLazyNode eof) of
    Parsec.PSuccess name _ True -> check "Shared qualified upperIdentifier Node keeps endLine lazy" (H.unpack name == "Node")
    _ -> fail "Shared qualified upperIdentifier failed on lazy Node endLine"
  case Parsec.pRun (Parser.qualified Parser.upperIdentifier) (manual sharedLazyQualNode eof) of
    Parsec.PSuccess name _ True -> check "Shared qualified upperIdentifier M.Node keeps endLine lazy" (H.unpack name == "M.Node")
    _ -> fail "Shared qualified upperIdentifier failed on lazy M.Node endLine"
  case Parsec.pRun Parser.upperReference (Parsec.initialParseState "Rows.hs" mlfNonAdjacentText eof T.MlfHaskellV1 "Rows" "rows") of
    Parsec.PSuccess name _ True -> check "MLF upperReference keeps non-adjacent token text lazy" (H.unpack name == "Node")
    _ -> fail "MLF upperReference failed on lazy non-adjacent text"
  case Parsec.pRun Parser.upperReference (Parsec.initialParseState "Meta.hs" metaOpTokens eof T.MetadataSyntax "Meta" "meta") of
    Parsec.PSuccess name (Parsec.ParseState _ (restTok : _) _ _ _ _ _ _) True ->
      check "MetadataSyntax upperReference does not split adjacent .+" (H.unpack name == "M" && H.unpack (Lexer.tokenText restTok) == ".+")
    _ -> fail "MetadataSyntax upperReference failed on adjacent .+"
  case Parsec.pRun Parser.upperReference (Parsec.initialParseState "Meta.hs" metaSpacedDot eof T.MetadataSyntax "Meta" "meta") of
    Parsec.PSuccess name (Parsec.ParseState _ (restTok : _) _ _ _ _ _ _) True ->
      check "MetadataSyntax upperReference keeps spaced dot unconsumed" (H.unpack name == "M" && H.unpack (Lexer.tokenText restTok) == ".")
    _ -> fail "MetadataSyntax upperReference failed on spaced dot"
  -- A constructor table combines string decoding, nested application
  -- and repeated parenthesized expressions. Construct its tree directly.
  let rowText i = "Row \"k" ++ show i ++ "\" (Just (Pair " ++ show (i+11) ++ " " ++ show (2*i+3) ++ "))"
      row i =
        let string = T.SApp (T.SVar "$MLF.Primitive.fromString")
              (T.SApp (T.SPrimitive T.PTextToChars) (T.SStringLit (H.literal ("k" ++ show i))))
            pair = T.SApp (T.SApp (T.SConstructor "Pair") (T.SIntLit (i+11))) (T.SIntLit (2*i+3))
        in T.SApp (T.SApp (T.SConstructor "Row") string) (T.SApp (T.SConstructor "Just") pair)
      cons x xs = T.SApp (T.SApp (T.SConstructor ":") x) xs
  forM_ [0,1,3,25,250] $ \n -> do
    let indices = [0..n-1]
        text = "[" ++ intercalate ", " (map rowText indices) ++ "]"
        expected = foldr cons (T.SConstructor "[]") (map row indices)
    case Parser.parseExprWithProfile T.SharedHaskellV1 "Rows.hs" (H.literal text) of
      T.Right value -> check "constructor table has the expected tree" (Equality.eqSExpr expected value)
      T.Left message -> fail (H.unpack message)

patternArgumentChecks :: IO ()
patternArgumentChecks = do
  let same (Parsec.PSuccess xs end used) (Parsec.PSuccess ys end' used') =
        length xs == length ys && and (zipWith Equality.eqSPattern xs ys)
          && stateView end == stateView end' && used == used'
      same (Parsec.PFailure message end used) (Parsec.PFailure message' end' used') =
        H.unpack message == H.unpack message' && stateView end == stateView end' && used == used'
      same _ _ = False
      heads = [[], ["x"], ["_","x"], ["(","Box","x",")"], ["z","@","_"], ["~"], ["("], ["["]]
      tails = [[], ["="], ["->"], [")"], ["|"], [","], ["x","->"], ["Box","x","="]]
      parsers = [(Parsec.pMany Parser.patternAtom, Parser.patternArguments),
                 (Parsec.pSome Parser.patternAtom, Parser.nonemptyPatternArguments)]
  forM_ [T.SharedHaskellV1,T.MlfHaskellV1,T.MetadataSyntax] $ \syntax ->
    forM_ [prefix ++ suffix | prefix <- heads, suffix <- tails] $ \input ->
      forM_ parsers $ \(ordinary,actual) ->
        let state = stateFor syntax input
        in check ("pattern arguments at " ++ show input)
             (same (Parsec.pRun ordinary state) (Parsec.pRun actual state))
  let stop syntax text line column =
        let token = Lexer.Token text line column (error "end line") (error "end column")
            state = Parsec.initialParseState "Manual" (token : error "suffix") (error "EOF") syntax "Manual" "pkg"
        in case Parsec.pRun Parser.patternArguments state of
             Parsec.PSuccess [] _ False -> True
             _ -> False
      demanded label value = do
        result <- try (evaluate value) :: IO (Either ErrorCall Bool)
        check ("pattern delimiter forces " ++ label)
          (case result of Left e -> takeWhile (/= '\n') (displayException e) == label; Right _ -> False)
  forM_ ["=", "->", ")"] $ \delimiter -> do
    check "pattern delimiter leaves the suffix lazy" (stop T.SharedHaskellV1 delimiter 3 1)
    demanded "line" (stop T.SharedHaskellV1 delimiter (error "line") 1)
    demanded "column" (stop T.SharedHaskellV1 delimiter 3 (error "column"))
  demanded "syntax" (stop (error "syntax") (error "text") 3 1)

tokenChoiceChecks :: IO ()
tokenChoiceChecks = do
  let sameString (Parsec.PSuccess a end used) (Parsec.PSuccess b end' used') =
        H.unpack a == H.unpack b && stateView end == stateView end' && used == used'
      sameString (Parsec.PFailure msg end used) (Parsec.PFailure msg' end' used') =
        H.unpack msg == H.unpack msg' && stateView end == stateView end' && used == used'
      sameString _ _ = False
      oldToken s = Parsec.pSatisfy (Prim.eqString s) s
      vocab = ["if", "then", "=", "->", ")", "::", "x", ""]
      inputs = [[], ["if"], ["x"], ["->", "x"], ["if", "("]]
  forM_ [T.SharedHaskellV1, T.MlfHaskellV1, T.MetadataSyntax] $ \syntax -> do
    forM_ inputs $ \stream -> do
      let st = stateFor syntax stream
      forM_ vocab $ \word -> do
        let lit = H.literal word
        check "pToken matches pSatisfy eqString"
          (sameString (Parsec.pRun (oldToken lit) st) (Parsec.pRun (Parsec.pToken lit) st))
      let oldChoices = Parsec.pChoices (map (oldToken . H.literal) ["if", "then", "->"])
          newChoices = Parsec.pChoices (map (Parsec.pToken . H.literal) ["if", "then", "->"])
          oldDeeper = Parsec.pChoice (Parsec.pTry (Parsec.pThen (oldToken "if") (oldToken ")"))) (oldToken "else")
          newDeeper = Parsec.pChoice (Parsec.pTry (Parsec.pThen (Parsec.pToken "if") (Parsec.pToken ")"))) (Parsec.pToken "else")
      check "pChoices preserves diagnostics and cursor"
        (sameString (Parsec.pRun oldChoices st) (Parsec.pRun newChoices st))
      check "pChoice preserves deeper unconsumed failure"
        (sameString (Parsec.pRun oldDeeper st) (Parsec.pRun newDeeper st))
  _ <- evaluate (Parsec.pToken (error "unused pToken spelling"))
  let eofState = stateFor T.SharedHaskellV1 []
  case Parsec.pRun (Parsec.pToken (error "lazy EOF expected")) eofState of
    Parsec.PFailure _ _ False -> pure ()
    _ -> fail "EOF pToken failure forced expected spelling"
  let partialTok = Lexer.Token "x" 4 7 (error "endLine") (error "endCol")
      lazyState = Parsec.initialParseState "Lazy.hs" (partialTok : error "lazy tail") (error "lazy EOF") T.SharedHaskellV1 "Lazy" "pkg"
      constParser res = Parsec.Parser (const res)
      unconsumed = Parsec.pChoice (constParser (Parsec.PFailure (error "err1") lazyState False)) (constParser (Parsec.PFailure (error "err2") lazyState False))
  case Parsec.pRun unconsumed lazyState of
    Parsec.PFailure _ _ False -> pure ()
    _ -> fail "pChoice forced unconsumed failure message or token suffix"

sourceQuotedCursorChecks :: IO ()
sourceQuotedCursorChecks = do
  let outer result = case result of
        T.Left _ -> False
        T.Right _ -> True
      demanded description label value = do
        result <- try (evaluate value) :: IO (Either ErrorCall Bool)
        check (description ++ " forces " ++ label)
          (case result of Left e -> takeWhile (/= '\n') (displayException e) == label; Right _ -> False)
      scan file src cursor =
        let text = H.literal src
        in Lexer.scanSourceQuoted file text (Prim.stringLength text) cursor
  -- Stepping past an ordinary character or escape forces line then column
  -- before entering the next step, matching the baseline Cursor advance.
  forM_ [("ordinary char EOF", "a"),
         ("ordinary char closing quote", "a\""),
         ("ordinary char bad escape", "a\\q"),
         ("simple escape EOF", "\\n"),
         ("empty escape closing quote", "\\&\""),
         ("numeric escape EOF", "\\65"),
         ("gap escape EOF", "\\ \\"),
         ("gap newline escape EOF", "\\\n\\")] $ \(tag, src) -> do
    demanded (tag ++ " bad line") "line" (outer (scan (error "file") src (Lexer.Cursor 0 (error "line") 1)))
    demanded (tag ++ " bad line before col") "line" (outer (scan (error "file") src (Lexer.Cursor 0 (error "line") (error "col"))))
    demanded (tag ++ " bad col") "col" (outer (scan (error "file") src (Lexer.Cursor 0 1 (error "col"))))
  -- Zero-step outcomes remain lazy in line, column and file when only the
  -- outer Either constructor is demanded.
  let lazyCursor = Lexer.Cursor 0 (error "line") (error "col")
  forM_ [("immediate EOF", ""),
         ("immediate non-printable", "\0"),
         ("immediate bad escape", "\\q"),
         ("immediate unterminated escape", "\\")] $ \(tag, src) -> do
    check (tag ++ " stays lazy on outer Left") (not (outer (scan (error "file") src lazyCursor)))
    demanded (tag ++ " error text forces file first") "file"
      (case scan (error "file") src lazyCursor of
        T.Left msg -> Prim.stringLength msg >= 0
        T.Right _ -> False)
  check "immediate closing quote stays lazy on outer Right"
    (outer (scan (error "file") "\"" lazyCursor))
  demanded "immediate closing quote cursor forces line before col" "line"
    (case scan (error "file") "\"" lazyCursor of
      T.Right c -> Lexer.cursorIndex c >= 0
      T.Left _ -> False)
  demanded "immediate closing quote cursor forces col after line" "col"
    (case scan (error "file") "\"" (Lexer.Cursor 0 1 (error "col")) of
      T.Right c -> Lexer.cursorIndex c >= 0
      T.Left _ -> False)

moduleChecks :: IO ()
moduleChecks = do
  let prologue = "-- mlf:syntax shared-haskell-v1\n{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\n"
      shared = prologue ++ "module Operators where {\nprefix = (M.+);\ninfixValue = left M.N.++ right;\n}\n"
      spanAt line start end = T.SourceSpan "span-package" "Operators" "Operators.hs" line start line end
      variable line name start end = T.SCallSite name (spanAt line start end) (T.SVar name)
      expectedPrefix = T.SCallSite "+" (spanAt 4 11 14) (T.SVar "M.+")
      expectedInfix = T.SApp (T.SApp
        (T.SCallSite "++" (spanAt 5 19 25) (T.SVar "$MLF.Infix.M.N.++"))
        (variable 5 "left" 14 18)) (variable 5 "right" 26 31)
  case Parser.parseModuleWithProfileInPackage "span-package" T.SharedHaskellV1 "Operators.hs" (H.literal shared) of
    T.Right (T.SourceModule _ _ _ _ _ _ _ values _ _ _) -> do
      let binding wanted = [body | (name,_,body) <- values, Prim.eqString name wanted]
      case (binding "prefix",binding "infixValue") of
        ([prefix],[infixValue]) -> do
          check "normal module parser preserves qualified prefix call sites"
            (Equality.eqSExpr expectedPrefix prefix)
          check "normal module parser preserves qualified infix call sites"
            (Equality.eqSExpr expectedInfix infixValue)
        _ -> fail "module parser lost operator bindings"
    T.Left message -> fail (H.unpack message)

-- Reproduce the pre-9815b98 append accumulator without duplicating any pattern
-- normalization. This catches ordering/fresh-name changes on wide mixed rows.
oldNormalizeRow env values (Surface.MatchRow patterns body rowIndex) = do
  (normalized, rhs) <- Std.foldM
    (\(done,current) (value,pattern) -> do
      (next,updated) <- Surface.normalizePattern env value pattern current
      Fresh.freshPure (done ++ [next],updated)) ([],body) (zip values patterns)
  Fresh.freshPure (Surface.MatchRow normalized rhs rowIndex)

sameRow (Surface.MatchRow patterns body rowIndex) (Surface.MatchRow other rhs otherIndex) =
  length patterns == length other && and (zipWith Equality.eqSPattern patterns other) &&
    Equality.eqSExpr body rhs && rowIndex == otherIndex

sameFresh (T.Left a) (T.Left b) = Prim.eqString a b
sameFresh (T.Right (a,counter,used)) (T.Right (b,otherCounter,otherUsed)) =
  sameRow a b && counter == otherCounter &&
    map H.unpack (Set.toList used) == map H.unpack (Set.toList otherUsed)
sameFresh _ _ = False

rowChecks :: IO ()
rowChecks = do
  let name prefix i = H.literal (prefix ++ show i)
      patternAt i = case i `mod` 4 of
        0 -> T.SAsPattern (name "as" i) (T.SIntPattern (fromIntegral i))
        1 -> T.SLazyPattern (T.SNestedPattern "(,)"
          [T.SDefaultPattern (T.Just (name "first" i)),T.SDefaultPattern (T.Just (name "last" i))])
        2 -> T.SDefaultPattern (T.Just (name "plain" i))
        _ -> T.SAsPattern (name "outer" i)
          (T.SLazyPattern (T.SDefaultPattern (T.Just (name "lazy" i))))
      runRow normal values patterns = Fresh.runFreshState
        (normal Data.emptyDataEnv values (Surface.MatchRow patterns (T.SVar "result") 73)) 17
        (Fresh.reservedNames ["lazyPatternMatch17","lazyPatternHead19","matchValue18"])
  forM_ [0,1,2,7,32] $ \width -> do
    let patterns = map patternAt [0..width-1]
        values = [T.SVar (name "value" i) | i <- [0..width-1]]
    check ("row order, row identity, fresh counter and reserved names at width " ++ show width)
      (sameFresh (runRow oldNormalizeRow values patterns) (runRow Surface.normalizeRow values patterns))
  forM_ [0,1,2,17,128,1024] $ \width -> do
    let patterns = [T.SIntPattern (fromIntegral i) | i <- [0..width-1]]
        values = replicate width (T.SVar "value")
    check ("wide row preserves every column at width " ++ show width)
      (sameFresh (runRow oldNormalizeRow values patterns) (runRow Surface.normalizeRow values patterns))

datatypeKindChecks :: IO ()
datatypeKindChecks = do
  let scalar n = T.Applied n []
      int = scalar "Int"
      declaration n cs = T.DataDecl n [] cs
      con n fs = T.ConstructorDecl n fs
      container = T.DataDeclK "Container" [("f",T.KArrow T.Star T.Star),("a",T.Star)]
        [con "MkContainer" [T.Application (T.Parameter "f") (T.Parameter "a")]]
      wrapped = declaration "Wrapped" [con "MkWrapped" [T.Applied "Container" [scalar "[]",int]]]
      diagnostic :: T.Either H.String a -> Maybe String
      diagnostic result = case result of
        T.Left msg -> Just (H.unpack msg)
        T.Right _ -> Nothing
  check "a field can instantiate a later nominal declaration with a higher-kinded binder"
    (diagnostic (Data.validateDeclarations [wrapped,container]) == Nothing)
  let wrongArity = declaration "First" [con "MkFirst" [T.Applied "Int" [error "over-arity argument was forced"]]]
      fakeInt = T.DataDecl "Int" ["a"] [con "FakeInt" []]
  check "the primitive arity wins even before a later conflicting declaration is visited"
    (diagnostic (Data.validateDeclarations [wrongArity,fakeInt]) ==
      Just "invalid type constructor arity: Int expects 0, got 1")
  let forwardError = declaration "Broken" [con "MkBroken" [T.Applied "Missing" (error "unknown argument spine was forced")]]
      duplicate = declaration "Broken" [con "Another" []]
  check "global uniqueness precedes field checks" (diagnostic (Data.validateDeclarations [forwardError,duplicate]) ==
    Just "duplicate data type")
  check "an unknown head precedes its own argument and a later declaration error"
    (diagnostic (Data.validateDeclarations [forwardError,fakeInt]) == Just "unknown field type: Missing")
  let duplicateCtor = declaration "Second" [con "MkBroken" (error "duplicate constructor fields forced")]
  check "constructor uniqueness still precedes the first field error"
    (diagnostic (Data.validateDeclarations [forwardError,duplicateCtor]) == Just "duplicate data constructor")
  let user = declaration "UserOwner" [con "MLFLegacyUnit" [int]]
  check "source constructors take precedence over builtins in the validated tables"
    (case Data.validateDeclarations [wrapped,user,container] of
      T.Left _ -> False
      T.Right env -> case (Data.lookupConstructor env "MLFLegacyUnit", Data.lookupDatatype env "MLFLegacyUnit", Data.lookupDatatype env "Container") of
        (T.Right (owner, c), T.Right builtin, T.Right local) ->
          Data.datatypeName owner == "UserOwner" && length (Data.constructorFields c) == 1 &&
          Data.datatypeName builtin == "MLFLegacyUnit" && length (Data.datatypeBinders local) == 2
        _ -> False)
  let loose = declaration "Loose" [con "MkLoose" []]
      applied = T.Applied "Loose" [int]
      forged = T.DataEnv Map.empty Map.empty (Map.fromList H.v_compareString [("Ambient",T.Star)])
  check "raw field checking keeps the argument-count fallback in an incomplete environment"
    (case Data.fieldKind [loose] Data.emptyDataEnv Map.empty applied of T.Right T.Star -> True; _ -> False)
  check "a raw environment kind cannot introduce an undeclared field type"
    (diagnostic (Data.fieldKind [] forged Map.empty (scalar "Ambient")) == Just "unknown field type: Ambient")
  check "standalone constructor and declaration checks keep the open field fallback"
    (diagnostic (Data.validateConstructor [loose] Data.emptyDataEnv loose (con "Open" [applied])) == Nothing &&
     diagnostic (Data.validateDeclaration [loose] Data.emptyDataEnv (declaration "Open" [con "Open" [applied]])) == Nothing)

moduleHeaderChecks :: IO ()
moduleHeaderChecks = do
  let sharedPrologue =
        "-- mlf:syntax shared-haskell-v1\n" ++
        "{-# LANGUAGE FlexibleContexts, FlexibleInstances, KindSignatures, MultiParamTypeClasses, NoImplicitPrelude, NoMonomorphismRestriction, OverloadedStrings, RankNTypes #-}\n"
      noCheck _ _ = T.Right ()
      importView (T.Import name qual alias sel) =
        (H.unpack name, qual, case alias of { T.Nothing -> Nothing; T.Just a -> Just (H.unpack a) }, selView sel)
      selView T.Everything = (0 :: Int, [])
      selView (T.Only xs) = (1, map exportView xs)
      selView (T.Hiding xs) = (2, map exportView xs)
      exportView (T.ExportModule m) = "M:" ++ H.unpack m
      exportView (T.ExportValue v) = "V:" ++ H.unpack v
      exportView (T.ExportType t T.Abstract) = "T:" ++ H.unpack t
      exportView (T.ExportType t T.AllMembers) = "T:" ++ H.unpack t ++ "(..)"
      exportView (T.ExportType t (T.Members ms)) = "T:" ++ H.unpack t ++ "(" ++ intercalate "," (map H.unpack ms) ++ ")"
      fullSummary file src =
        case Parser.parseModuleChecking "main" noCheck (H.literal file) (H.literal src) of
          T.Left err -> Left (H.unpack err)
          T.Right m@(T.SourceModule _ _ _ imps _ _ _ _ _ syn _) ->
            Right (H.unpack (Lexer.sourceSyntaxName syn), H.unpack (Parser.moduleIdentity m), map importView imps)
      headerSummary file src =
        case Parser.parseModuleHeaderChecking noCheck (H.literal file) (H.literal src) of
          T.Left err -> Left (H.unpack err)
          T.Right h ->
            Right (H.unpack (Lexer.sourceSyntaxName (Parser.headerSyntax h)), H.unpack (Parser.headerModuleIdentity h), map importView (Parser.headerImports h))
      partialSummary step file src = go step
        where
          total = length src
          go n =
            let taken = min total n
                isPartial = taken < total
                prefix = take taken src
            in case Parser.parseModuleHeaderPartialChecking isPartial noCheck (H.literal file) (H.literal prefix) of
                 T.Left err -> Left (H.unpack err)
                 T.Right Parser.ModuleHeaderNeedMore ->
                   if not isPartial
                     then Left "unexpected ModuleHeaderNeedMore at full source"
                     else go (min total (max (taken + step) (taken * 2)))
                 T.Right (Parser.ModuleHeaderReady h) ->
                   Right (H.unpack (Lexer.sourceSyntaxName (Parser.headerSyntax h)), H.unpack (Parser.headerModuleIdentity h), map importView (Parser.headerImports h))
      validCases =
        [ ("LayoutBasic.hs", sharedPrologue ++ "module LayoutBasic where\nimport A\nimport qualified B.C as D\nfoo = 1\n")
        , ("MultiExport.hs", sharedPrologue ++ "module MultiExport (\n  module X,\n  Foo(..),\n  Bar(Con1, Con2, (+)),\n  baz,\n  (>>=)\n) where\nimport qualified A.B as C (\n  x,\n  Y(..),\n  (+)\n)\nimport D\n  hiding\n    ( z\n    )\ndata T = T\n")
        , ("ExplicitBraces.hs", sharedPrologue ++ "module ExplicitBraces where {\n  import A;\n  import qualified B as C (x);\n  x = 1\n}\n")
        , ("ExplicitEmpty.hs", sharedPrologue ++ "module ExplicitEmpty where {}\n")
        , ("ExplicitNoSemi.hs", sharedPrologue ++ "module ExplicitNoSemi where { import A }\n")
        , ("NoImportsLayout.hs", sharedPrologue ++ "module NoImportsLayout where\ndata OnlyDecl = OnlyDecl\n")
        , ("EmptyNamed.hs", sharedPrologue ++ "module EmptyNamed where\n")
        , ("InlineWhere.hs", sharedPrologue ++ "module InlineWhere where import A; import B; x = 1\n")
        , ("NestedComments.hs", sharedPrologue ++ "{- outer {- inner -} -}\n-- line comment\nmodule NestedComments where\n{- c1 {- c2 -} -}\nimport A\n-- between\nimport B\n-- before decl\nx = 1\n")
        , ("IndentedLayout.hs", sharedPrologue ++ "module IndentedLayout where\n  import A\n  import B (\n    foo\n  )\n  x = 1\n")
        , ("HeaderlessImport.emlf", "import A\nimport qualified B as C\nmain = 1\n")
        , ("HeaderlessCommentImport.emlf", "{- c -} import A\nimport B\nmain = 1\n")
        , ("HeaderlessBraces.emlf", "{ import A; x = 1 }\n")
        , ("HeaderlessMain.emlf", "main = 42\n")
        , ("CommentsOnly.emlf", "-- only a comment\n{- nested {- block -} -}\n")
        , ("LongPrologueAndHeader.hs", sharedPrologue ++ concat (replicate 90 ("-- " ++ replicate 48 'a' ++ "中😀\n")) ++ "module LongPrologueAndHeader (\n" ++ concat (replicate 120 "  exportedName,\n") ++ "  lastExport\n) where\n" ++ concat (replicate 80 "import A.B.C\n") ++ "x = 1\n")
        , ("MlfInfixWildBraces.emlf", "module A where { _ %% y = y }\n")
        , ("MlfInfixWildLayout.emlf", "module A where\n_ %% y = y\n")
        , ("MlfInfixWildAfterImport.emlf", "module A where\nimport B\n_ %% y = y\n")
        , ("MlfInfixLazyBraces.emlf", "module A where { ~x %% y = y }\n")
        , ("MlfInfixLazyLayout.emlf", "module A where\n~x %% y = y\n")
        , ("MlfInfixLazyAfterImport.emlf", "module A where\nimport B\n~x %% y = y\n")
        , ("MlfComposeBody.emlf", "module A where\nimport B\nf = Just . g\n")
        , ("GuestPragmasHeader.emlf", "{-# OPTIONS_GHC -Wall #-}\n{-# LANGUAGE Safe, CPP, FunctionalDependencies, DeriveDataTypeable #-}\n{-# INLINE[1] f #-}\nmodule GuestPragmasHeader where\n{-# MINIMAL f | g #-}\nimport A\n{-# NOINLINE[~0] f #-}\nimport qualified B as C\n{-# INLINEABLE f #-}\n{-# INLINABLE f #-}\nf = 1\n")
        , ("GuestNestedPragma.emlf", "{-# OPTIONS_GHC {- nested -}\n  -Wall #-}\nmodule GuestNestedPragma where\nimport A\n{-# INLINE f {- note -} #-}\nf = 1\n")
        ]
  forM_ validCases $ \(file, src) -> do
    let expected = fullSummary file src
        actual = headerSummary file src
    case (expected, actual) of
      (Right expVal, Right actVal) ->
        check ("header parity (full) on " ++ file) (actVal == expVal)
      other -> fail ("valid case must produce Right/Right on " ++ file ++ ", got: " ++ show other)
    forM_ [1, 7, 64, 4096] $ \chunk ->
      case (expected, partialSummary chunk file src) of
        (Right expVal, Right actVal) ->
          check ("header parity (partial chunk=" ++ show chunk ++ ") on " ++ file) (actVal == expVal)
        other -> fail ("valid case must produce Right/Right (chunk=" ++ show chunk ++ ") on " ++ file ++ ", got: " ++ show other)
  -- The header scan stops before the body, even for a bare expression.
  let bare = "HeaderlessExpr.emlf"
      expectedHeader = Right ("mlf-haskell-v1", "Main", [])
  case fullSummary bare "42\n" of
    Left msg -> check "bare expression must fail file parsing"
      ("HeaderlessExpr.emlf:1:1: source files contain declarations only" `isPrefixOf` msg)
    Right _ -> fail "file parser accepted a bare expression"
  case fullSummary "Main.emlf" "main :: Int = 1\n" of
    Left msg -> check ("malformed headerless signature preserves first error: " ++ msg)
      (msg == "Main.emlf:1:13: unexpected =; expected }")
    Right _ -> fail "file parser accepted a malformed headerless signature"
  check "headerless expression has an implicit Main header"
    (headerSummary bare "42\n" == expectedHeader)
  forM_ [1, 7, 64, 4096] $ \chunk ->
    check ("bare expression header (partial chunk=" ++ show chunk ++ ")")
      (partialSummary chunk bare "42\n" == expectedHeader)
  -- Body syntax errors must not break header parsing (body is validated by emlf).
  let bodyBroken =
        [ ("BodyErrBraces.hs", sharedPrologue ++ "module BodyErrBraces where {\n  import A;\n  x = ;\n}\n", "BodyErrBraces", ["A"])
        , ("BodyErrLayout.hs", sharedPrologue ++ "module BodyErrLayout where\nimport A\nthis is invalid @@@\n", "BodyErrLayout", ["A"])
        , ("BodyErrNoImports.emlf", "-- mlf:syntax mlf-haskell-v1\nmodule BodyErrNoImports where { x = ; }\n", "BodyErrNoImports", [])
        ]
  forM_ bodyBroken $ \(file, src, modName, imps) ->
    case headerSummary file src of
      Right (_, actualMod, actualImps) ->
        check ("header parser ignores body syntax error on " ++ file)
          (actualMod == modName && map (\(n, _, _, _) -> n) actualImps == imps)
      Left err -> fail ("header parser unexpectedly failed on body error " ++ file ++ ": " ++ err)
  -- Header, prologue, import, reserved-name, and layout errors must still fail.
  let mustFail =
        [ ("UnnamedShared.hs", sharedPrologue ++ "x = 1\n", "shared source requires a named declaration-only module")
        , ("PreludeImport.hs", sharedPrologue ++ "module A where\nimport Prelude\nx = 1\n", "Prelude")
        , ("ReservedPrim.hs", sharedPrologue ++ "module MLF.Primitive where\nx = 1\n", "MLF.Primitive is a reserved")
        , ("ReservedPrelude.emlf", "module Prelude where\nx = 1\n", "Prelude is reserved")
        , ("SpaceDot.hs", sharedPrologue ++ "module A where\nimport B . C\nx = 1\n", "whitespace")
        , ("EmptyImport.hs", sharedPrologue ++ "module A where { import ; }\n", "unexpected ;")
        , ("MissingSemiImport.hs", sharedPrologue ++ "module A where { import B x = 1 }\n", "unexpected x")
        , ("LeadingSemi.hs", sharedPrologue ++ "module A where { ; x = 1 }\n", "unexpected ;")
        , ("TrailingAfterClose.hs", sharedPrologue ++ "module A where {} garbage\n", "unexpected garbage")
        , ("UnterminatedComment.hs", sharedPrologue ++ "module A where\n{- unclosed\nimport B\n", "unterminated comment")
        , ("LateMarker.hs", sharedPrologue ++ "module A where\n-- mlf:syntax shared-haskell-v1\nimport B\nx = 1\n", "prologue")
        , ("LatePragma.hs", sharedPrologue ++ "module A where\n{-# LANGUAGE OverloadedStrings #-}\nimport B\nx = 1\n", "prologue")
        , ("TabInHeader.hs", sharedPrologue ++ "module A where\n\timport B\nx = 1\n", "spaces-only whitespace")
        , ("ExplicitCloseImplicit.hs", sharedPrologue ++ "module A where\n  import B }", "unexpected }")
        , ("DedentCloseImplicit.hs", sharedPrologue ++ "module A where\n  import B\n}\n", "shared continuation lines must be indented")
        , ("DedentAfterImport.hs", sharedPrologue ++ "module A where\n  import B\nx = 1\n", "unexpected x")
        -- P1 #2: trailing backslash at EOF must return unterminated string escape (not out-of-bounds crash).
        , ("UnterminatedEscEof.hs", sharedPrologue ++ "module A where { import \"abc\\", "unterminated string escape")
        , ("BadStringEsc.hs", sharedPrologue ++ "module A where { import \"abc\\q\" }", "unknown string escape")
        , ("UnterminatedStringGap.hs", sharedPrologue ++ "module A where { import \"abc\\   ", "string gaps")
        -- P1 #3: delimiters, dots, and non-space comments must never be silently dropped or reordered.
        , ("SemiAfterWhere.hs", sharedPrologue ++ "module A where ; import Prelude\n", "unexpected ;")
        , ("BraceAfterWhere.hs", sharedPrologue ++ "module A where }", "unexpected }")
        , ("DotNextLineAfterImport.hs", sharedPrologue ++ "module A where\nimport B\n.C\n", "qualified names must not contain whitespace before the dot")
        , ("NoSpaceLateMarker.hs", sharedPrologue ++ "module A where\n--mlf:syntax x\nimport B\n", "shared line comments require a space after --")
        , ("QualOpNextLineAfterImport.hs", sharedPrologue ++ "module A where\nimport B\n.+\n", "qualified names must not contain whitespace before the dot")
        , ("TrailingDotBeforeBody.hs", sharedPrologue ++ "module A where\nimport B.\nx = 1\n", "qualified names must not contain whitespace after the dot")
        , ("CrlfBeforeImport.hs", sharedPrologue ++ "module A where\r\nimport B\n", "spaces-only whitespace")
        , ("SameIndentSemiAfterImport.hs", sharedPrologue ++ "module A where\nimport B\n; import C\n", "shared continuation lines must be indented")
        , ("MlfSemiAfterWhere.emlf", "module A where ; import B\n", "unexpected ;")
        , ("MlfBraceAfterWhere.emlf", "module A where }", "unexpected }")
        , ("MlfDotNextLineAfterImport.emlf", "module A where\nimport B\n.C\n", "qualified names must not contain whitespace before the dot")
        , ("MlfTrailingDotBeforeBody.emlf", "module A where\nimport B.\nx = 1\n", "qualified names must not contain whitespace after the dot")
        , ("MlfIncompleteDot.emlf", "module A where\nimport B.", "incomplete qualified name")
        , ("MlfSpaceDot.emlf", "module A where\nimport B . C\nx = 1\n", "unexpected .")
        -- v4 SSOT: embedded '--' in operators and deferred token errors match full parser.
        , ("EmbedDashTab.hs", sharedPrologue ++ "module A where\nimport B (+-- \tx\n  )\n", "token is outside shared-haskell-v1: +--")
        , ("EmbedDashAscii.hs", sharedPrologue ++ "module A where\nimport B (+-- --x\n  )\n", "token is outside shared-haskell-v1: +--")
        , ("EmbedDotDash.hs", sharedPrologue ++ "module A where\nimport B.--x\n", "shared line comments require a space after --")
        , ("EmbedDashQuote.hs", sharedPrologue ++ "module A where\nimport B (+-- \"\n  )\n", "unescaped non-printable character in source string")
        -- v5 fallback-to-full: embedded '--' followed by late marker or unparenthesized bad string matches full scanner.
        , ("EmbedDashLateMarker.hs", sharedPrologue ++ "module A where\nimport B (+-- -- mlf:syntax x\n  )\n", "source syntax marker must occur in the prologue")
        , ("EmbedDashUnparenQuote.hs", sharedPrologue ++ "module A where\nimport B +-- \"\n", "unescaped non-printable character in source string")
        , ("MlfUnterminatedQuote.emlf", "module A where { import \"", "unterminated string")
        , ("MlfLateLanguageSafe.emlf", "module A where\n{-# LANGUAGE Safe #-}\nimport B\n", "source pragma must occur in the prologue")
        , ("MlfBadCloseInline.emlf", "module A where\n{-# INLINE f -}\nimport B\n", "source pragma must occur in the prologue")
        , ("MlfUnknownPragmaBody.emlf", "module A where\n{-# SPECIALIZE f :: Int -> Int #-}\nimport B\n", "source pragma must occur in the prologue")
        , ("MlfUnterminatedInline.emlf", "module A where\n{-# INLINE f\nimport B\n", "unterminated comment")
        , ("SharedOptionsGhcPrologue.hs", "{-# OPTIONS_GHC -Wall #-}\n" ++ sharedPrologue ++ "module A where\nx = 1\n", "shared-haskell-v1 requires exactly the approved LANGUAGE extension set")
        , ("SharedInlineBody.hs", sharedPrologue ++ "module A where\n{-# INLINE x #-}\nx = 1\n", "shared pragmas must occur in the prologue")
        ]
  forM_ mustFail $ \(file, src, needle) -> do
    let actual = headerSummary file src
        expected = fullSummary file src
    case actual of
      Left err -> do
        check ("header error on " ++ file ++ " missing " ++ show needle ++ ", got: " ++ err)
          (needle `isInfixOfStr` err)
        check ("header error parity with full parser on " ++ file ++ ": actual=" ++ show actual ++ " expected=" ++ show expected)
          (actual == expected)
        forM_ [1, 7, 64, 4096] $ \chunk ->
          check ("partial header error parity (chunk=" ++ show chunk ++ ") on " ++ file)
            (partialSummary chunk file src == expected)
      Right ok -> fail ("header parser unexpectedly accepted " ++ file ++ ": " ++ show ok)
  -- Explicit '}' after implicit where with trailing newline/body must still fail in both full and header parsers.
  forM_
    [ ("BraceAfterWhereNl.hs", sharedPrologue ++ "module A where }\n")
    , ("BraceAfterWhereBody.hs", sharedPrologue ++ "module A where }\nx = 1\n")
    , ("MlfBraceAfterWhereNl.emlf", "module A where }\n")
    ]
    $ \(file, src) -> do
      case (fullSummary file src, headerSummary file src) of
        (Left ef, Left eh) -> do
          check ("full error on " ++ file) ("unexpected }" `isInfixOfStr` ef)
          check ("header error on " ++ file) ("unexpected }" `isInfixOfStr` eh)
          forM_ [1, 7, 64, 4096] $ \chunk ->
            check ("partial header error (chunk=" ++ show chunk ++ ") on " ++ file)
              (partialSummary chunk file src == Left eh)
        other -> fail ("expected both full and header rejection on " ++ file ++ ", got: " ++ show other)
  -- Profile -> expectation -> token/layout/parser error ordering under source-syntax mismatch.
  let mismatchCheck file syntax _ =
        if H.unpack (Lexer.sourceSyntaxName syntax) == "mlf-haskell-v1"
          then T.Right ()
          else T.Left (H.literal (file ++ ": source-syntax does not match source marker"))
      fullChecked file src =
        case Parser.parseModuleChecking "main" (mismatchCheck file) (H.literal file) (H.literal src) of
          T.Left err -> Left (H.unpack err)
          T.Right _ -> Right ()
      headerChecked file src =
        case Parser.parseModuleHeaderChecking (mismatchCheck file) (H.literal file) (H.literal src) of
          T.Left err -> Left (H.unpack err)
          T.Right _ -> Right ()
      partialChecked step file src =
        let total = length src
            go n =
              let taken = min total n
                  isPartial = taken < total
                  prefix = take taken src
               in case Parser.parseModuleHeaderPartialChecking isPartial (mismatchCheck file) (H.literal file) (H.literal prefix) of
                    T.Left err -> Left (H.unpack err)
                    T.Right Parser.ModuleHeaderNeedMore ->
                      if not isPartial
                        then Left "unexpected ModuleHeaderNeedMore"
                        else go (min total (max (taken + step) (taken * 2)))
                    T.Right (Parser.ModuleHeaderReady _) -> Right ()
         in go (min total step)
      orderingCases =
        [ ("OrderBadCommentVsMismatch.hs", sharedPrologue ++ "module A where\n--mlf:syntax x\nimport B\n", "shared line comments require a space after --")
        , ("OrderTabVsMismatch.hs", sharedPrologue ++ "module A where\n\timport B\n", "spaces-only whitespace")
        , ("OrderLateMarkerVsMismatch.hs", sharedPrologue ++ "module A where\n-- mlf:syntax shared-haskell-v1\nimport B\n", "must occur in the prologue")
        , ("OrderMismatchVsSyntaxErr.hs", sharedPrologue ++ "module A where { import ; }\n", "source-syntax does not match source marker")
        , ("OrderEmbedDashTabVsMismatch.hs", sharedPrologue ++ "module A where\nimport B (+-- \tx\n  )\n", "source-syntax does not match source marker")
        , ("OrderEmbedDashAsciiVsMismatch.hs", sharedPrologue ++ "module A where\nimport B (+-- --x\n  )\n", "source-syntax does not match source marker")
        , ("OrderEmbedDotDashVsMismatch.hs", sharedPrologue ++ "module A where\nimport B.--x\n", "shared line comments require a space after --")
        , ("OrderEmbedDashQuoteVsMismatch.hs", sharedPrologue ++ "module A where\nimport B (+-- \"\n  )\n", "source-syntax does not match source marker")
        , ("OrderEmbedDashLateMarkerVsMismatch.hs", sharedPrologue ++ "module A where\nimport B (+-- -- mlf:syntax x\n  )\n", "source-syntax does not match source marker")
        , ("OrderEmbedDashUnparenQuoteVsMismatch.hs", sharedPrologue ++ "module A where\nimport B +-- \"\n", "source-syntax does not match source marker")
        ]
  forM_ orderingCases $ \(file, src, needle) -> do
    let expected = fullChecked file src
        actual = headerChecked file src
    case actual of
      Left err -> do
        check ("ordering check on " ++ file ++ " missing " ++ show needle ++ ", got: " ++ err)
          (needle `isInfixOfStr` err)
        check ("ordering parity on " ++ file ++ ": actual=" ++ show actual ++ " expected=" ++ show expected)
          (actual == expected)
        forM_ [1, 7, 64, 4096] $ \chunk ->
          check ("partial ordering parity (chunk=" ++ show chunk ++ ") on " ++ file)
            (partialChecked chunk file src == expected)
      Right () -> fail ("ordering case unexpectedly succeeded on " ++ file)
  -- Non-shared P2: callback runs before token scanning, matching parseModuleChecking.
  let sentinelCheck _ _ = T.Left "sentinel"
      nonSharedFile = "A.emlf"
      nonSharedSrc = "module A where { import \""
      fullNonShared =
        case Parser.parseModuleChecking "main" sentinelCheck (H.literal nonSharedFile) (H.literal nonSharedSrc) of
          T.Left err -> Left (H.unpack err)
          T.Right _ -> Right ()
      headerNonShared =
        case Parser.parseModuleHeaderChecking sentinelCheck (H.literal nonSharedFile) (H.literal nonSharedSrc) of
          T.Left err -> Left (H.unpack err)
          T.Right _ -> Right ()
      partialNonShared step =
        let total = length nonSharedSrc
            go n =
              let taken = min total n
                  isPartial = taken < total
                  prefix = take taken nonSharedSrc
               in case Parser.parseModuleHeaderPartialChecking isPartial sentinelCheck (H.literal nonSharedFile) (H.literal prefix) of
                    T.Left err -> Left (H.unpack err)
                    T.Right Parser.ModuleHeaderNeedMore ->
                      if not isPartial
                        then Left "unexpected ModuleHeaderNeedMore"
                        else go (min total (max (taken + step) (taken * 2)))
                    T.Right (Parser.ModuleHeaderReady _) -> Right ()
         in go (min total step)
  check ("non-shared P2 full sentinel check: " ++ show fullNonShared) (fullNonShared == Left "sentinel")
  check ("non-shared P2 header sentinel parity: " ++ show headerNonShared) (headerNonShared == fullNonShared)
  forM_ [1, 7, 64, 4096] $ \chunk ->
    check ("non-shared P2 partial sentinel parity (chunk=" ++ show chunk ++ ")")
      (partialNonShared chunk == fullNonShared)
  -- Closure #2: Lexer.prologueAt public compatibility wrapper still works.
  let compatText = H.literal (sharedPrologue ++ "module Compat where\n")
  case Lexer.prologueAt "Compat.hs" compatText (Prim.stringLength compatText) (Lexer.Cursor 0 1 1) T.Nothing [] of
    T.Right (Lexer.SourcePrologue (T.Just T.SharedHaskellV1) exts endCur) ->
      check "Lexer.prologueAt compatibility wrapper" (length exts == 8 && Lexer.cursorIndex endCur == fromIntegral (length sharedPrologue))
    other -> fail ("Lexer.prologueAt failed: " ++ show (case other of { T.Left e -> H.unpack e; _ -> "unexpected" }))
  -- 2 MiB stack stress: 500-level nested block comment + 200 KiB comment prologue
  -- + 2500 imports + 500 KiB body (body must never be scanned; O(1) stack on imports).
  let nestedOpen = concat (replicate 500 "{- ")
      nestedClose = concat (replicate 500 " -}")
      bigPrologue = sharedPrologue ++ nestedOpen ++ "ok" ++ nestedClose ++ "\n" ++ concat (replicate 2500 ("-- " ++ replicate 76 'p' ++ "\n"))
      manyImports = concat ["import M" ++ show i ++ "\n" | i <- [1 :: Int .. 2500]]
      hugeBody = concat (replicate 8000 ("bodyLine = " ++ replicate 50 '9' ++ "\n"))
      stressSrc = bigPrologue ++ "module StressHeader where\n" ++ manyImports ++ hugeBody
  case partialSummary 4096 "StressHeader.hs" stressSrc of
    Right ("shared-haskell-v1", "StressHeader", imps) ->
      check "stress header import count" (length imps == 2500)
    other -> fail ("stress header failed: " ++ show other)
  -- 2 MiB stack stress for guest skippable pragmas (1500 in-body INLINE pragmas + 200-deep nested pragma comment).
  let deepPragma = "{-# INLINE f " ++ concat (replicate 200 "{- ") ++ "ok" ++ concat (replicate 200 " -}") ++ " #-}\n"
      guestStressSrc =
        "{-# OPTIONS_GHC -Wall #-}\n{-# LANGUAGE Safe, CPP #-}\nmodule GuestStress where\n"
          ++ deepPragma
          ++ "import A\n"
          ++ concat (replicate 1500 "{-# INLINE[1] g #-}\n")
          ++ "g x = x\n"
  case Lexer.sourceSyntaxFor True "GuestStress.hs" (H.literal guestStressSrc) of
    T.Right T.MlfHaskellV1 -> pure ()
    other -> fail ("guest stress sourceSyntaxFor failed: " ++ show (case other of { T.Left e -> H.unpack e; _ -> "unexpected" }))
  case partialSummary 4096 "GuestStress.emlf" guestStressSrc of
    Right ("mlf-haskell-v1", "GuestStress", imps) ->
      check "guest stress header import count" (length imps == 1)
    other -> fail ("guest stress header failed: " ++ show other)
  -- P1-3: Full and chunked header rejection parity for tab-separated LANGUAGE,
  -- sentinel-spoofed LANGUAGE, and guest skippable pragmas in shared-haskell-v1.
  let prologueRejectCases =
        [ ( "SharedTabLang.hs",
            "-- mlf:syntax shared-haskell-v1\n{-# LANGUAGE\tNoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\nmodule SharedTabLang where\n",
            "shared-haskell-v1 requires exactly the approved LANGUAGE extension set"
          ),
          ( "SharedSkipPrologue.hs",
            "{-# OPTIONS_GHC -Wall #-}\n" ++ sharedPrologue ++ "module SharedSkipPrologue where\n",
            "shared-haskell-v1 requires exactly the approved LANGUAGE extension set"
          ),
          ( "MlfTabLang.emlf",
            "{-# LANGUAGE\tSafe #-}\nmodule MlfTabLang where\n",
            "unsupported LANGUAGE pragma in mlf-haskell-v1"
          ),
          ( "MlfSentinelLang.emlf",
            "{-# LANGUAGE <guest pragma> #-}\nmodule MlfSentinelLang where\n",
            "unsupported LANGUAGE pragma in mlf-haskell-v1"
          )
        ]
  forM_ prologueRejectCases $ \(file, src, needle) -> do
    case Lexer.sourceSyntax (H.literal file) (H.literal src) of
      T.Left err -> check ("full prologue reject " ++ file) (needle `isInfixOfStr` H.unpack err)
      T.Right _ -> fail ("full prologue reject unexpectedly passed: " ++ file)
    forM_ [1, 7, 64, 4096] $ \chunk ->
      case partialSummary chunk file src of
        Left err -> check ("partial prologue reject " ++ file ++ " chunk=" ++ show chunk) (needle `isInfixOfStr` err)
        Right ok -> fail ("partial prologue reject unexpectedly passed: " ++ file ++ " -> " ++ show ok)
  -- P1-4: 2 MiB hard-stack pre-module high-density prologue (2000 OPTIONS_GHC
  -- + 2000 LANGUAGE Safe) and 2500-entry comma-separated LANGUAGE list.
  let densePreModuleSrc =
        concat (replicate 2000 "{-# OPTIONS_GHC -Wall #-}\n")
          ++ concat (replicate 2000 "{-# LANGUAGE Safe #-}\n")
          ++ "module DensePrologue where\nimport A\nval = 1\n"
      longCommaExts =
        concat (replicate 2499 "Safe, ") ++ "Safe"
      longCommaSrc =
        "{-# LANGUAGE " ++ longCommaExts ++ " #-}\nmodule LongCommaPrologue where\nimport A\nval = 1\n"
      dupOptionalSrc =
        "{-# LANGUAGE " ++ concat (replicate 2499 "TupleSections, ") ++ "TupleSections #-}\nmodule DupOpt where\nval = 1\n"
  case Lexer.sourceSyntaxFor True "DensePrologue.hs" (H.literal densePreModuleSrc) of
    T.Right T.MlfHaskellV1 -> pure ()
    other -> fail ("dense pre-module sourceSyntaxFor failed: " ++ show (case other of { T.Left e -> H.unpack e; _ -> "unexpected" }))
  case partialSummary 4096 "DensePrologue.emlf" densePreModuleSrc of
    Right ("mlf-haskell-v1", "DensePrologue", imps) ->
      check "dense pre-module prologue import count" (length imps == 1)
    other -> fail ("dense pre-module prologue header failed: " ++ show other)
  case Lexer.sourceSyntaxFor True "LongCommaPrologue.hs" (H.literal longCommaSrc) of
    T.Right T.MlfHaskellV1 -> pure ()
    other -> fail ("long comma LANGUAGE sourceSyntaxFor failed: " ++ show (case other of { T.Left e -> H.unpack e; _ -> "unexpected" }))
  case partialSummary 4096 "LongCommaPrologue.emlf" longCommaSrc of
    Right ("mlf-haskell-v1", "LongCommaPrologue", imps) ->
      check "long comma LANGUAGE header import count" (length imps == 1)
    other -> fail ("long comma LANGUAGE header failed: " ++ show other)
  case Lexer.sourceSyntaxFor True "DupOpt.hs" (H.literal dupOptionalSrc) of
    T.Left err -> check "long duplicate TupleSections rejected in O(1) stack" ("duplicate optional LANGUAGE pragma" `isInfixOfStr` H.unpack err)
    T.Right _ -> fail "long duplicate TupleSections unexpectedly passed"
  -- R3 P1: Legacy exported inspectPrologue -> validateSourceProfile / validateSourcePrologueExtensions
  -- compatibility path still rejects guest skippable pragmas in shared-haskell-v1 while accepting
  -- pure shared-haskell-v1 and guest mlf-haskell-v1.
  let legacySharedSkipSrc =
        "{-# OPTIONS_GHC -Wall #-}\n" ++ sharedPrologue ++ "module SharedSkipLegacy where\n"
      legacyUnmarkedSharedSkipSrc =
        "{-# OPTIONS_GHC -Wall #-}\n{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\nmodule UnmarkedSharedSkip where\n"
      legacyPureSharedSrc = sharedPrologue ++ "module PureSharedLegacy where\n"
      legacyGuestSrc = "{-# OPTIONS_GHC -Wall #-}\n{-# LANGUAGE Safe #-}\nmodule GuestLegacy where\nval = 1\n"
  case Lexer.inspectPrologue "SharedSkipLegacy.hs" (H.literal legacySharedSkipSrc) of
    T.Right prol@(Lexer.SourcePrologue _ exts _) -> do
      case Lexer.validateSourceProfile T.SharedHaskellV1 "SharedSkipLegacy.hs" (H.literal legacySharedSkipSrc) prol of
        T.Left err -> check "legacy validateSourceProfile rejects shared guest skip" ("shared-haskell-v1 requires exactly the approved LANGUAGE extension set" `isInfixOfStr` H.unpack err)
        T.Right () -> fail "legacy validateSourceProfile unexpectedly accepted shared guest skip"
      case Lexer.validateSourcePrologueExtensions T.SharedHaskellV1 "SharedSkipLegacy.hs" exts of
        T.Left err -> check "legacy validateSourcePrologueExtensions rejects shared guest skip" ("shared-haskell-v1 requires exactly the approved LANGUAGE extension set" `isInfixOfStr` H.unpack err)
        T.Right () -> fail "legacy validateSourcePrologueExtensions unexpectedly accepted shared guest skip"
    T.Left err -> fail ("inspectPrologue failed on SharedSkipLegacy: " ++ H.unpack err)
  case Lexer.inspectPrologue "UnmarkedSharedSkip.hs" (H.literal legacyUnmarkedSharedSkipSrc) of
    T.Right prol ->
      case Lexer.validateSourceProfile T.SharedHaskellV1 "UnmarkedSharedSkip.hs" (H.literal legacyUnmarkedSharedSkipSrc) prol of
        T.Left err -> check "legacy validateSourceProfile rejects unmarked shared guest skip" ("shared-haskell-v1 requires exactly the approved LANGUAGE extension set" `isInfixOfStr` H.unpack err)
        T.Right () -> fail "legacy validateSourceProfile unexpectedly accepted unmarked shared guest skip"
    T.Left err -> fail ("inspectPrologue failed on UnmarkedSharedSkip: " ++ H.unpack err)
  case Lexer.inspectPrologue "PureSharedLegacy.hs" (H.literal legacyPureSharedSrc) of
    T.Right prol ->
      case Lexer.validateSourceProfile T.SharedHaskellV1 "PureSharedLegacy.hs" (H.literal legacyPureSharedSrc) prol of
        T.Right () -> pure ()
        T.Left err -> fail ("legacy validateSourceProfile rejected pure shared: " ++ H.unpack err)
    T.Left err -> fail ("inspectPrologue failed on PureSharedLegacy: " ++ H.unpack err)
  case Lexer.inspectPrologue "GuestLegacy.emlf" (H.literal legacyGuestSrc) of
    T.Right prol ->
      case Lexer.validateSourceProfile T.MlfHaskellV1 "GuestLegacy.emlf" (H.literal legacyGuestSrc) prol of
        T.Right () -> pure ()
        T.Left err -> fail ("legacy validateSourceProfile rejected guest mlf: " ++ H.unpack err)
    T.Left err -> fail ("inspectPrologue failed on GuestLegacy: " ++ H.unpack err)
  -- R3 P2-1: Full tokenization under leading whitespace + dense pre-module pragmas stays linear (O(N), 2 MiB stack).
  let leadingSpaceDenseSrc = "\n  \n" ++ densePreModuleSrc
  case Lexer.scanMlfTokens "LeadingSpaceDense.emlf" (H.literal leadingSpaceDenseSrc) of
    T.Right (Lexer.Scanned toks _) ->
      check "leading-space dense prologue full tokenization succeeds" (not (null toks))
    T.Left err -> fail ("leading-space dense prologue scanMlfTokens failed: " ++ H.unpack err)
  where
    isInfixOfStr needle haystack = any (startsWith needle) (tailsStr haystack)
    startsWith [] _ = True
    startsWith _ [] = False
    startsWith (a:as) (b:bs) = a == b && startsWith as bs
    tailsStr [] = [[]]
    tailsStr xs@(_:ys) = xs : tailsStr ys

directCursorEquivalenceChecks :: IO ()
directCursorEquivalenceChecks = do
  let zeroSpan (T.SourceSpan pkg owner _ _ _ _ _) = T.SourceSpan pkg owner "" 0 0 0 0
      normItem (T.SInfixItem op backtick mloc) = T.SInfixItem op backtick (case mloc of T.Just loc -> T.Just (zeroSpan loc); T.Nothing -> T.Nothing)
      normStmt s = case s of
        T.SDoBind p e -> T.SDoBind p (normExpr e)
        T.SDoThen e -> T.SDoThen (normExpr e)
        T.SDoLet n ann e -> T.SDoLet n ann (normExpr e)
        T.SDoLetRec ds -> T.SDoLetRec (map (\(n, m, e) -> (n, m, normExpr e)) ds)
      normExpr e = case e of
        T.SCallSite label loc inner -> T.SCallSite label (zeroSpan loc) (normExpr inner)
        T.SApp f a -> T.SApp (normExpr f) (normExpr a)
        T.SLam x ann body -> T.SLam x ann (normExpr body)
        T.SLet x rhs body -> T.SLet x (normExpr rhs) (normExpr body)
        T.SLetRec ds body -> T.SLetRec (map (\(n, m, v) -> (n, m, normExpr v)) ds) (normExpr body)
        T.SCase scrut alts -> T.SCase (normExpr scrut) (map (\(T.SAlternative p b) -> T.SAlternative p (normExpr b)) alts)
        T.SDo stmts endExpr -> T.SDo (map normStmt stmts) (normExpr endExpr)
        T.SSourceDefinition inner -> T.SSourceDefinition (normExpr inner)
        T.SSharedBind p a b f e' -> T.SSharedBind p (normExpr a) (normExpr b) (normExpr f) (normExpr e')
        T.SAnn inner ann -> T.SAnn (normExpr inner) ann
        T.SInfixChain first items -> T.SInfixChain (normExpr first) (map (\(it, rhs) -> (normItem it, normExpr rhs)) items)
        T.SUnaryNeg inner -> T.SUnaryNeg (normExpr inner)
        T.SGuard c y n -> T.SGuard (normExpr c) (normExpr y) (normExpr n)
        other -> other
      sameParsed label lhs rhs =
        case (Parser.parseExpr "Direct.emlf" (H.literal lhs), Parser.parseExpr "Direct.emlf" (H.literal rhs)) of
          (T.Right a, T.Right b) -> check label (Equality.eqSExpr (normExpr a) (normExpr b))
          (T.Left e, _) -> fail (label ++ " lhs parse failed: " ++ H.unpack e)
          (_, T.Left e) -> fail (label ++ " rhs parse failed: " ++ H.unpack e)
  -- P0-1: chained ordinary else keeps trailing infix inside the inner else branch; legacy guard-if is retired.
  sameParsed "chained else keeps trailing infix"
    "if True then 1 else if False then 2 else 3 + 4"
    "if True then 1 else (if False then 2 else 3 + 4)"
  sameParsed "nested chained else keeps trailing infix"
    "if a then 1 else if b then 2 else if c then 3 else 4 + 5"
    "if a then 1 else (if b then 2 else (if c then 3 else 4 + 5))"
  forM_
    [ ("retired braced guard-if", "if { | otherwise -> 2 }")
    , ("retired layout guard-if", "if | otherwise -> 2")
    , ("retired guard-if in else", "if True then 1 else if { | otherwise -> 2 } + 3")
    ]
    $ \(label, src) ->
      case Parser.parseExpr "Direct.emlf" (H.literal src) of
        T.Left _ -> check label True
        T.Right _ -> fail (label ++ " unexpectedly parsed: " ++ src)
  -- S2-A P2-1: direct ifExpr cursor, consumed flag, and first-error parity across all three syntax profiles.
  forM_
    [ ("SharedHaskellV1", T.SharedHaskellV1)
    , ("MlfHaskellV1", T.MlfHaskellV1)
    , ("MetadataSyntax", T.MetadataSyntax)
    ]
    $ \(profileName, syntax) -> do
      let expectIfErr label toks expectedMsg expectedUsed expectedTok =
            case Parsec.pRun Parser.ifExpr (stateFor syntax toks) of
              Parsec.PFailure msg end used -> do
                let cursorText = H.unpack (Lexer.tokenText (Parsec.stateToken end))
                check
                  (profileName ++ " " ++ label ++ ": got msg=" ++ H.unpack msg ++ " used=" ++ show used ++ " cursor=" ++ cursorText)
                  (H.unpack msg == expectedMsg && used == expectedUsed && cursorText == expectedTok)
              Parsec.PSuccess _ _ _ -> fail (profileName ++ " " ++ label ++ " unexpectedly succeeded")
      expectIfErr "braced guard-if" ["if", "{", "|", "otherwise", "->", "1", "}"] "unexpected {; expected False" True "{"
      expectIfErr "layout guard-if" ["if", "|", "otherwise", "->", "1"] "unexpected |; expected False" True "|"
      expectIfErr "non-if token" ["x"] "unexpected x; expected if" False "x"
      expectIfErr "missing then" ["if", "True", "else", "2"] "unexpected else; expected then" True "else"
      expectIfErr "missing then EOF" ["if", "True"] "unexpected end of input; expected then" True "<end>"
      expectIfErr "missing else" ["if", "True", "then", "1"] "unexpected end of input; expected else" True "<end>"
  -- S2-A P1-1: written semicolon clears inline LetMark so enclosing in / equation where closes implicit blocks in both profiles.
  let isVirtualClose (Lexer.Token txt sl sc el ec) = H.unpack txt == "}" && sl == el && sc == ec
      virtualClosesBeforeLast keyword toks =
        let go revBefore best rest = case rest of
              [] -> best
              t : more ->
                let nextBest =
                      if H.unpack (Lexer.tokenText t) == keyword
                        then length (takeWhile isVirtualClose revBefore)
                        else best
                 in go (t : revBefore) nextBest more
         in go [] (-1) toks
      sharedModHeader =
        "-- mlf:syntax shared-haskell-v1\n"
          ++ "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\n"
          ++ "module M where\n"
      mlfModHeader = "-- mlf:syntax mlf-haskell-v1\nmodule M where\n"
  let sigX = Parser.Signature "x" (T.SAnnotation [] (T.SCon "Int" []))
      defX = Parser.Equation "x" [] T.Nothing (T.SIntLit 1)
      defY = Parser.Equation "y" [] T.Nothing (T.SIntLit 2)
      adjacent = [sigX, defX, defY]
      separated = [sigX, defY, defX]
      expectsX result = case result of
        T.Left msg -> H.unpack msg == "expected a definition of x"
        T.Right _ -> False
      succeeds result = case result of
        T.Right _ -> True
        T.Left _ -> False
  check "legacy Parser entry points still require adjacent signatures"
    (expectsX (Parser.groupValues separated) && expectsX (Parser.groupValuesWith False separated)
      && expectsX (Parser.instanceMethods False separated) && succeeds (Parser.groupValues adjacent)
      && succeeds (Parser.groupValuesWith False adjacent) && succeeds (Parser.instanceMethods False adjacent))
  check "explicit separated signature grouping still accepts intervening definitions"
    (succeeds (Parser.groupValuesWith True separated) && succeeds (Parser.instanceMethods True separated))
  let orderedNames = map (\i -> "n" ++ show i) [1 .. (16384 :: Int)]
      rows = map (\name -> Parser.Equation (H.literal name) [] T.Nothing (T.SIntLit 0)) orderedNames
  check "long signed collector preserves equation order"
    (case Parser.collectMlfValues Map.empty rows of
       T.Right entries -> map (\(name, _, _) -> H.unpack name) entries == orderedNames
       T.Left _ -> False)
  forM_
    [ ("SharedHaskellV1", T.SharedHaskellV1, "M.hs", sharedModHeader)
    , ("MlfHaskellV1", T.MlfHaskellV1, "M.emlf", mlfModHeader)
    ]
    $ \(profileName, syntax, modFile, modHeader) -> do
      case Parser.parseModuleWithProfile syntax (H.literal modFile) (H.literal (modHeader ++ "class Empty a\ninstance Empty Int\n")) of
        T.Right (T.SourceModule _ _ _ _ _ [T.SClassDecl cls _ [] []] [T.SInstanceDecl [] [] inst _ []] _ _ _ _) ->
          check (profileName ++ " parses where-less class and instance") (H.unpack cls == "Empty" && H.unpack inst == "Empty")
        _ -> fail (profileName ++ " failed to parse where-less class and instance")
      let letImplicit = "let a = do let { x = 42 }; ioReturn x in a"
          letExplicit = "let { a = do { let { x = 42 }; ioReturn x } } in a"
      case Layout.layoutTokensWithProfile syntax False (H.literal modFile) (H.literal letImplicit) of
        T.Right (Lexer.Scanned toks _) ->
          check (profileName ++ " two virtual } before in") (virtualClosesBeforeLast "in" toks == 2)
        T.Left err -> fail (profileName ++ " layout let-semi-in failed: " ++ H.unpack err)
      case (Parser.parseExprWithProfile syntax (H.literal modFile) (H.literal letImplicit), Parser.parseExprWithProfile syntax (H.literal modFile) (H.literal letExplicit)) of
        (T.Right a, T.Right b) -> check (profileName ++ " let-semi-in AST equivalence") (Equality.eqSExpr (normExpr a) (normExpr b))
        (T.Left e, _) -> fail (profileName ++ " let-semi-in implicit parse failed: " ++ H.unpack e)
        (_, T.Left e) -> fail (profileName ++ " let-semi-in explicit parse failed: " ++ H.unpack e)
      let whereImplicit = modHeader ++ "f n = do\n  let { k = 2 }; [y + k]\n  where\n    y = n\n"
          whereExplicit = modHeader ++ "f n = do { let { k = 2 }; [y + k] } where { y = n }\n"
      case Layout.layoutTokensWithProfile syntax True (H.literal modFile) (H.literal whereImplicit) of
        T.Right (Lexer.Scanned toks _) ->
          check (profileName ++ " one virtual } before where") (virtualClosesBeforeLast "where" toks == 1)
        T.Left err -> fail (profileName ++ " layout where-semi failed: " ++ H.unpack err)
      case (Parser.parseModuleWithProfile syntax (H.literal modFile) (H.literal whereImplicit), Parser.parseModuleWithProfile syntax (H.literal modFile) (H.literal whereExplicit)) of
        (T.Right a, T.Right b) ->
          check
            (profileName ++ " where-semi module AST equivalence")
            (Equality.eqSourceModuleWith (\x y -> Equality.eqSExpr (normExpr x) (normExpr y)) a b)
        (T.Left e, _) -> fail (profileName ++ " where-semi implicit parse failed: " ++ H.unpack e)
        (_, T.Left e) -> fail (profileName ++ " where-semi explicit parse failed: " ++ H.unpack e)
  -- P1-1: chained lambda / let / if preserve per-layer annotation and post-annotation infix tails.
  sameParsed "chained lambda second annotation binds inner lambda"
    "\\x -> \\y -> y :: Int :: Int -> Int"
    "\\x -> ((\\y -> (y :: Int)) :: Int -> Int)"
  sameParsed "chained lambda post-annotation infix binds inside outer body"
    "\\x -> \\y -> y :: Int + 1"
    "\\x -> (\\y -> (y :: Int)) + 1"
  sameParsed "chained let second annotation binds inner let"
    "let a = 1 in let b = 2 in b :: Int :: Int"
    "let a = 1 in ((let b = 2 in (b :: Int)) :: Int)"
  sameParsed "chained let post-annotation infix binds inside outer body"
    "let a = 1 in let b = 2 in b :: Int + 1"
    "let a = 1 in (let b = 2 in (b :: Int)) + 1"
  sameParsed "chained if second annotation binds inner if"
    "if a then 1 else if b then 2 else 3 :: Int :: Int"
    "if a then 1 else ((if b then 2 else (3 :: Int)) :: Int)"
  sameParsed "chained if post-annotation infix binds inside outer else"
    "if a then 1 else if b then 2 else 3 :: Int + 1"
    "if a then 1 else (if b then 2 else (3 :: Int)) + 1"
  -- P1-2: first-error parity on reserved type variable and EOF context.
  case Parser.parseAnnotation "a -> exists" of
    T.Left err -> check ("parseAnnotation exists error: " ++ H.unpack err) (H.unpack err == "<type>:1:6: unexpected exists; expected False")
    T.Right _ -> fail "parseAnnotation \"a -> exists\" unexpectedly succeeded"
  case Parsec.pRun Parser.context (stateFor T.MlfHaskellV1 []) of
    Parsec.PFailure msg _ False -> check ("context EOF error: " ++ H.unpack msg) (H.unpack msg == "unexpected end of input; expected False")
    _ -> fail "context EOF did not preserve expected False diagnostic"
  -- P1-3: bare mlfQualifier preserves consumed=True after consuming M before non-adjacent x.
  let qualToks = [Lexer.Token "M" 1 1 1 2, Lexer.Token "x" 1 3 1 4]
      qualState = Parsec.initialParseState "Qual.emlf" qualToks (Lexer.Token "<end>" 1 5 1 5) T.MlfHaskellV1 "Qual" "pkg"
  case Parsec.pRun (Parsec.pChoice Parser.mlfQualifier (Parsec.pPure "fallback")) qualState of
    Parsec.PFailure msg _ True -> check ("mlfQualifier consumed error: " ++ H.unpack msg) (H.unpack msg == "expected an adjacent qualifier dot")
    _ -> fail "bare mlfQualifier lost consumed=True commit on non-adjacent token"
  -- P1-4: public collectionItems preserves ParseState owner updates across subsequent elements and final state.
  let elemParser =
        Parsec.pChoice
          (Parsec.pThen (Parsec.pSetSourceModule "NewMod") (Parsec.pToken "x"))
          (Parsec.pBind Parsec.pState (\(Parsec.ParseState _ _ _ _ _ owner _ _) -> Parsec.pThen (Parsec.pToken "y") (Parsec.pPure owner)))
      colState = stateFor T.SharedHaskellV1 ["x", ",", "y", ")"]
  case Parsec.pRun (Parser.collectionItems ")" elemParser) colState of
    Parsec.PSuccess [a, b] (Parsec.ParseState _ _ _ _ _ owner _ _) True ->
      check "collectionItems preserves owner state across elements" (H.unpack a == "x" && H.unpack b == "NewMod" && H.unpack owner == "NewMod")
    _ -> fail "collectionItems lost ParseState owner update across elements"
  -- P1-5: combinator and adapter laziness parity.
  let bottomEofState = Parsec.initialParseState "Lazy.hs" [] (error "lazy EOF") T.SharedHaskellV1 "Lazy" "pkg"
  case Parsec.pRun (Parsec.pChoices [Parsec.pFail "a", Parsec.pFail "b", Parsec.pPure ()]) bottomEofState of
    Parsec.PSuccess () _ False -> pure ()
    _ -> fail "pChoices forced EOF before trying succeeding alternative"
  let chainState = stateFor T.SharedHaskellV1 ["a", "+", "b", "+", "b"]
      chainItem = Parsec.pChoice (Parsec.pMap (const (1 :: Int)) (Parsec.pToken "a")) (Parsec.pMap (const (error "forced mid")) (Parsec.pToken "b"))
      chainOp = Parsec.pMap (const (\x _ -> x)) (Parsec.pToken "+")
  case Parsec.pRun (Parsec.pChainr chainItem chainOp) chainState of
    Parsec.PSuccess v _ True -> check "pChainr stays lazy in ignored right operand" (v == 1)
    _ -> fail "pChainr failed or forced ignored right operand"
  let partialEnvState =
        Parsec.ParseState (error "file") [Lexer.Token "x" 1 1 1 2] (error "eof") T.SharedHaskellV1 (error "allow") (error "owner") (error "pkg") []
  case Parsec.pRun Parser.lowerIdentifier partialEnvState of
    Parsec.PSuccess name _ True -> check "lowerIdentifier keeps unused ParseState fields lazy" (H.unpack name == "x")
    _ -> fail "lowerIdentifier forced unused ParseState fields"
  let lazyEnv = Parsec.ParseEnv "Lazy.hs" (error "lazy EOF") T.SharedHaskellV1 True "Lazy" "pkg"
  case Parsec.cSpanStartingAt [] (\_ ts ps -> Parsec.COk () ts ps False) lazyEnv [] [] of
    Parsec.COk (_, ()) [] [] False -> pure ()
    _ -> fail "cSpanStartingAt forced EOF on empty span"
  -- P2-1: deeply nested parenthesized type avoids quadratic lookahead.
  let nestedType = concat (replicate 200 "(") ++ "a" ++ concat (replicate 200 ")")
  case Parser.parseAnnotation (H.literal nestedType) of
    T.Right _ -> pure ()
    T.Left err -> fail ("nested parenthesized type failed: " ++ H.unpack err)
  -- R2 P1-1: parenthesized pattern first-error parity on comma.
  case Parser.parseExpr "P.emlf" "\\(,x) -> x" of
    T.Left err -> check ("paren pattern error: " ++ H.unpack err) (H.unpack err == "P.emlf:1:3: unexpected ,; expected (")
    T.Right _ -> fail "paren pattern \\(,x) -> x unexpectedly succeeded"
  -- R2 P1-2: patternArguments stops without forcing tail on non-pattern punctuation delimiters.
  forM_ [T.SharedHaskellV1, T.MlfHaskellV1, T.MetadataSyntax] $ \syntax ->
    forM_ [",", "]", "}", ";", "|"] $ \tok -> do
      let stopState =
            Parsec.initialParseState
              "Manual"
              (Lexer.Token tok 3 1 (error "end line") (error "end column") : error "suffix")
              (error "EOF")
              syntax
              "Manual"
              "pkg"
      case Parsec.pRun Parser.patternArguments stopState of
        Parsec.PSuccess [] _ False -> pure ()
        _ -> fail ("patternArguments forced suffix at " ++ H.unpack tok)
  -- R2 P1-3: top-level entrypoints keep unused filename and package name lazy.
  case Parser.parseExpr (error "file") "1" of
    T.Right (T.SIntLit 1) -> pure ()
    _ -> fail "parseExpr forced unused filename on integer literal"
  case Parser.parseModuleInPackage (error "pkg") "M.emlf" "module M where {}" of
    T.Right (T.SourceModule _ (T.Just name) _ _ _ _ _ _ _ _ _) -> check "parseModuleInPackage lazy pkg" (H.unpack name == "M")
    _ -> fail "parseModuleInPackage forced unused package name on empty module"
  -- R2 P2-2: chained duplicate-parameter lambdas stay O(1)-stack and keep exact error position.
  case Parser.parseExpr "Dup.emlf" "\\x x -> \\y -> y :: Int + 1" of
    T.Left err -> check ("outer dup lambda error: " ++ H.unpack err) (H.unpack err == "Dup.emlf:1:27: duplicate pattern variable")
    T.Right _ -> fail "outer dup lambda unexpectedly succeeded"
  let deepDupLam = concat (replicate 500 "\\x x -> ") ++ "1"
  case Parser.parseExpr "Dup.emlf" (H.literal deepDupLam) of
    T.Left err -> check ("deep dup lambda error: " ++ H.unpack err) (H.unpack err == "Dup.emlf:1:4002: duplicate pattern variable")
    T.Right _ -> fail "deep dup lambda unexpectedly succeeded"
  -- R2 P2-3: pMany keeps custom callback consumed flag lazy when caller ignores it.
  let lazyUsedParser =
        Parsec.Parser
          ( \st@(Parsec.ParseState f ts eof syn allow owner pkg _) ->
              case ts of
                _ : rest -> Parsec.PSuccess (1 :: Int) (Parsec.ParseState f rest eof syn allow owner pkg ts) (error "used")
                [] -> Parsec.PFailure "done" st False
          )
  case Parsec.pRun (Parsec.pMany lazyUsedParser) (stateFor T.SharedHaskellV1 ["a"]) of
    Parsec.PSuccess [1] _ _ -> pure ()
    _ -> fail "pMany forced lazy consumed flag on success"
  -- #584 M2-B: backtick infix span laziness and profile isolation for optional where / backticks.
  let btToks =
        [ Lexer.Token "`" 3 5 3 6,
          Lexer.Token "op" 3 6 3 8,
          Lexer.Token "`" 3 8 3 9,
          Lexer.Token "x" (error "tail line") (error "tail col") (error "tail endL") (error "tail endC")
        ]
      btState = Parsec.initialParseState "Backtick.emlf" btToks (error "lazy EOF") T.MlfHaskellV1 "Backtick" "pkg"
  case Parsec.pRun Parser.mlfInfixItem btState of
    Parsec.PSuccess (T.SInfixItem name False (T.Just (T.SourceSpan _ _ _ 3 5 3 9))) _ True ->
      check "backtick infix item keeps trailing token coordinates lazy" (H.unpack name == "op")
    _ -> fail "backtick infix item failed or forced trailing token coordinates"
  let sharedBtState = Parsec.initialParseState "Shared.hs" [Lexer.Token "a" 1 1 1 2, Lexer.Token "`" 1 3 1 4, Lexer.Token "op" 1 4 1 6, Lexer.Token "`" 1 6 1 7, Lexer.Token "b" 1 8 1 9] (Lexer.Token "<end>" 1 9 1 9) T.SharedHaskellV1 "Shared" "pkg"
  case Parsec.pRun Parser.expr sharedBtState of
    Parsec.PSuccess _ (Parsec.ParseState _ (Lexer.Token next _ _ _ _ : _) _ _ _ _ _ _) True ->
      check "SharedHaskellV1 expr stops before backtick token" (H.unpack next == "`")
    _ -> fail "SharedHaskellV1 expr unexpectedly consumed backtick token"
  let hasSubstr needle hay = any (\i -> take (length needle) (drop i hay) == needle) [0 .. length hay]
  -- #584 M2-B R2 P1-3: linear-time deep parenthesized patterns, multi-arg funlhs, and unclosed parens.
  let deepTupleSrc =
        "-- mlf:syntax mlf-haskell-v1\nmodule DeepTuple where\nmain = let { "
          ++ replicate 120 '('
          ++ "a, b"
          ++ replicate 120 ')'
          ++ " = (1, 2) } in a + b\n"
  case Parser.parseModuleWithProfile T.MlfHaskellV1 "DeepTuple.emlf" (H.literal deepTupleSrc) of
    T.Right _ -> pure ()
    T.Left err -> fail ("deep nested tuple pattern failed: " ++ H.unpack err)
  let deepFunArgs = [1 .. (60 :: Int)]
      deepFunLhs =
        foldl (\acc i -> "(" ++ acc ++ " a" ++ show i ++ ")") "(x `f` y)" deepFunArgs ++ " z = x\n"
      deepFunSrc = "-- mlf:syntax mlf-haskell-v1\nmodule DeepFun where\n" ++ deepFunLhs
      expectedDeepNames = "x" : "y" : map (\i -> "a" ++ show i) deepFunArgs ++ ["z"]
      collectLams expr = case expr of
        T.SLam n T.Nothing inner -> H.unpack n : collectLams inner
        _ -> []
  case Parser.parseModuleWithProfile T.MlfHaskellV1 "DeepFun.emlf" (H.literal deepFunSrc) of
    T.Right (T.SourceModule _ _ _ _ _ _ _ [(fnName, T.Nothing, fnBody)] _ _ _) ->
      check "deep parenthesized multi-arg funlhs preserves all 63 args in order"
        (H.unpack fnName == "f" && collectLams fnBody == expectedDeepNames)
    T.Right _ -> fail "deep parenthesized multi-arg funlhs produced unexpected module shape"
    T.Left err -> fail ("deep parenthesized multi-arg funlhs failed: " ++ H.unpack err)
  let deepUnclosedSrc = "-- mlf:syntax mlf-haskell-v1\nmodule DeepUnclosed where\n" ++ replicate 120 '(' ++ "a, b\n"
  case Parser.parseModuleWithProfile T.MlfHaskellV1 "DeepUnclosed.emlf" (H.literal deepUnclosedSrc) of
    T.Left _ -> pure ()
    T.Right _ -> fail "deep unclosed parens unexpectedly succeeded"
  let deepZeroArgSrc =
        "-- mlf:syntax mlf-haskell-v1\nmodule DeepZeroArg where\n"
          ++ replicate 120 '('
          ++ "a `op` b"
          ++ replicate 120 ')'
          ++ " c = a\n"
  case Parser.parseModuleWithProfile T.MlfHaskellV1 "DeepZeroArg.emlf" (H.literal deepZeroArgSrc) of
    T.Left _ -> pure ()
    T.Right _ -> fail "deep zero-arg nested parenthesized funlhs unexpectedly succeeded"
  -- #584 M2-B R2/R3 P1-4 + P2-2: committed backtick errors preserve used=True, remaining token, column, and exact message.
  let expectBacktickErr src expectedTok expectedCol expectedMsg =
        case Layout.layoutTokensWithProfile T.MlfHaskellV1 False "P14.emlf" (H.literal src) of
          T.Left err -> fail ("P1-4 layout failed for " ++ src ++ ": " ++ H.unpack err)
          T.Right (Lexer.Scanned toks finish) ->
            let st = Parsec.initialParseState "P14.emlf" toks finish T.MlfHaskellV1 "P14" "pkg"
             in case Parsec.pRun Parser.expr st of
                  Parsec.PFailure msg end used -> do
                    let tok = Parsec.stateToken end
                        tokTxt = H.unpack (Lexer.tokenText tok)
                        tokCol = Lexer.tokenColumn tok
                    check
                      ("P1-4 " ++ src ++ ": got msg=" ++ show (H.unpack msg) ++ " used=" ++ show used ++ " tok=" ++ show tokTxt ++ " col=" ++ show tokCol)
                      (used && tokTxt == expectedTok && tokCol == expectedCol && H.unpack msg == expectedMsg)
                  Parsec.PSuccess _ _ _ -> fail ("P1-4 unexpectedly succeeded: " ++ src)
  expectBacktickErr "a `op b" "b" 7 "unexpected b; expected `"
  expectBacktickErr "a `op" "" 6 "unexpected end of input; expected `"
  expectBacktickErr "a `M.+` b" "+" 6 "unexpected +; expected False"
  expectBacktickErr "a `M.` b" "`" 6 "unexpected `; expected False"
  expectBacktickErr "a `data` b" "data" 4 "unexpected reserved word data"
  expectBacktickErr "a `M.data` b" "data" 6 "unexpected reserved word data"
  expectBacktickErr "(a `op b)" "b" 8 "unexpected b; expected `"
  expectBacktickErr "(`op b)" "b" 6 "unexpected b; expected `"
  expectBacktickErr "(`M.+` b)" "+" 5 "unexpected +; expected False"
  expectBacktickErr "(`op`)" ")" 6 "unexpected ); expected False"
  -- #584 M2-B R2 P2-1: iterative resolveFixityPattern handles 2500-deep right-associative backtick and mixed ':' chains under 2 MiB stack.
  let ctorEntity = Modules.Entity "M" "R" (Modules.Constructor "Tree")
      patEnv = Modules.interface [ctorEntity]
      patFixities = Map.fromList Modules.compareEntity [(ctorEntity, T.InfixRight 6)]
      deepRightChain =
        T.SInfixPatternChain
          (T.SDefaultPattern (T.Just "x0"))
          [("R", T.SDefaultPattern (T.Just (H.literal ("x" ++ show i)))) | i <- [1 .. (2500 :: Int)]]
      rightSpineDepth pat =
        let go acc cur = case cur of
              T.SNestedPattern _ [_, r] -> let next = acc + (1 :: Int) in seq next (go next r)
              T.SConstructorPattern _ [_, _] -> acc + (1 :: Int)
              _ -> acc
         in go 0 pat
  case Modules.resolveFixityPattern patEnv patFixities deepRightChain of
    T.Right resolved ->
      check "deep right-associative backtick pattern chain resolves iteratively" (rightSpineDepth resolved == 2500)
    T.Left err -> fail ("deep right-associative pattern chain failed: " ++ H.unpack err)
  let mixedChain =
        T.SInfixPatternChain
          (T.SDefaultPattern (T.Just "a"))
          [(":", T.SDefaultPattern (T.Just "b")), ("R", T.SDefaultPattern (T.Just "c")), (":", T.SDefaultPattern (T.Just "d"))]
  case Modules.resolveFixityPattern patEnv patFixities mixedChain of
    T.Right (T.SNestedPattern c1 [T.SDefaultPattern (T.Just _), T.SNestedPattern c2 [T.SConstructorPattern r [T.Just _, T.Just _], T.SDefaultPattern (T.Just _)]]) ->
      check "mixed ':' (infixr 5) and 'R' (infixr 6) pattern chain respects precedence"
        (H.unpack c1 == ":" && H.unpack c2 == ":" && H.unpack r == "R")
    T.Right _ -> fail "mixed ':' and 'R' pattern chain produced unexpected tree"
    T.Left err -> fail ("mixed ':' and 'R' pattern chain failed: " ++ H.unpack err)
  -- #584 M2-B R2 P2-5: canStartInfixItem backward-compatible 1-arg signature still works.
  check "canStartInfixItem preserves 1-arg SharedHaskellV1 signature"
    (Parser.canStartInfixItem [Lexer.Token "+" 1 1 1 2] && not (Parser.canStartInfixItem [Lexer.Token "`" 1 1 1 2]))
  -- #584 B3: implicit outermost forall quantification for mlf-haskell-v1 value signatures.
  let peelForalls ty = case ty of
        T.SForall T.Flexible n T.SBottom rest ->
          case peelForalls rest of
            (ns, body) -> (H.unpack n : ns, body)
        _ -> ([], ty)
      -- Verify production module resolution (Modules.resolveSourceRoot) for implicit forall order,
      -- shadowing, resolved synonym bounds, instance-head scoping (incl. Drop vs Id), and $dm isolation.
      resolveMlfMod src =
        case Parser.parseModuleWithProfile T.MlfHaskellV1 "ResolvedCheck.emlf" (H.literal ("-- mlf:syntax mlf-haskell-v1\nmodule ResolvedCheck where\n" ++ src)) of
          T.Left err -> T.Left err
          T.Right parsed ->
            case Modules.resolveSourceRoot T.NoImplicitPrelude [parsed] of
              T.Left err -> T.Left err
              T.Right crate -> T.Right (crate, Modules.resolvedContents (last (Modules.resolvedCrateModules crate)))
      findResolvedVal crate renamed target =
        case Modules.bindingSpelling (Modules.resolvedCrateBindings crate) (Modules.Entity "ResolvedCheck" (H.literal target) Modules.Value) of
          T.Left _ -> Nothing
          T.Right canonical ->
            let go [] = Nothing
                go ((n, ann, body) : rest) =
                  if H.unpack n == H.unpack canonical then Just (ann, body) else go rest
             in go (Modules.renamedValues renamed)
      expectResolvedBinders label target src wantVars =
        case resolveMlfMod src of
          T.Right (crate, renamed) ->
            case findResolvedVal crate renamed target of
              Just (T.Just (T.SAnnotation [] ty), _) ->
                let (gotVars, _) = peelForalls ty
                 in check (label ++ ": got " ++ show gotVars ++ ", expected " ++ show wantVars) (gotVars == wantVars)
              _ -> fail (label ++ ": target value annotation not found: " ++ target)
          T.Left err -> fail (label ++ ": resolve failed: " ++ H.unpack err)
  expectResolvedBinders "B3 resolved module unconstrained withReader order" "withReader"
    "data Reader r a = Reader r a\nwithReader :: (r' -> r) -> Reader r a -> Reader r' a\nwithReader f m = m\n"
    ["$implicit$r'", "$implicit$r", "$implicit$a"]
  expectResolvedBinders "B3 resolved module qualified unLift order" "unLift"
    "class App (f :: * -> *) where { liftA :: a -> f a }\ndata Lift (f :: * -> *) a = Lift a\nunLift :: App f => Lift f a -> f a\nunLift x = x\n"
    ["$implicit$f", "$implicit$a"]
  expectResolvedBinders "B3 resolved module higher-kinded liftReaderT order" "liftReaderT"
    "data ReaderT r (m :: * -> *) a = ReaderT a\nliftReaderT :: m a -> ReaderT r m a\nliftReaderT m = m\n"
    ["$implicit$m", "$implicit$a", "$implicit$r"]
  expectResolvedBinders "B3 resolved module higher-kinded mapReaderT order" "mapReaderT"
    "data ReaderT r (m :: * -> *) a = ReaderT a\nmapReaderT :: (m a -> n b) -> ReaderT r m a -> ReaderT r n b\nmapReaderT f m = m\n"
    ["$implicit$m", "$implicit$a", "$implicit$n", "$implicit$b", "$implicit$r"]
  expectResolvedBinders "B3 resolved module rank-2 quantifies only outer free var" "applyRank2"
    "applyRank2 :: (forall a. a -> a) -> b -> b\napplyRank2 f x = f x\n"
    ["$implicit$b"]
  case resolveMlfMod "applyShadow :: (forall a. a -> a) -> a -> a\napplyShadow f x = f x\n" of
    T.Right (crate, renamed) ->
      case findResolvedVal crate renamed "applyShadow" of
        Just
          ( T.Just
              ( T.SAnnotation []
                  ( T.SForall T.Flexible outerV T.SBottom
                      ( T.SArrow
                          (T.SForall T.Flexible innerV T.SBottom (T.SArrow (T.STVar innerA1) (T.STVar innerA2)))
                          (T.SArrow (T.STVar outerA1) (T.STVar outerA2))
                      )
                  )
              ),
            _
          ) ->
            check "B3 resolved module rank-2 shadowing renames only outer implicit var without capturing inner forall"
              ( H.unpack outerV == "$implicit$a"
                  && H.unpack innerV == "a"
                  && H.unpack innerA1 == "a"
                  && H.unpack innerA2 == "a"
                  && H.unpack outerA1 == "$implicit$a"
                  && H.unpack outerA2 == "$implicit$a"
              )
        _ -> fail "B3 resolved module rank-2 shadowing produced unexpected AST shape"
    T.Left err -> fail ("B3 resolved module rank-2 shadowing failed: " ++ H.unpack err)
  case resolveMlfMod "f :: (forall (a >= a). a -> a) -> a\nf g = g\n" of
    T.Right (crate, renamed) ->
      case findResolvedVal crate renamed "f" of
        Just
          ( T.Just
              ( T.SAnnotation []
                  ( T.SForall T.Flexible outerV T.SBottom
                      ( T.SArrow
                          (T.SForall T.Flexible innerV (T.STVar lowerA) (T.SArrow (T.STVar bodyA1) (T.STVar bodyA2)))
                          (T.STVar resA)
                      )
                  )
              ),
            _
          ) ->
            check "B3 resolved module inner bounded forall renames outer lower bound without capturing inner body"
              ( H.unpack outerV == "$implicit$a"
                  && H.unpack innerV == "a"
                  && H.unpack lowerA == "$implicit$a"
                  && H.unpack bodyA1 == "a"
                  && H.unpack bodyA2 == "a"
                  && H.unpack resA == "$implicit$a"
              )
        _ -> fail "B3 resolved module inner bounded forall produced unexpected AST shape"
    T.Left err -> fail ("B3 resolved module inner bounded forall failed: " ++ H.unpack err)
  -- Production module resolution: instance head Drop a drops a (quantifies local ident),
  -- whereas Id a keeps a in scope; class default $dm hides implicit method vars & synonym foralls
  -- while leaving R.Class method signature untouched.
  let stripWrap e = case e of
        T.SSourceDefinition b -> stripWrap b
        T.SCallSite _ _ b -> stripWrap b
        _ -> e
      findLocalSigInExpr expr = case stripWrap expr of
        T.SLam _ _ b -> findLocalSigInExpr b
        T.SEquations [(_, b)] -> findLocalSigInExpr b
        T.SCase _ [T.SAlternative _ b] -> findLocalSigInExpr b
        T.SLet _ (T.SSignature _ (T.SAnnotation [] ty)) _ -> Just ty
        T.SLet _ _ b -> findLocalSigInExpr b
        _ -> Nothing
  case resolveMlfMod
    "data Tag = Tag\ntype Drop t = Tag\ntype Id t = t\ndata Box t = Box t\nclass C p where { getValue :: p -> Tag }\ninstance C (Box (Drop a)) where { getValue (Box n) = let { ident :: a -> a; ident z = z } in n }\nclass D p where { keepValue :: p -> Tag }\ninstance D (Box (Id a)) where { keepValue (Box n) = let { hold :: a; hold = n } in Tag }\n" of
    T.Right (_, renamed) ->
      case Modules.renamedInstances renamed of
        [T.SInstanceDecl _ _ _ _ [(_, dropBody)], T.SInstanceDecl _ _ _ _ [(_, idBody)]] ->
          case (findLocalSigInExpr dropBody, findLocalSigInExpr idBody) of
            (Just dropLocalTy, Just idLocalTy) ->
              check "B3 resolved instance head Drop a quantifies local a while Id a keeps a in scope"
                (fst (peelForalls dropLocalTy) == ["$implicit$a"] && fst (peelForalls idLocalTy) == [])
            _ -> fail "B3 resolved instance Drop/Id local signatures not found"
        _ -> fail "B3 resolved instance Drop/Id produced unexpected instance list"
    T.Left err -> fail ("B3 resolved instance Drop/Id failed: " ++ H.unpack err)
  case resolveMlfMod
    "type Alias p = forall a. p -> a -> a\nclass C p where\n  pickSyn :: Alias p\n  pickSyn x y = y\n  pickImp :: p -> a -> a\n  pickImp x y = y\n" of
    T.Right (crate, renamed) ->
      let clsMethods = case Modules.renamedClasses renamed of
            [T.SClassDecl _ _ _ ms] -> ms
            _ -> []
       in case (findResolvedVal crate renamed "$dm$C$pickSyn", findResolvedVal crate renamed "$dm$C$pickImp", clsMethods) of
            (Just (T.Just (T.SAnnotation [] dmSynTy), _), Just (T.Just (T.SAnnotation [] dmImpTy), _), [(_, clsSynTy), (_, clsImpTy)]) ->
              check "B3 resolved $dm hides synonym & deduplicated implicit method vars while keeping R.Class untouched"
                ( fst (peelForalls dmSynTy) == ["p", "$implicit$syn$a"]
                    && fst (peelForalls dmImpTy) == ["p", "$implicit$a"]
                    && fst (peelForalls clsSynTy) == ["a"]
                    && fst (peelForalls clsImpTy) == []
                )
            _ -> fail "B3 resolved $dm vs R.Class annotations not found"
    T.Left err -> fail ("B3 resolved $dm check failed: " ++ H.unpack err)
  -- Inspect the actual class and its separately generated $dm, including
  -- shapes rejected later by class ambiguity or dictionary field checks.
  let resolvePick sig rhs use =
        case resolveMlfMod
          ("import MLF.Primitive\nclass C p where { pick :: " ++ sig ++ "; pick x y = " ++ rhs ++ " }\n" ++ use) of
          T.Right (crate, renamed) ->
            case (Modules.renamedClasses renamed, findResolvedVal crate renamed "$dm$C$pick") of
              ([T.SClassDecl _ [(param, T.Star)] _ [(_, classTy)]], Just (T.Just (T.SAnnotation [] dmTy), body))
                | H.unpack param == "p" -> pure (classTy, dmTy, body)
              _ -> fail "B3 missing C.pick or $dm$C$pick"
          T.Left err -> fail ("B3 class default resolution failed: " ++ H.unpack err)
      higher = T.SBottomKind (T.KArrow T.Star T.Star)
      pickType a = T.SArrow (T.STVar "p") (T.SArrow (T.STVar a) (T.STVar "p"))
      pickRhs = "let { k :: a -> b -> b; k _ v = v } in k y x"
      hidden v = "$implicit$" `isPrefixOf` H.unpack v
      scopedK body = case findLocalSigInExpr body of
        Just localTy -> fst (peelForalls localTy) == ["$implicit$b"]
        Nothing -> False
  forM_ ["a", "z"] $ \outer -> do
    (classTy, dmTy, body) <- resolvePick
      ("forall (" ++ outer ++ " :: * -> *). forall a. p -> a -> p") pickRhs
      "instance C Int where {}\nresult = pick (42 :: Int) True\n"
    check ("B3 R.Class retains both source binders for " ++ outer)
      (Equality.eqSType classTy (T.SForall T.Flexible (H.literal outer) higher (T.SForall T.Flexible "a" T.SBottom (pickType "a"))))
    case dmTy of
      T.SForall T.Flexible p T.SBottom (T.SForall T.Flexible old kind (T.SForall T.Flexible a T.SBottom (T.SQualified [T.SPredicate _ [T.STVar arg]] result))) ->
        check ("B3 $dm keeps the last visible a and quantifies only b in k for " ++ outer)
          ( H.unpack p == "p" && H.unpack arg == "p" && H.unpack a == "a"
              && (if outer == "a" then hidden old else H.unpack old == "z")
              && Equality.eqSType kind higher && Equality.eqSType result (pickType "a") && scopedK body
          )
      _ -> fail "B3 unexpected shadowed $dm type"
  (_, shadowClass, _) <- resolvePick "forall p. p -> p -> p" "x" ""
  case peelForalls shadowClass of
    ([old, "p"], T.SQualified [T.SPredicate _ [T.STVar arg]] result) ->
      check "B3 $dm class predicate retains the hidden class parameter, not the method p"
        ("$implicit$" `isPrefixOf` old && H.unpack arg == old && Equality.eqSType result (pickType "p"))
    _ -> fail "B3 unexpected shadowed class parameter"
  (_, boundedDm, boundedBody) <- resolvePick
    "forall (a :: * -> *). forall (b >= Int). forall a. forall (a >= a). p -> a -> p"
    "let { k :: a b -> b -> b; k _ v = v } in k y x" ""
  case boundedDm of
    T.SForall _ _ _ (T.SForall _ visible kind (T.SForall _ _ (T.SCon _ []) tailTy))
      | T.SForall _ first T.SBottom (T.SForall _ second (T.STVar lower) (T.SQualified _ result)) <- tailTy ->
          check "B3 $dm protects the visible higher-kinded a across a bound and renames each suffix interval"
            ( H.unpack visible == "a" && Equality.eqSType kind higher && scopedK boundedBody
                && hidden first && hidden second && H.unpack first /= H.unpack second
                && H.unpack lower == H.unpack first && Equality.eqSType result (pickType second)
            )
    _ -> fail "B3 unexpected bounded $dm type"
  (_, suffixDm, suffixBody) <- resolvePick
    "forall (b >= Int). forall (b >= b). p -> b -> p"
    "let { k :: b -> b; k v = v } in k x" ""
  case suffixDm of
    T.SForall _ _ _ (T.SForall _ old _ (T.SForall _ b (T.STVar lower) (T.SQualified _ result))) ->
      check "B3 $dm separates duplicate bounded names without extending the RHS scope"
        ( hidden old && H.unpack lower == H.unpack old && H.unpack b == "b"
            && Equality.eqSType result (pickType "b") && scopedK suffixBody
        )
    _ -> fail "B3 unexpected duplicate bounded $dm type"
  -- A qualified SAnn supplies only the visible prefix to nested signatures.
  let annScope vars ty = map H.unpack (Set.toList (Parser.qualifiedAnnBoundVars (Set.singleton "t") (T.SAnnotation vars ty)))
      annBody = T.SArrow (T.STVar "a") (T.STVar "a")
      annPred = T.SPredicate "C" [T.STVar "a"]
      qualifiedBody = T.SQualified [annPred] annBody
      forallA = T.SForall T.Flexible "a" T.SBottom
  check "B3 qualified expression keeps enclosing and directly bound variables"
    ( annScope [] (forallA qualifiedBody) == ["a", "t"]
        && annScope [] (T.SForall T.Flexible "a" (T.SBottomKind T.Star) qualifiedBody) == ["a", "t"]
        && annScope [] (forallA (T.SForall T.Flexible "b" (T.STVar "a") qualifiedBody)) == ["a", "t"]
        && annScope [] (forallA (T.SForall T.Flexible "$implicit$syn$b" T.SBottom qualifiedBody)) == ["a", "t"]
    )
  check "B3 plain, empty-context, nested-context and existential expressions preserve the incoming scope"
    ( annScope [] (forallA annBody) == ["t"]
        && annScope [] (forallA (T.SQualified [] annBody)) == ["t"]
        && annScope [] (forallA (T.SArrow (T.STVar "t") qualifiedBody)) == ["t"]
        && annScope ["e"] (forallA qualifiedBody) == ["t"]
    )
  let annValue name ty =
        name ++ " = ((\\x -> let { y :: a; y = x } in method y) :: " ++ ty ++ ")\n"
  case resolveMlfMod
    ( "data Tag = Tag\nclass C a where { method :: a -> Tag }\ntype Id t = t\ntype MyQual t = t\n"
        ++ annValue "direct" "forall a. C a => a -> Tag"
        ++ annValue "viaBot" "forall (a >= Id bot). C a => a -> Tag"
        ++ annValue "plain" "forall a. a -> Tag"
        ++ annValue "viaAlias" "MyQual (forall a. C a => a -> Tag)"
    ) of
    T.Right (crate, renamed) ->
      let expectAnn name expected =
            case findResolvedVal crate renamed name of
              Just (_, value)
                | T.SAnn body (T.SAnnotation [] (T.SForall T.Flexible v T.SBottom core)) <- stripWrap value
                , Just localTy <- findLocalSigInExpr body
                , (ns, T.STVar leaf) <- peelForalls localTy ->
                    let hasContext = case core of
                          T.SQualified (_ : _) _ -> True
                          _ -> False
                        actual = (H.unpack v, hasContext, ns, H.unpack leaf)
                     in check ("B3 resolved expression scope for " ++ name ++ ": " ++ show actual) (actual == expected)
              _ -> fail ("B3 missing expression annotation or nested signature: " ++ name)
       in do
            expectAnn "direct" ("a", True, [], "a")
            expectAnn "viaBot" ("a", True, [], "a")
            expectAnn "plain" ("a", False, ["$implicit$a"], "$implicit$a")
            expectAnn "viaAlias" ("$implicit$syn$a", True, ["$implicit$a"], "$implicit$a")
    T.Left err -> fail ("B3 expression annotation resolution failed: " ++ H.unpack err)
  case resolveMlfMod "bad = (missingValue :: MissingType)\n" of
    T.Left err -> check "B3 MLF expression error precedes its annotation error" (hasSubstr "name is not in scope: missingValue" (H.unpack err))
    T.Right _ -> fail "B3 unexpectedly resolved missing expression and type"
  let badInstance clause rhs =
        "class C p where { pick :: p -> p }\ninstance " ++ clause ++ " where { pick x = " ++ rhs ++ " }\n"
  forM_
    [ ("local RHS before signature", "bad = let { k :: MissingType; k = missingValue } in k\n", "missingValue"),
      ("method before head", badInstance "C MissingType" "missingValue", "missingValue"),
      ("context before head", badInstance "MissingContext a => C (MissingType a)" "x", "MissingContext"),
      ("head after valid method", badInstance "C MissingType" "x", "MissingType")
    ] $ \(label, src, missing) ->
      case resolveMlfMod src of
        T.Left err -> check ("B3 MLF " ++ label ++ " / " ++ H.unpack err)
          (hasSubstr ("name is not in scope: " ++ missing) (H.unpack err))
        T.Right _ -> fail ("B3 unexpectedly resolved " ++ label)
  -- Standalone path (Parser.parseProgram / standaloneProgramWith) and parser boundary checks.
  case Parser.parseProgram "StandaloneB3.emlf" "-- mlf:syntax mlf-haskell-v1\nf :: a -> a\nf x = x\nf 42\n" of
    T.Right (T.SProgram _ progBody) ->
      case findLocalSigInExpr progBody of
        Just ty ->
          check "B3 standaloneProgramWith quantifies synonym-free standalone script" (fst (peelForalls ty) == ["$implicit$a"])
        Nothing -> fail "B3 standaloneProgramWith local signature not found"
    _ -> fail "B3 standaloneProgramWith did not parse standalone script"
  case resolveMlfMod "boundedOuter :: forall x (a >= x). x -> a -> x\nboundedOuter u v = let { g :: x -> a -> x; g p _ = p } in g u v\n" of
    T.Right (crate, renamed) ->
      case findResolvedVal crate renamed "boundedOuter" of
        Just (_, bBody) ->
          case findLocalSigInExpr bBody of
            Just gTy ->
              check "B3 resolved bounded outer forall stops explicitBoundVars after leading unconstrained x"
                (fst (peelForalls gTy) == ["$implicit$a"])
            Nothing -> fail "B3 resolved bounded outer forall local signature g not found"
        Nothing -> fail "B3 resolved bounded outer value not found"
    T.Left err -> fail ("B3 resolved bounded outer forall failed: " ++ H.unpack err)
  expectResolvedBinders "B3 explicit outer forall keeps source binder name and does not quantify extra free var" "badExplicit"
    "badExplicit :: forall a. a -> b\nbadExplicit x = x\n"
    ["a"]
  expectResolvedBinders "B3 monomorphic signature stays unquantified" "mono"
    "data TagA = TagA\ndata TagB = TagB\nmono :: TagA -> TagB\nmono _ = TagB\n"
    []
  case resolveMlfMod "f :: exists a. a -> b\nf x = x\n" of
    T.Right (crate, renamed) ->
      case findResolvedVal crate renamed "f" of
        Just (T.Just (T.SAnnotation [ex] (T.SArrow (T.STVar a) (T.STVar b))), _) ->
          check "B3 explicit exists stays untouched" (H.unpack ex == "a" && H.unpack a == "a" && H.unpack b == "b")
        _ -> fail "B3 explicit exists was altered"
    T.Left err -> fail ("B3 explicit exists resolve failed: " ++ H.unpack err)
  case Parser.parseExprWithProfile T.MlfHaskellV1 "AnnUntouched.emlf" "(\\x -> x) :: a -> a" of
    T.Right (T.SAnn _ (T.SAnnotation [] (T.SArrow (T.STVar a) (T.STVar b)))) ->
      check "B3 expression SAnn stays unquantified" (H.unpack a == "a" && H.unpack b == "a")
    _ -> fail "B3 expression SAnn was altered"
  case Parser.parseExprWithProfile T.MlfHaskellV1 "LamUntouched.emlf" "\\(x :: a) -> x" of
    T.Right (T.SLam _ (T.Just (T.SAnnotation [] (T.STVar a))) _) ->
      check "B3 lambda parameter annotation stays unquantified" (H.unpack a == "a")
    _ -> fail "B3 lambda parameter annotation was altered"
  case Parser.parseAnnotation "a -> b" of
    T.Right (T.SAnnotation [] (T.SArrow (T.STVar a) (T.STVar b))) ->
      check "B3 parseAnnotation stays raw unquantified" (H.unpack a == "a" && H.unpack b == "b")
    _ -> fail "B3 parseAnnotation was altered"
  case Parser.parseModuleWithProfile T.SharedHaskellV1 "SharedFree.hs" (H.literal (sharedModHeader ++ "f :: a -> a\nf x = x\n")) of
    T.Left err -> check ("B3 SharedHaskellV1 still rejects implicit forall: " ++ H.unpack err)
      (hasSubstr "shared signatures require explicit forall for every free type variable" (H.unpack err))
    T.Right _ -> fail "B3 SharedHaskellV1 unexpectedly accepted implicit forall"
  -- Outer explicit forall scopes into local let/where via production module resolution, whereas implicit forall does NOT.
  case resolveMlfMod
    "data MyBool = MyTrue | MyFalse\ndata MyInt = MyOne\ndata MyList t = MyNil | MyCons t (MyList t)\nclass EqC a where { eqC :: a -> a -> MyBool }\nexplicitOuter :: forall a. a -> a\nexplicitOuter x = let { y :: a; y = x; g :: a -> b -> a; g u _ = u; k :: EqC b => b -> a; k z = case eqC z z of { MyTrue -> x; MyFalse -> x }; go :: MyList b -> a; go MyNil = x; go (MyCons _ ys) = go ys } in g y (k MyTrue)\nimplicitOuter :: a -> MyInt\nimplicitOuter x = let { k :: a -> MyInt; k _ = MyOne } in k x\n" of
    T.Right (crate, renamed) ->
      let findSig name expr = case expr of
            T.SLet n (T.SSignature _ (T.SAnnotation [] ty)) rest ->
              if H.unpack n == name then Just ty else findSig name rest
            T.SLetRec defs rest ->
              let pick [] = findSig name rest
                  pick ((n, T.CheckRecursive (T.SAnnotation [] ty), _) : more) =
                    if H.unpack n == name then Just ty else pick more
                  pick (_ : more) = pick more
               in pick defs
            T.SSourceDefinition b -> findSig name b
            T.SCallSite _ _ b -> findSig name b
            T.SLam _ _ b -> findSig name b
            T.SEquations [(_, b)] -> findSig name b
            T.SLet _ _ b -> findSig name b
            _ -> Nothing
       in case (findResolvedVal crate renamed "explicitOuter", findResolvedVal crate renamed "implicitOuter") of
            (Just (_, expBody), Just (_, impBody)) ->
              case (findSig "y" expBody, findSig "g" expBody, findSig "k" expBody, findSig "go" expBody, findSig "k" impBody) of
                (Just yTy, Just gTy, Just qualTy, Just recTy, Just impTy) ->
                  check "B3 resolved outer explicit vs implicit forall scoping (incl. qualified & recursive local parity)"
                    ( fst (peelForalls yTy) == []
                        && fst (peelForalls gTy) == ["$implicit$b"]
                        && fst (peelForalls qualTy) == ["$implicit$b"]
                        && fst (peelForalls recTy) == ["$implicit$b"]
                        && fst (peelForalls impTy) == ["$implicit$a"]
                    )
                _ -> fail "B3 resolved scoping check did not find expected local signatures"
            _ -> fail "B3 resolved scoping check did not find values"
    T.Left err -> fail ("B3 resolved scoping check failed: " ++ H.unpack err)
  -- Production module resolution: instance header variables scope into instance signatures and local helpers.
  case resolveMlfMod
    "class MyF (f :: * -> *) where { myMap :: (a -> b) -> f a -> f b }\ninstance MyF ((->) r) where\n  myMap :: (a -> b) -> (r -> a) -> (r -> b)\n  myMap f g = let { id' :: c -> c; id' x = x } in \\r -> id' (f (g r))\n" of
    T.Right (_, renamed) ->
      case Modules.renamedInstances renamed of
        [T.SInstanceDecl _ _ _ _ [(_, rawMethod)]] ->
          case stripWrap rawMethod of
            T.SSignature rhs (T.SAnnotation [] mTy) ->
              case findLocalSigInExpr rhs of
                Just localTy ->
                  check "B3 resolved instance head var r stays in scope while method a,b and local c quantify with hidden names"
                    (fst (peelForalls mTy) == ["$implicit$a", "$implicit$b"] && fst (peelForalls localTy) == ["$implicit$c"])
                Nothing -> fail "B3 resolved instance local signature not found"
            _ -> fail "B3 resolved instance method signature not found"
        _ -> fail "B3 resolved instance scope produced unexpected shape"
    T.Left err -> fail ("B3 resolved instance scope failed: " ++ H.unpack err)
  -- 2 MiB hard-stack iterative stress: 3000-arrow deep SType (incl. renameFreeTypeVars) and 2000-deep nested SLet SExpr.
  let deepTy = foldl (\acc _ -> T.SArrow (T.SCon "Int" []) acc) (T.SArrow (T.STVar "a") (T.STVar "b")) ([1 .. (3000 :: Int)])
      deepAnnRes = Parser.quantifyMlfAnnotation Set.empty (T.SAnnotation [] deepTy)
      arrowLeaf ty = case ty of
        T.SArrow _ rest -> arrowLeaf rest
        _ -> ty
  case deepAnnRes of
    (T.SAnnotation [] wrappedTy, _) ->
      let (vars, innerTy) = peelForalls wrappedTy
       in check "B3 3000-deep SType quantifies and alpha-renames iteratively under 2 MiB stack"
            ( vars == ["$implicit$a", "$implicit$b"]
                && case arrowLeaf innerTy of
                  T.STVar leaf -> H.unpack leaf == "$implicit$b"
                  _ -> False
            )
    _ -> fail "B3 3000-deep SType produced unexpected annotation"
  let leafLet = T.SLet "g" (T.SSignature (T.SLam "x" T.Nothing (T.SVar "x")) (T.SAnnotation [] (T.SArrow (T.STVar "a") (T.STVar "a")))) (T.SVar "g")
      deepExpr = foldl (\acc i -> T.SLet (H.literal ("v" ++ show i)) (T.SIntLit 0) acc) leafLet ([1 .. (2000 :: Int)])
      quantifiedDeep = Parser.quantifyMlfExpr Set.empty deepExpr
      descendLet expr = case expr of
        T.SLet n (T.SSignature _ (T.SAnnotation [] ty)) _ | H.unpack n == "g" -> Just ty
        T.SLet _ _ rest -> descendLet rest
        _ -> Nothing
  case descendLet quantifiedDeep of
    Just gTy ->
      let (vars, bodyTy) = peelForalls gTy
       in check "B3 2000-deep SExpr quantifies and alpha-renames iteratively under 2 MiB stack"
            ( vars == ["$implicit$a"]
                && case bodyTy of
                  T.SArrow (T.STVar v1) (T.STVar v2) -> H.unpack v1 == "$implicit$a" && H.unpack v2 == "$implicit$a"
                  _ -> False
            )
    Nothing -> fail "B3 2000-deep SExpr did not preserve inner signature"
  -- 2 MiB stress with 2000 distinct free variables and 2000 nested explicit forall binders.
  let distinctTy =
        foldl
          (\acc i -> T.SArrow (T.STVar (H.literal ("v" ++ show i))) acc)
          (T.STVar "v0")
          ([1 .. (2000 :: Int)])
      distinctRes = Parser.quantifyMlfAnnotation Set.empty (T.SAnnotation [] distinctTy)
  case distinctRes of
    (T.SAnnotation [] wrappedDistinct, _) ->
      let (vars, innerDistinct) = peelForalls wrappedDistinct
       in check "B3 2001 distinct free vars (v0..v2000) quantify and alpha-rename in left-to-right order under 2 MiB stack"
            ( length vars == 2001
                && take 1 vars == ["$implicit$v2000"]
                && drop 2000 vars == ["$implicit$v0"]
                && case arrowLeaf innerDistinct of
                  T.STVar leaf -> H.unpack leaf == "$implicit$v0"
                  _ -> False
            )
    _ -> fail "B3 2001 distinct free vars produced unexpected annotation"
  let deepExplicitTy =
        foldl
          (\acc i -> T.SForall T.Flexible (H.literal ("e" ++ show i)) T.SBottom acc)
          (T.SArrow (T.STVar "e1") (T.STVar "e2000"))
          ([1 .. (2000 :: Int)])
      (deepExpAnn, deepExpScope) = Parser.quantifyMlfAnnotation Set.empty (T.SAnnotation [] deepExplicitTy)
      nestedFree = Parser.quantifyMlfAnnotation deepExpScope (T.SAnnotation [] (T.SArrow (T.STVar "e1") (T.STVar "z")))
  case (deepExpAnn, nestedFree) of
    (T.SAnnotation [] _, (T.SAnnotation [] zTy, _)) ->
      check "B3 2000 nested explicit foralls populate rhsScope and quantify only remaining free var under 2 MiB stack"
        (length (Set.toList deepExpScope) == 2000 && fst (peelForalls zTy) == ["$implicit$z"])
    _ -> fail "B3 2000 nested explicit foralls produced unexpected result"
  -- Type-synonym expansion leading forall protection (hideLeadingForalls):
  -- preserves outer bounds, handles duplicate/shadowed leading binders, and stays iterative under 2 MiB.
  let synShadowTy =
        T.SForall T.Flexible "a" T.SBottom
          ( T.SForall T.Flexible "a" (T.STVar "a")
              (T.SArrow (T.STVar "a") (T.SForall T.Flexible "a" T.SBottom (T.STVar "a")))
          )
      hiddenSynShadow = Modules.hideLeadingForalls Set.empty synShadowTy
  case hiddenSynShadow of
    T.SForall T.Flexible v1 T.SBottom
      ( T.SForall T.Flexible v2 (T.STVar bnd)
          (T.SArrow (T.STVar argA) (T.SForall T.Flexible innerV T.SBottom (T.STVar innerA)))
      ) ->
        check "B3 hideLeadingForalls isolates shadowed leading binders and preserves inner explicit forall"
          ( H.unpack v1 == "$implicit$syn$a"
              && H.unpack v2 == "$implicit$syn$a0"
              && H.unpack bnd == "$implicit$syn$a"
              && H.unpack argA == "$implicit$syn$a0"
              && H.unpack innerV == "a"
              && H.unpack innerA == "a"
          )
    _ -> fail "B3 hideLeadingForalls shadowed test produced unexpected shape"
  let deepSynHidden = Modules.hideLeadingForalls Set.empty deepExplicitTy
      (deepSynVars, _) = peelForalls deepSynHidden
  check "B3 hideLeadingForalls handles 2000 distinct leading synonym binders iteratively under 2 MiB stack"
    (length deepSynVars == 2000 && take 1 deepSynVars == ["$implicit$syn$e2000"] && drop 1999 deepSynVars == ["$implicit$syn$e1"])
  -- Linear-time suffix allocation for 2000 consecutive identical-named leading foralls under 2 MiB stack.
  let dupSynTy =
        foldl
          (\acc _ -> T.SForall T.Flexible "a" T.SBottom acc)
          (T.SArrow (T.STVar "a") (T.STVar "a"))
          ([1 .. (2000 :: Int)])
      dupSynHidden = Modules.hideLeadingForalls Set.empty dupSynTy
      (dupSynVars, dupSynBody) = peelForalls dupSynHidden
  check "B3 hideLeadingForalls handles 2000 consecutive duplicate-named foralls linearly under 2 MiB stack"
    ( length dupSynVars == 2000
        && take 2 dupSynVars == ["$implicit$syn$a", "$implicit$syn$a0"]
        && drop 1999 dupSynVars == ["$implicit$syn$a1998"]
        && case dupSynBody of
          T.SArrow (T.STVar v1) (T.STVar v2) -> H.unpack v1 == "$implicit$syn$a1998" && H.unpack v2 == "$implicit$syn$a1998"
          _ -> False
    )
  -- Independent deep duplicate-name chain: demand ONLY the innermost body leaf first (without
  -- evaluating any outer binder name) to verify freshSynonymHiddenVar state is strictly forced each step.
  let dupSynLeafOnlyTy =
        foldl
          (\acc _ -> T.SForall T.Flexible "a" T.SBottom acc)
          (T.SArrow (T.STVar "a") (T.STVar "a"))
          ([1 .. (2000 :: Int)])
      dupSynLeafOnlyHidden = Modules.hideLeadingForalls Set.empty dupSynLeafOnlyTy
      stripForallsOnly ty = case ty of
        T.SForall _ _ _ body -> stripForallsOnly body
        _ -> ty
  check "B3 hideLeadingForalls forces suffix allocator strictly when demanding innermost body first under 2 MiB stack"
    ( case stripForallsOnly dupSynLeafOnlyHidden of
        T.SArrow (T.STVar v1) (T.STVar v2) -> H.unpack v1 == "$implicit$syn$a1998" && H.unpack v2 == "$implicit$syn$a1998"
        _ -> False
    )
  -- Nonempty outer scope used to trigger a substitution pass that repeatedly
  -- scanned the closed synonym. Demand only the final leaf after resolution.
  let polySource =
        "type Poly = " ++ concat (replicate 2000 "forall t. ") ++ "t -> t\n"
          ++ "outer :: forall t. t -> t\nouter x = let { f :: Poly; f y = y } in f x\n"
  case resolveMlfMod polySource of
    T.Right (crate, renamed) ->
      case findResolvedVal crate renamed "outer" of
        Just (_, body) -> case findLocalSigInExpr body of
          Just ty -> case stripForallsOnly ty of
            T.SArrow _ (T.STVar leaf) ->
              check "B3 resolved closed Poly under forall t reaches the innermost leaf on a 2 MiB stack"
                (H.unpack leaf == "$implicit$syn$t1998")
            _ -> fail "B3 unexpected Poly body"
          Nothing -> fail "B3 missing local Poly signature"
        Nothing -> fail "B3 missing outer value for Poly"
    T.Left err -> fail ("B3 deep Poly resolution failed: " ++ H.unpack err)
  (_, deepDm, dmBody) <- resolvePick (concat (replicate 2000 "forall a. ") ++ "p -> a -> p") pickRhs ""
  -- Demand the leaf before looking at any of the generated names.
  case stripForallsOnly deepDm of
    T.SQualified _ result -> check "B3 resolved 2000 shadowing default foralls keep the innermost a under 2 MiB"
      (Equality.eqSType result (pickType "a") && scopedK dmBody)
    _ -> fail "B3 missing qualified body of deep $dm"
  case fst (peelForalls deepDm) of
    "p" : names -> do
      let hiddenNames = take 1999 names
      check "B3 every shadowed $dm binder has a distinct unspellable name"
        ( drop 1999 names == ["a"] && all (isPrefixOf "$implicit$") hiddenNames
            && Set.size (Set.fromList Prim.compareString (map H.literal hiddenNames)) == 1999
        )
    _ -> fail "B3 missing class binder of deep $dm"
  -- Construct the parsed tree directly to stress resolution independently
  -- of the recursive expression grammar. Only the last RHS needs the scope.
  let localId = T.SLam "x" T.Nothing (T.SVar "x")
      localSig ty rhs = T.SLet "step" (T.SSignature rhs (T.SAnnotation [] ty)) localId
      nestLocal i rhs =
        let v = H.literal ("e" ++ show i)
         in localSig (T.SForall T.Flexible v T.SBottom (T.SArrow (T.STVar v) (T.STVar v))) rhs
      leafType v = T.SArrow (T.STVar "e1") (T.SArrow (T.STVar "e2000") (T.SArrow (T.STVar v) (T.STVar v)))
      leafLocal = localSig (leafType "z") (T.SLam "x" T.Nothing (T.SLam "y" T.Nothing localId))
      nested = foldr nestLocal leafLocal [1 .. (2000 :: Int)]
      deepModule = T.SourceModule "ResolvedCheck.emlf" (T.Just "ResolvedCheck") T.Nothing [] [] [] []
        [("nested", T.Nothing, nested)] T.Nothing T.MlfHaskellV1 T.emptySourceFrontendDecls
      leafSig n expr = case stripWrap expr of
        T.SLet _ (T.SSignature rhs (T.SAnnotation [] ty)) _ ->
          if n == 0 then Just ty else leafSig (n - 1) rhs
        _ -> Nothing
  case Modules.resolveSourceRoot T.NoImplicitPrelude [deepModule] of
    T.Right crate ->
      case findResolvedVal crate (Modules.resolvedContents (last (Modules.resolvedCrateModules crate))) "nested" of
        Just (_, body) | Just ty <- leafSig (2000 :: Int) body ->
          check "B3 2000 nested local signatures resolve both ends of the scope and quantify only z under 2 MiB"
            (Equality.eqSType ty (T.SForall T.Flexible "$implicit$z" T.SBottom (leafType "$implicit$z")))
        _ -> fail "B3 missing nested local signature"
    T.Left err -> fail ("B3 nested local resolution failed: " ++ H.unpack err)
  -- explicitBoundVars stops at hidden $implicit$ / $implicit$syn$ binders.
  let mixedHiddenTy =
        T.SForall T.Flexible "a" T.SBottom
          (T.SForall T.Flexible "$implicit$syn$b" T.SBottom (T.SForall T.Flexible "c" T.SBottom (T.STVar "a")))
      mixedScope = Parser.explicitBoundVars Set.empty mixedHiddenTy
  check "B3 explicitBoundVars collects only visible leading binders before hidden $implicit$ prefix"
    (Set.member Prim.compareString "a" mixedScope && not (Set.member Prim.compareString "$implicit$syn$b" mixedScope) && not (Set.member Prim.compareString "c" mixedScope))
  -- #589 Phase S3: per-profile mlfQualifier contracts, type-atom laziness, and MLF type extension predicates.
  let sharedQualState = Parsec.initialParseState "Qual.hs" qualToks (Lexer.Token "<end>" 1 5 1 5) T.SharedHaskellV1 "Qual" "pkg"
      dotOpToks = [Lexer.Token "M" 1 1 1 2, Lexer.Token ".+" 1 2 1 4]
      nonAdjDotToks = [Lexer.Token "M" 1 1 1 2, Lexer.Token "." 1 3 1 4]
      mlfDotOpState = Parsec.initialParseState "Qual.emlf" dotOpToks (Lexer.Token "<end>" 1 5 1 5) T.MlfHaskellV1 "Qual" "pkg"
      sharedDotOpState = Parsec.initialParseState "Qual.hs" dotOpToks (Lexer.Token "<end>" 1 5 1 5) T.SharedHaskellV1 "Qual" "pkg"
      sharedNonAdjDotState = Parsec.initialParseState "Qual.hs" nonAdjDotToks (Lexer.Token "<end>" 1 5 1 5) T.SharedHaskellV1 "Qual" "pkg"
  case Parsec.pRun (Parsec.pChoice Parser.mlfQualifier (Parsec.pPure "fallback")) sharedQualState of
    Parsec.PFailure msg (Parsec.ParseState _ (remTok : _) _ _ _ _ _ _) True ->
      check ("shared mlfQualifier non-adjacent x diagnostic: " ++ H.unpack msg)
        (H.unpack msg == "expected ." && H.unpack (Lexer.tokenText remTok) == "x" && Lexer.tokenColumn remTok == 3)
    _ -> fail "shared mlfQualifier lost expected . diagnostic or cursor on M x"
  case Parsec.pRun Parser.mlfQualifier mlfDotOpState of
    Parsec.PSuccess q (Parsec.ParseState _ (remTok : _) _ _ _ _ _ _) True ->
      check "MLF mlfQualifier splits adjacent .+" (H.unpack q == "M" && H.unpack (Lexer.tokenText remTok) == "+" && Lexer.tokenColumn remTok == 3)
    _ -> fail "MLF mlfQualifier did not split adjacent .+"
  case Parsec.pRun Parser.mlfQualifier sharedDotOpState of
    Parsec.PFailure msg (Parsec.ParseState _ (remTok : _) _ _ _ _ _ _) True ->
      check ("shared mlfQualifier rejects adjacent .+: " ++ H.unpack msg)
        (H.unpack msg == "expected ." && H.unpack (Lexer.tokenText remTok) == ".+" && Lexer.tokenColumn remTok == 2)
    _ -> fail "shared mlfQualifier did not reject adjacent .+ at column 2"
  case Parsec.pRun Parser.mlfQualifier sharedNonAdjDotState of
    Parsec.PFailure msg (Parsec.ParseState _ (remTok : _) _ _ _ _ _ _) True ->
      check ("shared mlfQualifier rejects non-adjacent dot: " ++ H.unpack msg)
        (H.unpack msg == "expected an adjacent qualifier dot" && H.unpack (Lexer.tokenText remTok) == "." && Lexer.tokenColumn remTok == 3)
    _ -> fail "shared mlfQualifier did not preserve adjacent-dot diagnostic on M ."
  let lazyIntToks = [Lexer.Token "Int" (error "forced Int line") (error "forced Int col") 1 4]
      lazyIntState = Parsec.initialParseState "Atom.emlf" lazyIntToks (Lexer.Token "<end>" 1 5 1 5) T.MlfHaskellV1 "Atom" "pkg"
  case Parsec.pRun (Parsec.directToParser Parser.cOrdinaryTypeAtomChoices) lazyIntState of
    Parsec.PSuccess (T.SCon conName []) (Parsec.ParseState _ [] _ _ _ _ _ _) True ->
      check "cOrdinaryTypeAtomChoices avoids forcing start coords on Int" (H.unpack conName == "Int")
    _ -> fail "cOrdinaryTypeAtomChoices did not parse lazy Int token"
  check "Phase S3 MLF type extension predicates"
    (Parser.allowsMlfTypeExtensions T.MlfHaskellV1
      && not (Parser.allowsMlfTypeExtensions T.SharedHaskellV1)
      && Parser.isMlfReservedTypeWord T.MlfHaskellV1 "exists"
      && Parser.isMlfReservedTypeWord T.MlfHaskellV1 "bot"
      && not (Parser.isMlfReservedTypeWord T.SharedHaskellV1 "exists")
      && not (Parser.isMlfReservedTypeWord T.SharedHaskellV1 "bot"))

run :: IO ()
run = spanChecks >> operatorChecks >> atomChecks >> patternArgumentChecks >> tokenChoiceChecks >> sourceQuotedCursorChecks >> moduleChecks >> rowChecks >> datatypeKindChecks >> moduleHeaderChecks >> directCursorEquivalenceChecks
