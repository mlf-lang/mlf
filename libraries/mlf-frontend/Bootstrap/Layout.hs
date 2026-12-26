-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Layout where

import Bootstrap.Lexer
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.Unicode as U
import MLF.Primitive

data LayoutKind = LayoutTop | LayoutBlock | LayoutBindings | LayoutGuards | LayoutExpression | LayoutDo

data LayoutMark = LetMark | IfMark | CaseMark | FixityMark

data Frame = Layout LayoutKind Int | Explicit String | Marker LayoutMark Int

data Pending = Open LayoutKind | AfterLet Int

layoutTokens :: Bool -> String -> String -> Either String Scanned
layoutTokens = layoutTokensUsing MetadataSyntax scanTokens

layoutTokensWithScanner ::
  (String -> String -> Either String Scanned) ->
  Bool ->
  String ->
  String ->
  Either String Scanned
layoutTokensWithScanner = layoutTokensUsing MlfHaskellV1

layoutTokensUsing ::
  SourceSyntax ->
  (String -> String -> Either String Scanned) ->
  Bool ->
  String ->
  String ->
  Either String Scanned
layoutTokensUsing syntax scanner program file source =
  case scanner file source of
    Left e -> Left e
    Right (Scanned tokens finish) ->
      let first =
            case tokens of
              [] -> finish
              t : _ -> t
       in let implicit =
                ( program
                    && (not (eqString (tokenText first) "{") && not (eqString (tokenText first) "module"))
                )
           in let frames =
                    if implicit
                      then [Layout LayoutTop (lineIndent source (tokenLine first))]
                      else []
               in let arranged = arrange syntax frames Nothing Nothing tokens finish
                   in Right (Scanned (if implicit then virtual "{" first : arranged else arranged) finish)

lineIndent :: String -> Int -> Int
lineIndent source line = indentAt source (stringLength source) line 0 1 1

indentAt :: String -> Int -> Int -> Int -> Int -> Int -> Int
indentAt source size target i line column =
  if (i >= size)
    then column
    else
      let c = stringCodeAt source i
       in if (line < target)
            then indentAt source size target (i + 1) (if (c == 10) then (line + 1) else line) 1
            else
              if ((c == 32) || (c == 13))
                then
                  let nextColumn = (column + 1)
                   in seq nextColumn (indentAt source size target (i + 1) line nextColumn)
                else
                  if (c == 9)
                    then
                      let nextColumn = ((column + 8) - ((column - 1) % 8))
                       in seq nextColumn (indentAt source size target (i + 1) line nextColumn)
                    else column

virtual :: String -> Token -> Token
virtual text (Token _ line column _ _) = Token text line column line column

punctuation :: String -> Token -> [Token]
punctuation text token = punctuationAt text token 0 (stringLength text)

punctuationAt :: String -> Token -> Int -> Int -> [Token]
punctuationAt text token i size =
  if (i >= size)
    then []
    else virtual (stringFromCode (stringCodeAt text i)) token : punctuationAt text token (i + 1) size

arrange :: SourceSyntax -> [Frame] -> Maybe Pending -> Maybe Token -> [Token] -> Token -> [Token]
arrange syntax frames pending previous tokens finish =
  case tokens of
    [] ->
      let opening =
            case pending of
              Just (Open _) -> "{}"
              _ -> ""
       in punctuation (opening ++ closes frames) finish
    t : ts ->
      case pending of
        Just (AfterLet line) ->
          if not (isMlfHaskellSyntax syntax) && eqString (tokenText t) "rec"
            then t : arrange syntax frames (Just (AfterLet (tokenEndLine t))) (Just t) ts finish
            else
              if eqString (tokenText t) "{"
                then t : nextToken syntax t ts finish (Explicit "{" : frames)
                else
                  if (isHaskellSurfaceSyntax syntax || tokenLine t > line)
                    then opened syntax LayoutBindings frames previous t ts finish
                    else normal syntax frames previous t ts finish
        Just (Open kind) ->
          if eqString (tokenText t) "{"
            then
              t
                : nextToken
                  syntax
                  t
                  ts
                  finish
                  ( case kind of
                      LayoutDo -> Explicit "do" : frames
                      _ -> Explicit "{" : frames
                  )
            else opened syntax kind frames previous t ts finish
        Nothing -> normal syntax frames previous t ts finish

nextToken :: SourceSyntax -> Token -> [Token] -> Token -> [Frame] -> [Token]
-- A braced guard-if closes at }, so it must not intercept an enclosing
-- ordinary if's then/else (which may also close an implicit do block).
nextToken syntax token rest finish stack =
  case (stack, rest) of
    (Marker IfMark _ : outer, next : _) ->
      if eqString (tokenText token) "if" && eqString (tokenText next) "{"
        then arrange syntax outer Nothing (Just token) rest finish
        else
          if isHaskellSurfaceSyntax syntax && eqString (tokenText token) "if" && eqString (tokenText next) "|"
            then arrange syntax outer (Just (Open LayoutGuards)) (Just token) rest finish
            else arrange syntax stack (keyword syntax token) (Just token) rest finish
    _ -> arrange syntax stack (keyword syntax token) (Just token) rest finish

previousText :: Maybe Token -> String
previousText previous =
  case previous of
    Nothing -> ""
    Just t -> tokenText t

continuation :: String -> String -> Bool
continuation token previous =
  ( elem eqString token continuationTokens
      || (eqString previous "$" || elem eqString previous continuationPrevious)
  )

syntaxContinuation syntax token previous =
  continuation token previous
    || ( isHaskellSurfaceSyntax syntax
           && ( mlfValueOperator previous
                  || (mlfValueOperator token && not (eqString token "-"))
              )
       )

continuationTokens :: [String]
continuationTokens =
  ["]", ",", "in", "then", "else", "of", "where", "|", ")", "}", ";"]

continuationPrevious :: [String]
continuationPrevious =
  ["::", ",", "in", "then", "else", "=", "->", "<-", ":", "|", "+", "-", "*", "/", "%", "++", "&&", "||", "==", "/=", "<", "<=", ">", ">="]

opened :: SourceSyntax -> LayoutKind -> [Frame] -> Maybe Token -> Token -> [Token] -> Token -> [Token]
opened syntax kind stack previous token rest finish =
  let column = tokenColumn token
   in if (not (isTop kind) && not (deeper column stack))
        then case offside
          (tokenText token)
          column
          (syntaxContinuation syntax (tokenText token) (previousText previous))
          (previousText previous)
          stack of
          (prefix, remaining) ->
            append
              (punctuation ("{}" ++ prefix) token)
              (token : nextToken syntax token rest finish (pushToken syntax token remaining))
        else virtual "{" token : token : nextToken syntax token rest finish (pushToken syntax token (Layout kind column : stack))

isTop :: LayoutKind -> Bool
isTop kind =
  case kind of
    LayoutTop -> True
    _ -> False

normal :: SourceSyntax -> [Frame] -> Maybe Token -> Token -> [Token] -> Token -> [Token]
normal syntax stack previous token rest finish = case stack of
  Explicit delimiter : outer ->
    let text = tokenText token
        continue frames = token : arrange syntax frames Nothing (Just token) rest finish
        close expected = continue (if closesDelimiter delimiter expected then outer else stack)
     in if stringLength text /= 1
          then normalLayout syntax stack previous token rest finish
          else case stringCodeAt text 0 of
            40 -> continue (Explicit text : stack)
            91 -> continue (Explicit text : stack)
            123 -> continue (Explicit (if isHaskellSurfaceSyntax syntax then "record" else text) : stack)
            41 -> close "("
            93 -> close "["
            125 -> close "{"
            44 -> normalLayout syntax stack previous token rest finish
            _ -> continue stack
  _ -> normalLayout syntax stack previous token rest finish

normalLayout syntax stack previous token rest finish =
  let text = tokenText token
      -- An explicit semicolon supplies separation, but must not suppress
      -- closing implicit frames on the following dedented line.
      newLine =
        case previous of
          Nothing -> False
          Just old -> ((tokenEndLine old < tokenLine token) && not (eqString (tokenText old) "{"))
   in let closing =
            if isHaskellSurfaceSyntax syntax && eqString text "where"
              then closeRhsBlocks (isMlfHaskellSyntax syntax) newLine (tokenColumn token) stack
              else
                if (isHaskellSurfaceSyntax syntax && eqString text "of")
                  then closeMark CaseMark False stack
                  else
                    if eqString text "in"
                      then closeMark LetMark False stack
                      else
                        if eqString text "then"
                          then closeMark IfMark True stack
                          else
                            if eqString text "else"
                              then closeMark IfMark False stack
                              else
                                if eqString text ")"
                                  then closeExplicit "(" stack
                                  else
                                    if eqString text "]"
                                      then closeExplicit "[" stack
                                      else
                                        if eqString text ","
                                          then closeCollection stack
                                          else
                                            if eqString text "}"
                                              then closeExplicit "{" stack
                                              else
                                                if eqString text ";"
                                                  then writtenSeparator syntax stack rest
                                                  else ("", stack)
       in case closing of
            (ending, closed) ->
              let closingToken = (eqString text ")" || (eqString text "]" || eqString text "}"))
               in let result =
                        if (newLine && not closingToken)
                          then case closed of
                            -- Explicit scopes have no offside rule. Avoid constructing
                            -- the column and continuation work for this identity case.
                            [] -> ("", closed)
                            Explicit _ : _ -> ("", closed)
                            _ ->
                              offside
                                text
                                (tokenColumn token)
                                (syntaxContinuation syntax text (previousText previous))
                                (previousText previous)
                                closed
                          else ("", closed)
                   in case result of
                        (separator, scoped) ->
                          append
                            (punctuation (ending ++ separator) token)
                            ( token
                                : nextToken
                                  syntax
                                  token
                                  rest
                                  finish
                                  (if closingToken then scoped else pushToken syntax token scoped)
                            )

pushToken :: SourceSyntax -> Token -> [Frame] -> [Frame]
pushToken syntax token frames =
  let text = tokenText token
   in if (eqString text "(" || eqString text "[")
        then Explicit text : frames
        else
          if eqString text "{"
            then Explicit (if isHaskellSurfaceSyntax syntax then "record" else text) : frames
            else
              if eqString text "let"
                then Marker LetMark (tokenColumn token) : frames
                else
                  if eqString text "if"
                    then Marker IfMark (tokenColumn token) : frames
                    else
                      if (isHaskellSurfaceSyntax syntax && eqString text "case")
                        then Marker CaseMark (tokenColumn token) : frames
                        else
                          if (isHaskellSurfaceSyntax syntax && elem eqString text ["infix", "infixl", "infixr"])
                            then Marker FixityMark (tokenColumn token) : frames
                            else frames

dropFixity :: [Frame] -> [Frame]
dropFixity frames = case frames of
  Marker FixityMark _ : rest -> dropFixity rest
  _ -> frames

-- An equation's where can immediately follow the final statement or
-- alternative of an implicit RHS block. In shared-haskell-v1, a where on the
-- same line or indented deeper than a case block belongs to that alternative
-- in Haskell 2010 rather than the enclosing equation, so only close an
-- implicit case layout once where appears on a new line at or left of its
-- alternative indent.
closeRhsBlocks :: Bool -> Bool -> Int -> [Frame] -> (String, [Frame])
closeRhsBlocks mlf newLine column frames =
  let cleaned = dropFixity frames
   in case cleaned of
        Layout LayoutExpression indent : rest ->
          if mlf || (newLine && column <= indent)
            then closeRhsBlock mlf newLine column rest
            else ("", cleaned)
        Layout LayoutDo _ : rest -> closeRhsBlock mlf newLine column rest
        Layout LayoutGuards _ : rest -> closeRhsBlock mlf newLine column rest
        _ -> ("", cleaned)

closeRhsBlock mlf newLine column rest = case closeRhsBlocks mlf newLine column rest of
  (prefix, outer) -> ("}" ++ prefix, outer)

keyword :: SourceSyntax -> Token -> Maybe Pending
keyword syntax token =
  let text = tokenText token
   in if isHaskellSurfaceSyntax syntax && eqString text "do"
        then Just (Open LayoutDo)
        else
          if isHaskellSurfaceSyntax syntax && eqString text "of"
            then Just (Open LayoutExpression)
            else
              if (eqString text "do" || (eqString text "of" || eqString text "where"))
                then Just (Open LayoutBlock)
                else if eqString text "let" then Just (AfterLet (tokenEndLine token)) else Nothing

deeper :: Int -> [Frame] -> Bool
deeper column frames =
  case frames of
    Layout _ indent : _ -> (column > indent)
    Marker _ _ : rest -> deeper column rest
    _ -> True

offside :: String -> Int -> Bool -> String -> [Frame] -> (String, [Frame])
offside text column continued previous frames =
  case frames of
    Layout kind indent : rest ->
      if (column < indent)
        then case offside text column continued "}" rest of
          (prefix, remaining) -> ("}" ++ prefix, remaining)
        else
          if ( (column == indent)
                 && ((not continued || guardSeparator kind text) && not (eqString previous ";" || eqString previous "{"))
             )
            then (";", frames)
            else ("", frames)
    Marker FixityMark indent : rest ->
      if ((column <= indent) && not (eqString previous ","))
        then offside text column False previous rest
        else ("", frames)
    Marker _ indent : rest ->
      if ((column <= indent) && not continued)
        then offside text column continued previous rest
        else ("", frames)
    _ -> ("", frames)

guardSeparator kind text = case kind of
  LayoutGuards -> eqString text "|"
  _ -> False

writtenSeparator syntax frames following = case dropFixity frames of
  Layout LayoutBindings _ : Marker LetMark _ : outer ->
    if isMlfHaskellSyntax syntax && inDoBlock outer && not (nextLocalDeclaration following)
      then ("}", outer)
      else closeGuardSeparator (dropFixity frames)
  cleaned -> closeGuardSeparator cleaned

inDoBlock frames = case frames of
  Layout LayoutDo _ : _ -> True
  Explicit "do" : _ -> True
  _ -> False

-- In an implicit do-let a written semicolon can introduce another local
-- declaration or the next statement. Inspect only the following LHS,
-- skipping balanced pattern delimiters and stopping at the next offside.
nextLocalDeclaration tokens = case tokens of
  [] -> False
  first : _ ->
    if elem eqString (tokenText first) ["infix", "infixl", "infixr"]
      then True
      else
        let headTokens depth input = case input of
              [] -> False
              t : rest ->
                let s = tokenText t
                 in if depth == 0 && tokenLine t > tokenLine first && tokenColumn t <= tokenColumn first
                      then False
                      else
                        if eqString s "(" || eqString s "["
                          then headTokens (depth + 1) rest
                          else
                            if eqString s ")" || eqString s "]"
                              then depth > 0 && headTokens (depth - 1) rest
                              else
                                if depth > 0
                                  then headTokens depth rest
                                  else
                                    if eqString s "::"
                                      then signatureTail rest
                                      else
                                        if eqString s "=" || eqString s "|"
                                          then True
                                          else
                                            if elem eqString s [";", "{", "}", "let", "do", "case", "if", "in", "where", "<-", "->"]
                                              then False
                                              else headTokens depth rest
            -- A final annotated do expression also begins with a name and ::.
            -- A local signature needs a definition in the following declarations.
            signatureTail input = case input of
              [] -> False
              t : rest ->
                let s = tokenText t
                 in if eqString s ";"
                      then nextLocalDeclaration rest
                      else
                        if elem eqString s ["}", "in", "<-"]
                          then False
                          else
                            if tokenLine t > tokenLine first && tokenColumn t <= tokenColumn first
                              then nextLocalDeclaration input
                              else signatureTail rest
         in headTokens 0 tokens

-- A written separator in the enclosing block ends a layout guard RHS.
closeGuardSeparator frames = case dropInline frames of
  Layout LayoutGuards _ : outer -> case closeGuardSeparator outer of
    (prefix, rest) -> ("}" ++ prefix, rest)
  rest -> ("", rest)

dropInline :: [Frame] -> [Frame]
dropInline frames =
  case frames of
    Marker _ _ : rest -> dropInline rest
    _ -> frames

eqMark :: LayoutMark -> LayoutMark -> Bool
eqMark a b =
  case a of
    LetMark ->
      case b of
        LetMark -> True
        _ -> False
    IfMark ->
      case b of
        IfMark -> True
        _ -> False
    CaseMark ->
      case b of
        CaseMark -> True
        _ -> False
    FixityMark ->
      case b of
        FixityMark -> True
        _ -> False

closeMark :: LayoutMark -> Bool -> [Frame] -> (String, [Frame])
closeMark wanted keep frames =
  case searchMark wanted keep frames of
    Nothing -> ("", frames)
    Just result -> result

searchMark :: LayoutMark -> Bool -> [Frame] -> Maybe (String, [Frame])
searchMark wanted keep frames =
  case frames of
    Marker mark column : rest ->
      if eqMark mark wanted
        then Just ("", if keep then frames else rest)
        else searchMark wanted keep rest
    Layout _ _ : rest ->
      case searchMark wanted keep rest of
        Nothing -> Nothing
        Just (prefix, remaining) -> Just ("}" ++ prefix, remaining)
    _ -> Nothing

closesDelimiter actual wanted = eqString actual wanted || ((eqString actual "do" || eqString actual "record") && eqString wanted "{")

closeExplicit :: String -> [Frame] -> (String, [Frame])
closeExplicit wanted frames =
  case searchExplicit wanted frames of
    Nothing -> ("", frames)
    Just result -> result

searchExplicit :: String -> [Frame] -> Maybe (String, [Frame])
searchExplicit wanted frames =
  case frames of
    Explicit delimiter : rest ->
      if closesDelimiter delimiter wanted then Just ("", rest) else Nothing
    Layout _ _ : rest ->
      case searchExplicit wanted rest of
        Nothing -> Nothing
        Just (prefix, remaining) -> Just ("}" ++ prefix, remaining)
    Marker _ _ : rest -> searchExplicit wanted rest
    _ -> Nothing

closeCollection :: [Frame] -> (String, [Frame])
closeCollection frames =
  case searchCollection frames of
    Nothing -> ("", frames)
    Just result -> result

searchCollection :: [Frame] -> Maybe (String, [Frame])
searchCollection frames =
  case frames of
    Explicit delimiter : _ ->
      if (eqString delimiter "(" || (eqString delimiter "[" || eqString delimiter "record"))
        then Just ("", frames)
        else Nothing
    Layout _ _ : rest ->
      case searchCollection rest of
        Nothing -> Nothing
        Just (prefix, remaining) -> Just ("}" ++ prefix, remaining)
    Marker _ _ : rest -> searchCollection rest
    _ -> Nothing

closes :: [Frame] -> String
closes frames =
  case frames of
    [] -> ""
    Layout _ _ : rest -> ("}" ++ closes rest)
    _ : rest -> closes rest

-- Haskell surface layout opens let bindings on the same line as well as
-- subsequent lines. Inline do/of/where use the same indentation and
-- delimiter closures as multiline blocks.
-- No virtual token is emitted without a layout frame or a pending opener.
-- When the top level and each layout keyword have explicit braces, the
-- validated scanner tokens are already the arranged stream.
explicitLayoutStart program tokens =
  not program || case tokens of
    [] -> False
    first : _ -> eqString (tokenText first) "module" || eqString (tokenText first) "{"

layoutTokensWithProfile :: SourceSyntax -> Bool -> String -> String -> Either String Scanned
layoutTokensWithProfile syntax program file source =
  if isMlfHaskellSyntax syntax
    then do
      -- Even an explicit module can contain an implicit guarded if.
      arranged <- layoutTokensUsing syntax scanMlfTokens program file source
      case arranged of { Scanned ordered _ -> validateArranged True file [] Nothing ordered }
      Right arranged
    else
      if not (isSharedSyntax syntax)
        then layoutTokens program file source
        else
          scanSharedWithLayout
            ( \tokens finish blocks ->
                let scanned = Scanned tokens finish
                 in if explicitLayoutStart program tokens && blocks
                      then Right scanned
                      else do
                        arranged <- layoutTokensUsing SharedHaskellV1 (\_ _ -> Right scanned) program file source
                        case arranged of { Scanned ordered _ -> validateArranged False file [] Nothing ordered }
                        Right arranged
            )
            file
            source

virtualToken :: Token -> Bool
virtualToken token =
  ((tokenLine token == tokenEndLine token) && (tokenColumn token == tokenEndColumn token))

validateArranged mlf file frames previous tokens =
  case tokens of
    [] -> Right ()
    token : rest ->
      do
        let text = tokenText token
        let virtual = virtualToken token
        let newLine =
              case previous of
                Nothing -> False
                Just old -> ((tokenEndLine old < tokenLine token) && not (eqString (tokenText old) ";" || eqString (tokenText old) "{"))
        case frames of
          Layout _ indent : _ ->
            when
              (not virtual && (newLine && (tokenColumn token <= indent)))
              ( Left
                  ( file
                      ++ ": shared continuation lines must be indented beyond their declaration or statement"
                  )
              )
          _ -> Right ()
        when
          (not mlf && virtual && (eqString text "}" && closedByExplicitBrace token rest))
          ( Left
              ( file
                  ++ ": an explicit brace cannot close an implicit shared layout block; use explicit braces for the nested block"
              )
          )
        let nextFrames =
              if eqString text "{"
                then (if virtual then Layout LayoutBlock (tokenColumn token) else Explicit "{") : frames
                else
                  if eqString text "("
                    then Explicit "(" : frames
                    else
                      if (eqString text "}" || eqString text ")")
                        then case frames of
                          [] -> []
                          _ : outer -> outer
                        else frames
        -- Virtual closing braces do not turn a dedented continuation into
        -- a same-line token. Keep the preceding real token until a genuine
        -- separator is seen, so `of`/`in` at declaration indent still fail.
        validateArranged
          mlf
          file
          nextFrames
          (if virtual && eqString text "}" then previous else Just token)
          rest

closedByExplicitBrace :: Token -> [Token] -> Bool
closedByExplicitBrace closing tokens =
  case tokens of
    next : rest ->
      if ((tokenLine next /= tokenLine closing) || (tokenColumn next /= tokenColumn closing))
        then False
        else
          if virtualToken next
            then closedByExplicitBrace closing rest
            else eqString (tokenText next) "}"
    [] -> False

data HeaderScanResult
  = HeaderScanNeedMore
  | HeaderScanReady [Token] Token Int
  | HeaderScanFallbackFull (Maybe ([Token], Token))

data HeaderLayoutResult
  = HeaderLayoutNeedMore
  | HeaderLayoutReady Scanned Int

data HeaderScanState
  = HdrStart
  | HdrModuleHeader Int
  | HdrAfterWhere
  | HdrExplicitBodyStart
  | HdrExplicitImport Int
  | HdrAfterExplicitClose
  | HdrImplicitImport Int Int Int
  | HdrImplicitAfterSemi Int Int

eofTokenAt :: Cursor -> Token
eofTokenAt (Cursor _ line col) = Token "" line col line col

tokenHasDoubleDash :: Token -> Bool
tokenHasDoubleDash tok =
  let text = tokenText tok
      size = stringLength text
   in size >= 2 && isOperator (stringCodeAt text 0) && hasDoubleDashAt text 0 size

hasDoubleDashAt :: String -> Int -> Int -> Bool
hasDoubleDashAt text i size =
  if i + 1 >= size
    then False
    else
      if stringCodeAt text i == 45 && stringCodeAt text (i + 1) == 45
        then True
        else hasDoubleDashAt text (i + 1) size

isHeaderUpperToken :: String -> Bool
isHeaderUpperToken text = stringLength text > 0 && U.isUpper (stringCodeAt text 0)

isHeaderImportHeadToken :: String -> Bool
isHeaderImportHeadToken text =
  isHeaderUpperToken text
    || eqString text "."
    || eqString text "qualified"
    || eqString text "as"
    || eqString text "hiding"

isHeaderSharedBodyKeyword :: String -> Bool
isHeaderSharedBodyKeyword text =
  elem eqString text ["data", "newtype", "type", "class", "instance", "infix", "infixl", "infixr"]

isHeaderForbiddenBodyStart :: String -> Bool
isHeaderForbiddenBodyStart text =
  elem eqString text ["where", "of", "in", "then", "else", "deriving", "module", "import"]

canStartModuleBody :: SourceSyntax -> Token -> Bool
canStartModuleBody syntax tok =
  let text = tokenText tok
      size = stringLength text
      first = if size > 0 then stringCodeAt text 0 else 0 - 1
      mlf = isMlfHaskellSyntax syntax
   in if not (sharedTokenAllowed text size first || (mlf && mlfValueOperator text))
        then False
        else
          if isSharedSyntax syntax
            then
              isHeaderSharedBodyKeyword text
                || eqString text "("
                || (first >= 97 && first <= 122 && not (elem eqString text ["where", "case", "of", "do", "let", "in", "if", "then", "else", "forall", "module", "import", "deriving"]))
            else
              isHeaderSharedBodyKeyword text
                || elem eqString text ["(", "[", "\\", "-", "_", "~"]
                || first
                == 34
                || isDigit first
                || (first >= 97 && first <= 122 && not (isHeaderForbiddenBodyStart text))
                || (first >= 65 && first <= 90)

prevTokenNeedsLookahead :: SourceSyntax -> [Token] -> Token -> Bool
prevTokenNeedsLookahead syntax revTokens tok =
  case revTokens of
    [] -> False
    prev : _ ->
      let ptext = tokenText prev
          psize = stringLength ptext
          pfirst = if psize > 0 then stringCodeAt ptext 0 else 0 - 1
          ntext = tokenText tok
          mlf = isMlfHaskellSyntax syntax
       in (not mlf && pfirst >= 65 && pfirst <= 90 && (eqString ntext "." || sharedQualifiedOperator ntext))
            || (not mlf && eqString ptext ".")
            || (isDigit pfirst && adjacentTokens prev tok && (sharedIdentifier ntext || (not mlf && eqString ntext ".")))

scanFullProfileTokens :: SourceSyntax -> String -> String -> Either String Scanned
scanFullProfileTokens syntax file source =
  if isSharedSyntax syntax
    then scanValidatedSharedTokens file source
    else
      if isMlfHaskellSyntax syntax
        then scanMlfTokens file source
        else scanTokens file source

-- Stream only the module header and leading import declarations, stopping
-- immediately before the first non-import top-level declaration. Under
-- shared-haskell-v1, validateSharedSource is the single source of truth for
-- lexical profile checks. On any token error, embedded "--" operator, or
-- unexpected header token, fall back to full-file profile validation and let
-- callers run the original full scanner after expectation checks pass.
scanModuleHeaderTokens ::
  Bool ->
  SourceSyntax ->
  String ->
  String ->
  Cursor ->
  Either String HeaderScanResult
scanModuleHeaderTokens isPartial syntax file source prologueEnd =
  let size = stringLength source
      prologueEndIndex = cursorIndex prologueEnd
      shared = isSharedSyntax syntax
      fallbackFull mbHeader =
        if isPartial
          then Right HeaderScanNeedMore
          else do
            when
              shared
              (validateSharedSource file source size (Cursor 0 1 1) prologueEndIndex)
            Right (HeaderScanFallbackFull mbHeader)
      finalizePrefix revTokens finish stopIndex =
        do
          when
            shared
            (validateSharedSource file source stopIndex (Cursor 0 1 1) prologueEndIndex)
          Right (HeaderScanReady (reverse revTokens) finish stopIndex)
      finalizeError revTokens finish =
        fallbackFull (Just (reverse revTokens, finish))
      stopOrPush revTokens begin tok nextCur push =
        if prevTokenNeedsLookahead syntax revTokens tok || not (canStartModuleBody syntax tok)
          then finalizeError push (eofTokenAt nextCur)
          else finalizePrefix revTokens (eofTokenAt begin) (cursorIndex begin)
      drive state revTokens cur =
        case scanOneHeaderToken isPartial syntax prologueEndIndex file source size cur of
          Left _ -> fallbackFull Nothing
          Right HeaderTokNeedMore -> Right HeaderScanNeedMore
          Right (HeaderTokEof endCur) ->
            finalizePrefix revTokens (eofTokenAt endCur) (cursorIndex endCur)
          Right (HeaderTokFound begin tok nextCur) ->
            if shared && tokenHasDoubleDash tok
              then fallbackFull Nothing
              else
                let t = tokenText tok
                    push = tok : revTokens
                 in case state of
                      HdrStart ->
                        if eqString t "module"
                          then seq push (drive (HdrModuleHeader 0) push nextCur)
                          else
                            if eqString t "{"
                              then seq push (drive HdrExplicitBodyStart push nextCur)
                              else
                                if eqString t "import"
                                  then
                                    let indent = lineIndent source (tokenLine tok)
                                     in seq indent (seq push (drive (HdrImplicitImport indent (tokenEndLine tok) 0) push nextCur))
                                  else stopOrPush revTokens begin tok nextCur push
                      HdrModuleHeader depth ->
                        if eqString t "("
                          then
                            let nextDepth = depth + 1
                             in seq nextDepth (seq push (drive (HdrModuleHeader nextDepth) push nextCur))
                          else
                            if eqString t ")"
                              then
                                if depth > 0
                                  then
                                    let nextDepth = depth - 1
                                     in seq nextDepth (seq push (drive (HdrModuleHeader nextDepth) push nextCur))
                                  else finalizeError push (eofTokenAt nextCur)
                              else
                                if depth == 0
                                  then
                                    if eqString t "where"
                                      then seq push (drive HdrAfterWhere push nextCur)
                                      else
                                        if isHeaderUpperToken t || eqString t "."
                                          then seq push (drive (HdrModuleHeader 0) push nextCur)
                                          else finalizeError push (eofTokenAt nextCur)
                                  else
                                    if elem eqString t [";", "{", "}", "="]
                                      then finalizeError push (eofTokenAt nextCur)
                                      else seq push (drive (HdrModuleHeader depth) push nextCur)
                      HdrAfterWhere ->
                        if eqString t "{"
                          then seq push (drive HdrExplicitBodyStart push nextCur)
                          else
                            if eqString t "import"
                              then seq push (drive (HdrImplicitImport (tokenColumn tok) (tokenEndLine tok) 0) push nextCur)
                              else stopOrPush revTokens begin tok nextCur push
                      HdrExplicitBodyStart ->
                        if eqString t "import"
                          then seq push (drive (HdrExplicitImport 0) push nextCur)
                          else
                            if eqString t "}"
                              then seq push (drive HdrAfterExplicitClose push nextCur)
                              else
                                if prevTokenNeedsLookahead syntax revTokens tok || not (canStartModuleBody syntax tok)
                                  then finalizeError push (eofTokenAt nextCur)
                                  else
                                    let stopTok = eofTokenAt begin
                                     in finalizePrefix (virtual "}" stopTok : revTokens) stopTok (cursorIndex begin)
                      HdrExplicitImport depth ->
                        if eqString t "("
                          then
                            let nextDepth = depth + 1
                             in seq nextDepth (seq push (drive (HdrExplicitImport nextDepth) push nextCur))
                          else
                            if eqString t ")"
                              then
                                if depth > 0
                                  then
                                    let nextDepth = depth - 1
                                     in seq nextDepth (seq push (drive (HdrExplicitImport nextDepth) push nextCur))
                                  else finalizeError push (eofTokenAt nextCur)
                              else
                                if depth == 0
                                  then
                                    if eqString t ";"
                                      then seq push (drive HdrExplicitBodyStart push nextCur)
                                      else
                                        if eqString t "}"
                                          then seq push (drive HdrAfterExplicitClose push nextCur)
                                          else
                                            if isHeaderImportHeadToken t
                                              then seq push (drive (HdrExplicitImport 0) push nextCur)
                                              else finalizeError push (eofTokenAt nextCur)
                                  else
                                    if elem eqString t [";", "{", "}", "="]
                                      then finalizeError push (eofTokenAt nextCur)
                                      else seq push (drive (HdrExplicitImport depth) push nextCur)
                      HdrAfterExplicitClose ->
                        finalizeError push (eofTokenAt nextCur)
                      HdrImplicitImport indent prevEndLine depth ->
                        let newLine = tokenLine tok > prevEndLine
                            col = tokenColumn tok
                         in if depth == 0 && newLine && col <= indent
                              then
                                if col < indent
                                  then finalizeError push (eofTokenAt nextCur)
                                  else
                                    if eqString t "import"
                                      then seq push (drive (HdrImplicitImport indent (tokenEndLine tok) 0) push nextCur)
                                      else
                                        if eqString t ";"
                                          then seq push (drive (HdrImplicitAfterSemi indent (tokenEndLine tok)) push nextCur)
                                          else stopOrPush revTokens begin tok nextCur push
                              else
                                if eqString t "("
                                  then
                                    let nextDepth = depth + 1
                                     in seq nextDepth (seq push (drive (HdrImplicitImport indent (tokenEndLine tok) nextDepth) push nextCur))
                                  else
                                    if eqString t ")"
                                      then
                                        if depth > 0
                                          then
                                            let nextDepth = depth - 1
                                             in seq nextDepth (seq push (drive (HdrImplicitImport indent (tokenEndLine tok) nextDepth) push nextCur))
                                          else finalizeError push (eofTokenAt nextCur)
                                      else
                                        if depth == 0
                                          then
                                            if eqString t ";"
                                              then seq push (drive (HdrImplicitAfterSemi indent (tokenEndLine tok)) push nextCur)
                                              else
                                                if eqString t "}"
                                                  then finalizeError push (eofTokenAt nextCur)
                                                  else
                                                    if isHeaderImportHeadToken t
                                                      then seq push (drive (HdrImplicitImport indent (tokenEndLine tok) 0) push nextCur)
                                                      else finalizeError push (eofTokenAt nextCur)
                                          else
                                            if elem eqString t [";", "{", "}", "="]
                                              then finalizeError push (eofTokenAt nextCur)
                                              else seq push (drive (HdrImplicitImport indent (tokenEndLine tok) depth) push nextCur)
                      HdrImplicitAfterSemi indent prevEndLine ->
                        let newLine = tokenLine tok > prevEndLine
                         in if newLine && tokenColumn tok < indent
                              then finalizeError push (eofTokenAt nextCur)
                              else
                                if eqString t "import"
                                  then seq push (drive (HdrImplicitImport indent (tokenEndLine tok) 0) push nextCur)
                                  else stopOrPush revTokens begin tok nextCur push
   in drive HdrStart [] prologueEnd

layoutModuleHeaderScanned ::
  SourceSyntax ->
  String ->
  String ->
  [Token] ->
  Token ->
  Either String Scanned
layoutModuleHeaderScanned syntax file source ordered finish =
  let scanned = Scanned ordered finish
   in do
        when
          (isHaskellSurfaceSyntax syntax)
          (validateSurfaceTokens (isMlfHaskellSyntax syntax) file ordered)
        arranged <- layoutTokensUsing syntax (\_ _ -> Right scanned) True file source
        when
          (isHaskellSurfaceSyntax syntax)
          (case arranged of Scanned layoutOrdered _ -> validateArranged (isMlfHaskellSyntax syntax) file [] Nothing layoutOrdered)
        Right arranged

layoutModuleHeaderTokens ::
  Bool ->
  SourceSyntax ->
  String ->
  String ->
  Cursor ->
  Either String HeaderLayoutResult
layoutModuleHeaderTokens isPartial syntax file source prologueEnd =
  case scanModuleHeaderTokens isPartial syntax file source prologueEnd of
    Left err -> Left err
    Right HeaderScanNeedMore -> Right HeaderLayoutNeedMore
    Right (HeaderScanFallbackFull mbHeader) ->
      do
        _ <- scanFullProfileTokens syntax file source
        arranged <- case mbHeader of
          Just (ordered, finish) -> layoutModuleHeaderScanned syntax file source ordered finish
          Nothing -> layoutTokensWithProfile syntax True file source
        Right (HeaderLayoutReady arranged (stringLength source))
    Right (HeaderScanReady ordered finish stopIndex) ->
      case layoutModuleHeaderScanned syntax file source ordered finish of
        Left err -> Left err
        Right arranged -> Right (HeaderLayoutReady arranged stopIndex)
