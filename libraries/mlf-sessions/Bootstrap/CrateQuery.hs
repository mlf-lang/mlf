-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.CrateQuery where

import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactStructure as Structure
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.Data as D
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Desugar as Desugar
import qualified Bootstrap.Host as Host
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.InferenceUnit as Inference
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as Primitive
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as S
import qualified Bootstrap.SourceEquality as SourceEquality
import qualified Bootstrap.SourceInference as Source
import qualified Bootstrap.SourceUnit as Unit
import Bootstrap.Std
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.X.Check as Check
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

-- Length framing and constructor tags preserve the complete lowered syntax.
-- Pretty source text is unsuitable here: annotations, evidence roles, signed
-- zero, quantifier flags and binder scopes are semantic query inputs.
node tag fields = Separate.pack (tag : fields)

list encode values = Separate.pack (map encode values)

optional encode value =
  case value of
    Nothing -> node "none" []
    Just a -> node "some" [encode a]

boolean :: Bool -> String
boolean b = if b then "true" else "false"

encodeKind :: Kind -> String
encodeKind kind = renderFields (kindEncoding kind)

encodeFlag :: Flag -> String
encodeFlag flag =
  case flag of
    Flexible -> "flexible"
    Rigid -> "rigid"

encodeType :: SType -> String
encodeType ty = renderFields (sourceTypeEncoding ty)

encodePredicate :: SPredicate -> String
encodePredicate predicate = renderFields (predicateEncoding predicate)

encodeAnnotation (SAnnotation existential ty) =
  node "annotation" [Separate.pack existential, encodeType ty]

encodeSourceString :: SourceString -> String
encodeSourceString s = case s of
  ScalarString text -> node "scalar-source-string" [text]
  CharString codes -> node "char-source-string" [list showInt codes]

encodeTermRef ref = case ref of
  LocalRef (Binder i _) -> node "binder" [showInt (V.toInt i)]
  LexicalRef n -> node "local" [n]
  DeclRef i _ -> node "decl" [showInt (V.toInt i)]

encodeHookRef ref = case ref of
  LocalRef (Binder i _) -> node "binder" [showInt (V.toInt i)]
  LexicalRef n -> node "local" [n]
  DeclRef i hint -> node "decl" [showInt (V.toInt i), hint]

encodeScopes ids = list (compose showInt V.toInt) ids

encodePattern :: SPattern -> String
encodePattern pattern =
  case pattern of
    SLocalConstructorPattern n fields -> encodePattern (SConstructorPattern n (map (mapOptional binderSpelling) fields))
    SConstructorPattern n names ->
      node "constructor-pattern" [n, list (optional id) names]
    SLocalAsPattern binder inner -> encodePattern (SAsPattern (binderSpelling binder) inner)
    SLocalVariablePattern binder -> encodePattern (SDefaultPattern (Just (binderSpelling binder)))
    SDefaultPattern name -> node "default-pattern" [optional id name]
    SNestedPattern n patterns ->
      node "nested-pattern" [n, list encodePattern patterns]
    SAnnotatedPattern n a -> node "annotated-pattern" [n, encodeAnnotation a]
    SLocalAnnotatedPattern binder a -> encodePattern (SAnnotatedPattern (binderSpelling binder) a)
    SIntPattern n -> node "integer-pattern" [showInt n]
    SAsPattern n pattern -> node "as-pattern" [n, encodePattern pattern]
    SLazyPattern pattern -> node "lazy-pattern" [encodePattern pattern]
    SStringPattern s -> node "string-pattern" [s]
    SIndexedStringPattern s equal conversion ->
      node
        "indexed-string-pattern"
        [encodeSourceString s, encodeHookRef equal, encodeHookRef conversion]
    SOverloadedStringPattern s equal fromString ->
      node "overloaded-string-pattern" [encodeSourceString s, equal, fromString]
    SBoolPattern b -> node "boolean-pattern" [boolean b]
    SInfixPatternChain first items ->
      node "infix-pattern-chain" [encodePattern first, list (\(op, p) -> node "infix-pat-item" [op, encodePattern p]) items]
    SRecordPattern con fields ->
      node "record-pattern" [con, list (\(f, p) -> node "record-pat-field" [f, encodePattern p]) fields]

encodeFixity :: Fixity -> String
encodeFixity fixity = case fixity of
  InfixLeft p -> node "infixl" [showInt p]
  InfixRight p -> node "infixr" [showInt p]
  InfixNone p -> node "infix" [showInt p]

encodeFixityDecl :: FixityDecl -> String
encodeFixityDecl (FixityDecl fixity ops) = node "fixity-decl" [encodeFixity fixity, list id ops]

encodeInfixItem :: SInfixItem -> String
encodeInfixItem (SInfixItem op isCon span) =
  node "infix-item" [op, boolean isCon, optional encodeSourceSpan span]

encodeRole :: EvidenceRole -> String
encodeRole role =
  case role of
    GivenEvidence -> "given"
    SuperclassEvidence -> "superclass"
    InstanceEvidence -> "instance"

encodeCandidate (role, name) = node (encodeRole role) [name]

encodeSourceSpan (SourceSpan packageName moduleName file startLine startColumn endLine endColumn) =
  node
    "source-span"
    [packageName, moduleName, file, showInt startLine, showInt startColumn, showInt endLine, showInt endColumn]

evidenceCandidateString :: TermRef -> String
evidenceCandidateString ref = case ref of
  LexicalRef name -> name
  DeclRef i _ -> "decl:" ++ showInt (V.toInt i)
  LocalRef (Binder _ hint) -> "free-local:" ++ hint

evidenceCandidateRow :: (EvidenceRole, TermRef) -> (EvidenceRole, String)
evidenceCandidateRow (role, ref) = (role, evidenceCandidateString ref)

encodeExpression :: SExpr -> String
encodeExpression expression = renderFields (expressionFields expression)

expressionFields expression =
  let form = frameNode
      leaf = fieldText
      nested = expressionFields
   in case expression of
        SLocalRec _ _ -> nested (Desugar.namedLocalFunction expression)
        SLocalLambda _ _ _ -> nested (Desugar.namedLocalFunction expression)
        SLocalLet _ _ _ -> nested (Desugar.namedLocalFunction expression)
        SLocalUse (Binder _ hint) -> form "free-local" [leaf hint]
        SGlobal i _ -> form "decl" [leaf (showInt (V.toInt i))]
        SGivenScope names body -> case body of
          SWantedScope d base ->
            if validModuleEvidence base
              then nested (SWantedRefs d (wantedScopeRefs names base))
              else form "given-scope" [leaf (list id names), nested body]
          _ -> form "given-scope" [leaf (list id names), nested body]
        SWantedScope d base@(CandidateEnvironment _ refs) ->
          if validModuleEvidence base
            then nested (SWantedRefs d (wantedScopeRefs [] base))
            else
              form
                "invalid-wanted-scope"
                [ leaf d,
                  leaf (list (\(role, ref) -> node (encodeRole role) [encodeTermRef ref]) refs)
                ]
        SDeclScope ids body -> form "declaration-scope" [leaf (encodeScopes ids), nested body]
        SWantedRefs dictionary refs ->
          form
            "wanted-refs"
            [leaf dictionary, leaf (list (compose encodeCandidate evidenceCandidateRow) refs)]
        SVar n -> form "variable" [leaf n]
        SConstructor n -> form "constructor" [leaf n]
        SLam n annotation body -> form "lambda" [leaf n, leaf (optional encodeAnnotation annotation), nested body]
        SBindDictionaries names body -> form "bind-dictionaries" [leaf (list id names), nested body]
        SApp a b -> form "apply" [nested a, nested b]
        SApplyDictionaries f names -> form "apply-dictionaries" [leaf (encodeTermRef f), leaf (list id names)]
        SLet n a b -> form "let" [leaf n, nested a, nested b]
        SAnn a annotation -> form "annotate" [nested a, leaf (encodeAnnotation annotation)]
        SSignature a annotation -> form "signature" [nested a, leaf (encodeAnnotation annotation)]
        SIntLit n -> form "integer" [leaf (showInt n)]
        SDoubleLit n -> form "double-bits" [leaf (showInt (doubleToBits n))]
        SBoolLit b -> form "boolean" [leaf (boolean b)]
        SStringLit s -> form "string" [leaf s]
        SPrimitive p -> form "primitive" [leaf (Primitive.primitiveName p)]
        SCase a branches ->
          if Desugar.hasLocalPattern branches
            then nested (Desugar.namedLocalFunction expression)
            else form "case" [nested a, leaf (list encodeAlternative branches)]
        SSourceDefinition body -> form "source-definition" [nested body]
        SCallSite label span body ->
          form "call-site" [leaf label, leaf (encodeSourceSpan span), nested body]
        SSharedBind pattern action continuation bindMethod failure ->
          if Desugar.hasPatternSlots pattern
            then nested (Desugar.namedLocalFunction expression)
            else form "shared-bind" [leaf (encodePattern pattern), nested action, nested continuation, nested bindMethod, nested failure]
        SDo statements body ->
          if Desugar.hasLocalDo statements
            then nested (Desugar.namedLocalFunction expression)
            else form "do" [leaf (list encodeStatement statements), nested body]
        SEquations rows -> if Desugar.hasEquationBinders rows then nested (Desugar.namedLocalFunction expression) else form "equations" [leaf (list encodeEquation rows)]
        SLetRec definitions body -> form "letrec" [leaf (list encodeRecursive definitions), nested body]
        SWanted dictionary candidates -> form "wanted" [leaf dictionary, leaf (list encodeCandidate candidates)]
        SChecked ty body -> form "checked" [leaf (encodeType ty), nested body]
        SInfixChain first items ->
          form
            "infix-chain"
            [nested first, leaf (list (\(op, rhs) -> node "infix-rhs" [encodeInfixItem op, encodeExpression rhs]) items)]
        SLeftSection e op -> form "left-section" [nested e, leaf (encodeInfixItem op)]
        SRightSection op e -> form "right-section" [leaf (encodeInfixItem op), nested e]
        SUnaryNeg e -> form "unary-neg" [nested e]
        SRecordConstruct con fields ->
          form
            "record-construct"
            [leaf con, leaf (list (\(f, e) -> node "record-field" [f, encodeExpression e]) fields)]
        SRecordUpdate e fields ->
          form
            "record-update"
            [nested e, leaf (list (\(f, v) -> node "record-field" [f, encodeExpression v]) fields)]
        SGuard cond body fallback -> form "guard" [nested cond, nested body, nested fallback]
        SGuardFail -> form "guard-fail" []
        SFixityScope fixities body -> form "fixity-scope" [leaf (list encodeFixityDecl fixities), nested body]

encodeAlternative :: SAlternative -> String
encodeAlternative (SAlternative pattern body) =
  node "alternative" [encodePattern pattern, encodeExpression body]

encodeEquation :: ([SPattern], SExpr) -> String
encodeEquation (patterns, body) =
  node "equation" [list encodePattern patterns, encodeExpression body]

encodeRecursive :: (String, RecursiveMode, SExpr) -> String
encodeRecursive (n, mode, body) =
  case mode of
    InferRecursive -> node "recursive-infer" [n, encodeExpression body]
    -- Preserve the signed representation used by existing query keys.
    CheckRecursive annotation ->
      node
        "recursive"
        [n, encodeAnnotation annotation, encodeExpression body]

encodeStatement :: SStatement -> String
encodeStatement statement =
  case statement of
    SDoBind pattern body ->
      node "do-bind" [encodePattern pattern, encodeExpression body]
    SDoThen body -> node "do-then" [encodeExpression body]
    SDoLet n annotation body ->
      node
        "do-let"
        [n, optional encodeAnnotation annotation, encodeExpression body]
    SDoLetRec definitions -> node "do-letrec" [list encodeRecursive definitions]

encodeMember (n, annotation, body) =
  node
    "member"
    [n, optional encodeAnnotation annotation, encodeExpression body]

-- A form starts with its constructor and contiguous scalar fields.
-- They can be packed as one header without visiting or copying any
-- nested syntax. Ordinary encoders above remain independent oracles.
data SourceKey
  = KeyText String
  | KeyFields [SourceKey]
  | KeyForm [String] [SourceKey]
  | KeyScope [(EvidenceRole, String)]
  | KeyOwnedScope ScopeOwner [String] [(EvidenceRole, String)]

keyNode :: String -> [SourceKey] -> SourceKey
keyNode tag fields = KeyForm [tag] fields

keyList :: forall a. (a -> SourceKey) -> [a] -> SourceKey
keyList encode values = KeyFields (map encode values)

inlineScopeKey :: [(EvidenceRole, String)] -> SourceKey
inlineScopeKey candidates = keyList (\candidate -> KeyText (encodeCandidate candidate)) candidates

renderInlineScope :: [(EvidenceRole, String)] -> String
renderInlineScope candidates = Separate.pack (map encodeCandidate candidates)

expressionKey :: ([(EvidenceRole, String)] -> SourceKey) -> SExpr -> SourceKey
expressionKey = expressionKeyWith False

expressionKeyWith projected scope expression =
  let child = expressionKeyWith projected scope
   in case expression of
        SGivenScope names inner -> case inner of
          SWantedScope d base@(CandidateEnvironment owner refs) ->
            if validModuleEvidence base
              then
                if projected
                  then KeyForm ["wanted-refs", d] [KeyOwnedScope owner names (map evidenceCandidateRow refs)]
                  else child (SWantedRefs d (wantedScopeRefs names base))
              else keyNode "given-scope" [keyList KeyText names, child inner]
          _ -> keyNode "given-scope" [keyList KeyText names, child inner]
        SWantedScope d base@(CandidateEnvironment owner refs) ->
          if validModuleEvidence base
            then
              if projected
                then KeyForm ["wanted-refs", d] [KeyOwnedScope owner [] (map evidenceCandidateRow refs)]
                else child (SWantedRefs d (wantedScopeRefs [] base))
            else
              KeyForm
                ["invalid-wanted-scope", d]
                [keyList (\(role, ref) -> KeyForm [encodeRole role, encodeTermRef ref] []) refs]
        SLocalRec _ _ -> child (Desugar.namedLocalFunction expression)
        SLocalLambda _ _ _ -> child (Desugar.namedLocalFunction expression)
        SLocalLet _ _ _ -> child (Desugar.namedLocalFunction expression)
        SLocalUse (Binder _ hint) -> KeyForm ["free-local", hint] []
        SGlobal i _ -> KeyForm ["decl", showInt (V.toInt i)] []
        SDeclScope ids body -> KeyForm ["declaration-scope", encodeScopes ids] [child body]
        SWantedRefs dictionary refs ->
          KeyForm ["wanted-refs", dictionary] [scope (map evidenceCandidateRow refs)]
        SVar n -> KeyForm ["variable", n] []
        SConstructor n -> KeyForm ["constructor", n] []
        SLam n annotation body ->
          KeyForm ["lambda", n, optional encodeAnnotation annotation] [child body]
        SBindDictionaries names body -> keyNode "bind-dictionaries" [keyList KeyText names, child body]
        SApp a b -> keyNode "apply" [child a, child b]
        SApplyDictionaries f names -> KeyForm ["apply-dictionaries", encodeTermRef f] [keyList KeyText names]
        SLet n a b -> KeyForm ["let", n] [child a, child b]
        SAnn a annotation -> keyNode "annotate" [child a, KeyText (encodeAnnotation annotation)]
        SSignature a annotation -> keyNode "signature" [child a, KeyText (encodeAnnotation annotation)]
        SIntLit n -> KeyForm ["integer", showInt n] []
        SDoubleLit n -> KeyForm ["double-bits", showInt (doubleToBits n)] []
        SBoolLit b -> KeyForm ["boolean", boolean b] []
        SStringLit s -> KeyForm ["string", s] []
        SPrimitive p -> KeyForm ["primitive", Primitive.primitiveName p] []
        SCase a branches ->
          if Desugar.hasLocalPattern branches
            then child (Desugar.namedLocalFunction expression)
            else keyNode "case" [child a, keyList (alternativeKey child) branches]
        SSourceDefinition body -> keyNode "source-definition" [child body]
        SCallSite label span body -> KeyForm ["call-site", label, encodeSourceSpan span] [child body]
        SSharedBind pattern action continuation bindMethod failure ->
          if Desugar.hasPatternSlots pattern
            then child (Desugar.namedLocalFunction expression)
            else
              KeyForm ["shared-bind", encodePattern pattern] [child action, child continuation, child bindMethod, child failure]
        SDo statements body ->
          if Desugar.hasLocalDo statements
            then child (Desugar.namedLocalFunction expression)
            else keyNode "do" [keyList (statementKey child) statements, child body]
        SEquations rows -> if Desugar.hasEquationBinders rows then child (Desugar.namedLocalFunction expression) else keyNode "equations" [keyList (equationKey child) rows]
        SLetRec definitions body -> keyNode "letrec" [keyList (recursiveKey child) definitions, child body]
        SWanted dictionary candidates -> KeyForm ["wanted", dictionary] [scope candidates]
        SChecked ty body -> KeyForm ["checked", encodeType ty] [child body]
        SInfixChain first items ->
          keyNode
            "infix-chain"
            [child first, keyList (\(op, rhs) -> KeyForm ["infix-rhs", encodeInfixItem op] [child rhs]) items]
        SLeftSection e op -> keyNode "left-section" [child e, KeyText (encodeInfixItem op)]
        SRightSection op e -> KeyForm ["right-section", encodeInfixItem op] [child e]
        SUnaryNeg e -> keyNode "unary-neg" [child e]
        SRecordConstruct con fields ->
          KeyForm ["record-construct", con] [keyList (\(f, e) -> KeyForm ["record-field", f] [child e]) fields]
        SRecordUpdate e fields ->
          keyNode
            "record-update"
            [child e, keyList (\(f, v) -> KeyForm ["record-field", f] [child v]) fields]
        SGuard cond body fallback -> keyNode "guard" [child cond, child body, child fallback]
        SGuardFail -> keyNode "guard-fail" []
        SFixityScope fixities body -> KeyForm ["fixity-scope", list encodeFixityDecl fixities] [child body]

alternativeKey child (SAlternative pattern body) =
  KeyForm ["alternative", encodePattern pattern] [child body]

equationKey child (patterns, body) =
  KeyForm ["equation", list encodePattern patterns] [child body]

recursiveKey child (name, mode, body) = case mode of
  InferRecursive -> KeyForm ["recursive-infer", name] [child body]
  CheckRecursive annotation ->
    KeyForm ["recursive", name, encodeAnnotation annotation] [child body]

statementKey child statement = case statement of
  SDoBind pattern body -> KeyForm ["do-bind", encodePattern pattern] [child body]
  SDoThen body -> keyNode "do-then" [child body]
  SDoLet name annotation body ->
    KeyForm ["do-let", name, optional encodeAnnotation annotation] [child body]
  SDoLetRec definitions -> keyNode "do-letrec" [keyList (recursiveKey child) definitions]

memberKey ::
  ([(EvidenceRole, String)] -> SourceKey) ->
  (String, Maybe SAnnotation, SExpr) ->
  SourceKey
memberKey = memberKeyWith False

memberKeyWith projected scope (name, annotation, body) =
  KeyForm ["member", name, optional encodeAnnotation annotation] [expressionKeyWith projected scope body]

compareCandidateScopes :: [(EvidenceRole, String)] -> [(EvidenceRole, String)] -> Int
compareCandidateScopes left right = case left of
  [] -> if null right then 0 else 0 - 1
  (role, name) : rest -> case right of
    [] -> 1
    (otherRole, otherName) : following ->
      let roleOrder = compareString (encodeRole role) (encodeRole otherRole)
          nameOrder = compareString name otherName
       in if roleOrder /= 0
            then roleOrder
            else
              if nameOrder /= 0
                then nameOrder
                else compareCandidateScopes rest following

framedPrefixTable :: V.IndexVec Int String
framedPrefixTable = V.fromList (map (\n -> showInt n ++ ":") (range 0 2047))

framedPrefix :: Int -> String
framedPrefix n =
  if n >= 0 && n < 2048
    then V.at framedPrefixTable (V.fromInt n)
    else showInt n ++ ":"

data ScopeWork
  = ScopeWorkDone
  | ScopeWorkOne SourceKey ScopeWork
  | ScopeWorkList [SourceKey] ScopeWork

keyScopes :: SourceKey -> Set [(EvidenceRole, String)] -> Set [(EvidenceRole, String)]
keyScopes root initial =
  let go known work = case work of
        ScopeWorkDone -> known
        ScopeWorkOne key rest -> case key of
          KeyText _ -> go known rest
          KeyScope candidates ->
            let next = S.insert compareCandidateScopes candidates known
             in seq next (go next rest)
          KeyOwnedScope _ givens base ->
            let next = S.insert compareCandidateScopes (givenCandidates givens base) known
             in seq next (go next rest)
          KeyFields fields -> go known (ScopeWorkList fields rest)
          KeyForm _ fields -> go known (ScopeWorkList fields rest)
        ScopeWorkList fields rest -> case fields of
          [] -> go known rest
          -- Pop empty tails here, not through a deferred test per ancestor.
          -- The next sibling must remain lazy until the child is visited.
          field : more -> go known (ScopeWorkOne field (ScopeWorkList more rest))
   in go initial (ScopeWorkOne root ScopeWorkDone)

-- A frame keeps only its pending siblings and the chunks already written,
-- in reverse order. A nested field adds a prefix without copying its body.
-- Emitting a wide frame walks its siblings in tail position. A nested
-- frame is delayed behind its prefix, even down a deep application spine.
data KeyChunks
  = NoChunks
  | HeaderChunk String
  | TextChunk String String KeyChunks
  | ChildChunks String KeyChunks KeyChunks

prependChunks chunks rest = case chunks of
  NoChunks -> rest
  HeaderChunk header -> header : rest
  TextChunk prefix text earlier -> prependChunks earlier (prefix : text : rest)
  ChildChunks prefix children earlier -> prependChunks earlier (prefix : prependChunks children rest)

data KeyParent
  = KeyRoot
  | KeyParent !Int KeyChunks [SourceKey] KeyParent

-- The source-query table is sorted, whereas a spilled Prepared field
-- numbers exact candidate lists in first-use order. Inline and spilled
-- scopes can also use an admitted owner paired with its lexical givens.
data ScopeFormat
  = SortedScopes (Map [(EvidenceRole, String)] Int)
  | InlineScopes (Map [(EvidenceRole, String)] String)
  | FirstScopes (Map [(EvidenceRole, String)] String) [String]

scopeField candidates format = case format of
  SortedScopes indices -> case M.lookup compareCandidateScopes candidates indices of
    Just index -> (showInt index, format)
    Nothing -> panic "query key scope missing from its own inventory"
  InlineScopes table -> case M.lookup compareCandidateScopes candidates table of
    Just text -> (text, format)
    Nothing ->
      let text = renderInlineScope candidates
          updated = M.insert compareCandidateScopes candidates text table
       in seq text (seq updated (text, InlineScopes updated))
  FirstScopes table rows -> case M.lookup compareCandidateScopes candidates table of
    Just index -> (index, format)
    Nothing ->
      let index = showInt (M.size table)
          text = renderInlineScope candidates
          updated = M.insert compareCandidateScopes candidates index table
       in seq text (seq updated (index, FirstScopes updated (text : rows)))

givenCandidates givens base = append (map (\n -> (GivenEvidence, n)) givens) base

-- Count UTF-8 bytes against the field budget, but use Unicode scalar
-- counts in the wire prefixes. Consume fields from the left, including
-- when replaying an oversized field with the F6 scope table.
writeSourceKey :: Int -> ScopeFormat -> SourceKey -> Maybe String
writeSourceKey limit initial root =
  let -- Reject a short header before demanding its next scalar.
      headerBudget budget texts = case texts of
        [] -> budget
        text : rest ->
          let left = budget - stringUtf8Length text
              cost = stringLength (framedPrefix (stringLength text))
           in if left < cost then 0 - 1 else headerBudget (left - cost) rest
      enter key budget format owners parent = case key of
        KeyFields fields -> children fields 0 NoChunks budget format owners parent
        KeyForm texts fields ->
          let header = Separate.pack texts
              left = headerBudget budget texts
           in if left < 0
                then Nothing
                else children fields (stringLength header) (HeaderChunk header) left format owners parent
        KeyText text -> leaf text budget format owners parent
        KeyScope candidates -> case scopeField candidates format of
          (text, next) -> leaf text budget next owners parent
        KeyOwnedScope owner givens base -> case format of
          SortedScopes _ -> enter (KeyScope (givenCandidates givens base)) budget format owners parent
          _ ->
            let previous = fromMaybe M.empty (Dependency.lookupScopeOwner owner owners)
                compareNames = compareList compareString
             in case M.lookup compareNames givens previous of
                  Just text -> leaf text budget format owners parent
                  Nothing ->
                    let candidates = givenCandidates givens base
                        field = case format of
                          InlineScopes _ -> (renderInlineScope candidates, format)
                          _ -> scopeField candidates format
                     in case field of
                          (text, next) ->
                            let seen = Dependency.insertScopeOwner owner (M.insert compareNames givens text previous) owners
                             in seq text (seq seen (leaf text budget next seen parent))
      leaf text budget format owners parent =
        let bytes = stringUtf8Length text
         in if bytes > budget
              then Nothing
              else case parent of
                KeyRoot -> finish text format
                KeyParent size chunks more up ->
                  let width = stringLength text
                      prefix = framedPrefix width
                      cost = stringLength prefix
                      left = budget - bytes - cost
                   in if left < 0
                        then Nothing
                        else children more (size + width + cost) (TextChunk prefix text chunks) left format owners up
      children fields size chunks budget format owners parent =
        seq
          size
          ( case fields of
              child : more -> enter child budget format owners (KeyParent size chunks more parent)
              [] -> case parent of
                KeyRoot -> finish (concatStringList (prependChunks chunks [])) format
                KeyParent before earlier more up ->
                  let prefix = framedPrefix size
                      cost = stringLength prefix
                      left = budget - cost
                   in if left < 0
                        then Nothing
                        else children more (before + size + cost) (ChildChunks prefix chunks earlier) left format owners up
          )
      finish text format = case format of
        FirstScopes _ rows -> Just ("F6" ++ Separate.pack [text, Separate.pack (reverse rows)])
        _ -> Just text
   in if limit < 0 then Nothing else enter root limit initial emptyScopeOwnerTable KeyRoot

unboundedSourceKey format key = case writeSourceKey 9223372036854775807 format key of
  Nothing -> panic "query key exceeds address space"
  Just text -> text

renderKey :: Map [(EvidenceRole, String)] Int -> SourceKey -> String
renderKey scopes = unboundedSourceKey (SortedScopes scopes)

-- Pool exact ordered (role, canonical binding) lists, not just class names
-- or hashes. The table is itself part of the authenticated query key. No
-- candidate is removed, reordered, or selected here, and no inference or
-- checked-object admission path consumes these references as authority.
pooledSourceKey :: [SourceKey] -> String
pooledSourceKey fields =
  let candidates = S.toList (keyScopes (KeyFields fields) S.empty)
      scopes = M.fromList compareCandidateScopes (zip candidates (range 0 (length candidates - 1)))
      table = keyList inlineScopeKey candidates
   in renderKey scopes (KeyFields (snoc fields table))

frameKeyFast :: Int -> SourceKey -> Maybe String
frameKeyFast limit = writeSourceKey limit (InlineScopes M.empty)

preparedKeyField :: Int -> SourceKey -> String
preparedKeyField limit key = case frameKeyFast limit key of
  Just text -> text
  Nothing -> unboundedSourceKey (FirstScopes M.empty []) key

encodeField :: Field -> String
encodeField field =
  case field of
    Parameter n -> node "parameter" [n]
    Function a b -> node "function-field" [encodeField a, encodeField b]
    Applied n args -> node "applied-field" [n, list encodeField args]
    Application a b -> node "application-field" [encodeField a, encodeField b]
    Quantified n k body ->
      node "quantified-field" [n, encodeKind k, encodeField body]

encodeConstructor (ConstructorDecl n fields) =
  node "constructor" [n, list encodeField fields]

canonicalField :: Map String String -> Int -> Field -> Field
canonicalField env depth field =
  case field of
    Parameter n -> Parameter (canonicalLexical env n)
    Function a b -> Function (canonicalField env depth a) (canonicalField env depth b)
    Applied n args -> Applied n (map (canonicalField env depth) args)
    Application a b ->
      let f = canonicalField env depth a
       in let argument = canonicalField env depth b
           in case f of
                Applied n args -> Applied n (snoc args argument)
                _ -> Application f argument
    Quantified n kind body ->
      Quantified
        ("type:" ++ showInt depth)
        kind
        ( canonicalField
            (M.insert compareString n ("type:" ++ showInt depth) env)
            (depth + 1)
            body
        )

encodeDatatype declaration =
  let parameters = D.datatypeBinders declaration
   in let scope = canonicalScope "type:" M.empty 0 (map fst parameters)
       in let constructors =
                map
                  ( \(ConstructorDecl n fields) ->
                      ConstructorDecl n (map (canonicalField scope (length parameters)) fields)
                  )
                  (D.datatypeConstructors declaration)
           in node
                "data"
                [ D.datatypeName declaration,
                  list
                    ( \(n, k) ->
                        node "parameter" [canonicalLexical scope n, encodeKind k]
                    )
                    parameters,
                  list encodeConstructor constructors
                ]

-- Wire dictionary for the short v7 tag. Its meaning is fixed independently
-- of the running compiler's declarations. Do not use D's builtin builders
-- here: changing a builder must not also change the meaning of stored keys.
v7BuiltinDictionary :: [DataDecl]
v7BuiltinDictionary =
  let product = \name parameters fields -> DataDecl name parameters [ConstructorDecl name fields]
      tuple = \arity ->
        let name = "(" ++ concatStringList (replicate (arity - 1) ",") ++ ")"
            parameters = map (\i -> "a" ++ showInt i) (range 1 arity)
         in product name parameters (map Parameter parameters)
      listData =
        DataDecl
          "[]"
          ["a"]
          [ ConstructorDecl "[]" [],
            ConstructorDecl ":" [Parameter "a", Applied "[]" [Parameter "a"]]
          ]
      frame =
        product
          "MLFStackFrame"
          []
          (append (replicate 4 (Applied "String" [])) (replicate 4 (Applied "Int" [])))
      evidence = product "MLFStackEvidence" [] [Applied "MLFCallStack" []]
   in append
        [product "MLFLegacyUnit" [] [], product "()" [] [], listData]
        (append (map tuple (range 2 4)) (append [frame, evidence] (map tuple (range 5 64))))

-- The escape preserves even binder spellings, the declaration variant and
-- constructor order. It has disjoint framing from the fixed dictionary tag.
literalBuiltin :: DataDecl -> String
literalBuiltin declaration = case declaration of
  DataDecl name parameters constructors ->
    node "data" [name, Separate.pack parameters, list encodeConstructor constructors]
  DataDeclK name parameters constructors ->
    node
      "kinded-data"
      [ name,
        list (\(n, k) -> Separate.pack [n, encodeKind k]) parameters,
        list encodeConstructor constructors
      ]

sourceFormatFor :: [DataDecl] -> String
sourceFormatFor builtins =
  let tag = "MLF-SOURCE-CRATE-QUERY-7"
   in if eqList SourceEquality.eqDataDecl builtins v7BuiltinDictionary
        then tag
        else node tag [list literalBuiltin builtins]

sourceQueryFormat :: String
sourceQueryFormat = sourceFormatFor D.builtinDeclarations

-- In v7 only user declarations are projected into the shared carrier. The
-- builtin identity stays in the record's format field beside compilerHash.
encodeSourceDatatypes :: [DataDecl] -> String
encodeSourceDatatypes = list encodeDatatype

data QueryDatatypeEncoding = QueryDatatypeEncoding DataDecl String

data SourceEncodings
  = SourceEncodings
      Separate.DatatypeEncodings
      (Map String [QueryDatatypeEncoding])

prepareSourceEncodings :: [DataDecl] -> SourceEncodings
prepareSourceEncodings declarations =
  SourceEncodings
    (Separate.prepareDatatypeEncodings declarations)
    ( M.fromListWith
        compareString
        append
        ( map
            (\d -> (D.datatypeName d, [QueryDatatypeEncoding d (encodeDatatype d)]))
            declarations
        )
    )

findQueryDatatypeEncoding :: DataDecl -> [QueryDatatypeEncoding] -> String
findQueryDatatypeEncoding declaration entries = case entries of
  [] -> encodeDatatype declaration
  QueryDatatypeEncoding original text : rest ->
    if SourceEquality.eqDataDecl declaration original
      then text
      else findQueryDatatypeEncoding declaration rest

encodeSourceDatatypesWithPool :: SourceEncodings -> [DataDecl] -> String
encodeSourceDatatypesWithPool (SourceEncodings _ entries) declarations =
  list
    ( \d ->
        findQueryDatatypeEncoding
          d
          (M.findWithDefault compareString [] (D.datatypeName d) entries)
    )
    declarations

-- File-owned, finite declarations only. Keep one complete context; a miss
-- uses the original encoder, including its duplicate-name/layout fallback.
data DatatypeContextEncoding = DatatypeContextEncoding [DataDecl] String

emptyDatatypeContextEncoding :: SourceEncodings -> DatatypeContextEncoding
emptyDatatypeContextEncoding pool =
  DatatypeContextEncoding
    []
    (encodeSourceDatatypesWithPool pool [])

reuseDatatypeContext ::
  SourceEncodings ->
  DatatypeContextEncoding ->
  [DataDecl] ->
  (String, DatatypeContextEncoding)
reuseDatatypeContext pool (DatatypeContextEncoding original encoded) declarations =
  let text =
        if eqList SourceEquality.eqDataDecl original declarations
          then encoded
          else encodeSourceDatatypesWithPool pool declarations
   in (text, DatatypeContextEncoding declarations text)

encodeXType :: XType -> String
encodeXType ty = renderFields (typeEncoding ty)

renderFields encoded = case encoded of
  FieldEncoding _ chunks -> concatStringList (chunks [])

-- Frame every field with its scalar length, then join the chunks once.
-- Nested bounds contribute their bytes only to the final string.
data FieldEncoding = FieldEncoding Int ([String] -> [String])

fieldText value = FieldEncoding (stringLength value) (value :)

frameFields =
  let -- Authenticate this field's payload before inspecting the following
      -- field, matching packStringFields' first-error order on partial input.
      framed (FieldEncoding size chunks) rest =
        seq
          size
          ( case rest of
              FieldEncoding n remaining ->
                let count = showInt size
                 in FieldEncoding
                      (stringLength count + 1 + size + n)
                      (\tail -> count : ":" : chunks (remaining tail))
          )
   in foldr framed (FieldEncoding 0 (\tail -> tail))

frameNode tag fields = frameFields (fieldText tag : fields)

-- Keep source types, predicates and kinds in the same length-carrying
-- builder until the outermost field is rendered. Framing still counts
-- Unicode scalars and preserves every legacy tag and ordered field.
kindEncoding kind = case kind of
  Star -> frameNode "star" []
  KArrow a b -> frameNode "kind-arrow" [kindEncoding a, kindEncoding b]

sourceTypeEncoding ty =
  let text = fieldText
      form = frameNode
      encoded = sourceTypeEncoding
   in case ty of
        STVar n -> form "variable" [text n]
        SBottom -> form "bottom" []
        SBottomKind k -> form "bottom-kind" [kindEncoding k]
        SArrow a b -> form "arrow" [encoded a, encoded b]
        SCon n args -> form "constructor" [text n, frameFields (map encoded args)]
        STypeApp f a -> form "application" [encoded f, encoded a]
        SForall flag n bound body ->
          form
            "forall"
            [text (encodeFlag flag), text n, encoded bound, encoded body]
        SQualified predicates body ->
          form
            "qualified"
            [frameFields (map predicateEncoding predicates), encoded body]

predicateEncoding pred = case pred of
  SPredicate n args ->
    frameNode
      "predicate"
      [fieldText n, frameFields (map sourceTypeEncoding args)]
  SQuantifiedPredicate vars ctx n args ->
    frameNode
      "quantified-predicate"
      [ frameFields
          ( map
              ( \(v, mk) ->
                  frameNode
                    "binder"
                    ( case mk of
                        Nothing -> [fieldText v]
                        Just k -> [fieldText v, kindEncoding k]
                    )
              )
              vars
          ),
        frameFields (map predicateEncoding ctx),
        fieldText n,
        frameFields (map sourceTypeEncoding args)
      ]

typeEncoding ty =
  let text = fieldText
      form = frameNode
      encoded = typeEncoding
   in case ty of
        XVar (XTyVar n) -> form "variable" [text (showInt n)]
        XBot -> form "bottom" []
        XBotKind k -> form "bottom-kind" [kindEncoding k]
        XArrow a b -> form "arrow" [encoded a, encoded b]
        XCon n args -> form "constructor" [text n, frameFields (map encoded args)]
        XApply a b -> form "application" [encoded a, encoded b]
        XForall (XTyVar n) bound body -> form "forall" [text (showInt n), encoded bound, encoded body]

normalizeXType :: XType -> XType
normalizeXType ty =
  case ty of
    XBotKind Star -> XBot
    XArrow a b -> XArrow (normalizeXType a) (normalizeXType b)
    XCon n args -> XCon n (map normalizeXType args)
    XApply f a -> T.apply (normalizeXType f) (normalizeXType a)
    XForall n bound body -> XForall n (normalizeXType bound) (normalizeXType body)
    _ -> ty

encodeBinding (n, ty) =
  node "binding" [n, encodeXType (Separate.normalType (normalizeXType ty))]

-- Local names are alpha-normalized independently for each declaration. Free
-- symbols use a disjoint tagged namespace, so a user's spelling can never
-- collide with a canonical local binder. Evidence candidates share that
-- lexical environment, including given dictionaries introduced by lowering.
canonicalLexical env name =
  M.findWithDefault compareString ("global:" ++ name) name env

canonicalReference env name =
  if Separate.managedIntrinsicName name
    then name
    else canonicalLexical env name

canonicalScope prefix env depth names =
  foldlStrict
    ( \scope entry ->
        case entry of
          (position, name) -> M.insert compareString name (prefix ++ showInt position) scope
    )
    env
    (zip (range depth ((depth + length names) - 1)) names)

canonicalTypeIn :: Map String String -> Int -> SType -> SType
canonicalTypeIn env depth ty =
  case ty of
    STVar n -> STVar (canonicalLexical env n)
    SArrow a b -> SArrow (canonicalTypeIn env depth a) (canonicalTypeIn env depth b)
    SCon n args -> SCon n (map (canonicalTypeIn env depth) args)
    STypeApp a b -> STypeApp (canonicalTypeIn env depth a) (canonicalTypeIn env depth b)
    SForall flag n bound body ->
      SForall
        flag
        ("type:" ++ showInt depth)
        (canonicalTypeIn env depth bound)
        ( canonicalTypeIn
            (M.insert compareString n ("type:" ++ showInt depth) env)
            (depth + 1)
            body
        )
    SQualified predicates body ->
      SQualified (map (canonicalPredicate env depth) predicates) (canonicalTypeIn env depth body)
    _ -> ty

canonicalPredicate :: Map String String -> Int -> SPredicate -> SPredicate
canonicalPredicate env depth pred = case pred of
  SPredicate n args ->
    SPredicate n (map (canonicalTypeIn env depth) args)
  SQuantifiedPredicate vars ctx n args ->
    let indexed =
          if null vars
            then []
            else zip (range depth ((depth + length vars) - 1)) vars
        scope =
          foldlStrict
            ( \s entry ->
                case entry of
                  (pos, (v, _)) -> M.insert compareString v ("type:" ++ showInt pos) s
            )
            env
            indexed
        nextDepth = depth + length vars
        vars' =
          map
            ( \entry ->
                case entry of
                  (pos, (_, mk)) -> ("type:" ++ showInt pos, mk)
            )
            indexed
     in SQuantifiedPredicate
          vars'
          (map (canonicalPredicate scope nextDepth) ctx)
          n
          (map (canonicalTypeIn scope nextDepth) args)

canonicalAnnotation env depth (SAnnotation names ty) =
  let scope = canonicalScope "type:" env depth names
   in SAnnotation
        (map (canonicalLexical scope) names)
        (canonicalTypeIn scope (depth + length names) ty)

leadingTypes = leadingSignatureVariables

smallOrdinalTokens :: V.IndexVec Declaration String
smallOrdinalTokens = V.fromList (map (\i -> "ref:" ++ showInt i) (range 0 255))

ordinalToken i =
  let slot = V.toInt i
   in if slot >= 0 && slot < 256
        then V.at smallOrdinalTokens i
        else "ref:" ++ showInt slot

canonicalEvidenceRef :: IntMap String -> (V.Index Declaration -> V.Index Declaration) -> Map String String -> TermRef -> TermRef
canonicalEvidenceRef slots rank env ref = case ref of
  LocalRef (Binder i hint) -> LexicalRef (fromMaybe ("free-local:" ++ hint) (IM.lookup (V.toInt i) slots))
  LexicalRef n -> LexicalRef (canonicalLexical env n)
  DeclRef i _ -> let ordinal = rank i in DeclRef ordinal (ordinalToken ordinal)

canonicalPattern = canonicalPatternWith (\i -> i)

canonicalPatternWith :: (V.Index Declaration -> V.Index Declaration) -> Map String String -> Map String String -> Int -> SPattern -> SPattern
canonicalPatternWith rank env types typeDepth pattern =
  canonicalPatternIn False IM.empty env IM.empty rank env types typeDepth pattern

canonicalPatternIn observable outerSlots outerEnv boundSlots rank boundEnv types typeDepth pattern =
  let local (Binder i hint) = fromMaybe ("free-local:" ++ hint) (IM.lookup (V.toInt i) boundSlots)
      nested = canonicalPatternIn observable outerSlots outerEnv boundSlots rank boundEnv types typeDepth
      hookRef ref = case ref of
        LocalRef (Binder i hint) ->
          let target = fromMaybe ("free-local:" ++ hint) (IM.lookup (V.toInt i) outerSlots)
           in LexicalRef (if observable then node "pattern-call" [hint, target] else target)
        LexicalRef n ->
          let target = canonicalReference outerEnv n
           in LexicalRef (if observable then node "pattern-call" [n, target] else target)
        DeclRef i hint ->
          let ordinal = rank i
           in DeclRef ordinal (if observable then hint else ordinalToken ordinal)
      hook name =
        let target = canonicalReference outerEnv name
         in if observable then node "pattern-call" [name, target] else target
   in case pattern of
        SLocalConstructorPattern n fields ->
          SConstructorPattern n (map (Separate.mapMaybeValue local) fields)
        SConstructorPattern n names ->
          SConstructorPattern n (map (Separate.mapMaybeValue (canonicalLexical boundEnv)) names)
        SLocalVariablePattern binder ->
          SDefaultPattern (Just (local binder))
        SDefaultPattern name ->
          SDefaultPattern (Separate.mapMaybeValue (canonicalLexical boundEnv) name)
        SNestedPattern n patterns ->
          SNestedPattern n (map nested patterns)
        SLocalAnnotatedPattern binder annotation ->
          SAnnotatedPattern (local binder) (canonicalAnnotation types typeDepth annotation)
        SAnnotatedPattern n annotation ->
          SAnnotatedPattern
            (canonicalLexical boundEnv n)
            (canonicalAnnotation types typeDepth annotation)
        SIndexedStringPattern s equal conversion ->
          SIndexedStringPattern
            s
            (hookRef equal)
            (hookRef conversion)
        SOverloadedStringPattern s equal fromString ->
          SOverloadedStringPattern s (hook equal) (hook fromString)
        SLocalAsPattern binder inner ->
          SAsPattern (local binder) (nested inner)
        SAsPattern n inner ->
          SAsPattern (canonicalLexical boundEnv n) (nested inner)
        SLazyPattern inner -> SLazyPattern (nested inner)
        SInfixPatternChain first items ->
          SInfixPatternChain (nested first) (map (\(op, p) -> (op, nested p)) items)
        SRecordPattern con fields ->
          SRecordPattern con (map (\(f, p) -> (f, nested p)) fields)
        _ -> pattern

canonicalExpression = canonicalExpressionWith (\i -> i)

canonicalExpressionWith :: (V.Index Declaration -> V.Index Declaration) -> Map String String -> Int -> Map String String -> Int -> SExpr -> SExpr
canonicalExpressionWith = canonicalExpressionReading False []

-- Only a resolver-owned ordinary file group can discard a location spelling
-- copied directly from an indexed use. The child still identifies its slot.
-- Explicit labels supplied to the general Prepared API stay byte-exact.
fileSiteLabel :: Bool -> (Int -> Maybe String) -> String -> SExpr -> String
fileSiteLabel derived lookupSlot label body =
  if derived
    then case body of
      SLocalUse (Binder i _) -> fromMaybe label (lookupSlot (V.toInt i))
      _ -> label
    else label

canonicalExpressionReading projected givens rank env depth types typeDepth body =
  canonicalExpressionIn False (evidenceExpression isStackType body) IM.empty projected givens rank env depth types typeDepth body

eqEvidenceRole :: EvidenceRole -> EvidenceRole -> Bool
eqEvidenceRole left right = case left of
  GivenEvidence -> case right of GivenEvidence -> True; _ -> False
  SuperclassEvidence -> case right of SuperclassEvidence -> True; _ -> False
  InstanceEvidence -> case right of InstanceEvidence -> True; _ -> False

eqValidModuleRefs :: [(EvidenceRole, TermRef)] -> [(EvidenceRole, TermRef)] -> Bool
eqValidModuleRefs left right = case left of
  [] -> null right
  (r1, ref1) : xs -> case ref1 of
    DeclRef i1 _ -> case right of
      (r2, ref2) : ys -> case ref2 of
        DeclRef i2 _ ->
          if eqEvidenceRole r1 r2 && V.toInt i1 == V.toInt i2
            then eqValidModuleRefs xs ys
            else False
        _ -> False
      [] -> False
    _ -> False

canonicalModuleScopes ::
  (V.Index Declaration -> V.Index Declaration) ->
  SExpr ->
  ScopeOwnerTable ([(EvidenceRole, TermRef)], [(EvidenceRole, TermRef)])
canonicalModuleScopes rank root =
  let canonicalDecl (role, ref) = case ref of
        DeclRef i _ -> let ordinal = rank i in (role, DeclRef ordinal (ordinalToken ordinal))
        _ -> (role, ref)
      statementBody stmt acc = case stmt of
        SDoBind _ b -> b : acc
        SDoThen b -> b : acc
        SDoLet _ _ b -> b : acc
        SDoLetRec ds -> foldr (\(_, _, r) tail -> r : tail) acc ds
      next seen pending = case pending of
        [] -> seen
        expr : rest -> visit seen expr rest
      visit seen expr rest = case expr of
        SWantedScope _ base@(CandidateEnvironment owner refs) ->
          case Dependency.lookupScopeOwner owner seen of
            Just _ -> next seen rest
            Nothing ->
              if validModuleEvidence base
                then
                  let updated = Dependency.insertScopeOwner owner (refs, map canonicalDecl refs) seen
                   in seq updated (next updated rest)
                else next seen rest
        SApp a b -> visit seen a (b : rest)
        SLet _ a b -> visit seen a (b : rest)
        SLocalLet _ a b -> visit seen a (b : rest)
        SLam _ _ b -> visit seen b rest
        SLocalLambda _ _ b -> visit seen b rest
        SBindDictionaries _ b -> visit seen b rest
        SGivenScope _ b -> visit seen b rest
        SDeclScope _ b -> visit seen b rest
        SAnn b _ -> visit seen b rest
        SSignature b _ -> visit seen b rest
        SChecked _ b -> visit seen b rest
        SSourceDefinition b -> visit seen b rest
        SCallSite _ _ b -> visit seen b rest
        SCase a bs -> visit seen a (foldr (\(SAlternative _ b) acc -> b : acc) rest bs)
        SEquations rows -> next seen (foldr (\(_, b) acc -> b : acc) rest rows)
        SLetRec defs b -> next seen (foldr (\(_, _, r) acc -> r : acc) (b : rest) defs)
        SLocalRec defs b -> next seen (foldr (\(_, _, r) acc -> r : acc) (b : rest) defs)
        SSharedBind _ a c m f -> visit seen a (c : m : f : rest)
        SInfixChain first items -> visit seen first (foldr (\(_, rhs) acc -> rhs : acc) rest items)
        SLeftSection e _ -> visit seen e rest
        SRightSection _ e -> visit seen e rest
        SUnaryNeg e -> visit seen e rest
        SRecordConstruct _ fields -> next seen (foldr (\(_, e) acc -> e : acc) rest fields)
        SRecordUpdate e fields -> visit seen e (foldr (\(_, v) acc -> v : acc) rest fields)
        SGuard cond body fallback -> visit seen cond (body : fallback : rest)
        SGuardFail -> next seen rest
        SFixityScope _ body -> visit seen body rest
        SDo stmts b -> next seen (foldr statementBody (b : rest) stmts)
        _ -> next seen rest
   in visit emptyScopeOwnerTable root []

-- Only compiler-owned keys can force the whole scope as they descend.
-- Public projections and bounded keys may stop before reading a binder,
-- an annotation or the tail of a recursive group.
atKeyStrict :: forall a b. Bool -> a -> b -> b
atKeyStrict strict value rest = if strict then seq value rest else rest

atKeyScope strict slots env depth types typeDepth rest =
  atKeyStrict strict (seq depth (seq typeDepth (seq slots (seq env types)))) rest

canonicalExpressionIn = canonicalExpressionWithDepth False False

canonicalExpressionFor = canonicalExpressionWithDepth True

canonicalExpressionWithDepth strict indexed derived observable slots projected givens rank env depth types typeDepth expression =
  canonicalScopedExpression
    (strict, indexed, if projected then canonicalModuleScopes rank expression else emptyScopeOwnerTable)
    derived
    observable
    slots
    projected
    givens
    rank
    env
    depth
    types
    typeDepth
    expression

canonicalExpressionWithScopes modules = canonicalScopedExpression (False, False, modules)

-- A public projection can ignore an entire scope. When a lookup finally
-- needs it, fold the original prefix in order instead of forcing a chain
-- of deferred inserts. Only the relative offset is strict: an outer lookup
-- can demand the keys without reading the starting depth or any value.
canonicalNames env depth offset term =
  let add n body =
        let inside = M.insert compareString n ("local:" ++ showInt (depth + offset)) env
            next = offset + 1
         in seq inside (seq next (canonicalNames inside depth next body))
   in case term of
        SLam n _ body -> add n body
        SLet n _ body -> add n body
        _ -> env

canonicalSlots slots depth offset term =
  let add i body =
        let inside = IM.insert (V.toInt i) ("local:" ++ showInt (depth + offset)) slots
            next = offset + 1
         in seq inside (seq next (canonicalSlots inside depth next body))
   in case term of
        SLocalLambda (Binder i _) _ body -> add i body
        SLocalLet (Binder i _) _ body -> add i body
        _ -> slots

-- Let RHSs see the preceding bindings. Compiler-owned keys force each
-- insertion before inspecting the body, so they already have its scope.
canonicalLexicalBody sharedScopes@(strict, indexed, _) derived observable slots projected givens rank env depth types typeDepth source =
  let step scope offset term = case term of
        SLam n annotation body ->
          let level = depth + offset
              name = "local:" ++ showInt level
              next = offset + 1
              inside = M.insert compareString n name scope
           in SLam
                (if indexed then seq level ("lexical:" ++ n) else name)
                (Separate.mapMaybeValue (canonicalAnnotation types typeDepth) annotation)
                (seq next (atKeyStrict strict inside (step inside next body)))
        SLet n rhs body ->
          let level = depth + offset
              name = "local:" ++ showInt level
              next = offset + 1
              inside = M.insert compareString n name scope
           in SLet name (canonicalScopedExpression sharedScopes derived observable slots projected givens rank scope level types typeDepth rhs) (seq next (atKeyStrict strict inside (step inside next body)))
        _ -> canonicalScopedExpression sharedScopes derived observable slots projected givens rank (if strict then scope else canonicalNames env depth 0 source) (depth + offset) types typeDepth term
   in step env 0 source

canonicalLocalBody sharedScopes@(strict, _, _) derived observable slots projected givens rank env depth types typeDepth source =
  let step scope offset term = case term of
        SLocalLambda (Binder i _) annotation body ->
          let level = depth + offset
              name = "local:" ++ showInt level
              next = offset + 1
              inside = IM.insert (V.toInt i) name scope
           in SLam
                name
                (Separate.mapMaybeValue (canonicalAnnotation types typeDepth) annotation)
                (seq next (atKeyStrict strict inside (step inside next body)))
        SLocalLet (Binder i _) rhs body ->
          let level = depth + offset
              name = "local:" ++ showInt level
              next = offset + 1
              inside = IM.insert (V.toInt i) name scope
           in SLet name (canonicalScopedExpression sharedScopes derived observable scope projected givens rank env level types typeDepth rhs) (seq next (atKeyStrict strict inside (step inside next body)))
        _ -> canonicalScopedExpression sharedScopes derived observable (if strict then scope else canonicalSlots slots depth 0 source) projected givens rank env (depth + offset) types typeDepth term
   in step slots 0 source

canonicalScopedExpression sharedScopes@(strict, indexed, modules) derived observable slots projected givens rank env depth types typeDepth expression =
  let go activeSlots activeGivens activeEnv activeDepth =
        canonicalScopedExpression sharedScopes derived observable activeSlots projected activeGivens rank activeEnv activeDepth types typeDepth
      child = go slots givens env depth
      -- planReference uses the occurrence spelling when no source site is active.
      reference display canonical = if observable then SCallSite display fallbackSpan (SVar canonical) else SVar canonical
      signedBody activeSlots activeEnv level annotation body =
        let names = case annotation of SAnnotation [] ty -> leadingTypes ty; _ -> []
         in canonicalScopedExpression
              sharedScopes
              derived
              observable
              activeSlots
              projected
              givens
              rank
              activeEnv
              level
              (canonicalScope "type:" types typeDepth names)
              (typeDepth + length names)
              body
      signature activeSlots activeEnv level body annotation =
        SSignature
          (signedBody activeSlots activeEnv level annotation body)
          (canonicalAnnotation types typeDepth annotation)
      bindings nextSlots nextEnv hints count =
        atKeyStrict strict (seq count (seq nextSlots (seq nextEnv hints))) (nextSlots, nextEnv, hints, count)
      bindSlot (activeSlots, activeEnv, seenHints, ordinal) (Binder i hint) =
        case M.lookup compareString hint seenHints of
          Just existing -> bindings (IM.insert (V.toInt i) existing activeSlots) activeEnv seenHints ordinal
          Nothing ->
            let token = "local:" ++ showInt ordinal
             in bindings (IM.insert (V.toInt i) token activeSlots) activeEnv (M.insert compareString hint token seenHints) (ordinal + 1)
      bindName (activeSlots, activeEnv, seenHints, ordinal) name =
        case M.lookup compareString name seenHints of
          Just existing -> bindings activeSlots (M.insert compareString name existing activeEnv) seenHints ordinal
          Nothing ->
            let token = "local:" ++ showInt ordinal
             in bindings activeSlots (M.insert compareString name token activeEnv) (M.insert compareString name token seenHints) (ordinal + 1)
      bindPattern state pattern = case pattern of
        SLocalAsPattern binder inner -> bindPattern (bindSlot state binder) inner
        SAsPattern name inner -> bindPattern (bindName state name) inner
        SLazyPattern inner -> bindPattern state inner
        SLocalVariablePattern binder -> bindSlot state binder
        SLocalAnnotatedPattern binder _ -> bindSlot state binder
        SLocalConstructorPattern _ fields -> foldlStrict bindSlot state (catMaybes fields)
        SDefaultPattern name -> case name of Just n -> bindName state n; Nothing -> state
        SAnnotatedPattern name _ -> bindName state name
        SConstructorPattern _ names -> foldlStrict bindName state (catMaybes names)
        SNestedPattern _ patterns -> foldlStrict bindPattern state patterns
        SInfixPatternChain first items ->
          foldlStrict (\st (_, p) -> bindPattern st p) (bindPattern state first) items
        SRecordPattern _ fields -> foldlStrict (\st (_, p) -> bindPattern st p) state fields
        _ -> state
      bindPatterns = foldlStrict bindPattern (slots, env, M.empty, depth)
      localName activeSlots (Binder i hint) = fromMaybe ("free-local:" ++ hint) (IM.lookup (V.toInt i) activeSlots)
      arm (SAlternative pattern body) = case bindPatterns [pattern] of
        (insideSlots, insideEnv, _, nextDepth) ->
          SAlternative
            (canonicalPatternIn observable slots env insideSlots rank insideEnv types typeDepth pattern)
            (go insideSlots givens insideEnv nextDepth body)
      equationRow (patterns, body) = case bindPatterns patterns of
        (insideSlots, insideEnv, _, nextDepth) -> (map (canonicalPatternIn observable slots env insideSlots rank insideEnv types typeDepth) patterns, go insideSlots givens insideEnv nextDepth body)
   in case atKeyScope strict slots env depth types typeDepth expression of
        SGivenScope names body ->
          let resolved = map (canonicalLexical env) names
              ordered = nubBy eqString resolved
              inner = go slots resolved env depth body
           in if null ordered
                then inner
                else
                  if leadingGivenObserved ordered inner
                    then inner
                    else SGivenScope ordered inner
        SWantedScope dictionary base@(CandidateEnvironment owner refs) ->
          if projected
            then case Dependency.lookupScopeOwner owner modules of
              Just (origRefs, sharedRefs) ->
                if eqValidModuleRefs refs origRefs
                  then SGivenScope givens (SWantedScope dictionary (CandidateEnvironment owner sharedRefs))
                  else
                    SGivenScope
                      givens
                      ( SWantedScope
                          dictionary
                          ( CandidateEnvironment
                              owner
                              (map (\(role, ref) -> (role, canonicalEvidenceRef slots rank env ref)) refs)
                          )
                      )
              Nothing ->
                SGivenScope
                  givens
                  ( SWantedScope
                      dictionary
                      ( CandidateEnvironment
                          owner
                          (map (\(role, ref) -> (role, canonicalEvidenceRef slots rank env ref)) refs)
                      )
                  )
            else
              let canonical (role, ref) = (role, canonicalEvidenceRef slots rank env ref)
               in if not (validModuleEvidence base)
                    then SGivenScope givens (SWantedScope dictionary (CandidateEnvironment owner (map canonical refs)))
                    else
                      SWantedRefs
                        dictionary
                        ( append
                            (map (\name -> (GivenEvidence, LexicalRef name)) givens)
                            (map canonical refs)
                        )
        SLocalRec defs body ->
          let bind (seen, n) (Binder i _, _, _) =
                let inside = IM.insert (V.toInt i) ("local:" ++ showInt n) seen
                    next = n + 1
                 in atKeyStrict strict (seq next inside) (inside, next)
              nest inside next (b, mode, rhs) = case mode of
                InferRecursive -> (localName inside b, mode, go inside givens env next rhs)
                CheckRecursive annotation -> (localName inside b, CheckRecursive (canonicalAnnotation types typeDepth annotation), signedBody inside env next annotation rhs)
           in case foldlStrict bind (slots, depth) defs of
                (inside, next) -> SLetRec (map (nest inside next) defs) (go inside givens env next body)
        SLocalLambda _ _ _ -> canonicalLocalBody sharedScopes derived observable slots projected givens rank env depth types typeDepth expression
        SLocalLet _ _ _ -> canonicalLocalBody sharedScopes derived observable slots projected givens rank env depth types typeDepth expression
        SLocalUse binder@(Binder i hint) -> case IM.lookup (V.toInt i) slots of
          Just name -> reference hint name
          Nothing -> if observable then SCallSite hint fallbackSpan (SLocalUse binder) else SLocalUse binder
        SGlobal i hint ->
          let ordinal = rank i; target = SGlobal ordinal (ordinalToken ordinal)
           in if observable then SCallSite hint fallbackSpan target else target
        SDeclScope ids body ->
          let ranked = map rank ids
              declRecursive i (_, mode, rhs) = case mode of
                InferRecursive -> (ordinalToken (rank i), InferRecursive, child rhs)
                CheckRecursive annotation -> (ordinalToken (rank i), CheckRecursive (canonicalAnnotation types typeDepth annotation), signedBody slots env depth annotation rhs)
           in case (ids, body) of
                ([i], SLam _ annotation rhs) ->
                  SDeclScope
                    ranked
                    ( SLam
                        (ordinalToken (rank i))
                        (Separate.mapMaybeValue (canonicalAnnotation types typeDepth) annotation)
                        (child rhs)
                    )
                ([i], SLet _ a b) ->
                  SDeclScope ranked (SLet (ordinalToken (rank i)) (child a) (child b))
                (_, SLetRec definitions rhs) ->
                  if length ids == length definitions
                    then SDeclScope ranked (SLetRec (zipWith declRecursive ids definitions) (child rhs))
                    else SDeclScope ranked (child body)
                _ -> SDeclScope ranked (child body)
        SWantedRefs dictionary refs ->
          SWantedRefs
            dictionary
            ( map
                ( \(role, ref) ->
                    (role, canonicalEvidenceRef slots rank env ref)
                )
                refs
            )
        SVar n -> reference n (canonicalReference env n)
        -- Indexed source lambdas have slots (SLocalLambda). Lowering adds
        -- lexical dictionary lambdas, including inside checked local terms.
        -- Raw XAbs hints retain their exact spelling. Keep it at the binder
        -- while references continue to identify the lexical slot by depth.
        SLam _ _ _ -> canonicalLexicalBody sharedScopes derived observable slots projected givens rank env depth types typeDepth expression
        SBindDictionaries names body ->
          let nextDepth = depth + length names
              scope = canonicalScope "local:" env depth names
           in SBindDictionaries (seq nextDepth names) (go slots givens scope nextDepth body)
        SApp a b -> SApp (child a) (child b)
        SApplyDictionaries f names ->
          SApplyDictionaries
            (canonicalEvidenceRef slots rank env f)
            (map (canonicalLexical env) names)
        SLet _ _ _ -> canonicalLexicalBody sharedScopes derived observable slots projected givens rank env depth types typeDepth expression
        SAnn a annotation -> SAnn (child a) (canonicalAnnotation types typeDepth annotation)
        SSignature a annotation -> signature slots env depth a annotation
        SCase a branches -> SCase (child a) (map arm branches)
        SEquations rows -> SEquations (map equationRow rows)
        SSourceDefinition body -> SSourceDefinition (child body)
        SCallSite label span body ->
          SCallSite
            (fileSiteLabel derived (\i -> IM.lookup i slots) label body)
            span
            (canonicalScopedExpression sharedScopes derived False slots projected givens rank env depth types typeDepth body)
        SSharedBind pattern action continuation bindMethod failure -> case arm (SAlternative pattern continuation) of
          SAlternative canonicalPat canonicalCont ->
            SSharedBind canonicalPat (child action) canonicalCont (child bindMethod) (child failure)
        SInfixChain first items ->
          SInfixChain
            (child first)
            ( map
                ( \(SInfixItem op isCon span, rhs) ->
                    (SInfixItem (if isCon then op else canonicalLexical env op) isCon span, child rhs)
                )
                items
            )
        SLeftSection e (SInfixItem op isCon span) ->
          SLeftSection (child e) (SInfixItem (if isCon then op else canonicalLexical env op) isCon span)
        SRightSection (SInfixItem op isCon span) e ->
          SRightSection (SInfixItem (if isCon then op else canonicalLexical env op) isCon span) (child e)
        SUnaryNeg e -> SUnaryNeg (child e)
        SRecordConstruct con fields -> SRecordConstruct con (map (\(f, e) -> (f, child e)) fields)
        SRecordUpdate e fields -> SRecordUpdate (child e) (map (\(f, v) -> (f, child v)) fields)
        SGuard cond body fallback -> SGuard (child cond) (child body) (child fallback)
        SGuardFail -> SGuardFail
        SFixityScope fixities body ->
          let result table tree = atKeyStrict strict table (table, tree)
              spine scope d expr =
                case atKeyStrict strict (seq d scope) expr of
                  SLet n a b ->
                    let name = ("local:" ++ showInt d)
                     in case spine (M.insert compareString n name scope) (d + 1) b of
                          (renamed, y) ->
                            result (M.insert compareString n name renamed) (SLet name (go slots givens scope d a) y)
                  SLetRec definitions b ->
                    let names = map (\(n, _, _) -> n) definitions
                        inner = canonicalScope "local:" scope d names
                        nextDepth = (d + length names)
                     in case spine inner nextDepth b of
                          (renamed, y) ->
                            let renamed' =
                                  foldlStrict (\m n -> M.insert compareString n (canonicalLexical inner n) m) renamed names
                             in result
                                  renamed'
                                  ( SLetRec
                                      (map (canonicalScopedRecursive sharedScopes derived observable slots projected givens rank inner nextDepth types typeDepth) definitions)
                                      y
                                  )
                  _ -> (M.empty, go slots givens scope d expr)
           in case spine env depth body of
                (renamed, b) ->
                  let fixities' =
                        map
                          ( \(FixityDecl f ops) ->
                              FixityDecl f (map (\op -> M.findWithDefault compareString op op renamed) ops)
                          )
                          fixities
                   in SFixityScope fixities' b
        SDo _ _ -> child (Desugar.desugarDo expression)
        SLetRec definitions body ->
          let names = map (\(n, _, _) -> n) definitions
              scope = canonicalScope "local:" env depth names
              nextDepth = depth + length names
           in SLetRec
                (map (canonicalScopedRecursive sharedScopes derived observable slots projected givens rank scope nextDepth types typeDepth) definitions)
                (go slots givens scope nextDepth body)
        SWanted dictionary candidates ->
          SWanted
            dictionary
            (map (\(role, n) -> (role, canonicalLexical env n)) candidates)
        SChecked ty body ->
          let names = leadingTypes ty
           in SChecked
                (canonicalTypeIn types typeDepth ty)
                ( canonicalScopedExpression
                    sharedScopes
                    derived
                    observable
                    slots
                    projected
                    givens
                    rank
                    env
                    depth
                    (canonicalScope "type:" types typeDepth names)
                    (typeDepth + length names)
                    body
                )
        _ -> expression

canonicalRecursive = canonicalRecursiveWith (\i -> i)

canonicalRecursiveWith ::
  (V.Index Declaration -> V.Index Declaration) ->
  Map String String ->
  Int ->
  Map String String ->
  Int ->
  (String, RecursiveMode, SExpr) ->
  (String, RecursiveMode, SExpr)
canonicalRecursiveWith = canonicalRecursiveReading False []

canonicalRecursiveReading projected givens rank env depth types typeDepth member@(_, mode, body) =
  canonicalRecursiveIn False (evidenceRecursive isStackType mode body) IM.empty projected givens rank env depth types typeDepth member

canonicalRecursiveIn derived observable slots projected givens rank env depth types typeDepth member@(_, _, body) =
  canonicalRecursiveWithScopes
    (if projected then canonicalModuleScopes rank body else emptyScopeOwnerTable)
    derived
    observable
    slots
    projected
    givens
    rank
    env
    depth
    types
    typeDepth
    member

canonicalRecursiveWithScopes modules = canonicalScopedRecursive (False, False, modules)

canonicalScopedRecursive sharedScopes@(strict, _, _) derived observable slots projected givens rank env depth types typeDepth (n, mode, body) =
  case atKeyScope strict slots env depth types typeDepth mode of
    InferRecursive ->
      (canonicalLexical env n, InferRecursive, canonicalScopedExpression sharedScopes derived observable slots projected givens rank env depth types typeDepth body)
    CheckRecursive annotation ->
      let names =
            case annotation of
              SAnnotation [] ty -> leadingTypes ty
              _ -> []
       in ( canonicalLexical env n,
            CheckRecursive (canonicalAnnotation types typeDepth annotation),
            canonicalScopedExpression
              sharedScopes
              derived
              observable
              slots
              projected
              givens
              rank
              env
              depth
              (canonicalScope "type:" types typeDepth names)
              (typeDepth + length names)
              body
          )

canonicalMember = canonicalMemberIn (\i -> i) M.empty (\n -> n)

memberTypeScope annotation visit =
  let names = case annotation of
        Just (SAnnotation [] ty) -> leadingTypes ty
        _ -> []
   in visit (canonicalScope "type:" M.empty 0 names) (length names)

canonicalMemberIn = canonicalMemberReading False

canonicalMemberReading = canonicalFileMember False

memberObservesStack (_, annotation, body) =
  evidenceAnnotation isStackType annotation || evidenceExpression isStackType body

canonicalFileMember = canonicalMemberWithDepth False False

canonicalKeyMember = canonicalKeyMemberWith False

canonicalKeyMemberWith strict = canonicalMemberWithDepth strict False False False (\i -> i) M.empty (\n -> n)

canonicalMemberWithDepth strict indexed derived projected rank globals owner member@(n, annotation, body) =
  ( owner n,
    Separate.mapMaybeValue (canonicalAnnotation M.empty 0) annotation,
    memberTypeScope
      annotation
      ( \types typeDepth ->
          canonicalExpressionWithDepth
            strict
            indexed
            derived
            (memberObservesStack member)
            IM.empty
            projected
            []
            rank
            globals
            0
            types
            typeDepth
            body
      )
  )

-- The table is ordered by defining identity. Its ordinals belong only
-- to this Prepared value, independently of resolver slot order or crate.
data ReferenceTable
  = ReferenceTable
      [String]
      (Map String String)
      (Map (V.Index Declaration) (V.Index Declaration))

referenceDefinitions (ReferenceTable keys _ _) = keys

referenceToken (ReferenceTable _ names _) name = M.findWithDefault compareString name name names

referenceMember = referenceMemberReading False

slotMember strict slots = referenceFileMemberWithDepth strict (Source.usesIndexedTerms (Source.slotScope slots)) False False

referenceMemberReading = referenceFileMember False

referenceFileMember = referenceFileMemberIn False

referenceFileMemberIn = referenceFileMemberWithDepth False

referenceFileMemberWithDepth strict indexed derived projected table@(ReferenceTable _ names ranks) =
  canonicalMemberWithDepth
    strict
    indexed
    derived
    projected
    (\i -> M.get Source.compareDecl i ranks)
    (if indexed then M.empty else names)
    (referenceToken table)

referenceTable slots prepared =
  referenceTableUsing
    slots
    prepared
    (append (Source.groupOriginal prepared) (Source.groupMembers prepared))

referenceTableUsing = referenceTableReading Dependency.querySyntaxRefs

referenceTableReading references slots prepared members =
  let scope = Source.slotScope slots
      -- Keep the last declaration observed for each defining identity. Repeated
      -- wanted environments can contain millions of references to a few slots.
      remember current@(winners, definitions) i =
        let slot = V.toInt i
         in if IS.member slot winners
              then current
              else
                let stable = Source.declStable scope i
                    next = case M.lookup compareString stable definitions of
                      Nothing -> winners
                      Just previous -> IS.delete (V.toInt previous) winners
                    updated = IS.insert slot next
                    entries = M.insert compareString stable i definitions
                 in seq updated (seq entries (updated, entries))
      observe acc member =
        Source.foldDeclarationRefs
          scope
          remember
          acc
          (references (Source.sourceRhs member))
      owners = foldlStrict remember (IS.empty, M.empty) (Source.memberIds slots)
      parameters = foldlStrict remember owners (Source.parameterIds slots)
      candidates = foldlStrict remember parameters (Source.candidateIds slots)
      definitions = M.toList (snd (foldlStrict observe candidates members))
      ranks =
        zipWith
          (\ordinal (_, i) -> (i, V.fromInt ordinal))
          (range 0 (length definitions - 1))
          definitions
      names = map (\(i, rank) -> (Source.declName scope i, ordinalToken rank)) ranks
   in ReferenceTable (map fst definitions) (M.fromList compareString names) (M.fromList Source.compareDecl ranks)

data DatatypeId = DatatypeId

data TypeInventory
  = TypeInventory
      (Dependency.NamedGraph DatatypeId DataDecl)
      (Map String String)
      (V.IndexVec DatatypeId IntSet)

prepareData datatypes = do
  D.validateDeclarations datatypes
  let graph =
        Dependency.buildGraph
          D.datatypeName
          (compose Dependency.typeNames Dependency.observeDatatype)
          (\_ -> Nothing)
          (sortBy (\a b -> compareString (D.datatypeName a) (D.datatypeName b)) datatypes)
      owners =
        M.fromList
          compareString
          ( concatMap
              ( \d ->
                  map (\c -> (D.constructorName c, D.datatypeName d)) (D.datatypeConstructors d)
              )
              datatypes
          )
   in Right (TypeInventory graph owners (Dependency.reachTable (Dependency.graphRows graph)))

-- File members have already been resolved. Only types and constructor owners
-- can reach datatype layouts. Keep one copy of each spelling as we traverse
-- application spines, and use the ordinary observation for other scoped forms.
fileMemberDataRoots members =
  let remember seen name = if S.member compareString name seen then seen else S.insert compareString name seen
      include seen observed = foldlStrict remember seen (Dependency.typeNames observed)
      collect (knownTypes, knownConstructors) (_, annotation, body) =
        let visit expression pending types constructors =
              let next ts cs = case pending of
                    [] -> (ts, cs)
                    item : more -> visit item more ts cs
                  annotated observation inner =
                    let ts = include types observation
                     in seq ts (visit inner pending ts constructors)
               in case expression of
                    SApp f a -> visit f (a : pending) types constructors
                    SApplyDictionaries _ _ -> next types constructors
                    SCallSite _ _ inner -> visit inner pending types constructors
                    SSourceDefinition inner -> visit inner pending types constructors
                    SDeclScope _ inner -> visit inner pending types constructors
                    SGivenScope _ inner -> visit inner pending types constructors
                    SLam _ a inner -> annotated (Dependency.observeOptional a) inner
                    SBindDictionaries _ inner -> visit inner pending types constructors
                    SAnn inner a -> annotated (Dependency.observeAnnotation a) inner
                    SSignature inner a -> annotated (Dependency.observeAnnotation a) inner
                    SChecked ty inner -> annotated (Dependency.observeType ty) inner
                    SLet _ rhs inner -> visit rhs (inner : pending) types constructors
                    SConstructor name -> let cs = remember constructors name in seq cs (next types cs)
                    SLocalLambda _ a inner -> annotated (Dependency.observeOptional a) inner
                    SLocalLet _ rhs inner -> visit rhs (inner : pending) types constructors
                    SLocalUse _ -> next types constructors
                    SVar _ -> next types constructors
                    SGlobal _ _ -> next types constructors
                    SPrimitive _ -> next types constructors
                    SIntLit _ -> next types constructors
                    SBoolLit _ -> next types constructors
                    SStringLit _ -> next types constructors
                    SDoubleLit _ -> next types constructors
                    _ ->
                      let observed = Dependency.observeExpression expression
                          ts = include types observed
                          cs = foldlStrict remember constructors (Dependency.constructorNames observed)
                       in seq ts (seq cs (next ts cs))
            initial = include knownTypes (Dependency.observeOptional annotation)
         in seq initial (visit body [] initial knownConstructors)
   in case foldlStrict collect (S.empty, S.empty) members of
        (types, constructors) -> (S.toList types, S.toList constructors)

requiredDataIn inventory members schemes =
  let observations = map Dependency.observeDeclaration members
   in selectDataRoots
        inventory
        (concatMap Dependency.typeNames observations)
        (concatMap Dependency.constructorNames observations)
        schemes

requiredFileDataIn inventory members schemes = case fileMemberDataRoots members of
  (types, constructors) -> selectDataRoots inventory types constructors schemes

selectDataRoots inventory types constructors schemes =
  selectLayouts inventory types constructors
    (\owned -> foldlStrict (\reached (_, ty) -> schemeLayouts inventory reached ty) owned schemes)

-- The graph is fixed by prepareData for this compilation. Each reachable
-- set is transitively closed, so the union of the sets for the member,
-- parameters and candidates equals a single traversal of their roots.
schemeLayouts inventory initial root =
  let include = includeLayout inventory
      visit reached ty pending = case ty of
        XArrow a b -> visit reached a (b : pending)
        XApply a b -> visit reached a (b : pending)
        XForall _ a b -> visit reached a (b : pending)
        XCon name args ->
          let next = include reached name
           in seq next (resume next (append args pending))
        _ -> resume reached pending
      resume reached pending = case pending of
        [] -> reached
        ty : rest -> visit reached ty rest
   in visit initial root []

includeLayout (TypeInventory graph _ closures) reached name = case Dependency.graphId graph name of
  Nothing -> reached
  Just i -> if IS.member (V.toInt i) reached then reached else IS.union reached (V.at closures i)

selectLayouts inventory@(TypeInventory graph owners _) types constructors combine =
  let include = includeLayout inventory
      constructor reached name = case M.lookup compareString name owners of
        Nothing -> reached
        Just owner -> include reached owner
      named = foldlStrict include IS.empty types
      owned = seq named (foldlStrict constructor named constructors)
      needed = seq owned (combine owned)
      nodes = Dependency.graphNodes graph
   in map (\i -> V.at nodes (V.fromInt i)) (IS.toAscList needed)

requiredData ::
  [DataDecl] ->
  [(String, Maybe SAnnotation, SExpr)] ->
  [(String, XType)] ->
  Either String [DataDecl]
requiredData datatypes members schemes =
  do
    inventory <- prepareData datatypes
    Right (requiredDataIn inventory members schemes)

data GroupResult = GroupResult String [String] Bool String String

data QueryReport = QueryReport Int Int [GroupResult]

inferredCount (QueryReport n _ _) = n

reusedCount (QueryReport _ n _) = n

inferenceUnits (QueryReport _ _ groups) = map (\(GroupResult _ names _ _ _) -> names) groups

queryKeys (QueryReport _ _ groups) = map (\(GroupResult _ _ _ _ key) -> key) groups

jsonCharacter code =
  if (code == 34)
    then "\\\""
    else
      if (code == 92)
        then "\\\\"
        else
          if (code < 32)
            then
              ( "\\u00"
                  ++ ( stringSlice "0123456789abcdef" (quotInt code 16) 1
                         ++ stringSlice "0123456789abcdef" (remInt code 16) 1
                     )
              )
            else stringFromCode code

jsonFrom :: String -> Int -> String
jsonFrom value position = concatStringList (jsonSpans value position position)

-- A local slice helper allocates a captured closure at each scanned character.
jsonSpanText value size start end =
  if start == 0 && end == size
    then value
    else stringSlice value start (end - start)

-- Bound uninterrupted native evaluation even when Clang does not optimize calls.
jsonSpans value start position = jsonSpanUntil value start position (start + 256)

jsonSpanUntil value start position limit =
  let size = stringLength value
   in if position >= size
        then (if position == start then [] else [jsonSpanText value size start position])
        else
          if position >= limit
            then jsonSpanText value size start position : jsonSpans value position position
            else
              let code = stringCodeAt value position; next = position + 1
               in if code < 32 || code == 34 || code == 92
                    then
                      let tail = jsonCharacter code : jsonSpans value next next
                       in if start == position then tail else jsonSpanText value size start position : tail
                    else jsonSpanUntil value start next limit

jsonString value = ("\"" ++ (jsonFrom value 0 ++ "\""))

jsonArray values = ("[" ++ (intercalate "," values ++ "]"))

groupJSON (GroupResult identity names cached semantic key) =
  ( "{\"id\":"
      ++ ( jsonString identity
             ++ ( ",\"members\":"
                    ++ ( jsonArray (map jsonString names)
                           ++ ( ",\"cached\":"
                                  ++ ( boolean cached
                                         ++ ( ",\"semantic_fingerprint\":"
                                                ++ (jsonString semantic ++ (",\"query_key\":" ++ (jsonString key ++ "}")))
                                            )
                                     )
                              )
                       )
                )
         )
  )

reportJSON crateId semantic (QueryReport inferred reused groups) =
  ( "{\"format\":1,\"crate\":"
      ++ ( jsonString crateId
             ++ ( ",\"semantic_fingerprint\":"
                    ++ ( jsonString semantic
                           ++ ( ",\"inferred_groups\":"
                                  ++ ( showInt inferred
                                         ++ ( ",\"reused_groups\":"
                                                ++ ( showInt reused
                                                       ++ (",\"groups\":" ++ (jsonArray (map groupJSON groups) ++ "}\n"))
                                                   )
                                            )
                                     )
                              )
                       )
                )
         )
  )

data QueryState
  = QueryState (Map String XType) [Separate.UnitObject] Int Int [GroupResult]

-- SCCs are disjoint and their members sorted. Their minimum stable identity
-- is unique within a crate; the full member inventory remains in the key.
groupName = Separate.queryGroupName

selectedBindings members available =
  let used =
        S.fromList
          compareString
          ( concatMap
              (\member -> Dependency.valueNames (Dependency.observeDeclaration member))
              members
          )
   in M.toList (M.filterWithKey (\n _ -> S.member compareString n used) available)

-- Builtin families are reconstructed rather than written as user declarations.
-- Include them explicitly: constructor count and nested fields affect whether
-- a patterned do bind requires MonadFail, even with identical user layouts.
encodeDatatypeContext datatypes = list encodeDatatype (append D.builtinDeclarations datatypes)

queryKey crateId compilerHash members bindings datatypes =
  node
    "MLF-CRATE-QUERY-4"
    [crateId, compilerHash, list (\member -> encodeMember (canonicalKeyMember member)) members, list encodeBinding bindings, encodeDatatypeContext datatypes]

dependencyInterface bindings =
  Separate.UnitInterface "QueryInputs" [] [] [] [] [] bindings "parameters"

peelParameters :: XTerm -> ([(XName, XType)], XTerm)
peelParameters term =
  case term of
    XAbs n ty body ->
      case peelParameters body of
        (parameters, implementation) -> ((n, ty) : parameters, implementation)
    _ -> ([], term)

validateCached ::
  String ->
  [(String, XType)] ->
  [DataDecl] ->
  [String] ->
  Separate.UnitObject ->
  Either String Separate.UnitObject
-- Normalize only alpha-equivalent binders and equivalent application
-- representations, including parser normalization of Field constructors.
-- The target wire syntax omits an empty data wrapper. Reintroduce it at
-- the fragment boundary after checking the empty context against metadata.
-- A contextual cache already checks this exact datatype spelling. Reuse its
-- opaque proof only when the complete datatype AST agrees exactly. Legacy
-- alpha-renamed contexts are rebuilt and independently checked as before.
validateCached expectedName expectedParameters expectedData expectedMembers object =
  do
    let iface = Separate.objectInterface object
    validateGroupIdentity expectedName iface
    let dataKey = list encodeDatatype expectedData
    ensure
      (eqString (list encodeDatatype (Separate.unitData iface)) dataKey)
      "cached datatype metadata mismatch"
    let contextAndBody =
          case Separate.objectTerm object of
            XWithData ds body -> (ds, body)
            body -> ([], body)
    let datatypes = fst contextAndBody
    let inner = snd contextAndBody
    ensure (eqString (list encodeDatatype datatypes) dataKey) "cached datatype context mismatch"
    let parameters = fst (peelParameters inner)
    let implementation = snd (peelParameters inner)
    validateGroupParameters expectedParameters parameters
    ds <- D.validateDeclarations datatypes
    bindings <-
      Separate.collectBindings
        ds
        (XEnv M.empty (M.fromList X.compareName parameters))
        implementation
    validateGroupBindings expectedMembers iface bindings
    let payload = XWithData expectedData inner
    checked <-
      case Separate.objectTerm object of
        XWithData _ _ ->
          if eqList SourceEquality.eqDataDecl datatypes expectedData
            then Separate.objectChecked object
            else Checked.check payload
        _ -> Checked.check payload
    let current =
          Separate.UnitInterface
            expectedName
            []
            []
            expectedData
            []
            []
            (Separate.unitBindings iface)
            (Separate.fingerprint (Pretty.prettyTerm payload))
    Right (Separate.CheckedUnitObject current checked)

validateGroupIdentity expectedName iface = do
  ensure (eqString (Separate.unitName iface) expectedName) "cached group identity mismatch"
  ensure
    ( null (Separate.unitDependencies iface)
        && null (Separate.unitExports iface)
        && null (Separate.unitClasses iface)
        && null (Separate.unitInstances iface)
    )
    "cached fragment contains module metadata"

validateGroupParameters expectedParameters parameters =
  ensure
    ( eqList
        Separate.sameSignature
        (map (\(n, ty) -> (X.nameHint n, ty)) parameters)
        expectedParameters
    )
    "cached dependency parameter mismatch"

validateGroupBindings expectedMembers iface bindings = do
  let actual =
        Separate.sortBindings
          (map (\(n, ty) -> (X.nameHint n, Separate.normalType ty)) bindings)
  ensure (eqList eqString (map fst actual) expectedMembers) "cached declaration ownership mismatch"
  ensure (eqList Separate.sameSignature actual (Separate.unitBindings iface)) "cached declaration scheme mismatch"

-- The stateless source reader derives the expected context from its complete key.
sourceQueryContext :: String -> Maybe String
sourceQueryContext key = case Separate.unpack key of
  Right fields -> case fields of
    [format, _, _, _, _, context, _, _, _] ->
      if eqString format sourceQueryFormat && eqString key (Separate.pack fields)
        then Just context
        else Nothing
    _ -> Nothing
  Left _ -> Nothing

sourceContextDigestFrom :: String -> Int -> Bool
sourceContextDigestFrom digest i =
  if i >= 64
    then True
    else
      let code = stringCodeAt digest i
       in ((code >= 48 && code <= 57) || (code >= 97 && code <= 102))
            && sourceContextDigestFrom digest (i + 1)

validSourceContextDigest :: String -> Bool
validSourceContextDigest digest =
  stringLength digest == 64 && sourceContextDigestFrom digest 0

sourceContextPath :: String -> String -> String
sourceContextPath cacheDir digest = cacheDir ++ "/context-" ++ digest ++ ".mlfqc"

-- Only successful reads under the caller's directory lock enter this finite
-- call-owned window. Entries are trusted derived values, not serialized
-- credentials. MRU is first and at most eight entries survive a successful read.
-- Cooperative writers use that same lock; hostile writes and same-process
-- concurrent callers remain outside this existing lock's guarantees.
data SourceContextRead = SourceContextRead String String [DataDecl] String

-- Route lookup does not inspect datatype/encoding/blob values of other entries.
findSourceContextRead :: String -> String -> [SourceContextRead] -> Maybe SourceContextRead
findSourceContextRead cacheDir digest entries =
  findSourceContextReadWithin 8 cacheDir digest entries

findSourceContextReadWithin :: Int -> String -> String -> [SourceContextRead] -> Maybe SourceContextRead
findSourceContextReadWithin remaining cacheDir digest entries =
  if remaining <= 0
    then Nothing
    else case entries of
      [] -> Nothing
      entry : rest -> case entry of
        SourceContextRead directory reference _ _ ->
          if eqString directory cacheDir && eqString reference digest
            then Just entry
            else findSourceContextReadWithin (remaining - 1) cacheDir digest rest

retainSourceContextRead ::
  SourceContextRead ->
  String ->
  String ->
  [SourceContextRead] ->
  [SourceContextRead]
retainSourceContextRead entry cacheDir digest entries =
  take
    8
    ( entry
        : filter
          ( \previous -> case previous of
              SourceContextRead directory reference _ _ ->
                not (eqString directory cacheDir && eqString reference digest)
          )
          (take 8 entries)
    )

-- Caller holds the directory lock and has just written this fixed stage.
-- Preserve the publication failure even if removing that stage also fails.
-- Refuse directories: the Windows remove adapter would recurse into them.
-- Host exceptions and uncooperative replacement races remain outside this
-- normal-return cleanup; no other cache path is removed.
rejectSourceContextPublication :: String -> String -> IO (Either String String)
rejectSourceContextPublication cacheDir error = do
  let staging = cacheDir ++ "/source-context.new"
  isDirectory <- directoryExists staging
  cleaned <-
    if isDirectory
      then ioReturn (Left "cannot remove source query context staging: path is a directory")
      else do
        code <- cacheCommand ["/bin/rm", "-f", staging]
        ioReturn
          ( if code == 0
              then Right ()
              else Left "cannot remove source query context staging"
          )
  ioReturn
    ( case cleaned of
        Right _ -> Left error
        Left cleanupError -> Left (error ++ "; " ++ cleanupError)
    )

-- The stateless API derives the input SHA from the complete key. Both
-- compiler drivers pass the same SHA they already computed for lookup.
writeSourceCached ::
  Maybe SourceEncodings ->
  String ->
  String ->
  String ->
  Separate.UnitObject ->
  IO (Either String ())
writeSourceCached encodings cacheDir destination key object = case sourceQueryContext key of
  Just context -> do
    digest <- sourceInputHash key
    writeLocalSourceRecord encodings cacheDir destination digest context object
  Nothing -> ioReturn (Left "unsupported source query key")

writeLoweredCache destination key object =
  publishQueryBytes
    destination
    (Storage.encode 2 [W.VNode 300 [W.VText key, Structure.toRawUnitObject object]])

readLoweredCache key name bindings datatypes names path = do
  raw <- Storage.readRaw path
  case raw of
    Left message -> ioReturn (Left message)
    Right bytes -> do
      let hints = case Separate.unpack key of Right fields -> fields; Left _ -> []
      graph <- W.decodeGraphWithText hints W.defaultLimits 2 bytes
      ioReturn (bindEither graph (decodeLoweredCache key name bindings datatypes names))

decodeLoweredCache key name bindings datatypes names graph = case W.graphRoots graph of
  [root] -> do
    record <- W.lookupGraphNode graph root
    case record of
      W.GNode 300 [saved, value] -> do
        stored <- binaryQueryText graph saved
        ensure (eqString stored key) "cached query key mismatch"
        decodeInlineUnit name bindings datatypes names graph value
      _ -> Left "unsupported lowered query cache format"
  _ -> Left "unsupported lowered query cache format"

decodeInlineUnit name bindings datatypes names graph value = do
  object <- bindEither (Structure.fromGraphRawUnitObject graph value) Storage.checkUnit
  validateCached name bindings datatypes names object

publishQueryBytes destination encoding = do
  encoded <- encoding
  written <- case encoded of
    Left error -> ioReturn (Left error)
    Right bytes -> Storage.writeRaw (destination ++ ".new") bytes
  case written of
    Left error -> ioReturn (Left error)
    Right _ -> do
      code <- cacheCommand ["/bin/mv", "-f", destination ++ ".new", destination]
      ioReturn (if code == 0 then Right () else Left "cannot publish inference query cache")

publishBinarySourceContext :: String -> [DataDecl] -> IO (Either String String)
publishBinarySourceContext cacheDir declarations = do
  encoded <- Storage.encode 1 [Structure.toDataContext declarations]
  case encoded of
    Left error -> ioReturn (Left error)
    Right bytes -> do
      digest <- byteArrayDigest bytes
      if not (validSourceContextDigest digest)
        then ioReturn (Left "cannot fingerprint source query context")
        else do
          let destination = sourceContextPath cacheDir digest
              staging = cacheDir ++ "/source-context.new"
          isDirectory <- directoryExists destination
          if isDirectory
            then ioReturn (Left "cannot publish source query context: destination is a directory")
            else do
              previous <- Storage.readRaw destination
              same <- case previous of
                Left _ -> ioReturn False
                Right old -> Storage.sameBytes old bytes
              if same
                then ioReturn (Right digest)
                else do
                  written <- Storage.writeRaw staging bytes
                  case written of
                    Left error -> rejectSourceContextPublication cacheDir error
                    Right _ -> do
                      code <- cacheCommand ["/bin/mv", "-f", staging, destination]
                      if code == 0
                        then ioReturn (Right digest)
                        else rejectSourceContextPublication cacheDir "cannot publish source query context"

loadBinarySourceContext :: String -> String -> String -> [DataDecl] -> IO (Either String String)
loadBinarySourceContext cacheDir digest expectedContext datatypes = do
  let path = sourceContextPath cacheDir digest
  present <- fileExists path
  raw <-
    if present
      then Storage.readRaw path
      else ioReturn (Left "source query context cache miss")
  case raw of
    Left error -> ioReturn (Left error)
    Right bytes -> do
      actual <- byteArrayDigest bytes
      if not (eqString actual digest)
        then ioReturn (Left "invalid source query context reference")
        else
          if not (eqString (encodeSourceDatatypes datatypes) expectedContext)
            then ioReturn (Left "cached source query datatype context mismatch")
            else do
              decoded <- W.decodeGraph W.defaultLimits 1 bytes
              ioReturn
                ( do
                    graph <- decoded
                    declarations <- case W.graphRoots graph of
                      [value] -> Structure.fromGraphDataContext graph value
                      _ -> Left "malformed binary source context roots"
                    let encoded = encodeSourceDatatypes declarations
                    ensure (eqString encoded expectedContext) "cached source query context mismatch"
                    Right encoded
                )

-- The caller has matched the key and acquired the expected datatype carrier.
decodeSourceUnit name bindings datatypes names graph context metadata bodyValue = do
  -- Disk acquisition precedes this guard, retaining the old missing-context
  -- diagnostic order. Memo hits still bind the caller's full canonical data.
  ensure
    (eqString (encodeSourceDatatypes datatypes) context)
    "cached source query datatype context mismatch"
  header <- Structure.fromGraphUnitInterface graph metadata
  ensure (null (Separate.unitData header)) "contextual fragment contains an inline datatype header"
  body <- Structure.fromGraphXTerm graph bodyValue
  unit <- Unit.contextual header datatypes body
  let object = Unit.object unit; iface = Separate.objectInterface object
  checked <- Separate.objectChecked object
  validateGroupIdentity name iface
  validateGroupParameters bindings (fst (peelParameters body))
  -- The independent checker returns its closed declaration spine and unit
  -- tail for this very term, after checking every external parameter.
  actual <- Checked.declarationBindings checked
  validateGroupBindings names iface actual
  Right unit

-- Source records bind input and result hashes. Tags 305/306 use a result
-- slot. The encoder uses 302/303 when slot aliasing or limits require it.
data LocalPayload = InlinePayload Int | SharedPayload String Int Int

data BinaryQuery = LocalQuery String String LocalPayload | SlotQuery String String LocalPayload

binaryQueryText :: W.Graph -> Int -> Either String String
binaryQueryText graph identity = do
  value <- W.lookupGraphNode graph identity
  case value of { W.GText text -> Right text; _ -> Left "malformed binary query text" }

binaryQuery :: W.Graph -> Either String BinaryQuery
binaryQuery graph = case W.graphRoots graph of
  [root] -> do
    record <- binaryQueryRoot graph root
    case record of
      SlotQuery _ _ _ -> Left "source result slot requires an addressed record"
      _ -> Right record
  [address, root] -> do
    prefix <- binaryQueryText graph address
    record <- binaryQueryRoot graph root
    case record of
      LocalQuery saved _ _ -> bindAddress prefix saved record
      SlotQuery saved _ _ -> bindAddress prefix saved record
  _ -> Left "malformed binary query roots"

bindAddress prefix saved record = do
  ensure (eqString saved prefix) "source query address disagrees with payload"
  Right record

binaryQueryRoot graph root = do
  value <- W.lookupGraphNode graph root
  case value of
    W.GNode 300 _ -> Left "unsupported source query cache format"
    W.GNode 301 _ -> Left "unsupported source query cache format"
    W.GNode 302 [key, result, object] -> do
      inputHash <- binaryQueryText graph key
      resultHash <- binaryQueryText graph result
      Right (LocalQuery inputHash resultHash (InlinePayload object))
    W.GNode 303 [reference, key, result, metadata, body] -> do
      digest <- binaryQueryText graph reference
      inputHash <- binaryQueryText graph key
      resultHash <- binaryQueryText graph result
      Right (LocalQuery inputHash resultHash (SharedPayload digest metadata body))
    W.GNode 305 [key, result, object] -> do
      input <- binaryQueryText graph key
      digest <- binaryQueryText graph result
      Right (SlotQuery input digest (InlinePayload object))
    W.GNode 306 [key, result, reference, metadata, body] -> do
      input <- binaryQueryText graph key
      digest <- binaryQueryText graph result
      context <- binaryQueryText graph reference
      Right (SlotQuery input digest (SharedPayload context metadata body))
    _ -> Left "malformed binary query roots"

sourceInputHash :: String -> IO String
sourceInputHash key = ioBind (byteArrayFromString key) byteArrayDigest

-- Hash the same canonical UTF-8 bytes in memory for modest inputs. Large
-- keys and an existing scratch path retain the original file/cleanup lane.
sourceLookupHash directory key =
  let scratch = directory ++ "/query-key.new"
      staged = \ignored -> do writeFile scratch key; fileDigest scratch
   in if stringLength key > 262144
        then staged ()
        else do
          file <- fileExists scratch
          dir <- directoryExists scratch
          if file || dir then staged () else sourceInputHash key

-- Canonical hash of the decoded raw value, separate from the input hash.
-- Contextual objects bind their complete, separately verified carrier by
-- reference. Re-encoding uses the ordinary graph limits on both paths.
localPayloadFields reference object = case reference of
  Nothing -> [Structure.toRawUnitObject object]
  Just digest ->
    [ W.VText digest,
      Structure.toUnitInterface
        ( Separate.withInterfaceData
            (Separate.objectInterface object)
            []
            (Separate.fingerprint (Pretty.prettyTerm (Separate.objectBody object)))
        ),
      Structure.toXTerm (Separate.objectBody object)
    ]

localResultHash input fields = do
  encoded <- Storage.encode 2 [W.VNode 304 (W.VText input : fields)]
  case encoded of
    Left message -> ioReturn (Left message)
    Right bytes -> do
      digest <- byteArrayDigest bytes
      ioReturn
        ( if validSourceContextDigest digest
            then Right digest
            else Left "cannot fingerprint raw source result"
        )

-- The first two symbols are equal-width input and result slots. Hash the
-- canonical template with the reserved spelling (including its own CRC).
-- After patching and resealing, bytes must equal an ordinary full encoding
-- with the obtained SHA in that field. The fallback layout handles wire limits, symbol
-- aliases or a result which is already a symbol anywhere else in the graph.
resultSlot :: String
resultSlot = "~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~"

slotRoots :: String -> [W.Value] -> Either String [W.Value]
slotRoots input fields =
  let address = W.VText input; slot = W.VText resultSlot
   in case fields of
        [body] -> Right [address, W.VNode 305 [address, slot, body]]
        [context, metadata, body] -> Right [address, W.VNode 306 [address, slot, context, metadata, body]]
        _ -> Left "invalid local source payload"

slotResultHash input fields = case slotRoots input fields of
  Left message -> ioReturn (Left message)
  Right roots -> do
    encoded <- Storage.encode 2 roots
    case encoded of
      Left message -> ioReturn (Left message)
      Right bytes -> do hash <- byteArrayDigest bytes; ioReturn (Right hash)

uniqueResultEdge :: [W.Entry] -> Int -> Int -> Bool
uniqueResultEdge entries root index = case entries of
  [] -> True
  entry : rest ->
    let unique = case entry of
          W.ENode _ children ->
            if index == root
              then case children of
                0 : 1 : fields -> not (elem eqInt 1 fields)
                _ -> False
              else not (elem eqInt 1 children)
          _ -> True
     in unique && uniqueResultEdge rest root (index + 1)

encodeLocalRecord input fields =
  let fallback = \_ -> encodeFallbackLocalRecord input fields
   in case slotRoots input fields of
        Left message -> ioReturn (Left message)
        Right roots -> case W.plan W.defaultLimits roots of
          Right
            tables@( W.Tables
                       (first@(W.Symbol address 64) : W.Symbol slot 64 : _)
                       entries
                       [0, root]
                       _
                       _
                       _
                       _
                     ) ->
              if not (eqString address input && eqString slot resultSlot && uniqueResultEdge entries root 0)
                then fallback ()
                else case W.layout W.defaultLimits tables of
                  Left _ -> fallback ()
                  Right geometry ->
                    catchIOError
                      (sealLocalRecord input fields tables geometry (80 + W.symbolSize first + W.varBytes 64))
                      (\error -> ioReturn (Left ("binary encode IO failure: " ++ textFromChars (ioeGetErrorString error))))
          _ -> fallback ()

sealLocalRecord input fields tables@(W.Tables symbols _ _ _ _ _ _) geometry offset = do
  encoded <- W.encodeTables 2 geometry tables
  case encoded of
    Left message -> ioReturn (Left message)
    Right bytes -> do
      digest <- byteArrayDigest bytes
      if not (validSourceContextDigest digest)
        then ioReturn (Left "cannot fingerprint raw source result")
        else
          if slotConflicts digest symbols
            then encodeFallbackLocalRecord input fields
            else do
              _ <- W.putText bytes (offset * 8) digest 0
              size <- lengthByteArray bytes
              crc <- if size >= 80 then byteArrayCRC32 bytes 76 4 else W.checksum bytes size
              _ <- W.putBits bytes 608 32 crc
              ioReturn (Right bytes)

slotConflicts digest = any (\(W.Symbol text size) -> size == 64 && eqString text digest)

encodeFallbackLocalRecord input fields = do
  result <- localResultHash input fields
  case result of
    Left message -> ioReturn (Left message)
    Right digest ->
      let address = W.VText input; write = encodeAddressedSource W.defaultLimits address
       in case fields of
            [value] -> write (W.VNode 302 [address, W.VText digest, value])
            [context, metadata, body] -> write (W.VNode 303 [context, address, W.VText digest, metadata, body])
            _ -> ioReturn (Left "invalid local source payload")

-- The extra root costs one reference and 65 units of expanded work. At a
-- wire limit publish a single-root record under the same caps.
encodeAddressedSource limits address payload = do
  encoded <- W.encode limits 2 [address, payload]
  case encoded of
    Left message ->
      if eqString message "binary expanded-work limit exceeded"
        || eqString message "binary file byte limit exceeded"
        then W.encode limits 2 [payload]
        else ioReturn encoded
    Right _ -> ioReturn encoded

writeLocalSourceRecord = writeSourceRecordUsing encodeFallbackLocalRecord DirectRecords

writeSourceRecordWith = writeSourceRecordUsing encodeLocalRecord

writeSourceRecordUsing encoder publisher encodings cacheDir destination input expectedContext object =
  let declarations = Separate.unitData (Separate.objectInterface object)
      encode = case encodings of
        Nothing -> encodeSourceDatatypes
        Just pool -> encodeSourceDatatypesWithPool pool
      shared =
        eqString expectedContext (encode declarations)
          && eqString expectedContext (encode (Separate.objectContext object))
          && (case Separate.objectTerm object of XWithData _ _ -> True; _ -> False)
   in if not (validSourceContextDigest input)
        then ioReturn (Left "invalid source input fingerprint")
        else do
          acquired <-
            if shared
              then do
                published <- publishBinarySourceContext cacheDir declarations
                ioReturn (mapEither Just published)
              else ioReturn (Right Nothing)
          case acquired of
            Left message -> ioReturn (Left message)
            Right reference ->
              publishSourceBytes
                publisher
                destination
                input
                (encoder input (localPayloadFields reference object))

-- Use one reproducible bucket out of 32 (hex 00..07). Strict mode
-- verifies every loaded source result, irrespective of its bucket.
sampledSourceInput input =
  stringLength input
    == 64
    && stringCodeAt input 0
    == 48
    && stringCodeAt input 1
    >= 48
    && stringCodeAt input 1
    <= 55

readSharedSourceContext previous cacheDir digest expectedContext datatypes finish =
  if not (validSourceContextDigest digest)
    then ioReturn ([], False, Left "invalid source query context reference")
    else
      let bounded = take 8 previous
          selected = case findSourceContextRead cacheDir digest bounded of
            Nothing -> (Nothing, bounded)
            Just entry -> case entry of
              SourceContextRead _ _ declarations encoded ->
                if eqString encoded expectedContext && eqList SourceEquality.eqDataDecl declarations datatypes
                  then (Just entry, bounded)
                  else (Nothing, [])
       in case fst selected of
            Just entry -> case entry of
              SourceContextRead _ _ _ encoded ->
                ioReturn
                  ( case finish encoded of
                      Left error -> ([], True, Left error)
                      Right object -> (retainSourceContextRead entry cacheDir digest (snd selected), True, Right object)
                  )
            Nothing -> do
              loaded <- loadBinarySourceContext cacheDir digest expectedContext datatypes
              ioReturn
                ( case bindEither loaded finish of
                    Left error -> ([], False, Left error)
                    Right object ->
                      ( retainSourceContextRead
                          (SourceContextRead cacheDir digest datatypes expectedContext)
                          cacheDir
                          digest
                          (snd selected),
                        False,
                        Right object
                      )
                )

readBinarySourceGraph previous cacheDir key name bindings datatypes names graph =
  case sourceQueryContext key of
    Nothing -> ioReturn ([], False, Left "unsupported source query key")
    Just context -> case binaryQuery graph of
      Left message -> ioReturn ([], False, Left message)
      Right record -> do
        input <- sourceInputHash key
        raw <- readSourceUnit False previous cacheDir input context name bindings datatypes names graph record
        ioReturn (mapSourceRead Unit.object raw)

mapSourceRead f (window, hit, outcome) = (window, hit, mapEither f outcome)

readSourceUnit verifyAll previous cacheDir input expectedContext name bindings datatypes names graph record =
  let failed = \message -> ioReturn ([], False, Left message)
      inline = \value -> mapEither Unit.pending (decodeInlineUnit name bindings datatypes names graph value)
      shared = \digest metadata body ->
        readSharedSourceContext
          previous
          cacheDir
          digest
          expectedContext
          datatypes
          (\encoded -> decodeSourceUnit name bindings datatypes names graph encoded metadata body)
      local = \hash saved result payload ->
        if not (validSourceContextDigest input && eqString saved input)
          then failed "cached query key mismatch"
          else
            if not (validSourceContextDigest result)
              then failed "invalid source result fingerprint"
              else do
                acquired <- case payload of
                  InlinePayload value -> ioReturn ([], False, inline value)
                  SharedPayload digest metadata body -> shared digest metadata body
                case acquired of
                  (_, _, Right object) ->
                    if verifyAll || sampledSourceInput input
                      then do
                        let reference = case payload of InlinePayload _ -> Nothing; SharedPayload digest _ _ -> Just digest
                        actual <- hash input (localPayloadFields reference (Unit.object object))
                        case actual of
                          Left message -> failed message
                          Right digest ->
                            if eqString digest result
                              then ioReturn acquired
                              else failed "cached source result fingerprint mismatch"
                      else ioReturn acquired
                  _ -> ioReturn acquired
   in case record of
        LocalQuery saved result payload -> local localResultHash saved result payload
        SlotQuery saved result payload -> local slotResultHash saved result payload

-- Two-root records expose the input address before checksum and graph work.
-- The first is VText input: canonical first-use order puts its 64 ASCII bytes
-- in symbol zero. It is interned with the input field of the payload root.
sourceAddressGate input bytes geometry = case geometry of
  W.Layout _ _ _ _ _ _ _ roots _ _ _ _ ->
    if roots == 1
      then ioReturn (Right ())
      else
        if roots /= 2
          then ioReturn (Left "malformed binary query roots")
          else do
            matches <- W.firstShortTextMatches bytes geometry input
            ioReturn (ensure (matches && validSourceContextDigest input) "cached query key mismatch")

readLocalSourceFile verifyAll previous cacheDir input expectedContext name bindings datatypes names path = do
  raw <- readLocalSourceUnit verifyAll previous cacheDir input expectedContext name bindings datatypes names path
  ioReturn (mapSourceRead Unit.object raw)

readLocalSourceUnit verifyAll previous cacheDir input expectedContext name bindings datatypes names path = do
  loaded <- Storage.readRaw path
  decoded <- case loaded of
    Left message -> ioReturn (Left message)
    Right bytes -> do
      binary <- W.hasMagic bytes
      if binary
        then W.decodeGraphWithGate W.defaultLimits 2 (sourceAddressGate input) bytes
        else ioReturn (Left "unsupported source query cache format")
  case decoded of
    Left message -> ioReturn ([], False, Left message)
    Right graph -> case binaryQuery graph of
      Left message -> ioReturn ([], False, Left message)
      Right record ->
        readSourceUnit
          verifyAll
          previous
          cacheDir
          input
          expectedContext
          name
          bindings
          datatypes
          names
          graph
          record

readSourceCacheFileWithWindow ::
  [SourceContextRead] ->
  String ->
  String ->
  String ->
  [(String, XType)] ->
  [DataDecl] ->
  [String] ->
  String ->
  IO ([SourceContextRead], Bool, Either String Separate.UnitObject)
readSourceCacheFileWithWindow previous cacheDir key name bindings datatypes names path =
  case sourceQueryContext key of
    Just context -> do
      input <- sourceInputHash key
      readLocalSourceFile False previous cacheDir input context name bindings datatypes names path
    Nothing -> ioReturn ([], False, Left "unsupported source query key")

-- Commands receive NUL-separated argv directly; paths never enter a shell.
cacheCommand = cacheCommandIn ""

cacheCommandIn cwd arguments =
  do
    command <- Host.hostArguments arguments
    runProcess
      cwd
      ( concatMapString
          (\field -> (field ++ stringFromCode 0))
          ("1800" : "" : "" : "" : command)
      )

-- Every listed name originates in a successfully written record under the
-- cache lock. One mv publishes a bounded batch of ordinary same-filesystem
-- atomic renames. A reader may only admit each resulting file through the
-- normal input, graph, carrier and raw-object checks.
data SourcePublisher = DirectRecords | StagedRecords String IntArray ByteArray

batchRecords :: Int
batchRecords = 32

recordSuffix digest = digest ++ ".mlfq"

publishSourceBytes DirectRecords destination input encoding = publishQueryBytes destination encoding
publishSourceBytes publisher@(StagedRecords directory count names) destination input encoding = do
  encoded <- encoding
  case encoded of
    Left message -> ioReturn (Left message)
    Right bytes -> do
      index <- readIntArray count 0
      let name = recordSuffix input; path = directory ++ "/" ++ name
      isDirectory <- directoryExists destination
      if isDirectory
        then ioReturn (Left "cannot publish inference query cache")
        else do
          written <- Storage.writeRaw path bytes
          case written of
            Left message -> do
              _ <- cacheCommandIn directory ["/bin/rm", "-f", name]
              ioReturn (Left message)
            Right () -> do
              storeRecordName names (64 * index) input 0
              writeIntArray count 0 (index + 1)
              if index + 1 == batchRecords then flushSourceRecords publisher else ioReturn (Right ())

storeRecordName names offset text i =
  if i == 64
    then ioReturn ()
    else do
      writeByteArray names (offset + i) (stringCodeAt text i)
      storeRecordName names offset text (i + 1)

loadRecordName names offset i acc =
  if i == 64
    then ioReturn (recordSuffix (textFromChars (reverse acc)))
    else do
      byte <- readByteArray names (offset + i)
      loadRecordName names offset (i + 1) (charFromCode byte : acc)

pendingRecordNames count names = do
  size <- readIntArray count 0
  mapM (\i -> loadRecordName names (64 * i) 0 []) (range 0 (size - 1))

flushSourceRecords :: SourcePublisher -> IO (Either String ())
flushSourceRecords DirectRecords = ioReturn (Right ())
flushSourceRecords (StagedRecords directory count names) = do
  files <- pendingRecordNames count names
  if null files
    then ioReturn (Right ())
    else do
      code <- cacheCommandIn directory (append ["/bin/mv", "-f"] (append files [".."]))
      if code /= 0
        then ioReturn (Left "cannot publish inference query cache")
        else do writeIntArray count 0 0; ioReturn (Right ())

-- mkdir, without -p, claims a private directory. A previous interrupted
-- writer or unexpected path is never opened or swept. Windows keeps the
-- established single-record move supplied by its host helper.
withSourcePublisher cacheDir action = do
  windows <- Host.isWindows
  let path = cacheDir ++ "/.source-query-publish"
  if windows
    then action DirectRecords
    else do
      file <- fileExists path
      directory <- directoryExists path
      if file || directory
        then action DirectRecords
        else do
          code <- cacheCommand ["/bin/mkdir", "-m", "700", path]
          if code /= 0
            then action DirectRecords
            else do
              count <- newIntArray 1 0
              names <- newByteArray (64 * batchRecords) 0
              let publisher = StagedRecords path count names
              result <- action publisher
              flushed <- flushSourceRecords publisher
              leftovers <- pendingRecordNames count names
              if null leftovers
                then ioReturn ()
                else do
                  _ <- cacheCommandIn path (append ["/bin/rm", "-f"] leftovers)
                  ioReturn ()
              cleaned <- cacheCommand ["/bin/rmdir", path]
              ioReturn
                ( do
                    value <- result
                    _ <- flushed
                    ensure (cleaned == 0) "cannot clean inference query publication directory"
                    Right value
                )

cachePath path = if Host.absolutePath path then path else ("./" ++ path)

-- Caller holds the cache-directory lock and has normalized cacheDir with
-- cachePath. Clean only this fixed scratch after a normal Either return,
-- never records, contexts or other .new files. This costs one subprocess
-- per invocation, not per group. Host exceptions/panic are not caught here.
-- The directory is trusted: POSIX process locks do not serialize threads
-- in one process or protect against uncooperative filesystem replacement.
-- Windows mlf-host remove is recursive for directories, so refuse them.
cleanupQueryKey :: forall a. String -> Either String a -> IO (Either String a)
cleanupQueryKey cacheDir result = do
  let scratch = cacheDir ++ "/query-key.new"
  isDirectory <- directoryExists scratch
  cleaned <-
    if isDirectory
      then ioReturn (Left "cannot remove query key scratch: path is a directory")
      else do
        code <- cacheCommand ["/bin/rm", "-f", scratch]
        ioReturn
          ( if code == 0
              then Right ()
              else Left "cannot remove query key scratch"
          )
  ioReturn
    ( case cleaned of
        Right _ -> result
        Left cleanupError -> case result of
          Left error -> Left (error ++ "; " ++ cleanupError)
          Right _ -> Left cleanupError
    )

writeCache :: String -> String -> IO (Either String ())
writeCache path contents =
  do
    writeFile (path ++ ".new") contents
    code <- cacheCommand ["/bin/mv", "-f", path ++ ".new", path]
    ioReturn (if (code == 0) then Right () else Left "cannot publish inference query cache")

writeAtomic :: String -> String -> IO (Either String ())
writeAtomic path contents = writeCache (cachePath path) contents

ensureDirectory :: String -> IO (Either String ())
ensureDirectory path =
  do
    code <- cacheCommand ["/bin/mkdir", "-p", cachePath path]
    ioReturn (if (code == 0) then Right () else Left "cannot create inference cache directory")

runGroups ::
  String ->
  String ->
  String ->
  TypeInventory ->
  Map String (String, Maybe SAnnotation, SExpr) ->
  [[String]] ->
  QueryState ->
  IO (Either String ([Separate.UnitObject], QueryReport))
runGroups crateId compilerHash cacheDir inventory values groups (QueryState available objects inferred reused results) =
  runLoweredGroups
    (namedLoweredQuery crateId compilerHash values)
    cacheDir
    inventory
    groups
    available
    objects
    inferred
    reused
    results

data LoweredQuery state
  = LoweredQuery
      String
      [String]
      [(String, Maybe SAnnotation, SExpr)]
      [(String, XType)]
      ([DataDecl] -> String)
      ([DataDecl] -> Either String Separate.UnitObject)
      (Separate.UnitObject -> Either String state)

namedLoweredQuery crateId compilerHash values available names =
  let members = map (\n -> M.get compareString n values) names
      bindings = selectedBindings members available
      name = groupName crateId names
   in Right
        ( LoweredQuery
            name
            names
            members
            bindings
            (queryKey crateId compilerHash members bindings)
            ( \ds ->
                Inference.compileLoweredGroup
                  name
                  (if null bindings then [] else [dependencyInterface bindings])
                  ds
                  members
            )
            (\object -> foldM Inference.mergeExternal available (Separate.unitBindings (Separate.objectInterface object)))
        )

indexedLoweredQuery = indexedLoweredQueryWith False

indexedLoweredQueryWith strict crateId compilerHash values checked ids = do
  let scope = Source.checkedScope checked; names = map (Source.declName scope) ids; name = groupName crateId names
  members <-
    traverseEither
      ( \i -> case M.lookup Source.compareDecl i values of
          Just m -> Right m
          Nothing -> Left "lowered query member disappeared"
      )
      ids
  (slots, prepared) <-
    Source.slotPrepared
      checked
      ids
      (Source.PreparedGroup members members [] M.empty (map (\n -> (n, [], True)) names) Nothing [])
  let external = Source.groupBindings prepared
      table = referenceTable slots prepared
      owners = M.fromList compareString (zip names ids)
      key ds =
        node
          "MLF-LOWERED-DECLARATIONS-1"
          [ crateId,
            compilerHash,
            list id (referenceDefinitions table),
            list (compose encodeMember (slotMember strict slots table)) members,
            list encodeBinding external,
            encodeDatatypeContext ds
          ]
      infer ds =
        Inference.compileLoweredGroupIndexed
          (compose Separate.fingerprint Pretty.prettyTerm)
          name
          (Source.expectedParameters slots prepared)
          ds
          (zip ids members)
      publish object = do
        delta <-
          traverseEither
            ( \(n, ty) -> case M.lookup compareString n owners of
                Just i -> Right (i, Source.SourceContract ty [] True)
                Nothing -> Left "lowered group changed declaration ownership"
            )
            (Separate.unitBindings (Separate.objectInterface object))
        Right (Source.publishContracts checked delta)
  Right (LoweredQuery name names members external key infer publish)

runLoweredGroups ::
  forall state group.
  (state -> group -> Either String (LoweredQuery state)) ->
  String ->
  TypeInventory ->
  [group] ->
  state ->
  [Separate.UnitObject] ->
  Int ->
  Int ->
  [GroupResult] ->
  IO (Either String ([Separate.UnitObject], QueryReport))
runLoweredGroups prepare cacheDir inventory groups available objects inferred reused results = case groups of
  [] -> ioReturn (Right (reverse objects, QueryReport inferred reused (reverse results)))
  group : rest -> case prepare available group of
    Left error -> ioReturn (Left error)
    Right (LoweredQuery name names members bindings encode infer publish) -> do
      let datatypes = requiredDataIn inventory members bindings
      let key = encode datatypes
      writeFile (cacheDir ++ "/query-key.new") key
      digest <- fileDigest (cacheDir ++ "/query-key.new")
      let destination = (cacheDir ++ ("/" ++ (digest ++ ".mlfq")))
      present <- fileExists destination
      cached <-
        if present
          then readLoweredCache key name bindings datatypes names destination
          else ioReturn (Left "cache miss")
      let result =
            case cached of
              Right object -> Right (True, object)
              Left _ ->
                mapEither (False,) (infer datatypes)
      case result of
        Left error -> ioReturn (Left error)
        Right (hit, object) ->
          do
            saved <-
              if hit
                then ioReturn (Right ())
                else writeLoweredCache destination key object
            case saved of
              Left error -> ioReturn (Left error)
              Right _ ->
                case publish object of
                  Left error -> ioReturn (Left error)
                  Right next ->
                    let semantic =
                          Separate.fingerprint
                            ( list
                                encodeBinding
                                (Separate.unitBindings (Separate.objectInterface object))
                            )
                     in runLoweredGroups
                          prepare
                          cacheDir
                          inventory
                          rest
                          next
                          (object : objects)
                          (inferred + (if hit then 0 else 1))
                          (reused + (if hit then 1 else 0))
                          (GroupResult name names hit semantic digest : results)

compileGroups ::
  String ->
  String ->
  [Separate.UnitInterface] ->
  [DataDecl] ->
  [(String, Maybe SAnnotation, SExpr)] ->
  IO (Either String ([Separate.UnitObject], QueryReport))
compileGroups crateId directory imports datatypes members =
  case Dependency.declarationGroups members of
    Left error -> ioReturn (Left error)
    Right groups ->
      let values = M.fromList compareString (map (\m -> (Source.sourceName m, m)) members)
       in compileLoweredFile
            directory
            imports
            datatypes
            (\types -> Right types)
            (\digest -> namedLoweredQuery crateId digest values)
            groups

compileLoweredFileGroups ::
  String ->
  String ->
  [Separate.UnitInterface] ->
  Inference.LoweredDeclarations ->
  IO (Either String ([Separate.UnitObject], QueryReport))
compileLoweredFileGroups crateId directory imports lowered = case Inference.loweredDeclarationTable lowered of
  Nothing -> compileGroups crateId directory imports (Inference.loweredData lowered) (Inference.loweredValues lowered)
  Just table ->
    let entries = Inference.loweredIdValues lowered
        scope = Source.loweredScope table (map fst entries)
        values = M.fromList Source.compareDecl entries
        initial types = Source.installContracts scope (M.map (\ty -> Source.SourceContract ty [] True) types)
     in case Surface.indexedMemberGroups entries of
          Left e -> ioReturn (Left e)
          Right groups ->
            compileLoweredFile
              directory
              imports
              (Inference.loweredData lowered)
              initial
              (\digest -> indexedLoweredQueryWith True crateId digest values)
              groups

compileLoweredFile directory imports datatypes initialize prepare groups = case do
  inventory <- prepareData datatypes
  types <- foldM Inference.mergeExternal M.empty (concatMap Separate.unitBindings imports)
  available <- initialize types
  ensure (not (eqString directory "")) "inference cache directory is empty"
  Right (inventory, available) of
  Left e -> ioReturn (Left e)
  Right (inventory, available) -> do
    let cacheDir = cachePath directory
    code <- cacheCommand ["/bin/mkdir", "-p", cacheDir]
    if code /= 0
      then ioReturn (Left "cannot create inference cache directory")
      else do
        lock <- acquireFileLock (cacheDir ++ "/.lock")
        result <-
          catchIOError
            ( do
                executable <- getExecutablePath
                compilerHash <- fileDigest executable
                run <- runLoweredGroups (prepare compilerHash) cacheDir inventory groups available [] 0 0 []
                cleanupQueryKey cacheDir run
            )
            (\e -> ioReturn (Left (textFromChars (ioeGetErrorString e))))
        releaseFileLock lock
        ioReturn result

encodeSourceContract (name, contract) =
  node
    "source-contract"
    [encodeBinding (name, Source.contractType contract), list (\x -> x) (Source.contractClasses contract), boolean (Source.contractProtected contract)]

encodeSourceGroup prepared =
  node
    "prepared-source-group"
    (list (\member -> encodeMember (canonicalKeyMember member)) (Source.groupOriginal prepared) : sourceGroupMetadata prepared)

sourceGroupMetadata :: Source.PreparedGroup -> [String]
sourceGroupMetadata = sourceGroupMetadataUsing encodeTypedCandidate

encodeTypedCandidate protectedCandidates (role, candidate, ty) =
  encodeTypedCandidateBinding role candidate protectedCandidates (encodeBinding (candidate, ty))

encodeTypedCandidateBinding role candidate protectedCandidates binding =
  node
    "typed-definition-candidate"
    [encodeRole role, binding, boolean (elem eqString candidate protectedCandidates)]

-- This pool belongs to one parsed-source driver and its current contract map.
-- prepareGroup obtains candidate types and selected group bindings from that
-- exact map. Apply every
-- finalized delta to both maps with the same left bias before the next group;
-- this ownership permits name lookup without repeating structural type checks.
-- Map values and both encoded fields remain lazy, including unused contracts.
data SourceContractEncoding = SourceContractEncoding String String

data SourceContractEncodings = SourceContractEncodings (Map String SourceContractEncoding)

prepareSourceContractEncoding name contract =
  let binding = encodeBinding (name, Source.contractType contract)
   in SourceContractEncoding
        binding
        ( node
            "source-contract"
            [binding, list (\x -> x) (Source.contractClasses contract), boolean (Source.contractProtected contract)]
        )

prepareSourceContractEncodings contracts =
  SourceContractEncodings (M.mapWithKey prepareSourceContractEncoding contracts)

extendSourceContractEncodings contracts (SourceContractEncodings entries) =
  SourceContractEncodings
    ( M.union
        compareString
        (M.mapWithKey prepareSourceContractEncoding contracts)
        entries
    )

cachedSourceContract (SourceContractEncodings entries) pair@(name, _) =
  case M.lookup compareString name entries of
    Just (SourceContractEncoding _ text) -> text
    Nothing -> encodeSourceContract pair

cachedBinding (SourceContractEncodings entries) pair@(name, _) =
  case M.lookup compareString name entries of
    Just (SourceContractEncoding binding _) -> binding
    -- Keep the structural fallback for absent entries. A present entry is
    -- valid only under the driver-owned, synchronized environment invariant.
    Nothing -> encodeBinding pair

cachedTypedCandidate encodings protectedCandidates (role, name, ty) =
  encodeTypedCandidateBinding
    role
    name
    protectedCandidates
    (cachedBinding encodings (name, ty))

sourceGroupMetadataUsing = sourceGroupMetadataWith (\n -> n)

encodeRegistryMetadata :: Map String String -> String
encodeRegistryMetadata registry =
  list
    (\(name, dictionary) -> node "class-dictionary" [name, dictionary])
    (M.toList registry)

sourceGroupMetadataWith token candidateEncoding prepared =
  sourceGroupMetadataWithRegistry
    (encodeRegistryMetadata (Source.groupRegistry prepared))
    token
    candidateEncoding
    prepared

sourceGroupMetadataWithRegistry registryMetadata token candidateEncoding prepared =
  [ registryMetadata,
    list
      ( \(name, classes, protected) ->
          node
            "result-contract"
            [token name, list (\x -> x) classes, boolean protected]
      )
      (Source.groupContracts prepared),
    case Source.groupAuthority prepared of
      Nothing -> node "unchanged-source-or-support" []
      Just (Source.RootAuthority name labels protected candidates protectedCandidates) ->
        node
          "unsigned-source-root"
          [ token name,
            list
              ( \(binder, cls, dictionary) ->
                  node
                    "exact-slot"
                    [binder, cls, dictionary]
              )
              labels,
            boolean protected,
            list (candidateEncoding protectedCandidates) candidates
          ],
    list
      ( \(name, flag) ->
          node
            "raw-parameter-protection"
            [token name, boolean flag]
      )
      (Source.groupParameterProtection prepared)
  ]

sourceGroupKey :: Source.PreparedGroup -> SourceKey
sourceGroupKey = sourceGroupKeyUsing encodeTypedCandidate

sourceGroupKeyUsing = sourceGroupKeyWith canonicalKeyMember

sourceGroupKeyWith project candidateEncoding prepared =
  keyNode
    "prepared-source-group"
    (keyList (\member -> memberKey KeyScope (project member)) (Source.groupOriginal prepared) : map KeyText (sourceGroupMetadataUsing candidateEncoding prepared))

sourceQueryKey crateId compilerHash prepared contracts datatypes =
  sourceQueryKeyWithContext crateId compilerHash prepared contracts (encodeSourceDatatypes datatypes)

sourceQueryKeyWithContext ::
  String ->
  String ->
  Source.PreparedGroup ->
  Map String Source.SourceContract ->
  String ->
  String
sourceQueryKeyWithContext = sourceQueryKeyUsing encodeBinding encodeTypedCandidate encodeSourceContract

sourceQueryKeyUsing bindingEncoding candidateEncoding contractEncoding =
  sourceQueryKeyWithSelection bindingEncoding candidateEncoding (encodeObservedContracts contractEncoding)

encodeObservedContracts contractEncoding observed contracts =
  let relevant = M.filterWithKey (\name _ -> S.member compareString name observed) contracts
   in list contractEncoding (M.toList relevant)

-- Finite file-owned contract and encoding maps have identical domains and
-- receive the same finalized deltas. Ascending observed names preserve the
-- original filtered-map order, while absent names contribute no entry.
cachedObservedContracts (SourceContractEncodings entries) observed contracts =
  list
    (\text -> text)
    ( concatMap
        ( \name -> case M.lookup compareString name entries of
            Just (SourceContractEncoding _ text) -> [text]
            Nothing -> case M.lookup compareString name contracts of
              Nothing -> []
              Just contract -> [encodeSourceContract (name, contract)]
        )
        (S.toList observed)
    )

sourceQueryKeyWithSelection = sourceQueryKeyWithStrict False

sourceQueryKeyWithStrict strict bindingEncoding candidateEncoding observedContractEncoding crateId compilerHash prepared contracts datatypeContext =
  let observed =
        S.fromList
          compareString
          ( append
              (map fst (Source.groupBindings prepared))
              ( append
                  (map fst (Source.groupCandidateBindings prepared))
                  ( concatMap
                      (\member -> Dependency.valueNames (Dependency.observeDeclaration member))
                      (Source.groupOriginal prepared)
                  )
              )
          )
   in let fields member group =
            [ KeyText sourceQueryFormat,
              KeyText crateId,
              KeyText compilerHash,
              keyList (\value -> memberKey KeyScope (member value)) (Source.groupMembers prepared),
              KeyText (list bindingEncoding (Source.groupBindings prepared)),
              KeyText datatypeContext,
              group,
              KeyText (observedContractEncoding observed contracts)
            ]
       in case Source.preparedSlots prepared of
            Nothing ->
              let member = canonicalKeyMemberWith strict
               in pooledSourceKey (fields member (sourceGroupKeyWith member candidateEncoding prepared))
            Just slots ->
              let table = referenceTable slots prepared
                  member = slotMember strict slots table
                  group =
                    keyNode
                      "prepared-declarations-1"
                      ( append
                          [ keyList KeyText (referenceDefinitions table),
                            keyList
                              (\value -> memberKey KeyScope (member value))
                              (Source.groupOriginal prepared)
                          ]
                          (map KeyText (sourceGroupMetadataWith (referenceToken table) candidateEncoding prepared))
                      )
               in pooledSourceKey (fields member group)

sourceQueryKeyWithContractEncodings = sourceQueryKeyCached False

sourceQueryKeyCached strict encodings =
  sourceQueryKeyWithStrict strict (cachedBinding encodings) (cachedTypedCandidate encodings) (cachedObservedContracts encodings)

-- Raw checked inference payloads retain their established validator.
compilePreparedUnit fallback encodings prepared name datatypes = case Source.preparedSlots prepared of
  Just slots ->
    if Source.usesIndexedTerms (Source.slotScope slots)
      then do
        entries <- Source.indexedMembers slots prepared
        let fingerprint = case encodings of
              Nothing -> compose Separate.fingerprint Pretty.prettyTerm
              Just (SourceEncodings pool _) -> Separate.fingerprintTermWithDatatypes pool
        Inference.compileLoweredGroupIndexed fingerprint name (Source.expectedParameters slots prepared) datatypes entries
      else fallback
  Nothing -> fallback

runSourceGroups ::
  String ->
  String ->
  String ->
  TypeInventory ->
  Source.SourcePlan ->
  [[String]] ->
  Map String Source.SourceContract ->
  [Separate.UnitObject] ->
  Int ->
  Int ->
  [GroupResult] ->
  IO (Either String ([Separate.UnitObject], QueryReport, Map String Source.SourceContract))
runSourceGroups
  crateId
  compilerHash
  cacheDir
  inventory
  plan
  groups
  contracts
  objects
  inferred
  reused
  results =
    runSourceGroupsWithEncodings
      Nothing
      crateId
      compilerHash
      cacheDir
      inventory
      plan
      groups
      contracts
      objects
      inferred
      reused
      results

runSourceGroupsWithEncodings ::
  Maybe SourceEncodings ->
  String ->
  String ->
  String ->
  TypeInventory ->
  Source.SourcePlan ->
  [[String]] ->
  Map String Source.SourceContract ->
  [Separate.UnitObject] ->
  Int ->
  Int ->
  [GroupResult] ->
  IO (Either String ([Separate.UnitObject], QueryReport, Map String Source.SourceContract))
runSourceGroupsWithEncodings
  encodings
  crateId
  compilerHash
  cacheDir
  inventory
  plan
  groups
  contracts
  objects
  inferred
  reused
  results =
    runSourceGroupsWithContext
      encodings
      Nothing
      crateId
      compilerHash
      cacheDir
      inventory
      plan
      groups
      contracts
      objects
      inferred
      reused
      results

runSourceGroupsWithContext
  encodings
  datatypeContext
  crateId
  compilerHash
  cacheDir
  inventory
  plan
  groups
  contracts
  objects
  inferred
  reused
  results =
    runSourceGroupsWithOwnedContracts
      encodings
      datatypeContext
      Nothing
      crateId
      compilerHash
      cacheDir
      inventory
      plan
      groups
      contracts
      objects
      inferred
      reused
      results

runSourceGroupsWithOwnedContracts
  encodings
  datatypeContext
  contractEncodings
  crateId
  compilerHash
  cacheDir
  inventory
  plan
  groups
  contracts
  objects
  inferred
  reused
  results =
    runSourceGroupsWithOwnedContext
      encodings
      datatypeContext
      contractEncodings
      Nothing
      crateId
      compilerHash
      cacheDir
      inventory
      plan
      groups
      contracts
      objects
      inferred
      reused
      results

runSourceGroupsWithOwnedContext
  encodings
  datatypeContext
  contractEncodings
  ownedContext
  crateId
  compilerHash
  cacheDir
  inventory
  plan
  groups
  contracts
  objects
  inferred
  reused
  results =
    runSourceGroupsWithReadContext
      encodings
      datatypeContext
      contractEncodings
      ownedContext
      []
      crateId
      compilerHash
      cacheDir
      inventory
      plan
      groups
      contracts
      objects
      inferred
      reused
      results

runSourceGroupsWithReadContext
  encodings
  datatypeContext
  contractEncodings
  ownedContext
  readWindow
  crateId
  compilerHash
  cacheDir
  inventory
  plan
  groups
  contracts
  objects
  inferred
  reused
  results =
    runSourceGroupsPublishing
      DirectRecords
      encodings
      datatypeContext
      contractEncodings
      ownedContext
      readWindow
      crateId
      compilerHash
      cacheDir
      inventory
      plan
      groups
      contracts
      objects
      inferred
      reused
      results

-- Diagnostic source locations are computed lazily on rejection only so the
-- happy path allocates nothing and changes no query-graph keys or hashes.
isRealSourceFile :: String -> Bool
isRealSourceFile path =
  stringLength path > 0 && not (eqString path "<generated>") && not (eqString path "<direct-ast>")

realSpan :: SourceSpan -> Maybe SourceSpan
realSpan span@(SourceSpan _ _ file sl _ _ _) =
  if sl > 0 && isRealSourceFile file then Just span else Nothing

firstSpanInList :: forall a. (a -> Maybe SourceSpan) -> [a] -> Maybe SourceSpan
firstSpanInList f items = case items of
  [] -> Nothing
  x : rest -> case f x of
    Just found -> Just found
    Nothing -> firstSpanInList f rest

firstSpanOr :: Maybe SourceSpan -> Maybe SourceSpan -> Maybe SourceSpan
firstSpanOr a b = case a of Just _ -> a; Nothing -> b

firstRealSpan :: SExpr -> Maybe SourceSpan
firstRealSpan expr = case expr of
  SCallSite _ span inner -> firstSpanOr (realSpan span) (firstRealSpan inner)
  SLocalLambda _ _ body -> firstRealSpan body
  SLocalLet _ rhs body -> firstSpanOr (firstRealSpan rhs) (firstRealSpan body)
  SDeclScope _ body -> firstRealSpan body
  SGivenScope _ body -> firstRealSpan body
  SLam _ _ body -> firstRealSpan body
  SApp fn arg -> firstSpanOr (firstRealSpan fn) (firstRealSpan arg)
  SBindDictionaries _ body -> firstRealSpan body
  SLet _ rhs body -> firstSpanOr (firstRealSpan rhs) (firstRealSpan body)
  SAnn inner _ -> firstRealSpan inner
  SSignature inner _ -> firstRealSpan inner
  SCase scrut alts ->
    firstSpanOr
      (firstRealSpan scrut)
      (firstSpanInList (\(SAlternative _ body) -> firstRealSpan body) alts)
  SDo stmts final ->
    firstSpanOr
      ( firstSpanInList
          ( \stmt -> case stmt of
              SDoBind _ rhs -> firstRealSpan rhs
              SDoThen inner -> firstRealSpan inner
              SDoLet _ _ rhs -> firstRealSpan rhs
              SDoLetRec defs -> firstSpanInList (\(_, _, rhs) -> firstRealSpan rhs) defs
          )
          stmts
      )
      (firstRealSpan final)
  SEquations eqs -> firstSpanInList (\(_, body) -> firstRealSpan body) eqs
  SLetRec defs body ->
    firstSpanOr
      (firstSpanInList (\(_, _, rhs) -> firstRealSpan rhs) defs)
      (firstRealSpan body)
  SLocalRec defs body ->
    firstSpanOr
      (firstSpanInList (\(_, _, rhs) -> firstRealSpan rhs) defs)
      (firstRealSpan body)
  SChecked _ body -> firstRealSpan body
  SSourceDefinition body -> firstRealSpan body
  SSharedBind _ rhs body ok fail ->
    firstSpanOr
      (firstRealSpan rhs)
      (firstSpanOr (firstRealSpan body) (firstSpanOr (firstRealSpan ok) (firstRealSpan fail)))
  SInfixChain head items ->
    firstSpanOr
      (firstRealSpan head)
      ( firstSpanInList
          ( \(SInfixItem _ _ span, rhs) ->
              firstSpanOr (case span of Just s -> realSpan s; Nothing -> Nothing) (firstRealSpan rhs)
          )
          items
      )
  SLeftSection lhs (SInfixItem _ _ span) ->
    firstSpanOr (firstRealSpan lhs) (case span of Just s -> realSpan s; Nothing -> Nothing)
  SRightSection (SInfixItem _ _ span) rhs ->
    firstSpanOr (case span of Just s -> realSpan s; Nothing -> Nothing) (firstRealSpan rhs)
  SUnaryNeg inner -> firstRealSpan inner
  SRecordConstruct _ fields -> firstSpanInList (\(_, rhs) -> firstRealSpan rhs) fields
  SRecordUpdate base fields ->
    firstSpanOr
      (firstRealSpan base)
      (firstSpanInList (\(_, rhs) -> firstRealSpan rhs) fields)
  SGuard cond body fallback ->
    firstSpanOr
      (firstRealSpan cond)
      (firstSpanOr (firstRealSpan body) (firstRealSpan fallback))
  SFixityScope _ body -> firstRealSpan body
  _ -> Nothing

firstGroupSpan :: Source.PreparedGroup -> Maybe SourceSpan
firstGroupSpan prepared =
  firstSpanOr
    (firstSpanInList (\(_, _, body) -> firstRealSpan body) (Source.groupOriginal prepared))
    (firstSpanInList (\(_, _, body) -> firstRealSpan body) (Source.groupMembers prepared))

isUserMemberName :: Maybe String -> String -> Bool
isUserMemberName scriptEntry name =
  stringLength name
    > 0
    && not (eqString name "<crate-entry>")
    && not (stringCodeAt name 0 == 36)
    && not (startsWithText "instance_" name)
    && not (startsWithText "select_" name)
    && not (startsWithText "super_" name)
    && (case scriptEntry of Just entry -> not (eqString name entry); Nothing -> True)

startsWithText :: String -> String -> Bool
startsWithText prefix text =
  let width = stringLength prefix
   in width <= stringLength text && eqString prefix (stringSlice text 0 width)

splitDiagnosticPhase :: String -> (String, String)
splitDiagnosticPhase message =
  let scan prefixes = case prefixes of
        [] -> ("", message)
        prefix : rest ->
          if startsWithText prefix message
            then
              let width = stringLength prefix
               in (prefix, stringSlice message width (stringLength message - width))
            else scan rest
   in scan ["Inference: ", "Resolution: ", "Elaboration: ", "Verification: ", "Parsing: ", "ModuleResolution: "]

attachDiagnosticLocation :: (String -> Maybe String) -> Maybe String -> Source.PreparedGroup -> String -> String
attachDiagnosticLocation memberFile scriptEntry prepared message =
  let location = case firstGroupSpan prepared of
        Just (SourceSpan _ _ file sl sc _ _) ->
          Just (file, file ++ (":" ++ (showInt sl ++ (":" ++ (showInt sc ++ ": ")))))
        Nothing ->
          let members = case Source.groupOriginal prepared of [] -> Source.groupMembers prepared; xs -> xs
           in case members of
                [] -> Nothing
                (memberName, _, _) : _ -> case memberFile memberName of
                  Just file ->
                    if isRealSourceFile file
                      then
                        let label =
                              if isUserMemberName scriptEntry memberName
                                then file ++ (": in " ++ (memberName ++ ": "))
                                else file ++ ": "
                         in Just (file, label)
                      else Nothing
                  Nothing -> Nothing
   in case location of
        Nothing -> message
        Just (file, prefix) -> case splitDiagnosticPhase message of
          (phasePrefix, rest) ->
            if startsWithText (file ++ ":") rest
              then message
              else phasePrefix ++ (prefix ++ rest)

noMemberFile :: String -> Maybe String
noMemberFile _ = Nothing

runSourceGroupsPublishing
  publisher
  encodings
  datatypeContext
  contractEncodings
  ownedContext
  readWindow
  crateId
  compilerHash
  cacheDir
  inventory
  plan
  groups
  contracts
  objects
  inferred
  reused
  results =
    runSourceGroupsPublishingWithFiles
      noMemberFile
      publisher
      encodings
      datatypeContext
      contractEncodings
      ownedContext
      readWindow
      crateId
      compilerHash
      cacheDir
      inventory
      plan
      groups
      contracts
      objects
      inferred
      reused
      results

runSourceGroupsPublishingWithFiles
  memberFile
  publisher
  encodings
  datatypeContext
  contractEncodings
  ownedContext
  readWindow
  crateId
  compilerHash
  cacheDir
  inventory
  plan
  groups
  contracts
  objects
  inferred
  reused
  results = case groups of
    [] -> ioReturn (Right (reverse objects, QueryReport inferred reused (reverse results), contracts))
    names : rest -> case ( case ownedContext of
                             Just owned -> Source.prepareGroupOwned owned plan contracts names
                             Nothing -> case contractEncodings of
                               Nothing -> Source.prepareGroup plan contracts names
                               Just _ -> Source.prepareGroupSparse plan contracts names
                         ) of
      Left error -> ioReturn (Left error)
      Right prepared -> do
        let bindings = Source.groupBindings prepared
        let members = Source.groupMembers prepared
        let datatypes =
              requiredDataIn
                inventory
                members
                (append bindings (Source.groupCandidateBindings prepared))
        let name = groupName crateId names
        let context = case encodings of
              Nothing -> (encodeSourceDatatypes datatypes, Nothing)
              Just pool -> case datatypeContext of
                Nothing -> (encodeSourceDatatypesWithPool pool datatypes, Nothing)
                Just previous -> case reuseDatatypeContext pool previous datatypes of
                  (text, next) -> (text, Just next)
            buildKey = case contractEncodings of
              Nothing -> sourceQueryKeyWithStrict True encodeBinding encodeTypedCandidate (encodeObservedContracts encodeSourceContract)
              Just pool -> sourceQueryKeyCached True pool
            key = buildKey crateId compilerHash prepared contracts (fst context)
        digest <- sourceLookupHash cacheDir key
        if not (validSourceContextDigest digest)
          then ioReturn (Left "cannot fingerprint source inference inputs")
          else do
            let destination = cacheDir ++ "/" ++ digest ++ ".mlfq"
            present <- fileExists destination
            cachedRead <-
              if present
                then do
                  observed <-
                    readLocalSourceUnit
                      False
                      readWindow
                      cacheDir
                      digest
                      (fst context)
                      name
                      bindings
                      datatypes
                      names
                      destination
                  ioReturn
                    ( case observed of
                        (next, _, decoded) -> case ( do
                                                       unit <- decoded
                                                       Source.validatePreparedRaw prepared (Unit.object unit)
                                                       Right unit
                                                   ) of
                          Left error -> ([], Left error)
                          Right object -> (next, Right object)
                    )
                else ioReturn ([], Left "cache miss")
            let cached = snd cachedRead
            let raw = case cached of
                  Right object -> Right (True, object)
                  Left _ ->
                    mapEither
                      (\object -> (False, Unit.pending object))
                      ( compilePreparedUnit
                          ( case encodings of
                              Nothing ->
                                Inference.compileLoweredGroup
                                  name
                                  [dependencyInterface bindings]
                                  datatypes
                                  members
                              Just (SourceEncodings pool _) ->
                                Inference.compileLoweredGroupWithDatatypes
                                  pool
                                  name
                                  [dependencyInterface bindings]
                                  datatypes
                                  members
                          )
                          encodings
                          prepared
                          name
                          datatypes
                      )
            case raw of
              Left error -> ioReturn (Left (attachDiagnosticLocation memberFile Nothing prepared error))
              Right (hit, unit) -> case Source.finishSourceUnit prepared unit of
                Left error -> ioReturn (Left (attachDiagnosticLocation memberFile Nothing prepared error))
                Right finalized -> do
                  saved <-
                    if hit
                      then ioReturn (Right ())
                      else writeSourceRecordWith publisher encodings cacheDir destination digest (fst context) (Unit.object unit)
                  case saved of
                    Left error -> ioReturn (Left error)
                    Right _ -> do
                      let finalObject = Source.finalGroupObject finalized
                      let finalContracts = Source.finalGroupContracts finalized
                      let semantic =
                            Separate.fingerprint
                              ( list
                                  encodeBinding
                                  (Separate.unitBindings (Separate.objectInterface finalObject))
                              )
                      runSourceGroupsPublishingWithFiles
                        memberFile
                        publisher
                        encodings
                        (snd context)
                        ( case contractEncodings of
                            Nothing -> Nothing
                            Just pool -> Just (extendSourceContractEncodings finalContracts pool)
                        )
                        ( case ownedContext of
                            Nothing -> Nothing
                            Just owned -> Just (Source.extendOwnedSourceContext finalContracts owned)
                        )
                        (if hit then fst cachedRead else [])
                        crateId
                        compilerHash
                        cacheDir
                        inventory
                        plan
                        rest
                        (M.union compareString finalContracts contracts)
                        (finalObject : objects)
                        (inferred + (if hit then 0 else 1))
                        (reused + (if hit then 1 else 0))
                        (GroupResult name names hit semantic digest : results)

compileSourceGroups ::
  String ->
  String ->
  [Separate.UnitInterface] ->
  Map String Bool ->
  Source.SourcePlan ->
  IO (Either String ([Separate.UnitObject], QueryReport, Map String Source.SourceContract))
compileSourceGroups crateId directory imports protected originalPlan =
  compileSourceGroupsWithEncodingAndFiles False noMemberFile crateId directory imports protected originalPlan

compileSourceGroupsWithFiles ::
  (String -> Maybe String) ->
  String ->
  String ->
  [Separate.UnitInterface] ->
  Map String Bool ->
  Source.SourcePlan ->
  IO (Either String ([Separate.UnitObject], QueryReport, Map String Source.SourceContract))
compileSourceGroupsWithFiles memberFile crateId directory imports protected originalPlan =
  compileSourceGroupsWithEncodingAndFiles False memberFile crateId directory imports protected originalPlan

-- Internal file-producer entry: the plan was built from finite parsed source
-- and decoded dependencies. Keep the original API independent of any pool.
compileParsedSourceGroups ::
  String ->
  String ->
  [Separate.UnitInterface] ->
  Map String Bool ->
  Source.SourcePlan ->
  IO (Either String ([Separate.UnitObject], QueryReport, Map String Source.SourceContract))
compileParsedSourceGroups crateId directory imports protected originalPlan =
  compileSourceGroupsWithEncodingAndFiles True noMemberFile crateId directory imports protected originalPlan

compileParsedSourceGroupsWithFiles ::
  (String -> Maybe String) ->
  String ->
  String ->
  [Separate.UnitInterface] ->
  Map String Bool ->
  Source.SourcePlan ->
  IO (Either String ([Separate.UnitObject], QueryReport, Map String Source.SourceContract))
compileParsedSourceGroupsWithFiles memberFile crateId directory imports protected originalPlan =
  compileSourceGroupsWithEncodingAndFiles True memberFile crateId directory imports protected originalPlan

compileSourceGroupsWithEncoding ::
  Bool ->
  String ->
  String ->
  [Separate.UnitInterface] ->
  Map String Bool ->
  Source.SourcePlan ->
  IO (Either String ([Separate.UnitObject], QueryReport, Map String Source.SourceContract))
compileSourceGroupsWithEncoding shareEncoding =
  compileSourceGroupsWithEncodingAndFiles shareEncoding noMemberFile

compileSourceGroupsWithEncodingAndFiles ::
  Bool ->
  (String -> Maybe String) ->
  String ->
  String ->
  [Separate.UnitInterface] ->
  Map String Bool ->
  Source.SourcePlan ->
  IO (Either String ([Separate.UnitObject], QueryReport, Map String Source.SourceContract))
compileSourceGroupsWithEncodingAndFiles shareEncoding memberFile crateId directory imports protected originalPlan =
  case Source.initializeProtection originalPlan protected of
    Left error -> ioReturn (Left error)
    Right plan -> case prepareData (Source.planData plan) of
      Left error -> ioReturn (Left error)
      Right inventory -> case foldM
        Inference.mergeExternal
        M.empty
        (concatMap Separate.unitBindings imports) of
        Left error -> ioReturn (Left error)
        Right types -> case Source.initialContracts plan types protected of
          Left error -> ioReturn (Left error)
          Right contracts ->
            if stringLength directory == 0
              then ioReturn (Left "inference cache directory is empty")
              else do
                let cacheDir = cachePath directory
                code <- cacheCommand ["/bin/mkdir", "-p", cacheDir]
                if code /= 0
                  then ioReturn (Left "cannot create inference cache directory")
                  else do
                    lock <- acquireFileLock (cacheDir ++ "/.lock")
                    executable <- getExecutablePath
                    compilerHash <- fileDigest executable
                    let owned = Source.querySourceContext shareEncoding plan contracts
                        encodings =
                          if shareEncoding
                            then Just (prepareSourceEncodings (Source.planData plan))
                            else Nothing
                    result <-
                      if not (validSourceContextDigest compilerHash)
                        then ioReturn (Left "cannot fingerprint source query compiler")
                        else
                          withSourcePublisher
                            cacheDir
                            ( \publisher ->
                                runSourceGroupsPublishingWithFiles
                                  memberFile
                                  publisher
                                  encodings
                                  ( case encodings of
                                      Nothing -> Nothing
                                      Just pool -> Just (emptyDatatypeContextEncoding pool)
                                  )
                                  (if shareEncoding then Just (prepareSourceContractEncodings contracts) else Nothing)
                                  owned
                                  []
                                  crateId
                                  compilerHash
                                  cacheDir
                                  inventory
                                  plan
                                  (Source.filePlanGroups plan owned)
                                  contracts
                                  []
                                  0
                                  0
                                  []
                            )
                    cleaned <- cleanupQueryKey cacheDir result
                    releaseFileLock lock
                    ioReturn cleaned
