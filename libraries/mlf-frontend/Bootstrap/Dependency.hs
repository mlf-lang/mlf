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

module Bootstrap.Dependency where

import qualified Bootstrap.Desugar as Desugar
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Resolved as R
import qualified Bootstrap.ST as ST
import qualified Bootstrap.Set as S
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- Edges point from a declaration to the declarations it needs. Namespace
-- imports and type observations deliberately do not become value SCC edges.
data Observation = Observation [TermRef] [String] [String] [String]

lexicalValueName name =
  let prefix = "$MLF.Infix."
      width = stringLength prefix
      size = stringLength name
      matches i =
        i
          == width
          || (stringCodeAt name i == stringCodeAt prefix i && matches (i + 1))
   in if size >= width && matches 0 then stringSlice name width (size - width) else name

valueRefs (Observation values _ _ _) = values

valueNames observation = map termRefName (valueRefs observation)

expressionNamedReads expression =
  mapMaybe
    ( \ref -> case ref of
        LexicalRef n -> Just n
        _ -> Nothing
    )
    (valueOccurrences True False expression)

typeNames (Observation _ types _ _) = types

constructorNames (Observation _ _ constructors _) = constructors

classNames (Observation _ _ _ classes) = classes

emptyObservation = Observation [] [] [] []

merge (Observation a b c d) (Observation w x y z) =
  Observation (append a w) (append b x) (append c y) (append d z)

-- Type observations have no term references. Match both observation
-- constructors as for merge, while reusing the expression's value field.
observeTypeAfter (Observation vs at ac ak) (Observation _ bt bc bk) =
  Observation vs (append at bt) (append ac bc) (append ak bk)

observeTypeBefore (Observation _ at ac ak) (Observation vs bt bc bk) =
  Observation vs (append at bt) (append ac bc) (append ak bk)

mergeMany observations = foldr merge emptyObservation observations

canonical names = S.toList (S.fromList compareString names)

normalize (Observation a b c d) =
  Observation (S.toList (S.fromList compareRead a)) (canonical b) (canonical c) (canonical d)

compareRead a b = case compareString (termRefName a) (termRefName b) of
  0 -> compareTermRef a b
  order -> order

without values bound = filter (\n -> not (S.member compareString n bound)) values

bindObservation bound (Observation values types constructors classes) =
  Observation
    ( filter
        ( \ref -> case ref of
            LexicalRef n -> not (S.member compareString n bound)
            _ -> True
        )
        values
    )
    types
    constructors
    classes

bindDeclObservation slots (Observation values types constructors classes) =
  let bound = IS.fromList (map V.toInt slots)
   in Observation
        ( filter
            ( \ref -> case ref of
                DeclRef i _ -> not (IS.member (V.toInt i) bound)
                _ -> True
            )
            values
        )
        types
        constructors
        classes

observeType :: SType -> Observation
observeType ty =
  case ty of
    SArrow a b -> merge (observeType a) (observeType b)
    SCon n args ->
      merge (Observation [] [n] [] []) (mergeMany (map observeType args))
    STypeApp a b -> merge (observeType a) (observeType b)
    SForall _ _ a b -> merge (observeType a) (observeType b)
    SQualified predicates body ->
      merge (mergeMany (map observePredicate predicates)) (observeType body)
    _ -> emptyObservation

observePredicate :: SPredicate -> Observation
observePredicate pred = case pred of
  SPredicate n args ->
    merge (Observation [] [] [] [n]) (mergeMany (map observeType args))
  SQuantifiedPredicate _ ctx n args ->
    merge
      (Observation [] [] [] [n])
      (merge (mergeMany (map observePredicate ctx)) (mergeMany (map observeType args)))

observeAnnotation (SAnnotation _ ty) = observeType ty

observeRecursiveMode :: RecursiveMode -> Observation
observeRecursiveMode mode =
  case mode of
    InferRecursive -> emptyObservation
    CheckRecursive annotation -> observeAnnotation annotation

observeOptional value =
  case value of
    Nothing -> emptyObservation
    Just a -> observeAnnotation a

observePattern :: SPattern -> Observation
observePattern pattern =
  case pattern of
    SLocalAsPattern _ inner -> observePattern inner
    SAsPattern _ inner -> observePattern inner
    SLazyPattern inner -> observePattern inner
    SOverloadedStringPattern _ equality conversion ->
      Observation [LexicalRef (lexicalValueName equality), LexicalRef (lexicalValueName conversion)] [] [] []
    SIndexedStringPattern _ equality conversion -> Observation [equality, conversion] [] [] []
    SLocalConstructorPattern n _ -> Observation [] [] [n] []
    SConstructorPattern n _ -> Observation [] [] [n] []
    SNestedPattern n ps ->
      merge (Observation [] [] [n] []) (mergeMany (map observePattern ps))
    SInfixPatternChain first rest ->
      merge
        (observePattern first)
        (mergeMany (map (\(op, p) -> merge (Observation [] [] [op] []) (observePattern p)) rest))
    SRecordPattern con fields ->
      merge
        (Observation [] [] [con] [])
        (mergeMany (map (\(_, p) -> observePattern p) fields))
    SAnnotatedPattern _ a -> observeAnnotation a
    SLocalAnnotatedPattern _ a -> observeAnnotation a
    _ -> emptyObservation

observeExpression :: SExpr -> Observation
observeExpression = observeExpressionWith True

observeExpressionWith includeCandidates = observeSyntax includeCandidates False

-- Prepared input serialization includes declaration markers and their
-- enclosed occurrences. Dependency selection uses only free references.
querySyntaxRefs = valueOccurrences True True

-- Keep the observation constructor's demand separate from the reference
-- list. A scoped subtree may produce a lazy filtered list of candidates.
data ValueOccurrences = NoValueOccurrences | ValueOccurrences [TermRef]

valueOccurrences includeCandidates inventory expression =
  let refsOf values = case values of NoValueOccurrences -> []; ValueOccurrences refs -> refs
      child givens body = case collect givens body NoValueOccurrences of
        NoValueOccurrences -> emptyObservation
        ValueOccurrences refs -> Observation refs [] [] []
      prepend ref rest = case rest of
        NoValueOccurrences -> ValueOccurrences [ref]
        ValueOccurrences refs -> ValueOccurrences (ref : refs)
      -- A complete scope already owns its ordered references. Append only when
      -- an enclosing application has actual work in the following position.
      before values rest = case rest of
        NoValueOccurrences -> ValueOccurrences values
        ValueOccurrences tail -> ValueOccurrences (append values tail)
      collect givens body rest =
        let visit = collect givens
         in case body of
              SSourceDefinition inner -> visit inner rest
              SCallSite _ _ inner -> visit inner rest
              SGivenScope locals inner -> collect locals inner rest
              SApp f a -> visit f (visit a rest)
              SApplyDictionaries f names -> visit (referenceExpr f) (foldr (\n -> visit (SVar n)) rest names)
              SLocalLambda _ _ inner -> visit inner rest
              SLocalLet _ rhs body -> visit rhs (visit body rest)
              SLocalUse _ -> rest
              SLocalRec defs inner -> foldr (\(_, _, rhs) -> visit rhs) (visit inner rest) defs
              SGlobal i n -> prepend (DeclRef i n) rest
              SVar n -> prepend (LexicalRef (lexicalValueName n)) rest
              SConstructor _ -> rest
              SPrimitive _ -> rest
              SIntLit _ -> rest
              SBoolLit _ -> rest
              SStringLit _ -> rest
              SDoubleLit _ -> rest
              _ -> case observeSpineIn givens (child givens) includeCandidates inventory body of
                Observation values _ _ _ -> before values rest
   in refsOf (collect [] expression NoValueOccurrences)

-- A declaration binder hides IDs, while a lexical binder hides spellings.
-- Both file projections use the same masks and visit every form in source
-- observation order, including recursively bound definitions and patterns.
fileValueOccurrences = fileOccurrencesWith True

fileDeclarationOccurrences = fileOccurrencesWith False False

fileOccurrencesWith lexical inventory =
  fileOccurrencesUsing
    lexical
    inventory
    (:)
    ( \visible _ _ (CandidateEnvironment _ entries) rest ->
        foldr
          ( \(_, ref) tail ->
              if visible ref then ref : tail else tail
          )
          rest
          entries
    )
    []

-- Contract selection and Prepared ranks care only about the last read of
-- each identity. A scope seen to the right covers every visible candidate
-- except those hidden at *every* later occurrence. Keep the intersection
-- of those masks so differently shadowed sites still contribute their reads.
lookupScopeOwner :: forall a. ScopeOwner -> ScopeOwnerTable a -> Maybe a
lookupScopeOwner owner (ScopeOwnerTable modules instances global) = case owner of
  ModuleScope i -> IM.lookup (V.toInt i) modules
  InstanceScope i -> IM.lookup (V.toInt i) instances
  GlobalScope -> global

insertScopeOwner :: forall a. ScopeOwner -> a -> ScopeOwnerTable a -> ScopeOwnerTable a
insertScopeOwner owner value (ScopeOwnerTable modules instances global) = case owner of
  ModuleScope i -> ScopeOwnerTable (IM.insert (V.toInt i) value modules) instances global
  InstanceScope i -> ScopeOwnerTable modules (IM.insert (V.toInt i) value instances) global
  GlobalScope -> ScopeOwnerTable modules instances (Just value)

fileLastValueOccurrences = fileLastOccurrencesWith True

fileLastDeclarationOccurrences = fileLastOccurrencesWith False False

fileLastOccurrencesWith lexical inventory expression =
  let one ref (scopes, refs) = (scopes, ref : refs)
      group visible names ids (CandidateEnvironment owner entries) (scopes, refs) =
        let include next =
              ( next,
                foldr
                  ( \(_, ref) tail ->
                      if visible ref then ref : tail else tail
                  )
                  refs
                  entries
              )
            -- Only a masked candidate can become a new read at an earlier site.
            -- Capturing every enclosing binder here compares long, irrelevant
            -- lexical scopes at each wanted under a chain of do continuations.
            maskedCandidate masks@(hidden, masked) (_, ref) = case ref of
              LocalRef _ -> masks
              LexicalRef n ->
                if lexical && S.member compareString n names
                  then let next = S.insert compareString n hidden in seq next (next, masked)
                  else masks
              DeclRef i _ ->
                if IS.member (V.toInt i) ids
                  then let next = IS.insert (V.toInt i) masked in seq next (hidden, next)
                  else masks
         in case lookupScopeOwner owner scopes of
              Nothing -> include (insertScopeOwner owner (foldlStrict maskedCandidate (S.empty, IS.empty) entries) scopes)
              Just (hidden, masked) ->
                if IS.isSubsetOf masked ids && S.isSubsetOf compareString hidden names
                  then (scopes, refs)
                  else include (insertScopeOwner owner (S.intersection compareString hidden names, IS.intersection ids masked) scopes)
      -- Each callback needs its successor's pair before producing a pair of its own.
      -- Record the visible reads in source order, then apply them from right to left.
      -- A group still inspects its environment when its position is visited.
      saveRead ref rest = one ref : rest
      saveGroup visible names ids environment@(CandidateEnvironment _ _) rest =
        group visible names ids environment : rest
      reads = fileOccurrencesUsing lexical inventory saveRead saveGroup [] expression
   in snd (foldlStrict (\state action -> action state) (emptyScopeOwnerTable, []) (reverse reads))

-- Revisit only when a lexical reference needs the mask. Forcing
-- intermediate maps during the scan would inspect unused binder names.
fileBinders names term = case term of
  SLam n _ body -> let next = S.insert compareString n names in seq next (fileBinders next body)
  SLet n (SIntLit _) body -> let next = S.insert compareString n names in seq next (fileBinders next body)
  _ -> names

fileBody term = case term of
  SLam _ _ body -> fileBody body
  SLet _ (SIntLit _) body -> fileBody body
  _ -> term

declarationBinders ids term = case term of
  SDeclScope owners (SLam _ _ body) ->
    let next = foldlStrict (\prior i -> IS.insert (V.toInt i) prior) ids owners
     in seq next (declarationBinders next body)
  _ -> ids

declarationBody term = case term of
  SDeclScope _ (SLam _ _ body) -> declarationBody body
  _ -> term

fileOccurrencesUsing lexical inventory one groupReads empty expression =
  let walk givens names ids term rest =
        let visible ref = case ref of
              LocalRef _ -> False
              LexicalRef n -> lexical && not (S.member compareString n names)
              DeclRef i _ -> not (IS.member (V.toInt i) ids)
            emit ref tail = if visible ref then one ref tail else tail
            dictionaryReads pending after = case pending of
              [] -> after
              n : later ->
                let ref = LexicalRef (lexicalValueName n)
                 in if visible ref then one ref (dictionaryReads later after) else dictionaryReads later after
            visit = walk givens names ids
            bind bound =
              if lexical
                then walk givens (foldlStrict (\prior n -> S.insert compareString n prior) names bound) ids
                else visit
            patternReads pattern tail = foldr emit tail (valueRefs (observePattern pattern))
            row patterns body tail =
              foldr
                patternReads
                (bind (concatMap Desugar.lexicalPatternVariables patterns) body tail)
                patterns
            recursive traverse defs body = traverse body (foldr (\(_, _, rhs) -> traverse rhs) rest defs)
            defNames defs = map (\(name, _, _) -> name) defs
            scoped owners group =
              let hidden = if inventory then ids else foldlStrict (\prior i -> IS.insert (V.toInt i) prior) ids owners
                  within = walk givens names hidden
                  addOwners hints result = if inventory then foldr emit result (zipWith DeclRef owners hints) else result
               in case group of
                    SLam n _ body ->
                      if inventory
                        then addOwners [n] (visit body rest)
                        else walk givens names (declarationBinders ids term) (declarationBody body) rest
                    SLet n rhs body -> addOwners [n] (visit rhs (within body rest))
                    SLetRec defs body -> addOwners (defNames defs) (recursive within defs body)
                    _ -> visit group rest
         in case term of
              SApp f a -> case f of
                SVar n ->
                  let ref = LexicalRef (lexicalValueName n)
                   in if visible ref then one ref (visit a rest) else walk givens names ids a rest
                SIntLit _ -> walk givens names ids a rest
                _ -> visit f (visit a rest)
              SApplyDictionaries f arguments -> visit (referenceExpr f) (dictionaryReads arguments rest)
              SVar n -> if lexical then emit (LexicalRef (lexicalValueName n)) rest else rest
              SLocalLambda _ _ inner -> visit inner rest
              SLocalLet _ rhs body -> visit rhs (visit body rest)
              SLocalUse _ -> rest
              SGlobal i n -> emit (DeclRef i n) rest
              SSourceDefinition body -> visit body rest
              SCallSite _ _ body -> visit body rest
              SSignature body _ -> visit body rest
              SAnn body _ -> visit body rest
              SChecked _ body -> visit body rest
              SLam _ _ body -> walk givens (if lexical then fileBinders names term else names) ids (fileBody body) rest
              SBindDictionaries names body -> bind names body rest
              SLet n rhs body -> case rhs of
                SIntLit _ -> walk givens (if lexical then fileBinders names term else names) ids (fileBody body) rest
                SVar name ->
                  let ref = LexicalRef (lexicalValueName name)
                   in if visible ref
                        then one ref (bind [n] body rest)
                        else walk givens (if lexical then S.insert compareString n names else names) ids body rest
                _ -> visit rhs (bind [n] body rest)
              SDeclScope owners group -> scoped owners group
              SLocalRec defs body -> foldr (\(_, _, rhs) -> visit rhs) (visit body rest) defs
              SLetRec defs body -> recursive (bind (defNames defs)) defs body
              SCase test branches -> visit test (foldr (\(SAlternative p body) -> row [p] body) rest branches)
              SEquations rows -> foldr (\(ps, body) -> row ps body) rest rows
              SDo _ _ -> visit (Desugar.desugarDo term) rest
              SSharedBind p action body binding failure ->
                row [p] body (visit action (visit binding (visit failure rest)))
              SInfixChain first items ->
                -- This projection reads each operator after its RHS. Only
                -- nested groups suspend a suffix of the enclosing chain.
                let start value group pending = case value of
                      SInfixChain inner prefix ->
                        let stack = (Nothing, group) : pending
                         in seq stack (start inner prefix stack)
                      SIntLit _ -> scan group pending
                      _ -> visit value (scan group pending)
                    scan group pending = case group of
                      [] -> case pending of
                        [] -> rest
                        (Nothing, later) : prior -> scan later prior
                        (Just op, later) : prior -> finish op later prior
                      (op@(SInfixItem _ _ _), rhs) : later -> case rhs of
                        SInfixChain inner prefix ->
                          let stack = (Just op, later) : pending
                           in seq stack (start inner prefix stack)
                        SIntLit _ -> finish op later pending
                        _ -> visit rhs (finish op later pending)
                    finish (SInfixItem op isCon _) later pending =
                      if not isCon && lexical
                        then
                          let ref = LexicalRef (lexicalValueName op)
                           in if visible ref then one ref (scan later pending) else scan later pending
                        else scan later pending
                 in start first items []
              SLeftSection e (SInfixItem op isCon _) ->
                visit e (if not isCon && lexical then emit (LexicalRef (lexicalValueName op)) rest else rest)
              SRightSection (SInfixItem op isCon _) e ->
                let withE = visit e rest
                 in if not isCon && lexical then emit (LexicalRef (lexicalValueName op)) withE else withE
              SUnaryNeg e -> visit e rest
              SRecordConstruct _ fields -> foldr (\(_, e) -> visit e) rest fields
              SRecordUpdate e fields -> visit e (foldr (\(_, v) -> visit v) rest fields)
              SGuard cond body fallback -> visit cond (visit body (visit fallback rest))
              SGuardFail -> rest
              SFixityScope _ body -> visit body rest
              SGivenScope locals body -> walk locals names ids body rest
              SWantedScope _ environment ->
                foldr
                  (\name -> emit (LexicalRef name))
                  (groupReads visible names ids environment rest)
                  givens
              SWantedRefs _ entries -> foldr (\(_, ref) -> emit ref) rest entries
              SWanted _ entries -> if lexical then foldr (\(_, n) -> emit (LexicalRef n)) rest entries else rest
              _ -> rest
   in walk [] S.empty IS.empty expression empty

observeSyntax includeCandidates inventory expression =
  observeBefore includeCandidates inventory expression emptyObservation

-- Application subtrees contribute ordered occurrences to four independent lists.
observeBefore = observeBeforeIn []

observeBeforeIn givens includeCandidates inventory expression rest =
  let visit = observeBeforeIn givens includeCandidates inventory
   in case expression of
        SGivenScope locals body -> observeBeforeIn locals includeCandidates inventory body rest
        SSourceDefinition body -> visit body rest
        SCallSite _ _ body -> visit body rest
        SApp f a -> visit f (visit a rest)
        SApplyDictionaries f names -> visit (referenceExpr f) (foldr (\n -> visit (SVar n)) rest names)
        SLocalLambda _ a body -> merge (observeOptional a) (visit body rest)
        SLocalLet _ rhs body -> visit rhs (visit body rest)
        SLocalUse _ -> rest
        SGlobal i n -> case rest of Observation vs ts cs ks -> Observation (DeclRef i n : vs) ts cs ks
        SVar n -> case rest of Observation vs ts cs ks -> Observation (LexicalRef (lexicalValueName n) : vs) ts cs ks
        SConstructor n -> case rest of Observation vs ts cs ks -> Observation vs ts (n : cs) ks
        SPrimitive _ -> rest
        SIntLit _ -> rest
        SBoolLit _ -> rest
        SStringLit _ -> rest
        SDoubleLit _ -> rest
        _ -> merge (observeSpineIn givens (\body -> visit body emptyObservation) includeCandidates inventory expression) rest

observeScoped includeCandidates inventory =
  observeScopedWith (observeSyntax includeCandidates inventory) includeCandidates inventory

observeScopedWith = observeScopedIn []

-- Only the two recursive projections may skip intermediate nodes.
-- A caller-supplied child function still sees its immediate operand.
observeSpineIn givens child includeCandidates inventory expression = case expression of
  SInfixChain first items ->
    -- Demand the first operand, then each item in source order. Fold
    -- their observations back from the right so each list is copied once.
    let save pending items groups = case items of
          [] -> case groups of
            [] -> pending
            next : more -> save pending next more
          (item@(SInfixItem op isCon _), rhs) : later ->
            case seq isCon rhs of
              -- The outer operator precedes the entire inner chain.
              SInfixChain first suffix ->
                save pending ((item, first) : suffix) (later : groups)
              _ -> case child rhs of
                Observation vs ts cs ks ->
                  let piece =
                        if isCon
                          then Observation vs ts (op : cs) ks
                          else Observation (LexicalRef (lexicalValueName op) : vs) ts cs ks
                      next = piece : pending
                   in seq piece (seq next (save next later groups))
        collect head groups = case head of
          SInfixChain inner suffix -> collect inner (suffix : groups)
          _ ->
            let initial = child head
                reversed = save [] [] groups
                later = foldlStrict (\rest piece -> merge piece rest) emptyObservation reversed
             in seq initial (merge initial later)
     in collect first [items]
  SLam n annotation b ->
    -- Check lexical binders from the inside out. A shadowed name is
    -- never forced, and a type-only projection never scans names.
    let visible key names = case names of
          [] -> True
          name : more -> if eqString key name then False else visible key more
        keep names ref = case ref of
          LexicalRef key -> visible key names
          _ -> True
        hide names written ann body =
          let descend pending = case body of
                SLam name next inner -> hide (name : names) pending next inner
                _ -> case child body of
                  Observation vs ts cs ks ->
                    let result = Observation (filter (keep names) vs) ts cs ks
                     in foldlStrict (\rest types -> observeTypeBefore types rest) result pending
           in case ann of
                Nothing -> descend written
                Just a -> let types = observeAnnotation a in seq types (descend (types : written))
     in hide [n] [] annotation b
  _ -> observeScopedIn givens child includeCandidates inventory expression

observeScopedIn givens child includeCandidates inventory expression = case expression of
  SGivenScope locals body -> observeBeforeIn locals includeCandidates inventory body emptyObservation
  SSharedBind pattern action body binding failure ->
    merge
      (observePattern pattern)
      ( merge
          (bindObservation (S.fromList compareString (Desugar.lexicalPatternVariables pattern)) (child body))
          (mergeMany (map child [action, binding, failure]))
      )
  SInfixChain first items ->
    merge
      (child first)
      ( mergeMany
          ( map
              ( \(SInfixItem op isCon _, rhs) ->
                  merge (if isCon then Observation [] [] [op] [] else Observation [LexicalRef (lexicalValueName op)] [] [] []) (child rhs)
              )
              items
          )
      )
  SLeftSection e (SInfixItem op isCon _) ->
    merge (child e) (if isCon then Observation [] [] [op] [] else Observation [LexicalRef (lexicalValueName op)] [] [] [])
  SRightSection (SInfixItem op isCon _) e ->
    merge (if isCon then Observation [] [] [op] [] else Observation [LexicalRef (lexicalValueName op)] [] [] []) (child e)
  SUnaryNeg e -> child e
  SRecordConstruct con fields ->
    merge (Observation [] [] [con] []) (mergeMany (map (\(_, e) -> child e) fields))
  SRecordUpdate e fields ->
    merge (child e) (mergeMany (map (\(_, v) -> child v) fields))
  SGuard cond body fallback -> merge (child cond) (merge (child body) (child fallback))
  SGuardFail -> emptyObservation
  SFixityScope _ body -> child body
  SDeclScope ids group ->
    let bound result = if inventory then result else bindDeclObservation ids result
        owners names result = if inventory then merge (Observation (zipWith DeclRef ids names) [] [] []) result else result
     in case group of
          SLam name annotation body -> owners [name] (merge (observeOptional annotation) (bound (child body)))
          SLet name rhs body -> owners [name] (merge (child rhs) (bound (child body)))
          SLetRec defs body ->
            owners
              (map (\(name, _, _) -> name) defs)
              ( bound
                  ( merge
                      (child body)
                      (mergeMany (map (\(_, mode, rhs) -> merge (observeRecursiveMode mode) (child rhs)) defs))
                  )
              )
          _ -> child group
  SLam n a b ->
    merge (observeOptional a) (bindObservation (S.singleton n) (child b))
  SBindDictionaries names body ->
    bindObservation (S.fromList compareString names) (child body)
  SLet n a b ->
    merge (child a) (bindObservation (S.singleton n) (child b))
  SAnn a t -> observeTypeAfter (child a) (observeAnnotation t)
  SSignature a t -> observeTypeAfter (child a) (observeAnnotation t)
  SCase a branches ->
    merge
      (child a)
      ( mergeMany
          ( map
              ( \(SAlternative p b) ->
                  merge
                    (observePattern p)
                    ( bindObservation
                        (S.fromList compareString (Desugar.lexicalPatternVariables p))
                        (child b)
                    )
              )
              branches
          )
      )
  SEquations rows ->
    mergeMany
      ( map
          ( \(ps, b) ->
              merge
                (mergeMany (map observePattern ps))
                ( bindObservation
                    (S.fromList compareString (concatMap Desugar.lexicalPatternVariables ps))
                    (child b)
                )
          )
          rows
      )
  SDo _ _ -> child (Desugar.desugarDo expression)
  SLocalRec defs body -> merge (child body) (mergeMany (map (\(_, mode, rhs) -> merge (observeRecursiveMode mode) (child rhs)) defs))
  SLetRec declarations body ->
    bindObservation
      (S.fromList compareString (map (\(n, _, _) -> n) declarations))
      ( merge
          (child body)
          ( mergeMany
              ( map
                  (\(_, mode, b) -> merge (observeRecursiveMode mode) (child b))
                  declarations
              )
          )
      )
  SWanted dictionary candidates ->
    Observation (if includeCandidates then map (compose LexicalRef snd) candidates else []) [dictionary] [] []
  SWantedScope dictionary env ->
    Observation (if includeCandidates then map snd (wantedScopeRefs givens env) else []) [dictionary] [] []
  SWantedRefs dictionary candidates -> Observation (if includeCandidates then map snd candidates else []) [dictionary] [] []
  SChecked ty b -> observeTypeBefore (observeType ty) (child b)
  _ -> emptyObservation

-- Typed reads survive a same-spelled local binder. Collect every RHS and
-- pattern operation, without treating a scope's owner IDs as references.
expressionGlobalIds :: SExpr -> [V.Index Declaration]
expressionGlobalIds = occurrenceGlobalIds (valueOccurrences True False)

occurrenceGlobalIds occurrences expression =
  mapMaybe
    ( \ref -> case ref of
        DeclRef i _ -> Just i
        _ -> Nothing
    )
    (occurrences expression)

observeDeclaration (_, annotation, body) =
  normalize (merge (observeOptional annotation) (observeExpression body))

declarationObservations values =
  M.fromList
    compareString
    ( map
        ( \declaration ->
            case declaration of
              (n, _, _) -> (n, observeDeclaration declaration)
        )
        values
    )

declarationEdges values =
  map
    ( \declaration ->
        case declaration of
          (n, _, _) -> (n, valueNames (observeDeclaration declaration))
    )
    values

observeField :: Field -> Observation
observeField field =
  case field of
    Function a b -> merge (observeField a) (observeField b)
    Applied n args ->
      merge (Observation [] [n] [] []) (mergeMany (map observeField args))
    Application a b -> merge (observeField a) (observeField b)
    Quantified _ _ body -> observeField body
    _ -> emptyObservation

observeDatatype declaration =
  let constructors =
        case declaration of
          DataDecl _ _ cs -> cs
          DataDeclK _ _ cs -> cs
   in normalize
        (mergeMany (concatMap (\(ConstructorDecl _ fields) -> map observeField fields) constructors))

observeClass (SClassDecl _ _ supers methods) =
  normalize
    ( merge
        (mergeMany (map observePredicate supers))
        (mergeMany (map (\(_, ty) -> observeType ty) methods))
    )

observeInstance (SInstanceDecl _ context name head methods) =
  normalize
    ( merge
        (observePredicate (SPredicate name head))
        ( merge
            (mergeMany (map observePredicate context))
            (mergeMany (map (\(_, expression) -> observeExpression expression) methods))
        )
    )

-- Names are resolved once at the graph boundary. Both the row table and
-- each edge row are dense immutable vectors. IDs live only in this graph.
data EdgeSlot = EdgeSlot

data Rows d = Rows (V.IndexVec d (V.IndexVec EdgeSlot (V.Index d)))

data NamedGraph d a = NamedGraph (Map String (V.Index d)) (V.IndexVec d a) (Rows d)

buildGraph ::
  forall d a.
  (a -> String) ->
  (a -> [String]) ->
  (String -> Maybe (V.Index d)) ->
  [a] ->
  NamedGraph d a
buildGraph name dependencies missing values =
  let nodes = V.fromList values
      names = M.fromList compareString (zipWith (\node i -> (name node, i)) values (V.indices nodes))
      resolve key = case M.lookup compareString key names of
        Just i -> Just i
        Nothing -> missing key
      rows = V.fromList (map (\node -> V.fromList (mapMaybe resolve (dependencies node))) values)
   in NamedGraph names nodes (Rows rows)

graphNodes :: forall d a. NamedGraph d a -> V.IndexVec d a
graphNodes (NamedGraph _ nodes _) = nodes

graphRows :: forall d a. NamedGraph d a -> Rows d
graphRows (NamedGraph _ _ rows) = rows

graphId :: forall d a. NamedGraph d a -> String -> Maybe (V.Index d)
graphId (NamedGraph names _ _) name = M.lookup compareString name names

neighbors :: forall d. Rows d -> V.Index d -> [V.Index d]
neighbors (Rows rows) i = V.toList (V.at rows i)

-- Roots and rows have a specified order. The explicit stack avoids native
-- call-stack growth on deep import chains. Leave prepends to finish order.
data Visit d = Enter (V.Index d) | Leave (V.Index d)

finish ::
  forall s d.
  Rows d ->
  V.Builder s d Bool ->
  [Visit d] ->
  [V.Index d] ->
  ST s [V.Index d]
finish rows seen pending ordered = case pending of
  [] -> stReturn ordered
  Leave i : rest -> finish rows seen rest (i : ordered)
  Enter i : rest ->
    stBind
      (V.get seen i)
      ( \marked ->
          if marked
            then finish rows seen rest ordered
            else
              stBind
                (V.set seen i True)
                ( \_ ->
                    finish
                      rows
                      seen
                      ( foldr
                          (\j next -> Enter j : next)
                          (Leave i : rest)
                          (neighbors rows i)
                      )
                      ordered
                )
      )

finishOrder :: forall d. Rows d -> [V.Index d] -> [V.Index d]
finishOrder (Rows rows) roots =
  runST
    ( stBind
        (V.filled (V.count rows) False)
        ( \seen ->
            finish (Rows rows) seen (map Enter roots) []
        )
    )

-- Path-based SCCs (Gabow). A positive mark is an open DFS preorder,
-- zero is unseen, and -1 is closed. Boundaries are candidate SCC roots.
-- An edge to an open vertex merges all boundaries discovered after it.
-- Closing a surviving root emits exactly one component, in finish order.
data ModuleVertex = ModuleVertex

componentsById :: forall d. Rows d -> [V.Index d] -> [[V.Index d]]
componentsById (Rows rows) roots =
  runST
    ( stBind
        (V.filled (V.count rows) 0)
        ( \marks ->
            scanComponents rows marks 1 (map Enter roots) [] [] []
        )
    )

scanComponents ::
  forall s d.
  V.IndexVec d (V.IndexVec EdgeSlot (V.Index d)) ->
  V.Builder s d Int ->
  Int ->
  [Visit d] ->
  [V.Index d] ->
  [(V.Index d, Int)] ->
  [[V.Index d]] ->
  ST s [[V.Index d]]
scanComponents rows marks serial pending open boundaries groups = case pending of
  [] -> stReturn (reverse groups)
  Enter i : rest ->
    stBind
      (V.get marks i)
      ( \mark ->
          if mark == 0
            then
              stBind
                (V.set marks i serial)
                ( \_ ->
                    let next = serial + 1
                        tasks =
                          foldr
                            (\j more -> Enter j : more)
                            (Leave i : rest)
                            (V.toList (V.at rows i))
                     in seq next (scanComponents rows marks next tasks (i : open) ((i, serial) : boundaries) groups)
                )
            else
              -- Consume each back edge now. Deferring a whole row of
              -- boundary updates until Leave can exhaust the native stack.
              let next = if mark < 0 then boundaries else dropWhile (\entry -> snd entry > mark) boundaries
               in seq next (scanComponents rows marks serial rest open next groups)
      )
  Leave i : rest -> case boundaries of
    (root, _) : older ->
      if V.toInt root == V.toInt i
        then
          stBind
            (closeComponent marks root open [])
            ( \(members, remaining) ->
                scanComponents rows marks serial rest remaining older (members : groups)
            )
        else scanComponents rows marks serial rest open boundaries groups
    [] -> panic "missing SCC boundary"

closeComponent ::
  forall s d.
  V.Builder s d Int ->
  V.Index d ->
  [V.Index d] ->
  [V.Index d] ->
  ST s ([V.Index d], [V.Index d])
closeComponent marks root open members = case open of
  [] -> panic "missing open SCC root"
  i : rest ->
    stBind
      (V.set marks i (0 - 1))
      ( \_ ->
          if V.toInt i == V.toInt root
            then stReturn (i : members, rest)
            else closeComponent marks root rest (i : members)
      )

-- SCCs close dependency-first. All members of a component share one
-- immutable reach set. Internal edges still point to empty slots until
-- the entire component is published; external successors are complete.
reachTable :: forall d. Rows d -> V.IndexVec d IntSet
reachTable rows@(Rows table) =
  runST
    ( stBind
        (V.filled (V.count table) IS.empty)
        ( \closed ->
            stBind
              (ST.map_ (closeReach rows closed) (componentsById rows (V.indices table)))
              ( \_ ->
                  V.freeze closed
              )
        )
    )

closeReach :: forall s d. Rows d -> V.Builder s d IntSet -> [V.Index d] -> ST s ()
closeReach rows closed group =
  let addEdge reached j =
        stBind
          (V.get closed j)
          ( \child ->
              let next = IS.union reached child in seq next (stReturn next)
          )
      addMember reached i = ST.fold addEdge (IS.insert (V.toInt i) reached) (neighbors rows i)
   in stBind
        (ST.fold addMember IS.empty group)
        ( \reached ->
            ST.map_ (\i -> V.set closed i reached) group
        )

-- Repeated keys select the last entry. Roots, outgoing rows and group
-- members are lexical, independently of source declaration order.
nameGraph :: forall d. [(String, [String])] -> NamedGraph d (String, [String])
nameGraph entries =
  let values = M.toList (M.fromList compareString entries)
      nodes = V.fromList values
      names = M.fromDistinctAscList (zipWith (\entry i -> (fst entry, i)) values (V.indices nodes))
      row entry =
        V.fromList
          ( map
              V.fromInt
              ( IS.toAscList
                  ( foldlStrict
                      ( \seen name ->
                          case M.lookup compareString name names of
                            Nothing -> seen
                            Just j -> IS.insert (V.toInt j) seen
                      )
                      IS.empty
                      (snd entry)
                  )
              )
          )
   in NamedGraph names nodes (Rows (V.fromList (map row values)))

declarationGraph :: [(String, [String])] -> NamedGraph Declaration (String, [String])
declarationGraph = nameGraph

moduleGraph :: [(String, [String])] -> NamedGraph ModuleVertex (String, [String])
moduleGraph = nameGraph

recursiveLocalReads = recursiveLocalReadsUsing False

-- Local recursion is also checked after class lowering, when dictionary
-- applications and declaration scope markers can enclose the same slots.
-- Keep the original source dependency pass independent of those terms.
recursiveLocalReadsUsing lowered expression =
  let extend bound (Binder i _) = IS.insert (V.toInt i) bound
      branch bound (SAlternative p rhs) rest = walk (foldlStrict extend bound (Desugar.equationBinders p)) rhs rest
      walk bound term rest =
        let visit = walk bound
         in case term of
              SLocalUse b@(Binder i _) -> if IS.member (V.toInt i) bound then rest else LocalRef b : rest
              SLocalLambda binder _ body -> walk (extend bound binder) body rest
              SLocalLet binder rhs body -> visit rhs (walk (extend bound binder) body rest)
              SLocalRec defs body ->
                let scope = foldlStrict (\known (b, _, _) -> extend known b) bound defs
                 in foldr (\(_, _, rhs) -> walk scope rhs) (walk scope body rest) defs
              -- Pattern compilation can introduce named bindings around indexed calls.
              -- A named binder cannot shadow a local slot.
              SDeclScope _ body -> if lowered then visit body rest else rest
              SChecked _ body -> if lowered then visit body rest else rest
              SGivenScope _ body -> if lowered then visit body rest else rest
              SBindDictionaries _ body -> if lowered then visit body rest else rest
              SApplyDictionaries ref _ -> case ref of
                LocalRef binder -> if lowered then visit (SLocalUse binder) rest else rest
                _ -> rest
              SLam _ _ body -> visit body rest
              SLet _ rhs body -> visit rhs (visit body rest)
              SLetRec defs body -> foldr (\(_, _, rhs) -> visit rhs) (visit body rest) defs
              SApp f x -> visit f (visit x rest)
              SCallSite _ _ body -> visit body rest
              SSourceDefinition body -> visit body rest
              SAnn body _ -> visit body rest
              SSignature body _ -> visit body rest
              SCase value arms -> visit value (foldr (branch bound) rest arms)
              SSharedBind p action body method failure ->
                visit action (branch bound (SAlternative p body) (visit method (visit failure rest)))
              SInfixChain first items -> visit first (foldr (\(_, rhs) -> visit rhs) rest items)
              SLeftSection e _ -> visit e rest
              SRightSection _ e -> visit e rest
              SUnaryNeg e -> visit e rest
              SRecordConstruct _ fields -> foldr (\(_, e) -> visit e) rest fields
              SRecordUpdate e fields -> visit e (foldr (\(_, v) -> visit v) rest fields)
              SGuard cond body fallback -> visit cond (visit body (visit fallback rest))
              SGuardFail -> rest
              SFixityScope _ body -> visit body rest
              _ -> rest
   in walk IS.empty expression []

-- Keep the established traversal order for declaration and named inputs.
-- Recursive local members use their resolved slot for both ranks and edges.
recursiveMemberGroups :: forall a b. (a -> [TermRef]) -> [(TermRef, b, a)] -> [[(TermRef, b, a)]]
recursiveMemberGroups _ [] = []
recursiveMemberGroups _ [member] = [[member]]
recursiveMemberGroups reads definitions =
  let ref (name, _, _) = name
      order x y = case (ref x, ref y) of
        (LocalRef _, LocalRef _) -> compareTermRef (ref x) (ref y)
        _ -> compareString (termRefName (ref x)) (termRefName (ref y))
      ordered = sortBy order definitions
      nodes = V.fromList ordered
      ranks = M.fromList compareTermRef (zip (map ref ordered) (V.indices nodes))
      row (_, _, rhs) =
        V.fromList
          ( map
              V.fromInt
              ( IS.toAscList
                  ( IS.fromList
                      (map V.toInt (mapMaybe (\r -> M.lookup compareTermRef r ranks) (reads rhs)))
                  )
              )
          )
      groups = componentsById (Rows (V.fromList (map row ordered))) (V.indices nodes)
   in map (\group -> map (V.at nodes) (sortBy (\i j -> compareInt (V.toInt i) (V.toInt j)) group)) groups

components :: [(String, [String])] -> [[String]]
components entries = case entries of
  [] -> []
  [(name, _)] -> [[name]]
  _ -> groupNames (declarationGraph entries)

groupNames :: forall d. NamedGraph d (String, [String]) -> [[String]]
groupNames graph =
  let nodes = graphNodes graph
      rows = graphRows graph
      groups = componentsById rows (V.indices nodes)
   in map (\group -> sortBy compareString (map (\i -> fst (V.at nodes i)) group)) groups

-- Semantic declaration IDs belong to one resolution. Source occurrences
-- already carry them. Later class-support bindings extend the same domain.
data DeclOrder = DeclOrder

-- Each slot owns its canonical spelling and stable definition key. A
-- resolved entity can share its *printed* name with an inactive import.
-- Only the stable keys cross a resolution or link-session boundary.
data Symbols
  = Symbols
      (V.IndexVec Declaration String)
      [V.Index Declaration]
      (IntMap (Maybe String))
      (V.IndexVec Declaration (String, String))

symbolNodes (Symbols nodes _ _ _) = nodes

symbolName symbols = V.at (symbolNodes symbols)

symbolKey (Symbols _ _ _ labels) i = fst (V.at labels i)

symbolDisplay (Symbols _ _ _ labels) i = snd (V.at labels i)

symbolKeyIndex table =
  M.fromList
    compareString
    (map (\i -> (symbolKey table i, i)) (V.indices (symbolNodes table)))

checkedDeclId :: Symbols -> Int -> Either String (V.Index Declaration)
checkedDeclId table number =
  if number >= 0 && number < V.count (symbolNodes table)
    then Right (V.fromInt number)
    else Left "declaration slot out of bounds"

compareSlots nodes i j = compareString (V.at nodes i) (V.at nodes j)

symbolsWithLabels entries =
  let nodes = V.fromList (map (\(name, _, _, _) -> name) entries)
      indices = V.indices nodes
      methods =
        mapMaybe
          (\((_, _, _, method), i) -> if method then Just (V.toInt i, Nothing) else Nothing)
          (zip entries indices)
      labels = V.fromList (map (\(_, key, display, _) -> (key, display)) entries)
   in Symbols nodes (sortBy (compareSlots nodes) indices) (IM.fromList methods) labels

symbolsWithKeys entries = symbolsWithLabels (map (\(name, key, method) -> (name, key, name, method)) entries)

withMethodOwners (Symbols nodes order methods keys) owners =
  Symbols nodes order (foldlStrict (\table (i, owner) -> IM.insert (V.toInt i) (Just owner) table) methods owners) keys

methodOwner (Symbols _ _ methods _) i = case IM.lookup (V.toInt i) methods of
  Just owner -> owner
  Nothing -> Nothing

methodKeyCompare = comparePair compareString compareString

-- Named adapters and standalone link sessions already have stable names.
symbols entries = symbolsWithKeys (map (\(n, m) -> (n, n, m)) entries)

-- Generated names are qualified by their owner at the lowering boundary.
-- The returned slots belong to the new snapshot, in the caller's order.
appendSymbols original@(Symbols nodes order methods keys) names = case names of
  [] -> (original, [])
  _ ->
    let allNodes = V.fromList (append (V.toList nodes) names)
        allKeys = V.fromList (append (V.toList keys) (map (\name -> (name, name)) names))
        extra = map V.fromInt (range (V.count nodes) (V.count allNodes - 1))
        cmp = compareSlots allNodes
     in (Symbols allNodes (mergeBy cmp order (sortBy cmp extra)) methods allKeys, extra)

extendSymbols table names = fst (appendSymbols table names)

-- Visibility belongs to the defining declaration. Only active definitions
-- enter the adapter used by the named surface/class lowering boundary.
data ClassContext = ClassContext GeneratedTable Bool (V.Index Declaration -> Maybe ([String], Bool))

data ScopeRows a
  = ScopeRows
      (V.IndexVec Declaration (Maybe (V.Index DefiningScope)))
      (V.IndexVec InstancePosition (V.Index DefiningScope))
      (V.IndexVec DefiningScope (Maybe (V.Index Declaration), a))

data ValueScopes a
  = NamedScopes (Map String a)
  | IndexedScopes Bool (Maybe ClassContext) Symbols (Map String (V.Index Declaration)) (ScopeRows a)

indexedScopes symbols entries =
  indexedScopeGroups symbols (map (\(i, value) -> ([i], value)) entries)

indexedScopeGroups :: forall a. Symbols -> [([V.Index Declaration], a)] -> ValueScopes a
indexedScopeGroups symbols groups =
  indexedScopeRows symbols (V.fromList (filter (\group -> not (null (fst group))) groups)) (V.fromList [])

-- The instance-owner sequence follows the unmodified instance inventory,
-- including imported declarations. An instance-only module has a real row.
indexedModuleScopes symbols declarations instanceOwners scopeOf =
  let defined = S.fromList compareString (map fst declarations)
      extra = S.toList (S.difference compareString (S.fromList compareString instanceOwners) defined)
      modules = V.fromList (append declarations (map (\name -> (name, [])) extra))
      ids = M.fromList compareString (map (\i -> (fst (V.at modules i), i)) (V.indices modules))
      rows = V.fromList (map (\(name, bindings) -> (bindings, scopeOf name)) (V.toList modules))
      instances = V.fromList (map (\name -> M.get compareString name ids) instanceOwners)
   in indexedScopeRows symbols rows instances

indexedScopeRows symbols groups instances =
  let members = concatMap (\group -> map (\i -> (i, group)) (fst (V.at groups group))) (V.indices groups)
      names = M.fromList compareString (map (\(i, _) -> (symbolName symbols i, i)) members)
      owners =
        runST
          ( stBind
              (V.filled (V.count (symbolNodes symbols)) Nothing)
              ( \rows ->
                  stBind (ST.map_ (\(i, group) -> V.set rows i (Just group)) members) (\_ -> V.freeze rows)
              )
          )
      values = V.fromList (map (\(ids, value) -> (listToMaybe ids, value)) (V.toList groups))
   in IndexedScopes True Nothing symbols names (ScopeRows owners instances values)

rowScope (ScopeRows owners _ values) i =
  mapOptional (\group -> snd (V.at values group)) (V.at owners i)

lookupInstanceScope scopes position = case scopes of
  NamedScopes _ -> Nothing
  IndexedScopes _ _ _ _ (ScopeRows _ instances values) ->
    if position < 0 || position >= V.count instances
      then Nothing
      else Just (snd (V.at values (V.at instances (V.fromInt position))))

mapScopes f = mapScopesWithId (\_ value -> f value)

mapScopesWithId :: forall a b. (Maybe (V.Index Declaration) -> a -> b) -> ValueScopes a -> ValueScopes b
mapScopesWithId f = mapScopeRows (\_ owner -> f owner)

mapDefiningScopes :: forall a b. (Maybe (V.Index DefiningScope) -> a -> b) -> ValueScopes a -> ValueScopes b
mapDefiningScopes f = mapScopeRows (\group _ -> f group)

mapScopeRows f scopes = case scopes of
  NamedScopes named -> NamedScopes (M.map (f Nothing Nothing) named)
  IndexedScopes top tableId symbols names (ScopeRows owners instances values) ->
    let project group = case V.at values group of
          (owner, value) -> (owner, f (Just group) owner value)
     in IndexedScopes top tableId symbols names (ScopeRows owners instances (V.fromList (map project (V.indices values))))

namedScopes scopes = case scopes of
  NamedScopes named -> named
  IndexedScopes _ _ _ names table ->
    M.map
      ( \i -> case rowScope table i of
          Just a -> a
          Nothing -> panic "inactive declaration scope"
      )
      names

lookupScope name scopes = case scopes of
  NamedScopes named -> M.lookup compareString name named
  IndexedScopes _ _ _ names table -> case M.lookup compareString name names of
    Nothing -> Nothing
    Just i -> rowScope table i

scopeAt scopes i = case scopes of
  IndexedScopes _ _ _ _ table -> rowScope table i
  NamedScopes _ -> panic "named visibility has no declaration IDs"

scopeContext scopes = case scopes of
  NamedScopes _ -> Nothing
  IndexedScopes _ context _ _ _ -> context

scopeGeneration scopes = mapOptional (\(ClassContext table _ _) -> table) (scopeContext scopes)

scopeContract scopes i = case scopeContext scopes of
  Nothing -> Nothing
  Just (ClassContext _ _ read) -> read i

withScopeContext context scopes = case scopes of
  NamedScopes _ -> scopes
  IndexedScopes top _ symbols names rows -> IndexedScopes top context symbols names rows

nestedScopes scopes = case scopes of
  IndexedScopes _ generated symbols names table -> IndexedScopes False generated symbols names table
  NamedScopes _ -> scopes

bindingScope scopes name copied fallback = case scopes of
  IndexedScopes False _ _ _ _ -> if copied then fromMaybe fallback (lookupScope name scopes) else fallback
  _ -> fromMaybe fallback (lookupScope name scopes)

lookupSourceScope scopes i = case scopes of
  NamedScopes _ -> Nothing
  IndexedScopes _ _ _ _ rows@(ScopeRows owners _ _) ->
    if V.toInt i < 0 || V.toInt i >= V.count owners then Nothing else rowScope rows i

scopeForBinder scopes ref copied fallback = case ref of
  DeclRef i name -> case scopes of
    NamedScopes _ -> bindingScope scopes name copied fallback
    IndexedScopes _ _ _ _ _ -> fromMaybe fallback (lookupSourceScope scopes i)
  LocalRef _ -> fallback
  LexicalRef name -> bindingScope scopes name copied fallback

data Bound = Bound (V.Index Declaration) (Maybe SAnnotation) (R.Expr Declaration)

boundId (Bound i _ _) = i

boundValue symbols (Bound i annotation rhs) =
  let name = symbolName symbols
   in (name i, annotation, R.namedExpr name rhs)

data BoundValues = BoundValues Symbols [Bound]

boundValues (BoundValues symbols rows) = map (boundValue symbols) rows

appendBoundWithId (BoundValues old rows) name rhs =
  case appendSymbols old [name] of
    (table, [i]) -> (i, BoundValues table (append rows [Bound i Nothing rhs]))
    _ -> panic "missing appended declaration slot"

appendBound values name rhs = snd (appendBoundWithId values name rhs)

-- Class generation owns the slots of its local outputs. Interface-only
-- selectors and dictionaries join the same table as imported bindings.
data GeneratedTable
  = GeneratedTable
      Symbols
      [V.Index Declaration]
      (Map String (V.Index Declaration))
      (Map String (V.Index Declaration))
      (V.IndexVec Declaration (Maybe (V.Index Declaration, [String])))

generatedSymbols (GeneratedTable symbols _ _ _ _) = symbols

generatedSlots (GeneratedTable _ slots _ _ _) = slots

generatedNameId (GeneratedTable _ _ names _ _) name = M.lookup compareString name names

generatedImportId (GeneratedTable _ _ _ imports _) name = M.lookup compareString name imports

selectorEntry (GeneratedTable _ _ _ _ selectors) i = V.at selectors i

selectorId table i = mapOptional fst (selectorEntry table i)

generatedTable base sources supportNames imports methods =
  let entries =
        mapMaybe
          ( \(name, binding) -> case snd binding of
              owner : _ -> Just ((owner, name), binding)
              [] -> Nothing
          )
          (M.toList methods)
   in generatedTableFor base sources supportNames imports methods (M.fromList methodKeyCompare entries)

generatedTableFor base sources supportNames imports methods ownedMethods =
  let nodes = symbolNodes base
      start = V.count nodes
      byId i = (symbolName base i, i)
      active = M.fromList compareString (map byId sources)
      owners = IS.fromList (map V.toInt sources)
      inactive = filter (\i -> not (IS.member (V.toInt i) owners)) (V.indices nodes)
      available = symbolKeyIndex base
      missing = filter (\n -> not (M.member compareString n available)) imports
      symbols = extendSymbols base (append supportNames missing)
      support = map V.fromInt (range start (start + length supportNames - 1))
      extra = map V.fromInt (range (start + length supportNames) (V.count (symbolNodes symbols) - 1))
      assigned ids = M.fromList compareString (map (\i -> (symbolName symbols i, i)) ids)
      keys = M.union compareString (assigned extra) available
      external = M.fromList compareString (map (\key -> (key, M.get compareString key keys)) imports)
      names =
        M.union
          compareString
          active
          ( M.union
              compareString
              (assigned support)
              (M.union compareString keys (M.fromList compareString (map byId inactive)))
          )
      choose i = case ( case methodOwner base i of
                          Nothing -> M.lookup compareString (symbolName base i) methods
                          Just owner -> M.lookup methodKeyCompare (owner, symbolName base i) ownedMethods
                      ) of
        Nothing -> Nothing
        Just (name, classes) -> mapOptional (\j -> (j, classes)) (M.lookup compareString name names)
      selectors = case base of
        Symbols _ _ methodIds _ ->
          runST
            ( stBind
                (V.filled (V.count (symbolNodes symbols)) Nothing)
                ( \rows ->
                    stBind
                      ( ST.map_
                          (\n -> let i = V.fromInt n in V.set rows i (choose i))
                          (IM.keys methodIds)
                      )
                      (\_ -> V.freeze rows)
                )
            )
   in GeneratedTable symbols support names external selectors

scopeOwnerId scopes name = case scopes of
  IndexedScopes _ _ _ names _ -> M.lookup compareString name names
  NamedScopes _ -> Nothing

-- Only later-generated syntax arrives by spelling. Source edges use the
-- Global leaf of the resolved expression directly.
namedRank ::
  V.IndexVec Declaration String ->
  V.IndexVec DeclOrder (V.Index Declaration) ->
  String ->
  Maybe (V.Index DeclOrder)
namedRank nodes order name =
  let search lo hi =
        if lo >= hi
          then Nothing
          else
            let mid = lo + quotInt (hi - lo) 2
                rank = V.fromInt mid
                cmp = compareString name (V.at nodes (V.at order rank))
             in if cmp < 0 then search lo mid else if cmp > 0 then search (mid + 1) hi else Just rank
   in search 0 (V.count order)

uniqueSlots nodes ordered = case ordered of
  i : rest@(j : _) -> compareSlots nodes i j /= 0 && uniqueSlots nodes rest
  _ -> True

-- Keep the resolver's IDs even when a later selector sorts before a source
-- declaration. Dense lexical ranks order DFS roots, siblings and members.
resolvedGroups ::
  BoundValues ->
  [(String, [String])] ->
  Map String (String, [String]) ->
  Map String [String] ->
  Either String (Symbols, [[(V.Index Declaration, Bool)]])
resolvedGroups bindings generated methods scopes = resolvedGroupsInScopes bindings generated methods (NamedScopes scopes)

-- Source and support graphs use different active declarations and selector
-- targets. They can share the first occurrence of every checked source ID.
data DeclarationGraph = DeclarationGraph Symbols [V.Index Declaration] (Rows Declaration)

data SourceEdges = SourceEdges BoundValues [(V.Index Declaration, Maybe [V.Index Declaration])] DeclarationGraph

checkedSourceEdges bindings@(BoundValues base bound) =
  let valid i = V.toInt i >= 0 && V.toInt i < V.count (symbolNodes base)
      checked seen kept refs = case refs of
        [] -> Just (reverse kept)
        i : rest ->
          if not (valid i)
            then Nothing
            else
              let key = V.toInt i
               in if IS.member key seen
                    then checked seen kept rest
                    else checked (IS.insert key seen) (i : kept) rest
      sourceIds (Bound i _ rhs) =
        (i, if valid i then checked IS.empty [] (R.references rhs) else Nothing)
      references = map sourceIds bound
      active = IS.fromList (map (compose V.toInt boundId) bound)
      order = activeOrder base active
      present (i, ids) = mapOptional (i,) ids
   in SourceEdges bindings references (indexedDeclarationGraph base order (mapMaybe present references))

-- Imported selectors and candidate dictionaries often occur in every
-- scope. Only a change to an active local edge can alter the source SCCs.
preservesSourceEdges (SourceEdges (BoundValues _ members) references _) generation targets =
  let active = IS.fromList (map (compose V.toInt boundId) members)
      local i = IS.member (V.toInt i) active
      unchanged i = case selectorId generation i of
        Nothing -> True
        Just j -> V.toInt i == V.toInt j || (not (local i) && not (local j))
      sameRow (i, ids) = case ids of
        Nothing -> False
        Just direct -> all unchanged direct && not (any local (targets i))
   in null (generatedSlots generation) && all sameRow references

resolvedGroupsInScopes bindings = resolvedGroupsFromScopes (checkedSourceEdges bindings)

resolvedGroupsFromScopes edges@(SourceEdges (BoundValues base bound) _ _) generated methods scopes =
  let generation = generatedTable base (map boundId bound) (map fst generated) [] methods
      targets i =
        mapMaybe
          (generatedNameId generation)
          ( fromMaybe
              []
              ( case scopes of
                  NamedScopes values -> M.lookup compareString (symbolName base i) values
                  IndexedScopes _ _ _ _ _ -> scopeAt scopes i
              )
          )
   in resolvedGroupsFrom edges generation generated targets

resolvedGroupsWith bindings = resolvedGroupsFrom (checkedSourceEdges bindings)

resolvedGroupsFrom edges generation generated targets =
  mapEither fst (resolvedGroupsReading (\_ -> (IS.empty, [])) edges generation (map (compose (map LexicalRef) snd) generated) targets)

-- Generated bodies can contain a mixture of resolved references, compiler
-- names and local binders. Only genuinely named free uses enter the name
-- index. A resolved import may print exactly like an active local member.
resolvedSupportGroups edges generation supports targets =
  mapEither fst (resolvedSupportDependencies edges generation supports targets)

resolvedSupportDependencies edges generation supports =
  resolvedSupportDependenciesWith (\_ -> (IS.empty, [])) edges generation supports

resolvedSupportDependenciesWith methodEdges edges generation supports =
  resolvedGroupsReading methodEdges edges generation (map (\(_, _, body) -> valueOccurrences True False body) supports)

resolvedGroupsReading methodEdges (SourceEdges (BoundValues _ bound) references sourceGraph) generation generated targets = do
  let symbols = generatedSymbols generation
      nodes = symbolNodes symbols
      generatedIds = generatedSlots generation
      present = append (map boundId bound) generatedIds
      active = IS.fromList (map V.toInt present)
      duplicate = if null generated then "duplicate value declaration" else "duplicate source/support binding"
      orderedIds = activeOrder symbols active
  ensure (all (compose isJust snd) references) "declaration slot out of bounds"
  ensure (IS.size active == length present && uniqueSlots nodes orderedIds) duplicate
  let supportTarget ref = case ref of
        LocalRef _ -> Right Nothing
        LexicalRef name -> Right (generatedNameId generation name)
        DeclRef i _ ->
          if V.toInt i < 0 || V.toInt i >= V.count nodes
            then Left "declaration slot out of bounds"
            else Right (Just (fromMaybe i (selectorId generation i)))
  let methods = map methodEdges generatedIds
      resolve refs = mapEither (mapMaybe id) (traverseEither supportTarget refs)
  supportTargets <- traverseEither resolve generated
  potential <- traverseEither (compose resolve snd) methods
  let supportRows = zip generatedIds (zipWith append supportTargets potential)
      graph = extendDeclarationGraph sourceGraph symbols orderedIds generation references targets supportRows
  Right ((symbols, declarationComponents graph orderedIds), IS.unions (zipWith (\refs method -> IS.difference (IS.fromList (map V.toInt refs)) (fst method)) supportTargets methods))

-- Keep the source traversal used by surface checking. Extend its ordered
-- rows only when class preparation makes additional declarations reachable.
extendDeclarationGraph (DeclarationGraph _ sourceOrder (Rows sourceRows)) symbols orderedIds generation references targets supports =
  let nodes = symbolNodes symbols
      active = IS.fromList (map V.toInt sourceOrder)
      local i = IS.member (V.toInt i) active
      select i = fromMaybe i (selectorId generation i)
      redirects i = local i && V.toInt i /= V.toInt (select i)
      ordered ids = case ids of
        i : rest@(j : _) -> compareSlots nodes i j < 0 && ordered rest
        _ -> True
      compatible = ordered sourceOrder
      unionSlots xs ys = case (xs, ys) of
        ([], _) -> ys
        (_, []) -> xs
        (x : more, y : others) ->
          let order = compareSlots nodes x y
           in if order < 0
                then x : unionSlots more ys
                else
                  if order > 0
                    then y : unionSlots xs others
                    else x : unionSlots more others
      rows edgeRow =
        let extend (i, checked) =
              let direct = fromMaybe [] checked
                  added refs = edgeRow (append (map select refs) (targets i))
                  original = V.at sourceRows i
                  extra = added (filter (\j -> not (local j)) direct)
               in ( i,
                    if not compatible || any redirects direct
                      then added direct
                      else
                        if V.count extra == 0
                          then original
                          else
                            if V.count original == 0
                              then extra
                              else V.fromList (unionSlots (V.toList original) (V.toList extra))
                  )
            support (i, refs) = (i, edgeRow refs)
         in append (map extend references) (map support supports)
   in declarationGraphWithRows symbols orderedIds rows

activeOrder (Symbols _ indices _ _) active = filter (\i -> IS.member (V.toInt i) active) indices

-- Preserve the lexical order of active neighbours even when generated
-- declarations sort between source declarations.
indexedDeclarationGraph symbols orderedIds entries =
  declarationGraphWithRows
    symbols
    orderedIds
    (\edgeRow -> map (\(i, ids) -> (i, edgeRow ids)) entries)

declarationGraphWithRows symbols orderedIds makeRows =
  let nodes = symbolNodes symbols
      order = V.fromList orderedIds
      direct =
        runST
          ( stBind
              (V.filled (V.count nodes) Nothing)
              ( \slots ->
                  stBind (ST.map_ (\r -> V.set slots (V.at order r) (Just r)) (V.indices order)) (\_ -> V.freeze slots)
              )
          )
      edgeRow ids =
        V.fromList
          ( map
              (\r -> V.at order (V.fromInt r))
              ( IS.toAscList
                  (IS.fromList (map V.toInt (mapMaybe (V.at direct) ids)))
              )
          )
      rows =
        runST
          ( stBind
              (V.filled (V.count nodes) (V.fromList []))
              ( \slots ->
                  stBind (ST.map_ (\(i, row) -> V.set slots i row) (makeRows edgeRow)) (\_ -> V.freeze slots)
              )
          )
   in DeclarationGraph symbols orderedIds (Rows rows)

declarationComponents _ [] = []
declarationComponents (DeclarationGraph symbols _ rows) roots =
  let member i = (i, any (\j -> V.toInt i == V.toInt j) (neighbors rows i))
      ordered group = map member (sortBy (compareSlots (symbolNodes symbols)) group)
   in map ordered (componentsById rows roots)

sourceComponents :: SourceEdges -> Either String [[(V.Index Declaration, Bool)]]
sourceComponents (SourceEdges (BoundValues base bindings) references graph@(DeclarationGraph _ order _)) = do
  ensure (all (compose isJust snd) references) "declaration slot out of bounds"
  ensure (length order == length bindings && uniqueSlots (symbolNodes base) order) "duplicate value declaration"
  Right (declarationComponents graph order)

groupSpellings (symbols, groups) = map (map (compose (V.at (symbolNodes symbols)) fst)) groups

declarationGroups ::
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String [[String]]
declarationGroups values =
  let names = map (\(n, _, _) -> n) values
   in if (length names /= S.size (S.fromList compareString names))
        then Left "duplicate value declaration"
        else Right (components (declarationEdges values))
