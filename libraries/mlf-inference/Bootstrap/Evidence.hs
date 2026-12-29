-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Evidence where

import qualified Bootstrap.Kind as K
import qualified Bootstrap.Map as M
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.X.Check as Check
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

sameRole :: EvidenceRole -> EvidenceRole -> Bool
sameRole GivenEvidence GivenEvidence = True
sameRole SuperclassEvidence SuperclassEvidence = True
sameRole InstanceEvidence InstanceEvidence = True
sameRole _ _ = False

data EvidenceFailure = NoEntailment String | InvalidEvidence String

evidenceFailureMessage :: EvidenceFailure -> String
evidenceFailureMessage failure = case failure of
  NoEntailment message -> message
  InvalidEvidence message -> message

resolveDictionary ::
  DataEnv ->
  Map XTyVar XType ->
  [(EvidenceRole, XName, XType)] ->
  XType ->
  Either String XTerm
resolveDictionary datatypes gamma candidates wanted =
  case resolveDictionaryDetailed datatypes gamma candidates wanted of
    Left failure -> Left (evidenceFailureMessage failure)
    Right term -> Right term

resolveDictionaryDetailed ::
  DataEnv ->
  Map XTyVar XType ->
  [(EvidenceRole, XName, XType)] ->
  XType ->
  Either EvidenceFailure XTerm
resolveDictionaryDetailed datatypes gamma candidates =
  dictionaryResolver datatypes gamma candidates (\_ -> candidatePairs InstanceEvidence candidates)

-- Keep the complete environment for the independent proof checker. For a
-- repeated scope, its types, selectors and checker are shared.
candidateTerms candidates =
  M.fromList X.compareName (map (\(_, name, ty) -> (name, ty)) candidates)

dictionaryResolver datatypes gamma candidates instances =
  proveDictionary
    datatypes
    gamma
    (candidatePairs GivenEvidence candidates)
    (candidatePairs SuperclassEvidence candidates)
    instances
    (Check.checkerIn datatypes (XEnv gamma (candidateTerms candidates)))

proveDictionary datatypes gamma givens selectors instances checked =
  let seeds = map (\(name, ty) -> (XVarTerm name, ty, Set.empty)) givens
      open fuel = closeGivenStream datatypes gamma selectors fuel seeds
   in \wanted -> do
        term <- searchBudget datatypes gamma givens instances (OpenGivens open) evidenceFuel [] wanted
        actual <- case checked of
          Left message -> Left (InvalidEvidence message)
          Right check -> case check term of
            Left message -> Left (InvalidEvidence message)
            Right ty -> Right ty
        evidenceSize M.empty [actual]
        unless (T.alphaEq actual wanted) (Left (InvalidEvidence "dictionary evidence has the wrong type"))
        Right term

-- Two visibly different constructor heads cannot unify. Flexible or
-- application-shaped heads remain available for every lookup. A bucket
-- affects only instance search, which requires exactly one matching row.
indexedResolver datatypes gamma candidates =
  dictionaryResolver
    datatypes
    gamma
    candidates
    (instanceLookup (candidatePairs InstanceEvidence candidates))

instanceLookup instances =
  let concrete ty = case ty of
        XCon cls (XCon constructor _ : _) -> Just (cls, constructor)
        _ -> Nothing
      compareKey (c, t) (d, u) =
        let order = compareString c d
         in if order == 0 then compareString t u else order
      group ordinal rows index rest = case rows of
        [] -> (M.map reverse index, reverse rest)
        pair : remaining ->
          let row = (ordinal, pair)
              next = ordinal + 1
              head = schemeHead (snd pair)
           in seq
                next
                ( case concrete head of
                    Just key ->
                      let updated = M.insertWith compareKey append key [row] index
                       in seq updated (group next remaining updated rest)
                    Nothing -> group next remaining index (row : rest)
                )
      grouped = group 0 instances M.empty []
      forGoal goal = case concrete goal of
        Nothing -> instances
        Just key ->
          let bucket = M.findWithDefault compareKey [] key (fst grouped)
           in map snd (mergeBy (\a b -> compareInt (fst a) (fst b)) bucket (snd grouped))
   in forGoal

-- This resolver belongs to one immutable module scope in one solved graph.
-- Its ordering and membership are independent of a request's type binders
-- and lexical parameters. Only those parameters change on scope entry.
scopedResolver datatypes globals =
  let instances = instanceLookup (candidatePairs InstanceEvidence globals)
      givens = candidatePairs GivenEvidence globals
      selectors = candidatePairs SuperclassEvidence globals
      terms = candidateTerms globals
      checkIn = Check.checkerWithModuleBindings datatypes terms
      inTypes gamma =
        let check = checkIn gamma
            base = proveDictionary datatypes gamma givens selectors instances (check M.empty)
         in \locals -> case locals of
              [] -> base
              _ ->
                let localInstances = candidatePairs InstanceEvidence locals
                 in proveDictionary
                      datatypes
                      gamma
                      (append (candidatePairs GivenEvidence locals) givens)
                      (append (candidatePairs SuperclassEvidence locals) selectors)
                      (\goal -> append localInstances (instances goal))
                      (check (candidateTerms locals))
      closed = inTypes M.empty
   in \gamma -> if M.null gamma then closed else inTypes gamma

givenSeeds :: [(EvidenceRole, XName, XType)] -> [(XTerm, XType, Set XName)]
givenSeeds [] = []
givenSeeds ((role, name, ty) : rest) =
  if sameRole role GivenEvidence
    then (XVarTerm name, ty, Set.empty) : givenSeeds rest
    else givenSeeds rest

candidatePairs role candidates =
  map
    ( \candidate ->
        case candidate of
          (_, name, ty) -> (name, ty)
    )
    ( filter
        ( \candidate ->
            case candidate of
              (r, _, _) -> sameRole role r
        )
        candidates
    )

search ::
  DataEnv ->
  Map XTyVar XType ->
  [(EvidenceRole, XName, XType)] ->
  [(XTerm, XType)] ->
  [XType] ->
  XType ->
  Either String XTerm
search datatypes gamma candidates proofs seen goal =
  case searchDetailed datatypes gamma candidates proofs seen goal of
    Left failure -> Left (evidenceFailureMessage failure)
    Right term -> Right term

searchDetailed ::
  DataEnv ->
  Map XTyVar XType ->
  [(EvidenceRole, XName, XType)] ->
  [(XTerm, XType)] ->
  [XType] ->
  XType ->
  Either EvidenceFailure XTerm
searchDetailed datatypes gamma candidates =
  searchWith
    datatypes
    gamma
    (candidatePairs GivenEvidence candidates)
    (\_ -> candidatePairs InstanceEvidence candidates)

-- Count the expanded volume before substituting, comparing or rendering a
-- dictionary. Count each occurrence, including both arms of Pair a a. The
-- second pass over a replacement never consults the substitution again.
maxEvidenceNodes :: Int
maxEvidenceNodes = 8192

evidenceFuel :: Int
evidenceFuel = 2000000

evidenceLimit = InvalidEvidence "dictionary resolution reduction stack overflow: evidence work limit exceeded"

evidenceSize subst types =
  let visit count pending = case pending of
        [] -> Right count
        (replace, ty) : rest ->
          let next = count + 1
              push t = (replace, t)
              more queue = if next > maxEvidenceNodes then Left evidenceLimit else visit next queue
              binary a b = more (push a : push b : rest)
           in case ty of
                XVar x -> case if replace then M.lookup T.compareTyVar x subst else Nothing of
                  Just t -> visit count ((False, t) : rest)
                  Nothing -> more rest
                XArrow a b -> binary a b
                XApply a b -> binary a b
                XForall _ a b -> binary a b
                XCon _ args -> more (append (map push args) rest)
                _ -> more rest
   in visit 0 (map (\t -> (True, t)) types)

evidenceCharge fuel cost =
  if cost > fuel then Left evidenceLimit else let next = fuel - cost in seq next (Right next)

evidenceText size ty = if size > 256 then "<large dictionary type>" else Pretty.prettyType ty

-- Compare only the same rigid heads that the optional index uses. Open
-- applications and variables must remain candidates on both paths.
compatibleHead a b = case (a, b) of
  (XCon c xs, XCon d ys) ->
    eqString c d && case (xs, ys) of
      (XCon x _ : _, XCon y _ : _) -> eqString x y
      _ -> True
  _ -> True

schemeHead ty = case ty of
  XForall _ bound body -> if isJust (bottomKind bound) then schemeHead body else ty
  XArrow _ body -> schemeHead body
  _ -> ty

-- The volume bound is per predicate. All predicates, substitutions and
-- superclass projections share one work allowance for the whole proof.
chargePredicates fuel subst factor predicates =
  let pay budget t = do
        n <- evidenceSize subst [t]
        evidenceCharge budget (factor * n)
   in foldEither pay fuel predicates

childDepth depth parent child =
  if child < parent
    then Right depth
    else
      if depth >= 64 then Left (InvalidEvidence "dictionary resolution reduction stack overflow: non-decreasing depth limit exceeded") else Right (depth + 1)

-- A proof only needs the full closure if the root falls through to
-- instances. All subsequent premises can reuse that completed prefix.
data GivenStream
  = GivenEnd !Int
  | GivenFail EvidenceFailure
  | GivenItem (XTerm, XType) GivenStream

data GivenSource
  = OpenGivens (Int -> GivenStream)
  | KnownGivens [(XTerm, XType)]

searchWith datatypes gamma givens instances proofs =
  searchBudget datatypes gamma givens instances (KnownGivens proofs) evidenceFuel

searchBudget datatypes gamma givens instances source initial seen goal = do
  let measure t = do n <- evidenceSize M.empty [t]; Right (n, typeHead t, t)
      given fuel target rows = case rows of
        [] -> Right (fuel, Nothing)
        candidate : rest -> do
          (next, found) <- specializeBudget datatypes gamma (\_ head -> Right head) fuel target candidate
          case found of
            Right (term, [], _) -> Right (next, Just term)
            _ -> given next target rest
      proof fuel target rows = case rows of
        [] -> Right (fuel, Nothing)
        (term, ty) : rest ->
          if not (compatibleHead target ty)
            then proof fuel target rest
            else do
              next <- chargePredicates fuel M.empty 1 [ty]
              if T.alphaEq target ty then Right (next, Just term) else proof next target rest
      start fuel target = do
        size <- evidenceSize M.empty [target]
        remaining <- evidenceCharge fuel (1 + size)
        (next, direct) <- given remaining target givens
        Right (size, next, direct)
      -- Only an exhausted stream may enter instance search. Each fresh
      -- item already paid for comparing its predicate to the wanted.
      consume size history acc stream = case stream of
        GivenFail failure -> Left failure
        GivenEnd remaining -> mapEither snd (resolve (reverse acc) remaining 0 history size goal)
        GivenItem row@(term, ty) rest ->
          if compatibleHead goal ty && T.alphaEq goal ty
            then Right term
            else consume size history (row : acc) rest
      visit proofs fuel depth history target = do
        (size, next, direct) <- start fuel target
        case direct of
          Just term -> Right (next, term)
          Nothing -> do
            (budget, found) <- proof next target proofs
            case found of
              Just term -> Right (budget, term)
              Nothing -> resolve proofs budget depth history size target
      resolve proofs budget depth history size target = do
        let display = evidenceText size target
            key = typeHead target
        (after, matches) <- matchingInstances datatypes gamma instances proofs budget depth size target
        case matches of
          [] -> Left (NoEntailment ("no instance or given constraint for " ++ display ++ "; ambiguous uses need a type annotation"))
          [(term, [])] -> Right (after, term)
          [(term, context)] -> do
            (remaining, cycle) <- seenType after size key target history
            if cycle
              then Left (NoEntailment ("cyclic dictionary resolution: " ++ display))
              else do
                let solve (budget, f) predicate = do
                      childSize <- evidenceSize M.empty [predicate]
                      nextDepth <- childDepth depth size childSize
                      (next, proof) <- visit proofs budget nextDepth ((size, key, target) : history) predicate
                      Right (next, XApp f proof)
                foldEither solve (remaining, term) context
          _ -> Left (NoEntailment ("overlapping dictionary instances: " ++ display))
  history <- traverseEither measure seen
  case source of
    KnownGivens proofs -> mapEither snd (visit proofs initial 0 history goal)
    OpenGivens open -> do
      (size, next, direct) <- start initial goal
      case direct of
        Just term -> Right term
        Nothing -> consume size history [] (open next)

closeGiven ::
  DataEnv ->
  Map XTyVar XType ->
  [(EvidenceRole, XName, XType)] ->
  [XType] ->
  [(XTerm, XType, Set XName)] ->
  [(XTerm, XType)]
closeGiven datatypes gamma candidates =
  closeGivenWith datatypes gamma (candidatePairs SuperclassEvidence candidates)

-- Compatibility surface for callers supplying an explicit seen set.
-- The production path uses the checked stream below.
closeGivenWith datatypes gamma available seen seeds =
  let admit visited inputs ready pending = case inputs of
        [] -> step visited ready pending
        (proof, ty, path) : rest ->
          if any (T.alphaEq ty) visited
            then admit visited rest ready pending
            else (proof, ty) : admit (ty : visited) rest ready ((proof, ty, path, available) : pending)
      step visited ready pending = case ready of
        [] -> case pending of
          [] -> []
          _ -> step visited (reverse pending) []
        (_, _, _, []) : rest -> step visited rest pending
        (proof, ty, path, candidate : more) : rest ->
          let queue = (proof, ty, path, more) : rest
           in if Set.member X.compareName (fst candidate) path
                then step visited queue pending
                else case projectGiven datatypes gamma proof ty path candidate of
                  Nothing -> step visited queue pending
                  Just row -> admit visited [row] queue pending
   in admit seen seeds [] []

-- Physical volume bounds traversal but is not invariant under alphaEq:
-- a constructor argument may also be represented by a separate XApply.
typeHead :: XType -> (Maybe String, Int)
typeHead ty =
  let peel n t = case t of
        XApply f _ -> let next = n + 1 in seq next (peel next f)
        XCon c xs -> (Just c, n + length xs)
        XArrow _ _ -> (Just "->", n + 2)
        _ -> (Nothing, n)
   in peel 0 ty

eqTypeHead = eqPair (eqMaybe eqString) eqInt

seenType fuel size key ty rows = case rows of
  [] -> Right (fuel, False)
  (n, otherKey, other) : rest -> do
    let same = eqTypeHead key otherKey
    next <- evidenceCharge fuel (if same then 1 + size + n else 1)
    if same && T.alphaEq ty other
      then Right (next, True)
      else seenType next size key ty rest

rememberGiven fuel visited = rememberGivenWithHeads fuel (map (\(n, t) -> (n, typeHead t, t)) visited)

rememberGivenWithHeads fuel visited ty = do
  size <- evidenceSize M.empty [ty]
  start <- evidenceCharge fuel (1 + size)
  (remaining, found) <- seenType start size (typeHead ty) ty visited
  Right (remaining, found, size)

-- Admit seeds in order, then project one selector at a time. A successful
-- projection is yielded immediately. Its own selectors wait in the rear
-- list until all older dictionary rows have had their turn.
closeGivenStream datatypes gamma selectors initial seeds =
  let prepare candidate@(_, scheme) =
        let (context, head) = arguments (snd (quantifiers scheme))
         in case superclassArgument context head of
              Left _ -> Nothing
              Right arg -> Just (candidate, arg)
      available = mapMaybe prepare selectors
      admit seed fuel visited inputs ready pending = case inputs of
        [] -> step fuel visited ready pending
        (proof, ty, path) : rest ->
          let usable ((name, _), arg) = not (Set.member X.compareName name path) && compatibleHead ty arg
              relevant = map fst (filter usable available)
              continue next known = admit seed next known rest ready
           in if seed && null relevant
                then case evidenceCharge fuel 1 of
                  Left failure -> GivenFail failure
                  Right next -> GivenItem (proof, ty) (continue next visited pending)
                else case rememberGivenWithHeads fuel visited ty of
                  Left failure -> GivenFail failure
                  Right (next, True, _) -> continue next visited pending
                  Right (next, False, size) ->
                    let more = (proof, ty, path, relevant) : pending
                        known = (size, typeHead ty, ty) : visited
                     in GivenItem (proof, ty) (seq more (seq known (continue next known more)))
      step fuel visited ready pending = case ready of
        [] -> case pending of
          [] -> GivenEnd fuel
          _ -> step fuel visited (reverse pending) []
        (proof, ty, path, candidates) : rest ->
          case evidenceCharge fuel 1 of
            Left failure -> GivenFail failure
            Right next -> case candidates of
              [] -> step next visited rest pending
              candidate : remaining ->
                let queue = (proof, ty, path, remaining) : rest
                 in case projectGivenChecked datatypes gamma next proof ty path candidate of
                      Left failure -> GivenFail failure
                      Right (after, Nothing) -> step after visited queue pending
                      Right (after, Just row) -> admit False after visited [row] queue pending
   in admit True initial [] seeds [] []

superclassArgument :: forall a p. [a] -> p -> Either String a
superclassArgument context _ =
  case context of
    [argument] -> Right argument
    _ -> Left "superclass selectors require exactly one dictionary"

projectGiven ::
  DataEnv ->
  Map XTyVar XType ->
  XTerm ->
  XType ->
  Set XName ->
  (XName, XType) ->
  Maybe (XTerm, XType, Set XName)
projectGiven datatypes gamma proof ty path candidate =
  case projectGivenChecked datatypes gamma evidenceFuel proof ty path candidate of
    Left _ -> Nothing
    Right (_, result) -> result

projectGivenChecked datatypes gamma fuel proof ty path candidate = do
  (remaining, result) <- specializeBudget datatypes gamma superclassArgument fuel ty candidate
  let projection = case result of
        Right (selector, [argument], target) ->
          if T.alphaEq argument ty
            then Just (XApp selector proof, target, Set.insert X.compareName (fst candidate) path)
            else Nothing
        _ -> Nothing
  Right (remaining, projection)

matches ::
  DataEnv ->
  Map XTyVar XType ->
  [(EvidenceRole, XName, XType)] ->
  EvidenceRole ->
  XType ->
  [(XTerm, [XType])]
matches datatypes gamma candidates role goal =
  matching datatypes gamma (candidatePairs role candidates) goal

matching datatypes gamma pairs goal = catMaybes (map (specialize datatypes gamma goal) pairs)

specialize ::
  DataEnv ->
  Map XTyVar XType ->
  XType ->
  (XName, XType) ->
  Maybe (XTerm, [XType])
specialize datatypes gamma goal candidate =
  case specializeAt datatypes gamma (\_ head -> Right head) goal candidate of
    Left _ -> Nothing
    Right (term, context, _) -> Just (term, context)

-- Liberal coverage may leave a quantified variable only in the context.
-- A proposal does not prove a predicate. Each premise goes through the
-- same search and the final term through the independent checker.
matchingInstances datatypes gamma instances proofs fuel depth size goal =
  let attempt state@(budget, found) (name, scheme) =
        if not (compatibleHead goal (schemeHead scheme))
          then Right state
          else do
            let (variables, body) = quantifiers scheme
                (context, head) = arguments body
                flexible = M.fromList T.compareTyVar variables
            available <- evidenceCharge budget (length variables)
            next <- chargePredicates available M.empty 1 (head : context)
            case match datatypes gamma flexible M.empty head goal of
              Left _ -> Right (next, found)
              Right known -> do
                (remaining, subst) <- contextArguments datatypes gamma instances (map snd proofs) next depth size flexible context known
                if M.size subst /= M.size flexible
                  then Right (remaining, found)
                  else do
                    after <- chargePredicates remaining subst (1 + length variables) (head : context)
                    case instantiateCandidate name variables body context head subst of
                      Left _ -> Right (after, found)
                      Right (term, predicates, _) -> Right (after, (term, predicates) : found)
   in foldEither attempt (fuel, []) (instances goal)

-- Compare application spines from the right. An unknown head may
-- absorb a prefix (f a against Pair Int a), but no variable is bound
-- by this test. Only match can propose a kind-checked substitution.
compatibleOpen :: XType -> XType -> Bool
compatibleOpen pattern actual =
  let spine ty rest = case ty of
        XApply f x -> spine f (x : rest)
        XCon name args -> (Just name, append args rest)
        XArrow a b -> (Just "->", a : b : rest)
        _ -> (Nothing, rest)
      visit pending = case pending of
        [] -> True
        (p, t) : rest ->
          let (left, xs) = spine p []
              (right, ys) = spine t []
           in case (left, right) of
                (Just c, Just d) ->
                  eqString c d && length xs == length ys && visit (append (zip xs ys) rest)
                _ -> visit (append (zip (reverse xs) (reverse ys)) rest)
   in visit [(pattern, actual)]

contextArguments datatypes gamma instances givens fuel depth parent flexible context initial =
  let determined subst t = all (\v -> M.member T.compareTyVar v subst) (Set.toList (T.freeVars t))
      substitute subst t =
        let entries = M.toList subst
            values = map snd entries
            occupied = foldlStrict (Set.union T.compareTyVar) (T.allVars t) (map T.allVars values)
         in replaceType entries (freshVariables (length entries) (-1) occupied) values t
      -- Match only determined columns. Each candidate gets private maps
      -- in both directions until no further column becomes determined.
      columns params initial patterns subst terms =
        let bind acc (pat, arg) =
              if determined subst arg
                then match datatypes gamma params acc pat (substitute subst arg)
                else Right acc
         in case (patterns, terms) of
              (XCon _ xs, XCon _ ys) -> foldEither bind initial (zip xs ys)
              _ -> Right initial
      candidate predicate known target state@(budget, rows) (_, scheme) =
        if not (compatibleHead target (schemeHead scheme))
          then Right state
          else do
            let (vars, body) = quantifiers scheme
                (premises, head) = arguments body
                params = M.fromList T.compareTyVar vars
                refine fuel subst result actual =
                  case columns params subst head result predicate of
                    Left _ -> Right (fuel, rows)
                    Right more -> do
                      after <- chargePredicates fuel more (1 + M.size more) [head]
                      if not (compatibleOpen (substitute more head) actual)
                        then Right (after, rows)
                        else case columns flexible result predicate more head of
                          Left _ -> Right (after, rows)
                          Right proposal ->
                            if M.size proposal > M.size result
                              then do
                                next <- chargePredicates after proposal (1 + M.size proposal) [predicate]
                                refine next more proposal (substitute proposal predicate)
                              else Right (after, (params, premises, head, (more, proposal)) : rows)
            available <- evidenceCharge budget (length vars)
            next <- chargePredicates available M.empty 1 (head : premises)
            case head of
              XCon _ _ -> if compatibleOpen head target then refine next M.empty known target else Right (next, rows)
              _ -> Right (next, rows)
      improve (budget, known) predicate =
        if determined known predicate
          then Right (budget, known)
          else do
            size <- evidenceSize known [predicate]
            charged <- evidenceCharge budget (size * (1 + M.size known))
            let target = substitute known predicate
            (next, rows) <- case predicate of
              XCon _ _ -> foldEither (candidate predicate known target) (charged, []) (instances target)
              _ -> Right (charged, [])
            let propose (remaining, options) option =
                  if not (compatibleHead target option)
                    then Right (remaining, options)
                    else do
                      after <- chargePredicates remaining M.empty 1 [option]
                      case match datatypes gamma flexible known predicate option of
                        Left _ -> Right (after, options)
                        Right result -> Right (after, result : options)
                -- Keep the bindings shared by all proposals, even across partial rows.
                common rest (fuel, kept) binding@(v, ty) =
                  if M.member T.compareTyVar v known
                    then Right (fuel, binding : kept)
                    else do
                      size <- evidenceSize M.empty [ty]
                      let key = typeHead ty
                          agree budget rows = case rows of
                            [] -> Right (budget, binding : kept)
                            other : more -> case M.lookup T.compareTyVar v other of
                              Nothing -> Right (budget, kept)
                              Just value -> do
                                n <- evidenceSize M.empty [value]
                                let same = eqTypeHead key (typeHead value)
                                after <- evidenceCharge budget (if same then 1 + size + n else 1)
                                if same && T.alphaEq ty value then agree after more else Right (after, kept)
                      agree fuel rest
                recover state@(remaining, options) (params, premises, head, (subst, result)) =
                  if determined subst head
                    then do
                      after <- chargePredicates remaining subst (1 + M.size subst) [head]
                      propose (after, options) (substitute subst head)
                    else
                      if M.size result > M.size known
                        then Right (remaining, result : options)
                        else
                          if null premises || length rows /= 1
                            then Right state
                            else do
                              nextDepth <- childDepth depth parent size
                              (rest, complete) <- contextArguments datatypes gamma instances givens remaining nextDepth size params premises subst
                              final <- chargePredicates rest complete (1 + M.size complete) [head]
                              case columns flexible known predicate complete head of
                                Left _ -> Right (final, options)
                                Right more -> Right (final, if M.size more > M.size known then more : options else options)
            seeds <- foldEither propose (next, []) givens
            (remaining, options) <- foldEither recover seeds rows
            case options of
              [] -> Right (remaining, known)
              [x] -> Right (remaining, x)
              x : xs -> do
                (final, kept) <- foldEither (common xs) (remaining, []) (M.toList x)
                Right (final, M.fromList T.compareTyVar kept)
      close remaining known =
        if M.size known == M.size flexible
          then Right (remaining, known)
          else do
            (budget, next) <- foldEither improve (remaining, known) context
            if M.size next > M.size known then close budget next else Right (budget, known)
   in close fuel initial

bottomKind :: XType -> Maybe Kind
bottomKind XBot = Just Star
bottomKind (XBotKind kind) = Just kind
bottomKind _ = Nothing

quantifiers :: XType -> ([(XTyVar, Kind)], XType)
quantifiers ty =
  let peel acc t = case t of
        XForall variable bound body -> case bottomKind bound of
          Just kind -> peel ((variable, kind) : acc) body
          Nothing -> (reverse acc, t)
        _ -> (reverse acc, t)
   in peel [] ty

arguments :: XType -> ([XType], XType)
arguments ty =
  let peel acc t = case t of
        XArrow domain result -> peel (domain : acc) result
        _ -> (reverse acc, t)
   in peel [] ty

freshVariables :: Int -> Int -> Set XTyVar -> [XTyVar]
freshVariables count candidate occupied =
  if (count <= 0)
    then []
    else
      let variable = XTyVar candidate
       in if Set.member T.compareTyVar variable occupied
            then freshVariables count (candidate - 1) occupied
            else variable : freshVariables (count - 1) (candidate - 1) occupied

replaceType variables fresh types ty =
  let renamed =
        foldl
          ( \body binding ->
              case binding of
                ((variable, _), name) -> T.substitute variable (XVar name) body
          )
          ty
          (zip variables fresh)
   in foldl
        (\body binding -> T.substitute (fst binding) (snd binding) body)
        renamed
        (zip fresh types)

specializeAt ::
  DataEnv ->
  Map XTyVar XType ->
  ([XType] -> XType -> Either String XType) ->
  XType ->
  (XName, XType) ->
  Either String (XTerm, [XType], XType)
specializeAt datatypes gamma select actual candidate = do
  (_, result) <- mapLeft evidenceFailureMessage (specializeBudget datatypes gamma select evidenceFuel actual candidate)
  result

specializeBudget datatypes gamma select fuel actual (name, scheme) =
  let (variables, body) = quantifiers scheme
      (context, head) = arguments body
      flexible = M.fromList T.compareTyVar variables
   in case select context head of
        Left e -> Right (fuel, Left e)
        Right pattern ->
          if not (compatibleHead actual pattern)
            then Right (fuel, Left "dictionary candidate mismatch")
            else do
              available <- evidenceCharge fuel (length variables)
              next <- chargePredicates available M.empty 1 (actual : head : context)
              case match datatypes gamma flexible M.empty pattern actual of
                Left e -> Right (next, Left e)
                Right known -> do
                  remaining <- chargePredicates next known (1 + length variables) (head : context)
                  Right (remaining, instantiateCandidate name variables body context head known)

instantiateCandidate :: XName -> [(XTyVar, Kind)] -> XType -> [XType] -> XType -> Map XTyVar XType -> Either String (XTerm, [XType], XType)
instantiateCandidate name variables body context head substitution = do
  types <-
    traverseEither
      ( \variable ->
          case M.lookup T.compareTyVar (fst variable) substitution of
            Nothing -> Left "undetermined instance parameter"
            Just ty -> Right ty
      )
      variables
  let occupied = foldl (Set.union T.compareTyVar) (T.allVars body) (map T.allVars types)
  let fresh = freshVariables (length variables) (-1) occupied
  let replace = replaceType variables fresh types
  let term =
        foldl
          (\function argument -> X.instantiate function (X.typeApplication argument))
          (XVarTerm name)
          types
  Right (term, map replace context, replace head)

match ::
  DataEnv ->
  Map XTyVar XType ->
  Map XTyVar Kind ->
  Map XTyVar XType ->
  XType ->
  XType ->
  Either String (Map XTyVar XType)
match datatypes gamma flexible substitution pattern actual =
  case pattern of
    XVar variable ->
      case M.lookup T.compareTyVar variable flexible of
        Just expectedKind ->
          do
            kind <- T.kindOf datatypes gamma actual
            unless (K.eqKind kind expectedKind) (Left "instance parameter kind mismatch")
            case M.lookup T.compareTyVar variable substitution of
              Nothing -> Right (M.insert T.compareTyVar variable actual substitution)
              Just previous ->
                if T.alphaEq previous actual
                  then Right substitution
                  else Left "instance parameter mismatch"
        Nothing -> matchStructure datatypes gamma flexible substitution pattern actual
    _ -> matchStructure datatypes gamma flexible substitution pattern actual

matchStructure ::
  DataEnv ->
  Map XTyVar XType ->
  Map XTyVar Kind ->
  Map XTyVar XType ->
  XType ->
  XType ->
  Either String (Map XTyVar XType)
matchStructure datatypes gamma flexible substitution pattern actual =
  if ( T.alphaEq pattern actual
         && not
           ( any
               (\variable -> M.member T.compareTyVar variable flexible)
               (Set.toList (T.freeVars pattern))
           )
     )
    then Right substitution
    else case pattern of
      XCon c xs ->
        case actual of
          XCon d ys ->
            if (eqString c d && (length xs == length ys))
              then
                foldM
                  ( \current pair ->
                      match datatypes gamma flexible current (fst pair) (snd pair)
                  )
                  substitution
                  (zip xs ys)
              else matchApplication datatypes gamma flexible substitution pattern actual
          _ -> matchApplication datatypes gamma flexible substitution pattern actual
      XArrow a b ->
        case actual of
          XArrow c d ->
            do
              current <- match datatypes gamma flexible substitution a c
              match datatypes gamma flexible current b d
          _ -> matchApplication datatypes gamma flexible substitution pattern actual
      _ -> matchApplication datatypes gamma flexible substitution pattern actual

matchApplication ::
  DataEnv ->
  Map XTyVar XType ->
  Map XTyVar Kind ->
  Map XTyVar XType ->
  XType ->
  XType ->
  Either String (Map XTyVar XType)
matchApplication datatypes gamma flexible substitution pattern actual =
  case T.applicationView pattern of
    Nothing -> Left "instance head does not match"
    Just (f, a) ->
      case T.applicationView actual of
        Nothing -> Left "instance head does not match"
        Just (g, b) ->
          do
            current <- match datatypes gamma flexible substitution f g
            match datatypes gamma flexible current a b
