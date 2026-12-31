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

import qualified Bootstrap.IntMap as IM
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
-- repeated scope, its types, superclass closure and checker are shared.
candidateTerms candidates =
  M.fromList X.compareName (map (\(_, name, ty) -> (name, ty)) candidates)

maxResolutionDepth :: Int
maxResolutionDepth = 64

maxSearchSteps :: Int
maxSearchSteps = 256

maxClosureSteps :: Int
maxClosureSteps = 256

maxQuantifiedTypeNodes :: Int
maxQuantifiedTypeNodes = 512

maxNameIdentity :: Int
maxNameIdentity = 9223372036854775807

typeWithinBudget :: Int -> XType -> Maybe Int
typeWithinBudget limit root =
  let loop rem stack = case stack of
        [] -> Just rem
        ty : rest ->
          if rem <= 0
            then Nothing
            else
              let rem1 = rem - 1
               in seq
                    rem1
                    ( case ty of
                        XVar _ -> loop rem1 rest
                        XBot -> loop rem1 rest
                        XBotKind _ -> loop rem1 rest
                        XArrow a b -> loop rem1 (a : b : rest)
                        XApply a b -> loop rem1 (a : b : rest)
                        XCon _ args -> loop rem1 (append args rest)
                        XForall _ b body -> loop rem1 (b : body : rest)
                    )
   in loop limit [root]

boundedTypeLabel :: XType -> String
boundedTypeLabel ty =
  case typeWithinBudget maxQuantifiedTypeNodes ty of
    Just _ -> Pretty.prettyType ty
    Nothing -> "<type exceeding size limit>"

data SubstTypeFrame
  = STArrowR (Map XTyVar XType) XType
  | STArrowDone XType
  | STApplyR (Map XTyVar XType) XType
  | STApplyDone XType
  | STConArgs (Map XTyVar XType) String [XType] [XType]
  | STForallBody XTyVar (Map XTyVar XType) XType
  | STForallDone XTyVar XType

boundedApplySubst :: Int -> Map XTyVar XType -> XType -> Maybe XType
boundedApplySubst limit initSubst root =
  let descend rem subst ty frames =
        if rem <= 0
          then Nothing
          else case ty of
            XVar v -> case M.lookup T.compareTyVar v subst of
              Just rep -> case typeWithinBudget rem rep of
                Nothing -> Nothing
                Just rem' -> resume rem' rep frames
              Nothing ->
                let rem1 = rem - 1
                 in seq rem1 (resume rem1 ty frames)
            XBot ->
              let rem1 = rem - 1
               in seq rem1 (resume rem1 ty frames)
            XBotKind _ ->
              let rem1 = rem - 1
               in seq rem1 (resume rem1 ty frames)
            XArrow a b ->
              let rem1 = rem - 1
               in seq rem1 (descend rem1 subst a (STArrowR subst b : frames))
            XApply a b ->
              let rem1 = rem - 1
               in seq rem1 (descend rem1 subst a (STApplyR subst b : frames))
            XCon c args ->
              let rem1 = rem - 1
               in seq
                    rem1
                    ( case args of
                        [] -> resume rem1 (XCon c []) frames
                        a : more -> descend rem1 subst a (STConArgs subst c [] more : frames)
                    )
            XForall v b body ->
              let rem1 = rem - 1
                  innerSubst = M.delete T.compareTyVar v subst
               in seq rem1 (descend rem1 subst b (STForallBody v innerSubst body : frames))
      resume rem val frames = case frames of
        [] -> Just val
        frame : rest -> case frame of
          STArrowR subst b -> descend rem subst b (STArrowDone val : rest)
          STArrowDone a -> resume rem (XArrow a val) rest
          STApplyR subst b -> descend rem subst b (STApplyDone val : rest)
          STApplyDone a -> resume rem (T.apply a val) rest
          STConArgs subst c revDone remaining ->
            let done' = val : revDone
             in seq
                  done'
                  ( case remaining of
                      [] -> resume rem (XCon c (reverse done')) rest
                      a : more -> descend rem subst a (STConArgs subst c done' more : rest)
                  )
          STForallBody v innerSubst body -> descend rem innerSubst body (STForallDone v val : rest)
          STForallDone v b -> resume rem (XForall v b val) rest
   in descend limit initSubst root []

boundedReplaceType :: Int -> [(XTyVar, Kind)] -> [XTyVar] -> [XType] -> XType -> Maybe XType
boundedReplaceType limit variables fresh types ty =
  case typeWithinBudget limit ty of
    Nothing -> Nothing
    Just _ ->
      let renamed =
            foldlStrict
              ( \body binding ->
                  case binding of
                    ((variable, _), name) -> T.substitute variable (XVar name) body
              )
              ty
              (zip variables fresh)
          substMap = M.fromList T.compareTyVar (zip fresh types)
       in case boundedApplySubst limit substMap renamed of
            Nothing -> Nothing
            Just result ->
              -- A selector may return a polymorphic dictionary. Preserve
              -- capture avoidance under inner binders after the size check.
              if hasInnerBinder renamed
                then Just (foldlStrict (\body pair -> T.substitute (fst pair) (snd pair) body) renamed (zip fresh types))
                else Just result

hasInnerBinder :: XType -> Bool
hasInnerBinder ty = case ty of
  XForall _ _ _ -> True
  XArrow a b -> hasInnerBinder a || hasInnerBinder b
  XApply a b -> hasInnerBinder a || hasInnerBinder b
  XCon _ ts -> any hasInnerBinder ts
  _ -> False

termHasBinder :: XTerm -> Bool
termHasBinder root =
  let loop stack = case stack of
        [] -> False
        term : rest -> case term of
          XAbs _ _ _ -> True
          XLet _ _ _ -> True
          XLetRec _ _ -> True
          XCase _ _ _ -> True
          XProjection _ _ -> True
          XApp a b -> loop (a : b : rest)
          XTypeAbs _ _ body -> loop (body : rest)
          XTypeApp body _ -> loop (body : rest)
          XWithData _ body -> loop (body : rest)
          XInstantiationSpine _ rows -> loop (append (map (\(_, _, e) -> e) rows) rest)
          _ -> loop rest
   in loop [root]

evidenceMapHasBinders :: IntMap XTerm -> Bool
evidenceMapHasBinders table =
  any termHasBinder (IM.elems table)

termMaxNameId :: Int -> XTerm -> Int
termMaxNameId start root =
  let bump best (XName i _) = if i > best then i else best
      bumpOpt best opt = case opt of Nothing -> best; Just n -> bump best n
      loop best stack = case stack of
        [] -> best
        term : rest -> case term of
          XVarTerm n ->
            let b = bump best n
             in seq b (loop b rest)
          XAbs n _ body ->
            let b = bump best n
             in seq b (loop b (body : rest))
          XApp a b -> loop best (a : b : rest)
          XTypeAbs _ _ body -> loop best (body : rest)
          XTypeApp body _ -> loop best (body : rest)
          XLet n rhs body ->
            let b = bump best n
             in seq b (loop b (rhs : body : rest))
          XLetRec defs body ->
            let b = foldlStrict (\acc (n, _, _) -> bump acc n) best defs
                next = foldr (\(_, _, rhs) tl -> rhs : tl) (body : rest) defs
             in seq b (loop b next)
          XCase scrut _ alts ->
            let altNames acc (XAlternative pat _) = case pat of
                  XDefaultPattern opt -> bumpOpt acc opt
                  XConstructorPattern _ opts -> foldlStrict bumpOpt acc opts
                b = foldlStrict altNames best alts
                next = foldr (\(XAlternative _ body) tl -> body : tl) (scrut : rest) alts
             in seq b (loop b next)
          XWithData _ body -> loop best (body : rest)
          XProjection rows sel ->
            let b = bump (foldlStrict (\acc (n, _, _) -> bump acc n) best rows) sel
             in seq b (loop b rest)
          XInstantiationSpine n rows ->
            let b = bump best n
                next = foldr (\(_, _, e) tl -> e : tl) rest rows
             in seq b (loop b next)
          _ -> loop best rest
   in loop start [root]

evidenceMapMaxNameId :: IntMap XTerm -> Int
evidenceMapMaxNameId table =
  foldlStrict termMaxNameId 0 (IM.elems table)

freshEvidenceBinder :: Int -> XName -> Either String (XName, Int)
freshEvidenceBinder nextId (XName _ hint) =
  if nextId >= maxNameIdentity
    then Left "evidence identity supply exhausted"
    else
      let freshId = nextId + 1
       in seq freshId (Right (XName freshId hint, freshId))

freshenProjection :: Int -> [(XName, XTyVar, Maybe XTyVar)] -> XName -> Either String (XTerm, Int)
freshenProjection nextId rows selected =
  let allocateRows curId picked acc pending = case pending of
        [] -> case picked of
          Nothing -> Left "projection does not return one of its parameters"
          Just n -> Right (XProjection (reverse acc) n, curId)
        (n, tv, result) : more -> do
          (n', next) <- freshEvidenceBinder curId n
          let picked' = if X.equalName n selected then Just n' else picked
              acc' = (n', tv, result) : acc
          seq picked' (seq acc' (allocateRows next picked' acc' more))
   in allocateRows nextId Nothing [] rows

freshenEvidenceTerm :: Int -> XTerm -> Either String (XTerm, Int)
freshenEvidenceTerm startId root =
  if not (termHasBinder root)
    then Right (root, startId)
    else
      let go nextId rename term = case term of
            XVarTerm n -> Right (XVarTerm (M.findWithDefault X.compareName n n rename), nextId)
            XAbs n ty body -> do
              (n', next1) <- freshEvidenceBinder nextId n
              let rename' = M.insert X.compareName n n' rename
              (body', next2) <- seq rename' (go next1 rename' body)
              Right (XAbs n' ty body', next2)
            XApp a b -> do
              (a', next1) <- go nextId rename a
              (b', next2) <- go next1 rename b
              Right (XApp a' b', next2)
            XTypeAbs v bound body -> do
              (body', next1) <- go nextId rename body
              Right (XTypeAbs v bound body', next1)
            XTypeApp body comp -> do
              (body', next1) <- go nextId rename body
              Right (XTypeApp body' comp, next1)
            XLet n rhs body -> do
              (rhs', next1) <- go nextId rename rhs
              (n', next2) <- freshEvidenceBinder next1 n
              let rename' = M.insert X.compareName n n' rename
              (body', next3) <- seq rename' (go next2 rename' body)
              Right (XLet n' rhs' body', next3)
            XLetRec defs body -> do
              let allocDefs curId curRen acc remaining = case remaining of
                    [] -> Right (reverse acc, curId, curRen)
                    (n, ty, rhs) : more -> do
                      (n', next1) <- freshEvidenceBinder curId n
                      let ren1 = M.insert X.compareName n n' curRen
                      seq ren1 (allocDefs next1 ren1 ((n', ty, rhs) : acc) more)
              (allocated, next1, rename') <- allocDefs nextId rename [] defs
              let goDefs curId acc remaining = case remaining of
                    [] -> Right (reverse acc, curId)
                    (n', ty, rhs) : more -> do
                      (rhs', next2) <- go curId rename' rhs
                      goDefs next2 ((n', ty, rhs') : acc) more
              (defs', next2) <- goDefs next1 [] allocated
              (body', next3) <- go next2 rename' body
              Right (XLetRec defs' body', next3)
            XCase scrut ty alts -> do
              (scrut', next1) <- go nextId rename scrut
              let allocOpt curId curRen opt = case opt of
                    Nothing -> Right (Nothing, curId, curRen)
                    Just n -> do
                      (n', next2) <- freshEvidenceBinder curId n
                      let ren2 = M.insert X.compareName n n' curRen
                      seq ren2 (Right (Just n', next2, ren2))
                  allocOpts curId curRen acc remaining = case remaining of
                    [] -> Right (reverse acc, curId, curRen)
                    opt : more -> do
                      (opt', next2, ren2) <- allocOpt curId curRen opt
                      allocOpts next2 ren2 (opt' : acc) more
                  goAlts curId acc remaining = case remaining of
                    [] -> Right (reverse acc, curId)
                    XAlternative pat body : more -> case pat of
                      XDefaultPattern opt -> do
                        (opt', next2, ren2) <- allocOpt curId rename opt
                        (body', next3) <- go next2 ren2 body
                        goAlts next3 (XAlternative (XDefaultPattern opt') body' : acc) more
                      XConstructorPattern c opts -> do
                        (opts', next2, ren2) <- allocOpts curId rename [] opts
                        (body', next3) <- go next2 ren2 body
                        goAlts next3 (XAlternative (XConstructorPattern c opts') body' : acc) more
              (alts', next2) <- goAlts next1 [] alts
              Right (XCase scrut' ty alts', next2)
            XWithData ds body -> do
              (body', next1) <- go nextId rename body
              Right (XWithData ds body', next1)
            XProjection rows selected -> freshenProjection nextId rows selected
            XInstantiationSpine n rows -> do
              let n' = M.findWithDefault X.compareName n n rename
                  goRows curId acc remaining = case remaining of
                    [] -> Right (reverse acc, curId)
                    (c, flag, e) : more -> do
                      (e', next1) <- go curId rename e
                      goRows next1 ((c, flag, e') : acc) more
              (rows', next1) <- goRows nextId [] rows
              Right (XInstantiationSpine n' rows', next1)
            _ -> Right (term, nextId)
       in go startId M.empty root

freshenEvidenceMap :: Int -> IntMap XTerm -> Either String (IntMap XTerm)
freshenEvidenceMap startId table =
  let loop curId acc remaining = case remaining of
        [] -> Right acc
        (k, term) : more -> do
          (term', nextId) <- freshenEvidenceTerm curId term
          let acc' = IM.insert k term' acc
          seq nextId (seq acc' (loop nextId acc' more))
   in loop startId IM.empty (IM.toList table)

kindToBound :: Kind -> XType
kindToBound kind = case kind of
  Star -> XBot
  _ -> XBotKind kind

maxCandidateNameId :: [(EvidenceRole, XName, XType)] -> Int
maxCandidateNameId =
  foldlStrict
    ( \best candidate -> case candidate of
        (_, XName i _, _) -> if i > best then i else best
    )
    0

dictionaryResolver datatypes gamma candidates instances =
  proveDictionaryWith
    (maxCandidateNameId candidates)
    datatypes
    gamma
    (candidatePairs GivenEvidence candidates)
    (candidatePairs SuperclassEvidence candidates)
    instances
    (Check.checkerIn datatypes (XEnv gamma (candidateTerms candidates)))

-- A custom lookup should return the complete inventory at XBot so that
-- names used only by transitive premises are reserved too. Also reserve
-- the actual request and its head for head-directed callbacks. Prefer
-- dictionaryResolver or scopedResolver with a complete candidate list.
proveDictionary ::
  DataEnv ->
  Map XTyVar XType ->
  [(XName, XType)] ->
  [(XName, XType)] ->
  (XType -> [(XName, XType)]) ->
  Either String (XTerm -> Either String XType) ->
  XType ->
  Either EvidenceFailure XTerm
proveDictionary datatypes gamma givens selectors instances checked goal =
  let maxPairId =
        foldlStrict
          ( \best pair -> case pair of
              (XName i _, _) -> if i > best then i else best
          )
          0
      available = max (maxPairId givens) (maxPairId selectors)
      reserve best query = max best (maxPairId (instances query))
      lastId = foldlStrict reserve available [XBot, goal, instanceResultHead goal]
   in if quantifiedGoal goal && not (withinQuantifiedBudget goal)
        then Left typeLimitFailure
        else proveDictionaryWith lastId datatypes gamma givens selectors instances checked goal

proveDictionaryWith ::
  Int ->
  DataEnv ->
  Map XTyVar XType ->
  [(XName, XType)] ->
  [(XName, XType)] ->
  (XType -> [(XName, XType)]) ->
  Either String (XTerm -> Either String XType) ->
  XType ->
  Either EvidenceFailure XTerm
proveDictionaryWith lastNameId datatypes gamma givens selectors instances checked =
  let verify bounded term expected = case checked of
        Left message -> Left (InvalidEvidence message)
        Right check -> case check term of
          Left message -> Left (InvalidEvidence message)
          Right ty -> do
            if bounded
              then unless (withinQuantifiedBudget ty) (Left typeLimitFailure)
              else mapEither (\_ -> ()) (evidenceSize M.empty [ty])
            unless (T.alphaEq ty expected) (Left (InvalidEvidence "dictionary evidence has the wrong type"))
      scope = evidenceScope datatypes gamma givens selectors instances (Just (verify True)) lastNameId
      seeds = map (\(name, ty) -> (XVarTerm name, ty, Set.empty)) givens
      open fuel = closeGivenStream datatypes gamma selectors fuel seeds
      ordinary = filter (\row -> not (quantifiedGoal (snd row))) givens
      resolve wanted =
        if quantifiedGoal wanted
          then case searchBudgeted scope 0 [] maxSearchSteps wanted of
            SearchFatal failure -> Left failure
            SearchMiss message _ -> Left (NoEntailment message)
            SearchFound term _ -> Right term
          else searchOrdinary (Just scope) datatypes gamma ordinary instances (OpenGivens open) evidenceFuel [] wanted
   in \wanted -> do
        term <- resolve wanted
        verify (quantifiedGoal wanted) term wanted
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

-- Peel only the scheme spine. Never inspect a premise or constructor
-- argument while selecting a bucket or ruling out a disjoint instance.
instanceResultHead :: XType -> XType
instanceResultHead ty = case ty of
  XForall _ bound body -> case bottomKind bound of
    Just _ -> instanceResultHead body
    Nothing -> ty
  _ ->
    let result t = case t of
          XArrow _ body -> result body
          _ -> t
     in result ty

disjointInstance :: XType -> XType -> Bool
disjointInstance goal scheme =
  let apart gs is = case (gs, is) of
        ([], []) -> False
        (g : moreG, i : moreI) -> disjointDictionaryHeads g i || apart moreG moreI
        _ -> True
   in case (goal, instanceResultHead scheme) of
        (XCon g gs, XCon i is) -> not (eqString g i) || apart gs is
        _ -> False

instanceLookup instances =
  let concrete ty = case ty of
        XCon cls (XCon constructor _ : _) -> Just (cls, constructor)
        _ -> Nothing
      -- Preserve ordinals across the wildcard tail. The outer directory
      -- authenticates membership in a class even on a miss. Constructor
      -- buckets are built only for classes actually queried.
      constructors reversed =
        foldlStrict (\table (key, row) -> M.insertWith compareString append key [row] table) M.empty reversed
      group ordinal rows index rest = case rows of
        [] -> (M.map constructors index, reverse rest)
        pair : remaining ->
          let row = (ordinal, pair)
              next = ordinal + 1
              head = instanceResultHead (snd pair)
           in seq
                next
                ( case concrete head of
                    Just (cls, key) ->
                      let updated = M.insertWith compareString append cls [(key, row)] index
                       in seq updated (group next remaining updated rest)
                    Nothing -> group next remaining index (row : rest)
                )
      grouped = group 0 instances M.empty []
      forGoal goal = case concrete goal of
        Nothing -> instances
        Just (cls, key) ->
          let table = M.findWithDefault compareString M.empty cls (fst grouped)
              bucket = M.findWithDefault compareString [] key table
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
      globalMaxId = maxCandidateNameId globals
      checkIn = Check.checkerWithModuleBindings datatypes terms
      inTypes gamma =
        let check = checkIn gamma
            base = proveDictionaryWith globalMaxId datatypes gamma givens selectors instances (check M.empty)
         in \locals -> case locals of
              [] -> base
              _ ->
                let localInstances = candidatePairs InstanceEvidence locals
                    lastId = max globalMaxId (maxCandidateNameId locals)
                 in proveDictionaryWith
                      lastId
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

data QuantifiedStep
  = QApplyTypes [XType]
  | QApplyPremise !Int
  | QApplySelector XName [XType]

data QuantifiedRule = QuantifiedRule XTerm [(XTyVar, Kind)] [XType] XType [QuantifiedStep]

data SearchOutcome
  = SearchFound XTerm !Int
  | SearchMiss String !Int
  | SearchFatal EvidenceFailure

-- The legacy API receives a precomputed projection list without roots.
-- A selector application preserves the root of its dictionary argument.
projectionRoot :: XTerm -> Maybe XName
projectionRoot term = case term of
  XVarTerm name -> Just name
  XApp _ argument -> projectionRoot argument
  XTypeApp body _ -> projectionRoot body
  _ -> Nothing

sameProjectionRoot :: Maybe XName -> Maybe XName -> Bool
sameProjectionRoot first second = case (first, second) of
  (Just x, Just y) -> X.equalName x y
  _ -> False

searchWith ::
  DataEnv ->
  Map XTyVar XType ->
  [(XName, XType)] ->
  (XType -> [(XName, XType)]) ->
  [(XTerm, XType)] ->
  [XType] ->
  XType ->
  Either EvidenceFailure XTerm
searchWith datatypes gamma givens instances proofs seen goal =
  if quantifiedGoal goal
    then do
      unless (withinQuantifiedBudget goal) (Left typeLimitFailure)
      when
        (any (\ty -> withinQuantifiedBudget ty && T.alphaEq goal ty) seen)
        (Left (NoEntailment ("cyclic dictionary resolution: " ++ boundedTypeLabel goal)))
      direct <- goalProof X.equalName True goal (map (\(name, ty) -> (name, XVarTerm name, ty)) givens)
      case direct of
        Just term -> Right term
        Nothing -> do
          projected <- goalProofWithin maxClosureSteps sameProjectionRoot True goal (map (\(term, ty) -> (projectionRoot term, term, ty)) proofs)
          case projected of
            Just term -> Right term
            Nothing -> Left (NoEntailment ("no instance or given constraint for " ++ boundedTypeLabel goal))
    else searchBudget datatypes gamma givens instances (KnownGivens proofs) evidenceFuel seen goal

-- Count the expanded volume before substituting, comparing or rendering a
-- dictionary. Count each occurrence, including both arms of Pair a a. The
-- second pass over a replacement never consults the substitution again.
maxEvidenceNodes :: Int
maxEvidenceNodes = 8192

evidenceFuel :: Int
evidenceFuel = 2000000

evidenceLimit = InvalidEvidence "dictionary resolution reduction stack overflow: evidence work limit exceeded"

evidenceSize = evidenceSizeUsing False

evidenceSizeUsing bounded subst types =
  let visit count pending = case pending of
        [] -> Right count
        (replace, ty) : rest ->
          let next = count + 1
              push t = (replace, t)
              more queue =
                  if bounded && next > maxQuantifiedTypeNodes
                    then Left typeLimitFailure
                    else if next > maxEvidenceNodes then Left evidenceLimit else visit next queue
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
chargePredicates = chargePredicatesUsing False

chargePredicatesUsing bounded fuel subst factor predicates =
  let pay budget t = do
        n <- evidenceSizeUsing bounded subst [t]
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

-- Only completed ordinary projections can seed a rule. Preserve the proof
-- root across diamonds and spend one shared rule budget across all premises.
ordinaryRules :: Maybe EvidenceScope -> [(XTerm, XType)] -> ([QuantifiedRule], Bool)
ordinaryRules active proofs = case active of
  Nothing -> ([], False)
  Just (EvidenceScope ds gamma _ selectors _ _ _ _) ->
    let seed pair = case pair of
          (term, ty) ->
            if quantifiedGoal ty
              then mapOptional (\root -> (root, term, ty)) (projectionRoot term)
              else Nothing
     in expandQuantifiedRules ds gamma selectors (mapMaybe seed proofs)

ordinaryAttempt ::
  Maybe EvidenceScope ->
  ([QuantifiedRule], Bool) ->
  [XType] ->
  Int ->
  XType ->
  SearchOutcome
ordinaryAttempt active rules seen steps goal =
  let miss remaining = SearchMiss "" remaining
   in case active of
        Nothing -> miss steps
        Just scope@(EvidenceScope ds gamma _ _ _ _ _ _) ->
          if snd rules
            then SearchFatal (NoEntailment ("dictionary closure limit exceeded: " ++ boundedTypeLabel goal))
            else case collectMatchedRules ds gamma goal [] (fst rules) of
              Left failure -> SearchFatal failure
              Right [] -> miss steps
              Right matched ->
                if any (\prior -> withinQuantifiedBudget prior && T.alphaEq goal prior) seen
                  then SearchFatal (NoEntailment ("cyclic dictionary resolution: " ++ boundedTypeLabel goal))
                  else tryQuantifiedRules scope 0 seen goal Nothing steps matched miss

searchBudget = searchOrdinary Nothing

searchOrdinary ::
  Maybe EvidenceScope ->
  DataEnv ->
  Map XTyVar XType ->
  [(XName, XType)] ->
  (XType -> [(XName, XType)]) ->
  GivenSource ->
  Int ->
  [XType] ->
  XType ->
  Either EvidenceFailure XTerm
searchOrdinary active datatypes gamma givens instances source initial seen goal = do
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
        GivenEnd remaining ->
          let proofs = reverse acc
           in mapEither snd (resolve proofs (ordinaryRules active proofs) remaining maxSearchSteps 0 history size goal)
        GivenItem row@(term, ty) rest ->
          if compatibleHead goal ty && T.alphaEq goal ty
            then Right term
            else consume size history (row : acc) rest
      visit proofs rules fuel steps depth history target = do
        (size, next, direct) <- start fuel target
        case direct of
          Just term -> Right ((next, steps), term)
          Nothing -> do
            (budget, found) <- proof next target proofs
            case found of
              Just term -> Right ((budget, steps), term)
              Nothing -> resolve proofs rules budget steps depth history size target
      resolve proofs rules budget steps depth history size target =
        case ordinaryAttempt active rules (map (\(_, _, ty) -> ty) history) steps target of
          SearchFatal failure -> Left failure
          SearchFound term remaining -> Right ((budget, remaining), term)
          SearchMiss _ remaining -> fallback proofs rules budget remaining depth history size target
      fallback proofs rules budget steps depth history size target = do
        let display = evidenceText size target
            key = typeHead target
        (after, matches) <- matchingInstances datatypes gamma instances proofs budget depth size target
        case matches of
          [] -> Left (NoEntailment ("no instance or given constraint for " ++ display ++ "; ambiguous uses need a type annotation"))
          [(term, [])] -> Right ((after, steps), term)
          [(term, context)] -> do
            (remaining, cycle) <- seenType after size key target history
            if cycle
              then Left (NoEntailment ("cyclic dictionary resolution: " ++ display))
              else do
                let solve ((fuel, left), f) predicate = do
                      childSize <- evidenceSize M.empty [predicate]
                      nextDepth <- childDepth depth size childSize
                      (next, proof) <- visit proofs rules fuel left nextDepth ((size, key, target) : history) predicate
                      Right (next, XApp f proof)
                foldEither solve ((remaining, steps), term) context
          _ -> Left (NoEntailment ("overlapping dictionary instances: " ++ display))
  history <- traverseEither measure seen
  case source of
    KnownGivens proofs -> mapEither snd (visit proofs (ordinaryRules active proofs) initial maxSearchSteps 0 history goal)
    OpenGivens open -> do
      (size, next, direct) <- start initial goal
      case direct of
        Just term -> Right term
        Nothing -> consume size history [] (open next)

verifyCandidate ::
  Maybe (XTerm -> XType -> Either EvidenceFailure ()) ->
  XTerm ->
  XType ->
  Int ->
  SearchOutcome
verifyCandidate verify term goal remaining = case verify of
  Nothing -> SearchFound term remaining
  Just check -> case check term goal of
    Left failure -> SearchFatal failure
    Right () -> SearchFound term remaining

replaySteps ::
  (XType -> Either EvidenceFailure XType) ->
  [XTerm] ->
  XTerm ->
  [QuantifiedStep] ->
  Either EvidenceFailure XTerm
replaySteps substType premiseProofs current remaining =
  seq
    current
    ( case remaining of
        [] -> Right current
        step : rest -> case step of
          QApplyTypes tys -> do
            next <-
              foldEither
                ( \fn ty -> do
                    ty' <- substType ty
                    Right (X.instantiate fn (X.typeApplication ty'))
                )
                current
                tys
            replaySteps substType premiseProofs next rest
          QApplyPremise idx ->
            case drop idx premiseProofs of
              p : _ -> replaySteps substType premiseProofs (XApp current p) rest
              [] -> Left (InvalidEvidence "quantified premise proof index out of bounds")
          QApplySelector selName selTys -> do
            selInst <-
              foldEither
                ( \fn ty -> do
                    ty' <- substType ty
                    Right (X.instantiate fn (X.typeApplication ty'))
                )
                (XVarTerm selName)
                selTys
            replaySteps substType premiseProofs (XApp selInst current) rest
    )

stepAllVars :: [QuantifiedStep] -> Set XTyVar
stepAllVars =
  foldlStrict
    ( \acc step -> case step of
        QApplyTypes tys ->
          foldlStrict (\s ty -> Set.union T.compareTyVar s (T.allVars ty)) acc tys
        QApplyPremise _ -> acc
        QApplySelector _ tys ->
          foldlStrict (\s ty -> Set.union T.compareTyVar s (T.allVars ty)) acc tys
    )
    Set.empty

openQuantifiers :: Set XTyVar -> XType -> ([(XTyVar, Kind)], XType, Set XTyVar)
openQuantifiers occupied0 ty0 =
  let go occ nextCand revVars ty = case ty of
        XForall rawVar bound body ->
          case bottomKind bound of
            Nothing -> (reverse revVars, ty, occ)
            Just kind ->
              case freshVariables 1 nextCand occ of
                freshVar@(XTyVar fid) : _ ->
                  let occ' = Set.insert T.compareTyVar freshVar occ
                      body' = T.substitute rawVar (XVar freshVar) body
                      revVars' = (freshVar, kind) : revVars
                      nextCand' = fid - 1
                   in seq occ' (seq nextCand' (seq revVars' (go occ' nextCand' revVars' body')))
                [] -> (reverse revVars, ty, occ)
        _ -> (reverse revVars, ty, occ)
   in go occupied0 (-1) [] ty0

data RuleMatch
  = RuleNoMatch
  | RuleSizeLimit
  | RuleMatched XTerm (XType -> Either EvidenceFailure XType) [XType] [QuantifiedStep]

disjointDictionaryHeads :: XType -> XType -> Bool
disjointDictionaryHeads lhs rhs = case lhs of
  XCon c _ -> case rhs of
    XCon d _ -> not (eqString c d)
    _ -> False
  _ -> False

matchQuantifiedRule ::
  DataEnv ->
  Map XTyVar XType ->
  QuantifiedRule ->
  XType ->
  RuleMatch
matchQuantifiedRule datatypes gamma (QuantifiedRule baseProof qVars qPrems qHead qSteps) goal =
  if disjointDictionaryHeads qHead goal
    then RuleNoMatch
    else
      case typeWithinBudget maxQuantifiedTypeNodes goal of
        Nothing -> RuleSizeLimit
        Just _ ->
          let flexible = M.fromList T.compareTyVar qVars
              lookupVars revAcc remaining substitution = case remaining of
                [] -> Just (reverse revAcc)
                (v, _) : more -> case M.lookup T.compareTyVar v substitution of
                  Nothing -> Nothing
                  Just ty ->
                    let acc' = ty : revAcc
                     in seq acc' (lookupVars acc' more substitution)
           in case match datatypes gamma flexible M.empty qHead goal of
                Left _ -> RuleNoMatch
                Right substitution ->
                  case lookupVars [] qVars substitution of
                    Nothing -> RuleNoMatch
                    Just matchedTypes ->
                      if not (all (\t -> isJust (typeWithinBudget maxQuantifiedTypeNodes t)) matchedTypes)
                        then RuleSizeLimit
                        else
                          let occupied =
                                foldlStrict
                                  (Set.union T.compareTyVar)
                                  ( Set.union
                                      T.compareTyVar
                                      (stepAllVars qSteps)
                                      ( foldlStrict
                                          (Set.union T.compareTyVar)
                                          (T.allVars qHead)
                                          (map T.allVars qPrems)
                                      )
                                  )
                                  (map T.allVars matchedTypes)
                              fresh = freshVariables (length qVars) (-1) occupied
                              substType ty =
                                case boundedReplaceType maxQuantifiedTypeNodes qVars fresh matchedTypes ty of
                                  Nothing -> Left (InvalidEvidence "quantified constraint search exceeded type-size limit")
                                  Just ty' -> Right ty'
                           in case traverseEither substType qPrems of
                                Left _ -> RuleSizeLimit
                                Right instPrems -> RuleMatched baseProof substType instPrems qSteps

collectMatchedRules ::
  DataEnv ->
  Map XTyVar XType ->
  XType ->
  [(XTerm, XType -> Either EvidenceFailure XType, [XType], [QuantifiedStep])] ->
  [QuantifiedRule] ->
  Either EvidenceFailure [(XTerm, XType -> Either EvidenceFailure XType, [XType], [QuantifiedStep])]
collectMatchedRules datatypes gamma goal revAcc remaining = case remaining of
  [] -> Right (reverse revAcc)
  rule : more -> case matchQuantifiedRule datatypes gamma rule goal of
    RuleNoMatch -> collectMatchedRules datatypes gamma goal revAcc more
    RuleSizeLimit -> Left (InvalidEvidence "quantified constraint search exceeded type-size limit")
    RuleMatched baseProof substType instPrems qSteps ->
      let acc' = (baseProof, substType, instPrems, qSteps) : revAcc
       in seq acc' (collectMatchedRules datatypes gamma goal acc' more)

-- Quantified introduction and rule premises share a bounded projection
-- queue. Ordinary search uses the demand-driven stream instead.
data EvidenceScope
  = EvidenceScope
      DataEnv
      (Map XTyVar XType)
      [(XName, XType)]
      [(XName, XType)]
      (XType -> [(XName, XType)])
      (Either EvidenceFailure ([(XName, XTerm, XType)], ([QuantifiedRule], Bool)))
      (Maybe (XTerm -> XType -> Either EvidenceFailure ()))
      !Int

evidenceScope ::
  DataEnv ->
  Map XTyVar XType ->
  [(XName, XType)] ->
  [(XName, XType)] ->
  (XType -> [(XName, XType)]) ->
  Maybe (XTerm -> XType -> Either EvidenceFailure ()) ->
  Int ->
  EvidenceScope
evidenceScope datatypes gamma givens selectors instances verify lastNameId =
  let seeds = map (\(name, ty) -> (name, XVarTerm name, ty, Set.empty)) givens
      finish proofs = (proofs, expandQuantifiedRules datatypes gamma selectors proofs)
      limited = do
        proofs <- closeGivenBounded datatypes gamma selectors seeds
        Right (finish proofs)
   in EvidenceScope datatypes gamma givens selectors instances limited verify lastNameId

quantifiedGoal :: XType -> Bool
quantifiedGoal ty = case ty of
  XForall _ bound _ -> isJust (bottomKind bound)
  _ -> False

-- Direct and projected proofs are separate priority levels. Only a
-- quantified wanted needs a second matching root to establish ambiguity.
goalProof ::
  forall a.
  (a -> a -> Bool) ->
  Bool ->
  XType ->
  [(a, XTerm, XType)] ->
  Either EvidenceFailure (Maybe XTerm)
goalProof = goalProofWithin (-1)

goalProofWithin ::
  forall a.
  Int ->
  (a -> a -> Bool) ->
  Bool ->
  XType ->
  [(a, XTerm, XType)] ->
  Either EvidenceFailure (Maybe XTerm)
goalProofWithin limit sameRoot bounded goal candidates =
  let quantified = quantifiedGoal goal
      loop remaining selected pending = case pending of
        [] -> Right (mapOptional snd selected)
        (root, proof, ty) : more ->
          if remaining == 0
            then Left (NoEntailment "dictionary closure limit exceeded")
            else
              let next = if remaining < 0 then remaining else remaining - 1
               in seq next
                    ( if bounded && not (withinQuantifiedBudget ty)
                        then Left typeLimitFailure
                        else
                          if not (T.alphaEq goal ty)
                            then loop next selected more
                            else
                              if not quantified
                                then Right (Just proof)
                                else case selected of
                                  Nothing -> loop next (Just (root, proof)) more
                                  Just (first, _) ->
                                    if sameRoot first root
                                      then loop next selected more
                                      else Left (NoEntailment ("overlapping quantified constraints: " ++ boundedTypeLabel goal))
                    )
   in loop limit Nothing candidates

searchBudgeted :: EvidenceScope -> Int -> [XType] -> Int -> XType -> SearchOutcome
searchBudgeted scope@(EvidenceScope datatypes gamma givens selectors _ closure _ _) quantDepth seen steps goal =
  let quantified = quantifiedGoal goal
      projected =
        if quantified
          then do
            let seeds = map (\(name, ty) -> (name, XVarTerm name, ty, Set.empty)) givens
            proofs <- closeGivenBoundedFor (Just goal) datatypes gamma selectors seeds
            Right (proofs, expandQuantifiedRules datatypes gamma selectors proofs)
          else closure
      goalText = boundedTypeLabel goal
      sameGoal prior = withinQuantifiedBudget prior && T.alphaEq goal prior
   in if not (withinQuantifiedBudget goal)
        then SearchFatal typeLimitFailure
        else
          if quantDepth >= maxResolutionDepth
            then SearchFatal (NoEntailment ("dictionary resolution depth limit exceeded: " ++ goalText))
            else
              if steps <= 0
                then SearchFatal (NoEntailment ("dictionary resolution search budget exceeded: " ++ goalText))
                else
                  let steps1 = steps - 1
                      direct = map (\(name, ty) -> (name, XVarTerm name, ty)) givens
                   in seq
                        steps1
                        ( if any sameGoal seen
                            then SearchMiss ("cyclic dictionary resolution: " ++ goalText) steps1
                            else case goalProof X.equalName True goal direct of
                              Left failure -> SearchFatal failure
                              Right (Just proof) -> SearchFound proof steps1
                              Right Nothing -> case projected of
                                Left failure -> SearchFatal failure
                                Right (proofs, rules) -> case goalProof X.equalName True goal proofs of
                                  Left failure -> SearchFatal failure
                                  Right (Just proof) -> SearchFound proof steps1
                                  Right Nothing ->
                                    if snd rules
                                      then SearchFatal (NoEntailment ("dictionary closure limit exceeded: " ++ goalText))
                                      else
                                        if quantified
                                          then introQuantifiedGoal scope quantDepth seen steps1 goal
                                          else searchRules scope quantDepth seen steps1 goal proofs (fst rules)
                        )

searchRules :: EvidenceScope -> Int -> [XType] -> Int -> XType -> [(XName, XTerm, XType)] -> [QuantifiedRule] -> SearchOutcome
searchRules scope@(EvidenceScope datatypes gamma _ _ instances _ _ _) quantDepth seen steps goal proofs rules =
  let goalText = boundedTypeLabel goal
      nextDepth = quantDepth + 1
      tryInstances budget =
        let rows = map (\(_, proof, ty) -> (proof, ty)) proofs
            matchesForGoal = do
              size <- evidenceSizeUsing True M.empty [goal]
              mapEither snd (matchingInstancesUsing True datatypes gamma instances rows evidenceFuel quantDepth size goal)
         in case matchesForGoal of
              Left failure -> SearchFatal failure
              Right [] ->
                SearchMiss ("no instance or given constraint for " ++ (goalText ++ "; ambiguous uses need a type annotation")) budget
              Right [(term, context)] ->
                case provePremiseList scope nextDepth (goal : seen) budget [] context of
                  PremiseFatal failure -> SearchFatal failure
                  PremiseMiss message nextSteps -> SearchMiss message nextSteps
                  PremiseFound premiseProofs finalSteps ->
                    SearchFound (foldlStrict XApp term premiseProofs) finalSteps
              Right _ -> SearchFatal (NoEntailment ("overlapping dictionary instances: " ++ goalText))
   in case collectMatchedRules datatypes gamma goal [] rules of
        Left failure -> SearchFatal failure
        Right [] -> tryInstances steps
        Right matched -> tryQuantifiedRules scope quantDepth seen goal Nothing steps matched tryInstances

data PremiseOutcome
  = PremiseFound [XTerm] !Int
  | PremiseMiss String !Int
  | PremiseFatal EvidenceFailure

provePremiseList :: EvidenceScope -> Int -> [XType] -> Int -> [XTerm] -> [XType] -> PremiseOutcome
provePremiseList scope quantDepth seen steps revAcc remaining =
  case remaining of
    [] -> PremiseFound (reverse revAcc) steps
    predicate : rest ->
      case searchBudgeted scope quantDepth seen steps predicate of
        SearchFatal failure -> PremiseFatal failure
        SearchMiss message nextSteps -> PremiseMiss message nextSteps
        SearchFound proof nextSteps ->
          let acc' = proof : revAcc
           in seq acc' (provePremiseList scope quantDepth seen nextSteps acc' rest)

tryQuantifiedRules ::
  EvidenceScope ->
  Int ->
  [XType] ->
  XType ->
  Maybe XTerm ->
  Int ->
  [(XTerm, XType -> Either EvidenceFailure XType, [XType], [QuantifiedStep])] ->
  (Int -> SearchOutcome) ->
  SearchOutcome
tryQuantifiedRules scope@(EvidenceScope _ _ _ _ _ _ verify _) quantDepth seen goal found curSteps remaining onFallback =
  case remaining of
    [] -> case found of
      Just term -> SearchFound term curSteps
      Nothing ->
        if curSteps <= 0
          then SearchFatal (NoEntailment ("dictionary resolution search budget exceeded: " ++ boundedTypeLabel goal))
          else onFallback curSteps
    (baseProof, substType, instPremises, ruleSteps) : more ->
      if curSteps <= 0
        then SearchFatal (NoEntailment ("dictionary resolution search budget exceeded: " ++ boundedTypeLabel goal))
        else
          let stepBudget = curSteps - 1
              resume selected budget = tryQuantifiedRules scope quantDepth seen goal selected budget more onFallback
           in seq
                stepBudget
                ( case provePremiseList scope (quantDepth + 1) (goal : seen) stepBudget [] instPremises of
                    PremiseFatal failure -> SearchFatal failure
                    PremiseMiss _ afterMiss -> resume found afterMiss
                    PremiseFound premiseProofs afterFound ->
                      case replaySteps substType premiseProofs baseProof ruleSteps of
                        Left failure -> SearchFatal failure
                        Right term ->
                          case verifyCandidate verify term goal afterFound of
                            SearchFatal failure -> SearchFatal failure
                            SearchMiss _ nextSteps -> resume found nextSteps
                            SearchFound validTerm _ -> case found of
                              Nothing -> resume (Just validTerm) afterFound
                              Just _ ->
                                SearchFatal (NoEntailment ("overlapping quantified constraints: " ++ boundedTypeLabel goal))
                )

introQuantifiedGoal :: EvidenceScope -> Int -> [XType] -> Int -> XType -> SearchOutcome
introQuantifiedGoal (EvidenceScope datatypes gamma givens selectors instances _ verify lastNameId) quantDepth seen steps goal =
  let small pair = withinQuantifiedBudget (snd pair)
   in if not (withinQuantifiedBudget goal && all small givens && all small selectors)
        then SearchFatal typeLimitFailure
        else
          let occupy acc pair = Set.union T.compareTyVar acc (T.allVars (snd pair))
              initial = Set.union T.compareTyVar (Set.fromList T.compareTyVar (M.keys gamma)) (T.allVars goal)
              occupied = foldlStrict occupy (foldlStrict occupy initial givens) selectors
           in case openQuantifiers occupied goal of
                (skVars, skBody, _) -> case arguments skBody of
                  (skPrems, skHead) ->
                    let premCount = length skPrems
                     in if premCount > 0 && lastNameId > maxNameIdentity - premCount
                          then SearchFatal (InvalidEvidence "evidence identity supply exhausted")
                          else
                            let gamma' = extendRuleGamma gamma skVars
                                pNames =
                                  if premCount == 0
                                    then []
                                    else map (\i -> XName (lastNameId + i) ("qGiven" ++ showInt (i - 1))) (range 1 premCount)
                                newGivens = zip pNames skPrems
                                givens' = append newGivens givens
                                inner = evidenceScope datatypes gamma' givens' selectors instances Nothing (lastNameId + premCount)
                             in case searchBudgeted inner (quantDepth + 1) (goal : seen) steps skHead of
                                  SearchFatal failure -> SearchFatal failure
                                  SearchMiss message nextSteps -> SearchMiss message nextSteps
                                  SearchFound bodyTerm nextSteps ->
                                    let lamTerm = foldr (\(n, t) b -> XAbs n t b) bodyTerm newGivens
                                        polyTerm = foldr (\(s, k) b -> XTypeAbs s (kindToBound k) b) lamTerm skVars
                                     in verifyCandidate verify polyTerm goal nextSteps

closeGiven ::
  DataEnv ->
  Map XTyVar XType ->
  [(EvidenceRole, XName, XType)] ->
  [XType] ->
  [(XTerm, XType, Set XName)] ->
  [(XTerm, XType)]
closeGiven datatypes gamma candidates =
  closeGivenWith
    datatypes
    gamma
    (candidatePairs SuperclassEvidence candidates)

-- The public closure also accepts arbitrary terms. Give each anonymous
-- seed its own key and carry it through both arms of a projection diamond.
compareProjectionRoot :: Either Int XName -> Either Int XName -> Int
compareProjectionRoot first second = case (first, second) of
  (Left i, Left j) -> compareInt i j
  (Left _, Right _) -> (0 - 1)
  (Right _, Left _) -> 1
  (Right x, Right y) -> X.compareName x y

closeGivenWith ::
  DataEnv ->
  Map XTyVar XType ->
  [(XName, XType)] ->
  [XType] ->
  [(XTerm, XType, Set XName)] ->
  [(XTerm, XType)]
closeGivenWith datatypes gamma available seenInit seedsInit =
  let rooted index seeds = case seeds of
        [] -> []
        (proof, ty, path) : rest ->
          let root = case projectionRoot proof of
                Just name -> Right name
                Nothing -> Left index
              next = index + 1
           in (root, proof, ty, path) : seq next (rooted next rest)
      proofs = givenStream compareProjectionRoot datatypes gamma available seenInit (rooted 0 seedsInit)
   in map (\(_, proof, ty) -> (proof, ty)) proofs

-- Each FIFO entry is a lazy batch of children. Only the batch spine
-- is reversed at a level boundary. Yield before inspecting any selector
-- so an ordinary first hit need not open the rest of the graph.
givenStream ::
  forall r.
  (r -> r -> Int) ->
  DataEnv ->
  Map XTyVar XType ->
  [(XName, XType)] ->
  [XType] ->
  [(r, XTerm, XType, Set XName)] ->
  [(r, XTerm, XType)]
givenStream compareRoot datatypes gamma available seenInit seeds =
  let project root proof ty path candidate =
        if Set.member X.compareName (fst candidate) path
          then Nothing
          else case projectGiven datatypes gamma proof ty path candidate of
            Nothing -> Nothing
            Just (p, t, nextPath) -> Just (root, p, t, nextPath)
      loop seenByRoot ready revPending = case ready of
        [] -> case revPending of
          [] -> []
          _ -> loop seenByRoot (reverse revPending) []
        [] : batches -> loop seenByRoot batches revPending
        ((root, proof, ty, path) : rest) : batches ->
          let prior = M.findWithDefault compareRoot seenInit root seenByRoot
           in if any (T.alphaEq ty) prior
                then loop seenByRoot (rest : batches) revPending
                else
                  let next = M.insert compareRoot root (ty : prior) seenByRoot
                      pending = case available of
                        [] -> revPending
                        _ -> mapMaybe (project root proof ty path) available : revPending
                   in (root, proof, ty) : seq next (seq pending (loop next (rest : batches) pending))
   in loop M.empty [seeds] []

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

-- Preserve distinct roots only on paths to a quantified superclass.
-- Elsewhere alpha-equivalent seeds must still share even a growing
-- projection. Index the selector heads once, without instantiating them.
ruleSources :: [(XName, XType)] -> XType -> Bool
ruleSources selectors =
  let edge (_, ty) = case snd (quantifiers ty) of
        XArrow arg result -> Just (arg, result)
        _ -> Nothing
      edges = mapMaybe edge selectors
      seeds = map fst (filter (compose quantifiedGoal snd) edges)
      parent table (arg, result) = case fst (typeHead result) of
        Nothing -> table
        Just cls -> M.insertWith compareString append cls [arg] table
      parents = foldlStrict parent M.empty edges
      visit seen queue = case queue of
        [] -> Just seen
        arg : rest -> case fst (typeHead arg) of
          Nothing -> Nothing
          Just cls ->
            if Set.member compareString cls seen
              then visit seen rest
              else
                let next = Set.insert compareString cls seen
                    more = M.findWithDefault compareString [] cls parents
                 in seq next (visit next (append more rest))
   in case seeds of
        [] -> \_ -> False
        _ -> case visit Set.empty seeds of
          Nothing -> \_ -> True
          Just sources -> \ty -> case fst (typeHead ty) of
            Nothing -> True
            Just cls -> Set.member compareString cls sources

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
      rooted = ruleSources selectors
      rootKey proof ty = case if rooted ty then projectionRoot proof else Nothing of
        Just name -> Right name
        Nothing -> Left 0
      admit seed fuel visited inputs ready pending = case inputs of
        [] -> step fuel visited ready pending
        (proof, ty, path) : rest ->
          let usable ((name, _), arg) = not (Set.member X.compareName name path) && compatibleHead ty arg
              relevant = map fst (filter usable available)
              continue next known = admit seed next known rest ready
              root = rootKey proof ty
              prior = M.findWithDefault compareProjectionRoot [] root visited
           in if quantifiedGoal ty || (seed && null relevant)
                then case evidenceCharge fuel 1 of
                  Left failure -> GivenFail failure
                  Right next -> GivenItem (proof, ty) (continue next visited pending)
                else case rememberGivenWithHeads fuel prior ty of
                  Left failure -> GivenFail failure
                  Right (next, True, _) -> continue next visited pending
                  Right (next, False, size) ->
                    let more = (proof, ty, path, relevant) : pending
                        known = M.insert compareProjectionRoot root ((size, typeHead ty, ty) : prior) visited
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
   in admit True initial M.empty seeds [] []

-- Count distinct proofs when enqueuing, so a wide fan-out cannot build
-- an unbounded list before the next iteration checks the closure limit.
data GivenQueue = GivenQueue !Int (Map XName [XType]) [(XName, XTerm, XType, Set XName)]

enqueueGiven ::
  GivenQueue ->
  (XName, XTerm, XType, Set XName) ->
  Either EvidenceFailure GivenQueue
enqueueGiven queue@(GivenQueue remaining seen pending) item@(root, _, ty, _) =
  if not (withinQuantifiedBudget ty)
    then Left typeLimitFailure
    else
      let prior = M.findWithDefault X.compareName [] root seen
       in if any (T.alphaEq ty) prior
            then Right queue
            else
              if remaining <= 0
                then Left (NoEntailment "dictionary closure limit exceeded")
                else
                  let seen' = M.insert X.compareName root (ty : prior) seen
                      pending' = item : pending
                   in seq seen' (seq pending' (Right (GivenQueue (remaining - 1) seen' pending')))

closeGivenBounded ::
  DataEnv ->
  Map XTyVar XType ->
  [(XName, XType)] ->
  [(XName, XTerm, XType, Set XName)] ->
  Either EvidenceFailure [(XName, XTerm, XType)]
closeGivenBounded = closeGivenBoundedFor Nothing

-- The direct level has already missed. For a quantified wanted, report
-- the second projected root immediately, before expanding later branches.
closeGivenBoundedFor ::
  Maybe XType ->
  DataEnv ->
  Map XTyVar XType ->
  [(XName, XType)] ->
  [(XName, XTerm, XType, Set XName)] ->
  Either EvidenceFailure [(XName, XTerm, XType)]
closeGivenBoundedFor wanted datatypes gamma selectors seeds =
  let project root proof ty path state@(queue, selected) candidate =
        if Set.member X.compareName (fst candidate) path
          then Right state
          else do
            result <- boundedSpecialize datatypes gamma superclassArgument ty candidate
            case result of
              Just (selector, _, [argument], target) ->
                if not (T.alphaEq argument ty)
                  then Right state
                  else do
                    next <- enqueueGiven queue (root, XApp selector proof, target, Set.insert X.compareName (fst candidate) path)
                    case wanted of
                      Nothing -> Right (next, selected)
                      Just goal ->
                        if not (T.alphaEq goal target)
                          then Right (next, selected)
                          else case selected of
                            Nothing -> Right (next, Just root)
                            Just first ->
                              if X.equalName first root
                                then Right (next, selected)
                                else Left (NoEntailment ("overlapping quantified constraints: " ++ boundedTypeLabel goal))
              _ -> Right state
      loop state@(queue, selected) acc ready = case ready of
        [] -> case queue of
          GivenQueue budget seen pending -> case pending of
            [] -> Right (reverse acc)
            _ -> loop (GivenQueue budget seen [], selected) acc (reverse pending)
        (root, proof, ty, path) : rest -> do
          next <- foldEither (project root proof ty path) state selectors
          let acc' = (root, proof, ty) : acc
          seq next (seq acc' (loop next acc' rest))
   in do
        initial <- foldEither enqueueGiven (GivenQueue maxClosureSteps M.empty []) seeds
        loop (initial, Nothing) [] []

quantifiedRuleScheme :: [(XTyVar, Kind)] -> [XType] -> XType -> XType
quantifiedRuleScheme qVars qPrems qHead =
  foldr (\(v, k) b -> XForall v (kindToBound k) b) (foldr XArrow qHead qPrems) qVars

data RuleSeed
  = RuleSeed (Map XTyVar XType) XTerm [(XTyVar, Kind)] [XType] XType [QuantifiedStep] (Set XName)

data RuleQueue = RuleQueue !Int [XType] [RuleSeed]

enqueueRule :: RuleQueue -> RuleSeed -> Either () RuleQueue
enqueueRule queue@(RuleQueue remaining seen pending) item@(RuleSeed _ _ vars premises head _ _) =
  let scheme = quantifiedRuleScheme vars premises head
   in if not (withinQuantifiedBudget scheme)
        then Left ()
        else
          if any (T.alphaEq scheme) seen
            then Right queue
            else
              if remaining <= 0
                then Left ()
                else
                  let pending' = item : pending
                      seen' = scheme : seen
                   in seq pending' (seq seen' (Right (RuleQueue (remaining - 1) seen' pending')))

extendRuleGamma :: Map XTyVar XType -> [(XTyVar, Kind)] -> Map XTyVar XType
extendRuleGamma = foldlStrict (\m (v, k) -> M.insert T.compareTyVar v (kindToBound k) m)

ruleApplications :: Int -> [(XTyVar, Kind)] -> [XType] -> [QuantifiedStep]
ruleApplications offset vars premises =
  let indices = if null premises then [] else range offset (offset + length premises - 1)
   in QApplyTypes (map (\(v, _) -> XVar v) vars) : map QApplyPremise indices

initialRule :: Map XTyVar XType -> XTerm -> XType -> Either () (Maybe RuleSeed)
initialRule gamma proof ty =
  if not (quantifiedGoal ty)
    then Right Nothing
    else
      if not (withinQuantifiedBudget ty)
        then Left ()
        else
          let occupied = Set.union T.compareTyVar (Set.fromList T.compareTyVar (M.keys gamma)) (T.allVars ty)
           in case openQuantifiers occupied ty of
                (vars, body, _) -> case arguments body of
                  (premises, head) ->
                    Right (Just (RuleSeed (extendRuleGamma gamma vars) proof vars premises head (ruleApplications 0 vars premises) Set.empty))

projectRule :: DataEnv -> RuleSeed -> RuleQueue -> (XName, XType) -> Either () RuleQueue
projectRule datatypes (RuleSeed gamma proof vars premises head steps path) queue candidate@(name, _) =
  if Set.member X.compareName name path
    then Right queue
    else case boundedSpecialize datatypes gamma superclassArgument head candidate of
      Left _ -> Left ()
      Right (Just (_, types, [argument], result)) ->
        if not (T.alphaEq argument head)
          then Right queue
          else
            let select = QApplySelector name types
                nextPath = Set.insert X.compareName name path
                occupied =
                  foldlStrict
                    (Set.union T.compareTyVar)
                    (Set.union T.compareTyVar (Set.fromList T.compareTyVar (M.keys gamma)) (Set.union T.compareTyVar (stepAllVars steps) (T.allVars result)))
                    (map T.allVars premises)
             in case openQuantifiers occupied result of
                  ([], _, _) ->
                    enqueueRule queue (RuleSeed gamma proof vars premises result (append steps [select]) nextPath)
                  (innerVars, innerBody, _) -> case arguments innerBody of
                    (innerPremises, innerHead) ->
                      let nextSteps = append steps (select : ruleApplications (length premises) innerVars innerPremises)
                       in enqueueRule
                            queue
                            ( RuleSeed
                                (extendRuleGamma gamma innerVars)
                                proof
                                (append vars innerVars)
                                (append premises innerPremises)
                                innerHead
                                nextSteps
                                nextPath
                            )
      Right _ -> Right queue

expandRootRules ::
  DataEnv ->
  [(XName, XType)] ->
  RuleQueue ->
  [QuantifiedRule] ->
  [RuleSeed] ->
  Either () (Int, [XType], [QuantifiedRule])
expandRootRules datatypes selectors queue acc ready = case ready of
  [] -> case queue of
    RuleQueue remaining seen pending -> case pending of
      [] -> Right (remaining, seen, acc)
      _ -> expandRootRules datatypes selectors (RuleQueue remaining seen []) acc (reverse pending)
  seed@(RuleSeed _ proof vars premises head steps _) : more -> do
    next <- foldEither (projectRule datatypes seed) queue selectors
    let acc' = QuantifiedRule proof vars premises head steps : acc
    seq next (seq acc' (expandRootRules datatypes selectors next acc' more))

expandQuantifiedRules ::
  DataEnv ->
  Map XTyVar XType ->
  [(XName, XType)] ->
  [(XName, XTerm, XType)] ->
  ([QuantifiedRule], Bool)
expandQuantifiedRules datatypes gamma selectors proofs =
  let loop budget seenByRoot acc pending = case pending of
        [] -> (reverse acc, False)
        (root, proof, ty) : more -> case initialRule gamma proof ty of
          Left () -> (reverse acc, True)
          Right Nothing -> loop budget seenByRoot acc more
          Right (Just seed) ->
            let seen = M.findWithDefault X.compareName [] root seenByRoot
                expand = do
                  initial <- enqueueRule (RuleQueue budget seen []) seed
                  expandRootRules datatypes selectors initial acc []
             in case expand of
                  Left () -> (reverse acc, True)
                  Right (nextBudget, nextSeen, acc') ->
                    let seenByRoot' = M.insert X.compareName root nextSeen seenByRoot
                     in seq seenByRoot' (loop nextBudget seenByRoot' acc' more)
   in loop maxClosureSteps M.empty [] proofs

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
matchingInstances = matchingInstancesUsing False

-- The quantified path keeps its scheme and substitution limits even when
-- a liberal instance needs a context-only parameter. A proposal consumes
-- work but never discharges a premise.
skipInstance bounded goal scheme =
  if bounded then disjointInstance goal scheme else not (compatibleHead goal (schemeHead scheme))

checkInstanceVolume bounded scheme =
  when (bounded && not (withinQuantifiedBudget scheme)) (Left typeLimitFailure)

matchingInstancesUsing bounded datatypes gamma instances proofs fuel depth size goal =
  let attempt state@(budget, found) (name, scheme) =
        if skipInstance bounded goal scheme
          then Right state
          else do
            checkInstanceVolume bounded scheme
            let (variables, body) = quantifiers scheme
                (context, head) = arguments body
                flexible = M.fromList T.compareTyVar variables
            available <- evidenceCharge budget (length variables)
            next <- chargePredicatesUsing bounded available M.empty 1 (head : context)
            case match datatypes gamma flexible M.empty head goal of
              Left _ -> Right (next, found)
              Right known -> do
                (remaining, subst) <- contextArgumentsUsing bounded datatypes gamma instances (map snd proofs) next depth size flexible context known
                if M.size subst /= M.size flexible
                  then Right (remaining, found)
                  else do
                    after <- chargePredicatesUsing bounded remaining subst (1 + length variables) (head : context)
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

contextArguments = contextArgumentsUsing False

contextArgumentsUsing bounded datatypes gamma instances givens fuel depth parent flexible context initial =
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
        if skipInstance bounded target scheme
          then Right state
          else do
            checkInstanceVolume bounded scheme
            let (vars, body) = quantifiers scheme
                (premises, head) = arguments body
                params = M.fromList T.compareTyVar vars
                refine fuel subst result actual =
                  case columns params subst head result predicate of
                    Left _ -> Right (fuel, rows)
                    Right more -> do
                      after <- chargePredicatesUsing bounded fuel more (1 + M.size more) [head]
                      if not (compatibleOpen (substitute more head) actual)
                        then Right (after, rows)
                        else case columns flexible result predicate more head of
                          Left _ -> Right (after, rows)
                          Right proposal ->
                            if M.size proposal > M.size result
                              then do
                                next <- chargePredicatesUsing bounded after proposal (1 + M.size proposal) [predicate]
                                refine next more proposal (substitute proposal predicate)
                              else Right (after, (params, premises, head, (more, proposal)) : rows)
            available <- evidenceCharge budget (length vars)
            next <- chargePredicatesUsing bounded available M.empty 1 (head : premises)
            case head of
              XCon _ _ -> if compatibleOpen head target then refine next M.empty known target else Right (next, rows)
              _ -> Right (next, rows)
      improve (budget, known) predicate =
        if determined known predicate
          then Right (budget, known)
          else do
            size <- evidenceSizeUsing bounded known [predicate]
            charged <- evidenceCharge budget (size * (1 + M.size known))
            let target = substitute known predicate
            (next, rows) <- case predicate of
              XCon _ _ -> foldEither (candidate predicate known target) (charged, []) (instances target)
              _ -> Right (charged, [])
            let propose (remaining, options) option =
                  if quantifiedGoal option || not (compatibleHead target option)
                    then Right (remaining, options)
                    else do
                      after <- chargePredicatesUsing bounded remaining M.empty 1 [option]
                      case match datatypes gamma flexible known predicate option of
                        Left _ -> Right (after, options)
                        Right result -> Right (after, result : options)
                -- Keep the bindings shared by all proposals, even across partial rows.
                common rest (fuel, kept) binding@(v, ty) =
                  if M.member T.compareTyVar v known
                    then Right (fuel, binding : kept)
                    else do
                      size <- evidenceSizeUsing bounded M.empty [ty]
                      let key = typeHead ty
                          agree budget rows = case rows of
                            [] -> Right (budget, binding : kept)
                            other : more -> case M.lookup T.compareTyVar v other of
                              Nothing -> Right (budget, kept)
                              Just value -> do
                                n <- evidenceSizeUsing bounded M.empty [value]
                                let same = eqTypeHead key (typeHead value)
                                after <- evidenceCharge budget (if same then 1 + size + n else 1)
                                if same && T.alphaEq ty value then agree after more else Right (after, kept)
                      agree fuel rest
                recover state@(remaining, options) (params, premises, head, (subst, result)) =
                  if determined subst head
                    then do
                      after <- chargePredicatesUsing bounded remaining subst (1 + M.size subst) [head]
                      propose (after, options) (substitute subst head)
                    else
                      if M.size result > M.size known
                        then Right (remaining, result : options)
                        else
                          if null premises || length rows /= 1
                            then Right state
                            else do
                              nextDepth <-
                                if bounded
                                  then
                                    if depth + 1 >= maxResolutionDepth
                                      then Left (NoEntailment "dictionary resolution depth limit exceeded: context argument")
                                      else Right (depth + 1)
                                  else childDepth depth parent size
                              (rest, complete) <- contextArgumentsUsing bounded datatypes gamma instances givens remaining nextDepth size params premises subst
                              final <- chargePredicatesUsing bounded rest complete (1 + M.size complete) [head]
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

typeLimitFailure :: EvidenceFailure
typeLimitFailure = InvalidEvidence "quantified constraint search exceeded type-size limit"

withinQuantifiedBudget :: XType -> Bool
withinQuantifiedBudget ty = isJust (typeWithinBudget maxQuantifiedTypeNodes ty)

boundedSpecialize ::
  DataEnv ->
  Map XTyVar XType ->
  ([XType] -> XType -> Either String XType) ->
  XType ->
  (XName, XType) ->
  Either EvidenceFailure (Maybe (XTerm, [XType], [XType], XType))
boundedSpecialize datatypes gamma select actual (name, scheme) =
  if not (withinQuantifiedBudget scheme && withinQuantifiedBudget actual)
    then Left typeLimitFailure
    else
      let quantified = quantifiers scheme
          variables = fst quantified
          body = snd quantified
          decomposed = arguments body
          context = fst decomposed
          head = snd decomposed
          determine = do
            pattern <- select context head
            substitution <- match datatypes gamma (M.fromList T.compareTyVar variables) M.empty pattern actual
            traverseEither
              ( \variable -> case M.lookup T.compareTyVar (fst variable) substitution of
                  Just ty -> Right ty
                  Nothing -> Left "undetermined instance parameter"
              )
              variables
       in case determine of
            Left _ -> Right Nothing
            Right types -> do
              let occupied = foldlStrict (Set.union T.compareTyVar) (T.allVars body) (map T.allVars types)
                  fresh = freshVariables (length variables) (-1) occupied
                  replace ty = case boundedReplaceType maxQuantifiedTypeNodes variables fresh types ty of
                    Just value -> Right value
                    Nothing -> Left typeLimitFailure
                  term = foldlStrict (\f t -> X.instantiate f (X.typeApplication t)) (XVarTerm name) types
              context' <- traverseEither replace context
              head' <- replace head
              Right (Just (term, types, context', head'))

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

-- Static upper bound for invalidation. Even a missing bucket and a given
-- with no outgoing selector are dependencies of the result.
data ClassQuerySummary = ClassQuerySummary !(Set String) !(Set String) !Bool

emptyClassQueries :: ClassQuerySummary
emptyClassQueries = ClassQuerySummary Set.empty Set.empty False

wildcardClassQueries :: ClassQuerySummary
wildcardClassQueries = ClassQuerySummary Set.empty Set.empty True

mergeClassQueries :: ClassQuerySummary -> ClassQuerySummary -> ClassQuerySummary
mergeClassQueries (ClassQuerySummary a b x) (ClassQuerySummary c d y) =
  ClassQuerySummary (Set.union compareString a c) (Set.union compareString b d) (x || y)

classQueryNames :: ClassQuerySummary -> Set String
classQueryNames (ClassQuerySummary names _ _) = names

classQueryGivenSources :: ClassQuerySummary -> Set String
classQueryGivenSources (ClassQuerySummary _ sources _) = sources

classQueryWildcard :: ClassQuerySummary -> Bool
classQueryWildcard (ClassQuerySummary _ _ wildcard) = wildcard

-- Instance result -> premises and given -> superclasses are separate
-- relations. An opaque premise invalidates only queries reaching its head.
data ClassReachIndex
  = ClassReachIndex !(Map String [String]) !(Map String [String]) !(Set String) !Bool !Bool [String]

classQueryHead :: XType -> Maybe String
classQueryHead ty = case ty of
  XCon cls _ -> if eqString cls "" || eqString cls "$MLF.Quantified" then Nothing else Just cls
  _ -> Nothing

buildClassReachIndex :: [(EvidenceRole, XName, XType)] -> ClassReachIndex
buildClassReachIndex rows = extendClassReachIndex rows (ClassReachIndex M.empty M.empty Set.empty False False [])

extendClassReachIndex :: [(EvidenceRole, XName, XType)] -> ClassReachIndex -> ClassReachIndex
extendClassReachIndex rows base =
  let edge src dst edges = M.insertWith compareString append src [dst] edges
      add index@(ClassReachIndex ins supers opaque badHead badSelector roots) (role, _, scheme) =
        let unknown = ClassReachIndex ins supers opaque True badSelector roots
            invalid = ClassReachIndex ins supers opaque badHead True roots
         in case role of
              GivenEvidence -> case classQueryHead scheme of
                Nothing -> unknown
                Just cls -> ClassReachIndex ins supers opaque badHead badSelector (cls : roots)
              InstanceEvidence -> case arguments (snd (quantifiers scheme)) of
                (premises, result) -> case classQueryHead result of
                  Nothing -> unknown
                  Just cls ->
                    let premise (ClassReachIndex table s w h b g) ty = case classQueryHead ty of
                          Nothing -> ClassReachIndex table s (Set.insert compareString cls w) h b g
                          Just dep -> ClassReachIndex (edge cls dep table) s w h b g
                     in foldlStrict premise index premises
              SuperclassEvidence -> case arguments (snd (quantifiers scheme)) of
                (context, result) -> case superclassArgument context result of
                  Left _ -> invalid
                  Right arg -> case (classQueryHead arg, classQueryHead result) of
                    (Just src, Just dst) -> ClassReachIndex ins (edge src dst supers) opaque badHead badSelector roots
                    _ -> invalid
   in foldlStrict add base rows

-- The module index is immutable. Each request can extend it with local
-- instances and selectors as well as additional given dictionaries.
queryClassSummary :: ClassReachIndex -> [(EvidenceRole, XName, XType)] -> XType -> ClassQuerySummary
queryClassSummary index locals wanted = case classQueryHead wanted of
  Nothing -> wildcardClassQueries
  Just cls -> queryClassNameSummary index locals cls

queryClassNameSummary :: ClassReachIndex -> [(EvidenceRole, XName, XType)] -> String -> ClassQuerySummary
queryClassNameSummary index locals cls =
  let reach edges =
        let visit seen pending next = case pending of
              [] -> case next of
                [] -> seen
                _ -> visit seen (reverse next) []
              x : xs ->
                if Set.member compareString x seen
                  then visit seen xs next
                  else
                    let found = Set.insert compareString x seen
                        more = foldlStrict (\acc y -> y : acc) next (M.findWithDefault compareString [] x edges)
                     in seq found (seq more (visit found xs more))
         in \start -> visit Set.empty start []
      query (ClassReachIndex ins supers opaque badHead badSelector roots) =
        let wanted = reach ins [cls]
            sources = reach supers roots
            wildcard = badHead || badSelector || not (Set.disjoint compareString wanted opaque)
         in ClassQuerySummary (Set.union compareString wanted sources) sources wildcard
   in if eqString cls "" || eqString cls "$MLF.Quantified"
        then wildcardClassQueries
        else case locals of
          [] -> query index
          _ -> query (extendClassReachIndex locals index)

isLimitFailure :: EvidenceFailure -> Bool
isLimitFailure failure = case failure of
  NoEntailment msg ->
    let limit label =
          let prefix = label ++ ": "
           in eqString msg label || (stringLength msg >= stringLength prefix && eqString prefix (stringSlice msg 0 (stringLength prefix)))
     in limit "dictionary resolution depth limit exceeded" || limit "dictionary resolution search budget exceeded" || limit "dictionary closure limit exceeded"
  InvalidEvidence msg ->
    eqString msg (evidenceFailureMessage evidenceLimit)
      || eqString msg (evidenceFailureMessage typeLimitFailure)
      || eqString msg "dictionary resolution reduction stack overflow: non-decreasing depth limit exceeded"
      || eqString msg "evidence identity supply exhausted"

observeClassResolution :: ClassReachIndex -> (XType -> Either EvidenceFailure XTerm) -> XType -> (Either EvidenceFailure XTerm, ClassQuerySummary)
observeClassResolution index resolve wanted =
  let result = resolve wanted
      summary = queryClassSummary index [] wanted
   in ( result,
        case result of
          Left failure -> if isLimitFailure failure then mergeClassQueries summary wildcardClassQueries else summary
          Right _ -> summary
      )

indexedResolverWithClassSummary :: DataEnv -> Map XTyVar XType -> [(EvidenceRole, XName, XType)] -> XType -> (Either EvidenceFailure XTerm, ClassQuerySummary)
indexedResolverWithClassSummary datatypes gamma rows =
  observeClassResolution (buildClassReachIndex rows) (indexedResolver datatypes gamma rows)

scopedResolverWithClassSummary :: DataEnv -> [(EvidenceRole, XName, XType)] -> Map XTyVar XType -> [(EvidenceRole, XName, XType)] -> XType -> (Either EvidenceFailure XTerm, ClassQuerySummary)
scopedResolverWithClassSummary datatypes globals =
  let index = buildClassReachIndex globals
      resolve = scopedResolver datatypes globals
   in \gamma ->
        let scoped = resolve gamma
         in \locals -> observeClassResolution (extendClassReachIndex locals index) (scoped locals)

resolveDictionaryDetailedWithClassSummary :: DataEnv -> Map XTyVar XType -> [(EvidenceRole, XName, XType)] -> XType -> (Either EvidenceFailure XTerm, ClassQuerySummary)
resolveDictionaryDetailedWithClassSummary datatypes gamma rows =
  observeClassResolution (buildClassReachIndex rows) (resolveDictionaryDetailed datatypes gamma rows)

resolveDictionaryWithClassSummary :: DataEnv -> Map XTyVar XType -> [(EvidenceRole, XName, XType)] -> XType -> (Either String XTerm, ClassQuerySummary)
resolveDictionaryWithClassSummary datatypes gamma rows =
  let resolve = resolveDictionaryDetailedWithClassSummary datatypes gamma rows
   in \wanted -> case resolve wanted of
        (result, summary) -> (mapLeft evidenceFailureMessage result, summary)
