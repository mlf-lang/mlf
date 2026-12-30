-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.LLVM.Optimize where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.IntTree as Radix
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as P
import Bootstrap.RuntimeIR (CoreAlt (..), CoreExpr (..), JoinKind (..), RuntimeRep (..))
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types hiding (Core (..))
import qualified Bootstrap.X.Syntax as X
import MLF.Primitive

-- Fresh copies preserve global binder identity uniqueness when rewriting.
data Fresh a = Fresh (Int -> (a, Int))

runFresh :: forall a. Fresh a -> Int -> (a, Int)
runFresh (Fresh f) seed = seq seed (f seed)

freshPure :: forall a. a -> Fresh a
freshPure value = Fresh (\seed -> (value, seed))

freshBind :: forall a b. Fresh a -> (a -> Fresh b) -> Fresh b
freshBind action next =
  Fresh
    ( \seed ->
        case runFresh action seed of
          (value, after) -> seq after (runFresh (next value) after)
    )

instance Functor Fresh where
  fmap function action = freshBind action (\value -> freshPure (function value))

instance Applicative Fresh where
  pure = freshPure
  (<*>) action argument =
    freshBind action (\function -> freshBind argument (\value -> freshPure (function value)))

instance Monad Fresh where
  (>>=) = freshBind

freshName :: Fresh XName
freshName =
  Fresh
    ( \seed ->
        let next = L.advanceIdentity seed 1
         in seq next (XName seed "native", next)
    )

nameId :: XName -> Int
nameId (XName n hint) = n

compareName :: XName -> XName -> Int
compareName a b =
  if (nameId a < nameId b) then (0 - 1) else if (nameId a == nameId b) then 0 else 1

eqName :: XName -> XName -> Bool
eqName a b = (nameId a == nameId b)

matchSeq :: CoreExpr -> Maybe (CoreExpr, CoreExpr)
matchSeq expr =
  case expr of
    CApp (CApp (CPrim PSeq) first) second -> Just (first, second)
    _ -> IR.isSeqCore expr

free :: CoreExpr -> Set XName
free = IR.free

-- Accumulate one representative per free identity across an application.
-- Visit the left operand first, matching the left-biased union of free sets.
data FreeNameInput = FreeNameBase (IntMap XName) | FreeNameTerm IntSet CoreExpr FreeNameInput

data FreeNameFrame
  = AdmitFreeName XName
  | MoreFreeBindings IntSet [(XName, RuntimeRep, CoreExpr)]
  | MoreFreeJoinBindings IntSet [(XName, [(RuntimeRep, XName)], CoreExpr)]
  | MoreFreeBranches IntSet [CoreAlt]

applicationFree :: IntSet -> IntMap XName -> CoreExpr -> IntMap XName
applicationFree bound found expression =
  let -- The right operand inspects its expression and scope before it asks
      -- for the map from the left. Replay insertions from left to right so
      -- duplicate identities keep the caller's earliest representative.
      visit input pending = case input of
        FreeNameBase names -> resume names pending
        FreeNameTerm scope term prior -> case term of
          CVar n ->
            if IS.member (nameId n) scope
              then visit prior pending
              else visit prior (AdmitFreeName n : pending)
          CApp f a -> visit (FreeNameTerm scope a (FreeNameTerm scope f prior)) pending
          CLam n _ body -> visit (FreeNameTerm (IS.insert (nameId n) scope) body prior) pending
          CLet n _ rhs body ->
            visit
              ( FreeNameTerm
                  (IS.insert (nameId n) scope)
                  body
                  (FreeNameTerm scope rhs prior)
              )
              pending
          CLetRec ds body ->
            let inside = L.foldlStrict (\acc (n, _, _) -> IS.insert (nameId n) acc) scope ds
             in bindings inside ds (FreeNameTerm inside body prior) pending
          CJoin _ j ps rhs body ->
            let rhsScope = L.foldlStrict (\acc (_, p) -> IS.insert (nameId p) acc) scope ps
                bodyScope = IS.insert (nameId j) scope
             in visit (FreeNameTerm bodyScope body (FreeNameTerm rhsScope rhs prior)) pending
          CJoinRec _ ds body ->
            let bodyScope = L.foldlStrict (\acc (j, _, _) -> IS.insert (nameId j) acc) scope ds
             in joinBindings bodyScope ds (FreeNameTerm bodyScope body prior) pending
          CJump j args ->
            visit (L.foldlStrict (\acc arg -> FreeNameTerm scope arg acc) (FreeNameTerm scope (CVar j) prior) args) pending
          CCase subject mb _ alternatives ->
            let altBase = case mb of Nothing -> scope; Just n -> IS.insert (nameId n) scope
             in branches altBase alternatives (FreeNameTerm scope subject prior) pending
          _ -> visit prior pending
      resume names pending = case pending of
        [] -> names
        frame : rest -> case frame of
          AdmitFreeName n ->
            let key = nameId n
             in if IM.member key names
                  then resume names rest
                  else resume (IM.insert key n names) rest
          MoreFreeBindings scope ds -> seq names (bindings scope ds (FreeNameBase names) rest)
          MoreFreeJoinBindings scope ds -> seq names (joinBindings scope ds (FreeNameBase names) rest)
          MoreFreeBranches scope alts -> seq names (branches scope alts (FreeNameBase names) rest)
      -- A nonempty strict fold asks for its first result before inspecting
      -- the tail. Keep this boundary even when the input map is partial.
      bindings scope ds prior pending = case ds of
        [] -> visit prior pending
        (_, _, rhs) : rest ->
          visit
            (FreeNameTerm scope rhs prior)
            (MoreFreeBindings scope rest : pending)
      joinBindings scope ds prior pending = case ds of
        [] -> visit prior pending
        (_, ps, rhs) : rest ->
          let rhsScope = L.foldlStrict (\acc (_, p) -> IS.insert (nameId p) acc) scope ps
           in visit (FreeNameTerm rhsScope rhs prior) (MoreFreeJoinBindings scope rest : pending)
      branches scope alts prior pending = case alts of
        [] -> visit prior pending
        CoreAlt pattern body : rest ->
          let inside = L.foldlStrict (\acc n -> IS.insert (nameId n) acc) scope (X.patternNames pattern)
           in visit (FreeNameTerm inside body prior) (MoreFreeBranches scope rest : pending)
   in visit (FreeNameTerm bound expression (FreeNameBase found)) []

freeWith :: (CoreExpr -> Set XName) -> CoreExpr -> Set XName
freeWith descend expression = case expression of
  CVar n -> S.singleton n
  CLam n _ b -> S.delete compareName n (descend b)
  CApp f a -> S.union compareName (descend f) (descend a)
  CLet n _ a b -> S.union compareName (descend a) (S.delete compareName n (descend b))
  CLetRec ds b ->
    S.difference
      compareName
      (S.unions compareName (descend b : L.map (\(_, _, rhs) -> descend rhs) ds))
      (S.fromList compareName (L.map (\(n, _, _) -> n) ds))
  CJoin _ j ps rhs body ->
    S.union
      compareName
      (S.difference compareName (descend rhs) (S.fromList compareName (L.map L.snd ps)))
      (S.delete compareName j (descend body))
  CJoinRec _ ds body ->
    S.difference
      compareName
      ( S.unions
          compareName
          ( descend body
              : L.map
                ( \(_, ps, rhs) ->
                    S.difference
                      compareName
                      (descend rhs)
                      (S.fromList compareName (L.map L.snd ps))
                )
                ds
          )
      )
      (S.fromList compareName (L.map (\(j, _, _) -> j) ds))
  CJump j args -> S.unions compareName (S.singleton j : L.map descend args)
  CCase a mb _ branches ->
    let altFree = S.unions compareName (L.map (freeAlternativeWith descend) branches)
        scoped = case mb of Nothing -> altFree; Just n -> S.delete compareName n altFree
     in S.union compareName (descend a) scoped
  _ -> S.empty

freeAlternative :: CoreAlt -> Set XName
freeAlternative = freeAlternativeWith free

freeAlternativeWith :: (CoreExpr -> Set XName) -> CoreAlt -> Set XName
freeAlternativeWith descend (CoreAlt pattern body) =
  S.difference compareName (descend body) (S.fromList compareName (X.patternNames pattern))

applications :: CoreExpr -> (CoreExpr, [CoreExpr])
applications = IR.applications

collectApplications :: [CoreExpr] -> CoreExpr -> (CoreExpr, [CoreExpr])
collectApplications = IR.collectApplications

lambdas :: CoreExpr -> ([XName], CoreExpr)
lambdas = IR.lambdas

mapErasedChildren :: (CoreExpr -> CoreExpr) -> CoreExpr -> CoreExpr
mapErasedChildren = IR.mapCoreChildren

-- Match the seed's bounded size query: a function larger than the inlining
-- threshold need not have its remaining tree traversed.
remainingSize :: Int -> CoreExpr -> Int
remainingSize = IR.remainingSize

remainingSizes :: Int -> [CoreExpr] -> Int
remainingSizes budget expressions =
  if (budget < 0)
    then (0 - 1)
    else case expressions of
      [] -> budget
      expression : rest -> remainingSizes (remainingSize budget expression) rest

-- Only zero, one, and multiple free uses matter to these rewrites. The limit
-- is shared across siblings, and binder checks keep this query scope-correct.
occurrences :: Int -> XName -> CoreExpr -> Int
occurrences limit name expression =
  if (limit <= 0)
    then 0
    else case expression of
      CVar n -> if eqName name n then 1 else 0
      CLam n _ b ->
        if eqName name n then 0 else occurrences limit name b
      CApp f a ->
        let used = occurrences limit name f
         in used + occurrences (limit - used) name a
      CLet n _ a b ->
        occurrenceTerms limit name (a : (if eqName name n then [] else [b]))
      CLetRec ds b ->
        if L.any (\(n, _, _) -> eqName name n) ds
          then 0
          else occurrenceTerms limit name (b : L.map (\(_, _, a) -> a) ds)
      CJoin _ j ps rhs body ->
        occurrenceTerms
          limit
          name
          ( L.append
              (if L.any (\(_, p) -> eqName name p) ps then [] else [rhs])
              (if eqName name j then [] else [body])
          )
      CJoinRec _ ds body ->
        if L.any (\(j, _, _) -> eqName name j) ds
          then 0
          else
            occurrenceTerms
              limit
              name
              ( body
                  : L.mapMaybe
                    ( \(_, ps, rhs) ->
                        if L.any (\(_, p) -> eqName name p) ps then Nothing else Just rhs
                    )
                    ds
              )
      CJump j args ->
        let headUsed = if eqName name j then 1 else 0
         in headUsed + occurrenceTerms (limit - headUsed) name args
      CCase a mb _ branches ->
        let mbShadows = case mb of Nothing -> False; Just n -> eqName name n
            branchTerms =
              if mbShadows
                then []
                else
                  L.map
                    (\(CoreAlt _ b) -> b)
                    (L.filter (\(CoreAlt p _) -> L.not (L.any (eqName name) (X.patternNames p))) branches)
         in occurrenceTerms limit name (a : branchTerms)
      _ -> 0

occurrenceTerms :: Int -> XName -> [CoreExpr] -> Int
occurrenceTerms limit name expressions =
  if (limit <= 0)
    then 0
    else case expressions of
      [] -> 0
      expression : rest ->
        let used = occurrences limit name expression
         in (used + occurrenceTerms (limit - used) name rest)

traverseFresh :: forall a b. (a -> Fresh b) -> [a] -> Fresh [b]
traverseFresh f values = Fresh (traverseFreshAt f values)

traverseFreshAt :: forall a b. (a -> Fresh b) -> [a] -> Int -> ([b], Int)
traverseFreshAt f values seed = case values of
  [] -> ([], seed)
  a : rest -> case runFresh (f a) seed of
    (value, next) -> case traverseFreshAt f rest next of
      (tail, end) -> (value : tail, end)

nameMapToIntMap :: forall a. Map XName a -> IntMap a
nameMapToIntMap entries =
  if M.null entries
    then IM.empty
    else IM.fromList (L.map (\(key, value) -> (nameId key, value)) (M.toList entries))

copy :: Map XName CoreExpr -> CoreExpr -> Fresh CoreExpr
copy env expression = copyInt (nameMapToIntMap env) expression

copyInt :: IntMap CoreExpr -> CoreExpr -> Fresh CoreExpr
copyInt env expression = Fresh (\seed -> copyIntAt env expression seed)

-- Thread the supply directly through the most common nodes. Keep this
-- worker small and return a pair on every path, including the fallback,
-- so the native backend can pass both results in registers.
copyIntAt :: IntMap CoreExpr -> CoreExpr -> Int -> (CoreExpr, Int)
copyIntAt env expression seed =
  case expression of
    -- Look up the old identity during the copy. A deferred lookup at every
    -- variable retains each historical scope until a later pass forces the
    -- copied term. The replacement itself can still be lazy.
    CVar n -> case IM.lookup (nameId n) env of
      Nothing -> (expression, seed)
      Just replacement -> (replacement, seed)
    CLam n rep b -> case runFresh freshName seed of
      (renamed, next) -> case copyIntAt (IM.insert (nameId n) (CVar renamed) env) b next of
        (body, end) -> (CLam renamed rep body, end)
    CApp f a -> case copyIntAt env f seed of
      (function, next) -> case copyIntAt env a next of
        (argument, end) -> (CApp function argument, end)
    CLet n rep a b -> case runFresh freshName seed of
      (renamed, next) -> case copyIntAt env a next of
        (value, after) -> case copyIntAt (IM.insert (nameId n) (CVar renamed) env) b after of
          (body, end) -> (CLet renamed rep value body, end)
    _ -> case runFresh (copyStructuredInt env expression) seed of
      (term, end) -> (term, end)

copyStructuredInt :: IntMap CoreExpr -> CoreExpr -> Fresh CoreExpr
copyStructuredInt env expression =
  case expression of
    CLetRec ds b ->
      do
        names <- traverseFresh (\_ -> freshName) ds
        let local =
              L.foldlStrict
                (\acc ((old, _, _), renamed) -> IM.insert (nameId old) (CVar renamed) acc)
                env
                (L.zip ds names)
        bindings <- traverseFresh (copyRecursiveInt local) (L.zip names ds)
        body <- copyInt local b
        freshPure (CLetRec bindings body)
    CJoin kind j ps rhs body ->
      do
        j' <- freshName
        pNames <- traverseFresh (\_ -> freshName) ps
        let rhsEnv =
              L.foldlStrict
                (\acc ((_, old), renamed) -> IM.insert (nameId old) (CVar renamed) acc)
                env
                (L.zip ps pNames)
            bodyEnv = IM.insert (nameId j) (CVar j') env
            ps' = L.zipWith (\(rep, _) renamed -> (rep, renamed)) ps pNames
        rhs' <- copyInt rhsEnv rhs
        body' <- copyInt bodyEnv body
        freshPure (CJoin kind j' ps' rhs' body')
    CJoinRec kind ds body ->
      do
        jNames <- traverseFresh (\_ -> freshName) ds
        let joinEnv =
              L.foldlStrict
                (\acc ((old, _, _), renamed) -> IM.insert (nameId old) (CVar renamed) acc)
                env
                (L.zip ds jNames)
            copyJoinDef (j', (_, ps, rhs)) =
              do
                pNames <- traverseFresh (\_ -> freshName) ps
                let rhsEnv =
                      L.foldlStrict
                        (\acc ((_, old), renamed) -> IM.insert (nameId old) (CVar renamed) acc)
                        joinEnv
                        (L.zip ps pNames)
                    ps' = L.zipWith (\(rep, _) renamed -> (rep, renamed)) ps pNames
                rhs' <- copyInt rhsEnv rhs
                freshPure (j', ps', rhs')
        defs' <- traverseFresh copyJoinDef (L.zip jNames ds)
        body' <- copyInt joinEnv body
        freshPure (CJoinRec kind defs' body')
    CJump j args ->
      do
        let j' = case IM.lookup (nameId j) env of
              Just (CVar renamed) -> renamed
              _ -> j
        args' <- traverseFresh (copyInt env) args
        freshPure (CJump j' args')
    CCase a mb rep branches ->
      do
        subject <- copyInt env a
        (mbNext, altEnv) <-
          case mb of
            Nothing -> freshPure (Nothing, env)
            Just scrutName ->
              do
                mb' <- freshName
                freshPure (Just mb', IM.insert (nameId scrutName) (CVar mb') env)
        alternatives <- traverseFresh (copyAlternativeInt altEnv) branches
        freshPure (CCase subject mbNext rep alternatives)
    _ -> freshPure expression

copyRecursiveInt ::
  IntMap CoreExpr ->
  (XName, (XName, RuntimeRep, CoreExpr)) ->
  Fresh (XName, RuntimeRep, CoreExpr)
copyRecursiveInt env (name, (_, rep, value)) =
  do
    copied <- copyInt env value
    freshPure (name, rep, copied)

copyAlternativeInt :: IntMap CoreExpr -> CoreAlt -> Fresh CoreAlt
copyAlternativeInt env (CoreAlt pattern body) =
  do
    let bound = X.patternNames pattern
    names <- traverseFresh (\_ -> freshName) bound
    let pairs = L.zip bound names
        renaming =
          L.foldlStrict
            (\acc (old, renamed) -> IM.insert (nameId old) renamed acc)
            IM.empty
            pairs
        local =
          L.foldlStrict
            (\acc (old, renamed) -> IM.insert (nameId old) (CVar renamed) acc)
            env
            pairs
        patternNext =
          case pattern of
            XDefaultPattern name -> XDefaultPattern (renameMaybeInt renaming name)
            XConstructorPattern c fields ->
              XConstructorPattern c (L.map (renameMaybeInt renaming) fields)
    result <- copyInt local body
    freshPure (CoreAlt patternNext result)

-- Tracked clone identical to copyInt, additionally recording newId -> oldId
-- only for binders in tracked (or all binders when trackAll is True) so M2
-- side-tables survive copyInt renumbering without retaining all crate IDs.
copyIntTracked ::
  Bool ->
  IntSet ->
  IntMap CoreExpr ->
  Int ->
  IntMap Int ->
  CoreExpr ->
  (CoreExpr, Int, IntMap Int)
copyIntTracked trackAll tracked env seed origins expression =
  let recordOrigin s oldId o =
        if trackAll || IS.member oldId tracked
          then let next = IM.insert s oldId o in seq next next
          else o
      copyList curEnv s o rev items =
        case items of
          [] -> (L.reverse rev, s, o)
          item : rest ->
            case copyIntTracked trackAll tracked curEnv s o item of
              (copied, s1, o1) -> copyList curEnv s1 o1 (copied : rev) rest
      allocJoinParams baseEnv s o rev ps =
        case ps of
          [] -> (L.reverse rev, baseEnv, s, o)
          (rep, old) : rest ->
            let renamed = XName s "native"
                s1 = L.advanceIdentity s 1
                o1 = recordOrigin s (nameId old) o
                nextEnv = IM.insert (nameId old) (CVar renamed) baseEnv
             in seq s1 (seq o1 (allocJoinParams nextEnv s1 o1 ((rep, renamed) : rev) rest))
   in case expression of
        CVar n -> case IM.lookup (nameId n) env of
          Nothing -> (expression, seed, origins)
          Just replacement -> (replacement, seed, origins)
        CLam n rep b ->
          let renamed = XName seed "native"
              seed1 = L.advanceIdentity seed 1
              origins1 = recordOrigin seed (nameId n) origins
           in seq
                seed1
                ( seq
                    origins1
                    ( case copyIntTracked trackAll tracked (IM.insert (nameId n) (CVar renamed) env) seed1 origins1 b of
                        (body, seed2, origins2) -> (CLam renamed rep body, seed2, origins2)
                    )
                )
        CApp f a ->
          case copyIntTracked trackAll tracked env seed origins f of
            (fn, seed1, origins1) ->
              case copyIntTracked trackAll tracked env seed1 origins1 a of
                (arg, seed2, origins2) -> (CApp fn arg, seed2, origins2)
        CLet n rep a b ->
          let renamed = XName seed "native"
              seed1 = L.advanceIdentity seed 1
              origins1 = recordOrigin seed (nameId n) origins
           in seq
                seed1
                ( seq
                    origins1
                    ( case copyIntTracked trackAll tracked env seed1 origins1 a of
                        (value, seed2, origins2) ->
                          case copyIntTracked trackAll tracked (IM.insert (nameId n) (CVar renamed) env) seed2 origins2 b of
                            (body, seed3, origins3) -> (CLet renamed rep value body, seed3, origins3)
                    )
                )
        CLetRec ds b ->
          let allocDefs s o rev rows =
                case rows of
                  [] -> (L.reverse rev, s, o)
                  (old, _, _) : rest ->
                    let renamed = XName s "native"
                        s1 = L.advanceIdentity s 1
                        o1 = recordOrigin s (nameId old) o
                     in seq s1 (seq o1 (allocDefs s1 o1 (renamed : rev) rest))
              copyDefs local s o rev pairs =
                case pairs of
                  [] -> (L.reverse rev, s, o)
                  (renamed, (_, rep, rhs)) : rest ->
                    case copyIntTracked trackAll tracked local s o rhs of
                      (copied, s1, o1) -> copyDefs local s1 o1 ((renamed, rep, copied) : rev) rest
           in case allocDefs seed origins [] ds of
                (names, seed1, origins1) ->
                  let local =
                        L.foldlStrict
                          (\acc ((old, _, _), renamed) -> IM.insert (nameId old) (CVar renamed) acc)
                          env
                          (L.zip ds names)
                   in case copyDefs local seed1 origins1 [] (L.zip names ds) of
                        (bindings, seed2, origins2) ->
                          case copyIntTracked trackAll tracked local seed2 origins2 b of
                            (body, seed3, origins3) -> (CLetRec bindings body, seed3, origins3)
        CJoin kind j ps rhs body ->
          let j' = XName seed "native"
              seed1 = L.advanceIdentity seed 1
              origins1 = recordOrigin seed (nameId j) origins
           in seq
                seed1
                ( seq
                    origins1
                    ( case allocJoinParams env seed1 origins1 [] ps of
                        (ps', rhsEnv, seed2, origins2) ->
                          case copyIntTracked trackAll tracked rhsEnv seed2 origins2 rhs of
                            (rhs', seed3, origins3) ->
                              case copyIntTracked trackAll tracked (IM.insert (nameId j) (CVar j') env) seed3 origins3 body of
                                (body', seed4, origins4) -> (CJoin kind j' ps' rhs' body', seed4, origins4)
                    )
                )
        CJoinRec kind ds body ->
          let allocJoins s o rev rows =
                case rows of
                  [] -> (L.reverse rev, s, o)
                  (old, _, _) : rest ->
                    let renamed = XName s "native"
                        s1 = L.advanceIdentity s 1
                        o1 = recordOrigin s (nameId old) o
                     in seq s1 (seq o1 (allocJoins s1 o1 (renamed : rev) rest))
              copyJoinDefs joinEnv s o rev pairs =
                case pairs of
                  [] -> (L.reverse rev, s, o)
                  (j', (_, ps, rhs)) : rest ->
                    case allocJoinParams joinEnv s o [] ps of
                      (ps', rhsEnv, s1, o1) ->
                        case copyIntTracked trackAll tracked rhsEnv s1 o1 rhs of
                          (rhs', s2, o2) -> copyJoinDefs joinEnv s2 o2 ((j', ps', rhs') : rev) rest
           in case allocJoins seed origins [] ds of
                (jNames, seed1, origins1) ->
                  let joinEnv =
                        L.foldlStrict
                          (\acc ((old, _, _), renamed) -> IM.insert (nameId old) (CVar renamed) acc)
                          env
                          (L.zip ds jNames)
                   in case copyJoinDefs joinEnv seed1 origins1 [] (L.zip jNames ds) of
                        (defs', seed2, origins2) ->
                          case copyIntTracked trackAll tracked joinEnv seed2 origins2 body of
                            (body', seed3, origins3) -> (CJoinRec kind defs' body', seed3, origins3)
        CJump j args ->
          let j' = case IM.lookup (nameId j) env of
                Just (CVar renamed) -> renamed
                _ -> j
           in case copyList env seed origins [] args of
                (args', seed1, origins1) -> (CJump j' args', seed1, origins1)
        CCase a mb rep branches ->
          let allocNames s o rev rows =
                case rows of
                  [] -> (L.reverse rev, s, o)
                  old : rest ->
                    let renamed = XName s "native"
                        s1 = L.advanceIdentity s 1
                        o1 = recordOrigin s (nameId old) o
                     in seq s1 (seq o1 (allocNames s1 o1 (renamed : rev) rest))
              copyAlts altEnv s o rev alts =
                case alts of
                  [] -> (L.reverse rev, s, o)
                  CoreAlt pattern body : rest ->
                    let bound = X.patternNames pattern
                     in case allocNames s o [] bound of
                          (names, s1, o1) ->
                            let pairs = L.zip bound names
                                renaming =
                                  L.foldlStrict
                                    (\acc (old, renamed) -> IM.insert (nameId old) renamed acc)
                                    IM.empty
                                    pairs
                                local =
                                  L.foldlStrict
                                    (\acc (old, renamed) -> IM.insert (nameId old) (CVar renamed) acc)
                                    altEnv
                                    pairs
                                patternNext =
                                  case pattern of
                                    XDefaultPattern name -> XDefaultPattern (renameMaybeInt renaming name)
                                    XConstructorPattern c fields ->
                                      XConstructorPattern c (L.map (renameMaybeInt renaming) fields)
                             in case copyIntTracked trackAll tracked local s1 o1 body of
                                  (res, s2, o2) -> copyAlts altEnv s2 o2 (CoreAlt patternNext res : rev) rest
           in case copyIntTracked trackAll tracked env seed origins a of
                (subject, seed1, origins1) ->
                  case mb of
                    Nothing ->
                      case copyAlts env seed1 origins1 [] branches of
                        (alternatives, seed2, origins2) ->
                          (CCase subject Nothing rep alternatives, seed2, origins2)
                    Just scrutName ->
                      let mb' = XName seed1 "native"
                          seed2 = L.advanceIdentity seed1 1
                          origins2 = recordOrigin seed1 (nameId scrutName) origins1
                          altEnv = IM.insert (nameId scrutName) (CVar mb') env
                       in seq
                            seed2
                            ( seq
                                origins2
                                ( case copyAlts altEnv seed2 origins2 [] branches of
                                    (alternatives, seed3, origins3) ->
                                      (CCase subject (Just mb') rep alternatives, seed3, origins3)
                                )
                            )
        _ -> (expression, seed, origins)

composeOrigins :: IntMap Int -> IntMap Int -> IntMap Int
composeOrigins (IntMap outerTree) innerMap =
  let walk acc node =
        seq
          acc
          ( case node of
              IntMapNil -> acc
              IntMapTip finalId midId ->
                let origId = IM.findWithDefault midId midId innerMap
                    next = IM.insert finalId origId acc
                 in seq next next
              IntMapBin _ _ left right ->
                let acc1 = walk acc left in seq acc1 (walk acc1 right)
          )
   in walk IM.empty outerTree

-- Declaration-level tail-wrapper inline budget and monotonic blocked binder IDs.
-- A zero budget disables tail-wrapper inlining while still enforcing blockedIds.
-- Carry the current declaration round's existing constructor facts. A wrapper
-- capturing such a binding would block ordinary projection at all other uses.
data TailState = TailState !Int !IntSet !(IntMap ConstructorFact)

emptyTailState :: TailState
emptyTailState = TailState 0 IS.empty IM.empty

tailBudget :: TailState -> Int
tailBudget (TailState budget _ _) = budget

tailBlocked :: TailState -> IntSet
tailBlocked (TailState _ blocked _) = blocked

withTailBlocked :: IntSet -> TailState -> TailState
withTailBlocked blocked (TailState budget _ facts) = seq blocked (TailState budget blocked facts)

withTailBudget :: Int -> TailState -> TailState
withTailBudget budget (TailState _ blocked facts) = TailState budget blocked facts

-- True if any free variable or bound identity inside expr is in blocked.
mentionsBlockedCore :: IntSet -> CoreExpr -> Bool
mentionsBlockedCore blocked expression =
  if IS.null blocked
    then False
    else
      let hasName n = IS.member (nameId n) blocked
          hasOpt opt = case opt of Nothing -> False; Just n -> hasName n
          hasPat pat = L.any hasName (X.patternNames pat)
          go expr = case expr of
            CVar n -> hasName n
            CLam n _ body -> hasName n || go body
            CApp fn arg -> go fn || go arg
            CLet n _ rhs body -> hasName n || go rhs || go body
            CLetRec defs body ->
              L.any (\(n, _, rhs) -> hasName n || go rhs) defs || go body
            CJoin _ j ps rhs body ->
              hasName j || L.any (\(_, p) -> hasName p) ps || go rhs || go body
            CJoinRec _ defs body ->
              L.any (\(j, ps, rhs) -> hasName j || L.any (\(_, p) -> hasName p) ps || go rhs) defs || go body
            CJump j args -> hasName j || L.any go args
            CCase scrut mb _ alts ->
              go scrut || hasOpt mb || L.any (\(CoreAlt pat arm) -> hasPat pat || go arm) alts
            _ -> False
       in go expression

-- Clone identical to copyIntAt, propagating membership in `blocked` across
-- every alpha-renamed binder (CLam, CLet, CLetRec, CJoin, CJoinRec, CCase,
-- and pattern binders). When `blocked` is empty, delegates directly to copyIntAt.
copyIntBlockedAt :: IntSet -> IntMap CoreExpr -> CoreExpr -> Int -> (CoreExpr, Int, IntSet)
copyIntBlockedAt blocked0 env expression seed0 =
  if IS.null blocked0
    then case copyIntAt env expression seed0 of
      (res, end) -> (res, end, blocked0)
    else
      let recordBlocked s oldId blk =
            if IS.member oldId blk
              then let next = IS.insert s blk in seq next next
              else blk
          goList curEnv s blk rev items =
            case items of
              [] -> (L.reverse rev, s, blk)
              item : rest ->
                case go curEnv s blk item of
                  (copied, s1, blk1) -> goList curEnv s1 blk1 (copied : rev) rest
          allocJoinParams baseEnv s blk rev ps =
            case ps of
              [] -> (L.reverse rev, baseEnv, s, blk)
              (rep, old) : rest ->
                let renamed = XName s "native"
                    s1 = L.advanceIdentity s 1
                    blk1 = recordBlocked s (nameId old) blk
                    nextEnv = IM.insert (nameId old) (CVar renamed) baseEnv
                 in seq s1 (seq blk1 (allocJoinParams nextEnv s1 blk1 ((rep, renamed) : rev) rest))
          go curEnv s blk expr =
            seq
              s
              ( seq
                  blk
                  ( case expr of
                      CVar n -> case IM.lookup (nameId n) curEnv of
                        Nothing -> (expr, s, blk)
                        Just replacement -> (replacement, s, blk)
                      CLam n rep b ->
                        let renamed = XName s "native"
                            s1 = L.advanceIdentity s 1
                            blk1 = recordBlocked s (nameId n) blk
                         in seq
                              s1
                              ( seq
                                  blk1
                                  ( case go (IM.insert (nameId n) (CVar renamed) curEnv) s1 blk1 b of
                                      (body, s2, blk2) -> (CLam renamed rep body, s2, blk2)
                                  )
                              )
                      CApp f a ->
                        case go curEnv s blk f of
                          (fn, s1, blk1) ->
                            case go curEnv s1 blk1 a of
                              (arg, s2, blk2) -> (CApp fn arg, s2, blk2)
                      CLet n rep a b ->
                        let renamed = XName s "native"
                            s1 = L.advanceIdentity s 1
                            blk1 = recordBlocked s (nameId n) blk
                         in seq
                              s1
                              ( seq
                                  blk1
                                  ( case go curEnv s1 blk1 a of
                                      (value, s2, blk2) ->
                                        case go (IM.insert (nameId n) (CVar renamed) curEnv) s2 blk2 b of
                                          (body, s3, blk3) -> (CLet renamed rep value body, s3, blk3)
                                  )
                              )
                      CLetRec ds b ->
                        let allocRec e sc bk rev xs =
                              case xs of
                                [] -> (L.reverse rev, e, sc, bk)
                                (old, rep, rhs) : rest ->
                                  let renamed = XName sc "native"
                                      sc1 = L.advanceIdentity sc 1
                                      bk1 = recordBlocked sc (nameId old) bk
                                      nextEnv = IM.insert (nameId old) (CVar renamed) e
                                   in seq sc1 (seq bk1 (allocRec nextEnv sc1 bk1 ((renamed, rep, rhs) : rev) rest))
                            copyDefs local sc bk rev xs =
                              case xs of
                                [] -> (L.reverse rev, sc, bk)
                                (renamed, rep, rhs) : rest ->
                                  case go local sc bk rhs of
                                    (rhs', sc1, bk1) -> copyDefs local sc1 bk1 ((renamed, rep, rhs') : rev) rest
                         in case allocRec curEnv s blk [] ds of
                              (allocated, local, s1, blk1) ->
                                case copyDefs local s1 blk1 [] allocated of
                                  (bindings, s2, blk2) ->
                                    case go local s2 blk2 b of
                                      (body, s3, blk3) -> (CLetRec bindings body, s3, blk3)
                      CJoin kind j ps rhs body ->
                        let j' = XName s "native"
                            s1 = L.advanceIdentity s 1
                            blk1 = recordBlocked s (nameId j) blk
                         in seq
                              s1
                              ( seq
                                  blk1
                                  ( case allocJoinParams curEnv s1 blk1 [] ps of
                                      (ps', rhsEnv, s2, blk2) ->
                                        case go rhsEnv s2 blk2 rhs of
                                          (rhs', s3, blk3) ->
                                            case go (IM.insert (nameId j) (CVar j') curEnv) s3 blk3 body of
                                              (body', s4, blk4) -> (CJoin kind j' ps' rhs' body', s4, blk4)
                                  )
                              )
                      CJoinRec kind ds body ->
                        let allocJoins e sc bk rev xs =
                              case xs of
                                [] -> (L.reverse rev, e, sc, bk)
                                (old, ps, rhs) : rest ->
                                  let renamed = XName sc "native"
                                      sc1 = L.advanceIdentity sc 1
                                      bk1 = recordBlocked sc (nameId old) bk
                                      nextEnv = IM.insert (nameId old) (CVar renamed) e
                                   in seq sc1 (seq bk1 (allocJoins nextEnv sc1 bk1 ((renamed, ps, rhs) : rev) rest))
                            copyJDefs jEnv sc bk rev xs =
                              case xs of
                                [] -> (L.reverse rev, sc, bk)
                                (j', ps, rhs) : rest ->
                                  case allocJoinParams jEnv sc bk [] ps of
                                    (ps', rhsEnv, sc1, bk1) ->
                                      case go rhsEnv sc1 bk1 rhs of
                                        (rhs', sc2, bk2) -> copyJDefs jEnv sc2 bk2 ((j', ps', rhs') : rev) rest
                         in case allocJoins curEnv s blk [] ds of
                              (allocated, joinEnv, s1, blk1) ->
                                case copyJDefs joinEnv s1 blk1 [] allocated of
                                  (defs', s2, blk2) ->
                                    case go joinEnv s2 blk2 body of
                                      (body', s3, blk3) -> (CJoinRec kind defs' body', s3, blk3)
                      CJump j args ->
                        let j' = case IM.lookup (nameId j) curEnv of
                              Just (CVar renamed) -> renamed
                              _ -> j
                         in case goList curEnv s blk [] args of
                              (args', s1, blk1) -> (CJump j' args', s1, blk1)
                      CCase a mb rep branches ->
                        let allocPatNames ren e sc bk xs =
                              case xs of
                                [] -> (ren, e, sc, bk)
                                old : rest ->
                                  let renamed = XName sc "native"
                                      sc1 = L.advanceIdentity sc 1
                                      bk1 = recordBlocked sc (nameId old) bk
                                      nextRen = IM.insert (nameId old) renamed ren
                                      nextEnv = IM.insert (nameId old) (CVar renamed) e
                                   in seq sc1 (seq bk1 (allocPatNames nextRen nextEnv sc1 bk1 rest))
                            copyAlts baseEnv sc bk rev alts =
                              case alts of
                                [] -> (L.reverse rev, sc, bk)
                                CoreAlt pat body : rest ->
                                  case allocPatNames IM.empty baseEnv sc bk (X.patternNames pat) of
                                    (ren, local, sc1, bk1) ->
                                      let patNext = case pat of
                                            XDefaultPattern opt -> XDefaultPattern (renameMaybeInt ren opt)
                                            XConstructorPattern c fields ->
                                              XConstructorPattern c (L.map (renameMaybeInt ren) fields)
                                       in case go local sc1 bk1 body of
                                            (body', sc2, bk2) -> copyAlts baseEnv sc2 bk2 (CoreAlt patNext body' : rev) rest
                         in case go curEnv s blk a of
                              (subject, s1, blk1) ->
                                case mb of
                                  Nothing ->
                                    case copyAlts curEnv s1 blk1 [] branches of
                                      (alternatives, s2, blk2) -> (CCase subject Nothing rep alternatives, s2, blk2)
                                  Just scrutName ->
                                    let mb' = XName s1 "native"
                                        s2 = L.advanceIdentity s1 1
                                        blk2 = recordBlocked s1 (nameId scrutName) blk1
                                        altEnv = IM.insert (nameId scrutName) (CVar mb') curEnv
                                     in seq
                                          s2
                                          ( seq
                                              blk2
                                              ( case copyAlts altEnv s2 blk2 [] branches of
                                                  (alternatives, s3, blk3) -> (CCase subject (Just mb') rep alternatives, s3, blk3)
                                              )
                                          )
                      _ -> (expr, s, blk)
                  )
              )
       in go env seed0 blocked0 expression

copyIntBlocked :: IntSet -> IntMap CoreExpr -> CoreExpr -> Fresh (CoreExpr, IntSet)
copyIntBlocked blocked env expression =
  Fresh (\seed -> case copyIntBlockedAt blocked env expression seed of (res, end, blk) -> ((res, blk), end))

copyIntBlockedMany :: IntSet -> CoreExpr -> Int -> Fresh ([UseTree], IntSet)
copyIntBlockedMany = copyIntBlockedManyIn False

copyIntBlockedManyIn packed blocked term count =
  if IS.null blocked
    then do
      copies <- traverseFresh (\_ -> copyInt IM.empty term) (L.range 1 count)
      freshPure (L.map (indexUsesIn packed) copies, blocked)
    else
      let go remCount blk revAcc =
            seq
              remCount
              ( seq
                  blk
                  ( if remCount <= 0
                      then freshPure (L.reverse revAcc, blk)
                      else do
                        (copied, blk1) <- copyIntBlocked blk IM.empty term
                        let indexed = indexUsesIn packed copied
                         in seq indexed (go (remCount - 1) blk1 (indexed : revAcc))
                  )
              )
       in go count blocked []

renameMaybeInt :: IntMap XName -> Maybe XName -> Maybe XName
renameMaybeInt renaming optional =
  case optional of
    Nothing -> Nothing
    Just name -> Just (IM.findWithDefault name (nameId name) renaming)

copyRecursive ::
  Map XName CoreExpr ->
  (XName, (XName, RuntimeRep, CoreExpr)) ->
  Fresh (XName, RuntimeRep, CoreExpr)
copyRecursive env entry = copyRecursiveInt (nameMapToIntMap env) entry

copyAlternative :: Map XName CoreExpr -> CoreAlt -> Fresh CoreAlt
copyAlternative env alternative = copyAlternativeInt (nameMapToIntMap env) alternative

renameMaybe :: Map XName XName -> Maybe XName -> Maybe XName
renameMaybe renaming optional = renameMaybeInt (nameMapToIntMap renaming) optional

-- Keep one action per node. Pass the supply directly through sibling
-- expressions in the same source order as the traversal of lists.
children :: (CoreExpr -> Fresh CoreExpr) -> CoreExpr -> Fresh CoreExpr
children f expression = Fresh (childrenAt f expression)

childrenAt :: (CoreExpr -> Fresh CoreExpr) -> CoreExpr -> Int -> (CoreExpr, Int)
childrenAt f expression seed =
  let binding (n, rep, a) = do
        value <- f a
        freshPure (n, rep, value)
      branch (CoreAlt p b) = do
        value <- f b
        freshPure (CoreAlt p value)
   in case expression of
        CLam n rep b -> case runFresh (f b) seed of
          (body, end) -> (CLam n rep body, end)
        CApp a b -> case runFresh (f a) seed of
          (fn, next) -> case runFresh (f b) next of
            (arg, end) -> (CApp fn arg, end)
        CLet n rep a b -> case runFresh (f a) seed of
          (value, next) -> case runFresh (f b) next of
            (body, end) -> (CLet n rep value body, end)
        CLetRec ds b -> case traverseFreshAt binding ds seed of
          (definitions, next) -> case runFresh (f b) next of
            (body, end) -> (CLetRec definitions body, end)
        CJoin kind j ps rhs body -> case runFresh (f rhs) seed of
          (r, next) -> case runFresh (f body) next of
            (b, end) -> (CJoin kind j ps r b, end)
        CJoinRec kind ds body -> case traverseFreshAt binding ds seed of
          (definitions, next) -> case runFresh (f body) next of
            (b, end) -> (CJoinRec kind definitions b, end)
        CJump j args -> case traverseFreshAt f args seed of
          (as, end) -> (CJump j as, end)
        CCase a mb rep branches -> case runFresh (f a) seed of
          (subject, next) -> case traverseFreshAt branch branches next of
            (alts, end) -> (CCase subject mb rep alts, end)
        _ -> (expression, seed)

identities :: CoreExpr -> Fresh CoreExpr
identities = identitiesWith reduceIdentity

staticStringLiteral :: CoreExpr -> Maybe String
staticStringLiteral expr = case expr of
  CString s -> Just s
  CApp (CPrim PTextFromChars) (CApp (CPrim PTextToChars) (CString s)) -> Just s
  _ -> Nothing

staticStringList :: CoreExpr -> Maybe [String]
staticStringList =
  let go acc expr = case expr of
        CCon "[]" -> Just (L.reverse acc)
        CApp (CApp (CCon ":") hd) rest -> case staticStringLiteral hd of
          Just s -> let next = s : acc in seq next (go next rest)
          Nothing -> Nothing
        _ -> Nothing
   in go []

isStaticWhnfExpr :: CoreExpr -> Bool
isStaticWhnfExpr expr = case expr of
  CInt _ -> True
  CDouble _ -> True
  CBool _ -> True
  CString _ -> True
  CCon _ -> True
  CLam _ _ _ -> True
  _ -> False

foldStaticStringExpr :: CoreExpr -> Maybe CoreExpr
foldStaticStringExpr expr = case expr of
  CApp (CPrim PTextFromChars) (CApp (CPrim PTextToChars) (CString s)) -> Just (CString s)
  CApp (CPrim PConcatStringList) listExpr -> fmap (\chunks -> CString (concatStringList chunks)) (staticStringList listExpr)
  _ -> Nothing

identitiesWith :: (CoreExpr -> Fresh CoreExpr) -> CoreExpr -> Fresh CoreExpr
identitiesWith reduce expression =
  case foldStaticStringExpr expression of
    Just folded -> freshPure folded
    Nothing -> do
      normalized <- children (identitiesWith reduce) expression
      reduce normalized

reduceIdentity :: CoreExpr -> Fresh CoreExpr
reduceIdentity normalized = case normalized of
  CApp (CLam n _ (CVar other)) argument ->
    if eqName n other then freshPure argument else freshPure normalized
  CLet n _ (CVar a) b -> copyInt (IM.singleton (nameId n) (CVar a)) b
  _ -> case foldStaticStringExpr normalized of
    Just folded -> freshPure folded
    Nothing -> case matchSeq normalized of
      Just (first, second) -> if isStaticWhnfExpr first then freshPure second else freshPure normalized
      Nothing -> freshPure normalized

-- The checked identity pass can contract a let that returns its RHS.
-- Pending inlining still uses the ordinary rewrite when admission fails.
reduceCheckedIdentity :: CoreExpr -> Fresh CoreExpr
reduceCheckedIdentity normalized = case normalized of
  CLet name _ rhs (CVar returned) ->
    freshPure (if eqName name returned then rhs else CVar returned)
  _ -> case foldStaticStringExpr normalized of
    Just folded -> freshPure folded
    Nothing -> reduceIdentity normalized

-- Recognize helpers on the freshened declaration spine. These identities
-- remain distinct underneath nested lambdas, patterns and recursive groups.
data FoldBranch = ReturnField Int | CombineFields Primitive Int Int

data UnaryConstructorUse
  = BuildsField String
  | SelectsField String
  | FoldsConstructors (Map String (Int, FoldBranch))
  | ComposesFunctions
  | TranslatesBy Int
  | ProjectsArgument Int Int

unaryConstructorUse :: CoreExpr -> Maybe UnaryConstructorUse
unaryConstructorUse term = case term of
  CLam name _ (CApp (CCon constructor) (CVar field)) ->
    if eqName name field then Just (BuildsField constructor) else Nothing
  CLam
    name
    _
    ( CCase
        (CVar subject)
        _
        _
        [CoreAlt (XConstructorPattern constructor [Just field]) (CVar result)]
      ) ->
      if eqName name subject && eqName field result then Just (SelectsField constructor) else Nothing
  _ -> Nothing

-- The checked argument can pass through erased identities and local
-- aliases on its way to a case. A recursive name must remain in scope
-- for every recursive call in the branch table.
constructorFold :: XName -> CoreExpr -> Maybe (Map String (Int, FoldBranch))
constructorFold self value = case skipIdentity value of
  CLam parameter _ rhs ->
    let inspect names expression = case skipIdentity expression of
          CLet alias _ from rest ->
            if L.not (eqName alias self) && argumentAlias names from
              then inspect (S.insert compareName alias names) rest
              else Nothing
          CCase subject mb _ branches ->
            let mbShadows = case mb of Just s -> eqName s self; Nothing -> False
             in if L.not mbShadows && argumentAlias names subject && L.not (L.null branches)
                  then L.foldM (foldAlternative self) M.empty branches
                  else Nothing
          _ -> Nothing
     in if eqName self parameter then Nothing else inspect (S.singleton parameter) rhs
  _ -> Nothing

foldAlternative ::
  XName ->
  Map String (Int, FoldBranch) ->
  CoreAlt ->
  Maybe (Map String (Int, FoldBranch))
foldAlternative self known (CoreAlt pattern body) = case pattern of
  XConstructorPattern tag fields ->
    let named = X.patternNames pattern
        field name =
          fmap
            L.fst
            ( L.find
                ( \(_, item) -> case item of
                    Just binder -> eqName binder name
                    Nothing -> False
                )
                (L.mapIndexed (\i item -> (i, item)) fields)
            )
        child expr = case expr of
          CApp (CVar f) (CVar arg) -> if eqName self f then field arg else Nothing
          _ -> Nothing
        combineRule primitive left right = do
          a <- child left
          b <- child right
          if a == b then Nothing else Just (CombineFields primitive a b)
     in if M.member compareString tag known
          || L.any (eqName self) named
          || S.size (S.fromList compareName named)
          /= L.length named
          then Nothing
          else do
            rule <- case body of
              CVar name -> fmap ReturnField (field name)
              CApp (CApp (CPrim primitive) left) right -> combineRule primitive left right
              _ -> case IR.isSeqCore body of
                Just (left, right) -> combineRule PSeq left right
                Nothing -> Nothing
            Just (M.insert compareString tag (L.length fields, rule) known)
  _ -> Nothing

data ConstructorValue = ConstructorTerm CoreExpr | ConstructorSum XName Int Int

constructorTerm value = case value of
  ConstructorTerm term -> term
  ConstructorSum name scale offset -> affineIntTerm name scale offset

constructorSummand value = case value of
  ConstructorTerm term -> intSummand term
  -- Inspecting a previously rendered summand forces its translation first,
  -- then its choice of a variable or a multiplication.
  ConstructorSum name scale offset -> seq offset (seq scale (Just (name, scale, offset)))

-- Each selected child is folded once. Keep an affine result in its checked
-- Int representation until a different operation or the consumer needs a term.
oneConstructorField :: forall a. a -> Int -> Maybe a
oneConstructorField value i = if i == 0 then Just value else Nothing

twoConstructorFields :: forall a. a -> a -> Int -> Maybe a
twoConstructorFields left right i =
  if i == 0
    then Just left
    else if i == 1 then Just right else Nothing

erasedConstructorFields apply current = case current of
  CCon tag -> apply tag 0 (\i -> L.at i [])
  CApp fn right -> case fn of
    CCon tag -> apply tag 1 (oneConstructorField right)
    CApp head left -> case head of
      CCon tag -> apply tag 2 (twoConstructorFields left right)
      CApp _ _ -> case collectApplications [left, right] head of
        (CCon tag, fields) -> apply tag (L.length fields) (\i -> L.at i fields)
        _ -> Nothing
      _ -> Nothing
    _ -> Nothing
  _ -> Nothing

-- Type abstractions, instantiations and datatype scopes have no erased
-- application node. Walk through them without evaluating their metadata.
skipTypeWrappers term = case term of
  XTypeAbs _ _ body -> skipTypeWrappers body
  XTypeApp body _ -> skipTypeWrappers body
  XWithData _ body -> skipTypeWrappers body
  _ -> term

typedConstructorFields apply input =
  let -- Only wider applications need a list for indexed access to their fields.
      collect args current = case skipTypeWrappers current of
        XApp fn arg -> collect (arg : args) fn
        XConstructor tag _ -> apply tag (L.length args) (\i -> L.at i args)
        _ -> Nothing
   in case skipTypeWrappers input of
        XConstructor tag _ -> apply tag 0 (\i -> L.at i [])
        XApp fn right -> case skipTypeWrappers fn of
          XConstructor tag _ -> apply tag 1 (oneConstructorField right)
          XApp head left -> case skipTypeWrappers head of
            XConstructor tag _ -> apply tag 2 (twoConstructorFields left right)
            XApp rest prior -> collect [prior, left, right] rest
            _ -> Nothing
          _ -> Nothing
        _ -> Nothing

foldKnownConstructor = foldConstructorUsing L.id erasedConstructorFields

foldTypedConstructor = foldConstructorUsing X.erase typedConstructorFields

foldConstructorUsing erase fields rules tree =
  let visit current = fields apply current
      apply tag count field = case M.lookup compareString tag rules of
        Just (arity, rule) ->
          if arity /= count
            then Nothing
            else case rule of
              ReturnField index -> fmap (\x -> ConstructorTerm (erase x)) (field index)
              CombineFields primitive first second -> do
                left <- field first >>= visit
                right <- field second >>= visit
                let appliedTerm =
                      case primitive of
                        PSeq -> IR.mkSeqCore RepPtr (constructorTerm left) (constructorTerm right)
                        _ -> CApp (CApp (CPrim primitive) (constructorTerm left)) (constructorTerm right)
                    applied = ConstructorTerm appliedTerm
                Just
                  ( case primitive of
                      PAddInt ->
                        L.fromMaybe
                          applied
                          ( addIntSummands
                              ConstructorSum
                              (constructorSummand left)
                              (constructorSummand right)
                          )
                      _ -> applied
                  )
        Nothing -> Nothing
   in fmap constructorTerm (visit tree)

-- The identity pass has already resolved erased coercions and local aliases
-- in the RHS. Record composition only for the exact three-binder body.
checkedFunctionUseInt :: IntMap UnaryConstructorUse -> CoreExpr -> Maybe UnaryConstructorUse
checkedFunctionUseInt known rhs = case rhs of
  CVar name -> IM.lookup (nameId name) known
  CLam outer _ (CLam inner _ (CLam input _ (CApp (CVar f) (CApp (CVar g) (CVar x))))) ->
    if eqName outer f
      && eqName inner g
      && eqName input x
      && L.not (eqName outer inner || eqName outer input || eqName inner input)
      then Just ComposesFunctions
      else Nothing
  CLam name _ (CVar result) -> if eqName name result then Just (TranslatesBy 0) else Nothing
  CLam _ _ _ -> case iterationStep rhs of
    Just (IntegerTranslation amount) -> Just (TranslatesBy amount)
    _ -> unaryConstructorUse rhs
  _ -> Nothing

checkedFunctionUse known rhs = checkedFunctionUseInt (nameMapToIntMap known) rhs

-- Only a saturated composition becomes f (g x). Each callback and the
-- argument stay in the same demand position, even for a partial callback.
-- Consecutive integer translations add in the language's wrapping Int ring.
applyComposedInt :: IntMap UnaryConstructorUse -> CoreExpr -> CoreExpr -> CoreExpr
applyComposedInt known function argument = case function of
  CApp (CApp (CVar name) outer) inner -> case IM.lookup (nameId name) known of
    Just ComposesFunctions -> applyComposedInt known outer (applyComposedInt known inner argument)
    _ -> CApp function argument
  CVar name -> case IM.lookup (nameId name) known of
    Just (TranslatesBy amount) -> case argument of
      CApp (CApp (CPrim PAddInt) base) (CInt offset) -> translated (amount + offset) base
      _ -> translated amount argument
    _ -> CApp function argument
  _ -> CApp function argument

applyComposed known function argument = applyComposedInt (nameMapToIntMap known) function argument

checkedIdentitiesInt :: IntMap UnaryConstructorUse -> CoreExpr -> Fresh CoreExpr
checkedIdentitiesInt known expression = case expression of
  CLet name rep value body -> do
    rhs <- constructorIdentitiesInt known value
    let following = case checkedFunctionUseInt known rhs of
          Just role -> IM.insert (nameId name) role known
          Nothing -> known
    result <- checkedIdentitiesInt following body
    reduceCheckedIdentity (CLet name rep rhs result)
  CLetRec [(name, rep, value)] body -> do
    rhs <- constructorIdentitiesInt known value
    result <- case constructorFold name rhs of
      Just rules -> checkedIdentitiesInt (IM.insert (nameId name) (FoldsConstructors rules) known) body
      Nothing -> constructorIdentitiesInt known body
    freshPure (CLetRec [(name, rep, rhs)] result)
  _ -> constructorIdentitiesInt known expression

checkedIdentities known expression = checkedIdentitiesInt (nameMapToIntMap known) expression

-- Single-pass O(N) identity and constructor-identity pass over a uniquely named
-- CoreExpr (as produced by copyInt / copyIntTracked). Because every binder is
-- globally unique, top-down alias substitution (CLet n _ (CVar a) b) cannot
-- capture any binder and eliminates O(K*N) repeated copyInt traversals on long
-- declaration spines while preserving tracked binder origins.
checkedIdentitiesUnique :: CoreExpr -> CoreExpr
checkedIdentitiesUnique root =
  let resolve env n = case IM.lookup (nameId n) env of
        Just target -> target
        Nothing -> CVar n
      reduceNode term = case term of
        CApp (CLam n _ (CVar other)) argument ->
          if eqName n other then argument else term
        CLet name _ rhs (CVar returned) ->
          if eqName name returned then rhs else CVar returned
        _ -> case foldStaticStringExpr term of
          Just folded -> folded
          Nothing -> case matchSeq term of
            Just (first, second) -> if isStaticWhnfExpr first then second else term
            Nothing -> term
      reduceWithKnown known term =
        if IM.null known
          then reduceNode term
          else case term of
            CApp (CVar function) argument -> case IM.lookup (nameId function) known of
              Just (FoldsConstructors rules) -> L.fromMaybe term (foldKnownConstructor rules argument)
              Just (SelectsField wanted) -> case argument of
                CApp (CVar build) field -> case IM.lookup (nameId build) known of
                  Just (BuildsField actual) -> if eqString wanted actual then field else term
                  _ -> term
                _ -> term
              _ -> term
            CApp (CApp (CPrim PAddInt) left) right ->
              L.fromMaybe term (combineIntSummands left right)
            CApp function@(CApp (CApp (CVar _) _) _) argument -> applyComposedInt known function argument
            _ -> reduceNode term
      rebuildSpine revFrames body =
        L.foldlStrict
          ( \acc frame -> case frame of
              BuiltTermLet name rep rhs -> case acc of
                CVar returned -> if eqName name returned then rhs else CVar returned
                _ -> CLet name rep rhs acc
              BuiltTermRec defs -> CLetRec defs acc
          )
          body
          revFrames
      peelLams revP cur =
        seq
          revP
          ( case cur of
              CLam p r body -> peelLams ((p, r) : revP) body
              _ -> (revP, cur)
          )
      rewrapLams revP body =
        L.foldlStrict (\acc (p, r) -> CLam p r acc) body revP
      visitExpr env known expr =
        case foldStaticStringExpr expr of
          Just folded -> folded
          Nothing -> case expr of
            CVar n -> resolve env n
            CLam n rep b ->
              case peelLams [(n, rep)] b of
                (revP, inner) -> rewrapLams revP (visitExpr env known inner)
            CLet _ _ _ _ -> visitSpine False env known [] expr
            CLetRec _ _ -> visitSpine False env known [] expr
            CApp fn arg ->
              let fn' = visitExpr env known fn
                  arg' = visitExpr env known arg
               in if L.not (IM.null known)
                    then case fn' of
                      CApp (CApp (CVar _) _) _ -> case translationChainInt known fn' of
                        Just summary ->
                          let res = case summary of
                                Just amount -> translated amount arg'
                                Nothing -> applyComposedInt known fn' arg'
                           in case arg' of
                                CVar _ -> res
                                CInt _ -> res
                                _ -> reduceWithKnown known (CApp fn' arg')
                        Nothing -> reduceWithKnown known (CApp fn' arg')
                      _ -> reduceWithKnown known (CApp fn' arg')
                    else reduceNode (CApp fn' arg')
            CJoin kind j ps rhs b ->
              let rhs' = visitExpr env known rhs
                  b' = visitExpr env known b
               in CJoin kind j ps rhs' b'
            CJoinRec kind ds b ->
              let ds' = L.map (\(j, ps, r) -> (j, ps, visitExpr env known r)) ds
                  b' = visitExpr env known b
               in CJoinRec kind ds' b'
            CJump j args -> CJump j (L.map (visitExpr env known) args)
            CCase subj mb rep alts ->
              let subj' = visitExpr env known subj
                  alts' = L.map (\(CoreAlt p b) -> CoreAlt p (visitExpr env known b)) alts
               in reduceNode (CCase subj' mb rep alts')
            _ -> expr
      visitSpine trackKnown env known revFrames expr =
        seq
          env
          ( seq
              known
              ( case expr of
                  CLet name rep value body ->
                    let rhs = visitExpr env known value
                     in case rhs of
                          CVar _ ->
                            let env1 = IM.insert (nameId name) rhs env
                             in seq env1 (visitSpine trackKnown env1 known revFrames body)
                          _ ->
                            let known1 =
                                  if trackKnown
                                    then case checkedFunctionUseInt known rhs of
                                      Just role -> IM.insert (nameId name) role known
                                      Nothing -> known
                                    else known
                             in seq known1 (visitSpine trackKnown env known1 (BuiltTermLet name rep rhs : revFrames) body)
                  CLetRec ds body ->
                    case ds of
                      [(name, rep, value)] ->
                        let rhs = visitExpr env known value
                         in if trackKnown
                              then case constructorFold name rhs of
                                Just rules ->
                                  let known1 = IM.insert (nameId name) (FoldsConstructors rules) known
                                   in seq known1 (visitSpine True env known1 (BuiltTermRec [(name, rep, rhs)] : revFrames) body)
                                Nothing -> visitSpine False env known (BuiltTermRec [(name, rep, rhs)] : revFrames) body
                              else visitSpine False env known (BuiltTermRec [(name, rep, rhs)] : revFrames) body
                      _ ->
                        let ds' = L.map (\(n, r, v) -> (n, r, visitExpr env known v)) ds
                         in visitSpine False env known (BuiltTermRec ds' : revFrames) body
                  _ -> rebuildSpine revFrames (visitExpr env known expr)
              )
          )
      visitTop expr = case expr of
        CLet _ _ _ _ -> visitSpine True IM.empty IM.empty [] expr
        CLetRec _ _ -> visitSpine True IM.empty IM.empty [] expr
        CLam _ _ _ ->
          if longDeclarationFunction expr
            then case peelLams [] expr of
              (revP, body) -> rewrapLams revP (visitTop body)
            else visitExpr IM.empty IM.empty expr
        CApp fn arg ->
          if longDeclarationFunction arg
            then reduceNode (CApp (visitExpr IM.empty IM.empty fn) (visitTop arg))
            else visitExpr IM.empty IM.empty expr
        _ -> visitExpr IM.empty IM.empty expr
   in visitTop root

-- Copies made while eliminating aliases on a declaration spine overlap.
-- Reserve each copy's original fresh interval. A surrounding copy replaces
-- its local names, so only the lexically composed substitution survives.
data AliasSpine = AliasSpine Int AliasNode

data AliasNode
  = AliasTerm CoreExpr
  | AliasLet XName RuntimeRep CoreExpr AliasSpine
  | AliasRec [(XName, RuntimeRep, CoreExpr)] AliasSpine
  | AliasCopy Int XName XName AliasSpine

spineWidth :: AliasSpine -> Int
spineWidth (AliasSpine width _) = width

termBinders :: CoreExpr -> Int
termBinders expr = case expr of
  CLam _ _ b -> 1 + termBinders b
  CApp f a -> termBinders f + termBinders a
  CLet _ _ a b -> 1 + termBinders a + termBinders b
  CLetRec ds b -> L.foldlStrict (\total (_, _, rhs) -> total + 1 + termBinders rhs) (termBinders b) ds
  CJoin _ _ ps rhs body -> 1 + L.length ps + termBinders rhs + termBinders body
  CJoinRec _ ds body -> L.foldlStrict (\total (_, ps, rhs) -> total + 1 + L.length ps + termBinders rhs) (termBinders body) ds
  CJump _ args -> L.foldlStrict (\total a -> total + termBinders a) 0 args
  CCase a mb _ bs ->
    let mbCount = case mb of Nothing -> 0; Just _ -> 1
     in L.foldlStrict
          ( \total (CoreAlt pat rhs) ->
              total + L.length (X.patternNames pat) + termBinders rhs
          )
          (mbCount + termBinders a)
          bs
  _ -> 0

aliasTerm :: CoreExpr -> AliasSpine
aliasTerm expr = AliasSpine (termBinders expr) (AliasTerm expr)

planConstructorSpineInt :: IntMap UnaryConstructorUse -> CoreExpr -> Fresh AliasSpine
planConstructorSpineInt known expression = planIdentitySpine (constructorApplicationsInt known) expression

-- Both checked identity passes remove aliases in the same order. Keep
-- their child rewrites distinct: even with no known roles the constructor
-- pass can reassociate integer sums, unlike the plain identity pass.
planIdentitySpine :: (CoreExpr -> Fresh CoreExpr) -> CoreExpr -> Fresh AliasSpine
planIdentitySpine visit expression = case expression of
  CLet name rep value body -> do
    rhs <- visit value
    rest <- planIdentitySpine visit body
    case rest of
      AliasSpine _ (AliasTerm (CVar returned)) ->
        freshPure (aliasTerm (if eqName name returned then rhs else CVar returned))
      _ -> case rhs of
        CVar target ->
          let width = spineWidth rest
           in Fresh
                ( \seed ->
                    let next = L.advanceIdentity seed width
                     in seq next (AliasSpine width (AliasCopy seed name target rest), next)
                )
        _ -> freshPure (AliasSpine (1 + termBinders rhs + spineWidth rest) (AliasLet name rep rhs rest))
  CLetRec bindings body -> do
    values <-
      traverseFresh
        ( \(name, rep, value) -> do
            rhs <- visit value
            freshPure (name, rep, rhs)
        )
        bindings
    rest <- planIdentitySpine visit body
    let width = L.foldlStrict (\total (_, _, rhs) -> total + 1 + termBinders rhs) (spineWidth rest) values
    freshPure (AliasSpine width (AliasRec values rest))
  _ -> do result <- visit expression; freshPure (aliasTerm result)

planConstructorSpine :: Map XName UnaryConstructorUse -> CoreExpr -> Fresh AliasSpine
planConstructorSpine known expression = planConstructorSpineInt (nameMapToIntMap known) expression

copySpineInt :: IntMap CoreExpr -> AliasSpine -> Fresh CoreExpr
copySpineInt env (AliasSpine _ node) = case node of
  AliasTerm expr -> copyInt env expr
  AliasLet name rep value rest -> do
    next <- freshName
    rhs <- copyInt env value
    body <- copySpineInt (IM.insert (nameId name) (CVar next) env) rest
    freshPure (CLet next rep rhs body)
  AliasRec bindings rest -> do
    names <- traverseFresh (\_ -> freshName) bindings
    let local = L.foldlStrict (\acc ((old, _, _), n) -> IM.insert (nameId old) (CVar n) acc) env (L.zip bindings names)
    values <- traverseFresh (copyRecursiveInt local) (L.zip names bindings)
    body <- copySpineInt local rest
    freshPure (CLetRec values body)
  AliasCopy _ name target rest ->
    let value = IM.findWithDefault (CVar target) (nameId target) env
     in copySpineInt (IM.insert (nameId name) value env) rest

copySpine :: Map XName CoreExpr -> AliasSpine -> Fresh CoreExpr
copySpine env spine = copySpineInt (nameMapToIntMap env) spine

finishSpine :: AliasSpine -> CoreExpr
finishSpine (AliasSpine _ node) = case node of
  AliasTerm expr -> expr
  AliasLet name rep value rest -> CLet name rep value (finishSpine rest)
  AliasRec bindings rest -> CLetRec bindings (finishSpine rest)
  AliasCopy seed name target rest -> L.fst (runFresh (copySpineInt (IM.singleton (nameId name) (CVar target)) rest) seed)

longConstructorSpine :: Int -> CoreExpr -> Bool
longConstructorSpine count expr =
  if count == 0
    then True
    else case expr of
      CLet _ _ _ rest -> longConstructorSpine (count - 1) rest
      CLetRec _ rest -> longConstructorSpine (count - 1) rest
      _ -> False

ownedConstructorApplicationsInt :: IntMap UnaryConstructorUse -> CoreExpr -> Fresh CoreExpr
ownedConstructorApplicationsInt known expr = ownedIdentitySpine (constructorApplicationsInt known) expr

ownedIdentitySpine :: (CoreExpr -> Fresh CoreExpr) -> CoreExpr -> Fresh CoreExpr
ownedIdentitySpine visit expr =
  if longConstructorSpine 64 expr
    then
      Fresh
        ( \seed ->
            if seed > maxIdentity expr
              then case runFresh (planIdentitySpine visit expr) seed of
                (spine, after) -> (finishSpine spine, after)
              else runFresh (visit expr) seed
        )
    else visit expr

ownedConstructorApplications :: Map XName UnaryConstructorUse -> CoreExpr -> Fresh CoreExpr
ownedConstructorApplications known expr = ownedConstructorApplicationsInt (nameMapToIntMap known) expr

constructorIdentitiesInt :: IntMap UnaryConstructorUse -> CoreExpr -> Fresh CoreExpr
constructorIdentitiesInt known expression =
  if IM.null known
    then ownedIdentitySpine (identitiesWith reduceCheckedIdentity) expression
    else ownedConstructorApplicationsInt known expression

constructorIdentities known expression = constructorIdentitiesInt (nameMapToIntMap known) expression

-- Inspect only partial applications built from checked composition roles
-- and variables. Their ordinary child pass preserves the input syntax and
-- seed. Callback roles are needed only when the erased result is demanded.
translationChainInt :: IntMap UnaryConstructorUse -> CoreExpr -> Maybe (Maybe Int)
translationChainInt known function =
  let amount name = case IM.lookup (nameId name) known of
        Just (TranslatesBy n) -> Just n
        _ -> Nothing
      combine outer rest = case amount outer of
        Just first -> case rest of
          Just later -> Just (seq later (first + later))
          Nothing -> Nothing
        Nothing -> Nothing
      walk operator = case operator of
        CApp (CApp (CVar name) (CVar outer)) inner -> case IM.lookup (nameId name) known of
          Just ComposesFunctions -> case walk inner of
            Just rest -> Just (combine outer rest)
            Nothing -> Nothing
          _ -> Nothing
        CVar name -> Just (amount name)
        _ -> Nothing
   in walk function

translationChain :: Map XName UnaryConstructorUse -> CoreExpr -> Maybe (Maybe Int)
translationChain known function = translationChainInt (nameMapToIntMap known) function

constructorApplicationsInt :: IntMap UnaryConstructorUse -> CoreExpr -> Fresh CoreExpr
constructorApplicationsInt known expression =
  Fresh
    ( \seed ->
        let ordinary = runFresh (ordinaryConstructorApplicationsInt known expression) seed
         in case expression of
              CApp function@(CApp (CApp (CVar _) _) _) argument -> case translationChainInt known function of
                Just summary ->
                  let result = case summary of
                        Just amount -> translated amount argument
                        Nothing -> applyComposedInt known function argument
                   in case argument of
                        CVar _ -> (result, seed)
                        CInt _ -> (result, seed)
                        _ -> ordinary
                Nothing -> ordinary
              _ -> ordinary
    )

constructorApplications known expression = constructorApplicationsInt (nameMapToIntMap known) expression

ordinaryConstructorApplicationsInt :: IntMap UnaryConstructorUse -> CoreExpr -> Fresh CoreExpr
ordinaryConstructorApplicationsInt known expression =
  case foldStaticStringExpr expression of
    Just folded -> freshPure folded
    Nothing -> do
      term <- children (constructorApplicationsInt known) expression
      case term of
        CApp (CVar function) argument -> case IM.lookup (nameId function) known of
          Just (FoldsConstructors rules) -> freshPure (L.fromMaybe term (foldKnownConstructor rules argument))
          Just (SelectsField wanted) -> case argument of
            CApp (CVar build) field -> case IM.lookup (nameId build) known of
              Just (BuildsField actual) -> freshPure (if eqString wanted actual then field else term)
              _ -> freshPure term
            _ -> freshPure term
          _ -> freshPure term
        CApp (CApp (CPrim PAddInt) left) right ->
          freshPure (L.fromMaybe term (combineIntSummands left right))
        CApp function argument -> case function of
          CApp (CApp (CVar _) _) _ -> freshPure (applyComposedInt known function argument)
          _ -> reduceCheckedIdentity term
        _ -> reduceCheckedIdentity term

ordinaryConstructorApplications known expression =
  ordinaryConstructorApplicationsInt (nameMapToIntMap known) expression

fixedPoints :: CoreExpr -> Fresh CoreExpr
fixedPoints = fixedPointsWithFields IM.empty

-- The checked pipeline has freshened every binder before this pass. A
-- declaration whose entire RHS is a unary constructor applied to a primitive
-- can therefore be paired with its selector by identity, even in recursive
-- groups. Neither RHS captures a local name. Resolve these calls before the
-- inliner duplicates the selector lambda and its case at every use.
data ClosedField = PrimitiveSelector String | PrimitiveField String Primitive

closedFields :: CoreExpr -> IntMap ClosedField
closedFields expression =
  let record known (name, _, rhs) = case rhs of
        CApp (CCon c) (CPrim p) -> IM.insert (nameId name) (PrimitiveField c p) known
        _ -> case unaryConstructorUse rhs of
          Just (SelectsField c) -> IM.insert (nameId name) (PrimitiveSelector c) known
          _ -> known
      dropLams cur = case cur of
        CLam _ _ body -> dropLams body
        _ -> cur
      peelTop term = case term of
        CLam _ _ _ -> if longDeclarationFunction term then dropLams term else term
        CApp _ arg -> if longDeclarationFunction arg then peelTop arg else term
        _ -> term
      collect known term = case term of
        CLet name rep rhs body ->
          let next = record known (name, rep, rhs)
           in seq next (collect next body)
        CLetRec defs body ->
          let next = L.foldlStrict record known defs
           in seq next (collect next body)
        _ -> known
   in collect IM.empty (peelTop expression)

fixedPointsWithFields :: IntMap ClosedField -> CoreExpr -> Fresh CoreExpr
fixedPointsWithFields fields expression =
  case expression of
    CApp (CVar selector) (CVar value) ->
      case IM.lookup (nameId selector) fields of
        Just (PrimitiveSelector wanted) -> case IM.lookup (nameId value) fields of
          Just (PrimitiveField actual p) ->
            if eqString wanted actual then freshPure (CPrim p) else freshPure expression
          _ -> freshPure expression
        _ -> freshPure expression
    -- A method call can now expose a static literal. Fold it here so the
    -- constructor pass sees the same closed fields as a direct primitive call.
    CApp fn@(CApp (CVar _) (CVar _)) arg -> do
      function <- fixedPointsWithFields fields fn
      argument <- fixedPointsWithFields fields arg
      let call = CApp function argument
      freshPure (L.fromMaybe call (foldStaticStringExpr call))
    CLam f fRep (CLet g _ (CLam r _ (CCase (CVar r1) Nothing _ [CoreAlt (XConstructorPattern c [Just next]) (CApp (CVar f1) (CApp (CVar next1) (CVar r2)))])) (CApp (CVar g1) (CApp (CCon c1) (CVar g2)))) ->
      if ( eqName f f1
             && ( eqName r r1
                    && ( eqName r r2
                           && (eqName next next1 && (eqName g g1 && (eqName g g2 && eqString c c1)))
                       )
                )
         )
        then do
          loop <- freshName
          freshPure
            ( CLam
                f
                fRep
                (CLetRec [(loop, RepPtr, CApp (CVar f) (CVar loop))] (CVar loop))
            )
        else children (fixedPointsWithFields fields) expression
    _ -> children (fixedPointsWithFields fields) expression

atom :: CoreExpr -> Bool
atom expression =
  case expression of
    CVar _ -> True
    CPrim _ -> True
    CCon _ -> True
    CInt _ -> True
    CDouble _ -> True
    CBool _ -> True
    _ -> False

smallValue :: CoreExpr -> Bool
smallValue expression =
  if atom expression
    then True
    else case expression of
      CLam _ _ _ -> (remainingSize 24 expression >= 0)
      _ ->
        case applications expression of
          (CCon _, args) -> L.all atom args
          _ -> False

-- Arity evidence comes from independently checked constructor patterns. No
-- constructor spelling or runtime tag is special; absent/conflicting evidence
-- disables propagation, and partial applications are never treated as data.
subterms :: CoreExpr -> [CoreExpr]
subterms = IR.subterms

agreeArity :: Maybe Int -> Maybe Int -> Maybe Int
agreeArity a b =
  case a of
    Just n ->
      case b of
        Just m -> if (n == m) then Just n else Nothing
        Nothing -> Nothing
    Nothing -> Nothing

alternativeArity :: Map String (Maybe Int) -> CoreAlt -> Map String (Maybe Int)
alternativeArity known (CoreAlt pattern _) =
  case pattern of
    XConstructorPattern c names ->
      M.insertWith compareString agreeArity c (Just (L.length names)) known
    _ -> known

-- Spend the budget on non-tail descent only. Neither declaration chains
-- nor sibling counts consume stack. At the boundary finish that subtree
-- with the explicit cursor, then resume the caller's remaining siblings.
walkBudget :: Int
walkBudget = 128

scanDeclarations :: forall a. (a -> CoreExpr -> a) -> a -> CoreExpr -> a
scanDeclarations step = scanDirect walkBudget step

scanDirect :: forall a. Int -> (a -> CoreExpr -> a) -> a -> CoreExpr -> a
scanDirect fuel step = scanUnder fuel L.id step

-- Pass the region separately so scanning a RHS needs no per-binder
-- partial application. Inert leaves never ask for a projection key.
scanUnder :: forall a k. Int -> (k -> a -> CoreExpr -> a) -> k -> a -> CoreExpr -> a
scanUnder fuel step key acc term =
  seq
    acc
    ( if fuel == 0
        then scanPending (step key) acc term
        else case term of
          CLam _ _ body -> scanUnder fuel step key acc body
          CApp fn arg ->
            if atom fn
              then scanUnder fuel step key acc arg
              else scanUnder fuel step key (scanUnder (fuel - 1) step key acc fn) arg
          CLet _ _ rhs body -> scanUnder fuel step key (scanUnder (fuel - 1) step key (step key acc term) rhs) body
          CLetRec [] body -> scanUnder fuel step key acc body
          CLetRec ds body ->
            scanUnder fuel step key (L.foldlStrict (\a (_, _, rhs) -> scanUnder (fuel - 1) step key a rhs) (step key acc term) ds) body
          CJoin _ _ _ rhs body -> scanUnder fuel step key (scanUnder (fuel - 1) step key acc rhs) body
          CJoinRec _ ds body ->
            scanUnder fuel step key (L.foldlStrict (\a (_, _, rhs) -> scanUnder (fuel - 1) step key a rhs) acc ds) body
          CJump _ args -> L.foldlStrict (scanUnder (fuel - 1) step key) acc args
          CCase subject _ _ alts ->
            let base = scanUnder (fuel - 1) step key (step key acc term) subject
             in seq base (L.foldlStrict (\a (CoreAlt _ rhs) -> scanUnder (fuel - 1) step key a rhs) base alts)
          _ -> acc
    )

-- Keep sibling lists separate. In particular, consuming the last child
-- must not leave a suspended append to force on the way back up.
scanPending :: forall a. (a -> CoreExpr -> a) -> a -> CoreExpr -> a
scanPending step initial expression =
  let go acc segment rest =
        seq
          acc
          ( case segment of
              [] -> case rest of
                [] -> acc
                xs : stack -> go acc xs stack
              term : more -> case term of
                CLam _ _ body -> go acc (body : more) rest
                CApp fn arg -> if atom fn then go acc (arg : more) rest else go acc (fn : arg : more) rest
                CLet _ _ rhs body -> go (step acc term) (rhs : body : more) rest
                CLetRec [] body -> go acc (body : more) rest
                CLetRec ds body -> go (step acc term) (L.map (\(_, _, rhs) -> rhs) ds) ((body : more) : rest)
                CJoin _ _ _ rhs body -> go acc (rhs : body : more) rest
                CJoinRec _ ds body -> go acc (L.map (\(_, _, rhs) -> rhs) ds) ((body : more) : rest)
                CJump _ args -> go acc args (more : rest)
                CCase subject _ _ alts -> go (step acc term) (subject : L.map (\(CoreAlt _ rhs) -> rhs) alts) (more : rest)
                _ -> go acc more rest
          )
   in go initial [expression] []

collectArities :: Map String (Maybe Int) -> CoreExpr -> Map String (Maybe Int)
collectArities known expression =
  let after =
        case expression of
          CCase _ _ _ branches -> L.foldlStrict alternativeArity known branches
          _ -> known
   in L.foldlStrict collectArities after (subterms expression)

constructorArities :: CoreExpr -> Map String (Maybe Int)
constructorArities expression = collectArities M.empty expression

-- On owned input, resolve each match now so a later lookup never has to
-- force a chain of agreeArity calls. A conflict is permanent.
ownedAlternativeArity :: Map String (Maybe Int) -> CoreAlt -> Map String (Maybe Int)
ownedAlternativeArity known (CoreAlt pattern _) =
  case pattern of
    XConstructorPattern c names ->
      case M.lookup compareString c known of
        Nothing ->
          let arity = L.length names
           in seq arity (M.insert compareString c (Just arity) known)
        Just (Just arity) ->
          if arity == L.length names then known else M.insert compareString c Nothing known
        Just Nothing -> known
    _ -> known

-- Only owned input can force the accumulated arities before the subject.
ownedConstructorArities :: CoreExpr -> Map String (Maybe Int)
ownedConstructorArities =
  scanDeclarations
    ( \known term -> case term of
        CCase _ _ _ alts -> L.foldlStrict ownedAlternativeArity known alts
        _ -> known
    )
    M.empty

constructorValue :: Map String (Maybe Int) -> CoreExpr -> Maybe (String, [CoreExpr])
constructorValue arities expression =
  case applications expression of
    (CCon c, args) ->
      case M.lookup compareString c arities of
        Just (Just arity) -> if (arity == L.length args) then Just (c, args) else Nothing
        _ -> Nothing
    _ -> Nothing

-- Each non-atomic field gets one lazy binding before any projection is
-- copied. Recursive fields remain in the original group to preserve knots.
-- Retain the input on an all-atomic call. New bindings are accumulated
-- in reverse order for both the non-recursive and recursive cases.
liftFieldsAt :: Bool -> Map String (Maybe Int) -> CoreExpr -> Int -> Change ([(XName, RuntimeRep, CoreExpr)], CoreExpr)
liftFieldsAt checked arities value seed = liftSelectedFields (fieldsToLift checked arities value) seed

liftSelectedFields :: Maybe (String, [CoreExpr]) -> Int -> Change ([(XName, RuntimeRep, CoreExpr)], CoreExpr)
liftSelectedFields selected seed =
  let build headTerm acc s args =
        seq
          headTerm
          ( seq
              s
              ( case args of
                  [] -> Changed (acc, headTerm) s
                  field : rest ->
                    if atom field
                      then build (CApp headTerm field) acc s rest
                      else case runFresh freshName s of
                        (n, next) -> build (CApp headTerm (CVar n)) ((n, RepPtr, field) : acc) next rest
              )
          )
   in case selected of
        Just (c, args) -> build (CCon c) [] seed args
        Nothing -> NoChange

fieldsToLift :: Bool -> Map String (Maybe Int) -> CoreExpr -> Maybe (String, [CoreExpr])
fieldsToLift checked arities value = case value of
  CCon _ -> inspectConstructor checked arities value
  CApp _ _ -> inspectConstructor checked arities value
  _ -> Nothing

inspectConstructor :: Bool -> Map String (Maybe Int) -> CoreExpr -> Maybe (String, [CoreExpr])
inspectConstructor checked arities value =
  case constructorValue arities value of
    hit@(Just (_, args)) -> if L.all atom args || (checked && closedNestedFields arities args) then Nothing else hit
    Nothing -> Nothing

liftConstructorFields :: Map String (Maybe Int) -> CoreExpr -> Fresh CoreExpr
liftConstructorFields = liftConstructorFieldsFor False

-- The public field helpers return bindings in source order. The sparse
-- pass consumes the reversed triples directly, including in recursive groups.
liftField :: CoreExpr -> Fresh ([(XName, CoreExpr)], CoreExpr)
liftField field =
  if atom field
    then freshPure ([], field)
    else do
      n <- freshName
      freshPure ([(n, field)], CVar n)

liftConstructorValue :: Map String (Maybe Int) -> CoreExpr -> Fresh ([(XName, CoreExpr)], CoreExpr)
liftConstructorValue = liftConstructorValueFor False

liftConstructorValueFor :: Bool -> Map String (Maybe Int) -> CoreExpr -> Fresh ([(XName, CoreExpr)], CoreExpr)
liftConstructorValueFor checked arities value =
  -- Resolve the constructor before returning Fresh, but only inspect
  -- individual fields here for the checked closed-tree exemption.
  let selected = case constructorValue arities value of
        hit@(Just (_, args)) -> if checked && closedNestedFields arities args then Nothing else hit
        Nothing -> Nothing
      liftAtSeed seed = case liftSelectedFields selected seed of
        NoChange -> (([], value), seed)
        Changed (rev, result) end ->
          ((L.foldlStrict (\xs (n, _, field) -> (n, field) : xs) [] rev, result), end)
   in seq selected (Fresh liftAtSeed)

liftConstructorBindingFor ::
  Bool ->
  Map String (Maybe Int) ->
  (XName, RuntimeRep, CoreExpr) ->
  Fresh ((XName, RuntimeRep, CoreExpr), [(XName, RuntimeRep, CoreExpr)])
liftConstructorBindingFor checked arities (name, rep, rhs) = do
  (fields, value) <- liftConstructorValueFor checked arities rhs
  freshPure ((name, rep, value), L.map (\(n, f) -> (n, RepPtr, f)) fields)

-- A closed, nested constructor tree already has one lazy binding. Lifting
-- its children makes the parent a constructor with atomic fields, which
-- the ordinary inliner can then duplicate at each use.
closedNestedFields :: Map String (Maybe Int) -> [CoreExpr] -> Bool
closedNestedFields _ fields =
  let closed todo rest = case todo of
        [] -> case rest of
          [] -> True
          xs : stack -> closed xs stack
        term : more -> case term of
          CApp _ _ -> case applications term of
            (CCon _, children) -> closed children (more : rest)
            _ -> False
          CInt _ -> closed more rest
          CDouble _ -> closed more rest
          CBool _ -> closed more rest
          CString _ -> closed more rest
          CCon _ -> closed more rest
          _ -> False
      applied field = case field of CApp _ _ -> True; _ -> False
   in L.any applied fields && closed fields []

liftConstructorFieldsFor :: Bool -> Map String (Maybe Int) -> CoreExpr -> Fresh CoreExpr
liftConstructorFieldsFor checked arities = sparseFresh (LiftFields checked arities)

liftAt :: Bool -> Map String (Maybe Int) -> CoreExpr -> Change CoreExpr -> Int -> Change CoreExpr
liftAt checked arities term prior seed =
  case term of
    CLet name rep rhs body -> case liftFieldsAt checked arities rhs seed of
      NoChange -> prior
      Changed (fields, value) end ->
        Changed (L.foldlStrict (\b (n, r, a) -> CLet n r a b) (CLet name rep value body) fields) end
    CLetRec defs body ->
      let go n rev extra s xs =
            seq
              n
              ( seq
                  rev
                  ( seq
                      extra
                      ( seq
                          s
                          ( case xs of
                              [] -> case rev of
                                [] -> prior
                                _ -> Changed (CLetRec (L.foldlStrict (\tail row -> row : tail) (L.reverse extra) rev) body) s
                              row@(name, rep, rhs) : rest -> case liftFieldsAt checked arities rhs s of
                                NoChange -> go (n + 1) (keepRow row rev) extra s rest
                                Changed (fields, value) end ->
                                  go (n + 1) ((name, rep, value) : changedPrefix defs n rev) (L.append fields extra) end rest
                          )
                      )
                  )
              )
       in go 0 [] [] seed defs
    _ -> prior

data ConstructorFact
  = SmallConstructor String [CoreExpr]
  | CallableFields String [Maybe CoreExpr]
  | FieldSelector

-- A selector may return a field or apply it immediately. Blocking it at
-- one dynamic call prevents specialization of independent static uses.
-- These facts only rule out a wrapper expansion. They authorize no copy.
returnsField :: [CoreAlt] -> Bool
returnsField alts =
  let selected (CoreAlt pat rhs) = case pat of
        XConstructorPattern _ slots -> case L.fst (applications rhs) of
          CVar result -> L.elem (L.eqMaybe eqName) (Just result) slots
          _ -> False
        _ -> False
   in L.any selected alts

selectorFact :: CoreExpr -> Bool
selectorFact rhs =
  let inspect term = case term of
        CLam _ _ body -> inspect body
        CApp fn _ -> inspect fn
        CCase _ _ _ alts -> returnsField alts
        _ -> False
   in case rhs of
        CLam _ _ body -> inspect body
        _ -> False

callableField :: CoreExpr -> Maybe CoreExpr
callableField field = case field of
  CCon _ -> Just field
  CVar _ -> Just field
  CLam _ _ _ -> if remainingSize 24 field >= 0 then Just field else Nothing
  _ -> fmap CPrim (staticPrimitive field)

constructorFactInt ::
  Bool ->
  Map String (Maybe Int) ->
  IntMap ConstructorFact ->
  (XName, CoreExpr) ->
  IntMap ConstructorFact
constructorFactInt allowCallableFields arities known (name, rhs) =
  case constructorValue arities rhs of
    Just (c, fields) ->
      if L.all smallValue fields
        then IM.insert (nameId name) (SmallConstructor c fields) known
        else
          if allowCallableFields
            then
              let slots = L.map callableField fields
               in if L.any L.isJust slots then IM.insert (nameId name) (CallableFields c slots) known else known
            else known
    Nothing -> known

collectConstructorFactsInt ::
  Bool ->
  Map String (Maybe Int) ->
  IntMap ConstructorFact ->
  CoreExpr ->
  IntMap ConstructorFact
collectConstructorFactsInt = collectConstructorFactsForTail False

-- Add selector markers only during active tail-wrapper rounds. All other
-- passes retain their original facts and empty-map projection fast path.
collectConstructorFactsForTail ::
  Bool ->
  Bool ->
  Map String (Maybe Int) ->
  IntMap ConstructorFact ->
  CoreExpr ->
  IntMap ConstructorFact
collectConstructorFactsForTail protect allowCallableFields arities known expression =
  case projectionFacts False protect allowCallableFields arities known expression of
    ProjectionFacts facts _ -> facts

-- The first successful projection in a region must already be a non-seq
-- case on a variable. On owned, unique Core its binding is an ancestor or
-- a member of an already registered recursive group. Later cases need not
-- have this shape, so a positive mark always means a full postorder walk.
data ProjectionFacts = ProjectionFacts !(IntMap ConstructorFact) !IntSet

projectionFacts :: Bool -> Bool -> Bool -> Map String (Maybe Int) -> IntMap ConstructorFact -> CoreExpr -> ProjectionFacts
projectionFacts owned protect allowCallableFields arities known expression =
  let record state@(ProjectionFacts facts marks) n rhs =
        case rhs of
          CLam _ _ _ ->
            if protect && selectorFact rhs
              then ProjectionFacts (IM.insert (nameId n) FieldSelector facts) marks
              else state
          CApp _ _ -> ProjectionFacts (constructorFactInt allowCallableFields arities facts (n, rhs)) marks
          CCon _ -> ProjectionFacts (constructorFactInt allowCallableFields arities facts (n, rhs)) marks
          _ -> state
      step region state@(ProjectionFacts facts candidates) term =
        case term of
          CLet n _ rhs _ -> record state n rhs
          CLetRec ds _ -> L.foldlStrict (\s (n, _, rhs) -> record s n rhs) state ds
          CCase (CVar v) _ _ _ -> case region of
            Nothing -> state
            Just key ->
              let hit = ProjectionFacts facts (IS.insert key candidates)
               in case IR.isSeqCore term of
                    Just _ -> state
                    Nothing -> case IM.lookup (nameId v) facts of
                      Just (SmallConstructor _ _) -> hit
                      Just (CallableFields _ _) -> hit
                      _ -> state
          _ -> state
      full = scanDeclarations (step Nothing)
      inRegion n state term = step (Just (nameId n)) state term
      -- Pass the same function through every iteration. Closing it over
      -- the binder here would allocate even for a completely inert RHS.
      spine visit state term =
        seq
          state
          ( case term of
              CLet n _ rhs body ->
                let after = record state n rhs
                    next = scanUnder walkBudget visit n after rhs
                 in seq after (seq next (spine visit next body))
              CLetRec ds body ->
                let allFacts = step Nothing state term
                    next = L.foldlStrict (\s (n, _, rhs) -> scanUnder walkBudget visit n s rhs) allFacts ds
                 in seq next (spine visit next body)
              CLam _ _ _ -> if longDeclarationFunction term then spine visit state (dropArguments term) else full state term
              CApp fn arg -> if longDeclarationFunction arg then spine visit (full state fn) (dropArguments arg) else full state term
              _ -> full state term
          )
      initial = ProjectionFacts known IS.empty
   in if owned then spine inRegion initial expression else full initial expression

dropArguments :: CoreExpr -> CoreExpr
dropArguments term = case term of
  CLam _ _ body -> dropArguments body
  _ -> term

constructorFact ::
  Bool ->
  Map String (Maybe Int) ->
  Map XName ConstructorFact ->
  (XName, CoreExpr) ->
  Map XName ConstructorFact
constructorFact allowCallableFields arities known (name, rhs) =
  case constructorValue arities rhs of
    Just (c, fields) ->
      if L.all smallValue fields
        then M.insert compareName name (SmallConstructor c fields) known
        else
          if allowCallableFields
            then
              let slots = L.map callableField fields
               in if L.any L.isJust slots then M.insert compareName name (CallableFields c slots) known else known
            else known
    Nothing -> known

collectConstructorFacts ::
  Bool ->
  Map String (Maybe Int) ->
  Map XName ConstructorFact ->
  CoreExpr ->
  Map XName ConstructorFact
collectConstructorFacts allowCallableFields arities known expression =
  let after =
        case expression of
          CLet name _ rhs _ -> constructorFact allowCallableFields arities known (name, rhs)
          CLetRec ds _ -> L.foldlStrict (\acc (name, _, rhs) -> constructorFact allowCallableFields arities acc (name, rhs)) known ds
          _ -> known
   in L.foldlStrict (collectConstructorFacts allowCallableFields arities) after (subterms expression)

constructorFacts :: Map String (Maybe Int) -> CoreExpr -> Map XName ConstructorFact
constructorFacts arities expression = collectConstructorFacts False arities M.empty expression

-- An unchanged subtree returns neither a rebuilt term nor a fresh supply.
data Change a = NoChange | Changed !a !Int

changeSeed :: forall a. Int -> Change a -> Int
changeSeed seed edit = case edit of
  NoChange -> seed
  Changed _ end -> end

changeValue :: forall a. a -> Change a -> a
changeValue before edit = case edit of
  NoChange -> before
  Changed value _ -> value

mapChange :: forall a b. (a -> b) -> Change a -> Change b
mapChange f edit = case edit of
  NoChange -> NoChange
  Changed x end -> Changed (f x) end

combineChanges :: forall a b. (a -> b -> CoreExpr) -> a -> b -> Change a -> Change b -> Change CoreExpr
combineChanges build left right a b = case b of
  NoChange -> mapChange (\x -> build x right) a
  Changed y end -> Changed (build (changeValue left a) y) end

-- A nonempty reverse accumulator means a change has already occurred.
-- Until then even a wide group needs only the original list and a cursor.
keepRow :: forall a. a -> [a] -> [a]
keepRow row rev = case rev of
  [] -> []
  _ -> row : rev

changedPrefix :: forall a. [a] -> Int -> [a] -> [a]
changedPrefix rows count rev =
  let copy n xs acc =
        if n == 0
          then acc
          else case xs of
            [] -> acc
            x : rest -> copy (n - 1) rest (x : acc)
   in case rev of
        [] -> copy count rows []
        _ -> rev

data SparsePass
  = LiftFields Bool (Map String (Maybe Int))
  | Project ProjectionEnv
  | ProjectSpine ProjectionEnv IntSet
  | SkipRegion

-- Only the list and let cursors demand the incoming seed on a miss,
-- as in the public projector. For applications and joins, pass the
-- seed itself to the next sibling after a miss to avoid deferred lookups.
data SparseWalk
  = WalkDone
  | Visit !SparsePass CoreExpr Int SparseWalk
  | Return !(Change CoreExpr) SparseWalk
  | -- Force the mode on descent, even if the function is a leaf. Otherwise
    -- nested arguments can defer a chain of argumentPass calls until a case.
    VisitArgument !SparsePass CoreExpr Int SparseWalk
  | FinishApp CoreExpr CoreExpr !(Change CoreExpr) SparseWalk
  | FinishLam XName RuntimeRep SparseWalk
  | FinishLet XName RuntimeRep CoreExpr SparseWalk
  | Resume (Change CoreExpr -> SparseWalk)

runWalk :: SparseWalk -> Change CoreExpr
runWalk initial =
  let -- On descent pass/term/seed are live. On ascent step and edit suffice.
      drive step pass term seed down edit =
        seq
          step
          ( seq
              edit
              ( if down
                  then case term of
                    CApp f _ -> drive (VisitArgument pass term seed step) (fullPass pass) f seed True NoChange
                    CLam n rep b -> case pass of
                      ProjectSpine env _ ->
                        if longDeclarationFunction term
                          then case IR.lambdasWithRep term of
                            (params, core) -> drive (Resume (\e -> Return (mapChange (rebuildLambdas params) e) step)) pass core seed True NoChange
                          else drive (FinishLam n rep step) (Project env) b seed True NoChange
                      _ -> drive (FinishLam n rep step) pass b seed True NoChange
                    CLet _ _ _ _ -> drive (sparseChildren pass term seed step) pass term seed False NoChange
                    CLetRec _ _ -> drive (sparseChildren pass term seed step) pass term seed False NoChange
                    CJoin _ _ _ _ _ -> drive (sparseChildren pass term seed step) pass term seed False NoChange
                    CJoinRec _ _ _ -> drive (sparseChildren pass term seed step) pass term seed False NoChange
                    CJump _ _ -> drive (sparseChildren pass term seed step) pass term seed False NoChange
                    CCase _ _ _ _ -> drive (sparseChildren pass term seed step) pass term seed False NoChange
                    _ -> drive step pass term seed False NoChange
                  else case step of
                    WalkDone -> edit
                    Visit mode node start k -> case mode of
                      SkipRegion -> drive k pass term seed False NoChange
                      _ -> drive k mode node start True NoChange
                    VisitArgument mode original start k -> case original of
                      CApp f arg ->
                        let inner = argumentPass mode arg
                            next = FinishApp f arg edit k
                         in case edit of
                              NoChange -> drive next inner arg start True NoChange
                              Changed _ end -> drive next inner arg end True NoChange
                      _ -> drive k pass term seed False edit
                    FinishApp f arg fn k -> drive k pass term seed False (combineChanges CApp f arg fn edit)
                    FinishLam n rep k -> drive k pass term seed False (mapChange (CLam n rep) edit)
                    FinishLet n rep value k -> drive k pass term seed False (mapChange (CLet n rep value) edit)
                    Resume continue -> drive (continue edit) pass term seed False NoChange
                    Return change k -> drive k pass term seed False change
              )
          )
   in drive initial SkipRegion (CInt 0) 0 False NoChange

-- Crossing the depth limit hands exactly one subtree to the stack machine.
sparseChanges :: SparsePass -> CoreExpr -> Int -> Change CoreExpr
sparseChanges = directWalk walkBudget

-- Use a single cursor for definitions, alternatives and arguments. The
-- visitor is passed once for the list, never a continuation per element.
directRows ::
  forall a.
  (Int -> SparsePass -> a -> Int -> Change a) ->
  Int ->
  SparsePass ->
  [a] ->
  Int ->
  Change [a]
directRows visit fuel pass rows seed =
  let go n rev s rest =
        seq
          n
          ( seq
              rev
              ( seq
                  s
                  ( case rest of
                      [] -> case rev of
                        [] -> NoChange
                        _ -> Changed (L.reverse rev) s
                      row : more -> case visit fuel pass row s of
                        NoChange -> go (n + 1) (keepRow row rev) s more
                        Changed value end ->
                          let prefix = changedPrefix rows n rev
                           in seq prefix (go (n + 1) (value : prefix) end more)
                  )
              )
          )
   in go 0 [] seed rows

directBinding fuel pass row@(n, _, _) seed = directRow fuel (rhsPass pass n) row seed

directRow fuel pass (n, info, rhs) seed =
  case directWalk fuel pass rhs seed of
    NoChange -> NoChange
    Changed value end -> Changed (n, info, value) end

directAlt fuel pass (CoreAlt pat rhs) seed =
  case directWalk fuel pass rhs seed of
    NoChange -> NoChange
    Changed value end -> Changed (CoreAlt pat value) end

directWalk :: Int -> SparsePass -> CoreExpr -> Int -> Change CoreExpr
directWalk fuel pass term seed = case pass of
  SkipRegion -> NoChange
  _ ->
    if fuel == 0
      then runWalk (Visit pass term seed WalkDone)
      else case term of
        CApp fn arg -> directApp (fuel - 1) pass fn arg seed
        CLam n rep body -> case pass of
          ProjectSpine env _ ->
            if longDeclarationFunction term
              then case directWalk (fuel - 1) pass (dropArguments term) seed of
                NoChange -> NoChange
                Changed value end -> Changed (rebuildLambdas (L.fst (IR.lambdasWithRep term)) value) end
              else directLam (fuel - 1) (Project env) n rep body seed
          _ -> directLam (fuel - 1) pass n rep body seed
        CLet _ _ _ _ -> directSpine (fuel - 1) pass term seed
        CLetRec _ _ -> directSpine (fuel - 1) pass term seed
        CCase subject mb rep alts ->
          let full = fullPass pass
              first = directWalk (fuel - 1) full subject seed
              second = directRows directAlt (fuel - 1) full alts (changeSeed seed first)
              edit = combineChanges (\x ys -> CCase x mb rep ys) subject alts first second
           in case full of
                Project _ -> afterChildren full term seed edit
                _ -> edit
        CJoin kind j ps rhs body ->
          let full = fullPass pass
              first = directWalk (fuel - 1) full rhs seed
              second = directWalk (fuel - 1) full body (changeSeed seed first)
           in seq first (combineChanges (CJoin kind j ps) rhs body first second)
        CJoinRec kind ds body ->
          let full = fullPass pass
              first = directRows directRow (fuel - 1) full ds seed
              second = directWalk (fuel - 1) full body (changeSeed seed first)
           in seq first (combineChanges (CJoinRec kind) ds body first second)
        CJump j args -> mapChange (CJump j) (directRows directWalk (fuel - 1) (fullPass pass) args seed)
        _ -> NoChange

directLam fuel pass n rep body seed =
  case directWalk fuel pass body seed of
    NoChange -> NoChange
    Changed result end -> Changed (CLam n rep result) end

directApp fuel pass fn arg seed =
  case directWalk fuel (fullPass pass) fn seed of
    NoChange -> case directWalk fuel (argumentPass pass arg) arg seed of
      NoChange -> NoChange
      Changed x end -> Changed (CApp fn x) end
    Changed f end -> case directWalk fuel (argumentPass pass arg) arg end of
      NoChange -> Changed (CApp f arg) end
      Changed x next -> Changed (CApp f x) next

-- Lifting inspects each binding after its body. Keep unchanged bindings
-- in their original spine. A block records only its start, and an edited
-- RHS splits a block at the changed binding.
data PreviousBindings
  = FirstBlock
  | FullBlock CoreExpr PreviousBindings
  | EditedBinding CoreExpr !Int BuiltTermFrame PreviousBindings

-- Replay at most walkBudget bindings in reverse, without revisiting any
-- RHS. Even a bare constructor has an observable arity lookup here.
liftBlock :: Bool -> Map String (Maybe Int) -> CoreExpr -> Int -> Int -> Change CoreExpr -> Change CoreExpr
liftBlock checked arities term count seed tailEdit =
  if count == 0
    then tailEdit
    else case term of
      CLet n rep rhs body -> case liftBlock checked arities body (count - 1) seed tailEdit of
        NoChange -> liftAt checked arities term NoChange seed
        Changed b end -> let node = CLet n rep rhs b in liftAt checked arities node (Changed node end) end
      CLetRec ds body -> case liftBlock checked arities body (count - 1) seed tailEdit of
        NoChange -> liftAt checked arities term NoChange seed
        Changed b end -> let node = CLetRec ds b in liftAt checked arities node (Changed node end) end
      _ -> tailEdit

-- Before the first edit the spine is represented solely by its root and
-- length. Materialize the prefix exactly once, including for a tail edit.
spinePrefix :: CoreExpr -> Int -> [BuiltTermFrame]
spinePrefix start count =
  let copy term n rev =
        seq
          rev
          ( if n == 0
              then rev
              else case term of
                CLet x rep rhs body -> copy body (n - 1) (BuiltTermLet x rep rhs : rev)
                CLetRec ds body -> copy body (n - 1) (BuiltTermRec ds : rev)
                _ -> rev
          )
   in copy start count []

directSpine :: Int -> SparsePass -> CoreExpr -> Int -> Change CoreExpr
directSpine fuel pass start seed =
  let finish first count s edit prev =
        let result =
              case pass of
                LiftFields checked arities -> liftBlock checked arities first count s edit
                _ -> case edit of
                  NoChange -> NoChange
                  Changed value end -> Changed (rebuildTermFrames value (spinePrefix first count)) end
         in seq
              s
              ( seq
                  result
                  ( case prev of
                      FirstBlock -> result
                      FullBlock root more -> finish root walkBudget (changeSeed s result) result more
                      EditedBinding root size frame more ->
                        let term = rebuildTermFrame (changeValue first result) frame
                            end = changeSeed s result
                            changed = Changed term end
                            next = case pass of
                              LiftFields checked arities -> liftAt checked arities term changed end
                              _ -> changed
                         in seq next (finish root size end next more)
                  )
              )
      go first count term s prev =
        seq
          prev
          ( seq
              count
              ( case term of
                  CLet n rep rhs body -> case rhsPass pass n of
                    SkipRegion -> go first (count + 1) body s prev
                    mode -> case directWalk fuel mode rhs s of
                      NoChange -> advance first count body s prev
                      Changed value end -> go body 0 body end (EditedBinding first count (BuiltTermLet n rep value) prev)
                  CLetRec ds body -> case directRows directBinding fuel pass ds s of
                    NoChange -> advance first count body s prev
                    Changed defs end -> go body 0 body end (EditedBinding first count (BuiltTermRec defs) prev)
                  _ -> case directWalk fuel pass term s of
                    NoChange -> finish first count s NoChange prev
                    hit -> finish first count s hit prev
              )
          )
      isBinding t = case t of
        CLet _ _ _ _ -> True
        CLetRec _ _ -> True
        _ -> False
      advance first count body s prev =
        if count == walkBudget - 1 && (case pass of LiftFields _ _ -> True; _ -> False) && isBinding body
          then go body 0 body s (FullBlock first prev)
          else go first (count + 1) body s prev
   in seq seed (go start 0 start seed FirstBlock)

fullPass :: SparsePass -> SparsePass
fullPass pass = case pass of ProjectSpine env _ -> Project env; _ -> pass

argumentPass :: SparsePass -> CoreExpr -> SparsePass
argumentPass pass arg = case pass of
  ProjectSpine env _ -> if longDeclarationFunction arg then pass else Project env
  _ -> pass

sparseFresh :: SparsePass -> CoreExpr -> Fresh CoreExpr
sparseFresh pass term =
  Fresh
    ( \seed -> case sparseChanges pass term seed of
        NoChange -> (term, seed)
        Changed value end -> (value, end)
    )

sparseRows ::
  forall a.
  (a -> Int -> (Change a -> SparseWalk) -> SparseWalk) ->
  [a] ->
  Int ->
  (Change [a] -> SparseWalk) ->
  SparseWalk
sparseRows visit rows seed k =
  let go n rev s rest =
        seq
          n
          ( seq
              rev
              ( seq
                  s
                  ( case rest of
                      [] -> case rev of
                        [] -> k NoChange
                        _ -> k (Changed (L.reverse rev) s)
                      row : more ->
                        visit
                          row
                          s
                          ( \edit -> case edit of
                              NoChange -> go (n + 1) (keepRow row rev) s more
                              Changed value end ->
                                let prefix = changedPrefix rows n rev
                                 in seq prefix (go (n + 1) (value : prefix) end more)
                          )
                  )
              )
          )
   in go 0 [] seed rows

sparseBinding ::
  forall a.
  SparsePass ->
  (XName, a, CoreExpr) ->
  Int ->
  (Change (XName, a, CoreExpr) -> SparseWalk) ->
  SparseWalk
sparseBinding pass (n, info, rhs) seed k =
  Visit pass rhs seed (Resume (\edit -> k (mapChange (\r -> (n, info, r)) edit)))

-- The postorder rules run even if every child was unchanged.
afterChildren :: SparsePass -> CoreExpr -> Int -> Change CoreExpr -> Change CoreExpr
afterChildren pass original seed edit =
  let term = changeValue original edit
      end = changeSeed seed edit
   in case pass of
        Project env -> sparseProjectCase env term edit end
        ProjectSpine env _ -> sparseProjectCase env term edit end
        LiftFields checked arities -> liftAt checked arities term edit end
        _ -> edit

rhsPass :: SparsePass -> XName -> SparsePass
rhsPass pass name = case pass of
  ProjectSpine env candidates -> if IS.member (nameId name) candidates then Project env else SkipRegion
  _ -> pass

visitArgument :: SparsePass -> CoreExpr -> Int -> (Change CoreExpr -> SparseWalk) -> SparseWalk
visitArgument pass term seed k = Visit pass term seed (Resume k)

-- Only direct declaration RHSs may use the certificate. Drop the
-- partition on entry to any other child, including the unpartitioned tail.
sparseChildren :: SparsePass -> CoreExpr -> Int -> SparseWalk -> SparseWalk
sparseChildren pass term seed k =
  let full = fullPass pass
      finish edit = Return (afterChildren pass term seed edit) k
      restOfSpine body next build =
        Visit pass body next (Resume (\edit -> finish (build edit)))
   in case term of
        CLet n rep value body ->
          let rest first = restOfSpine body (changeSeed seed first) (combineChanges (CLet n rep) value body first)
           in seq
                seed
                ( case rhsPass pass n of
                    SkipRegion -> Visit pass body seed (FinishLet n rep value k)
                    rhs -> visitArgument rhs value seed rest
                )
        CLetRec ds body ->
          let visit row@(n, _, _) = sparseBinding (rhsPass pass n) row
           in sparseRows visit ds seed (\defs -> restOfSpine body (changeSeed seed defs) (combineChanges CLetRec ds body defs))
        CCase subject mb rep alts ->
          let visit (CoreAlt pat rhs) s next =
                visitArgument full rhs s (\edit -> next (mapChange (CoreAlt pat) edit))
              build a bs = CCase a mb rep bs
           in visitArgument
                full
                subject
                seed
                ( \sub ->
                    sparseRows
                      visit
                      alts
                      (changeSeed seed sub)
                      (\bs -> finish (combineChanges build subject alts sub bs))
                )
        CJoin kind j ps rhs body ->
          let rest r = Resume (\b -> Return (combineChanges (CJoin kind j ps) rhs body r b) k)
           in visitArgument
                full
                rhs
                seed
                ( \r -> case r of
                    NoChange -> Visit full body seed (rest r)
                    Changed _ end -> Visit full body end (rest r)
                )
        CJoinRec kind ds body ->
          sparseRows
            (sparseBinding full)
            ds
            seed
            ( \defs ->
                visitArgument
                  full
                  body
                  (changeSeed seed defs)
                  (\rest -> Return (combineChanges (CJoinRec kind) ds body defs rest) k)
            )
        CJump j args -> sparseRows (visitArgument full) args seed (\edit -> Return (mapChange (CJump j) edit) k)
        _ -> Return NoChange k

rebuildLambdas :: [(XName, RuntimeRep)] -> CoreExpr -> CoreExpr
rebuildLambdas params body = L.foldlStrict (\inner (n, rep) -> CLam n rep inner) body (L.reverse params)

-- Blocked identities are read-only during projection. A selection is
-- rejected if any of its free or bound names is blocked. An accepted copy
-- therefore cannot introduce a fresh blocked name. Share the sparse walk
-- across both cases and allocate only along paths to actual projections.
data ProjectionEnv = ProjectionEnv IntSet (IntMap ConstructorFact)

-- Project after visiting the whole case. Rewriting the subject can expose
-- a constructor variable, and even discarded arms can consume fresh names.
sparseProjectCase :: ProjectionEnv -> CoreExpr -> Change CoreExpr -> Int -> Change CoreExpr
sparseProjectCase env term changed seed = case term of
  CCase _ _ _ _ -> projectCaseWith Changed env term changed seed
  _ -> changed

-- Choose the success constructor before copying. The public Projected
-- constructor permits a zero-name copy without inspecting the supply.
projectCaseWith :: forall a. (CoreExpr -> Int -> a) -> ProjectionEnv -> CoreExpr -> a -> Int -> a
projectCaseWith hit (ProjectionEnv blocked facts) term changed seed =
  let copied name value =
        if IS.member (nameId name) blocked || mentionsBlockedCore blocked value
          then changed
          else case copyIntAt IM.empty value seed of
            (result, end) -> hit result end
   in case term of
        CCase (CVar name) mb _ branches -> case IR.isSeqCore term of
          Just _ -> changed
          Nothing -> case IM.lookup (nameId name) facts of
            Just (CallableFields c slots) -> case mb of
              Nothing -> case selectedField c slots branches of
                Just (Just field) -> copied name field
                _ -> changed
              Just _ -> changed
            Just (SmallConstructor c args) -> case selectConstructorWithMb mb c args branches of
              Just selected -> copied name selected
              Nothing -> changed
            Just FieldSelector -> changed
            Nothing -> changed
        _ -> changed

-- Keep the public result lazy. In particular, a successful selection
-- discards the caller's previous result without inspecting its payload.
data Projection a = NoProjection | Projected a Int

asProjection :: forall a. Projection a -> Change a -> Projection a
asProjection prior edit = case edit of
  NoChange -> prior
  Changed x end -> Projected x end

projectCase :: ProjectionEnv -> CoreExpr -> Projection CoreExpr -> Int -> Projection CoreExpr
projectCase = projectCaseWith Projected

projectChanges :: ProjectionEnv -> CoreExpr -> Int -> Projection CoreExpr
projectChanges env term seed = asProjection NoProjection (sparseChanges (Project env) term seed)

projectRows ::
  forall a.
  (Int -> SparsePass -> a -> Int -> Change a) ->
  ProjectionEnv ->
  [a] ->
  Int ->
  Projection [a]
projectRows visit env rows seed =
  asProjection NoProjection (directRows visit walkBudget (Project env) rows seed)

projectBindingsDirect :: forall a b. ProjectionEnv -> [(a, b, CoreExpr)] -> Int -> Projection [(a, b, CoreExpr)]
projectBindingsDirect = projectRows directRow

projectArgsDirect :: ProjectionEnv -> [CoreExpr] -> Int -> Projection [CoreExpr]
projectArgsDirect = projectRows directWalk

projectAltsDirect :: ProjectionEnv -> [CoreAlt] -> Int -> Projection [CoreAlt]
projectAltsDirect = projectRows directAlt

projectWithEnv :: ProjectionEnv -> CoreExpr -> Fresh CoreExpr
projectWithEnv env = sparseFresh (Project env)

projectConstructorsInt :: IntMap ConstructorFact -> CoreExpr -> Fresh CoreExpr
projectConstructorsInt facts = projectWithEnv (ProjectionEnv IS.empty facts)

projectConstructorsWithBlocked :: IntSet -> IntMap ConstructorFact -> CoreExpr -> Fresh (CoreExpr, IntSet)
projectConstructorsWithBlocked blocked facts expression = do
  res <- projectWithEnv (ProjectionEnv blocked facts) expression
  freshPure (res, blocked)

projectConstructors :: Map XName ConstructorFact -> CoreExpr -> Fresh CoreExpr
projectConstructors facts expression = projectConstructorsInt (nameMapToIntMap facts) expression

-- A saturated constructor may have a large sibling field. A projection
-- selecting one field never evaluates its siblings.
selectedField :: forall a. String -> [a] -> [CoreAlt] -> Maybe a
selectedField constructor slots branches = case branches of
  [CoreAlt (XConstructorPattern tag names) (CVar result)] ->
    if eqString tag constructor && L.length names == L.length slots
      then L.lookup (L.eqMaybe eqName) (Just result) (L.zip names slots)
      else Nothing
  _ -> Nothing

selectConstructor :: String -> [CoreExpr] -> [CoreAlt] -> Maybe CoreExpr
selectConstructor constructor args branches =
  case branches of
    [] -> Nothing
    CoreAlt pattern body : rest ->
      case pattern of
        XConstructorPattern c names ->
          if (eqString constructor c && (L.length names == L.length args))
            then
              Just
                ( L.foldr
                    (\(optional, value) restBody -> maybeLet optional value restBody)
                    body
                    (L.zip names args)
                )
            else selectConstructor constructor args rest
        XDefaultPattern optional ->
          Just (maybeLet optional (IR.mkApp (CCon constructor) args) body)

selectConstructorWithMb :: Maybe XName -> String -> [CoreExpr] -> [CoreAlt] -> Maybe CoreExpr
selectConstructorWithMb mb constructor args branches =
  fmap (maybeLet mb (IR.mkApp (CCon constructor) args)) (selectConstructor constructor args branches)

maybeLet :: Maybe XName -> CoreExpr -> CoreExpr -> CoreExpr
maybeLet optional value body =
  case optional of
    Nothing -> body
    Just name -> CLet name RepPtr value body

-- Cache capped free-use counts beside each rewrite subtree. Substitution can
-- retain an unaffected subtree without walking it, preserving rewrite order
-- and the exact fresh-name allocation order of the original pass.
-- PackedUses and the True mode of *In workers are private to checked
-- optimization after uniquification. All children, replacements and
-- cached RHSs must come from that same compiler-owned pass. Never mix
-- in external UseTree or IndexedUses values, even with valid counts.
-- Public operations retain their lazy builders and signed counts.
data UseTree
  = UseTree CoreExpr (Map XName Int) UseChildren
  | IndexedUses CoreExpr (IntMap UseCount) UseChildren
  | PackedUses CoreExpr !UseBits UseChildren

data UseCount = UseCount !XName !Int

data UseChildren
  = UseLeaf
  | UseAbs XName RuntimeRep UseTree
  | UseApp UseTree UseTree
  | UseLet XName RuntimeRep UseTree UseTree
  | UseRec [(XName, RuntimeRep, UseTree)] UseTree
  | UseCase UseTree (Maybe XName) RuntimeRep [(XPattern, UseTree)]
  | UseJoin JoinKind XName [(RuntimeRep, XName)] UseTree UseTree
  | UseJoinRec JoinKind [(XName, [(RuntimeRep, XName)], UseTree)] UseTree
  | UseJump XName [UseTree]

useTerm :: UseTree -> CoreExpr
useTerm (UseTree term _ _) = term
useTerm (IndexedUses term _ _) = term
useTerm (PackedUses term _ _) = term

useCounts :: UseTree -> Map XName Int
useCounts (UseTree _ counts _) = counts
useCounts (IndexedUses _ counts _) =
  M.fromDistinctAscList
    (L.map (\(_, UseCount name count) -> (name, count)) (IM.toList counts))
useCounts (PackedUses term _ _) = useCounts (replayIndex term)

countIndex :: UseTree -> IntMap UseCount
countIndex (IndexedUses _ counts _) = counts
countIndex (UseTree _ counts _) =
  IM.fromList
    (L.map (\(name, count) -> (nameId name, UseCount name count)) (M.toList counts))
countIndex (PackedUses term _ _) = countIndex (replayIndex term)

-- Cold API only. Replay the old merge order, including representative
-- selection on equal-sized maps, from the actual names in the term.
replayIndex :: CoreExpr -> UseTree
replayIndex = indexBounded False 128

useCount :: XName -> UseTree -> Int
useCount name tree = case tree of
  UseTree _ counts _ -> M.findWithDefault compareName 0 name counts
  IndexedUses _ counts _ -> case IM.lookup (nameId name) counts of
    Nothing -> 0
    Just (UseCount _ count) -> count
  PackedUses _ bits _ -> lookupUseBit (nameId name) bits

usesName :: XName -> UseTree -> Bool
usesName name tree = case tree of
  UseTree _ counts _ -> M.member compareName name counts
  IndexedUses _ counts _ -> IM.member (nameId name) counts
  PackedUses _ bits _ -> memberUseBit (nameId name) bits

useChildren :: UseTree -> UseChildren
useChildren (UseTree _ _ children) = children
useChildren (IndexedUses _ _ children) = children
useChildren (PackedUses _ _ children) = children

addUses :: Int -> Int -> Int
addUses a b = L.min 2 (a + b)

mergeUses :: Map XName Int -> Map XName Int -> Map XName Int
mergeUses a b =
  if (M.size a <= M.size b)
    then M.unionWith compareName addUses a b
    else M.unionWith compareName addUses b a

deleteUses :: [XName] -> Map XName Int -> Map XName Int
deleteUses names counts =
  L.foldl (\current name -> M.delete compareName name current) counts names

-- Identity comparison on these maps needs only the numeric binder key.
-- Retain the representative name for callers that inspect useCounts.
mergeCountIndex :: IntMap UseCount -> IntMap UseCount -> IntMap UseCount
mergeCountIndex left right =
  if IM.null left
    then right
    else
      if IM.null right
        then left
        else
          let merge first@(UseCount name a) (UseCount _ b) =
                if a >= 2
                  then first
                  else let total = addUses a b in seq total (UseCount name total)
              -- Both trees are nonempty. In addInto, an empty result denotes
              -- that the smaller tree already saturates the key and keeps its
              -- own representative XName without inspecting any hint string.
              changed old delta = case delta of
                IntMapNil -> old
                _ -> delta
              leftChanged prefix next other = case next of
                IntMapNil -> IntMapNil
                _ -> IM.node prefix next other
              rightChanged prefix other next = case next of
                IntMapNil -> IntMapNil
                _ -> IM.node prefix other next
              add tip k v tree = case tree of
                IntMapNil -> tip
                IntMapTip j old ->
                  if k == j
                    then case v of
                      UseCount _ x ->
                        if x >= 2
                          then tip
                          else IM.tip k (merge v old)
                    else IM.link k tip j tree
                IntMapBin _ p l r ->
                  if Radix.left k p
                    then
                      if Radix.unsignedLess k (Radix.smallest p)
                        then IM.link k tip p tree
                        else IM.node p (add tip k v l) r
                    else
                      if Radix.unsignedLess (Radix.greatest p) k
                        then IM.link k tip p tree
                        else IM.node p l (add tip k v r)
              addInto tip k v tree = case tree of
                IntMapNil -> tip
                IntMapTip j old ->
                  if k == j
                    then case old of
                      UseCount _ x ->
                        if x >= 2
                          then IntMapNil
                          else IM.tip k (merge old v)
                    else IM.link k tip j tree
                IntMapBin _ p l r ->
                  if Radix.left k p
                    then
                      if Radix.unsignedLess k (Radix.smallest p)
                        then IM.link k tip p tree
                        else leftChanged p (addInto tip k v l) r
                    else
                      if Radix.unsignedLess (Radix.greatest p) k
                        then IM.link k tip p tree
                        else rightChanged p l (addInto tip k v r)
              combine a b = case a of
                IntMapNil -> b
                IntMapTip k v -> add a k v b
                IntMapBin _ p l r -> case b of
                  IntMapNil -> a
                  IntMapTip k v -> changed a (addInto b k v a)
                  IntMapBin _ q x y -> case Radix.relation p q of
                    IntTreeABL -> IM.node p (combine l b) r
                    IntTreeABR -> IM.node p l (combine r b)
                    IntTreeBAL -> IM.node q (combine a x) y
                    IntTreeBAR -> IM.node q x (combine a y)
                    IntTreeEQL -> IM.node q (combine l x) (combine r y)
                    IntTreeNOM -> IM.link p a q b
              union (IntMap a) (IntMap b) = IM.wrap (combine a b)
           in if IM.size left <= IM.size right then union left right else union right left

-- Internal UseTree merge: preserves the exact key set and saturated 0/1/2
-- counts without ever inspecting XName hint strings, keeping whichever
-- existing tip's representative XName avoids path-copying when an already-
-- saturated subtree can be reused (`add` keeps the right/larger tip;
-- `addInto` keeps the left/smaller subtree's tip when merging a right tip
-- into a left branch). Public callers that require the smaller map's exact
-- representative XName use `mergeCountIndex`.
mergeTreeCountIndex :: IntMap UseCount -> IntMap UseCount -> IntMap UseCount
mergeTreeCountIndex left right =
  if IM.null left
    then right
    else
      if IM.null right
        then left
        else
          let merge first@(UseCount name a) (UseCount _ b) =
                if a >= 2 && b >= 0
                  then first
                  else let total = addUses a b in seq total (UseCount name total)
              changed old delta = case delta of
                IntMapNil -> old
                _ -> delta
              leftChanged prefix next other = case next of
                IntMapNil -> IntMapNil
                _ -> IM.node prefix next other
              rightChanged prefix other next = case next of
                IntMapNil -> IntMapNil
                _ -> IM.node prefix other next
              add tip k v tree = case tree of
                IntMapNil -> tip
                IntMapTip j old ->
                  if k == j
                    then case (v, old) of
                      (UseCount _ x, UseCount _ y) ->
                        if y >= 2 && x >= 0
                          then IntMapNil
                          else IM.tip k (merge old v)
                    else IM.link k tip j tree
                IntMapBin _ p l r ->
                  if Radix.left k p
                    then
                      if Radix.unsignedLess k (Radix.smallest p)
                        then IM.link k tip p tree
                        else leftChanged p (add tip k v l) r
                    else
                      if Radix.unsignedLess (Radix.greatest p) k
                        then IM.link k tip p tree
                        else rightChanged p l (add tip k v r)
              addInto tip k v tree = case tree of
                IntMapNil -> tip
                IntMapTip j old ->
                  if k == j
                    then case (old, v) of
                      (UseCount _ x, UseCount _ y) ->
                        if x >= 2 && y >= 0
                          then IntMapNil
                          else IM.tip k (merge old v)
                    else IM.link k tip j tree
                IntMapBin _ p l r ->
                  if Radix.left k p
                    then
                      if Radix.unsignedLess k (Radix.smallest p)
                        then IM.link k tip p tree
                        else leftChanged p (addInto tip k v l) r
                    else
                      if Radix.unsignedLess (Radix.greatest p) k
                        then IM.link k tip p tree
                        else rightChanged p l (addInto tip k v r)
              combine a b = case a of
                IntMapNil -> IntMapNil
                IntMapTip k v -> add a k v b
                IntMapBin _ p l r -> case b of
                  IntMapNil -> a
                  IntMapTip k v -> changed a (addInto b k v a)
                  IntMapBin _ q x y -> case Radix.relation p q of
                    IntTreeABL -> IM.node p (changed b (combine l b)) r
                    IntTreeABR -> IM.node p l (changed b (combine r b))
                    IntTreeBAL -> leftChanged q (combine a x) y
                    IntTreeBAR -> rightChanged q x (combine a y)
                    IntTreeEQL -> case combine l x of
                      IntMapNil -> rightChanged q x (combine r y)
                      next -> IM.node q next (changed y (combine r y))
                    IntTreeNOM -> IM.link p a q b
              union (IntMap a) large@(IntMap b) =
                case combine a b of
                  IntMapNil -> large
                  merged -> IM.wrap merged
           in if IM.size left <= IM.size right then union left right else union right left

deleteCountIfMember :: Int -> IntMap UseCount -> IntMap UseCount
deleteCountIfMember key counts@(IntMap tree) = case tree of
  IntMapNil -> counts
  IntMapTip existing _ -> if key == existing then IM.empty else counts
  _ -> if IM.memberTree key tree then IM.delete key counts else counts

dropCountIndex :: [XName] -> IntMap UseCount -> IntMap UseCount
dropCountIndex names counts = L.foldlStrict (\current name -> deleteCountIfMember (nameId name) current) counts names

-- Only the compiler's own, uniquely renamed trees use this index. A bit
-- in seen denotes at least one free occurrence, a bit in multi at least
-- two. Tips have a nonempty seen word and multi is a subset of seen.
-- Only bin prefixes split blocks, so there are at most 58 such levels.
data UseBits
  = UseNil
  | UseTip !Int !Int !Int
  | UseBin !Int !UseBits !UseBits

oneUseBit :: Int -> UseBits
oneUseBit k = UseTip (Radix.prefixOf k) (Radix.bitmapOf k) 0

lookupUseBit :: Int -> UseBits -> Int
lookupUseBit k tree = case tree of
  UseNil -> 0
  UseBin p l r -> lookupUseBit k (if Radix.left k p then l else r)
  UseTip p s m ->
    let b = Radix.bitmapOf k
     in if Radix.prefixOf k /= p || andInt s b == 0 then 0 else if andInt m b == 0 then 1 else 2

memberUseBit :: Int -> UseBits -> Bool
memberUseBit k tree = lookupUseBit k tree /= 0

-- Bin prefixes split disjoint blocks of 64. A tip's block address can
-- equal a bin's split point, so only compare two bins with relation.
mergeUseBits :: UseBits -> UseBits -> UseBits
mergeUseBits a b =
  let link p q =
        let split = Radix.mask p (Radix.branchMask p q)
         in if Radix.left p split then UseBin split a b else UseBin split b a
   in case a of
        UseNil -> b
        UseTip p s m -> case b of
          UseNil -> a
          UseTip q t n ->
            if p /= q
              then link p q
              else
                let seen = orInt s t
                    multi = orInt (orInt m n) (andInt s t)
                 in if seen == t && multi == n
                      then b
                      else if seen == s && multi == m then a else UseTip p seen multi
          UseBin q x y ->
            if Radix.nomatch p q
              then link p q
              else if Radix.left p q then UseBin q (mergeUseBits a x) y else UseBin q x (mergeUseBits a y)
        UseBin p l r -> case b of
          UseNil -> a
          UseTip _ _ _ -> mergeUseBits b a
          UseBin q x y -> case Radix.relation p q of
            IntTreeABL -> UseBin p (mergeUseBits l b) r
            IntTreeABR -> UseBin p l (mergeUseBits r b)
            IntTreeBAL -> UseBin q (mergeUseBits a x) y
            IntTreeBAR -> UseBin q x (mergeUseBits a y)
            IntTreeEQL -> UseBin p (mergeUseBits l x) (mergeUseBits r y)
            IntTreeNOM -> link p q

deleteUseBit :: Int -> UseBits -> UseBits
deleteUseBit k tree =
  let remove t = case t of
        UseNil -> UseNil
        UseTip p s m ->
          let keep = Radix.complement (Radix.bitmapOf k)
              seen = andInt s keep
           in if seen == 0 then UseNil else UseTip p seen (andInt m keep)
        UseBin p l r ->
          if Radix.left k p
            then case remove l of UseNil -> r; x -> UseBin p x r
            else case remove r of UseNil -> l; y -> UseBin p l y
   in if memberUseBit k tree then remove tree else tree

dropUseBits :: [XName] -> UseBits -> UseBits
dropUseBits names bits = L.foldlStrict (\acc n -> deleteUseBit (nameId n) acc) bits names

-- At a split below bit 6 the entire IntMap subtree is in one bitmap.
-- Check the block too: different blocks can have identical suffixes.
disjointUseBits :: forall a. UseBits -> IntMapTree a -> Bool
disjointUseBits bits tree =
  let block p s = case bits of
        UseNil -> True
        UseTip q t _ -> p /= q || andInt s t == 0
        UseBin q l r -> disjointUseBits (if Radix.left p q then l else r) tree
   in case tree of
        IntMapNil -> True
        IntMapTip k _ -> L.not (memberUseBit k bits)
        IntMapBin _ p a b ->
          if Radix.suffixOf p /= 0
            then block (Radix.prefixOf p) (IM.keysBitmap tree)
            else case bits of
              UseNil -> True
              UseTip q _ _ -> disjointUseBits bits (if Radix.left q p then a else b)
              UseBin q x y -> case Radix.relation p q of
                IntTreeABL -> disjointUseBits bits a
                IntTreeABR -> disjointUseBits bits b
                IntTreeBAL -> disjointUseBits x tree
                IntTreeBAR -> disjointUseBits y tree
                IntTreeEQL -> disjointUseBits x a && disjointUseBits y b
                IntTreeNOM -> True

-- Raw left-to-right trie order, including at the sign branch. Stats
-- register a weighted substitution once per key, never once per use.
foldUseKeys :: forall a. (Int -> a -> a) -> a -> UseBits -> a
foldUseKeys add initial bits =
  let tip acc p s =
        if s == 0
          then acc
          else
            let next = add (p + countTrailingZerosInt s) acc
             in seq next (tip next p (andInt s (s - 1)))
      walk acc tree = case tree of
        UseNil -> acc
        UseTip p s _ -> tip acc p s
        UseBin _ l r -> let next = walk acc l in seq next (walk next r)
   in walk initial bits

addUseKeys :: UseTree -> IntSet -> IntSet
addUseKeys tree base = case tree of
  PackedUses _ bits _ ->
    let walk acc t = case t of
          UseNil -> acc
          UseTip p s _ -> IS.insertBM p s acc
          UseBin _ l r -> let next = walk acc l in seq next (walk next r)
     in case base of IntSet initial -> IS.wrap (walk initial bits)
  _ -> addCountKeys (countIndex tree) base

disjointUses :: forall a. IntMap a -> UseTree -> Bool
disjointUses entries@(IntMap keys) tree = case tree of
  PackedUses _ bits _ -> disjointUseBits bits keys
  _ -> IM.disjoint entries (countIndex tree)

freeOfUses :: IntSet -> UseTree -> Bool
freeOfUses group tree = case tree of
  PackedUses _ bits _ ->
    let apart t = case t of
          UseNil -> True
          UseTip p s _ -> case group of IntSet keys -> andInt s (IS.bitmapAt p keys) == 0
          UseBin _ l r -> apart l && apart r
     in apart bits
  _ -> IM.allWithKey (\k _ -> IS.notMember k group) (countIndex tree)

noUses :: UseTree -> Bool
noUses tree = case tree of
  PackedUses _ UseNil _ -> True
  PackedUses _ _ _ -> False
  _ -> IM.null (countIndex tree)

forceUses :: UseTree -> UseTree
forceUses tree = case tree of
  PackedUses _ _ _ -> tree
  _ -> seq (countIndex tree) tree

-- Only called by explicitly selected packed constructors. Never inspect
-- a child to choose the mode: even its outer constructor can be bottom.
useBits :: UseTree -> UseBits
useBits tree = case tree of
  PackedUses _ bits _ -> bits
  _ -> panic "expected a compiler-owned use tree"

-- Preserve membership separately from the numeric value for legacy
-- entries, which can include zero and negative weights.
memberUseId :: Int -> UseTree -> Bool
memberUseId k tree = case tree of
  PackedUses _ bits _ -> memberUseBit k bits
  _ -> IM.member k (countIndex tree)

countUseId :: Int -> UseTree -> Int
countUseId k tree = case tree of
  PackedUses _ bits _ -> lookupUseBit k bits
  _ -> case IM.lookup k (countIndex tree) of
    Nothing -> 0
    Just (UseCount _ n) -> n

-- The public builders are lazy, even when a child is never inspected.
-- Only the owned path builds a strict summary, and never both indexes.
useAbsRep :: XName -> RuntimeRep -> UseTree -> UseTree
useAbsRep = useAbsRepIn False

useAbsRepIn packed name rep body =
  let term = CLam name rep (useTerm body)
      kids = UseAbs name rep body
   in if packed
        then PackedUses term (deleteUseBit (nameId name) (useBits body)) kids
        else IndexedUses term (deleteCountIfMember (nameId name) (countIndex body)) kids

useAbs :: XName -> UseTree -> UseTree
useAbs name = useAbsRep name RepPtr

useApp :: UseTree -> UseTree -> UseTree
useApp = useAppIn False

useAppIn packed function argument =
  let term = CApp (useTerm function) (useTerm argument)
      kids = UseApp function argument
   in if packed
        then PackedUses term (mergeUseBits (useBits function) (useBits argument)) kids
        else IndexedUses term (mergeTreeCountIndex (countIndex function) (countIndex argument)) kids

useLetRep :: XName -> RuntimeRep -> UseTree -> UseTree -> UseTree
useLetRep = useLetRepIn False

useLetRepIn packed name rep value body =
  let term = CLet name rep (useTerm value) (useTerm body)
      kids = UseLet name rep value body
   in if packed
        then PackedUses term (mergeUseBits (useBits value) (deleteUseBit (nameId name) (useBits body))) kids
        else IndexedUses term (mergeTreeCountIndex (countIndex value) (deleteCountIfMember (nameId name) (countIndex body))) kids

useLet :: XName -> UseTree -> UseTree -> UseTree
useLet name = useLetRep name RepPtr

useRecRep :: [(XName, RuntimeRep, UseTree)] -> UseTree -> UseTree
useRecRep = useRecRepIn False

useRecRepIn packed bindings body =
  let term = CLetRec (L.map (\(name, rep, value) -> (name, rep, useTerm value)) bindings) (useTerm body)
      kids = UseRec bindings body
      names = L.map (\(name, _, _) -> name) bindings
   in if packed
        then PackedUses term (dropUseBits names (bindingBits bindings body)) kids
        else IndexedUses term (dropCountIndex names (bindingCountIndex bindings body)) kids

useRec :: [(XName, UseTree)] -> UseTree -> UseTree
useRec bindings = useRecRep (L.map (\(name, value) -> (name, RepPtr, value)) bindings)

bindingCountIndex :: [(XName, RuntimeRep, UseTree)] -> UseTree -> IntMap UseCount
bindingCountIndex bindings body =
  L.foldlStrict
    (\current (_, _, value) -> mergeTreeCountIndex current (countIndex value))
    (countIndex body)
    bindings

bindingBits bindings body =
  L.foldlStrict (\acc (_, _, rhs) -> mergeUseBits acc (useBits rhs)) (useBits body) bindings

-- Recursive references are still visible when deciding what to expand.
bindingBelowTwo packed bindings body =
  if packed
    then let bits = bindingBits bindings body in \name -> lookupUseBit (nameId name) bits < 2
    else let counts = bindingCountIndex bindings body in \name -> case IM.lookup (nameId name) counts of Just (UseCount _ n) -> n < 2; Nothing -> True

-- Inlining a shared lambda with two free occurrences can multiply both
-- incoming and outgoing dependencies at every layer. A linear wrapper
-- forwards at most one free occurrence per use, so it can still inline.
branchesToFreeValues :: UseTree -> Bool
branchesToFreeValues value = case useChildren value of
  UseAbs _ _ _ -> case value of
    PackedUses _ bits _ -> case bits of
      UseNil -> False
      UseTip _ s m -> m /= 0 || andInt s (s - 1) /= 0
      UseBin _ _ _ -> True
    _ -> case IM.toList (countIndex value) of
      [] -> False
      [(_, UseCount _ count)] -> count > 1
      _ -> True
  _ -> False

useCaseFull :: UseTree -> Maybe XName -> RuntimeRep -> [(XPattern, UseTree)] -> UseTree
useCaseFull = useCaseFullIn False

useCaseFullIn packed subject mb rep alternatives =
  let term = CCase (useTerm subject) mb rep (L.map (\(pat, body) -> CoreAlt pat (useTerm body)) alternatives)
      kids = UseCase subject mb rep alternatives
      scoped merge dropNames remove empty get =
        let add acc (pat, body) = merge acc (dropNames (X.patternNames pat) (get body))
            arms = L.foldlStrict add empty alternatives
         in merge (get subject) (case mb of Nothing -> arms; Just n -> remove (nameId n) arms)
   in if packed
        then PackedUses term (scoped mergeUseBits dropUseBits deleteUseBit UseNil useBits) kids
        else IndexedUses term (scoped mergeTreeCountIndex dropCountIndex deleteCountIfMember IM.empty countIndex) kids

useCase :: UseTree -> [(XPattern, UseTree)] -> UseTree
useCase subject = useCaseFull subject Nothing RepPtr

useJoin :: JoinKind -> XName -> [(RuntimeRep, XName)] -> UseTree -> UseTree -> UseTree
useJoin = useJoinIn False

useJoinIn packed kind j params rhs body =
  let term = CJoin kind j params (useTerm rhs) (useTerm body)
      kids = UseJoin kind j params rhs body
      names = L.map L.snd params
   in if packed
        then PackedUses term (mergeUseBits (dropUseBits names (useBits rhs)) (deleteUseBit (nameId j) (useBits body))) kids
        else IndexedUses term (mergeTreeCountIndex (dropCountIndex names (countIndex rhs)) (deleteCountIfMember (nameId j) (countIndex body))) kids

useJoinRec :: JoinKind -> [(XName, [(RuntimeRep, XName)], UseTree)] -> UseTree -> UseTree
useJoinRec = useJoinRecIn False

useJoinRecIn packed kind defs body =
  let term = CJoinRec kind (L.map (\(j, ps, rhs) -> (j, ps, useTerm rhs)) defs) (useTerm body)
      kids = UseJoinRec kind defs body
      scoped merge dropNames get =
        let add acc (_, params, rhs) = merge acc (dropNames (L.map L.snd params) (get rhs))
            raw = case defs of [] -> get body; (_, _, _) : _ -> L.foldlStrict add (get body) defs
         in dropNames (L.map (\(j, _, _) -> j) defs) raw
   in if packed
        then PackedUses term (scoped mergeUseBits dropUseBits useBits) kids
        else IndexedUses term (scoped mergeTreeCountIndex dropCountIndex countIndex) kids

useJump :: XName -> [UseTree] -> UseTree
useJump = useJumpIn False

useJumpIn packed j args =
  let term = CJump j (L.map useTerm args)
      kids = UseJump j args
   in if packed
        then PackedUses term (L.foldlStrict (\acc arg -> mergeUseBits acc (useBits arg)) (oneUseBit (nameId j)) args) kids
        else IndexedUses term (L.foldlStrict (\acc arg -> mergeTreeCountIndex acc (countIndex arg)) (IM.singleton (nameId j) (UseCount j 1)) args) kids

indexUses :: CoreExpr -> UseTree
indexUses term = indexNode False indexUses term

indexUsesPacked :: CoreExpr -> UseTree
indexUsesPacked = indexBounded True 128

indexUsesIn packed term = if packed then indexUsesPacked term else indexUses term

indexNode packed visit term = case term of
  CLam n r b -> useAbsRepIn packed n r (visit b)
  CApp f x -> useAppIn packed (visit f) (visit x)
  CLet n r a b -> useLetRepIn packed n r (visit a) (visit b)
  CLetRec ds b -> useRecRepIn packed (L.map (\(n, r, a) -> (n, r, visit a)) ds) (visit b)
  CJoin kind j ps a b -> useJoinIn packed kind j ps (visit a) (visit b)
  CJoinRec kind ds b -> useJoinRecIn packed kind (L.map (\(j, ps, a) -> (j, ps, visit a)) ds) (visit b)
  CJump j xs -> useJumpIn packed j (L.map visit xs)
  CCase s mb r alts -> useCaseFullIn packed (visit s) mb r (L.map (\(CoreAlt pat b) -> (pat, visit b)) alts)
  _ -> indexLeaf packed term

indexLeaf packed term = case term of
  CVar n ->
    if packed
      then PackedUses term (oneUseBit (nameId n)) UseLeaf
      else IndexedUses term (IM.singleton (nameId n) (UseCount n 1)) UseLeaf
  _ -> if packed then PackedUses term UseNil UseLeaf else IndexedUses term IM.empty UseLeaf

-- Packed copies and cold representative replay both need complete counts.
-- Force one parent at a time, never the public lazy indexUses traversal.
indexBounded :: Bool -> Int -> CoreExpr -> UseTree
indexBounded packed fuel term =
  if fuel == 0
    then indexDeep packed term
    else forceUses (indexNode packed (indexBounded packed (fuel - 1)) term)

data IndexStep
  = IndexVisit CoreExpr (UseTree -> IndexStep)
  | IndexBuilt UseTree (UseTree -> IndexStep)
  | IndexDone UseTree

indexRows :: forall a b. (a -> CoreExpr) -> (a -> UseTree -> b) -> [a] -> ([b] -> IndexStep) -> IndexStep
indexRows rhs row items done =
  let loop rev rest = case rest of
        [] -> done (L.reverse rev)
        x : xs -> IndexVisit (rhs x) (\t -> let next = row x t : rev in seq next (loop next xs))
   in loop [] items

indexDeep :: Bool -> CoreExpr -> UseTree
indexDeep packed root =
  let step action = case action of
        IndexDone result -> result
        IndexBuilt result k -> seq (forceUses result) (step (k result))
        IndexVisit term k -> step (descend term k)
      descend term k = case term of
        CLam n r b -> IndexVisit b (\t -> IndexBuilt (useAbsRepIn packed n r t) k)
        CApp f x -> IndexVisit f (\a -> IndexVisit x (\b -> IndexBuilt (useAppIn packed a b) k))
        CLet n r v b -> IndexVisit v (\a -> IndexVisit b (\t -> IndexBuilt (useLetRepIn packed n r a t) k))
        CLetRec ds b ->
          indexRows
            (\(_, _, v) -> v)
            (\(n, r, _) t -> (n, r, t))
            ds
            (\xs -> IndexVisit b (\t -> IndexBuilt (useRecRepIn packed xs t) k))
        CJoin kind j ps v b -> IndexVisit v (\a -> IndexVisit b (\t -> IndexBuilt (useJoinIn packed kind j ps a t) k))
        CJoinRec kind ds b ->
          indexRows
            (\(_, _, v) -> v)
            (\(j, ps, _) t -> (j, ps, t))
            ds
            (\xs -> IndexVisit b (\t -> IndexBuilt (useJoinRecIn packed kind xs t) k))
        CJump j args -> indexRows L.id (\_ t -> t) args (\xs -> IndexBuilt (useJumpIn packed j xs) k)
        CCase s mb r alts ->
          IndexVisit s (\a -> indexRows (\(CoreAlt _ b) -> b) (\(CoreAlt pat _) t -> (pat, t)) alts (\xs -> IndexBuilt (useCaseFullIn packed a mb r xs) k))
        _ -> IndexBuilt (indexLeaf packed term) k
   in step (IndexVisit root IndexDone)

mapUseChildren :: (UseTree -> Fresh UseTree) -> UseTree -> Fresh UseTree
mapUseChildren f tree =
  case useChildren tree of
    UseLeaf -> freshPure tree
    UseAbs name rep body ->
      do
        result <- f body
        freshPure (useAbsRep name rep result)
    UseApp function argument ->
      do
        a <- f function
        b <- f argument
        freshPure (useApp a b)
    UseLet name rep value body ->
      do
        a <- f value
        b <- f body
        freshPure (useLetRep name rep a b)
    UseRec bindings body ->
      do
        values <-
          traverseFresh
            ( \(name, rep, value) ->
                do
                  result <- f value
                  freshPure (name, rep, result)
            )
            bindings
        result <- f body
        freshPure (useRecRep values result)
    UseCase subject mb rep alternatives ->
      do
        value <- f subject
        branches <-
          traverseFresh
            ( \(pattern, body) ->
                do
                  result <- f body
                  freshPure (pattern, result)
            )
            alternatives
        freshPure (useCaseFull value mb rep branches)
    UseJoin kind j params rhs body ->
      do
        r <- f rhs
        b <- f body
        freshPure (useJoin kind j params r b)
    UseJoinRec kind defs body ->
      do
        ds <-
          traverseFresh
            ( \(j, ps, rhs) ->
                do
                  result <- f rhs
                  freshPure (j, ps, result)
            )
            defs
        result <- f body
        freshPure (useJoinRec kind ds result)
    UseJump j args ->
      do
        as <- traverseFresh f args
        freshPure (useJump j as)

-- Capture-avoiding pure substitution for atomic values (`atom value`).
-- Uses a tail-recursive frame accumulator for `UseLet` spines so deep chains
-- stay O(1) in stack space. Returns `Nothing` if substituting `CVar target`
-- would be captured by an inner binder; callers fall back to keeping the let.
substituteAtomUsedIn True name value tree =
  case editUnder KeepEdits 128 [] (AtomEdit name value) tree of
    (_, CapturedEdit) -> Nothing
    (result, _) -> Just result
substituteAtomUsedIn False name value tree = substituteAtomUsed name value tree

substituteAtomUsed :: XName -> CoreExpr -> UseTree -> Maybe UseTree
substituteAtomUsed name value rootTree =
  let captures = case value of
        CVar target -> \b -> nameId target == nameId b
        _ -> \_ -> False
      rebuildLets acc frames =
        seq
          (countIndex acc)
          ( case frames of
              [] -> acc
              (n, rep, r) : rest ->
                let next = useLetRep n rep r acc
                 in seq (countIndex next) (rebuildLets next rest)
          )
      peelLets revLets cur =
        seq
          revLets
          ( if L.not (usesName name cur)
              then Just (rebuildLets cur revLets)
              else case useChildren cur of
                UseLet bound rep rhs body ->
                  case go rhs of
                    Nothing -> Nothing
                    Just r ->
                      if eqName name bound
                        then Just (rebuildLets (useLetRep bound rep r body) revLets)
                        else
                          if captures bound && usesName name body
                            then Nothing
                            else peelLets ((bound, rep, r) : revLets) body
                _ ->
                  case go cur of
                    Nothing -> Nothing
                    Just res -> Just (rebuildLets res revLets)
          )
      goRec rev xs = case xs of
        [] -> Just (L.reverse rev)
        (n, rep, rhs) : rest ->
          case go rhs of
            Nothing -> Nothing
            Just r -> goRec ((n, rep, r) : rev) rest
      goAlts rev xs = case xs of
        [] -> Just (L.reverse rev)
        (pat, body) : rest ->
          if L.any (eqName name) (X.patternNames pat)
            then goAlts ((pat, body) : rev) rest
            else
              if L.any captures (X.patternNames pat) && usesName name body
                then Nothing
                else case go body of
                  Nothing -> Nothing
                  Just b -> goAlts ((pat, b) : rev) rest
      goDefs rev xs = case xs of
        [] -> Just (L.reverse rev)
        (j, ps, rhs) : rest ->
          if L.any (\(_, p) -> eqName name p) ps
            then goDefs ((j, ps, rhs) : rev) rest
            else
              if L.any (\(_, p) -> captures p) ps && usesName name rhs
                then Nothing
                else case go rhs of
                  Nothing -> Nothing
                  Just r -> goDefs ((j, ps, r) : rev) rest
      goArgs rev xs = case xs of
        [] -> Just (L.reverse rev)
        a : rest ->
          case go a of
            Nothing -> Nothing
            Just a' -> goArgs (a' : rev) rest
      go tree =
        if L.not (usesName name tree)
          then Just tree
          else case useChildren tree of
            UseLeaf ->
              case useTerm tree of
                CVar actual -> if eqName name actual then Just (indexUses value) else Just tree
                _ -> Just tree
            UseAbs bound rep body ->
              if eqName name bound
                then Just tree
                else
                  if captures bound && usesName name body
                    then Nothing
                    else case go body of
                      Nothing -> Nothing
                      Just b -> Just (useAbsRep bound rep b)
            UseApp function argument ->
              case go function of
                Nothing -> Nothing
                Just a -> case go argument of
                  Nothing -> Nothing
                  Just b -> Just (useApp a b)
            UseLet _ _ _ _ -> peelLets [] tree
            UseRec bindings body ->
              if L.any (\(n, _, _) -> eqName name n) bindings
                then Just tree
                else
                  if L.any (\(n, _, _) -> captures n) bindings
                    then Nothing
                    else case goRec [] bindings of
                      Nothing -> Nothing
                      Just values -> case go body of
                        Nothing -> Nothing
                        Just b -> Just (useRecRep values b)
            UseCase subject mb rep alternatives ->
              case go subject of
                Nothing -> Nothing
                Just s ->
                  let mbShadows = case mb of Nothing -> False; Just n -> eqName name n
                      mbCaptures = case mb of Nothing -> False; Just n -> captures n
                   in if mbShadows
                        then Just (useCaseFull s mb rep alternatives)
                        else
                          if mbCaptures
                            && L.any
                              (\(pat, b) -> L.not (L.any (eqName name) (X.patternNames pat)) && usesName name b)
                              alternatives
                            then Nothing
                            else case goAlts [] alternatives of
                              Nothing -> Nothing
                              Just branches -> Just (useCaseFull s mb rep branches)
            UseJoin kind j params rhs body ->
              let rhsRes =
                    if L.any (\(_, p) -> eqName name p) params
                      then Just rhs
                      else
                        if L.any (\(_, p) -> captures p) params && usesName name rhs
                          then Nothing
                          else go rhs
               in case rhsRes of
                    Nothing -> Nothing
                    Just r ->
                      if eqName name j
                        then Just (useJoin kind j params r body)
                        else
                          if captures j && usesName name body
                            then Nothing
                            else case go body of
                              Nothing -> Nothing
                              Just b -> Just (useJoin kind j params r b)
            UseJoinRec kind defs body ->
              if L.any (\(j, _, _) -> eqName name j) defs
                then Just tree
                else
                  if L.any (\(j, _, _) -> captures j) defs
                    then Nothing
                    else case goDefs [] defs of
                      Nothing -> Nothing
                      Just ds -> case go body of
                        Nothing -> Nothing
                        Just b -> Just (useJoinRec kind ds b)
            UseJump j args ->
              case goArgs [] args of
                Nothing -> Nothing
                Just as -> Just (useJump j as)
   in go rootTree

-- Contract a binding whose RHS is dead or atomic without consuming Fresh IDs.
-- Falls back to retaining the let if substituting `CVar target` would capture.
-- Propagate `blocked` from a renamed binder to its target variable.
contractAtomLetWithBlocked :: IntSet -> XName -> RuntimeRep -> UseTree -> UseTree -> (UseTree, IntSet)
contractAtomLetWithBlocked = contractAtomLetWithBlockedIn False

contractAtomLetWithBlockedIn packed blocked name rep value body =
  if useCount name body == 0
    then (body, blocked)
    else
      let term = useTerm value
       in if atom term
            then case substituteAtomUsedIn packed name term body of
              Nothing -> (useLetRepIn packed name rep value body, blocked)
              Just substituted ->
                let blk1 =
                      if IS.member (nameId name) blocked
                        then case term of
                          CVar target -> IS.insert (nameId target) blocked
                          _ -> blocked
                        else blocked
                 in (substituted, blk1)
            else (useLetRepIn packed name rep value body, blocked)

sameListLength :: forall a b. [a] -> [b] -> Bool
sameListLength xs ys = case (xs, ys) of
  ([], []) -> True
  (_ : xs', _ : ys') -> sameListLength xs' ys'
  _ -> False

contractSubstApp :: IntSet -> UseTree -> UseTree -> (UseTree, IntSet)
contractSubstApp = contractSubstAppIn False

contractSubstAppIn packed blocked a b =
  case useChildren a of
    UseAbs param rep body ->
      if useCount param body == 0
        then (body, blocked)
        else
          if atom (useTerm b)
            then contractAtomLetWithBlockedIn packed blocked param rep b body
            else (useAppIn packed a b, blocked)
    _ -> (useAppIn packed a b, blocked)

-- Inspect the shape before deciding to retain the newly built case.
seqUseCase packed mb branches tree =
  if packed
    then case (mb, branches) of
      (Nothing, [(XDefaultPattern Nothing, _)]) -> Just ()
      _ -> Nothing
    else case IR.isSeqCore (useTerm tree) of Just _ -> Just (); Nothing -> Nothing

contractSubstCase :: IntSet -> UseTree -> Maybe XName -> RuntimeRep -> [(XPattern, UseTree)] -> (UseTree, IntSet)
contractSubstCase = contractSubstCaseIn False

contractSubstCaseIn packed blocked s mb rep branches =
  let rebuilt = useCaseFullIn packed s mb rep branches
   in case useApplications [] s of
        (hd, _) -> case useTerm hd of
          CCon _ -> case seqUseCase packed mb branches rebuilt of
            Just _ -> (rebuilt, blocked)
            Nothing ->
              let guardBlocked = case mb of
                    Nothing -> False
                    Just name -> IS.member (nameId name) blocked && L.any (\(pat, _) -> L.not (L.null (X.patternNames pat))) branches
               in if guardBlocked
                    then (rebuilt, blocked)
                    else case selectKnownConstructorWithMbBlockedIn packed blocked s mb branches of
                      Just res -> res
                      Nothing -> (rebuilt, blocked)
          _ -> (rebuilt, blocked)

-- Explicit exit-frame worklist for CoreExpr free-ID collection: matches
-- UseTree's left-to-right evaluation order and dead-binder laziness (never
-- forces a binder ID once the inner free-ID set is empty) in O(1) C stack.
data CoreFreeWork
  = CFEval CoreExpr
  | CFArgs [CoreExpr]
  | CFBindings [(XName, RuntimeRep, CoreExpr)]
  | CFAlts [CoreAlt]
  | CFJoinDefs [(XName, [(RuntimeRep, XName)], CoreExpr)]
  | CFEnterLetBody XName CoreExpr
  | CFEnterCaseAlts (Maybe XName) [CoreAlt]
  | CFEnterJoinBody XName CoreExpr
  | CFMerge IntSet
  | CFDropOne XName
  | CFDropMany [XName]
  | CFDropParams [(RuntimeRep, XName)]
  | CFDropBindings [(XName, RuntimeRep, CoreExpr)]
  | CFDropJoinDefs [(XName, [(RuntimeRep, XName)], CoreExpr)]

coreFreeIdsStrict :: CoreExpr -> IntSet
coreFreeIdsStrict root =
  let pushMerge acc rest = if IS.null acc then rest else CFMerge acc : rest
      dropOne s nm = if IS.null s then s else IS.delete (nameId nm) s
      dropParam s p = if IS.null s then s else IS.delete (nameId (L.snd p)) s
      dropBinding s b = if IS.null s then s else case b of (n, _, _) -> IS.delete (nameId n) s
      dropJoinDef s d = if IS.null s then s else case d of (j, _, _) -> IS.delete (nameId j) s
      resume acc stack =
        seq
          acc
          ( case stack of
              [] -> acc
              work : rest -> case work of
                CFEval cur -> walk acc cur rest
                CFArgs args -> case args of
                  [] -> resume acc rest
                  a : more -> walk acc a (CFArgs more : rest)
                CFBindings ds -> case ds of
                  [] -> resume acc rest
                  (_, _, rhs) : more -> walk acc rhs (CFBindings more : rest)
                CFAlts alts -> case alts of
                  [] -> resume acc rest
                  CoreAlt pat b : more ->
                    let rest1 = pushMerge acc (CFAlts more : rest)
                        pNames = X.patternNames pat
                     in case pNames of
                          [] -> seq rest1 (walk IS.empty b rest1)
                          _ : _ -> seq rest1 (walk IS.empty b (CFDropMany pNames : rest1))
                CFJoinDefs defs -> case defs of
                  [] -> resume acc rest
                  (_, ps, rhs) : more ->
                    let rest1 = pushMerge acc (CFJoinDefs more : rest)
                     in case ps of
                          [] -> seq rest1 (walk IS.empty rhs rest1)
                          _ : _ -> seq rest1 (walk IS.empty rhs (CFDropParams ps : rest1))
                CFEnterLetBody bound body ->
                  let rest1 = pushMerge acc rest
                   in seq rest1 (walk IS.empty body (CFDropOne bound : rest1))
                CFEnterCaseAlts mb alts ->
                  let rest1 = pushMerge acc rest
                      rest2 = case mb of Nothing -> rest1; Just m -> CFDropOne m : rest1
                   in seq rest1 (seq rest2 (resume IS.empty (CFAlts alts : rest2)))
                CFEnterJoinBody j body ->
                  let rest1 = pushMerge acc rest
                   in seq rest1 (walk IS.empty body (CFDropOne j : rest1))
                CFMerge saved -> resume (IS.union saved acc) rest
                CFDropOne nm -> resume (dropOne acc nm) rest
                CFDropMany names -> resume (L.foldlStrict dropOne acc names) rest
                CFDropParams ps -> resume (L.foldlStrict dropParam acc ps) rest
                CFDropBindings ds -> resume (L.foldlStrict dropBinding acc ds) rest
                CFDropJoinDefs defs -> resume (L.foldlStrict dropJoinDef acc defs) rest
          )
      walk acc cur rest =
        seq
          acc
          ( case cur of
              CVar n -> resume (IS.insert (nameId n) acc) rest
              CLam bound _ body ->
                let rest1 = pushMerge acc rest
                 in seq rest1 (walk IS.empty body (CFDropOne bound : rest1))
              CApp fn arg -> walk acc fn (CFEval arg : rest)
              CLet bound _ rhs body ->
                let rest1 = pushMerge acc rest
                 in seq rest1 (walk IS.empty rhs (CFEnterLetBody bound body : rest1))
              CLetRec bindings body ->
                let rest1 = pushMerge acc rest
                 in case bindings of
                      [] -> seq rest1 (walk IS.empty body rest1)
                      (_, _, _) : _ -> seq rest1 (walk IS.empty body (CFBindings bindings : CFDropBindings bindings : rest1))
              CCase subject mb _ alts ->
                let rest1 = pushMerge acc rest
                 in seq rest1 (walk IS.empty subject (CFEnterCaseAlts mb alts : rest1))
              CJoin _ j params rhs body ->
                let rest1 = pushMerge acc rest
                 in case params of
                      [] -> seq rest1 (walk IS.empty rhs (CFEnterJoinBody j body : rest1))
                      _ : _ -> seq rest1 (walk IS.empty rhs (CFDropParams params : CFEnterJoinBody j body : rest1))
              CJoinRec _ defs body ->
                let rest1 = pushMerge acc rest
                 in case defs of
                      [] -> seq rest1 (walk IS.empty body rest1)
                      (_, _, _) : _ -> seq rest1 (walk IS.empty body (CFJoinDefs defs : CFDropJoinDefs defs : rest1))
              CJump j args -> case args of
                [] -> resume (IS.insert (nameId j) acc) rest
                _ : _ -> resume (IS.insert (nameId j) acc) (CFArgs args : rest)
              _ -> resume acc rest
          )
   in walk IS.empty root []

freeIdsHas :: XName -> IntSet -> Bool
freeIdsHas name ids = L.not (IS.null ids) && IS.member (nameId name) ids

coreApplications :: [CoreExpr] -> CoreExpr -> (CoreExpr, [CoreExpr])
coreApplications args expr = case expr of
  CApp fn arg -> coreApplications (arg : args) fn
  _ -> (expr, args)

-- Capture-avoiding pure substitution for atomic values on CoreExpr,
-- isomorphic to `substituteAtomUsed` with O(1) stack on CLet spines.
substituteAtomCore :: XName -> CoreExpr -> CoreExpr -> Maybe CoreExpr
substituteAtomCore name value rootTree =
  let captures = case value of
        CVar target -> \b -> nameId target == nameId b
        _ -> \_ -> False
      rebuildCoreLets acc frames =
        seq
          acc
          ( case frames of
              [] -> acc
              (n, rep, r) : rest ->
                let next = CLet n rep r acc
                 in seq next (rebuildCoreLets next rest)
          )
      peelLets revLets cur =
        seq
          revLets
          ( case cur of
              CLet bound rep rhs body ->
                case go rhs of
                  Nothing -> Nothing
                  Just r ->
                    if eqName name bound
                      then Just (rebuildCoreLets (CLet bound rep r body) revLets)
                      else
                        if captures bound
                          then
                            if freeIdsHas name (coreFreeIdsStrict body)
                              then Nothing
                              else Just (rebuildCoreLets (CLet bound rep r body) revLets)
                          else peelLets ((bound, rep, r) : revLets) body
              _ ->
                case go cur of
                  Nothing -> Nothing
                  Just res -> Just (rebuildCoreLets res revLets)
          )
      goRec rev xs = case xs of
        [] -> Just (L.reverse rev)
        (n, rep, rhs) : rest ->
          case go rhs of
            Nothing -> Nothing
            Just r -> goRec ((n, rep, r) : rev) rest
      goAlts rev xs = case xs of
        [] -> Just (L.reverse rev)
        CoreAlt pat body : rest ->
          if L.any (eqName name) (X.patternNames pat)
            then goAlts (CoreAlt pat body : rev) rest
            else
              if L.any captures (X.patternNames pat)
                then
                  if freeIdsHas name (coreFreeIdsStrict body)
                    then Nothing
                    else goAlts (CoreAlt pat body : rev) rest
                else case go body of
                  Nothing -> Nothing
                  Just b -> goAlts (CoreAlt pat b : rev) rest
      goDefs rev xs = case xs of
        [] -> Just (L.reverse rev)
        (j, ps, rhs) : rest ->
          if L.any (\(_, p) -> eqName name p) ps
            then goDefs ((j, ps, rhs) : rev) rest
            else
              if L.any (\(_, p) -> captures p) ps
                then
                  if freeIdsHas name (coreFreeIdsStrict rhs)
                    then Nothing
                    else goDefs ((j, ps, rhs) : rev) rest
                else case go rhs of
                  Nothing -> Nothing
                  Just r -> goDefs ((j, ps, r) : rev) rest
      goArgs rev xs = case xs of
        [] -> Just (L.reverse rev)
        a : rest ->
          case go a of
            Nothing -> Nothing
            Just a' -> goArgs (a' : rev) rest
      go tree = case tree of
        CVar actual -> if eqName name actual then Just value else Just tree
        CLam bound rep body ->
          if eqName name bound
            then Just tree
            else
              if captures bound
                then
                  if freeIdsHas name (coreFreeIdsStrict body)
                    then Nothing
                    else Just tree
                else case go body of
                  Nothing -> Nothing
                  Just b -> Just (CLam bound rep b)
        CApp function argument ->
          case go function of
            Nothing -> Nothing
            Just a -> case go argument of
              Nothing -> Nothing
              Just b -> Just (CApp a b)
        CLet _ _ _ _ -> peelLets [] tree
        CLetRec bindings body ->
          if L.any (\(n, _, _) -> eqName name n) bindings
            then Just tree
            else
              if L.any (\(n, _, _) -> captures n) bindings
                then
                  if freeIdsHas name (coreFreeIdsStrict tree)
                    then Nothing
                    else Just tree
                else case goRec [] bindings of
                  Nothing -> Nothing
                  Just values -> case go body of
                    Nothing -> Nothing
                    Just b -> Just (CLetRec values b)
        CCase subject mb rep alternatives ->
          case go subject of
            Nothing -> Nothing
            Just s ->
              let mbShadows = case mb of Nothing -> False; Just n -> eqName name n
                  mbCaptures = case mb of Nothing -> False; Just n -> captures n
               in if mbShadows
                    then Just (CCase s mb rep alternatives)
                    else
                      if mbCaptures
                        then
                          if L.any
                            (\(CoreAlt pat b) -> L.not (L.any (eqName name) (X.patternNames pat)) && freeIdsHas name (coreFreeIdsStrict b))
                            alternatives
                            then Nothing
                            else Just (CCase s mb rep alternatives)
                        else case goAlts [] alternatives of
                          Nothing -> Nothing
                          Just branches -> Just (CCase s mb rep branches)
        CJoin kind j params rhs body ->
          let rhsRes =
                if L.any (\(_, p) -> eqName name p) params
                  then Just rhs
                  else
                    if L.any (\(_, p) -> captures p) params
                      then
                        if freeIdsHas name (coreFreeIdsStrict rhs)
                          then Nothing
                          else Just rhs
                      else go rhs
           in case rhsRes of
                Nothing -> Nothing
                Just r ->
                  if eqName name j
                    then Just (CJoin kind j params r body)
                    else
                      if captures j
                        then
                          if freeIdsHas name (coreFreeIdsStrict body)
                            then Nothing
                            else Just (CJoin kind j params r body)
                        else case go body of
                          Nothing -> Nothing
                          Just b -> Just (CJoin kind j params r b)
        CJoinRec kind defs body ->
          if L.any (\(j, _, _) -> eqName name j) defs
            then Just tree
            else
              if L.any (\(j, _, _) -> captures j) defs
                then
                  if freeIdsHas name (coreFreeIdsStrict tree)
                    then Nothing
                    else Just tree
                else case goDefs [] defs of
                  Nothing -> Nothing
                  Just ds -> case go body of
                    Nothing -> Nothing
                    Just b -> Just (CJoinRec kind ds b)
        CJump j args ->
          case goArgs [] args of
            Nothing -> Nothing
            Just as -> Just (CJump j as)
        _ -> Just tree
   in go rootTree

contractLiveAtomCoreLetWithBlocked :: IntSet -> XName -> RuntimeRep -> CoreExpr -> CoreExpr -> (CoreExpr, IntSet)
contractLiveAtomCoreLetWithBlocked blocked name rep value body =
  if atom value
    then case substituteAtomCore name value body of
      Nothing -> (CLet name rep value body, blocked)
      Just substituted ->
        let blk1 =
              if IS.member (nameId name) blocked
                then case value of
                  CVar target -> IS.insert (nameId target) blocked
                  _ -> blocked
                else blocked
         in (substituted, blk1)
    else (CLet name rep value body, blocked)

contractAtomCoreLetWithBlocked :: IntSet -> XName -> RuntimeRep -> CoreExpr -> CoreExpr -> (CoreExpr, IntSet)
contractAtomCoreLetWithBlocked blocked name rep value body =
  if L.not (freeIdsHas name (coreFreeIdsStrict body))
    then (body, blocked)
    else contractLiveAtomCoreLetWithBlocked blocked name rep value body

contractSubstCoreApp :: IntSet -> CoreExpr -> CoreExpr -> (CoreExpr, IntSet)
contractSubstCoreApp blocked a b =
  case a of
    CLam param rep body ->
      if L.not (freeIdsHas param (coreFreeIdsStrict body))
        then (body, blocked)
        else
          if atom b
            then contractLiveAtomCoreLetWithBlocked blocked param rep b body
            else (CApp a b, blocked)
    _ -> (CApp a b, blocked)

selectKnownConstructorCoreWithMbBlocked ::
  IntSet -> CoreExpr -> String -> [CoreExpr] -> Maybe XName -> [CoreAlt] -> Maybe (CoreExpr, IntSet)
selectKnownConstructorCoreWithMbBlocked blocked subject constructor arguments mb branches =
  let go alts = case alts of
        [] -> Nothing
        CoreAlt pattern body : rest ->
          case pattern of
            XConstructorPattern name fields ->
              if eqString constructor name && sameListLength fields arguments
                then case (mb, fields, arguments) of
                  (Nothing, [], []) -> Just (body, blocked)
                  (Nothing, [Nothing], [_]) -> Just (body, blocked)
                  (Nothing, [Just f1], [a1]) ->
                    Just (contractAtomCoreLetWithBlocked blocked f1 RepPtr a1 body)
                  (Nothing, [Nothing, Nothing], [_, _]) -> Just (body, blocked)
                  (Nothing, [Just f1, Nothing], [a1, _]) ->
                    Just (contractAtomCoreLetWithBlocked blocked f1 RepPtr a1 body)
                  (Nothing, [Nothing, Just f2], [_, a2]) ->
                    Just (contractAtomCoreLetWithBlocked blocked f2 RepPtr a2 body)
                  (Nothing, [Just f1, Just f2], [a1, a2]) ->
                    if nameId f1 == nameId f2
                      then Nothing
                      else
                        let bodyFree = coreFreeIdsStrict body
                         in if L.not (freeIdsHas f2 bodyFree)
                              then
                                if L.not (freeIdsHas f1 bodyFree)
                                  then Just (body, blocked)
                                  else Just (contractLiveAtomCoreLetWithBlocked blocked f1 RepPtr a1 body)
                              else
                                if freeIdsHas f1 (coreFreeIdsStrict a2)
                                  then Nothing
                                  else
                                    let (acc1, blk1) = contractLiveAtomCoreLetWithBlocked blocked f2 RepPtr a2 body
                                     in Just (contractAtomCoreLetWithBlocked blk1 f1 RepPtr a1 acc1)
                  _ ->
                    let bodyFree = coreFreeIdsStrict body
                        mbLive = case mb of Nothing -> False; Just m -> freeIdsHas m bodyFree
                        initBound = case mb of Nothing -> IS.empty; Just m -> IS.singleton (nameId m)
                        foldRev acc blk pairs =
                          seq
                            acc
                            ( seq
                                blk
                                ( case pairs of
                                    [] ->
                                      if mbLive
                                        then case mb of
                                          Nothing -> Just (acc, blk)
                                          Just m -> Just (contractLiveAtomCoreLetWithBlocked blk m RepPtr subject acc)
                                        else Just (acc, blk)
                                    (fn, arg) : more ->
                                      case contractLiveAtomCoreLetWithBlocked blk fn RepPtr arg acc of
                                        (nextAcc, blk1) -> foldRev nextAcc blk1 more
                                )
                            )
                        scan bound revPairs fs as =
                          seq
                            bound
                            ( seq
                                revPairs
                                ( case (fs, as) of
                                    ([], []) -> foldRev body blocked revPairs
                                    (Nothing : fs', _ : as') -> scan bound revPairs fs' as'
                                    (Just fn : fs', arg : as') ->
                                      let fid = nameId fn
                                       in if IS.member fid bound
                                            then Nothing
                                            else
                                              let fnLive = IS.member fid bodyFree
                                                  bound' = IS.insert fid bound
                                               in if L.not fnLive
                                                    then scan bound' revPairs fs' as'
                                                    else
                                                      if (L.not (IS.null bound) && L.not (IS.disjoint bound (coreFreeIdsStrict arg)))
                                                        || (mbLive && L.not (atom arg))
                                                        then Nothing
                                                        else scan bound' ((fn, arg) : revPairs) fs' as'
                                    _ -> Nothing
                                )
                            )
                     in scan initBound [] fields arguments
                else go rest
            XDefaultPattern optional ->
              let bodyFree = coreFreeIdsStrict body
                  mbLive = case mb of Nothing -> False; Just m -> freeIdsHas m bodyFree
                  optLive = case optional of Nothing -> False; Just d -> freeIdsHas d bodyFree
                  dupOrCaptured = case (mb, optional) of
                    (Just m, Just d) -> nameId m == nameId d || (optLive && freeIdsHas m (coreFreeIdsStrict subject))
                    _ -> False
               in if dupOrCaptured || (mbLive && optLive && L.not (atom subject))
                    then Nothing
                    else
                      let (acc1, blk1) =
                            if optLive
                              then case optional of
                                Nothing -> (body, blocked)
                                Just d -> contractLiveAtomCoreLetWithBlocked blocked d RepPtr subject body
                              else (body, blocked)
                          (acc2, blk2) =
                            if mbLive
                              then case mb of
                                Nothing -> (acc1, blk1)
                                Just m -> contractLiveAtomCoreLetWithBlocked blk1 m RepPtr subject acc1
                              else (acc1, blk1)
                       in Just (acc2, blk2)
   in go branches

contractSubstCoreCase :: IntSet -> CoreExpr -> Maybe XName -> RuntimeRep -> [CoreAlt] -> (CoreExpr, IntSet)
contractSubstCoreCase blocked s mb rep branches =
  let rebuilt = CCase s mb rep branches
   in case coreApplications [] s of
        (CCon constructor, arguments) -> case IR.isSeqCore rebuilt of
          Just _ -> (rebuilt, blocked)
          Nothing ->
            let guardBlocked = case mb of
                  Nothing -> False
                  Just name -> IS.member (nameId name) blocked && L.any (\(CoreAlt pat _) -> L.not (L.null (X.patternNames pat))) branches
             in if guardBlocked
                  then (rebuilt, blocked)
                  else case selectKnownConstructorCoreWithMbBlocked blocked s constructor arguments mb branches of
                    Just res -> res
                    Nothing -> (rebuilt, blocked)
        _ -> (rebuilt, blocked)

substituteUsed :: XName -> CoreExpr -> UseTree -> Fresh UseTree
substituteUsed = substituteUsedFor False

substituteUsedForIn True checked name value tree =
  Fresh
    ( \seed -> case editCopy checked IS.empty name value tree seed of
        ((result, _), end) -> (result, end)
    )
substituteUsedForIn False checked name value tree = substituteUsedFor checked name value tree

substituteUsedFor :: Bool -> XName -> CoreExpr -> UseTree -> Fresh UseTree
substituteUsedFor checked name value tree =
  if L.not (usesName name tree)
    then freshPure tree
    else case useChildren tree of
      UseLeaf ->
        case useTerm tree of
          CVar actual ->
            if eqName name actual
              then do
                copied <- copyInt IM.empty value
                freshPure (indexUses copied)
              else freshPure tree
          _ -> freshPure tree
      UseAbs bound rep body ->
        if eqName name bound
          then freshPure tree
          else do
            b <- substituteUsedFor checked name value body
            freshPure (useAbsRep bound rep b)
      UseApp function argument ->
        do
          a <- substituteUsedFor checked name value function
          b <- substituteUsedFor checked name value argument
          if checked
            then freshPure (L.fst (contractSubstApp IS.empty a b))
            else freshPure (useApp a b)
      UseLet bound rep rhs body ->
        do
          r <- substituteUsedFor checked name value rhs
          b <- if eqName name bound then freshPure body else substituteUsedFor checked name value body
          freshPure (useLetRep bound rep r b)
      UseRec bindings body ->
        if L.any (\(n, _, _) -> eqName name n) bindings
          then freshPure tree
          else do
            values <-
              traverseFresh
                ( \(n, rep, rhs) ->
                    do
                      r <- substituteUsedFor checked name value rhs
                      freshPure (n, rep, r)
                )
                bindings
            b <- substituteUsedFor checked name value body
            freshPure (useRecRep values b)
      UseCase subject mb rep alternatives ->
        do
          s <- substituteUsedFor checked name value subject
          let mbShadows = case mb of Nothing -> False; Just n -> eqName name n
          branches <-
            if mbShadows
              then freshPure alternatives
              else
                traverseFresh
                  ( \(pat, body) ->
                      if L.any (eqName name) (X.patternNames pat)
                        then freshPure (pat, body)
                        else do
                          b <- substituteUsedFor checked name value body
                          freshPure (pat, b)
                  )
                  alternatives
          if checked
            then freshPure (L.fst (contractSubstCase IS.empty s mb rep branches))
            else freshPure (useCaseFull s mb rep branches)
      UseJoin kind j params rhs body ->
        do
          r <-
            if L.any (\(_, p) -> eqName name p) params
              then freshPure rhs
              else substituteUsedFor checked name value rhs
          b <- if eqName name j then freshPure body else substituteUsedFor checked name value body
          freshPure (useJoin kind j params r b)
      UseJoinRec kind defs body ->
        if L.any (\(j, _, _) -> eqName name j) defs
          then freshPure tree
          else do
            ds <-
              traverseFresh
                ( \(j, ps, rhs) ->
                    if L.any (\(_, p) -> eqName name p) ps
                      then freshPure (j, ps, rhs)
                      else do
                        r <- substituteUsedFor checked name value rhs
                        freshPure (j, ps, r)
                )
                defs
            b <- substituteUsedFor checked name value body
            freshPure (useJoinRec kind ds b)
      UseJump j args ->
        do
          as <- traverseFresh (substituteUsedFor checked name value) args
          freshPure (useJump j as)

useApplications :: [UseTree] -> UseTree -> (UseTree, [UseTree])
useApplications arguments tree =
  case useChildren tree of
    UseApp function argument -> useApplications (argument : arguments) function
    _ -> (tree, arguments)

useMaybeLet :: Maybe XName -> UseTree -> UseTree -> UseTree
useMaybeLet optional value body =
  case optional of
    Nothing -> body
    Just name -> useLet name value body

selectUseConstructor :: String -> [UseTree] -> [(XPattern, UseTree)] -> Maybe UseTree
selectUseConstructor constructor arguments branches =
  case branches of
    [] -> Nothing
    (pattern, body) : rest ->
      case pattern of
        XConstructorPattern name fields ->
          if eqString constructor name && sameListLength fields arguments
            then
              let revZip acc fs as =
                    seq
                      acc
                      ( case (fs, as) of
                          ([], []) -> acc
                          (f : fs', a : as') -> revZip ((f, a) : acc) fs' as'
                          _ -> acc
                      )
                  foldRev acc pairs =
                    seq
                      (countIndex acc)
                      ( case pairs of
                          [] -> acc
                          (optional, value) : more -> foldRev (useMaybeLet optional value acc) more
                      )
               in Just (foldRev body (revZip [] fields arguments))
            else selectUseConstructor constructor arguments rest
        XDefaultPattern optional ->
          let appRev acc args =
                seq
                  (countIndex acc)
                  ( case args of
                      [] -> acc
                      a : more -> appRev (useApp acc a) more
                  )
           in Just (useMaybeLet optional (appRev (indexUses (CCon constructor)) arguments) body)

selectKnownConstructor :: UseTree -> [(XPattern, UseTree)] -> Maybe UseTree
selectKnownConstructor subject branches = case useApplications [] subject of
  (hd, arguments) -> case useTerm hd of
    CCon constructor -> selectUseConstructor constructor arguments branches
    _ -> Nothing

selectKnownConstructorWithMb :: UseTree -> Maybe XName -> [(XPattern, UseTree)] -> Maybe UseTree
selectKnownConstructorWithMb subject mb branches =
  fmap (useMaybeLet mb subject) (selectKnownConstructor subject branches)

selectKnownConstructorWithMbBlocked :: IntSet -> UseTree -> Maybe XName -> [(XPattern, UseTree)] -> Maybe (UseTree, IntSet)
selectKnownConstructorWithMbBlocked = selectKnownConstructorWithMbBlockedIn False

selectKnownConstructorWithMbBlockedIn packed blocked subject mb branches =
  case useApplications [] subject of
    (hd, arguments) -> case useTerm hd of
      CCon constructor ->
        let go alts = case alts of
              [] -> Nothing
              (pattern, body) : rest ->
                case pattern of
                  XConstructorPattern name fields ->
                    if eqString constructor name && sameListLength fields arguments
                      then case (mb, fields, arguments) of
                        (Nothing, [], []) -> Just (body, blocked)
                        (Nothing, [Nothing], [_]) -> Just (body, blocked)
                        (Nothing, [Just f1], [a1]) ->
                          Just (contractAtomLetWithBlockedIn packed blocked f1 RepPtr a1 body)
                        (Nothing, [Nothing, Nothing], [_, _]) -> Just (body, blocked)
                        (Nothing, [Just f1, Nothing], [a1, _]) ->
                          Just (contractAtomLetWithBlockedIn packed blocked f1 RepPtr a1 body)
                        (Nothing, [Nothing, Just f2], [_, a2]) ->
                          Just (contractAtomLetWithBlockedIn packed blocked f2 RepPtr a2 body)
                        (Nothing, [Just f1, Just f2], [a1, a2]) ->
                          if nameId f1 == nameId f2
                            then Nothing
                            else
                              if useCount f2 body == 0
                                then Just (contractAtomLetWithBlockedIn packed blocked f1 RepPtr a1 body)
                                else
                                  if memberUseId (nameId f1) a2
                                    then Nothing
                                    else
                                      let (acc1, blk1) = contractAtomLetWithBlockedIn packed blocked f2 RepPtr a2 body
                                       in Just (contractAtomLetWithBlockedIn packed blk1 f1 RepPtr a1 acc1)
                        _ ->
                          -- Share one legacy conversion across all fields.
                          let bodyCounts = countIndex body
                              bodyHas k = case body of
                                PackedUses _ bits _ -> memberUseBit k bits
                                _ -> IM.member k bodyCounts
                              readyBody = case body of
                                PackedUses _ _ _ -> body
                                _ -> seq bodyCounts body
                              mbLive = case mb of Nothing -> False; Just m -> bodyHas (nameId m)
                              initBound = case mb of Nothing -> IM.empty; Just m -> IM.singleton (nameId m) ()
                              foldRev acc blk pairs =
                                seq
                                  blk
                                  ( case pairs of
                                      [] ->
                                        if mbLive
                                          then case mb of
                                            Nothing -> Just (acc, blk)
                                            Just m -> Just (contractAtomLetWithBlockedIn packed blk m RepPtr subject acc)
                                          else Just (acc, blk)
                                      (fn, arg) : more ->
                                        case contractAtomLetWithBlockedIn packed blk fn RepPtr arg acc of
                                          (nextAcc, blk1) -> seq (forceUses nextAcc) (foldRev nextAcc blk1 more)
                                  )
                              scan bound revPairs fs as =
                                seq
                                  bound
                                  ( seq
                                      revPairs
                                      ( case (fs, as) of
                                          ([], []) -> seq readyBody (foldRev body blocked revPairs)
                                          (Nothing : fs', _ : as') -> scan bound revPairs fs' as'
                                          (Just fn : fs', arg : as') ->
                                            let fid = nameId fn
                                             in if IM.member fid bound
                                                  then Nothing
                                                  else
                                                    let fnLive = bodyHas fid
                                                        bound' = IM.insert fid () bound
                                                     in if L.not fnLive
                                                          then scan bound' revPairs fs' as'
                                                          else
                                                            if (L.not (IM.null bound) && L.not (disjointUses bound arg))
                                                              || (mbLive && L.not (atom (useTerm arg)))
                                                              then Nothing
                                                              else scan bound' ((fn, arg) : revPairs) fs' as'
                                          _ -> Nothing
                                      )
                                  )
                           in scan initBound [] fields arguments
                      else go rest
                  XDefaultPattern optional ->
                    let bodyCounts = countIndex body
                        bodyHas k = case body of
                          PackedUses _ bits _ -> memberUseBit k bits
                          _ -> IM.member k bodyCounts
                        mbLive = case mb of Nothing -> False; Just m -> bodyHas (nameId m)
                        optLive = case optional of Nothing -> False; Just d -> bodyHas (nameId d)
                        dupOrCaptured = case (mb, optional) of
                          (Just m, Just d) -> nameId m == nameId d || (optLive && memberUseId (nameId m) subject)
                          _ -> False
                     in if dupOrCaptured || (mbLive && optLive && L.not (atom (useTerm subject)))
                          then Nothing
                          else
                            let (acc1, blk1) =
                                  if optLive
                                    then case optional of
                                      Nothing -> (body, blocked)
                                      Just d -> contractAtomLetWithBlockedIn packed blocked d RepPtr subject body
                                    else (body, blocked)
                                (acc2, blk2) =
                                  if mbLive
                                    then case mb of
                                      Nothing -> (acc1, blk1)
                                      Just m -> contractAtomLetWithBlockedIn packed blk1 m RepPtr subject acc1
                                    else (acc1, blk1)
                             in Just (acc2, blk2)
         in go branches
      _ -> Nothing

substituteUsedBindings :: UseTree -> [(XName, RuntimeRep, UseTree)] -> Fresh UseTree
substituteUsedBindings = substituteUsedBindingsFor False

substituteUsedBindingsFor :: Bool -> UseTree -> [(XName, RuntimeRep, UseTree)] -> Fresh UseTree
substituteUsedBindingsFor = substituteUsedBindingsForIn False

substituteUsedBindingsForIn packed checked body bindings =
  case bindings of
    [] -> freshPure body
    (name, _, value) : rest ->
      do
        result <- substituteUsedForIn packed checked name (useTerm value) body
        substituteUsedBindingsForIn packed checked result rest

substituteUsedWithBlocked :: IntSet -> XName -> CoreExpr -> UseTree -> Fresh (UseTree, IntSet)
substituteUsedWithBlocked = substituteUsedWithBlockedFor True

substituteUsedWithBlockedForIn True checked blocked name value tree =
  Fresh (editCopy checked blocked name value tree)
substituteUsedWithBlockedForIn False checked blocked name value tree = substituteUsedWithBlockedFor checked blocked name value tree

substituteUsedWithBlockedFor :: Bool -> IntSet -> XName -> CoreExpr -> UseTree -> Fresh (UseTree, IntSet)
substituteUsedWithBlockedFor checked blocked0 name value tree0 =
  if IS.null blocked0
    then do
      res <- substituteUsedFor checked name value tree0
      freshPure (res, blocked0)
    else
      let go blk tree =
            if L.not (usesName name tree)
              then freshPure (tree, blk)
              else case useChildren tree of
                UseLeaf ->
                  case useTerm tree of
                    CVar actual ->
                      if eqName name actual
                        then do
                          (copied, blk1) <- copyIntBlocked blk IM.empty value
                          freshPure (indexUses copied, blk1)
                        else freshPure (tree, blk)
                    _ -> freshPure (tree, blk)
                UseAbs bound rep body ->
                  if eqName name bound
                    then freshPure (tree, blk)
                    else do
                      (b, blk1) <- go blk body
                      freshPure (useAbsRep bound rep b, blk1)
                UseApp function argument -> do
                  (a, blk1) <- go blk function
                  (b, blk2) <- go blk1 argument
                  if checked
                    then freshPure (contractSubstApp blk2 a b)
                    else freshPure (useApp a b, blk2)
                UseLet bound rep rhs body -> do
                  (r, blk1) <- go blk rhs
                  (b, blk2) <- if eqName name bound then freshPure (body, blk1) else go blk1 body
                  freshPure (useLetRep bound rep r b, blk2)
                UseRec bindings body ->
                  if L.any (\(n, _, _) -> eqName name n) bindings
                    then freshPure (tree, blk)
                    else
                      let goRec bk rev xs = case xs of
                            [] -> freshPure (L.reverse rev, bk)
                            (n, rep, rhs) : rest -> do
                              (r, bk1) <- go bk rhs
                              goRec bk1 ((n, rep, r) : rev) rest
                       in do
                            (values, blk1) <- goRec blk [] bindings
                            (b, blk2) <- go blk1 body
                            freshPure (useRecRep values b, blk2)
                UseCase subject mb rep alternatives -> do
                  (s, blk1) <- go blk subject
                  let mbShadows = case mb of Nothing -> False; Just n -> eqName name n
                      goAlts bk rev xs = case xs of
                        [] -> freshPure (L.reverse rev, bk)
                        (pat, body) : rest ->
                          if L.any (eqName name) (X.patternNames pat)
                            then goAlts bk ((pat, body) : rev) rest
                            else do
                              (b, bk1) <- go bk body
                              goAlts bk1 ((pat, b) : rev) rest
                  (branches, blk2) <- if mbShadows then freshPure (alternatives, blk1) else goAlts blk1 [] alternatives
                  if checked
                    then freshPure (contractSubstCase blk2 s mb rep branches)
                    else freshPure (useCaseFull s mb rep branches, blk2)
                UseJoin kind j params rhs body -> do
                  (r, blk1) <-
                    if L.any (\(_, p) -> eqName name p) params
                      then freshPure (rhs, blk)
                      else go blk rhs
                  (b, blk2) <- if eqName name j then freshPure (body, blk1) else go blk1 body
                  freshPure (useJoin kind j params r b, blk2)
                UseJoinRec kind defs body ->
                  if L.any (\(j, _, _) -> eqName name j) defs
                    then freshPure (tree, blk)
                    else
                      let goDefs bk rev xs = case xs of
                            [] -> freshPure (L.reverse rev, bk)
                            (j, ps, rhs) : rest ->
                              if L.any (\(_, p) -> eqName name p) ps
                                then goDefs bk ((j, ps, rhs) : rev) rest
                                else do
                                  (r, bk1) <- go bk rhs
                                  goDefs bk1 ((j, ps, r) : rev) rest
                       in do
                            (ds, blk1) <- goDefs blk [] defs
                            (b, blk2) <- go blk1 body
                            freshPure (useJoinRec kind ds b, blk2)
                UseJump j args ->
                  let goArgs bk rev xs = case xs of
                        [] -> freshPure (L.reverse rev, bk)
                        a : rest -> do
                          (a', bk1) <- go bk a
                          goArgs bk1 (a' : rev) rest
                   in do
                        (as, blk1) <- goArgs blk [] args
                        freshPure (useJump j as, blk1)
       in go blocked0 tree0

substituteUsedBindingsWithBlocked :: IntSet -> UseTree -> [(XName, RuntimeRep, UseTree)] -> Fresh (UseTree, IntSet)
substituteUsedBindingsWithBlocked = substituteUsedBindingsWithBlockedFor True

substituteUsedBindingsWithBlockedFor :: Bool -> IntSet -> UseTree -> [(XName, RuntimeRep, UseTree)] -> Fresh (UseTree, IntSet)
substituteUsedBindingsWithBlockedFor = substituteUsedBindingsWithBlockedForIn False

substituteUsedBindingsWithBlockedForIn packed checked blocked body bindings =
  case bindings of
    [] -> freshPure (body, blocked)
    (name, _, value) : rest -> do
      let blk1 =
            if IS.member (nameId name) blocked
              then case useTerm value of
                CVar target -> IS.insert (nameId target) blocked
                _ -> blocked
              else blocked
      (result, blk2) <- substituteUsedWithBlockedForIn packed checked blk1 name (useTerm value) body
      substituteUsedBindingsWithBlockedForIn packed checked blk2 result rest

-- Expose a single lazy action use to the IO kernel recognizer.  Ordinary
-- lambda/recursive/call contexts remain sharing boundaries.  The one lambda
-- we enter is the continuation of the exact, saturated IO bind primitive;
-- it runs once per execution of that action, not once globally.  Substitution
-- moves pure action construction into its unique action use; it never
-- directly executes IO. Scalar operands retain their original lazy sharing.
-- Require the actual occurrence path to pass through bind, not merely an
-- unrelated bind elsewhere in the body.  Zero-use subtrees remain opaque.
singleUseIOPath :: XName -> Bool -> UseTree -> Bool
singleUseIOPath name insideIO tree =
  if useCount name tree == 0
    then True
    else case useChildren tree of
      UseLeaf ->
        case useTerm tree of
          CVar actual -> insideIO && eqName name actual
          _ -> False
      UseAbs _ _ _ -> False
      UseRec _ _ -> False
      UseJoin _ _ _ _ _ -> False
      UseJoinRec _ _ _ -> False
      UseJump _ _ -> False
      UseLet _ _ value body ->
        singleUseIOPath name False value && singleUseIOPath name insideIO body
      UseCase subject mb _ branches ->
        case IR.isSeqCore (useTerm tree) of
          Just _ ->
            case branches of
              [(_, body)] ->
                singleUseIOPath name False subject && singleUseIOPath name False body
              _ -> False
          Nothing ->
            singleUseIOPath name False subject
              && ( (case mb of Just s -> eqName name s; Nothing -> False)
                     || L.all (\(pat, b) -> L.any (eqName name) (X.patternNames pat) || singleUseIOPath name insideIO b) branches
                 )
      UseApp _ _ ->
        case useApplications [] tree of
          (function, arguments) ->
            case useTerm function of
              CPrim PIOBind ->
                case arguments of
                  [action, continuation] ->
                    case useChildren continuation of
                      UseAbs _ _ body ->
                        singleUseIOPath name True action && singleUseIOPath name True body
                      _ -> False
                  _ -> False
              CPrim PIfThenElse ->
                case arguments of
                  [condition, yes, no] ->
                    singleUseIOPath name False condition
                      && singleUseIOPath name insideIO yes
                      && singleUseIOPath name insideIO no
                  _ -> False
              CPrim primitive ->
                L.length arguments
                  == P.primitiveArity primitive
                  && L.all (singleUseIOPath name False) arguments
              _ -> False

-- Sink one nonescaping lazy binding into its unique selected branch.
-- Conditions/scrutinees and reusable boundaries remain opaque. This does
-- not make the RHS globally strict: an unselected branch never evaluates it.
singleUseBranchPath :: XName -> Bool -> UseTree -> Bool
singleUseBranchPath name selected tree =
  if useCount name tree == 0
    then True
    else case useChildren tree of
      UseLeaf -> case useTerm tree of
        CVar actual -> selected && eqName name actual
        _ -> False
      UseAbs _ _ _ -> False
      UseRec _ _ -> False
      UseJoin _ _ _ _ _ -> False
      UseJoinRec _ _ _ -> False
      UseJump _ _ -> False
      UseLet _ _ value body ->
        (useCount name value == 0)
          && singleUseBranchPath name selected body
      UseCase subject mb _ branches ->
        case IR.isSeqCore (useTerm tree) of
          Just _ -> False
          Nothing ->
            (useCount name subject == 0)
              && ( (case mb of Just s -> eqName name s; Nothing -> False)
                     || L.all (\(pat, b) -> L.any (eqName name) (X.patternNames pat) || singleUseBranchPath name True b) branches
                 )
      UseApp _ _ -> case useApplications [] tree of
        (function, arguments) -> case useTerm function of
          CPrim PIfThenElse -> case arguments of
            [condition, yes, no] ->
              (useCount name condition == 0)
                && (singleUseBranchPath name True yes && singleUseBranchPath name True no)
            _ -> False
          _ -> False

-- Recover sharing when a nonrecursive local function is called only with
-- the same complete vector of existing outer variables. Qualified local
-- values can acquire ground dictionary parameters before inference; leaving
-- those lambdas at every use rebuilds the value. This is static all-use
-- specialization, not memoization or a dictionary/type-name heuristic.
-- A single call must also normalize here: its immediate beta contraction can
-- expose common arguments to an enclosing shared binding before inlining.
data CommonCalls = NoCommonCalls | CommonCalls [XName] | DifferentCalls

sameCallNames :: [XName] -> [XName] -> Bool
sameCallNames left right = case left of
  [] -> L.null right
  a : rest -> case right of
    [] -> False
    b : more -> eqName a b && sameCallNames rest more

mergeCommonCalls :: CommonCalls -> CommonCalls -> CommonCalls
mergeCommonCalls left right = case left of
  DifferentCalls -> DifferentCalls
  NoCommonCalls -> right
  CommonCalls names -> case right of
    DifferentCalls -> DifferentCalls
    NoCommonCalls -> left
    CommonCalls others -> if sameCallNames names others then left else DifferentCalls

outerCallNames :: XName -> Map XName Int -> [UseTree] -> Maybe [XName]
outerCallNames target outer = outerCallNamesUsing target (\name -> M.member compareName name outer)

outerCallNamesUsing target outer arguments = case arguments of
  [] -> Just []
  argument : rest -> case useTerm argument of
    CVar name ->
      if L.not (eqName target name) && outer name
        then case outerCallNamesUsing target outer rest of
          Nothing -> Nothing
          Just names -> Just (name : names)
        else Nothing
    _ -> Nothing

commonCalls :: XName -> Int -> Map XName Int -> UseTree -> CommonCalls
commonCalls target arity outer = commonCallsUsing target arity (\name -> M.member compareName name outer)

commonCallsUsing target arity outer tree =
  if useCount target tree == 0
    then NoCommonCalls
    else case useApplications [] tree of
      (function, arguments) -> case useTerm function of
        CVar name ->
          if eqName target name
            then
              if L.length arguments == arity
                then case outerCallNamesUsing target outer arguments of
                  Just names -> CommonCalls names
                  Nothing -> DifferentCalls
                else DifferentCalls
            else commonChildCallsUsing target arity outer tree
        _ -> commonChildCallsUsing target arity outer tree

commonChildCalls :: XName -> Int -> Map XName Int -> UseTree -> CommonCalls
commonChildCalls target arity outer = commonChildCallsUsing target arity (\name -> M.member compareName name outer)

commonChildCallsUsing target arity outer tree =
  let collect = commonCallsUsing target arity outer
      combine acc values = case acc of
        DifferentCalls -> DifferentCalls
        _ -> case values of
          [] -> acc
          value : rest -> combine (mergeCommonCalls acc (collect value)) rest
      combineAlts acc alts = case acc of
        DifferentCalls -> DifferentCalls
        _ -> case alts of
          [] -> acc
          (pat, b) : rest ->
            if L.any (eqName target) (X.patternNames pat)
              then combineAlts acc rest
              else combineAlts (mergeCommonCalls acc (collect b)) rest
      combineDefs acc defs = case acc of
        DifferentCalls -> DifferentCalls
        _ -> case defs of
          [] -> acc
          (_, _, v) : rest -> combineDefs (mergeCommonCalls acc (collect v)) rest
      combineJoinDefs acc defs = case acc of
        DifferentCalls -> DifferentCalls
        _ -> case defs of
          [] -> acc
          (_, ps, rhs) : rest ->
            if L.any (\(_, p) -> eqName target p) ps
              then combineJoinDefs acc rest
              else combineJoinDefs (mergeCommonCalls acc (collect rhs)) rest
   in case useChildren tree of
        UseLeaf -> DifferentCalls
        UseAbs _ _ body -> collect body
        UseApp function argument -> case collect function of
          DifferentCalls -> DifferentCalls
          first -> mergeCommonCalls first (collect argument)
        UseLet _ _ value body -> case collect value of
          DifferentCalls -> DifferentCalls
          first -> mergeCommonCalls first (collect body)
        UseRec definitions body -> combineDefs (collect body) definitions
        UseCase subject mb _ alternatives ->
          let mbShadows = case mb of Nothing -> False; Just s -> eqName target s
           in case collect subject of
                DifferentCalls -> DifferentCalls
                first -> if mbShadows then first else combineAlts first alternatives
        UseJoin _ j ps rhs body ->
          let first = if L.any (\(_, p) -> eqName target p) ps then NoCommonCalls else collect rhs
           in case first of
                DifferentCalls -> DifferentCalls
                _ -> if eqName target j then first else mergeCommonCalls first (collect body)
        UseJoinRec _ defs body ->
          if L.any (\(j, _, _) -> eqName target j) defs
            then NoCommonCalls
            else combineJoinDefs (collect body) defs
        UseJump j args ->
          if eqName target j then DifferentCalls else combine NoCommonCalls args

contractCommonCalls :: XName -> UseTree -> Fresh UseTree
contractCommonCalls target tree =
  if useCount target tree == 0
    then freshPure tree
    else case useApplications [] tree of
      (function, _) -> case useTerm function of
        CVar name ->
          if eqName target name
            then freshPure function
            else mapUseChildren (contractCommonCalls target) tree
        _ -> mapUseChildren (contractCommonCalls target) tree

contractCommonCallsIn False target = contractCommonCalls target
contractCommonCallsIn True target = contractCallsUnder 128 target Nothing

-- Arguments are existing variables, so beta substitution is non-demanding.
-- Expose them immediately: an enclosing binding must see the actual common
-- evidence before its ordinary lambda inliner can duplicate computations.
specializeCommonParameters :: UseTree -> [XName] -> Fresh UseTree
specializeCommonParameters = specializeCommonParametersFor False

specializeCommonParametersFor :: Bool -> UseTree -> [XName] -> Fresh UseTree
specializeCommonParametersFor = specializeCommonParametersForIn False

specializeCommonParametersForIn packed checked value arguments = case arguments of
  [] -> freshPure value
  argument : rest -> case useChildren value of
    UseAbs parameter _ body -> do
      replaced <- substituteUsedForIn packed checked parameter (CVar argument) body
      specializeCommonParametersForIn packed checked replaced rest
    _ -> freshPure value

-- Prefix and closed-atom common-call specialization reserved for SAT
-- recursive wrappers (`\staticArgs -> letrec r = ... in r`). Keeps legacy
-- CommonCalls, negativeCalls, and exact-arity non-SAT behavior untouched.
data CommonSatCalls = NoCommonSatCalls | CommonSatCalls [CoreExpr] | DifferentSatCalls

isSatRecursiveBody :: CoreExpr -> Bool
isSatRecursiveBody expr = case expr of
  CLetRec [(r, _, _)] (CVar other) -> eqName r other
  _ -> False

isSatRecursiveValue :: CoreExpr -> Bool
isSatRecursiveValue expr = case lambdas expr of
  ([], _) -> False
  (_, inner) -> isSatRecursiveBody inner

alphaEqAlts :: IntMap Int -> IntMap Int -> Int -> [CoreAlt] -> [CoreAlt] -> Bool
alphaEqAlts leftEnv rightEnv depth left right = case (left, right) of
  ([], []) -> True
  (CoreAlt p1 b1 : r1, CoreAlt p2 b2 : r2) ->
    case (p1, p2) of
      (XConstructorPattern c1 ns1, XConstructorPattern c2 ns2) ->
        eqString c1 c2
          && matchMaybeBinders leftEnv rightEnv depth ns1 ns2 b1 b2
          && alphaEqAlts leftEnv rightEnv depth r1 r2
      (XDefaultPattern m1, XDefaultPattern m2) ->
        matchMaybeBinders leftEnv rightEnv depth [m1] [m2] b1 b2
          && alphaEqAlts leftEnv rightEnv depth r1 r2
      _ -> False
  _ -> False

matchMaybeBinders :: IntMap Int -> IntMap Int -> Int -> [Maybe XName] -> [Maybe XName] -> CoreExpr -> CoreExpr -> Bool
matchMaybeBinders leftEnv rightEnv depth left right b1 b2 = case (left, right) of
  ([], []) -> alphaEqErased leftEnv rightEnv depth b1 b2
  (Nothing : r1, Nothing : r2) -> matchMaybeBinders leftEnv rightEnv depth r1 r2 b1 b2
  (Just a : r1, Just b : r2) ->
    matchMaybeBinders
      (IM.insert (nameId a) depth leftEnv)
      (IM.insert (nameId b) depth rightEnv)
      (depth + 1)
      r1
      r2
      b1
      b2
  _ -> False

alphaEqErased :: IntMap Int -> IntMap Int -> Int -> CoreExpr -> CoreExpr -> Bool
alphaEqErased leftEnv rightEnv depth left right =
  let eqVar a b = case (IM.lookup (nameId a) leftEnv, IM.lookup (nameId b) rightEnv) of
        (Just d1, Just d2) -> d1 == d2
        (Nothing, Nothing) -> eqName a b
        _ -> False
      bindNames lEnv rEnv d xs ys cont = case (xs, ys) of
        ([], []) -> cont lEnv rEnv d
        (a : r1, b : r2) ->
          bindNames (IM.insert (nameId a) d lEnv) (IM.insert (nameId b) d rEnv) (d + 1) r1 r2 cont
        _ -> False
      eqList lEnv rEnv d xs ys = case (xs, ys) of
        ([], []) -> True
        (a : r1, b : r2) -> alphaEqErased lEnv rEnv d a b && eqList lEnv rEnv d r1 r2
        _ -> False
   in case (left, right) of
        (CVar a, CVar b) -> eqVar a b
        (CLam a _ ba, CLam b _ bb) ->
          alphaEqErased (IM.insert (nameId a) depth leftEnv) (IM.insert (nameId b) depth rightEnv) (depth + 1) ba bb
        (CApp f1 a1, CApp f2 a2) ->
          alphaEqErased leftEnv rightEnv depth f1 f2 && alphaEqErased leftEnv rightEnv depth a1 a2
        (CLet a _ ra ba, CLet b _ rb bb) ->
          alphaEqErased leftEnv rightEnv depth ra rb
            && alphaEqErased (IM.insert (nameId a) depth leftEnv) (IM.insert (nameId b) depth rightEnv) (depth + 1) ba bb
        (CLetRec ds1 b1, CLetRec ds2 b2) ->
          bindNames
            leftEnv
            rightEnv
            depth
            (L.map (\(n, _, _) -> n) ds1)
            (L.map (\(n, _, _) -> n) ds2)
            ( \lE rE d ->
                eqList lE rE d (L.map (\(_, _, r) -> r) ds1) (L.map (\(_, _, r) -> r) ds2)
                  && alphaEqErased lE rE d b1 b2
            )
        (CJoin k1 j1 ps1 r1 b1, CJoin k2 j2 ps2 r2 b2) ->
          IR.eqJoinKind k1 k2
            && bindNames
              leftEnv
              rightEnv
              depth
              (L.map L.snd ps1)
              (L.map L.snd ps2)
              (\lE rE d -> alphaEqErased lE rE d r1 r2)
            && alphaEqErased (IM.insert (nameId j1) depth leftEnv) (IM.insert (nameId j2) depth rightEnv) (depth + 1) b1 b2
        (CJoinRec k1 ds1 b1, CJoinRec k2 ds2 b2) ->
          IR.eqJoinKind k1 k2
            && bindNames
              leftEnv
              rightEnv
              depth
              (L.map (\(j, _, _) -> j) ds1)
              (L.map (\(j, _, _) -> j) ds2)
              ( \lE rE d ->
                  let eqDefs xs ys = case (xs, ys) of
                        ([], []) -> True
                        ((_, ps1, r1) : t1, (_, ps2, r2) : t2) ->
                          bindNames
                            lE
                            rE
                            d
                            (L.map L.snd ps1)
                            (L.map L.snd ps2)
                            (\lE2 rE2 d2 -> alphaEqErased lE2 rE2 d2 r1 r2)
                            && eqDefs t1 t2
                        _ -> False
                   in eqDefs ds1 ds2 && alphaEqErased lE rE d b1 b2
              )
        (CJump j1 as1, CJump j2 as2) ->
          eqVar j1 j2 && eqList leftEnv rightEnv depth as1 as2
        (CCase s1 mb1 _ alts1, CCase s2 mb2 _ alts2) ->
          alphaEqErased leftEnv rightEnv depth s1 s2
            && ( case (mb1, mb2) of
                   (Nothing, Nothing) -> alphaEqAlts leftEnv rightEnv depth alts1 alts2
                   (Just a, Just b) ->
                     alphaEqAlts
                       (IM.insert (nameId a) depth leftEnv)
                       (IM.insert (nameId b) depth rightEnv)
                       (depth + 1)
                       alts1
                       alts2
                   _ -> False
               )
        (CInt a, CInt b) -> a == b
        (CDouble a, CDouble b) -> doubleToBits a == doubleToBits b
        (CBool a, CBool b) -> if a then b else L.not b
        (CString a, CString b) -> eqString a b
        (CPrim p, CPrim q) -> P.primitiveCode p == P.primitiveCode q
        (CCon c, CCon d) -> eqString c d
        (CHole a, CHole b) -> a == b
        _ -> False

equalCommonAtom :: CoreExpr -> CoreExpr -> Bool
equalCommonAtom left right = case (left, right) of
  (CVar a, CVar b) -> eqName a b
  (CPrim p, CPrim q) -> P.primitiveCode p == P.primitiveCode q
  (CCon c, CCon d) -> eqString c d
  (CLam _ _ _, CLam _ _ _) -> alphaEqErased IM.empty IM.empty 0 left right
  _ -> False

isCommonStaticAtom :: UseTree -> Bool
isCommonStaticAtom argument = case useTerm argument of
  CPrim _ -> True
  CCon _ -> True
  fn@(CLam _ _ _) -> noUses argument && remainingSize 16 fn >= 0
  _ -> False

sameCallTerms :: [CoreExpr] -> [CoreExpr] -> Bool
sameCallTerms left right = case left of
  [] -> L.null right
  a : rest -> case right of
    [] -> False
    b : more -> equalCommonAtom a b && sameCallTerms rest more

mergeCommonSatCalls :: CommonSatCalls -> CommonSatCalls -> CommonSatCalls
mergeCommonSatCalls left right = case left of
  DifferentSatCalls -> DifferentSatCalls
  NoCommonSatCalls -> right
  CommonSatCalls terms -> case right of
    DifferentSatCalls -> DifferentSatCalls
    NoCommonSatCalls -> left
    CommonSatCalls others -> if sameCallTerms terms others then left else DifferentSatCalls

outerSatCallAtoms :: XName -> (XName -> Bool) -> [UseTree] -> Maybe [CoreExpr]
outerSatCallAtoms target outer arguments = case arguments of
  [] -> Just []
  argument : rest -> case useTerm argument of
    CVar name ->
      if L.not (eqName target name) && outer name
        then case outerSatCallAtoms target outer rest of
          Nothing -> Nothing
          Just terms -> Just (CVar name : terms)
        else Nothing
    term ->
      if isCommonStaticAtom argument
        then case outerSatCallAtoms target outer rest of
          Nothing -> Nothing
          Just terms -> Just (term : terms)
        else Nothing

commonSatCallsUsing :: XName -> Int -> (XName -> Bool) -> UseTree -> CommonSatCalls
commonSatCallsUsing target arity outer tree =
  if useCount target tree == 0
    then NoCommonSatCalls
    else case useApplications [] tree of
      (function, arguments) -> case useTerm function of
        CVar name ->
          if eqName target name
            then
              if L.length arguments >= arity
                then case outerSatCallAtoms target outer (L.take arity arguments) of
                  Just terms ->
                    let goArgs acc args = case acc of
                          DifferentSatCalls -> DifferentSatCalls
                          _ -> case args of
                            [] -> acc
                            arg : rest -> goArgs (mergeCommonSatCalls acc (commonSatCallsUsing target arity outer arg)) rest
                     in goArgs (CommonSatCalls terms) (L.drop arity arguments)
                  Nothing -> DifferentSatCalls
                else DifferentSatCalls
            else commonSatChildCallsUsing target arity outer tree
        _ -> commonSatChildCallsUsing target arity outer tree

commonSatChildCallsUsing :: XName -> Int -> (XName -> Bool) -> UseTree -> CommonSatCalls
commonSatChildCallsUsing target arity outer tree =
  let collect = commonSatCallsUsing target arity outer
      combine acc values = case acc of
        DifferentSatCalls -> DifferentSatCalls
        _ -> case values of
          [] -> acc
          value : rest -> combine (mergeCommonSatCalls acc (collect value)) rest
      combineAlts acc alts = case acc of
        DifferentSatCalls -> DifferentSatCalls
        _ -> case alts of
          [] -> acc
          (pat, b) : rest ->
            if L.any (eqName target) (X.patternNames pat)
              then combineAlts acc rest
              else combineAlts (mergeCommonSatCalls acc (collect b)) rest
      combineDefs acc defs = case acc of
        DifferentSatCalls -> DifferentSatCalls
        _ -> case defs of
          [] -> acc
          (_, _, v) : rest -> combineDefs (mergeCommonSatCalls acc (collect v)) rest
      combineJoinDefs acc defs = case acc of
        DifferentSatCalls -> DifferentSatCalls
        _ -> case defs of
          [] -> acc
          (_, ps, rhs) : rest ->
            if L.any (\(_, p) -> eqName target p) ps
              then combineJoinDefs acc rest
              else combineJoinDefs (mergeCommonSatCalls acc (collect rhs)) rest
   in case useChildren tree of
        UseLeaf -> DifferentSatCalls
        UseAbs _ _ body -> collect body
        UseApp function argument -> case collect function of
          DifferentSatCalls -> DifferentSatCalls
          first -> mergeCommonSatCalls first (collect argument)
        UseLet _ _ value body -> case collect value of
          DifferentSatCalls -> DifferentSatCalls
          first -> mergeCommonSatCalls first (collect body)
        UseRec definitions body -> combineDefs (collect body) definitions
        UseCase subject mb _ alternatives ->
          let mbShadows = case mb of Nothing -> False; Just s -> eqName target s
           in case collect subject of
                DifferentSatCalls -> DifferentSatCalls
                first -> if mbShadows then first else combineAlts first alternatives
        UseJoin _ j ps rhs body ->
          let first = if L.any (\(_, p) -> eqName target p) ps then NoCommonSatCalls else collect rhs
           in case first of
                DifferentSatCalls -> DifferentSatCalls
                _ -> if eqName target j then first else mergeCommonSatCalls first (collect body)
        UseJoinRec _ defs body ->
          if L.any (\(j, _, _) -> eqName target j) defs
            then NoCommonSatCalls
            else combineJoinDefs (collect body) defs
        UseJump j args ->
          if eqName target j then DifferentSatCalls else combine NoCommonSatCalls args

contractSatCommonCalls :: XName -> Int -> UseTree -> Fresh UseTree
contractSatCommonCalls target arity tree =
  if useCount target tree == 0
    then freshPure tree
    else case useApplications [] tree of
      (function, arguments) -> case useTerm function of
        CVar name ->
          if eqName target name
            then do
              rest <- L.mapM (contractSatCommonCalls target arity) (L.drop arity arguments)
              freshPure (L.foldl useApp function rest)
            else mapUseChildren (contractSatCommonCalls target arity) tree
        _ -> mapUseChildren (contractSatCommonCalls target arity) tree

contractSatCommonCallsIn False target arity = contractSatCommonCalls target arity
contractSatCommonCallsIn True target arity = contractCallsUnder 128 target (Just arity)

-- The checked pass has already proved the common prefix on owned,
-- uniquely named input. Removing it consumes no names. Only a SAT
-- wrapper can have further arguments, which may themselves contain
-- calls to the same binding. Visit them in source order before reapplying.
contractCallsUnder :: Int -> XName -> Maybe Int -> UseTree -> Fresh UseTree
contractCallsUnder fuel target prefix tree =
  case editUnder KeepEdits fuel [] (CallEdit target prefix) tree of
    (result, _) -> freshPure result

specializeSatParameters :: UseTree -> [CoreExpr] -> Fresh UseTree
specializeSatParameters = specializeSatParametersFor False

specializeSatParametersFor :: Bool -> UseTree -> [CoreExpr] -> Fresh UseTree
specializeSatParametersFor = specializeSatParametersForIn False

specializeSatParametersForIn packed checked value arguments = case arguments of
  [] -> freshPure value
  argument : rest -> case useChildren value of
    UseAbs parameter _ body -> do
      replaced <- substituteUsedForIn packed checked parameter argument body
      specializeSatParametersForIn packed checked replaced rest
    _ -> freshPure value

specializeSharedValueRep :: XName -> RuntimeRep -> UseTree -> UseTree -> Fresh (Maybe UseTree)
specializeSharedValueRep = specializeSharedValueRepFor False

specializeSharedValueRepFor :: Bool -> XName -> RuntimeRep -> UseTree -> UseTree -> Fresh (Maybe UseTree)
specializeSharedValueRepFor = specializeSharedValueRepForIn False

specializeSharedValueRepForIn packed checked name rep value body = case lambdas (useTerm value) of
  ([], _) -> freshPure Nothing
  (parameters, inner) ->
    if useCount name body < 1
      then freshPure Nothing
      else
        if isSatRecursiveBody inner
          then case commonSatCallsUsing name (L.length parameters) (\wanted -> usesName wanted body) body of
            CommonSatCalls arguments -> do
              result <- contractSatCommonCallsIn packed name (L.length parameters) body
              specialized <- specializeSatParametersForIn packed checked value arguments
              freshPure (Just (useLetRepIn packed name rep specialized result))
            _ -> freshPure Nothing
          else case commonCallsUsing name (L.length parameters) (\wanted -> usesName wanted body) body of
            CommonCalls arguments -> do
              result <- contractCommonCallsIn packed name body
              specialized <- specializeCommonParametersForIn packed checked value arguments
              freshPure (Just (useLetRepIn packed name rep specialized result))
            _ -> freshPure Nothing

specializeSharedValue :: XName -> UseTree -> UseTree -> Fresh (Maybe UseTree)
specializeSharedValue name = specializeSharedValueRep name RepPtr

-- When checked = True, unwind a full contiguous UseLet prefix on the RHS
-- via strict tail-recursive frame accumulation + rebuildSpineFrames (O(1) stack)
-- so deep dictionary chains do not stall at one let per iteration.
unwindCheckedLetRhs :: XName -> RuntimeRep -> UseTree -> UseTree -> UseTree
unwindCheckedLetRhs = unwindCheckedLetRhsIn False

unwindCheckedLetRhsIn packed name rep body value =
  let peel revFrames val =
        seq
          revFrames
          ( case useChildren val of
              UseLet n r v rest ->
                if L.not (usesName n body) && L.not (eqName n name)
                  then peel (FrameLet n r v : revFrames) rest
                  else rebuildSpineFramesIn packed (useLetRepIn packed name rep val body) revFrames
              _ -> rebuildSpineFramesIn packed (useLetRepIn packed name rep val body) revFrames
          )
   in peel [] value

rewriteOrdinaryLet :: Bool -> UseTree -> XName -> RuntimeRep -> UseTree -> UseTree -> Fresh UseTree
rewriteOrdinaryLet = rewriteOrdinaryLetIn False

rewriteOrdinaryLetIn packed checked tree name rep value body =
  let uses = useCount name body
   in if (uses == 0)
        then freshPure body
        else
          if smallValue (useTerm value)
            then substituteUsedForIn packed checked name (useTerm value) body
            else
              if uses
                == 1
                && (singleUseIOPath name False body || singleUseBranchPath name False body)
                then substituteUsedForIn packed checked name (useTerm value) body
                else case useChildren value of
                  UseAbs _ _ _ ->
                    if (uses == 1)
                      then substituteUsedForIn packed checked name (useTerm value) body
                      else freshPure tree
                  UseLet inner innerRep a b ->
                    if checked
                      then freshPure (unwindCheckedLetRhsIn packed name rep body value)
                      else freshPure (useLetRepIn packed inner innerRep a (useLetRepIn packed name rep b body))
                  UseRec [(r, _, rhs)] result ->
                    case useTerm result of
                      CVar other ->
                        if eqName r other
                          then do
                            replaced <- copyInt (IM.singleton (nameId r) (CVar name)) (useTerm rhs)
                            freshPure (useRecRepIn packed [(name, rep, indexUsesIn packed replaced)] body)
                          else freshPure tree
                      _ -> freshPure tree
                  _ -> freshPure tree

-- Collect two integer summands which depend on the very same binder.
-- Signed machine Int addition and multiplication wrap. Retain the operand
-- even for a zero coefficient so that forcing a failing binder still fails.
intSummand :: CoreExpr -> Maybe (XName, Int, Int)
intSummand term =
  let withOffset value offset = case value of
        CVar name -> Just (name, 1, offset)
        CApp (CApp (CPrim PMulInt) (CVar name)) (CInt factor) -> Just (name, factor, offset)
        _ -> Nothing
   in case term of
        CApp (CApp (CPrim PAddInt) value) (CInt offset) -> withOffset value offset
        CApp (CApp (CPrim PAddInt) (CInt offset)) value -> withOffset value offset
        _ -> withOffset term 0

affineIntTerm :: XName -> Int -> Int -> CoreExpr
affineIntTerm name scale offset =
  translated
    offset
    ( if scale == 1
        then CVar name
        else CApp (CApp (CPrim PMulInt) (CVar name)) (CInt scale)
    )

addIntSummands create left right = case left of
  Just (name, factor, offset) -> case right of
    Just (other, otherFactor, otherOffset) ->
      if eqName name other
        then Just (create name (factor + otherFactor) (offset + otherOffset))
        else Nothing
    Nothing -> Nothing
  Nothing -> Nothing

combineIntSummands :: CoreExpr -> CoreExpr -> Maybe CoreExpr
combineIntSummands left right = addIntSummands affineIntTerm (intSummand left) (intSummand right)

-- Push an application past floated lets/letrecs via strict tail-recursive
-- frame accumulation + rebuildSpineFrames (O(1) C stack) and immediately
-- contract any exposed lambda (or PAddInt summand) in one pass.
applyCheckedApp :: UseTree -> UseTree -> UseTree
applyCheckedApp = applyCheckedAppIn False

applyCheckedAppIn packed function argument = L.fst (applyCheckedAppWithBinderIn packed function argument)

-- Report the actual beta binder, including lambdas exposed by floating a
-- let or a recursive group. A shadowing frame may prevent the contraction.
applyCheckedAppWithBinder :: UseTree -> UseTree -> (UseTree, Maybe XName)
applyCheckedAppWithBinder = applyCheckedAppWithBinderIn False

applyCheckedAppWithBinderIn packed function argument =
  let finish revFrames result = (rebuildSpineFramesIn packed result revFrames, Nothing)
      peel revFrames fn =
        seq
          revFrames
          ( case useChildren fn of
              UseLet name rep value body ->
                if L.not (usesName name argument)
                  then peel (FrameLet name rep value : revFrames) body
                  else finish revFrames (useAppIn packed fn argument)
              UseRec bindings body ->
                if L.all (\(name, _, _) -> L.not (usesName name argument)) bindings
                  then peel (FrameRec bindings : revFrames) body
                  else finish revFrames (useAppIn packed fn argument)
              UseAbs name rep body ->
                (rebuildSpineFramesIn packed (useLetRepIn packed name rep argument body) revFrames, Just name)
              UseApp operator left ->
                case useTerm operator of
                  CPrim PAddInt ->
                    case combineIntSummands (useTerm left) (useTerm argument) of
                      Just reduced -> finish revFrames (indexUsesIn packed reduced)
                      Nothing -> finish revFrames (useAppIn packed fn argument)
                  CPrim PSeq ->
                    if isStaticWhnfExpr (useTerm left)
                      then finish revFrames argument
                      else finish revFrames (useAppIn packed fn argument)
                  _ -> finish revFrames (useAppIn packed fn argument)
              _ -> finish revFrames (useAppIn packed fn argument)
          )
   in peel [] function

-- A delayed beta redex may expose its argument only after eliminating a
-- case or a let. Mark a lambda when its body spends budget. Captured
-- variables alone cannot carry this marker through atom substitution.
markChargedLambda :: XName -> TailState -> TailState
markChargedLambda name st = withTailBlocked (IS.insert (nameId name) (tailBlocked st)) st

blockedResultLambda :: IntSet -> UseTree -> Bool
blockedResultLambda blocked value = case useChildren value of
  UseAbs name _ _ -> IS.member (nameId name) blocked
  UseLet _ _ _ body -> blockedResultLambda blocked body
  UseRec _ body -> blockedResultLambda blocked body
  _ -> False

chargedArgument :: TailState -> TailState -> UseTree -> Bool
chargedArgument before after argument =
  tailBudget after
    < tailBudget before
    || (L.not (IS.null (tailBlocked after)) && blockedResultLambda (tailBlocked after) argument)

-- A case arm can expose a charged lambda even after its enclosing beta
-- redex has already become a let. Check the value again at the copy site.
blockedBinding :: IntSet -> XName -> UseTree -> Bool
blockedBinding blocked name value =
  IS.member (nameId name) blocked
    || case useChildren value of
      UseAbs param _ _ -> IS.member (nameId param) blocked
      _ -> False

-- A beta contraction creates a let after the ordinary RHS traversal.
-- Protect its actual binder just like a source let.
rewriteChargedApplication :: TailState -> UseTree -> UseTree -> (UseTree, TailState)
rewriteChargedApplication = rewriteChargedApplicationIn False

rewriteChargedApplicationIn packed after function argument =
  let contract = case applyCheckedAppWithBinderIn packed function argument of
        (result, Nothing) -> (result, after)
        (result, Just name) -> (result, withTailBlocked (IS.insert (nameId name) (tailBlocked after)) after)
   in case useChildren function of
        UseAbs _ _ _ -> contract
        UseLet _ _ _ _ -> contract
        UseRec _ _ -> contract
        _ -> (rewriteApplicationForIn packed True (useAppIn packed function argument) function argument, after)

rewriteCheckedApplication :: TailState -> TailState -> UseTree -> UseTree -> (UseTree, TailState)
rewriteCheckedApplication = rewriteCheckedApplicationIn False

rewriteCheckedApplicationIn packed before after function argument =
  if chargedArgument before after argument
    then rewriteChargedApplicationIn packed after function argument
    else case rewriteApplicationWithBlockedIn packed (tailBlocked after) True (useAppIn packed function argument) function argument of
      (term, blk1) ->
        let nextSt = if IS.size blk1 == IS.size (tailBlocked after) then after else withTailBlocked blk1 after
         in (term, nextSt)

rewriteUsed :: UseTree -> Fresh UseTree
rewriteUsed = rewriteUsedFor False

-- Rewriting an application cannot consume a fresh identity.
rewriteApplicationWithBlocked :: IntSet -> Bool -> UseTree -> UseTree -> UseTree -> (UseTree, IntSet)
rewriteApplicationWithBlocked = rewriteApplicationWithBlockedIn False

rewriteApplicationWithBlockedIn packed blocked checked tree function argument =
  case useChildren function of
    UseAbs name rep body ->
      if checked
        then contractAtomLetWithBlockedIn packed blocked name rep argument body
        else (useLetRepIn packed name rep argument body, blocked)
    UseLet name rep value body ->
      ( if checked
          then applyCheckedAppIn packed function argument
          else useLetRepIn packed name rep value (useAppIn packed body argument),
        blocked
      )
    UseRec bindings body ->
      ( if checked
          then applyCheckedAppIn packed function argument
          else useRecRepIn packed bindings (useAppIn packed body argument),
        blocked
      )
    UseApp operator left ->
      ( if checked
          then case useTerm operator of
            CPrim PAddInt -> case combineIntSummands (useTerm left) (useTerm argument) of
              Just reduced -> indexUsesIn packed reduced
              Nothing -> tree
            CPrim PSeq -> if isStaticWhnfExpr (useTerm left) then argument else tree
            _ -> tree
          else tree,
        blocked
      )
    _ ->
      ( if checked
          then case foldStaticStringExpr (if packed then CApp (useTerm function) (useTerm argument) else useTerm tree) of
            Just folded -> indexUsesIn packed folded
            Nothing -> tree
          else tree,
        blocked
      )

rewriteApplicationFor :: Bool -> UseTree -> UseTree -> UseTree -> UseTree
rewriteApplicationFor = rewriteApplicationForIn False

rewriteApplicationForIn packed checked tree function argument =
  L.fst (rewriteApplicationWithBlockedIn packed IS.empty checked tree function argument)

-- Case selection consumes no fresh identities. The checked traversal
-- protects potential binders as soon as the subject spends budget.
rewriteCaseFor :: Bool -> UseTree -> UseTree -> Maybe XName -> [(XPattern, UseTree)] -> UseTree
rewriteCaseFor = rewriteCaseForIn False

rewriteCaseForIn packed checked tree subject mb branches =
  L.fst (rewriteCaseWithBlockedIn packed IS.empty checked tree subject mb branches)

-- An unresolved case may turn into lets on a later pass. Mark all names
-- it could bind, before any alternative can spend a separate charge.
markCaseBinders :: TailState -> Maybe XName -> [CoreAlt] -> TailState
markCaseBinders st mb alternatives =
  let base = case mb of
        Nothing -> tailBlocked st
        Just name -> IS.insert (nameId name) (tailBlocked st)
      add ids (CoreAlt pat _) = blockCallNames (X.patternNames pat) ids
   in withTailBlocked (L.foldlStrict add base alternatives) st

-- Binding both the whole subject and any of its fields (or a default
-- binder) would copy the expanded value immediately, before let guards.
rewriteCaseWithBlocked :: IntSet -> Bool -> UseTree -> UseTree -> Maybe XName -> [(XPattern, UseTree)] -> (UseTree, IntSet)
rewriteCaseWithBlocked = rewriteCaseWithBlockedIn False

rewriteCaseWithBlockedIn packed blocked checked tree subject mb branches =
  case seqUseCase packed mb branches tree of
    Just _ ->
      ( if checked && isStaticWhnfExpr (useTerm subject)
          then case branches of [(_, body)] -> body; _ -> tree
          else tree,
        blocked
      )
    Nothing ->
      if L.not checked
        then
          ( case selectKnownConstructorWithMb subject mb branches of
              Just selected -> selected
              Nothing -> tree,
            blocked
          )
        else
          let guardBlocked = case mb of
                Nothing -> False
                Just name -> IS.member (nameId name) blocked && L.any (\(pat, _) -> L.not (L.null (X.patternNames pat))) branches
           in if guardBlocked
                then (tree, blocked)
                else case selectKnownConstructorWithMbBlockedIn packed blocked subject mb branches of
                  Just res -> res
                  Nothing -> (tree, blocked)

rewriteUsedFor :: Bool -> UseTree -> Fresh UseTree
rewriteUsedFor = rewriteUsedForIn False

rewriteUsedForIn packed checked tree =
  case useChildren tree of
    UseApp function argument -> freshPure (rewriteApplicationForIn packed checked tree function argument)
    UseLet name rep value body -> do
      shared <- specializeSharedValueRepForIn packed checked name rep value body
      case shared of
        Just result -> freshPure result
        Nothing -> rewriteOrdinaryLetIn packed checked tree name rep value body
    UseRec bindings body ->
      let group = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty bindings
          belowTwo = bindingBelowTwo packed bindings body
          freeOfGroup value = freeOfUses group value
          expandable =
            L.filter
              ( \(name, _, value) ->
                  ( smallValue (useTerm value)
                      && ( L.not checked
                             || L.not (branchesToFreeValues value)
                             || belowTwo name
                         )
                      && freeOfGroup value
                  )
              )
              bindings
       in if L.null bindings
            then freshPure body
            else
              if L.null expandable
                then freshPure tree
                else
                  let names = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty expandable
                      keep = L.filter (\(name, _, _) -> IS.notMember (nameId name) names) bindings
                   in substituteUsedBindingsForIn packed checked (if L.null keep then body else useRecRepIn packed keep body) expandable
    UseCase subject mb _ branches ->
      freshPure (rewriteCaseForIn packed checked tree subject mb branches)
    _ -> freshPure tree

specializeCommonParametersWithBlocked :: IntSet -> UseTree -> [XName] -> Fresh (UseTree, IntSet)
specializeCommonParametersWithBlocked = specializeCommonParametersWithBlockedFor True

specializeCommonParametersWithBlockedFor :: Bool -> IntSet -> UseTree -> [XName] -> Fresh (UseTree, IntSet)
specializeCommonParametersWithBlockedFor = specializeCommonParametersWithBlockedForIn False

specializeCommonParametersWithBlockedForIn packed checked blocked value arguments = case arguments of
  [] -> freshPure (value, blocked)
  argument : rest -> case useChildren value of
    UseAbs parameter _ body -> do
      let blk1 = if IS.member (nameId parameter) blocked then IS.insert (nameId argument) blocked else blocked
      (replaced, blk2) <- substituteUsedWithBlockedForIn packed checked blk1 parameter (CVar argument) body
      specializeCommonParametersWithBlockedForIn packed checked blk2 replaced rest
    _ -> freshPure (value, blocked)

specializeSatParametersWithBlocked :: IntSet -> UseTree -> [CoreExpr] -> Fresh (Maybe (UseTree, IntSet))
specializeSatParametersWithBlocked = specializeSatParametersWithBlockedFor True

specializeSatParametersWithBlockedFor :: Bool -> IntSet -> UseTree -> [CoreExpr] -> Fresh (Maybe (UseTree, IntSet))
specializeSatParametersWithBlockedFor = specializeSatParametersWithBlockedForIn False

specializeSatParametersWithBlockedForIn packed checked blocked value arguments = case arguments of
  [] -> freshPure (Just (value, blocked))
  argument : rest -> case useChildren value of
    UseAbs parameter _ body ->
      if IS.member (nameId parameter) blocked && L.not (atom argument)
        then freshPure Nothing
        else do
          let blk1 =
                if IS.member (nameId parameter) blocked
                  then case argument of CVar target -> IS.insert (nameId target) blocked; _ -> blocked
                  else blocked
          (replaced, blk2) <- substituteUsedWithBlockedForIn packed checked blk1 parameter argument body
          specializeSatParametersWithBlockedForIn packed checked blk2 replaced rest
    _ -> freshPure (Just (value, blocked))

specializeSharedValueRepWithBlocked :: IntSet -> XName -> RuntimeRep -> UseTree -> UseTree -> Fresh (Maybe (UseTree, IntSet))
specializeSharedValueRepWithBlocked = specializeSharedValueRepWithBlockedFor True

specializeSharedValueRepWithBlockedFor :: Bool -> IntSet -> XName -> RuntimeRep -> UseTree -> UseTree -> Fresh (Maybe (UseTree, IntSet))
specializeSharedValueRepWithBlockedFor = specializeSharedValueRepWithBlockedForIn False

specializeSharedValueRepWithBlockedForIn packed checked blocked name rep value body =
  if IS.null blocked
    then do
      shared <- specializeSharedValueRepForIn packed checked name rep value body
      freshPure (case shared of Nothing -> Nothing; Just res -> Just (res, blocked))
    else
      if blockedBinding blocked name value
        then freshPure Nothing
        else case lambdas (useTerm value) of
          ([], _) -> freshPure Nothing
          (parameters, inner) ->
            if useCount name body < 1
              then freshPure Nothing
              else
                if isSatRecursiveBody inner
                  then case commonSatCallsUsing name (L.length parameters) (\wanted -> usesName wanted body) body of
                    CommonSatCalls arguments -> do
                      specOpt <- specializeSatParametersWithBlockedForIn packed checked blocked value arguments
                      case specOpt of
                        Nothing -> freshPure Nothing
                        Just (specialized, blk1) -> do
                          result <- contractSatCommonCallsIn packed name (L.length parameters) body
                          freshPure (Just (useLetRepIn packed name rep specialized result, blk1))
                    _ -> freshPure Nothing
                  else case commonCallsUsing name (L.length parameters) (\wanted -> usesName wanted body) body of
                    CommonCalls arguments -> do
                      result <- contractCommonCallsIn packed name body
                      (specialized, blk1) <- specializeCommonParametersWithBlockedForIn packed checked blocked value arguments
                      freshPure (Just (useLetRepIn packed name rep specialized result, blk1))
                    _ -> freshPure Nothing

rewriteOrdinaryLetWithBlocked :: IntSet -> Bool -> UseTree -> XName -> RuntimeRep -> UseTree -> UseTree -> Fresh (UseTree, IntSet)
rewriteOrdinaryLetWithBlocked = rewriteOrdinaryLetWithBlockedIn False

rewriteOrdinaryLetWithBlockedIn packed blocked checked tree name rep value body =
  let uses = useCount name body
      term = useTerm value
      blockedSelf = blockedBinding blocked name value
   in if uses == 0
        then freshPure (body, blocked)
        else
          if blockedSelf && L.not (atom term)
            then freshPure (tree, blocked)
            else
              let blk0 =
                    if blockedSelf
                      then case term of CVar target -> IS.insert (nameId target) blocked; _ -> blocked
                      else blocked
               in if smallValue term
                    then substituteUsedWithBlockedForIn packed checked blk0 name term body
                    else
                      if uses
                        == 1
                        && (singleUseIOPath name False body || singleUseBranchPath name False body)
                        then substituteUsedWithBlockedForIn packed checked blk0 name term body
                        else case useChildren value of
                          UseAbs _ _ _ ->
                            if uses == 1
                              then substituteUsedWithBlockedForIn packed checked blk0 name term body
                              else freshPure (tree, blk0)
                          UseLet inner innerRep a b ->
                            if checked
                              then freshPure (unwindCheckedLetRhsIn packed name rep body value, blk0)
                              else freshPure (useLetRepIn packed inner innerRep a (useLetRepIn packed name rep b body), blk0)
                          UseRec [(r, _, rhs)] result ->
                            case useTerm result of
                              CVar other ->
                                if eqName r other
                                  then do
                                    let blk1 = if IS.member (nameId r) blk0 then IS.insert (nameId name) blk0 else blk0
                                    (replaced, blk2) <- copyIntBlocked blk1 (IM.singleton (nameId r) (CVar name)) (useTerm rhs)
                                    freshPure (useRecRepIn packed [(name, rep, indexUsesIn packed replaced)] body, blk2)
                                  else freshPure (tree, blk0)
                              _ -> freshPure (tree, blk0)
                          _ -> freshPure (tree, blk0)

rewriteUsedForWithBlocked :: IntSet -> Bool -> UseTree -> Fresh (UseTree, IntSet)
rewriteUsedForWithBlocked = rewriteUsedForWithBlockedIn False

rewriteUsedForWithBlockedIn packed blocked checked tree =
  if IS.null blocked
    then do
      res <- rewriteUsedForIn packed checked tree
      freshPure (res, blocked)
    else case useChildren tree of
      UseApp function argument -> freshPure (rewriteApplicationWithBlockedIn packed blocked checked tree function argument)
      UseLet name rep value body ->
        if blockedBinding blocked name value && L.not (atom (useTerm value))
          then freshPure (tree, blocked)
          else do
            shared <- specializeSharedValueRepWithBlockedForIn packed checked blocked name rep value body
            case shared of
              Just result -> freshPure result
              Nothing -> rewriteOrdinaryLetWithBlockedIn packed blocked checked tree name rep value body
      UseRec bindings body ->
        let group = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty bindings
            belowTwo = bindingBelowTwo packed bindings body
            freeOfGroup value = freeOfUses group value
            expandable =
              L.filter
                ( \(name, _, value) ->
                    ( smallValue (useTerm value)
                        && (atom (useTerm value) || L.not (blockedBinding blocked name value))
                        && ( L.not checked
                               || L.not (branchesToFreeValues value)
                               || belowTwo name
                           )
                        && freeOfGroup value
                    )
                )
                bindings
         in if L.null bindings
              then freshPure (body, blocked)
              else
                if L.null expandable
                  then freshPure (tree, blocked)
                  else
                    let names = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty expandable
                        keep = L.filter (\(name, _, _) -> IS.notMember (nameId name) names) bindings
                     in substituteUsedBindingsWithBlockedForIn packed checked blocked (if L.null keep then body else useRecRepIn packed keep body) expandable
      UseCase subject mb _ branches ->
        freshPure (rewriteCaseWithBlockedIn packed blocked checked tree subject mb branches)
      _ -> freshPure (tree, blocked)

passUsed :: UseTree -> Fresh UseTree
passUsed tree =
  do
    normalized <- mapUseChildren passUsed tree
    rewriteUsed normalized

-- Build use indices for normalized results directly. An initial indexed copy
-- of the input is unnecessary: its counts are never consulted by this walk.
passRaw :: CoreExpr -> Fresh UseTree
passRaw expression =
  do
    normalized <-
      case expression of
        CLam name rep body ->
          do
            result <- passRaw body
            freshPure (useAbsRep name rep result)
        CApp function argument ->
          do
            a <- passRaw function
            b <- passRaw argument
            freshPure (useApp a b)
        CLet name rep value body ->
          do
            a <- passRaw value
            b <- passRaw body
            freshPure (useLetRep name rep a b)
        CLetRec bindings body ->
          do
            values <-
              traverseFresh
                ( \(name, rep, value) ->
                    do
                      result <- passRaw value
                      freshPure (name, rep, result)
                )
                bindings
            result <- passRaw body
            freshPure (useRecRep values result)
        CJoin kind j params rhs body ->
          do
            r <- passRaw rhs
            b <- passRaw body
            freshPure (useJoin kind j params r b)
        CJoinRec kind defs body ->
          do
            ds <-
              traverseFresh
                ( \(j, ps, rhs) ->
                    do
                      r <- passRaw rhs
                      freshPure (j, ps, r)
                )
                defs
            b <- passRaw body
            freshPure (useJoinRec kind ds b)
        CJump j args ->
          do
            as <- traverseFresh passRaw args
            freshPure (useJump j as)
        CCase subject mb rep alternatives ->
          do
            value <- passRaw subject
            branches <-
              traverseFresh
                ( \(CoreAlt pattern body) ->
                    do
                      result <- passRaw body
                      freshPure (pattern, result)
                )
                alternatives
            freshPure (useCaseFull value mb rep branches)
        _ -> freshPure (indexUses expression)
    rewriteUsed normalized

pass :: CoreExpr -> Fresh CoreExpr
pass expression =
  do
    result <- passRaw expression
    freshPure (useTerm result)

-- This route is reserved for finite checked input, after the optimizer's
-- initial copy establishes globally unique binders. Legacy raw/partial tree
-- entry points above retain their original traversal and demand behavior.
-- A variable passed as an argument is used as a value. A callee whose
-- first argument is not an outer variable also fails commonCalls at every
-- positive arity. Scope-aware traversal excludes locally bound witnesses.
negativeCalls :: UseTree -> Set XName
negativeCalls tree = negativeCallsIn (useCounts tree) tree

negativeCallsIn outer tree =
  case useChildren tree of
    UseLeaf -> S.empty
    UseAbs name _ body -> S.delete compareName name (negativeCallsIn outer body)
    UseApp function argument ->
      let nested = S.union compareName (negativeCallsIn outer function) (negativeCallsIn outer argument)
       in case useTerm argument of
            CVar argumentName ->
              let passed = S.insert compareName argumentName nested
               in case useTerm function of
                    CVar name ->
                      if M.member compareName argumentName outer
                        then passed
                        else S.insert compareName name passed
                    _ -> passed
            _ -> case useTerm function of
              CVar name -> S.insert compareName name nested
              _ -> nested
    UseLet name _ value body ->
      S.union
        compareName
        (negativeCallsIn outer value)
        (S.delete compareName name (negativeCallsIn outer body))
    UseRec bindings body ->
      S.difference
        compareName
        (S.unions compareName (negativeCallsIn outer body : L.map (\(_, _, v) -> negativeCallsIn outer v) bindings))
        (S.fromList compareName (L.map (\(n, _, _) -> n) bindings))
    UseCase subject mb _ alternatives ->
      let altNeg =
            S.unions
              compareName
              ( L.map
                  ( \(pattern, body) ->
                      S.difference
                        compareName
                        (negativeCallsIn outer body)
                        (S.fromList compareName (X.patternNames pattern))
                  )
                  alternatives
              )
          scopedAlts = case mb of Nothing -> altNeg; Just n -> S.delete compareName n altNeg
       in S.union compareName (negativeCallsIn outer subject) scopedAlts
    UseJoin _ j ps rhs body ->
      S.union
        compareName
        (S.difference compareName (negativeCallsIn outer rhs) (S.fromList compareName (L.map L.snd ps)))
        (S.delete compareName j (negativeCallsIn outer body))
    UseJoinRec _ defs body ->
      S.difference
        compareName
        ( S.unions
            compareName
            ( negativeCallsIn outer body
                : L.map
                  ( \(_, ps, rhs) ->
                      S.difference
                        compareName
                        (negativeCallsIn outer rhs)
                        (S.fromList compareName (L.map L.snd ps))
                  )
                  defs
            )
        )
        (S.fromList compareName (L.map (\(j, _, _) -> j) defs))
    UseJump _ args ->
      L.foldlStrict
        ( \acc arg ->
            let nested = S.union compareName acc (negativeCallsIn outer arg)
             in case useTerm arg of
                  CVar argName -> S.insert compareName argName nested
                  _ -> nested
        )
        S.empty
        args

-- A queried negative call is always a free use. Use the existing subtree
-- counts to visit only paths where that particular name can survive.
negativeMember :: Map XName Int -> XName -> UseTree -> Bool
negativeMember outer = negativeMemberUsing (\name -> M.member compareName name outer)

negativeMemberUsing outer target tree = negativeMemberWith False outer target tree

-- A free name in a checked abstraction is free in its body. In an
-- application or an unshadowed let, a miss on one child proves that the
-- other contains it. Carry this fact down long spines without looking up
-- the same free name in every enclosing Patricia tree.
negativeMemberWith checked outer target tree =
  let walk present branch =
        (present || usesName target branch)
          && ( case useChildren branch of
                 UseLeaf -> False
                 UseAbs _ _ body -> walk checked body
                 UseApp function argument ->
                   let headWitness = case useTerm argument of
                         CVar name ->
                           eqName name target
                             || ( case useTerm function of
                                    CVar called -> eqName called target && L.not (outer name)
                                    _ -> False
                                )
                         _ -> case useTerm function of CVar called -> eqName called target; _ -> False
                    in headWitness || siblings function argument
                 UseLet name _ value body ->
                   if checked
                     then if eqName name target then walk True value else siblings value body
                     else walk False value || (L.not (eqName name target) && walk False body)
                 UseRec bindings body -> walk False body || L.any (\(_, _, v) -> walk False v) bindings
                 UseCase subject mb _ alternatives ->
                   walk False subject
                     || ( (case mb of Nothing -> True; Just n -> L.not (eqName target n))
                            && L.any
                              ( \entry ->
                                  L.not (L.any (eqName target) (X.patternNames (L.fst entry)))
                                    && walk False (L.snd entry)
                              )
                              alternatives
                        )
                 UseJoin _ j ps rhs body ->
                   (L.not (L.any (\(_, p) -> eqName target p) ps) && walk False rhs)
                     || (L.not (eqName target j) && walk False body)
                 UseJoinRec _ defs body ->
                   L.not (L.any (\(j, _, _) -> eqName target j) defs)
                     && ( walk False body
                            || L.any
                              ( \(_, ps, rhs) ->
                                  L.not (L.any (\(_, p) -> eqName target p) ps) && walk False rhs
                              )
                              defs
                        )
                 UseJump _ args ->
                   L.any
                     ( \arg ->
                         (case useTerm arg of CVar n -> eqName n target; _ -> False)
                           || walk False arg
                     )
                     args
             )
      siblings left right =
        if checked
          then
            if usesName target left
              then walk True left || walk False right
              else walk True right
          else walk False left || walk False right
   in walk False tree

-- Keep exact counts through three occurrences, with four meaning "many".
-- This extra root summary leaves the public UseTree's 0/1/many contract
-- unchanged. It is built once at a boundary, then updated by substitution.
mergePendingUses a b = M.unionWith compareName (\x y -> L.min 4 (x + y)) a b

limitedUses tree = case useChildren tree of
  UseLeaf -> useCounts tree
  UseAbs name _ body -> M.delete compareName name (limitedUses body)
  UseApp function argument -> mergePendingUses (limitedUses function) (limitedUses argument)
  UseLet name _ value body ->
    mergePendingUses
      (limitedUses value)
      (M.delete compareName name (limitedUses body))
  UseRec bindings body ->
    deleteUses
      (L.map (\(n, _, _) -> n) bindings)
      (L.foldl (\counts (_, _, v) -> mergePendingUses counts (limitedUses v)) (limitedUses body) bindings)
  UseCase subject mb _ alternatives ->
    let altUses =
          L.foldl
            ( \counts entry ->
                mergePendingUses
                  counts
                  (deleteUses (X.patternNames (L.fst entry)) (limitedUses (L.snd entry)))
            )
            M.empty
            alternatives
        scoped = case mb of Nothing -> altUses; Just n -> M.delete compareName n altUses
     in mergePendingUses (limitedUses subject) scoped
  UseJoin _ j ps rhs body ->
    mergePendingUses
      (deleteUses (L.map L.snd ps) (limitedUses rhs))
      (M.delete compareName j (limitedUses body))
  UseJoinRec _ defs body ->
    deleteUses
      (L.map (\(j, _, _) -> j) defs)
      ( L.foldl
          ( \counts (_, ps, rhs) ->
              mergePendingUses counts (deleteUses (L.map L.snd ps) (limitedUses rhs))
          )
          (limitedUses body)
          defs
      )
  UseJump j args ->
    L.foldl (\counts arg -> mergePendingUses counts (limitedUses arg)) (M.singleton j 1) args

-- The base skeleton is immutable. Entries are already fresh-copied at the
-- original inner-to-outer let decision, never when materializing. Counts and
-- witnesses describe the effective expanded body, not just the skeleton.
-- A queue supplies a distinct copy for every occurrence, in original DFS
-- order. No binder identity is shared between several substitutions.
data PendingBody = PendingBody UseTree (Map XName [UseTree]) (Map XName Int) (Set XName)

pendingCounts :: PendingBody -> Map XName Int
pendingCounts (PendingBody _ _ counts _) = M.map (L.min 2) counts

pendingLimitedCounts (PendingBody _ _ counts _) = counts

pendingCalls :: PendingBody -> Set XName
pendingCalls (PendingBody _ _ _ calls) = calls

beginPending :: UseTree -> PendingBody
beginPending body = PendingBody body M.empty (limitedUses body) (negativeCalls body)

-- Expand each delayed occurrence once, including outer replacements inside
-- earlier copied RHSs. Scope uniqueness makes masking unnecessary: a copied
-- RHS cannot mention an eliminated inner let's binder. The dependency graph
-- therefore points strictly outward and is acyclic. No Fresh action runs
-- during this walk. Raw materialization (`checked = False`) performs pure
-- substitution only and leaves newly exposed redexes for the next pass;
-- checked materialization (`checked = True`) skips disjoint subtrees and
-- contracts dead/atomic beta and known-constructor redexes exposed inside
-- rewritten subtrees.
materializeBody :: Map XName [UseTree] -> UseTree -> (UseTree, Map XName [UseTree])
materializeBody = materializeBodyWith False

-- Each pending binder is globally fresh on the checked route. Its free
-- occurrences are indexed on the normalized use tree. A disjoint subtree
-- consumes no replacement and can be returned with all cached uses intact.
shareMaterialized replacements tree =
  let counts = countIndex tree
      overlapsReplacements = M.foldrWithKey (\name _ found -> IM.member (nameId name) counts || found) False replacements
      overlapsCounts = IM.foldrWithKey (\_ (UseCount name _) found -> M.member compareName name replacements || found) False counts
   in M.null replacements
        || IM.null counts
        || L.not
          (if M.size replacements <= IM.size counts then overlapsReplacements else overlapsCounts)

materializeBodyWith checked replacements tree =
  if checked && shareMaterialized replacements tree
    then (tree, replacements)
    else case useChildren tree of
      UseLeaf -> case useTerm tree of
        CVar name -> case M.lookup compareName name replacements of
          Just (value : rest) ->
            materializeBodyWith
              checked
              ( if checked && L.null rest
                  then M.delete compareName name replacements
                  else M.insert compareName name rest replacements
              )
              value
          _ -> (tree, replacements)
        _ -> (tree, replacements)
      UseAbs name rep body ->
        let next = materializeBodyWith checked replacements body
         in (useAbsRep name rep (L.fst next), L.snd next)
      UseApp function argument ->
        let first = materializeBodyWith checked replacements function
            next = materializeBodyWith checked (L.snd first) argument
         in if checked
              then (L.fst (contractSubstApp IS.empty (L.fst first) (L.fst next)), L.snd next)
              else (useApp (L.fst first) (L.fst next), L.snd next)
      UseLet name rep value body ->
        let first = materializeBodyWith checked replacements value
            next = materializeBodyWith checked (L.snd first) body
         in (useLetRep name rep (L.fst first) (L.fst next), L.snd next)
      UseRec bindings body ->
        let first = materializeTriplesWith checked replacements bindings
            next = materializeBodyWith checked (L.snd first) body
         in (useRecRep (L.fst first) (L.fst next), L.snd next)
      UseCase subject mb rep alternatives ->
        let first = materializeBodyWith checked replacements subject
            next = materializePairsWith checked (L.snd first) alternatives
         in if checked
              then (L.fst (contractSubstCase IS.empty (L.fst first) mb rep (L.fst next)), L.snd next)
              else (useCaseFull (L.fst first) mb rep (L.fst next), L.snd next)
      UseJoin kind j params rhs body ->
        let first = materializeBodyWith checked replacements rhs
            next = materializeBodyWith checked (L.snd first) body
         in (useJoin kind j params (L.fst first) (L.fst next), L.snd next)
      UseJoinRec kind defs body ->
        let first = materializeTriplesWith checked replacements defs
            next = materializeBodyWith checked (L.snd first) body
         in (useJoinRec kind (L.fst first) (L.fst next), L.snd next)
      UseJump j args ->
        let next = materializeListWith checked replacements args
         in (useJump j (L.fst next), L.snd next)

materializePairs = materializePairsWith False

materializePairsWith ::
  forall a.
  Bool ->
  Map XName [UseTree] ->
  [(a, UseTree)] ->
  ([(a, UseTree)], Map XName [UseTree])
materializePairsWith checked replacements entries = case entries of
  [] -> ([], replacements)
  (key, value) : rest ->
    let first = materializeBodyWith checked replacements value
        next = materializePairsWith checked (L.snd first) rest
     in ((key, L.fst first) : L.fst next, L.snd next)

materializeTriplesWith ::
  forall a b.
  Bool ->
  Map XName [UseTree] ->
  [(a, b, UseTree)] ->
  ([(a, b, UseTree)], Map XName [UseTree])
materializeTriplesWith checked replacements entries = case entries of
  [] -> ([], replacements)
  (k1, k2, value) : rest ->
    let first = materializeBodyWith checked replacements value
        next = materializeTriplesWith checked (L.snd first) rest
     in ((k1, k2, L.fst first) : L.fst next, L.snd next)

materializeListWith ::
  Bool ->
  Map XName [UseTree] ->
  [UseTree] ->
  ([UseTree], Map XName [UseTree])
materializeListWith checked replacements entries = case entries of
  [] -> ([], replacements)
  value : rest ->
    let first = materializeBodyWith checked replacements value
        next = materializeListWith checked (L.snd first) rest
     in (L.fst first : L.fst next, L.snd next)

intMapDisjoint :: forall a b. IntMap a -> IntMap b -> Bool
intMapDisjoint left right = IM.disjoint left right

materializeBodyInt :: IntMap [UseTree] -> UseTree -> (UseTree, IntMap [UseTree])
materializeBodyInt replacements tree =
  seq
    replacements
    ( if intMapDisjoint replacements (countIndex tree)
        then (tree, replacements)
        else case useChildren tree of
          UseLeaf ->
            case useTerm tree of
              CVar name ->
                let key = nameId name
                 in case IM.lookup key replacements of
                      Just (value : rest) ->
                        let nextRep =
                              if L.null rest then IM.delete key replacements else IM.insert key rest replacements
                         in seq nextRep (materializeBodyInt nextRep value)
                      _ -> (tree, replacements)
              _ -> (tree, replacements)
          UseAbs name rep body ->
            case materializeBodyInt replacements body of
              (nextBody, nextRep) -> (useAbsRep name rep nextBody, nextRep)
          UseApp function argument ->
            case materializeBodyInt replacements function of
              (fn, rem1) ->
                case materializeBodyInt rem1 argument of
                  (arg, rem2) -> (L.fst (contractSubstApp IS.empty fn arg), rem2)
          UseLet name rep value body ->
            case materializeBodyInt replacements value of
              (val, rem1) ->
                case materializeBodyInt rem1 body of
                  (rest, rem2) -> (useLetRep name rep val rest, rem2)
          UseRec bindings body ->
            case materializeTriplesInt replacements bindings of
              (nextBindings, rem1) ->
                case materializeBodyInt rem1 body of
                  (rest, rem2) -> (useRecRep nextBindings rest, rem2)
          UseCase subject mb rep alternatives ->
            case materializeBodyInt replacements subject of
              (subj, rem1) ->
                case materializePairsInt rem1 alternatives of
                  (alts, rem2) -> (L.fst (contractSubstCase IS.empty subj mb rep alts), rem2)
          UseJoin kind j params rhs body ->
            case materializeBodyInt replacements rhs of
              (rhs', rem1) ->
                case materializeBodyInt rem1 body of
                  (body', rem2) -> (useJoin kind j params rhs' body', rem2)
          UseJoinRec kind defs body ->
            case materializeTriplesInt replacements defs of
              (defs', rem1) ->
                case materializeBodyInt rem1 body of
                  (body', rem2) -> (useJoinRec kind defs' body', rem2)
          UseJump j args ->
            case materializeListInt replacements args of
              (args', rem1) -> (useJump j args', rem1)
    )

materializePairsInt ::
  forall a.
  IntMap [UseTree] ->
  [(a, UseTree)] ->
  ([(a, UseTree)], IntMap [UseTree])
materializePairsInt replacements entries =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] -> (L.reverse acc, rem)
              (key, value) : rest ->
                case materializeBodyInt rem value of
                  (val, rem1) -> go rem1 rest ((key, val) : acc)
          )
   in go replacements entries []

materializeTriplesInt ::
  forall a b.
  IntMap [UseTree] ->
  [(a, b, UseTree)] ->
  ([(a, b, UseTree)], IntMap [UseTree])
materializeTriplesInt replacements entries =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] -> (L.reverse acc, rem)
              (k1, k2, value) : rest ->
                case materializeBodyInt rem value of
                  (val, rem1) -> go rem1 rest ((k1, k2, val) : acc)
          )
   in go replacements entries []

materializeListInt ::
  IntMap [UseTree] ->
  [UseTree] ->
  ([UseTree], IntMap [UseTree])
materializeListInt replacements entries =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] -> (L.reverse acc, rem)
              value : rest ->
                case materializeBodyInt rem value of
                  (val, rem1) -> go rem1 rest (val : acc)
          )
   in go replacements entries []

materializePending :: PendingBody -> UseTree
materializePending = materializePendingWith False

materializePendingWith checked (PendingBody body replacements _ _) =
  if M.null replacements
    then body
    else
      if checked
        then L.fst (materializeBodyInt (nameMapToIntMap replacements) body)
        else L.fst (materializeBodyWith False replacements body)

queueSubstitution :: XName -> [UseTree] -> Int -> PendingBody -> PendingBody
queueSubstitution name copies uses (PendingBody body replacements counts calls) =
  let replacement = L.head copies
   in PendingBody
        body
        (M.insert compareName name copies replacements)
        ( mergePendingUses
            (M.delete compareName name counts)
            (M.map (\count -> L.min 4 (count * uses)) (limitedUses replacement))
        )
        (S.union compareName (S.delete compareName name calls) (negativeCalls replacement))

delayOwnedLetRep :: XName -> RuntimeRep -> UseTree -> PendingBody -> Fresh PendingBody
delayOwnedLetRep name rep value pending =
  delayLetWith
    False
    name
    rep
    value
    pending
    (M.findWithDefault compareName 0 name (pendingLimitedCounts pending))
    (\wanted -> S.member compareName wanted (pendingCalls pending))
    (\copies uses -> queueSubstitution name copies uses pending)
    beginPending

delayOwnedLet :: XName -> UseTree -> PendingBody -> Fresh PendingBody
delayOwnedLet name = delayOwnedLetRep name RepPtr

delayLetWith ::
  forall a.
  Bool ->
  XName ->
  RuntimeRep ->
  UseTree ->
  PendingBody ->
  Int ->
  (XName -> Bool) ->
  ([UseTree] -> Int -> a) ->
  (UseTree -> a) ->
  Fresh a
delayLetWith checked name rep value pending uses witnessed queue begin =
  let eligible = case useTerm value of
        CLam _ _ _ ->
          -- The ordinary inliner copies a single-use lambda even when its
          -- body is large. A witnessed non-specializable call lets the
          -- checked pass defer that same copy with its other replacements.
          -- SAT recursive wrappers can still specialize on closed static atoms.
          L.not (isSatRecursiveValue (useTerm value))
            && (smallValue (useTerm value) || (checked && uses == 1))
            && ( uses
                   > 0
                   && uses
                   < 4
                   && witnessed name
               )
        _ -> False
   in if eligible
        then do
          copies <- traverseFresh (\_ -> copyInt IM.empty (useTerm value)) (L.range 1 uses)
          freshPure (queue (L.map indexUses copies) uses)
        else do
          let body = materializePendingWith checked pending
          result <- rewriteUsedFor checked (useLetRep name rep value body)
          freshPure (begin result)

-- The checked pass owns every binder after its initial fresh copy. An
-- already-saturated action used only as another bind's continuation body
-- can move there with its original binders and exact execution order.
sequenceSingleAction :: XName -> UseTree -> UseTree -> Maybe UseTree
sequenceSingleAction = sequenceSingleActionIn False

sequenceSingleActionIn packed name value body = case useTerm value of
  CApp (CApp (CPrim PIOBind) _) _ -> case useChildren body of
    UseApp function continuation -> case (useTerm function, useChildren continuation) of
      (CApp (CPrim PIOBind) _, UseAbs arg rep result) -> case useTerm result of
        CVar wanted ->
          if eqName name wanted
            && L.not (eqName name arg)
            && L.not (usesName arg value)
            then Just (useAppIn packed function (useAbsRepIn packed arg rep value))
            else Nothing
        _ -> Nothing
      _ -> Nothing
    _ -> Nothing
  _ -> Nothing

-- The caller has established exactly one use in the fully indexed body.
-- An immediate case demands its scrutinee there. Reduce the sole use
-- only when the constructor and selected branch are already known, while
-- preserving mixed-binding protection and propagating blocked IDs.
moveSingleUseWithBlocked :: IntSet -> XName -> UseTree -> UseTree -> Maybe (UseTree, IntSet)
moveSingleUseWithBlocked = moveSingleUseWithBlockedIn False

moveSingleUseWithBlockedIn packed blocked name value body = case useChildren body of
  UseCase subject mb _ branches ->
    case IR.isSeqCore (useTerm body) of
      Just _ -> Nothing
      Nothing ->
        case useTerm subject of
          CVar wanted ->
            if eqName name wanted
              then
                let guardBlocked = case mb of
                      Nothing -> False
                      Just mbName -> IS.member (nameId mbName) blocked && L.any (\(pat, _) -> L.not (L.null (X.patternNames pat))) branches
                 in if guardBlocked
                      then Nothing
                      else selectKnownConstructorWithMbBlockedIn packed blocked value mb branches
              else Nothing
          _ -> Nothing
  _ -> case sequenceSingleActionIn packed name value body of
    Just moved -> Just (moved, blocked)
    Nothing -> Nothing

moveSingleUse :: XName -> UseTree -> UseTree -> Maybe UseTree
moveSingleUse name value body = fmap L.fst (moveSingleUseWithBlocked IS.empty name value body)

-- Index queued and retained trees by their free binder identities so
-- checked spine queries visit only trees that actually mention a binder.
data SpineReplacement = RepeatReplacement UseTree | QueuedReplacements [UseTree]

data SpineFrame = FrameLet XName RuntimeRep UseTree | FrameRec [(XName, RuntimeRep, UseTree)]

data CheckedStats = CheckedStats UseTree IntSet (IntMap [(Int, UseTree)])

beginStats :: UseTree -> CheckedStats
beginStats body = CheckedStats body IS.empty IM.empty

maskStats :: Int -> CheckedStats -> CheckedStats
maskStats boundId (CheckedStats base removed added) =
  let nextRemoved = IS.insert boundId removed
      nextAdded = IM.delete boundId added
   in seq nextRemoved (seq nextAdded (CheckedStats base nextRemoved nextAdded))

addStatsFromCounts ::
  (Int -> Bool) ->
  (Int, UseTree) ->
  IntMap [(Int, UseTree)] ->
  IntMap UseCount ->
  IntMap [(Int, UseTree)]
addStatsFromCounts skip entry base@(IntMap _) (IntMap tree) = addStatsKeys skip entry base (\add initial -> foldCountKeys add initial tree)

foldCountKeys add acc tree = case tree of
  IntMapNil -> acc
  IntMapTip k _ -> add k acc
  IntMapBin _ _ l r -> let next = foldCountKeys add acc l in seq next (foldCountKeys add next r)

addStatsFromUses skip entry base@(IntMap _) tree = case tree of
  PackedUses _ bits _ -> addStatsKeys skip entry base (\add initial -> foldUseKeys add initial bits)
  _ -> addStatsFromCounts skip entry base (countIndex tree)

addStatsKeys skip entry (IntMap initTree) walk =
  let single = [entry]
      insertCons key tree = case tree of
        IntMapNil -> IM.tip key single
        IntMapTip existing old ->
          if key == existing
            then let nextList = entry : old in seq nextList (IM.tip key nextList)
            else IM.link key (IM.tip key single) existing tree
        IntMapBin _ prefix left right ->
          if Radix.left key prefix
            then
              if Radix.unsignedLess key (Radix.smallest prefix)
                then IM.link key (IM.tip key single) prefix tree
                else IM.node prefix (insertCons key left) right
            else
              if Radix.unsignedLess (Radix.greatest prefix) key
                then IM.link key (IM.tip key single) prefix tree
                else IM.node prefix left (insertCons key right)
      add k acc = if skip k then acc else insertCons k acc
   in seq initTree (IM.wrap (walk add initTree))

updateStats :: Int -> Int -> UseTree -> CheckedStats -> CheckedStats
updateStats boundId uses tree (CheckedStats base removed added) =
  seq
    uses
    ( let nextRemoved = IS.insert boundId removed
          cleared = IM.delete boundId added
          nextAdded = addStatsFromUses (\_ -> False) (uses, tree) cleared tree
       in seq nextRemoved (seq nextAdded (CheckedStats base nextRemoved nextAdded))
    )

updateStatsRec :: [(XName, RuntimeRep, UseTree)] -> CheckedStats -> CheckedStats
updateStatsRec bindings (CheckedStats base removed added) =
  case bindings of
    [] -> CheckedStats base removed added
    [(name, _, tree)] ->
      let boundId = nameId name
          nextRemoved = IS.insert boundId removed
          cleared = IM.delete boundId added
          nextAdded = addStatsFromUses (\varId -> varId == boundId) (1, tree) cleared tree
       in seq nextRemoved (seq nextAdded (CheckedStats base nextRemoved nextAdded))
    _ ->
      let bound = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty bindings
          nextRemoved = IS.union bound removed
          cleared = L.foldlStrict (\acc (name, _, _) -> IM.delete (nameId name) acc) added bindings
          addBinding acc (_, _, tree) =
            addStatsFromUses (\varId -> IS.member varId bound) (1, tree) acc tree
          nextAdded = L.foldlStrict addBinding cleared bindings
       in seq nextRemoved (seq nextAdded (CheckedStats base nextRemoved nextAdded))

exactUseCount :: XName -> UseTree -> Int
exactUseCount target tree =
  let known = useCount target tree
   in if known < 2
        then known
        else case useChildren tree of
          UseLeaf -> known
          UseAbs _ _ body -> exactUseCount target body
          UseApp function argument -> exactUseCount target function + exactUseCount target argument
          UseLet bound _ value body ->
            let first = exactUseCount target value
             in if eqName target bound then first else first + exactUseCount target body
          UseRec bindings body ->
            if L.any (\(n, _, _) -> eqName target n) bindings
              then 0
              else
                L.foldlStrict
                  (\count (_, _, v) -> count + exactUseCount target v)
                  (exactUseCount target body)
                  bindings
          UseCase subject mb _ alternatives ->
            let subjCount = exactUseCount target subject
             in case mb of
                  Just n ->
                    if eqName target n
                      then subjCount
                      else
                        L.foldlStrict
                          ( \count entry ->
                              if L.any (eqName target) (X.patternNames (L.fst entry))
                                then count
                                else count + exactUseCount target (L.snd entry)
                          )
                          subjCount
                          alternatives
                  Nothing ->
                    L.foldlStrict
                      ( \count entry ->
                          if L.any (eqName target) (X.patternNames (L.fst entry))
                            then count
                            else count + exactUseCount target (L.snd entry)
                      )
                      subjCount
                      alternatives
          UseJoin _ j ps rhs body ->
            (if L.any (\(_, p) -> eqName target p) ps then 0 else exactUseCount target rhs)
              + (if eqName target j then 0 else exactUseCount target body)
          UseJoinRec _ defs body ->
            if L.any (\(j, _, _) -> eqName target j) defs
              then 0
              else
                L.foldlStrict
                  ( \count (_, ps, rhs) ->
                      if L.any (\(_, p) -> eqName target p) ps
                        then count
                        else count + exactUseCount target rhs
                  )
                  (exactUseCount target body)
                  defs
          UseJump j args ->
            L.foldlStrict
              (\count arg -> count + exactUseCount target arg)
              (if eqName target j then 1 else 0)
              args

statsExactCount :: CheckedStats -> XName -> Int
statsExactCount (CheckedStats base removed added) target =
  let tid = nameId target
      baseUses = if IS.member tid removed then 0 else exactUseCount target base
      addEntries total entries =
        case entries of
          [] -> total
          (multiplicity, tree) : rest ->
            let count = countUseId tid tree
                contribution = if count <= 1 then count else exactUseCount target tree
                next = total + (multiplicity * contribution)
             in seq next (addEntries next rest)
   in case IM.lookup tid added of
        Nothing -> baseUses
        Just entries -> addEntries baseUses entries

-- This query only sees trees indexed by the checked pass from erased
-- syntax. Their counts are capped at two and queued substitutions have
-- nonnegative multiplicity. Public spine operations and imported RHS
-- caches may contain hand-built states and keep their original count.
indexedSpineUseClass :: CheckedStats -> XName -> Int
indexedSpineUseClass (CheckedStats base removed added) target =
  let key = nameId target
      start = if IS.member key removed then 0 else useCount target base
      total count rows =
        if count >= 2
          then 2
          else case rows of
            [] -> count
            (weight, tree) : rest ->
              let uses = useCount target tree
                  next =
                    if weight == 0 || uses == 0
                      then count
                      else
                        if weight >= 2
                          then 2
                          else L.min 2 (count + uses)
               in seq next (total next rest)
   in if start >= 2
        then 2
        else case IM.lookup key added of
          Nothing -> start
          Just rows -> total start rows

statsCount :: CheckedStats -> XName -> Int
statsCount (CheckedStats base removed added) target =
  let tid = nameId target
      baseUses = if IS.member tid removed then 0 else checkedUseCount base target
      addEntries total entries =
        if total >= 4
          then 4
          else case entries of
            [] -> total
            (multiplicity, tree) : rest ->
              let count = countUseId tid tree
                  contribution = if count <= 1 then count else if multiplicity >= 2 then 2 else checkedUseCount tree target
                  next = L.min 4 (total + (multiplicity * contribution))
               in seq next (addEntries next rest)
   in if baseUses >= 4
        then 4
        else case IM.lookup tid added of
          Nothing -> baseUses
          Just entries -> addEntries baseUses entries

statsWitness :: CheckedStats -> XName -> Bool
statsWitness (CheckedStats base removed added) target =
  let tid = nameId target
      inAdded =
        case IM.lookup tid added of
          Nothing -> False
          Just entries ->
            L.any (\(_, tree) -> negativeMemberWith True (\n -> usesName n tree) target tree) entries
   in inAdded || (L.not (IS.member tid removed) && negativeMemberWith True (\n -> usesName n base) target base)

statsRemoved :: CheckedStats -> IntSet
statsRemoved (CheckedStats _ removed _) = removed

-- Packed edits consume children left to right, including queued copies.
-- Only the spine follows a replacement recursively. A copied RHS is
-- already fresh, and an atomic rename must still reject capture.
data UseEdit
  = SpineEdit (IntMap SpineReplacement) !IntSet
  | AtomEdit XName CoreExpr
  | CopyEdit XName CoreExpr !Int !IntSet
  | CallEdit XName (Maybe Int)
  | CapturedEdit

data EditAction
  = SkipEdit
  | ApplyEdit
  | RejectEdit
  | FollowEdit UseTree UseEdit
  | StripCall UseTree [UseTree]

editAction :: UseEdit -> [XName] -> UseTree -> EditAction
editAction edit bound tree = case edit of
  -- Resolve the queue before either walk dispatches on the node. A
  -- replacement is a tail visit and does not spend a level of fuel.
  SpineEdit rem blk ->
    if disjointUses rem tree
      then SkipEdit
      else case useChildren tree of
        UseLeaf -> case spineEntry rem tree of
          Just (RepeatReplacement value) -> FollowEdit value edit
          Just (QueuedReplacements (value : rest)) ->
            let next = consumeEntry rem tree rest
             in seq next (FollowEdit value (SpineEdit next blk))
          _ -> SkipEdit
        _ -> ApplyEdit
  CallEdit target prefix ->
    if L.not (usesName target tree)
      then SkipEdit
      else case useChildren tree of
        UseLeaf -> SkipEdit
        UseApp _ _ -> case useApplications [] tree of
          (fn, args) -> case useTerm fn of
            CVar name ->
              if eqName target name
                then StripCall fn (case prefix of Nothing -> []; Just n -> L.drop n args)
                else ApplyEdit
            _ -> ApplyEdit
        _ -> ApplyEdit
  CapturedEdit -> SkipEdit
  CopyEdit name _ _ _ -> if usesName name tree && L.not (L.any (eqName name) bound) then ApplyEdit else SkipEdit
  AtomEdit name value ->
    if L.not (usesName name tree) || L.any (eqName name) bound
      then SkipEdit
      else case value of
        CVar target ->
          -- The summary already excludes the source when a binder
          -- covers the entire node. Check the target on entry instead.
          let captures = eqName target
              local = case useChildren tree of
                UseAbs n _ _ -> captures n
                UseRec ds _ -> L.any (\(n, _, _) -> captures n) ds
                UseJoinRec _ ds _ -> L.any (\(n, _, _) -> captures n) ds
                _ -> False
           in if local || L.any captures bound then RejectEdit else ApplyEdit
        _ -> ApplyEdit

editAltNames mb pat = case mb of
  Nothing -> X.patternNames pat
  Just n -> n : X.patternNames pat

editResult tree edit = seq tree (seq edit (tree, edit))

-- Thread the blocker set in the edit so the common return value is a
-- pair. Applications and cases only extend it, never remove blockers.
edited edit blocked result = case result of
  (tree, next) ->
    if IS.size next == IS.size blocked
      then editResult tree edit
      else case edit of
        SpineEdit rem _ -> editResult tree (SpineEdit rem next)
        CopyEdit name value seed _ -> editResult tree (CopyEdit name value seed next)
        _ -> editResult tree edit

-- Keep the choice of contractions outside the recursive traversal.
-- A contraction may in turn start an atomic edit, which never contracts.
data EditRules
  = KeepEdits
  | ContractEdits
      (IntSet -> UseTree -> UseTree -> (UseTree, IntSet))
      (IntSet -> UseTree -> Maybe XName -> RuntimeRep -> [(XPattern, UseTree)] -> (UseTree, IntSet))

checkedEdits = ContractEdits (contractSubstAppIn True) (contractSubstCaseIn True)

editApp rules edit a b = case rules of
  ContractEdits app _ -> case edit of
    SpineEdit _ blk -> edited edit blk (app blk a b)
    CopyEdit _ _ _ blk -> edited edit blk (app blk a b)
    _ -> editResult (useAppIn True a b) edit
  KeepEdits -> editResult (useAppIn True a b) edit

editCase rules edit s mb rep branches = case rules of
  ContractEdits _ select -> case edit of
    SpineEdit _ blk -> edited edit blk (select blk s mb rep branches)
    CopyEdit _ _ _ blk -> edited edit blk (select blk s mb rep branches)
    _ -> editResult (useCaseFullIn True s mb rep branches) edit
  KeepEdits -> editResult (useCaseFullIn True s mb rep branches) edit

editLeaf edit tree = case edit of
  AtomEdit _ value -> editResult (indexUsesPacked value) edit
  CopyEdit name value seed blk -> case copyIntBlockedAt blk IM.empty value seed of
    (term, end, next) -> editResult (indexUsesPacked term) (CopyEdit name value end next)
  _ -> editResult tree edit

hasUseChildren tree = case useChildren tree of
  UseLeaf -> False
  _ -> True

-- A nonempty queue is consumed one occurrence at a time, in source order.
spineEntry rem tree = case useTerm tree of
  CVar name -> IM.lookup (nameId name) rem
  _ -> Nothing

consumeEntry rem tree rest = case useTerm tree of
  CVar name ->
    let key = nameId name
     in if L.null rest then IM.delete key rem else IM.insert key (QueuedReplacements rest) rem
  _ -> rem

editRows :: forall a b. EditRules -> Int -> (a -> [XName]) -> (a -> UseTree) -> (a -> UseTree -> b) -> UseEdit -> [a] -> ([b], UseEdit)
editRows rules fuel scope get row initial entries =
  let loop rev edit xs = case xs of
        [] -> (L.reverse rev, edit)
        x : rest -> case editUnder rules fuel (scope x) edit (get x) of
          (t, next) -> let acc = row x t : rev in seq acc (loop acc next rest)
   in loop [] initial entries

-- Both walks dispatch SpineEdit through editAction, including on leaves.
-- Only AtomEdit and CopyEdit can reach editLeaf.
editUnder :: EditRules -> Int -> [XName] -> UseEdit -> UseTree -> (UseTree, UseEdit)
editUnder rules fuel bound edit tree =
  if fuel <= 0 && hasUseChildren tree
    then editDeep rules bound edit tree
    else case editAction edit bound tree of
      SkipEdit -> (tree, edit)
      RejectEdit -> (tree, CapturedEdit)
      FollowEdit value next -> editUnder rules fuel [] next value
      StripCall fn [] -> editResult fn edit
      StripCall fn args -> case editRows rules (fuel - 1) (\_ -> []) L.id (\_ t -> t) edit args of
        (rest, e) -> editResult (L.foldlStrict (useAppIn True) fn rest) e
      ApplyEdit ->
        let d = fuel - 1
         in case useChildren tree of
              UseLeaf -> editLeaf edit tree
              UseAbs n r body -> case editUnder rules d [] edit body of
                (b, e) -> editResult (useAbsRepIn True n r b) e
              UseApp f x -> case editUnder rules d [] edit f of
                (a, e) -> case editUnder rules d [] e x of
                  (b, e1) -> editApp rules e1 a b
              UseLet n r v body -> case editUnder rules d [] edit v of
                (a, e) -> case editUnder rules d [n] e body of
                  (b, e1) -> editResult (useLetRepIn True n r a b) e1
              UseRec ds body -> case editRows rules d (\_ -> []) (\(_, _, v) -> v) (\(n, r, _) t -> (n, r, t)) edit ds of
                (values, e) -> case editUnder rules d [] e body of
                  (b, e1) -> editResult (useRecRepIn True values b) e1
              UseCase s mb r alts -> case editUnder rules d [] edit s of
                (v, e) -> case editRows rules d (\(p, _) -> editAltNames mb p) L.snd (\(p, _) t -> (p, t)) e alts of
                  (branches, e1) -> editCase rules e1 v mb r branches
              UseJoin kind j ps rhs body -> case editUnder rules d (L.map L.snd ps) edit rhs of
                (a, e) -> case editUnder rules d [j] e body of
                  (b, e1) -> editResult (useJoinIn True kind j ps a b) e1
              UseJoinRec kind ds body -> case editRows rules d (\(_, ps, _) -> L.map L.snd ps) (\(_, _, v) -> v) (\(j, ps, _) t -> (j, ps, t)) edit ds of
                (values, e) -> case editUnder rules d [] e body of
                  (b, e1) -> editResult (useJoinRecIn True kind values b) e1
              UseJump j args -> case editRows rules d (\_ -> []) L.id (\_ t -> t) edit args of
                (as, e) -> editResult (useJumpIn True j as) e

editDeep :: EditRules -> [XName] -> UseEdit -> UseTree -> (UseTree, UseEdit)
editDeep rules names initial root =
  let finish k result = case result of (t, e) -> Rebuilt t e k
      descend (bound, tree) edit k = case editAction edit bound tree of
        SkipEdit -> Rebuilt tree edit k
        RejectEdit -> Rebuilt tree CapturedEdit k
        FollowEdit value next -> RebuildVisit ([], value) next k
        StripCall fn [] -> Rebuilt fn edit k
        StripCall fn args ->
          rebuildRows
            (\t -> ([], t))
            (\_ t -> t)
            args
            edit
            (\rest e -> Rebuilt (L.foldlStrict (useAppIn True) fn rest) e k)
        ApplyEdit -> case useChildren tree of
          UseLeaf -> finish k (editLeaf edit tree)
          UseAbs n r b -> RebuildVisit ([], b) edit (\t end -> Rebuilt (useAbsRepIn True n r t) end k)
          UseApp f x ->
            RebuildVisit
              ([], f)
              edit
              ( \a next ->
                  RebuildVisit ([], x) next (\b e -> finish k (editApp rules e a b))
              )
          UseLet n r v b ->
            RebuildVisit
              ([], v)
              edit
              ( \a next ->
                  RebuildVisit ([n], b) next (\t end -> Rebuilt (useLetRepIn True n r a t) end k)
              )
          UseRec ds b ->
            rebuildRows
              (\(_, _, v) -> ([], v))
              (\(n, r, _) t -> (n, r, t))
              ds
              edit
              (\xs next -> RebuildVisit ([], b) next (\t end -> Rebuilt (useRecRepIn True xs t) end k))
          UseCase s mb r alts ->
            RebuildVisit
              ([], s)
              edit
              ( \v next ->
                  rebuildRows
                    (\(p, b) -> (editAltNames mb p, b))
                    (\(p, _) t -> (p, t))
                    alts
                    next
                    (\xs e -> finish k (editCase rules e v mb r xs))
              )
          UseJoin kind j ps rhs b ->
            RebuildVisit
              (L.map L.snd ps, rhs)
              edit
              ( \a next ->
                  RebuildVisit ([j], b) next (\t end -> Rebuilt (useJoinIn True kind j ps a t) end k)
              )
          UseJoinRec kind ds b ->
            rebuildRows
              (\(_, ps, v) -> (L.map L.snd ps, v))
              (\(j, ps, _) t -> (j, ps, t))
              ds
              edit
              (\xs next -> RebuildVisit ([], b) next (\t end -> Rebuilt (useJoinRecIn True kind xs t) end k))
          UseJump j xs -> rebuildRows (\t -> ([], t)) (\_ t -> t) xs edit (\as end -> Rebuilt (useJumpIn True j as) end k)
   in runRebuild descend initial (names, root)

editCopy checked blocked name value tree seed =
  case editUnder (if checked then checkedEdits else KeepEdits) 128 [] (CopyEdit name value seed blocked) tree of
    (result, CopyEdit _ _ end next) -> ((result, next), end)
    _ -> panic "unexpected copy edit"

materializeSpineTree :: IntSet -> IntMap SpineReplacement -> UseTree -> (UseTree, IntMap SpineReplacement, IntSet)
materializeSpineTree = materializeSpineTreeIn False

materializeSpineTreeIn packed = replaceUsesIn packed 128

replaceUsesIn :: Bool -> Int -> IntSet -> IntMap SpineReplacement -> UseTree -> (UseTree, IntMap SpineReplacement, IntSet)
replaceUsesIn packed fuel blocked replacements tree =
  seq
    blocked
    ( seq
        replacements
        ( if disjointUses replacements tree
            then (tree, replacements, blocked)
            else
              if packed && fuel <= 0 && hasUseChildren tree
                then case editDeep checkedEdits [] (SpineEdit replacements blocked) tree of
                  (result, SpineEdit remaining next) -> (result, remaining, next)
                  _ -> panic "unexpected spine edit"
                else case useChildren tree of
                  UseLeaf ->
                    case spineEntry replacements tree of
                      Just (RepeatReplacement value) -> replaceUsesIn packed fuel blocked replacements value
                      Just (QueuedReplacements (value : rest)) ->
                        let next = consumeEntry replacements tree rest
                         in seq next (replaceUsesIn packed fuel blocked next value)
                      _ -> (tree, replacements, blocked)
                  UseAbs name rep body ->
                    case replaceUsesIn packed (fuel - 1) blocked replacements body of
                      (nextBody, nextRep, blk1) -> materialized packed (useAbsRepIn packed name rep nextBody) nextRep blk1
                  UseApp function argument ->
                    case replaceUsesIn packed (fuel - 1) blocked replacements function of
                      (fn, rem1, blk1) ->
                        case replaceUsesIn packed (fuel - 1) blk1 rem1 argument of
                          (arg, rem2, blk2) ->
                            case contractSubstAppIn packed blk2 fn arg of
                              (term, blk3) -> materialized packed term rem2 blk3
                  UseLet name rep value body ->
                    case replaceUsesIn packed (fuel - 1) blocked replacements value of
                      (val, rem1, blk1) ->
                        case replaceUsesIn packed (fuel - 1) blk1 rem1 body of
                          (rest, rem2, blk2) -> materialized packed (useLetRepIn packed name rep val rest) rem2 blk2
                  UseRec bindings body ->
                    case materializeTriplesUnder packed (fuel - 1) blocked replacements bindings of
                      (nextBindings, rem1, blk1) ->
                        case replaceUsesIn packed (fuel - 1) blk1 rem1 body of
                          (rest, rem2, blk2) -> materialized packed (useRecRepIn packed nextBindings rest) rem2 blk2
                  UseCase subject mb rep alternatives ->
                    case replaceUsesIn packed (fuel - 1) blocked replacements subject of
                      (subj, rem1, blk1) ->
                        case materializePairsUnder packed (fuel - 1) blk1 rem1 alternatives of
                          (alts, rem2, blk2) ->
                            case contractSubstCaseIn packed blk2 subj mb rep alts of
                              (term, blk3) -> materialized packed term rem2 blk3
                  UseJoin kind j params rhs body ->
                    case replaceUsesIn packed (fuel - 1) blocked replacements rhs of
                      (rhs', rem1, blk1) ->
                        case replaceUsesIn packed (fuel - 1) blk1 rem1 body of
                          (body', rem2, blk2) -> materialized packed (useJoinIn packed kind j params rhs' body') rem2 blk2
                  UseJoinRec kind defs body ->
                    case materializeTriplesUnder packed (fuel - 1) blocked replacements defs of
                      (defs', rem1, blk1) ->
                        case replaceUsesIn packed (fuel - 1) blk1 rem1 body of
                          (body', rem2, blk2) -> materialized packed (useJoinRecIn packed kind defs' body') rem2 blk2
                  UseJump j args ->
                    case materializeListUnder packed (fuel - 1) blocked replacements args of
                      (args', rem1, blk1) -> materialized packed (useJumpIn packed j args') rem1 blk1
        )
    )

materialized packed tree remaining blk =
  if packed then seq tree (tree, remaining, blk) else (tree, remaining, blk)

materializeSpinePairs ::
  forall a.
  IntSet ->
  IntMap SpineReplacement ->
  [(a, UseTree)] ->
  ([(a, UseTree)], IntMap SpineReplacement, IntSet)
materializeSpinePairs = materializeSpinePairsIn False

materializeSpinePairsIn ::
  forall a.
  Bool ->
  IntSet ->
  IntMap SpineReplacement ->
  [(a, UseTree)] ->
  ([(a, UseTree)], IntMap SpineReplacement, IntSet)
materializeSpinePairsIn packed = materializePairsUnder packed 128

materializePairsUnder ::
  forall a.
  Bool ->
  Int ->
  IntSet ->
  IntMap SpineReplacement ->
  [(a, UseTree)] ->
  ([(a, UseTree)], IntMap SpineReplacement, IntSet)
materializePairsUnder packed fuel blocked replacements entries =
  let go blk rem remaining acc =
        seq
          blk
          ( seq
              rem
              ( case remaining of
                  [] -> (L.reverse acc, rem, blk)
                  (key, value) : rest ->
                    case replaceUsesIn packed fuel blk rem value of
                      (val, rem1, blk1) -> go blk1 rem1 rest ((key, val) : acc)
              )
          )
   in go blocked replacements entries []

materializeSpineTriples ::
  forall a b.
  IntSet ->
  IntMap SpineReplacement ->
  [(a, b, UseTree)] ->
  ([(a, b, UseTree)], IntMap SpineReplacement, IntSet)
materializeSpineTriples = materializeSpineTriplesIn False

materializeSpineTriplesIn ::
  forall a b.
  Bool ->
  IntSet ->
  IntMap SpineReplacement ->
  [(a, b, UseTree)] ->
  ([(a, b, UseTree)], IntMap SpineReplacement, IntSet)
materializeSpineTriplesIn packed = materializeTriplesUnder packed 128

materializeTriplesUnder ::
  forall a b.
  Bool ->
  Int ->
  IntSet ->
  IntMap SpineReplacement ->
  [(a, b, UseTree)] ->
  ([(a, b, UseTree)], IntMap SpineReplacement, IntSet)
materializeTriplesUnder packed fuel blocked replacements entries =
  let go blk rem remaining acc =
        seq
          blk
          ( seq
              rem
              ( case remaining of
                  [] -> (L.reverse acc, rem, blk)
                  (k1, k2, value) : rest ->
                    case replaceUsesIn packed fuel blk rem value of
                      (val, rem1, blk1) -> go blk1 rem1 rest ((k1, k2, val) : acc)
              )
          )
   in go blocked replacements entries []

materializeSpineList ::
  IntSet ->
  IntMap SpineReplacement ->
  [UseTree] ->
  ([UseTree], IntMap SpineReplacement, IntSet)
materializeSpineList = materializeSpineListIn False

materializeSpineListIn packed = materializeListUnder packed 128

materializeListUnder packed fuel blocked replacements entries =
  let go blk rem remaining acc =
        seq
          blk
          ( seq
              rem
              ( case remaining of
                  [] -> (L.reverse acc, rem, blk)
                  value : rest ->
                    case replaceUsesIn packed fuel blk rem value of
                      (val, rem1, blk1) -> go blk1 rem1 rest (val : acc)
              )
          )
   in go blocked replacements entries []

materializeTreeToTerm :: IntSet -> IntMap SpineReplacement -> UseTree -> (CoreExpr, IntMap SpineReplacement, IntSet)
materializeTreeToTerm blocked replacements tree =
  seq
    blocked
    ( seq
        replacements
        ( if disjointUses replacements tree
            then (useTerm tree, replacements, blocked)
            else case useChildren tree of
              UseLeaf ->
                case useTerm tree of
                  CVar name ->
                    let key = nameId name
                     in case IM.lookup key replacements of
                          Just (RepeatReplacement value) -> materializeTreeToTerm blocked replacements value
                          Just (QueuedReplacements (value : rest)) ->
                            let nextRep =
                                  if L.null rest
                                    then IM.delete key replacements
                                    else IM.insert key (QueuedReplacements rest) replacements
                             in seq nextRep (materializeTreeToTerm blocked nextRep value)
                          _ -> (useTerm tree, replacements, blocked)
                  _ -> (useTerm tree, replacements, blocked)
              UseAbs name rep body ->
                case materializeTreeToTerm blocked replacements body of
                  (nextBody, nextRep, blk1) -> (CLam name rep nextBody, nextRep, blk1)
              UseApp function argument ->
                case materializeTreeToTerm blocked replacements function of
                  (fn, rem1, blk1) ->
                    case materializeTreeToTerm blk1 rem1 argument of
                      (arg, rem2, blk2) ->
                        case contractSubstCoreApp blk2 fn arg of
                          (term, blk3) -> (term, rem2, blk3)
              UseLet name rep value body ->
                case materializeTreeToTerm blocked replacements value of
                  (val, rem1, blk1) ->
                    case materializeTreeToTerm blk1 rem1 body of
                      (rest, rem2, blk2) -> (CLet name rep val rest, rem2, blk2)
              UseRec bindings body ->
                case materializeTriplesToTerm blocked replacements bindings of
                  (nextBindings, rem1, blk1) ->
                    case materializeTreeToTerm blk1 rem1 body of
                      (rest, rem2, blk2) -> (CLetRec nextBindings rest, rem2, blk2)
              UseCase subject mb rep alternatives ->
                case materializeTreeToTerm blocked replacements subject of
                  (subj, rem1, blk1) ->
                    case materializeAltsToTerm blk1 rem1 alternatives of
                      (alts, rem2, blk2) ->
                        case contractSubstCoreCase blk2 subj mb rep alts of
                          (term, blk3) -> (term, rem2, blk3)
              UseJoin kind j params rhs body ->
                case materializeTreeToTerm blocked replacements rhs of
                  (rhs', rem1, blk1) ->
                    case materializeTreeToTerm blk1 rem1 body of
                      (body', rem2, blk2) -> (CJoin kind j params rhs' body', rem2, blk2)
              UseJoinRec kind defs body ->
                case materializeTriplesToTerm blocked replacements defs of
                  (defs', rem1, blk1) ->
                    case materializeTreeToTerm blk1 rem1 body of
                      (body', rem2, blk2) -> (CJoinRec kind defs' body', rem2, blk2)
              UseJump j args ->
                case materializeListToTerm blocked replacements args of
                  (args', rem1, blk1) -> (CJump j args', rem1, blk1)
        )
    )

materializeTriplesToTerm ::
  forall a b.
  IntSet ->
  IntMap SpineReplacement ->
  [(a, b, UseTree)] ->
  ([(a, b, CoreExpr)], IntMap SpineReplacement, IntSet)
materializeTriplesToTerm blocked replacements entries =
  let go blk rem remaining acc =
        seq
          blk
          ( seq
              rem
              ( case remaining of
                  [] -> (L.reverse acc, rem, blk)
                  (k1, k2, value) : rest ->
                    case materializeTreeToTerm blk rem value of
                      (val, rem1, blk1) -> go blk1 rem1 rest ((k1, k2, val) : acc)
              )
          )
   in go blocked replacements entries []

materializeListToTerm ::
  IntSet ->
  IntMap SpineReplacement ->
  [UseTree] ->
  ([CoreExpr], IntMap SpineReplacement, IntSet)
materializeListToTerm blocked replacements entries =
  let go blk rem remaining acc =
        seq
          blk
          ( seq
              rem
              ( case remaining of
                  [] -> (L.reverse acc, rem, blk)
                  value : rest ->
                    case materializeTreeToTerm blk rem value of
                      (val, rem1, blk1) -> go blk1 rem1 rest (val : acc)
              )
          )
   in go blocked replacements entries []

materializePairsToTerm ::
  IntSet ->
  IntMap SpineReplacement ->
  [(XName, UseTree)] ->
  ([(XName, CoreExpr)], IntMap SpineReplacement, IntSet)
materializePairsToTerm blocked replacements entries =
  let go blk rem remaining acc =
        seq
          blk
          ( seq
              rem
              ( case remaining of
                  [] -> (L.reverse acc, rem, blk)
                  (key, value) : rest ->
                    case materializeTreeToTerm blk rem value of
                      (val, rem1, blk1) -> go blk1 rem1 rest ((key, val) : acc)
              )
          )
   in go blocked replacements entries []

materializeAltsToTerm ::
  IntSet ->
  IntMap SpineReplacement ->
  [(XPattern, UseTree)] ->
  ([CoreAlt], IntMap SpineReplacement, IntSet)
materializeAltsToTerm blocked replacements entries =
  let go blk rem remaining acc =
        seq
          blk
          ( seq
              rem
              ( case remaining of
                  [] -> (L.reverse acc, rem, blk)
                  (pattern, value) : rest ->
                    case materializeTreeToTerm blk rem value of
                      (val, rem1, blk1) -> go blk1 rem1 rest (CoreAlt pattern val : acc)
              )
          )
   in go blocked replacements entries []

data CheckedSpine = CheckedSpine UseTree [SpineFrame] (IntMap SpineReplacement) CheckedStats Bool !TailState

data BuiltTermFrame = BuiltTermLet XName RuntimeRep CoreExpr | BuiltTermRec [(XName, RuntimeRep, CoreExpr)]

beginSpineWith :: TailState -> UseTree -> CheckedSpine
beginSpineWith st body = CheckedSpine body [] IM.empty (beginStats body) False st

beginSpine :: UseTree -> CheckedSpine
beginSpine body = beginSpineWith emptyTailState body

spineTailState :: CheckedSpine -> TailState
spineTailState (CheckedSpine _ _ _ _ _ st) = st

rebuildSpineFrames :: UseTree -> [SpineFrame] -> UseTree
rebuildSpineFrames = rebuildSpineFramesIn False

rebuildSpineFramesIn packed body revFrames =
  L.foldlStrict
    ( \acc frame ->
        let next =
              case frame of
                FrameLet name rep value -> useLetRepIn packed name rep value acc
                FrameRec bindings -> useRecRepIn packed bindings acc
         in forceUses next
    )
    body
    revFrames

materializeFrames :: IntSet -> IntMap SpineReplacement -> [SpineFrame] -> UseTree -> (UseTree, IntMap SpineReplacement, IntSet)
materializeFrames = materializeFramesIn False

materializeFramesIn packed blocked replacements frames base =
  let go blk rem remaining acc =
        seq
          blk
          ( seq
              rem
              ( if IM.null rem
                  then (rebuildSpineFramesIn packed (rebuildSpineFramesIn packed base (L.reverse remaining)) acc, rem, blk)
                  else case remaining of
                    [] ->
                      case materializeSpineTreeIn packed blk rem base of
                        (body, remFinal, blkFinal) -> (rebuildSpineFramesIn packed body acc, remFinal, blkFinal)
                    FrameLet name rep value : rest ->
                      case materializeSpineTreeIn packed blk rem value of
                        (val, rem1, blk1) -> go blk1 rem1 rest (FrameLet name rep val : acc)
                    FrameRec bindings : rest ->
                      case materializeSpineTriplesIn packed blk rem bindings of
                        (nextBindings, rem1, blk1) -> go blk1 rem1 rest (FrameRec nextBindings : acc)
              )
          )
   in go blocked replacements frames []

materializeSpineWithState :: CheckedSpine -> (UseTree, TailState)
materializeSpineWithState = materializeSpineWithStateIn False

materializeSpineWithStateIn packed (CheckedSpine base frames replacements _ _ tailState) =
  if IM.null replacements
    then (rebuildSpineFramesIn packed base (L.reverse frames), tailState)
    else case materializeFramesIn packed (tailBlocked tailState) replacements frames base of
      (tree, _, blkFinal) ->
        let nextSt =
              if IS.size blkFinal == IS.size (tailBlocked tailState)
                then tailState
                else withTailBlocked blkFinal tailState
         in (tree, nextSt)

materializeSpine :: CheckedSpine -> UseTree
materializeSpine spine = L.fst (materializeSpineWithState spine)

rebuildTermFrame :: CoreExpr -> BuiltTermFrame -> CoreExpr
rebuildTermFrame body frame = case frame of
  BuiltTermLet name rep value -> CLet name rep value body
  BuiltTermRec bindings -> CLetRec bindings body

rebuildTermFrames :: CoreExpr -> [BuiltTermFrame] -> CoreExpr
rebuildTermFrames = L.foldlStrict rebuildTermFrame

materializeFramesTerm :: IntSet -> IntMap SpineReplacement -> [SpineFrame] -> UseTree -> (CoreExpr, IntMap SpineReplacement, IntSet)
materializeFramesTerm blocked replacements frames base =
  let go blk rem remaining acc =
        seq
          blk
          ( seq
              rem
              ( if IM.null rem
                  then
                    let untouched =
                          L.foldlStrict
                            ( \cur frame ->
                                case frame of
                                  FrameLet name rep value -> CLet name rep (useTerm value) cur
                                  FrameRec bindings -> CLetRec (L.map (\(n, r, v) -> (n, r, useTerm v)) bindings) cur
                            )
                            (useTerm base)
                            (L.reverse remaining)
                     in (rebuildTermFrames untouched acc, rem, blk)
                  else case remaining of
                    [] ->
                      case materializeTreeToTerm blk rem base of
                        (body, remFinal, blkFinal) -> (rebuildTermFrames body acc, remFinal, blkFinal)
                    FrameLet name rep value : rest ->
                      case materializeTreeToTerm blk rem value of
                        (val, rem1, blk1) -> go blk1 rem1 rest (BuiltTermLet name rep val : acc)
                    FrameRec bindings : rest ->
                      case materializeTriplesToTerm blk rem bindings of
                        (nextBindings, rem1, blk1) -> go blk1 rem1 rest (BuiltTermRec nextBindings : acc)
              )
          )
   in go blocked replacements frames []

materializeSpineTermWithState :: CheckedSpine -> (CoreExpr, TailState)
materializeSpineTermWithState (CheckedSpine base frames replacements _ _ tailState) =
  if IM.null replacements
    then
      ( L.foldlStrict
          ( \acc frame ->
              case frame of
                FrameLet name rep value -> CLet name rep (useTerm value) acc
                FrameRec bindings -> CLetRec (L.map (\(n, r, v) -> (n, r, useTerm v)) bindings) acc
          )
          (useTerm base)
          (L.reverse frames),
        tailState
      )
    else case materializeFramesTerm (tailBlocked tailState) replacements frames base of
      (term, _, blkFinal) ->
        let nextSt =
              if IS.size blkFinal == IS.size (tailBlocked tailState)
                then tailState
                else withTailBlocked blkFinal tailState
         in (term, nextSt)

materializeSpineTerm :: CheckedSpine -> CoreExpr
materializeSpineTerm spine = L.fst (materializeSpineTermWithState spine)

spineCannotSinkSingleUse :: XName -> CheckedSpine -> Bool
spineCannotSinkSingleUse name (CheckedSpine base frames replacements _ _ _) =
  let walk remaining =
        case remaining of
          [] ->
            if disjointUses replacements base
              then L.not (singleUseIOPath name False base || singleUseBranchPath name False base)
              else False
          FrameRec _ : _ -> True
          FrameLet _ _ val : rest ->
            if L.not (disjointUses replacements val)
              then False
              else
                if usesName name val
                  then L.not (singleUseIOPath name False val)
                  else walk rest
   in walk frames

-- Do not clone nested lambdas or recursive groups. An earlier pass can
-- also expose a selector case before its constructor is known. Allow
-- ordinary projection to resolve it before considering the wrapper again.
hasForbiddenTailForm :: CoreExpr -> Bool
hasForbiddenTailForm expression = case expression of
  CLam _ _ _ -> True
  CLetRec _ _ -> True
  CJoinRec _ _ _ -> True
  CApp fn arg -> hasForbiddenTailForm fn || hasForbiddenTailForm arg
  CLet _ _ rhs body -> hasForbiddenTailForm rhs || hasForbiddenTailForm body
  CJoin _ _ _ rhs body -> hasForbiddenTailForm rhs || hasForbiddenTailForm body
  CJump _ args -> L.any hasForbiddenTailForm args
  CCase scrut _ _ alts ->
    returnsField alts || hasForbiddenTailForm scrut || L.any (\(CoreAlt _ arm) -> hasForbiddenTailForm arm) alts
  _ -> False

-- True iff the wrapper body passes through at least one control-flow branch
-- (PIfThenElse or non-seq CCase) and directly returns a parameter in tail position.
hasTailForwardedParam :: IntSet -> CoreExpr -> Bool
hasTailForwardedParam paramIds0 expression =
  let go branched active expr =
        if IS.null active
          then False
          else case expr of
            CVar p -> branched && IS.member (nameId p) active
            CLet n _ _ body -> go branched (IS.delete (nameId n) active) body
            CJoin _ j _ _ body -> go branched (IS.delete (nameId j) active) body
            CCase _ mb _ alts ->
              case IR.isSeqCore expr of
                Just (_, second) -> go branched active second
                Nothing ->
                  let baseActive = case mb of
                        Nothing -> active
                        Just n -> IS.delete (nameId n) active
                   in L.any
                        ( \(CoreAlt pat arm) ->
                            let armActive =
                                  L.foldlStrict (\s n -> IS.delete (nameId n) s) baseActive (X.patternNames pat)
                             in go True armActive arm
                        )
                        alts
            CApp _ _ -> case applications expr of
              (CPrim PIfThenElse, [_, yes, no]) ->
                go True active yes || go True active no
              (CPrim PSeq, [_, second]) ->
                go branched active second
              _ -> False
            _ -> False
   in go False paramIds0 expression

-- Count saturated direct calls (>= arity args) to target in a UseTree.
-- Returns Nothing immediately on any bare/escaped/unsaturated/jump occurrence.
-- Shadowing rules match exactUseCount identically.
countSaturatedUses :: XName -> Int -> UseTree -> Maybe Int
countSaturatedUses target arity tree0 =
  let addMaybe a mb = case mb of
        Nothing -> Nothing
        Just b -> let s = a + b in seq s (Just s)
      addList acc xs = case (acc, xs) of
        (Nothing, _) -> Nothing
        (Just n, []) -> Just n
        (Just n, a : rest) -> addList (addMaybe n (go a)) rest
      go tree =
        if useCount target tree == 0
          then Just 0
          else case useChildren tree of
            UseLeaf -> Nothing
            UseAbs bound _ body ->
              if eqName target bound then Just 0 else go body
            UseApp _ _ ->
              case useApplications [] tree of
                (fn, args) ->
                  case useTerm fn of
                    CVar actual ->
                      if eqName target actual
                        then
                          if L.length args < arity
                            then Nothing
                            else addList (Just 1) args
                        else addList (Just 0) args
                    _ ->
                      case go fn of
                        Nothing -> Nothing
                        Just nFn -> addList (Just nFn) args
            UseLet bound _ value body ->
              case go value of
                Nothing -> Nothing
                Just nVal ->
                  if eqName target bound
                    then Just nVal
                    else addMaybe nVal (go body)
            UseRec bindings body ->
              if L.any (\(n, _, _) -> eqName target n) bindings
                then Just 0
                else case go body of
                  Nothing -> Nothing
                  Just nBody ->
                    L.foldlStrict
                      ( \acc (_, _, v) -> case acc of
                          Nothing -> Nothing
                          Just n -> addMaybe n (go v)
                      )
                      (Just nBody)
                      bindings
            UseCase subject mb _ alts ->
              case go subject of
                Nothing -> Nothing
                Just nSubj ->
                  if case mb of Just n -> eqName target n; Nothing -> False
                    then Just nSubj
                    else
                      L.foldlStrict
                        ( \acc (pat, b) -> case acc of
                            Nothing -> Nothing
                            Just n ->
                              if L.any (eqName target) (X.patternNames pat)
                                then Just n
                                else addMaybe n (go b)
                        )
                        (Just nSubj)
                        alts
            UseJoin _ j ps rhs body ->
              let rhsRes =
                    if L.any (\(_, p) -> eqName target p) ps
                      then Just 0
                      else go rhs
               in case rhsRes of
                    Nothing -> Nothing
                    Just nRhs ->
                      if eqName target j then Just nRhs else addMaybe nRhs (go body)
            UseJoinRec _ defs body ->
              if L.any (\(j, _, _) -> eqName target j) defs
                then Just 0
                else case go body of
                  Nothing -> Nothing
                  Just nBody ->
                    L.foldlStrict
                      ( \acc (_, ps, rhs) -> case acc of
                          Nothing -> Nothing
                          Just n ->
                            if L.any (\(_, p) -> eqName target p) ps
                              then Just n
                              else addMaybe n (go rhs)
                      )
                      (Just nBody)
                      defs
            UseJump j args ->
              if eqName target j then Nothing else addList (Just 0) args
   in go tree0

-- Scan the complete effective CheckedStats environment (base + all retained
-- frames and queued replacement representative trees with multiplicities).
statsSaturatedCount :: CheckedStats -> XName -> Int -> Maybe Int
statsSaturatedCount (CheckedStats base removed added) target arity =
  let tid = nameId target
      baseRes = if IS.member tid removed then Just 0 else countSaturatedUses target arity base
      walk total entries = case entries of
        [] -> Just total
        (multiplicity, tree) : rest ->
          if multiplicity <= 0
            then walk total rest
            else
              if L.not (memberUseId tid tree)
                then walk total rest
                else case countSaturatedUses target arity tree of
                  Nothing -> Nothing
                  Just c ->
                    let next = total + (multiplicity * c)
                     in seq next (walk next rest)
   in case baseRes of
        Nothing -> Nothing
        Just bCount -> case IM.lookup tid added of
          Nothing -> Just bCount
          Just entries -> walk bCount entries

-- Follow only tail positions. In particular neither an application
-- argument nor a let RHS is a tail position of the surrounding expression.
-- A named local function has its own tail positions, even inside a let.
tailCallWhere :: Bool -> (UseTree -> Bool) -> (XName -> [UseTree] -> Bool) -> UseTree -> Bool
tailCallWhere localFunctions relevant accept tree =
  let go = tailCallWhere localFunctions relevant accept
      worker rhs = case useChildren rhs of
        UseAbs _ _ body -> go body
        _ -> False
   in relevant tree && case useChildren tree of
        UseAbs _ _ body -> localFunctions && go body
        UseLet _ _ rhs body -> go body || (localFunctions && worker rhs)
        UseRec defs body -> go body || (localFunctions && L.any (\(_, _, rhs) -> worker rhs) defs)
        UseJoin _ _ _ rhs body -> go body || (localFunctions && go rhs)
        UseJoinRec _ defs body -> go body || (localFunctions && L.any (\(_, _, rhs) -> go rhs) defs)
        UseCase _ _ _ alts -> L.any (\(_, arm) -> go arm) alts
        UseApp _ _ -> case useApplications [] tree of
          (operator, args) -> case (useTerm operator, args) of
            (CVar callee, _) -> accept callee args
            (CPrim PIfThenElse, [_, yes, no]) -> go yes || go no
            (CPrim PSeq, [_, second]) -> go second
            _ -> False
        _ -> False

-- An exactly saturated call must forward a real call to tail position.
-- Queued substitutions and retained RHSs still count towards the cost and
-- escape checks, but cannot establish a tail position in the caller.
exposesTailCall :: CheckedStats -> XName -> [XName] -> UseTree -> Bool
exposesTailCall (CheckedStats base removed _) name params value =
  let peel tree = case useChildren tree of
        UseAbs _ _ body -> peel body
        _ -> tree
      body = peel value
      -- A non-tail occurrence keeps the argument live as a thunk. The
      -- branch-path predicate checks all uses, even in different arms.
      forwarded (param, argument) =
        usesName param body
          && singleUseBranchPath param False body
          && tailCallWhere False (\_ -> True) (\callee _ -> L.not (eqName callee name)) argument
      witness callee args =
        eqName callee name && L.length args == L.length params && L.any forwarded (L.zip params args)
   in IS.notMember (nameId name) removed && tailCallWhere True (usesName name) witness base

-- Independent eligibility gate for local bounded tail-preserving wrappers.
-- Covers both (<= 24 nodes with branchesToFreeValues) and (25..32 nodes)
-- without altering global smallValue.
addCountKeys :: IntMap UseCount -> IntSet -> IntSet
addCountKeys (IntMap tree) base =
  let go acc t =
        seq
          acc
          ( case t of
              IntMapNil -> acc
              IntMapTip k _ -> IS.insert k acc
              IntMapBin _ _ l r -> let acc1 = go acc l in seq acc1 (go acc1 r)
          )
   in go base tree

replacementFreeIds :: IntMap SpineReplacement -> IntSet
replacementFreeIds (IntMap tree) =
  let add rep acc = case rep of
        RepeatReplacement t -> addUseKeys t acc
        QueuedReplacements (t : _) -> addUseKeys t acc
        QueuedReplacements [] -> acc
      go acc t =
        seq
          acc
          ( case t of
              IntMapNil -> acc
              IntMapTip _ rep -> add rep acc
              IntMapBin _ _ l r -> let acc1 = go acc l in seq acc1 (go acc1 r)
          )
   in go IS.empty tree

eligibleTailWrapper :: TailState -> Bool -> Bool -> XName -> UseTree -> CheckedStats -> Maybe (Int, Int, IntSet)
eligibleTailWrapper (TailState budget blocked facts) noShadow isSat name value stats =
  if budget <= 0 || L.not noShadow || isSat || IS.member (nameId name) blocked
    then Nothing
    else
      let term = useTerm value
          (params, lamBody) = lambdas term
          arity = L.length params
          remSize = remainingSize 32 term
       in if arity
            < 1
            || arity
            > 4
            || remSize
            < 0
            || hasForbiddenTailForm lamBody
            || L.not (hasTailForwardedParam (IS.fromList (L.map nameId params)) lamBody)
            || L.not (disjointUses facts value)
            then Nothing
            else
              let wSize = 32 - remSize
                  maxUses = if wSize <= 24 then 16 else 8
                  maxProd = if wSize <= 24 then 320 else 256
                  exactUses = statsExactCount stats name
                  cost = wSize * exactUses
               in if exactUses
                    < 2
                    || exactUses
                    > maxUses
                    || cost
                    > maxProd
                    || cost
                    > budget
                    then Nothing
                    else case statsSaturatedCount stats name arity of
                      Just verified ->
                        if verified == exactUses && exposesTailCall stats name params value
                          then Just (exactUses, cost, addUseKeys value blocked)
                          else Nothing
                      Nothing -> Nothing

spineCanSpecializeWith :: IntSet -> XName -> UseTree -> CheckedSpine -> Bool
spineCanSpecializeWith repFree name value (CheckedSpine base frames replacements stats@(CheckedStats _ removed added) _ tailState) =
  if blockedBinding (tailBlocked tailState) name value
    then False
    else case lambdas (useTerm value) of
      ([], _) -> False
      (parameters, inner) ->
        let arity = L.length parameters
            nid = nameId name
            outer wanted = statsCount stats wanted > 0
            useIndexed = IS.notMember nid repFree && IS.notMember nid removed
            baseReady = usesName name base && disjointUses replacements base
         in if isSatRecursiveBody inner
              then
                let step acc tree =
                      if disjointUses replacements tree
                        then mergeCommonSatCalls acc (commonSatCallsUsing name arity outer tree)
                        else acc
                    walkAdded acc entries = case acc of
                      DifferentSatCalls -> False
                      _ -> case entries of
                        [] -> True
                        (_, tree) : rest -> walkAdded (step acc tree) rest
                    walkFrames acc remaining = case acc of
                      DifferentSatCalls -> False
                      _ -> case remaining of
                        [] -> True
                        FrameLet _ _ val : rest -> walkFrames (step acc val) rest
                        FrameRec bindings : rest -> walkFrames (walkDefs acc bindings) rest
                    walkDefs acc defs = case acc of
                      DifferentSatCalls -> DifferentSatCalls
                      _ -> case defs of
                        [] -> acc
                        (_, _, val) : rest -> walkDefs (step acc val) rest
                 in if useIndexed
                      then walkAdded (if baseReady then step NoCommonSatCalls base else NoCommonSatCalls) (IM.findWithDefault [] nid added)
                      else walkFrames (step NoCommonSatCalls base) frames
              else
                let step acc tree =
                      if disjointUses replacements tree
                        then mergeCommonCalls acc (commonCallsUsing name arity outer tree)
                        else acc
                    walkAdded acc entries = case acc of
                      DifferentCalls -> False
                      _ -> case entries of
                        [] -> True
                        (_, tree) : rest -> walkAdded (step acc tree) rest
                    walkFrames acc remaining = case acc of
                      DifferentCalls -> False
                      _ -> case remaining of
                        [] -> True
                        FrameLet _ _ val : rest -> walkFrames (step acc val) rest
                        FrameRec bindings : rest -> walkFrames (walkDefs acc bindings) rest
                    walkDefs acc defs = case acc of
                      DifferentCalls -> DifferentCalls
                      _ -> case defs of
                        [] -> acc
                        (_, _, val) : rest -> walkDefs (step acc val) rest
                 in if useIndexed
                      then walkAdded (if baseReady then step NoCommonCalls base else NoCommonCalls) (IM.findWithDefault [] nid added)
                      else walkFrames (step NoCommonCalls base) frames

spineCanSpecialize :: XName -> UseTree -> CheckedSpine -> Bool
spineCanSpecialize name value spine@(CheckedSpine _ _ replacements _ _ _) =
  spineCanSpecializeWith (if IM.null replacements then IS.empty else replacementFreeIds replacements) name value spine

delayCheckedSpine :: XName -> RuntimeRep -> UseTree -> CheckedSpine -> Fresh CheckedSpine
delayCheckedSpine = delayCheckedSpineWith statsCount

delayCheckedSpineWith :: (CheckedStats -> XName -> Int) -> XName -> RuntimeRep -> UseTree -> CheckedSpine -> Fresh CheckedSpine
delayCheckedSpineWith classify name rep value spine@(CheckedSpine _ _ replacements _ _ _) = do
  let repFree0 = if IM.null replacements then IS.empty else replacementFreeIds replacements
  (next, _) <- delayCheckedSpineStep classify repFree0 name rep value spine
  freshPure next

delayCheckedSpineStep :: (CheckedStats -> XName -> Int) -> IntSet -> XName -> RuntimeRep -> UseTree -> CheckedSpine -> Fresh (CheckedSpine, IntSet)
delayCheckedSpineStep = delayCheckedSpineStepIn False

delayCheckedSpineStepIn packed classify repFree name rep value spine@(CheckedSpine base frames replacements stats legacy tailState) =
  let term = useTerm value
      nid = nameId name
      blocked = tailBlocked tailState
      blockedSelf = blockedBinding blocked name value
      tailState0 =
        if blockedSelf
          then case term of
            CVar target -> withTailBlocked (IS.insert (nameId target) blocked) tailState
            _ -> tailState
          else tailState
      spine0 = CheckedSpine base frames replacements stats legacy tailState0
      noShadowFor curRep curStats =
        IS.notMember nid (statsRemoved curStats)
          && L.not (usesName name value)
          && disjointUses curRep value
      noShadow = noShadowFor replacements stats
      uses = if IM.null replacements && L.null frames then useCount name base else classify stats name
      queueEntryOn curBase curFrames curRep curStats curSt curRF entry count repTree nextLegacy =
        let nextReplacements = IM.insert nid entry curRep
            nextStats = updateStats nid count repTree curStats
            nextRF = addUseKeys repTree curRF
         in seq nextReplacements (seq nextStats (seq nextRF (CheckedSpine curBase curFrames nextReplacements nextStats nextLegacy curSt, nextRF)))
      queueEntryWith curSt entry count repTree nextLegacy =
        queueEntryOn base frames replacements stats curSt repFree entry count repTree nextLegacy
      queueEntry entry count repTree nextLegacy =
        queueEntryWith tailState0 entry count repTree nextLegacy
      retainFrameOn curBase curFrames curRep curStats curLegacy curSt curRF =
        let nextStats = updateStats nid 1 value curStats
         in seq nextStats (CheckedSpine curBase (FrameLet name rep value : curFrames) curRep nextStats curLegacy curSt, curRF)
      retainFrame = retainFrameOn base frames replacements stats legacy tailState0 repFree
      -- Peel a full contiguous UseLet prefix out of a binding's RHS via strict
      -- tail recursion and feed every floated binding straight through
      -- foldSpineSteps (O(1) C stack, no non-tail recursion or thunk chain).
      floatLetSpineOn curSpine@(CheckedSpine _ _ _ curStats _ _) curRF val =
        let peel revSteps cur =
              seq
                revSteps
                ( case useChildren cur of
                    UseLet inner innerRep a b ->
                      if IS.notMember (nameId inner) (statsRemoved curStats)
                        && classify curStats inner
                        == 0
                        && L.not (eqName inner name)
                        then peel (FrameLet inner innerRep a : revSteps) b
                        else (revSteps, cur)
                    _ -> (revSteps, cur)
                )
         in case peel [] val of
              (revSteps, leaf) ->
                Fresh
                  ( \seed ->
                      case runFresh (delayCheckedSpineStepIn packed classify curRF name rep leaf curSpine) seed of
                        ((afterLeaf, rf1), seed1) ->
                          case foldSpineStepsLoopIn packed classify revSteps afterLeaf rf1 seed1 of
                            (finalSp, finalRF, seed2) -> ((finalSp, finalRF), seed2)
                  )
      fallbackOn curSpine = do
        let (materialized, curSt) = materializeSpineWithStateIn packed curSpine
        (result, blk1) <- rewriteUsedForWithBlockedIn packed (tailBlocked curSt) True (useLetRepIn packed name rep value materialized)
        freshPure (beginSpineWith (withTailBlocked blk1 curSt) result, IS.empty)
      fallback = fallbackOn spine
      isSmall = smallValue term
      isSat = isSatRecursiveValue term
      constructorValue = case term of
        CApp _ _ -> isSmall
        _ -> False
      afterMoveNothing curSpine@(CheckedSpine curBase curFrames curRep curStats curLegacy curSt) curRF =
        let curNoShadow = noShadowFor curRep curStats
         in if isSmall
              then
                if curNoShadow
                  then case term of
                    CLam _ _ _ ->
                      if L.not isSat && statsWitness curStats name
                        then do
                          (copied, blk1) <- copyIntBlocked (tailBlocked curSt) IM.empty term
                          let indexed = indexUsesIn packed copied
                          freshPure
                            ( queueEntryOn
                                curBase
                                curFrames
                                curRep
                                curStats
                                (withTailBlocked blk1 curSt)
                                curRF
                                (QueuedReplacements [indexed])
                                1
                                indexed
                                True
                            )
                        else fallbackOn curSpine
                    _ ->
                      freshPure
                        ( queueEntryOn
                            curBase
                            curFrames
                            curRep
                            curStats
                            curSt
                            curRF
                            (RepeatReplacement value)
                            1
                            value
                            False
                        )
                  else fallbackOn curSpine
              else case term of
                CLam _ _ _ ->
                  if L.not isSat && curNoShadow && statsWitness curStats name
                    then do
                      (copied, blk1) <- copyIntBlocked (tailBlocked curSt) IM.empty term
                      let indexed = indexUsesIn packed copied
                      freshPure
                        ( queueEntryOn
                            curBase
                            curFrames
                            curRep
                            curStats
                            (withTailBlocked blk1 curSt)
                            curRF
                            (QueuedReplacements [indexed])
                            1
                            indexed
                            True
                        )
                    else fallbackOn curSpine
                _ ->
                  if curNoShadow && spineCannotSinkSingleUse name curSpine
                    then case useChildren value of
                      UseLet inner _ _ _ ->
                        if IS.notMember (nameId inner) (statsRemoved curStats)
                          && classify curStats inner
                          == 0
                          && L.not (eqName inner name)
                          then floatLetSpineOn curSpine curRF value
                          else fallbackOn curSpine
                      UseRec [_] _ -> fallbackOn curSpine
                      _ -> freshPure (retainFrameOn curBase curFrames curRep curStats curLegacy curSt curRF)
                    else fallbackOn curSpine
   in if uses == 0
        then freshPure (spine, repFree)
        else
          if blockedSelf && L.not (atom term)
            then
              if noShadow
                then freshPure (retainFrameOn base frames replacements stats legacy tailState repFree)
                else
                  let (materialized, st1) = materializeSpineWithStateIn packed spine
                   in freshPure (beginSpineWith st1 (useLetRepIn packed name rep value materialized), IS.empty)
            else
              if uses == 1 && constructorValue
                then
                  if noShadow
                    then freshPure (queueEntry (RepeatReplacement value) 1 value True)
                    else fallback
                else
                  if uses == 1 && L.not legacy && L.null frames
                    then
                      if IM.null replacements
                        then case moveSingleUseWithBlockedIn packed (tailBlocked tailState0) name value base of
                          Just (result, blk1) -> freshPure (beginSpineWith (withTailBlocked blk1 tailState0) result, IS.empty)
                          Nothing -> afterMoveNothing spine0 repFree
                        else
                          let (materialized, st1) = materializeSpineWithStateIn packed spine
                           in delayCheckedSpineStepIn packed classify IS.empty name rep value (beginSpineWith st1 materialized)
                    else
                      if isSmall && (uses < 2 || L.not (branchesToFreeValues value))
                        then
                          if noShadow
                            then case term of
                              CLam _ _ _ ->
                                if L.not isSat && statsWitness stats name
                                  then do
                                    let exactUses = statsExactCount stats name
                                    (indexed, blk1) <- copyIntBlockedManyIn packed (tailBlocked tailState0) term exactUses
                                    freshPure (queueEntryWith (withTailBlocked blk1 tailState0) (QueuedReplacements indexed) exactUses (L.head indexed) (exactUses < 4))
                                  else fallback
                              _ ->
                                let exactUses = statsExactCount stats name
                                 in seq exactUses (freshPure (queueEntry (RepeatReplacement value) exactUses value False))
                            else fallback
                        else
                          if uses == 1
                            then case term of
                              CLam _ _ _ ->
                                if L.not isSat && noShadow && statsWitness stats name
                                  then do
                                    (copied, blk1) <- copyIntBlocked (tailBlocked tailState0) IM.empty term
                                    let indexed = indexUsesIn packed copied
                                    freshPure (queueEntryWith (withTailBlocked blk1 tailState0) (QueuedReplacements [indexed]) 1 indexed True)
                                  else fallback
                              _ ->
                                if noShadow && spineCannotSinkSingleUse name spine0
                                  then case useChildren value of
                                    UseLet inner _ _ _ ->
                                      if IS.notMember (nameId inner) (statsRemoved stats)
                                        && classify stats inner
                                        == 0
                                        && L.not (eqName inner name)
                                        then floatLetSpineOn spine0 repFree value
                                        else fallback
                                    UseRec [_] _ -> fallback
                                    _ -> freshPure retainFrame
                                  else fallback
                            else
                              -- uses >= 2 and not smallValue (or branchesToFreeValues)
                              case useChildren value of
                                UseAbs _ _ _ ->
                                  case eligibleTailWrapper tailState0 noShadow isSat name value stats of
                                    Just (exactUses, cost, blkWithFree) -> do
                                      (indexed, blk1) <- copyIntBlockedManyIn packed blkWithFree term exactUses
                                      let nextSt = withTailBlocked blk1 (withTailBudget (tailBudget tailState0 - cost) tailState0)
                                       in seq nextSt (freshPure (queueEntryWith nextSt (QueuedReplacements indexed) exactUses (L.head indexed) (exactUses < 4)))
                                    Nothing ->
                                      if L.not isSat && statsWitness stats name
                                        then
                                          if noShadow
                                            then freshPure retainFrame
                                            else
                                              let (materialized, st1) = materializeSpineWithStateIn packed spine0
                                               in freshPure (beginSpineWith st1 (useLetRepIn packed name rep value materialized), IS.empty)
                                        else
                                          if noShadow && L.not (spineCanSpecializeWith repFree name value spine0)
                                            then freshPure retainFrame
                                            else do
                                              let (materialized, st1) = materializeSpineWithStateIn packed spine0
                                              shared <- specializeSharedValueRepWithBlockedForIn packed True (tailBlocked st1) name rep value materialized
                                              freshPure
                                                ( case shared of
                                                    Just (result, blk1) -> (beginSpineWith (withTailBlocked blk1 st1) result, IS.empty)
                                                    Nothing ->
                                                      if noShadow
                                                        then retainFrame
                                                        else (beginSpineWith st1 (useLetRepIn packed name rep value materialized), IS.empty)
                                                )
                                UseLet inner _ _ _ ->
                                  if noShadow
                                    && IS.notMember (nameId inner) (statsRemoved stats)
                                    && classify stats inner
                                    == 0
                                    && L.not (eqName inner name)
                                    then floatLetSpineOn spine0 repFree value
                                    else fallback
                                UseRec [_] _ -> fallback
                                _ ->
                                  if noShadow
                                    then freshPure retainFrame
                                    else fallback

queueExpandableBindingsWith :: IntSet -> [(XName, RuntimeRep, UseTree)] -> CheckedSpine -> Fresh (CheckedSpine, IntSet)
queueExpandableBindingsWith = queueExpandableBindingsWithIn False

queueExpandableBindingsWithIn packed repFree items spine =
  seq
    repFree
    ( case items of
        [] -> freshPure (spine, repFree)
        (name, _, value) : rest ->
          case spine of
            CheckedSpine base frames replacements stats legacy tailState ->
              let nid = nameId name
                  term = useTerm value
                  exactUses = statsExactCount stats name
                  blocked = tailBlocked tailState
                  tailState0 =
                    if IS.member nid blocked
                      then case term of
                        CVar target -> withTailBlocked (IS.insert (nameId target) blocked) tailState
                        _ -> tailState
                      else tailState
               in if exactUses == 0
                    then
                      let nextStats = maskStats nid stats
                       in seq nextStats (queueExpandableBindingsWithIn packed repFree rest (CheckedSpine base frames replacements nextStats legacy tailState0))
                    else case term of
                      CLam _ _ _ -> do
                        (indexed, blk1) <- copyIntBlockedManyIn packed (tailBlocked tailState0) term exactUses
                        let repHead = L.head indexed
                            nextReplacements = IM.insert nid (QueuedReplacements indexed) replacements
                            nextStats = updateStats nid exactUses repHead stats
                            nextRF = addUseKeys repHead repFree
                            nextSt = withTailBlocked blk1 tailState0
                        seq
                          nextReplacements
                          ( seq
                              nextStats
                              ( seq
                                  nextRF
                                  (queueExpandableBindingsWithIn packed nextRF rest (CheckedSpine base frames nextReplacements nextStats legacy nextSt))
                              )
                          )
                      _ ->
                        let nextReplacements = IM.insert nid (RepeatReplacement value) replacements
                            nextStats = updateStats nid exactUses value stats
                            nextRF = addUseKeys value repFree
                         in seq
                              nextReplacements
                              ( seq
                                  nextStats
                                  ( seq
                                      nextRF
                                      (queueExpandableBindingsWithIn packed nextRF rest (CheckedSpine base frames nextReplacements nextStats legacy tailState0))
                                  )
                              )
    )

queueExpandableBindings :: [(XName, RuntimeRep, UseTree)] -> CheckedSpine -> Fresh CheckedSpine
queueExpandableBindings items spine@(CheckedSpine _ _ replacements _ _ _) = do
  let repFree0 = if IM.null replacements then IS.empty else replacementFreeIds replacements
  (next, _) <- queueExpandableBindingsWith repFree0 items spine
  freshPure next

delayCheckedRecSpine :: [(XName, RuntimeRep, UseTree)] -> CheckedSpine -> Fresh CheckedSpine
delayCheckedRecSpine = delayCheckedRecSpineWith statsCount

delayCheckedRecSpineWith :: (CheckedStats -> XName -> Int) -> [(XName, RuntimeRep, UseTree)] -> CheckedSpine -> Fresh CheckedSpine
delayCheckedRecSpineWith classify bindings spine@(CheckedSpine _ _ replacements _ _ _) = do
  let repFree0 = if IM.null replacements then IS.empty else replacementFreeIds replacements
  (next, _) <- delayCheckedRecSpineStep classify repFree0 bindings spine
  freshPure next

delayCheckedRecSpineStep :: (CheckedStats -> XName -> Int) -> IntSet -> [(XName, RuntimeRep, UseTree)] -> CheckedSpine -> Fresh (CheckedSpine, IntSet)
delayCheckedRecSpineStep = delayCheckedRecSpineStepIn False

delayCheckedRecSpineStepIn packed classify repFree bindings spine@(CheckedSpine base frames replacements stats legacy tailState) =
  if L.null bindings
    then freshPure (spine, repFree)
    else
      let removed = statsRemoved stats
          blocked = tailBlocked tailState
          shadowed =
            L.any
              ( \(name, _, value) ->
                  IS.member (nameId name) removed || L.not (disjointUses replacements value)
              )
              bindings
          group = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty bindings
          freeOfGroup value = freeOfUses group value
          bindingUses name = L.foldlStrict (\acc (_, _, v) -> acc + useCount name v) 0 bindings
          isExpandable (name, _, value) =
            smallValue (useTerm value)
              && (atom (useTerm value) || L.not (blockedBinding blocked name value))
              && (L.not (branchesToFreeValues value) || (classify stats name + bindingUses name < 2))
              && freeOfGroup value
          expandable = L.filter isExpandable bindings
          hasBlockedNonAtom =
            L.any
              (\(name, _, value) -> blockedBinding blocked name value && L.not (atom (useTerm value)))
              bindings
       in if shadowed
            then
              if hasBlockedNonAtom
                then
                  let (materialized, st1) = materializeSpineWithStateIn packed spine
                   in freshPure (beginSpineWith st1 (useRecRepIn packed bindings materialized), IS.empty)
                else do
                  let (materialized, st1) = materializeSpineWithStateIn packed spine
                  (result, blk1) <- rewriteUsedForWithBlockedIn packed (tailBlocked st1) True (useRecRepIn packed bindings materialized)
                  freshPure (beginSpineWith (withTailBlocked blk1 st1) result, IS.empty)
            else
              if L.null expandable
                then
                  let nextStats = updateStatsRec bindings stats
                   in seq nextStats (freshPure (CheckedSpine base (FrameRec bindings : frames) replacements nextStats legacy tailState, repFree))
                else
                  let names = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty expandable
                      keep = L.filter (\(name, _, _) -> IS.notMember (nameId name) names) bindings
                      withKeep =
                        if L.null keep
                          then CheckedSpine base frames replacements stats False tailState
                          else
                            let nextStats = updateStatsRec keep stats
                             in seq nextStats (CheckedSpine base (FrameRec keep : frames) replacements nextStats legacy tailState)
                   in queueExpandableBindingsWithIn packed repFree expandable withKeep

-- Preserve a shared binding without forcing the substitutions queued for
-- the rest of the declaration spine. Its RHS is outside the binder scope.
data CheckedPending
  = CheckedPending PendingBody (XName -> Bool) (XName -> Int)
  | ClosedCheckedPending PendingBody IntSet (XName -> Bool) (XName -> Int)
  | IndexedCheckedPending PendingBody CheckedStats

checkedBody (CheckedPending body _ _) = body
checkedBody (ClosedCheckedPending body _ _ _) = body
checkedBody (IndexedCheckedPending body _) = body

checkedUseCount tree name = boundedUseCount 4 name tree

-- Existing counts distinguish zero, one and two-or-more free occurrences
-- at every subtree. Only an unmet budget above two needs any traversal.
boundedUseCount limit target tree =
  let known = useCount target tree
      appendCount count child =
        if count == limit
          then limit
          else
            count + boundedUseCount (limit - count) target child
   in if known < 2 || limit <= 2
        then L.min limit known
        else case useChildren tree of
          UseLeaf -> known
          UseAbs _ _ body -> boundedUseCount limit target body
          UseApp function argument -> appendCount (boundedUseCount limit target function) argument
          UseLet bound _ value body ->
            let first = boundedUseCount limit target value
             in if eqName target bound then first else appendCount first body
          UseRec bindings body ->
            if L.any (\(n, _, _) -> eqName target n) bindings
              then 0
              else
                L.foldlStrict
                  (\count (_, _, v) -> appendCount count v)
                  (boundedUseCount limit target body)
                  bindings
          UseCase subject mb _ alternatives ->
            let subjCount = boundedUseCount limit target subject
             in case mb of
                  Just n ->
                    if eqName target n
                      then subjCount
                      else
                        L.foldlStrict
                          ( \count entry ->
                              if L.any (eqName target) (X.patternNames (L.fst entry))
                                then count
                                else appendCount count (L.snd entry)
                          )
                          subjCount
                          alternatives
                  Nothing ->
                    L.foldlStrict
                      ( \count entry ->
                          if L.any (eqName target) (X.patternNames (L.fst entry))
                            then count
                            else appendCount count (L.snd entry)
                      )
                      subjCount
                      alternatives
          UseJoin _ j ps rhs body ->
            let first = if L.any (\(_, p) -> eqName target p) ps then 0 else boundedUseCount limit target rhs
             in if eqName target j then first else appendCount first body
          UseJoinRec _ defs body ->
            if L.any (\(j, _, _) -> eqName target j) defs
              then 0
              else
                L.foldlStrict
                  ( \count (_, ps, rhs) ->
                      if L.any (\(_, p) -> eqName target p) ps
                        then count
                        else appendCount count rhs
                  )
                  (boundedUseCount limit target body)
                  defs
          UseJump j args ->
            L.foldlStrict appendCount (if eqName target j then 1 else 0) args

afterUseBinding name value uses prior target =
  L.min
    4
    ((if eqName name target then 0 else prior target) + uses * checkedUseCount value target)

beginChecked body = IndexedCheckedPending (beginPending body) (beginStats body)

afterCallBinding name value previous wanted =
  (L.not (eqName wanted name) && previous wanted) || negativeMemberWith True (\name -> usesName name value) wanted value

-- Keep the original exported full witness set. The checked pass asks about
-- one binder at a time and can issue that exact query without building it.
delayCheckedLet name value pending = do
  result <-
    delayCheckedPendingRep
      name
      RepPtr
      value
      ( CheckedPending
          pending
          (\wanted -> S.member compareName wanted (pendingCalls pending))
          (\wanted -> M.findWithDefault compareName 0 wanted (pendingLimitedCounts pending))
      )
  freshPure (checkedBody result)

delayCheckedPending name value state = delayCheckedPendingRep name RepPtr value state

delayCheckedPendingRep name rep value state = case state of
  CheckedPending pending witnessed countOf ->
    delayCheckedWith name rep value state pending IS.empty witnessed countOf
  ClosedCheckedPending pending removed witnessed countOf ->
    delayCheckedWith name rep value state pending removed witnessed countOf
  IndexedCheckedPending pending stats ->
    delayCheckedIndexed name rep value state pending stats

delayCheckedIndexed name rep value state pending stats = case pending of
  PendingBody body replacements counts calls ->
    let uses = if M.null replacements then useCount name body else statsCount stats name
        queue copies count =
          let replacement = L.head copies
              next = queueSubstitution name copies count pending
              nextStats = updateStats (nameId name) count replacement stats
           in seq nextStats (IndexedCheckedPending next nextStats)
        ordinary = delayLetWith True name rep value pending (statsCount stats name) (statsWitness stats) queue beginChecked
        constructorValue = case useTerm value of
          CApp _ _ -> smallValue (useTerm value)
          _ -> False
     in if uses == 0
          then freshPure state
          else
            if uses == 1 && constructorValue && L.not (usesName name value)
              then freshPure (queue [value] 1)
              else
                if uses == 1 && M.null replacements
                  then case moveSingleUse name value body of
                    Just result -> freshPure (beginChecked result)
                    Nothing -> ordinary
                  else
                    if uses < 2 || L.not (branchesToFreeValues value)
                      then ordinary
                      else
                        let nextStats = updateStats (nameId name) 1 value stats
                            retained =
                              seq
                                nextStats
                                ( IndexedCheckedPending
                                    ( PendingBody
                                        (useLetRep name rep value body)
                                        replacements
                                        (mergePendingUses (M.delete compareName name counts) (limitedUses value))
                                        (S.union compareName (S.delete compareName name calls) (negativeCalls value))
                                    )
                                    nextStats
                                )
                         in if L.not (isSatRecursiveValue (useTerm value)) && statsWitness stats name
                              then freshPure retained
                              else do
                                shared <- specializeSharedValueRepFor True name rep value (materializePendingWith True pending)
                                freshPure (case shared of Just result -> beginChecked result; Nothing -> retained)

delayCheckedWith name rep value state pending removed previousWitness previousCount = case pending of
  PendingBody body replacements counts calls ->
    -- With no queued substitutions, the indexed body's existing 0/1/many
    -- count suffices for all of the comparisons below.
    let witnessed target = IS.notMember (nameId target) removed && previousWitness target
        countOf target = if IS.member (nameId target) removed then 0 else previousCount target
        uses = if M.null replacements then useCount name body else countOf name
        -- A constructor applied only to atoms has no binders to freshen.
        -- The ordinary rule substitutes it immediately. Queue its sole use
        -- without rebuilding all later declarations and their use counts.
        -- A closed replacement removes its own binder and contributes no free
        -- names. Share the previous lookup functions across consecutive closed
        -- replacements, recording the removed names in a single bitmap index.
        queue copies count =
          let replacement = L.head copies
              next = queueSubstitution name copies count pending
           in if IM.null (countIndex replacement)
                then ClosedCheckedPending next (IS.insert (nameId name) removed) previousWitness previousCount
                else
                  CheckedPending
                    next
                    (afterCallBinding name replacement witnessed)
                    (afterUseBinding name replacement count countOf)
        ordinary = delayLetWith True name rep value pending (countOf name) witnessed queue beginChecked
        constructorValue = case useTerm value of
          CApp _ _ -> smallValue (useTerm value)
          _ -> False
     in -- The RHS has already been normalized. An unused binding costs no
        -- fresh names and leaves the effective body and its queued copies intact.
        if uses == 0
          then freshPure state
          else
            if uses == 1 && constructorValue && L.not (usesName name value)
              then freshPure (queue [value] 1)
              else
                if uses == 1 && M.null replacements
                  then case moveSingleUse name value body of
                    Just result -> freshPure (beginChecked result)
                    Nothing -> ordinary
                  else
                    if uses < 2 || L.not (branchesToFreeValues value)
                      then ordinary
                      else
                        let retained =
                              CheckedPending
                                ( PendingBody
                                    (useLetRep name rep value body)
                                    replacements
                                    (mergePendingUses (M.delete compareName name counts) (limitedUses value))
                                    (S.union compareName (S.delete compareName name calls) (negativeCalls value))
                                )
                                (afterCallBinding name value witnessed)
                                (afterUseBinding name value 1 countOf)
                         in if L.not (isSatRecursiveValue (useTerm value)) && witnessed name
                              then freshPure retained
                              else do
                                -- All calls with the same outer arguments can still share a single
                                -- specialized result. Inspect the effective body before deciding.
                                shared <- specializeSharedValueRepFor True name rep value (materializePendingWith True pending)
                                freshPure (case shared of Just result -> beginChecked result; Nothing -> retained)

-- Delay only while unwinding a contiguous nonrecursive let-body chain.
-- Every other constructor and every unsupported let observes a fully
-- materialized body. RHS normalization still precedes body normalization.
passPendingRaw :: CoreExpr -> Fresh PendingBody
passPendingRaw = passPendingFor False

passPendingFor :: Bool -> CoreExpr -> Fresh PendingBody
passPendingFor checked expression =
  if checked
    then do
      result <- passPendingWith True beginChecked delayCheckedPendingRep expression
      freshPure (checkedBody result)
    else passPendingWith False beginPending delayOwnedLetRep expression

-- An adjacent, nonrecursive local function can be inlined twice when both
-- arms call it. Keep one call and force the condition before its entry.
-- The ordinary application still controls demand for the selected argument.
shareLocalConditional :: XName -> CoreExpr -> Fresh CoreExpr
shareLocalConditional name expression =
  let share chosen rebuild = case chosen of
        CApp (CApp (CApp (CPrim PIfThenElse) condition) (CApp (CVar first) yes)) (CApp (CVar second) no) ->
          if eqName name first && eqName name second
            then do
              decision <- freshName
              let flag = CVar decision
                  selected = CApp (CApp (CApp (CPrim PIfThenElse) flag) yes) no
                  invoke = CApp (CVar name) selected
              freshPure (rebuild (CLet decision RepPtr condition (IR.mkSeqCore RepPtr flag invoke)))
            else freshPure expression
        _ -> freshPure expression
   in case expression of
        CLet binder rep value body -> share value (\newValue -> CLet binder rep newValue body)
        _ -> share expression L.id

passPendingWith ::
  forall a.
  Bool ->
  (UseTree -> a) ->
  (XName -> RuntimeRep -> UseTree -> a -> Fresh a) ->
  CoreExpr ->
  Fresh a
passPendingWith checked begin delay expression = case expression of
  CLet name rep value body -> do
    normalized <- passOwnedFor checked value
    following <-
      if checked
        then case useChildren normalized of
          UseAbs _ _ _ -> shareLocalConditional name body
          _ -> freshPure body
        else freshPure body
    pending <- passPendingWith checked begin delay following
    delay name rep normalized pending
  _ -> do
    result <- passOwnedFor checked expression
    freshPure (begin result)

foldSpineSteps :: [SpineFrame] -> CheckedSpine -> Int -> (CheckedSpine, Int)
foldSpineSteps = foldSpineStepsWith statsCount

foldSpineStepsLoop :: (CheckedStats -> XName -> Int) -> [SpineFrame] -> CheckedSpine -> IntSet -> Int -> (CheckedSpine, IntSet, Int)
foldSpineStepsLoop = foldSpineStepsLoopIn False

foldSpineStepsLoopIn packed classify steps spine repFree seed =
  seq
    spine
    ( seq
        repFree
        ( seq
            seed
            ( case steps of
                [] -> (spine, repFree, seed)
                FrameLet name rep normalized : rest ->
                  case runFresh (delayCheckedSpineStepIn packed classify repFree name rep normalized spine) seed of
                    ((next, rf1), after) -> foldSpineStepsLoopIn packed classify rest next rf1 after
                FrameRec values : rest ->
                  case runFresh (delayCheckedRecSpineStepIn packed classify repFree values spine) seed of
                    ((next, rf1), after) -> foldSpineStepsLoopIn packed classify rest next rf1 after
            )
        )
    )

foldSpineStepsWith :: (CheckedStats -> XName -> Int) -> [SpineFrame] -> CheckedSpine -> Int -> (CheckedSpine, Int)
foldSpineStepsWith = foldSpineStepsWithIn False

foldSpineStepsWithIn packed classify steps spine@(CheckedSpine _ _ replacements _ _ _) seed =
  let repFree0 = if IM.null replacements then IS.empty else replacementFreeIds replacements
   in case foldSpineStepsLoopIn packed classify steps spine repFree0 seed of
        (finalSp, _, end) -> (finalSp, end)

collectSpineCheckedWithTail :: (CheckedStats -> XName -> Int) -> TailState -> CoreExpr -> [SpineFrame] -> Int -> (CheckedSpine, Int)
collectSpineCheckedWithTail = collectSpineCheckedWithTailIn False

collectSpineCheckedWithTailIn packed = collectSpineUnder packed 128

collectSpineUnder packed fuel classify st expression revSteps seed =
  seq
    st
    ( seq
        seed
        ( case expression of
            CLet name rep value body ->
              case checkedUnder packed fuel (seed, st) value of
                (normalized, (seed1, st1)) ->
                  let st2 =
                        if tailBudget st1 < tailBudget st
                          then withTailBlocked (IS.insert (nameId name) (tailBlocked st1)) st1
                          else st1
                   in case useChildren normalized of
                        UseAbs _ _ _ ->
                          case runFresh (shareLocalConditional name body) seed1 of
                            (following, seed2) ->
                              collectSpineUnder packed fuel classify st2 following (FrameLet name rep normalized : revSteps) seed2
                        _ ->
                          collectSpineUnder packed fuel classify st2 body (FrameLet name rep normalized : revSteps) seed1
            CLetRec bindings body ->
              let goDefs curSt s rev xs = case xs of
                    [] -> (L.reverse rev, s, curSt)
                    (name, rep, value) : rest ->
                      case checkedUnder packed fuel (s, curSt) value of
                        (result, (s1, st1)) ->
                          let st2 =
                                if tailBudget st1 < tailBudget curSt
                                  then withTailBlocked (IS.insert (nameId name) (tailBlocked st1)) st1
                                  else st1
                           in goDefs st2 s1 ((name, rep, result) : rev) rest
               in case goDefs st seed [] bindings of
                    (values, seed1, st1) ->
                      collectSpineUnder packed fuel classify st1 body (FrameRec values : revSteps) seed1
            _ ->
              case checkedUnder packed fuel (seed, st) expression of
                (result, (seed1, st1)) -> foldSpineStepsWithIn packed classify revSteps (beginSpineWith st1 result) seed1
        )
    )

collectSpineChecked :: CoreExpr -> [SpineFrame] -> Int -> (CheckedSpine, Int)
collectSpineChecked = collectSpineCheckedWith statsCount

collectSpineCheckedWith :: (CheckedStats -> XName -> Int) -> CoreExpr -> [SpineFrame] -> Int -> (CheckedSpine, Int)
collectSpineCheckedWith classify expression revSteps seed =
  collectSpineCheckedWithTail classify emptyTailState expression revSteps seed

passSpineCheckedWith :: TailState -> CoreExpr -> Fresh CheckedSpine
passSpineCheckedWith st expression =
  Fresh (\seed -> collectSpineCheckedWithTail indexedSpineUseClass st expression [] seed)

passSpineChecked :: CoreExpr -> Fresh CheckedSpine
passSpineChecked = passSpineCheckedWith emptyTailState

passCheckedWith :: TailState -> CoreExpr -> Fresh (UseTree, TailState)
passCheckedWith = passCheckedWithIn False

passCheckedWithIn packed st expression =
  Fresh (\seed -> case passCheckedStepIn packed (seed, st) expression of (res, (end, st1)) -> ((res, st1), end))

passCheckedAt :: TailState -> CoreExpr -> Int -> (UseTree, Int, TailState)
passCheckedAt st expression seed =
  case passCheckedStep (seed, st) expression of
    (term, (end, st1)) -> (term, end, st1)

-- The native worker can return a pair in registers. Share the incoming
-- supply until a binding changes it, instead of allocating a triple at
-- every Core node.
passCheckedStep :: (Int, TailState) -> CoreExpr -> (UseTree, (Int, TailState))
passCheckedStep = passCheckedStepIn False

-- The return tuple is lazy even when PackedUses has a strict summary.
-- Finish each child before returning to its parent. The public path
-- deliberately leaves the payload (and any unused state) suspended.
checkedResult packed tree supply =
  if packed
    then seq tree (case supply of (_, st) -> seq st (tree, supply))
    else (tree, supply)

checkedLambda packed st name rep result end@(seed1, st1) =
  let guarded = if tailBudget st1 < tailBudget st then (seed1, markChargedLambda name st1) else end
   in checkedResult packed (useAbsRepIn packed name rep result) guarded

-- Keep the direct CApp branch in checkedUnder inline. Using this cold
-- callback there also allocates a pair per application on native.
checkedApplication packed st1 a b end@(seed2, st2) =
  if chargedArgument st1 st2 b
    then case rewriteChargedApplicationIn packed st2 a b of
      (term, st3) -> seq term (term, (seed2, st3))
    else case rewriteApplicationWithBlockedIn packed (tailBlocked st2) True (useAppIn packed a b) a b of
      (term, blk3) ->
        let end3 = if IS.size blk3 == IS.size (tailBlocked st2) then end else (seed2, withTailBlocked blk3 st2)
         in seq term (term, end3)

checkedBranches st mb alternatives next@(seed1, st1) =
  if tailBudget st1 < tailBudget st then (seed1, markCaseBinders st1 mb alternatives) else next

checkedCase packed value mb rep branches end@(seed2, st2) =
  case rewriteCaseWithBlockedIn packed (tailBlocked st2) True (useCaseFullIn packed value mb rep branches) value mb branches of
    (term, blk3) ->
      let end3 = if IS.size blk3 == IS.size (tailBlocked st2) then end else (seed2, withTailBlocked blk3 st2)
       in checkedResult packed term end3

checkedSpineResult packed spine end =
  case materializeSpineWithStateIn packed spine of
    (tree, st) -> checkedResult packed tree (end, st)

passCheckedStepIn packed = checkedUnder packed 128

hasCoreChildren term = case term of
  CString _ -> False
  CHole _ -> False
  _ -> L.not (atom term)

checkedUnder :: Bool -> Int -> (Int, TailState) -> CoreExpr -> (UseTree, (Int, TailState))
checkedUnder packed fuel supply@(seed, st) expression =
  seq
    st
    ( if packed && fuel <= 0 && hasCoreChildren expression
        then checkedDeep supply expression
        else case expression of
          CLet _ _ _ _ -> case collectSpineUnder packed (fuel - 1) indexedSpineUseClass st expression [] seed of
            (spine, end) -> checkedSpineResult packed spine end
          CLetRec _ _ -> case collectSpineUnder packed (fuel - 1) indexedSpineUseClass st expression [] seed of
            (spine, end) -> checkedSpineResult packed spine end
          CLam name rep body ->
            case checkedUnder packed (fuel - 1) supply body of
              (result, end) -> checkedLambda packed st name rep result end
          CApp function argument ->
            case checkedUnder packed (fuel - 1) supply function of
              (a, next@(_, st1)) ->
                case checkedUnder packed (fuel - 1) next argument of
                  (b, end@(seed2, st2)) ->
                    if chargedArgument st1 st2 b
                      then case rewriteChargedApplicationIn packed st2 a b of
                        (term, st3) -> seq term (term, (seed2, st3))
                      else case rewriteApplicationWithBlockedIn packed (tailBlocked st2) True (useAppIn packed a b) a b of
                        (term, blk3) ->
                          let end3 = if IS.size blk3 == IS.size (tailBlocked st2) then end else (seed2, withTailBlocked blk3 st2)
                           in seq term (term, end3)
          CJoin kind j params rhs body ->
            case checkedUnder packed (fuel - 1) supply rhs of
              (r, next) -> case checkedUnder packed (fuel - 1) next body of
                (b, end) -> checkedResult packed (useJoinIn packed kind j params r b) end
          CJoinRec kind defs body ->
            let goDefs current rev xs = case xs of
                  [] -> (L.reverse rev, current)
                  (j, ps, rhs) : rest ->
                    case checkedUnder packed (fuel - 1) current rhs of
                      (r, next) -> goDefs next ((j, ps, r) : rev) rest
             in case goDefs supply [] defs of
                  (ds, next) ->
                    case checkedUnder packed (fuel - 1) next body of
                      (b, end) -> checkedResult packed (useJoinRecIn packed kind ds b) end
          CJump j args ->
            let goArgs current rev xs = case xs of
                  [] -> (L.reverse rev, current)
                  a : rest ->
                    case checkedUnder packed (fuel - 1) current a of
                      (a', next) -> goArgs next (a' : rev) rest
             in case goArgs supply [] args of
                  (as, end) -> checkedResult packed (useJumpIn packed j as) end
          CCase subject mb rep alternatives ->
            let goAlts current rev xs = case xs of
                  [] -> (L.reverse rev, current)
                  CoreAlt pattern body : rest ->
                    case checkedUnder packed (fuel - 1) current body of
                      (result, next) -> goAlts next ((pattern, result) : rev) rest
             in case checkedUnder packed (fuel - 1) supply subject of
                  (value, next@(_, _)) ->
                    case goAlts (checkedBranches st mb alternatives next) [] alternatives of
                      (branches, end) -> checkedCase packed value mb rep branches end
          _ -> let leaf = indexLeaf packed expression in seq leaf (leaf, supply)
    )

-- Only a packed non-tail descent past the budget allocates continuations.
-- Both descent and return go through the driver, even for a unary chain.
data RebuildStep a s
  = RebuildVisit a s (UseTree -> s -> RebuildStep a s)
  | Rebuilt UseTree s (UseTree -> s -> RebuildStep a s)
  | RebuildDone UseTree s

runRebuild :: forall a s. (a -> s -> (UseTree -> s -> RebuildStep a s) -> RebuildStep a s) -> s -> a -> (UseTree, s)
runRebuild descend initial root =
  let drive step = case step of
        RebuildVisit input state k -> seq state (drive (descend input state k))
        Rebuilt tree state k -> seq tree (seq state (drive (k tree state)))
        RebuildDone tree state -> (tree, state)
   in drive (RebuildVisit root initial RebuildDone)

rebuildRows :: forall a b c s. (a -> b) -> (a -> UseTree -> c) -> [a] -> s -> ([c] -> s -> RebuildStep b s) -> RebuildStep b s
rebuildRows get row entries initial done =
  let loop rev state xs = case xs of
        [] -> done (L.reverse rev) state
        x : rest -> RebuildVisit (get x) state (\t next -> let acc = row x t : rev in seq acc (loop acc next rest))
   in loop [] initial entries

checkedDeep :: (Int, TailState) -> CoreExpr -> (UseTree, (Int, TailState))
checkedDeep =
  let emit k pair = case pair of (tree, state) -> Rebuilt tree state k
      mark n before after =
        if tailBudget after < tailBudget before
          then withTailBlocked (IS.insert (nameId n) (tailBlocked after)) after
          else after
      -- Keep a contiguous declaration group together. Its RHSs and tail
      -- are visits in this same driver, never nested calls to checkedDeep.
      spine frames supply@(_, st) term k = case term of
        CLet n rep value body ->
          RebuildVisit
            value
            supply
            ( \rhs (s, next) ->
                let rest = FrameLet n rep rhs : frames
                    state = mark n st next
                 in seq
                      state
                      ( case useChildren rhs of
                          UseAbs _ _ _ -> case runFresh (shareLocalConditional n body) s of
                            (following, end) -> spine rest (end, state) following k
                          _ -> spine rest (s, state) body k
                      )
            )
        CLetRec ds body ->
          let loop rev current@(_, before) entries = case entries of
                [] -> spine (FrameRec (L.reverse rev) : frames) current body k
                (n, rep, rhs) : rest ->
                  RebuildVisit
                    rhs
                    current
                    (\value (s, after) -> let next = mark n before after in seq next (loop ((n, rep, value) : rev) (s, next) rest))
           in loop [] supply ds
        _ ->
          RebuildVisit
            term
            supply
            ( \result (s, state) ->
                case foldSpineStepsWithIn True indexedSpineUseClass frames (beginSpineWith state result) s of
                  (group, end) -> emit k (checkedSpineResult True group end)
            )
      descend expr supply@(_, st) k = case expr of
        CLet _ _ _ _ -> spine [] supply expr k
        CLetRec _ _ -> spine [] supply expr k
        CLam n rep b -> RebuildVisit b supply (\t end -> emit k (checkedLambda True st n rep t end))
        CApp f x ->
          RebuildVisit
            f
            supply
            ( \a next@(_, before) ->
                RebuildVisit x next (\b end -> emit k (checkedApplication True before a b end))
            )
        CJoin kind j ps a b ->
          RebuildVisit
            a
            supply
            ( \r next ->
                RebuildVisit b next (\t end -> Rebuilt (useJoinIn True kind j ps r t) end k)
            )
        CJoinRec kind defs b ->
          rebuildRows
            (\(_, _, rhs) -> rhs)
            (\(j, ps, _) t -> (j, ps, t))
            defs
            supply
            (\ds next -> RebuildVisit b next (\t end -> Rebuilt (useJoinRecIn True kind ds t) end k))
        CJump j args -> rebuildRows L.id (\_ t -> t) args supply (\xs end -> Rebuilt (useJumpIn True j xs) end k)
        CCase subject mb rep alts ->
          RebuildVisit
            subject
            supply
            ( \value next ->
                rebuildRows
                  (\(CoreAlt _ rhs) -> rhs)
                  (\(CoreAlt pat _) t -> (pat, t))
                  alts
                  (checkedBranches st mb alts next)
                  (\branches end -> emit k (checkedCase True value mb rep branches end))
            )
        _ -> Rebuilt (indexLeaf True expr) supply k
   in runRebuild descend

passOwnedRaw :: CoreExpr -> Fresh UseTree
passOwnedRaw = passOwnedFor False

passOwnedFor :: Bool -> CoreExpr -> Fresh UseTree
passOwnedFor checked expression = Fresh (\seed -> passOwnedAt checked expression seed)

-- Traverse children in source order and pass the updated supply directly
-- between siblings. Only bindings and case reductions need a Fresh action.
-- Legacy checked entry delegates fail-closed to emptyTailState (zero budget).
passOwnedAt :: Bool -> CoreExpr -> Int -> (UseTree, Int)
passOwnedAt checked expression seed =
  if checked
    then case passCheckedAt emptyTailState expression seed of
      (res, end, _) -> (res, end)
    else case expression of
      CLet _ _ _ _ ->
        case runFresh (passPendingFor False expression) seed of
          (pending, end) -> (materializePendingWith False pending, end)
      CLetRec bindings body ->
        let binding (name, rep, value) = do
              result <- passOwnedFor False value
              freshPure (name, rep, result)
         in case runFresh (traverseFresh binding bindings) seed of
              (values, next) -> case passOwnedAt False body next of
                (result, after) -> case runFresh (rewriteUsedFor False (useRecRep values result)) after of
                  (term, end) -> (term, end)
      CLam name rep body -> case passOwnedAt False body seed of
        (result, end) -> (useAbsRep name rep result, end)
      CApp function argument -> case passOwnedAt False function seed of
        (a, next) -> case passOwnedAt False argument next of
          (b, end) ->
            let term = rewriteApplicationFor False (useApp a b) a b
             in seq term (term, end)
      CJoin kind j params rhs body -> case passOwnedAt False rhs seed of
        (r, next) -> case passOwnedAt False body next of
          (b, end) -> (useJoin kind j params r b, end)
      CJoinRec kind defs body ->
        let binding (j, ps, rhs) = do
              r <- passOwnedFor False rhs
              freshPure (j, ps, r)
         in case runFresh (traverseFresh binding defs) seed of
              (ds, next) -> case passOwnedAt False body next of
                (b, end) -> (useJoinRec kind ds b, end)
      CJump j args -> case runFresh (traverseFresh (passOwnedFor False) args) seed of
        (as, end) -> (useJump j as, end)
      CCase subject mb rep alternatives ->
        let branch (CoreAlt pattern body) = do
              result <- passOwnedFor False body
              freshPure (pattern, result)
         in case passOwnedAt False subject seed of
              (value, next) -> case runFresh (traverseFresh branch alternatives) next of
                (branches, after) -> case runFresh (rewriteUsedFor False (useCaseFull value mb rep branches)) after of
                  (term, end) -> (term, end)
      _ -> let leaf = indexUses expression in seq leaf (leaf, seed)

passOwned :: CoreExpr -> Fresh CoreExpr
passOwned = passOwnedUsing False

passOwnedUsing :: Bool -> CoreExpr -> Fresh CoreExpr
passOwnedUsing checked expression = do
  result <- passOwnedFor checked expression
  freshPure (useTerm result)

maxIdentity :: CoreExpr -> Int
maxIdentity expression =
  case expression of
    CVar n -> nameId n
    CLam n _ b -> L.max (nameId n) (maxIdentity b)
    CApp f a -> L.max (maxIdentity f) (maxIdentity a)
    CLet n _ a b -> L.max (nameId n) (L.max (maxIdentity a) (maxIdentity b))
    CLetRec ds b ->
      L.foldlStrict
        (\maximum (n, _, a) -> L.max maximum (L.max (nameId n) (maxIdentity a)))
        (maxIdentity b)
        ds
    CJoin _ j ps rhs body ->
      L.foldlStrict
        (\best (_, p) -> L.max best (nameId p))
        (L.max (nameId j) (L.max (maxIdentity rhs) (maxIdentity body)))
        ps
    CJoinRec _ ds body ->
      L.foldlStrict
        ( \maximum (j, ps, rhs) ->
            L.foldlStrict
              (\best (_, p) -> L.max best (nameId p))
              (L.max maximum (L.max (nameId j) (maxIdentity rhs)))
              ps
        )
        (maxIdentity body)
        ds
    CJump j args ->
      L.foldlStrict (\best a -> L.max best (maxIdentity a)) (nameId j) args
    CCase a mb _ branches ->
      let start = case mb of Nothing -> maxIdentity a; Just n -> L.max (nameId n) (maxIdentity a)
       in L.foldlStrict
            ( \maximum (CoreAlt p b) ->
                L.foldlStrict
                  (\best n -> L.max best (nameId n))
                  (L.max maximum (maxIdentity b))
                  (X.patternNames p)
            )
            start
            branches
    _ -> 0

iterations :: Map String (Maybe Int) -> Int -> CoreExpr -> Fresh CoreExpr
iterations arities count expression =
  if (count == 0)
    then freshPure expression
    else do
      let facts = collectConstructorFactsInt False arities IM.empty expression
      projected <-
        if IM.null facts then freshPure expression else projectConstructorsInt facts expression
      next <- pass projected
      if X.equalErased expression next
        then freshPure expression
        else iterations arities (count - 1) next

-- Bound cloning by both template size and the shared fresh-name budget.
-- Only syntactic function values are copied; captured computations remain
-- shared variables. The traversal never revisits its newly created clones.
freshSeed :: Fresh Int
freshSeed = Fresh (\seed -> (seed, seed))

specializationDefinitions :: CoreExpr -> Map XName CoreExpr
specializationDefinitions expression =
  let local =
        case expression of
          CLet n _ a _ -> M.singleton n a
          CLetRec ds _ -> M.fromList compareName (L.map (\(n, _, a) -> (n, a)) ds)
          _ -> M.empty
   in M.unions compareName (local : L.map specializationDefinitions (subterms expression))

collectSpecializationDefinitions :: IntMap CoreExpr -> CoreExpr -> IntMap CoreExpr
collectSpecializationDefinitions acc expression =
  let insertIfMissing key value current =
        if IM.member key current then current else IM.insert key value current
      go current term =
        seq
          current
          ( case term of
              CLam _ _ body -> go current body
              CApp fn arg ->
                let afterFn = go current fn
                 in seq afterFn (go afterFn arg)
              CLet name _ value body ->
                let withLocal = insertIfMissing (nameId name) value current
                    afterValue = seq withLocal (go withLocal value)
                 in seq afterValue (go afterValue body)
              CLetRec ds body ->
                let withLocal =
                      L.foldlStrict
                        ( \table (name, _, value) ->
                            if IM.member (nameId name) current
                              then table
                              else IM.insert (nameId name) value table
                        )
                        current
                        ds
                    afterDefs = seq withLocal (L.foldlStrict (\table (_, _, value) -> go table value) withLocal ds)
                 in seq afterDefs (go afterDefs body)
              CJoin _ _ _ rhs body ->
                let afterRhs = go current rhs
                 in seq afterRhs (go afterRhs body)
              CJoinRec _ ds body ->
                let afterDefs = L.foldlStrict (\table (_, _, rhs) -> go table rhs) current ds
                 in seq afterDefs (go afterDefs body)
              CJump _ args -> L.foldlStrict go current args
              CCase subject _ _ branches ->
                let afterSubject = go current subject
                 in seq
                      afterSubject
                      (L.foldlStrict (\table (CoreAlt _ body) -> go table body) afterSubject branches)
              _ -> current
          )
   in go acc expression

staticCallbackInt :: IntMap CoreExpr -> CoreExpr -> Bool
staticCallbackInt definitions expression =
  case expression of
    CLam _ _ _ -> (remainingSize 64 expression >= 0)
    _ ->
      case applications expression of
        (CVar n, args) ->
          case IM.lookup (nameId n) definitions of
            Nothing -> False
            Just rhs ->
              case lambdas rhs of
                (parameters, _) -> ((L.length args < L.length parameters) && L.all atom args)
        (CPrim _, args) -> L.null args
        (CCon _, args) -> L.all atom args
        _ -> False

staticCallback :: Map XName CoreExpr -> CoreExpr -> Bool
staticCallback definitions expression = staticCallbackInt (nameMapToIntMap definitions) expression

appliedParameter :: XName -> CoreExpr -> Bool
appliedParameter parameter expression =
  case applications expression of
    (CVar name, _ : _) ->
      if eqName name parameter
        then True
        else L.any (appliedParameter parameter) (subterms expression)
    _ -> L.any (appliedParameter parameter) (subterms expression)

-- A recursive worker can call a field of its invariant argument instead
-- of the argument itself. Inspect only projections proved by the concrete
-- constructor at this call site. Keep the original shared binding in the
-- clone so that other fields, and any uses as data, retain their demand.
staticParameterUseInt definitions formal actual body =
  (staticCallbackInt definitions actual && appliedParameter formal body)
    || ( case actual of
           CVar name -> case IM.lookup (nameId name) definitions of
             Just rhs -> case applications rhs of
               (CCon tag, fields) ->
                 let visit term = case applications term of
                       (CCase (CVar subject) _ _ branches, _ : _) ->
                         ( eqName formal subject
                             && ( case selectedField tag fields branches of
                                    Just field -> L.isJust (callableField field)
                                    Nothing -> False
                                )
                         )
                           || L.any visit (subterms term)
                       _ -> L.any visit (subterms term)
                  in visit body
               _ -> False
             Nothing -> False
           _ -> False
       )

staticParameterUse definitions formal actual body =
  staticParameterUseInt (nameMapToIntMap definitions) formal actual body

specializeHigherOrder :: CoreExpr -> Fresh CoreExpr
specializeHigherOrder expression =
  do
    seed <- freshSeed
    specializeVisitInt
      (L.advanceIdentity seed 16384)
      (collectSpecializationDefinitions IM.empty expression)
      expression

specializeVisitInt :: Int -> IntMap CoreExpr -> CoreExpr -> Fresh CoreExpr
specializeVisitInt limit definitions expression =
  do
    normalized <- children (specializeVisitInt limit definitions) expression
    used <- freshSeed
    case applications normalized of
      (CVar name, callback : args) ->
        if (used >= limit)
          then freshPure normalized
          else case IM.lookup (nameId name) definitions of
            Nothing -> freshPure normalized
            Just rhs ->
              case lambdas rhs of
                (first : _ : rest, body) ->
                  if ( (L.length args == (1 + L.length rest))
                         && ( (remainingSize 128 rhs >= 0)
                                && ( staticParameterUseInt definitions first callback body
                                       && (occurrences 1 name body /= 0)
                                   )
                            )
                     )
                    then specializeCall name rhs callback args
                    else freshPure normalized
                _ -> freshPure normalized
      (CLet name RepPtr value@(CApp _ _) body, []) ->
        freshPure (exposeWorkerAlias definitions normalized name value body)
      _ -> freshPure normalized

-- A partial call to a syntactic lambda captures the supplied variables.
-- Forward them only where the remaining parameters are supplied together.
-- Keep the original shared binding for escapes and shorter applications.
-- This pass runs on freshened Core, so each substitution is capture-free.
exposeWorkerAlias :: IntMap CoreExpr -> CoreExpr -> XName -> CoreExpr -> CoreExpr -> CoreExpr
exposeWorkerAlias definitions original name value body =
  let variable term = case term of CVar _ -> True; _ -> False
      pointer (_, rep) = IR.eqRuntimeRep rep RepPtr
      expose missing term = case term of
        CApp _ _ -> case applications term of
          (function, args) ->
            let operator = case function of
                  CVar actual -> if eqName name actual && L.length args >= missing then value else function
                  _ -> expose missing function
             in IR.mkApp operator (L.map (expose missing) args)
        _ -> mapErasedChildren (expose missing) term
   in case applications value of
        (CVar target, args) -> case IM.lookup (nameId target) definitions of
          Just rhs ->
            let remaining = L.drop (L.length args) (L.fst (IR.lambdasWithRep rhs))
             in if L.not (L.null remaining)
                  && L.all pointer remaining
                  && L.all variable args
                  && remainingSize 7 value
                  >= 0
                  && remainingSize 512 body
                  >= 0
                  then
                    let result = expose (L.length remaining) body
                     in if occurrences 1 name result == 0 then result else CLet name RepPtr value result
                  else original
          Nothing -> original
        _ -> original

specializeVisit :: Int -> Map XName CoreExpr -> CoreExpr -> Fresh CoreExpr
specializeVisit limit definitions expression =
  specializeVisitInt limit (nameMapToIntMap definitions) expression

specializeCall :: XName -> CoreExpr -> CoreExpr -> [CoreExpr] -> Fresh CoreExpr
-- Rename the original parameter scopes before inserting the callback,
-- whose free names belong to this call site's enclosing scope.
specializeCall name rhs callback arguments =
  do
    specialized <- freshName
    copied <- copyInt IM.empty rhs
    case IR.lambdasWithRep copied of
      ((key, _) : parameters, body) ->
        do
          replaced <- specializeBody name specialized key (L.length parameters) callback body
          freshPure
            ( CLetRec
                [(specialized, RepPtr, IR.mkLam parameters replaced)]
                (IR.mkApp (CVar specialized) arguments)
            )
      _ -> freshPure (IR.mkApp (CVar name) (callback : arguments))

specializeBody :: XName -> XName -> XName -> Int -> CoreExpr -> CoreExpr -> Fresh CoreExpr
specializeBody original specialized key arity callback expression =
  case applications expression of
    (CVar self, CVar argument : remaining) ->
      if (eqName self original && (eqName argument key && (L.length remaining == arity)))
        then do
          arguments <-
            traverseFresh (specializeBody original specialized key arity callback) remaining
          freshPure (IR.mkApp (CVar specialized) arguments)
        else specializeOther original specialized key arity callback expression
    _ -> specializeOther original specialized key arity callback expression

specializeOther :: XName -> XName -> XName -> Int -> CoreExpr -> CoreExpr -> Fresh CoreExpr
specializeOther original specialized key arity callback expression =
  case expression of
    CVar name -> if eqName name key then copyInt IM.empty callback else freshPure expression
    _ -> children (specializeBody original specialized key arity callback) expression

childrenWithBlocked :: (IntSet -> CoreExpr -> Fresh (CoreExpr, IntSet)) -> IntSet -> CoreExpr -> Fresh (CoreExpr, IntSet)
childrenWithBlocked visit blk expression =
  let goList b rev xs = case xs of
        [] -> freshPure (L.reverse rev, b)
        x : rest -> do
          (x', b1) <- visit b x
          goList b1 (x' : rev) rest
      goDefs b rev xs = case xs of
        [] -> freshPure (L.reverse rev, b)
        (n, rep, rhs) : rest -> do
          (rhs', b1) <- visit b rhs
          goDefs b1 ((n, rep, rhs') : rev) rest
      goJoinDefs b rev xs = case xs of
        [] -> freshPure (L.reverse rev, b)
        (j, ps, rhs) : rest -> do
          (rhs', b1) <- visit b rhs
          goJoinDefs b1 ((j, ps, rhs') : rev) rest
      goAlts b rev xs = case xs of
        [] -> freshPure (L.reverse rev, b)
        CoreAlt pat arm : rest -> do
          (arm', b1) <- visit b arm
          goAlts b1 (CoreAlt pat arm' : rev) rest
   in case expression of
        CLam n rep body -> do
          (body', b1) <- visit blk body
          freshPure (CLam n rep body', b1)
        CApp fn arg -> do
          (fn', b1) <- visit blk fn
          (arg', b2) <- visit b1 arg
          freshPure (CApp fn' arg', b2)
        CLet n rep rhs body -> do
          (rhs', b1) <- visit blk rhs
          (body', b2) <- visit b1 body
          freshPure (CLet n rep rhs' body', b2)
        CLetRec ds body -> do
          (ds', b1) <- goDefs blk [] ds
          (body', b2) <- visit b1 body
          freshPure (CLetRec ds' body', b2)
        CJoin kind j ps rhs body -> do
          (rhs', b1) <- visit blk rhs
          (body', b2) <- visit b1 body
          freshPure (CJoin kind j ps rhs' body', b2)
        CJoinRec kind ds body -> do
          (ds', b1) <- goJoinDefs blk [] ds
          (body', b2) <- visit b1 body
          freshPure (CJoinRec kind ds' body', b2)
        CJump j args -> do
          (args', b1) <- goList blk [] args
          freshPure (CJump j args', b1)
        CCase scrut mb rep alts -> do
          (scrut', b1) <- visit blk scrut
          (alts', b2) <- goAlts b1 [] alts
          freshPure (CCase scrut' mb rep alts', b2)
        _ -> freshPure (expression, blk)

specializeBodyWithBlocked :: IntSet -> XName -> XName -> XName -> Int -> CoreExpr -> CoreExpr -> Fresh (CoreExpr, IntSet)
specializeBodyWithBlocked blk original specialized key arity callback expression =
  case applications expression of
    (CVar self, CVar argument : remaining) ->
      if eqName self original && eqName argument key && L.length remaining == arity
        then
          let goArgs b rev xs = case xs of
                [] -> freshPure (L.reverse rev, b)
                a : rest -> do
                  (a', b1) <- specializeBodyWithBlocked b original specialized key arity callback a
                  goArgs b1 (a' : rev) rest
           in do
                (args', blk1) <- goArgs blk [] remaining
                freshPure (IR.mkApp (CVar specialized) args', blk1)
        else specializeOtherWithBlocked blk original specialized key arity callback expression
    _ -> specializeOtherWithBlocked blk original specialized key arity callback expression

specializeOtherWithBlocked :: IntSet -> XName -> XName -> XName -> Int -> CoreExpr -> CoreExpr -> Fresh (CoreExpr, IntSet)
specializeOtherWithBlocked blk original specialized key arity callback expression =
  case expression of
    CVar name -> if eqName name key then copyIntBlocked blk IM.empty callback else freshPure (expression, blk)
    _ -> childrenWithBlocked (\b -> specializeBodyWithBlocked b original specialized key arity callback) blk expression

specializeCallWithBlocked :: IntSet -> XName -> CoreExpr -> CoreExpr -> [CoreExpr] -> Fresh (CoreExpr, IntSet)
specializeCallWithBlocked blk name rhs callback arguments = do
  specialized <- freshName
  (copied, blk1) <- copyIntBlocked blk IM.empty rhs
  case IR.lambdasWithRep copied of
    ((key, _) : parameters, body) -> do
      (replaced, blk2) <- specializeBodyWithBlocked blk1 name specialized key (L.length parameters) callback body
      freshPure
        ( CLetRec
            [(specialized, RepPtr, IR.mkLam parameters replaced)]
            (IR.mkApp (CVar specialized) arguments),
          blk2
        )
    _ -> freshPure (IR.mkApp (CVar name) (callback : arguments), blk1)

-- Blocked-aware higher-order specialization: propagates blockedIds across
-- specializeCall clones and guards exposeWorkerAlias against duplicating
-- blocked bindings or values referencing blocked identities.
specializeHigherOrderWithBlocked :: IntSet -> CoreExpr -> Fresh (CoreExpr, IntSet)
specializeHigherOrderWithBlocked blocked0 expression =
  if IS.null blocked0
    then do
      res <- specializeHigherOrder expression
      freshPure (res, blocked0)
    else do
      seed <- freshSeed
      let limit = L.advanceIdentity seed 16384
          definitions = collectSpecializationDefinitions IM.empty expression
          visit blk expr = do
            (normalized, blk1) <- childrenWithBlocked visit blk expr
            used <- freshSeed
            case applications normalized of
              (CVar name, callback : args) ->
                if used >= limit || IS.member (nameId name) blk1
                  then freshPure (normalized, blk1)
                  else case IM.lookup (nameId name) definitions of
                    Nothing -> freshPure (normalized, blk1)
                    Just rhs ->
                      case lambdas rhs of
                        (first : _ : rest, body) ->
                          if ( (L.length args == (1 + L.length rest))
                                 && ( (remainingSize 128 rhs >= 0)
                                        && ( staticParameterUseInt definitions first callback body
                                               && (occurrences 1 name body /= 0)
                                           )
                                    )
                             )
                            then specializeCallWithBlocked blk1 name rhs callback args
                            else freshPure (normalized, blk1)
                        _ -> freshPure (normalized, blk1)
              (CLet name RepPtr value@(CApp _ _) body, []) ->
                if IS.member (nameId name) blk1
                  || L.not (IS.null (IS.intersection blk1 (freeIds IS.empty IS.empty value)))
                  then freshPure (normalized, blk1)
                  else freshPure (exposeWorkerAlias definitions normalized name value body, blk1)
              _ -> freshPure (normalized, blk1)
       in visit blocked0 expression

iterationsOwned :: Map String (Maybe Int) -> Int -> CoreExpr -> Fresh CoreExpr
iterationsOwned = iterationsOwnedFor False

iterationsOwnedFor checked arities count expression =
  if (count == 0)
    then freshPure expression
    else do
      let facts = collectConstructorFactsInt False arities IM.empty expression
      projected <-
        if IM.null facts then freshPure expression else projectConstructorsInt facts expression
      next <- passOwnedUsing checked projected
      if X.equalErased expression next
        then freshPure expression
        else iterationsOwnedFor checked arities (count - 1) next

-- One checked pass owns unique names. Cache only independent RHS work
-- that leaves the Fresh counter unchanged. The declaration body's rewrite
-- still sees the entire current context and follows the original order.
data StableRhs = StableRhs CoreExpr UseTree

sameOwnedName :: XName -> XName -> Bool
sameOwnedName (XName a hint) (XName b other) = a == b && eqString hint other

sameOwnedOptional left right = case (left, right) of
  (Nothing, Nothing) -> True
  (Just a, Just b) -> sameOwnedName a b
  _ -> False

sameOwnedPattern left right = case (left, right) of
  (XDefaultPattern a, XDefaultPattern b) -> sameOwnedOptional a b
  (XConstructorPattern a ns, XConstructorPattern b ms) ->
    eqString a b && L.eqList sameOwnedOptional ns ms
  _ -> False

sameStableInput :: CoreExpr -> CoreExpr -> Bool
sameStableInput left right =
  let sameJoinParam (r1, a) (r2, b) = IR.eqRuntimeRep r1 r2 && sameOwnedName a b
   in case (left, right) of
        (CVar a, CVar b) -> sameOwnedName a b
        (CLam a r1 x, CLam b r2 y) -> sameOwnedName a b && IR.eqRuntimeRep r1 r2 && sameStableInput x y
        (CApp f a, CApp g b) -> sameStableInput f g && sameStableInput a b
        (CLet n r1 v body, CLet m r2 w rest) ->
          sameOwnedName n m && IR.eqRuntimeRep r1 r2 && sameStableInput v w && sameStableInput body rest
        (CLetRec as body, CLetRec bs rest) ->
          L.eqList (\(a, r1, x) (b, r2, y) -> sameOwnedName a b && IR.eqRuntimeRep r1 r2 && sameStableInput x y) as bs
            && sameStableInput body rest
        (CJoin k1 j1 ps1 r1 b1, CJoin k2 j2 ps2 r2 b2) ->
          IR.eqJoinKind k1 k2
            && sameOwnedName j1 j2
            && L.eqList sameJoinParam ps1 ps2
            && sameStableInput r1 r2
            && sameStableInput b1 b2
        (CJoinRec k1 ds1 b1, CJoinRec k2 ds2 b2) ->
          IR.eqJoinKind k1 k2
            && L.eqList
              ( \(j1, ps1, r1) (j2, ps2, r2) ->
                  sameOwnedName j1 j2 && L.eqList sameJoinParam ps1 ps2 && sameStableInput r1 r2
              )
              ds1
              ds2
            && sameStableInput b1 b2
        (CJump j1 as1, CJump j2 as2) ->
          sameOwnedName j1 j2 && L.eqList sameStableInput as1 as2
        (CCase x mb1 r1 as, CCase y mb2 r2 bs) ->
          sameStableInput x y
            && sameOwnedOptional mb1 mb2
            && IR.eqRuntimeRep r1 r2
            && L.eqList (\(CoreAlt p a) (CoreAlt q b) -> sameOwnedPattern p q && sameStableInput a b) as bs
        (CInt a, CInt b) -> a == b
        (CDouble a, CDouble b) -> doubleToBits a == doubleToBits b
        (CBool a, CBool b) -> if a then b else L.not b
        (CString a, CString b) -> eqString a b
        (CPrim a, CPrim b) -> X.equalPrimitive a b
        (CCon a, CCon b) -> eqString a b
        (CHole a, CHole b) -> a == b
        _ -> False

longDeclarationFunction :: CoreExpr -> Bool
longDeclarationFunction expression =
  let enough remaining term =
        if remaining <= 0
          then True
          else case term of
            CLet _ _ _ body -> enough (remaining - 1) body
            CLetRec rows body -> enough (remaining - L.length rows) body
            _ -> False
      afterArguments term = case term of
        CLam _ _ body -> afterArguments body
        _ -> enough 16 term
   in case expression of CLam _ _ body -> afterArguments body; _ -> False

cachedFunctionBodyWithTail ::
  (CheckedStats -> XName -> Int) ->
  Bool ->
  TailState ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (UseTree, IntMap StableRhs, TailState)
cachedFunctionBodyWithTail = cachedFunctionBodyWithTailIn False

cachedFunctionBodyWithTailIn packed classify allowTailRound st previous current expression = case expression of
  CLam name rep body -> do
    (normalized, cache, st1) <- cachedFunctionBodyWithTailIn packed classify allowTailRound st previous current body
    (result, blk1) <- rewriteUsedForWithBlockedIn packed (tailBlocked st1) True (useAbsRepIn packed name rep normalized)
    let end = withTailBlocked blk1 st1
    freshPure (result, cache, if tailBudget st1 < tailBudget st then markChargedLambda name end else end)
  _ -> cachedDeclarationPassWithTailIn packed classify allowTailRound True st previous current expression

-- Follow the normal postorder and rewrite of each lambda. The cache only
-- records complete RHS results for which the fresh counter did not advance.
cachedFunctionBody ::
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (UseTree, IntMap StableRhs)
cachedFunctionBody = cachedFunctionBodyWithUse statsCount

cachedFunctionBodyWithUse ::
  (CheckedStats -> XName -> Int) ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (UseTree, IntMap StableRhs)
cachedFunctionBodyWithUse classify previous current expression = do
  (res, cache, _) <- cachedFunctionBodyWithTail classify False emptyTailState previous current expression
  freshPure (res, cache)

normalizeStableRhsWithTail ::
  (CheckedStats -> XName -> Int) ->
  Bool ->
  Bool ->
  TailState ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  XName ->
  CoreExpr ->
  Fresh (UseTree, IntMap StableRhs, TailState)
normalizeStableRhsWithTail = normalizeStableRhsWithTailIn False

normalizeStableRhsWithTailIn packed classify allowTailRound inFunction st previous current name value =
  let identity = nameId name
      entrySt =
        if inFunction
          then st
          else withTailBudget (if allowTailRound then 384 else 0) st
      finishSt rawSt =
        let blk0 = tailBlocked rawSt
            blk1 = if tailBudget rawSt < tailBudget entrySt then IS.insert identity blk0 else blk0
         in if inFunction
              then withTailBlocked blk1 rawSt
              else withTailBlocked blk1 (withTailBudget 0 rawSt)
      save normalized entry outSt =
        let indexed = IM.insert identity entry current
         in seq indexed (freshPure (normalized, indexed, outSt))
      normalize = do
        before <- freshSeed
        (normalized, rawSt) <- passCheckedWithIn packed entrySt value
        after <- freshSeed
        let outSt = finishSt rawSt
        if before == after && remainingSize 15 value < 0 && L.not (IS.member identity (tailBlocked outSt))
          then save normalized (StableRhs value normalized) outSt
          else freshPure (normalized, current, outSt)
   in if longDeclarationFunction value
        then do
          (normalized, cache, rawSt) <- cachedFunctionBodyWithTailIn packed classify allowTailRound entrySt previous current value
          freshPure (normalized, cache, finishSt rawSt)
        else
          if IS.member identity (tailBlocked entrySt)
            then normalize
            else case IM.lookup identity previous of
              Just entry@(StableRhs input normalized) ->
                if sameStableInput input value
                  then save normalized entry (finishSt entrySt)
                  else normalize
              Nothing -> normalize

normalizeStableRhs ::
  IntMap StableRhs ->
  IntMap StableRhs ->
  XName ->
  CoreExpr ->
  Fresh (UseTree, IntMap StableRhs)
normalizeStableRhs = normalizeStableRhsWithUse statsCount

normalizeStableRhsWithUse ::
  (CheckedStats -> XName -> Int) ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  XName ->
  CoreExpr ->
  Fresh (UseTree, IntMap StableRhs)
normalizeStableRhsWithUse classify previous current name value = do
  (res, cache, _) <- normalizeStableRhsWithTail classify False False emptyTailState previous current name value
  freshPure (res, cache)

stableBindingGroupWithTail ::
  (CheckedStats -> XName -> Int) ->
  Bool ->
  Bool ->
  TailState ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  [(XName, RuntimeRep, CoreExpr)] ->
  Fresh ([(XName, RuntimeRep, UseTree)], IntMap StableRhs, TailState)
stableBindingGroupWithTail = stableBindingGroupWithTailIn False

stableBindingGroupWithTailIn packed classify allowTailRound inFunction st previous current bindings = case bindings of
  [] -> freshPure ([], current, st)
  (name, rep, value) : rest -> do
    (normalized, found, st1) <- normalizeStableRhsWithTailIn packed classify allowTailRound inFunction st previous current name value
    (following, cached, st2) <- stableBindingGroupWithTailIn packed classify allowTailRound inFunction st1 previous found rest
    freshPure ((name, rep, normalized) : following, cached, st2)

stableBindingGroup ::
  IntMap StableRhs ->
  IntMap StableRhs ->
  [(XName, RuntimeRep, CoreExpr)] ->
  Fresh ([(XName, RuntimeRep, UseTree)], IntMap StableRhs)
stableBindingGroup = stableBindingGroupWithUse statsCount

stableBindingGroupWithUse ::
  (CheckedStats -> XName -> Int) ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  [(XName, RuntimeRep, CoreExpr)] ->
  Fresh ([(XName, RuntimeRep, UseTree)], IntMap StableRhs)
stableBindingGroupWithUse classify previous current bindings = do
  (res, cache, _) <- stableBindingGroupWithTail classify False False emptyTailState previous current bindings
  freshPure (res, cache)

cachedDeclarationPassWithTail ::
  (CheckedStats -> XName -> Int) ->
  Bool ->
  Bool ->
  TailState ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (UseTree, IntMap StableRhs, TailState)
cachedDeclarationPassWithTail = cachedDeclarationPassWithTailIn False

cachedDeclarationPassWithTailIn packed classify allowTailRound inFunction st previous current expression =
  let leafSt =
        if inFunction
          then st
          else withTailBudget (if allowTailRound then 384 else 0) st
      finishLeaf rawSt =
        if inFunction
          then rawSt
          else withTailBudget 0 rawSt
   in case expression of
        CLam _ _ _ ->
          if longDeclarationFunction expression
            then do
              (res, cache, rawSt) <- cachedFunctionBodyWithTailIn packed classify allowTailRound leafSt previous current expression
              freshPure (res, cache, finishLeaf rawSt)
            else do
              (normalized, rawSt) <- passCheckedWithIn packed leafSt expression
              freshPure (normalized, current, finishLeaf rawSt)
        CApp function argument ->
          if longDeclarationFunction argument
            then do
              (fn, st1) <- passCheckedWithIn packed leafSt function
              (arg, cache, st2) <- cachedFunctionBodyWithTailIn packed classify allowTailRound st1 previous current argument
              case rewriteCheckedApplicationIn packed st1 st2 fn arg of
                (result, st3) -> freshPure (result, cache, finishLeaf st3)
            else do
              (normalized, rawSt) <- passCheckedWithIn packed leafSt expression
              freshPure (normalized, current, finishLeaf rawSt)
        CLet _ _ _ _ -> do
          (spine, cached) <- cachedDeclarationSpineWithTailIn packed classify allowTailRound inFunction st previous current expression
          case materializeSpineWithStateIn packed spine of
            (tree, st1) -> freshPure (tree, cached, st1)
        CLetRec _ _ -> do
          (spine, cached) <- cachedDeclarationSpineWithTailIn packed classify allowTailRound inFunction st previous current expression
          case materializeSpineWithStateIn packed spine of
            (tree, st1) -> freshPure (tree, cached, st1)
        _ -> do
          (result, rawSt) <- passCheckedWithIn packed leafSt expression
          freshPure (result, current, finishLeaf rawSt)

cachedDeclarationPass ::
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (UseTree, IntMap StableRhs)
cachedDeclarationPass = cachedDeclarationPassWithUse statsCount

cachedDeclarationPassWithUse ::
  (CheckedStats -> XName -> Int) ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (UseTree, IntMap StableRhs)
cachedDeclarationPassWithUse classify previous current expression = do
  (res, cache, _) <- cachedDeclarationPassWithTail classify False False emptyTailState previous current expression
  freshPure (res, cache)

cachedDeclarationTermWithTail ::
  (CheckedStats -> XName -> Int) ->
  Bool ->
  Bool ->
  TailState ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (CoreExpr, IntMap StableRhs, TailState)
cachedDeclarationTermWithTail = cachedDeclarationTermWithTailIn False

cachedDeclarationTermWithTailIn packed classify allowTailRound inFunction st previous current expression = case expression of
  CLet _ _ _ _ -> do
    (spine, cached) <- cachedDeclarationSpineWithTailIn packed classify allowTailRound inFunction st previous current expression
    case materializeSpineTermWithState spine of
      (term, st1) -> freshPure (term, cached, st1)
  CLetRec _ _ -> do
    (spine, cached) <- cachedDeclarationSpineWithTailIn packed classify allowTailRound inFunction st previous current expression
    case materializeSpineTermWithState spine of
      (term, st1) -> freshPure (term, cached, st1)
  _ -> do
    (normalized, cached, st1) <- cachedDeclarationPassWithTailIn packed classify allowTailRound inFunction st previous current expression
    freshPure (useTerm normalized, cached, st1)

cachedDeclarationTerm ::
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (CoreExpr, IntMap StableRhs)
cachedDeclarationTerm = cachedDeclarationTermWithUse statsCount

cachedDeclarationTermWithUse ::
  (CheckedStats -> XName -> Int) ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (CoreExpr, IntMap StableRhs)
cachedDeclarationTermWithUse classify previous current expression = do
  (res, cache, _) <- cachedDeclarationTermWithTail classify False False emptyTailState previous current expression
  freshPure (res, cache)

collectCachedDeclarationSpineWithTail ::
  (CheckedStats -> XName -> Int) ->
  Bool ->
  Bool ->
  TailState ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  [SpineFrame] ->
  Int ->
  ((CheckedSpine, IntMap StableRhs), Int)
collectCachedDeclarationSpineWithTail = collectCachedDeclarationSpineWithTailIn False

collectCachedDeclarationSpineWithTailIn packed classify allowTailRound inFunction st previous current expression revSteps seed =
  seq
    st
    ( seq
        current
        ( seq
            seed
            ( case expression of
                CLet name rep value body ->
                  case runFresh (normalizeStableRhsWithTailIn packed classify allowTailRound inFunction st previous current name value) seed of
                    ((normalized, found, st1), seed1) ->
                      case useChildren normalized of
                        UseAbs _ _ _ ->
                          case runFresh (shareLocalConditional name body) seed1 of
                            (following, seed2) ->
                              collectCachedDeclarationSpineWithTailIn
                                packed
                                classify
                                allowTailRound
                                inFunction
                                st1
                                previous
                                found
                                following
                                (FrameLet name rep normalized : revSteps)
                                seed2
                        _ ->
                          collectCachedDeclarationSpineWithTailIn
                            packed
                            classify
                            allowTailRound
                            inFunction
                            st1
                            previous
                            found
                            body
                            (FrameLet name rep normalized : revSteps)
                            seed1
                CLetRec bindings body ->
                  case runFresh (stableBindingGroupWithTailIn packed classify allowTailRound inFunction st previous current bindings) seed of
                    ((normalized, found, st1), seed1) ->
                      collectCachedDeclarationSpineWithTailIn
                        packed
                        classify
                        allowTailRound
                        inFunction
                        st1
                        previous
                        found
                        body
                        (FrameRec normalized : revSteps)
                        seed1
                _ ->
                  case runFresh (cachedDeclarationPassWithTailIn packed classify allowTailRound inFunction st previous current expression) seed of
                    ((result, cached, stLeaf), seed1) ->
                      let foldSt = if inFunction then stLeaf else withTailBudget 0 stLeaf
                       in case foldSpineStepsWithIn packed classify revSteps (beginSpineWith foldSt result) seed1 of
                            (finalSpine, seed2) -> ((finalSpine, cached), seed2)
            )
        )
    )

collectCachedDeclarationSpine ::
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  [SpineFrame] ->
  Int ->
  ((CheckedSpine, IntMap StableRhs), Int)
collectCachedDeclarationSpine = collectCachedDeclarationSpineWithUse statsCount

collectCachedDeclarationSpineWithUse ::
  (CheckedStats -> XName -> Int) ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  [SpineFrame] ->
  Int ->
  ((CheckedSpine, IntMap StableRhs), Int)
collectCachedDeclarationSpineWithUse classify previous current expression revSteps seed =
  collectCachedDeclarationSpineWithTail classify False False emptyTailState previous current expression revSteps seed

cachedDeclarationSpineWithTail ::
  (CheckedStats -> XName -> Int) ->
  Bool ->
  Bool ->
  TailState ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (CheckedSpine, IntMap StableRhs)
cachedDeclarationSpineWithTail = cachedDeclarationSpineWithTailIn False

cachedDeclarationSpineWithTailIn packed classify allowTailRound inFunction st previous current expression =
  Fresh (\seed -> collectCachedDeclarationSpineWithTailIn packed classify allowTailRound inFunction st previous current expression [] seed)

cachedDeclarationSpine ::
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (CheckedSpine, IntMap StableRhs)
cachedDeclarationSpine = cachedDeclarationSpineWithUse statsCount

cachedDeclarationSpineWithUse ::
  (CheckedStats -> XName -> Int) ->
  IntMap StableRhs ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (CheckedSpine, IntMap StableRhs)
cachedDeclarationSpineWithUse classify previous current expression =
  cachedDeclarationSpineWithTail classify False False emptyTailState previous current expression

-- No projection can start in a subtree without a case whose original
-- scrutinee names a known constructor. A later case can become eligible
-- after a child rewrite, so any positive probe uses the full traversal.
hasConstructorProjectionInt :: IntMap ConstructorFact -> CoreExpr -> Bool
hasConstructorProjectionInt facts expression =
  let visit = hasConstructorProjectionInt facts
   in case expression of
        CLam _ _ body -> visit body
        CApp function argument -> visit function || visit argument
        CLet _ _ value body -> visit value || visit body
        CLetRec bindings body -> L.any (\(_, _, value) -> visit value) bindings || visit body
        CJoin _ _ _ rhs body -> visit rhs || visit body
        CJoinRec _ defs body -> L.any (\(_, _, rhs) -> visit rhs) defs || visit body
        CJump _ args -> L.any visit args
        CCase subject _ _ alternatives ->
          ( case IR.isSeqCore expression of
              Just _ -> visit subject
              Nothing -> case subject of
                CVar name -> IM.member (nameId name) facts
                _ -> visit subject
          )
            || L.any (\(CoreAlt _ body) -> visit body) alternatives
        _ -> False

hasConstructorProjection :: Map XName ConstructorFact -> CoreExpr -> Bool
hasConstructorProjection facts expression = hasConstructorProjectionInt (nameMapToIntMap facts) expression

projectDeclarationSpineInt :: IntMap ConstructorFact -> CoreExpr -> Fresh CoreExpr
projectDeclarationSpineInt = projectConstructorsInt

projectDeclarationSpine :: Map XName ConstructorFact -> CoreExpr -> Fresh CoreExpr
projectDeclarationSpine facts expression = projectDeclarationSpineInt (nameMapToIntMap facts) expression

stableDeclarationIterationsCachedWithTail ::
  (CheckedStats -> XName -> Int) ->
  Map String (Maybe Int) ->
  Int ->
  Int ->
  IntSet ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (CoreExpr, IntMap StableRhs, Bool, IntSet)
stableDeclarationIterationsCachedWithTail = stableDeclarationIterationsCachedWithTailIn False

stableDeclarationIterationsCachedWithTailIn packed = declarationRounds False packed

declarationRounds ::
  Bool ->
  Bool ->
  (CheckedStats -> XName -> Int) ->
  Map String (Maybe Int) ->
  Int ->
  Int ->
  IntSet ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (CoreExpr, IntMap StableRhs, Bool, IntSet)
declarationRounds owned packed classify arities count tailRounds blockedIds previous expression =
  if count == 0
    then freshPure (expression, previous, False, blockedIds)
    else do
      let allowTail = tailRounds > 0
      -- Collect the shared snapshot when the action runs.
      snapshot <- freshPure (projectionFacts owned allowTail True arities IM.empty expression)
      case snapshot of
        ProjectionFacts facts candidates -> do
          let env = ProjectionEnv blockedIds facts
              pass = if owned then ProjectSpine env candidates else Project env
          projected <- if IM.null facts then freshPure expression else sparseFresh pass expression
          let start = TailState 0 blockedIds (if allowTail then facts else IM.empty)
          (next, cached, stAfter) <-
            cachedDeclarationTermWithTailIn packed classify allowTail False start previous IM.empty projected
          let blk2 = tailBlocked stAfter
          if X.equalErased expression next
            then freshPure (expression, cached, True, blk2)
            else
              declarationRounds
                owned
                packed
                classify
                arities
                (count - 1)
                (if tailRounds > 0 then tailRounds - 1 else 0)
                blk2
                cached
                next

stableDeclarationIterationsCached ::
  Map String (Maybe Int) ->
  Int ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (CoreExpr, IntMap StableRhs, Bool)
stableDeclarationIterationsCached = stableDeclarationIterationsCachedWithUse statsCount

stableDeclarationIterationsCachedWithUse ::
  (CheckedStats -> XName -> Int) ->
  Map String (Maybe Int) ->
  Int ->
  IntMap StableRhs ->
  CoreExpr ->
  Fresh (CoreExpr, IntMap StableRhs, Bool)
stableDeclarationIterationsCachedWithUse classify arities count previous expression = do
  (res, cached, converged, _) <-
    stableDeclarationIterationsCachedWithTail classify arities count 0 IS.empty previous expression
  freshPure (res, cached, converged)

stableDeclarationIterations :: Map String (Maybe Int) -> Int -> IntMap StableRhs -> CoreExpr -> Fresh CoreExpr
stableDeclarationIterations arities count previous expression = do
  (result, _, _) <- stableDeclarationIterationsCached arities count previous expression
  freshPure result

freeIds :: IntSet -> IntSet -> CoreExpr -> IntSet
freeIds bound acc expression =
  seq
    bound
    ( seq
        acc
        ( case expression of
            CVar n ->
              let key = nameId n
               in if IS.member key bound then acc else IS.insert key acc
            CLam n _ body ->
              let inside = IS.insert (nameId n) bound
               in seq inside (freeIds inside acc body)
            CApp fn arg ->
              let afterFn = freeIds bound acc fn
               in seq afterFn (freeIds bound afterFn arg)
            CLet n _ rhs body ->
              let afterRhs = freeIds bound acc rhs
                  inside = IS.insert (nameId n) bound
               in seq afterRhs (seq inside (freeIds inside afterRhs body))
            CLetRec ds body ->
              let inside = L.foldlStrict (\known (name, _, _) -> IS.insert (nameId name) known) bound ds
                  afterDefs = seq inside (L.foldlStrict (\known (_, _, rhs) -> freeIds inside known rhs) acc ds)
               in seq afterDefs (freeIds inside afterDefs body)
            CJoin _ j ps rhs body ->
              let rhsBound = L.foldlStrict (\known (_, p) -> IS.insert (nameId p) known) bound ps
                  afterRhs = seq rhsBound (freeIds rhsBound acc rhs)
                  bodyBound = IS.insert (nameId j) bound
               in seq afterRhs (seq bodyBound (freeIds bodyBound afterRhs body))
            CJoinRec _ ds body ->
              let bodyBound = L.foldlStrict (\known (j, _, _) -> IS.insert (nameId j) known) bound ds
                  afterDefs =
                    seq
                      bodyBound
                      ( L.foldlStrict
                          ( \known (_, ps, rhs) ->
                              let rhsBound = L.foldlStrict (\scope (_, p) -> IS.insert (nameId p) scope) bodyBound ps
                               in seq rhsBound (freeIds rhsBound known rhs)
                          )
                          acc
                          ds
                      )
               in seq afterDefs (freeIds bodyBound afterDefs body)
            CJump j args ->
              let key = nameId j
                  afterJ = if IS.member key bound then acc else IS.insert key acc
               in seq afterJ (L.foldlStrict (freeIds bound) afterJ args)
            CCase subject mb _ branches ->
              let afterSubject = freeIds bound acc subject
                  altBase = case mb of Nothing -> bound; Just n -> IS.insert (nameId n) bound
               in seq
                    afterSubject
                    ( seq
                        altBase
                        ( L.foldlStrict
                            ( \known (CoreAlt pattern body) ->
                                let inside = L.foldlStrict (\scope name -> IS.insert (nameId name) scope) altBase (X.patternNames pattern)
                                 in seq inside (freeIds inside known body)
                            )
                            afterSubject
                            branches
                        )
                    )
            _ -> acc
        )
    )

liveDeclarationSpineIds :: CoreExpr -> (CoreExpr, IntSet)
liveDeclarationSpineIds expression =
  let collect term revFrames =
        case term of
          CLet name rep rhs rest -> collect rest (BuiltTermLet name rep rhs : revFrames)
          CLetRec bindings rest -> collect rest (BuiltTermRec bindings : revFrames)
          _ ->
            let live = freeIds IS.empty IS.empty term
             in seq live (rebuild revFrames term live)
      rebuild remaining body live =
        seq
          live
          ( case remaining of
              [] -> (body, live)
              BuiltTermLet name rep rhs : rest ->
                let key = nameId name
                 in if IS.member key live
                      then
                        let remainingLive = IS.delete key live
                            nextLive = seq remainingLive (freeIds IS.empty remainingLive rhs)
                         in seq nextLive (rebuild rest (CLet name rep rhs body) nextLive)
                      else rebuild rest body live
              BuiltTermRec bindings : rest ->
                if L.any (\(name, _, _) -> IS.member (nameId name) live) bindings
                  then
                    let bound = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty bindings
                        remainingLive = seq bound (IS.difference live bound)
                        used =
                          seq
                            remainingLive
                            (L.foldlStrict (\names (_, _, rhs) -> freeIds bound names rhs) remainingLive bindings)
                     in seq used (rebuild rest (CLetRec bindings body) used)
                  else rebuild rest body live
          )
      peelTop term = case term of
        CLam _ _ _ ->
          if longDeclarationFunction term
            then
              let peel revP cur =
                    seq
                      revP
                      ( case cur of
                          CLam p r b -> peel ((p, r) : revP) b
                          _ -> (revP, cur)
                      )
                  rewrap revP body live =
                    seq
                      live
                      ( case revP of
                          [] -> (body, live)
                          (p, r) : rest ->
                            let nextLive = IS.delete (nameId p) live
                             in seq nextLive (rewrap rest (CLam p r body) nextLive)
                      )
               in case peel [] term of
                    (revP, inner) -> case peelTop inner of
                      (inner', live) -> rewrap revP inner' live
            else collect term []
        CApp fn arg ->
          if longDeclarationFunction arg
            then case peelTop arg of
              (arg', liveArg) ->
                let liveAll = freeIds IS.empty liveArg fn
                 in seq liveAll (CApp fn arg', liveAll)
            else collect term []
        _ -> collect term []
   in peelTop expression

-- Find references still needed by the entry before copying its declaration
-- spine. A nonrecursive RHS is in the outer scope. A recursive group binds
-- its names in every RHS and in the continuation. Any reference from the
-- continuation keeps the whole recursive group.
liveDeclarationSpine :: CoreExpr -> (CoreExpr, Set XName)
liveDeclarationSpine expression = case expression of
  CLet name rep rhs rest -> case liveDeclarationSpine rest of
    (body, live) ->
      if S.member compareName name live
        then (CLet name rep rhs body, S.union compareName (free rhs) (S.delete compareName name live))
        else (body, live)
  CLetRec bindings rest -> case liveDeclarationSpine rest of
    (body, live) ->
      if L.any (\(name, _, _) -> S.member compareName name live) bindings
        then
          let used = L.foldl (\names (_, _, rhs) -> S.union compareName names (free rhs)) live bindings
              bound = S.fromList compareName (L.map (\(name, _, _) -> name) bindings)
           in (CLetRec bindings body, S.difference compareName used bound)
        else (body, live)
  _ -> (expression, free expression)

optimizeOwnedWork :: CoreExpr -> Fresh CoreExpr
optimizeOwnedWork = optimizeOwnedUsing identities

optimizeOwnedUsing = optimizeLetSharing False

optimizeLetSharing = optimizeLetSharingIn False

optimizeLetSharingIn packed checked cleanInput expression =
  do
    unique <- copyInt IM.empty (if checked then L.fst (liveDeclarationSpineIds expression) else expression)
    clean <- cleanInput unique
    optimizeClean False packed checked clean

-- Only these checked callers own the freshly renamed, lexically scoped
-- input. An arbitrary cleanup callback cannot certify that invariant.
optimizeCheckedUnique :: CoreExpr -> Fresh CoreExpr
optimizeCheckedUnique unique =
  let clean = checkedIdentitiesUnique unique
   in seq clean (optimizeClean True True True clean)

optimizeClean :: Bool -> Bool -> Bool -> CoreExpr -> Fresh CoreExpr
optimizeClean owned packed checked clean =
  let scopeSeedLimit = (4611686018427387903 :: Int)
      workerFloatBudget = (32 :: Int)
      passFloatBudget = (512 :: Int)
      isScopeLeaf term = case term of
        CVar _ -> True
        CInt _ -> True
        CDouble _ -> True
        CBool _ -> True
        CString _ -> True
        CCon _ -> True
        CPrim _ -> True
        CHole _ -> True
        _ -> False
      allLeaves xs = case xs of
        [] -> True
        x : rest -> if isScopeLeaf x then allLeaves rest else False
      mkLamStrict params body =
        L.foldlStrict (\acc (n, rep) -> CLam n rep acc) body (L.reverse params)
      wrapRevFloats revFloats body =
        L.foldlStrict (\acc (n, v) -> CLet n RepPtr v acc) body revFloats
      dropLamParams ps base =
        if IM.null base
          then IM.empty
          else L.foldlStrict (\acc (n, _) -> IM.delete (nameId n) acc) base ps
      dropJoinParams ps base =
        if IM.null base
          then IM.empty
          else L.foldlStrict (\acc (_, n) -> IM.delete (nameId n) acc) base ps
      dropLetRecNames ds base =
        if IM.null base
          then IM.empty
          else L.foldlStrict (\acc (n, _, _) -> IM.delete (nameId n) acc) base ds
      dropJoinRecNames ds base =
        if IM.null base
          then IM.empty
          else L.foldlStrict (\acc (j, _, _) -> IM.delete (nameId j) acc) base ds
      dropPatternNames pat base =
        if IM.null base
          then IM.empty
          else case pat of
            XConstructorPattern _ ns ->
              L.foldlStrict (\acc mn -> case mn of Nothing -> acc; Just n -> IM.delete (nameId n) acc) base ns
            XDefaultPattern Nothing -> base
            XDefaultPattern (Just n) -> IM.delete (nameId n) base
      blockLamParams ps base =
        L.foldlStrict (\acc (n, _) -> IS.insert (nameId n) acc) base ps
      blockLetRecNames ds base =
        L.foldlStrict (\acc (n, _, _) -> IS.insert (nameId n) acc) base ds
      blockPatternNames pat base = case pat of
        XConstructorPattern _ ns ->
          L.foldlStrict (\acc mn -> case mn of Nothing -> acc; Just n -> IS.insert (nameId n) acc) base ns
        XDefaultPattern Nothing -> base
        XDefaultPattern (Just n) -> IS.insert (nameId n) base
      mapOuterTasks inside arities xs =
        let go rev rest = case rest of
              [] -> L.reverse rev
              x : more -> go ((inside, arities, x) : rev) more
         in go [] xs
      mapCollectTasks blocked xs =
        let go rev rest = case rest of
              [] -> L.reverse rev
              x : more -> go ((blocked, x) : rev) more
         in go [] xs
      buildOuterDefTasks inside innerAr ds body =
        let go rev rest = case rest of
              [] -> L.reverse ((inside, innerAr, body) : rev)
              (_, _, rhs) : more -> go ((inside, innerAr, rhs) : rev) more
         in go [] ds
      buildOuterJoinTasks inside baseAr ds body =
        let go rev rest = case rest of
              [] -> L.reverse ((inside, baseAr, body) : rev)
              (_, ps, rhs) : more ->
                let rAr = dropJoinParams ps baseAr
                 in seq rAr (go ((inside, rAr, rhs) : rev) more)
         in go [] ds
      buildOuterAltTasks inside altBase alts =
        let go rev rest = case rest of
              [] -> L.reverse rev
              CoreAlt pat rhs : more ->
                let aAr = dropPatternNames pat altBase
                 in seq aAr (go ((inside, aAr, rhs) : rev) more)
         in go [] alts
      buildCollectDefTasks innerBlk ds body =
        let go rev rest = case rest of
              [] -> L.reverse ((innerBlk, body) : rev)
              (_, _, rhs) : more -> go ((innerBlk, rhs) : rev) more
         in go [] ds
      buildCollectAltTasks altBase alts =
        let go rev rest = case rest of
              [] -> L.reverse rev
              CoreAlt pat rhs : more ->
                let pBlk = blockPatternNames pat altBase
                 in seq pBlk (go ((pBlk, rhs) : rev) more)
         in go [] alts
      zipDefsTail ds rhss =
        let go rev xs ys = case (xs, ys) of
              ((n, rep, _) : xMore, r : yMore) -> go ((n, rep, r) : rev) xMore yMore
              _ -> L.reverse rev
         in go [] ds rhss
      zipJoinDefsTail ds rhss =
        let go rev xs ys = case (xs, ys) of
              ((j, ps, _) : xMore, r : yMore) -> go ((j, ps, r) : rev) xMore yMore
              _ -> L.reverse rev
         in go [] ds rhss
      zipAltsTail alts rhss =
        let go rev xs ys = case (xs, ys) of
              (CoreAlt pat _ : xMore, r : yMore) -> go (CoreAlt pat r : rev) xMore yMore
              _ -> L.reverse rev
         in go [] alts rhss
      peelBeta revP restArgs core = case (core, restArgs) of
        (CLam x rep inner, _ : more) -> peelBeta ((x, rep) : revP) more inner
        _ -> (L.reverse revP, core)
      takeCallStrict blocked count args =
        let go rev remCount rest =
              seq
                remCount
                ( if remCount <= 0
                    then Just (L.reverse rev, rest)
                    else case rest of
                      [] -> Nothing
                      a : more -> case a of
                        CVar v ->
                          if IS.member (nameId v) blocked
                            then Nothing
                            else go (a : rev) (remCount - 1) more
                        _ -> Nothing
                )
         in go [] count args
      collectResume arities revFloats val frames seed remWorker remPass =
        seq
          revFloats
          ( seq
              val
              ( seq
                  seed
                  ( seq
                      remWorker
                      ( seq
                          remPass
                          ( case frames of
                              [] -> Just (revFloats, val, seed, remPass)
                              (revDone, remaining, finishRev) : restFrames ->
                                let done1 = val : revDone
                                 in case remaining of
                                      [] ->
                                        let built = finishRev done1
                                         in seq built (collectResume arities revFloats built restFrames seed remWorker remPass)
                                      (nextBlk, nextExpr) : more ->
                                        collectDescend arities nextBlk revFloats nextExpr ((done1, more, finishRev) : restFrames) seed remWorker remPass
                          )
                      )
                  )
              )
          )
      collectDescend arities blocked revFloats term frames seed remWorker remPass =
        seq
          blocked
          ( seq
              revFloats
              ( seq
                  seed
                  ( seq
                      remWorker
                      ( seq
                          remPass
                          ( case term of
                              CApp _ _ -> case applications term of
                                (h, args) ->
                                  let visitOriginal =
                                        if isScopeLeaf h
                                          then
                                            if allLeaves args
                                              then collectResume arities revFloats term frames seed remWorker remPass
                                              else case args of
                                                [] -> collectResume arities revFloats h frames seed remWorker remPass
                                                a0 : aMore ->
                                                  let tasks = mapCollectTasks blocked aMore
                                                      finishRev revDone = IR.mkApp h (L.reverse revDone)
                                                   in collectDescend arities blocked revFloats a0 (([], tasks, finishRev) : frames) seed remWorker remPass
                                          else
                                            let tasks = mapCollectTasks blocked args
                                                finishRev revDone = case L.reverse revDone of
                                                  h' : args' -> IR.mkApp h' args'
                                                  _ -> term
                                             in collectDescend arities blocked revFloats h (([], tasks, finishRev) : frames) seed remWorker remPass
                                   in case h of
                                        CVar f ->
                                          if L.not (IS.member (nameId f) blocked)
                                            then case IM.lookup (nameId f) arities of
                                              Just n -> case takeCallStrict blocked n args of
                                                Just (stable, rest) ->
                                                  if seed >= scopeSeedLimit || remWorker <= 0 || remPass <= 0
                                                    then Nothing
                                                    else
                                                      let v = XName seed "native"
                                                          seed1 = L.advanceIdentity seed 1
                                                          remW1 = remWorker - 1
                                                          remP1 = remPass - 1
                                                          f1 = (v, IR.mkApp h stable) : revFloats
                                                       in seq
                                                            seed1
                                                            ( seq
                                                                remW1
                                                                ( seq
                                                                    remP1
                                                                    ( case rest of
                                                                        [] -> collectResume arities f1 (CVar v) frames seed1 remW1 remP1
                                                                        r0 : rMore ->
                                                                          let tasks = mapCollectTasks blocked rMore
                                                                              finishRev revDone = IR.mkApp (CVar v) (L.reverse revDone)
                                                                           in collectDescend arities blocked f1 r0 (([], tasks, finishRev) : frames) seed1 remW1 remP1
                                                                    )
                                                                )
                                                            )
                                                Nothing -> visitOriginal
                                              Nothing -> visitOriginal
                                            else visitOriginal
                                        _ -> visitOriginal
                              CLet n rep v b ->
                                let nextBlk = IS.insert (nameId n) blocked
                                 in seq
                                      nextBlk
                                      ( if isScopeLeaf v
                                          then
                                            let finishRev revDone = case revDone of
                                                  b' : _ -> CLet n rep v b'
                                                  _ -> term
                                             in collectDescend arities nextBlk revFloats b (([], [], finishRev) : frames) seed remWorker remPass
                                          else
                                            let finishRev revDone = case revDone of
                                                  b' : v' : _ -> CLet n rep v' b'
                                                  _ -> term
                                             in collectDescend arities blocked revFloats v (([], [(nextBlk, b)], finishRev) : frames) seed remWorker remPass
                                      )
                              CLetRec ds body ->
                                let innerBlk = blockLetRecNames ds blocked
                                 in seq
                                      innerBlk
                                      ( case buildCollectDefTasks innerBlk ds body of
                                          (tBlk, tExpr) : tMore ->
                                            let finishRev revDone = case revDone of
                                                  b' : revRhss -> CLetRec (zipDefsTail ds (L.reverse revRhss)) b'
                                                  _ -> term
                                             in collectDescend arities tBlk revFloats tExpr (([], tMore, finishRev) : frames) seed remWorker remPass
                                          [] -> collectResume arities revFloats term frames seed remWorker remPass
                                      )
                              CCase x mb rep alts ->
                                let altBase = case mb of
                                      Nothing -> blocked
                                      Just n -> IS.insert (nameId n) blocked
                                 in seq
                                      altBase
                                      ( let tasks = buildCollectAltTasks altBase alts
                                            finishRev revDone = case L.reverse revDone of
                                              x' : altRhss -> CCase x' mb rep (zipAltsTail alts altRhss)
                                              _ -> term
                                         in collectDescend arities blocked revFloats x (([], tasks, finishRev) : frames) seed remWorker remPass
                                      )
                              _ -> collectResume arities revFloats term frames seed remWorker remPass
                          )
                      )
                  )
              )
          )
      collectStrict arities initBlocked rootExpr initSeed remPass =
        collectDescend arities initBlocked [] rootExpr [] initSeed workerFloatBudget remPass
      resume val frames seed remPass =
        seq
          val
          ( seq
              seed
              ( seq
                  remPass
                  ( case frames of
                      [] -> Just (val, seed, remPass)
                      (revDone, remaining, finishRev) : restFrames ->
                        let done1 = val : revDone
                         in case remaining of
                              [] ->
                                let built = finishRev done1
                                 in seq built (resume built restFrames seed remPass)
                              (nextIn, nextAr, nextExpr) : more ->
                                descend nextIn nextAr nextExpr ((done1, more, finishRev) : restFrames) seed remPass
                  )
              )
          )
      descend inside arities term frames seed remPass =
        seq
          inside
          ( seq
              arities
              ( seq
                  seed
                  ( seq
                      remPass
                      ( case term of
                          CLet name rep value body ->
                            if isScopeLeaf value
                              then
                                let nextAr = if IM.null arities then IM.empty else IM.delete (nameId name) arities
                                    finishRev revDone = case revDone of
                                      b' : _ -> CLet name rep value b'
                                      _ -> term
                                 in seq nextAr (descend inside nextAr body (([], [], finishRev) : frames) seed remPass)
                              else case value of
                                CLam _ _ _ -> case IR.lambdasWithRep value of
                                  (params, core) ->
                                    let available = dropLamParams params arities
                                        nextAr =
                                          if inside
                                            then IM.insert (nameId name) (L.length params) arities
                                            else if IM.null arities then IM.empty else IM.delete (nameId name) arities
                                     in seq
                                          available
                                          ( seq
                                              nextAr
                                              ( if IM.null available
                                                  then
                                                    let finishRev revDone = case revDone of
                                                          body' : rhs' : _ -> CLet name rep (mkLamStrict params rhs') body'
                                                          _ -> term
                                                     in descend True available core (([], [(inside, nextAr, body)], finishRev) : frames) seed remPass
                                                  else case collectStrict available (blockLamParams params IS.empty) core seed remPass of
                                                    Nothing -> Nothing
                                                    Just (revFloats, raw, seed1, remPass1) ->
                                                      let finishRev revDone = case revDone of
                                                            body' : rhs' : _ -> wrapRevFloats revFloats (CLet name rep (mkLamStrict params rhs') body')
                                                            _ -> term
                                                       in descend True available raw (([], [(inside, nextAr, body)], finishRev) : frames) seed1 remPass1
                                              )
                                          )
                                _ ->
                                  let nextAr = if IM.null arities then IM.empty else IM.delete (nameId name) arities
                                      finishRev revDone = case revDone of
                                        body' : rhs' : _ -> CLet name rep rhs' body'
                                        _ -> term
                                   in seq nextAr (descend inside arities value (([], [(inside, nextAr, body)], finishRev) : frames) seed remPass)
                          CLetRec definitions body ->
                            let withinAr = dropLetRecNames definitions arities
                             in seq
                                  withinAr
                                  ( case buildOuterDefTasks inside withinAr definitions body of
                                      (tIn, tAr, tExpr) : tMore ->
                                        let finishRev revDone = case revDone of
                                              b' : revRhss -> CLetRec (zipDefsTail definitions (L.reverse revRhss)) b'
                                              _ -> term
                                         in descend tIn tAr tExpr (([], tMore, finishRev) : frames) seed remPass
                                      [] -> resume term frames seed remPass
                                  )
                          CLam _ _ _ -> case IR.lambdasWithRep term of
                            (params, core) ->
                              let available = dropLamParams params arities
                               in seq
                                    available
                                    ( if IM.null available
                                        then
                                          let finishRev revDone = case revDone of
                                                rhs' : _ -> mkLamStrict params rhs'
                                                _ -> term
                                           in descend True available core (([], [], finishRev) : frames) seed remPass
                                        else case collectStrict available (blockLamParams params IS.empty) core seed remPass of
                                          Nothing -> Nothing
                                          Just (revFloats, raw, seed1, remPass1) ->
                                            let finishRev revDone = case revDone of
                                                  rhs' : _ -> wrapRevFloats revFloats (mkLamStrict params rhs')
                                                  _ -> term
                                             in descend True available raw (([], [], finishRev) : frames) seed1 remPass1
                                    )
                          CApp _ _ -> case applications term of
                            (headExpr@(CPrim p), act : CLam x rep body : rest) ->
                              if (case p of PSTBind -> True; PIOBind -> True; _ -> False)
                                then
                                  let bodyAr = if IM.null arities then IM.empty else IM.delete (nameId x) arities
                                      moreTasks = mapOuterTasks inside arities rest
                                      finishRev revDone = case L.reverse revDone of
                                        a' : b' : rest' -> IR.mkApp headExpr (a' : CLam x rep b' : rest')
                                        _ -> term
                                   in seq bodyAr (descend inside arities act (([], (True, bodyAr, body) : moreTasks, finishRev) : frames) seed remPass)
                                else
                                  let moreTasks = mapOuterTasks inside arities (CLam x rep body : rest)
                                      finishRev revDone = IR.mkApp headExpr (L.reverse revDone)
                                   in descend inside arities act (([], moreTasks, finishRev) : frames) seed remPass
                            (lam@(CLam _ _ _), args@(_ : _)) ->
                              case peelBeta [] args lam of
                                (appliedParams, core) ->
                                  let bodyAr = dropLamParams appliedParams arities
                                      argTasks = mapOuterTasks inside arities args
                                      finishRev revDone = case L.reverse revDone of
                                        c' : args' -> IR.mkApp (mkLamStrict appliedParams c') args'
                                        _ -> term
                                   in seq bodyAr (descend True bodyAr core (([], argTasks, finishRev) : frames) seed remPass)
                            (headExpr, args) ->
                              if isScopeLeaf headExpr
                                then
                                  if allLeaves args
                                    then resume term frames seed remPass
                                    else case args of
                                      [] -> resume headExpr frames seed remPass
                                      a0 : aMore ->
                                        let moreTasks = mapOuterTasks inside arities aMore
                                            finishRev revDone = IR.mkApp headExpr (L.reverse revDone)
                                         in descend inside arities a0 (([], moreTasks, finishRev) : frames) seed remPass
                                else
                                  let argTasks = mapOuterTasks inside arities args
                                      finishRev revDone = case L.reverse revDone of
                                        h' : args' -> IR.mkApp h' args'
                                        _ -> term
                                   in descend inside arities headExpr (([], argTasks, finishRev) : frames) seed remPass
                          CJoin kind j ps rhs body ->
                            let rhsAr = dropJoinParams ps arities
                                bodyAr = if IM.null arities then IM.empty else IM.delete (nameId j) arities
                                finishRev revDone = case revDone of
                                  b' : r' : _ -> CJoin kind j ps r' b'
                                  _ -> term
                             in seq rhsAr (seq bodyAr (descend inside rhsAr rhs (([], [(inside, bodyAr, body)], finishRev) : frames) seed remPass))
                          CJoinRec kind defs body ->
                            let baseAr = dropJoinRecNames defs arities
                             in seq
                                  baseAr
                                  ( case buildOuterJoinTasks inside baseAr defs body of
                                      (tIn, tAr, tExpr) : tMore ->
                                        let finishRev revDone = case revDone of
                                              b' : revRhss -> CJoinRec kind (zipJoinDefsTail defs (L.reverse revRhss)) b'
                                              _ -> term
                                         in descend tIn tAr tExpr (([], tMore, finishRev) : frames) seed remPass
                                      [] -> resume term frames seed remPass
                                  )
                          CJump j args ->
                            if allLeaves args
                              then resume term frames seed remPass
                              else case args of
                                [] -> resume term frames seed remPass
                                a0 : aMore ->
                                  let moreTasks = mapOuterTasks inside arities aMore
                                      finishRev revDone = CJump j (L.reverse revDone)
                                   in descend inside arities a0 (([], moreTasks, finishRev) : frames) seed remPass
                          CCase subj mb rep branches ->
                            let altBase =
                                  if IM.null arities
                                    then IM.empty
                                    else case mb of
                                      Nothing -> arities
                                      Just n -> IM.delete (nameId n) arities
                             in seq
                                  altBase
                                  ( let altTasks = buildOuterAltTasks inside altBase branches
                                        finishRev revDone = case L.reverse revDone of
                                          s' : altRhss -> CCase s' mb rep (zipAltsTail branches altRhss)
                                          _ -> term
                                     in descend inside arities subj (([], altTasks, finishRev) : frames) seed remPass
                                  )
                          _ -> resume term frames seed remPass
                      )
                  )
              )
          )
      peelFactoryLam expr seed remPass = case expr of
        CLam _ _ _ -> case IR.lambdasWithRep expr of
          (params, body) -> case descend False IM.empty body [] seed remPass of
            Nothing -> Nothing
            Just (scoped, seed1, remPass1) -> Just (mkLamStrict params scoped, seed1, remPass1)
        _ -> descend False IM.empty expr [] seed remPass
      scopeTop expr seed = case expr of
        CApp (CApp (CCon "(,)") (CCon "()")) rhs@(CLam _ _ _) ->
          case peelFactoryLam rhs seed passFloatBudget of
            Nothing -> Nothing
            Just (rhs', seed1, _) -> Just (CApp (CApp (CCon "(,)") (CCon "()")) rhs', seed1)
        CLet f rep rhs@(CLam _ _ _) body@(CApp (CApp (CCon "(,)") (CCon "()")) (CVar used)) ->
          if eqName f used
            then case peelFactoryLam rhs seed passFloatBudget of
              Nothing -> Nothing
              Just (rhs', seed1, _) -> Just (CLet f rep rhs' body, seed1)
            else case descend False IM.empty expr [] seed passFloatBudget of
              Nothing -> Nothing
              Just (res, seed1, _) -> Just (res, seed1)
        CLam _ _ _ ->
          if longDeclarationFunction expr
            then case peelFactoryLam expr seed passFloatBudget of
              Nothing -> Nothing
              Just (res, seed1, _) -> Just (res, seed1)
            else case descend False IM.empty expr [] seed passFloatBudget of
              Nothing -> Nothing
              Just (res, seed1, _) -> Just (res, seed1)
        CApp fn arg ->
          if longDeclarationFunction arg
            then case descend False IM.empty fn [] seed passFloatBudget of
              Nothing -> Nothing
              Just (fn', seed1, remPass1) -> case peelFactoryLam arg seed1 remPass1 of
                Nothing -> Nothing
                Just (arg', seed2, _) -> Just (CApp fn' arg', seed2)
            else case descend False IM.empty expr [] seed passFloatBudget of
              Nothing -> Nothing
              Just (res, seed1, _) -> Just (res, seed1)
        _ -> case descend False IM.empty expr [] seed passFloatBudget of
          Nothing -> Nothing
          Just (res, seed1, _) -> Just (res, seed1)
   in do
        recursive <- fixedPointsWithFields (if checked then closedFields clean else IM.empty) clean
        let arities = if owned then ownedConstructorArities recursive else constructorArities recursive
        lifted <- liftConstructorFieldsFor checked arities recursive
        result <-
          if checked
            then do
              scoped <-
                if owned
                  then
                    Fresh
                      ( \seed ->
                          if seed >= scopeSeedLimit
                            then (lifted, seed)
                            else case scopeTop lifted seed of
                              Nothing -> (lifted, seed)
                              Just pair -> pair
                      )
                  else freshPure lifted
              (simple, cached, converged, blk1) <- declarationRounds owned packed indexedSpineUseClass arities 16 2 IS.empty IM.empty scoped
              beforeSpec <- freshSeed
              (specialized, blk2) <- specializeHigherOrderWithBlocked blk1 simple
              afterSpec <- freshSeed
              if converged && beforeSpec == afterSpec
                then freshPure specialized
                else do
                  (final, _, _, _) <- declarationRounds owned packed indexedSpineUseClass arities 16 0 blk2 cached specialized
                  freshPure final
            else do
              simple <- iterationsOwnedFor False arities 16 lifted
              specialized <- specializeHigherOrder simple
              iterationsOwnedFor False arities 16 specialized
        if checked then scopeSharedCalls False IM.empty result else freshPure result

-- On unique Core a maximal spine accounts for one use, including a bare
-- name as a zero-argument call. Exceeding a budget discards the whole row.
compactLocalCalls :: IntSet -> CoreExpr -> CoreExpr
compactLocalCalls protected term =
  let -- A Left frame closes exactly one RHS. Counting opaque regions here
      -- avoids rescanning nested definitions for joins during refinement.
      localCalls joinCount calls pending =
        seq
          calls
          ( case pending of
              [] -> calls
              Left (i, startJoins) : rest ->
                let kept = if joinCount == startJoins then calls else IM.delete i calls
                 in localCalls joinCount kept rest
              Right (inside, loopsInScope, expr) : rest ->
                let push child = Right (inside, loopsInScope, child)
                    next = localCalls joinCount calls
                    descend args = L.foldlStrict (\work arg -> push arg : work) rest args
                    define n loops rhs body =
                      let i = nameId n
                          visit = Right (inside, loops, rhs)
                          more = push body : rest
                       in case rhs of
                            CLam _ _ (CLam _ _ _) ->
                              if inside && IS.notMember i protected
                                then localCalls joinCount (IM.insert i (rhs, (0, 0), ([], [])) calls) (visit : Left (i, joinCount) : more)
                                else next (visit : more)
                            _ -> next (visit : more)
                    opaque =
                      let nextJoins = joinCount + 1
                          kept = if IM.null calls then calls else L.foldlStrict (\acc key -> IM.delete key acc) calls (IS.toList (coreFreeIdsStrict expr))
                       in seq nextJoins (seq kept (localCalls nextJoins kept rest))
                    call n args more =
                      let i = nameId n
                       in case IM.lookup i calls of
                            Nothing -> next more
                            Just (rhs, (edges, slots), (outside, loops)) ->
                              let total = slots + L.length args
                                  rows = if IS.member i loopsInScope then (outside, args : loops) else (args : outside, loops)
                                  table = if edges >= 64 || total > 32768 then IM.delete i calls else IM.insert i (rhs, (edges + 1, total), rows) calls
                               in localCalls joinCount table more
                 in case expr of
                      CLam _ _ body -> next (Right (True, loopsInScope, body) : rest)
                      CLet n RepPtr rhs body -> define n loopsInScope rhs body
                      CLetRec [(n, RepPtr, rhs)] body ->
                        let nextLoops = IS.insert (nameId n) loopsInScope
                         in seq nextLoops (define n nextLoops rhs body)
                      CVar n -> call n [] rest
                      CApp _ _ -> case applications expr of
                        (CVar n, args) -> call n args (descend args)
                        (head, args) -> next (push head : descend args)
                      CJoin _ _ _ _ _ -> opaque
                      CJoinRec _ _ _ -> opaque
                      CJump _ _ -> opaque
                      _ -> next (descend (IR.subterms expr))
          )
      -- Intersect actual variable identities across entries. The first
      -- formal represents a class. Non-pointers never participate.
      refineLocalSlots params classes args =
        let step (groups, rev) item = case item of
              ((n, RepPtr), (Just old, CVar x)) ->
                let group = IM.findWithDefault IM.empty (nameId old) groups
                 in case IM.lookup (nameId x) group of
                      Just representative -> (groups, Just representative : rev)
                      Nothing ->
                        let inner = IM.insert (nameId x) n group
                            next = IM.insert (nameId old) inner groups
                         in seq inner (seq next (next, Just n : rev))
              _ -> (groups, Nothing : rev)
         in L.reverse (L.snd (L.foldlStrict step (IM.empty, []) (L.zip params (L.zip classes args))))
      -- Every removed column and its representative must pass through
      -- every self call positionally. Other columns may change.
      compactLocalSlots calls =
        let step state@(edits, aliases) (i, (rhs, _, (rows, loops))) =
              case IR.lambdasWithRep rhs of
                (params@((first, _) : _ : _), _) ->
                  let width = L.length params
                      exact row = L.length row == width
                      classes = L.foldlStrict (refineLocalSlots params) (L.replicate width (Just first)) rows
                      duplicate pair = case pair of
                        ((n, _), Just target) -> if eqName n target then Nothing else Just (nameId n, target)
                        _ -> Nothing
                      copies = IM.fromList (L.mapMaybe duplicate (L.zip params classes))
                      tied = blockCallNames (IM.elems copies) (IM.keysSet copies)
                      same pair = case pair of
                        ((n, _), arg) -> IS.notMember (nameId n) tied || (case arg of CVar actual -> eqName n actual; _ -> False)
                      preserves row = L.all same (L.zip params row)
                      mask = L.map (\(n, _) -> IM.member (nameId n) copies) params
                      nextEdits = IM.insert i mask edits
                      nextAliases = IM.union copies aliases
                   in if L.not (L.null rows)
                        && width
                        <= 4096
                        && L.all exact rows
                        && L.all exact loops
                        && L.not (IM.null copies)
                        && L.all preserves loops
                        then seq nextEdits (seq nextAliases (nextEdits, nextAliases))
                        else state
                _ -> state
         in L.foldlStrict step (IM.empty, IM.empty) (IM.toList calls)
      -- Rewrite binders and saturated spines together on unique Core.
      editLocalCalls (edits, aliases) root =
        let -- Each alias points straight to a retained formal in the same binding.
            -- Globally unique binders keep other bindings from renaming it.
            rename n = IM.findWithDefault n (nameId n) aliases
            keep mask xs = L.mapMaybe (\(remove, x) -> if remove then Nothing else Just x) (L.zip mask xs)
            binding n rhs = case IM.lookup (nameId n) edits of
              Nothing -> rewrite rhs
              Just mask -> case IR.lambdasWithRep rhs of
                (params, body) -> IR.mkLam (keep mask params) (rewrite body)
            rewrite term = case term of
              CVar n -> CVar (rename n)
              CLet n rep rhs body -> CLet n rep (binding n rhs) (rewrite body)
              CLetRec ds body -> CLetRec (L.map (\(n, rep, rhs) -> (n, rep, binding n rhs)) ds) (rewrite body)
              CApp _ _ -> case applications term of
                (head, args) ->
                  let retained = case head of
                        CVar n -> case IM.lookup (nameId n) edits of Nothing -> args; Just mask -> keep mask args
                        _ -> args
                   in IR.mkApp (rewrite head) (L.map rewrite retained)
              _ -> mapErasedChildren rewrite term
         in if IM.null edits then root else rewrite root
   in editLocalCalls (compactLocalSlots (localCalls 0 IM.empty [Right (False, IS.empty, term)])) term

-- A complete call to a local worker has the same meaning on each invocation
-- of a callback when its arguments all predate that callback. Keep the call
-- lazy and share each occurrence independently, even for different evidence.
scopeSharedCalls :: Bool -> IntMap Int -> CoreExpr -> Fresh CoreExpr
scopeSharedCalls inside arities term =
  let visit = scopeSharedCalls inside arities
      alternative baseArities (CoreAlt pattern rhs) = do
        let names = X.patternNames pattern
        result <- scopeSharedCalls inside (dropCallNames names baseArities) rhs
        freshPure (CoreAlt pattern result)
   in case term of
        CLet name rep value body -> do
          (bindings, rhs) <- scopeWorkerCalls inside arities value
          let next = case (inside, lambdas value) of
                (True, (_ : xs, _)) -> IM.insert (nameId name) (1 + L.length xs) arities
                _ -> IM.delete (nameId name) arities
          rest <- scopeSharedCalls inside next body
          freshPure (wrapScopeCalls bindings (CLet name rep rhs rest))
        CApp (CApp (CPrim p) act) (CLam x rep body) ->
          if (case p of PSTBind -> True; PIOBind -> True; _ -> False)
            then do
              a <- visit act
              let bodyArities = IM.delete (nameId x) arities
              b <- seq bodyArities (scopeSharedCalls True bodyArities body)
              freshPure (CApp (CApp (CPrim p) a) (CLam x rep b))
            else children visit term
        CLam _ _ _ -> do
          (bindings, rhs) <- scopeWorkerCalls inside arities term
          freshPure (wrapScopeCalls bindings rhs)
        CLetRec definitions body ->
          let names = L.map (\(n, _, _) -> n) definitions
              within = scopeSharedCalls inside (dropCallNames names arities)
              binding (n, rep, rhs) = do r <- within rhs; freshPure (n, rep, r)
           in do ds <- traverseFresh binding definitions; b <- within body; freshPure (CLetRec ds b)
        CJoin kind j ps rhs body -> do
          r <- scopeSharedCalls inside (dropCallNames (L.map L.snd ps) arities) rhs
          b <- scopeSharedCalls inside (IM.delete (nameId j) arities) body
          freshPure (CJoin kind j ps r b)
        CJoinRec kind defs body ->
          let baseArities = dropCallNames (L.map (\(j, _, _) -> j) defs) arities
              visitDef (j, ps, rhs) = do
                r <- scopeSharedCalls inside (dropCallNames (L.map L.snd ps) baseArities) rhs
                freshPure (j, ps, r)
           in do ds <- traverseFresh visitDef defs; b <- scopeSharedCalls inside baseArities body; freshPure (CJoinRec kind ds b)
        CJump j args -> do as <- traverseFresh visit args; freshPure (CJump j as)
        CCase subj mb rep branches -> do
          s <- visit subj
          let altArities = case mb of Nothing -> arities; Just n -> IM.delete (nameId n) arities
          bs <- traverseFresh (alternative altArities) branches
          freshPure (CCase s mb rep bs)
        _ -> children visit term

wrapScopeCalls :: [(XName, CoreExpr)] -> CoreExpr -> CoreExpr
wrapScopeCalls bindings body = L.foldr (\(name, value) -> CLet name RepPtr value) body bindings

blockCallNames :: [XName] -> IntSet -> IntSet
blockCallNames names seen = L.foldlStrict (\known n -> IS.insert (nameId n) known) seen names

dropCallNames :: forall a. [XName] -> IntMap a -> IntMap a
dropCallNames names seen = L.foldlStrict (\known n -> IM.delete (nameId n) known) seen names

scopeWorkerCalls :: Bool -> IntMap Int -> CoreExpr -> Fresh ([(XName, CoreExpr)], CoreExpr)
scopeWorkerCalls inside arities term = case IR.lambdasWithRep term of
  ([], _) -> do result <- scopeSharedCalls inside arities term; freshPure ([], result)
  (params, core) -> do
    let names = L.map L.fst params
        available = dropCallNames names arities
    (floats, raw) <-
      if IM.null available
        then freshPure ([], core)
        else collectScopeCalls available (blockCallNames names IS.empty) core
    result <- scopeSharedCalls True available raw
    freshPure (floats, IR.mkLam params result)

collectScopeCalls :: IntMap Int -> IntSet -> CoreExpr -> Fresh ([(XName, CoreExpr)], CoreExpr)
collectScopeCalls arities blocked term =
  let visit = collectScopeCalls arities blocked
      withNames names = collectScopeCalls arities (blockCallNames names blocked)
      constant arg = case arg of CVar v -> L.not (IS.member (nameId v) blocked); _ -> False
      spine head args = do
        (hs, h) <- head
        rows <- traverseFresh visit args
        freshPure (L.append hs (L.concatMap L.fst rows), IR.mkApp h (L.map L.snd rows))
      takeCall count args = case args of
        [] -> if count == 0 then Just ([], []) else Nothing
        a : rest ->
          if count == 0
            then Just ([], args)
            else
              if constant a
                then case takeCall (count - 1) rest of
                  Nothing -> Nothing
                  Just (front, back) -> Just (a : front, back)
                else Nothing
      binding scope (name, rep, rhs) = do (fs, r) <- scope rhs; freshPure (fs, (name, rep, r))
      branch altBlocked (CoreAlt pattern rhs) = do
        (fs, r) <- collectScopeCalls arities (blockCallNames (X.patternNames pattern) altBlocked) rhs
        freshPure (fs, CoreAlt pattern r)
   in case term of
        CApp _ _ -> case applications term of
          (h, args) ->
            let original = spine (visit h) args
             in case h of
                  CVar f ->
                    if IS.member (nameId f) blocked
                      then original
                      else case IM.lookup (nameId f) arities of
                        Nothing -> original
                        Just n -> case takeCall n args of
                          Nothing -> original
                          Just (stable, rest) -> do
                            v <- freshName
                            spine (freshPure ([(v, IR.mkApp h stable)], CVar v)) rest
                  _ -> original
        CLet n rep v b -> do
          (vs, value) <- visit v
          (bs, body) <- withNames [n] b
          freshPure (L.append vs bs, CLet n rep value body)
        CLetRec ds body ->
          let inner = withNames (L.map (\(n, _, _) -> n) ds)
           in do
                rows <- traverseFresh (binding inner) ds
                (bs, b) <- inner body
                freshPure (L.append (L.concatMap L.fst rows) bs, CLetRec (L.map L.snd rows) b)
        CCase x mb rep alts -> do
          (xs, v) <- visit x
          let altBlocked = case mb of Nothing -> blocked; Just n -> IS.insert (nameId n) blocked
          rows <- traverseFresh (branch altBlocked) alts
          freshPure (L.append xs (L.concatMap L.fst rows), CCase v mb rep (L.map L.snd rows))
        _ -> freshPure ([], term)

-- Specialize a private recursive worker entered by one saturated call.
-- A static function argument stays fixed when every recursive call passes
-- the formal itself or the same primitive. Any partial application, escape,
-- or different argument keeps the original calling convention.
compactStaticRecursion :: CoreExpr -> CoreExpr
compactStaticRecursion expression =
  L.fst (runFresh (specializeStaticRecursion expression) (L.advanceIdentity (maxIdentity expression) 1))

specializeStaticRecursion :: CoreExpr -> Fresh CoreExpr
specializeStaticRecursion expression = do
  normalized <- children specializeStaticRecursion expression
  case normalized of
    -- Encoding the canonical character list of a literal gives that string.
    CApp (CPrim PTextFromChars) (CApp (CPrim PTextToChars) literal@(CString _)) ->
      freshPure literal
    CLetRec [(worker, wRep, rhs)] entry -> case (IR.lambdasWithRep rhs, applications entry) of
      ((paramReps, body), (CVar called, arguments)) ->
        let parameters = L.map L.fst paramReps
            slots =
              L.zipWith
                (\parameter argument -> (parameter, staticPrimitive argument))
                parameters
                arguments
            fixed =
              L.mapMaybe
                ( \(name, expected) -> case expected of
                    Just primitive -> Just (name, CPrim primitive)
                    Nothing -> Nothing
                )
                slots
            retainedReps =
              L.mapMaybe
                ( \(paramRep, (_, expected)) -> case expected of
                    Nothing -> Just paramRep
                    Just _ -> Nothing
                )
                (L.zip paramReps slots)
         in if eqName worker called
              && L.length parameters
              == L.length arguments
              && L.not (L.null fixed)
              && L.not (L.null retainedReps)
              && L.all (\argument -> occurrences 1 worker argument == 0) arguments
              && uniformStaticRecursion worker slots body
              then do
                let plan = L.map L.snd slots
                contracted <- contractStaticRecursion worker plan body
                specialized <- copy (M.fromList compareName fixed) contracted
                freshPure
                  ( CLetRec
                      [(worker, wRep, IR.mkLam retainedReps specialized)]
                      (IR.mkApp (CVar worker) (dynamicArguments plan arguments))
                  )
              else freshPure normalized
      _ -> freshPure normalized
    CLetRec bindings _ -> if textWorkerGroup bindings then foldStaticConversions normalized else freshPure normalized
    _ -> freshPure normalized

-- A direct primitive argument from a sibling starts a bounded local analysis.
-- Check every use of each private function, including references in argument
-- position. A partial call or escape makes all its formals unknown.
textWorkerGroup :: [(XName, RuntimeRep, CoreExpr)] -> Bool
textWorkerGroup bindings = case bindings of
  _ : _ : _ ->
    L.null (L.drop 4 bindings)
      && L.any
        ( \(self, _, fn) ->
            case applications (L.snd (lambdas fn)) of
              (CVar target, args) ->
                L.not (eqName target self)
                  && L.any (\(n, _, _) -> eqName target n) bindings
                  && L.any textConverter args
              _ -> False
        )
        bindings
  _ -> False

textConverter :: CoreExpr -> Bool
textConverter term = case term of CPrim PTextFromChars -> True; _ -> False

privateFunctions :: CoreExpr -> [(XName, [XName])] -> [(XName, [XName])]
privateFunctions term rest =
  let put (name, fn) tail = case lambdas fn of
        ([], _) -> tail
        (parameters, _) -> (name, parameters) : tail
      below = L.foldr privateFunctions rest (subterms term)
   in case term of
        CLet name _ rhs _ -> put (name, rhs) below
        CLetRec defs _ -> L.foldr (\(name, _, rhs) acc -> put (name, rhs) acc) below defs
        _ -> below

regionBinders :: CoreExpr -> [XName] -> [XName]
regionBinders term rest =
  let below = L.foldr regionBinders rest (subterms term)
   in case term of
        CLam n _ _ -> n : below
        CLet n _ _ _ -> n : below
        CLetRec defs _ -> L.foldr (\(n, _, _) tail -> n : tail) below defs
        CJoin _ j ps _ _ -> j : L.append (L.map L.snd ps) below
        CJoinRec _ defs _ -> L.foldr (\(j, ps, _) tail -> j : L.append (L.map L.snd ps) tail) below defs
        CCase _ mb _ branches ->
          let withBranches =
                L.foldr
                  ( \(CoreAlt pattern _) tail ->
                      L.append (X.patternNames pattern) tail
                  )
                  below
                  branches
           in case mb of Nothing -> withBranches; Just n -> n : withBranches
        _ -> below

privateCalls :: Map XName [XName] -> Map XName [[CoreExpr]] -> CoreExpr -> Map XName [[CoreExpr]]
privateCalls functions known term = case applications term of
  (head, args) ->
    let here = case head of
          CVar target ->
            if M.member compareName target functions
              then M.insertWith compareName L.append target [args] known
              else known
          _ -> L.foldlStrict (privateCalls functions) known (subterms head)
     in L.foldlStrict (privateCalls functions) here args

-- Nothing rules out a slot. Otherwise it records the supplying formals and
-- whether any call supplies the converter directly.
conversionInputs functions calls =
  L.concatMap
    ( \(target, parameters) ->
        let uses = M.findWithDefault compareName [] target calls
            arity = L.length parameters
            add observed value = case observed of
              Nothing -> Nothing
              Just (concrete, names) -> case value of
                CPrim PTextFromChars -> Just (True, names)
                CVar name -> Just (concrete, name : names)
                _ -> Nothing
            inputs = L.foldlStrict (L.zipWith add) (L.map (\_ -> Just (False, [])) parameters) uses
         in if L.null uses || L.any (\args -> L.length args /= arity) uses
              then []
              else
                L.mapMaybe
                  ( \(name, value) -> case value of
                      Nothing -> Nothing
                      Just supplied -> Just (name, supplied)
                  )
                  (L.zip parameters inputs)
    )
    (M.toList functions)

-- Each newly certified formal has a concrete supplier. A self-forwarding
-- call preserves it. Unseeded or mutually dependent unknowns remain opaque.
certifiedConversions limit inputs known =
  if limit == 0
    then known
    else
      let next =
            L.foldlStrict
              ( \found (slot, (concrete, names)) ->
                  if (concrete || L.any (\name -> S.member compareName name known) names)
                    && L.all (\name -> eqName name slot || S.member compareName name known) names
                    then S.insert compareName slot found
                    else found
              )
              known
              inputs
       in if S.size next == S.size known then known else certifiedConversions (limit - 1) inputs next

-- Only a known positive-arity primitive can erase this seq. Preserve every
-- other binding and demand, including a converter supplied as a computation.
foldConversionText :: Set XName -> CoreExpr -> Fresh CoreExpr
foldConversionText known expression = do
  value <- children (foldConversionText known) expression
  let isConverter item = case item of
        CVar name -> S.member compareName name known
        _ -> textConverter item
  freshPure
    ( case value of
        CLet bound _ rhs body ->
          case matchSeq body of
            Just (CVar forced, CVar returned) ->
              if eqName bound forced && eqName bound returned && isConverter rhs
                then CPrim PTextFromChars
                else value
            _ -> value
        CApp fn (CApp (CPrim PTextToChars) literal@(CString _)) ->
          if isConverter fn then literal else value
        CApp (CPrim PStringLength) (CString text) -> CInt (stringLength text)
        CApp (CApp (CPrim PAddInt) (CInt left)) (CInt right) -> CInt (left + right)
        _ -> value
    )

foldStaticConversions :: CoreExpr -> Fresh CoreExpr
foldStaticConversions expression =
  if remainingSize 16384 expression < 0
    then freshPure expression
    else
      let definitions = privateFunctions expression []
          binders = regionBinders expression []
          bound = S.fromList compareName binders
          -- The checked optimizer normally gives binders unique identities. Keep
          -- ambiguous hand-built terms on the ordinary path as well.
          scoped =
            S.size bound
              == L.length binders
              && S.null (S.intersection compareName bound (free expression))
       in if L.not (L.null (L.drop 16 definitions)) || L.not scoped
            then freshPure expression
            else
              let functions = M.fromList compareName definitions
                  inputs = conversionInputs functions (privateCalls functions M.empty expression)
                  certified = certifiedConversions 12 inputs S.empty
               in if S.null certified
                    then freshPure expression
                    else do
                      folded <- foldConversionText certified expression
                      contractConversionFormals functions certified folded

-- Certified private functions can omit a converter from both binders and
-- saturated calls. Keep all-static functions as functions to preserve WHNF.
contractConversionFormals :: Map XName [XName] -> Set XName -> CoreExpr -> Fresh CoreExpr
contractConversionFormals functions certified expression =
  let known name = S.member compareName name certified
      select parameters = if L.all known parameters then [] else L.filter known parameters
      removed = S.fromList compareName (L.concatMap select (M.elems functions))
      drops name = S.member compareName name removed
      plan parameters =
        if L.any drops parameters
          then Just (L.map (\name -> if drops name then Just PTextFromChars else Nothing) parameters)
          else Nothing
      plans = M.mapMaybe plan functions
      visit term = case term of
        CVar name -> freshPure (if drops name then CPrim PTextFromChars else term)
        CLam name rep body ->
          if drops name
            then visit body
            else do
              body' <- visit body
              freshPure (CLam name rep body')
        CApp _ _ -> case applications term of
          (head, arguments) ->
            let retained = case head of
                  CVar target -> case M.lookup compareName target plans of
                    Just slots -> dynamicArguments slots arguments
                    Nothing -> arguments
                  _ -> arguments
             in do
                  callee <- visit head
                  operands <- traverseFresh visit retained
                  freshPure (IR.mkApp callee operands)
        _ -> children visit term
   in if S.null removed then freshPure expression else visit expression

staticPrimitive :: CoreExpr -> Maybe Primitive
staticPrimitive expression = case expression of
  CPrim primitive -> if P.primitiveArity primitive > 0 then Just primitive else Nothing
  _ -> Nothing

dynamicArguments :: [Maybe Primitive] -> [CoreExpr] -> [CoreExpr]
dynamicArguments slots arguments =
  L.mapMaybe
    ( \(expected, argument) -> case expected of
        Nothing -> Just argument
        Just _ -> Nothing
    )
    (L.zip slots arguments)

uniformStaticRecursion :: XName -> [(XName, Maybe Primitive)] -> CoreExpr -> Bool
uniformStaticRecursion worker slots =
  let forwarding ((formal, expected), argument) = case expected of
        Nothing -> True
        Just primitive -> case argument of
          CVar name -> eqName formal name
          CPrim p -> P.primitiveCode p == P.primitiveCode primitive
          _ -> False
      visit term = case applications term of
        (CVar name, args) ->
          if eqName name worker
            then L.length slots == L.length args && L.all forwarding (L.zip slots args) && L.all visit args
            else L.all visit args
        (head, args) -> L.all visit (subterms head) && L.all visit args
   in visit

contractStaticRecursion :: XName -> [Maybe Primitive] -> CoreExpr -> Fresh CoreExpr
contractStaticRecursion worker slots expression = case applications expression of
  (CVar target, args) ->
    if eqName target worker
      then do
        kept <- traverseFresh (contractStaticRecursion worker slots) (dynamicArguments slots args)
        freshPure (IR.mkApp (CVar worker) kept)
      else children (contractStaticRecursion worker slots) expression
  _ -> children (contractStaticRecursion worker slots) expression

-- Recognize finite nonrecursive iterators by binding identity. A summary is
-- the number of applications of the first parameter to the second; it does
-- not depend on source names, types' printed spelling or a benchmark size.
-- Counts are bounded before addition. Recursive groups and unknown callbacks
-- keep the ordinary optimizer path.
addIterationCounts a b =
  if a <= 2147483647 - b then Just (a + b) else Nothing

iterationBodyInt :: IntMap Int -> XName -> XName -> CoreExpr -> Maybe Int
iterationBodyInt summaries step argument expression = case expression of
  CVar name -> if eqName name argument then Just 0 else Nothing
  CApp (CVar name) value ->
    if eqName name step
      then case iterationBodyInt summaries step argument value of
        Just count -> addIterationCounts 1 count
        Nothing -> Nothing
      else Nothing
  CApp (CApp (CVar name) (CVar callback)) value ->
    if eqName callback step
      then case IM.lookup (nameId name) summaries of
        Just count -> case iterationBodyInt summaries step argument value of
          Just rest -> addIterationCounts count rest
          Nothing -> Nothing
        Nothing -> Nothing
      else Nothing
  _ -> Nothing

iterationBody summaries step argument expression =
  iterationBodyInt (nameMapToIntMap summaries) step argument expression

iterationSummaryInt :: IntMap Int -> CoreExpr -> Maybe Int
iterationSummaryInt summaries expression = case expression of
  CLam step _ (CLam argument _ body) ->
    if eqName step argument
      then Nothing
      else
        iterationBodyInt (IM.delete (nameId step) (IM.delete (nameId argument) summaries)) step argument body
  CVar name -> IM.lookup (nameId name) summaries
  _ -> Nothing

iterationSummary summaries expression = iterationSummaryInt (nameMapToIntMap summaries) expression

data IterationStep = IntegerTranslation Int | BooleanNegation

iterationStep :: CoreExpr -> Maybe IterationStep
iterationStep expression = case expression of
  CLam parameter _ body -> case applications body of
    (CPrim PAddInt, [CVar name, CInt amount]) ->
      if eqName name parameter then Just (IntegerTranslation amount) else Nothing
    (CPrim PAddInt, [CInt amount, CVar name]) ->
      if eqName name parameter then Just (IntegerTranslation amount) else Nothing
    (CPrim PSubInt, [CVar name, CInt amount]) ->
      if eqName name parameter then Just (IntegerTranslation (0 - amount)) else Nothing
    (CPrim PIfThenElse, [CVar name, CBool False, CBool True]) ->
      if eqName name parameter then Just BooleanNegation else Nothing
    _ -> Nothing
  _ -> Nothing

reduceIterationInt :: IntMap Int -> CoreExpr -> CoreExpr
reduceIterationInt summaries expression = case applications expression of
  (CVar name, [callback, argument]) -> case IM.lookup (nameId name) summaries of
    Nothing -> expression
    Just count ->
      if count == 0
        then argument
        else case iterationStep callback of
          Just (IntegerTranslation amount) ->
            -- Language Int operations wrap at 64 bits; translation composition
            -- therefore uses the same multiplication/addition ring. No Double
            -- reassociation, quotient, effect or general callback is admitted.
            CApp (CApp (CPrim PAddInt) argument) (CInt (count * amount))
          Just BooleanNegation ->
            if count % 2 == 0
              then argument
              else CApp (CApp (CApp (CPrim PIfThenElse) argument) (CBool False)) (CBool True)
          Nothing -> expression
  _ -> expression

reduceIteration summaries expression = reduceIterationInt (nameMapToIntMap summaries) expression

simplifyIterationsInt :: IntMap Int -> CoreExpr -> CoreExpr
simplifyIterationsInt summaries expression = case expression of
  CLam name rep body ->
    CLam name rep (simplifyIterationsInt (IM.delete (nameId name) summaries) body)
  CApp function argument ->
    reduceIterationInt
      summaries
      (CApp (simplifyIterationsInt summaries function) (simplifyIterationsInt summaries argument))
  CLet name rep value body ->
    let normalized = simplifyIterationsInt summaries value
        following = case iterationSummaryInt summaries normalized of
          Just count -> IM.insert (nameId name) count summaries
          Nothing -> IM.delete (nameId name) summaries
     in CLet name rep normalized (simplifyIterationsInt following body)
  CLetRec bindings body ->
    let scope = L.foldlStrict (\current (name, _, _) -> IM.delete (nameId name) current) summaries bindings
     in CLetRec
          (L.map (\(name, rep, value) -> (name, rep, simplifyIterationsInt scope value)) bindings)
          (simplifyIterationsInt scope body)
  CJoin kind j ps rhs body ->
    CJoin
      kind
      j
      ps
      (simplifyIterationsInt (dropCallNames (L.map L.snd ps) summaries) rhs)
      (simplifyIterationsInt (IM.delete (nameId j) summaries) body)
  CJoinRec kind defs body ->
    let scope = dropCallNames (L.map (\(j, _, _) -> j) defs) summaries
     in CJoinRec
          kind
          (L.map (\(j, ps, rhs) -> (j, ps, simplifyIterationsInt (dropCallNames (L.map L.snd ps) scope) rhs)) defs)
          (simplifyIterationsInt scope body)
  CJump j args -> CJump j (L.map (simplifyIterationsInt summaries) args)
  CCase subject mb rep alternatives ->
    let altBase = case mb of Nothing -> summaries; Just n -> IM.delete (nameId n) summaries
     in CCase
          (simplifyIterationsInt summaries subject)
          mb
          rep
          ( L.map
              ( \(CoreAlt pattern body) ->
                  CoreAlt
                    pattern
                    ( simplifyIterationsInt
                        ( L.foldlStrict
                            (\current name -> IM.delete (nameId name) current)
                            altBase
                            (X.patternNames pattern)
                        )
                        body
                    )
              )
              alternatives
          )
  _ -> expression

simplifyIterations summaries expression = simplifyIterationsInt (nameMapToIntMap summaries) expression

-- Normalize one complete first-order integer expression before the checked
-- optimizer copies its declaration spine. A summary retains its one demanded
-- binder even when its coefficient wraps to zero. A unary field can pass
-- through only a matching constructor and selector proven in this scope.
affineFieldInt :: IntMap UnaryConstructorUse -> CoreExpr -> Maybe (XName, Int, Int)
affineFieldInt facts expression =
  let child = affineFieldInt facts
      offset n arg = fmap (\(name, factor, c) -> (name, factor, c + n)) (child arg)
      times n arg = fmap (\(name, factor, c) -> (name, factor * n, c * n)) (child arg)
   in case expression of
        CVar name -> Just (name, 1, 0)
        CApp (CVar select) (CApp (CVar build) arg) -> case IM.lookup (nameId select) facts of
          Just (SelectsField wanted) -> case IM.lookup (nameId build) facts of
            Just (BuildsField actual) -> if eqString wanted actual then child arg else Nothing
            _ -> Nothing
          _ -> Nothing
        CApp (CApp (CPrim PAddInt) left) right -> case (left, right) of
          (CInt n, arg) -> offset n arg
          (arg, CInt n) -> offset n arg
          _ -> case child left of
            Just (name, a, c) -> case child right of
              Just (other, b, d) -> if eqName name other then Just (name, a + b, c + d) else Nothing
              Nothing -> Nothing
            Nothing -> Nothing
        CApp (CApp (CPrim PMulInt) left) right -> case (left, right) of
          (CInt n, arg) -> times n arg
          (arg, CInt n) -> times n arg
          _ -> Nothing
        _ -> Nothing

affineField facts expression = affineFieldInt (nameMapToIntMap facts) expression

-- Shared checked declarations can contain erased identity coercions and
-- local aliases. Resolve only aliases of the sole argument. Each alias RHS
-- sees its outer scope, and a matching field return sees the pattern scope.
skipIdentity :: CoreExpr -> CoreExpr
skipIdentity expression = case expression of
  CApp (CLam x _ (CVar y)) a -> if eqName x y then skipIdentity a else expression
  _ -> expression

argumentAlias :: Set XName -> CoreExpr -> Bool
argumentAlias names term = case skipIdentity term of
  CVar n -> S.member compareName n names
  _ -> False

scopedUnaryUse :: CoreExpr -> Maybe UnaryConstructorUse
scopedUnaryUse expression = case skipIdentity expression of
  CLam parameter _ value ->
    let body names term = case skipIdentity term of
          CLet n _ rhs rest -> if argumentAlias names rhs then body (S.insert compareName n names) rest else Nothing
          CApp (CCon constructor) arg ->
            if argumentAlias names arg then Just (BuildsField constructor) else Nothing
          CCase subject _ _ [CoreAlt (XConstructorPattern constructor [Just field]) result] ->
            if argumentAlias names subject
              then case skipIdentity result of
                CVar n -> if eqName n field then Just (SelectsField constructor) else Nothing
                _ -> Nothing
              else Nothing
          _ -> Nothing
     in body (S.singleton parameter) value
  _ -> Nothing

-- A saturated call to a lambda that returns its parameter does not
-- evaluate the remaining arguments. Keep excess applications in order.
scopedProjection :: CoreExpr -> Maybe UnaryConstructorUse
scopedProjection expression = case lambdas expression of
  (first : rest, CVar selected) ->
    let parameters = first : rest
        arity = L.length parameters
        position i remaining = case remaining of
          [] -> Nothing
          name : tail ->
            if eqName name selected
              then Just (ProjectsArgument arity i)
              else position (i - 1) tail
     in position (arity - 1) (L.reverse parameters)
  _ -> Nothing

projectApplicationInt :: IntMap UnaryConstructorUse -> CoreExpr -> Maybe CoreExpr
projectApplicationInt facts original = case applications original of
  (CVar name, arguments) -> case IM.lookup (nameId name) facts of
    Just (ProjectsArgument arity index) -> case L.splitAt arity arguments of
      (prefix, rest) ->
        if L.length prefix == arity
          then case L.drop index prefix of
            argument : _ -> Just (IR.mkApp argument rest)
            _ -> Nothing
          else Nothing
    _ -> Nothing
  _ -> Nothing

projectApplication facts original = projectApplicationInt (nameMapToIntMap facts) original

data ScopedInput a
  = OtherInput
  | LambdaInput XName RuntimeRep a
  | LetInput XName RuntimeRep a a
  | RecursiveInput XName RuntimeRep a a
  | ApplicationInput a a

erasedScope :: CoreExpr -> ScopedInput CoreExpr
erasedScope term = case term of
  CLam name rep body -> LambdaInput name rep body
  CLet name rep value body -> LetInput name rep value body
  CLetRec [(name, rep, rhs)] body -> RecursiveInput name rep rhs body
  CApp fn arg -> ApplicationInput fn arg
  _ -> OtherInput

typedScope :: XTerm -> ScopedInput XTerm
typedScope term = case skipTypeWrappers term of
  XAbs name _ body -> LambdaInput name RepPtr body
  XInstantiationSpine head rows -> typedScope (X.expandInstantiationSpine head rows)
  XLet name value body -> LetInput name RepPtr value body
  XLetRec [(name, _, rhs)] body -> RecursiveInput name RepPtr rhs body
  XApp fn arg -> ApplicationInput fn arg
  _ -> OtherInput

foldScopedFieldsInt = foldScopedUsingInt erasedScope L.id foldKnownConstructor

eraseScopedFieldsInt = foldScopedUsingInt typedScope X.erase foldTypedConstructor

foldScopedFields facts expression = foldScopedFieldsInt (nameMapToIntMap facts) expression

eraseScopedFields facts expression = eraseScopedFieldsInt (nameMapToIntMap facts) expression

foldScopedUsing inspect erase foldArgument facts expression =
  foldScopedUsingInt inspect erase foldArgument (nameMapToIntMap facts) expression

-- Follow declaration scopes on the input representation. A successful
-- constructor fold only erases fields that survive in the resulting term.
foldScopedUsingInt inspect erase foldArgument =
  let visit facts expression =
        let original = erase expression
         in case inspect expression of
              LetInput name rep value body ->
                let normalized = visit facts value
                    role = case scopedProjection normalized of
                      Just projection -> Just projection
                      Nothing -> scopedUnaryUse (erase value)
                    following = case role of
                      Just found -> IM.insert (nameId name) found facts
                      Nothing -> IM.delete (nameId name) facts
                 in CLet name rep normalized (visit following body)
              RecursiveInput name rep value body ->
                let rhs = erase value
                 in case constructorFold name rhs of
                      Just rules ->
                        CLetRec
                          [(name, rep, rhs)]
                          (visit (IM.insert (nameId name) (FoldsConstructors rules) facts) body)
                      Nothing -> original
              LambdaInput name rep body -> CLam name rep (visit (IM.delete (nameId name) facts) body)
              ApplicationInput _ arg ->
                let affine = case affineFieldInt facts original of
                      Just (name, factor, offset) -> affineIntTerm name factor offset
                      Nothing -> original
                    ordinary = case original of
                      CApp (CVar name) _ -> case IM.lookup (nameId name) facts of
                        Just (FoldsConstructors rules) -> L.fromMaybe original (foldArgument rules arg)
                        _ -> affine
                      _ -> affine
                 in if IM.null facts then original else L.fromMaybe ordinary (projectApplicationInt facts original)
              OtherInput -> original
   in visit

-- This extra algebraic pass is for finite checked programs. Its rewrites
-- introduce no binders and preserve evaluation of the single input value.
optimizeChecked :: CoreExpr -> CoreExpr
optimizeChecked expression = optimizeAfterFields (foldScopedFieldsInt IM.empty expression)

-- Inline a single-use top-level library factory wrapper
-- `(let f = (\imp_0 ... -> spine) in ((), f))` into `((), \imp_0 ... -> spine)`
-- before optimization so Round 0 does not deep-clone the entire crate spine via
-- `copyIntBlocked` and invalidate Round 1's StableRhs cache and tracked origins.
unwrapSingleUseFactory :: CoreExpr -> CoreExpr
unwrapSingleUseFactory term = case term of
  CLet f RepPtr rhs@(CLam _ _ _) (CApp (CApp (CCon "(,)") (CCon "()")) (CVar used)) ->
    if eqName f used && longDeclarationFunction rhs
      then CApp (CApp (CCon "(,)") (CCon "()")) rhs
      else term
  _ -> term

-- Identical CoreExpr output to optimizeChecked, plus a filtered newId -> origId
-- origin map restricted to trackedIds (or all binders when trackAll is True)
-- so M2 side-tables survive copyInt renumbering without retaining all crate IDs.
optimizeCheckedOriginsWith :: Bool -> IntSet -> CoreExpr -> (CoreExpr, IntMap Int)
optimizeCheckedOriginsWith trackAll tracked expression =
  if L.not trackAll && IS.null tracked
    then (optimizeChecked expression, IM.empty)
    else
      let pre =
            unwrapSingleUseFactory
              (simplifyIterationsInt IM.empty (simplifyTranslationsInt IM.empty (foldScopedFieldsInt IM.empty expression)))
          live = L.fst (liveDeclarationSpineIds pre)
          seed0 = L.advanceIdentity 1 (maxIdentity pre)
       in case copyIntTracked trackAll tracked IM.empty seed0 IM.empty live of
            (unique, seed1, origins1) ->
              case runFresh (optimizeCheckedUnique unique) seed1 of
                (clean, _) ->
                  let normalized = compactLocalCalls IS.empty clean
                   in if L.not trackAll && IM.null origins1
                        then case runFresh (copyInt IM.empty normalized) 0 of
                          (finalTerm, _) -> (finalTerm, IM.empty)
                        else
                          let tracked2 = if trackAll then IS.empty else IM.keysSet origins1
                           in case copyIntTracked trackAll tracked2 IM.empty 0 IM.empty normalized of
                                (finalTerm, _, origins2) -> (finalTerm, composeOrigins origins2 origins1)

-- Production side tables carry arities. Protect precisely their surviving
-- binders after the first copy, before the final dense renumbering.
optimizeCheckedWithProtectedOrigins :: IntSet -> CoreExpr -> (CoreExpr, IntMap Int)
optimizeCheckedWithProtectedOrigins tracked expression =
  if IS.null tracked
    then (optimizeChecked expression, IM.empty)
    else
      let pre =
            unwrapSingleUseFactory
              (simplifyIterationsInt IM.empty (simplifyTranslationsInt IM.empty (foldScopedFieldsInt IM.empty expression)))
          live = L.fst (liveDeclarationSpineIds pre)
          seed0 = L.advanceIdentity 1 (maxIdentity pre)
       in case copyIntTracked False tracked IM.empty seed0 IM.empty live of
            (unique, seed1, origins1) ->
              case runFresh (optimizeCheckedUnique unique) seed1 of
                (clean, _) ->
                  let protected = IM.keysSet origins1
                   in case copyIntTracked False protected IM.empty 0 IM.empty (compactLocalCalls protected clean) of
                        (finalTerm, _, origins2) -> (finalTerm, composeOrigins origins2 origins1)

optimizeCheckedWithTrackedOrigins :: IntSet -> CoreExpr -> (CoreExpr, IntMap Int)
optimizeCheckedWithTrackedOrigins tracked = optimizeCheckedOriginsWith False tracked

optimizeCheckedWithOrigins :: CoreExpr -> (CoreExpr, IntMap Int)
optimizeCheckedWithOrigins = optimizeCheckedOriginsWith True IS.empty

optimizeCheckedTerm :: XTerm -> CoreExpr
optimizeCheckedTerm term = optimizeAfterFields (eraseScopedFieldsInt IM.empty term)

optimizeAfterFields :: CoreExpr -> CoreExpr
optimizeAfterFields expression =
  optimizeOwnedWith
    ( \term -> do
        unique <- copyInt IM.empty (L.fst (liveDeclarationSpineIds term))
        clean <- optimizeCheckedUnique unique
        freshPure (compactLocalCalls IS.empty clean)
    )
    (unwrapSingleUseFactory (simplifyIterationsInt IM.empty (simplifyTranslationsInt IM.empty expression)))

-- A translation evaluates its one Int input once and adds a constant in
-- the language's wrapping Int64 ring. Retain every unknown/effectful body.
-- Summaries follow resolved binder identities and never cross shadowing.
translationBodyInt :: IntMap Int -> XName -> CoreExpr -> Maybe Int
translationBodyInt summaries parameter expression = case expression of
  CVar name -> if eqName name parameter then Just 0 else Nothing
  CApp (CVar name) value -> case IM.lookup (nameId name) summaries of
    Just amount -> fmap (\rest -> amount + rest) (translationBodyInt summaries parameter value)
    Nothing -> Nothing
  CApp (CApp (CPrim PAddInt) value) (CInt amount) ->
    fmap (\rest -> rest + amount) (translationBodyInt summaries parameter value)
  CApp (CApp (CPrim PAddInt) (CInt amount)) value ->
    fmap (\rest -> amount + rest) (translationBodyInt summaries parameter value)
  CApp (CApp (CPrim PSubInt) value) (CInt amount) ->
    fmap (\rest -> rest - amount) (translationBodyInt summaries parameter value)
  _ -> Nothing

translationBody summaries parameter expression =
  translationBodyInt (nameMapToIntMap summaries) parameter expression

translationSummaryInt :: IntMap Int -> CoreExpr -> Maybe Int
translationSummaryInt summaries expression = case expression of
  CLam parameter _ body ->
    translationBodyInt (IM.delete (nameId parameter) summaries) parameter body
  CVar name -> IM.lookup (nameId name) summaries
  _ -> Nothing

translationSummary summaries expression = translationSummaryInt (nameMapToIntMap summaries) expression

translated :: Int -> CoreExpr -> CoreExpr
translated amount argument =
  if amount == 0
    then argument
    else CApp (CApp (CPrim PAddInt) argument) (CInt amount)

simplifyTranslationsInt :: IntMap Int -> CoreExpr -> CoreExpr
simplifyTranslationsInt summaries expression = case expression of
  CLam name rep body ->
    let scope = IM.delete (nameId name) summaries
     in CLam
          name
          rep
          ( case translationBodyInt scope name body of
              Just amount -> translated amount (CVar name)
              Nothing -> simplifyTranslationsInt scope body
          )
  CApp function argument ->
    let value = simplifyTranslationsInt summaries argument
        normalized = simplifyTranslationsInt summaries function
     in case normalized of
          CVar name -> case IM.lookup (nameId name) summaries of
            Just amount -> translated amount value
            Nothing -> CApp normalized value
          _ -> CApp normalized value
  CLet name rep value body ->
    let normalized = simplifyTranslationsInt summaries value
        following = case translationSummaryInt summaries normalized of
          Just amount -> IM.insert (nameId name) amount summaries
          Nothing -> IM.delete (nameId name) summaries
     in CLet name rep normalized (simplifyTranslationsInt following body)
  CLetRec bindings body ->
    let scope = L.foldlStrict (\current (name, _, _) -> IM.delete (nameId name) current) summaries bindings
     in CLetRec
          (L.map (\(name, rep, value) -> (name, rep, simplifyTranslationsInt scope value)) bindings)
          (simplifyTranslationsInt scope body)
  CJoin kind j ps rhs body ->
    CJoin
      kind
      j
      ps
      (simplifyTranslationsInt (dropCallNames (L.map L.snd ps) summaries) rhs)
      (simplifyTranslationsInt (IM.delete (nameId j) summaries) body)
  CJoinRec kind defs body ->
    let scope = dropCallNames (L.map (\(j, _, _) -> j) defs) summaries
     in CJoinRec
          kind
          (L.map (\(j, ps, rhs) -> (j, ps, simplifyTranslationsInt (dropCallNames (L.map L.snd ps) scope) rhs)) defs)
          (simplifyTranslationsInt scope body)
  CJump j args -> CJump j (L.map (simplifyTranslationsInt summaries) args)
  CCase subject mb rep alternatives ->
    let altBase = case mb of Nothing -> summaries; Just n -> IM.delete (nameId n) summaries
     in CCase
          (simplifyTranslationsInt summaries subject)
          mb
          rep
          ( L.map
              ( \(CoreAlt pattern body) ->
                  CoreAlt
                    pattern
                    ( simplifyTranslationsInt
                        ( L.foldlStrict
                            (\current name -> IM.delete (nameId name) current)
                            altBase
                            (X.patternNames pattern)
                        )
                        body
                    )
              )
              alternatives
          )
  _ -> expression

simplifyTranslations summaries expression = simplifyTranslationsInt (nameMapToIntMap summaries) expression

optimizeOwned :: CoreExpr -> CoreExpr
optimizeOwned = optimizeOwnedWith optimizeOwnedWork

optimizeOwnedWith work expression =
  case runFresh (work expression) (L.advanceIdentity 1 (maxIdentity expression)) of
    (normalized, _) ->
      case runFresh (copyInt IM.empty normalized) 0 of
        (result, _) -> result

optimizeWork :: CoreExpr -> Fresh CoreExpr
optimizeWork expression =
  do
    unique <- copyInt IM.empty expression
    clean <- identities unique
    recursive <- fixedPoints clean
    let arities = constructorArities recursive
    lifted <- liftConstructorFields arities recursive
    simple <- iterations arities 16 lifted
    specialized <- specializeHigherOrder simple
    iterations arities 16 specialized

optimize :: CoreExpr -> CoreExpr
optimize expression =
  case runFresh (optimizeWork expression) (L.advanceIdentity 1 (maxIdentity expression)) of
    (normalized, _) ->
      case runFresh (copyInt IM.empty normalized) 0 of
        (result, _) -> result
