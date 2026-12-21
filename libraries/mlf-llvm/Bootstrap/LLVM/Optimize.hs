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
      collect known term = case term of
        CLet name rep rhs body ->
          let next = record known (name, rep, rhs)
           in seq next (collect next body)
        CLetRec defs body ->
          let next = L.foldlStrict record known defs
           in seq next (collect next body)
        _ -> known
   in collect IM.empty expression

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

collectArities :: Map String (Maybe Int) -> CoreExpr -> Map String (Maybe Int)
collectArities known expression =
  let after =
        case expression of
          CCase _ _ _ branches -> L.foldlStrict alternativeArity known branches
          _ -> known
   in L.foldlStrict collectArities after (subterms expression)

constructorArities :: CoreExpr -> Map String (Maybe Int)
constructorArities expression = collectArities M.empty expression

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
liftField :: CoreExpr -> Fresh ([(XName, CoreExpr)], CoreExpr)
liftField field =
  if atom field
    then freshPure ([], field)
    else do
      name <- freshName
      freshPure ([(name, field)], CVar name)

liftConstructorValue ::
  Map String (Maybe Int) ->
  CoreExpr ->
  Fresh ([(XName, CoreExpr)], CoreExpr)
liftConstructorValue = liftConstructorValueFor False

liftConstructorValueFor ::
  Bool ->
  Map String (Maybe Int) ->
  CoreExpr ->
  Fresh ([(XName, CoreExpr)], CoreExpr)
liftConstructorValueFor checked arities value =
  case constructorValue arities value of
    Just (c, args) ->
      if checked && closedNestedFields arities args
        then freshPure ([], value)
        else do
          fields <- traverseFresh liftField args
          freshPure
            (L.concatMap L.fst fields, IR.mkApp (CCon c) (L.map L.snd fields))
    Nothing -> freshPure ([], value)

liftConstructorBindingFor ::
  Bool ->
  Map String (Maybe Int) ->
  (XName, RuntimeRep, CoreExpr) ->
  Fresh ((XName, RuntimeRep, CoreExpr), [(XName, RuntimeRep, CoreExpr)])
liftConstructorBindingFor checked arities (name, rep, rhs) =
  do
    lifted <- liftConstructorValueFor checked arities rhs
    case lifted of
      (fields, value) ->
        freshPure ((name, rep, value), L.map (\(n, f) -> (n, RepPtr, f)) fields)

liftConstructorFields :: Map String (Maybe Int) -> CoreExpr -> Fresh CoreExpr
liftConstructorFields = liftConstructorFieldsFor False

-- A closed, nested constructor tree already has one lazy binding. Lifting
-- its children makes the parent a constructor with atomic fields, which
-- the ordinary inliner can then duplicate at each use.
closedNestedFields :: Map String (Maybe Int) -> [CoreExpr] -> Bool
closedNestedFields _ fields =
  let closed term = case term of
        CInt _ -> True
        CDouble _ -> True
        CBool _ -> True
        CString _ -> True
        CCon _ -> True
        _ -> case applications term of
          (CCon _, children) -> L.all closed children
          _ -> False
      applied field = case field of CApp _ _ -> True; _ -> False
   in L.any applied fields && L.all closed fields

liftConstructorFieldsFor :: Bool -> Map String (Maybe Int) -> CoreExpr -> Fresh CoreExpr
liftConstructorFieldsFor checked arities expression =
  do
    normalized <- children (liftConstructorFieldsFor checked arities) expression
    case normalized of
      CLet name rep rhs body ->
        do
          lifted <- liftConstructorValueFor checked arities rhs
          case lifted of
            (fields, value) ->
              freshPure
                ( L.foldr
                    (\(n, a) rest -> CLet n RepPtr a rest)
                    (CLet name rep value body)
                    fields
                )
      CLetRec ds body ->
        do
          lifted <- traverseFresh (liftConstructorBindingFor checked arities) ds
          freshPure (CLetRec (L.append (L.map L.fst lifted) (L.concatMap L.snd lifted)) body)
      _ -> freshPure normalized

data ConstructorFact
  = SmallConstructor String [CoreExpr]
  | CallableFields String [Maybe CoreExpr]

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
collectConstructorFactsInt allowCallableFields arities known expression =
  let go current term =
        seq
          current
          ( case term of
              CLam _ _ body -> go current body
              CApp fn arg ->
                let afterFn = go current fn
                 in seq afterFn (go afterFn arg)
              CLet name _ rhs body ->
                let after = constructorFactInt allowCallableFields arities current (name, rhs)
                    afterRhs = seq after (go after rhs)
                 in seq afterRhs (go afterRhs body)
              CLetRec ds body ->
                let after = L.foldlStrict (\acc (name, _, rhs) -> constructorFactInt allowCallableFields arities acc (name, rhs)) current ds
                    afterDefs = seq after (L.foldlStrict (\acc (_, _, rhs) -> go acc rhs) after ds)
                 in seq afterDefs (go afterDefs body)
              CJoin _ _ _ rhs body ->
                let afterRhs = go current rhs
                 in seq afterRhs (go afterRhs body)
              CJoinRec _ ds body ->
                let afterDefs = L.foldlStrict (\acc (_, _, rhs) -> go acc rhs) current ds
                 in seq afterDefs (go afterDefs body)
              CJump _ args -> L.foldlStrict go current args
              CCase subject _ _ branches ->
                let afterSubject = go current subject
                 in seq
                      afterSubject
                      (L.foldlStrict (\acc (CoreAlt _ body) -> go acc body) afterSubject branches)
              _ -> current
          )
   in go known expression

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

-- Unless a descendant was projected there is no new term or name supply
-- to return. Most subtrees do not contain any eligible case at all.
data Projection a = NoProjection | Projected a Int

projectPair ::
  forall a b c.
  (a -> b -> c) -> a -> Projection a -> b -> (b -> Int -> Projection b) -> Int -> Projection c
projectPair combine left changed right visit seed = case changed of
  NoProjection -> case visit right seed of
    NoProjection -> NoProjection
    Projected value end -> Projected (combine left value) end
  Projected value next -> case visit right next of
    NoProjection -> Projected (combine value right) next
    Projected other end -> Projected (combine value other) end

projectList :: forall a. (a -> Int -> Projection a) -> [a] -> Int -> Projection [a]
projectList visit values seed = case values of
  [] -> NoProjection
  a : rest -> projectPair (:) a (visit a seed) rest (projectList visit) seed

-- Both ordinary recursive bindings and join definitions carry the
-- expression in the third slot.
projectBinding ::
  forall a b.
  IntMap ConstructorFact -> (a, b, CoreExpr) -> Int -> Projection (a, b, CoreExpr)
projectBinding facts (name, info, value) seed = case projectChanges facts value seed of
  NoProjection -> NoProjection
  Projected result end -> Projected (name, info, result) end

projectAlternative :: IntMap ConstructorFact -> CoreAlt -> Int -> Projection CoreAlt
projectAlternative facts (CoreAlt pat body) seed = case projectChanges facts body seed of
  NoProjection -> NoProjection
  Projected result end -> Projected (CoreAlt pat result) end

-- Project after visiting the whole case. Rewriting the subject can expose
-- a constructor variable, and even discarded arms can consume fresh names.
projectCase :: IntMap ConstructorFact -> CoreExpr -> Projection CoreExpr -> Int -> Projection CoreExpr
projectCase facts term changed seed =
  let copied value = case copyIntAt IM.empty value seed of
        (result, end) -> Projected result end
   in case term of
        CCase (CVar name) mb _ branches -> case IR.isSeqCore term of
          Just _ -> changed
          Nothing -> case IM.lookup (nameId name) facts of
            Just (CallableFields c slots) -> case mb of
              Nothing -> case selectedField c slots branches of
                Just (Just field) -> copied field
                _ -> changed
              Just _ -> changed
            Just (SmallConstructor c args) -> case selectConstructorWithMb mb c args branches of
              Just selected -> copied selected
              Nothing -> changed
            Nothing -> changed
        _ -> changed

projectChanges :: IntMap ConstructorFact -> CoreExpr -> Int -> Projection CoreExpr
projectChanges facts term seed = case term of
  CLam n rep b -> case projectChanges facts b seed of
    NoProjection -> NoProjection
    Projected value end -> Projected (CLam n rep value) end
  CApp f a -> projectPair CApp f (projectChanges facts f seed) a (projectChanges facts) seed
  CLet n rep a b -> projectPair (CLet n rep) a (projectChanges facts a seed) b (projectChanges facts) seed
  CLetRec ds b -> projectPair CLetRec ds (projectList (projectBinding facts) ds seed) b (projectChanges facts) seed
  CJoin kind j ps rhs b -> projectPair (CJoin kind j ps) rhs (projectChanges facts rhs seed) b (projectChanges facts) seed
  CJoinRec kind ds b -> projectPair (CJoinRec kind) ds (projectList (projectBinding facts) ds seed) b (projectChanges facts) seed
  CJump j args -> case projectList (projectChanges facts) args seed of
    NoProjection -> NoProjection
    Projected values end -> Projected (CJump j values) end
  CCase a mb rep branches ->
    let build subject alts = CCase subject mb rep alts
     in case projectPair build a (projectChanges facts a seed) branches (projectList (projectAlternative facts)) seed of
          NoProjection -> projectCase facts term NoProjection seed
          changed@(Projected result end) -> projectCase facts result changed end
  _ -> NoProjection

projectConstructorsInt :: IntMap ConstructorFact -> CoreExpr -> Fresh CoreExpr
projectConstructorsInt facts expression =
  Fresh (\seed -> case projectChanges facts expression seed of
    NoProjection -> (expression, seed)
    Projected result end -> (result, end))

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
data UseTree
  = UseTree CoreExpr (Map XName Int) UseChildren
  | IndexedUses CoreExpr (IntMap UseCount) UseChildren

data UseCount = UseCount XName Int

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

useCounts :: UseTree -> Map XName Int
useCounts (UseTree _ counts _) = counts
useCounts (IndexedUses _ counts _) =
  M.fromDistinctAscList
    (L.map (\(_, UseCount name count) -> (name, count)) (IM.toList counts))

countIndex :: UseTree -> IntMap UseCount
countIndex (IndexedUses _ counts _) = counts
countIndex (UseTree _ counts _) =
  IM.fromList
    (L.map (\(name, count) -> (nameId name, UseCount name count)) (M.toList counts))

useCount :: XName -> UseTree -> Int
useCount name tree = case tree of
  UseTree _ counts _ -> M.findWithDefault compareName 0 name counts
  IndexedUses _ counts _ -> case IM.lookup (nameId name) counts of
    Nothing -> 0
    Just (UseCount _ count) -> count

usesName :: XName -> UseTree -> Bool
usesName name tree = case tree of
  UseTree _ counts _ -> M.member compareName name counts
  IndexedUses _ counts _ -> IM.member (nameId name) counts

useChildren :: UseTree -> UseChildren
useChildren (UseTree _ _ children) = children
useChildren (IndexedUses _ _ children) = children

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
              -- Both trees are nonempty. An empty result denotes that
              -- the second tree already contains every requested use.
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
                      (UseCount n x, UseCount m y) ->
                        if y == 2 && x >= 0 && x <= 2 && sameOwnedName n m
                          then IntMapNil
                          else IM.tip k (merge v old)
                    else IM.link k tip j tree
                IntMapBin _ p l r ->
                  if Radix.left k p
                    then if Radix.unsignedLess k (Radix.smallest p)
                      then IM.link k tip p tree
                      else leftChanged p (add tip k v l) r
                    else if Radix.unsignedLess (Radix.greatest p) k
                      then IM.link k tip p tree
                      else rightChanged p l (add tip k v r)
              combine a b = case a of
                IntMapNil -> IntMapNil
                IntMapTip k v -> add a k v b
                IntMapBin _ p l r -> case b of
                  IntMapNil -> a
                  IntMapTip k v -> IM.insertWithTree (\x y -> merge y x) k v a
                  IntMapBin _ q x y -> case Radix.relation p q of
                    IntTreeABL -> IM.node p (changed b (combine l b)) r
                    IntTreeABR -> IM.node p l (changed b (combine r b))
                    IntTreeBAL -> leftChanged q (combine a x) y
                    IntTreeBAR -> rightChanged q x (combine a y)
                    IntTreeEQL -> case combine l x of
                      IntMapNil -> rightChanged q x (combine r y)
                      next -> IM.node q next (changed y (combine r y))
                    IntTreeNOM -> IM.link p a q b
              union small@(IntMap a) large@(IntMap b) =
                if IM.size large >= 64
                  then case combine a b of
                    IntMapNil -> large
                    merged -> IM.wrap merged
                  else IM.unionWith merge small large
           in if IM.size left <= IM.size right then union left right else union right left

dropCountIndex :: [XName] -> IntMap UseCount -> IntMap UseCount
dropCountIndex names counts = L.foldlStrict (\current name -> IM.delete (nameId name) current) counts names

useAbsRep :: XName -> RuntimeRep -> UseTree -> UseTree
useAbsRep name rep body =
  IndexedUses
    (CLam name rep (useTerm body))
    (IM.delete (nameId name) (countIndex body))
    (UseAbs name rep body)

useAbs :: XName -> UseTree -> UseTree
useAbs name = useAbsRep name RepPtr

useApp :: UseTree -> UseTree -> UseTree
useApp function argument =
  IndexedUses
    (CApp (useTerm function) (useTerm argument))
    (mergeCountIndex (countIndex function) (countIndex argument))
    (UseApp function argument)

useLetRep :: XName -> RuntimeRep -> UseTree -> UseTree -> UseTree
useLetRep name rep value body =
  IndexedUses
    (CLet name rep (useTerm value) (useTerm body))
    (mergeCountIndex (countIndex value) (IM.delete (nameId name) (countIndex body)))
    (UseLet name rep value body)

useLet :: XName -> UseTree -> UseTree -> UseTree
useLet name = useLetRep name RepPtr

useRecRep :: [(XName, RuntimeRep, UseTree)] -> UseTree -> UseTree
useRecRep bindings body =
  let counts = bindingCountIndex bindings body
   in IndexedUses
        (CLetRec (L.map (\(name, rep, value) -> (name, rep, useTerm value)) bindings) (useTerm body))
        (dropCountIndex (L.map (\(name, _, _) -> name) bindings) counts)
        (UseRec bindings body)

useRec :: [(XName, UseTree)] -> UseTree -> UseTree
useRec bindings = useRecRep (L.map (\(name, value) -> (name, RepPtr, value)) bindings)

bindingCountIndex :: [(XName, RuntimeRep, UseTree)] -> UseTree -> IntMap UseCount
bindingCountIndex bindings body =
  L.foldlStrict
    (\current (_, _, value) -> mergeCountIndex current (countIndex value))
    (countIndex body)
    bindings

-- Inlining a shared lambda with two free occurrences can multiply both
-- incoming and outgoing dependencies at every layer. A linear wrapper
-- forwards at most one free occurrence per use, so it can still inline.
branchesToFreeValues :: UseTree -> Bool
branchesToFreeValues value = case useChildren value of
  UseAbs _ _ _ -> case IM.toList (countIndex value) of
    [] -> False
    [(_, UseCount _ count)] -> count > 1
    _ -> True
  _ -> False

useCaseFull :: UseTree -> Maybe XName -> RuntimeRep -> [(XPattern, UseTree)] -> UseTree
useCaseFull subject mb rep alternatives =
  let altCounts =
        L.foldlStrict
          ( \current (pattern, body) ->
              mergeCountIndex current (dropCountIndex (X.patternNames pattern) (countIndex body))
          )
          IM.empty
          alternatives
      scopedAlts =
        case mb of
          Nothing -> altCounts
          Just n -> IM.delete (nameId n) altCounts
      counts = mergeCountIndex (countIndex subject) scopedAlts
   in IndexedUses
        ( CCase
            (useTerm subject)
            mb
            rep
            (L.map (\(pattern, body) -> CoreAlt pattern (useTerm body)) alternatives)
        )
        counts
        (UseCase subject mb rep alternatives)

useCase :: UseTree -> [(XPattern, UseTree)] -> UseTree
useCase subject = useCaseFull subject Nothing RepPtr

useJoin :: JoinKind -> XName -> [(RuntimeRep, XName)] -> UseTree -> UseTree -> UseTree
useJoin kind j params rhs body =
  let rhsCounts = dropCountIndex (L.map L.snd params) (countIndex rhs)
      bodyCounts = IM.delete (nameId j) (countIndex body)
      counts = mergeCountIndex rhsCounts bodyCounts
   in IndexedUses
        (CJoin kind j params (useTerm rhs) (useTerm body))
        counts
        (UseJoin kind j params rhs body)

useJoinRec :: JoinKind -> [(XName, [(RuntimeRep, XName)], UseTree)] -> UseTree -> UseTree
useJoinRec kind defs body =
  let rawCounts =
        L.foldlStrict
          ( \current (_, params, rhs) ->
              mergeCountIndex current (dropCountIndex (L.map L.snd params) (countIndex rhs))
          )
          (countIndex body)
          defs
      counts = dropCountIndex (L.map (\(j, _, _) -> j) defs) rawCounts
   in IndexedUses
        (CJoinRec kind (L.map (\(j, ps, rhs) -> (j, ps, useTerm rhs)) defs) (useTerm body))
        counts
        (UseJoinRec kind defs body)

useJump :: XName -> [UseTree] -> UseTree
useJump j args =
  let counts =
        L.foldlStrict
          (\current arg -> mergeCountIndex current (countIndex arg))
          (IM.singleton (nameId j) (UseCount j 1))
          args
   in IndexedUses
        (CJump j (L.map useTerm args))
        counts
        (UseJump j args)

indexUses :: CoreExpr -> UseTree
indexUses term =
  case term of
    CLam name rep body -> useAbsRep name rep (indexUses body)
    CApp function argument -> useApp (indexUses function) (indexUses argument)
    CLet name rep value body -> useLetRep name rep (indexUses value) (indexUses body)
    CLetRec bindings body ->
      useRecRep
        (L.map (\(name, rep, value) -> (name, rep, indexUses value)) bindings)
        (indexUses body)
    CJoin kind j params rhs body ->
      useJoin kind j params (indexUses rhs) (indexUses body)
    CJoinRec kind defs body ->
      useJoinRec
        kind
        (L.map (\(j, ps, rhs) -> (j, ps, indexUses rhs)) defs)
        (indexUses body)
    CJump j args ->
      useJump j (L.map indexUses args)
    CCase subject mb rep alternatives ->
      useCaseFull
        (indexUses subject)
        mb
        rep
        (L.map (\(CoreAlt pattern body) -> (pattern, indexUses body)) alternatives)
    CVar name -> IndexedUses term (IM.singleton (nameId name) (UseCount name 1)) UseLeaf
    _ -> IndexedUses term IM.empty UseLeaf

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

substituteUsed :: XName -> CoreExpr -> UseTree -> Fresh UseTree
substituteUsed name value tree =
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
            b <- substituteUsed name value body
            freshPure (useAbsRep bound rep b)
      UseApp function argument ->
        do
          a <- substituteUsed name value function
          b <- substituteUsed name value argument
          freshPure (useApp a b)
      UseLet bound rep rhs body ->
        do
          r <- substituteUsed name value rhs
          b <- if eqName name bound then freshPure body else substituteUsed name value body
          freshPure (useLetRep bound rep r b)
      UseRec bindings body ->
        if L.any (\(n, _, _) -> eqName name n) bindings
          then freshPure tree
          else do
            values <-
              traverseFresh
                ( \(n, rep, rhs) ->
                    do
                      r <- substituteUsed name value rhs
                      freshPure (n, rep, r)
                )
                bindings
            b <- substituteUsed name value body
            freshPure (useRecRep values b)
      UseCase subject mb rep alternatives ->
        do
          s <- substituteUsed name value subject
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
                          b <- substituteUsed name value body
                          freshPure (pat, b)
                  )
                  alternatives
          freshPure (useCaseFull s mb rep branches)
      UseJoin kind j params rhs body ->
        do
          r <-
            if L.any (\(_, p) -> eqName name p) params
              then freshPure rhs
              else substituteUsed name value rhs
          b <- if eqName name j then freshPure body else substituteUsed name value body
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
                        r <- substituteUsed name value rhs
                        freshPure (j, ps, r)
                )
                defs
            b <- substituteUsed name value body
            freshPure (useJoinRec kind ds b)
      UseJump j args ->
        do
          as <- traverseFresh (substituteUsed name value) args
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
          if (eqString constructor name && (L.length fields == L.length arguments))
            then
              Just
                ( L.foldr
                    (\(optional, value) result -> useMaybeLet optional value result)
                    body
                    (L.zip fields arguments)
                )
            else selectUseConstructor constructor arguments rest
        XDefaultPattern optional ->
          Just
            ( useMaybeLet
                optional
                (L.foldl useApp (indexUses (CCon constructor)) arguments)
                body
            )

selectKnownConstructor :: UseTree -> [(XPattern, UseTree)] -> Maybe UseTree
selectKnownConstructor subject branches = case useApplications [] subject of
  (head, arguments) -> case useTerm head of
    CCon constructor -> selectUseConstructor constructor arguments branches
    _ -> Nothing

selectKnownConstructorWithMb :: UseTree -> Maybe XName -> [(XPattern, UseTree)] -> Maybe UseTree
selectKnownConstructorWithMb subject mb branches =
  fmap (useMaybeLet mb subject) (selectKnownConstructor subject branches)

substituteUsedBindings :: UseTree -> [(XName, RuntimeRep, UseTree)] -> Fresh UseTree
substituteUsedBindings body bindings =
  case bindings of
    [] -> freshPure body
    (name, _, value) : rest ->
      do
        result <- substituteUsed name (useTerm value) body
        substituteUsedBindings result rest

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
      combine values = L.foldl mergeCommonCalls NoCommonCalls (L.map collect values)
   in case useChildren tree of
        UseLeaf -> DifferentCalls
        UseAbs _ _ body -> collect body
        UseApp function argument -> combine [function, argument]
        UseLet _ _ value body -> combine [value, body]
        UseRec definitions body -> combine (body : L.map (\(_, _, v) -> v) definitions)
        UseCase subject mb _ alternatives ->
          let mbShadows = case mb of Nothing -> False; Just s -> eqName target s
              alts =
                if mbShadows
                  then []
                  else
                    L.mapMaybe
                      (\(pat, b) -> if L.any (eqName target) (X.patternNames pat) then Nothing else Just b)
                      alternatives
           in combine (subject : alts)
        UseJoin _ j ps rhs body ->
          mergeCommonCalls
            (if L.any (\(_, p) -> eqName target p) ps then NoCommonCalls else collect rhs)
            (if eqName target j then NoCommonCalls else collect body)
        UseJoinRec _ defs body ->
          if L.any (\(j, _, _) -> eqName target j) defs
            then NoCommonCalls
            else
              combine
                ( body
                    : L.mapMaybe
                      ( \(_, ps, rhs) ->
                          if L.any (\(_, p) -> eqName target p) ps then Nothing else Just rhs
                      )
                      defs
                )
        UseJump j args ->
          if eqName target j then DifferentCalls else combine args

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

-- Arguments are existing variables, so beta substitution is non-demanding.
-- Expose them immediately: an enclosing binding must see the actual common
-- evidence before its ordinary lambda inliner can duplicate computations.
specializeCommonParameters :: UseTree -> [XName] -> Fresh UseTree
specializeCommonParameters value arguments = case arguments of
  [] -> freshPure value
  argument : rest -> case useChildren value of
    UseAbs parameter _ body -> do
      replaced <- substituteUsed parameter (CVar argument) body
      specializeCommonParameters replaced rest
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
  fn@(CLam _ _ _) -> IM.null (countIndex argument) && remainingSize 16 fn >= 0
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
                    L.foldl
                      mergeCommonSatCalls
                      (CommonSatCalls terms)
                      (L.map (commonSatCallsUsing target arity outer) (L.drop arity arguments))
                  Nothing -> DifferentSatCalls
                else DifferentSatCalls
            else commonSatChildCallsUsing target arity outer tree
        _ -> commonSatChildCallsUsing target arity outer tree

commonSatChildCallsUsing :: XName -> Int -> (XName -> Bool) -> UseTree -> CommonSatCalls
commonSatChildCallsUsing target arity outer tree =
  let collect = commonSatCallsUsing target arity outer
      combine values = L.foldl mergeCommonSatCalls NoCommonSatCalls (L.map collect values)
   in case useChildren tree of
        UseLeaf -> DifferentSatCalls
        UseAbs _ _ body -> collect body
        UseApp function argument -> combine [function, argument]
        UseLet _ _ value body -> combine [value, body]
        UseRec definitions body -> combine (body : L.map (\(_, _, v) -> v) definitions)
        UseCase subject mb _ alternatives ->
          let mbShadows = case mb of Nothing -> False; Just s -> eqName target s
              alts =
                if mbShadows
                  then []
                  else
                    L.mapMaybe
                      (\(pat, b) -> if L.any (eqName target) (X.patternNames pat) then Nothing else Just b)
                      alternatives
           in combine (subject : alts)
        UseJoin _ j ps rhs body ->
          mergeCommonSatCalls
            (if L.any (\(_, p) -> eqName target p) ps then NoCommonSatCalls else collect rhs)
            (if eqName target j then NoCommonSatCalls else collect body)
        UseJoinRec _ defs body ->
          if L.any (\(j, _, _) -> eqName target j) defs
            then NoCommonSatCalls
            else
              combine
                ( body
                    : L.mapMaybe
                      ( \(_, ps, rhs) ->
                          if L.any (\(_, p) -> eqName target p) ps then Nothing else Just rhs
                      )
                      defs
                )
        UseJump j args ->
          if eqName target j then DifferentSatCalls else combine args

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

specializeSatParameters :: UseTree -> [CoreExpr] -> Fresh UseTree
specializeSatParameters value arguments = case arguments of
  [] -> freshPure value
  argument : rest -> case useChildren value of
    UseAbs parameter _ body -> do
      replaced <- substituteUsed parameter argument body
      specializeSatParameters replaced rest
    _ -> freshPure value

specializeSharedValueRep :: XName -> RuntimeRep -> UseTree -> UseTree -> Fresh (Maybe UseTree)
specializeSharedValueRep name rep value body = case lambdas (useTerm value) of
  ([], _) -> freshPure Nothing
  (parameters, inner) ->
    if useCount name body < 1
      then freshPure Nothing
      else
        if isSatRecursiveBody inner
          then case commonSatCallsUsing name (L.length parameters) (\wanted -> usesName wanted body) body of
            CommonSatCalls arguments -> do
              result <- contractSatCommonCalls name (L.length parameters) body
              specialized <- specializeSatParameters value arguments
              freshPure (Just (useLetRep name rep specialized result))
            _ -> freshPure Nothing
          else case commonCallsUsing name (L.length parameters) (\wanted -> usesName wanted body) body of
            CommonCalls arguments -> do
              result <- contractCommonCalls name body
              specialized <- specializeCommonParameters value arguments
              freshPure (Just (useLetRep name rep specialized result))
            _ -> freshPure Nothing

specializeSharedValue :: XName -> UseTree -> UseTree -> Fresh (Maybe UseTree)
specializeSharedValue name = specializeSharedValueRep name RepPtr

-- When checked = True, unwind a full contiguous UseLet prefix on the RHS
-- via strict tail-recursive frame accumulation + rebuildSpineFrames (O(1) stack)
-- so deep dictionary chains do not stall at one let per iteration.
unwindCheckedLetRhs :: XName -> RuntimeRep -> UseTree -> UseTree -> UseTree
unwindCheckedLetRhs name rep body value =
  let peel revFrames val =
        seq
          revFrames
          ( case useChildren val of
              UseLet n r v rest ->
                if L.not (usesName n body) && L.not (eqName n name)
                  then peel (FrameLet n r v : revFrames) rest
                  else rebuildSpineFrames (useLetRep name rep val body) revFrames
              _ -> rebuildSpineFrames (useLetRep name rep val body) revFrames
          )
   in peel [] value

rewriteOrdinaryLet :: Bool -> UseTree -> XName -> RuntimeRep -> UseTree -> UseTree -> Fresh UseTree
rewriteOrdinaryLet checked tree name rep value body =
  let uses = useCount name body
   in if (uses == 0)
        then freshPure body
        else
          if smallValue (useTerm value)
            then substituteUsed name (useTerm value) body
            else
              if uses
                == 1
                && (singleUseIOPath name False body || singleUseBranchPath name False body)
                then substituteUsed name (useTerm value) body
                else case useChildren value of
                  UseAbs _ _ _ ->
                    if (uses == 1)
                      then substituteUsed name (useTerm value) body
                      else freshPure tree
                  UseLet inner innerRep a b ->
                    if checked
                      then freshPure (unwindCheckedLetRhs name rep body value)
                      else freshPure (useLetRep inner innerRep a (useLetRep name rep b body))
                  UseRec [(r, _, rhs)] result ->
                    case useTerm result of
                      CVar other ->
                        if eqName r other
                          then do
                            replaced <- copyInt (IM.singleton (nameId r) (CVar name)) (useTerm rhs)
                            freshPure (useRecRep [(name, rep, indexUses replaced)] body)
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
applyCheckedApp function argument =
  let peel revFrames fn =
        seq
          revFrames
          ( case useChildren fn of
              UseLet name rep value body ->
                if L.not (usesName name argument)
                  then peel (FrameLet name rep value : revFrames) body
                  else rebuildSpineFrames (useApp fn argument) revFrames
              UseRec bindings body ->
                if L.all (\(name, _, _) -> L.not (usesName name argument)) bindings
                  then peel (FrameRec bindings : revFrames) body
                  else rebuildSpineFrames (useApp fn argument) revFrames
              UseAbs name rep body ->
                rebuildSpineFrames (useLetRep name rep argument body) revFrames
              UseApp operator left ->
                case useTerm operator of
                  CPrim PAddInt ->
                    case combineIntSummands (useTerm left) (useTerm argument) of
                      Just reduced -> rebuildSpineFrames (indexUses reduced) revFrames
                      Nothing -> rebuildSpineFrames (useApp fn argument) revFrames
                  CPrim PSeq ->
                    if isStaticWhnfExpr (useTerm left)
                      then rebuildSpineFrames argument revFrames
                      else rebuildSpineFrames (useApp fn argument) revFrames
                  _ -> rebuildSpineFrames (useApp fn argument) revFrames
              _ -> rebuildSpineFrames (useApp fn argument) revFrames
          )
   in peel [] function

rewriteUsed :: UseTree -> Fresh UseTree
rewriteUsed = rewriteUsedFor False

-- Rewriting an application cannot consume a fresh identity.
rewriteApplicationFor :: Bool -> UseTree -> UseTree -> UseTree -> UseTree
rewriteApplicationFor checked tree function argument =
  case useChildren function of
    UseAbs name rep body -> useLetRep name rep argument body
    UseLet name rep value body ->
      if checked
        then applyCheckedApp function argument
        else useLetRep name rep value (useApp body argument)
    UseRec bindings body ->
      if checked
        then applyCheckedApp function argument
        else useRecRep bindings (useApp body argument)
    UseApp operator left ->
      if checked
        then case useTerm operator of
          CPrim PAddInt -> case combineIntSummands (useTerm left) (useTerm argument) of
            Just reduced -> indexUses reduced
            Nothing -> tree
          CPrim PSeq -> if isStaticWhnfExpr (useTerm left) then argument else tree
          _ -> tree
        else tree
    _ ->
      if checked
        then case foldStaticStringExpr (useTerm tree) of
          Just folded -> indexUses folded
          Nothing -> tree
        else tree

rewriteUsedFor :: Bool -> UseTree -> Fresh UseTree
rewriteUsedFor checked tree =
  case useChildren tree of
    UseApp function argument -> freshPure (rewriteApplicationFor checked tree function argument)
    UseLet name rep value body -> do
      shared <- specializeSharedValueRep name rep value body
      case shared of
        Just result -> freshPure result
        Nothing -> rewriteOrdinaryLet checked tree name rep value body
    UseRec bindings body ->
      let group = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty bindings
          counts = bindingCountIndex bindings body
          freeOfGroup value = IM.allWithKey (\k _ -> IS.notMember k group) (countIndex value)
          expandable =
            L.filter
              ( \(name, _, value) ->
                  ( smallValue (useTerm value)
                      && ( L.not checked
                             || L.not (branchesToFreeValues value)
                             || (case IM.lookup (nameId name) counts of Just (UseCount _ n) -> n < 2; Nothing -> True)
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
                   in substituteUsedBindings (if L.null keep then body else useRecRep keep body) expandable
    UseCase subject mb _ branches ->
      case IR.isSeqCore (useTerm tree) of
        Just _ ->
          if checked && isStaticWhnfExpr (useTerm subject)
            then case branches of [(_, body)] -> freshPure body; _ -> freshPure tree
            else freshPure tree
        Nothing ->
          case selectKnownConstructorWithMb subject mb branches of
            Just selected -> freshPure selected
            Nothing -> freshPure tree
    _ -> freshPure tree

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
-- therefore points strictly outward and is acyclic. No rewrite or Fresh
-- action runs during this walk; freshly exposed redexes wait for the next pass.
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
         in (useApp (L.fst first) (L.fst next), L.snd next)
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
         in (useCaseFull (L.fst first) mb rep (L.fst next), L.snd next)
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
                  (arg, rem2) -> (useApp fn arg, rem2)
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
                  (alts, rem2) -> (useCaseFull subj mb rep alts, rem2)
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
          result <- rewriteUsed (useLetRep name rep value body)
          freshPure (begin result)

-- The checked pass owns every binder after its initial fresh copy. An
-- already-saturated action used only as another bind's continuation body
-- can move there with its original binders and exact execution order.
sequenceSingleAction :: XName -> UseTree -> UseTree -> Maybe UseTree
sequenceSingleAction name value body = case useTerm value of
  CApp (CApp (CPrim PIOBind) _) _ -> case useChildren body of
    UseApp function continuation -> case (useTerm function, useChildren continuation) of
      (CApp (CPrim PIOBind) _, UseAbs arg rep result) -> case useTerm result of
        CVar wanted ->
          if eqName name wanted
            && L.not (eqName name arg)
            && L.not (usesName arg value)
            then Just (useApp function (useAbsRep arg rep value))
            else Nothing
        _ -> Nothing
      _ -> Nothing
    _ -> Nothing
  _ -> Nothing

-- The caller has established exactly one use in the fully indexed body.
-- An immediate case demands its scrutinee there. Reduce the sole use
-- only when the constructor and selected branch are already known.
moveSingleUse :: XName -> UseTree -> UseTree -> Maybe UseTree
moveSingleUse name value body = case useChildren body of
  UseCase subject mb _ branches ->
    case IR.isSeqCore (useTerm body) of
      Just _ -> Nothing
      Nothing ->
        case useTerm subject of
          CVar wanted ->
            if eqName name wanted then selectKnownConstructorWithMb value mb branches else Nothing
          _ -> Nothing
  _ -> sequenceSingleAction name value body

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
addStatsFromCounts skip entry initial (IntMap countTree) =
  let single = [entry]
      addKey acc varId =
        if skip varId
          then acc
          else
            let updated =
                  case IM.lookup varId acc of
                    Nothing -> IM.insert varId single acc
                    Just old ->
                      let nextList = entry : old
                       in seq nextList (IM.insert varId nextList acc)
             in seq updated updated
      walk acc tree =
        seq
          acc
          ( case tree of
              IntMapNil -> acc
              IntMapTip varId _ -> addKey acc varId
              IntMapBin _ _ left right ->
                let afterLeft = walk acc left
                 in seq afterLeft (walk afterLeft right)
          )
   in walk initial countTree

updateStats :: Int -> Int -> UseTree -> CheckedStats -> CheckedStats
updateStats boundId uses tree (CheckedStats base removed added) =
  seq
    uses
    ( let nextRemoved = IS.insert boundId removed
          cleared = IM.delete boundId added
          nextAdded = addStatsFromCounts (\_ -> False) (uses, tree) cleared (countIndex tree)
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
          nextAdded = addStatsFromCounts (\varId -> varId == boundId) (1, tree) cleared (countIndex tree)
       in seq nextRemoved (seq nextAdded (CheckedStats base nextRemoved nextAdded))
    _ ->
      let bound = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty bindings
          nextRemoved = IS.union bound removed
          cleared = L.foldlStrict (\acc (name, _, _) -> IM.delete (nameId name) acc) added bindings
          addBinding acc (_, _, tree) =
            addStatsFromCounts (\varId -> IS.member varId bound) (1, tree) acc (countIndex tree)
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
            let contribution =
                  case IM.lookup tid (countIndex tree) of
                    Nothing -> 0
                    Just (UseCount _ count) ->
                      if count <= 1 then count else exactUseCount target tree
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
              let contribution =
                    case IM.lookup tid (countIndex tree) of
                      Nothing -> 0
                      Just (UseCount _ count) ->
                        if count <= 1
                          then count
                          else
                            if multiplicity >= 2
                              then 2
                              else checkedUseCount tree target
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

materializeSpineTree :: IntMap SpineReplacement -> UseTree -> (UseTree, IntMap SpineReplacement)
materializeSpineTree replacements tree =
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
                      Just (RepeatReplacement value) -> materializeSpineTree replacements value
                      Just (QueuedReplacements (value : rest)) ->
                        let nextRep =
                              if L.null rest
                                then IM.delete key replacements
                                else IM.insert key (QueuedReplacements rest) replacements
                         in seq nextRep (materializeSpineTree nextRep value)
                      _ -> (tree, replacements)
              _ -> (tree, replacements)
          UseAbs name rep body ->
            case materializeSpineTree replacements body of
              (nextBody, nextRep) -> (useAbsRep name rep nextBody, nextRep)
          UseApp function argument ->
            case materializeSpineTree replacements function of
              (fn, rem1) ->
                case materializeSpineTree rem1 argument of
                  (arg, rem2) -> (useApp fn arg, rem2)
          UseLet name rep value body ->
            case materializeSpineTree replacements value of
              (val, rem1) ->
                case materializeSpineTree rem1 body of
                  (rest, rem2) -> (useLetRep name rep val rest, rem2)
          UseRec bindings body ->
            case materializeSpineTriples replacements bindings of
              (nextBindings, rem1) ->
                case materializeSpineTree rem1 body of
                  (rest, rem2) -> (useRecRep nextBindings rest, rem2)
          UseCase subject mb rep alternatives ->
            case materializeSpineTree replacements subject of
              (subj, rem1) ->
                case materializeSpinePairs rem1 alternatives of
                  (alts, rem2) -> (useCaseFull subj mb rep alts, rem2)
          UseJoin kind j params rhs body ->
            case materializeSpineTree replacements rhs of
              (rhs', rem1) ->
                case materializeSpineTree rem1 body of
                  (body', rem2) -> (useJoin kind j params rhs' body', rem2)
          UseJoinRec kind defs body ->
            case materializeSpineTriples replacements defs of
              (defs', rem1) ->
                case materializeSpineTree rem1 body of
                  (body', rem2) -> (useJoinRec kind defs' body', rem2)
          UseJump j args ->
            case materializeSpineList replacements args of
              (args', rem1) -> (useJump j args', rem1)
    )

materializeSpinePairs ::
  forall a.
  IntMap SpineReplacement ->
  [(a, UseTree)] ->
  ([(a, UseTree)], IntMap SpineReplacement)
materializeSpinePairs replacements entries =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] -> (L.reverse acc, rem)
              (key, value) : rest ->
                case materializeSpineTree rem value of
                  (val, rem1) -> go rem1 rest ((key, val) : acc)
          )
   in go replacements entries []

materializeSpineTriples ::
  forall a b.
  IntMap SpineReplacement ->
  [(a, b, UseTree)] ->
  ([(a, b, UseTree)], IntMap SpineReplacement)
materializeSpineTriples replacements entries =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] -> (L.reverse acc, rem)
              (k1, k2, value) : rest ->
                case materializeSpineTree rem value of
                  (val, rem1) -> go rem1 rest ((k1, k2, val) : acc)
          )
   in go replacements entries []

materializeSpineList ::
  IntMap SpineReplacement ->
  [UseTree] ->
  ([UseTree], IntMap SpineReplacement)
materializeSpineList replacements entries =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] -> (L.reverse acc, rem)
              value : rest ->
                case materializeSpineTree rem value of
                  (val, rem1) -> go rem1 rest (val : acc)
          )
   in go replacements entries []

materializeTreeToTerm :: IntMap SpineReplacement -> UseTree -> (CoreExpr, IntMap SpineReplacement)
materializeTreeToTerm replacements tree =
  seq
    replacements
    ( if intMapDisjoint replacements (countIndex tree)
        then (useTerm tree, replacements)
        else case useChildren tree of
          UseLeaf ->
            case useTerm tree of
              CVar name ->
                let key = nameId name
                 in case IM.lookup key replacements of
                      Just (RepeatReplacement value) -> materializeTreeToTerm replacements value
                      Just (QueuedReplacements (value : rest)) ->
                        let nextRep =
                              if L.null rest
                                then IM.delete key replacements
                                else IM.insert key (QueuedReplacements rest) replacements
                         in seq nextRep (materializeTreeToTerm nextRep value)
                      _ -> (useTerm tree, replacements)
              _ -> (useTerm tree, replacements)
          UseAbs name rep body ->
            case materializeTreeToTerm replacements body of
              (nextBody, nextRep) -> (CLam name rep nextBody, nextRep)
          UseApp function argument ->
            case materializeTreeToTerm replacements function of
              (fn, rem1) ->
                case materializeTreeToTerm rem1 argument of
                  (arg, rem2) -> (CApp fn arg, rem2)
          UseLet name rep value body ->
            case materializeTreeToTerm replacements value of
              (val, rem1) ->
                case materializeTreeToTerm rem1 body of
                  (rest, rem2) -> (CLet name rep val rest, rem2)
          UseRec bindings body ->
            case materializeTriplesToTerm replacements bindings of
              (nextBindings, rem1) ->
                case materializeTreeToTerm rem1 body of
                  (rest, rem2) -> (CLetRec nextBindings rest, rem2)
          UseCase subject mb rep alternatives ->
            case materializeTreeToTerm replacements subject of
              (subj, rem1) ->
                case materializeAltsToTerm rem1 alternatives of
                  (alts, rem2) -> (CCase subj mb rep alts, rem2)
          UseJoin kind j params rhs body ->
            case materializeTreeToTerm replacements rhs of
              (rhs', rem1) ->
                case materializeTreeToTerm rem1 body of
                  (body', rem2) -> (CJoin kind j params rhs' body', rem2)
          UseJoinRec kind defs body ->
            case materializeTriplesToTerm replacements defs of
              (defs', rem1) ->
                case materializeTreeToTerm rem1 body of
                  (body', rem2) -> (CJoinRec kind defs' body', rem2)
          UseJump j args ->
            case materializeListToTerm replacements args of
              (args', rem1) -> (CJump j args', rem1)
    )

materializeTriplesToTerm ::
  forall a b.
  IntMap SpineReplacement ->
  [(a, b, UseTree)] ->
  ([(a, b, CoreExpr)], IntMap SpineReplacement)
materializeTriplesToTerm replacements entries =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] -> (L.reverse acc, rem)
              (k1, k2, value) : rest ->
                case materializeTreeToTerm rem value of
                  (val, rem1) -> go rem1 rest ((k1, k2, val) : acc)
          )
   in go replacements entries []

materializeListToTerm ::
  IntMap SpineReplacement ->
  [UseTree] ->
  ([CoreExpr], IntMap SpineReplacement)
materializeListToTerm replacements entries =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] -> (L.reverse acc, rem)
              value : rest ->
                case materializeTreeToTerm rem value of
                  (val, rem1) -> go rem1 rest (val : acc)
          )
   in go replacements entries []

materializePairsToTerm ::
  IntMap SpineReplacement ->
  [(XName, UseTree)] ->
  ([(XName, CoreExpr)], IntMap SpineReplacement)
materializePairsToTerm replacements entries =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] -> (L.reverse acc, rem)
              (key, value) : rest ->
                case materializeTreeToTerm rem value of
                  (val, rem1) -> go rem1 rest ((key, val) : acc)
          )
   in go replacements entries []

materializeAltsToTerm ::
  IntMap SpineReplacement ->
  [(XPattern, UseTree)] ->
  ([CoreAlt], IntMap SpineReplacement)
materializeAltsToTerm replacements entries =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] -> (L.reverse acc, rem)
              (pattern, value) : rest ->
                case materializeTreeToTerm rem value of
                  (val, rem1) -> go rem1 rest (CoreAlt pattern val : acc)
          )
   in go replacements entries []

data CheckedSpine = CheckedSpine UseTree [SpineFrame] (IntMap SpineReplacement) CheckedStats Bool

data BuiltTermFrame = BuiltTermLet XName RuntimeRep CoreExpr | BuiltTermRec [(XName, RuntimeRep, CoreExpr)]

beginSpine :: UseTree -> CheckedSpine
beginSpine body = CheckedSpine body [] IM.empty (beginStats body) False

rebuildSpineFrames :: UseTree -> [SpineFrame] -> UseTree
rebuildSpineFrames body revFrames =
  L.foldlStrict
    ( \acc frame ->
        let next =
              case frame of
                FrameLet name rep value -> useLetRep name rep value acc
                FrameRec bindings -> useRecRep bindings acc
         in seq (countIndex next) next
    )
    body
    revFrames

materializeFrames :: IntMap SpineReplacement -> [SpineFrame] -> UseTree -> (UseTree, IntMap SpineReplacement)
materializeFrames replacements frames base =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] ->
                case materializeSpineTree rem base of
                  (body, remFinal) -> (rebuildSpineFrames body acc, remFinal)
              FrameLet name rep value : rest ->
                case materializeSpineTree rem value of
                  (val, rem1) -> go rem1 rest (FrameLet name rep val : acc)
              FrameRec bindings : rest ->
                case materializeSpineTriples rem bindings of
                  (nextBindings, rem1) -> go rem1 rest (FrameRec nextBindings : acc)
          )
   in go replacements frames []

materializeSpine :: CheckedSpine -> UseTree
materializeSpine (CheckedSpine base frames replacements _ _) =
  if IM.null replacements
    then rebuildSpineFrames base (L.reverse frames)
    else L.fst (materializeFrames replacements frames base)

rebuildTermFrames :: CoreExpr -> [BuiltTermFrame] -> CoreExpr
rebuildTermFrames body revFrames =
  L.foldlStrict
    ( \acc frame ->
        case frame of
          BuiltTermLet name rep value -> CLet name rep value acc
          BuiltTermRec bindings -> CLetRec bindings acc
    )
    body
    revFrames

materializeFramesTerm :: IntMap SpineReplacement -> [SpineFrame] -> UseTree -> (CoreExpr, IntMap SpineReplacement)
materializeFramesTerm replacements frames base =
  let go rem remaining acc =
        seq
          rem
          ( case remaining of
              [] ->
                case materializeTreeToTerm rem base of
                  (body, remFinal) -> (rebuildTermFrames body acc, remFinal)
              FrameLet name rep value : rest ->
                case materializeTreeToTerm rem value of
                  (val, rem1) -> go rem1 rest (BuiltTermLet name rep val : acc)
              FrameRec bindings : rest ->
                case materializeTriplesToTerm rem bindings of
                  (nextBindings, rem1) -> go rem1 rest (BuiltTermRec nextBindings : acc)
          )
   in go replacements frames []

materializeSpineTerm :: CheckedSpine -> CoreExpr
materializeSpineTerm (CheckedSpine base frames replacements _ _) =
  if IM.null replacements
    then
      L.foldlStrict
        ( \acc frame ->
            case frame of
              FrameLet name rep value -> CLet name rep (useTerm value) acc
              FrameRec bindings -> CLetRec (L.map (\(n, r, v) -> (n, r, useTerm v)) bindings) acc
        )
        (useTerm base)
        (L.reverse frames)
    else L.fst (materializeFramesTerm replacements frames base)

spineCannotSinkSingleUse :: XName -> CheckedSpine -> Bool
spineCannotSinkSingleUse name (CheckedSpine base frames replacements _ _) =
  let walk remaining =
        case remaining of
          [] ->
            if intMapDisjoint replacements (countIndex base)
              then L.not (singleUseIOPath name False base || singleUseBranchPath name False base)
              else False
          FrameRec _ : _ -> True
          FrameLet _ _ val : rest ->
            if L.not (intMapDisjoint replacements (countIndex val))
              then False
              else
                if usesName name val
                  then L.not (singleUseIOPath name False val)
                  else walk rest
   in walk frames

delayCheckedSpine :: XName -> RuntimeRep -> UseTree -> CheckedSpine -> Fresh CheckedSpine
delayCheckedSpine = delayCheckedSpineWith statsCount

delayCheckedSpineWith :: (CheckedStats -> XName -> Int) -> XName -> RuntimeRep -> UseTree -> CheckedSpine -> Fresh CheckedSpine
delayCheckedSpineWith classify name rep value spine@(CheckedSpine base frames replacements stats legacy) =
  let term = useTerm value
      nid = nameId name
      noShadowFor curRep curStats =
        IS.notMember nid (statsRemoved curStats)
          && L.not (usesName name value)
          && intMapDisjoint curRep (countIndex value)
      noShadow = noShadowFor replacements stats
      uses = if IM.null replacements && L.null frames then useCount name base else classify stats name
      queueEntryOn curBase curFrames curRep curStats entry count repTree nextLegacy =
        let nextReplacements = IM.insert nid entry curRep
            nextStats = updateStats nid count repTree curStats
         in seq nextReplacements (seq nextStats (CheckedSpine curBase curFrames nextReplacements nextStats nextLegacy))
      queueEntry entry count repTree nextLegacy =
        queueEntryOn base frames replacements stats entry count repTree nextLegacy
      retainFrameOn curBase curFrames curRep curStats curLegacy =
        let nextStats = updateStats nid 1 value curStats
         in seq nextStats (CheckedSpine curBase (FrameLet name rep value : curFrames) curRep nextStats curLegacy)
      retainFrame = retainFrameOn base frames replacements stats legacy
      -- Peel a full contiguous UseLet prefix out of a binding's RHS via strict
      -- tail recursion and feed every floated binding straight through
      -- foldSpineSteps (O(1) C stack, no non-tail recursion or thunk chain).
      floatLetSpineOn curSpine@(CheckedSpine _ _ _ curStats _) val =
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
                      case runFresh (delayCheckedSpineWith classify name rep leaf curSpine) seed of
                        (afterLeaf, seed1) -> foldSpineStepsWith classify revSteps afterLeaf seed1
                  )
      fallbackOn curSpine = do
        let materialized = materializeSpine curSpine
        result <- rewriteUsedFor True (useLetRep name rep value materialized)
        freshPure (beginSpine result)
      fallback = fallbackOn spine
      isSmall = smallValue term
      isSat = isSatRecursiveValue term
      constructorValue = case term of
        CApp _ _ -> isSmall
        _ -> False
      afterMoveNothing curSpine@(CheckedSpine curBase curFrames curRep curStats curLegacy) =
        let curNoShadow = noShadowFor curRep curStats
         in if isSmall
              then
                if curNoShadow
                  then case term of
                    CLam _ _ _ ->
                      if L.not isSat && statsWitness curStats name
                        then do
                          copied <- copyInt IM.empty term
                          let indexed = indexUses copied
                          freshPure
                            ( queueEntryOn
                                curBase
                                curFrames
                                curRep
                                curStats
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
                      copied <- copyInt IM.empty term
                      let indexed = indexUses copied
                      freshPure
                        ( queueEntryOn
                            curBase
                            curFrames
                            curRep
                            curStats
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
                          then floatLetSpineOn curSpine value
                          else fallbackOn curSpine
                      UseRec [_] _ -> fallbackOn curSpine
                      _ -> freshPure (retainFrameOn curBase curFrames curRep curStats curLegacy)
                    else fallbackOn curSpine
   in if uses == 0
        then freshPure spine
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
                    then case moveSingleUse name value base of
                      Just result -> freshPure (beginSpine result)
                      Nothing -> afterMoveNothing spine
                    else
                      let materialized = materializeSpine spine
                       in case moveSingleUse name value materialized of
                            Just result -> freshPure (beginSpine result)
                            Nothing -> afterMoveNothing (beginSpine materialized)
                else
                  if isSmall && (uses < 2 || L.not (branchesToFreeValues value))
                    then
                      if noShadow
                        then case term of
                          CLam _ _ _ ->
                            if L.not isSat && statsWitness stats name
                              then do
                                let exactUses = statsExactCount stats name
                                copies <- traverseFresh (\_ -> copyInt IM.empty term) (L.range 1 exactUses)
                                let indexed = L.map indexUses copies
                                freshPure (queueEntry (QueuedReplacements indexed) exactUses (L.head indexed) (exactUses < 4))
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
                                copied <- copyInt IM.empty term
                                let indexed = indexUses copied
                                freshPure (queueEntry (QueuedReplacements [indexed]) 1 indexed True)
                              else fallback
                          _ ->
                            if noShadow && spineCannotSinkSingleUse name spine
                              then case useChildren value of
                                UseLet inner _ _ _ ->
                                  if IS.notMember (nameId inner) (statsRemoved stats)
                                    && classify stats inner
                                    == 0
                                    && L.not (eqName inner name)
                                    then floatLetSpineOn spine value
                                    else fallback
                                UseRec [_] _ -> fallback
                                _ -> freshPure retainFrame
                              else fallback
                        else
                          -- uses >= 2 and not smallValue (or branchesToFreeValues)
                          case useChildren value of
                            UseAbs _ _ _ ->
                              if L.not isSat && statsWitness stats name
                                then
                                  if noShadow
                                    then freshPure retainFrame
                                    else freshPure (beginSpine (useLetRep name rep value (materializeSpine spine)))
                                else do
                                  let materialized = materializeSpine spine
                                  shared <- specializeSharedValueRep name rep value materialized
                                  freshPure
                                    ( case shared of
                                        Just result -> beginSpine result
                                        Nothing -> beginSpine (useLetRep name rep value materialized)
                                    )
                            UseLet inner _ _ _ ->
                              if noShadow
                                && IS.notMember (nameId inner) (statsRemoved stats)
                                && classify stats inner
                                == 0
                                && L.not (eqName inner name)
                                then floatLetSpineOn spine value
                                else fallback
                            UseRec [_] _ -> fallback
                            _ ->
                              if noShadow
                                then freshPure retainFrame
                                else fallback

queueExpandableBindings :: [(XName, RuntimeRep, UseTree)] -> CheckedSpine -> Fresh CheckedSpine
queueExpandableBindings items spine =
  case items of
    [] -> freshPure spine
    (name, _, value) : rest ->
      case spine of
        CheckedSpine base frames replacements stats legacy ->
          let nid = nameId name
              term = useTerm value
              exactUses = statsExactCount stats name
           in if exactUses == 0
                then
                  let nextStats = maskStats nid stats
                   in seq nextStats (queueExpandableBindings rest (CheckedSpine base frames replacements nextStats legacy))
                else case term of
                  CLam _ _ _ -> do
                    copies <- traverseFresh (\_ -> copyInt IM.empty term) (L.range 1 exactUses)
                    let indexed = L.map indexUses copies
                        nextReplacements = IM.insert nid (QueuedReplacements indexed) replacements
                        nextStats = updateStats nid exactUses (L.head indexed) stats
                    seq
                      nextReplacements
                      ( seq
                          nextStats
                          (queueExpandableBindings rest (CheckedSpine base frames nextReplacements nextStats legacy))
                      )
                  _ ->
                    let nextReplacements = IM.insert nid (RepeatReplacement value) replacements
                        nextStats = updateStats nid exactUses value stats
                     in seq
                          nextReplacements
                          ( seq
                              nextStats
                              (queueExpandableBindings rest (CheckedSpine base frames nextReplacements nextStats legacy))
                          )

delayCheckedRecSpine :: [(XName, RuntimeRep, UseTree)] -> CheckedSpine -> Fresh CheckedSpine
delayCheckedRecSpine = delayCheckedRecSpineWith statsCount

delayCheckedRecSpineWith :: (CheckedStats -> XName -> Int) -> [(XName, RuntimeRep, UseTree)] -> CheckedSpine -> Fresh CheckedSpine
delayCheckedRecSpineWith classify bindings spine@(CheckedSpine base frames replacements stats legacy) =
  if L.null bindings
    then freshPure spine
    else
      let removed = statsRemoved stats
          shadowed =
            L.any
              ( \(name, _, value) ->
                  IS.member (nameId name) removed || L.not (intMapDisjoint replacements (countIndex value))
              )
              bindings
          group = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty bindings
          freeOfGroup value = IM.allWithKey (\k _ -> IS.notMember k group) (countIndex value)
          bindingUses name = L.foldlStrict (\acc (_, _, v) -> acc + useCount name v) 0 bindings
          isExpandable (name, _, value) =
            smallValue (useTerm value)
              && (L.not (branchesToFreeValues value) || (classify stats name + bindingUses name < 2))
              && freeOfGroup value
          expandable = L.filter isExpandable bindings
       in if shadowed
            then do
              let materialized = materializeSpine spine
              result <- rewriteUsedFor True (useRecRep bindings materialized)
              freshPure (beginSpine result)
            else
              if L.null expandable
                then
                  let nextStats = updateStatsRec bindings stats
                   in seq nextStats (freshPure (CheckedSpine base (FrameRec bindings : frames) replacements nextStats legacy))
                else
                  let names = L.foldlStrict (\acc (name, _, _) -> IS.insert (nameId name) acc) IS.empty expandable
                      keep = L.filter (\(name, _, _) -> IS.notMember (nameId name) names) bindings
                      withKeep =
                        if L.null keep
                          then CheckedSpine base frames replacements stats False
                          else
                            let nextStats = updateStatsRec keep stats
                             in seq nextStats (CheckedSpine base (FrameRec keep : frames) replacements nextStats legacy)
                   in queueExpandableBindings expandable withKeep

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
            if uses == 1 && constructorValue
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
                                shared <- specializeSharedValueRep name rep value (materializePendingWith True pending)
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
            if uses == 1 && constructorValue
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
                                shared <- specializeSharedValueRep name rep value (materializePendingWith True pending)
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

foldSpineStepsWith :: (CheckedStats -> XName -> Int) -> [SpineFrame] -> CheckedSpine -> Int -> (CheckedSpine, Int)
foldSpineStepsWith classify steps spine seed =
  seq
    spine
    ( seq
        seed
        ( case steps of
            [] -> (spine, seed)
            FrameLet name rep normalized : rest ->
              case runFresh (delayCheckedSpineWith classify name rep normalized spine) seed of
                (next, after) -> foldSpineStepsWith classify rest next after
            FrameRec values : rest ->
              case runFresh (delayCheckedRecSpineWith classify values spine) seed of
                (next, after) -> foldSpineStepsWith classify rest next after
        )
    )

collectSpineChecked :: CoreExpr -> [SpineFrame] -> Int -> (CheckedSpine, Int)
collectSpineChecked = collectSpineCheckedWith statsCount

collectSpineCheckedWith :: (CheckedStats -> XName -> Int) -> CoreExpr -> [SpineFrame] -> Int -> (CheckedSpine, Int)
collectSpineCheckedWith classify expression revSteps seed =
  seq
    seed
    ( case expression of
        CLet name rep value body ->
          case runFresh (passOwnedFor True value) seed of
            (normalized, seed1) ->
              case useChildren normalized of
                UseAbs _ _ _ ->
                  case runFresh (shareLocalConditional name body) seed1 of
                    (following, seed2) ->
                      collectSpineCheckedWith classify following (FrameLet name rep normalized : revSteps) seed2
                _ ->
                  collectSpineCheckedWith classify body (FrameLet name rep normalized : revSteps) seed1
        CLetRec bindings body ->
          case runFresh
            ( traverseFresh
                ( \(name, rep, value) -> do
                    result <- passOwnedFor True value
                    freshPure (name, rep, result)
                )
                bindings
            )
            seed of
            (values, seed1) ->
              collectSpineCheckedWith classify body (FrameRec values : revSteps) seed1
        _ ->
          case runFresh (passOwnedFor True expression) seed of
            (result, seed1) -> foldSpineStepsWith classify revSteps (beginSpine result) seed1
    )

passSpineChecked :: CoreExpr -> Fresh CheckedSpine
passSpineChecked expression = Fresh (\seed -> collectSpineCheckedWith indexedSpineUseClass expression [] seed)

passOwnedRaw :: CoreExpr -> Fresh UseTree
passOwnedRaw = passOwnedFor False

passOwnedFor :: Bool -> CoreExpr -> Fresh UseTree
passOwnedFor checked expression = Fresh (\seed -> passOwnedAt checked expression seed)

-- Traverse children in source order and pass the updated supply directly
-- between siblings. Only bindings and case reductions need a Fresh action.
passOwnedAt :: Bool -> CoreExpr -> Int -> (UseTree, Int)
passOwnedAt checked expression seed = case expression of
  CLet _ _ _ _ ->
    if checked
      then case runFresh (passSpineChecked expression) seed of
        (spine, end) -> (materializeSpine spine, end)
      else case runFresh (passPendingFor False expression) seed of
        (pending, end) -> (materializePendingWith False pending, end)
  CLetRec bindings body ->
    if checked
      then case runFresh (passSpineChecked expression) seed of
        (spine, end) -> (materializeSpine spine, end)
      else
        let binding (name, rep, value) = do
              result <- passOwnedFor False value
              freshPure (name, rep, result)
         in case runFresh (traverseFresh binding bindings) seed of
              (values, next) -> case passOwnedAt False body next of
                (result, after) -> case runFresh (rewriteUsedFor False (useRecRep values result)) after of
                  (term, end) -> (term, end)
  CLam name rep body -> case passOwnedAt checked body seed of
    (result, end) -> (useAbsRep name rep result, end)
  CApp function argument -> case passOwnedAt checked function seed of
    (a, next) -> case passOwnedAt checked argument next of
      (b, end) ->
        let term = rewriteApplicationFor checked (useApp a b) a b
         in seq term (term, end)
  CJoin kind j params rhs body -> case passOwnedAt checked rhs seed of
    (r, next) -> case passOwnedAt checked body next of
      (b, end) -> (useJoin kind j params r b, end)
  CJoinRec kind defs body ->
    let binding (j, ps, rhs) = do
          r <- passOwnedFor checked rhs
          freshPure (j, ps, r)
     in case runFresh (traverseFresh binding defs) seed of
          (ds, next) -> case passOwnedAt checked body next of
            (b, end) -> (useJoinRec kind ds b, end)
  CJump j args -> case runFresh (traverseFresh (passOwnedFor checked) args) seed of
    (as, end) -> (useJump j as, end)
  CCase subject mb rep alternatives ->
    let branch (CoreAlt pattern body) = do
          result <- passOwnedFor checked body
          freshPure (pattern, result)
     in case passOwnedAt checked subject seed of
          (value, next) -> case runFresh (traverseFresh branch alternatives) next of
            (branches, after) -> case runFresh (rewriteUsedFor checked (useCaseFull value mb rep branches)) after of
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
             in if L.not (L.null remaining) && L.all pointer remaining && L.all variable args
                  && remainingSize 7 value >= 0 && remainingSize 512 body >= 0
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
cachedFunctionBodyWithUse classify previous current expression = case expression of
  CLam name rep body -> do
    (normalized, cache) <- cachedFunctionBodyWithUse classify previous current body
    result <- rewriteUsedFor True (useAbsRep name rep normalized)
    freshPure (result, cache)
  _ -> cachedDeclarationPassWithUse classify previous current expression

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
normalizeStableRhsWithUse classify previous current name value =
  let identity = nameId name
      save normalized entry =
        let indexed = IM.insert identity entry current
         in seq indexed (freshPure (normalized, indexed))
      normalize = do
        before <- freshSeed
        normalized <- passOwnedFor True value
        after <- freshSeed
        if before == after && remainingSize 31 value < 0
          then save normalized (StableRhs value normalized)
          else freshPure (normalized, current)
   in if longDeclarationFunction value
        then cachedFunctionBodyWithUse classify previous current value
        else case IM.lookup identity previous of
          Just entry@(StableRhs input normalized) ->
            if sameStableInput input value
              then save normalized entry
              else normalize
          Nothing -> normalize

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
stableBindingGroupWithUse classify previous current bindings = case bindings of
  [] -> freshPure ([], current)
  (name, rep, value) : rest -> do
    (normalized, found) <- normalizeStableRhsWithUse classify previous current name value
    (following, cached) <- stableBindingGroupWithUse classify previous found rest
    freshPure ((name, rep, normalized) : following, cached)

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
cachedDeclarationPassWithUse classify previous current expression = case expression of
  CLam _ _ _ ->
    if longDeclarationFunction expression
      then cachedFunctionBodyWithUse classify previous current expression
      else do normalized <- passOwnedFor True expression; freshPure (normalized, current)
  CApp function argument ->
    if longDeclarationFunction argument
      then do
        fn <- passOwnedFor True function
        (arg, cache) <- cachedFunctionBodyWithUse classify previous current argument
        result <- rewriteUsedFor True (useApp fn arg)
        freshPure (result, cache)
      else do normalized <- passOwnedFor True expression; freshPure (normalized, current)
  CLet _ _ _ _ -> do
    (spine, cached) <- cachedDeclarationSpineWithUse classify previous current expression
    freshPure (materializeSpine spine, cached)
  CLetRec _ _ -> do
    (spine, cached) <- cachedDeclarationSpineWithUse classify previous current expression
    freshPure (materializeSpine spine, cached)
  _ -> do
    result <- passOwnedFor True expression
    freshPure (result, current)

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
cachedDeclarationTermWithUse classify previous current expression = case expression of
  CLet _ _ _ _ -> do
    (spine, cached) <- cachedDeclarationSpineWithUse classify previous current expression
    freshPure (materializeSpineTerm spine, cached)
  CLetRec _ _ -> do
    (spine, cached) <- cachedDeclarationSpineWithUse classify previous current expression
    freshPure (materializeSpineTerm spine, cached)
  _ -> do
    (normalized, cached) <- cachedDeclarationPassWithUse classify previous current expression
    freshPure (useTerm normalized, cached)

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
  seq
    current
    ( seq
        seed
        ( case expression of
            CLet name rep value body ->
              case runFresh (normalizeStableRhsWithUse classify previous current name value) seed of
                ((normalized, found), seed1) ->
                  case useChildren normalized of
                    UseAbs _ _ _ ->
                      case runFresh (shareLocalConditional name body) seed1 of
                        (following, seed2) ->
                          collectCachedDeclarationSpineWithUse
                            classify
                            previous
                            found
                            following
                            (FrameLet name rep normalized : revSteps)
                            seed2
                    _ ->
                      collectCachedDeclarationSpineWithUse
                        classify
                        previous
                        found
                        body
                        (FrameLet name rep normalized : revSteps)
                        seed1
            CLetRec bindings body ->
              case runFresh (stableBindingGroupWithUse classify previous current bindings) seed of
                ((normalized, found), seed1) ->
                  collectCachedDeclarationSpineWithUse
                    classify
                    previous
                    found
                    body
                    (FrameRec normalized : revSteps)
                    seed1
            _ ->
              case runFresh (cachedDeclarationPassWithUse classify previous current expression) seed of
                ((result, cached), seed1) ->
                  case foldSpineStepsWith classify revSteps (beginSpine result) seed1 of
                    (finalSpine, seed2) -> ((finalSpine, cached), seed2)
        )
    )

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
  Fresh (\seed -> collectCachedDeclarationSpineWithUse classify previous current expression [] seed)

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
stableDeclarationIterationsCachedWithUse classify arities count previous expression =
  if count == 0
    then freshPure (expression, previous, False)
    else do
      let facts = collectConstructorFactsInt True arities IM.empty expression
      projected <- if IM.null facts then freshPure expression else projectDeclarationSpineInt facts expression
      (next, cached) <- cachedDeclarationTermWithUse classify previous IM.empty projected
      if X.equalErased expression next
        then freshPure (expression, cached, True)
        else stableDeclarationIterationsCachedWithUse classify arities (count - 1) cached next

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
   in collect expression []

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

optimizeLetSharing checked cleanInput expression =
  do
    unique <- copyInt IM.empty (if checked then L.fst (liveDeclarationSpineIds expression) else expression)
    clean <- cleanInput unique
    recursive <- fixedPointsWithFields (if checked then closedFields clean else IM.empty) clean
    let arities = constructorArities recursive
    lifted <- liftConstructorFieldsFor checked arities recursive
    result <-
      if checked
        then do
          (simple, cached, converged) <- stableDeclarationIterationsCachedWithUse indexedSpineUseClass arities 16 IM.empty lifted
          beforeSpec <- freshSeed
          specialized <- specializeHigherOrder simple
          afterSpec <- freshSeed
          if converged && beforeSpec == afterSpec
            then freshPure specialized
            else do
              (final, _, _) <- stableDeclarationIterationsCachedWithUse indexedSpineUseClass arities 16 cached specialized
              freshPure final
        else do
          simple <- iterationsOwnedFor False arities 16 lifted
          specialized <- specializeHigherOrder simple
          iterationsOwnedFor False arities 16 specialized
    if checked then scopeSharedCalls False IM.empty result else freshPure result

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

-- Identical CoreExpr output to optimizeChecked, plus a filtered newId -> origId
-- origin map restricted to trackedIds (or all binders when trackAll is True)
-- so M2 side-tables survive copyInt renumbering without retaining all crate IDs.
optimizeCheckedOriginsWith :: Bool -> IntSet -> CoreExpr -> (CoreExpr, IntMap Int)
optimizeCheckedOriginsWith trackAll tracked expression =
  if L.not trackAll && IS.null tracked
    then (optimizeChecked expression, IM.empty)
    else
      let pre = simplifyIterationsInt IM.empty (simplifyTranslationsInt IM.empty (foldScopedFieldsInt IM.empty expression))
          live = L.fst (liveDeclarationSpineIds pre)
          seed0 = L.advanceIdentity 1 (maxIdentity pre)
       in case copyIntTracked trackAll tracked IM.empty seed0 IM.empty live of
            (unique, seed1, origins1) ->
              let workAfterUnique =
                    do
                      clean <- checkedIdentitiesInt IM.empty unique
                      recursive <- fixedPointsWithFields (closedFields clean) clean
                      let arities = constructorArities recursive
                      lifted <- liftConstructorFieldsFor True arities recursive
                      (simple, cached, converged) <- stableDeclarationIterationsCachedWithUse indexedSpineUseClass arities 16 IM.empty lifted
                      beforeSpec <- freshSeed
                      specialized <- specializeHigherOrder simple
                      afterSpec <- freshSeed
                      result <-
                        if converged && beforeSpec == afterSpec
                          then freshPure specialized
                          else do
                            (final, _, _) <- stableDeclarationIterationsCachedWithUse indexedSpineUseClass arities 16 cached specialized
                            freshPure final
                      scopeSharedCalls False IM.empty result
               in case runFresh workAfterUnique seed1 of
                    (normalized, _) ->
                      if L.not trackAll && IM.null origins1
                        then case runFresh (copyInt IM.empty normalized) 0 of
                          (finalTerm, _) -> (finalTerm, IM.empty)
                        else
                          let tracked2 = if trackAll then IS.empty else IM.keysSet origins1
                           in case copyIntTracked trackAll tracked2 IM.empty 0 IM.empty normalized of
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
    (optimizeLetSharing True (checkedIdentitiesInt IM.empty))
    (simplifyIterationsInt IM.empty (simplifyTranslationsInt IM.empty expression))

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
