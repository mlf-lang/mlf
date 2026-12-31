-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.LLVM.Core
  ( module Bootstrap.RuntimeIR,
    eqCoreRep,
    isUnboxedRep,
    coreRepLlvmType,
    isSeqCase,
    mkAppCore,
    hasJumpTo,
    eraseJoinsCore,
    remainingCoreSize,
    maxCoreIdentity,
    freeCore,
    freeCoreIds,
    coreLint,
    coreLintWithReps,
    isDirectIOPrimitive,
    isDirectIOAction,
    DirectIOMode (..),
    eqDirectIOMode,
    isDirectIOActionWith,
    analyzeDirectIOWorkers,
    containsDirectIOBind,
    contifyCore,
    sinkSingleBranchLets,
    alphaEqCore,
    freshenCore,
    simplifyCore,
    joinStrictOrder,
    isStaticDataCore,
    optimizeCore,
    optimizeWorkerBodyCore,
    optimizeProgramCore,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Primitive as P
import Bootstrap.RuntimeIR
import qualified Bootstrap.Std as L
import Bootstrap.Types hiding (Core (..))
import qualified Bootstrap.X.Syntax as X
import MLF.Primitive

-- Compact Mini-STG helpers built on top of unified Bootstrap.RuntimeIR.CoreExpr
-- (M1: first-class Join Points; M2: unboxed scalar RuntimeRep for join params
-- and private $w workers; M2.5a: single unified CoreExpr across frontend and LLVM).
eqCoreRep :: RuntimeRep -> RuntimeRep -> Bool
eqCoreRep = eqRuntimeRep

isUnboxedRep :: RuntimeRep -> Bool
isUnboxedRep rep =
  case rep of
    RepPtr -> False
    RepInt -> True
    RepDouble -> True
    RepBool -> True

coreRepLlvmType :: RuntimeRep -> String
coreRepLlvmType rep =
  case rep of
    RepPtr -> "ptr"
    RepInt -> "i64"
    RepDouble -> "double"
    RepBool -> "i1"

isSeqCase :: CoreExpr -> Maybe (CoreExpr, CoreExpr)
isSeqCase = isSeqCore

mkAppCore :: CoreExpr -> [CoreExpr] -> CoreExpr
mkAppCore = mkApp

-- True if expr contains a free CJump targeting any join id in targets (respecting shadowing).
hasJumpTo :: IntSet -> CoreExpr -> Bool
hasJumpTo = mentionsFree False

-- Scan just the queried identities, dropping them as they are shadowed.
-- Tail-call checks include value references as well as jump targets, and
-- can stop at the first escaping use without materializing a free set.
mentionsFree :: Bool -> IntSet -> CoreExpr -> Bool
mentionsFree includeValues targets expr =
  if IS.null targets
    then False
    else
      let dropNames ns s = L.foldlStrict (\acc n -> IS.delete (X.nameId n) acc) s ns
          go s term =
            if IS.null s
              then False
              else case term of
                CVar n -> includeValues && IS.member (X.nameId n) s
                CJump j args -> IS.member (X.nameId j) s || L.any (go s) args
                CLam p _ body -> go (IS.delete (X.nameId p) s) body
                CApp fn arg -> go s fn || go s arg
                CLet n _ rhs body -> go s rhs || go (IS.delete (X.nameId n) s) body
                CLetRec defs body ->
                  let s' = dropNames (L.map (\(n, _, _) -> n) defs) s
                   in L.any (\(_, _, rhs) -> go s' rhs) defs || go s' body
                CJoin _ j ps rhs body ->
                  go (dropNames (L.map L.snd ps) s) rhs || go (IS.delete (X.nameId j) s) body
                CJoinRec _ defs body ->
                  let sBase = dropNames (L.map (\(j, _, _) -> j) defs) s
                   in L.any (\(_, ps, rhs) -> go (dropNames (L.map L.snd ps) sBase) rhs) defs || go sBase body
                CCase scrut mb _ alts ->
                  let s1 = case mb of Nothing -> s; Just n -> IS.delete (X.nameId n) s
                   in go s scrut || L.any (\(CoreAlt pat b) -> go (dropNames (X.patternNames pat) s1) b) alts
                _ -> False
       in go targets expr

-- Erase local self-contained CJoin / CJoinRec / CJump back to ordinary CLet / CLetRec / CApp
-- when a previously Pure sub-expression (activeJ == IM.empty) is newly exposed under a
-- JoinST / JoinIO context (e.g. a non-CLam bind continuation becoming CLam after sinking or
-- branch folding).
eraseJoinsCore :: CoreExpr -> CoreExpr
eraseJoinsCore expr =
  if L.not (hasJoin expr)
    then expr
    else case expr of
      CLam p rep body -> CLam p rep (eraseJoinsCore body)
      CApp fn arg -> CApp (eraseJoinsCore fn) (eraseJoinsCore arg)
      CLet n rep rhs body -> CLet n rep (eraseJoinsCore rhs) (eraseJoinsCore body)
      CLetRec defs body ->
        CLetRec (L.map (\(n, rep, rhs) -> (n, rep, eraseJoinsCore rhs)) defs) (eraseJoinsCore body)
      CJoin _ j ps rhs body ->
        let rhs' = eraseJoinsCore rhs
            body' = eraseJoinsCore body
            bound = mkLam (L.map (\(rep, p) -> (p, rep)) ps) rhs'
         in CLet j RepPtr bound body'
      CJoinRec _ defs body ->
        let defs' =
              L.map
                ( \(j, ps, rhs) ->
                    let rhs' = eraseJoinsCore rhs
                     in (j, RepPtr, mkLam (L.map (\(rep, p) -> (p, rep)) ps) rhs')
                )
                defs
         in CLetRec defs' (eraseJoinsCore body)
      CJump j args ->
        mkApp (CVar j) (L.map eraseJoinsCore args)
      CCase scrut mb resRep alts ->
        CCase
          (eraseJoinsCore scrut)
          mb
          resRep
          (L.map (\(CoreAlt pat b) -> CoreAlt pat (eraseJoinsCore b)) alts)
      _ -> expr

remainingCoreSize :: Int -> CoreExpr -> Int
remainingCoreSize budget expr =
  if budget < 0
    then budget
    else
      let rest = budget - 1
          foldList rem xs =
            case xs of
              [] -> rem
              x : more ->
                if rem < 0 then rem else foldList (remainingCoreSize rem x) more
       in case expr of
            CLam _ _ body -> remainingCoreSize rest body
            CApp fn arg ->
              let r1 = remainingCoreSize rest fn
               in if r1 < 0 then r1 else remainingCoreSize r1 arg
            CLet _ _ rhs body ->
              let r1 = remainingCoreSize rest rhs
               in if r1 < 0 then r1 else remainingCoreSize r1 body
            CLetRec defs body ->
              let r1 = foldList rest (L.map (\(_, _, rhs) -> rhs) defs)
               in if r1 < 0 then r1 else remainingCoreSize r1 body
            CJoin _ _ _ rhs body ->
              let r1 = remainingCoreSize rest rhs
               in if r1 < 0 then r1 else remainingCoreSize r1 body
            CJoinRec _ defs body ->
              let r1 = foldList rest (L.map (\(_, _, rhs) -> rhs) defs)
               in if r1 < 0 then r1 else remainingCoreSize r1 body
            CJump _ args -> foldList rest args
            CCase scrut _ _ alts ->
              let r1 = remainingCoreSize rest scrut
               in if r1 < 0 then r1 else foldList r1 (L.map (\(CoreAlt _ b) -> b) alts)
            _ -> rest

maxCoreIdentity :: CoreExpr -> Int
maxCoreIdentity expr =
  let maxName acc n = let m = L.max acc (X.nameId n) in seq m m
      maxMaybe acc opt = case opt of Nothing -> acc; Just n -> maxName acc n
      maxPat acc pat = L.foldlStrict maxName acc (X.patternNames pat)
      go acc term =
        seq
          acc
          ( case term of
              CVar n -> maxName acc n
              CLam p _ body -> go (maxName acc p) body
              CApp fn arg -> go (go acc fn) arg
              CLet n _ rhs body -> go (go (maxName acc n) rhs) body
              CLetRec defs body ->
                let a1 = L.foldlStrict (\m (n, _, rhs) -> go (maxName m n) rhs) acc defs
                 in go a1 body
              CJoin _ j ps rhs body ->
                let a1 = L.foldlStrict (\m (_, p) -> maxName m p) (maxName acc j) ps
                 in go (go a1 rhs) body
              CJoinRec _ defs body ->
                let a1 =
                      L.foldlStrict
                        ( \m (j, ps, rhs) ->
                            go (L.foldlStrict (\k (_, p) -> maxName k p) (maxName m j) ps) rhs
                        )
                        acc
                        defs
                 in go a1 body
              CJump j args -> L.foldlStrict go (maxName acc j) args
              CCase scrut mb _ alts ->
                let a1 = go (maxMaybe acc mb) scrut
                 in L.foldlStrict (\m (CoreAlt pat body) -> go (maxPat m pat) body) a1 alts
              _ -> acc
          )
   in go 0 expr

freeCore :: CoreExpr -> Set XName
freeCore = free

freeCoreIds :: IntSet -> IntSet -> CoreExpr -> IntSet
freeCoreIds bound acc expr =
  seq
    acc
    ( case expr of
        CVar n ->
          if IS.member (X.nameId n) bound then acc else IS.insert (X.nameId n) acc
        CLam p _ body ->
          freeCoreIds (IS.insert (X.nameId p) bound) acc body
        CApp fn arg ->
          freeCoreIds bound (freeCoreIds bound acc fn) arg
        CLet n _ rhs body ->
          freeCoreIds (IS.insert (X.nameId n) bound) (freeCoreIds bound acc rhs) body
        CLetRec defs body ->
          let inner = L.foldlStrict (\b (n, _, _) -> IS.insert (X.nameId n) b) bound defs
              a1 = L.foldlStrict (\m (_, _, rhs) -> freeCoreIds inner m rhs) acc defs
           in freeCoreIds inner a1 body
        CJoin _ j ps rhs body ->
          let rhsBound = L.foldlStrict (\b (_, p) -> IS.insert (X.nameId p) b) bound ps
              a1 = freeCoreIds rhsBound acc rhs
           in freeCoreIds (IS.insert (X.nameId j) bound) a1 body
        CJoinRec _ defs body ->
          let withJoins = L.foldlStrict (\b (j, _, _) -> IS.insert (X.nameId j) b) bound defs
              a1 =
                L.foldlStrict
                  ( \m (_, ps, rhs) ->
                      freeCoreIds (L.foldlStrict (\b (_, p) -> IS.insert (X.nameId p) b) withJoins ps) m rhs
                  )
                  acc
                  defs
           in freeCoreIds withJoins a1 body
        CJump j args ->
          let a1 = if IS.member (X.nameId j) bound then acc else IS.insert (X.nameId j) acc
           in L.foldlStrict (freeCoreIds bound) a1 args
        CCase scrut mb _ alts ->
          let a1 = freeCoreIds bound acc scrut
              baseBound = case mb of Nothing -> bound; Just n -> IS.insert (X.nameId n) bound
           in L.foldlStrict
                ( \m (CoreAlt pat body) ->
                    freeCoreIds (L.foldlStrict (\b p -> IS.insert (X.nameId p) b) baseBound (X.patternNames pat)) m body
                )
                a1
                alts
        _ -> acc
    )

-- PLDI-2017 CoreLint: verifies all 4 join-point invariants:
-- 1. Saturation: every CJump j args matches j's declared parameter arity.
-- 2. Strict tail position: CJump only appears in tail position of its enclosing
--    CJoin/CJoinRec under matching JoinKind (never under CLam, let RHS, app, scrutinee, jump arg).
-- 3. Non-escaping: no join point binder ever appears as a value CVar.
-- 4. Representation & kind agreement: CJump arity/rep and JoinKind match binding.
coreLint :: CoreExpr -> Either String ()
coreLint = coreLintWithReps IM.empty

coreLintWithReps :: IntMap RuntimeRep -> CoreExpr -> Either String ()
coreLintWithReps varReps = lintExprWithReps varReps IS.empty IM.empty JoinPure

lintAll :: forall a. (a -> Either String ()) -> [a] -> Either String ()
lintAll f xs =
  case xs of
    [] -> Right ()
    x : rest ->
      case f x of
        Left err -> Left err
        Right () -> lintAll f rest

dropJoinIds :: [XName] -> IntSet -> IntMap (JoinKind, [RuntimeRep]) -> (IntSet, IntMap (JoinKind, [RuntimeRep]))
dropJoinIds names allJ activeJ =
  L.foldlStrict
    ( \(a, act) n ->
        let k = X.nameId n in (IS.delete k a, IM.delete k act)
    )
    (allJ, activeJ)
    names

bindParamReps :: [(RuntimeRep, XName)] -> IntMap RuntimeRep -> IntMap RuntimeRep
bindParamReps params varReps =
  L.foldlStrict
    (\m (rep, n) -> IM.insert (X.nameId n) rep m)
    varReps
    params

bindPtrReps :: [XName] -> IntMap RuntimeRep -> IntMap RuntimeRep
bindPtrReps names varReps =
  L.foldlStrict (\m n -> IM.insert (X.nameId n) RepPtr m) varReps names

checkJumpArgRep :: IntMap RuntimeRep -> RuntimeRep -> CoreExpr -> Either String ()
checkJumpArgRep varReps expected arg =
  case expected of
    RepPtr -> Right ()
    RepInt ->
      case arg of
        CDouble _ -> Left "CoreLint: RepInt jump argument cannot be CDouble"
        CBool _ -> Left "CoreLint: RepInt jump argument cannot be CBool"
        CString _ -> Left "CoreLint: RepInt jump argument cannot be CString"
        CLam _ _ _ -> Left "CoreLint: RepInt jump argument cannot be CLam"
        CCon _ -> Left "CoreLint: RepInt jump argument cannot be CCon"
        CVar n ->
          case IM.lookup (X.nameId n) varReps of
            Just RepDouble -> Left ("CoreLint: RepDouble binder passed to RepInt jump slot: " ++ showInt (X.nameId n))
            Just RepBool -> Left ("CoreLint: RepBool binder passed to RepInt jump slot: " ++ showInt (X.nameId n))
            _ -> Right ()
        _ -> Right ()
    RepDouble ->
      case arg of
        CInt _ -> Left "CoreLint: RepDouble jump argument cannot be CInt"
        CBool _ -> Left "CoreLint: RepDouble jump argument cannot be CBool"
        CString _ -> Left "CoreLint: RepDouble jump argument cannot be CString"
        CLam _ _ _ -> Left "CoreLint: RepDouble jump argument cannot be CLam"
        CCon _ -> Left "CoreLint: RepDouble jump argument cannot be CCon"
        CVar n ->
          case IM.lookup (X.nameId n) varReps of
            Just RepInt -> Left ("CoreLint: RepInt binder passed to RepDouble jump slot: " ++ showInt (X.nameId n))
            Just RepBool -> Left ("CoreLint: RepBool binder passed to RepDouble jump slot: " ++ showInt (X.nameId n))
            _ -> Right ()
        _ -> Right ()
    RepBool ->
      case arg of
        CInt _ -> Left "CoreLint: RepBool jump argument cannot be CInt"
        CDouble _ -> Left "CoreLint: RepBool jump argument cannot be CDouble"
        CString _ -> Left "CoreLint: RepBool jump argument cannot be CString"
        CLam _ _ _ -> Left "CoreLint: RepBool jump argument cannot be CLam"
        CCon _ -> Left "CoreLint: RepBool jump argument cannot be CCon"
        CVar n ->
          case IM.lookup (X.nameId n) varReps of
            Just RepInt -> Left ("CoreLint: RepInt binder passed to RepBool jump slot: " ++ showInt (X.nameId n))
            Just RepDouble -> Left ("CoreLint: RepDouble binder passed to RepBool jump slot: " ++ showInt (X.nameId n))
            _ -> Right ()
        _ -> Right ()

lintExprWithReps :: IntMap RuntimeRep -> IntSet -> IntMap (JoinKind, [RuntimeRep]) -> JoinKind -> CoreExpr -> Either String ()
lintExprWithReps varReps allJ activeJ ctx expr =
  case expr of
    CVar n ->
      if IS.member (X.nameId n) allJ
        then Left ("CoreLint: escaping join point " ++ showInt (X.nameId n))
        else Right ()
    CInt _ -> Right ()
    CDouble _ -> Right ()
    CBool _ -> Right ()
    CString _ -> Right ()
    CPrim _ -> Right ()
    CCon _ -> Right ()
    CHole _ -> Right ()
    CLam p pRep body ->
      let k = X.nameId p
       in lintExprWithReps (IM.insert k pRep varReps) (IS.delete k allJ) IM.empty JoinPure body
    CJump j args ->
      case lintAll (lintExprWithReps varReps allJ IM.empty JoinPure) args of
        Left err -> Left err
        Right () ->
          case IM.lookup (X.nameId j) activeJ of
            Nothing ->
              if IS.member (X.nameId j) allJ
                then Left ("CoreLint: non-tail jump to join point " ++ showInt (X.nameId j))
                else Left ("CoreLint: unbound join point " ++ showInt (X.nameId j))
            Just (jKind, reps) ->
              if L.not (eqJoinKind jKind ctx)
                then Left ("CoreLint: join kind mismatch at jump " ++ showInt (X.nameId j))
                else
                  if L.length args /= L.length reps
                    then Left ("CoreLint: unsaturated or oversaturated jump " ++ showInt (X.nameId j))
                    else lintAll (\(rep, a) -> checkJumpArgRep varReps rep a) (L.zip reps args)
    CLet n rep rhs body ->
      case lintExprWithReps varReps allJ IM.empty JoinPure rhs of
        Left err -> Left err
        Right () ->
          let k = X.nameId n
           in lintExprWithReps (IM.insert k rep varReps) (IS.delete k allJ) (IM.delete k activeJ) ctx body
    CLetRec defs body ->
      let names = L.map (\(n, _, _) -> n) defs
          varReps' = L.foldlStrict (\m (n, rep, _) -> IM.insert (X.nameId n) rep m) varReps defs
       in case dropJoinIds names allJ activeJ of
            (allJ', activeJ') ->
              case lintAll (\(_, _, rhs) -> lintExprWithReps varReps' allJ' IM.empty JoinPure rhs) defs of
                Left err -> Left err
                Right () -> lintExprWithReps varReps' allJ' activeJ' ctx body
    CJoin kind j params rhs body ->
      let canEnter = eqJoinKind kind ctx
          reps = L.map L.fst params
          pNames = L.map L.snd params
          jid = X.nameId j
          allWithJ = IS.insert jid allJ
          bodyActive = IM.insert jid (kind, reps) activeJ
          rhsReps = bindParamReps params varReps
       in if L.not canEnter
            then Left ("CoreLint: invalid join context for " ++ showInt jid)
            else case dropJoinIds pNames allJ activeJ of
              (rhsAll, rhsActive) ->
                case lintExprWithReps rhsReps rhsAll rhsActive kind rhs of
                  Left err -> Left err
                  Right () -> lintExprWithReps varReps allWithJ bodyActive kind body
    CJoinRec kind defs body ->
      let canEnter = eqJoinKind kind ctx
          allWithJoins = L.foldlStrict (\s (j, _, _) -> IS.insert (X.nameId j) s) allJ defs
          activeWithJoins =
            L.foldlStrict
              (\m (j, ps, _) -> IM.insert (X.nameId j) (kind, L.map L.fst ps) m)
              activeJ
              defs
          lintDef (_, ps, rhs) =
            case dropJoinIds (L.map L.snd ps) allWithJoins activeWithJoins of
              (rAll, rAct) -> lintExprWithReps (bindParamReps ps varReps) rAll rAct kind rhs
       in if L.not canEnter
            then Left "CoreLint: invalid joinrec context"
            else case lintAll lintDef defs of
              Left err -> Left err
              Right () -> lintExprWithReps varReps allWithJoins activeWithJoins kind body
    CCase scrut mb _ alts ->
      case lintExprWithReps varReps allJ IM.empty JoinPure scrut of
        Left err -> Left err
        Right () ->
          let baseDrops = case mb of Nothing -> []; Just n -> [n]
              lintAlt (CoreAlt pat armBody) =
                let bound = L.append baseDrops (X.patternNames pat)
                    altReps = bindPtrReps bound varReps
                 in case dropJoinIds bound allJ activeJ of
                      (aAll, aAct) -> lintExprWithReps altReps aAll aAct ctx armBody
           in lintAll lintAlt alts
    CApp _ _ ->
      case applications expr of
        (CPrim PIfThenElse, [cond, yes, no]) ->
          case lintExprWithReps varReps allJ IM.empty JoinPure cond of
            Left err -> Left err
            Right () ->
              case lintExprWithReps varReps allJ activeJ ctx yes of
                Left err -> Left err
                Right () -> lintExprWithReps varReps allJ activeJ ctx no
        (CPrim PRunST, [act]) ->
          lintExprWithReps varReps allJ IM.empty JoinST act
        (CPrim PSTBind, [act, CLam x xRep next]) ->
          if eqJoinKind ctx JoinST
            then case lintExprWithReps varReps allJ IM.empty JoinST act of
              Left err -> Left err
              Right () ->
                let k = X.nameId x
                 in lintExprWithReps (IM.insert k xRep varReps) (IS.delete k allJ) (IM.delete k activeJ) JoinST next
            else lintAll (lintExprWithReps varReps allJ IM.empty JoinPure) [act, CLam x xRep next]
        (CPrim PIOBind, [act, CLam x xRep next]) ->
          case lintExprWithReps varReps allJ IM.empty JoinPure act of
            Left err -> Left err
            Right () ->
              let k = X.nameId x
                  nextActive =
                    if eqJoinKind ctx JoinIO && isDirectIOAction act
                      then IM.delete k activeJ
                      else IM.empty
               in lintExprWithReps (IM.insert k xRep varReps) (IS.delete k allJ) nextActive JoinIO next
        (fn, args) -> lintAll (lintExprWithReps varReps allJ IM.empty JoinPure) (fn : args)

-- Direct-executable IO actions supported inline inside JoinIO without re-entering mlf_run.
isDirectIOPrimitive :: Primitive -> Int -> Bool
isDirectIOPrimitive p arity =
  case p of
    PIOReturn -> arity == 1
    PReadByteArray -> arity == 2
    PWriteByteArray -> arity == 3
    PLengthByteArray -> arity == 1
    PReadIntArray -> arity == 2
    PWriteIntArray -> arity == 3
    PLengthIntArray -> arity == 1
    PReadDoubleArray -> arity == 2
    PWriteDoubleArray -> arity == 3
    PLengthDoubleArray -> arity == 1
    PNewByteArray -> arity == 2
    PNewIntArray -> arity == 2
    PNewDoubleArray -> arity == 2
    PByteArrayFromString -> arity == 1
    PPutBytes -> arity == 3
    PGetByteLine -> arity == 0
    PNewIntTable -> arity == 0
    PReadIntTable -> arity == 2
    PWriteIntTable -> arity == 3
    _ -> P.isByteIOPrimitive p && arity == P.primitiveArity p

isDirectIOAction :: CoreExpr -> Bool
isDirectIOAction expr =
  case expr of
    CLet _ _ _ body -> isDirectIOAction body
    CLetRec _ body -> isDirectIOAction body
    CCase _ _ _ alts -> L.all (\(CoreAlt _ b) -> isDirectIOAction b) alts
    CApp _ _ ->
      case applications expr of
        (CPrim PIfThenElse, [_, y, n]) ->
          isDirectIOAction y && isDirectIOAction n
        (CPrim PIOBind, [act, CLam _ _ next]) ->
          isDirectIOAction act && isDirectIOAction next
        (CPrim p, args) -> isDirectIOPrimitive p (L.length args)
        _ -> False
    CPrim p -> isDirectIOPrimitive p 0
    _ -> False

-- Two-mode Direct-IO classification (pure CoreExpr, ZERO XType).
-- DirectIOVal: every returning path executes direct-IO primitives / DirectIOVal
--   callees and returns the resulting value a (boxed via NATIVE_IO_VALUE).
--   Stack-safe: no non-tail recursion cycles and all tail cycles have equal
--   arity (musttail O(1) stack).
-- DirectIOAct: executes leading direct-IO steps inline and returns the tail
--   IO a action (CPS next, IOError, Catch, Async, file IO) to mlf_run's
--   NATIVE_IO trampoline without touching the IO exception stack.
data DirectIOMode = DirectIOVal | DirectIOAct

eqDirectIOMode :: DirectIOMode -> DirectIOMode -> Bool
eqDirectIOMode a b =
  case (a, b) of
    (DirectIOVal, DirectIOVal) -> True
    (DirectIOAct, DirectIOAct) -> True
    _ -> False

shadowIfTracked :: forall a. IntMap a -> IntSet -> XName -> IntSet
shadowIfTracked tracked sh name =
  let nid = X.nameId name
   in if IM.member nid tracked then IS.insert nid sh else sh

shadowPatIfTracked :: forall a. IntMap a -> IntSet -> Maybe XName -> XPattern -> IntSet
shadowPatIfTracked tracked sh0 mb pat =
  let sh1 = case mb of Nothing -> sh0; Just m -> shadowIfTracked tracked sh0 m
   in L.foldlStrict (shadowIfTracked tracked) sh1 (X.patternNames pat)

-- O(1)-stack iterative check whether expr is a pure Direct-IO value action
-- under the given DirectIO worker map (nameId -> (paramArity, mode)).
isDirectIOActionWith :: IntMap (Int, DirectIOMode) -> CoreExpr -> Bool
isDirectIOActionWith ioModes root =
  let go todo =
        case todo of
          [] -> True
          (sh, joins, expr) : rest ->
            case expr of
              CLet n _ _ body ->
                let sh' = shadowIfTracked ioModes sh n
                 in seq sh' (go ((sh', joins, body) : rest))
              CLetRec defs body ->
                let sh' = L.foldlStrict (\s (n, _, _) -> shadowIfTracked ioModes s n) sh defs
                 in seq sh' (go ((sh', joins, body) : rest))
              CJoin kind j params rhs body ->
                if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure
                  then
                    let joins' = IS.insert (X.nameId j) joins
                        shRhs = L.foldlStrict (\s (_, p) -> shadowIfTracked ioModes s p) sh params
                     in seq
                          joins'
                          ( seq
                              shRhs
                              (go ((shRhs, joins, rhs) : (sh, joins', body) : rest))
                          )
                  else False
              CJoinRec kind defs body ->
                if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure
                  then
                    let joins' = L.foldlStrict (\s (j, _, _) -> IS.insert (X.nameId j) s) joins defs
                        nextTodo =
                          L.foldlStrict
                            ( \w (_, params, rhs) ->
                                let shRhs = L.foldlStrict (\s (_, p) -> shadowIfTracked ioModes s p) sh params
                                 in seq shRhs ((shRhs, joins', rhs) : w)
                            )
                            ((sh, joins', body) : rest)
                            defs
                     in seq joins' (go nextTodo)
                  else False
              CJump j _ ->
                if IS.member (X.nameId j) joins then go rest else False
              CCase _ mb _ alts ->
                if L.null alts
                  then False
                  else
                    let nextTodo =
                          L.foldlStrict
                            ( \w (CoreAlt pat b) ->
                                let sh' = shadowPatIfTracked ioModes sh mb pat
                                 in seq sh' ((sh', joins, b) : w)
                            )
                            rest
                            alts
                     in go nextTodo
              CPrim p ->
                if isDirectIOPrimitive p 0 then go rest else False
              CApp _ _ ->
                case applications expr of
                  (CPrim PIfThenElse, [_, y, n]) ->
                    go ((sh, joins, y) : (sh, joins, n) : rest)
                  (CPrim PSeq, [_, next]) ->
                    go ((sh, joins, next) : rest)
                  (CPrim PIOBind, [act, CLam x _ next]) ->
                    let sh' = shadowIfTracked ioModes sh x
                     in seq sh' (go ((sh, IS.empty, act) : (sh', joins, next) : rest))
                  (CPrim p, args) ->
                    if isDirectIOPrimitive p (L.length args) then go rest else False
                  (CVar fn, args) ->
                    let fid = X.nameId fn
                     in if IS.member fid sh
                          then False
                          else case IM.lookup fid ioModes of
                            Just (arity, DirectIOVal) ->
                              if L.length args == arity then go rest else False
                            _ -> False
                  _ -> False
              _ -> False
   in go [(IS.empty, IS.empty, root)]

data ValSummary = ValSummary Bool Int IntSet IntSet

data ActSummary = ActSummary Bool IntSet

-- Primitives that definitely return a non-IO pure/ST value (never IO a).
isNonIOPrimitive :: Primitive -> Bool
isNonIOPrimitive p =
  case p of
    PAddInt -> True
    PSubInt -> True
    PMulInt -> True
    PQuotInt -> True
    PRemInt -> True
    PEqInt -> True
    PLtInt -> True
    PUnsignedLtInt -> True
    PAndInt -> True
    POrInt -> True
    PXorInt -> True
    PShiftLInt -> True
    PShiftRInt -> True
    PUnsignedShiftRInt -> True
    PCountLeadingZerosInt -> True
    PCountTrailingZerosInt -> True
    PPopCountInt -> True
    PAddDouble -> True
    PSubDouble -> True
    PMulDouble -> True
    PDivDouble -> True
    PSqrtDouble -> True
    PSinDouble -> True
    PCosDouble -> True
    PAtan2Double -> True
    PExpDouble -> True
    PGpuQuote -> True
    PEqDouble -> True
    PLtDouble -> True
    PIntToDouble -> True
    PFormatDouble -> True
    PReadDouble -> True
    PDoubleToBits -> True
    PDoubleFromBits -> True
    PShowInt -> True
    PReadInt -> True
    PConcatString -> True
    PEqString -> True
    PStringLength -> True
    PStringUtf8Length -> True
    PStringCodeAt -> True
    PStringSlice -> True
    PStringFromCode -> True
    PCompareString -> True
    PConcatStringList -> True
    PPackStringFields -> True
    PTextToChars -> True
    PTextFromChars -> True
    PCharCode -> True
    PCharFromCode -> True
    PIntToInteger -> True
    PIntegerToInt -> True
    PAddInteger -> True
    PSubInteger -> True
    PMulInteger -> True
    PQuotInteger -> True
    PRemInteger -> True
    PEqInteger -> True
    PLtInteger -> True
    PShowInteger -> True
    PReadInteger -> True
    PIntegerToDouble -> True
    PSTReturn -> True
    PSTBind -> True
    PNewSTArray -> True
    PReadSTArray -> True
    PWriteSTArray -> True
    PLengthSTArray -> True
    PFreezeSTArray -> True
    PIOErrorString -> True
    PEmptyCallStack -> True
    PPushCallStack -> True
    PPrettyCallStack -> True
    _ -> False

-- Analyze local workers into DirectIOVal / DirectIOAct purely from CoreExpr
-- (zero XType, strictly O(1) compile-time stack).
-- Each worker tuple is (nameId, paramArity, totalArity, functionBody).
analyzeDirectIOWorkers :: [(Int, Int, Int, CoreExpr)] -> IntMap DirectIOMode
analyzeDirectIOWorkers workers =
  let localArities =
        L.foldlStrict
          ( \m (wid, pArity, tArity, _) ->
              let next = IM.insert wid (pArity, tArity) m in seq next next
          )
          IM.empty
          workers
      trackedIds = IM.map (\_ -> ()) localArities
      -- Phase 1: single O(1)-stack walk per worker to build ValSummary.
      scanVal tArity root =
        let go concrete tDeps ntDeps todo =
              case todo of
                [] -> Just (ValSummary concrete tArity tDeps ntDeps)
                (inTail, sh, joins, expr) : rest ->
                  case expr of
                    CLet n _ _ body ->
                      let sh' = shadowIfTracked trackedIds sh n
                       in seq sh' (go concrete tDeps ntDeps ((inTail, sh', joins, body) : rest))
                    CLetRec defs body ->
                      let sh' = L.foldlStrict (\s (n, _, _) -> shadowIfTracked trackedIds s n) sh defs
                       in seq sh' (go concrete tDeps ntDeps ((inTail, sh', joins, body) : rest))
                    CJoin kind j params rhs body ->
                      if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure
                        then
                          let joins' = IS.insert (X.nameId j) joins
                              shRhs = L.foldlStrict (\s (_, p) -> shadowIfTracked trackedIds s p) sh params
                           in seq
                                joins'
                                ( seq
                                    shRhs
                                    ( go
                                        concrete
                                        tDeps
                                        ntDeps
                                        ((inTail, shRhs, joins, rhs) : (inTail, sh, joins', body) : rest)
                                    )
                                )
                        else Nothing
                    CJoinRec kind defs body ->
                      if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure
                        then
                          let joins' = L.foldlStrict (\s (j, _, _) -> IS.insert (X.nameId j) s) joins defs
                              nextTodo =
                                L.foldlStrict
                                  ( \w (_, params, rhs) ->
                                      let shRhs = L.foldlStrict (\s (_, p) -> shadowIfTracked trackedIds s p) sh params
                                       in seq shRhs ((inTail, shRhs, joins', rhs) : w)
                                  )
                                  ((inTail, sh, joins', body) : rest)
                                  defs
                           in seq joins' (go concrete tDeps ntDeps nextTodo)
                        else Nothing
                    CJump j _ ->
                      if IS.member (X.nameId j) joins then go concrete tDeps ntDeps rest else Nothing
                    CCase _ mb _ alts ->
                      if L.null alts
                        then Nothing
                        else
                          let nextTodo =
                                L.foldlStrict
                                  ( \w (CoreAlt pat b) ->
                                      let sh' = shadowPatIfTracked trackedIds sh mb pat
                                       in seq sh' ((inTail, sh', joins, b) : w)
                                  )
                                  rest
                                  alts
                           in go concrete tDeps ntDeps nextTodo
                    CPrim p ->
                      if isDirectIOPrimitive p 0 then go True tDeps ntDeps rest else Nothing
                    CApp _ _ ->
                      case applications expr of
                        (CPrim PIfThenElse, [_, y, n]) ->
                          go
                            concrete
                            tDeps
                            ntDeps
                            ((inTail, sh, joins, y) : (inTail, sh, joins, n) : rest)
                        (CPrim PSeq, [_, next]) ->
                          go concrete tDeps ntDeps ((inTail, sh, joins, next) : rest)
                        (CPrim PIOBind, [act, CLam x _ next]) ->
                          let sh' = shadowIfTracked trackedIds sh x
                           in seq
                                sh'
                                ( go
                                    concrete
                                    tDeps
                                    ntDeps
                                    ((False, sh, IS.empty, act) : (inTail, sh', joins, next) : rest)
                                )
                        (CPrim p, args) ->
                          if isDirectIOPrimitive p (L.length args)
                            then go True tDeps ntDeps rest
                            else Nothing
                        (CVar fn, args) ->
                          let fid = X.nameId fn; nArgs = L.length args
                           in if IS.member fid sh
                                then Nothing
                                else case IM.lookup fid localArities of
                                  Just (pArity, _) ->
                                    if nArgs == pArity
                                      then
                                        if inTail
                                          then
                                            let tDeps' = IS.insert fid tDeps
                                             in seq tDeps' (go concrete tDeps' ntDeps rest)
                                          else
                                            let ntDeps' = IS.insert fid ntDeps
                                             in seq ntDeps' (go concrete tDeps ntDeps' rest)
                                      else Nothing
                                  Nothing -> Nothing
                        _ -> Nothing
                    _ -> Nothing
         in go False IS.empty IS.empty [(True, IS.empty, IS.empty, root)]
      rawVals =
        L.foldlStrict
          ( \m (wid, _, tArity, body) ->
              case scanVal tArity body of
                Nothing -> m
                Just summary -> let next = IM.insert wid summary m in seq next next
          )
          IM.empty
          workers
      -- Closure filter: drop workers whose callees are no longer in live.
      closeVals live =
        let keep (ValSummary _ _ tDeps ntDeps) =
              L.all (\d -> IM.member d live) (IS.toList tDeps)
                && L.all (\d -> IM.member d live) (IS.toList ntDeps)
            next = IM.filter keep live
         in if IM.size next == IM.size live then live else closeVals next
      closedVals0 = closeVals rawVals
      -- Productivity filter: keep only workers that reach a concrete direct-IO primitive
      -- (excludes pure infinite loops `loop x = loop x`).
      prodFilter live =
        let seedProd =
              L.foldlStrict
                ( \s (wid, ValSummary concrete _ _ _) ->
                    if concrete then let next = IS.insert wid s in seq next next else s
                )
                IS.empty
                (IM.toList live)
            grow prod =
              let next =
                    L.foldlStrict
                      ( \s (wid, ValSummary _ _ tDeps ntDeps) ->
                          if IS.member wid s
                            then s
                            else
                              if L.any (\d -> IS.member d s) (IS.toList tDeps)
                                || L.any (\d -> IS.member d s) (IS.toList ntDeps)
                                then let s' = IS.insert wid s in seq s' s'
                                else s
                      )
                      prod
                      (IM.toList live)
               in if IS.size next == IS.size prod then prod else grow next
            good = grow seedProd
         in IM.filterWithKey (\wid _ -> IS.member wid good) live
      prodVals = closeVals (prodFilter closedVals0)
      -- Stack-safety filter (#184 O(1) C stack theorem):
      -- Drop any worker participating in a cycle with a non-tail call or unequal-arity
      -- tail call (it will be safely handled as DirectIOAct via mlf_run continuations).
      canReach live start target =
        let bfs seen queue =
              case queue of
                [] -> False
                cur : rest ->
                  if cur == target
                    then True
                    else
                      if IS.member cur seen
                        then bfs seen rest
                        else
                          let seen' = IS.insert cur seen
                           in case IM.lookup cur live of
                                Nothing -> seq seen' (bfs seen' rest)
                                Just (ValSummary _ _ tDeps ntDeps) ->
                                  let q1 = L.foldlStrict (\q d -> d : q) rest (IS.toList tDeps)
                                      q2 = L.foldlStrict (\q d -> d : q) q1 (IS.toList ntDeps)
                                   in seq seen' (bfs seen' q2)
         in bfs IS.empty [start]
      isStackUnsafe live wid (ValSummary _ tArity tDeps ntDeps) =
        let badNonTail = L.any (\d -> canReach live d wid) (IS.toList ntDeps)
            badTail =
              L.any
                ( \d ->
                    case IM.lookup d live of
                      Just (ValSummary _ dArity _ _) -> dArity /= tArity && canReach live d wid
                      Nothing -> False
                )
                (IS.toList tDeps)
         in badNonTail || badTail
      stackSafeFilter live =
        let next = IM.filterWithKey (\wid s -> L.not (isStackUnsafe live wid s)) live
         in if IM.size next == IM.size live
              then live
              else stackSafeFilter (closeVals (prodFilter next))
      liveVals = stackSafeFilter prodVals
      -- Local DirectIOVal map for Phase 2 (DirectIOAct).
      localValModes =
        IM.mapWithKey
          ( \wid _ ->
              case IM.lookup wid localArities of
                Just (pArity, _) -> (pArity, DirectIOVal)
                Nothing -> (0, DirectIOVal)
          )
          liveVals
      -- Phase 2: single O(1)-stack walk per remaining worker for DirectIOAct.
      scanAct root =
        let go hasDirect actDeps todo =
              case todo of
                [] -> Just (ActSummary hasDirect actDeps)
                (sh, joins, expr) : rest ->
                  case expr of
                    CInt _ -> Nothing
                    CDouble _ -> Nothing
                    CBool _ -> Nothing
                    CString _ -> Nothing
                    CCon _ -> Nothing
                    CLam _ _ _ -> Nothing
                    CHole _ -> Nothing
                    CLet n _ _ body ->
                      let sh' = shadowIfTracked trackedIds sh n
                       in seq sh' (go hasDirect actDeps ((sh', joins, body) : rest))
                    CLetRec defs body ->
                      let sh' = L.foldlStrict (\s (n, _, _) -> shadowIfTracked trackedIds s n) sh defs
                       in seq sh' (go hasDirect actDeps ((sh', joins, body) : rest))
                    CJoin kind j params rhs body ->
                      if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure
                        then
                          let hasDirect' = hasDirect || eqJoinKind kind JoinIO
                              joins' = IS.insert (X.nameId j) joins
                              shRhs = L.foldlStrict (\s (_, p) -> shadowIfTracked trackedIds s p) sh params
                           in seq
                                hasDirect'
                                ( seq
                                    joins'
                                    ( seq
                                        shRhs
                                        ( go
                                            hasDirect'
                                            actDeps
                                            ((shRhs, joins, rhs) : (sh, joins', body) : rest)
                                        )
                                    )
                                )
                        else Nothing
                    CJoinRec kind defs body ->
                      if eqJoinKind kind JoinIO || eqJoinKind kind JoinPure
                        then
                          let hasDirect' = hasDirect || eqJoinKind kind JoinIO
                              joins' = L.foldlStrict (\s (j, _, _) -> IS.insert (X.nameId j) s) joins defs
                              nextTodo =
                                L.foldlStrict
                                  ( \w (_, params, rhs) ->
                                      let shRhs = L.foldlStrict (\s (_, p) -> shadowIfTracked trackedIds s p) sh params
                                       in seq shRhs ((shRhs, joins', rhs) : w)
                                  )
                                  ((sh, joins', body) : rest)
                                  defs
                           in seq hasDirect' (seq joins' (go hasDirect' actDeps nextTodo))
                        else Nothing
                    CJump j _ ->
                      if IS.member (X.nameId j) joins then go hasDirect actDeps rest else Nothing
                    CCase _ mb _ alts ->
                      if L.null alts
                        then Nothing
                        else
                          let nextTodo =
                                L.foldlStrict
                                  ( \w (CoreAlt pat b) ->
                                      let sh' = shadowPatIfTracked trackedIds sh mb pat
                                       in seq sh' ((sh', joins, b) : w)
                                  )
                                  rest
                                  alts
                           in go hasDirect actDeps nextTodo
                    CPrim p ->
                      if isNonIOPrimitive p
                        then Nothing
                        else
                          if isDirectIOPrimitive p 0
                            then go True actDeps rest
                            else go hasDirect actDeps rest
                    CVar _ ->
                      -- Opaque IO variable tail (e.g., passed-in IO action).
                      go hasDirect actDeps rest
                    CApp _ _ ->
                      case applications expr of
                        (CCon _, _) -> Nothing
                        (CInt _, _) -> Nothing
                        (CDouble _, _) -> Nothing
                        (CBool _, _) -> Nothing
                        (CString _, _) -> Nothing
                        (CPrim PIfThenElse, [_, y, n]) ->
                          go hasDirect actDeps ((sh, joins, y) : (sh, joins, n) : rest)
                        (CPrim PSeq, [_, next]) ->
                          go hasDirect actDeps ((sh, joins, next) : rest)
                        (CPrim PIOBind, [act, CLam x _ next]) ->
                          if isDirectIOActionWith localValModes act
                            then
                              let sh' = shadowIfTracked trackedIds sh x
                               in seq sh' (go True actDeps ((sh', joins, next) : rest))
                            else
                              -- Non-direct LHS blocks leading inline execution; valid IO tail
                              -- (handed to mlf_run via emitIOBindCore), do not count as direct step.
                              go hasDirect actDeps rest
                        (CPrim PIOReturn, [_]) ->
                          go hasDirect actDeps rest
                        (CPrim p, args) ->
                          if isNonIOPrimitive p
                            then Nothing
                            else
                              if isDirectIOPrimitive p (L.length args)
                                then go True actDeps rest
                                else go hasDirect actDeps rest
                        (CVar fn, args) ->
                          let fid = X.nameId fn; nArgs = L.length args
                           in if IS.member fid sh
                                then go hasDirect actDeps rest
                                else case IM.lookup fid localValModes of
                                  Just (pArity, _) ->
                                    if nArgs == pArity
                                      then go True actDeps rest
                                      else go hasDirect actDeps rest
                                  Nothing ->
                                    case IM.lookup fid localArities of
                                      Just (pArity, _) ->
                                        if nArgs == pArity
                                          then
                                            let actDeps' = IS.insert fid actDeps
                                             in seq actDeps' (go hasDirect actDeps' rest)
                                          else go hasDirect actDeps rest
                                      Nothing -> go hasDirect actDeps rest
                        _ -> go hasDirect actDeps rest
         in go False IS.empty [(IS.empty, IS.empty, root)]
      rawActs =
        L.foldlStrict
          ( \m (wid, _, _, body) ->
              if IM.member wid liveVals
                then m
                else case scanAct body of
                  Nothing -> m
                  Just summary -> let next = IM.insert wid summary m in seq next next
          )
          IM.empty
          workers
      seedActs =
        L.foldlStrict
          ( \s (wid, ActSummary hasDirect _) ->
              if hasDirect then let next = IS.insert wid s in seq next next else s
          )
          IS.empty
          (IM.toList rawActs)
      growActs live =
        let next =
              L.foldlStrict
                ( \s (wid, ActSummary _ actDeps) ->
                    if IS.member wid s
                      then s
                      else
                        if L.any (\d -> IS.member d s) (IS.toList actDeps)
                          then let s' = IS.insert wid s in seq s' s'
                          else s
                )
                live
                (IM.toList rawActs)
         in if IS.size next == IS.size live then live else growActs next
      liveActs = growActs seedActs
      valModes = IM.map (\_ -> DirectIOVal) liveVals
      actModes =
        L.foldlStrict
          (\m wid -> let next = IM.insert wid DirectIOAct m in seq next next)
          IM.empty
          (IS.toList liveActs)
   in IM.union valModes actModes

containsDirectIOBind :: CoreExpr -> Bool
containsDirectIOBind expr =
  case expr of
    CApp (CApp (CPrim PIOBind) act) (CLam _ _ next) ->
      isDirectIOAction act || containsDirectIOBind next
    CApp fn arg -> containsDirectIOBind fn || containsDirectIOBind arg
    CLam _ _ body -> containsDirectIOBind body
    CLet _ _ rhs body -> containsDirectIOBind rhs || containsDirectIOBind body
    CLetRec defs body -> L.any (\(_, _, rhs) -> containsDirectIOBind rhs) defs || containsDirectIOBind body
    CJoin _ _ _ rhs body -> containsDirectIOBind rhs || containsDirectIOBind body
    CJoinRec _ defs body -> L.any (\(_, _, rhs) -> containsDirectIOBind rhs) defs || containsDirectIOBind body
    CJump _ args -> L.any containsDirectIOBind args
    CCase scrut _ _ alts -> containsDirectIOBind scrut || L.any (\(CoreAlt _ b) -> containsDirectIOBind b) alts
    _ -> False

patBindsId :: Int -> XPattern -> Bool
patBindsId target pat =
  case pat of
    XConstructorPattern _ fields ->
      L.any (\opt -> case opt of Just p -> X.nameId p == target; Nothing -> False) fields
    XDefaultPattern opt ->
      case opt of Just p -> X.nameId p == target; Nothing -> False

-- Bounded zero-allocation short-circuiting free-variable check for a single nameId.
-- Correctly handles shadowing for all CoreExpr binders (CLam, CLet, CLetRec,
-- CJoin, CJoinRec, CCase scrutinee binder & pattern binders).
-- Returns `(0, Nothing)` when `budget` is exhausted; callers MUST treat `Nothing`
-- conservatively (never as "does not occur").
occursFreeIdBounded :: Int -> Int -> CoreExpr -> (Int, Maybe Bool)
occursFreeIdBounded budget target expr =
  seq
    budget
    ( if budget <= 0
        then (0, Nothing)
        else
          let b1 = budget - 1
              goList b xs =
                seq
                  b
                  ( case xs of
                      [] -> (b, Just False)
                      x : rest ->
                        case occursFreeIdBounded b target x of
                          (b', Just False) -> goList b' rest
                          res -> res
                  )
              goDefs b ds =
                seq
                  b
                  ( case ds of
                      [] -> (b, Just False)
                      (_, _, rhs) : rest ->
                        case occursFreeIdBounded b target rhs of
                          (b', Just False) -> goDefs b' rest
                          res -> res
                  )
              goJoinDefs b ds =
                seq
                  b
                  ( case ds of
                      [] -> (b, Just False)
                      (_, ps, rhs) : rest ->
                        if L.any (\(_, p) -> X.nameId p == target) ps
                          then goJoinDefs b rest
                          else case occursFreeIdBounded b target rhs of
                            (b', Just False) -> goJoinDefs b' rest
                            res -> res
                  )
              goAlts b alts =
                seq
                  b
                  ( case alts of
                      [] -> (b, Just False)
                      CoreAlt pat arm : rest ->
                        if patBindsId target pat
                          then goAlts b rest
                          else case occursFreeIdBounded b target arm of
                            (b', Just False) -> goAlts b' rest
                            res -> res
                  )
           in seq
                b1
                ( case expr of
                    CVar n -> (b1, Just (X.nameId n == target))
                    CLam p _ body ->
                      if X.nameId p == target
                        then (b1, Just False)
                        else occursFreeIdBounded b1 target body
                    CApp fn arg ->
                      case occursFreeIdBounded b1 target fn of
                        (b2, Just False) -> occursFreeIdBounded b2 target arg
                        res -> res
                    CLet n _ rhs body ->
                      case occursFreeIdBounded b1 target rhs of
                        (b2, Just False) ->
                          if X.nameId n == target
                            then (b2, Just False)
                            else occursFreeIdBounded b2 target body
                        res -> res
                    CLetRec defs body ->
                      if L.any (\(n, _, _) -> X.nameId n == target) defs
                        then (b1, Just False)
                        else case goDefs b1 defs of
                          (b2, Just False) -> occursFreeIdBounded b2 target body
                          res -> res
                    CJoin _ j ps rhs body ->
                      let rhsRes =
                            if L.any (\(_, p) -> X.nameId p == target) ps
                              then (b1, Just False)
                              else occursFreeIdBounded b1 target rhs
                       in case rhsRes of
                            (b2, Just False) ->
                              if X.nameId j == target
                                then (b2, Just False)
                                else occursFreeIdBounded b2 target body
                            res -> res
                    CJoinRec _ defs body ->
                      if L.any (\(j, _, _) -> X.nameId j == target) defs
                        then (b1, Just False)
                        else case goJoinDefs b1 defs of
                          (b2, Just False) -> occursFreeIdBounded b2 target body
                          res -> res
                    CJump j args ->
                      if X.nameId j == target
                        then (b1, Just True)
                        else goList b1 args
                    CCase scrut mb _ alts ->
                      case occursFreeIdBounded b1 target scrut of
                        (b2, Just False) ->
                          case mb of
                            Just n ->
                              if X.nameId n == target
                                then (b2, Just False)
                                else goAlts b2 alts
                            Nothing -> goAlts b2 alts
                        res -> res
                    _ -> (b1, Just False)
                )
    )

-- Bounded zero-allocation single-pass tail-call checker for a single 0-arg JoinPure
-- candidate `nId`. Short-circuits immediately on the first non-tail occurrence or
-- when `budget` is exhausted (returning `Nothing` so the caller keeps the CLet).
checkTailCall0Bounded :: Int -> Int -> CoreExpr -> Maybe (Int, Int)
checkTailCall0Bounded budget0 nId expr =
  let checkFree b sub =
        case occursFreeIdBounded b nId sub of
          (b', Just False) -> Just b'
          _ -> Nothing
      checkFreeDefs b ds =
        seq
          b
          ( case ds of
              [] -> Just b
              (_, _, rhs) : rest ->
                case checkFree b rhs of
                  Nothing -> Nothing
                  Just b' -> checkFreeDefs b' rest
          )
      checkFreeList b xs =
        seq
          b
          ( case xs of
              [] -> Just b
              x : rest ->
                case checkFree b x of
                  Nothing -> Nothing
                  Just b' -> checkFreeList b' rest
          )
      goAlts b acc alts =
        seq
          b
          ( seq
              acc
              ( case alts of
                  [] -> Just (b, acc)
                  CoreAlt pat arm : rest ->
                    if patBindsId nId pat
                      then goAlts b acc rest
                      else case go b arm of
                        Nothing -> Nothing
                        Just (b', c) ->
                          let acc' = acc + c
                           in seq acc' (goAlts b' acc' rest)
              )
          )
      goJoinDefs b acc defs =
        seq
          b
          ( seq
              acc
              ( case defs of
                  [] -> Just (b, acc)
                  (_, ps, rhs) : rest ->
                    if L.any (\(_, p) -> X.nameId p == nId) ps
                      then goJoinDefs b acc rest
                      else case go b rhs of
                        Nothing -> Nothing
                        Just (b', c) ->
                          let acc' = acc + c
                           in seq acc' (goJoinDefs b' acc' rest)
              )
          )
      go b term =
        seq
          b
          ( if b <= 0
              then Nothing
              else
                let b1 = b - 1
                 in seq
                      b1
                      ( case term of
                          CVar n -> Just (b1, if X.nameId n == nId then 1 else 0)
                          CInt _ -> Just (b1, 0)
                          CDouble _ -> Just (b1, 0)
                          CBool _ -> Just (b1, 0)
                          CString _ -> Just (b1, 0)
                          CPrim _ -> Just (b1, 0)
                          CCon _ -> Just (b1, 0)
                          CHole _ -> Just (b1, 0)
                          CLam p _ body ->
                            if X.nameId p == nId
                              then Just (b1, 0)
                              else case checkFree b1 body of
                                Nothing -> Nothing
                                Just b2 -> Just (b2, 0)
                          CLet n _ rhs body ->
                            case checkFree b1 rhs of
                              Nothing -> Nothing
                              Just b2 ->
                                if X.nameId n == nId
                                  then Just (b2, 0)
                                  else go b2 body
                          CLetRec defs body ->
                            if L.any (\(n, _, _) -> X.nameId n == nId) defs
                              then Just (b1, 0)
                              else case checkFreeDefs b1 defs of
                                Nothing -> Nothing
                                Just b2 -> go b2 body
                          CJoin kind j ps rhs body ->
                            if L.not (eqJoinKind kind JoinPure)
                              then case checkFree b term of
                                Nothing -> Nothing
                                Just b2 -> Just (b2, 0)
                              else
                                let rhsRes =
                                      if L.any (\(_, p) -> X.nameId p == nId) ps
                                        then Just (b1, 0)
                                        else go b1 rhs
                                 in case rhsRes of
                                      Nothing -> Nothing
                                      Just (b2, c1) ->
                                        if X.nameId j == nId
                                          then Just (b2, c1)
                                          else case go b2 body of
                                            Nothing -> Nothing
                                            Just (b3, c2) -> let s = c1 + c2 in seq s (Just (b3, s))
                          CJoinRec kind defs body ->
                            if L.not (eqJoinKind kind JoinPure)
                              then case checkFree b term of
                                Nothing -> Nothing
                                Just b2 -> Just (b2, 0)
                              else
                                if L.any (\(j, _, _) -> X.nameId j == nId) defs
                                  then Just (b1, 0)
                                  else case go b1 body of
                                    Nothing -> Nothing
                                    Just (b2, c0) -> goJoinDefs b2 c0 defs
                          CJump j args ->
                            if X.nameId j == nId
                              then Nothing
                              else case checkFreeList b1 args of
                                Nothing -> Nothing
                                Just b2 -> Just (b2, 0)
                          CCase scrut mb _ alts ->
                            case checkFree b1 scrut of
                              Nothing -> Nothing
                              Just b2 ->
                                case mb of
                                  Just binder ->
                                    if X.nameId binder == nId
                                      then Just (b2, 0)
                                      else goAlts b2 0 alts
                                  Nothing -> goAlts b2 0 alts
                          CApp (CApp (CApp (CPrim PIfThenElse) cond) yes) no ->
                            case checkFree b1 cond of
                              Nothing -> Nothing
                              Just b2 ->
                                case go b2 yes of
                                  Nothing -> Nothing
                                  Just (b3, c1) ->
                                    case go b3 no of
                                      Nothing -> Nothing
                                      Just (b4, c2) -> let s = c1 + c2 in seq s (Just (b4, s))
                          CApp fn arg ->
                            case checkFree b1 fn of
                              Nothing -> Nothing
                              Just b2 ->
                                case checkFree b2 arg of
                                  Nothing -> Nothing
                                  Just b3 -> Just (b3, 0)
                      )
          )
   in go budget0 expr

-- Check if all occurrences of targets in expr are saturated tail calls under ctx.
-- Returns Nothing if any target escapes or is called non-tail/unsaturated;
-- otherwise Just count of tail calls found.
checkTailCalls :: JoinKind -> IntMap Int -> CoreExpr -> Maybe Int
checkTailCalls ctx targets expr =
  let disjoint m term = L.not (mentionsFree True (IM.keysSet m) term)
      disjointFrom = disjoint targets
      dropIds names m = L.foldlStrict (\acc n -> IM.delete (X.nameId n) acc) m names
      addCount a b =
        case (a, b) of
          (Just x, Just y) -> let s = x + y in seq s (Just s)
          _ -> Nothing
      go m term =
        if IM.null m
          then Just 0
          else case term of
            CVar n ->
              case IM.lookup (X.nameId n) m of
                Just arity -> if arity == 0 then Just 1 else Nothing
                Nothing -> Just 0
            CInt _ -> Just 0
            CDouble _ -> Just 0
            CBool _ -> Just 0
            CString _ -> Just 0
            CPrim _ -> Just 0
            CCon _ -> Just 0
            CHole _ -> Just 0
            CLam p _ body ->
              let m' = IM.delete (X.nameId p) m
               in if IM.null m'
                    then Just 0
                    else
                      if disjoint m' body
                        then Just 0
                        else Nothing
            CLet n _ rhs body ->
              if disjoint m rhs
                then go (IM.delete (X.nameId n) m) body
                else Nothing
            CLetRec defs body ->
              let m' = dropIds (L.map (\(n, _, _) -> n) defs) m
               in if L.all (\(_, _, rhs) -> disjoint m' rhs) defs
                    then go m' body
                    else Nothing
            CJoin kind j ps rhs body ->
              if L.not (eqJoinKind kind ctx)
                then
                  if disjointFrom term then Just 0 else Nothing
                else addCount (go (dropIds (L.map L.snd ps) m) rhs) (go (IM.delete (X.nameId j) m) body)
            CJoinRec kind defs body ->
              if L.not (eqJoinKind kind ctx)
                then
                  if disjointFrom term then Just 0 else Nothing
                else
                  let mBase = dropIds (L.map (\(j, _, _) -> j) defs) m
                      step acc (_, ps, rhs) = addCount acc (go (dropIds (L.map L.snd ps) mBase) rhs)
                   in L.foldlStrict step (go mBase body) defs
            CJump _ args ->
              if L.all (disjoint m) args
                then Just 0
                else Nothing
            CCase scrut mb _ alts ->
              if disjoint m scrut
                then
                  let m1 = case mb of Nothing -> m; Just n -> IM.delete (X.nameId n) m
                      step acc (CoreAlt pat b) = addCount acc (go (dropIds (X.patternNames pat) m1) b)
                   in L.foldlStrict step (Just 0) alts
                else Nothing
            CApp _ _ ->
              case applications term of
                (CVar n, args) ->
                  case IM.lookup (X.nameId n) m of
                    Just arity ->
                      if L.length args
                        == arity
                        && L.all (disjoint m) args
                        then Just 1
                        else Nothing
                    Nothing ->
                      if L.all (disjoint m) args
                        then Just 0
                        else Nothing
                (CPrim PIfThenElse, [cond, yes, no]) ->
                  if disjoint m cond
                    then addCount (go m yes) (go m no)
                    else Nothing
                (CPrim PSTBind, [act, CLam x _ next]) ->
                  if eqJoinKind ctx JoinST
                    && disjoint m act
                    then go (IM.delete (X.nameId x) m) next
                    else if disjointFrom term then Just 0 else Nothing
                (CPrim PIOBind, [act, CLam x _ next]) ->
                  if eqJoinKind ctx JoinIO
                    && isDirectIOAction act
                    && disjoint m act
                    then go (IM.delete (X.nameId x) m) next
                    else if disjointFrom term then Just 0 else Nothing
                _ ->
                  if disjoint m term
                    then Just 0
                    else Nothing
   in go targets expr

-- Rewrite verified tail calls to targets into CJump.
rewriteTailToJumps :: JoinKind -> IntSet -> CoreExpr -> CoreExpr
rewriteTailToJumps ctx targets expr =
  if IS.null targets
    then expr
    else
      let dropIds names s = L.foldlStrict (\acc n -> IS.delete (X.nameId n) acc) s names
          go s term =
            if IS.null s
              then term
              else case term of
                CVar n -> if IS.member (X.nameId n) s then CJump n [] else term
                CLet n rep rhs body -> CLet n rep rhs (go (IS.delete (X.nameId n) s) body)
                CLetRec defs body -> CLetRec defs (go (dropIds (L.map (\(n, _, _) -> n) defs) s) body)
                CJoin kind j ps rhs body ->
                  if eqJoinKind kind ctx
                    then CJoin kind j ps (go (dropIds (L.map L.snd ps) s) rhs) (go (IS.delete (X.nameId j) s) body)
                    else term
                CJoinRec kind defs body ->
                  if eqJoinKind kind ctx
                    then
                      let sBase = dropIds (L.map (\(j, _, _) -> j) defs) s
                       in CJoinRec
                            kind
                            (L.map (\(j, ps, rhs) -> (j, ps, go (dropIds (L.map L.snd ps) sBase) rhs)) defs)
                            (go sBase body)
                    else term
                CCase scrut mb resRep alts ->
                  let s1 = case mb of Nothing -> s; Just n -> IS.delete (X.nameId n) s
                   in CCase
                        scrut
                        mb
                        resRep
                        (L.map (\(CoreAlt pat b) -> CoreAlt pat (go (dropIds (X.patternNames pat) s1) b)) alts)
                CApp _ _ ->
                  case applications term of
                    (CVar n, args) ->
                      if IS.member (X.nameId n) s then CJump n args else term
                    (CPrim PIfThenElse, [cond, yes, no]) ->
                      CApp (CApp (CApp (CPrim PIfThenElse) cond) (go s yes)) (go s no)
                    (CPrim PSTBind, [act, CLam x xRep next]) ->
                      if eqJoinKind ctx JoinST
                        then CApp (CApp (CPrim PSTBind) act) (CLam x xRep (go (IS.delete (X.nameId x) s) next))
                        else term
                    (CPrim PIOBind, [act, CLam x xRep next]) ->
                      if eqJoinKind ctx JoinIO && isDirectIOAction act
                        then CApp (CApp (CPrim PIOBind) act) (CLam x xRep (go (IS.delete (X.nameId x) s) next))
                        else term
                    _ -> term
                _ -> term
       in go targets expr

-- Check if a CLetRec group of self-tail-recursive functions has exactly ONE
-- free occurrence in body, at a saturated call site (possibly non-tail or under
-- PRunST / CLam). Only after establishing uniqueness do we need to check
-- the intervening binders against the functions being moved.
data SinkResult = SinkNone | SinkOne (JoinKind, IntSet) | SinkInvalid

mergeSink :: SinkResult -> SinkResult -> SinkResult
mergeSink a b =
  case a of
    SinkInvalid -> SinkInvalid
    SinkNone -> b
    SinkOne _ -> case b of
      SinkNone -> a
      _ -> SinkInvalid

findUniqueCallSite :: IntMap Int -> IntSet -> JoinKind -> IntSet -> CoreExpr -> SinkResult
findUniqueCallSite tMap tSet curCtx shadowed expr =
  let dropNames ns m = L.foldlStrict (\acc n -> IM.delete (X.nameId n) acc) m ns
      addNames ns s = L.foldlStrict (\acc n -> IS.insert (X.nameId n) acc) s ns
      go m ctx shad term =
        if IM.null m
          then SinkNone
          else case term of
            CVar n -> if IM.member (X.nameId n) m then SinkInvalid else SinkNone
            CInt _ -> SinkNone
            CDouble _ -> SinkNone
            CBool _ -> SinkNone
            CString _ -> SinkNone
            CPrim _ -> SinkNone
            CCon _ -> SinkNone
            CHole _ -> SinkNone
            CLam p _ body ->
              go (IM.delete (X.nameId p) m) JoinPure (IS.insert (X.nameId p) shad) body
            CLet n _ rhs body ->
              mergeSink (go m JoinPure shad rhs) (go (IM.delete (X.nameId n) m) ctx (IS.insert (X.nameId n) shad) body)
            CLetRec ds body ->
              let ns = L.map (\(n, _, _) -> n) ds
                  m' = dropNames ns m
                  shad' = addNames ns shad
                  rRes = L.foldlStrict (\acc (_, _, r) -> mergeSink acc (go m' JoinPure shad' r)) SinkNone ds
               in mergeSink rRes (go m' ctx shad' body)
            CJoin k j ps rhs body ->
              let pNames = L.map L.snd ps
               in mergeSink
                    (go (dropNames pNames m) k (addNames pNames shad) rhs)
                    (go (IM.delete (X.nameId j) m) ctx (IS.insert (X.nameId j) shad) body)
            CJoinRec k ds body ->
              let jNames = L.map (\(j, _, _) -> j) ds
                  mBase = dropNames jNames m
                  shadBase = addNames jNames shad
                  rRes =
                    L.foldlStrict
                      ( \acc (_, ps, r) ->
                          let pNames = L.map L.snd ps
                           in mergeSink acc (go (dropNames pNames mBase) k (addNames pNames shadBase) r)
                      )
                      SinkNone
                      ds
               in mergeSink rRes (go mBase ctx shadBase body)
            CJump _ args ->
              L.foldlStrict (\acc a -> mergeSink acc (go m JoinPure shad a)) SinkNone args
            CCase scrut mb _ alts ->
              let sRes = go m JoinPure shad scrut
                  m1 = case mb of Nothing -> m; Just n -> IM.delete (X.nameId n) m
                  shad1 = case mb of Nothing -> shad; Just n -> IS.insert (X.nameId n) shad
                  step acc (CoreAlt pat b) =
                    let pns = X.patternNames pat
                     in mergeSink acc (go (dropNames pns m1) ctx (addNames pns shad1) b)
               in L.foldlStrict step sRes alts
            CApp _ _ ->
              case applications term of
                (CVar n, args) ->
                  case IM.lookup (X.nameId n) m of
                    Just arity ->
                      if L.length args
                        == arity
                        && L.all (\a -> L.not (mentionsFree True tSet a)) args
                        then SinkOne (ctx, shad)
                        else SinkInvalid
                    Nothing ->
                      L.foldlStrict (\acc a -> mergeSink acc (go m JoinPure shad a)) SinkNone args
                (CPrim PRunST, [act]) ->
                  go m JoinST shad act
                (CPrim PIfThenElse, [cond, y, n]) ->
                  mergeSink
                    (go m JoinPure shad cond)
                    (mergeSink (go m ctx shad y) (go m ctx shad n))
                (CPrim PSTBind, [act, CLam x _ next]) ->
                  let stCtx = if eqJoinKind ctx JoinST then JoinST else JoinPure
                   in mergeSink
                        (go m stCtx shad act)
                        (go (IM.delete (X.nameId x) m) stCtx (IS.insert (X.nameId x) shad) next)
                (CPrim PIOBind, [act, CLam x _ next]) ->
                  mergeSink
                    (go m JoinPure shad act)
                    (go (IM.delete (X.nameId x) m) JoinIO (IS.insert (X.nameId x) shad) next)
                (fn, args) ->
                  L.foldlStrict (\acc a -> mergeSink acc (go m JoinPure shad a)) (go m JoinPure shad fn) args
   in go tMap curCtx shadowed expr

replaceUniqueCallSite :: IntSet -> (XName -> [CoreExpr] -> CoreExpr) -> CoreExpr -> CoreExpr
replaceUniqueCallSite tSet mkJoin expr =
  let dropNames ns s = L.foldlStrict (\acc n -> IS.delete (X.nameId n) acc) s ns
      go s term =
        if IS.null s
          then term
          else case term of
            CLam p rep body -> CLam p rep (go (IS.delete (X.nameId p) s) body)
            CLet n rep rhs body -> CLet n rep (go s rhs) (go (IS.delete (X.nameId n) s) body)
            CLetRec ds body ->
              let s' = dropNames (L.map (\(n, _, _) -> n) ds) s
               in CLetRec (L.map (\(n, rep, r) -> (n, rep, go s' r)) ds) (go s' body)
            CJoin k j ps rhs body ->
              CJoin k j ps (go (dropNames (L.map L.snd ps) s) rhs) (go (IS.delete (X.nameId j) s) body)
            CJoinRec k ds body ->
              let sBase = dropNames (L.map (\(j, _, _) -> j) ds) s
               in CJoinRec k (L.map (\(j, ps, r) -> (j, ps, go (dropNames (L.map L.snd ps) sBase) r)) ds) (go sBase body)
            CJump j args -> CJump j (L.map (go s) args)
            CCase scrut mb resRep alts ->
              let s1 = case mb of Nothing -> s; Just n -> IS.delete (X.nameId n) s
               in CCase
                    (go s scrut)
                    mb
                    resRep
                    (L.map (\(CoreAlt pat b) -> CoreAlt pat (go (dropNames (X.patternNames pat) s1) b)) alts)
            CApp _ _ ->
              case applications term of
                (CVar n, args) ->
                  if IS.member (X.nameId n) s
                    then mkJoin n args
                    else mkApp (CVar n) (L.map (go s) args)
                (fn, args) -> mkApp (go s fn) (L.map (go s) args)
            _ -> term
   in go tSet expr

worthContifyingZero :: CoreExpr -> Bool
worthContifyingZero expr =
  case expr of
    CVar _ -> False
    CInt _ -> False
    CDouble _ -> False
    CBool _ -> False
    CString _ -> False
    CPrim _ -> False
    CCon _ -> False
    CHole _ -> False
    CLam _ _ _ -> False
    _ -> True

-- O(1) bounded peek: a 0-arg CLet only benefits from contification when its
-- body actually reaches a control-flow branch within a bounded let spine.
hasTailBranch :: Int -> CoreExpr -> Bool
hasTailBranch fuel expr =
  if fuel <= 0
    then False
    else case expr of
      CCase _ _ _ _ -> True
      CJoin _ _ _ _ _ -> True
      CJoinRec _ _ _ -> True
      CLet _ _ _ body -> hasTailBranch (fuel - 1) body
      CLetRec _ body -> hasTailBranch (fuel - 1) body
      CApp (CApp (CApp (CPrim PIfThenElse) _) _) _ -> True
      _ -> False

-- Loop-safe single-branch CLet sinking (Wave 4C-2b-i):
-- Strictly sinks non-recursive pure CLets ONLY into a unique CCase arm or
-- PIfThenElse branch (never into CLam, CLetRec, CJoin, or CJoinRec), with
-- explicit capture-avoidance against case/pattern binders and O(N) time /
-- O(1) stack on arbitrarily deep CLet spines via iterative spine peeling.
sinkSingleBranchLets :: Bool -> IntSet -> CoreExpr -> CoreExpr
sinkSingleBranchLets insideFn protected expr =
  let hasNearbyBranch fuel term =
        if fuel <= 0
          then False
          else case term of
            CCase _ _ _ _ -> True
            CLet _ _ _ b -> hasNearbyBranch (fuel - 1) b
            CApp (CApp (CApp (CPrim PIfThenElse) _) _) _ -> True
            _ -> False
      patHasBinder pat =
        case pat of
          XConstructorPattern _ fields ->
            L.any (\opt -> case opt of Just _ -> True; Nothing -> False) fields
          XDefaultPattern opt ->
            case opt of Just _ -> True; Nothing -> False
      patIntersects set pat =
        case pat of
          XConstructorPattern _ fields ->
            L.any (\opt -> case opt of Just p -> IS.member (X.nameId p) set; Nothing -> False) fields
          XDefaultPattern opt ->
            case opt of Just p -> IS.member (X.nameId p) set; Nothing -> False
      trySink depth scanBudget nId mRhsFree n rep rhs term =
        if depth <= 0 || scanBudget <= 0
          then Nothing
          else case term of
            CCase scrut mb resRep alts ->
              if (case mb of Just b -> X.nameId b == nId; Nothing -> False)
                then Nothing
                else case occursFreeIdBounded scanBudget nId scrut of
                  (b1, Just False) ->
                    let findUnique idx b found xs =
                          seq
                            b
                            ( case xs of
                                [] -> Just (b, found)
                                CoreAlt pat arm : rest ->
                                  if patBindsId nId pat
                                    then findUnique (idx + 1) b found rest
                                    else case occursFreeIdBounded b nId arm of
                                      (_, Nothing) -> Nothing
                                      (b', Just False) -> findUnique (idx + 1) b' found rest
                                      (b', Just True) ->
                                        case found of
                                          Nothing -> findUnique (idx + 1) b' (Just idx) rest
                                          Just _ -> Nothing
                            )
                     in case findUnique 0 b1 Nothing alts of
                          Just (b2, Just targetIdx) ->
                            let updateAlts idx xs =
                                  case xs of
                                    [] -> Nothing
                                    CoreAlt pat arm : rest ->
                                      if idx == targetIdx
                                        then
                                          if (case mb of Just _ -> False; Nothing -> True) && L.not (patHasBinder pat)
                                            then
                                              let arm' = case trySink (depth - 1) b2 nId mRhsFree n rep rhs arm of
                                                    Just sunk -> sunk
                                                    Nothing -> CLet n rep rhs arm
                                               in Just (CoreAlt pat arm' : rest)
                                            else
                                              let rhsFree =
                                                    case mRhsFree of
                                                      Just s -> s
                                                      Nothing -> freeCoreIds IS.empty IS.empty rhs
                                               in if L.not (case mb of Just bName -> IS.member (X.nameId bName) rhsFree; Nothing -> False)
                                                    && L.not (patIntersects rhsFree pat)
                                                    then
                                                      let arm' = case trySink (depth - 1) b2 nId (Just rhsFree) n rep rhs arm of
                                                            Just sunk -> sunk
                                                            Nothing -> CLet n rep rhs arm
                                                       in Just (CoreAlt pat arm' : rest)
                                                    else Nothing
                                        else case updateAlts (idx + 1) rest of
                                          Just rest' -> Just (CoreAlt pat arm : rest')
                                          Nothing -> Nothing
                             in case updateAlts 0 alts of
                                  Just alts' -> Just (CCase scrut mb resRep alts')
                                  Nothing -> Nothing
                          _ -> Nothing
                  _ -> Nothing
            CLet b bRep bRhs bBody ->
              let bId = X.nameId b
               in if bId == nId
                    then Nothing
                    else case occursFreeIdBounded scanBudget nId bRhs of
                      (b1, Just False) ->
                        let safeB =
                              case mRhsFree of
                                Just s -> if IS.member bId s then Nothing else Just b1
                                Nothing ->
                                  case occursFreeIdBounded b1 bId rhs of
                                    (b2, Just False) -> Just b2
                                    _ -> Nothing
                         in case safeB of
                              Nothing -> Nothing
                              Just b2 ->
                                case trySink (depth - 1) b2 nId mRhsFree n rep rhs bBody of
                                  Just bBody' -> Just (CLet b bRep bRhs bBody')
                                  Nothing -> Nothing
                      _ -> Nothing
            CApp (CApp (CApp (CPrim PIfThenElse) cond) yes) no ->
              case occursFreeIdBounded scanBudget nId cond of
                (b1, Just False) ->
                  case occursFreeIdBounded b1 nId yes of
                    (b2, Just inYes) ->
                      case occursFreeIdBounded b2 nId no of
                        (b3, Just inNo) ->
                          if inYes && L.not inNo
                            then
                              let yes' = case trySink (depth - 1) b3 nId mRhsFree n rep rhs yes of
                                    Just sunk -> sunk
                                    Nothing -> CLet n rep rhs yes
                               in Just (CApp (CApp (CApp (CPrim PIfThenElse) cond) yes') no)
                            else
                              if inNo && L.not inYes
                                then
                                  let no' = case trySink (depth - 1) b3 nId mRhsFree n rep rhs no of
                                        Just sunk -> sunk
                                        Nothing -> CLet n rep rhs no
                                   in Just (CApp (CApp (CApp (CPrim PIfThenElse) cond) yes) no')
                                else Nothing
                        _ -> Nothing
                    _ -> Nothing
                _ -> Nothing
            _ -> Nothing
      peelLets acc term =
        seq
          acc
          ( case term of
              CLet n rep rhs body -> peelLets ((n, rep, rhs) : acc) body
              _ -> (acc, term)
          )
      rebuildLets budget xs acc =
        seq
          budget
          ( seq
              acc
              ( case xs of
                  [] -> acc
                  (n, rep, rhs) : rest ->
                    let nId = X.nameId n
                        rhs' = go True rhs
                        canAttempt =
                          budget
                            > 0
                            && worthContifyingZero rhs'
                            && hasNearbyBranch 4 acc
                            && L.not (IS.member nId protected)
                            && remainingCoreSize 1024 rhs'
                            >= 0
                     in if canAttempt
                          then case trySink 4 2048 nId Nothing n rep rhs' acc of
                            Just sunk -> rebuildLets (budget - 1) rest sunk
                            Nothing -> rebuildLets budget rest (CLet n rep rhs' acc)
                          else rebuildLets budget rest (CLet n rep rhs' acc)
              )
          )
      go inFn term =
        case term of
          CLam p rep body -> CLam p rep (go True body)
          CLet _ _ _ _ ->
            case peelLets [] term of
              (revLets, leaf) ->
                rebuildLets (if inFn then 32 else 0) revLets (go inFn leaf)
          CLetRec defs body ->
            CLetRec
              (L.map (\(n, rep, rhs) -> (n, rep, go True rhs)) defs)
              (go inFn body)
          CJoin kind j ps rhs body ->
            CJoin kind j ps (go True rhs) (go True body)
          CJoinRec kind defs body ->
            CJoinRec
              kind
              (L.map (\(j, ps, rhs) -> (j, ps, go True rhs)) defs)
              (go True body)
          CJump j args -> CJump j (L.map (go True) args)
          CCase scrut mb resRep alts ->
            CCase
              (go True scrut)
              mb
              resRep
              (L.map (\(CoreAlt pat b) -> CoreAlt pat (go inFn b)) alts)
          CApp fn arg -> CApp (go True fn) (go True arg)
          _ -> term
   in go insideFn expr

-- Contification: lift non-escaping tail-called local CLet/CLetRec into CJoin/CJoinRec.
-- Also sinks single-call-site self-tail-recursive CLetRec groups into their unique call site.
-- protected holds Native.hs kernel identities that must remain top-level workers in M1.
contifyCore :: Bool -> JoinKind -> IntSet -> CoreExpr -> CoreExpr
contifyCore insideFn ctx protected expr =
  let visit = contifyCore insideFn ctx protected
      visitNonTail = contifyCore True JoinPure protected
   in case expr of
        CLam p rep body -> CLam p rep (contifyCore True JoinPure protected body)
        CLet n rep rhs body ->
          if insideFn && L.not (IS.member (X.nameId n) protected)
            then case lambdasWithRep rhs of
              (ps@(_ : _), lamBody) ->
                let body' = visit body
                    tMap = IM.singleton (X.nameId n) (L.length ps)
                    tSet = IS.singleton (X.nameId n)
                 in case checkTailCalls ctx tMap body' of
                      Just count ->
                        if count == 0
                          then body'
                          else
                            CJoin
                              ctx
                              n
                              (L.map (\(p, pRep) -> (pRep, p)) ps)
                              (contifyCore True ctx protected lamBody)
                              (rewriteTailToJumps ctx tSet body')
                      Nothing ->
                        case lambdasWithRep body' of
                          (outerPs@(_ : _), outerBody) ->
                            let outerSet = IS.fromList (L.map (\(p, _) -> X.nameId p) outerPs)
                                rhsFree = freeCoreIds IS.empty IS.empty rhs
                             in if IS.null (IS.intersection outerSet rhsFree) && IS.notMember (X.nameId n) outerSet
                                  then mkLam outerPs (contifyCore True JoinPure protected (CLet n rep rhs outerBody))
                                  else CLet n rep (visitNonTail rhs) body'
                          _ -> CLet n rep (visitNonTail rhs) body'
              _ ->
                if eqJoinKind ctx JoinPure
                  && worthContifyingZero rhs
                  && hasTailBranch 8 body
                  then
                    let body' = visit body
                     in case checkTailCall0Bounded 4096 (X.nameId n) body' of
                          Just (_, count) ->
                            if count == 0
                              then body'
                              else
                                let bodyFits = remainingCoreSize 4096 body' >= 0
                                    rhsFits =
                                      remainingCoreSize 2048 rhs
                                        >= 0
                                        || (remainingCoreSize 256 body' >= 0 && remainingCoreSize 16384 rhs >= 0)
                                 in if bodyFits && rhsFits
                                      then
                                        CJoin
                                          JoinPure
                                          n
                                          []
                                          (contifyCore True JoinPure protected rhs)
                                          (rewriteTailToJumps JoinPure (IS.singleton (X.nameId n)) body')
                                      else CLet n rep (visitNonTail rhs) body'
                          Nothing -> CLet n rep (visitNonTail rhs) body'
                  else CLet n rep (visitNonTail rhs) (visit body)
            else CLet n rep (visitNonTail rhs) (visit body)
        CLetRec defs body ->
          let body' = visit body
              isNonEmptyLam rhs =
                case rhs of
                  CLam _ _ _ -> True
                  _ -> False
              allLams =
                L.not (L.null defs)
                  && L.null (L.drop 16 defs)
                  && L.all (\(n, _, rhs) -> L.not (IS.member (X.nameId n) protected) && isNonEmptyLam rhs) defs
              tryContify targetCtx =
                let pairs =
                      L.map
                        ( \(n, _, rhs) ->
                            case lambdasWithRep rhs of
                              (ps, b) -> (n, ps, contifyCore True targetCtx protected b)
                        )
                        defs
                    tMap = IM.fromList (L.map (\(n, ps, _) -> (X.nameId n, L.length ps)) pairs)
                    tSet = IS.fromList (L.map (\(n, _, _) -> X.nameId n) pairs)
                    bodyOk = checkTailCalls targetCtx tMap body'
                    defsOk = L.all (\(_, _, b) -> L.isJust (checkTailCalls targetCtx tMap b)) pairs
                 in case bodyOk of
                      Just count ->
                        if count > 0 && defsOk
                          then
                            Just
                              ( CJoinRec
                                  targetCtx
                                  ( L.map
                                      ( \(n, ps, b) ->
                                          (n, L.map (\(p, pRep) -> (pRep, p)) ps, rewriteTailToJumps targetCtx tSet b)
                                      )
                                      pairs
                                  )
                                  (rewriteTailToJumps targetCtx tSet body')
                              )
                          else Nothing
                      Nothing -> Nothing
              trySink () =
                let tMap =
                      IM.fromList
                        ( L.map
                            ( \(n, _, rhs) ->
                                case lambdasWithRep rhs of (ps, _) -> (X.nameId n, L.length ps)
                            )
                            defs
                        )
                    tSet = IS.fromList (L.map (\(n, _, _) -> X.nameId n) defs)
                 in case findUniqueCallSite tMap tSet ctx IS.empty body' of
                      SinkOne (siteCtx, shadowed) ->
                        let blocked = IS.difference shadowed tSet
                            unsafe = L.any (\(_, _, rhs) -> mentionsFree True blocked rhs) defs
                            tryAt targetCtx =
                              let pairs =
                                    L.map
                                      ( \(n, _, rhs) ->
                                          case lambdasWithRep rhs of
                                            (ps, b) -> (n, ps, contifyCore True targetCtx protected b)
                                      )
                                      defs
                                  defsOk = L.all (\(_, _, b) -> L.isJust (checkTailCalls targetCtx tMap b)) pairs
                               in if defsOk
                                    then
                                      let jDefs =
                                            L.map
                                              ( \(n, ps, b) ->
                                                  (n, L.map (\(p, pRep) -> (pRep, p)) ps, rewriteTailToJumps targetCtx tSet b)
                                              )
                                              pairs
                                       in Just (replaceUniqueCallSite tSet (\callee callArgs -> CJoinRec targetCtx jDefs (CJump callee callArgs)) body')
                                    else Nothing
                         in if unsafe then Nothing else tryAt siteCtx
                      _ -> Nothing
              tryPushUnderLam () =
                case lambdasWithRep body' of
                  (outerPs@(_ : _), outerBody) ->
                    let outerSet = IS.fromList (L.map (\(p, _) -> X.nameId p) outerPs)
                        tSet = IS.fromList (L.map (\(n, _, _) -> X.nameId n) defs)
                        captures = L.any (\(_, _, rhs) -> mentionsFree True outerSet rhs) defs
                     in if IS.null (IS.intersection outerSet tSet) && L.not captures
                          then Just (mkLam outerPs (contifyCore True JoinPure protected (CLetRec defs outerBody)))
                          else Nothing
                  _ -> Nothing
              fallback () =
                CLetRec (L.map (\(n, rep, rhs) -> (n, rep, visitNonTail rhs)) defs) body'
              trySinkOrPush () =
                case trySink () of
                  Just sunk -> sunk
                  Nothing ->
                    case tryPushUnderLam () of
                      Just pushed -> pushed
                      Nothing -> fallback ()
           in if insideFn && allLams
                then case tryContify ctx of
                  Just joined -> joined
                  Nothing -> trySinkOrPush ()
                else fallback ()
        CJoin kind j ps rhs body ->
          let innerCtx = kind
           in CJoin kind j ps (contifyCore True innerCtx protected rhs) (contifyCore True innerCtx protected body)
        CJoinRec kind defs body ->
          let innerCtx = kind
           in CJoinRec
                kind
                (L.map (\(j, ps, rhs) -> (j, ps, contifyCore True innerCtx protected rhs)) defs)
                (contifyCore True innerCtx protected body)
        CJump j args -> CJump j (L.map visitNonTail args)
        CCase scrut mb resRep alts ->
          CCase
            (visitNonTail scrut)
            mb
            resRep
            (L.map (\(CoreAlt pat b) -> CoreAlt pat (visit b)) alts)
        CApp _ _ ->
          case applications expr of
            (CPrim PIfThenElse, [cond, yes, no]) ->
              CApp (CApp (CApp (CPrim PIfThenElse) (visitNonTail cond)) (visit yes)) (visit no)
            (CPrim PRunST, [act]) ->
              CApp (CPrim PRunST) (contifyCore True JoinST protected act)
            (CPrim PSTBind, [act, CLam x xRep next]) ->
              if eqJoinKind ctx JoinST
                then
                  CApp
                    (CApp (CPrim PSTBind) (contifyCore True JoinST protected act))
                    (CLam x xRep (contifyCore True JoinST protected next))
                else CApp (CApp (CPrim PSTBind) (visitNonTail act)) (visitNonTail (CLam x xRep next))
            (CPrim PIOBind, [act, CLam x xRep next]) ->
              let wasDirect = eqJoinKind ctx JoinIO && isDirectIOAction act
                  act0 = contifyCore True JoinPure protected act
                  act' = if wasDirect && L.not (isDirectIOAction act0) then act else act0
                  next' = contifyCore True JoinIO protected next
               in CApp (CApp (CPrim PIOBind) act') (CLam x xRep next')
            (fn, args) ->
              let rebuilt = mkApp (visitNonTail fn) (L.map visitNonTail args)
               in case applications rebuilt of
                    (CPrim PRunST, [act']) ->
                      CApp (CPrim PRunST) (contifyCore True JoinST protected (eraseJoinsCore act'))
                    (CPrim PSTBind, [act', CLam x xRep next']) ->
                      if eqJoinKind ctx JoinST
                        then
                          CApp
                            (CApp (CPrim PSTBind) (contifyCore True JoinST protected (eraseJoinsCore act')))
                            (CLam x xRep (contifyCore True JoinST protected (eraseJoinsCore next')))
                        else rebuilt
                    (CPrim PIOBind, [act', CLam x xRep next']) ->
                      CApp
                        (CApp (CPrim PIOBind) act')
                        (CLam x xRep (contifyCore True JoinIO protected (eraseJoinsCore next')))
                    (CPrim PIfThenElse, [cond', yes', no']) ->
                      if eqJoinKind ctx JoinPure
                        then rebuilt
                        else
                          CApp
                            ( CApp
                                (CApp (CPrim PIfThenElse) cond')
                                (contifyCore True ctx protected (eraseJoinsCore yes'))
                            )
                            (contifyCore True ctx protected (eraseJoinsCore no'))
                    _ -> rebuilt
        _ -> expr

-- O(1)-stack check for PWriteSTArray (mirrors Bootstrap.LLVM.erasedHasWriteSTArray).
-- Used by optimizeCore so fallthrough join sharing stays 100% symmetric with
-- LLVM.hs cache keys when no write-barrier hints are active.
hasWriteSTArrayCore :: CoreExpr -> Bool
hasWriteSTArrayCore root =
  let go work =
        case work of
          [] -> False
          expr : rest ->
            case expr of
              CPrim PWriteSTArray -> True
              CLam _ _ body -> go (body : rest)
              CApp f arg -> go (f : arg : rest)
              CLet _ _ rhs body -> go (rhs : body : rest)
              CLetRec defs body ->
                go (L.foldr (\(_, _, rhs) w -> rhs : w) (body : rest) defs)
              CJoin _ _ _ rhs body -> go (rhs : body : rest)
              CJoinRec _ defs body ->
                go (L.foldr (\(_, _, rhs) w -> rhs : w) (body : rest) defs)
              CJump _ args -> go (L.append args rest)
              CCase scrut _ _ alts ->
                go (scrut : L.foldr (\(CoreAlt _ b) w -> b : w) rest alts)
              _ -> go rest
   in go [root]

-- Alpha-equivalence check for CoreExpr (used by shareFallthroughCore).
-- Compares double literals by IEEE bit pattern so -0.0 and +0.0 stay distinct.
-- When strictReps is False (unit has no PWriteSTArray), distinguish only
-- RepDouble vs non-RepDouble, matching LLVM.hs needsHintInputKey symmetry.
alphaEqCoreForSharing :: Bool -> CoreExpr -> CoreExpr -> Bool
alphaEqCoreForSharing strictReps left right =
  let sameRep r1 r2 =
        if strictReps
          then eqRuntimeRep r1 r2
          else eqRuntimeRep r1 RepDouble == eqRuntimeRep r2 RepDouble
      go depth envL envR a b =
        case (a, b) of
          (CVar x, CVar y) ->
            case (IM.lookup (X.nameId x) envL, IM.lookup (X.nameId y) envR) of
              (Just i, Just j) -> i == j
              (Nothing, Nothing) -> X.equalName x y
              _ -> False
          (CInt x, CInt y) -> x == y
          (CBool x, CBool y) -> x == y
          (CString x, CString y) -> eqString x y
          (CDouble x, CDouble y) -> doubleToBits x == doubleToBits y
          (CPrim p, CPrim q) -> P.primitiveCode p == P.primitiveCode q
          (CCon c, CCon d) -> eqString c d
          (CHole x, CHole y) -> x == y
          (CApp f1 a1, CApp f2 a2) ->
            go depth envL envR f1 f2 && go depth envL envR a1 a2
          (CLam x1 r1 b1, CLam x2 r2 b2) ->
            sameRep r1 r2
              && go (depth + 1) (IM.insert (X.nameId x1) depth envL) (IM.insert (X.nameId x2) depth envR) b1 b2
          (CLet x1 rep1 r1 b1, CLet x2 rep2 r2 b2) ->
            sameRep rep1 rep2
              && go depth envL envR r1 r2
              && go (depth + 1) (IM.insert (X.nameId x1) depth envL) (IM.insert (X.nameId x2) depth envR) b1 b2
          (CJump j1 as1, CJump j2 as2) ->
            L.length as1
              == L.length as2
              && ( case (IM.lookup (X.nameId j1) envL, IM.lookup (X.nameId j2) envR) of
                     (Just i, Just j) -> i == j
                     (Nothing, Nothing) -> X.equalName j1 j2
                     _ -> False
                 )
              && L.all (\(x, y) -> go depth envL envR x y) (L.zip as1 as2)
          (CCase s1 mb1 rep1 as1, CCase s2 mb2 rep2 as2) ->
            sameRep rep1 rep2
              && L.length as1
              == L.length as2
              && go depth envL envR s1 s2
              && case (mb1, mb2) of
                (Nothing, Nothing) ->
                  L.all (\(x, y) -> goAlt depth envL envR x y) (L.zip as1 as2)
                (Just n1, Just n2) ->
                  let d1 = depth + 1
                      eL1 = IM.insert (X.nameId n1) depth envL
                      eR1 = IM.insert (X.nameId n2) depth envR
                   in L.all (\(x, y) -> goAlt d1 eL1 eR1 x y) (L.zip as1 as2)
                _ -> False
          _ -> False
      bindOpt depth envL envR mx my k =
        case (mx, my) of
          (Nothing, Nothing) -> k depth envL envR
          (Just x, Just y) ->
            k (depth + 1) (IM.insert (X.nameId x) depth envL) (IM.insert (X.nameId y) depth envR)
          _ -> False
      bindOpts depth envL envR xs ys k =
        case (xs, ys) of
          ([], []) -> k depth envL envR
          (x : xr, y : yr) ->
            bindOpt depth envL envR x y (\d eL eR -> bindOpts d eL eR xr yr k)
          _ -> False
      goAlt depth envL envR (CoreAlt p1 b1) (CoreAlt p2 b2) =
        case (p1, p2) of
          (XConstructorPattern c1 fs1, XConstructorPattern c2 fs2) ->
            eqString c1 c2
              && L.length fs1
              == L.length fs2
              && bindOpts depth envL envR fs1 fs2 (\d eL eR -> go d eL eR b1 b2)
          (XDefaultPattern m1, XDefaultPattern m2) ->
            bindOpt depth envL envR m1 m2 (\d eL eR -> go d eL eR b1 b2)
          _ -> False
   in go 0 IM.empty IM.empty left right

alphaEqCore :: CoreExpr -> CoreExpr -> Bool
alphaEqCore = alphaEqCoreForSharing True

-- Freshen bound identities in a CoreExpr to preserve unique binders when cloning small arms.
freshenCore :: Int -> IntMap XName -> CoreExpr -> (Int, CoreExpr)
freshenCore seed ren expr =
  let lookupN r n = IM.findWithDefault n (X.nameId n) r
      bindN s r n =
        let n' = XName s (X.nameHint n); s1 = L.advanceIdentity s 1
         in seq s1 (s1, IM.insert (X.nameId n) n' r, n')
      bindMany s r ns =
        case ns of
          [] -> (s, r, [])
          n : rest ->
            case bindN s r n of
              (s1, r1, n') ->
                case bindMany s1 r1 rest of
                  (s2, r2, rest') -> (s2, r2, n' : rest')
      bindMaybe s r opt =
        case opt of
          Nothing -> (s, r, Nothing)
          Just n ->
            case bindN s r n of
              (s1, r1, n') -> (s1, r1, Just n')
      bindMaybes s r opts =
        case opts of
          [] -> (s, r, [])
          opt : rest ->
            case bindMaybe s r opt of
              (s1, r1, opt') ->
                case bindMaybes s1 r1 rest of
                  (s2, r2, rest') -> (s2, r2, opt' : rest')
      goList s r xs =
        case xs of
          [] -> (s, [])
          x : rest ->
            case freshenCore s r x of
              (s1, x') ->
                case goList s1 r rest of
                  (s2, rest') -> (s2, x' : rest')
   in case expr of
        CVar n -> (seed, CVar (lookupN ren n))
        CInt _ -> (seed, expr)
        CDouble _ -> (seed, expr)
        CBool _ -> (seed, expr)
        CString _ -> (seed, expr)
        CPrim _ -> (seed, expr)
        CCon _ -> (seed, expr)
        CHole _ -> (seed, expr)
        CLam p rep body ->
          case bindN seed ren p of
            (s1, r1, p') ->
              case freshenCore s1 r1 body of
                (s2, b') -> (s2, CLam p' rep b')
        CApp fn arg ->
          case freshenCore seed ren fn of
            (s1, fn') ->
              case freshenCore s1 ren arg of
                (s2, arg') -> (s2, CApp fn' arg')
        CLet n rep rhs body ->
          case freshenCore seed ren rhs of
            (s1, rhs') ->
              case bindN s1 ren n of
                (s2, r1, n') ->
                  case freshenCore s2 r1 body of
                    (s3, body') -> (s3, CLet n' rep rhs' body')
        CLetRec defs body ->
          case bindMany seed ren (L.map (\(n, _, _) -> n) defs) of
            (s1, r1, names') ->
              case goList s1 r1 (L.map (\(_, _, rhs) -> rhs) defs) of
                (s2, rhss') ->
                  case freshenCore s2 r1 body of
                    (s3, body') ->
                      let reps = L.map (\(_, rep, _) -> rep) defs
                          defs' = L.zipWith (\(n', rep) rhs' -> (n', rep, rhs')) (L.zip names' reps) rhss'
                       in (s3, CLetRec defs' body')
        CJoin kind j ps rhs body ->
          case bindMany seed ren (L.map L.snd ps) of
            (s1, rRhs, ps') ->
              case freshenCore s1 rRhs rhs of
                (s2, rhs') ->
                  case bindN s2 ren j of
                    (s3, rBody, j') ->
                      case freshenCore s3 rBody body of
                        (s4, body') -> (s4, CJoin kind j' (L.zip (L.map L.fst ps) ps') rhs' body')
        CJoinRec kind defs body ->
          case bindMany seed ren (L.map (\(j, _, _) -> j) defs) of
            (s1, rAll, js') ->
              let goDefs s ds =
                    case ds of
                      [] -> (s, [])
                      (j', ps, rhs) : rest ->
                        case bindMany s rAll (L.map L.snd ps) of
                          (s2, rRhs, ps') ->
                            case freshenCore s2 rRhs rhs of
                              (s3, rhs') ->
                                case goDefs s3 rest of
                                  (s4, rest') -> (s4, (j', L.zip (L.map L.fst ps) ps', rhs') : rest')
               in case goDefs s1 (L.zipWith (\j' (_, ps, rhs) -> (j', ps, rhs)) js' defs) of
                    (s2, defs') ->
                      case freshenCore s2 rAll body of
                        (s3, body') -> (s3, CJoinRec kind defs' body')
        CJump j args ->
          case goList seed ren args of
            (s1, args') -> (s1, CJump (lookupN ren j) args')
        CCase scrut mb resRep alts ->
          case freshenCore seed ren scrut of
            (s1, scrut') ->
              case bindMaybe s1 ren mb of
                (s2, r1, mb') ->
                  let goAlts s as =
                        case as of
                          [] -> (s, [])
                          CoreAlt pat b : rest ->
                            case pat of
                              XConstructorPattern c fs ->
                                case bindMaybes s r1 fs of
                                  (s3, r2, fs') ->
                                    case freshenCore s3 r2 b of
                                      (s4, b') ->
                                        case goAlts s4 rest of
                                          (s5, rest') -> (s5, CoreAlt (XConstructorPattern c fs') b' : rest')
                              XDefaultPattern opt ->
                                case bindMaybe s r1 opt of
                                  (s3, r2, opt') ->
                                    case freshenCore s3 r2 b of
                                      (s4, b') ->
                                        case goAlts s4 rest of
                                          (s5, rest') -> (s5, CoreAlt (XDefaultPattern opt') b' : rest')
                   in case goAlts s2 alts of
                        (s3, alts') -> (s3, CCase scrut' mb' resRep alts')

-- Known constructor selection on CoreAlt list.
selectKnownCore :: CoreExpr -> Maybe XName -> RuntimeRep -> [CoreAlt] -> Maybe CoreExpr
selectKnownCore scrut mb resRep alts =
  let bindOpt opt val body =
        case opt of Nothing -> body; Just n -> CLet n RepPtr val body
      wrapMb body = bindOpt mb scrut body
      matchCtor ctor args branches =
        case branches of
          [] -> Nothing
          CoreAlt pat body : rest ->
            case pat of
              XConstructorPattern c fields ->
                if eqString c ctor && L.length fields == L.length args
                  then Just (wrapMb (L.foldr (\(opt, val) acc -> bindOpt opt val acc) body (L.zip fields args)))
                  else matchCtor ctor args rest
              XDefaultPattern opt ->
                Just (wrapMb (bindOpt opt scrut body))
   in case scrut of
        CCon c -> matchCtor c [] alts
        CApp _ _ ->
          case applications scrut of
            (CCon c, args) -> matchCtor c args alts
            _ -> Nothing
        CLet _ _ _ _ -> case (mb, alts) of
          (Nothing, [CoreAlt pat@(XConstructorPattern _ fields) body]) ->
            -- Inlining a strict constructor yields let x = rhs in seq x ...
            -- ending in C x y. Keep every let and force, including discarded
            -- fields. Only the constructor itself disappears. Moving the arm
            -- under these lets must not capture its free names or field aliases.
            let sameVar a b = case (a, b) of
                  (CVar x, CVar y) -> eqXName x y
                  _ -> False
                walk seen forced remaining value = case remaining of
                  [] -> case applications value of
                    (CCon c, args) ->
                      if L.eqList sameVar (L.reverse forced) args
                        && L.not (L.any (\n -> IS.member (X.nameId n) seen) (X.patternNames pat))
                        && L.not (mentionsFree True seen body)
                        then matchCtor c args alts
                        else Nothing
                    _ -> Nothing
                  _ : rest -> case value of
                    CLet n rep rhs next -> case isSeqCore next of
                      Just (CVar v, tail) ->
                        if eqXName n v && L.not (IS.member (X.nameId n) seen)
                          then do
                            inner <- walk (IS.insert (X.nameId n) seen) (CVar v : forced) rest tail
                            Just (CLet n rep rhs (mkSeqCore resRep (CVar v) inner))
                          else Nothing
                      _ -> Nothing
                    _ -> Nothing
             in walk IS.empty [] fields scrut
          _ -> Nothing
        _ -> Nothing

-- Count jump occurrences to a specific join id inside a CoreExpr.
countJumps :: Int -> CoreExpr -> Int
countJumps jid expr =
  case expr of
    CJump j _ -> if X.nameId j == jid then 1 else 0
    CLet n _ _ body -> if X.nameId n == jid then 0 else countJumps jid body
    CLetRec defs body ->
      if L.any (\(n, _, _) -> X.nameId n == jid) defs then 0 else countJumps jid body
    CJoin _ j ps rhs body ->
      let inRhs = if L.any (\(_, p) -> X.nameId p == jid) ps then 0 else countJumps jid rhs
          inBody = if X.nameId j == jid then 0 else countJumps jid body
       in inRhs + inBody
    CJoinRec _ defs body ->
      if L.any (\(j, _, _) -> X.nameId j == jid) defs
        then 0
        else
          L.foldlStrict
            ( \acc (_, ps, rhs) ->
                acc + (if L.any (\(_, p) -> X.nameId p == jid) ps then 0 else countJumps jid rhs)
            )
            (countJumps jid body)
            defs
    CCase _ mb _ alts ->
      let shadowed =
            case mb of
              Just n -> X.nameId n == jid
              Nothing -> False
       in if shadowed
            then 0
            else
              L.foldlStrict
                ( \acc (CoreAlt pat b) ->
                    acc + (if L.any (\n -> X.nameId n == jid) (X.patternNames pat) then 0 else countJumps jid b)
                )
                0
                alts
    CApp (CApp (CApp (CPrim PIfThenElse) _) y) n ->
      countJumps jid y + countJumps jid n
    CApp (CApp (CPrim PSTBind) _) (CLam x _ next) ->
      if X.nameId x == jid then 0 else countJumps jid next
    CApp (CApp (CPrim PIOBind) _) (CLam x _ next) ->
      if X.nameId x == jid then 0 else countJumps jid next
    _ -> 0

-- Inline a single-use 0-arg or 1-arg JoinPure at its sole CJump site.
-- Verify that inlining `rhs` at the single CJump to `jid` will not capture any
-- free variable of `rhs` under an intervening binder in `expr`.
safeInlineSingleJoin :: Int -> IntSet -> CoreExpr -> CoreExpr -> Bool
safeInlineSingleJoin jid params rhs expr =
  let go shadowed term =
        case term of
          CJump j _ ->
            if X.nameId j == jid then L.not (mentionsFree True (IS.difference shadowed params) rhs) else True
          CLet n _ _ b ->
            if X.nameId n == jid then True else go (IS.insert (X.nameId n) shadowed) b
          CLetRec ds b ->
            if L.any (\(n, _, _) -> X.nameId n == jid) ds
              then True
              else go (L.foldlStrict (\s (n, _, _) -> IS.insert (X.nameId n) s) shadowed ds) b
          CJoin _ j ps r b ->
            let rhsOk =
                  if L.any (\(_, p) -> X.nameId p == jid) ps
                    then True
                    else go (L.foldlStrict (\s (_, p) -> IS.insert (X.nameId p) s) shadowed ps) r
                bodyOk =
                  if X.nameId j == jid then True else go (IS.insert (X.nameId j) shadowed) b
             in rhsOk && bodyOk
          CJoinRec _ ds b ->
            if L.any (\(j, _, _) -> X.nameId j == jid) ds
              then True
              else
                let baseShadow = L.foldlStrict (\s (j, _, _) -> IS.insert (X.nameId j) s) shadowed ds
                    defOk (_, ps, r) =
                      if L.any (\(_, p) -> X.nameId p == jid) ps
                        then True
                        else go (L.foldlStrict (\s (_, p) -> IS.insert (X.nameId p) s) baseShadow ps) r
                 in L.all defOk ds && go baseShadow b
          CCase _ mb _ alts ->
            let mbShadowed =
                  case mb of
                    Just n -> X.nameId n == jid
                    Nothing -> False
                baseShadow =
                  case mb of
                    Just n -> IS.insert (X.nameId n) shadowed
                    Nothing -> shadowed
                altOk (CoreAlt pat b) =
                  let pNames = X.patternNames pat
                   in if L.any (\n -> X.nameId n == jid) pNames
                        then True
                        else go (L.foldlStrict (\s n -> IS.insert (X.nameId n) s) baseShadow pNames) b
             in if mbShadowed then True else L.all altOk alts
          CApp (CApp (CApp (CPrim PIfThenElse) _) y) n -> go shadowed y && go shadowed n
          _ -> True
   in go IS.empty expr

inlineSingleJoin :: Int -> [XName] -> CoreExpr -> CoreExpr -> CoreExpr
inlineSingleJoin jid params rhs expr =
  let go term =
        case term of
          CJump j args ->
            if X.nameId j == jid && L.length args == L.length params
              then L.foldr (\(p, a) acc -> CLet p RepPtr a acc) rhs (L.zip params args)
              else term
          CLet n rep r b -> if X.nameId n == jid then term else CLet n rep r (go b)
          CLetRec ds b -> if L.any (\(n, _, _) -> X.nameId n == jid) ds then term else CLetRec ds (go b)
          CJoin k j ps r b ->
            CJoin
              k
              j
              ps
              (if L.any (\(_, p) -> X.nameId p == jid) ps then r else go r)
              (if X.nameId j == jid then b else go b)
          CJoinRec k ds b ->
            if L.any (\(j, _, _) -> X.nameId j == jid) ds
              then term
              else
                CJoinRec
                  k
                  ( L.map
                      ( \(j, ps, r) ->
                          (j, ps, if L.any (\(_, p) -> X.nameId p == jid) ps then r else go r)
                      )
                      ds
                  )
                  (go b)
          CCase s mb resRep alts ->
            let shadowed =
                  case mb of
                    Just n -> X.nameId n == jid
                    Nothing -> False
             in if shadowed
                  then term
                  else
                    CCase
                      s
                      mb
                      resRep
                      ( L.map
                          ( \(CoreAlt pat b) ->
                              CoreAlt pat (if L.any (\n -> X.nameId n == jid) (X.patternNames pat) then b else go b)
                          )
                          alts
                      )
          CApp (CApp (CApp (CPrim PIfThenElse) c) y) n ->
            CApp (CApp (CApp (CPrim PIfThenElse) c) (go y)) (go n)
          _ -> term
   in go expr

-- True PLDI-2017 zero-duplication case-of-case:
-- Each non-trivial outer arm (> 12 AST nodes, with mb == Nothing) is bound ONCE as a
-- CJoin point; matching known-constructor leaves in the scrutinee emit O(1) CJump calls,
-- and the fallback CCase arm also jumps to that same CJoin point so no arm is ever copied.
data CaseArmTarget
  = ArmInline CoreAlt
  | ArmJoin XName XPattern [XName] CoreExpr
  | ArmFallback CoreAlt

prepareArmTargets :: Int -> Maybe XName -> [CoreAlt] -> (Int, [CaseArmTarget])
prepareArmTargets seed mb alts =
  seq
    seed
    ( case alts of
        [] -> (seed, [])
        alt@(CoreAlt pat body) : rest ->
          if remainingCoreSize 12 body >= 0
            then case prepareArmTargets seed mb rest of
              (s1, rest') -> (s1, ArmInline alt : rest')
            else case mb of
              Nothing ->
                let jName = XName seed "join.arm"
                    s1 = L.advanceIdentity seed 1
                    params = X.patternNames pat
                 in case prepareArmTargets s1 mb rest of
                      (s2, rest') -> (s2, ArmJoin jName pat params body : rest')
              Just _ ->
                case prepareArmTargets seed mb rest of
                  (s1, rest') -> (s1, ArmFallback alt : rest')
    )

fallbackAltsFromTargets :: Int -> [CaseArmTarget] -> (Int, [CoreAlt])
fallbackAltsFromTargets seed targets =
  seq
    seed
    ( case targets of
        [] -> (seed, [])
        t : rest ->
          case t of
            ArmInline alt ->
              case fallbackAltsFromTargets seed rest of
                (s1, rest') -> (s1, alt : rest')
            ArmFallback alt ->
              case fallbackAltsFromTargets seed rest of
                (s1, rest') -> (s1, alt : rest')
            ArmJoin jName pat _ _ ->
              let freshPat s p =
                    seq
                      s
                      ( case p of
                          XConstructorPattern c fields ->
                            let goFields cur fs =
                                  seq
                                    cur
                                    ( case fs of
                                        [] -> (cur, [], [])
                                        opt : tl ->
                                          case opt of
                                            Nothing ->
                                              case goFields cur tl of
                                                (s1, fs', ps') -> (s1, Nothing : fs', ps')
                                            Just (XName _ hint) ->
                                              let fn = XName cur hint; s1 = L.advanceIdentity cur 1
                                               in case goFields s1 tl of
                                                    (s2, fs', ps') -> (s2, Just fn : fs', fn : ps')
                                    )
                             in case goFields s fields of
                                  (s1, fs', ps') -> (s1, XConstructorPattern c fs', ps')
                          XDefaultPattern opt ->
                            case opt of
                              Nothing -> (s, XDefaultPattern Nothing, [])
                              Just (XName _ hint) ->
                                let fn = XName s hint; s1 = L.advanceIdentity s 1
                                 in (s1, XDefaultPattern (Just fn), [fn])
                      )
               in case freshPat seed pat of
                    (s1, pat', ps') ->
                      let jumpArm = CoreAlt pat' (CJump jName (L.map CVar ps'))
                       in case fallbackAltsFromTargets s1 rest of
                            (s2, rest') -> (s2, jumpArm : rest')
    )

matchLeafTarget :: CoreExpr -> Maybe XName -> [CaseArmTarget] -> Maybe (Either CoreExpr (XName, [CoreExpr]))
matchLeafTarget leaf mb targets =
  let bindOpt opt val body =
        case opt of Nothing -> body; Just n -> CLet n RepPtr val body
      wrapMb body = bindOpt mb leaf body
      extractFields fields args =
        L.foldr
          ( \(opt, val) acc ->
              case opt of Nothing -> acc; Just _ -> val : acc
          )
          []
          (L.zip fields args)
      scan ctor args ts =
        case ts of
          [] -> Nothing
          t : rest ->
            case t of
              ArmInline (CoreAlt pat body) ->
                case pat of
                  XConstructorPattern c fields ->
                    if eqString c ctor && L.length fields == L.length args
                      then Just (Left (wrapMb (L.foldr (\(opt, val) acc -> bindOpt opt val acc) body (L.zip fields args))))
                      else scan ctor args rest
                  XDefaultPattern opt ->
                    Just (Left (wrapMb (bindOpt opt leaf body)))
              ArmJoin jName pat _ _ ->
                case pat of
                  XConstructorPattern c fields ->
                    if eqString c ctor && L.length fields == L.length args
                      then Just (Right (jName, extractFields fields args))
                      else scan ctor args rest
                  XDefaultPattern opt ->
                    case opt of
                      Nothing -> Just (Right (jName, []))
                      Just _ -> Just (Right (jName, [leaf]))
              ArmFallback (CoreAlt pat _) ->
                case pat of
                  XConstructorPattern c fields ->
                    if eqString c ctor && L.length fields == L.length args
                      then Nothing
                      else scan ctor args rest
                  XDefaultPattern _ -> Nothing
   in case leaf of
        CCon c -> scan c [] targets
        CApp _ _ ->
          case applications leaf of
            (CCon c, args) -> scan c args targets
            _ -> Nothing
        _ -> Nothing

-- Push continuation/arm jumps into the tail positions of a pure scrutinee (ZERO duplication!).
pushJoinIntoScrutinee :: Int -> XName -> Maybe XName -> [CaseArmTarget] -> CoreExpr -> (Int, CoreExpr)
pushJoinIntoScrutinee seed k mb targets scrut =
  let emitLeaf s leaf =
        case matchLeafTarget leaf mb targets of
          Just (Left selected) -> freshenCore s IM.empty selected
          Just (Right (jName, jArgs)) -> (s, CJump jName jArgs)
          Nothing -> (s, CJump k [leaf])
      go s term =
        case term of
          CJump j args -> (s, CJump j args)
          CLet n rep rhs body ->
            case go s body of (s1, b') -> (s1, CLet n rep rhs b')
          CLetRec defs body ->
            case go s body of (s1, b') -> (s1, CLetRec defs b')
          CJoin JoinPure j ps rhs body ->
            case go s rhs of
              (s1, rhs') ->
                case go s1 body of (s2, body') -> (s2, CJoin JoinPure j ps rhs' body')
          CJoinRec JoinPure defs body ->
            let goDefs cur ds =
                  case ds of
                    [] -> (cur, [])
                    (j, ps, rhs) : rest ->
                      case go cur rhs of
                        (s1, rhs') ->
                          case goDefs s1 rest of
                            (s2, rest') -> (s2, (j, ps, rhs') : rest')
             in case goDefs s defs of
                  (s1, defs') ->
                    case go s1 body of (s2, body') -> (s2, CJoinRec JoinPure defs' body')
          CCase innerScrut innerMb innerRep innerAlts ->
            let goAlts cur as =
                  case as of
                    [] -> (cur, [])
                    CoreAlt pat b : rest ->
                      case go cur b of
                        (s1, b') ->
                          case goAlts s1 rest of
                            (s2, rest') -> (s2, CoreAlt pat b' : rest')
             in case goAlts s innerAlts of
                  (s1, innerAlts') -> (s1, CCase innerScrut innerMb innerRep innerAlts')
          CApp (CApp (CApp (CPrim PIfThenElse) cond) y) n ->
            case go s y of
              (s1, y') ->
                case go s1 n of
                  (s2, n') -> (s2, CApp (CApp (CApp (CPrim PIfThenElse) cond) y') n')
          _ -> emitLeaf s term
   in go seed scrut

isBranchingCore :: CoreExpr -> Bool
isBranchingCore expr =
  case expr of
    CCase _ _ _ _ -> True
    CJoin JoinPure _ _ _ _ -> True
    CJoinRec JoinPure _ _ -> True
    CApp (CApp (CApp (CPrim PIfThenElse) _) _) _ -> True
    _ -> False

-- Check if pushing case-of-case into scrut will actually expose a known constructor or join.
scrutineeBenefitsCaseOfCase :: CoreExpr -> Bool
scrutineeBenefitsCaseOfCase expr =
  case expr of
    CJoin JoinPure _ _ _ _ -> True
    CJoinRec JoinPure _ _ -> True
    CJump _ _ -> True
    CCase _ _ _ alts -> L.any (\(CoreAlt _ b) -> isCtorOrBranchLeaf b) alts
    CApp (CApp (CApp (CPrim PIfThenElse) _) y) n ->
      isCtorOrBranchLeaf y || isCtorOrBranchLeaf n
    _ -> False

isCtorOrBranchLeaf :: CoreExpr -> Bool
isCtorOrBranchLeaf expr =
  case expr of
    CCon _ -> True
    CJump _ _ -> True
    CLet _ _ _ body -> isCtorOrBranchLeaf body
    CLetRec _ body -> isCtorOrBranchLeaf body
    CCase _ _ _ alts -> L.any (\(CoreAlt _ b) -> isCtorOrBranchLeaf b) alts
    CApp (CApp (CApp (CPrim PIfThenElse) _) y) n ->
      isCtorOrBranchLeaf y || isCtorOrBranchLeaf n
    CApp fn _ -> isKnownCtorCore fn
    _ -> False

-- Share duplicated fallthrough branch via 0-arg CJoin (subsumes Optimize.shareFallthrough,
-- emitting a local LLVM basic block instead of a separate @mlf.worker.* function).
replaceFallthroughCore :: Bool -> Int -> CoreExpr -> XName -> CoreExpr -> Maybe CoreExpr
replaceFallthroughCore strictReps fuel target failName expr =
  if alphaEqCoreForSharing strictReps target expr
    then Just (CJump failName [])
    else
      if fuel <= 0
        then Nothing
        else
          let child = replaceFallthroughCore strictReps (fuel - 1) target failName
           in case expr of
                CCase scrut mb resRep alts ->
                  case replaceFallthroughAlts child alts of
                    Nothing -> Nothing
                    Just alts' -> Just (CCase scrut mb resRep alts')
                CApp (CApp (CApp (CPrim PIfThenElse) cond) y) n ->
                  case (child y, child n) of
                    (Nothing, Nothing) -> Nothing
                    (a, b) ->
                      Just
                        ( CApp
                            ( CApp
                                (CApp (CPrim PIfThenElse) cond)
                                (L.fromMaybe y a)
                            )
                            (L.fromMaybe n b)
                        )
                _ -> Nothing

replaceFallthroughAlts :: (CoreExpr -> Maybe CoreExpr) -> [CoreAlt] -> Maybe [CoreAlt]
replaceFallthroughAlts child alts =
  case alts of
    [] -> Nothing
    CoreAlt pat b : rest ->
      case (child b, replaceFallthroughAlts child rest) of
        (Nothing, Nothing) -> Nothing
        (a, b') -> Just (CoreAlt pat (L.fromMaybe b a) : L.fromMaybe rest b')

-- Prune unreachable members of a CJoinRec group and demote non-recursive singletons to CJoin.
pruneJoinRec :: JoinKind -> [(XName, [(RuntimeRep, XName)], CoreExpr)] -> CoreExpr -> CoreExpr
pruneJoinRec kind defs body =
  let defMap = IM.fromList (L.map (\d@(j, _, _) -> (X.nameId j, d)) defs)
      allDefIds = IS.fromList (IM.keys defMap)
      directJumpsIn term =
        let collect acc e =
              case e of
                CJump j _ -> if IS.member (X.nameId j) allDefIds then IS.insert (X.nameId j) acc else acc
                CLet _ _ _ b -> collect acc b
                CLetRec _ b -> collect acc b
                CJoin _ _ _ r b -> collect (collect acc r) b
                CJoinRec _ ds b -> L.foldlStrict (\a (_, _, r) -> collect a r) (collect acc b) ds
                CCase _ _ _ as -> L.foldlStrict (\a (CoreAlt _ b) -> collect a b) acc as
                CApp (CApp (CApp (CPrim PIfThenElse) _) y) n -> collect (collect acc y) n
                CApp (CApp (CPrim PSTBind) _) (CLam _ _ next) -> collect acc next
                CApp (CApp (CPrim PIOBind) _) (CLam _ _ next) -> collect acc next
                _ -> acc
         in collect IS.empty term
      reach seen pending =
        case pending of
          [] -> seen
          k : rest ->
            if IS.member k seen
              then reach seen rest
              else
                let nextSeen = IS.insert k seen
                 in case IM.lookup k defMap of
                      Nothing -> reach nextSeen rest
                      Just (_, _, rhs) -> reach nextSeen (L.append (IS.toList (directJumpsIn rhs)) rest)
      live = reach IS.empty (IS.toList (directJumpsIn body))
      kept = L.filter (\(j, _, _) -> IS.member (X.nameId j) live) defs
   in case kept of
        [] -> body
        [(j, ps, rhs)] ->
          if countJumps (X.nameId j) rhs == 0
            then CJoin kind j ps rhs body
            else CJoinRec kind kept body
        _ -> CJoinRec kind kept body

isStaticDataCore :: CoreExpr -> Bool
isStaticDataCore expr =
  case expr of
    CVar _ -> True
    CInt _ -> True
    CDouble _ -> True
    CBool _ -> True
    CString _ -> True
    CCon _ -> True
    CHole _ -> True
    CApp fn arg -> isStaticDataCore fn && isStaticDataCore arg
    _ -> False

isKnownCtorCore :: CoreExpr -> Bool
isKnownCtorCore expr =
  case expr of
    CCon _ -> True
    CApp fn _ -> isKnownCtorCore fn
    _ -> False

-- Core join-point simplifier:
-- 1. Abortive jump: E[CJump j args] => CJump j args
-- 2. Push context into join + Zero-duplication case-of-case (including single-use let-case)
-- 3. Known-constructor & boolean literal reduction
-- 4. Fallthrough sharing via 0-arg CJoin
-- 5. Dead/single-use join cleanup
simplifyCore :: JoinKind -> Int -> CoreExpr -> (Int, CoreExpr)
simplifyCore = simplifyCoreWith True

simplifyCoreWith :: Bool -> JoinKind -> Int -> CoreExpr -> (Int, CoreExpr)
simplifyCoreWith strictReps kind seed expr =
  let recur = simplifyCoreWith strictReps
      goList k s xs =
        seq
          s
          ( case xs of
              [] -> (s, [])
              x : rest ->
                case recur k s x of
                  (s1, x') ->
                    case goList k s1 rest of
                      (s2, rest') -> (s2, x' : rest')
          )
      goAlts k s as =
        seq
          s
          ( case as of
              [] -> (s, [])
              CoreAlt pat b : rest ->
                case recur k s b of
                  (s1, b') ->
                    case goAlts k s1 rest of
                      (s2, rest') -> (s2, CoreAlt pat b' : rest')
          )
      hasCtorArms as =
        L.any
          ( \(CoreAlt pat _) ->
              case pat of XConstructorPattern _ _ -> True; _ -> False
          )
          as
      canCaseOfCase s' as =
        hasCtorArms as
          && isBranchingCore s'
          && scrutineeBenefitsCaseOfCase s'
          && (eqJoinKind kind JoinPure || L.not (hasJoin s'))
   in seq
        seed
        ( case expr of
            CLam p rep body ->
              case recur JoinPure seed body of (s1, b') -> (s1, CLam p rep b')
            CLet n rep rhs body ->
              case (if isStaticDataCore rhs then (seed, rhs) else recur JoinPure seed rhs) of
                (s1, rhs') ->
                  case recur kind s1 body of
                    (s2, body') ->
                      case body' of
                        CCase (CVar v) mb resRep alts ->
                          if X.nameId v
                            == X.nameId n
                            && (isKnownCtorCore rhs' || canCaseOfCase rhs' alts)
                            && L.not (mentionsFree True (IS.singleton (X.nameId n)) (CCase (CHole 0) mb resRep alts))
                            then recur kind (L.advanceIdentity s2 1) (CCase rhs' mb resRep alts)
                            else (s2, CLet n rep rhs' body')
                        _ -> (s2, CLet n rep rhs' body')
            CLetRec defs body ->
              let goDefs s ds =
                    case ds of
                      [] -> (s, [])
                      (n, rep, rhs) : rest ->
                        case (if isStaticDataCore rhs then (s, rhs) else recur JoinPure s rhs) of
                          (s1, rhs') ->
                            case goDefs s1 rest of
                              (s2, rest') -> (s2, (n, rep, rhs') : rest')
               in case goDefs seed defs of
                    (s1, defs') ->
                      case recur kind s1 body of (s2, body') -> (s2, CLetRec defs' body')
            CJoin jKind j ps rhs body ->
              case recur jKind seed rhs of
                (s1, rhs') ->
                  case recur jKind s1 body of
                    (s2, body') ->
                      let uses = countJumps (X.nameId j) body'
                       in if uses == 0
                            then (L.advanceIdentity s2 1, body')
                            else
                              if uses
                                == 1
                                && eqJoinKind jKind JoinPure
                                && L.null (L.drop 1 ps)
                                && safeInlineSingleJoin
                                  (X.nameId j)
                                  (L.foldlStrict (\s (_, p) -> IS.insert (X.nameId p) s) IS.empty ps)
                                  rhs'
                                  body'
                                then (L.advanceIdentity s2 1, inlineSingleJoin (X.nameId j) (L.map L.snd ps) rhs' body')
                                else (s2, CJoin jKind j ps rhs' body')
            CJoinRec jKind defs body ->
              let goDefs s ds =
                    case ds of
                      [] -> (s, [])
                      (j, ps, rhs) : rest ->
                        case recur jKind s rhs of
                          (s1, rhs') ->
                            case goDefs s1 rest of
                              (s2, rest') -> (s2, (j, ps, rhs') : rest')
               in case goDefs seed defs of
                    (s1, defs') ->
                      case recur jKind s1 body of
                        (s2, body') ->
                          let pruned = pruneJoinRec jKind defs' body'
                              changed = case pruned of
                                CJoinRec _ kept _ -> L.length kept /= L.length defs'
                                _ -> True
                              s3 = if changed then L.advanceIdentity s2 1 else s2
                           in (s3, pruned)
            CJump j args ->
              case goList JoinPure seed args of (s1, args') -> (s1, CJump j args')
            CCase scrut mb resRep alts ->
              case recur JoinPure seed scrut of
                (s1, scrut') ->
                  case goAlts kind s1 alts of
                    (s2, alts') ->
                      case scrut' of
                        -- Rule 1: Abortive jump absorbs enclosing case
                        CJump j args -> (L.advanceIdentity s2 1, CJump j args)
                        _ ->
                          case selectKnownCore scrut' mb resRep alts' of
                            Just reduced -> recur kind (L.advanceIdentity s2 1) reduced
                            Nothing ->
                              if canCaseOfCase scrut' alts'
                                then
                                  let kName = XName s2 "join.case"
                                      rName = XName (L.advanceIdentity s2 1) "join.scrut"
                                      s3 = L.advanceIdentity s2 2
                                   in case prepareArmTargets s3 mb alts' of
                                        (s4, targets) ->
                                          case pushJoinIntoScrutinee s4 kName mb targets scrut' of
                                            (s5, pushed) ->
                                              let kUses = countJumps (X.nameId kName) pushed
                                               in case ( if kUses == 0
                                                           then (s5, pushed)
                                                           else case fallbackAltsFromTargets s5 targets of
                                                             (s6, fbAlts) ->
                                                               let rhsJoin = CCase (CVar rName) mb resRep fbAlts
                                                                in if kUses == 1 && eqJoinKind kind JoinPure
                                                                     then (s6, inlineSingleJoin (X.nameId kName) [rName] rhsJoin pushed)
                                                                     else (s6, CJoin kind kName [(RepPtr, rName)] rhsJoin pushed)
                                                       ) of
                                                    (s7, withFallback) ->
                                                      let wrapArm t acc =
                                                            case t of
                                                              ArmJoin jName _ armParams armBody ->
                                                                let aUses = countJumps (X.nameId jName) acc
                                                                 in if aUses == 0
                                                                      then acc
                                                                      else CJoin kind jName (L.map (\p -> (RepPtr, p)) armParams) armBody acc
                                                              _ -> acc
                                                       in (s7, L.foldr wrapArm withFallback targets)
                                else (s2, CCase scrut' mb resRep alts')
            CApp (CApp (CApp (CPrim PIfThenElse) cond) y) n ->
              case recur JoinPure seed cond of
                (s1, cond') ->
                  case recur kind s1 y of
                    (s2, y') ->
                      case recur kind s2 n of
                        (s3, n') ->
                          case cond' of
                            CJump j jargs -> (L.advanceIdentity s3 1, CJump j jargs)
                            CBool True -> (L.advanceIdentity s3 1, y')
                            CBool False -> (L.advanceIdentity s3 1, n')
                            _ ->
                              if isBranchingCore y' && remainingCoreSize 24 n' < 0
                                then
                                  let failName = XName s3 "join.fail"
                                      s4 = L.advanceIdentity s3 1
                                   in case replaceFallthroughCore strictReps 4 n' failName y' of
                                        Just y'' ->
                                          ( s4,
                                            CJoin
                                              kind
                                              failName
                                              []
                                              n'
                                              (CApp (CApp (CApp (CPrim PIfThenElse) cond') y'') (CJump failName []))
                                          )
                                        Nothing -> (s3, CApp (CApp (CApp (CPrim PIfThenElse) cond') y') n')
                                else (s3, CApp (CApp (CApp (CPrim PIfThenElse) cond') y') n')
            CApp (CPrim PRunST) act ->
              case recur JoinST seed act of
                (s1, act') -> (s1, CApp (CPrim PRunST) act')
            CApp (CApp (CPrim PSTBind) act) (CLam x xRep next) ->
              let stKind = if eqJoinKind kind JoinST then JoinST else JoinPure
               in case recur stKind seed act of
                    (s1, act') ->
                      case recur stKind s1 next of
                        (s2, next') ->
                          (s2, CApp (CApp (CPrim PSTBind) act') (CLam x xRep next'))
            CApp (CApp (CPrim PIOBind) act) (CLam x xRep next) ->
              let wasDirect = eqJoinKind kind JoinIO && isDirectIOAction act
               in case recur JoinPure seed act of
                    (s1, act0) ->
                      case (if wasDirect && L.not (isDirectIOAction act0) then (seed, act) else (s1, act0)) of
                        (s1', act') ->
                          case recur JoinIO s1' next of
                            (s2, next') ->
                              (s2, CApp (CApp (CPrim PIOBind) act') (CLam x xRep next'))
            CApp _ _ ->
              case applications expr of
                (fn, args) ->
                  case recur JoinPure seed fn of
                    (s1, fn') ->
                      case goList JoinPure s1 args of
                        (s2, args') ->
                          case fn' of
                            -- Rule 1: Abortive jump absorbs enclosing application
                            CJump j jargs -> (L.advanceIdentity s2 1, CJump j jargs)
                            _ ->
                              let rebuilt = mkApp fn' args'
                               in case rebuilt of
                                    CApp (CPrim PRunST) act' ->
                                      if hasJoin act'
                                        then (L.advanceIdentity s2 1, CApp (CPrim PRunST) (eraseJoinsCore act'))
                                        else (s2, rebuilt)
                                    CApp (CApp (CPrim PSTBind) act') (CLam x xRep next') ->
                                      if eqJoinKind kind JoinST && (hasJoin act' || hasJoin next')
                                        then
                                          ( L.advanceIdentity s2 1,
                                            CApp
                                              (CApp (CPrim PSTBind) (eraseJoinsCore act'))
                                              (CLam x xRep (eraseJoinsCore next'))
                                          )
                                        else (s2, rebuilt)
                                    CApp (CApp (CPrim PIOBind) act') (CLam x xRep next') ->
                                      if hasJoin next'
                                        then
                                          ( L.advanceIdentity s2 1,
                                            CApp
                                              (CApp (CPrim PIOBind) act')
                                              (CLam x xRep (eraseJoinsCore next'))
                                          )
                                        else (s2, rebuilt)
                                    CApp (CApp (CApp (CPrim PIfThenElse) cond') yes') no' ->
                                      if L.not (eqJoinKind kind JoinPure) && (hasJoin yes' || hasJoin no')
                                        then
                                          ( L.advanceIdentity s2 1,
                                            CApp
                                              ( CApp
                                                  (CApp (CPrim PIfThenElse) cond')
                                                  (eraseJoinsCore yes')
                                              )
                                              (eraseJoinsCore no')
                                          )
                                        else (s2, rebuilt)
                                    _ -> (s2, rebuilt)
            _ -> (seed, expr)
        )

-- Ordered head-strict parameter indices for a join point RHS (mirrors Analysis.entryOrder soundness).
-- Only indices guaranteed to be forced on entry before any potential panic/barrier are returned.
joinStrictOrder :: [XName] -> CoreExpr -> [Int]
joinStrictOrder params rhs =
  let paramMap = IM.fromList (L.zipWith (\p idx -> (X.nameId p, idx)) params (L.range 0 (L.length params - 1)))
      totalPrim p =
        case p of
          PAddInt -> True
          PSubInt -> True
          PAndInt -> True
          PEqInt -> True
          PLtInt -> True
          _ -> False
      appendD (xs, c1) (ys, c2) =
        if L.not c1
          then (xs, False)
          else (L.append xs (L.filter (\i -> L.not (L.elem eqInt i xs)) ys), c2)
      demand local term =
        case term of
          CVar n ->
            case IM.lookup (X.nameId n) local of
              Just d -> d
              Nothing ->
                case IM.lookup (X.nameId n) paramMap of
                  Just idx -> ([idx], True)
                  Nothing -> ([], False)
          CInt _ -> ([], True)
          CDouble _ -> ([], True)
          CBool _ -> ([], True)
          CString _ -> ([], True)
          CPrim _ -> ([], True)
          CCon _ -> ([], True)
          CLam _ _ _ -> ([], True)
          CLet n _ r b ->
            demand (IM.insert (X.nameId n) (demand local r) local) b
          CLetRec ds b ->
            let l' = L.foldlStrict (\m (n, _, _) -> IM.insert (X.nameId n) ([], False) m) local ds
             in demand l' b
          CJoin JoinPure _ _ _ b -> demand local b
          CJoinRec JoinPure _ b -> demand local b
          CCase s mb _ alts ->
            let headD = demand local s
             in case (mb, alts) of
                  (Nothing, [CoreAlt (XDefaultPattern Nothing) b]) ->
                    appendD headD (demand local b)
                  _ -> (L.fst headD, False)
          CApp _ _ ->
            case applications term of
              (CPrim PIfThenElse, [cond, _, _]) ->
                (L.fst (demand local cond), False)
              (CPrim p, args) ->
                if L.length args < P.primitiveArity p
                  then ([], True)
                  else
                    if L.length args /= P.primitiveArity p || L.not (P.primitiveStrict p)
                      then ([], False)
                      else
                        let combined = L.foldlStrict (\acc a -> appendD acc (demand local a)) ([], True) args
                         in if totalPrim p then combined else (L.fst combined, False)
              (CCon _, _) -> ([], True)
              _ -> ([], False)
          _ -> ([], False)
   in L.fst (demand IM.empty rhs)

-- Explicit frame stack for O(1)-stack top-level CLet/CLetRec optimization.
data TopFrame
  = TopLet XName RuntimeRep CoreExpr
  | TopLetRec [(XName, RuntimeRep, CoreExpr)]

-- Full M1 Mini-STG pipeline on a CoreExpr:
-- Optimize each top-level CLet/CLetRec binding independently, skipping static data trees
-- and skipping pass 2 whenever simplifyCore #1 made zero rewrites (s1 == s0).
optimizeCore :: IntSet -> CoreExpr -> CoreExpr
optimizeCore protected expr =
  let strictReps = hasWriteSTArrayCore expr
      seed0 = L.advanceIdentity (maxCoreIdentity expr) 1
      optimizeUnit insideFn s0 term =
        if isStaticDataCore term
          then (s0, term)
          else
            let t0 = sinkSingleBranchLets insideFn protected term
                c1 = contifyCore insideFn JoinPure protected t0
             in case simplifyCoreWith strictReps JoinPure s0 c1 of
                  (s1, m1) ->
                    if s1 == s0
                      then
                        if hasJoin m1 then (s1, m1) else (s0, t0)
                      else
                        let c2 = contifyCore insideFn JoinPure protected m1
                         in simplifyCoreWith strictReps JoinPure s1 c2
      goDefs s accDefs ds =
        case ds of
          [] -> (s, L.reverse accDefs)
          (n, rep, rhs) : rest ->
            case optimizeUnit True s rhs of
              (s1, rhs') -> goDefs s1 ((n, rep, rhs') : accDefs) rest
      peel s acc term =
        case term of
          CLet n rep rhs body ->
            case optimizeUnit True s rhs of
              (s1, rhs') -> peel s1 (TopLet n rep rhs' : acc) body
          CLetRec defs body ->
            case goDefs s [] defs of
              (s1, defs') -> peel s1 (TopLetRec defs' : acc) body
          _ ->
            case optimizeUnit False s term of
              (s1, body') -> rebuild s1 body' acc
      rebuild s body' frames =
        case frames of
          [] -> (s, body')
          frame : rest ->
            case frame of
              TopLet n rep rhs' ->
                case body' of
                  CCase (CVar v) _ _ _ ->
                    if X.nameId v == X.nameId n
                      then case simplifyCoreWith strictReps JoinPure s (CLet n rep rhs' body') of
                        (s2, merged) -> seq s2 (rebuild s2 merged rest)
                      else rebuild s (CLet n rep rhs' body') rest
                  _ -> rebuild s (CLet n rep rhs' body') rest
              TopLetRec defs' ->
                rebuild s (CLetRec defs' body') rest
   in L.snd (peel seed0 [] expr)

-- Entry point for optimizing a single worker body (already inside a function).
optimizeWorkerBodyCore :: IntSet -> Int -> CoreExpr -> (Int, CoreExpr)
optimizeWorkerBodyCore protected seed expr =
  if isStaticDataCore expr
    then (seed, expr)
    else
      let strictReps = hasWriteSTArrayCore expr
          t0 = sinkSingleBranchLets True protected expr
          c1 = contifyCore True JoinPure protected t0
       in case simplifyCoreWith strictReps JoinPure seed c1 of
            (s1, m1) ->
              if s1 == seed
                then
                  if hasJoin m1 then (s1, m1) else (seed, t0)
                else
                  let c2 = contifyCore True JoinPure protected m1
                   in simplifyCoreWith strictReps JoinPure s1 c2

-- Unified top-level CoreExpr optimizer + optional CoreLint verification.
-- Skips pure static data RHSs (e.g. 10 MiB BuiltinPreludeData) with zero extra
-- conversion and keeps the entire program in Bootstrap.RuntimeIR.CoreExpr.
optimizeProgramCore :: Bool -> IntSet -> CoreExpr -> Either String CoreExpr
optimizeProgramCore runLint protected expr =
  let opt = optimizeCore protected expr
   in if runLint
        then case coreLint opt of
          Left err -> Left err
          Right () -> Right opt
        else Right opt
