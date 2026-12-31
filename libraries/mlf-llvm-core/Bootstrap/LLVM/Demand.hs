-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.LLVM.Demand
  ( FieldDemand (..),
    ArgDemand (..),
    FieldCpr (..),
    ReturnCpr (..),
    EvalContext (..),
    WorkerDemand (..),
    EvalStep (..),
    UnboxPlan (..),
    eqFieldDemand,
    eqArgDemand,
    eqFieldCpr,
    eqReturnCpr,
    eqWorkerDemand,
    contextFromJoinKind,
    joinKindFromContext,
    wdArgs,
    wdOrderedPrefix,
    wdComplete,
    wdReturn,
    orderedDemandIn,
    orderedDemandInWithWrappers,
    orderedDemandInWithFacts,
    orderedDemandCore,
    joinStrictOrderWithFacts,
    exportWorkerPrefix,
    analyzeWorkerDemands,
    analyzeWorkerDemandsWithWrappers,
    collectFreeIds,
    occursFreeId,
    prodCaseFieldBinders,
    callSiteEvalPlan,
    callSiteEvalPlanWithCaptures,
    planPrivateUnbox,
    maxProdUnpackArity,
    maxUnboxedRegisters,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.ScalarHint as SH
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types hiding (Core (..))
import MLF.Primitive

-- Depth <= 2 compact demand lattice (no nested ProdUnpack).
data FieldDemand = FAbs | FLazy | FStrict

data ArgDemand = Abs | Lazy | HeadStrict | ProdUnpack String [FieldDemand] [Int]

data FieldCpr = CprUnknown | CprWhnf | CprDouble

-- Cross-function $w return CPR is locked to 2-register shapes in M2:
--   CprProd ctor arity fieldCprs  (arity in 1..2: {ptr,ptr}/{double,ptr}/{i64,i64})
--   CprSum1 [(ctor, (tag, arity))] (1..2 ctors, each arity <= 1: {i64,ptr})
data ReturnCpr
  = CprTop
  | CprProd String Int [FieldCpr]
  | CprSum1 [(String, (Int, Int))]

data EvalContext = PureValue | ImmediateST | ImmediateIO

contextFromJoinKind :: IR.JoinKind -> EvalContext
contextFromJoinKind kind =
  case kind of
    IR.JoinPure -> PureValue
    IR.JoinST -> ImmediateST
    IR.JoinIO -> ImmediateIO

joinKindFromContext :: EvalContext -> IR.JoinKind
joinKindFromContext ctx =
  case ctx of
    PureValue -> IR.JoinPure
    ImmediateST -> IR.JoinST
    ImmediateIO -> IR.JoinIO

data WorkerDemand = WorkerDemand [ArgDemand] [XName] Bool ReturnCpr

data EvalStep
  = ForceParam Int
  | UnpackParam Int String [FieldDemand] [Int]
  | ForceCapture Int

data UnboxPlan = UnboxPlan [ArgDemand] [EvalStep] [Int] ReturnCpr

wdArgs :: WorkerDemand -> [ArgDemand]
wdArgs (WorkerDemand args _ _ _) = args

wdOrderedPrefix :: WorkerDemand -> [XName]
wdOrderedPrefix (WorkerDemand _ prefix _ _) = prefix

wdComplete :: WorkerDemand -> Bool
wdComplete (WorkerDemand _ _ complete _) = complete

wdReturn :: WorkerDemand -> ReturnCpr
wdReturn (WorkerDemand _ _ _ ret) = ret

maxProdUnpackArity :: Int
maxProdUnpackArity = 4

maxUnboxedRegisters :: Int
maxUnboxedRegisters = 6

eqFieldDemand :: FieldDemand -> FieldDemand -> Bool
eqFieldDemand a b =
  case a of
    FAbs -> case b of FAbs -> True; _ -> False
    FLazy -> case b of FLazy -> True; _ -> False
    FStrict -> case b of FStrict -> True; _ -> False

eqArgDemand :: ArgDemand -> ArgDemand -> Bool
eqArgDemand a b =
  case a of
    Abs -> case b of Abs -> True; _ -> False
    Lazy -> case b of Lazy -> True; _ -> False
    HeadStrict -> case b of HeadStrict -> True; _ -> False
    ProdUnpack c1 fs1 ord1 ->
      case b of
        ProdUnpack c2 fs2 ord2 ->
          eqString c1 c2 && L.eqList eqFieldDemand fs1 fs2 && L.eqList (==) ord1 ord2
        _ -> False

eqFieldCpr :: FieldCpr -> FieldCpr -> Bool
eqFieldCpr a b =
  case a of
    CprUnknown -> case b of CprUnknown -> True; _ -> False
    CprWhnf -> case b of CprWhnf -> True; _ -> False
    CprDouble -> case b of CprDouble -> True; _ -> False

eqCtorRow :: (String, (Int, Int)) -> (String, (Int, Int)) -> Bool
eqCtorRow (c1, (t1, a1)) (c2, (t2, a2)) =
  eqString c1 c2 && t1 == t2 && a1 == a2

eqReturnCpr :: ReturnCpr -> ReturnCpr -> Bool
eqReturnCpr a b =
  case a of
    CprTop -> case b of CprTop -> True; _ -> False
    CprProd c1 k1 fs1 ->
      case b of
        CprProd c2 k2 fs2 -> eqString c1 c2 && k1 == k2 && L.eqList eqFieldCpr fs1 fs2
        _ -> False
    CprSum1 rows1 ->
      case b of
        CprSum1 rows2 -> L.eqList eqCtorRow rows1 rows2
        _ -> False

eqWorkerDemand :: WorkerDemand -> WorkerDemand -> Bool
eqWorkerDemand (WorkerDemand a1 p1 c1 r1) (WorkerDemand a2 p2 c2 r2) =
  L.eqList eqArgDemand a1 a2
    && A.sameNames p1 p2
    && c1
    == c2
    && eqReturnCpr r1 r2

-- Iron Law 3: Strictify monadic primitive scalar arguments ONLY inside
-- immediately executing ST/IO contexts. Never alter global primitiveStrict.
immediatePrimitiveArgStrictness :: EvalContext -> Primitive -> Maybe [Bool]
immediatePrimitiveArgStrictness ctx p =
  case ctx of
    PureValue -> Nothing
    ImmediateST ->
      case p of
        PNewSTArray -> Just [True, False]
        PReadSTArray -> Just [True, True]
        PWriteSTArray -> Just [True, True, False]
        PLengthSTArray -> Just [True]
        PFreezeSTArray -> Just [True]
        _ -> Nothing
    ImmediateIO ->
      case p of
        PNewIntArray -> Just [True, False]
        PReadIntArray -> Just [True, True]
        PWriteIntArray -> Just [True, True, False]
        PLengthIntArray -> Just [True]
        PNewDoubleArray -> Just [True, False]
        PReadDoubleArray -> Just [True, True]
        PWriteDoubleArray -> Just [True, True, False]
        PLengthDoubleArray -> Just [True]
        PNewByteArray -> Just [True, False]
        PReadByteArray -> Just [True, True]
        PWriteByteArray -> Just [True, True, False]
        PLengthByteArray -> Just [True]
        PPrintInt -> Just [True]
        PPutStr -> Just [True]
        PPutStrLn -> Just [True]
        PPutErr -> Just [True]
        PPutBytes -> Just [True, True, False]
        PByteArrayFromString -> Just [True]
        PByteArrayDigest -> Just [True]
        PByteArrayCRC32 -> Just [True, True, False]
        PByteArrayEqual -> Just [True, True]
        POpenByteReaderOrError -> Just [True, True]
        PReadByteRangeOrError -> Just [True, True, True]
        POpenByteWriterOrError -> Just [True]
        PWriteByteSliceOrError -> Just [True, True, True]
        PCloseByteHandleOrError -> Just [True]
        PSha256StartOrError -> Just []
        PSha256FeedOrError -> Just [True, True, True]
        PSha256FeedByteBufOrError -> Just [True, True]
        PSha256FinishOrError -> Just [True]
        PSha256Abort -> Just [True]
        PNewByteBufOrError -> Just [True, True]
        PByteBufPutU8 -> Just [True, True]
        PByteBufPutVarInt -> Just [True, True]
        PByteBufPutUtf8 -> Just [True, True]
        PByteBufPutSlice -> Just [True, True, True]
        PByteBufLengthOrError -> Just [True]
        PByteBufFinishOrError -> Just [True]
        PByteBufAbort -> Just [True]
        PWriteByteBufOrError -> Just [True, True]
        PCopyByteArraySliceOrError -> Just [True, False, False]
        PGpuDeviceNewOrError -> Just [True]
        PGpuBufferOrError -> Just [True, True, True]
        PGpuTextureOrError -> Just [True, True, True]
        PGpuPipelineOrError -> Just [True, True, True]
        PGpuSubmitGraphOrError -> Just [True, True, True]
        PGpuReleaseOrError -> Just [True, True]
        PDecodeImageRgbaOrError -> Just [True, True]
        _ -> Nothing

-- Context-aware ordered entry demand over unified CoreExpr. Preserves exact
-- W5-1B-1 panic-order semantics in PureValue, adds immediate-block ST/IO
-- scalar strictness only inside PRunST / executeST / executeIO contexts,
-- and handles CJoin/CJoinRec/CJump, always-strict CCase (including IR.isSeqCore),
-- and saturated wrapperIds strict-constructor calls.
orderedDemandIn ::
  EvalContext ->
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName A.WorkerFunction ->
  Map XName A.EntryDemand ->
  IR.CoreExpr ->
  A.EntryDemand
orderedDemandIn ctx staticWhnf families direct fs local expression =
  orderedDemandInWithWrappers IM.empty ctx staticWhnf families direct fs local expression

whnfEntry :: A.EntryDemand
whnfEntry = A.EntryDemand [] True

barrierEntry :: A.EntryDemand
barrierEntry = A.EntryDemand [] False

bindDemandBarrier :: Map XName A.EntryDemand -> [Maybe XName] -> Map XName A.EntryDemand
bindDemandBarrier acc remaining =
  seq
    acc
    ( case remaining of
        [] -> acc
        fopt : restFields ->
          let nextAcc =
                case fopt of
                  Just n -> M.insert IR.compareXName n barrierEntry acc
                  Nothing -> acc
           in bindDemandBarrier nextAcc restFields
    )

bindDemandDeclared :: Map XName A.EntryDemand -> [Bool] -> [Maybe XName] -> Map XName A.EntryDemand
bindDemandDeclared acc bits remaining =
  seq
    acc
    ( case remaining of
        [] -> acc
        fopt : restFields ->
          case bits of
            b : restBits ->
              let nextAcc =
                    case fopt of
                      Just n ->
                        M.insert IR.compareXName n (if b then whnfEntry else barrierEntry) acc
                      Nothing -> acc
               in bindDemandDeclared nextAcc restBits restFields
            [] -> bindDemandBarrier acc remaining
    )

bindDemandLocalBarrier :: A.LocalEnv A.EntryDemand -> [Maybe XName] -> A.LocalEnv A.EntryDemand
bindDemandLocalBarrier acc remaining =
  seq
    acc
    ( case remaining of
        [] -> acc
        fopt : restFields ->
          let nextAcc =
                case fopt of
                  Just n -> A.insertLocalEnv n barrierEntry acc
                  Nothing -> acc
           in bindDemandLocalBarrier nextAcc restFields
    )

bindDemandLocalDeclared :: A.LocalEnv A.EntryDemand -> [Bool] -> [Maybe XName] -> A.LocalEnv A.EntryDemand
bindDemandLocalDeclared acc bits remaining =
  seq
    acc
    ( case remaining of
        [] -> acc
        fopt : restFields ->
          case bits of
            b : restBits ->
              let nextAcc =
                    case fopt of
                      Just n ->
                        A.insertLocalEnv n (if b then whnfEntry else barrierEntry) acc
                      Nothing -> acc
               in bindDemandLocalDeclared nextAcc restBits restFields
            [] -> bindDemandLocalBarrier acc remaining
    )

orderedDemandCore ::
  IntMap (String, [Bool]) ->
  EvalContext ->
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName A.WorkerFunction ->
  Map XName A.EntryDemand ->
  IR.CoreExpr ->
  A.EntryDemand
orderedDemandCore = orderedDemandInWithWrappers

orderedDemandInWithWrappers ::
  IntMap (String, [Bool]) ->
  EvalContext ->
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName A.WorkerFunction ->
  Map XName A.EntryDemand ->
  IR.CoreExpr ->
  A.EntryDemand
orderedDemandInWithWrappers = orderedDemandInWithFacts CF.emptyFacts

orderedDemandInWithFacts ::
  CF.ConstructorFieldFacts ->
  IntMap (String, [Bool]) ->
  EvalContext ->
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName A.WorkerFunction ->
  Map XName A.EntryDemand ->
  IR.CoreExpr ->
  A.EntryDemand
orderedDemandInWithFacts ctorFacts wrappers ctx staticWhnf families direct fs local expr =
  orderedDemandWithFamilyLookup
    ctorFacts
    wrappers
    ctx
    staticWhnf
    (\c -> M.lookup compareString c families)
    direct
    fs
    A.joinSentinelBase
    IM.empty
    (A.localEnvFromMap local)
    expr

summarizeDemandJoins :: CF.ConstructorFieldFacts -> IntMap (String, [Bool]) -> EvalContext -> IntSet -> (String -> Maybe (Int, Int)) -> IntMap (Int, [Int]) -> Map XName A.WorkerFunction -> Int -> IntMap A.JoinSummary -> A.LocalEnv A.EntryDemand -> Bool -> [(XName, [(IR.RuntimeRep, XName)], IR.CoreExpr)] -> IntMap A.JoinSummary
summarizeDemandJoins ctorFacts wrappers joinCtx staticWhnf lookupFamily direct fs sentinelBase outerJoins local isRec defs =
  A.runJoinRounds
    isRec
    outerJoins
    (A.JoinSummary [] False)
    defs
    ( \joinEnv (_, ps, rhs) ->
        let arity = L.length ps
            nextBase = sentinelBase - arity
            bindParam (env, whnf, idx) (_, p) =
              let env' = A.insertLocalEnv p (A.EntryDemand [A.joinSentinel sentinelBase idx] True) env
                  whnf' = IS.delete (IR.xNameId p) whnf
                  idx' = idx + 1
               in seq env' (seq whnf' (seq idx' (env', whnf', idx')))
            (rhsLocal, rhsWhnf, _) = L.foldlStrict bindParam (local, staticWhnf, 0) ps
            rhsJoins = if IM.null joinEnv then joinEnv else L.foldlStrict (\m (_, p) -> IM.delete (IR.xNameId p) m) joinEnv ps
            res = orderedDemandWithFamilyLookup ctorFacts wrappers joinCtx rhsWhnf lookupFamily direct fs nextBase rhsJoins rhsLocal rhs
         in A.JoinSummary (L.map (A.joinStepOf sentinelBase arity) (A.demandNames res)) (A.demandComplete res)
    )

joinStrictOrderWithFacts :: CF.ConstructorFieldFacts -> IntMap (String, [Bool]) -> EvalContext -> IntSet -> (String -> Maybe (Int, Int)) -> IntMap (Int, [Int]) -> Map XName A.WorkerFunction -> Bool -> [(XName, [(IR.RuntimeRep, XName)], IR.CoreExpr)] -> IntMap [Int]
joinStrictOrderWithFacts ctorFacts wrappers ctx knownWhnf lookupFamily direct fs isRec defs =
  let takeLeading seen remaining = case remaining of
        A.JParam k : rest -> if IS.member k seen then takeLeading seen rest else k : takeLeading (IS.insert k seen) rest
        A.JOuter _ : _ -> []
        [] -> []
   in IM.map (\(A.JoinSummary steps _) -> takeLeading IS.empty steps) (summarizeDemandJoins ctorFacts wrappers ctx knownWhnf lookupFamily direct fs A.joinSentinelBase IM.empty A.emptyLocalEnv isRec defs)

orderedDemandWithFamilyLookup :: CF.ConstructorFieldFacts -> IntMap (String, [Bool]) -> EvalContext -> IntSet -> (String -> Maybe (Int, Int)) -> IntMap (Int, [Int]) -> Map XName A.WorkerFunction -> Int -> IntMap A.JoinSummary -> A.LocalEnv A.EntryDemand -> IR.CoreExpr -> A.EntryDemand
orderedDemandWithFamilyLookup ctorFacts wrappers initCtx staticWhnf lookupFamily direct fs sentinelBase initJoins initLocal rootExpr =
  walk whnfEntry initCtx initJoins initLocal rootExpr
  where
    pureEval local = orderedDemandWithFamilyLookup ctorFacts wrappers PureValue staticWhnf lookupFamily direct fs sentinelBase IM.empty local
    sameEval ctx joins local = orderedDemandWithFamilyLookup ctorFacts wrappers ctx staticWhnf lookupFamily direct fs sentinelBase joins local
    coreExhaustive alts =
      case alts of
        [] -> False
        _ ->
          if L.any (\(IR.CoreAlt pat _) -> case pat of XDefaultPattern _ -> True; XConstructorPattern _ _ -> False) alts
            then True
            else
              let checkArms expected seen remaining =
                    case remaining of
                      [] ->
                        case expected of
                          Just (_, fsize) -> S.size seen == fsize
                          Nothing -> False
                      IR.CoreAlt pat _ : rest ->
                        case pat of
                          XConstructorPattern ctor _ ->
                            case lookupFamily ctor of
                              Nothing -> False
                              Just (fid, fsize) ->
                                case expected of
                                  Nothing -> checkArms (Just (fid, fsize)) (S.insert compareString ctor seen) rest
                                  Just (efid, _) ->
                                    if fid == efid
                                      then checkArms expected (S.insert compareString ctor seen) rest
                                      else False
                          XDefaultPattern _ -> True
               in checkArms Nothing S.empty alts
    expandJoin local args (A.JoinSummary steps complete) =
      let step acc item =
            if L.not (A.demandComplete acc)
              then acc
              else case item of
                A.JOuter name -> A.appendDemand acc (A.EntryDemand [name] True)
                A.JParam idx -> case L.at idx args of
                  Just arg -> A.appendDemand acc (pureEval local arg)
                  Nothing -> A.barrierAfter acc
          combined = L.foldlStrict step whnfEntry steps
       in if complete then combined else A.barrierAfter combined
    walk acc ctx joins local expr =
      seq
        acc
        ( if L.not (A.demandComplete acc)
            then acc
            else case expr of
              IR.CVar name ->
                let base = case A.lookupLocalEnv name local of
                      Just d -> d
                      Nothing ->
                        if M.member IR.compareXName name fs || IS.member (IR.xNameId name) staticWhnf
                          then whnfEntry
                          else A.EntryDemand [name] True
                    step = case ctx of
                      PureValue -> base
                      ImmediateST -> A.barrierAfter base
                      ImmediateIO -> A.barrierAfter base
                 in A.appendDemand acc step
              IR.CInt _ -> acc
              IR.CDouble _ -> acc
              IR.CBool _ -> acc
              IR.CString _ -> acc
              IR.CPrim _ -> acc
              IR.CCon _ -> acc
              IR.CLam _ _ _ -> acc
              IR.CHole _ -> A.barrierAfter acc
              IR.CLet name _ rhs body ->
                let nextJoins = if IM.null joins then joins else IM.delete (IR.xNameId name) joins
                    rhsDemand = A.sharedDemand (pureEval local rhs)
                    nextLocal = A.insertLocalEnv name rhsDemand local
                 in seq nextJoins (seq nextLocal (walk acc ctx nextJoins nextLocal body))
              IR.CLetRec bindings body ->
                let nextJoins =
                      if IM.null joins
                        then joins
                        else L.foldlStrict (\m (name, _, _) -> IM.delete (IR.xNameId name) m) joins bindings
                    nextLocal =
                      L.foldlStrict
                        (\m (name, _, _) -> A.insertLocalEnv name barrierEntry m)
                        local
                        bindings
                 in seq nextJoins (seq nextLocal (walk acc ctx nextJoins nextLocal body))
              IR.CJoin kind j ps rhs body ->
                let joinCtx = contextFromJoinKind kind
                    nextJoins = summarizeDemandJoins ctorFacts wrappers joinCtx staticWhnf lookupFamily direct fs sentinelBase joins local False [(j, ps, rhs)]
                 in seq nextJoins (walk acc joinCtx nextJoins local body)
              IR.CJoinRec kind defs body ->
                let joinCtx = contextFromJoinKind kind
                    nextJoins = summarizeDemandJoins ctorFacts wrappers joinCtx staticWhnf lookupFamily direct fs sentinelBase joins local True defs
                 in seq nextJoins (walk acc joinCtx nextJoins local body)
              IR.CJump j args ->
                A.appendDemand
                  acc
                  ( case IM.lookup (IR.xNameId j) joins of
                      Just summary -> expandJoin local args summary
                      Nothing -> barrierEntry
                  )
              IR.CCase scrut mb _ alts ->
                case IR.isSeqCore expr of
                  Just (first, second) ->
                    let acc1 = A.appendDemand acc (pureEval local first)
                     in seq acc1 (walk acc1 ctx joins local second)
                  Nothing ->
                    let headDemand = A.appendDemand acc (pureEval local scrut)
                        join1 = if IM.null joins then joins else case mb of Nothing -> joins; Just n -> IM.delete (IR.xNameId n) joins
                        bindScrut m =
                          case mb of
                            Nothing -> m
                            Just n -> A.insertLocalEnv n whnfEntry m
                        branchOf (IR.CoreAlt pat body) =
                          let branchJoins =
                                if IM.null join1
                                  then join1
                                  else L.foldlStrict (\m n -> IM.delete (IR.xNameId n) m) join1 (IR.patternNames pat)
                              base = bindScrut local
                              branchLocal =
                                case pat of
                                  XConstructorPattern cname fields ->
                                    let declMap = CF.declaredFactMap ctorFacts
                                     in if M.null declMap
                                          then bindDemandLocalBarrier base fields
                                          else bindDemandLocalDeclared base (M.findWithDefault compareString [] cname declMap) fields
                                  XDefaultPattern (Just n) -> A.insertLocalEnv n whnfEntry base
                                  XDefaultPattern Nothing -> base
                           in sameEval ctx branchJoins branchLocal body
                     in case alts of
                          [] -> A.barrierAfter headDemand
                          _ ->
                            if coreExhaustive alts
                              then A.branchDemand headDemand (L.map branchOf alts)
                              else A.barrierAfter headDemand
              IR.CApp _ _ ->
                case IR.applications expr of
                  (IR.CPrim PIfThenElse, [cond, yes, no]) ->
                    A.branchDemand (A.appendDemand acc (pureEval local cond)) [sameEval ctx joins local yes, sameEval ctx joins local no]
                  (IR.CPrim PSeq, [first, second]) ->
                    let acc1 = A.appendDemand acc (pureEval local first)
                     in seq acc1 (walk acc1 ctx joins local second)
                  (IR.CPrim PRunST, [action]) ->
                    A.barrierAfter (A.appendDemand acc (sameEval ImmediateST IM.empty local action))
                  (IR.CPrim PSTToIO, [action]) ->
                    case ctx of
                      ImmediateIO ->
                        A.barrierAfter (A.appendDemand acc (sameEval ImmediateST IM.empty local action))
                      PureValue -> A.barrierAfter acc
                      ImmediateST -> A.barrierAfter acc
                  (IR.CPrim PSTReturn, [_]) ->
                    case ctx of
                      ImmediateST -> acc
                      PureValue -> A.barrierAfter acc
                      ImmediateIO -> A.barrierAfter acc
                  (IR.CPrim PIOReturn, [_]) ->
                    case ctx of
                      ImmediateIO -> acc
                      PureValue -> A.barrierAfter acc
                      ImmediateST -> A.barrierAfter acc
                  (IR.CPrim PSTBind, [act, next]) ->
                    case ctx of
                      ImmediateST ->
                        let acc1 = A.appendDemand acc (sameEval ImmediateST IM.empty local act)
                         in case next of
                              IR.CLam n _ body ->
                                case body of
                                  IR.CLam _ _ _ -> A.barrierAfter acc1
                                  _ ->
                                    let nextJoins = if IM.null joins then joins else IM.delete (IR.xNameId n) joins
                                        nextLocal = A.insertLocalEnv n barrierEntry local
                                     in seq acc1 (seq nextJoins (seq nextLocal (walk acc1 ImmediateST nextJoins nextLocal body)))
                              _ -> A.barrierAfter acc1
                      PureValue -> A.barrierAfter acc
                      ImmediateIO -> A.barrierAfter acc
                  (IR.CPrim PIOBind, [act, next]) ->
                    case ctx of
                      ImmediateIO ->
                        let acc1 = A.appendDemand acc (sameEval ImmediateIO IM.empty local act)
                         in case next of
                              IR.CLam n _ body ->
                                case body of
                                  IR.CLam _ _ _ -> A.barrierAfter acc1
                                  _ ->
                                    let nextJoins = if IM.null joins then joins else IM.delete (IR.xNameId n) joins
                                        nextLocal = A.insertLocalEnv n barrierEntry local
                                     in seq acc1 (seq nextJoins (seq nextLocal (walk acc1 ImmediateIO nextJoins nextLocal body)))
                              _ -> A.barrierAfter acc1
                      PureValue -> A.barrierAfter acc
                      ImmediateST -> A.barrierAfter acc
                  (IR.CPrim p, arguments) ->
                    A.appendDemand
                      acc
                      ( case immediatePrimitiveArgStrictness ctx p of
                          Just strictMask ->
                            if L.length arguments == L.length strictMask
                              then
                                A.barrierAfter
                                  ( L.foldlStrict
                                      ( \m (isStrict, arg) ->
                                          if isStrict then A.appendDemand m (pureEval local arg) else m
                                      )
                                      whnfEntry
                                      (L.zip strictMask arguments)
                                  )
                              else barrierEntry
                          Nothing ->
                            if L.length arguments < P.primitiveArity p
                              then whnfEntry
                              else
                                if L.length arguments /= P.primitiveArity p || L.not (P.primitiveStrict p)
                                  then barrierEntry
                                  else
                                    let demand =
                                          L.foldlStrict
                                            (\m arg -> A.appendDemand m (pureEval local arg))
                                            whnfEntry
                                            arguments
                                     in if A.entryTotalPrimitive p then demand else A.barrierAfter demand
                      )
                  (IR.CCon _, _) -> acc
                  (IR.CVar name, arguments) ->
                    A.appendDemand
                      acc
                      ( case IM.lookup (IR.xNameId name) wrappers of
                          Just (_, strictBits) ->
                            if L.length arguments == L.length strictBits
                              then
                                L.foldlStrict
                                  ( \m (isStrict, arg) ->
                                      if isStrict then A.appendDemand m (pureEval local arg) else m
                                  )
                                  whnfEntry
                                  (L.zip strictBits arguments)
                              else
                                if L.length arguments < L.length strictBits
                                  then whnfEntry
                                  else barrierEntry
                          Nothing ->
                            case M.lookup IR.compareXName name fs of
                              Just function ->
                                if L.length arguments < L.length (A.parameters function)
                                  then whnfEntry
                                  else
                                    if L.length arguments /= L.length (A.parameters function)
                                      then barrierEntry
                                      else
                                        let argByParam =
                                              IM.fromList (L.zip (L.map IR.xNameId (A.parameters function)) arguments)
                                            callDemand =
                                              L.foldlStrict
                                                ( \m p ->
                                                    case IM.lookup (IR.xNameId p) argByParam of
                                                      Just arg -> A.appendDemand m (pureEval local arg)
                                                      Nothing ->
                                                        if L.elem IR.eqXName p (A.captures function)
                                                          then A.appendDemand m (pureEval local (IR.CVar p))
                                                          else A.barrierAfter m
                                                )
                                                whnfEntry
                                                (A.entryOrder function)
                                            completedCall =
                                              if A.demandComplete (A.entrySummary function)
                                                then callDemand
                                                else A.barrierAfter callDemand
                                         in case ctx of
                                              PureValue -> completedCall
                                              ImmediateST -> A.barrierAfter completedCall
                                              ImmediateIO -> A.barrierAfter completedCall
                              Nothing ->
                                if A.memberLocalEnv name local
                                  then A.barrierAfter (pureEval local (IR.CVar name))
                                  else case IM.lookup (IR.xNameId name) direct of
                                    Just (arity, order) ->
                                      if arity <= 0
                                        then A.barrierAfter (pureEval local (IR.CVar name))
                                        else
                                          if L.length arguments < arity
                                            then whnfEntry
                                            else
                                              A.barrierAfter
                                                ( L.foldlStrict
                                                    ( \m idx ->
                                                        if idx < 0 || idx >= arity
                                                          then A.barrierAfter m
                                                          else case L.at idx arguments of
                                                            Just arg -> A.appendDemand m (pureEval local arg)
                                                            Nothing -> A.barrierAfter m
                                                    )
                                                    whnfEntry
                                                    order
                                                )
                                    Nothing -> A.barrierAfter (pureEval local (IR.CVar name))
                      )
                  (fn, _) -> A.barrierAfter (A.appendDemand acc (pureEval local fn))
        )

-- Strict O(N) free-variable ID collection over CoreExpr (tail-recursive
-- worklist; avoids O(P * |body|) repeated scans in analyzeOneWorkerBase).
data FreeWork
  = FreeVisit IR.CoreExpr
  | FreeScope [Int] IR.CoreExpr
  | FreePop [Int]

collectFreeIds :: IR.CoreExpr -> IntSet
collectFreeIds root =
  let patIds pat =
        case pat of
          XDefaultPattern Nothing -> []
          XDefaultPattern (Just n) -> [IR.xNameId n]
          XConstructorPattern _ fields ->
            L.mapMaybe (\opt -> case opt of Just n -> Just (IR.xNameId n); Nothing -> Nothing) fields
      addBound bound ids =
        L.foldlStrict
          ( \m i ->
              let c1 = case IM.lookup i m of
                    Just c -> c + 1
                    Nothing -> 1
               in seq c1 (IM.insert i c1 m)
          )
          bound
          ids
      delBound bound ids =
        L.foldlStrict
          ( \m i ->
              case IM.lookup i m of
                Just c ->
                  if c <= 1
                    then IM.delete i m
                    else let c1 = c - 1 in seq c1 (IM.insert i c1 m)
                Nothing -> m
          )
          bound
          ids
      pushStrict f base xs =
        seq base (L.foldlStrict (\w x -> let w' = f x w in seq w' w') base (L.reverse xs))
      pushScope ids expr rest =
        seq
          rest
          ( if L.null ids
              then FreeVisit expr : rest
              else FreeScope ids expr : rest
          )
      go free bound work =
        seq
          free
          ( seq
              bound
              ( case work of
                  [] -> free
                  FreePop ids : rest -> go free (delBound bound ids) rest
                  FreeScope ids expr : rest ->
                    let nextBound = addBound bound ids
                     in seq nextBound (go free nextBound (FreeVisit expr : FreePop ids : rest))
                  FreeVisit term : rest ->
                    case term of
                      IR.CVar n ->
                        let nid = IR.xNameId n
                            nextFree = if IM.member nid bound then free else IS.insert nid free
                         in go nextFree bound rest
                      IR.CLam n _ body ->
                        go free bound (pushScope [IR.xNameId n] body rest)
                      IR.CApp fn arg ->
                        go free bound (FreeVisit fn : FreeVisit arg : rest)
                      IR.CLet n _ rhs body ->
                        let wBody = pushScope [IR.xNameId n] body rest
                         in seq wBody (go free bound (FreeVisit rhs : wBody))
                      IR.CLetRec defs body ->
                        let ids = L.map (\(n, _, _) -> IR.xNameId n) defs
                            nextBound = addBound bound ids
                            nextWork = pushStrict (\(_, _, rhs) w -> FreeVisit rhs : w) (FreeVisit body : FreePop ids : rest) defs
                         in if L.null ids
                              then go free bound (FreeVisit body : rest)
                              else seq nextBound (seq nextWork (go free nextBound nextWork))
                      IR.CJoin _ j params rhs body ->
                        let pids = L.map (\(_, n) -> IR.xNameId n) params
                            wBody = pushScope [IR.xNameId j] body rest
                            wAll = seq wBody (pushScope pids rhs wBody)
                         in seq wAll (go free bound wAll)
                      IR.CJoinRec _ defs body ->
                        let jids = L.map (\(j, _, _) -> IR.xNameId j) defs
                            nextBound = addBound bound jids
                            pushDef (_, params, rhs) w =
                              pushScope (L.map (\(_, n) -> IR.xNameId n) params) rhs w
                            nextWork = pushStrict pushDef (FreeVisit body : FreePop jids : rest) defs
                         in if L.null jids
                              then go free bound (FreeVisit body : rest)
                              else seq nextBound (seq nextWork (go free nextBound nextWork))
                      IR.CJump j args ->
                        let jid = IR.xNameId j
                            nextFree = if IM.member jid bound then free else IS.insert jid free
                            nextWork = pushStrict (\a w -> FreeVisit a : w) rest args
                         in seq nextWork (go nextFree bound nextWork)
                      IR.CCase scrut mb _ alts ->
                        let mbIds = case mb of Nothing -> []; Just n -> [IR.xNameId n]
                            pushAlt (IR.CoreAlt pat body) w =
                              pushScope (L.append mbIds (patIds pat)) body w
                            armWork = pushStrict pushAlt rest alts
                         in seq armWork (go free bound (FreeVisit scrut : armWork))
                      IR.CInt _ -> go free bound rest
                      IR.CDouble _ -> go free bound rest
                      IR.CBool _ -> go free bound rest
                      IR.CString _ -> go free bound rest
                      IR.CPrim _ -> go free bound rest
                      IR.CCon _ -> go free bound rest
                      IR.CHole _ -> go free bound rest
              )
          )
   in go IS.empty IM.empty [FreeVisit root]

-- Strict O(N) free-variable presence check over CoreExpr (tail-recursive worklist).
occursFreeId :: Int -> IR.CoreExpr -> Bool
occursFreeId target root =
  let patBinds pat =
        case pat of
          XDefaultPattern Nothing -> False
          XDefaultPattern (Just n) -> IR.xNameId n == target
          XConstructorPattern _ fields ->
            L.any (\opt -> case opt of Just n -> IR.xNameId n == target; Nothing -> False) fields
      pushStrict f base xs =
        seq base (L.foldlStrict (\w x -> let w' = f x w in seq w' w') base (L.reverse xs))
      go work =
        case work of
          [] -> False
          term : rest ->
            case term of
              IR.CVar n -> if IR.xNameId n == target then True else go rest
              IR.CLam n _ body ->
                if IR.xNameId n == target
                  then go rest
                  else go (body : rest)
              IR.CApp fn arg -> go (fn : arg : rest)
              IR.CLet n _ rhs body ->
                if IR.xNameId n == target
                  then go (rhs : rest)
                  else go (rhs : body : rest)
              IR.CLetRec defs body ->
                if L.any (\(n, _, _) -> IR.xNameId n == target) defs
                  then go rest
                  else
                    let nextWork = pushStrict (\(_, _, rhs) w -> rhs : w) (body : rest) defs
                     in seq nextWork (go nextWork)
              IR.CJoin _ j params rhs body ->
                let wBody = if IR.xNameId j == target then rest else body : rest
                    wAll =
                      seq
                        wBody
                        ( if L.any (\(_, n) -> IR.xNameId n == target) params
                            then wBody
                            else rhs : wBody
                        )
                 in seq wAll (go wAll)
              IR.CJoinRec _ defs body ->
                if L.any (\(j, _, _) -> IR.xNameId j == target) defs
                  then go rest
                  else
                    let pushDef (_, params, rhs) w =
                          if L.any (\(_, n) -> IR.xNameId n == target) params
                            then w
                            else rhs : w
                        nextWork = pushStrict pushDef (body : rest) defs
                     in seq nextWork (go nextWork)
              IR.CJump j args ->
                if IR.xNameId j == target
                  then True
                  else
                    let nextWork = pushStrict (:) rest args
                     in seq nextWork (go nextWork)
              IR.CCase scrut mb _ alts ->
                let mbShadows =
                      case mb of
                        Nothing -> False
                        Just n -> IR.xNameId n == target
                    armWork =
                      if mbShadows
                        then rest
                        else
                          pushStrict
                            ( \(IR.CoreAlt pat body) w ->
                                if patBinds pat then w else body : w
                            )
                            rest
                            alts
                 in seq armWork (go (scrut : armWork))
              IR.CInt _ -> go rest
              IR.CDouble _ -> go rest
              IR.CBool _ -> go rest
              IR.CString _ -> go rest
              IR.CPrim _ -> go rest
              IR.CCon _ -> go rest
              IR.CHole _ -> go rest
   in go [root]

-- Locate a dominating single-product case scrutinizing parameter `target`
-- without crossing any branch, lambda, or shadowing of `target`.
data ProdCaseSite = ProdCaseSite String [Maybe XName] IR.CoreExpr

findDominatingProdCase ::
  Map String (Int, Int) ->
  Map String (Int, Int) ->
  Int ->
  IR.CoreExpr ->
  Maybe ProdCaseSite
findDominatingProdCase constructors families target expr =
  case IR.isSeqCore expr of
    Just (first, next) ->
      if occursFreeId target first
        then Nothing
        else findDominatingProdCase constructors families target next
    Nothing ->
      case expr of
        IR.CCase (IR.CVar scrut) mb _ [IR.CoreAlt (XConstructorPattern ctor fields) body] ->
          let mbOk =
                case mb of
                  Nothing -> True
                  Just n -> IR.xNameId n /= target && L.not (occursFreeId (IR.xNameId n) body)
           in if IR.xNameId scrut == target && mbOk
                then case M.lookup compareString ctor constructors of
                  Just (_, arity) ->
                    case M.lookup compareString ctor families of
                      Just (_, 1) ->
                        if arity
                          >= 1
                          && arity
                          <= maxProdUnpackArity
                          && L.length fields
                          == arity
                          && L.not (occursFreeId target body)
                          then Just (ProdCaseSite ctor fields body)
                          else Nothing
                      _ -> Nothing
                  Nothing -> Nothing
                else Nothing
        IR.CLet n _ rhs body ->
          if IR.xNameId n == target || occursFreeId target rhs
            then Nothing
            else findDominatingProdCase constructors families target body
        IR.CJoin _ j _ rhs body ->
          if IR.xNameId j == target || occursFreeId target rhs
            then Nothing
            else findDominatingProdCase constructors families target body
        IR.CJoinRec _ defs body ->
          if L.any (\(j, _, rhs) -> IR.xNameId j == target || occursFreeId target rhs) defs
            then Nothing
            else findDominatingProdCase constructors families target body
        IR.CApp _ _ ->
          case IR.applications expr of
            (IR.CPrim PSeq, [first, next]) ->
              if occursFreeId target first
                then Nothing
                else findDominatingProdCase constructors families target next
            _ -> Nothing
        _ -> Nothing

-- Return the field binders of a dominating single-product case scrutinizing
-- parameter `target` so WorkerWrapper can assign unboxed IR.RepDouble to
-- proven FStrict Double fields without modifying FieldDemand or Codegen.hs.
prodCaseFieldBinders ::
  Map String (Int, Int) ->
  Map String (Int, Int) ->
  Int ->
  IR.CoreExpr ->
  Maybe [Maybe XName]
prodCaseFieldBinders constructors families target expr =
  case findDominatingProdCase constructors families target expr of
    Just (ProdCaseSite _ fields _) -> Just fields
    Nothing -> Nothing

-- Leading contiguous prefix of `names` that belong exclusively to pattern
-- field binders, preserving exact first-force field index order and stopping
-- immediately at any outer parameter, capture, or panic barrier.
leadingFieldOrder :: IntMap Int -> [XName] -> [Int]
leadingFieldOrder fieldIdxById names =
  let go seen rev remaining =
        seq
          seen
          ( case remaining of
              [] -> L.reverse rev
              n : rest ->
                let nid = IR.xNameId n
                 in case IM.lookup nid fieldIdxById of
                      Just idx ->
                        if IS.member idx seen
                          then go seen rev rest
                          else go (IS.insert idx seen) (idx : rev) rest
                      Nothing -> L.reverse rev
          )
   in go IS.empty [] names

inferProdFieldDemands ::
  IntMap (String, [Bool]) ->
  EvalContext ->
  IntSet ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  Map XName A.WorkerFunction ->
  CF.ConstructorFieldFacts ->
  String ->
  [Maybe XName] ->
  IR.CoreExpr ->
  ([FieldDemand], [Int])
inferProdFieldDemands wrappers ctx staticWhnf families direct fs ctorFacts ctor fields body =
  let indexedFields = L.zip (L.range 0 (L.length fields - 1)) fields
      fieldIdxById =
        L.foldlStrict
          ( \acc (idx, opt) ->
              case opt of
                Nothing -> acc
                Just n ->
                  let next = IM.insert (IR.xNameId n) idx acc in seq next next
          )
          IM.empty
          indexedFields
      -- Analyze `body` with fields left unbound in `local` so each field force
      -- appears explicitly in `demandNames armDemand` at its true position.
      direct' =
        L.foldlStrict
          (\m opt -> case opt of Nothing -> m; Just n -> IM.delete (IR.xNameId n) m)
          direct
          fields
      armDemand = orderedDemandInWithFacts ctorFacts wrappers ctx staticWhnf families direct' fs M.empty body
      rawOrder = leadingFieldOrder fieldIdxById (A.demandNames armDemand)
      strictByOrder = IS.fromList rawOrder
      classifyField (idx, opt) =
        case opt of
          Nothing -> FAbs
          Just n ->
            let nid = IR.xNameId n
             in if L.not (occursFreeId nid body)
                  then FAbs
                  else
                    if CF.isFieldStrict ctorFacts ctor idx || IS.member idx strictByOrder
                      then FStrict
                      else FLazy
      fieldDemands = L.map classifyField indexedFields
      fieldOrder =
        L.filter
          ( \idx ->
              case L.at idx fieldDemands of
                Just FStrict -> True
                _ -> False
          )
          rawOrder
   in (fieldDemands, fieldOrder)

argRegisterWidth :: ArgDemand -> Int
argRegisterWidth d =
  case d of
    Abs -> 0
    Lazy -> 1
    HeadStrict -> 1
    ProdUnpack _ fields _ ->
      L.foldlStrict
        (\acc fd -> case fd of FAbs -> acc; FLazy -> acc + 1; FStrict -> acc + 1)
        0
        fields

-- Enforce register budget (<= maxUnboxedRegisters including captures).
-- Demotes excess ProdUnpack params back to HeadStrict deterministically.
capRegisterBudget :: Int -> [ArgDemand] -> [ArgDemand]
capRegisterBudget captureCount args =
  let totalWidth ds =
        L.foldlStrict (\acc d -> acc + argRegisterWidth d) captureCount ds
      demote rev remaining budget =
        case remaining of
          [] -> L.reverse rev
          d : rest ->
            case d of
              ProdUnpack _ _ _ ->
                let w = argRegisterWidth d
                 in if budget > maxUnboxedRegisters && w > 1
                      then demote (HeadStrict : rev) rest (budget - w + 1)
                      else demote (d : rev) rest budget
              _ -> demote (d : rev) rest budget
   in let initial = totalWidth args
       in if initial <= maxUnboxedRegisters
            then args
            else demote [] args initial

-- 2-Register Return CPR analysis (locks cross-function CprProd to arity <= 2).
fieldIsWhnfAtom :: IntSet -> Map XName A.WorkerFunction -> IR.CoreExpr -> Bool
fieldIsWhnfAtom knownWhnf fs expr =
  case expr of
    IR.CVar n -> IS.member (IR.xNameId n) knownWhnf || M.member IR.compareXName n fs
    IR.CInt _ -> True
    IR.CDouble _ -> True
    IR.CBool _ -> True
    IR.CString _ -> True
    IR.CPrim _ -> True
    IR.CCon _ -> True
    IR.CLam _ _ _ -> True
    _ -> False

classifyFieldCpr ::
  Map String (Int, Int) ->
  Map String (Int, Int) ->
  IntMap SH.ScalarHint ->
  IntSet ->
  Map XName A.WorkerFunction ->
  CF.ConstructorFieldFacts ->
  String ->
  Int ->
  IR.CoreExpr ->
  FieldCpr
classifyFieldCpr constructors families hints knownWhnf fs ctorFacts ctor idx arg =
  let isWhnf = CF.isFieldStrict ctorFacts ctor idx || fieldIsWhnfAtom knownWhnf fs arg
   in if L.not isWhnf
        then CprUnknown
        else case SH.exprHint constructors families hints arg of
          Just SH.HintDouble -> CprDouble
          _ -> CprWhnf

meetFieldCpr :: FieldCpr -> FieldCpr -> FieldCpr
meetFieldCpr a b =
  case a of
    CprUnknown -> CprUnknown
    CprWhnf ->
      case b of
        CprUnknown -> CprUnknown
        CprWhnf -> CprWhnf
        CprDouble -> CprWhnf
    CprDouble ->
      case b of
        CprDouble -> CprDouble
        CprWhnf -> CprWhnf
        CprUnknown -> CprUnknown

data ReturnScan = ReturnScan (Map String (Int, Int)) (Map String [FieldCpr]) (Set XName)

mergeFieldCprLists :: [FieldCpr] -> [FieldCpr] -> [FieldCpr]
mergeFieldCprLists xs ys =
  case xs of
    [] -> []
    a : ar ->
      case ys of
        [] -> []
        b : br -> meetFieldCpr a b : mergeFieldCprLists ar br

compatibleReturnCtors :: Map String (Int, Int) -> Bool
compatibleReturnCtors ctors =
  case M.toList ctors of
    [] -> True
    [(_, (_, arity))] -> arity == 0 || arity == 1 || arity == 2
    [(_, (t1, a1)), (_, (t2, a2))] ->
      t1 /= t2 && (a1 == 0 || a1 == 1) && (a2 == 0 || a2 == 1)
    _ -> False

mergeReturnScan :: ReturnScan -> ReturnScan -> Maybe ReturnScan
mergeReturnScan (ReturnScan c1 f1 k1) (ReturnScan c2 f2 k2) =
  let ctors = M.union compareString c1 c2
      fields = M.unionWith compareString mergeFieldCprLists f1 f2
      calls = S.union IR.compareXName k1 k2
   in if M.size ctors <= 2 && S.size calls <= 64 && compatibleReturnCtors ctors
        then Just (ReturnScan ctors fields calls)
        else Nothing

-- Unified CoreExpr return-CPR scanner supporting CJoin/CJoinRec/CJump,
-- nullary/saturated constructors, IR.isSeqCore / PSeq, and exact wrapperIds.
scanReturnCpr ::
  Map String (Int, Int) ->
  Map String (Int, Int) ->
  IntMap SH.ScalarHint ->
  CF.ConstructorFieldFacts ->
  IntMap (String, [Bool]) ->
  Map XName A.WorkerFunction ->
  IntSet ->
  IntSet ->
  IR.CoreExpr ->
  Maybe ReturnScan
scanReturnCpr constructors families hints ctorFacts wrappers fs activeJoins knownWhnf expr =
  let ctorResult cname strictBitsOpt args =
        case M.lookup compareString cname constructors of
          Just (tag, arity) ->
            if tag >= 0 && (arity == 0 || arity == 1 || arity == 2) && L.length args == arity
              then
                let fcprs =
                      L.map
                        ( \(idx, arg) ->
                            let base = classifyFieldCpr constructors families hints knownWhnf fs ctorFacts cname idx arg
                                forced =
                                  case strictBitsOpt of
                                    Just bits -> L.fromMaybe False (L.at idx bits)
                                    Nothing -> False
                             in if forced then case base of CprUnknown -> CprWhnf; _ -> base else base
                        )
                        (L.zip (L.range 0 (arity - 1)) args)
                 in Just (ReturnScan (M.singleton cname (tag, arity)) (M.singleton cname fcprs) S.empty)
              else Nothing
          Nothing -> Nothing
   in case expr of
        IR.CLet n _ rhs body ->
          let nid = IR.xNameId n
              nextKnown =
                if fieldIsWhnfAtom knownWhnf fs rhs
                  then IS.insert nid knownWhnf
                  else IS.delete nid knownWhnf
           in scanReturnCpr constructors families hints ctorFacts wrappers fs activeJoins nextKnown body
        IR.CLetRec defs body ->
          let nextKnown = L.foldlStrict (\k (n, _, _) -> IS.delete (IR.xNameId n) k) knownWhnf defs
           in scanReturnCpr constructors families hints ctorFacts wrappers fs activeJoins nextKnown body
        IR.CJoin _ j _ rhs body ->
          let nextJoins = IS.insert (IR.xNameId j) activeJoins
           in case scanReturnCpr constructors families hints ctorFacts wrappers fs activeJoins knownWhnf rhs of
                Nothing -> Nothing
                Just rScan ->
                  case scanReturnCpr constructors families hints ctorFacts wrappers fs nextJoins knownWhnf body of
                    Nothing -> Nothing
                    Just bScan -> mergeReturnScan rScan bScan
        IR.CJoinRec _ defs body ->
          let nextJoins = L.foldlStrict (\s (j, _, _) -> IS.insert (IR.xNameId j) s) activeJoins defs
              scanDef acc (_, _, rhs) =
                case acc of
                  Nothing -> Nothing
                  Just prev ->
                    case scanReturnCpr constructors families hints ctorFacts wrappers fs nextJoins knownWhnf rhs of
                      Nothing -> Nothing
                      Just rScan -> mergeReturnScan prev rScan
           in case L.foldlStrict scanDef (Just (ReturnScan M.empty M.empty S.empty)) defs of
                Nothing -> Nothing
                Just defsScan ->
                  case scanReturnCpr constructors families hints ctorFacts wrappers fs nextJoins knownWhnf body of
                    Nothing -> Nothing
                    Just bodyScan -> mergeReturnScan defsScan bodyScan
        IR.CJump j _ ->
          if IS.member (IR.xNameId j) activeJoins
            then Just (ReturnScan M.empty M.empty S.empty)
            else Nothing
        IR.CCase _ mb _ alts ->
          case IR.isSeqCore expr of
            Just (first, second) ->
              let nextKnown =
                    case first of
                      IR.CVar n -> IS.insert (IR.xNameId n) knownWhnf
                      _ -> knownWhnf
               in scanReturnCpr constructors families hints ctorFacts wrappers fs activeJoins nextKnown second
            Nothing ->
              case alts of
                [] -> Nothing
                _ ->
                  let baseKnown =
                        case mb of
                          Just n -> IS.insert (IR.xNameId n) knownWhnf
                          Nothing -> knownWhnf
                   in L.foldlStrict
                        ( \acc (IR.CoreAlt pat body) ->
                            case acc of
                              Nothing -> Nothing
                              Just prev ->
                                let armKnown =
                                      case pat of
                                        XDefaultPattern (Just n) -> IS.insert (IR.xNameId n) baseKnown
                                        XConstructorPattern cname fields ->
                                          L.foldlStrict
                                            ( \k (idx, opt) ->
                                                case opt of
                                                  Just n ->
                                                    if CF.isFieldStrict ctorFacts cname idx
                                                      then IS.insert (IR.xNameId n) k
                                                      else k
                                                  Nothing -> k
                                            )
                                            baseKnown
                                            (L.zip (L.range 0 (L.length fields - 1)) fields)
                                        XDefaultPattern Nothing -> baseKnown
                                 in case scanReturnCpr constructors families hints ctorFacts wrappers fs activeJoins armKnown body of
                                      Nothing -> Nothing
                                      Just found -> mergeReturnScan prev found
                        )
                        (Just (ReturnScan M.empty M.empty S.empty))
                        alts
        IR.CCon cname -> ctorResult cname Nothing []
        IR.CApp _ _ ->
          case IR.applications expr of
            (IR.CCon cname, args) -> ctorResult cname Nothing args
            (IR.CPrim PIfThenElse, [_, yes, no]) ->
              case scanReturnCpr constructors families hints ctorFacts wrappers fs activeJoins knownWhnf yes of
                Nothing -> Nothing
                Just l ->
                  case scanReturnCpr constructors families hints ctorFacts wrappers fs activeJoins knownWhnf no of
                    Nothing -> Nothing
                    Just r -> mergeReturnScan l r
            (IR.CPrim PSeq, [first, next]) ->
              let nextKnown =
                    case first of
                      IR.CVar n -> IS.insert (IR.xNameId n) knownWhnf
                      _ -> knownWhnf
               in scanReturnCpr constructors families hints ctorFacts wrappers fs activeJoins nextKnown next
            (IR.CVar callee, args) ->
              case IM.lookup (IR.xNameId callee) wrappers of
                Just (cname, strictBits) ->
                  if L.length args == L.length strictBits
                    then ctorResult cname (Just strictBits) args
                    else Nothing
                Nothing ->
                  case M.lookup IR.compareXName callee fs of
                    Just f ->
                      if L.length args == L.length (A.parameters f)
                        then Just (ReturnScan M.empty M.empty (S.singleton callee))
                        else Nothing
                    Nothing -> Nothing
            _ -> Nothing
        IR.CVar _ -> Nothing
        IR.CLam _ _ _ -> Nothing
        IR.CInt _ -> Nothing
        IR.CDouble _ -> Nothing
        IR.CBool _ -> Nothing
        IR.CString _ -> Nothing
        IR.CPrim _ -> Nothing
        IR.CHole _ -> Nothing

classifyReturnCpr :: Map String (Int, Int) -> Map String [FieldCpr] -> ReturnCpr
classifyReturnCpr ctors fields =
  case M.toList ctors of
    [(cname, (_, arity))] ->
      if arity == 1 || arity == 2
        then CprProd cname arity (M.findWithDefault compareString (L.replicate arity CprUnknown) cname fields)
        else CprTop
    [(c1, (t1, a1)), (c2, (t2, a2))] ->
      if t1
        /= t2
        && ((a1 == 0 && a2 == 1) || (a1 == 1 && a2 == 0) || (a1 == 1 && a2 == 1))
        then CprSum1 [(c1, (t1, a1)), (c2, (t2, a2))]
        else CprTop
    _ -> CprTop

-- Verify every node in a multi-function CPR call graph can reach at least
-- one constructor return (guards against non-productive diverging sub-cycles).
isProductiveGraph :: Map XName ReturnScan -> Bool
isProductiveGraph graph =
  if M.size graph <= 1
    then True
    else
      let initial = M.map (\(ReturnScan c _ _) -> L.not (M.null c)) graph
          step cur =
            M.map
              ( \(ReturnScan c _ calls) ->
                  L.not (M.null c)
                    || L.any (\callee -> M.findWithDefault IR.compareXName False callee cur) (S.toList calls)
              )
              graph
          eqBool a b = if a then b else L.not b
          solve fuel cur =
            if fuel <= 0
              then False
              else
                let next = step cur
                 in if M.eqMap IR.eqXName eqBool cur next
                      then L.all L.snd (M.toList next)
                      else solve (fuel - 1) next
       in solve (M.size graph + 1) initial

inferReturnCpr :: IntMap (Maybe ReturnScan) -> XName -> ReturnCpr
inferReturnCpr scanMap root =
  let collect remaining budget ctors fields graph =
        case remaining of
          [] ->
            if M.null ctors || L.not (isProductiveGraph graph)
              then CprTop
              else classifyReturnCpr ctors fields
          name : rest ->
            if M.member IR.compareXName name graph
              then collect rest budget ctors fields graph
              else
                if budget <= 0
                  then CprTop
                  else case IM.lookup (IR.xNameId name) scanMap of
                    Nothing -> CprTop
                    Just Nothing -> CprTop
                    Just (Just scanned@(ReturnScan c flds calls)) ->
                      let nextCtors = M.union compareString ctors c
                          nextFields = M.unionWith compareString mergeFieldCprLists fields flds
                          nextGraph = M.insert IR.compareXName name scanned graph
                       in if M.size nextCtors > 2 || L.not (compatibleReturnCtors nextCtors)
                            then CprTop
                            else
                              collect
                                (L.append (S.toList calls) rest)
                                (budget - 1)
                                nextCtors
                                nextFields
                                nextGraph
   in collect [root] 64 M.empty M.empty M.empty

data WorkerBase = WorkerBase [ArgDemand] [XName] Bool IntSet

analyzeOneWorkerBase ::
  EvalContext ->
  IntSet ->
  Map String (Int, Int) ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  CF.ConstructorFieldFacts ->
  IntMap (String, [Bool]) ->
  Map XName A.WorkerFunction ->
  A.WorkerFunction ->
  Maybe WorkerBase
analyzeOneWorkerBase ctx staticWhnf constructors families direct ctorFacts wrappers fs f =
  let body = A.functionBody f
   in -- Fast-skip 0-parameter static data RHSs (mirrors Core.isStaticDataCore
      -- for 10 MiB BuiltinPreludeData without misclassifying \x -> x or \x y -> Pair x y).
      if L.null (A.parameters f) && Core.isStaticDataCore body
        then Nothing
        else
          let direct' = L.foldlStrict (\m p -> IM.delete (IR.xNameId p) m) direct (A.parameters f)
              rawDemand =
                orderedDemandInWithFacts ctorFacts wrappers ctx staticWhnf families direct' fs M.empty body
              restricted = A.restrictWorkerDemand f rawDemand
              prefix = A.demandNames restricted
              complete = A.demandComplete restricted
              prefixIds = IS.fromList (L.map IR.xNameId prefix)
              freeIds = collectFreeIds body
              classifyParam p =
                let pid = IR.xNameId p
                 in if L.not (IS.member pid freeIds)
                      then Abs
                      else
                        if L.not (IS.member pid prefixIds)
                          then Lazy
                          else case findDominatingProdCase constructors families pid body of
                            Just (ProdCaseSite ctor fields armBody) ->
                              case inferProdFieldDemands wrappers ctx staticWhnf families direct' fs ctorFacts ctor fields armBody of
                                (fieldDemands, fieldOrder) -> ProdUnpack ctor fieldDemands fieldOrder
                            Nothing -> HeadStrict
              rawArgs = L.map classifyParam (A.parameters f)
              cappedArgs = capRegisterBudget (L.length (A.captures f)) rawArgs
           in Just (WorkerBase cappedArgs prefix complete prefixIds)

-- Public boxed wrappers need the same ordered entry prefix as the full
-- demand plan. Project it before classifying parameters and scanning return
-- CPR so a unit can publish its contract without a private layout plan.
exportWorkerPrefix ::
  IntSet ->
  Map String (Int, Int) ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  CF.ConstructorFieldFacts ->
  IntMap (String, [Bool]) ->
  Map XName A.WorkerFunction ->
  A.WorkerFunction ->
  [XName]
exportWorkerPrefix staticWhnf constructors families direct ctorFacts wrappers fs f =
  case analyzeOneWorkerBase PureValue staticWhnf constructors families direct ctorFacts wrappers fs f of
    Nothing -> []
    Just (WorkerBase _ prefix _ _) -> prefix

-- Top-level unified M2 Demand analyzer over all CoreExpr workers (empty wrapperIds convenience entry).
analyzeWorkerDemands ::
  EvalContext ->
  IntSet ->
  Map String (Int, Int) ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  CF.ConstructorFieldFacts ->
  IntMap SH.ScalarHint ->
  Map XName A.WorkerFunction ->
  Map XName WorkerDemand
analyzeWorkerDemands ctx staticWhnf constructors families direct ctorFacts hints fs =
  analyzeWorkerDemandsWithWrappers ctx staticWhnf constructors families direct ctorFacts IM.empty hints fs

-- Full unified Mini-STG Demand analyzer over join-bearing CoreExpr workers + exact wrapperIds.
-- Memoizes per-worker return CPR scans once in scanMap so mutual recursion traversal
-- never re-scans callee ASTs.
analyzeWorkerDemandsWithWrappers ::
  EvalContext ->
  IntSet ->
  Map String (Int, Int) ->
  Map String (Int, Int) ->
  IntMap (Int, [Int]) ->
  CF.ConstructorFieldFacts ->
  IntMap (String, [Bool]) ->
  IntMap SH.ScalarHint ->
  Map XName A.WorkerFunction ->
  Map XName WorkerDemand
analyzeWorkerDemandsWithWrappers ctx staticWhnf constructors families direct ctorFacts wrappers hints fs =
  let baseMap =
        M.map
          ( \f ->
              analyzeOneWorkerBase
                ctx
                staticWhnf
                constructors
                families
                direct
                ctorFacts
                wrappers
                fs
                f
          )
          fs
      scanMap =
        L.foldlStrict
          ( \acc (name, f) ->
              let nid = IR.xNameId name
                  scanned =
                    case M.lookup IR.compareXName name baseMap of
                      Just (Just (WorkerBase _ _ _ prefixIds)) ->
                        if IR.remainingSize 512 (A.functionBody f) < 0
                          then Nothing
                          else scanReturnCpr constructors families hints ctorFacts wrappers fs IS.empty prefixIds (A.functionBody f)
                      _ -> Nothing
                  next = IM.insert nid scanned acc
               in seq next next
          )
          IM.empty
          (M.toList fs)
   in M.mapWithKey
        ( \name _ ->
            case M.lookup IR.compareXName name baseMap of
              Just (Just (WorkerBase cappedArgs prefix complete _)) ->
                WorkerDemand cappedArgs prefix complete (inferReturnCpr scanMap name)
              _ -> WorkerDemand [] [] True CprTop
        )
        fs

-- Build the exact call-site evaluation schedule from wdOrderedPrefix,
-- interleaving parameters and strict captures in exact entry order
-- (preserving panic order for #226 INDEX and capture-vs-param order).
callSiteEvalPlanWithCaptures :: [XName] -> [XName] -> WorkerDemand -> [EvalStep]
callSiteEvalPlanWithCaptures captures params demand =
  let paramIndex =
        L.foldlStrict
          (\acc (idx, p) -> IM.insert (IR.xNameId p) idx acc)
          IM.empty
          (L.zip (L.range 0 (L.length params - 1)) params)
      captureIndex =
        L.foldlStrict
          (\acc (idx, c) -> IM.insert (IR.xNameId c) idx acc)
          IM.empty
          (L.zip (L.range 0 (L.length captures - 1)) captures)
      args = wdArgs demand
      argByIdx =
        L.foldlStrict
          (\acc (idx, ad) -> let next = IM.insert idx ad acc in seq next next)
          IM.empty
          (L.zip (L.range 0 (L.length args - 1)) args)
      stepFor p =
        let pid = IR.xNameId p
         in case IM.lookup pid paramIndex of
              Just idx ->
                case IM.lookup idx argByIdx of
                  Just (ProdUnpack ctor fieldDems fieldOrder) ->
                    Just (UnpackParam idx ctor fieldDems fieldOrder)
                  _ -> Just (ForceParam idx)
              Nothing ->
                case IM.lookup pid captureIndex of
                  Just capIdx -> Just (ForceCapture capIdx)
                  Nothing -> Nothing
   in L.mapMaybe stepFor (wdOrderedPrefix demand)

callSiteEvalPlan :: [XName] -> WorkerDemand -> [EvalStep]
callSiteEvalPlan = callSiteEvalPlanWithCaptures []

-- Iron Law 1: Locked workers (kernelIds U excluded) remain boxed; private $w
-- worker plans are emitted for non-locked workers (including exported workers
-- with crate-internal call sites, whose public ABI v9 @_w_ wrapper stays boxed)
-- that actually benefit from absence, unboxing, Double scalarization, or 2-reg CPR.
planPrivateUnbox ::
  IntSet ->
  IntMap SH.ScalarHint ->
  XName ->
  A.WorkerFunction ->
  WorkerDemand ->
  Maybe UnboxPlan
planPrivateUnbox lockedIds hints name f demand =
  if IS.member (IR.xNameId name) lockedIds
    then Nothing
    else
      let params = A.parameters f
          args = wdArgs demand
          prefixIds = IS.fromList (L.map IR.xNameId (wdOrderedPrefix demand))
          doubleParams =
            L.mapMaybe
              ( \(idx, p) ->
                  let pid = IR.xNameId p
                   in if SH.canUnboxDoubleParam hints (IS.member pid prefixIds) pid
                        then Just idx
                        else Nothing
              )
              (L.zip (L.range 0 (L.length params - 1)) params)
          hasArgGain =
            L.any
              ( \d ->
                  case d of
                    Abs -> True
                    ProdUnpack _ _ _ -> True
                    Lazy -> False
                    HeadStrict -> False
              )
              args
          hasReturnGain =
            case wdReturn demand of
              CprTop -> False
              CprProd _ _ _ -> True
              CprSum1 _ -> True
       in if hasArgGain || hasReturnGain || L.not (L.null doubleParams)
            then Just (UnboxPlan args (callSiteEvalPlanWithCaptures (A.captures f) params demand) doubleParams (wdReturn demand))
            else Nothing
