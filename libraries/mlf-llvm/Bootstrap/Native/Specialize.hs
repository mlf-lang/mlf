-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Specialize where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Scalar as Scalar
import qualified Bootstrap.Native.Verify as V
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- These are contracts of calls emitted by lowering. Generic apply and
-- primitive results are deliberately absent. Some return a lazy operand.
data Site
  = Force
  | ForceCall
  | Field
  | StringCodeAt
  | BoxInt64
  | IntegerEntry Primitive
  | PrimitiveUnary
  | PrimitivePair
  | Ready
  | Construct Int
  | Standard Int
  | Compact Bool Int
  | Allocate Bool

sites :: Map String Site
sites =
  let selected =
        [ ("mlf.force", Force),
          ("mlf.force.worker", Force),
          -- A C tail call is the final fallback in mlf.force.deferred.
          -- Re-entering that helper here would loop on APPLICATION.
          ("mlf_force", ForceCall),
          ("mlf_field", Field),
          ("mlf.code.string", StringCodeAt),
          ("mlf.box.int64", BoxInt64),
          ("mlf_add_int", IntegerEntry PAddInt),
          ("mlf_sub_int", IntegerEntry PSubInt),
          ("mlf_eq_int", IntegerEntry PEqInt),
          ("mlf_lt_int", IntegerEntry PLtInt),
          ("mlf_prim1", PrimitiveUnary),
          ("mlf_prim2", PrimitivePair),
          ("mlf.construct.1", Construct 1),
          ("mlf.construct.2", Construct 2),
          ("mlf.construct.3", Construct 3),
          ("mlf.construct.4", Construct 4),
          ("mlf.construct.5", Construct 5),
          ("mlf.construct.6", Construct 6),
          ("mlf.construct.7", Construct 7),
          ("mlf.construct.wide", Construct 0),
          ("mlf_constructor_new", Construct 0),
          ("mlf.thunk.inline", Standard 3),
          ("mlf.application.inline", Standard 4),
          ("mlf.closure.inline", Standard 5),
          ("mlf.allocate.thunk", Allocate True),
          ("mlf.allocate.closure", Allocate False)
        ]
      captures thunk = L.map (\i -> (H.captureName thunk i, Compact thunk i)) (L.range 1 7)
      known =
        [ "mlf.force.application",
          "mlf.force.enter",
          "mlf.force.deferred",
          "mlf.apply.1",
          "mlf.apply.2",
          "mlf.apply.2.multi",
          "mlf.apply.2.closure",
          "mlf.closure.multi.inline",
          "mlf_constructor",
          "mlf_constructor1",
          "mlf_constructor2",
          "mlf_constructor_fields",
          "mlf_closure",
          "mlf_closure_new",
          "mlf_closure_multi",
          "mlf_integer",
          "mlf_box_int64",
          "mlf_boolean",
          "mlf_double",
          "mlf_string",
          "mlf_string_code_at",
          "mlf_primitive",
          "mlf.length.string",
          "mlf.length.utf8",
          "mlf.eq.string",
          "mlf.compare.string",
          "mlf.unary.97",
          "mlf.unary.98",
          "mlf.unary.113",
          "mlf.unary.114",
          "mlf.unary.115"
        ]
   in M.fromList compareString (L.concat [selected, captures True, captures False, L.map (\name -> (name, Ready)) known])

callSite :: String -> Maybe Site
callSite name = case M.lookup compareString name sites of
  Just ForceCall -> Just Force
  site -> site

readyResult :: Site -> Bool
readyResult site = case site of
  Field -> False
  PrimitiveUnary -> False
  PrimitivePair -> False
  Standard tag -> tag == 5
  Compact thunk _ -> L.not thunk
  Allocate thunk -> L.not thunk
  _ -> True

-- Each entry maps a value to its already evaluated result. Do not replace
-- ordinary uses of the original value, which might still address the thunk.
forced :: IntMap LowValue -> LowValue -> Maybe LowValue
forced known value = case value of
  LImm n -> if andInt n 15 == 0 then Nothing else Just value
  LReg r -> IM.lookup r known
  _ -> Nothing

remember :: Int -> LowValue -> IntMap LowValue -> IntMap LowValue
remember dest source known =
  let extended = IM.insert dest (LReg dest) known
   in case source of
        LReg r -> IM.insert r (LReg dest) extended
        _ -> extended

-- Object words in layout order, before alignment padding. A failed bump
-- calls the original helper with all inputs still live. A successful bump
-- initializes every field before the join and contains no safepoint.
data Object = Object Bool [(LowType, LowValue)]

header :: Int -> (LowType, LowValue)
header n = (LI64, LImm n)

constructor :: Int -> [(LowType, LowValue)] -> Maybe Object
constructor width args = case args of
  (LI64, LImm identity) : fields ->
    if identity < 0 || identity >= 140737488355328
      then Nothing
      else
        let packed n values = Just (Object True (header (identity * 65536 + n * 256 + 12) : values))
         in if width > 0
              then if L.length fields == width then packed width fields else Nothing
              else case fields of
                [(LI64, LImm count)] -> if count >= 3 && count <= 7 then packed count (L.replicate count (header 0)) else Nothing
                _ -> Nothing
  _ -> Nothing

compact :: Bool -> Int -> (LowType, LowValue) -> [(LowType, LowValue)] -> Maybe Object
compact thunk size code fields =
  let tag = if thunk then 3 else 5
   in Just (Object (L.not thunk) (header (tag + 65536 * size) : code : fields))

staticSymbol :: LowValue -> Bool
staticSymbol value = case value of
  LSymbol _ -> True
  _ -> False

object :: Site -> [(LowType, LowValue)] -> Maybe Object
object site args = case site of
  Construct width -> constructor width args
  Standard tag ->
    if tag == 3 || tag == 5
      then case args of
        [code@(_, codeVal), env] ->
          if staticSymbol codeVal
            then Just (Object (readyResult site) [header tag, code, env, header 0])
            else Nothing
        _ -> Nothing
      else
        if tag == 4
          then case args of
            [fn, arg] -> Just (Object (readyResult site) [header tag, fn, arg, header 0])
            _ -> Nothing
          else Nothing
  Compact thunk width -> case args of
    code@(_, codeVal) : fields ->
      if staticSymbol codeVal && L.length fields == width
        then compact thunk width code fields
        else Nothing
    _ -> Nothing
  Allocate thunk -> case args of
    [code@(_, codeVal), (LI64, LImm n)] ->
      if staticSymbol codeVal
        then
          if n > 0 && n <= 7
            then compact thunk n code (L.replicate n (header 0))
            else if n == 0 then compact thunk 0 code [header 0, header 0] else Nothing
        else Nothing
    _ -> Nothing
  _ -> Nothing

-- Separate per-category budgets prevent allocation batches from starving
-- force or scalar/field specialization while capping inline LTryBump growth.
data Budget = Budget !Int !Int !Int

-- Strict per-dominator facts: Ready (WHNF) and Small (tagged odd 63-bit Int)
-- are kept strictly separate so forcing a register never marks the original
-- thunk handle as Small, and non-int Ready values never enter Small.
data Facts = Facts !(IntMap LowValue) !IntSet

emptyFacts :: Facts
emptyFacts = Facts IM.empty IS.empty

markReady :: Int -> Facts -> Facts
markReady dest (Facts known smalls) =
  let k' = IM.insert dest (LReg dest) known
   in seq k' (Facts k' smalls)

markSmall :: Int -> Facts -> Facts
markSmall dest (Facts known smalls) =
  let k' = IM.insert dest (LReg dest) known
      s' = IS.insert dest smalls
   in seq k' (seq s' (Facts k' s'))

isKnownSmall :: IntSet -> LowValue -> Bool
isKnownSmall smalls value = case value of
  LImm n -> andInt n 1 == 1
  LReg r -> IS.member r smalls
  _ -> False

-- Helper/runtime names whose return value on every normal returning path is
-- guaranteed by runtime/mlf_runtime_core.c to be a tagged SmallInt.
smallReturningName :: String -> Bool
smallReturningName name =
  eqString name "mlf.compare.string"
    || eqString name "mlf.code.string"
    || eqString name "mlf_string_code_at"
    || eqString name "mlf.unary.97"
    || eqString name "mlf.unary.98"
    || eqString name "mlf.unary.113"
    || eqString name "mlf.unary.114"
    || eqString name "mlf.unary.115"

-- New value ids and labels are above every existing definition, including
-- block parameters. Only original instructions are visited.
data Stream = Stream (IntMap Bool) !Int !Int !Budget ![LowBlock]

data RewriteDone = RewriteDone !Stream !Facts

data WalkState = WalkState !Stream !(IntMap Facts)

-- This map is lazy. Only candidate fusions need to traverse the uses.
singleUses :: [LowBlock] -> IntMap Bool
singleUses blocks =
  let register value = case value of
        LReg r -> [r]
        _ -> []
      add seen r = IM.insertWith (\_ _ -> False) r True seen
   in L.foldlStrict add IM.empty (H.references register blocks)

nextValue :: Int -> [(Int, LowType)] -> Int
nextValue = L.foldlStrict (\high (r, _) -> L.max high (r + 1))

nextBlockValue :: Int -> LowBlock -> Int
nextBlockValue high (LowBlock _ params ops _) =
  L.foldlStrict (\n inst -> nextValue n (V.definitions inst)) (nextValue high params) ops

specialize :: LowFunction -> LowFunction
specialize = specializeWithBudget (Budget 1024 256 64)

specializeWith :: Int -> LowFunction -> LowFunction
specializeWith budget = specializeWithBudget (Budget budget budget budget)

-- Index original blocks only when every label is non-negative and unique so
-- malformed CFGs bypass RPO and reach Verify intact.
indexUniqueBlocks :: [LowBlock] -> Maybe (IntMap LowBlock)
indexUniqueBlocks = go IM.empty
  where
    go acc remaining =
      seq
        acc
        ( case remaining of
            [] -> Just acc
            blk@(LowBlock i _ _ _) : more ->
              if i < 0 || IM.member i acc
                then Nothing
                else let next = IM.insert i blk acc in seq next (go next more)
        )

specializeWithBudget :: Budget -> LowFunction -> LowFunction
specializeWithBudget budget fn@(LowFunction name exported params results blocks) =
  let value = L.foldlStrict nextBlockValue (nextValue 0 params) blocks
      label = L.foldlStrict (\n (LowBlock i _ _ _) -> L.max n (i + 1)) 0 blocks
      start = Stream (singleUses blocks) value label budget []
      finishStream doneSt = case doneSt of
        Stream _ _ _ _ done -> LowFunction name exported params results (L.reverse done)
   in case blocks of
        [] -> fn
        [only@(LowBlock entryLbl _ _ term)] ->
          if entryLbl >= 0 && L.all (\(LowEdge j _) -> j == entryLbl) (V.edges term)
            then case rewriteBlockWith emptyFacts start only of
              RewriteDone nextSt _ -> finishStream nextSt
            else fn
        LowBlock entryLbl _ _ _ : _ -> case indexUniqueBlocks blocks of
          Nothing -> fn
          Just blockMap -> case V.domOrder entryLbl blockMap of
            Left _ -> fn
            Right (rpoOrder, incoming) -> case rpoOrder of
              first : sorted ->
                if first /= entryLbl
                  then fn
                  else
                    let idomMap = V.domParents entryLbl sorted incoming
                        visit (WalkState st exitMap) lbl =
                          case IM.lookup lbl blockMap of
                            Nothing -> WalkState st exitMap
                            Just blk ->
                              let inFacts =
                                    if lbl == entryLbl
                                      then emptyFacts
                                      else case IM.lookup lbl idomMap of
                                        Just (V.DomLink _ idom) -> IM.findWithDefault emptyFacts idom exitMap
                                        Nothing -> emptyFacts
                               in case rewriteBlockWith inFacts st blk of
                                    RewriteDone nextSt outFacts ->
                                      let nextExit = seq outFacts (IM.insert lbl outFacts exitMap)
                                       in seq nextExit (WalkState nextSt nextExit)
                     in case L.foldlStrict visit (WalkState start IM.empty) rpoOrder of
                          WalkState doneSt _ -> finishStream doneSt
              [] -> fn

data BlockHead = BlockHead !Int ![(Int, LowType)] ![LowInst]

revAppend :: [LowInst] -> [LowInst] -> [LowInst]
revAppend rev extra = L.foldlStrict (\acc x -> x : acc) extra rev

closeBlock :: BlockHead -> [LowInst] -> LowTerm -> LowBlock
closeBlock (BlockHead label params rev) extra exit =
  LowBlock label params (revAppend rev extra) exit

data RewriteStep
  = KeepOp !Facts !LowInst
  | EmitInline !Stream !Facts ![LowInst] ![LowInst]
  | SplitAt !Stream !Int ![(Int, LowType)] !Facts ![LowInst]
  | InitEnv ![LowInst] ![LowInst]
  | FinishBlock !RewriteDone

needsStep :: LowInst -> Bool
needsStep inst = case inst of
  LCopy _ LGc _ -> True
  LUnary _ LI64 LClz _ -> True
  LUnary _ LI64 LCtz _ -> True
  LUnary _ LI64 LPopCount _ -> True
  LCall _ (LSymbol _) _ -> True
  _ -> False

finishBlock :: Stream -> Int -> [(Int, LowType)] -> [LowInst] -> Facts -> LowTerm -> RewriteDone
finishBlock (Stream uses base next budget@(Budget forceFuel scalarFuel allocFuel) done) label params rev facts@(Facts known _) term =
  let finish exit =
        let blk = LowBlock label params (revAppend rev []) exit
            nextDone = blk : done
         in seq blk (seq nextDone (RewriteDone (Stream uses base next budget nextDone) facts))
   in case term of
        LTail (LSymbol name) [(LGc, x)] -> case M.lookup compareString name sites of
          Just Force -> case forced known x of
            Just result -> finish (LRet [result])
            Nothing ->
              if forceFuel <= 0
                then finish term
                else
                  let entry = closeBlock (BlockHead label params rev) (H.readyTest base x) (H.branch (base + 2) next (next + 1))
                      fast = H.block next [] (LRet [x])
                      slow = H.block (next + 1) [] (LTail (LSymbol "mlf.force.deferred") [(LGc, x)])
                      nextBudget = Budget (forceFuel - 1) scalarFuel allocFuel
                   in seq nextBudget (RewriteDone (Stream uses (base + 3) (next + 2) nextBudget (slow : fast : entry : done)) facts)
          _ -> finish term
        _ -> finish term

stepInst :: Stream -> Int -> [(Int, LowType)] -> [LowInst] -> Facts -> LowInst -> [LowInst] -> LowTerm -> RewriteStep
stepInst stream@(Stream uses base next (Budget forceFuel scalarFuel allocFuel) done) label params rev facts@(Facts known smalls) inst rest term =
  case inst of
    LCopy dest LGc x ->
      let nextKnown = case forced known x of
            Just ready -> IM.insert dest ready known
            Nothing -> known
          nextSmalls = if isKnownSmall smalls x then IS.insert dest smalls else smalls
          nextFacts = seq nextKnown (seq nextSmalls (Facts nextKnown nextSmalls))
       in KeepOp nextFacts inst
    LCall [(dest, LPtr)] (LSymbol name) [(LI64, LImm size)] ->
      if size > 1 && size <= 4294967295 && eqString name "mlf_env_new"
        then case initializeEnv dest size known 0 False (inst : rev) rest of
          Nothing -> KeepOp facts inst
          Just (Initialized output remaining) -> InitEnv output remaining
        else KeepOp facts inst
    LUnary dest LI64 op _ ->
      case op of
        LClz -> KeepOp (Facts known (IS.insert dest smalls)) inst
        LCtz -> KeepOp (Facts known (IS.insert dest smalls)) inst
        LPopCount -> KeepOp (Facts known (IS.insert dest smalls)) inst
        _ -> KeepOp facts inst
    LCall [(dest, LI64)] (LSymbol name) [(LGc, value)] ->
      if eqString name "mlf_tag"
        then case value of
          LImm bits ->
            if andInt bits 7 == 4
              then KeepOp facts (LCopy dest LI64 (LImm (unsignedShiftRInt bits 3)))
              else KeepOp facts inst
          _ ->
            if scalarFuel >= 3
              then readTag stream (BlockHead label params rev) facts dest value rest
              else KeepOp facts (H.helperCall dest "mlf.tag" [value])
        else
          if eqString name "mlf.unbox.int64"
            then case value of
              LImm bits ->
                if andInt bits 1 == 1
                  then KeepOp (Facts known (IS.insert dest smalls)) (LCopy dest LI64 (LImm (shiftRInt bits 1)))
                  else KeepOp facts inst
              LReg _ ->
                if isKnownSmall smalls value && scalarFuel >= 1
                  then
                    let b' = Budget forceFuel (scalarFuel - 1) allocFuel
                     in seq b' (EmitInline (Stream uses (base + 1) next b' done) (Facts known (IS.insert dest smalls)) [LUnary base LI64 (LBitcast LGc) value, LBin dest LI64 LAShr (LReg base) (LImm 1)] rest)
                  else
                    if L.not (isKnownSmall smalls value) && scalarFuel >= 2
                      then
                        let r i = LReg (base + i)
                            entry = closeBlock (BlockHead label params rev) [LUnary base LI64 (LBitcast LGc) value, LBin (base + 1) LI64 LAnd (r 0) (LImm 1), LCmp (base + 2) LI64 LNe (r 1) (LImm 0)] (H.branch (base + 2) next (next + 1))
                            fast = H.block next [LBin (base + 3) LI64 LAShr (r 0) (LImm 1)] (LJump (LowEdge (next + 2) [r 3]))
                            slow = H.block (next + 1) [LCall [(base + 4, LI64)] (LSymbol "mlf.unbox.int64") [(LGc, value)]] (LJump (LowEdge (next + 2) [r 4]))
                            b' = Budget forceFuel (scalarFuel - 2) allocFuel
                         in seq b' (SplitAt (Stream uses (base + 5) (next + 3) b' (slow : fast : entry : done)) (next + 2) [(dest, LI64)] facts rest)
                      else KeepOp facts inst
              _ -> KeepOp facts inst
            else KeepOp facts inst
    LCall [(dest, LGc)] target@(LSymbol name) args -> case callSite name of
      Nothing -> KeepOp facts inst
      Just (IntegerEntry p) -> case args of
        [(LGc, x), (LGc, y)] -> case Scalar.integerOp p of
          Just op -> integerCall stream (BlockHead label params rev) facts dest target args p op x y rest term
          Nothing -> KeepOp facts inst
        _ -> KeepOp facts inst
      Just PrimitiveUnary -> case args of
        [(LI64, LImm code), (LGc, x)] -> case IM.lookup code unaryOps of
          Just (p, op) -> unaryCall stream (BlockHead label params rev) facts dest target args p op x rest
          Nothing -> KeepOp facts inst
        _ -> KeepOp facts inst
      Just PrimitivePair -> case args of
        [(LI64, LImm code), (LGc, x), (LGc, y)] -> case IM.lookup code integerOps of
          Just (PMulInt, op) ->
            let headBlk = BlockHead label params rev
             in case maskedProduct stream headBlk facts dest inst x y rest of
                  Just step -> step
                  Nothing -> integerCall stream headBlk facts dest target args PMulInt op x y rest term
          Just (p, op) -> integerCall stream (BlockHead label params rev) facts dest target args p op x y rest term
          Nothing ->
            if code == 50
              then KeepOp (markSmall dest facts) inst
              else KeepOp facts inst
        _ -> KeepOp facts inst
      Just Field -> case args of
        [(LGc, obj), (LI64, ix)] -> case (obj, ix) of
          (LReg r, LImm index) ->
            if scalarFuel >= 3 && fieldIndex index
              then readFields stream (BlockHead label params rev) facts r (dest, index) rest
              else KeepOp facts (H.helperCall dest "mlf.field" [obj, ix])
          _ -> KeepOp facts (H.helperCall dest "mlf.field" [obj, ix])
        _ -> KeepOp facts inst
      Just StringCodeAt -> case args of
        [(LGc, str), (LGc, ix)] ->
          stringCodeAtCall stream (BlockHead label params rev) facts dest str ix rest
        _ -> KeepOp facts inst
      Just BoxInt64 -> case args of
        [(LI64, raw)] ->
          let readyFacts = markReady dest facts
           in case raw of
                LImm n ->
                  if n >= (0 - 4611686018427387904) && n < 4611686018427387904
                    then KeepOp (markSmall dest facts) (LCopy dest LGc (LImm (orInt (shiftLInt n 1) 1)))
                    else KeepOp readyFacts inst
                LReg rId ->
                  if IS.member rId smalls && scalarFuel >= 1
                    then
                      let b' = Budget forceFuel (scalarFuel - 1) allocFuel
                       in seq b' (EmitInline (Stream uses (base + 2) next b' done) (markSmall dest facts) [LBin base LI64 LShl raw (LImm 1), LBin (base + 1) LI64 LOr (LReg base) (LImm 1), LUnary dest LGc (LBitcast LI64) (LReg (base + 1))] rest)
                    else
                      if L.not (IS.member rId smalls) && scalarFuel >= 2
                        then
                          let r i = LReg (base + i)
                              entry = closeBlock (BlockHead label params rev) [LOverflow base (base + 1) LAdd raw raw] (H.branch (base + 1) (next + 1) next)
                              fast = H.block next [LBin (base + 2) LI64 LOr (r 0) (LImm 1), LUnary (base + 3) LGc (LBitcast LI64) (r 2)] (LJump (LowEdge (next + 2) [r 3]))
                              slow = H.block (next + 1) [R.runtimeCall (base + 4) "mlf_box_int64" [raw]] (LJump (LowEdge (next + 2) [r 4]))
                              b' = Budget forceFuel (scalarFuel - 2) allocFuel
                           in seq b' (SplitAt (Stream uses (base + 5) (next + 3) b' (slow : fast : entry : done)) (next + 2) [(dest, LGc)] readyFacts rest)
                        else KeepOp readyFacts inst
                _ -> KeepOp readyFacts inst
        _ -> KeepOp facts inst
      Just Force -> case args of
        [(LGc, x)] ->
          let nextKnown = remember dest x known
           in case forced known x of
                Just result ->
                  let nextSmalls = if isKnownSmall smalls result then IS.insert dest smalls else smalls
                      nextFacts = seq nextKnown (seq nextSmalls (Facts nextKnown nextSmalls))
                   in KeepOp nextFacts (LCopy dest LGc result)
                Nothing ->
                  let nextFacts = seq nextKnown (Facts nextKnown smalls)
                   in if forceFuel <= 0
                        then KeepOp nextFacts (H.helperCall dest "mlf.force" [x])
                        else
                          let join = next + 1
                              entry = closeBlock (BlockHead label params rev) (H.readyTest base x) (LBranch (LReg (base + 2)) (LowEdge join [x]) (LowEdge next []))
                              fallback = H.helperCall (base + 3) "mlf.force.deferred" [x]
                              slow = H.block next [fallback] (LJump (LowEdge join [LReg (base + 3)]))
                              nextBudget = Budget (forceFuel - 1) scalarFuel allocFuel
                              more = Stream uses (base + 4) (next + 2) nextBudget (slow : entry : done)
                           in seq nextBudget (SplitAt more join [(dest, LGc)] nextFacts rest)
        _ -> KeepOp facts inst
      Just site ->
        let nextFacts =
              if smallReturningName name
                then markSmall dest facts
                else if readyResult site then markReady dest facts else facts
         in if allocFuel < 4
              then KeepOp nextFacts inst
              else case object site args of
                Nothing -> KeepOp nextFacts inst
                Just obj -> allocate stream (BlockHead label params rev) facts (Request dest target args obj) rest
    _ -> KeepOp facts inst

rewriteBlockWith :: Facts -> Stream -> LowBlock -> RewriteDone
rewriteBlockWith inFacts stream (LowBlock label params ops term) =
  rewrite stream label params [] inFacts ops term

rewrite :: Stream -> Int -> [(Int, LowType)] -> [LowInst] -> Facts -> [LowInst] -> LowTerm -> RewriteDone
rewrite stream label params rev facts ops term =
  seq
    facts
    ( seq
        rev
        ( case ops of
            [] -> finishBlock stream label params rev facts term
            inst : rest ->
              if needsStep inst
                then case stepInst stream label params rev facts inst rest term of
                  KeepOp nextFacts op ->
                    let nextRev = op : rev
                     in seq nextFacts (seq nextRev (rewrite stream label params nextRev nextFacts rest term))
                  EmitInline more nextFacts emitted remaining ->
                    let nextRev = L.foldlStrict (\acc op -> op : acc) rev emitted
                     in seq nextFacts (seq nextRev (rewrite more label params nextRev nextFacts remaining term))
                  SplitAt more join joinParams nextFacts remaining ->
                    seq nextFacts (rewrite more join joinParams [] nextFacts remaining term)
                  InitEnv nextRev remaining ->
                    seq nextRev (rewrite stream label params nextRev facts remaining term)
                  FinishBlock res -> res
                else
                  let nextRev = inst : rev
                   in seq nextRev (rewrite stream label params nextRev facts rest term)
        )
    )

-- Only consecutive allocating calls can share the cursor check. All
-- intervening instructions, including stores and ordinary calls, stop the
-- run. Earlier results may be used in later initializers on either path.
data Request = Request Int LowValue [(LowType, LowValue)] Object

-- At byte offset from the original cursor. The value id reserves a
-- temporary, a fast result and a slow result. Original destination ids
-- become block parameters at the common continuation.
data Member = Member Int Int Request

objectBytes :: Object -> Int
objectBytes (Object _ fields) = andInt (8 * L.length fields + 15) (0 - 16)

collect :: Int -> Int -> Int -> Request -> [LowInst] -> ([Member], [LowInst])
collect room reg offset req@(Request _ _ _ obj) ops =
  let member = Member reg offset req
      stop = ([member], ops)
   in if room <= 1
        then stop
        else case ops of
          LCall [(dest, LGc)] target@(LSymbol name) args : rest ->
            case callSite name of
              Nothing -> stop
              Just site -> case object site args of
                Nothing -> stop
                Just next -> case collect (room - 1) (reg + 3) (offset + objectBytes obj) (Request dest target args next) rest of
                  (more, remaining) -> (member : more, remaining)
          _ -> stop

resultId :: Member -> Int
resultId (Member _ _ (Request dest _ _ _)) = dest

memberReady :: IntMap LowValue -> Member -> IntMap LowValue
memberReady known (Member _ _ (Request dest _ _ (Object whnf _))) =
  if whnf then IM.insert dest (LReg dest) known else known

rename :: [(Int, LowValue)] -> LowValue -> LowValue
rename env v = case v of
  LReg r -> case L.lookup eqInt r env of
    Just found -> found
    Nothing -> v
  _ -> v

writeMember :: LowValue -> [(Int, LowValue)] -> Member -> [LowInst]
writeMember raw env (Member reg offset (Request _ _ _ obj@(Object whnf fields))) =
  let handle = offset + (if whnf then 8 else 0)
      value =
        if handle == 0
          then [LUnary (reg + 1) LGc (LBitcast LPtr) raw]
          else
            [ LBin reg LPtr LAdd raw (LImm handle),
              LUnary (reg + 1) LGc (LBitcast LPtr) (LReg reg)
            ]
      words = L.length fields
      bytes = objectBytes obj
      store (i, (t, v)) = LStore t (rename env v) raw (offset + 8 * i)
      stores = L.map store (L.zip (L.range 0 (words - 1)) fields)
      pad = if bytes > 8 * words then [LStore LI64 (LImm 0) raw (offset + bytes - 8)] else []
   in L.concat [stores, pad, value]

callMember :: [(Int, LowValue)] -> Member -> LowInst
callMember env (Member reg _ (Request _ target args _)) =
  LCall [(reg + 2, LGc)] target (L.map (\(t, v) -> (t, rename env v)) args)

-- At most six adjacent objects of at most 80 bytes each. Test that every
-- start bit fits one bitmap word before performing any store. A miss uses
-- the ordinary sequence of calls, so a partial batch is never visible.
allocate :: Stream -> BlockHead -> Facts -> Request -> [LowInst] -> RewriteStep
allocate (Stream uses base next (Budget forceFuel scalarFuel allocFuel) done) headBlk (Facts known smalls) req rest =
  case collect (L.min 6 (allocFuel - 3)) (base + 1) 0 req rest of
    (members, remaining) ->
      let count = L.length members
          join = next + 2
          ids = L.map resultId members
          params = L.map (\dest -> (dest, LGc)) ids
          fastResults = L.map (\(Member r _ _) -> LReg (r + 1)) members
          slowResults = L.map (\(Member r _ _) -> LReg (r + 2)) members
          fastEnv = L.zip ids fastResults
          slowEnv = L.zip ids slowResults
          bit mask (Member _ off _) = orInt mask (shiftLInt 1 (quotInt off 16))
          mask = L.foldlStrict bit 0 members
          raw = LReg base
          stores = L.concatMap (writeMember raw fastEnv) members
          calls = L.map (callMember slowEnv) members
          nextKnown = L.foldlStrict memberReady known members
          nextFacts = seq nextKnown (Facts nextKnown smalls)
          nextBudget = Budget forceFuel scalarFuel (allocFuel - 3 - count)
          more entry fast slow = Stream uses (base + 1 + 3 * count) (next + 3) nextBudget (slow : fast : entry : done)
       in case L.last members of
            Member _ lastStart (Request _ _ _ lastObject) ->
              let bytes = lastStart + objectBytes lastObject
                  entry = closeBlock headBlk [] (LTryBump bytes mask next (next + 1))
                  fast = LowBlock next [(base, LPtr)] stores (LJump (LowEdge join fastResults))
                  slow = H.block (next + 1) calls (LJump (LowEdge join slowResults))
               in seq nextBudget (SplitAt (more entry fast slow) join params nextFacts remaining)

-- Constructor identities occupy bits 3..63 of a nullary immediate and
-- bits 16..62 of a packed or wide heap header. A partial constructor,
-- deferred cell or non-constructor must still go through the checked C
-- operation. Never inspect a header until verifying the WHNF displacement.
readTag :: Stream -> BlockHead -> Facts -> Int -> LowValue -> [LowInst] -> RewriteStep
readTag (Stream uses base next (Budget forceFuel scalarFuel allocFuel) done) headBlk facts dest value rest =
  let r i = LReg (base + i)
      join = next + 4
      result i = LowEdge join [r i]
      fallback = LowEdge (next + 3) []
      entry =
        closeBlock
          headBlk
          [ LUnary base LI64 (LBitcast LGc) value,
            LBin (base + 1) LI64 LAnd (r 0) (LImm 7),
            LCmp (base + 2) LI64 LEq (r 1) (LImm 4)
          ]
          (H.branch (base + 2) next (next + 1))
      immediate =
        H.block
          next
          [ LBin (base + 3) LI64 LLShr (r 0) (LImm 3)
          ]
          (LJump (result 3))
      heap =
        H.block
          (next + 1)
          [ LBin (base + 4) LI64 LAnd (r 0) (LImm 15),
            LCmp (base + 5) LI64 LEq (r 4) (LImm 8)
          ]
          (H.branch (base + 5) (next + 2) (next + 3))
      -- Clearing bit 4 accepts both packed (12) and wide (28).
      inspect =
        H.block
          (next + 2)
          [ LLoad (base + 6) LI64 value (0 - 8),
            LBin (base + 7) LI64 LAnd (r 6) (LImm 239),
            LCmp (base + 8) LI64 LEq (r 7) (LImm 12),
            LBin (base + 9) LI64 LLShr (r 6) (LImm 16)
          ]
          (LBranch (r 8) (result 9) fallback)
      slow =
        H.block
          (next + 3)
          [ R.runtimeCall (base + 10) "mlf_tag" [value]
          ]
          (LJump (result 10))
      nextBudget = Budget forceFuel (scalarFuel - 3) allocFuel
      more = Stream uses (base + 11) (next + 5) nextBudget (slow : inspect : heap : immediate : entry : done)
   in seq nextBudget (SplitAt more join [(dest, LI64)] facts rest)

-- Cap offsets at the naturally scaled addressing range. Larger or dynamic
-- indices continue to use the original checked field operation.
fieldIndex :: Int -> Bool
fieldIndex i = i >= 0 && i <= 4094

-- Field bindings in a case arm are consecutive and may omit unused
-- indices. Share their tag and bounds checks without crossing effects.
collectFields :: Int -> Int -> [(Int, Int)] -> [LowInst] -> ([(Int, Int)], [LowInst])
collectFields source room rev ops =
  let stop = (L.reverse rev, ops)
   in if room == 0
        then stop
        else case ops of
          LCall [(dest, LGc)] (LSymbol name) [(LGc, LReg r), (LI64, LImm index)] : rest ->
            if source == r && eqString name "mlf_field" && fieldIndex index
              then collectFields source (room - 1) ((dest, index) : rev) rest
              else stop
          _ -> stop

readFields :: Stream -> BlockHead -> Facts -> Int -> (Int, Int) -> [LowInst] -> RewriteStep
readFields (Stream uses base next (Budget forceFuel scalarFuel allocFuel) done) headBlk facts source first rest =
  case collectFields source 7 [first] rest of
    (fields, remaining) ->
      let value = LReg source
          count = L.length fields
          ids = L.range 0 (count - 1)
          reads = L.zip ids (L.map L.snd fields)
          maxIndex = L.foldlStrict (\n (_, i) -> L.max n i) 0 fields
          wide = maxIndex >= 255
          sizeType = if wide then LI64 else LI8
          join = next + 3
          fallback = LowEdge (next + 2) []
          r i = LReg (base + i)
          entry =
            closeBlock
              headBlk
              [ LUnary base LI64 (LBitcast LGc) value,
                LBin (base + 1) LI64 LAnd (r 0) (LImm 15),
                LCmp (base + 2) LI64 LEq (r 1) (LImm 8)
              ]
              (H.branch (base + 2) next (next + 2))
          -- A low index on a wide object takes the ordinary C path.
          check =
            H.block
              next
              [ LLoad (base + 3) LI8 value (0 - 8),
                LCmp (base + 4) LI8 LEq (r 3) (LImm (if wide then 28 else 12)),
                LLoad (base + 5) sizeType value (if wide then 0 else 0 - 7),
                LCmp (base + 6) sizeType LUGt (r 5) (LImm maxIndex),
                LBin (base + 7) LI1 LAnd (r 4) (r 6)
              ]
              (H.branch (base + 7) (next + 1) (next + 2))
          -- The C API diagnoses reads of uninitialized slots. A null
          -- field replays the original operations in program order, which
          -- also preserves the allowed nulls on one- and two-field cells.
          result i = base + 8 + 4 * i
          load (i, index) =
            let id = result i
                offset = 8 * index + (if wide then 8 else 0)
                test = LCmp (id + 1) LGc LNe (LReg id) (LImm 0)
                combine = if i == 0 then [] else [LBin (id + 2) LI1 LAnd (valid (i - 1)) (LReg (id + 1))]
             in LLoad id LGc value offset : test : combine
          valid i = LReg (result i + (if i == 0 then 1 else 2))
          fast =
            H.block
              (next + 1)
              (L.concatMap load reads)
              (LBranch (valid (count - 1)) (LowEdge join (L.map (\i -> LReg (result i)) ids)) fallback)
          call (i, index) = R.runtimeCall (result i + 3) "mlf_field" [value, LImm index]
          slow =
            H.block
              (next + 2)
              (L.map call reads)
              (LJump (LowEdge join (L.map (\i -> LReg (result i + 3)) ids)))
          nextBudget = Budget forceFuel (scalarFuel - 3) allocFuel
          more = Stream uses (result count) (next + 4) nextBudget (slow : fast : check : entry : done)
          params = L.map (\(dest, _) -> (dest, LGc)) fields
       in seq nextBudget (SplitAt more join params facts remaining)

-- mlf_env_new registers every old allocation as FRESH_OLD_ENV, whose
-- entire slot range the next minor GC scans. Until the first intervening
-- operation the caller has the sole reference, so initial stores need no
-- per-slot write barrier. Only accept an exact, ordered, complete run.
-- In particular, a recursive binding allocates its thunk between creating
-- and filling the environment. Its stores keep all original barriers.
data Initialized = Initialized ![LowInst] ![LowInst]

-- A capture can be lazy but cannot be NULL. When an operand might be
-- null, validate the full private environment once before publication.
-- No user code or collection can observe a partially initialized frame.
initializeEnv :: Int -> Int -> IntMap LowValue -> Int -> Bool -> [LowInst] -> [LowInst] -> Maybe Initialized
initializeEnv env size known index unchecked rev ops =
  seq
    index
    ( seq
        unchecked
        ( seq
            rev
            ( case ops of
                LCall [] (LSymbol name) [(LPtr, LReg owner), (LI64, LImm slot), (LGc, value)] : rest ->
                  if owner == env && slot == index && eqString name "mlf_env_set"
                    then
                      let write = LStore LGc value (LReg env) (8 + 8 * index)
                          output = write : rev
                          validate = unchecked || L.not (L.isJust (forced known value))
                          nextIndex = index + 1
                       in if nextIndex == size
                            then
                              let ready = if validate then H.helperCall 0 "mlf.env.check" [LReg env] : output else output
                               in seq ready (Just (Initialized ready rest))
                            else seq nextIndex (seq output (seq validate (initializeEnv env size known nextIndex validate output rest)))
                    else Nothing
                _ -> Nothing
            )
        )
    )

-- Only inline the boxed-INTEGER binary slow path for the low-site-count
-- bit/shift/unsigned-comparison primitives (avoiding ~98k cold blocks across
-- ~9,000 PEqInt/PLtInt sites; all 9 remain supported in Helpers.sharedInteger).
inlineBoxedBinary :: Primitive -> Bool
inlineBoxedBinary p = case p of
  PUnsignedLtInt -> True
  PAndInt -> True
  POrInt -> True
  PXorInt -> True
  PShiftLInt -> True
  PShiftRInt -> True
  PUnsignedShiftRInt -> True
  _ -> False

stringCodeAtCall :: Stream -> BlockHead -> Facts -> Int -> LowValue -> LowValue -> [LowInst] -> RewriteStep
stringCodeAtCall (Stream uses base next (Budget forceFuel scalarFuel allocFuel) done) headBlk facts@(Facts _ smalls) dest str ix rest =
  let nextFacts = markSmall dest facts
      shared = KeepOp nextFacts (H.helperCall dest "mlf.code.string" [str, ix])
      r i = LReg (base + i)
      validImmIx v = andInt v 1 == 1 && v >= 0
   in if scalarFuel < 3
        then shared
        else case str of
          LReg _ -> case ix of
            LImm v ->
              if validImmIx v
                then
                  let idxRaw = LImm (shiftRInt v 1)
                      slowLbl = next + 4
                      join = next + 5
                      entry =
                        closeBlock
                          headBlk
                          [ LUnary base LI64 (LBitcast LGc) str,
                            LBin (base + 1) LI64 LAnd (r 0) (LImm 15),
                            LCmp (base + 2) LI64 LEq (r 1) (LImm 8)
                          ]
                          (H.branch (base + 2) next slowLbl)
                      chkTag =
                        H.block
                          next
                          [ LLoad (base + 3) LI8 str (-8),
                            LCmp (base + 4) LI8 LEq (r 3) (LImm 8)
                          ]
                          (H.branch (base + 4) (next + 1) slowLbl)
                      chkAscii =
                        H.block
                          (next + 1)
                          [ LLoad (base + 5) LPtr str 16,
                            LCmp (base + 6) LPtr LEq (r 5) (LSymbol "mlf_ascii_string_indices")
                          ]
                          (H.branch (base + 6) (next + 2) slowLbl)
                      chkBounds =
                        H.block
                          (next + 2)
                          [ LLoad (base + 7) LI64 str 0,
                            LCmp (base + 8) LI64 LULt idxRaw (r 7)
                          ]
                          (H.branch (base + 8) (next + 3) slowLbl)
                      loadByte =
                        H.block
                          (next + 3)
                          ( L.append
                              [ LLoad (base + 9) LPtr str 8,
                                LBin (base + 10) LPtr LAdd (r 9) idxRaw,
                                LLoad (base + 11) LI8 (r 10) 0,
                                LUnary (base + 12) LI64 (LZExt LI8) (r 11)
                              ]
                              (H.tagInt (base + 13) (r 12))
                          )
                          (LJump (LowEdge join [r 15]))
                      slow = H.block slowLbl [R.runtimeCall (base + 16) "mlf_string_code_at" [str, ix]] (LJump (LowEdge join [r 16]))
                      nextBudget = Budget forceFuel (scalarFuel - 3) allocFuel
                      more = Stream uses (base + 17) (next + 6) nextBudget (slow : loadByte : chkBounds : chkAscii : chkTag : entry : done)
                   in seq nextBudget (SplitAt more join [(dest, LGc)] nextFacts rest)
                else shared
            LReg _ ->
              if isKnownSmall smalls ix
                then -- When ix is already proven SmallInt, omit the low-bit test
                -- block while retaining bitcast, signed decode, and unsigned
                -- bounds check in chkBounds before any payload access.
                  let slowLbl = next + 4
                      join = next + 5
                      entry =
                        closeBlock
                          headBlk
                          [ LUnary base LI64 (LBitcast LGc) str,
                            LBin (base + 1) LI64 LAnd (r 0) (LImm 15),
                            LCmp (base + 2) LI64 LEq (r 1) (LImm 8)
                          ]
                          (H.branch (base + 2) next slowLbl)
                      chkTag =
                        H.block
                          next
                          [ LLoad (base + 3) LI8 str (-8),
                            LCmp (base + 4) LI8 LEq (r 3) (LImm 8)
                          ]
                          (H.branch (base + 4) (next + 1) slowLbl)
                      chkAscii =
                        H.block
                          (next + 1)
                          [ LLoad (base + 5) LPtr str 16,
                            LCmp (base + 6) LPtr LEq (r 5) (LSymbol "mlf_ascii_string_indices")
                          ]
                          (H.branch (base + 6) (next + 2) slowLbl)
                      chkBounds =
                        H.block
                          (next + 2)
                          [ LUnary (base + 7) LI64 (LBitcast LGc) ix,
                            LBin (base + 8) LI64 LAShr (r 7) (LImm 1),
                            LLoad (base + 9) LI64 str 0,
                            LCmp (base + 10) LI64 LULt (r 8) (r 9)
                          ]
                          (H.branch (base + 10) (next + 3) slowLbl)
                      loadByte =
                        H.block
                          (next + 3)
                          ( L.append
                              [ LLoad (base + 11) LPtr str 8,
                                LBin (base + 12) LPtr LAdd (r 11) (r 8),
                                LLoad (base + 13) LI8 (r 12) 0,
                                LUnary (base + 14) LI64 (LZExt LI8) (r 13)
                              ]
                              (H.tagInt (base + 15) (r 14))
                          )
                          (LJump (LowEdge join [r 17]))
                      slow = H.block slowLbl [R.runtimeCall (base + 18) "mlf_string_code_at" [str, ix]] (LJump (LowEdge join [r 18]))
                      nextBudget = Budget forceFuel (scalarFuel - 3) allocFuel
                      more = Stream uses (base + 19) (next + 6) nextBudget (slow : loadByte : chkBounds : chkAscii : chkTag : entry : done)
                   in seq nextBudget (SplitAt more join [(dest, LGc)] nextFacts rest)
                else
                  let slowLbl = next + 5
                      join = next + 6
                      entry =
                        closeBlock
                          headBlk
                          [ LUnary base LI64 (LBitcast LGc) str,
                            LBin (base + 1) LI64 LAnd (r 0) (LImm 15),
                            LCmp (base + 2) LI64 LEq (r 1) (LImm 8)
                          ]
                          (H.branch (base + 2) next slowLbl)
                      chkTag =
                        H.block
                          next
                          [ LLoad (base + 3) LI8 str (-8),
                            LCmp (base + 4) LI8 LEq (r 3) (LImm 8)
                          ]
                          (H.branch (base + 4) (next + 1) slowLbl)
                      chkAscii =
                        H.block
                          (next + 1)
                          [ LLoad (base + 5) LPtr str 16,
                            LCmp (base + 6) LPtr LEq (r 5) (LSymbol "mlf_ascii_string_indices")
                          ]
                          (H.branch (base + 6) (next + 2) slowLbl)
                      chkIdx =
                        H.block
                          (next + 2)
                          [ LUnary (base + 7) LI64 (LBitcast LGc) ix,
                            LBin (base + 8) LI64 LAnd (r 7) (LImm 1),
                            LCmp (base + 9) LI64 LNe (r 8) (LImm 0)
                          ]
                          (H.branch (base + 9) (next + 3) slowLbl)
                      chkBounds =
                        H.block
                          (next + 3)
                          [ LBin (base + 10) LI64 LAShr (r 7) (LImm 1),
                            LLoad (base + 11) LI64 str 0,
                            LCmp (base + 12) LI64 LULt (r 10) (r 11)
                          ]
                          (H.branch (base + 12) (next + 4) slowLbl)
                      loadByte =
                        H.block
                          (next + 4)
                          ( L.append
                              [ LLoad (base + 13) LPtr str 8,
                                LBin (base + 14) LPtr LAdd (r 13) (r 10),
                                LLoad (base + 15) LI8 (r 14) 0,
                                LUnary (base + 16) LI64 (LZExt LI8) (r 15)
                              ]
                              (H.tagInt (base + 17) (r 16))
                          )
                          (LJump (LowEdge join [r 19]))
                      slow = H.block slowLbl [R.runtimeCall (base + 20) "mlf_string_code_at" [str, ix]] (LJump (LowEdge join [r 20]))
                      nextBudget = Budget forceFuel (scalarFuel - 3) allocFuel
                      more = Stream uses (base + 21) (next + 7) nextBudget (slow : loadByte : chkBounds : chkIdx : chkAscii : chkTag : entry : done)
                   in seq nextBudget (SplitAt more join [(dest, LGc)] nextFacts rest)
            _ -> shared
          _ -> shared

unaryOps :: IntMap (Primitive, H.UnaryOp)
unaryOps =
  let add table entry@(p, _) = IM.insert (P.primitiveCode p) entry table
   in L.foldlStrict add IM.empty H.unaryOperations

unaryLiteralResult :: H.UnaryOp -> Int -> Maybe LowValue
unaryLiteralResult op v =
  if andInt v 1 == 1
    then case op of
      H.UnaryCharCode ->
        if unsignedLtInt v H.charCodeLimit then Just (LImm v) else Nothing
      H.UnaryBitCount un ->
        let raw = shiftRInt v 1
            n = case un of
              LClz -> countLeadingZerosInt raw
              LCtz -> countTrailingZerosInt raw
              LPopCount -> popCountInt raw
              _ -> panic "unexpected unary bit count"
         in Just (LImm (orInt (shiftLInt n 1) 1))
    else Nothing

unaryCall :: Stream -> BlockHead -> Facts -> Int -> LowValue -> [(LowType, LowValue)] -> Primitive -> H.UnaryOp -> LowValue -> [LowInst] -> RewriteStep
unaryCall (Stream uses base next (Budget forceFuel scalarFuel allocFuel) done) headBlk facts@(Facts _ smalls) dest target args p op x rest =
  let nextFacts = markSmall dest facts
      r i = LReg (base + i)
   in case x of
        LImm v -> case unaryLiteralResult op v of
          Just out -> KeepOp nextFacts (LCopy dest LGc out)
          Nothing -> KeepOp nextFacts (LCall [(dest, LGc)] target args)
        LReg _ ->
          let xSmall = isKnownSmall smalls x
           in case op of
                H.UnaryCharCode ->
                  if scalarFuel < 2
                    then KeepOp nextFacts (H.helperCall dest (H.unaryName p) [x])
                    else
                      let join = next + 1
                          (checkOps, condReg, slowReg, nextBase) =
                            if xSmall
                              then
                                ( [ LUnary base LI64 (LBitcast LGc) x,
                                    LCmp (base + 1) LI64 LULt (r 0) (LImm H.charCodeLimit)
                                  ],
                                  r 1,
                                  base + 2,
                                  base + 3
                                )
                              else
                                ( [ LUnary base LI64 (LBitcast LGc) x,
                                    LBin (base + 1) LI64 LAnd (r 0) (LImm 1),
                                    LCmp (base + 2) LI64 LNe (r 1) (LImm 0),
                                    LCmp (base + 3) LI64 LULt (r 0) (LImm H.charCodeLimit),
                                    LBin (base + 4) LI1 LAnd (r 2) (r 3)
                                  ],
                                  r 4,
                                  base + 5,
                                  base + 6
                                )
                          entry = closeBlock headBlk checkOps (LBranch condReg (LowEdge join [x]) (LowEdge next []))
                          slow = H.block next [LCall [(slowReg, LGc)] target args] (LJump (LowEdge join [LReg slowReg]))
                          nextBudget = Budget forceFuel (scalarFuel - 2) allocFuel
                          more = Stream uses nextBase (next + 2) nextBudget (slow : entry : done)
                       in seq nextBudget (SplitAt more join [(dest, LGc)] nextFacts rest)
                H.UnaryBitCount un ->
                  if xSmall
                    then
                      if scalarFuel < 1
                        then KeepOp nextFacts (H.helperCall dest (H.unaryName p) [x])
                        else
                          let emitted =
                                [ LUnary base LI64 (LBitcast LGc) x,
                                  LBin (base + 1) LI64 LAShr (r 0) (LImm 1),
                                  LUnary (base + 2) LI64 un (r 1),
                                  LBin (base + 3) LI64 LShl (r 2) (LImm 1),
                                  LBin (base + 4) LI64 LOr (r 3) (LImm 1),
                                  LUnary dest LGc (LBitcast LI64) (r 4)
                                ]
                              nextBudget = Budget forceFuel (scalarFuel - 1) allocFuel
                              more = Stream uses (base + 5) next nextBudget done
                           in seq nextBudget (EmitInline more nextFacts emitted rest)
                    else
                      if scalarFuel < 2
                        then KeepOp nextFacts (H.helperCall dest (H.unaryName p) [x])
                        else
                          let computeLbl = next + 4
                              slowLbl = next + 5
                              join = next + 6
                              entry =
                                closeBlock
                                  headBlk
                                  [ LUnary base LI64 (LBitcast LGc) x,
                                    LBin (base + 1) LI64 LAnd (r 0) (LImm 1),
                                    LCmp (base + 2) LI64 LNe (r 1) (LImm 0)
                                  ]
                                  (H.branch (base + 2) next (next + 1))
                              fastSmall = H.block next [LBin (base + 3) LI64 LAShr (r 0) (LImm 1)] (LJump (LowEdge computeLbl [r 3]))
                              chkWhnf =
                                H.block
                                  (next + 1)
                                  [ LBin (base + 4) LI64 LAnd (r 0) (LImm 15),
                                    LCmp (base + 5) LI64 LEq (r 4) (LImm 8)
                                  ]
                                  (H.branch (base + 5) (next + 2) slowLbl)
                              chkTag =
                                H.block
                                  (next + 2)
                                  [ LLoad (base + 6) LI8 x (-8),
                                    LCmp (base + 7) LI8 LEq (r 6) (LImm 6)
                                  ]
                                  (H.branch (base + 7) (next + 3) slowLbl)
                              loadBoxed = H.block (next + 3) [LLoad (base + 8) LI64 x 0] (LJump (LowEdge computeLbl [r 8]))
                              compute = LowBlock computeLbl [(base + 9, LI64)] (LUnary (base + 10) LI64 un (r 9) : H.tagInt (base + 11) (r 10)) (LJump (LowEdge join [r 13]))
                              slow = H.block slowLbl [LCall [(base + 14, LGc)] target args] (LJump (LowEdge join [r 14]))
                              nextBudget = Budget forceFuel (scalarFuel - 2) allocFuel
                              more = Stream uses (base + 15) (next + 7) nextBudget (slow : compute : loadBoxed : chkTag : chkWhnf : fastSmall : entry : done)
                           in seq nextBudget (SplitAt more join [(dest, LGc)] nextFacts rest)
        _ -> KeepOp nextFacts (LCall [(dest, LGc)] target args)

integerOps :: IntMap (Primitive, Scalar.ScalarOp)
integerOps =
  let add table entry@(p, _) = IM.insert (P.primitiveCode p) entry table
   in L.foldlStrict add IM.empty H.integerOperations

smallLiteral :: LowValue -> Bool
smallLiteral value = case value of
  LImm n -> andInt n 1 == 1
  _ -> False

-- Operations on two SmallInts that cannot overflow or trap (total fast paths).
-- LSR k=1 is explicitly excluded because (-1) >>> 1 = 2^63-1 overflows SmallInt.
-- REM requires a nonzero odd literal divisor v /= 1 (so INT64_MIN / -2 = 2^62
-- never traps on x86_64 IDIV and |remainder| < 2^62 fits SmallInt).
isTotalSmallOp :: Scalar.ScalarOp -> LowValue -> Bool
isTotalSmallOp op y = case op of
  Scalar.Relation _ -> True
  Scalar.Arithmetic LAnd -> True
  Scalar.Arithmetic LOr -> True
  Scalar.Arithmetic LXor -> True
  Scalar.Arithmetic LAShr -> case y of
    LImm v -> andInt v 1 == 1 && unsignedLtInt v 129
    _ -> False
  Scalar.Arithmetic LLShr -> case y of
    LImm v -> andInt v 1 == 1 && (v == 1 || (v >= 5 && unsignedLtInt v 129))
    _ -> False
  Scalar.Arithmetic LSRem -> case y of
    LImm v -> andInt v 1 == 1 && v /= 1
    _ -> False
  _ -> False

isTotalSmallIntResult :: Scalar.ScalarOp -> Bool
isTotalSmallIntResult op = case op of
  Scalar.Relation _ -> False
  _ -> True

-- The signed 63-bit embedding preserves both signed and unsigned order.
-- The low bit also stays set after AND and OR. XOR needs it restored.
literalResult :: Scalar.ScalarOp -> Int -> Int -> Maybe LowValue
literalResult op x y =
  let boolean b = Just (LImm (if b then 6 else 2))
      compact n =
        if n < (0 - 4611686018427387904) || n >= 4611686018427387904
          then Nothing
          else Just (LImm (orInt (shiftLInt n 1) 1))
      a = shiftRInt x 1
      b = shiftRInt y 1
   in case op of
        Scalar.Relation LEq -> boolean (x == y)
        Scalar.Relation LSLt -> boolean (x < y)
        Scalar.Relation LULt -> boolean (unsignedLtInt x y)
        Scalar.Arithmetic LAnd -> Just (LImm (andInt x y))
        Scalar.Arithmetic LOr -> Just (LImm (orInt x y))
        Scalar.Arithmetic LXor -> Just (LImm (orInt (xorInt x y) 1))
        Scalar.Arithmetic LAdd -> compact (a + b)
        Scalar.Arithmetic LSub -> compact (a - b)
        Scalar.Arithmetic LMul -> compact (a * b)
        Scalar.Arithmetic LSDiv -> if b == 0 then Nothing else compact (quotInt a b)
        Scalar.Arithmetic LSRem -> if b == 0 then Nothing else compact (remInt a b)
        Scalar.Arithmetic LShl -> if b < 0 || b >= 64 then Nothing else compact (shiftLInt a b)
        Scalar.Arithmetic LAShr -> if b < 0 || b >= 64 then Nothing else compact (shiftRInt a b)
        Scalar.Arithmetic LLShr -> if b < 0 || b >= 64 then Nothing else compact (unsignedShiftRInt a b)
        _ -> Nothing

integerBits :: Int -> LowValue -> ([LowInst], LowValue)
integerBits dest v = case v of
  LImm _ -> ([], v)
  _ -> ([LUnary dest LI64 (LBitcast LGc) v], LReg dest)

-- Fuse ((x * k) xor w) and mask for any tagged constant k and nonnegative
-- tagged mask. Multiplication wraps modulo 2^64. Multiplying x by 2*k leaves
-- the low bit clear, so XOR with tagged w supplies the tag. The final tagged
-- mask discards the sign bit. Neither intermediate needs to fit a SmallInt.
-- Require adjacent calls and private intermediates. The guard only inspects
-- tag bits, and the fallback retains the original left-to-right demands.
maskedProduct :: Stream -> BlockHead -> Facts -> Int -> LowInst -> LowValue -> LowValue -> [LowInst] -> Maybe RewriteStep
maskedProduct (Stream uses base next (Budget forceFuel scalarFuel allocFuel) done) headBlk facts@(Facts _ smalls) productId mul x y rest =
  case (x, y, rest) of
    ( LReg _,
      LImm factor,
      mix@(LCall [(mixed, LGc)] (LSymbol mixName) [(LI64, LImm mixCode), (LGc, LReg a), (LGc, w)])
        : LCall [(dest, LGc)] target@(LSymbol maskName) args@[(LI64, LImm maskCode), (LGc, LReg b), (LGc, LImm mask)]
        : remaining
      ) ->
        let once r = IM.findWithDefault False r uses
            validWord = case w of
              LReg _ -> True
              _ -> smallLiteral w
         in if scalarFuel >= 3
              && a == productId
              && b == mixed
              && mixCode == P.primitiveCode PXorInt
              && maskCode == P.primitiveCode PAndInt
              && eqString mixName "mlf_prim2"
              && eqString maskName "mlf_prim2"
              && smallLiteral y
              && validWord
              && mask >= 0
              && andInt mask 1 == 1
              && once productId
              && once mixed
              then
                let r i = LReg (base + i)
                    ax = integerBits base x
                    bw = integerBits (base + 1) w
                    casts = L.append (L.fst ax) (L.fst bw)
                    compute out =
                      [ LBin (base + 2) LI64 LAShr (L.snd ax) (LImm 1),
                        LBin (base + 3) LI64 LMul (r 2) (LImm (factor - 1)),
                        LBin (base + 4) LI64 LXor (r 3) (L.snd bw),
                        LBin (base + 5) LI64 LAnd (r 4) (LImm mask),
                        LUnary out LGc (LBitcast LI64) (r 5)
                      ]
                    xSmall = isKnownSmall smalls x
                    wSmall = isKnownSmall smalls w
                    budget = Budget forceFuel (scalarFuel - 3) allocFuel
                    nextFacts = markSmall dest facts
                 in if xSmall && wSmall
                      then
                        let more = Stream uses (base + 6) next budget done
                         in Just (EmitInline more nextFacts (L.append casts (compute dest)) remaining)
                      else
                        let both =
                              if xSmall
                                then ([], L.snd bw)
                                else
                                  if wSmall
                                    then ([], L.snd ax)
                                    else ([LBin (base + 6) LI64 LAnd (L.snd ax) (L.snd bw)], r 6)
                            test = [LBin (base + 7) LI64 LAnd (L.snd both) (LImm 1), LCmp (base + 8) LI64 LNe (r 7) (LImm 0)]
                            entry = closeBlock headBlk (L.concat [casts, L.fst both, test]) (H.branch (base + 8) next (next + 1))
                            join = next + 2
                            fast = H.block next (compute (base + 9)) (LJump (LowEdge join [r 9]))
                            slow = H.block (next + 1) [mul, mix, LCall [(base + 10, LGc)] target args] (LJump (LowEdge join [r 10]))
                            more = Stream uses (base + 11) (next + 3) budget (slow : fast : entry : done)
                         in Just (SplitAt more join [(dest, LGc)] nextFacts remaining)
              else Nothing
    _ -> Nothing

-- A boxed comparison immediately consumed by an if can branch on the
-- integer flags instead. Keep the original checked call and its boolean
-- test on the fallback path. Neither temporary can be live on an edge
-- or in another block, including a loop back to this one. Exports ONLY
-- pre-fusion `facts` (never leaking slow-only `dest`/`flag` or fast temps).
comparisonBranch :: Stream -> BlockHead -> [LowInst] -> Facts -> Int -> LowValue -> [(LowType, LowValue)] -> Primitive -> Scalar.ScalarOp -> LowValue -> LowValue -> LowValue -> LowValue -> [LowInst] -> LowTerm -> Maybe RewriteDone
comparisonBranch (Stream uses base next (Budget forceFuel scalarFuel allocFuel) done) headBlk entryOps facts dest target args p op x xBits y yBits rest term =
  case (op, rest, term) of
    (Scalar.Relation cmp, [test@(LCmp flag LGc LEq (LReg input) (LImm 6))], LBranch (LReg condition) yes no) ->
      let once r = IM.findWithDefault False r uses
       in if input == dest && flag == condition && once dest && once flag
            then
              let boxed =
                    if inlineBoxedBinary p
                      then H.emitBoxedBinary (base + 6) (next + 2) p op x xBits y yBits (Right (yes, no)) (next + 1)
                      else Nothing
                  (missTarget, nextReg, nextLbl, boxedBlocks) = case boxed of
                    Nothing -> (next + 1, base + 6, next + 2, [])
                    Just (H.BoxedEmit rEnd lEnd blks) -> (next + 2, rEnd, lEnd, blks)
                  entry = closeBlock headBlk entryOps (H.branch (base + 4) next missTarget)
                  fast = H.block next [LCmp (base + 5) LI64 cmp xBits yBits] (LBranch (LReg (base + 5)) yes no)
                  slow = H.block (next + 1) [LCall [(dest, LGc)] target args, test] term
                  nextBudget = Budget forceFuel (scalarFuel - 2) allocFuel
               in seq nextBudget (Just (RewriteDone (Stream uses nextReg nextLbl nextBudget (L.append (L.reverse boxedBlocks) (slow : fast : entry : done))) facts))
            else Nothing
    _ -> Nothing

-- Straight-line comparison branch when both operands are already proven
-- SmallInt: zero extra blocks, zero slow call, exports pre-fusion `facts`.
smallComparisonBranch :: Stream -> BlockHead -> ([LowInst], LowValue) -> ([LowInst], LowValue) -> Facts -> Int -> Scalar.ScalarOp -> [LowInst] -> LowTerm -> Maybe RewriteDone
smallComparisonBranch (Stream uses base next (Budget forceFuel scalarFuel allocFuel) done) headBlk ax by facts dest op rest term =
  case (op, rest, term) of
    (Scalar.Relation cmp, [LCmp flag LGc LEq (LReg input) (LImm 6)], LBranch (LReg condition) yes no) ->
      let once r = IM.findWithDefault False r uses
       in if input == dest && flag == condition && once dest && once flag
            then
              let ops = L.concat [L.fst ax, L.fst by, [LCmp (base + 2) LI64 cmp (L.snd ax) (L.snd by)]]
                  entry = closeBlock headBlk ops (LBranch (LReg (base + 2)) yes no)
                  nextBudget = Budget forceFuel (scalarFuel - 1) allocFuel
               in seq nextBudget (Just (RewriteDone (Stream uses (base + 3) next nextBudget (entry : done)) facts))
            else Nothing
    _ -> Nothing

integerCall :: Stream -> BlockHead -> Facts -> Int -> LowValue -> [(LowType, LowValue)] -> Primitive -> Scalar.ScalarOp -> LowValue -> LowValue -> [LowInst] -> LowTerm -> RewriteStep
integerCall stream@(Stream uses base next (Budget forceFuel scalarFuel allocFuel) done) headBlk facts@(Facts _ smalls) dest target args p op x y rest term =
  let readyFacts = markReady dest facts
      xSmall = isKnownSmall smalls x
      ySmall = isKnownSmall smalls y
      bothSmall = xSmall && ySmall
      r i = LReg (base + i)
      ax = integerBits base x
      by = integerBits (base + 1) y
      guard = H.integerGuard op
      valid = case (guard, y) of
        (Just (LNe, n), LImm v) -> L.not (v == n)
        (Just (LULt, n), LImm v) -> unsignedLtInt v n
        _ -> True
      fold = case (x, y) of
        (LImm i, LImm j) -> if smallLiteral x && smallLiteral y then literalResult op i j else Nothing
        _ -> Nothing
   in case fold of
        Just v ->
          let foldFacts = if smallLiteral v then markSmall dest facts else readyFacts
           in KeepOp foldFacts (LCopy dest LGc v)
        Nothing ->
          if L.not valid || (smallLiteral x && smallLiteral y)
            then KeepOp readyFacts (LCall [(dest, LGc)] target args)
            else
              if bothSmall && isTotalSmallOp op y
                then
                  let totalFacts = if isTotalSmallIntResult op then markSmall dest facts else readyFacts
                   in if scalarFuel < 1
                        then KeepOp totalFacts (H.helperCall dest (H.integerName p) [x, y])
                        else case smallComparisonBranch stream headBlk ax by facts dest op rest term of
                          Just fused -> FinishBlock fused
                          Nothing ->
                            let nextBudget = Budget forceFuel (scalarFuel - 1) allocFuel
                                emitInline nextBase ops =
                                  let more = Stream uses nextBase next nextBudget done
                                   in seq nextBudget (EmitInline more totalFacts ops rest)
                             in case op of
                                  Scalar.Relation cmp ->
                                    emitInline
                                      (base + 3)
                                      (L.concat [L.fst ax, L.fst by, [LCmp (base + 2) LI64 cmp (L.snd ax) (L.snd by), LSelect dest LGc (r 2) (LImm 6) (LImm 2)]])
                                  Scalar.Arithmetic LAnd ->
                                    emitInline
                                      (base + 3)
                                      (L.concat [L.fst ax, L.fst by, [LBin (base + 2) LI64 LAnd (L.snd ax) (L.snd by), LUnary dest LGc (LBitcast LI64) (r 2)]])
                                  Scalar.Arithmetic LOr ->
                                    emitInline
                                      (base + 3)
                                      (L.concat [L.fst ax, L.fst by, [LBin (base + 2) LI64 LOr (L.snd ax) (L.snd by), LUnary dest LGc (LBitcast LI64) (r 2)]])
                                  Scalar.Arithmetic LXor ->
                                    emitInline
                                      (base + 4)
                                      (L.concat [L.fst ax, L.fst by, [LBin (base + 2) LI64 LXor (L.snd ax) (L.snd by), LBin (base + 3) LI64 LOr (r 2) (LImm 1), LUnary dest LGc (LBitcast LI64) (r 3)]])
                                  Scalar.Arithmetic LAShr -> case y of
                                    LImm v ->
                                      let k = shiftRInt v 1
                                       in if k == 0
                                            then emitInline base [LCopy dest LGc x]
                                            else
                                              emitInline
                                                (base + 4)
                                                (L.concat [L.fst ax, [LBin (base + 2) LI64 LAShr (L.snd ax) (LImm k), LBin (base + 3) LI64 LOr (r 2) (LImm 1), LUnary dest LGc (LBitcast LI64) (r 3)]])
                                    _ -> panic "expected literal shift for total SmallInt LAShr"
                                  Scalar.Arithmetic LLShr -> case y of
                                    LImm v ->
                                      let k = shiftRInt v 1
                                       in if k == 0
                                            then emitInline base [LCopy dest LGc x]
                                            else
                                              emitInline
                                                (base + 6)
                                                ( L.concat
                                                    [ L.fst ax,
                                                      [ LBin (base + 2) LI64 LAShr (L.snd ax) (LImm 1),
                                                        LBin (base + 3) LI64 LLShr (r 2) (LImm k),
                                                        LBin (base + 4) LI64 LShl (r 3) (LImm 1),
                                                        LBin (base + 5) LI64 LOr (r 4) (LImm 1),
                                                        LUnary dest LGc (LBitcast LI64) (r 5)
                                                      ]
                                                    ]
                                                )
                                    _ -> panic "expected literal shift for total SmallInt LLShr"
                                  Scalar.Arithmetic LSRem -> case y of
                                    LImm v ->
                                      emitInline
                                        (base + 5)
                                        ( L.concat
                                            [ L.fst ax,
                                              [ LBin (base + 2) LI64 LSub (L.snd ax) (LImm 1),
                                                LBin (base + 3) LI64 LSRem (r 2) (LImm (v - 1)),
                                                LBin (base + 4) LI64 LOr (r 3) (LImm 1),
                                                LUnary dest LGc (LBitcast LI64) (r 4)
                                              ]
                                            ]
                                        )
                                    _ -> panic "expected literal divisor for total SmallInt LSRem"
                                  _ -> panic "unexpected total SmallInt integer op"
                else
                  if scalarFuel < 2
                    then KeepOp readyFacts (H.helperCall dest (H.integerName p) [x, y])
                    else
                      if bothSmall
                        then case (guard, y) of
                          (Just (cmp, limit), LReg _) ->
                            let join = next + 2
                                entry = closeBlock headBlk (L.concat [L.fst ax, L.fst by, [LCmp (base + 13) LI64 cmp (L.snd by) (LImm limit)]]) (H.branch (base + 13) next (next + 1))
                                fast = H.fastInteger next base op (L.snd ax) (L.snd by) (LowEdge join [r 9]) (LowEdge (next + 1) [])
                                slow = H.block (next + 1) [LCall [(base + 10, LGc)] target args] (LJump (LowEdge join [r 10]))
                                nextBudget = Budget forceFuel (scalarFuel - 2) allocFuel
                                more = Stream uses (base + 14) (next + 3) nextBudget (slow : fast : entry : done)
                             in seq nextBudget (SplitAt more join [(dest, LGc)] readyFacts rest)
                          _ ->
                            let slowLbl = next
                                join = next + 1
                                LowBlock _ _ fastOps fastTerm = H.fastInteger 0 base op (L.snd ax) (L.snd by) (LowEdge join [r 9]) (LowEdge slowLbl [])
                                entry = closeBlock headBlk (L.concat [L.fst ax, L.fst by, fastOps]) fastTerm
                                slow = H.block slowLbl [LCall [(base + 10, LGc)] target args] (LJump (LowEdge join [r 10]))
                                nextBudget = Budget forceFuel (scalarFuel - 2) allocFuel
                                more = Stream uses (base + 14) (next + 2) nextBudget (slow : entry : done)
                             in seq nextBudget (SplitAt more join [(dest, LGc)] readyFacts rest)
                        else
                          let join = next + 2
                              both =
                                if xSmall
                                  then ([], L.snd by)
                                  else
                                    if ySmall
                                      then ([], L.snd ax)
                                      else ([LBin (base + 2) LI64 LAnd (L.snd ax) (L.snd by)], r 2)
                              test = [LBin (base + 3) LI64 LAnd (L.snd both) (LImm 1), LCmp (base + 4) LI64 LNe (r 3) (LImm 0)]
                              entryOps = L.concat [L.fst ax, L.fst by, L.fst both, test]
                              checks = case (guard, y) of
                                (Just (cmp, limit), LReg _) ->
                                  [H.block (next + 3) [LCmp (base + 13) LI64 cmp (L.snd by) (LImm limit)] (H.branch (base + 13) next (next + 1))]
                                _ -> []
                              boxedStartLbl = next + 3 + L.length checks
                              boxed =
                                if inlineBoxedBinary p
                                  then H.emitBoxedBinary (base + 14) boxedStartLbl p op x (L.snd ax) y (L.snd by) (Left join) (next + 1)
                                  else Nothing
                              (missTarget, nextReg, nextLbl, boxedBlocks) = case boxed of
                                Nothing -> (next + 1, base + 14, boxedStartLbl, [])
                                Just (H.BoxedEmit rEnd lEnd blks) -> (boxedStartLbl, rEnd, lEnd, blks)
                              entry = closeBlock headBlk entryOps (H.branch (base + 4) (if L.null checks then next else next + 3) missTarget)
                              success = LowEdge join [r 9]
                              failure = LowEdge (next + 1) []
                              fast = H.fastInteger next base op (L.snd ax) (L.snd by) success failure
                              slow = H.block (next + 1) [LCall [(base + 10, LGc)] target args] (LJump (LowEdge join [r 10]))
                           in case comparisonBranch stream headBlk entryOps facts dest target args p op x (L.snd ax) y (L.snd by) rest term of
                                Just fused -> FinishBlock fused
                                Nothing ->
                                  let nextBudget = Budget forceFuel (scalarFuel - 2) allocFuel
                                      more = Stream uses nextReg nextLbl nextBudget (L.append (L.reverse boxedBlocks) (slow : fast : L.append checks (entry : done)))
                                   in seq nextBudget (SplitAt more join [(dest, LGc)] readyFacts rest)
