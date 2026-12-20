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
  | IntegerEntry Primitive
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
          ("mlf_add_int", IntegerEntry PAddInt),
          ("mlf_sub_int", IntegerEntry PSubInt),
          ("mlf_eq_int", IntegerEntry PEqInt),
          ("mlf_lt_int", IntegerEntry PLtInt),
          ("mlf_prim2", PrimitivePair),
          ("mlf.construct.1", Construct 1),
          ("mlf.construct.2", Construct 2),
          ("mlf.construct.wide", Construct 0),
          ("mlf_constructor_new", Construct 0),
          ("mlf.thunk.inline", Standard 3),
          ("mlf.application.inline", Standard 4),
          ("mlf.closure.inline", Standard 5),
          ("mlf.closure.multi.inline", Standard 41),
          ("mlf.allocate.thunk", Allocate True),
          ("mlf.allocate.closure", Allocate False)
        ]
      captures thunk = L.map (\i -> (H.captureName thunk i, Compact thunk i)) (L.range 1 7)
      known =
        [ "mlf.force.application",
          "mlf.force.enter",
          "mlf.force.deferred",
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
          "mlf_primitive",
          "mlf.length.string",
          "mlf.length.utf8",
          "mlf.code.string",
          "mlf.eq.string",
          "mlf.compare.string"
        ]
   in M.fromList compareString (L.concat [selected, captures True, captures False, L.map (\name -> (name, Ready)) known])

callSite :: String -> Maybe Site
callSite name = case M.lookup compareString name sites of
  Just ForceCall -> Just Force
  site -> site

readyResult :: Site -> Bool
readyResult site = case site of
  Field -> False
  PrimitivePair -> False
  Standard tag -> tag == 5 || tag == 41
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

object :: Site -> [(LowType, LowValue)] -> Maybe Object
object site args = case site of
  Construct width -> constructor width args
  Standard tag ->
    let values = if tag == 41 then args else L.snoc args (header 0)
     in if L.length values == 3 then Just (Object (readyResult site) (header tag : values)) else Nothing
  Compact thunk width -> case args of
    code : fields -> if L.length fields == width then compact thunk width code fields else Nothing
    _ -> Nothing
  Allocate thunk -> case args of
    [code, (LI64, LImm n)] ->
      if n > 0 && n <= 7
        then compact thunk n code (L.replicate n (header 0))
        else if n == 0 then compact thunk 0 code [header 0, header 0] else Nothing
    _ -> Nothing
  _ -> Nothing

-- New value ids and labels are above every existing definition, including
-- block parameters. The budget limits CFG and register-pressure growth in
-- large functions. Only original instructions are visited.
data Stream = Stream (IntMap Bool) Int Int Int [LowBlock]

-- This map is lazy. Functions with no candidate comparison branch
-- never traverse the uses.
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
specialize = specializeWith 24

specializeWith :: Int -> LowFunction -> LowFunction
specializeWith budget (LowFunction name exported params results blocks) =
  let value = L.foldlStrict nextBlockValue (nextValue 0 params) blocks
      label = L.foldlStrict (\n (LowBlock i _ _ _) -> L.max n (i + 1)) 0 blocks
      start = Stream (singleUses blocks) value label budget []
   in case L.foldlStrict rewriteBlock start blocks of
        Stream _ _ _ _ done -> LowFunction name exported params results (L.reverse done)

rewriteBlock :: Stream -> LowBlock -> Stream
rewriteBlock stream (LowBlock label params ops term) =
  rewrite stream label params [] IM.empty ops term

rewrite :: Stream -> Int -> [(Int, LowType)] -> [LowInst] -> IntMap LowValue -> [LowInst] -> LowTerm -> Stream
rewrite stream@(Stream uses base next fuel done) label params rev known ops term =
  let finish exit = Stream uses base next fuel (LowBlock label params (L.reverse rev) exit : done)
      close extra exit = LowBlock label params (L.append (L.reverse rev) extra) exit
   in case ops of
        [] -> case term of
          LTail (LSymbol name) [(LGc, x)] -> case M.lookup compareString name sites of
            Just Force -> case forced known x of
              Just result -> finish (LRet [result])
              Nothing ->
                if fuel <= 0
                  then finish term
                  else
                    let entry = close (H.readyTest base x) (H.branch (base + 2) next (next + 1))
                        fast = H.block next [] (LRet [x])
                        slow = H.block (next + 1) [] (LTail (LSymbol "mlf.force.deferred") [(LGc, x)])
                     in Stream uses (base + 3) (next + 2) (fuel - 1) (slow : fast : entry : done)
            _ -> finish term
          _ -> finish term
        inst : rest ->
          let keep facts op = rewrite stream label params (op : rev) facts rest term
              original = keep known inst
           in case inst of
                LCopy dest LGc x -> case forced known x of
                  Just ready -> keep (IM.insert dest ready known) inst
                  Nothing -> original
                LCall [(dest, LPtr)] (LSymbol name) [(LI64, LImm size)] ->
                  if size > 1 && size <= 4294967295 && eqString name "mlf_env_new"
                    then case initializeEnv dest size known 0 False (inst : rev) rest of
                      Nothing -> original
                      Just (Initialized output remaining) ->
                        rewrite stream label params output known remaining term
                    else original
                LCall [(dest, LI64)] (LSymbol name) [(LGc, value)] ->
                  if eqString name "mlf_tag"
                    then case value of
                      LImm bits ->
                        if andInt bits 7 == 4
                          then keep known (LCopy dest LI64 (LImm (unsignedShiftRInt bits 3)))
                          else original
                      _ -> if fuel >= 3 then readTag stream close known dest value rest term else keep known (H.helperCall dest "mlf.tag" [value])
                    else original
                LCall [(dest, LGc)] target@(LSymbol name) args -> case callSite name of
                  Nothing -> original
                  Just (IntegerEntry p) -> case args of
                    [(LGc, x), (LGc, y)] -> case Scalar.integerOp p of
                      Just op -> integerCall stream close keep known dest target args p op x y rest term
                      Nothing -> original
                    _ -> original
                  Just PrimitivePair -> case args of
                    [(LI64, LImm code), (LGc, x), (LGc, y)] -> case IM.lookup code integerOps of
                      Just (p, op) -> integerCall stream close keep known dest target args p op x y rest term
                      Nothing -> original
                    _ -> original
                  Just Field -> case args of
                    [(LGc, obj), (LI64, ix)] ->
                      let shared = keep known (H.helperCall dest "mlf.field" [obj, ix])
                       in case (obj, ix) of
                            (LReg r, LImm index) ->
                              if fuel >= 3 && fieldIndex index
                                then readFields stream close known r (dest, index) rest term
                                else shared
                            _ -> shared
                    _ -> original
                  Just Force -> case args of
                    [(LGc, x)] ->
                      let facts = remember dest x known
                       in case forced known x of
                            Just result -> keep facts (LCopy dest LGc result)
                            Nothing ->
                              if fuel <= 0
                                then keep facts (H.helperCall dest "mlf.force" [x])
                                else
                                  let join = next + 1
                                      entry = close (H.readyTest base x) (LBranch (LReg (base + 2)) (LowEdge join [x]) (LowEdge next []))
                                      fallback = H.helperCall (base + 3) "mlf.force.deferred" [x]
                                      slow = H.block next [fallback] (LJump (LowEdge join [LReg (base + 3)]))
                                      more = Stream uses (base + 4) (next + 2) (fuel - 1) (slow : entry : done)
                                   in rewrite more join [(dest, LGc)] [] facts rest term
                    _ -> original
                  Just site ->
                    let facts = if readyResult site then IM.insert dest (LReg dest) known else known
                     in if fuel < 4
                          then keep facts inst
                          else case object site args of
                            Nothing -> keep facts inst
                            Just obj -> allocate stream close known (Request dest target args obj) rest term
                _ -> original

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
allocate :: Stream -> ([LowInst] -> LowTerm -> LowBlock) -> IntMap LowValue -> Request -> [LowInst] -> LowTerm -> Stream
allocate (Stream uses base next fuel done) close known req rest term =
  case collect (L.min 6 (fuel - 3)) (base + 1) 0 req rest of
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
          facts = L.foldlStrict memberReady known members
          more entry fast slow = Stream uses (base + 1 + 3 * count) (next + 3) (fuel - 3 - count) (slow : fast : entry : done)
       in case L.last members of
            Member _ lastStart (Request _ _ _ lastObject) ->
              let bytes = lastStart + objectBytes lastObject
                  entry = close [] (LTryBump bytes mask next (next + 1))
                  fast = LowBlock next [(base, LPtr)] stores (LJump (LowEdge join fastResults))
                  slow = H.block (next + 1) calls (LJump (LowEdge join slowResults))
               in rewrite (more entry fast slow) join params [] facts remaining term

-- Constructor identities occupy bits 3..63 of a nullary immediate and
-- bits 16..62 of a packed or wide heap header. A partial constructor,
-- deferred cell or non-constructor must still go through the checked C
-- operation. Never inspect a header until verifying the WHNF displacement.
readTag :: Stream -> ([LowInst] -> LowTerm -> LowBlock) -> IntMap LowValue -> Int -> LowValue -> [LowInst] -> LowTerm -> Stream
readTag (Stream uses base next fuel done) close known dest value rest term =
  let r i = LReg (base + i)
      join = next + 4
      result i = LowEdge join [r i]
      fallback = LowEdge (next + 3) []
      entry =
        close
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
      more = Stream uses (base + 11) (next + 5) (fuel - 3) (slow : inspect : heap : immediate : entry : done)
   in rewrite more join [(dest, LI64)] [] known rest term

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

readFields :: Stream -> ([LowInst] -> LowTerm -> LowBlock) -> IntMap LowValue -> Int -> (Int, Int) -> [LowInst] -> LowTerm -> Stream
readFields (Stream uses base next fuel done) close known source first rest term =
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
            close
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
          more = Stream uses (result count) (next + 4) (fuel - 3) (slow : fast : check : entry : done)
          params = L.map (\(dest, _) -> (dest, LGc)) fields
       in rewrite more join params [] known remaining term

-- mlf_env_new registers every old allocation as FRESH_OLD_ENV, whose
-- entire slot range the next minor GC scans. Until the first intervening
-- operation the caller has the sole reference, so initial stores need no
-- per-slot write barrier. Only accept an exact, ordered, complete run.
-- In particular, a recursive binding allocates its thunk between creating
-- and filling the environment. Its stores keep all original barriers.
data Initialized = Initialized [LowInst] [LowInst]

-- A capture can be lazy but cannot be NULL. When an operand might be
-- null, validate the full private environment once before publication.
-- No user code or collection can observe a partially initialized frame.
initializeEnv :: Int -> Int -> IntMap LowValue -> Int -> Bool -> [LowInst] -> [LowInst] -> Maybe Initialized
initializeEnv env size known index unchecked rev ops = case ops of
  LCall [] (LSymbol name) [(LPtr, LReg owner), (LI64, LImm slot), (LGc, value)] : rest ->
    if owner == env && slot == index && eqString name "mlf_env_set"
      then
        let write = LStore LGc value (LReg env) (8 + 8 * index)
            output = write : rev
            validate = unchecked || L.not (L.isJust (forced known value))
         in if index + 1 == size
              then
                let ready = if validate then H.helperCall 0 "mlf.env.check" [LReg env] : output else output
                 in Just (Initialized ready rest)
              else initializeEnv env size known (index + 1) validate output rest
      else Nothing
  _ -> Nothing

integerOps :: IntMap (Primitive, Scalar.ScalarOp)
integerOps =
  let add table entry@(p, _) = IM.insert (P.primitiveCode p) entry table
   in L.foldlStrict add IM.empty H.integerOperations

smallLiteral :: LowValue -> Bool
smallLiteral value = case value of
  LImm n -> andInt n 1 == 1
  _ -> False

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

-- A boxed comparison immediately consumed by an if can branch on the
-- integer flags instead. Keep the original checked call and its boolean
-- test on the fallback path. Neither temporary can be live on an edge
-- or in another block, including a loop back to this one.
comparisonBranch :: Stream -> LowBlock -> Int -> LowValue -> [(LowType, LowValue)] -> Scalar.ScalarOp -> LowValue -> LowValue -> [LowInst] -> LowTerm -> Maybe Stream
comparisonBranch (Stream uses base next fuel done) entry dest target args op x y rest term =
  case (op, rest, term) of
    (Scalar.Relation cmp, [test@(LCmp flag LGc LEq (LReg input) (LImm 6))], LBranch (LReg condition) yes no) ->
      let once r = IM.findWithDefault False r uses
       in if input == dest && flag == condition && once dest && once flag
            then
              let fast = H.block next [LCmp (base + 5) LI64 cmp x y] (LBranch (LReg (base + 5)) yes no)
                  slow = H.block (next + 1) [LCall [(dest, LGc)] target args, test] term
               in Just (Stream uses (base + 6) (next + 2) (fuel - 2) (slow : fast : entry : done))
            else Nothing
    _ -> Nothing

integerCall :: Stream -> ([LowInst] -> LowTerm -> LowBlock) -> (IntMap LowValue -> LowInst -> Stream) -> IntMap LowValue -> Int -> LowValue -> [(LowType, LowValue)] -> Primitive -> Scalar.ScalarOp -> LowValue -> LowValue -> [LowInst] -> LowTerm -> Stream
integerCall stream@(Stream uses base next fuel done) close keep known dest target args p op x y rest term =
  let join = next + 2
      facts = IM.insert dest (LReg dest) known
      r i = LReg (base + i)
      ax = integerBits base x
      by = integerBits (base + 1) y
      both =
        if smallLiteral x
          then ([], L.snd by)
          else
            if smallLiteral y
              then ([], L.snd ax)
              else ([LBin (base + 2) LI64 LAnd (L.snd ax) (L.snd by)], r 2)
      test = [LBin (base + 3) LI64 LAnd (L.snd both) (LImm 1), LCmp (base + 4) LI64 LNe (r 3) (LImm 0)]
      guard = H.integerGuard op
      valid = case (guard, y) of
        (Just (LNe, n), LImm v) -> L.not (v == n)
        (Just (LULt, n), LImm v) -> unsignedLtInt v n
        _ -> True
      checks = case (guard, y) of
        (Just (cmp, limit), LReg _) ->
          [H.block (next + 3) [LCmp (base + 13) LI64 cmp (L.snd by) (LImm limit)] (H.branch (base + 13) next (next + 1))]
        _ -> []
      entry = close (L.concat [L.fst ax, L.fst by, L.fst both, test]) (H.branch (base + 4) (if L.null checks then next else next + 3) (next + 1))
      success = LowEdge join [r 9]
      failure = LowEdge (next + 1) []
      fast = H.fastInteger next base op (L.snd ax) (L.snd by) success failure
      slow = H.block (next + 1) [LCall [(base + 10, LGc)] target args] (LJump (LowEdge join [r 10]))
      fold = case (x, y) of
        (LImm i, LImm j) -> if smallLiteral x && smallLiteral y then literalResult op i j else Nothing
        _ -> Nothing
      local = keep facts
   in case fold of
        Just v -> local (LCopy dest LGc v)
        Nothing ->
          if L.not valid || (smallLiteral x && smallLiteral y)
            then local (LCall [(dest, LGc)] target args)
            else
              if fuel < 2
                then local (H.helperCall dest (H.integerName p) [x, y])
                else case comparisonBranch stream entry dest target args op (L.snd ax) (L.snd by) rest term of
                  Just fused -> fused
                  Nothing ->
                    let more = Stream uses (base + 14) (next + 3 + L.length checks) (fuel - 2) (slow : fast : L.append checks (entry : done))
                     in rewrite more join [(dest, LGc)] [] facts rest term
