-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Verify where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.Native.LowIR
import Bootstrap.Native.Runtime (Signature (..))
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- A register definition is identified by its block and position. Argument
-- definitions precede the first instruction. Function arguments dominate
-- every block, including a loop header whose values are passed on edges.
data Definition = Definition Int Int LowType

data ControlGraph = ControlGraph (IntMap LowBlock) (Int -> Maybe Definition)

data Site = Site (String -> Maybe Signature) ControlGraph Int IntSet Int

check :: Bool -> String -> Either String ()
check ok msg = if ok then Right () else Left msg

definitions :: LowInst -> [(Int, LowType)]
definitions op = case op of
  LCopy r t _ -> [(r, t)]
  LBin r t _ _ _ -> [(r, t)]
  LCmp r _ _ _ _ -> [(r, LI1)]
  LSelect r t _ _ _ -> [(r, t)]
  LUnary r t _ _ -> [(r, t)]
  LOverflow r flag _ _ _ -> [(r, LI64), (flag, LI1)]
  LLoad r t _ _ -> [(r, t)]
  LStore _ _ _ _ -> []
  LAlloca r _ _ -> [(r, LPtr)]
  LCall defs _ _ -> defs

edges :: LowTerm -> [LowEdge]
edges term = case term of
  LJump e -> [e]
  LBranch _ y n -> [y, n]
  LTryBump _ _ y n -> [LowEdge y [], LowEdge n []]
  LSwitch _ _ arms fallback -> fallback : L.map L.snd arms
  _ -> []

declare :: Int -> Int -> IntMap Definition -> (Int, LowType) -> Either String (IntMap Definition)
declare block pos defs (r, t) =
  if r < 0 || IM.member r defs
    then Left ("invalid or duplicate definition of %" ++ showInt r)
    else Right (IM.insert r (Definition block pos t) defs)

indexBlock :: (IntMap LowBlock, IntMap Definition) -> LowBlock -> Either String (IntMap LowBlock, IntMap Definition)
indexBlock (blocks, defs) block@(LowBlock i params code _) = do
  check (i >= 0 && L.not (IM.member i blocks)) ("invalid or duplicate block " ++ showInt i)
  initial <- L.foldM (declare i 0) defs params
  let collect k table rest = case rest of
        [] -> Right table
        op : more -> do
          next <- L.foldM (declare i k) table (definitions op)
          collect (k + 1) next more
  table <- collect 1 initial code
  return (IM.insert i block blocks, table)

-- A generated register usually has a small non-negative number. Bound
-- temporary storage by the instruction count, never by an unchecked id.
-- Gaps stay undefined. A duplicate or out-of-range definition takes the
-- ordinary indexing path, preserving its first error and sparse ids.
denseIndex :: forall s. STArray s (Maybe Definition) -> Int -> [(Int, LowType)] -> [LowBlock] -> ST s (Maybe ControlGraph)
denseIndex cells limit args blocks =
  let put block pos pending = case pending of
        [] -> stReturn True
        (r, t) : rest ->
          if r < 0 || r >= limit
            then stReturn False
            else
              stBind
                (readSTArray cells r)
                ( \old -> case old of
                    Just _ -> stReturn False
                    Nothing -> stBind (writeSTArray cells r (Just (Definition block pos t))) (\_ -> put block pos rest)
                )
      walk known remaining = case remaining of
        [] ->
          stBind
            (freezeSTArray cells)
            ( \read ->
                let lookup r = if r < 0 || r >= limit then Nothing else read r
                 in stReturn (Just (ControlGraph known lookup))
            )
        block@(LowBlock i params code _) : more ->
          let collect k ops = case ops of
                [] -> walk (IM.insert i block known) more
                op : rest ->
                  stBind
                    (put i k (definitions op))
                    ( \ok ->
                        if ok then collect (k + 1) rest else stReturn Nothing
                    )
           in if i < 0 || IM.member i known
                then stReturn Nothing
                else
                  stBind
                    (put i 0 params)
                    ( \ok ->
                        if ok then collect 1 code else stReturn Nothing
                    )
   in stBind (put (0 - 1) 0 args) (\ok -> if ok then walk IM.empty blocks else stReturn Nothing)

indexGraph :: [(Int, LowType)] -> [LowBlock] -> Either String ControlGraph
indexGraph args blocks =
  let cost n (LowBlock _ params code _) = n + L.length params + L.length code
      size = L.foldlStrict cost (L.length args) blocks
      limit = size * 2 + 8
      sparse = do
        defs <- L.foldM (declare (0 - 1) 0) IM.empty args
        (table, allDefs) <- L.foldM indexBlock (IM.empty, defs) blocks
        Right (ControlGraph table (\r -> IM.lookup r allDefs))
   in if size < 12 || size > 262144
        then sparse
        else case runST (stBind (newSTArray limit Nothing) (\cells -> denseIndex cells limit args blocks)) of
          Just graph -> Right graph
          Nothing -> sparse

-- Visiting one arm of a diamond all the way to the exit before seeing
-- its sibling repeats the rest of the CFG at each join. Compute immediate
-- dominators in reverse postorder instead. Tree edges always go to a lower
-- rank, including during refinement on irreducible control flow.
data TraceBlock = OpenBlock Int | CloseBlock Int

data DomLink = DomLink !Int !Int

domOrder :: Int -> IntMap LowBlock -> Either String ([Int], IntMap [Int])
domOrder root blocks = walk IS.empty IM.empty [] [OpenBlock root]
  where
    pushOut base xs =
      seq
        base
        ( L.foldlStrict
            (\todo (LowEdge j _) -> let t = OpenBlock j : todo in seq t t)
            base
            (L.reverse xs)
        )
    walk seen incoming order pending =
      seq
        seen
        ( seq
            incoming
            ( seq
                order
                ( case pending of
                    [] -> do
                      check (IS.size seen == IM.size blocks) "unreachable block"
                      return (order, incoming)
                    CloseBlock i : rest ->
                      let nextOrder = i : order
                       in seq nextOrder (walk seen incoming nextOrder rest)
                    OpenBlock i : rest ->
                      if IS.member i seen
                        then walk seen incoming order rest
                        else case IM.lookup i blocks of
                          Nothing -> Left ("unknown block " ++ showInt i)
                          Just (LowBlock _ _ _ term) ->
                            let out = edges term
                                record preds (LowEdge j _) =
                                  let prev = IM.findWithDefault [] j preds
                                      xs = i : prev
                                      next = IM.insert j xs preds
                                   in seq prev (seq xs (seq next next))
                                after = L.foldlStrict record incoming out
                                tasks = pushOut (CloseBlock i : rest) out
                                nextSeen = IS.insert i seen
                             in seq after (seq tasks (seq nextSeen (walk nextSeen after order tasks)))
                )
            )
        )

commonDominator :: IntMap DomLink -> Int -> Int -> Int
commonDominator links a b =
  if a == b
    then a
    else case (IM.lookup a links, IM.lookup b links) of
      (Just (DomLink i parent), Just (DomLink j other)) ->
        if i > j then commonDominator links parent b else commonDominator links a other
      _ -> panic "missing predecessor in dominator tree"

domParents :: Int -> [Int] -> IntMap [Int] -> IntMap DomLink
domParents entry order incoming =
  let rootLink = DomLink 0 entry
      initLinks = seq rootLink (IM.singleton entry rootLink)
   in seq initLinks (initial initLinks 1 order)
  where
    -- domOrder visits each reachable block once. While all predecessors
    -- of each non-entry block are already linked, its parent is final.
    -- At the first missing predecessor restart that block with the
    -- ordinary algorithm and a full refinement pass pending.
    initial links rank pending =
      seq
        links
        ( seq
            rank
            ( case pending of
                [] -> links
                i : more ->
                  let advance parent =
                        let link = DomLink rank parent
                         in seq link (initial (IM.insert i link links) (rank + 1) more)
                      consider best ps =
                        seq
                          best
                          ( case ps of
                              [] -> advance best
                              p : rest ->
                                if IM.member p links
                                  then consider (commonDominator links best p) rest
                                  else loop links True rank pending
                          )
                   in case IM.findWithDefault [] i incoming of
                        p : rest -> if IM.member p links then consider p rest else loop links True rank pending
                        [] -> panic "reachable block has no predecessor"
            )
        )

    loop links changed rank rest =
      seq
        links
        ( seq
            rank
            ( case rest of
                [] -> if changed then loop links False 1 order else links
                i : more ->
                  let consider best p =
                        if IM.member p links
                          then if best < 0 then p else commonDominator links best p
                          else best
                      parent = L.foldlStrict consider (0 - 1) (IM.findWithDefault [] i incoming)
                      nextRank = rank + 1
                      update =
                        let link = DomLink rank parent
                            after = IM.insert i link links
                         in seq link (seq after (seq nextRank (loop after True nextRank more)))
                   in if parent < 0
                        then panic "reachable block has no predecessor"
                        else case IM.lookup i links of
                          Just (DomLink _ old) ->
                            if old == parent
                              then seq nextRank (loop links changed nextRank more)
                              else update
                          Nothing -> update
            )
        )

dominators :: Int -> IntMap LowBlock -> Either String (IntMap IntSet)
dominators entry blocks =
  let start = IM.singleton entry (IS.singleton entry)
      extend tree facts i = case IM.lookup i tree of
        Nothing -> panic "missing dominator"
        Just (DomLink _ parent) ->
          let ancestors = IS.insert i (IM.findWithDefault IS.empty parent facts)
           in seq ancestors (IM.insert i ancestors facts)
   in case IM.lookup entry blocks of
        Just (LowBlock _ _ _ term) ->
          if IM.size blocks == 1 && L.all (\(LowEdge j _) -> j == entry) (edges term)
            then Right start
            else do
              (order, incoming) <- domOrder entry blocks
              case order of
                [] -> Left "no entry block"
                _ : sorted ->
                  let tree = domParents entry sorted incoming
                   in Right (L.foldlStrict (extend tree) start sorted)
        Nothing -> Left ("unknown block " ++ showInt entry)

use :: Site -> LowType -> LowValue -> Either String ()
use (Site _ (ControlGraph _ defs) block dom pos) t value = case value of
  LReg r -> case defs r of
    Nothing -> Left ("undefined register %" ++ showInt r)
    Just (Definition owner k actual) -> do
      check (sameType t actual) ("representation mismatch for %" ++ showInt r ++ " expected " ++ showInt (typeCode t) ++ " actual " ++ showInt (typeCode actual))
      check
        (if block == owner then k < pos else owner < 0 || IS.member owner dom)
        ("definition does not dominate use of %" ++ showInt r)
  LImm n ->
    check
      (L.not (sameType t LF64) && (L.not (sameType t LI1) || n == 0 || n == 1))
      "invalid immediate"
  LBits _ -> check (sameType t LF64) "floating bits used as integer"
  LSymbol name -> check (sameType t LPtr && stringLength name > 0) "expected an address symbol"

address :: Site -> LowValue -> Either String ()
address s@(Site _ (ControlGraph _ defs) _ _ _) x = case x of
  LReg r -> case defs r of
    Just (Definition _ _ LGc) -> use s LGc x
    _ -> use s LPtr x
  _ -> use s LPtr x

values :: Site -> [LowType] -> [LowValue] -> Either String ()
values s types xs = case types of
  [] -> case xs of
    [] -> Right ()
    _ -> Left "too many values"
  t : rest -> case xs of
    [] -> Left "too few values"
    v : vs -> do
      use s t v
      values s rest vs

sameTypes :: [LowType] -> [LowType] -> Bool
sameTypes xs ys = case xs of
  [] -> case ys of
    [] -> True
    _ -> False
  a : more -> case ys of
    [] -> False
    b : rest -> sameType a b && sameTypes more rest

validPrivateDualAtom :: LowType -> Bool
validPrivateDualAtom ty = case ty of
  LGc -> True
  LI64 -> True
  LF64 -> True
  _ -> False

validPrivateDualShape :: [LowType] -> Bool
validPrivateDualShape ts = case ts of
  [a, b] -> validPrivateDualAtom a && validPrivateDualAtom b
  _ -> False

invocation :: Bool -> Site -> [LowType] -> LowValue -> [(LowType, LowValue)] -> Either String ()
invocation strictReturns s@(Site signature _ _ _ _) rets target args = do
  use s LPtr target
  L.mapM_ (\(t, v) -> use s t v) args
  check (L.length rets <= 2) "too many call results"
  case target of
    LSymbol name -> case signature name of
      Nothing -> Left ("unknown call target " ++ name)
      Just (Signature ts rs) -> do
        check (sameTypes ts (L.map L.fst args) && sameTypes rs rets) ("invalid call signature for " ++ name)
        if strictReturns && L.length rets > 1
          then check (validPrivateDualShape rets) ("unsupported private multi-return shape for " ++ name)
          else Right ()
    LReg _ ->
      if strictReturns && L.length rets > 1
        then Left "indirect call or tail call cannot return multiple values"
        else Right ()
    _ -> Left "invalid call target"

integer :: LowType -> Bool
integer ty = typeCode ty >= typeCode LI1 && typeCode ty <= typeCode LI64

width :: LowType -> Int
width ty = case ty of
  LI1 -> 1
  LI8 -> 8
  LI16 -> 16
  LI32 -> 32
  _ -> 64

conversion :: Site -> LowType -> LowUnary -> LowValue -> Either String ()
conversion s t op x =
  let as src ok = do
        check ok "invalid unary operand types"
        use s src x
      extends src = as src (integer src && integer t && width src < width t)
   in case op of
        LSIToFP -> as LI64 (sameType t LF64)
        LFSqrt -> as LF64 (sameType t LF64)
        LZExt src -> extends src
        LSExt src -> extends src
        LTrunc src -> as src (integer src && integer t && width src > width t)
        LBitcast src -> as src (width src == width t)
        LByteSwap -> as t (sameType t LI32 || sameType t LI64)
        _ -> as t (integer t)

floating :: LowBin -> Bool
floating op = case op of
  LFAdd -> True
  LFSub -> True
  LFMul -> True
  LFDiv -> True
  _ -> False

instruction :: Bool -> Site -> LowInst -> Either String ()
instruction strictReturns s op = case op of
  LCopy _ t x -> use s t x
  LBin _ LPtr bin x y -> do
    case bin of
      LAdd -> Right ()
      LSub -> Right ()
      _ -> Left "invalid address operation"
    address s x
    use s LI64 y
  LBin _ t bin x y -> do
    check (if floating bin then sameType t LF64 else integer t) "invalid arithmetic type"
    use s t x
    use s t y
  LCmp _ t cmp x y -> do
    let ok = case cmp of
          LFOEq -> sameType t LF64
          LFOLt -> sameType t LF64
          LEq -> L.not (sameType t LF64)
          LNe -> L.not (sameType t LF64)
          _ -> integer t || sameType t LPtr
    check ok "invalid comparison type"
    use s t x
    use s t y
  LSelect _ t test x y -> do
    use s LI1 test
    use s t x
    use s t y
  LUnary _ t un x -> conversion s t un x
  LOverflow _ _ bin x y -> do
    case bin of
      LAdd -> Right ()
      LSub -> Right ()
      LMul -> Right ()
      _ -> Left "invalid overflow operation"
    use s LI64 x
    use s LI64 y
  LLoad _ _ base _ -> address s base
  LStore t x base _ -> do
    use s t x
    address s base
  LAlloca _ bytes align ->
    check (bytes > 0 && align > 0 && andInt align (align - 1) == 0) "invalid stack allocation"
  LCall rets target args -> invocation strictReturns s (L.map L.snd rets) target args

terminator :: Bool -> Site -> [LowType] -> LowTerm -> Either String ()
terminator strictReturns s@(Site _ (ControlGraph blocks _) _ _ _) rets term = do
  let edge (LowEdge target args) = case IM.lookup target blocks of
        Nothing -> Left "unknown branch target"
        Just (LowBlock _ params _ _) -> values s (L.map L.snd params) args
  case term of
    LJump e -> edge e
    LTryBump bytes mask y n -> do
      edge (LowEdge n [])
      case IM.lookup y blocks of
        Just success -> check (validBumpInit bytes mask success) "invalid nursery allocation or initializer"
        Nothing -> Left "unknown nursery success target"
    LBranch cond y n -> do
      use s LI1 cond
      edge y
      edge n
    LSwitch t v arms fallback -> do
      check (integer t) "non-integer switch"
      use s t v
      let key (k, _) = if width t == 64 then k else andInt k (shiftLInt 1 (width t) - 1)
      check (IS.size (IS.fromList (L.map key arms)) == L.length arms) "duplicate switch case"
      L.mapM_ (\(_, e) -> edge e) arms
      edge fallback
    LRet xs -> values s rets xs
    LTail target args -> invocation strictReturns s rets target args
    LTrap -> Right ()

verifyBlock :: Bool -> (String -> Maybe Signature) -> ControlGraph -> IntMap IntSet -> [LowType] -> LowBlock -> Either String ()
verifyBlock strictReturns signature graph doms results (LowBlock i _ code term) =
  case IM.lookup i doms of
    Nothing -> Left "unreachable block"
    Just dom ->
      let go position rest =
            let s = Site signature graph i dom position
             in case rest of
                  [] -> terminator strictReturns s results term
                  op : ops -> do
                    instruction strictReturns s op
                    go (position + 1) ops
       in case go 1 code of
            Left err -> Left ("block " ++ showInt i ++ ": " ++ err)
            Right () -> Right ()

verifyLowWithPolicy :: Bool -> (String -> Maybe Signature) -> LowFunction -> Either String ()
verifyLowWithPolicy strictReturns signature (LowFunction name public args rets blocks) =
  let verify = case blocks of
        [] -> Left "no entry block"
        LowBlock i params _ _ : _ -> do
          check (L.length params == 0) "entry block has parameters"
          check (stringLength name > 0) "empty function symbol"
          check (L.length rets <= 2) "more than two return values"
          if strictReturns
            then do
              check (L.not public || L.length rets <= 1) "public function cannot return multiple values"
              check (L.length rets <= 1 || validPrivateDualShape rets) "unsupported private multi-return shape"
              case signature name of
                Just (Signature dArgs dRets) ->
                  check
                    (sameTypes dArgs (L.map L.snd args) && sameTypes dRets rets)
                    ("definition signature disagrees with declaration for " ++ name)
                Nothing ->
                  check (L.length rets <= 1) ("undeclared multi-return definition for " ++ name)
            else Right ()
          graph <- indexGraph args blocks
          case graph of
            ControlGraph table _ -> do
              doms <- dominators i table
              L.mapM_ (verifyBlock strictReturns signature graph doms rets) blocks
   in case verify of
        Left msg -> Left (name ++ ": " ++ msg)
        Right () -> Right ()

verifyLow :: (String -> Maybe Signature) -> LowFunction -> Either String ()
verifyLow = verifyLowWithPolicy False

-- Fail-closed allowlist of C runtime, libc and native helper symbols
-- statically audited in runtime/mlf_runtime_core.c and
-- Bootstrap/Native/Helpers.hs to neither allocate on the MLF managed heap
-- nor invoke force_fast()/mlf_force(). Forcing or allocating helpers such
-- as mlf_tag, mlf_field, mlf_byte, mlf_truth, mlf_int_to_double,
-- mlf.unbox.int64 (calls mlf.force.deferred at Helpers.hs:1479) and
-- mlf.box.int64 (tail-calls mlf_box_int64 at Helpers.hs:1496) are excluded.
-- Contract boundary: NOALLOC guarantees no MLF managed-heap allocation or
-- thunk forcing; mlf_wb_slot_slow may grow its C remembered-set buffer via
-- libc realloc, and failure traps terminate the process. Soundness assumes
-- callers do not pass mlf_nursery_fast through opaque pointer parameters
-- and that every symbol approved by calleeAllowed itself satisfies NOALLOC.
nonAllocatingRuntimeSymbols :: [String]
nonAllocatingRuntimeSymbols =
  [ "mlf_bounds_failure",
    "mlf_match_failure",
    "mlf_peek",
    "mlf_wb_slot_slow",
    "mlf.wb.slot",
    "memcpy",
    "memmove",
    "memcmp",
    "memset"
  ]

isNonAllocatingRuntimeSymbol :: String -> Bool
isNonAllocatingRuntimeSymbol name = L.elem eqString name nonAllocatingRuntimeSymbols

validNoAllocSymbol :: String -> Bool
validNoAllocSymbol name =
  let end = stringLength name
      scan i = if i == end then True else stringCodeAt name i /= 0 && scan (i + 1)
   in end > 0 && scan 0

noAllocValue :: LowValue -> Either String ()
noAllocValue val = case val of
  LSymbol sym ->
    if eqString sym "mlf_nursery_fast"
      then Left "NOALLOC forbids direct nursery allocator state access (mlf_nursery_fast)"
      else Right ()
  _ -> Right ()

noAllocValues :: [LowValue] -> Either String ()
noAllocValues xs = case xs of
  [] -> Right ()
  v : rest -> case noAllocValue v of
    Left err -> Left err
    Right () -> noAllocValues rest

noAllocCallArgs :: [(LowType, LowValue)] -> Either String ()
noAllocCallArgs xs = case xs of
  [] -> Right ()
  (_, v) : rest -> case noAllocValue v of
    Left err -> Left err
    Right () -> noAllocCallArgs rest

noAllocSwitchArms :: [(Int, LowEdge)] -> Either String ()
noAllocSwitchArms arms = case arms of
  [] -> Right ()
  (_, LowEdge _ args) : rest -> case noAllocValues args of
    Left err -> Left err
    Right () -> noAllocSwitchArms rest

noAllocTarget :: String -> (String -> Bool) -> String -> LowValue -> Either String ()
noAllocTarget self calleeAllowed kind target = case target of
  LSymbol sym ->
    if L.not (validNoAllocSymbol sym)
      then Left ("NOALLOC forbids invalid " ++ kind ++ " symbol")
      else
        if eqString sym "mlf_nursery_fast"
          then Left "NOALLOC forbids direct nursery allocator state access (mlf_nursery_fast)"
          else
            if eqString sym self || isNonAllocatingRuntimeSymbol sym || calleeAllowed sym
              then Right ()
              else Left ("NOALLOC forbids allocating or unverified " ++ kind ++ " to " ++ sym)
  LReg _ -> Left ("NOALLOC forbids indirect " ++ kind)
  _ -> Left ("NOALLOC forbids invalid " ++ kind ++ " target")

noAllocInst :: String -> (String -> Bool) -> LowInst -> Either String ()
noAllocInst self calleeAllowed op = case op of
  LCopy _ _ x -> noAllocValue x
  LBin _ _ _ x y -> noAllocValues [x, y]
  LCmp _ _ _ x y -> noAllocValues [x, y]
  LSelect _ _ c x y -> noAllocValues [c, x, y]
  LUnary _ _ _ x -> noAllocValue x
  LOverflow _ _ _ x y -> noAllocValues [x, y]
  LLoad _ _ base _ -> noAllocValue base
  LStore _ x base _ -> noAllocValues [x, base]
  LAlloca _ _ _ -> Right ()
  LCall _ target args -> case noAllocTarget self calleeAllowed "call" target of
    Left err -> Left err
    Right () -> noAllocCallArgs args

noAllocTerm :: String -> (String -> Bool) -> LowTerm -> Either String ()
noAllocTerm self calleeAllowed term = case term of
  LTryBump _ _ _ _ -> Left "NOALLOC forbids nursery bump allocation (LTryBump)"
  LTail target args -> case noAllocTarget self calleeAllowed "tail call" target of
    Left err -> Left err
    Right () -> noAllocCallArgs args
  LRet xs -> noAllocValues xs
  LJump (LowEdge _ xs) -> noAllocValues xs
  LBranch c (LowEdge _ ys) (LowEdge _ ns) -> case noAllocValue c of
    Left err -> Left err
    Right () -> case noAllocValues ys of
      Left err -> Left err
      Right () -> noAllocValues ns
  LSwitch _ v arms (LowEdge _ fb) -> case noAllocValue v of
    Left err -> Left err
    Right () -> case noAllocSwitchArms arms of
      Left err -> Left err
      Right () -> noAllocValues fb
  LTrap -> Right ()

noAllocBlock :: String -> (String -> Bool) -> LowBlock -> Either String ()
noAllocBlock self calleeAllowed (LowBlock i _ code term) =
  let checkInst rest = case rest of
        [] -> noAllocTerm self calleeAllowed term
        op : ops -> case noAllocInst self calleeAllowed op of
          Left err -> Left err
          Right () -> checkInst ops
   in case checkInst code of
        Left err -> Left ("block " ++ showInt i ++ ": " ++ err)
        Right () -> Right ()

-- Enforce the static NOALLOC audit contract across every block of a
-- LowFunction: forbid LTryBump terminators, direct references to
-- mlf_nursery_fast in any operand position, invalid symbol names, and
-- indirect calls/tail calls; require every direct call/tail call target
-- to be either the function itself, an audited non-allocating runtime or
-- helper symbol, or explicitly approved by calleeAllowed.
verifyNoAlloc :: (String -> Bool) -> LowFunction -> Either String ()
verifyNoAlloc calleeAllowed (LowFunction name _ _ _ blocks) =
  let walk rest = case rest of
        [] -> Right ()
        blk : more -> case noAllocBlock name calleeAllowed blk of
          Left err -> Left (name ++ ": " ++ err)
          Right () -> walk more
   in if L.not (validNoAllocSymbol name)
        then Left (name ++ ": invalid function symbol")
        else case blocks of
          [] -> Left (name ++ ": no entry block")
          _ -> walk blocks

verifyLowWithNoAlloc :: Bool -> (String -> Maybe Signature) -> (String -> Bool) -> LowFunction -> Either String ()
verifyLowWithNoAlloc strictReturns signature calleeAllowed fn = do
  verifyLowWithPolicy strictReturns signature fn
  verifyNoAlloc calleeAllowed fn
