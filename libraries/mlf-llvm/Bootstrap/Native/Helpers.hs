-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Helpers where

import qualified Bootstrap.Map as M
import Bootstrap.NCG.Object
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Primitive as NP
import Bootstrap.Native.Runtime
import qualified Bootstrap.Native.Scalar as Scalar
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Keep the registry in a fixed emission order. Both signatures and the
-- dependency graph come from these definitions, never a parallel manifest.
helperDefinitions :: [LowFunction]
helperDefinitions =
  L.concat
    [ [ forceReady "mlf.force",
        forceReady "mlf.force.worker",
        forceDeferred,
        forceEnter,
        forward "mlf.force.spine" "mlf_force",
        forceApplication,
        writeBarrier,
        checkEnvironment,
        constructorTag,
        constructorField,
        bump32,
        allocateConstructor,
        forward "mlf.construct.1" "mlf_constructor1",
        forward "mlf.construct.2" "mlf_constructor2",
        forward "mlf.construct.wide" "mlf_constructor_new",
        constructRows False False,
        constructRows True False,
        constructRows False True,
        constructRows True True,
        forward "mlf.allocate.thunk" "mlf_thunk_new",
        forward "mlf.allocate.closure" "mlf_closure_new",
        forward "mlf.thunk.inline" "mlf_thunk",
        forward "mlf.closure.inline" "mlf_closure",
        forward "mlf.closure.multi.inline" "mlf_closure_multi",
        forward "mlf.application.inline" "mlf_application",
        textLength False,
        textLength True,
        textCodeAt,
        compareText "mlf.eq.string" True,
        compareText "mlf.compare.string" False
      ],
      L.map sharedInteger integerOperations,
      L.concatMap stateAction P.allPrimitives,
      L.map (capture True) (L.range 1 7),
      L.map (capture False) (L.range 1 7),
      [ closureChain,
        closureNext,
        closureLink,
        curryStart "mlf.curry.step0.2" Nothing,
        curryStart "mlf.curry.step0.compact" (Just (compactName 2)),
        curryStart "mlf.curry.step0.env" (Just "mlf.curry.env.step")
      ],
      L.map curryCompact (L.range 2 6),
      [curryEnv]
    ]

helperName :: LowFunction -> String
helperName (LowFunction name _ _ _ _) = name

helperNames :: [String]
helperNames = L.map helperName helperDefinitions

helperFunctions :: [(String, Signature)]
helperFunctions = L.map (\(LowFunction name _ params results _) -> (name, Signature (L.map L.snd params) results)) helperDefinitions

helperTable :: Map String LowFunction
helperTable = M.fromList compareString (L.map (\fn -> (helperName fn, fn)) helperDefinitions)

helperSignature :: String -> Maybe Signature
helperSignature name =
  case M.lookup compareString name helperTable of
    Nothing -> Nothing
    Just (LowFunction _ _ params results _) -> Just (Signature (L.map L.snd params) results)

checkedHelperCall :: Int -> String -> [LowValue] -> Either String LowInst
checkedHelperCall = checkedCall helperSignature

helperCall :: Int -> String -> [LowValue] -> LowInst
helperCall dest name values = requireCall (checkedHelperCall dest name values)

-- Unknown names here include generated entries, static data and external
-- runtime calls. Check user-derived helper names with checkedHelperCall.
helpersFor :: [String] -> [LowFunction]
helpersFor names =
  let needed = L.foldlStrict includeHelper S.empty names
   in L.filter (\fn -> S.member compareString (helperName fn) needed) helperDefinitions

includeHelper :: Set String -> String -> Set String
includeHelper seen name =
  if S.member compareString name seen
    then seen
    else case M.lookup compareString name helperTable of
      Nothing -> seen
      Just fn -> L.foldlStrict includeHelper (S.insert compareString name seen) (referencedSymbols fn)

staticSymbols :: Static -> [String]
staticSymbols (Static _ _ _ _ dataItems) =
  L.concatMap
    ( \item -> case item of
        Pointer name _ -> [name]
        _ -> []
    )
    dataItems

referencedSymbols :: LowFunction -> [String]
referencedSymbols (LowFunction _ _ _ _ blocks) = references symbol blocks

symbol :: LowValue -> [String]
symbol value = case value of
  LSymbol name -> [name]
  _ -> []

-- One traversal for symbol reachability and SSA use counting. Include
-- indirect callees, both store operands and all outgoing edge arguments.
references :: forall a. (LowValue -> [a]) -> [LowBlock] -> [a]
references pick blocks =
  let many = L.concatMap pick
      edge (LowEdge _ args) = many args
      call target args = L.append (pick target) (L.concatMap (\(_, v) -> pick v) args)
      instruction inst = case inst of
        LCopy _ _ x -> pick x
        LBin _ _ _ x y -> many [x, y]
        LCmp _ _ _ x y -> many [x, y]
        LSelect _ _ x y z -> many [x, y, z]
        LUnary _ _ _ x -> pick x
        LOverflow _ _ _ x y -> many [x, y]
        LLoad _ _ x _ -> pick x
        LStore _ x y _ -> many [x, y]
        LAlloca _ _ _ -> []
        LCall _ target args -> call target args
      exit term = case term of
        LRet args -> many args
        LJump target -> edge target
        LBranch cond yes no -> L.concat [pick cond, edge yes, edge no]
        LSwitch _ x cases other -> L.concat [pick x, L.concatMap (\(_, target) -> edge target) cases, edge other]
        LTail target args -> call target args
        LTryBump _ _ _ _ -> pick (LSymbol "mlf_nursery_fast")
        LTrap -> []
   in L.concatMap (\(LowBlock _ _ insts term) -> L.append (L.concatMap instruction insts) (exit term)) blocks

-- Arguments occupy consecutive value ids from zero. Block and value ids
-- are separate namespaces.
function :: String -> [LowType] -> [LowType] -> [LowBlock] -> LowFunction
function name args results blocks =
  LowFunction name False (L.zip (L.range 0 (L.length args - 1)) args) results blocks

block :: Int -> [LowInst] -> LowTerm -> LowBlock
block label instructions term = LowBlock label [] instructions term

branch :: Int -> Int -> Int -> LowTerm
branch cond yes no = LBranch (LReg cond) (LowEdge yes []) (LowEdge no [])

ret :: Int -> LowTerm
ret result = LRet [LReg result]

forward :: String -> String -> LowFunction
forward name entry =
  case runtimeSignature entry of
    Just (Signature args results) ->
      let operands = L.zip args (L.map LReg (L.range 0 (L.length args - 1)))
       in function name args results [block 0 [] (LTail (LSymbol entry) operands)]
    Nothing -> panic ("missing native entry " ++ entry)

-- All immediates and displaced WHNFs have a nonzero low nibble. Zero,
-- including NULL, must take the deferred path.
readyTest :: Int -> LowValue -> [LowInst]
readyTest base value =
  [ LUnary base LI64 (LBitcast LGc) value,
    LBin (base + 1) LI64 LAnd (LReg base) (LImm 15),
    LCmp (base + 2) LI64 LNe (LReg (base + 1)) (LImm 0)
  ]

forceReady :: String -> LowFunction
forceReady name =
  function
    name
    [LGc]
    [LGc]
    [ block 0 (readyTest 1 (LReg 0)) (branch 3 1 2),
      block 1 [] (ret 0),
      block 2 [] (LTail (LSymbol "mlf.force.deferred") [(LGc, LReg 0)])
    ]

forceDeferred :: LowFunction
forceDeferred =
  function
    "mlf.force.deferred"
    [LGc]
    [LGc]
    [ block 0 [LCmp 1 LGc LEq (LReg 0) (LImm 0)] (branch 1 5 1),
      -- For non-null, aligned values the ABI v10 tags are HOLE (0),
      -- BUSY (1), INDIRECT (2), THUNK (3) and APPLICATION (4).
      -- Only INDIRECT and THUNK have bit 1 set. Their first payload
      -- word is either the result or the callback. No GC point splits
      -- this pair of loads from the tail transfer to the private helper.
      block
        1
        [ LLoad 2 LI64 (LReg 0) 0,
          LLoad 5 LGc (LReg 0) 8,
          LBin 9 LI64 LAnd (LReg 2) (LImm 2),
          LCmp 3 LI64 LNe (LReg 9) (LImm 0)
        ]
        (branch 3 4 5),
      block
        4
        [ LBin 10 LI64 LAnd (LReg 2) (LImm 1),
          LCmp 4 LI64 LNe (LReg 10) (LImm 0)
        ]
        (branch 4 6 2),
      block 2 (readyTest 6 (LReg 5)) (branch 8 3 5),
      block 3 [] (ret 5),
      block 6 [LUnary 11 LPtr (LBitcast LGc) (LReg 5)] (LTail (LSymbol "mlf.force.enter") [(LGc, LReg 0), (LI64, LReg 2), (LPtr, LReg 11)]),
      block 5 [] (LTail (LSymbol "mlf_force") [(LGc, LReg 0)])
    ]

publishThunk :: LowValue -> LowValue -> [LowInst]
publishThunk owner result =
  [ LStore LI64 (LImm 2) owner 0,
    LStore LGc result owner 8,
    LStore LPtr (LImm 0) owner 16
  ]

-- Compact captures start one word after the pseudo-environment. BUSY
-- retains the aux count so the collector can still scan live captures
-- during callback evaluation. Hand a deferred callback result to the
-- iterative C update loop. Calling mlf.force here would stack one frame
-- per thunk waiting to publish INDIRECT.
forceEnter :: LowFunction
forceEnter =
  function
    "mlf.force.enter"
    [LGc, LI64, LPtr]
    [LGc]
    ( L.concat
        [ [ block
              0
              [ LUnary 4 LPtr (LBitcast LGc) (LReg 0),
                LBin 3 LPtr LAdd (LReg 4) (LImm 8),
                -- ABI v10 gives a THUNK the header 3 + (captureCount << 16).
                -- Subtract two to publish BUSY with all captures intact.
                LBin 26 LI64 LSub (LReg 1) (LImm 2),
                LStore LI64 (LReg 26) (LReg 4) 0,
                LStore LPtr (LImm 0) (LReg 4) 8,
                LCmp 5 LI64 LNe (LReg 1) (LImm 3)
              ]
              (LBranch (LReg 5) (LowEdge 2 [LReg 3]) (LowEdge 1 [])),
            block
              1
              [ LLoad 6 LPtr (LReg 4) 16,
                LStore LPtr (LImm 0) (LReg 4) 16
              ]
              (LJump (LowEdge 2 [LReg 6])),
            LowBlock
              2
              [(7, LPtr)]
              [ LCall [(8, LGc)] (LReg 2) [(LPtr, LReg 7), (LGc, LImm 0)],
                LUnary 9 LI64 (LBitcast LGc) (LReg 8),
                LBin 10 LI64 LAnd (LReg 9) (LImm 7),
                LCmp 11 LI64 LNe (LReg 10) (LImm 0)
              ]
              (branch 11 10 11),
            -- A direct immediate needs neither the iterative update loop
            -- nor a remembered slot. For other values bit 3 tells us
            -- whether the callback returned a heap value in WHNF.
            block 10 (publishThunk (LReg 4) (LReg 8)) (ret 8),
            block
              11
              [ LBin 27 LI64 LAnd (LReg 9) (LImm 8),
                LCmp 28 LI64 LNe (LReg 27) (LImm 0)
              ]
              (LBranch (LReg 28) (LowEdge 4 [LReg 8]) (LowEdge 3 [])),
            block 3 [helperCall 12 "mlf.force.spine" [LReg 8]] (LJump (LowEdge 4 [LReg 12])),
            LowBlock
              4
              [(13, LGc)]
              (LUnary 14 LI64 (LBitcast LGc) (LReg 13) : publishThunk (LReg 4) (LReg 13))
              (LJump (LowEdge 6 []))
          ],
          barrierRange 17 6 (LReg 4) (LReg 14) 8 9,
          [ -- The iterative path can still return an immediate whose
            -- bit pattern falls in the nursery address range.
            block
              8
              [ LBin 15 LI64 LAnd (LReg 14) (LImm 7),
                LCmp 16 LI64 LNe (LReg 15) (LImm 0)
              ]
              (branch 16 9 12),
            block
              12
              [ LBin 24 LPtr LAdd (LReg 4) (LImm 8),
                runtimeCall 0 "mlf_wb_slot_slow" [LReg 4, LReg 24, LReg 13],
                -- The value is already published in this cell. Reload on the
                -- slow edge so the common return need not keep a second
                -- callee-saved register live across the barrier.
                LLoad 25 LGc (LReg 4) 8
              ]
              (ret 25),
            block 9 [] (ret 13)
          ]
        ]
    )

forceApplication :: LowFunction
forceApplication =
  function
    "mlf.force.application"
    [LGc, LGc]
    [LGc]
    [ block
        0
        [ helperCall 2 "mlf.force" [LReg 0],
          LUnary 3 LI64 (LBitcast LGc) (LReg 2),
          LBin 4 LI64 LAnd (LReg 3) (LImm 15),
          LCmp 5 LI64 LEq (LReg 4) (LImm 8)
        ]
        (branch 5 1 3),
      block
        1
        [ LLoad 6 LI8 (LReg 2) (-8),
          LCmp 7 LI8 LEq (LReg 6) (LImm 5),
          LCmp 8 LI8 LEq (LReg 6) (LImm 41),
          LBin 9 LI1 LOr (LReg 7) (LReg 8)
        ]
        (branch 9 2 3),
      block
        2
        [ LLoad 10 LPtr (LReg 2) 0,
          LLoad 11 LI16 (LReg 2) (-6),
          LCmp 12 LI16 LNe (LReg 11) (LImm 0),
          LLoad 13 LPtr (LReg 2) 8,
          LUnary 14 LPtr (LBitcast LGc) (LReg 2),
          LSelect 15 LPtr (LReg 12) (LReg 14) (LReg 13),
          LCall [(16, LGc)] (LReg 10) [(LPtr, LReg 15), (LGc, LReg 1)]
        ]
        (LTail (LSymbol "mlf.force") [(LGc, LReg 16)]),
      block 3 [helperCall 17 "mlf.application.inline" [LReg 2, LReg 1]] (LTail (LSymbol "mlf_force") [(LGc, LReg 17)])
    ]

-- Sites beyond the inlining budget share a leaf implementation. Use
-- the original tail call for a deferred value, partial constructor, wide
-- field access, null slot or invalid operand. It owns error reporting.
constructorTag :: LowFunction
constructorTag =
  function
    "mlf.tag"
    [LGc]
    [LI64]
    [ block
        0
        [ LUnary 1 LI64 (LBitcast LGc) (LReg 0),
          LBin 2 LI64 LAnd (LReg 1) (LImm 15),
          LCmp 3 LI64 LEq (LReg 2) (LImm 8)
        ]
        (branch 3 1 3),
      block
        1
        [ LLoad 4 LI64 (LReg 0) (-8),
          LBin 5 LI64 LAnd (LReg 4) (LImm 239),
          LCmp 6 LI64 LEq (LReg 5) (LImm 12)
        ]
        (branch 6 2 5),
      block 2 [LBin 7 LI64 LLShr (LReg 4) (LImm 16)] (ret 7),
      block
        3
        [ LBin 8 LI64 LAnd (LReg 1) (LImm 7),
          LCmp 9 LI64 LEq (LReg 8) (LImm 4)
        ]
        (branch 9 4 5),
      block 4 [LBin 10 LI64 LLShr (LReg 1) (LImm 3)] (ret 10),
      block 5 [] (LTail (LSymbol "mlf_tag") [(LGc, LReg 0)])
    ]

constructorField :: LowFunction
constructorField =
  function
    "mlf.field"
    [LGc, LI64]
    [LGc]
    [ block
        0
        [ LUnary 2 LI64 (LBitcast LGc) (LReg 0),
          LBin 3 LI64 LAnd (LReg 2) (LImm 15),
          LCmp 4 LI64 LEq (LReg 3) (LImm 8)
        ]
        (branch 4 1 5),
      block 1 [LLoad 5 LI8 (LReg 0) (-8), LCmp 6 LI8 LEq (LReg 5) (LImm 12)] (branch 6 2 5),
      block
        2
        [ LLoad 7 LI8 (LReg 0) (-7),
          LUnary 8 LI64 (LZExt LI8) (LReg 7),
          LCmp 9 LI64 LULt (LReg 1) (LReg 8)
        ]
        (branch 9 3 5),
      block
        3
        [ LBin 10 LI64 LShl (LReg 1) (LImm 3),
          LBin 11 LPtr LAdd (LReg 0) (LReg 10),
          LLoad 12 LGc (LReg 11) 0,
          LCmp 13 LGc LNe (LReg 12) (LImm 0)
        ]
        (branch 13 4 5),
      block 4 [] (ret 12),
      block 5 [] (LTail (LSymbol "mlf_field") [(LGc, LReg 0), (LI64, LReg 1)])
    ]

-- Validate an unpublished standalone environment after its initial stores.
-- Check groups of four, then the remaining slots. A null capture takes the
-- same checked failure path as an ordinary mlf_env_set. The success path
-- performs no calls, allocation or forcing.
checkEnvironment :: LowFunction
checkEnvironment =
  let check i =
        let value = 9 + i * 2
            offset = (i + 1) * 8
         in LowBlock
              (i + 1)
              (if i == 0 then [(8, LPtr)] else [])
              [ LLoad value LGc (LReg 8) offset,
                LCmp (value + 1) LGc LEq (LReg value) (LImm 0)
              ]
              (branch (value + 1) 9 (i + 2))
   in function
        "mlf.env.check"
        [LPtr]
        []
        [ block
            0
            [ LLoad 1 LI32 (LReg 0) 0,
              LUnary 2 LI64 (LZExt LI32) (LReg 1),
              LBin 3 LI64 LShl (LReg 2) (LImm 3),
              LBin 4 LPtr LAdd (LReg 0) (LReg 3),
              LBin 5 LI64 LAnd (LReg 3) (LImm (0 - 32)),
              LBin 6 LPtr LAdd (LReg 0) (LReg 5),
              LCmp 7 LI64 LEq (LReg 5) (LImm 0)
            ]
            (LBranch (LReg 7) (LowEdge 6 [LReg 0]) (LowEdge 1 [LReg 0])),
          check 0,
          check 1,
          check 2,
          check 3,
          block
            5
            [ LBin 17 LPtr LAdd (LReg 8) (LImm 32),
              LCmp 18 LPtr LEq (LReg 17) (LReg 6)
            ]
            (LBranch (LReg 18) (LowEdge 6 [LReg 17]) (LowEdge 1 [LReg 17])),
          LowBlock 6 [(19, LPtr)] [LCmp 20 LPtr LEq (LReg 19) (LReg 4)] (branch 20 8 7),
          block
            7
            [ LLoad 21 LGc (LReg 19) 8,
              LBin 22 LPtr LAdd (LReg 19) (LImm 8),
              LCmp 23 LGc LEq (LReg 21) (LImm 0)
            ]
            (LBranch (LReg 23) (LowEdge 9 []) (LowEdge 6 [LReg 22])),
          block 8 [] (LRet []),
          block 9 [] (LTail (LSymbol "mlf_env_set") [(LPtr, LReg 0), (LI64, LImm 0), (LGc, LImm 0)])
        ]

-- After publishing the slot, only an old owner with a nursery pointer
-- needs the remembered-set call. Test the owner first because a newly
-- forced thunk is commonly still in the nursery. Three guard blocks
-- transfer to label+3 (call) or label+4 (return).
barrierGuard :: Int -> Int -> LowValue -> LowValue -> [LowBlock]
barrierGuard base label owner value =
  let r i = LReg (base + i)
      done = label + 4
   in block
        label
        [ LUnary base LI64 (LBitcast LGc) value,
          LBin (base + 1) LI64 LAnd (r 0) (LImm 7),
          LCmp (base + 2) LI64 LNe (r 1) (LImm 0)
        ]
        (branch (base + 2) done (label + 1))
        : barrierRange (base + 3) (label + 1) owner (r 0) (label + 3) done

barrierRange :: Int -> Int -> LowValue -> LowValue -> Int -> Int -> [LowBlock]
barrierRange base label owner bits hit done =
  let r i = LReg (base + i)
   in [ block
          label
          [ LLoad base LI64 (LSymbol "mlf_nursery_base") 0,
            LLoad (base + 1) LI64 (LSymbol "mlf_nursery_span") 0,
            LUnary (base + 2) LI64 (LBitcast LPtr) owner,
            LBin (base + 3) LI64 LSub (r 2) (r 0),
            LCmp (base + 4) LI64 LULt (r 3) (r 1)
          ]
          (branch (base + 4) done (label + 1)),
        block
          (label + 1)
          [ LBin (base + 5) LI64 LSub bits (r 0),
            LCmp (base + 6) LI64 LULt (r 5) (r 1)
          ]
          (branch (base + 6) hit done)
      ]

writeBarrier :: LowFunction
writeBarrier =
  function
    "mlf.wb.slot"
    [LPtr, LPtr, LGc]
    []
    ( L.append
        (barrierGuard 3 0 (LReg 0) (LReg 2))
        [ block 3 [] (LTail (LSymbol "mlf_wb_slot_slow") [(LPtr, LReg 0), (LPtr, LReg 1), (LGc, LReg 2)]),
          block 4 [] (LRet [])
        ]
    )

-- The fast state is published by the runtime as cursor, limit, block
-- start and bitmap. Each bit marks a 16-byte object start. Do not place a
-- GC point between this allocation and publication of the object header.
-- The test defines base through base+5. The success edge publishes the
-- cursor and bitmap using base+6 through base+17. The old cursor, at
-- base+1, points to the new object. Bytes must be a positive multiple of 16.
bumpCheck :: Int -> Int -> [LowInst]
bumpCheck base bytes = bumpCheckValue base (LImm bytes)

bumpCheckValue :: Int -> LowValue -> [LowInst]
bumpCheckValue base bytes =
  [ LCopy base LPtr (LSymbol "mlf_nursery_fast"),
    LLoad (base + 1) LPtr (LReg base) 0,
    LLoad (base + 2) LI64 (LReg base) 8,
    LUnary (base + 3) LI64 (LBitcast LPtr) (LReg (base + 1)),
    LBin (base + 4) LI64 LSub (LReg (base + 2)) (LReg (base + 3)),
    LCmp (base + 5) LI64 LUGe (LReg (base + 4)) bytes
  ]

-- Relative word/bit position can be computed even when the nursery is
-- disabled. In that state cursor, block start and limit are all zero. The
-- bitmap itself may be accessed only after a successful capacity check.
bumpPosition :: Int -> [LowInst]
bumpPosition base =
  [ LLoad (base + 7) LI64 (LReg base) 16,
    LBin (base + 8) LI64 LSub (LReg (base + 3)) (LReg (base + 7)),
    LBin (base + 9) LI64 LLShr (LReg (base + 8)) (LImm 4),
    LBin (base + 10) LI64 LAnd (LReg (base + 9)) (LImm 63)
  ]

-- All bits must fit the same bitmap word at the current position.
bumpAdvance :: Int -> Int -> Int -> [LowInst]
bumpAdvance base bytes mask = bumpAdvanceValue base (LImm bytes) mask

bumpAdvanceValue :: Int -> LowValue -> Int -> [LowInst]
bumpAdvanceValue base bytes mask =
  let r i = LReg (base + i)
   in [ LBin (base + 6) LPtr LAdd (r 1) bytes,
        LStore LPtr (r 6) (r 0) 0,
        LBin (base + 11) LI64 LShl (LImm mask) (r 10),
        LBin (base + 12) LI64 LLShr (r 8) (LImm 10),
        LBin (base + 13) LI64 LShl (r 12) (LImm 3),
        LLoad (base + 14) LPtr (r 0) 24,
        LBin (base + 15) LPtr LAdd (r 14) (r 13),
        LLoad (base + 16) LI64 (r 15) 0,
        LBin (base + 17) LI64 LOr (r 16) (r 11),
        LStore LI64 (r 17) (r 15) 0
      ]

bumpPublish :: Int -> Int -> [LowInst]
bumpPublish base bytes = L.append (bumpPosition base) (bumpAdvance base bytes 1)

bump32 :: LowFunction
bump32 =
  function
    "mlf.bump.32"
    []
    [LPtr]
    [ block 0 (bumpCheck 0 32) (branch 5 1 2),
      block 1 (bumpPublish 0 32) (ret 1),
      block 2 [] (LRet [LImm 0])
    ]

allocateConstructor :: LowFunction
allocateConstructor =
  function
    "mlf.allocate.constructor"
    [LI64, LI64, LI64]
    [LPtr]
    [block 0 [] (LTail (LSymbol "mlf_constructor_allocate") [(LI64, LReg 0), (LI64, LReg 1)])]

-- Rows contain complete handle words. Strides are differences in those
-- encoded words, not in unboxed integers. Each iteration prepends to the
-- suffix. A zero count leaves the suffix unchanged.
constructRows :: Bool -> Bool -> LowFunction
constructRows binary strided =
  let width = if binary then 2 else 1
      name = "mlf.construct." ++ (if strided then "strides." else "rows.") ++ showInt width
      prefix = if strided then L.replicate (width * 2) LI64 else [LPtr]
      count = L.length prefix
      rowTag = LReg (count + 1)
      cellTag = LReg (count + 2)
      suffix = LReg (count + 3)
      args = L.append prefix [LI64, LI64, LI64, LGc]
      items = if strided then L.range 0 (width - 1) else [0]
      param i = (8 + i, if strided then LI64 else LPtr)
      start = L.append (L.map LReg items) [LReg count, suffix]
      step = L.append (L.map (\i -> LReg (18 + i)) items) [LReg 17, LReg 16]
      params = L.append (L.map param items) [(10, LI64), (11, LGc)]
      load i =
        if strided
          then LUnary (12 + i) LGc (LBitcast LI64) (LReg (8 + i))
          else LLoad (12 + i) LGc (LReg 8) (8 * i)
      advance i =
        if strided
          then LBin (18 + i) LI64 LAdd (LReg (8 + i)) (LReg (width + i))
          else LBin 18 LPtr LAdd (LReg 8) (LImm (8 * width))
      row =
        if binary
          then helperCall 15 "mlf.construct.2" [rowTag, LReg 12, LReg 13]
          else helperCall 15 "mlf.construct.1" [rowTag, LReg 12]
   in function
        name
        args
        [LGc]
        [ block 0 [LCmp 14 LI64 LEq (LReg count) (LImm 0)] (LBranch (LReg 14) (LowEdge 2 [suffix]) (LowEdge 1 start)),
          LowBlock
            1
            params
            ( L.concat
                [ L.map load (L.range 0 (width - 1)),
                  [row, helperCall 16 "mlf.construct.2" [cellTag, LReg 15, LReg 11], LBin 17 LI64 LSub (LReg 10) (LImm 1)],
                  L.map advance items,
                  [LCmp 20 LI64 LEq (LReg 17) (LImm 0)]
                ]
            )
            (LBranch (LReg 20) (LowEdge 2 [LReg 16]) (LowEdge 1 step)),
          LowBlock 2 [(21, LGc)] [] (ret 21)
        ]

-- Construct a lazy state action. Its token is ignored and its result is
-- allowed to stay lazy. As in st_closure, a NULL capture is rejected at
-- construction time, before the callback or any allocation.
stateAction :: Primitive -> [LowFunction]
stateAction p = case NP.stateAction p of
  Nothing -> []
  Just (name, executor) ->
    let width = P.primitiveArity p
        ids = L.range 0 (width - 1)
        captures = L.map (\i -> (LGc, LReg i)) ids
        code = name ++ ".code"
        check i = block i [LCmp (width + i) LGc LNe (LReg i) (LImm 0)] (branch (width + i) (i + 1) (width + 1))
        valid = LTail (LSymbol (captureName False width)) ((LPtr, LSymbol code) : captures)
        invalid = LTail (LSymbol (NP.genericEntry width)) ((LI64, LImm (P.primitiveCode p)) : captures)
        make = function name (L.replicate width LGc) [LGc] (L.append (L.map check ids) [block width [] valid, block (width + 1) [] invalid])
        read i = LLoad (i + 2) LGc (LReg 0) (8 + i * 8)
        run = case executor of
          Nothing -> ret 2
          Just entry -> LTail (LSymbol entry) (L.map (\i -> (LGc, LReg (i + 2))) ids)
        enter = function code [LPtr, LGc] [LGc] [block 0 (L.map read ids) run]
     in [make, enter]

-- Out-of-line entries use precisely the same guard and fast operation
-- as an inlined site. A miss tail-calls the original runtime entry.
integerName :: Primitive -> String
integerName p = "mlf.integer." ++ showInt (P.primitiveCode p)

integerOperations :: [(Primitive, Scalar.ScalarOp)]
integerOperations =
  let guarded p = case p of
        PQuotInt -> Just (Scalar.Arithmetic LSDiv)
        PRemInt -> Just (Scalar.Arithmetic LSRem)
        PShiftLInt -> Just (Scalar.Arithmetic LShl)
        PShiftRInt -> Just (Scalar.Arithmetic LAShr)
        PUnsignedShiftRInt -> Just (Scalar.Arithmetic LLShr)
        _ -> Scalar.integerOp p
      add p ops = case guarded p of
        Nothing -> ops
        Just op -> (p, op) : ops
   in L.foldr add [] P.allPrimitives

sharedInteger :: (Primitive, Scalar.ScalarOp) -> LowFunction
sharedInteger (p, op) =
  let fallback = case requireCall (NP.primitiveCall 12 p [LReg 0, LReg 1]) of
        LCall _ target args -> LTail target args
        _ -> panic "expected native integer entry"
      check = case integerGuard op of
        Nothing -> []
        Just (cmp, limit) -> [block 4 [LCmp 15 LI64 cmp (LReg 3) (LImm limit)] (branch 15 1 2)]
      entry =
        block
          0
          [ LUnary 2 LI64 (LBitcast LGc) (LReg 0),
            LUnary 3 LI64 (LBitcast LGc) (LReg 1),
            LBin 4 LI64 LAnd (LReg 2) (LReg 3),
            LBin 5 LI64 LAnd (LReg 4) (LImm 1),
            LCmp 6 LI64 LNe (LReg 5) (LImm 0)
          ]
          (branch 6 (if L.null check then 1 else 4) 2)
      fast = fastInteger 1 2 op (LReg 2) (LReg 3) (LowEdge 3 [LReg 11]) (LowEdge 2 [])
   in function (integerName p) [LGc, LGc] [LGc] (entry : L.append check [fast, LowBlock 3 [(16, LGc)] [] (ret 16), block 2 [] fallback])

-- Predicates are on tagged values. Unsigned comparison also rejects
-- negative counts. A large count uses the specified C result, never a
-- machine-masked shift. A constant invalid operand keeps its original call.
integerGuard :: Scalar.ScalarOp -> Maybe (LowCmp, Int)
integerGuard op = case op of
  Scalar.Arithmetic LSDiv -> Just (LNe, 1)
  Scalar.Arithmetic LSRem -> Just (LNe, 1)
  Scalar.Arithmetic LShl -> Just (LULt, 129)
  Scalar.Arithmetic LAShr -> Just (LULt, 129)
  Scalar.Arithmetic LLShr -> Just (LULt, 129)
  _ -> Nothing

-- The checked operation tests representability of the *tagged* result.
-- For addition and subtraction y - 1 is even and always representable.
-- For multiplication multiply the decoded left by twice the decoded
-- right, then set bit zero. On overflow use the original C operation to
-- preserve 64-bit wrapping and boxing of full-width integers.
fastInteger :: Int -> Int -> Scalar.ScalarOp -> LowValue -> LowValue -> LowEdge -> LowEdge -> LowBlock
fastInteger label base op left right success failure =
  let r i = LReg (base + i)
      done ops = block label ops (LJump success)
      cast v = LUnary (base + 9) LGc (LBitcast LI64) v
      bitwise operation = done [LBin (base + 5) LI64 operation left right, cast (r 5)]
      doubled = case right of
        LImm n -> ([], LImm (n - 1))
        _ -> ([LBin (base + 5) LI64 LSub right (LImm 1)], r 5)
      arithmetic operation x prefix suffix =
        let check = LOverflow (base + 7) (base + 8) operation x (L.snd doubled)
         in block label (L.concat [L.fst doubled, prefix, check : suffix]) (LBranch (r 8) failure success)
      decode reg v = case v of
        LImm n -> ([], LImm (shiftRInt n 1))
        _ -> ([LBin (base + reg) LI64 LAShr v (LImm 1)], r reg)
      a = decode 5 left
      b = decode 6 right
      tagged = [LBin (base + 11) LI64 LOr (r 7) (LImm 1), cast (r 11)]
      -- The only non-compact quotient is (-2^62) / (-1). Left shifts
      -- and logical right shifts may also require a full-width box.
      checkedRaw operation =
        let calc = LBin (base + 12) LI64 operation (L.snd a) (L.snd b)
            check = LOverflow (base + 7) (base + 8) LAdd (r 12) (r 12)
         in block label (L.concat [L.fst a, L.fst b, calc : check : tagged]) (LBranch (r 8) failure success)
   in case op of
        Scalar.Relation cmp ->
          done
            [ LCmp (base + 5) LI64 cmp left right,
              LSelect (base + 9) LGc (r 5) (LImm 6) (LImm 2)
            ]
        Scalar.Arithmetic LAnd -> bitwise LAnd
        Scalar.Arithmetic LOr -> bitwise LOr
        Scalar.Arithmetic LXor ->
          done
            [ LBin (base + 5) LI64 LXor left right,
              LBin (base + 6) LI64 LOr (r 5) (LImm 1),
              cast (r 6)
            ]
        Scalar.Arithmetic LAdd -> arithmetic LAdd left [] [cast (r 7)]
        Scalar.Arithmetic LSub -> arithmetic LSub left [] [cast (r 7)]
        Scalar.Arithmetic LMul ->
          arithmetic
            LMul
            (r 6)
            [LBin (base + 6) LI64 LAShr left (LImm 1)]
            tagged
        Scalar.Arithmetic LSDiv -> checkedRaw LSDiv
        Scalar.Arithmetic LShl -> checkedRaw LShl
        Scalar.Arithmetic LLShr -> checkedRaw LLShr
        Scalar.Arithmetic LAShr -> done (L.append (L.fst b) (LBin (base + 7) LI64 LAShr left (L.snd b) : tagged))
        -- Both inputs are doubled. The divisor is even and nonzero, so
        -- there is no MIN / -1 overflow and the remainder stays doubled.
        Scalar.Arithmetic LSRem -> done (L.append (L.fst doubled) (LBin (base + 6) LI64 LSub left (LImm 1) : LBin (base + 7) LI64 LSRem (r 6) (L.snd doubled) : tagged))
        _ -> panic "unexpected native integer operation"

-- A ready, displaced heap value still needs a tag check before reading
-- its string fields. The index pointer is initially NULL for unvalidated
-- input. Only the sentinel address denotes one byte per scalar.
cachedText :: Bool -> [LowBlock]
cachedText utf8 =
  let cached =
        if utf8
          then LCmp 8 LPtr LNe (LReg 7) (LImm 0)
          else LCmp 8 LPtr LEq (LReg 7) (LSymbol "mlf_ascii_string_indices")
   in [ block
          0
          [ LUnary 2 LI64 (LBitcast LGc) (LReg 0),
            LBin 3 LI64 LAnd (LReg 2) (LImm 15),
            LCmp 4 LI64 LEq (LReg 3) (LImm 8)
          ]
          (branch 4 1 8),
        block 1 [LLoad 5 LI8 (LReg 0) (-8), LCmp 6 LI8 LEq (LReg 5) (LImm 8)] (branch 6 2 8),
        block 2 [LLoad 7 LPtr (LReg 0) 16, cached] (branch 8 3 8)
      ]

tagInt :: Int -> LowValue -> [LowInst]
tagInt base input =
  [ LBin base LI64 LShl input (LImm 1),
    LBin (base + 1) LI64 LOr (LReg base) (LImm 1),
    LUnary (base + 2) LGc (LBitcast LI64) (LReg (base + 1))
  ]

textLength :: Bool -> LowFunction
textLength utf8 =
  let name = if utf8 then "mlf.length.utf8" else "mlf.length.string"
      fallback = if utf8 then "mlf_string_utf8_length" else "mlf_string_length"
   in function
        name
        [LGc]
        [LGc]
        ( L.append
            (cachedText utf8)
            [ block 3 [LLoad 9 LI64 (LReg 0) 0, LCmp 10 LI64 LULt (LReg 9) (LImm 4611686018427387904)] (branch 10 4 8),
              block 4 (tagInt 11 (LReg 9)) (ret 13),
              block 8 [] (LTail (LSymbol fallback) [(LGc, LReg 0)])
            ]
        )

textCodeAt :: LowFunction
textCodeAt =
  function
    "mlf.code.string"
    [LGc, LGc]
    [LGc]
    ( L.append
        (cachedText False)
        [ block
            3
            [ LUnary 9 LI64 (LBitcast LGc) (LReg 1),
              LBin 10 LI64 LAnd (LReg 9) (LImm 1),
              LCmp 11 LI64 LNe (LReg 10) (LImm 0)
            ]
            (branch 11 4 8),
          -- A negative index also fails this unsigned bounds check.
          block
            4
            [ LBin 12 LI64 LAShr (LReg 9) (LImm 1),
              LLoad 13 LI64 (LReg 0) 0,
              LCmp 14 LI64 LULt (LReg 12) (LReg 13)
            ]
            (branch 14 5 8),
          block
            5
            ( L.append
                [ LLoad 15 LPtr (LReg 0) 8,
                  LBin 16 LPtr LAdd (LReg 15) (LReg 12),
                  LLoad 17 LI8 (LReg 16) 0,
                  LUnary 18 LI64 (LZExt LI8) (LReg 17)
                ]
                (tagInt 19 (LReg 18))
            )
            (ret 21),
          block 8 [] (LTail (LSymbol "mlf_string_code_at") [(LGc, LReg 0), (LGc, LReg 1)])
        ]
    )

-- Compare UTF-8 bytes. A pointer equality shortcut is valid only after
-- establishing both operands are strings. Deferred arguments take the
-- checked C path, preserving left-to-right forcing and exceptions.
compareText :: String -> Bool -> LowFunction
compareText name equality =
  let code = if equality then 12 else 50
      byLength = if equality then 9 else 8
      different = if equality then 10 else 6
      lengths =
        [ LLoad 12 LI64 (LReg 0) 0,
          LLoad 13 LI64 (LReg 1) 0
        ]
      compareLengths =
        if equality
          then block 3 (L.append lengths [LCmp 14 LI64 LEq (LReg 12) (LReg 13), LCopy 15 LI64 (LReg 12)]) (branch 14 4 10)
          else block 3 (L.append lengths [LCmp 14 LI64 LULt (LReg 12) (LReg 13), LSelect 15 LI64 (LReg 14) (LReg 12) (LReg 13)]) (LJump (LowEdge 4 []))
      first =
        [ LLoad 17 LPtr (LReg 0) 8,
          LLoad 18 LPtr (LReg 1) 8,
          LLoad 19 LI8 (LReg 17) 0,
          LLoad 20 LI8 (LReg 18) 0,
          LCmp 21 LI8 LEq (LReg 19) (LReg 20)
        ]
      rest =
        [ LBin 25 LI64 LSub (LReg 15) (LImm 1),
          LBin 26 LPtr LAdd (LReg 17) (LImm 1),
          LBin 27 LPtr LAdd (LReg 18) (LImm 1),
          runtimeCall 28 "memcmp" [LReg 26, LReg 27, LReg 25],
          LCmp 29 LI32 LEq (LReg 28) (LImm 0)
        ]
      order =
        if equality
          then [block 10 [] (LRet [LImm 2])]
          else
            [ block
                6
                [ LCmp 22 LI8 LUGt (LReg 19) (LReg 20),
                  LSelect 23 LGc (LReg 22) (LImm 3) (LImm (0 - 1))
                ]
                (ret 23),
              block
                10
                [ LCmp 30 LI32 LSGt (LReg 28) (LImm 0),
                  LSelect 31 LGc (LReg 30) (LImm 3) (LImm (0 - 1))
                ]
                (ret 31),
              block
                8
                [ LCmp 32 LI64 LEq (LReg 12) (LReg 13),
                  LSelect 33 LGc (LReg 14) (LImm (0 - 1)) (LImm 3),
                  LSelect 34 LGc (LReg 32) (LImm 1) (LReg 33)
                ]
                (ret 34)
            ]
   in function
        name
        [LGc, LGc]
        [LGc]
        ( L.append
            [ block
                0
                [ LUnary 2 LI64 (LBitcast LGc) (LReg 0),
                  LUnary 3 LI64 (LBitcast LGc) (LReg 1),
                  LBin 4 LI64 LAnd (LReg 2) (LImm 15),
                  LBin 5 LI64 LAnd (LReg 3) (LImm 15),
                  LCmp 6 LI64 LEq (LReg 4) (LImm 8),
                  LCmp 7 LI64 LEq (LReg 5) (LImm 8),
                  LBin 8 LI1 LAnd (LReg 6) (LReg 7)
                ]
                (branch 8 1 12),
              block
                1
                [ LLoad 9 LI8 (LReg 0) (-8),
                  LLoad 10 LI8 (LReg 1) (-8),
                  LCmp 35 LI8 LEq (LReg 9) (LImm 8),
                  LCmp 36 LI8 LEq (LReg 10) (LImm 8),
                  LBin 37 LI1 LAnd (LReg 35) (LReg 36)
                ]
                (branch 37 2 12),
              block 2 [LCmp 11 LGc LEq (LReg 0) (LReg 1)] (branch 11 9 3),
              compareLengths,
              block 4 [LCmp 16 LI64 LEq (LReg 15) (LImm 0)] (branch 16 byLength 5),
              block 5 first (branch 21 7 different),
              block 7 [LCmp 24 LI64 LEq (LReg 15) (LImm 1)] (branch 24 byLength 11),
              block 11 rest (branch 29 byLength 10),
              block 9 [] (LRet [LImm (if equality then 6 else 1)]),
              block 12 [] (LTail (LSymbol "mlf_prim2") [(LI64, LImm code), (LGc, LReg 0), (LGc, LReg 1)])
            ]
            order
        )

captureName :: Bool -> Int -> String
captureName thunk width =
  (if thunk then "mlf.allocate.thunk.fill." else "mlf.closure.capture.") ++ showInt width

-- The closure handle points to the code word. A thunk handle points
-- to the header, one word earlier. Indices of captures start at one.
captureOffset :: Bool -> Int -> Int
captureOffset thunk i = (if thunk then 8 else 0) + i * 8

-- This shared entry is used by out-of-line sites and curry steps. Fast
-- and slow allocation join before the common field writes. No safepoint
-- can see an uninitialized capture. The slow call also handles NULL code.
capture :: Bool -> Int -> LowFunction
capture thunk width =
  let entry = if thunk then "mlf_thunk_new" else "mlf_closure_new"
      tag = if thunk then 3 else 5
      obj = width + 1
      base = obj + 1
      r i = LReg (base + i)
      save i = LStore LGc (LReg i) (LReg obj) (captureOffset thunk i)
      bytes = andInt (16 + 8 * width + 15) (0 - 16)
      pad = if andInt width 1 == 1 then [LStore LI64 (LImm 0) (r 1) (bytes - 8)] else []
      header = [LStore LI64 (LImm (tag + 65536 * width)) (r 1) 0, LStore LPtr (LReg 0) (r 1) 8]
      handle =
        if thunk
          then [LUnary (base + 19) LGc (LBitcast LPtr) (r 1)]
          else [LBin (base + 18) LPtr LAdd (r 1) (LImm 8), LUnary (base + 19) LGc (LBitcast LPtr) (r 18)]
      fill value = LJump (LowEdge 4 [value])
   in function
        (captureName thunk width)
        (LPtr : L.replicate width LGc)
        [LGc]
        [ block 0 [LCmp (base + 21) LPtr LNe (LReg 0) (LImm 0)] (branch (base + 21) 1 3),
          block 1 (bumpCheck base bytes) (branch (base + 5) 2 3),
          block 2 (L.concat [bumpPublish base bytes, header, pad, handle]) (fill (r 19)),
          block 3 [runtimeCall (base + 20) entry [LReg 0, LImm width]] (fill (r 20)),
          LowBlock 4 [(obj, LGc)] (L.map save (L.range 1 width)) (ret obj)
        ]

-- The closure chain uses a standalone environment. Its last field holds a
-- descriptor until the final application. A negative width denotes one
-- directly captured parent value instead of an environment pointer.
closureNext :: LowFunction
closureNext =
  function
    "mlf.closure.chain.next"
    [LPtr, LGc]
    [LGc]
    [ block
        0
        [ LLoad 2 LI32 (LReg 0) 0,
          LUnary 3 LI64 (LZExt LI32) (LReg 2),
          LBin 4 LI64 LSub (LReg 3) (LImm 1),
          LBin 5 LI64 LShl (LReg 3) (LImm 3),
          LBin 6 LPtr LAdd (LReg 0) (LReg 5),
          LLoad 7 LPtr (LReg 6) 0
        ]
        (LTail (LSymbol "mlf.closure.chain") [(LPtr, LReg 0), (LGc, LReg 1), (LI64, LReg 4), (LPtr, LReg 7)])
    ]

-- Closed wide functions build an immutable chain of compact closures.
-- A node holds its predecessor (or an immediate at the head), one lazy
-- argument, the static descriptor and a tagged byte offset (8*n+1).
-- Its pseudo-environment is the WHNF handle, so all links are ordinary
-- traced values. Never put an untagged standalone environment in a link.
-- Only the last partial application needs the contiguous environment.
closureLink :: LowFunction
closureLink =
  function
    "mlf.closure.chain.link"
    [LPtr, LGc]
    [LGc]
    [ block
        0
        [ LLoad 2 LPtr (LReg 0) 24,
          LLoad 3 LI64 (LReg 0) 32,
          LLoad 4 LI64 (LReg 2) 8,
          LBin 5 LI64 LAdd (LReg 3) (LImm 8),
          LBin 6 LI64 LLShr (LReg 5) (LImm 3),
          LCmp 7 LI64 LEq (LReg 6) (LReg 4)
        ]
        (branch 7 2 1),
      block
        1
        [ LUnary 8 LGc (LBitcast LPtr) (LReg 0),
          LUnary 9 LGc (LBitcast LPtr) (LReg 2),
          LUnary 10 LGc (LBitcast LI64) (LReg 5)
        ]
        (LTail (LSymbol (captureName False 4)) [(LPtr, LSymbol "mlf.closure.chain.link"), (LGc, LReg 8), (LGc, LReg 1), (LGc, LReg 9), (LGc, LReg 10)]),
      block
        2
        [ runtimeCall 11 "mlf_env_new" [LReg 4],
          LBin 12 LI64 LSub (LReg 5) (LImm 1),
          LBin 13 LPtr LAdd (LReg 11) (LReg 12),
          LStore LGc (LReg 1) (LReg 13) 0
        ]
        (LJump (LowEdge 3 [LReg 0, LReg 12])),
      LowBlock
        3
        [(14, LPtr), (15, LI64)]
        [ LLoad 16 LPtr (LReg 14) 8,
          LLoad 17 LGc (LReg 14) 16,
          LBin 18 LI64 LSub (LReg 15) (LImm 8),
          LBin 19 LPtr LAdd (LReg 11) (LReg 18),
          LStore LGc (LReg 17) (LReg 19) 0,
          LCmp 20 LI64 LEq (LReg 18) (LImm 8)
        ]
        (LBranch (LReg 20) (LowEdge 4 []) (LowEdge 3 [LReg 16, LReg 18])),
      block 4 [LLoad 21 LPtr (LReg 2) 0] (LTail (LSymbol "mlf.closure.inline") [(LPtr, LReg 21), (LPtr, LReg 11)])
    ]

closureChain :: LowFunction
closureChain =
  function
    "mlf.closure.chain"
    [LPtr, LGc, LI64, LPtr]
    [LGc]
    [ block
        0
        [ LCmp 19 LI64 LEq (LReg 2) (LImm 0),
          LLoad 6 LI64 (LReg 3) 8,
          LCmp 20 LI64 LUGt (LReg 6) (LImm 1),
          LBin 21 LI1 LAnd (LReg 19) (LReg 20)
        ]
        (branch 21 7 8),
      block
        7
        [LUnary 22 LGc (LBitcast LPtr) (LReg 3)]
        (LTail (LSymbol (captureName False 4)) [(LPtr, LSymbol "mlf.closure.chain.link"), (LGc, LImm 1), (LGc, LReg 1), (LGc, LReg 22), (LGc, LImm 9)]),
      block
        8
        [ LCmp 4 LI64 LSLt (LReg 2) (LImm 0),
          LSelect 5 LI64 (LReg 4) (LImm 1) (LReg 2),
          LBin 7 LI64 LAdd (LReg 5) (LImm 1),
          LCmp 8 LI64 LEq (LReg 7) (LReg 6),
          LBin 9 LI64 LAdd (LReg 7) (LImm 1),
          LSelect 10 LI64 (LReg 8) (LReg 7) (LReg 9),
          runtimeCall 11 "mlf_env_new" [LReg 10],
          LBin 12 LPtr LAdd (LReg 11) (LImm 8),
          LBin 13 LI64 LShl (LReg 5) (LImm 3)
        ]
        (branch 4 1 2),
      block 1 [LStore LPtr (LReg 0) (LReg 12) 0] (LJump (LowEdge 4 [])),
      block 2 [LCmp 14 LI64 LEq (LReg 5) (LImm 0)] (branch 14 4 3),
      block
        3
        [ LBin 15 LPtr LAdd (LReg 0) (LImm 8),
          runtimeCall 16 "memcpy" [LReg 12, LReg 15, LReg 13]
        ]
        (LJump (LowEdge 4 [])),
      block
        4
        [ LBin 17 LPtr LAdd (LReg 12) (LReg 13),
          LStore LGc (LReg 1) (LReg 17) 0
        ]
        (branch 8 5 6),
      block 5 [LLoad 18 LPtr (LReg 3) 0] (LTail (LSymbol "mlf.closure.inline") [(LPtr, LReg 18), (LPtr, LReg 11)]),
      block 6 [LStore LPtr (LReg 3) (LReg 17) 8] (LTail (LSymbol "mlf.closure.inline") [(LPtr, LSymbol "mlf.closure.chain.next"), (LPtr, LReg 11)])
    ]

-- Shared curry descriptors hold target, terminal and final slot count.
-- Slot zero of a compact closure is the descriptor. The callback sees a
-- pseudo-environment at the displaced WHNF address, one word before slot 0.
compactName :: Int -> String
compactName size = "mlf.curry.compact.step." ++ showInt size

curryStart :: String -> Maybe String -> LowFunction
curryStart name next =
  let code = case next of
        Nothing -> LReg 3
        Just sym -> LSymbol sym
      loads = case next of
        Nothing -> [LLoad 3 LPtr (LReg 0) 8]
        Just _ -> []
   in function
        name
        [LPtr, LGc]
        [LGc]
        [ block
            0
            (LUnary 2 LGc (LBitcast LPtr) (LReg 0) : loads)
            (LTail (LSymbol (captureName False 2)) [(LPtr, code), (LGc, LReg 2), (LGc, LReg 1)])
        ]

curryCompact :: Int -> LowFunction
curryCompact size =
  let next = size + 1
      indices = L.range 1 (size - 1)
      load i = LLoad (7 + i) LGc (LReg 0) (8 * (i + 1))
      args = L.snoc (L.map (\i -> (LGc, LReg (7 + i))) indices) (LGc, LReg 1)
      choose =
        if next == 7
          then []
          else
            [ LLoad 5 LI64 (LReg 2) 16,
              LCmp 6 LI64 LEq (LReg 5) (LImm next),
              LSelect 7 LPtr (LReg 6) (LReg 4) (LSymbol (compactName next))
            ]
      code = if next == 7 then LReg 4 else LReg 7
   in function
        (compactName size)
        [LPtr, LGc]
        [LGc]
        [ block
            0
            ( L.concat
                [ [ LLoad 2 LPtr (LReg 0) 8,
                    LUnary 3 LGc (LBitcast LPtr) (LReg 2),
                    LLoad 4 LPtr (LReg 2) 8
                  ],
                  L.map load indices,
                  choose
                ]
            )
            (LTail (LSymbol (captureName False next)) ((LPtr, code) : (LGc, LReg 3) : args))
        ]

-- Grow an inline curry environment by one slot. The old count is a u16,
-- so computing the aligned size before validating the new count is safe.
-- Restrict the inline allocation to the smallest nursery limit (512 B).
-- The final word is either padding or the new argument. After reserving
-- space, only the non-allocating memcpy intervenes before publication.
curryEnv :: LowFunction
curryEnv =
  let bytes = LReg 12
      start = LReg 16
      end = LReg 21
      allocate =
        L.concat
          [ bumpPosition 15,
            bumpAdvanceValue 15 bytes 1,
            [ LBin 33 LI64 LShl (LReg 6) (LImm 16),
              LBin 34 LI64 LOr (LReg 33) (LImm 5),
              LStore LI64 (LReg 34) start 0,
              LStore LPtr (LReg 9) start 8,
              LStore LI64 (LImm 0) end (-8),
              LBin 35 LPtr LAdd start (LImm 8),
              LUnary 36 LGc (LBitcast LPtr) (LReg 35)
            ]
          ]
   in function
        "mlf.curry.env.step"
        [LPtr, LGc]
        [LGc]
        [ block
            0
            [ LLoad 2 LI16 (LReg 0) (-6),
              LUnary 3 LI64 (LZExt LI16) (LReg 2),
              LLoad 4 LPtr (LReg 0) 8,
              LLoad 5 LI64 (LReg 4) 16,
              LBin 6 LI64 LAdd (LReg 3) (LImm 1),
              LCmp 7 LI64 LEq (LReg 6) (LReg 5),
              LLoad 8 LPtr (LReg 4) 8,
              LSelect 9 LPtr (LReg 7) (LReg 8) (LSymbol "mlf.curry.env.step"),
              LBin 10 LI64 LShl (LReg 3) (LImm 3),
              LBin 11 LI64 LAdd (LReg 10) (LImm (16 + 8 + 15)),
              LBin 12 LI64 LAnd (LReg 11) (LImm (0 - 16)),
              LCmp 13 LI64 LULe bytes (LImm 512)
            ]
            (branch 13 1 4),
          block 1 [LCmp 14 LPtr LNe (LReg 9) (LImm 0)] (branch 14 2 4),
          block 2 (bumpCheckValue 15 bytes) (branch 20 3 4),
          block 3 allocate (LJump (LowEdge 5 [LReg 36])),
          block 4 [helperCall 37 "mlf.allocate.closure" [LReg 9, LReg 6]] (LJump (LowEdge 5 [LReg 37])),
          LowBlock
            5
            [(38, LGc)]
            [ LBin 39 LPtr LAdd (LReg 38) (LImm 8),
              LBin 40 LPtr LAdd (LReg 0) (LImm 8),
              runtimeCall 41 "memcpy" [LReg 39, LReg 40, LReg 10],
              LBin 42 LPtr LAdd (LReg 39) (LReg 10),
              LStore LGc (LReg 1) (LReg 42) 0
            ]
            (ret 38)
        ]
