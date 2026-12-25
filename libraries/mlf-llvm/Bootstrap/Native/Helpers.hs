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
        applySingle,
        applyPair,
        applyPairMulti,
        applyPairClosure,
        writeBarrier,
        checkEnvironment,
        constructorTag,
        constructorField,
        bump32,
        allocateConstructor,
        constructFixed 1,
        constructFixed 2,
        constructFixed 3,
        constructFixed 4,
        constructFixed 5,
        constructFixed 6,
        constructFixed 7,
        forward "mlf.construct.wide" "mlf_constructor_new",
        constructRows False False,
        constructRows True False,
        constructRows False True,
        constructRows True True,
        forward "mlf.allocate.thunk" "mlf_thunk_new",
        forward "mlf.allocate.closure" "mlf_closure_new",
        standardCell "mlf.thunk.inline" "mlf_thunk" 3 False True,
        standardCell "mlf.closure.inline" "mlf_closure" 5 True True,
        closureMultiInline,
        standardCell "mlf.application.inline" "mlf_application" 4 False False,
        textLength False,
        textLength True,
        textCodeAt,
        compareText "mlf.eq.string" True,
        compareText "mlf.compare.string" False,
        unboxInt64,
        boxInt64
      ],
      L.map sharedInteger integerOperations,
      L.map sharedUnary unaryOperations,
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

-- Native fast paths for dynamic arity-1 and arity-2 application (ABI v10).
-- Inspects tag only after proving (fn & 15) == 8; CLOSURE (5) uses aux to
-- select inline pseudo-env vs +8, while CLOSURE_MULTI (41) always uses +8.
-- PRIMITIVE (10) verifies the full empty-env header 0xC54E560100000000 before
-- tail-dispatching hot binary primitives. Every other case tail-calls C.
applySingle :: LowFunction
applySingle =
  function
    "mlf.apply.1"
    [LGc, LGc]
    [LGc]
    [ block
        0
        [ LUnary 2 LI64 (LBitcast LGc) (LReg 0),
          LBin 3 LI64 LAnd (LReg 2) (LImm 15),
          LCmp 4 LI64 LEq (LReg 3) (LImm 8)
        ]
        (branch 4 1 6),
      block
        1
        [ LLoad 5 LI8 (LReg 0) (-8),
          LCmp 6 LI8 LEq (LReg 5) (LImm 5)
        ]
        (branch 6 2 3),
      block
        2
        [ LLoad 7 LPtr (LReg 0) 0,
          LLoad 8 LI16 (LReg 0) (-6),
          LCmp 9 LI16 LNe (LReg 8) (LImm 0),
          LLoad 10 LPtr (LReg 0) 8,
          LUnary 11 LPtr (LBitcast LGc) (LReg 0),
          LSelect 12 LPtr (LReg 9) (LReg 11) (LReg 10)
        ]
        (LJump (LowEdge 4 [LReg 7, LReg 12])),
      block 3 [LCmp 13 LI8 LEq (LReg 5) (LImm 41)] (branch 13 8 6),
      block
        8
        [ LLoad 14 LPtr (LReg 0) 0,
          LLoad 15 LPtr (LReg 0) 8
        ]
        (LJump (LowEdge 4 [LReg 14, LReg 15])),
      LowBlock
        4
        [(16, LPtr), (17, LPtr)]
        (LCall [(18, LGc)] (LReg 16) [(LPtr, LReg 17), (LGc, LReg 1)] : readyTest 19 (LReg 18))
        (branch 21 5 7),
      block 5 [] (ret 18),
      block 6 [] (LTail (LSymbol "mlf_apply1") [(LGc, LReg 0), (LGc, LReg 1)]),
      block 7 [] (LTail (LSymbol "mlf.force.deferred") [(LGc, LReg 18)])
    ]

-- Frameless leaf dispatcher for arity-2 application (ABI v10).
-- Proves (fn & 15) == 8 before inspecting tag. CLOSURE_MULTI (41) and
-- CLOSURE (5) tail-transfer to private call-bearing helpers so PRIMITIVE (10)
-- fast paths (compare.string / integer.10 / eq.string) and mlf_apply2 stay
-- completely frameless. Verifies the full 64-bit empty-env header word
-- (0xC54E560100000000 = shiftLInt 3310245377 32) at mlf_static_empty_env.
applyPair :: LowFunction
applyPair =
  function
    "mlf.apply.2"
    [LGc, LGc, LGc]
    [LGc]
    [ block
        0
        [ LUnary 3 LI64 (LBitcast LGc) (LReg 0),
          LBin 4 LI64 LAnd (LReg 3) (LImm 15),
          LCmp 5 LI64 LEq (LReg 4) (LImm 8)
        ]
        (branch 5 1 12),
      block
        1
        [ LLoad 6 LI8 (LReg 0) (-8),
          LCmp 7 LI8 LEq (LReg 6) (LImm 41)
        ]
        (branch 7 2 3),
      block 2 [] (LTail (LSymbol "mlf.apply.2.multi") [(LGc, LReg 0), (LGc, LReg 1), (LGc, LReg 2)]),
      block 3 [LCmp 8 LI8 LEq (LReg 6) (LImm 5)] (branch 8 4 5),
      block 4 [] (LTail (LSymbol "mlf.apply.2.closure") [(LGc, LReg 0), (LGc, LReg 1), (LGc, LReg 2)]),
      block 5 [LCmp 9 LI8 LEq (LReg 6) (LImm 10)] (branch 9 6 12),
      block
        6
        [ LLoad 10 LPtr (LReg 0) 8,
          LCmp 11 LPtr LEq (LReg 10) (LSymbol "mlf_static_empty_env")
        ]
        (branch 11 7 12),
      block
        7
        [ LLoad 12 LI64 (LReg 10) 0,
          LCmp 13 LI64 LEq (LReg 12) (LImm (shiftLInt 3310245377 32))
        ]
        (branch 13 8 12),
      block
        8
        [ LLoad 14 LI32 (LReg 0) 0,
          LCmp 15 LI32 LEq (LReg 14) (LImm 50)
        ]
        (branch 15 9 10),
      block 9 [] (LTail (LSymbol "mlf.compare.string") [(LGc, LReg 1), (LGc, LReg 2)]),
      block 10 [LCmp 16 LI32 LEq (LReg 14) (LImm 10)] (branch 16 11 13),
      block 11 [] (LTail (LSymbol "mlf.integer.10") [(LGc, LReg 1), (LGc, LReg 2)]),
      block 13 [LCmp 17 LI32 LEq (LReg 14) (LImm 12)] (branch 17 14 12),
      block 14 [] (LTail (LSymbol "mlf.eq.string") [(LGc, LReg 1), (LGc, LReg 2)]),
      block 12 [] (LTail (LSymbol "mlf_apply2") [(LGc, LReg 0), (LGc, LReg 1), (LGc, LReg 2)])
    ]

-- Private call-bearing continuation for mlf.apply.2 on verified CLOSURE_MULTI (41).
applyPairMulti :: LowFunction
applyPairMulti =
  function
    "mlf.apply.2.multi"
    [LGc, LGc, LGc]
    [LGc]
    [ block
        0
        [ LLoad 3 LPtr (LReg 0) 16,
          LLoad 4 LI64 (LReg 3) 0,
          LLoad 5 LPtr (LReg 0) 8,
          LCmp 6 LI64 LEq (LReg 4) (LImm 2)
        ]
        (branch 6 1 4),
      block
        1
        ( LLoad 7 LPtr (LReg 3) 8
            : LCall [(8, LGc)] (LReg 7) [(LPtr, LReg 5), (LGc, LReg 1), (LGc, LReg 2)]
            : readyTest 9 (LReg 8)
        )
        (branch 11 2 3),
      block 2 [] (ret 8),
      block 3 [] (LTail (LSymbol "mlf.force.deferred") [(LGc, LReg 8)]),
      block
        4
        [ LLoad 12 LPtr (LReg 0) 0,
          LCall [(13, LGc)] (LReg 12) [(LPtr, LReg 5), (LGc, LReg 1)]
        ]
        (LTail (LSymbol "mlf.apply.1") [(LGc, LReg 13), (LGc, LReg 2)])
    ]

-- Private call-bearing continuation for mlf.apply.2 on verified CLOSURE (5).
applyPairClosure :: LowFunction
applyPairClosure =
  function
    "mlf.apply.2.closure"
    [LGc, LGc, LGc]
    [LGc]
    [ block
        0
        [ LLoad 3 LPtr (LReg 0) 0,
          LLoad 4 LI16 (LReg 0) (-6),
          LCmp 5 LI16 LNe (LReg 4) (LImm 0),
          LLoad 6 LPtr (LReg 0) 8,
          LUnary 7 LPtr (LBitcast LGc) (LReg 0),
          LSelect 8 LPtr (LReg 5) (LReg 7) (LReg 6),
          LCall [(9, LGc)] (LReg 3) [(LPtr, LReg 8), (LGc, LReg 1)]
        ]
        (LTail (LSymbol "mlf.apply.1") [(LGc, LReg 9), (LGc, LReg 2)])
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

-- Hardened nursery reservation guard. Uses base..base+5 (bumpCheck) and
-- base+18..base+24 (guard), reserving base+6..base+17 for bumpPublish.
-- Callers must allocate their own SSA ids starting strictly at base+25.
-- Final condition register is base+24.
guardedBumpCheck :: Int -> Int -> [LowInst]
guardedBumpCheck base bytes =
  let r i = LReg (base + i)
   in L.append
        (bumpCheck base bytes)
        [ LCmp (base + 18) LI64 LULe (r 3) (r 2),
          LCmp (base + 19) LI64 LNe (r 3) (LImm 0),
          LBin (base + 20) LI64 LAnd (r 3) (LImm 15),
          LCmp (base + 21) LI64 LEq (r 20) (LImm 0),
          LBin (base + 22) LI1 LAnd (r 5) (r 18),
          LBin (base + 23) LI1 LAnd (r 22) (r 19),
          LBin (base + 24) LI1 LAnd (r 23) (r 21)
        ]

guardedBumpCond :: Int -> Int
guardedBumpCond base = base + 24

-- Dynamic 1..7-field packed constructors bump-allocate directly in the nursery
-- when identity < 2^47 and cursor is non-null, 16-byte aligned, cursor <= limit,
-- and has capacity. Even arities (2, 4, 6) zero their trailing alignment word
-- (+24/+40/+56, D13) so VERIFY 0xDE poison bytes never survive; odd arities
-- (1, 3, 5, 7) never touch past raw + 8*width. Arities 1..2 tail-call C on
-- fallback (zero LCall); arities 3..7 call mlf_constructor_new on the slow path
-- (which registers FRESH_OLD_CONSTRUCTOR_PACKED when falling back to OldGen) and
-- initialize all slots at Block 4 with zero intervening safepoints.
constructFixed :: Int -> LowFunction
constructFixed width =
  let name = "mlf.construct." ++ showInt width
      bytes = andInt (8 + 8 * width + 15) (0 - 16)
      headerBits = width * 256 + 12
      argTypes = LI64 : L.replicate width LGc
      pad r = if andInt width 1 == 0 then [LStore LI64 (LImm 0) (r 1) (bytes - 8)] else []
      headerAt base r =
        [ LBin (base + 26) LI64 LShl (LReg 0) (LImm 16),
          LBin (base + 27) LI64 LOr (r 26) (LImm headerBits),
          LStore LI64 (r 27) (r 1) 0
        ]
      whnfHandle base r =
        [ LBin (base + 28) LPtr LAdd (r 1) (LImm 8),
          LUnary (base + 29) LGc (LBitcast LPtr) (r 28)
        ]
   in if width <= 2
        then
          let binary = width == 2
              fallback = if binary then "mlf_constructor2" else "mlf_constructor1"
              base = width + 1
              r i = LReg (base + i)
              fallbackArgs =
                if binary
                  then [(LI64, LReg 0), (LGc, LReg 1), (LGc, LReg 2)]
                  else [(LI64, LReg 0), (LGc, LReg 1)]
              fieldStores =
                if binary
                  then [LStore LGc (LReg 1) (r 1) 8, LStore LGc (LReg 2) (r 1) 16]
                  else [LStore LGc (LReg 1) (r 1) 8]
              initFast =
                L.concat
                  [ bumpPublish base bytes,
                    headerAt base r,
                    fieldStores,
                    pad r,
                    whnfHandle base r
                  ]
           in function
                name
                argTypes
                [LGc]
                [ block 0 [LCmp (base + 25) LI64 LULt (LReg 0) (LImm 140737488355328)] (branch (base + 25) 1 3),
                  block 1 (guardedBumpCheck base bytes) (branch (guardedBumpCond base) 2 3),
                  block 2 initFast (ret (base + 29)),
                  block 3 [] (LTail (LSymbol fallback) fallbackArgs)
                ]
        else
          let obj = width + 1
              base = obj + 1
              r i = LReg (base + i)
              initFast =
                L.concat
                  [ bumpPublish base bytes,
                    headerAt base r,
                    pad r,
                    whnfHandle base r
                  ]
              saveField i = LStore LGc (LReg i) (LReg obj) (8 * (i - 1))
           in function
                name
                argTypes
                [LGc]
                [ block 0 [LCmp (base + 25) LI64 LULt (LReg 0) (LImm 140737488355328)] (branch (base + 25) 1 3),
                  block 1 (guardedBumpCheck base bytes) (branch (guardedBumpCond base) 2 3),
                  block 2 initFast (LJump (LowEdge 4 [r 29])),
                  block 3 [runtimeCall (base + 30) "mlf_constructor_new" [LReg 0, LImm width]] (LJump (LowEdge 4 [r 30])),
                  LowBlock 4 [(obj, LGc)] (L.map saveField (L.range 1 width)) (ret obj)
                ]

-- Zero-LCall native bump helpers for standard 32-byte THUNK (3), CLOSURE (5),
-- and APPLICATION (4) cells. Clears +24 (D13) so VERIFY 0xDE poison bytes never
-- survive; all validation/nursery-miss/disabled/audit paths tail-call C.
standardCell :: String -> String -> Int -> Bool -> Bool -> LowFunction
standardCell name fallback tag whnf checkCode =
  let t0 = if checkCode then LPtr else LGc
      t1 = if checkCode then LPtr else LGc
      base = 2
      r i = LReg (base + i)
      handleInsts =
        if whnf
          then
            [ LBin (base + 26) LPtr LAdd (r 1) (LImm 8),
              LUnary (base + 27) LGc (LBitcast LPtr) (r 26)
            ]
          else [LUnary (base + 27) LGc (LBitcast LPtr) (r 1)]
      initFast =
        L.concat
          [ bumpPublish base 32,
            [ LStore LI64 (LImm tag) (r 1) 0,
              LStore t0 (LReg 0) (r 1) 8,
              LStore t1 (LReg 1) (r 1) 16,
              LStore LI64 (LImm 0) (r 1) 24
            ],
            handleInsts
          ]
      tailFallback = LTail (LSymbol fallback) [(t0, LReg 0), (t1, LReg 1)]
   in if checkCode
        then
          function
            name
            [t0, t1]
            [LGc]
            [ block 0 [LCmp (base + 25) LPtr LNe (LReg 0) (LImm 0)] (branch (base + 25) 1 3),
              block 1 (guardedBumpCheck base 32) (branch (guardedBumpCond base) 2 3),
              block 2 initFast (ret (base + 27)),
              block 3 [] tailFallback
            ]
        else
          function
            name
            [t0, t1]
            [LGc]
            [ block 0 (guardedBumpCheck base 32) (branch (guardedBumpCond base) 1 2),
              block 1 initFast (ret (base + 27)),
              block 2 [] tailFallback
            ]

-- Zero-LCall native bump helper for 32-byte CLOSURE_MULTI (41). Validates
-- code != NULL and desc != NULL BEFORE dereferencing desc, then checks
-- desc->arity in [2..4] BEFORE loading desc->enter != NULL (matching C
-- mlf_closure_multi short-circuit semantics).
closureMultiInline :: LowFunction
closureMultiInline =
  let base = 3
      r i = LReg (base + i)
      checkPtrs =
        [ LCmp (base + 25) LPtr LNe (LReg 0) (LImm 0),
          LCmp (base + 26) LPtr LNe (LReg 2) (LImm 0),
          LBin (base + 27) LI1 LAnd (r 25) (r 26)
        ]
      checkArity =
        [ LLoad (base + 28) LI64 (LReg 2) 0,
          LBin (base + 29) LI64 LSub (r 28) (LImm 2),
          LCmp (base + 30) LI64 LULe (r 29) (LImm 2)
        ]
      checkEnter =
        [ LLoad (base + 31) LPtr (LReg 2) 8,
          LCmp (base + 32) LPtr LNe (r 31) (LImm 0)
        ]
      initFast =
        L.concat
          [ bumpPublish base 32,
            [ LStore LI64 (LImm 41) (r 1) 0,
              LStore LPtr (LReg 0) (r 1) 8,
              LStore LPtr (LReg 1) (r 1) 16,
              LStore LPtr (LReg 2) (r 1) 24,
              LBin (base + 33) LPtr LAdd (r 1) (LImm 8),
              LUnary (base + 34) LGc (LBitcast LPtr) (r 33)
            ]
          ]
   in function
        "mlf.closure.multi.inline"
        [LPtr, LPtr, LPtr]
        [LGc]
        [ block 0 checkPtrs (branch (base + 27) 1 5),
          block 1 checkArity (branch (base + 30) 2 5),
          block 2 checkEnter (branch (base + 32) 3 5),
          block 3 (guardedBumpCheck base 32) (branch (guardedBumpCond base) 4 5),
          block 4 initFast (ret (base + 34)),
          block 5 [] (LTail (LSymbol "mlf_closure_multi") [(LPtr, LReg 0), (LPtr, LReg 1), (LPtr, LReg 2)])
        ]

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

data UnaryOp = UnaryBitCount LowUnary | UnaryCharCode

unaryName :: Primitive -> String
unaryName p = "mlf.unary." ++ showInt (P.primitiveCode p)

unaryOperations :: [(Primitive, UnaryOp)]
unaryOperations =
  [ (PCharCode, UnaryCharCode),
    (PCharFromCode, UnaryCharCode),
    (PCountLeadingZerosInt, UnaryBitCount LClz),
    (PCountTrailingZerosInt, UnaryBitCount LCtz),
    (PPopCountInt, UnaryBitCount LPopCount)
  ]

-- Valid Char codepoints are odd tagged small integers with unsigned encoding
-- strictly below 0x220000 (= 2 * 0x10ffff + 2), matching mlf_runtime_core.c
-- bounded_integer(..., 0x10ffff) including surrogates.
charCodeLimit :: Int
charCodeLimit = 2228224

-- Shared unary helpers have independent [LGc] -> [LGc] signatures.
sharedUnary :: (Primitive, UnaryOp) -> LowFunction
sharedUnary (p, op) =
  let fallback = case requireCall (NP.primitiveCall 12 p [LReg 0]) of
        LCall _ target args -> LTail target args
        _ -> panic "expected native unary entry"
   in case op of
        UnaryCharCode ->
          function
            (unaryName p)
            [LGc]
            [LGc]
            [ block
                0
                [ LUnary 1 LI64 (LBitcast LGc) (LReg 0),
                  LBin 2 LI64 LAnd (LReg 1) (LImm 1),
                  LCmp 3 LI64 LNe (LReg 2) (LImm 0),
                  LCmp 4 LI64 LULt (LReg 1) (LImm charCodeLimit),
                  LBin 5 LI1 LAnd (LReg 3) (LReg 4)
                ]
                (branch 5 1 2),
              block 1 [] (LRet [LReg 0]),
              block 2 [] fallback
            ]
        UnaryBitCount un ->
          function
            (unaryName p)
            [LGc]
            [LGc]
            [ block
                0
                [ LUnary 1 LI64 (LBitcast LGc) (LReg 0),
                  LBin 2 LI64 LAnd (LReg 1) (LImm 1),
                  LCmp 3 LI64 LNe (LReg 2) (LImm 0)
                ]
                (branch 3 1 2),
              block 1 [LBin 4 LI64 LAShr (LReg 1) (LImm 1)] (LJump (LowEdge 5 [LReg 4])),
              -- Check (bits & 15) == 8 before loading header tag == 6 (INTEGER),
              -- then load fixed_integer at +0; never pre-read NULL/imm/deferred.
              block
                2
                [ LBin 5 LI64 LAnd (LReg 1) (LImm 15),
                  LCmp 6 LI64 LEq (LReg 5) (LImm 8)
                ]
                (branch 6 3 6),
              block
                3
                [ LLoad 7 LI8 (LReg 0) (-8),
                  LCmp 8 LI8 LEq (LReg 7) (LImm 6)
                ]
                (branch 8 4 6),
              block 4 [LLoad 9 LI64 (LReg 0) 0] (LJump (LowEdge 5 [LReg 9])),
              LowBlock 5 [(10, LI64)] (LUnary 11 LI64 un (LReg 10) : tagInt 12 (LReg 11)) (ret 14),
              block 6 [] fallback
            ]

-- Exactly nine binary primitives support raw 64-bit boxed-INTEGER decoding.
-- Division, remainder, and add/sub/mul stay on their existing paths.
supportsBoxedBinary :: Primitive -> Bool
supportsBoxedBinary p = case p of
  PEqInt -> True
  PLtInt -> True
  PUnsignedLtInt -> True
  PAndInt -> True
  POrInt -> True
  PXorInt -> True
  PShiftLInt -> True
  PShiftRInt -> True
  PUnsignedShiftRInt -> True
  _ -> False

data BoxedEmit = BoxedEmit !Int !Int ![LowBlock]

-- Emit raw 64-bit computation on decoded (xRaw, yRaw) for any of the nine
-- boxed-supported operations. Bitwise and shift results always test signed
-- 63-bit representability via LOverflow LAdd raw raw (never tagged-op reuse).
rawBoxedResult :: Int -> Scalar.ScalarOp -> LowValue -> LowValue -> Either Int (LowEdge, LowEdge) -> Int -> (Int, [LowInst], LowTerm)
rawBoxedResult base op xRaw yRaw outcome failLbl =
  let r i = LReg (base + i)
   in case op of
        Scalar.Relation cmp -> case outcome of
          Left joinLbl ->
            ( base + 2,
              [ LCmp base LI64 cmp xRaw yRaw,
                LSelect (base + 1) LGc (r 0) (LImm 6) (LImm 2)
              ],
              LJump (LowEdge joinLbl [r 1])
            )
          Right (yesEdge, noEdge) ->
            ( base + 1,
              [LCmp base LI64 cmp xRaw yRaw],
              LBranch (r 0) yesEdge noEdge
            )
        Scalar.Arithmetic bin -> case outcome of
          Left joinLbl ->
            ( base + 5,
              [ LBin base LI64 bin xRaw yRaw,
                LOverflow (base + 1) (base + 2) LAdd (r 0) (r 0),
                LBin (base + 3) LI64 LOr (r 1) (LImm 1),
                LUnary (base + 4) LGc (LBitcast LI64) (r 3)
              ],
              LBranch (r 2) (LowEdge failLbl []) (LowEdge joinLbl [r 4])
            )
          Right _ -> panic "unexpected branch outcome for arithmetic op"

-- Emit the cold boxed-INTEGER slow path for the nine supported binary integer
-- primitives. Returns Nothing when the operands statically cannot be valid
-- boxed integers (e.g., an even immediate). Never pre-reads NULL/imm/deferred,
-- and always compares decoded 64-bit values for mixed small/boxed relations.
emitBoxedBinary :: Int -> Int -> Primitive -> Scalar.ScalarOp -> LowValue -> LowValue -> LowValue -> LowValue -> Either Int (LowEdge, LowEdge) -> Int -> Maybe BoxedEmit
emitBoxedBinary startReg startLbl p op x xBits y yBits outcome failLbl =
  if L.not (supportsBoxedBinary p)
    then Nothing
    else case op of
      Scalar.Arithmetic LShl -> emitBoxedShift LShl
      Scalar.Arithmetic LAShr -> emitBoxedShift LAShr
      Scalar.Arithmetic LLShr -> emitBoxedShift LLShr
      _ -> emitBoxedGeneral
  where
    isSmallLit v = case v of
      LImm n -> andInt n 1 == 1
      _ -> False
    emitBoxedShift shiftBin = case x of
      LReg _ -> case y of
        LImm vy ->
          if andInt vy 1 == 1 && unsignedLtInt vy 129
            then
              let yRaw = LImm (shiftRInt vy 1)
                  r i = LReg (startReg + i)
                  chkWhnf =
                    block
                      startLbl
                      [ LBin startReg LI64 LAnd xBits (LImm 15),
                        LCmp (startReg + 1) LI64 LEq (r 0) (LImm 8)
                      ]
                      (branch (startReg + 1) (startLbl + 1) failLbl)
                  chkTag =
                    block
                      (startLbl + 1)
                      [ LLoad (startReg + 2) LI8 x (-8),
                        LCmp (startReg + 3) LI8 LEq (r 2) (LImm 6)
                      ]
                      (branch (startReg + 3) (startLbl + 2) failLbl)
                  (endReg, compOps, compTerm) = rawBoxedResult (startReg + 5) (Scalar.Arithmetic shiftBin) (r 4) yRaw outcome failLbl
                  loadBlk = block (startLbl + 2) (LLoad (startReg + 4) LI64 x 0 : compOps) compTerm
               in Just (BoxedEmit endReg (startLbl + 3) [chkWhnf, chkTag, loadBlk])
            else Nothing
        LReg _ ->
          let r i = LReg (startReg + i)
              -- Independently verify y is odd and unsigned < 129 (0..63), and
              -- x has displaced WHNF low nibble == 8 before any load.
              chkEntry =
                block
                  startLbl
                  [ LBin startReg LI64 LAnd yBits (LImm 1),
                    LCmp (startReg + 1) LI64 LNe (r 0) (LImm 0),
                    LCmp (startReg + 2) LI64 LULt yBits (LImm 129),
                    LBin (startReg + 3) LI1 LAnd (r 1) (r 2),
                    LBin (startReg + 4) LI64 LAnd xBits (LImm 15),
                    LCmp (startReg + 5) LI64 LEq (r 4) (LImm 8),
                    LBin (startReg + 6) LI1 LAnd (r 3) (r 5)
                  ]
                  (branch (startReg + 6) (startLbl + 1) failLbl)
              chkTag =
                block
                  (startLbl + 1)
                  [ LLoad (startReg + 7) LI8 x (-8),
                    LCmp (startReg + 8) LI8 LEq (r 7) (LImm 6)
                  ]
                  (branch (startReg + 8) (startLbl + 2) failLbl)
              (endReg, compOps, compTerm) = rawBoxedResult (startReg + 11) (Scalar.Arithmetic shiftBin) (r 9) (r 10) outcome failLbl
              loadBlk =
                block
                  (startLbl + 2)
                  (LLoad (startReg + 9) LI64 x 0 : LBin (startReg + 10) LI64 LAShr yBits (LImm 1) : compOps)
                  compTerm
           in Just (BoxedEmit endReg (startLbl + 3) [chkEntry, chkTag, loadBlk])
        _ -> Nothing
      _ -> Nothing
    emitSingleBoxed val bits isLeft smallImm =
      let smallRaw = LImm (shiftRInt smallImm 1)
          r i = LReg (startReg + i)
          chkWhnf =
            block
              startLbl
              [ LBin startReg LI64 LAnd bits (LImm 15),
                LCmp (startReg + 1) LI64 LEq (r 0) (LImm 8)
              ]
              (branch (startReg + 1) (startLbl + 1) failLbl)
          chkTag =
            block
              (startLbl + 1)
              [ LLoad (startReg + 2) LI8 val (-8),
                LCmp (startReg + 3) LI8 LEq (r 2) (LImm 6)
              ]
              (branch (startReg + 3) (startLbl + 2) failLbl)
          (xRaw, yRaw) = if isLeft then (r 4, smallRaw) else (smallRaw, r 4)
          (endReg, compOps, compTerm) = rawBoxedResult (startReg + 5) op xRaw yRaw outcome failLbl
          loadBlk = block (startLbl + 2) (LLoad (startReg + 4) LI64 val 0 : compOps) compTerm
       in Just (BoxedEmit endReg (startLbl + 3) [chkWhnf, chkTag, loadBlk])
    emitBoxedGeneral = case (x, y) of
      (LImm vx, LReg _) -> if isSmallLit x then emitSingleBoxed y yBits False vx else Nothing
      (LReg _, LImm vy) -> if isSmallLit y then emitSingleBoxed x xBits True vy else Nothing
      (LReg _, LReg _) ->
        -- Both operands are registers: decode x (small or verified boxed INTEGER),
        -- join at lbl+5 with xRaw = reg+8, decode y, join at lbl+10 with yRaw = reg+17,
        -- then compute raw 64-bit op.
        let r i = LReg (startReg + i)
            xJoinLbl = startLbl + 5
            yJoinLbl = startLbl + 10
            xRawReg = startReg + 8
            yRawReg = startReg + 17
            xCheck =
              block
                startLbl
                [ LBin startReg LI64 LAnd xBits (LImm 1),
                  LCmp (startReg + 1) LI64 LNe (r 0) (LImm 0)
                ]
                (branch (startReg + 1) (startLbl + 1) (startLbl + 2))
            xSmall = block (startLbl + 1) [LBin (startReg + 2) LI64 LAShr xBits (LImm 1)] (LJump (LowEdge xJoinLbl [r 2]))
            xWhnf =
              block
                (startLbl + 2)
                [ LBin (startReg + 3) LI64 LAnd xBits (LImm 15),
                  LCmp (startReg + 4) LI64 LEq (r 3) (LImm 8)
                ]
                (branch (startReg + 4) (startLbl + 3) failLbl)
            xTag =
              block
                (startLbl + 3)
                [ LLoad (startReg + 5) LI8 x (-8),
                  LCmp (startReg + 6) LI8 LEq (r 5) (LImm 6)
                ]
                (branch (startReg + 6) (startLbl + 4) failLbl)
            xLoad = block (startLbl + 4) [LLoad (startReg + 7) LI64 x 0] (LJump (LowEdge xJoinLbl [r 7]))
            yCheck =
              LowBlock
                xJoinLbl
                [(xRawReg, LI64)]
                [ LBin (startReg + 9) LI64 LAnd yBits (LImm 1),
                  LCmp (startReg + 10) LI64 LNe (r 9) (LImm 0)
                ]
                (branch (startReg + 10) (startLbl + 6) (startLbl + 7))
            ySmall = block (startLbl + 6) [LBin (startReg + 11) LI64 LAShr yBits (LImm 1)] (LJump (LowEdge yJoinLbl [r 11]))
            yWhnf =
              block
                (startLbl + 7)
                [ LBin (startReg + 12) LI64 LAnd yBits (LImm 15),
                  LCmp (startReg + 13) LI64 LEq (r 12) (LImm 8)
                ]
                (branch (startReg + 13) (startLbl + 8) failLbl)
            yTag =
              block
                (startLbl + 8)
                [ LLoad (startReg + 14) LI8 y (-8),
                  LCmp (startReg + 15) LI8 LEq (r 14) (LImm 6)
                ]
                (branch (startReg + 15) (startLbl + 9) failLbl)
            yLoad = block (startLbl + 9) [LLoad (startReg + 16) LI64 y 0] (LJump (LowEdge yJoinLbl [r 16]))
            (endReg, compOps, compTerm) = rawBoxedResult (startReg + 18) op (LReg xRawReg) (LReg yRawReg) outcome failLbl
            compBlk = LowBlock yJoinLbl [(yRawReg, LI64)] compOps compTerm
         in Just (BoxedEmit endReg (startLbl + 11) [xCheck, xSmall, xWhnf, xTag, xLoad, yCheck, ySmall, yWhnf, yTag, yLoad, compBlk])
      _ -> Nothing

sharedInteger :: (Primitive, Scalar.ScalarOp) -> LowFunction
sharedInteger (p, op) =
  let fallback = case requireCall (NP.primitiveCall 12 p [LReg 0, LReg 1]) of
        LCall _ target args -> LTail target args
        _ -> panic "expected native integer entry"
      check = case integerGuard op of
        Nothing -> []
        Just (cmp, limit) -> [block 4 [LCmp 15 LI64 cmp (LReg 3) (LImm limit)] (branch 15 1 2)]
      boxed = emitBoxedBinary 17 5 p op (LReg 0) (LReg 2) (LReg 1) (LReg 3) (Left 3) 2
      (missTarget, boxedBlocks) = case boxed of
        Nothing -> (2, [])
        Just (BoxedEmit _ _ blks) -> (5, blks)
      entry =
        block
          0
          [ LUnary 2 LI64 (LBitcast LGc) (LReg 0),
            LUnary 3 LI64 (LBitcast LGc) (LReg 1),
            LBin 4 LI64 LAnd (LReg 2) (LReg 3),
            LBin 5 LI64 LAnd (LReg 4) (LImm 1),
            LCmp 6 LI64 LNe (LReg 5) (LImm 0)
          ]
          (branch 6 (if L.null check then 1 else 4) missTarget)
      fast = fastInteger 1 2 op (LReg 2) (LReg 3) (LowEdge 3 [LReg 11]) (LowEdge 2 [])
   in function (integerName p) [LGc, LGc] [LGc] (entry : L.append check (L.append [fast, LowBlock 3 [(16, LGc)] [] (ret 16), block 2 [] fallback] boxedBlocks))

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

-- Shared 64-bit Int unboxing aligned with MLF_WHNF_TAG = 8 interior pointers:
-- SmallInt ((bits & 1) /= 0) -> displaced MLF_TAG_INTEGER ((bits & 15) == 8,
-- tag byte at -8 == 6, payload at 0) -> non-null 16-byte-aligned deferred heap
-- pointer ((bits & 15) == 0 && bits /= 0) forced via mlf.force.deferred ->
-- non-integer immediates (Bool 2/6, Unit 12, nullary ctors), NULL, and non-integer
-- heap WHNFs delegate directly to mlf_add_int(v, 1) for exact runtime error.
unboxInt64 :: LowFunction
unboxInt64 =
  function
    "mlf.unbox.int64"
    [LGc]
    [LI64]
    [ block 0 [LUnary 1 LI64 (LBitcast LGc) (LReg 0), LBin 2 LI64 LAnd (LReg 1) (LImm 1), LCmp 3 LI64 LNe (LReg 2) (LImm 0)] (branch 3 1 2),
      block 1 [LBin 4 LI64 LAShr (LReg 1) (LImm 1)] (LRet [LReg 4]),
      block 2 [LBin 5 LI64 LAnd (LReg 1) (LImm 15), LCmp 6 LI64 LEq (LReg 5) (LImm 8)] (branch 6 3 12),
      block 3 [LLoad 7 LI8 (LReg 0) (-8), LCmp 8 LI8 LEq (LReg 7) (LImm 6)] (branch 8 5 6),
      block 5 [LLoad 9 LI64 (LReg 0) 0] (LRet [LReg 9]),
      block 6 [] (LJump (LowEdge 10 [LReg 0])),
      block 12 [LCmp 22 LI64 LEq (LReg 5) (LImm 0)] (LBranch (LReg 22) (LowEdge 13 []) (LowEdge 10 [LReg 0])),
      block 13 [LCmp 23 LI64 LNe (LReg 1) (LImm 0)] (LBranch (LReg 23) (LowEdge 4 []) (LowEdge 10 [LReg 0])),
      block 4 [LCall [(10, LGc)] (LSymbol "mlf.force.deferred") [(LGc, LReg 0)], LUnary 11 LI64 (LBitcast LGc) (LReg 10), LBin 12 LI64 LAnd (LReg 11) (LImm 1), LCmp 13 LI64 LNe (LReg 12) (LImm 0)] (branch 13 7 8),
      block 7 [LBin 14 LI64 LAShr (LReg 11) (LImm 1)] (LRet [LReg 14]),
      block 8 [LBin 15 LI64 LAnd (LReg 11) (LImm 15), LCmp 16 LI64 LEq (LReg 15) (LImm 8)] (LBranch (LReg 16) (LowEdge 9 []) (LowEdge 10 [LReg 10])),
      block 9 [LLoad 17 LI8 (LReg 10) (-8), LCmp 18 LI8 LEq (LReg 17) (LImm 6)] (LBranch (LReg 18) (LowEdge 11 []) (LowEdge 10 [LReg 10])),
      block 11 [LLoad 19 LI64 (LReg 10) 0] (LRet [LReg 19]),
      LowBlock 10 [(20, LGc)] [LCall [(21, LGc)] (LSymbol "mlf_add_int") [(LGc, LReg 20), (LGc, LImm 3)]] LTrap
    ]

-- Box a raw 64-bit word: LOverflow LAdd raw raw tests [-2^62, 2^62-1] exactly.
boxInt64 :: LowFunction
boxInt64 =
  function
    "mlf.box.int64"
    [LI64]
    [LGc]
    [ block 0 [LOverflow 1 2 LAdd (LReg 0) (LReg 0)] (branch 2 2 1),
      block 1 [LBin 3 LI64 LOr (LReg 1) (LImm 1), LUnary 4 LGc (LBitcast LI64) (LReg 3)] (LRet [LReg 4]),
      block 2 [] (LTail (LSymbol "mlf_box_int64") [(LI64, LReg 0)])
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

-- Compare UTF-8 bytes without calling memcmp. Pointer equality splits early
-- so equal pointers validate only one side, still proving (bits & 15) == 8 in
-- a separate block before reading the header byte. Unequal pointers prove both
-- nibbles via LI64 bitwise ops before reading either header. The fallback block
-- sits immediately after the tag checks so input handles die before payload
-- loops, and pointer/remaining advances run in post-match step blocks so both
-- helpers stay frameless on Arm64 and Linux SysV64. Unaligned chunk loads are
-- guarded strictly by remaining length on all four little-endian targets;
-- empty strings never touch payload bytes. Reverse only mismatching words:
-- comparing the reversed pair unsigned gives the first different UTF-8 byte
-- the highest significance, including NUL and bytes with the high bit set.
compareText :: String -> Bool -> LowFunction
compareText name equality =
  let code = if equality then 12 else 50
      commonPrefix =
        [ block 0 [LCmp 2 LGc LNe (LReg 0) (LReg 1)] (branch 2 3 1),
          block
            1
            [ LUnary 3 LI64 (LBitcast LGc) (LReg 0),
              LBin 4 LI64 LAnd (LReg 3) (LImm 15),
              LCmp 5 LI64 LEq (LReg 4) (LImm 8)
            ]
            (branch 5 2 20),
          block
            2
            [ LLoad 6 LI8 (LReg 0) (-8),
              LCmp 7 LI8 LEq (LReg 6) (LImm 8)
            ]
            (branch 7 19 20),
          block 19 [] (LRet [LImm (if equality then 6 else 1)]),
          block
            3
            [ LUnary 8 LI64 (LBitcast LGc) (LReg 0),
              LUnary 9 LI64 (LBitcast LGc) (LReg 1),
              LBin 10 LI64 LXor (LReg 8) (LImm 8),
              LBin 11 LI64 LXor (LReg 9) (LImm 8),
              LBin 12 LI64 LOr (LReg 10) (LReg 11),
              LBin 13 LI64 LAnd (LReg 12) (LImm 15),
              LCmp 14 LI64 LEq (LReg 13) (LImm 0)
            ]
            (branch 14 4 20),
          block
            4
            [ LLoad 15 LI8 (LReg 0) (-8),
              LLoad 16 LI8 (LReg 1) (-8),
              LBin 17 LI8 LXor (LReg 15) (LImm 8),
              LBin 18 LI8 LXor (LReg 16) (LImm 8),
              LBin 19 LI8 LOr (LReg 17) (LReg 18),
              LCmp 20 LI8 LEq (LReg 19) (LImm 0)
            ]
            (branch 20 5 20),
          block 20 [] (LTail (LSymbol "mlf_prim2") [(LI64, LImm code), (LGc, LReg 0), (LGc, LReg 1)])
        ]
      body =
        if equality
          then
            [ block
                5
                [ LLoad 21 LI64 (LReg 0) 0,
                  LLoad 22 LI64 (LReg 1) 0,
                  LCmp 23 LI64 LEq (LReg 21) (LReg 22)
                ]
                (branch 23 6 18),
              block 18 [] (LRet [LImm 2]),
              block 6 [LCmp 24 LI64 LEq (LReg 21) (LImm 0)] (branch 24 19 7),
              block
                7
                [ LLoad 25 LPtr (LReg 0) 8,
                  LLoad 26 LPtr (LReg 1) 8
                ]
                (LJump (LowEdge 8 [LReg 25, LReg 26, LReg 21])),
              -- Test rem < 8 first so short (< 8) strings skip straight to 4B/1B,
              -- while >= 16 strings still use the 16B XOR+OR loop.
              LowBlock 8 [(27, LPtr), (28, LPtr), (29, LI64)] [LCmp 30 LI64 LULt (LReg 29) (LImm 8)] (branch 30 25 10),
              block 10 [LCmp 42 LI64 LULt (LReg 29) (LImm 16)] (branch 42 11 9),
              block
                9
                [ LLoad 31 LI64 (LReg 27) 0,
                  LLoad 32 LI64 (LReg 28) 0,
                  LBin 33 LI64 LXor (LReg 31) (LReg 32),
                  LLoad 34 LI64 (LReg 27) 8,
                  LLoad 35 LI64 (LReg 28) 8,
                  LBin 36 LI64 LXor (LReg 34) (LReg 35),
                  -- Bitwise OR prevents equal non-zero XOR halves from canceling.
                  LBin 37 LI64 LOr (LReg 33) (LReg 36),
                  LCmp 38 LI64 LEq (LReg 37) (LImm 0)
                ]
                (branch 38 21 18),
              block
                21
                [ LBin 39 LPtr LAdd (LReg 27) (LImm 16),
                  LBin 40 LPtr LAdd (LReg 28) (LImm 16),
                  LBin 41 LI64 LSub (LReg 29) (LImm 16)
                ]
                (LJump (LowEdge 8 [LReg 39, LReg 40, LReg 41])),
              block
                11
                [ LLoad 43 LI64 (LReg 27) 0,
                  LLoad 44 LI64 (LReg 28) 0,
                  LCmp 45 LI64 LEq (LReg 43) (LReg 44)
                ]
                (branch 45 22 18),
              block
                22
                [ LBin 46 LPtr LAdd (LReg 27) (LImm 8),
                  LBin 47 LPtr LAdd (LReg 28) (LImm 8),
                  LBin 48 LI64 LSub (LReg 29) (LImm 8)
                ]
                (LJump (LowEdge 12 [LReg 46, LReg 47, LReg 48])),
              block 25 [] (LJump (LowEdge 12 [LReg 27, LReg 28, LReg 29])),
              LowBlock 12 [(49, LPtr), (50, LPtr), (51, LI64)] [LCmp 52 LI64 LULt (LReg 51) (LImm 4)] (branch 52 26 13),
              block
                13
                [ LLoad 53 LI32 (LReg 49) 0,
                  LLoad 54 LI32 (LReg 50) 0,
                  LCmp 55 LI32 LEq (LReg 53) (LReg 54)
                ]
                (branch 55 23 18),
              block
                23
                [ LBin 56 LPtr LAdd (LReg 49) (LImm 4),
                  LBin 57 LPtr LAdd (LReg 50) (LImm 4),
                  LBin 58 LI64 LSub (LReg 51) (LImm 4)
                ]
                (LJump (LowEdge 14 [LReg 56, LReg 57, LReg 58])),
              block 26 [] (LJump (LowEdge 14 [LReg 49, LReg 50, LReg 51])),
              LowBlock 14 [(59, LPtr), (60, LPtr), (61, LI64)] [LCmp 62 LI64 LEq (LReg 61) (LImm 0)] (branch 62 19 15),
              block
                15
                [ LLoad 63 LI8 (LReg 59) 0,
                  LLoad 64 LI8 (LReg 60) 0,
                  LCmp 65 LI8 LEq (LReg 63) (LReg 64)
                ]
                (branch 65 24 18),
              block
                24
                [ LBin 66 LPtr LAdd (LReg 59) (LImm 1),
                  LBin 67 LPtr LAdd (LReg 60) (LImm 1),
                  LBin 68 LI64 LSub (LReg 61) (LImm 1)
                ]
                (LJump (LowEdge 14 [LReg 66, LReg 67, LReg 68]))
            ]
          else
            [ -- Single linear pipeline (8B-first -> 16B unrolled -> 4B -> 1B) with
              -- zero cross-loop block-parameter edges and no redundant byte-0 pre-read.
              -- Keeps <= 7 simultaneous GP registers on SysV64 (0 frame, 0 spill).
              block
                5
                [ LLoad 21 LI64 (LReg 0) 0,
                  LLoad 22 LI64 (LReg 1) 0,
                  LCmp 23 LI64 LULt (LReg 21) (LReg 22),
                  LSelect 24 LI64 (LReg 23) (LReg 21) (LReg 22),
                  -- Retain the unsigned length ordering as -1, 0 or 1. Most
                  -- comparisons return on a byte difference before tagging it.
                  LCmp 25 LI64 LNe (LReg 21) (LReg 22),
                  LUnary 26 LI64 (LZExt LI1) (LReg 25),
                  LSelect 27 LI64 (LReg 23) (LImm (0 - 1)) (LReg 26),
                  LCmp 28 LI64 LEq (LReg 24) (LImm 0)
                ]
                (branch 28 18 6),
              block
                6
                [ LLoad 29 LPtr (LReg 0) 8,
                  LLoad 30 LPtr (LReg 1) 8
                ]
                (LJump (LowEdge 10 [LReg 29, LReg 30, LReg 24])),
              -- 8B-first with 16B unroll: first check rem >= 8 so 8..15B strings
              -- never pay a second length check before comparing their first 8B.
              LowBlock 10 [(43, LPtr), (44, LPtr), (45, LI64)] [LCmp 46 LI64 LULt (LReg 45) (LImm 8)] (branch 46 21 11),
              block
                11
                [ LLoad 47 LI64 (LReg 43) 0,
                  LLoad 48 LI64 (LReg 44) 0,
                  LCmp 49 LI64 LEq (LReg 47) (LReg 48)
                ]
                (branch 49 12 13),
              block
                13
                [ LUnary 58 LI64 LByteSwap (LReg 47),
                  LUnary 59 LI64 LByteSwap (LReg 48),
                  LCmp 60 LI64 LUGt (LReg 58) (LReg 59),
                  LSelect 61 LGc (LReg 60) (LImm 3) (LImm (0 - 1))
                ]
                (ret 61),
              block 12 [LCmp 79 LI64 LULt (LReg 45) (LImm 16)] (branch 79 23 24),
              block
                24
                [ LLoad 80 LI64 (LReg 43) 8,
                  LLoad 81 LI64 (LReg 44) 8,
                  LCmp 82 LI64 LEq (LReg 80) (LReg 81)
                ]
                (branch 82 25 26),
              block
                26
                [ LUnary 88 LI64 LByteSwap (LReg 80),
                  LUnary 89 LI64 LByteSwap (LReg 81),
                  LCmp 90 LI64 LUGt (LReg 88) (LReg 89),
                  LSelect 91 LGc (LReg 90) (LImm 3) (LImm (0 - 1))
                ]
                (ret 91),
              block
                25
                [ LBin 92 LPtr LAdd (LReg 43) (LImm 16),
                  LBin 93 LPtr LAdd (LReg 44) (LImm 16),
                  LBin 94 LI64 LSub (LReg 45) (LImm 16)
                ]
                (LJump (LowEdge 10 [LReg 92, LReg 93, LReg 94])),
              block
                23
                [ LBin 50 LPtr LAdd (LReg 43) (LImm 8),
                  LBin 51 LPtr LAdd (LReg 44) (LImm 8),
                  LBin 52 LI64 LSub (LReg 45) (LImm 8)
                ]
                (LJump (LowEdge 27 [LReg 50, LReg 51, LReg 52])),
              block 21 [] (LJump (LowEdge 27 [LReg 43, LReg 44, LReg 45])),
              -- Resolve a mismatch in the 4-byte tail without reloading the bytes.
              LowBlock 27 [(95, LPtr), (96, LPtr), (97, LI64)] [LCmp 98 LI64 LULt (LReg 97) (LImm 4)] (branch 98 31 28),
              block
                28
                [ LLoad 99 LI32 (LReg 95) 0,
                  LLoad 100 LI32 (LReg 96) 0,
                  LCmp 101 LI32 LEq (LReg 99) (LReg 100)
                ]
                (branch 101 29 30),
              block
                30
                [ LUnary 102 LI32 LByteSwap (LReg 99),
                  LUnary 103 LI32 LByteSwap (LReg 100),
                  LCmp 104 LI32 LUGt (LReg 102) (LReg 103),
                  LSelect 105 LGc (LReg 104) (LImm 3) (LImm (0 - 1))
                ]
                (ret 105),
              block
                29
                [ LBin 113 LPtr LAdd (LReg 95) (LImm 4),
                  LBin 114 LPtr LAdd (LReg 96) (LImm 4),
                  LBin 115 LI64 LSub (LReg 97) (LImm 4)
                ]
                (LJump (LowEdge 14 [LReg 113, LReg 114, LReg 115])),
              block 31 [] (LJump (LowEdge 14 [LReg 95, LReg 96, LReg 97])),
              LowBlock 14 [(62, LPtr), (63, LPtr), (64, LI64)] [LCmp 65 LI64 LEq (LReg 64) (LImm 0)] (branch 65 18 15),
              block
                15
                [ LLoad 66 LI8 (LReg 62) 0,
                  LLoad 68 LI8 (LReg 63) 0,
                  LCmp 71 LI8 LEq (LReg 66) (LReg 68)
                ]
                (branch 71 16 22),
              block
                22
                [ LUnary 67 LI64 (LZExt LI8) (LReg 66),
                  LUnary 69 LI64 (LZExt LI8) (LReg 68),
                  LCmp 77 LI64 LUGt (LReg 67) (LReg 69),
                  LSelect 78 LGc (LReg 77) (LImm 3) (LImm (0 - 1))
                ]
                (ret 78),
              block
                16
                [ LBin 72 LPtr LAdd (LReg 62) (LImm 1),
                  LBin 73 LPtr LAdd (LReg 63) (LImm 1),
                  LBin 74 LI64 LSub (LReg 64) (LImm 1)
                ]
                (LJump (LowEdge 14 [LReg 72, LReg 73, LReg 74])),
              -- A common prefix (including empty inputs) leaves only the
              -- length ordering. Return its tagged integer representation.
              block
                18
                [ LBin 31 LI64 LShl (LReg 27) (LImm 1),
                  LBin 32 LI64 LAdd (LReg 31) (LImm 1),
                  LUnary 33 LGc (LBitcast LI64) (LReg 32)
                ]
                (ret 33)
            ]
   in function name [LGc, LGc] [LGc] (L.append commonPrefix body)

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
          then [LUnary (base + 26) LGc (LBitcast LPtr) (r 1)]
          else [LBin (base + 25) LPtr LAdd (r 1) (LImm 8), LUnary (base + 26) LGc (LBitcast LPtr) (r 25)]
      fill value = LJump (LowEdge 4 [value])
   in function
        (captureName thunk width)
        (LPtr : L.replicate width LGc)
        [LGc]
        [ block 0 [LCmp (base + 28) LPtr LNe (LReg 0) (LImm 0)] (branch (base + 28) 1 3),
          block 1 (guardedBumpCheck base bytes) (branch (guardedBumpCond base) 2 3),
          block 2 (L.concat [bumpPublish base bytes, header, pad, handle]) (fill (r 26)),
          block 3 [runtimeCall (base + 27) entry [LReg 0, LImm width]] (fill (r 27)),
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
