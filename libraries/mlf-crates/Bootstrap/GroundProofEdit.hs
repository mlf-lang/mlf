-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.GroundProofEdit where

import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- Alternate Inner/Outer wrappers can separate Then nodes all the way
-- down a checked proof. Keep the pending right operands off the stack.
nestedComposition computation =
  let visit value pending = case value of
        XThen a b ->
          if isComposition a || isComposition b
            then True
            else visit a (b : pending)
        XInner a -> visit a pending
        XOuter _ a -> visit a pending
        _ -> case pending of
          [] -> False
          next : rest -> visit next rest
   in visit computation []

isComposition computation = case computation of XThen _ _ -> True; _ -> False

combineEdits build a b left right = case (left, right) of
  (Nothing, Nothing) -> Nothing
  _ -> Just (build (fromMaybe a left) (fromMaybe b right))

-- The depth is measured in the wire grammar. A type variable is a node
-- with an integer child. A constructor has a text child and an explicit
-- list node even when the list is empty. Count them before visiting args.
-- Bound every non-tail descent by the absolute wire depth. Once the
-- cursor passes this depth, only the explicit work list can retain a
-- pending sibling. A cut never restarts a subtree at depth one.
directDepth :: Int
directDepth = 64

data TypeStep = TypeAt Int XType | KindAt Int Kind | ArgumentsAt Int [XType]

data TypeMeasure = TypeLimit | Measured Int Int Int

measureTypes charge limit steps nodes work deepest =
  seq
    deepest
    ( case steps of
        [] -> seq nodes (seq work (Measured nodes work deepest))
        TypeAt d ty : rest -> measureType charge limit d ty rest nodes work deepest
        KindAt d k : rest -> measureKind charge limit d k rest nodes work deepest
        ArgumentsAt d args : rest -> measureArgs charge limit d args rest nodes work deepest
    )

measureArgs charge limit d args rest n w high =
  seq
    high
    ( case args of
        [] -> measureTypes charge limit rest n w high
        ty : more ->
          if d <= directDepth
            then case measureType charge limit d ty [] n w high of
              TypeLimit -> TypeLimit
              Measured left paid h -> measureArgs charge limit d more rest left paid h
            else measureType charge limit d ty (ArgumentsAt d more : rest) n w high
    )

measureKind charge limit d k rest n w high =
  if seq high (n <= 0 || w <= 0 || d < 1 || d > limit)
    then TypeLimit
    else
      let next = d + 1; h = max high d
       in case k of
            Star -> measureTypes charge limit rest (n - 1) (w - 1) h
            KArrow a b ->
              if d == limit
                then TypeLimit
                else
                  if d <= directDepth
                    then case measureKind charge limit next a [] (n - 1) (w - 1) h of
                      TypeLimit -> TypeLimit
                      Measured left paid seen -> measureKind charge limit next b rest left paid seen
                    else measureKind charge limit next a (KindAt next b : rest) (n - 1) (w - 1) h

measureType charge limit d ty rest n w high =
  if seq high (n <= 0 || w <= 0 || d < 1 || d > limit)
    then TypeLimit
    else
      let next = d + 1
          pair count a b =
            if n < count || w < count || max 1 (count - 1) > limit - d
              then TypeLimit
              else
                let left = n - count; paid = w - count; seen = max high (d + (count - 1))
                 in seq
                      left
                      ( seq
                          paid
                          ( seq
                              seen
                              ( if d <= directDepth
                                  then case measureType charge limit next a [] left paid seen of
                                    TypeLimit -> TypeLimit
                                    Measured remaining available h -> measureType charge limit next b rest remaining available h
                                  else measureType charge limit next a (TypeAt next b : rest) left paid seen
                              )
                          )
                      )
       in case ty of
            XBot -> measureTypes charge limit rest (n - 1) (w - 1) (max high d)
            XVar _ ->
              if n < 3 || w < 3 || 2 > limit - d
                then TypeLimit
                else measureTypes charge limit rest (n - 3) (w - 3) (max high (d + 2))
            XBotKind k -> if d == limit then TypeLimit else measureKind charge limit next k rest (n - 1) (w - 1) (max high d)
            XArrow a b -> pair 1 a b
            XApply a b -> pair 1 a b
            XForall _ a b -> pair 3 a b
            XCon name args ->
              if n < 3 || w < 3 || d == limit
                then TypeLimit
                else case charge name (w - 2) of
                  Nothing -> TypeLimit
                  Just paid ->
                    if paid <= 0
                      then TypeLimit
                      else case args of
                        [] -> measureTypes charge limit rest (n - 3) (paid - 1) (max next high)
                        _ -> if next == limit then TypeLimit else measureArgs charge limit (next + 1) args rest (n - 3) (paid - 1) (max next high)

-- Forest blocks carry their height and the corresponding input level.
-- The ordered leaves determine the grouping uniquely given their levels.
-- Every join of siblings moves one level up. A mismatch is sticky (zero).
-- This lets the budget scan recognize the canonical shape without building
-- a second tree, comparing proofs, or interning graph nodes.
data Block = Block Int Int XComputation

joinBlock build (Block h l a) (Block k r b) =
  let height = 1 + max h k
      level = if l == r && l > 1 then l - 1 else 0
      proof = if build then XThen a b else XRefl
   in seq height (seq level (Block height level proof))

carryBlock build height value forest = case forest of
  first@(Block previous _ _) : rest ->
    if previous == height
      then let joined = joinBlock build first value in seq joined (carryBlock build (height + 1) joined rest)
      else value : forest
  [] -> [value]

-- A shorter suffix is padded to the next atom's height for the carry
-- only. The join itself uses actual heights, including within wrappers.
appendBlock build atom@(Block height _ _) forest =
  let padded (Block _ level value) pending =
        carryBlock build height atom (carryBlock build height (Block height level value) pending)
      pad right pending = case pending of
        first@(Block previous _ _) : rest ->
          if previous < height
            then let joined = joinBlock build first right in seq joined (pad joined rest)
            else padded right pending
        [] -> padded right []
   in case forest of
        first@(Block previous _ _) : rest ->
          if previous < height then pad first rest else carryBlock build height atom forest
        [] -> [atom]

-- A pending right operand belongs to the same composition. Inner and
-- Outer start independent forests that return a single atom to the parent.
data ProofStep
  = EndProof
  | NextProof Int XComputation ProofStep
  | WrapProof Int (XComputation -> XComputation) Int [Block] ProofStep

data ProofMeasure = ProofLimit | Collected Int Int [Block]

-- An inline return hands back the entire open forest. In particular
-- the two sides of a Then must not finalize as separate sequences.
scanProof build charge limit start proof nodes work =
  let close blocks = case blocks of
        [] -> panic "empty proof forest"
        last : more -> foldlStrict (\right first -> joinBlock build first right) last more
      visit d p stack forest n w =
        if n <= 0 || w <= 0 || d < 1 || d > limit
          then ProofLimit
          else
            let child = d + 1
                leaf h = if n < h || w < h || h - 1 > limit - d then ProofLimit else emit stack forest h d p (n - h) (w - h)
                under wrap fixed a =
                  if n < fixed || w < fixed || max 1 (fixed - 1) > limit - d
                    then ProofLimit
                    else
                      if d <= directDepth
                        then case visit child a EndProof [] (n - fixed) (w - fixed) of
                          ProofLimit -> ProofLimit
                          Collected left paid blocks -> wrapped d wrap fixed forest stack blocks left paid
                        else visit child a (WrapProof d wrap fixed forest stack) [] (n - fixed) (w - fixed)
             in case p of
                  XThen a b ->
                    if d == limit
                      then ProofLimit
                      else
                        if d <= directDepth
                          then case visit child a EndProof forest (n - 1) (w - 1) of
                            ProofLimit -> ProofLimit
                            Collected left paid blocks -> visit child b stack blocks left paid
                          else visit child a (NextProof child b stack) forest (n - 1) (w - 1)
                  XInner a -> under XInner 1 a
                  XOuter v a -> under (XOuter v) 3 a
                  XBottom ty ->
                    if d == limit
                      then ProofLimit
                      else case measureType charge limit child ty [] (n - 1) (w - 1) d of
                        TypeLimit -> ProofLimit
                        Measured left paid high -> seq high (emit stack forest (high - d + 1) d p left paid)
                  XIntroKind _ k ->
                    if n < 3 || w < 3 || 2 > limit - d
                      then ProofLimit
                      else case measureKind charge limit child k [] (n - 3) (w - 3) (d + 2) of
                        TypeLimit -> ProofLimit
                        Measured left paid high -> seq high (emit stack forest (high - d + 1) d p left paid)
                  XRefl -> leaf 1
                  XHyp _ -> leaf 3
                  XIntro _ -> leaf 3
                  XElim -> leaf 1
      wrapped d wrap base outer stack blocks n w = case close blocks of
        Block h l inner ->
          let height = max base (h + 1)
              same = if l == d + 1 then d else 0
           in emit stack outer height same (if build then wrap inner else XRefl) n w
      emit stack forest height level value n w =
        let blocks = appendBlock build (Block height level value) forest
         in seq
              n
              ( seq
                  w
                  ( seq
                      height
                      ( seq
                          level
                          ( seq
                              blocks
                              ( case stack of
                                  EndProof -> Collected n w blocks
                                  NextProof d b rest -> visit d b rest blocks n w
                                  WrapProof d wrap base outer rest -> wrapped d wrap base outer rest blocks n w
                              )
                          )
                      )
                  )
              )
   in case visit start proof EndProof [] nodes work of
        ProofLimit -> Nothing
        Collected left paid blocks -> let result = close blocks in seq result (Just (left, paid, result))

ignoreText _ w = Just w

unbounded :: Int
unbounded = 9223372036854775807

wireTypeDepth ty = case measureTypes ignoreText unbounded [TypeAt 1 ty] unbounded unbounded 0 of
  Measured _ _ depth -> depth
  TypeLimit -> 0

wireComputationDepth proof =
  let walk pending high = case pending of
        [] -> high
        (d, p) : rest ->
          let next = d + 1
              finish h = let seen = max high h in seq seen (walk rest seen)
           in seq
                next
                ( case p of
                    XThen a b -> walk ((next, a) : (next, b) : rest) high
                    XInner a -> walk ((next, a) : rest) high
                    XOuter _ a -> let seen = max high (d + 2) in seq seen (walk ((next, a) : rest) seen)
                    XBottom ty -> finish (d + wireTypeDepth ty)
                    XIntroKind _ k -> case measureTypes ignoreText unbounded [KindAt next k] unbounded unbounded (d + 2) of
                      Measured _ _ h -> finish h
                      TypeLimit -> finish d
                    XRefl -> finish d
                    XElim -> finish d
                    _ -> finish (d + 2)
                )
   in walk [(1, proof)] 0

canonicalEdit proof =
  if not (nestedComposition proof)
    then Nothing
    else case scanProof True ignoreText unbounded 1 proof unbounded unbounded of
      Just (_, _, Block _ 0 replacement) -> Just replacement
      _ -> Nothing

canonicalComputation proof = fromMaybe proof (canonicalEdit proof)

isCanonicalForest proof = case scanProof False ignoreText unbounded 1 proof unbounded unbounded of
  Just (_, _, Block _ level _) -> level == 1
  Nothing -> False
