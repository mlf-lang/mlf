-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.SourceInference where

import qualified Bootstrap.ArtifactStructure as Structure
import qualified Bootstrap.Bitstream as Wire
import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.Data as Data
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Evidence as Evidence
import qualified Bootstrap.EvidenceBoundary as Boundary
import Bootstrap.Fresh
import qualified Bootstrap.GroundProofEdit as Edit
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.InferenceUnit as Inference
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.Resolved as R
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.ST as ST
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.SourceUnit as Unit
import Bootstrap.Std
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as Type
import MLF.Primitive

-- Source-finalization representation policy, never a lossless codec rule.
-- Keep exact original fields and opaque checking receipts separate from the
-- raw graph used for bounded identity/depth bookkeeping.
data FinalSyntax
  = FinalTerm XTerm
  | FinalComputation XComputation
  | FinalBinding (XName, XType, XTerm)
  | FinalAlternative XAlternative
  | FinalBindings [(XName, XType, XTerm)]
  | FinalAlternatives [XAlternative]

data FinalSyntaxResult = FinalSyntaxResult Int Int (Maybe Int) FinalSyntax

data FinalSyntaxKey = FinalSyntaxKey Int Int [(Int, Int)]

data FinalSyntaxState
  = FinalSyntaxState
      (Map FinalSyntaxKey FinalSyntaxResult)
      (Map (Int, Int) FinalSyntaxResult)
      Int
      Int
      Int

data FinalSyntaxEdge = FinalOriginalEdge Int | FinalResultEdge FinalSyntaxResult

data FinalSyntaxBlock = FinalSyntaxBlock Int FinalSyntaxResult

data FinalSyntaxTask
  = FinalVisit Int FinalSyntax
  | FinalRemember Int Int
  | FinalClose Int FinalSyntax [Int] Int
  | FinalBindingItems [Int] [(XName, XType, XTerm)]
  | FinalAlternativeItems [Int] [XAlternative]
  | FinalChain
      Int
      XComputation
      [(Int, XComputation)]
      (Map (Int, Int) (Int, XComputation))
      [FinalSyntaxBlock]
  | FinalChainAppend
      Int
      XComputation
      [(Int, XComputation)]
      (Map (Int, Int) (Int, XComputation))
      [FinalSyntaxBlock]

finalSyntaxShape :: FinalSyntax -> Int
finalSyntaxShape value = case value of
  FinalTerm _ -> 0
  FinalComputation _ -> 1
  FinalBinding _ -> 2
  FinalAlternative _ -> 3
  FinalBindings _ -> 4
  FinalAlternatives _ -> 5

finalSyntaxId (FinalSyntaxResult identity _ _ _) = identity

finalSyntaxDepth (FinalSyntaxResult _ depth _ _) = depth

finalSyntaxOrigin (FinalSyntaxResult _ _ origin _) = origin

finalSyntaxValue (FinalSyntaxResult _ _ _ value) = value

finalSyntaxUnchanged identity result = case finalSyntaxOrigin result of
  Just original -> original == identity
  Nothing -> False

finalSyntaxReuseOriginal identity original result@(FinalSyntaxResult key depth origin _) =
  if finalSyntaxUnchanged identity result
    then FinalSyntaxResult key depth origin original
    else result

finalSyntaxTerm :: FinalSyntaxResult -> Either String XTerm
finalSyntaxTerm result = case finalSyntaxValue result of
  FinalTerm term -> Right term
  _ -> Left "source finalization term result mismatch"

finalSyntaxComputation :: FinalSyntaxResult -> Either String XComputation
finalSyntaxComputation result = case finalSyntaxValue result of
  FinalComputation computation -> Right computation
  _ -> Left "source finalization computation result mismatch"

compareFinalSyntaxKey (FinalSyntaxKey shape tag children) (FinalSyntaxKey otherShape otherTag otherChildren) =
  let a = compareInt shape otherShape; b = compareInt tag otherTag
   in if a /= 0
        then a
        else
          if b /= 0
            then b
            else compareList (comparePair compareInt compareInt) children otherChildren

finalSyntaxEdgeKey :: FinalSyntaxEdge -> (Int, Int)
finalSyntaxEdgeKey edge = case edge of
  FinalOriginalEdge identity -> (0, identity)
  FinalResultEdge result -> (1, finalSyntaxId result)

finalSyntaxEdgeDepth graph edge = case edge of
  FinalOriginalEdge identity -> Wire.graphNodeDepth graph identity
  FinalResultEdge result -> Right (finalSyntaxDepth result)

finalSyntaxIntern
  shape
  tag
  edges
  depth
  origin
  value
  (FinalSyntaxState entries memo count edgeCount visits) = do
    ensure
      (depth >= 1 && depth <= Wire.maxDepth Wire.defaultLimits)
      "source finalization depth limit exceeded"
    let key = FinalSyntaxKey shape tag edges
    case M.lookup compareFinalSyntaxKey key entries of
      Just (FinalSyntaxResult identity recordedDepth _ recorded) -> do
        ensure
          (depth == recordedDepth && finalSyntaxShape recorded == shape)
          "source finalization intern invariant failure"
        Right
          ( FinalSyntaxResult
              identity
              depth
              origin
              (case origin of Just _ -> value; Nothing -> recorded),
            FinalSyntaxState entries memo count edgeCount visits
          )
      Nothing -> do
        ensure
          (count < Wire.maxNodes Wire.defaultLimits)
          "source finalization node limit exceeded"
        let arity = length edges
        ensure
          (arity <= Wire.maxEdges Wire.defaultLimits - edgeCount)
          "source finalization edge limit exceeded"
        let result = FinalSyntaxResult count depth origin value
            following = M.insert compareFinalSyntaxKey key result entries
            nextCount = count + 1
            nextEdges = edgeCount + arity
        seq following (seq nextCount (seq nextEdges (Right (result, FinalSyntaxState following memo nextCount nextEdges visits))))

finalSyntaxCharge (FinalSyntaxState entries memo count edges visits) = do
  -- A chain atom is visited once by its collector and once by its normal
  -- visitor. This is an execution-step bound, not a changed wire work limit.
  ensure
    (visits < 2 * Wire.maxExpandedWork Wire.defaultLimits)
    "source finalization traversal limit exceeded"
  let next = visits + 1
  seq next (Right (FinalSyntaxState entries memo count edges next))

finalSyntaxNode graph identity expected = do
  node <- Wire.lookupGraphNode graph identity
  case node of
    Wire.GNode tag children -> do
      ensure (tag == expected) "source finalization paired constructor mismatch"
      Right children
    _ -> Left "source finalization expected a constructor node"

finalProjectionTag graph identity = do
  node <- Wire.lookupGraphNode graph identity
  case node of
    Wire.GNode tag [_, _] -> if tag == 94 then Right tag else Left "source finalization expected a projection"
    Wire.GNode tag [_, _, _] ->
      if tag == 97 || tag == 98
        then Right tag
        else Left "source finalization expected a projection"
    _ -> Left "source finalization expected a projection"

finalInstantiationTag :: Wire.Graph -> Int -> Either String Int
finalInstantiationTag graph identity = do
  node <- Wire.lookupGraphNode graph identity
  case node of
    Wire.GNode 93 [_, _, _, _, _] -> Right 93
    Wire.GNode 95 [_, _] -> Right 95
    _ -> Left "source finalization expected an instantiation"

finalSyntaxEdges :: Wire.Graph -> [FinalSyntaxEdge] -> [(Int, Int)] -> Int -> Int -> Either String ([(Int, Int)], Int)
finalSyntaxEdges graph edges keys deepest count = case edges of
  [] -> Right (reverse keys, deepest)
  edge : rest -> do
    ensure
      (count < Wire.maxEdges Wire.defaultLimits)
      "source finalization edge-list limit exceeded"
    depth <- finalSyntaxEdgeDepth graph edge
    let following = max deepest depth; nextCount = count + 1
    seq
      following
      ( seq
          nextCount
          ( finalSyntaxEdges
              graph
              rest
              (finalSyntaxEdgeKey edge : keys)
              following
              nextCount
          )
      )

finalSyntaxFinish graph identity original tag edges candidate unchanged state = do
  measured <- finalSyntaxEdges graph edges [] 0 0
  let largest = snd measured
  ensure
    (largest < Wire.maxDepth Wire.defaultLimits)
    "source finalization depth limit exceeded"
  let depth = largest + 1
  before <- Wire.graphNodeDepth graph identity
  ensure (depth <= before) "source finalization increased structural depth"
  finalSyntaxIntern
    (finalSyntaxShape original)
    tag
    (fst measured)
    depth
    (if unchanged then Just identity else Nothing)
    (if unchanged then original else candidate)
    state

finalSyntaxJoin originals left right state = do
  a <- finalSyntaxComputation left
  b <- finalSyntaxComputation right
  let deepest = max (finalSyntaxDepth left) (finalSyntaxDepth right)
  ensure
    (deepest < Wire.maxDepth Wire.defaultLimits)
    "source finalization depth limit exceeded"
  let found = case (finalSyntaxOrigin left, finalSyntaxOrigin right) of
        (Just l, Just r) -> M.lookup (comparePair compareInt compareInt) (l, r) originals
        _ -> Nothing
      value = case found of Just (_, original) -> original; Nothing -> XThen a b
      origin = case found of Just (identity, _) -> Just identity; Nothing -> Nothing
  finalSyntaxIntern
    1
    58
    [(1, finalSyntaxId left), (1, finalSyntaxId right)]
    (deepest + 1)
    origin
    (FinalComputation value)
    state

finalSyntaxCarry originals height value forest state = case forest of
  [] -> Right ([FinalSyntaxBlock height value], state)
  FinalSyntaxBlock previous first : rest ->
    if height < previous
      then Right (FinalSyntaxBlock height value : forest, state)
      else
        if height /= previous
          then Left "source finalization forest order mismatch"
          else do
            ensure
              (height < Wire.maxDepth Wire.defaultLimits)
              "source finalization coverage limit exceeded"
            joined <- finalSyntaxJoin originals first value state
            finalSyntaxCarry originals (height + 1) (fst joined) rest (snd joined)

finalSyntaxPad originals height accumulated forest state = case forest of
  FinalSyntaxBlock previous first : rest ->
    if previous < height
      then case accumulated of
        Nothing -> finalSyntaxPad originals height (Just first) rest state
        Just right -> do
          joined <- finalSyntaxJoin originals first right state
          finalSyntaxPad originals height (Just (fst joined)) rest (snd joined)
      else finalSyntaxPadded originals height accumulated forest state
  [] -> finalSyntaxPadded originals height accumulated [] state

finalSyntaxPadded originals height accumulated forest state = case accumulated of
  Nothing -> Right (forest, state)
  Just value -> do
    ensure (finalSyntaxDepth value <= height) "source finalization padding depth mismatch"
    finalSyntaxCarry originals height value forest state

finalSyntaxAppend originals atom forest state = do
  let height = finalSyntaxDepth atom
  padded <- finalSyntaxPad originals height Nothing forest state
  finalSyntaxCarry originals height atom (fst padded) (snd padded)

finalSyntaxForest originals accumulated forest state = case forest of
  [] -> case accumulated of
    Nothing -> Left "source finalization empty computation sequence"
    Just value -> Right (value, state)
  FinalSyntaxBlock _ first : rest -> case accumulated of
    Nothing -> finalSyntaxForest originals (Just first) rest state
    Just right -> do
      joined <- finalSyntaxJoin originals first right state
      finalSyntaxForest originals (Just (fst joined)) rest (snd joined)

finalSyntaxTake :: forall a. Int -> [a] -> [a] -> Either String ([a], [a])
finalSyntaxTake count values acc =
  if count == 0
    then Right (acc, values)
    else case values of
      [] -> Left "source finalization result stack underflow"
      value : rest -> finalSyntaxTake (count - 1) rest (value : acc)

-- Each step returns its pending work before the next task starts. This
-- keeps Either continuations local to one visit or close operation.
finalSyntaxRun graph tasks values state = case tasks of
  [] -> case values of
    [result] -> Right result
    _ -> Left "source finalization result stack mismatch"
  task : rest -> case finalSyntaxStep graph task rest values state of
    Left problem -> Left problem
    Right (pending, results, following) -> finalSyntaxRun graph pending results following

finalSyntaxNext tasks values state = Right (tasks, values, state)

finalSyntaxStep graph task rest values state = case task of
  FinalVisit identity original -> do
    charged <- finalSyntaxCharge state
    case charged of
      FinalSyntaxState _ memo _ _ _ ->
        case M.lookup
          (comparePair compareInt compareInt)
          (finalSyntaxShape original, identity)
          memo of
          Just result ->
            finalSyntaxNext
              rest
              (finalSyntaxReuseOriginal identity original result : values)
              charged
          Nothing ->
            finalSyntaxVisit
              graph
              identity
              original
              (FinalRemember (finalSyntaxShape original) identity : rest)
              values
              charged
  FinalRemember shape identity -> case values of
    [] -> Left "source finalization memo stack underflow"
    result : _ -> case state of
      FinalSyntaxState entries memo count edges visits ->
        let following =
              M.insert
                (comparePair compareInt compareInt)
                (shape, identity)
                result
                memo
         in seq
              following
              (finalSyntaxNext rest values (FinalSyntaxState entries following count edges visits))
  FinalClose identity original references count -> do
    split <- finalSyntaxTake count values []
    built <- finalSyntaxBuild graph identity original references (fst split) state
    finalSyntaxNext rest (fst built : snd split) (snd built)
  FinalBindingItems references bindings -> case (references, bindings) of
    ([], []) -> finalSyntaxNext rest values state
    (identity : ids, binding : more) ->
      finalSyntaxNext
        (FinalVisit identity (FinalBinding binding) : FinalBindingItems ids more : rest)
        values
        state
    _ -> Left "source finalization paired binding list mismatch"
  FinalAlternativeItems references alternatives -> case (references, alternatives) of
    ([], []) -> finalSyntaxNext rest values state
    (identity : ids, alternative : more) ->
      finalSyntaxNext
        (FinalVisit identity (FinalAlternative alternative) : FinalAlternativeItems ids more : rest)
        values
        state
    _ -> Left "source finalization paired alternative list mismatch"
  FinalChain identity original pending originals forest -> case pending of
    [] -> do
      finished <- finalSyntaxForest originals Nothing forest state
      before <- Wire.graphNodeDepth graph identity
      ensure
        (finalSyntaxDepth (fst finished) <= before)
        "source finalization increased computation depth"
      finalSyntaxNext rest (fst finished : values) (snd finished)
    (current, computation) : more -> do
      charged <- finalSyntaxCharge state
      case computation of
        XThen a b -> do
          references <- finalSyntaxNode graph current 58
          case references of
            [left, right] ->
              let following =
                    M.insert
                      (comparePair compareInt compareInt)
                      (left, right)
                      (current, computation)
                      originals
               in seq
                    following
                    ( finalSyntaxNext
                        ( FinalChain
                            identity
                            original
                            ((left, a) : (right, b) : more)
                            following
                            forest
                            : rest
                        )
                        values
                        charged
                    )
            _ -> Left "source finalization XThen arity mismatch"
        _ ->
          finalSyntaxNext
            (FinalVisit current (FinalComputation computation) : FinalChainAppend identity original more originals forest : rest)
            values
            charged
  FinalChainAppend identity original pending originals forest -> case values of
    [] -> Left "source finalization atom stack underflow"
    atom : previous -> do
      appended <- finalSyntaxAppend originals atom forest state
      finalSyntaxNext
        (FinalChain identity original pending originals (fst appended) : rest)
        previous
        (snd appended)

-- Validate the paired node before scheduling its close.
finalSyntaxLeaf graph identity original tag rest values state =
  case finalSyntaxNode graph identity tag of
    Left problem -> Left problem
    Right references ->
      finalSyntaxNext
        (FinalClose identity original references 0 : rest)
        values
        state

finalSyntaxVisit graph identity original rest values state = case original of
  FinalTerm term -> case term of
    XVarTerm _ -> finalSyntaxLeaf graph identity original 70 rest values state
    XProjection _ _ -> case finalProjectionTag graph identity of
      Left problem -> Left problem
      Right tag -> finalSyntaxLeaf graph identity original tag rest values state
    XInstantiationSpine _ _ -> case finalInstantiationTag graph identity of
      Left problem -> Left problem
      Right tag -> finalSyntaxLeaf graph identity original tag rest values state
    XAbs _ _ body -> finalSyntaxTermChild graph identity original 71 2 body rest values state
    XApp a b -> finalSyntaxTermPair graph identity original 72 0 a 1 b rest values state
    XTypeAbs _ _ body -> finalSyntaxTermChild graph identity original 73 2 body rest values state
    XTypeApp body computation -> do
      references <- finalSyntaxNode graph identity 74
      case references of
        [a, b] ->
          finalSyntaxNext
            ( append
                [ FinalVisit a (FinalTerm body),
                  FinalVisit b (FinalComputation computation),
                  FinalClose identity original references 2
                ]
                rest
            )
            values
            state
        _ -> Left "source finalization XTypeApp arity mismatch"
    XLet _ a b -> finalSyntaxTermPair graph identity original 75 1 a 2 b rest values state
    XLetRec bindings body -> do
      references <- finalSyntaxNode graph identity 76
      case references of
        [a, b] ->
          finalSyntaxNext
            ( append
                [ FinalVisit a (FinalBindings bindings),
                  FinalVisit b (FinalTerm body),
                  FinalClose identity original references 2
                ]
                rest
            )
            values
            state
        _ -> Left "source finalization XLetRec arity mismatch"
    XIntTerm _ -> finalSyntaxLeaf graph identity original 77 rest values state
    XDoubleTerm _ -> finalSyntaxLeaf graph identity original 78 rest values state
    XBoolTerm _ -> finalSyntaxLeaf graph identity original 79 rest values state
    XStringTerm _ -> finalSyntaxLeaf graph identity original 80 rest values state
    XPrimitive _ _ -> finalSyntaxLeaf graph identity original 81 rest values state
    XConstructor _ _ -> finalSyntaxLeaf graph identity original 82 rest values state
    XCase body _ alternatives -> do
      references <- finalSyntaxNode graph identity 83
      case references of
        [a, _, b] ->
          finalSyntaxNext
            ( append
                [ FinalVisit a (FinalTerm body),
                  FinalVisit b (FinalAlternatives alternatives),
                  FinalClose identity original references 2
                ]
                rest
            )
            values
            state
        _ -> Left "source finalization XCase arity mismatch"
    XWithData _ body -> finalSyntaxTermChild graph identity original 84 1 body rest values state
  FinalComputation computation -> case computation of
    XRefl -> finalSyntaxLeaf graph identity original 50 rest values state
    XBottom _ -> finalSyntaxLeaf graph identity original 51 rest values state
    XHyp _ -> finalSyntaxLeaf graph identity original 52 rest values state
    XInner child -> finalSyntaxComputationChild graph identity original 53 0 child rest values state
    XOuter _ child -> finalSyntaxComputationChild graph identity original 54 1 child rest values state
    XElim -> finalSyntaxLeaf graph identity original 55 rest values state
    XIntro _ -> finalSyntaxLeaf graph identity original 56 rest values state
    XIntroKind _ _ -> finalSyntaxLeaf graph identity original 57 rest values state
    XThen _ _ ->
      finalSyntaxNext
        (FinalChain identity computation [(identity, computation)] M.empty [] : rest)
        values
        state
  FinalBinding (_, _, body) -> finalSyntaxTermChild graph identity original 3 2 body rest values state
  FinalAlternative (XAlternative _ body) -> finalSyntaxTermChild graph identity original 92 1 body rest values state
  FinalBindings bindings -> do
    references <- finalSyntaxNode graph identity 1
    finalSyntaxNext (FinalBindingItems references bindings : FinalClose identity original references (length references) : rest) values state
  FinalAlternatives alternatives -> do
    references <- finalSyntaxNode graph identity 1
    finalSyntaxNext (FinalAlternativeItems references alternatives : FinalClose identity original references (length references) : rest) values state

finalSyntaxReference :: forall a. [a] -> Int -> Either String a
finalSyntaxReference references position = case references of
  [] -> Left "source finalization missing paired child"
  first : more -> if position == 0 then Right first else finalSyntaxReference more (position - 1)

finalSyntaxTermChild graph identity original tag position body rest values state = do
  references <- finalSyntaxNode graph identity tag
  child <- finalSyntaxReference references position
  finalSyntaxNext (FinalVisit child (FinalTerm body) : FinalClose identity original references 1 : rest) values state

finalSyntaxComputationChild graph identity original tag position body rest values state = do
  references <- finalSyntaxNode graph identity tag
  child <- finalSyntaxReference references position
  finalSyntaxNext (FinalVisit child (FinalComputation body) : FinalClose identity original references 1 : rest) values state

finalSyntaxTermPair graph identity original tag firstPosition a secondPosition b rest values state = do
  references <- finalSyntaxNode graph identity tag
  first <- finalSyntaxReference references firstPosition
  second <- finalSyntaxReference references secondPosition
  finalSyntaxNext
    ( append
        [ FinalVisit first (FinalTerm a),
          FinalVisit second (FinalTerm b),
          FinalClose identity original references 2
        ]
        rest
    )
    values
    state

finalSyntaxBinding :: FinalSyntaxResult -> Either String (XName, XType, XTerm)
finalSyntaxBinding result = case finalSyntaxValue result of
  FinalBinding binding -> Right binding
  _ -> Left "source finalization binding result mismatch"

finalSyntaxAlternative :: FinalSyntaxResult -> Either String XAlternative
finalSyntaxAlternative result = case finalSyntaxValue result of
  FinalAlternative alternative -> Right alternative
  _ -> Left "source finalization alternative result mismatch"

finalSyntaxBindings :: FinalSyntaxResult -> Either String [(XName, XType, XTerm)]
finalSyntaxBindings result = case finalSyntaxValue result of
  FinalBindings bindings -> Right bindings
  _ -> Left "source finalization bindings result mismatch"

finalSyntaxAlternatives :: FinalSyntaxResult -> Either String [XAlternative]
finalSyntaxAlternatives result = case finalSyntaxValue result of
  FinalAlternatives alternatives -> Right alternatives
  _ -> Left "source finalization alternatives result mismatch"

finalSyntaxCollectBindings :: [FinalSyntaxResult] -> [(XName, XType, XTerm)] -> Either String [(XName, XType, XTerm)]
finalSyntaxCollectBindings children acc = case children of
  [] -> Right (reverse acc)
  child : rest -> do
    binding <- finalSyntaxBinding child
    finalSyntaxCollectBindings rest (binding : acc)

finalSyntaxCollectAlternatives :: [FinalSyntaxResult] -> [XAlternative] -> Either String [XAlternative]
finalSyntaxCollectAlternatives children acc = case children of
  [] -> Right (reverse acc)
  child : rest -> do
    alternative <- finalSyntaxAlternative child
    finalSyntaxCollectAlternatives rest (alternative : acc)

finalSyntaxUnchangedList :: [Int] -> [FinalSyntaxResult] -> Bool -> Either String Bool
finalSyntaxUnchangedList references children unchanged = case (references, children) of
  ([], []) -> Right unchanged
  (identity : ids, child : rest) ->
    let next = unchanged && finalSyntaxUnchanged identity child
     in seq next (finalSyntaxUnchangedList ids rest next)
  _ -> Left "source finalization child-list arity mismatch"

finalSyntaxBuild graph identity original references children state =
  let finish = \tag edges candidate unchanged ->
        finalSyntaxFinish graph identity original tag edges candidate unchanged state
      unchanged = \reference result -> finalSyntaxUnchanged reference result
      untouched = \tag -> finish tag (map FinalOriginalEdge references) original True
   in case original of
        FinalTerm term -> case (term, references, children) of
          (XVarTerm _, [_], []) -> untouched 70
          (XProjection _ _, _, []) -> do tag <- finalProjectionTag graph identity; untouched tag
          (XInstantiationSpine _ _, _, []) -> do tag <- finalInstantiationTag graph identity; untouched tag
          (XAbs name ty _, [n, t, b], [body]) -> do
            value <- finalSyntaxTerm body
            finish
              71
              [FinalOriginalEdge n, FinalOriginalEdge t, FinalResultEdge body]
              (FinalTerm (XAbs name ty value))
              (unchanged b body)
          (XApp _ _, [a, b], [first, second]) -> do
            x <- finalSyntaxTerm first
            y <- finalSyntaxTerm second
            finish
              72
              [FinalResultEdge first, FinalResultEdge second]
              (FinalTerm (XApp x y))
              (unchanged a first && unchanged b second)
          (XTypeAbs variable ty _, [n, t, b], [body]) -> do
            value <- finalSyntaxTerm body
            finish
              73
              [FinalOriginalEdge n, FinalOriginalEdge t, FinalResultEdge body]
              (FinalTerm (XTypeAbs variable ty value))
              (unchanged b body)
          (XTypeApp _ _, [a, b], [body, computation]) -> do
            x <- finalSyntaxTerm body
            y <- finalSyntaxComputation computation
            finish
              74
              [FinalResultEdge body, FinalResultEdge computation]
              (FinalTerm (XTypeApp x y))
              (unchanged a body && unchanged b computation)
          (XLet name _ _, [n, a, b], [first, second]) -> do
            x <- finalSyntaxTerm first
            y <- finalSyntaxTerm second
            finish
              75
              [FinalOriginalEdge n, FinalResultEdge first, FinalResultEdge second]
              (FinalTerm (XLet name x y))
              (unchanged a first && unchanged b second)
          (XLetRec _ _, [a, b], [bindings, body]) -> do
            x <- finalSyntaxBindings bindings
            y <- finalSyntaxTerm body
            finish
              76
              [FinalResultEdge bindings, FinalResultEdge body]
              (FinalTerm (XLetRec x y))
              (unchanged a bindings && unchanged b body)
          (XIntTerm _, [_], []) -> untouched 77
          (XDoubleTerm _, [_], []) -> untouched 78
          (XBoolTerm _, [_], []) -> untouched 79
          (XStringTerm _, [_], []) -> untouched 80
          (XPrimitive _ _, [_, _], []) -> untouched 81
          (XConstructor _ _, [_, _], []) -> untouched 82
          (XCase _ ty _, [a, t, b], [body, alternatives]) -> do
            x <- finalSyntaxTerm body
            y <- finalSyntaxAlternatives alternatives
            finish
              83
              [FinalResultEdge body, FinalOriginalEdge t, FinalResultEdge alternatives]
              (FinalTerm (XCase x ty y))
              (unchanged a body && unchanged b alternatives)
          (XWithData declarations _, [d, b], [body]) -> do
            value <- finalSyntaxTerm body
            finish
              84
              [FinalOriginalEdge d, FinalResultEdge body]
              (FinalTerm (XWithData declarations value))
              (unchanged b body)
          _ -> Left "source finalization term constructor or arity mismatch"
        FinalComputation computation -> case (computation, references, children) of
          (XRefl, [], []) -> untouched 50
          (XBottom _, [_], []) -> untouched 51
          (XHyp _, [_], []) -> untouched 52
          (XInner _, [a], [child]) -> do
            value <- finalSyntaxComputation child
            finish 53 [FinalResultEdge child] (FinalComputation (XInner value)) (unchanged a child)
          (XOuter variable _, [v, a], [child]) -> do
            value <- finalSyntaxComputation child
            finish
              54
              [FinalOriginalEdge v, FinalResultEdge child]
              (FinalComputation (XOuter variable value))
              (unchanged a child)
          (XElim, [], []) -> untouched 55
          (XIntro _, [_], []) -> untouched 56
          (XIntroKind _ _, [_, _], []) -> untouched 57
          (XThen _ _, _, _) -> Left "source finalization chain bypassed forest"
          _ -> Left "source finalization computation constructor or arity mismatch"
        FinalBinding (name, ty, _) -> case (references, children) of
          ([n, t, b], [body]) -> do
            value <- finalSyntaxTerm body
            finish
              3
              [FinalOriginalEdge n, FinalOriginalEdge t, FinalResultEdge body]
              (FinalBinding (name, ty, value))
              (unchanged b body)
          _ -> Left "source finalization binding arity mismatch"
        FinalAlternative (XAlternative pattern _) -> case (references, children) of
          ([p, b], [body]) -> do
            value <- finalSyntaxTerm body
            finish
              92
              [FinalOriginalEdge p, FinalResultEdge body]
              (FinalAlternative (XAlternative pattern value))
              (unchanged b body)
          _ -> Left "source finalization alternative arity mismatch"
        FinalBindings _ -> do
          same <- finalSyntaxUnchangedList references children True
          bindings <- finalSyntaxCollectBindings children []
          finish 1 (map FinalResultEdge children) (FinalBindings bindings) same
        FinalAlternatives _ -> do
          same <- finalSyntaxUnchangedList references children True
          alternatives <- finalSyntaxCollectAlternatives children []
          finish 1 (map FinalResultEdge children) (FinalAlternatives alternatives) same

-- The original finite-plan gate is new source-finalizer resource policy.
-- It is not a claim that an arbitrarily large raw source object that would
-- later compact has inherited the old binary decoder's supported domain.
admitFinalSourceObject object = mapEither fst (prepareFinalSourceObject object)

canonicalFinalSourceObject object = do prepared <- prepareFinalSourceObject object; snd prepared

-- Keep the delayed canonical result attached to the exact admitted object.
-- The graph is demanded only on the paths that normalize this object.
-- Only XThen chains with three or more atoms can change shape. On a
-- small unshared tree we can prove both identity and all wire bounds in
-- one bounded scan. Shared/deep inputs still use the exact DAG planner.
smallFinalValue :: Wire.Value -> Maybe Bool
smallFinalValue = smallFinalTree False

smallFinalTree = finalTreeGeometry 256

finalTreeGeometry = finalTreeGeometryUsing False

finalTreeGeometryUsing spines depthLimit stored raw =
  finalTreeBounds
    depthLimit
    ( \chargeText maxDepth ->
        finalGeometryUsing
          spines
          stored
          chargeText
          maxDepth
          [(1, False, [raw])]
    )

finalCheckedTreeGeometry depthLimit term =
  finalTreeBounds
    depthLimit
    ( \chargeText maxDepth ->
        finalGeometryScan
          True
          True
          True
          False
          chargeText
          maxDepth
          (GeometryTerm 1 term (GeometryRoots []))
    )

finalTreeBounds depthLimit scan =
  let limits = Wire.defaultLimits
      -- Bound expanded nodes independently of text bytes. A symbol can occupy
      -- many bytes while contributing only one node and one symbol.
      nodes =
        min
          1048576
          ( min
              (Wire.maxSymbols limits)
              (min (Wire.maxNodes limits / 4) (Wire.maxEdges limits / 4))
          )
      -- One unit per node and per UTF-8 byte covers at most 32 encoded bytes
      -- including entry tags and references. Keep the header/padding reserve.
      work =
        min
          (Wire.maxTotalSymbolBytes limits)
          (min (Wire.maxExpandedWork limits / 4) ((Wire.maxBytes limits - 96) / 32))
      -- A single large text still goes through the full planner.
      scalars = min ((nodes - 1) / 4) (Wire.maxSymbolBytes limits / 4)
      chargeText = \text available ->
        let bytes = stringUtf8Length text
         in if stringLength text > scalars || bytes > available then Nothing else Just (available - bytes)
   in scan chargeText (min depthLimit (Wire.maxDepth limits)) nodes work False

-- Preserve the scalar-weighted budget of the existing task-list entry point.
smallFinalTasks pending remaining maxDepth nested =
  let chargeText = \text available ->
        let count = stringLength text
         in if count > available / 4 then Nothing else Just (available - 4 * count)
   in finalGeometryTasks chargeText maxDepth pending remaining remaining nested

-- Ground instantiations have a single XThen with two atomic components.
-- No template row contains a nested XThen. Charge every logical occurrence
-- using the same depth, node, text and UTF-8 limits as the ordinary tree.
-- This view comes only from a Fragment's own checked term.
applicationGeometry = applicationGeometryUsing False

applicationGeometryUsing spines fields chargeText nodeLimit workLimit = case fields of
  [Wire.VNode 1 rows, _, Wire.VInt root] ->
    let collect i seen pending = case pending of
          [] -> IM.lookup root seen
          row : rest ->
            let save d n w =
                  if n > nodeLimit || w > workLimit
                    then Nothing
                    else let next = IM.insert i (d, n, w) seen in seq d (seq n (seq w (seq next (collect (i + 1) next rest))))
             in case row of
                  Wire.VNode 87 [] -> save 2 2 2
                  Wire.VNode 70 [Wire.VNode 31 [Wire.VInt _, Wire.VText hint]] -> case chargeText hint (workLimit - 4) of
                    Just remaining -> save 3 4 (workLimit - remaining)
                    Nothing -> Nothing
                  Wire.VNode 81 [Wire.VNode 32 [Wire.VInt _], Wire.VNode 1 []] -> save 3 4 4
                  Wire.VNode 85 [Wire.VInt _, Wire.VText hint, Wire.VText ty] -> case chargeText hint (workLimit - 12) of
                    Nothing -> Nothing
                    Just left -> case chargeText ty left of
                      Nothing -> Nothing
                      Just remaining -> save 6 12 (workLimit - remaining)
                  Wire.VNode 82 [Wire.VText name, Wire.VNode 1 []] ->
                    if not spines
                      then Nothing
                      else case chargeText name (workLimit - 3) of
                        Just remaining -> save 2 3 (workLimit - remaining)
                        Nothing -> Nothing
                  -- A repeated head contributes one application, its complete syntax
                  -- and its UTF-8 names each time. Prove the products fit first.
                  Wire.VNode 88 [Wire.VInt l, Wire.VInt r, Wire.VInt count] ->
                    if not spines || count < 2
                      then Nothing
                      else case (IM.lookup l seen, IM.lookup r seen) of
                        (Just (ld, ln, lw), Just (rd, rn, rw)) ->
                          if count
                            > Wire.maxDepth Wire.defaultLimits
                            - max ld rd
                            || count
                            > (nodeLimit - rn)
                            / (1 + ln)
                            || count
                            > (workLimit - rw)
                            / (1 + lw)
                            then Nothing
                            else save (count + max ld rd) (rn + count * (1 + ln)) (rw + count * (1 + lw))
                        _ -> Nothing
                  Wire.VNode 88 [Wire.VInt l, Wire.VInt r] -> case (IM.lookup l seen, IM.lookup r seen) of
                    (Just (ld, ln, lw), Just (rd, rn, rw)) -> save (1 + max ld rd) (1 + ln + rn) (1 + lw + rw)
                    _ -> Nothing
                  _ -> Nothing
     in collect 0 IM.empty rows
  _ -> Nothing

finalGeometryTasks ::
  (String -> Int -> Maybe Int) ->
  Int ->
  [(Int, Bool, [Wire.Value])] ->
  Int ->
  Int ->
  Bool ->
  Maybe Bool
finalGeometryTasks = finalGeometryWith False

finalGeometryWith = finalGeometryUsing False

-- A cursor points directly into the current constructor's child list.
-- Only descending into a nonempty constructor saves its remaining siblings.
data GeometryFrame
  = GeometrySiblings Int Bool [Wire.Value] GeometryFrame
  | GeometryRoots [(Int, Bool, [Wire.Value])]
  | GeometryTerm Int XTerm GeometryFrame
  | GeometryProof Int Bool XComputation GeometryFrame
  | GeometryAfterHead Int XTerm XTerm Int Int GeometryFrame
  | GeometryFixed Int Int GeometryFrame
  | GeometryText Int String GeometryFrame
  | GeometryName Int XName GeometryFrame
  | GeometryTypes [Edit.TypeStep] GeometryFrame
  | GeometryRows Int (Int -> GeometryFrame)
  | GeometryOpaque Bool GeometryFrame

-- A row cursor only opens the next item after charging its predecessor.
-- Lists, products and options have their own nodes in the wire grammar.
geometryList :: forall a. (Int -> a -> GeometryFrame -> GeometryFrame) -> Int -> [a] -> GeometryFrame -> GeometryFrame
geometryList item depth rows rest =
  let pending values =
        GeometryRows
          (depth + 1)
          ( \d -> case values of
              [] -> rest
              x : xs -> item d x (pending xs)
          )
   in GeometryFixed depth 1 (pending rows)

geometryOptionalName depth name rest =
  GeometryFixed
    depth
    1
    (case name of Nothing -> rest; Just n -> GeometryName (depth + 1) n rest)

geometryAlternative d (XAlternative pattern body) rest =
  let child = d + 2
      following = GeometryTerm (d + 1) body rest
   in GeometryFixed
        (d + 1)
        2
        ( case pattern of
            XDefaultPattern value -> geometryOptionalName child value following
            XConstructorPattern tag names ->
              GeometryText child tag (geometryList geometryOptionalName child names following)
        )

geometryBinding d (name, ty, body) rest =
  let next = d + 1
   in GeometryFixed
        d
        1
        (GeometryName next name (GeometryTypes [Edit.TypeAt next ty] (GeometryTerm next body rest)))

geometryField d field rest =
  let next = d + 1
      sub f more = GeometryRows next (\level -> geometryField level f more)
   in GeometryFixed
        d
        1
        ( case field of
            Parameter name -> GeometryText next name rest
            Function a b -> sub a (sub b rest)
            Application a b -> sub a (sub b rest)
            Applied name fields -> GeometryText next name (geometryList geometryField next fields rest)
            Quantified name k body -> GeometryText next name (GeometryTypes [Edit.KindAt next k] (sub body rest))
        )

geometryData d declaration rest =
  let next = d + 1
      constructor level (ConstructorDecl tag fields) tail =
        GeometryFixed level 1 (GeometryText (level + 1) tag (geometryList geometryField (level + 1) fields tail))
      parameter level (name, kind) tail =
        GeometryFixed level 1 (GeometryText (level + 1) name (GeometryTypes [Edit.KindAt (level + 1) kind] tail))
      constructors cs = geometryList constructor next cs rest
   in GeometryFixed
        d
        1
        ( case declaration of
            DataDecl name vs cs -> GeometryText next name (geometryList GeometryText next vs (constructors cs))
            DataDeclK name vs cs -> GeometryText next name (geometryList parameter next vs (constructors cs))
        )

geometryProjection d rows selected rest =
  let end = GeometryName d selected rest
      raw level (name, _, result) tail =
        let next = level + 1
            optional = case result of
              Nothing -> GeometryFixed next 1 tail
              Just _ -> GeometryFixed (next + 2) 3 tail
         in GeometryFixed level 1 (GeometryName next name (GeometryFixed (next + 1) 2 optional))
      -- Collect backwards so a wide projection never retains one return
      -- frame per column. The final row alone omits the result identity.
      columns pending hints ids = case pending of
        [(XName name hint, XTyVar a, Nothing)] -> Just (reverse (hint : hints), reverse (a : name : ids))
        (XName name hint, XTyVar a, Just (XTyVar r)) : more ->
          let hs = hint : hints; ns = r : a : name : ids
           in seq hs (seq ns (columns more hs ns))
        _ -> Nothing
   in case columns rows [] [] of
        Nothing -> geometryList raw d rows end
        Just (hints, ids) -> case (Structure.packedColumn id hints, Structure.packedIntegers ids) of
          (Just labels, Just integers) -> GeometryText d labels (GeometryText d integers end)
          _ -> geometryList GeometryText d hints (geometryList (\level _ tail -> GeometryFixed level 1 tail) d ids end)

-- Mirror instantiationColumns' choice of tag 93 or 95. The packed form
-- charges one occurrence per distinct head and three UTF-8 strings.
geometryOperands d rows rest =
  let pack pending heads count tags codes literals = case pending of
        [] -> do
          types <- Structure.packedColumn id (reverse tags)
          indices <- Structure.packedIntegers (reverse codes)
          let arguments = Separate.pack (map showInt (reverse literals))
          if stringUtf8Length arguments > 65536
            then Nothing
            else
              Just
                ( geometryList
                    GeometryTerm
                    d
                    (map snd (reverse heads))
                    (GeometryText d types (GeometryText d indices (GeometryText d arguments rest)))
                )
        (tag, result, arg) : more ->
          let (head, literal) = case arg of XApp fn (XIntTerm i) -> (fn, Just i); _ -> (arg, Nothing)
              emit index known size =
                let code = index * 4 + (if result then 2 else 0)
                 in case literal of
                      Nothing -> pack more known size (tag : tags) (code : codes) literals
                      Just i -> pack more known size (tag : tags) ((code + 1) : codes) (i : literals)
           in case find (\(_, term) -> Structure.equalPackedHead 4 head term) heads of
                Just (index, _) -> emit index heads count
                Nothing ->
                  if count < 16 && Structure.equalPackedHead 4 head head
                    then emit count ((count, head) : heads) (count + 1)
                    else Nothing
      raw level (tag, _, arg) tail =
        GeometryFixed
          level
          1
          (GeometryText (level + 1) tag (GeometryFixed (level + 1) 1 (GeometryTerm (level + 1) arg tail)))
      size = length rows
   in case if size < 16 || size > 4096 then Nothing else pack rows [] 0 [] [] [] of
        Just packed -> packed
        Nothing -> geometryList raw d rows rest

finalGeometryUsing spines stored chargeText maxDepth roots =
  finalGeometryWalk spines stored chargeText maxDepth (GeometryRoots roots)

-- A positive height also proves that this entire bounded, already-visited
-- head is in the comparison grammar. Variable IDs are scalar nodes with
-- no geometry cost or demand. Exact hints and constructor names determine
-- the UTF-8 and scalar charges. Preserve every Then boundary.
geometryHeadHeight term =
  let pair a b = if a <= 0 || b <= 0 then 0 else 1 + max a b
      proof value = case value of
        XThen a b -> pair (proof a) (proof b)
        XInner (XBottom (XCon _ [])) -> 4
        XElim -> 1
        _ -> 0
      visit value = case value of
        XApp a b -> pair (visit a) (visit b)
        XTypeApp a p -> pair (visit a) (proof p)
        XVarTerm _ -> 3
        _ -> 0
   in visit term

sameGeometryHead first other =
  let proof a b = case a of
        XThen p q -> case b of XThen x y -> proof p x && proof q y; _ -> False
        XInner (XBottom (XCon name _)) -> case b of
          XInner (XBottom (XCon label args)) -> eqString name label && null args
          _ -> False
        XElim -> case b of XElim -> True; _ -> False
        _ -> False
      visit a b = case a of
        XApp f x -> case b of XApp g y -> visit f g && visit x y; _ -> False
        XTypeApp f p -> case b of XTypeApp g q -> visit f g && proof p q; _ -> False
        XVarTerm (XName _ hint) -> case b of
          XVarTerm (XName _ label) -> eqString hint label
          _ -> False
        _ -> False
   in visit first other

-- Only the checked tree entry point supplies the additive UTF-8 charge
-- that can be replayed. Ordinary wire and diagnostic callbacks run on
-- each occurrence exactly as before.
finalGeometryWalk = finalGeometryWalkUsing False

finalGeometryWalkUsing = finalGeometryScan False

data GeometryResult = Refused | Visited Int Int Bool

finalGeometryScan canonical repeatHeads spines stored chargeText maxDepth initial budget credit dirty =
  let resume pending nodes work nested = case pending of
        GeometrySiblings depth parentThen fields rest -> visit depth parentThen fields rest nodes work nested
        GeometryRoots roots -> start roots nodes work nested
        GeometryTerm depth term rest -> visitTerm depth term rest nodes work nested
        GeometryProof depth parentThen proof rest -> visitProof depth parentThen proof rest nodes work nested
        GeometryRows d open -> resume (open d) nodes work nested
        GeometryFixed high count rest ->
          if nodes < count || work < count || high < 0 || high > maxDepth
            then Refused
            else resume rest (nodes - count) (work - count) nested
        GeometryText d text rest -> pay d 1 text rest nodes work nested
        GeometryName d name rest ->
          if nodes < 3 || work < 3 || d < 0 || d >= maxDepth
            then Refused
            else case name of XName _ hint -> pay (d + 1) 3 hint rest nodes work nested
        GeometryTypes steps rest -> types steps rest nodes work nested
        GeometryOpaque saved rest -> resume rest nodes work saved
        GeometryAfterHead depth head tail beforeNodes beforeWork rest -> afterHead depth head tail beforeNodes beforeWork rest nodes work nested
      afterHead depth head tail beforeNodes beforeWork rest nodes work nested =
        let size = beforeNodes - nodes
            cost = beforeWork - work
            -- Choose the repeat height before resuming. The ordinary walk is a
            -- tail call even across a long spine of different application heads.
            height =
              if not repeatHeads || size < 8 || size > 96 || cost > 8192 || nodes <= 0 || work <= 0 || depth > maxDepth
                then 0
                else case tail of XApp _ _ -> geometryHeadHeight head; _ -> 0
            matches height level value n w =
              if size >= n || cost >= w || level < 1 || level > maxDepth || height > maxDepth - level
                then visitTerm level value rest n w nested
                else case value of
                  XApp next more ->
                    if sameGeometryHead head next
                      then
                        let nextLevel = level + 1; left = n - 1 - size; available = w - 1 - cost
                         in seq nextLevel (seq left (seq available (matches height nextLevel more left available)))
                      else visitTerm level value rest n w nested
                  _ -> visitTerm level value rest n w nested
         in if height <= 0
              then visitTerm depth tail rest nodes work nested
              else matches height depth tail nodes work
      start roots nodes work nested = case roots of
        [] -> Visited nodes work nested
        (depth, parentThen, fields) : rest -> visit depth parentThen fields (GeometryRoots rest) nodes work nested
      pay high count text rest nodes work nested =
        if nodes < count || work < count || high < 0 || high > maxDepth
          then Refused
          else case chargeText text (work - count) of
            Nothing -> Refused
            Just paid -> resume rest (nodes - count) paid nested
      types steps rest nodes work nested =
        case Edit.measureTypes chargeText maxDepth steps nodes work 0 of
          Edit.TypeLimit -> Refused
          Edit.Measured left paid _ -> resume rest left paid nested
      -- An inline child returns the same residual budget a suspended
      -- sibling would receive. No subtree is re-read at the depth cut.
      nameBudget d (XName _ hint) nodes work =
        if nodes < 3 || work < 3 || d >= maxDepth then Nothing else chargeText hint (work - 3)
      bodyAfterType d ty body rest n w nested =
        case Edit.measureType chargeText maxDepth d ty [] n w 0 of
          Edit.TypeLimit -> Refused
          Edit.Measured left paid _ -> visitTerm d body rest left paid nested
      bindings d bs body rest n w nested = case bs of
        [] -> visitTerm d body rest n w nested
        (name, ty, rhs) : more ->
          let next = d + 2
           in case nameBudget next name (n - 1) (w - 1) of
                Nothing -> Refused
                Just paid -> case bodyAfterType next ty rhs (GeometryRoots []) (n - 4) paid nested of
                  Refused -> Refused
                  Visited left available changed -> bindings d more body rest left available changed
      optional d name n w =
        if d > maxDepth || n <= 0 || w <= 0
          then Refused
          else case name of
            Nothing -> Visited (n - 1) (w - 1) False
            Just value -> case nameBudget (d + 1) value (n - 1) (w - 1) of
              Nothing -> Refused
              Just paid -> Visited (n - 4) paid False
      fieldsAt d values n w = case values of
        [] -> Visited n w False
        value : more -> case optional d value n w of
          Refused -> Refused
          Visited left paid _ -> fieldsAt d more left paid
      patternAt d pattern n w = case pattern of
        XDefaultPattern value -> optional d value n w
        XConstructorPattern tag names ->
          if d > maxDepth || n < 2 || w < 2
            then Refused
            else case chargeText tag (w - 1) of
              Just paid -> if paid < 1 then Refused else fieldsAt (d + 1) names (n - 2) (paid - 1)
              Nothing -> Refused
      alternatives d rows rest n w nested = case rows of
        [] -> resume rest n w nested
        XAlternative pattern rhs : more ->
          if d + 1 > maxDepth || n < 2 || w < 2
            then Refused
            else case patternAt (d + 2) pattern (n - 2) (w - 2) of
              Refused -> Refused
              Visited left paid _ -> case visitTerm (d + 1) rhs (GeometryRoots []) left paid nested of
                Refused -> Refused
                Visited remaining available changed -> alternatives d more rest remaining available changed
      visitTerm depth term rest nodes work nested =
        -- Every term has a child, including the scalar literals.
        if nodes <= 0 || work <= 0 || depth >= maxDepth
          then Refused
          else
            let d = depth + 1
                n = nodes - 1
                w = work - 1
                direct = depth <= Edit.directDepth
                more frame = resume frame n w nested
                arguments args left paid =
                  if d > maxDepth || left < 1 || paid < 1
                    then Refused
                    else case Edit.measureArgs chargeText maxDepth (d + 1) args [] (left - 1) (paid - 1) 0 of
                      Edit.TypeLimit -> Refused
                      Edit.Measured remaining available _ -> resume rest remaining available nested
                scalar = if d > maxDepth || n <= 0 || w <= 0 then Refused else resume rest (n - 1) (w - 1) nested
             in seq
                  nested
                  ( case term of
                      XVarTerm name -> case nameBudget d name n w of
                        Nothing -> Refused
                        Just paid -> resume rest (n - 3) paid nested
                      XLet name a b -> case nameBudget d name n w of
                        Nothing -> Refused
                        Just paid ->
                          if direct
                            then case visitTerm d a (GeometryRoots []) (n - 3) paid nested of
                              Refused -> Refused
                              Visited left available changed -> visitTerm d b rest left available changed
                            else visitTerm d a (GeometryTerm d b rest) (n - 3) paid nested
                      XAbs name ty body -> case nameBudget d name n w of
                        Nothing -> Refused
                        Just paid -> bodyAfterType d ty body rest (n - 3) paid nested
                      XTypeAbs _ ty body ->
                        if d >= maxDepth || n < 2 || w < 2
                          then Refused
                          else bodyAfterType d ty body rest (n - 2) (w - 2) nested
                      XApp a b ->
                        if direct
                          then case visitTerm d a (GeometryRoots []) n w nested of
                            Refused -> Refused
                            Visited left paid changed -> afterHead d a b n w rest left paid changed
                          else visitTerm d a (if repeatHeads then GeometryAfterHead d a b n w rest else GeometryTerm d b rest) n w nested
                      XTypeApp a p ->
                        if direct
                          then case visitTerm d a (GeometryRoots []) n w nested of
                            Refused -> Refused
                            Visited left paid changed -> visitProof d False p rest left paid changed
                          else visitTerm d a (GeometryProof d False p rest) n w nested
                      XLetRec bs b ->
                        if not direct
                          then more (geometryList geometryBinding d bs (GeometryTerm d b rest))
                          else
                            if d > maxDepth || n < 1 || w < 1
                              then Refused
                              else bindings d bs b rest (n - 1) (w - 1) nested
                      XIntTerm _ -> scalar
                      XDoubleTerm _ -> scalar
                      XBoolTerm _ -> scalar
                      XStringTerm text -> pay d 1 text rest n w nested
                      XPrimitive _ args ->
                        if d >= maxDepth || n < 2 || w < 2 then Refused else arguments args (n - 2) (w - 2)
                      XConstructor name args ->
                        if d > maxDepth || n < 1 || w < 1
                          then Refused
                          else case chargeText name (w - 1) of
                            Nothing -> Refused
                            Just paid -> arguments args (n - 1) paid
                      XCase a ty bs ->
                        if direct
                          then case visitTerm d a (GeometryRoots []) n w nested of
                            Refused -> Refused
                            Visited left paid changed -> case Edit.measureType chargeText maxDepth d ty [] left paid 0 of
                              Edit.TypeLimit -> Refused
                              Edit.Measured remaining available _ ->
                                if d > maxDepth || remaining < 1 || available < 1
                                  then Refused
                                  else alternatives (d + 1) bs rest (remaining - 1) (available - 1) changed
                          else visitTerm d a (GeometryTypes [Edit.TypeAt d ty] (geometryList geometryAlternative d bs rest)) n w nested
                      XWithData decls body -> more (geometryList geometryData d decls (GeometryTerm d body rest))
                      XProjection rows selected -> more (geometryProjection d rows selected rest)
                      XInstantiationSpine name rows ->
                        -- Compact terms are opaque to proof editing, but their
                        -- contents still count toward all admission limits.
                        more (GeometryName d name (geometryOperands d rows (if canonical then GeometryOpaque nested rest else rest)))
                  )
      visitProof depth parentThen proof rest nodes work nested =
        case Edit.scanProof False chargeText maxDepth depth proof nodes work of
          Nothing -> Refused
          Just (left, paid, Edit.Block _ level _) ->
            let changed =
                  nested
                    || ( if canonical
                           then level /= depth
                           else (parentThen && Edit.isComposition proof) || Edit.nestedComposition proof
                       )
             in seq changed (resume rest left paid changed)
      visit depth parentThen fields rest nodes work nested = case fields of
        [] -> resume rest nodes work nested
        value : more ->
          if nodes <= 0 || work <= 0 || depth > maxDepth
            then Refused
            else
              let left = nodes - 1; next = work - 1
               in case value of
                    Wire.VText text -> case chargeText text next of
                      Nothing -> Refused
                      Just available -> visit depth parentThen more rest left available nested
                    Wire.VNode tag children ->
                      if stored && tag == 86
                        then case applicationGeometryUsing spines children chargeText nodes work of
                          Just (height, size, cost) ->
                            if height > maxDepth - depth + 1
                              then Refused
                              else visit depth parentThen more rest (nodes - size) (work - cost) nested
                          Nothing -> Refused
                        else
                          if tag < 0 || tag > 2147483647
                            then Refused
                            else
                              let changed = nested || (parentThen && tag == 58)
                               in seq
                                    changed
                                    ( case children of
                                        [] -> visit depth parentThen more rest left next changed
                                        _ ->
                                          if depth == maxDepth
                                            then Refused
                                            else visit (depth + 1) (tag == 58) children (GeometrySiblings depth parentThen more rest) left next changed
                                    )
                    _ -> visit depth parentThen more rest left next nested
   in case resume initial budget credit dirty of
        Refused -> Nothing
        Visited _ _ changed -> Just changed

-- On the certified small domain the only rewriting operation is still the
-- same depth-aware XThen forest. Atom heights and child identities are local
-- to each computation; header, datatype and unrelated term nodes cannot
-- affect any join. Reuse the original tree wherever the forest was unchanged.
data FinalSourcePlan = AlreadyNormal | LocalProofs | FullPlan Wire.GraphPlan

nestedComposition = Edit.nestedComposition

rewriteProof :: XComputation -> Either String (Maybe XComputation)
rewriteProof computation =
  if not (nestedComposition computation)
    then Right Nothing
    else do
      graph <- Wire.planGraph Wire.defaultLimits [Structure.toXComputation computation]
      root <- case Wire.graphRoots graph of
        [identity] -> Right identity
        _ -> Left "source finalization computation root mismatch"
      result <-
        finalSyntaxRun
          graph
          [FinalVisit root (FinalComputation computation)]
          []
          (FinalSyntaxState M.empty M.empty 0 0 0)
      if finalSyntaxUnchanged root result then Right Nothing else mapEither Just (finalSyntaxComputation result)

combineEdits = Edit.combineEdits

-- A checked term may reach the full wire depth. Return each child edit
-- to the loop before resuming its parent, including unchanged children.
-- Only noncanonical computations require a replacement.
data ProofEdit
  = VisitProofs XTerm (Maybe XTerm -> ProofEdit)
  | ReturnProofs (Maybe XTerm) (Maybe XTerm -> ProofEdit)
  | FinishProofs (Either String (Maybe XTerm))

-- Direct callers receive the first error or the optional replacement.
-- The proof loop resumes the same list traversal through a continuation.
editItems edit values = editItemsFrom edit values [] False

editItemsFrom edit values acc changed =
  visitEditItems (\x done -> bindEither (edit x) done) values acc changed Right

editBinding :: (XName, XType, XTerm) -> Either String (Maybe (XName, XType, XTerm))
editBinding (n, ty, body) = mapEither (mapOptional (\t -> (n, ty, t))) (editProofs body)

editAlternative :: XAlternative -> Either String (Maybe XAlternative)
editAlternative (XAlternative pattern body) = mapEither (mapOptional (XAlternative pattern)) (editProofs body)

visitEditItems edit values acc changed done = case values of
  [] -> done (if changed then Just (reverse acc) else Nothing)
  x : xs ->
    edit
      x
      ( \replacement -> case replacement of
          Nothing -> visitEditItems edit xs (x : acc) changed done
          Just new -> visitEditItems edit xs (new : acc) True done
      )

visitEditBinding (n, ty, body) done =
  VisitProofs body (\result -> done (mapOptional (\t -> (n, ty, t)) result))

visitEditAlternative (XAlternative pattern body) done =
  VisitProofs body (\result -> done (mapOptional (XAlternative pattern) result))

editProofs = editProofsWith rewriteProof

editProofsWith rewrite term = editProofLoopWith rewrite (VisitProofs term (\result -> FinishProofs (Right result)))

editProofLoop = editProofLoopWith rewriteProof

editProofLoopWith rewrite task = case task of
  FinishProofs result -> result
  ReturnProofs result done -> seq result (editProofLoopWith rewrite (done result))
  VisitProofs term done ->
    let finish result = ReturnProofs result done
        one build a = VisitProofs a (\x -> finish (mapOptional build x))
        pair build a b = VisitProofs a (\x -> VisitProofs b (\y -> finish (combineEdits build a b x y)))
        next = case term of
          XAbs n ty b -> one (XAbs n ty) b
          XApp a b -> pair XApp a b
          XTypeAbs n ty b -> one (XTypeAbs n ty) b
          XTypeApp a phi ->
            VisitProofs
              a
              ( \x -> case rewrite phi of
                  Left why -> FinishProofs (Left why)
                  Right y -> finish (combineEdits XTypeApp a phi x y)
              )
          XLet n a b -> pair (XLet n) a b
          XLetRec bs b ->
            visitEditItems visitEditBinding bs [] False (\x -> VisitProofs b (\y -> finish (combineEdits XLetRec bs b x y)))
          XCase a ty bs ->
            VisitProofs a (\x -> visitEditItems visitEditAlternative bs [] False (\y -> finish (combineEdits (\t alts -> XCase t ty alts) a bs x y)))
          XWithData ds b -> one (XWithData ds) b
          XProjection _ _ -> finish Nothing
          XInstantiationSpine _ _ -> finish Nothing
          XVarTerm _ -> finish Nothing
          XIntTerm _ -> finish Nothing
          XDoubleTerm _ -> finish Nothing
          XBoolTerm _ -> finish Nothing
          XStringTerm _ -> finish Nothing
          XPrimitive _ _ -> finish Nothing
          XConstructor _ _ -> finish Nothing
     in editProofLoopWith rewrite next

prepareFinalSourceObject object = prepareSourceUnit (Unit.pending object)

prepareSourceUnit input = do
  let object = Unit.object input; raw = Structure.toRawUnitObject object
  plan <- case smallFinalValue raw of
    Just False -> Right AlreadyNormal
    Just True -> Right LocalProofs
    Nothing -> mapEither FullPlan (Wire.prepareGraphPlan Wire.defaultLimits [raw])
  let iface = Separate.objectInterface object; term = Separate.objectTerm object
  admitted <- Unit.admit input
  let finish = \replacement -> case replacement of
        Nothing -> Right admitted
        Just result -> do
          -- The replacement is independently bounded before checking or rendering.
          let value = Structure.toRawUnitObject (Separate.UnitObject iface result)
          _ <- case smallFinalValue value of
            Just _ -> Right ()
            Nothing -> do
              tables <- Wire.plan Wire.defaultLimits [value]
              _ <- Wire.layout Wire.defaultLimits tables
              Right ()
          proof <- Checked.check result
          ensure
            ( eqString
                (Separate.fingerprint (Pretty.prettyTerm result))
                (Separate.unitObjectFingerprint iface)
            )
            "source finalization changed object checksum"
          Right (Separate.CheckedUnitObject iface proof)
  Right
    ( admitted,
      ( case plan of
          AlreadyNormal -> Right admitted
          LocalProofs -> bindEither (editProofs term) finish
          FullPlan tables -> do
            graph <- Wire.realizeGraphPlan tables
            root <- case Wire.graphRoots graph of
              [identity] -> Right identity
              _ -> Left "source finalization graph root mismatch"
            fields <- finalSyntaxNode graph root 241
            termIdentity <- case fields of
              [_, identity] -> Right identity
              _ -> Left "source finalization object arity mismatch"
            -- Only recursive term/proof children are paired. The original declaration
            -- list and every untouched type/name/pattern/literal object stay in place.
            normalized <-
              finalSyntaxRun
                graph
                [FinalVisit termIdentity (FinalTerm term)]
                []
                (FinalSyntaxState M.empty M.empty 0 0 0)
            result <- finalSyntaxTerm normalized
            finish (if finalSyntaxUnchanged termIdentity normalized then Nothing else Just result)
      )
    )

-- Internal explicit source calling convention, paired with a checked target
-- scheme. No dictionary-arrow inspection constructs this overload list.
data SourceContract = SourceContract XType [String] Bool

contractType (SourceContract ty _ _) = ty

contractClasses (SourceContract _ classes _) = classes

contractProtected (SourceContract _ _ protected) = protected

contractTypes contracts = M.map contractType contracts

contractOverloads contracts =
  M.mapWithKey
    (\name contract -> (name, contractClasses contract))
    contracts

-- Keep this helper below CrateQuery to avoid a query/orchestrator cycle.
selectedBindings members available =
  let used =
        Set.fromList
          compareString
          (concatMap (\member -> Dependency.valueNames (Dependency.observeDeclaration member)) members)
   in M.toList (M.filterWithKey (\name _ -> Set.member compareString name used) available)

-- Provisional is never an available contract/cache hit. Source-issued labels
-- and exact candidate scope travel with its independently checked object.
data ProvisionalRoot
  = ProvisionalRoot
      String
      Separate.UnitObject
      [(String, String, String)]
      [(EvidenceRole, String)]
      Bool
      (Map String String)
      [(EvidenceRole, String, XType)]
      [String]

provisionalObject (ProvisionalRoot _ object _ _ _ _ _ _) = object

provisionalLabels (ProvisionalRoot _ _ labels _ _ _ _ _) = labels

provisionalCandidates (ProvisionalRoot _ _ _ candidates _ _ _ _) = candidates

provisionalProtected (ProvisionalRoot _ _ _ _ protected _ _ _) = protected

protectedCandidateNames contracts names =
  filter
    ( \name -> case M.lookup compareString name contracts of
        Nothing -> True
        Just contract -> contractProtected contract
    )
    names

checkedDependencyProtected :: [(String, Bool)] -> Separate.UnitObject -> Either String Bool
checkedDependencyProtected flags object = do
  let term = case Separate.objectTerm object of XWithData _ body -> body; body -> body
  let split = Separate.splitParameters term
  let parameters = fst split
  let used = Boundary.nubNames (Boundary.freeNames (snd split))
  protected <-
    traverseEither
      ( \name -> do
          parameter <- case find (\(binder, _) -> X.equalName binder name) parameters of
            Nothing -> Left "checked raw implementation has an unowned free parameter"
            Just value -> Right (fst value)
          case find (\(hint, _) -> eqString hint (X.nameHint parameter)) flags of
            Nothing -> Left "used checked predecessor lacks protection authority"
            Just entry -> Right (snd entry)
      )
      used
  Right (any (\flag -> flag) protected)

parameterProtection contracts bindings =
  map
    ( \(name, _) ->
        ( name,
          case M.lookup compareString name contracts of
            Nothing -> True
            Just contract -> contractProtected contract
        )
    )
    bindings

-- The validated lowerer derives source/selector/transitive protection;
-- callers cannot obtain eligibility merely by passing a false flag.
prepareUnsignedRoot ::
  Classes.ClassInventory ->
  Map String SourceContract ->
  String ->
  SExpr ->
  Fresh ProvisionalRoot
prepareUnsignedRoot inventory contracts name original =
  do
    freshLift
      ( ensure
          (not (M.member compareString name contracts))
          "source root also occurs in predecessor contracts"
      )
    lowered <-
      Classes.lowerUnsignedSourceRootProtected
        inventory
        (contractOverloads contracts)
        (M.map contractProtected contracts)
        name
        original
    case lowered of
      Classes.SourceRootLowering rhs labels candidates protected ->
        do
          let members = [(name, Nothing, rhs)]
          let selected = selectedBindings members (contractTypes contracts)
          let datatypes = case inventory of
                Classes.ClassInventory ds _ _ _ _ _ _ _ _ -> ds
          object <-
            freshLift
              ( Inference.compileLoweredGroup
                  name
                  [Separate.UnitInterface "SourceInputs" [] [] [] [] [] selected "parameters"]
                  datatypes
                  members
              )
          typedCandidates <-
            freshLift
              ( traverseEither
                  ( \(role, candidate) -> case M.lookup compareString candidate contracts of
                      Nothing -> Left ("definition evidence support has not been checked: " ++ candidate)
                      Just contract -> Right (role, candidate, contractType contract)
                  )
                  candidates
              )
          usedProtected <-
            freshLift
              (checkedDependencyProtected (parameterProtection contracts selected) object)
          freshPure
            ( ProvisionalRoot
                name
                object
                labels
                candidates
                (protected || usedProtected)
                (Classes.inventoryOrdinaryRegistry inventory)
                typedCandidates
                (protectedCandidateNames contracts (map snd candidates))
            )

data RootParts = RootParts [DataDecl] [(XName, XType)] XName XType XTerm

rootParts :: ProvisionalRoot -> Either String RootParts
rootParts (ProvisionalRoot name object _ _ _ _ _ _) =
  do
    let datatypes = Separate.unitData (Separate.objectInterface object)
    let term = case Separate.objectTerm object of
          XWithData _ body -> body
          body -> body
    let split = Separate.splitParameters term
    found <- case snd split of
      XLet binder rhs (XConstructor "()" []) -> Right (binder, rhs)
      _ -> Left "source root did not retain a single nonrecursive checked binding"
    case Separate.unitBindings (Separate.objectInterface object) of
      [(exported, ty)] -> do
        ensure
          (eqString exported name && eqString (X.nameHint (fst found)) name)
          "source root checked ownership mismatch"
        Right (RootParts datatypes (fst split) (fst found) ty (snd found))
      _ -> Left "source root changed binding count"

-- Direct representation map only. Unsupported target wrappers are an
-- unchanged-boundary fallback, never grounds for invented binder identities.
targetSlots ::
  [(String, String, String)] ->
  XTerm ->
  Either String (Maybe [(XName, String, String)])
targetSlots labels rhs = case labels of
  [] -> Right (Just [])
  (sourceName, className, dictionaryName) : rest -> case rhs of
    XAbs binder _ body -> do
      ensure
        (eqString (X.nameHint binder) sourceName)
        "source-issued slot does not match checked target binder"
      following <- targetSlots rest body
      Right
        ( case following of
            Nothing -> Nothing
            Just values -> Just ((binder, className, dictionaryName) : values)
        )
    _ -> Right Nothing

data FinalRoot = FinalRoot Separate.UnitObject SourceContract

finalObject (FinalRoot object _) = object

finalContract (FinalRoot _ contract) = contract

unchangedRoot :: ProvisionalRoot -> Either String FinalRoot
unchangedRoot root@(ProvisionalRoot _ object labels _ protected _ _ _) =
  do
    _ <- admitFinalSourceObject object
    parts <- rootParts root
    case parts of
      RootParts _ _ _ ty _ -> do
        finalized <- canonicalFinalSourceObject object
        Right
          ( FinalRoot
              finalized
              (SourceContract ty (map (\(_, className, _) -> className) labels) protected)
          )

-- A typed boundary adapter supplies a raw term and exact parameter list; no
-- dictionary body is duplicated here. This verifies the public target binding
-- independently of the adapter before returning the compact source contract.
-- Only ALL-ground zero-residual plans may call this first-slice constructor.
checkedCompactRoot ::
  ProvisionalRoot ->
  XType ->
  XTerm ->
  [(XName, XType)] ->
  Either String FinalRoot
checkedCompactRoot root@(ProvisionalRoot name _ _ _ protected _ _ _) ty adapter parameters =
  do
    ensure (not protected) "cannot compact a protected source boundary"
    _ <- admitFinalSourceObject (provisionalObject root)
    parts <- rootParts root
    case parts of
      RootParts datatypes _ binder _ _ -> do
        let implementation = XLet binder adapter (XConstructor "()" [])
        let payload =
              XWithData
                datatypes
                (foldr (\(n, t) body -> XAbs n t body) implementation parameters)
        checked <- Checked.check payload
        dataEnv <- Data.validateDeclarations datatypes
        bindings <-
          Separate.collectBindings
            dataEnv
            (XEnv M.empty (M.fromList X.compareName parameters))
            implementation
        ensure
          ( case bindings of
              [(actualName, actualType)] ->
                X.equalName actualName binder && Type.alphaEq actualType ty
              _ -> False
          )
          "compact root binding and checked adapter type disagree"
        let iface =
              Separate.UnitInterface
                (Separate.unitName (Separate.objectInterface (provisionalObject root)))
                []
                []
                datatypes
                []
                []
                [(name, ty)]
                (Separate.fingerprint (Pretty.prettyTerm payload))
        finalized <- canonicalFinalSourceObject (Separate.CheckedUnitObject iface checked)
        Right (FinalRoot finalized (SourceContract ty [] False))

candidateParameters ::
  [(XName, XType)] ->
  XTerm ->
  [(EvidenceRole, String, XType)] ->
  Either String [Boundary.Candidate]
candidateParameters parameters term candidates =
  let -- An unused ambient parameter can still be present in the checked scope.
      latest =
        foldlStrict
          (\n (ref, _) -> max n (X.nameId ref))
          (Separate.maximumTermIdentity 0 term)
          parameters
   in traverseEither
        ( \(ordinal, (role, name, ty)) -> do
            binder <- case find (\(n, _) -> eqString (X.nameHint n) name) parameters of
              Just (n, _) -> Right n
              Nothing -> do
                let offset = ordinal + 1
                ensure (latest <= 9223372036854775807 - offset) "evidence identity supply exhausted"
                Right (XName (latest + offset) name)
            Right (Boundary.Candidate role binder ty)
        )
        (zip (range 0 (length candidates - 1)) candidates)

finishUnsignedRoot :: ProvisionalRoot -> Either String FinalRoot
finishUnsignedRoot root@(ProvisionalRoot rootName object labels roles protected registry typedCandidates protectedCandidates) = do
  _ <- admitFinalSourceObject object
  if protected
    then unchangedRoot root
    else do
      parts <- rootParts root
      case parts of
        RootParts datatypes parameters binder ty rhs -> do
          slots <- targetSlots labels rhs
          case slots of
            Nothing -> unchangedRoot root
            Just mapped -> do
              authorized <- candidateParameters parameters (Separate.objectTerm object) typedCandidates
              let boundary =
                    Boundary.Boundary
                      0
                      Boundary.UnsignedRoot
                      False
                      0
                      (map (\(n, _, _) -> n) mapped)
              let obligations =
                    map
                      ( \(ordinal, (n, className, dictionaryName)) ->
                          Boundary.Slot 0 ordinal n (Boundary.GeneratedOrdinary className dictionaryName) 0
                      )
                      (zip (range 0 (length mapped - 1)) mapped)
              plan <-
                Boundary.adaptOpen
                  registry
                  datatypes
                  boundary
                  obligations
                  parameters
                  [Boundary.EvidenceScope 0 authorized]
                  ty
                  rhs
              if any
                (\support -> elem eqString (X.nameHint support) protectedCandidates)
                (Boundary.openProofSupports plan)
                then
                  unchangedRoot
                    ( ProvisionalRoot
                        rootName
                        object
                        labels
                        roles
                        True
                        registry
                        typedCandidates
                        protectedCandidates
                    )
                else
                  if Boundary.openChanged plan
                    then do
                      ensure
                        (null (Boundary.openResidualOrdinals plan))
                        "partial evidence contraction is outside source boundary policy"
                      checkedCompactRoot
                        root
                        (Boundary.openNewType plan)
                        (Boundary.openRawAdapter plan)
                        (Boundary.openRequiredParameters plan)
                    else unchangedRoot root

compileUnsignedRoot ::
  Classes.ClassInventory ->
  Map String SourceContract ->
  String ->
  SExpr ->
  Fresh FinalRoot
compileUnsignedRoot inventory contracts name rhs = do
  provisional <- prepareUnsignedRoot inventory contracts name rhs
  freshLift (finishUnsignedRoot provisional)

-- Source planning retains original annotations/ownership until after routing.
-- The legacy recipe is lazy and is used only by the explicit whole-path
-- fallback or compatibility diagnostics, never to prepare source queries.
data PlanInput = NamedInput [(String, Maybe SAnnotation, SExpr)] | ResolvedInput Dependency.BoundValues

data PlannedBinding
  = PlannedSource Int (Maybe SAnnotation) (R.Expr Declaration)
  | PlannedSupport Int (Maybe SAnnotation) SExpr
  | ProjectedSource Int (Maybe SAnnotation) (R.Expr Declaration) SExpr

data PlanGraph
  = NamedPlan
      [(String, Maybe SAnnotation, SExpr)]
      [(String, Maybe SAnnotation, SExpr)]
      [[String]]
  | IndexedPlan
      Dependency.Symbols
      (V.IndexVec Declaration PlannedBinding)
      [V.Index Declaration]
      [V.Index Declaration]
      [[(V.Index Declaration, Bool)]]

data PlanFallback = MixedDeclarations [String] [String] | CopiedDeclaration String

data PlanRoute a = SourceRoute a | LoweredRoute [PlanFallback]

routePlan route = case route of SourceRoute plan -> Just plan; LoweredRoute _ -> Nothing

mapRoute f route = case route of
  SourceRoute graph -> SourceRoute (f graph)
  LoweredRoute reasons -> LoweredRoute reasons

-- Preserve the planner's short-circuiting. Member names are diagnostic data
-- and are projected only if a caller inspects the fallback.
classifyPlan mixed describe groups copied name members graph =
  if any mixed groups || any copied members
    then
      LoweredRoute
        (append (map describe (filter mixed groups)) (map (compose CopiedDeclaration name) (filter copied members)))
    else SourceRoute graph

data SourcePlan
  = SourcePlan
      Classes.ClassInventory
      PlanGraph
      Int
      (Set String)
      (Map String SType)
      [(String, SInstanceDecl)]
      (Map String Bool)

planInventory (SourcePlan inventory _ _ _ _ _ _) = inventory

planGraph (SourcePlan _ graph _ _ _ _ _) = graph

-- The inventory and persisted query envelopes consume named syntax. Select
-- by ID first, projecting only the rows demanded by that consumer.
namedBinding symbols = projectBinding (Dependency.symbolName symbols)

projectBinding = projectBindingWith (\name _ -> R.namedExpr name)

indexedBinding symbols = indexedBindingWith (Dependency.symbolName symbols)

indexedBindingWith = projectBindingWith R.indexedMember

projectBindingWith project name rows i =
  let source ordinal annotation rhs = (ordinal, (name i, annotation, project name annotation rhs))
   in case V.at rows i of
        PlannedSource ordinal annotation rhs -> source ordinal annotation rhs
        ProjectedSource ordinal annotation rhs _ -> source ordinal annotation rhs
        PlannedSupport ordinal annotation rhs -> (ordinal, (name i, annotation, rhs))

-- Reuse the inventory view only for its verified symbol-name prefix.
-- Explicit display projections still select names from the resolved term.
planIndexedBinding symbols rows i = case V.at rows i of
  ProjectedSource ordinal annotation _ rhs -> (ordinal, (Dependency.symbolName symbols i, annotation, rhs))
  _ -> indexedBinding symbols rows i

plannedReferences row = case row of
  PlannedSource _ _ rhs -> Just (R.references rhs)
  ProjectedSource _ _ rhs _ -> Just (R.references rhs)
  PlannedSupport _ _ _ -> Nothing

planSources plan = case planGraph plan of
  NamedPlan sources _ _ -> sources
  IndexedPlan symbols rows ids _ _ -> map (compose snd (namedBinding symbols rows)) ids

planSourceInputs plan = case planGraph plan of
  NamedPlan sources _ _ -> sources
  IndexedPlan symbols rows ids _ _ -> map (compose snd (planIndexedBinding symbols rows)) ids

planSupports plan = case planGraph plan of
  NamedPlan _ supports _ -> supports
  IndexedPlan symbols rows _ ids _ -> map (compose snd (namedBinding symbols rows)) ids

planGroups plan = case planGraph plan of
  NamedPlan _ _ groups -> groups
  IndexedPlan symbols _ _ _ groups -> map (map (compose (Dependency.symbolName symbols) fst)) groups

planData plan = case planInventory plan of
  Classes.ClassInventory ds _ _ _ _ _ _ _ _ -> ds

planNames plan = case planInventory plan of
  Classes.ClassInventory _ _ _ _ _ _ _ names _ -> names

planNewtypes plan = Classes.inventoryNewtypes (planInventory plan)

sourceName (name, _, _) = name

sourceRhs (_, _, rhs) = rhs

isCopied :: SExpr -> Bool
isCopied (SSourceDefinition _) = True
isCopied (SCallSite _ _ body) = isCopied body
isCopied (SAnn body _) = isCopied body
isCopied (SSignature body _) = isCopied body
isCopied (SChecked _ body) = isCopied body
isCopied _ = False

prepareSourcePlan ::
  Map String SType ->
  [DataDecl] ->
  [SClassDecl] ->
  [(String, SInstanceDecl)] ->
  Map String IntSet ->
  [IntSet] ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String (Maybe SourcePlan)
prepareSourcePlan externals datatypes classes instances valueScopes instanceScopes members = do
  closed <- traverseEither (\(name, inst) -> mapEither (name,) (Separate.closeInstance members inst)) instances
  mapEither (compose routePlan fst) (sourcePlanWith (NamedInput members) externals datatypes classes instances closed (Dependency.NamedScopes valueScopes) instanceScopes)

prepareResolvedSourcePlan bindings externals ds cs instances closed scopes visibility =
  mapEither (first routePlan) (sourcePlanWith (ResolvedInput bindings) externals ds cs instances closed scopes visibility)

sourcePlanWith input externals datatypes classes instances closedInstances valueScopes instanceScopes = do
  let parts = sourcePlanParts input
  body <- fst parts
  sourcePlanFromBody M.empty body (snd parts) externals datatypes classes instances closedInstances valueScopes instanceScopes

sourcePlanParts input = case input of
  NamedInput members -> (Surface.bindValues members (SConstructor "()"), \_ supports methods targets -> namedPlan members supports methods (Dependency.namedScopes targets))
  ResolvedInput bindings -> resolvedPlanParts indexedRoute (Dependency.checkedSourceEdges bindings)

-- Crate preparation closes inherited and local instance methods before
-- building this graph. Their source calls carry a defining-scope recipe.
filePlanParts bindings = fileEdgePlanParts (Dependency.checkedSourceEdges bindings)

fileEdgePlanParts = resolvedPlanParts (\graph _ -> graph)

resolvedPlanParts
  select
  edges@( Dependency.SourceEdges
            bindings@(Dependency.BoundValues base _)
            _
            (Dependency.DeclarationGraph _ sourceIds _)
          ) =
    let sourceGroups = Surface.sourceBindingGroups edges
        indexed = Surface.projectedBindings Surface.indexedValue bindings
        row ordinal (Dependency.Bound i annotation rhs) = (i, ProjectedSource ordinal annotation rhs (sourceRhs (V.at indexed i)))
        graph inventory supports _ _ = case Classes.inventoryDeclarations inventory of
          Nothing -> Left "resolved source inventory lacks generated declaration slots"
          Just generation ->
            let target = Dependency.generatedSymbols generation
                original = Dependency.symbolNodes base
                compatible =
                  V.count original
                    <= V.count (Dependency.symbolNodes target)
                    && all (\i -> eqString (V.at original i) (Dependency.symbolName target i)) (V.indices original)
                sourceRow = if compatible then row else plannedSourceRow
                -- Imported candidates remain visible to evidence selection. Only
                -- active declarations can be neighbours in this crate's graph.
                active = IS.fromList (map V.toInt (append sourceIds (Dependency.generatedSlots generation)))
                activeTarget (_, i) = if IS.member (V.toInt i) active then Just i else Nothing
                targetScopes = Dependency.mapScopes (mapMaybe activeTarget) (Classes.inventoryCandidateScopes inventory)
                targets i = fromMaybe [] (Dependency.scopeAt targetScopes i)
                sameEdges = compatible && null supports && Dependency.preservesSourceEdges edges generation targets
                dependencies =
                  if sameEdges
                    then mapEither (\groups -> ((target, groups), IS.empty)) sourceGroups
                    else Dependency.resolvedSupportDependenciesWith (Classes.deferredEdges inventory) edges generation supports targets
             in indexedPlanWithGroups select sourceRow bindings generation supports dependencies
        body = do groups <- sourceGroups; Surface.bindResolvedGroups SDeclScope (V.at indexed) (SConstructor "()") groups
     in (body, graph)

filePlanFromBody = buildPlanFromBody (\_ _ _ _ plan graph -> plan graph)

filePlanFromBodyWithNewtypes newtypes = buildPlanFromBodyWithNewtypes newtypes (\_ _ _ _ plan graph -> plan graph)

moduleFilePlan newtypes = buildPlanInScopes (\scope -> scope) newtypes (\_ _ _ _ plan graph -> plan graph)

moduleFilePlanWithFrontend = buildPlanFromFrontend (\scope -> scope)

filePlanFromBodyWithFrontend = buildPlanFromFrontend Classes.unrestrictedSupers

buildPlanFromFrontend scopeOf extras =
  buildPlanInScopesWithFrontend scopeOf (Modules.newtypeCtors extras) (Modules.allClassFunDeps extras) (Classes.SourceInstances (Modules.localInstanceUndecidableFlags extras)) (\_ _ _ _ plan graph -> plan graph)

sourcePlanFromBody = sourcePlanFromBodyWithNewtypes Set.empty

sourcePlanFromBodyWithNewtypes newtypes conventions body makeGraph externals datatypes classes instances closedInstances =
  let finish surface inventory count used plan graph =
        let generation = Classes.inventoryDeclarations inventory
            lowered =
              if Classes.plainSeparateBody conventions externals classes closedInstances surface
                then Right (Classes.finishPlainSeparate datatypes externals generation surface)
                else mapEither (\(result, _, _) -> result) (runFreshState (Classes.finishClassesBody inventory surface) count used)
            legacy = do result <- lowered; Inference.collectLoweredDeclarations externals generation result
         in (mapRoute plan graph, legacy)
   in buildPlanFromBodyWithNewtypes newtypes finish conventions body makeGraph externals datatypes classes instances closedInstances

buildPlanFromBody = buildPlanFromBodyWithNewtypes Set.empty

buildPlanFromBodyWithNewtypes = buildPlanInScopes Classes.unrestrictedSupers

buildPlanInScopes scopeOf newtypes = buildPlanInScopesWithFrontend scopeOf newtypes M.empty Classes.StrictInstances

buildPlanWithFrontend = buildPlanInScopesWithFrontend Classes.unrestrictedSupers

buildPlanInScopesWithFrontend scopeOf newtypes deps flags finish conventions body makeGraph externals datatypes classes instances closedInstances valueScopes instanceScopes = do
  prepared <-
    Classes.withClassFrontendBy
      scopeOf
      deps
      flags
      newtypes
      conventions
      externals
      (map fst closedInstances)
      valueScopes
      instanceScopes
      (SClassProgram datatypes classes (map snd closedInstances) body)
      (\surface inventory -> Fresh (\count used -> Right ((surface, inventory, count, used), count, used)))
  case prepared of
    (surface, inventory, count, used) -> do
      graph <- case inventory of
        Classes.ClassInventory _ _ _ scopes _ methods definitions _ _ ->
          let supports = map (\(name, annotation, rhs) -> (name, Just annotation, rhs)) (Classes.supportDefinitions definitions)
              targets = Dependency.mapScopes (map snd) scopes
           in makeGraph inventory supports methods targets
      Right (finish surface inventory count used (\g -> SourcePlan inventory g count used externals instances M.empty) graph)

namedPlan members supports methods scopes = do
  let allMembers = append supports members
      sourceNames = Set.fromList compareString (map sourceName members)
      supportNames = Set.fromList compareString (map sourceName supports)
      sourceEdges member =
        let name = sourceName member
            refs = Dependency.valueNames (Dependency.observeDeclaration member)
            target ref = case M.lookup compareString ref methods of Nothing -> ref; Just (n, _) -> n
         in (name, append (map target refs) (M.findWithDefault compareString [] name scopes))
      groups = Dependency.components (append (Dependency.declarationEdges supports) (map sourceEdges members))
      mixed names =
        any (\n -> Set.member compareString n sourceNames) names
          && any (\n -> Set.member compareString n supportNames) names
  ensure
    (length allMembers == Set.size (Set.fromList compareString (map sourceName allMembers)))
    "duplicate source/support binding"
  let describe names =
        MixedDeclarations
          (filter (\n -> Set.member compareString n sourceNames) names)
          (filter (\n -> Set.member compareString n supportNames) names)
  Right (classifyPlan mixed describe groups (compose isCopied sourceRhs) sourceName members (NamedPlan members supports groups))

indexedPlan bindings supports methods scopes = indexedPlanInScopes bindings supports methods (Dependency.NamedScopes scopes)

indexedPlanInScopes bindings@(Dependency.BoundValues base members) supports methods scopes =
  let generation =
        Dependency.generatedTable
          base
          (map Dependency.boundId members)
          (map sourceName supports)
          []
          methods
      targets i =
        mapMaybe
          (Dependency.generatedNameId generation)
          ( fromMaybe
              []
              ( case scopes of
                  Dependency.NamedScopes values -> M.lookup compareString (Dependency.symbolName base i) values
                  Dependency.IndexedScopes _ _ _ _ _ -> Dependency.scopeAt scopes i
              )
          )
   in mapEither routePlan (indexedPlanWith bindings generation supports targets)

plannedSourceRow ordinal (Dependency.Bound i annotation rhs) = (i, PlannedSource ordinal annotation rhs)

indexedPlanWith = indexedPlanUsing plannedSourceRow

indexedPlanUsing sourceRow bindings = indexedPlanFrom sourceRow (Dependency.checkedSourceEdges bindings)

indexedPlanFrom sourceRow edges@(Dependency.SourceEdges bindings _ _) generation supports targets =
  indexedPlanWithGroups
    indexedRoute
    sourceRow
    bindings
    generation
    supports
    (Dependency.resolvedSupportDependencies edges generation supports targets)

indexedRoute graph reasons = if null reasons then SourceRoute graph else LoweredRoute reasons

indexedPlanWithGroups select sourceRow (Dependency.BoundValues base members) generation supports dependencies = do
  ((symbols, groups), supportReads) <- dependencies
  let baseCount = V.count (Dependency.symbolNodes base)
      count = V.count (Dependency.symbolNodes symbols)
      sources = map Dependency.boundId members
      generated = Dependency.generatedSlots generation
      source i = V.toInt i < baseCount
      -- Groups are in lexical SCC order. Each input's ordinal recovers
      -- its original declaration order when preparing a multi-member SCC.
      mixed group = any (compose source fst) group && any (compose (compose not source) fst) group
      supportRow i (_, annotation, rhs) = (i, PlannedSupport (V.toInt i - baseCount) annotation rhs)
      entries = append (mapIndexed sourceRow members) (zipWith supportRow generated supports)
      rows =
        runST
          ( stBind
              (V.filled count (panic "inactive source plan slot"))
              ( \table ->
                  stBind (ST.map_ (\(i, row) -> V.set table i row) entries) (\_ -> V.freeze table)
              )
          )
      -- Ordinary calls share the demand plan. A generated reference to
      -- an unsigned peer needs its own retained defining-scope recipe.
      eligible i annotation = declaresConvention annotation || not (IS.member (V.toInt i) supportReads)
      supported i = case V.at rows i of
        PlannedSource _ annotation _ -> eligible i annotation
        ProjectedSource _ annotation _ _ -> eligible i annotation
        _ -> True
      unresolved group = mixed group && not (all (compose supported fst) group)
  let name = Dependency.symbolName symbols
      describe group = case partition source (map fst group) of
        (ordinary, support) -> MixedDeclarations (map name ordinary) (map name support)
  Right (select (IndexedPlan symbols rows sources generated groups) (map describe (filter unresolved groups)))

declaresConvention annotation = case annotation of
  Just (SAnnotation [] _) -> True
  _ -> False

initializeProtection :: SourcePlan -> Map String Bool -> Either String SourcePlan
initializeProtection plan = initializeProtectionWithInputs (planSourceInputs plan) plan

initializeProtectionWithInputs inputs plan =
  initializeProtectionFrom (map (\(n, ann, rhs) -> (n, ann, Classes.lowerSourceRhs (planInventory plan) rhs)) inputs) plan

initializeProtectionFrom inputs (SourcePlan inventory graph count used externals instances _) imported = do
  let sourceRefs = case graph of
        NamedPlan _ _ _ -> Nothing
        IndexedPlan _ rows _ _ _ -> Just (\i -> fromMaybe [] (plannedReferences (V.at rows i)))
  flags <- Classes.inventoryProtectionFrom sourceRefs inventory imported instances inputs
  Right (SourcePlan inventory graph count used externals instances flags)

initialContracts ::
  SourcePlan ->
  Map String XType ->
  Map String Bool ->
  Either String (Map String SourceContract)
initialContracts (SourcePlan inventory _ _ _ externals _ _) types protected =
  mapEither
    (M.fromList compareString)
    ( traverseEither
        ( \(name, ty) -> do
            source <- case M.lookup compareString name externals of
              Nothing -> Left ("source dependency lacks an import contract: " ++ name)
              Just value -> Right value
            let classes = Classes.inventoryImportedClasses inventory name source
            Right
              ( name,
                SourceContract
                  ty
                  classes
                  (M.findWithDefault compareString True name protected || Classes.managedType source || elem eqString Classes.callStackPredicate classes)
              )
        )
        (M.toList types)
    )

-- Resolved IDs survive preparation. The name index is used only to admit
-- named lowering output, interface inventories and checked xMLF binders.
-- Locals override inactive imports, even when both print the same spelling.
data DeclOrigin = NamedOrigin | LoweredOrigin | ResolvedOrigin Classes.ClassInventory

data DeclScope
  = DeclScope
      Dependency.Symbols
      (Map String (V.Index Declaration))
      (Map String (V.Index Declaration))
      (Set String)
      DeclOrigin

usesIndexedTerms (DeclScope _ _ _ _ NamedOrigin) = False
usesIndexedTerms _ = True

compareDecl left right = compareInt (V.toInt left) (V.toInt right)

declSymbols (DeclScope symbols _ _ _ _) = symbols

declStable scope = Dependency.symbolKey (declSymbols scope)

-- Distinct global entities may share a presentation spelling. Only in that
-- case pass their defining key into the named lowering/fragment adapter.
declName scope@(DeclScope symbols _ _ ambiguous _) i =
  let n = Dependency.symbolName symbols i
   in if Set.member compareString n ambiguous then declStable scope i else n

lookupDecl (DeclScope _ names keys _ _) name = case M.lookup compareString name keys of
  Just i -> Just i
  Nothing -> M.lookup compareString name names

requireDecl scope name = case lookupDecl scope name of
  Just i -> Right i
  Nothing -> Left ("missing declaration slot: " ++ name)

declarationScope base localIds localNames imported =
  let known = Dependency.symbolKeyIndex base
      extra =
        filter
          (\name -> not (M.member compareString name known))
          (Set.toList (Set.fromList compareString (append localNames imported)))
      symbols = Dependency.extendSymbols base extra
      all =
        M.fromList
          compareString
          ( map
              (\i -> (Dependency.symbolName symbols i, i))
              (V.indices (Dependency.symbolNodes symbols))
          )
      locals = M.fromList compareString (map (\i -> (Dependency.symbolName symbols i, i)) localIds)
      counts = M.fromListWith compareString addInt (map (\name -> (name, 1)) (V.toList (Dependency.symbolNodes symbols)))
      ambiguous = Set.fromList compareString (M.keys (M.filterWithKey (\_ n -> n > 1) counts))
   in DeclScope symbols (M.union compareString locals all) (Dependency.symbolKeyIndex symbols) ambiguous NamedOrigin

planScope plan imported = case planGraph plan of
  IndexedPlan symbols _ source support _ -> case declarationScope symbols (append source support) [] imported of
    DeclScope table names keys ambiguous _ -> case Classes.inventoryDeclarations (planInventory plan) of
      Nothing -> DeclScope table names keys ambiguous NamedOrigin
      Just (Dependency.GeneratedTable _ _ active _ _) ->
        DeclScope table (M.union compareString active names) keys ambiguous (ResolvedOrigin (planInventory plan))
  NamedPlan members support _ ->
    let names = map sourceName (append members support)
        base = Dependency.symbols (map (\name -> (name, False)) names)
     in declarationScope base (V.indices (Dependency.symbolNodes base)) [] imported

loweredScope generation owners = case generation of
  Dependency.GeneratedTable symbols _ active _ _ ->
    case declarationScope symbols owners [] [] of
      DeclScope table names keys ambiguous _ ->
        DeclScope table (M.union compareString active names) keys ambiguous LoweredOrigin

-- Persistent slot-keyed updates publish a completed SCC atomically. Named
-- contracts are a compatibility view for class lowering and public callers.
-- An owned source plan also carries its initial Fresh reservation plus the
-- keys of all current contracts. Local binders and method targets stay in
-- the reservation of the individual group that uses them.
data CheckedContracts
  = CheckedContracts
      DeclScope
      (Map (V.Index Declaration) SourceContract)
      (Map String SourceContract)
      (Maybe (Set String))
  | TrialChecked CheckedContracts
  | GroundDispatchChecked CheckedContracts
  | LocalEvidenceChecked CheckedContracts

checkedScope (TrialChecked c) = checkedScope c
checkedScope (GroundDispatchChecked c) = checkedScope c
checkedScope (LocalEvidenceChecked c) = checkedScope c
checkedScope (CheckedContracts scope _ _ _) = scope

checkedNamed (TrialChecked c) = checkedNamed c
checkedNamed (GroundDispatchChecked c) = checkedNamed c
checkedNamed (LocalEvidenceChecked c) = checkedNamed c
checkedNamed (CheckedContracts _ _ contracts _) = contracts

checkedIndexed (TrialChecked c) = checkedIndexed c
checkedIndexed (GroundDispatchChecked c) = checkedIndexed c
checkedIndexed (LocalEvidenceChecked c) = checkedIndexed c
checkedIndexed (CheckedContracts _ contracts _ _) = contracts

checkedReservation (TrialChecked c) = checkedReservation c
checkedReservation (GroundDispatchChecked c) = checkedReservation c
checkedReservation (LocalEvidenceChecked c) = checkedReservation c
checkedReservation (CheckedContracts _ _ _ reserved) = reserved

contractSymbols = compose declSymbols checkedScope

checkedBinding (TrialChecked c) i = checkedBinding c i
checkedBinding (GroundDispatchChecked c) i = checkedBinding c i
checkedBinding (LocalEvidenceChecked c) i = checkedBinding c i
checkedBinding (CheckedContracts scope byId _ _) i = case M.lookup compareDecl i byId of
  Just value -> Right value
  Nothing -> Left ("query dependency is not available: " ++ Dependency.symbolDisplay (declSymbols scope) i)

installContracts = installContractsReserving Nothing

installContractsReserving reserved scope named = do
  entries <-
    traverseEither
      ( \(name, contract) ->
          mapEither (\i -> (i, contract)) (requireDecl scope name)
      )
      (M.toList named)
  Right
    ( CheckedContracts
        scope
        (M.fromList compareDecl entries)
        named
        (mapOptional (reserveContractKeys named) reserved)
    )

publishContracts (TrialChecked c) entries = publishContracts c entries
publishContracts (GroundDispatchChecked c) entries = publishContracts c entries
publishContracts (LocalEvidenceChecked c) entries = publishContracts c entries
publishContracts (CheckedContracts scope byId named reserved) entries =
  let decoded = map (\(i, c) -> (declName scope i, c)) entries
      reserve = \initial ->
        foldlStrict
          (\used (name, _) -> Set.insert compareString name used)
          initial
          decoded
   in CheckedContracts
        scope
        (foldlStrict (\m (i, c) -> M.insert compareDecl i c m) byId entries)
        (foldlStrict (\m (name, c) -> M.insert compareString name c m) named decoded)
        (mapOptional reserve reserved)

data GroupSlots
  = GroupSlots
      DeclScope
      [V.Index Declaration]
      [V.Index Declaration]
      [V.Index Declaration]

slotScope (GroupSlots scope _ _ _) = scope

memberIds (GroupSlots _ members _ _) = members

parameterIds (GroupSlots _ _ parameters _) = parameters

expectedParameters slots prepared =
  zipWith
    (\i (name, ty) -> (i, name, ty))
    (parameterIds slots)
    (groupBindings prepared)

candidateIds (GroupSlots _ _ _ candidates) = candidates

-- Lowered terms may introduce selector and dictionary uses. Admit these
-- against the current declaration table; a recognized but unfinished read
-- is an error, including a forward edge to a later SCC.
declarationRef scope ref = case ref of
  DeclRef i _ -> Just i
  LexicalRef n -> lookupDecl scope n
  LocalRef _ -> Nothing

declarationRefs scope = mapMaybe (declarationRef scope)

-- Visit accepted slots in encounter order, retaining the consumer's
-- accumulator across names that do not identify a declaration.
foldDeclarationRefs scope take =
  let visit acc refs = case refs of
        [] -> acc
        ref : rest -> case declarationRef scope ref of
          Nothing -> visit acc rest
          Just i -> let next = take acc i in seq next (visit next rest)
   in visit

expressionDeclarations scope body = declarationRefs scope (Dependency.valueOccurrences True False body)

selectedContractIds = selectedContractIdsWith (Dependency.valueOccurrences True False)

selectedContractIdsWith references scope owners members =
  let -- Only the current winner for each spelling can be ignored on a repeat.
      -- A distinct slot may shadow it, then the original slot may appear again.
      select state@(current, names) i =
        let slot = V.toInt i
         in if IS.member slot current
              then state
              else
                let name = declName scope i
                    replaced = case M.lookup compareString name names of
                      Nothing -> current
                      Just previous -> IS.delete (V.toInt previous) current
                    next = IS.insert slot replaced
                    entries = M.insert compareString name i names
                 in seq name (seq next (seq entries (next, entries)))
      selectMember state member =
        foldDeclarationRefs scope select state (references (sourceRhs member))
      ordered = snd (foldlStrict selectMember (IS.empty, M.empty) members)
   in filter (\i -> not (elem (\a b -> compareDecl a b == 0) i owners)) (M.elems ordered)

slotPrepared = slotPreparedWith (Dependency.valueOccurrences True False)

slotPreparedWith references checked owners (SlotPrepared _ named _) = slotPreparedWith references checked owners named
slotPreparedWith references checked owners (PreparedGroup original members _ registry specs authority _) = do
  let scope = checkedScope checked
      parameters = selectedContractIdsWith references scope owners members
      materialize i = mapEither (declName scope i,) (checkedBinding checked i)
  values <- traverseEither materialize parameters
  let resolveCandidate (role, name, _) = do
        i <- requireDecl scope name
        contract <- checkedBinding checked i
        Right (i, (role, name, contractType contract))
  (ids, activeAuthority) <- case authority of
    Nothing -> Right ([], Nothing)
    Just (RootAuthority owner labels protected candidates _) -> do
      resolved <- case (scope, owners) of
        (DeclScope _ _ _ _ (ResolvedOrigin inventory), [ownerId]) -> do
          let entries = if null labels then [] else Classes.inventoryCandidateIds inventory ownerId
          ensure (length entries == length candidates) "definition candidate inventory changed"
          traverseEither
            ( \((role, i), (expected, name, _)) -> do
                ensure
                  ( Evidence.sameRole role expected
                      && eqString (declName scope i) name
                  )
                  "definition candidate identity changed"
                contract <- checkedBinding checked i
                Right (i, (role, declName scope i, contractType contract))
            )
            (zip entries candidates)
        _ -> traverseEither resolveCandidate candidates
      flags <-
        traverseEither
          ( \(i, candidate) ->
              mapEither
                ( \c ->
                    if contractProtected c then Just (case candidate of (_, n, _) -> n) else Nothing
                )
                (checkedBinding checked i)
          )
          resolved
      Right
        ( map fst resolved,
          Just
            ( RootAuthority
                owner
                labels
                protected
                (map snd resolved)
                (mapMaybe (\x -> x) flags)
            )
        )
  (mutualIds, mutual) <- case activeAuthority of
    Just _ -> Right ([], Nothing)
    Nothing -> case (mutualEvidenceLabels registry members specs, commonMutualCandidates scope owners) of
      (Just labels, Just entries@(_ : _)) -> do
        typed <-
          traverseEither
            ( \(role, i) -> do
                c <- checkedBinding checked i
                Right (role, declName scope i, c)
            )
            entries
        let candidates = map (\(role, name, c) -> (role, name, contractType c)) typed
            protected = mapMaybe (\(_, name, c) -> if contractProtected c then Just name else Nothing) typed
        Right (map snd entries, Just (MutualEvidence labels candidates protected))
      _ -> Right ([], Nothing)
  let slots = GroupSlots scope owners parameters (append ids mutualIds)
  Right
    ( slots,
      SlotPrepared
        slots
        ( PreparedGroup
            original
            members
            (map (\(n, c) -> (n, contractType c)) values)
            registry
            specs
            activeAuthority
            (map (\(n, c) -> (n, contractProtected c)) values)
        )
        mutual
    )

-- A sealed prepared query contains raw input and all finalization authority.
-- No checked object is admitted until the existing raw cache/inference checks.
data PreparedGroup
  = PreparedGroup
      [(String, Maybe SAnnotation, SExpr)]
      [(String, Maybe SAnnotation, SExpr)]
      [(String, XType)]
      (Map String String)
      [(String, [String], Bool)]
      (Maybe RootAuthority)
      [(String, Bool)]
  | SlotPrepared GroupSlots PreparedGroup (Maybe MutualEvidence)

preparedSlots (SlotPrepared slots _ _) = Just slots
preparedSlots _ = Nothing

data RootAuthority
  = RootAuthority
      String
      [(String, String, String)]
      Bool
      [(EvidenceRole, String, XType)]
      [String]

data MutualEvidence
  = MutualEvidence
      [(String, [(String, String, String)])]
      [(EvidenceRole, String, XType)]
      [String]

groupMutualEvidence group = case group of
  SlotPrepared _ _ authority -> authority
  _ -> Nothing

-- The class planner already issued these binders in the exact evidence
-- order. Group only that prefix. This preserves every resolved value
-- occurrence, read dependency, dictionary slot and definition scope.
groupedPreparedRoot group = case group of
  SlotPrepared slots named mutual ->
    mapOptional (\compact -> SlotPrepared slots compact mutual) (groupedPreparedRoot named)
  PreparedGroup
    original@[member]
    [(name, Nothing, body)]
    bindings
    registry
    specs
    authority@(Just (RootAuthority owner labels False _ _))
    protection ->
      if not (eqString owner name && length labels >= 16 && Classes.ordinaryRecursiveSource member)
        then Nothing
        else
          mapOptional
            ( \compact ->
                PreparedGroup
                  original
                  [(name, Nothing, compact)]
                  bindings
                  registry
                  specs
                  authority
                  protection
            )
            (groupPreparedDictionaryLabels labels [] body)
  _ -> Nothing

groupPreparedDictionaryLabels labels reversed term = case (labels, term) of
  ([], _) -> Just (SBindDictionaries (reverse reversed) term)
  ((expected, _, _) : rest, SLam name Nothing body) ->
    if eqString name expected then groupPreparedDictionaryLabels rest (name : reversed) body else Nothing
  _ -> Nothing

groupOriginal (SlotPrepared _ named _) = groupOriginal named
groupOriginal (PreparedGroup original _ _ _ _ _ _) = original

groupMembers (SlotPrepared _ named _) = groupMembers named
groupMembers (PreparedGroup _ members _ _ _ _ _) = members

groupBindings (SlotPrepared _ named _) = groupBindings named
groupBindings (PreparedGroup _ _ bindings _ _ _ _) = bindings

groupRegistry (SlotPrepared _ named _) = groupRegistry named
groupRegistry (PreparedGroup _ _ _ registry _ _ _) = registry

groupContracts (SlotPrepared _ named _) = groupContracts named
groupContracts (PreparedGroup _ _ _ _ contracts _ _) = contracts

groupAuthority (SlotPrepared _ named _) = groupAuthority named
groupAuthority (PreparedGroup _ _ _ _ _ authority _) = authority

groupParameterProtection (SlotPrepared _ named _) = groupParameterProtection named
groupParameterProtection (PreparedGroup _ _ _ _ _ _ flags) = flags

groupEvidenceCandidates group = case groupAuthority group of
  Just (RootAuthority _ _ _ candidates protected) -> (candidates, protected)
  Nothing -> case groupMutualEvidence group of
    Just (MutualEvidence _ candidates protected) -> (candidates, protected)
    Nothing -> ([], [])

groupCandidateBindings group = map (\(_, name, ty) -> (name, ty)) (fst (groupEvidenceCandidates group))

-- Only the indexed source planner can issue this marker on multiple
-- outer members. The contract supplies the corresponding class identities.
mutualEvidenceLabels registry members specs =
  if length members < 2
    then Nothing
    else
      mapM
        ( \(owner, annotation, body) -> case (annotation, body) of
            (Nothing, SBindDictionaries names _) -> case find (\(name, _, _) -> eqString name owner) specs of
              Just (_, classes, False) ->
                if length names /= length classes || null names
                  then Nothing
                  else
                    mapOptional
                      (owner,)
                      ( mapM
                          ( \(spelling, cls) ->
                              mapOptional (spelling,cls,) (M.lookup compareString cls registry)
                          )
                          (zip names classes)
                      )
              _ -> Nothing
            _ -> Nothing
        )
        members

commonMutualCandidates scope owners = case (scope, owners) of
  (DeclScope _ _ _ _ (ResolvedOrigin inventory), first : rest) ->
    let entries = Classes.inventoryCandidateIds inventory first
        same (role, i) (other, j) = Evidence.sameRole role other && compareDecl i j == 0
     in if all (\i -> eqList same entries (Classes.inventoryCandidateIds inventory i)) rest
          then Just entries
          else Nothing
  _ -> Nothing

-- The sparse selector is reserved for finite parsed-file groups. The public
-- selector retains its full-map traversal and partial-value demand behavior.
selectedContractBindings members contracts =
  let used =
        Set.fromList
          compareString
          (concatMap (\member -> Dependency.valueNames (Dependency.observeDeclaration member)) members)
   in concatMap
        ( \name -> case M.lookup compareString name contracts of
            Nothing -> []
            Just contract -> [(name, contractType contract)]
        )
        (Set.toList used)

structuralContractBindings members contracts = selectedBindings members (contractTypes contracts)

makePrepared = makePreparedUsing structuralContractBindings

makePreparedUsing selectBindings original lowered registry specs authority contracts =
  let bindings = selectBindings lowered contracts
   in PreparedGroup
        original
        lowered
        bindings
        registry
        specs
        authority
        (parameterProtection contracts bindings)

-- Lowering an inferred source may abstract an obligation instead of
-- selecting a visible instance. Recompute the real recursive components
-- before checking so a now-independent predecessor can finish first.
refineInferredMixed ::
  (SExpr -> [TermRef]) ->
  GroupSlots ->
  PreparedGroup ->
  Either String (Maybe [([V.Index Declaration], CheckedContracts -> Either String PreparedGroup)])
refineInferredMixed references slots prepared = case (memberIds slots, slotScope slots) of
  (owners@(_ : _ : _), scope@(DeclScope _ _ _ _ (ResolvedOrigin inventory))) ->
    let source = case inventory of
          Classes.ClassInventory _ _ _ visibility _ _ _ _ _ ->
            \i -> isJust (Dependency.lookupSourceScope visibility i)
        inferred (_, annotation, _) = not (declaresConvention annotation)
     in if all source owners
          || not
            ( any (Classes.hasDeferredMethod inventory) owners
                || (any source owners && any inferred (groupOriginal prepared))
            )
          then Right Nothing
          else do
            entries <- indexedMembers slots prepared
            components <- Surface.indexedMemberComponentsWith (compose (declarationRefs scope) references) entries
            if length components < 2
              then Right Nothing
              else do
                let indexed key values =
                      mapEither
                        (M.fromList compareDecl)
                        ( traverseEither
                            ( \v ->
                                mapEither (\i -> (i, v)) (requireDecl scope (key v))
                            )
                            values
                        )
                original <- indexed sourceName (groupOriginal prepared)
                specs <- indexed (\(name, _, _) -> name) (groupContracts prepared)
                let lowered = M.fromList compareDecl entries
                    select component =
                      let ids = map fst component
                          rows table =
                            traverseEither
                              ( \i -> case M.lookup compareDecl i table of
                                  Just row -> Right row
                                  Nothing -> Left "refined member is missing from prepared declarations"
                              )
                              ids
                          member = do
                            sourceRows <- rows original
                            terms <- rows lowered
                            contracts <- rows specs
                            Right (PreparedGroup sourceRows terms [] (groupRegistry prepared) contracts Nothing [])
                          prepare input = case input of
                            TrialChecked _ -> Left "refined mixed members retain their inferred conventions"
                            GroundDispatchChecked _ -> Left "refined mixed members are already lowered"
                            LocalEvidenceChecked _ -> Left "refined mixed members are already lowered"
                            _ -> member
                       in (ids, prepare)
                Right (Just (map select components))
  _ -> Right Nothing

eligibleSource :: [(String, Maybe SAnnotation, SExpr)] -> Bool
eligibleSource members =
  eligibleSourceWith
    ( case members of
        [(name, _, rhs)] -> elem eqString name (Surface.freeNames rhs)
        _ -> False
    )
    members

eligibleSourceWith selfReference members = case members of
  [(name, Nothing, rhs)] ->
    not (isCopied rhs)
      && not selfReference
      && null (Classes.sourceDeclaredClasses Nothing rhs)
  _ -> False

-- Indexed file groups carry the actual SCC self-edge result. A closed,
-- unqualified singleton signature can use the existing signed-expression
-- planner without first constructing and extracting a top-level let group.
eligibleIndexedSourceWith selfReference members =
  eligibleSourceWith selfReference members || case members of
    [(_, Just annotation@(SAnnotation [] _), rhs)] ->
      not selfReference
        && not (isCopied rhs)
        && null (Classes.sourceDeclaredClasses (Just annotation) rhs)
    _ -> False

prepareGroup :: SourcePlan -> Map String SourceContract -> [String] -> Either String PreparedGroup
prepareGroup = prepareGroupUsing structuralContractBindings

-- Only the file-owned query drivers select this route, with finite parsed
-- declarations and their current checked predecessor contracts.
prepareGroupSparse :: SourcePlan -> Map String SourceContract -> [String] -> Either String PreparedGroup
prepareGroupSparse = prepareGroupUsing selectedContractBindings

-- The file query driver keeps the group's IDs through selection. The
-- printable names belong to the query key and the named inference boundary.
planSteps plan =
  map
    (\(names, prepare) -> (names, prepare Nothing))
    (planStepsUsing selectedContractBindings Dependency.symbolName plan)

planStepsUsing selectBindings projection =
  planStepsWithRows
    selectBindings
    projection
    (\symbols -> indexedBindingWith (projection symbols))

planStepsWithRows = planStepsReading (Dependency.valueOccurrences True False)

planStepsReading = planStepsLowered Nothing

planStepsLowered lowered references selectBindings projection selectRows plan = case planGraph plan of
  NamedPlan _ _ groups -> map (\names -> (names, \_ contracts -> prepareGroupUsing selectBindings plan contracts names)) groups
  IndexedPlan symbols rows _ _ groups ->
    let row = selectRows symbols rows
        step group =
          let ids = map fst group
              name = projection symbols
              names = map name ids
              entries =
                sortBy
                  (\a b -> compareInt (fst (snd a)) (fst (snd b)))
                  (map (\i -> (i, row i)) ids)
              sourceEntry entry = case V.at rows (fst entry) of
                PlannedSupport _ _ _ -> False
                _ -> True
              parts = partition sourceEntry entries
              ordinary = fst parts
              generated = snd parts
              members = map (compose snd snd)
              prepared = mapOptional (\read -> map (compose read fst) ordinary) lowered
              prepare checked contracts =
                prepareCheckedFrom
                  prepared
                  contracts
                  references
                  checked
                  (Just (map fst ordinary, map fst generated))
                  selectBindings
                  (case checked of Just current -> checkedReservation current; Nothing -> Nothing)
                  (case ids of [i] -> Just i; _ -> Nothing)
                  (eligibleIndexedSourceWith (any snd group))
                  plan
                  contracts
                  names
                  (members ordinary)
                  (members generated)
                  (contractOverloads contracts)
                  (M.map contractProtected contracts)
           in (names, prepare)
     in map step groups

-- Executable query plans select members from the resolver's IDs. Only the
-- compatibility named plan needs to admit its requested group by spelling.
querySteps plan scope =
  queryStepsFrom
    plan
    scope
    (planStepsUsing (\_ _ -> []) (\_ -> declName scope) plan)

queryStepsFrom plan scope steps =
  let typed prepare checked = prepare (Just checked) (checkedNamed checked)
   in case planGraph plan of
        IndexedPlan _ _ _ _ groups -> Right (zipWith (\group step -> (map fst group, typed (snd step))) groups steps)
        NamedPlan _ _ _ ->
          traverseEither
            ( \(names, prepare) ->
                mapEither (\ids -> (ids, typed prepare)) (traverseEither (requireDecl scope) names)
            )
            steps

-- Protection uses the resolver's display names. The query scope created
-- below extends the same symbol table. With no ambiguous display names,
-- every source and pattern projects identically in both consumers.
protectedQueryPlan = protectedQueryPlanReading (Dependency.valueOccurrences True False)

protectedQueryPlanReading references original imported =
  let open contracts plan@(SourcePlan _ _ _ used _ _ _) cached =
        let scope = planScope plan (M.keys contracts)
         in do
              checked <- installContractsReserving (mapOptional (\_ -> used) cached) scope contracts
              steps <- case (cached, scope) of
                (Just rows, DeclScope _ _ _ ambiguous _) ->
                  if Set.size ambiguous == 0
                    then
                      queryStepsFrom
                        plan
                        scope
                        ( planStepsLowered
                            (Just (compose snd (V.at rows)))
                            references
                            (\_ _ -> [])
                            (\_ -> declName scope)
                            (\_ _ -> compose fst (V.at rows))
                            plan
                        )
                    else querySteps plan scope
                _ -> querySteps plan scope
              Right (checked, steps)
   in case planGraph original of
        NamedPlan _ _ _ -> do
          plan <- initializeProtection original imported
          Right (plan, \contracts -> open contracts plan Nothing)
        IndexedPlan symbols bindings ids _ _ ->
          -- The same declaration IDs index protection and the unambiguous
          -- query projection. Keep the original syntax for query keys.
          let project i =
                let row = planIndexedBinding symbols bindings i
                 in (row, Classes.lowerSourceRhs (planInventory original) (sourceRhs (snd row)))
              rows = V.fromList (map project (V.indices bindings))
              input i = case V.at rows i of
                ((_, (n, ann, _)), rhs) -> (n, ann, rhs)
           in do
                plan <- initializeProtectionFrom (map input ids) original imported
                Right (plan, \contracts -> open contracts plan (Just rows))

-- This context belongs to one finite parsed file and its checked predecessor
-- map. Ordinals retain declaration order independently of SCC name order.
-- Index values and projected contract fields remain lazy. Finalized deltas
-- replace all views with the same left bias as the owned contract map.
-- The reserved set is only plan.used plus current contract keys. Per-group
-- generated names and method targets never enter this persistent seed.
data OwnedSourceContext
  = OwnedSourceContext
      (Map String (Int, (String, Maybe SAnnotation, SExpr)))
      (Map String (Int, (String, Maybe SAnnotation, SExpr)))
      (Map String (String, [String]))
      (Map String Bool)
      (Set String)
  | FileSourceContext OwnedSourceContext (Either String CheckedContracts) (Either String FileGroups)

data FileGroups = FileGroups [[String]] (Map String FileGroup)

data FileGroup = FileGroup [V.Index Declaration] (CheckedContracts -> Either String PreparedGroup)

ownedSourceUsed (OwnedSourceContext _ _ _ _ used) = used
ownedSourceUsed (FileSourceContext inner _ _) = ownedSourceUsed inner

fileSourceContext plan contracts =
  let scope = planScope plan (M.keys contracts)
      groups =
        mapEither
          ( \steps ->
              let names = map (compose (map (declName scope)) fst) steps
                  rows = zipWith (\ns (ids, prepare) -> (Separate.pack ns, FileGroup ids prepare)) names steps
               in FileGroups names (M.fromList compareString rows)
          )
          (querySteps plan scope)
   in FileSourceContext (prepareOwnedSourceContext plan contracts) (installContracts scope contracts) groups

-- Encoding pools are optional. Resolved source still binds each checked
-- predecessor and evidence candidate through the plan's declaration table.
querySourceContext shareEncoding plan contracts = case planGraph plan of
  IndexedPlan _ _ _ _ _ -> Just (fileSourceContext plan contracts)
  NamedPlan _ _ _ -> if shareEncoding then Just (prepareOwnedSourceContext plan contracts) else Nothing

filePlanGroups plan context = case context of
  Just (FileSourceContext _ _ (Right (FileGroups names _))) -> names
  _ -> planGroups plan

reserveContractKeys contracts used =
  M.foldlWithKeyStrict
    (\reserved name _ -> Set.insert compareString name reserved)
    used
    contracts

indexSourceDeclarations members = M.fromList compareString (numberSourceDeclarations 0 members)

numberSourceDeclarations ordinal members = case members of
  [] -> []
  member : rest -> (sourceName member, (ordinal, member)) : numberSourceDeclarations (ordinal + 1) rest

prepareOwnedSourceContext :: SourcePlan -> Map String SourceContract -> OwnedSourceContext
prepareOwnedSourceContext plan@(SourcePlan _ _ _ used _ _ _) contracts =
  OwnedSourceContext
    (indexSourceDeclarations (planSourceInputs plan))
    (indexSourceDeclarations (planSupports plan))
    (contractOverloads contracts)
    (M.map contractProtected contracts)
    (reserveContractKeys contracts used)

extendOwnedSourceContext :: Map String SourceContract -> OwnedSourceContext -> OwnedSourceContext
extendOwnedSourceContext contracts (FileSourceContext inner previous groups) =
  FileSourceContext
    (extendOwnedSourceContext contracts inner)
    ( do
        checked <- previous
        entries <-
          traverseEither
            ( \(n, c) ->
                mapEither
                  (\i -> (i, c))
                  (requireDecl (checkedScope checked) n)
            )
            (M.toList contracts)
        Right (publishContracts checked entries)
    )
    groups
extendOwnedSourceContext contracts (OwnedSourceContext sources supports overloads protected used) =
  OwnedSourceContext
    sources
    supports
    (M.union compareString (contractOverloads contracts) overloads)
    (M.union compareString (M.map contractProtected contracts) protected)
    (reserveContractKeys contracts used)

indexedSourceDeclarations index names =
  let selected =
        concatMap
          ( \name -> case M.lookup compareString name index of
              Nothing -> []
              Just entry -> [entry]
          )
          (Set.toList (Set.fromList compareString names))
   in map snd (sortBy (\left right -> compareInt (fst left) (fst right)) selected)

prepareGroupOwned ::
  OwnedSourceContext ->
  SourcePlan ->
  Map String SourceContract ->
  [String] ->
  Either String PreparedGroup
prepareGroupOwned (FileSourceContext _ checked groups) _ _ names = do
  current <- checked
  FileGroups _ index <- groups
  case M.lookup compareString (Separate.pack names) index of
    Nothing -> Left "source SCC ownership mismatch"
    Just (FileGroup owners prepare) -> do
      prepared <- prepare current
      mapEither snd (slotPrepared current owners prepared)
prepareGroupOwned context plan contracts names =
  prepareOwnedUsing selectedContractBindings context plan contracts names

prepareOwnedUsing selectBindings (FileSourceContext inner _ _) = prepareOwnedUsing selectBindings inner
prepareOwnedUsing selectBindings (OwnedSourceContext sources supports overloads protected used) =
  \plan contracts names ->
    prepareGroupWithReservation
      selectBindings
      (Just used)
      Nothing
      eligibleSource
      plan
      contracts
      names
      (indexedSourceDeclarations sources names)
      (indexedSourceDeclarations supports names)
      overloads
      protected

prepareGroupUsing selectBindings plan contracts names =
  prepareGroupWithViews
    selectBindings
    plan
    contracts
    names
    (filter (\member -> elem eqString (sourceName member) names) (planSourceInputs plan))
    (filter (\member -> elem eqString (sourceName member) names) (planSupports plan))
    (contractOverloads contracts)
    (M.map contractProtected contracts)

prepareGroupWithViews selectBindings = prepareGroupWithReservation selectBindings Nothing Nothing eligibleSource

prepareGroupWithReservation = prepareWithChecked Nothing Nothing

checkedFacts current =
  let read =
        M.lookupProjectedId
          V.toInt
          (\_ c -> (contractClasses c, contractProtected c))
          (checkedIndexed current)
   in \i -> read i

-- Only equal, closed dictionary domains from the issued predecessor contract
-- can share a want at one variable occurrence. All term arguments are emitted.
checkedDuplicateArguments registry current i = case checkedBinding current i of
  Left _ -> Nothing
  Right (SourceContract signature classes protected) ->
    let closed ty = case ty of
          XCon _ arguments -> all closed arguments
          XApply f x -> closed f && closed x
          _ -> False
        ground ty = case ty of
          XArrow a b -> ground a && ground b
          XCon _ fields -> all ground fields
          XApply a b -> ground a && ground b
          _ -> False
        leading ty = case ty of XForall _ XBot rest -> leading rest; _ -> ty
        findDomain label ty previous = case previous of
          [] -> Nothing
          (knownLabel, known, ordinal) : rest ->
            if eqString label knownLabel && Type.alphaEq known ty
              then Just ordinal
              else findDomain label ty rest
        walk position changed previous labels ty = case labels of
          [] -> if changed then Just [] else Nothing
          label : rest -> case ty of
            XArrow domain@(XCon name arguments) body -> case M.lookup compareString label registry of
              Just expected ->
                if not (eqString expected name)
                  then Nothing
                  else
                    let eligible = all closed arguments
                        earlier = if eligible then findDomain label domain previous else Nothing
                        ordinal = fromMaybe position earlier
                        next = if eligible && ordinal == position then (label, domain, position) : previous else previous
                     in mapOptional (ordinal :) (walk (position + 1) (changed || ordinal /= position) next rest body)
              Nothing -> Nothing
            _ -> Nothing
     in if protected || length classes < 2 || elem eqString Classes.callStackPredicate classes
          then Nothing
          else
            mapOptional
              (\ordinals -> (ground signature, ordinals))
              (walk 0 False [] classes (leading signature))

-- In a composition of selectors with scheme forall a. D a -> a -> a,
-- every call takes and returns the operand's type. Its dictionary domain is
-- consequently fixed before graph inference. Read the selector by declaration
-- ID and keep one generated argument per ordinary class in this source root.
compositionEvidence ::
  CheckedContracts ->
  Map String String ->
  [(String, String, String)] ->
  SExpr ->
  Maybe (SExpr, [(String, String, String)])
compositionEvidence checked registry labels expression =
  let peel [] value = Just value
      peel ((expected, _, _) : rest) (SLam n Nothing body) =
        if eqString n expected then peel rest body else Nothing
      peel _ _ = Nothing
      selector i dict = case checkedBinding checked i of
        Right
          ( SourceContract
              ( XForall
                  a
                  XBot
                  ( XArrow
                      (XCon name [XVar b])
                      (XArrow (XVar c) (XVar d))
                    )
                )
              _
              False
            ) ->
            eqString dict name && all (Type.equalTyVar a) [b, c, d]
        _ -> False
      calls _ selected [] _ kept operand = if selected operand then Just (reverse kept, operand) else Nothing
      calls
        arg
        selected
        (row@(binder, cls, dict) : rest)
        seen
        kept
        (SApp (SApp target@(SGlobal i _) (SVar supplied)) operand) =
          if not
            ( eqString supplied binder
                && not (eqString binder arg)
                && selector i dict
                && case M.lookup compareString cls registry of Just name -> eqString name dict; _ -> False
            )
            then Nothing
            else
              let next alias known rows =
                    mapOptional
                      ( \(retained, body) ->
                          (retained, SApp (SApp target (SVar alias)) body)
                      )
                      (calls arg selected rest known rows operand)
               in case M.lookup compareString cls seen of
                    Just previous -> next previous seen kept
                    Nothing -> next binder (M.insert compareString cls binder seen) (row : kept)
      calls _ _ _ _ _ _ = Nothing
      finish arg selected lambda operand = case calls arg selected labels M.empty [] operand of
        Just (retained, body) -> if length retained < length labels then Just (foldr (\(n, _, _) inner -> SLam n Nothing inner) (lambda body) retained, retained) else Nothing
        Nothing -> Nothing
   in case labels of
        _ : _ : _ -> case peel labels expression of
          Just (SLam arg Nothing operand) ->
            finish
              arg
              ( \value -> case value of
                  SVar n -> eqString n arg
                  _ -> False
              )
              (SLam arg Nothing)
              operand
          Just (SLocalLambda binder@(Binder slot hint) Nothing operand) ->
            finish
              hint
              ( \value -> case value of
                  SLocalUse (Binder i _) -> V.toInt i == V.toInt slot
                  _ -> False
              )
              (SLocalLambda binder Nothing)
              operand
          _ -> Nothing
        _ -> Nothing

sharedArgumentCandidate contracts slots group = case groupAuthority group of
  Just (RootAuthority _ labels False _ _) -> case labels of
    _ : _ : _ -> any (\i -> isJust (checkedDuplicateArguments (groupRegistry group) contracts i)) (parameterIds slots)
    _ -> False
  _ -> False

sharedArgumentReduction first second = case (groupAuthority first, groupAuthority second) of
  (Just (RootAuthority _ old False _ _), Just (RootAuthority _ new False _ _)) ->
    not (null new) && length new < length old
  _ -> False

fullyDischarged result = case result of
  OpenFinalGroup (AdaptedBody _) [(_, SourceContract ty [] False)] ->
    let closed current = case current of
          XArrow a b -> closed a && closed b
          XCon _ fields -> all closed fields
          XApply a b -> closed a && closed b
          _ -> False
     in closed ty
  _ -> False

-- Unsigned singleton local-evidence trials may discharge local obligations in
-- place only when ordinary finishUnsignedRoot / EvidenceBoundary.checkedPlan
-- would also compact every obligation away: zero residual top-level classes,
-- unprotected contract, and a ground (forall-free) result type matching
-- EvidenceBoundary.checkedPlan (hasForall expectedType -> KeepChecked).
localUnsignedDischarged result = case result of
  OpenFinalGroup _ [(_, SourceContract ty [] False)] -> Boundary.ground ty
  _ -> False

-- Method keys are always in the union; only unshadowed method targets occur
-- there. contractOverloads is a key-preserving M.mapWithKey over contracts,
-- so checking contract membership directly avoids forcing contractOverloads
-- on every indexed SCC.
sourceContractEnvironmentNames contracts _ methods _ suffix =
  append
    (M.keys methods)
    ( append
        ( concatMap
            ( \(name, entry) ->
                if M.member compareString name contracts then [] else [fst entry]
            )
            (M.toList methods)
        )
        suffix
    )

prepareWithChecked = prepareCheckedReading (Dependency.valueOccurrences True False)

prepareCheckedReading references supplied owners selectBindings reserved knownOwner eligible plan contracts names original support overloads protected =
  prepareCheckedFrom Nothing overloads references supplied owners selectBindings reserved knownOwner eligible plan contracts names original support overloads protected

prepareCheckedFrom
  normalized
  evidenceKeys
  references
  supplied
  owners
  selectBindings
  reserved
  knownOwner
  eligible
  (SourcePlan base graph count used _ _ supportProtection)
  contracts
  names
  original
  support
  overloads
  protected = do
    let memberOrder = mapOptional fst owners
        trial = case supplied of Just (TrialChecked _) -> True; _ -> False
        ground = case supplied of Just (GroundDispatchChecked _) -> True; _ -> False
        localEvidence = case supplied of Just (LocalEvidenceChecked _) -> True; _ -> False
        checked = case supplied of
          Just (TrialChecked accepted) -> Just accepted
          Just (GroundDispatchChecked accepted) -> Just accepted
          Just (LocalEvidenceChecked accepted) -> Just accepted
          _ -> supplied
        inventory = case checked of
          Just current -> Classes.withCheckedClassContracts (checkedFacts current) base
          Nothing -> Classes.withNamedClassContracts overloads protected base
    -- Indexed steps derive overloads by mapping the values in contracts.
    -- This test observes only membership, including class-free bindings.
    -- Keep the named view for callers supplying their own environment.
    let mayHaveEvidence (_, _, rhs) = Classes.hasUnsignedLocalEvidence inventory evidenceKeys rhs
    ensure
      (not localEvidence || any mayHaveEvidence original)
      "source group has no unsigned local evidence"
    selected <-
      if ground
        then case original of
          [(name, Just signature, rhs)] ->
            if Surface.groundDispatchSignature signature
              then case inventory of
                Classes.ClassInventory _ env _ _ _ _ _ _ _ -> do
                  body <- Surface.groundDispatchBody env signature rhs
                  Right [(name, Just signature, body)]
              else Left "source group has no closed string-list signature"
          _ -> Left "source group has no singleton string dispatch"
        else Right original
    ensure (length original + length support == length names) "source SCC ownership mismatch"
    traverseEither
      ( \name -> case checked of
          Just current -> do
            i <- requireDecl (checkedScope current) name
            ensure (not (M.member compareDecl i (checkedIndexed current))) "source SCC imports its own checked predecessor"
          Nothing -> ensure (not (M.member compareString name contracts)) "source SCC imports its own checked predecessor"
      )
      names
    -- Ground dispatch rewrites the RHS. Multi-member lowering owns a
    -- separate joint Fresh run. Only protection reads the individual RHSs.
    let standalone = case normalized of
          Just bodies -> if ground then map (compose (Classes.lowerSourceRhs inventory) sourceRhs) selected else bodies
          Nothing -> map (compose (Classes.lowerSourceRhs inventory) sourceRhs) selected
        lowerRoot duplicates name body =
          let environmentNames = case reserved of
                Nothing -> \_ _ env suffix -> Classes.sourceEnvironmentNames env suffix
                Just _ -> sourceContractEnvironmentNames contracts
           in Classes.lowerPreparedRoot localEvidence duplicates references environmentNames owner inventory overloads protected name body
        owner = case knownOwner of
          Just _ -> knownOwner
          Nothing -> case (graph, names) of
            (IndexedPlan _ _ _ _ _, [name]) -> case Classes.inventoryDeclarations inventory of
              Nothing -> Nothing
              Just table -> Dependency.generatedNameId table name
            _ -> Nothing
        eligibleMember = case (knownOwner, owner) of
          (Nothing, Just i) -> case graph of
            IndexedPlan _ rows _ _ _ -> case plannedReferences (V.at rows i) of
              Just refs -> eligibleSourceWith (any (\ref -> V.toInt ref == V.toInt i) refs)
              Nothing -> eligible
            _ -> eligible
          _ -> eligible
    let registry = Classes.inventoryOrdinaryRegistry inventory
    let mixed = not (null original) && not (null support)
        supportNames = if null original then names else map sourceName support
        -- Only an indexed plan step supplies the source owners for an SCC.
        -- Public name-selected views can request arbitrary combinations.
        admitted = case (graph, memberOrder) of
          (IndexedPlan _ _ _ _ _, Just ids) -> length ids == length original
          _ -> False
    ensure (not mixed || admitted) "mixed support/source SCC requires indexed planner ownership"
    supportSpecs <-
      traverseEither
        ( \name -> case M.lookup compareString name supportProtection of
            Nothing -> Left ("generated support lacks source protection provenance: " ++ name)
            Just flag ->
              Right
                ( name,
                  [],
                  mixed
                    || flag
                    || any (\peer -> M.findWithDefault compareString True peer supportProtection) names
                )
        )
        supportNames
    let methods specs = case owners of
          Nothing -> freshPure support
          Just (sources, generated) ->
            if null generated
              then freshPure support
              else
                Classes.prepareMethodRows
                  inventory
                  ( IM.fromList
                      ( zipWith
                          (\i (_, classes, _) -> (V.toInt i, classes))
                          sources
                          specs
                      )
                  )
                  (zip generated support)
        reservedNames = case reserved of Nothing -> used; Just cached -> cached
    if null original
      then do
        (lowered, _, _) <- runFreshState (methods []) count reservedNames
        Right (makePreparedUsing selectBindings support lowered registry supportSpecs Nothing contracts)
      else do
        outcome <-
          runFreshState
            ( if null support && eligibleMember original
                then case (selected, standalone) of
                  ([(name, Nothing, rhs)], [body]) -> do
                    let duplicates = case checked of
                          Just current -> if trial then checkedDuplicateArguments registry current else (\_ -> Nothing)
                          Nothing -> \_ -> Nothing
                    lowered <- lowerRoot duplicates name body
                    case lowered of
                      Classes.SourceRootLowering originalBody issued candidates protected -> do
                        let compacted = case checked of
                              Just current ->
                                if protected
                                  then (originalBody, issued)
                                  else fromMaybe (originalBody, issued) (compositionEvidence current registry issued originalBody)
                              Nothing -> (originalBody, issued)
                            body = fst compacted
                            labels = snd compacted
                        -- Lowering still sees the complete definition scope. Once it
                        -- produces no evidence slots, prepareOpenFinish cannot ask that
                        -- scope for an answer. Actual references in the lowered body
                        -- remain ordinary binding/layout dependencies. Roots with any
                        -- slots retain the complete conservative candidate inventory.
                        let demanded = if null labels then [] else candidates
                        values <-
                          freshLift
                            ( case (checked, owner) of
                                (Just current, Just i) -> do
                                  let ids = if null labels then [] else Classes.inventoryCandidateIds inventory i
                                  ensure (length demanded == length ids) "definition candidate inventory changed"
                                  traverseEither
                                    ( \((role, id), (expected, _)) -> do
                                        ensure (Evidence.sameRole role expected) "definition candidate role changed"
                                        c <- checkedBinding current id
                                        Right (role, declName (checkedScope current) id, c)
                                    )
                                    (zip ids demanded)
                                _ ->
                                  traverseEither
                                    ( \(role, n) -> case M.lookup compareString n contracts of
                                        Nothing -> Left ("definition evidence support has not been checked: " ++ n)
                                        Just c -> Right (role, n, c)
                                    )
                                    demanded
                            )
                        let typed = map (\(r, n, c) -> (r, n, contractType c)) values
                            marked = mapMaybe (\(_, n, c) -> if contractProtected c then Just n else Nothing) values
                        let loweredMembers = [(name, Nothing, body)]
                        let protectedNow = protected
                        freshPure
                          ( makePreparedUsing
                              selectBindings
                              original
                              loweredMembers
                              registry
                              [(name, map (\(_, cls, _) -> cls) labels, protectedNow)]
                              (Just (RootAuthority name labels protectedNow typed marked))
                              contracts
                          )
                  ([(name, Just annotation@(SAnnotation [] ty), _)], [standaloneBody]) -> do
                    -- Both surface passes preserve SSignature. Its annotation
                    -- contributes no term names or Fresh allocations.
                    lowered <- lowerRoot (\_ -> Nothing) name (mapEither (\rhs -> SSignature rhs annotation) standaloneBody)
                    case lowered of
                      Classes.SourceRootLowering body labels _ _ -> do
                        freshLift (ensure (null labels) "signed source root leaked ordinary obligations")
                        case body of
                          SSignature value translated ->
                            freshPure
                              ( makePreparedUsing
                                  selectBindings
                                  original
                                  [(name, Just translated, value)]
                                  registry
                                  [(name, [], Classes.managedType ty)]
                                  Nothing
                                  contracts
                              )
                          _ -> freshFail "signed source root lost its explicit signature"
                  _ -> freshFail "invalid eligible source group"
                else do
                  when
                    (localEvidence && any (\(_, ann, _) -> not (declaresConvention ann)) original)
                    (freshFail "local evidence trial skips unsigned multi-member groups")
                  let environmentNames = case reserved of
                        Nothing -> \_ _ env suffix -> Classes.sourceEnvironmentNames env suffix
                        Just _ -> sourceContractEnvironmentNames contracts
                  lowered <- Classes.lowerPreparedGroup localEvidence environmentNames memberOrder inventory overloads protected (zip selected standalone)
                  case lowered of
                    (body, specs) -> do
                      values <- freshLift (Inference.extractLoweredDeclarations body)
                      -- Source lowering produces the source members' evidence obligations.
                      -- Generated members already carry their declared signatures. Hand
                      -- both to one recursive inference request; neither side is a
                      -- checked predecessor of the other.
                      let sourceSpecs = if mixed then map (\(name, classes, _) -> (name, classes, True)) specs else specs
                      preparedSupport <- methods specs
                      freshPure
                        ( makePreparedUsing
                            selectBindings
                            (append support original)
                            (append preparedSupport values)
                            registry
                            (append supportSpecs sourceSpecs)
                            Nothing
                            contracts
                        )
            )
            count
            reservedNames
        case outcome of { (prepared, _, _) -> Right prepared }

validateRawSlots :: [(String, String, String)] -> IR.CoreExpr -> Either String ()
validateRawSlots labels rhs = case labels of
  [] -> Right ()
  (name, _, _) : rest -> case rhs of
    IR.CLam binder _ body -> do
      ensure (eqString name (X.nameHint binder)) "raw source evidence prefix identity mismatch"
      validateRawSlots rest body
    _ -> Left "raw source evidence prefix is missing"

validatePreparedRaw :: PreparedGroup -> Separate.UnitObject -> Either String Separate.UnitObject
validatePreparedRaw prepared object = case groupAuthority prepared of
  Nothing -> Right object
  Just (RootAuthority name labels protected candidates protectedCandidates) -> do
    parts <-
      rootParts
        ( ProvisionalRoot
            name
            object
            labels
            (map (\(role, candidate, _) -> (role, candidate)) candidates)
            protected
            (groupRegistry prepared)
            candidates
            protectedCandidates
        )
    case parts of
      RootParts _ _ _ _ rhs -> do
        validateRawSlots labels (X.erase rhs)
        Right object

data FinalGroup = FinalGroup Separate.UnitObject (Map String SourceContract)

finalGroupObject (FinalGroup object _) = object

finalGroupContracts (FinalGroup _ contracts) = contracts

usesDictionaryType :: Map String String -> SType -> Bool
usesDictionaryType registry ty =
  let dictionaries = M.elems registry
      walk t = case t of
        SCon name args -> elem eqString name dictionaries || any walk args
        SArrow a b -> walk a || walk b
        STypeApp a b -> walk a || walk b
        SForall _ _ bound body -> walk bound || walk body
        SQualified _ body -> walk body
        _ -> False
   in walk ty

memberExplicitUnmanaged :: PreparedGroup -> String -> Bool
memberExplicitUnmanaged prepared name =
  case find (\(n, _, _) -> eqString n name) (groupOriginal prepared) of
    Just (_, Just (SAnnotation [] ty), _) ->
      not (Classes.managedType ty) && not (usesDictionaryType (groupRegistry prepared) ty)
    _ -> False

exportedMemberProtection :: PreparedGroup -> String -> Bool -> Bool -> Bool
exportedMemberProtection prepared name plannedProtected usedProtected =
  plannedProtected || (usedProtected && not (memberExplicitUnmanaged prepared name))

finishGroup :: PreparedGroup -> Separate.UnitObject -> Either String FinalGroup
finishGroup prepared object = finishSourceUnit prepared (Unit.pending object)

finishSourceUnit prepared input = do
  let object = Unit.object input
  admitted <- prepareSourceUnit input
  validatePreparedRaw prepared object
  usedProtected <- checkedDependencyProtected (groupParameterProtection prepared) object
  let expected = sortBy compareString (map sourceName (groupMembers prepared))
  ensure
    (eqList eqString expected (map fst (Separate.unitBindings (Separate.objectInterface object))))
    "raw group changed source ownership"
  case groupAuthority prepared of
    Just (RootAuthority name labels protected candidates protectedCandidates) -> do
      root <-
        finishUnsignedRoot
          ( ProvisionalRoot
              name
              object
              labels
              (map (\(role, candidate, _) -> (role, candidate)) candidates)
              (protected || usedProtected)
              (groupRegistry prepared)
              candidates
              protectedCandidates
          )
      Right
        ( FinalGroup
            (finalObject root)
            (M.fromList compareString [(name, finalContract root)])
        )
    Nothing -> do
      _ <- workerPrefixLabels prepared
      contracts <-
        traverseEither
          ( \(name, ty) -> case find (\(n, _, _) -> eqString n name) (groupContracts prepared) of
              Nothing -> Left "final source group lacks calling-convention metadata"
              Just (_, classes, protected) ->
                Right
                  ( name,
                    SourceContract
                      ty
                      classes
                      (exportedMemberProtection prepared name protected usedProtected)
                  )
          )
          (Separate.unitBindings (Separate.objectInterface object))
      finalized <- snd admitted
      Right (FinalGroup finalized (M.fromList compareString contracts))

-- Only the checked adapter path can supply a replacement fragment.
data FinalBody = KeepRawBody | AdaptedBody Open.Fragment

data OpenFinalGroup = OpenFinalGroup FinalBody [(V.Index Declaration, SourceContract)]

openFinalObject raw KeepRawBody = raw
openFinalObject _ (AdaptedBody checked) = checked

openRootParts object = case (Open.body object, Open.bindings object) of
  (XLet binder rhs (XConstructor "()" []), [(owned, ty)]) -> do
    ensure (X.equalName binder owned) "open root member identity mismatch"
    Right (binder, ty, rhs)
  _ -> Left "source root did not retain a single nonrecursive checked binding"

-- Independently checked closed dictionary domains do not capture the
-- result type variable. Reintroduce each result binder using the same
-- XHyp coercion as the ordinary one-argument-at-a-time inference.
restoreRootDictionarySpine prepared object = case (groupAuthority prepared, groupMembers prepared) of
  (Just (RootAuthority _ labels False _ _), [(_, Nothing, SBindDictionaries labelsIn _)]) -> do
    ensure (eqList eqString labelsIn (map (\(n, _, _) -> n) labels)) "grouped root labels changed"
    (binder, ty, rhs) <- openRootParts object
    case (ty, rhs) of
      (XForall variable bound arrows, XTypeAbs declared annotation body) -> do
        ensure
          (Type.equalTyVar variable declared && Type.alphaEq bound annotation)
          "grouped root reuses a different result bound"
        let sameParameter args = case args of
              [XVar v] -> Type.equalTyVar variable v
              _ -> False
        if Type.alphaEq bound (XBotKind (KArrow Star Star))
          && checkedDictionarySpine sameParameter (sharedMonadResult variable) labels arrows body
          then Right object
          else do
            let start = advanceIdentity (Separate.minimumTermIdentity rhs) (-1)
            (scheme, replacement) <- restoreDictionaryArrows variable bound start labels arrows body
            checked <-
              Open.check
                (Open.context object)
                (Open.parameters object)
                (XLet binder replacement (XConstructor "()" []))
            ensure
              ( case Open.bindings checked of
                  [(n, actual)] -> X.equalName n binder && Type.alphaEq scheme actual
                  _ -> False
              )
              "restored dictionaries changed their checked scheme"
            Right checked
      (XArrow _ _, XAbs _ _ _) ->
        if checkedDictionarySpine (all closedMonotype) closedMonotype labels ty rhs
          then Right object
          else Left "grouped root has an open dictionary prefix"
      _ -> Left "grouped root requires one result bound"
  _ -> Right object

-- Closed domains and results have no variables to generalize. A single
-- parameter shared by every domain and both sides of the result arrow
-- must instead be bound outside every dictionary lambda. Both cases
-- already have their ordinary binder placement in the checked object.
checkedDictionarySpine ::
  ([XType] -> Bool) ->
  (XType -> Bool) ->
  [(String, String, String)] ->
  XType ->
  XTerm ->
  Bool
checkedDictionarySpine domains result labels ty term = case (labels, ty, term) of
  ([], remaining, _) -> result remaining
  ((label, _, dictionary) : rest, XArrow domain@(XCon owner args) tail, XAbs binder annotation body) ->
    eqString label (X.nameHint binder)
      && eqString dictionary owner
      && domains args
      && Type.alphaEq domain annotation
      && checkedDictionarySpine domains result rest tail body
  _ -> False

closedMonotype :: XType -> Bool
closedMonotype ty = case ty of
  XCon _ args -> all closedMonotype args
  XApply function argument -> closedMonotype function && closedMonotype argument
  XArrow domain result -> closedMonotype domain && closedMonotype result
  _ -> False

sharedMonadResult variable ty = case ty of
  XArrow (XApply (XVar input) arg) (XApply (XVar output) result) ->
    Type.equalTyVar variable input
      && Type.equalTyVar variable output
      && closedMonotype arg
      && closedMonotype result
  _ -> False

restoreDictionaryArrows ::
  XTyVar ->
  XType ->
  Int ->
  [(String, String, String)] ->
  XType ->
  XTerm ->
  Either String (XType, XTerm)
restoreDictionaryArrows variable bound identity labels arrows implementation =
  case (labels, arrows, implementation) of
    ((label, _, dictionary) : rest, XArrow domain@(XCon owner _) result, XAbs argument declared body) -> do
      ensure
        ( eqString owner dictionary
            && eqString (X.nameHint argument) label
            && Set.null (Type.freeVars domain)
            && Type.alphaEq domain declared
        )
        "grouped dictionary needs an exact closed domain"
      case (rest, result) of
        ([], XVar last) -> do
          ensure (Type.equalTyVar variable last) "grouped root result variable changed"
          Right (XForall variable bound (XArrow domain result), XTypeAbs variable bound (XAbs argument declared body))
        (_ : _, _) -> do
          (suffix, child) <-
            restoreDictionaryArrows
              variable
              bound
              (advanceIdentity identity (-1))
              rest
              result
              body
          let fresh = XTyVar identity
          Right (XForall fresh suffix (XArrow domain (XVar fresh)), XTypeAbs fresh suffix (XAbs argument declared (XTypeApp child (XHyp fresh))))
        _ -> Left "grouped root lacks a bound result"
    _ -> Left "grouped root lost its dictionary arrows"

-- xMLF binder IDs are local to their checked fragment. Admit its external
-- hints at the fragment boundary and carry declaration IDs across finish.
ownedFragmentBindings slots object = do
  let scope = slotScope slots
      expected = memberIds slots
      names = M.fromList compareString (map (\i -> (declName scope i, i)) expected)
  rows <-
    traverseEither
      ( \(binder, ty) -> case M.lookup compareString (X.nameHint binder) names of
          Nothing -> Left "raw group changed source ownership"
          Just i -> Right (i, ty)
      )
      (Open.bindings object)
  ensure
    ( eqList
        (\a b -> compareDecl a b == 0)
        (sortBy compareDecl expected)
        (sortBy compareDecl (map fst rows))
    )
    "raw group changed source ownership"
  Right rows

finalParameterIds slots checked object =
  let scope = slotScope slots
      admitted =
        M.fromList
          compareString
          ( map
              (\i -> (declName scope i, i))
              (append (parameterIds slots) (candidateIds slots))
          )
   in traverseEither
        ( \(binder, ty) -> do
            i <- case M.lookup compareString (X.nameHint binder) admitted of
              Just i -> Right i
              Nothing -> Left "final fragment reads an unauthorized predecessor"
            c <- checkedBinding checked i
            ensure (Type.alphaEq ty (contractType c)) "final fragment predecessor type mismatch"
            Right i
        )
        (Open.parameters object)

indexedMembers slots prepared = do
  entries <-
    traverseEither
      ( \member ->
          mapEither
            (\i -> (i, member))
            (requireDecl (slotScope slots) (sourceName member))
      )
      (groupMembers prepared)
  ensure
    ( eqList
        (\a b -> compareDecl a b == 0)
        (sortBy compareDecl (map fst entries))
        (sortBy compareDecl (memberIds slots))
    )
    "lowered group ownership changed"
  Right entries

openMutualMembers labels object = case Open.body object of
  XLetRec definitions (XConstructor "()" []) -> do
    ensure (length labels == length definitions) "raw recursive evidence group changed size"
    traverseEither
      ( \(binder, ty, rhs) -> do
          exact <- case lookup eqString (X.nameHint binder) labels of
            Nothing -> Left "raw recursive evidence member changed identity"
            Just exact -> Right exact
          validateRawSlots exact (X.erase rhs)
          Right (Boundary.GroundRecursiveMember binder exact ty rhs)
      )
      definitions
  _ -> Left "raw recursive evidence group changed shape"

validatePreparedOpen slots prepared object = do
  _ <- ownedFragmentBindings slots object
  case groupAuthority prepared of
    Nothing -> case groupMutualEvidence prepared of
      Nothing -> Right ()
      Just (MutualEvidence labels _ _) -> mapEither (\_ -> ()) (openMutualMembers labels object)
    Just (RootAuthority name labels _ _ _) -> do
      parts <- openRootParts object
      case parts of
        (binder, _, rhs) -> do
          ensure (eqString name (X.nameHint binder)) "raw source identity mismatch"
          validateRawSlots labels (X.erase rhs)

-- A checked pair h :: forall a. a -> F a, u :: forall a. F a -> a can
-- enclose a polymorphic continuation. Applying that transformer n times
-- preserves every call in u^n (h^n x) without storing the n growing proofs.
-- The ordinary representation and its fingerprints take precedence whenever
-- admitted. This fallback operates only on already checked open fragments.
instantiatedCall term = case term of
  XApp (XTypeApp (XVarTerm name) (XThen (XInner (XBottom _)) XElim)) argument ->
    Just (name, argument)
  _ -> Nothing

takeInstantiated name count term = case instantiatedCall term of
  Just (actual, argument) ->
    if not (X.equalName name actual)
      then Just (count, term)
      else
        if count >= Wire.maxNodes Wire.defaultLimits
          then Nothing
          else
            let next = count + 1
             in seq next (takeInstantiated name next argument)
  Nothing -> Just (count, term)

unaryInstanceConstructor output scheme = case scheme of
  XForall binder bound (XArrow domain result) ->
    let scalar = if output then domain else result; applied = if output then result else domain
     in if not (Type.alphaEq bound XBot && Type.alphaEq scalar (XVar binder))
          then Nothing
          else case applied of
            XCon name [arg] -> if Type.alphaEq arg (XVar binder) then Just name else Nothing
            _ -> Nothing
  _ -> Nothing

instantiateTerm term ty = XTypeApp term (XThen (XInner (XBottom ty)) XElim)

wrapCheckedCalls start count constructor outer inner inputTy input =
  let name i hint = XName (start + i) hint
      schemeVar = XTyVar start
      valueVar = XTyVar (start + 1)
      a = XTyVar (start + 2)
      av = XVar a
      function = XForall schemeVar XBot (XArrow (XVar schemeVar) (XVar schemeVar))
      identity = name 3 "identityArgument"
      initial = XTypeAbs valueVar XBot (XAbs identity (XVar valueVar) (XVarTerm identity))
      k = name 4 "continuation"
      z = name 5 "argument"
      step = name 6 "wrapCalls"
      applied = XCon constructor [av]
      inside = XApp (instantiateTerm (XVarTerm inner) av) (XVarTerm z)
      continued = XApp (instantiateTerm (XVarTerm k) applied) inside
      layer =
        XAbs
          k
          function
          ( XTypeAbs
              a
              XBot
              ( XAbs
                  z
                  av
                  (XApp (instantiateTerm (XVarTerm outer) av) continued)
              )
          )
      -- Compose transformers, never the endomorphisms they produce. Each
      -- selected bit adds outer calls before, and inner calls after, the rest.
      powers bits serial current accumulated =
        let selected = if andInt bits 1 == 0 then accumulated else XApp (XVarTerm current) accumulated
            nextBits = quotInt bits 2
         in if nextBits == 0
              then XApp (instantiateTerm selected inputTy) input
              else
                let next = name serial "twice"
                    arg = name (serial + 1) "continuation"
                    call x = XApp (XVarTerm current) x
                    double = XAbs arg function (call (call (XVarTerm arg)))
                 in XLet next double (powers nextBits (serial + 2) next selected)
   in XLet step layer (powers count 7 step initial)

factorCheckedCalls object = case Open.body object of
  XLet owner (XAbs input inputTy rhs) rest -> do
    (outer, argument) <- instantiatedCall rhs
    (count, midpoint) <- takeInstantiated outer 1 argument
    (inner, first) <- instantiatedCall midpoint
    (innerCount, seed) <- takeInstantiated inner 1 first
    let ps = Open.parameters object
        form direction n = bindMaybe (lookup X.equalName n ps) (unaryInstanceConstructor direction)
    f <- form False outer
    g <- form True inner
    case seed of
      XVarTerm actual ->
        if count
          /= innerCount
          || not (eqString f g && X.equalName actual input)
          || X.equalName input outer
          || X.equalName input inner
          then Nothing
          else
            let -- Only the two resolved operators and the input occur in the
                -- erased spine. Reserve every identity in the retained syntax and
                -- interface. A 63-bit count needs at most two binders per bit.
                skeleton = XLet owner (XAbs input inputTy seed) rest
                latest =
                  foldlStrict
                    ( \n (ref, ty) ->
                        Separate.foldTypeIdentities
                          max
                          ty
                          (max n (X.nameId ref))
                    )
                    (Separate.maximumTermIdentity 0 skeleton)
                    ps
                reserve = 7 + 2 * 63
             in if latest > 9223372036854775807 - reserve
                  then Nothing
                  else
                    Just
                      ( XLet
                          owner
                          ( XAbs
                              input
                              inputTy
                              ( wrapCheckedCalls
                                  (latest + 1)
                                  count
                                  f
                                  outer
                                  inner
                                  inputTy
                                  seed
                              )
                          )
                          rest
                      )
      _ -> Nothing
  _ -> Nothing

-- Move an existing lambda to a single-use local let at its original scope
-- or higher. The call position receives the new variable: the callback
-- body still executes on each application. Never move a definition across
-- a binder it reads. Type abstractions and all other constructs stop the
-- descent, so type binders cannot be captured by floating a continuation.
data ContinuationFrame
  = ContinuationArgument XTerm
  | ContinuationLambda XName XType
  | ContinuationLet XName XTerm

-- The two read sets contain original lexical IDs for the current term
-- and its pending helpers. Fresh helper references need no capture check.
-- A new helper can refer to earlier ones, so close their lets in reverse.
data ContinuationPart = ContinuationPart XTerm IntSet Int [(XName, XTerm)] IntSet Int Bool

segmentContinuation width first term =
  let free t = IS.fromList (map X.nameId (Boundary.freeNames t))
      close defs tail = foldlStrict (\body (name, rhs) -> XLet name rhs body) tail defs
      collect left value frames =
        if left <= 0
          then Nothing
          else
            let more child frame = collect (left - 1) child (frame : frames)
             in case value of
                  XApp f x -> more x (ContinuationArgument f)
                  XAbs n ty body -> more body (ContinuationLambda n ty)
                  XLet n rhs body -> more body (ContinuationLet n rhs)
                  _ -> restore frames (ContinuationPart value (free value) 1 [] IS.empty first False)
      restore frames (ContinuationPart body names depth defs captured serial changed) = case frames of
        [] -> if changed then Just (close defs body) else Nothing
        frame : rest ->
          let step value refs height rows scope next did =
                seq
                  height
                  ( seq
                      refs
                      (restore rest (ContinuationPart value refs height rows scope next did))
                  )
              under binder done =
                if IS.member (X.nameId binder) captured
                  then done (close defs body) (IS.delete (X.nameId binder) (IS.union names captured)) [] IS.empty
                  else done body (IS.delete (X.nameId binder) names) defs captured
           in case frame of
                ContinuationArgument f ->
                  step
                    (XApp f body)
                    (IS.union (free f) names)
                    (depth + 1)
                    defs
                    captured
                    serial
                    changed
                ContinuationLet n rhs ->
                  under
                    n
                    ( \inner vars rows scope ->
                        step (XLet n rhs inner) (IS.union (free rhs) vars) (depth + 1) rows scope serial changed
                    )
                ContinuationLambda n ty ->
                  under
                    n
                    ( \inner vars rows scope ->
                        let fun = XAbs n ty inner
                         in if depth < width
                              then step fun vars (depth + 1) rows scope serial changed
                              else
                                if serial >= 9223372036854775807
                                  then Nothing
                                  else
                                    let helper = XName serial "continuation"
                                        reads = IS.union vars scope
                                     in seq reads (step (XVarTerm helper) IS.empty 1 ((helper, fun) : rows) reads (serial + 1) True)
                    )
   in if width < 2 then Nothing else collect (Wire.maxNodes Wire.defaultLimits) term []

segmentCheckedContinuations width object = case Open.body object of
  XLet owner rhs rest ->
    let latest =
          foldlStrict
            (\n (ref, ty) -> Separate.foldTypeIdentities max ty (max n (X.nameId ref)))
            (Separate.maximumTermIdentity 0 (Open.body object))
            (Open.parameters object)
        first = if latest >= 9223372036854775806 then 9223372036854775807 else latest + 1
     in mapOptional (\result -> XLet owner result rest) (segmentContinuation width first rhs)
  _ -> Nothing

factorOversizedOpen object message =
  let validate term = do
        compact <- Open.normalize object term
        ensure
          (eqList (eqPair X.equalName Type.alphaEq) (Open.bindings object) (Open.bindings compact))
          "factored open fragment changed exported types"
        canonicalOpenPlannedWith Wire.indexedTextLimits compact
   in case factorCheckedCalls object of
        Just term -> validate term
        Nothing ->
          if not (eqString message "binary graph depth limit exceeded")
            then Left message
            else case segmentCheckedContinuations 512 object of
              Nothing -> Left message
              Just term -> mapLeft (\_ -> message) (validate term)

canonicalOpen = canonicalOpenUsing False Open.storageValue

canonicalCheckedOpen = canonicalOpenUsing True Open.checkedStorageValue

canonicalOpenUsing spines storage object =
  let geometry = finalTreeGeometryUsing spines (Wire.maxDepth Wire.defaultLimits)
      limits = if spines then Wire.indexedTextLimits else Wire.defaultLimits
      planned = case canonicalOpenPlannedWith limits object of
        Left e ->
          if spines
            && ( eqString e "binary expanded-work limit exceeded"
                   || eqString e "binary graph depth limit exceeded"
               )
            then factorOversizedOpen object e
            else Left e
        Right admitted -> Right admitted
      rawGeometry =
        if spines
          then finalCheckedTreeGeometry (Wire.maxDepth Wire.defaultLimits) (Open.body object)
          else geometry False (Open.bodyValue object)
      ordinary = case rawGeometry of
        Just False -> Right object
        Just True ->
          if spines then local else planned
        Nothing -> planned
      -- The raw tree already passed all geometry limits. The proof editor
      -- uses a work list, so its input needs no additional stack-depth bound.
      -- Recheck the replacement before asking the full checker to admit it.
      local = case editProofsWith (\p -> Right (Edit.canonicalEdit p)) (Open.body object) of
        Right Nothing -> Right object
        Right (Just result) -> case finalCheckedTreeGeometry (Wire.maxDepth Wire.defaultLimits) result of
          Just _ -> Open.normalize object result
          Nothing -> planned
        Left _ -> planned
   in case storage object of
        Nothing -> ordinary
        Just stored -> case geometry True stored of Just False -> Right object; _ -> ordinary

canonicalOpenPlanned = canonicalOpenPlannedWith Wire.defaultLimits

canonicalOpenPlannedWith limits object = do
  plan <- Wire.prepareGraphPlanWithAtoms Structure.termAtomShapes limits [Open.bodyValue object]
  graph <- Wire.realizeGraphPlan plan
  identity <- case Wire.graphRoots graph of [root] -> Right root; _ -> Left "open raw root count"
  normalized <-
    finalSyntaxRun
      graph
      [FinalVisit identity (FinalTerm (Open.body object))]
      []
      (FinalSyntaxState M.empty M.empty 0 0 0)
  result <- finalSyntaxTerm normalized
  if finalSyntaxUnchanged identity normalized then Right object else Open.normalize object result

-- A quantified slot prevents compaction, but cannot vouch for any
-- ordinary slot in the same recursive worker.
validateWorkerLabels ::
  Map String String ->
  [String] ->
  [String] ->
  Either String (Maybe [(String, String, String)])
validateWorkerLabels registry names classes = do
  ensure (length names == length classes) "recursive evidence labels changed calling convention"
  let loop quantified acc pending = case pending of
        [] -> if quantified then Right Nothing else Right (Just (reverse acc))
        (spelling, className) : more ->
          if eqString className Classes.quantifiedClassToken
            then loop True acc more
            else case M.lookup compareString className registry of
              Nothing -> Left "recursive evidence has no ordinary class"
              Just dict ->
                let acc' = (spelling, className, dict) : acc
                 in seq acc' (loop quantified acc' more)
  loop False [] (zip names classes)

workerPrefixLabels :: PreparedGroup -> Either String (Maybe [(String, String, String)])
workerPrefixLabels prepared = case (groupMembers prepared, groupContracts prepared) of
  ([(owner, Nothing, lowered)], [(name, classes, False)]) ->
    if not (eqString owner name)
      then Right Nothing
      else case Classes.recursiveWorkerEvidenceLabels lowered of
        Nothing -> Right Nothing
        Just names -> validateWorkerLabels (groupRegistry prepared) names classes
  _ -> Right Nothing

compactWorkerPrefix :: PreparedGroup -> Open.Fragment -> Either String (Maybe (Open.Fragment, XType, [String]))
compactWorkerPrefix prepared object = do
  labels <- workerPrefixLabels prepared
  case labels of
    Nothing -> Right Nothing
    Just ordinary -> do
      (binder, ty, rhs) <- openRootParts object
      compactOpenPrefix (groupRegistry prepared) object ordinary binder ty rhs

compactOpenPrefix registry object labels binder ty rhs = do
  direct <- Boundary.compactInferredPrefix registry labels ty rhs
  let compact = case direct of
        Just _ -> direct
        Nothing -> Boundary.compactBoundPrefix registry labels ty rhs
  case compact of
    Nothing -> Right Nothing
    Just (result, body, retained) -> case Open.check
      (Open.context object)
      (Open.parameters object)
      (XLet binder body (XConstructor "()" [])) of
      Left _ -> Right Nothing
      Right checked -> case Open.bindings checked of
        [(n, scheme)] ->
          if X.equalName n binder && Type.alphaEq scheme result
            then do
              final <- canonicalCheckedOpen checked
              Right (Just (final, result, retained))
            else Right Nothing
        _ -> Right Nothing

prepareOpenFinish :: GroupSlots -> CheckedContracts -> PreparedGroup -> Open.Fragment -> Either String OpenFinish
prepareOpenFinish group checked prepared object = do
  owners <- ownedFragmentBindings group object
  let parameters = Open.parameters object; ids = parameterIds group; scope = slotScope group
  ensure (length parameters == length ids) "raw fragment predecessor count changed"
  aliases <-
    traverseEither
      ( \(i, (n, t)) -> do
          c <- checkedBinding checked i
          ensure
            (eqString (X.nameHint n) (declName scope i) && Type.alphaEq t (contractType c))
            "raw fragment predecessor identity or type changed"
          Right (n, i)
      )
      (zip ids parameters)
  let byBinder = M.fromList X.compareName aliases
  usedFlags <-
    traverseEither
      ( \n -> case M.lookup X.compareName n byBinder of
          Just i -> mapEither contractProtected (checkedBinding checked i)
          Nothing -> Left "used checked predecessor lacks protection authority"
      )
      (Open.usedParameters object)
  let usedProtected = any (\flag -> flag) usedFlags
  case groupAuthority prepared of
    Nothing -> do
      specs <-
        traverseEither
          ( \(n, classes, protected) ->
              mapEither
                (\i -> (i, (classes, protected)))
                (requireDecl scope n)
          )
          (groupContracts prepared)
      let byOwner = M.fromList compareDecl specs
          isSource i = case scope of
            DeclScope _ _ _ _ (ResolvedOrigin (Classes.ClassInventory _ _ _ visibility _ _ _ _ _)) ->
              isJust (Dependency.lookupSourceScope visibility i)
            _ -> True
      contracts <-
        traverseEither
          ( \(i, ty) -> case M.lookup compareDecl i byOwner of
              Nothing -> Left "final source group lacks calling-convention metadata"
              Just (classes, protected) ->
                Right
                  ( i,
                    SourceContract
                      ty
                      classes
                      ( if isSource i
                          then exportedMemberProtection prepared (declName scope i) protected usedProtected
                          else (protected || usedProtected)
                      )
                  )
          )
          owners
      case owners of
        [(owner, _)] ->
          if usedProtected
            then do
              _ <- workerPrefixLabels prepared
              Right (ReadyOpenFinish (OpenFinalGroup KeepRawBody contracts))
            else do
              compact <- compactWorkerPrefix prepared object
              case compact of
                Nothing -> Right (ReadyOpenFinish (OpenFinalGroup KeepRawBody contracts))
                Just (final, result, retained) ->
                  Right
                    ( ReadyOpenFinish
                        ( OpenFinalGroup
                            (AdaptedBody final)
                            [(owner, SourceContract result retained False)]
                        )
                    )
        _ ->
          let unchanged = OpenFinalGroup KeepRawBody contracts
           in case groupMutualEvidence prepared of
                Just (MutualEvidence labels candidates _) ->
                  if usedProtected
                    then Right (ReadyOpenFinish unchanged)
                    else do
                      members <- openMutualMembers labels object
                      authorized <- candidateParameters parameters (Open.body object) candidates
                      plan <- Boundary.checkedGroundRecursivePlan (groupRegistry prepared) authorized members
                      case plan of
                        Nothing -> Right (ReadyOpenFinish unchanged)
                        Just accepted -> do
                          ensure (length authorized == length (candidateIds group)) "recursive candidate inventory changed"
                          let authority = M.fromList X.compareName (zip (map Boundary.candidateName authorized) (candidateIds group))
                          Right (PendingGroundRecursiveFinish group object unchanged authority accepted)
                Nothing -> Right (ReadyOpenFinish unchanged)
    Just (RootAuthority name labels protected candidates _) -> do
      owner <- case owners of [(i, _)] -> Right i; _ -> Left "raw source identity mismatch"
      ensure (eqString name (declName scope owner)) "raw source identity mismatch"
      parts <- openRootParts object
      case parts of
        (binder, ty, rhs) ->
          let unchanged = \flag ->
                OpenFinalGroup
                  KeepRawBody
                  [(owner, SourceContract ty (map (\(_, cls, _) -> cls) labels) flag)]
              isProtected = protected || usedProtected
              retain = case labels of
                _ : _ : _ -> do
                  compact <- compactOpenPrefix (groupRegistry prepared) object labels binder ty rhs
                  case compact of
                    Nothing -> Right (unchanged False)
                    Just (final, result, retained) ->
                      Right
                        ( OpenFinalGroup
                            (AdaptedBody final)
                            [(owner, SourceContract result retained False)]
                        )
                _ -> Right (unchanged False)
           in if isProtected || null labels
                then Right (ReadyOpenFinish (unchanged isProtected))
                else do
                  slots <- targetSlots labels rhs
                  case slots of
                    Nothing -> mapEither ReadyOpenFinish retain
                    Just mapped -> do
                      authorized <- candidateParameters (Open.parameters object) (Open.body object) candidates
                      let boundary =
                            Boundary.Boundary
                              0
                              Boundary.UnsignedRoot
                              False
                              0
                              (map (\(n, _, _) -> n) mapped)
                          obligations =
                            map
                              ( \(ordinal, (n, cls, dictionary)) ->
                                  Boundary.Slot 0 ordinal n (Boundary.GeneratedOrdinary cls dictionary) 0
                              )
                              (zip (range 0 (length mapped - 1)) mapped)
                      plan <-
                        Boundary.checkedPlan
                          (groupRegistry prepared)
                          boundary
                          obligations
                          (Open.parameters object)
                          [Boundary.EvidenceScope 0 authorized]
                          ty
                          rhs
                      ensure (length authorized == length (candidateIds group)) "evidence candidate inventory changed"
                      let aliases =
                            M.fromList
                              X.compareName
                              (zip (map Boundary.candidateName authorized) (candidateIds group))
                      Right (PendingOpenFinish object owner binder ty labels retain aliases plan)

data OpenFinish
  = ReadyOpenFinish OpenFinalGroup
  | PendingOpenFinish
      Open.Fragment
      (V.Index Declaration)
      XName
      XType
      [(String, String, String)]
      (Either String OpenFinalGroup)
      (Map XName (V.Index Declaration))
      Boundary.CheckedPlan
  | PendingGroundRecursiveFinish
      GroupSlots
      Open.Fragment
      OpenFinalGroup
      (Map XName (V.Index Declaration))
      Boundary.GroundRecursivePlan

openFinishRequests finish = Boundary.requestRows (openFinishRequestBatch finish)

openFinishRequestBatch finish = case finish of
  ReadyOpenFinish _ -> Boundary.RequestBatch [] []
  PendingOpenFinish _ _ _ _ _ _ _ plan -> Boundary.checkedRequestBatch plan
  PendingGroundRecursiveFinish _ _ _ _ plan -> Boundary.groundRecursiveRequestBatch plan

completeOpenFinish checked finish answers = case finish of
  ReadyOpenFinish group -> Right group
  PendingGroundRecursiveFinish group object unchanged authority plan -> do
    compact <- Boundary.finishGroundRecursivePlanIn (Open.dataEnvironment (Open.context object)) plan answers
    case compact of
      Nothing -> Right unchanged
      Just (definitions, supports) -> do
        bindings <-
          traverseEither
            ( \name -> case M.lookup X.compareName name authority of
                Nothing -> Left "recursive proof support lacks a declaration"
                Just i -> mapEither (name,) (checkedBinding checked i)
            )
            supports
        if any (compose contractProtected snd) bindings
          then Right unchanged
          else do
            let parameters = map (\(name, c) -> (name, contractType c)) bindings
            required <- Boundary.mergeTypes (append (Open.parameters object) parameters)
            case Open.check (Open.context object) required (XLetRec definitions (XConstructor "()" [])) of
              Left _ -> Right unchanged
              Right rewritten -> do
                let types = M.fromList X.compareName (map (\(name, ty, _) -> (name, ty)) definitions)
                ensure
                  ( length definitions
                      == length (Open.bindings rewritten)
                      && all
                        ( \(name, ty) -> case M.lookup X.compareName name types of
                            Just expected -> Type.alphaEq expected ty
                            Nothing -> False
                        )
                        (Open.bindings rewritten)
                  )
                  "checked recursive evidence adapter type mismatch"
                exports <- ownedFragmentBindings group rewritten
                final <- canonicalCheckedOpen rewritten
                Right (OpenFinalGroup (AdaptedBody final) (map (\(i, ty) -> (i, SourceContract ty [] False)) exports))
  PendingOpenFinish object owner binder ty labels retain candidates plan -> do
    recipe <- Boundary.finishCheckedPlan plan answers
    let unchanged = \flag ->
          Right
            ( OpenFinalGroup
                KeepRawBody
                [(owner, SourceContract ty (map (\(_, cls, _) -> cls) labels) flag)]
            )
    case recipe of
      Boundary.KeepRecipe -> retain
      Boundary.ChangeRecipe result body required supports -> do
        flags <-
          traverseEither
            ( \n -> case M.lookup X.compareName n candidates of
                Nothing -> Left "proof support lacks a declaration"
                Just i -> mapEither contractProtected (checkedBinding checked i)
            )
            supports
        if any (\flag -> flag) flags
          then unchanged True
          else do
            final <- Open.check (Open.context object) required (XLet binder body (XConstructor "()" []))
            ensure
              ( case Open.bindings final of
                  [(actual, actualType)] -> X.equalName actual binder && Type.alphaEq actualType result
                  _ -> False
              )
              "checked evidence adapter type mismatch"
            canonical <- canonicalCheckedOpen final
            Right (OpenFinalGroup (AdaptedBody canonical) [(owner, SourceContract result [] False)])
