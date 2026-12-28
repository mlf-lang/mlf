-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Graph where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.IntTree as IT
import qualified Bootstrap.ST as ST
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Persistent graph operations. Identities are retained through aliases, while
-- permissions are always checked on the immutable graph before unification.
nodes :: Graph -> IntMap Node
nodes (Graph ns ls fresh) = ns

links :: Graph -> IntMap Int
links (Graph ns ls fresh) = ls

nextId :: Graph -> Int
nextId (Graph ns ls fresh) = fresh

tag :: Node -> GTag
tag (Node t b f) = t

binder :: Node -> Maybe Int
binder (Node t b f) = b

flag :: Node -> Flag
flag (Node t b f) = f

-- Pair fields used as strict-state accumulators must be evaluated before the
-- next fold step; forcing only the Pair constructor leaves a deferred spine.
strictPair :: forall a b. a -> b -> (a, b)
strictPair a b = seq a (seq b (a, b))

-- Match the seed's strict graph records without making general-purpose maps
-- strict in their values (recursive runtime environments require lazy values).
forceIntMap :: forall a. IntMap a -> ()
forceIntMap (IntMap tree) = seq tree ()

forceTag :: GTag -> ()
forceTag t =
  case t of
    GArr a b -> seq a (seq b ())
    GTyApp a b -> seq a (seq b ())
    GGen n -> seq n ()
    _ -> ()

mkNode :: GTag -> Maybe Int -> Flag -> Node
mkNode t b f = seq (forceTag t) (seq b (seq f (Node t b f)))

strictNode :: Node -> Node
-- Preserve the record after forcing its required fields. Reconstructing the
-- same Node here allocated a second record at every graph-map boundary.
strictNode node =
  case node of
    Node t b f -> seq (forceTag t) (seq b (seq f node))

mkGraph :: IntMap Node -> IntMap Int -> Int -> Graph
mkGraph ns aliases fresh =
  seq (forceIntMap ns) (seq (forceIntMap aliases) (seq fresh (Graph ns aliases fresh)))

strictGraph :: Graph -> Graph
strictGraph graph =
  case graph of
    Graph ns aliases fresh -> seq (forceIntMap ns) (seq (forceIntMap aliases) (seq fresh graph))

insertNodeMap :: Int -> Node -> IntMap Node -> IntMap Node
insertNodeMap n value ns =
  let strict = strictNode value
   in seq strict (IM.insert n strict ns)

nodesFromList :: [(Int, Node)] -> IntMap Node
nodesFromList entries =
  L.foldlStrict
    ( \ns ->
        \entry ->
          case entry of
            (n, value) -> insertNodeMap n value ns
    )
    IM.empty
    entries

-- Linear construction when identities are already strictly ascending. Unlike
-- the generic lazy map builder, every graph node retains strictNode's demand.
nodesFromDistinctAscList :: [(Int, Node)] -> IntMap Node
nodesFromDistinctAscList entries =
  seq
    (L.length entries)
    ( case L.foldlStrict
        ( \state -> \entry -> case entry of
            (key, value) -> seq (strictNode value) (IM.ascInsert state entry)
        )
        IM.NoState
        entries of
        IM.NoState -> IM.empty
        IM.State key value stack -> IM.wrap (IM.ascLinkStack stack key (IM.tip key value))
    )

mapNodeTree :: (Int -> Node -> Node) -> IntMapTree Node -> IntMapTree Node
mapNodeTree action tree =
  case tree of
    IntMapNil -> IntMapNil
    IntMapTip key value ->
      let result = strictNode (action key value)
       in seq result (IM.tip key result)
    IntMapBin count prefix left right ->
      let leftTree = mapNodeTree action left; rightTree = mapNodeTree action right
       in seq leftTree (seq rightTree (IntMapBin count prefix leftTree rightTree))

mapNodesWithKey :: (Int -> Node -> Node) -> IntMap Node -> IntMap Node
mapNodesWithKey action (IntMap tree) =
  let result = mapNodeTree action tree
   in seq result (IntMap result)

mapNodes :: (Node -> Node) -> IntMap Node -> IntMap Node
mapNodes action ns = mapNodesWithKey (\n -> \value -> action value) ns

emptyGraph :: Graph
emptyGraph = mkGraph IM.empty IM.empty 0

bindE :: forall a b. Either String a -> (a -> Either String b) -> Either String b
bindE value action =
  case value of
    Left message -> Left message
    Right result -> action result

mapE :: forall a b. (a -> Either String b) -> [a] -> Either String [b]
mapE action values =
  case values of
    [] -> Right []
    value : rest ->
      bindE
        (action value)
        (\result -> bindE (mapE action rest) (\results -> Right (result : results)))

mapE_ :: forall a b. (a -> Either String b) -> [a] -> Either String ()
mapE_ action values =
  case values of
    [] -> Right ()
    value : rest -> bindE (action value) (\ignored -> mapE_ action rest)

foldE :: forall a b. (a -> b -> Either String a) -> a -> [b] -> Either String a
foldE action initial values =
  case values of
    [] -> Right initial
    value : rest -> bindE (action initial value) (\next -> foldE action next rest)

check :: Bool -> String -> Either String ()
check condition message = if condition then Right () else Left message

equalKind :: Kind -> Kind -> Bool
equalKind left right =
  case left of
    Star ->
      case right of
        Star -> True
        KArrow _ _ -> False
    KArrow a b ->
      case right of
        Star -> False
        KArrow c d -> (equalKind a c && equalKind b d)

equalFlag :: Flag -> Flag -> Bool
equalFlag a b =
  case a of
    Flexible ->
      case b of
        Flexible -> True
        Rigid -> False
    Rigid ->
      case b of
        Flexible -> False
        Rigid -> True

equalMaybeInt :: Maybe Int -> Maybe Int -> Bool
equalMaybeInt a b =
  case a of
    Nothing ->
      case b of
        Nothing -> True
        Just _ -> False
    Just x ->
      case b of
        Nothing -> False
        Just y -> (x == y)

equalPermission :: Permission -> Permission -> Bool
equalPermission a b =
  case a of
    Green ->
      case b of
        Green -> True
        _ -> False
    Orange ->
      case b of
        Orange -> True
        _ -> False
    Red ->
      case b of
        Red -> True
        _ -> False
    Inert ->
      case b of
        Inert -> True
        _ -> False

equalInts :: [Int] -> [Int] -> Bool
equalInts xs ys =
  case xs of
    [] ->
      case ys of
        [] -> True
        _ : _ -> False
    x : rest ->
      case ys of
        [] -> False
        y : tail -> ((x == y) && equalInts rest tail)

equalTag :: GTag -> GTag -> Bool
equalTag a b =
  case a of
    GBot ->
      case b of
        GBot -> True
        _ -> False
    GBotK k ->
      case b of
        GBotK l -> equalKind k l
        _ -> False
    GArr x y ->
      case b of
        GArr z w -> ((x == z) && (y == w))
        _ -> False
    GCon c xs ->
      case b of
        GCon d ys -> (eqString c d && equalInts xs ys)
        _ -> False
    GTyCon c k ->
      case b of
        GTyCon d l -> (eqString c d && equalKind k l)
        _ -> False
    GSkolem c k ->
      case b of
        GSkolem d l -> ((c == d) && equalKind k l)
        _ -> False
    GTyApp x y ->
      case b of
        GTyApp z w -> ((x == z) && (y == w))
        _ -> False
    GGen x ->
      case b of
        GGen y -> (x == y)
        _ -> False

equalNode :: Node -> Node -> Bool
equalNode (Node t b f) (Node u c h) = (equalTag t u && (equalMaybeInt b c && equalFlag f h))

prettyKind :: Kind -> String
prettyKind kind =
  case kind of
    Star -> "*"
    KArrow a b ->
      ( ( case a of
            Star -> "*"
            KArrow x y -> ("(" ++ (prettyKind a ++ ")"))
        )
          ++ (" -> " ++ prettyKind b)
      )

-- Graph unification diagnostics use the seed's derived Kind representation.
kindDescription :: Kind -> String
kindDescription kind =
  case kind of
    Star -> "Star"
    KArrow a b -> ("KArrow " ++ (kindArgumentDescription a ++ (" " ++ kindArgumentDescription b)))

kindArgumentDescription :: Kind -> String
kindArgumentDescription kind =
  case kind of
    Star -> "Star"
    KArrow a b -> ("(" ++ (kindDescription kind ++ ")"))

applyKind :: Kind -> Kind -> Either String Kind
applyKind function argument =
  case function of
    Star -> Left "invalid type constructor arity: a type of kind * cannot be applied"
    KArrow domain result ->
      if equalKind domain argument
        then Right result
        else
          Left
            ( "kind mismatch: expected "
                ++ (prettyKind domain ++ (", got " ++ prettyKind argument))
            )

mapMaybeInt :: (Int -> Int) -> Maybe Int -> Maybe Int
mapMaybeInt f value =
  case value of
    Nothing -> Nothing
    Just n -> Just (f n)

freshId :: Graph -> (Int, Graph)
freshId (Graph ns ls fresh) = (fresh, mkGraph ns ls (L.advanceIdentity fresh 1))

resolve :: Graph -> Int -> Int
resolve graph identity =
  case IM.lookup identity (links graph) of
    Nothing -> identity
    Just representative -> resolve graph representative

nodeAt :: Graph -> Int -> Node
nodeAt graph identity = nodeAtRepresentative graph identity (resolve graph identity)

-- A caller that already has the representative can reuse it. Keep the
-- requested identity in the error, including when it was an alias.
nodeAtRepresentative :: Graph -> Int -> Int -> Node
nodeAtRepresentative graph identity representative =
  case IM.lookup representative (nodes graph) of
    Nothing -> panic ("missing graph node " ++ showInt identity)
    Just node -> node

require :: Graph -> Int -> Either String Node
require graph identity =
  case IM.lookup (resolve graph identity) (nodes graph) of
    Nothing -> Left ("missing graph node " ++ showInt identity)
    Just node -> Right node

setNode :: Int -> Node -> Graph -> Graph
setNode identity node graph =
  mkGraph
    (insertNodeMap (resolve graph identity) node (nodes graph))
    (links graph)
    (nextId graph)

newNode :: GTag -> Maybe Int -> Flag -> Graph -> (Int, Graph)
newNode t b f graph =
  case freshId graph of
    (identity, next) -> (identity, setNode identity (mkNode t b f) next)

children :: GTag -> [Int]
children t =
  case t of
    GBot -> []
    GBotK _ -> []
    GArr a b -> [a, b]
    GCon c ns -> ns
    GTyCon _ _ -> []
    GSkolem _ _ -> []
    GTyApp f a -> [f, a]
    GGen n -> [n]

mapTag :: (Int -> Int) -> GTag -> GTag
mapTag f t =
  case t of
    GBot -> GBot
    GBotK k -> GBotK k
    GArr a b -> GArr (f a) (f b)
    GCon c ns -> GCon c (L.map f ns)
    GTyCon c k -> GTyCon c k
    GSkolem n k -> GSkolem n k
    GTyApp a b -> GTyApp (f a) (f b)
    GGen n -> GGen (f n)

bottomTag :: Kind -> GTag
bottomTag kind =
  case kind of
    Star -> GBot
    _ -> GBotK kind

isBottom :: GTag -> Bool
isBottom t =
  case t of
    GBot -> True
    GBotK _ -> True
    _ -> False

isGen :: GTag -> Bool
isGen t =
  case t of
    GGen _ -> True
    _ -> False

genRoot :: Graph -> Int -> Int
genRoot graph identity =
  case tag (nodeAt graph identity) of
    GGen root -> resolve graph root
    _ -> panic "internal invariant: expected a generalization node"

-- A cache is shared across all roots, but only completed nodes are inserted.
kindVisit :: Graph -> IntSet -> IntMap Kind -> Int -> Either String (Kind, IntMap Kind)
kindVisit graph path known original =
  let identity = resolve graph original
   in case IM.lookup identity known of
        Just kind -> Right (kind, known)
        Nothing ->
          if IS.member identity path
            then Left "infinite type (occurs check)"
            else
              bindE
                (require graph identity)
                ( \node ->
                    bindE
                      (kindTag graph (IS.insert identity path) known (tag node))
                      ( \answer ->
                          case answer of
                            (kind, cache) -> Right (kind, IM.insert identity kind cache)
                      )
                )

kindTag :: Graph -> IntSet -> IntMap Kind -> GTag -> Either String (Kind, IntMap Kind)
kindTag graph path known t =
  case t of
    GBot -> Right (Star, known)
    GBotK k -> Right (k, known)
    GTyCon c k -> Right (k, known)
    GSkolem n k -> Right (k, known)
    GGen n -> kindVisit graph path known n
    GArr a b ->
      bindE
        (kindVisit graph path known a)
        ( \first ->
            case first of
              (ka, next) ->
                bindE
                  (kindVisit graph path next b)
                  ( \second ->
                      case second of
                        (kb, final) ->
                          if (equalKind ka Star && equalKind kb Star)
                            then Right (Star, final)
                            else Left "function types require kind * arguments"
                  )
        )
    GCon c ns ->
      bindE
        ( foldE
            ( \cache ->
                \n ->
                  bindE
                    (kindVisit graph path cache n)
                    ( \answer ->
                        case answer of
                          (kind, next) ->
                            if equalKind kind Star
                              then Right next
                              else Left "legacy type constructor has a non-* argument"
                    )
            )
            known
            ns
        )
        (\cache -> Right (Star, cache))
    GTyApp f a ->
      bindE
        (kindVisit graph path known f)
        ( \first ->
            case first of
              (kf, next) ->
                bindE
                  (kindVisit graph path next a)
                  ( \second ->
                      case second of
                        (ka, final) -> bindE (applyKind kf ka) (\kind -> Right (kind, final))
                  )
        )

kindsAt :: Graph -> [Int] -> Either String (IntMap Kind)
kindsAt graph starts =
  foldE
    ( \known ->
        \identity ->
          bindE
            (kindVisit graph IS.empty known identity)
            ( \answer ->
                case answer of
                  (kind, cache) -> Right cache
            )
    )
    IM.empty
    starts

kindAt :: Graph -> Int -> Either String Kind
kindAt graph start =
  bindE
    (kindVisit graph IS.empty IM.empty start)
    ( \answer ->
        case answer of
          (kind, cache) -> Right kind
    )

reachableVisit :: Graph -> IntSet -> [Int] -> IntSet
reachableVisit graph seen pending =
  case pending of
    [] -> seen
    original : rest ->
      let identity = resolve graph original
       in if IS.member identity seen
            then reachableVisit graph seen rest
            else
              reachableVisit
                graph
                (IS.insert identity seen)
                (L.append (children (tag (nodeAtRepresentative graph identity identity))) rest)

reachable :: Graph -> Int -> IntSet
reachable graph start = reachableVisit graph IS.empty [start]

-- Validation asks about one node. Match the seed's visited search, stopping
-- at the first successful path instead of materializing every descendant.
containsVisit :: Graph -> Int -> IntSet -> [Int] -> Bool
containsVisit graph wanted seen pending =
  case pending of
    [] -> False
    original : rest ->
      let identity = resolve graph original
       in if (identity == wanted)
            then True
            else
              if IS.member identity seen
                then containsVisit graph wanted seen rest
                else
                  containsVisit
                    graph
                    wanted
                    (IS.insert identity seen)
                    (L.append (children (tag (nodeAtRepresentative graph identity identity))) rest)

structurallyContains :: Graph -> Int -> Int -> Bool
structurallyContains graph parent target =
  containsVisit graph (resolve graph target) IS.empty [parent]

underBinderStep :: Graph -> Int -> Maybe Int -> Bool
underBinderStep graph wanted current =
  case current of
    Nothing -> False
    Just parent ->
      if (resolve graph parent == wanted)
        then True
        else underBinderStep graph wanted (binder (nodeAt graph parent))

underBinder :: Graph -> Int -> Int -> Bool
underBinder graph identity ancestor =
  underBinderStep graph (resolve graph ancestor) (binder (nodeAt graph identity))

bindingChildrenMap :: Graph -> IntMap [Int]
bindingChildrenMap graph =
  L.foldlStrict
    ( \table ->
        \entry ->
          case entry of
            (n, v) ->
              case binder v of
                Nothing -> table
                Just parent ->
                  let previous = IM.findWithDefault [] parent table
                   in seq previous (IM.insert parent (n : previous) table)
    )
    IM.empty
    (IM.toList (nodes graph))

inertVisit :: Graph -> IntMap [Int] -> IntMap Bool -> Int -> (Bool, IntMap Bool)
inertVisit graph descendants = inertVisitWith graph (\n -> IM.findWithDefault [] n descendants)

inertVisitWith :: Graph -> (Int -> [Int]) -> IntMap Bool -> Int -> (Bool, IntMap Bool)
-- A bottom is never inert. Match the seed's short-circuiting conjunction:
-- even constructing the binding index is unnecessary for this query.
inertVisitWith graph childrenOf known identity =
  case IM.lookup identity known of
    Just answer -> (answer, known)
    Nothing ->
      if isBottom (tag (nodeAt graph identity))
        then strictPair False (IM.insert identity False known)
        else
          let flexibleChildren =
                L.filter
                  (\child -> equalFlag (flag (nodeAt graph child)) Flexible)
                  (childrenOf identity)
           in case L.foldlStrict
                ( \state ->
                    \child ->
                      case state of
                        (answer, cache) ->
                          if answer
                            then case inertVisitWith graph childrenOf cache child of
                              (childAnswer, next) -> strictPair childAnswer next
                            else state
                )
                (True, known)
                flexibleChildren of
                (answer, cache) -> strictPair answer (IM.insert identity answer cache)

inertNodes :: Graph -> IntMap Bool
inertNodes graph =
  let descendants = bindingChildrenMap graph
   in L.foldlStrict
        ( \known ->
            \n ->
              case inertVisit graph descendants known n of
                (answer, cache) -> cache
        )
        IM.empty
        (IM.keys (nodes graph))

inert :: Graph -> Int -> Bool
inert graph original =
  case inertVisit graph (bindingChildrenMap graph) IM.empty (resolve graph original) of
    (answer, known) -> answer

flexiblePath :: Graph -> Int -> Bool
flexiblePath graph identity =
  case nodeAt graph identity of
    Node (GGen root) b f -> True
    Node t b Rigid -> False
    Node t b Flexible ->
      case b of
        Nothing -> True
        Just parent -> flexiblePath graph parent

flexiblePathVisit :: Graph -> IntMap Bool -> Int -> (Bool, IntMap Bool)
flexiblePathVisit graph known identity =
  case IM.lookup identity known of
    Just answer -> (answer, known)
    Nothing ->
      let answer =
            case nodeAt graph identity of
              Node (GGen root) b f -> (True, known)
              Node t b Rigid -> (False, known)
              Node t b Flexible ->
                case b of
                  Nothing -> (True, known)
                  Just parent -> flexiblePathVisit graph known parent
       in case answer of
            (value, cache) -> strictPair value (IM.insert identity value cache)

permissions :: Graph -> IntMap Permission
permissions graph =
  let inertness = inertNodes graph
   in let paths =
            L.foldlStrict
              ( \known ->
                  \n ->
                    case flexiblePathVisit graph known n of
                      (answer, cache) -> cache
              )
              IM.empty
              (IM.keys (nodes graph))
       in IM.mapWithKey
            ( \n ->
                \v ->
                  permissionClass
                    (IM.findWithDefault False n inertness)
                    (flag v)
                    (IM.findWithDefault False n paths)
            )
            (nodes graph)

permissionClass :: Bool -> Flag -> Bool -> Permission
permissionClass isInert rigidity flexible =
  if isInert
    then Inert
    else
      if equalFlag rigidity Rigid
        then Orange
        else if flexible then Green else Red

-- Memoize the paths and binding subtrees reached from the requested nodes.
permissionsAt :: Graph -> (Int -> [Int]) -> [Int] -> IntMap Permission
permissionsAt graph childrenOf identities =
  let visit (inertness, paths, selected) n =
        case inertVisitWith graph childrenOf inertness n of
          (isInert, nextInertness) -> case flexiblePathVisit graph paths n of
            (isFlexible, nextPaths) ->
              let value = permissionClass isInert (flag (nodeAt graph n)) isFlexible
                  nextSelected = seq value (IM.insert n value selected)
               in seq nextSelected (nextInertness, nextPaths, nextSelected)
   in case L.foldlStrict visit (IM.empty, IM.empty, IM.empty) identities of
        (_, _, result) -> result

permission :: Graph -> Int -> Permission
permission graph identity =
  permissionClass (inert graph identity) (flag (nodeAt graph identity)) (flexiblePath graph identity)

-- Validating the binding tree before using ancestry makes sparse identities
-- and disconnected cycles as safe as dense source-generated graphs.
bindingVisitIndexed ::
  IntMap [Int] ->
  Int ->
  (Int, IntMap (Int, Int)) ->
  (Int, IntMap (Int, Int))
bindingVisitIndexed descendants identity state =
  case state of
    (start, known) ->
      case L.foldlStrict
        (\current -> \n -> bindingVisitIndexed descendants n current)
        (strictPair (start + 1) known)
        (IM.findWithDefault [] identity descendants) of
        (end, final) -> strictPair end (IM.insert identity (strictPair start end) final)

bindingVisit ::
  Graph ->
  Int ->
  (Int, IntMap (Int, Int)) ->
  (Int, IntMap (Int, Int))
bindingVisit graph identity state = bindingVisitIndexed (bindingChildrenMap graph) identity state

bindingIntervals :: Graph -> Either String (IntMap (Int, Int))
bindingIntervals graph =
  let roots =
        L.filter
          ( \entry ->
              case entry of
                (n, v) -> equalMaybeInt (binder v) Nothing
          )
          (IM.toList (nodes graph))
   in case roots of
        [(root, node)] ->
          bindE
            ( mapE_
                ( \entry ->
                    case entry of
                      (n, v) ->
                        case binder v of
                          Nothing -> Right ()
                          Just b -> check (IM.member b (nodes graph)) "missing binder"
                )
                (IM.toList (nodes graph))
            )
            ( \ignored ->
                case bindingVisit graph root (0, IM.empty) of
                  (count, intervals) ->
                    if (count == IM.size (nodes graph))
                      then Right intervals
                      else Left "cyclic binding tree"
            )
        _ -> Left "graph must have one binding root"

intervalContains :: IntMap (Int, Int) -> Int -> Int -> Bool
intervalContains intervals ancestor identity =
  case IM.lookup ancestor intervals of
    Nothing -> False
    Just (start, end) ->
      case IM.lookup identity intervals of
        Nothing -> False
        Just (position, ignored) -> ((start <= position) && (position < end))

typeBinderContainmentError :: String
typeBinderContainmentError = "a type binder must structurally contain its node"

validateNodeBinder :: Graph -> (Int, Node) -> Either String ()
validateNodeBinder graph (identity, node) =
  case binder node of
    Nothing -> check (isGen (tag node)) "binding root must be a gen node"
    Just parent ->
      bindE
        (require graph parent)
        ( \p ->
            if ( isGen (tag p)
                   || L.any (\child -> (resolve graph child == identity)) (children (tag p))
               )
              then Right ()
              else
                check
                  (structurallyContains graph parent identity)
                  typeBinderContainmentError
        )

validateChild :: Graph -> IntMap (Int, Int) -> Int -> Int -> Either String ()
validateChild graph intervals parent child =
  bindE
    (require graph child)
    ( \node ->
        if isGen (tag node)
          then Left "gen nodes cannot be structural children"
          else case binder node of
            Nothing -> Left "structural child has no binder"
            Just b -> check (intervalContains intervals b parent) "ill-dominated type graph"
    )

validateEdges :: Graph -> IntMap (Int, Int) -> (Int, Node) -> Either String ()
validateEdges graph intervals (identity, node) =
  if (isGen (tag node) && L.not (equalFlag (flag node) Flexible))
    then Left "gen nodes must be flexible"
    else
      bindE
        (mapE_ (validateChild graph intervals identity) (children (tag node)))
        (\ignored -> Right ())

-- A bounded span keeps local scratch storage proportional to the graph even
-- when public graph identities span the full signed 64-bit domain.
denseDisjoint :: forall a b. IntMap a -> IntMap b -> Bool
denseDisjoint left right = IM.disjoint left right

denseBounds :: Graph -> Maybe (Int, Int)
denseBounds graph =
  case IM.lookupMin (nodes graph) of
    Nothing -> Nothing
    Just (low, first) ->
      case IM.lookupMax (nodes graph) of
        Nothing -> Nothing
        Just (high, last) ->
          -- A mathematical span of at least 2^63 wraps negative. It cannot
          -- qualify for bounded scratch storage, even when the keys fit.
          if ( ((high - low) >= 0)
                 && ((high - low) <= (8 * IM.size (nodes graph)))
                 && denseDisjoint (nodes graph) (links graph)
             )
            then Just (low, high)
            else Nothing

readDense :: forall s a. Int -> STArray s a -> Int -> ST s a
readDense low array identity = readSTArray array (identity - low)

writeDense :: forall s a. Int -> STArray s a -> Int -> a -> ST s ()
writeDense low array identity value = writeSTArray array (identity - low) value

-- The seed uses unboxed scratch integers. Keep that demand explicit while
-- the general STArray facility correctly retains lazy arbitrary element types.
writeDenseInt :: forall s. Int -> STArray s Int -> Int -> Int -> ST s ()
writeDenseInt low array identity value = seq value (writeDense low array identity value)

validateGraph :: Graph -> Either String ()
validateGraph graph =
  case denseBounds graph of
    Nothing -> validateSparse graph
    Just (low, high) -> validateDense graph low high

data DenseKindState = DenseUnvisited | DenseActive | DenseStar | DenseKind Kind

-- Binding-tree children are linked intrusively by 0-based slot index (n - low,
-- sentinel -1 so signed negative node IDs remain valid): firstChild[p] holds
-- the head child slot, and ends[c] holds c's next sibling slot during Pass 1
-- before denseBindingVisitSlot reads nextSib and overwrites ends[c] with c's
-- DFS finish position (strictly disjoint lifetimes). states merges colour and
-- cached Kind so common Star nodes allocate nothing.
data DenseValidation s
  = DenseValidation Graph Int Int (STArray s (IntMapTree Node)) (STArray s Int) (STArray s DenseKindState) (STArray s Int) (STArray s Int)

validateDense :: Graph -> Int -> Int -> Either String ()
validateDense graph low high = runST (denseValidation graph low high)

denseValidation :: forall s. Graph -> Int -> Int -> ST s (Either String ())
denseValidation graph low high =
  let count = ((high - low) + 1)
   in stBind
        (newSTArray count IntMapNil)
        ( \table ->
            stBind
              (newSTArray count (0 - 1))
              ( \firstChild ->
                  stBind
                    (newSTArray count DenseUnvisited)
                    ( \states ->
                        stBind
                          (newSTArray count (0 - 1))
                          ( \starts ->
                              stBind
                                (newSTArray count (0 - 1))
                                ( \ends ->
                                    let state =
                                          DenseValidation graph low high table firstChild states starts ends
                                        loadStrict roots subtree =
                                          seq
                                            roots
                                            ( case subtree of
                                                IntMapNil -> stReturn roots
                                                IntMapTip n node ->
                                                  stBind
                                                    (writeDense low table n subtree)
                                                    ( \_ ->
                                                        let nextRoots = denseRecordRoot roots n node
                                                         in seq nextRoots (stReturn nextRoots)
                                                    )
                                                IntMapBin _ prefix left right ->
                                                  let visit first second = stBind (loadStrict roots first) (\mid -> loadStrict mid second)
                                                   in if IT.signBranch prefix then visit right left else visit left right
                                            )
                                     in case nodes graph of
                                          IntMap tree ->
                                            stBind
                                              (loadStrict DenseNoRoot tree)
                                              ( \roots ->
                                                  ST.bindE
                                                    (denseValidateBindingTreeOf state roots tree)
                                                    (\_ -> denseKindTree state tree)
                                              )
                                )
                          )
                    )
              )
        )

denseGetNode :: forall s. DenseValidation s -> Int -> ST s (Maybe Node)
denseGetNode (DenseValidation graph low high table _ _ _ _) n =
  if ((n < low) || (high < n))
    then stReturn Nothing
    else
      stBind
        (readDense low table n)
        ( \entry -> case entry of
            IntMapTip _ value -> stReturn (Just value)
            _ -> stReturn Nothing
        )

denseRequire :: forall s. DenseValidation s -> Int -> ST s (Either String Node)
denseRequire state n =
  stBind
    (denseGetNode state n)
    ( \answer ->
        case answer of
          Nothing -> ST.failE ("missing graph node " ++ showInt n)
          Just value -> ST.pureE value
    )

denseBindingVisitSlot :: forall s. DenseValidation s -> Int -> Int -> ST s Int
denseBindingVisitSlot state@(DenseValidation _ _ _ _ firstChild _ starts ends) slot position =
  stBind
    (writeDenseInt 0 starts slot position)
    ( \_ ->
        stBind
          (readSTArray firstChild slot)
          ( \child ->
              stBind
                (denseBindingSiblings state (position + 1) child)
                (\end -> stBind (writeDenseInt 0 ends slot end) (\_ -> stReturn end))
          )
    )

denseBindingSiblings :: forall s. DenseValidation s -> Int -> Int -> ST s Int
denseBindingSiblings state@(DenseValidation _ _ _ _ _ _ _ ends) position childSlot =
  if childSlot < 0
    then stReturn position
    else
      stBind
        (readSTArray ends childSlot)
        ( \nextSibling ->
            stBind
              (denseBindingVisitSlot state childSlot position)
              (\nextPos -> denseBindingSiblings state nextPos nextSibling)
        )

denseContains :: forall s. DenseValidation s -> Int -> Int -> ST s Bool
denseContains (DenseValidation _ low _ _ _ _ starts ends) ancestor n =
  stBind
    (readDense low starts ancestor)
    ( \a ->
        stBind
          (readDense low ends ancestor)
          (\b -> stBind (readDense low starts n) (\p -> stReturn ((a <= p) && (p < b))))
    )

denseStructurally ::
  forall s.
  DenseValidation s ->
  Int ->
  IntSet ->
  [Int] ->
  ST s (Either String Bool)
denseStructurally state@(DenseValidation graph _ _ _ _ _ _ _) wanted seen pending =
  case pending of
    [] -> ST.pureE False
    original : rest ->
      let n = resolve graph original
       in if (n == wanted)
            then ST.pureE True
            else
              ST.bindE
                (denseRequire state n)
                ( \v ->
                    if IS.member n seen
                      then denseStructurally state wanted seen rest
                      else
                        denseStructurally
                          state
                          wanted
                          (IS.insert n seen)
                          (L.append (children (tag v)) rest)
                )

data DenseRoots = DenseNoRoot | DenseOneRoot Int | DenseManyRoots

denseRecordRoot :: DenseRoots -> Int -> Node -> DenseRoots
denseRecordRoot roots n node = case binder node of
  Nothing -> case roots of
    DenseNoRoot -> seq n (DenseOneRoot n)
    _ -> DenseManyRoots
  Just _ -> roots

denseValidateBindingTreeOf :: forall s. DenseValidation s -> DenseRoots -> IntMapTree Node -> ST s (Either String ())
denseValidateBindingTreeOf state@(DenseValidation _ low _ _ _ _ _ _) roots tree = case roots of
  DenseOneRoot root ->
    ST.bindE
      (denseValidateDescendantsTree state tree)
      ( \size ->
          stBind
            (denseBindingVisitSlot state (root - low) 0)
            ( \count ->
                if count == size
                  then ST.pureE ()
                  else ST.failE "cyclic binding tree"
            )
      )
  _ -> ST.failE "graph must have one binding root"

-- Each structural edge is checked even if the child's kind is already cached.
denseChild :: forall s. DenseValidation s -> Int -> Int -> ST s (Either String DenseKindState)
denseChild state@(DenseValidation graph _ _ _ _ _ _ _) parent original =
  let n = resolve graph original
   in ST.bindE
        (denseRequire state n)
        ( \v ->
            if isGen (tag v)
              then ST.failE "gen nodes cannot be structural children"
              else case binder v of
                Nothing -> ST.failE "structural child has no binder"
                Just b ->
                  stBind
                    (denseContains state b parent)
                    ( \dominated ->
                        if dominated
                          then denseKind state n v
                          else ST.failE "ill-dominated type graph"
                    )
        )

denseKindBinder :: forall s. DenseValidation s -> Int -> Node -> ST s (Either String ())
denseKindBinder state n v =
  case binder v of
    Nothing -> ST.check (isGen (tag v)) "binding root must be a gen node"
    Just b ->
      ST.bindE
        (denseRequire state b)
        ( \parent ->
            if isGen (tag parent)
              then ST.pureE ()
              else case state of
                DenseValidation graph low _ _ _ states _ _ ->
                  -- An open state denotes a structural ancestor on this
                  -- DFS stack. That path already witnesses containment.
                  stBind
                    (readDense low states b)
                    ( \st ->
                        let active = case st of DenseActive -> True; _ -> False
                         in if active || L.any (\child -> resolve graph child == n) (children (tag parent))
                              then ST.pureE ()
                              else
                                ST.bindE
                                  (denseStructurally state n IS.empty [b])
                                  (\found -> ST.check found typeBinderContainmentError)
                    )
        )

denseKindValue :: DenseKindState -> Kind
denseKindValue state =
  case state of
    DenseKind kind -> kind
    _ -> Star

denseIsStar :: DenseKindState -> Bool
denseIsStar state =
  case state of
    DenseStar -> True
    DenseKind kind -> equalKind kind Star
    _ -> False

denseKind :: forall s. DenseValidation s -> Int -> Node -> ST s (Either String DenseKindState)
denseKind state@(DenseValidation _ low _ _ _ states _ _) n v =
  stBind
    (readDense low states n)
    ( \st ->
        case st of
          DenseActive -> ST.failE "infinite type (occurs check)"
          DenseUnvisited ->
            stBind
              (writeDense low states n DenseActive)
              ( \_ ->
                  ST.bindE
                    (denseKindBinder state n v)
                    ( \_ ->
                        ST.bindE
                          (denseTagKind state n v)
                          ( \done ->
                              stBind
                                (writeDense low states n done)
                                (\_ -> ST.pureE done)
                          )
                    )
              )
          _ -> ST.pureE st
    )

denseTagKind :: forall s. DenseValidation s -> Int -> Node -> ST s (Either String DenseKindState)
denseTagKind state n v =
  case tag v of
    GBot -> ST.pureE DenseStar
    GBotK kind -> ST.pureE (DenseKind kind)
    GTyCon name kind -> ST.pureE (DenseKind kind)
    GSkolem identity kind -> ST.pureE (DenseKind kind)
    GGen child ->
      if equalFlag (flag v) Flexible
        then denseChild state n child
        else ST.failE "gen nodes must be flexible"
    GArr a b ->
      ST.bindE
        (denseChild state n a)
        ( \ka ->
            ST.bindE
              (denseChild state n b)
              ( \kb ->
                  if (denseIsStar ka && denseIsStar kb)
                    then ST.pureE DenseStar
                    else ST.failE "function types require kind * arguments"
              )
        )
    GCon name children ->
      denseAllStarChildren state n [] children
    GTyApp function argument ->
      ST.bindE
        (denseChild state n function)
        ( \kf ->
            ST.bindE
              (denseChild state n argument)
              ( \ka ->
                  case applyKind (denseKindValue kf) (denseKindValue ka) of
                    Left err -> ST.failE err
                    Right kind -> ST.pureE (DenseKind kind)
              )
        )

validateSparse :: Graph -> Either String ()
validateSparse graph =
  bindE
    (kindsAt graph (IM.keys (nodes graph)))
    ( \kinds ->
        bindE
          (bindingIntervals graph)
          ( \intervals ->
              bindE
                (mapE_ (validateNodeBinder graph) (IM.toList (nodes graph)))
                ( \ignored ->
                    bindE
                      (mapE_ (validateEdges graph intervals) (IM.toList (nodes graph)))
                      (\ignored2 -> Right ())
                )
          )
    )

tagDescription :: GTag -> String
tagDescription t =
  case t of
    GBot -> "Bot"
    GBotK kind -> ("BotK (" ++ (prettyKind kind ++ ")"))
    GArr a b -> ("Arr " ++ (showInt a ++ (" " ++ showInt b)))
    GCon name arguments ->
      ("Con \"" ++ (name ++ ("\" [" ++ (L.intercalate "," (L.map showInt arguments) ++ "]"))))
    GTyCon name kind -> ("TyCon \"" ++ (name ++ ("\" (" ++ (prettyKind kind ++ ")"))))
    GSkolem identity kind ->
      ("Skolem " ++ (showInt identity ++ (" (" ++ (prettyKind kind ++ ")"))))
    GTyApp f a -> ("TyApp " ++ (showInt f ++ (" " ++ showInt a)))
    GGen n -> ("Gen " ++ showInt n)

typeMismatch :: GTag -> GTag -> Either String (GTag, [(Int, Int)])
typeMismatch a b =
  Left ("type constructor mismatch: " ++ (tagDescription a ++ (" versus " ++ tagDescription b)))

data PrettyState = PrettyState (IntMap String) Int (IntMap String) Int Int

prettyNodeBudget :: Int
prettyNodeBudget = 64

emptyPrettyState :: PrettyState
emptyPrettyState = PrettyState IM.empty 0 IM.empty 0 prettyNodeBudget

withPrettyBudget :: Int -> PrettyState -> PrettyState
withPrettyBudget limit (PrettyState vars nextVar skolems nextSkolem _) =
  PrettyState vars nextVar skolems nextSkolem limit

prettyBudget :: PrettyState -> Int
prettyBudget (PrettyState _ _ _ _ remaining) = remaining

consumePrettyBudget :: PrettyState -> Maybe PrettyState
consumePrettyBudget (PrettyState vars nextVar skolems nextSkolem remaining) =
  if remaining <= 0
    then Nothing
    else Just (PrettyState vars nextVar skolems nextSkolem (remaining - 1))

prettyLetter :: Int -> String
prettyLetter index =
  let base = stringFromCode (97 + remInt index 26)
      round = quotInt index 26
   in if round == 0 then base else base ++ showInt round

nameBottom :: Int -> PrettyState -> (String, PrettyState)
nameBottom identity state@(PrettyState vars nextVar skolems nextSkolem remaining) =
  case IM.lookup identity vars of
    Just name -> (name, state)
    Nothing ->
      let name = prettyLetter nextVar
       in (name, PrettyState (IM.insert identity name vars) (nextVar + 1) skolems nextSkolem remaining)

nameSkolem :: Int -> PrettyState -> (String, PrettyState)
nameSkolem identity state@(PrettyState vars nextVar skolems nextSkolem remaining) =
  case IM.lookup identity skolems of
    Just name -> ("Skolem " ++ name, state)
    Nothing ->
      let name = prettyLetter nextSkolem
       in ("Skolem " ++ name, PrettyState vars nextVar (IM.insert identity name skolems) (nextSkolem + 1) remaining)

allCommas :: String -> Int -> Int -> Bool
allCommas text index stop =
  if index >= stop
    then True
    else stringCodeAt text index == 44 && allCommas text (index + 1) stop

isTupleCon :: String -> Bool
isTupleCon name =
  let size = stringLength name
   in size >= 3 && stringCodeAt name 0 == 40 && stringCodeAt name (size - 1) == 41 && allCommas name 1 (size - 1)

collectTyAppSpine :: Graph -> IntSet -> Int -> Int -> [Int] -> (Int, [Int], IntSet)
collectTyAppSpine graph visited depth rawId args =
  let rep = resolve graph rawId
   in if depth <= 0 || IS.member rep visited
        then (rep, args, visited)
        else case IM.lookup rep (nodes graph) of
          Just node -> case tag node of
            GTyApp f x -> collectTyAppSpine graph (IS.insert rep visited) (depth - 1) f (x : args)
            GGen body -> collectTyAppSpine graph (IS.insert rep visited) (depth - 1) body args
            _ -> (rep, args, visited)
          Nothing -> (rep, args, visited)

prettyNodes :: Graph -> IntSet -> Int -> Int -> PrettyState -> [Int] -> ([String], PrettyState)
prettyNodes graph visited depth prec state items =
  case items of
    [] -> ([], state)
    first : rest ->
      if prettyBudget state <= 0
        then (["..."], state)
        else case prettyNode graph visited depth prec state first of
          (rendered, s1) ->
            case prettyNodes graph visited depth prec s1 rest of
              (more, s2) -> (rendered : more, s2)

prettyConApp :: Graph -> IntSet -> Int -> Int -> PrettyState -> String -> [Int] -> (String, PrettyState)
prettyConApp graph visited depth prec state name args =
  if eqString name "->"
    then case args of
      [] -> ("(->)", state)
      [dom, cod] ->
        case prettyNode graph visited depth 1 state dom of
          (domStr, s1) ->
            case prettyNode graph visited depth 0 s1 cod of
              (codStr, s2) ->
                let rendered = domStr ++ (" -> " ++ codStr)
                 in (if prec >= 1 then "(" ++ (rendered ++ ")") else rendered, s2)
      _ ->
        case prettyNodes graph visited depth 2 state args of
          (argStrs, s1) ->
            let rendered = "(->) " ++ L.intercalate " " argStrs
             in (if prec >= 2 then "(" ++ (rendered ++ ")") else rendered, s1)
    else
      if eqString name "[]" && L.length args == 1
        then case args of
          elemId : _ ->
            case prettyNode graph visited depth 0 state elemId of
              (elemStr, s1) -> ("[" ++ (elemStr ++ "]"), s1)
          [] -> ("[]", state)
        else
          if isTupleCon name && L.length args == stringLength name - 1
            then case prettyNodes graph visited depth 0 state args of
              (elemStrs, s1) -> ("(" ++ (L.intercalate ", " elemStrs ++ ")"), s1)
            else
              if L.null args
                then (name, state)
                else case prettyNodes graph visited depth 2 state args of
                  (argStrs, s1) ->
                    let rendered = name ++ (" " ++ L.intercalate " " argStrs)
                     in (if prec >= 2 then "(" ++ (rendered ++ ")") else rendered, s1)

prettyNode :: Graph -> IntSet -> Int -> Int -> PrettyState -> Int -> (String, PrettyState)
prettyNode graph visited depth prec state rawId =
  let rep = resolve graph rawId
   in if depth <= 0
        then ("...", state)
        else
          if IS.member rep visited
            then ("<cycle>", state)
            else case consumePrettyBudget state of
              Nothing -> ("...", state)
              Just nextState -> case IM.lookup rep (nodes graph) of
                Nothing -> ("_" ++ showInt rep, nextState)
                Just node ->
                  let nextVisited = IS.insert rep visited
                      nextDepth = depth - 1
                   in case tag node of
                        GBot -> nameBottom rep nextState
                        GBotK _ -> nameBottom rep nextState
                        GSkolem sid _ ->
                          case nameSkolem sid nextState of
                            (label, s1) ->
                              (if prec >= 2 then "(" ++ (label ++ ")") else label, s1)
                        GGen body -> prettyNode graph nextVisited nextDepth prec nextState body
                        GArr dom cod ->
                          case prettyNode graph nextVisited nextDepth 1 nextState dom of
                            (domStr, s1) ->
                              case prettyNode graph nextVisited nextDepth 0 s1 cod of
                                (codStr, s2) ->
                                  let rendered = domStr ++ (" -> " ++ codStr)
                                   in (if prec >= 1 then "(" ++ (rendered ++ ")") else rendered, s2)
                        GTyCon name _ -> (if eqString name "->" then "(->)" else name, nextState)
                        GCon name args -> prettyConApp graph nextVisited nextDepth prec nextState name args
                        GTyApp fn arg ->
                          case collectTyAppSpine graph nextVisited nextDepth fn [arg] of
                            (headId, argIds, spineVisited) ->
                              let renderApp =
                                    case prettyNode graph spineVisited nextDepth 2 nextState headId of
                                      (headStr, s1) ->
                                        case prettyNodes graph spineVisited nextDepth 2 s1 argIds of
                                          (argStrs, s2) ->
                                            let rendered = L.intercalate " " (headStr : argStrs)
                                             in (if prec >= 2 && L.not (L.null argIds) then "(" ++ (rendered ++ ")") else rendered, s2)
                               in case IM.lookup headId (nodes graph) of
                                    Just headNode -> case tag headNode of
                                      GTyCon name _ -> prettyConApp graph spineVisited nextDepth prec nextState name argIds
                                      GCon name baseArgs -> prettyConApp graph spineVisited nextDepth prec nextState name (L.append baseArgs argIds)
                                      _ -> renderApp
                                    Nothing -> renderApp

prettyGraphType :: Graph -> Int -> String
prettyGraphType graph nodeId = L.fst (prettyNode graph IS.empty 32 0 emptyPrettyState nodeId)

prettyGraphMismatch :: Graph -> Int -> Int -> Either String (GTag, [(Int, Int)])
prettyGraphMismatch graph leftId rightId =
  case prettyNode graph IS.empty 32 0 emptyPrettyState leftId of
    (leftStr, s1) ->
      case prettyNode graph IS.empty 32 0 (withPrettyBudget prettyNodeBudget s1) rightId of
        (rightStr, _) -> Left ("type constructor mismatch: " ++ (leftStr ++ (" versus " ++ rightStr)))

tagEquations :: GTag -> GTag -> Either String (GTag, [(Int, Int)])
tagEquations = tagEquationsWith typeMismatch

tagEquationsWith ::
  (GTag -> GTag -> Either String (GTag, [(Int, Int)])) ->
  GTag ->
  GTag ->
  Either String (GTag, [(Int, Int)])
tagEquationsWith mismatch a b =
  if (isGen a || isGen b)
    then Left "cannot unify generalization nodes"
    else
      if isBottom a
        then Right (b, [])
        else
          if isBottom b
            then Right (a, [])
            else case a of
              GArr x y ->
                case b of
                  GArr z w -> Right (a, [(x, z), (y, w)])
                  _ -> mismatch a b
              GCon c xs ->
                case b of
                  GCon d ys ->
                    if (eqString c d && (L.length xs == L.length ys))
                      then Right (a, L.zip xs ys)
                      else mismatch a b
                  _ -> mismatch a b
              GTyCon c k ->
                case b of
                  GTyCon d l ->
                    if (eqString c d && equalKind k l)
                      then Right (a, [])
                      else mismatch a b
                  _ -> mismatch a b
              GSkolem c k ->
                case b of
                  GSkolem d l ->
                    if ((c == d) && equalKind k l)
                      then Right (a, [])
                      else mismatch a b
                  _ -> mismatch a b
              GTyApp f x ->
                case b of
                  GTyApp h y -> Right (a, [(f, h), (x, y)])
                  _ -> mismatch a b
              _ -> mismatch a b

firstOrder :: IntMap Kind -> Graph -> (Int, Int) -> Either String Graph
firstOrder = firstOrderWith typeMismatch

firstOrderPretty :: IntMap Kind -> Graph -> (Int, Int) -> Either String Graph
firstOrderPretty = firstOrderCore prettyGraphMismatch prettyKind

firstOrderWith ::
  (GTag -> GTag -> Either String (GTag, [(Int, Int)])) ->
  IntMap Kind ->
  Graph ->
  (Int, Int) ->
  Either String Graph
firstOrderWith mismatch =
  firstOrderCore (\g a b -> mismatch (tag (nodeAtRepresentative g a a)) (tag (nodeAtRepresentative g b b))) kindDescription

firstOrderCore ::
  (Graph -> Int -> Int -> Either String (GTag, [(Int, Int)])) ->
  (Kind -> String) ->
  IntMap Kind ->
  Graph ->
  (Int, Int) ->
  Either String Graph
firstOrderCore mismatch formatKind kinds graph (left, right) =
  let a = resolve graph left
      old = nodeAtRepresentative graph a a
   in let b = resolve graph right
       in if (a == b)
            then Right graph
            else case IM.lookup a kinds of
              Nothing -> Left "missing unification kind"
              Just ka ->
                case IM.lookup b kinds of
                  Nothing -> Left "missing unification kind"
                  Just kb ->
                    if L.not (equalKind ka kb)
                      then
                        Left
                          ( "kind mismatch during unification: "
                              ++ (formatKind ka ++ (" versus " ++ formatKind kb))
                          )
                      else
                        bindE
                          (tagEquationsWith (\_ _ -> mismatch graph a b) (tag old) (tag (nodeAtRepresentative graph b b)))
                          ( \answer ->
                              case answer of
                                (newTag, equations) ->
                                  let winner = if (a < b) then a else b
                                   in let loser = if (a < b) then b else a
                                       in let next =
                                                mkGraph
                                                  ( insertNodeMap
                                                      winner
                                                      (mkNode newTag (binder old) (flag old))
                                                      (IM.delete loser (nodes graph))
                                                  )
                                                  (IM.insert loser winner (links graph))
                                                  (nextId graph)
                                           in foldE (firstOrderCore mismatch formatKind kinds) next equations
                          )

canonicalize :: Graph -> Graph
canonicalize graph =
  mkGraph
    ( mapNodes
        (\node -> mkNode (mapTag (resolve graph) (tag node)) (binder node) (flag node))
        (nodes graph)
    )
    (links graph)
    (nextId graph)

equationNodes :: (Int, Int) -> [Int]
equationNodes (a, b) = [a, b]

-- This query is used only after complete validation, on an alias-free graph
-- whose distinct ascending enumeration agrees with ordered-map lookup.
-- Validation already establishes the *-kind premises of arrows and legacy
-- constructors. Higher-kinded nodes, Gen roots and applications retain their
-- explicit kinds. Type-application graphs keep the existing shared kind cache,
-- avoiding repeated traversal of shared higher-kinded subgraphs.
validatedKind :: Graph -> Int -> Either String Kind
validatedKind = validatedKindUsing False

-- Each edge of the fully validated old graph and the new expansion already
-- satisfies its kind premises. Its result follows only the function spine.
-- Public callers can still request full validation of a type application.
validatedKindUsing :: Bool -> Graph -> Int -> Either String Kind
validatedKindUsing prepared graph identity =
  bindE
    (require graph identity)
    ( \node -> case tag node of
        GBot -> Right Star
        GBotK kind -> Right kind
        GTyCon _ kind -> Right kind
        GSkolem _ kind -> Right kind
        GArr _ _ -> Right Star
        GCon _ _ -> Right Star
        GGen root -> validatedKindUsing prepared graph root
        GTyApp function _ ->
          if prepared
            then
              bindE
                (validatedKindUsing True graph function)
                (\kind -> case kind of KArrow _ result -> Right result; _ -> kindAt graph identity)
            else kindAt graph identity
    )

simpleKindTag :: Node -> Bool
simpleKindTag node =
  case tag node of
    GTyApp function argument -> False
    _ -> True

orderedSimpleKinds :: [(Int, Node)] -> Bool
orderedSimpleKinds entries =
  case entries of
    [] -> True
    (first, node) : rest -> (simpleKindTag node && orderedSimpleKindsAfter first rest)

orderedSimpleKindsAfter :: Int -> [(Int, Node)] -> Bool
orderedSimpleKindsAfter previous entries =
  case entries of
    [] -> True
    (next, node) : rest ->
      ((previous < next) && (simpleKindTag node && orderedSimpleKindsAfter next rest))

-- Signed-order payload traversal plus a linear proof of every routing edge.
-- This replaces the temporary ascending-entry list and also rejects forged
-- prefixes whose sorted leaves would otherwise hide a missing-child error.
simpleKindTree :: IntMapTree Node -> Bool
simpleKindTree tree = case tree of
  IntMapNil -> True
  IntMapTip key node -> simpleKindTag node
  IntMapBin count prefix left right ->
    let reversed = IT.signBranch prefix
        first = if reversed then right else left
        second = if reversed then left else right
     in prefix
          /= 0
          && IM.childRouting (L.not reversed) prefix first
          && simpleKindTree first
          && IM.childRouting reversed prefix second
          && simpleKindTree second

simpleKinds :: IntMap Node -> Bool
simpleKinds (IntMap tree) = simpleKindTree tree

firstOrderValidated :: Graph -> Graph -> (Int, Int) -> Either String Graph
firstOrderValidated = firstOrderKindsUsing typeMismatch validatedKind

firstOrderValidatedPretty :: Graph -> Graph -> (Int, Int) -> Either String Graph
firstOrderValidatedPretty = firstOrderKindsPretty validatedKind

firstOrderKindsPretty :: (Graph -> Int -> Either String Kind) -> Graph -> Graph -> (Int, Int) -> Either String Graph
firstOrderKindsPretty = firstOrderKindsCore prettyGraphMismatch prettyKind

firstOrderKindsUsing ::
  (GTag -> GTag -> Either String (GTag, [(Int, Int)])) ->
  (Graph -> Int -> Either String Kind) ->
  Graph ->
  Graph ->
  (Int, Int) ->
  Either String Graph
firstOrderKindsUsing mismatch =
  firstOrderKindsCore (\g a b -> mismatch (tag (nodeAtRepresentative g a a)) (tag (nodeAtRepresentative g b b))) kindDescription

firstOrderKindsCore ::
  (Graph -> Int -> Int -> Either String (GTag, [(Int, Int)])) ->
  (Kind -> String) ->
  (Graph -> Int -> Either String Kind) ->
  Graph ->
  Graph ->
  (Int, Int) ->
  Either String Graph
firstOrderKindsCore mismatch formatKind lookupKind original graph (left, right) =
  let a = resolve graph left
      old = nodeAtRepresentative graph a a
   in let b = resolve graph right
       in if (a == b)
            then Right graph
            else
              bindE
                (lookupKind original a)
                ( \ka ->
                    bindE
                      (lookupKind original b)
                      ( \kb ->
                          if L.not (equalKind ka kb)
                            then
                              Left
                                ( "kind mismatch during unification: "
                                    ++ (formatKind ka ++ (" versus " ++ formatKind kb))
                                )
                            else
                              bindE
                                (tagEquationsWith (\_ _ -> mismatch graph a b) (tag old) (tag (nodeAtRepresentative graph b b)))
                                ( \answer ->
                                    case answer of
                                      (newTag, equations) ->
                                        let winner = if (a < b) then a else b
                                         in let loser = if (a < b) then b else a
                                             in let next =
                                                      mkGraph
                                                        ( insertNodeMap
                                                            winner
                                                            (mkNode newTag (binder old) (flag old))
                                                            (IM.delete loser (nodes graph))
                                                        )
                                                        (IM.insert loser winner (links graph))
                                                        (nextId graph)
                                                 in foldE (firstOrderKindsCore mismatch formatKind lookupKind original) next equations
                                )
                      )
                )

checkedFirstOrder :: [(Int, Int)] -> Graph -> Either String Graph
checkedFirstOrder = checkedFirstOrderUsing False

checkedFirstOrderSimple :: Bool -> [(Int, Int)] -> Graph -> Either String Graph
checkedFirstOrderSimple pretty equations before =
  bindE
    ( mapE_
        (\n -> bindE (require before n) (\ignored -> Right ()))
        (L.concatMap equationNodes equations)
    )
    (\checked -> foldE (if pretty then firstOrderValidatedPretty before else firstOrderValidated before) before equations)

checkedFirstOrderGeneral :: Bool -> [(Int, Int)] -> Graph -> Either String Graph
checkedFirstOrderGeneral pretty equations before =
  bindE
    (kindsAt before (L.concatMap equationNodes equations))
    (\kinds -> foldE (if pretty then firstOrderPretty kinds else firstOrder kinds) before equations)

checkedFirstOrderUsing :: Bool -> [(Int, Int)] -> Graph -> Either String Graph
-- The preceding eager kind traversal checks every input identity before
-- any merge. Preserve that error priority even when an earlier pair would
-- fail constructor/kind equality. All structural premises were validated.
checkedFirstOrderUsing pretty equations before =
  if (IM.null (links before) && simpleKinds (nodes before))
    then checkedFirstOrderSimple pretty equations before
    else checkedFirstOrderGeneral pretty equations before

unaryArrowKind :: Kind
unaryArrowKind = KArrow Star Star

arrowKind :: Kind
arrowKind = KArrow Star unaryArrowKind

arrowParts :: Graph -> GTag -> Maybe (Int, Int)
arrowParts graph current =
  case current of
    GArr domain codomain -> Just (domain, codomain)
    GTyApp applied codomain ->
      case IM.lookup (resolve graph applied) (nodes graph) of
        Just appliedNode ->
          case tag appliedNode of
            GTyApp constructor domain ->
              case IM.lookup (resolve graph constructor) (nodes graph) of
                Just conNode ->
                  case tag conNode of
                    GTyCon name kind ->
                      if eqString name "->" && equalKind kind arrowKind
                        then Just (domain, codomain)
                        else Nothing
                    _ -> Nothing
                Nothing -> Nothing
            _ -> Nothing
        Nothing -> Nothing
    _ -> Nothing

dropKindArrows :: Int -> Kind -> Maybe Kind
dropKindArrows count kind =
  if count <= 0
    then Just kind
    else case kind of
      KArrow _ result -> dropKindArrows (count - 1) result
      Star -> Nothing

nodeKindSpine :: Graph -> IntSet -> Int -> Int -> Maybe Kind
nodeKindSpine graph seen drops rawId =
  let identity = resolve graph rawId
   in if IS.member identity seen
        then Nothing
        else case IM.lookup identity (nodes graph) of
          Nothing -> Nothing
          Just node ->
            case tag node of
              GBot -> dropKindArrows drops Star
              GBotK k -> dropKindArrows drops k
              GArr _ _ -> dropKindArrows drops Star
              GCon _ _ -> dropKindArrows drops Star
              GTyCon _ k -> dropKindArrows drops k
              GSkolem _ k -> dropKindArrows drops k
              GTyApp fn _ ->
                let nextDrops = drops + 1
                 in seq nextDrops (nodeKindSpine graph (IS.insert identity seen) nextDrops fn)
              GGen _ -> Nothing

nodeKind :: Graph -> Int -> Maybe Kind
nodeKind graph rawId = nodeKindSpine graph IS.empty 0 rawId

expandArrowNode :: Int -> Graph -> Maybe (Graph, (Int, Node), [(Int, Node)])
expandArrowNode rawId graph =
  let identity = resolve graph rawId
   in case IM.lookup identity (nodes graph) of
        Nothing -> Nothing
        Just old ->
          case tag old of
            GArr domain codomain ->
              let conId = nextId graph
                  appId = L.advanceIdentity conId 1
                  nextFresh = L.advanceIdentity appId 1
               in if IM.member conId (nodes graph)
                    || IM.member conId (links graph)
                    || IM.member appId (nodes graph)
                    || IM.member appId (links graph)
                    then Nothing
                    else
                      let conNode = mkNode (GTyCon "->" arrowKind) (Just appId) Rigid
                          appNode = mkNode (GTyApp conId domain) (Just identity) Rigid
                          newArrNode = mkNode (GTyApp appId codomain) (binder old) (flag old)
                          updatedNodes =
                            insertNodeMap
                              appId
                              appNode
                              ( insertNodeMap
                                  conId
                                  conNode
                                  (insertNodeMap identity newArrNode (nodes graph))
                              )
                          updated = mkGraph updatedNodes (links graph) nextFresh
                       in Just (updated, (identity, newArrNode), [(conId, conNode), (appId, appNode)])
            _ -> Nothing

expandArrowNodesVisit :: [Int] -> Graph -> Bool -> Maybe Graph
expandArrowNodesVisit pending current changed =
  case pending of
    [] -> if changed then Just current else Nothing
    rawId : rest ->
      case expandArrowNode rawId current of
        Nothing -> expandArrowNodesVisit rest current changed
        Just (nextG, _, _) ->
          seq (strictGraph nextG) (expandArrowNodesVisit rest nextG True)

expandArrowNodes :: [Int] -> Graph -> Maybe Graph
expandArrowNodes arrIds before = expandArrowNodesVisit arrIds before False

canSupplyArrowSteps :: Graph -> Int -> Bool
canSupplyArrowSteps graph count =
  let current = nextId graph
   in current <= 0 || count <= quotInt (9223372036854775807 - current) 2

canSupplyArrowBatch :: Graph -> [Int] -> Bool
canSupplyArrowBatch graph arrIds = canSupplyArrowSteps graph (L.length arrIds)

repInMap :: IntMap Int -> Int -> Int
repInMap parents identity =
  case IM.lookup identity parents of
    Nothing -> identity
    Just next -> repInMap parents next

canMatchArrowApp :: Graph -> IntMap Int -> Int -> Maybe (Int, Maybe Int)
canMatchArrowApp graph parents fn =
  let identity = repInMap parents (resolve graph fn)
   in case IM.lookup identity (nodes graph) of
        Nothing -> Nothing
        Just node ->
          case tag node of
            GBotK kind ->
              if equalKind kind unaryArrowKind
                then Just (identity, Nothing)
                else Nothing
            GTyApp innerFn innerArg ->
              let headId = repInMap parents (resolve graph innerFn)
               in case IM.lookup headId (nodes graph) of
                    Nothing -> Nothing
                    Just headNode ->
                      case tag headNode of
                        GTyCon name kind ->
                          if eqString name "->" && equalKind kind arrowKind
                            then Just (identity, Just innerArg)
                            else Nothing
                        GBotK kind ->
                          if equalKind kind arrowKind
                            then Just (identity, Just innerArg)
                            else Nothing
                        _ -> Nothing
            _ -> Nothing

reverseArrowIds :: [Int] -> [Int] -> [Int]
reverseArrowIds acc items =
  case items of
    [] -> acc
    first : rest -> reverseArrowIds (first : acc) rest

findArrowAppConflicts :: Graph -> [(Int, Int)] -> [Int]
findArrowAppConflicts graph equations =
  reverseArrowIds [] (findArrowAppConflictsVisit graph IM.empty IM.empty IS.empty [] equations)

findArrowAppConflictsVisit ::
  Graph ->
  IntMap Int ->
  IntMap Int ->
  IntSet ->
  [Int] ->
  [(Int, Int)] ->
  [Int]
findArrowAppConflictsVisit graph parents headDoms seen found pending =
  case pending of
    [] -> found
    (left, right) : rest ->
      let a = repInMap parents (resolve graph left)
          b = repInMap parents (resolve graph right)
       in if a == b
            then findArrowAppConflictsVisit graph parents headDoms seen found rest
            else case (IM.lookup a (nodes graph), IM.lookup b (nodes graph)) of
              (Just nodeA, Just nodeB) ->
                let ta = tag nodeA
                    tb = tag nodeB
                 in if isGen ta || isGen tb
                      then found
                      else case (nodeKind graph a, nodeKind graph b) of
                        (Just ka, Just kb) ->
                          if L.not (equalKind ka kb)
                            then found
                            else
                              if isBottom ta
                                then
                                  let nextParents = IM.insert a b parents
                                   in case IM.lookup a headDoms of
                                        Nothing ->
                                          seq
                                            (forceIntMap nextParents)
                                            (findArrowAppConflictsVisit graph nextParents headDoms seen found rest)
                                        Just domA ->
                                          case tb of
                                            GTyApp innerFn domB ->
                                              let headId = repInMap nextParents (resolve graph innerFn)
                                               in case IM.lookup headId (nodes graph) of
                                                    Just headNode ->
                                                      case tag headNode of
                                                        GTyCon name kind ->
                                                          if eqString name "->" && equalKind kind arrowKind
                                                            then
                                                              seq
                                                                (forceIntMap nextParents)
                                                                (findArrowAppConflictsVisit graph nextParents headDoms seen found ((domA, domB) : rest))
                                                            else found
                                                        GBotK kind ->
                                                          if equalKind kind arrowKind
                                                            then
                                                              seq
                                                                (forceIntMap nextParents)
                                                                (findArrowAppConflictsVisit graph nextParents headDoms seen found ((domA, domB) : rest))
                                                            else found
                                                        _ -> found
                                                    Nothing -> found
                                            GBotK _ ->
                                              case IM.lookup b headDoms of
                                                Nothing ->
                                                  let nextHeadDoms = IM.insert b domA headDoms
                                                   in seq
                                                        (forceIntMap nextParents)
                                                        (seq (forceIntMap nextHeadDoms) (findArrowAppConflictsVisit graph nextParents nextHeadDoms seen found rest))
                                                Just domB ->
                                                  seq
                                                    (forceIntMap nextParents)
                                                    (findArrowAppConflictsVisit graph nextParents headDoms seen found ((domA, domB) : rest))
                                            _ -> found
                                else
                                  if isBottom tb
                                    then
                                      let nextParents = IM.insert b a parents
                                       in case IM.lookup b headDoms of
                                            Nothing ->
                                              seq
                                                (forceIntMap nextParents)
                                                (findArrowAppConflictsVisit graph nextParents headDoms seen found rest)
                                            Just domB ->
                                              case ta of
                                                GTyApp innerFn domA ->
                                                  let headId = repInMap nextParents (resolve graph innerFn)
                                                   in case IM.lookup headId (nodes graph) of
                                                        Just headNode ->
                                                          case tag headNode of
                                                            GTyCon name kind ->
                                                              if eqString name "->" && equalKind kind arrowKind
                                                                then
                                                                  seq
                                                                    (forceIntMap nextParents)
                                                                    (findArrowAppConflictsVisit graph nextParents headDoms seen found ((domA, domB) : rest))
                                                                else found
                                                            GBotK kind ->
                                                              if equalKind kind arrowKind
                                                                then
                                                                  seq
                                                                    (forceIntMap nextParents)
                                                                    (findArrowAppConflictsVisit graph nextParents headDoms seen found ((domA, domB) : rest))
                                                                else found
                                                            _ -> found
                                                        Nothing -> found
                                                _ -> found
                                    else case ta of
                                      GArr x y -> case tb of
                                        GArr z w ->
                                          let nextParents = IM.insert b a parents
                                           in seq
                                                (forceIntMap nextParents)
                                                (findArrowAppConflictsVisit graph nextParents headDoms seen found ((x, z) : (y, w) : rest))
                                        GTyApp fn w -> case canMatchArrowApp graph parents fn of
                                          Nothing -> found
                                          Just (fnRep, extraDom) ->
                                            let nextParents = IM.insert a b parents
                                                nextSeen = IS.insert a seen
                                                nextFound = if IS.member a seen then found else a : found
                                             in case extraDom of
                                                  Just d ->
                                                    seq
                                                      (forceIntMap nextParents)
                                                      ( seq
                                                          nextSeen
                                                          ( seq
                                                              nextFound
                                                              (findArrowAppConflictsVisit graph nextParents headDoms nextSeen nextFound ((x, d) : (y, w) : rest))
                                                          )
                                                      )
                                                  Nothing ->
                                                    case IM.lookup fnRep headDoms of
                                                      Nothing ->
                                                        let nextHeadDoms = IM.insert fnRep x headDoms
                                                         in seq
                                                              (forceIntMap nextParents)
                                                              ( seq
                                                                  (forceIntMap nextHeadDoms)
                                                                  ( seq
                                                                      nextSeen
                                                                      ( seq
                                                                          nextFound
                                                                          (findArrowAppConflictsVisit graph nextParents nextHeadDoms nextSeen nextFound ((y, w) : rest))
                                                                      )
                                                                  )
                                                              )
                                                      Just prevDom ->
                                                        seq
                                                          (forceIntMap nextParents)
                                                          ( seq
                                                              nextSeen
                                                              ( seq
                                                                  nextFound
                                                                  (findArrowAppConflictsVisit graph nextParents headDoms nextSeen nextFound ((x, prevDom) : (y, w) : rest))
                                                              )
                                                          )
                                        _ -> found
                                      GTyApp fn x -> case tb of
                                        GArr y w -> case canMatchArrowApp graph parents fn of
                                          Nothing -> found
                                          Just (fnRep, extraDom) ->
                                            let nextParents = IM.insert b a parents
                                                nextSeen = IS.insert b seen
                                                nextFound = if IS.member b seen then found else b : found
                                             in case extraDom of
                                                  Just d ->
                                                    seq
                                                      (forceIntMap nextParents)
                                                      ( seq
                                                          nextSeen
                                                          ( seq
                                                              nextFound
                                                              (findArrowAppConflictsVisit graph nextParents headDoms nextSeen nextFound ((d, y) : (x, w) : rest))
                                                          )
                                                      )
                                                  Nothing ->
                                                    case IM.lookup fnRep headDoms of
                                                      Nothing ->
                                                        let nextHeadDoms = IM.insert fnRep y headDoms
                                                         in seq
                                                              (forceIntMap nextParents)
                                                              ( seq
                                                                  (forceIntMap nextHeadDoms)
                                                                  ( seq
                                                                      nextSeen
                                                                      ( seq
                                                                          nextFound
                                                                          (findArrowAppConflictsVisit graph nextParents nextHeadDoms nextSeen nextFound ((x, w) : rest))
                                                                      )
                                                                  )
                                                              )
                                                      Just prevDom ->
                                                        seq
                                                          (forceIntMap nextParents)
                                                          ( seq
                                                              nextSeen
                                                              ( seq
                                                                  nextFound
                                                                  (findArrowAppConflictsVisit graph nextParents headDoms nextSeen nextFound ((prevDom, y) : (x, w) : rest))
                                                              )
                                                          )
                                        GTyApp gn y ->
                                          let nextParents = IM.insert b a parents
                                           in seq
                                                (forceIntMap nextParents)
                                                (findArrowAppConflictsVisit graph nextParents headDoms seen found ((fn, gn) : (x, y) : rest))
                                        _ -> found
                                      GCon c xs -> case tb of
                                        GCon d ys ->
                                          if eqString c d && L.length xs == L.length ys
                                            then
                                              let nextParents = IM.insert b a parents
                                               in seq
                                                    (forceIntMap nextParents)
                                                    (findArrowAppConflictsVisit graph nextParents headDoms seen found (L.append (L.zip xs ys) rest))
                                            else found
                                        _ -> found
                                      GTyCon c k -> case tb of
                                        GTyCon d l ->
                                          if eqString c d && equalKind k l
                                            then
                                              let nextParents = IM.insert b a parents
                                               in seq
                                                    (forceIntMap nextParents)
                                                    (findArrowAppConflictsVisit graph nextParents headDoms seen found rest)
                                            else found
                                        _ -> found
                                      GSkolem c k -> case tb of
                                        GSkolem d l ->
                                          if c == d && equalKind k l
                                            then
                                              let nextParents = IM.insert b a parents
                                               in seq
                                                    (forceIntMap nextParents)
                                                    (findArrowAppConflictsVisit graph nextParents headDoms seen found rest)
                                            else found
                                        _ -> found
                                      _ -> found
                        _ -> found
              _ -> found

unifyRaw :: [(Int, Int)] -> Graph -> Either String Graph
unifyRaw = unifyRawUsing False

unifyRawPretty :: [(Int, Int)] -> Graph -> Either String Graph
unifyRawPretty = unifyRawUsing True

unifyRawUsing :: Bool -> [(Int, Int)] -> Graph -> Either String Graph
unifyRawUsing pretty equations before =
  bindE
    (validateGraph before)
    (\ignored -> bindE (checkedFirstOrderUsing pretty equations before) (finishUnification before))

unify :: [(Int, Int)] -> Graph -> Either String Graph
unify = unifyUsing False

unifyPretty :: [(Int, Int)] -> Graph -> Either String Graph
unifyPretty = unifyUsing True

unifyUsing :: Bool -> [(Int, Int)] -> Graph -> Either String Graph
unifyUsing pretty equations before =
  bindE
    (validateGraph before)
    ( \_ ->
        if IM.null (links before) && simpleKinds (nodes before)
          then bindE (checkedFirstOrderSimple pretty equations before) (finishUnification before)
          else
            bindE
              ( mapE_
                  (\n -> bindE (require before n) (\_ -> Right ()))
                  (L.concatMap equationNodes equations)
              )
              (\_ -> unifyExpandingArrows pretty equations before)
    )

unifyExpandingArrows :: Bool -> [(Int, Int)] -> Graph -> Either String Graph
unifyExpandingArrows pretty equations before =
  case unifyExpandingArrowsBatch pretty equations False before of
    Right solved -> Right solved
    Left (usedBatch, message) ->
      if usedBatch
        then unifyExpandingArrowsSingle pretty equations before
        else Left message

unifyExpandingArrowsBatch :: Bool -> [(Int, Int)] -> Bool -> Graph -> Either (Bool, String) Graph
unifyExpandingArrowsBatch pretty equations usedBatch before =
  case checkedFirstOrderGeneral pretty equations before of
    Right skeleton ->
      case finishUnification before skeleton of
        Right solved -> Right solved
        Left message -> Left (usedBatch, message)
    Left message ->
      case findArrowAppConflicts before equations of
        [] -> Left (usedBatch, message)
        [singleId] ->
          if usedBatch && L.not (canSupplyArrowSteps before 1)
            then Left (True, message)
            else case expandArrowNode singleId before of
              Nothing -> Left (usedBatch, message)
              Just (expanded, _, _) -> unifyExpandingArrowsBatch pretty equations usedBatch expanded
        firstId : moreIds ->
          let batch = firstId : moreIds
           in if canSupplyArrowBatch before batch
                then case expandArrowNodes batch before of
                  Nothing -> Left (usedBatch, message)
                  Just expanded -> unifyExpandingArrowsBatch pretty equations True expanded
                else
                  if usedBatch && L.not (canSupplyArrowSteps before 1)
                    then Left (True, message)
                    else case expandArrowNode firstId before of
                      Nothing -> Left (usedBatch, message)
                      Just (expanded, _, _) -> unifyExpandingArrowsBatch pretty equations usedBatch expanded

unifyExpandingArrowsSingle :: Bool -> [(Int, Int)] -> Graph -> Either String Graph
unifyExpandingArrowsSingle pretty equations before =
  case checkedFirstOrderGeneral pretty equations before of
    Right skeleton -> finishUnification before skeleton
    Left message ->
      case findArrowAppConflicts before equations of
        [] -> Left message
        firstId : _ ->
          case expandArrowNode firstId before of
            Nothing -> Left message
            Just (expanded, _, _) -> unifyExpandingArrowsSingle pretty equations expanded

finishUnification :: Graph -> Graph -> Either String Graph
finishUnification before skeleton =
  bindE
    (rebind before (canonicalize skeleton))
    (\rebuilt -> bindE (validateGraph rebuilt) (\verified -> Right rebuilt))

graftedNodes :: Graph -> Graph -> IntSet
graftedNodes old skeleton =
  L.foldlStrict
    ( \seen ->
        \entry ->
          case entry of
            (n, v) ->
              if isBottom (tag v)
                then reachableVisit skeleton seen (children (tag (nodeAt skeleton n)))
                else seen
    )
    IS.empty
    (IM.toList (nodes old))

classesIndex :: Graph -> Graph -> IntMap [Int]
classesIndex old skeleton =
  L.foldlStrict
    (\classes -> \n -> IM.insertWith L.append (resolve skeleton n) [n] classes)
    IM.empty
    (IM.keys (nodes old))

parentsIndex :: Graph -> IntMap IntSet
parentsIndex graph =
  L.foldlStrict
    ( \index ->
        \entry ->
          case entry of
            (parent, node) ->
              L.foldlStrict
                ( \known ->
                    \child ->
                      let identity = resolve graph child
                       in let parents = IS.insert parent (IM.findWithDefault IS.empty identity known)
                           in seq parents (IM.insert identity parents known)
                )
                index
                (children (tag node))
    )
    IM.empty
    (IM.toList (nodes graph))

flagsIndex :: Graph -> IntMap [Int] -> IntMap Flag
flagsIndex old classes =
  IM.map
    ( \members ->
        if L.any (\n -> equalFlag (flag (nodeAt old n)) Rigid) members then Rigid else Flexible
    )
    classes

candidateIndex ::
  Graph ->
  Graph ->
  IntMap [Int] ->
  IntMap IntSet ->
  IntSet ->
  IntMap [Int]
candidateIndex old skeleton classes parents grafted =
  IM.mapWithKey
    ( \n ->
        \members ->
          let originalParents =
                L.foldlStrict
                  ( \seen ->
                      \member ->
                        case binder (nodeAt old member) of
                          Nothing -> seen
                          Just b -> IS.insert (resolve skeleton b) seen
                  )
                  IS.empty
                  members
           in IS.toList
                ( if IS.member n grafted
                    then IS.union originalParents (IM.findWithDefault IS.empty n parents)
                    else originalParents
                )
    )
    classes

bindingPath :: IntMap (Maybe Int) -> Int -> [Int]
bindingPath tree identity =
  case IM.lookup identity tree of
    Nothing -> [identity]
    Just Nothing -> [identity]
    Just (Just parent) -> identity : bindingPath tree parent

commonAncestor :: IntMap (Maybe Int) -> [Int] -> Either String (Maybe Int)
commonAncestor tree candidates =
  case candidates of
    [] -> Right Nothing
    first : rest ->
      case L.find
        ( \candidate ->
            L.all
              ( \other ->
                  L.any (\ancestor -> (ancestor == candidate)) (bindingPath tree other)
              )
              rest
        )
        (bindingPath tree first) of
        Nothing -> Left "binders have no common ancestor"
        Just ancestor -> Right (Just ancestor)

buildBindingTree ::
  IntMap [Int] ->
  IntMap [Int] ->
  Int ->
  IntMap (Maybe Int) ->
  IntMap Int ->
  IntSet ->
  Either String (IntMap (Maybe Int))
buildBindingTree candidates dependents total tree counts ready =
  case IS.minView ready of
    Nothing ->
      if (IM.size tree == total)
        then Right tree
        else Left "cyclic structure/binding dependencies"
    Just (identity, remaining) ->
      bindE
        (commonAncestor tree (IM.findWithDefault [] identity candidates))
        ( \parent ->
            case L.foldlStrict
              releaseDependency
              (counts, remaining)
              (IM.findWithDefault [] identity dependents) of
              (nextCounts, nextReady) ->
                buildBindingTree
                  candidates
                  dependents
                  total
                  (IM.insert identity parent tree)
                  nextCounts
                  nextReady
        )

releaseDependency :: (IntMap Int, IntSet) -> Int -> (IntMap Int, IntSet)
releaseDependency (counts, ready) child =
  let count = (IM.get child counts - 1)
   in strictPair
        (IM.insert child count counts)
        (if (count == 0) then IS.insert child ready else ready)

rebuildBinders :: IntMap [Int] -> IntMap IntSet -> Either String (IntMap (Maybe Int))
rebuildBinders candidates dependencies =
  let counts = IM.map IS.size dependencies
   in let ready = IS.fromList (IM.keys (IM.filter (\n -> (n == 0)) counts))
       in let dependents =
                L.foldlStrict
                  ( \index ->
                      \entry ->
                        case entry of
                          (n, ds) ->
                            L.foldlStrict
                              (\known -> \dependency -> IM.insertWith L.append dependency [n] known)
                              index
                              (IS.toList ds)
                  )
                  IM.empty
                  (IM.toList dependencies)
           in buildBindingTree candidates dependents (IM.size candidates) IM.empty counts ready

raisedBinderClimb :: Graph -> Graph -> Int -> Maybe Int -> Either String (Maybe Int)
raisedBinderClimb old skeleton wanted current =
  case current of
    Nothing -> Left "a node's binder cannot be lowered"
    Just parent ->
      if (resolve skeleton parent == wanted)
        then Right (Just parent)
        else raisedBinderClimb old skeleton wanted (binder (nodeAt old parent))

raisedBinder ::
  Graph ->
  Graph ->
  IntMap (Maybe Int) ->
  (Int, Node) ->
  Either String (Int, Maybe Int)
raisedBinder old skeleton tree (n, v) =
  case IM.lookup (resolve skeleton n) tree of
    Nothing -> Left "missing rebuilt binder"
    Just Nothing -> Right (n, Nothing)
    Just (Just wanted) ->
      bindE (raisedBinderClimb old skeleton wanted (binder v)) (\parent -> Right (n, parent))

checkOriginalPermission ::
  Graph ->
  IntMap Permission ->
  IntMap Permission ->
  IntMap Flag ->
  IntMap (Maybe Int) ->
  (Int, Node) ->
  Either String ()
checkOriginalPermission skeleton oldPermissions raisedPermissions newFlags up (identity, node) =
  let oldPermission = IM.get identity oldPermissions
   in let raisedPermission = IM.get identity raisedPermissions
       in let image = resolve skeleton identity
           in let lifted = IM.findWithDefault Nothing identity up
               in if ( isBottom (tag node)
                         && ( L.not (isBottom (tag (nodeAt skeleton identity)))
                                && L.not (equalPermission oldPermission Green)
                            )
                     )
                    then Left "cannot instantiate a rigid or protected type variable"
                    else
                      if (equalPermission oldPermission Red && L.not (equalMaybeInt (binder node) lifted))
                        then Left "cannot raise a protected type variable"
                        else
                          if ( equalPermission raisedPermission Red
                                 && L.not (equalFlag (flag node) (IM.get image newFlags))
                             )
                            then Left "cannot weaken a protected type variable"
                            else Right ()

checkMergePairs :: IntMap Permission -> IntMap (Maybe Int) -> [Int] -> Either String ()
checkMergePairs raisedPermissions up members =
  case members of
    [] -> Right ()
    first : rest ->
      bindE
        ( mapE_
            ( \other ->
                if ( equalMaybeInt
                       (IM.findWithDefault Nothing first up)
                       (IM.findWithDefault Nothing other up)
                       && ( equalPermission (IM.get first raisedPermissions) Red
                              || equalPermission (IM.get other raisedPermissions) Red
                          )
                   )
                  then Left "cannot merge distinct protected type variables"
                  else Right ()
            )
            rest
        )
        (\ignored -> checkMergePairs raisedPermissions up rest)

rebind :: Graph -> Graph -> Either String Graph
rebind old skeleton =
  case denseBounds old of
    Nothing -> rebindSparse old skeleton
    Just (low, high) -> rebindDense old skeleton low high

-- All tables share an offset. Graph identities themselves remain arbitrary
-- precision; the dense guard limits only the number of allocated cells.
-- Each finished binding-tree entry records its depth and component root.
-- densePlace finishes every candidate before reading either field.
data BinderLevel = BinderLevel Int Int

-- marks packs bit 0 = grafted (0|1) and bits 1..2 = placement colour (0|1|2).
data DenseRebinding s
  = DenseRebinding
      Graph
      Graph
      Int
      Int
      (STArray s (Maybe Node))
      (STArray s (Maybe Node))
      ( STArray
          s
          Int
      )
      ( STArray
          s
          [Int]
      )
      ( STArray
          s
          Flag
      )
      ( STArray
          s
          [Int]
      )
      ( STArray
          s
          ( Maybe
              Int
          )
      )
      ( STArray
          s
          BinderLevel
      )
      ( STArray
          s
          Int
      )
      ( STArray
          s
          ( Maybe
              Int
          )
      )
      ( STArray
          s
          ( Maybe
              Int
          )
      )

rebindDense :: Graph -> Graph -> Int -> Int -> Either String Graph
rebindDense old skeleton low high = runST (denseRebinding old skeleton low high)

denseRebinding :: forall s. Graph -> Graph -> Int -> Int -> ST s (Either String Graph)
denseRebinding old skeleton low high =
  let count = ((high - low) + 1)
   in stBind
        (newSTArray count Nothing)
        ( \oldNodes ->
            stBind
              (newSTArray count Nothing)
              ( \newNodes ->
                  stBind
                    (newSTArray count 0)
                    ( \images ->
                        stBind
                          (newSTArray count [])
                          ( \classes ->
                              stBind
                                (newSTArray count Flexible)
                                ( \flags ->
                                    stBind
                                      (newSTArray count [])
                                      ( \parents ->
                                          stBind
                                            (newSTArray count Nothing)
                                            ( \tree ->
                                                stBind
                                                  (newSTArray count (BinderLevel 0 low))
                                                  ( \depths ->
                                                      stBind
                                                        (newSTArray count 0)
                                                        ( \marks ->
                                                            stBind
                                                              (newSTArray count Nothing)
                                                              ( \oldBinders ->
                                                                  stBind
                                                                    (newSTArray count Nothing)
                                                                    ( \raised ->
                                                                        let state =
                                                                              DenseRebinding
                                                                                old
                                                                                skeleton
                                                                                low
                                                                                high
                                                                                oldNodes
                                                                                newNodes
                                                                                images
                                                                                classes
                                                                                flags
                                                                                parents
                                                                                tree
                                                                                depths
                                                                                marks
                                                                                oldBinders
                                                                                raised
                                                                         in let originals = IM.toList (nodes old)
                                                                             in let remaining =
                                                                                      IM.toList (nodes skeleton)
                                                                                 in stBind
                                                                                      ( denseLoadOriginals
                                                                                          state
                                                                                          originals
                                                                                      )
                                                                                      ( \loadedOld ->
                                                                                          stBind
                                                                                            ( denseLoadRemainings
                                                                                                state
                                                                                                remaining
                                                                                            )
                                                                                            ( \loadedNew ->
                                                                                                stBind
                                                                                                  ( denseMarkOriginals
                                                                                                      state
                                                                                                      originals
                                                                                                  )
                                                                                                  ( \marked ->
                                                                                                      ST.bindE
                                                                                                        ( densePlaceEntries
                                                                                                            state
                                                                                                            remaining
                                                                                                        )
                                                                                                        ( \placed ->
                                                                                                            ST.bindE
                                                                                                              ( denseFinalNodes
                                                                                                                  state
                                                                                                                  remaining
                                                                                                              )
                                                                                                              ( \final ->
                                                                                                                  ST.bindE
                                                                                                                    ( denseRaiseBinders
                                                                                                                        state
                                                                                                                        originals
                                                                                                                    )
                                                                                                                    ( \up ->
                                                                                                                        stBind
                                                                                                                          ( newDensePermissions
                                                                                                                              low
                                                                                                                              high
                                                                                                                              oldNodes
                                                                                                                              oldBinders
                                                                                                                              originals
                                                                                                                          )
                                                                                                                          ( \oldPermissions ->
                                                                                                                              stBind
                                                                                                                                ( raisedDensePermissions
                                                                                                                                    oldPermissions
                                                                                                                                    low
                                                                                                                                    high
                                                                                                                                    oldNodes
                                                                                                                                    oldBinders
                                                                                                                                    raised
                                                                                                                                    originals
                                                                                                                                )
                                                                                                                                ( \raisedPermissions ->
                                                                                                                                    ST.bindE
                                                                                                                                      ( denseCheckOriginals
                                                                                                                                          state
                                                                                                                                          oldPermissions
                                                                                                                                          raisedPermissions
                                                                                                                                          originals
                                                                                                                                      )
                                                                                                                                      ( \checked ->
                                                                                                                                          ST.bindE
                                                                                                                                            ( denseCheckMergeEntriesWith
                                                                                                                                                denseCheckClassMerges
                                                                                                                                                low
                                                                                                                                                classes
                                                                                                                                                raised
                                                                                                                                                raisedPermissions
                                                                                                                                                remaining
                                                                                                                                            )
                                                                                                                                            ( \merged ->
                                                                                                                                                ST.pureE
                                                                                                                                                  ( mkGraph
                                                                                                                                                      ( nodesFromDistinctAscList
                                                                                                                                                          final
                                                                                                                                                      )
                                                                                                                                                      ( links
                                                                                                                                                          skeleton
                                                                                                                                                      )
                                                                                                                                                      ( nextId
                                                                                                                                                          skeleton
                                                                                                                                                      )
                                                                                                                                                  )
                                                                                                                                            )
                                                                                                                                      )
                                                                                                                                )
                                                                                                                          )
                                                                                                                    )
                                                                                                              )
                                                                                                        )
                                                                                                  )
                                                                                            )
                                                                                      )
                                                                    )
                                                              )
                                                        )
                                                  )
                                            )
                                      )
                                )
                          )
                    )
              )
        )

denseTableNode :: forall s. Int -> STArray s (Maybe Node) -> Int -> ST s Node
denseTableNode low table n =
  stBind
    (readDense low table n)
    ( \entry ->
        case entry of
          Nothing -> panic ("missing graph node " ++ showInt n)
          Just v -> stReturn v
    )

denseLoadOriginal :: forall s. DenseRebinding s -> (Int, Node) -> ST s ()
denseLoadOriginal state (n, v) =
  case state of
    DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
      let image = resolve skeleton n
       in stBind
            (writeDense low oldNodes n (Just v))
            ( \node ->
                stBind
                  (writeDense low oldBinders n (binder v))
                  ( \bound ->
                      stBind
                        (writeDense low images n image)
                        ( \mapped ->
                            stBind
                              (readDense low classes image)
                              ( \previous ->
                                  stBind
                                    (writeDense low classes image (n : previous))
                                    ( \added ->
                                        if equalFlag (flag v) Rigid
                                          then writeDense low flags image Rigid
                                          else stReturn ()
                                    )
                              )
                        )
                  )
            )

denseLoadRemaining :: forall s. DenseRebinding s -> (Int, Node) -> ST s ()
denseLoadRemaining state (n, v) =
  case state of
    DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
      stBind
        (writeDense low newNodes n (Just v))
        (\node -> denseLoadParents low parents n (children (tag v)))

-- The visited array marks a union of graft descendants once, including when
-- many old bottom nodes become aliases of the same representative.
denseMarkOriginal :: forall s. DenseRebinding s -> (Int, Node) -> ST s ()
denseMarkOriginal state (n, v) =
  if L.not (isBottom (tag v))
    then stReturn ()
    else case state of
      DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
        stBind
          (readDense low images n)
          ( \image ->
              stBind
                (denseTableNode low newNodes image)
                (\result -> denseMarks state (children (tag result)))
          )

denseMark :: forall s. DenseRebinding s -> Int -> ST s ()
denseMark state n =
  case state of
    DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
      stBind
        (readDense low marks n)
        ( \m ->
            if (andInt m 1 == 0)
              then
                stBind
                  (writeDenseInt low marks n (orInt m 1))
                  ( \marked ->
                      stBind
                        (denseTableNode low newNodes n)
                        (\v -> denseMarks state (children (tag v)))
                  )
              else stReturn ()
        )

denseCandidates :: forall s. DenseRebinding s -> [Int] -> ST s [Int]
denseCandidates state members =
  case members of
    [] -> stReturn []
    n : rest ->
      case state of
        DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
          stBind
            (readDense low oldBinders n)
            ( \original ->
                case original of
                  Nothing -> denseCandidates state rest
                  Just b ->
                    stBind
                      (readDense low images b)
                      ( \image ->
                          stBind
                            (denseCandidates state rest)
                            (\remaining -> stReturn (image : remaining))
                      )
            )

denseParent :: forall s. DenseRebinding s -> Int -> ST s (Either String Int)
denseParent state n =
  case state of
    DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
      stBind
        (readDense low tree n)
        ( \parent ->
            case parent of
              Nothing -> ST.failE "binders have no common ancestor"
              Just b -> ST.pureE b
        )

denseCommon :: forall s. DenseRebinding s -> Int -> Int -> ST s (Either String Int)
denseCommon state a b =
  if (a == b)
    then ST.pureE a
    else case state of
      DenseRebinding _ _ low _ _ _ _ _ _ _ _ levels _ _ _ ->
        stBind
          (readDense low levels a)
          ( \left ->
              stBind
                (readDense low levels b)
                ( \right ->
                    case left of
                      BinderLevel da rootA -> case right of
                        BinderLevel db rootB ->
                          if (rootA /= rootB)
                            then ST.failE "binders have no common ancestor"
                            else
                              if (da == 0 || db == 0)
                                then ST.pureE rootA
                                else
                                  if (db < da)
                                    then ST.bindE (denseParent state a) (\p -> denseCommon state p b)
                                    else
                                      if (da < db)
                                        then ST.bindE (denseParent state b) (\q -> denseCommon state a q)
                                        else
                                          ST.bindE
                                            (denseParent state a)
                                            ( \p ->
                                                ST.bindE
                                                  (denseParent state b)
                                                  ( \q ->
                                                      denseCommon state p q
                                                  )
                                            )
                )
          )

denseBinderLevel :: forall s. Int -> STArray s BinderLevel -> Int -> Maybe Int -> ST s BinderLevel
denseBinderLevel low levels n parent =
  case parent of
    Nothing -> stReturn (BinderLevel 0 n)
    Just p ->
      stBind
        (readDense low levels p)
        ( \level ->
            case level of
              BinderLevel depth root ->
                let next = depth + 1 in seq next (stReturn (BinderLevel next root))
        )

denseCommonMany :: forall s. DenseRebinding s -> [Int] -> ST s (Either String (Maybe Int))
denseCommonMany state candidates =
  case candidates of
    [] -> ST.pureE Nothing
    first : rest ->
      ST.bindE (denseCommonFold state first rest) (\parent -> ST.pureE (Just parent))

densePlace :: forall s. DenseRebinding s -> Int -> ST s (Either String ())
densePlace state n =
  case state of
    DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
      stBind
        (readDense low marks n)
        ( \m ->
            let colour = unsignedShiftRInt m 1
                graft = andInt m 1
             in if (colour == 1)
                  then ST.failE "cyclic structure/binding dependencies"
                  else
                    if (colour == 2)
                      then ST.pureE ()
                      else
                        stBind
                          (writeDenseInt low marks n (orInt graft 2))
                          ( \active ->
                              stBind
                                (readDense low parents n)
                                ( \ps ->
                                    stBind
                                      (readDense low classes n)
                                      ( \members ->
                                          stBind
                                            (denseCandidates state members)
                                            ( \originals ->
                                                let candidates =
                                                      L.append
                                                        originals
                                                        (if (graft == 0) then [] else ps)
                                                 in ST.bindE
                                                      (densePlaces state candidates)
                                                      ( \placedCandidates ->
                                                          ST.bindE
                                                            (densePlaces state ps)
                                                            ( \placedParents ->
                                                                ST.bindE
                                                                  (denseCommonMany state candidates)
                                                                  ( \parent ->
                                                                      stBind
                                                                        (denseBinderLevel low depths n parent)
                                                                        ( \level ->
                                                                            stBind
                                                                              (writeDense low tree n parent)
                                                                              ( \bound ->
                                                                                  stBind
                                                                                    (seq level (writeDense low depths n level))
                                                                                    ( \measured ->
                                                                                        stBind
                                                                                          ( writeDenseInt
                                                                                              low
                                                                                              marks
                                                                                              n
                                                                                              (orInt graft 4)
                                                                                          )
                                                                                          ( \complete ->
                                                                                              ST.pureE
                                                                                                ()
                                                                                          )
                                                                                    )
                                                                              )
                                                                        )
                                                                  )
                                                            )
                                                      )
                                            )
                                      )
                                )
                          )
        )

denseFinalNode ::
  forall s.
  DenseRebinding s ->
  (Int, Node) ->
  ST s (Either String (Int, Node))
denseFinalNode state (n, v) =
  case state of
    DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
      stBind
        (readDense low tree n)
        ( \parent ->
            stBind
              (readDense low flags n)
              ( \newFlag ->
                  ST.pureE
                    ( n,
                      if (equalMaybeInt parent (binder v) && equalFlag newFlag (flag v))
                        then v
                        else mkNode (tag v) parent newFlag
                    )
              )
        )

denseClimb :: forall s. DenseRebinding s -> Int -> Maybe Int -> ST s (Either String (Maybe Int))
denseClimb state wanted current =
  case current of
    Nothing -> ST.failE "a node's binder cannot be lowered"
    Just b ->
      case state of
        DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
          stBind
            (readDense low images b)
            ( \image ->
                if (image == wanted)
                  then ST.pureE (Just b)
                  else
                    stBind
                      (readDense low oldBinders b)
                      (\parent -> denseClimb state wanted parent)
            )

denseRaiseOriginal :: forall s. DenseRebinding s -> (Int, Node) -> ST s (Either String ())
denseRaiseOriginal state (n, v) =
  case state of
    DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
      stBind
        (readDense low images n)
        ( \image ->
            stBind
              (readDense low tree image)
              ( \wanted ->
                  ST.bindE
                    ( case wanted of
                        Nothing -> ST.pureE Nothing
                        Just parent -> denseClimb state parent (binder v)
                    )
                    (\up -> ST.liftE (writeDense low raised n up))
              )
        )

-- Outside small components, index strict ancestors by their canonical image
-- during a depth-first walk. The scratch bound is the same as for dense
-- rebinding. Each image slot shadows its previous value until that subtree
-- finishes, so the lookup returns the nearest strict ancestor on this path.
denseRaiseBinders :: forall s. DenseRebinding s -> [(Int, Node)] -> ST s (Either String ())
denseRaiseBinders state originals = case state of
  DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
    if IM.size (nodes old) <= 64 || IM.null (links skeleton)
      then denseRaiseOriginals state originals
      else
        let width = (high - low) + 1
            -- Intrusive 0-based slot links (sentinel -1) avoid allocating per-node
            -- cons lists while preserving signed negative node IDs.
            addChild childHead childNext (child, node) = case binder node of
              Nothing -> stReturn ()
              Just parent ->
                let parentSlot = parent - low; childSlot = child - low
                 in stBind
                      (readSTArray childHead parentSlot)
                      ( \previous ->
                          stBind
                            (writeSTArray childNext childSlot previous)
                            (\_ -> writeSTArray childHead parentSlot childSlot)
                      )
            visitSiblings childHead childNext nearest count childSlot =
              if childSlot < 0
                then ST.pureE count
                else
                  stBind
                    (readSTArray childNext childSlot)
                    ( \nextSib ->
                        ST.bindE
                          (visit childHead childNext nearest count (childSlot + low))
                          ( \mid ->
                              visitSiblings childHead childNext nearest mid nextSib
                          )
                    )
            visit childHead childNext nearest count n =
              stBind
                (readDense low images n)
                ( \image ->
                    stBind
                      (readDense low tree image)
                      ( \wanted ->
                          let descend up =
                                stBind
                                  (writeDense low raised n up)
                                  ( \_ ->
                                      let next = count + 1
                                       in seq
                                            next
                                            ( stBind
                                                (readSTArray childHead (n - low))
                                                ( \firstChild ->
                                                    if firstChild < 0
                                                      then ST.pureE next
                                                      else
                                                        stBind
                                                          (readDense low nearest image)
                                                          ( \previous ->
                                                              stBind
                                                                (writeDense low nearest image (Just n))
                                                                ( \_ ->
                                                                    stBind
                                                                      (visitSiblings childHead childNext nearest next firstChild)
                                                                      ( \answer ->
                                                                          stBind (writeDense low nearest image previous) (\_ -> stReturn answer)
                                                                      )
                                                                )
                                                          )
                                                )
                                            )
                                  )
                           in case wanted of
                                Nothing -> descend Nothing
                                Just target ->
                                  stBind
                                    (readDense low nearest target)
                                    ( \up -> case up of
                                        Nothing -> ST.failE "a node's binder cannot be lowered"
                                        Just _ -> descend up
                                    )
                      )
                )
            root childHead childNext nearest count (n, v) = case binder v of
              Nothing -> visit childHead childNext nearest count n
              Just _ -> ST.pureE count
         in stBind
              (newSTArray width (0 - 1))
              ( \childHead ->
                  stBind
                    (newSTArray width (0 - 1))
                    ( \childNext ->
                        stBind
                          (ST.map_ (addChild childHead childNext) originals)
                          ( \_ ->
                              stBind
                                (newSTArray width Nothing)
                                ( \nearest ->
                                    stBind
                                      (ST.foldE (root childHead childNext nearest) 0 originals)
                                      ( \answer -> case answer of
                                          Right count ->
                                            if count == IM.size (nodes old)
                                              then ST.pureE ()
                                              else denseRaiseOriginals state originals
                                          Left _ -> denseRaiseOriginals state originals
                                      )
                                )
                          )
                    )
              )

-- Permission components are memoized on demand, matching the seed's lazy
-- immutable array knot without exporting mutable state out of runST.
-- A validation transaction can span many more identities than the
-- permission checks ever query. A missing memo page has its initial value.
data PermissionMemo s a
  = FlatMemo (STArray s a)
  | PagedMemo Int a (STArray s (Maybe (STArray s a)))

newPermissionMemo :: forall s a. Int -> a -> ST s (PermissionMemo s a)
newPermissionMemo count initial =
  if count < 4096
    then stBind (newSTArray count initial) (\cells -> stReturn (FlatMemo cells))
    else
      stBind
        (newSTArray (1 + quotInt (count - 1) 512) Nothing)
        (\pages -> stReturn (PagedMemo count initial pages))

readPermissionMemo :: forall s a. PermissionMemo s a -> Int -> ST s a
readPermissionMemo memo index = case memo of
  FlatMemo cells -> readSTArray cells index
  PagedMemo count initial pages ->
    if index < 0 || index >= count
      then panic "array index out of bounds"
      else
        stBind
          (readSTArray pages (unsignedShiftRInt index 9))
          ( \page -> case page of
              Nothing -> stReturn initial
              Just cells -> readSTArray cells (andInt index 511)
          )

writePermissionMemo :: forall s a. PermissionMemo s a -> Int -> a -> ST s ()
writePermissionMemo memo index value = case memo of
  FlatMemo cells -> writeSTArray cells index value
  PagedMemo count initial pages ->
    if index < 0 || index >= count
      then panic "array index out of bounds"
      else
        let key = unsignedShiftRInt index 9; offset = andInt index 511
         in stBind
              (readSTArray pages key)
              ( \page -> case page of
                  Just cells -> writeSTArray cells offset value
                  Nothing ->
                    stBind
                      (newSTArray 512 initial)
                      ( \cells ->
                          stBind (writeSTArray cells offset value) (\_ -> writeSTArray pages key (Just cells))
                      )
              )

-- Packed 7-bit permission memo per slot (initial 0):
--   bits 0..1: inertness  (0 = unknown, 1 = False, 2 = True)
--   bits 2..3: flex path  (0 = unknown, 1 = False, 2 = True)
--   bits 4..6: permission (0 = unknown, 1 = Inert, 2 = Orange, 3 = Green, 4 = Red)
-- Intrusive flexible-child links (descHead / descNext) store 0-based slot
-- indices (n - low) with sentinel -1 to avoid per-node cons allocations.
packPermissionCode :: Permission -> Int
packPermissionCode perm = case perm of
  Inert -> 1
  Orange -> 2
  Green -> 3
  Red -> 4

unpackPermissionCode :: Int -> Permission
unpackPermissionCode code = case code of
  1 -> Inert
  2 -> Orange
  3 -> Green
  _ -> Red

data DensePermissions s
  = DensePermissions
      Int
      (STArray s (Maybe Node))
      (STArray s (Maybe Int))
      (STArray s Int)
      (STArray s Int)
      (PermissionMemo s Int)

newDensePermissions ::
  forall s.
  Int ->
  Int ->
  STArray s (Maybe Node) ->
  STArray s (Maybe Int) ->
  [(Int, Node)] ->
  ST s (DensePermissions s)
newDensePermissions low high table binding entries =
  let count = ((high - low) + 1)
   in stBind
        (newSTArray count (0 - 1))
        ( \descHead ->
            stBind
              (newSTArray count (0 - 1))
              ( \descNext ->
                  stBind
                    (newPermissionMemo count 0)
                    ( \memo ->
                        stBind
                          (densePermissionChildren low binding descHead descNext entries)
                          ( \loaded ->
                              stReturn (DensePermissions low table binding descHead descNext memo)
                          )
                    )
              )
        )

-- Rigid binding edges are ignored by both permission components: inertness
-- follows flexible children, and flexible paths stop at rigid nodes. The old
-- view has already loaded every flexible parent. Inspect raised parents in
-- the same order as the second constructor, and share the view only when all
-- those edges are unchanged. A changed edge retains the original constructor.
-- This cache never crosses a rebind transaction or a graph mutation.
sameDensePermissionBindings ::
  forall s.
  Int ->
  STArray s (Maybe Int) ->
  STArray s (Maybe Int) ->
  [(Int, Node)] ->
  ST s Bool
sameDensePermissionBindings low before after entries = case entries of
  [] -> stReturn True
  (n, v) : rest ->
    if equalFlag (flag v) Rigid
      then sameDensePermissionBindings low before after rest
      else
        stBind
          (readDense low before n)
          ( \oldParent ->
              stBind
                (readDense low after n)
                ( \newParent ->
                    if equalMaybeInt oldParent newParent
                      then sameDensePermissionBindings low before after rest
                      else stReturn False
                )
          )

raisedDensePermissions ::
  forall s.
  DensePermissions s ->
  Int ->
  Int ->
  STArray s (Maybe Node) ->
  STArray s (Maybe Int) ->
  STArray s (Maybe Int) ->
  [(Int, Node)] ->
  ST s (DensePermissions s)
raisedDensePermissions previous low high table before after entries =
  stBind
    (sameDensePermissionBindings low before after entries)
    ( \unchanged ->
        if unchanged
          then stReturn previous
          else newDensePermissions low high table after entries
    )

denseAllInertSiblings :: forall s. DensePermissions s -> Int -> ST s Bool
denseAllInertSiblings state@(DensePermissions low _ _ _ descNext _) childSlot =
  if childSlot < 0
    then stReturn True
    else
      stBind
        (denseInert state (childSlot + low))
        ( \answer ->
            if answer
              then stBind (readSTArray descNext childSlot) (denseAllInertSiblings state)
              else stReturn False
        )

denseInert :: forall s. DensePermissions s -> Int -> ST s Bool
denseInert state@(DensePermissions low table binding descHead descNext memo) n =
  let slot = n - low
   in stBind
        (readPermissionMemo memo slot)
        ( \packed ->
            let cached = andInt packed 3
             in if cached /= 0
                  then stReturn (cached == 2)
                  else
                    stBind
                      (denseTableNode low table n)
                      ( \v ->
                          stBind
                            ( if isBottom (tag v)
                                then stReturn False
                                else stBind (readSTArray descHead slot) (denseAllInertSiblings state)
                            )
                            ( \answer ->
                                stBind
                                  (readPermissionMemo memo slot)
                                  ( \cur ->
                                      let next = orInt cur (if answer then 2 else 1)
                                       in seq next (stBind (writePermissionMemo memo slot next) (\_ -> stReturn answer))
                                  )
                            )
                      )
        )

denseFlexiblePath :: forall s. DensePermissions s -> Int -> ST s Bool
denseFlexiblePath state@(DensePermissions low table binding _ _ memo) n =
  let slot = n - low
   in stBind
        (readPermissionMemo memo slot)
        ( \packed ->
            let cached = andInt (unsignedShiftRInt packed 2) 3
             in if cached /= 0
                  then stReturn (cached == 2)
                  else
                    stBind
                      (denseTableNode low table n)
                      ( \v ->
                          stBind
                            ( if isGen (tag v)
                                then stReturn True
                                else
                                  if equalFlag (flag v) Rigid
                                    then stReturn False
                                    else
                                      stBind
                                        (readDense low binding n)
                                        ( \parent ->
                                            case parent of
                                              Nothing -> stReturn True
                                              Just b -> denseFlexiblePath state b
                                        )
                            )
                            ( \answer ->
                                stBind
                                  (readPermissionMemo memo slot)
                                  ( \cur ->
                                      let next = orInt cur (if answer then 8 else 4)
                                       in seq next (stBind (writePermissionMemo memo slot next) (\_ -> stReturn answer))
                                  )
                            )
                      )
        )

densePermission :: forall s. DensePermissions s -> Int -> ST s Permission
densePermission state@(DensePermissions low table _ _ _ memo) n =
  let slot = n - low
   in stBind
        (readPermissionMemo memo slot)
        ( \packed ->
            let cached = andInt (unsignedShiftRInt packed 4) 7
             in if cached /= 0
                  then stReturn (unpackPermissionCode cached)
                  else
                    stBind
                      (denseInert state n)
                      ( \inert ->
                          stBind
                            ( if inert
                                then stReturn Inert
                                else
                                  stBind
                                    (denseTableNode low table n)
                                    ( \v ->
                                        if equalFlag (flag v) Rigid
                                          then stReturn Orange
                                          else
                                            stBind
                                              (denseFlexiblePath state n)
                                              ( \flexible ->
                                                  stReturn (if flexible then Green else Red)
                                              )
                                    )
                            )
                            ( \answer ->
                                stBind
                                  (readPermissionMemo memo slot)
                                  ( \cur ->
                                      let next = orInt cur (shiftLInt (packPermissionCode answer) 4)
                                       in seq next (stBind (writePermissionMemo memo slot next) (\_ -> stReturn answer))
                                  )
                            )
                      )
        )

denseCheckOriginal ::
  forall s.
  DenseRebinding s ->
  DensePermissions s ->
  DensePermissions s ->
  (Int, Node) ->
  ST s (Either String ())
denseCheckOriginal state oldPermissions raisedPermissions (n, v) =
  case state of
    DenseRebinding old skeleton low high oldNodes newNodes images classes flags parents tree depths marks oldBinders raised ->
      stBind
        (readDense low images n)
        ( \image ->
            ST.bindE
              ( if L.not (isBottom (tag v))
                  then ST.pureE ()
                  else
                    stBind
                      (denseTableNode low newNodes image)
                      ( \result ->
                          if isBottom (tag result)
                            then ST.pureE ()
                            else
                              stBind
                                (densePermission oldPermissions n)
                                ( \permission ->
                                    ST.check
                                      (equalPermission permission Green)
                                      "cannot instantiate a rigid or protected type variable"
                                )
                      )
              )
              ( \instantiated ->
                  stBind
                    (readDense low raised n)
                    ( \up ->
                        ST.bindE
                          ( if equalMaybeInt (binder v) up
                              then ST.pureE ()
                              else
                                stBind
                                  (densePermission oldPermissions n)
                                  ( \permission ->
                                      ST.check
                                        (L.not (equalPermission permission Red))
                                        "cannot raise a protected type variable"
                                  )
                          )
                          ( \lifted ->
                              stBind
                                (readDense low flags image)
                                ( \newFlag ->
                                    if equalFlag (flag v) newFlag
                                      then ST.pureE ()
                                      else
                                        stBind
                                          (densePermission raisedPermissions n)
                                          ( \permission ->
                                              ST.check
                                                (L.not (equalPermission permission Red))
                                                "cannot weaken a protected type variable"
                                          )
                                )
                          )
                    )
              )
        )

denseCheckMerges ::
  forall s.
  Int ->
  STArray s (Maybe Int) ->
  DensePermissions s ->
  [Int] ->
  ST s (Either String ())
denseCheckMerges low raised permissions members =
  case members of
    [] -> ST.pureE ()
    first : rest ->
      ST.bindE
        (denseCheckMergeRest low raised permissions first rest)
        (\checked -> denseCheckMerges low raised permissions rest)

-- These classes and raised binders were constructed by this rebinding
-- transaction. The pair rule rejects exactly when a binder occurs twice
-- and a member of that group is Red. Keep groups in first-occurrence order
-- and their members in original order, including the permission error stop.
denseCheckClassMerges low raised permissions members = case L.drop 7 members of
  [] -> denseCheckMerges low raised permissions members
  _ ->
    let collect (unbound, bound, order) n =
          stBind
            (readDense low raised n)
            ( \parent ->
                let store missing present previous =
                      let nextOrder = case previous of [] -> parent : order; _ -> order
                       in seq present (seq nextOrder (stReturn (missing, present, nextOrder)))
                 in case parent of
                      Nothing -> store (n : unbound) bound unbound
                      Just p ->
                        let previous = IM.findWithDefault [] p bound
                         in store unbound (IM.insert p (n : previous) bound) previous
            )
        checkMember n =
          stBind
            (densePermission permissions n)
            ( \p ->
                ST.check (L.not (equalPermission p Red)) "cannot merge distinct protected type variables"
            )
        checkGroup reversed = case reversed of
          _ : _ : _ -> ST.mapE_ checkMember (L.reverse reversed)
          _ -> ST.pureE ()
     in stBind
          (ST.fold collect ([], IM.empty, []) members)
          ( \groups -> case groups of
              (unbound, bound, order) ->
                ST.mapE_
                  ( \parent -> case parent of
                      Nothing -> checkGroup unbound
                      Just p -> checkGroup (IM.get p bound)
                  )
                  (L.reverse order)
          )

rebindSparse :: Graph -> Graph -> Either String Graph
-- raisedBinder retains the ascending identity from nodes old.
rebindSparse old skeleton =
  let classes = classesIndex old skeleton
   in let parents = parentsIndex skeleton
       in let newFlags = flagsIndex old classes
           in let grafted = graftedNodes old skeleton
               in let candidates = candidateIndex old skeleton classes parents grafted
                   in let dependencies =
                            IM.mapWithKey
                              (\n -> \cs -> IS.union (IS.fromList cs) (IM.findWithDefault IS.empty n parents))
                              candidates
                       in bindE
                            (rebuildBinders candidates dependencies)
                            ( \tree ->
                                bindE
                                  (mapE (raisedBinder old skeleton tree) (IM.toList (nodes old)))
                                  ( \raisedPairs ->
                                      let up = IM.fromDistinctAscList raisedPairs
                                       in let raised =
                                                mkGraph
                                                  ( mapNodesWithKey
                                                      (\n -> \v -> mkNode (tag v) (IM.findWithDefault Nothing n up) (flag v))
                                                      (nodes old)
                                                  )
                                                  (links old)
                                                  (nextId old)
                                           in let oldPermissions = permissions old
                                               in let raisedPermissions = permissions raised
                                                   in bindE
                                                        ( mapE_
                                                            (checkOriginalPermission skeleton oldPermissions raisedPermissions newFlags up)
                                                            (IM.toList (nodes old))
                                                        )
                                                        ( \ignored ->
                                                            bindE
                                                              (mapE_ (checkMergePairs raisedPermissions up) (IM.elems classes))
                                                              ( \ignored2 ->
                                                                  Right
                                                                    ( mkGraph
                                                                        ( mapNodesWithKey
                                                                            ( \n ->
                                                                                \v ->
                                                                                  mkNode
                                                                                    (tag v)
                                                                                    (IM.findWithDefault Nothing n tree)
                                                                                    (IM.get n newFlags)
                                                                            )
                                                                            (nodes skeleton)
                                                                        )
                                                                        (links skeleton)
                                                                        (nextId skeleton)
                                                                    )
                                                              )
                                                        )
                                  )
                            )

insideScope ::
  Graph ->
  Int ->
  IntMap (Int, Int) ->
  IntMap Bool ->
  Int ->
  (Bool, IntMap Bool)
insideScope graph generalization intervals =
  let gen = resolve graph generalization
   in insideScopeFrom graph gen (IM.lookup gen intervals) intervals

insideScopeFrom ::
  Graph ->
  Int ->
  Maybe (Int, Int) ->
  IntMap (Int, Int) ->
  IntMap Bool ->
  Int ->
  (Bool, IntMap Bool)
insideScopeFrom graph gen bounds intervals known identity =
  insideScopeNode graph gen bounds intervals known identity (nodeAt graph identity)

insideScopeNode ::
  Graph ->
  Int ->
  Maybe (Int, Int) ->
  IntMap (Int, Int) ->
  IntMap Bool ->
  Int ->
  Node ->
  (Bool, IntMap Bool)
insideScopeNode graph gen bounds intervals known identity node =
  case IM.lookup identity known of
    Just answer -> (answer, known)
    Nothing ->
      let answer =
            case binder node of
              Nothing -> (False, known)
              Just parent ->
                let p = resolve graph parent
                 in if (p == gen)
                      then (True, known)
                      else case bounds of
                        Nothing -> insideScopeFrom graph gen bounds intervals known p
                        Just (start, end) -> case IM.lookup p intervals of
                          Nothing -> insideScopeFrom graph gen bounds intervals known p
                          Just (position, _) -> (start <= position && position < end, known)
       in case answer of
            (value, cache) -> strictPair value (IM.insert identity value cache)

expansionVisitCached ::
  Graph ->
  Int ->
  IntMap (Int, Int) ->
  (IntSet, IntMap Bool) ->
  [Int] ->
  (IntSet, IntMap Bool)
expansionVisitCached graph generalization intervals =
  let gen = resolve graph generalization
      bounds = IM.lookup gen intervals
      visit state pending = case pending of
        [] -> state
        original : rest -> case state of
          (seen, scopes) ->
            let identity = resolve graph original
             in if IS.member identity seen
                  then visit state rest
                  else
                    let node = nodeAt graph identity
                     in case insideScopeNode graph gen bounds intervals scopes identity node of
                          (local, known) ->
                            visit
                              (IS.insert identity seen, known)
                              (if local then L.append (children (tag node)) rest else rest)
   in visit

expansionVisit :: Graph -> Int -> IntSet -> [Int] -> IntSet
expansionVisit graph generalization seen pending =
  case expansionVisitCached graph generalization IM.empty (seen, IM.empty) pending of
    (visited, scopes) -> visited

allocateCopiesUnordered :: Graph -> [Int] -> (IntMap Int, Graph)
allocateCopiesUnordered graph originals =
  L.foldlStrict
    ( \state ->
        \original ->
          case state of
            (copies, current) ->
              case freshId current of
                (fresh, next) ->
                  seq fresh (strictPair (IM.insert original fresh copies) (strictGraph next))
    )
    (IM.empty, graph)
    originals

-- Expansion visits enumerate distinct ascending identities. Allocate the
-- corresponding contiguous fresh range and balanced map directly, instead
-- of rebuilding a graph wrapper and inserting into the copy map per identity.
-- The general public helper retains the preceding fold for other list orders.
ascendingCopyIdentities :: [Int] -> Bool
ascendingCopyIdentities originals =
  case originals of
    [] -> True
    first : rest -> ascendingCopyIdentitiesAfter first rest

ascendingCopyIdentitiesAfter :: Int -> [Int] -> Bool
ascendingCopyIdentitiesAfter previous originals =
  case originals of
    [] -> True
    n : rest -> ((previous < n) && ascendingCopyIdentitiesAfter n rest)

freshCopyEntries :: Int -> [Int] -> [(Int, Int)]
freshCopyEntries first originals =
  case originals of
    [] -> []
    original : rest ->
      seq first ((original, first) : freshCopyEntries (L.advanceIdentity first 1) rest)

allocateCopies :: Graph -> [Int] -> (IntMap Int, Graph)
allocateCopies graph originals =
  if ascendingCopyIdentities originals
    then allocateOrderedCopies graph originals
    else allocateCopiesUnordered graph originals

-- Ordered graph visitors already provide distinct keys. Assign each fresh
-- identity while building the map and keep the checked successor as the supply.
allocateOrderedCopies :: Graph -> [Int] -> (IntMap Int, Graph)
allocateOrderedCopies graph originals =
  let collect state fresh remaining = case remaining of
        [] -> case state of
          IM.NoState -> (IM.empty, graph)
          IM.State key value stack ->
            let copies = IM.wrap (IM.ascLinkStack stack key (IM.tip key value))
                next = mkGraph (nodes graph) (links graph) fresh
             in strictPair copies next
        original : rest ->
          let next = L.advanceIdentity fresh 1
              updated = IM.ascInsert state (original, fresh)
           in seq next (seq updated (collect updated next rest))
   in collect IM.NoState (nextId graph) originals

copyIdentity :: Graph -> IntMap Int -> Int -> Int
copyIdentity graph copies identity =
  let canonical = resolve graph identity
   in IM.findWithDefault canonical canonical copies

expansionNode ::
  Graph ->
  Int ->
  Int ->
  Int ->
  IntMap Int ->
  IntMap Kind ->
  IntMap Bool ->
  Int ->
  Node
expansionNode graph generalization destination source copies kinds scopes identity =
  let node = nodeAt graph identity
   in let copy = copyIdentity graph copies
       in let root = copy source
           in if L.not (IM.findWithDefault False identity scopes)
                then mkNode (bottomTag (IM.get identity kinds)) (Just destination) Flexible
                else
                  if (identity == source)
                    then mkNode (mapTag copy (tag node)) (Just destination) Flexible
                    else
                      mkNode
                        (mapTag copy (tag node))
                        ( mapMaybeInt
                            ( \parent ->
                                if (resolve graph parent == resolve graph generalization)
                                  then root
                                  else copy parent
                            )
                            (binder node)
                        )
                        (flag node)

expand ::
  Int ->
  Int ->
  Graph ->
  Either String ((Int, IntMap Int, [(Int, Int)]), Graph)
expand generalization destination graph =
  expandWithScopes IM.empty generalization destination graph

expandWithScopes ::
  IntMap (Int, Int) ->
  Int ->
  Int ->
  Graph ->
  Either String ((Int, IntMap Int, [(Int, Int)]), Graph)
expandWithScopes intervals generalization destination graph =
  let source = genRoot graph generalization
   in case expansionVisitCached
        graph
        generalization
        intervals
        (IS.empty, IM.empty)
        [source] of
        (visited, scopes) ->
          let originals = IS.toList visited
           in bindE
                (kindsAt graph originals)
                ( \kinds ->
                    case allocateOrderedCopies graph originals of
                      (copies, allocated) ->
                        let copy = copyIdentity graph copies
                         in let result =
                                  L.foldlStrict
                                    ( \current ->
                                        \n ->
                                          setNode
                                            (copy n)
                                            ( expansionNode
                                                graph
                                                generalization
                                                destination
                                                source
                                                copies
                                                kinds
                                                scopes
                                                n
                                            )
                                            current
                                    )
                                    allocated
                                    originals
                             in let frontier = L.filter (\n -> L.not (IM.findWithDefault False n scopes)) originals
                                 in Right
                                      ((copy source, copies, L.map (\n -> (n, copy n)) frontier), result)
                )

data PreparedExpansion
  = PreparedExpansion
      Int
      (IntMap Int)
      [(Int, Int)]
      [(Int, Node)]
      Graph

-- The solver has already validated the input graph. Copied tags retain
-- their kinds, so only the frontier proxies need a kind calculation.
-- Their fresh identities are contiguous and disjoint from the old graph.
expandPreparedWithScopes :: IntMap (Int, Int) -> Int -> Int -> Graph -> Either String PreparedExpansion
expandPreparedWithScopes = expandPreparedUsing kindsAt

preparedFrontierKinds :: Graph -> [Int] -> Either String (IntMap Kind)
preparedFrontierKinds graph ids =
  L.mapEither
    IM.fromDistinctAscList
    (mapE (\n -> L.mapEither (\kind -> (n, kind)) (validatedKindUsing True graph n)) ids)

expandPreparedUsing ::
  (Graph -> [Int] -> Either String (IntMap Kind)) ->
  IntMap (Int, Int) ->
  Int ->
  Int ->
  Graph ->
  Either String PreparedExpansion
expandPreparedUsing calculateKinds intervals generalization destination graph =
  let source = genRoot graph generalization; first = nextId graph
   in case expansionVisitCached graph generalization intervals (IS.empty, IM.empty) [source] of
        (visited, scopes) ->
          let originals = IS.toList visited
              external = L.filter (\n -> L.not (IM.findWithDefault False n scopes)) originals
           in do
                kinds <- calculateKinds graph external
                let copies = IM.fromDistinctAscList (freshCopyEntries first originals)
                    stop = L.advanceIdentity first (L.length originals)
                    fresh =
                      L.zipWith
                        (\n identity -> (identity, expansionNode graph generalization destination source copies kinds scopes n))
                        originals
                        (L.range first (stop - 1))
                    expanded = mkGraph (IM.union (nodes graph) (nodesFromDistinctAscList fresh)) (links graph) stop
                    root = IM.get source copies
                    frontier = L.map (\n -> (n, IM.get n copies)) external
                Right (PreparedExpansion root copies frontier fresh expanded)

-- Keep original nodes and their local/external classification from the
-- discovery pass. The ordered map supplies the same allocation order as
-- the old IntSet. The binder cache is only needed beyond an immediate Gen.
preparedExpansionEntries :: Graph -> Int -> IntMap (Int, Int) -> Int -> IntMap (Maybe Node)
preparedExpansionEntries graph gen intervals source =
  let bounds = IM.lookup gen intervals
      locality scopes node = case binder node of
        Nothing -> (False, scopes)
        Just parent ->
          let p = resolve graph parent
           in if p == gen
                then (True, scopes)
                else case bounds of
                  Nothing -> insideScopeFrom graph gen bounds intervals scopes p
                  Just (start, end) -> case IM.lookup p intervals of
                    Nothing -> insideScopeFrom graph gen bounds intervals scopes p
                    Just (position, _) -> (start <= position && position < end, scopes)
      visit seen scopes pending = case pending of
        [] -> seen
        original : rest ->
          let identity = resolve graph original
           in if IM.member identity seen
                then visit seen scopes rest
                else
                  let node = nodeAtRepresentative graph original identity
                   in case locality scopes node of
                        (True, known) ->
                          let next = IM.insert identity (Just node) seen
                           in seq next (visit next known (L.append (children (tag node)) rest))
                        (False, known) ->
                          let next = IM.insert identity Nothing seen
                           in seq next (visit next known rest)
   in visit IM.empty IM.empty [source]

expandPreparedRetaining ::
  (Graph -> [Int] -> Either String (IntMap Kind)) ->
  IntMap (Int, Int) ->
  Int ->
  Int ->
  Graph ->
  Either String PreparedExpansion
expandPreparedRetaining calculateKinds intervals generalization destination graph =
  let gen = resolve graph generalization
      source = genRoot graph generalization
      first = nextId graph
      entries = IM.toList (preparedExpansionEntries graph gen intervals source)
      originals = L.map L.fst entries
      external =
        L.mapMaybe
          ( \(n, entry) -> case entry of
              Nothing -> Just n
              Just _ -> Nothing
          )
          entries
   in do
        kinds <- calculateKinds graph external
        let copies = IM.fromDistinctAscList (freshCopyEntries first originals)
            stop = L.advanceIdentity first (L.length entries)
            copy = copyIdentity graph copies
            root = IM.get source copies
            build (n, entry) identity =
              ( identity,
                case entry of
                  Nothing -> mkNode (bottomTag (IM.get n kinds)) (Just destination) Flexible
                  Just node ->
                    if n == source
                      then mkNode (mapTag copy (tag node)) (Just destination) Flexible
                      else
                        mkNode
                          (mapTag copy (tag node))
                          (mapMaybeInt (\parent -> if resolve graph parent == gen then copy source else copy parent) (binder node))
                          (flag node)
              )
            fresh = L.zipWith build entries (L.range first (stop - 1))
            expanded = mkGraph (IM.union (nodes graph) (nodesFromDistinctAscList fresh)) (links graph) stop
            frontier = L.map (\n -> (n, IM.get n copies)) external
        Right (PreparedExpansion root copies frontier fresh expanded)

-- Freeze one solved recursive member without instantiating its environment.
-- Unlike expansion, the traversal's outer frontier retains its identities:
-- copying it to fresh bottoms would let later uses generalize captured types.
-- The destination identity has been reserved with freshId, but has no node
-- yet. Install its GGen atomically with the completed root, so intermediate
-- solver flushes never have to validate an unfinished export scheme.
materializeExport ::
  Int ->
  Int ->
  Int ->
  Int ->
  Graph ->
  Either String ((Int, IntMap Int), Graph)
materializeExport generalization selected destination parent graph =
  bindE
    (validateGraph graph)
    (\valid -> materializeCheckedExport generalization selected destination parent graph)

-- The caller owns an already validated graph. Materializing the export
-- still checks the new graph before returning it for the next member.
materializeCheckedExport :: Int -> Int -> Int -> Int -> Graph -> Either String ((Int, IntMap Int), Graph)
materializeCheckedExport = materializeCheckedExportUsing True

-- The group has been solved and checked before any export is added.
-- Every export follows only original edges. Earlier exports introduce no
-- alias or edge from the original graph to new identities. The complete
-- audit can therefore validate the append-only exports together. Replay a
-- rejected batch with the original audit points to preserve diagnostics.
materializeCheckedExports ::
  Int ->
  [(Int, Int)] ->
  Int ->
  Graph ->
  Either String ([(Int, IntMap Int)], Graph)
materializeCheckedExports generalization members parent =
  materializeCheckedExportBatch parent (L.map (\(source, destination) -> (generalization, source, destination)) members)

materializeCheckedExportBatch ::
  Int ->
  [(Int, Int, Int)] ->
  Graph ->
  Either String ([(Int, IntMap Int)], Graph)
materializeCheckedExportBatch = materializeBatchUsing False

-- The generation barrier calls this on a solved pre-export graph (audited
-- immediately by Solver.finish on the non-incremental route, and audited
-- end-to-end by Solver.finishNormalized at the final solve on the
-- incremental file route). Every live node and alias of that graph already
-- precedes nextId and satisfies domination, so the batch validates only the
-- append-only export preconditions.
materializeSolvedExportBatch = materializeBatchUsing True

materializeBatchUsing solved parent members graph =
  let report closed item next = (item, next, closed)
      unpack (items, result, _) = (items, result)
      copyAll audit rows current = case rows of
        [] -> Right ([], current, True)
        (generalization, source, destination) : rest -> do
          (item, next, closed) <- materializeCheckedExportWith report audit generalization source destination parent current
          (items, result, restClosed) <- copyAll audit rest next
          Right (item : items, result, closed && restClosed)
      ordinary = L.mapEither unpack (copyAll True members graph)
      frozen (generalization, source, destination) =
        IM.member (resolve graph generalization) (nodes graph)
          && IM.member (resolve graph source) (nodes graph)
          && destination
          < nextId graph
          && IM.notMember destination (nodes graph)
          && IM.notMember destination (links graph)
      batched = do
        check
          ((solved || exportCounterValid graph) && L.all frozen members)
          "recursive export requires a reserved destination and valid fresh counter"
        (items, result, safe) <- copyAll False members graph
        if solved && safe then Right () else validateGraph result
        Right (items, result)
   in case (solved, members) of
        (True, _ : _) -> case batched of
          Right result -> Right result
          Left _ -> ordinary
        (False, _ : _ : _) -> case batched of
          Right result -> Right result
          Left _ -> ordinary
        _ -> ordinary

maxKeyLess :: forall a. IntMap a -> Int -> Bool
maxKeyLess values limit = case IM.lookupMax values of
  Nothing -> True
  Just (high, _) -> high < limit

exportCounterValid graph =
  maxKeyLess (nodes graph) (nextId graph)
    && maxKeyLess (links graph) (nextId graph)

materializeCheckedExportUsing = materializeCheckedExportWith (\_ item next -> (item, next))

materializeCheckedExportWith report audit generalization selected destination parent graph = do
  groupNode <- require graph generalization
  parentNode <- require graph parent
  sourceNode <- require graph selected
  let group = resolve graph generalization
      source = resolve graph selected
      outer = resolve graph parent
  check
    ( isGen (tag groupNode)
        && isGen (tag parentNode)
        && equalMaybeInt (mapMaybeInt (resolve graph) (binder groupNode)) (Just outer)
    )
    "recursive export requires a group under its parent gen"
  check
    ( IM.notMember destination (nodes graph)
        && IM.notMember destination (links graph)
        && destination
        < nextId graph
        && (L.not audit || exportCounterValid graph)
    )
    "recursive export requires a reserved destination and valid fresh counter"
  check (L.not (isGen (tag sourceNode))) "recursive export root must be a type node"
  materializeExportInWith report audit graph group source destination outer

materializeExportIn ::
  Graph ->
  Int ->
  Int ->
  Int ->
  Int ->
  Either String ((Int, IntMap Int), Graph)
materializeExportIn = materializeExportInUsing True

materializeExportInUsing = materializeExportInWith (\_ item next -> (item, next))

materializeExportInWith report audit graph generalization source destination parent =
  case expansionVisitCached
    graph
    generalization
    IM.empty
    (IS.empty, IM.empty)
    [source] of
    (visited, scopes) ->
      let originals = L.filter (\n -> IM.findWithDefault False n scopes) (IS.toList visited)
       in -- Shared member roots start directly group-bound; solving can only
          -- raise their binder. A nested root is not a completed member interface.
          bindE
            ( check
                ( L.not (IM.findWithDefault False source scopes)
                    || equalMaybeInt
                      (mapMaybeInt (resolve graph) (binder (nodeAt graph source)))
                      (Just generalization)
                )
                "recursive export root must be group-bound or external"
            )
            ( \rootChecked ->
                case allocateOrderedCopies graph originals of
                  (copies, allocated) ->
                    bindE
                      (mapE_ (validateExportCopy graph generalization source copies) originals)
                      ( \copiesChecked ->
                          let copy = copyIdentity graph copies
                              result =
                                L.foldlStrict
                                  ( \current ->
                                      \n ->
                                        setNode
                                          (copy n)
                                          (exportNode graph generalization destination source copies n)
                                          current
                                  )
                                  allocated
                                  originals
                              exported =
                                setNode
                                  destination
                                  (mkNode (GGen (copy source)) (Just parent) Flexible)
                                  result
                           in bindE
                                (if audit then validateGraph exported else Right ())
                                ( \verified ->
                                    -- When source is group-bound (copied), every copied node
                                    -- stays inside destination -> parent. Domination in the
                                    -- valid pre-export graph guarantees any external child's
                                    -- binder is an ancestor of parent, so all graph invariants
                                    -- hold even across an external frontier.
                                    Right
                                      ( report
                                          (IM.member source copies)
                                          (copy source, copies)
                                          exported
                                      )
                                )
                      )
            )

validateExportCopy :: Graph -> Int -> Int -> IntMap Int -> Int -> Either String ()
validateExportCopy graph generalization source copies identity =
  let copy = IM.get identity copies
   in bindE
        ( check
            (IM.notMember copy (nodes graph) && IM.notMember copy (links graph))
            "recursive export fresh identities overlap the source graph"
        )
        ( \freshChecked ->
            if (identity == source)
              then Right ()
              else case binder (nodeAt graph identity) of
                Nothing -> Left "recursive export lost a local binder"
                Just owner ->
                  let canonical = resolve graph owner
                   in check
                        ((canonical == generalization) || IM.member canonical copies)
                        "recursive export is not closed under local binders"
        )

exportNode :: Graph -> Int -> Int -> Int -> IntMap Int -> Int -> Node
exportNode graph generalization destination source copies identity =
  let node = nodeAt graph identity
      copy = copyIdentity graph copies
      owner =
        if (identity == source)
          then Just destination
          else
            mapMaybeInt
              (\p -> if (resolve graph p == generalization) then copy source else copy p)
              (binder node)
   in mkNode (mapTag copy (tag node)) owner (flag node)

-- Inspect the exact raw interface, never a normalized unfinished graph or
-- the structural lower bound of a flexible/abstract parameter.
knownFieldInterface :: Graph -> Int -> Either String Bool
knownFieldInterface graph original =
  bindE
    (require graph original)
    ( \node ->
        bindE
          (kindAt graph original)
          ( \kind ->
              bindE
                (check (equalKind kind Star) "pattern field must have kind *")
                ( \checked ->
                    if L.not (equalFlag (flag node) Rigid)
                      then Right False
                      else case tag node of
                        GSkolem _ _ -> Right False
                        GGen _ -> Left "pattern field must be a type node"
                        GBot -> Right True
                        GBotK _ -> Right True
                        _ ->
                          Right
                            ( L.any
                                (fieldQuantifier graph (resolve graph original))
                                (orderedBelow graph original)
                            )
                )
          )
    )

fieldQuantifier :: Graph -> Int -> Int -> Bool
fieldQuantifier graph root identity =
  let node = nodeAt graph identity
   in equalFlag (flag node) Flexible
        && equalMaybeInt (mapMaybeInt (resolve graph) (binder node)) (Just root)
        && (case tag node of GGen _ -> False; GSkolem _ _ -> False; _ -> True)
        && L.not (inert graph identity)

-- A field proxy already exists in the scope tree. Only its structural root
-- is replaced; the original parameter and every external frontier identity
-- are untouched. The returned map is the complete fresh-copy receipt.
materializeField :: Int -> Int -> Graph -> Either String (IntMap Int, Graph)
materializeField original destination graph =
  bindE
    (validateGraph graph)
    ( \valid ->
        bindE
          ( check
              ( maxKeyLess (nodes graph) (nextId graph)
                  && IM.disjoint (nodes graph) (links graph)
                  && maxKeyLess (links graph) (nextId graph)
              )
              "pattern projection requires a valid fresh identity counter"
          )
          (\freshChecked -> materializeFieldIn original destination graph)
    )

-- Trusted solver entry: prepare has checked graph/counter invariants, and
-- each prior solver operation preserves them. The case audits its output.
materializeFieldIn :: Int -> Int -> Graph -> Either String (IntMap Int, Graph)
materializeFieldIn original destination graph =
  bindE
    (knownFieldInterface graph original)
    ( \eligible ->
        bindE
          (check eligible "pattern field has no known polymorphic interface")
          ( \checked ->
              bindE
                (require graph destination)
                ( \proxy ->
                    let source = resolve graph original; target = resolve graph destination
                     in bindE
                          ( check
                              ( case tag proxy of
                                  GGen root ->
                                    resolve graph root
                                      == source
                                      && L.not (underBinder graph source target)
                                  _ -> False
                              )
                              "pattern projection requires its original external-root proxy"
                          )
                          ( \proxyChecked ->
                              case expansionVisitCached
                                graph
                                source
                                IM.empty
                                (IS.singleton source, IM.singleton source True)
                                (children (tag (nodeAt graph source))) of
                                (visited, scopes) ->
                                  let originals =
                                        L.filter
                                          (\n -> IM.findWithDefault False n scopes)
                                          (IS.toList visited)
                                   in case allocateOrderedCopies graph originals of
                                        (copies, allocated) ->
                                          bindE
                                            (mapE_ (validateFieldCopy graph source copies) originals)
                                            ( \copiesChecked ->
                                                let copy = copyIdentity graph copies
                                                 in let copied =
                                                          L.foldlStrict
                                                            ( \current n ->
                                                                setNode
                                                                  (copy n)
                                                                  (fieldCopyNode graph source target copies n)
                                                                  current
                                                            )
                                                            allocated
                                                            originals
                                                     in Right
                                                          ( copies,
                                                            setNode
                                                              target
                                                              (mkNode (GGen (copy source)) (binder proxy) (flag proxy))
                                                              copied
                                                          )
                                            )
                          )
                )
          )
    )

validateFieldCopy :: Graph -> Int -> IntMap Int -> Int -> Either String ()
validateFieldCopy graph source copies identity =
  let node = nodeAt graph identity; copy = IM.get identity copies
   in bindE
        ( check
            (IM.notMember copy (nodes graph) && IM.notMember copy (links graph))
            "pattern projection fresh identities overlap the source graph"
        )
        ( \freshChecked ->
            bindE
              ( check
                  (case tag node of GGen _ -> False; GSkolem _ _ -> False; _ -> True)
                  "pattern projection cannot copy scope or abstract identities"
              )
              ( \tagChecked ->
                  if identity == source
                    then Right ()
                    else case binder node of
                      Nothing -> Left "pattern projection lost a local binder"
                      Just owner ->
                        check
                          (IM.member (resolve graph owner) copies)
                          "pattern projection is not closed under local binders"
              )
        )

fieldCopyNode :: Graph -> Int -> Int -> IntMap Int -> Int -> Node
fieldCopyNode graph source destination copies identity =
  let node = nodeAt graph identity; copy = copyIdentity graph copies
   in if identity == source
        then mkNode (mapTag copy (tag node)) (Just destination) Flexible
        else mkNode (mapTag copy (tag node)) (mapMaybeInt copy (binder node)) (flag node)

schemeOrExistential :: Graph -> Int -> Node -> Bool
schemeOrExistential graph identity node =
  case binder node of
    Nothing -> False
    Just parent ->
      case tag (nodeAt graph parent) of
        GGen root ->
          ((identity == resolve graph root) || L.not (IS.member identity (reachable graph root)))
        _ -> False

normalize :: Graph -> Graph
-- Solver.finishNormalized reuses validation across this transformation:
-- only non-Gen flags may change; identities, tags and binders stay intact.
normalize = normalizeUsingChildren Nothing

normalizeUsingChildren supplied graph =
  case denseBounds graph of
    Nothing -> normalizeSparse graph
    Just (low, high) -> normalizeDenseUsing supplied graph low high

normalizeSparse :: Graph -> Graph
-- Several nodes can share a generalization binder. Keep its structural
-- closure lazy and share it for this immutable graph, rather than rebuilding
-- the same reachability set for each existential check.
normalizeSparse graph =
  let inertness = inertNodes graph
   in let scopes =
            IM.map
              ( \v ->
                  case tag v of
                    GGen root -> reachable graph root
                    _ -> IS.empty
              )
              (nodes graph)
       in let scheme =
                \n v ->
                  case binder v of
                    Nothing -> False
                    Just parent ->
                      case tag (nodeAt graph parent) of
                        GGen root ->
                          ( (n == resolve graph root)
                              || L.not (IS.member n (IM.get (resolve graph parent) scopes))
                          )
                        _ -> False
           in mkGraph
                ( mapNodesWithKey
                    ( \n ->
                        \v ->
                          if isGen (tag v)
                            then v
                            else
                              if (IM.findWithDefault False n inertness || scheme n v)
                                then mkNode (tag v) (binder v) Rigid
                                else v
                    )
                    (nodes graph)
                )
                (links graph)
                (nextId graph)

-- Normalize dense graphs with bounded scratch arrays. Only flags may change;
-- the persistent sparse path remains available for arbitrary identity spans.
data NormalChildren s
  = GatherNormalChildren (STArray s [Int])
  | CheckedNormalChildren (IntMap IntSet)

data DenseNormalization s
  = DenseNormalization
      Graph
      Int
      (STArray s (Maybe Node))
      (NormalChildren s)
      (STArray s Int)
      (STArray s Int)
      (STArray s Bool)
      (STArray s [Int])

newNormalChildren :: forall s. Maybe (IntMap IntSet) -> Int -> ST s (NormalChildren s)
newNormalChildren supplied count = case supplied of
  Just index -> stReturn (CheckedNormalChildren index)
  Nothing -> stBind (newSTArray count []) (\rows -> stReturn (GatherNormalChildren rows))

normalizeDense :: Graph -> Int -> Int -> Graph
normalizeDense = normalizeDenseUsing Nothing

normalizeDenseUsing :: Maybe (IntMap IntSet) -> Graph -> Int -> Int -> Graph
normalizeDenseUsing supplied graph low high =
  runST
    ( let count = ((high - low) + 1)
       in stBind
            (newSTArray count Nothing)
            ( \table ->
                stBind
                  (newNormalChildren supplied count)
                  ( \descendants ->
                      stBind
                        (newSTArray count (0 - 1))
                        ( \inertness ->
                            stBind
                              (newSTArray count (low - 1))
                              ( \seen ->
                                  stBind
                                    (newSTArray count False)
                                    ( \rigid ->
                                        stBind
                                          (newSTArray count [])
                                          ( \candidates ->
                                              let state =
                                                    DenseNormalization
                                                      graph
                                                      low
                                                      table
                                                      descendants
                                                      inertness
                                                      seen
                                                      rigid
                                                      candidates
                                               in let entries = IM.toList (nodes graph)
                                                   in stBind
                                                        (normalLoad state entries)
                                                        ( \loaded ->
                                                            stBind
                                                              (normalGather state entries)
                                                              ( \gathered ->
                                                                  stBind
                                                                    (normalScopes state entries)
                                                                    ( \marked ->
                                                                        stBind
                                                                          (normalResults state entries)
                                                                          ( \result ->
                                                                              stReturn
                                                                                ( mkGraph
                                                                                    (nodesFromDistinctAscList result)
                                                                                    (links graph)
                                                                                    (nextId graph)
                                                                                )
                                                                          )
                                                                    )
                                                              )
                                                        )
                                          )
                                    )
                              )
                        )
                  )
            )
    )

normalLoad :: forall s. DenseNormalization s -> [(Int, Node)] -> ST s ()
normalLoad state entries =
  case entries of
    [] -> stReturn ()
    (n, v) : rest ->
      case state of
        DenseNormalization graph low table descendants inertness seen rigid candidates ->
          stBind
            (writeDense low table n (Just v))
            ( \loaded ->
                stBind
                  ( case descendants of
                      GatherNormalChildren rows ->
                        if equalFlag (flag v) Rigid
                          then stReturn ()
                          else case binder v of
                            Nothing -> stReturn ()
                            Just parent ->
                              stBind
                                (readDense low rows parent)
                                (\previous -> writeDense low rows parent (n : previous))
                      -- Rigid children have no effect on their parent's inertness.
                      -- The audited solver index contains all binding children.
                      CheckedNormalChildren _ ->
                        if equalFlag (flag v) Rigid
                          then writeDenseInt low inertness n 1
                          else stReturn ()
                  )
                  (\added -> normalLoad state rest)
            )

normalInert :: forall s. DenseNormalization s -> Int -> ST s Bool
normalInert state n =
  case state of
    DenseNormalization graph low table descendants inertness seen rigid candidates ->
      stBind
        (readDense low inertness n)
        ( \known ->
            if (known >= 0)
              then stReturn (known == 1)
              else
                stBind
                  (denseTableNode low table n)
                  ( \v ->
                      stBind
                        ( if isBottom (tag v)
                            then stReturn False
                            else case descendants of
                              GatherNormalChildren rows -> stBind (readDense low rows n) (normalAllInert state)
                              CheckedNormalChildren index -> case IM.lookup n index of
                                Nothing -> stReturn True
                                Just row -> normalAllInert state (IS.foldl (\rest child -> child : rest) [] row)
                        )
                        ( \answer ->
                            stBind
                              (writeDenseInt low inertness n (if answer then 1 else 0))
                              (\stored -> stReturn answer)
                        )
                  )
        )

normalAllInert :: forall s. DenseNormalization s -> [Int] -> ST s Bool
normalAllInert state pending =
  case pending of
    [] -> stReturn True
    n : rest ->
      stBind
        (normalInert state n)
        (\answer -> if answer then normalAllInert state rest else stReturn False)

normalGather :: forall s. DenseNormalization s -> [(Int, Node)] -> ST s ()
normalGather state entries =
  case entries of
    [] -> stReturn ()
    (n, v) : rest ->
      case state of
        DenseNormalization graph low table descendants inertness seen rigid candidates ->
          stBind
            ( if (isGen (tag v) || equalFlag (flag v) Rigid)
                then stReturn ()
                else
                  stBind
                    (normalInert state n)
                    ( \inert ->
                        if inert
                          then writeDense low rigid n True
                          else case binder v of
                            Nothing -> stReturn ()
                            Just parent ->
                              stBind
                                (denseTableNode low table parent)
                                ( \scope ->
                                    case tag scope of
                                      GGen root ->
                                        if (n == resolve graph root)
                                          then writeDense low rigid n True
                                          else
                                            stBind
                                              (readDense low candidates parent)
                                              ( \previous ->
                                                  writeDense
                                                    low
                                                    candidates
                                                    parent
                                                    (n : previous)
                                              )
                                      _ -> stReturn ()
                                )
                    )
            )
            (\gathered -> normalGather state rest)

normalScopes :: forall s. DenseNormalization s -> [(Int, Node)] -> ST s ()
normalScopes state entries =
  case entries of
    [] -> stReturn ()
    (n, v) : rest ->
      case state of
        DenseNormalization graph low table descendants inertness seen rigid candidates ->
          stBind
            ( case tag v of
                GGen root ->
                  stBind
                    (readDense low candidates n)
                    ( \pending ->
                        if L.null pending
                          then stReturn ()
                          else
                            stBind
                              (normalReach state n [root])
                              (\visited -> normalExistentials state n pending)
                    )
                _ -> stReturn ()
            )
            (\marked -> normalScopes state rest)

normalReach :: forall s. DenseNormalization s -> Int -> [Int] -> ST s ()
normalReach state stamp pending =
  case pending of
    [] -> stReturn ()
    original : rest ->
      case state of
        DenseNormalization graph low table descendants inertness seen rigid candidates ->
          let n = resolve graph original
           in stBind
                (readDense low seen n)
                ( \previous ->
                    if (previous == stamp)
                      then normalReach state stamp rest
                      else
                        stBind
                          (writeDenseInt low seen n stamp)
                          ( \marked ->
                              stBind
                                (denseTableNode low table n)
                                (\v -> normalReach state stamp (L.append (children (tag v)) rest))
                          )
                )

normalExistentials :: forall s. DenseNormalization s -> Int -> [Int] -> ST s ()
normalExistentials state stamp pending =
  case pending of
    [] -> stReturn ()
    n : rest ->
      case state of
        DenseNormalization graph low table descendants inertness seen rigid candidates ->
          stBind
            (readDense low seen n)
            ( \visited ->
                stBind
                  (writeDense low rigid n (visited /= stamp))
                  (\marked -> normalExistentials state stamp rest)
            )

normalResults ::
  forall s.
  DenseNormalization s ->
  [(Int, Node)] ->
  ST s [(Int, Node)]
normalResults state entries =
  case entries of
    [] -> stReturn []
    (n, v) : rest ->
      case state of
        DenseNormalization graph low table descendants inertness seen rigid candidates ->
          stBind
            (readDense low rigid n)
            ( \changed ->
                stBind
                  (normalResults state rest)
                  ( \tail ->
                      stReturn
                        ((n, if changed then mkNode (tag v) (binder v) Rigid else v) : tail)
                  )
            )

-- Reverse accumulation makes the postorder traversal linear in its output.
-- Reuse the representative for lookup and visit fixed-arity children
-- directly. The public accumulator retains its forward-prefix contract.
orderedVisitReverse :: Graph -> (IntSet, [Int]) -> Int -> (IntSet, [Int])
orderedVisitReverse graph state original =
  let visit (seen, order) requested =
        let identity = resolve graph requested
         in if IS.member identity seen
              then (seen, order)
              else
                let next = (IS.insert identity seen, order)
                    traversed = case tag (nodeAtRepresentative graph identity identity) of
                      GArr a b -> visit (visit next a) b
                      GTyApp f a -> visit (visit next f) a
                      GGen n -> visit next n
                      GCon _ arguments -> visitAll next arguments
                      _ -> next
                 in case traversed of
                      (visited, result) -> (visited, identity : result)
      -- Keep the lazy left fold for variable-length constructor arguments.
      visitAll current remaining = case remaining of
        [] -> current
        child : rest -> visitAll (visit current child) rest
   in visit state original

orderedVisit :: Graph -> (IntSet, [Int]) -> Int -> (IntSet, [Int])
orderedVisit graph (seen, prefix) original =
  case orderedVisitReverse graph (seen, []) original of
    (visited, result) -> (visited, L.append prefix (L.reverse result))

orderedBelow :: Graph -> Int -> [Int]
orderedBelow graph root =
  case orderedVisitReverse graph (IS.empty, []) root of
    (seen, order) -> L.reverse order

-- Direct loops keep the state operations visible to checked native lowering.
-- They preserve the corresponding ST library traversal order and error stops.
-- The immutable graph already owns one leaf for every live identity.
-- An empty slot uses the shared nil constructor, including gaps in the range.
denseLoadValidationTree ::
  forall s.
  Int ->
  STArray s (IntMapTree Node) ->
  DenseRoots ->
  IntMapTree Node ->
  ST s DenseRoots
denseLoadValidationTree low table roots tree =
  seq
    roots
    ( case tree of
        IntMapNil -> stReturn roots
        IntMapTip n node ->
          stBind
            (writeDense low table n tree)
            ( \_ ->
                stReturn (denseRecordRoot roots n node)
            )
        IntMapBin _ prefix left right ->
          let visit first second =
                stBind
                  (denseLoadValidationTree low table roots first)
                  (\mid -> denseLoadValidationTree low table mid second)
           in if IT.signBranch prefix then visit right left else visit left right
    )

-- Populate the intrusive reverse index and count actual leaves while checking
-- binders in signed ascending key order without allocating cons cells or
-- trusting cached IntMapBin counts. Each node has at most one binder, so
-- ends[n - low] safely holds its nextSibling slot until DFS overwrites it.
denseValidateDescendantsTree :: forall s. DenseValidation s -> IntMapTree Node -> ST s (Either String Int)
denseValidateDescendantsTree state tree = case state of
  DenseValidation _ low _ _ firstChild _ _ ends ->
    let visit count subtree =
          seq
            count
            ( case subtree of
                IntMapNil -> ST.pureE count
                IntMapTip n node ->
                  let next = count + 1
                   in case binder node of
                        Nothing -> seq next (ST.pureE next)
                        Just parent ->
                          stBind
                            (denseGetNode state parent)
                            ( \found -> case found of
                                Nothing -> ST.failE "missing binder"
                                Just _ ->
                                  let parentSlot = parent - low; childSlot = n - low
                                   in stBind
                                        (readSTArray firstChild parentSlot)
                                        ( \previous ->
                                            stBind
                                              (writeSTArray ends childSlot previous)
                                              ( \_ ->
                                                  stBind
                                                    (writeSTArray firstChild parentSlot childSlot)
                                                    ( \_ ->
                                                        seq next (ST.pureE next)
                                                    )
                                              )
                                        )
                            )
                IntMapBin _ prefix left right ->
                  let step first second = ST.bindE (visit count first) (\mid -> visit mid second)
                   in if IT.signBranch prefix then step right left else step left right
            )
     in visit 0 tree

-- The full graph already owns the keys in signed ascending order. Reading
-- them here lets the earlier table-loading pass release its entry list.
denseKindTree :: forall s. DenseValidation s -> IntMapTree Node -> ST s (Either String ())
denseKindTree state tree = case tree of
  IntMapNil -> ST.pureE ()
  IntMapTip n node -> ST.bindE (denseKind state n node) (\_ -> ST.pureE ())
  IntMapBin _ prefix left right ->
    let visit first second = ST.bindE (denseKindTree state first) (\_ -> denseKindTree state second)
     in if IT.signBranch prefix then visit right left else visit left right

denseAllStarChildren :: forall s. DenseValidation s -> Int -> [Kind] -> [Int] -> ST s (Either String DenseKindState)
denseAllStarChildren state n deferred values =
  case values of
    [] ->
      if L.all (\kind -> equalKind kind Star) (L.reverse deferred)
        then ST.pureE DenseStar
        else ST.failE "legacy type constructor has a non-* argument"
    entry : rest ->
      ST.bindE
        (denseChild state n entry)
        ( \answer ->
            case answer of
              DenseStar -> denseAllStarChildren state n deferred rest
              DenseKind kind -> denseAllStarChildren state n (kind : deferred) rest
              _ -> denseAllStarChildren state n deferred rest
        )

denseLoadOriginals :: forall s. DenseRebinding s -> [(Int, Node)] -> ST s ()
denseLoadOriginals state values =
  case values of
    [] -> stReturn ()
    entry : rest ->
      stBind (denseLoadOriginal state entry) (\ignored -> denseLoadOriginals state rest)

denseLoadRemainings :: forall s. DenseRebinding s -> [(Int, Node)] -> ST s ()
denseLoadRemainings state values =
  case values of
    [] -> stReturn ()
    entry : rest ->
      stBind (denseLoadRemaining state entry) (\ignored -> denseLoadRemainings state rest)

denseMarkOriginals :: forall s. DenseRebinding s -> [(Int, Node)] -> ST s ()
denseMarkOriginals state values =
  case values of
    [] -> stReturn ()
    entry : rest ->
      stBind (denseMarkOriginal state entry) (\ignored -> denseMarkOriginals state rest)

densePlaceEntries ::
  forall s.
  DenseRebinding s ->
  [(Int, Node)] ->
  ST s (Either String ())
densePlaceEntries state values =
  case values of
    [] -> ST.pureE ()
    entry : rest ->
      ST.bindE
        ( case entry of
            (n, v) -> densePlace state n
        )
        (\ignored -> densePlaceEntries state rest)

denseFinalNodes ::
  forall s.
  DenseRebinding s ->
  [(Int, Node)] ->
  ST s (Either String [(Int, Node)])
denseFinalNodes state values =
  case values of
    [] -> ST.pureE []
    entry : rest ->
      ST.bindE
        (denseFinalNode state entry)
        ( \answer ->
            ST.bindE (denseFinalNodes state rest) (\answers -> ST.pureE (answer : answers))
        )

denseRaiseOriginals ::
  forall s.
  DenseRebinding s ->
  [(Int, Node)] ->
  ST s (Either String ())
denseRaiseOriginals state values =
  case values of
    [] -> ST.pureE ()
    entry : rest ->
      ST.bindE (denseRaiseOriginal state entry) (\ignored -> denseRaiseOriginals state rest)

denseCheckOriginals ::
  forall s.
  DenseRebinding s ->
  DensePermissions s ->
  DensePermissions s ->
  [(Int, Node)] ->
  ST s (Either String ())
denseCheckOriginals state oldPermissions raisedPermissions values =
  case values of
    [] -> ST.pureE ()
    entry : rest ->
      ST.bindE
        (denseCheckOriginal state oldPermissions raisedPermissions entry)
        (\ignored -> denseCheckOriginals state oldPermissions raisedPermissions rest)

denseCheckMergeEntries ::
  forall s.
  Int ->
  STArray s [Int] ->
  STArray s (Maybe Int) ->
  DensePermissions s ->
  [(Int, Node)] ->
  ST s (Either String ())
denseCheckMergeEntries = denseCheckMergeEntriesWith denseCheckMerges

denseCheckMergeEntriesWith checkClass low classes raised raisedPermissions values =
  case values of
    [] -> ST.pureE ()
    entry : rest ->
      ST.bindE
        ( case entry of
            (n, v) ->
              stBind
                (readDense low classes n)
                (\members -> checkClass low raised raisedPermissions members)
        )
        (\ignored -> denseCheckMergeEntriesWith checkClass low classes raised raisedPermissions rest)

denseLoadParents :: forall s. Int -> STArray s [Int] -> Int -> [Int] -> ST s ()
denseLoadParents low parents n values =
  case values of
    [] -> stReturn ()
    entry : rest ->
      stBind
        ( stBind
            (readDense low parents entry)
            (\previous -> writeDense low parents entry (n : previous))
        )
        (\ignored -> denseLoadParents low parents n rest)

denseMarks :: forall s. DenseRebinding s -> [Int] -> ST s ()
denseMarks state values =
  case values of
    [] -> stReturn ()
    entry : rest -> stBind (denseMark state entry) (\ignored -> denseMarks state rest)

densePlaces :: forall s. DenseRebinding s -> [Int] -> ST s (Either String ())
densePlaces state values =
  case values of
    [] -> ST.pureE ()
    entry : rest -> ST.bindE (densePlace state entry) (\ignored -> densePlaces state rest)

denseCommonFold :: forall s. DenseRebinding s -> Int -> [Int] -> ST s (Either String Int)
denseCommonFold state initial values =
  case values of
    [] -> ST.pureE initial
    value : rest ->
      ST.bindE (denseCommon state initial value) (\next -> denseCommonFold state next rest)

densePermissionChildren ::
  forall s.
  Int ->
  STArray s (Maybe Int) ->
  STArray s Int ->
  STArray s Int ->
  [(Int, Node)] ->
  ST s ()
densePermissionChildren low binding descHead descNext values =
  case values of
    [] -> stReturn ()
    (n, v) : rest ->
      stBind
        ( if equalFlag (flag v) Rigid
            then stReturn ()
            else
              stBind
                (readDense low binding n)
                ( \parent ->
                    case parent of
                      Nothing -> stReturn ()
                      Just b ->
                        let parentSlot = b - low; childSlot = n - low
                         in stBind
                              (readSTArray descHead parentSlot)
                              ( \previous ->
                                  stBind
                                    (writeSTArray descNext childSlot previous)
                                    (\_ -> writeSTArray descHead parentSlot childSlot)
                              )
                )
        )
        (\ignored -> densePermissionChildren low binding descHead descNext rest)

denseCheckMergeRest ::
  forall s.
  Int ->
  STArray s (Maybe Int) ->
  DensePermissions s ->
  Int ->
  [Int] ->
  ST s (Either String ())
denseCheckMergeRest low raised permissions first values =
  case values of
    [] -> ST.pureE ()
    entry : rest ->
      ST.bindE
        ( stBind
            (readDense low raised first)
            ( \a ->
                stBind
                  (readDense low raised entry)
                  ( \b ->
                      if L.not (equalMaybeInt a b)
                        then ST.pureE ()
                        else
                          stBind
                            (densePermission permissions first)
                            ( \pa ->
                                if equalPermission pa Red
                                  then ST.failE "cannot merge distinct protected type variables"
                                  else
                                    stBind
                                      (densePermission permissions entry)
                                      ( \pb ->
                                          ST.check
                                            (L.not (equalPermission pb Red))
                                            "cannot merge distinct protected type variables"
                                      )
                            )
                  )
            )
        )
        (\ignored -> denseCheckMergeRest low raised permissions first rest)
