-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.ClassDemand where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- Frames denote RHS abstraction regions, not the entire scope of a let.
-- A child finishes before its parent; an instantiated binding finishes
-- before the receiving region. Completed siblings use this same order.
data Frame = Frame Int (Maybe Int) Int

data Seed = Seed Int String Int

data Use = Use Int Int Int

data Demand
  = Empty
  | SeedNode Int
  | UnionNodes [Int]
  | RefNode Int
  | InstantiateNode Int Int

-- Origins retain the whole path as a DAG. In particular, two uses of h
-- inside j remain distinct when both requirements are instantiated at k.
data Origin = SeedOrigin Int | InstantiatedOrigin Int Int

data Slot = Slot Int String Int Origin

-- Allocation owns its supply; container cardinality is not an identity.
data Universe
  = Universe Int (IntMap Slot) (IntMap Int) (IntMap (IntMap Int))
  | InheritedUniverse Int (IntMap Slot) (IntMap Int) (IntMap IntSet)
  | SingleCopyUniverse Int (IntMap Slot) (IntMap Int) Int (IntMap Int) (IntMap IntSet)

data Plan = Plan Universe (IntMap IntSet) Int

data Discovery = Discovery Universe (IntMap IntSet) [(Int, Int)]

frameId :: Frame -> Int
frameId (Frame identity _ _) = identity

frameParent :: Frame -> Maybe Int
frameParent (Frame _ parent _) = parent

frameFinish :: Frame -> Int
frameFinish (Frame _ _ finish) = finish

seedId :: Seed -> Int
seedId (Seed identity _ _) = identity

seedClass :: Seed -> String
seedClass (Seed _ name _) = name

seedOwner :: Seed -> Int
seedOwner (Seed _ _ owner) = owner

useId :: Use -> Int
useId (Use identity _ _) = identity

useBinding :: Use -> Int
useBinding (Use _ binding _) = binding

useReceiver :: Use -> Int
useReceiver (Use _ _ receiver) = receiver

slotId :: Slot -> Int
slotId (Slot identity _ _ _) = identity

classOf :: Slot -> String
classOf (Slot _ name _ _) = name

ownerOf :: Slot -> Int
ownerOf (Slot _ _ owner _) = owner

originOf :: Slot -> Origin
originOf (Slot _ _ _ origin) = origin

universeSlots :: Universe -> IntMap Slot
universeSlots (Universe _ slots _ _) = slots
universeSlots (InheritedUniverse _ slots _ _) = slots
universeSlots (SingleCopyUniverse _ slots _ _ _ _) = slots

universeSeeds :: Universe -> IntMap Int
universeSeeds (Universe _ _ seeds _) = seeds
universeSeeds (InheritedUniverse _ _ seeds _) = seeds
universeSeeds (SingleCopyUniverse _ _ seeds _ _ _) = seeds

universeTransitions :: Universe -> IntMap (IntMap Int)
universeTransitions (Universe _ _ _ transitions) = transitions
universeTransitions (InheritedUniverse _ _ _ transitions) = IM.map identityMappings transitions
universeTransitions (SingleCopyUniverse _ _ _ use copies inherited) =
  IM.insertWith IM.union use copies (IM.map identityMappings inherited)

identityMappings inputs =
  IM.fromDistinctAscList (map (\slot -> (slot, slot)) (IS.toAscList inputs))

nextSlot :: Universe -> Int
nextSlot (Universe next _ _ _) = next
nextSlot (InheritedUniverse next _ _ _) = next
nextSlot (SingleCopyUniverse next _ _ _ _ _) = next

emptyUniverse :: Universe
emptyUniverse = Universe 0 IM.empty IM.empty IM.empty

advanceSlot :: Int -> Int
advanceSlot next =
  if next < 0 then panic "identity supply exhausted" else advanceIdentity next 1

planUniverse :: Plan -> Universe
planUniverse (Plan universe _ _) = universe

nodeSets :: Plan -> IntMap IntSet
nodeSets (Plan _ values _) = values

universeSize :: Plan -> Int
universeSize plan = IM.size (universeSlots (planUniverse plan))

saturationUpdates :: Plan -> Int
saturationUpdates (Plan _ _ updates) = updates

require :: forall a. String -> Int -> IntMap a -> Either String a
require label identity values =
  case IM.lookup identity values of
    Nothing -> Left ("class demand: unknown " ++ (label ++ (" " ++ showInt identity)))
    Just value -> Right value

slotsAt :: Plan -> Int -> Either String [Int]
slotsAt plan identity = mapEither IS.toAscList (require "demand node" identity (nodeSets plan))

slotAt :: Plan -> Int -> Either String Slot
slotAt plan identity = require "slot" identity (universeSlots (planUniverse plan))

slotClass :: Plan -> Int -> Either String String
slotClass plan identity = mapEither classOf (slotAt plan identity)

slotOwner :: Plan -> Int -> Either String Int
slotOwner plan identity = mapEither ownerOf (slotAt plan identity)

slotOrigin :: Plan -> Int -> Either String Origin
slotOrigin plan identity = mapEither originOf (slotAt plan identity)

seedSlot :: Plan -> Int -> Either String Int
seedSlot plan identity = require "seed" identity (universeSeeds (planUniverse plan))

instantiateIn :: Universe -> Int -> Int -> Either String Int
instantiateIn universe use slot = case universe of
  Universe _ _ _ transitions -> do
    mapping <- require "reachable instantiation" use transitions
    require "instantiation input slot" slot mapping
  InheritedUniverse _ _ _ transitions -> inheritedInput transitions use slot
  SingleCopyUniverse _ _ _ copying copies inherited ->
    if use /= copying
      then inheritedInput inherited use slot
      else case IM.lookup slot copies of
        Just target -> Right target
        Nothing ->
          let inputs = IM.findWithDefault IS.empty use inherited
           in checkInheritedInput inputs slot

inheritedInput transitions use slot = do
  inputs <- require "reachable instantiation" use transitions
  checkInheritedInput inputs slot

checkInheritedInput inputs slot = do
  ensure (IS.member slot inputs) ("class demand: unknown instantiation input slot " ++ showInt slot)
  Right slot

instantiateSlot :: Plan -> Int -> Int -> Either String Int
instantiateSlot plan use slot = instantiateIn (planUniverse plan) use slot

selectedSlotCount :: Plan -> [Int] -> Either String Int
selectedSlotCount plan nodes =
  do
    values <- traverseEither (\n -> require "demand node" n (nodeSets plan)) nodes
    Right (IS.size (IS.unions values))

transitionCount :: Plan -> Int
transitionCount plan = case planUniverse plan of
  Universe _ _ _ transitions -> foldlStrict (\count mapping -> count + IM.size mapping) 0 (IM.elems transitions)
  InheritedUniverse _ _ _ transitions -> foldlStrict (\count inputs -> count + IS.size inputs) 0 (IM.elems transitions)
  SingleCopyUniverse _ _ _ _ copies inherited ->
    foldlStrict
      (\count inputs -> count + IS.size inputs)
      (IM.size copies)
      (IM.elems inherited)

dependencies :: Demand -> [Int]
dependencies demand =
  case demand of
    Empty -> []
    SeedNode _ -> []
    UnionNodes nodes -> nodes
    RefNode node -> [node]
    InstantiateNode _ node -> [node]

-- Validation needs only the first failure. Finish each check before
-- moving to the next input, keeping successful payloads lazy.
validateEach :: forall a b. (a -> Either String b) -> [a] -> Either String ()
validateEach check xs = case xs of
  [] -> Right ()
  x : rest -> case check x of Left e -> Left e; Right _ -> validateEach check rest

validateFrame :: IntMap Frame -> Frame -> Either String ()
validateFrame frames frame =
  do
    ensure
      (frameId frame >= 0 && frameFinish frame >= 0)
      "class demand: negative frame identity or finish rank"
    case frameParent frame of
      Nothing -> Right ()
      Just identity ->
        do
          parent <- require "parent frame" identity frames
          ensure
            (frameFinish parent > frameFinish frame)
            "class demand: parent frame must finish after its child"

validateSeed :: IntMap Frame -> Seed -> Either String ()
validateSeed frames seed =
  do
    ensure (seedId seed >= 0) "class demand: negative seed identity"
    ensure (not (eqString (seedClass seed) "")) "class demand: empty class identity"
    require "seed owner frame" (seedOwner seed) frames
    Right ()

validateUse :: IntMap Frame -> Use -> Either String ()
validateUse frames use =
  do
    ensure (useId use >= 0) "class demand: negative use identity"
    binding <- require "binding frame" (useBinding use) frames
    receiver <- require "receiver frame" (useReceiver use) frames
    ensure
      (frameFinish receiver > frameFinish binding)
      "class demand: instantiation receiver must finish after its binding"

validateNode ::
  IntMap Seed ->
  IntMap Use ->
  IntMap Demand ->
  (Int, Demand) ->
  Either String ()
validateNode seeds uses nodes (identity, demand) =
  do
    ensure (identity >= 0) "class demand: negative demand node identity"
    validateEach (\n -> require "demand dependency" n nodes) (dependencies demand)
    case demand of
      SeedNode seed -> do require "seed" seed seeds; Right ()
      InstantiateNode use _ -> do require "use" use uses; Right ()
      _ -> Right ()

-- Parent ranks strictly increase, so this walk is acyclic after validation.
beneath :: IntMap Frame -> Int -> Int -> Bool
beneath frames owner binding =
  if owner == binding
    then True
    else case frameParent (IM.get owner frames) of
      Nothing -> False
      Just parent -> beneath frames parent binding

dependentNodes :: IntMap Demand -> IntMap IntSet
dependentNodes nodes =
  let visit result (output, demand) =
        let add current input =
              let row = IS.insert output (IM.findWithDefault IS.empty input current)
               in seq row (IM.insert input row current)
         in foldlStrict add result (dependencies demand)
   in foldlStrict visit (IM.map (\_ -> IS.empty) nodes) (IM.toAscList nodes)

allocateSeeds :: IntMap Seed -> Universe
allocateSeeds seeds =
  let visit identity slots origins remaining = case remaining of
        [] -> Universe identity slots origins IM.empty
        seed : rest ->
          let next = advanceSlot identity
              slot = Slot identity (seedClass seed) (seedOwner seed) (SeedOrigin (seedId seed))
              allocated = IM.insert identity slot slots
              known = IM.insert (seedId seed) identity origins
           in seq next (seq allocated (seq known (visit next allocated known rest)))
   in visit 0 IM.empty IM.empty (IM.elems seeds)

-- Discovery follows actual seed/node paths. It does not form the unrelated
-- seed-by-use Cartesian product, which would explode for unused local lets.
-- A copied token's owner rank strictly increases. Identity transports never
-- create tokens. With finite uses/ranks, token paths are finite; with finite
-- demand nodes, each (node, slot) fact is enqueued at most once.
-- A changing path has at most frameCount - 1 steps, branching over finitely
-- many syntactic uses. Thus seedCount * sum(useCount ^ k) for those depths
-- is a coarse finite bound; the worst case is deliberately exponential,
-- not an unproved polynomial claim. Reachability avoids unrelated paths.
addFact :: Int -> Int -> Discovery -> Discovery
addFact node slot (Discovery universe values pending) =
  let previous = IM.get node values
   in if IS.member slot previous
        then Discovery universe values pending
        else
          Discovery
            universe
            (IM.insert node (IS.insert slot previous) values)
            ((node, slot) : pending)

allocateAt :: IntMap Frame -> Use -> Int -> Universe -> Either String (Int, Universe)
allocateAt frames use input universe =
  case universe of
    InheritedUniverse next slots seeds _ ->
      allocateAt frames use input (Universe next slots seeds (universeTransitions universe))
    SingleCopyUniverse next slots seeds _ _ _ ->
      allocateAt frames use input (Universe next slots seeds (universeTransitions universe))
    Universe next slots seeds transitions ->
      let previous = IM.findWithDefault IM.empty (useId use) transitions
       in case IM.lookup input previous of
            Just output -> Right (output, universe)
            Nothing ->
              do
                slot <- require "discovery slot" input slots
                ensure
                  ( beneath frames (ownerOf slot) (useBinding use)
                      || beneath frames (useBinding use) (ownerOf slot)
                  )
                  "class demand: unrelated owner escaped into a binding interface"
                if beneath frames (ownerOf slot) (useBinding use)
                  then do
                    let owner = IM.get (ownerOf slot) frames
                    let receiver = IM.get (useReceiver use) frames
                    ensure
                      (frameFinish receiver > frameFinish owner)
                      "class demand: origin copy did not increase its owner finish rank"
                    let output = next; following = advanceSlot next
                    let fresh =
                          Slot
                            output
                            (classOf slot)
                            (useReceiver use)
                            (InstantiatedOrigin (useId use) input)
                    seq
                      following
                      ( Right
                          ( output,
                            Universe
                              following
                              (IM.insert output fresh slots)
                              seeds
                              (IM.insert (useId use) (IM.insert input output previous) transitions)
                          )
                      )
                  else
                    Right
                      ( input,
                        Universe
                          next
                          slots
                          seeds
                          (IM.insert (useId use) (IM.insert input input previous) transitions)
                      )

discoverDependent ::
  IntMap Frame ->
  IntMap Use ->
  IntMap Demand ->
  Int ->
  Discovery ->
  Int ->
  Either String Discovery
discoverDependent frames uses nodes slot state output =
  case state of
    Discovery universe values pending ->
      do
        transported <-
          case IM.get output nodes of
            InstantiateNode use _ -> allocateAt frames (IM.get use uses) slot universe
            RefNode _ -> Right (slot, universe)
            UnionNodes _ -> Right (slot, universe)
            _ -> Left "class demand: invalid reverse dependency"
        case transported of
          (target, next) -> Right (addFact output target (Discovery next values pending))

discover ::
  IntMap Frame ->
  IntMap Use ->
  IntMap Demand ->
  IntMap IntSet ->
  [(Int, Int)] ->
  Discovery ->
  Either String Discovery
discover frames uses nodes dependents front state =
  case front of
    [] ->
      case state of
        Discovery universe values [] -> Right state
        Discovery universe values pending ->
          discover
            frames
            uses
            nodes
            dependents
            (reverse pending)
            (Discovery universe values [])
    (node, slot) : rest ->
      do
        next <-
          foldM
            (discoverDependent frames uses nodes slot)
            state
            (IS.toAscList (IM.get node dependents))
        discover frames uses nodes dependents rest next

discoverUniverse ::
  IntMap Frame ->
  IntMap Seed ->
  IntMap Use ->
  IntMap Demand ->
  IntMap IntSet ->
  Either String Discovery
discoverUniverse frames seeds uses nodes dependents =
  let universe = allocateSeeds seeds
      empty = Discovery universe (IM.map (\_ -> IS.empty) nodes) []
      seedFact state (node, demand) = case demand of
        SeedNode seed -> addFact node (IM.get seed (universeSeeds universe)) state
        _ -> state
      initial = foldlStrict seedFact empty (IM.toAscList nodes)
   in discover frames uses nodes dependents [] initial

-- This phase receives an immutable, already allocated universe. Every
-- operation below is set union or transition lookup: no new origin exists
-- in the fixed-point loop, and missing preallocation is an explicit error.
evaluate :: Universe -> IntMap IntSet -> Demand -> Either String IntSet
evaluate universe values demand =
  case demand of
    Empty -> Right IS.empty
    SeedNode seed ->
      do
        slot <- require "seed" seed (universeSeeds universe)
        Right (IS.singleton slot)
    UnionNodes nodes -> Right (IS.unions (map (\n -> IM.get n values) nodes))
    RefNode node -> Right (IM.get node values)
    InstantiateNode use node ->
      do
        targets <- traverseEither (instantiateIn universe use) (IS.toAscList (IM.get node values))
        Right (IS.fromList targets)

saturate ::
  Universe ->
  IntSet ->
  IntMap Demand ->
  IntMap IntSet ->
  IntSet ->
  IntMap IntSet ->
  Int ->
  Either String (IntMap IntSet, Int)
saturate universe = saturateWith (evaluate universe)

saturateWith ::
  (IntMap IntSet -> Demand -> Either String IntSet) ->
  IntSet ->
  IntMap Demand ->
  IntMap IntSet ->
  IntSet ->
  IntMap IntSet ->
  Int ->
  Either String (IntMap IntSet, Int)
saturateWith evaluateNode admissible nodes dependents pending values updates =
  let loop work known changes = case IS.minView work of
        Nothing -> Right (known, updates + changes)
        Just (identity, rest) -> case evaluateNode known (IM.get identity nodes) of
          Left message -> Left message
          Right result ->
            let previous = IM.get identity known
             in if not (IS.isSubsetOf previous result)
                  then Left "class demand: nonmonotone demand equation"
                  -- Monotonicity proves that equal cardinalities mean equal sets.
                  else
                    if IS.size previous == IS.size result
                      then loop rest known changes
                      else
                        if not (IS.isSubsetOf result admissible)
                          then Left "class demand: saturation escaped its immutable universe"
                          else
                            let following = IS.union rest (IM.get identity dependents)
                                changed = changes + 1
                             in seq changed (loop following (IM.insert identity result known) changed)
   in loop pending values 0

-- Without instantiation the seed universe is already complete. If each
-- input precedes its output, the ascending saturation worklist visits
-- every node once, after all its inputs have reached their final sets.
-- Keep those sets shared instead of forwarding each slot along every edge.
orderedEquation node demand = case demand of
  InstantiateNode _ _ -> False
  _ -> all (\input -> input < node) (dependencies demand)

solveOrdered seeds nodes =
  let universe = allocateSeeds seeds
      visit values updates entries = case entries of
        [] -> Right (Plan universe values updates)
        (node, demand) : rest -> case evaluate universe values demand of
          Left e -> Left e
          Right result ->
            let next = IM.insert node result values
                count = if IS.null result then updates else updates + 1
             in seq next (seq count (visit next count rest))
   in visit IM.empty 0 (IM.toAscList nodes)

-- An instantiation only copies origins owned by its binding or its subtree.
-- If every seed owner strictly encloses every binding that is instantiated,
-- all transports are identities and no other owner can be created. Check
-- distinct frames, regardless of the number of occurrences or seed slots.
inheritsEveryOrigin :: IntMap Frame -> IntMap Seed -> IntMap Use -> IntMap Demand -> Bool
inheritsEveryOrigin frames seeds uses nodes =
  let owners = IS.toAscList (IS.fromList (map seedOwner (IM.elems seeds)))
      bindings =
        foldlStrict
          ( \seen demand -> case demand of
              InstantiateNode use _ -> IS.insert (useBinding (IM.get use uses)) seen
              _ -> seen
          )
          IS.empty
          (IM.elems nodes)
   in all (\binding -> all (\owner -> owner /= binding && beneath frames binding owner) owners) (IS.toAscList bindings)

-- Only seeds can change on empty inputs. Each productive visit schedules
-- every dependent, so the omitted initial visits cannot affect the update
-- order or count, even when requirements flow through a cycle.
-- Filter the tree directly. A right fold that skips a long run of nodes
-- can force a chain of deferred tails on the native stack.
seedWork :: IntMap Demand -> IntSet
seedWork nodes = IM.keysSet (IM.filter (\d -> case d of SeedNode _ -> True; _ -> False) nodes)

-- Owner propagation classifies each instantiation before slot discovery.
-- An invalid transport leaves error selection to the original FIFO.
copySites ::
  IntMap Frame ->
  IntMap Seed ->
  IntMap Use ->
  IntMap Demand ->
  IntMap IntSet ->
  Maybe [Int]
copySites frames seeds uses nodes dependents =
  mapOptional fst (copySitesWithTargets frames seeds uses nodes dependents)

copySitesWithTargets ::
  IntMap Frame ->
  IntMap Seed ->
  IntMap Use ->
  IntMap Demand ->
  IntMap IntSet ->
  Maybe ([Int], IntSet)
copySitesWithTargets frames seeds uses nodes dependents =
  let bad = 0 - 1
      transport use owner =
        if owner < 0
          then owner
          else
            if beneath frames owner (useBinding use)
              then useReceiver use
              else if beneath frames (useBinding use) owner then owner else bad
      evaluateOwners values demand = case demand of
        Empty -> IS.empty
        SeedNode seed -> IS.singleton (seedOwner (IM.get seed seeds))
        UnionNodes inputs -> IS.unions (map (\n -> IM.get n values) inputs)
        RefNode input -> IM.get input values
        InstantiateNode use input -> IS.map (transport (IM.get use uses)) (IM.get input values)
      fixed pending values = case IS.minView pending of
        Nothing -> values
        Just (output, rest) ->
          let next = evaluateOwners values (IM.get output nodes)
           in if sameSlots next (IM.get output values)
                then fixed rest values
                else fixed (IS.union rest (IM.get output dependents)) (IM.insert output next values)
      owners = fixed (seedWork nodes) (IM.map (\_ -> IS.empty) nodes)
   in if IM.allWithKey (\_ row -> not (IS.member bad row)) owners
        then
          let collect demand = case demand of
                InstantiateNode use input ->
                  let binding = useBinding (IM.get use uses)
                      changing = IS.filter (\owner -> beneath frames owner binding) (IM.get input owners)
                   in if IS.null changing then Nothing else Just changing
                _ -> Nothing
              copies = IM.mapMaybe collect nodes
           in Just (IM.keys copies, IS.unions (IM.elems copies))
        else Nothing

-- Discovery is only responsible for the slot supply. Keep just the
-- backwards slice of nodes that can reach a copy and the seed owners
-- that can change there. Once a copy has an invariant owner its later
-- transports are identities too. Saturation publishes the full node sets.
data CopyEdge
  = ForwardCopy [CopyEdge]
  | MergeCopy Int [CopyEdge]
  | MakeCopy Use [CopyEdge]

data CopyWork = CopyWork Int Int [CopyEdge]

copyInputs nodes sites =
  let walk seen pending = case pending of
        [] -> seen
        n : rest ->
          if IS.member n seen
            then walk seen rest
            else
              let reached = IS.insert n seen
                  more = append (dependencies (IM.get n nodes)) rest
               in seq reached (walk reached more)
   in walk IS.empty sites

-- Edges and seeds remain in ascending node order. Each edge still costs
-- one FIFO round. Every productive cycle enters at a union and only a
-- union can receive the same fact along different paths. A repeated use
-- shares its allocated copy, including when two input slots coincide
-- after transport. Recording merges is sufficient to break all cycles.
discoverCopies frames seeds uses nodes dependents sites changing =
  let universe = allocateSeeds seeds
      live = copyInputs nodes sites
      copying = IS.fromList sites
      link output =
        let next = IM.get output edges
         in case IM.get output nodes of
              InstantiateNode use _ ->
                if IS.member output copying then MakeCopy (IM.get use uses) next else ForwardCopy next
              UnionNodes (_ : _ : _) -> MergeCopy output next
              _ -> ForwardCopy next
      edges = IM.map (\targets -> map link (IS.toAscList (IS.intersection live targets))) dependents
      enqueue slot owner following pending = case following of
        [] -> pending
        _ -> CopyWork slot owner following : pending
      seedWorkItem pending (n, demand) = case demand of
        SeedNode seed ->
          let owner = seedOwner (IM.get seed seeds)
           in if IS.member owner changing && IS.member n live
                then enqueue (IM.get seed (universeSeeds universe)) owner (IM.get n edges) pending
                else pending
        _ -> pending
      run current seen queue pending = case queue of
        [] -> case pending of
          [] -> Right current
          _ -> run current seen (reverse pending) []
        CopyWork slot owner targets : rest -> step current seen rest pending slot owner targets
      step current seen queue pending slot owner targets = case targets of
        [] -> run current seen queue pending
        edge : rest ->
          let forward known next =
                let work = enqueue slot owner next pending
                 in seq work (step current known queue work slot owner rest)
           in case edge of
                ForwardCopy next -> forward seen next
                MergeCopy n next ->
                  let slots = IM.findWithDefault IS.empty n seen
                   in if IS.member slot slots
                        then step current seen queue pending slot owner rest
                        else
                          let updated = IM.insert n (IS.insert slot slots) seen
                           in seq updated (forward updated next)
                MakeCopy use next ->
                  if beneath frames owner (useBinding use)
                    then case allocateAt frames use slot current of
                      Left e -> Left e
                      Right (target, updated) ->
                        let receiver = useReceiver use
                            work = if IS.member receiver changing then enqueue target receiver next pending else pending
                         in seq work (step updated seen queue work slot owner rest)
                    else forward seen next
   in run universe IM.empty [] (foldlStrict seedWorkItem [] (IM.toAscList nodes))

-- A transport replaces only the slots copied at that use. All other
-- inputs survive unchanged. Publish those identities from the final
-- saturated input sets, never from the projected discovery graph.
solveTransports nodes dependents sites universe = do
  let copies = universeTransitions universe
      evaluateNode values demand = case demand of
        InstantiateNode use input ->
          let inputs = IM.get input values
           in case IM.lookup use copies of
                Nothing -> Right inputs
                Just row ->
                  Right
                    ( foldlStrict
                        ( \slots (slot, target) ->
                            if IS.member slot inputs
                              then IS.insert target (IS.delete slot slots)
                              else slots
                        )
                        inputs
                        (IM.toAscList row)
                    )
        _ -> evaluate universe values demand
  (values, updates) <- saturateWith evaluateNode (IM.keysSet (universeSlots universe)) nodes dependents (seedWork nodes) (IM.map (\_ -> IS.empty) nodes) 0
  let collect seen demand = case demand of
        InstantiateNode use input ->
          let inputs = IM.get input values
              merged = IS.union inputs (IM.findWithDefault IS.empty use seen)
           in if IS.null inputs then seen else seq merged (IM.insert use merged seen)
        _ -> seen
      identities use inputs = case IM.lookup use copies of
        Nothing -> Just inputs
        Just row ->
          let rest = IS.difference inputs (IM.keysSet row)
           in if IS.null rest then Nothing else Just rest
      inherited = IM.mapMaybeWithKey identities (foldlStrict collect IM.empty (IM.elems nodes))
      next = nextSlot universe
      slots = universeSlots universe
      origins = universeSeeds universe
      final = case sites of
        [] -> InheritedUniverse next slots origins inherited
        [site] -> case IM.get site nodes of
          InstantiateNode use _ -> SingleCopyUniverse next slots origins use (IM.get use copies) inherited
          _ -> universe
        _ -> Universe next slots origins (IM.unionWith IM.union copies (IM.map identityMappings inherited))
  Right (Plan final values updates)

-- Keep the original entry points for callers with a validated graph.
discoverValidated ::
  IntMap Frame ->
  IntMap Seed ->
  IntMap Use ->
  IntMap Demand ->
  IntMap IntSet ->
  Either String Discovery
discoverValidated = discoverUniverse

solveInherited :: IntMap Seed -> IntMap Demand -> IntMap IntSet -> Either String Plan
solveInherited seeds nodes dependents =
  solveTransports nodes dependents [] (allocateSeeds seeds)

solveSingleCopy ::
  IntMap Frame ->
  IntMap Seed ->
  IntMap Use ->
  IntMap Demand ->
  IntMap IntSet ->
  Int ->
  Either String Plan
solveSingleCopy frames seeds uses nodes dependents copying =
  case IM.get copying nodes of
    InstantiateNode site _ -> do
      let owners = IS.fromList (map seedOwner (IM.elems seeds))
      universe <- discoverCopies frames seeds uses nodes dependents [copying] owners
      _ <- require "reachable instantiation" site (universeTransitions universe)
      solveTransports nodes dependents [copying] universe
    _ -> Left "class demand: missing copying instantiation"

-- Compare the bitmaps without expanding every propagated slot into a list.
sameSlots :: IntSet -> IntSet -> Bool
sameSlots a b = IS.size a == IS.size b && IS.isSubsetOf a b

solve :: [Frame] -> [Seed] -> [Use] -> IntMap Demand -> Either String Plan
solve frameList seedList useList nodes =
  do
    let frames = IM.fromList (map (\f -> (frameId f, f)) frameList)
    let seeds = IM.fromList (map (\s -> (seedId s, s)) seedList)
    let uses = IM.fromList (map (\u -> (useId u, u)) useList)
    ensure (IM.size frames == length frameList) "class demand: duplicate frame identity"
    ensure (IM.size seeds == length seedList) "class demand: duplicate seed identity"
    ensure (IM.size uses == length useList) "class demand: duplicate use identity"
    ensure
      (IS.size (IS.fromList (map frameFinish frameList)) == length frameList)
      "class demand: duplicate frame finish rank"
    validateEach (validateFrame frames) (IM.elems frames)
    validateEach (validateSeed frames) (IM.elems seeds)
    validateEach (validateUse frames) (IM.elems uses)
    validateEach (validateNode seeds uses nodes) (IM.toAscList nodes)
    -- With no validated seed there can be no reachable fact or origin.
    -- Keep every guard above, including dependency/use validation, but
    -- avoid constructing reverse edges and replaying the empty fixed point.
    -- Retain every demand-node key, even for disconnected empty components.
    if IM.null seeds
      then
        Right
          ( Plan
              emptyUniverse
              (IM.map (\_ -> IS.empty) nodes)
              0
          )
      else
        if IM.allWithKey orderedEquation nodes
          then solveOrdered seeds nodes
          else do
            let dependents = dependentNodes nodes
            if inheritsEveryOrigin frames seeds uses nodes
              then solveInherited seeds nodes dependents
              else case copySitesWithTargets frames seeds uses nodes dependents of
                Just ([], _) -> solveInherited seeds nodes dependents
                Just (sites, changing) -> do
                  universe <- discoverCopies frames seeds uses nodes dependents sites changing
                  solveTransports nodes dependents sites universe
                Nothing -> do
                  Discovery universe _ _ <- discoverValidated frames seeds uses nodes dependents
                  (values, updates) <- saturate universe (IM.keysSet (universeSlots universe)) nodes dependents (seedWork nodes) (IM.map (\_ -> IS.empty) nodes) 0
                  Right (Plan universe values updates)
