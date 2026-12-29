-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Companion to the production object. Definition ordinals address its
-- one copy of each RHS. Only the ordered data environments are shared.
-- The original declarations do not follow the rescheduled SCC order.
module Bootstrap.ArtifactIndex
  ( Index (..), Group (..), codec, Source (..), capture, charge, meter, replay )
where

import Bootstrap.ArtifactDeclarations (Codec (..), via, name, pair, triple, list)
import qualified Bootstrap.ArtifactDeclarations as AD
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.ArtifactFinal as Final
import qualified Bootstrap.ArtifactGroups as G
import Bootstrap.ArtifactManifest (word, flag, symbol, choice, unit)
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.ArtifactTypes as T
import qualified Bootstrap.Data as D
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.IntSet as S
import qualified Bootstrap.Map as M
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.SourceEquality as Equality
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Syntax as X
import MLF.Primitive

-- The import site (including a selection of nothing) is relevant even
-- when no source-level name from this module occurs in any term.
-- Layout keys include the distinction between DataDecl and DataDeclK.
data Index = Index [(String,[(String,Selection)])] [(String,Bool)] [[Int]] [O.Symbol] [Group]
data Group = Group Spine !Int [(Int,Int)] [XName]

-- The candidate SCC used to prepare a group can split after lowering.
-- Keep its one parameter vector and record only the lexical boundaries.
-- Zero binds one non-recursive value. A positive width is a letrec.
data Spine = Single Bool | Layers [Int]

-- Only the ordinal and the target key cross the wire. For accounting
-- use the same types which have already passed the source slot checks.
data Source = Source Index [DataDecl] (IntMap XType) (Map String Int)

members = via lower (either (const Abstract) (either (const AllMembers) Members))
            (choice unit (choice unit (list name)))
  where
    lower m = case m of
      Abstract -> Left ()
      AllMembers -> Right (Left ())
      Members ns -> Right (Right ns)

exportItem = via lower (either ExportValue (either (uncurry ExportType) ExportModule))
               (choice name (choice (pair name members) name))
  where
    lower e = case e of
      ExportValue n -> Left n
      ExportType n ms -> Right (Left (n,ms))
      ExportModule n -> Right (Right n)

selection = via lower (either (const Everything) (either Only Hiding))
               (choice unit (choice (list exportItem) (list exportItem)))
  where
    lower s = case s of
      Everything -> Left ()
      Only es -> Right (Left es)
      Hiding es -> Right (Right es)

-- The compact local table stores numbers only. Reuse of the same ID
-- in two different groups does not identify their binders or schemes.
localId = Codec T.putLocal T.getLocal

binder = via (\(XName i n) -> (i,n)) (uncurry XName) (pair localId name)

-- The original 0 and 1 encodings, including singleton recursion, are
-- unchanged. Only this word admits 2. Older flag readers reject it.
spine :: Codec Spine
spine = Codec write read
  where
    write form out = case form of
      Single recursive -> AD.put flag recursive out
      Layers widths -> T.putWord 2 out >>= AD.put (list word) widths
    read input = do
      (tag,next) <- T.getWord input
      W.checkRead (tag <= 2) "manifest tag"
      if tag < 2
        then W.returnRead (Single (tag == 1),next)
        else do
          (widths,after) <- AD.get (list word) next
          W.returnRead (Layers widths,after)

group = via (\(Group form context ps bs) -> ((form,context),ps,bs))
            (\((form,context),ps,bs) -> Group form context ps bs)
            (triple (pair spine word) (list (pair localId word)) (list binder))

codec :: Codec Index
codec = via (\(Index imports layouts pool remote groups) -> ((imports,layouts,pool),remote,groups))
            (\((imports,layouts,pool),remote,groups) -> Index imports layouts pool remote groups)
            (triple (triple (list (pair name (list (pair name selection))))
                            (list (pair name flag)) (list (list word))) (list symbol) (list group))

item :: forall a. IntMap a -> Int -> Either String a
item table i = case I.lookup i table of
  Just x -> Right x
  Nothing -> Left "artifact object index"

shape :: XTerm -> Either String Spine
shape = walk []
  where
    walk acc term = case term of
      XLet _ _ rest -> walk (0 : acc) rest
      XLetRec [] _ -> Left "empty artifact recursion"
      XLetRec defs rest ->
        let n = length defs
         in seq n (walk (n : acc) rest)
      XConstructor "()" [] -> case acc of
        [] -> Left "empty artifact group"
        [n] -> Right (Single (n /= 0))
        _ -> Right (Layers (reverse acc))
      _ -> Left "final artifact group shape"

-- Target slots are local ordinals followed by external keys in first
-- occurrence order. The latter include unused environment parameters.
-- The finish-time declaration indices themselves never cross the wire.
capture :: Map String Int -> [(String,[(String,Selection)])] -> [DataDecl] ->
           (V.Index Declaration -> String) -> (V.Index Declaration -> Either String G.Root) ->
           [((String,Open.Fragment,[V.Index Declaration]),[V.Index Declaration])] -> Either String Source
capture sizes imports layouts nameOf locate observations = do
  let owners ((_,_,ids),_) = ids
      local = I.fromList (mapIndexed (\i j -> (V.toInt j,i)) (concatMap owners observations))
      available = M.fromList compareString (mapIndexed (\i d -> (D.datatypeName d,(i,d))) layouts)
      slot d = case M.lookup compareString (D.datatypeName d) available of
        Nothing -> Left "artifact unknown selected layout"
        Just (i,expected) -> do
          ensure (Equality.eqDataDecl d expected) "artifact selected layout"
          Right i
      intern cmp x (table,rows) = case M.lookup cmp x table of
        Just n -> (n,(table,rows))
        Nothing ->
          let n = M.size table
              next = M.insert cmp x n table
           in seq next (n,(next,x : rows))
      -- The target supplies the canonical name. Keep the numeric
      -- binder for each formal, without duplicating the full spelling
      -- of a dictionary across every group which receives it.
      parameter (remote,ps) ((XName n hint,_),i) = do
        ensure (eqString hint (nameOf i)) "artifact parameter identity"
        case I.lookup (V.toInt i) local of
          Just j -> Right (remote,(n,j) : ps)
          Nothing -> do
            r <- locate i
            case r of
              G.Bound (O.Link s) ->
                let (j,next) = intern O.compareSymbol s remote
                 in seq j (Right (next,(n,I.size local + j) : ps))
              _ -> Left "artifact external parameter"
      collect (pool,remote,groups) ((_,fragment,_),ids) = do
        ds <- traverseEither slot (Open.declarations (Open.context fragment))
        form <- shape (Open.body fragment)
        let (i,more) = intern (compareList compareInt) ds pool
        (rest,ps) <- foldEither parameter (remote,[]) (zip (Open.parameters fragment) ids)
        let row = Group form i (reverse ps) (map fst (Open.bindings fragment))
        seq row (Right (more,rest,row : groups))
      key d = (D.datatypeName d,case d of DataDecl _ _ _ -> False; DataDeclK _ _ _ -> True)
  ((_,pool),(_,remote),groups) <- foldEither collect ((M.empty,[]),(M.empty,[]),[]) observations
  let assign (Group _ _ ps _) ((_,fragment,_),_) =
        zip (map snd ps) (map snd (Open.parameters fragment))
      rows = reverse groups
      types = I.fromList (concat (zipWith assign rows observations))
      result = Index imports (map key layouts) (reverse pool) (reverse remote) rows
  Right (Source result layouts types sizes)

-- Debit each expanded vector before visiting the contexts. Each group
-- also pays for every parameter and declaration, including unused slots.
charge (Index _ keys vectors remote groups) initial = do
  let sizes = I.fromList (mapIndexed (\i ds -> (i,length ds)) vectors)
      count = length (concatMap (\(Group _ _ _ bs) -> bs) groups)
      limit = length keys
      distinct xs = S.size (S.fromList xs) == length xs
      vector () ds = do
        ensure (all (\i -> i < limit) ds) "artifact object index"
        ensure (distinct ds) "duplicate artifact layout index"
      first offset seen i = do
        ensure (S.member i seen || i == offset + S.size seen) "artifact index first use"
        let more = S.insert i seen
        seq more (Right more)
      parameter start seen (_,i) =
        if i >= count then first count seen i else do
          ensure (i < start) "artifact original predecessor"
          Right seen
      consume remaining widths = case widths of
        [] -> remaining == 0
        w : rest ->
          let n = if w == 0 then 1 else w
              after = remaining - n
           in if n <= 0 || n > remaining then False else seq after (consume after rest)
      debit (left,start,used,seen) (Group form i ps bs) = do
        n <- item sizes i
        let bindings = length bs
            extra = case form of Single _ -> 0; Layers ws -> length ws
            slots = n + length ps + bindings + extra
        next <- T.expand (slots,slots) left
        case form of
          Single recursive -> ensure (bindings > 0 && (recursive || bindings == 1)) "artifact original group"
          Layers ws -> ensure (extra >= 2 && extra <= bindings && consume bindings ws) "artifact original layers"
        selected <- first 0 used i
        ensure (distinct (map snd ps)) "duplicate artifact parameter target"
        taken <- foldEither (parameter start) seen ps
        let end = start + bindings
        seq end (Right (next,end,selected,taken))
  foldEither vector () vectors
  ensure (M.size (M.fromList (compareList compareInt) (map (\xs -> (xs,())) vectors)) == length vectors)
    "duplicate artifact layout vector"
  (left,_,used,seen) <- foldEither debit (initial,0,S.empty,S.empty) groups
  ensure (S.size used == length vectors && S.size seen == length remote) "unused artifact index entries"
  Right left

-- Measure each distinct input once. Debit the full structural work
-- (including expanded names) per parameter and once per declaration
-- in every distinct environment, before constructing any environment.
-- The scratch measurement does not consume the wire allowance again.
meter (Source (Index imports _ vectors _ groups) layouts types sizes) initial = do
  let demand = either (\e -> ioError (userError (textToChars e))) ioReturn
  -- Each site selects from one independently resolved namespace.
  -- One pass over its supplier per item and member bounds filtering.
  -- Each export of the importing module may look at this site once.
  let size n = M.findWithDefault compareString 0 n sizes
      width item = case item of
        ExportType _ (Members ns) -> 1 + length ns
        _ -> 1
      visit owner left (source,selection) =
        let items = case selection of
              Everything -> []
              Only rows -> rows
              Hiding rows -> rows
            scans = foldlStrict (\n e -> n + width e) 1 items
            exports = size owner
         in T.expand (exports,exports) left >>= T.expandBy scans (1 + size source)
      moduleSites left (owner,sites) = foldEither (visit owner) left sites
  budget <- demand (foldEither moduleSites initial imports)
  cap <- demand (T.start W.defaultLimits 268435456)
  let weigh shared measure table items = case items of
        [] -> ioReturn table
        (i,v) : rest -> do
          after <- measure v
          let (visits,weight) = T.expandedWork cap after
              next = I.insert i (if shared then visits else weight,weight) table
          seq visits (seq weight (seq next (weigh shared measure next rest)))
      chargeAll costs left indices =
        let debit remaining i = item costs i >>= \n -> T.expand n remaining
         in foldEither debit left indices
      scheme i = do
        t <- demand (item types i)
        T.measureTypes cap [t]
      slots (Group _ _ ps _) = map snd ps
      targets = S.toList (S.fromList (concatMap slots groups))
  entries <- weigh True (\d -> T.measurePayload cap (AD.put AD.declaration d)) I.empty (mapIndexed (,) layouts)
  left <- demand (foldEither (chargeAll entries) budget vectors)
  table <- weigh False scheme I.empty (map (\i -> (i,i)) targets)
  demand (foldEither (\b g -> chargeAll table b (slots g)) left groups)

-- Prepend layers from the end. Take recursive definitions in reverse
-- order so each layer and the whole spine retain declaration order.
rebuild :: Spine -> [(XName,XType,XTerm)] -> Either String XTerm
rebuild form defs =
  let end = XConstructor "()" []
      invalid = Left "artifact original layers"
      wrap widths rows body = case (widths,rows) of
        ([],[]) -> Right body
        (0 : more,(name,_,rhs) : rest) -> wrap more rest (XLet name rhs body)
        (n : more,_ : _) -> collect n [] rows more body
        _ -> invalid
      collect n acc rows more body =
        if n == 0
          then wrap more rows (XLetRec acc body)
          else case rows of
            [] -> invalid
            row : rest -> collect (n - 1) (row : acc) rest more body
   in case (form,defs) of
        (Single False,[(name,_,rhs)]) -> Right (XLet name rhs end)
        (Single True,_ : _) -> Right (XLetRec defs end)
        (Layers ws,_) -> wrap (reverse ws) (reverse defs) end
        _ -> invalid

-- Resolve slots against the independently admitted contracts. The saved
-- definition hints witness the original names. Lookup uses only slots.
-- Only earlier definitions can supply parameters. Recursive peers enter
-- through the group's own declaration spine, never as free parameters.
replay :: (O.Owner -> G.Root -> Bool) -> Index -> [DataDecl] -> [(Int,(G.Root,String,XType,XTerm))] ->
          [(String,XType)] -> Either String (Final.Projection,[Open.Fragment])
replay permitted (Index _ _ vectors remote groups) layouts local supplied = do
  let definitions = I.fromList local
      count = I.size definitions
      external = I.fromList (mapIndexed (\i (s,(n,t)) -> (count + i,(G.Bound (O.Link s),n,t))) (zip remote supplied))
      target i =
        if i < count then do
          (root,n,t,_) <- item definitions i
          Right (root,n,t)
        else item external i
      signature j = do
        (_,_,t) <- target (V.toInt j)
        Right t
      locate j = do
        (root,_,_) <- target (V.toInt j)
        Right root
      -- Select the one immutable check for each declaration. No second
      -- copy or deep comparison. Every vector validates its own kinds.
      dictionary = I.fromList (mapIndexed (\i d -> (i,Checked.declarationCheck d)) layouts)
      context ids = do
        ds <- traverseEither (item dictionary) ids
        Open.environmentFromChecks ds
      parameter owners (n,i) = do
        (root,name,t) <- target i
        case root of
          G.Program _ -> Left "artifact entry parameter"
          _ -> Right ()
        ensure (any (\who -> permitted who root) owners) "artifact original parameter scope"
        Right (XName n name,t)
      member (i,n) = do
        (_,name,t,rhs) <- item definitions i
        ensure (eqString name (X.nameHint n)) "artifact original binder"
        Right (n,t,rhs)
      check contexts (start,result,fragments) (Group form i ps bs) = do
        env <- item contexts i
        let slots = mapIndexed (\j n -> (start + j,n)) bs
            ids = map snd ps
        roots <- traverseEither (\(j,_) -> locate (V.fromInt j)) slots
        let owners = Set.toList (Set.fromList O.compareOwner (map G.rootOwner roots))
        parameters <- traverseEither (parameter owners) ps
        defs <- traverseEither member slots
        term <- rebuild form defs
        fragment <- Open.check env parameters term
        original <- Final.split signature
          (Final.Input (Open.dataEnvironment env) parameters term (Open.bindings fragment)
            (map (compose V.fromInt fst) slots) (map V.fromInt ids))
        let next = start + length bs
        seq next (Right (next,original : result,fragment : fragments))
  ensure (count == length local && length remote == length supplied) "artifact index coverage"
  envs <- traverseEither context vectors
  (total,results,fragments) <- foldEither (check (I.fromList (mapIndexed (,) envs))) (0,[],[]) groups
  ensure (total == count) "artifact index coverage"
  projection <- Final.project locate (reverse results)
  Right (projection,reverse fragments)
