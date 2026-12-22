{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
-- Test specification on the current join-free IO core, not a compiler entry.
-- Exactness means syntax + names (including hints) + next identity. The
-- authored IO comparison abstracts representations, and only those.
module AuthoredStages (stages) where

import Prelude
import Control.Monad (foldM)
import Control.Monad.ST (ST, runST)
import Data.Functor.Const (Const(..))
import Data.Functor.Identity (Identity(..))
import Data.List (foldl', partition)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.STRef
import qualified MLF.Host.Base as B
import Bootstrap.RuntimeIR (CoreExpr(..), CoreAlt(..), RuntimeRep(RepPtr))
import qualified Bootstrap.Primitive as Prim
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Syntax as Syntax

type E = CoreExpr
type V = T.XName
type Key = B.Int
type Supply s = STRef s Key
type Env a = Map.Map Key a
type Binding = (V,RuntimeRep,E)

key :: V -> Key
key (T.XName i _) = i

bound :: T.XPattern -> [V]
bound pat = case pat of
  T.XConstructorPattern _ xs -> [n | T.Just n <- xs]
  T.XDefaultPattern m -> [n | T.Just n <- [m]]

-- This is the complete supported domain. Never drop an unmodelled node.
edges :: Applicative f => (E -> f E) -> E -> f E
edges f e = case e of
  CLam n r x -> CLam n r <$> f x
  CApp a b -> CApp <$> f a <*> f b
  CLet n r a b -> CLet n r <$> f a <*> f b
  CLetRec ds x -> CLetRec <$> traverse def ds <*> f x
  CCase a T.Nothing r as -> CCase <$> f a <*> pure T.Nothing <*> pure r <*> traverse alt as
  CCase _ (T.Just _) _ _ -> error "authored IO: bound scrutinee"
  CJoin {} -> error "authored IO: join"
  CJoinRec {} -> error "authored IO: recursive join"
  CJump {} -> error "authored IO: jump"
  CInt _ -> pure e
  CDouble _ -> pure e
  CBool _ -> pure e
  CVar _ -> pure e
  CString _ -> pure e
  CPrim _ -> pure e
  CCon _ -> pure e
  CHole _ -> pure e
 where
  def (n,r,x) = (n, r,) <$> f x
  alt (CoreAlt p x) = CoreAlt p <$> f x

parts :: E -> [E]
parts = getConst . edges (\x -> Const [x])

inside :: (E -> E) -> E -> E
inside f = runIdentity . edges (Identity . f)

nodes :: E -> [E]
nodes x = build x [] where build t rest = t : foldr build rest (parts t)

bottomUp :: Monad f => (E -> f E) -> E -> f E
bottomUp f t = edges (bottomUp f) t >>= f

-- A strict two-operand sequence has an application spine for rule matching.
-- Keep that convention internal; both outputs and convergence use Core syntax.
spines, core :: E -> E
spines (CCase x T.Nothing _ [CoreAlt (T.XDefaultPattern T.Nothing) body]) =
  CApp (CApp (CPrim T.PSeq) (spines x)) (spines body)
spines x = inside spines x
core (CApp (CApp (CPrim T.PSeq) a) b) =
  CCase (core a) T.Nothing RepPtr [CoreAlt (T.XDefaultPattern T.Nothing) (core b)]
core x = inside core x

spine :: E -> (E,[E])
spine e = go e [] where
  go (CApp f a) as = go f (a:as)
  go f as = (f,as)

abstractions :: E -> ([(V,RuntimeRep)],E)
abstractions (CLam n r e) = let (ns,b) = abstractions e in ((n,r):ns,b)
abstractions x = ([],x)

defs :: E -> [Binding]
defs (CLet n r a _) = [(n,r,a)]
defs (CLetRec ds _) = ds
defs _ = []

-- The input may have shared hints. Only the signed binder identity scopes
-- a variable. The fresh allocator is checked and local to one evaluation.
advance :: Key -> Key -> Key
advance i n | n >= 0 && i <= maxBound - n = i+n
            | otherwise = error "authored IO: identity supply exhausted"

allocate :: Supply s -> ST s V
allocate counter = do
  i <- readSTRef counter
  let next = advance i 1
  seq next (writeSTRef counter next)
  pure (T.XName i "native")

highest :: E -> Key
highest e = maximum (here ++ map highest (parts e)) where
  here = case e of
    CVar n -> [key n]
    CLam n _ _ -> [key n]
    CLet n _ _ _ -> [key n]
    CLetRec ds _ -> [key n | (n,_,_) <- ds]
    CCase _ _ _ arms -> [key n | CoreAlt p _ <- arms, n <- bound p]
    CApp _ _ -> []
    _ -> [0]

-- Let binders reserve a slot before their RHS, recursive groups reserve
-- all slots first, and a case consumes the scrutinee before its patterns.
rename :: Supply s -> Env V -> E -> ST s E
rename g env e = case e of
  CVar n -> pure (CVar (find env n))
  CLam n r body -> do
    n' <- allocate g
    CLam n' r <$> rename g (Map.insert (key n) n' env) body
  CLet n r rhs body -> do
    n' <- allocate g
    CLet n' r <$> rename g env rhs <*> rename g (Map.insert (key n) n' env) body
  CLetRec ds body -> do
    scope <- extend [n | (n,_,_) <- ds]
    let copyDef (n,r,x) = (find scope n, r,) <$> rename g scope x
    CLetRec <$> traverse copyDef ds <*> rename g scope body
  CCase a T.Nothing r as ->
    CCase <$> rename g env a <*> pure T.Nothing <*> pure r <*> traverse copyAlt as
  _ -> edges (rename g env) e
 where
  find m n = Map.findWithDefault n (key n) m
  extend vs = do
    vs' <- traverse (const (allocate g)) vs
    pure (Map.union (Map.fromList (zip (map key vs) vs')) env)
  copyAlt (CoreAlt p body) = do
    scope <- extend (bound p)
    let slot T.Nothing = T.Nothing
        slot (T.Just n) = T.Just (find scope n)
        p' = case p of
          T.XConstructorPattern c ns -> T.XConstructorPattern c (map slot ns)
          T.XDefaultPattern m -> T.XDefaultPattern (slot m)
    CoreAlt p' <$> rename g scope body

-- Explicit lexical descent. No production traversal or use-count index.
unshadowed :: Applicative f => Key -> (E -> f E) -> E -> f E
unshadowed k f e = case e of
  CLam n _ _ | same n -> pure e
  CLet n r a b | same n -> CLet n r <$> f a <*> pure b
  CLetRec ds _ | any (\(n,_,_) -> same n) ds -> pure e
  CCase x T.Nothing r arms -> CCase <$> f x <*> pure T.Nothing <*> pure r <*> traverse branch arms
  _ -> edges f e
 where
  same n = key n == k
  branch a@(CoreAlt p b)
    | any same (bound p) = pure a
    | otherwise = CoreAlt p <$> f b

occurs :: Key -> E -> Bool
occurs k = not . null . sites k

sites :: Key -> E -> [[E]]
sites k e = case spine e of
  (CVar n,as) | key n == k -> as : concatMap (sites k) as
  _ -> getConst (unshadowed k (Const . sites k) e)

replace :: Supply s -> V -> E -> E -> ST s E
replace g n value = visit where
  visit (CVar a) | key a == key n = rename g Map.empty value
  visit x = unshadowed (key n) visit x

-- Batched free-variable questions use one bottom-up set union. A dead
-- Prelude definition must not induce another whole-expression traversal.
free :: E -> Set.Set Key
free t = case t of
  CVar n -> Set.singleton (key n)
  CLam n _ b -> Set.delete (key n) (free b)
  CLet n _ a b -> Set.union (free a) (Set.delete (key n) (free b))
  CLetRec ds b -> Set.difference
    (Set.unions (free b : [free x | (_,_,x) <- ds]))
    (Set.fromList [key n | (n,_,_) <- ds])
  CCase x T.Nothing _ as -> Set.unions (free x : map arm as)
  _ -> Set.unions (map free (parts t))
 where
  arm (CoreAlt p b) = foldr (Set.delete . key) (free b) (bound p)

-- Arms and substitutions are syntax. No branch is evaluated here.
type ArmFacts = Map.Map String (Set.Set Int)
type Product = (B.String,[E])

atomic :: E -> Bool
atomic t = case t of
  CVar _ -> True
  CPrim _ -> True
  CCon _ -> True
  CInt _ -> True
  CDouble _ -> True
  CBool _ -> True
  _ -> False

within :: Int -> E -> Bool
within budget = null . drop budget . nodes

simple :: E -> Bool
simple f@(CLam {}) = within 24 f
simple e = case spine e of
  (CCon _,as) -> all atomic as
  _ -> atomic e

arityFacts :: E -> ArmFacts
arityFacts e = Map.fromListWith Set.union
  [ (B.unpack c, Set.singleton (length vs))
  | CCase _ _ _ arms <- nodes e
  , CoreAlt (T.XConstructorPattern c vs) _ <- arms ]

productAt :: ArmFacts -> E -> Maybe Product
productAt facts t = case spine t of
  (CCon c,args) | Map.lookup (B.unpack c) facts == Just (Set.singleton (length args)) ->
    Just (c,args)
  _ -> Nothing

put :: T.Maybe V -> E -> E -> E
put T.Nothing _ body = body
put (T.Just n) a body = CLet n RepPtr a body

select :: Product -> [CoreAlt] -> Maybe E
select _ [] = Nothing
select (c,fs) (CoreAlt p b:xs) = case p of
  T.XDefaultPattern m -> Just (put m (foldl' CApp (CCon c) fs) b)
  T.XConstructorPattern d slots
    | B.unpack c == B.unpack d && length fs == length slots ->
        Just (foldr (uncurry put) b (zip slots fs))
    | otherwise -> select (c,fs) xs

-- A single use may move into a bind action, its one-shot continuation or
-- a selected arm. Ordinary lambdas, loops and unknown calls are barriers.
data Route = Action Bool | Choice Bool

canMove :: Key -> Route -> E -> Bool
canMove k route e
  | not (occurs k e) = True
  | otherwise = case e of
      CVar n -> key n == k && case route of Action x -> x; Choice x -> x
      CLet n _ a b -> operand a && (k == key n || canMove k route b)
      CCase x T.Nothing _ as -> operand x && all arm as
      CApp {} -> case spine e of
        (CPrim T.PIfThenElse,[c,t,f]) -> operand c && chosen t && chosen f
        (CPrim T.PIOBind,[act,CLam n _ kBody]) ->
          action && active act && (k == key n || active kBody)
        (CPrim T.PIOBind,_) -> False
        (CPrim p,args) -> action && fromIntegral (length args) == Prim.primitiveArity p
                          && all operand args
        _ -> False
      _ -> False
 where
  action = case route of Action _ -> True; Choice _ -> False
  operand x = if action then canMove k (Action False) x else not (occurs k x)
  chosen x = canMove k (if action then route else Choice True) x
  active x = canMove k (Action True) x
  arm (CoreAlt p x) = any ((==k) . key) (bound p) || chosen x

-- Quantify over the actual unshadowed sites, not an approximation learned
-- from the optimizer's pending-body or common-call representation.
common :: V -> Int -> E -> [[E]] -> Maybe [V]
common n arity body calls = do
  vectors <- traverse vector calls
  case vectors of
    v:vs | all ((== map key v) . map key) vs -> Just v
    _ -> Nothing
 where
  available = Set.delete (key n) (free body)
  vector xs | length xs == arity = traverse outer xs
            | otherwise = Nothing
  outer (CVar a) | Set.member (key a) available = Just a
  outer _ = Nothing

forgetArgs :: V -> E -> E
forgetArgs n e = case spine e of
  (v@(CVar f),_) | key f == key n -> v
  _ -> runIdentity (unshadowed (key n) (Identity . forgetArgs n) e)

-- Define residuals in one post-order sweep. In particular the freshly
-- substituted expression is not swept again during the same pass.
sweep :: Supply s -> E -> ST s E
sweep g = bottomUp residual where
  residual (CApp (CLam n r b) a) = pure (CLet n r a b)
  residual (CApp (CLet n r v f) a) = pure (CLet n r v (CApp f a))
  residual (CApp (CLetRec ds f) a) = pure (CLetRec ds (CApp f a))
  residual whole@(CLet n r value body) =
    let k = key n
        calls = sites k body
        binders = fst (abstractions value)
        single = null (drop 1 calls)
        instantiate (CLam p _ t) a = replace g p (CVar a) t
        instantiate _ _ = error "authored IO: inconsistent arity"
    in case calls of
      [] -> pure body
      _ | not (null binders), Just args <- common n (length binders) body calls -> do
            instanceBody <- foldM instantiate value args
            pure (CLet n r instanceBody (forgetArgs n body))
        | simple value || (single && (canMove k (Action False) body ||
                            canMove k (Choice False) body || not (null binders))) ->
            replace g n value body
        | CLet m s a b <- value -> pure (CLet m s a (CLet n r b body))
        | CLetRec [(m,_,x)] (CVar a) <- value, key m == key a -> do
            rhs <- rename g (Map.singleton (key m) n) x
            pure (CLetRec [(n,r,rhs)] body)
        | otherwise -> pure whole
  residual (CLetRec ds x) =
    let group = Set.fromList [key n | (n,_,_) <- ds]
        independent (_,_,v) = simple v && Set.disjoint (free v) group
        (nonrec,keep) = partition independent ds
        residualBody = if null keep then x else CLetRec keep x
        live = free residualBody
        plug b (n,_,v) = replace g n v b
    in foldM plug residualBody [d | d@(n,_,_) <- nonrec, Set.member (key n) live]
  residual (CCase x T.Nothing _ [CoreAlt (T.XDefaultPattern m) b]) = pure (put m x b)
  residual e@(CCase x T.Nothing _ as)
    | (CCon c,args) <- spine x, Just answer <- select (c,args) as = pure answer
    | otherwise = pure e
  residual e = pure e

-- Canonical constructor knowledge comes only from unambiguous arities
-- observed in patterns. Allocate lazy fields once, including recursive knots.
liftFields :: Supply s -> ArmFacts -> E -> ST s E
liftFields g facts = bottomUp liftAt where
  field x | atomic x = pure ([],x)
          | otherwise = do
              v <- allocate g
              pure ([(v,RepPtr,x)],CVar v)
  binding d@(n,r,value) = case productAt facts value of
    Nothing -> pure (d,[])
    Just (c,xs) -> do
      fs <- traverse field xs
      pure ((n,r,foldl' CApp (CCon c) (map snd fs)),concatMap fst fs)
  bind (n,r,a) = CLet n r a
  liftAt (CLet n r v b) = do
    (d,outer) <- binding (n,r,v)
    pure (foldr bind (bind d b) outer)
  liftAt (CLetRec ds b) = do
    fields <- traverse binding ds
    pure (CLetRec (map fst fields ++ concatMap snd fields) b)
  liftAt t = pure t

-- Use facts about the input of each round, never about a rewritten child
-- from that round. A non-progressing round still consumes its fresh names.
rounds :: Supply s -> ArmFacts -> Int -> E -> ST s E
rounds _ _ 0 t = pure t
rounds g facts fuel t = do
  let known = Map.fromList
        [(key n,p) | e <- nodes t, (n,_,v) <- defs e,
                     Just p@(_,fields) <- [productAt facts v], all simple fields]
      project e@(CCase (CVar v) T.Nothing _ arms)
        | Just fields <- Map.lookup (key v) known, Just b <- select fields arms =
            rename g Map.empty b
        | otherwise = pure e
      project e = pure e
  projected <- if Map.null known then pure t else bottomUp project t
  next <- sweep g projected
  if Syntax.equalCoreIgnoringRep (core t) (core next)
    then pure t
    else rounds g facts (fuel-1) next

-- Reduce aliases and the one self-application encoding with a private
-- recursive worker. Syntactically similar but distinct identifiers do not fit.
clean :: Supply s -> E -> ST s E
clean g t = bottomUp aliases t >>= knots where
  aliases (CApp (CLam n _ (CVar x)) arg) | key n == key x = pure arg
  aliases (CLet n _ (CVar x) b) = rename g (Map.singleton (key n) x) b
  aliases e = pure e
  knots (CLam f r (CLet loop _
           (CLam cell _ (CCase (CVar inspected) T.Nothing _
             [CoreAlt (T.XConstructorPattern con [T.Just resume])
               (CApp (CVar use) (CApp (CVar call) (CVar arg)))]))
           (CApp (CVar outer) (CApp (CCon made) (CVar inner)))))
    | key f == key use, key cell == key inspected, key cell == key arg
    , key resume == key call, key loop == key outer, key loop == key inner
    , B.unpack con == B.unpack made = do
      n <- allocate g
      pure (CLam f r (CLetRec [(n,RepPtr,CApp (CVar f) (CVar n))] (CVar n)))
  knots x = edges knots x

-- A callback is licensed by syntax and saturation, not by a function name.
static :: Env E -> E -> Bool
static _ t@(CLam {}) = within 64 t
static env t = case spine t of
  (CVar n,args) | Just rhs <- Map.lookup (key n) env ->
    all atomic args && length args < length (fst (abstractions rhs))
  (CPrim _,args) -> null args
  (CCon _,args) -> all atomic args
  _ -> False

-- Rewrite the cloned worker directly. A recursive call carrying the original
-- callback drops that argument; each other callback use is freshened separately.
clone :: Supply s -> V -> E -> E -> [E] -> ST s E
clone g called rhs callback args = do
  worker <- allocate g
  distinct <- rename g Map.empty rhs
  case abstractions distinct of
    ((formal,_):rest,body) -> do
      let install e = case spine e of
            (CVar self,CVar actual:xs)
              | key self == key called, key actual == key formal, length xs == length rest ->
                foldl' CApp (CVar worker) <$> traverse install xs
            (CVar n,[]) | key n == key formal -> rename g Map.empty callback
            _ -> edges install e
      result <- install body
      let local = (worker,RepPtr,foldr (uncurry CLam) result rest)
      pure (CLetRec [local] (foldl' CApp (CVar worker) args))
    _ -> error "authored IO: unsaturated clone"

callbacks :: Supply s -> E -> ST s E
callbacks g t = do
  start <- readSTRef g
  let definitions = Map.fromList [(key n,v) | e <- nodes t, (n,_,v) <- defs e]
      visit e = do
        now <- readSTRef g
        case spine e of
          (CVar f,cb:args)
            | now < advance start 16384
            , Just rhs <- Map.lookup (key f) definitions
            , ((first,_):_:rest,body) <- abstractions rhs
            , length args == 1 + length rest
            , within 128 rhs, static definitions cb
            , occurs (key f) body, any (not . null) (sites (key first) body) ->
              clone g f rhs cb args
          _ -> pure e
  bottomUp visit t

normalize :: Supply s -> E -> ST s E
normalize g t = do
  distinct <- rename g Map.empty t >>= clean g
  let arities = arityFacts distinct
  lifted <- liftFields g arities distinct
  residual <- rounds g arities 16 lifted
  specialized <- callbacks g residual
  rounds g arities 16 specialized

-- The two work runs have different starting points. Final canonical numbering
-- always starts at zero; it may not reuse the result at the probe seed.
stages :: E -> Key -> ((E,Key),(E,Key),E)
stages input seed = (first,work,numbered) where
  t = spines input
  first = runST $ do
    g <- newSTRef seed
    value <- sweep g t
    next <- readSTRef g
    pure (core value,next)
  work = runST $ do
    g <- newSTRef seed
    value <- normalize g t
    next <- readSTRef g
    pure (core value,next)
  numbered = runST $ do
    generating <- newSTRef (advance (highest t) 1)
    e <- normalize generating t
    fromZero <- newSTRef 0
    core <$> rename fromZero Map.empty e
