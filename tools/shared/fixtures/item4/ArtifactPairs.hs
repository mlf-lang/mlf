-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Main where

import qualified Bootstrap.ArtifactAdmission as A
import qualified Bootstrap.ArtifactDeclarations as D
import qualified Bootstrap.ArtifactFinal as Final
import qualified Bootstrap.ArtifactGraph as Graph
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateSession as Session
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.ArtifactTypes as T
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactManifest as M
import qualified Bootstrap.ArtifactPair as Pair
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.Module as F
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Std as S
import qualified Bootstrap.X.Checked as X
import Bootstrap.Types
import MLF.Primitive

right :: forall a. Either String a -> IO a
right result = case result of
  Left e -> panic e
  Right value -> ioReturn value

expect :: String -> Bool -> IO ()
expect label ok = if ok then putStrLn label else panic label

reject :: forall a. String -> Either String a -> IO ()
reject label result = case result of
  Left e -> putStrLn (label ++ " " ++ e)
  Right _ -> panic label

a = O.Owner "P" "A"
b = O.Owner "P" "B"
c = O.Owner "P" "C"
q = O.Owner "Q" "A"

key name role = O.Key "P" (F.Entity "A" name role)
f = key "f" F.Value
g = O.Key "P" (F.Entity "B" "g" F.Value)
k = key "D" F.Datatype
ctor = key "Mk" (F.Constructor "D")
field = key "x" (F.FieldSelector "D")
method = key "m" (F.Method "C")
layout = O.Layout k
wrapper = O.Wrapper ctor
dictionary = O.Dictionary a "C Int"
sup = O.Superclass (key "C" F.Class) 0
defaultSlot = O.DefaultMethod method
given = O.Alias "f" f
renamed = O.Alias "alias" f
other = O.Alias "g" g
saved = [O.Grant dictionary,O.Grant layout]

ty :: Int -> XType
ty i = let t = XTyVar i in XForall t XBot (XArrow (XVar t) (XVar t))
typed n = O.Scheme (ty n) True
shared name n = O.Shared (O.Exposed name) (typed n)
helper = O.Private 0 "helper" (ty 16) False
base = O.Block a [helper,shared f 70]

exact :: Int -> Bool -> O.Contract -> Bool
exact n flag contract = case contract of
  O.Scheme (XForall (XTyVar i) XBot (XArrow (XVar (XTyVar j)) (XVar (XTyVar r)))) p ->
    n == i && n == j && n == r && flag == p
  _ -> False

-- Both modules have private slot zero. C sees f through B, including the
-- original protection and binder IDs. Q.A has the same module name as P.A.
routes :: IO ()
routes = do
  let scopes = [O.Scope c [(b,renamed)] [given], O.Scope b [(a,given),(c,given)] [other,renamed],
                O.Scope a [(b,other)] [given], O.Scope q [] []]
      blocks = [O.Block b [shared g 16,helper],O.Block c [],O.Block q [helper]]
      check block = do
        table <- right (O.assemble scopes (block : blocks))
        rows <- right (O.project table b)
        expect "alias" (case rows of
          [(O.Alias h _,x),(O.Alias t (O.Key p (F.Entity m z F.Value)),y)] ->
            h == "g" && exact 16 True x && t == "alias" && p == "P" && m == "A" && z == "f" && exact 70 True y
          _ -> False)
        ioReturn table
  table <- check base
  _ <- check (O.Block a [shared f 70,O.Private 0 "renamed" XBot True])
  fromB <- right (O.resolve table a (O.Link (O.Exposed g)))
  fromC <- right (O.resolve table c (O.Link (O.Exposed f)))
  pa <- right (O.resolve table a (O.Local a 0))
  pb <- right (O.resolve table b (O.Local b 0))
  expect "cycle" (exact 16 True fromB && exact 70 True fromC && exact 16 False pa && exact 16 False pb)
  reject "cross" (O.resolve table b (O.Local a 0))
  reject "package" (O.resolve table q (O.Local a 0))
  reject "transitive" (O.resolve table c (O.Link (O.Exposed g)))
  reject "fake-helper" (O.resolve table a (O.Link (O.Exposed (key "helper" F.Value))))
  reject "missing" (O.resolve table a (O.Local a 1))
  reject "negative" (O.resolve table a (O.Local a (0 - 1)))
  reject "unknown" (O.project table (O.Owner "P" "X"))

-- Explicit empty export lists retain layout and instance obligations.
support :: IO ()
support = do
  let service s = O.Shared (O.Restricted s)
      blocks = [O.Block a [helper,service layout O.Nominal,service dictionary (typed 1)],O.Block b [O.Entry XBot False]]
  table <- right (O.assemble [O.Scope a [] saved,O.Scope b [(a,O.Grant layout)] []] blocks)
  rows <- right (O.project table a)
  empty <- right (O.project table b)
  expect "empty" (S.null empty && (case O.entry table "P" of
    Just (owner,O.Scheme XBot False) -> O.compareOwner owner b == 0
    _ -> False))
  expect "ordered-support" (case rows of
    [(O.Grant (O.Dictionary owner name),x),(O.Grant (O.Layout _),O.Nominal)] ->
      O.compareOwner a owner == 0 && name == "C Int" && exact 1 True x
    _ -> False)
  _ <- right (O.resolve table b (O.Link (O.Restricted layout)))
  reject "no-instance" (O.resolve table b (O.Link (O.Restricted dictionary)))
  reject "no-type" (O.resolve table b (O.Link (O.Exposed k)))
  let ports = [O.Alias "x" field,O.Grant wrapper,O.Grant sup,O.Grant defaultSlot]
      members = [shared field 1,service wrapper (typed 2),service sup (typed 3),service defaultSlot (typed 4)]
  second <- right (O.assemble [O.Scope a [] ports,O.Scope c (S.map (\p -> (a,p)) ports) []]
                    [O.Block c [],O.Block a members])
  w <- right (O.resolve second c (O.Link (O.Restricted wrapper)))
  s <- right (O.resolve second c (O.Link (O.Restricted sup)))
  d <- right (O.resolve second c (O.Link (O.Restricted defaultSlot)))
  expect "separate" (exact 2 True w && exact 3 True s && exact 4 True d)
  reject "constructor" (O.resolve second c (O.Link (O.Exposed ctor)))
  reject "method" (O.resolve second c (O.Link (O.Exposed method)))
  reject "layout" (O.resolve second c (O.Link (O.Restricted layout)))
  reject "superclass" (O.resolve second c (O.Link (O.Restricted (O.Superclass (key "C" F.Class) 1))))

malformed :: IO ()
malformed = do
  let one ports members = O.assemble [O.Scope a [] ports] [O.Block a members]
      own = O.Scope a [] [given]
      bind = shared f 70
      bad label role = reject label (one [O.Grant role] [])
      imported label port = reject label (O.assemble [own,O.Scope b [(a,port)] []] [base,O.Block b []])
  reject "invalid" (O.assemble [] [O.Block (O.Owner "" "A") []])
  reject "duplicate" (O.assemble [own] [base,base])
  reject "absent" (O.assemble [own] [])
  reject "extra" (O.assemble [] [base])
  reject "scopes" (O.assemble [own,own] [base])
  reject "empty-name" (one [] [O.Private 0 "" XBot False])
  reject "hole" (one [] [O.Private 1 "h" XBot False])
  reject "repeat-slot" (one [] [helper,helper])
  reject "repeat-name" (one [] [helper,O.Private 1 "helper" XBot False])
  reject "shadow" (one [renamed] [O.Private 0 "f" XBot True,bind])
  reject "two-entries" (O.assemble [O.Scope a [] [],O.Scope b [] []]
    [O.Block a [O.Entry XBot True],O.Block b [O.Entry XBot True]])
  reject "owner" (one [other] [shared g 70])
  reject "invisible" (one [] [bind])
  reject "duplicate-symbol" (one [given] [bind,bind])
  reject "namespace" (one [given,O.Alias "f" field] [])
  reject "repeat-grant" (one [O.Grant layout,O.Grant layout] [])
  reject "empty-alias" (one [O.Alias "" f] [])
  reject "parent" (one [O.Alias "m" (key "m" (F.Method ""))] [])
  reject "nominal-value" (one [given] [O.Shared (O.Exposed f) O.Nominal])
  reject "type-value" (one [O.Alias "D" k] [shared k 3])
  reject "promote" (one [given] [O.Private 0 "f" XBot True])
  bad "wrong-layout" (O.Layout ctor)
  bad "wrong-wrapper" (O.Wrapper field)
  bad "wrong-default" (O.DefaultMethod f)
  bad "wrong-super" (O.Superclass k 0)
  bad "negative-super" (O.Superclass (key "C" F.Class) (0 - 1))
  bad "empty-key" (O.Dictionary a "")
  imported "wrong-alias" renamed
  imported "other-package" (O.Alias "f" (O.Key "Q" (F.Entity "A" "f" F.Value)))
  imported "other-role" (O.Alias "f" (key "f" (F.Method "C")))
  reject "wrong-parent" (O.assemble
    [O.Scope a [] [O.Alias "x" field],O.Scope b [(a,O.Alias "x" (key "x" (F.FieldSelector "Y")))] []]
    [O.Block a [shared field 2],O.Block b []])
  reject "provider" (O.assemble [O.Scope a [(q,given)] []] [O.Block a []])
  reject "cycle" (O.assemble [own,O.Scope b [(c,given)] [given],O.Scope c [(b,given)] [given]]
                    [base,O.Block b [],O.Block c []])

wide :: IO ()
wide = do
  let label i = O.Owner "P" (showInt i)
      step i = O.Scope (label i) [(if i == 1 then a else label (i - 1),given)] [given]
      order = S.reverse (S.range 1 4096)
      members = S.map (\i -> O.Private i (showInt i) XBot False) (S.range 0 8191)
  table <- right (O.assemble (O.Scope a [] [given] : S.map step order)
                   (O.Block a (shared f 70 : members) : S.map (\i -> O.Block (label i) []) order))
  last <- right (O.resolve table (label 4096) (O.Link (O.Exposed f)))
  _ <- right (O.resolve table a (O.Local a 8191))
  expect "deep" (exact 70 True last)

value name = O.Link (O.Exposed name)
local i = O.Local a i
constant root = G.Body root [] (XIntTerm 1) []
use root target =
  let n = XName 7 "dep"
   in G.Body root [(n,target)] (XVarTerm n) [n]

groups :: IO ()
groups = do
  let fa = G.Bound (value f)
      gb = G.Bound (value g)
      ha = G.Bound (local 0)
      hb = G.Bound (O.Local b 0)
      defs = [ha,fa,gb,hb]
      scopes = [O.Scope a [(b,other)] [given],O.Scope b [(a,given)] [other]]
      blocks = [O.Block b [shared g 70,helper],base]
      leaf = constant fa
      mid = use gb (value f)
      end = use ha (value g)
      isolated = use hb (O.Local b 0)
      h = use fa (local 0)
      chain = [isolated,mid,end,leaf]
      cycle = [end,isolated,h,mid]
      singles = S.map G.Single
      rec = G.Recursive
  table <- right (O.assemble scopes blocks)
  let schedule = G.verify table "P" defs
      read = G.plan table "P" defs
  right (schedule chain [G.Single 1,G.Single 2,G.Single 0,rec [3]])
  right (schedule cycle [rec [0,1,2],rec [3]])
  putStrLn "interleaving"
  reject "split" (schedule cycle [G.Single 1,G.Single 2,G.Single 0,rec [3]])
  reject "merge" (schedule cycle [rec [0,1,2,3]])
  reject "backwards" (schedule chain [G.Single 0,G.Single 2,G.Single 1,rec [3]])
  reject "reorder" (schedule cycle [rec [1,0,2],rec [3]])
  reject "loop" (schedule cycle [rec [0,1,2],G.Single 3])
  reject "tie" (schedule cycle [rec [3],rec [0,1,2]])
  reject "incomplete" (schedule cycle [rec [0,1,2]])
  reject "extra-group" (schedule cycle [rec [0,1,2],rec [3],G.Single 4])
  reject "missing-private" (G.plan table "P" [fa,gb,ha] [])
  reject "duplicate-root" (G.plan table "P" [fa,fa] [])
  reject "not-local" (G.plan table "P" [G.Bound (O.Local q 0)] [])
  reject "missing-entry" (G.plan table "P" [G.Program a] [])
  reject "missing-body" (read [end,h,mid])
  reject "duplicate-body" (read (leaf : chain))
  reject "unexpected-body" (read (constant (G.Program b) : chain))
  reject "private-use" (read [end,h,use gb (local 0),isolated])
  let x = XName 0 "head"
      y = XName 1 "arg"
      z = XName 0 "other"
      term = XInstantiationSpine x [("u",True,XVarTerm y),("v",False,XVarTerm z)]
      params = [(x,local 0),(y,value g)]
      probe args names = [G.Body fa args term names,constant ha,constant gb,constant hb]
      bound = XLetRec [(x,XBot,XVarTerm z)] (XAbs y XBot term)
      u = XName 2 "u"
      v = XName 3 "v"
      defsXY = [(u,XBot,XApp (XVarTerm v) (XVarTerm x)),(v,XBot,XApp (XVarTerm u) (XVarTerm y))]
      rhs names = [G.Body fa params (XLetRec defsXY (XVarTerm z)) names,constant ha,constant gb,constant hb]
  right (schedule (probe params [x,y,z]) (singles [0,2,1,3]))
  right (schedule [G.Body fa [] bound [],constant ha,constant gb,constant hb] (singles [0,1,2,3]))
  right (schedule (rhs [x,y,z]) (singles [0,2,1,3]))
  putStrLn "scope-and-first-use"
  reject "spine-order" (read (probe params [x,z,y]))
  reject "rhs-order" (read (rhs [y,x,z]))
  reject "multiplicity" (read (probe params [x,y]))
  reject "hint" (read (probe params [x,y,x]))
  reject "order" (read (probe (S.reverse params) [x,y,z]))
  reject "omitted" (read (probe [(x,local 0)] [x,y,z]))
  reject "repeated" (read (probe (S.append params params) [x,y,z]))
  reject "first-hint" (read (probe [(z,local 0),(y,value g)] [x,y,z]))

services :: IO ()
services = do
  let foreignKey = O.Key "Q" (F.Entity "A" "f" F.Value)
      imported = O.Alias "f" foreignKey
      service s = O.Shared (O.Restricted s)
      ref s = O.Link (O.Restricted s)
      symbols = [method,field,f]
      supportRows = [dictionary,wrapper,sup,defaultSlot]
      direct = [ctor,key "True" (F.Boolean True),key "put" (F.Primitive PPutStr)]
      expose n@(O.Key _ entity) = O.Alias (F.spelling entity) n
      names = S.append symbols direct
      ports = S.append (S.map expose names) (S.map O.Grant (layout : supportRows))
      members = S.append (S.map (\n -> shared n 5) names) (S.map (\s -> service s (typed 5)) supportRows)
      scopes = [O.Scope q [] [imported],O.Scope a [(q,imported)] ports]
      blocks = [O.Block a (O.Entry XBot False : service layout O.Nominal : members),O.Block q [shared foreignKey 5]]
      targets = S.append (S.map value symbols) (S.map ref supportRows)
      defs = G.Program a : S.map G.Bound targets
      rows = S.zipWith use defs (S.append targets [value foreignKey])
  table <- right (O.assemble scopes blocks)
  right (G.verify table "P" defs (S.reverse rows) (S.map G.Single (S.reverse (S.range 0 7))))
  putStrLn "support-and-external"
  reject "entry-owner" (G.plan table "P" [G.Program b] [])
  reject "layout-body" (G.plan table "P" [G.Bound (ref layout)] [])
  reject "ctor-body" (G.plan table "P" [G.Bound (value ctor)] [])
  reject "supply-ctor" (G.plan table "P" defs (S.zipWith use defs (value ctor : targets)))
  reject "supply-layout" (G.plan table "P" defs (S.zipWith use defs (ref layout : targets)))
  reject "private-dep" (G.plan table "P" defs (S.zipWith use defs (O.Local q 0 : targets)))

privateTable n =
  let members = S.map (\i -> O.Private i (showInt i) XBot False) (S.range 0 (n - 1))
   in right (O.assemble [O.Scope a [] []] [O.Block a members])

-- One long chain and one genuinely recursive component of the same size.
large :: IO ()
large = do
  let end = 8191
      ids = S.range 0 end
      root i = G.Bound (local i)
      path = S.map (\i -> use (root i) (local (i + 1))) (S.range 0 (end - 1))
  table <- privateTable (end + 1)
  let check last = G.verify table "P" (S.map root ids) (last : path)
  right (check (constant (root end)) (S.map G.Single (S.reverse ids)))
  right (check (use (root end) (local 0)) [G.Recursive ids])
  putStrLn "large-groups"

-- A decoded XT can reach depth 16,384 before the first occurrence.
nested :: IO ()
nested = do
  table <- privateTable 1
  let root = G.Bound (local 0)
      name i = XName i "v"
      term = S.foldlStrict (\t i -> XAbs (name i) XBot t) (XVarTerm (name 0)) (S.range 0 16382)
  right (G.verify table "P" [root] [G.Body root [] term []] [G.Single 0])
  putStrLn "deep-binding"

-- The last row references every still-open vertex, including itself.
backlinks :: Int -> IO ()
backlinks end = do
  table <- privateTable (end + 1)
  let ids = S.range 0 end
      root i = G.Bound (local i)
      name i = XName i "v"
      path = S.map (\i -> use (root i) (local (i + 1))) (S.range 0 (end - 1))
      params = S.map (\i -> (name i,local i)) ids
      rows = S.map (\i -> ("arg",False,XVarTerm (name i))) (S.range 1 end)
      term = XInstantiationSpine (name 0) rows
      body = G.Body (root end) params term (S.map name ids)
  right (G.verify table "P" (S.map root ids) (body : path) [G.Recursive ids])
  putStrLn ("backlinks-" ++ showInt (end + 1))

-- Every directed graph on three definitions, including all self edges.
-- Print the actual groups for the independent reachability oracle.
exhaustive :: IO ()
exhaustive = do
  table <- privateTable 3
  let ids = [0,1,2]
      root i = G.Bound (local i)
      describe group = case group of
        G.Single i -> " s" ++ showInt i
        G.Recursive members -> " r" ++ concatStringList (S.map showInt members)
      node mask i =
        let deps = S.filter (\j -> andInt mask (shiftLInt 1 (3 * i + j)) /= 0) ids
            names = S.map (\j -> XName j "ref") deps
            body = S.foldlStrict (\t n -> XApp t (XVarTerm n)) (XIntTerm 0) names
         in G.Body (root i) (S.zip names (S.map local deps)) body names
      run mask =
        if mask > 511 then ioReturn ()
        else do
          result <- right (G.plan table "P" (S.map root ids) (S.map (node mask) [2,0,1]))
          putStrLn (showInt mask ++ concatStringList (S.map describe result))
          run (mask + 1)
  run 0

owners :: IO ()
owners = do
  none <- right (O.assemble [] [])
  _ <- right (G.verify none "P" [] [] [])
  let named = O.Alias "D" k
  both <- right (O.assemble [O.Scope a [] [named,O.Alias "D" f]] [O.Block a [shared f 2,O.Shared (O.Exposed k) O.Nominal]])
  rows <- right (O.project both a)
  expect "namespaces" (S.length rows == 2 && S.isNothing (O.entry both "P"))
  only <- right (O.assemble [O.Scope a [] []] [O.Block a []])
  right (G.verify only "P" [] [] [])
  reject "unknown-package" (G.plan only "Q" [] [])
  reject "empty-package" (G.plan none "" [] [])
  routes
  support
  malformed
  wide
  groups
  services
  large
  nested
  backlinks 8191
  backlinks 32767
  exhaustive

-- Independent resolution order, targets and projection. Both private
-- roots have the same short number, scheme and self-edge.
pinA = concatStringList (S.replicate 4 "0123456789abcdef")
pinB = concatStringList (S.replicate 4 "fedcba9876543210")
empty = D.Declarations [] [] [] [] F.emptyFrontendMetadata
dataD = DataDecl "D" [] [ConstructorDecl "Mk" []]
privateD = D.Declarations [dataD,DataDecl "Hidden" [] []] [] [] [] F.emptyFrontendMetadata

project _ (D.Declarations xs cs ins ds meta) =
  let visible d = case d of
        DataDecl n _ _ -> n /= "Hidden"
        DataDeclK n _ _ -> n /= "Hidden"
   in Right (D.Declarations (S.filter visible xs) cs ins ds meta)

target owner = O.Local owner 0
ha = G.Bound (target a)
hb = G.Bound (target b)
fa = G.Bound (value f)
gb = G.Bound (value g)
-- These whole rows use no module symbol slots. The independent writer
-- can exchange their raw bytes without introducing a slot error first.
self owner i =
  let x = XName i ""
   in G.Body (G.Bound (target owner)) [(x,target owner)] (XVarTerm x) [x]
a0 = (0,self a 11)
b0 = (3,self b 12)
a1 = (1,use fa (value g))
b1 = (2,use gb (value f))
definition root ref = M.Definition root [(XName 7 "dep",ref)]
context = M.Context "P" [M.Dependency "Q" pinA "deps/Q.mlfci" pinB]
  [O.Scope q [] [],O.Scope a [(b,other)] [given,O.Grant layout],
   O.Scope b [(a,given)] [other,renamed],O.Scope c [] []] [O.Block q []]
  [M.Definition ha [(XName 11 "",target a)],definition fa (value g),
   definition gb (value f),M.Definition hb [(XName 12 "",target b)]] project
mkParts x y = [M.Part (O.Block a [helper,shared f 70,O.Shared (O.Restricted layout) O.Nominal]) privateD [x,a1],
               M.Part (O.Block b [shared g 70,helper]) empty [y,b1],M.Part (O.Block c []) empty []]
parts = mkParts a0 b0

budget = S.either panic S.id (T.start W.defaultLimits 268435456)

cost :: T.Budget -> String
cost remaining =
  let (r,p) = T.allowance (T.replayLimit budget remaining)
      out f = " " ++ showInt (f r)
   in showInt (W.maxBytes r) ++ out W.maxSymbols ++ out W.maxTotalSymbolBytes ++
      out W.maxNodes ++ out W.maxEdges ++ out W.maxExpandedWork ++ " " ++ showInt p

produce :: String -> IO ()
produce path = do
  let ci = path ++ ".mlfci"
      co = path ++ ".mlfco"
  reject "exchange" (M.assemble context (mkParts b0 a0))
  reject "targets" (M.assemble context (mkParts (0,use ha (value f)) b0))
  Pair.writePair budget context parts co co >>= reject "alias-path"
  ((x,y),remaining) <- Pair.writePair budget context parts ci co >>= right
  putStrLn (x ++ " " ++ y)
  putStrLn (cost remaining)

-- Compare the two admission paths for every valid and malformed input.
-- The snapshot must give the same first error or consume the same budget.
fromSnapshot :: M.Context -> String -> IO (Either String (Pair.Interface,T.Budget))
fromSnapshot ctx path = do
  (message,bytes) <- readByteFileOrError path 268435456
  if message /= "" then panic message else do
    saved <- Pair.readInterfaceBytes budget ctx bytes
    fresh <- Pair.readInterface budget ctx path
    let same = case (saved,fresh) of
          (Left x,Left y) -> x == y
          (Right (_,x),Right (_,y)) -> cost x == cost y
          _ -> False
    if same then ioReturn saved else panic "snapshot admission disagrees"

consume :: String -> IO ()
consume path = do
  let ci = path ++ ".mlfci"
      co = path ++ ".mlfco"
  (intf,_) <- fromSnapshot context ci >>= right
  expect "surface" (case Pair.surfaces intf of
    [M.Surface _ [(_,t),(_,O.Nominal)] (D.Declarations [DataDecl n [] _] [] [] [] _),
     M.Surface _ [(_,u),(_,v)] _,M.Surface _ [] _] ->
      n == "D" && exact 70 True t && exact 70 True u && exact 70 True v
    _ -> False)
  (pair,remaining) <- Pair.readPair budget context ci co >>= right
  expect "groups" (case Pair.schedule pair of
    [G.Recursive [0],G.Recursive [1,2],G.Recursive [3]] -> True
    _ -> False)
  expect "parts" (case Pair.contents pair of
    [M.Part _ (D.Declarations [_,DataDecl n _ _] _ _ _ _) [(0,_),(1,_)],
     M.Part _ _ [(3,_),(2,_)],M.Part _ _ []] -> n == "Hidden"
    _ -> False)
  putStrLn (cost remaining)

-- One manifest and three modules in each envelope. The package adds
-- 25 roots to the physical bytes and expanded work across both files.
limit :: Int -> T.Budget
limit i =
  let cap k n = if i == k then n - 1 else n
      caps = W.Limits (cap 1 1965) (cap 2 59) (cap 3 64) (cap 4 785) (cap 5 311)
                      (cap 6 387) (cap 7 3) (cap 8 1125)
   in S.either panic S.id (T.start caps (cap 9 3115))

limits :: String -> IO ()
limits base = do
  let ci = base ++ ".mlfci"
      co = base ++ ".mlfco"
      denied result = case result of
        Left _ -> ioReturn ()
        Right _ -> panic "accepted short allowance"
      short i = if i == 10 then ioReturn () else do
        let path = base ++ showInt i
        Pair.readPair (limit i) context ci co >>= denied
        Pair.writePair (limit i) context parts (path ++ ".mlfci") (path ++ ".mlfco") >>= denied
        short (i + 1)
  _ <- Pair.writePair (limit 0) context parts ci co >>= right
  _ <- Pair.readPair (limit 0) context ci co >>= right
  (error,bytes) <- readByteFileOrError ci 913
  if error == "" then ioReturn () else panic error
  let allowance n = S.either panic S.id (T.frame (1965 - n) (limit 0))
  _ <- Pair.readInterfaceBytes (allowance 913) context bytes >>= right
  Pair.readInterfaceBytes (allowance 912) context bytes >>= denied
  Pair.readInterfaceBytes (S.either panic S.id (T.start W.defaultLimits 912)) context bytes >>= denied
  Pair.writePair budget context parts ci co >>= denied
  short 1
  -- A missing object directory must fail before the last byte of the
  -- interface is charged. Compare the actual platform error verbatim.
  let badCo = base ++ "-missing/object.mlfco"
      extraCi = base ++ "-denied.mlfci"
  (message,_) <- openByteWriterOrError badCo
  deniedPair <- Pair.writePair (limit 1) context parts extraCi badCo
  case deniedPair of
    Left first -> if message /= "" && first == message then ioReturn () else panic first
    Right _ -> panic "accepted missing object directory"
  writable <- Pair.writePair (limit 1) context parts extraCi (base ++ "-partial.mlfco")
  case writable of
    Left first -> if first == "type bytes" then ioReturn () else panic first
    Right _ -> panic "accepted short pair"
  putStrLn "limits"

zero :: String -> IO ()
zero path = do
  let ctx = M.Context "P" [] [] [] [] project
      ci = path ++ ".mlfci"
      co = path ++ ".mlfco"
  _ <- Pair.writePair budget ctx [] ci co >>= right
  (v,_) <- fromSnapshot ctx ci >>= right
  (p,_) <- Pair.readPair budget ctx ci co >>= right
  (package,_) <- A.readAll budget ctx [] ci co >>= right
  expect "zero" (S.null (Pair.surfaces v) && S.null (Pair.contents p) && S.null (Pair.schedule p) &&
    S.null (A.groups (A.selection package)))

bad :: IO ()
bad = do
  path <- getLine
  if path == "end" then ioReturn () else do
    let ci = path ++ ".mlfci"
        co = path ++ ".mlfco"
    visible <- fromSnapshot context ci
    case visible of
      Left e -> putStrLn ("interface " ++ e)
      Right _ -> Pair.readPair budget context ci co >>= reject "pair"
    bad

-- Expectations come from the resolver, never from Pair.contents.
resolved private flag =
  [A.Environment (O.Block a [O.Private 0 "helper" (ty private) flag,shared f 70,
                   O.Shared (O.Restricted layout) O.Nominal]) privateD [] [] [] [],
   A.Environment (O.Block b [shared g 70,helper]) empty [] [] [] [],
   A.Environment (O.Block c []) empty [] [] [] []]

proofResult :: Int -> Bool -> A.Proof -> Bool
proofResult expected protected proof =
  let (XName n hint,t,p) = A.binding proof
      good = exact expected protected
      witness = A.checked proof
   in hint == "result" && p == protected && good (O.Scheme t p) &&
      case (X.typeOf witness,X.declarationBindings witness) of
        (XArrow _ (XCon "()" []),Right [(XName i label,actual)]) ->
          n == i && hint == label && good (O.Scheme actual protected)
        _ -> False

admit :: String -> IO ()
admit path = do
  let ci = path ++ ".mlfci"
      co = path ++ ".mlfco"
      env = resolved 16 False
      select roots = A.readSelected budget context env roots ci co
  _ <- Pair.writePair budget context parts ci co >>= right
  let repeated = S.replicate 32768 fa
  (selected,_) <- select repeated >>= right
  expect "mutual" (case A.groups selected of
    [(G.Recursive [1,2],[u,v])] -> proofResult 70 True u && proofResult 70 True v
    _ -> False)
  (nothing,_) <- select [] >>= right
  expect "none" (S.null (A.groups nothing))
  select (S.append repeated [G.Program a,panic "past unknown demand"]) >>= reject "missing"
  (package,after) <- A.readAll budget context env ci co >>= right
  expect "whole" (S.length (Pair.contents (A.complete package)) == 3 &&
    case A.groups (A.selection package) of
      [(G.Recursive [0],[x]),(G.Recursive [1,2],[u,v]),(G.Recursive [3],[y])] ->
        proofResult 16 False x && proofResult 16 False y && proofResult 70 True u && proofResult 70 True v
      _ -> False)
  A.readAll budget context (resolved 17 False) ci co >>= reject "private-type"
  A.readAll budget context (resolved 16 True) ci co >>= reject "protection"
  A.readAll budget context [] ci co >>= reject "modules"
  let (_,spent) = T.allowance (T.replayLimit budget after)
      cap n = S.either panic S.id (T.start W.defaultLimits n)
  _ <- A.readAll (cap spent) context env ci co >>= right
  A.readAll (cap (spent - 1)) context env ci co >>= reject "cumulative"
  let orphan = M.Context "P" [M.Dependency "Q" pinA "deps/Q.mlfci" pinB]
                 [O.Scope q [] []] [O.Block q []] [] project
  reject "orphan-interface" (M.checkView orphan [])
  reject "orphan-pair" (M.assemble orphan [])
  elimination (path ++ "-elim") 16
  elimination (path ++ "-alpha") 17
  coverage (path ++ "-coverage")
  rights (path ++ "-rights")
  recordUpdates (path ++ "-updates")
  recursive (path ++ "-recursive")
  closedChecks (path ++ "-closed")

-- A type application with XElim removes 70. Its returned result must
-- have exactly the three 16s from the provider, not an alpha variant.
elimination :: String -> Int -> IO ()
elimination path claim = do
  let outer = XTyVar 70
      provider = O.Key "Q" (F.Entity "A" "h" F.Value)
      port = O.Alias "h" provider
      dependency = value provider
      input = XForall outer (ty 16) (XVar outer)
      exported = O.Block q [O.Shared (O.Exposed provider) (O.Scheme input True)]
      n = XName 0 "p"
      ps = [(n,dependency)]
      body = G.Body ha ps (XTypeApp (XVarTerm n) XElim) [n]
      ctx = M.Context "P" [M.Dependency "Q" pinA "deps/Q.mlfci" pinB]
              [O.Scope q [] [port],O.Scope a [(q,port)] []] [exported] [M.Definition ha ps] project
      block = O.Block a [O.Private 0 "result" (ty claim) True]
      env = [A.Environment block empty [] [] [] []]
      ci = path ++ ".mlfci"
      co = path ++ ".mlfco"
  _ <- Pair.writePair budget ctx [M.Part block empty [(0,body)]] ci co >>= right
  _ <- Pair.readPair budget ctx ci co >>= right
  result <- A.readAll budget ctx env ci co
  if claim == 16
    then do
      (package,_) <- right result
      expect "elim-16" (case A.groups (A.selection package) of
        [(G.Single 0,[proof])] -> proofResult 16 True proof &&
          case (A.source proof,X.term (A.checked proof)) of
            (G.Body _ _ (XTypeApp (XVarTerm (XName 0 "p")) XElim) _,
              XWithData [] (XAbs (XName 0 "p") _ (XLet (XName 1 _) (XTypeApp _ XElim) _))) -> True
            _ -> False
        _ -> False)
    else reject "elim-alpha" result

intType = XCon "Int" []

-- Storage order and definition order both disagree with link order.
-- The entry needs both private predecessors. The unrelated third
-- private slot passes pairing but its projection is ill scoped.
coverage :: String -> IO ()
coverage path = do
  let root = G.Program a
      one = G.Bound (local 1)
      dead = G.Bound (local 2)
      ctx = M.Context "P" [] [O.Scope a [] []] []
              [definition root (local 0),definition ha (local 1),M.Definition dead [],M.Definition one []] project
      block = O.Block a [O.Entry intType True,O.Private 0 "first" intType False,
                O.Private 1 "second" intType False,O.Private 2 "dead" (ty 16) False]
      invalid = XProjection [(XName 0 "x",XTyVar 16,Nothing)] (XName 1 "y")
      rows = [(2,G.Body dead [] invalid []),(0,use root (local 0)),(3,constant one),(1,use ha (local 1))]
      env = [A.Environment block empty [] [] [] []]
      ci = path ++ ".mlfci"
      co = path ++ ".mlfco"
  _ <- Pair.writePair budget ctx [M.Part block empty rows] ci co >>= right
  _ <- Pair.readPair budget ctx ci co >>= right
  (selected,_) <- A.readSelected budget ctx env [root] ci co >>= right
  expect "closure" (case A.groups selected of
    [(G.Single 3,[_]),(G.Single 1,[_]),(G.Single 0,[proof])] -> case A.binding proof of
      (_,XCon "Int" [],True) -> True
      _ -> False
    _ -> False)
  A.readSelected budget ctx env [dead] ci co >>= reject "selected-invalid"
  A.readAll budget ctx env ci co >>= reject "whole-invalid"

rights :: String -> IO ()
rights path = do
  let ctx = M.Context "P" [] [O.Scope a [] []] [] [M.Definition ha []] project
      ci = path ++ ".mlfci"
      co = path ++ ".mlfco"
      block = O.Block a [O.Private 0 "compute" intType False]
      dc = D.Declarations [] [] [] [dataD] F.emptyFrontendMetadata
      run names prims = A.readAll budget ctx [A.Environment block dc [] names prims []] ci co
      add = XApp (XApp (XPrimitive PAddInt []) (XIntTerm 1)) (XIntTerm 2)
      expr = XCase (XConstructor "Mk" []) intType [XAlternative (XConstructorPattern "Mk" []) add]
  _ <- Pair.writePair budget ctx [M.Part block dc [(0,G.Body ha [] expr [])]] ci co >>= right
  run [] [PAddInt] >>= reject "hidden-pattern"
  run ["Mk"] [] >>= reject "hidden-primitive"
  _ <- run ["Mk"] [PAddInt] >>= right
  putStrLn "rights"
  A.readAll budget ctx [A.Environment block empty [dataD] ["Mk"] [PAddInt] []] ci co >>= reject "layout"

-- An ordinary update is well typed even if it overwrites a second
-- private field or copies the wrong one. Test authority independently
-- of source resolution. Both constructors have the same field types.
recordUpdates :: String -> IO ()
recordUpdates path = do
  let record = XCon "Record" []
      ctorD name = ConstructorDecl name (S.replicate 3 (Applied "Int" []))
      dataR = DataDecl "Record" [] [ctorD "L",ctorD "R"]
      dc = D.Declarations [] [] [] [dataR] F.emptyFrontendMetadata
      ctx = M.Context "P" [] [O.Scope a [] []] [] [M.Definition ha []] project
      block = O.Block a [O.Private 0 "update" (XArrow record record) False]
      permit name = A.Update name "Record" A.Plain [("a",True),("b",False),("c",False)]
      env = [A.Environment block dc [] [] [] [permit "L",permit "R"]]
      input = XName 0 "r"
      fresh = XName 1 "x"
      old = XName 2 "x"
      other = XName 3 "x"
      alt name out slots args = XAlternative (XConstructorPattern name slots)
        (S.foldl XApp (XConstructor out []) (S.map XVarTerm args))
      typed name x y = XAlternative (XConstructorPattern name keep)
        (S.foldl XApp (XConstructor name []) [x,y,XVarTerm other])
      keep = [Nothing,Just old,Just other]
      args = [fresh,old,other]
      l = alt "L" "L" keep args
      r = alt "R" "R" keep args
      run suffix branches = do
        let ci = path ++ (suffix ++ ".mlfci")
            co = path ++ (suffix ++ ".mlfco")
            rhs = XAbs input record (XLet fresh (XIntTerm 7) (XCase (XVarTerm input) record branches))
        _ <- Pair.writePair budget ctx [M.Part block dc [(0,G.Body ha [] rhs [])]] ci co >>= right
        A.readAll budget ctx env ci co
  _ <- run "-ok" [l,r] >>= right
  putStrLn "update"
  run "-binder" [alt "L" "L" keep [fresh,other,old],r] >>= reject "update-binder"
  let inst x = XTypeApp (XVarTerm x) XRefl
  run "-old" [typed "L" (XVarTerm fresh) (inst old),r] >>= reject "update-old"
  run "-proof" [typed "L" (inst fresh) (XVarTerm old),r] >>= reject "update-proof"
  run "-escape" [alt "L" "L" keep [old,old,other],r] >>= reject "update-escape"
  run "-field" [alt "L" "L" [Nothing,Nothing,Just other] [fresh,fresh,other],r] >>= reject "update-field"
  run "-ctor" [alt "L" "R" keep args,r] >>= reject "update-ctor"
  run "-omit" [l,XAlternative (XDefaultPattern Nothing) (XVarTerm input)] >>= reject "update-omit"
  run "-default" [l,r,XAlternative (XDefaultPattern Nothing) (XVarTerm input)] >>= reject "update-default"

-- The requested member is valid in the assumed environment. The peer
-- still has to prove its contract before the group can be returned.
recursive :: String -> IO ()
recursive path = do
  let one = G.Bound (local 1)
      ctx = M.Context "P" [] [O.Scope a [] []] [] [definition ha (local 1),definition one (local 0)] project
      block = O.Block a [O.Private 0 "first" intType False,O.Private 1 "second" intType False]
      n = XName 7 "dep"
      wrong = XLet (XName 1 "arg") (XVarTerm n) (XBoolTerm True)
      two = G.Body one [(n,local 0)] wrong [n]
      rows = [(0,use ha (local 1)),(1,two)]
      env = [A.Environment block empty [] [] [] []]
      ci = path ++ ".mlfci"
      co = path ++ ".mlfco"
  _ <- Pair.writePair budget ctx [M.Part block empty rows] ci co >>= right
  _ <- Pair.readPair budget ctx ci co >>= right
  A.readSelected budget ctx env [ha] ci co >>= reject "peer"
  A.readAll budget ctx env ci co >>= reject "peer-whole"

closedChecks :: String -> IO ()
closedChecks base = do
  let here = [O.Scope a [] []]
      ctx = M.Context "P" [] here [] [M.Definition ha []] project
      run label ty term = do
        let ci = base ++ label ++ ".mlfci"
            co = base ++ label ++ ".mlfco"
            block = O.Block a [O.Private 0 "f" ty False]
            env = [A.Environment block empty [] [] [] []]
            part = M.Part block empty [(0,G.Body ha [] term [])]
        _ <- Pair.writePair budget ctx [part] ci co >>= right
        _ <- Pair.readPair budget ctx ci co >>= right
        A.readAll budget ctx env ci co >>= reject label
      n = XName 1 "x"
      ctx0 = M.Context "P" [] here [] [] project
      b0 = O.Block a []
      ci = base ++ ".mlfci"
      co = base ++ ".mlfco"
  _ <- Pair.writePair budget ctx0 [M.Part b0 empty []] ci co >>= right
  (zero,_) <- A.readAll budget ctx0 [A.Environment b0 empty [] [] [] []] ci co >>= right
  expect "empty-module" (S.null (A.groups (A.selection zero)))
  run "hidden-constructor" (XCon "()" []) (XConstructor "()" [])
  run "nested" intType (XWithData [] (XIntTerm 0))
  run "evidence" intType (XTypeApp (XIntTerm 0) (XHyp (XTyVar 1)))
  run "kind" (XCon "Int" [intType]) (XIntTerm 0)
  run "rebinding" intType (XLet n (XIntTerm 1) (XLet n (XIntTerm 2) (XVarTerm n)))

-- One demand must admit the entire cycle once in definition order.
-- Every member contributes a parameter, even the final back edge.
demandRing :: String -> IO ()
demandRing path = do
  let count = 32768
      ids = S.range 0 (count - 1)
      root i = G.Bound (local i)
      next i = local (if i + 1 == count then 0 else i + 1)
      defs = S.map (\i -> definition (root i) (next i)) ids
      rows = S.map (\i -> (i,use (root i) (next i))) ids
      members = S.map (\i -> O.Private i ("x" ++ showInt i) intType False) ids
      block = O.Block a members
      ctx = M.Context "P" [] [O.Scope a [] []] [] defs project
      env = [A.Environment block empty [] [] [] []]
      ci = path ++ ".mlfci"
      co = path ++ ".mlfco"
      proved proof = case A.source proof of
        G.Body r _ _ _ -> r
  _ <- Pair.writePair budget ctx [M.Part block empty rows] ci co >>= right
  (selected,_) <- A.readSelected budget ctx env [ha] ci co >>= right
  expect "ring" (case A.groups selected of
    [(G.Recursive order,proofs)] ->
      S.eqList (\i j -> i == j) ids order &&
      S.eqList (\x y -> G.compareRoot x y == 0) (S.map root ids) (S.map proved proofs)
    _ -> False)

-- Changing only the external provider's binder number leaves the local
-- Int result unchanged. The port type must still match the original final.
providerTypes :: String -> IO ()
providerTypes path = do
  (ds,_) <- right (X.singleContext [])
  let key = O.Key "Q" (F.Entity "A" "h" F.Value)
      port = O.Alias "h" key
      p = XName 0 "p"
      f = XName 1 "f"
      rhs = XLet (XName 2 "tmp") (XVarTerm p) (XIntTerm 1)
      term = XLet f rhs (XConstructor "()" [])
      own = O.Block a [O.Private 0 "f" intType False]
      input = Final.Input ds [(p,ty 16)] term [(f,intType)] [V.fromInt 0] [V.fromInt 1]
      signature i = Right (if V.toInt i == 0 then intType else ty 16)
      locate i = Right (if V.toInt i == 0 then ha else G.Bound (value key))
      probe original k digest = do
        let dep = M.Dependency "Q" digest "deps/Q.mlfci" digest
            provider = O.Block q [O.Shared (O.Exposed key) (O.Scheme (ty k) True)]
            scopes = [O.Scope q [] [port],O.Scope a [(q,port)] []]
            ctx = M.Context "P" [dep] scopes [provider] [M.Definition ha [(p,value key)]] project
            env = [A.Environment own empty [] [] [] []]
            part = M.Part own empty (S.mapIndexed (,) (Final.bodies original))
            label = "provider-" ++ showInt k
            prefix = path ++ label
            ci = prefix ++ ".mlfci"
            co = prefix ++ ".mlfco"
        _ <- Pair.writePair budget ctx [part] ci co >>= right
        _ <- A.readAll budget ctx env ci co >>= right
        result <- A.readFinal original budget ctx env ci co
        written <- A.writeSource Nothing original budget ctx env
                     (prefix ++ "-new.mlfci") (prefix ++ "-new.mlfco")
        case (result,written) of
          (Right (_,spent),Right (_,1,after)) -> if k == 16 && cost spent == cost after then ioReturn () else panic "source budget"
          (Left x,Left y) -> if k == 17 && x == y then ioReturn () else panic "source provider"
          _ -> panic "source admission"
        case result of
          Right _ -> putStrLn (label ++ " accepted")
          Left message -> putStrLn (label ++ (" " ++ message))
  group <- right (Final.split signature input)
  original <- right (Final.project locate [group])
  probe original 16 pinA
  probe original 17 pinB

-- A source letrec need not be an SCC. The annotation of f flows to g
-- and that of g to h. Each witness must retain its own inferred type.
finalGroups :: String -> IO ()
finalGroups path = do
  (ds,_) <- right (X.singleContext [])
  let n = XName 4 "f"
      m = XName 5 "g"
      h = XName 6 "h"
      u = XConstructor "()" []
      slot = V.fromInt
      locate i = Right (G.Bound (local (V.toInt i)))
      signature i = Right (ty (if V.toInt i == 0 then 78 else 99))
      identity k =
        let x = XName 10 "x"
            v = XTyVar k
         in XTypeAbs v XBot (XAbs x (XVar v) (XVarTerm x))
      first k = XTypeApp (XTypeAbs (XTyVar 47) XBot (identity k)) XElim
      recursiveRows annotation =
        let defs = [(n,ty annotation,first 15),(m,ty 99,XVarTerm n)]
         in Final.split signature (Final.Input ds [] (XLetRec defs u)
              [(n,ty 78),(m,ty 99)] [slot 0,slot 1] [])
      following k = Final.split signature (Final.Input ds [(m,ty k)] (XLet h (XVarTerm m) u)
                 [(h,ty 99)] [slot 2] [slot 1])
      ordinary = Final.split signature (Final.Input ds [] (XLet n (first 15) u)
                   [(n,ty 78)] [slot 0] [])
      block = O.Block a [O.Private 0 "f" (ty 78) False,O.Private 1 "g" (ty 99) False,
                        O.Private 2 "h" (ty 99) False]
      definition (G.Body root ps _ _) = M.Definition root ps
      makePair file region terms = do
        let ctx = M.Context "P" [] [O.Scope a [] []] [] (S.map definition terms) project
            part = M.Part region empty (S.mapIndexed (,) terms)
            ci = path ++ (file ++ ".mlfci")
            co = path ++ (file ++ ".mlfco")
        _ <- Pair.writePair budget ctx [part] ci co >>= right
        ioReturn (\origin allowance -> A.readFinal origin allowance ctx [A.Environment region empty [] [] [] []] ci co)
  group <- right (recursiveRows 78)
  successor <- right (following 99)
  original <- right (Final.project locate [group,successor])
  let terms = Final.bodies original
  load <- makePair "-exact" block terms
  (result,after) <- load original budget >>= right
  expect "declared-rhs" (case A.groups (A.selection result) of
    [(G.Single 0,[p]),(G.Single 1,[q]),(G.Single 2,[r])] ->
      actual p 15 && actual q 78 && actual r 99
    _ -> False)
  let (_,spent) = T.allowance (T.replayLimit budget after)
      cap count = S.either panic S.id (T.start W.defaultLimits count)
  _ <- load original (cap spent) >>= right
  load original (cap (spent - 1)) >>= reject "final-budget"
  reject "annotation" (recursiveRows 79)
  reject "slot" (following 98)
  missing <- right (Final.project locate [group])
  load missing budget >>= reject "missing-last"
  extra <- right (Final.project locate [group,successor,successor])
  load extra budget >>= reject "extra-last"
  one <- right ordinary
  let single = O.Block a [O.Private 0 "f" (ty 78) False]
  plain <- right (Final.project locate [one])
  simple <- makePair "-plain" single (Final.bodies plain)
  simple plain budget >>= reject "plain"
  let change (G.Body root ps _ names) = G.Body root ps (first 16) names
  case terms of
    body : rest -> do
      wrong <- makePair "-rhs" block (change body : rest)
      wrong original budget >>= reject "rhs"
    [] -> panic "missing f"
  let two = O.Block a [O.Private 0 "x" intType False,O.Private 1 "y" intType False]
      pair = XLetRec [(n,intType,XIntTerm 1),(m,intType,XIntTerm 2)] u
      build = Final.Input ds [] pair [(n,intType),(m,intType)] [slot 0,slot 1] []
      swapped i k = G.Body (G.Bound (local i)) [] (XIntTerm k) []
  equal <- right (Final.split (\_ -> Right intType) build)
  both <- right (Final.project locate [equal])
  exchange <- makePair "-exchange" two [swapped 0 2,swapped 1 1]
  exchange both budget >>= reject "equal-swap"
  providerTypes path
  let reused = Final.Input ds [(XName 4 "unused",intType)] (XLet n (XIntTerm 1) u)
                 [(n,intType)] [slot 0] [slot 1]
      extraRow = swapped 0 1
      checkExtra file ctx parts rows = do
        let ci = path ++ (file ++ ".mlfci")
            co = path ++ (file ++ ".mlfco")
        _ <- Pair.writePair budget ctx parts ci co >>= right
        _ <- Pair.readProjected (Just rows) budget ctx ci co >>= right
        Pair.readProjected (Just (S.append rows [extraRow])) budget ctx ci co >>= reject file
      lone = M.Context "P" [] [O.Scope a [] []] [] [M.Definition ha []] project
      region = O.Block a [O.Private 0 "x" intType False]
  reject "ordinary-binder" (Final.split (\_ -> Right intType) reused)
  checkExtra "extra-empty" (M.Context "P" [] [] [] [] project) [] []
  checkExtra "extra-one" lone [M.Part region empty [(0,extraRow)]] [extraRow]
  -- A new write takes rows only from the source projection. Compare it
  -- against the independently decoded pair, including all eight limits
  -- and cumulative package work. No file should exist for a rejected row.
  let emit file allowance projection region defs dc expose =
        let ctx = M.Context "P" [] [O.Scope a [] []] [] (S.map definition defs) expose
            env = [A.Environment region dc [] [] [] []]
         in A.writeSource Nothing projection allowance ctx env
              (path ++ (file ++ ".mlfci")) (path ++ (file ++ ".mlfco"))
      save file allowance projection region defs =
        emit file allowance projection region defs empty project
      shrink _ (D.Declarations xs cs ins ds meta) = case xs of
        [] -> Right empty
        _ : rest -> Right (D.Declarations rest cs ins ds meta)
      readPin suffix = do
        (message,bytes) <- readByteFileOrError (path ++ suffix) 268435456
        if message == "" then byteArrayDigest bytes else panic message
  ((ciPin,coPin),number,rest) <- save "-new" (cap spent) original block terms >>= right
  oldCi <- readPin "-exact.mlfci"
  oldCo <- readPin "-exact.mlfco"
  let (_,remaining) = T.allowance rest
  expect "source-write" (ciPin == oldCi && coPin == oldCo && number == 3 && remaining == 0)
  save "-new-short" (cap (spent - 1)) original block terms >>= reject "write-budget"
  save "-new-missing" budget missing block terms >>= reject "write-missing"
  save "-new-extra" budget extra block terms >>= reject "write-extra"
  save "-new-plain" budget plain single (Final.bodies plain) >>= reject "write-plain"
  save "-new-both" (cap 0) plain single (Final.bodies plain) >>= reject "write-both"
  emit "-new-view" budget original block terms privateD shrink >>= reject "write-view"
  let edge = M.Edges [] [("A",[])] Nothing
      links = Just edge
      ctx = M.Context "P" [] [O.Scope a [] []] [] (S.map definition terms) project
      env = [A.Environment block empty [] [] [] []]
      ci = path ++ "-new-edges.mlfci"
      co = path ++ "-new-edges.mlfco"
      lonely = path ++ "-incomplete.mlfco"
  ((i,o),checked,left) <- A.writeSource links original budget ctx env ci co >>= right
  (_,seen) <- A.readSource links original budget ctx env ci co >>= right
  ((i0,o0),_) <- Pair.writeWith links budget ctx [M.Part block empty (S.mapIndexed (,) terms)]
                   (path ++ "-control.mlfci") (path ++ "-control.mlfco") >>= right
  expect "write-edges" (i == i0 && o == o0 && checked == 3 && cost left == cost seen)
  -- An identity write may only supply bytes. Read back using the independently
  -- supplied source, including the original recursive result type.
  let shape rows = Pair.Identity "P" [] [O.Scope a [] []] [] (S.map definition rows)
      image = shape terms
      header = path ++ "-identity.mlfci"
      object = path ++ "-identity.mlfco"
      write allowance = A.writeIdentityViews (Just []) links original allowance image env
      read allowance = A.readIdentity [] edge original allowance image env header object
  ((ic,oc),(size,_),_,end) <- write budget header object >>= right
  (whole,tailBudget) <- read budget >>= right
  let (_,used) = T.allowance (T.replayLimit budget end)
  expect "identity" (ic == i && oc == o && size == 3 && T.sameBudget tailBudget end &&
    case A.groups (A.selection whole) of
      [(G.Single 0,[p]),(G.Single 1,[q]),(G.Single 2,[r])] -> actual p 15 && actual q 78 && actual r 99
      _ -> False)
  _ <- read (cap used) >>= right
  read (cap (used - 1)) >>= reject "identity-read-budget"
  write (cap (used - 1)) (path ++ "-short-id.mlfci") (path ++ "-short-id.mlfco") >>= reject "identity-write-budget"
  -- A projection alone cannot establish the checked type of a nonrecursive RHS.
  let wrongEnv = [A.Environment single empty [] [] [] []]
      wrongShape = shape (Final.bodies plain)
      tmp = path ++ "-untrusted.mlfci"
      obj = path ++ "-untrusted.mlfco"
  _ <- A.writeIdentityViews (Just []) links plain budget wrongShape wrongEnv tmp obj >>= right
  A.readIdentity [] edge plain budget wrongShape wrongEnv tmp obj >>= reject "identity-type"
  early <- A.writeSource Nothing original (cap (spent - 1)) ctx env
             (path ++ "-early.mlfci") (path ++ "-absent/out.mlfco")
  case early of
    Left first -> if first == "type package work" then ioReturn () else panic first
    Right _ -> panic "opened unverified source output"
  late <- A.writeSource links original budget ctx env (path ++ "-absent/saved.mlfci") lonely
  expect "write-incomplete" (case late of
    Left _ -> True
    Right _ -> False)
  entryFiles True path
  where
    actual proof i =
      let (_,t,flag) = A.binding proof
       in exact i False (O.Scheme t flag)

-- Rebuild the source groups in the reader process. The file's three
-- singletons alone cannot supply the recursive group or its actuals.
pendingGroups :: String -> IO ()
pendingGroups path = do
  (ds,_) <- right (X.singleContext [])
  let n = XName 4 "f"
      m = XName 5 "g"
      h = XName 6 "h"
      x = XName 10 "x"
      v = XTyVar 15
      inner = XTypeAbs v XBot (XAbs x (XVar v) (XVarTerm x))
      first = XTypeApp (XTypeAbs (XTyVar 47) XBot inner) XElim
      unit = XConstructor "()" []
      split ps term bs os ts = Final.split (\i -> Right (ty (if V.toInt i == 0 then 78 else 99)))
        (Final.Input ds ps term bs (S.map V.fromInt os) (S.map V.fromInt ts))
      projectRows = Final.project (\i -> Right (G.Bound (local (V.toInt i))))
      shape = Pair.Identity "P" [] [O.Scope a [] []] []
      edge = M.Edges [] [("A",[])] Nothing
      annotation = O.Private 0 "f" (ty 78) False
      environment members = [A.Environment (O.Block a members) empty [] [] [] []]
      env = environment [annotation,O.Private 1 "g" (ty 99) False,O.Private 2 "h" (ty 99) False]
      image = shape [M.Definition ha [],M.Definition (G.Bound (local 1)) [(n,local 0)],
                     M.Definition (G.Bound (local 2)) [(m,local 1)]]
      ci = path ++ "-identity.mlfci"
      co = path ++ "-identity.mlfco"
      check proof i = case A.binding proof of
        (_,t,flag) -> exact i False (O.Scheme t flag)
      complete package = case (Pair.contents (A.complete package),A.groups (A.selection package)) of
        ([M.Part _ _ [(0,_),(1,_),(2,_)]],[(G.Single 0,[p]),(G.Single 1,[q]),(G.Single 2,[r])]) ->
          check p 15 && check q 78 && check r 99
        _ -> False
  pair <- right (split [] (XLetRec [(n,ty 78,first),(m,ty 99,XVarTerm n)] unit)
                  [(n,ty 78),(m,ty 99)] [0,1] [])
  last <- right (split [(m,ty 99)] (XLet h (XVarTerm m) unit) [(h,ty 99)] [2] [1])
  source <- right (projectRows [pair,last])
  let resume allowance = do
        pending <- Pair.discover allowance ci >>= right
        A.readPending [] edge source image env pending co
      compare allowance = do
        (old,expected) <- A.readIdentity [] edge source allowance image env ci co >>= right
        (new,remaining) <- resume allowance >>= right
        expect "recursive" (complete old && complete new && T.sameBudget expected remaining)
        ioReturn remaining
      cap count = S.either panic S.id (T.start W.defaultLimits count)
  after <- compare budget
  let (_,used) = T.allowance (T.replayLimit budget after)
  end <- compare (cap used)
  expect "exact" (S.snd (T.allowance end) == 0)
  resume (cap (used - 1)) >>= reject "short"
  -- No demand points at this private definition. Structural comparison
  -- can succeed, but the ordinary let must prove its exact declared type.
  plain <- right (split [] (XLet n first unit) [(n,ty 78)] [0] [])
  one <- right (projectRows [plain])
  candidate <- Pair.discover budget (path ++ "-untrusted.mlfci") >>= right
  A.readPending [] edge one (shape [M.Definition ha []]) (environment [annotation])
    candidate (path ++ "-untrusted.mlfco") >>= reject "unreachable"
  Pair.discover budget (path ++ "-exact.mlfci") >>= reject "standalone"
  entryFiles False path

-- Every variant is independently well typed. Re-export j, import h
-- privately, and use one numeric binder twice with different hints.
entryFiles :: Bool -> String -> IO ()
entryFiles writing path = do
  (ds,_) <- right (X.singleContext [])
  let foreignKey name = O.Key "Q" (F.Entity "A" name F.Value)
      h = foreignKey "h"
      j = foreignKey "j"
      hp = O.Alias "h" h
      jp = O.Alias "j" j
      dep = M.Dependency "Q" pinA "deps/Q.mlfci" pinB
      p = XName 7 "param"
      root = G.Program a
      shape dependency imports binder protected target =
        Pair.Identity "P" [dependency] [O.Scope q [] [hp,jp],O.Scope a imports [jp]]
          [O.Block q [shared h binder,O.Shared (O.Exposed j) (O.Scheme (ty 16) protected)]]
          [M.Definition root [(p,value target)]]
      imports = [(q,hp),(q,jp)]
      normal = shape dep imports 16 True
      edges flag = M.Edges [("Q","direct")] [("A",["Q"])] (Just ("A",intType,flag))
      edge = edges True
      environment flag ps = [A.Environment (O.Block a [O.Entry intType flag]) empty [] [] ps []]
      env = environment True [PAddInt]
      source target hint literal = do
        let name = XName 1 "main"
            sum = XApp (XApp (XPrimitive PAddInt []) (XIntTerm 1)) (XIntTerm literal)
            rhs = XLet (XName 2 "x") (XVarTerm p)
                    (XLet (XName 3 "y") (XVarTerm (XName 7 hint)) sum)
            inputs = Final.Input ds [(p,ty 16)] (XLet name rhs (XConstructor "()" []))
                       [(name,intType)] [V.fromInt 0] [V.fromInt 1]
            local i = V.toInt i == 0
        group <- Final.split (\i -> Right (if local i then intType else ty 16)) inputs
        Final.project (\i -> Right (if local i then root else G.Bound (value target))) [group]
      ci label = path ++ (label ++ ".mlfci")
      co label = path ++ (label ++ ".mlfco")
      check label target projection = do
        let image = normal target
        if writing
          then do
            _ <- A.writeIdentityViews (Just []) (Just edge) projection budget image env (ci label) (co label) >>= right
            ioReturn ()
          else do
            (_,expected) <- A.readIdentity [] edge projection budget image env (ci label) (co label) >>= right
            candidate <- Pair.discover budget (ci label) >>= right
            (verified,actual) <- A.readPending [] edge projection image env candidate (co label) >>= right
            if T.sameBudget expected actual then ioReturn () else panic "entry allowance"
            case A.groups (A.selection verified) of
              [(G.Single 0,[proof])] -> case A.binding proof of
                (_,XCon "Int" [],True) -> ioReturn ()
                _ -> panic "entry type"
              _ -> panic "entry schedule"
  original <- right (source h "again" 2)
  changed <- right (source h "again" 3)
  hinted <- right (source h "other" 2)
  moved <- right (source j "again" 2)
  check "-entry" h original
  check "-changed" h changed
  check "-hint" h hinted
  check "-moved" j moved
  if writing then ioReturn () else do
    scratch <- getLine
    let fetch file = Pair.discover budget file >>= right
        read = A.readPending [] edge original (normal h) env
        object = co "-entry"
        absent = co "-absent"
        wrong label = do
          other <- fetch (ci label)
          read other (co label) >>= reject label
        pins pending = case Pair.pendingMetadata pending of
          Pair.Metadata pkg [M.Dependency provider logical location physical]
            (M.Edges [(who,stamp)] [(name,[reach])] (Just (entry,XCon "Int" [],True))) digest
            [M.Surface owner [(_,contract)] _] ->
              if pkg == "P" && provider == "Q" && logical == pinA && location == "deps/Q.mlfci" &&
                 physical == pinB && who == "Q" && stamp == "direct" && name == "A" && reach == "Q" &&
                 entry == "A" && O.compareOwner owner a == 0 && exact 16 True contract
                then putStrLn (Pair.interfacePin pending ++ " " ++ digest) else panic "metadata"
          _ -> panic "discovery"
    before <- fetch scratch
    pins before
    (message,bytes) <- readByteFileOrError (ci "-changed") 268435456
    if message == "" then ioReturn () else panic message
    written <- writeByteFileOrError scratch bytes
    if written == "" then ioReturn () else panic written
    after <- fetch scratch
    pins after
    _ <- read before object >>= right
    _ <- A.readPending [] edge changed (normal h) env after (co "-changed") >>= right
    read after object >>= reject "new-old"
    read before (co "-changed") >>= reject "old-new"
    read after (co "-changed") >>= reject "literal"
    wrong "-hint"
    wrong "-moved"
    let different = M.Dependency "Q" pinA "deps/Q.mlfci" pinA
        stale = M.Edges [("Q","edited")] [("A",["Q"])] (Just ("A",intType,True))
        resume image = A.readPending [] edge original image env before
    resume (shape different imports 16 True h) absent >>= reject "dependency"
    resume (shape dep imports 16 False h) absent >>= reject "provider"
    A.readPending [] stale original (normal h) env before absent >>= reject "edges"
    A.readPending [] (edges False) original (normal h) env before absent >>= reject "entry"
    resume (shape dep [(q,jp)] 16 True h) object >>= reject "import"
    resume (shape dep imports 17 True h) object >>= reject "parameter"
    A.readPending [] edge original (normal h) (environment False [PAddInt]) before object >>= reject "scope"
    A.readPending [] edge original (normal h) (environment True []) before object >>= reject "primitive"
    let mixed = [A.Environment (O.Block a [O.Entry intType True]) empty [dataD] [] [PAddInt] []]
    A.readPending [] edge original (normal h) mixed before object >>= reject "layout"
    Pair.discover budget (ci "-short") >>= reject "short-ci"
    read before (co "-short") >>= reject "short-co"
    Pair.discover budget (ci "-version") >>= reject "version"
    _ <- read before object >>= right
    putStrLn "retained"

-- The extended header belongs to both logical halves. Only physical
-- addresses and pins are allowed to change when the pair is moved.
edgeFiles :: String -> IO ()
edgeFiles path = do
  let links stamp = Just (M.Edges [("Q",stamp)] [("A",["B","Q"]),("B",["A"]),("C",[])] Nothing)
      relocated (M.Context p _ scopes providers defs expose) =
        M.Context p [M.Dependency "Q" pinA "next/Q.mlfci" pinB] scopes providers defs expose
      write prefix ctx stamp = do
        let ci = prefix ++ ".mlfci"
            co = prefix ++ ".mlfco"
            edges = links stamp
        ((i,o),rest) <- Pair.writeWith edges budget ctx parts ci co >>= right
        (_,after) <- Pair.readWith edges Nothing budget ctx ci co >>= right
        (msg,bytes) <- readByteFileOrError ci 268435456
        if msg /= "" then panic msg else ioReturn ()
        (Pair.Metadata pkg ds extra saved views,_) <- Pair.readMetadata budget bytes >>= right
        let same = case extra of
              M.Edges [(who,actual)] [(x,[y,z]),(u,[v]),(w,[])] Nothing ->
                who == "Q" && actual == stamp && x == "A" && y == "B" && z == "Q" && u == "B" && v == "A" && w == "C"
              _ -> False
        if same && pkg == "P" && S.length ds == 1 && S.length views == 3 &&
             saved == o && cost after == cost rest
          then ioReturn (i,o)
          else panic "edge metadata"
  (ci,co) <- write path context "direct"
  (ci2,co2) <- write (path ++ "-moved") (relocated context) "direct"
  (ci3,co3) <- write (path ++ "-edited") context "edited"
  expect "relocated" (ci /= ci2 && co == co2)
  expect "contract" (ci /= ci3 && co /= co3)
  let ip = path ++ ".mlfci"
      op = path ++ ".mlfco"
  Pair.readWith (links "edited") Nothing budget context ip op >>= reject "stale"
  Pair.readPair budget context ip op >>= reject "standalone"
  Pair.readWith (links "direct") Nothing budget context ip (path ++ "-edited.mlfco") >>= reject "swapped"
  (message,broken) <- readByteFileOrError (path ++ "-version.mlfci") 268435456
  if message /= "" then panic message else Pair.readMetadata budget broken >>= reject "version"

-- The CLI has installed the ordinary builtin pair in this directory.
-- Every invocation starts a new plan and private table.
checkedPlan :: Bool -> IO ()
checkedPlan changed = do
  plan <- getLine
  spec <- getLine
  prefix <- getLine
  install <- getLine
  result <- Session.runCheckedArtifacts True (\() -> Nothing) (\_ -> ioReturn (Right install)) (Just plan) spec prefix
  if changed then reject "stale" result
    else do
      _ <- right result
      putStrLn "checked-plan"

-- The CLI writes ordinary checked-artifacts plans. Rebuild these small
-- source groups independently, before consulting any candidate interface.
graphPackage name = "fixture-" ++ (name ++ "/0.1.0/library")
graphSymbol who name = O.Key (graphPackage who) (F.Entity who name F.Value)
graphName (O.Key p entity) = Artifact.definitionName p entity

data GraphBody = Constant Int | Imported O.Key Bool

graphInputs who name term forwarded selected closure providers =
  moduleInputs (graphPackage who) who name term forwarded selected closure providers

moduleInputs pkg who name term forwarded selected closure providers = do
  let root = O.Key pkg (F.Entity who name F.Value)
      owner = O.Owner pkg who
      symbol = O.Exposed root
      output = XName 2 (graphName root)
      (params,targets,rhs,source,credentials) = case term of
        Constant literal -> ([],[],XIntTerm literal,root,[])
        Imported original flag ->
          let x = XName 0 (graphName original)
           in ([(x,intType)],[V.fromInt 1],XVarTerm x,original,[(O.Exposed original,O.Scheme intType flag)])
      locate i = Right (G.Bound (value (if V.toInt i == 0 then root else source)))
      hidden = O.Scheme intType False
      modules = S.sortBy compareString ("MLF.Primitive" : who : closure)
      absent (O.Block o _) = O.Scope o [] []
      imported p = S.map (O.Owner (Artifact.crateId (Graph.interface p))) (Artifact.crateModules (Graph.interface p))
  S.ensure (S.eqList eqString (S.map (S.compose S.fst Graph.edge) providers)
               (Artifact.builtinCrateIdentity : S.map graphPackage closure)) "graph local postorder"
  (ds,_) <- X.singleContext []
  group <- Final.split (\_ -> Right intType)
    (Final.Input ds params (XLet output rhs (XConstructor "()" [])) [(output,intType)] [V.fromInt 0] targets)
  projection <- Final.project locate [group]
  let own body = (body,O.Shared symbol hidden)
      (scopes,external,local) = Final.arrangeValues pkg [(owner,S.map O.Exposed forwarded)]
        (S.map own (Final.bodies projection)) credentials
      unused o = S.not (S.any (\(O.Block other _) -> O.compareOwner o other == 0) external)
      extra = S.map (\o -> O.Block o []) (S.filter unused (S.concatMap imported providers))
      env (block,_) = A.Environment block empty [] [] [] []
  Right (Graph.Inputs (S.concatMap (S.compose Artifact.crateLoweredData Graph.interface) providers)
    [(who,modules)] Nothing projection (S.append (S.map absent extra) scopes)
    (S.append extra external) (S.map env local) [(graphName root,(intType,False))] (\m k -> m == who && S.any (\e -> O.compareSymbol (O.Exposed k) (O.Exposed e) == 0) selected))

-- U and V share a package, but only V needs the cross-module grant.
twoModules allow providers = do
  let pkg = graphPackage "UV"
      u = O.Owner pkg "U"
      v = O.Owner pkg "V"
      seed = O.Key pkg (F.Entity "U" "seed" F.Value)
      result = O.Key pkg (F.Entity "V" "result" F.Value)
      pre = O.Owner Artifact.builtinCrateIdentity "MLF.Primitive"
      name = XName 0 (graphName seed)
      group ds slot key ps ts term =
        let binder = XName 2 (graphName key)
         in Final.split (\_ -> Right intType)
              (Final.Input ds ps (XLet binder term (XConstructor "()" [])) [(binder,intType)] [V.fromInt slot] ts)
      locate i = Right (G.Bound (value (if V.toInt i == 0 then seed else result)))
      member key body = (body,O.Shared (O.Exposed key) (O.Scheme intType False))
      env (block,_) = A.Environment block empty [] [] [] []
      offer key = (graphName key,(intType,False))
  (ds,_) <- X.singleContext []
  one <- group ds 0 seed [] [] (XIntTerm 1)
  two <- group ds 1 result [(name,intType)] [V.fromInt 0] (XVarTerm name)
  projection <- Final.project locate [one,two]
  let (scopes,external,local) = Final.arrangeValues pkg [(u,[]),(v,[])]
        (S.zipWith member [seed,result] (Final.bodies projection)) []
  Right (Graph.Inputs (S.concatMap (S.compose Artifact.crateLoweredData Graph.interface) providers)
    [("U",["MLF.Primitive","U"]),("V",["MLF.Primitive","U","V"])] Nothing projection
    (O.Scope pre [] [] : scopes) (O.Block pre [] : external) (S.map env local)
    [offer seed,offer result] (\m k -> m == "V" && allow && O.compareSymbol (O.Exposed k) (O.Exposed seed) == 0))

-- Advertise one unused dictionary without granting it to X. Keep the
-- exact type and protection even when claiming callStack as an instance.
sparseDictionary genuine providers = do
  let owner = O.Owner Artifact.builtinCrateIdentity "MLF.Primitive"
  origin <- case providers of
    [p] -> Right (Graph.interface p)
    _ -> Left "wrong fixture providers"
  name <- case Artifact.crateInstances origin of
    [] -> Left "no builtin instance"
    (key,_) : _ -> Right (if genuine then key else "mlfCallStack")
  let key = O.Dictionary owner name
      advertise scope@(O.Scope from _ _) =
        if O.compareOwner owner from == 0 then O.Scope owner [] [O.Grant key] else scope
  contract <- case (S.lookup eqString name (Artifact.crateBindings origin),S.lookup eqString name (Artifact.crateProtection origin)) of
    (Just ty,Just flag) -> Right (O.Scheme ty flag)
    _ -> Left "missing fixture binding"
  Graph.Inputs ds reach entry projection scopes _ env offers selected <-
    graphInputs "X" "item" (Constant 1) [] [] [] providers
  Right (Graph.Inputs ds reach entry projection (S.map advertise scopes)
    [O.Block owner [O.Shared (O.Restricted key) contract]] env offers selected)

graphFiles :: String -> IO ()
graphFiles path = do
  let file base suffix = path ++ ("/" ++ (base ++ suffix))
      ci base = file base ".mlfci"
      co base = file base ".mlfco"
      builtin = ci "builtin"
      prelude = Graph.Builtin builtin
      ref who = Graph.Ref (graphPackage (if who == "reverse" then "R" else who)) (ci who)
      imports names = Graph.Imports (S.map ref names) (Just builtin)
      pair who deps = Graph.Pair (ref who) (co who) (imports deps)
      read files names = Graph.readGraph budget (prelude : files) (Graph.Imports (S.map ref names) Nothing)
      load title files names sequence = do
        rows <- read files names >>= right
        let verified p = case Graph.checked p of
              Nothing -> S.fst (Graph.edge p) == Artifact.builtinCrateIdentity
              Just (package,_) -> S.length (A.groups (A.selection package)) ==
                (if S.fst (Graph.edge p) == graphPackage "UV" then 2 else 1)
        expect title (S.all verified rows && S.eqList eqString (S.map (S.compose S.fst Graph.edge) rows)
          (Artifact.builtinCrateIdentity : S.map graphPackage sequence))
        ioReturn rows
      constant who n = graphInputs who "item" (Constant n) [] []
      x = pair "X" [] (constant "X" 1 [])
      y n = pair "Y" [] (constant "Y" n [])
      p = pair "P" ["X","Y"] (constant "P" 3 ["X","Y"])
      r = pair "R" ["Y","P"] (constant "R" 4 ["Y","X","P"])
      order = [x,y 2,p]
      alternate = pair "reverse" ["P","Y"] (constant "R" 4 ["X","Y","P"])
      yOnly rows = case S.find (\node -> S.fst (Graph.edge node) == graphPackage "Y") rows of
        Just node -> node
        Nothing -> panic "missing Y"
      replace from to = do
        (err,bytes) <- readByteFileOrError from 268435456
        if err == "" then ioReturn () else panic err
        result <- writeByteFileOrError to bytes
        if result == "" then ioReturn () else panic result
  first <- load "Y P" (r : order) ["R"] ["Y","X","P","R"]
  _ <- load "P Y" (alternate : order) ["reverse"] ["X","Y","P","R"]
  let repeated = pair "P" ["X","X","Y"] (constant "P" 3 ["X","Y"])
      mismatch = Graph.Imports [ref "X", Graph.Ref (graphPackage "X") (ci "Y"),ref "Y"] (Just builtin)
      clash = Graph.Pair (ref "P") (co "P") mismatch (constant "P" 3 ["X","Y"])
      uv yes = pair "UV" [] (twoModules yes)
      other = pair "Other" [] (moduleInputs (graphPackage "Other") "X" "item" (Constant 1) [] [] [])
  _ <- load "X X Y" [x,y 2,repeated] ["X","P"] ["X","Y","P"]
  read [x,y 2,clash] ["X","P"] >>= reject "repeat-path"
  Graph.readGraph budget [Graph.Pair (Graph.Ref Artifact.builtinCrateIdentity (ci "X")) (co "X") (imports []) (sparseDictionary False)]
    (imports []) >>= reject "spoof"
  _ <- load "instance" [pair "X" [] (sparseDictionary True)] ["X"] ["X"]
  read [pair "X" [] (sparseDictionary False)] ["X"] >>= reject "dictionary"
  _ <- load "same-package" [uv True] ["UV"] ["UV"]
  read [uv False] ["UV"] >>= reject "same-package-denied"
  _ <- load "one owner" [other] ["Other"] ["Other"]
  read [x,other] ["X","Other"] >>= reject "ambiguous"
  read [x] ["Y"] >>= reject "missing"
  read [x,x] ["X"] >>= reject "duplicate"
  read [Graph.Pair (ref "X") (ci "X") (imports []) (constant "X" 1 [])] ["X"] >>= reject "role"
  read [Graph.Pair (Graph.Ref (graphPackage "X") (ci "./X")) (co "X") (imports []) (constant "X" 1 [])]
    ["X"] >>= reject "noncanonical"
  read [pair "X" ["P"] (constant "X" 1 []),p,y 2] ["X"] >>= reject "cycle"
  read [x,y 2,pair "P" ["Y","X"] (constant "P" 3 ["Y","X"])] ["P"] >>= reject "order"
  Graph.readGraph budget [prelude,x] (Graph.Imports [Graph.Ref (graphPackage "X") (ci "Y")] Nothing)
    >>= reject "location"
  -- The independent CI must fail before reading a swapped CO.
  let wrong inputs = do
        Graph.Inputs ds _ entry projection scopes blocks env offers select <- constant "X" 1 [] inputs
        Right (Graph.Inputs ds [("X",["X"])] entry projection scopes blocks env offers select)
  read [Graph.Pair (ref "X") (co "changed") (imports []) wrong] ["X"] >>= reject "interface-first"
  -- R is not a graph input here. Load Y2 first, then check P1's own
  -- edge to Y, even though Y has already been admitted this invocation.
  replace (co "changed") (co "Y")
  read [y 2] ["Y"] >>= reject "object"
  replace (ci "changed") (ci "Y")
  second <- load "new Y" [y 9] ["Y"] ["Y"]
  let M.Dependency _ logical _ pin = Graph.dependency (yOnly first)
      M.Dependency _ other _ newPin = Graph.dependency (yOnly second)
  expect "physical only" (logical == other && pin /= newPin &&
    S.snd (Graph.edge (yOnly first)) == S.snd (Graph.edge (yOnly second)))
  read [x,y 9,p] ["Y","P"] >>= reject "stale"
  replace (ci "original") (ci "Y")
  replace (co "original") (co "Y")
  let seed = graphSymbol "A" "seed"
      answer = graphSymbol "B" "answer"
      source = pair "A" [] (graphInputs "A" "seed" (Constant 1) [] [] [])
      middle exports flag = pair "B" ["A"] (graphInputs "B" "answer" (Imported seed flag) exports [seed] ["A"])
      last key selection = pair "C" ["B"] (graphInputs "C" "result" (Imported key False) [] selection ["A","B"])
      abc = ["A","B","C"]
      private = [source,middle [] False]
      public = [source,middle [seed] False]
  _ <- load "answer" (last answer [answer] : private) ["C"] abc
  read (last seed [seed] : private) ["C"] >>= reject "not-exported"
  read [source,middle [] True] ["B"] >>= reject "protection"
  let restore ext = do
        replace (ext "forward") (ext "B")
        replace (ext "using") (ext "C")
  restore ci
  restore co
  read (last seed [answer] : public) ["C"] >>= reject "not-selected"
  rows <- load "re-export" (last seed [seed] : public) ["C"] abc
  let original = case S.reverse rows of
        current : _ -> case Graph.checked current of
          Just (package,_) -> case Pair.contents (A.complete package) of
            [M.Part _ _ [(_,G.Body _ [(_,O.Link actual)] _ _)]] -> O.compareSymbol actual (O.Exposed seed) == 0
            _ -> False
          Nothing -> False
        _ -> False
  expect "A.seed" original

-- The resolver listing is the only input apart from the named files.
-- No source declarations or prior results are supplied by this fixture.
objects :: IO ()
objects = do
  rows <- getLine >>= \line -> right (Separate.unpack line)
  let parse row = do
        fields <- Separate.unpack row
        case fields of
          [request,co] -> do
            installed <- Graph.installed request
            Right (installed,if co == "" then Nothing else Just co)
          _ -> Left "object fixture row"
      count p = case Graph.checked p of
        Nothing -> 0
        Just (package,_) -> S.length (A.groups (A.selection package))
  inputs <- right (S.traverseEither parse rows)
  result <- Graph.loadObjects budget (\() -> Nothing) inputs
  case result of
    Left reason -> putStrLn ("rejected " ++ reason)
    Right providers -> putStrLn ("checked" ++ concatStringList (S.map (\p -> " " ++ showInt (count p)) providers))

main :: IO ()
main = do
  mode <- getLine
  case mode of
    "objects" -> objects
    "graph" -> getLine >>= graphFiles
    "different-builtin" -> do
      path <- getLine
      original <- right Artifact.builtinPrelude
      let changed = Artifact.withObjectFingerprint (Artifact.objectInterface original) "other-object"
      Artifact.PublishedMetadata _ admitted <- Artifact.publishMetadata path changed >>= right
      actual <- right admitted
      expect "different-builtin" (Artifact.sameAdmittedInterface changed actual)
    "checked-plan" -> checkedPlan False
    "changed-plan" -> checkedPlan True
    "edges" -> getLine >>= edgeFiles
    "admit" -> getLine >>= admit
    "final" -> getLine >>= finalGroups
    "pending" -> getLine >>= pendingGroups
    "ring" -> getLine >>= demandRing
    "owners" -> owners
    "write" -> getLine >>= produce
    "read" -> getLine >>= consume
    "limits" -> getLine >>= limits
    "zero" -> getLine >>= zero
    "bad" -> bad
    _ -> panic mode
