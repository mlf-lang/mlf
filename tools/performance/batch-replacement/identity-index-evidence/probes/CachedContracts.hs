{-# LANGUAGE CPP, OverloadedStrings #-}
module Main where
import Control.Monad (unless)
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.Types as T
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.Map as M
import qualified MLF.Host.Base as B

data Tree = V (B.Int,String) | Lam (B.Int,String) Tree | App Tree Tree | Rec [((B.Int,String), Tree)] Tree | N B.Int | Bits Word64 deriving (Show,Eq)
nameParts (T.XName i s) = (i,B.unpack s)
shape e = case e of
  T.XEVar x -> V (nameParts x)
  T.XEAbs x b -> Lam (nameParts x) (shape b)
  T.XEApp f a -> App (shape f) (shape a)
  T.XELetRec bs b -> Rec [(nameParts k,shape x) | (k,x) <- bs] (shape b)
  T.XEInt i -> N i
  T.XEDouble d -> Bits (castDoubleToWord64 d)
  _ -> error "unexpected output form"

check label test = unless test (fail label)
runStage cache e =
#ifdef USE_INDEXED
  O.runFresh (O.checkedDeclarationPass cache I.empty e) 500
#else
  O.runFresh (O.cachedDeclarationPass cache I.empty e) 500
#endif

main = do
  let name i = T.XName i "binding"
      var i = T.XEVar (name i)
      withCopy callee f p = T.XELet (name f) (T.XEAbs (name p) (var p)) (T.XEApp (var callee) (var f))
      large h z = foldl T.XEApp (T.XEVar (T.XName (-777) h)) (T.XEDouble z : map T.XEInt [1..35])
      term big = T.XELetRec [(name 11,withCopy 12 21 31),(name 12,withCopy 11 22 32),(name (-13),big)] (withCopy 11 23 33)
      expectCall c p = App (V (c,"binding")) (Lam (p,"native") (V (p,"native")))
      expected big = Rec [((11,"binding"),expectCall 12 500),((12,"binding"),expectCall 11 501),((-13,"binding"),shape big)] (expectCall 11 502)
      one previous big = do
        let ((out,cache),after) = runStage previous (term big)
        check "RHS input order, body order, fresh counters, visible names" (shape (O.useTerm out) == expected big && after==503)
        case I.toList cache of
          [(-13,O.StableRhs input normalized)] -> check "only large stable RHS is cached with its actual input and hints" (shape input==shape big && shape (O.useTerm normalized)==shape big)
          _ -> fail "cache included fresh-consuming RHS or dropped stable RHS"
        pure cache
  first <- one I.empty (large "old hint" 0.0)
  _ <- one first (large "old hint" 0.0)
  _ <- one first (large "new hint" 0.0)
  _ <- one first (large "old hint" (-0.0))

  let key = name 21
      raw = O.UseTree (T.XEInt 9) (error "raw counts forced") O.UseLeaf
      (plain,_) = O.materializeBody (error "raw queue forced on literal") raw
      (firstCopy,rest) = O.materializeBody (M.singleton key (raw : error "tail of copies forced")) (O.indexUses (T.XEVar key))
      isolated = O.PendingBody (O.indexUses (T.XEInt 9)) M.empty (error "dead counts forced") (error "dead witnesses forced")
      dead = O.ClosedCheckedPending isolated (error "dead removed forced") (error "dead predicate forced") (error "dead count function forced")
      (returned,_) = O.runFresh (O.delayCheckedPending key (error "dead rhs forced") dead) 17
      O.PendingBody _ q _ _ = O.checkedBody returned
  check "raw literal and raw partial queue" (shape (O.useTerm plain)==N 9 && shape (O.useTerm firstCopy)==N 9 && M.size rest==1)
  check "dead partial named state" (M.null q)
#ifdef USE_INDEXED
  let qx = I.singleton 22 (error "unused queue payload")
      unused = O.IndexedUses (T.XEInt 19) (I.singleton 23 (error "nonoverlap count payload")) (error "nonoverlap children")
  check "pruning only demands disjoint keys" (shape (O.useTerm (O.materializeIndex qx unused))==N 19)
#endif
  putStrLn "PASS recursive RHS order and fresh 500/501/502 -> 503, stable RHS admission and cache hint/float bits, partial raw and dead named observations"
