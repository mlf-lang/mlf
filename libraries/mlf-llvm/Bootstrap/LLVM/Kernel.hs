-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.Kernel where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.RuntimeIR as IR;
  import qualified Bootstrap.LLVM.Analysis as A;
  data CopyLoop = CopyLoop XName XName XName XName XName XName;
  primitiveIn :: Primitive -> [] Int -> Bool;
  primitiveIn p codes = L.any (\code -> (P.primitiveCode p == code)) codes;
  safeScalarPrimitive :: Primitive -> Bool;
  safeScalarPrimitive p =
    case p of {
      PAddInt -> True;
      PSubInt -> True;
      PMulInt -> True;
      PAndInt -> True;
      POrInt -> True;
      PXorInt -> True;
      PEqInt -> True;
      PLtInt -> True;
      PUnsignedLtInt -> True;
      PCountLeadingZerosInt -> True;
      PCountTrailingZerosInt -> True;
      PPopCountInt -> True;
      PIfThenElse -> True;
      PAddDouble -> True;
      PSubDouble -> True;
      PMulDouble -> True;
      PDivDouble -> True;
      PSqrtDouble -> True;
      PEqDouble -> True;
      PLtDouble -> True;
      PIntToDouble -> True;
      _ -> False
    };
  safeQuotientWith :: Bool -> Primitive -> [] IR.CoreExpr -> Bool;
  safeQuotientWith allowNegOne p args =
    case p of {
      PQuotInt -> if allowNegOne then nonzeroDivisor args else safeQuotientDivisor args;
      PRemInt -> nonzeroDivisor args;
      _ -> False
    };
  safeQuotient :: Primitive -> [] IR.CoreExpr -> Bool;
  safeQuotient = safeQuotientWith False;
  safeQuotientDivisor :: [] IR.CoreExpr -> Bool;
  safeQuotientDivisor args =
    case args of {
      (:) a ((:) (IR.CInt n) []) -> ((n /= 0) && (n /= (0 - 1)));
      _ -> False
    };
  nonzeroDivisor :: [] IR.CoreExpr -> Bool;
  nonzeroDivisor args =
    case args of {
      (:) a ((:) (IR.CInt n) []) -> (n /= 0);
      _ -> False
    };
  scalar :: Map XName A.WorkerFunction -> IR.CoreExpr -> Bool;
  scalar fs expression = scalarSeenWith True IS.empty fs S.empty expression;
  scalarExcluding :: IntSet -> Map XName A.WorkerFunction -> IR.CoreExpr -> Bool;
  scalarExcluding blocked fs expression = scalarSeenWith True blocked fs S.empty expression;
  totalScalar :: Map XName A.WorkerFunction -> IR.CoreExpr -> Bool;
  totalScalar fs expression = scalarSeenWith False IS.empty fs S.empty expression;
  totalScalarExcluding :: IntSet -> Map XName A.WorkerFunction -> IR.CoreExpr -> Bool;
  totalScalarExcluding blocked fs expression = scalarSeenWith False blocked fs S.empty expression;
  scalarSeen :: Map XName A.WorkerFunction -> Set XName -> IR.CoreExpr -> Bool;
  scalarSeen fs seen expression = scalarSeenWith True IS.empty fs seen expression;
  scalarSeenWith :: Bool -> IntSet -> Map XName A.WorkerFunction -> Set XName -> IR.CoreExpr -> Bool;
  scalarSeenWith allowNegOne blocked fs seen expression =
    case expression of {
      IR.CVar n -> L.not (M.member IR.compareXName n fs) && L.not (IS.member (IR.xNameId n) blocked);
      IR.CInt _ -> True;
      IR.CDouble _ -> True;
      IR.CBool _ -> True;
      IR.CString _ -> True;
      IR.CCon _ -> True;
      IR.CLet _ _ a b ->
        (scalarSeenWith False blocked fs seen a && scalarSeenWith allowNegOne blocked fs seen b);
      IR.CJoin _ _ _ _ _ -> False;
      IR.CJoinRec _ _ _ -> False;
      IR.CJump _ _ -> False;
      IR.CCase _ _ _ _ -> False;
      _ ->
        case IR.applications expression of {
          (,) (IR.CPrim p) args ->
            ((L.length args == P.primitiveArity p) &&
             (L.all (scalarSeenWith allowNegOne blocked fs seen) args &&
              (safeScalarPrimitive p || safeQuotientWith allowNegOne p args)));
          (,) (IR.CCon c) args -> L.all (scalarSeenWith False blocked fs seen) args;
          (,) (IR.CVar n) args ->
            case M.lookup IR.compareXName n fs of {
              Nothing -> False;
              Just f ->
                ((L.length args == L.length (A.parameters f)) &&
                 (L.not (S.member IR.compareXName n seen) &&
                  (L.not (IR.hasJoin (A.functionBody f)) &&
                   (L.all (scalarSeenWith False blocked fs seen) args &&
                    scalarSeenWith allowNegOne blocked fs (S.insert IR.compareXName n seen) (A.functionBody f)))))
            };
          _ -> False
        }
    };
  operation :: Primitive -> Bool;
  operation p =
    case p of {
      PIOReturn -> True;
      PIOBind -> True;
      PReadIntArray -> True;
      PWriteIntArray -> True;
      PLengthIntArray -> True;
      PReadDoubleArray -> True;
      PWriteDoubleArray -> True;
      PLengthDoubleArray -> True;
      PReadByteArray -> True;
      PWriteByteArray -> True;
      PLengthByteArray -> True;
      PReadIntTable -> True;
      PWriteIntTable -> True;
      PGetByteLine -> True;
      PNewByteArray -> True;
      PNewIntArray -> True;
      PNewDoubleArray -> True;
      PByteArrayFromString -> True;
      PPutBytes -> True;
      PNewIntTable -> True;
      _ -> False
    };
  anchored :: Map XName A.WorkerFunction -> Set XName -> XName -> Bool;
  anchored fs seen name =
    if S.member IR.compareXName name seen
    then False
    else case M.lookup IR.compareXName name fs of {
           Nothing -> False;
           Just f ->
             L.not (IR.hasJoin (A.functionBody f)) &&
             anchor fs (S.insert IR.compareXName name seen) (A.functionBody f)
         };
  anchor :: Map XName A.WorkerFunction -> Set XName -> IR.CoreExpr -> Bool;
  anchor fs seen expression = L.any (\site -> case site of {
    Nothing -> True;
    Just name -> anchored fs seen name
  }) (anchorSites expression []);
  -- Nothing is a primitive anchor. A name is a tail-position dependency.
  -- The accumulator flattens nested branches without appending their lists.
  anchorSites :: IR.CoreExpr -> [] (Maybe XName) -> [] (Maybe XName);
  anchorSites expression rest = case expression of {
    IR.CLet _ _ _ body -> anchorSites body rest;
    IR.CLetRec _ body -> anchorSites body rest;
    IR.CJoin _ _ _ _ _ -> rest;
    IR.CJoinRec _ _ _ -> rest;
    IR.CJump _ _ -> rest;
    IR.CCase _ _ _ _ -> rest;
    _ -> case IR.applications expression of {
      (,) (IR.CPrim PIfThenElse) args -> L.foldr anchorSites rest (L.drop 1 args);
      (,) (IR.CPrim p) args -> if operation p && L.length args == P.primitiveArity p
        then (:) Nothing rest else rest;
      (,) (IR.CVar name) _ -> (:) (Just name) rest;
      _ -> rest
    }
  };
  data AnchorGraph = AnchorGraph ([] XName) (Map XName ([] XName));
  anchoredWorkers :: Map XName A.WorkerFunction -> Set XName;
  anchoredWorkers fs = let {
    record owner (AnchorGraph roots callers) site = case site of {
      Nothing -> AnchorGraph ((:) owner roots) callers;
      Just target -> AnchorGraph roots (M.insertWith IR.compareXName L.append target [owner] callers)
    };
    add graph owner f =
      if IR.hasJoin (A.functionBody f) then graph
      else L.foldlStrict (record owner) graph (anchorSites (A.functionBody f) []);
    visit callers seen pending = case pending of {
      [] -> seen;
      (:) name rest -> if S.member IR.compareXName name seen then visit callers seen rest
        else visit callers (S.insert IR.compareXName name seen)
          (L.append (M.findWithDefault IR.compareXName [] name callers) rest)
    }
  } in case M.foldlWithKeyStrict add (AnchorGraph [] M.empty) fs of {
    AnchorGraph roots callers -> visit callers S.empty roots
  };
  eligible :: Map XName A.WorkerFunction -> Set XName -> IR.CoreExpr -> Bool;
  eligible = eligibleExcluding IS.empty;
  eligibleExcluding :: IntSet -> Map XName A.WorkerFunction -> Set XName -> IR.CoreExpr -> Bool;
  eligibleExcluding blocked fs names expression =
    case expression of {
      IR.CLet _ _ a b -> (totalScalarExcluding blocked fs a && eligibleExcluding blocked fs names b);
      IR.CLetRec ds b ->
        (L.all (\((,,) n _ _) -> M.member IR.compareXName n fs) ds &&
         eligibleExcluding blocked fs names b);
      IR.CJoin _ _ _ _ _ -> False;
      IR.CJoinRec _ _ _ -> False;
      IR.CJump _ _ -> False;
      IR.CCase _ _ _ _ -> False;
      _ ->
        case IR.applications expression of {
          (,) (IR.CPrim PIOBind) ((:) a ((:) cont [])) ->
            case cont of {
              IR.CLam _ _ b -> (eligibleExcluding blocked fs names a && eligibleExcluding blocked fs names b);
              _ -> False
            };
          (,) (IR.CPrim PIOReturn) ((:) a []) -> totalScalarExcluding blocked fs a;
          (,) (IR.CPrim PIfThenElse) ((:) c ((:) a ((:) b []))) ->
            (scalarExcluding blocked fs c && (eligibleExcluding blocked fs names a && eligibleExcluding blocked fs names b));
          (,) (IR.CPrim PIOBind) _ -> False;
          (,) (IR.CPrim PIOReturn) _ -> False;
          (,) (IR.CPrim p) args -> eligibleOperationArgsExcluding blocked fs p args;
          (,) (IR.CVar n) args ->
            case M.lookup IR.compareXName n fs of {
              Nothing -> False;
              Just f ->
                (S.member IR.compareXName n names &&
                 ((L.length args == L.length (A.parameters f)) && L.all (totalScalarExcluding blocked fs) args))
            };
          _ -> False
        }
    };
  eligibleOperationArgs :: Map XName A.WorkerFunction -> Primitive -> [] IR.CoreExpr -> Bool;
  eligibleOperationArgs = eligibleOperationArgsExcluding IS.empty;
  eligibleOperationArgsExcluding :: IntSet -> Map XName A.WorkerFunction -> Primitive -> [] IR.CoreExpr -> Bool;
  eligibleOperationArgsExcluding blocked fs p args =
    case p of {
      PWriteIntArray ->
        case args of {
          (:) arr ((:) idx ((:) val [])) ->
            (totalScalarExcluding blocked fs arr && (scalarExcluding blocked fs idx && scalarExcluding blocked fs val));
          _ -> False
        };
      PWriteDoubleArray ->
        case args of {
          (:) arr ((:) idx ((:) val [])) ->
            (totalScalarExcluding blocked fs arr && (scalarExcluding blocked fs idx && scalarExcluding blocked fs val));
          _ -> False
        };
      PWriteByteArray ->
        case args of {
          (:) arr ((:) idx ((:) val [])) ->
            (totalScalarExcluding blocked fs arr && (scalarExcluding blocked fs idx && scalarExcluding blocked fs val));
          _ -> False
        };
      PReadIntArray ->
        case args of {
          (:) arr ((:) idx []) -> (totalScalarExcluding blocked fs arr && scalarExcluding blocked fs idx);
          _ -> False
        };
      PReadDoubleArray ->
        case args of {
          (:) arr ((:) idx []) -> (totalScalarExcluding blocked fs arr && scalarExcluding blocked fs idx);
          _ -> False
        };
      PReadByteArray ->
        case args of {
          (:) arr ((:) idx []) -> (totalScalarExcluding blocked fs arr && scalarExcluding blocked fs idx);
          _ -> False
        };
      _ ->
        (operation p && ((L.length args == P.primitiveArity p) && L.all (totalScalarExcluding blocked fs) args))
    };
  kernelFixed :: Map XName A.WorkerFunction -> Set XName -> Set XName;
  kernelFixed = kernelFixedExcluding IS.empty;
  kernelFixedExcluding :: IntSet -> Map XName A.WorkerFunction -> Set XName -> Set XName;
  kernelFixedExcluding blocked fs names =
    let {
      next =
        S.filter
          (\name ->
             case M.lookup IR.compareXName name fs of {
               Nothing -> False;
               Just f -> L.not (IR.hasJoin (A.functionBody f)) && eligibleExcluding blocked fs names (A.functionBody f)
             })
          names
    } in
    if A.sameNames (S.toList names) (S.toList next) then names else kernelFixedExcluding blocked fs next;
  kernels :: Map XName A.WorkerFunction -> Set XName;
  kernels = kernelsExcluding IS.empty;
  kernelsExcluding :: IntSet -> Map XName A.WorkerFunction -> Set XName;
  kernelsExcluding blocked fs =
    kernelFixedExcluding blocked fs (anchoredWorkers fs);
  allocation :: Primitive -> Bool;
  allocation p =
    case p of {
      PGetByteLine -> True;
      PNewByteArray -> True;
      PNewIntArray -> True;
      PNewDoubleArray -> True;
      PByteArrayFromString -> True;
      PNewIntTable -> True;
      _ -> False
    };
  reaches :: Set XName -> IR.CoreExpr -> Bool;
  reaches previous expression =
    case IR.applications expression of {
      (,) (IR.CPrim p) args ->
        if allocation p then True else L.any (reaches previous) args;
      (,) (IR.CVar n) args ->
        if S.member IR.compareXName n previous then True else L.any (reaches previous) args;
      _ -> reachesChildren previous expression
    };
  reachesChildren :: Set XName -> IR.CoreExpr -> Bool;
  reachesChildren previous expression =
    case expression of {
      IR.CLam _ _ b -> reaches previous b;
      IR.CApp f a -> (reaches previous f || reaches previous a);
      IR.CLet _ _ a b -> (reaches previous a || reaches previous b);
      IR.CLetRec _ b -> reaches previous b;
      IR.CJoin _ _ _ rhs b -> (reaches previous rhs || reaches previous b);
      IR.CJoinRec _ defs b ->
        (L.any (\((,,) _ _ rhs) -> reaches previous rhs) defs || reaches previous b);
      IR.CJump _ args -> L.any (reaches previous) args;
      IR.CCase s _ _ alts ->
        (reaches previous s || L.any (\(IR.CoreAlt _ b) -> reaches previous b) alts);
      _ -> False
    };
  collectingFixed :: Map XName A.WorkerFunction -> Set XName -> Set XName -> Set XName;
  collectingFixed fs names previous =
    let {
      next =
        S.filter
          (\name ->
             case M.lookup IR.compareXName name fs of {
               Nothing -> False;
               Just f -> reaches previous (A.functionBody f)
             })
          names
    } in
    if A.sameNames (S.toList previous) (S.toList next)
    then previous
    else collectingFixed fs names next;
  collecting :: Map XName A.WorkerFunction -> Set XName -> Set XName;
  collecting fs names = collectingFixed fs names S.empty;
  byteCopy :: XName -> A.WorkerFunction -> Maybe ([] XName);
  byteCopy name f =
    if L.null (A.captures f)
    then case A.parameters f of {
           (:) source ((:) dest ((:) end ((:) offset ((:) index [])))) ->
             let {
               candidate = CopyLoop name source dest end offset index
             } in
             if copyBody candidate (A.functionBody f) then Just (A.parameters f) else Nothing;
           _ -> Nothing
         }
    else Nothing;
  copyBody :: CopyLoop -> IR.CoreExpr -> Bool;
  copyBody candidate expression =
    case IR.applications expression of {
      (,) (IR.CPrim PIfThenElse) ((:) condition ((:) body ((:) done []))) ->
        (copyCondition candidate condition && (copyRead candidate body && copyDone done));
      _ -> False
    };
  copyCondition :: CopyLoop -> IR.CoreExpr -> Bool;
  copyCondition (CopyLoop name source dest end offset index) expression =
    case IR.applications expression of {
      (,) (IR.CPrim PLtInt) ((:) (IR.CVar i) ((:) (IR.CVar n) [])) ->
        (IR.eqXName index i && IR.eqXName end n);
      _ -> False
    };
  copyDone :: IR.CoreExpr -> Bool;
  copyDone expression =
    case IR.applications expression of {
      (,) (IR.CPrim PIOReturn) ((:) (IR.CCon unit) []) -> eqString unit "()";
      _ -> False
    };
  copyRead :: CopyLoop -> IR.CoreExpr -> Bool;
  copyRead candidate expression =
    case IR.applications expression of {
      (,) (IR.CPrim PIOBind) ((:) action ((:) cont [])) ->
        case cont of {
          IR.CLam cell _ rest ->
            case IR.applications action of {
              (,) (IR.CPrim PReadByteArray) ((:) (IR.CVar array) ((:) (IR.CVar i) [])) ->
                case candidate of {
                  CopyLoop name source dest end offset index ->
                    (IR.eqXName source array && (IR.eqXName index i && copyWrite candidate cell rest))
                };
              _ -> False
            };
          _ -> False
        };
      _ -> False
    };
  copyWrite :: CopyLoop -> XName -> IR.CoreExpr -> Bool;
  copyWrite candidate cell expression =
    case IR.applications expression of {
      (,) (IR.CPrim PIOBind) ((:) action ((:) cont [])) ->
        case cont of {
          IR.CLam _ _ tail ->
            case IR.applications action of {
              (,) (IR.CPrim PWriteByteArray) ((:) (IR.CVar array) ((:) address ((:) (IR.CVar c) []))) ->
                case candidate of {
                  CopyLoop name source dest end offset index ->
                    (IR.eqXName dest array &&
                     (IR.eqXName cell c && (copyAddress candidate address && copyTail candidate tail)))
                };
              _ -> False
            };
          _ -> False
        };
      _ -> False
    };
  copyAddress :: CopyLoop -> IR.CoreExpr -> Bool;
  copyAddress (CopyLoop name source dest end offset index) expression =
    case IR.applications expression of {
      (,) (IR.CPrim PAddInt) ((:) (IR.CVar o) ((:) (IR.CVar i) [])) ->
        (IR.eqXName offset o && IR.eqXName index i);
      _ -> False
    };
  copyTail :: CopyLoop -> IR.CoreExpr -> Bool;
  copyTail (CopyLoop name source dest end offset index) expression =
    case IR.applications expression of {
      (,) (IR.CVar self) ((:) (IR.CVar a) ((:) (IR.CVar b) ((:) (IR.CVar n) ((:) (IR.CVar o) ((:) next []))))) ->
        (IR.eqXName name self &&
         (IR.eqXName source a &&
          (IR.eqXName dest b && (IR.eqXName end n && (IR.eqXName offset o && copyNext index next)))));
      _ -> False
    };
  copyNext :: XName -> IR.CoreExpr -> Bool;
  copyNext index expression =
    case IR.applications expression of {
      (,) (IR.CPrim PAddInt) ((:) (IR.CVar i) ((:) (IR.CInt one) [])) ->
        (IR.eqXName index i && (one == 1));
      _ -> False
    }
}
