-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.Kernel where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.LLVM.Analysis as A;
  import qualified Bootstrap.LLVM.Optimize as O;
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
  safeShift :: Primitive -> [] XErased -> Bool;
  safeShift p args =
    case p of {
      PShiftLInt -> nonnegativeShift args;
      PShiftRInt -> nonnegativeShift args;
      PUnsignedShiftRInt -> nonnegativeShift args;
      _ -> False
    };
  nonnegativeShift :: [] XErased -> Bool;
  nonnegativeShift args =
    case args of {
      (:) _ ((:) (XEInt n) []) -> (n >= 0);
      _ -> False
    };
  safeQuotient :: Primitive -> [] XErased -> Bool;
  safeQuotient p args =
    case p of {
      PQuotInt -> nonzeroDivisor args;
      PRemInt -> nonzeroDivisor args;
      _ -> False
    };
  nonzeroDivisor :: [] XErased -> Bool;
  nonzeroDivisor args =
    case args of {
      (:) a ((:) (XEInt n) []) -> (n /= 0);
      _ -> False
    };
  scalar :: Map XName A.WorkerFunction -> XErased -> Bool;
  scalar fs expression = scalarSeen fs S.empty expression;
  scalarSeen :: Map XName A.WorkerFunction -> Set XName -> XErased -> Bool;
  scalarSeen fs seen expression =
    case expression of {
      XEVar n -> L.not (M.member O.compareName n fs);
      XEInt n -> True;
      XEDouble n -> True;
      XEBool n -> True;
      XEString n -> True;
      XEConstructor n -> True;
      XELet n a b -> (scalarSeen fs seen a && scalarSeen fs seen b);
      _ ->
        case O.applications expression of {
          (,) (XEPrimitive p) args ->
            ((L.length args == P.primitiveArity p) &&
             (L.all (scalarSeen fs seen) args &&
              (safeScalarPrimitive p || (safeQuotient p args || safeShift p args))));
          (,) (XEConstructor c) args -> L.all (scalarSeen fs seen) args;
          (,) (XEVar n) args ->
            case M.lookup O.compareName n fs of {
              Nothing -> False;
              Just f ->
                ((L.length args == L.length (A.parameters f)) &&
                 (L.not (S.member O.compareName n seen) &&
                  (L.all (scalarSeen fs seen) args &&
                   scalarSeen fs (S.insert O.compareName n seen) (A.functionBody f))))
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
    if S.member O.compareName name seen
    then False
    else case M.lookup O.compareName name fs of {
           Nothing -> False;
           Just f -> anchor fs (S.insert O.compareName name seen) (A.functionBody f)
         };
  anchor :: Map XName A.WorkerFunction -> Set XName -> XErased -> Bool;
  anchor fs seen expression = L.any (\site -> case site of {
    Nothing -> True;
    Just name -> anchored fs seen name
  }) (anchorSites expression []);
  -- Nothing is a primitive anchor. A name is a tail-position dependency.
  -- The accumulator flattens nested branches without appending their lists.
  anchorSites :: XErased -> [] (Maybe XName) -> [] (Maybe XName);
  anchorSites expression rest = case expression of {
    XELet _ _ body -> anchorSites body rest;
    XELetRec _ body -> anchorSites body rest;
    _ -> case O.applications expression of {
      (,) (XEPrimitive PIfThenElse) args -> L.foldr anchorSites rest (L.drop 1 args);
      (,) (XEPrimitive p) args -> if operation p && L.length args == P.primitiveArity p
        then (:) Nothing rest else rest;
      (,) (XEVar name) _ -> (:) (Just name) rest;
      _ -> rest
    }
  };
  data AnchorGraph = AnchorGraph ([] XName) (Map XName ([] XName));
  anchoredWorkers :: Map XName A.WorkerFunction -> Set XName;
  anchoredWorkers fs = let {
    record owner (AnchorGraph roots callers) site = case site of {
      Nothing -> AnchorGraph ((:) owner roots) callers;
      Just target -> AnchorGraph roots (M.insertWith O.compareName L.append target [owner] callers)
    };
    add graph owner f = L.foldlStrict (record owner) graph (anchorSites (A.functionBody f) []);
    visit callers seen pending = case pending of {
      [] -> seen;
      (:) name rest -> if S.member O.compareName name seen then visit callers seen rest
        else visit callers (S.insert O.compareName name seen)
          (L.append (M.findWithDefault O.compareName [] name callers) rest)
    }
  } in case M.foldlWithKeyStrict add (AnchorGraph [] M.empty) fs of {
    AnchorGraph roots callers -> visit callers S.empty roots
  };
  eligible :: Map XName A.WorkerFunction -> Set XName -> XErased -> Bool;
  eligible fs names expression =
    case expression of {
      XELet n a b -> (scalar fs a && eligible fs names b);
      XELetRec ds b ->
        (L.all
           (\entry ->
              case entry of {
                (,) n a -> M.member O.compareName n fs
              })
           ds &&
         eligible fs names b);
      _ ->
        case O.applications expression of {
          (,) (XEPrimitive PIOBind) ((:) a ((:) (XEAbs n b) [])) ->
            (eligible fs names a && eligible fs names b);
          (,) (XEPrimitive PIfThenElse) ((:) c ((:) a ((:) b []))) ->
            (scalar fs c && (eligible fs names a && eligible fs names b));
          (,) (XEPrimitive PIOBind) args -> False;
          (,) (XEPrimitive p) args ->
            (operation p && ((L.length args == P.primitiveArity p) && L.all (scalar fs) args));
          (,) (XEVar n) args ->
            case M.lookup O.compareName n fs of {
              Nothing -> False;
              Just f ->
                (S.member O.compareName n names &&
                 ((L.length args == L.length (A.parameters f)) && L.all (scalar fs) args))
            };
          _ -> False
        }
    };
  kernelFixed :: Map XName A.WorkerFunction -> Set XName -> Set XName;
  kernelFixed fs names =
    let {
      next =
        S.filter
          (\name ->
             case M.lookup O.compareName name fs of {
               Nothing -> False;
               Just f -> eligible fs names (A.functionBody f)
             })
          names
    } in
    if A.sameNames (S.toList names) (S.toList next) then names else kernelFixed fs next;
  kernels :: Map XName A.WorkerFunction -> Set XName;
  kernels fs =
    kernelFixed fs (anchoredWorkers fs);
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
  reaches :: Set XName -> XErased -> Bool;
  reaches previous expression =
    case O.applications expression of {
      (,) (XEPrimitive p) args ->
        if allocation p then True else reachesChildren previous expression;
      (,) (XEVar n) args ->
        if S.member O.compareName n previous then True else reachesChildren previous expression;
      _ -> reachesChildren previous expression
    };
  reachesChildren :: Set XName -> XErased -> Bool;
  reachesChildren previous expression =
    case expression of {
      XEAbs n b -> reaches previous b;
      XEApp a b -> (reaches previous a || reaches previous b);
      XELet n a b -> (reaches previous a || reaches previous b);
      XELetRec ds b -> reaches previous b;
      _ -> False
    };
  collectingFixed :: Map XName A.WorkerFunction -> Set XName -> Set XName -> Set XName;
  collectingFixed fs names previous =
    let {
      next =
        S.filter
          (\name ->
             case M.lookup O.compareName name fs of {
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
  copyBody :: CopyLoop -> XErased -> Bool;
  copyBody candidate expression =
    case O.applications expression of {
      (,) (XEPrimitive PIfThenElse) ((:) condition ((:) body ((:) done []))) ->
        (copyCondition candidate condition && (copyRead candidate body && copyDone done));
      _ -> False
    };
  copyCondition :: CopyLoop -> XErased -> Bool;
  copyCondition (CopyLoop name source dest end offset index) expression =
    case O.applications expression of {
      (,) (XEPrimitive PLtInt) ((:) (XEVar i) ((:) (XEVar n) [])) ->
        (O.eqName index i && O.eqName end n);
      _ -> False
    };
  copyDone :: XErased -> Bool;
  copyDone expression =
    case O.applications expression of {
      (,) (XEPrimitive PIOReturn) ((:) (XEConstructor unit) []) -> eqString unit "()";
      _ -> False
    };
  copyRead :: CopyLoop -> XErased -> Bool;
  copyRead candidate expression =
    case O.applications expression of {
      (,) (XEPrimitive PIOBind) ((:) action ((:) (XEAbs cell rest) [])) ->
        case O.applications action of {
          (,) (XEPrimitive PReadByteArray) ((:) (XEVar array) ((:) (XEVar i) [])) ->
            case candidate of {
              CopyLoop name source dest end offset index ->
                (O.eqName source array && (O.eqName index i && copyWrite candidate cell rest))
            };
          _ -> False
        };
      _ -> False
    };
  copyWrite :: CopyLoop -> XName -> XErased -> Bool;
  copyWrite candidate cell expression =
    case O.applications expression of {
      (,) (XEPrimitive PIOBind) ((:) action ((:) (XEAbs ignored tail) [])) ->
        case O.applications action of {
          (,) (XEPrimitive PWriteByteArray) ((:) (XEVar array) ((:) address ((:) (XEVar c) []))) ->
            case candidate of {
              CopyLoop name source dest end offset index ->
                (O.eqName dest array &&
                 (O.eqName cell c && (copyAddress candidate address && copyTail candidate tail)))
            };
          _ -> False
        };
      _ -> False
    };
  copyAddress :: CopyLoop -> XErased -> Bool;
  copyAddress (CopyLoop name source dest end offset index) expression =
    case O.applications expression of {
      (,) (XEPrimitive PAddInt) ((:) (XEVar o) ((:) (XEVar i) [])) ->
        (O.eqName offset o && O.eqName index i);
      _ -> False
    };
  copyTail :: CopyLoop -> XErased -> Bool;
  copyTail (CopyLoop name source dest end offset index) expression =
    case O.applications expression of {
      (,) (XEVar self) ((:) (XEVar a) ((:) (XEVar b) ((:) (XEVar n) ((:) (XEVar o) ((:) next []))))) ->
        (O.eqName name self &&
         (O.eqName source a &&
          (O.eqName dest b && (O.eqName end n && (O.eqName offset o && copyNext index next)))));
      _ -> False
    };
  copyNext :: XName -> XErased -> Bool;
  copyNext index expression =
    case O.applications expression of {
      (,) (XEPrimitive PAddInt) ((:) (XEVar i) ((:) (XEInt one) [])) ->
        (O.eqName index i && (one == 1));
      _ -> False
    };
  isInt64Primitive :: Primitive -> Bool;
  isInt64Primitive p =
    case p of {
      PAddInt -> True;
      PSubInt -> True;
      PMulInt -> True;
      PQuotInt -> True;
      PRemInt -> True;
      PAndInt -> True;
      POrInt -> True;
      PXorInt -> True;
      PShiftLInt -> True;
      PShiftRInt -> True;
      PUnsignedShiftRInt -> True;
      PCountLeadingZerosInt -> True;
      PCountTrailingZerosInt -> True;
      PPopCountInt -> True;
      _ -> False
    };
  isInt64CondPrimitive :: Primitive -> Bool;
  isInt64CondPrimitive p =
    case p of {
      PEqInt -> True;
      PLtInt -> True;
      PUnsignedLtInt -> True;
      _ -> False
    };
  safeInt64QuotDivisor :: [] XErased -> Bool;
  safeInt64QuotDivisor args =
    case args of {
      (:) a ((:) (XEInt n) []) -> (n /= 0 && n /= (-1));
      _ -> False
    };
  safeInt64Quotient :: Primitive -> [] XErased -> Bool;
  safeInt64Quotient p args =
    case p of {
      PQuotInt -> safeInt64QuotDivisor args;
      PRemInt -> nonzeroDivisor args;
      _ -> False
    };
  isTotalInt64Primitive :: Primitive -> [] XErased -> Bool;
  isTotalInt64Primitive p args =
    if A.entryTotalApplication p args then True
    else safeInt64Quotient p args;
  demandedImmediately :: Map XName A.WorkerFunction -> Set XName -> XName -> XErased -> Bool;
  demandedImmediately fs nonRecTotal target expression =
    let {
      inArgs xs =
        case xs of {
          [] -> False;
          (:) first rest ->
            (demandedImmediately fs nonRecTotal target first ||
             (L.not (int64HasPartial fs nonRecTotal first) && inArgs rest))
        }
    } in
    case expression of {
      XEVar v -> O.eqName target v;
      XELet n rhs body ->
        if M.member O.compareName n fs
        then (L.not (O.eqName target n) && demandedImmediately fs nonRecTotal target body)
        else if O.eqName target n
        then (demandedImmediately fs nonRecTotal target rhs &&
              demandedImmediately fs nonRecTotal n body)
        else ((demandedImmediately fs nonRecTotal target rhs &&
               demandedImmediately fs nonRecTotal n body) ||
              (L.not (int64HasPartial fs nonRecTotal rhs) &&
               demandedImmediately fs nonRecTotal target body));
      _ ->
        case O.applications expression of {
          (,) (XEPrimitive PSeq) ((:) first ((:) rest [])) ->
            (demandedImmediately fs nonRecTotal target first ||
             (L.not (int64HasPartial fs nonRecTotal first) &&
              demandedImmediately fs nonRecTotal target rest));
          (,) (XEPrimitive PIfThenElse) ((:) c ((:) _ ((:) _ []))) ->
            demandedImmediately fs nonRecTotal target c;
          (,) (XEPrimitive p) args ->
            ((L.length args == P.primitiveArity p) &&
             ((isInt64Primitive p || isInt64CondPrimitive p) && inArgs args));
          _ -> False
        }
    };
  int64HasPartial :: Map XName A.WorkerFunction -> Set XName -> XErased -> Bool;
  int64HasPartial fs nonRecTotal expression =
    case expression of {
      XEInt _ -> False;
      XEBool _ -> False;
      XEVar _ -> False;
      XELet n rhs body ->
        if M.member O.compareName n fs
        then int64HasPartial fs nonRecTotal body
        else (int64HasPartial fs nonRecTotal rhs || int64HasPartial fs nonRecTotal body);
      XELetRec _ body -> int64HasPartial fs nonRecTotal body;
      _ ->
        case O.applications expression of {
          (,) (XEPrimitive PIfThenElse) ((:) c ((:) y ((:) n []))) ->
            (int64HasPartial fs nonRecTotal c ||
             (int64HasPartial fs nonRecTotal y || int64HasPartial fs nonRecTotal n));
          (,) (XEPrimitive PSeq) ((:) a ((:) b [])) ->
            (int64HasPartial fs nonRecTotal a || int64HasPartial fs nonRecTotal b);
          (,) (XEPrimitive p) args ->
            if (L.length args == P.primitiveArity p)
            then (L.not (isTotalInt64Primitive p args) ||
                  L.any (int64HasPartial fs nonRecTotal) args)
            else True;
          (,) (XEVar g) args ->
            if L.null args then False
            else if S.member O.compareName g nonRecTotal
            then L.any (int64HasPartial fs nonRecTotal) args
            else True;
          _ -> True
        }
    };
  dedupOrder :: [] XName -> [] XName -> [] XName;
  dedupOrder xs ys =
    L.append xs (L.filter (\y -> L.not (L.elem O.eqName y xs)) ys);
  commonPrefixOrder :: [] XName -> [] XName -> [] XName;
  commonPrefixOrder xs ys =
    case (,) xs ys of {
      (,) ((:) a as) ((:) b bs) ->
        if O.eqName a b then (:) a (commonPrefixOrder as bs) else [];
      _ -> []
    };
  substituteOrder :: XName -> (,) ([] XName) Bool -> (,) ([] XName) Bool -> (,) ([] XName) Bool;
  substituteOrder bound rhsInfo bodyInfo =
    case (,) rhsInfo bodyInfo of {
      (,) ((,) replacement rhsTotal) ((,) order bodyTotal) ->
        let {
          step seen xs =
            case xs of {
              [] -> (,) seen bodyTotal;
              (:) x rest ->
                if O.eqName x bound
                then let { next = dedupOrder seen replacement } in
                  if rhsTotal then step next rest else (,) next False
                else if L.elem O.eqName x seen then step seen rest
                else step (L.snoc seen x) rest
            }
        } in
        if L.elem O.eqName bound order then step [] order else bodyInfo
    };
  directDemandedOrder :: Map XName A.WorkerFunction -> Map XName ((,) ([] Bool) ([] XName)) -> Set XName -> XErased -> (,) ([] XName) Bool;
  directDemandedOrder fs plan nonRecTotal expression =
    let {
      seqExprs acc xs =
        case xs of {
          [] -> (,) acc True;
          (:) e rest ->
            case directDemandedOrder fs plan nonRecTotal e of {
              (,) eo True -> seqExprs (dedupOrder acc eo) rest;
              (,) eo False -> (,) (dedupOrder acc eo) False
            }
        }
    } in
    case expression of {
      XEInt _ -> (,) [] True;
      XEBool _ -> (,) [] True;
      XEVar v -> (,) ((:) v []) True;
      XELet n rhs body ->
        if M.member O.compareName n fs
        then directDemandedOrder fs plan nonRecTotal body
        else substituteOrder n
               (directDemandedOrder fs plan nonRecTotal rhs)
               (directDemandedOrder fs plan nonRecTotal body);
      XELetRec _ body -> directDemandedOrder fs plan nonRecTotal body;
      _ ->
        case O.applications expression of {
          (,) (XEPrimitive PIfThenElse) ((:) c ((:) y ((:) n []))) ->
            case directDemandedOrder fs plan nonRecTotal c of {
              (,) co False -> (,) co False;
              (,) co True ->
                case (,) (directDemandedOrder fs plan nonRecTotal y)
                         (directDemandedOrder fs plan nonRecTotal n) of {
                  (,) ((,) yoRaw yTotal) ((,) noRaw nTotal) ->
                    let {
                      yo = L.filter (\v -> L.not (L.elem O.eqName v co)) yoRaw;
                      no = L.filter (\v -> L.not (L.elem O.eqName v co)) noRaw;
                      prefix = commonPrefixOrder yo no;
                      bothSame = (yTotal && (nTotal && L.eqList O.eqName yo no))
                    } in
                    (,) (L.append co prefix) bothSame
                }
            };
          (,) (XEPrimitive PSeq) ((:) a ((:) b [])) ->
            case directDemandedOrder fs plan nonRecTotal a of {
              (,) ao False -> (,) ao False;
              (,) ao True ->
                case directDemandedOrder fs plan nonRecTotal b of {
                  (,) bo bTotal -> (,) (dedupOrder ao bo) bTotal
                }
            };
          (,) (XEPrimitive p) args ->
            if ((L.length args == P.primitiveArity p) && (isInt64Primitive p || isInt64CondPrimitive p))
            then case seqExprs [] args of {
              (,) ao False -> (,) ao False;
              (,) ao True -> (,) ao (isTotalInt64Primitive p args)
            }
            else (,) [] False;
          (,) (XEVar g) args ->
            if S.member O.compareName g nonRecTotal
            then case (,) (M.lookup O.compareName g fs) (M.lookup O.compareName g plan) of {
              (,) (Just gf) (Just ((,) _ gorder)) ->
                let {
                  gnames = L.append (A.captures gf) (A.parameters gf);
                  gargs = L.append (L.map XEVar (A.captures gf)) args;
                  env = M.fromList O.compareName (L.zip gnames gargs);
                  orderedExprs =
                    L.concatMap
                      (\slot ->
                         case M.lookup O.compareName slot env of {
                           Just e -> (:) e [];
                           Nothing -> []
                         })
                      gorder
                } in
                seqExprs [] orderedExprs;
              _ -> (,) [] False
            }
            else (,) [] False;
          _ -> (,) [] False
        }
    };
  int64UsedVars :: Map XName A.WorkerFunction -> Map XName ((,) ([] Bool) ([] XName)) -> XErased -> Set XName;
  int64UsedVars fs plan expression =
    let {
      directVar e = case e of { XEVar v -> S.singleton v; _ -> S.empty }
    } in
    case expression of {
      XELet n rhs body ->
        if M.member O.compareName n fs
        then int64UsedVars fs plan body
        else let {
          bu = int64UsedVars fs plan body;
          ru = int64UsedVars fs plan rhs
        } in
        S.union O.compareName (S.delete O.compareName n bu)
          (if S.member O.compareName n bu then S.union O.compareName (directVar rhs) ru else ru);
      XELetRec _ body -> int64UsedVars fs plan body;
      _ ->
        case O.applications expression of {
          (,) (XEPrimitive PIfThenElse) ((:) c ((:) y ((:) n []))) ->
            S.unions O.compareName
              [int64UsedVars fs plan c, int64UsedVars fs plan y, int64UsedVars fs plan n];
          (,) (XEPrimitive PSeq) ((:) a ((:) b [])) ->
            S.union O.compareName (int64UsedVars fs plan a) (int64UsedVars fs plan b);
          (,) (XEPrimitive p) args ->
            if ((L.length args == P.primitiveArity p) && (isInt64Primitive p || isInt64CondPrimitive p))
            then S.unions O.compareName
                   (L.append (L.map directVar args) (L.map (int64UsedVars fs plan) args))
            else S.empty;
          (,) (XEVar g) args ->
            case (,) (M.lookup O.compareName g fs) (M.lookup O.compareName g plan) of {
              (,) (Just gf) (Just ((,) gmask _)) ->
                if (L.length args == L.length (A.parameters gf))
                then let {
                  gargs = L.append (L.map XEVar (A.captures gf)) args;
                  active = L.map L.snd (L.filter L.fst (L.zip gmask gargs))
                } in
                S.unions O.compareName
                  (L.append (L.map directVar active) (L.map (int64UsedVars fs plan) active))
                else S.empty;
              _ -> S.empty
            };
          _ -> S.empty
        }
    };
  int64ReturnVars :: Map XName A.WorkerFunction -> XErased -> Set XName;
  int64ReturnVars fs expression =
    case expression of {
      XEVar v -> S.singleton v;
      XELet n rhs body ->
        if M.member O.compareName n fs
        then int64ReturnVars fs body
        else let { br = int64ReturnVars fs body } in
          if S.member O.compareName n br
          then S.union O.compareName (int64ReturnVars fs rhs) (S.delete O.compareName n br)
          else br;
      XELetRec _ body -> int64ReturnVars fs body;
      _ ->
        case O.applications expression of {
          (,) (XEPrimitive PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
            S.union O.compareName (int64ReturnVars fs y) (int64ReturnVars fs n);
          (,) (XEPrimitive PSeq) ((:) _ ((:) b [])) -> int64ReturnVars fs b;
          _ -> S.empty
        }
    };
  hasConcreteIntReturn :: Map XName A.WorkerFunction -> Map XName ((,) ([] Bool) ([] XName)) -> XName -> Set XName -> XErased -> Bool;
  hasConcreteIntReturn fs plan self knownInt expression =
    case expression of {
      XEInt _ -> True;
      XEVar v -> S.member O.compareName v knownInt;
      XELet n rhs body ->
        if M.member O.compareName n fs
        then hasConcreteIntReturn fs plan self knownInt body
        else let {
          next = if hasConcreteIntReturn fs plan self knownInt rhs
                 then S.insert O.compareName n knownInt else knownInt
        } in hasConcreteIntReturn fs plan self next body;
      XELetRec _ body -> hasConcreteIntReturn fs plan self knownInt body;
      _ ->
        case O.applications expression of {
          (,) (XEPrimitive PIfThenElse) ((:) _ ((:) y ((:) n []))) ->
            (hasConcreteIntReturn fs plan self knownInt y ||
             hasConcreteIntReturn fs plan self knownInt n);
          (,) (XEPrimitive PSeq) ((:) _ ((:) b [])) ->
            hasConcreteIntReturn fs plan self knownInt b;
          (,) (XEPrimitive p) args ->
            ((L.length args == P.primitiveArity p) && isInt64Primitive p);
          (,) (XEVar g) args ->
            (L.not (O.eqName g self) &&
             (M.member O.compareName g plan &&
              case M.lookup O.compareName g fs of {
                Just gf -> (L.length args == L.length (A.parameters gf));
                Nothing -> False
              }));
          _ -> False
        }
    };
  int64CondOk :: Map XName A.WorkerFunction -> Map XName ((,) ([] Bool) ([] XName)) -> Set XName -> Set XName -> Set XName -> Set XName -> XErased -> Bool;
  int64CondOk fs plan nonRecTotal forcedPtrs intVars ptrVars expression =
    case expression of {
      XEBool _ -> True;
      XEVar v -> (S.member O.compareName v ptrVars && S.member O.compareName v forcedPtrs);
      _ ->
        case O.applications expression of {
          (,) (XEPrimitive PIfThenElse) ((:) c ((:) y ((:) n []))) ->
            (int64CondOk fs plan nonRecTotal forcedPtrs intVars ptrVars c &&
             (int64CondOk fs plan nonRecTotal forcedPtrs intVars ptrVars y &&
              int64CondOk fs plan nonRecTotal forcedPtrs intVars ptrVars n));
          (,) (XEPrimitive p) args ->
            ((L.length args == P.primitiveArity p) &&
             (isInt64CondPrimitive p &&
              L.all (int64TermOk fs plan nonRecTotal forcedPtrs intVars ptrVars) args));
          _ -> False
        }
    };
  int64TermOk :: Map XName A.WorkerFunction -> Map XName ((,) ([] Bool) ([] XName)) -> Set XName -> Set XName -> Set XName -> Set XName -> XErased -> Bool;
  int64TermOk fs plan nonRecTotal forcedPtrs intVars ptrVars expression =
    case expression of {
      XEInt _ -> True;
      XEVar v -> S.member O.compareName v intVars;
      XELet n rhs body ->
        if M.member O.compareName n fs
        then int64TermOk fs plan nonRecTotal forcedPtrs intVars ptrVars body
        else (int64TermOk fs plan nonRecTotal forcedPtrs intVars ptrVars rhs &&
              ((L.not (int64HasPartial fs nonRecTotal rhs) || demandedImmediately fs nonRecTotal n body) &&
               int64TermOk fs plan nonRecTotal forcedPtrs (S.insert O.compareName n intVars) ptrVars body));
      XELetRec ds body ->
        (L.all (\entry -> M.member O.compareName (L.fst entry) fs) ds &&
         int64TermOk fs plan nonRecTotal forcedPtrs intVars ptrVars body);
      _ ->
        case O.applications expression of {
          (,) (XEPrimitive PIfThenElse) ((:) c ((:) y ((:) n []))) ->
            (int64CondOk fs plan nonRecTotal forcedPtrs intVars ptrVars c &&
             (int64TermOk fs plan nonRecTotal forcedPtrs intVars ptrVars y &&
              int64TermOk fs plan nonRecTotal forcedPtrs intVars ptrVars n));
          (,) (XEPrimitive PSeq) ((:) a ((:) b [])) ->
            (int64TermOk fs plan nonRecTotal forcedPtrs intVars ptrVars a &&
             int64TermOk fs plan nonRecTotal forcedPtrs intVars ptrVars b);
          (,) (XEPrimitive p) args ->
            ((L.length args == P.primitiveArity p) &&
             (isInt64Primitive p &&
              L.all (int64TermOk fs plan nonRecTotal forcedPtrs intVars ptrVars) args));
          (,) (XEVar g) args ->
            case (,) (M.lookup O.compareName g fs) (M.lookup O.compareName g plan) of {
              (,) (Just gf) (Just ((,) gmask gorder)) ->
                if (L.length args == L.length (A.parameters gf))
                then let {
                  gnames = L.append (A.captures gf) (A.parameters gf);
                  gargs = L.append (L.map XEVar (A.captures gf)) args;
                  okSlot entry = case entry of {
                    (,) ((,) _ True) arg -> int64TermOk fs plan nonRecTotal forcedPtrs intVars ptrVars arg;
                    (,) ((,) gname False) arg -> case arg of {
                      XEVar v ->
                        (S.member O.compareName v ptrVars &&
                         (L.not (L.elem O.eqName gname gorder) || S.member O.compareName v forcedPtrs));
                      _ -> False
                    }
                  }
                } in L.all okSlot (L.zip (L.zip gnames gmask) gargs)
                else False;
              _ -> False
            };
          _ -> False
        }
    };
  int64CallsAny :: XName -> Map XName A.WorkerFunction -> XErased -> Bool;
  int64CallsAny self fs expression =
    case expression of {
      XELet n rhs body ->
        if M.member O.compareName n fs
        then int64CallsAny self fs body
        else (int64CallsAny self fs rhs || int64CallsAny self fs body);
      XELetRec _ body -> int64CallsAny self fs body;
      _ ->
        case O.applications expression of {
          (,) (XEPrimitive PIfThenElse) ((:) c ((:) y ((:) n []))) ->
            (int64CallsAny self fs c || (int64CallsAny self fs y || int64CallsAny self fs n));
          (,) (XEPrimitive PSeq) ((:) a ((:) b [])) ->
            (int64CallsAny self fs a || int64CallsAny self fs b);
          (,) (XEPrimitive _) args -> L.any (int64CallsAny self fs) args;
          (,) (XEVar g) args ->
            if L.null args then False
            else (O.eqName g self || (M.member O.compareName g fs || L.any (int64CallsAny self fs) args));
          _ -> False
        }
    };
  int64WorkersStep :: Map XName A.WorkerFunction -> Set XName -> Map XName ((,) ([] Bool) ([] XName)) -> Set XName -> (,) (Map XName ((,) ([] Bool) ([] XName))) (Set XName);
  int64WorkersStep fs excluded plan nonRecTotal =
    let {
      consider acc entry = case acc of {
        (,) nextPlan nextNonRec -> case entry of {
          (,) name f ->
            if (S.member O.compareName name excluded ||
                (L.null (A.parameters f) ||
                 L.not (L.null (L.drop 16 (L.append (A.captures f) (A.parameters f))))))
            then acc
            else let {
              body = A.functionBody f;
              names = L.append (A.captures f) (A.parameters f);
              used = int64UsedVars fs plan body;
              concrete = hasConcreteIntReturn fs plan name used body;
              provenInt = if concrete
                then S.union O.compareName used (int64ReturnVars fs body)
                else used;
              rawOrder = dedupOrder (A.entryOrder f)
                (L.fst (directDemandedOrder fs plan nonRecTotal body));
              forceOrder = L.filter (\v -> L.elem O.eqName v names) rawOrder;
              strictSet = S.fromList O.compareName forceOrder;
              mask = L.map (\n -> (S.member O.compareName n provenInt && S.member O.compareName n strictSet)) names;
              intVars = S.fromList O.compareName (L.map L.fst (L.filter L.snd (L.zip names mask)));
              ptrVars = S.fromList O.compareName (L.map L.fst (L.filter (\p -> L.not (L.snd p)) (L.zip names mask)));
              forcedPtrs = S.intersection O.compareName ptrVars strictSet;
              probePlan = M.insert O.compareName name ((,) mask forceOrder) plan;
              ok = (concrete &&
                    (L.any L.id mask &&
                     int64TermOk fs probePlan nonRecTotal forcedPtrs intVars ptrVars body))
            } in
            if ok
            then let {
              isTotal = L.not (int64HasPartial fs nonRecTotal body);
              isLeaf = L.not (int64CallsAny name fs body)
            } in
              (,) (M.insert O.compareName name ((,) mask forceOrder) nextPlan)
                (if (isTotal && isLeaf) then S.insert O.compareName name nextNonRec else nextNonRec)
            else acc
        }
      }
    } in
    L.foldlStrict consider ((,) plan nonRecTotal) (M.toList fs);
  int64Workers :: Map XName A.WorkerFunction -> Set XName -> Map XName ((,) ([] Bool) ([] XName));
  int64Workers fs excluded =
    let {
      go remaining plan nonRecTotal =
        if (remaining <= 0) then plan
        else case int64WorkersStep fs excluded plan nonRecTotal of {
          (,) nextPlan nextNonRec ->
            if (M.size nextPlan == M.size plan) then nextPlan
            else go (remaining - 1) nextPlan nextNonRec
        }
    } in
    go 4 M.empty S.empty
}
