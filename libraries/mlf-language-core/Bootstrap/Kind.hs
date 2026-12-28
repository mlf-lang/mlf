-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Kind where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.Types
import MLF.Primitive

-- Iterative, stack-safe structural kind equality (zero allocation on `Star`).
eqKind :: Kind -> Kind -> Bool
eqKind left rootRight =
  let loop a b restA restB =
        case (a, b) of
          (Star, Star) ->
            case (restA, restB) of
              ([], []) -> True
              (a' : as, b' : bs) -> loop a' b' as bs
              _ -> False
          (KArrow a1 a2, KArrow b1 b2) -> loop a1 b1 (a2 : restA) (b2 : restB)
          _ -> False
   in case (left, rootRight) of
        (Star, Star) -> True
        (KArrow a1 a2, KArrow b1 b2) -> loop a1 b1 [a2] [b2]
        _ -> False

kindEqual = eqKind

prettyKind :: Kind -> String
prettyKind Star = "*"
prettyKind (KArrow a b) = (leftKind a ++ (" -> " ++ prettyKind b))

leftKind :: Kind -> String
leftKind Star = "*"
leftKind k = ("(" ++ (prettyKind k ++ ")"))

applyKind :: Kind -> Kind -> Either String Kind
applyKind Star _ = Left "invalid type constructor arity: a type of kind * cannot be applied"
applyKind (KArrow domain result) argument =
  if eqKind domain argument
    then Right result
    else
      Left
        ("kind mismatch: expected " ++ (prettyKind domain ++ (", got " ++ prettyKind argument)))

-- Tail-recursive, stack-safe kind arity counter.
kindArity :: Kind -> Int
kindArity root =
  let go acc k =
        case k of
          Star -> acc
          KArrow _ rest ->
            let acc1 = acc + 1
             in seq acc1 (go acc1 rest)
   in go 0 root

-- Tail-recursive, stack-safe arrow-kind builder (`[k1, ..., kn] -> res`).
arrowsKind :: [Kind] -> Kind -> Kind
arrowsKind params res =
  let rev acc remaining =
        case remaining of
          [] -> acc
          x : xs -> rev (x : acc) xs
      build acc remaining =
        case remaining of
          [] -> acc
          k : ks ->
            let node = KArrow k acc
             in seq node (build node ks)
   in build res (rev [] params)

-- Inference-only first-order kind representation. Persistent ASTs and binary
-- artifacts retain `Kind = Star | KArrow Kind Kind` unchanged.
-- Positive node ids (`> 0`) on `IKVar` and `IKArrow` are allocated from the
-- same monotonic counter in `KindState`, so variable and arrow ids are disjoint
-- and enable DAG-memoized occurs check, unification, size check, and defaulting
-- even across staggered variable/arrow layers. Id `0` marks pure un-indexed
-- arrow nodes built outside `KindState` (e.g. `fromKind`).
data InferKind
  = IKStar
  | IKVar !Int
  | IKArrow !Int InferKind InferKind

data KindState = KindState (IntMap InferKind) !Int

emptyKindState :: KindState
emptyKindState = KindState IM.empty 1

kindSubst :: KindState -> IntMap InferKind
kindSubst (KindState subst _) = subst

data FromKindFrame
  = FromKindRight Kind
  | FromKindBuild InferKind

fromKind :: Kind -> InferKind
fromKind root =
  let down frames k =
        case k of
          Star -> up frames IKStar
          KArrow a b -> down (FromKindRight b : frames) a
      up frames val =
        case frames of
          [] -> val
          FromKindRight b : rest -> down (FromKindBuild val : rest) b
          FromKindBuild a : rest ->
            let node = IKArrow 0 a val
             in seq node (up rest node)
   in down [] root

freshKindVar :: KindState -> (InferKind, KindState)
freshKindVar (KindState subst next) =
  let after = next + 1
   in seq after (IKVar next, KindState subst after)

mkArrow :: InferKind -> InferKind -> KindState -> (InferKind, KindState)
mkArrow a b (KindState subst next) =
  let after = next + 1
      node = IKArrow next a b
   in seq after (seq node (node, KindState subst after))

mkArrows :: [InferKind] -> InferKind -> KindState -> (InferKind, KindState)
mkArrows params res st0 =
  let rev acc remaining =
        case remaining of
          [] -> acc
          x : xs -> rev (x : acc) xs
      build acc st remaining =
        case remaining of
          [] -> (acc, st)
          k : ks ->
            case mkArrow k acc st of
              (node, st1) -> seq st1 (build node st1 ks)
   in build res st0 (rev [] params)

zonkHead :: IntMap InferKind -> InferKind -> InferKind
zonkHead subst kind =
  case kind of
    IKVar v ->
      case IM.lookup v subst of
        Nothing -> kind
        Just target -> zonkHead subst target
    _ -> kind

-- Return a reusable DAG identity (`Just id`) when the head is either a
-- variable (stopped at its representative var id) or an indexed arrow node
-- (`aid > 0`), alongside its resolved head term.
nodeKey :: IntMap InferKind -> InferKind -> (Maybe Int, InferKind)
nodeKey subst kind =
  case kind of
    IKVar v ->
      case IM.lookup v subst of
        Nothing -> (Just v, kind)
        Just next ->
          case next of
            IKVar _ -> nodeKey subst next
            IKArrow aid _ _ ->
              if aid > 0
                then (Just aid, next)
                else (Just v, next)
            _ -> (Just v, next)
    IKArrow aid _ _ ->
      if aid > 0
        then (Just aid, kind)
        else (Nothing, kind)
    IKStar -> (Nothing, kind)

-- Memoized DAG-safe occurs check: every variable and indexed arrow node is
-- expanded at most once per check.
occursIn :: IntMap InferKind -> Int -> InferKind -> Bool
occursIn subst needle root =
  let go visited work =
        case work of
          [] -> False
          item : rest ->
            case item of
              IKStar -> go visited rest
              IKVar v ->
                if v == needle
                  then True
                  else
                    if IS.member v visited
                      then go visited rest
                      else
                        let visited1 = IS.insert v visited
                         in seq
                              visited1
                              ( case IM.lookup v subst of
                                  Nothing -> go visited1 rest
                                  Just target -> go visited1 (target : rest)
                              )
              IKArrow aid a b ->
                if aid > 0
                  then
                    if IS.member aid visited
                      then go visited rest
                      else
                        let visited1 = IS.insert aid visited
                         in seq visited1 (go visited1 (a : b : rest))
                  else go visited (a : b : rest)
   in go IS.empty [root]

-- Maximum expanded `Kind` tree nodes (counting every `Star` leaf and `KArrow`
-- internal node) permitted per checked root or combined declaration header.
maxInferredKindNodes :: Int
maxInferredKindNodes = 1000000

maxUnifySteps :: Int
maxUnifySteps = 1000000

data SizeKindFrame
  = SizeKindMemo !Int
  | SizeKindRight InferKind
  | SizeKindAdd !Int

-- Memoized O(|V| + |E|) DAG tree-size check (counting expanded `Kind` nodes
-- across both variable bindings and indexed arrows).
inferredKindSizeWithin :: Int -> IntMap InferKind -> InferKind -> Bool
inferredKindSizeWithin limit subst root =
  let down memo frames k =
        case k of
          IKStar -> up memo frames 1
          IKVar v ->
            case IM.lookup v memo of
              Just sz -> up memo frames sz
              Nothing ->
                case IM.lookup v subst of
                  Nothing ->
                    let memo1 = IM.insert v 1 memo
                     in seq memo1 (up memo1 frames 1)
                  Just target -> down memo (SizeKindMemo v : frames) target
          IKArrow aid a b ->
            if aid > 0
              then case IM.lookup aid memo of
                Just sz -> up memo frames sz
                Nothing -> down memo (SizeKindRight b : SizeKindMemo aid : frames) a
              else down memo (SizeKindRight b : frames) a
      up memo frames sz =
        if sz > limit
          then False
          else case frames of
            [] -> True
            SizeKindMemo nid : rest ->
              let memo1 = IM.insert nid sz memo
               in seq memo1 (up memo1 rest sz)
            SizeKindRight b : rest -> down memo (SizeKindAdd sz : rest) b
            SizeKindAdd leftSz : rest ->
              let total = leftSz + sz + 1
               in seq total (up memo rest total)
   in down IM.empty [] root

data DefaultKindFrame
  = DefaultKindMemo !Int
  | DefaultKindRight InferKind
  | DefaultKindBuild Kind

-- Iterative, DAG-memoized defaulting across both variable ids and indexed
-- arrow ids.
defaultKind :: IntMap InferKind -> InferKind -> Kind
defaultKind subst root =
  let down memo frames k =
        case k of
          IKStar -> up memo frames Star
          IKVar v ->
            case IM.lookup v memo of
              Just ready -> up memo frames ready
              Nothing ->
                case IM.lookup v subst of
                  Nothing ->
                    let memo1 = IM.insert v Star memo
                     in seq memo1 (up memo1 frames Star)
                  Just target -> down memo (DefaultKindMemo v : frames) target
          IKArrow aid a b ->
            if aid > 0
              then case IM.lookup aid memo of
                Just ready -> up memo frames ready
                Nothing -> down memo (DefaultKindRight b : DefaultKindMemo aid : frames) a
              else down memo (DefaultKindRight b : frames) a
      up memo frames val =
        case frames of
          [] -> val
          DefaultKindMemo nid : rest ->
            let memo1 = IM.insert nid val memo
             in seq memo1 (up memo1 rest val)
          DefaultKindRight b : rest -> down memo (DefaultKindBuild val : rest) b
          DefaultKindBuild a : rest ->
            let node = KArrow a val
             in seq node (up memo rest node)
   in down IM.empty [] root

defaultKindChecked :: IntMap InferKind -> InferKind -> Either String Kind
defaultKindChecked subst root =
  if inferredKindSizeWithin maxInferredKindNodes subst root
    then
      let k = defaultKind subst root
       in seq k (Right k)
    else Left "kind mismatch: inferred kind exceeds maximum size"

data PrettyWork
  = PWKind !Bool InferKind
  | PWText String

-- Bounded iterative pretty-printer for diagnostics so even a mismatch on an
-- exponential shared kind DAG terminates cleanly without blowing up output.
prettyInferKind :: IntMap InferKind -> InferKind -> String
prettyInferKind subst root =
  let joinRev pieces acc =
        case pieces of
          [] -> acc
          p : ps -> joinRev ps (p ++ acc)
      go budget acc work =
        case work of
          [] -> joinRev acc ""
          PWText txt : rest -> go budget (txt : acc) rest
          PWKind parens k : rest ->
            if budget <= 0
              then go 0 ("..." : acc) rest
              else
                let budget1 = budget - 1
                 in seq
                      budget1
                      ( case zonkHead subst k of
                          IKStar -> go budget1 ("*" : acc) rest
                          IKVar _ -> go budget1 ("*" : acc) rest
                          IKArrow _ a b ->
                            if parens
                              then
                                go
                                  budget1
                                  ("(" : acc)
                                  (PWKind True a : PWText " -> " : PWKind False b : PWText ")" : rest)
                              else
                                go
                                  budget1
                                  acc
                                  (PWKind True a : PWText " -> " : PWKind False b : rest)
                      )
   in go 128 [] [PWKind False root]

-- Iterative DAG-aware kind unification: deduplicates both variable-variable
-- and staggered variable-arrow / arrow-arrow pairs via shared disjoint node
-- ids, with a deterministic step budget guard for un-indexed external trees.
unifyKind :: InferKind -> InferKind -> KindState -> Either String KindState
unifyKind expected actual (KindState initialSubst next) =
  let pairSeen seen r1 r2 =
        let lo = if r1 <= r2 then r1 else r2
            hi = if r1 <= r2 then r2 else r1
         in case IM.lookup lo seen of
              Nothing -> False
              Just hs -> IS.member hi hs
      markPair seen r1 r2 =
        let lo = if r1 <= r2 then r1 else r2
            hi = if r1 <= r2 then r2 else r1
            hs = IS.insert hi (IM.findWithDefault IS.empty lo seen)
         in seq hs (IM.insert lo hs seen)
      go budget subst seen work =
        case work of
          [] -> Right (KindState subst next)
          (left, right) : rest ->
            if budget <= 0
              then Left "kind mismatch: kind unification exceeded step limit"
              else
                let budget1 = budget - 1
                 in seq
                      budget1
                      ( case nodeKey subst left of
                          (mA, a) ->
                            case nodeKey subst right of
                              (mB, b) ->
                                let sameOrSeen =
                                      case (mA, mB) of
                                        (Just r1, Just r2) -> r1 == r2 || pairSeen seen r1 r2
                                        _ -> False
                                 in if sameOrSeen
                                      then go budget1 subst seen rest
                                      else
                                        let seen1 =
                                              case (mA, mB) of
                                                (Just r1, Just r2) -> markPair seen r1 r2
                                                _ -> seen
                                         in seq
                                              seen1
                                              ( case a of
                                                  IKStar ->
                                                    case b of
                                                      IKStar -> go budget1 subst seen1 rest
                                                      IKVar v ->
                                                        let subst1 = IM.insert v IKStar subst
                                                         in seq subst1 (go budget1 subst1 seen1 rest)
                                                      IKArrow _ _ _ ->
                                                        Left
                                                          ( "kind mismatch: expected "
                                                              ++ (prettyInferKind subst a ++ (", got " ++ prettyInferKind subst b))
                                                          )
                                                  IKVar v1 ->
                                                    case b of
                                                      IKVar v2 ->
                                                        if v1 == v2
                                                          then go budget1 subst seen1 rest
                                                          else
                                                            let subst1 =
                                                                  if v1 > v2
                                                                    then IM.insert v1 (IKVar v2) subst
                                                                    else IM.insert v2 (IKVar v1) subst
                                                             in seq subst1 (go budget1 subst1 seen1 rest)
                                                      _ ->
                                                        if occursIn subst v1 b
                                                          then Left "kind mismatch: infinite kind"
                                                          else
                                                            let subst1 = IM.insert v1 b subst
                                                             in seq subst1 (go budget1 subst1 seen1 rest)
                                                  IKArrow _ a1 b1 ->
                                                    case b of
                                                      IKArrow _ a2 b2 -> go budget1 subst seen1 ((a1, a2) : (b1, b2) : rest)
                                                      IKVar v ->
                                                        if occursIn subst v a
                                                          then Left "kind mismatch: infinite kind"
                                                          else
                                                            let subst1 = IM.insert v a subst
                                                             in seq subst1 (go budget1 subst1 seen1 rest)
                                                      IKStar ->
                                                        Left
                                                          ( "kind mismatch: expected "
                                                              ++ (prettyInferKind subst a ++ (", got " ++ prettyInferKind subst b))
                                                          )
                                              )
                      )
   in go maxUnifySteps initialSubst IM.empty [(expected, actual)]

applyInferKind :: InferKind -> InferKind -> KindState -> Either String (InferKind, KindState)
applyInferKind fnKind argKind st =
  case zonkHead (kindSubst st) fnKind of
    IKArrow _ dom res ->
      case unifyKind dom argKind st of
        Left err -> Left err
        Right st1 -> seq st1 (Right (res, st1))
    IKVar _ ->
      case freshKindVar st of
        (res, st1) ->
          case mkArrow argKind res st1 of
            (arrKind, st2) ->
              case unifyKind fnKind arrKind st2 of
                Left err -> Left err
                Right st3 -> seq st3 (Right (res, st3))
    IKStar ->
      Left
        ( "kind mismatch: expected "
            ++ (prettyInferKind (kindSubst st) (IKArrow 0 argKind IKStar) ++ ", got *")
        )
