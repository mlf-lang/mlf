-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.LLVM.ConstructorFacts
  ( ConstructorFieldFacts,
    emptyFacts,
    fromDeclarations,
    fromFrontendMetadata,
    mergeFacts,
    intersectFacts,
    isFieldStrict,
    hasStrictField,
    constructorStrictBits,
    declaredStrictBits,
    isFieldDeclaredStrict,
    declaredFactMap,
    fieldRep,
    conTable,
    lookupWrapper,
    resolveWrapperIds,
    remapWrapperIds,
    matchesStrictWrapperRhs,
    validateStrictSpine,
    resolveStrictWrappersSpine,
    verifyStrictWrappersSpine,
    isNewtypeCtor,
    lookupNewtypeWrapper,
    erasedNewtypeCtors,
    nullNewtypes,
    resolveNewtypeWrapperIds,
    factMap,
    wrapperMap,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.NameEncoding as NameEncoding
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Single Source of Truth (SSOT) for constructor field strictness, monomorphic
-- field RuntimeReps, exact frontend $strict$ wrapper keys (backed directly by
-- unit-level read-only Bootstrap.RuntimeIR.ConTable), immutable frontend-declared
-- strict bits (never weakened or conflated with closed-world inference), and
-- cleanly separated erased newtype constructors/wrappers (never mixed into strictWrappers).
data ConstructorFieldFacts
  = ConstructorFieldFacts IR.ConTable (Map String [Bool]) (Map String String) (Set String)

emptyFacts :: ConstructorFieldFacts
emptyFacts = ConstructorFieldFacts IR.emptyConTable M.empty M.empty S.empty

conTable :: ConstructorFieldFacts -> IR.ConTable
conTable (ConstructorFieldFacts tbl _ _ _) = tbl

eqBoolList :: [Bool] -> [Bool] -> Bool
eqBoolList xs ys =
  case xs of
    [] ->
      case ys of
        [] -> True
        _ -> False
    a : ar ->
      case ys of
        [] -> False
        b : br -> (a == b) && eqBoolList ar br

validateBits :: Map String (Int, Int) -> String -> [Bool] -> Maybe [Bool]
validateBits constructors ctor bits =
  case M.lookup compareString ctor constructors of
    Nothing -> Nothing
    Just (_, arity) ->
      if L.length bits == arity
        then Just bits
        else Nothing

hasAnyTrue :: [Bool] -> Bool
hasAnyTrue bs =
  case bs of
    [] -> False
    b : rest -> if b then True else hasAnyTrue rest

recordNewtypeRow ::
  Map String (Int, Int) ->
  (Map String String, Set String, Set String, Set String) ->
  (String, String, String) ->
  (Map String String, Set String, Set String, Set String)
recordNewtypeRow constructors acc@(byWrapper, ctors, badWrappers, badCtors) (_, ctor, wrapperKey) =
  case M.lookup compareString ctor constructors of
    Just (_, 1) ->
      let nextCtors = S.insert compareString ctor ctors
       in if eqString wrapperKey ""
            then seq nextCtors (byWrapper, nextCtors, badWrappers, badCtors)
            else
              if S.member compareString wrapperKey badWrappers
                then
                  let badCtors' = S.insert compareString ctor badCtors
                   in seq nextCtors (seq badCtors' (byWrapper, nextCtors, badWrappers, badCtors'))
                else case M.lookup compareString wrapperKey byWrapper of
                  Nothing ->
                    let nextByWrapper = M.insert compareString wrapperKey ctor byWrapper
                     in seq nextCtors (seq nextByWrapper (nextByWrapper, nextCtors, badWrappers, badCtors))
                  Just prevCtor ->
                    if eqString prevCtor ctor
                      then seq nextCtors (byWrapper, nextCtors, badWrappers, badCtors)
                      else
                        let badWrappers' = S.insert compareString wrapperKey badWrappers
                            badCtors' = S.insert compareString ctor (S.insert compareString prevCtor badCtors)
                         in seq nextCtors (seq badWrappers' (seq badCtors' (byWrapper, nextCtors, badWrappers', badCtors')))
    _ ->
      if eqString wrapperKey ""
        then acc
        else
          let badWrappers' = S.insert compareString wrapperKey badWrappers
           in seq badWrappers' (byWrapper, ctors, badWrappers', badCtors)

-- Strict conflict policy (P1-1): duplicate identical rows are idempotent,
-- whereas any conflicting bitmask, conflicting/colliding wrapper key, wrong
-- arity/width, non-strict row, C-runtime-constructed builtin constructor, or
-- erased-newtype collision poisons the ENTIRE affected constructor and wrapper
-- key so no half-fact can survive.
-- Structural canonical `$strict$` wrapper-key verification (P1-1, zero
-- substring matching). Independently derives the exact wrapper entity key
-- from the constructor's canonical identity per Module.hs:3683-3692,
-- CrateArtifact.hs:105-122, and Separate.hs:159-178.
startsWithPrefix :: String -> String -> Bool
startsWithPrefix prefix text =
  let plen = stringLength prefix
   in stringLength text >= plen && eqString prefix (stringSlice text 0 plen)

findCodeFrom :: Int -> Int -> Int -> String -> Maybe Int
findCodeFrom target limit i text =
  if i >= limit
    then Nothing
    else
      if stringCodeAt text i == target
        then Just i
        else let next = i + 1 in seq next (findCodeFrom target limit next text)

isDecimalEncoded :: String -> Bool
isDecimalEncoded text =
  let limit = stringLength text
      go i sawDigit hasField =
        if i >= limit
          then L.not sawDigit && hasField
          else
            let c = stringCodeAt text i
             in if c >= 48 && c <= 57
                  then let next = i + 1 in seq next (go next True hasField)
                  else
                    if c == 95 && sawDigit
                      then let next = i + 1 in seq next (go next False True)
                      else False
   in limit > 0 && go 0 False False

encodeDecimalScalars :: String -> String
encodeDecimalScalars text =
  let limit = stringLength text
      go rev i =
        seq
          rev
          ( if i >= limit
              then L.concatStrings (L.reverse rev)
              else
                let piece = showInt (stringCodeAt text i) ++ "_"
                    nextRev = piece : rev
                    nextI = i + 1
                 in seq piece (seq nextRev (seq nextI (go nextRev nextI)))
          )
   in go [] 0

parseFramedField :: String -> Int -> Int -> Maybe (String, Int)
parseFramedField text limit start =
  let readLen i acc digits =
        if i >= limit
          then Nothing
          else
            let c = stringCodeAt text i
             in if c == 58
                  then
                    if digits == 0 || acc < 0 || i + 1 + acc > limit
                      then Nothing
                      else Just (stringSlice text (i + 1) acc, i + 1 + acc)
                  else
                    if c >= 48 && c <= 57 && digits < 9
                      then
                        let nextAcc = acc * 10 + (c - 48)
                            nextI = i + 1
                            nextD = digits + 1
                         in seq nextAcc (seq nextI (seq nextD (readLen nextI nextAcc nextD)))
                      else Nothing
   in readLen start 0 0

unpackEntity4 :: String -> Maybe (String, String, String, String)
unpackEntity4 packed =
  let limit = stringLength packed
   in case parseFramedField packed limit 0 of
        Nothing -> Nothing
        Just (f1, p1) ->
          case parseFramedField packed limit p1 of
            Nothing -> Nothing
            Just (f2, p2) ->
              case parseFramedField packed limit p2 of
                Nothing -> Nothing
                Just (f3, p3) ->
                  case parseFramedField packed limit p3 of
                    Nothing -> Nothing
                    Just (f4, p4) ->
                      if p4 == limit then Just (f1, f2, f3, f4) else Nothing

packEntity4 :: String -> String -> String -> String -> String
packEntity4 a b c d =
  let f s = showInt (stringLength s) ++ (":" ++ s)
   in f a ++ (f b ++ (f c ++ f d))

isCanonicalEncodedCtor :: String -> Bool
isCanonicalEncodedCtor ctor =
  startsWithPrefix "Module_c1_" ctor || startsWithPrefix "Module_" ctor

matchesEncodedStrictWrapperKey :: String -> String -> Bool
matchesEncodedStrictWrapperKey ctor wrapperKey =
  let clen = stringLength ctor
   in if startsWithPrefix "Module_c1_" ctor
        then case findCodeFrom 95 clen 10 ctor of
          Nothing -> False
          Just sep ->
            let encodedCrate = stringSlice ctor 10 (sep - 10)
                compactCtor = stringSlice ctor (sep + 1) (clen - sep - 1)
             in if eqString encodedCrate "" || eqString compactCtor ""
                  then False
                  else case NameEncoding.decodeCompactName compactCtor of
                    Nothing -> False
                    Just packed ->
                      case unpackEntity4 packed of
                        Just (owner, rawCtor, roleTag, parent) ->
                          if eqString roleTag "constructor"
                            && L.not (eqString owner "")
                            && L.not (eqString rawCtor "")
                            && L.not (eqString parent "")
                            && eqString (packEntity4 owner rawCtor roleTag parent) packed
                            && eqString ctor ("Module_c1_" ++ (encodedCrate ++ ("_" ++ NameEncoding.compactName packed)))
                            then
                              let wrapPacked = packEntity4 owner ("$strict$" ++ rawCtor) "value" ""
                                  expectedWrapper = "module_c1_" ++ (encodedCrate ++ ("_" ++ NameEncoding.compactName wrapPacked))
                               in eqString wrapperKey expectedWrapper
                            else False
                        Nothing -> False
        else
          if startsWithPrefix "Module_" ctor
            then case findCodeFrom 122 clen 7 ctor of
              Nothing -> False
              Just zPos ->
                if zPos + 2 < clen && stringCodeAt ctor (zPos + 1) == 95
                  then
                    let encOwner = stringSlice ctor 7 (zPos - 7)
                        encCtor = stringSlice ctor (zPos + 2) (clen - zPos - 2)
                        expectedWrapper = "module_" ++ (encOwner ++ ("z_36_115_116_114_105_99_116_36_" ++ encCtor))
                     in isDecimalEncoded encOwner && isDecimalEncoded encCtor && eqString wrapperKey expectedWrapper
                  else False
            else False

matchesStrictWrapperKey :: String -> String -> Bool
matchesStrictWrapperKey ctor wrapperKey =
  if eqString ctor "" || eqString wrapperKey ""
    then False
    else
      if isCanonicalEncodedCtor ctor
        then matchesEncodedStrictWrapperKey ctor wrapperKey
        else
          let preludeExpected =
                "module_80_114_101_108_117_100_101_z_36_115_116_114_105_99_116_36_" ++ encodeDecimalScalars ctor
              bareExpected = "$strict$" ++ ctor
              hasColonOrDollar s =
                let n = stringLength s
                    go i =
                      if i >= n
                        then False
                        else
                          let c = stringCodeAt s i
                           in if c == 58 || c == 36 then True else let nxt = i + 1 in seq nxt (go nxt)
                 in go 0
              matchesModQualified =
                if hasColonOrDollar ctor
                  then False
                  else case findCodeFrom 58 (stringLength wrapperKey) 0 wrapperKey of
                    Nothing -> False
                    Just colonPos ->
                      let modPart = stringSlice wrapperKey 0 colonPos
                          entPart = stringSlice wrapperKey (colonPos + 1) (stringLength wrapperKey - colonPos - 1)
                       in colonPos > 0 && L.not (hasColonOrDollar modPart) && eqString entPart bareExpected
           in eqString wrapperKey preludeExpected
                || eqString wrapperKey bareExpected
                || matchesModQualified

isRuntimeConstructedCtor :: String -> Bool
isRuntimeConstructedCtor ctor =
  eqString ctor ":" || eqString ctor "(,)" || eqString ctor "MLFStackFrame"

recordStrictRow ::
  Map String (Int, Int) ->
  Map String String ->
  Set String ->
  (Map String ([Bool], String), Map String (String, [Bool]), Set String, Set String) ->
  (String, [Bool], String) ->
  (Map String ([Bool], String), Map String (String, [Bool]), Set String, Set String)
recordStrictRow constructors ntWrappers ntCtors (byCtor, byWrapper, badCtors, badWrappers) (ctor, bits, wrapperKey) =
  let insertNonEmpty s set = if eqString s "" then set else S.insert compareString s set
      poisonRow bc bw =
        let bc0 = insertNonEmpty ctor bc
            bw0 = insertNonEmpty wrapperKey bw
            bw1 =
              case M.lookup compareString ctor byCtor of
                Nothing -> bw0
                Just (_, prevKey) -> insertNonEmpty prevKey bw0
            (bc2, bw2) =
              if eqString wrapperKey ""
                then (bc0, bw1)
                else case M.lookup compareString wrapperKey byWrapper of
                  Nothing -> (bc0, bw1)
                  Just (prevCtor, _) ->
                    let bc' = insertNonEmpty prevCtor bc0
                        bw' =
                          case M.lookup compareString prevCtor byCtor of
                            Nothing -> bw1
                            Just (_, prevCtorKey) -> insertNonEmpty prevCtorKey bw1
                     in (bc', bw')
         in seq bc2 (seq bw2 (byCtor, byWrapper, bc2, bw2))
   in if eqString ctor ""
        || isRuntimeConstructedCtor ctor
        || (isCanonicalEncodedCtor ctor && L.not (matchesEncodedStrictWrapperKey ctor wrapperKey))
        || S.member compareString ctor badCtors
        || S.member compareString ctor ntCtors
        || (L.not (eqString wrapperKey "") && (S.member compareString wrapperKey badWrappers || M.member compareString wrapperKey ntWrappers))
        then poisonRow badCtors badWrappers
        else case validateBits constructors ctor bits of
          Nothing -> poisonRow badCtors badWrappers
          Just validBits ->
            if L.not (hasAnyTrue validBits)
              then poisonRow badCtors badWrappers
              else
                let ctorConflict =
                      case M.lookup compareString ctor byCtor of
                        Nothing -> False
                        Just (prevBits, prevKey) ->
                          L.not (eqBoolList prevBits validBits) || L.not (eqString prevKey wrapperKey)
                    wrapperConflict =
                      if eqString wrapperKey ""
                        then False
                        else case M.lookup compareString wrapperKey byWrapper of
                          Nothing -> False
                          Just (prevCtor, prevBits) ->
                            L.not (eqString prevCtor ctor) || L.not (eqBoolList prevBits validBits)
                 in if ctorConflict || wrapperConflict
                      then poisonRow badCtors badWrappers
                      else
                        let nextByCtor = M.insert compareString ctor (validBits, wrapperKey) byCtor
                            nextByWrapper =
                              if eqString wrapperKey ""
                                then byWrapper
                                else M.insert compareString wrapperKey (ctor, validBits) byWrapper
                         in seq nextByCtor (seq nextByWrapper (nextByCtor, nextByWrapper, badCtors, badWrappers))

-- Build unit-level ConTable once from DataDecls + .mlfci frontendStrictFields,
-- keeping frontendNewtypes strictly separated from boxed strictWrappers and
-- rejecting any conflicting constructor/wrapper facts without leaving half-facts.
fromDeclarations ::
  [DataDecl] ->
  Map String (Int, Int) ->
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  ConstructorFieldFacts
fromDeclarations decls constructors strictRows newtypeRows =
  let (rawNtWrappers, rawNtCtors, badNtWrappers, badNtCtors) =
        L.foldlStrict (recordNewtypeRow constructors) (M.empty, S.empty, S.empty, S.empty) newtypeRows
      ntCtors =
        L.foldlStrict
          (\acc c -> if S.member compareString c badNtCtors then acc else let next = S.insert compareString c acc in seq next next)
          S.empty
          (S.toList rawNtCtors)
      ntWrappers =
        L.foldlStrict
          ( \acc (k, c) ->
              if S.member compareString k badNtWrappers || S.member compareString c badNtCtors
                then acc
                else let next = M.insert compareString k c acc in seq next next
          )
          M.empty
          (M.toList rawNtWrappers)
      (rawByCtor, rawByWrapper, badCtors, badWrappers) =
        L.foldlStrict
          (recordStrictRow constructors ntWrappers ntCtors)
          (M.empty, M.empty, badNtCtors, badNtWrappers)
          strictRows
      cleanByCtor =
        L.foldlStrict
          ( \acc (c, (bs, wk)) ->
              if S.member compareString c badCtors
                || S.member compareString c ntCtors
                || (L.not (eqString wk "") && (S.member compareString wk badWrappers || M.member compareString wk ntWrappers))
                then acc
                else let next = M.insert compareString c bs acc in seq next next
          )
          M.empty
          (M.toList rawByCtor)
      cleanByWrapper =
        L.foldlStrict
          ( \acc (k, entry@(c, _)) ->
              if S.member compareString k badWrappers
                || S.member compareString c badCtors
                || S.member compareString c ntCtors
                || M.member compareString k ntWrappers
                || L.not (M.member compareString c cleanByCtor)
                then acc
                else let next = M.insert compareString k entry acc in seq next next
          )
          M.empty
          (M.toList rawByWrapper)
   in seq
        cleanByCtor
        ( seq
            cleanByWrapper
            (ConstructorFieldFacts (IR.buildConTable decls cleanByCtor cleanByWrapper) cleanByCtor ntWrappers ntCtors)
        )

fromFrontendMetadata ::
  Map String (Int, Int) ->
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  ConstructorFieldFacts
fromFrontendMetadata = fromDeclarations []

-- Merge whole-program inferred strictness facts with frontend ConTable
-- (strictly strengthening strictBits while preserving DataDecl fieldReps,
-- keeping declaredStrict immutable, and keeping erased newtype constructors separated).
mergeFacts ::
  Map String (Int, Int) ->
  ConstructorFieldFacts ->
  Map String [Bool] ->
  ConstructorFieldFacts
mergeFacts constructors (ConstructorFieldFacts tbl declStrict ntWrappers ntCtors) inferred =
  let validInferred =
        L.foldlStrict
          ( \acc (ctor, bits) ->
              if S.member compareString ctor ntCtors
                then acc
                else case validateBits constructors ctor bits of
                  Nothing -> acc
                  Just validBits ->
                    let next = M.insert compareString ctor validBits acc in seq next next
          )
          M.empty
          (M.toList inferred)
   in ConstructorFieldFacts (IR.mergeConTableStrict validInferred tbl) declStrict ntWrappers ntCtors

intersectFacts :: ConstructorFieldFacts -> ConstructorFieldFacts -> ConstructorFieldFacts
intersectFacts
  (ConstructorFieldFacts (IR.ConTable leftInfos leftWrappers) leftDecl leftNtWrappers leftNtCtors)
  (ConstructorFieldFacts (IR.ConTable rightInfos rightWrappers) rightDecl rightNtWrappers rightNtCtors) =
    let interInfos =
          L.foldlStrict
            ( \acc (ctor, IR.ConInfo a1 b1 r1) ->
                case M.lookup compareString ctor rightInfos of
                  Just (IR.ConInfo a2 b2 r2) ->
                    if a1 == a2
                      then
                        let interBits = L.zipWith (&&) b1 b2
                            interReps = L.zipWith (\x y -> if IR.eqRuntimeRep x y then x else IR.RepPtr) r1 r2
                            next = M.insert compareString ctor (IR.ConInfo a1 interBits interReps) acc
                         in seq next next
                      else acc
                  Nothing -> acc
            )
            M.empty
            (M.toList leftInfos)
        interDecl =
          L.foldlStrict
            ( \acc (ctor, b1) ->
                case M.lookup compareString ctor rightDecl of
                  Just b2 ->
                    if L.length b1 == L.length b2
                      then
                        let interBits = L.zipWith (&&) b1 b2
                         in if hasAnyTrue interBits
                              then let next = M.insert compareString ctor interBits acc in seq next next
                              else acc
                      else acc
                  Nothing -> acc
            )
            M.empty
            (M.toList leftDecl)
        interWrappers =
          L.foldlStrict
            ( \acc (key, entry@(c1, b1)) ->
                case M.lookup compareString key rightWrappers of
                  Just (c2, b2) ->
                    if eqString c1 c2 && eqBoolList b1 b2
                      then let next = M.insert compareString key entry acc in seq next next
                      else acc
                  Nothing -> acc
            )
            M.empty
            (M.toList leftWrappers)
        interNtWrappers =
          L.foldlStrict
            ( \acc (key, c1) ->
                case M.lookup compareString key rightNtWrappers of
                  Just c2 ->
                    if eqString c1 c2
                      then let next = M.insert compareString key c1 acc in seq next next
                      else acc
                  Nothing -> acc
            )
            M.empty
            (M.toList leftNtWrappers)
        interNtCtors =
          S.fromList
            compareString
            (L.filter (\c -> S.member compareString c rightNtCtors) (S.toList leftNtCtors))
     in ConstructorFieldFacts (IR.ConTable interInfos interWrappers) interDecl interNtWrappers interNtCtors

isFieldStrict :: ConstructorFieldFacts -> String -> Int -> Bool
isFieldStrict (ConstructorFieldFacts tbl _ _ _) ctor idx = IR.conFieldStrict tbl ctor idx

hasStrictField :: ConstructorFieldFacts -> String -> Bool
hasStrictField facts ctor = L.any (\b -> b) (constructorStrictBits facts ctor)

fieldRep :: ConstructorFieldFacts -> String -> Int -> IR.RuntimeRep
fieldRep (ConstructorFieldFacts tbl _ _ _) ctor idx = IR.conFieldRep tbl ctor idx

constructorStrictBits :: ConstructorFieldFacts -> String -> [Bool]
constructorStrictBits (ConstructorFieldFacts tbl _ _ _) ctor =
  case IR.lookupConInfo tbl ctor of
    Nothing -> []
    Just info -> IR.conInfoStrictBits info

declaredStrictBits :: ConstructorFieldFacts -> String -> [Bool]
declaredStrictBits (ConstructorFieldFacts _ declStrict _ _) ctor =
  M.findWithDefault compareString [] ctor declStrict

isFieldDeclaredStrict :: ConstructorFieldFacts -> String -> Int -> Bool
isFieldDeclaredStrict facts ctor idx =
  if idx < 0
    then False
    else case L.at idx (declaredStrictBits facts ctor) of
      Just b -> b
      Nothing -> False

declaredFactMap :: ConstructorFieldFacts -> Map String [Bool]
declaredFactMap (ConstructorFieldFacts _ declStrict _ _) = declStrict

lookupWrapper :: ConstructorFieldFacts -> String -> Maybe (String, [Bool])
lookupWrapper (ConstructorFieldFacts tbl _ _ _) key = IR.lookupConWrapper tbl key

isNewtypeCtor :: ConstructorFieldFacts -> String -> Bool
isNewtypeCtor (ConstructorFieldFacts _ _ _ ntCtors) ctor =
  S.member compareString ctor ntCtors

lookupNewtypeWrapper :: ConstructorFieldFacts -> String -> Maybe String
lookupNewtypeWrapper (ConstructorFieldFacts _ _ ntWrappers _) key =
  M.lookup compareString key ntWrappers

erasedNewtypeCtors :: ConstructorFieldFacts -> Set String
erasedNewtypeCtors (ConstructorFieldFacts _ _ _ ntCtors) = ntCtors

nullNewtypes :: ConstructorFieldFacts -> Bool
nullNewtypes (ConstructorFieldFacts _ _ ntWrappers ntCtors) =
  M.null ntWrappers && S.null ntCtors

resolveNewtypeWrapperIds :: ConstructorFieldFacts -> [(String, Int)] -> IntSet
resolveNewtypeWrapperIds facts keyIds =
  if nullNewtypes facts
    then IS.empty
    else
      L.foldlStrict
        ( \acc (key, nid) ->
            case lookupNewtypeWrapper facts key of
              Nothing -> acc
              Just _ ->
                let next = IS.insert nid acc in seq next next
        )
        IS.empty
        keyIds

resolveWrapperIds :: ConstructorFieldFacts -> [(String, Int)] -> IntMap (String, [Bool])
resolveWrapperIds facts keyIds =
  L.foldlStrict
    ( \acc (key, nid) ->
        case lookupWrapper facts key of
          Nothing -> acc
          Just entry ->
            let next = IM.insert nid entry acc in seq next next
    )
    IM.empty
    keyIds

remapWrapperIds :: IntMap Int -> IntMap (String, [Bool]) -> IntMap (String, [Bool])
remapWrapperIds (IntMap tree) oldWrappers =
  if IM.null oldWrappers
    then IM.empty
    else
      let walk acc node =
            seq
              acc
              ( case node of
                  IntMapNil -> acc
                  IntMapTip newId oldId ->
                    case IM.lookup oldId oldWrappers of
                      Nothing -> acc
                      Just entry ->
                        let next = IM.insert newId entry acc in seq next next
                  IntMapBin _ _ left right ->
                    let acc1 = walk acc left in seq acc1 (walk acc1 right)
              )
       in walk IM.empty tree

-- Verify that a CoreExpr RHS has the exact canonical strict-wrapper form
-- emitted by buildModuleWrappers: `\p0 .. p_{n-1} -> seq p_{i1} (... (C p0 .. p_{n-1}))`
-- with distinct parameters, exact left-to-right strict `seq` order, and exact constructor slots.
matchesStrictWrapperRhs :: String -> [Bool] -> IR.CoreExpr -> Bool
matchesStrictWrapperRhs expectedCtor bits rhs =
  let peelLams n seen revParams expr =
        seq
          n
          ( seq
              seen
              ( seq
                  revParams
                  ( if n <= 0
                      then Just (L.reverse revParams, expr)
                      else case expr of
                        IR.CLam p _ body ->
                          let pid = IR.xNameId p
                           in if IS.member pid seen
                                then Nothing
                                else
                                  let nextN = n - 1
                                      nextSeen = IS.insert pid seen
                                      nextParams = p : revParams
                                   in seq nextN (seq nextSeen (seq nextParams (peelLams nextN nextSeen nextParams body)))
                        _ -> Nothing
                  )
              )
          )
      extractSeq expr =
        case IR.isSeqCore expr of
          Just pair -> Just pair
          Nothing ->
            case expr of
              IR.CApp (IR.CApp (IR.CPrim PSeq) first) second -> Just (first, second)
              _ -> Nothing
      peelSeqs expectedStrict expr =
        case expectedStrict of
          [] -> Just expr
          p : rest ->
            case extractSeq expr of
              Just (IR.CVar v, next) ->
                if IR.eqXName p v then peelSeqs rest next else Nothing
              _ -> Nothing
      matchArgs ps as =
        case (ps, as) of
          ([], []) -> True
          (p : pr, IR.CVar v : ar) ->
            if IR.eqXName p v then matchArgs pr ar else False
          _ -> False
      filterStrict rev ps bs =
        seq
          rev
          ( case (ps, bs) of
              (p : pr, b : br) ->
                let nextRev = if b then p : rev else rev
                 in seq nextRev (filterStrict nextRev pr br)
              _ -> L.reverse rev
          )
   in if L.null bits || L.not (hasAnyTrue bits)
        then False
        else case peelLams (L.length bits) IS.empty [] rhs of
          Nothing -> False
          Just (params, afterLams) ->
            let strictParams = filterStrict [] params bits
             in case peelSeqs strictParams afterLams of
                  Nothing -> False
                  Just body ->
                    case IR.applications body of
                      (IR.CCon ctor, args) -> eqString ctor expectedCtor && matchArgs params args
                      _ -> False

-- Validate frontend-declared strict facts against THIS linked CoreExpr's
-- pre-optimization outer CLet/CLetRec spine (O(1) stack). Every declared
-- strict constructor must be proven by a unique, non-empty wrapper binding
-- on the pre-optimization spine whose RHS matches `matchesStrictWrapperRhs`.
-- Any contradicted, duplicated, misbound, or unproven constructor is purged
-- completely from effective strict bits, declaredStrict, and wrapperMap so
-- zero half-facts survive (while preserving DataDecl fieldReps and newtypes).
validateStrictSpine ::
  ConstructorFieldFacts ->
  IR.CoreExpr ->
  (ConstructorFieldFacts, IntMap (String, [Bool]))
validateStrictSpine facts@(ConstructorFieldFacts (IR.ConTable infos wrappers) declStrict ntWrappers ntCtors) root =
  if M.null declStrict && M.null wrappers
    then (facts, IM.empty)
    else
      let inspectOne (acc, seenIds, dupIds, seenHints, dupHints) (XName nid hint, _, rhs) =
            let nextSeenIds = IS.insert nid seenIds
                nextDupIds = if IS.member nid seenIds then IS.insert nid dupIds else dupIds
             in seq
                  nextSeenIds
                  ( seq
                      nextDupIds
                      ( case M.lookup compareString hint wrappers of
                          Nothing -> (acc, nextSeenIds, nextDupIds, seenHints, dupHints)
                          Just entry@(ctor, bits) ->
                            let nextDupHints =
                                  if M.member compareString hint seenHints
                                    then S.insert compareString hint dupHints
                                    else dupHints
                                nextSeenHints = M.insert compareString hint nid seenHints
                                nextAcc =
                                  if matchesStrictWrapperKey ctor hint && matchesStrictWrapperRhs ctor bits rhs
                                    then IM.insert nid (hint, entry) acc
                                    else acc
                             in seq
                                  nextDupHints
                                  (seq nextSeenHints (seq nextAcc (nextAcc, nextSeenIds, nextDupIds, nextSeenHints, nextDupHints)))
                      )
                  )
          walk st term =
            case term of
              IR.CLet n rep rhs body ->
                let st' = inspectOne st (n, rep, rhs) in seq st' (walk st' body)
              IR.CLetRec defs body ->
                let st' = L.foldlStrict inspectOne st defs in seq st' (walk st' body)
              _ -> st
          (raw, _, dupIds, _, dupHints) =
            walk (IM.empty, IS.empty, IS.empty, M.empty, S.empty) root
          (validWrappers, validCtors, validWrapperKeys) =
            L.foldlStrict
              ( \(wAcc, cAcc, kAcc) (nid, (hint, entry@(ctor, _))) ->
                  if IS.member nid dupIds || S.member compareString hint dupHints
                    then (wAcc, cAcc, kAcc)
                    else
                      let nextW = IM.insert nid entry wAcc
                          nextC = S.insert compareString ctor cAcc
                          nextK = S.insert compareString hint kAcc
                       in seq nextW (seq nextC (seq nextK (nextW, nextC, nextK)))
              )
              (IM.empty, S.empty, S.empty)
              (IM.toList raw)
          allProven =
            M.size declStrict
              == S.size validCtors
              && M.size wrappers
              == S.size validWrapperKeys
       in if allProven
            then (facts, validWrappers)
            else
              let cleanDecl =
                    L.foldlStrict
                      ( \acc (c, bs) ->
                          if S.member compareString c validCtors
                            then let next = M.insert compareString c bs acc in seq next next
                            else acc
                      )
                      M.empty
                      (M.toList declStrict)
                  cleanWrappers =
                    L.foldlStrict
                      ( \acc (k, entry@(c, _)) ->
                          if S.member compareString k validWrapperKeys && S.member compareString c validCtors
                            then let next = M.insert compareString k entry acc in seq next next
                            else acc
                      )
                      M.empty
                      (M.toList wrappers)
                  replicateFalse n =
                    let go acc k =
                          seq
                            acc
                            ( seq
                                k
                                ( if k <= 0
                                    then acc
                                    else let next = False : acc in seq next (go next (k - 1))
                                )
                            )
                     in go [] n
                  cleanInfos =
                    L.foldlStrict
                      ( \acc (c, info@(IR.ConInfo arity bits reps)) ->
                          let nextInfo =
                                if hasAnyTrue bits && L.not (S.member compareString c validCtors)
                                  then IR.ConInfo arity (replicateFalse arity) reps
                                  else info
                              next = M.insert compareString c nextInfo acc
                           in seq next next
                      )
                      M.empty
                      (M.toList infos)
               in seq
                    cleanDecl
                    ( seq
                        cleanWrappers
                        ( seq
                            cleanInfos
                            (ConstructorFieldFacts (IR.ConTable cleanInfos cleanWrappers) cleanDecl ntWrappers ntCtors, validWrappers)
                        )
                    )

-- Resolve strict-wrapper binder IDs strictly from THIS linked CoreExpr's
-- top-level CLet/CLetRec spine (O(1) stack). Requires both exact canonical
-- wrapper-key spelling (unique on the spine) and exact `matchesStrictWrapperRhs`.
resolveStrictWrappersSpine :: ConstructorFieldFacts -> IR.CoreExpr -> IntMap (String, [Bool])
resolveStrictWrappersSpine facts root = L.snd (validateStrictSpine facts root)

-- Re-verify tracked wrapper binder IDs against the surviving outer spine after
-- Optimize / StrictWrappers / compactStaticRecursion (O(1) stack). Drops dead,
-- duplicated, or erased wrappers (e.g. unary `!` constructors erased by StrictWrappers).
verifyStrictWrappersSpine :: IntMap (String, [Bool]) -> IR.CoreExpr -> IntMap (String, [Bool])
verifyStrictWrappersSpine candidates root =
  if IM.null candidates
    then IM.empty
    else
      let inspectOne (acc, seenIds, dupIds) (XName nid _, _, rhs) =
            let nextSeenIds = IS.insert nid seenIds
                nextDupIds = if IS.member nid seenIds then IS.insert nid dupIds else dupIds
             in seq
                  nextSeenIds
                  ( seq
                      nextDupIds
                      ( case IM.lookup nid candidates of
                          Nothing -> (acc, nextSeenIds, nextDupIds)
                          Just entry@(ctor, bits) ->
                            if matchesStrictWrapperRhs ctor bits rhs
                              then let nextAcc = IM.insert nid entry acc in seq nextAcc (nextAcc, nextSeenIds, nextDupIds)
                              else (acc, nextSeenIds, nextDupIds)
                      )
                  )
          walk st term =
            case term of
              IR.CLet n rep rhs body ->
                let st' = inspectOne st (n, rep, rhs) in seq st' (walk st' body)
              IR.CLetRec defs body ->
                let st' = L.foldlStrict inspectOne st defs in seq st' (walk st' body)
              _ -> st
          (raw, _, dupIds) = walk (IM.empty, IS.empty, IS.empty) root
       in if IS.null dupIds
            then raw
            else
              L.foldlStrict
                ( \m (nid, entry) ->
                    if IS.member nid dupIds then m else let next = IM.insert nid entry m in seq next next
                )
                IM.empty
                (IM.toList raw)

factMap :: ConstructorFieldFacts -> Map String [Bool]
factMap (ConstructorFieldFacts tbl _ _ _) =
  M.map IR.conInfoStrictBits (IR.conTableInfos tbl)

wrapperMap :: ConstructorFieldFacts -> Map String (String, [Bool])
wrapperMap (ConstructorFieldFacts tbl _ _ _) = IR.conTableWrappers tbl
