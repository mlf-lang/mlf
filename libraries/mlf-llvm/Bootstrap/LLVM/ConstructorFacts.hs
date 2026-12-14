-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.ConstructorFacts
  (ConstructorFieldFacts, emptyFacts, fromDeclarations, fromFrontendMetadata,
   mergeFacts, intersectFacts, isFieldStrict, hasStrictField,
   constructorStrictBits, fieldRep, conTable,
   lookupWrapper, resolveWrapperIds, remapWrapperIds,
   factMap, wrapperMap) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.RuntimeIR as IR;

  -- Single Source of Truth (SSOT) for constructor field strictness, monomorphic
  -- field RuntimeReps, and exact frontend $strict$/$newtype$ wrapper keys,
  -- backed directly by unit-level read-only Bootstrap.RuntimeIR.ConTable.
  data ConstructorFieldFacts = ConstructorFieldFacts IR.ConTable;

  emptyFacts :: ConstructorFieldFacts;
  emptyFacts = ConstructorFieldFacts IR.emptyConTable;

  conTable :: ConstructorFieldFacts -> IR.ConTable;
  conTable (ConstructorFieldFacts tbl) = tbl;

  eqBoolList :: [] Bool -> [] Bool -> Bool;
  eqBoolList xs ys =
    case xs of {
      [] ->
        case ys of {
          [] -> True;
          _ -> False
        };
      (:) a ar ->
        case ys of {
          [] -> False;
          (:) b br -> (a == b) && eqBoolList ar br
        }
    };

  mergeStrictBits :: [] Bool -> [] Bool -> [] Bool;
  mergeStrictBits left right =
    if L.length left == L.length right
    then L.zipWith (||) left right
    else if L.null left then right else left;

  validateBits :: Map String ((,) Int Int) -> String -> [] Bool -> Maybe ([] Bool);
  validateBits constructors ctor bits =
    case M.lookup compareString ctor constructors of {
      Nothing -> Nothing;
      Just ((,) _ arity) ->
        if L.length bits == arity
        then Just bits
        else Nothing
    };

  recordStrictRow :: Map String ((,) Int Int) ->
                     (,) (Map String ([] Bool)) (Map String ((,) String ([] Bool))) ->
                     (,,) String ([] Bool) String ->
                     (,) (Map String ([] Bool)) (Map String ((,) String ([] Bool)));
  recordStrictRow constructors acc@((,) byCtor byWrapper) ((,,) ctor bits wrapperKey) =
    case validateBits constructors ctor bits of {
      Nothing -> acc;
      Just validBits ->
        let {
          nextByCtor =
            case M.lookup compareString ctor byCtor of {
              Nothing -> M.insert compareString ctor validBits byCtor;
              Just prev ->
                if eqBoolList prev validBits
                then byCtor
                else M.insert compareString ctor (L.zipWith (&&) prev validBits) byCtor
            };
          nextByWrapper =
            if eqString wrapperKey ""
            then byWrapper
            else M.insert compareString wrapperKey ((,) ctor validBits) byWrapper
        } in seq nextByCtor (seq nextByWrapper ((,) nextByCtor nextByWrapper))
    };

  recordNewtypeRow :: Map String ((,) Int Int) ->
                      (,) (Map String ([] Bool)) (Map String ((,) String ([] Bool))) ->
                      (,,) String String String ->
                      (,) (Map String ([] Bool)) (Map String ((,) String ([] Bool)));
  recordNewtypeRow constructors acc@((,) byCtor byWrapper) ((,,) _ ctor wrapperKey) =
    case M.lookup compareString ctor constructors of {
      Just ((,) _ 1) ->
        let {
          bits = (:) True [];
          nextByCtor = M.insertWith compareString mergeStrictBits ctor bits byCtor;
          nextByWrapper =
            if eqString wrapperKey ""
            then byWrapper
            else M.insert compareString wrapperKey ((,) ctor bits) byWrapper
        } in seq nextByCtor (seq nextByWrapper ((,) nextByCtor nextByWrapper));
      _ -> acc
    };

  -- Build unit-level ConTable once from DataDecls + .mlfci frontendStrictFields
  -- and frontendNewtypes metadata.
  fromDeclarations :: [] DataDecl ->
                      Map String ((,) Int Int) ->
                      [] ((,,) String ([] Bool) String) ->
                      [] ((,,) String String String) ->
                      ConstructorFieldFacts;
  fromDeclarations decls constructors strictRows newtypeRows =
    let {
      afterStrict =
        L.foldlStrict (recordStrictRow constructors) ((,) M.empty M.empty) strictRows;
      afterAll =
        L.foldlStrict (recordNewtypeRow constructors) afterStrict newtypeRows
    } in
    case afterAll of {
      (,) byCtor byWrapper ->
        ConstructorFieldFacts (IR.buildConTable decls byCtor byWrapper)
    };

  fromFrontendMetadata :: Map String ((,) Int Int) ->
                          [] ((,,) String ([] Bool) String) ->
                          [] ((,,) String String String) ->
                          ConstructorFieldFacts;
  fromFrontendMetadata = fromDeclarations [];

  -- Merge whole-program inferred strictness facts with frontend ConTable
  -- (strictly strengthening strictBits while preserving DataDecl fieldReps).
  mergeFacts :: Map String ((,) Int Int) ->
                ConstructorFieldFacts ->
                Map String ([] Bool) ->
                ConstructorFieldFacts;
  mergeFacts constructors (ConstructorFieldFacts tbl) inferred =
    let {
      validInferred =
        L.foldlStrict
          (\acc ((,) ctor bits) ->
             case validateBits constructors ctor bits of {
               Nothing -> acc;
               Just validBits ->
                 let { next = M.insert compareString ctor validBits acc } in seq next next
             })
          M.empty
          (M.toList inferred)
    } in ConstructorFieldFacts (IR.mergeConTableStrict validInferred tbl);

  intersectFacts :: ConstructorFieldFacts -> ConstructorFieldFacts -> ConstructorFieldFacts;
  intersectFacts (ConstructorFieldFacts (IR.ConTable leftInfos leftWrappers))
                 (ConstructorFieldFacts (IR.ConTable rightInfos rightWrappers)) =
    let {
      interInfos =
        L.foldlStrict
          (\acc ((,) ctor (IR.ConInfo a1 b1 r1)) ->
             case M.lookup compareString ctor rightInfos of {
               Just (IR.ConInfo a2 b2 r2) ->
                 if a1 == a2
                 then let {
                   interBits = L.zipWith (&&) b1 b2;
                   interReps = L.zipWith (\x y -> if IR.eqRuntimeRep x y then x else IR.RepPtr) r1 r2;
                   next = M.insert compareString ctor (IR.ConInfo a1 interBits interReps) acc
                 } in seq next next
                 else acc;
               Nothing -> acc
             })
          M.empty
          (M.toList leftInfos);
      interWrappers =
        L.foldlStrict
          (\acc ((,) key entry@((,) c1 b1)) ->
             case M.lookup compareString key rightWrappers of {
               Just ((,) c2 b2) ->
                 if eqString c1 c2 && eqBoolList b1 b2
                 then let { next = M.insert compareString key entry acc } in seq next next
                 else acc;
               Nothing -> acc
             })
          M.empty
          (M.toList leftWrappers)
    } in ConstructorFieldFacts (IR.ConTable interInfos interWrappers);

  isFieldStrict :: ConstructorFieldFacts -> String -> Int -> Bool;
  isFieldStrict (ConstructorFieldFacts tbl) ctor idx = IR.conFieldStrict tbl ctor idx;

  hasStrictField :: ConstructorFieldFacts -> String -> Bool;
  hasStrictField facts ctor = L.any (\b -> b) (constructorStrictBits facts ctor);

  fieldRep :: ConstructorFieldFacts -> String -> Int -> IR.RuntimeRep;
  fieldRep (ConstructorFieldFacts tbl) ctor idx = IR.conFieldRep tbl ctor idx;

  constructorStrictBits :: ConstructorFieldFacts -> String -> [] Bool;
  constructorStrictBits (ConstructorFieldFacts tbl) ctor =
    case IR.lookupConInfo tbl ctor of {
      Nothing -> [];
      Just info -> IR.conInfoStrictBits info
    };

  lookupWrapper :: ConstructorFieldFacts -> String -> Maybe ((,) String ([] Bool));
  lookupWrapper (ConstructorFieldFacts tbl) key = IR.lookupConWrapper tbl key;

  resolveWrapperIds :: ConstructorFieldFacts -> [] ((,) String Int) -> IntMap ((,) String ([] Bool));
  resolveWrapperIds facts keyIds =
    L.foldlStrict
      (\acc ((,) key nid) ->
         case lookupWrapper facts key of {
           Nothing -> acc;
           Just entry ->
             let { next = IM.insert nid entry acc } in seq next next
         })
      IM.empty
      keyIds;

  remapWrapperIds :: IntMap Int -> IntMap ((,) String ([] Bool)) -> IntMap ((,) String ([] Bool));
  remapWrapperIds (IntMap tree) oldWrappers =
    if IM.null oldWrappers
    then IM.empty
    else let {
      walk acc node =
        seq acc
          (case node of {
             IntMapNil -> acc;
             IntMapTip newId oldId ->
               case IM.lookup oldId oldWrappers of {
                 Nothing -> acc;
                 Just entry ->
                   let { next = IM.insert newId entry acc } in seq next next
               };
             IntMapBin _ _ left right ->
               let { acc1 = walk acc left } in seq acc1 (walk acc1 right)
           })
    } in walk IM.empty tree;

  factMap :: ConstructorFieldFacts -> Map String ([] Bool);
  factMap (ConstructorFieldFacts tbl) =
    M.map IR.conInfoStrictBits (IR.conTableInfos tbl);

  wrapperMap :: ConstructorFieldFacts -> Map String ((,) String ([] Bool));
  wrapperMap (ConstructorFieldFacts tbl) = IR.conTableWrappers tbl
}
