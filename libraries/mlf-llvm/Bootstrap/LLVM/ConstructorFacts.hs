-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.ConstructorFacts
  (ConstructorFieldFacts, emptyFacts, nullFacts, factMap,
   fromFrontendMetadata, fromStrictMap, mergeFacts, intersectFacts,
   fieldFlags, isFieldStrict, hasStrictField) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;

  -- Single source of truth for proven stored canonical-WHNF constructor fields.
  -- Facts come from two independently sound sources:
  --   1. Cross-crate frontend strict-field (!T) and newtype wrappers recorded
  --      in .mlfci (frontendStrictFields / frontendNewtypes), paired with
  --      canonical-WHNF enforcement at PSeq / constructFields.
  --   2. Closed-world all-site StrictFields.infer proofs on whole programs.
  data ConstructorFieldFacts = ConstructorFieldFacts (Map String ([] Bool));

  emptyFacts :: ConstructorFieldFacts;
  emptyFacts = ConstructorFieldFacts M.empty;

  nullFacts :: ConstructorFieldFacts -> Bool;
  nullFacts (ConstructorFieldFacts facts) = M.null facts;

  factMap :: ConstructorFieldFacts -> Map String ([] Bool);
  factMap (ConstructorFieldFacts facts) = facts;

  meetFlags :: [] Bool -> [] Bool -> [] Bool;
  meetFlags xs ys =
    case xs of {
      [] -> [];
      (:) x xrest ->
        case ys of {
          [] -> [];
          (:) y yrest -> (:) (x && y) (meetFlags xrest yrest)
        }
    };

  joinFlags :: [] Bool -> [] Bool -> [] Bool;
  joinFlags xs ys =
    case xs of {
      [] -> [];
      (:) x xrest ->
        case ys of {
          [] -> [];
          (:) y yrest -> (:) (x || y) (joinFlags xrest yrest)
        }
    };

  anyTrue :: [] Bool -> Bool;
  anyTrue flags =
    case flags of {
      [] -> False;
      (:) flag rest -> if flag then True else anyTrue rest
    };

  validForConstructor :: Map String ((,) Int Int) -> String -> [] Bool -> Bool;
  validForConstructor constructors ctor flags =
    case M.lookup compareString ctor constructors of {
      Nothing -> False;
      Just ((,) _ arity) -> L.length flags == arity && arity > 0
    };

  insertValidatedMeet :: Map String ((,) Int Int) -> Map String ([] Bool) ->
                         String -> [] Bool -> Map String ([] Bool);
  insertValidatedMeet constructors acc ctor flags =
    if validForConstructor constructors ctor flags && anyTrue flags
    then let {
      next = M.insertWith compareString meetFlags ctor flags acc
    } in seq next next
    else acc;

  insertValidatedJoin :: Map String ((,) Int Int) -> Map String ([] Bool) ->
                         String -> [] Bool -> Map String ([] Bool);
  insertValidatedJoin constructors acc ctor flags =
    if validForConstructor constructors ctor flags && anyTrue flags
    then let {
      next = M.insertWith compareString joinFlags ctor flags acc
    } in seq next next
    else acc;

  -- Build validated cross-crate facts from .mlfci FrontendMetadata rows.
  -- Duplicate entries for the same constructor meet conservatively (&&).
  fromFrontendMetadata :: Map String ((,) Int Int) ->
                          [] ((,,) String ([] Bool) String) ->
                          [] ((,,) String String String) ->
                          ConstructorFieldFacts;
  fromFrontendMetadata constructors strictRows newtypeRows =
    let {
      withStricts =
        L.foldlStrict
          (\acc ((,,) ctor bits _) -> insertValidatedMeet constructors acc ctor bits)
          M.empty
          strictRows;
      withNewtypes =
        L.foldlStrict
          (\acc ((,,) _ ctor _) -> insertValidatedMeet constructors acc ctor ((:) True []))
          withStricts
          newtypeRows
    } in seq withNewtypes (ConstructorFieldFacts withNewtypes);

  fromStrictMap :: Map String ((,) Int Int) -> Map String ([] Bool) -> ConstructorFieldFacts;
  fromStrictMap constructors raw =
    let {
      validated =
        M.foldlWithKeyStrict
          (\acc ctor flags -> insertValidatedMeet constructors acc ctor flags)
          M.empty
          raw
    } in seq validated (ConstructorFieldFacts validated);

  -- Combine frontend-certified strict fields with closed-world StrictFields
  -- inference. Either proof independently guarantees canonical WHNF storage,
  -- so fields combine by disjunction (||) after arity validation.
  mergeFacts :: Map String ((,) Int Int) ->
                ConstructorFieldFacts ->
                Map String ([] Bool) ->
                ConstructorFieldFacts;
  mergeFacts constructors (ConstructorFieldFacts base) inferred =
    let {
      combined =
        M.foldlWithKeyStrict
          (\acc ctor flags -> insertValidatedJoin constructors acc ctor flags)
          base
          inferred
    } in seq combined (ConstructorFieldFacts combined);

  -- Conservative intersection (&&) of two fact tables.
  intersectFacts :: ConstructorFieldFacts -> ConstructorFieldFacts -> ConstructorFieldFacts;
  intersectFacts (ConstructorFieldFacts left) (ConstructorFieldFacts right) =
    let {
      common =
        M.foldlWithKeyStrict
          (\acc ctor lflags ->
             case M.lookup compareString ctor right of {
               Nothing -> acc;
               Just rflags ->
                 let {
                   merged = meetFlags lflags rflags
                 } in
                 if anyTrue merged
                 then let { next = M.insert compareString ctor merged acc } in seq next next
                 else acc
             })
          M.empty
          left
    } in seq common (ConstructorFieldFacts common);

  fieldFlags :: ConstructorFieldFacts -> String -> [] Bool;
  fieldFlags (ConstructorFieldFacts facts) ctor =
    M.findWithDefault compareString [] ctor facts;

  isFieldStrict :: ConstructorFieldFacts -> String -> Int -> Bool;
  isFieldStrict facts ctor index =
    if index < 0
    then False
    else L.fromMaybe False (L.at index (fieldFlags facts ctor));

  hasStrictField :: ConstructorFieldFacts -> String -> Bool;
  hasStrictField facts ctor = anyTrue (fieldFlags facts ctor)
}
