-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.ConstructorFacts
  (ConstructorFieldFacts, emptyFacts, nullFacts, factMap, wrapperMap,
   fromFrontendMetadata, fromStrictMap, mergeFacts, intersectFacts,
   fieldFlags, isFieldStrict, hasStrictField,
   lookupWrapper, resolveWrapperIds, remapWrapperIds) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;

  -- Single source of truth for proven stored canonical-WHNF constructor fields
  -- and exact frontend strict-wrapper identities (zero "$strict$" prefix heuristics).
  -- Facts come from two independently sound sources:
  --   1. Cross-crate frontend strict-field (!T) and newtype wrappers recorded
  --      in .mlfci (frontendStrictFields / frontendNewtypes), paired with
  --      canonical-WHNF enforcement at PSeq / Core.isSeqCase / constructFields.
  --   2. Closed-world all-site StrictFields.infer proofs on whole programs.
  data ConstructorFieldFacts =
    ConstructorFieldFacts (Map String ([] Bool)) (Map String ((,) String ([] Bool)));

  emptyFacts :: ConstructorFieldFacts;
  emptyFacts = ConstructorFieldFacts M.empty M.empty;

  nullFacts :: ConstructorFieldFacts -> Bool;
  nullFacts (ConstructorFieldFacts facts wrappers) = M.null facts && M.null wrappers;

  factMap :: ConstructorFieldFacts -> Map String ([] Bool);
  factMap (ConstructorFieldFacts facts _) = facts;

  wrapperMap :: ConstructorFieldFacts -> Map String ((,) String ([] Bool));
  wrapperMap (ConstructorFieldFacts _ wrappers) = wrappers;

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

  insertWrapperMeet :: Map String ((,) Int Int) ->
                       Map String ((,) String ([] Bool)) ->
                       String -> String -> [] Bool ->
                       Map String ((,) String ([] Bool));
  insertWrapperMeet constructors acc wrapper ctor flags =
    if stringLength wrapper > 0 && validForConstructor constructors ctor flags && anyTrue flags
    then case M.lookup compareString wrapper acc of {
      Nothing ->
        let { next = M.insert compareString wrapper ((,) ctor flags) acc } in seq next next;
      Just ((,) prevCtor prevFlags) ->
        if eqString prevCtor ctor
        then let {
          merged = meetFlags prevFlags flags
        } in if anyTrue merged
          then let { next = M.insert compareString wrapper ((,) ctor merged) acc } in seq next next
          else M.delete compareString wrapper acc
        else M.delete compareString wrapper acc
    }
    else acc;

  -- Build validated cross-crate facts and exact wrapper lookup table from
  -- .mlfci FrontendMetadata rows (zero "$strict$" string-prefix heuristics).
  -- Duplicate entries for the same constructor meet conservatively (&&).
  fromFrontendMetadata :: Map String ((,) Int Int) ->
                          [] ((,,) String ([] Bool) String) ->
                          [] ((,,) String String String) ->
                          ConstructorFieldFacts;
  fromFrontendMetadata constructors strictRows newtypeRows =
    let {
      withStricts =
        L.foldlStrict
          (\((,) fs ws) ((,,) ctor bits wrapper) ->
             let {
               fs' = insertValidatedMeet constructors fs ctor bits;
               ws' = insertWrapperMeet constructors ws wrapper ctor bits
             } in seq fs' (seq ws' ((,) fs' ws')))
          ((,) M.empty M.empty)
          strictRows;
      withNewtypes =
        L.foldlStrict
          (\((,) fs ws) ((,,) _ ctor wrapper) ->
             let {
               oneStrict = (:) True [];
               fs' = insertValidatedMeet constructors fs ctor oneStrict;
               ws' = insertWrapperMeet constructors ws wrapper ctor oneStrict
             } in seq fs' (seq ws' ((,) fs' ws')))
          withStricts
          newtypeRows
    } in case withNewtypes of {
      (,) fs ws -> ConstructorFieldFacts fs ws
    };

  fromStrictMap :: Map String ((,) Int Int) -> Map String ([] Bool) -> ConstructorFieldFacts;
  fromStrictMap constructors raw =
    let {
      validated =
        M.foldlWithKeyStrict
          (\acc ctor flags -> insertValidatedMeet constructors acc ctor flags)
          M.empty
          raw
    } in seq validated (ConstructorFieldFacts validated M.empty);

  -- Combine frontend-certified strict fields with closed-world StrictFields
  -- inference. Either proof independently guarantees canonical WHNF storage,
  -- so fields combine by disjunction (||) after arity validation.
  mergeFacts :: Map String ((,) Int Int) ->
                ConstructorFieldFacts ->
                Map String ([] Bool) ->
                ConstructorFieldFacts;
  mergeFacts constructors (ConstructorFieldFacts base wrappers) inferred =
    let {
      combined =
        M.foldlWithKeyStrict
          (\acc ctor flags -> insertValidatedJoin constructors acc ctor flags)
          base
          inferred
    } in seq combined (ConstructorFieldFacts combined wrappers);

  -- Conservative intersection (&&) of two fact tables.
  intersectFacts :: ConstructorFieldFacts -> ConstructorFieldFacts -> ConstructorFieldFacts;
  intersectFacts (ConstructorFieldFacts left lWrappers) (ConstructorFieldFacts right rWrappers) =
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
          left;
      commonWrappers =
        M.foldlWithKeyStrict
          (\acc wrapper ((,) lCtor lFlags) ->
             case M.lookup compareString wrapper rWrappers of {
               Nothing -> acc;
               Just ((,) rCtor rFlags) ->
                 if eqString lCtor rCtor
                 then let { merged = meetFlags lFlags rFlags } in
                   if anyTrue merged
                   then let { next = M.insert compareString wrapper ((,) lCtor merged) acc } in seq next next
                   else acc
                 else acc
             })
          M.empty
          lWrappers
    } in seq common (seq commonWrappers (ConstructorFieldFacts common commonWrappers));

  fieldFlags :: ConstructorFieldFacts -> String -> [] Bool;
  fieldFlags (ConstructorFieldFacts facts _) ctor =
    M.findWithDefault compareString [] ctor facts;

  isFieldStrict :: ConstructorFieldFacts -> String -> Int -> Bool;
  isFieldStrict facts ctor index =
    if index < 0
    then False
    else L.fromMaybe False (L.at index (fieldFlags facts ctor));

  hasStrictField :: ConstructorFieldFacts -> String -> Bool;
  hasStrictField facts ctor = anyTrue (fieldFlags facts ctor);

  -- Exact table lookup by .mlfci wrapperName (no "$strict$" prefix matching).
  lookupWrapper :: ConstructorFieldFacts -> String -> Maybe ((,) String ([] Bool));
  lookupWrapper (ConstructorFieldFacts _ wrappers) wrapperName =
    M.lookup compareString wrapperName wrappers;

  -- Resolve exact (symbolKey, binderId) pairs from NativeCrate / Library symbol
  -- tables into IntMap (ctorName, strictBits).
  resolveWrapperIds :: ConstructorFieldFacts -> [] ((,) String Int) -> IntMap ((,) String ([] Bool));
  resolveWrapperIds facts pairs =
    L.foldlStrict
      (\acc ((,) key bid) ->
         case lookupWrapper facts key of {
           Nothing -> acc;
           Just entry ->
             let { next = IM.insert bid entry acc } in seq next next
         })
      IM.empty
      pairs;

  -- Remap wrapperIds across Optimize.hs copyInt renumbering (keyed by newId -> oldId,
  -- matching ScalarHint.remapHints so cloned binders preserve exact wrapper identity).
  remapWrapperIds :: IntMap Int -> IntMap ((,) String ([] Bool)) -> IntMap ((,) String ([] Bool));
  remapWrapperIds (IntMap tree) wrappers =
    if IM.null wrappers
    then IM.empty
    else let {
      walk acc node =
        seq acc
          (case node of {
            IntMapNil -> acc;
            IntMapTip newId oldId ->
              case IM.lookup oldId wrappers of {
                Nothing -> acc;
                Just entry ->
                  let { inserted = IM.insert newId entry acc } in seq inserted inserted
              };
            IntMapBin _ _ left right ->
              let { acc1 = walk acc left } in seq acc1 (walk acc1 right)
          })
    } in walk IM.empty tree
}
