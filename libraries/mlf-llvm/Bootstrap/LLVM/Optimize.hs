-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.Optimize where {
  import MLF.Primitive;
  import qualified Bootstrap.LLVM.RecursiveArguments as Recursive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.X.Syntax as X;
  import qualified Bootstrap.Primitive as P;
  -- Fresh copies preserve global binder identity uniqueness when rewriting.
  data Fresh a = Fresh (Int -> (,) a Int);
  runFresh :: forall a. Fresh a -> Int -> (,) a Int;
  runFresh (Fresh f) seed = f seed;
  freshPure :: forall a. a -> Fresh a;
  freshPure value = Fresh (\seed -> (,) value seed);
  freshBind :: forall a b. Fresh a -> (a -> Fresh b) -> Fresh b;
  freshBind action next =
    Fresh
      (\seed ->
         case runFresh action seed of {
           (,) value after -> runFresh (next value) after
         });
  instance Functor Fresh where {
    fmap function action = freshBind action (\value -> freshPure (function value))
  };
  instance Applicative Fresh where {
    pure = freshPure;
    (<*>) action argument =
      freshBind action (\function -> freshBind argument (\value -> freshPure (function value)))
  };
  instance Monad Fresh where {
    (>>=) = freshBind
  };
  freshName :: Fresh XName;
  freshName = Fresh (\seed -> (,) (XName seed "native") (L.advanceIdentity seed 1));
  nameId :: XName -> Int;
  nameId (XName n hint) = n;
  compareName :: XName -> XName -> Int;
  compareName a b =
    if (nameId a < nameId b) then (0 - 1) else if (nameId a == nameId b) then 0 else 1;
  eqName :: XName -> XName -> Bool;
  eqName a b = (nameId a == nameId b);
  free :: XErased -> Set XName;
  free expression = case expression of {
    XEApp _ _ -> S.fromDistinctAscList (IM.elems (applicationFree IS.empty IM.empty expression));
    _ -> freeWith free expression
  };
  -- Accumulate one representative per free identity across an application.
  -- Visit the left operand first, matching the left-biased union of free sets.
  data FreeNameInput = FreeNameBase (IntMap XName) | FreeNameTerm IntSet XErased FreeNameInput;
  data FreeNameFrame = AdmitFreeName XName | MoreFreeBindings IntSet ([] ((,) XName XErased)) |
    MoreFreeBranches IntSet ([] XErasedAlternative);
  applicationFree :: IntSet -> IntMap XName -> XErased -> IntMap XName;
  applicationFree bound found expression = let {
    -- The right operand inspects its expression and scope before it asks
    -- for the map from the left. Replay insertions from left to right so
    -- duplicate identities keep the caller's earliest representative.
    visit input pending = case input of {
      FreeNameBase names -> resume names pending;
      FreeNameTerm scope term prior -> case term of {
        XEVar n -> if IS.member (nameId n) scope then visit prior pending
          else visit prior ((:) (AdmitFreeName n) pending);
        XEApp f a -> visit (FreeNameTerm scope a (FreeNameTerm scope f prior)) pending;
        XEAbs n body -> visit (FreeNameTerm (IS.insert (nameId n) scope) body prior) pending;
        XELet n rhs body -> visit (FreeNameTerm (IS.insert (nameId n) scope) body
          (FreeNameTerm scope rhs prior)) pending;
        XELetRec ds body -> let {
          inside = L.foldlStrict (\acc binding -> IS.insert (nameId (L.fst binding)) acc) scope ds
        } in bindings inside ds (FreeNameTerm inside body prior) pending;
        XECase subject alternatives -> branches scope alternatives (FreeNameTerm scope subject prior) pending;
        _ -> visit prior pending
      }
    };
    resume names pending = case pending of {
      [] -> names;
      (:) frame rest -> case frame of {
        AdmitFreeName n -> let { key = nameId n } in if IM.member key names then resume names rest
          else resume (IM.insert key n names) rest;
        MoreFreeBindings scope ds -> seq names (bindings scope ds (FreeNameBase names) rest);
        MoreFreeBranches scope alts -> seq names (branches scope alts (FreeNameBase names) rest)
      }
    };
    -- A nonempty strict fold asks for its first result before inspecting
    -- the tail. Keep this boundary even when the input map is partial.
    bindings scope ds prior pending = case ds of {
      [] -> visit prior pending;
      (:) binding rest -> visit (FreeNameTerm scope (L.snd binding) prior)
        ((:) (MoreFreeBindings scope rest) pending)
    };
    branches scope alts prior pending = case alts of {
      [] -> visit prior pending;
      (:) (XErasedAlternative pattern body) rest -> let {
        inside = L.foldlStrict (\acc n -> IS.insert (nameId n) acc) scope (X.patternNames pattern)
      } in visit (FreeNameTerm inside body prior) ((:) (MoreFreeBranches scope rest) pending)
    }
  } in visit (FreeNameTerm bound expression (FreeNameBase found)) [];
  freeWith :: (XErased -> Set XName) -> XErased -> Set XName;
  freeWith descend expression = case expression of {
    XEVar n -> S.singleton n;
    XEAbs n b -> S.delete compareName n (descend b);
    XEApp f a -> S.union compareName (descend f) (descend a);
    XELet n a b -> S.union compareName (descend a) (S.delete compareName n (descend b));
    XELetRec ds b -> S.difference compareName
      (S.unions compareName ((:) (descend b) (L.map (L.compose descend L.snd) ds)))
      (S.fromList compareName (L.map L.fst ds));
    XECase a branches -> S.union compareName (descend a)
      (S.unions compareName (L.map (freeAlternativeWith descend) branches));
    _ -> S.empty
  };
  freeAlternative :: XErasedAlternative -> Set XName;
  freeAlternative = freeAlternativeWith free;
  freeAlternativeWith descend (XErasedAlternative pattern body) =
    S.difference compareName (descend body) (S.fromList compareName (X.patternNames pattern));
  applications = X.applications;
  collectApplications = X.collectApplications;
  lambdas = X.lambdas;
  -- Match the seed's bounded size query: a function larger than the inlining
  -- threshold need not have its remaining tree traversed.
  remainingSize :: Int -> XErased -> Int;
  remainingSize budget expression =
    if (budget <= 0)
    then (0 - 1)
    else let {
           rest = (budget - 1)
         } in
         case expression of {
           XEAbs n b -> remainingSize rest b;
           XEApp f a -> remainingSize (remainingSize rest f) a;
           XELet n a b -> remainingSize (remainingSize rest a) b;
           XELetRec ds b ->
             remainingSizes (remainingSize rest b)
               (L.map
                  (\entry ->
                     case entry of {
                       (,) n a -> a
                     })
                  ds);
           XECase a branches ->
             remainingSizes (remainingSize rest a)
               (L.map
                  (\branch ->
                     case branch of {
                       XErasedAlternative p b -> b
                     })
                  branches);
           _ -> rest
         };
  remainingSizes :: Int -> [] XErased -> Int;
  remainingSizes budget expressions =
    if (budget < 0)
    then (0 - 1)
    else case expressions of {
           [] -> budget;
           (:) expression rest -> remainingSizes (remainingSize budget expression) rest
         };
  -- Only zero, one, and multiple free uses matter to these rewrites. The limit
  -- is shared across siblings, and binder checks keep this query scope-correct.
  occurrences :: Int -> XName -> XErased -> Int;
  occurrences limit name expression =
    if (limit <= 0)
    then 0
    else case expression of {
           XEVar n -> if eqName name n then 1 else 0;
           XEAbs n b -> if eqName name n then 0 else occurrences limit name b;
           XEApp f a -> occurrenceTerms limit name ((:) f ((:) a []));
           XELet n a b ->
             occurrenceTerms limit name ((:) a (if eqName name n then [] else (:) b []));
           XELetRec ds b ->
             if L.any
                  (\entry ->
                     case entry of {
                       (,) n a -> eqName name n
                     })
                  ds
             then 0
             else occurrenceTerms limit name
                    ((:) b
                       (L.map
                          (\entry ->
                             case entry of {
                               (,) n a -> a
                             })
                          ds));
           XECase a branches ->
             occurrenceTerms limit name
               ((:) a
                  (L.map
                     (\branch ->
                        case branch of {
                          XErasedAlternative p b -> b
                        })
                     (L.filter
                        (\branch ->
                           case branch of {
                             XErasedAlternative p b ->
                               L.not (L.any (eqName name) (X.patternNames p))
                           })
                        branches)));
           _ -> 0
         };
  occurrenceTerms :: Int -> XName -> [] XErased -> Int;
  occurrenceTerms limit name expressions =
    if (limit <= 0)
    then 0
    else case expressions of {
           [] -> 0;
           (:) expression rest ->
             let {
               used = occurrences limit name expression
             } in
             (used + occurrenceTerms (limit - used) name rest)
         };
  traverseFresh :: forall a b. (a -> Fresh b) -> [] a -> Fresh ([] b);
  traverseFresh f values =
    case values of {
      [] -> freshPure [];
      (:) a rest ->
        do {
          value <- f a;
          tail <- traverseFresh f rest;
          freshPure ((:) value tail)
        }
    };
  nameMapToIntMap :: forall a. Map XName a -> IntMap a;
  nameMapToIntMap entries =
    if M.null entries
    then IM.empty
    else IM.fromList (L.map (\((,) key value) -> (,) (nameId key) value) (M.toList entries));
  copy :: Map XName XErased -> XErased -> Fresh XErased;
  copy env expression = copyInt (nameMapToIntMap env) expression;
  copyInt :: IntMap XErased -> XErased -> Fresh XErased;
  copyInt env expression =
    case expression of {
      XEVar n -> freshPure (IM.findWithDefault expression (nameId n) env);
      XEAbs n b ->
        do {
          renamed <- freshName;
          body <- copyInt (IM.insert (nameId n) (XEVar renamed) env) b;
          freshPure (XEAbs renamed body)
        };
      XEApp f a ->
        do {
          function <- copyInt env f;
          argument <- copyInt env a;
          freshPure (XEApp function argument)
        };
      XELet n a b ->
        do {
          renamed <- freshName;
          value <- copyInt env a;
          body <- copyInt (IM.insert (nameId n) (XEVar renamed) env) b;
          freshPure (XELet renamed value body)
        };
      XELetRec ds b ->
        do {
          names <- traverseFresh (\ignored -> freshName) ds;
          let {
            local =
              L.foldlStrict
                (\acc ((,) ((,) old _) renamed) -> IM.insert (nameId old) (XEVar renamed) acc)
                env
                (L.zip ds names)
          };
          bindings <- traverseFresh (copyRecursiveInt local) (L.zip names ds);
          body <- copyInt local b;
          freshPure (XELetRec bindings body)
        };
      XECase a branches ->
        do {
          subject <- copyInt env a;
          alternatives <- traverseFresh (copyAlternativeInt env) branches;
          freshPure (XECase subject alternatives)
        };
      _ -> freshPure expression
    };
  copyRecursiveInt :: IntMap XErased ->
                      (,) XName ((,) XName XErased) -> Fresh ((,) XName XErased);
  copyRecursiveInt env ((,) name ((,) old value)) =
    do {
      copied <- copyInt env value;
      freshPure ((,) name copied)
    };
  copyAlternativeInt :: IntMap XErased -> XErasedAlternative -> Fresh XErasedAlternative;
  copyAlternativeInt env (XErasedAlternative pattern body) =
    do {
      let { bound = X.patternNames pattern };
      names <- traverseFresh (\ignored -> freshName) bound;
      let {
        pairs = L.zip bound names;
        renaming =
          L.foldlStrict (\acc ((,) old renamed) -> IM.insert (nameId old) renamed acc)
            IM.empty pairs;
        local =
          L.foldlStrict (\acc ((,) old renamed) -> IM.insert (nameId old) (XEVar renamed) acc)
            env pairs;
        patternNext =
          case pattern of {
            XDefaultPattern name -> XDefaultPattern (renameMaybeInt renaming name);
            XConstructorPattern c fields ->
              XConstructorPattern c (L.map (renameMaybeInt renaming) fields)
          }
      };
      result <- copyInt local body;
      freshPure (XErasedAlternative patternNext result)
    };
  renameMaybeInt :: IntMap XName -> Maybe XName -> Maybe XName;
  renameMaybeInt renaming optional =
    case optional of {
      Nothing -> Nothing;
      Just name -> Just (IM.findWithDefault name (nameId name) renaming)
    };
  copyRecursive :: Map XName XErased ->
                   (,) XName ((,) XName XErased) -> Fresh ((,) XName XErased);
  copyRecursive env entry = copyRecursiveInt (nameMapToIntMap env) entry;
  copyAlternative :: Map XName XErased -> XErasedAlternative -> Fresh XErasedAlternative;
  copyAlternative env alternative = copyAlternativeInt (nameMapToIntMap env) alternative;
  renameMaybe :: Map XName XName -> Maybe XName -> Maybe XName;
  renameMaybe renaming optional = renameMaybeInt (nameMapToIntMap renaming) optional;
  children :: (XErased -> Fresh XErased) -> XErased -> Fresh XErased;
  children f expression =
    case expression of {
      XEAbs n b ->
        do {
          body <- f b;
          freshPure (XEAbs n body)
        };
      XEApp a b ->
        do {
          function <- f a;
          argument <- f b;
          freshPure (XEApp function argument)
        };
      XELet n a b ->
        do {
          value <- f a;
          body <- f b;
          freshPure (XELet n value body)
        };
      XELetRec ds b ->
        do {
          definitions <-
            traverseFresh
              (\entry ->
                 case entry of {
                   (,) n a ->
                     do {
                       value <- f a;
                       freshPure ((,) n value)
                     }
                 })
              ds;
          body <- f b;
          freshPure (XELetRec definitions body)
        };
      XECase a branches ->
        do {
          subject <- f a;
          alternatives <-
            traverseFresh
              (\branch ->
                 case branch of {
                   XErasedAlternative p b ->
                     do {
                       body <- f b;
                       freshPure (XErasedAlternative p body)
                     }
                 })
              branches;
          freshPure (XECase subject alternatives)
        };
      _ -> freshPure expression
    };
  identities :: XErased -> Fresh XErased;
  identities = identitiesWith reduceIdentity;
  identitiesWith :: (XErased -> Fresh XErased) -> XErased -> Fresh XErased;
  identitiesWith reduce expression =
    do {
      normalized <- children (identitiesWith reduce) expression;
      reduce normalized
    };
  reduceIdentity normalized = case normalized of {
    XEApp (XEAbs n (XEVar other)) argument ->
      if eqName n other then freshPure argument else freshPure normalized;
    XELet n (XEVar a) b -> copyInt (IM.singleton (nameId n) (XEVar a)) b;
    _ -> freshPure normalized
  };
  -- The checked identity pass can contract a let that returns its RHS.
  -- Pending inlining still uses the ordinary rewrite when admission fails.
  reduceCheckedIdentity normalized = case normalized of {
    XELet name rhs (XEVar returned) ->
      freshPure (if eqName name returned then rhs else XEVar returned);
    _ -> reduceIdentity normalized
  };
  -- Recognize helpers on the freshened declaration spine. These identities
  -- remain distinct underneath nested lambdas, patterns and recursive groups.
  data FoldBranch = ReturnField Int | CombineFields Primitive Int Int;
  data UnaryConstructorUse = BuildsField String | SelectsField String |
    FoldsConstructors (Map String ((,) Int FoldBranch)) | ComposesFunctions | TranslatesBy Int |
    ProjectsArgument Int Int;
  unaryConstructorUse term = case term of {
    XEAbs name (XEApp (XEConstructor constructor) (XEVar field)) ->
      if eqName name field then Just (BuildsField constructor) else Nothing;
    XEAbs name (XECase (XEVar subject)
        [XErasedAlternative (XConstructorPattern constructor [Just field]) (XEVar result)]) ->
      if eqName name subject && eqName field result then Just (SelectsField constructor) else Nothing;
    _ -> Nothing
  };
  -- The checked argument can pass through erased identities and local
  -- aliases on its way to a case. A recursive name must remain in scope
  -- for every recursive call in the branch table.
  constructorFold self value = case skipIdentity value of {
    XEAbs parameter rhs -> let {
      inspect names expression = case skipIdentity expression of {
        XELet alias from rest -> if L.not (eqName alias self) && argumentAlias names from
          then inspect (S.insert compareName alias names) rest else Nothing;
        XECase subject branches -> if argumentAlias names subject && L.not (L.null branches)
          then L.foldM (foldAlternative self) M.empty branches else Nothing;
        _ -> Nothing
      }
    } in if eqName self parameter then Nothing else inspect (S.singleton parameter) rhs;
    _ -> Nothing
  };
  foldAlternative self known (XErasedAlternative pattern body) = case pattern of {
    XConstructorPattern tag fields -> let {
      named = X.patternNames pattern;
      field name = fmap L.fst (L.find (\((,) _ item) -> case item of {
        Just binder -> eqName binder name; Nothing -> False
      }) (L.mapIndexed (\i item -> (,) i item) fields));
      child expr = case expr of {
        XEApp (XEVar f) (XEVar arg) -> if eqName self f then field arg else Nothing;
        _ -> Nothing
      }
    } in if M.member compareString tag known || L.any (eqName self) named ||
      S.size (S.fromList compareName named) /= L.length named then Nothing else do {
      rule <- case body of {
        XEVar name -> fmap ReturnField (field name);
        XEApp (XEApp (XEPrimitive primitive) left) right -> do {
          a <- child left; b <- child right;
          if a == b then Nothing else Just (CombineFields primitive a b)
        };
        _ -> Nothing
      };
      Just (M.insert compareString tag ((,) (L.length fields) rule) known)
    };
    _ -> Nothing
  };
  data ConstructorValue = ConstructorTerm XErased | ConstructorSum XName Int Int;
  constructorTerm value = case value of {
    ConstructorTerm term -> term;
    ConstructorSum name scale offset -> affineIntTerm name scale offset
  };
  constructorSummand value = case value of {
    ConstructorTerm term -> intSummand term;
    -- Inspecting a previously rendered summand forces its translation first,
    -- then its choice of a variable or a multiplication.
    ConstructorSum name scale offset -> seq offset (seq scale (Just ((,,) name scale offset)))
  };
  -- Each selected child is folded once. Keep an affine result in its checked
  -- Int representation until a different operation or the consumer needs a term.
  oneConstructorField :: forall a. a -> Int -> Maybe a;
  oneConstructorField value i = if i == 0 then Just value else Nothing;
  twoConstructorFields :: forall a. a -> a -> Int -> Maybe a;
  twoConstructorFields left right i = if i == 0 then Just left
    else if i == 1 then Just right else Nothing;
  erasedConstructorFields apply current = case current of {
      XEConstructor tag -> apply tag 0 (\i -> L.at i []);
      XEApp fn right -> case fn of {
        XEConstructor tag -> apply tag 1 (oneConstructorField right);
        XEApp head left -> case head of {
          XEConstructor tag -> apply tag 2 (twoConstructorFields left right);
          XEApp _ _ -> case collectApplications [left,right] head of {
            (,) (XEConstructor tag) fields -> apply tag (L.length fields) (\i -> L.at i fields);
            _ -> Nothing
          };
          _ -> Nothing
        };
        _ -> Nothing
      };
      _ -> Nothing
    };
  -- Type abstractions, instantiations and datatype scopes have no erased
  -- application node. Walk through them without evaluating their metadata.
  skipTypeWrappers term = case term of {
    XTypeAbs _ _ body -> skipTypeWrappers body;
    XTypeApp body _ -> skipTypeWrappers body;
    XWithData _ body -> skipTypeWrappers body;
    _ -> term
  };
  typedConstructorFields apply input = let {
    -- Only wider applications need a list for indexed access to their fields.
    collect args current = case skipTypeWrappers current of {
      XApp fn arg -> collect ((:) arg args) fn;
      XConstructor tag _ -> apply tag (L.length args) (\i -> L.at i args);
      _ -> Nothing
    }
  } in case skipTypeWrappers input of {
    XConstructor tag _ -> apply tag 0 (\i -> L.at i []);
    XApp fn right -> case skipTypeWrappers fn of {
      XConstructor tag _ -> apply tag 1 (oneConstructorField right);
      XApp head left -> case skipTypeWrappers head of {
        XConstructor tag _ -> apply tag 2 (twoConstructorFields left right);
        XApp rest prior -> collect [prior,left,right] rest;
        _ -> Nothing
      };
      _ -> Nothing
    };
    _ -> Nothing
  };
  foldKnownConstructor = foldConstructorUsing L.id erasedConstructorFields;
  foldTypedConstructor = foldConstructorUsing X.erase typedConstructorFields;
  foldConstructorUsing erase fields rules tree = let {
    visit current = fields apply current;
    apply tag count field = case M.lookup compareString tag rules of {
      Just ((,) arity rule) -> if arity /= count then Nothing else case rule of {
        ReturnField index -> fmap (\x -> ConstructorTerm (erase x)) (field index);
        CombineFields primitive first second -> do {
          left <- field first >>= visit;
          right <- field second >>= visit;
          let { applied = ConstructorTerm (XEApp (XEApp (XEPrimitive primitive)
                  (constructorTerm left)) (constructorTerm right)) };
          Just (case primitive of {
            PAddInt -> L.fromMaybe applied (addIntSummands ConstructorSum
              (constructorSummand left) (constructorSummand right));
            _ -> applied
          })
        }
      };
      Nothing -> Nothing
    }
  } in fmap constructorTerm (visit tree);
  -- The identity pass has already resolved erased coercions and local aliases
  -- in the RHS. Record composition only for the exact three-binder body.
  checkedFunctionUseInt :: IntMap UnaryConstructorUse -> XErased -> Maybe UnaryConstructorUse;
  checkedFunctionUseInt known rhs = case rhs of {
    XEVar name -> IM.lookup (nameId name) known;
    XEAbs outer (XEAbs inner (XEAbs input (XEApp (XEVar f) (XEApp (XEVar g) (XEVar x))))) ->
      if eqName outer f && eqName inner g && eqName input x &&
         L.not (eqName outer inner || eqName outer input || eqName inner input)
      then Just ComposesFunctions else Nothing;
    XEAbs name (XEVar result) -> if eqName name result then Just (TranslatesBy 0) else Nothing;
    XEAbs _ _ -> case iterationStep rhs of {
      Just (IntegerTranslation amount) -> Just (TranslatesBy amount);
      _ -> unaryConstructorUse rhs
    };
    _ -> Nothing
  };
  checkedFunctionUse known rhs = checkedFunctionUseInt (nameMapToIntMap known) rhs;
  -- Only a saturated composition becomes f (g x). Each callback and the
  -- argument stay in the same demand position, even for a partial callback.
  -- Consecutive integer translations add in the language's wrapping Int ring.
  applyComposedInt :: IntMap UnaryConstructorUse -> XErased -> XErased -> XErased;
  applyComposedInt known function argument = case function of {
    XEApp (XEApp (XEVar name) outer) inner -> case IM.lookup (nameId name) known of {
      Just ComposesFunctions -> applyComposedInt known outer (applyComposedInt known inner argument);
      _ -> XEApp function argument
    };
    XEVar name -> case IM.lookup (nameId name) known of {
      Just (TranslatesBy amount) -> case argument of {
        XEApp (XEApp (XEPrimitive PAddInt) base) (XEInt offset) -> translated (amount + offset) base;
        _ -> translated amount argument
      };
      _ -> XEApp function argument
    };
    _ -> XEApp function argument
  };
  applyComposed known function argument = applyComposedInt (nameMapToIntMap known) function argument;
  checkedIdentitiesInt :: IntMap UnaryConstructorUse -> XErased -> Fresh XErased;
  checkedIdentitiesInt known expression = case expression of {
    XELet name value body -> do {
      rhs <- constructorIdentitiesInt known value;
      let { following = case checkedFunctionUseInt known rhs of {
        Just role -> IM.insert (nameId name) role known; Nothing -> known
      } };
      result <- checkedIdentitiesInt following body;
      reduceCheckedIdentity (XELet name rhs result)
    };
    XELetRec [(,) name value] body -> do {
      rhs <- constructorIdentitiesInt known value;
      result <- case constructorFold name rhs of {
        Just rules -> checkedIdentitiesInt (IM.insert (nameId name) (FoldsConstructors rules) known) body;
        Nothing -> constructorIdentitiesInt known body
      };
      freshPure (XELetRec [(,) name rhs] result)
    };
    _ -> constructorIdentitiesInt known expression
  };
  checkedIdentities known expression = checkedIdentitiesInt (nameMapToIntMap known) expression;
  -- Copies made while eliminating aliases on a declaration spine overlap.
  -- Reserve each copy's original fresh interval. A surrounding copy replaces
  -- its local names, so only the lexically composed substitution survives.
  data AliasSpine = AliasSpine Int AliasNode;
  data AliasNode = AliasTerm XErased | AliasLet XName XErased AliasSpine
    | AliasRec ([] ((,) XName XErased)) AliasSpine | AliasCopy Int XName XName AliasSpine;
  spineWidth :: AliasSpine -> Int;
  spineWidth (AliasSpine width _) = width;
  termBinders :: XErased -> Int;
  termBinders expr = case expr of {
    XEAbs _ b -> 1 + termBinders b;
    XEApp f a -> termBinders f + termBinders a;
    XELet _ a b -> 1 + termBinders a + termBinders b;
    XELetRec ds b -> L.foldlStrict (\total p -> total + 1 + termBinders (L.snd p)) (termBinders b) ds;
    XECase a bs -> L.foldlStrict (\total (XErasedAlternative pat rhs) ->
      total + L.length (X.patternNames pat) + termBinders rhs) (termBinders a) bs;
    _ -> 0
  };
  aliasTerm :: XErased -> AliasSpine;
  aliasTerm expr = AliasSpine (termBinders expr) (AliasTerm expr);
  planConstructorSpineInt :: IntMap UnaryConstructorUse -> XErased -> Fresh AliasSpine;
  planConstructorSpineInt known expression = case expression of {
    XELet name value body -> do {
      rhs <- constructorApplicationsInt known value;
      rest <- planConstructorSpineInt known body;
      case rest of {
        AliasSpine _ (AliasTerm (XEVar returned)) ->
          freshPure (aliasTerm (if eqName name returned then rhs else XEVar returned));
        _ -> case rhs of {
          XEVar target -> let { width = spineWidth rest } in Fresh (\seed ->
            (,) (AliasSpine width (AliasCopy seed name target rest)) (L.advanceIdentity seed width));
          _ -> freshPure (AliasSpine (1 + termBinders rhs + spineWidth rest) (AliasLet name rhs rest))
        }
      }
    };
    XELetRec bindings body -> do {
      values <- traverseFresh (\((,) name value) -> do {
        rhs <- constructorApplicationsInt known value; freshPure ((,) name rhs)
      }) bindings;
      rest <- planConstructorSpineInt known body;
      let { width = L.foldlStrict (\total p -> total + 1 + termBinders (L.snd p)) (spineWidth rest) values };
      freshPure (AliasSpine width (AliasRec values rest))
    };
    _ -> do { result <- constructorApplicationsInt known expression; freshPure (aliasTerm result) }
  };
  planConstructorSpine :: Map XName UnaryConstructorUse -> XErased -> Fresh AliasSpine;
  planConstructorSpine known expression = planConstructorSpineInt (nameMapToIntMap known) expression;
  copySpineInt :: IntMap XErased -> AliasSpine -> Fresh XErased;
  copySpineInt env (AliasSpine _ node) = case node of {
    AliasTerm expr -> copyInt env expr;
    AliasLet name value rest -> do {
      next <- freshName; rhs <- copyInt env value;
      body <- copySpineInt (IM.insert (nameId name) (XEVar next) env) rest;
      freshPure (XELet next rhs body)
    };
    AliasRec bindings rest -> do {
      names <- traverseFresh (\_ -> freshName) bindings;
      let { local = L.foldlStrict (\acc ((,) ((,) old _) n) -> IM.insert (nameId old) (XEVar n) acc) env (L.zip bindings names) };
      values <- traverseFresh (copyRecursiveInt local) (L.zip names bindings);
      body <- copySpineInt local rest;
      freshPure (XELetRec values body)
    };
    AliasCopy _ name target rest -> let { value = IM.findWithDefault (XEVar target) (nameId target) env } in
      copySpineInt (IM.insert (nameId name) value env) rest
  };
  copySpine :: Map XName XErased -> AliasSpine -> Fresh XErased;
  copySpine env spine = copySpineInt (nameMapToIntMap env) spine;
  finishSpine :: AliasSpine -> XErased;
  finishSpine (AliasSpine _ node) = case node of {
    AliasTerm expr -> expr;
    AliasLet name value rest -> XELet name value (finishSpine rest);
    AliasRec bindings rest -> XELetRec bindings (finishSpine rest);
    AliasCopy seed name target rest -> L.fst (runFresh (copySpineInt (IM.singleton (nameId name) (XEVar target)) rest) seed)
  };
  longConstructorSpine :: Int -> XErased -> Bool;
  longConstructorSpine count expr = if count == 0 then True else case expr of {
    XELet _ _ rest -> longConstructorSpine (count - 1) rest;
    XELetRec _ rest -> longConstructorSpine (count - 1) rest;
    _ -> False
  };
  ownedConstructorApplicationsInt :: IntMap UnaryConstructorUse -> XErased -> Fresh XErased;
  ownedConstructorApplicationsInt known expr =
    if longConstructorSpine 64 expr then Fresh (\seed ->
      if seed > maxIdentity expr then case runFresh (planConstructorSpineInt known expr) seed of {
        (,) spine after -> (,) (finishSpine spine) after
      } else runFresh (constructorApplicationsInt known expr) seed)
    else constructorApplicationsInt known expr;
  ownedConstructorApplications :: Map XName UnaryConstructorUse -> XErased -> Fresh XErased;
  ownedConstructorApplications known expr = ownedConstructorApplicationsInt (nameMapToIntMap known) expr;
  constructorIdentitiesInt :: IntMap UnaryConstructorUse -> XErased -> Fresh XErased;
  constructorIdentitiesInt known expression = if IM.null known
    then identitiesWith reduceCheckedIdentity expression else ownedConstructorApplicationsInt known expression;
  constructorIdentities known expression = constructorIdentitiesInt (nameMapToIntMap known) expression;
  -- Inspect only partial applications built from checked composition roles
  -- and variables. Their ordinary child pass preserves the input syntax and
  -- seed. Callback roles are needed only when the erased result is demanded.
  translationChainInt :: IntMap UnaryConstructorUse -> XErased -> Maybe (Maybe Int);
  translationChainInt known function = let {
    amount name = case IM.lookup (nameId name) known of {
      Just (TranslatesBy n) -> Just n; _ -> Nothing
    };
    combine outer rest = case amount outer of {
      Just first -> case rest of {
        Just later -> Just (seq later (first + later)); Nothing -> Nothing
      };
      Nothing -> Nothing
    };
    walk operator = case operator of {
      XEApp (XEApp (XEVar name) (XEVar outer)) inner -> case IM.lookup (nameId name) known of {
        Just ComposesFunctions -> case walk inner of {
          Just rest -> Just (combine outer rest); Nothing -> Nothing
        };
        _ -> Nothing
      };
      XEVar name -> Just (amount name);
      _ -> Nothing
    }
  } in walk function;
  translationChain :: Map XName UnaryConstructorUse -> XErased -> Maybe (Maybe Int);
  translationChain known function = translationChainInt (nameMapToIntMap known) function;
  constructorApplicationsInt :: IntMap UnaryConstructorUse -> XErased -> Fresh XErased;
  constructorApplicationsInt known expression = Fresh (\seed -> let {
    ordinary = runFresh (ordinaryConstructorApplicationsInt known expression) seed
  } in case expression of {
    XEApp function@(XEApp (XEApp (XEVar _) _) _) argument -> case translationChainInt known function of {
      Just summary -> let {
        result = case summary of {
          Just amount -> translated amount argument;
          Nothing -> applyComposedInt known function argument
        }
      } in case argument of {
        XEVar _ -> (,) result seed; XEInt _ -> (,) result seed; _ -> ordinary
      };
      Nothing -> ordinary
    };
    _ -> ordinary
  });
  constructorApplications known expression = constructorApplicationsInt (nameMapToIntMap known) expression;
  ordinaryConstructorApplicationsInt :: IntMap UnaryConstructorUse -> XErased -> Fresh XErased;
  ordinaryConstructorApplicationsInt known expression = do {
    term <- children (constructorApplicationsInt known) expression;
    case term of {
      XEApp (XEVar function) argument -> case IM.lookup (nameId function) known of {
        Just (FoldsConstructors rules) -> freshPure (L.fromMaybe term (foldKnownConstructor rules argument));
        Just (SelectsField wanted) -> case argument of {
          XEApp (XEVar build) field -> case IM.lookup (nameId build) known of {
            Just (BuildsField actual) -> freshPure (if eqString wanted actual then field else term);
            _ -> freshPure term
          };
          _ -> freshPure term
        };
        _ -> freshPure term
      };
      XEApp (XEApp (XEPrimitive PAddInt) left) right ->
        freshPure (L.fromMaybe term (combineIntSummands left right));
      XEApp function argument -> case function of {
        XEApp (XEApp (XEVar _) _) _ -> freshPure (applyComposedInt known function argument);
        _ -> reduceCheckedIdentity term
      };
      _ -> reduceCheckedIdentity term
    }
  };
  ordinaryConstructorApplications known expression =
    ordinaryConstructorApplicationsInt (nameMapToIntMap known) expression;
  fixedPoints :: XErased -> Fresh XErased;
  fixedPoints expression =
    case expression of {
      XEAbs f (XELet g (XEAbs r (XECase (XEVar r1) ((:) (XErasedAlternative (XConstructorPattern c ((:) (Just next) [])) (XEApp (XEVar f1) (XEApp (XEVar next1) (XEVar r2)))) []))) (XEApp (XEVar g1) (XEApp (XEConstructor c1) (XEVar g2)))) ->
        if (eqName f f1 &&
            (eqName r r1 &&
             (eqName r r2 &&
              (eqName next next1 && (eqName g g1 && (eqName g g2 && eqString c c1))))))
        then do {
               loop <- freshName;
               freshPure
                 (XEAbs f
                    (XELetRec ((:) ((,) loop (XEApp (XEVar f) (XEVar loop))) []) (XEVar loop)))
             }
        else children fixedPoints expression;
      _ -> children fixedPoints expression
    };
  atom :: XErased -> Bool;
  atom expression =
    case expression of {
      XEVar n -> True;
      XEPrimitive p -> True;
      XEConstructor c -> True;
      XEInt n -> True;
      XEDouble n -> True;
      XEBool b -> True;
      _ -> False
    };
  smallValue :: XErased -> Bool;
  smallValue expression =
    if atom expression
    then True
    else case expression of {
           XEAbs n b -> (remainingSize 24 expression >= 0);
           _ ->
             case applications expression of {
               (,) (XEConstructor c) args -> L.all atom args;
               _ -> False
             }
         };
  -- Arity evidence comes from independently checked constructor patterns. No
  -- constructor spelling or runtime tag is special; absent/conflicting evidence
  -- disables propagation, and partial applications are never treated as data.
  subterms = X.subterms;
  agreeArity :: Maybe Int -> Maybe Int -> Maybe Int;
  agreeArity a b =
    case a of {
      Just n ->
        case b of {
          Just m -> if (n == m) then Just n else Nothing;
          Nothing -> Nothing
        };
      Nothing -> Nothing
    };
  alternativeArity :: Map String (Maybe Int) -> XErasedAlternative -> Map String (Maybe Int);
  alternativeArity known (XErasedAlternative pattern body) =
    case pattern of {
      XConstructorPattern c names ->
        M.insertWith compareString agreeArity c (Just (L.length names)) known;
      _ -> known
    };
  collectArities :: Map String (Maybe Int) -> XErased -> Map String (Maybe Int);
  collectArities known expression =
    let {
      after =
        case expression of {
          XECase a branches -> L.foldlStrict alternativeArity known branches;
          _ -> known
        }
    } in
    L.foldlStrict collectArities after (subterms expression);
  constructorArities :: XErased -> Map String (Maybe Int);
  constructorArities expression = collectArities M.empty expression;
  constructorValue :: Map String (Maybe Int) -> XErased -> Maybe ((,) String ([] XErased));
  constructorValue arities expression =
    case applications expression of {
      (,) (XEConstructor c) args ->
        case M.lookup compareString c arities of {
          Just (Just arity) -> if (arity == L.length args) then Just ((,) c args) else Nothing;
          _ -> Nothing
        };
      _ -> Nothing
    };
  -- Each non-atomic field gets one lazy binding before any projection is
  -- copied. Recursive fields remain in the original group to preserve knots.
  liftField :: XErased -> Fresh ((,) ([] ((,) XName XErased)) XErased);
  liftField field =
    if atom field
    then freshPure ((,) [] field)
    else do {
           name <- freshName;
           freshPure ((,) ((:) ((,) name field) []) (XEVar name))
         };
  liftConstructorValue :: Map String (Maybe Int) ->
                          XErased -> Fresh ((,) ([] ((,) XName XErased)) XErased);
  liftConstructorValue = liftConstructorValueFor False;
  liftConstructorValueFor :: Bool -> Map String (Maybe Int) ->
                                XErased -> Fresh ((,) ([] ((,) XName XErased)) XErased);
  liftConstructorValueFor checked arities value =
    case constructorValue arities value of {
      Just ((,) c args) ->
        if checked && closedNestedFields arities args then freshPure ((,) [] value) else do {
          fields <- traverseFresh liftField args;
          freshPure
            ((,) (L.concatMap L.fst fields) (L.foldl XEApp (XEConstructor c) (L.map L.snd fields)))
        };
      Nothing -> freshPure ((,) [] value)
    };
  liftConstructorBinding :: Map String (Maybe Int) ->
                            (,) XName XErased ->
                            Fresh ((,) ((,) XName XErased) ([] ((,) XName XErased)));
  liftConstructorBinding arities ((,) name rhs) =
    do {
      lifted <- liftConstructorValue arities rhs;
      case lifted of {
        (,) fields value -> freshPure ((,) ((,) name value) fields)
      }
    };
  liftConstructorFields :: Map String (Maybe Int) -> XErased -> Fresh XErased;
  liftConstructorFields = liftConstructorFieldsFor False;
  -- A closed, nested constructor tree already has one lazy binding. Lifting
  -- its children makes the parent a constructor with atomic fields, which
  -- the ordinary inliner can then duplicate at each use.
  closedNestedFields :: Map String (Maybe Int) -> [] XErased -> Bool;
  closedNestedFields arities fields = let {
    closed term = case term of {
      XEInt _ -> True; XEDouble _ -> True; XEBool _ -> True; XEString _ -> True;
      _ -> case constructorValue arities term of {
        Just ((,) _ children) -> L.all closed children;
        Nothing -> False
      }
    };
    applied field = case field of { XEApp _ _ -> True; _ -> False }
  } in L.any applied fields && L.all closed fields;
  liftConstructorFieldsFor :: Bool -> Map String (Maybe Int) -> XErased -> Fresh XErased;
  liftConstructorFieldsFor checked arities expression =
    do {
      normalized <- children (liftConstructorFieldsFor checked arities) expression;
      case normalized of {
        XELet name rhs body ->
          do {
            lifted <- liftConstructorValueFor checked arities rhs;
            case lifted of {
              (,) fields value ->
                freshPure
                  (L.foldr
                     (\entry rest ->
                        case entry of {
                          (,) n a -> XELet n a rest
                        })
                     (XELet name value body)
                     fields)
            }
          };
        XELetRec ds body ->
          do {
            lifted <- traverseFresh (liftConstructorBinding arities) ds;
            freshPure (XELetRec (L.append (L.map L.fst lifted) (L.concatMap L.snd lifted)) body)
          };
        _ -> freshPure normalized
      }
    };
  data ConstructorFact = SmallConstructor String ([] XErased) |
    CallableFields String ([] (Maybe XErased));
  callableField field = case field of {
    XEConstructor _ -> Just field;
    XEVar _ -> Just field;
    XEAbs _ _ -> if remainingSize 24 field >= 0 then Just field else Nothing;
    _ -> fmap XEPrimitive (staticPrimitive field)
  };
  constructorFactInt :: Bool -> Map String (Maybe Int) ->
                        IntMap ConstructorFact ->
                        (,) XName XErased -> IntMap ConstructorFact;
  constructorFactInt allowCallableFields arities known ((,) name rhs) =
    case constructorValue arities rhs of {
      Just ((,) c fields) ->
        if L.all smallValue fields then IM.insert (nameId name) (SmallConstructor c fields) known
        else if allowCallableFields then let { slots = L.map callableField fields } in
          if L.any L.isJust slots then IM.insert (nameId name) (CallableFields c slots) known else known
        else known;
      Nothing -> known
    };
  collectConstructorFactsInt :: Bool -> Map String (Maybe Int) ->
                                IntMap ConstructorFact ->
                                XErased -> IntMap ConstructorFact;
  collectConstructorFactsInt allowCallableFields arities known expression =
    let {
      go current term =
        seq current
          (case term of {
             XEAbs _ body -> go current body;
             XEApp fn arg ->
               let { afterFn = go current fn } in
               seq afterFn (go afterFn arg);
             XELet name rhs body ->
               let {
                 after = constructorFactInt allowCallableFields arities current ((,) name rhs);
                 afterRhs = seq after (go after rhs)
               } in
               seq afterRhs (go afterRhs body);
             XELetRec ds body ->
               let {
                 after = L.foldlStrict (constructorFactInt allowCallableFields arities) current ds;
                 afterDefs = seq after (L.foldlStrict (\acc ((,) _ rhs) -> go acc rhs) after ds)
               } in
               seq afterDefs (go afterDefs body);
             XECase subject branches ->
               let { afterSubject = go current subject } in
               seq afterSubject
                 (L.foldlStrict (\acc (XErasedAlternative _ body) -> go acc body) afterSubject branches);
             _ -> current
           })
    } in
    go known expression;
  constructorFact :: Bool -> Map String (Maybe Int) ->
                     Map XName ConstructorFact ->
                     (,) XName XErased -> Map XName ConstructorFact;
  constructorFact allowCallableFields arities known ((,) name rhs) =
    case constructorValue arities rhs of {
      Just ((,) c fields) ->
        if L.all smallValue fields then M.insert compareName name (SmallConstructor c fields) known
        else if allowCallableFields then let { slots = L.map callableField fields } in
          if L.any L.isJust slots then M.insert compareName name (CallableFields c slots) known else known
        else known;
      Nothing -> known
    };
  collectConstructorFacts :: Bool -> Map String (Maybe Int) ->
                             Map XName ConstructorFact ->
                             XErased -> Map XName ConstructorFact;
  collectConstructorFacts allowCallableFields arities known expression =
    let {
      after =
        case expression of {
          XELet name rhs body -> constructorFact allowCallableFields arities known ((,) name rhs);
          XELetRec ds body -> L.foldlStrict (constructorFact allowCallableFields arities) known ds;
          _ -> known
        }
    } in
    L.foldlStrict (collectConstructorFacts allowCallableFields arities) after (subterms expression);
  constructorFacts :: Map String (Maybe Int) -> XErased -> Map XName ConstructorFact;
  constructorFacts arities expression = collectConstructorFacts False arities M.empty expression;
  projectConstructorsInt :: IntMap ConstructorFact -> XErased -> Fresh XErased;
  -- Small lifted values may have inlined back into fields. Freshen any
  -- copied binders so repeated projections keep global identities unique.
  projectConstructorsInt facts expression =
    do {
      normalized <- children (projectConstructorsInt facts) expression;
      case normalized of {
        XECase (XEVar name) branches ->
          case IM.lookup (nameId name) facts of {
            Just (CallableFields c slots) -> case selectedField c slots branches of {
              Just (Just field) -> copyInt IM.empty field;
              _ -> freshPure normalized
            };
            Just (SmallConstructor c args) ->
              case selectConstructor c args branches of {
                Just selected -> copyInt IM.empty selected;
                Nothing -> freshPure normalized
              };
            Nothing -> freshPure normalized
          };
        _ -> freshPure normalized
      }
    };
  projectConstructors :: Map XName ConstructorFact -> XErased -> Fresh XErased;
  projectConstructors facts expression = projectConstructorsInt (nameMapToIntMap facts) expression;
  -- A saturated constructor may have a large sibling field. A projection
  -- selecting one field never evaluates its siblings.
  selectedField :: forall a. String -> [] a -> [] XErasedAlternative -> Maybe a;
  selectedField constructor slots branches = case branches of {
    [XErasedAlternative (XConstructorPattern tag names) (XEVar result)] ->
      if eqString tag constructor && L.length names == L.length slots
      then L.lookup (L.eqMaybe eqName) (Just result) (L.zip names slots) else Nothing;
    _ -> Nothing
  };
  selectConstructor :: String -> [] XErased -> [] XErasedAlternative -> Maybe XErased;
  selectConstructor constructor args branches =
    case branches of {
      [] -> Nothing;
      (:) (XErasedAlternative pattern body) rest ->
        case pattern of {
          XConstructorPattern c names ->
            if (eqString constructor c && (L.length names == L.length args))
            then Just
                   (L.foldr
                      (\entry restBody ->
                         case entry of {
                           (,) optional value -> maybeLet optional value restBody
                         })
                      body
                      (L.zip names args))
            else selectConstructor constructor args rest;
          XDefaultPattern optional ->
            Just (maybeLet optional (L.foldl XEApp (XEConstructor constructor) args) body)
        }
    };
  maybeLet :: Maybe XName -> XErased -> XErased -> XErased;
  maybeLet optional value body =
    case optional of {
      Nothing -> body;
      Just name -> XELet name value body
    };
  -- Cache capped free-use counts beside each rewrite subtree. Substitution can
  -- retain an unaffected subtree without walking it, preserving rewrite order
  -- and the exact fresh-name allocation order of the original pass.
  data UseTree = UseTree XErased (Map XName Int) UseChildren
    | IndexedUses XErased (IntMap UseCount) UseChildren;
  data UseCount = UseCount XName Int;
  data UseChildren =
    UseLeaf |
    UseAbs XName UseTree |
    UseApp UseTree UseTree |
    UseLet XName UseTree UseTree |
    UseRec ([] ((,) XName UseTree)) UseTree |
    UseCase UseTree ([] ((,) XPattern UseTree));
  useTerm :: UseTree -> XErased;
  useTerm (UseTree term _ _) = term;
  useTerm (IndexedUses term _ _) = term;
  useCounts :: UseTree -> Map XName Int;
  useCounts (UseTree _ counts _) = counts;
  useCounts (IndexedUses _ counts _) = M.fromDistinctAscList
    (L.map (\((,) _ (UseCount name count)) -> (,) name count) (IM.toList counts));
  countIndex :: UseTree -> IntMap UseCount;
  countIndex (IndexedUses _ counts _) = counts;
  countIndex (UseTree _ counts _) = IM.fromList
    (L.map (\((,) name count) -> (,) (nameId name) (UseCount name count)) (M.toList counts));
  useCount :: XName -> UseTree -> Int;
  useCount name tree = case tree of {
    UseTree _ counts _ -> M.findWithDefault compareName 0 name counts;
    IndexedUses _ counts _ -> case IM.lookup (nameId name) counts of {
      Nothing -> 0;
      Just (UseCount _ count) -> count
    }
  };
  usesName :: XName -> UseTree -> Bool;
  usesName name tree = case tree of {
    UseTree _ counts _ -> M.member compareName name counts;
    IndexedUses _ counts _ -> IM.member (nameId name) counts
  };
  useChildren :: UseTree -> UseChildren;
  useChildren (UseTree _ _ children) = children;
  useChildren (IndexedUses _ _ children) = children;
  addUses :: Int -> Int -> Int;
  addUses a b = L.min 2 (a + b);
  mergeUses :: Map XName Int -> Map XName Int -> Map XName Int;
  mergeUses a b =
    if (M.size a <= M.size b)
    then M.unionWith compareName addUses a b
    else M.unionWith compareName addUses b a;
  deleteUses :: [] XName -> Map XName Int -> Map XName Int;
  deleteUses names counts =
    L.foldl (\current name -> M.delete compareName name current) counts names;
  -- Identity comparison on these maps needs only the numeric binder key.
  -- Retain the representative name for callers that inspect useCounts.
  mergeCountIndex :: IntMap UseCount -> IntMap UseCount -> IntMap UseCount;
  mergeCountIndex left right =
    if IM.null left
    then right
    else if IM.null right
         then left
         else let {
                merge first@(UseCount name a) (UseCount _ b) =
                  if a >= 2
                  then first
                  else let { total = addUses a b } in seq total (UseCount name total)
              } in
              if IM.size left <= IM.size right then IM.unionWith merge left right
              else IM.unionWith merge right left;
  dropCountIndex :: [] XName -> IntMap UseCount -> IntMap UseCount;
  dropCountIndex names counts = L.foldlStrict (\current name -> IM.delete (nameId name) current) counts names;
  useAbs :: XName -> UseTree -> UseTree;
  useAbs name body =
    IndexedUses (XEAbs name (useTerm body)) (IM.delete (nameId name) (countIndex body))
      (UseAbs name body);
  useApp :: UseTree -> UseTree -> UseTree;
  useApp function argument =
    IndexedUses (XEApp (useTerm function) (useTerm argument))
      (mergeCountIndex (countIndex function) (countIndex argument))
      (UseApp function argument);
  useLet :: XName -> UseTree -> UseTree -> UseTree;
  useLet name value body =
    IndexedUses (XELet name (useTerm value) (useTerm body))
      (mergeCountIndex (countIndex value) (IM.delete (nameId name) (countIndex body)))
      (UseLet name value body);
  useRec :: [] ((,) XName UseTree) -> UseTree -> UseTree;
  useRec bindings body =
    let { counts = bindingCountIndex bindings body } in
    IndexedUses
      (XELetRec (L.map (\((,) name value) -> (,) name (useTerm value)) bindings) (useTerm body))
      (dropCountIndex (L.map L.fst bindings) counts)
      (UseRec bindings body);
  bindingCountIndex bindings body = L.foldlStrict
    (\current binding -> mergeCountIndex current (countIndex (L.snd binding))) (countIndex body) bindings;
  -- Inlining a shared lambda with two free occurrences can multiply both
  -- incoming and outgoing dependencies at every layer. A linear wrapper
  -- forwards at most one free occurrence per use, so it can still inline.
  branchesToFreeValues value = case useChildren value of {
    UseAbs _ _ -> case IM.toList (countIndex value) of {
      [] -> False;
      [(,) _ (UseCount _ count)] -> count > 1;
      _ -> True
    };
    _ -> False
  };
  useCase :: UseTree -> [] ((,) XPattern UseTree) -> UseTree;
  useCase subject alternatives =
    let {
      counts =
        L.foldlStrict
          (\current ((,) pattern body) ->
             mergeCountIndex current (dropCountIndex (X.patternNames pattern) (countIndex body)))
          (countIndex subject)
          alternatives
    } in
    IndexedUses
      (XECase (useTerm subject)
         (L.map (\((,) pattern body) -> XErasedAlternative pattern (useTerm body)) alternatives))
      counts
      (UseCase subject alternatives);
  indexUses :: XErased -> UseTree;
  indexUses term =
    case term of {
      XEAbs name body -> useAbs name (indexUses body);
      XEApp function argument -> useApp (indexUses function) (indexUses argument);
      XELet name value body -> useLet name (indexUses value) (indexUses body);
      XELetRec bindings body ->
        useRec (L.map (\((,) name value) -> (,) name (indexUses value)) bindings)
          (indexUses body);
      XECase subject alternatives ->
        useCase (indexUses subject)
          (L.map (\(XErasedAlternative pattern body) -> (,) pattern (indexUses body))
             alternatives);
      XEVar name -> IndexedUses term (IM.singleton (nameId name) (UseCount name 1)) UseLeaf;
      _ -> IndexedUses term IM.empty UseLeaf
    };
  mapUseChildren :: (UseTree -> Fresh UseTree) -> UseTree -> Fresh UseTree;
  mapUseChildren f tree =
    case useChildren tree of {
      UseLeaf -> freshPure tree;
      UseAbs name body ->
        do {
          result <- f body;
          freshPure (useAbs name result)
        };
      UseApp function argument ->
        do {
          a <- f function;
          b <- f argument;
          freshPure (useApp a b)
        };
      UseLet name value body ->
        do {
          a <- f value;
          b <- f body;
          freshPure (useLet name a b)
        };
      UseRec bindings body ->
        do {
          values <-
            traverseFresh
              (\((,) name value) ->
                 do {
                   result <- f value;
                   freshPure ((,) name result)
                 })
              bindings;
          result <- f body;
          freshPure (useRec values result)
        };
      UseCase subject alternatives ->
        do {
          value <- f subject;
          branches <-
            traverseFresh
              (\((,) pattern body) ->
                 do {
                   result <- f body;
                   freshPure ((,) pattern result)
                 })
              alternatives;
          freshPure (useCase value branches)
        }
    };
  substituteUsed :: XName -> XErased -> UseTree -> Fresh UseTree;
  substituteUsed name value tree =
    if L.not (usesName name tree)
    then freshPure tree
    else case useTerm tree of {
           XEVar actual ->
             if eqName name actual
             then do {
                    copied <- copyInt IM.empty value;
                    freshPure (indexUses copied)
                  }
             else freshPure tree;
           _ -> mapUseChildren (substituteUsed name value) tree
         };
  useApplications :: [] UseTree -> UseTree -> (,) UseTree ([] UseTree);
  useApplications arguments tree =
    case useChildren tree of {
      UseApp function argument -> useApplications ((:) argument arguments) function;
      _ -> (,) tree arguments
    };
  useMaybeLet :: Maybe XName -> UseTree -> UseTree -> UseTree;
  useMaybeLet optional value body =
    case optional of {
      Nothing -> body;
      Just name -> useLet name value body
    };
  selectUseConstructor :: String -> [] UseTree -> [] ((,) XPattern UseTree) -> Maybe UseTree;
  selectUseConstructor constructor arguments branches =
    case branches of {
      [] -> Nothing;
      (:) ((,) pattern body) rest ->
        case pattern of {
          XConstructorPattern name fields ->
            if (eqString constructor name && (L.length fields == L.length arguments))
            then Just
                   (L.foldr (\((,) optional value) result -> useMaybeLet optional value result)
                      body
                      (L.zip fields arguments))
            else selectUseConstructor constructor arguments rest;
          XDefaultPattern optional ->
            Just
              (useMaybeLet optional
                 (L.foldl useApp (indexUses (XEConstructor constructor)) arguments)
                 body)
        }
    };
  selectKnownConstructor :: UseTree -> [] ((,) XPattern UseTree) -> Maybe UseTree;
  selectKnownConstructor subject branches = case useApplications [] subject of {
    (,) head arguments -> case useTerm head of {
      XEConstructor constructor -> selectUseConstructor constructor arguments branches;
      _ -> Nothing
    }
  };
  -- The condition is still demanded before either selected branch. At least
  -- one result is a closed literal, so no local binder is duplicated.
  selectConditionalConstructors :: UseTree -> [] ((,) XPattern UseTree) -> Maybe UseTree;
  selectConditionalConstructors subject branches@((:) ((,) (XConstructorPattern _ _) _) _) = let {
    closedLiteral value = case useTerm value of {
      XEInt _ -> True; XEBool _ -> True; XEString _ -> True; XEDouble _ -> True; _ -> False
    }
  } in case useApplications [] subject of {
    (,) operator [condition,yes,no] ->
      case useTerm operator of {
        XEPrimitive PIfThenElse -> do {
          left <- selectKnownConstructor yes branches;
          right <- selectKnownConstructor no branches;
          if closedLiteral left || closedLiteral right
          then Just (useApp (useApp (useApp operator condition) left) right)
          else Nothing
        };
        _ -> Nothing
      };
    _ -> Nothing
  };
  selectConditionalConstructors _ _ = Nothing;
  substituteUsedBindings :: UseTree -> [] ((,) XName UseTree) -> Fresh UseTree;
  substituteUsedBindings body bindings =
    case bindings of {
      [] -> freshPure body;
      (:) ((,) name value) rest ->
        do {
          result <- substituteUsed name (useTerm value) body;
          substituteUsedBindings result rest
        }
    };
  -- Expose a single lazy action use to the IO kernel recognizer.  Ordinary
  -- lambda/recursive/call contexts remain sharing boundaries.  The one lambda
  -- we enter is the continuation of the exact, saturated IO bind primitive;
  -- it runs once per execution of that action, not once globally.  Substitution
  -- moves pure action construction into its unique action use; it never
  -- directly executes IO. Scalar operands retain their original lazy sharing.
  -- Require the actual occurrence path to pass through bind, not merely an
  -- unrelated bind elsewhere in the body.  Zero-use subtrees remain opaque.
  singleUseIOPath :: XName -> Bool -> UseTree -> Bool;
  singleUseIOPath name insideIO tree =
    if useCount name tree == 0
    then True
    else case useChildren tree of {
      UseLeaf ->
        case useTerm tree of {
          XEVar actual -> insideIO && eqName name actual;
          _ -> False
        };
      UseAbs _ _ -> False;
      UseRec _ _ -> False;
      UseLet _ value body ->
        singleUseIOPath name False value && singleUseIOPath name insideIO body;
      UseCase subject branches ->
        singleUseIOPath name False subject &&
        L.all (\entry -> singleUseIOPath name insideIO (L.snd entry)) branches;
      UseApp _ _ ->
        case useApplications [] tree of {
          (,) function arguments ->
            case useTerm function of {
              XEPrimitive PIOBind ->
                case arguments of {
                  (:) action ((:) continuation []) ->
                    case useChildren continuation of {
                      UseAbs _ body ->
                        singleUseIOPath name True action && singleUseIOPath name True body;
                      _ -> False
                    };
                  _ -> False
                };
              XEPrimitive PIfThenElse ->
                case arguments of {
                  (:) condition ((:) yes ((:) no [])) ->
                    singleUseIOPath name False condition &&
                    singleUseIOPath name insideIO yes && singleUseIOPath name insideIO no;
                  _ -> False
                };
              XEPrimitive primitive ->
                L.length arguments == P.primitiveArity primitive &&
                L.all (singleUseIOPath name False) arguments;
              _ -> False
            }
        }
    };
  -- Sink one nonescaping lazy binding into its unique selected branch.
  -- Conditions/scrutinees and reusable boundaries remain opaque. This does
  -- not make the RHS globally strict: an unselected branch never evaluates it.
  singleUseBranchPath :: XName -> Bool -> UseTree -> Bool;
  singleUseBranchPath name selected tree =
    if useCount name tree == 0
    then True
    else case useChildren tree of {
      UseLeaf -> case useTerm tree of {
        XEVar actual -> selected && eqName name actual;
        _ -> False
      };
      UseAbs _ _ -> False;
      UseRec _ _ -> False;
      UseLet _ value body ->
        (useCount name value == 0) &&
        singleUseBranchPath name selected body;
      UseCase subject branches ->
        (useCount name subject == 0) &&
        L.all (\entry -> singleUseBranchPath name True (L.snd entry)) branches;
      UseApp _ _ -> case useApplications [] tree of {
        (,) function arguments -> case useTerm function of {
          XEPrimitive PIfThenElse -> case arguments of {
            (:) condition ((:) yes ((:) no [])) ->
              (useCount name condition == 0) &&
              (singleUseBranchPath name True yes && singleUseBranchPath name True no);
            _ -> False
          };
          _ -> False
        }
      }
    };
  -- Recover sharing when a nonrecursive local function is called only with
  -- the same complete vector of existing outer variables. Qualified local
  -- values can acquire ground dictionary parameters before inference; leaving
  -- those lambdas at every use rebuilds the value. This is static all-use
  -- specialization, not memoization or a dictionary/type-name heuristic.
  -- A single call must also normalize here: its immediate beta contraction can
  -- expose common arguments to an enclosing shared binding before inlining.
  data CommonCalls = NoCommonCalls | CommonCalls ([] XName) | DifferentCalls;
  sameCallNames :: [] XName -> [] XName -> Bool;
  sameCallNames left right = case left of {
    [] -> L.null right;
    (:) a rest -> case right of {
      [] -> False;
      (:) b more -> eqName a b && sameCallNames rest more
    }
  };
  mergeCommonCalls :: CommonCalls -> CommonCalls -> CommonCalls;
  mergeCommonCalls left right = case left of {
    DifferentCalls -> DifferentCalls;
    NoCommonCalls -> right;
    CommonCalls names -> case right of {
      DifferentCalls -> DifferentCalls;
      NoCommonCalls -> left;
      CommonCalls others -> if sameCallNames names others then left else DifferentCalls
    }
  };
  outerCallNames :: XName -> Map XName Int -> [] UseTree -> Maybe ([] XName);
  outerCallNames target outer = outerCallNamesUsing target (\name -> M.member compareName name outer);
  outerCallNamesUsing target outer arguments = case arguments of {
    [] -> Just [];
    (:) argument rest -> case useTerm argument of {
      XEVar name ->
        if L.not (eqName target name) && outer name
        then case outerCallNamesUsing target outer rest of {
          Nothing -> Nothing;
          Just names -> Just ((:) name names)
        }
        else Nothing;
      _ -> Nothing
    }
  };
  commonCalls :: XName -> Int -> Map XName Int -> UseTree -> CommonCalls;
  commonCalls target arity outer = commonCallsUsing target arity (\name -> M.member compareName name outer);
  commonCallsUsing target arity outer tree =
    if useCount target tree == 0
    then NoCommonCalls
    else case useApplications [] tree of {
      (,) function arguments -> case useTerm function of {
        XEVar name ->
          if eqName target name
          then if L.length arguments == arity
               then case outerCallNamesUsing target outer arguments of {
                 Just names -> CommonCalls names;
                 Nothing -> DifferentCalls
               }
               else DifferentCalls
          else commonChildCallsUsing target arity outer tree;
        _ -> commonChildCallsUsing target arity outer tree
      }
    };
  commonChildCalls :: XName -> Int -> Map XName Int -> UseTree -> CommonCalls;
  commonChildCalls target arity outer = commonChildCallsUsing target arity (\name -> M.member compareName name outer);
  commonChildCallsUsing target arity outer tree =
    let { collect = commonCallsUsing target arity outer;
          combine values = L.foldl mergeCommonCalls NoCommonCalls (L.map collect values)
    } in case useChildren tree of {
      UseLeaf -> DifferentCalls;
      UseAbs _ body -> collect body;
      UseApp function argument -> combine ((:) function ((:) argument []));
      UseLet _ value body -> combine ((:) value ((:) body []));
      UseRec definitions body -> combine ((:) body (L.map L.snd definitions));
      UseCase subject alternatives -> combine ((:) subject (L.map L.snd alternatives))
    };
  contractCommonCalls :: XName -> UseTree -> Fresh UseTree;
  contractCommonCalls target tree =
    if useCount target tree == 0
    then freshPure tree
    else case useApplications [] tree of {
      (,) function _ -> case useTerm function of {
        XEVar name -> if eqName target name then freshPure function
                      else mapUseChildren (contractCommonCalls target) tree;
        _ -> mapUseChildren (contractCommonCalls target) tree
      }
    };
  -- Arguments are existing variables, so beta substitution is non-demanding.
  -- Expose them immediately: an enclosing binding must see the actual common
  -- evidence before its ordinary lambda inliner can duplicate computations.
  specializeCommonParameters :: UseTree -> [] XName -> Fresh UseTree;
  specializeCommonParameters value arguments = case arguments of {
    [] -> freshPure value;
    (:) argument rest -> case useChildren value of {
      UseAbs parameter body -> do {
        replaced <- substituteUsed parameter (XEVar argument) body;
        specializeCommonParameters replaced rest
      };
      _ -> freshPure value
    }
  };
  -- Prefix and closed-atom common-call specialization reserved for SAT
  -- recursive wrappers (`\staticArgs -> letrec r = ... in r`). Keeps legacy
  -- CommonCalls, negativeCalls, and exact-arity non-SAT behavior untouched.
  data CommonSatCalls = NoCommonSatCalls | CommonSatCalls ([] XErased) | DifferentSatCalls;
  isSatRecursiveBody :: XErased -> Bool;
  isSatRecursiveBody expr = case expr of {
    XELetRec ((:) ((,) r _) []) (XEVar other) -> eqName r other;
    _ -> False
  };
  isSatRecursiveValue :: XErased -> Bool;
  isSatRecursiveValue expr = case lambdas expr of {
    (,) [] _ -> False;
    (,) _ inner -> isSatRecursiveBody inner
  };
  alphaEqAlts :: IntMap Int -> IntMap Int -> Int -> [] XErasedAlternative -> [] XErasedAlternative -> Bool;
  alphaEqAlts leftEnv rightEnv depth left right = case (,) left right of {
    (,) [] [] -> True;
    (,) ((:) (XErasedAlternative p1 b1) r1) ((:) (XErasedAlternative p2 b2) r2) ->
      case (,) p1 p2 of {
        (,) (XConstructorPattern c1 ns1) (XConstructorPattern c2 ns2) ->
          eqString c1 c2 &&
          matchMaybeBinders leftEnv rightEnv depth ns1 ns2 b1 b2 &&
          alphaEqAlts leftEnv rightEnv depth r1 r2;
        (,) (XDefaultPattern m1) (XDefaultPattern m2) ->
          matchMaybeBinders leftEnv rightEnv depth [m1] [m2] b1 b2 &&
          alphaEqAlts leftEnv rightEnv depth r1 r2;
        _ -> False
      };
    _ -> False
  };
  matchMaybeBinders :: IntMap Int -> IntMap Int -> Int -> [] (Maybe XName) -> [] (Maybe XName) -> XErased -> XErased -> Bool;
  matchMaybeBinders leftEnv rightEnv depth left right b1 b2 = case (,) left right of {
    (,) [] [] -> alphaEqErased leftEnv rightEnv depth b1 b2;
    (,) ((:) Nothing r1) ((:) Nothing r2) -> matchMaybeBinders leftEnv rightEnv depth r1 r2 b1 b2;
    (,) ((:) (Just a) r1) ((:) (Just b) r2) ->
      matchMaybeBinders
        (IM.insert (nameId a) depth leftEnv)
        (IM.insert (nameId b) depth rightEnv)
        (depth + 1) r1 r2 b1 b2;
    _ -> False
  };
  alphaEqErased :: IntMap Int -> IntMap Int -> Int -> XErased -> XErased -> Bool;
  alphaEqErased leftEnv rightEnv depth left right = case (,) left right of {
    (,) (XEVar a) (XEVar b) -> case (,) (IM.lookup (nameId a) leftEnv) (IM.lookup (nameId b) rightEnv) of {
      (,) (Just d1) (Just d2) -> d1 == d2;
      (,) Nothing Nothing -> eqName a b;
      _ -> False
    };
    (,) (XEAbs a ba) (XEAbs b bb) ->
      alphaEqErased (IM.insert (nameId a) depth leftEnv) (IM.insert (nameId b) depth rightEnv) (depth + 1) ba bb;
    (,) (XEApp f1 a1) (XEApp f2 a2) ->
      alphaEqErased leftEnv rightEnv depth f1 f2 && alphaEqErased leftEnv rightEnv depth a1 a2;
    (,) (XECase s1 alts1) (XECase s2 alts2) ->
      alphaEqErased leftEnv rightEnv depth s1 s2 && alphaEqAlts leftEnv rightEnv depth alts1 alts2;
    (,) (XEInt a) (XEInt b) -> a == b;
    (,) (XEBool a) (XEBool b) -> a == b;
    (,) (XEString a) (XEString b) -> eqString a b;
    (,) (XEPrimitive p) (XEPrimitive q) -> P.primitiveCode p == P.primitiveCode q;
    (,) (XEConstructor c) (XEConstructor d) -> eqString c d;
    _ -> False
  };
  equalCommonAtom :: XErased -> XErased -> Bool;
  equalCommonAtom left right = case (,) left right of {
    (,) (XEVar a) (XEVar b) -> eqName a b;
    (,) (XEPrimitive p) (XEPrimitive q) -> P.primitiveCode p == P.primitiveCode q;
    (,) (XEConstructor c) (XEConstructor d) -> eqString c d;
    (,) (XEAbs _ _) (XEAbs _ _) -> alphaEqErased IM.empty IM.empty 0 left right;
    _ -> False
  };
  isCommonStaticAtom :: UseTree -> Bool;
  isCommonStaticAtom argument = case useTerm argument of {
    XEPrimitive _ -> True;
    XEConstructor _ -> True;
    fn@(XEAbs _ _) -> IM.null (countIndex argument) && remainingSize 16 fn >= 0;
    _ -> False
  };
  sameCallTerms :: [] XErased -> [] XErased -> Bool;
  sameCallTerms left right = case left of {
    [] -> L.null right;
    (:) a rest -> case right of {
      [] -> False;
      (:) b more -> equalCommonAtom a b && sameCallTerms rest more
    }
  };
  mergeCommonSatCalls :: CommonSatCalls -> CommonSatCalls -> CommonSatCalls;
  mergeCommonSatCalls left right = case left of {
    DifferentSatCalls -> DifferentSatCalls;
    NoCommonSatCalls -> right;
    CommonSatCalls terms -> case right of {
      DifferentSatCalls -> DifferentSatCalls;
      NoCommonSatCalls -> left;
      CommonSatCalls others -> if sameCallTerms terms others then left else DifferentSatCalls
    }
  };
  outerSatCallAtoms :: XName -> (XName -> Bool) -> [] UseTree -> Maybe ([] XErased);
  outerSatCallAtoms target outer arguments = case arguments of {
    [] -> Just [];
    (:) argument rest -> case useTerm argument of {
      XEVar name ->
        if L.not (eqName target name) && outer name
        then case outerSatCallAtoms target outer rest of {
          Nothing -> Nothing;
          Just terms -> Just ((:) (XEVar name) terms)
        }
        else Nothing;
      term ->
        if isCommonStaticAtom argument
        then case outerSatCallAtoms target outer rest of {
          Nothing -> Nothing;
          Just terms -> Just ((:) term terms)
        }
        else Nothing
    }
  };
  commonSatCallsUsing :: XName -> Int -> (XName -> Bool) -> UseTree -> CommonSatCalls;
  commonSatCallsUsing target arity outer tree =
    if useCount target tree == 0
    then NoCommonSatCalls
    else case useApplications [] tree of {
      (,) function arguments -> case useTerm function of {
        XEVar name ->
          if eqName target name
          then if L.length arguments >= arity
               then case outerSatCallAtoms target outer (L.take arity arguments) of {
                 Just terms ->
                   L.foldl mergeCommonSatCalls (CommonSatCalls terms)
                     (L.map (commonSatCallsUsing target arity outer) (L.drop arity arguments));
                 Nothing -> DifferentSatCalls
               }
               else DifferentSatCalls
          else commonSatChildCallsUsing target arity outer tree;
        _ -> commonSatChildCallsUsing target arity outer tree
      }
    };
  commonSatChildCallsUsing :: XName -> Int -> (XName -> Bool) -> UseTree -> CommonSatCalls;
  commonSatChildCallsUsing target arity outer tree =
    let { collect = commonSatCallsUsing target arity outer;
          combine values = L.foldl mergeCommonSatCalls NoCommonSatCalls (L.map collect values)
    } in case useChildren tree of {
      UseLeaf -> DifferentSatCalls;
      UseAbs _ body -> collect body;
      UseApp function argument -> combine ((:) function ((:) argument []));
      UseLet _ value body -> combine ((:) value ((:) body []));
      UseRec definitions body -> combine ((:) body (L.map L.snd definitions));
      UseCase subject alternatives -> combine ((:) subject (L.map L.snd alternatives))
    };
  contractSatCommonCalls :: XName -> Int -> UseTree -> Fresh UseTree;
  contractSatCommonCalls target arity tree =
    if useCount target tree == 0
    then freshPure tree
    else case useApplications [] tree of {
      (,) function arguments -> case useTerm function of {
        XEVar name -> if eqName target name then do {
                        rest <- L.mapM (contractSatCommonCalls target arity) (L.drop arity arguments);
                        freshPure (L.foldl useApp function rest)
                      }
                      else mapUseChildren (contractSatCommonCalls target arity) tree;
        _ -> mapUseChildren (contractSatCommonCalls target arity) tree
      }
    };
  specializeSatParameters :: UseTree -> [] XErased -> Fresh UseTree;
  specializeSatParameters value arguments = case arguments of {
    [] -> freshPure value;
    (:) argument rest -> case useChildren value of {
      UseAbs parameter body -> do {
        replaced <- substituteUsed parameter argument body;
        specializeSatParameters replaced rest
      };
      _ -> freshPure value
    }
  };
  specializeSharedValue :: XName -> UseTree -> UseTree -> Fresh (Maybe UseTree);
  specializeSharedValue name value body = case lambdas (useTerm value) of {
    (,) [] _ -> freshPure Nothing;
    (,) parameters inner ->
      if useCount name body < 1
      then freshPure Nothing
      else if isSatRecursiveBody inner
      then case commonSatCallsUsing name (L.length parameters) (\wanted -> usesName wanted body) body of {
        CommonSatCalls arguments -> do {
          result <- contractSatCommonCalls name (L.length parameters) body;
          specialized <- specializeSatParameters value arguments;
          freshPure (Just (useLet name specialized result))
        };
        _ -> freshPure Nothing
      }
      else case commonCallsUsing name (L.length parameters) (\wanted -> usesName wanted body) body of {
        CommonCalls arguments -> do {
          result <- contractCommonCalls name body;
          specialized <- specializeCommonParameters value arguments;
          freshPure (Just (useLet name specialized result))
        };
        _ -> freshPure Nothing
      }
  };
  -- When checked = True, unwind a full contiguous UseLet prefix on the RHS
  -- via strict tail-recursive frame accumulation + rebuildSpineFrames (O(1) stack)
  -- so deep dictionary chains do not stall at one let per iteration.
  unwindCheckedLetRhs :: XName -> UseTree -> UseTree -> UseTree;
  unwindCheckedLetRhs name body value =
    let {
      peel revFrames val =
        seq revFrames
          (case useChildren val of {
             UseLet n v rest ->
               if L.not (usesName n body) && L.not (eqName n name)
               then peel ((:) (FrameLet n v) revFrames) rest
               else rebuildSpineFrames (useLet name val body) revFrames;
             _ -> rebuildSpineFrames (useLet name val body) revFrames
           })
    } in
    peel [] value;
  rewriteOrdinaryLet :: Bool -> UseTree -> XName -> UseTree -> UseTree -> Fresh UseTree;
  rewriteOrdinaryLet checked tree name value body =
        let {
          uses = useCount name body
        } in
        if (uses == 0)
        then freshPure body
        else if smallValue (useTerm value)
             then substituteUsed name (useTerm value) body
             else if uses == 1 &&
                     (singleUseIOPath name False body || singleUseBranchPath name False body)
                  then substituteUsed name (useTerm value) body
                  else case useChildren value of {
                    UseAbs _ _ ->
                      if (uses == 1)
                      then substituteUsed name (useTerm value) body
                      else freshPure tree;
                    UseLet inner a b ->
                      if checked
                      then freshPure (unwindCheckedLetRhs name body value)
                      else freshPure (useLet inner a (useLet name b body));
                    UseRec ((:) ((,) r rhs) []) result ->
                      case useTerm result of {
                        XEVar other ->
                          if eqName r other
                          then do {
                                 replaced <- copyInt (IM.singleton (nameId r) (XEVar name)) (useTerm rhs);
                                 freshPure (useRec ((:) ((,) name (indexUses replaced)) []) body)
                               }
                          else freshPure tree;
                        _ -> freshPure tree
                      };
                    _ -> freshPure tree
                  };
  -- Collect two integer summands which depend on the very same binder.
  -- Signed machine Int addition and multiplication wrap. Retain the operand
  -- even for a zero coefficient so that forcing a failing binder still fails.
  intSummand :: XErased -> Maybe ((,,) XName Int Int);
  intSummand term = let {
    withOffset value offset = case value of {
      XEVar name -> Just ((,,) name 1 offset);
      XEApp (XEApp (XEPrimitive PMulInt) (XEVar name)) (XEInt factor) -> Just ((,,) name factor offset);
      _ -> Nothing
    }
  } in case term of {
    XEApp (XEApp (XEPrimitive PAddInt) value) (XEInt offset) -> withOffset value offset;
    XEApp (XEApp (XEPrimitive PAddInt) (XEInt offset)) value -> withOffset value offset;
    _ -> withOffset term 0
  };
  affineIntTerm name scale offset = translated offset (if scale == 1 then XEVar name
    else XEApp (XEApp (XEPrimitive PMulInt) (XEVar name)) (XEInt scale));
  addIntSummands create left right = case left of {
    Just ((,,) name factor offset) -> case right of {
      Just ((,,) other otherFactor otherOffset) -> if eqName name other
        then Just (create name (factor + otherFactor) (offset + otherOffset)) else Nothing;
      Nothing -> Nothing
    };
    Nothing -> Nothing
  };
  combineIntSummands :: XErased -> XErased -> Maybe XErased;
  combineIntSummands left right = addIntSummands affineIntTerm (intSummand left) (intSummand right);
  -- Push an application past floated lets/letrecs via strict tail-recursive
  -- frame accumulation + rebuildSpineFrames (O(1) C stack) and immediately
  -- contract any exposed lambda (or PAddInt summand) in one pass.
  applyCheckedApp :: UseTree -> UseTree -> UseTree;
  applyCheckedApp function argument =
    let {
      peel revFrames fn =
        seq revFrames
          (case useChildren fn of {
             UseLet name value body ->
               if L.not (usesName name argument)
               then peel ((:) (FrameLet name value) revFrames) body
               else rebuildSpineFrames (useApp fn argument) revFrames;
             UseRec bindings body ->
               if L.all (\((,) name _) -> L.not (usesName name argument)) bindings
               then peel ((:) (FrameRec bindings) revFrames) body
               else rebuildSpineFrames (useApp fn argument) revFrames;
             UseAbs name body ->
               rebuildSpineFrames (useLet name argument body) revFrames;
             UseApp operator left ->
               case useTerm operator of {
                 XEPrimitive PAddInt ->
                   case combineIntSummands (useTerm left) (useTerm argument) of {
                     Just reduced -> rebuildSpineFrames (indexUses reduced) revFrames;
                     Nothing -> rebuildSpineFrames (useApp fn argument) revFrames
                   };
                 _ -> rebuildSpineFrames (useApp fn argument) revFrames
               };
             _ -> rebuildSpineFrames (useApp fn argument) revFrames
           })
    } in
    peel [] function;
  rewriteUsed :: UseTree -> Fresh UseTree;
  rewriteUsed = rewriteUsedFor False;
  rewriteUsedFor checked tree =
    case useChildren tree of {
      UseApp function argument ->
        case useChildren function of {
          UseAbs name body -> freshPure (useLet name argument body);
          UseLet name value body ->
            if checked
            then freshPure (applyCheckedApp function argument)
            else freshPure (useLet name value (useApp body argument));
          UseRec bindings body ->
            if checked
            then freshPure (applyCheckedApp function argument)
            else freshPure (useRec bindings (useApp body argument));
          UseApp operator left -> if checked then case useTerm operator of {
            XEPrimitive PAddInt -> case combineIntSummands (useTerm left) (useTerm argument) of {
              Just reduced -> freshPure (indexUses reduced);
              Nothing -> freshPure tree
            };
            _ -> freshPure tree
          } else freshPure tree;
          _ -> freshPure tree
        };
      UseLet name value body -> do {
        shared <- specializeSharedValue name value body;
        case shared of {
          Just result -> freshPure result;
          Nothing -> rewriteOrdinaryLet checked tree name value body
        }
      };
      UseRec bindings body ->
        let {
          group = L.foldlStrict (\acc ((,) name _) -> IS.insert (nameId name) acc) IS.empty bindings;
          counts = bindingCountIndex bindings body;
          freeOfGroup value = IM.allWithKey (\k _ -> IS.notMember k group) (countIndex value);
          expandable =
            L.filter
              (\((,) name value) ->
                 (smallValue (useTerm value) &&
                  (L.not checked || L.not (branchesToFreeValues value) ||
                   (case IM.lookup (nameId name) counts of { Just (UseCount _ n) -> n < 2; Nothing -> True })) &&
                  freeOfGroup value))
              bindings
        } in
        if L.null bindings
        then freshPure body
        else if L.null expandable
        then freshPure tree
        else let {
               names = L.foldlStrict (\acc ((,) name _) -> IS.insert (nameId name) acc) IS.empty expandable;
               keep = L.filter (\((,) name _) -> IS.notMember (nameId name) names) bindings
             } in
             substituteUsedBindings (if L.null keep then body else useRec keep body) expandable;
      UseCase subject ((:) ((,) (XDefaultPattern optional) body) []) ->
        freshPure (useMaybeLet optional subject body);
      UseCase subject branches ->
        case selectKnownConstructor subject branches of {
          Just selected -> freshPure selected;
          Nothing -> if checked then case selectConditionalConstructors subject branches of {
            Just selected -> freshPure selected;
            Nothing -> freshPure tree
          } else freshPure tree
        };
      _ -> freshPure tree
    };
  passUsed :: UseTree -> Fresh UseTree;
  passUsed tree =
    do {
      normalized <- mapUseChildren passUsed tree;
      rewriteUsed normalized
    };
  -- Build use indices for normalized results directly. An initial indexed copy
  -- of the input is unnecessary: its counts are never consulted by this walk.
  passRaw :: XErased -> Fresh UseTree;
  passRaw expression =
    do {
      normalized <-
        case expression of {
          XEAbs name body ->
            do {
              result <- passRaw body;
              freshPure (useAbs name result)
            };
          XEApp function argument ->
            do {
              a <- passRaw function;
              b <- passRaw argument;
              freshPure (useApp a b)
            };
          XELet name value body ->
            do {
              a <- passRaw value;
              b <- passRaw body;
              freshPure (useLet name a b)
            };
          XELetRec bindings body ->
            do {
              values <-
                traverseFresh
                  (\((,) name value) ->
                     do {
                       result <- passRaw value;
                       freshPure ((,) name result)
                     })
                  bindings;
              result <- passRaw body;
              freshPure (useRec values result)
            };
          XECase subject alternatives ->
            do {
              value <- passRaw subject;
              branches <-
                traverseFresh
                  (\(XErasedAlternative pattern body) ->
                     do {
                       result <- passRaw body;
                       freshPure ((,) pattern result)
                     })
                  alternatives;
              freshPure (useCase value branches)
            };
          _ -> freshPure (indexUses expression)
        };
      rewriteUsed normalized
    };
  pass :: XErased -> Fresh XErased;
  pass expression =
    do {
      result <- passRaw expression;
      freshPure (useTerm result)
    };
  -- This route is reserved for finite checked input, after the optimizer's
  -- initial copy establishes globally unique binders. Legacy raw/partial tree
  -- entry points above retain their original traversal and demand behavior.
  -- A variable passed as an argument is used as a value. A callee whose
  -- first argument is not an outer variable also fails commonCalls at every
  -- positive arity. Scope-aware traversal excludes locally bound witnesses.
  negativeCalls :: UseTree -> Set XName;
  negativeCalls tree = negativeCallsIn (useCounts tree) tree;
  negativeCallsIn outer tree =
    case useChildren tree of {
      UseLeaf -> S.empty;
      UseAbs name body -> S.delete compareName name (negativeCallsIn outer body);
      UseApp function argument ->
        let { nested = S.union compareName (negativeCallsIn outer function) (negativeCallsIn outer argument) } in
        case useTerm argument of {
          XEVar argumentName -> let { passed = S.insert compareName argumentName nested } in
            case useTerm function of {
              XEVar name -> if M.member compareName argumentName outer then passed
                else S.insert compareName name passed;
              _ -> passed
            };
          _ -> case useTerm function of {
            XEVar name -> S.insert compareName name nested;
            _ -> nested
          }
        };
      UseLet name value body ->
        S.union compareName (negativeCallsIn outer value)
          (S.delete compareName name (negativeCallsIn outer body));
      UseRec bindings body ->
        S.difference compareName
          (S.unions compareName ((:) (negativeCallsIn outer body) (L.map (\entry -> negativeCallsIn outer (L.snd entry)) bindings)))
          (S.fromList compareName (L.map L.fst bindings));
      UseCase subject alternatives ->
        S.union compareName (negativeCallsIn outer subject)
          (S.unions compareName
             (L.map
                (\((,) pattern body) ->
                   S.difference compareName (negativeCallsIn outer body)
                     (S.fromList compareName (X.patternNames pattern)))
                alternatives))
    };
  -- A queried negative call is always a free use. Use the existing subtree
  -- counts to visit only paths where that particular name can survive.
  negativeMember :: Map XName Int -> XName -> UseTree -> Bool;
  negativeMember outer = negativeMemberUsing (\name -> M.member compareName name outer);
  negativeMemberUsing outer target tree = negativeMemberWith False outer target tree;
  -- A free name in a checked abstraction is free in its body. In an
  -- application or an unshadowed let, a miss on one child proves that the
  -- other contains it. Carry this fact down long spines without looking up
  -- the same free name in every enclosing Patricia tree.
  negativeMemberWith checked outer target tree = let {
    walk present branch = (present || usesName target branch) && (case useChildren branch of {
      UseLeaf -> False;
      UseAbs _ body -> walk checked body;
      UseApp function argument -> let {
        headWitness = case useTerm argument of {
          XEVar name -> eqName name target || (case useTerm function of {
            XEVar called -> eqName called target && L.not (outer name);
            _ -> False
          });
          _ -> case useTerm function of { XEVar called -> eqName called target; _ -> False }
        }
      } in headWitness || siblings function argument;
      UseLet name value body ->
        if checked then if eqName name target then walk True value else siblings value body
        else walk False value || (L.not (eqName name target) && walk False body);
      UseRec bindings body -> walk False body || L.any (\entry -> walk False (L.snd entry)) bindings;
      UseCase subject alternatives -> walk False subject ||
        L.any (\entry -> L.not (L.any (eqName target) (X.patternNames (L.fst entry))) &&
          walk False (L.snd entry)) alternatives
    });
    siblings left right =
      if checked then if usesName target left then walk True left || walk False right
                      else walk True right
      else walk False left || walk False right
  } in walk False tree;
  -- Keep exact counts through three occurrences, with four meaning "many".
  -- This extra root summary leaves the public UseTree's 0/1/many contract
  -- unchanged. It is built once at a boundary, then updated by substitution.
  mergePendingUses a b = M.unionWith compareName (\x y -> L.min 4 (x + y)) a b;
  limitedUses tree = case useChildren tree of {
    UseLeaf -> useCounts tree;
    UseAbs name body -> M.delete compareName name (limitedUses body);
    UseApp function argument -> mergePendingUses (limitedUses function) (limitedUses argument);
    UseLet name value body -> mergePendingUses (limitedUses value)
      (M.delete compareName name (limitedUses body));
    UseRec bindings body -> deleteUses (L.map L.fst bindings)
      (L.foldl (\counts entry -> mergePendingUses counts (limitedUses (L.snd entry))) (limitedUses body) bindings);
    UseCase subject alternatives -> L.foldl
      (\counts entry -> mergePendingUses counts
        (deleteUses (X.patternNames (L.fst entry)) (limitedUses (L.snd entry))))
      (limitedUses subject) alternatives
  };
  -- The base skeleton is immutable. Entries are already fresh-copied at the
  -- original inner-to-outer let decision, never when materializing. Counts and
  -- witnesses describe the effective expanded body, not just the skeleton.
  -- A queue supplies a distinct copy for every occurrence, in original DFS
  -- order. No binder identity is shared between several substitutions.
  data PendingBody = PendingBody UseTree (Map XName ([] UseTree)) (Map XName Int) (Set XName);
  pendingCounts :: PendingBody -> Map XName Int;
  pendingCounts (PendingBody _ _ counts _) = M.map (L.min 2) counts;
  pendingLimitedCounts (PendingBody _ _ counts _) = counts;
  pendingCalls :: PendingBody -> Set XName;
  pendingCalls (PendingBody _ _ _ calls) = calls;
  beginPending :: UseTree -> PendingBody;
  beginPending body = PendingBody body M.empty (limitedUses body) (negativeCalls body);
  -- Expand each delayed occurrence once, including outer replacements inside
  -- earlier copied RHSs. Scope uniqueness makes masking unnecessary: a copied
  -- RHS cannot mention an eliminated inner let's binder. The dependency graph
  -- therefore points strictly outward and is acyclic. No rewrite or Fresh
  -- action runs during this walk; freshly exposed redexes wait for the next pass.
  materializeBody :: Map XName ([] UseTree) -> UseTree -> (,) UseTree (Map XName ([] UseTree));
  materializeBody = materializeBodyWith False;
  -- Each pending binder is globally fresh on the checked route. Its free
  -- occurrences are indexed on the normalized use tree. A disjoint subtree
  -- consumes no replacement and can be returned with all cached uses intact.
  shareMaterialized replacements tree = let { counts = countIndex tree;
    overlapsReplacements = M.foldrWithKey (\name _ found -> IM.member (nameId name) counts || found) False replacements;
    overlapsCounts = IM.foldrWithKey (\_ (UseCount name _) found -> M.member compareName name replacements || found) False counts
  } in M.null replacements || IM.null counts || L.not
    (if M.size replacements <= IM.size counts then overlapsReplacements else overlapsCounts);
  materializeBodyWith checked replacements tree =
    if checked && shareMaterialized replacements tree then (,) tree replacements else
    case useChildren tree of {
      UseLeaf -> case useTerm tree of {
        XEVar name -> case M.lookup compareName name replacements of {
          Just ((:) value rest) -> materializeBodyWith checked
            (if checked && L.null rest then M.delete compareName name replacements
             else M.insert compareName name rest replacements) value;
          _ -> (,) tree replacements
        };
        _ -> (,) tree replacements
      };
      UseAbs name body -> let { next = materializeBodyWith checked replacements body }
        in (,) (useAbs name (L.fst next)) (L.snd next);
      UseApp function argument -> let {
        first = materializeBodyWith checked replacements function;
        next = materializeBodyWith checked (L.snd first) argument
      } in (,) (useApp (L.fst first) (L.fst next)) (L.snd next);
      UseLet name value body -> let {
        first = materializeBodyWith checked replacements value;
        next = materializeBodyWith checked (L.snd first) body
      } in (,) (useLet name (L.fst first) (L.fst next)) (L.snd next);
      UseRec bindings body -> let {
        first = materializePairsWith checked replacements bindings;
        next = materializeBodyWith checked (L.snd first) body
      } in (,) (useRec (L.fst first) (L.fst next)) (L.snd next);
      UseCase subject alternatives -> let {
        first = materializeBodyWith checked replacements subject;
        next = materializePairsWith checked (L.snd first) alternatives
      } in (,) (useCase (L.fst first) (L.fst next)) (L.snd next)
    };
  materializePairs = materializePairsWith False;
  materializePairsWith :: forall a. Bool -> Map XName ([] UseTree) -> [] ((,) a UseTree) ->
    (,) ([] ((,) a UseTree)) (Map XName ([] UseTree));
  materializePairsWith checked replacements entries = case entries of {
    [] -> (,) [] replacements;
    (:) ((,) key value) rest -> let {
      first = materializeBodyWith checked replacements value;
      next = materializePairsWith checked (L.snd first) rest
    } in (,) ((:) ((,) key (L.fst first)) (L.fst next)) (L.snd next)
  };
  intMapDisjoint :: forall a b. IntMap a -> IntMap b -> Bool;
  intMapDisjoint left right = IM.disjoint left right;
  materializeBodyInt :: IntMap ([] UseTree) -> UseTree -> (,) UseTree (IntMap ([] UseTree));
  materializeBodyInt replacements tree =
    seq replacements
      (if intMapDisjoint replacements (countIndex tree)
       then (,) tree replacements
       else case useChildren tree of {
         UseLeaf ->
           case useTerm tree of {
             XEVar name ->
               let { key = nameId name } in
               case IM.lookup key replacements of {
                 Just ((:) value rest) ->
                   let {
                     nextRep =
                       if L.null rest then IM.delete key replacements else IM.insert key rest replacements
                   } in
                   seq nextRep (materializeBodyInt nextRep value);
                 _ -> (,) tree replacements
               };
             _ -> (,) tree replacements
           };
         UseAbs name body ->
           case materializeBodyInt replacements body of {
             (,) nextBody nextRep -> (,) (useAbs name nextBody) nextRep
           };
         UseApp function argument ->
           case materializeBodyInt replacements function of {
             (,) fn rem1 ->
               case materializeBodyInt rem1 argument of {
                 (,) arg rem2 -> (,) (useApp fn arg) rem2
               }
           };
         UseLet name value body ->
           case materializeBodyInt replacements value of {
             (,) val rem1 ->
               case materializeBodyInt rem1 body of {
                 (,) rest rem2 -> (,) (useLet name val rest) rem2
               }
           };
         UseRec bindings body ->
           case materializePairsInt replacements bindings of {
             (,) nextBindings rem1 ->
               case materializeBodyInt rem1 body of {
                 (,) rest rem2 -> (,) (useRec nextBindings rest) rem2
               }
           };
         UseCase subject alternatives ->
           case materializeBodyInt replacements subject of {
             (,) subj rem1 ->
               case materializePairsInt rem1 alternatives of {
                 (,) alts rem2 -> (,) (useCase subj alts) rem2
               }
           }
       });
  materializePairsInt :: forall a. IntMap ([] UseTree) -> [] ((,) a UseTree) ->
    (,) ([] ((,) a UseTree)) (IntMap ([] UseTree));
  materializePairsInt replacements entries =
    let {
      go rem remaining acc =
        seq rem
          (case remaining of {
             [] -> (,) (L.reverse acc) rem;
             (:) ((,) key value) rest ->
               case materializeBodyInt rem value of {
                 (,) val rem1 -> go rem1 rest ((:) ((,) key val) acc)
               }
           })
    } in
    go replacements entries [];
  materializePending :: PendingBody -> UseTree;
  materializePending = materializePendingWith False;
  materializePendingWith checked (PendingBody body replacements _ _) =
    if M.null replacements then body
    else if checked then L.fst (materializeBodyInt (nameMapToIntMap replacements) body)
    else L.fst (materializeBodyWith False replacements body);
  queueSubstitution :: XName -> [] UseTree -> Int -> PendingBody -> PendingBody;
  queueSubstitution name copies uses (PendingBody body replacements counts calls) =
    let { replacement = L.head copies } in
      PendingBody body (M.insert compareName name copies replacements)
        (mergePendingUses (M.delete compareName name counts)
          (M.map (\count -> L.min 4 (count * uses)) (limitedUses replacement)))
        (S.union compareName (S.delete compareName name calls) (negativeCalls replacement));
  delayOwnedLet :: XName -> UseTree -> PendingBody -> Fresh PendingBody;
  delayOwnedLet name value pending = delayLetWith False name value pending
    (M.findWithDefault compareName 0 name (pendingLimitedCounts pending)) (\wanted -> S.member compareName wanted (pendingCalls pending))
    (\copies uses -> queueSubstitution name copies uses pending) beginPending;
  delayLetWith :: forall a. Bool -> XName -> UseTree -> PendingBody -> Int -> (XName -> Bool) ->
    ([] UseTree -> Int -> a) -> (UseTree -> a) -> Fresh a;
  delayLetWith checked name value pending uses witnessed queue begin =
    let {
      eligible = case useTerm value of {
        XEAbs _ _ ->
          -- The ordinary inliner copies a single-use lambda even when its
          -- body is large. A witnessed non-specializable call lets the
          -- checked pass defer that same copy with its other replacements.
          -- SAT recursive wrappers can still specialize on closed static atoms.
          L.not (isSatRecursiveValue (useTerm value)) &&
          (smallValue (useTerm value) || (checked && uses == 1)) &&
          (uses > 0 && uses < 4 &&
           witnessed name);
        _ -> False
      }
    } in
    if eligible
    then do {
      copies <- traverseFresh (\_ -> copyInt IM.empty (useTerm value)) (L.range 1 uses);
      freshPure (queue (L.map indexUses copies) uses)
    }
    else do {
      let { body = materializePendingWith checked pending };
      result <- rewriteUsed (useLet name value body);
      freshPure (begin result)
    };
  -- The checked pass owns every binder after its initial fresh copy. An
  -- already-saturated action used only as another bind's continuation body
  -- can move there with its original binders and exact execution order.
  sequenceSingleAction :: XName -> UseTree -> UseTree -> Maybe UseTree;
  sequenceSingleAction name value body = case useTerm value of {
    XEApp (XEApp (XEPrimitive PIOBind) _) _ -> case useChildren body of {
      UseApp function continuation -> case (,) (useTerm function) (useChildren continuation) of {
        (,) (XEApp (XEPrimitive PIOBind) _) (UseAbs arg result) -> case useTerm result of {
          XEVar wanted -> if eqName name wanted && L.not (eqName name arg) &&
            L.not (usesName arg value)
            then Just (useApp function (useAbs arg value)) else Nothing;
          _ -> Nothing
        };
        _ -> Nothing
      };
      _ -> Nothing
    };
    _ -> Nothing
  };
  -- The caller has established exactly one use in the fully indexed body.
  -- An immediate case demands its scrutinee there. Reduce the sole use
  -- only when the constructor and selected branch are already known.
  moveSingleUse :: XName -> UseTree -> UseTree -> Maybe UseTree;
  moveSingleUse name value body = case useChildren body of {
    UseCase subject branches -> case useTerm subject of {
      XEVar wanted -> if eqName name wanted then case selectKnownConstructor value branches of {
        Just selected -> Just selected;
        Nothing -> selectConditionalConstructors value branches
      } else Nothing;
      _ -> Nothing
    };
    _ -> sequenceSingleAction name value body
  };
  -- Index queued and retained trees by their free binder identities so
  -- checked spine queries visit only trees that actually mention a binder.
  data SpineReplacement = RepeatReplacement UseTree | QueuedReplacements ([] UseTree);
  data SpineFrame = FrameLet XName UseTree | FrameRec ([] ((,) XName UseTree));
  data CheckedStats = CheckedStats UseTree IntSet (IntMap ([] ((,) Int UseTree)));
  beginStats :: UseTree -> CheckedStats;
  beginStats body = CheckedStats body IS.empty IM.empty;
  maskStats :: Int -> CheckedStats -> CheckedStats;
  maskStats boundId (CheckedStats base removed added) =
    let {
      nextRemoved = IS.insert boundId removed;
      nextAdded = IM.delete boundId added
    } in
    seq nextRemoved (seq nextAdded (CheckedStats base nextRemoved nextAdded));
  addStatsFromCounts :: (Int -> Bool) -> (,) Int UseTree ->
                        IntMap ([] ((,) Int UseTree)) -> IntMap UseCount ->
                        IntMap ([] ((,) Int UseTree));
  addStatsFromCounts skip entry initial (IntMap countTree) =
    let {
      single = (:) entry [];
      addKey acc varId =
        if skip varId
        then acc
        else let {
               updated =
                 case IM.lookup varId acc of {
                   Nothing -> IM.insert varId single acc;
                   Just old ->
                     let { nextList = (:) entry old } in
                     seq nextList (IM.insert varId nextList acc)
                 }
             } in
             seq updated updated;
      walk acc tree =
        seq acc
          (case tree of {
             IntMapNil -> acc;
             IntMapTip varId _ -> addKey acc varId;
             IntMapBin _ _ left right ->
               let { afterLeft = walk acc left } in
               seq afterLeft (walk afterLeft right)
           })
    } in
    walk initial countTree;
  updateStats :: Int -> Int -> UseTree -> CheckedStats -> CheckedStats;
  updateStats boundId uses tree (CheckedStats base removed added) =
    seq uses
      (let {
         nextRemoved = IS.insert boundId removed;
         cleared = IM.delete boundId added;
         nextAdded = addStatsFromCounts (\_ -> False) ((,) uses tree) cleared (countIndex tree)
       } in
       seq nextRemoved (seq nextAdded (CheckedStats base nextRemoved nextAdded)));
  updateStatsRec :: [] ((,) XName UseTree) -> CheckedStats -> CheckedStats;
  updateStatsRec bindings (CheckedStats base removed added) =
    case bindings of {
      [] -> CheckedStats base removed added;
      (:) ((,) name tree) [] ->
        let {
          boundId = nameId name;
          nextRemoved = IS.insert boundId removed;
          cleared = IM.delete boundId added;
          nextAdded = addStatsFromCounts (\varId -> varId == boundId) ((,) 1 tree) cleared (countIndex tree)
        } in
        seq nextRemoved (seq nextAdded (CheckedStats base nextRemoved nextAdded));
      _ ->
        let {
          bound = L.foldlStrict (\acc ((,) name _) -> IS.insert (nameId name) acc) IS.empty bindings;
          nextRemoved = IS.union bound removed;
          cleared = L.foldlStrict (\acc ((,) name _) -> IM.delete (nameId name) acc) added bindings;
          addBinding acc ((,) _ tree) =
            addStatsFromCounts (\varId -> IS.member varId bound) ((,) 1 tree) acc (countIndex tree);
          nextAdded = L.foldlStrict addBinding cleared bindings
        } in
        seq nextRemoved (seq nextAdded (CheckedStats base nextRemoved nextAdded))
    };
  exactUseCount :: XName -> UseTree -> Int;
  exactUseCount target tree =
    let { known = useCount target tree } in
    if known < 2 then known else
      case useChildren tree of {
        UseLeaf -> known;
        UseAbs _ body -> exactUseCount target body;
        UseApp function argument -> exactUseCount target function + exactUseCount target argument;
        UseLet bound value body ->
          let { first = exactUseCount target value } in
          if eqName target bound then first else first + exactUseCount target body;
        UseRec bindings body ->
          L.foldlStrict (\count entry -> count + exactUseCount target (L.snd entry))
            (exactUseCount target body) bindings;
        UseCase subject alternatives ->
          L.foldlStrict
            (\count entry ->
               if L.any (eqName target) (X.patternNames (L.fst entry))
               then count
               else count + exactUseCount target (L.snd entry))
            (exactUseCount target subject) alternatives
      };
  statsExactCount :: CheckedStats -> XName -> Int;
  statsExactCount (CheckedStats base removed added) target =
    let {
      tid = nameId target;
      baseUses = if IS.member tid removed then 0 else exactUseCount target base;
      addEntries total entries =
        case entries of {
          [] -> total;
          (:) ((,) multiplicity tree) rest ->
            let {
              contribution =
                case IM.lookup tid (countIndex tree) of {
                  Nothing -> 0;
                  Just (UseCount _ count) ->
                    if count <= 1 then count else exactUseCount target tree
                };
              next = total + (multiplicity * contribution)
            } in
            seq next (addEntries next rest)
        }
    } in
    case IM.lookup tid added of {
      Nothing -> baseUses;
      Just entries -> addEntries baseUses entries
    };
  statsCount :: CheckedStats -> XName -> Int;
  statsCount (CheckedStats base removed added) target =
    let {
      tid = nameId target;
      baseUses = if IS.member tid removed then 0 else checkedUseCount base target;
      addEntries total entries =
        if total >= 4 then 4
        else case entries of {
          [] -> total;
          (:) ((,) multiplicity tree) rest ->
            let {
              contribution =
                case IM.lookup tid (countIndex tree) of {
                  Nothing -> 0;
                  Just (UseCount _ count) ->
                    if count <= 1 then count
                    else if multiplicity >= 2 then 2
                    else checkedUseCount tree target
                };
              next = L.min 4 (total + (multiplicity * contribution))
            } in
            seq next (addEntries next rest)
        }
    } in
    if baseUses >= 4 then 4
    else case IM.lookup tid added of {
      Nothing -> baseUses;
      Just entries -> addEntries baseUses entries
    };
  -- This query only sees trees indexed by the checked pass from erased
  -- syntax. Their counts are capped at two and queued substitutions have
  -- nonnegative multiplicity. Public spine operations and imported RHS
  -- caches may contain hand-built states and keep their original count.
  indexedSpineUseClass :: CheckedStats -> XName -> Int;
  indexedSpineUseClass (CheckedStats base removed added) target = let {
    key = nameId target;
    start = if IS.member key removed then 0 else useCount target base;
    total count rows = if count >= 2 then 2 else case rows of {
      [] -> count;
      (:) ((,) weight tree) rest -> let {
        uses = useCount target tree;
        next = if weight == 0 || uses == 0 then count
          else if weight >= 2 then 2 else L.min 2 (count + uses)
      } in seq next (total next rest)
    }
  } in if start >= 2 then 2 else case IM.lookup key added of {
    Nothing -> start; Just rows -> total start rows
  };
  statsWitness :: CheckedStats -> XName -> Bool;
  statsWitness (CheckedStats base removed added) target =
    let {
      tid = nameId target;
      inAdded =
        case IM.lookup tid added of {
          Nothing -> False;
          Just entries ->
            L.any (\((,) _ tree) -> negativeMemberWith True (\n -> usesName n tree) target tree) entries
        }
    } in
    inAdded || (L.not (IS.member tid removed) && negativeMemberWith True (\n -> usesName n base) target base);
  statsRemoved :: CheckedStats -> IntSet;
  statsRemoved (CheckedStats _ removed _) = removed;
  materializeSpineTree :: IntMap SpineReplacement -> UseTree -> (,) UseTree (IntMap SpineReplacement);
  materializeSpineTree replacements tree =
    seq replacements
      (if intMapDisjoint replacements (countIndex tree)
       then (,) tree replacements
       else case useChildren tree of {
         UseLeaf ->
           case useTerm tree of {
             XEVar name ->
               let { key = nameId name } in
               case IM.lookup key replacements of {
                 Just (RepeatReplacement value) -> materializeSpineTree replacements value;
                 Just (QueuedReplacements ((:) value rest)) ->
                   let {
                     nextRep =
                       if L.null rest
                       then IM.delete key replacements
                       else IM.insert key (QueuedReplacements rest) replacements
                   } in
                   seq nextRep (materializeSpineTree nextRep value);
                 _ -> (,) tree replacements
               };
             _ -> (,) tree replacements
           };
         UseAbs name body ->
           case materializeSpineTree replacements body of {
             (,) nextBody nextRep -> (,) (useAbs name nextBody) nextRep
           };
         UseApp function argument ->
           case materializeSpineTree replacements function of {
             (,) fn rem1 ->
               case materializeSpineTree rem1 argument of {
                 (,) arg rem2 -> (,) (useApp fn arg) rem2
               }
           };
         UseLet name value body ->
           case materializeSpineTree replacements value of {
             (,) val rem1 ->
               case materializeSpineTree rem1 body of {
                 (,) rest rem2 -> (,) (useLet name val rest) rem2
               }
           };
         UseRec bindings body ->
           case materializeSpinePairs replacements bindings of {
             (,) nextBindings rem1 ->
               case materializeSpineTree rem1 body of {
                 (,) rest rem2 -> (,) (useRec nextBindings rest) rem2
               }
           };
         UseCase subject alternatives ->
           case materializeSpineTree replacements subject of {
             (,) subj rem1 ->
               case materializeSpinePairs rem1 alternatives of {
                 (,) alts rem2 -> (,) (useCase subj alts) rem2
               }
           }
       });
  materializeSpinePairs :: forall a. IntMap SpineReplacement -> [] ((,) a UseTree) ->
    (,) ([] ((,) a UseTree)) (IntMap SpineReplacement);
  materializeSpinePairs replacements entries =
    let {
      go rem remaining acc =
        seq rem
          (case remaining of {
             [] -> (,) (L.reverse acc) rem;
             (:) ((,) key value) rest ->
               case materializeSpineTree rem value of {
                 (,) val rem1 -> go rem1 rest ((:) ((,) key val) acc)
               }
           })
    } in
    go replacements entries [];
  materializeTreeToTerm :: IntMap SpineReplacement -> UseTree -> (,) XErased (IntMap SpineReplacement);
  materializeTreeToTerm replacements tree =
    seq replacements
      (if intMapDisjoint replacements (countIndex tree)
       then (,) (useTerm tree) replacements
       else case useChildren tree of {
         UseLeaf ->
           case useTerm tree of {
             XEVar name ->
               let { key = nameId name } in
               case IM.lookup key replacements of {
                 Just (RepeatReplacement value) -> materializeTreeToTerm replacements value;
                 Just (QueuedReplacements ((:) value rest)) ->
                   let {
                     nextRep =
                       if L.null rest
                       then IM.delete key replacements
                       else IM.insert key (QueuedReplacements rest) replacements
                   } in
                   seq nextRep (materializeTreeToTerm nextRep value);
                 _ -> (,) (useTerm tree) replacements
               };
             _ -> (,) (useTerm tree) replacements
           };
         UseAbs name body ->
           case materializeTreeToTerm replacements body of {
             (,) nextBody nextRep -> (,) (XEAbs name nextBody) nextRep
           };
         UseApp function argument ->
           case materializeTreeToTerm replacements function of {
             (,) fn rem1 ->
               case materializeTreeToTerm rem1 argument of {
                 (,) arg rem2 -> (,) (XEApp fn arg) rem2
               }
           };
         UseLet name value body ->
           case materializeTreeToTerm replacements value of {
             (,) val rem1 ->
               case materializeTreeToTerm rem1 body of {
                 (,) rest rem2 -> (,) (XELet name val rest) rem2
               }
           };
         UseRec bindings body ->
           case materializePairsToTerm replacements bindings of {
             (,) nextBindings rem1 ->
               case materializeTreeToTerm rem1 body of {
                 (,) rest rem2 -> (,) (XELetRec nextBindings rest) rem2
               }
           };
         UseCase subject alternatives ->
           case materializeTreeToTerm replacements subject of {
             (,) subj rem1 ->
               case materializeAltsToTerm rem1 alternatives of {
                 (,) alts rem2 -> (,) (XECase subj alts) rem2
               }
           }
       });
  materializePairsToTerm :: IntMap SpineReplacement -> [] ((,) XName UseTree) ->
    (,) ([] ((,) XName XErased)) (IntMap SpineReplacement);
  materializePairsToTerm replacements entries =
    let {
      go rem remaining acc =
        seq rem
          (case remaining of {
             [] -> (,) (L.reverse acc) rem;
             (:) ((,) key value) rest ->
               case materializeTreeToTerm rem value of {
                 (,) val rem1 -> go rem1 rest ((:) ((,) key val) acc)
               }
           })
    } in
    go replacements entries [];
  materializeAltsToTerm :: IntMap SpineReplacement -> [] ((,) XPattern UseTree) ->
    (,) ([] XErasedAlternative) (IntMap SpineReplacement);
  materializeAltsToTerm replacements entries =
    let {
      go rem remaining acc =
        seq rem
          (case remaining of {
             [] -> (,) (L.reverse acc) rem;
             (:) ((,) pattern value) rest ->
               case materializeTreeToTerm rem value of {
                 (,) val rem1 -> go rem1 rest ((:) (XErasedAlternative pattern val) acc)
               }
           })
    } in
    go replacements entries [];
  data CheckedSpine = CheckedSpine UseTree ([] SpineFrame) (IntMap SpineReplacement) CheckedStats Bool;
  data BuiltTermFrame = BuiltTermLet XName XErased | BuiltTermRec ([] ((,) XName XErased));
  beginSpine :: UseTree -> CheckedSpine;
  beginSpine body = CheckedSpine body [] IM.empty (beginStats body) False;
  rebuildSpineFrames :: UseTree -> [] SpineFrame -> UseTree;
  rebuildSpineFrames body revFrames =
    L.foldlStrict
      (\acc frame ->
         let {
           next =
             case frame of {
               FrameLet name value -> useLet name value acc;
               FrameRec bindings -> useRec bindings acc
             }
         } in
         seq (countIndex next) next)
      body
      revFrames;
  materializeFrames :: IntMap SpineReplacement -> [] SpineFrame -> UseTree -> (,) UseTree (IntMap SpineReplacement);
  materializeFrames replacements frames base =
    let {
      go rem remaining acc =
        seq rem
          (case remaining of {
             [] ->
               case materializeSpineTree rem base of {
                 (,) body remFinal -> (,) (rebuildSpineFrames body acc) remFinal
               };
             (:) (FrameLet name value) rest ->
               case materializeSpineTree rem value of {
                 (,) val rem1 -> go rem1 rest ((:) (FrameLet name val) acc)
               };
             (:) (FrameRec bindings) rest ->
               case materializeSpinePairs rem bindings of {
                 (,) nextBindings rem1 -> go rem1 rest ((:) (FrameRec nextBindings) acc)
               }
           })
    } in
    go replacements frames [];
  materializeSpine :: CheckedSpine -> UseTree;
  materializeSpine (CheckedSpine base frames replacements _ _) =
    if IM.null replacements
    then rebuildSpineFrames base (L.reverse frames)
    else L.fst (materializeFrames replacements frames base);
  rebuildTermFrames :: XErased -> [] BuiltTermFrame -> XErased;
  rebuildTermFrames body revFrames =
    L.foldlStrict
      (\acc frame ->
         case frame of {
           BuiltTermLet name value -> XELet name value acc;
           BuiltTermRec bindings -> XELetRec bindings acc
         })
      body
      revFrames;
  materializeFramesTerm :: IntMap SpineReplacement -> [] SpineFrame -> UseTree -> (,) XErased (IntMap SpineReplacement);
  materializeFramesTerm replacements frames base =
    let {
      go rem remaining acc =
        seq rem
          (case remaining of {
             [] ->
               case materializeTreeToTerm rem base of {
                 (,) body remFinal -> (,) (rebuildTermFrames body acc) remFinal
               };
             (:) (FrameLet name value) rest ->
               case materializeTreeToTerm rem value of {
                 (,) val rem1 -> go rem1 rest ((:) (BuiltTermLet name val) acc)
               };
             (:) (FrameRec bindings) rest ->
               case materializePairsToTerm rem bindings of {
                 (,) nextBindings rem1 -> go rem1 rest ((:) (BuiltTermRec nextBindings) acc)
               }
           })
    } in
    go replacements frames [];
  materializeSpineTerm :: CheckedSpine -> XErased;
  materializeSpineTerm (CheckedSpine base frames replacements _ _) =
    if IM.null replacements
    then L.foldlStrict
           (\acc frame ->
              case frame of {
                FrameLet name value -> XELet name (useTerm value) acc;
                FrameRec bindings -> XELetRec (L.map (\((,) n v) -> (,) n (useTerm v)) bindings) acc
              })
           (useTerm base)
           (L.reverse frames)
    else L.fst (materializeFramesTerm replacements frames base);
  spineCannotSinkSingleUse :: XName -> CheckedSpine -> Bool;
  spineCannotSinkSingleUse name (CheckedSpine base frames replacements _ _) =
    let {
      walk remaining =
        case remaining of {
          [] ->
            if intMapDisjoint replacements (countIndex base)
            then L.not (singleUseIOPath name False base || singleUseBranchPath name False base)
            else False;
          (:) (FrameRec _) _ -> True;
          (:) (FrameLet _ val) rest ->
            if L.not (intMapDisjoint replacements (countIndex val))
            then False
            else if usesName name val
                 then L.not (singleUseIOPath name False val)
                 else walk rest
        }
    } in
    walk frames;
  delayCheckedSpine :: XName -> UseTree -> CheckedSpine -> Fresh CheckedSpine;
  delayCheckedSpine = delayCheckedSpineWith statsCount;
  delayCheckedSpineWith :: (CheckedStats -> XName -> Int) -> XName -> UseTree -> CheckedSpine -> Fresh CheckedSpine;
  delayCheckedSpineWith classify name value spine@(CheckedSpine base frames replacements stats legacy) =
    let {
      term = useTerm value;
      nid = nameId name;
      noShadowFor curRep curStats =
        IS.notMember nid (statsRemoved curStats) && L.not (usesName name value)
        && intMapDisjoint curRep (countIndex value);
      noShadow = noShadowFor replacements stats;
      uses = if IM.null replacements && L.null frames then useCount name base else classify stats name;
      queueEntryOn curBase curFrames curRep curStats entry count repTree nextLegacy =
        let {
          nextReplacements = IM.insert nid entry curRep;
          nextStats = updateStats nid count repTree curStats
        } in
        seq nextReplacements (seq nextStats (CheckedSpine curBase curFrames nextReplacements nextStats nextLegacy));
      queueEntry entry count repTree nextLegacy =
        queueEntryOn base frames replacements stats entry count repTree nextLegacy;
      retainFrameOn curBase curFrames curRep curStats curLegacy =
        let { nextStats = updateStats nid 1 value curStats } in
        seq nextStats (CheckedSpine curBase ((:) (FrameLet name value) curFrames) curRep nextStats curLegacy);
      retainFrame = retainFrameOn base frames replacements stats legacy;
      -- Peel a full contiguous UseLet prefix out of a binding's RHS via strict
      -- tail recursion and feed every floated binding straight through
      -- foldSpineSteps (O(1) C stack, no non-tail recursion or thunk chain).
      floatLetSpineOn curSpine@(CheckedSpine _ _ _ curStats _) val =
        let {
          peel revSteps cur =
            seq revSteps
              (case useChildren cur of {
                 UseLet inner a b ->
                   if IS.notMember (nameId inner) (statsRemoved curStats) &&
                      classify curStats inner == 0 && L.not (eqName inner name)
                   then peel ((:) (FrameLet inner a) revSteps) b
                   else (,) revSteps cur;
                 _ -> (,) revSteps cur
               })
        } in
        case peel [] val of {
          (,) revSteps leaf ->
            Fresh (\seed ->
              case runFresh (delayCheckedSpineWith classify name leaf curSpine) seed of {
                (,) afterLeaf seed1 -> foldSpineStepsWith classify revSteps afterLeaf seed1
              })
        };
      fallbackOn curSpine = do {
        let { materialized = materializeSpine curSpine };
        result <- rewriteUsedFor True (useLet name value materialized);
        freshPure (beginSpine result)
      };
      fallback = fallbackOn spine;
      isSmall = smallValue term;
      isSat = isSatRecursiveValue term;
      constructorValue = case term of {
        XEApp _ _ -> isSmall;
        _ -> False
      };
      afterMoveNothing curSpine@(CheckedSpine curBase curFrames curRep curStats curLegacy) =
        let {
          curNoShadow = noShadowFor curRep curStats
        } in
        if isSmall then
          if curNoShadow then
            case term of {
              XEAbs _ _ ->
                if L.not isSat && statsWitness curStats name
                then do {
                  copied <- copyInt IM.empty term;
                  let { indexed = indexUses copied };
                  freshPure (queueEntryOn curBase curFrames curRep curStats
                    (QueuedReplacements [indexed]) 1 indexed True)
                }
                else fallbackOn curSpine;
              _ -> freshPure (queueEntryOn curBase curFrames curRep curStats
                (RepeatReplacement value) 1 value False)
            }
          else fallbackOn curSpine
        else case term of {
          XEAbs _ _ ->
            if L.not isSat && curNoShadow && statsWitness curStats name
            then do {
              copied <- copyInt IM.empty term;
              let { indexed = indexUses copied };
              freshPure (queueEntryOn curBase curFrames curRep curStats
                (QueuedReplacements [indexed]) 1 indexed True)
            }
            else fallbackOn curSpine;
          _ ->
            if curNoShadow && spineCannotSinkSingleUse name curSpine
            then case useChildren value of {
              UseLet inner _ _ ->
                if IS.notMember (nameId inner) (statsRemoved curStats) &&
                   classify curStats inner == 0 && L.not (eqName inner name)
                then floatLetSpineOn curSpine value
                else fallbackOn curSpine;
              UseRec [_] _ -> fallbackOn curSpine;
              _ -> freshPure (retainFrameOn curBase curFrames curRep curStats curLegacy)
            }
            else fallbackOn curSpine
        }
    } in
    if uses == 0 then freshPure spine
    else if uses == 1 && constructorValue then
      if noShadow then freshPure (queueEntry (RepeatReplacement value) 1 value True)
      else fallback
    else if uses == 1 && L.not legacy && L.null frames then
      if IM.null replacements then
        case moveSingleUse name value base of {
          Just result -> freshPure (beginSpine result);
          Nothing -> afterMoveNothing spine
        }
      else let { materialized = materializeSpine spine } in
        case moveSingleUse name value materialized of {
          Just result -> freshPure (beginSpine result);
          Nothing -> afterMoveNothing (beginSpine materialized)
        }
    else if isSmall && (uses < 2 || L.not (branchesToFreeValues value)) then
      if noShadow then
        case term of {
          XEAbs _ _ ->
            if L.not isSat && statsWitness stats name
            then do {
              let { exactUses = statsExactCount stats name };
              copies <- traverseFresh (\_ -> copyInt IM.empty term) (L.range 1 exactUses);
              let { indexed = L.map indexUses copies };
              freshPure (queueEntry (QueuedReplacements indexed) exactUses (L.head indexed) (exactUses < 4))
            }
            else fallback;
          _ ->
            let { exactUses = statsExactCount stats name } in
            seq exactUses (freshPure (queueEntry (RepeatReplacement value) exactUses value False))
        }
      else fallback
    else if uses == 1 then
      case term of {
        XEAbs _ _ ->
          if L.not isSat && noShadow && statsWitness stats name
          then do {
            copied <- copyInt IM.empty term;
            let { indexed = indexUses copied };
            freshPure (queueEntry (QueuedReplacements [indexed]) 1 indexed True)
          }
          else fallback;
        _ ->
          if noShadow && spineCannotSinkSingleUse name spine
          then case useChildren value of {
            UseLet inner _ _ ->
              if IS.notMember (nameId inner) (statsRemoved stats) &&
                 classify stats inner == 0 && L.not (eqName inner name)
              then floatLetSpineOn spine value
              else fallback;
            UseRec [_] _ -> fallback;
            _ -> freshPure retainFrame
          }
          else fallback
      }
    else
      -- uses >= 2 and not smallValue (or branchesToFreeValues)
      case useChildren value of {
        UseAbs _ _ ->
          if L.not isSat && statsWitness stats name
          then if noShadow
               then freshPure retainFrame
               else freshPure (beginSpine (useLet name value (materializeSpine spine)))
          else do {
            let { materialized = materializeSpine spine };
            shared <- specializeSharedValue name value materialized;
            freshPure (case shared of {
              Just result -> beginSpine result;
              Nothing -> beginSpine (useLet name value materialized)
            })
          };
        UseLet inner _ _ ->
          if noShadow && IS.notMember (nameId inner) (statsRemoved stats) &&
             classify stats inner == 0 && L.not (eqName inner name)
          then floatLetSpineOn spine value
          else fallback;
        UseRec [_] _ -> fallback;
        _ ->
          if noShadow
          then freshPure retainFrame
          else fallback
      };
  queueExpandableBindings :: [] ((,) XName UseTree) -> CheckedSpine -> Fresh CheckedSpine;
  queueExpandableBindings items spine =
    case items of {
      [] -> freshPure spine;
      (:) ((,) name value) rest ->
        case spine of {
          CheckedSpine base frames replacements stats legacy ->
            let {
              nid = nameId name;
              term = useTerm value;
              exactUses = statsExactCount stats name
            } in
            if exactUses == 0
            then let { nextStats = maskStats nid stats } in
                 seq nextStats (queueExpandableBindings rest (CheckedSpine base frames replacements nextStats legacy))
            else case term of {
              XEAbs _ _ -> do {
                copies <- traverseFresh (\_ -> copyInt IM.empty term) (L.range 1 exactUses);
                let {
                  indexed = L.map indexUses copies;
                  nextReplacements = IM.insert nid (QueuedReplacements indexed) replacements;
                  nextStats = updateStats nid exactUses (L.head indexed) stats
                };
                seq nextReplacements (seq nextStats
                  (queueExpandableBindings rest (CheckedSpine base frames nextReplacements nextStats legacy)))
              };
              _ ->
                let {
                  nextReplacements = IM.insert nid (RepeatReplacement value) replacements;
                  nextStats = updateStats nid exactUses value stats
                } in
                seq nextReplacements (seq nextStats
                  (queueExpandableBindings rest (CheckedSpine base frames nextReplacements nextStats legacy)))
            }
        }
    };
  delayCheckedRecSpine :: [] ((,) XName UseTree) -> CheckedSpine -> Fresh CheckedSpine;
  delayCheckedRecSpine = delayCheckedRecSpineWith statsCount;
  delayCheckedRecSpineWith :: (CheckedStats -> XName -> Int) -> [] ((,) XName UseTree) -> CheckedSpine -> Fresh CheckedSpine;
  delayCheckedRecSpineWith classify bindings spine@(CheckedSpine base frames replacements stats legacy) =
    if L.null bindings
    then freshPure spine
    else let {
      removed = statsRemoved stats;
      shadowed = L.any (\((,) name value) ->
        IS.member (nameId name) removed || L.not (intMapDisjoint replacements (countIndex value))) bindings;
      group = L.foldlStrict (\acc ((,) name _) -> IS.insert (nameId name) acc) IS.empty bindings;
      freeOfGroup value = IM.allWithKey (\k _ -> IS.notMember k group) (countIndex value);
      bindingUses name = L.foldlStrict (\acc ((,) _ v) -> acc + useCount name v) 0 bindings;
      isExpandable ((,) name value) =
        smallValue (useTerm value) &&
        (L.not (branchesToFreeValues value) || (classify stats name + bindingUses name < 2)) &&
        freeOfGroup value;
      expandable = L.filter isExpandable bindings
    } in
    if shadowed
    then do {
      let { materialized = materializeSpine spine };
      result <- rewriteUsedFor True (useRec bindings materialized);
      freshPure (beginSpine result)
    }
    else if L.null expandable
         then let { nextStats = updateStatsRec bindings stats } in
              seq nextStats (freshPure (CheckedSpine base ((:) (FrameRec bindings) frames) replacements nextStats legacy))
         else let {
                names = L.foldlStrict (\acc ((,) name _) -> IS.insert (nameId name) acc) IS.empty expandable;
                keep = L.filter (\((,) name _) -> IS.notMember (nameId name) names) bindings;
                withKeep =
                  if L.null keep
                  then CheckedSpine base frames replacements stats False
                  else let { nextStats = updateStatsRec keep stats } in
                       seq nextStats (CheckedSpine base ((:) (FrameRec keep) frames) replacements nextStats legacy)
              } in
              queueExpandableBindings expandable withKeep;
  -- Preserve a shared binding without forcing the substitutions queued for
  -- the rest of the declaration spine. Its RHS is outside the binder scope.
  data CheckedPending = CheckedPending PendingBody (XName -> Bool) (XName -> Int)
    | ClosedCheckedPending PendingBody IntSet (XName -> Bool) (XName -> Int)
    | IndexedCheckedPending PendingBody CheckedStats;
  checkedBody (CheckedPending body _ _) = body;
  checkedBody (ClosedCheckedPending body _ _ _) = body;
  checkedBody (IndexedCheckedPending body _) = body;
  checkedUseCount tree name = boundedUseCount 4 name tree;
  -- Existing counts distinguish zero, one and two-or-more free occurrences
  -- at every subtree. Only an unmet budget above two needs any traversal.
  boundedUseCount limit target tree = let {
    known = useCount target tree;
    appendCount count child = if count == limit then limit else
      count + boundedUseCount (limit - count) target child
  } in if known < 2 || limit <= 2 then L.min limit known else
    case useChildren tree of {
      UseLeaf -> known;
      UseAbs _ body -> boundedUseCount limit target body;
      UseApp function argument -> appendCount (boundedUseCount limit target function) argument;
      UseLet bound value body -> let { first = boundedUseCount limit target value } in
        if eqName target bound then first else appendCount first body;
      UseRec bindings body -> L.foldlStrict
        (\count entry -> appendCount count (L.snd entry)) (boundedUseCount limit target body) bindings;
      UseCase subject alternatives -> L.foldlStrict
        (\count entry -> if L.any (eqName target) (X.patternNames (L.fst entry))
          then count else appendCount count (L.snd entry)) (boundedUseCount limit target subject) alternatives
    };
  afterUseBinding name value uses prior target = L.min 4
    ((if eqName name target then 0 else prior target) + uses * checkedUseCount value target);
  beginChecked body = IndexedCheckedPending (beginPending body) (beginStats body);
  afterCallBinding name value previous wanted =
    (L.not (eqName wanted name) && previous wanted) || negativeMemberWith True (\name -> usesName name value) wanted value;
  -- Keep the original exported full witness set. The checked pass asks about
  -- one binder at a time and can issue that exact query without building it.
  delayCheckedLet name value pending = do {
    result <- delayCheckedPending name value
      (CheckedPending pending (\wanted -> S.member compareName wanted (pendingCalls pending))
        (\wanted -> M.findWithDefault compareName 0 wanted (pendingLimitedCounts pending)));
    freshPure (checkedBody result)
  };
  delayCheckedPending name value state = case state of {
    CheckedPending pending witnessed countOf ->
      delayCheckedWith name value state pending IS.empty witnessed countOf;
    ClosedCheckedPending pending removed witnessed countOf ->
      delayCheckedWith name value state pending removed witnessed countOf;
    IndexedCheckedPending pending stats ->
      delayCheckedIndexed name value state pending stats
  };
  delayCheckedIndexed name value state pending stats = case pending of {
    PendingBody body replacements counts calls ->
      let {
        uses = if M.null replacements then useCount name body else statsCount stats name;
        queue copies count =
          let {
            replacement = L.head copies;
            next = queueSubstitution name copies count pending;
            nextStats = updateStats (nameId name) count replacement stats
          } in
          seq nextStats (IndexedCheckedPending next nextStats);
        ordinary = delayLetWith True name value pending (statsCount stats name) (statsWitness stats) queue beginChecked;
        constructorValue = case useTerm value of {
          XEApp _ _ -> smallValue (useTerm value); _ -> False
        }
      } in
      if uses == 0 then freshPure state
      else if uses == 1 && constructorValue then freshPure (queue [value] 1)
      else if uses == 1 && M.null replacements then case moveSingleUse name value body of {
        Just result -> freshPure (beginChecked result);
        Nothing -> ordinary
      }
      else if uses < 2 || L.not (branchesToFreeValues value) then ordinary
      else let {
        nextStats = updateStats (nameId name) 1 value stats;
        retained =
          seq nextStats
            (IndexedCheckedPending
               (PendingBody (useLet name value body) replacements
                  (mergePendingUses (M.delete compareName name counts) (limitedUses value))
                  (S.union compareName (S.delete compareName name calls) (negativeCalls value)))
               nextStats)
      } in if L.not (isSatRecursiveValue (useTerm value)) && statsWitness stats name then freshPure retained else do {
        shared <- specializeSharedValue name value (materializePendingWith True pending);
        freshPure (case shared of { Just result -> beginChecked result; Nothing -> retained })
      }
  };
  delayCheckedWith name value state pending removed previousWitness previousCount = case pending of {
    PendingBody body replacements counts calls ->
      -- With no queued substitutions, the indexed body's existing 0/1/many
      -- count suffices for all of the comparisons below.
      let { witnessed target = IS.notMember (nameId target) removed && previousWitness target;
        countOf target = if IS.member (nameId target) removed then 0 else previousCount target;
        uses = if M.null replacements then useCount name body else countOf name;
        -- A constructor applied only to atoms has no binders to freshen.
        -- The ordinary rule substitutes it immediately. Queue its sole use
        -- without rebuilding all later declarations and their use counts.
        -- A closed replacement removes its own binder and contributes no free
        -- names. Share the previous lookup functions across consecutive closed
        -- replacements, recording the removed names in a single bitmap index.
        queue copies count = let { replacement = L.head copies;
          next = queueSubstitution name copies count pending
        } in if IM.null (countIndex replacement)
          then ClosedCheckedPending next (IS.insert (nameId name) removed) previousWitness previousCount
          else CheckedPending next (afterCallBinding name replacement witnessed)
            (afterUseBinding name replacement count countOf);
        ordinary = delayLetWith True name value pending (countOf name) witnessed queue beginChecked;
        constructorValue = case useTerm value of {
          XEApp _ _ -> smallValue (useTerm value); _ -> False
        } } in
      -- The RHS has already been normalized. An unused binding costs no
      -- fresh names and leaves the effective body and its queued copies intact.
      if uses == 0 then freshPure state
      else if uses == 1 && constructorValue then freshPure (queue [value] 1)
      else if uses == 1 && M.null replacements then case moveSingleUse name value body of {
        Just result -> freshPure (beginChecked result);
        Nothing -> ordinary
      }
      else if uses < 2 || L.not (branchesToFreeValues value) then ordinary
      else let {
        retained = CheckedPending (PendingBody (useLet name value body) replacements
          (mergePendingUses (M.delete compareName name counts) (limitedUses value))
          (S.union compareName (S.delete compareName name calls) (negativeCalls value)))
          (afterCallBinding name value witnessed) (afterUseBinding name value 1 countOf)
      } in if L.not (isSatRecursiveValue (useTerm value)) && witnessed name then freshPure retained else do {
        -- All calls with the same outer arguments can still share a single
        -- specialized result. Inspect the effective body before deciding.
        shared <- specializeSharedValue name value (materializePendingWith True pending);
        freshPure (case shared of { Just result -> beginChecked result; Nothing -> retained })
      }
  };
  -- Delay only while unwinding a contiguous nonrecursive let-body chain.
  -- Every other constructor and every unsupported let observes a fully
  -- materialized body. RHS normalization still precedes body normalization.
  passPendingRaw :: XErased -> Fresh PendingBody;
  passPendingRaw = passPendingFor False;
  passPendingFor checked expression = if checked then do {
    result <- passPendingWith True beginChecked delayCheckedPending expression;
    freshPure (checkedBody result)
  } else passPendingWith False beginPending delayOwnedLet expression;
  -- An adjacent, nonrecursive local function can be inlined twice when both
  -- arms call it. Keep one call and force the condition before its entry.
  -- The ordinary application still controls demand for the selected argument.
  shareLocalConditional :: XName -> XErased -> Fresh XErased;
  shareLocalConditional name expression = let {
    share chosen rebuild = case chosen of {
      XEApp (XEApp (XEApp (XEPrimitive PIfThenElse) condition) (XEApp (XEVar first) yes)) (XEApp (XEVar second) no) ->
        if eqName name first && eqName name second then do {
          decision <- freshName;
          let { flag = XEVar decision;
            selected = XEApp (XEApp (XEApp (XEPrimitive PIfThenElse) flag) yes) no;
            invoke = XEApp (XEVar name) selected };
          freshPure (rebuild (XELet decision condition (XEApp (XEApp (XEPrimitive PSeq) flag) invoke)))
        } else freshPure expression;
      _ -> freshPure expression
    }
  } in case expression of {
    XELet binder value body -> share value (\newValue -> XELet binder newValue body);
    _ -> share expression L.id
  };
  passPendingWith :: forall a. Bool -> (UseTree -> a) -> (XName -> UseTree -> a -> Fresh a) ->
    XErased -> Fresh a;
  passPendingWith checked begin delay expression = case expression of {
    XELet name value body -> do {
      normalized <- passOwnedFor checked value;
      following <- if checked then case useChildren normalized of {
        UseAbs _ _ -> shareLocalConditional name body;
        _ -> freshPure body
      } else freshPure body;
      pending <- passPendingWith checked begin delay following;
      delay name normalized pending
    };
    _ -> do {
      result <- passOwnedFor checked expression;
      freshPure (begin result)
    }
  };
  foldSpineSteps :: [] SpineFrame -> CheckedSpine -> Int -> (,) CheckedSpine Int;
  foldSpineSteps = foldSpineStepsWith statsCount;
  foldSpineStepsWith :: (CheckedStats -> XName -> Int) -> [] SpineFrame -> CheckedSpine -> Int -> (,) CheckedSpine Int;
  foldSpineStepsWith classify steps spine seed =
    seq spine
      (seq seed
         (case steps of {
            [] -> (,) spine seed;
            (:) (FrameLet name normalized) rest ->
              case runFresh (delayCheckedSpineWith classify name normalized spine) seed of {
                (,) next after -> foldSpineStepsWith classify rest next after
              };
            (:) (FrameRec values) rest ->
              case runFresh (delayCheckedRecSpineWith classify values spine) seed of {
                (,) next after -> foldSpineStepsWith classify rest next after
              }
          }));
  collectSpineChecked :: XErased -> [] SpineFrame -> Int -> (,) CheckedSpine Int;
  collectSpineChecked = collectSpineCheckedWith statsCount;
  collectSpineCheckedWith :: (CheckedStats -> XName -> Int) -> XErased -> [] SpineFrame -> Int -> (,) CheckedSpine Int;
  collectSpineCheckedWith classify expression revSteps seed =
    seq seed
      (case expression of {
         XELet name value body ->
           case runFresh (passOwnedFor True value) seed of {
             (,) normalized seed1 ->
               case useChildren normalized of {
                 UseAbs _ _ ->
                   case runFresh (shareLocalConditional name body) seed1 of {
                     (,) following seed2 ->
                       collectSpineCheckedWith classify following ((:) (FrameLet name normalized) revSteps) seed2
                   };
                 _ ->
                   collectSpineCheckedWith classify body ((:) (FrameLet name normalized) revSteps) seed1
               }
           };
         XELetRec bindings body ->
           case runFresh
                  (traverseFresh
                     (\((,) name value) -> do {
                        result <- passOwnedFor True value;
                        freshPure ((,) name result)
                      })
                     bindings)
                  seed of {
             (,) values seed1 ->
               collectSpineCheckedWith classify body ((:) (FrameRec values) revSteps) seed1
           };
         _ ->
           case runFresh (passOwnedFor True expression) seed of {
             (,) result seed1 -> foldSpineStepsWith classify revSteps (beginSpine result) seed1
           }
       });
  passSpineChecked :: XErased -> Fresh CheckedSpine;
  passSpineChecked expression = Fresh (\seed -> collectSpineCheckedWith indexedSpineUseClass expression [] seed);
  passOwnedRaw :: XErased -> Fresh UseTree;
  passOwnedRaw = passOwnedFor False;
  passOwnedFor checked expression = case expression of {
    XELet _ _ _ ->
      if checked
      then do {
        spine <- passSpineChecked expression;
        freshPure (materializeSpine spine)
      }
      else do {
        pending <- passPendingFor False expression;
        freshPure (materializePendingWith False pending)
      };
    XELetRec bindings body ->
      if checked
      then do {
        spine <- passSpineChecked expression;
        freshPure (materializeSpine spine)
      }
      else do {
        values <- traverseFresh
          (\((,) name value) -> do {
            result <- passOwnedFor False value;
            freshPure ((,) name result)
          }) bindings;
        result <- passOwnedFor False body;
        rewriteUsedFor False (useRec values result)
      };
    _ -> do {
      normalized <- case expression of {
        XEAbs name body -> do {
          result <- passOwnedFor checked body;
          freshPure (useAbs name result)
        };
        XEApp function argument -> do {
          a <- passOwnedFor checked function;
          b <- passOwnedFor checked argument;
          freshPure (useApp a b)
        };
        XECase subject alternatives -> do {
          value <- passOwnedFor checked subject;
          branches <- traverseFresh
            (\(XErasedAlternative pattern body) -> do {
              result <- passOwnedFor checked body;
              freshPure ((,) pattern result)
            }) alternatives;
          freshPure (useCase value branches)
        };
        _ -> freshPure (indexUses expression)
      };
      rewriteUsedFor checked normalized
    }
  };
  passOwned :: XErased -> Fresh XErased;
  passOwned = passOwnedUsing False;
  passOwnedUsing checked expression = do {
    result <- passOwnedFor checked expression;
    freshPure (useTerm result)
  };
  maxIdentity :: XErased -> Int;
  maxIdentity expression =
    case expression of {
      XEVar n -> nameId n;
      XEAbs n b -> L.max (nameId n) (maxIdentity b);
      XEApp f a -> L.max (maxIdentity f) (maxIdentity a);
      XELet n a b -> L.max (nameId n) (L.max (maxIdentity a) (maxIdentity b));
      XELetRec ds b ->
        L.foldl
          (\maximum entry ->
             case entry of {
               (,) n a -> L.max maximum (L.max (nameId n) (maxIdentity a))
             })
          (maxIdentity b)
          ds;
      XECase a branches ->
        L.foldl
          (\maximum branch ->
             case branch of {
               XErasedAlternative p b ->
                 L.foldl (\best n -> L.max best (nameId n)) (L.max maximum (maxIdentity b))
                   (X.patternNames p)
             })
          (maxIdentity a)
          branches;
      _ -> 0
    };
  iterations :: Map String (Maybe Int) -> Int -> XErased -> Fresh XErased;
  iterations arities count expression =
    if (count == 0)
    then freshPure expression
    else do {
           let {
             facts = collectConstructorFactsInt False arities IM.empty expression
           };
           projected <-
             if IM.null facts then freshPure expression else projectConstructorsInt facts expression;
           next <- pass projected;
           if X.equalErased expression next
           then freshPure expression
           else iterations arities (count - 1) next
         };
  -- Bound cloning by both template size and the shared fresh-name budget.
  -- Only syntactic function values are copied; captured computations remain
  -- shared variables. The traversal never revisits its newly created clones.
  freshSeed :: Fresh Int;
  freshSeed = Fresh (\seed -> (,) seed seed);
  specializationDefinitions :: XErased -> Map XName XErased;
  specializationDefinitions expression =
    let {
      local =
        case expression of {
          XELet n a b -> M.singleton n a;
          XELetRec ds b -> M.fromList compareName ds;
          _ -> M.empty
        }
    } in
    M.unions compareName ((:) local (L.map specializationDefinitions (subterms expression)));
  collectSpecializationDefinitions :: IntMap XErased -> XErased -> IntMap XErased;
  collectSpecializationDefinitions acc expression =
    let {
      insertIfMissing key value current =
        if IM.member key current then current else IM.insert key value current;
      go current term =
        seq current
          (case term of {
             XEAbs _ body -> go current body;
             XEApp fn arg ->
               let { afterFn = go current fn } in
               seq afterFn (go afterFn arg);
             XELet name value body ->
               let {
                 withLocal = insertIfMissing (nameId name) value current;
                 afterValue = seq withLocal (go withLocal value)
               } in
               seq afterValue (go afterValue body);
             XELetRec ds body ->
               let {
                 withLocal =
                   L.foldlStrict
                     (\table ((,) name value) ->
                        if IM.member (nameId name) current
                        then table
                        else IM.insert (nameId name) value table)
                     current
                     ds;
                 afterDefs = seq withLocal (L.foldlStrict (\table ((,) _ value) -> go table value) withLocal ds)
               } in
               seq afterDefs (go afterDefs body);
             XECase subject branches ->
               let { afterSubject = go current subject } in
               seq afterSubject
                 (L.foldlStrict (\table (XErasedAlternative _ body) -> go table body) afterSubject branches);
             _ -> current
           })
    } in
    go acc expression;
  staticCallbackInt :: IntMap XErased -> XErased -> Bool;
  staticCallbackInt definitions expression =
    case expression of {
      XEAbs n b -> (remainingSize 64 expression >= 0);
      _ ->
        case applications expression of {
          (,) (XEVar n) args ->
            case IM.lookup (nameId n) definitions of {
              Nothing -> False;
              Just rhs ->
                case lambdas rhs of {
                  (,) parameters body -> ((L.length args < L.length parameters) && L.all atom args)
                }
            };
          (,) (XEPrimitive p) args -> L.null args;
          (,) (XEConstructor c) args -> L.all atom args;
          _ -> False
        }
    };
  staticCallback :: Map XName XErased -> XErased -> Bool;
  staticCallback definitions expression = staticCallbackInt (nameMapToIntMap definitions) expression;
  appliedParameter :: XName -> XErased -> Bool;
  appliedParameter parameter expression =
    case applications expression of {
      (,) (XEVar name) ((:) first rest) ->
        if eqName name parameter
        then True
        else L.any (appliedParameter parameter) (subterms expression);
      _ -> L.any (appliedParameter parameter) (subterms expression)
    };
  -- A recursive worker can call a field of its invariant argument instead
  -- of the argument itself. Inspect only projections proved by the concrete
  -- constructor at this call site. Keep the original shared binding in the
  -- clone so that other fields, and any uses as data, retain their demand.
  staticParameterUseInt definitions formal actual body =
    (staticCallbackInt definitions actual && appliedParameter formal body) ||
    (case actual of {
      XEVar name -> case IM.lookup (nameId name) definitions of {
        Just rhs -> case applications rhs of {
          (,) (XEConstructor tag) fields -> let {
            visit term = case applications term of {
              (,) (XECase (XEVar subject) branches) ((:) _ _) ->
                (eqName formal subject && (case selectedField tag fields branches of {
                  Just field -> L.isJust (callableField field);
                  Nothing -> False
                })) || L.any visit (subterms term);
              _ -> L.any visit (subterms term)
            }
          } in visit body;
          _ -> False
        };
        Nothing -> False
      };
      _ -> False
    });
  staticParameterUse definitions formal actual body =
    staticParameterUseInt (nameMapToIntMap definitions) formal actual body;
  specializeHigherOrder :: XErased -> Fresh XErased;
  specializeHigherOrder expression =
    do {
      seed <- freshSeed;
      specializeVisitInt (L.advanceIdentity seed 16384)
        (collectSpecializationDefinitions IM.empty expression) expression
    };
  specializeVisitInt :: Int -> IntMap XErased -> XErased -> Fresh XErased;
  specializeVisitInt limit definitions expression =
    do {
      normalized <- children (specializeVisitInt limit definitions) expression;
      used <- freshSeed;
      case applications normalized of {
        (,) (XEVar name) ((:) callback args) ->
          if (used >= limit)
          then freshPure normalized
          else case IM.lookup (nameId name) definitions of {
                 Nothing -> freshPure normalized;
                 Just rhs ->
                   case lambdas rhs of {
                     (,) ((:) first ((:) next rest)) body ->
                       if ((L.length args == (1 + L.length rest)) &&
                           ((remainingSize 128 rhs >= 0) &&
                            (staticParameterUseInt definitions first callback body &&
                             (occurrences 1 name body /= 0))))
                       then specializeCall name rhs callback args
                       else freshPure normalized;
                     _ -> freshPure normalized
                   }
               };
        _ -> freshPure normalized
      }
    };
  specializeVisit :: Int -> Map XName XErased -> XErased -> Fresh XErased;
  specializeVisit limit definitions expression =
    specializeVisitInt limit (nameMapToIntMap definitions) expression;
  specializeCall :: XName -> XErased -> XErased -> [] XErased -> Fresh XErased;
  -- Rename the original parameter scopes before inserting the callback,
  -- whose free names belong to this call site's enclosing scope.
  specializeCall name rhs callback arguments =
    do {
      specialized <- freshName;
      copied <- copyInt IM.empty rhs;
      case lambdas copied of {
        (,) ((:) key parameters) body ->
          do {
            replaced <- specializeBody name specialized key (L.length parameters) callback body;
            freshPure
              (XELetRec ((:) ((,) specialized (L.foldr XEAbs replaced parameters)) [])
                 (L.foldl XEApp (XEVar specialized) arguments))
          };
        _ -> freshPure (L.foldl XEApp (XEVar name) ((:) callback arguments))
      }
    };
  specializeBody :: XName -> XName -> XName -> Int -> XErased -> XErased -> Fresh XErased;
  specializeBody original specialized key arity callback expression =
    case applications expression of {
      (,) (XEVar self) ((:) (XEVar argument) remaining) ->
        if (eqName self original && (eqName argument key && (L.length remaining == arity)))
        then do {
               arguments <-
                 traverseFresh (specializeBody original specialized key arity callback) remaining;
               freshPure (L.foldl XEApp (XEVar specialized) arguments)
             }
        else specializeOther original specialized key arity callback expression;
      _ -> specializeOther original specialized key arity callback expression
    };
  specializeOther :: XName -> XName -> XName -> Int -> XErased -> XErased -> Fresh XErased;
  specializeOther original specialized key arity callback expression =
    case expression of {
      XEVar name -> if eqName name key then copyInt IM.empty callback else freshPure expression;
      _ -> children (specializeBody original specialized key arity callback) expression
    };
  iterationsOwned :: Map String (Maybe Int) -> Int -> XErased -> Fresh XErased;
  iterationsOwned = iterationsOwnedFor False;
  iterationsOwnedFor checked arities count expression =
    if (count == 0)
    then freshPure expression
    else do {
           let {
             facts = collectConstructorFactsInt False arities IM.empty expression
           };
           projected <-
             if IM.null facts then freshPure expression else projectConstructorsInt facts expression;
           next <- passOwnedUsing checked projected;
           if X.equalErased expression next
           then freshPure expression
           else iterationsOwnedFor checked arities (count - 1) next
         };
  -- One checked pass owns unique names. Cache only independent RHS work
  -- that leaves the Fresh counter unchanged. The declaration body's rewrite
  -- still sees the entire current context and follows the original order.
  data StableRhs = StableRhs XErased UseTree;
  sameOwnedName :: XName -> XName -> Bool;
  sameOwnedName (XName a hint) (XName b other) = a == b && eqString hint other;
  sameOwnedOptional left right = case (,) left right of {
    (,) Nothing Nothing -> True;
    (,) (Just a) (Just b) -> sameOwnedName a b;
    _ -> False
  };
  sameOwnedPattern left right = case (,) left right of {
    (,) (XDefaultPattern a) (XDefaultPattern b) -> sameOwnedOptional a b;
    (,) (XConstructorPattern a ns) (XConstructorPattern b ms) ->
      eqString a b && L.eqList sameOwnedOptional ns ms;
    _ -> False
  };
  sameStableInput :: XErased -> XErased -> Bool;
  sameStableInput left right = case (,) left right of {
    (,) (XEVar a) (XEVar b) -> sameOwnedName a b;
    (,) (XEAbs a x) (XEAbs b y) -> sameOwnedName a b && sameStableInput x y;
    (,) (XEApp f a) (XEApp g b) -> sameStableInput f g && sameStableInput a b;
    (,) (XELet n v body) (XELet m w rest) ->
      sameOwnedName n m && sameStableInput v w && sameStableInput body rest;
    (,) (XELetRec as body) (XELetRec bs rest) ->
      L.eqList (\((,) a x) ((,) b y) -> sameOwnedName a b && sameStableInput x y) as bs &&
      sameStableInput body rest;
    (,) (XECase x as) (XECase y bs) -> sameStableInput x y && L.eqList
      (\(XErasedAlternative p a) (XErasedAlternative q b) ->
        sameOwnedPattern p q && sameStableInput a b) as bs;
    (,) (XEDouble a) (XEDouble b) -> doubleToBits a == doubleToBits b;
    _ -> X.equalErased left right
  };
  longDeclarationFunction expression = let {
    enough remaining term = if remaining <= 0 then True else case term of {
      XELet _ _ body -> enough (remaining - 1) body;
      XELetRec rows body -> enough (remaining - L.length rows) body;
      _ -> False
    };
    afterArguments term = case term of {
      XEAbs _ body -> afterArguments body;
      _ -> enough 16 term
    }
  } in case expression of { XEAbs _ body -> afterArguments body; _ -> False };
  -- Follow the normal postorder and rewrite of each lambda. The cache only
  -- records complete RHS results for which the fresh counter did not advance.
  cachedFunctionBody = cachedFunctionBodyWithUse statsCount;
  cachedFunctionBodyWithUse classify previous current expression = case expression of {
    XEAbs name body -> do {
      (,) normalized cache <- cachedFunctionBodyWithUse classify previous current body;
      result <- rewriteUsedFor True (useAbs name normalized);
      freshPure ((,) result cache)
    };
    _ -> cachedDeclarationPassWithUse classify previous current expression
  };
  normalizeStableRhs :: IntMap StableRhs -> IntMap StableRhs -> XName -> XErased ->
    Fresh ((,) UseTree (IntMap StableRhs));
  normalizeStableRhs = normalizeStableRhsWithUse statsCount;
  normalizeStableRhsWithUse :: (CheckedStats -> XName -> Int) -> IntMap StableRhs -> IntMap StableRhs -> XName -> XErased ->
    Fresh ((,) UseTree (IntMap StableRhs));
  normalizeStableRhsWithUse classify previous current name value = let {
    identity = nameId name;
    save normalized entry = let { indexed = IM.insert identity entry current } in
      seq indexed (freshPure ((,) normalized indexed));
    normalize = do {
      before <- freshSeed;
      normalized <- passOwnedFor True value;
      after <- freshSeed;
      if before == after && remainingSize 31 value < 0
      then save normalized (StableRhs value normalized)
      else freshPure ((,) normalized current)
    }
  } in if longDeclarationFunction value then cachedFunctionBodyWithUse classify previous current value
    else case IM.lookup identity previous of {
    Just entry@(StableRhs input normalized) -> if sameStableInput input value
      then save normalized entry else normalize;
    Nothing -> normalize
  };
  stableBindingGroup :: IntMap StableRhs -> IntMap StableRhs -> [] ((,) XName XErased) ->
    Fresh ((,) ([] ((,) XName UseTree)) (IntMap StableRhs));
  stableBindingGroup = stableBindingGroupWithUse statsCount;
  stableBindingGroupWithUse :: (CheckedStats -> XName -> Int) -> IntMap StableRhs -> IntMap StableRhs -> [] ((,) XName XErased) ->
    Fresh ((,) ([] ((,) XName UseTree)) (IntMap StableRhs));
  stableBindingGroupWithUse classify previous current bindings = case bindings of {
    [] -> freshPure ((,) [] current);
    (:) ((,) name value) rest -> do {
      (,) normalized found <- normalizeStableRhsWithUse classify previous current name value;
      (,) following cached <- stableBindingGroupWithUse classify previous found rest;
      freshPure ((,) ((:) ((,) name normalized) following) cached)
    }
  };
  cachedDeclarationPass :: IntMap StableRhs -> IntMap StableRhs -> XErased ->
    Fresh ((,) UseTree (IntMap StableRhs));
  cachedDeclarationPass = cachedDeclarationPassWithUse statsCount;
  cachedDeclarationPassWithUse :: (CheckedStats -> XName -> Int) -> IntMap StableRhs -> IntMap StableRhs -> XErased ->
    Fresh ((,) UseTree (IntMap StableRhs));
  cachedDeclarationPassWithUse classify previous current expression = case expression of {
    XEAbs _ _ -> if longDeclarationFunction expression then cachedFunctionBodyWithUse classify previous current expression
      else do { normalized <- passOwnedFor True expression; freshPure ((,) normalized current) };
    XEApp function argument -> if longDeclarationFunction argument then do {
      fn <- passOwnedFor True function;
      (,) arg cache <- cachedFunctionBodyWithUse classify previous current argument;
      result <- rewriteUsedFor True (useApp fn arg);
      freshPure ((,) result cache)
    } else do { normalized <- passOwnedFor True expression; freshPure ((,) normalized current) };
    XELet _ _ _ -> do {
      (,) spine cached <- cachedDeclarationSpineWithUse classify previous current expression;
      freshPure ((,) (materializeSpine spine) cached)
    };
    XELetRec _ _ -> do {
      (,) spine cached <- cachedDeclarationSpineWithUse classify previous current expression;
      freshPure ((,) (materializeSpine spine) cached)
    };
    _ -> do {
      result <- passOwnedFor True expression;
      freshPure ((,) result current)
    }
  };
  cachedDeclarationTerm :: IntMap StableRhs -> IntMap StableRhs -> XErased ->
    Fresh ((,) XErased (IntMap StableRhs));
  cachedDeclarationTerm = cachedDeclarationTermWithUse statsCount;
  cachedDeclarationTermWithUse :: (CheckedStats -> XName -> Int) -> IntMap StableRhs -> IntMap StableRhs -> XErased ->
    Fresh ((,) XErased (IntMap StableRhs));
  cachedDeclarationTermWithUse classify previous current expression = case expression of {
    XELet _ _ _ -> do {
      (,) spine cached <- cachedDeclarationSpineWithUse classify previous current expression;
      freshPure ((,) (materializeSpineTerm spine) cached)
    };
    XELetRec _ _ -> do {
      (,) spine cached <- cachedDeclarationSpineWithUse classify previous current expression;
      freshPure ((,) (materializeSpineTerm spine) cached)
    };
    _ -> do {
      (,) normalized cached <- cachedDeclarationPassWithUse classify previous current expression;
      freshPure ((,) (useTerm normalized) cached)
    }
  };
  collectCachedDeclarationSpine :: IntMap StableRhs -> IntMap StableRhs -> XErased ->
    [] SpineFrame -> Int -> (,) ((,) CheckedSpine (IntMap StableRhs)) Int;
  collectCachedDeclarationSpine = collectCachedDeclarationSpineWithUse statsCount;
  collectCachedDeclarationSpineWithUse :: (CheckedStats -> XName -> Int) -> IntMap StableRhs -> IntMap StableRhs -> XErased ->
    [] SpineFrame -> Int -> (,) ((,) CheckedSpine (IntMap StableRhs)) Int;
  collectCachedDeclarationSpineWithUse classify previous current expression revSteps seed =
    seq current
      (seq seed
         (case expression of {
            XELet name value body ->
              case runFresh (normalizeStableRhsWithUse classify previous current name value) seed of {
                (,) ((,) normalized found) seed1 ->
                  case useChildren normalized of {
                    UseAbs _ _ ->
                      case runFresh (shareLocalConditional name body) seed1 of {
                        (,) following seed2 ->
                          collectCachedDeclarationSpineWithUse classify previous found following
                            ((:) (FrameLet name normalized) revSteps) seed2
                      };
                    _ ->
                      collectCachedDeclarationSpineWithUse classify previous found body
                        ((:) (FrameLet name normalized) revSteps) seed1
                  }
              };
            XELetRec bindings body ->
              case runFresh (stableBindingGroupWithUse classify previous current bindings) seed of {
                (,) ((,) normalized found) seed1 ->
                  collectCachedDeclarationSpineWithUse classify previous found body
                    ((:) (FrameRec normalized) revSteps) seed1
              };
            _ ->
              case runFresh (cachedDeclarationPassWithUse classify previous current expression) seed of {
                (,) ((,) result cached) seed1 ->
                  case foldSpineStepsWith classify revSteps (beginSpine result) seed1 of {
                    (,) finalSpine seed2 -> (,) ((,) finalSpine cached) seed2
                  }
              }
          }));
  cachedDeclarationSpine :: IntMap StableRhs -> IntMap StableRhs -> XErased ->
    Fresh ((,) CheckedSpine (IntMap StableRhs));
  cachedDeclarationSpine = cachedDeclarationSpineWithUse statsCount;
  cachedDeclarationSpineWithUse :: (CheckedStats -> XName -> Int) -> IntMap StableRhs -> IntMap StableRhs -> XErased ->
    Fresh ((,) CheckedSpine (IntMap StableRhs));
  cachedDeclarationSpineWithUse classify previous current expression =
    Fresh (\seed -> collectCachedDeclarationSpineWithUse classify previous current expression [] seed);
  -- No projection can start in a subtree without a case whose original
  -- scrutinee names a known constructor. A later case can become eligible
  -- after a child rewrite, so any positive probe uses the full traversal.
  hasConstructorProjectionInt :: IntMap ConstructorFact -> XErased -> Bool;
  hasConstructorProjectionInt facts expression = let { visit = hasConstructorProjectionInt facts } in
    case expression of {
      XEAbs _ body -> visit body;
      XEApp function argument -> visit function || visit argument;
      XELet _ value body -> visit value || visit body;
      XELetRec bindings body -> L.any (\((,) _ value) -> visit value) bindings || visit body;
      XECase subject alternatives -> (case subject of {
          XEVar name -> IM.member (nameId name) facts;
          _ -> visit subject
        }) || L.any (\(XErasedAlternative _ body) -> visit body) alternatives;
      _ -> False
    };
  hasConstructorProjection :: Map XName ConstructorFact -> XErased -> Bool;
  hasConstructorProjection facts expression = hasConstructorProjectionInt (nameMapToIntMap facts) expression;
  projectDeclarationSpineInt :: IntMap ConstructorFact -> XErased -> Fresh XErased;
  projectDeclarationSpineInt facts expression = let {
    project value = if hasConstructorProjectionInt facts value then projectConstructorsInt facts value else freshPure value
  } in case expression of {
    XELet name value body -> do {
      rhs <- project value;
      rest <- projectDeclarationSpineInt facts body;
      freshPure (XELet name rhs rest)
    };
    XELetRec bindings body -> do {
      rhs <- traverseFresh (\((,) name value) -> do {
        projected <- project value;
        freshPure ((,) name projected)
      }) bindings;
      rest <- projectDeclarationSpineInt facts body;
      freshPure (XELetRec rhs rest)
    };
    _ -> project expression
  };
  projectDeclarationSpine :: Map XName ConstructorFact -> XErased -> Fresh XErased;
  projectDeclarationSpine facts expression = projectDeclarationSpineInt (nameMapToIntMap facts) expression;
  stableDeclarationIterationsCached :: Map String (Maybe Int) -> Int -> IntMap StableRhs -> XErased ->
    Fresh ((,,) XErased (IntMap StableRhs) Bool);
  stableDeclarationIterationsCached = stableDeclarationIterationsCachedWithUse statsCount;
  stableDeclarationIterationsCachedWithUse :: (CheckedStats -> XName -> Int) -> Map String (Maybe Int) -> Int -> IntMap StableRhs -> XErased ->
    Fresh ((,,) XErased (IntMap StableRhs) Bool);
  stableDeclarationIterationsCachedWithUse classify arities count previous expression = if count == 0
    then freshPure ((,,) expression previous False) else do {
      let { facts = collectConstructorFactsInt True arities IM.empty expression };
      projected <- if IM.null facts then freshPure expression else projectDeclarationSpineInt facts expression;
      (,) next cached <- cachedDeclarationTermWithUse classify previous IM.empty projected;
      if X.equalErased expression next then freshPure ((,,) expression cached True)
      else stableDeclarationIterationsCachedWithUse classify arities (count - 1) cached next
    };
  stableDeclarationIterations :: Map String (Maybe Int) -> Int -> IntMap StableRhs -> XErased -> Fresh XErased;
  stableDeclarationIterations arities count previous expression = do {
    (,,) result _ _ <- stableDeclarationIterationsCached arities count previous expression;
    freshPure result
  };
  freeIds :: IntSet -> IntSet -> XErased -> IntSet;
  freeIds bound acc expression =
    seq bound
      (seq acc
         (case expression of {
            XEVar n ->
              let { key = nameId n } in
              if IS.member key bound then acc else IS.insert key acc;
            XEAbs n body ->
              let { inside = IS.insert (nameId n) bound } in
              seq inside (freeIds inside acc body);
            XEApp fn arg ->
              let { afterFn = freeIds bound acc fn } in
              seq afterFn (freeIds bound afterFn arg);
            XELet n rhs body ->
              let {
                afterRhs = freeIds bound acc rhs;
                inside = IS.insert (nameId n) bound
              } in
              seq afterRhs (seq inside (freeIds inside afterRhs body));
            XELetRec ds body ->
              let {
                inside = L.foldlStrict (\known ((,) name _) -> IS.insert (nameId name) known) bound ds;
                afterDefs = seq inside (L.foldlStrict (\known ((,) _ rhs) -> freeIds inside known rhs) acc ds)
              } in
              seq afterDefs (freeIds inside afterDefs body);
            XECase subject branches ->
              let { afterSubject = freeIds bound acc subject } in
              seq afterSubject
                (L.foldlStrict
                   (\known (XErasedAlternative pattern body) ->
                      let {
                        inside = L.foldlStrict (\scope name -> IS.insert (nameId name) scope) bound (X.patternNames pattern)
                      } in
                      seq inside (freeIds inside known body))
                   afterSubject
                   branches);
            _ -> acc
          }));
  liveDeclarationSpineIds :: XErased -> (,) XErased IntSet;
  liveDeclarationSpineIds expression =
    let {
      collect term revFrames =
        case term of {
          XELet name rhs rest -> collect rest ((:) (BuiltTermLet name rhs) revFrames);
          XELetRec bindings rest -> collect rest ((:) (BuiltTermRec bindings) revFrames);
          _ ->
            let { live = freeIds IS.empty IS.empty term } in
            seq live (rebuild revFrames term live)
        };
      rebuild remaining body live =
        seq live
          (case remaining of {
             [] -> (,) body live;
             (:) (BuiltTermLet name rhs) rest ->
               let { key = nameId name } in
               if IS.member key live
               then let {
                      remainingLive = IS.delete key live;
                      nextLive = seq remainingLive (freeIds IS.empty remainingLive rhs)
                    } in
                    seq nextLive (rebuild rest (XELet name rhs body) nextLive)
               else rebuild rest body live;
             (:) (BuiltTermRec bindings) rest ->
               if L.any (\((,) name _) -> IS.member (nameId name) live) bindings
               then let {
                      bound = L.foldlStrict (\acc ((,) name _) -> IS.insert (nameId name) acc) IS.empty bindings;
                      remainingLive = seq bound (IS.difference live bound);
                      used =
                        seq remainingLive
                          (L.foldlStrict (\names ((,) _ rhs) -> freeIds bound names rhs) remainingLive bindings)
                    } in
                    seq used (rebuild rest (XELetRec bindings body) used)
               else rebuild rest body live
           })
    } in
    collect expression [];
  -- Find references still needed by the entry before copying its declaration
  -- spine. A nonrecursive RHS is in the outer scope. A recursive group binds
  -- its names in every RHS and in the continuation. Any reference from the
  -- continuation keeps the whole recursive group.
  liveDeclarationSpine :: XErased -> (,) XErased (Set XName);
  liveDeclarationSpine expression = case expression of {
    XELet name rhs rest -> case liveDeclarationSpine rest of {
      (,) body live -> if S.member compareName name live
        then (,) (XELet name rhs body) (S.union compareName (free rhs) (S.delete compareName name live))
        else (,) body live
    };
    XELetRec bindings rest -> case liveDeclarationSpine rest of {
      (,) body live ->
        if L.any (\entry -> S.member compareName (L.fst entry) live) bindings
        then let {
          used = L.foldl (\names entry -> S.union compareName names (free (L.snd entry))) live bindings;
          bound = S.fromList compareName (L.map L.fst bindings)
        } in (,) (XELetRec bindings body) (S.difference compareName used bound)
        else (,) body live
    };
    _ -> (,) expression (free expression)
  };
  -- In a checked conditional, following a nested pattern failure may produce
  -- the same continuation as taking the outer false arm. Share its code by
  -- binding a local function called only on those failure paths. A lazy value
  -- binding would allocate a thunk and capture its environment on early hits.
  -- Compare after lexical freshening, so matching free names refer to the
  -- same bindings even under different case alternatives.
  shareFallthrough :: XErased -> Fresh XErased;
  shareFallthrough expr = case expr of {
    XEApp (XEApp (XEApp (XEPrimitive PIfThenElse) condition) yes) no ->
      if fallthroughArms yes && fallthroughArms no && remainingSize 24 no < 0 then do {
        seed <- freshSeed;
        let {
          normalize value = L.fst (runFresh (copy M.empty value) seed);
          reference = normalize no;
          same value = fallthroughArms value && sameStableInput reference (normalize value);
          fallback = XEApp (XEVar (L.fst (runFresh freshName seed))) (XEInt 0)
        };
        case replaceFailure 4 same fallback yes of {
          Nothing -> children shareFallthrough expr;
          Just branch -> do {
            fresh <- freshName;
            ignored <- freshName;
            body <- shareFallthrough no;
            test <- shareFallthrough condition;
            selected <- shareFallthrough branch;
            freshPure (XELet fresh (XEAbs ignored body)
              (XEApp (XEApp (XEApp (XEPrimitive PIfThenElse) test) selected) fallback))
          }
        }
      } else children shareFallthrough expr;
    _ -> children shareFallthrough expr
  };
  fallthroughArms :: XErased -> Bool;
  fallthroughArms value = case value of {
    XECase _ _ -> True;
    XEApp (XEApp (XEApp (XEPrimitive PIfThenElse) _) _) _ -> True;
    _ -> False
  };
  -- Inspect only result positions; an unselected arm must never demand a
  -- scrutinee, enter a lambda, or execute an IO description.
  replaceFailure :: Int -> (XErased -> Bool) -> XErased -> XErased -> Maybe XErased;
  replaceFailure fuel same fallback value =
    if same value then Just fallback else if fuel <= 0 then Nothing else
    let { child = replaceFailure (fuel - 1) same fallback } in case value of {
      XECase subject arms -> case replaceFailureArms child arms of {
        Nothing -> Nothing;
        Just changed -> Just (XECase subject changed)
      };
      XEApp (XEApp (XEApp (XEPrimitive PIfThenElse) test) yes) no ->
        case (,) (child yes) (child no) of {
          (,) Nothing Nothing -> Nothing;
          (,) a b -> Just (XEApp (XEApp (XEApp (XEPrimitive PIfThenElse) test)
            (L.fromMaybe yes a)) (L.fromMaybe no b))
        };
      _ -> Nothing
    };
  replaceFailureArms :: (XErased -> Maybe XErased) -> [] XErasedAlternative -> Maybe ([] XErasedAlternative);
  replaceFailureArms child arms = case arms of {
    [] -> Nothing;
    (:) (XErasedAlternative p rhs) rest ->
      case (,) (child rhs) (replaceFailureArms child rest) of {
        (,) Nothing Nothing -> Nothing;
        (,) a b -> Just ((:) (XErasedAlternative p (L.fromMaybe rhs a)) (L.fromMaybe rest b))
      }
  };

  optimizeOwnedWork :: XErased -> Fresh XErased;
  optimizeOwnedWork = optimizeOwnedUsing identities;
  optimizeOwnedUsing = optimizeLetSharing False;
  optimizeLetSharing checked cleanInput expression =
    do {
      unique <- copyInt IM.empty (if checked then L.fst (liveDeclarationSpineIds expression) else expression);
      shared <- if checked then shareFallthrough unique else freshPure unique;
      clean <- cleanInput shared;
      recursive <- fixedPoints clean;
      let {
        arities = constructorArities recursive
      };
      lifted <- liftConstructorFieldsFor checked arities recursive;
      result <- if checked
        then do {
          (,,) simple cached converged <- stableDeclarationIterationsCachedWithUse indexedSpineUseClass arities 16 IM.empty lifted;
          beforeSpec <- freshSeed;
          specialized <- specializeHigherOrder simple;
          afterSpec <- freshSeed;
          if converged && beforeSpec == afterSpec
          then freshPure specialized
          else do {
            (,,) final _ _ <- stableDeclarationIterationsCachedWithUse indexedSpineUseClass arities 16 cached specialized;
            freshPure final
          }
        }
        else do {
          simple <- iterationsOwnedFor False arities 16 lifted;
          specialized <- specializeHigherOrder simple;
          iterationsOwnedFor False arities 16 specialized
        };
      if checked then scopeSharedCalls False IM.empty result else freshPure result
    };
  -- The consumer of this private recursive worker can observe constructor
  -- tags and the fields it references. If a return case only rewraps the
  -- recursive result, preserving all those fields, the worker can return
  -- the recursive call directly. Other callers keep their original worker.
  observedWorker :: XErased -> [] XErasedAlternative -> Maybe XErased;
  observedWorker subject consumers = case subject of {
    XELetRec [((,) self rhs)] entry -> let {
      function = lambdas rhs;
      params = L.fst function;
      body = L.snd function;
      arity = L.length params;
      call term = case applications term of {
        (,) (XEVar name) args -> eqName self name && L.length args == arity &&
          L.all (\arg -> occurrences 1 self arg == 0) args;
        _ -> False
      };
      observed (XErasedAlternative pat use) = case pat of {
        XConstructorPattern tag fields -> Just ((,) tag (L.map (\slot -> case slot of {
          Just name -> occurrences 1 name use /= 0; Nothing -> False
        }) fields));
        _ -> Nothing
      }
    } in if arity == 0 || remainingSize 256 body < 0 || L.not (call entry) then Nothing
      else do {
        rows <- L.mapM observed consumers;
        let { table = M.fromList compareString rows };
        if M.size table /= L.length rows || L.not (L.any (\row -> L.any L.not (L.snd row)) rows)
          then Nothing else do {
            result <- forwardWorkerResult self call table body;
            if X.equalErased body result then Nothing
              else Just (XELetRec [((,) self (L.foldr XEAbs result params))] entry)
          }
      };
    _ -> Nothing
  };
  -- Certify the producer as well as the consumer: each reachable return
  -- builds one of the admitted tags or transfers to this worker. A partial
  -- application, escaping self reference or unknown result fails the proof.
  forwardWorkerResult :: XName -> (XErased -> Bool) -> Map String ([] Bool) -> XErased -> Maybe XErased;
  forwardWorkerResult self call table = let {
    independent term = occurrences 1 self term == 0;
    sameField ((,) needed ((,) binder value)) = L.not needed || (case (,) binder value of {
      (,) (Just field) (XEVar name) -> eqName field name;
      _ -> False
    });
    forwards tag mask (XErasedAlternative pat rhs) = case (,) pat (applications rhs) of {
      (,) (XConstructorPattern matched fields) ((,) (XEConstructor target) args) ->
        eqString tag matched && eqString tag target && L.length fields == L.length mask &&
        L.length args == L.length mask && L.all sameField (L.zip mask (L.zip fields args));
      _ -> False
    };
    roundTrip arms = L.length arms == M.size table &&
      L.all (\((,) tag mask) -> L.any (forwards tag mask) arms) (M.toList table);
    branch (XErasedAlternative pat rhs) = fmap (XErasedAlternative pat) (visit rhs);
    visit term = case term of {
      XELet n rhs body -> if independent rhs then fmap (XELet n rhs) (visit body)
        else case body of {
          XECase (XEVar subject) arms -> if eqName n subject && call rhs && roundTrip arms
            then Just rhs else Nothing;
          _ -> Nothing
        };
      XECase subject arms -> if independent subject then fmap (XECase subject) (L.mapM branch arms)
        else if call subject && roundTrip arms then Just subject else Nothing;
      _ -> case applications term of {
        (,) (XEConstructor tag) args -> case M.lookup compareString tag table of {
          Just fields -> if L.length args == L.length fields && L.all independent args
            then Just term else Nothing;
          Nothing -> Nothing
        };
        (,) (XEPrimitive PIfThenElse) [condition,yes,no] -> if independent condition then do {
          a <- visit yes; b <- visit no;
          Just (L.foldl XEApp (XEPrimitive PIfThenElse) [condition,a,b])
        } else Nothing;
        (,) (XEPrimitive PSeq) [first,next] -> if independent first
          then fmap (XEApp (XEApp (XEPrimitive PSeq) first)) (visit next) else Nothing;
        _ -> if call term then Just term else Nothing
      }
    }
  } in visit;
  -- A wrapper can also have callers that read the payload. Instantiate a
  -- fresh worker at this particular saturated call only after its demand
  -- proof succeeds. Lazy argument lets preserve sharing and lexical scope.
  rememberWorker name value templates = let { shadowed = IM.delete (nameId name) templates } in case lambdas value of {
    (,) params@((:) _ _) core@(XELetRec [_] _) -> if remainingSize 256 core >= 0
      then IM.insert (nameId name) ((,) params core) templates else shadowed;
    _ -> shadowed
  };
  observation templates term = case term of {
    XELetRec [_] _ -> Just (\arms -> freshPure (observedWorker term arms));
    XEApp _ _ -> case applications term of {
      (,) (XEVar name) args -> case IM.lookup (nameId name) templates of {
        Just ((,) params core) -> if L.length args == L.length params then
          Just (\arms -> case observedWorker core arms of {
            Nothing -> freshPure Nothing;
            Just changed -> do {
              fresh <- copy M.empty (L.foldr XEAbs changed params);
              case lambdas fresh of {
                (,) names body -> freshPure (Just (wrapScopeCalls (L.zip names args) body))
              }
            }
          }) else Nothing;
        Nothing -> Nothing
      };
      _ -> Nothing
    };
    _ -> Nothing
  };
  observedLet templates name rhs body = let {
    original = XELet name rhs body;
    scrutinizes term = case term of {
      XECase (XEVar subject) arms -> if eqName name subject &&
        L.all (\(XErasedAlternative _ use) -> occurrences 1 name use == 0) arms then Just arms else Nothing;
      _ -> Nothing
    };
    findCase term = case scrutinizes term of {
      Just arms -> Just arms;
      Nothing -> L.listToMaybe (L.mapMaybe findCase (subterms term))
    };
    -- Only one alternative of a case or conditional can be entered. Keep
    -- the original shared result for other uses, including escaping closures.
    selected offer branch = case scrutinizes branch of {
      Just arms -> do {
        result <- offer arms;
        case result of {
          Nothing -> freshPure branch;
          Just changed -> do { private <- copy M.empty changed; freshPure (XECase private arms) }
        }
      };
      Nothing -> case choices offer branch of { Just visit -> visit; Nothing -> freshPure branch }
    };
    choices offer term = case term of {
      XECase test branches -> if occurrences 1 name test == 0 then
        Just (do {
          arms <- traverseFresh (\(XErasedAlternative pat branch) -> do {
            value <- selected offer branch; freshPure (XErasedAlternative pat value)
          }) branches;
          freshPure (XECase test arms)
        }) else Nothing;
      _ -> case applications term of {
        (,) (XEPrimitive PIfThenElse) [test,yes,no] -> if occurrences 1 name test == 0 then
          Just (do { a <- selected offer yes; b <- selected offer no;
            freshPure (L.foldl XEApp (XEPrimitive PIfThenElse) [test,a,b]) }) else Nothing;
        _ -> Nothing
      }
    }
  } in case observation templates rhs of {
      Nothing -> freshPure original;
      Just offer -> case scrutinizes body of {
        Just arms -> do { changed <- offer arms; freshPure (XECase (L.fromMaybe rhs changed) arms) };
        Nothing -> case choices offer body of {
          Just visit -> do { value <- visit; freshPure (XELet name rhs value) };
          Nothing -> case if remainingSize 256 body >= 0 && occurrences 2 name body == 1
              then findCase body else Nothing of {
            Nothing -> freshPure original;
            Just rows -> do { changed <- offer rows; freshPure (XELet name (L.fromMaybe rhs changed) body) }
          }
        }
      }
  };
  -- A complete call to a local worker has the same meaning on each invocation
  -- of a callback when its arguments all predate that callback. Keep the call
  -- lazy and share each occurrence independently, even for different evidence.
  scopeSharedCalls :: Bool -> IntMap Int -> XErased -> Fresh XErased;
  scopeSharedCalls = scopeObservedCalls IM.empty;
  scopeObservedCalls templates inside arities term = let {
    visit = scopeObservedCalls templates inside arities;
    alternative (XErasedAlternative pattern rhs) = do {
      let { names = X.patternNames pattern };
      result <- scopeObservedCalls (dropCallNames names templates) inside (dropCallNames names arities) rhs;
      freshPure (XErasedAlternative pattern result)
    }
  } in case term of {
    XELet name value body -> do {
      (,) bindings rhs <- scopeWorkerTemplates templates inside arities value;
      let { next = case (,) inside (lambdas value) of {
        (,) True ((,) ((:) x xs) _) -> IM.insert (nameId name) (1 + L.length xs) arities;
        _ -> IM.delete (nameId name) arities
      } };
      rest <- scopeObservedCalls (rememberWorker name rhs templates) inside next body;
      result <- observedLet templates name rhs rest;
      freshPure (wrapScopeCalls bindings result)
    };
    XEAbs _ _ -> do {
      (,) bindings rhs <- scopeWorkerTemplates templates inside arities term;
      freshPure (wrapScopeCalls bindings rhs)
    };
    XELetRec definitions body -> let {
      names = L.map L.fst definitions;
      within = scopeObservedCalls (dropCallNames names templates) inside (dropCallNames names arities);
      binding ((,) n rhs) = do { r <- within rhs; freshPure ((,) n r) }
    } in do { ds <- traverseFresh binding definitions; b <- within body; freshPure (XELetRec ds b) };
    XECase subj branches -> do {
      s <- visit subj; bs <- traverseFresh alternative branches;
      changed <- case observation templates s of { Nothing -> freshPure Nothing; Just offer -> offer bs };
      freshPure (XECase (L.fromMaybe s changed) bs)
    };
    _ -> children visit term
  };
  wrapScopeCalls :: [] ((,) XName XErased) -> XErased -> XErased;
  wrapScopeCalls bindings body = L.foldr (\((,) name value) -> XELet name value) body bindings;
  blockCallNames :: [] XName -> IntSet -> IntSet;
  blockCallNames names seen = L.foldlStrict (\known n -> IS.insert (nameId n) known) seen names;
  dropCallNames :: forall a. [] XName -> IntMap a -> IntMap a;
  dropCallNames names seen = L.foldlStrict (\known n -> IM.delete (nameId n) known) seen names;
  scopeWorkerCalls :: Bool -> IntMap Int -> XErased -> Fresh ((,) ([] ((,) XName XErased)) XErased);
  scopeWorkerCalls = scopeWorkerTemplates IM.empty;
  scopeWorkerTemplates templates inside arities term = case lambdas term of {
    (,) [] _ -> do { result <- scopeObservedCalls templates inside arities term; freshPure ((,) [] result) };
    (,) names core -> do {
      let { available = dropCallNames names arities };
      (,) floats raw <- if IM.null available then freshPure ((,) [] core)
        else collectScopeCalls available (blockCallNames names IS.empty) core;
      result <- scopeObservedCalls (dropCallNames names templates) True available raw;
      freshPure ((,) floats (L.foldr XEAbs result names))
    }
  };
  collectScopeCalls :: IntMap Int -> IntSet -> XErased -> Fresh ((,) ([] ((,) XName XErased)) XErased);
  collectScopeCalls arities blocked term = let {
    visit = collectScopeCalls arities blocked;
    withNames names = collectScopeCalls arities (blockCallNames names blocked);
    constant arg = case arg of { XEVar v -> L.not (IS.member (nameId v) blocked); _ -> False };
    spine head args = do {
      (,) hs h <- head; rows <- traverseFresh visit args;
      freshPure ((,) (L.append hs (L.concatMap L.fst rows)) (L.foldl XEApp h (L.map L.snd rows)))
    };
    takeCall count args = case args of {
      [] -> if count == 0 then Just ((,) [] []) else Nothing;
      (:) a rest -> if count == 0 then Just ((,) [] args)
        else if constant a then case takeCall (count - 1) rest of {
          Nothing -> Nothing; Just ((,) front back) -> Just ((,) ((:) a front) back)
        } else Nothing
    };
    binding scope ((,) name rhs) = do { (,) fs r <- scope rhs; freshPure ((,) fs ((,) name r)) };
    branch (XErasedAlternative pattern rhs) = do {
      (,) fs r <- withNames (X.patternNames pattern) rhs; freshPure ((,) fs (XErasedAlternative pattern r))
    }
  } in case term of {
    XEApp _ _ -> case applications term of {
      (,) h args -> let { original = spine (visit h) args } in case h of {
        XEVar f -> if IS.member (nameId f) blocked then original else case IM.lookup (nameId f) arities of {
          Nothing -> original;
          Just n -> case takeCall n args of {
            Nothing -> original;
            Just ((,) stable rest) -> do {
              v <- freshName; spine (freshPure ((,) [(,) v (L.foldl XEApp h stable)] (XEVar v))) rest
            }
          }
        };
        _ -> original
      }
    };
    XELet n v b -> do {
      (,) vs value <- visit v; (,) bs body <- withNames [n] b;
      freshPure ((,) (L.append vs bs) (XELet n value body))
    };
    XELetRec ds body -> let { inner = withNames (L.map L.fst ds) } in do {
      rows <- traverseFresh (binding inner) ds; (,) bs b <- inner body;
      freshPure ((,) (L.append (L.concatMap L.fst rows) bs) (XELetRec (L.map L.snd rows) b))
    };
    XECase x alts -> do {
      (,) xs v <- visit x; rows <- traverseFresh branch alts;
      freshPure ((,) (L.append xs (L.concatMap L.fst rows)) (XECase v (L.map L.snd rows)))
    };
    _ -> freshPure ((,) [] term)
  };

  compactRecursiveArguments = Recursive.compactRecursiveArguments;
  -- Specialize a private recursive worker entered by one saturated call.
  -- A static function argument stays fixed when every recursive call passes
  -- the formal itself or the same primitive. Any partial application, escape,
  -- or different argument keeps the original calling convention.
  compactStaticRecursion :: XErased -> XErased;
  compactStaticRecursion expression =
    L.fst (runFresh (specializeStaticRecursion expression) (L.advanceIdentity (maxIdentity expression) 1));
  specializeStaticRecursion :: XErased -> Fresh XErased;
  specializeStaticRecursion expression = do {
    normalized <- children specializeStaticRecursion expression;
    case normalized of {
      -- Encoding the canonical character list of a literal gives that string.
      XEApp (XEPrimitive PTextFromChars) (XEApp (XEPrimitive PTextToChars) literal@(XEString _)) ->
        freshPure literal;
      XELetRec [((,) worker rhs)] entry -> case (,) (lambdas rhs) (applications entry) of {
        (,) ((,) parameters body) ((,) (XEVar called) arguments) ->
          let {
            slots = L.zipWith (\parameter argument -> (,) parameter (staticPrimitive argument))
              parameters arguments;
            fixed = L.mapMaybe (\((,) name expected) -> case expected of {
              Just primitive -> Just ((,) name (XEPrimitive primitive)); Nothing -> Nothing
            }) slots;
            retained = L.mapMaybe (\((,) name expected) -> case expected of {
              Nothing -> Just name; Just _ -> Nothing
            }) slots
          } in if eqName worker called && L.length parameters == L.length arguments &&
                    L.not (L.null fixed) && L.not (L.null retained) &&
                    L.all (\argument -> occurrences 1 worker argument == 0) arguments &&
                    uniformStaticRecursion worker slots body
          then do {
            let { plan = L.map L.snd slots };
            contracted <- contractStaticRecursion worker plan body;
            specialized <- copy (M.fromList compareName fixed) contracted;
            freshPure (XELetRec [((,) worker (L.foldr XEAbs specialized retained))]
              (L.foldl XEApp (XEVar worker) (dynamicArguments plan arguments)))
          } else freshPure normalized;
        _ -> freshPure normalized
      };
      XELetRec bindings _ -> if textWorkerGroup bindings then foldStaticConversions normalized else freshPure normalized;
      _ -> freshPure normalized
    }
  };
  -- A direct primitive argument from a sibling starts a bounded local analysis.
  -- Check every use of each private function, including references in argument
  -- position. A partial call or escape makes all its formals unknown.
  textWorkerGroup bindings = case bindings of {
    (:) _ ((:) _ _) -> L.null (L.drop 4 bindings) && L.any (\((,) self fn) ->
      case applications (L.snd (lambdas fn)) of {
        (,) (XEVar target) args -> L.not (eqName target self) &&
          L.any (\entry -> eqName target (L.fst entry)) bindings &&
          L.any textConverter args;
        _ -> False
      }) bindings;
    _ -> False
  };
  textConverter term = case term of { XEPrimitive PTextFromChars -> True; _ -> False };
  privateFunctions term rest = let {
    put ((,) name fn) tail = case lambdas fn of {
      (,) [] _ -> tail; (,) parameters _ -> (:) ((,) name parameters) tail
    };
    below = L.foldr privateFunctions rest (subterms term)
  } in case term of {
    XELet name rhs _ -> put ((,) name rhs) below;
    XELetRec defs _ -> L.foldr put below defs;
    _ -> below
  };
  regionBinders term rest = let { below = L.foldr regionBinders rest (subterms term) } in case term of {
    XEAbs n _ -> (:) n below;
    XELet n _ _ -> (:) n below;
    XELetRec defs _ -> L.foldr (\entry tail -> (:) (L.fst entry) tail) below defs;
    XECase _ branches -> L.foldr (\(XErasedAlternative pattern _) tail ->
      L.append (X.patternNames pattern) tail) below branches;
    _ -> below
  };
  privateCalls functions known term = case applications term of {
    (,) head args -> let {
      here = case head of {
        XEVar target -> if M.member compareName target functions
          then M.insertWith compareName L.append target [args] known else known;
        _ -> L.foldlStrict (privateCalls functions) known (subterms head)
      }
    } in L.foldlStrict (privateCalls functions) here args
  };
  -- Nothing rules out a slot. Otherwise it records the supplying formals and
  -- whether any call supplies the converter directly.
  conversionInputs functions calls = L.concatMap (\((,) target parameters) ->
    let { uses = M.findWithDefault compareName [] target calls;
          arity = L.length parameters;
          add observed value = case observed of {
            Nothing -> Nothing;
            Just ((,) concrete names) -> case value of {
              XEPrimitive PTextFromChars -> Just ((,) True names);
              XEVar name -> Just ((,) concrete ((:) name names));
              _ -> Nothing
            }
          };
          inputs = L.foldlStrict (L.zipWith add) (L.map (\_ -> Just ((,) False [])) parameters) uses
    } in if L.null uses || L.any (\args -> L.length args /= arity) uses then []
      else L.mapMaybe (\((,) name value) -> case value of {
        Nothing -> Nothing; Just supplied -> Just ((,) name supplied)
      }) (L.zip parameters inputs)) (M.toList functions);
  -- Each newly certified formal has a concrete supplier. A self-forwarding
  -- call preserves it. Unseeded or mutually dependent unknowns remain opaque.
  certifiedConversions limit inputs known =
    if limit == 0 then known else let {
      next = L.foldlStrict (\found ((,) slot ((,) concrete names)) ->
        if (concrete || L.any (\name -> S.member compareName name known) names) &&
           L.all (\name -> eqName name slot || S.member compareName name known) names
        then S.insert compareName slot found else found) known inputs
    } in if S.size next == S.size known then known else certifiedConversions (limit - 1) inputs next;
  -- Only a known positive-arity primitive can erase this seq. Preserve every
  -- other binding and demand, including a converter supplied as a computation.
  foldConversionText known expression = do {
    value <- children (foldConversionText known) expression;
    let { isConverter item = case item of {
          XEVar name -> S.member compareName name known; _ -> textConverter item
        } };
    freshPure (case value of {
      XELet bound rhs (XEApp (XEApp (XEPrimitive PSeq) (XEVar forced)) (XEVar returned)) ->
        if eqName bound forced && eqName bound returned && isConverter rhs
        then XEPrimitive PTextFromChars else value;
      XEApp fn (XEApp (XEPrimitive PTextToChars) literal@(XEString _)) ->
        if isConverter fn then literal else value;
      XEApp (XEPrimitive PStringLength) (XEString text) -> XEInt (stringLength text);
      XEApp (XEApp (XEPrimitive PAddInt) (XEInt left)) (XEInt right) -> XEInt (left + right);
      _ -> value
    })
  };
  foldStaticConversions expression =
    if remainingSize 16384 expression < 0 then freshPure expression else let {
      definitions = privateFunctions expression [];
      binders = regionBinders expression [];
      bound = S.fromList compareName binders;
      -- The checked optimizer normally gives binders unique identities. Keep
      -- ambiguous hand-built terms on the ordinary path as well.
      scoped = S.size bound == L.length binders &&
        S.null (S.intersection compareName bound (free expression))
    } in if L.not (L.null (L.drop 16 definitions)) || L.not scoped then freshPure expression else let {
      functions = M.fromList compareName definitions;
      inputs = conversionInputs functions (privateCalls functions M.empty expression);
      certified = certifiedConversions 12 inputs S.empty
    } in if S.null certified then freshPure expression else do {
      folded <- foldConversionText certified expression;
      contractConversionFormals functions certified folded
    };
  -- Certified private functions can omit a converter from both binders and
  -- saturated calls. Keep all-static functions as functions to preserve WHNF.
  contractConversionFormals :: Map XName ([] XName) -> Set XName -> XErased -> Fresh XErased;
  contractConversionFormals functions certified expression = let {
    known name = S.member compareName name certified;
    select parameters = if L.all known parameters then [] else L.filter known parameters;
    removed = S.fromList compareName (L.concatMap select (M.elems functions));
    drops name = S.member compareName name removed;
    plan parameters = if L.any drops parameters
      then Just (L.map (\name -> if drops name then Just PTextFromChars else Nothing) parameters)
      else Nothing;
    plans = M.mapMaybe plan functions;
    visit term = case term of {
      XEVar name -> freshPure (if drops name then XEPrimitive PTextFromChars else term);
      XEAbs name body -> if drops name then visit body else children visit term;
      XEApp _ _ -> case applications term of {
        (,) head arguments -> let {
          retained = case head of {
            XEVar target -> case M.lookup compareName target plans of {
              Just slots -> dynamicArguments slots arguments; Nothing -> arguments
            };
            _ -> arguments
          }
        } in do {
          callee <- visit head;
          operands <- traverseFresh visit retained;
          freshPure (L.foldl XEApp callee operands)
        }
      };
      _ -> children visit term
    }
  } in if S.null removed then freshPure expression else visit expression;
  staticPrimitive :: XErased -> Maybe Primitive;
  staticPrimitive expression = case expression of {
    XEPrimitive primitive -> if P.primitiveArity primitive > 0 then Just primitive else Nothing;
    _ -> Nothing
  };
  dynamicArguments :: [] (Maybe Primitive) -> [] XErased -> [] XErased;
  dynamicArguments slots arguments = L.mapMaybe (\((,) expected argument) -> case expected of {
    Nothing -> Just argument; Just _ -> Nothing
  }) (L.zip slots arguments);
  uniformStaticRecursion :: XName -> [] ((,) XName (Maybe Primitive)) -> XErased -> Bool;
  uniformStaticRecursion worker slots = let {
    forwarding ((,) ((,) formal expected) argument) = case expected of {
      Nothing -> True;
      Just primitive -> case argument of {
        XEVar name -> eqName formal name;
        XEPrimitive p -> P.primitiveCode p == P.primitiveCode primitive;
        _ -> False
      }
    };
    visit term = case applications term of {
      (,) (XEVar name) args ->
        if eqName name worker
        then L.length slots == L.length args && L.all forwarding (L.zip slots args) && L.all visit args
        else L.all visit args;
      (,) head args -> L.all visit (subterms head) && L.all visit args
    }
  } in visit;
  contractStaticRecursion :: XName -> [] (Maybe Primitive) -> XErased -> Fresh XErased;
  contractStaticRecursion worker slots expression = case applications expression of {
    (,) (XEVar target) args -> if eqName target worker then do {
      kept <- traverseFresh (contractStaticRecursion worker slots) (dynamicArguments slots args);
      freshPure (L.foldl XEApp (XEVar worker) kept)
    } else children (contractStaticRecursion worker slots) expression;
    _ -> children (contractStaticRecursion worker slots) expression
  };
  -- Recognize finite nonrecursive iterators by binding identity. A summary is
  -- the number of applications of the first parameter to the second; it does
  -- not depend on source names, types' printed spelling or a benchmark size.
  -- Counts are bounded before addition. Recursive groups and unknown callbacks
  -- keep the ordinary optimizer path.
  addIterationCounts a b =
    if a <= 2147483647 - b then Just (a + b) else Nothing;
  iterationBodyInt :: IntMap Int -> XName -> XName -> XErased -> Maybe Int;
  iterationBodyInt summaries step argument expression = case expression of {
    XEVar name -> if eqName name argument then Just 0 else Nothing;
    XEApp (XEVar name) value -> if eqName name step then case iterationBodyInt summaries step argument value of {
      Just count -> addIterationCounts 1 count; Nothing -> Nothing
    } else Nothing;
    XEApp (XEApp (XEVar name) (XEVar callback)) value ->
      if eqName callback step then case IM.lookup (nameId name) summaries of {
        Just count -> case iterationBodyInt summaries step argument value of {
          Just rest -> addIterationCounts count rest; Nothing -> Nothing
        };
        Nothing -> Nothing
      } else Nothing;
    _ -> Nothing
  };
  iterationBody summaries step argument expression =
    iterationBodyInt (nameMapToIntMap summaries) step argument expression;
  iterationSummaryInt :: IntMap Int -> XErased -> Maybe Int;
  iterationSummaryInt summaries expression = case expression of {
    XEAbs step (XEAbs argument body) ->
      if eqName step argument then Nothing else
        iterationBodyInt (IM.delete (nameId step) (IM.delete (nameId argument) summaries)) step argument body;
    XEVar name -> IM.lookup (nameId name) summaries;
    _ -> Nothing
  };
  iterationSummary summaries expression = iterationSummaryInt (nameMapToIntMap summaries) expression;
  data IterationStep = IntegerTranslation Int | BooleanNegation;
  iterationStep expression = case expression of {
    XEAbs parameter body -> case applications body of {
      (,) (XEPrimitive PAddInt) [XEVar name,XEInt amount] ->
        if eqName name parameter then Just (IntegerTranslation amount) else Nothing;
      (,) (XEPrimitive PAddInt) [XEInt amount,XEVar name] ->
        if eqName name parameter then Just (IntegerTranslation amount) else Nothing;
      (,) (XEPrimitive PSubInt) [XEVar name,XEInt amount] ->
        if eqName name parameter then Just (IntegerTranslation (0 - amount)) else Nothing;
      (,) (XEPrimitive PIfThenElse) [XEVar name,XEBool False,XEBool True] ->
        if eqName name parameter then Just BooleanNegation else Nothing;
      _ -> Nothing
    };
    _ -> Nothing
  };
  reduceIterationInt :: IntMap Int -> XErased -> XErased;
  reduceIterationInt summaries expression = case applications expression of {
    (,) (XEVar name) [callback,argument] -> case IM.lookup (nameId name) summaries of {
      Nothing -> expression;
      Just count -> if count == 0 then argument else case iterationStep callback of {
        Just (IntegerTranslation amount) ->
          -- Language Int operations wrap at 64 bits; translation composition
          -- therefore uses the same multiplication/addition ring. No Double
          -- reassociation, quotient, effect or general callback is admitted.
          XEApp (XEApp (XEPrimitive PAddInt) argument) (XEInt (count * amount));
        Just BooleanNegation -> if count % 2 == 0 then argument
          else XEApp (XEApp (XEApp (XEPrimitive PIfThenElse) argument) (XEBool False)) (XEBool True);
        Nothing -> expression
      }
    };
    _ -> expression
  };
  reduceIteration summaries expression = reduceIterationInt (nameMapToIntMap summaries) expression;
  simplifyIterationsInt :: IntMap Int -> XErased -> XErased;
  simplifyIterationsInt summaries expression = case expression of {
    XEAbs name body -> XEAbs name (simplifyIterationsInt (IM.delete (nameId name) summaries) body);
    XEApp function argument -> reduceIterationInt summaries
      (XEApp (simplifyIterationsInt summaries function) (simplifyIterationsInt summaries argument));
    XELet name value body -> let {
      normalized = simplifyIterationsInt summaries value;
      following = case iterationSummaryInt summaries normalized of {
        Just count -> IM.insert (nameId name) count summaries;
        Nothing -> IM.delete (nameId name) summaries
      }
    } in XELet name normalized (simplifyIterationsInt following body);
    XELetRec bindings body -> let {
      scope = L.foldlStrict (\current entry -> IM.delete (nameId (L.fst entry)) current) summaries bindings
    } in XELetRec (L.map (\((,) name value) -> (,) name (simplifyIterationsInt scope value)) bindings)
      (simplifyIterationsInt scope body);
    XECase subject alternatives -> XECase (simplifyIterationsInt summaries subject)
      (L.map (\(XErasedAlternative pattern body) -> XErasedAlternative pattern
        (simplifyIterationsInt (L.foldlStrict (\current name -> IM.delete (nameId name) current)
          summaries (X.patternNames pattern)) body)) alternatives);
    _ -> expression
  };
  simplifyIterations summaries expression = simplifyIterationsInt (nameMapToIntMap summaries) expression;
  -- Normalize one complete first-order integer expression before the checked
  -- optimizer copies its declaration spine. A summary retains its one demanded
  -- binder even when its coefficient wraps to zero. A unary field can pass
  -- through only a matching constructor and selector proven in this scope.
  affineFieldInt :: IntMap UnaryConstructorUse -> XErased -> Maybe ((,,) XName Int Int);
  affineFieldInt facts expression = let {
    child = affineFieldInt facts;
    offset n arg = fmap (\((,,) name factor c) -> (,,) name factor (c + n)) (child arg);
    times n arg = fmap (\((,,) name factor c) -> (,,) name (factor * n) (c * n)) (child arg)
  } in case expression of {
    XEVar name -> Just ((,,) name 1 0);
    XEApp (XEVar select) (XEApp (XEVar build) arg) -> case IM.lookup (nameId select) facts of {
      Just (SelectsField wanted) -> case IM.lookup (nameId build) facts of {
        Just (BuildsField actual) -> if eqString wanted actual then child arg else Nothing;
        _ -> Nothing
      };
      _ -> Nothing
    };
    XEApp (XEApp (XEPrimitive PAddInt) left) right -> case (,) left right of {
      (,) (XEInt n) arg -> offset n arg;
      (,) arg (XEInt n) -> offset n arg;
      _ -> case child left of {
        Just ((,,) name a c) -> case child right of {
          Just ((,,) other b d) -> if eqName name other then Just ((,,) name (a + b) (c + d)) else Nothing;
          Nothing -> Nothing
        };
        Nothing -> Nothing
      }
    };
    XEApp (XEApp (XEPrimitive PMulInt) left) right -> case (,) left right of {
      (,) (XEInt n) arg -> times n arg;
      (,) arg (XEInt n) -> times n arg;
      _ -> Nothing
    };
    _ -> Nothing
  };
  affineField facts expression = affineFieldInt (nameMapToIntMap facts) expression;
  -- Shared checked declarations can contain erased identity coercions and
  -- local aliases. Resolve only aliases of the sole argument. Each alias RHS
  -- sees its outer scope, and a matching field return sees the pattern scope.
  skipIdentity expression = case expression of {
    XEApp (XEAbs x (XEVar y)) a -> if eqName x y then skipIdentity a else expression;
    _ -> expression
  };
  argumentAlias names term = case skipIdentity term of {
    XEVar n -> S.member compareName n names; _ -> False
  };
  scopedUnaryUse expression = case skipIdentity expression of {
    XEAbs parameter value -> let {
      body names term = case skipIdentity term of {
        XELet n rhs rest -> if argumentAlias names rhs then body (S.insert compareName n names) rest else Nothing;
        XEApp (XEConstructor constructor) arg ->
          if argumentAlias names arg then Just (BuildsField constructor) else Nothing;
        XECase subject [XErasedAlternative (XConstructorPattern constructor [Just field]) result] ->
          if argumentAlias names subject then case skipIdentity result of {
            XEVar n -> if eqName n field then Just (SelectsField constructor) else Nothing;
            _ -> Nothing
          } else Nothing;
        _ -> Nothing
      }
    } in body (S.singleton parameter) value;
    _ -> Nothing
  };
  -- A saturated call to a lambda that returns its parameter does not
  -- evaluate the remaining arguments. Keep excess applications in order.
  scopedProjection expression = case lambdas expression of {
    (,) ((:) first rest) (XEVar selected) -> let {
      parameters = (:) first rest;
      arity = L.length parameters;
      position i remaining = case remaining of {
        [] -> Nothing;
        (:) name tail -> if eqName name selected then Just (ProjectsArgument arity i)
          else position (i - 1) tail
      }
    } in position (arity - 1) (L.reverse parameters);
    _ -> Nothing
  };
  projectApplicationInt :: IntMap UnaryConstructorUse -> XErased -> Maybe XErased;
  projectApplicationInt facts original = case applications original of {
    (,) (XEVar name) arguments -> case IM.lookup (nameId name) facts of {
      Just (ProjectsArgument arity index) -> case L.splitAt arity arguments of {
        (,) prefix rest -> if L.length prefix == arity then case L.drop index prefix of {
          (:) argument _ -> Just (L.foldl XEApp argument rest);
          _ -> Nothing
        } else Nothing
      };
      _ -> Nothing
    };
    _ -> Nothing
  };
  projectApplication facts original = projectApplicationInt (nameMapToIntMap facts) original;
  data ScopedInput a = OtherInput | LambdaInput XName a |
    LetInput XName a a | RecursiveInput XName a a | ApplicationInput a a;
  erasedScope term = case term of {
    XEAbs name body -> LambdaInput name body;
    XELet name value body -> LetInput name value body;
    XELetRec [(,) name rhs] body -> RecursiveInput name rhs body;
    XEApp fn arg -> ApplicationInput fn arg;
    _ -> OtherInput
  };
  typedScope term = case skipTypeWrappers term of {
    XAbs name _ body -> LambdaInput name body;
    XInstantiationSpine head rows -> typedScope (X.expandInstantiationSpine head rows);
    XLet name value body -> LetInput name value body;
    XLetRec [(,,) name _ rhs] body -> RecursiveInput name rhs body;
    XApp fn arg -> ApplicationInput fn arg;
    _ -> OtherInput
  };
  foldScopedFieldsInt = foldScopedUsingInt erasedScope L.id foldKnownConstructor;
  eraseScopedFieldsInt = foldScopedUsingInt typedScope X.erase foldTypedConstructor;
  foldScopedFields facts expression = foldScopedFieldsInt (nameMapToIntMap facts) expression;
  eraseScopedFields facts expression = eraseScopedFieldsInt (nameMapToIntMap facts) expression;
  foldScopedUsing inspect erase foldArgument facts expression =
    foldScopedUsingInt inspect erase foldArgument (nameMapToIntMap facts) expression;
  -- Follow declaration scopes on the input representation. A successful
  -- constructor fold only erases fields that survive in the resulting term.
  foldScopedUsingInt inspect erase foldArgument = let {
    visit facts expression = let { original = erase expression } in case inspect expression of {
      LetInput name value body -> let {
        normalized = visit facts value;
        role = case scopedProjection normalized of {
          Just projection -> Just projection;
          Nothing -> scopedUnaryUse (erase value)
        };
        following = case role of {
          Just found -> IM.insert (nameId name) found facts;
          Nothing -> IM.delete (nameId name) facts
        }
      } in XELet name normalized (visit following body);
      RecursiveInput name value body -> let { rhs = erase value } in case constructorFold name rhs of {
        Just rules -> XELetRec [(,) name rhs]
          (visit (IM.insert (nameId name) (FoldsConstructors rules) facts) body);
        Nothing -> original
      };
      LambdaInput name body -> XEAbs name (visit (IM.delete (nameId name) facts) body);
      ApplicationInput _ arg -> let {
        affine = case affineFieldInt facts original of {
          Just ((,,) name factor offset) -> affineIntTerm name factor offset;
          Nothing -> original
        };
        ordinary = case original of {
          XEApp (XEVar name) _ -> case IM.lookup (nameId name) facts of {
            Just (FoldsConstructors rules) -> L.fromMaybe original (foldArgument rules arg);
            _ -> affine
          };
          _ -> affine
        }
      } in if IM.null facts then original else L.fromMaybe ordinary (projectApplicationInt facts original);
      OtherInput -> original
    }
  } in visit;
  -- This extra algebraic pass is for finite checked programs. Its rewrites
  -- introduce no binders and preserve evaluation of the single input value.
  optimizeChecked expression = optimizeAfterFields (foldScopedFieldsInt IM.empty expression);
  optimizeCheckedTerm term = compactRecursiveArguments (optimizeAfterFields (eraseScopedFieldsInt IM.empty term));
  optimizeAfterFields expression = optimizeOwnedWith (optimizeLetSharing True (checkedIdentitiesInt IM.empty))
    (simplifyIterationsInt IM.empty (simplifyTranslationsInt IM.empty expression));
  -- A translation evaluates its one Int input once and adds a constant in
  -- the language's wrapping Int64 ring. Retain every unknown/effectful body.
  -- Summaries follow resolved binder identities and never cross shadowing.
  translationBodyInt :: IntMap Int -> XName -> XErased -> Maybe Int;
  translationBodyInt summaries parameter expression = case expression of {
    XEVar name -> if eqName name parameter then Just 0 else Nothing;
    XEApp (XEVar name) value -> case IM.lookup (nameId name) summaries of {
      Just amount -> fmap (\rest -> amount + rest) (translationBodyInt summaries parameter value);
      Nothing -> Nothing
    };
    XEApp (XEApp (XEPrimitive PAddInt) value) (XEInt amount) ->
      fmap (\rest -> rest + amount) (translationBodyInt summaries parameter value);
    XEApp (XEApp (XEPrimitive PAddInt) (XEInt amount)) value ->
      fmap (\rest -> amount + rest) (translationBodyInt summaries parameter value);
    XEApp (XEApp (XEPrimitive PSubInt) value) (XEInt amount) ->
      fmap (\rest -> rest - amount) (translationBodyInt summaries parameter value);
    _ -> Nothing
  };
  translationBody summaries parameter expression =
    translationBodyInt (nameMapToIntMap summaries) parameter expression;
  translationSummaryInt :: IntMap Int -> XErased -> Maybe Int;
  translationSummaryInt summaries expression = case expression of {
    XEAbs parameter body -> translationBodyInt (IM.delete (nameId parameter) summaries) parameter body;
    XEVar name -> IM.lookup (nameId name) summaries;
    _ -> Nothing
  };
  translationSummary summaries expression = translationSummaryInt (nameMapToIntMap summaries) expression;
  translated amount argument = if amount == 0 then argument
    else XEApp (XEApp (XEPrimitive PAddInt) argument) (XEInt amount);
  simplifyTranslationsInt :: IntMap Int -> XErased -> XErased;
  simplifyTranslationsInt summaries expression = case expression of {
    XEAbs name body -> let { scope = IM.delete (nameId name) summaries } in
      XEAbs name (case translationBodyInt scope name body of {
        Just amount -> translated amount (XEVar name);
        Nothing -> simplifyTranslationsInt scope body
      });
    XEApp function argument -> let {
      value = simplifyTranslationsInt summaries argument;
      normalized = simplifyTranslationsInt summaries function
    } in case normalized of {
      XEVar name -> case IM.lookup (nameId name) summaries of {
        Just amount -> translated amount value; Nothing -> XEApp normalized value
      };
      _ -> XEApp normalized value
    };
    XELet name value body -> let {
      normalized = simplifyTranslationsInt summaries value;
      following = case translationSummaryInt summaries normalized of {
        Just amount -> IM.insert (nameId name) amount summaries;
        Nothing -> IM.delete (nameId name) summaries
      }
    } in XELet name normalized (simplifyTranslationsInt following body);
    XELetRec bindings body -> let {
      scope = L.foldlStrict (\current entry -> IM.delete (nameId (L.fst entry)) current) summaries bindings
    } in XELetRec (L.map (\((,) name value) -> (,) name (simplifyTranslationsInt scope value)) bindings)
      (simplifyTranslationsInt scope body);
    XECase subject alternatives -> XECase (simplifyTranslationsInt summaries subject)
      (L.map (\(XErasedAlternative pattern body) -> XErasedAlternative pattern
        (simplifyTranslationsInt (L.foldlStrict (\current name -> IM.delete (nameId name) current)
          summaries (X.patternNames pattern)) body)) alternatives);
    _ -> expression
  };
  simplifyTranslations summaries expression = simplifyTranslationsInt (nameMapToIntMap summaries) expression;
  optimizeOwned :: XErased -> XErased;
  optimizeOwned = optimizeOwnedWith optimizeOwnedWork;
  optimizeOwnedWith work expression =
    case runFresh (work expression) (L.advanceIdentity 1 (maxIdentity expression)) of {
      (,) normalized seed ->
        case runFresh (copyInt IM.empty normalized) 0 of {
          (,) result next -> result
        }
    };
  optimizeWork :: XErased -> Fresh XErased;
  optimizeWork expression =
    do {
      unique <- copyInt IM.empty expression;
      clean <- identities unique;
      recursive <- fixedPoints clean;
      let {
        arities = constructorArities recursive
      };
      lifted <- liftConstructorFields arities recursive;
      simple <- iterations arities 16 lifted;
      specialized <- specializeHigherOrder simple;
      iterations arities 16 specialized
    };
  optimize :: XErased -> XErased;
  optimize expression =
    case runFresh (optimizeWork expression) (L.advanceIdentity 1 (maxIdentity expression)) of {
      (,) normalized seed ->
        case runFresh (copyInt IM.empty normalized) 0 of {
          (,) result next -> result
        }
    }

}
