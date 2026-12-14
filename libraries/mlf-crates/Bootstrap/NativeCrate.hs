-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.NativeCrate
  (Contract, nativeABI, contractIdentity, contractCrate, contractImports, contractExports,
   contractTags, contractDirectWorkers, contractDirectImports,
   DirectProviderWorker(..), DirectImportUse(..),
   PreparedHofTemplate(..), PreparedImportDemand(..),
   phtKey, phtArity, phtNodeCount, phtStaticMask, phtBody,
   pidArity, pidStrictOrder,
   prepareImportedHofTemplates, prepareImportDemandSummaries,
   Unfolding, unfoldingRequests, tailUnfoldingRequests, crateForeignKeys,
   collectUnfoldings, collectUnfoldingsWithDepth,
   extractUnfoldingTable, unfoldingsFromTable, allUnfoldingsFromTable,
   emitLibraryWithDirect, emitLibraryWithUnfoldings, emitLibraryFromObjects, emitLibrary,
   emitProgramFromInterfaces, emitProgramFromInterfacesWithDirect) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Primitive as P;
  import Bootstrap.Std;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.IndexVec as V;
  import qualified Bootstrap.CrateArtifact as A;
  import qualified Bootstrap.Module as Modules;
  import qualified Bootstrap.OpenFragment as Open;
  import qualified Bootstrap.Separate as Separate;
  import qualified Bootstrap.UnfoldingArtifact as UT;
  import qualified Bootstrap.Constraint as C;
  import qualified Bootstrap.X.Type as T;
  import qualified Bootstrap.X.Checked as Checked;
  import qualified Bootstrap.X.Syntax as X;
  import qualified Bootstrap.RuntimeIR as IR;
  import qualified Bootstrap.X.Traversal as Traversal;
  import qualified Bootstrap.LLVM as LLVM;
  import qualified Bootstrap.LLVM.Build as Build;
  import qualified Bootstrap.LLVM.Codegen as Codegen;
  import qualified Bootstrap.LLVM.Library as ABI;

  nativeABI :: String;
  nativeABI = "mlf-crate-boxed/2";
  data DirectProviderWorker = DirectProviderWorker String String Int Int ([] Int);
  data DirectImportUse = DirectImportUse String String Int Int Int ([] Int);
  -- The public product slots and factory arguments both use stable symbol order.
  -- A library has one physical getter slot containing this pure factory.
  data Contract = Contract String ABI.ExportLayout ABI.ExportLayout ([] ((,) String XType))
    ([] ((,) String ((,) Int Int))) ([] Codegen.DirectWorkerExport) ([] DirectImportUse);
  contractIdentity (Contract _ layout _ _ _ _ _) = ABI.identity layout;
  contractCrate (Contract crate _ _ _ _ _ _) = crate;
  contractImports (Contract _ _ _ imports _ _ _) = imports;
  contractExports (Contract _ logical _ _ _ _ _) = map (\((,,) key _ ty) -> (,) key ty) (ABI.exports logical);
  contractTags (Contract _ _ _ _ tags _ _) = tags;
  contractDirectWorkers (Contract _ _ _ _ _ workers _) = workers;
  contractDirectImports (Contract _ _ _ _ _ _ directImports) = directImports;
  withContractDirect :: [] Codegen.DirectWorkerExport -> [] DirectImportUse -> Contract -> Contract;
  withContractDirect workers directImports (Contract crate logical factory imports tags _ _) =
    Contract crate logical factory imports tags workers directImports;
  products (Contract _ logical _ _ _ _ _) = logical;
  physical (Contract _ _ factory _ _ _ _) = factory;
  factoryKey c = "mlf_crate_factory_" ++ contractIdentity c;
  factoryType c = foldr (\row rest -> XArrow (snd row) rest) (ABI.exportProductType (products c)) (contractImports c);
  requireKey key table = maybe (Left ("missing checked crate binding: " ++ key)) Right (M.lookup compareString key table);
  declarations closure = concatMap A.crateLoweredData closure;
  describe byName object identity = do {
    let { crate = A.crateId (A.objectInterface object) };
    fragments <- case object of {
      A.OpenCrateObject _ package -> Right (map snd (Open.packageFragments package));
      _ -> Left "native producer requires checked declaration groups"
    };
    let { own = M.fromList compareString (A.crateBindings (A.objectInterface object));
          foreignKeys = S.fromList compareString (concatMap (\f -> map (compose X.nameHint fst)
            (Open.parameters f)) fragments) };
    describeInterface byName crate identity (filter (\key -> not (M.member compareString key own)) (S.toList foreignKeys))
  };
  -- The body's required keys are certified by its producer. Reconstruct every
  -- slot and type from the actual checked interface closure before using them.
  describeInterface byName crate identity required = do {
    iface <- requireKey crate byName;
    ensure (eqString (A.crateEntry iface) "") "native producer requires a library crate";
    closure <- A.dependencyClosure byName [] [] [crate];
    let { own = M.fromList compareString (A.crateBindings iface);
          external = filter (\i -> not (eqString crate (A.crateId i))) closure;
          bindings = M.fromList compareString (concatMap A.crateBindings external);
          ds = declarations closure;
          rows = map (\((,) key ty) -> (,,) key (C.targetNameHint key) ty) (M.toList own) };
    ensure (eqList eqString required (S.toList (S.fromList compareString required)))
      "native factory imports are not unique and ordered";
    ensure (not (M.null own)) "native crate has no value exports";
    imports <- traverseEither (\key -> mapEither ((,) key) (requireKey key bindings)) required;
    logical <- ABI.prepareLayout identity rows ds;
    let { key = "mlf_crate_factory_" ++ identity;
          ty = foldr (\row rest -> XArrow (snd row) rest) (ABI.exportProductType logical) imports };
    factory <- ABI.prepareLayout identity [(,,) key key ty] ds;
    tags <- ABI.crateConstructorTags ds;
    Right (Contract crate logical factory imports (M.toList tags) [] [])
  };
  emptyState serial bindings ds = A.FragmentState serial bindings [] ds S.empty;
  numberImports signatures = zipWith (\i ((,) key ty) -> (,) key ((,) (XName i (C.targetNameHint key)) ty))
    (range 0 (length signatures - 1)) signatures;
  closeBodies state entry = foldEither (\rest spine -> Separate.graft spine rest) entry (A.fragmentBodies state);
  -- Keep the native factory's parameter order and types. A positively
  -- identified provider function can also replace a partial or first-class
  -- import. Freshen its binders before adding it to this factory.
  bindParameters :: Map String Unfolding -> Int -> [] ((,) String ((,) XName XType)) -> XTerm -> (,) Int XTerm;
  bindParameters templates serial rows body = let {
    bind ((,,) next parameters scoped) ((,) key ((,) name ty)) =
      case M.lookup compareString key templates of {
        Just (Unfolding _ (Just PrimitiveParameter) rhs) -> let { unused = XName next "nativePrimitiveArgument" }
          in (,,) (advanceIdentity next 1) ((:) ((,) unused ty) parameters)
            (XLet name rhs scoped);
        Just (Unfolding _ (Just FunctionParameter) rhs) -> let {
          unused = XName next "nativeFunctionArgument";
          fresh = Separate.freshObject (advanceIdentity next 1) rhs
        } in (,,) (fst fresh) ((:) ((,) unused ty) parameters) (XLet name (snd fresh) scoped);
        _ -> (,,) next ((:) ((,) name ty) parameters) scoped
      }
  } in case foldlStrict bind ((,,) serial [] body) rows of {
    (,,) end parameters scoped -> (,) end
      (foldlStrict (\rest ((,) name ty) -> XAbs name ty rest) scoped parameters)
  };
  -- Inspect the tail of each recursive declaration. Discovery on an open
  -- fragment and rewriting on the linked (freshened) term use the same walk.
  -- The two projections are lazy: discovery needs no rebuilt syntax, and
  -- code generation needs no list of candidate names.
  data UnfoldingKind =
    UnfoldingForward Int IntSet |
    UnfoldingSelector |
    UnfoldingDictionary |
    UnfoldingSmallPure Int |
    UnfoldingRecursiveHof Int IntSet;
  data ParameterKind = PrimitiveParameter | FunctionParameter;
  -- A checked export can support both saturated calls in a mixed program
  -- and replacement of its whole ABI parameter in a library factory.
  data Unfolding = Unfolding (Maybe UnfoldingKind) (Maybe ParameterKind) XTerm;
  hasLetRec :: IR.CoreExpr -> Bool;
  hasLetRec expr = case expr of {
    IR.CLam _ _ body -> hasLetRec body;
    IR.CApp f a -> hasLetRec f || hasLetRec a;
    IR.CLet _ _ rhs body -> hasLetRec rhs || hasLetRec body;
    IR.CLetRec _ _ -> True;
    IR.CJoin _ _ _ rhs body -> hasLetRec rhs || hasLetRec body;
    IR.CJoinRec _ defs body -> hasLetRec body || any (\((,,) _ _ rhs) -> hasLetRec rhs) defs;
    IR.CJump _ args -> any hasLetRec args;
    IR.CCase subject _ _ arms -> hasLetRec subject || any (\(IR.CoreAlt _ rhs) -> hasLetRec rhs) arms;
    _ -> False
  };
  hasRecursiveTail :: IntSet -> IR.CoreExpr -> Bool;
  hasRecursiveTail recursive expr = case expr of {
    IR.CVar n -> IS.member (X.nameId n) recursive;
    IR.CLam _ _ body -> hasRecursiveTail recursive body;
    IR.CLet _ _ rhs body -> hasRecursiveTail recursive rhs || hasRecursiveTail recursive body;
    IR.CLetRec defs body -> let {
      inside = foldlStrict (\seen ((,,) n _ _) -> IS.insert (X.nameId n) seen) recursive defs
    } in hasRecursiveTail inside body || any (\((,,) _ _ rhs) -> hasRecursiveTail inside rhs) defs;
    IR.CJoin _ _ _ rhs body -> hasRecursiveTail recursive rhs || hasRecursiveTail recursive body;
    IR.CJoinRec _ defs body ->
      hasRecursiveTail recursive body || any (\((,,) _ _ rhs) -> hasRecursiveTail recursive rhs) defs;
    IR.CJump _ args -> any (hasRecursiveTail recursive) args;
    IR.CCase _ _ _ arms -> any (\(IR.CoreAlt _ rhs) -> hasRecursiveTail recursive rhs) arms;
    IR.CApp _ _ -> case X.applications expr of {
      (,) (IR.CPrim PIfThenElse) [_,yes,no] ->
        hasRecursiveTail recursive yes || hasRecursiveTail recursive no;
      (,) (IR.CPrim PSeq) [_,rhs] -> hasRecursiveTail recursive rhs;
      (,) (IR.CVar n) args -> IS.member (X.nameId n) recursive || any (hasRecursiveTail recursive) args;
      (,) fn args -> hasRecursiveTail recursive fn || any (hasRecursiveTail recursive) args
    };
    _ -> False
  };
  firstArgHead :: [] IR.CoreExpr -> Maybe XName;
  firstArgHead args = case args of {
    (:) first _ -> case X.applications first of {
      (,) (IR.CVar n) [] -> Just n;
      _ -> Nothing
    };
    [] -> Nothing
  };
  tailSites :: IntMap ((,) XName UnfoldingKind) -> IntSet -> XTerm -> (,) XTerm ([] XName);
  tailSites aliases recursive term = let {
    walk = tailSites aliases recursive;
    plain = (,) term [];
    mapBody build body = let { part = walk body } in (,) (build (fst part)) (snd part);
    walkCall expr = case expr of {
      XApp f a -> let { left = walkCall f; right = walk a }
        in (,) (XApp (fst left) (fst right)) (append (snd left) (snd right));
      XTypeApp f p -> let { left = walkCall f } in (,) (XTypeApp (fst left) p) (snd left);
      XTypeAbs tv bound f -> let { left = walkCall f } in (,) (XTypeAbs tv bound (fst left)) (snd left);
      XWithData ds f -> let { left = walkCall f } in (,) (XWithData ds (fst left)) (snd left);
      XInstantiationSpine h rows -> let {
        parts = map (\((,,) c r arg) -> let { part = walk arg } in (,) ((,,) c r (fst part)) (snd part)) rows
      } in (,) (XInstantiationSpine h (map fst parts)) (concatMap snd parts);
      _ -> walk expr
    };
    call = if IS.null recursive then plain else let {
      descended = walkCall term;
      rebuilt = fst descended;
      innerNames = snd descended
    } in case X.applications (X.erase rebuilt) of {
      (,) (IR.CVar name) args ->
        if not (any (hasRecursiveTail recursive) args) then (,) rebuilt innerNames
        else if IM.null aliases then let {
          requested = case firstArgHead args of {
            Just dictName -> (:) name ((:) dictName innerNames);
            Nothing -> (:) name innerNames
          }
        } in (,) rebuilt requested
        else case IM.lookup (X.nameId name) aliases of {
          Just ((,) alias (UnfoldingForward arity forwarded)) ->
            if length args >= arity &&
              any (\row -> IS.member (fst row) forwarded && hasRecursiveTail recursive (snd row)) (indexed args)
            then (,) (replaceCallHead alias rebuilt) ((:) alias innerNames)
            else (,) rebuilt innerNames;
          Just ((,) alias UnfoldingSelector) -> case args of {
            (:) _ restArgs@((:) _ _) ->
              if any (hasRecursiveTail recursive) restArgs
              then (,) (replaceCallHead alias rebuilt) ((:) alias innerNames)
              else (,) rebuilt innerNames;
            _ -> (,) rebuilt innerNames
          };
          _ -> (,) rebuilt innerNames
        };
      _ -> (,) rebuilt innerNames
    }
  } in case term of {
    XTypeAbs n ty body -> mapBody (XTypeAbs n ty) body;
    XTypeApp body proof -> mapBody (\rhs -> XTypeApp rhs proof) body;
    XAbs n ty body -> mapBody (XAbs n ty) body;
    XWithData ds body -> mapBody (XWithData ds) body;
    XLet n rhs body -> let {
      value = walk rhs;
      inner = if IS.null recursive || not (hasRecursiveTail recursive (X.erase rhs))
        then recursive
        else IS.insert (X.nameId n) recursive;
      rest = tailSites aliases inner body
    } in (,) (XLet n (fst value) (fst rest)) (append (snd value) (snd rest));
    XLetRec defs body -> let {
      group = foldlStrict (\known ((,,) n _ _) -> IS.insert (X.nameId n) known) recursive defs;
      visit ((,,) n ty rhs) = let { part = tailSites aliases group rhs }
        in (,) ((,,) n ty (fst part)) (snd part);
      values = map visit defs; rest = walk body
    } in (,) (XLetRec (map fst values) (fst rest)) (append (concatMap snd values) (snd rest));
    XCase subject ty arms -> let {
      visit (XAlternative pat rhs) = let { part = walk rhs }
        in (,) (XAlternative pat (fst part)) (snd part);
      parts = map visit arms
    } in (,) (XCase subject ty (map fst parts)) (concatMap snd parts);
    XApp (XApp (XApp op condition) yes) no -> case X.erase op of {
      IR.CPrim PIfThenElse -> let { a = walk yes; b = walk no }
        in (,) (XApp (XApp (XApp op condition) (fst a)) (fst b)) (append (snd a) (snd b));
      _ -> call
    };
    XApp (XApp op first) body -> case X.erase op of {
      IR.CPrim PSeq -> mapBody (XApp (XApp op first)) body;
      _ -> call
    };
    XApp _ _ -> call;
    XInstantiationSpine _ _ -> call;
    _ -> plain
  };
  indexed xs = mapIndexed (\i x -> (,) i x) xs;
  replaceCallHead alias term = case term of {
    XVarTerm _ -> XVarTerm alias;
    XTypeApp f p -> XTypeApp (replaceCallHead alias f) p;
    XTypeAbs tv bound f -> XTypeAbs tv bound (replaceCallHead alias f);
    XWithData ds f -> XWithData ds (replaceCallHead alias f);
    XApp f a -> XApp (replaceCallHead alias f) a;
    XInstantiationSpine _ rows -> XInstantiationSpine alias rows;
    _ -> term
  };
  rewriteAppliedSites :: IntMap ((,) XName UnfoldingKind) -> IntSet -> XTerm -> (,) XTerm ([] XName);
  rewriteAppliedSites aliases protected term = if IM.null aliases then (,) term [] else let {
    dropId n table = IM.delete (X.nameId n) table;
    dropIds ns table = foldlStrict (\acc n -> dropId n acc) table ns;
    walkCall table expr = case expr of {
      XApp f a -> let { left = walkCall table f; right = walk table a }
        in (,) (XApp (fst left) (fst right)) (append (snd left) (snd right));
      XTypeApp f p -> let { left = walkCall table f } in (,) (XTypeApp (fst left) p) (snd left);
      XTypeAbs tv bound f -> let { left = walkCall table f } in (,) (XTypeAbs tv bound (fst left)) (snd left);
      XWithData ds f -> let { left = walkCall table f } in (,) (XWithData ds (fst left)) (snd left);
      XInstantiationSpine h rows -> let {
        parts = map (\((,,) c r arg) -> let { part = walk table arg } in (,) ((,,) c r (fst part)) (snd part)) rows
      } in (,) (XInstantiationSpine h (map fst parts)) (concatMap snd parts);
      _ -> walk table expr
    };
    call table expr = let {
      descended = walkCall table expr;
      rebuilt = fst descended;
      innerNames = snd descended
    } in case X.applications (X.erase rebuilt) of {
      (,) (IR.CVar name) args -> case IM.lookup (X.nameId name) table of {
        Just ((,) alias UnfoldingSelector) -> case args of {
          (:) _ _ -> (,) (replaceCallHead alias rebuilt) ((:) alias innerNames);
          [] -> (,) rebuilt innerNames
        };
        Just ((,) alias (UnfoldingSmallPure arity)) ->
          if length args >= arity
          then (,) (replaceCallHead alias rebuilt) ((:) alias innerNames)
          else (,) rebuilt innerNames;
        _ -> (,) rebuilt innerNames
      };
      _ -> (,) rebuilt innerNames
    };
    walk table expr = case expr of {
      XAbs n ty body -> let { part = walk (dropId n table) body } in (,) (XAbs n ty (fst part)) (snd part);
      XApp _ _ -> call table expr;
      XTypeAbs tv bound body -> let { part = walk table body } in (,) (XTypeAbs tv bound (fst part)) (snd part);
      XTypeApp body proof -> let { part = walk table body } in (,) (XTypeApp (fst part) proof) (snd part);
      XInstantiationSpine _ _ -> call table expr;
      XLet n rhs body -> let {
        l = walk table rhs;
        nextTable = if IS.member (X.nameId n) protected then table else dropId n table;
        r = walk nextTable body
      } in (,) (XLet n (fst l) (fst r)) (append (snd l) (snd r));
      XLetRec defs body -> let {
        inner = dropIds (map (\((,,) n _ _) -> n) defs) table;
        parts = map (\((,,) n ty rhs) -> let { part = walk inner rhs } in (,) ((,,) n ty (fst part)) (snd part)) defs;
        rest = walk inner body
      } in (,) (XLetRec (map fst parts) (fst rest)) (append (concatMap snd parts) (snd rest));
      XCase subject ty arms -> let {
        s = walk table subject;
        parts = map (\(XAlternative pat rhs) -> let { part = walk (dropIds (X.patternNames pat) table) rhs }
          in (,) (XAlternative pat (fst part)) (snd part)) arms
      } in (,) (XCase (fst s) ty (map fst parts)) (append (snd s) (concatMap snd parts));
      XWithData ds body -> let { part = walk table body } in (,) (XWithData ds (fst part)) (snd part);
      _ -> (,) expr []
    }
  } in walk aliases term;
  replaceDictionaries :: IntMap XName -> IntSet -> XTerm -> (,) XTerm ([] XName);
  replaceDictionaries dicts protected term = if IM.null dicts then (,) term [] else let {
    dropId n table = IM.delete (X.nameId n) table;
    dropIds ns table = foldlStrict (\acc n -> dropId n acc) table ns;
    walk table expr = case expr of {
      XVarTerm n -> case IM.lookup (X.nameId n) table of {
        Just alias -> (,) (XVarTerm alias) [alias];
        Nothing -> (,) expr []
      };
      XAbs n ty body -> let { part = walk (dropId n table) body } in (,) (XAbs n ty (fst part)) (snd part);
      XApp f a -> let { l = walk table f; r = walk table a } in (,) (XApp (fst l) (fst r)) (append (snd l) (snd r));
      XTypeAbs tv bound body -> let { part = walk table body } in (,) (XTypeAbs tv bound (fst part)) (snd part);
      XTypeApp body proof -> let { part = walk table body } in (,) (XTypeApp (fst part) proof) (snd part);
      XInstantiationSpine h rows -> let {
        headPart = case IM.lookup (X.nameId h) table of {
          Just alias -> (,) alias [alias];
          Nothing -> (,) h []
        };
        rowParts = map (\((,,) c r arg) -> let { part = walk table arg } in (,) ((,,) c r (fst part)) (snd part)) rows
      } in (,) (XInstantiationSpine (fst headPart) (map fst rowParts)) (append (snd headPart) (concatMap snd rowParts));
      XLet n rhs body -> let {
        l = walk table rhs;
        nextTable = if IS.member (X.nameId n) protected then table else dropId n table;
        r = walk nextTable body
      } in (,) (XLet n (fst l) (fst r)) (append (snd l) (snd r));
      XLetRec defs body -> let {
        inner = dropIds (map (\((,,) n _ _) -> n) defs) table;
        parts = map (\((,,) n ty rhs) -> let { part = walk inner rhs } in (,) ((,,) n ty (fst part)) (snd part)) defs;
        rest = walk inner body
      } in (,) (XLetRec (map fst parts) (fst rest)) (append (concatMap snd parts) (snd rest));
      XCase subject ty arms -> let {
        s = walk table subject;
        parts = map (\(XAlternative pat rhs) -> let { part = walk (dropIds (X.patternNames pat) table) rhs }
          in (,) (XAlternative pat (fst part)) (snd part)) arms
      } in (,) (XCase (fst s) ty (map fst parts)) (append (snd s) (concatMap snd parts));
      XWithData ds body -> let { part = walk table body } in (,) (XWithData ds (fst part)) (snd part);
      _ -> (,) expr []
    }
  } in walk dicts term;
  data BuiltinBinaryOp =
    BuiltinOr | BuiltinAnd | BuiltinAddInt | BuiltinSubInt | BuiltinMulInt |
    BuiltinQuotInt | BuiltinRemInt | BuiltinEqInt | BuiltinNeInt |
    BuiltinLtInt | BuiltinGtInt | BuiltinLeInt | BuiltinGeInt |
    BuiltinConcatString;
  data BuiltinUnaryOp = BuiltinNegateInt;
  boolType :: XType;
  boolType = XCon "Bool" [];
  intType :: XType;
  intType = XCon "Int" [];
  stringType :: XType;
  stringType = XCon "String" [];
  boolBinaryType :: XType;
  boolBinaryType = XArrow boolType (XArrow boolType boolType);
  intBinaryType :: XType;
  intBinaryType = XArrow intType (XArrow intType intType);
  intCompareType :: XType;
  intCompareType = XArrow intType (XArrow intType boolType);
  stringBinaryType :: XType;
  stringBinaryType = XArrow stringType (XArrow stringType stringType);
  intUnaryType :: XType;
  intUnaryType = XArrow intType intType;
  builtinPrimitiveKey :: String -> String;
  builtinPrimitiveKey spelling = A.definitionName A.builtinCrateIdentity (Modules.Entity "MLF.Primitive" spelling Modules.Value);
  builtinOrKey :: String;
  builtinOrKey = builtinPrimitiveKey "||";
  builtinAndKey :: String;
  builtinAndKey = builtinPrimitiveKey "&&";
  builtinBinaryTable :: Map String ((,) XType BuiltinBinaryOp);
  builtinBinaryTable = M.fromList compareString [
    (,) builtinOrKey ((,) boolBinaryType BuiltinOr),
    (,) builtinAndKey ((,) boolBinaryType BuiltinAnd),
    (,) (builtinPrimitiveKey "+") ((,) intBinaryType BuiltinAddInt),
    (,) (builtinPrimitiveKey "-") ((,) intBinaryType BuiltinSubInt),
    (,) (builtinPrimitiveKey "*") ((,) intBinaryType BuiltinMulInt),
    (,) (builtinPrimitiveKey "/") ((,) intBinaryType BuiltinQuotInt),
    (,) (builtinPrimitiveKey "%") ((,) intBinaryType BuiltinRemInt),
    (,) (builtinPrimitiveKey "==") ((,) intCompareType BuiltinEqInt),
    (,) (builtinPrimitiveKey "/=") ((,) intCompareType BuiltinNeInt),
    (,) (builtinPrimitiveKey "<") ((,) intCompareType BuiltinLtInt),
    (,) (builtinPrimitiveKey ">") ((,) intCompareType BuiltinGtInt),
    (,) (builtinPrimitiveKey "<=") ((,) intCompareType BuiltinLeInt),
    (,) (builtinPrimitiveKey ">=") ((,) intCompareType BuiltinGeInt),
    (,) (builtinPrimitiveKey "++") ((,) stringBinaryType BuiltinConcatString)];
  builtinNegateKey :: String;
  builtinNegateKey = builtinPrimitiveKey "negate";
  isLoweredBuiltinKey :: String -> Bool;
  isLoweredBuiltinKey key = M.member compareString key builtinBinaryTable || eqString key builtinNegateKey;
  data BuiltinOps = BuiltinOps (IntMap BuiltinBinaryOp) (IntMap BuiltinUnaryOp);
  builtinOpsFromParams :: Bool -> [] ((,) XName XType) -> BuiltinOps;
  builtinOpsFromParams enabled params =
    if not enabled then BuiltinOps IM.empty IM.empty
    else foldlStrict (\((BuiltinOps bins uns)) ((,) name ty) -> let { key = X.nameHint name } in
      case M.lookup compareString key builtinBinaryTable of {
        Just ((,) expected op) -> if T.alphaEq ty expected
          then BuiltinOps (IM.insert (X.nameId name) op bins) uns
          else BuiltinOps bins uns;
        Nothing -> if eqString key builtinNegateKey && T.alphaEq ty intUnaryType
          then BuiltinOps bins (IM.insert (X.nameId name) BuiltinNegateInt uns)
          else BuiltinOps bins uns
      }) (BuiltinOps IM.empty IM.empty) params;
  builtinOps :: Map String A.CrateInterface -> [] ((,) String ((,) XName XType)) -> BuiltinOps;
  builtinOps byName imports =
    builtinOpsFromParams (M.member compareString A.builtinCrateIdentity byName) (map snd imports);
  plainBuiltinVar :: XTerm -> Maybe XName;
  plainBuiltinVar term = case term of {
    XVarTerm n -> Just n;
    XTypeApp inner XRefl -> plainBuiltinVar inner;
    _ -> Nothing
  };
  applyBuiltinBinary :: BuiltinBinaryOp -> XTerm -> XTerm -> XTerm;
  applyBuiltinBinary op a b = case op of {
    BuiltinOr -> XApp (XApp (XApp (XPrimitive PIfThenElse [boolType]) a) (XBoolTerm True)) b;
    BuiltinAnd -> XApp (XApp (XApp (XPrimitive PIfThenElse [boolType]) a) b) (XBoolTerm False);
    BuiltinAddInt -> XApp (XApp (XPrimitive PAddInt []) a) b;
    BuiltinSubInt -> XApp (XApp (XPrimitive PSubInt []) a) b;
    BuiltinMulInt -> XApp (XApp (XPrimitive PMulInt []) a) b;
    BuiltinQuotInt -> XApp (XApp (XPrimitive PQuotInt []) a) b;
    BuiltinRemInt -> XApp (XApp (XPrimitive PRemInt []) a) b;
    BuiltinEqInt -> XApp (XApp (XPrimitive PEqInt []) a) b;
    BuiltinNeInt -> XApp (XApp (XApp (XPrimitive PIfThenElse [boolType])
      (XApp (XApp (XPrimitive PEqInt []) a) b)) (XBoolTerm False)) (XBoolTerm True);
    BuiltinLtInt -> XApp (XApp (XPrimitive PLtInt []) a) b;
    BuiltinGtInt -> XApp (XApp (XPrimitive PLtInt []) b) a;
    BuiltinLeInt -> XApp (XApp (XApp (XPrimitive PIfThenElse [boolType])
      (XApp (XApp (XPrimitive PLtInt []) b) a)) (XBoolTerm False)) (XBoolTerm True);
    BuiltinGeInt -> XApp (XApp (XApp (XPrimitive PIfThenElse [boolType])
      (XApp (XApp (XPrimitive PLtInt []) a) b)) (XBoolTerm False)) (XBoolTerm True);
    BuiltinConcatString -> XApp (XApp (XPrimitive PConcatString []) a) b
  };
  applyBuiltinUnary :: BuiltinUnaryOp -> XTerm -> XTerm;
  applyBuiltinUnary op a = case op of {
    BuiltinNegateInt -> XApp (XApp (XPrimitive PSubInt []) (XIntTerm 0)) a
  };
  lowerBuiltinPrimitives :: BuiltinOps -> IntSet -> XTerm -> XTerm;
  lowerBuiltinPrimitives (BuiltinOps binaries unaries) protected term =
    if IM.null binaries && IM.null unaries then term else let {
    dropId n bins uns = (,) (IM.delete (X.nameId n) bins) (IM.delete (X.nameId n) uns);
    dropIds ns bins uns = foldlStrict (\((,) bs us) n -> dropId n bs us) ((,) bins uns) ns;
    walk bins uns expr = case expr of {
      XApp (XApp fn first) second -> case plainBuiltinVar fn of {
        Just n -> case IM.lookup (X.nameId n) bins of {
          Just op -> applyBuiltinBinary op (walk bins uns first) (walk bins uns second);
          Nothing -> XApp (walk bins uns (XApp fn first)) (walk bins uns second)
        };
        Nothing -> XApp (walk bins uns (XApp fn first)) (walk bins uns second)
      };
      XApp fn arg -> case plainBuiltinVar fn of {
        Just n -> case IM.lookup (X.nameId n) uns of {
          Just op -> applyBuiltinUnary op (walk bins uns arg);
          Nothing -> XApp (walk bins uns fn) (walk bins uns arg)
        };
        Nothing -> XApp (walk bins uns fn) (walk bins uns arg)
      };
      XAbs n ty body -> case dropId n bins uns of { (,) bs us -> XAbs n ty (walk bs us body) };
      XTypeAbs tv bound body -> XTypeAbs tv bound (walk bins uns body);
      XTypeApp body proof -> XTypeApp (walk bins uns body) proof;
      XInstantiationSpine head rows -> XInstantiationSpine head
        (map (\((,,) c r arg) -> (,,) c r (walk bins uns arg)) rows);
      XLet n rhs body -> if IS.member (X.nameId n) protected
        then XLet n (walk bins uns rhs) (walk bins uns body)
        else case dropId n bins uns of {
          (,) bs us -> XLet n (walk bins uns rhs) (walk bs us body)
        };
      XLetRec defs body -> case dropIds (map (\((,,) n _ _) -> n) defs) bins uns of {
        (,) bs us -> XLetRec (map (\((,,) n ty rhs) -> (,,) n ty (walk bs us rhs)) defs) (walk bs us body)
      };
      XCase subject ty arms -> XCase (walk bins uns subject) ty
        (map (\(XAlternative pat rhs) -> case dropIds (X.patternNames pat) bins uns of {
          (,) bs us -> XAlternative pat (walk bs us rhs)
        }) arms);
      XWithData ds body -> XWithData ds (walk bins uns body);
      _ -> expr
    }
  } in walk binaries unaries term;
  unfoldingRequests :: A.CrateObject -> Set String;
  unfoldingRequests object = case object of {
    A.OpenCrateObject _ package -> S.fromList compareString (filter (compose not isLoweredBuiltinKey) (concatMap
      (\row -> let { fragment = snd row;
                     imports = IM.fromList (map (\p -> (,) (X.nameId (fst p)) (X.nameHint (fst p))) (Open.parameters fragment))
                   } in mapMaybe (\n -> IM.lookup (X.nameId n) imports) (Traversal.freeNames (Open.body fragment)))
      (Open.packageFragments package)));
    _ -> S.empty
  };
  tailUnfoldingRequests :: A.CrateObject -> Set String;
  tailUnfoldingRequests object = case object of {
    A.OpenCrateObject _ package -> S.fromList compareString (filter (compose not isLoweredBuiltinKey) (concatMap
      (\row -> let { fragment = snd row;
                     imports = IM.fromList (map (\p -> (,) (X.nameId (fst p)) (X.nameHint (fst p))) (Open.parameters fragment));
                     requested = mapMaybe (\n -> IM.lookup (X.nameId n) imports) (snd (tailSites IM.empty IS.empty (Open.body fragment)));
                     needsDicts = any (\k -> A.startsWith "select_" k || A.startsWith "super_" k) requested;
                     dicts = if not needsDicts then [] else
                       filter (A.startsWith "instance_") (mapMaybe (\n -> IM.lookup (X.nameId n) imports)
                         (Traversal.freeNames (Open.body fragment)))
                   } in append requested dicts)
      (Open.packageFragments package)));
    _ -> S.empty
  };
  -- A small closed function may forward or tail-call different arguments
  -- through a case. Keep the original checked syntax; substituting its real
  -- definition retains strictness, type applications and sharing of arguments.
  stripCoercion :: IR.CoreExpr -> IR.CoreExpr;
  stripCoercion expr = case expr of {
    IR.CApp (IR.CLam c _ (IR.CVar c')) inner ->
      if X.equalName c c' then stripCoercion inner else expr;
    _ -> expr
  };
  forwardedArguments :: [] ((,) Int XName) -> IR.CoreExpr -> IntSet;
  forwardedArguments args body = let {
    argIndex n = case find (\row -> X.equalName n (snd row)) args of {
      Just row -> Just (fst row);
      Nothing -> Nothing
    };
    visit expr rest = case stripCoercion expr of {
      IR.CVar n -> case argIndex n of {
        Just i -> (:) i rest;
        Nothing -> rest
      };
      IR.CLam _ _ inner -> visit inner rest;
      IR.CLet _ _ _ inner -> visit inner rest;
      IR.CCase _ _ _ arms -> foldr (\(IR.CoreAlt _ rhs) more -> visit rhs more) rest arms;
      IR.CApp _ _ -> case X.applications (stripCoercion expr) of {
        (,) (IR.CPrim PIfThenElse) [_,yes,no] -> visit yes (visit no rest);
        (,) (IR.CPrim PSeq) [_,rhs] -> visit rhs rest;
        (,) (IR.CVar n) callArgs -> case argIndex n of {
          Just i -> (:) i rest;
          Nothing -> foldr visit rest callArgs
        };
        (,) (IR.CCon _) callArgs -> foldr visit rest callArgs;
        _ -> rest
      };
      _ -> rest
    }
  } in IS.fromList (visit body []);
  isDictionarySelector :: IR.CoreExpr -> Bool;
  isDictionarySelector expr = case stripCoercion expr of {
    IR.CLam param _ body -> let {
      matchesCase target arms = case arms of {
        [IR.CoreAlt (XConstructorPattern _ fields) (IR.CVar result)] ->
          any (\f -> case f of { Just n -> X.equalName n result; Nothing -> False }) fields;
        _ -> False
      };
      check inner = case stripCoercion inner of {
        IR.CLet alias _ rhs rest -> case stripCoercion rhs of {
          IR.CVar v -> if X.equalName v param then case stripCoercion rest of {
            IR.CCase (IR.CVar subject) _ _ arms -> X.equalName alias subject && matchesCase subject arms;
            _ -> False
          } else False;
          _ -> False
        };
        IR.CCase (IR.CVar subject) _ _ arms -> X.equalName param subject && matchesCase subject arms;
        _ -> False
      }
    } in check body;
    _ -> False
  };
  -- Only pure functions/scalar literals (no heap constructor allocation, no
  -- recursive thunk rings) and pure compiler-generated class dictionaries
  -- (`instance_*` built with `Make_*` whose fields are pure functions/dicts)
  -- may enter the cross-crate unfolding pool. Non-value CAFs and user data
  -- constructors/rings must never be duplicated into a consumer crate.
  isClassSelectorKey :: String -> Bool;
  isClassSelectorKey key = A.startsWith "select_" key || A.startsWith "super_" key;
  peelPureBeta :: (XName -> Bool) -> (XName -> Bool) -> IR.CoreExpr -> [] IR.CoreExpr -> Bool;
  peelPureBeta isDictVar isClassSelector fn args = case args of {
    [] -> isPureFunction isDictVar isClassSelector fn;
    (:) arg rest -> case stripCoercion fn of {
      IR.CLam _ _ body ->
        isPureFunction isDictVar isClassSelector arg &&
        peelPureBeta isDictVar isClassSelector body rest;
      _ -> False
    }
  };
  isPureScalarPrim :: Primitive -> Bool;
  isPureScalarPrim p = case p of {
    PAddInt -> True;
    PSubInt -> True;
    PMulInt -> True;
    PAndInt -> True;
    _ -> False
  };
  isPureScalarConst :: IR.CoreExpr -> Bool;
  isPureScalarConst expr = case stripCoercion expr of {
    IR.CInt _ -> True;
    IR.CApp _ _ -> case X.applications (stripCoercion expr) of {
      (,) (IR.CPrim p) [a,b] -> isPureScalarPrim p && isPureScalarConst a && isPureScalarConst b;
      _ -> False
    };
    _ -> False
  };
  isPureFunction :: (XName -> Bool) -> (XName -> Bool) -> IR.CoreExpr -> Bool;
  isPureFunction isDictVar isClassSelector expr = case stripCoercion expr of {
    IR.CLam _ _ _ -> True;
    IR.CInt _ -> True;
    IR.CDouble _ -> True;
    IR.CBool _ -> True;
    IR.CString _ -> True;
    IR.CPrim _ -> True;
    IR.CCon _ -> True;
    IR.CVar _ -> True;
    IR.CLet _ _ rhs body ->
      isPureFunction isDictVar isClassSelector rhs &&
      isPureFunction isDictVar isClassSelector body;
    IR.CApp _ _ -> case X.applications (stripCoercion expr) of {
      (,) (IR.CVar sel) [arg] -> case stripCoercion arg of {
        IR.CVar d -> isClassSelector sel && isDictVar d;
        _ -> False
      };
      (,) (IR.CPrim p) [a,b] -> isPureScalarPrim p && isPureScalarConst a && isPureScalarConst b;
      (,) fn@(IR.CLam _ _ _) args -> peelPureBeta isDictVar isClassSelector fn args;
      _ -> False
    };
    _ -> False
  };
  isPureDictionary :: (XName -> Bool) -> (XName -> Bool) -> String -> IR.CoreExpr -> Bool;
  isPureDictionary isDictVar isClassSelector key expr =
    A.startsWith "instance_" key && case X.lambdas (stripCoercion expr) of {
      (,) [] body -> case X.applications (stripCoercion body) of {
        (,) (IR.CCon ctor) args@((:) _ _) ->
          A.startsWith "Make_" ctor &&
          all (isPureFunction isDictVar isClassSelector) args;
        _ -> False
      };
      _ -> False
    };
  closeWithPool :: IntMap XName -> Map String XTerm -> Set XName -> XTerm -> Int -> Maybe XTerm;
  closeWithPool params pool freeVars core budget = let {
    lookupDep fv = case IM.lookup (X.nameId fv) params of {
      Just pName -> case M.lookup compareString (X.nameHint pName) pool of {
        Just depTerm -> Just ((,) pName depTerm);
        Nothing -> Nothing
      };
      Nothing -> Nothing
    };
    resolve deps = case deps of {
      [] -> Just [];
      (:) fv rest -> case lookupDep fv of {
        Nothing -> Nothing;
        Just pair -> case resolve rest of {
          Nothing -> Nothing;
          Just more -> Just ((:) pair more)
        }
      }
    }
  } in case resolve (S.toList freeVars) of {
    Nothing -> Nothing;
    Just pairs -> let {
      base = foldlStrict (\m ((,) p _) -> max m (X.nameId p)) (Separate.maximumTermIdentity 0 core) pairs;
      freshen ((,) serial acc) ((,) pName depTerm) = let {
        fresh = Separate.freshObject serial depTerm
      } in (,) (fst fresh) ((:) ((,) pName (snd fresh)) acc);
      freshened = snd (foldlStrict freshen ((,) (advanceIdentity base 1) []) pairs);
      closed = foldr (\((,) pName freshDep) inner -> XLet pName freshDep inner) core freshened
    } in if UT.rawTermRemainingSize budget closed >= 0 then Just closed else Nothing
  };
  -- Move outer closeWithPool XLet bindings inside outer XTypeAbs/XAbs so
  -- imported HOF templates always expose outer CLam 0..arity-1 at the root
  -- while remaining alpha-equivalent and xMLF-checkable.
  sinkCloseLets :: XTerm -> XTerm;
  sinkCloseLets root = let {
    peelLets acc term = case term of {
      XLet n rhs body -> peelLets ((:) ((,) n rhs) acc) body;
      _ -> (,) (reverse acc) term
    };
    collectOuterParamIds term = case term of {
      XTypeAbs _ _ inner -> collectOuterParamIds inner;
      XAbs p _ inner -> IS.insert (X.nameId p) (collectOuterParamIds inner);
      _ -> IS.empty
    };
    sink lets term = case term of {
      XTypeAbs tv bnd inner -> XTypeAbs tv bnd (sink lets inner);
      XAbs p ty inner -> XAbs p ty (sink lets inner);
      _ -> foldr (\((,) n rhs) rest -> XLet n rhs rest) term lets
    }
  } in case peelLets [] root of {
    (,) [] _ -> root;
    (,) lets inner -> let {
      paramIds = collectOuterParamIds inner;
      collides = any (\((,) n _) -> IS.member (X.nameId n) paramIds) lets
    } in if collides then root else sink lets inner
  };
  -- Controlled cross-crate specialization of single-binding self-recursive
  -- higher-order functions (1-pos & 2-pos static parameters) via type-preserving
  -- static-argument transformation (Pillar 3 M3 Phase 3B).
  isHigherOrderType :: XType -> Bool;
  isHigherOrderType ty = case ty of {
    XArrow _ _ -> True;
    XForall _ _ inner -> isHigherOrderType inner;
    _ -> False
  };
  isStaticHofParamType :: XType -> Bool;
  isStaticHofParamType ty = isHigherOrderType ty || isDictionaryType ty;
  countArrows :: XType -> Int;
  countArrows ty = case ty of {
    XArrow _ rest -> 1 + countArrows rest;
    XForall _ _ inner -> countArrows inner;
    _ -> 0
  };
  peelOuterTermParams :: XTerm -> (,) ([] ((,,) Int XName XType)) XTerm;
  peelOuterTermParams root = let {
    go idx acc term = case term of {
      XTypeAbs _ _ inner -> go idx acc inner;
      XWithData _ inner -> go idx acc inner;
      XAbs p ty inner -> go (idx + 1) ((:) ((,,) idx p ty) acc) inner;
      _ -> (,) (reverse acc) term
    }
  } in go 0 [] root;
  detectWrapperStaticMask :: XTerm -> IR.CoreExpr -> IntSet;
  detectWrapperStaticMask rhs erased = let {
    xParams = fst (peelOuterTermParams rhs);
    parts = X.lambdas (stripCoercion erased);
    cParams = fst parts;
    cBody = snd parts;
    bodyFree = IR.free cBody;
    arity = length xParams;
    candidates = if arity < 2 || arity /= length cParams then [] else
      mapMaybe (\((,,) idx p ty) ->
        if isStaticHofParamType ty && S.member X.compareName p bodyFree
        then Just idx
        else Nothing) xParams;
    chosen = take UT.maxStaticSatParams candidates
  } in if length chosen >= arity then IS.empty else IS.fromList chosen;
  flattenComp :: XComputation -> [] XComputation -> [] XComputation;
  flattenComp comp acc = case comp of {
    XRefl -> acc;
    XThen a b -> flattenComp a (flattenComp b acc);
    _ -> (:) comp acc
  };
  parseTypeArgs :: [] XComputation -> Maybe ([] XType);
  parseTypeArgs steps = case steps of {
    [] -> Just [];
    (:) (XInner (XBottom ty)) ((:) XElim rest) -> case parseTypeArgs rest of {
      Nothing -> Nothing;
      Just more -> Just ((:) ty more)
    };
    _ -> Nothing
  };
  extractSelfTypeApp :: XName -> XTerm -> Maybe ([] XType);
  extractSelfTypeApp target term = let {
    peel expr comps = case expr of {
      XTypeApp inner comp -> peel inner (flattenComp comp comps);
      XVarTerm v -> if X.equalName v target then parseTypeArgs comps else Nothing;
      _ -> Nothing
    }
  } in peel term [];
  peelSelfCall :: XName -> XTerm -> Maybe ((,) ([] XType) ([] XTerm));
  peelSelfCall target expr = let {
    go args term = case term of {
      XApp fn arg -> go ((:) arg args) fn;
      _ -> case extractSelfTypeApp target term of {
        Nothing -> Nothing;
        Just appliedTys -> Just ((,) appliedTys args)
      }
    }
  } in go [] expr;
  satTransformRecursiveHof :: XName -> XType -> XTerm -> Maybe ((,,) XTerm Int IntSet);
  satTransformRecursiveHof selfName selfTy rhs = let {
    peelTypes ty term acc = case (,) ty term of {
      (,) (XForall tyTv tyBound innerTy) (XTypeAbs tv bound innerTerm) ->
        if T.alphaEq tyBound bound then let {
          nextTy = if T.equalTyVar tyTv tv then innerTy else T.substitute tyTv (XVar tv) innerTy
        } in peelTypes nextTy innerTerm ((:) ((,) tv bound) acc)
        else Nothing;
      _ -> Just ((,,) (reverse acc) ty term)
    };
    peelParams idx acc ty term = case (,) ty term of {
      (,) (XArrow domainTy restTy) (XAbs p paramTy inner) ->
        if T.alphaEq domainTy paramTy && not (X.equalName p selfName)
        then peelParams (idx + 1) ((:) ((,,) idx p paramTy) acc) restTy inner
        else (,,) (reverse acc) ty term;
      _ -> (,,) (reverse acc) ty term
    };
    tyVarNum (XTyVar i) = i;
    sameTypeVars expected actual = case (,) expected actual of {
      (,) [] [] -> True;
      (,) ((:) tv restTv) ((:) (XVar a) restA) -> T.equalTyVar tv a && sameTypeVars restTv restA;
      _ -> False
    };
    mapMList f xs = case xs of {
      [] -> Just [];
      (:) x rest -> case f x of {
        Nothing -> Nothing;
        Just y -> case mapMList f rest of {
          Nothing -> Nothing;
          Just ys -> Just ((:) y ys)
        }
      }
    };
    foldMList f acc xs = case xs of {
      [] -> Just acc;
      (:) x rest -> case f acc x of {
        Nothing -> Nothing;
        Just next -> foldMList f next rest
      }
    }
  } in case peelTypes selfTy rhs [] of {
    Nothing -> Nothing;
    Just ((,,) typeBinders bodyTy bodyTerm) -> case peelParams 0 [] bodyTy bodyTerm of {
      (,,) params retTy innerBody ->
        if length params < 2 then Nothing else let {
          expectedTvs = map fst typeBinders;
          arity = length params;
          collectCalls shTerms shTvs acc expr = case expr of {
            XVarTerm v ->
              if X.equalName v selfName && not (IS.member (X.nameId selfName) shTerms)
              then Nothing
              else Just acc;
            XApp _ _ -> case peelSelfCall selfName expr of {
              Just ((,) appliedTys args) ->
                if IS.member (X.nameId selfName) shTerms
                then foldMList (collectCalls shTerms shTvs) acc args
                else if not (any (\tv -> IS.member (tyVarNum tv) shTvs) expectedTvs) &&
                        sameTypeVars expectedTvs appliedTys
                     then foldMList (collectCalls shTerms shTvs) ((:) ((,) args shTerms) acc) args
                     else Nothing;
              Nothing -> case expr of {
                XApp fn arg -> case collectCalls shTerms shTvs acc fn of {
                  Nothing -> Nothing;
                  Just acc1 -> collectCalls shTerms shTvs acc1 arg
                };
                _ -> Just acc
              }
            };
            XTypeApp inner _ -> case extractSelfTypeApp selfName expr of {
              Just _ -> if IS.member (X.nameId selfName) shTerms then Just acc else Nothing;
              Nothing -> collectCalls shTerms shTvs acc inner
            };
            XInstantiationSpine head rows ->
              if X.equalName head selfName && not (IS.member (X.nameId selfName) shTerms)
              then Nothing
              else foldMList (\a ((,,) _ _ op) -> collectCalls shTerms shTvs a op) acc rows;
            XAbs p _ b -> collectCalls (IS.insert (X.nameId p) shTerms) shTvs acc b;
            XTypeAbs tv _ b -> collectCalls shTerms (IS.insert (tyVarNum tv) shTvs) acc b;
            XLet p r b -> case collectCalls shTerms shTvs acc r of {
              Nothing -> Nothing;
              Just acc1 -> collectCalls (IS.insert (X.nameId p) shTerms) shTvs acc1 b
            };
            XLetRec defs b -> let {
              innerTerms = foldlStrict (\s ((,,) p _ _) -> IS.insert (X.nameId p) s) shTerms defs
            } in case foldMList (\a ((,,) _ _ r) -> collectCalls innerTerms shTvs a r) acc defs of {
              Nothing -> Nothing;
              Just acc1 -> collectCalls innerTerms shTvs acc1 b
            };
            XCase scrut _ arms -> case collectCalls shTerms shTvs acc scrut of {
              Nothing -> Nothing;
              Just acc1 -> foldMList (\a (XAlternative pat armBody) -> let {
                armTerms = foldlStrict (\s p -> IS.insert (X.nameId p) s) shTerms (X.patternNames pat)
              } in collectCalls armTerms shTvs a armBody) acc1 arms
            };
            XWithData _ b -> collectCalls shTerms shTvs acc b;
            XProjection rows sel ->
              if X.equalName sel selfName && not (IS.member (X.nameId selfName) shTerms) &&
                 not (any (\((,,) p _ _) -> X.equalName p selfName) rows)
              then Nothing
              else Just acc;
            _ -> Just acc
          }
        } in case collectCalls IS.empty IS.empty [] innerBody of {
          Nothing -> Nothing;
          Just [] -> Nothing;
          Just calls -> let {
            paramStaticAt ((,,) idx p ty) =
              isStaticHofParamType ty &&
              all (\((,) args callSh) ->
                not (IS.member (X.nameId p) callSh) &&
                case at idx args of {
                  Just (XVarTerm v) -> X.equalName v p;
                  _ -> False
                }) calls;
            validIndices = map (\((,,) idx _ _) -> idx) (filter paramStaticAt params);
            chosen = take UT.maxStaticSatParams validIndices;
            staticMask = IS.fromList chosen
          } in if IS.null staticMask || arity <= IS.size staticMask then Nothing else let {
            dynParams = filter (\((,,) idx _ _) -> not (IS.member idx staticMask)) params;
            staticParams = filter (\((,,) idx _ _) -> IS.member idx staticMask) params;
            maxId = Separate.maximumTermIdentity 0 (XLetRec [(,,) selfName selfTy rhs] (XVarTerm selfName));
            goName = XName (advanceIdentity maxId 1) (X.nameHint selfName ++ "_sat");
            goTy = foldr (\((,,) _ _ ty) acc -> XArrow ty acc) retTy dynParams;
            rewrite shTerms shTvs expr = case expr of {
              XVarTerm v ->
                if X.equalName v selfName && not (IS.member (X.nameId selfName) shTerms)
                then Nothing
                else Just expr;
              XApp _ _ -> case peelSelfCall selfName expr of {
                Just ((,) appliedTys args) ->
                  if IS.member (X.nameId selfName) shTerms then
                    case expr of {
                      XApp fn arg -> case rewrite shTerms shTvs fn of {
                        Nothing -> Nothing;
                        Just fn' -> case rewrite shTerms shTvs arg of {
                          Nothing -> Nothing;
                          Just arg' -> Just (XApp fn' arg')
                        }
                      };
                      _ -> Just expr
                    }
                  else if not (any (\tv -> IS.member (tyVarNum tv) shTvs) expectedTvs) &&
                          sameTypeVars expectedTvs appliedTys
                       then case mapMList (rewrite shTerms shTvs) args of {
                         Nothing -> Nothing;
                         Just args' -> let {
                           keptArgs = map snd (filter (\((,) idx _) -> not (IS.member idx staticMask)) (indexed args'))
                         } in Just (foldlStrict XApp (XVarTerm goName) keptArgs)
                       }
                       else Nothing;
                Nothing -> case expr of {
                  XApp fn arg -> case rewrite shTerms shTvs fn of {
                    Nothing -> Nothing;
                    Just fn' -> case rewrite shTerms shTvs arg of {
                      Nothing -> Nothing;
                      Just arg' -> Just (XApp fn' arg')
                    }
                  };
                  _ -> Just expr
                }
              };
              XTypeApp inner comp -> case extractSelfTypeApp selfName expr of {
                Just _ -> if IS.member (X.nameId selfName) shTerms then Just expr else Nothing;
                Nothing -> case rewrite shTerms shTvs inner of {
                  Nothing -> Nothing;
                  Just inner' -> Just (XTypeApp inner' comp)
                }
              };
              XInstantiationSpine head rows ->
                if X.equalName head selfName && not (IS.member (X.nameId selfName) shTerms)
                then Nothing
                else case mapMList (\((,,) c r op) -> case rewrite shTerms shTvs op of {
                  Nothing -> Nothing;
                  Just op' -> Just ((,,) c r op')
                }) rows of {
                  Nothing -> Nothing;
                  Just rows' -> Just (XInstantiationSpine head rows')
                };
              XAbs p ty b -> case rewrite (IS.insert (X.nameId p) shTerms) shTvs b of {
                Nothing -> Nothing;
                Just b' -> Just (XAbs p ty b')
              };
              XTypeAbs tv bound b -> case rewrite shTerms (IS.insert (tyVarNum tv) shTvs) b of {
                Nothing -> Nothing;
                Just b' -> Just (XTypeAbs tv bound b')
              };
              XLet p r b -> case rewrite shTerms shTvs r of {
                Nothing -> Nothing;
                Just r' -> case rewrite (IS.insert (X.nameId p) shTerms) shTvs b of {
                  Nothing -> Nothing;
                  Just b' -> Just (XLet p r' b')
                }
              };
              XLetRec defs b -> let {
                innerTerms = foldlStrict (\acc ((,,) p _ _) -> IS.insert (X.nameId p) acc) shTerms defs
              } in case mapMList (\((,,) p ty r) -> case rewrite innerTerms shTvs r of {
                Nothing -> Nothing;
                Just r' -> Just ((,,) p ty r')
              }) defs of {
                Nothing -> Nothing;
                Just defs' -> case rewrite innerTerms shTvs b of {
                  Nothing -> Nothing;
                  Just b' -> Just (XLetRec defs' b')
                }
              };
              XCase scrut ty arms -> case rewrite shTerms shTvs scrut of {
                Nothing -> Nothing;
                Just scrut' -> case mapMList (\(XAlternative pat armBody) -> let {
                  armTerms = foldlStrict (\acc p -> IS.insert (X.nameId p) acc) shTerms (X.patternNames pat)
                } in case rewrite armTerms shTvs armBody of {
                  Nothing -> Nothing;
                  Just armBody' -> Just (XAlternative pat armBody')
                }) arms of {
                  Nothing -> Nothing;
                  Just arms' -> Just (XCase scrut' ty arms')
                }
              };
              XWithData ds b -> case rewrite shTerms shTvs b of {
                Nothing -> Nothing;
                Just b' -> Just (XWithData ds b')
              };
              XProjection rows sel ->
                if X.equalName sel selfName && not (IS.member (X.nameId selfName) shTerms) &&
                   not (any (\((,,) p _ _) -> X.equalName p selfName) rows)
                then Nothing
                else Just expr;
              _ -> Just expr
            };
            isPrefixMask = eqList (\a b -> a == b) chosen (range 0 (length chosen - 1))
          } in case rewrite IS.empty IS.empty innerBody of {
            Nothing -> Nothing;
            Just replaced -> let {
              goRhs = foldr (\((,,) _ p ty) acc -> XAbs p ty acc) replaced dynParams;
              satCore = if isPrefixMask then
                foldr (\((,,) _ p ty) acc -> XAbs p ty acc)
                  (XLetRec [(,,) goName goTy goRhs] (XVarTerm goName))
                  staticParams
              else let {
                outerEntries = mapIndexed (\k ((,,) idx p ty) ->
                  if IS.member idx staticMask
                  then (,,) idx p ty
                  else (,,) idx (XName (advanceIdentity maxId (2 + k)) (X.nameHint p)) ty) params;
                outerDynArgs = filter (\((,,) idx _ _) -> not (IS.member idx staticMask)) outerEntries;
                dynCall = foldlStrict (\fn ((,,) _ p _) -> XApp fn (XVarTerm p)) (XVarTerm goName) outerDynArgs
              } in foldr (\((,,) _ p ty) acc -> XAbs p ty acc)
                (XLetRec [(,,) goName goTy goRhs] dynCall)
                outerEntries;
              satTerm = foldr (\((,) tv bound) acc -> XTypeAbs tv bound acc) satCore typeBinders
            } in Just ((,,) satTerm arity staticMask)
          }
        }
    }
  };
  stripTermTypes :: XTerm -> XTerm;
  stripTermTypes term = case term of {
    XTypeApp inner _ -> stripTermTypes inner;
    XTypeAbs _ _ inner -> stripTermTypes inner;
    XWithData _ inner -> stripTermTypes inner;
    _ -> term
  };
  extractCallSite :: XTerm -> Maybe ((,) XName ([] XTerm));
  extractCallSite expr = let {
    peel term args = case term of {
      XApp fn arg -> peel fn ((:) arg args);
      XTypeApp inner _ -> peel inner args;
      XTypeAbs _ _ inner -> peel inner args;
      XWithData _ inner -> peel inner args;
      XVarTerm n -> Just ((,) n args);
      XInstantiationSpine head rows -> Just ((,) head (append (map (\((,,) _ _ op) -> op) rows) args));
      _ -> Nothing
    }
  } in peel expr [];
  staticArgKeyOf :: IntSet -> IntSet -> XName -> XTerm -> Maybe String;
  staticArgKeyOf topScope shadowed headName arg = case stripTermTypes arg of {
    XVarTerm v ->
      if IS.member (X.nameId v) topScope && not (IS.member (X.nameId v) shadowed) && not (X.equalName v headName)
      then Just ("v:" ++ showInt (X.nameId v))
      else Nothing;
    XPrimitive p _ -> Just ("p:" ++ showInt (P.primitiveCode p));
    XConstructor c _ -> Just ("c:" ++ c);
    _ -> Nothing
  };
  rewriteRecursiveHofs :: IntMap ((,,) XType XTerm Int) -> IntSet -> IntSet -> Int -> XTerm ->
    (,,) Int ([] ((,,) XName XType XTerm)) XTerm;
  rewriteRecursiveHofs hofTemplates topScope protected startSerial term =
    if IM.null hofTemplates then (,,) startSerial [] term else let {
      addShadow n sh = if IS.member (X.nameId n) protected then sh else IS.insert (X.nameId n) sh;
      addShadows ns sh = foldlStrict (\acc n -> addShadow n acc) sh ns;
      walkList sh st xs = case xs of {
        [] -> (,) st [];
        (:) x rest -> case walk sh st x of {
          (,) st1 x1 -> seq st1 (case walkList sh st1 rest of {
            (,) st2 rest1 -> (,) st2 ((:) x1 rest1)
          })
        }
      };
      walkCall sh st expr = case expr of {
        XApp f a -> case walkCall sh st f of {
          (,) st1 f1 -> seq st1 (case walk sh st1 a of {
            (,) st2 a1 -> (,) st2 (XApp f1 a1)
          })
        };
        XTypeApp f p -> case walkCall sh st f of {
          (,) st1 f1 -> (,) st1 (XTypeApp f1 p)
        };
        XTypeAbs tv bound f -> case walkCall sh st f of {
          (,) st1 f1 -> (,) st1 (XTypeAbs tv bound f1)
        };
        XWithData ds f -> case walkCall sh st f of {
          (,) st1 f1 -> (,) st1 (XWithData ds f1)
        };
        XInstantiationSpine h rows -> case walkList sh st (map (\((,,) _ _ op) -> op) rows) of {
          (,) st1 ops1 -> (,) st1 (XInstantiationSpine h (zipWith (\((,,) c r _) op -> (,,) c r op) rows ops1))
        };
        _ -> walk sh st expr
      };
      handleCall sh st expr = case walkCall sh st expr of {
        (,) st1@((,,) next specMap specDefs) rebuilt -> case extractCallSite rebuilt of {
          Just ((,) headName args) ->
            if IS.member (X.nameId headName) sh then (,) st1 rebuilt
            else case IM.lookup (X.nameId headName) hofTemplates of {
              Just ((,,) hofTy rhs minArity) ->
                if length args < minArity then (,) st1 rebuilt
                else case args of {
                  (:) firstArg _ ->
                    case staticArgKeyOf topScope sh headName firstArg of {
                      Just argKey -> let {
                        pairKey = showInt (X.nameId headName) ++ ("/" ++ argKey)
                      } in case M.lookup compareString pairKey specMap of {
                        Just alias -> (,) st1 (replaceCallHead alias rebuilt);
                        Nothing -> let {
                          alias = XName next "nativeHofSpec";
                          fresh = Separate.freshObject (advanceIdentity next 1) rhs;
                          nextMap = M.insert compareString pairKey alias specMap;
                          nextDefs = (:) ((,,) alias hofTy (snd fresh)) specDefs;
                          st2 = (,,) (fst fresh) nextMap nextDefs
                        } in seq st2 ((,) st2 (replaceCallHead alias rebuilt))
                      };
                      Nothing -> (,) st1 rebuilt
                    };
                  [] -> (,) st1 rebuilt
                };
              Nothing -> (,) st1 rebuilt
            };
          Nothing -> (,) st1 rebuilt
        }
      };
      walk sh st expr = case expr of {
        XAbs n ty body -> case walk (addShadow n sh) st body of {
          (,) st1 body1 -> (,) st1 (XAbs n ty body1)
        };
        XApp _ _ -> handleCall sh st expr;
        XInstantiationSpine _ _ -> handleCall sh st expr;
        XTypeAbs tv bound body -> case walk sh st body of {
          (,) st1 body1 -> (,) st1 (XTypeAbs tv bound body1)
        };
        XTypeApp body proof -> case walk sh st body of {
          (,) st1 body1 -> (,) st1 (XTypeApp body1 proof)
        };
        XLet n rhs body -> case walk sh st rhs of {
          (,) st1 rhs1 -> seq st1 (case walk (addShadow n sh) st1 body of {
            (,) st2 body1 -> (,) st2 (XLet n rhs1 body1)
          })
        };
        XLetRec defs body -> let {
          innerSh = addShadows (map (\((,,) n _ _) -> n) defs) sh
        } in case walkList innerSh st (map (\((,,) _ _ r) -> r) defs) of {
          (,) st1 rhss1 -> seq st1 (case walk innerSh st1 body of {
            (,) st2 body1 -> (,) st2 (XLetRec (zipWith (\((,,) n ty _) r -> (,,) n ty r) defs rhss1) body1)
          })
        };
        XCase scrut ty arms -> case walk sh st scrut of {
          (,) st1 scrut1 -> seq st1 (let {
            walkArms cur remaining = case remaining of {
              [] -> (,) cur [];
              (:) (XAlternative pat armBody) rest -> case walk (addShadows (X.patternNames pat) sh) cur armBody of {
                (,) cur1 arm1 -> seq cur1 (case walkArms cur1 rest of {
                  (,) cur2 more -> (,) cur2 ((:) (XAlternative pat arm1) more)
                })
              }
            }
          } in case walkArms st1 arms of {
            (,) st2 arms1 -> (,) st2 (XCase scrut1 ty arms1)
          })
        };
        XWithData ds body -> case walk sh st body of {
          (,) st1 body1 -> (,) st1 (XWithData ds body1)
        };
        _ -> (,) st expr
      }
    } in case walk IS.empty ((,,) startSerial M.empty []) term of {
      (,) ((,,) endSerial _ specDefs) rebuilt -> (,,) endSerial specDefs rebuilt
    };
  collectUnfoldings :: Set String -> A.CrateObject -> Map String Unfolding -> Map String Unfolding;
  collectUnfoldings wanted object known =
    M.map snd (collectUnfoldingsWithDepth wanted object (M.map ((,) 0) known));
  collectUnfoldingsWithDepth :: Set String -> A.CrateObject -> Map String ((,) Int Unfolding) -> Map String ((,) Int Unfolding);
  collectUnfoldingsWithDepth wanted object known = let {
    iface = A.objectInterface object;
    usesBuiltin = eqString (A.crateId iface) A.builtinCrateIdentity ||
      any (\dep -> eqString (A.dependencyId dep) A.builtinCrateIdentity) (A.crateDependencies iface);
    initialPool = M.map (\((,) _ (Unfolding _ _ rhs)) -> rhs) known;
    initialDepths = M.map (\((,) d _) -> d + 1) known;
    admit singleRec exported ops params n selfType rawRhs ((,,) pool depths found) = let {
      key = X.nameHint n
    } in if M.member compareString key found then (,,) pool depths found else let {
      rhs = lowerBuiltinPrimitives ops IS.empty rawRhs;
      erased = X.erase rhs;
      -- Compute closure/recursion/size on the un-normalized XTerm stored in
      -- both .mlfu and legacy unfolding templates so leading default-arm case
      -- scrutinees and saturated PSeq spines are never dropped or undercounted.
      freeVars = UT.rawTermFreeNames rhs;
      selfRecursive = S.member X.compareName n freeVars;
      isClassSelector sel = case IM.lookup (X.nameId sel) params of {
        Just pName -> case M.lookup compareString (X.nameHint pName) found of {
          Just ((,) _ (Unfolding (Just UnfoldingSelector) _ _)) -> isClassSelectorKey (X.nameHint pName);
          _ -> False
        };
        Nothing -> False
      };
      isDictVar v = case IM.lookup (X.nameId v) params of {
        Just pName -> let { k = X.nameHint pName } in
          A.startsWith "instance_" k && M.member compareString k pool;
        Nothing -> False
      };
      dictVal = isPureDictionary isDictVar isClassSelector key erased;
      poolAdmissible = dictVal || isPureFunction isDictVar isClassSelector erased;
      externalFree = if selfRecursive then S.delete X.compareName n freeVars else freeVars;
      usedDepth = if S.null externalFree then 0 else
        foldlStrict (\best v -> case IM.lookup (X.nameId v) params of {
          Just pName -> max best (M.findWithDefault compareString 0 (X.nameHint pName) depths);
          Nothing -> best
        }) 0 (S.toList externalFree);
      satHof = if selfRecursive && not dictVal && singleRec && poolAdmissible &&
                  UT.rawTermRemainingSize 96 rhs >= 0
        then case selfType of {
          Just ty -> satTransformRecursiveHof n ty rhs;
          Nothing -> Nothing
        } else Nothing;
      core = if selfRecursive then case satHof of {
        Just ((,,) satTerm _ _) -> Just satTerm;
        Nothing -> if dictVal then case selfType of {
          Just ty -> Just (XLetRec [(,,) n ty rhs] (XVarTerm n));
          Nothing -> Nothing
        } else Nothing
      } else Just rhs;
      closedOpt = if not poolAdmissible || (selfRecursive && not dictVal && not (isJust satHof)) then Nothing else case core of {
        Nothing -> Nothing;
        Just coreTerm -> if S.null externalFree
          then (if UT.rawTermRemainingSize (if isJust satHof then 96 else 700) coreTerm >= 0 then Just coreTerm else Nothing)
          else closeWithPool params pool externalFree coreTerm (if dictVal then 700 else if isJust satHof then 96 else 200)
      }
    } in case closedOpt of {
      Nothing -> (,,) pool depths found;
      Just rawClosed -> let {
        closed = if dictVal then rawClosed else sinkCloseLets rawClosed;
        isFullyClosed = S.null (UT.rawTermFreeNames closed);
        keepInPool = isFullyClosed && UT.rawTermRemainingSize 500 closed >= 0;
        poolNext = if keepInPool then M.insert compareString key closed pool else pool;
        depthsNext = if keepInPool then M.insert compareString key usedDepth depths else depths;
        selector = isFullyClosed && not selfRecursive && S.null freeVars && UT.rawTermRemainingSize 32 rhs >= 0 &&
          isClassSelectorKey key && isDictionarySelector erased;
        baseDict = isFullyClosed && dictVal && S.null externalFree && UT.rawTermRemainingSize 256 closed >= 0;
        siteKind = if not isFullyClosed then Nothing
          else if selector then Just UnfoldingSelector
          else if baseDict then Just UnfoldingDictionary
          else if not (S.member compareString key wanted) then Nothing
          else if dictVal then Just UnfoldingDictionary
          else case satHof of {
            Just ((,,) _ minArity staticMask) ->
              if UT.rawTermRemainingSize 96 closed >= 0
              then Just (UnfoldingRecursiveHof minArity staticMask)
              else Nothing;
            Nothing ->
              if not selfRecursive && UT.rawTermRemainingSize 96 closed >= 0 then let {
                parts = X.lambdas (stripCoercion erased);
                arity = length (fst parts);
                forwarded = forwardedArguments (indexed (fst parts)) (snd parts);
                closedHasRec = UT.rawTermHasLetRec closed;
                rhsHasRec = UT.rawTermHasLetRec rhs;
                smallClosed = UT.rawTermRemainingSize 96 closed >= 0;
                smallPure = arity >= 1 && not closedHasRec && not rhsHasRec &&
                  UT.rawTermRemainingSize 24 rhs >= 0 && smallClosed;
                wrapperMask = detectWrapperStaticMask rhs erased;
                wrapperModeA = arity >= 2 && closedHasRec && smallClosed &&
                  not (IS.null wrapperMask)
              } in if smallPure then Just (UnfoldingSmallPure arity)
                   else if wrapperModeA then
                     Just (UnfoldingRecursiveHof arity wrapperMask)
                   else if UT.rawTermRemainingSize 48 rhs >= 0 && not (IS.null forwarded)
                        then Just (UnfoldingForward arity forwarded)
                        else Nothing
              else Nothing
          };
        -- Closing dependencies or lowering imported builtins can enable a
        -- call-site template. A whole parameter requires the original export
        -- to be a positive-arity primitive or an already closed tiny lambda.
        exportedValue = case IM.lookup (X.nameId n) exported of {
          Just public -> if not (eqString public key) then Nothing else case rawRhs of {
            XPrimitive p [] -> if P.primitiveArity p > 0 then Just PrimitiveParameter else Nothing;
            XAbs _ _ _ ->
              if UT.rawTermRemainingSize 12 rawRhs >= 0 && S.null (UT.rawTermFreeNames rawRhs)
              then Just FunctionParameter else Nothing;
            _ -> Nothing
          };
          Nothing -> Nothing
        };
        parameterKind = case siteKind of {
          Nothing -> exportedValue;
          Just (UnfoldingSmallPure _) -> exportedValue;
          _ -> Nothing
        };
        foundNext = if isJust siteKind || isJust parameterKind
          then M.insert compareString key ((,) usedDepth (Unfolding siteKind parameterKind closed)) found else found
      } in (,,) poolNext depthsNext foundNext
    };
    definitions exported ops params term state = case term of {
      XWithData _ body -> definitions exported ops params body state;
      XLet n rhs body ->
        definitions exported ops (IM.insert (X.nameId n) n params) body
          (admit False exported ops params n Nothing rhs state);
      XLetRec [(,,) n ty rhs] body ->
        definitions exported ops (IM.insert (X.nameId n) n params) body
          (admit True exported ops params n (Just ty) rhs state);
      XLetRec defs body -> let {
        groupParams = foldlStrict (\acc ((,,) n _ _) -> IM.insert (X.nameId n) n acc) params defs;
        afterSingle = foldlStrict (\seen ((,,) n ty rhs) -> admit False exported ops groupParams n (Just ty) rhs seen) state defs
      } in definitions exported ops groupParams body afterSingle;
      _ -> state
    };
    stripData expr = case expr of {
      XWithData _ inner -> inner;
      _ -> expr
    };
    paramMap ps = IM.fromList (map (\((,) n _) -> (,) (X.nameId n) n) ps);
    bindingIds rows = IM.fromList (map (\((,) n _) -> (,) (X.nameId n) (X.nameHint n)) rows);
    fragment exported ps body = (,,,) exported (builtinOpsFromParams usesBuiltin ps) (paramMap ps) body;
    openFragment ((,) _ frag) = fragment (bindingIds (Open.bindings frag)) (Open.parameters frag) (Open.body frag);
    unitFragment unit = let {
      declared = M.fromList compareString (Separate.unitBindings (Separate.objectInterface unit));
      exported = case bindEither (Separate.objectChecked unit) Checked.declarationBindings of {
        Right rows -> bindingIds (filter (\row -> M.member compareString (X.nameHint (fst row)) declared) rows);
        Left _ -> IM.empty
      }
    } in case Separate.splitParameters (stripData (Separate.objectBody unit)) of {
      (,) ps body -> fragment exported ps body
    };
    fragments = case object of {
      A.OpenCrateObject _ package -> map openFragment (Open.packageFragments package);
      _ -> map unitFragment (A.objectFragments object)
    };
    pass state = foldlStrict (\acc ((,,,) exported ops params body) -> definitions exported ops params body acc) state fragments;
    fixpoint remaining state = if remaining <= 0 then state else case state of {
      (,,) p _ f -> let { next = pass state } in case next of {
        (,,) pNext _ fNext ->
          if M.size pNext == M.size p && M.size fNext == M.size f
          then next else fixpoint (remaining - 1) next
      }
    }
  } in case fixpoint 4 ((,,) initialPool initialDepths known) of {
    (,,) _ _ found -> found
  };
  crateForeignKeys :: A.CrateObject -> Set String;
  crateForeignKeys object = let {
    stripData expr = case expr of {
      XWithData _ inner -> inner;
      _ -> expr
    };
    unitParams unit = fst (Separate.splitParameters (stripData (Separate.objectBody unit)));
    paramList = case object of {
      A.OpenCrateObject _ package -> concatMap (\((,) _ frag) -> Open.parameters frag) (Open.packageFragments package);
      _ -> concatMap unitParams (A.objectFragments object)
    }
  } in S.fromList compareString (map (\((,) n _) -> X.nameHint n) paramList);
  termStringBytesExceeds :: Int -> XTerm -> Bool;
  termStringBytesExceeds limit root = let {
    go used work = case work of {
      [] -> False;
      (:) expr rest -> case expr of {
        XStringTerm s -> let { next = used + stringUtf8Length s } in
          if next > limit then True else seq next (go next rest);
        XAbs _ _ b -> go used ((:) b rest);
        XApp f a -> go used ((:) f ((:) a rest));
        XTypeAbs _ _ b -> go used ((:) b rest);
        XTypeApp b _ -> go used ((:) b rest);
        XLet _ r b -> go used ((:) r ((:) b rest));
        XLetRec defs b -> go used (foldr (\((,,) _ _ r) acc -> (:) r acc) ((:) b rest) defs);
        XCase s _ alts -> go used ((:) s (foldr (\(XAlternative _ b) acc -> (:) b acc) rest alts));
        XWithData _ b -> go used ((:) b rest);
        XInstantiationSpine _ rows -> go used (foldr (\((,,) _ _ op) acc -> (:) op acc) rest rows);
        _ -> go used rest
      }
    }
  } in go 0 [root];
  extractUnfoldingTable :: UT.BudgetConfig -> String -> String -> A.CrateObject ->
    Map String ((,) Int Unfolding) -> Either String UT.UnfoldingTable;
  extractUnfoldingTable budget crateId ifaceDigest object known = let {
    ownExports = S.fromList compareString (map fst (A.crateBindings (A.objectInterface object)));
    collected = collectUnfoldingsWithDepth ownExports object known;
    toParamKind pk = case pk of {
      Nothing -> Nothing;
      Just PrimitiveParameter -> Just UT.UnfPrimitiveParam;
      Just FunctionParameter -> Just UT.UnfFunctionParam
    };
    toEntry ((,) key ((,) depth (Unfolding siteKind paramKind rhs))) =
      if not (S.member compareString key ownExports) || M.member compareString key known ||
         not (S.null (UT.rawTermFreeNames rhs)) || termStringBytesExceeds 1024 rhs
      then Nothing
      else let {
        unfKindOpt = case siteKind of {
          Just (UnfoldingForward arity mask) -> Just (UT.UnfForward arity mask);
          Just UnfoldingSelector -> Just UT.UnfSelector;
          Just UnfoldingDictionary -> Just UT.UnfDictionary;
          Just (UnfoldingSmallPure arity) -> Just (UT.UnfSmallPure arity);
          Just (UnfoldingRecursiveHof arity mask) -> Just (UT.UnfRecursiveHof arity mask);
          Nothing -> case paramKind of {
            Just PrimitiveParameter -> case rhs of {
              XPrimitive p [] -> if P.primitiveArity p > 0 then Just (UT.UnfSmallPure (P.primitiveArity p)) else Nothing;
              _ -> Nothing
            };
            Just FunctionParameter -> let {
              arity = length (fst (X.lambdas (stripCoercion (X.erase rhs))))
            } in if arity >= 1 then Just (UT.UnfSmallPure arity) else Nothing;
            Nothing -> Nothing
          }
        }
      } in case unfKindOpt of {
        Nothing -> Nothing;
        Just unfKind -> case UT.admitTemplate budget key unfKind (toParamKind paramKind) depth rhs of {
          Right entry -> Just entry;
          Left _ -> Nothing
        }
      };
    entries = mapMaybe toEntry (M.toList collected)
  } in UT.assembleTable crateId ifaceDigest entries;
  unfoldingsFromTable :: Set String -> UT.UnfoldingTable ->
    Map String ((,) Int Unfolding) -> Map String ((,) Int Unfolding);
  unfoldingsFromTable wanted table known = let {
    addEntry acc entry = let {
      key = UT.ueKey entry
    } in if M.member compareString key acc then acc else let {
      term = UT.ueTerm entry;
      paramKind = case UT.ueParamKind entry of {
        Nothing -> Nothing;
        Just UT.UnfPrimitiveParam -> Just PrimitiveParameter;
        Just UT.UnfFunctionParam -> Just FunctionParameter
      };
      isPrimParam = case (,) (UT.ueParamKind entry) term of {
        (,) (Just UT.UnfPrimitiveParam) (XPrimitive _ []) -> True;
        _ -> False
      };
      keepSite = case UT.ueKind entry of {
        UT.UnfSelector -> True;
        UT.UnfDictionary -> True;
        _ -> S.member compareString key wanted
      };
      siteKind = if isPrimParam || not keepSite then Nothing else case UT.ueKind entry of {
        UT.UnfForward arity mask -> Just (UnfoldingForward arity mask);
        UT.UnfSelector -> Just UnfoldingSelector;
        UT.UnfDictionary -> Just UnfoldingDictionary;
        UT.UnfSmallPure arity -> Just (UnfoldingSmallPure arity);
        UT.UnfRecursiveHof arity mask ->
          if arity >= 2 && IS.size mask >= 1 && IS.size mask <= UT.maxStaticSatParams &&
             all (\i -> i >= 0 && i < arity) (IS.toList mask)
          then Just (UnfoldingRecursiveHof arity mask)
          else Nothing
      }
    } in if isJust siteKind || isJust paramKind
         then M.insert compareString key ((,) (UT.ueDepth entry) (Unfolding siteKind paramKind term)) acc
         else acc
  } in foldlStrict addEntry known (UT.utEntries table);
  allUnfoldingsFromTable :: UT.UnfoldingTable ->
    Map String ((,) Int Unfolding) -> Map String ((,) Int Unfolding);
  allUnfoldingsFromTable table known =
    unfoldingsFromTable (S.fromList compareString (map UT.ueKey (UT.utEntries table))) table known;
  -- A factory that will install the whole parameter needs no second alias
  -- for its call sites. A mixed program may use only the call-site proof.
  withUnfoldings templates factory protected serial bindings body = let {
    topLevelScope = IS.fromList (map (\((,) _ ((,) name _)) -> X.nameId name) bindings);
    prepare acc@((,,,,) next aliases dictAliases defs hofs) ((,) key ((,) name ty)) =
      case M.lookup compareString key templates of {
        Just (Unfolding (Just (UnfoldingRecursiveHof minArity mask)) _ rhs) ->
          if not factory && IS.size mask == 1 && IS.member 0 mask
          then (,,,,) next aliases dictAliases defs
                 (IM.insert (X.nameId name) ((,,) ty rhs minArity) hofs)
          else acc;
        Just (Unfolding (Just kind) parameter rhs) -> if factory && isJust parameter then acc else let {
          alias = XName next "nativeUnfolding";
          fresh = Separate.freshObject (advanceIdentity next 1) rhs;
          nextDicts = case kind of {
            UnfoldingDictionary -> IM.insert (X.nameId name) alias dictAliases;
            _ -> dictAliases
          }
        } in (,,,,) (fst fresh) (IM.insert (X.nameId name) ((,) alias kind) aliases) nextDicts
          ((:) ((,,) alias ty (snd fresh)) defs) hofs;
        _ -> acc
      }
  } in if M.null templates then (,) serial body else case foldlStrict prepare ((,,,,) serial IM.empty IM.empty [] IM.empty) bindings of {
    (,,,,) end aliases dictAliases defs hofs ->
      if IM.null aliases && IM.null hofs then (,) serial body else let {
        afterRegular = if IM.null aliases then (,) body [] else let {
          selectorAliases = IS.fromList (mapMaybe (\((,) alias kind) -> case kind of {
            UnfoldingSelector -> Just (X.nameId alias);
            _ -> Nothing
          }) (IM.elems aliases));
          rewrittenTail = tailSites aliases IS.empty body;
          rewrittenApplied = rewriteAppliedSites aliases protected (fst rewrittenTail);
          usedCallAliases = append (snd rewrittenTail) (snd rewrittenApplied);
          usedSelector = any (\n -> IS.member (X.nameId n) selectorAliases) usedCallAliases;
          finalStep = if usedSelector && not (IM.null dictAliases)
            then let { part = replaceDictionaries dictAliases protected (fst rewrittenApplied) }
              in (,) (fst part) (append usedCallAliases (snd part))
            else (,) (fst rewrittenApplied) usedCallAliases;
          used = IS.fromList (map X.nameId (snd finalStep));
          needed = filter (\((,,) alias _ _) -> IS.member (X.nameId alias) used) defs
        } in if null needed then (,) body [] else (,) (fst finalStep) needed;
        afterHofs = rewriteRecursiveHofs hofs topLevelScope protected end (fst afterRegular);
        allDefs = append (snd afterRegular) (case afterHofs of { (,,) _ specDefs _ -> specDefs });
        finalBody = case afterHofs of { (,,) _ _ rebuilt -> rebuilt };
        finalEnd = case afterHofs of { (,,) endSerial _ _ -> endSerial }
      } in if null allDefs then (,) serial body else
        (,) finalEnd (foldr (\((,,) alias _ rhs) rest -> XLet alias rhs rest) finalBody allDefs)
  };
  -- M3 Phase 3B-1 cross-crate handoff records (matches Bootstrap.LLVM.CrossCrate):
  -- consumer-side light Checked.check + T.alphaEq + X.eraseWithRep + single-use
  -- closed wrapper helper beta-inlining, keeping mlf-llvm 100% pure CoreExpr.
  data PreparedHofTemplate = PreparedHofTemplate String Int Int IntSet IR.CoreExpr;

  data PreparedImportDemand = PreparedImportDemand Int ([] Int);

  phtKey :: PreparedHofTemplate -> String;
  phtKey (PreparedHofTemplate k _ _ _ _) = k;

  phtArity :: PreparedHofTemplate -> Int;
  phtArity (PreparedHofTemplate _ a _ _ _) = a;

  phtNodeCount :: PreparedHofTemplate -> Int;
  phtNodeCount (PreparedHofTemplate _ _ n _ _) = n;

  phtStaticMask :: PreparedHofTemplate -> IntSet;
  phtStaticMask (PreparedHofTemplate _ _ _ m _) = m;

  phtBody :: PreparedHofTemplate -> IR.CoreExpr;
  phtBody (PreparedHofTemplate _ _ _ _ b) = b;

  pidArity :: PreparedImportDemand -> Int;
  pidArity (PreparedImportDemand a _) = a;

  pidStrictOrder :: PreparedImportDemand -> [] Int;
  pidStrictOrder (PreparedImportDemand _ o) = o;

  coreBoundIds :: IR.CoreExpr -> IntSet;
  coreBoundIds root = let {
    addPat acc pat = foldlStrict (\s n -> IS.insert (IR.xNameId n) s) acc (IR.patternNames pat);
    go acc work = case work of {
      [] -> acc;
      (:) expr rest -> case expr of {
        IR.CVar _ -> go acc rest;
        IR.CLam p _ b -> go (IS.insert (IR.xNameId p) acc) ((:) b rest);
        IR.CApp f a -> go acc ((:) f ((:) a rest));
        IR.CLet p _ r b -> go (IS.insert (IR.xNameId p) acc) ((:) r ((:) b rest));
        IR.CLetRec defs b -> let {
          acc1 = foldlStrict (\s ((,,) p _ _) -> IS.insert (IR.xNameId p) s) acc defs;
          work1 = foldr (\((,,) _ _ r) w -> (:) r w) ((:) b rest) defs
        } in go acc1 work1;
        IR.CJoin _ j ps r b -> let {
          acc1 = foldlStrict (\s ((,) _ p) -> IS.insert (IR.xNameId p) s) (IS.insert (IR.xNameId j) acc) ps
        } in go acc1 ((:) r ((:) b rest));
        IR.CJoinRec _ defs b -> let {
          acc1 = foldlStrict (\s ((,,) j ps _) ->
            foldlStrict (\s1 ((,) _ p) -> IS.insert (IR.xNameId p) s1) (IS.insert (IR.xNameId j) s) ps) acc defs;
          work1 = foldr (\((,,) _ _ r) w -> (:) r w) ((:) b rest) defs
        } in go acc1 work1;
        IR.CJump _ args -> go acc (append args rest);
        IR.CCase s mb _ alts -> let {
          acc0 = case mb of { Nothing -> acc; Just n -> IS.insert (IR.xNameId n) acc };
          acc1 = foldlStrict (\s1 (IR.CoreAlt pat _) -> addPat s1 pat) acc0 alts;
          work1 = (:) s (foldr (\(IR.CoreAlt _ b) w -> (:) b w) rest alts)
        } in go acc1 work1;
        IR.CInt _ -> go acc rest;
        IR.CDouble _ -> go acc rest;
        IR.CBool _ -> go acc rest;
        IR.CString _ -> go acc rest;
        IR.CPrim _ -> go acc rest;
        IR.CCon _ -> go acc rest;
        IR.CHole _ -> go acc rest
      }
    }
  } in go IS.empty [root];

  substCoreVars :: IntMap XName -> IR.CoreExpr -> IR.CoreExpr;
  substCoreVars env root = let {
    dropNames m ns = foldlStrict (\acc n -> IM.delete (IR.xNameId n) acc) m ns;
    go m expr = if IM.null m then expr else case expr of {
      IR.CVar n -> case IM.lookup (IR.xNameId n) m of {
        Just v -> IR.CVar v;
        Nothing -> expr
      };
      IR.CLam p r b -> IR.CLam p r (go (IM.delete (IR.xNameId p) m) b);
      IR.CApp f a -> IR.CApp (go m f) (go m a);
      IR.CLet p r rhs b -> IR.CLet p r (go m rhs) (go (IM.delete (IR.xNameId p) m) b);
      IR.CLetRec defs b -> let {
        m' = dropNames m (map (\((,,) p _ _) -> p) defs)
      } in IR.CLetRec (map (\((,,) p r rhs) -> (,,) p r (go m' rhs)) defs) (go m' b);
      IR.CJoin k j ps rhs b -> let {
        mRhs = dropNames m (map snd ps);
        mBody = IM.delete (IR.xNameId j) m
      } in IR.CJoin k j ps (go mRhs rhs) (go mBody b);
      IR.CJoinRec k defs b -> let {
        mBody = dropNames m (map (\((,,) j _ _) -> j) defs);
        goDef ((,,) j ps rhs) = (,,) j ps (go (dropNames mBody (map snd ps)) rhs)
      } in IR.CJoinRec k (map goDef defs) (go mBody b);
      IR.CJump j args -> IR.CJump j (map (go m) args);
      IR.CCase s mb r alts -> let {
        mBase = case mb of { Nothing -> m; Just n -> IM.delete (IR.xNameId n) m };
        goAlt (IR.CoreAlt pat b) = IR.CoreAlt pat (go (dropNames mBase (IR.patternNames pat)) b)
      } in IR.CCase (go m s) mb r (map goAlt alts);
      IR.CInt _ -> expr;
      IR.CDouble _ -> expr;
      IR.CBool _ -> expr;
      IR.CString _ -> expr;
      IR.CPrim _ -> expr;
      IR.CCon _ -> expr;
      IR.CHole _ -> expr
    }
  } in go env root;

  inlineSingleUseWrapperLet :: XName -> [] ((,) XName IR.RuntimeRep) -> IR.CoreExpr -> IR.CoreExpr -> Maybe IR.CoreExpr;
  inlineSingleUseWrapperLet helper hParams hBody body = let {
    hId = IR.xNameId helper;
    need = length hParams;
    hBound = foldlStrict (\s ((,) p _) -> IS.insert (IR.xNameId p) s) (coreBoundIds hBody) hParams;
    addPat sh pat = foldlStrict (\s n -> IS.insert (IR.xNameId n) s) sh (IR.patternNames pat);
    extractVar arg = case arg of {
      IR.CVar v ->
        if IR.xNameId v /= hId && not (IS.member (IR.xNameId v) hBound)
        then Just v
        else Nothing;
      _ -> Nothing
    };
    mapMList f xs = case xs of {
      [] -> Just [];
      (:) x rest -> case f x of {
        Nothing -> Nothing;
        Just y -> case mapMList f rest of {
          Nothing -> Nothing;
          Just ys -> Just ((:) y ys)
        }
      }
    };
    walkList sh cnt xs = case xs of {
      [] -> Just ((,) cnt []);
      (:) x rest -> case walk sh cnt x of {
        Nothing -> Nothing;
        Just ((,) cnt1 x1) -> case walkList sh cnt1 rest of {
          Nothing -> Nothing;
          Just ((,) cnt2 rest1) -> Just ((,) cnt2 ((:) x1 rest1))
        }
      }
    };
    walk sh cnt expr = case expr of {
      IR.CVar n ->
        if IR.xNameId n == hId && not (IS.member hId sh)
        then Nothing
        else Just ((,) cnt expr);
      IR.CApp f a -> let {
        walkFallback = case walk sh cnt f of {
          Nothing -> Nothing;
          Just ((,) cnt1 f1) -> case walk sh cnt1 a of {
            Nothing -> Nothing;
            Just ((,) cnt2 a1) -> Just ((,) cnt2 (IR.CApp f1 a1))
          }
        }
      } in case IR.applications expr of {
        (,) (IR.CVar fn) args ->
          if IR.xNameId fn == hId && not (IS.member hId sh) then
            if cnt > 0 || length args < need then Nothing
            else let {
              satArgs = take need args;
              extraArgs = drop need args
            } in case mapMList extractVar satArgs of {
              Nothing -> Nothing;
              Just vars -> case walkList sh 1 extraArgs of {
                Nothing -> Nothing;
                Just ((,) cnt1 extra1) ->
                  if cnt1 /= 1 then Nothing
                  else let {
                    sub = IM.fromList (zipWith (\((,) p _) v -> (,) (IR.xNameId p) v) hParams vars);
                    inlined = IR.mkApp (substCoreVars sub hBody) extra1
                  } in Just ((,) 1 inlined)
              }
            }
          else walkFallback;
        _ -> walkFallback
      };
      IR.CLam p r b -> case walk (IS.insert (IR.xNameId p) sh) cnt b of {
        Nothing -> Nothing;
        Just ((,) cnt1 b1) -> Just ((,) cnt1 (IR.CLam p r b1))
      };
      IR.CLet p r rhs b -> case walk sh cnt rhs of {
        Nothing -> Nothing;
        Just ((,) cnt1 rhs1) -> case walk (IS.insert (IR.xNameId p) sh) cnt1 b of {
          Nothing -> Nothing;
          Just ((,) cnt2 b1) -> Just ((,) cnt2 (IR.CLet p r rhs1 b1))
        }
      };
      IR.CLetRec defs b -> let {
        sh' = foldlStrict (\s ((,,) p _ _) -> IS.insert (IR.xNameId p) s) sh defs
      } in case walkList sh' cnt (map (\((,,) _ _ r) -> r) defs) of {
        Nothing -> Nothing;
        Just ((,) cnt1 rs1) -> case walk sh' cnt1 b of {
          Nothing -> Nothing;
          Just ((,) cnt2 b1) -> Just ((,) cnt2 (IR.CLetRec (zipWith (\((,,) p r _) rhs1 -> (,,) p r rhs1) defs rs1) b1))
        }
      };
      IR.CJoin k j ps rhs b -> let {
        shRhs = foldlStrict (\s ((,) _ p) -> IS.insert (IR.xNameId p) s) sh ps;
        shBody = IS.insert (IR.xNameId j) sh
      } in case walk shRhs cnt rhs of {
        Nothing -> Nothing;
        Just ((,) cnt1 rhs1) -> case walk shBody cnt1 b of {
          Nothing -> Nothing;
          Just ((,) cnt2 b1) -> Just ((,) cnt2 (IR.CJoin k j ps rhs1 b1))
        }
      };
      IR.CJoinRec k defs b -> let {
        shBody = foldlStrict (\s ((,,) j _ _) -> IS.insert (IR.xNameId j) s) sh defs;
        walkDefs cur ds = case ds of {
          [] -> Just ((,) cur []);
          (:) ((,,) j ps rhs) rest -> let {
            shDef = foldlStrict (\s ((,) _ p) -> IS.insert (IR.xNameId p) s) shBody ps
          } in case walk shDef cur rhs of {
            Nothing -> Nothing;
            Just ((,) cur1 rhs1) -> case walkDefs cur1 rest of {
              Nothing -> Nothing;
              Just ((,) cur2 rest1) -> Just ((,) cur2 ((:) ((,,) j ps rhs1) rest1))
            }
          }
        }
      } in case walkDefs cnt defs of {
        Nothing -> Nothing;
        Just ((,) cnt1 defs1) -> case walk shBody cnt1 b of {
          Nothing -> Nothing;
          Just ((,) cnt2 b1) -> Just ((,) cnt2 (IR.CJoinRec k defs1 b1))
        }
      };
      IR.CJump j args -> case walkList sh cnt args of {
        Nothing -> Nothing;
        Just ((,) cnt1 args1) -> Just ((,) cnt1 (IR.CJump j args1))
      };
      IR.CCase s mb r alts -> case walk sh cnt s of {
        Nothing -> Nothing;
        Just ((,) cnt1 s1) -> let {
          shBase = case mb of { Nothing -> sh; Just n -> IS.insert (IR.xNameId n) sh };
          walkAlts cur as = case as of {
            [] -> Just ((,) cur []);
            (:) (IR.CoreAlt pat armBody) rest -> case walk (addPat shBase pat) cur armBody of {
              Nothing -> Nothing;
              Just ((,) cur1 arm1) -> case walkAlts cur1 rest of {
                Nothing -> Nothing;
                Just ((,) cur2 rest1) -> Just ((,) cur2 ((:) (IR.CoreAlt pat arm1) rest1))
              }
            }
          }
        } in case walkAlts cnt1 alts of {
          Nothing -> Nothing;
          Just ((,) cnt2 alts1) -> Just ((,) cnt2 (IR.CCase s1 mb r alts1))
        }
      };
      IR.CInt _ -> Just ((,) cnt expr);
      IR.CDouble _ -> Just ((,) cnt expr);
      IR.CBool _ -> Just ((,) cnt expr);
      IR.CString _ -> Just ((,) cnt expr);
      IR.CPrim _ -> Just ((,) cnt expr);
      IR.CCon _ -> Just ((,) cnt expr);
      IR.CHole _ -> Just ((,) cnt expr)
    }
  } in case walk IS.empty 0 body of {
    Just ((,) 1 body') -> Just body';
    _ -> Nothing
  };

  inlineClosedWrapperHelpers :: IR.CoreExpr -> IR.CoreExpr;
  inlineClosedWrapperHelpers expr = let {
    parts = IR.lambdasWithRep expr;
    outerParams = fst parts;
    simplifyInner body = case body of {
      IR.CLet h rep rhs rest -> let {
        rhs' = inlineClosedWrapperHelpers rhs;
        rhsParts = IR.lambdasWithRep rhs'
      } in case fst rhsParts of {
        (:) _ _ -> case inlineSingleUseWrapperLet h (fst rhsParts) (snd rhsParts) rest of {
          Just rest' -> simplifyInner rest';
          Nothing -> IR.CLet h rep rhs' (simplifyInner rest)
        };
        [] -> IR.CLet h rep rhs' (simplifyInner rest)
      };
      _ -> body
    }
  } in IR.mkLam outerParams (simplifyInner (snd parts));

  prepareImportedHofTemplates :: [] DataDecl -> Map String Unfolding ->
    [] ((,) Int ((,) String XType)) -> IntMap PreparedHofTemplate;
  prepareImportedHofTemplates ds templates indexedImports = let {
    stripData expr = case expr of {
      XWithData _ inner -> inner;
      _ -> expr
    };
    addOne acc ((,) impSlot ((,) key expectedTy)) =
      case M.lookup compareString key templates of {
        Just (Unfolding (Just (UnfoldingRecursiveHof arity mask)) _ rhs) ->
          if arity < 2 || IS.size mask < 1 || IS.size mask > UT.maxStaticSatParams ||
             not (all (\i -> i >= 0 && i < arity) (IS.toList mask)) ||
             not (S.null (UT.rawTermFreeNames rhs))
          then acc
          else case UT.rawTermNodeCount 96 rhs of {
            Nothing -> acc;
            Just _ ->
              case Checked.check (XWithData ds rhs) of {
                Left _ -> acc;
                Right checked ->
                  if not (T.alphaEq (Checked.typeOf checked) expectedTy)
                  then acc
                  else let {
                    rawCore = X.eraseWithRep M.empty (stripData (Checked.term checked));
                    core = inlineClosedWrapperHelpers rawCore;
                    outerLamCount = length (fst (IR.lambdasWithRep core));
                    maxMaskIdx = foldlStrict max (0 - 1) (IS.toList mask);
                    remCore = IR.remainingSize 96 core
                  } in if outerLamCount > maxMaskIdx && outerLamCount <= arity &&
                          S.null (IR.free core) && not (IR.hasJoin core) &&
                          remCore >= 0
                       then let {
                         entry = PreparedHofTemplate key arity (96 - remCore) mask core;
                         next = IM.insert impSlot entry acc
                       } in seq entry (seq next next)
                       else acc
              }
          };
        _ -> acc
      }
  } in foldlStrict addOne IM.empty indexedImports;

  prepareImportDemandSummaries :: [] ((,,) Int Build.DirectWorker DirectImportUse) ->
    IntMap PreparedImportDemand;
  prepareImportDemandSummaries matchedDirect = let {
    addOne acc ((,,) impSlot dw _) = let {
      arity = Build.directWorkerArity dw;
      order = Build.directWorkerStrictOrder dw
    } in if arity > 0 && all (\i -> i >= 0 && i < arity) order
         then let {
           entry = PreparedImportDemand arity order;
           next = IM.insert impSlot entry acc
         } in seq entry (seq next next)
         else acc
  } in foldlStrict addOne IM.empty matchedDirect;

  isDictionaryType :: XType -> Bool;
  isDictionaryType ty = case ty of {
    XCon name _ -> A.startsWith "Dict_" name;
    _ -> False
  };
  isEvidenceWrapper :: XTerm -> Bool;
  isEvidenceWrapper term = let {
    peel hasDict hasAbs expr = case expr of {
      XTypeAbs _ _ inner -> peel hasDict hasAbs inner;
      XAbs _ ty inner -> peel (hasDict || isDictionaryType ty) True inner;
      XLetRec _ _ -> hasAbs;
      _ -> hasDict
    }
  } in peel False False term && UT.rawTermRemainingSize 800 term >= 0;
  boundTermIds :: XTerm -> IntSet -> IntSet;
  boundTermIds term seen = case term of {
    XAbs n _ body -> boundTermIds body (IS.insert (X.nameId n) seen);
    XApp f a -> boundTermIds a (boundTermIds f seen);
    XTypeAbs _ _ body -> boundTermIds body seen;
    XTypeApp body _ -> boundTermIds body seen;
    XProjection rows _ ->
      foldlStrict (\acc ((,,) n _ _) -> IS.insert (X.nameId n) acc) seen rows;
    XInstantiationSpine _ rows ->
      foldlStrict (\acc ((,,) _ _ operand) -> boundTermIds operand acc) seen rows;
    XLet n rhs body -> boundTermIds body (boundTermIds rhs (IS.insert (X.nameId n) seen));
    XLetRec defs body -> let {
      withNames = foldlStrict (\acc ((,,) n _ _) -> IS.insert (X.nameId n) acc) seen defs;
      withDefs = foldlStrict (\acc ((,,) _ _ rhs) -> boundTermIds rhs acc) withNames defs
    } in boundTermIds body withDefs;
    XCase subject _ arms -> let {
      afterSubject = boundTermIds subject seen;
      visit acc (XAlternative pat rhs) = let {
        withPat = foldlStrict (\ids n -> IS.insert (X.nameId n) ids) acc (X.patternNames pat)
      } in boundTermIds rhs withPat
    } in foldlStrict visit afterSubject arms;
    XWithData _ body -> boundTermIds body seen;
    _ -> seen
  };
  freshenBoundTerms :: Int -> IntSet -> XTerm -> (,) Int XTerm;
  freshenBoundTerms serial freeIds term = let {
    ids = IS.toList (IS.difference (boundTermIds term IS.empty) freeIds)
  } in if null ids then (,) serial term else let {
    next = advanceIdentity serial (length ids);
    replacements = IM.fromList (zip ids (range serial (next - 1)));
    rename (XName i hint) = XName (IM.findWithDefault i i replacements) hint
  } in (,) next (Separate.mapTerm rename id term);
  -- Separating exported evidence-taking lambdas from their crate-internal
  -- binder keeps the export product ABI unchanged while allowing the optimizer
  -- to inline or specialize internal calls on concrete dictionaries.
  splitExportedWrappers :: Map String ((,) XName XType) -> Int -> XTerm ->
    (,) Int ((,) XTerm (Map String ((,) XName XType)));
  splitExportedWrappers exported serial spine = let {
    exportedIds = IS.fromList (map (\((,) n _) -> X.nameId n) (M.elems exported));
    freeIds expr = IS.fromList (map X.nameId (Traversal.freeNames expr));
    startSerial = max serial (advanceIdentity (Separate.maximumTermIdentity 0 spine) 1);
    walk next expr = case expr of {
      XWithData ds rest -> case walk next rest of {
        (,,,) end used renames rest' -> (,,,) end used renames (XWithData ds rest')
      };
      XLet n rhs rest -> case walk next rest of {
        (,,,) end restUsed renames rest' -> let {
          rhsIds = freeIds rhs;
          used = IS.union rhsIds restUsed
        } in if IS.member (X.nameId n) exportedIds && IS.member (X.nameId n) restUsed && isEvidenceWrapper rhs then let {
          freshened = freshenBoundTerms end rhsIds rhs;
          exportId = fst freshened;
          exportName = XName exportId (X.nameHint n)
        } in (,,,) (advanceIdentity exportId 1) used (IM.insert (X.nameId n) exportName renames)
          (XLet exportName (snd freshened) (XLet n rhs rest'))
        else (,,,) end used renames (XLet n rhs rest')
      };
      XLetRec defs rest -> case walk next rest of {
        (,,,) end restUsed renames rest' -> let {
          rhsIds = foldlStrict (\acc ((,,) _ _ rhs) -> IS.union acc (freeIds rhs)) restUsed defs
        } in (,,,) end rhsIds renames (XLetRec defs rest')
      };
      _ -> (,,,) next (freeIds expr) IM.empty expr
    }
  } in case walk startSerial spine of {
    (,,,) end _ renames rebuilt -> let {
      renamed = if IM.null renames then exported
        else M.map (\((,) n ty) -> (,) (IM.findWithDefault n (X.nameId n) renames) ty) exported
    } in (,) end ((,) rebuilt renamed)
  };
  -- A header-only request preserves the original factory. The package route
  -- can also supply closed unfoldings derived from its pinned checked inputs.
  emitLibrary :: String -> [] A.CrateInterface -> A.CrateObject -> Either String (Either String ((,) ([] String) Contract));
  emitLibrary = emitLibraryWithUnfoldings M.empty;
  emitLibraryFromObjects identity objects object = let {
    wanted = unfoldingRequests object;
    add known source = collectUnfoldings wanted source known;
    templates = if S.null wanted then M.empty else foldlStrict add M.empty objects
  } in emitLibraryWithUnfoldings templates identity (map A.objectInterface objects) object;
  emitLibraryWithUnfoldings templates = emitLibraryWithDirect templates M.empty;
  emitLibraryWithDirect templates directProviders identity headers object = do {
    let { target = A.objectInterface object; crate = A.crateId target };
    context <- prepareContext headers [object] crate;
    case context of { A.EnvelopeKnownObjects ordered byName _ _ layouts -> do {
      index <- A.openIndex ordered [object];
      case describe byName object identity of {
        Left reason -> Right (Left reason);
        Right c -> do {
          let { imports = numberImports (contractImports c);
                ds = ABI.declarations (products c);
                start = emptyState (length imports) (M.fromDistinctAscList imports) ds;
                external = filter (\i -> not (eqString crate (A.crateId i))) ordered;
                ownerByKey = M.fromList compareString
                  (concatMap (\i -> map (\b -> (,) (fst b) (A.crateId i)) (A.crateBindings i)) external);
                matchedDirect = mapMaybe (\((,) impSlot ((,) key _)) ->
                  case M.lookup compareString key directProviders of {
                    Nothing -> Nothing;
                    Just (DirectProviderWorker pCrate pId pSlot arity order) ->
                      case M.lookup compareString key ownerByKey of {
                        Just actualOwner -> if eqString actualOwner pCrate then let {
                          sym = "@mlf_crate_" ++ pId ++ "_w_" ++ showInt pSlot
                        } in Just ((,,) impSlot (Build.DirectWorker sym arity order)
                              (DirectImportUse pCrate pId pSlot impSlot arity order))
                        else Nothing;
                        Nothing -> Nothing
                      }
                  }) (indexed (contractImports c));
                directByImport = IM.fromList (map (\((,,) impSlot dw _) -> (,) impSlot dw) matchedDirect) };
          state <- A.linkIndexedCrate index Nothing layouts start target;
          spine <- closeBodies state (XConstructor "()" []);
          let { lowered = lowerBuiltinPrimitives (builtinOps byName imports) IS.empty spine;
                inlined = withUnfoldings templates True IS.empty (A.fragmentSerial state) imports lowered;
                split = splitExportedWrappers (A.fragmentBindings state) (fst inlined) (snd inlined) };
          product <- ABI.exportProduct (products c) (snd (snd split));
          body <- Separate.graft (fst (snd split)) product;
          let { factory = bindParameters templates (fst split) imports body;
                worker = snd factory;
                name = XName (fst factory) (factoryKey c) };
          outer <- ABI.exportProduct (physical c) (M.singleton (factoryKey c) ((,) name (factoryType c)));
          checked <- Checked.check (XWithData ds (XLet name worker outer));
          case ABI.closeCrateTypes (physical c) checked of {
            Left reason -> Right (Left reason);
            Right closed -> do {
              let {
                strictRows = concatMap (\i -> Modules.frontendStrictFields (A.crateFrontend i)) ordered;
                newtypeRows = concatMap (\i -> Modules.frontendNewtypes (A.crateFrontend i)) ordered;
                importKeys = IM.fromList (map (\((,) impSlot ((,) key _)) -> (,) impSlot key) (indexed (contractImports c)));
                localKeyIds = map (\((,) key ((,) n _)) -> (,) key (X.nameId n)) (M.toList (A.fragmentBindings state));
                hofTemplates =
                  IM.map (\(PreparedHofTemplate k a n m b) -> ABI.ImportedHofTemplate k a n m b)
                    (prepareImportedHofTemplates ds templates (indexed (contractImports c)));
                importDemands =
                  IM.map (\(PreparedImportDemand a o) -> ABI.ImportDemandSummary a o)
                    (prepareImportDemandSummaries matchedDirect)
              };
              (,,) chunks exportedDirect usedDecls <- ABI.emitClosedCrateLibraryWithCrossCrate
                hofTemplates importDemands
                strictRows newtypeRows importKeys localKeyIds
                (length imports) (length (contractExports c)) (null imports) directByImport closed;
              let { usedImports = mapMaybe (\((,,) _ dw use) ->
                      if S.member compareString
                        (Build.directWorkerDeclaration (Build.directWorkerSymbol dw) (Build.directWorkerArity dw))
                        usedDecls
                      then Just use else Nothing) matchedDirect };
              Right (Right ((,) chunks (withContractDirect exportedDirect usedImports c)))
            }
          }
        }
      }
    } }
  };

  -- Visit the actual declaration graph. Reaching any native export requires
  -- its factory's exact external arguments. IR groups keep their own edges.
  nativeReach (A.OpenIndex ids rows producer _) contracts roots = do {
    let { slot = A.openDecl ids };
    native <- traverseEither (\c -> do {
      ins <- traverseEither (compose slot fst) (contractImports c);
      outs <- traverseEither (compose slot fst) (contractExports c);
      Right (map (\d -> (,) (V.toInt d) ((,) (contractCrate c) ins)) outs)
    }) contracts;
    seeds <- traverseEither slot roots;
    let { factories = IM.fromList (concat native);
          visit seen groups active pending = case pending of {
            [] -> (,,) seen groups active;
            (:) d rest -> let { i = V.toInt d; next = IS.insert i seen } in
              if IS.member i seen then visit seen groups active rest else case IM.lookup i factories of {
                Just ((,) crate inputs) -> if S.member compareString crate active
                  then visit next groups active rest
                  else visit next groups (S.insert compareString crate active) (append inputs rest);
                Nothing -> case IM.lookup i producer of {
                  Nothing -> visit next groups active rest;
                  Just group -> if IS.member (V.toInt group) groups then visit next groups active rest
                    else case V.at rows group of { A.IndexedFragment _ _ inputs _ ->
                      visit next (IS.insert (V.toInt group) groups) active (append inputs rest) }
                }
              }
          } };
    Right (visit IS.empty IS.empty S.empty seeds)
  };

  -- The applied factory is one shared lazy binding. Projections preserve
  -- field laziness and have the exact source declaration's checked type.
  bindFactory ids needed c binder (A.FragmentState serial bindings bodies ds groups) = do {
    args <- traverseEither (\((,) key expected) -> do {
      (,) name ty <- requireKey key bindings;
      ensure (T.alphaEq ty expected) ("native factory argument type changed: " ++ key);
      Right (XVarTerm name)
    }) (contractImports c);
    let { product = XName serial "nativeCrateProduct";
          selected = filter (\row -> case M.lookup compareString (fst row) ids of {
            Nothing -> False; Just d -> IS.member (V.toInt d) needed }) (contractExports c);
          project ((,,) next table definitions) ((,) key ty) = do {
            (,) end rhs <- ABI.projectExport (products c) key next (XVarTerm product);
            let { name = XName end (C.targetNameHint key) };
            Right ((,,) (end + 1) (M.insert compareString key ((,) name ty) table) ((:) ((,) name rhs) definitions))
          } };
    (,,) end table defs <- foldEither project ((,,) (serial + 1) bindings []) selected;
    let { tail = foldl (\rest ((,) name rhs) -> XLet name rhs rest) (XConstructor "()" []) defs;
          spine = XLet product (foldl XApp (XVarTerm binder) args) tail };
    Right (A.FragmentState end table ((:) spine bodies) ds groups)
  };
  data ProgramAttempt = MissingBodies ([] String) | ProgramAttempt (Set String) (Set String) (Either String ([] String));
  decision :: Set String -> Set String -> Map String String -> String -> (,,) String String String;
  decision native checked reasons crate =
    if S.member compareString crate native then (,,) crate "native" "reachable export with a matching checked crate ABI"
    else if S.member compareString crate checked then (,,) crate "ir"
      (M.findWithDefault compareString "using checked implementation" crate reasons)
    else (,,) crate "unused" "no implementation required by the checked root";
  rejectionReasons choices = M.fromList compareString (mapMaybe (\row -> case snd row of {
    Left why -> Just ((,) (fst row) why); Right _ -> Nothing }) choices);
  admittedContracts choices = mapMaybe (\row -> case snd row of { Right c -> Just c; Left _ -> Nothing }) choices;
  multiplicities keys = M.fromListWith compareString (\x y -> x + y) (map (\key -> (,) key 1) keys);
  reportOwners requested root ordered = let { named = S.fromList compareString requested } in
    append requested (filter (\owner -> not (eqString owner root || S.member compareString owner named))
      (map A.crateId ordered));
  uniqueRequest :: String -> String -> Map String Int -> Map String Int -> Either String ();
  uniqueRequest crate identity owners identities = ensure
    (M.findWithDefault compareString 0 crate owners == 1 && M.findWithDefault compareString 0 identity identities == 1)
    "duplicate native crate or ABI identity";
  emitMixed templates (A.EnvelopeKnownObjects ordered byName objectMap admitted layouts) index@(A.OpenIndex ids _ _ _) root contracts = do {
    iface <- requireKey root byName;
    ensure (not (eqString (A.crateEntry iface) "")) "native program requires a crate entry";
    let { actual = mapMaybe (\i -> M.lookup compareString (A.crateId i) objectMap) ordered;
          opaque = filter (compose not A.openMarked) actual };
    opaqueDeps <- traverseEither (\o -> A.dependencyClosure byName [] []
      (map A.dependencyId (A.crateDependencies (A.objectInterface o)))) opaque;
    let { -- Elaborate the checked entry once against fresh names. The class
          -- resolver may consider selectors or dictionaries it never actually
          -- reads. Only the final witnesses are roots of the group graph.
          signatures = A.entrySignatures (A.crateEntry iface) (concatMap A.crateBindings ordered);
          aliases = numberImports signatures };
    charged <- A.envelopePrechargeEntry root admitted ordered;
    entry <- seq charged (A.linkEntry (length aliases) ordered iface (M.fromList compareString aliases) (A.crateEntry iface));
    let { reads = S.fromList X.compareName (Traversal.freeNames entry);
          usedAliases = filter (\row -> S.member X.compareName (fst (snd row)) reads) aliases;
          roots = append (map fst usedAliases) (concatMap (compose (map fst) A.crateBindings) (concat opaqueDeps));
          firstFactory = Separate.maximumTermIdentity (length aliases - 1) entry + 1 };
    (,,) needed groups active <- nativeReach index contracts roots;
    let { offered = S.fromList compareString (map contractCrate contracts);
          absent i = not (M.member compareString (A.crateId i) objectMap || S.member compareString (A.crateId i) offered);
          referenced i = any (\binding -> case M.lookup compareString (fst binding) ids of {
            Just d -> IS.member (V.toInt d) needed; Nothing -> False }) (A.crateBindings i);
          missing = map A.crateId (filter (\i -> absent i && referenced i) ordered);
          fromIR = S.fromList compareString (append (map (compose A.crateId A.objectInterface) opaque)
            (map A.crateId (filter (\i -> not (S.member compareString (A.crateId i) offered) && referenced i) ordered))) };
    if not (null missing) then Right (MissingBodies missing) else Right (ProgramAttempt active fromIR (do {
      let { selected = filter (\c -> S.member compareString (contractCrate c) active) contracts;
          numbered = zipWith (\i c -> (,) c (XName i (factoryKey c))) (range firstFactory (firstFactory + length selected - 1)) selected;
          factories = M.fromList compareString (map (\pair -> (,) (contractCrate (fst pair)) pair) numbered);
          program = Just ((,) index (Just groups));
          initial = emptyState (firstFactory + length selected) M.empty (declarations ordered);
          link ((,) state admission) i = let { crate = A.crateId i } in case M.lookup compareString crate factories of {
            Just ((,) c name) -> mapEither (\result -> (,) result admission) (bindFactory ids needed c name state);
            Nothing -> if S.member compareString crate offered || absent i then Right ((,) state admission) else do {
              object <- requireKey crate objectMap;
              case M.lookup compareString crate admission of {
                Nothing -> mapEither (\s -> (,) s admission) (A.linkProgramCrate program byName layouts state object);
                Just (A.EnvelopeLinkArtifact evidence digest) -> do {
                  result <- A.envelopeLinkCrateWithSpinePrepared byName layouts
                    ((,) state (Left "native root checks the final composition")) evidence;
                  case result of { A.EnvelopeLinkState next _ pool budget ->
                    Right ((,) next (M.insert compareString crate
                      (A.EnvelopeLinkArtifact (A.envelopeReplaceAdmission pool budget evidence) digest) admission)) }
                }
              }
            }
          } };
    (,) linked _ <- foldEither link ((,) initial charged) ordered;
    substitutions <- traverseEither (\((,) key ((,) alias expected)) -> do {
      (,) actualName ty <- requireKey key (A.fragmentBindings linked);
      ensure (T.alphaEq ty expected) ("entry argument type mismatch: " ++ key);
      Right ((,) alias actualName)
    }) usedAliases;
    let { replacements = M.fromList X.compareName substitutions;
          renamed = Separate.mapTerm (\n -> M.findWithDefault X.compareName n n replacements) id entry };
    body <- closeBodies linked renamed;
    let { linkedBindings = M.toList (A.fragmentBindings linked);
          protected = IS.fromList (map (\((,) _ ((,) n _)) -> X.nameId n) linkedBindings);
          lowered = lowerBuiltinPrimitives (builtinOps byName linkedBindings) protected body;
          inlined = if M.null templates then lowered else snd (withUnfoldings templates False protected (A.fragmentSerial linked)
            linkedBindings lowered);
          wrapped = foldr (\((,) c name) rest -> XAbs name (factoryType c) rest) inlined numbered };
    checked <- Checked.check (XWithData (A.fragmentData linked) wrapped);
    if null selected then do {
      T.checkExecutableType (Checked.typeOf checked);
      LLVM.emitCheckedChunks False checked
    } else let {
      workerTable c = IM.fromList (map (\dw -> (,) (Codegen.directExportSlot dw)
        ((,) (Codegen.directExportArity dw) (Codegen.directExportStrictOrder dw))) (contractDirectWorkers c));
      selectedWorkers = M.fromList compareString
        (map (\c -> (,) (contractCrate c) ((,) (contractIdentity c) (workerTable c))) selected);
      addFallback acc@((,,,) nextIdx stubsBySym stubsRev byFactory) consumer
        (DirectImportUse pCrate pId pSlot impSlot arity order) =
        case M.lookup compareString pCrate selectedWorkers of {
          Just ((,) actualId workers) ->
            case IM.lookup pSlot workers of {
              Just ((,) wArity wOrder) ->
                if eqString actualId pId && wArity == arity && eqList (\a b -> a == b) wOrder order
                then Right acc
                else Left ("native direct worker ABI mismatch: " ++ contractCrate consumer ++ " expects " ++ pCrate);
              Nothing -> Left ("missing native direct worker: " ++ contractCrate consumer ++ " expects " ++ pCrate)
            };
          Nothing -> let {
            sym = "@mlf_crate_" ++ pId ++ "_w_" ++ showInt pSlot;
            consumerPrefix = "mlf_crate_" ++ contractIdentity consumer;
            addEntry idx tbl = let {
              prev = M.findWithDefault compareString [] consumerPrefix tbl;
              nextList = (:) ((,) impSlot idx) prev
            } in seq nextList (M.insert compareString consumerPrefix nextList tbl)
          } in case M.lookup compareString sym stubsBySym of {
            Just idx -> let { nextByFactory = addEntry idx byFactory } in
              seq nextByFactory (Right ((,,,) nextIdx stubsBySym stubsRev nextByFactory));
            Nothing -> let {
              next = nextIdx + 1;
              nextStubsBySym = M.insert compareString sym nextIdx stubsBySym;
              nextStubsRev = (:) ((,) sym arity) stubsRev;
              nextByFactory = addEntry nextIdx byFactory
            } in seq next (seq nextStubsBySym (seq nextStubsRev (seq nextByFactory
              (Right ((,,,) next nextStubsBySym nextStubsRev nextByFactory)))))
          }
        }
    } in do {
      (,,,) _ _ stubsRev byFactory <- foldEither
        (\acc c -> foldEither (\st use -> addFallback st c use) acc (contractDirectImports c))
        ((,,,) 0 M.empty [] M.empty) selected;
      let {
        strictRows = concatMap (\i -> Modules.frontendStrictFields (A.crateFrontend i)) ordered;
        newtypeRows = concatMap (\i -> Modules.frontendNewtypes (A.crateFrontend i)) ordered;
        localKeyIds = map (\((,) key ((,) n _)) -> (,) key (X.nameId n)) linkedBindings
      };
      ABI.emitCrateExecutableWithDirectFallbacksAndFacts
        strictRows newtypeRows localKeyIds
        (map (\c -> (,,) (physical c) (factoryKey c) (length (contractImports c))) selected)
        (reverse stubsRev) (M.map reverse byFactory) checked
    }
    }))
  };

  prepareContext headers objects root = do {
    A.uniqueNames "crate interface" (map A.crateId headers);
    let { metadata = A.interfaceMap headers;
          supplied = S.fromList compareString (map (compose A.crateId A.objectInterface) objects);
          external = filter (\iface -> not (S.member compareString (A.crateId iface) supplied)) headers };
    traverseEither (\o -> let { iface = A.objectInterface o } in do {
      header <- requireKey (A.crateId iface) metadata;
      ensure (A.sameAdmittedInterface header iface) "checked implementation differs from the supplied interface"
    }) objects;
    ensure (S.member compareString root supplied) "native compilation requires its checked root object";
    A.envelopePrepareObjectInputs external objects [root] True
  };

  -- A joint attachment can fail only after combining individually admitted
  -- factories. Probe checked alternatives already in memory before asking for
  -- another body. A probed provider is still eligible to join the final link.
  selectProgram :: ([] Contract -> Either String ProgramAttempt) -> Map String A.CrateObject ->
    [] Contract -> Map String String -> [] String ->
    Either String (Either ([] ((,) String String)) ((,) ([] String) ([] ((,,) String String String))));
  selectProgram probe available eligible rejections owners = let {
    report reasons used checked chunks = Right (Right ((,) chunks (map (decision used checked reasons) owners)));
    need missing = Right (Left (map (\crate -> (,) crate (M.findWithDefault compareString
      "reachable checked implementation required" crate rejections)) missing));
    withReason why candidate = M.insert compareString (contractCrate candidate) why;
    recover used why = let {
      canSwap c = S.member compareString (contractCrate c) used && M.member compareString (contractCrate c) available;
      optional = filter canSwap eligible;
      required = filter (compose not canSwap) eligible;
      requestNative active reason = let {
        missing = filter (\crate -> not (M.member compareString crate available)) (S.toList active)
      } in if null missing then Left reason else Right (Left (map (\crate -> (,) crate reason) missing));
      -- With a compatible baseline, reattach each available provider. A
      -- rejected candidate cannot discard one already admitted in this link.
      add ((,,) kept reasons lastGood) c = do {
        let { candidates = snoc kept c };
        check <- probe candidates;
        case check of {
          ProgramAttempt native ir (Right chunks) -> Right ((,,) candidates reasons ((,,) native ir chunks));
          ProgramAttempt _ _ (Left reason) -> Right ((,,) kept (withReason reason c reasons) lastGood);
          MissingBodies _ -> Right ((,,) kept (withReason why c reasons) lastGood)
        }
      };
      baseline = do {
        checkedOnly <- probe required;
        case checkedOnly of {
          MissingBodies missing -> need missing;
          ProgramAttempt active _ (Left reason) -> requestNative active reason;
          ProgramAttempt native ir (Right chunks) -> do {
            (,,) _ reasons ((,,) kept usedIR output) <- foldEither add
              ((,,) required rejections ((,,) native ir chunks)) optional;
            report reasons kept usedIR output
          }
        }
      };
      -- Try a single demotion first. This preserves the other native-only
      -- providers even when their checked fallback is unavailable.
      removeOne pending = case pending of {
        [] -> baseline;
        (:) c rest -> do {
          alternative <- probe (filter (\other -> not (eqString (contractCrate other) (contractCrate c))) eligible);
          case alternative of {
            ProgramAttempt native ir (Right chunks) -> report (withReason why c rejections) native ir chunks;
            _ -> removeOne rest
          }
        }
      }
    } in case optional of {
      [] -> requestNative used why;
      [_] -> baseline;
      _ -> removeOne optional
    }
  } in do {
    result <- probe eligible;
    case result of {
      MissingBodies missing -> need missing;
      ProgramAttempt used checked (Right chunks) -> report rejections used checked chunks;
      ProgramAttempt used _ (Left why) -> if S.null used then Left why else recover used why
    }
  };

  -- Package tooling authenticates the producer contract and machine object
  -- before this call. Only the checked interface is required for an accepted
  -- native provider. MissingBodies explicitly requests a lazy checked fallback.
  emitProgramFromInterfaces :: Map String Unfolding -> (Contract -> Either String ()) -> [] ((,,) String String ([] String)) ->
    [] A.CrateInterface -> [] A.CrateObject -> String ->
    Either String (Either ([] ((,) String String)) ((,) ([] String) ([] ((,,) String String String))));
  emitProgramFromInterfaces templates verify requests =
    emitProgramFromInterfacesWithDirect templates verify
      (map (\((,,) crate identity keys) -> (,,,) crate identity keys ((,) [] [])) requests);
  emitProgramFromInterfacesWithDirect :: Map String Unfolding -> (Contract -> Either String ()) ->
    [] ((,,,) String String ([] String) ((,) ([] Codegen.DirectWorkerExport) ([] DirectImportUse))) ->
    [] A.CrateInterface -> [] A.CrateObject -> String ->
    Either String (Either ([] ((,) String String)) ((,) ([] String) ([] ((,,) String String String))));
  emitProgramFromInterfacesWithDirect templates verify requests headers objects root = do {
    context <- prepareContext headers objects root;
    case context of { A.EnvelopeKnownObjects ordered byName objectMap _ _ -> do {
      let { closure = S.fromList compareString (map A.crateId ordered);
            actual = mapMaybe (\i -> M.lookup compareString (A.crateId i) objectMap) ordered;
            owners = map (\((,,,) crate _ _ _) -> crate) requests;
            ownerCounts = multiplicities owners;
            identities = multiplicities (map (\((,,,) _ identity _ _) -> identity) requests);
            admit ((,,,) crate identity keys ((,) directWorkers directImports)) = do {
              ensure (not (eqString crate root) && S.member compareString crate closure)
                "candidate is outside the root's dependencies";
              uniqueRequest crate identity ownerCounts identities;
              base <- describeInterface byName crate identity keys;
              let { c = withContractDirect directWorkers directImports base };
              verify c;
              Right c
            };
            choices = zip owners (map admit requests);
            rawEligible = admittedContracts choices;
            rawRejections = rejectionReasons choices;
            eligibleWorkers = M.fromList compareString (map (\c -> (,) (contractCrate c)
              ((,) (contractIdentity c) (IM.fromList (map (\dw -> (,) (Codegen.directExportSlot dw)
                ((,) (Codegen.directExportArity dw) (Codegen.directExportStrictOrder dw)))
                (contractDirectWorkers c))))) rawEligible);
            directImportMismatch (DirectImportUse pCrate pId pSlot _ arity order) =
              case M.lookup compareString pCrate eligibleWorkers of {
                Nothing -> Nothing;
                Just ((,) actualId workers) -> case IM.lookup pSlot workers of {
                  Just ((,) wArity wOrder) ->
                    if eqString actualId pId && wArity == arity && eqList (\a b -> a == b) wOrder order
                    then Nothing
                    else Just ("native direct worker ABI mismatch with " ++ pCrate);
                  Nothing -> Just ("missing native direct worker in " ++ pCrate)
                }
              };
            splitDirect ((,) keptRev rejs) c = case mapMaybe directImportMismatch (contractDirectImports c) of {
              [] -> let { nextKept = (:) c keptRev } in seq nextKept ((,) nextKept rejs);
              (:) reason _ -> let { nextRejs = M.insert compareString (contractCrate c) reason rejs } in
                seq nextRejs ((,) keptRev nextRejs)
            };
            filtered = foldlStrict splitDirect ((,) [] rawRejections) rawEligible;
            eligible = reverse (fst filtered);
            rejections = snd filtered };
      index <- A.openIndex ordered actual;
      selectProgram (emitMixed templates context index root) objectMap eligible rejections (reportOwners owners root ordered)
    } }
  }
}
