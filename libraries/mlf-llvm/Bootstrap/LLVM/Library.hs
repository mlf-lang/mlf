-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM.Library
  (ExportLayout, prepareLayout, prepareLayoutWithTypeNames, prepareLayoutIds, withTypeNames, identity, exports, declarations,
   reservedTypeNames, libraryTypeNames, libraryTerm,
   exportProduct, exportProductType, projectExport, ClosedCrate, closeCrateTypes, closedCrateTypes,
   buildLibraryCodegenFacts,
   emitClosedCrateLibrary, emitClosedCrateLibraryWithImports, emitClosedCrateLibraryWithDirect,
   emitClosedCrateLibraryWithDirectAndFacts,
   emitCrateLibrary, emitCrateProgram, emitCrateExecutable, emitCrateExecutableWithFactories,
   emitCrateExecutableWithDirectFallbacks, emitCrateExecutableWithDirectFallbacksAndFacts,
   emitCrateExecutableWithDirectWorkersAndFacts,
   emitCrateExecutableWithDirectCprFallbacksAndFacts,
   crateConstructorTags) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.RuntimeIR as IR;
  import Bootstrap.Std;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IndexVec as V;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.Data as D;
  import qualified Bootstrap.X.Checked as Checked;
  import qualified Bootstrap.X.Syntax as X;
  import qualified Bootstrap.X.Type as T;
  import qualified Bootstrap.LLVM as LLVM;
  import qualified Bootstrap.LLVM.Build as Build;
  import qualified Bootstrap.LLVM.Codegen as Codegen;
  import qualified Bootstrap.LLVM.ConstructorFacts as CF;
  import qualified Bootstrap.LLVM.Optimize as Optimize;
  import qualified Bootstrap.LLVM.ScalarHint as SH;
  import qualified Bootstrap.LLVM.WorkerWrapper as WW;

  -- Layout validity is not native-object authentication. The consumer must
  -- bind these compiler-owned fields to its independently verified installed
  -- object/runtime identities before linking. No raw native object is a
  -- CheckedTerm, and no alleged result type is accepted by emitCrateProgram.
  -- A root and its library share an ABI order but may allocate different
  -- declaration slots. The numeric ABI slot is used only at the LLVM boundary.
  data AbiSlot = AbiSlot;
  data ExportRows = ExportRows (V.IndexVec AbiSlot ((,) (V.Index Declaration) ((,,) String String XType)))
    (Map String (V.Index Declaration)) (IntMap (V.Index AbiSlot));
  data ExportLayout = ExportLayout String ExportRows ([] DataDecl) (Maybe (Set String));
  exportRows (ExportLayout _ rows _ _) = rows;
  identity :: ExportLayout -> String;
  identity (ExportLayout value _ _ _) = value;
  exports :: ExportLayout -> [] ((,,) String String XType);
  exports (ExportLayout _ (ExportRows rows _ _) _ _) = map snd (V.toList rows);
  declarations :: ExportLayout -> [] DataDecl;
  declarations (ExportLayout _ _ value _) = value;
  digest :: String -> Bool;
  digest value = stringLength value == 64 && all (\index -> let {
    code = stringCodeAt value index
  } in (code >= 48 && code <= 57) || (code >= 97 && code <= 102)) (range 0 63);
  exportKey :: (,,) String String XType -> String;
  exportKey ((,,) key _ _) = key;
  exportHint :: (,,) String String XType -> String;
  exportHint ((,,) _ hint _) = hint;
  prepareLayout :: String -> [] ((,,) String String XType) -> [] DataDecl -> Either String ExportLayout;
  prepareLayout input entries ds = prepareLayoutIds input
    (zip (map V.fromInt (range 0 (length entries - 1))) entries) ds;
  prepareLayoutIds :: String -> [] ((,) (V.Index Declaration) ((,,) String String XType)) ->
    [] DataDecl -> Either String ExportLayout;
  prepareLayoutIds input indexed ds = do {
    let { entries = map snd indexed; rows = V.fromList indexed;
          byKey = M.fromList compareString (map (\((,) d entry) -> (,) (exportKey entry) d) indexed);
          byDecl = IM.fromList (map (\slot -> (,) (V.toInt (fst (V.at rows slot))) slot) (V.indices rows)) };
    ensure (digest input) "native library requires a SHA256 installation identity";
    ensure (length entries == M.size byKey) "native library duplicate export key";
    ensure (length entries == S.size (S.fromList compareString (map exportHint entries))) "native library ambiguous export hint";
    ensure (all (\entry -> not (eqString (exportKey entry) "") && not (eqString (exportHint entry) "")) entries)
      "native library empty export identity";
    ensure (all (\r -> V.toInt (fst r) >= 0) indexed && IM.size byDecl == length entries)
      "native library duplicate or invalid declaration slot";
    context <- D.validateDeclarations ds;
    traverseEither (\((,,) _ _ ty) -> do {
      ensure (S.null (T.freeVars ty)) "native library export contract is not closed";
      kind <- T.kindOf context M.empty ty;
      ensure (eqKind kind Star) "native library export contract does not have kind *"
    }) entries;
    Right (ExportLayout input (ExportRows rows byKey byDecl) ds Nothing)
  };
  -- This is sealed schema data, not a proof manufactured by the caller.
  -- emitCrateLibrary checks its exact census against the actual checked code; the
  -- consumer authenticates the corresponding compiled installation registry.
  prepareLayoutWithTypeNames :: String -> [] ((,,) String String XType) -> [] DataDecl -> [] String -> Either String ExportLayout;
  prepareLayoutWithTypeNames input entries ds names = do {
    base <- prepareLayout input entries ds;
    withTypeNames base names
  };
  withTypeNames :: ExportLayout -> [] String -> Either String ExportLayout;
  withTypeNames (ExportLayout input rows ds _) names = do {
    let { known = S.fromList compareString names };
    ensure (eqList eqString names (S.toList known) && all (\name -> not (eqString name "")) names)
      "native library type-name census is not canonical";
    Right (ExportLayout input rows ds (Just known))
  };
  reservedTypeNames :: ExportLayout -> [] String;
  reservedTypeNames (ExportLayout _ _ _ known) = case known of { Nothing -> []; Just names -> S.toList names };
  builtinConstructorTags :: Map String ((,) Int Int);
  builtinConstructorTags = let {
    builtins = concatMap LLVM.dataConstructors D.builtinDeclarations
  } in M.fromList compareString
    (zipWith LLVM.constructorEntry (range 0 (length builtins - 1)) builtins);

  -- Every leaf has its own closed type, including impredicative forall types.
  -- Existing checked pairs provide the heterogeneous product; no casts, holes
  -- or additional erased term constructors are involved.
  data Product = Product XTerm XType ([] ((,) Int ([] Int)));
  buildProduct :: [] ((,,) Int XName XType) -> Product;
  buildProduct entries = case entries of {
    [] -> Product (XConstructor "()" []) (XCon "()" []) [];
    [((,,) slot name ty)] -> Product (XVarTerm name) ty [(,) slot []];
    _ -> let {
      middle = length entries / 2;
      left = buildProduct (take middle entries);
      right = buildProduct (drop middle entries)
    } in case (,) left right of {
      (,) (Product a ta pathsA) (Product b tb pathsB) ->
        Product (XApp (XApp (XConstructor "(,)" [ta,tb]) a) b) (XCon "(,)" [ta,tb])
          (append (map (\((,) slot path) -> (,) slot ((:) 0 path)) pathsA)
            (map (\((,) slot path) -> (,) slot ((:) 1 path)) pathsB))
    }
  };
  exportEntries :: ExportLayout -> [] ((,,) Int XName XType);
  exportEntries layout = case exportRows layout of {
    ExportRows rows _ _ -> map (\slot -> case snd (V.at rows slot) of {
      (,,) _ hint ty -> (,,) (V.toInt slot) (XName (V.toInt slot) hint) ty
    }) (V.indices rows)
  };
  envelope :: ExportLayout -> Product;
  envelope layout = wrapProduct (exportEntries layout);
  wrapProduct entries = case buildProduct entries of {
    Product body ty paths ->
      -- Even one export must remain a lazy field, never the evaluated root.
      Product (XApp (XApp (XConstructor "(,)" [XCon "()" [],ty]) (XConstructor "()" [])) body)
        (XCon "(,)" [XCon "()" [],ty])
        (map (\((,) slot path) -> (,) slot ((:) 1 path)) paths)
  };
  libraryTerm :: ExportLayout -> Checked.LinkedSpine -> Either String Checked.CheckedTerm;
  libraryTerm layout linked = do {
    let { body = case envelope layout of { Product value _ _ -> value };
          wrapped = foldr (\((,,) _ name ty) rest -> XAbs name ty rest) (XLetRec [] body)
            (exportEntries layout) };
    checked <- Checked.check (XWithData (declarations layout) wrapped);
    combined <- Checked.finishSpine linked
      (map (\((,,) key hint _) -> (,) key hint) (exports layout)) checked;
    -- Installation is outside user compilation. Keep an independent complete
    -- check here in addition to composition evidence, once per installed build.
    independent <- Checked.check (Checked.term combined);
    ensure (T.alphaEq (Checked.typeOf independent) (Checked.typeOf combined))
      "native library independent product check changed type";
    Right combined
  };
  typeNames :: XType -> Set String;
  typeNames ty = case ty of {
    XCon name arguments -> S.insert compareString name (S.unions compareString (map typeNames arguments));
    XArrow a b -> S.union compareString (typeNames a) (typeNames b);
    XApply a b -> S.union compareString (typeNames a) (typeNames b);
    XForall _ bound body -> S.union compareString (typeNames bound) (typeNames body);
    _ -> S.empty
  };
  fieldNames :: Field -> Set String;
  fieldNames field = case field of {
    Parameter _ -> S.empty;
    Function a b -> S.union compareString (fieldNames a) (fieldNames b);
    Applied name arguments -> S.insert compareString name (S.unions compareString (map fieldNames arguments));
    Application a b -> S.union compareString (fieldNames a) (fieldNames b);
    Quantified _ _ body -> fieldNames body
  };
  declarationNames :: DataDecl -> Set String;
  declarationNames declaration = S.insert compareString (D.datatypeName declaration)
    (S.unions compareString (concatMap (\constructor -> map fieldNames (D.constructorFields constructor))
      (D.datatypeConstructors declaration)));
  proofNames :: XComputation -> Set String;
  proofNames proof = case proof of {
    XBottom ty -> typeNames ty;
    XInner body -> proofNames body;
    XOuter _ body -> proofNames body;
    XThen a b -> S.union compareString (proofNames a) (proofNames b);
    _ -> S.empty
  };
  termNames :: XTerm -> Set String;
  termNames source = let { join = S.unions compareString } in case source of {
    XAbs _ annotation body -> join [typeNames annotation, termNames body];
    XApp a b -> join [termNames a, termNames b];
    XTypeAbs _ bound body -> join [typeNames bound, termNames body];
    XInstantiationSpine _ rows -> join (concatMap (\((,,) constructor _ value) ->
      [S.singleton constructor,termNames value]) rows);
    XTypeApp body proof -> join [termNames body, proofNames proof];
    XLet _ rhs body -> join [termNames rhs, termNames body];
    XLetRec definitions body -> join ((:) (termNames body)
      (concatMap (\((,,) _ annotation rhs) -> [typeNames annotation, termNames rhs]) definitions));
    XPrimitive _ arguments -> join (map typeNames arguments);
    XConstructor _ arguments -> join (map typeNames arguments);
    XCase subject result alternatives -> join ((:) (termNames subject) ((:) (typeNames result)
      (map (\(XAlternative _ body) -> termNames body) alternatives)));
    XWithData ds body -> join ((:) (termNames body) (map declarationNames ds));
    _ -> S.empty
  };
  checkedTypeNames :: ExportLayout -> Checked.CheckedTerm -> [] String;
  checkedTypeNames layout checked = S.toList (S.unions compareString
    [termNames (Checked.term checked), typeNames (Checked.typeOf checked),
     S.unions compareString (map (\((,,) _ _ ty) -> typeNames ty) (exports layout)),
     S.unions compareString (map declarationNames (append D.builtinDeclarations (declarations layout))),
     S.fromList compareString (M.keys D.primitiveKinds)]);
  libraryTypeNames :: ExportLayout -> Checked.LinkedSpine -> Either String ([] String);
  libraryTypeNames layout linked = mapEither (checkedTypeNames layout) (libraryTerm layout linked);
  crateFamilyPlans cs ds = Codegen.familyPlans cs (LLVM.entryFamilies ds);
  crateExhaustiveness ds = Codegen.familyExhaustiveness (LLVM.entryFamilies ds);
  generateWithTags :: Map String ((,) Int Int) -> Checked.CheckedTerm -> Either String ((,) String ([] String));
  generateWithTags cs checked = let {
    -- Whole-program strict-wrapper erasure changes constructor representation.
    -- Independently compiled libraries and roots preserve one boxed ABI.
    ds = fst (checkedParts checked);
    plans = crateFamilyPlans cs ds;
    families = crateExhaustiveness ds;
    optimized = Optimize.optimizeChecked (X.erase (Checked.term checked))
  } in Codegen.generatePreparedProgramWithFamilies families False S.empty cs plans optimized;
  chunks :: [] String -> [] String;
  chunks = foldr (\line rest -> (:) line ((:) "\n" rest)) [];
  -- The generic object ABI assigns user constructor tags by their resolved,
  -- crate-qualified name. Adding another crate cannot renumber a producer.
  -- The modulus keeps both the accumulator and tagged immediates within the
  -- signed native Int range. Check collisions across the whole linked closure.
  crateConstructorTags :: [] DataDecl -> Either String (Map String ((,) Int Int));
  crateConstructorTags ds = do {
    D.validateDeclarations ds;
    let { builtin = builtinConstructorTags;
          user = filter (\c -> not (M.member compareString (D.constructorName c) builtin))
            (concatMap LLVM.dataConstructors ds);
          hash text i state = if i == stringLength text then state else
            let { next = remInt (state * 257 + stringCodeAt text i + 1) 140737488355213 }
            in seq next (hash text (i + 1) next);
          row c = LLVM.constructorEntry (M.size builtin + hash (D.constructorName c) 0 1) c;
          rows = map row user;
          distinct = IS.fromList (map (\entry -> fst (snd entry)) rows) };
    ensure (IS.size distinct == length rows) "native crate constructor tag collision";
    Right (M.union compareString builtin (M.fromList compareString rows))
  };
  crateSymbol layout = "mlf_crate_" ++ identity layout;
  exportProduct :: ExportLayout -> Map String ((,) XName XType) -> Either String XTerm;
  exportProduct layout bindings = do {
    actual <- traverseEither (\((,) slot ((,,) key _ expected)) ->
      case M.lookup compareString key bindings of {
        Nothing -> Left ("missing native crate export " ++ key);
        Just ((,) name ty) -> do {
          ensure (T.alphaEq ty expected) ("native crate export type mismatch: " ++ key);
          Right ((,,) slot name ty)
        }
      }) (zip (range 0 (length (exports layout) - 1)) (exports layout));
    case wrapProduct actual of { Product body _ _ -> Right body }
  };
  exportProductType :: ExportLayout -> XType;
  exportProductType layout = case envelope layout of { Product _ ty _ -> ty };
  -- The factory returns the same balanced pair product built by exportProduct.
  -- Follow only this slot's path; unused sibling fields remain lazy.
  projectExport :: ExportLayout -> String -> Int -> XTerm -> Either String ((,) Int XTerm);
  projectExport layout key serial source = case exportRows layout of {
    ExportRows rows byKey byDecl -> do {
      d <- maybe (Left ("missing native crate projection " ++ key)) Right (M.lookup compareString key byKey);
      slot <- maybe (Left "native crate export slot missing") Right (IM.lookup (V.toInt d) byDecl);
      let { ty = case snd (V.at rows slot) of { (,,) _ _ t -> t };
            path size i = if size <= 1 then [] else let { middle = size / 2 } in
              if i < middle then (:) 0 (path middle i) else (:) 1 (path (size - middle) (i - middle));
            project next term branches = case branches of {
              [] -> (,) next term;
              (:) side rest -> let {
                name = XName next "nativeExportField";
                fields = if side == 0 then [Just name,Nothing] else [Nothing,Just name];
                deeper = project (next + 1) (XVarTerm name) rest
              } in (,) (fst deeper) (XCase term ty [XAlternative (XConstructorPattern "(,)" fields) (snd deeper)])
            }
          };
      Right (project serial source ((:) 1 (path (V.count rows) (V.toInt slot))))
    }
  };
  checkedParts checked = case Checked.term checked of {
    XWithData ds body -> (,) ds body;
    body -> (,) [] body
  };
  crateHeader :: [] String;
  crateHeader = ["; Generated from checked xMLF using the boxed crate object ABI.",
    "source_filename = \"emlf-native-crate\"", ""];
  -- Independently compiled bodies must not reinterpret an open nominal type
  -- when another crate adds a datatype with that name.
  data ClosedCrate = ClosedCrate ExportLayout Checked.CheckedTerm ([] String);
  closeCrateTypes :: ExportLayout -> Checked.CheckedTerm -> Either String ClosedCrate;
  closeCrateTypes layout checked = let {
    names = checkedTypeNames layout checked;
    declared = S.fromList compareString (append (M.keys D.primitiveKinds)
      (map D.datatypeName (append D.builtinDeclarations (declarations layout))))
  } in case find (\name -> not (S.member compareString name declared)) names of {
    Nothing -> Right (ClosedCrate layout checked names);
    Just name -> Left ("native crate uses an undeclared nominal type: " ++ name)
  };
  closedCrateTypes :: ExportLayout -> Checked.CheckedTerm -> Either String ();
  closedCrateTypes layout checked = mapEither (\_ -> ()) (closeCrateTypes layout checked);
  emitCrateLibrary :: ExportLayout -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateLibrary layout checked = do {
    closed <- closeCrateTypes layout checked;
    emitClosedCrateLibrary closed
  };
  matchPair2 :: IR.CoreExpr -> Maybe ((,) IR.CoreExpr IR.CoreExpr);
  matchPair2 term =
    case term of {
      IR.CApp (IR.CApp (IR.CCon "(,)") a) b -> Just ((,) a b);
      _ -> Nothing
    };
  unwrapFactoryWrapper :: IR.CoreExpr -> Either String IR.CoreExpr;
  unwrapFactoryWrapper term = case term of {
    IR.CLet name _ rhs body ->
      case matchPair2 body of {
        Just ((,) (IR.CCon "()") (IR.CVar used)) ->
          if Optimize.eqName name used then Right rhs
          else Left "native crate factory wrapper mismatch";
        _ -> Left "native crate lost its factory product wrapper"
      };
    _ ->
      case matchPair2 term of {
        Just ((,) (IR.CCon "()") rhs) -> Right rhs;
        _ -> Left "native crate lost its factory product wrapper"
      }
  };
  stripOuterAbs :: Int -> IR.CoreExpr -> Either String ((,) ([] XName) IR.CoreExpr);
  stripOuterAbs count term =
    if count <= 0 then Right ((,) [] term)
    else case term of {
      IR.CLam binder _ body -> do {
        (,) rest core <- stripOuterAbs (count - 1) body;
        Right ((,) ((:) binder rest) core)
      };
      _ -> Left "native crate lost an outer import binder"
    };
  globalsType :: Int -> Int -> String;
  globalsType importCount exportCount =
    "{ ptr, [" ++ showInt importCount ++ " x ptr], [" ++ showInt exportCount ++ " x ptr] }";
  importSlotExpr :: String -> Int -> Int -> Int -> String;
  importSlotExpr prefix importCount exportCount index =
    "getelementptr inbounds (" ++ globalsType importCount exportCount ++ ", ptr @" ++ prefix ++
    "_globals, i32 0, i32 1, i64 " ++ showInt index ++ ")";
  maxErasedNameId :: IR.CoreExpr -> Int;
  maxErasedNameId root = let {
    patMax acc pat = case pat of {
      XConstructorPattern _ fields -> foldlStrict (\m opt -> case opt of {
        Nothing -> m; Just n -> max m (Optimize.nameId n)
      }) acc fields;
      XDefaultPattern (Just n) -> max acc (Optimize.nameId n);
      XDefaultPattern Nothing -> acc
    };
    go acc todo = case todo of {
      [] -> acc;
      (:) term rest -> case term of {
        IR.CVar n -> let { next = max acc (Optimize.nameId n) } in seq next (go next rest);
        IR.CLam n _ body -> let { next = max acc (Optimize.nameId n) } in seq next (go next ((:) body rest));
        IR.CApp f arg -> go acc ((:) f ((:) arg rest));
        IR.CLet n _ rhs body -> let { next = max acc (Optimize.nameId n) } in seq next (go next ((:) rhs ((:) body rest)));
        IR.CLetRec defs body -> let {
          next = foldlStrict (\m ((,,) n _ _) -> max m (Optimize.nameId n)) acc defs;
          more = foldlStrict (\xs ((,,) _ _ rhs) -> (:) rhs xs) ((:) body rest) defs
        } in seq next (go next more);
        IR.CJoin _ j params rhs body -> let {
          next = foldlStrict (\m ((,) _ p) -> max m (Optimize.nameId p)) (max acc (Optimize.nameId j)) params
        } in seq next (go next ((:) rhs ((:) body rest)));
        IR.CJoinRec _ defs body -> let {
          next = foldlStrict (\m ((,,) j params _) ->
            foldlStrict (\k ((,) _ p) -> max k (Optimize.nameId p)) (max m (Optimize.nameId j)) params) acc defs;
          more = foldlStrict (\xs ((,,) _ _ rhs) -> (:) rhs xs) ((:) body rest) defs
        } in seq next (go next more);
        IR.CJump j args -> let { next = max acc (Optimize.nameId j) } in seq next (go next (append args rest));
        IR.CCase scrutinee mb _ arms -> let {
          a0 = case mb of { Nothing -> acc; Just n -> max acc (Optimize.nameId n) };
          next = foldlStrict (\m (IR.CoreAlt p _) -> patMax m p) a0 arms;
          more = foldlStrict (\xs (IR.CoreAlt _ b) -> (:) b xs) ((:) scrutinee rest) arms
        } in seq next (go next more);
        _ -> go acc rest
      }
    }
  } in go 0 [root];
  data SpineFrame
    = FrameLet XName IR.RuntimeRep IR.CoreExpr
    | FrameLetRec ([] ((,,) XName IR.RuntimeRep IR.CoreExpr));
  unwindSpine :: [] SpineFrame -> IR.CoreExpr -> (,) ([] SpineFrame) IR.CoreExpr;
  unwindSpine frames term = case term of {
    IR.CLet n rep rhs body -> unwindSpine ((:) (FrameLet n rep rhs) frames) body;
    IR.CLetRec defs body -> unwindSpine ((:) (FrameLetRec defs) frames) body;
    _ -> (,) frames term
  };
  rewrapSpine :: [] SpineFrame -> IR.CoreExpr -> IR.CoreExpr;
  rewrapSpine frames core = foldlStrict (\body frame -> case frame of {
    FrameLet n rep rhs -> IR.CLet n rep rhs body;
    FrameLetRec defs -> IR.CLetRec defs body
  }) core frames;
  liftProductTree :: Int -> Int -> Int -> [] ((,) XName IR.CoreExpr) -> [] ((,) Int XName) -> IR.CoreExpr ->
    Maybe ((,,,) Int ([] ((,) XName IR.CoreExpr)) ([] ((,) Int XName)) IR.CoreExpr);
  liftProductTree next slotStart count lifted slots tree =
    if count <= 0 then Just ((,,,) next lifted slots tree)
    else if count == 1 then case tree of {
      IR.CVar v -> Just ((,,,) next lifted ((:) ((,) slotStart v) slots) tree);
      IR.CLam _ _ _ -> let {
        freshName = XName next ("direct_export_" ++ showInt slotStart);
        nextId = next + 1
      } in seq nextId (Just ((,,,) nextId ((:) ((,) freshName tree) lifted)
        ((:) ((,) slotStart freshName) slots) (IR.CVar freshName)));
      _ -> Just ((,,,) next lifted slots tree)
    } else case matchPair2 tree of {
      Just ((,) left right) -> let {
        middle = count / 2
      } in do {
        (,,,) next1 lifted1 slots1 left' <- liftProductTree next slotStart middle lifted slots left;
        (,,,) next2 lifted2 slots2 right' <- liftProductTree next1 (slotStart + middle) (count - middle) lifted1 slots1 right;
        Just ((,,,) next2 lifted2 slots2 (IR.CApp (IR.CApp (IR.CCon "(,)") left') right'))
      };
      Nothing -> Nothing
    };
  liftLogicalProduct :: Int -> Int -> IR.CoreExpr -> (,,,) Int ([] ((,) XName IR.CoreExpr)) IR.CoreExpr ([] ((,) Int XName));
  liftLogicalProduct startId logicalCount expr = case unwindSpine [] expr of {
    (,) frames core -> case matchPair2 core of {
      Just ((,) (IR.CCon "()") tree) ->
        case liftProductTree startId 0 logicalCount [] [] tree of {
          Nothing -> (,,,) startId [] expr [];
          Just ((,,,) nextOut liftedRev slotsRev tree') -> let {
            pairCore = IR.CApp (IR.CApp (IR.CCon "(,)") (IR.CCon "()")) tree'
          } in if null frames then (,,,) nextOut liftedRev pairCore (reverse slotsRev)
          else let {
            withLifted = foldlStrict (\rest ((,) n rhs) -> IR.CLet n IR.RepPtr rhs rest) pairCore liftedRev
          } in (,,,) nextOut [] (rewrapSpine frames withLifted) (reverse slotsRev)
        };
      _ -> (,,,) startId [] expr []
    }
  };
  replaceFrameLet :: XName -> (IR.CoreExpr -> (,) IR.CoreExpr ([] ((,) Int XName))) ->
    [] SpineFrame -> [] SpineFrame -> Maybe ((,) ([] SpineFrame) ([] ((,) Int XName)));
  replaceFrameLet target transform seen pending = case pending of {
    [] -> Nothing;
    (:) frame rest -> case frame of {
      FrameLet n rep rhs -> if Optimize.eqName n target then
        case transform rhs of {
          (,) rhs' slots -> Just ((,) (append (reverse seen) ((:) (FrameLet n rep rhs') rest)) slots)
        }
        else replaceFrameLet target transform ((:) frame seen) rest;
      _ -> replaceFrameLet target transform ((:) frame seen) rest
    }
  };
  liftExportLeaves :: Int -> Bool -> IR.CoreExpr -> (,) IR.CoreExpr ([] ((,) Int XName));
  liftExportLeaves logicalCount hasOuterFactory body =
    if logicalCount <= 0 then (,) body [] else let {
      startId = maxErasedNameId body + 1;
      applyLogical expr = case liftLogicalProduct startId logicalCount expr of {
        (,,,) _ liftedRev expr' slots ->
          (,) (foldlStrict (\rest ((,) n rhs) -> IR.CLet n IR.RepPtr rhs rest) expr' liftedRev) slots
      }
    } in if not hasOuterFactory then applyLogical body else case unwindSpine [] body of {
      (,) outerFrames outerCore -> case matchPair2 outerCore of {
        Just ((,) (IR.CCon "()") inner) -> case inner of {
          IR.CVar factoryName -> case replaceFrameLet factoryName applyLogical [] outerFrames of {
            Nothing -> (,) body [];
            Just ((,) frames' slots) -> (,) (rewrapSpine frames' outerCore) slots
          };
          _ -> case liftLogicalProduct startId logicalCount inner of {
            (,,,) _ liftedRev inner' slots -> let {
              wrappedOuter = IR.CApp (IR.CApp (IR.CCon "(,)") (IR.CCon "()")) inner';
              withLifted = foldlStrict (\rest ((,) n rhs) -> IR.CLet n IR.RepPtr rhs rest) wrappedOuter liftedRev
            } in (,) (rewrapSpine outerFrames withLifted) slots
          }
        };
        _ -> (,) body []
      }
    };
  -- The certificate keeps the checked body, its layout and its actual census together.
  emitClosedCrateLibrary :: ClosedCrate -> Either String ([] String);
  emitClosedCrateLibrary = emitClosedCrateLibraryWithImports 0;
  emitClosedCrateLibraryWithImports :: Int -> ClosedCrate -> Either String ([] String);
  emitClosedCrateLibraryWithImports importCount closed =
    mapEither (\((,,) output _ _) -> output)
      (emitClosedCrateLibraryWithDirect importCount 0 False IM.empty closed);
  -- Build validated M2 CodegenFacts (frontend ConstructorFieldFacts SSOT,
  -- post-Optimize exact strict wrapperIds, and remapped ScalarHint side-table)
  -- with zero "$strict$" string-prefix heuristics.
  finishLibraryCodegenFacts :: CF.ConstructorFieldFacts ->
                               IntMap ((,) String ([] Bool)) ->
                               IntMap SH.ScalarHint ->
                               IntMap String ->
                               [] ((,) Int XName) ->
                               IntMap Int ->
                               WW.CodegenFacts;
  finishLibraryCodegenFacts ctorFacts rawLocalWrappers rawHints importKeys liveIndexed origins =
    let {
      importWrappers =
        foldlStrict
          (\acc ((,) impSlot name) ->
             case IM.lookup impSlot importKeys of {
               Nothing -> acc;
               Just key ->
                 case CF.lookupWrapper ctorFacts key of {
                   Nothing -> acc;
                   Just entry ->
                     let { next = IM.insert (Optimize.nameId name) entry acc } in seq next next
                 }
             })
          IM.empty
          liveIndexed;
      localWrappers = CF.remapWrapperIds origins rawLocalWrappers;
      allWrappers = IM.union importWrappers localWrappers;
      remappedHints = SH.remapHints origins rawHints
    } in seq ctorFacts (seq allWrappers (seq remappedHints (WW.CodegenFacts ctorFacts allWrappers remappedHints)));

  buildLibraryCodegenFacts :: Map String ((,) Int Int) ->
                              [] DataDecl ->
                              XTerm ->
                              [] ((,,) String ([] Bool) String) ->
                              [] ((,,) String String String) ->
                              IntMap String ->
                              [] ((,) Int XName) ->
                              [] ((,) String Int) ->
                              IntMap Int ->
                              WW.CodegenFacts;
  buildLibraryCodegenFacts tags ds checkedTerm strictRows newtypeRows importKeys liveIndexed localKeyIds origins =
    let {
      ctorFacts = CF.fromDeclarations ds tags strictRows newtypeRows;
      rawLocalWrappers = CF.resolveWrapperIds ctorFacts localKeyIds;
      rawHints = SH.extractCheckedHints ds checkedTerm
    } in finishLibraryCodegenFacts ctorFacts rawLocalWrappers rawHints importKeys liveIndexed origins;

  emitClosedCrateLibraryWithDirect :: Int -> Int -> Bool -> IntMap Build.DirectWorker -> ClosedCrate ->
    Either String ((,,) ([] String) ([] Codegen.DirectWorkerExport) (Set String));
  emitClosedCrateLibraryWithDirect importCount logicalExportCount hasOuterFactory directByImport closed =
    emitClosedCrateLibraryWithDirectAndFacts [] [] IM.empty []
      importCount logicalExportCount hasOuterFactory directByImport closed;

  emitClosedCrateLibraryWithDirectAndFacts ::
    [] ((,,) String ([] Bool) String) ->
    [] ((,,) String String String) ->
    IntMap String ->
    [] ((,) String Int) ->
    Int -> Int -> Bool -> IntMap Build.DirectWorker -> ClosedCrate ->
    Either String ((,,) ([] String) ([] Codegen.DirectWorkerExport) (Set String));
  emitClosedCrateLibraryWithDirectAndFacts strictRows newtypeRows importKeys localKeyIds
    importCount logicalExportCount hasOuterFactory directByImport (ClosedCrate layout checked names) = do {
    case layout of {
      ExportLayout _ _ _ Nothing -> Right ();
      ExportLayout _ _ _ (Just known) -> ensure
        (eqList eqString (S.toList known) names)
        "native crate type-name census differs from actual checked code"
    };
    let { ds = fst (checkedParts checked) };
    -- Check the declared producer layout against the actual checked wrapper.
    ensure (eqList eqString (map D.prettyDeclaration (declarations layout)) (map D.prettyDeclaration ds))
      "native crate producer declaration layout mismatch";
    tags <- crateConstructorTags ds;
    case envelope layout of { Product _ ty paths -> do {
      ensure (T.alphaEq ty (Checked.typeOf checked)) "native crate export product type mismatch";
      let { prefix = crateSymbol layout;
            exportCount = length paths;
            checkedTerm = Checked.term checked;
            ctorFacts = CF.fromDeclarations ds tags strictRows newtypeRows;
            rawLocalWrappers = CF.resolveWrapperIds ctorFacts localKeyIds;
            trackedIds = IM.keysSet rawLocalWrappers;
            optPair =
              seq ctorFacts
                (seq rawLocalWrappers
                   (seq trackedIds
                      (Optimize.optimizeCheckedWithTrackedOrigins trackedIds (X.erase checkedTerm))));
            optimized = fst optPair;
            origins = snd optPair };
      unwrapped <- if importCount <= 0 then Right optimized else unwrapFactoryWrapper optimized;
      (,) importNames rawBody <- stripOuterAbs importCount unwrapped;
      let { lifted = liftExportLeaves logicalExportCount hasOuterFactory rawBody;
            body = fst lifted;
            exportSlots = snd lifted;
            effectivePaths = if importCount <= 0 then paths else [(,) 0 []];
            live = if importCount <= 0 then S.empty else Optimize.free body;
            indexed = zip (range 0 (importCount - 1)) importNames;
            liveIndexed = filter (\((,) _ name) -> S.member Optimize.compareName name live) indexed;
            staticMap = IM.fromList (map (\((,) i name) ->
              (,) (Optimize.nameId name) (importSlotExpr prefix importCount exportCount i)) liveIndexed);
            directMap = IM.fromList (mapMaybe (\((,) i name) -> case IM.lookup i directByImport of {
              Nothing -> Nothing;
              Just dw -> Just ((,) (Optimize.nameId name) dw)
            }) liveIndexed);
            static = Build.staticBindingsWithDirect staticMap IM.empty directMap IM.empty;
            plans = crateFamilyPlans tags ds;
            families = crateExhaustiveness ds;
            codegenFacts =
              finishLibraryCodegenFacts ctorFacts rawLocalWrappers IM.empty
                importKeys liveIndexed origins };
      (,,,) entry llvm exportedDirect usedDirect <-
        Codegen.generatePreparedProgramWithDirectFamiliesFacts codegenFacts static families prefix exportSlots False S.empty tags plans body;
      Right ((,,) (chunks (concat [crateHeader, llvm, [LLVM.abiDeclaration, LLVM.rootsDeclaration],
        libraryAdapter prefix importCount exportCount (map fst liveIndexed) entry effectivePaths]))
        exportedDirect usedDirect)
    } }
  };
  crateParameters selected term ty = case selected of {
    [] -> Right ((,) [] ty);
    (:) ((,) layout key) rest -> case exportRows layout of {
      ExportRows rows byKey byDecl -> case M.lookup compareString key byKey of {
        Nothing -> Left ("native crate does not export " ++ key);
        Just d -> case IM.lookup (V.toInt d) byDecl of {
          Nothing -> Left "native crate export slot missing";
          Just slot -> case (,,) (snd (V.at rows slot)) term ty of {
            (,,) ((,,) _ hint expected) (XAbs binder annotation body) (XArrow parameter result) -> do {
              ensure (eqString (X.nameHint binder) hint && T.alphaEq expected annotation && T.alphaEq expected parameter)
                ("native crate import wrapper type or name mismatch: " ++ key);
              (,) later answer <- crateParameters rest body result;
              Right ((,) ((:) ((,) (crateSymbol layout) (V.toInt slot)) later) answer)
            };
            _ -> Left "native crate root lost its checked import arrow"
          }
        }
      }
    }
  };
  emitCrateProgram :: [] ((,) ExportLayout String) -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateProgram = emitCrateRoot (\_ -> Right ());
  emitCrateExecutable :: [] ((,) ExportLayout String) -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateExecutable = emitCrateRoot T.checkExecutableType;
  emitCrateExecutableWithFactories :: [] ((,,) ExportLayout String Int) -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateExecutableWithFactories selected =
    emitCrateExecutableWithDirectFallbacks selected [] M.empty;
  emitCrateExecutableWithDirectFallbacks :: [] ((,,) ExportLayout String Int) ->
    [] ((,) String Int) -> Map String ([] ((,) Int Int)) -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateExecutableWithDirectFallbacks = emitCrateRootWithDirectFallbacks T.checkExecutableType;
  emitCrateExecutableWithDirectFallbacksAndFacts ::
    [] ((,,) String ([] Bool) String) ->
    [] ((,,) String String String) ->
    [] ((,) String Int) ->
    [] ((,,) ExportLayout String Int) ->
    [] ((,) String Int) -> Map String ([] ((,) Int Int)) -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateExecutableWithDirectFallbacksAndFacts strictRows newtypeRows localKeyIds =
    emitCrateExecutableWithDirectWorkersAndFacts strictRows newtypeRows localKeyIds IM.empty;
  emitCrateExecutableWithDirectWorkersAndFacts ::
    [] ((,,) String ([] Bool) String) ->
    [] ((,,) String String String) ->
    [] ((,) String Int) ->
    IntMap Build.DirectWorker ->
    [] ((,,) ExportLayout String Int) ->
    [] ((,) String Int) -> Map String ([] ((,) Int Int)) -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateExecutableWithDirectWorkersAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers selected fallbackStubs factoryFallbacks =
    emitCrateExecutableWithDirectCprFallbacksAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers selected fallbackStubs [] factoryFallbacks;
  emitCrateExecutableWithDirectCprFallbacksAndFacts ::
    [] ((,,) String ([] Bool) String) ->
    [] ((,,) String String String) ->
    [] ((,) String Int) ->
    IntMap Build.DirectWorker ->
    [] ((,,) ExportLayout String Int) ->
    [] ((,) String Int) ->
    [] ((,,,) Int String Int Build.DirectCprReturn) ->
    Map String ([] ((,) Int Int)) -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateExecutableWithDirectCprFallbacksAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers =
    emitCrateRootWithDirectFallbacksAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers T.checkExecutableType;
  emitCrateRoot :: (XType -> Either String ()) -> [] ((,) ExportLayout String) -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateRoot validate selected = emitCrateRootWithFactories validate (map (\((,) layout key) -> (,,) layout key 0) selected);
  emitCrateRootWithFactories :: (XType -> Either String ()) -> [] ((,,) ExportLayout String Int) -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateRootWithFactories validate selected = emitCrateRootWithDirectFallbacks validate selected [] M.empty;
  emitCrateRootWithDirectFallbacks :: (XType -> Either String ()) -> [] ((,,) ExportLayout String Int) ->
    [] ((,) String Int) -> Map String ([] ((,) Int Int)) -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateRootWithDirectFallbacks validate selected fallbackStubs factoryFallbacks =
    emitCrateRootWithDirectFallbacksAndFacts [] [] [] IM.empty validate selected fallbackStubs [] factoryFallbacks;
  -- Only route a root-executable local binding through static direct workers
  -- when every occurrence is a saturated application. Unsaturated uses need
  -- normal closure capture, which staticExcluded intentionally omits.
  saturatedDirectOnly :: IntMap Build.DirectWorker -> IR.CoreExpr -> IntMap Build.DirectWorker;
  saturatedDirectOnly initial root =
    if IM.null initial then IM.empty
    else let {
      dropVar m n = IM.delete (Optimize.nameId n) m;
      go m work = case work of {
        [] -> m;
        (:) expr rest -> if IM.null m then IM.empty else case expr of {
          IR.CVar n -> go (dropVar m n) rest;
          IR.CApp _ _ -> case Optimize.applications expr of {
            (,) (IR.CVar n) args -> case IM.lookup (Optimize.nameId n) m of {
              Just dw ->
                if length args == Build.directWorkerArity dw
                then go m (append args rest)
                else go (dropVar m n) (append args rest);
              Nothing -> go m (append args rest)
            };
            (,) head args -> go m ((:) head (append args rest))
          };
          IR.CLam _ _ b -> go m ((:) b rest);
          IR.CLet _ _ rhs b -> go m ((:) rhs ((:) b rest));
          IR.CLetRec defs b -> go m (foldr (\((,,) _ _ rhs) acc -> (:) rhs acc) ((:) b rest) defs);
          IR.CJoin _ _ _ rhs b -> go m ((:) rhs ((:) b rest));
          IR.CJoinRec _ defs b -> go m (foldr (\((,,) _ _ rhs) acc -> (:) rhs acc) ((:) b rest) defs);
          IR.CJump _ args -> go m (append args rest);
          IR.CCase s _ _ alts -> go m ((:) s (foldr (\(IR.CoreAlt _ b) acc -> (:) b acc) rest alts));
          _ -> go m rest
        }
      }
    } in go initial [root];
  emitCrateRootWithDirectFallbacksAndFacts ::
    [] ((,,) String ([] Bool) String) ->
    [] ((,,) String String String) ->
    [] ((,) String Int) ->
    IntMap Build.DirectWorker ->
    (XType -> Either String ()) -> [] ((,,) ExportLayout String Int) ->
    [] ((,) String Int) ->
    [] ((,,,) Int String Int Build.DirectCprReturn) ->
    Map String ([] ((,) Int Int)) -> Checked.CheckedTerm -> Either String ([] String);
  emitCrateRootWithDirectFallbacksAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers validate selected fallbackStubs cprFallbackStubs factoryFallbacks checked = do {
    let { plain = map (\((,,) layout key _) -> (,) layout key) selected;
          arities = map (\((,,) _ _ arity) -> arity) selected;
          parts = checkedParts checked; ds = fst parts; body = snd parts;
          layouts = M.fromList compareString (map (\entry -> (,) (identity (fst entry)) (fst entry)) plain);
          declarationsByName = M.fromList compareString (map (\d -> (,) (D.datatypeName d) (D.prettyDeclaration d)) ds);
          agrees d = case M.lookup compareString (D.datatypeName d) declarationsByName of {
            Nothing -> False; Just actual -> eqString actual (D.prettyDeclaration d)
          } };
    ensure (length plain == S.size (S.fromList compareString (map snd plain)))
      "duplicate native crate import";
    ensure (all (\layout -> all agrees (declarations layout)) (M.elems layouts))
      "native crate dependency datatype layout mismatch";
    tags <- crateConstructorTags ds;
    (,) imports result <- crateParameters plain body (Checked.typeOf checked);
    validate result;
    let { checkedTerm = Checked.term checked;
          ctorFacts = CF.fromDeclarations ds tags strictRows newtypeRows;
          rawLocalWrappers = CF.resolveWrapperIds ctorFacts localKeyIds;
          trackedIds = IS.union (IM.keysSet rawLocalWrappers) (IM.keysSet rawDirectWorkers);
          optPair =
            seq ctorFacts
              (seq rawLocalWrappers
                 (seq trackedIds
                    (Optimize.optimizeCheckedWithTrackedOrigins trackedIds (X.erase checkedTerm))));
          optimized = fst optPair;
          origins = snd optPair;
          directMap =
            if IM.null rawDirectWorkers then IM.empty
            else foldlStrict (\acc ((,) newId origId) ->
              case IM.lookup origId rawDirectWorkers of {
                Nothing -> acc;
                Just dw -> let { next = IM.insert newId dw acc } in seq next next
              }) IM.empty (IM.toList origins);
          plans = crateFamilyPlans tags ds;
          families = crateExhaustiveness ds;
          codegenFacts =
            finishLibraryCodegenFacts ctorFacts rawLocalWrappers IM.empty
              IM.empty [] origins };
    if all (\arity -> arity == 0) arities then do {
      let { safeDirect = saturatedDirectOnly directMap optimized;
            static = Build.staticBindingsWithDirect IM.empty IM.empty safeDirect IM.empty };
      generated <- Codegen.generatePreparedProgramWithStaticFamiliesFacts codegenFacts static families False S.empty tags plans optimized;
      Right (chunks (concat [crateHeader, snd generated,
        rootAdapter (map crateSymbol (M.elems layouts)) [] [] [] (fst generated) imports (LLVM.ioType result)]))
    } else do {
      (,) binders stripped <- stripOuterAbs (length plain) optimized;
      let { rows = zip binders (zip imports arities);
            split = partition (\((,) _ ((,) _ arity)) -> arity == 0) rows;
            zeroRows = fst split;
            factoryRows = snd split;
            zeroImports = map (\((,) _ ((,) imp _)) -> imp) zeroRows;
            getSymbols = S.toList (S.fromList compareString (map fst zeroImports));
            initSymbols = S.toList (S.fromList compareString (map (\((,) _ ((,) ((,) sym _) _)) -> sym) factoryRows));
            factoryMap = IM.fromList (map (\((,) binder ((,) ((,) sym _) arity)) ->
              (,) (Optimize.nameId binder) ((,) sym arity)) factoryRows);
            fallbackMap = IM.fromList (mapMaybe (\((,) binder ((,) ((,) sym _) _)) ->
              case M.lookup compareString sym factoryFallbacks of {
                Nothing -> Nothing;
                Just pairs -> if null pairs then Nothing else Just ((,) (Optimize.nameId binder) pairs)
              }) factoryRows);
            finalTerm = IR.mkLam (map (\n -> (,) n IR.RepPtr) (map fst zeroRows)) stripped;
            safeDirect = saturatedDirectOnly directMap finalTerm;
            static = Build.staticBindingsWithDirect IM.empty factoryMap safeDirect fallbackMap };
      generated <- Codegen.generatePreparedProgramWithStaticFamiliesFacts codegenFacts static families False S.empty tags plans finalTerm;
      Right (chunks (concat [crateHeader, snd generated,
        rootAdapter getSymbols initSymbols fallbackStubs cprFallbackStubs (fst generated) zeroImports (LLVM.ioType result)]))
    }
  };
  libraryAdapter :: String -> Int -> Int -> [] Int -> String -> [] ((,) Int ([] Int)) -> [] String;
  libraryAdapter prefix importCount exportCount liveSlots entry paths = let {
    gTy = globalsType importCount exportCount;
    startCheck = if importCount <= 0 then []
      else ["  %bad = icmp eq ptr %imports, null",
            "  br i1 %bad, label %cycle, label %register",
            "register:"];
    copyImport i =
      ["  %imp.src." ++ showInt i ++ " = getelementptr ptr, ptr %imports, i64 " ++ showInt i,
       "  %imp.val." ++ showInt i ++ " = load ptr, ptr %imp.src." ++ showInt i ++ ", align 8",
       "  %imp.dst." ++ showInt i ++ " = getelementptr inbounds " ++ gTy ++ ", ptr @" ++ prefix ++
         "_globals, i32 0, i32 1, i64 " ++ showInt i,
       "  store ptr %imp.val." ++ showInt i ++ ", ptr %imp.dst." ++ showInt i ++ ", align 8"];
    getterEntry = if importCount <= 0
      then ["  %initialized = call ptr @" ++ prefix ++ "_init(ptr null)",
            "  %valid = icmp ult i64 %index, " ++ showInt exportCount,
            "  br i1 %valid, label %read, label %invalid"]
      else ["  %state = load i32, ptr @" ++ prefix ++ "_state, align 4",
            "  %ready = icmp eq i32 %state, 2",
            "  br i1 %ready, label %bounds, label %invalid",
            "bounds:",
            "  %valid = icmp ult i64 %index, " ++ showInt exportCount,
            "  br i1 %valid, label %read, label %invalid"]
  } in concat [
      ["@" ++ prefix ++ "_globals = private global " ++ gTy ++ " zeroinitializer, align 16",
       "@" ++ prefix ++ "_state = private global i32 0, align 4",
       "declare void @llvm.trap()",
       "define ptr @" ++ prefix ++ "_init(ptr %imports) {", "entry:",
       "  %state = load i32, ptr @" ++ prefix ++ "_state, align 4",
       "  switch i32 %state, label %cycle [ i32 0, label %start i32 2, label %done ]",
       "cycle:", "  call void @llvm.trap()", "  unreachable", "start:"],
      startCheck,
      ["  store i32 1, ptr @" ++ prefix ++ "_state, align 4",
       LLVM.abiCall,
       "  %globals.end = getelementptr " ++ gTy ++ ", ptr @" ++ prefix ++ "_globals, i64 1",
       "  call void @mlf_register_roots(ptr @" ++ prefix ++ "_globals, ptr %globals.end)"],
      concatMap copyImport liveSlots,
      ["  %root = call ptr " ++ entry ++ "(ptr null, ptr null)",
       "  %root.slot = getelementptr inbounds " ++ gTy ++ ", ptr @" ++ prefix ++ "_globals, i32 0, i32 0",
       "  store ptr %root, ptr %root.slot, align 8"],
      concatMap (slotCode prefix gTy) paths,
      ["  store i32 2, ptr @" ++ prefix ++ "_state, align 4",
       "  br label %done",
       "done:",
       "  %out.slot = getelementptr inbounds " ++ gTy ++ ", ptr @" ++ prefix ++ "_globals, i32 0, i32 0",
       "  %out = load ptr, ptr %out.slot, align 8",
       "  ret ptr %out", "}",
       "define ptr @" ++ prefix ++ "_get(i64 %index) {", "entry:"],
      getterEntry,
      ["invalid:", "  call void @llvm.trap()", "  unreachable", "read:",
       "  %slot = getelementptr inbounds " ++ gTy ++ ", ptr @" ++ prefix ++ "_globals, i32 0, i32 2, i64 %index",
       "  %value = load ptr, ptr %slot, align 8", "  ret ptr %value", "}"]
    ];
  slotCode :: String -> String -> (,) Int ([] Int) -> [] String;
  slotCode prefix gTy ((,) slot path) = let {
    local = "%export" ++ showInt slot;
    steps = zipWith (\depth branch ->
      "  " ++ local ++ "_" ++ showInt depth ++ " = call ptr @mlf_field(ptr " ++
      (if depth == 0 then "%root" else local ++ "_" ++ showInt (depth - 1)) ++ ", i64 " ++ showInt branch ++ ")")
      (range 0 (length path - 1)) path;
    value = if null path then "%root" else local ++ "_" ++ showInt (length path - 1)
  } in append steps ["  " ++ local ++ "_slot = getelementptr inbounds " ++ gTy ++ ", ptr @" ++ prefix ++
      "_globals, i32 0, i32 2, i64 " ++ showInt slot,
      "  store ptr " ++ value ++ ", ptr " ++ local ++ "_slot, align 8"];
  fallbackApplyStep :: Bool -> String -> Int -> [] String -> (,) String ([] String);
  fallbackApplyStep allowTail fn regIdx args = let {
    prefix = if allowTail then "tail call ptr " else "call ptr "
  } in case args of {
    [] -> (,) fn [];
    [a0] -> let { out = "%r" ++ showInt regIdx } in
      (,) out ["  " ++ out ++ " = " ++ prefix ++ "@mlf_apply1(ptr " ++ fn ++ ", ptr " ++ a0 ++ ")"];
    [a0, a1] -> let { out = "%r" ++ showInt regIdx } in
      (,) out ["  " ++ out ++ " = " ++ prefix ++ "@mlf_apply2(ptr " ++ fn ++ ", ptr " ++ a0 ++ ", ptr " ++ a1 ++ ")"];
    [a0, a1, a2] -> let { out = "%r" ++ showInt regIdx } in
      (,) out ["  " ++ out ++ " = " ++ prefix ++ "@mlf_apply3(ptr " ++ fn ++ ", ptr " ++ a0 ++ ", ptr " ++ a1 ++ ", ptr " ++ a2 ++ ")"];
    [a0, a1, a2, a3] -> let { out = "%r" ++ showInt regIdx } in
      (,) out ["  " ++ out ++ " = " ++ prefix ++ "@mlf_apply4(ptr " ++ fn ++ ", ptr " ++ a0 ++ ", ptr " ++ a1 ++ ", ptr " ++ a2 ++ ", ptr " ++ a3 ++ ")"];
    _ -> let {
      first = fallbackApplyStep False fn regIdx (take 4 args);
      rest = fallbackApplyStep allowTail (fst first) (regIdx + 1) (drop 4 args)
    } in (,) (fst rest) (append (snd first) (snd rest))
  };
  fallbackStubCode :: Int -> (,) String Int -> [] String;
  fallbackStubCode idx ((,) sym arity) = let {
    paramRegs = map (\i -> "%p" ++ showInt i) (range 0 (arity - 1));
    formals = intercalate ", " (map (\r -> "ptr " ++ r) paramRegs);
    applied = fallbackApplyStep True "%fn" 0 paramRegs
  } in concat [
    ["define ptr " ++ sym ++ "(" ++ formals ++ ") {",
     "entry:",
     "  %fb.slot = getelementptr ptr, ptr @mlf_direct_fallback, i64 " ++ showInt idx,
     "  %fn = load ptr, ptr %fb.slot, align 8"],
    snd applied,
    ["  ret ptr " ++ fst applied, "}"]
  ];
  cprFallbackStubCode :: (,,,) Int String Int Build.DirectCprReturn -> [] String;
  cprFallbackStubCode ((,,,) idx sym arity dcpr) = let {
    paramRegs = map (\i -> "%p" ++ showInt i) (range 0 (arity - 1));
    formals = intercalate ", " (map (\r -> "ptr " ++ r) paramRegs);
    applied = fallbackApplyStep False "%fn" 0 paramRegs;
    retTy = Build.directCprLlvmType dcpr;
    unpack = case dcpr of {
      Build.DirectCprProd2 _ _ ->
        ["  %f0 = load ptr, ptr %val, align 8",
         "  %f1p = getelementptr inbounds i8, ptr %val, i64 8",
         "  %f1 = load ptr, ptr %f1p, align 8",
         "  %agg0 = insertvalue { ptr, ptr } poison, ptr %f0, 0",
         "  %agg1 = insertvalue { ptr, ptr } %agg0, ptr %f1, 1",
         "  ret { ptr, ptr } %agg1"];
      Build.DirectCprSum1 _ _ _ _ _ _ ->
        ["  %bits = ptrtoint ptr %val to i64",
         "  %low = and i64 %bits, 7",
         "  %is.null = icmp eq i64 %low, 4",
         "  br i1 %is.null, label %nullary, label %boxed",
         "nullary:",
         "  %ntag = lshr i64 %bits, 3",
         "  %nagg0 = insertvalue { i64, ptr } poison, i64 %ntag, 0",
         "  %nagg1 = insertvalue { i64, ptr } %nagg0, ptr null, 1",
         "  ret { i64, ptr } %nagg1",
         "boxed:",
         "  %hdrp = getelementptr inbounds i8, ptr %val, i64 -8",
         "  %hdr = load i64, ptr %hdrp, align 8",
         "  %btag = lshr i64 %hdr, 16",
         "  %bf0 = load ptr, ptr %val, align 8",
         "  %bagg0 = insertvalue { i64, ptr } poison, i64 %btag, 0",
         "  %bagg1 = insertvalue { i64, ptr } %bagg0, ptr %bf0, 1",
         "  ret { i64, ptr } %bagg1"]
    }
  } in concat [
    ["define " ++ retTy ++ " " ++ sym ++ "(" ++ formals ++ ") {",
     "entry:",
     "  %fb.slot = getelementptr ptr, ptr @mlf_direct_fallback, i64 " ++ showInt idx,
     "  %fn = load ptr, ptr %fb.slot, align 8"],
    snd applied,
    ["  %val = call ptr @mlf_force(ptr " ++ fst applied ++ ")"],
    unpack,
    ["}"]
  ];
  rootAdapter :: [] String -> [] String -> [] ((,) String Int) -> [] ((,,,) Int String Int Build.DirectCprReturn) -> String -> [] ((,) String Int) -> Bool -> [] String;
  rootAdapter getSymbols initSymbols fallbackStubs cprFallbackStubs entry imports executeIO = let {
    fbCount = length fallbackStubs;
    fbGlobals = if fbCount == 0 then [] else
      [LLVM.rootsDeclaration,
       "@mlf_direct_fallback = private global [" ++ showInt fbCount ++ " x ptr] zeroinitializer, align 8"];
    fbRegister = if fbCount == 0 then [] else
      ["  %fb.end = getelementptr [" ++ showInt fbCount ++ " x ptr], ptr @mlf_direct_fallback, i64 1",
       "  call void @mlf_register_roots(ptr @mlf_direct_fallback, ptr %fb.end)"];
    fbDefs = append (concat (zipWith fallbackStubCode (range 0 (fbCount - 1)) fallbackStubs))
      (concatMap cprFallbackStubCode cprFallbackStubs)
  } in
    concat [[LLVM.abiDeclaration], fbGlobals,
      map (\prefix -> "declare ptr @" ++ prefix ++ "_get(i64)") getSymbols,
      map (\prefix -> "declare ptr @" ++ prefix ++ "_init(ptr)") initSymbols,
      fbDefs,
      ["define ptr @mlf_entry() {", "entry:",
       LLVM.abiCall],
      fbRegister,
      ["  %wrapper = call ptr " ++ entry ++ "(ptr null, ptr null)"],
      concat (zipWith (\index ((,) prefix slot) ->
        ["  %import" ++ showInt index ++ " = call ptr @" ++ prefix ++ "_get(i64 " ++ showInt slot ++ ")",
         "  %apply" ++ showInt index ++ " = call ptr @mlf_application(ptr " ++
         (if index == 0 then "%wrapper" else "%apply" ++ showInt (index - 1)) ++
         ", ptr %import" ++ showInt index ++ ")"]) (range 0 (length imports - 1)) imports),
      ["  %result = call ptr @mlf_force(ptr " ++
         (if null imports then "%wrapper" else "%apply" ++ showInt (length imports - 1)) ++ ")",
       "  ret ptr %result", "}", "define i32 @main(i32 %argc, ptr %argv) {", "entry:",
       "  call void @mlf_set_args(i32 %argc, ptr %argv)", "  %root = call ptr @mlf_entry()",
       "  %status = call i32 @mlf_run(ptr %root, i64 " ++ (if executeIO then "1" else "0") ++ ")",
       "  ret i32 %status", "}"]];
}
