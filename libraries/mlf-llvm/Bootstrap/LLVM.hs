-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.LLVM (emitLLVM, emitLLVMIO, emitLLVMChunks, emitLLVMIOChunks, ioType, dataConstructors, constructorEntry, entryConstructors, entryFamilies, emitEntry, emitEntryChunks, emitCheckedChunks, entryCode, runtimeAbi, abiDeclaration, abiCall, rootsDeclaration, PreparedEntry, prepareChecked, prepareCheckedProfiled, emitPreparedChunks, preparedKey, checkedInputKey, crateInputKey, canonicalErasedKey) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Host as Host;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Set as Set;
  import qualified Bootstrap.Data as D;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.X.Checked as Checked;
  import qualified Bootstrap.X.Syntax as X;
  import qualified Bootstrap.LLVM.Codegen as Codegen;
  import qualified Bootstrap.LLVM.ConstructorFacts as CF;
  import qualified Bootstrap.LLVM.Optimize as Optimize;
  import qualified Bootstrap.LLVM.ScalarHint as ScalarHint;
  import qualified Bootstrap.LLVM.StrictWrappers as Wrappers;
  import qualified Bootstrap.LLVM.WorkerWrapper as WW;
  emitLLVM :: XTerm -> Either String String;
  emitLLVM term = emitEntry False term;
  emitLLVMIO :: XTerm -> Either String String;
  emitLLVMIO term = emitEntry True term;
  emitLLVMChunks :: XTerm -> Either String ([] String);
  emitLLVMChunks term = emitEntryChunks False term;
  emitLLVMIOChunks :: XTerm -> Either String ([] String);
  emitLLVMIOChunks term = emitEntryChunks True term;
  ioType :: XType -> Bool;
  ioType ty =
    case ty of {
      XForall variable bound body -> ioType body;
      XCon name ((:) argument []) -> eqString name "IO";
      _ -> False
    };
  dataConstructors :: DataDecl -> [] ConstructorDecl;
  dataConstructors declaration =
    case declaration of {
      DataDecl name parameters constructors -> constructors;
      DataDeclK name parameters constructors -> constructors
    };
  constructorEntry :: Int -> ConstructorDecl -> (,) String ((,) Int Int);
  constructorEntry index (ConstructorDecl name fields) = (,) name ((,) index (L.length fields));
  emitEntry :: Bool -> XTerm -> Either String String;
  emitEntry requireIO term = L.mapEither L.concatStrings (emitEntryChunks requireIO term);
  -- Keep the module as output chunks for the executable driver. Streaming these
  -- through IO bounds temporary String copies and permits runtime collection.
  emitEntryChunks :: Bool -> XTerm -> Either String ([] String);
  emitEntryChunks requireIO term =
    case Checked.check term of {
      Left error -> Left ("LLVM target verification failed: " ++ error);
      Right checked -> emitCheckedChunks requireIO checked
    };
  -- Only an opaque successful check can enter this path. Raw xMLF entry points
  -- above always check, including terms deserialized from outside the compiler.
  emitCheckedChunks :: Bool -> Checked.CheckedTerm -> Either String ([] String);
  emitCheckedChunks requireIO checked =
    do {
      prepared <- prepareChecked requireIO checked;
      emitPreparedChunks prepared
    };
  -- The constructor remains private: a cached emission query can only prepare
  -- runtime code from an independently checked term, and cannot replace its
  -- erased program while retaining the successful check.
  data PreparedEntry = PreparedEntry Bool (Map String ((,) Int Int)) ([] ([] String)) WW.CodegenFacts XErased;
  -- Diagnostic demand, deliberately absent from ordinary emission. Forcing
  -- Right/PreparedEntry alone would charge lazy optimization to LLVM output.
  demandName (XName identity hint) = seq identity (seq (stringLength hint) ());
  demandList force values = case values of {
    [] -> ();
    (:) value rest -> seq (force value) (demandList force rest)
  };
  demandPattern pattern = case pattern of {
    XConstructorPattern name names -> seq (stringLength name)
      (demandList (\optional -> case optional of { Nothing -> (); Just n -> demandName n }) names);
    XDefaultPattern name -> case name of { Nothing -> (); Just n -> demandName n }
  };
  demandErased term = case term of {
    XEVar name -> demandName name;
    XEAbs name body -> seq (demandName name) (demandErased body);
    XEApp function argument -> seq (demandErased function) (demandErased argument);
    XELet name value body -> seq (demandName name) (seq (demandErased value) (demandErased body));
    XELetRec definitions body -> seq (demandList (\((,) name value) ->
      seq (demandName name) (demandErased value)) definitions) (demandErased body);
    XEInt value -> seq value ();
    XEDouble value -> seq value ();
    XEBool value -> seq value ();
    XEString value -> seq (stringLength value) ();
    XEPrimitive value -> seq value ();
    XEEvidenceHole value -> seq value ();
    XEConstructor value -> seq (stringLength value) ();
    XECase subject alternatives -> seq (demandErased subject)
      (demandList (\(XErasedAlternative pattern body) ->
        seq (demandPattern pattern) (demandErased body)) alternatives)
  };
  demandScalarHint :: ScalarHint.ScalarHint -> ();
  demandScalarHint hint =
    case hint of {
      ScalarHint.HintInt -> ();
      ScalarHint.HintBool -> ();
      ScalarHint.HintDouble -> ();
      ScalarHint.HintImmCtor -> ();
      ScalarHint.HintSingleProd ctor arity -> seq (stringLength ctor) (seq arity ())
    };
  demandHintMap :: IntMap ScalarHint.ScalarHint -> ();
  demandHintMap hints =
    IM.foldlWithKey (\acc k v -> seq acc (seq k (demandScalarHint v))) () hints;
  demandPrepared (PreparedEntry execute constructors families facts term) = seq execute
    (seq (demandList (\((,) name ((,) tag arity)) ->
      seq (stringLength name) (seq tag (seq arity ()))) (M.toList constructors))
      (seq (demandList (demandList stringLength) families)
        (seq (WW.cgfConstructorFacts facts)
          (seq (WW.cgfStrictWrappers facts)
            (seq (demandHintMap (WW.cgfScalarHints facts)) (demandErased term))))));
  prepareCheckedProfiled profile requireIO checked =
    Host.phaseValue profile "optimize_ms" (Host.phaseEither demandPrepared)
      (prepareChecked requireIO checked);
  entryConstructors declarations =
    let {
      -- Boundary v3 reserves tags 0..68 for the runtime constructors.
      -- Checked Prelude declarations can precede an entry module's constructors.
      builtins = L.concatMap dataConstructors D.builtinDeclarations;
      builtinNames = L.map D.constructorName builtins;
      users = L.filter (\c -> L.not (L.elem eqString (D.constructorName c) builtinNames))
                (L.concatMap dataConstructors declarations);
      all = L.append builtins users
    } in
    M.fromList compareString
      (L.zipWith constructorEntry (L.range 0 (L.length all - 1)) all);
  -- Keep whole declarations together. A builtin constructor also named by a
  -- user declaration makes both families ineligible for representation proofs.
  entryFamilies declarations = let {
    names d = L.map D.constructorName (dataConstructors d);
    builtins = L.map names D.builtinDeclarations;
    users = L.map names declarations;
    overlaps = Set.intersection compareString (Set.fromList compareString (L.concat builtins))
      (Set.fromList compareString (L.concat users))
  } in L.filter (\group -> L.not (L.any (\name -> Set.member compareString name overlaps) group))
    (L.append builtins users);
  prepareChecked :: Bool -> Checked.CheckedTerm -> Either String PreparedEntry;
  prepareChecked requireIO checked =
    let {
      term = Checked.term checked
    } in
    let {
      ty = Checked.typeOf checked
    } in
    if (requireIO && L.not (ioType ty))
    then Left "program must have type IO a to run"
    else let {
           declarations =
             case term of {
               XWithData ds body -> ds;
               _ -> []
             }
         } in
         let {
           constructors = entryConstructors declarations;
           rawHints = ScalarHint.extractCheckedHints declarations term;
           erased = X.erase term
         } in
         seq declarations
           (seq (demandHintMap rawHints)
              (seq (demandErased erased)
                 (let {
                    optPair = Optimize.optimizeCheckedWithTrackedOrigins (IM.keysSet rawHints) erased;
                    optimized = L.fst optPair;
                    origins = L.snd optPair;
                    remappedHints = ScalarHint.remapHints origins rawHints;
                    codegenFacts = WW.CodegenFacts CF.emptyFacts IM.empty remappedHints;
                    lowered = Optimize.compactStaticRecursion (Wrappers.optimize declarations constructors optimized)
                  } in
                  seq (demandHintMap remappedHints)
                    (Right (PreparedEntry (ioType ty) constructors (entryFamilies declarations) codegenFacts lowered)))));
  emitPreparedChunks :: PreparedEntry -> Either String ([] String);
  emitPreparedChunks (PreparedEntry executeIO constructors families codegenFacts lowered) =
    let { plans = Codegen.familyPlans constructors families;
          exhaustiveness = Codegen.familyExhaustiveness families } in
    case Codegen.generatePreparedProgramWithFamiliesFacts codegenFacts exhaustiveness True Set.empty constructors plans lowered of {
      Left error -> Left error;
      Right ((,) entry code) ->
        let {
          header =
            (:) "; Generated from independently checked xMLF."
              ((:) "source_filename = \"emlf\"" ((:) "" []))
        } in
        let {
          output = L.append header (L.append code (entryCode entry executeIO))
        } in
        Right (L.foldr (\line rest -> (:) line ((:) "\n" rest)) [] output)
    };
  runtimePack fields =
    L.concatMapString (\field -> (showInt (stringLength field) ++ (":" ++ field))) fields;
  runtimeBool :: Bool -> String;
  runtimeBool value = if value then "true" else "false";
  runtimeName (XName identity _) = showInt identity;
  runtimeOptionalName name =
    case name of {
      Nothing -> "none";
      Just n -> runtimePack ((:) "some" ((:) (runtimeName n) []))
    };
  runtimePattern pattern =
    case pattern of {
      XConstructorPattern constructor names ->
        runtimePack
          ((:) "constructor"
             ((:) constructor ((:) (runtimePack (L.map runtimeOptionalName names)) [])));
      XDefaultPattern name -> runtimePack ((:) "default" ((:) (runtimeOptionalName name) []))
    };
  -- Retain lengths beside a tree of fields. Flattening only once avoids copying
  -- the entire remaining crate at each nested let, while preserving the exact
  -- scalar-length framing used by existing query keys.
  data RuntimeKey = RuntimeText String | RuntimeFields Int ([] RuntimeKey);
  runtimeKeyLength key =
    case key of {
      RuntimeText text -> stringLength text;
      RuntimeFields size _ -> size
    };
  runtimeKeyFields fields =
    let {
      size =
        L.foldl
          (\total field ->
             let {
               length = runtimeKeyLength field
             } in
             (((total + stringLength (showInt length)) + 1) + length))
          0
          fields
    } in
    seq size (RuntimeFields size fields);
  runtimeKeyChunks :: RuntimeKey -> [] String -> [] String;
  runtimeKeyChunks key tail =
    case key of {
      RuntimeText text -> (:) text tail;
      RuntimeFields _ fields ->
        L.foldr
          (\field rest ->
             (:) (showInt (runtimeKeyLength field) ++ ":") (runtimeKeyChunks field rest))
          tail
          fields
    };
  runtimeErasedEncoding :: XErased -> RuntimeKey;
  runtimeErasedEncoding term =
    runtimeKeyFields
      (case term of {
         XEVar n -> (:) (RuntimeText "variable") ((:) (RuntimeText (runtimeName n)) []);
         XEAbs n body ->
           (:) (RuntimeText "lambda")
             ((:) (RuntimeText (runtimeName n)) ((:) (runtimeErasedEncoding body) []));
         XEApp f a ->
           (:) (RuntimeText "application")
             ((:) (runtimeErasedEncoding f) ((:) (runtimeErasedEncoding a) []));
         XELet n rhs body ->
           (:) (RuntimeText "let")
             ((:) (RuntimeText (runtimeName n))
                ((:) (runtimeErasedEncoding rhs) ((:) (runtimeErasedEncoding body) [])));
         XELetRec definitions body ->
           (:) (RuntimeText "recursive")
             ((:)
                (runtimeKeyFields
                   (L.map
                      (\((,) n rhs) ->
                         runtimeKeyFields
                           ((:) (RuntimeText (runtimeName n))
                              ((:) (runtimeErasedEncoding rhs) [])))
                      definitions))
                ((:) (runtimeErasedEncoding body) []));
         XEInt n -> (:) (RuntimeText "integer") ((:) (RuntimeText (showInt n)) []);
         XEDouble n ->
           (:) (RuntimeText "double") ((:) (RuntimeText (showInt (doubleToBits n))) []);
         XEBool b -> (:) (RuntimeText "boolean") ((:) (RuntimeText (runtimeBool b)) []);
         XEString text -> (:) (RuntimeText "string") ((:) (RuntimeText text) []);
         XEPrimitive p ->
           (:) (RuntimeText "primitive") ((:) (RuntimeText (P.primitiveName p)) []);
         XEConstructor c -> (:) (RuntimeText "constructor") ((:) (RuntimeText c) []);
         XEEvidenceHole n -> (:) (RuntimeText "hole") ((:) (RuntimeText (showInt n)) []);
         XECase subject branches ->
           (:) (RuntimeText "case")
             ((:) (runtimeErasedEncoding subject)
                ((:)
                   (runtimeKeyFields
                      (L.map
                         (\(XErasedAlternative pattern body) ->
                            runtimeKeyFields
                              ((:) (RuntimeText (runtimePattern pattern))
                                 ((:) (runtimeErasedEncoding body) [])))
                         branches))
                   []))
       });
  runtimeErased :: XErased -> String;
  runtimeErased term = L.concatStrings (runtimeKeyChunks (runtimeErasedEncoding term) []);
  canonicalErasedKey expression =
    case Optimize.runFresh (Optimize.copy M.empty expression) 0 of {
      (,) normalized _ -> runtimeErased normalized
    };
  constructorKey constructors =
    runtimePack
      (L.map
         (\((,) name ((,) tag arity)) ->
            runtimePack ((:) name ((:) (showInt tag) ((:) (showInt arity) []))))
         (M.toList constructors));
  erasedHasWriteSTArray :: XErased -> Bool;
  erasedHasWriteSTArray root =
    let {
      go work =
        case work of {
          [] -> False;
          (:) expr rest ->
            case expr of {
              XEPrimitive PWriteSTArray -> True;
              XEAbs _ body -> go ((:) body rest);
              XEApp f a -> go ((:) f ((:) a rest));
              XELet _ rhs body -> go ((:) rhs ((:) body rest));
              XELetRec defs body ->
                go (L.foldr (\((,) _ rhs) w -> (:) rhs w) ((:) body rest) defs);
              XECase scrut alts ->
                go ((:) scrut (L.foldr (\(XErasedAlternative _ b) w -> (:) b w) rest alts));
              _ -> go rest
            }
        }
    } in go ((:) root []);
  hintsHaveDouble :: IntMap ScalarHint.ScalarHint -> Bool;
  hintsHaveDouble hints =
    IM.foldlWithKey
      (\found _ h ->
         if found
         then True
         else case h of {
           ScalarHint.HintDouble -> True;
           _ -> False
         })
      False
      hints;
  needsHintInputKey :: XErased -> IntMap ScalarHint.ScalarHint -> Bool;
  needsHintInputKey erased hints =
    erasedHasWriteSTArray erased || hintsHaveDouble hints;
  checkedInputKey :: Bool -> Checked.CheckedTerm -> Either String String;
  checkedInputKey requireIO checked =
    if (requireIO && L.not (ioType (Checked.typeOf checked)))
    then Left "program must have type IO a to run"
    else let {
           term = Checked.term checked;
           declarations =
             case term of {
               XWithData ds _ -> ds;
               _ -> []
             };
           erased = X.erase term;
           rawHints = ScalarHint.extractCheckedHints declarations term;
           baseFields =
             (:) "MLF-CODEGEN-INPUT-COMPACT-4-RESULT-SUM-1-LAZY-PRODUCER-1-STRING-INDEX-1-READY-TOTAL-3-SEQ-DEMAND-1-CONCAT-LIST-1-ORDERED-DEMAND-1-READY-LET-1-BYTE-FILE-2-EXHAUSTIVE-CASE-1-MULTI-APPLY-3"
               ((:) runtimeAbi
                  ((:) (runtimeBool (ioType (Checked.typeOf checked)))
                     ((:) (constructorKey (entryConstructors declarations))
                        ((:) (runtimePack (L.map D.prettyDeclaration declarations)) []))))
         } in
         if L.not (needsHintInputKey erased rawHints)
         then Right (runtimePack (L.append baseFields ((:) (canonicalErasedKey erased) [])))
         else case Optimize.copyIntTracked False (IM.keysSet rawHints) IM.empty 0 IM.empty erased of {
           (,,) normalized _ canonOrigins ->
             let {
               canonHints = ScalarHint.remapHints canonOrigins rawHints
             } in
             Right
               (runtimePack
                  (L.append baseFields
                     ((:) (runtimeErased normalized) ((:) (scalarHintsKey canonHints) []))))
         };
  scalarHintTag :: ScalarHint.ScalarHint -> String;
  scalarHintTag hint =
    case hint of {
      ScalarHint.HintInt -> "i";
      ScalarHint.HintBool -> "b";
      ScalarHint.HintDouble -> "d";
      ScalarHint.HintImmCtor -> "c";
      ScalarHint.HintSingleProd ctor arity -> "p:" ++ ctor ++ ":" ++ showInt arity
    };
  scalarHintsKey :: IntMap ScalarHint.ScalarHint -> String;
  scalarHintsKey hints =
    runtimePack
      (L.map
         (\((,) nid hint) -> runtimePack ((:) (showInt nid) ((:) (scalarHintTag hint) [])))
         (IM.toList hints));
  preparedKey (PreparedEntry executeIO constructors families facts lowered) =
    let {
      hints = WW.cgfScalarHints facts
    } in
    case Optimize.copyIntTracked False (IM.keysSet hints) IM.empty 0 IM.empty lowered of {
      (,,) normalized _ canonOrigins ->
        let {
          canonHints = ScalarHint.remapHints canonOrigins hints
        } in
        runtimePack
          ((:) "MLF-CODEGEN-PREPARED-COMPACT-4-RESULT-SUM-1-LAZY-PRODUCER-1-STRING-INDEX-1-READY-TOTAL-3-SEQ-DEMAND-1-CONCAT-LIST-1-ORDERED-DEMAND-1-READY-LET-1-BYTE-FILE-2-EXHAUSTIVE-CASE-1-MULTI-APPLY-3"
             ((:) runtimeAbi
                ((:) (runtimeBool executeIO)
                   ((:) (constructorKey constructors) ((:) (runtimePack (L.map runtimePack families))
                      ((:) (scalarHintsKey canonHints)
                         ((:) (runtimeErased normalized) [])))))))
    };
  -- A crate links all checked fragments, including declarations outside the
  -- entry's dependency closure. Their bodies are not inputs to its execution.
  -- This projection is used ONLY as a whole-program cache key. The checked
  -- term, optimizer, fresh-name allocation and cold LLVM output are unchanged.
  -- Keep the entire declaration spine and constructor ABI. Mask only bodies
  -- which no syntactic path from the entry can demand; branches and captures
  -- conservatively contribute all their free names.
  data EntryGroup = EntryLet XName XErased | EntryRec ([] ((,) XName XErased));
  entrySpine :: [] EntryGroup -> XErased -> (,) ([] EntryGroup) XErased;
  entrySpine groups expression =
    case expression of {
      XELet name rhs body -> entrySpine ((:) (EntryLet name rhs) groups) body;
      XELetRec bindings body -> entrySpine ((:) (EntryRec bindings) groups) body;
      _ -> (,) (L.reverse groups) expression
    };
  entryBindings :: EntryGroup -> [] ((,) XName XErased);
  entryBindings group =
    case group of {
      EntryLet name rhs -> (:) ((,) name rhs) [];
      EntryRec bindings -> bindings
    };
  entryReach :: Map XName XErased -> Set XName -> [] XName -> Set XName;
  entryReach definitions seen pending =
    case pending of {
      [] -> seen;
      (:) name rest ->
        if Set.member Optimize.compareName name seen
        then entryReach definitions seen rest
        else let {
               next = Set.insert Optimize.compareName name seen
             } in
             case M.lookup Optimize.compareName name definitions of {
               Nothing -> entryReach definitions next rest;
               Just rhs ->
                 entryReach definitions next (L.append (Set.toList (Optimize.free rhs)) rest)
             }
    };
  entryMask :: Set XName -> (,) XName XErased -> (,) XName XErased;
  entryMask live ((,) name rhs) =
    (,) name (if Set.member Optimize.compareName name live then rhs else XEInt 0);
  entryGroup :: Set XName -> EntryGroup -> XErased -> XErased;
  entryGroup live group body =
    case group of {
      EntryLet name rhs ->
        case entryMask live ((,) name rhs) of {
          (,) n value -> XELet n value body
        };
      EntryRec bindings -> XELetRec (L.map (entryMask live) bindings) body
    };
  entryRuntimeKeyWithHints :: IntMap ScalarHint.ScalarHint -> XErased -> (,) String (Maybe String);
  -- Freshen identities before constructing the dependency map, independently
  -- of their original allocation, then normalize again after masking so
  -- binder allocations inside an irrelevant body cannot move live identities.
  entryRuntimeKeyWithHints rawHints expression =
    case Optimize.copyIntTracked False (IM.keysSet rawHints) IM.empty 0 IM.empty expression of {
      (,,) unique _ origins1 ->
        let {
          hints1 = ScalarHint.remapHints origins1 rawHints
        } in
        case entrySpine [] unique of {
          (,) groups entry ->
            let {
              definitions = M.fromList Optimize.compareName (L.concatMap entryBindings groups);
              live = entryReach definitions Set.empty (Set.toList (Optimize.free entry));
              deadIds =
                IS.fromList
                  (L.map (\((,) n _) -> Optimize.nameId n)
                     (L.filter (\((,) n _) -> L.not (Set.member Optimize.compareName n live))
                        (L.concatMap entryBindings groups)));
              liveHints1 = IM.filterWithKey (\k _ -> L.not (IS.member k deadIds)) hints1;
              masked = L.foldr (entryGroup live) entry groups
            } in
            case Optimize.copyIntTracked False (IM.keysSet liveHints1) IM.empty 0 IM.empty masked of {
              (,,) normalized _ origins2 ->
                let {
                  canonHints = ScalarHint.remapHints origins2 liveHints1;
                  erasedKey = runtimeErased normalized
                } in
                if needsHintInputKey normalized canonHints
                then (,) erasedKey (Just (scalarHintsKey canonHints))
                else (,) erasedKey Nothing
            }
        }
    };
  crateInputKey :: Bool -> Checked.CheckedTerm -> Either String String;
  crateInputKey requireIO checked =
    if (requireIO && L.not (ioType (Checked.typeOf checked)))
    then Left "program must have type IO a to run"
    else let {
           term = Checked.term checked;
           declarations =
             case term of {
               XWithData ds _ -> ds;
               _ -> []
             };
           rawHints = ScalarHint.extractCheckedHints declarations term;
           keyPair = entryRuntimeKeyWithHints rawHints (X.erase term);
           baseFields =
             (:) "MLF-CODEGEN-CRATE-INPUT-COMPACT-4-RESULT-SUM-1-LAZY-PRODUCER-1-STRING-INDEX-1-READY-TOTAL-3-SEQ-DEMAND-1-CONCAT-LIST-1-ORDERED-DEMAND-1-READY-LET-1-BYTE-FILE-2-EXHAUSTIVE-CASE-1-MULTI-APPLY-3"
               ((:) runtimeAbi
                  ((:) (runtimeBool (ioType (Checked.typeOf checked)))
                     ((:) (constructorKey (entryConstructors declarations))
                        ((:) (runtimePack (L.map D.prettyDeclaration declarations))
                           ((:) (L.fst keyPair) [])))))
         } in
         case L.snd keyPair of {
           Nothing -> Right (runtimePack baseFields);
           Just hKey -> Right (runtimePack (L.append baseFields ((:) hKey [])))
         };
  -- One link symbol covers the complete value layout and primitive contract.
  -- Replace it whenever the boundary changes so old producers cannot link
  -- merely by requiring a subset of the current runtime's capabilities.
  runtimeAbi :: String;
  runtimeAbi = "mlf_require_runtime_v9_abi";
  abiDeclaration :: String;
  abiDeclaration = "declare void @" ++ runtimeAbi ++ "()";
  abiCall :: String;
  abiCall = "  call void @" ++ runtimeAbi ++ "()";
  rootsDeclaration :: String;
  rootsDeclaration = "declare void @mlf_register_roots(ptr, ptr)";
  entryCode :: String -> Bool -> [] String;
  entryCode entry executeIO =
    [abiDeclaration, "define ptr @mlf_entry() {", abiCall,
     "  %root = call ptr " ++ entry ++ "(ptr null, ptr null)", "  ret ptr %root", "}",
     "define i32 @main(i32 %argc, ptr %argv) {",
     "  call void @mlf_set_args(i32 %argc, ptr %argv)", "  %root = call ptr @mlf_entry()",
     "  %status = call i32 @mlf_run(ptr %root, i64 " ++ (if executeIO then "1" else "0") ++ ")",
     "  ret i32 %status", "}"]
}
