-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.UnfoldingArtifact
  (UnfKind(..), UnfParamKind(..), UnfoldingEntry(..), UnfoldingTable(..),
   BudgetConfig(..),
   mlfuFormatVersion, legacyUnfoldingWallBytes, maxStaticSatParams, defaultBudget, artifactBudget,
   bcMaxTemplateNodes, bcMaxNonRecNodes, bcMaxCrossCrateDepth,
   bcMaxAddedNodes, bcMaxSpecCap, bcMinSpecFloor,
   ueKey, ueKind, ueParamKind, ueErasedNodes, ueHasRecursion, ueDepth, ueTerm,
   utCrateId, utInterfaceDigest, utEntries,
   validDigest, erasedNodeCount, hasLetRecErased,
   rawTermRemainingSize, rawTermNodeCount, rawTermHasLetRec, rawTermFreeNames,
   admitTemplate, buildTable, assembleTable, validateNoTemplateCycle,
   encodeTable, decodeTable, decodeTableSelective, tableDigest, tableByteSize,
   decodeTableVerified, decodeTableBytesVerified, decodeTableBytesSelective) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.ArtifactStorage as Storage;
  import qualified Bootstrap.Bitstream as Bytes;
  import qualified Bootstrap.X.Syntax as X;
  import qualified Bootstrap.RuntimeIR as IR;

  -- Compact companion unfolding side-table (.mlfu) for Pillar 3 M3.
  -- Wire-identical to Bootstrap.LLVM.UnfoldingTable (MLF-UNFOLDING-TABLE-1),
  -- decoupled from .mlfci to preserve downstream typecheck cache hits, and
  -- authenticated fail-closed via SHA-256 on single-read raw bytes.
  mlfuFormatVersion :: String;
  mlfuFormatVersion = "MLF-UNFOLDING-TABLE-1";

  legacyUnfoldingWallBytes :: Int;
  legacyUnfoldingWallBytes = 524288;

  maxStaticSatParams :: Int;
  maxStaticSatParams = 2;

  data UnfKind
    = UnfForward Int IntSet
    | UnfSelector
    | UnfDictionary
    | UnfSmallPure Int
    | UnfRecursiveHof Int IntSet;

  data UnfParamKind = UnfPrimitiveParam | UnfFunctionParam;

  data UnfoldingEntry =
    UnfoldingEntry String UnfKind (Maybe UnfParamKind) Int Bool Int XTerm;

  data UnfoldingTable = UnfoldingTable String String ([] UnfoldingEntry);

  data BudgetConfig = BudgetConfig Int Int Int Int Int Int;

  defaultBudget :: BudgetConfig;
  defaultBudget = BudgetConfig 96 32 1 4096 64 8;

  -- Closed-term admission budget aligned with Bootstrap.NativeCrate's
  -- closeWithPool limits (smallPure <= 96, satHof <= 96/128, forward <= 200,
  -- dictionary <= 700) while preserving cross-crate depth <= 1 and identical
  -- MLF-UNFOLDING-TABLE-1 wire encoding.
  artifactBudget :: BudgetConfig;
  artifactBudget = BudgetConfig 700 96 1 4096 64 8;

  bcMaxTemplateNodes :: BudgetConfig -> Int;
  bcMaxTemplateNodes (BudgetConfig n _ _ _ _ _) = n;

  bcMaxNonRecNodes :: BudgetConfig -> Int;
  bcMaxNonRecNodes (BudgetConfig _ n _ _ _ _) = n;

  bcMaxCrossCrateDepth :: BudgetConfig -> Int;
  bcMaxCrossCrateDepth (BudgetConfig _ _ d _ _ _) = d;

  bcMaxAddedNodes :: BudgetConfig -> Int;
  bcMaxAddedNodes (BudgetConfig _ _ _ a _ _) = a;

  bcMaxSpecCap :: BudgetConfig -> Int;
  bcMaxSpecCap (BudgetConfig _ _ _ _ c _) = c;

  bcMinSpecFloor :: BudgetConfig -> Int;
  bcMinSpecFloor (BudgetConfig _ _ _ _ _ f) = f;

  ueKey :: UnfoldingEntry -> String;
  ueKey (UnfoldingEntry k _ _ _ _ _ _) = k;

  ueKind :: UnfoldingEntry -> UnfKind;
  ueKind (UnfoldingEntry _ kind _ _ _ _ _) = kind;

  ueParamKind :: UnfoldingEntry -> Maybe UnfParamKind;
  ueParamKind (UnfoldingEntry _ _ pk _ _ _ _) = pk;

  ueErasedNodes :: UnfoldingEntry -> Int;
  ueErasedNodes (UnfoldingEntry _ _ _ nodes _ _ _) = nodes;

  ueHasRecursion :: UnfoldingEntry -> Bool;
  ueHasRecursion (UnfoldingEntry _ _ _ _ hasRec _ _) = hasRec;

  ueDepth :: UnfoldingEntry -> Int;
  ueDepth (UnfoldingEntry _ _ _ _ _ depth _) = depth;

  ueTerm :: UnfoldingEntry -> XTerm;
  ueTerm (UnfoldingEntry _ _ _ _ _ _ term) = term;

  utCrateId :: UnfoldingTable -> String;
  utCrateId (UnfoldingTable cid _ _) = cid;

  utInterfaceDigest :: UnfoldingTable -> String;
  utInterfaceDigest (UnfoldingTable _ ifaceDigest _) = ifaceDigest;

  utEntries :: UnfoldingTable -> [] UnfoldingEntry;
  utEntries (UnfoldingTable _ _ entries) = entries;

  validDigestFrom :: String -> Int -> Bool;
  validDigestFrom value index =
    if index == stringLength value
    then True
    else let {
      code = stringCodeAt value index
    } in
    (((code >= 48) && (code <= 57)) || ((code >= 97) && (code <= 102))) &&
    validDigestFrom value (index + 1);

  validDigest :: String -> Bool;
  validDigest value = stringLength value == 64 && validDigestFrom value 0;

  erasedNodeCount :: Int -> IR.CoreExpr -> Maybe Int;
  erasedNodeCount limit expr =
    let { remNodes = IR.remainingSize limit expr } in
    if remNodes < 0 then Nothing else Just (limit - remNodes);

  hasLetRecErased :: IR.CoreExpr -> Bool;
  hasLetRecErased root =
    let {
      go work =
        case work of {
          [] -> False;
          (:) term rest ->
            case term of {
              IR.CLetRec _ _ -> True;
              IR.CLam _ _ b -> go ((:) b rest);
              IR.CApp f a -> go ((:) f ((:) a rest));
              IR.CLet _ _ r b -> go ((:) r ((:) b rest));
              IR.CJoin _ _ _ r b -> go ((:) r ((:) b rest));
              IR.CJoinRec _ defs b ->
                go ((:) b (L.foldr (\((,,) _ _ r) w -> (:) r w) rest defs));
              IR.CJump _ args -> go (L.append args rest);
              IR.CCase s _ _ alts ->
                go ((:) s (L.foldr (\(IR.CoreAlt _ b) w -> (:) b w) rest alts));
              IR.CVar _ -> go rest;
              IR.CInt _ -> go rest;
              IR.CDouble _ -> go rest;
              IR.CBool _ -> go rest;
              IR.CString _ -> go rest;
              IR.CPrim _ -> go rest;
              IR.CCon _ -> go rest;
              IR.CHole _ -> go rest
            }
        }
    } in go ((:) root []);

  -- Un-normalized XTerm accounting matching MLF-UNFOLDING-TABLE-1's pre-M2.5a
  -- erased AST semantics: preserves saturated PSeq application spines (6 nodes
  -- for `\x -> seq x 1`) and leading default-arm case scrutinees so stored
  -- XTerm templates remain bidirectionally wire-compatible and never drop free
  -- or recursive scrutinee references.
  rawTermRemainingSize :: Int -> XTerm -> Int;
  rawTermRemainingSize budget term =
    if budget <= 0
    then 0 - 1
    else let {
      rest = budget - 1;
      goList rem xs =
        case xs of {
          [] -> rem;
          (:) item more ->
            if rem < 0 then rem
            else goList (rawTermRemainingSize rem item) more
        }
    } in case term of {
      XVarTerm _ -> rest;
      XAbs _ _ b -> rawTermRemainingSize rest b;
      XApp f a -> rawTermRemainingSize (rawTermRemainingSize rest f) a;
      XTypeAbs _ _ b -> rawTermRemainingSize budget b;
      XProjection rows _ ->
        let { rem = budget - L.length rows - 1 } in
        if rem < 0 then 0 - 1 else rem;
      XTypeApp a _ -> rawTermRemainingSize budget a;
      XInstantiationSpine _ rows ->
        let {
          step rem ((,,) _ _ op) =
            if rem <= 0 then 0 - 1
            else rawTermRemainingSize (rem - 1) op
        } in L.foldlStrict step rest rows;
      XLet _ a b -> rawTermRemainingSize (rawTermRemainingSize rest a) b;
      XLetRec ds b ->
        goList (rawTermRemainingSize rest b) (L.map (\((,,) _ _ rhs) -> rhs) ds);
      XIntTerm _ -> rest;
      XDoubleTerm _ -> rest;
      XBoolTerm _ -> rest;
      XStringTerm _ -> rest;
      XPrimitive _ _ -> rest;
      XConstructor _ _ -> rest;
      XCase a _ alts ->
        goList (rawTermRemainingSize rest a) (L.map (\(XAlternative _ b) -> b) alts);
      XWithData _ b -> rawTermRemainingSize budget b
    };

  rawTermNodeCount :: Int -> XTerm -> Maybe Int;
  rawTermNodeCount limit term =
    let { remNodes = rawTermRemainingSize limit term } in
    if remNodes < 0 then Nothing else Just (limit - remNodes);

  rawTermHasLetRec :: XTerm -> Bool;
  rawTermHasLetRec root =
    let {
      go work =
        case work of {
          [] -> False;
          (:) term rest ->
            case term of {
              XLetRec _ _ -> True;
              XAbs _ _ b -> go ((:) b rest);
              XApp f a -> go ((:) f ((:) a rest));
              XTypeAbs _ _ b -> go ((:) b rest);
              XTypeApp a _ -> go ((:) a rest);
              XWithData _ b -> go ((:) b rest);
              XInstantiationSpine _ rows ->
                go (L.foldr (\((,,) _ _ op) w -> (:) op w) rest rows);
              XLet _ r b -> go ((:) r ((:) b rest));
              XCase s _ alts ->
                go ((:) s (L.foldr (\(XAlternative _ b) w -> (:) b w) rest alts));
              XProjection _ _ -> go rest;
              XVarTerm _ -> go rest;
              XIntTerm _ -> go rest;
              XDoubleTerm _ -> go rest;
              XBoolTerm _ -> go rest;
              XStringTerm _ -> go rest;
              XPrimitive _ _ -> go rest;
              XConstructor _ _ -> go rest
            }
        }
    } in go ((:) root []);

  rawTermFreeNames :: XTerm -> Set XName;
  rawTermFreeNames root =
    let {
      bindName bnd n = IS.insert (X.nameId n) bnd;
      bindNames bnd ns = L.foldlStrict bindName bnd ns;
      go bnd acc term =
        case term of {
          XVarTerm n ->
            if IS.member (X.nameId n) bnd then acc else S.insert X.compareName n acc;
          XAbs n _ b -> go (bindName bnd n) acc b;
          XApp f a -> go bnd (go bnd acc f) a;
          XTypeAbs _ _ b -> go bnd acc b;
          XTypeApp a _ -> go bnd acc a;
          XWithData _ b -> go bnd acc b;
          XProjection rows selected ->
            let { bnd' = bindNames bnd (L.map (\((,,) n _ _) -> n) rows) } in
            if IS.member (X.nameId selected) bnd' then acc else S.insert X.compareName selected acc;
          XInstantiationSpine n rows ->
            let {
              acc0 = if IS.member (X.nameId n) bnd then acc else S.insert X.compareName n acc
            } in L.foldlStrict (\a ((,,) _ _ op) -> go bnd a op) acc0 rows;
          XLet n rhs b -> go (bindName bnd n) (go bnd acc rhs) b;
          XLetRec defs b ->
            let {
              bnd' = bindNames bnd (L.map (\((,,) n _ _) -> n) defs);
              acc' = L.foldlStrict (\a ((,,) _ _ rhs) -> go bnd' a rhs) acc defs
            } in go bnd' acc' b;
          XCase s _ alts ->
            let {
              acc0 = go bnd acc s;
              step a (XAlternative pat body) =
                go (bindNames bnd (X.patternNames pat)) a body
            } in L.foldlStrict step acc0 alts;
          XIntTerm _ -> acc;
          XDoubleTerm _ -> acc;
          XBoolTerm _ -> acc;
          XStringTerm _ -> acc;
          XPrimitive _ _ -> acc;
          XConstructor _ _ -> acc
        }
    } in go IS.empty S.empty root;

  validUnfKind :: UnfKind -> Either String ();
  validUnfKind kind =
    case kind of {
      UnfForward arity mask ->
        if arity >= 1 && L.not (IS.null mask) && L.all (\i -> i >= 0 && i < arity) (IS.toList mask)
        then Right ()
        else Left "invalid UnfForward arity or mask";
      UnfSelector -> Right ();
      UnfDictionary -> Right ();
      UnfSmallPure arity ->
        if arity >= 1 then Right () else Left "invalid UnfSmallPure arity";
      UnfRecursiveHof minArity mask ->
        let { width = IS.size mask } in
        if minArity >= 2 && width >= 1 && width <= maxStaticSatParams &&
           L.all (\i -> i >= 0 && i < minArity) (IS.toList mask)
        then Right ()
        else Left "invalid UnfRecursiveHof arity or static parameter mask (must be 1..2 positions)"
    };

  maxDecodeDepth :: Int;
  maxDecodeDepth = 256;

  kindWithinDepth :: Int -> Kind -> Bool;
  kindWithinDepth depth k =
    depth > 0 &&
    case k of {
      Star -> True;
      KArrow a b -> kindWithinDepth (depth - 1) a && kindWithinDepth (depth - 1) b
    };

  typeWithinDepth :: Int -> XType -> Bool;
  typeWithinDepth depth ty =
    depth > 0 &&
    let { next = depth - 1 } in
    case ty of {
      XVar _ -> True;
      XBot -> True;
      XBotKind k -> kindWithinDepth next k;
      XArrow a b -> typeWithinDepth next a && typeWithinDepth next b;
      XCon _ ts -> L.all (typeWithinDepth next) ts;
      XApply f a -> typeWithinDepth next f && typeWithinDepth next a;
      XForall _ bnd body -> typeWithinDepth next bnd && typeWithinDepth next body
    };

  compWithinDepth :: Int -> XComputation -> Bool;
  compWithinDepth depth comp =
    depth > 0 &&
    let { next = depth - 1 } in
    case comp of {
      XRefl -> True;
      XBottom ty -> typeWithinDepth next ty;
      XHyp _ -> True;
      XInner c -> compWithinDepth next c;
      XOuter _ c -> compWithinDepth next c;
      XElim -> True;
      XIntro _ -> True;
      XIntroKind _ k -> kindWithinDepth next k;
      XThen a b -> compWithinDepth next a && compWithinDepth next b
    };

  fieldWithinDepth :: Int -> Field -> Bool;
  fieldWithinDepth depth field =
    depth > 0 &&
    let { next = depth - 1 } in
    case field of {
      Parameter _ -> True;
      Function a b -> fieldWithinDepth next a && fieldWithinDepth next b;
      Applied _ fs -> L.all (fieldWithinDepth next) fs;
      Application a b -> fieldWithinDepth next a && fieldWithinDepth next b;
      Quantified _ k b -> kindWithinDepth next k && fieldWithinDepth next b
    };

  dataDeclWithinDepth :: Int -> DataDecl -> Bool;
  dataDeclWithinDepth depth decl =
    depth > 0 &&
    let {
      next = depth - 1;
      ctorOk (ConstructorDecl _ fs) = L.all (fieldWithinDepth next) fs
    } in
    case decl of {
      DataDecl _ _ cs -> L.all ctorOk cs;
      DataDeclK _ ps cs ->
        L.all (\((,) _ k) -> kindWithinDepth next k) ps && L.all ctorOk cs
    };

  termWithinDepth :: Int -> XTerm -> Bool;
  termWithinDepth depth term =
    depth > 0 &&
    let { next = depth - 1 } in
    case term of {
      XVarTerm _ -> True;
      XAbs _ ty b -> typeWithinDepth next ty && termWithinDepth next b;
      XApp f a -> termWithinDepth next f && termWithinDepth next a;
      XTypeAbs _ bnd b -> typeWithinDepth next bnd && termWithinDepth next b;
      XProjection _ _ -> True;
      XInstantiationSpine _ rows -> L.all (\((,,) _ _ op) -> termWithinDepth next op) rows;
      XTypeApp b comp -> termWithinDepth next b && compWithinDepth next comp;
      XLet _ r b -> termWithinDepth next r && termWithinDepth next b;
      XLetRec defs b ->
        L.all (\((,,) _ ty r) -> typeWithinDepth next ty && termWithinDepth next r) defs &&
        termWithinDepth next b;
      XIntTerm _ -> True;
      XDoubleTerm _ -> True;
      XBoolTerm _ -> True;
      XStringTerm _ -> True;
      XPrimitive _ ts -> L.all (typeWithinDepth next) ts;
      XConstructor _ ts -> L.all (typeWithinDepth next) ts;
      XCase s ty alts ->
        termWithinDepth next s && typeWithinDepth next ty &&
        L.all (\(XAlternative _ b) -> termWithinDepth next b) alts;
      XWithData ds b -> L.all (dataDeclWithinDepth next) ds && termWithinDepth next b
    };

  admitTemplate :: BudgetConfig -> String -> UnfKind -> Maybe UnfParamKind ->
                   Int -> XTerm -> Either String UnfoldingEntry;
  admitTemplate budget key kind paramKind depth term =
    if stringLength key == 0
    then Left "empty unfolding template key"
    else if depth < 0 || depth > bcMaxCrossCrateDepth budget
         then Left ("unfolding template nesting depth exceeds budget: " ++ showInt depth)
         else if L.not (termWithinDepth maxDecodeDepth term)
              then Left ("unfolding template syntax nesting depth exceeds limit: " ++ key)
              else do {
                validUnfKind kind;
                let {
                  hasRec = rawTermHasLetRec term;
                  nodeLimit =
                    case kind of {
                      UnfSmallPure _ ->
                        if hasRec
                        then bcMaxTemplateNodes budget
                        else bcMaxNonRecNodes budget;
                      _ -> bcMaxTemplateNodes budget
                    }
                };
                case rawTermNodeCount nodeLimit term of {
                  Nothing -> Left ("unfolding template exceeds AST node budget (" ++ showInt nodeLimit ++ "): " ++ key);
                  Just nodes ->
                    Right (UnfoldingEntry key kind paramKind nodes hasRec depth term)
                }
              };

  compareEntryKey :: UnfoldingEntry -> UnfoldingEntry -> Int;
  compareEntryKey a b = compareString (ueKey a) (ueKey b);

  hasDuplicateKeys :: [] UnfoldingEntry -> Bool;
  hasDuplicateKeys sorted =
    case sorted of {
      [] -> False;
      (:) _ [] -> False;
      (:) a ((:) b rest) ->
        if eqString (ueKey a) (ueKey b)
        then True
        else hasDuplicateKeys ((:) b rest)
    };

  assembleTable :: String -> String -> [] UnfoldingEntry -> Either String UnfoldingTable;
  assembleTable crateId ifaceDigest entries =
    if stringLength crateId == 0
    then Left "empty crate id for .mlfu table"
    else if L.not (validDigest ifaceDigest)
         then Left "invalid .mlfci interface SHA-256 digest"
         else let { sorted = L.sortBy compareEntryKey entries } in
           if hasDuplicateKeys sorted
           then Left "duplicate unfolding template key in .mlfu table"
           else Right (UnfoldingTable crateId ifaceDigest sorted);

  buildTable :: BudgetConfig -> String -> String -> [] UnfoldingEntry -> Either String UnfoldingTable;
  buildTable budget crateId ifaceDigest entries =
    if stringLength crateId == 0
    then Left "empty crate id for .mlfu table"
    else if L.not (validDigest ifaceDigest)
         then Left "invalid .mlfci interface SHA-256 digest"
         else do {
           validated <-
             L.traverseEither
               (\e -> admitTemplate budget (ueKey e) (ueKind e) (ueParamKind e) (ueDepth e) (ueTerm e))
               entries;
           assembleTable crateId ifaceDigest validated
         };

  validateNoTemplateCycle :: Map String ([] String) -> Either String ();
  validateNoTemplateCycle deps =
    let {
      visit state node =
        case M.lookup compareString node state of {
          Just 2 -> Right state;
          Just 1 -> Left ("cyclic cross-crate unfolding template dependency detected: " ++ node);
          _ ->
            let {
              entering = M.insert compareString node 1 state;
              children = M.findWithDefault compareString [] node deps
            } in
            do {
              afterChildren <-
                L.foldEither (\st child -> visit st child) entering children;
              Right (M.insert compareString node 2 afterChildren)
            }
        }
    } in
    case L.foldEither (\st key -> visit st key) M.empty (M.keys deps) of {
      Left err -> Left err;
      Right _ -> Right ()
    };

  packFields :: [] String -> String;
  packFields = packStringFields;

  nextFrame :: String -> Int -> Int -> Either String ((,,) Int Int Int);
  nextFrame text pos limit =
    let {
      scanDigits idx acc =
        if idx >= limit
        then (,) idx acc
        else let { c = stringCodeAt text idx } in
          if c >= 48 && c <= 57
          then let { nextAcc = acc * 10 + (c - 48) } in seq nextAcc (scanDigits (idx + 1) nextAcc)
          else (,) idx acc
    } in
    case scanDigits pos 0 of {
      (,) endDigits len ->
        let { digitCount = endDigits - pos } in
        if digitCount <= 0 || digitCount > 9 || endDigits >= limit || stringCodeAt text endDigits /= 58
        then Left "malformed .mlfu frame length header"
        else if digitCount > 1 && stringCodeAt text pos == 48
             then Left "noncanonical .mlfu frame length header"
             else let { start = endDigits + 1 } in
             if len < 0 || len > limit - start
             then Left "truncated .mlfu frame payload"
             else Right ((,,) start len (start + len))
    };

  unpackFields :: String -> Either String ([] String);
  unpackFields text =
    let {
      total = stringLength text;
      go pos rev =
        if pos == total
        then Right (L.reverse rev)
        else do {
          (,,) start len nextPos <- nextFrame text pos total;
          let { item = stringSlice text start len };
          seq nextPos (go nextPos ((:) item rev))
        }
    } in go 0 [];

  parseStrictInt :: String -> Either String Int;
  parseStrictInt text =
    let {
      len = stringLength text;
      allDigits idx =
        if idx >= len
        then True
        else let { c = stringCodeAt text idx } in
          c >= 48 && c <= 57 && allDigits (idx + 1);
      inUnsignedRange digits bound =
        let { dLen = stringLength digits } in
        dLen > 0 && (dLen < 19 || (dLen == 19 && compareString digits bound <= 0))
    } in
    if len == 0
    then Left "empty integer field in .mlfu"
    else if stringCodeAt text 0 == 45
         then let { digits = stringSlice text 1 (len - 1) } in
              if len > 1 && allDigits 1 && inUnsignedRange digits "9223372036854775808"
              then Right (readInt text)
              else Left ("invalid signed integer in .mlfu: " ++ text)
         else if allDigits 0 && inUnsignedRange text "9223372036854775807"
              then Right (readInt text)
              else Left ("invalid integer in .mlfu: " ++ text);

  parseBool :: String -> Either String Bool;
  parseBool text =
    if eqString text "1" then Right True
    else if eqString text "0" then Right False
    else Left "invalid boolean in .mlfu";

  encodeBool :: Bool -> String;
  encodeBool b = if b then "1" else "0";

  encodeName :: XName -> String;
  encodeName (XName i hint) = packFields [showInt i, hint];

  decodeName :: String -> Either String XName;
  decodeName raw = do {
    parts <- unpackFields raw;
    case parts of {
      [iText, hint] -> do {
        i <- parseStrictInt iText;
        Right (XName i hint)
      };
      _ -> Left "malformed XName in .mlfu"
    }
  };

  encodeMaybeName :: Maybe XName -> String;
  encodeMaybeName opt =
    case opt of {
      Nothing -> "";
      Just n -> encodeName n
    };

  decodeMaybeName :: String -> Either String (Maybe XName);
  decodeMaybeName raw =
    if stringLength raw == 0
    then Right Nothing
    else L.mapEither Just (decodeName raw);

  encodeKind :: Kind -> String;
  encodeKind k =
    case k of {
      Star -> "*";
      KArrow a b -> packFields ["->", encodeKind a, encodeKind b]
    };

  decodeKindAt :: Int -> String -> Either String Kind;
  decodeKindAt depth raw =
    if depth <= 0
    then Left "unfolding kind syntax nesting depth exceeds limit"
    else if eqString raw "*"
         then Right Star
         else do {
           parts <- unpackFields raw;
           case parts of {
             ["->", a, b] -> do {
               ka <- decodeKindAt (depth - 1) a;
               kb <- decodeKindAt (depth - 1) b;
               Right (KArrow ka kb)
             };
             _ -> Left "malformed Kind in .mlfu"
           }
         };

  encodeXType :: XType -> String;
  encodeXType ty =
    case ty of {
      XVar (XTyVar v) -> packFields ["v", showInt v];
      XBot -> packFields ["b"];
      XBotKind k -> packFields ["bk", encodeKind k];
      XArrow a b -> packFields ["a", encodeXType a, encodeXType b];
      XCon c ts -> packFields ["c", c, packFields (L.map encodeXType ts)];
      XApply f a -> packFields ["@", encodeXType f, encodeXType a];
      XForall (XTyVar v) bnd body -> packFields ["f", showInt v, encodeXType bnd, encodeXType body]
    };

  decodeXTypeAt :: Int -> String -> Either String XType;
  decodeXTypeAt depth raw =
    if depth <= 0
    then Left "unfolding type syntax nesting depth exceeds limit"
    else do {
      parts <- unpackFields raw;
      let { next = depth - 1 };
      case parts of {
        ["v", vText] -> L.mapEither (\v -> XVar (XTyVar v)) (parseStrictInt vText);
        ["b"] -> Right XBot;
        ["bk", kText] -> L.mapEither XBotKind (decodeKindAt next kText);
        ["a", aText, bText] -> do {
          a <- decodeXTypeAt next aText;
          b <- decodeXTypeAt next bText;
          Right (XArrow a b)
        };
        ["c", c, tsText] -> do {
          tsRaw <- unpackFields tsText;
          ts <- L.traverseEither (decodeXTypeAt next) tsRaw;
          Right (XCon c ts)
        };
        ["@", fText, aText] -> do {
          f <- decodeXTypeAt next fText;
          a <- decodeXTypeAt next aText;
          Right (XApply f a)
        };
        ["f", vText, bndText, bodyText] -> do {
          v <- parseStrictInt vText;
          bnd <- decodeXTypeAt next bndText;
          body <- decodeXTypeAt next bodyText;
          Right (XForall (XTyVar v) bnd body)
        };
        _ -> Left "malformed XType in .mlfu"
      }
    };

  encodeXComp :: XComputation -> String;
  encodeXComp comp =
    case comp of {
      XRefl -> packFields ["r"];
      XBottom ty -> packFields ["b", encodeXType ty];
      XHyp (XTyVar v) -> packFields ["h", showInt v];
      XInner c -> packFields ["i", encodeXComp c];
      XOuter (XTyVar v) c -> packFields ["o", showInt v, encodeXComp c];
      XElim -> packFields ["e"];
      XIntro (XTyVar v) -> packFields ["n", showInt v];
      XIntroKind (XTyVar v) k -> packFields ["nk", showInt v, encodeKind k];
      XThen a b -> packFields ["t", encodeXComp a, encodeXComp b]
    };

  decodeXCompAt :: Int -> String -> Either String XComputation;
  decodeXCompAt depth raw =
    if depth <= 0
    then Left "unfolding proof syntax nesting depth exceeds limit"
    else do {
      parts <- unpackFields raw;
      let { next = depth - 1 };
      case parts of {
        ["r"] -> Right XRefl;
        ["b", tyText] -> L.mapEither XBottom (decodeXTypeAt next tyText);
        ["h", vText] -> L.mapEither (\v -> XHyp (XTyVar v)) (parseStrictInt vText);
        ["i", cText] -> L.mapEither XInner (decodeXCompAt next cText);
        ["o", vText, cText] -> do {
          v <- parseStrictInt vText;
          c <- decodeXCompAt next cText;
          Right (XOuter (XTyVar v) c)
        };
        ["e"] -> Right XElim;
        ["n", vText] -> L.mapEither (\v -> XIntro (XTyVar v)) (parseStrictInt vText);
        ["nk", vText, kText] -> do {
          v <- parseStrictInt vText;
          k <- decodeKindAt next kText;
          Right (XIntroKind (XTyVar v) k)
        };
        ["t", aText, bText] -> do {
          a <- decodeXCompAt next aText;
          b <- decodeXCompAt next bText;
          Right (XThen a b)
        };
        _ -> Left "malformed XComputation in .mlfu"
      }
    };

  encodeField :: Field -> String;
  encodeField field =
    case field of {
      Parameter p -> packFields ["p", p];
      Function a b -> packFields ["f", encodeField a, encodeField b];
      Applied c fs -> packFields ["c", c, packFields (L.map encodeField fs)];
      Application a b -> packFields ["@", encodeField a, encodeField b];
      Quantified v k b -> packFields ["q", v, encodeKind k, encodeField b]
    };

  decodeFieldAt :: Int -> String -> Either String Field;
  decodeFieldAt depth raw =
    if depth <= 0
    then Left "unfolding field syntax nesting depth exceeds limit"
    else do {
      parts <- unpackFields raw;
      let { next = depth - 1 };
      case parts of {
        ["p", p] -> Right (Parameter p);
        ["f", aText, bText] -> do {
          a <- decodeFieldAt next aText;
          b <- decodeFieldAt next bText;
          Right (Function a b)
        };
        ["c", c, fsText] -> do {
          fsRaw <- unpackFields fsText;
          fs <- L.traverseEither (decodeFieldAt next) fsRaw;
          Right (Applied c fs)
        };
        ["@", aText, bText] -> do {
          a <- decodeFieldAt next aText;
          b <- decodeFieldAt next bText;
          Right (Application a b)
        };
        ["q", v, kText, bText] -> do {
          k <- decodeKindAt next kText;
          b <- decodeFieldAt next bText;
          Right (Quantified v k b)
        };
        _ -> Left "malformed Field in .mlfu"
      }
    };

  encodeDataDecl :: DataDecl -> String;
  encodeDataDecl decl =
    let {
      encCtor (ConstructorDecl cname fs) = packFields [cname, packFields (L.map encodeField fs)]
    } in
    case decl of {
      DataDecl n ps cs -> packFields ["d", n, packFields ps, packFields (L.map encCtor cs)];
      DataDeclK n ps cs ->
        packFields ["dk", n, packFields (L.map (\((,) p k) -> packFields [p, encodeKind k]) ps),
          packFields (L.map encCtor cs)]
    };

  decodeDataDeclAt :: Int -> String -> Either String DataDecl;
  decodeDataDeclAt depth raw =
    if depth <= 0
    then Left "unfolding data declaration syntax nesting depth exceeds limit"
    else let {
      next = depth - 1;
      decCtor text = do {
        parts <- unpackFields text;
        case parts of {
          [cname, fsText] -> do {
            fsRaw <- unpackFields fsText;
            fs <- L.traverseEither (decodeFieldAt next) fsRaw;
            Right (ConstructorDecl cname fs)
          };
          _ -> Left "malformed ConstructorDecl in .mlfu"
        }
      }
    } in do {
      parts <- unpackFields raw;
      case parts of {
        ["d", n, psText, csText] -> do {
          ps <- unpackFields psText;
          csRaw <- unpackFields csText;
          cs <- L.traverseEither decCtor csRaw;
          Right (DataDecl n ps cs)
        };
        ["dk", n, psText, csText] -> do {
          psRaw <- unpackFields psText;
          ps <-
            L.traverseEither
              (\item -> do {
                 pParts <- unpackFields item;
                 case pParts of {
                   [p, kText] -> L.mapEither ((,) p) (decodeKindAt next kText);
                   _ -> Left "malformed kinded DataDecl parameter in .mlfu"
                 }
               })
              psRaw;
          csRaw <- unpackFields csText;
          cs <- L.traverseEither decCtor csRaw;
          Right (DataDeclK n ps cs)
        };
        _ -> Left "malformed DataDecl in .mlfu"
      }
    };

  encodePattern :: XPattern -> String;
  encodePattern pat =
    case pat of {
      XConstructorPattern c ns -> packFields ["c", c, packFields (L.map encodeMaybeName ns)];
      XDefaultPattern opt -> packFields ["d", encodeMaybeName opt]
    };

  decodePattern :: String -> Either String XPattern;
  decodePattern raw = do {
    parts <- unpackFields raw;
    case parts of {
      ["c", c, nsText] -> do {
        nsRaw <- unpackFields nsText;
        ns <- L.traverseEither decodeMaybeName nsRaw;
        Right (XConstructorPattern c ns)
      };
      ["d", optText] -> L.mapEither XDefaultPattern (decodeMaybeName optText);
      _ -> Left "malformed XPattern in .mlfu"
    }
  };

  primitiveByCode :: IntMap Primitive;
  primitiveByCode =
    L.foldlStrict (\m p -> let { next = IM.insert (P.primitiveCode p) p m } in seq next next)
      IM.empty
      P.allPrimitives;

  decodePrimitive :: String -> Either String Primitive;
  decodePrimitive raw = do {
    code <- parseStrictInt raw;
    case IM.lookup code primitiveByCode of {
      Just p -> Right p;
      Nothing -> Left ("unknown primitive code in .mlfu: " ++ raw)
    }
  };

  encodeXTerm :: XTerm -> String;
  encodeXTerm term =
    case term of {
      XVarTerm n -> packFields ["v", encodeName n];
      XAbs n ty b -> packFields ["l", encodeName n, encodeXType ty, encodeXTerm b];
      XApp f a -> packFields ["a", encodeXTerm f, encodeXTerm a];
      XTypeAbs (XTyVar v) bnd b -> packFields ["L", showInt v, encodeXType bnd, encodeXTerm b];
      XProjection rows sel ->
        packFields
          [ "pr"
          , packFields
              (L.map
                 (\((,,) n (XTyVar a) r) ->
                    packFields
                      [ encodeName n
                      , showInt a
                      , case r of { Nothing -> ""; Just (XTyVar rv) -> showInt rv }
                      ])
                 rows)
          , encodeName sel
          ];
      XInstantiationSpine head rows ->
        packFields
          [ "sp"
          , encodeName head
          , packFields
              (L.map
                 (\((,,) ctor res op) -> packFields [ctor, encodeBool res, encodeXTerm op])
                 rows)
          ];
      XTypeApp b comp -> packFields ["A", encodeXTerm b, encodeXComp comp];
      XLet n r b -> packFields ["e", encodeName n, encodeXTerm r, encodeXTerm b];
      XLetRec defs b ->
        packFields
          [ "r"
          , packFields (L.map (\((,,) n ty r) -> packFields [encodeName n, encodeXType ty, encodeXTerm r]) defs)
          , encodeXTerm b
          ];
      XIntTerm i -> packFields ["i", showInt i];
      XDoubleTerm d -> packFields ["d", showInt (doubleToBits d)];
      XBoolTerm b -> packFields ["b", encodeBool b];
      XStringTerm s -> packFields ["s", s];
      XPrimitive p ts -> packFields ["p", showInt (P.primitiveCode p), packFields (L.map encodeXType ts)];
      XConstructor c ts -> packFields ["c", c, packFields (L.map encodeXType ts)];
      XCase scrut ty alts ->
        packFields
          [ "k"
          , encodeXTerm scrut
          , encodeXType ty
          , packFields (L.map (\(XAlternative pat b) -> packFields [encodePattern pat, encodeXTerm b]) alts)
          ];
      XWithData ds b -> packFields ["w", packFields (L.map encodeDataDecl ds), encodeXTerm b]
    };

  decodeXTerm :: String -> Either String XTerm;
  decodeXTerm = decodeXTermAt maxDecodeDepth;

  decodeXTermAt :: Int -> String -> Either String XTerm;
  decodeXTermAt depth raw =
    if depth <= 0
    then Left "unfolding term syntax nesting depth exceeds limit"
    else do {
      parts <- unpackFields raw;
      let { next = depth - 1 };
      case parts of {
        ["v", nText] -> L.mapEither XVarTerm (decodeName nText);
        ["l", nText, tyText, bText] -> do {
          n <- decodeName nText;
          ty <- decodeXTypeAt next tyText;
          b <- decodeXTermAt next bText;
          Right (XAbs n ty b)
        };
        ["a", fText, aText] -> do {
          f <- decodeXTermAt next fText;
          a <- decodeXTermAt next aText;
          Right (XApp f a)
        };
        ["L", vText, bndText, bText] -> do {
          v <- parseStrictInt vText;
          bnd <- decodeXTypeAt next bndText;
          b <- decodeXTermAt next bText;
          Right (XTypeAbs (XTyVar v) bnd b)
        };
        ["pr", rowsText, selText] -> do {
          rowsRaw <- unpackFields rowsText;
          rows <-
            L.traverseEither
              (\item -> do {
                 rParts <- unpackFields item;
                 case rParts of {
                   [nText, aText, rText] -> do {
                     n <- decodeName nText;
                     a <- parseStrictInt aText;
                     r <-
                       if stringLength rText == 0
                       then Right Nothing
                       else L.mapEither (\rv -> Just (XTyVar rv)) (parseStrictInt rText);
                     Right ((,,) n (XTyVar a) r)
                   };
                   _ -> Left "malformed XProjection row in .mlfu"
                 }
               })
              rowsRaw;
          sel <- decodeName selText;
          Right (XProjection rows sel)
        };
        ["sp", headText, rowsText] -> do {
          head <- decodeName headText;
          rowsRaw <- unpackFields rowsText;
          rows <-
            L.traverseEither
              (\item -> do {
                 rParts <- unpackFields item;
                 case rParts of {
                   [ctor, resText, opText] -> do {
                     res <- parseBool resText;
                     op <- decodeXTermAt next opText;
                     Right ((,,) ctor res op)
                   };
                   _ -> Left "malformed XInstantiationSpine row in .mlfu"
                 }
               })
              rowsRaw;
          Right (XInstantiationSpine head rows)
        };
        ["A", bText, compText] -> do {
          b <- decodeXTermAt next bText;
          comp <- decodeXCompAt next compText;
          Right (XTypeApp b comp)
        };
        ["e", nText, rText, bText] -> do {
          n <- decodeName nText;
          r <- decodeXTermAt next rText;
          b <- decodeXTermAt next bText;
          Right (XLet n r b)
        };
        ["r", defsText, bText] -> do {
          defsRaw <- unpackFields defsText;
          defs <-
            L.traverseEither
              (\item -> do {
                 dParts <- unpackFields item;
                 case dParts of {
                   [nText, tyText, rText] -> do {
                     n <- decodeName nText;
                     ty <- decodeXTypeAt next tyText;
                     r <- decodeXTermAt next rText;
                     Right ((,,) n ty r)
                   };
                   _ -> Left "malformed XLetRec binding in .mlfu"
                 }
               })
              defsRaw;
          b <- decodeXTermAt next bText;
          Right (XLetRec defs b)
        };
        ["i", iText] -> L.mapEither XIntTerm (parseStrictInt iText);
        ["d", bitsText] -> L.mapEither (\bits -> XDoubleTerm (doubleFromBits bits)) (parseStrictInt bitsText);
        ["b", bText] -> L.mapEither XBoolTerm (parseBool bText);
        ["s", s] -> Right (XStringTerm s);
        ["p", pText, tsText] -> do {
          p <- decodePrimitive pText;
          tsRaw <- unpackFields tsText;
          ts <- L.traverseEither (decodeXTypeAt next) tsRaw;
          Right (XPrimitive p ts)
        };
        ["c", c, tsText] -> do {
          tsRaw <- unpackFields tsText;
          ts <- L.traverseEither (decodeXTypeAt next) tsRaw;
          Right (XConstructor c ts)
        };
        ["k", scrutText, tyText, altsText] -> do {
          scrut <- decodeXTermAt next scrutText;
          ty <- decodeXTypeAt next tyText;
          altsRaw <- unpackFields altsText;
          alts <-
            L.traverseEither
              (\item -> do {
                 aParts <- unpackFields item;
                 case aParts of {
                   [patText, bText] -> do {
                     pat <- decodePattern patText;
                     b <- decodeXTermAt next bText;
                     Right (XAlternative pat b)
                   };
                   _ -> Left "malformed XAlternative in .mlfu"
                 }
               })
              altsRaw;
          Right (XCase scrut ty alts)
        };
        ["w", dsText, bText] -> do {
          dsRaw <- unpackFields dsText;
          ds <- L.traverseEither (decodeDataDeclAt next) dsRaw;
          b <- decodeXTermAt next bText;
          Right (XWithData ds b)
        };
        _ -> Left "malformed XTerm in .mlfu"
      }
    };

  encodeIntSet :: IntSet -> String;
  encodeIntSet mask = packFields (L.map showInt (IS.toList mask));

  decodeIntSet :: String -> Either String IntSet;
  decodeIntSet raw = do {
    items <- unpackFields raw;
    nums <- L.traverseEither parseStrictInt items;
    Right (IS.fromList nums)
  };

  encodeUnfKind :: UnfKind -> String;
  encodeUnfKind kind =
    case kind of {
      UnfForward arity mask -> packFields ["fwd", showInt arity, encodeIntSet mask];
      UnfSelector -> packFields ["sel"];
      UnfDictionary -> packFields ["dict"];
      UnfSmallPure arity -> packFields ["pure", showInt arity];
      UnfRecursiveHof minArity mask -> packFields ["hof", showInt minArity, encodeIntSet mask]
    };

  decodeUnfKind :: String -> Either String UnfKind;
  decodeUnfKind raw = do {
    parts <- unpackFields raw;
    case parts of {
      ["fwd", arityText, maskText] -> do {
        arity <- parseStrictInt arityText;
        mask <- decodeIntSet maskText;
        Right (UnfForward arity mask)
      };
      ["sel"] -> Right UnfSelector;
      ["dict"] -> Right UnfDictionary;
      ["pure", arityText] -> L.mapEither UnfSmallPure (parseStrictInt arityText);
      ["hof", arityText, maskText] -> do {
        arity <- parseStrictInt arityText;
        mask <- decodeIntSet maskText;
        Right (UnfRecursiveHof arity mask)
      };
      _ -> Left "malformed UnfKind in .mlfu"
    }
  };

  encodeParamKind :: Maybe UnfParamKind -> String;
  encodeParamKind opt =
    case opt of {
      Nothing -> "";
      Just UnfPrimitiveParam -> "prim";
      Just UnfFunctionParam -> "fn"
    };

  decodeParamKind :: String -> Either String (Maybe UnfParamKind);
  decodeParamKind raw =
    if stringLength raw == 0 then Right Nothing
    else if eqString raw "prim" then Right (Just UnfPrimitiveParam)
    else if eqString raw "fn" then Right (Just UnfFunctionParam)
    else Left "malformed UnfParamKind in .mlfu";

  encodeEntry :: UnfoldingEntry -> String;
  encodeEntry (UnfoldingEntry key kind pk nodes hasRec depth term) =
    packFields
      [ key
      , encodeUnfKind kind
      , encodeParamKind pk
      , showInt nodes
      , encodeBool hasRec
      , showInt depth
      , encodeXTerm term
      ];

  decodeEntry :: BudgetConfig -> String -> Either String UnfoldingEntry;
  decodeEntry budget raw = do {
    parts <- unpackFields raw;
    case parts of {
      [key, kindText, pkText, nodesText, recText, depthText, termText] -> do {
        kind <- decodeUnfKind kindText;
        pk <- decodeParamKind pkText;
        claimedNodes <- parseStrictInt nodesText;
        claimedRec <- parseBool recText;
        depth <- parseStrictInt depthText;
        term <- decodeXTerm termText;
        admitted <- admitTemplate budget key kind pk depth term;
        if ueErasedNodes admitted /= claimedNodes || ueHasRecursion admitted /= claimedRec
        then Left ("unfolding entry metadata mismatch in .mlfu: " ++ key)
        else Right admitted
      };
      _ -> Left "malformed UnfoldingEntry in .mlfu"
    }
  };

  encodeTable :: UnfoldingTable -> String;
  encodeTable (UnfoldingTable crateId ifaceDigest entries) =
    packFields
      [ mlfuFormatVersion
      , crateId
      , ifaceDigest
      , packFields (L.map encodeEntry (L.sortBy compareEntryKey entries))
      ];

  decodeTable :: BudgetConfig -> String -> Either String UnfoldingTable;
  decodeTable budget raw = do {
    parts <- unpackFields raw;
    case parts of {
      [version, crateId, ifaceDigest, entriesText] ->
        if L.not (eqString version mlfuFormatVersion)
        then Left ("unsupported .mlfu version: " ++ version)
        else do {
          entryRaws <- unpackFields entriesText;
          entries <- L.traverseEither (decodeEntry budget) entryRaws;
          table <- buildTable budget crateId ifaceDigest entries;
          if eqString raw (encodeTable table)
          then Right table
          else Left "noncanonical .mlfu encoding"
        };
      _ -> Left "malformed .mlfu header"
    }
  };

  tableDigest :: UnfoldingTable -> IO String;
  tableDigest table =
    ioBind (byteArrayFromString (encodeTable table)) byteArrayDigest;

  tableByteSize :: UnfoldingTable -> Int;
  tableByteSize table = stringUtf8Length (encodeTable table);

  decodeTableChecked :: BudgetConfig -> String -> String -> String -> Either String UnfoldingTable;
  decodeTableChecked budget expectedCrate expectedIface raw = do {
    table <- decodeTable budget raw;
    if L.not (eqString (utCrateId table) expectedCrate)
    then Left ".mlfu crate identity mismatch"
    else if L.not (eqString (utInterfaceDigest table) expectedIface)
         then Left ".mlfu interface SHA-256 mismatch"
         else Right table
  };

  decodeTableVerified :: BudgetConfig -> String -> String -> String -> String ->
                         IO (Either String UnfoldingTable);
  decodeTableVerified budget expectedCrate expectedIface expectedSha256 raw =
    if L.not (validDigest expectedSha256)
    then ioReturn (Left "invalid expected .mlfu SHA-256 pin")
    else if L.not (validDigest expectedIface)
         then ioReturn (Left "invalid expected .mlfci interface SHA-256 pin")
         else do {
           actualSha256 <- ioBind (byteArrayFromString raw) byteArrayDigest;
           if L.not (eqString actualSha256 expectedSha256)
           then ioReturn (Left ".mlfu SHA-256 digest mismatch (tampered or stale companion file)")
           else ioReturn (decodeTableChecked budget expectedCrate expectedIface raw)
         };

  decodeTableSelective :: BudgetConfig -> Set String -> Set String -> String -> String -> String ->
                          Either String UnfoldingTable;
  decodeTableSelective budget allowedKeys selectKeys expectedCrate expectedIface raw =
    let {
      total = stringLength raw;
      sliceAt start len = stringSlice raw start len;
      maxNodes = bcMaxTemplateNodes budget;
      maxNonRec = bcMaxNonRecNodes budget;
      maxDepth = bcMaxCrossCrateDepth budget;
      walkEntries pos limit prevKey keptRev =
        if pos == limit
        then Right (L.reverse keptRev)
        else do {
          (,,) eStart eLen nextEntryPos <- nextFrame raw pos limit;
          let { eEnd = eStart + eLen };
          (,,) kStart kLen p1 <- nextFrame raw eStart eEnd;
          (,,) kindStart kindLen p2 <- nextFrame raw p1 eEnd;
          (,,) pkStart pkLen p3 <- nextFrame raw p2 eEnd;
          (,,) nodesStart nodesLen p4 <- nextFrame raw p3 eEnd;
          (,,) recStart recLen p5 <- nextFrame raw p4 eEnd;
          (,,) depthStart depthLen p6 <- nextFrame raw p5 eEnd;
          (,,) termStart termLen p7 <- nextFrame raw p6 eEnd;
          if p7 /= eEnd
          then Left "malformed UnfoldingEntry in .mlfu"
          else let { key = sliceAt kStart kLen } in
            if stringLength key == 0
            then Left "empty unfolding template key"
            else if L.not (S.member compareString key allowedKeys)
                 then Left (".mlfu entry key is not exported by crate: " ++ key)
                 else let {
                   ordered =
                     case prevKey of {
                       Nothing -> True;
                       Just prev -> compareString prev key < 0
                     }
                 } in
                 if L.not ordered
                 then Left ("unsorted or duplicate unfolding template key in .mlfu: " ++ key)
                 else do {
                   let {
                     kindText = sliceAt kindStart kindLen;
                     pkText = sliceAt pkStart pkLen;
                     nodesText = sliceAt nodesStart nodesLen;
                     recText = sliceAt recStart recLen;
                     depthText = sliceAt depthStart depthLen
                   };
                   kind <- decodeUnfKind kindText;
                   validUnfKind kind;
                   if L.not (eqString kindText (encodeUnfKind kind))
                   then Left ("noncanonical UnfKind in .mlfu: " ++ key)
                   else do {
                     pk <- decodeParamKind pkText;
                     claimedNodes <- parseStrictInt nodesText;
                     claimedRec <- parseBool recText;
                     depth <- parseStrictInt depthText;
                     let {
                       entryNodeLimit =
                         case kind of {
                           UnfSmallPure _ -> if claimedRec then maxNodes else maxNonRec;
                           _ -> maxNodes
                         }
                     };
                     if claimedNodes < 1 || claimedNodes > entryNodeLimit ||
                        L.not (eqString nodesText (showInt claimedNodes))
                     then Left ("invalid unfolding node count in .mlfu: " ++ key)
                     else if depth < 0 || depth > maxDepth || L.not (eqString depthText (showInt depth))
                          then Left ("unfolding template nesting depth exceeds budget: " ++ showInt depth)
                          else if S.member compareString key selectKeys
                               then do {
                                 term <- decodeXTerm (sliceAt termStart termLen);
                                 admitted <- admitTemplate budget key kind pk depth term;
                                 if ueErasedNodes admitted /= claimedNodes || ueHasRecursion admitted /= claimedRec
                                 then Left ("unfolding entry metadata mismatch in .mlfu: " ++ key)
                                 else if L.not (eqString (sliceAt eStart eLen) (encodeEntry admitted))
                                      then Left ("noncanonical .mlfu entry encoding: " ++ key)
                                      else let { nextKept = (:) admitted keptRev } in
                                        seq nextKept (walkEntries nextEntryPos limit (Just key) nextKept)
                               }
                               else walkEntries nextEntryPos limit (Just key) keptRev
                   }
                 }
        }
    } in do {
      (,,) vStart vLen p1 <- nextFrame raw 0 total;
      (,,) cStart cLen p2 <- nextFrame raw p1 total;
      (,,) iStart iLen p3 <- nextFrame raw p2 total;
      (,,) esStart esLen p4 <- nextFrame raw p3 total;
      if p4 /= total
      then Left "malformed .mlfu header"
      else let {
        version = sliceAt vStart vLen;
        crateId = sliceAt cStart cLen;
        ifaceDigest = sliceAt iStart iLen
      } in
      if L.not (eqString version mlfuFormatVersion)
      then Left ("unsupported .mlfu version: " ++ version)
      else if stringLength crateId == 0 || L.not (eqString crateId expectedCrate)
           then Left ".mlfu crate identity mismatch"
           else if L.not (eqString ifaceDigest expectedIface)
                then Left ".mlfu interface SHA-256 mismatch"
                else do {
                  kept <- walkEntries esStart (esStart + esLen) Nothing [];
                  Right (UnfoldingTable crateId ifaceDigest kept)
                }
    };

  -- TOCTOU-free verifier operating directly on single-read raw file bytes.
  decodeTableBytesVerified :: BudgetConfig -> String -> String -> String -> ByteArray ->
                              IO (Either String UnfoldingTable);
  decodeTableBytesVerified budget expectedCrate expectedIface expectedSha256 bytes =
    if L.not (validDigest expectedSha256)
    then ioReturn (Left "invalid expected .mlfu SHA-256 pin")
    else if L.not (validDigest expectedIface)
         then ioReturn (Left "invalid expected .mlfci interface SHA-256 pin")
         else do {
           actualSha256 <- byteArrayDigest bytes;
           if L.not (eqString actualSha256 expectedSha256)
           then ioReturn (Left ".mlfu SHA-256 digest mismatch (tampered or stale companion file)")
           else do {
             decoded <- Bytes.strictUtf8 Storage.maxBytes bytes;
             ioReturn (L.bindEither decoded (decodeTableChecked budget expectedCrate expectedIface))
           }
         };

  -- TOCTOU-free selective verifier: authenticates all raw bytes via SHA-256,
  -- validates header and every entry's framing/export-ownership/key-order/metadata,
  -- and fully decodes + canonical-verifies XTerms for keys requested by the consumer.
  decodeTableBytesSelective :: BudgetConfig -> Set String -> Set String -> String -> String -> String ->
                               ByteArray -> IO (Either String UnfoldingTable);
  decodeTableBytesSelective budget allowedKeys selectKeys expectedCrate expectedIface expectedSha256 bytes =
    if L.not (validDigest expectedSha256)
    then ioReturn (Left "invalid expected .mlfu SHA-256 pin")
    else if L.not (validDigest expectedIface)
         then ioReturn (Left "invalid expected .mlfci interface SHA-256 pin")
         else do {
           actualSha256 <- byteArrayDigest bytes;
           if L.not (eqString actualSha256 expectedSha256)
           then ioReturn (Left ".mlfu SHA-256 digest mismatch (tampered or stale companion file)")
           else do {
             decoded <- Bytes.strictUtf8 Storage.maxBytes bytes;
             ioReturn
               (L.bindEither decoded
                  (decodeTableSelective budget allowedKeys selectKeys expectedCrate expectedIface))
           }
         }
}
