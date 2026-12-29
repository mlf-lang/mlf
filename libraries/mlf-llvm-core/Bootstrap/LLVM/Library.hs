-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.LLVM.Library
  ( ExportLayout,
    prepareLayout,
    prepareLayoutWithTypeNames,
    prepareLayoutIds,
    withTypeNames,
    identity,
    exports,
    declarations,
    reservedTypeNames,
    libraryTypeNames,
    libraryTerm,
    exportProduct,
    exportProductType,
    projectExport,
    ClosedCrate,
    closeCrateTypes,
    closedCrateTypes,
    buildLibraryCodegenFacts,
    emitClosedCrateLibrary,
    emitClosedCrateLibraryWithImports,
    emitClosedCrateLibraryWithDirect,
    emitClosedCrateLibraryWithDirectAndFacts,
    emitClosedCrateLibraryWithDirectAndFactsExporting,
    prepareClosedCrateLibraryWithDirectAndFacts,
    prepareClosedCrateLibraryWithDirectAndFactsExporting,
    emitPreparedLibrary,
    emitCrateLibrary,
    emitCrateProgram,
    emitCrateExecutable,
    emitCrateExecutableWithFactories,
    emitCrateExecutableWithDirectFallbacks,
    emitCrateExecutableWithDirectFallbacksAndFacts,
    emitCrateExecutableWithDirectWorkersAndFacts,
    prepareCrateExecutableWithDirectWorkersAndFacts,
    emitPreparedRoot,
    crateConstructorTags,
  )
where

import qualified Bootstrap.Data as D
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.LLVM.Build as Build
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.NewtypeErasure as NE
import qualified Bootstrap.LLVM.Optimize as Optimize
import qualified Bootstrap.LLVM.ScalarHint as SH
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.Native.Prepare as Native
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

-- Layout validity is not native-object authentication. The consumer must
-- bind these compiler-owned fields to its independently verified installed
-- object/runtime identities before linking. No raw native object is a
-- CheckedTerm, and no alleged result type is accepted by emitCrateProgram.
-- A root and its library share an ABI order but may allocate different
-- declaration slots. The numeric ABI slot is used only at the LLVM boundary.
data AbiSlot = AbiSlot

data ExportRows
  = ExportRows
      (V.IndexVec AbiSlot (V.Index Declaration, (String, String, XType)))
      (Map String (V.Index Declaration))
      (IntMap (V.Index AbiSlot))

data ExportLayout = ExportLayout String ExportRows [DataDecl] (Maybe (Set String))

exportRows (ExportLayout _ rows _ _) = rows

identity :: ExportLayout -> String
identity (ExportLayout value _ _ _) = value

exports :: ExportLayout -> [(String, String, XType)]
exports (ExportLayout _ (ExportRows rows _ _) _ _) = map snd (V.toList rows)

declarations :: ExportLayout -> [DataDecl]
declarations (ExportLayout _ _ value _) = value

digest :: String -> Bool
digest value =
  stringLength value
    == 64
    && all
      ( \index ->
          let code = stringCodeAt value index
           in (code >= 48 && code <= 57) || (code >= 97 && code <= 102)
      )
      (range 0 63)

exportKey :: (String, String, XType) -> String
exportKey (key, _, _) = key

exportHint :: (String, String, XType) -> String
exportHint (_, hint, _) = hint

prepareLayout :: String -> [(String, String, XType)] -> [DataDecl] -> Either String ExportLayout
prepareLayout input entries ds =
  prepareLayoutIds
    input
    (zip (map V.fromInt (range 0 (length entries - 1))) entries)
    ds

prepareLayoutIds ::
  String ->
  [(V.Index Declaration, (String, String, XType))] ->
  [DataDecl] ->
  Either String ExportLayout
prepareLayoutIds input indexed ds = do
  let entries = map snd indexed
      rows = V.fromList indexed
      byKey = M.fromList compareString (map (\(d, entry) -> (exportKey entry, d)) indexed)
      byDecl = IM.fromList (map (\slot -> (V.toInt (fst (V.at rows slot)), slot)) (V.indices rows))
  ensure (digest input) "native library requires a SHA256 installation identity"
  ensure (length entries == M.size byKey) "native library duplicate export key"
  ensure (length entries == S.size (S.fromList compareString (map exportHint entries))) "native library ambiguous export hint"
  ensure
    (all (\entry -> not (eqString (exportKey entry) "") && not (eqString (exportHint entry) "")) entries)
    "native library empty export identity"
  ensure
    (all (\r -> V.toInt (fst r) >= 0) indexed && IM.size byDecl == length entries)
    "native library duplicate or invalid declaration slot"
  context <- D.validateDeclarations ds
  traverseEither
    ( \(_, _, ty) -> do
        ensure (S.null (T.freeVars ty)) "native library export contract is not closed"
        kind <- T.kindOf context M.empty ty
        ensure (eqKind kind Star) "native library export contract does not have kind *"
    )
    entries
  Right (ExportLayout input (ExportRows rows byKey byDecl) ds Nothing)

-- This is sealed schema data, not a proof manufactured by the caller.
-- emitCrateLibrary checks its exact census against the actual checked code; the
-- consumer authenticates the corresponding compiled installation registry.
prepareLayoutWithTypeNames :: String -> [(String, String, XType)] -> [DataDecl] -> [String] -> Either String ExportLayout
prepareLayoutWithTypeNames input entries ds names = do
  base <- prepareLayout input entries ds
  withTypeNames base names

withTypeNames :: ExportLayout -> [String] -> Either String ExportLayout
withTypeNames (ExportLayout input rows ds _) names = do
  let known = S.fromList compareString names
  ensure
    (eqList eqString names (S.toList known) && all (\name -> not (eqString name "")) names)
    "native library type-name census is not canonical"
  Right (ExportLayout input rows ds (Just known))

reservedTypeNames :: ExportLayout -> [String]
reservedTypeNames (ExportLayout _ _ _ known) = case known of Nothing -> []; Just names -> S.toList names

builtinConstructorTags :: Map String (Int, Int)
builtinConstructorTags =
  let builtins = concatMap LLVM.dataConstructors D.builtinDeclarations
   in M.fromList
        compareString
        (zipWith LLVM.constructorEntry (range 0 (length builtins - 1)) builtins)

-- Every leaf has its own closed type, including impredicative forall types.
-- Existing checked pairs provide the heterogeneous product; no casts, holes
-- or additional erased term constructors are involved.
data Product = Product XTerm XType [(Int, [Int])]

buildProduct :: [(Int, XName, XType)] -> Product
buildProduct entries = case entries of
  [] -> Product (XConstructor "()" []) (XCon "()" []) []
  [(slot, name, ty)] -> Product (XVarTerm name) ty [(slot, [])]
  _ ->
    let middle = length entries / 2
        left = buildProduct (take middle entries)
        right = buildProduct (drop middle entries)
     in case (left, right) of
          (Product a ta pathsA, Product b tb pathsB) ->
            Product
              (XApp (XApp (XConstructor "(,)" [ta, tb]) a) b)
              (XCon "(,)" [ta, tb])
              ( append
                  (map (\(slot, path) -> (slot, 0 : path)) pathsA)
                  (map (\(slot, path) -> (slot, 1 : path)) pathsB)
              )

exportEntries :: ExportLayout -> [(Int, XName, XType)]
exportEntries layout = case exportRows layout of
  ExportRows rows _ _ ->
    map
      ( \slot -> case snd (V.at rows slot) of
          (_, hint, ty) -> (V.toInt slot, XName (V.toInt slot) hint, ty)
      )
      (V.indices rows)

envelope :: ExportLayout -> Product
envelope layout = wrapProduct (exportEntries layout)

wrapProduct entries = case buildProduct entries of
  Product body ty paths ->
    -- Even one export must remain a lazy field, never the evaluated root.
    Product
      (XApp (XApp (XConstructor "(,)" [XCon "()" [], ty]) (XConstructor "()" [])) body)
      (XCon "(,)" [XCon "()" [], ty])
      (map (\(slot, path) -> (slot, 1 : path)) paths)

libraryTerm :: ExportLayout -> Checked.LinkedSpine -> Either String Checked.CheckedTerm
libraryTerm layout linked = do
  let body = case envelope layout of Product value _ _ -> value
      wrapped =
        foldr
          (\(_, name, ty) rest -> XAbs name ty rest)
          (XLetRec [] body)
          (exportEntries layout)
  checked <- Checked.check (XWithData (declarations layout) wrapped)
  combined <-
    Checked.finishSpine
      linked
      (map (\(key, hint, _) -> (key, hint)) (exports layout))
      checked
  -- Installation is outside user compilation. Keep an independent complete
  -- check here in addition to composition evidence, once per installed build.
  independent <- Checked.check (Checked.term combined)
  ensure
    (T.alphaEq (Checked.typeOf independent) (Checked.typeOf combined))
    "native library independent product check changed type"
  Right combined

-- Accumulate nominal references in one set. The same type can appear in
-- many annotations, arguments and export rows. Repeated occurrences do
-- not need a new path through the set or unions of intermediate trees.
recordName :: Set String -> String -> Set String
recordName seen name =
  if S.member compareString name seen then seen else S.insert compareString name seen

typeNames :: Set String -> XType -> Set String
typeNames seen ty =
  seq
    seen
    ( case ty of
        XCon name arguments -> foldlStrict typeNames (recordName seen name) arguments
        XArrow a b -> typeNames (typeNames seen a) b
        XApply a b -> typeNames (typeNames seen a) b
        XForall _ bound body -> typeNames (typeNames seen bound) body
        _ -> seen
    )

fieldNames :: Set String -> Field -> Set String
fieldNames seen field =
  seq
    seen
    ( case field of
        Parameter _ -> seen
        Function a b -> fieldNames (fieldNames seen a) b
        Applied name arguments -> foldlStrict fieldNames (recordName seen name) arguments
        Application a b -> fieldNames (fieldNames seen a) b
        Quantified _ _ body -> fieldNames seen body
    )

declarationNames :: Set String -> DataDecl -> Set String
declarationNames seen declaration =
  foldlStrict
    (\current constructor -> foldlStrict fieldNames current (D.constructorFields constructor))
    (recordName seen (D.datatypeName declaration))
    (D.datatypeConstructors declaration)

proofNames :: Set String -> XComputation -> Set String
proofNames seen proof =
  seq
    seen
    ( case proof of
        XBottom ty -> typeNames seen ty
        XInner body -> proofNames seen body
        XOuter _ body -> proofNames seen body
        XThen a b -> proofNames (proofNames seen a) b
        _ -> seen
    )

termNames :: Set String -> XTerm -> Set String
termNames seen source =
  seq
    seen
    ( case source of
        XAbs _ annotation body -> termNames (typeNames seen annotation) body
        XApp a b -> termNames (termNames seen a) b
        XTypeAbs _ bound body -> termNames (typeNames seen bound) body
        XInstantiationSpine _ rows ->
          foldlStrict (\current (constructor, _, value) -> termNames (recordName current constructor) value) seen rows
        XTypeApp body proof -> proofNames (termNames seen body) proof
        XLet _ rhs body -> termNames (termNames seen rhs) body
        XLetRec definitions body ->
          foldlStrict (\current (_, annotation, rhs) -> termNames (typeNames current annotation) rhs) (termNames seen body) definitions
        XPrimitive _ arguments -> foldlStrict typeNames seen arguments
        XConstructor _ arguments -> foldlStrict typeNames seen arguments
        XCase subject result alternatives ->
          foldlStrict (\current (XAlternative _ body) -> termNames current body) (typeNames (termNames seen subject) result) alternatives
        XWithData ds body -> foldlStrict declarationNames (termNames seen body) ds
        _ -> seen
    )

checkedTypeNames :: ExportLayout -> Checked.CheckedTerm -> [String]
checkedTypeNames layout checked =
  let body = termNames S.empty (Checked.term checked)
      product = typeNames body (Checked.typeOf checked)
      rows = foldlStrict (\current (_, _, ty) -> typeNames current ty) product (exports layout)
      declared = foldlStrict declarationNames rows (append D.builtinDeclarations (declarations layout))
   in S.toList (foldlStrict recordName declared (M.keys D.primitiveKinds))

libraryTypeNames :: ExportLayout -> Checked.LinkedSpine -> Either String [String]
libraryTypeNames layout linked = mapEither (checkedTypeNames layout) (libraryTerm layout linked)

crateFamilyPlans cs ds = Codegen.familyPlans cs (LLVM.entryFamilies ds)

crateExhaustiveness ds = Codegen.familyExhaustiveness (LLVM.entryFamilies ds)

generateWithTags :: Map String (Int, Int) -> Checked.CheckedTerm -> Either String (String, [String])
generateWithTags cs checked =
  let -- Whole-program strict-wrapper erasure changes constructor representation.
      -- Independently compiled libraries and roots preserve one boxed ABI.
      ds = fst (checkedParts checked)
      plans = crateFamilyPlans cs ds
      families = crateExhaustiveness ds
      optimized = Optimize.optimizeChecked (X.erase (Checked.term checked))
   in Codegen.generatePreparedProgramWithFamilies families False S.empty cs plans optimized

chunks :: [String] -> [String]
chunks = foldr (\line rest -> line : "\n" : rest) []

-- The generic object ABI assigns user constructor tags by their resolved,
-- crate-qualified name. Adding another crate cannot renumber a producer.
-- The modulus keeps both the accumulator and tagged immediates within the
-- signed native Int range. Check collisions across the whole linked closure.
crateConstructorTags :: [DataDecl] -> Either String (Map String (Int, Int))
crateConstructorTags ds = do
  D.validateDeclarations ds
  let builtin = builtinConstructorTags
      user =
        filter
          (\c -> not (M.member compareString (D.constructorName c) builtin))
          (concatMap LLVM.dataConstructors ds)
      hash text i state =
        if i == stringLength text
          then state
          else
            let next = remInt (state * 257 + stringCodeAt text i + 1) 140737488355213
             in seq next (hash text (i + 1) next)
      row c = LLVM.constructorEntry (M.size builtin + hash (D.constructorName c) 0 1) c
      rows = map row user
      distinct = IS.fromList (map (\entry -> fst (snd entry)) rows)
  ensure (IS.size distinct == length rows) "native crate constructor tag collision"
  Right (M.union compareString builtin (M.fromList compareString rows))

crateSymbol layout = "mlf_crate_" ++ identity layout

exportProduct :: ExportLayout -> Map String (XName, XType) -> Either String XTerm
exportProduct layout bindings = do
  actual <-
    traverseEither
      ( \(slot, (key, _, expected)) ->
          case M.lookup compareString key bindings of
            Nothing -> Left ("missing native crate export " ++ key)
            Just (name, ty) -> do
              ensure (T.alphaEq ty expected) ("native crate export type mismatch: " ++ key)
              Right (slot, name, ty)
      )
      (zip (range 0 (length (exports layout) - 1)) (exports layout))
  case wrapProduct actual of { Product body _ _ -> Right body }

exportProductType :: ExportLayout -> XType
exportProductType layout = case envelope layout of Product _ ty _ -> ty

-- The factory returns the same balanced pair product built by exportProduct.
-- Follow only this slot's path; unused sibling fields remain lazy.
projectExport :: ExportLayout -> String -> Int -> XTerm -> Either String (Int, XTerm)
projectExport layout key serial source = case exportRows layout of
  ExportRows rows byKey byDecl -> do
    d <- maybe (Left ("missing native crate projection " ++ key)) Right (M.lookup compareString key byKey)
    slot <- maybe (Left "native crate export slot missing") Right (IM.lookup (V.toInt d) byDecl)
    let ty = case snd (V.at rows slot) of (_, _, t) -> t
        path size i =
          if size <= 1
            then []
            else
              let middle = size / 2
               in if i < middle then 0 : path middle i else 1 : path (size - middle) (i - middle)
        project next term branches = case branches of
          [] -> (next, term)
          side : rest ->
            let name = XName next "nativeExportField"
                fields = if side == 0 then [Just name, Nothing] else [Nothing, Just name]
                deeper = project (next + 1) (XVarTerm name) rest
             in (fst deeper, XCase term ty [XAlternative (XConstructorPattern "(,)" fields) (snd deeper)])
    Right (project serial source (1 : path (V.count rows) (V.toInt slot)))

checkedParts checked = case Checked.term checked of
  XWithData ds body -> (ds, body)
  body -> ([], body)

crateHeader :: [String]
crateHeader =
  [ "; Generated from checked xMLF using the boxed crate object ABI.",
    "source_filename = \"emlf-native-crate\"",
    ""
  ]

-- Independently compiled bodies must not reinterpret an open nominal type
-- when another crate adds a datatype with that name.
data ClosedCrate = ClosedCrate ExportLayout Checked.CheckedTerm [String]

closeCrateTypes :: ExportLayout -> Checked.CheckedTerm -> Either String ClosedCrate
closeCrateTypes layout checked =
  let names = checkedTypeNames layout checked
      declared =
        S.fromList
          compareString
          ( append
              (M.keys D.primitiveKinds)
              (map D.datatypeName (append D.builtinDeclarations (declarations layout)))
          )
   in case find (\name -> not (S.member compareString name declared)) names of
        Nothing -> Right (ClosedCrate layout checked names)
        Just name -> Left ("native crate uses an undeclared nominal type: " ++ name)

closedCrateTypes :: ExportLayout -> Checked.CheckedTerm -> Either String ()
closedCrateTypes layout checked = mapEither (\_ -> ()) (closeCrateTypes layout checked)

emitCrateLibrary :: ExportLayout -> Checked.CheckedTerm -> Either String [String]
emitCrateLibrary layout checked = do
  closed <- closeCrateTypes layout checked
  emitClosedCrateLibrary closed

matchPair2 :: IR.CoreExpr -> Maybe (IR.CoreExpr, IR.CoreExpr)
matchPair2 term =
  case term of
    IR.CApp (IR.CApp (IR.CCon "(,)") a) b -> Just (a, b)
    _ -> Nothing

unwrapFactoryWrapper :: IR.CoreExpr -> Either String IR.CoreExpr
unwrapFactoryWrapper term = case term of
  IR.CLet name _ rhs body ->
    case matchPair2 body of
      Just (IR.CCon "()", IR.CVar used) ->
        if Optimize.eqName name used
          then Right rhs
          else Left "native crate factory wrapper mismatch"
      _ -> Left "native crate lost its factory product wrapper"
  _ ->
    case matchPair2 term of
      Just (IR.CCon "()", rhs) -> Right rhs
      _ -> Left "native crate lost its factory product wrapper"

stripOuterAbs :: Int -> IR.CoreExpr -> Either String ([XName], IR.CoreExpr)
stripOuterAbs count term =
  if count <= 0
    then Right ([], term)
    else case term of
      IR.CLam binder _ body -> do
        (rest, core) <- stripOuterAbs (count - 1) body
        Right (binder : rest, core)
      _ -> Left "native crate lost an outer import binder"

globalsType :: Int -> Int -> String
globalsType importCount exportCount =
  "{ ptr, [" ++ showInt importCount ++ " x ptr], [" ++ showInt exportCount ++ " x ptr] }"

importSlotExpr :: String -> Int -> Int -> Int -> String
importSlotExpr prefix importCount exportCount index =
  "getelementptr inbounds ("
    ++ globalsType importCount exportCount
    ++ ", ptr @"
    ++ prefix
    ++ "_globals, i32 0, i32 1, i64 "
    ++ showInt index
    ++ ")"

data SpineFrame
  = FrameLet XName IR.RuntimeRep IR.CoreExpr
  | FrameLetRec [(XName, IR.RuntimeRep, IR.CoreExpr)]

unwindSpine :: [SpineFrame] -> IR.CoreExpr -> ([SpineFrame], IR.CoreExpr)
unwindSpine frames term = case term of
  IR.CLet n rep rhs body -> unwindSpine (FrameLet n rep rhs : frames) body
  IR.CLetRec defs body -> unwindSpine (FrameLetRec defs : frames) body
  _ -> (frames, term)

rewrapSpine :: [SpineFrame] -> IR.CoreExpr -> IR.CoreExpr
rewrapSpine frames core =
  foldlStrict
    ( \body frame -> case frame of
        FrameLet n rep rhs -> IR.CLet n rep rhs body
        FrameLetRec defs -> IR.CLetRec defs body
    )
    core
    frames

liftProductTree ::
  Int ->
  Int ->
  Int ->
  [(XName, IR.CoreExpr)] ->
  [(Int, XName)] ->
  IR.CoreExpr ->
  Maybe (Int, [(XName, IR.CoreExpr)], [(Int, XName)], IR.CoreExpr)
liftProductTree next slotStart count lifted slots tree =
  if count <= 0
    then Just (next, lifted, slots, tree)
    else
      if count == 1
        then case tree of
          IR.CVar v -> Just (next, lifted, (slotStart, v) : slots, tree)
          IR.CLam _ _ _ ->
            let freshName = XName next ("direct_export_" ++ showInt slotStart)
                nextId = next + 1
             in seq nextId (Just (nextId, (freshName, tree) : lifted, (slotStart, freshName) : slots, IR.CVar freshName))
          _ -> Just (next, lifted, slots, tree)
        else case matchPair2 tree of
          Just (left, right) ->
            let middle = count / 2
             in do
                  (next1, lifted1, slots1, left') <- liftProductTree next slotStart middle lifted slots left
                  (next2, lifted2, slots2, right') <- liftProductTree next1 (slotStart + middle) (count - middle) lifted1 slots1 right
                  Just (next2, lifted2, slots2, IR.CApp (IR.CApp (IR.CCon "(,)") left') right')
          Nothing -> Nothing

isPtrFrame :: SpineFrame -> Bool
isPtrFrame frame = case frame of
  FrameLet _ rep _ -> IR.eqRuntimeRep rep IR.RepPtr
  FrameLetRec defs -> all (\(_, rep, _) -> IR.eqRuntimeRep rep IR.RepPtr) defs

frameBinderIds :: [SpineFrame] -> IntSet
frameBinderIds =
  foldlStrict
    ( \acc frame -> case frame of
        FrameLet n _ _ -> IS.insert (Optimize.nameId n) acc
        FrameLetRec defs -> foldlStrict (\s (n, _, _) -> IS.insert (Optimize.nameId n) s) acc defs
    )
    IS.empty

liftLogicalProductParts ::
  Int ->
  Int ->
  IR.CoreExpr ->
  Maybe ([SpineFrame], [(XName, IR.CoreExpr)], IR.CoreExpr, [(Int, XName)])
liftLogicalProductParts startId logicalCount expr = case unwindSpine [] expr of
  (frames, core) -> case matchPair2 core of
    Just (IR.CCon "()", tree) ->
      case liftProductTree startId 0 logicalCount [] [] tree of
        Nothing -> Nothing
        Just (_, liftedRev, slotsRev, tree') ->
          let pairCore = IR.CApp (IR.CApp (IR.CCon "(,)") (IR.CCon "()")) tree'
           in Just (frames, liftedRev, pairCore, reverse slotsRev)
    _ -> Nothing

findFrameLet ::
  XName ->
  [SpineFrame] ->
  [SpineFrame] ->
  Maybe ([SpineFrame], IR.RuntimeRep, IR.CoreExpr, [SpineFrame])
findFrameLet target seen pending = case pending of
  [] -> Nothing
  frame : rest -> case frame of
    FrameLet n rep rhs ->
      if Optimize.eqName n target
        then Just (seen, rep, rhs, rest)
        else findFrameLet target (frame : seen) rest
    _ -> findFrameLet target (frame : seen) rest

liftExportLeaves :: Int -> Bool -> IR.CoreExpr -> (IR.CoreExpr, [(Int, XName)])
liftExportLeaves logicalCount hasOuterFactory body =
  if logicalCount <= 0
    then (body, [])
    else
      let startId = NE.maxCoreNameId body + 1
          wrapLifted core liftedRev =
            foldlStrict (\rest (n, rhs) -> IR.CLet n IR.RepPtr rhs rest) core liftedRev
          applyTop expr = case liftLogicalProductParts startId logicalCount expr of
            Nothing -> (expr, [])
            Just (frames, liftedRev, pairCore, slots) ->
              if null liftedRev
                then (expr, slots)
                else (rewrapSpine frames (wrapLifted pairCore liftedRev), slots)
       in if not hasOuterFactory
            then applyTop body
            else case unwindSpine [] body of
              (outerFrames, outerCore) -> case matchPair2 outerCore of
                Just (IR.CCon "()", inner) -> case inner of
                  IR.CVar factoryName -> case findFrameLet factoryName [] outerFrames of
                    Nothing -> (body, [])
                    Just (seen, rep, rhs, rest) -> case liftLogicalProductParts startId logicalCount rhs of
                      Nothing -> (body, [])
                      Just (innerFrames, liftedRev, pairCore, slots) ->
                        if null liftedRev
                          then (body, slots)
                          else
                            let afterFac = rewrapSpine (reverse seen) outerCore
                                canHoist =
                                  IR.eqRuntimeRep rep IR.RepPtr
                                    && ( null innerFrames
                                           || ( all isPtrFrame innerFrames
                                                  && let innerIds = frameBinderIds innerFrames
                                                         afterFree = Optimize.free afterFac
                                                      in all (\v -> not (IS.member (Optimize.nameId v) innerIds)) (S.toList afterFree)
                                              )
                                       )
                             in if canHoist
                                  then
                                    let withFac = IR.CLet factoryName rep pairCore afterFac
                                        withLifted = wrapLifted withFac liftedRev
                                        withInner = rewrapSpine innerFrames withLifted
                                     in (rewrapSpine rest withInner, slots)
                                  else (body, [])
                  _ -> case liftLogicalProductParts startId logicalCount inner of
                    Nothing -> (body, [])
                    Just (innerFrames, liftedRev, pairCore, slots) ->
                      if null liftedRev
                        then (body, slots)
                        else
                          if null innerFrames || all isPtrFrame innerFrames
                            then
                              let wrappedOuter = IR.CApp (IR.CApp (IR.CCon "(,)") (IR.CCon "()")) pairCore
                                  withLifted = wrapLifted wrappedOuter liftedRev
                                  withInner = rewrapSpine innerFrames withLifted
                               in (rewrapSpine outerFrames withInner, slots)
                            else (body, [])
                _ -> (body, [])

-- The certificate keeps the checked body, its layout and its actual census together.
emitClosedCrateLibrary :: ClosedCrate -> Either String [String]
emitClosedCrateLibrary = emitClosedCrateLibraryWithImports 0

emitClosedCrateLibraryWithImports :: Int -> ClosedCrate -> Either String [String]
emitClosedCrateLibraryWithImports importCount closed =
  mapEither
    (\(output, _, _) -> output)
    (emitClosedCrateLibraryWithDirect importCount 0 False IM.empty closed)

-- Build validated M2 CodegenFacts (frontend ConstructorFieldFacts SSOT,
-- post-Optimize exact strict wrapperIds, and remapped ScalarHint side-table)
-- with zero "$strict$" string-prefix heuristics.
finishLibraryCodegenFacts ::
  CF.ConstructorFieldFacts ->
  IntMap (String, [Bool]) ->
  IntMap SH.ScalarHint ->
  IntMap String ->
  [(Int, XName)] ->
  IntMap Int ->
  WW.CodegenFacts
finishLibraryCodegenFacts ctorFacts rawLocalWrappers rawHints importKeys liveIndexed origins =
  let importWrappers =
        foldlStrict
          ( \acc (impSlot, name) ->
              case IM.lookup impSlot importKeys of
                Nothing -> acc
                Just key ->
                  case CF.lookupWrapper ctorFacts key of
                    Nothing -> acc
                    Just entry ->
                      let next = IM.insert (Optimize.nameId name) entry acc in seq next next
          )
          IM.empty
          liveIndexed
      localWrappers = CF.remapWrapperIds origins rawLocalWrappers
      allWrappers = IM.union importWrappers localWrappers
      remappedHints = SH.remapHints origins rawHints
   in seq ctorFacts (seq allWrappers (seq remappedHints (WW.CodegenFacts ctorFacts allWrappers remappedHints)))

buildLibraryCodegenFacts ::
  Map String (Int, Int) ->
  [DataDecl] ->
  XTerm ->
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  IntMap String ->
  [(Int, XName)] ->
  [(String, Int)] ->
  IntMap Int ->
  WW.CodegenFacts
buildLibraryCodegenFacts tags ds checkedTerm strictRows newtypeRows importKeys liveIndexed localKeyIds origins =
  let ctorFacts = CF.fromDeclarations ds tags strictRows newtypeRows
      rawLocalWrappers = CF.resolveWrapperIds ctorFacts localKeyIds
      rawHints = SH.extractCheckedHints ds checkedTerm
   in finishLibraryCodegenFacts ctorFacts rawLocalWrappers rawHints importKeys liveIndexed origins

emitClosedCrateLibraryWithDirect ::
  Int ->
  Int ->
  Bool ->
  IntMap Build.DirectWorker ->
  ClosedCrate ->
  Either String ([String], [Codegen.DirectWorkerExport], Set String)
emitClosedCrateLibraryWithDirect importCount logicalExportCount hasOuterFactory directByImport closed =
  emitClosedCrateLibraryWithDirectAndFacts
    []
    []
    IM.empty
    []
    importCount
    logicalExportCount
    hasOuterFactory
    directByImport
    closed

-- Both a library factory and an executable root put import lambdas
-- outside the definition spine. Resolve each slot from its actual binder
-- before walking the spine, keeping its original runtime representation.
eraseWithImports ::
  CF.ConstructorFieldFacts -> IntSet -> [Maybe String] -> IR.CoreExpr -> IR.CoreExpr
eraseWithImports facts locals keys term =
  let go imports frames remaining body = case remaining of
        [] ->
          foldlStrict
            (\inner (n, rep) -> IR.CLam n rep inner)
            (NE.eraseNewtypesWithDefs facts locals imports body)
            frames
        opt : rest -> case body of
          IR.CLam n rep inner ->
            let next = case opt of
                  Nothing -> imports
                  Just key -> case CF.lookupNewtypeWrapper facts key of
                    Nothing -> imports
                    Just _ -> IS.insert (Optimize.nameId n) imports
             in seq next (go next ((n, rep) : frames) rest inner)
          _ -> NE.eraseNewtypesWithDefs facts locals IS.empty term
   in go IS.empty [] keys term

eraseLibraryCore ::
  CF.ConstructorFieldFacts -> Int -> IntMap String -> IntSet -> IR.CoreExpr -> IR.CoreExpr
eraseLibraryCore facts count keys locals term =
  if CF.nullNewtypes facts
    then term
    else
      let ordinary = NE.eraseNewtypesWithDefs facts locals IS.empty term
          factory = eraseWithImports facts locals (map (\i -> IM.lookup i keys) (range 0 (count - 1)))
       in if count <= 0
            then ordinary
            else case term of
              IR.CLet f rep rhs body ->
                case matchPair2 body of
                  Just (IR.CCon "()", IR.CVar used) ->
                    if Optimize.eqName f used then IR.CLet f rep (factory rhs) body else ordinary
                  _ -> ordinary
              _ -> case matchPair2 term of
                Just (IR.CCon "()", rhs) ->
                  IR.CApp (IR.CApp (IR.CCon "(,)") (IR.CCon "()")) (factory rhs)
                _ -> ordinary

emitClosedCrateLibraryWithDirectAndFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  IntMap String ->
  [(String, Int)] ->
  Int ->
  Int ->
  Bool ->
  IntMap Build.DirectWorker ->
  ClosedCrate ->
  Either String ([String], [Codegen.DirectWorkerExport], Set String)
emitClosedCrateLibraryWithDirectAndFacts strictRows newtypeRows importKeys localKeyIds importCount logicalCount outer direct closed =
  emitClosedCrateLibraryWithDirectAndFactsExporting strictRows newtypeRows importKeys localKeyIds importCount logicalCount outer True direct closed

emitClosedCrateLibraryWithDirectAndFactsExporting ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  IntMap String ->
  [(String, Int)] ->
  Int ->
  Int ->
  Bool ->
  Bool ->
  IntMap Build.DirectWorker ->
  ClosedCrate ->
  Either String ([String], [Codegen.DirectWorkerExport], Set String)
emitClosedCrateLibraryWithDirectAndFactsExporting strictRows newtypeRows importKeys localKeyIds importCount logicalCount outer exportDirect direct closed = do
  prepared <- prepareClosedCrateLibraryWithDirectAndFactsExporting strictRows newtypeRows importKeys localKeyIds importCount logicalCount outer exportDirect direct closed
  emitPreparedLibrary prepared

prepareClosedCrateLibraryWithDirectAndFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  IntMap String ->
  [(String, Int)] ->
  Int ->
  Int ->
  Bool ->
  IntMap Build.DirectWorker ->
  ClosedCrate ->
  Either String Native.PreparedNativeUnit
prepareClosedCrateLibraryWithDirectAndFacts strictRows newtypeRows importKeys localKeyIds importCount logicalCount outer direct closed =
  prepareClosedCrateLibraryWithDirectAndFactsExporting strictRows newtypeRows importKeys localKeyIds importCount logicalCount outer True direct closed

prepareClosedCrateLibraryWithDirectAndFactsExporting ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  IntMap String ->
  [(String, Int)] ->
  Int ->
  Int ->
  Bool ->
  Bool ->
  IntMap Build.DirectWorker ->
  ClosedCrate ->
  Either String Native.PreparedNativeUnit
prepareClosedCrateLibraryWithDirectAndFactsExporting
  strictRows
  newtypeRows
  importKeys
  localKeyIds
  importCount
  logicalExportCount
  hasOuterFactory
  exportDirectWorkers
  directByImport
  (ClosedCrate layout checked names) = do
    case layout of
      ExportLayout _ _ _ Nothing -> Right ()
      ExportLayout _ _ _ (Just known) ->
        ensure
          (eqList eqString (S.toList known) names)
          "native crate type-name census differs from actual checked code"
    let ds = fst (checkedParts checked)
    -- Check the declared producer layout against the actual checked wrapper.
    ensure
      (eqList eqString (map D.prettyDeclaration (declarations layout)) (map D.prettyDeclaration ds))
      "native crate producer declaration layout mismatch"
    tags <- crateConstructorTags ds
    case envelope layout of
      Product _ ty paths -> do
        ensure (T.alphaEq ty (Checked.typeOf checked)) "native crate export product type mismatch"
        let prefix = crateSymbol layout
            exportCount = length paths
            checkedTerm = Checked.term checked
            ctorFacts = CF.fromDeclarations ds tags strictRows newtypeRows
            rawLocalWrappers = CF.resolveWrapperIds ctorFacts localKeyIds
            trackedIds = IM.keysSet rawLocalWrappers
            rawErased = X.erase checkedTerm
            localNewtypeIds = CF.resolveNewtypeWrapperIds ctorFacts localKeyIds
            erased = eraseLibraryCore ctorFacts importCount importKeys localNewtypeIds rawErased
            optPair =
              seq
                ctorFacts
                ( seq
                    rawLocalWrappers
                    ( seq
                        trackedIds
                        (Optimize.optimizeCheckedWithProtectedOrigins trackedIds erased)
                    )
                )
            optimized = fst optPair
            origins = snd optPair
        unwrapped <- if importCount <= 0 then Right optimized else unwrapFactoryWrapper optimized
        (importNames, rawBody) <- stripOuterAbs importCount unwrapped
        let lifted = liftExportLeaves logicalExportCount hasOuterFactory rawBody
            body = fst lifted
            exportSlots = if exportDirectWorkers then snd lifted else []
            effectivePaths = if importCount <= 0 then paths else [(0, [])]
            live = if importCount <= 0 then S.empty else Optimize.free body
            indexed = zip (range 0 (importCount - 1)) importNames
            liveIndexed = filter (\(_, name) -> S.member Optimize.compareName name live) indexed
            importSlots = IM.fromList (map (\(i, name) -> (Optimize.nameId name, i)) liveIndexed)
            directMap =
              IM.fromList
                ( mapMaybe
                    ( \(i, name) -> case IM.lookup i directByImport of
                        Nothing -> Nothing
                        Just dw -> Just (Optimize.nameId name, dw)
                    )
                    liveIndexed
                )
            bindings = Native.NativeBindings importSlots IM.empty directMap IM.empty
            codegenFacts =
              finishLibraryCodegenFacts
                ctorFacts
                rawLocalWrappers
                IM.empty
                importKeys
                liveIndexed
                origins
            prepared = Native.prepareBody body tags (LLVM.entryFamilies ds) codegenFacts bindings
            plan = Native.LibraryEntry prefix importCount exportCount (map fst liveIndexed) effectivePaths exportSlots
        Right (Native.PreparedNativeUnit prepared plan)

emitPreparedLibrary ::
  Native.PreparedNativeUnit ->
  Either String ([String], [Codegen.DirectWorkerExport], Set String)
emitPreparedLibrary (Native.PreparedNativeUnit (Native.NativeBody body tags plans families facts (Native.NativeBindings slots factories direct fallbacks)) plan) =
  case plan of
    Native.LibraryEntry prefix importCount exportCount liveSlots paths exportSlots -> do
      let globals = IM.map (importSlotExpr prefix importCount exportCount) slots
          static = Build.staticBindingsWithDirect globals factories direct fallbacks
      (entry, llvm, exportedDirect, usedDirect) <-
        Codegen.generatePreparedProgramWithDirectFamiliesFacts facts static families prefix exportSlots False S.empty tags plans body
      Right
        ( chunks
            ( concat
                [ crateHeader,
                  llvm,
                  [LLVM.abiDeclaration, LLVM.rootsDeclaration],
                  libraryAdapter prefix importCount exportCount liveSlots entry paths
                ]
            ),
          exportedDirect,
          usedDirect
        )
    _ -> Left "native library emitter expected a library entry"

crateParameters selected term ty = case selected of
  [] -> Right ([], ty)
  (layout, key) : rest -> case exportRows layout of
    ExportRows rows byKey byDecl -> case M.lookup compareString key byKey of
      Nothing -> Left ("native crate does not export " ++ key)
      Just d -> case IM.lookup (V.toInt d) byDecl of
        Nothing -> Left "native crate export slot missing"
        Just slot -> case (snd (V.at rows slot), term, ty) of
          ((_, hint, expected), XAbs binder annotation body, XArrow parameter result) -> do
            ensure
              (eqString (X.nameHint binder) hint && T.alphaEq expected annotation && T.alphaEq expected parameter)
              ("native crate import wrapper type or name mismatch: " ++ key)
            (later, answer) <- crateParameters rest body result
            Right ((crateSymbol layout, V.toInt slot) : later, answer)
          _ -> Left "native crate root lost its checked import arrow"

emitCrateProgram :: [(ExportLayout, String)] -> Checked.CheckedTerm -> Either String [String]
emitCrateProgram = emitCrateRoot (\_ -> Right ())

emitCrateExecutable :: [(ExportLayout, String)] -> Checked.CheckedTerm -> Either String [String]
emitCrateExecutable = emitCrateRoot T.checkExecutableType

emitCrateExecutableWithFactories :: [(ExportLayout, String, Int)] -> Checked.CheckedTerm -> Either String [String]
emitCrateExecutableWithFactories selected =
  emitCrateExecutableWithDirectFallbacks selected [] M.empty

emitCrateExecutableWithDirectFallbacks ::
  [(ExportLayout, String, Int)] ->
  [(String, Int)] ->
  Map String [(Int, Int)] ->
  Checked.CheckedTerm ->
  Either String [String]
emitCrateExecutableWithDirectFallbacks = emitCrateRootWithDirectFallbacks T.checkExecutableType

emitCrateExecutableWithDirectFallbacksAndFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  [(String, Int)] ->
  [(ExportLayout, String, Int)] ->
  [(String, Int)] ->
  Map String [(Int, Int)] ->
  Checked.CheckedTerm ->
  Either String [String]
emitCrateExecutableWithDirectFallbacksAndFacts strictRows newtypeRows localKeyIds =
  emitCrateExecutableWithDirectWorkersAndFacts strictRows newtypeRows localKeyIds IM.empty

prepareCrateExecutableWithDirectWorkersAndFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  [(String, Int)] ->
  IntMap Build.DirectWorker ->
  [(ExportLayout, String, Int)] ->
  [(String, Int)] ->
  Map String [(Int, Int)] ->
  Checked.CheckedTerm ->
  Either String Native.PreparedNativeUnit
prepareCrateExecutableWithDirectWorkersAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers =
  prepareCrateRootWithDirectFallbacksAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers T.checkExecutableType

emitCrateExecutableWithDirectWorkersAndFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  [(String, Int)] ->
  IntMap Build.DirectWorker ->
  [(ExportLayout, String, Int)] ->
  [(String, Int)] ->
  Map String [(Int, Int)] ->
  Checked.CheckedTerm ->
  Either String [String]
emitCrateExecutableWithDirectWorkersAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers =
  emitCrateRootWithDirectFallbacksAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers T.checkExecutableType

emitCrateRoot :: (XType -> Either String ()) -> [(ExportLayout, String)] -> Checked.CheckedTerm -> Either String [String]
emitCrateRoot validate selected = emitCrateRootWithFactories validate (map (\(layout, key) -> (layout, key, 0)) selected)

emitCrateRootWithFactories :: (XType -> Either String ()) -> [(ExportLayout, String, Int)] -> Checked.CheckedTerm -> Either String [String]
emitCrateRootWithFactories validate selected = emitCrateRootWithDirectFallbacks validate selected [] M.empty

emitCrateRootWithDirectFallbacks ::
  (XType -> Either String ()) ->
  [(ExportLayout, String, Int)] ->
  [(String, Int)] ->
  Map String [(Int, Int)] ->
  Checked.CheckedTerm ->
  Either String [String]
emitCrateRootWithDirectFallbacks = emitCrateRootWithDirectFallbacksAndFacts [] [] [] IM.empty

-- Only route a root-executable local binding through static direct workers
-- when every occurrence is a saturated application. Unsaturated uses need
-- normal closure capture, which staticExcluded intentionally omits.
saturatedDirectOnly :: IntMap Build.DirectWorker -> IR.CoreExpr -> IntMap Build.DirectWorker
saturatedDirectOnly initial root =
  if IM.null initial
    then IM.empty
    else
      let dropVar m n = IM.delete (Optimize.nameId n) m
          go m work = case work of
            [] -> m
            expr : rest ->
              if IM.null m
                then IM.empty
                else case expr of
                  IR.CVar n -> go (dropVar m n) rest
                  IR.CApp _ _ -> case Optimize.applications expr of
                    (IR.CVar n, args) -> case IM.lookup (Optimize.nameId n) m of
                      Just dw ->
                        if length args >= Build.directWorkerArity dw
                          then go m (append args rest)
                          else go (dropVar m n) (append args rest)
                      Nothing -> go m (append args rest)
                    (head, args) -> go m (head : append args rest)
                  IR.CLam _ _ b -> go m (b : rest)
                  IR.CLet _ _ rhs b -> go m (rhs : b : rest)
                  IR.CLetRec defs b -> go m (foldr (\(_, _, rhs) acc -> rhs : acc) (b : rest) defs)
                  IR.CJoin _ _ _ rhs b -> go m (rhs : b : rest)
                  IR.CJoinRec _ defs b -> go m (foldr (\(_, _, rhs) acc -> rhs : acc) (b : rest) defs)
                  IR.CJump _ args -> go m (append args rest)
                  IR.CCase s _ _ alts -> go m (s : foldr (\(IR.CoreAlt _ b) acc -> b : acc) rest alts)
                  _ -> go m rest
       in go initial [root]

emitCrateRootWithDirectFallbacksAndFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  [(String, Int)] ->
  IntMap Build.DirectWorker ->
  (XType -> Either String ()) ->
  [(ExportLayout, String, Int)] ->
  [(String, Int)] ->
  Map String [(Int, Int)] ->
  Checked.CheckedTerm ->
  Either String [String]
emitCrateRootWithDirectFallbacksAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers validate selected fallbackStubs factoryFallbacks checked = do
  prepared <-
    prepareCrateRootWithDirectFallbacksAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers validate selected fallbackStubs factoryFallbacks checked
  emitPreparedRoot prepared

prepareCrateRootWithDirectFallbacksAndFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  [(String, Int)] ->
  IntMap Build.DirectWorker ->
  (XType -> Either String ()) ->
  [(ExportLayout, String, Int)] ->
  [(String, Int)] ->
  Map String [(Int, Int)] ->
  Checked.CheckedTerm ->
  Either String Native.PreparedNativeUnit
prepareCrateRootWithDirectFallbacksAndFacts strictRows newtypeRows localKeyIds rawDirectWorkers validate selected fallbackStubs factoryFallbacks checked = do
  let plain = map (\(layout, key, _) -> (layout, key)) selected
      arities = map (\(_, _, arity) -> arity) selected
      parts = checkedParts checked
      ds = fst parts
      body = snd parts
      layouts = M.fromList compareString (map (\entry -> (identity (fst entry), fst entry)) plain)
      declarationsByName = M.fromList compareString (map (\d -> (D.datatypeName d, D.prettyDeclaration d)) ds)
      agrees d = case M.lookup compareString (D.datatypeName d) declarationsByName of
        Nothing -> False
        Just actual -> eqString actual (D.prettyDeclaration d)
  ensure
    (length plain == S.size (S.fromList compareString (map snd plain)))
    "duplicate native crate import"
  ensure
    (all (\layout -> all agrees (declarations layout)) (M.elems layouts))
    "native crate dependency datatype layout mismatch"
  tags <- crateConstructorTags ds
  (imports, result) <- crateParameters plain body (Checked.typeOf checked)
  validate result
  let checkedTerm = Checked.term checked
      ctorFacts = CF.fromDeclarations ds tags strictRows newtypeRows
      rawLocalWrappers = CF.resolveWrapperIds ctorFacts localKeyIds
      trackedIds = IS.union (IM.keysSet rawLocalWrappers) (IM.keysSet rawDirectWorkers)
      rawErased = X.erase checkedTerm
      localNewtypeIds = CF.resolveNewtypeWrapperIds ctorFacts localKeyIds
      erased =
        if CF.nullNewtypes ctorFacts
          then rawErased
          else eraseWithImports ctorFacts localNewtypeIds (map (\p -> Just (snd p)) plain) rawErased
      optPair =
        seq
          ctorFacts
          ( seq
              rawLocalWrappers
              ( seq
                  trackedIds
                  (Optimize.optimizeCheckedWithProtectedOrigins trackedIds erased)
              )
          )
      optimized = fst optPair
      origins = snd optPair
      directMap =
        if IM.null rawDirectWorkers
          then IM.empty
          else
            foldlStrict
              ( \acc (newId, origId) ->
                  case IM.lookup origId rawDirectWorkers of
                    Nothing -> acc
                    Just dw -> let next = IM.insert newId dw acc in seq next next
              )
              IM.empty
              (IM.toList origins)
      codegenFacts =
        finishLibraryCodegenFacts
          ctorFacts
          rawLocalWrappers
          IM.empty
          IM.empty
          []
          origins
      root term factories fallbacks getters initializers stubs arguments =
        let direct = saturatedDirectOnly directMap term
            bindings = Native.NativeBindings IM.empty factories direct fallbacks
            prepared = Native.prepareBody term tags (LLVM.entryFamilies ds) codegenFacts bindings
            plan = Native.RootEntry (LLVM.ioType result) getters initializers stubs arguments
         in Native.PreparedNativeUnit prepared plan
  if all (\arity -> arity == 0) arities
    then Right (root optimized IM.empty IM.empty (map crateSymbol (M.elems layouts)) [] [] imports)
    else do
      (binders, stripped) <- stripOuterAbs (length plain) optimized
      let rows = zip binders (zip imports arities)
          split = partition (\(_, (_, arity)) -> arity == 0) rows
          zeroRows = fst split
          factoryRows = snd split
          zeroImports = map (\(_, (imp, _)) -> imp) zeroRows
          getSymbols = S.toList (S.fromList compareString (map fst zeroImports))
          initSymbols = S.toList (S.fromList compareString (map (\(_, ((sym, _), _)) -> sym) factoryRows))
          factoryMap =
            IM.fromList
              ( map
                  ( \(binder, ((sym, _), arity)) ->
                      (Optimize.nameId binder, (sym, arity))
                  )
                  factoryRows
              )
          fallbackMap =
            IM.fromList
              ( mapMaybe
                  ( \(binder, ((sym, _), _)) ->
                      case M.lookup compareString sym factoryFallbacks of
                        Nothing -> Nothing
                        Just pairs -> if null pairs then Nothing else Just (Optimize.nameId binder, pairs)
                  )
                  factoryRows
              )
          finalTerm = IR.mkLam (map (\n -> (n, IR.RepPtr)) (map fst zeroRows)) stripped
      Right (root finalTerm factoryMap fallbackMap getSymbols initSymbols fallbackStubs zeroImports)

emitPreparedRoot :: Native.PreparedNativeUnit -> Either String [String]
emitPreparedRoot (Native.PreparedNativeUnit (Native.NativeBody term tags plans families facts (Native.NativeBindings slots factories direct fallbacks)) plan) =
  case plan of
    Native.RootEntry executeIO getters initializers stubs imports -> do
      let static = Build.staticBindingsWithDirect IM.empty factories direct fallbacks
      ensure (IM.null slots) "native root entry cannot contain library import slots"
      generated <- Codegen.generatePreparedProgramWithStaticFamiliesFacts facts static families False S.empty tags plans term
      Right
        ( chunks
            ( concat
                [ crateHeader,
                  snd generated,
                  rootAdapter getters initializers stubs (fst generated) imports executeIO
                ]
            )
        )
    _ -> Left "native root emitter expected an executable entry"

libraryAdapter :: String -> Int -> Int -> [Int] -> String -> [(Int, [Int])] -> [String]
libraryAdapter prefix importCount exportCount liveSlots entry paths =
  let gTy = globalsType importCount exportCount
      startCheck =
        if importCount <= 0
          then []
          else
            [ "  %bad = icmp eq ptr %imports, null",
              "  br i1 %bad, label %cycle, label %register",
              "register:"
            ]
      copyImport i =
        [ "  %imp.src." ++ showInt i ++ " = getelementptr ptr, ptr %imports, i64 " ++ showInt i,
          "  %imp.val." ++ showInt i ++ " = load ptr, ptr %imp.src." ++ showInt i ++ ", align 8",
          "  %imp.dst."
            ++ showInt i
            ++ " = getelementptr inbounds "
            ++ gTy
            ++ ", ptr @"
            ++ prefix
            ++ "_globals, i32 0, i32 1, i64 "
            ++ showInt i,
          "  store ptr %imp.val." ++ showInt i ++ ", ptr %imp.dst." ++ showInt i ++ ", align 8"
        ]
      getterEntry =
        if importCount <= 0
          then
            [ "  %initialized = call ptr @" ++ prefix ++ "_init(ptr null)",
              "  %valid = icmp ult i64 %index, " ++ showInt exportCount,
              "  br i1 %valid, label %read, label %invalid"
            ]
          else
            [ "  %state = load i32, ptr @" ++ prefix ++ "_state, align 4",
              "  %ready = icmp eq i32 %state, 2",
              "  br i1 %ready, label %bounds, label %invalid",
              "bounds:",
              "  %valid = icmp ult i64 %index, " ++ showInt exportCount,
              "  br i1 %valid, label %read, label %invalid"
            ]
   in concat
        [ [ "@" ++ prefix ++ "_globals = private global " ++ gTy ++ " zeroinitializer, align 16",
            "@" ++ prefix ++ "_state = private global i32 0, align 4",
            "declare void @llvm.trap()",
            "define dso_local ptr @" ++ prefix ++ "_init(ptr %imports) {",
            "entry:",
            "  %state = load i32, ptr @" ++ prefix ++ "_state, align 4",
            "  switch i32 %state, label %cycle [ i32 0, label %start i32 2, label %done ]",
            "cycle:",
            "  call void @llvm.trap()",
            "  unreachable",
            "start:"
          ],
          startCheck,
          [ "  store i32 1, ptr @" ++ prefix ++ "_state, align 4",
            LLVM.abiCall,
            "  %globals.end = getelementptr " ++ gTy ++ ", ptr @" ++ prefix ++ "_globals, i64 1",
            "  call void @mlf_register_roots(ptr @" ++ prefix ++ "_globals, ptr %globals.end)"
          ],
          concatMap copyImport liveSlots,
          [ "  %root = call ptr " ++ entry ++ "(ptr null, ptr null)",
            "  %root.slot = getelementptr inbounds " ++ gTy ++ ", ptr @" ++ prefix ++ "_globals, i32 0, i32 0",
            "  store ptr %root, ptr %root.slot, align 8"
          ],
          concatMap (slotCode prefix gTy) paths,
          [ "  store i32 2, ptr @" ++ prefix ++ "_state, align 4",
            "  br label %done",
            "done:",
            "  %out.slot = getelementptr inbounds " ++ gTy ++ ", ptr @" ++ prefix ++ "_globals, i32 0, i32 0",
            "  %out = load ptr, ptr %out.slot, align 8",
            "  ret ptr %out",
            "}",
            "define dso_local ptr @" ++ prefix ++ "_get(i64 %index) {",
            "entry:"
          ],
          getterEntry,
          [ "invalid:",
            "  call void @llvm.trap()",
            "  unreachable",
            "read:",
            "  %slot = getelementptr inbounds " ++ gTy ++ ", ptr @" ++ prefix ++ "_globals, i32 0, i32 2, i64 %index",
            "  %value = load ptr, ptr %slot, align 8",
            "  ret ptr %value",
            "}"
          ]
        ]

slotCode :: String -> String -> (Int, [Int]) -> [String]
slotCode prefix gTy (slot, path) =
  let local = "%export" ++ showInt slot
      steps =
        zipWith
          ( \depth branch ->
              "  "
                ++ local
                ++ "_"
                ++ showInt depth
                ++ " = call ptr @mlf_field(ptr "
                ++ (if depth == 0 then "%root" else local ++ "_" ++ showInt (depth - 1))
                ++ ", i64 "
                ++ showInt branch
                ++ ")"
          )
          (range 0 (length path - 1))
          path
      value = if null path then "%root" else local ++ "_" ++ showInt (length path - 1)
   in append
        steps
        [ "  "
            ++ local
            ++ "_slot = getelementptr inbounds "
            ++ gTy
            ++ ", ptr @"
            ++ prefix
            ++ "_globals, i32 0, i32 2, i64 "
            ++ showInt slot,
          "  store ptr " ++ value ++ ", ptr " ++ local ++ "_slot, align 8"
        ]

fallbackStubCode :: Int -> (String, Int) -> [String]
fallbackStubCode idx (sym, arity) =
  let paramRegs = map (\i -> "%p" ++ showInt i) (range 0 (arity - 1))
      formals = intercalate ", " (map (\r -> "ptr " ++ r) paramRegs)
      applyStep isFinal fn regIdx args =
        let prefix = if isFinal then "tail call ptr " else "call ptr "
         in case args of
              [] -> (fn, [])
              [a0] ->
                let out = "%r" ++ showInt regIdx
                 in (out, ["  " ++ out ++ " = " ++ prefix ++ "@mlf_apply1(ptr " ++ fn ++ ", ptr " ++ a0 ++ ")"])
              [a0, a1] ->
                let out = "%r" ++ showInt regIdx
                 in (out, ["  " ++ out ++ " = " ++ prefix ++ "@mlf_apply2(ptr " ++ fn ++ ", ptr " ++ a0 ++ ", ptr " ++ a1 ++ ")"])
              [a0, a1, a2] ->
                let out = "%r" ++ showInt regIdx
                 in (out, ["  " ++ out ++ " = " ++ prefix ++ "@mlf_apply3(ptr " ++ fn ++ ", ptr " ++ a0 ++ ", ptr " ++ a1 ++ ", ptr " ++ a2 ++ ")"])
              [a0, a1, a2, a3] ->
                let out = "%r" ++ showInt regIdx
                 in (out, ["  " ++ out ++ " = " ++ prefix ++ "@mlf_apply4(ptr " ++ fn ++ ", ptr " ++ a0 ++ ", ptr " ++ a1 ++ ", ptr " ++ a2 ++ ", ptr " ++ a3 ++ ")"])
              _ ->
                let first = applyStep False fn regIdx (take 4 args)
                    rest = applyStep isFinal (fst first) (regIdx + 1) (drop 4 args)
                 in (fst rest, append (snd first) (snd rest))
      applied = applyStep True "%fn" 0 paramRegs
   in concat
        [ [ "define dso_local ptr " ++ sym ++ "(" ++ formals ++ ") {",
            "entry:",
            "  %fb.slot = getelementptr ptr, ptr @mlf_direct_fallback, i64 " ++ showInt idx,
            "  %fn = load ptr, ptr %fb.slot, align 8"
          ],
          snd applied,
          ["  ret ptr " ++ fst applied, "}"]
        ]

rootAdapter :: [String] -> [String] -> [(String, Int)] -> String -> [(String, Int)] -> Bool -> [String]
rootAdapter getSymbols initSymbols fallbackStubs entry imports executeIO =
  let fbCount = length fallbackStubs
      fbGlobals =
        if fbCount == 0
          then []
          else
            [ LLVM.rootsDeclaration,
              "@mlf_direct_fallback = private global [" ++ showInt fbCount ++ " x ptr] zeroinitializer, align 8"
            ]
      fbRegister =
        if fbCount == 0
          then []
          else
            [ "  %fb.end = getelementptr [" ++ showInt fbCount ++ " x ptr], ptr @mlf_direct_fallback, i64 1",
              "  call void @mlf_register_roots(ptr @mlf_direct_fallback, ptr %fb.end)"
            ]
      fbDefs = concat (zipWith fallbackStubCode (range 0 (fbCount - 1)) fallbackStubs)
   in concat
        [ [LLVM.abiDeclaration],
          fbGlobals,
          map (\prefix -> "declare dso_local ptr @" ++ prefix ++ "_get(i64)") getSymbols,
          map (\prefix -> "declare dso_local ptr @" ++ prefix ++ "_init(ptr)") initSymbols,
          fbDefs,
          [ "define dso_local ptr @mlf_entry() {",
            "entry:",
            LLVM.abiCall
          ],
          fbRegister,
          ["  %wrapper = call ptr " ++ entry ++ "(ptr null, ptr null)"],
          concat
            ( zipWith
                ( \index (prefix, slot) ->
                    [ "  %import" ++ showInt index ++ " = call ptr @" ++ prefix ++ "_get(i64 " ++ showInt slot ++ ")",
                      "  %apply"
                        ++ showInt index
                        ++ " = call ptr @mlf_application(ptr "
                        ++ (if index == 0 then "%wrapper" else "%apply" ++ showInt (index - 1))
                        ++ ", ptr %import"
                        ++ showInt index
                        ++ ")"
                    ]
                )
                (range 0 (length imports - 1))
                imports
            ),
          [ "  %result = call ptr @mlf_force(ptr "
              ++ (if null imports then "%wrapper" else "%apply" ++ showInt (length imports - 1))
              ++ ")",
            "  ret ptr %result",
            "}",
            "define dso_local i32 @main(i32 %argc, ptr %argv) {",
            "entry:",
            "  call void @mlf_set_args(i32 %argc, ptr %argv)",
            "  %root = call ptr @mlf_entry()",
            "  %status = call i32 @mlf_run(ptr %root, i64 " ++ (if executeIO then "1" else "0") ++ ")",
            "  ret i32 %status",
            "}"
          ]
        ]
