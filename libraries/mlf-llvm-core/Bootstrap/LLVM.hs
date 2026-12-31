-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.LLVM (emitLLVM, emitLLVMIO, emitLLVMChunks, emitLLVMIOChunks, ioType, dataConstructors, constructorEntry, entryConstructors, entryFamilies, emitEntry, emitEntryChunks, emitCheckedChunks, emitCheckedChunksWithNewtypes, emitCheckedChunksWithFacts, entryCode, runtimeAbi, abiDeclaration, abiCall, rootsDeclaration, PreparedEntry, prepareChecked, prepareCheckedWithNewtypes, prepareCheckedWithFacts, prepareCheckedProfiled, prepareCheckedWithNewtypesProfiled, prepareCheckedWithFactsProfiled, emitPreparedChunks, preparedNativeUnit, demandNativeUnit, preparedKey, checkedInputKey, checkedInputKeyWithNewtypes, checkedInputKeyWithFacts, crateInputKey, crateInputKeyWithNewtypes, crateInputKeyWithFacts, canonicalErasedKey) where

import qualified Bootstrap.Data as D
import qualified Bootstrap.Host as Host
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Analysis as Analysis
import qualified Bootstrap.LLVM.Build as Build
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.NewtypeErasure as NE
import qualified Bootstrap.LLVM.Optimize as Optimize
import qualified Bootstrap.LLVM.ScalarHint as ScalarHint
import qualified Bootstrap.LLVM.StrictWrappers as Wrappers
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.Native.Prepare as Native
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as Set
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Syntax as X
import MLF.Primitive

emitLLVM :: XTerm -> Either String String
emitLLVM term = emitEntry False term

emitLLVMIO :: XTerm -> Either String String
emitLLVMIO term = emitEntry True term

emitLLVMChunks :: XTerm -> Either String [String]
emitLLVMChunks term = emitEntryChunks False term

emitLLVMIOChunks :: XTerm -> Either String [String]
emitLLVMIOChunks term = emitEntryChunks True term

ioType :: XType -> Bool
ioType ty =
  case ty of
    XForall variable bound body -> ioType body
    XCon name [argument] -> eqString name "IO"
    _ -> False

dataConstructors :: DataDecl -> [ConstructorDecl]
dataConstructors declaration =
  case declaration of
    DataDecl name parameters constructors -> constructors
    DataDeclK name parameters constructors -> constructors

constructorEntry :: Int -> ConstructorDecl -> (String, (Int, Int))
constructorEntry index (ConstructorDecl name fields) = (name, (index, L.length fields))

emitEntry :: Bool -> XTerm -> Either String String
emitEntry requireIO term = L.mapEither L.concatStrings (emitEntryChunks requireIO term)

-- Keep the module as output chunks for the executable driver. Streaming these
-- through IO bounds temporary String copies and permits runtime collection.
emitEntryChunks :: Bool -> XTerm -> Either String [String]
emitEntryChunks requireIO term =
  case Checked.check term of
    Left error -> Left ("LLVM target verification failed: " ++ error)
    Right checked -> emitCheckedChunks requireIO checked

-- Only an opaque successful check can enter this path. Raw xMLF entry points
-- above always check, including terms deserialized from outside the compiler.
emitCheckedChunks :: Bool -> Checked.CheckedTerm -> Either String [String]
emitCheckedChunks = emitCheckedChunksWithFacts [] []

emitCheckedChunksWithNewtypes :: [(String, String, String)] -> Bool -> Checked.CheckedTerm -> Either String [String]
emitCheckedChunksWithNewtypes = emitCheckedChunksWithFacts []

emitCheckedChunksWithFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  Bool ->
  Checked.CheckedTerm ->
  Either String [String]
emitCheckedChunksWithFacts strictRows newtypeRows requireIO checked =
  do
    prepared <- prepareCheckedWithFacts strictRows newtypeRows requireIO checked
    emitPreparedChunks prepared

-- The constructor remains private: a cached emission query can only prepare
-- runtime code from an independently checked term, and cannot replace its
-- erased program while retaining the successful check.
data PreparedEntry = PreparedEntry Bool [[String]] Native.NativeBody

preparedNativeUnit :: PreparedEntry -> Native.PreparedNativeUnit
preparedNativeUnit (PreparedEntry executeIO _ body) =
  Native.PreparedNativeUnit body (Native.FusedEntry executeIO)

-- Diagnostic demand, deliberately absent from ordinary emission. Forcing
-- Right/PreparedEntry alone would charge lazy optimization to LLVM output.
demandName (XName identity hint) = seq identity (seq (stringLength hint) ())

demandRep rep = case rep of
  IR.RepPtr -> ()
  IR.RepInt -> ()
  IR.RepDouble -> ()
  IR.RepBool -> ()

demandJoinKind kind = case kind of
  IR.JoinPure -> ()
  IR.JoinST -> ()
  IR.JoinIO -> ()

demandList force values = case values of
  [] -> ()
  value : rest -> seq (force value) (demandList force rest)

demandPattern pattern = case pattern of
  XConstructorPattern name names ->
    seq
      (stringLength name)
      (demandList (\optional -> case optional of Nothing -> (); Just n -> demandName n) names)
  XDefaultPattern name -> case name of Nothing -> (); Just n -> demandName n

demandErased term = case term of
  IR.CVar name -> demandName name
  IR.CLam name rep body ->
    seq (demandName name) (seq (demandRep rep) (demandErased body))
  IR.CApp function argument ->
    seq (demandErased function) (demandErased argument)
  IR.CLet name rep value body ->
    seq (demandName name) (seq (demandRep rep) (seq (demandErased value) (demandErased body)))
  IR.CLetRec definitions body ->
    seq
      ( demandList
          ( \(name, rep, value) ->
              seq (demandName name) (seq (demandRep rep) (demandErased value))
          )
          definitions
      )
      (demandErased body)
  IR.CJoin kind name params rhs body ->
    seq
      (demandJoinKind kind)
      ( seq
          (demandName name)
          ( seq
              (demandList (\(rep, p) -> seq (demandRep rep) (demandName p)) params)
              (seq (demandErased rhs) (demandErased body))
          )
      )
  IR.CJoinRec kind definitions body ->
    seq
      (demandJoinKind kind)
      ( seq
          ( demandList
              ( \(name, params, rhs) ->
                  seq
                    (demandName name)
                    ( seq
                        (demandList (\(rep, p) -> seq (demandRep rep) (demandName p)) params)
                        (demandErased rhs)
                    )
              )
              definitions
          )
          (demandErased body)
      )
  IR.CJump name arguments ->
    seq (demandName name) (demandList demandErased arguments)
  IR.CCase subject binder resRep alternatives ->
    seq
      (demandErased subject)
      ( seq
          (case binder of Nothing -> (); Just n -> demandName n)
          ( seq
              (demandRep resRep)
              ( demandList
                  ( \(IR.CoreAlt pattern body) ->
                      seq (demandPattern pattern) (demandErased body)
                  )
                  alternatives
              )
          )
      )
  IR.CInt value -> seq value ()
  IR.CDouble value -> seq value ()
  IR.CBool value -> seq value ()
  IR.CString value -> seq (stringLength value) ()
  IR.CPrim value -> seq value ()
  IR.CHole value -> seq value ()
  IR.CCon value -> seq (stringLength value) ()

demandScalarHint :: ScalarHint.ScalarHint -> ()
demandScalarHint hint =
  case hint of
    ScalarHint.HintInt -> ()
    ScalarHint.HintBool -> ()
    ScalarHint.HintDouble -> ()
    ScalarHint.HintImmCtor -> ()
    ScalarHint.HintSingleProd ctor arity -> seq (stringLength ctor) (seq arity ())

demandHintMap :: IntMap ScalarHint.ScalarHint -> ()
demandHintMap hints =
  IM.foldlWithKey (\acc k v -> seq acc (seq k (demandScalarHint v))) () hints

demandFields :: [()] -> ()
demandFields = demandList (\unit -> unit)

demandIntEntries :: forall a. (a -> ()) -> IntMap a -> ()
demandIntEntries force = IM.foldlWithKey (\acc k v -> seq acc (seq k (force v))) ()

demandStringEntries :: forall a. (a -> ()) -> Map String a -> ()
demandStringEntries force = M.foldlWithKey (\acc k v -> seq acc (seq (stringLength k) (force v))) ()

demandPair (a, b) = seq a (seq b ())

demandSymbol (name, arity) = seq (stringLength name) (seq arity ())

demandWrapper (name, bits) = seq (stringLength name) (demandList (\bit -> seq bit ()) bits)

demandNativeFacts facts =
  let constructors = WW.cgfConstructorFacts facts
      info (IR.ConInfo arity bits reps) =
        seq arity (seq (demandList (\bit -> seq bit ()) bits) (demandList demandRep reps))
   in demandFields
        [ demandStringEntries info (IR.conTableInfos (CF.conTable constructors)),
          demandStringEntries (demandList (\bit -> seq bit ())) (CF.declaredFactMap constructors),
          demandStringEntries demandWrapper (CF.wrapperMap constructors),
          demandList stringLength (Set.toList (CF.erasedNewtypeCtors constructors)),
          demandIntEntries demandWrapper (WW.cgfStrictWrappers facts),
          demandHintMap (WW.cgfScalarHints facts)
        ]

demandNativeBindings (Native.NativeBindings slots factories direct fallbacks) =
  let worker (Build.DirectWorker symbol arity order) =
        seq (demandSymbol (symbol, arity)) (demandList (\n -> seq n ()) order)
   in demandFields
        [ demandIntEntries (\slot -> seq slot ()) slots,
          demandIntEntries demandSymbol factories,
          demandIntEntries worker direct,
          demandIntEntries (demandList demandPair) fallbacks
        ]

demandNativeEntry plan = case plan of
  Native.FusedEntry execute -> seq execute ()
  Native.LibraryEntry prefix imports exports live paths slots ->
    demandFields
      [ seq (stringLength prefix) (seq imports (seq exports ())),
        demandList (\index -> seq index ()) live,
        demandList (\(slot, path) -> seq slot (demandList (\step -> seq step ()) path)) paths,
        demandList (\(slot, name) -> seq slot (demandName name)) slots
      ]
  Native.RootEntry execute getters initializers stubs arguments ->
    demandFields
      [ seq execute (),
        demandList stringLength getters,
        demandList stringLength initializers,
        demandList demandSymbol stubs,
        demandList demandSymbol arguments
      ]

-- Profiling must charge the complete shared preparation to the same phase
-- for both emitters. Keep these traversals out of unprofiled builds.
demandNativeUnit :: Native.PreparedNativeUnit -> ()
demandNativeUnit (Native.PreparedNativeUnit (Native.NativeBody term constructors plans families facts bindings) entry) =
  let dispatch (tag, width, plan) =
        seq
          tag
          ( seq
              width
              ( case plan of
                  Build.BinaryCase a b -> seq a (seq b ())
                  Build.NullaryAndHeap immediate -> seq immediate ()
                  _ -> ()
              )
          )
   in demandFields
        [ demandStringEntries demandPair constructors,
          M.foldlWithKey (\acc k v -> seq acc (seq k (dispatch v))) () plans,
          demandStringEntries demandPair families,
          demandNativeFacts facts,
          demandNativeBindings bindings,
          demandNativeEntry entry,
          demandErased term
        ]

demandPrepared prepared = demandNativeUnit (preparedNativeUnit prepared)

prepareCheckedProfiled = prepareCheckedWithFactsProfiled [] []

prepareCheckedWithNewtypesProfiled = prepareCheckedWithFactsProfiled []

prepareCheckedWithFactsProfiled strictRows newtypeRows profile requireIO checked =
  Host.phaseValue
    profile
    "optimize_ms"
    (Host.phaseEither demandPrepared)
    (prepareCheckedWithFacts strictRows newtypeRows requireIO checked)

entryConstructors declarations =
  let -- Boundary v3 reserves tags 0..68 for the runtime constructors.
      -- Checked Prelude declarations can precede an entry module's constructors.
      builtins = L.concatMap dataConstructors D.builtinDeclarations
      builtinNames = L.map D.constructorName builtins
      users =
        L.filter
          (\c -> L.not (L.elem eqString (D.constructorName c) builtinNames))
          (L.concatMap dataConstructors declarations)
      all = L.append builtins users
   in M.fromList
        compareString
        (L.zipWith constructorEntry (L.range 0 (L.length all - 1)) all)

-- Keep whole declarations together. A builtin constructor also named by a
-- user declaration makes both families ineligible for representation proofs.
entryFamilies declarations =
  let names d = L.map D.constructorName (dataConstructors d)
      builtins = L.map names D.builtinDeclarations
      users = L.map names declarations
      overlaps =
        Set.intersection
          compareString
          (Set.fromList compareString (L.concat builtins))
          (Set.fromList compareString (L.concat users))
   in L.filter
        (\group -> L.not (L.any (\name -> Set.member compareString name overlaps) group))
        (L.append builtins users)

prepareChecked :: Bool -> Checked.CheckedTerm -> Either String PreparedEntry
prepareChecked = prepareCheckedWithFacts [] []

prepareCheckedWithNewtypes :: [(String, String, String)] -> Bool -> Checked.CheckedTerm -> Either String PreparedEntry
prepareCheckedWithNewtypes = prepareCheckedWithFacts []

prepareCheckedWithFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  Bool ->
  Checked.CheckedTerm ->
  Either String PreparedEntry
prepareCheckedWithFacts strictRows newtypeRows requireIO checked =
  let term = Checked.term checked
   in let ty = Checked.typeOf checked
       in if (requireIO && L.not (ioType ty))
            then Left "program must have type IO a to run"
            else
              let declarations =
                    case term of
                      XWithData ds body -> ds
                      _ -> []
               in let constructors = entryConstructors declarations
                      rawCtorFacts = CF.fromDeclarations declarations constructors strictRows newtypeRows
                      rawErased = X.erase term
                      erased = NE.eraseNewtypesSpine rawCtorFacts rawErased
                      (ctorFacts, rawWrappers) = CF.validateStrictSpine rawCtorFacts erased
                   in seq
                        declarations
                        ( seq
                            ctorFacts
                            ( seq
                                rawWrappers
                                ( seq
                                    (demandErased erased)
                                    ( let (optimized, remappedWrappers) =
                                            if IM.null rawWrappers
                                              then (Optimize.optimizeChecked erased, IM.empty)
                                              else
                                                let (opt, origins) =
                                                      Optimize.optimizeCheckedWithProtectedOrigins (IM.keysSet rawWrappers) erased
                                                    remapped = CF.remapWrapperIds origins rawWrappers
                                                 in seq remapped (opt, remapped)
                                          -- The checked copy is dense. Reserve every original identity,
                                          -- including protected wrappers that erasure may remove.
                                          supply = L.advanceIdentity (Optimize.maxIdentity optimized) 1
                                          owned = Wrappers.optimizeOwned declarations constructors optimized
                                          lowered = case Optimize.runFresh (Optimize.specializeStaticRecursion owned) supply of
                                            (term, next) ->
                                              let fuse = Analysis.fuseProducts ctorFacts (Codegen.familyExhaustiveness families) next
                                               in Analysis.privateProductSpine ctorFacts fuse term
                                          -- Re-verify surviving wrappers against `lowered` so unary `!` constructors
                                          -- erased by Wrappers.optimizeOwned or dead wrappers are never specialized.
                                          finalWrappers = CF.verifyStrictWrappersSpine remappedWrappers lowered
                                          codegenFacts = WW.CodegenFacts ctorFacts finalWrappers IM.empty
                                          families = entryFamilies declarations
                                          body = Native.prepareBody lowered constructors families codegenFacts Native.emptyBindings
                                       in seq finalWrappers (Right (PreparedEntry (ioType ty) families body))
                                    )
                                )
                            )
                        )

emitPreparedChunks :: PreparedEntry -> Either String [String]
emitPreparedChunks (PreparedEntry executeIO _ (Native.NativeBody lowered constructors plans exhaustiveness codegenFacts _)) =
  case Codegen.generatePreparedProgramWithFamiliesFacts codegenFacts exhaustiveness True Set.empty constructors plans lowered of
    Left error -> Left error
    Right (entry, code) ->
      let header = ["; Generated from independently checked xMLF.", "source_filename = \"emlf\"", ""]
          output = L.append header (L.append code (entryCode entry executeIO))
       in Right (L.foldr (\line rest -> line : "\n" : rest) [] output)

runtimePack fields =
  L.concatMapString (\field -> (showInt (stringLength field) ++ (":" ++ field))) fields

runtimeBool :: Bool -> String
runtimeBool value = if value then "true" else "false"

runtimeName (XName identity _) = showInt identity

runtimeOptionalName name =
  case name of
    Nothing -> "none"
    Just n -> runtimePack ["some", runtimeName n]

runtimePattern pattern =
  case pattern of
    XConstructorPattern constructor names ->
      runtimePack
        ["constructor", constructor, runtimePack (L.map runtimeOptionalName names)]
    XDefaultPattern name -> runtimePack ["default", runtimeOptionalName name]

-- Retain lengths beside a tree of fields. Flattening only once avoids copying
-- the entire remaining crate at each nested let, while preserving the exact
-- scalar-length framing used by existing query keys.
data RuntimeKey = RuntimeText String | RuntimeFields Int [RuntimeKey]

runtimeKeyLength key =
  case key of
    RuntimeText text -> stringLength text
    RuntimeFields size _ -> size

runtimeKeyFields fields =
  let size =
        L.foldl
          ( \total field ->
              let length = runtimeKeyLength field
               in (((total + stringLength (showInt length)) + 1) + length)
          )
          0
          fields
   in seq size (RuntimeFields size fields)

runtimeKeyChunks :: RuntimeKey -> [String] -> [String]
runtimeKeyChunks key tail =
  case key of
    RuntimeText text -> text : tail
    RuntimeFields _ fields ->
      L.foldr
        ( \field rest ->
            (showInt (runtimeKeyLength field) ++ ":") : runtimeKeyChunks field rest
        )
        tail
        fields

runtimeJoinKind :: IR.JoinKind -> String
runtimeJoinKind kind =
  case kind of
    IR.JoinPure -> "pure"
    IR.JoinST -> "st"
    IR.JoinIO -> "io"

runtimeRepTag :: IR.RuntimeRep -> String
runtimeRepTag rep =
  case rep of
    IR.RepPtr -> "ptr"
    IR.RepInt -> "int"
    IR.RepDouble -> "double"
    IR.RepBool -> "bool"

runtimeErasedEncoding :: IR.CoreExpr -> RuntimeKey
runtimeErasedEncoding term =
  case term of
    IR.CVar n ->
      runtimeKeyFields
        [RuntimeText "variable", RuntimeText (runtimeName n)]
    IR.CLam n _ body ->
      runtimeKeyFields
        [RuntimeText "lambda", RuntimeText (runtimeName n), runtimeErasedEncoding body]
    IR.CApp f arg ->
      runtimeKeyFields
        [RuntimeText "application", runtimeErasedEncoding f, runtimeErasedEncoding arg]
    IR.CLet n _ rhs body ->
      runtimeKeyFields
        [RuntimeText "let", RuntimeText (runtimeName n), runtimeErasedEncoding rhs, runtimeErasedEncoding body]
    IR.CLetRec definitions body ->
      runtimeKeyFields
        [ RuntimeText "recursive",
          runtimeKeyFields
            ( L.map
                ( \(n, _, rhs) ->
                    runtimeKeyFields
                      [RuntimeText (runtimeName n), runtimeErasedEncoding rhs]
                )
                definitions
            ),
          runtimeErasedEncoding body
        ]
    IR.CJoin kind j params rhs body ->
      runtimeKeyFields
        [ RuntimeText "join",
          RuntimeText (runtimeJoinKind kind),
          RuntimeText (runtimeName j),
          runtimeKeyFields
            ( L.map
                ( \(rep, p) ->
                    runtimeKeyFields
                      [RuntimeText (runtimeRepTag rep), RuntimeText (runtimeName p)]
                )
                params
            ),
          runtimeErasedEncoding rhs,
          runtimeErasedEncoding body
        ]
    IR.CJoinRec kind definitions body ->
      runtimeKeyFields
        [ RuntimeText "joinrec",
          RuntimeText (runtimeJoinKind kind),
          runtimeKeyFields
            ( L.map
                ( \(j, params, rhs) ->
                    runtimeKeyFields
                      [ RuntimeText (runtimeName j),
                        runtimeKeyFields
                          ( L.map
                              ( \(rep, p) ->
                                  runtimeKeyFields
                                    [RuntimeText (runtimeRepTag rep), RuntimeText (runtimeName p)]
                              )
                              params
                          ),
                        runtimeErasedEncoding rhs
                      ]
                )
                definitions
            ),
          runtimeErasedEncoding body
        ]
    IR.CJump j args ->
      runtimeKeyFields
        [RuntimeText "jump", RuntimeText (runtimeName j), runtimeKeyFields (L.map runtimeErasedEncoding args)]
    IR.CInt n ->
      runtimeKeyFields
        [RuntimeText "integer", RuntimeText (showInt n)]
    IR.CDouble n ->
      runtimeKeyFields
        [RuntimeText "double", RuntimeText (showInt (doubleToBits n))]
    IR.CBool b ->
      runtimeKeyFields
        [RuntimeText "boolean", RuntimeText (runtimeBool b)]
    IR.CString text ->
      runtimeKeyFields
        [RuntimeText "string", RuntimeText text]
    IR.CPrim p ->
      runtimeKeyFields
        [RuntimeText "primitive", RuntimeText (P.primitiveName p)]
    IR.CCon c ->
      runtimeKeyFields
        [RuntimeText "constructor", RuntimeText c]
    IR.CHole n ->
      runtimeKeyFields
        [RuntimeText "hole", RuntimeText (showInt n)]
    IR.CCase subject mb _ branches ->
      case mb of
        Nothing ->
          case branches of
            [IR.CoreAlt (XDefaultPattern Nothing) body] ->
              runtimeKeyFields
                [ RuntimeText "application",
                  runtimeKeyFields
                    [ RuntimeText "application",
                      runtimeKeyFields
                        [RuntimeText "primitive", RuntimeText (P.primitiveName PSeq)],
                      runtimeErasedEncoding subject
                    ],
                  runtimeErasedEncoding body
                ]
            _ ->
              runtimeKeyFields
                [ RuntimeText "case",
                  runtimeErasedEncoding subject,
                  runtimeKeyFields
                    ( L.map
                        ( \(IR.CoreAlt pattern body) ->
                            runtimeKeyFields
                              [RuntimeText (runtimePattern pattern), runtimeErasedEncoding body]
                        )
                        branches
                    )
                ]
        Just n ->
          runtimeKeyFields
            [ RuntimeText "case_bound",
              RuntimeText (runtimeName n),
              runtimeErasedEncoding subject,
              runtimeKeyFields
                ( L.map
                    ( \(IR.CoreAlt pattern body) ->
                        runtimeKeyFields
                          [RuntimeText (runtimePattern pattern), runtimeErasedEncoding body]
                    )
                    branches
                )
            ]

runtimeErased :: IR.CoreExpr -> String
runtimeErased term = L.concatStrings (runtimeKeyChunks (runtimeErasedEncoding term) [])

canonicalErasedKey expression =
  case Optimize.runFresh (Optimize.copy M.empty expression) 0 of
    (normalized, _) -> runtimeErased normalized

constructorKey constructors =
  runtimePack
    ( L.map
        ( \(name, (tag, arity)) ->
            runtimePack [name, showInt tag, showInt arity]
        )
        (M.toList constructors)
    )

-- Besides write barriers, native intToDouble consults a binder's Int
-- representation even in a unit without any declared Double binders.
erasedNeedsRepHints :: IR.CoreExpr -> Bool
erasedNeedsRepHints root =
  let go work =
        case work of
          [] -> False
          expr : rest ->
            case expr of
              IR.CPrim PWriteSTArray -> True
              IR.CPrim PIntToDouble -> True
              IR.CLam _ _ body -> go (body : rest)
              IR.CApp f arg -> go (f : arg : rest)
              IR.CLet _ _ rhs body -> go (rhs : body : rest)
              IR.CLetRec defs body ->
                go (L.foldr (\(_, _, rhs) w -> rhs : w) (body : rest) defs)
              IR.CJoin _ _ _ rhs body -> go (rhs : body : rest)
              IR.CJoinRec _ defs body ->
                go (L.foldr (\(_, _, rhs) w -> rhs : w) (body : rest) defs)
              IR.CJump _ args -> go (L.append args rest)
              IR.CCase scrut _ _ alts ->
                go (scrut : L.foldr (\(IR.CoreAlt _ b) w -> b : w) rest alts)
              _ -> go rest
   in go [root]

hintsHaveDouble :: IntMap ScalarHint.ScalarHint -> Bool
hintsHaveDouble hints =
  IM.foldlWithKey
    ( \found _ h ->
        if found
          then True
          else case h of
            ScalarHint.HintDouble -> True
            _ -> False
    )
    False
    hints

erasedHasDoubleCase :: IR.CoreExpr -> Bool
erasedHasDoubleCase root =
  let go work =
        case work of
          [] -> False
          expr : rest ->
            case expr of
              IR.CCase scrut _ resRep alts ->
                case resRep of
                  IR.RepDouble -> True
                  _ ->
                    go (scrut : L.foldr (\(IR.CoreAlt _ b) w -> b : w) rest alts)
              IR.CLam _ _ body -> go (body : rest)
              IR.CApp f arg -> go (f : arg : rest)
              IR.CLet _ _ rhs body -> go (rhs : body : rest)
              IR.CLetRec defs body ->
                go (L.foldr (\(_, _, rhs) w -> rhs : w) (body : rest) defs)
              IR.CJoin _ _ _ rhs body -> go (rhs : body : rest)
              IR.CJoinRec _ defs body ->
                go (L.foldr (\(_, _, rhs) w -> rhs : w) (body : rest) defs)
              IR.CJump _ args -> go (L.append args rest)
              _ -> go rest
   in go [root]

caseResultRepsKey :: IR.CoreExpr -> String
caseResultRepsKey root =
  let go ord acc work =
        seq
          ord
          ( seq
              acc
              ( case work of
                  [] ->
                    case acc of
                      [] -> ""
                      _ -> runtimePack (L.reverse acc)
                  expr : rest ->
                    case expr of
                      IR.CCase scrut _ resRep alts ->
                        let nextOrd = ord + 1
                            nextAcc =
                              case resRep of
                                IR.RepPtr -> acc
                                _ ->
                                  runtimePack [showInt ord, runtimeRepTag resRep] : acc
                            nextWork =
                              scrut : L.foldr (\(IR.CoreAlt _ b) w -> b : w) rest alts
                         in go nextOrd nextAcc nextWork
                      IR.CLam _ _ body -> go ord acc (body : rest)
                      IR.CApp f arg -> go ord acc (f : arg : rest)
                      IR.CLet _ _ rhs body -> go ord acc (rhs : body : rest)
                      IR.CLetRec defs body ->
                        go ord acc (L.foldr (\(_, _, rhs) w -> rhs : w) (body : rest) defs)
                      IR.CJoin _ _ _ rhs body -> go ord acc (rhs : body : rest)
                      IR.CJoinRec _ defs body ->
                        go ord acc (L.foldr (\(_, _, rhs) w -> rhs : w) (body : rest) defs)
                      IR.CJump _ args -> go ord acc (L.append args rest)
                      _ -> go ord acc rest
              )
          )
   in go 0 [] [root]

needsHintInputKey :: IR.CoreExpr -> IntMap ScalarHint.ScalarHint -> Bool
needsHintInputKey erased hints =
  erasedNeedsRepHints erased || hintsHaveDouble hints || erasedHasDoubleCase erased

compareNewtypeRow :: (String, String, String) -> (String, String, String) -> Int
compareNewtypeRow (t1, c1, w1) (t2, c2, w2) =
  let cTy = compareString t1 t2
   in if cTy /= 0
        then cTy
        else
          let cCtor = compareString c1 c2
           in if cCtor /= 0 then cCtor else compareString w1 w2

newtypeRowsKey :: [(String, String, String)] -> String
newtypeRowsKey rows =
  let uniqueSet =
        L.foldlStrict
          (\acc r -> let next = Set.insert compareNewtypeRow r acc in seq next next)
          Set.empty
          rows
      packRows rev remaining =
        seq
          rev
          ( case remaining of
              [] -> runtimePackStrict (L.reverse rev)
              (ty, ctor, wrapper) : rest ->
                let item = runtimePack [ty, ctor, wrapper]
                    nextRev = item : rev
                 in seq item (seq nextRev (packRows nextRev rest))
          )
   in packRows [] (Set.toList uniqueSet)

strictBitsTag :: [Bool] -> String
strictBitsTag bits =
  let go rev remaining =
        seq
          rev
          ( case remaining of
              [] -> L.concatStrings (L.reverse rev)
              b : rest ->
                let ch = if b then "1" else "0"
                    nextRev = ch : rev
                 in seq ch (seq nextRev (go nextRev rest))
          )
   in go [] bits

compareBoolList :: [Bool] -> [Bool] -> Int
compareBoolList xs ys =
  case (xs, ys) of
    ([], []) -> 0
    ([], _ : _) -> 0 - 1
    (_ : _, []) -> 1
    (a : ar, b : br) ->
      if a == b
        then compareBoolList ar br
        else if a then 1 else 0 - 1

compareStrictRow :: (String, [Bool], String) -> (String, [Bool], String) -> Int
compareStrictRow (c1, b1, w1) (c2, b2, w2) =
  let cCtor = compareString c1 c2
   in if cCtor /= 0
        then cCtor
        else
          let cBits = compareBoolList b1 b2
           in if cBits /= 0 then cBits else compareString w1 w2

runtimePackStrict :: [String] -> String
runtimePackStrict fields =
  let go rev remaining =
        seq
          rev
          ( case remaining of
              [] -> L.concatStrings (L.reverse rev)
              field : rest ->
                let framed = showInt (stringLength field) ++ (":" ++ field)
                    nextRev = framed : rev
                 in seq framed (seq nextRev (go nextRev rest))
          )
   in go [] fields

strictRowsKey :: [(String, [Bool], String)] -> String
strictRowsKey rows =
  let uniqueSet =
        L.foldlStrict
          (\acc r -> let next = Set.insert compareStrictRow r acc in seq next next)
          Set.empty
          rows
      packRows rev remaining =
        seq
          rev
          ( case remaining of
              [] -> runtimePackStrict (L.reverse rev)
              (ctor, bits, wrapper) : rest ->
                let item = runtimePack [ctor, strictBitsTag bits, wrapper]
                    nextRev = item : rev
                 in seq item (seq nextRev (packRows nextRev rest))
          )
   in packRows [] (Set.toList uniqueSet)

strictEffectivePairs :: CF.ConstructorFieldFacts -> [(String, [Bool])]
strictEffectivePairs ctorFacts =
  let hasStrict bs =
        case bs of
          [] -> False
          b : rest -> if b then True else hasStrict rest
      go rev remaining =
        seq
          rev
          ( case remaining of
              [] -> L.reverse rev
              pair@(_, bits) : rest ->
                let nextRev = if hasStrict bits then pair : rev else rev
                 in seq nextRev (go nextRev rest)
          )
   in go [] (M.toList (CF.factMap ctorFacts))

strictFactsKey :: CF.ConstructorFieldFacts -> String
strictFactsKey ctorFacts =
  let packCtorBits rev remaining =
        seq
          rev
          ( case remaining of
              [] -> runtimePackStrict (L.reverse rev)
              (ctor, bits) : rest ->
                let item = runtimePack [ctor, strictBitsTag bits]
                    nextRev = item : rev
                 in seq item (seq nextRev (packCtorBits nextRev rest))
          )
      packWrappers rev remaining =
        seq
          rev
          ( case remaining of
              [] -> runtimePackStrict (L.reverse rev)
              (key, (ctor, bits)) : rest ->
                let item = runtimePack [key, ctor, strictBitsTag bits]
                    nextRev = item : rev
                 in seq item (seq nextRev (packWrappers nextRev rest))
          )
      effective = packCtorBits [] (strictEffectivePairs ctorFacts)
      decls = packCtorBits [] (M.toList (CF.declaredFactMap ctorFacts))
      wrappers = packWrappers [] (M.toList (CF.wrapperMap ctorFacts))
   in runtimePack [effective, decls, wrappers]

resolvedWrappersKey :: IntMap (String, [Bool]) -> String
resolvedWrappersKey wrappers =
  let go rev remaining =
        seq
          rev
          ( case remaining of
              [] -> runtimePackStrict (L.reverse rev)
              (nid, (ctor, bits)) : rest ->
                let item = runtimePack [showInt nid, ctor, strictBitsTag bits]
                    nextRev = item : rev
                 in seq item (seq nextRev (go nextRev rest))
          )
   in go [] (IM.toList wrappers)

checkedInputKey :: Bool -> Checked.CheckedTerm -> Either String String
checkedInputKey = checkedInputKeyWithFacts [] []

checkedInputKeyWithNewtypes :: [(String, String, String)] -> Bool -> Checked.CheckedTerm -> Either String String
checkedInputKeyWithNewtypes = checkedInputKeyWithFacts []

checkedInputKeyWithFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  Bool ->
  Checked.CheckedTerm ->
  Either String String
checkedInputKeyWithFacts strictRows newtypeRows requireIO checked =
  if (requireIO && L.not (ioType (Checked.typeOf checked)))
    then Left "program must have type IO a to run"
    else
      let term = Checked.term checked
          declarations =
            case term of
              XWithData ds _ -> ds
              _ -> []
          constructors = entryConstructors declarations
          rawCtorFacts = CF.fromDeclarations declarations constructors strictRows newtypeRows
          erased = NE.eraseNewtypesSpine rawCtorFacts (X.erase term)
          (ctorFacts, rawWrappers) = CF.validateStrictSpine rawCtorFacts erased
          conTable = CF.conTable ctorFacts
          hasStrictInfo =
            L.not (L.null strictRows)
              || L.not (M.null (CF.declaredFactMap ctorFacts))
              || L.not (IM.null rawWrappers)
          headerFields =
            ["MLF-CODEGEN-INPUT-COMPACT-4-RESULT-SUM-1-LAZY-PRODUCER-1-STRING-INDEX-1-READY-TOTAL-4-SEQ-DEMAND-1-CONCAT-LIST-1-ORDERED-DEMAND-1-READY-LET-3-BYTE-FILE-2-EXHAUSTIVE-CASE-1-MULTI-APPLY-3-DIRECT-IO-1-WAVE4C-1-WAVE5B-1-WAVE6A-1-P2A-1-STEP3A1A-1-STEP3B1A-1", runtimeAbi, runtimeBool (ioType (Checked.typeOf checked)), constructorKey constructors, runtimePack (L.map D.prettyDeclaration declarations)]
          baseFields =
            if L.null newtypeRows
              then headerFields
              else L.append headerFields [newtypeRowsKey newtypeRows]
          (normalized, canonWrappers) =
            if IM.null rawWrappers
              then (L.fst (Optimize.copyIntAt IM.empty erased 0), IM.empty)
              else case Optimize.copyIntTracked False (IM.keysSet rawWrappers) IM.empty 0 IM.empty erased of
                (norm, _, canonOrigins) -> (norm, CF.remapWrapperIds canonOrigins rawWrappers)
          strictTail =
            if hasStrictInfo
              then [runtimePack ["strict-facts-v1", strictRowsKey strictRows, strictFactsKey ctorFacts, resolvedWrappersKey canonWrappers]]
              else []
          canonHints = ScalarHint.collectCoreRepHints conTable normalized
          erasedKey = runtimeErased normalized
       in if L.not (needsHintInputKey normalized canonHints)
            then Right (runtimePack (L.append baseFields (erasedKey : strictTail)))
            else
              Right
                ( runtimePack
                    ( L.append
                        baseFields
                        (L.append [erasedKey, scalarHintsKey canonHints, caseResultRepsKey normalized] strictTail)
                    )
                )

scalarHintTag :: ScalarHint.ScalarHint -> String
scalarHintTag hint =
  case hint of
    ScalarHint.HintInt -> "i"
    ScalarHint.HintBool -> "b"
    ScalarHint.HintDouble -> "d"
    ScalarHint.HintImmCtor -> "c"
    ScalarHint.HintSingleProd ctor arity -> "p:" ++ ctor ++ ":" ++ showInt arity

scalarHintsKey :: IntMap ScalarHint.ScalarHint -> String
scalarHintsKey hints =
  runtimePack
    ( L.map
        (\(nid, hint) -> runtimePack [showInt nid, scalarHintTag hint])
        (IM.toList hints)
    )

preparedKey (PreparedEntry executeIO families (Native.NativeBody lowered constructors _ _ facts _)) =
  let hints = WW.cgfScalarHints facts
      wrappers = WW.cgfStrictWrappers facts
      ctorFacts = WW.cgfConstructorFacts facts
      conTable = CF.conTable ctorFacts
      tracked = IS.union (IM.keysSet hints) (IM.keysSet wrappers)
      (normalized, canonOrigins) =
        if IS.null tracked
          then (L.fst (Optimize.copyIntAt IM.empty lowered 0), IM.empty)
          else case Optimize.copyIntTracked False tracked IM.empty 0 IM.empty lowered of
            (norm, _, origins) -> (norm, origins)
      canonHints =
        IM.union
          (if IM.null hints then IM.empty else ScalarHint.remapHints canonOrigins hints)
          (ScalarHint.collectCoreRepHints conTable normalized)
      canonWrappers =
        if IM.null wrappers then IM.empty else CF.remapWrapperIds canonOrigins wrappers
      hasStrictInfo =
        L.not (L.null (strictEffectivePairs ctorFacts))
          || L.not (M.null (CF.declaredFactMap ctorFacts))
          || L.not (M.null (CF.wrapperMap ctorFacts))
          || L.not (IM.null canonWrappers)
      baseFields =
        ["MLF-CODEGEN-PREPARED-COMPACT-4-RESULT-SUM-1-LAZY-PRODUCER-1-STRING-INDEX-1-READY-TOTAL-4-SEQ-DEMAND-1-CONCAT-LIST-1-ORDERED-DEMAND-1-READY-LET-3-BYTE-FILE-2-EXHAUSTIVE-CASE-1-MULTI-APPLY-3-DIRECT-IO-1-WAVE4C-1-WAVE5B-1-WAVE6A-1-P2A-1-STEP3A1A-1-STEP3B1A-1", runtimeAbi, runtimeBool executeIO, constructorKey constructors, runtimePack (L.map runtimePack families), scalarHintsKey canonHints, caseResultRepsKey normalized, runtimeErased normalized]
   in if hasStrictInfo
        then runtimePack (L.append baseFields [runtimePack ["prepared-strict-facts-v1", strictFactsKey ctorFacts, resolvedWrappersKey canonWrappers]])
        else runtimePack baseFields

-- A crate links all checked fragments, including declarations outside the
-- entry's dependency closure. Their bodies are not inputs to its execution.
-- This projection is used ONLY as a whole-program cache key. The checked
-- term, optimizer, fresh-name allocation and cold LLVM output are unchanged.
-- Keep the entire declaration spine and constructor ABI. Mask only bodies
-- which no syntactic path from the entry can demand; branches and captures
-- conservatively contribute all their free names.
data EntryGroup = EntryLet XName IR.RuntimeRep IR.CoreExpr | EntryRec [(XName, IR.RuntimeRep, IR.CoreExpr)]

entrySpine :: [EntryGroup] -> IR.CoreExpr -> ([EntryGroup], IR.CoreExpr)
entrySpine groups expression =
  case expression of
    IR.CLet name rep rhs body -> entrySpine (EntryLet name rep rhs : groups) body
    IR.CLetRec bindings body -> entrySpine (EntryRec bindings : groups) body
    _ -> (L.reverse groups, expression)

entryBindings :: EntryGroup -> [(XName, IR.CoreExpr)]
entryBindings group =
  case group of
    EntryLet name _ rhs -> [(name, rhs)]
    EntryRec bindings -> L.map (\(n, _, rhs) -> (n, rhs)) bindings

entryReach :: Map XName IR.CoreExpr -> Set XName -> [XName] -> Set XName
entryReach definitions seen pending =
  case pending of
    [] -> seen
    name : rest ->
      if Set.member Optimize.compareName name seen
        then entryReach definitions seen rest
        else
          let next = Set.insert Optimize.compareName name seen
           in case M.lookup Optimize.compareName name definitions of
                Nothing -> entryReach definitions next rest
                Just rhs ->
                  entryReach definitions next (L.append (Set.toList (Optimize.free rhs)) rest)

entryMask :: Set XName -> (XName, IR.RuntimeRep, IR.CoreExpr) -> (XName, IR.RuntimeRep, IR.CoreExpr)
entryMask live (name, rep, rhs) =
  if Set.member Optimize.compareName name live
    then (name, rep, rhs)
    else (name, IR.RepPtr, IR.CInt 0)

entryGroup :: Set XName -> EntryGroup -> IR.CoreExpr -> IR.CoreExpr
entryGroup live group body =
  case group of
    EntryLet name rep rhs ->
      case entryMask live (name, rep, rhs) of
        (n, r, value) -> IR.CLet n r value body
    EntryRec bindings -> IR.CLetRec (L.map (entryMask live) bindings) body

entryRuntimeKeyWithConTableAndWrappers ::
  IR.ConTable ->
  IntMap (String, [Bool]) ->
  IR.CoreExpr ->
  (String, Maybe String, IntMap (String, [Bool]))
-- Freshen identities before constructing the dependency map, independently
-- of their original allocation, then normalize again after masking so
-- binder allocations inside an irrelevant body cannot move live identities.
entryRuntimeKeyWithConTableAndWrappers conTable rawWrappers expression =
  let (unique, uniqueWrappers) =
        if IM.null rawWrappers
          then (L.fst (Optimize.copyIntAt IM.empty expression 0), IM.empty)
          else case Optimize.copyIntTracked False (IM.keysSet rawWrappers) IM.empty 0 IM.empty expression of
            (u, _, origins1) -> (u, CF.remapWrapperIds origins1 rawWrappers)
   in case entrySpine [] unique of
        (groups, entry) ->
          let definitions = M.fromList Optimize.compareName (L.concatMap entryBindings groups)
              live = entryReach definitions Set.empty (Set.toList (Optimize.free entry))
              liveUniqueWrappers =
                if IM.null uniqueWrappers
                  then IM.empty
                  else
                    let liveIds =
                          L.foldlStrict
                            (\s n -> let next = IS.insert (IR.xNameId n) s in seq next next)
                            IS.empty
                            (Set.toList live)
                     in L.foldlStrict
                          ( \acc (nid, w) ->
                              if IS.member nid liveIds
                                then let next = IM.insert nid w acc in seq next next
                                else acc
                          )
                          IM.empty
                          (IM.toList uniqueWrappers)
              masked =
                L.foldlStrict
                  (\acc grp -> let next = entryGroup live grp acc in seq next next)
                  entry
                  (L.reverse groups)
              (normalized, canonWrappers) =
                if IM.null liveUniqueWrappers
                  then (L.fst (Optimize.copyIntAt IM.empty masked 0), IM.empty)
                  else case Optimize.copyIntTracked False (IM.keysSet liveUniqueWrappers) IM.empty 0 IM.empty masked of
                    (norm, _, origins2) -> (norm, CF.remapWrapperIds origins2 liveUniqueWrappers)
              canonHints = ScalarHint.collectCoreRepHints conTable normalized
              erasedKey = runtimeErased normalized
           in if needsHintInputKey normalized canonHints
                then (erasedKey, Just (runtimePack [scalarHintsKey canonHints, caseResultRepsKey normalized]), canonWrappers)
                else (erasedKey, Nothing, canonWrappers)

crateInputKey :: Bool -> Checked.CheckedTerm -> Either String String
crateInputKey = crateInputKeyWithFacts [] []

crateInputKeyWithNewtypes :: [(String, String, String)] -> Bool -> Checked.CheckedTerm -> Either String String
crateInputKeyWithNewtypes = crateInputKeyWithFacts []

crateInputKeyWithFacts ::
  [(String, [Bool], String)] ->
  [(String, String, String)] ->
  Bool ->
  Checked.CheckedTerm ->
  Either String String
crateInputKeyWithFacts strictRows newtypeRows requireIO checked =
  if (requireIO && L.not (ioType (Checked.typeOf checked)))
    then Left "program must have type IO a to run"
    else
      let term = Checked.term checked
          declarations =
            case term of
              XWithData ds _ -> ds
              _ -> []
          constructors = entryConstructors declarations
          rawCtorFacts = CF.fromDeclarations declarations constructors strictRows newtypeRows
          erased = NE.eraseNewtypesSpine rawCtorFacts (X.erase term)
          (ctorFacts, rawWrappers) = CF.validateStrictSpine rawCtorFacts erased
          conTable = CF.conTable ctorFacts
          (erasedKey, hintOpt, canonWrappers) = entryRuntimeKeyWithConTableAndWrappers conTable rawWrappers erased
          hasStrictInfo =
            L.not (L.null strictRows)
              || L.not (M.null (CF.declaredFactMap ctorFacts))
              || L.not (IM.null canonWrappers)
          headerFields =
            ["MLF-CODEGEN-CRATE-INPUT-COMPACT-4-RESULT-SUM-1-LAZY-PRODUCER-1-STRING-INDEX-1-READY-TOTAL-4-SEQ-DEMAND-1-CONCAT-LIST-1-ORDERED-DEMAND-1-READY-LET-3-BYTE-FILE-2-EXHAUSTIVE-CASE-1-MULTI-APPLY-3-DIRECT-IO-1-WAVE4C-1-WAVE5B-1-WAVE6A-1-P2A-1-STEP3A1A-1-STEP3B1A-1", runtimeAbi, runtimeBool (ioType (Checked.typeOf checked)), constructorKey constructors, runtimePack (L.map D.prettyDeclaration declarations), erasedKey]
          baseFields =
            if L.null newtypeRows
              then headerFields
              else L.append headerFields [newtypeRowsKey newtypeRows]
          strictTail =
            if hasStrictInfo
              then [runtimePack ["crate-strict-facts-v1", strictRowsKey strictRows, strictFactsKey ctorFacts, resolvedWrappersKey canonWrappers]]
              else []
       in case hintOpt of
            Nothing -> Right (runtimePack (L.append baseFields strictTail))
            Just hKey -> Right (runtimePack (L.append baseFields (hKey : strictTail)))

-- One link symbol covers the complete value layout and primitive contract.
-- Replace it whenever the boundary changes so old producers cannot link
-- merely by requiring a subset of the current runtime's capabilities.
runtimeAbi :: String
runtimeAbi = Native.runtimeAbi

abiDeclaration :: String
abiDeclaration = "declare dso_local void @" ++ runtimeAbi ++ "()"

abiCall :: String
abiCall = "  call void @" ++ runtimeAbi ++ "()"

rootsDeclaration :: String
rootsDeclaration = "declare dso_local void @mlf_register_roots(ptr, ptr)"

entryCode :: String -> Bool -> [String]
entryCode entry executeIO =
  [ abiDeclaration,
    "define dso_local ptr @mlf_entry() {",
    abiCall,
    "  %root = call ptr " ++ entry ++ "(ptr null, ptr null)",
    "  ret ptr %root",
    "}",
    "define dso_local i32 @main(i32 %argc, ptr %argv) {",
    "  call void @mlf_set_args(i32 %argc, ptr %argv)",
    "  %root = call ptr @mlf_entry()",
    "  %status = call i32 @mlf_run(ptr %root, i64 " ++ (if executeIO then "1" else "0") ++ ")",
    "  ret i32 %status",
    "}"
  ]
