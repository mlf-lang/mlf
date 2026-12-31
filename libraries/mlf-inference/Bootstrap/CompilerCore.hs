-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.CompilerCore where

import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.Constraint as C
import qualified Bootstrap.Elaborate as E
import qualified Bootstrap.Evidence as Evidence
import qualified Bootstrap.Graph as G
import qualified Bootstrap.Graph.Solver as Solver
import qualified Bootstrap.Map as M
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

data Compilation = Compilation Checked.CheckedTerm Graph String

inferredType (Compilation checked _ _) = Checked.typeOf checked

compiledTerm (Compilation checked _ _) = Checked.term checked

checkedTerm (Compilation checked _ _) = checked

presolution (Compilation _ g _) = g

sourceType (Compilation _ _ s) = s

phase (CompileError p _) = p

diagnostic (CompileError _ s) = s

prettyPhase :: Phase -> String
prettyPhase p =
  case p of
    Parsing -> "Parsing"
    ModuleResolution -> "ModuleResolution"
    Inference -> "Inference"
    Resolution -> "Resolution"
    Elaboration -> "Elaboration"
    Verification -> "Verification"

prettyError (CompileError p s) = (prettyPhase p ++ (": " ++ s))

atPhase :: forall a. Phase -> Either String a -> Either CompileError a
atPhase p value =
  case value of
    Left e -> Left (CompileError p e)
    Right a -> Right a

finishCompilation :: (SProgram, Map String String) -> Either CompileError Compilation
finishCompilation = finishCompilationWith C.generateProgramPretty

finishCompilationWithDeps deps = case deps of
  NoFunDeps -> finishCompilation
  FunDepEnv _ _ _ -> finishCompilationUsing (C.generateAndSolveProgramWithDeps deps)

finishCompilationWith generate =
  finishCompilationUsing
    ( \program -> do
        constraints <- generate program
        solved <- C.solvePreparedPretty constraints
        Right (constraints, solved)
    )

finishFileCompilation :: (SProgram, Map String String) -> Either CompileError Compilation
finishFileCompilation = finishFileCompilationWith False

finishFileCompilationWith :: Bool -> (SProgram, Map String String) -> Either CompileError Compilation
finishFileCompilationWith = finishFileCompilationWithDeps NoFunDeps

finishFileCompilationWithDeps deps groundOnly = finishCompilationUsingWith groundOnly (C.generateAndSolveFileProgramWithDeps deps True)

finishCompilationUsing = finishCompilationUsingWith False

finishCompilationUsingWith groundOnly = finishSolvedCompilationWith groundOnly E.prepareSolvedTypes

finishSolvedCompilation ::
  (Solver -> E.TypeContext) ->
  (SProgram -> Either String (Constraints, Solver)) ->
  (SProgram, Map String String) ->
  Either CompileError Compilation
finishSolvedCompilation = finishSolvedCompilationWith False

finishSolvedCompilationWith ::
  Bool ->
  (Solver -> E.TypeContext) ->
  (SProgram -> Either String (Constraints, Solver)) ->
  (SProgram, Map String String) ->
  Either CompileError Compilation
finishSolvedCompilationWith groundOnly prepareTypes infer (program, names) =
  case program of
    SClassProgram _ _ _ _ ->
      Left (CompileError Inference "class translation did not produce a core program")
    SProgram declarations expression ->
      do
        (constraints, solved) <- atPhase Inference (infer program)
        let graph = Solver.solverGraph solved
        let types = prepareTypes solved
        (checked, _) <-
          finishCheckedRootWith
            groundOnly
            types
            (E.graphDatatypes (E.contextGraph types))
            constraints
            solved
            declarations
            []
            Checked.check
            "elaboration changed the inferred type"
            "elaboration changed source erasure"
        Right (Compilation checked graph (Classes.prettyQualified names (Checked.typeOf checked)))

-- Imported callers authenticate their ordered parameters before this stage.
-- Keep the checked wrapper and the user result type separate: import arrows
-- belong to the wrapper, while source diagnostics report the user's type.
finishCheckedRoot ::
  E.TypeContext ->
  DataEnv ->
  Constraints ->
  Solver ->
  [DataDecl] ->
  [(XName, XType)] ->
  (XTerm -> Either String Checked.CheckedTerm) ->
  String ->
  String ->
  Either CompileError (Checked.CheckedTerm, XType)
finishCheckedRoot = finishCheckedRootWith False

finishCheckedRootWith ::
  Bool ->
  E.TypeContext ->
  DataEnv ->
  Constraints ->
  Solver ->
  [DataDecl] ->
  [(XName, XType)] ->
  (XTerm -> Either String Checked.CheckedTerm) ->
  String ->
  String ->
  Either CompileError (Checked.CheckedTerm, XType)
finishCheckedRootWith = finishCheckedRootHandling CompileError (CompileError Resolution E.nonGroundEvidenceMessage)

elaborateRootHandling issue nonGround groundOnly types datatypes constraints solved parameters = do
  rawEvidence <- E.resolveWithinHandling (issue Resolution) nonGround groundOnly types datatypes M.empty (C.skeleton constraints)
  evidence <-
    if Evidence.evidenceMapHasBinders rawEvidence
      then
        let graphNext = G.nextId (E.contextGraph types)
            paramMax =
              L.foldlStrict
                (\best (XName i _, _) -> if i > best then i else best)
                0
                parameters
            evMax = Evidence.evidenceMapMaxNameId rawEvidence
            base0 = if graphNext > paramMax then graphNext else paramMax
            base1 = if evMax > base0 then evMax else base0
         in L.mapLeft (issue Resolution) (Evidence.freshenEvidenceMap base1 rawEvidence)
      else Right rawEvidence
  body <-
    L.mapLeft
      (issue Elaboration)
      (E.elaborateWithinIn types datatypes evidence solved M.empty (C.skeleton constraints))
  Right (body, E.schemeTypeIn types (C.generalization (C.skeleton constraints)), C.eraseSourceWith evidence (C.skeleton constraints))

finishCheckedRootHandling issue nonGround groundOnly types datatypes constraints solved declarations parameters check typeError erasureError = do
  (body, userType, source) <- elaborateRootHandling issue nonGround groundOnly types datatypes constraints solved parameters
  let wrapped = L.foldr (\(name, ty) rest -> XAbs name ty rest) body parameters
      term = if L.null declarations then wrapped else XWithData declarations wrapped
      expected = L.foldr (\(_, ty) rest -> XArrow ty rest) userType parameters
      erased =
        L.foldr
          (\(name, _) rest -> IR.CLam name IR.RepPtr rest)
          source
          parameters
  checked <- L.mapLeft (issue Verification) (check term)
  if L.not (T.alphaEq (Checked.typeOf checked) expected)
    then Left (issue Verification typeError)
    else
      if L.not (X.equalErased (X.erase term) erased)
        then Left (issue Verification erasureError)
        else Right (checked, userType)
