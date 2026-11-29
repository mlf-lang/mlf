-- A constraint stream first unifies its equations, then applies its ordered
-- projections and instantiations. A flush publishes the unnormalized graph.
module ConstraintModel (evaluateStep, flush, solvePrepared) where

import Control.Monad (foldM)
import qualified Bootstrap.Types as T
import qualified FrozenSolver as Solver

evaluateStep state (T.Instantiate (T.Edge source target)) =
  Solver.instantiateClosed source target state
evaluateStep state (T.ProjectCase fields) = Solver.projectCaseFields fields state

solve graph equations steps = do
  initial <- Solver.prepare graph
  unified <- Solver.solverUnify equations initial
  foldM evaluateStep unified steps

flush graph equations steps = solve graph equations steps >>= Solver.finish

solvePrepared (T.Constraints graph _ equations steps) =
  solve graph equations steps >>= Solver.finishNormalized
