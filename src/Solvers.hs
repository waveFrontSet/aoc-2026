module Solvers (solvers) where

import Common (Solver, runSolver)
import Day01 qualified

solvers :: Map Int Solver
solvers = fromList $ zip [1 ..] (runSolver <$> [Day01.solution])
