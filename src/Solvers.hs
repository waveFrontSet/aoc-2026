module Solvers (solvers) where

import Common (Solver, runSolver)
import Day01 qualified
import Day02 qualified
import Day03 qualified
import Day04 qualified

solvers :: Map Int Solver
solvers =
  fromList $
    zip
      [1 ..]
      [ runSolver Day01.solution,
        runSolver Day02.solution,
        runSolver Day03.solution,
        runSolver Day04.solution
      ]
