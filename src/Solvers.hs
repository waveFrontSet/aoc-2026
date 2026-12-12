module Solvers (solvers) where

import Common (Solver, runSolver)
import Day01 qualified
import Day02 qualified
import Day03 qualified
import Day04 qualified
import Day05 qualified
import Day06 qualified
import Day07 qualified
import Day08 qualified
import Day09 qualified
import Day10 qualified
import Day11 qualified

solvers :: Map Int Solver
solvers =
  fromList
    $ zip
      [1 ..]
    $ runSolver
      <$> [ Day01.solution,
            Day02.solution,
            Day03.solution,
            Day04.solution,
            Day05.solution,
            Day06.solution,
            Day07.solution,
            Day08.solution,
            Day09.solution,
            Day10.solution,
            Day11.solution
          ]
