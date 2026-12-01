module Solvers (solvers) where

import Common (Solver)
import Day01 qualified

solvers :: Map Int Solver
solvers = fromList $ zip [1 ..] [Day01.solve]
