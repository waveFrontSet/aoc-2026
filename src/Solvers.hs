module Solvers (solvers) where

import Common (Solver)

solvers :: Map Int Solver
solvers = fromList $ zip [1 ..] []
