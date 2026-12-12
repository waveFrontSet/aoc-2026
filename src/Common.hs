module Common where

import Parser (Parser, errorBundlePretty, parse)

type Solver = Text -> IO ()
data Solution where
  Solution :: (Show b, Show c) => Parser a -> (a -> b, a -> c) -> Solution

runSolver :: Solution -> Solver
runSolver (Solution inputParser parts) inp = do
  case parse inputParser "input.txt" inp of
    Left bundle -> putStr (errorBundlePretty bundle)
    Right ints -> do
      print $ fst parts ints
      print $ snd parts ints

type Coors = (Int, Int)

down :: Coors -> Coors
down (x, y) = (x, y + 1)

up :: Coors -> Coors
up (x, y) = (x, y - 1)

left :: Coors -> Coors
left (x, y) = (x - 1, y)

right :: Coors -> Coors
right (x, y) = (x + 1, y)

toCoorsList :: [[a]] -> [(Coors, a)]
toCoorsList xs = concatMap foldWith $ zip [0 ..] xs
 where
  foldWith :: (Int, [a]) -> [(Coors, a)]
  foldWith (i, ys) = zipWith (\j y -> ((j, i), y)) [0 ..] ys
