module Day03 where

import Data.Foldable (Foldable (maximum))
import Data.Set (member)

import Common (Solution (..))
import Parser

data Tree = T deriving (Eq, Show)
type Forest = [[Maybe Tree]]
data TreeState = TreeState {
  coors :: [(Int, Int)],
  coorsSet :: Set (Int, Int),
  size :: Int
}
  deriving (Eq, Show)

parseInput :: Parser TreeState
parseInput =
  treeCoors
    <$> many
      ( many
          ( (strictSymbol "#" >> return (Just T))
              <|> (strictSymbol "." >> return Nothing)
          )
          <* newline
      )

treeCoors :: Forest -> TreeState
treeCoors ts =
  TreeState {
    coors = resultList,
    coorsSet = fromList resultList,
    size = maximum (fst <$> resultList)
  }
 where
  singleCoors :: [Maybe Tree] -> [Int]
  singleCoors trees = fst <$> filter (isJust . snd) (zip [0 ..] trees)
  coors :: [[Int]] -> [(Int, Int)]
  coors xs = concatMap (\(y, ys) -> fmap (y,) ys) $ filter (not . null . snd) (zip [0 ..] xs)
  resultList = coors $ singleCoors <$> ts

-- Precondition: (x,y) is in coorsSet, and x+h and y+h are in range
isSquare :: TreeState -> (Int, Int) -> Int -> Bool
isSquare TreeState {coorsSet = cs} (x, y) h =
  (x + h, y) `member` cs
    && (x, y + h) `member` cs
    && (x + h, y + h) `member` cs

nSquaresFor :: TreeState -> (Int, Int) -> Int
nSquaresFor ts@TreeState {size = s} (x, y) = length $ filter (isSquare ts (x, y)) [1 .. max (s - x) (s - y)]

firstPart :: TreeState -> Int
firstPart ts = foldr ((+) . nSquaresFor ts) 0 (coors ts)

add :: (Int, Int) -> (Int, Int) -> (Int, Int)
add (x, y) (x', y') = (x + x', y + y')

diff :: (Int, Int) -> (Int, Int) -> (Int, Int)
diff (x, y) (x', y') = (x' - x, y' - y)

rotateBy90Deg :: (Int, Int) -> (Int, Int)
rotateBy90Deg (x, y) = (-y, x)

nRotatedSquares :: TreeState -> (Int, Int) -> Int -> Int
nRotatedSquares TreeState {coorsSet = cs} (x, y) h =
  length $
    filter (\(a, b) -> a `member` cs && b `member` cs) $
      nextEdges (x, y) <$> filter (`member` cs) candidates
 where
  candidates = fmap (\i -> (x + h - i, y + i)) [0 .. h - 1]
  nextEdges :: (Int, Int) -> (Int, Int) -> ((Int, Int), (Int, Int))
  nextEdges a b = (add b step, add a step)
   where
    step = rotateBy90Deg $ diff a b

nRotatedSquaresFor :: TreeState -> (Int, Int) -> Int
nRotatedSquaresFor ts@TreeState {size = s} a = sum $ nRotatedSquares ts a <$> [1 .. s]

secondPart :: TreeState -> Int
secondPart ts = foldr ((+) . nRotatedSquaresFor ts) 0 (coors ts)

solution :: Solution TreeState Int Int
solution = Solution {inputParser = parseInput, parts = (firstPart, secondPart)}
