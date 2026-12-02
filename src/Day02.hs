module Day02 where

import Common
import Parser

data Waypoint = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Enum, Eq, Ord, Show)

type Program = [Waypoint]

parseInput :: Parser Program
parseInput =
  many $
    (symbol "r" >> return Red)
      <|> (symbol "o" >> return Orange)
      <|> (symbol "y" >> return Yellow)
      <|> (symbol "g" >> return Green)
      <|> (symbol "b" >> return Blue)
      <|> (symbol "v" >> return Violet)

way :: [Waypoint]
way = cycle [Red ..]

wayWithDistance :: [(Waypoint, Int)]
wayWithDistance = zip way [0 ..]

travelTo :: Waypoint -> [(Waypoint, Int)] -> [(Waypoint, Int)]
travelTo w ws = dropWhile ((/= w) . fst) $ drop 1 ws

executeProgram :: Program -> [(Waypoint, Int)] -> [(Waypoint, Int)]
executeProgram ps ws = foldl' (flip travelTo) ws ps

firstPart :: Program -> Int
firstPart ps = case executeProgram ps wayWithDistance of
  [] -> 0
  ws -> snd $ head (fromList ws)

compare' :: Waypoint -> Waypoint -> Ordering
compare' Red Red = EQ
compare' Red _ = LT
compare' _ Red = GT
compare' w w' = compare w' w

secondPart :: Program -> Int
secondPart ps = case executeProgram (sortBy compare' ps) wayWithDistance of
  [] -> 0
  ws -> snd $ head (fromList ws)

solution :: Solution Program Int Int
solution = Solution {inputParser = parseInput, parts = (firstPart, secondPart)}
