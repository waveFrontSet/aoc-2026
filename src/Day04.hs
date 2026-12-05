module Day04 where

import Data.IntMap (lookup)
import Data.Set qualified as S

import Common
import Parser

data Color = Red | Orange | Yellow | Green | Blue | Violet
  deriving (Eq, Ord, Enum, Show)
data Barcode = Barcode {
  colors :: IntMap Color,
  colorList :: [Maybe Color],
  size :: Int
}
  deriving (Eq, Show)

type Instruction = [Color]

listToBarcode :: [Maybe Color] -> Barcode
listToBarcode cs =
  Barcode {
    colors = fromList $ foldr appendJust [] (zip [0 ..] cs),
    colorList = cs,
    size = length cs
  }
 where
  appendJust :: (Int, Maybe Color) -> [(Int, Color)] -> [(Int, Color)]
  appendJust (_, Nothing) xs = xs
  appendJust (i, Just c) xs = (i, c) : xs

parseInput :: Parser [Barcode]
parseInput =
  many $
    listToBarcode
      <$> many
        ( (strictSymbol "r" >> return (Just Red))
            <|> (strictSymbol "o" >> return (Just Orange))
            <|> (strictSymbol "y" >> return (Just Yellow))
            <|> (strictSymbol "g" >> return (Just Green))
            <|> (strictSymbol "b" >> return (Just Blue))
            <|> (strictSymbol "v" >> return (Just Violet))
            <|> (strictSymbol "?" >> return Nothing)
        )
      <* newline

instructionLengthFor :: Barcode -> Int
instructionLengthFor Barcode {colors = cs, size = s}
  | null cs = 1
  | length cs == 1 = 1
  | otherwise = go 1
 where
  go :: Int -> Int
  go i
    | i == s = s
    | all (`cycleSpotsValid` i) [0 .. i - 1] = i
    | otherwise = go (i + 1)
  checkCycleSpots :: Int -> Int -> Set Color
  checkCycleSpots r n = fromList $ mapMaybe (\k -> lookup (n * k + r) cs) [0 .. s]
  cycleSpotsValid :: Int -> Int -> Bool
  cycleSpotsValid r n = S.size (checkCycleSpots r n) <= 1

firstPart :: [Barcode] -> Int
firstPart bs = sum $ instructionLengthFor <$> bs

combine :: [Barcode] -> Barcode
combine bs = listToBarcode $ concatMap colorList bs

secondPart :: [Barcode] -> Int
secondPart = instructionLengthFor . combine

solution :: Solution [Barcode] Int Int
solution =
  Solution {
    inputParser = parseInput,
    parts = (firstPart, secondPart)
  }
