module Day01 (solve) where

import Data.Map (foldrWithKey, unionWith)
import Text.Megaparsec (parse)
import Text.Megaparsec.Error (errorBundlePretty)

import Parser

parseInput :: Parser [Int]
parseInput = many integer

countOccurrences :: (Ord a) => [a] -> Map a Int
countOccurrences = foldr (\x -> unionWith (+) (fromList [(x, 1)])) mempty

topMost :: (Ord b) => Int -> ((a, Int) -> b) -> Map a Int -> [a]
topMost i orderFunc m = take i $ fst <$> sortOn orderFunc tuples
 where
  tuples = foldrWithKey (\k v tps -> (k, v) : tps) [] m

firstPart :: [Int] -> Int
firstPart = product . topMost 3 (Down . snd) . countOccurrences

secondPart :: [Int] -> Int
secondPart = product . topMost 3 snd . countOccurrences

solve :: Text -> IO ()
solve inp = do
  case parse parseInput "input.txt" inp of
    Left bundle -> putStr (errorBundlePretty bundle)
    Right ints -> do
      print $ firstPart ints
      print $ secondPart ints
