module Day05 where

import Data.IntSet qualified as IS
import Data.Text (pack, replace)
import Data.Text.Read (decimal)
import Numeric (showOct)

import Common
import Parser

data Button = Append Int | MultiplyBy Int | DivideBy Int | Replace Int Int | Oct | Bksp
  deriving (Show, Eq)

parseInput :: Parser [Button]
parseInput =
  many $
    betweenBrackets $
      choice
        [ parseAppendOrReplace,
          parseMultiply,
          parseDivide,
          parseOct,
          parseBksp
        ]
 where
  betweenBrackets = between (symbol "[") (symbol "]")
  parseMultiply = MultiplyBy <$> (symbol "*" >> integer)
  parseDivide = DivideBy <$> (symbol "/" >> integer)
  parseOct = symbol "oct" $> Oct
  parseBksp = symbol "bksp" $> Bksp
  parseAppendOrReplace = do
    x <- integer
    next <- optional (symbol "->" >> integer)
    case next of
      Just y -> return $ Replace x y
      Nothing -> return $ Append x

applyButton :: Button -> Int -> Int
applyButton (Append x) y = 10 * y + x
applyButton (MultiplyBy x) y = x * y
applyButton (DivideBy x) y = y `div` x
applyButton (Replace x x') y = case decimal $ replace (show x) (show x') (show y) of
  Right (result, _) -> result
  Left _ -> 0
applyButton Oct y = case decimal $ pack $ showOct y "" of
  Right (result, _) -> result
  Left _ -> 0
applyButton Bksp y = y `div` 10

applyButtons :: [Button] -> IntSet -> IntSet
applyButtons bs s = IS.unions $ fmap (`IS.map` s) (applyButton <$> bs)

firstPart :: [Button] -> Int
firstPart bs = IS.foldr (+) 0 $ applyButtons bs $ applyButtons bs $ applyButtons bs (IS.singleton 0)

applyButton' :: Button -> Int -> Int
applyButton' b x
  | result > 9999 = x
  | otherwise = result
 where
  result = applyButton b x

applyButtonsIndefinitely :: [Button] -> IntSet -> IntSet
applyButtonsIndefinitely bs s
  | result == s = result
  | otherwise = applyButtonsIndefinitely bs result
 where
  result = IS.unions $ fmap (`IS.map` s) (applyButton' <$> bs)

secondPart :: [Button] -> Int
secondPart bs = IS.foldr (+) 0 $ applyButtonsIndefinitely bs (IS.singleton 0)

solution :: Solution
solution = Solution parseInput (firstPart, secondPart)
