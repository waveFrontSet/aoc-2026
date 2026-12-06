module Day06 where

import Data.IntMap qualified as IM
import Data.IntSet qualified as IS
import Data.Set qualified as S

import Common
import Parser

type Graph = IntMap IntSet
-- ^ Vertex Id to connected Vertex ids

parseInput :: Parser Graph
parseInput =
  fromList
    <$> many
      ( (,)
          <$> integer
          <*> (symbol "-" >> (fromList <$> (integer `sepBy` symbol ",")))
      )

forgetDirectedness :: Graph -> Graph
forgetDirectedness = IM.foldrWithKey upsert mempty
 where
  upsert :: Int -> IntSet -> IntMap IntSet -> IntMap IntSet
  upsert v vs m = IS.foldr (insertReverse v) (IM.insertWith IS.union v vs m) vs
  insertReverse :: Int -> Int -> IntMap IntSet -> IntMap IntSet
  insertReverse v w = IM.insertWith IS.union w (IS.singleton v)

degree :: Graph -> IntSet -> Int -> IntSet -> Int
degree g visited v vs
  | IS.size vs < 4 = 0
  | otherwise =
      1 + IS.findMin (IS.foldr computeAndInsert mempty (IS.difference vs visited))
 where
  computeAndInsert :: Int -> IntSet -> IntSet
  computeAndInsert w =
    let newVisited = IS.insert v visited
        ws = (g IM.! w)
     in IS.insert $ degree g newVisited w ws

computeDegreesStep :: Graph -> IntMap Int -> IntMap Int
computeDegreesStep g m
  | null m = 0 <$ IM.filter (\s -> IS.size s < 4) g
  | otherwise = IS.foldr (`IM.insert` value) m newKeys
 where
  newKeys :: IntSet
  newKeys =
    IS.filter (not . (`IM.member` m)) $
      IM.foldrWithKey (\k v s -> if k `IM.member` m then IS.union s v else s) mempty g
  value :: Int
  value = 1 + foldr max 0 m

computeDegrees :: Graph -> IntMap Int
computeDegrees g = go mempty
 where
  go :: IntMap Int -> IntMap Int
  go m
    | null $ IM.filterWithKey (\k _ -> not (k `IM.member` m)) g = m
    | otherwise = go $ computeDegreesStep g m

firstPart :: Graph -> (Int, Int)
firstPart = findMaxPair . computeDegrees . forgetDirectedness
 where
  findMaxPair :: IntMap Int -> (Int, Int)
  findMaxPair = IM.foldrWithKey (\k v (x, y) -> if v > y then (k, v) else (x, y)) (0, 0)

solution :: Solution
solution =
  Solution
    parseInput
    (firstPart, firstPart)
