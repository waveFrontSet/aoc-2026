module Day06 where

import Data.IntMap qualified as IM
import Data.IntSet qualified as IS

import Common
import Parser

type Graph = IntMap IntSet
-- ^ Vertex Id to connected Vertex ids

type Coors = (Int, Int)

parseInput :: Parser Graph
parseInput =
  forgetDirectedness . fromList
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
firstPart = findMaxPair . computeDegrees
 where
  findMaxPair :: IntMap Int -> (Int, Int)
  findMaxPair = IM.foldrWithKey (\k v (x, y) -> if v > y then (k, v) else (x, y)) (0, 0)

down :: Coors -> Coors
down (x, y) = (x, y + 1)

up :: Coors -> Coors
up (x, y) = (x, y - 1)

left :: Coors -> Coors
left (x, y) = (x - 1, y)

right :: Coors -> Coors
right (x, y) = (x + 1, y)

data Direction = CoorsDown | CoorsUp | CoorsLeft | CoorsRight deriving (Eq, Ord, Show)

dirToFunc :: Direction -> (Coors -> Coors)
dirToFunc CoorsDown = down
dirToFunc CoorsUp = up
dirToFunc CoorsLeft = left
dirToFunc CoorsRight = right

counterclockwise :: Direction -> Direction
counterclockwise CoorsLeft = CoorsDown
counterclockwise CoorsDown = CoorsRight
counterclockwise CoorsRight = CoorsUp
counterclockwise CoorsUp = CoorsLeft

clockwise :: Direction -> Direction
clockwise CoorsRight = CoorsDown
clockwise CoorsDown = CoorsLeft
clockwise CoorsLeft = CoorsUp
clockwise CoorsUp = CoorsRight

followTillDegree :: Graph -> Direction -> Int -> (Int, Int, Coors) -> (Int, Int, Coors)
followTillDegree g dir desiredDegree (v, currentDegree, coors)
  | currentDegree == desiredDegree = (v, currentDegree, coors)
  | otherwise = followTillDegree g dir desiredDegree (nextVertex, nextDegree, nextCoors)
 where
  degrees = computeDegrees g
  verticesAndDegrees :: [(Int, Int)]
  verticesAndDegrees = sortOn (Down . snd) $ IS.foldr (\w ws -> (w, degrees IM.! w) : ws) [] (g IM.! v)
  (nextVertex, nextDegree) = fromMaybe (v, currentDegree) $ viaNonEmpty head verticesAndDegrees
  nextCoors = dirToFunc dir coors

stayAtDegree ::
  Graph ->
  Int ->
  Coors ->
  Direction ->
  (Direction -> Direction) ->
  IntSet ->
  [(Int, Int, Coors)] ->
  [(Int, Int, Coors)]
stayAtDegree g v c coorsDir orientation visited path
  | null verticesAndDegrees = path
  | otherwise =
      stayAtDegree
        g
        nextVertex
        nextC
        nextCoorsDir
        orientation
        newVisited
        ((nextVertex, nextDegree, nextC) : path)
 where
  degrees = computeDegrees g
  currentDegree = degrees IM.! v
  newVisited = IS.insert v visited
  surroundingVertices = IS.foldr (\w ws -> (w, degrees IM.! w) : ws) [] (g IM.! v)
  nextCoorsDir =
    if isEdgeOfInnerDegreeSquare surroundingVertices then
      orientation coorsDir
    else
      coorsDir
  nextC = dirToFunc nextCoorsDir c
  verticesAndDegrees :: [(Int, Int)]
  verticesAndDegrees =
    filter
      (\(w, d) -> d == currentDegree && not (w `IS.member` newVisited))
      surroundingVertices
  (nextVertex, nextDegree) = fromMaybe (v, currentDegree) $ viaNonEmpty head verticesAndDegrees

isEdgeOfInnerDegreeSquare :: [(Int, Int)] -> Bool
isEdgeOfInnerDegreeSquare degrees = IS.size surroundingDegrees <= 2
 where
  surroundingDegrees :: IntSet
  surroundingDegrees = fromList $ snd <$> degrees

secondPart :: Graph -> [(Int, Int, Coors)]
secondPart g =
  stayAtDegree
    g
    deg11Vertex
    deg11Coors
    CoorsRight
    clockwise
    (fromList [162]) -- ignoring the wrong direction manually, trial-and-error
    []
 where
  (deg11Vertex, _, deg11Coors) = followTillDegree g CoorsDown 11 (1, 4, (47, 30))

solution :: Solution
solution =
  Solution
    parseInput
    (firstPart, secondPart)
