module Day10 where

import Data.Map qualified as M
import Data.Set qualified as S
import Text.Show qualified

import Common
import Parser

data Node = Robot | Path | Crystal | Shelter deriving (Eq, Ord, Enum)

instance Show Node where
  show Robot = "@"
  show Path = "."
  show Crystal = "#"
  show Shelter = "S"

type Region = Map Coors Node

data AstarState = AstarState {
  openlist :: Map (Int, Coors) Int,
  visitedNodes :: Set Coors,
  stateRegion :: Region,
  gScores :: Map Coors Int,
  target :: Coors,
  nodePredecessors :: Map Coors Coors
}
  deriving (Show)

parseInput :: Parser [Region]
parseInput = region `sepBy1` newline
 where
  region = fromList . toCoorsList <$> some (some node <* newline)
  nodeToParser n = strictSymbol (show n) $> n
  node = choice $ nodeToParser <$> [Robot ..]

successors :: Region -> Coors -> [Coors]
successors region c = filter isValid [left c, up c, right c, down c]
 where
  isValid coors = case M.lookup coors region of
    Just Crystal -> False
    Nothing -> False
    _ -> True

expandNode :: AstarState -> Coors -> AstarState
expandNode
  aState@AstarState {
    stateRegion = region,
    visitedNodes = vn,
    gScores = gs,
    target = tNode
  }
  node =
    let gCurrent = M.findWithDefault 0 node gs
        gNext = gCurrent + 1
     in foldr (updateState gNext) aState $
          filter (\n -> not (n `S.member` vn)) $
            filter (\n -> gNext < M.findWithDefault maxBound n gs) $
              successors region node
   where
    updateState :: Int -> Coors -> AstarState -> AstarState
    updateState gNext c as =
      as {
        gScores = M.insert c gNext (gScores as),
        nodePredecessors = M.insert c node (nodePredecessors as),
        openlist = M.insert (gNext + dist c tNode, c) 1 (openlist as)
      }
    dist (x, y) (x', y') = abs (x - x') + abs (y - y')

unfoldPath :: Map Coors Coors -> Coors -> [Coors]
unfoldPath m = go
 where
  go coors = case M.lookup coors m of
    Just c' -> coors : go c'
    Nothing -> [coors]

runAStar :: Region -> Coors -> Coors -> [Coors]
runAStar region start target = step $ initState region start target
 where
  step :: AstarState -> [Coors]
  step aState =
    let (((_, currentNode), __), newMap) = M.deleteFindMin (openlist aState)
        preds = nodePredecessors aState
     in if currentNode == target then
          unfoldPath preds target
        else
          let
            newState = expandNode aState {openlist = newMap} currentNode
           in
            step newState {visitedNodes = S.insert currentNode (visitedNodes newState)}

initState :: Region -> Coors -> Coors -> AstarState
initState region start target =
  AstarState {
    stateRegion = region,
    openlist = M.singleton (0, start) 1,
    visitedNodes = mempty,
    gScores = M.singleton start 0,
    target = target,
    nodePredecessors = mempty
  }

firstPart :: [Region] -> Int
firstPart xs = product $ fmap nInstructions xs
 where
  nInstructions r = sum $ flip (-) 1 . length <$> zipWith (runAStar r) (robots r) (shelters r)
  robots r = M.keys $ M.filter (== Robot) r
  shelters r = M.keys $ M.filter (== Shelter) r

solution :: Solution
solution = Solution parseInput (identity, firstPart)
