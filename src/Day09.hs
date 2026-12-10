module Day09 where

import Data.Map qualified as M
import Data.Set qualified as S
import Text.Show qualified

import Common
import Parser

data Tile = Damaged | Obstruction | Vertical | Horizontal | F | S | L | J
  deriving (Eq, Ord, Enum)

instance Show Tile where
  show Damaged = "."
  show Obstruction = "#"
  show Vertical = "|"
  show Horizontal = "-"
  show F = "F"
  show S = "7"
  show L = "L"
  show J = "J"

printTime :: Tile -> Int
printTime Vertical = 2
printTime Horizontal = 3
printTime F = 5
printTime S = 7
printTime L = 11
printTime J = 13
printTime _ = 0

type Mainboard = Map Coors Tile

totalPrintTime :: Mainboard -> Int
totalPrintTime = M.foldrWithKey (\(x, y) v i -> i + printTime v * (1 + y + x * 1000)) 0

data Direction = DLeft | DUp | DRight | DDown deriving (Eq, Ord, Show, Enum)

data Neighbor = Neighbor {
  nDir :: Direction,
  nTile :: Tile
}

opposing :: Direction -> Direction
opposing DLeft = DRight
opposing DRight = DLeft
opposing DDown = DUp
opposing DUp = DDown

connectsTo :: Tile -> Set Direction
connectsTo Damaged = fromList [DLeft .. DDown]
connectsTo Obstruction = mempty
connectsTo Vertical = fromList [DUp, DDown]
connectsTo Horizontal = fromList [DLeft, DRight]
connectsTo F = fromList [DRight, DDown]
connectsTo S = fromList [DLeft, DDown]
connectsTo L = fromList [DUp, DRight]
connectsTo J = fromList [DLeft, DUp]

deduce :: Set Direction -> Maybe Tile
deduce s
  | s == fromList [DUp, DDown] = Just Vertical
  | s == fromList [DLeft, DRight] = Just Horizontal
  | s == fromList [DRight, DDown] = Just F
  | s == fromList [DLeft, DDown] = Just S
  | s == fromList [DUp, DRight] = Just L
  | s == fromList [DLeft, DUp] = Just J
  | otherwise = Nothing

connects :: Neighbor -> Bool
connects (Neighbor dir tile) = opposing dir `S.member` connectsTo tile

parseInput :: Parser Mainboard
parseInput = fromList . toCoorsList <$> many (many tile <* newline)
 where
  toCoorsList :: [[a]] -> [(Coors, a)]
  toCoorsList xs =
    foldr
      (\(i, ys) zs -> foldWith i ys ++ zs)
      []
      (zip [0 ..] xs)
  foldWith :: Int -> [a] -> [(Coors, a)]
  foldWith i ys = foldr (\(j, y) zs -> ((j, i), y) : zs) [] (zip [0 ..] ys)
  tile =
    strictSymbol "."
      $> Damaged
      <|> strictSymbol "#"
      $> Obstruction
      <|> strictSymbol "|"
      $> Vertical
      <|> strictSymbol "-"
      $> Horizontal
      <|> strictSymbol "F"
      $> F
      <|> strictSymbol "7"
      $> S
      <|> strictSymbol "L"
      $> L
      <|> strictSymbol "J"
      $> J

isDeducible :: Mainboard -> Coors -> Tile -> Maybe Tile
isDeducible mb c t
  | t /= Damaged = Just t
  | isJust deducedTile = deducedTile
  | otherwise = deduce connectableDirs
 where
  fromMaybeTile :: Direction -> Maybe Tile -> Maybe Neighbor
  fromMaybeTile d tile = Neighbor d <$> tile
  neighbors :: [Maybe Neighbor]
  neighbors =
    zipWith fromMaybeTile [DDown, DUp, DLeft, DRight] $
      (`M.lookup` mb) <$> [down c, up c, left c, right c]
  filterDirs :: (Neighbor -> Bool) -> Set Direction
  filterDirs filterFunc = fromList $ nDir <$> filter filterFunc (catMaybes neighbors)
  connectableDirs = filterDirs connects
  connectableNonDamagedDirs = filterDirs (\n -> connects n && nTile n /= Damaged)
  deducedTile = deduce connectableNonDamagedDirs

step :: Mainboard -> Mainboard
step mb = M.foldrWithKey (\c t m -> M.insert c (fromMaybe t (isDeducible mb c t)) m) mempty mb

deduceAll :: Mainboard -> Mainboard
deduceAll mb = if mb == newMb then mb else deduceAll newMb
 where
  newMb = step mb

firstPart :: Mainboard -> Int
firstPart = totalPrintTime . deduceAll

solution :: Solution
solution = Solution parseInput (firstPart, deduceAll)
