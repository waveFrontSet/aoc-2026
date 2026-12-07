module Day07 where

import Data.Map qualified as M
import Data.Set qualified as S

import Common
import Parser

type Coors = (Int, Int)

data ResolvedPointReference
  = Resolved Coors
  | RelativeTo ResolvedPointReference Coors
  | Between ResolvedPointReference ResolvedPointReference
  deriving (Eq, Show)

data PointReference = ExactPosition Coors | RelTo Text Coors | Bet Text Text
  deriving (Eq, Ord, Show)

type DependencyMap = Map Text PointReference
type FullDependencyMap = Map Text (Set PointReference)

parseReference :: Parser PointReference
parseReference = parseExactPos <|> parseBetween <|> parseRelTo
 where
  parseExactPos =
    ExactPosition
      <$> ((,) <$> (symbol "at" >> integer) <*> (symbol "," >> integer))
  parseBetween =
    symbol "between" >> (Bet <$> nonSpaceText <*> (symbol "and" >> nonSpaceText <* newline))
  parseRelTo = do
    x <- integerWithSign
    _ <- symbol ","
    y <- integerWithSign
    _ <- symbol "from"
    point <- nonSpaceText <* newline
    return $ RelTo point (x, y)
  parseSign = symbol "+" $> 1 <|> symbol "-" $> -1
  integerWithSign = (*) <$> parseSign <*> integer

parseInput :: Parser [(Text, PointReference)]
parseInput =
  fromList
    <$> many ((,) <$> nonSpaceText <*> (symbol "is" >> parseReference))

add :: Coors -> Coors -> Coors
add (x, y) (x', y') = (x + x', y + y')

midpoint :: Coors -> Coors -> Coors
midpoint p = half . add p
 where
  half (x, y) = (x `div` 2, y `div` 2)

resolveReference :: DependencyMap -> PointReference -> ResolvedPointReference
resolveReference _ (ExactPosition c) = Resolved c
resolveReference m (RelTo x c) = RelativeTo (resolveReference m (m M.! x)) c
resolveReference m (Bet x y) = Between (resolveReference m (m M.! x)) $ resolveReference m (m M.! y)

referenceToCoors :: ResolvedPointReference -> Coors
referenceToCoors (Resolved c) = c
referenceToCoors (RelativeTo ref c) = add (referenceToCoors ref) c
referenceToCoors (Between ref ref') = midpoint (referenceToCoors ref) $ referenceToCoors ref'

firstPart :: [(Text, PointReference)] -> Coors
firstPart xs = referenceToCoors $ resolveReference m (m M.! "SHOVEL")
 where
  m = fromList xs

simplify :: Text -> PointReference -> FullDependencyMap -> FullDependencyMap
simplify x p m =
  if check p then
    m
  else
    replaced
 where
  check (ExactPosition _) = True
  check (RelTo y _) = y `M.member` m
  check (Bet y _) = y `M.member` m
  rev (Bet x' y') = Bet y' x'
  rev p' = p'
  redundantExps = M.filterWithKey (\k v -> ((p `S.member` v) || (rev p `S.member` v)) && k /= x) m
  replacedVal = S.delete (rev p) $ S.delete p $ M.foldr S.union mempty redundantExps
  replaced = M.insert x replacedVal $ M.difference m redundantExps

secondPart :: [(Text, PointReference)] -> FullDependencyMap
secondPart xs = simplify' "X" m
 where
  m = foldr (\(k, v) -> M.insertWith S.union k (S.singleton v)) mempty xs
  ref x m' = case M.lookup x m' of
    Just s -> S.foldr const (ExactPosition (0, 0)) s
    Nothing -> ExactPosition (0, 0)
  simplify' :: Text -> FullDependencyMap -> FullDependencyMap
  simplify' x m' = simplify x (ref x m') m'

solution :: Solution
solution = Solution parseInput (firstPart, secondPart)
