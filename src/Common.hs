module Common where

import Parser (Parser, errorBundlePretty, parse)

type Solver = Text -> IO ()
data Solution a b c = Solution {
  inputParser :: Parser a,
  parts :: (a -> b, a -> c)
}

runSolver :: (Show b, Show c) => Solution a b c -> Solver
runSolver (Solution {inputParser, parts}) inp = do
  case parse inputParser "input.txt" inp of
    Left bundle -> putStr (errorBundlePretty bundle)
    Right ints -> do
      print $ fst parts ints
      print $ snd parts ints
