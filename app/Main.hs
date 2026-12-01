module Main where

import Data.Map qualified as Map
import Options.Applicative
import Text.Printf (printf)

import Solvers (solvers)

data Options = Options {
  optDay :: Int,
  optInput :: Maybe FilePath
}

optsParser :: Parser Options
optsParser =
  Options
    <$> argument
      auto
      ( metavar "DAY"
          <> help "The day number to run (1-25)"
      )
    <*> optional
      ( strOption
          ( long "input"
              <> short 'i'
              <> metavar "FILE"
              <> help "Path to input file (defaults to inputs/dayXX.txt)"
          )
      )

-- Simple dispatcher
main :: IO ()
main = do
  opts <- execParser optsInfo
  runDay opts
 where
  optsInfo =
    info
      (optsParser <**> helper)
      ( fullDesc
          <> progDesc "Run Advent of Code 2026 solutions"
          <> header "aoc2026 - Haskell solutions"
      )

runDay :: Options -> IO ()
runDay opts = do
  let day = optDay opts
  let inputFile = case optInput opts of
        Just path -> path
        Nothing -> printf "inputs/day%02d.txt" day
  case Map.lookup day solvers of
    Nothing -> die $ "Day " ++ show day ++ " is not implemented yet!"
    Just solve -> do
      putStrLn $ "--- Running Day " ++ show day ++ " ---"
      putStrLn $ "Input: " ++ inputFile

      content <- decodeUtf8 <$> readFileBS inputFile
      solve content
