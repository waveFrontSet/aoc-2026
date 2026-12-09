module Day08 where

import Data.List ((!!))

import Common
import Parser

data PasswordInstruction a = PasswordInstruction {
  seed :: [a],
  passwordStart :: Int,
  passwordLength :: Int
}
  deriving (Show, Eq)

parseInput :: Parser (PasswordInstruction Char)
parseInput = do
  s <- symbol "Seed:" >> manyTill charLiteral newline
  start <- symbol "Password start:" >> integer
  pLength <- symbol "Password length:" >> integer
  return
    PasswordInstruction {
      seed = s,
      passwordStart = start,
      passwordLength = pLength
    }

data PasswordState a = PasswordState {
  currentPos :: Int,
  lengthCopy :: Int,
  currentPass :: [a]
}

initState :: [a] -> PasswordState a
initState xs = PasswordState {currentPos = 0, lengthCopy = 1, currentPass = xs}

passwordStep :: State (PasswordState a) [a]
passwordStep = do
  PasswordState pos len cPass <- get
  let appendedPhrase = reverse $ take len $ drop pos cPass
      newPass = cPass ++ appendedPhrase
   in do
        put PasswordState {currentPos = pos + 1, lengthCopy = len + 1, currentPass = newPass}
        return newPass

firstPart :: PasswordInstruction Char -> String
firstPart (PasswordInstruction {seed = s, passwordStart = start, passwordLength = len}) = take len $ drop (start - 1) $ evalState repeatedlyRunState $ initState s
 where
  repeatedlyRunState :: State (PasswordState Char) String
  repeatedlyRunState = do
    result <- passwordStep
    if length result >= (start + len) then
      return result
    else
      repeatedlyRunState

secondPart :: PasswordInstruction Char -> String
secondPart
  ( PasswordInstruction {
      seed = s,
      passwordStart = start,
      passwordLength = len
    }
    ) = findElemAt s <$> [actualStart - 1 .. actualStart + len - 2]
   where
    actualStart = start + 100000000000000
    findElemAt :: [a] -> Int -> a
    findElemAt xs n =
      let l = length xs
       in if n < l then
            xs !! n
          else
            let i =
                  fromMaybe 0 $
                    viaNonEmpty head $
                      dropWhile (\k -> n >= l + k * (k + 1) `div` 2) (fromList [1 ..])
             in findElemAt xs (2 * i - 2 - n + l + (i * (i - 1) `div` 2))

solution :: Solution
solution = Solution parseInput (firstPart, secondPart)
