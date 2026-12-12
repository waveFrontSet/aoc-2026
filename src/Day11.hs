module Day11 where

import Text.Show qualified

import Common
import Parser

data Condition = CompLt Integer | CompGt Integer deriving (Eq, Ord)

instance Show Condition where
  show (CompLt x) = "if acc < " <> show x
  show (CompGt x) = "if acc > " <> show x

data UpdateInstruction = Add Integer | Diff Integer deriving (Eq, Ord)

instance Show UpdateInstruction where
  show (Add x) = "acc = acc + " <> show x
  show (Diff x) = "acc = " <> show x <> " - acc"

data InstructionWithCondition = Inst UpdateInstruction Condition
  deriving (Show, Eq, Ord)

data Instruction = U UpdateInstruction | C InstructionWithCondition
  deriving (Show, Eq, Ord)

parseInput :: Parser [Instruction]
parseInput = some $ symbol "acc =" >> try (C <$> parseInstWithCond) <|> U <$> parseUpdateInst
 where
  parseAdd = symbol "acc +" >> Add <$> fullIntegerWithSign
  parseDiff = Diff <$> fullIntegerWithSign <* symbol "- acc"
  parseUpdateInst = parseAdd <|> parseDiff
  parseLt = symbol "acc <" >> CompLt <$> fullIntegerWithSign
  parseGt = symbol "acc >" >> CompGt <$> fullIntegerWithSign
  parseCondition = symbol "if" >> (parseLt <|> parseGt)
  parseInstWithCond = Inst <$> parseUpdateInst <*> parseCondition

runInstruction :: Instruction -> Integer -> Integer
runInstruction (U updateInst) acc = updateAcc updateInst acc
 where
  updateAcc :: UpdateInstruction -> Integer -> Integer
  updateAcc (Add x) a = a + x
  updateAcc (Diff x) a = x - a
runInstruction (C (Inst updateInst cond)) acc =
  if evalCond cond acc then
    runInstruction (U updateInst) acc
  else
    acc
 where
  evalCond :: Condition -> Integer -> Bool
  evalCond (CompLt x) a = a < x
  evalCond (CompGt x) a = a > x

firstPart :: [Instruction] -> Integer
firstPart instructions = run instructions 2026
 where
  run [] x = x
  run (inst : insts) x = run insts $ runInstruction inst x

solution :: Solution
solution = Solution parseInput (firstPart, const ())
