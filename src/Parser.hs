module Parser (
  Parser,
  parse,
  errorBundlePretty,
  sc,
  whitespace,
  lexeme,
  symbol,
  strictSymbol,
  integer,
  strictInteger,
  newline,
  digitChar,
  between,
  choice,
  try,
  sepBy,
  sepBy1,
  nonSpaceText,
  manyTill,
  C.charLiteral,
  eof,
) where

import Data.Char (isSpace)
import Text.Megaparsec
import Text.Megaparsec.Char qualified as C
import Text.Megaparsec.Char.Lexer qualified as C
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = Parsec Void Text

sc :: Parser ()
sc =
  L.space
    C.space1
    (L.skipLineComment "//")
    (L.skipBlockComment "/*" "*/")

whitespace :: Parser ()
whitespace = C.hspace

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: Text -> Parser Text
symbol = L.symbol sc

strictSymbol :: Text -> Parser Text
strictSymbol = L.symbol (return ())

integer :: Parser Int
integer = lexeme L.decimal

strictInteger :: Parser Int
strictInteger = L.decimal

newline :: Parser ()
newline = C.newline $> ()

digitChar :: Parser Char
digitChar = C.digitChar

nonSpaceText :: Parser Text
nonSpaceText =
  takeWhile1P (Just "non-whitespace character") (not . isSpace) <* whitespace
