module Schemer.Parse
  ( readExpr,
  )
where

import Control.Monad.Except (throwError)
import Data.Char (isDigit)
import Schemer.Error
import Schemer.Types
import Text.Parsec
import Text.Parsec.String (Parser)

-- | Parse a string enclosed by @"@.
parseString :: Parser SExp
parseString = String <$> between (char '"') (char '"') (many charInString)

-- | Parse a single character in a string, handling escape sequences.
charInString :: Parser Char
charInString = noneOf "\\\"" <|> escapeSequence

-- | Parse escape sequences: @\\\"@, @\\\\@, @\\n@, @\\r@, @\\t@.
escapeSequence :: Parser Char
escapeSequence =
  char '\\'
    >> choice [escaped <$ char escaping | (escaped, escaping) <- escapes]

-- | Parse a number or a symbol (also known as identifier).
--
-- A token made up only of digits is a number; any other is a symbol.
parseSymbolOrNumber :: Parser SExp
parseSymbolOrNumber = do
  token' <- many1 $ letter <|> digit <|> oneOf "!$%&*/:<=>?^_~+-@"
  return $ if all isDigit token' then Number (read token') else Symbol token'

-- | Parse a boolean: @#t@ or @#f@.
parseBool :: Parser SExp
parseBool = char '#' >> (Bool True <$ char 't' <|> Bool False <$ char 'f')

-- | Parse a list of expressions separated by spaces and enclosed by @()@.
-- Spaces are allowed after @(@ and before @)@.
parseList :: Parser SExp
parseList =
  List <$> between (char '(' >> spaces) (char ')') (sepEndBy parseExpr spaces1)

-- | Parse one or more spaces.
spaces1 :: Parser ()
spaces1 = skipMany1 space

-- | Parse a quoted expression @'e@, returning @(quote e)@.
parseQuoted :: Parser SExp
parseQuoted = do
  e <- char '\'' >> parseExpr
  return $ List [Symbol "quote", e]

parseExpr :: Parser SExp
parseExpr =
  parseSymbolOrNumber
    <|> parseString
    <|> parseBool
    <|> parseQuoted
    <|> parseList

-- | Parse source holding exactly one expression.
readExpr :: String -> ThrowsError SExp
readExpr input =
  case parse (spaces *> parseExpr <* spaces <* eof) "scheme" input of
    Left err -> throwError $ ParseError err
    Right val -> return val
