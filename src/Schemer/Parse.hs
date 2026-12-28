module Schemer.Parse
  ( readExprs,
  )
where

import Control.Monad (void)
import Control.Monad.Except (throwError)
import Data.Char (isDigit)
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

-- | Parse expressions separated and optionally ended by blanks.
parseExprs :: Parser [SExp]
parseExprs = sepEndBy parseExpr (skipMany1 blank)

-- | Parse a list of expressions enclosed by @()@.
-- Blanks are allowed after @(@ and before @)@.
parseList :: Parser SExp
parseList =
  List <$> between (char '(' >> skipMany blank) (char ')') parseExprs

-- | Parse a single space or a comment (to the end of the line).
blank :: Parser ()
blank = void space <|> (char ';' >> skipMany (noneOf "\n"))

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

-- | Parse source holding zero or more expressions. The name of the source is
-- used in error messages.
readExprs :: String -> String -> ThrowsError [SExp]
readExprs name input =
  case parse (skipMany blank *> parseExprs <* eof) name input of
    Left err -> throwError $ ParseError err
    Right val -> return val
