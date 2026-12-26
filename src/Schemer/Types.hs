module Schemer.Types
  ( -- * Scheme expressions
    SExp (..),
    showSExp,

    -- * Lexical tables
    escapes,
  )
where

data SExp
  = Symbol String
  | Number Integer
  | String String
  | Bool Bool
  | List [SExp]
  deriving (Show, Eq)

-- | Render an expression in Scheme syntax.
showSExp :: SExp -> String
showSExp (Symbol name) = name
showSExp (Number n) = show n
showSExp (String s) = "\"" ++ concatMap escapeChar s ++ "\""
  where
    escapeChar c = maybe [c] (\n -> ['\\', n]) (lookup c escapes)
showSExp (Bool True) = "#t"
showSExp (Bool False) = "#f"
showSExp (List exps) = "(" ++ unwords (map showSExp exps) ++ ")"

-- | Escape characters, with the letter after @\\@.
escapes :: [(Char, Char)]
escapes =
  [ ('\n', 'n'),
    ('\r', 'r'),
    ('\t', 't'),
    ('"', '"'),
    ('\\', '\\')
  ]
