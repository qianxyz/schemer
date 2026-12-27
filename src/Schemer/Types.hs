module Schemer.Types
  ( -- * Scheme expressions
    SExp (..),
    showSExp,

    -- * Errors
    SchemeError (..),
    showError,
    ThrowsError,
    IOThrowsError,

    -- * Lexical tables
    escapes,
  )
where

import Control.Monad.Except (ExceptT)
import Text.Parsec (ParseError)

data SExp
  = Symbol String
  | Number Integer
  | String String
  | Bool Bool
  | List [SExp]
  | -- | A built-in function, with its name.
    Primitive String ([SExp] -> ThrowsError SExp)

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
showSExp (Primitive name _) = "#<primitive " ++ name ++ ">"

-- | An error in a Scheme program.
data SchemeError
  = ParseError ParseError
  | -- | Required number of arguments, and the arguments given.
    WrongArgCount Int [SExp]
  | -- | Name of the expected type, and the value given.
    WrongType String SExp
  | -- | A value that was called but isn't a function.
    NotAFunction SExp
  | -- | Name of the special form, and the malformed expression.
    MalformedForm String SExp
  | -- | The cond expression in which no clause matched.
    NoMatchingClause SExp
  | -- | Name of a variable that isn't defined.
    UnboundVariable String

-- | Render an error as a message for the user.
showError :: SchemeError -> String
showError (ParseError e) = show e
showError (WrongArgCount required args) =
  "Wrong number of arguments: expected "
    ++ show required
    ++ ", found "
    ++ showSExp (List args)
showError (WrongType expected actual) =
  "Wrong type: expected " ++ expected ++ ", found " ++ showSExp actual
showError (NotAFunction e) = "Not a function: " ++ showSExp e
showError (MalformedForm name form) =
  "Malformed " ++ name ++ ": " ++ showSExp form
showError (NoMatchingClause cond) = "No matching clause: " ++ showSExp cond
showError (UnboundVariable name) = "Unbound variable: " ++ name

-- | A pure computation that may fail.
type ThrowsError = Either SchemeError

-- | A computation that may fail and can perform IO.
type IOThrowsError = ExceptT SchemeError IO

-- | Escape characters, with the letter after @\\@.
escapes :: [(Char, Char)]
escapes =
  [ ('\n', 'n'),
    ('\r', 'r'),
    ('\t', 't'),
    ('"', '"'),
    ('\\', '\\')
  ]
