module Schemer.Error where

import Control.Monad.Except (ExceptT)
import Schemer.Types
import Text.Parsec (ParseError)

data SchemeError
  = ParseError ParseError
  | -- | Required number of arguments, and the arguments given.
    WrongArgCount Int [SExp]
  | -- | Name of the expected type, and the value given.
    WrongType String SExp
  | -- | Name that isn't a known function.
    UnknownFunction String
  | -- | Name of the special form, and the malformed expression.
    MalformedForm String SExp
  | -- | The cond expression in which no clause matched.
    NoMatchingClause SExp
  | -- | Name of a variable that isn't defined.
    UnboundVariable String
  deriving (Show, Eq)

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
showError (UnknownFunction name) = "Unknown function: " ++ name
showError (MalformedForm name form) =
  "Malformed " ++ name ++ ": " ++ showSExp form
showError (NoMatchingClause cond) = "No matching clause: " ++ showSExp cond
showError (UnboundVariable name) = "Unbound variable: " ++ name

type ThrowsError = Either SchemeError

type IOThrowsError = ExceptT SchemeError IO
