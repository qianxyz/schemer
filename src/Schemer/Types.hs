module Schemer.Types
  ( -- * Scheme expressions
    SExp (..),
    showSExp,

    -- * Environments
    Frame,
    Env,
    extendEnv,
    getVar,
    setVar,
    defineVar,

    -- * Errors
    SchemeError (..),
    showError,
    ThrowsError,
    IOThrowsError,

    -- * Lexical tables
    escapes,
  )
where

import Control.Monad.Except (ExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Data.IORef
import Data.Map (Map)
import Data.Map qualified as Map
import Text.Parsec (ParseError)

data SExp
  = Symbol String
  | Number Integer
  | String String
  | Bool Bool
  | List [SExp]
  | -- | A built-in function, with its name.
    Primitive String ([SExp] -> ThrowsError SExp)
  | -- | A built-in function that can perform IO, with its name.
    IOPrimitive String ([SExp] -> IOThrowsError SExp)
  | -- | A user-defined function, with parameters, body and closure.
    Lambda [String] [SExp] Env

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
showSExp (IOPrimitive name _) = "#<primitive " ++ name ++ ">"
showSExp (Lambda params _ _) = "#<lambda (" ++ unwords params ++ ")>"

-- | A frame is a mutable map from names to values.
type Frame = IORef (Map String SExp)

-- | An environment is a chain of frames.
type Env = [Frame]

-- | Create an environment from bindings and a parent environment.
extendEnv :: [(String, SExp)] -> Env -> IO Env
extendEnv params env = do
  frame <- newIORef (Map.fromList params)
  return (frame : env)

-- | Lookup a variable from the environment.
getVar :: Env -> String -> IOThrowsError SExp
getVar [] name = throwError $ UnboundVariable name
getVar (frame : outer) name = do
  vars <- liftIO $ readIORef frame
  case Map.lookup name vars of
    Just val -> return val
    Nothing -> getVar outer name

-- | Set a variable to some value, throw an error if unbound.
setVar :: Env -> String -> SExp -> IOThrowsError ()
setVar [] name _ = throwError $ UnboundVariable name
setVar (frame : outer) name val = do
  vars <- liftIO $ readIORef frame
  if Map.member name vars
    then liftIO $ writeIORef frame (Map.insert name val vars)
    else setVar outer name val

-- | Add a new variable to the innermost frame.
defineVar :: Env -> String -> SExp -> IO ()
defineVar [] _ _ = error "defineVar: environment has no frames"
defineVar (frame : _) name val = modifyIORef frame (Map.insert name val)

-- | An error in a Scheme program.
data SchemeError
  = ParseError ParseError
  | -- | Required number of arguments, and the arguments given.
    WrongArgCount Int [SExp]
  | -- | Name of the expected type, and the value given.
    WrongType String SExp
  | DivisionByZero
  | -- | A value that was called but isn't a function.
    NotAFunction SExp
  | -- | Name of the special form, and the malformed expression.
    MalformedForm String SExp
  | -- | The cond expression in which no clause matched.
    NoMatchingClause SExp
  | -- | Name of a variable that isn't defined.
    UnboundVariable String
  | -- | A file that couldn't be read.
    FileError IOError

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
showError DivisionByZero = "Division by zero"
showError (NotAFunction e) = "Not a function: " ++ showSExp e
showError (MalformedForm name form) =
  "Malformed " ++ name ++ ": " ++ showSExp form
showError (NoMatchingClause cond) = "No matching clause: " ++ showSExp cond
showError (UnboundVariable name) = "Unbound variable: " ++ name
showError (FileError e) = "Cannot read file: " ++ show e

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
