module Schemer.Eval where

import Control.Monad (foldM)
import Control.Monad.Except (liftEither, throwError)
import Control.Monad.IO.Class (liftIO)
import Schemer.Parse (readExprs)
import Schemer.Types
import System.IO (readFile')
import System.IO.Error (tryIOError)

eval :: Env -> SExp -> IOThrowsError SExp
eval _ e@(Number _) = return e
eval _ e@(String _) = return e
eval _ e@(Bool _) = return e
-- variable
eval env (Symbol name) = getVar env name
-- define
eval env (List [Symbol "define", Symbol name, e]) = do
  val <- eval env e
  liftIO $ defineVar env name val
  return $ Symbol name
-- (define (f x ...) body ...) is short for (define f (lambda (x ...) body ...))
eval env (List (Symbol "define" : List (Symbol name : params) : body@(_ : _))) =
  eval env $ List [Symbol "define", Symbol name, lambda]
  where
    lambda = List $ Symbol "lambda" : List params : body
eval _ e@(List (Symbol "define" : _)) = throwError $ MalformedForm "define" e
-- set!
eval env (List [Symbol "set!", Symbol name, e]) = do
  val <- eval env e
  setVar env name val
  return $ Symbol name
eval _ e@(List (Symbol "set!" : _)) = throwError $ MalformedForm "set!" e
-- quote
eval _ (List [Symbol "quote", e]) = return e
eval _ e@(List (Symbol "quote" : _)) = throwError $ MalformedForm "quote" e
-- if
eval env (List [Symbol "if", test, conseq, alt]) = do
  result <- eval env test
  eval env $ if isTruthy result then conseq else alt
eval _ e@(List (Symbol "if" : _)) = throwError $ MalformedForm "if" e
-- cond
eval env e@(List (Symbol "cond" : clauses)) = evalCond env e clauses
-- and, or
eval env (List (Symbol "and" : es)) = evalAnd env es
eval env (List (Symbol "or" : es)) = evalOr env es
-- lambda
eval env (List (Symbol "lambda" : List params : body@(_ : _)))
  | Just names <- mapM symbolName params = return $ Lambda names body env
eval _ e@(List (Symbol "lambda" : _)) = throwError $ MalformedForm "lambda" e
-- function call
eval env (List (func : args)) = do
  f <- eval env func
  vals <- mapM (eval env) args
  apply f vals
eval _ e = throwError $ MalformedForm "expression" e

symbolName :: SExp -> Maybe String
symbolName (Symbol name) = Just name
symbolName _ = Nothing

-- | Every value except #f counts as true.
isTruthy :: SExp -> Bool
isTruthy (Bool False) = False
isTruthy _ = True

-- | Try the clauses of the given cond expression in order. Each clause is
-- @(test expression)@, and the last one can be @(else expression)@.
-- It is an error if no clause matches.
evalCond :: Env -> SExp -> [SExp] -> IOThrowsError SExp
evalCond _ cond [] = throwError $ NoMatchingClause cond
evalCond env _ [List [Symbol "else", e]] = eval env e
evalCond _ _ (clause@(List (Symbol "else" : _)) : _) =
  throwError $ MalformedForm "cond clause" clause
evalCond env cond (List [test, e] : rest) = do
  result <- eval env test
  if isTruthy result then eval env e else evalCond env cond rest
evalCond _ _ (clause : _) = throwError $ MalformedForm "cond clause" clause

-- | Evaluate expressions in order, stopping at the first false one.
-- Returns the last value evaluated, or #t if there are no expressions.
evalAnd :: Env -> [SExp] -> IOThrowsError SExp
evalAnd _ [] = return $ Bool True
evalAnd env [e] = eval env e
evalAnd env (e : es) = do
  result <- eval env e
  if isTruthy result then evalAnd env es else return result

-- | Evaluate expressions in order, stopping at the first true one.
-- Returns the last value evaluated, or #f if there are no expressions.
evalOr :: Env -> [SExp] -> IOThrowsError SExp
evalOr _ [] = return $ Bool False
evalOr env [e] = eval env e
evalOr env (e : es) = do
  result <- eval env e
  if isTruthy result then return result else evalOr env es

-- | Evaluate the expressions of a file in an environment, stopping at the
-- first error. Returns the last value, or #t if there are no expressions.
load :: Env -> [SExp] -> IOThrowsError SExp
load env [String path] = do
  source <- readSource path
  exprs <- liftEither $ readExprs path source
  foldM (\_ e -> eval env e) (Bool True) exprs
load _ [e] = throwError $ WrongType "string" e
load _ args = throwError $ WrongArgCount 1 args

-- | Read a file, turning a failure into a Scheme error.
readSource :: FilePath -> IOThrowsError String
readSource path = do
  result <- liftIO $ tryIOError $ readFile' path
  case result of
    Left err -> throwError $ FileError err
    Right text -> return text

-- | Print a value on its own line. Returns the value.
display :: [SExp] -> IOThrowsError SExp
display [e] = liftIO $ e <$ putStrLn (showSExp e)
display args = throwError $ WrongArgCount 1 args

-- | Call a function value with evaluated arguments.
apply :: SExp -> [SExp] -> IOThrowsError SExp
apply (Primitive _ f) args = liftEither $ f args
apply (IOPrimitive _ f) args = f args
apply (Lambda params body closure) args
  | length params /= length args =
      throwError $ WrongArgCount (length params) args
  | otherwise = do
      env <- liftIO $ extendEnv (zip params args) closure
      evalBody env body
apply e _ = throwError $ NotAFunction e

-- | Evaluate a function body in order, returning the value of the last
-- expression.
evalBody :: Env -> [SExp] -> IOThrowsError SExp
evalBody _ [] = error "evalBody: empty body"
evalBody env [e] = eval env e
evalBody env (e : es) = eval env e >> evalBody env es

-- | Create an environment containing the primitives.
primitiveEnv :: IO Env
primitiveEnv = do
  env <- extendEnv [(name, Primitive name f) | (name, f) <- primitives] []
  -- load always uses this environment, wherever it is called from
  defineVar env "load" $ IOPrimitive "load" (load env)
  defineVar env "display" $ IOPrimitive "display" display
  return env

primitives :: [(String, [SExp] -> ThrowsError SExp)]
primitives =
  [ -- numbers
    ("+", arithmetic (+)),
    ("-", arithmetic (-)),
    ("*", arithmetic (*)),
    ("quotient", division quot),
    ("remainder", division rem),
    ("=", comparison (==)),
    ("<", comparison (<)),
    (">", comparison (>)),
    ("number?", unary $ return . Bool . isNumber),
    -- lists
    ("car", unary car),
    ("cdr", unary cdr),
    ("cons", binary cons),
    ("list", return . List),
    ("null?", unary $ return . Bool . isNull),
    ("pair?", unary $ return . Bool . isPair),
    -- symbols
    ("symbol?", unary $ return . Bool . isSymbol),
    -- equivalence
    ("eq?", binary $ \a b -> return . Bool $ eq a b)
  ]

-- | Make a primitive that takes exactly one argument.
unary :: (SExp -> ThrowsError SExp) -> [SExp] -> ThrowsError SExp
unary f [a] = f a
unary _ args = throwError $ WrongArgCount 1 args

-- | Make a primitive that takes exactly two arguments.
binary :: (SExp -> SExp -> ThrowsError SExp) -> [SExp] -> ThrowsError SExp
binary f [a, b] = f a b
binary _ args = throwError $ WrongArgCount 2 args

arithmetic :: (Integer -> Integer -> Integer) -> [SExp] -> ThrowsError SExp
arithmetic op = binary $ \a b ->
  Number <$> (op <$> expectNumber a <*> expectNumber b)

-- | Like 'arithmetic', but the second argument can't be zero.
division :: (Integer -> Integer -> Integer) -> [SExp] -> ThrowsError SExp
division _ [Number _, Number 0] = throwError DivisionByZero
division op args = arithmetic op args

comparison :: (Integer -> Integer -> Bool) -> [SExp] -> ThrowsError SExp
comparison op = binary $ \a b ->
  Bool <$> (op <$> expectNumber a <*> expectNumber b)

expectNumber :: SExp -> ThrowsError Integer
expectNumber (Number n) = return n
expectNumber e = throwError $ WrongType "number" e

isNumber :: SExp -> Bool
isNumber (Number _) = True
isNumber _ = False

isSymbol :: SExp -> Bool
isSymbol (Symbol _) = True
isSymbol _ = False

-- | Only the empty list is null.
isNull :: SExp -> Bool
isNull (List []) = True
isNull _ = False

-- | A pair is any non-empty list.
isPair :: SExp -> Bool
isPair (List (_ : _)) = True
isPair _ = False

car :: SExp -> ThrowsError SExp
car (List (x : _)) = return x
car e = throwError $ WrongType "non-empty list" e

cdr :: SExp -> ThrowsError SExp
cdr (List (_ : xs)) = return $ List xs
cdr e = throwError $ WrongType "non-empty list" e

-- | The second argument must be a list.
cons :: SExp -> SExp -> ThrowsError SExp
cons x (List xs) = return $ List (x : xs)
cons _ e = throwError $ WrongType "list" e

-- | @eq?@: non-empty lists, strings and lambdas are never equal,
-- since we don't track the identity of objects.
eq :: SExp -> SExp -> Bool
eq (Symbol a) (Symbol b) = a == b
eq (Number a) (Number b) = a == b
eq (Bool a) (Bool b) = a == b
eq (List []) (List []) = True
eq (Primitive a _) (Primitive b _) = a == b
eq (IOPrimitive a _) (IOPrimitive b _) = a == b
eq _ _ = False
