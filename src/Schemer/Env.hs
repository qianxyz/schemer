module Schemer.Env where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.IORef
import Data.Map (Map)
import Data.Map qualified as Map
import Schemer.Error
import Schemer.Types

-- | A frame is a mutable map from names to values.
type Frame = IORef (Map String SExp)

-- | An environment is a chain of frames.
type Env = [Frame]

-- | Create an empty environment.
nullEnv :: IO Env
nullEnv = do
  frame <- newIORef Map.empty
  return [frame]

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

-- | Add a new variable to the top level of the environment.
defineVar :: Env -> String -> SExp -> IOThrowsError ()
defineVar [] name _ = throwError $ UnboundVariable name -- unreachable
defineVar (frame : _) name val =
  liftIO $ modifyIORef frame (Map.insert name val)
