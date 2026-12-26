module Schemer.Env where

import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.IORef
import Data.Maybe (isJust)
import Schemer.Error
import Schemer.Types

-- | An environment is a mutable mapping from names to mutable values.
type Env = IORef [(String, IORef SExp)]

-- | Create an empty environment.
nullEnv :: IO Env
nullEnv = newIORef []

-- | Check if a name is bound in the environment.
isBound :: Env -> String -> IO Bool
isBound env name = readIORef env >>= return . isJust . lookup name

getVar :: Env -> String -> IOThrowsError SExp
getVar env name = do
  vars <- liftIO $ readIORef env
  maybe
    (throwError $ UnboundVariable name)
    (liftIO . readIORef)
    (lookup name vars)
