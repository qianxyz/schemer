module Schemer
  ( -- * Values and errors
    SExp,
    showSExp,
    SchemeError,
    showError,

    -- * Running code
    Env,
    nullEnv,
    evalString,
  )
where

import Control.Monad.Except (liftEither, runExceptT)
import Schemer.Env
import Schemer.Error
import Schemer.Eval
import Schemer.Parse
import Schemer.Types

-- | Parse a single expression from source and evaluate it in an environment.
evalString :: Env -> String -> IO (Either SchemeError SExp)
evalString env source = runExceptT $ liftEither (readExpr source) >>= eval env
