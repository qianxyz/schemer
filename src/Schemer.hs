module Schemer
  ( -- * Values and errors
    SExp,
    showSExp,
    SchemeError,
    showError,

    -- * Running code
    Env,
    primitiveEnv,
    evalString,
    evalFile,
  )
where

import Control.Monad.Except (liftEither, runExceptT)
import Schemer.Eval
import Schemer.Parse
import Schemer.Types

-- | Parse all expressions from source and evaluate them in order in an
-- environment, stopping at the first error.
evalString :: Env -> String -> IO (Either SchemeError [SExp])
evalString env source =
  runExceptT $ liftEither (readExprs "<input>" source) >>= mapM (eval env)

-- | Evaluate a file in an environment, stopping at the first error.
-- Returns the last value.
evalFile :: Env -> FilePath -> IO (Either SchemeError SExp)
evalFile env path = runExceptT $ load env [String path]
