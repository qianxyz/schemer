module Schemer
  ( -- * Values and errors
    SExp,
    showSExp,
    SchemeError,
    showError,

    -- * Running code
    evalString,
  )
where

import Schemer.Error
import Schemer.Eval
import Schemer.Parse
import Schemer.Types

-- | Parse a single expression from source and evaluate it.
evalString :: String -> Either SchemeError SExp
evalString source = readExpr source >>= eval
