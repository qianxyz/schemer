module Schemer
  ( -- * Values and errors
    SExp,
    SchemeError,

    -- * Running code
    evalString,

    -- * Rendering
    render,
  )
where

import Data.Text (unpack)
import Data.Text.Display (Display, display)
import Schemer.Error
import Schemer.Eval
import Schemer.Parse
import Schemer.Types

-- | Parse a single expression from source and evaluate it.
evalString :: String -> Either SchemeError SExp
evalString source = readExpr source >>= eval

-- | Render a value or an error as a string.
render :: (Display a) => a -> String
render = unpack . display
