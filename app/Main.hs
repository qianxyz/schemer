module Main (main) where

import Control.Monad (unless)
import Data.Char (isSpace)
import Schemer
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO

-- | With no arguments, start the REPL; with one, evaluate it and exit.
main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> primitiveEnv >>= repl
    [source] -> primitiveEnv >>= \env -> evalAndPrint env source
    _ -> do
      hPutStrLn stderr "usage: schemer [EXPR]"
      exitFailure

-- | Evaluate one line at a time until end of input.
repl :: Env -> IO ()
repl env = do
  putStr "schemer> "
  hFlush stdout
  done <- isEOF
  if done
    then putStrLn ""
    else do
      line <- getLine
      unless (all isSpace line) $ evalAndPrint env line
      repl env

evalAndPrint :: Env -> String -> IO ()
evalAndPrint env source = do
  result <- evalString env source
  putStrLn $ case result of
    Left err -> "Error: " ++ showError err
    Right val -> showSExp val
