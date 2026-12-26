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
    [] -> repl
    [source] -> evalAndPrint source
    _ -> do
      hPutStrLn stderr "usage: schemer [EXPR]"
      exitFailure

-- | Evaluate one line at a time until end of input.
repl :: IO ()
repl = do
  putStr "schemer> "
  hFlush stdout
  done <- isEOF
  if done
    then putStrLn ""
    else do
      line <- getLine
      unless (all isSpace line) $ evalAndPrint line
      repl

evalAndPrint :: String -> IO ()
evalAndPrint source = putStrLn $ case evalString source of
  Left err -> "Error: " ++ showError err
  Right val -> showSExp val
