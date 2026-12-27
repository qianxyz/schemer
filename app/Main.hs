module Main (main) where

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
      evalAndPrint env line
      repl env

evalAndPrint :: Env -> String -> IO ()
evalAndPrint env source = do
  result <- evalString env source
  case result of
    Left err -> putStrLn $ "Error: " ++ showError err
    Right vals -> mapM_ (putStrLn . showSExp) vals
