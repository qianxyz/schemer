module Main (main) where

import Control.Monad (when)
import Schemer
import System.Console.GetOpt
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure), exitFailure, exitWith)
import System.IO

data Flag = Code String | Interactive | Help
  deriving (Eq)

options :: [OptDescr Flag]
options =
  [ Option "c" [] (ReqArg Code "CODE") "run CODE",
    Option "i" [] (NoArg Interactive) "start the REPL afterwards",
    Option "h" [] (NoArg Help) "show this help"
  ]

usage :: String
usage = usageInfo "usage: schemer [-i] [FILE | -c CODE]\n" options

main :: IO ()
main = do
  args <- getArgs
  env <- primitiveEnv
  let (flags, files, errors) = getOpt Permute options args
      codes = [code | Code code <- flags]
      interactive = Interactive `elem` flags
      finish (Left err) = printError err >> exitFailure
      finish (Right _) = when interactive $ repl env
  case (codes, files) of
    _ | not (null errors) -> badUsage $ concat errors
    _ | Help `elem` flags -> putStr usage
    ([], []) -> repl env
    ([code], []) -> evalString env code >>= finish
    ([], [file]) -> evalFile env file >>= finish
    _ -> badUsage "expected a single FILE or -c CODE\n"

badUsage :: String -> IO ()
badUsage message = do
  hPutStr stderr $ message ++ usage
  exitWith $ ExitFailure 2

-- | Evaluate one line at a time until end of input, printing each result.
repl :: Env -> IO ()
repl env = do
  putStr "schemer> "
  hFlush stdout
  done <- isEOF
  if done
    then putStrLn ""
    else do
      line <- getLine
      evalString env line >>= either printError (mapM_ $ putStrLn . showSExp)
      repl env

printError :: SchemeError -> IO ()
printError err = putStrLn $ "Error: " ++ showError err
