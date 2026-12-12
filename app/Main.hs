module Main (main) where

import Schemer
import System.Environment

main :: IO ()
main = do
  (expr : _) <- getArgs
  case evalString expr of
    Left err -> putStrLn $ "Error: " ++ render err
    Right val -> putStrLn $ "OK: " ++ render val
