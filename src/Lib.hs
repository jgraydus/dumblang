module Lib where

import Ast
import Parser
import System.Environment (getArgs)
import System.Exit (exitFailure)

execute :: Program -> IO ()
execute _ = pure ()

run :: IO ()
run = do
  args <- getArgs
  case args of
    [] -> do
      putStrLn "please provide a path to the program as the first argument"
      exitFailure
    (path : _) -> do
      putStrLn "DUMBLANG 0.1"
      txt <- readFile path
      let program = undefined -- parse txt
      execute program
      putStrLn "DONE"

