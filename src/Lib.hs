module Lib where

import Data.Text.IO qualified as T
import Lexer
import Parser
import Text.Megaparsec
-- import System.Environment (getArgs)
import System.Exit (exitFailure)

run :: IO ()
run = do
  s <- T.readFile "examples/fib.dumb"
  case parse lexer "" s of
    Left e -> do
      putStrLn (errorBundlePretty e)
      exitFailure
    Right t -> do
      case parse programP "" t of
        Left e -> putStrLn (errorBundlePretty e)
        Right r -> print r


