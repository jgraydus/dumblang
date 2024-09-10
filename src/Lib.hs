module Lib where

import Ast
import Data.Text.IO qualified as T
import Lexer
import Parser
import Text.Megaparsec
-- import System.Environment (getArgs)
-- import System.Exit (exitFailure)

run :: IO ()
run = do
  s <- T.readFile "examples/fib.dumb"
  case parse tokenLexer "" s of
    Left _ -> error "lexer failed"
    Right t -> do
      case parse programP "" t of
        Left e -> print e
        Right r -> print r


