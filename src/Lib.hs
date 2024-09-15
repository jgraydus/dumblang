module Lib where

import Control.Monad (forM_)
import Data.Text.IO qualified as T
import Lexer
import Parser
import Text.Megaparsec
-- import System.Environment (getArgs)
import System.Exit (exitFailure)

examples :: [FilePath]
examples =
  [ "examples/fib.dumb"
  , "examples/primes.dumb"
  , "examples/class.dumb"
  ]

run :: FilePath -> IO ()
run example = do
  s <- T.readFile example
  case parse lexer "" s of
    Left e -> do
      putStrLn (errorBundlePretty e)
      exitFailure
    Right t -> parseTest programP t

runAll :: IO ()
runAll = forM_ examples $ \example -> do
  putStrLn example
  run example

