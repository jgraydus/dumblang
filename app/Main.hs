module Main where

import Lib
import System.Environment

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> pure ()
    (path:_) -> run path >> pure ()

