module Main where

import Lib
import System.Environment

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> pure ()
    (path:_) -> do
       result <- run path
       case result of
         Left err -> putStrLn err
         Right _ -> pure ()

