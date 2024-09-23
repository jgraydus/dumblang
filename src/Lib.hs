module Lib where

import Control.Monad.Except (runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.Text.IO qualified as T
import Interpret qualified
import Lexer qualified
import Parser qualified

run :: FilePath -> IO (Either String ())
run filePath = runExceptT $ do
  source <- liftIO $ T.readFile filePath
  tokStream <- Lexer.lex filePath source
  program <- Parser.parse filePath tokStream
  Interpret.interpret source program

