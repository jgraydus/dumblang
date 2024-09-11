module Lexer where

import Control.Monad.Combinators
import Data.Functor (($>))
import Data.Text qualified as T
import Lexer.Internal
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L

keyword :: Lexer Tok
keyword = lexeme $ KeywordT <$> choice keywords
  where
    keywords = map kw (enumFrom minBound)
    p = string . T.pack . show
    kw k = (p k <* notFollowedBy alphaNumChar) $> k

punc :: Lexer Tok
punc = lexeme $ PuncT <$> choice ps
  where
    ps = map mk (enumFrom minBound)
    mk p = (string . T.pack . show $ p) $> p

ident :: Lexer Tok
ident = lexeme $ do
  first <- letterChar
  rest  <- many alphaNumChar
  pure . IdentT . T.pack $ (first : rest)

stringLit :: Lexer Tok
stringLit = lexeme $ StringLitT . T.pack <$> s
  where
    s :: Lexer String
    s = char '\"' *> manyTill L.charLiteral (char '\"')

numberLit :: Lexer Tok
numberLit = lexeme $ NumberLitT <$> L.scientific

booleanLit :: Lexer Tok
booleanLit = lexeme $ BooleanLitT <$> (t <|> f)
  where
    t = string "true"  $> True
    f = string "false" $> False

lexer :: Lexer TokStream
lexer = do
  source <- stateInput <$> getParserState
  _ <- sc
  toks <- many $ choice tokenParsers
  end <- withPos $ EOF <$ eof
  pure $ TokStream { inner = toks <> [end], source }
  where
    tokenParsers = map withPos [ numberLit, keyword, punc, ident, stringLit, booleanLit ]
    withPos p = do
      sourcePos <- pstateSourcePos . statePosState <$> getParserState
      result <- p
      pure (result, sourcePos)

