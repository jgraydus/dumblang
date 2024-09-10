module Lexer (
  Keyword(..),
  Punc(..),
  Tok(..),
  tokenParser
) where

import Control.Monad.Combinators
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = Parsec Void Text

sc :: Parser ()
sc = L.space space1 (L.skipLineComment "//") (L.skipBlockComment "/*" "*/")

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

data Keyword
  = VarK
  | DefK
  | WhileK
  | IfK
  | ThenK
  | ElseK
  | ReturnK
  deriving (Eq, Ord, Show)

data Punc
  = ParenL | ParenR | BraceL | BraceR | AngleL | AngleR
  | Dot | Comma | Equal | Bang | Plus | Minus | Mul | Divide
  deriving (Eq, Ord, Show)

data Tok
  = KeywordT Keyword
  | PuncT Punc
  | IdentT Text
  | StringLitT Text
  | NumberLitT Scientific
  | BooleanLitT Bool
  deriving (Eq, Ord, Show)

keyword :: Parser Tok
keyword = KeywordT <$> choice keywords
  where
    keywords = [ kw "var" VarK
               , kw "def" DefK
               , kw "while" WhileK
               , kw "if" IfK
               , kw "then" ThenK
               , kw "else" ElseK
               , kw "return" ReturnK
               ]
    kw :: Text -> Keyword -> Parser Keyword
    kw t k = k <$ lexeme (string t <* notFollowedBy alphaNumChar)

punc :: Parser Tok
punc = PuncT <$> choice xs
  where
    xs = [ ParenL <$ lexeme (char '(')
         , ParenR <$ lexeme (char ')')
         , BraceL <$ lexeme (char '{')
         , BraceR <$ lexeme (char '}')
         , AngleL <$ lexeme (char '<')
         , AngleR <$ lexeme (char '>')
         , Dot    <$ lexeme (char '.')
         , Comma  <$ lexeme (char ',')
         , Equal  <$ lexeme (char '=')
         , Bang   <$ lexeme (char '!')
         , Plus   <$ lexeme (char '+')
         , Minus  <$ lexeme (char '-')
         , Mul    <$ lexeme (char '*')
         , Divide <$ lexeme (char '/')
         ]

ident :: Parser Tok
ident = lexeme $ do
  first <- letterChar
  rest  <- many alphaNumChar
  _ <- sc
  pure . IdentT . T.pack $ (first:rest)

stringLit :: Parser Tok
stringLit = StringLitT . T.pack <$> s
  where
    s :: Parser String
    s = char '\"' *> manyTill L.charLiteral (char '\"')

numberLit :: Parser Tok
numberLit = NumberLitT <$> lexeme (L.signed empty L.scientific)

booleanLit :: Parser Tok
booleanLit = BooleanLitT <$> (t <|> f)
  where
    t = True <$ lexeme (string "true")
    f = False <$ lexeme (string "false")

tokenParser :: Parser [Tok]
tokenParser = do
  _ <- sc
  toks <- many $ choice [keyword, punc, ident, stringLit, numberLit, booleanLit]
  _ <- sc
  _ <- eof
  pure toks

