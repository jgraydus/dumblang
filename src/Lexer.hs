module Lexer where

import Control.Monad.Combinators
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Void
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.Char.Lexer qualified as L

type Lexer = Parsec Void Text

-- whitespace consumer
sc :: Lexer ()
sc = L.space space1 (L.skipLineComment "//") (L.skipBlockComment "/*" "*/")

-- convert any parser to a parser that consumes all trailing whitespace
lexeme :: Lexer a -> Lexer a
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
  = ParenL | ParenR | BraceL | BraceR | AngleL | AngleR | LTE | GTE | NE | Assign
  | Dot | Comma | Equ | Bang | Cross | Hyphen | Asterix | Slash
  deriving (Eq, Ord, Show)

data Tok
  = KeywordT Keyword
  | PuncT Punc
  | IdentT Text
  | StringLitT Text
  | NumberLitT Scientific
  | BooleanLitT Bool
  deriving (Eq, Ord, Show)

-- TODO these instances are definately wrong
instance VisualStream [Tok] where
  showTokens _ = show

instance TraversableStream [Tok] where
  reachOffset _ p = (Nothing, p)

keyword :: Lexer Tok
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
    kw :: Text -> Keyword -> Lexer Keyword
    kw t k = k <$ lexeme (string t <* notFollowedBy alphaNumChar)

punc :: Lexer Tok
punc = PuncT <$> choice xs
  where
    xs = [ ParenL    <$ lexeme (char '(')
         , ParenR    <$ lexeme (char ')')
         , BraceL    <$ lexeme (char '{')
         , BraceR    <$ lexeme (char '}')
         , LTE       <$ lexeme (string "<=")
         , GTE       <$ lexeme (string ">=")
         , AngleL    <$ lexeme (char '<')
         , AngleR    <$ lexeme (char '>')
         , Dot       <$ lexeme (char '.')
         , Comma     <$ lexeme (char ',')
         , Equ       <$ lexeme (string "==")
         , Assign    <$ lexeme (char '=')
         , NE        <$ lexeme (string "!=")
         , Bang      <$ lexeme (char '!')
         , Cross     <$ lexeme (char '+')
         , Hyphen    <$ lexeme (char '-')
         , Asterix   <$ lexeme (char '*')
         , Slash     <$ lexeme (char '/')
         ]

ident :: Lexer Tok
ident = lexeme $ do
  first <- letterChar
  rest  <- many alphaNumChar
  _ <- sc
  pure . IdentT . T.pack $ (first:rest)

stringLit :: Lexer Tok
stringLit = StringLitT . T.pack <$> s
  where
    s :: Lexer String
    s = char '\"' *> manyTill L.charLiteral (char '\"')

numberLit :: Lexer Tok
numberLit = NumberLitT <$> lexeme L.scientific

booleanLit :: Lexer Tok
booleanLit = BooleanLitT <$> (t <|> f)
  where
    t = True <$ lexeme (string "true")
    f = False <$ lexeme (string "false")

tokenLexer :: Lexer [Tok]
tokenLexer = do
  _ <- sc
  toks <- many $ choice [numberLit, keyword, punc, ident, stringLit, booleanLit]
  _ <- sc
  _ <- eof
  pure toks

