module Lexer where

import Control.Monad.Combinators
import Data.Foldable (toList)
import Data.List.NonEmpty (nonEmpty)
import Data.Proxy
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

kwLength :: Keyword -> Int
kwLength = \case
  VarK -> 3
  DefK -> 3
  WhileK -> 5
  IfK -> 2
  ThenK -> 4
  ElseK -> 4
  ReturnK -> 6

data Punc
  = ParenL | ParenR | BraceL | BraceR | AngleL | AngleR | LTE | GTE | NE | Assign
  | Dot | Comma | Equ | Bang | Cross | Hyphen | Asterix | Slash
  deriving (Eq, Ord, Show)

puncLength :: Punc -> Int
puncLength = \case
  LTE -> 2
  GTE -> 2
  Equ -> 2
  NE  -> 2
  _   -> 1

data Tok
  = KeywordT Keyword
  | PuncT Punc
  | IdentT Text
  | StringLitT Text
  | NumberLitT Scientific
  | BooleanLitT Bool
  | EOF
  deriving (Eq, Ord, Show)

keyword :: Lexer Tok
keyword = lexeme $ KeywordT <$> choice keywords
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
    kw t k = k <$ (string t <* notFollowedBy alphaNumChar)

punc :: Lexer Tok
punc = lexeme $ PuncT <$> choice xs
  where
    xs = [ ParenL  <$ (char '(')
         , ParenR  <$ (char ')')
         , BraceL  <$ (char '{')
         , BraceR  <$ (char '}')
         , LTE     <$ (string "<=")
         , GTE     <$ (string ">=")
         , AngleL  <$ (char '<')
         , AngleR  <$ (char '>')
         , Dot     <$ (char '.')
         , Comma   <$ (char ',')
         , Equ     <$ (string "==")
         , Assign  <$ (char '=')
         , NE      <$ (string "!=")
         , Bang    <$ (char '!')
         , Cross   <$ (char '+')
         , Hyphen  <$ (char '-')
         , Asterix <$ (char '*')
         , Slash   <$ (char '/')
         ]

ident :: Lexer Tok
ident = lexeme $ do
  first <- letterChar
  rest  <- many alphaNumChar
  _ <- sc
  pure . IdentT . T.pack $ (first:rest)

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
    t = True <$ string "true"
    f = False <$ string "false"

tokenLexer :: Lexer [Tok]
tokenLexer = do
  _ <- sc
  toks <- many $ choice [numberLit, keyword, punc, ident, stringLit, booleanLit ]
  _ <- sc
  _ <- eof
  pure $ toks <> [EOF]

lexer :: Lexer TokStream
lexer = do
  source <- stateInput <$> getParserState
  _ <- sc
  toks <- many $ choice [ wrap numberLit
                        , wrap keyword
                        , wrap punc
                        , wrap ident
                        , wrap stringLit
                        , wrap booleanLit ]
  _ <- sc
  end <- wrap $ EOF <$ eof
  pure $ TokStream { inner = toks <> [end], source }
  where
    wrap p = do
      sourcePos <- pstateSourcePos . statePosState <$> getParserState
      result <- p
      pure (result, sourcePos)

tokSize :: Tok -> Pos
tokSize = mkPos . \case
  KeywordT k -> kwLength k
  PuncT p -> puncLength p
  IdentT t -> T.length t
  StringLitT t -> T.length t
  NumberLitT n -> length (show n)
  BooleanLitT b -> if b then 4 else 5
  EOF -> 0

data TokStream = TokStream
  { inner :: [(Tok, SourcePos)]
  , source :: Text
  } deriving (Show)

instance Stream TokStream where
  type Token TokStream = Tok
  type Tokens TokStream = [Tok]

  tokenToChunk _ t = [t]
  tokensToChunk _ = id
  chunkToTokens _ = id
  chunkLength _ = length
  chunkEmpty _ = null

  take1_ TokStream { inner, source } = case inner of
    []           -> Nothing
    ((t,_) : ts) -> Just (t, TokStream { inner = ts, source })

  takeN_ n s@TokStream { inner, source }
    | n <= 0     = Just ([], s)
    | null inner = Nothing
    | otherwise  = let (pre, post) = splitAt n inner
                   in  Just (map fst pre, TokStream { inner = post, source })

  takeWhile_ p TokStream { inner, source } =
    let (xs, ys) = span (p . fst) inner
    in  (map fst xs, TokStream { inner = ys, source})

instance VisualStream TokStream where
  showTokens _ = show . toList  -- TODO fix

instance TraversableStream TokStream where
  reachOffset o ps = (displayLine, newPosState)
    where
      TokStream { inner, source } = ps.pstateInput
      (before, after) = splitAt (o - ps.pstateOffset) inner
      charsConsumed = case nonEmpty before of
        Nothing -> 0
        Just ne -> tokensLength (Proxy @TokStream) (fmap fst ne)
      (beforeTxt, afterTxt) = T.splitAt charsConsumed source
      preLine = T.takeWhileEnd (/= '\n') beforeTxt
      restOfLine = T.takeWhile (/= '\n') afterTxt
      newSourcePos = case (after, inner) of
        ([], [])   -> ps.pstateSourcePos
        ([], ts)   -> snd (last ts)
        ((x:_), _) -> snd x
      sameLine = newSourcePos.sourceLine == ps.pstateSourcePos.sourceLine
      prefix = if sameLine then T.pack ps.pstateLinePrefix <> preLine else preLine
      displayLine = Just $ T.unpack $ prefix <> restOfLine
      newPosState = ps { pstateInput = TokStream { inner = after, source = afterTxt }
                       , pstateOffset = max ps.pstateOffset o
                       , pstateSourcePos = newSourcePos
                       , pstateLinePrefix = T.unpack prefix
                       }

