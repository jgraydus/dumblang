module Lexer.Internal where

import Data.Foldable (toList)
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
  = VarK | DefK | WhileK | IfK | ThenK | ElseK | ReturnK | ClassK
  deriving (Bounded, Enum, Eq, Ord)

instance Show Keyword where
  show = \case
    VarK    -> "var"
    DefK    -> "def"
    WhileK  -> "while"
    IfK     -> "if"
    ThenK   -> "then"
    ElseK   -> "else"
    ReturnK -> "return"
    ClassK  -> "class"

keywordSize :: Keyword -> Pos
keywordSize = mkPos . length . show

data Punc
  = LTE | GTE | EQU | NEQU | Assign | Dot | Comma | Cross | Hyphen | Star | Percent | Slash
  | AngleL | AngleR | BraceL | BraceR | BracketL | BracketR | ParenL | ParenR | Ampersand
  | Pipe | Bang
  deriving (Bounded, Enum, Eq, Ord)

instance Show Punc where
  show = \case
    LTE       -> "<="
    GTE       -> ">="
    EQU       -> "=="
    NEQU      -> "!="
    Assign    -> "="
    Dot       -> "."
    Comma     -> ","
    Cross     -> "+"
    Hyphen    -> "-"
    Star      -> "*"
    Percent   -> "%"
    Slash     -> "/"
    AngleL    -> "<"
    AngleR    -> ">"
    BraceL    -> "{"
    BraceR    -> "}"
    BracketL  -> "["
    BracketR  -> "]"
    ParenL    -> "("
    ParenR    -> ")"
    Ampersand -> "&"
    Pipe      -> "|"
    Bang      -> "!"

puncSize :: Punc -> Pos
puncSize = mkPos . length . show

data Tok
  = KeywordT Keyword
  | PuncT Punc
  | IdentT Text
  | StringLitT Text
  | NumberLitT Scientific
  | BooleanLitT Bool
  | EOF
  deriving (Eq, Ord)

instance Show Tok where
  show = \case
    KeywordT k -> show k
    PuncT p -> show p
    IdentT t -> T.unpack t
    StringLitT t -> show t
    NumberLitT n -> show n
    BooleanLitT b -> show b
    EOF -> "EOF" 

tokSize :: Tok -> Pos
tokSize = \case
  KeywordT k -> keywordSize k
  PuncT p -> puncSize p
  IdentT t -> mkPos $ T.length t
  StringLitT t -> mkPos $ T.length t
  NumberLitT n -> mkPos . length . show $ n
  BooleanLitT b -> mkPos $ if b then 4 else 5
  EOF -> mkPos 0

withPos :: Lexer a -> Lexer (a, SourcePos)
withPos p = do
  sourcePos <- getSourcePos
  result <- p
  pure (result, sourcePos)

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
  showTokens _ = show . toList

instance TraversableStream TokStream where
  reachOffset o ps = (displayLine, newPosState)
    where
      TokStream { inner, source } = ps.pstateInput
      (before, after) = splitAt (o - ps.pstateOffset) inner
      newSourcePos = case (after, inner) of
        ([], [])   -> ps.pstateSourcePos
        ([], ts)   -> snd (last ts)
        ((x:_), _) -> snd x
      displayLine = Just . T.unpack $ (T.lines source) !! (unPos newSourcePos.sourceLine - 1)
      newPosState = ps { pstateInput = TokStream { inner = after, source }
                       , pstateOffset = ps.pstateOffset + length before
                       , pstateSourcePos = newSourcePos
                       , pstateLinePrefix = ""
                       }

