module Lexer.Internal where

import Control.Monad.Combinators
import Data.Foldable (toList)
import Data.Functor (($>))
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
  = VarK | DefK | WhileK | IfK | ThenK | ElseK | ReturnK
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

keywordSize :: Keyword -> Pos
keywordSize = mkPos . length . show

data Punc
  = LTE | GTE | EQU | NEQU | Assign | Dot | Comma | Cross | Hyphen | Star | Slash
  | AngleL | AngleR | BraceL | BraceR | BracketL | BracketR | ParenL | ParenR
  deriving (Bounded, Enum, Eq, Ord)

instance Show Punc where
  show = \case
    LTE      -> "<="
    GTE      -> ">="
    EQU      -> "=="
    NEQU     -> "!="
    Assign   -> "="
    Dot      -> "."
    Comma    -> ","
    Cross    -> "+"
    Hyphen   -> "-"
    Star     -> "*"
    Slash    -> "/"
    AngleL   -> "<"
    AngleR   -> ">"
    BraceL   -> "{"
    BraceR   -> "}"
    BracketL -> "["
    BracketR -> "]"
    ParenL   -> "("
    ParenR   -> ")"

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
  deriving (Eq, Ord, Show)

tokSize :: Tok -> Pos
tokSize = \case
  KeywordT k -> keywordSize k
  PuncT p -> puncSize p
  IdentT t -> mkPos $ T.length t
  StringLitT t -> mkPos $ T.length t
  NumberLitT n -> mkPos . length . show $ n
  BooleanLitT b -> mkPos $ if b then 4 else 5
  EOF -> mkPos 0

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

