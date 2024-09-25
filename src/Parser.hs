module Parser where

import Ast
import Control.Monad.Combinators
import Control.Monad.Combinators.Expr
import Control.Monad.Except (MonadError, throwError)
import Data.Set qualified as Set
import Data.Void
import Lexer.Internal
import Text.Megaparsec hiding (parse)
import Text.Megaparsec qualified as Megaparsec

type Parser = Parsec Void TokStream

class GetPos a where
  pos :: Parser a

instance GetPos () where
  pos = pure ()

instance GetPos (Int,Int) where
  pos = do
    sp <- getSourcePos
    pure (unPos sp.sourceLine, unPos sp.sourceColumn)

lParen :: Parser Tok
lParen = single $ PuncT ParenL

rParen :: Parser Tok
rParen = single $ PuncT ParenR

lBrace :: Parser Tok
lBrace = single $ PuncT BraceL

rBrace :: Parser Tok
rBrace = single $ PuncT BraceR

lBracket :: Parser Tok
lBracket = single $ PuncT BracketL

rBracket :: Parser Tok
rBracket = single $ PuncT BracketR

comma :: Parser Tok
comma = single $ PuncT Comma

dot :: Parser Tok
dot = single $ PuncT Dot

ass :: Parser Tok
ass = single $ PuncT Assign

ret :: Parser Tok
ret = single $ KeywordT ReturnK

var :: Parser Tok
var = single $ KeywordT VarK

def :: Parser Tok
def = single $ KeywordT DefK

clss :: Parser Tok
clss  = single $ KeywordT ClassK

identP :: Parser Ident
identP = token m Set.empty
  where m = \case IdentT i -> Just i; _ -> Nothing

paramsP :: Parser Params
paramsP = between lParen rParen p <|> pure []
  where p = identP `sepBy` comma

bodyP :: GetPos a => Parser (Body a)
bodyP = between lBrace rBrace (many stmtP)

ifThenElseP :: GetPos a => Parser (Stmt a)
ifThenElseP = do
  sp <- pos
  _ <- kw IfK
  cond <- exprP
  _ <- kw ThenK
  a <- bodyP
  b <- optional (kw ElseK >> bodyP)
  pure $ IfThenElse sp cond a b
  where
    kw = single . KeywordT

whileP :: GetPos a => Parser (Stmt a)
whileP = (single $ KeywordT WhileK) >> WhileStmt <$> pos <*> exprP <*> bodyP

assignmentP :: GetPos a => Parser (Stmt a)
assignmentP = Assignment <$> pos <*> (try a <|> i) <*> (ass >> exprP)
  where
    a = ArrLVal <$> pos <*> identP <*> between lBracket rBracket exprP
    i = IdLVal <$> pos <*> identP

stmtP :: GetPos a => Parser (Stmt a)
stmtP = choice
  [ var >> (VarDecl <$> pos <*> identP)
  , try assignmentP
  , ifThenElseP
  , whileP
  , ExprStmt <$> pos <*> exprP
  , Return <$> pos <*> (ret >> exprP)
  ]

argsP :: GetPos a => Parser [Expr a]
argsP = between lParen rParen (exprP `sepBy` comma)

litP :: GetPos a => Parser (Expr a)
litP = do
  p <- pos
  Literal p <$> choice
    [ Number p <$> token (\case NumberLitT n -> Just n; _ -> Nothing) Set.empty
    , Str p <$> token (\case StringLitT s -> Just s; _ -> Nothing) Set.empty
    , Boolean p <$> token (\case BooleanLitT b -> Just b; _ -> Nothing) Set.empty
    ]

arrayP :: GetPos a => Parser (Expr a)
arrayP = Array <$> pos <*> between lBracket rBracket (exprP `sepBy` comma)

objectP :: GetPos a => Parser (Expr a)
objectP = Object <$> pos <*> identP <*> objectBodyP
  where
    objectBodyP = between lBrace rBrace (assignP `sepBy` comma)
    assignP = (,) <$> identP <*> (ass >> exprP)

termP :: GetPos a => Parser (Expr a)
termP = choice
  [ try $ Invoke <$> pos <*> (SubR <$> pos <*> identP <*> argsP)
  , try $ objectP
  , litP
  , Id <$> pos <*> identP
  , between lParen rParen exprP
  , arrayP
  ]

exprP :: GetPos a => Parser (Expr a)
exprP = makeExprParser termP operatorTable

(.*.) :: (sp -> op -> t) -> (e1 -> e2 -> op) -> sp -> e1 -> e2 -> t
f .*. g = \sp e1 e2 -> f sp (g e1 e2)

operatorTable :: GetPos a => [[Operator Parser (Expr a)]]
operatorTable =
  [ [ Postfix $ (foldr1 (flip (.))
              <$> some ((\sp a b e -> Invoke sp $ Met sp e a b) <$> pos <*> (dot >> identP) <*> argsP))
    , Postfix $ (\sp a e -> Index sp e a) <$> pos <*> between lBracket rBracket exprP
    ]
  , [ Prefix $ Negate <$> (pos <* p Hyphen)
    , Prefix $ Not <$> (pos <* p Bang)
    ]
  , [ binaryOp Mult (p Star)
    , binaryOp Div (p Slash)
    , binaryOp Mod (p Percent)
    ]
  , [ binaryOp Add (p Cross)
    , binaryOp Sub (p Hyphen)
    ]
  , [ binaryOp GreaterThan (p AngleR)
    , binaryOp GreaterThanOrEquals (p GTE)
    , binaryOp LessThan (p AngleL)
    , binaryOp LessThanOrEquals (p LTE)
    ]
  , [ binaryOp Equals (p EQU)
    , binaryOp NotEquals (p NEQU)
    ]
  , [ binaryOp And (p Ampersand >> p Ampersand) ]
  , [ binaryOp Or (p Pipe >> p Pipe) ]
  ]
  where
    p = single . PuncT
    binaryOp tag ptok = InfixL $ BinaryOp <$> (pos <* ptok) <*> pure tag

classItemP :: GetPos a => Parser (ClassItem a)
classItemP = member <|> method
  where
    member = var >> (ClassMember <$> pos <*> identP)
    method = def >> (ClassMethod <$> pos <*> identP <*> paramsP <*> bodyP)

classP :: GetPos a => Parser (TopLevelDecl a)
classP = clss >> ClassDecl <$> pos <*> identP <*> between lBrace rBrace (many classItemP)

topLevelDeclP :: GetPos a => Parser (TopLevelDecl a)
topLevelDeclP = v <|> s <|> classP
  where
    v = var >> (GlobalVar <$> pos <*> identP)
    s = def >> (Subroutine <$> pos <*> identP <*> paramsP <*> bodyP)

programP :: GetPos a => Parser (Program a)
programP = Program <$> do
  ds <- many topLevelDeclP
  _ <- single EOF
  pure ds

parse :: MonadError String m => FilePath -> TokStream -> m (Program (Int, Int))
parse filePath tks =
  case Megaparsec.parse programP filePath tks of
    Left e -> throwError (errorBundlePretty e)
    Right result -> pure result

