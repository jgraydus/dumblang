module Parser where

import Ast
import Control.Monad.Combinators
import Control.Monad.Combinators.Expr
import Data.Functor (($>))
import Data.Set qualified as Set
import Data.Void
import Lexer.Internal
import Text.Megaparsec

type Parser = Parsec Void TokStream

lParen :: Parser Tok
lParen = single $ PuncT ParenL

rParen :: Parser Tok
rParen = single $ PuncT ParenR

lBrace :: Parser Tok
lBrace = single $ PuncT BraceL

rBrace :: Parser Tok
rBrace = single $ PuncT BraceR

comma :: Parser Tok
comma = single $ PuncT Comma

dot :: Parser Tok
dot = single $ PuncT Dot

identP :: Parser Ident
identP = token m Set.empty
  where m = \case IdentT i -> Just i; _ -> Nothing

paramsP :: Parser Params
paramsP = between lParen rParen p <|> pure []
  where p = identP `sepBy` comma

bodyP :: Parser Body
bodyP = between lBrace rBrace (many stmtP)

ifThenElseP :: Parser Stmt
ifThenElseP = do
  _ <- kw IfK
  cond <- exprP
  _ <- kw ThenK
  a <- bodyP
  b <- optional (kw ElseK >> bodyP)
  pure $ IfThenElse cond a b
  where
    kw = single . KeywordT

whileP :: Parser Stmt
whileP = (single $ KeywordT WhileK) >> WhileStmt <$> exprP <*> bodyP

stmtP :: Parser Stmt
stmtP = choice
  [ DeclStmt <$> declP
  , try $ Assignment <$> identP <*> ((single $ PuncT Assign) >> exprP)
  , ifThenElseP
  , whileP
  , ExprStmt <$> exprP
  , Return <$> ((single $ KeywordT ReturnK) >> exprP)
  ]

argsP :: Parser [Expr]
argsP = between lParen rParen (exprP `sepBy` comma)

litP :: Parser Expr
litP = Literal <$> choice
  [ Number <$> token (\case NumberLitT n -> Just n; _ -> Nothing) Set.empty
  , Str <$> token (\case StringLitT s -> Just s; _ -> Nothing) Set.empty
  , Boolean <$> token (\case BooleanLitT b -> Just b; _ -> Nothing) Set.empty
  ]

termP :: Parser Expr
termP = choice
  [ try $ Invoke <$> (SubR <$> identP <*> argsP)
  , litP
  , Id <$> identP
  , between lParen rParen exprP
  ]

exprP :: Parser Expr
exprP = makeExprParser termP operatorTable

operatorTable :: [[Operator Parser Expr]]
operatorTable =
  [ [ Prefix $ p Hyphen $> Negate
    , InfixL $ dot      $> \a b -> Invoke $ Met a b
    ]
  , [ InfixL $ p Star   $> \a b -> BinaryOp $ Mult a b
    , InfixL $ p Slash  $> \a b -> BinaryOp $ Div a b
    ]
  , [ InfixL $ p Cross  $> \a b -> BinaryOp $ Add a b
    , InfixL $ p Hyphen $> \a b -> BinaryOp $ Sub a b
    ]
  , [ InfixL $ p AngleR $> \a b -> BinaryOp $ GreaterThan a b
    , InfixL $ p GTE    $> \a b -> BinaryOp $ GreaterThanOrEquals a b
    , InfixL $ p AngleL $> \a b -> BinaryOp $ LessThan a b
    , InfixL $ p LTE    $> \a b -> BinaryOp $ LessThanOrEquals a b
    , InfixL $ p EQU    $> \a b -> BinaryOp $ Equals a b
    , InfixL $ p NEQU   $> \a b -> BinaryOp $ NotEquals a b
    ]
  ]
  where
    p :: Punc -> Parser Tok
    p = single . PuncT

declP :: Parser Decl
declP = v <|> s
  where
    v = single (KeywordT VarK) >> (Var <$> identP <*> optional ((single $ PuncT Assign) >> exprP))
    s = single (KeywordT DefK) >> (Subroutine <$> identP <*> paramsP <*> bodyP)

programP :: Parser Program
programP = Program <$> do
  ds <- many declP
  _ <- single EOF
  pure ds

