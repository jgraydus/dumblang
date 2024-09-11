module Parser where

import Ast
import Control.Monad.Combinators
import Control.Monad.Combinators.Expr
import Data.Set qualified as Set
import Data.Void
import Lexer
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

funCallP :: Parser Expr
funCallP = FunCall <$> identP <*> argsP

termP :: Parser Expr
termP = choice
  [ try funCallP
  , Number <$> token (\case NumberLitT n -> Just n; _ -> Nothing) Set.empty
  , Str <$> token (\case StringLitT s -> Just s; _ -> Nothing) Set.empty
  , Boolean <$> token (\case BooleanLitT b -> Just b; _ -> Nothing) Set.empty
  , Id <$> identP
  , between lParen rParen exprP
  ]

exprP :: Parser Expr
exprP = makeExprParser termP operatorTable

operatorTable :: [[Operator Parser Expr]]
operatorTable =
  [ [ Prefix $ Negate <$ p Hyphen
    , InfixL $ MethCall <$ dot
    ]
  , [ InfixL $ Mult <$ p Star
    , InfixL $ Div <$ p Slash
    ]
  , [ InfixL $ Add <$ p Cross
    , InfixL $ Sub <$ p Hyphen
    ]
  , [ InfixL $ GreaterThan <$ p AngleR
    , InfixL $ GreaterThanOrEquals <$ p GTE
    , InfixL $ LessThan <$ p AngleL
    , InfixL $ LessThanOrEquals <$ p LTE
    , InfixL $ Equals <$ p EQU
    , InfixL $ NotEquals <$ (p NEQU)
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

