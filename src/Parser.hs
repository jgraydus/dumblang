module Parser where

import Ast
import Control.Monad.Combinators
import Control.Monad.Combinators.Expr
import Data.Set qualified as Set
import Data.Void
import Lexer
import Text.Megaparsec

type Parser = Parsec Void [Tok]

identP :: Parser Ident
identP = token m Set.empty
  where m = \case IdentT i -> Just i; _ -> Nothing

paramsP :: Parser Params
paramsP = between left right p <|> pure []
  where
    left = single $ PuncT ParenL
    right = single $ PuncT ParenR
    comma = single $ PuncT Comma
    p = identP `sepBy` comma

bodyP :: Parser Body
bodyP = between left right (many stmtP)
  where
    left = single $ PuncT BraceL
    right = single $ PuncT BraceR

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
  , Assignment <$> identP <*> ((single $ PuncT Equal) >> exprP)
  , ifThenElseP
  , whileP
  , ExprStmt <$> exprP
  ]

termP :: Parser Expr
termP = choice
  [ Number <$> token (\case NumberLitT n -> Just n; _ -> Nothing) Set.empty
  , Str <$> token (\case StringLitT s -> Just s; _ -> Nothing) Set.empty
  , Boolean <$> token (\case BooleanLitT b -> Just b; _ -> Nothing) Set.empty
  , Id <$> identP
  , between (single $ PuncT ParenL) (single $ PuncT ParenR) exprP
  ]

exprP :: Parser Expr
exprP = makeExprParser termP operatorTable

operatorTable :: [[Operator Parser Expr]]
operatorTable =
  [ [ Prefix $ Negate <$ p Minus
    ]
  , [ InfixL $ Mult <$ p Mul
    , InfixL $ Div <$ p Divide
    ]
  , [ InfixL $ Add <$ p Plus
    , InfixL $ Sub <$ p Minus
    ]
  , [ InfixL $ GreaterThan <$ p AngleR
    , InfixL $ GreaterThanOrEquals <$ (p AngleR >> p Equal)
    , InfixL $ LessThan <$ p AngleL
    , InfixL $ LessThanOrEquals <$ (p AngleL >> p Equal)
    , InfixL $ Equals <$ (p Equal >> p Equal)
    , InfixL $ NotEquals <$ (p Bang >> p Equal)
    ]
  ]
  where
    p :: Punc -> Parser Tok
    p = single . PuncT

declP :: Parser Decl
declP = v <|> s
  where
    v = single (KeywordT VarK) >> (Var <$> identP <*> optional ((single $ PuncT Equal) >> exprP))
    s = single (KeywordT DefK) >> (Subroutine <$> identP <*> paramsP <*> bodyP)

programP :: Parser Program
programP = Program <$> many declP

