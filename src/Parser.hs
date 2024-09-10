module Parser where

import Ast
import Control.Monad.Combinators
import Data.Set qualified as Set
import Data.Void
import Lexer
import Text.Megaparsec

type Parser = Parsec Void [Tok]

identP :: Parser Ident
identP = token m Set.empty
  where m = \case IdentT i -> Just i; _ -> Nothing

paramsP :: Parser Params
paramsP = between left right p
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

stmtP :: Parser Stmt
stmtP = choice
  [ DeclStmt <$> declP
  , Assignment <$> identP <*> ((single $ PuncT Equal) >> exprP)
  , try $ IfThenElse <$> exprP <*> bodyP <*> optional bodyP
  , try $ WhileStmt <$> exprP <*> bodyP
  , ExprStmt <$> exprP
  ]

exprP :: Parser Expr
exprP = choice
  [ Number <$> token (\case NumberLitT n -> Just n; _ -> Nothing) Set.empty
  , Str <$> token (\case StringLitT s -> Just s; _ -> Nothing) Set.empty
  , Boolean <$> token (\case BooleanLitT b -> Just b; _ -> Nothing) Set.empty
  , ParenExpr <$> between (single $ PuncT ParenL) (single $ PuncT ParenR) exprP
  ]
{-
  = Number Rational
  | Str Text
  | Boolean Bool
  | Add Expr Expr
  | Sub Expr Expr
  | Mult Expr Expr
  | Div Expr Expr
  | GreaterThan Expr Expr
  | LessThan Expr Expr
  | Equals Expr Expr
  | NotEquals Expr Expr
  | ParenExpr Expr
-}
declP :: Parser Decl
declP = v <|> s
  where
    v = single (KeywordT VarK) >> (Var <$> identP <*> optional exprP)
    s = single (KeywordT DefK) >> (Subroutine <$> identP <*> paramsP <*> bodyP)

programP :: Parser Program
programP = Program <$> many declP


