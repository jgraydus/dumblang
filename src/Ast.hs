module Ast where

import Data.Scientific
import Data.Text (Text)

type Ident = Text
type Params = [Ident]
type Body = [Stmt]

data Expr
  = Number Scientific
  | Str Text
  | Boolean Bool
  | Id Ident
  | Negate Expr
  | Add Expr Expr
  | Sub Expr Expr
  | Mult Expr Expr
  | Div Expr Expr
  | GreaterThan Expr Expr
  | GreaterThanOrEquals Expr Expr
  | LessThan Expr Expr
  | LessThanOrEquals Expr Expr
  | Equals Expr Expr
  | NotEquals Expr Expr
  | FunCall Ident [Expr]
  | MethCall Expr Expr
  deriving (Eq, Show)

data Decl
  = Var Ident (Maybe Expr)
  | Subroutine Ident Params Body
  deriving (Eq, Show)

data Stmt
  = DeclStmt Decl
  | Assignment Ident Expr
  | IfThenElse Expr Body (Maybe Body)
  | ExprStmt Expr
  | WhileStmt Expr Body
  | Return Expr
  deriving (Eq, Show)

data Program = Program [Decl]
  deriving (Eq, Show)

