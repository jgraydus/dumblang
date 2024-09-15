module Ast where

import Data.Scientific
import Data.Text (Text)

type Ident = Text
type Params = [Ident]
type Body = [Stmt]

data BinOp
  = Add Expr Expr
  | Sub Expr Expr
  | Mult Expr Expr
  | Div Expr Expr
  | GreaterThan Expr Expr
  | GreaterThanOrEquals Expr Expr
  | LessThan Expr Expr
  | LessThanOrEquals Expr Expr
  | Equals Expr Expr
  | NotEquals Expr Expr
  deriving (Eq, Show)

data Lit
  = Number Scientific
  | Str Text
  | Boolean Bool
  deriving (Eq, Show)

data Inv
  = SubR Ident [Expr]
  | Met Expr Ident [Expr]
  deriving (Eq, Show)

data Expr
  = Id Ident
  | Literal Lit
  | Negate Expr
  | BinaryOp BinOp
  | Invoke Inv
  | Array [Expr]
  | Index Expr Expr
  | Object Ident [(Ident, Expr)]
  deriving (Eq, Show)

data Decl
  = Var Ident (Maybe Expr)
  | Subroutine Ident Params Body
  deriving (Eq, Show)

data LVal = IdLVal Ident | ArrLVal Ident Expr
  deriving (Eq, Show)

data Stmt
  = DeclStmt Decl
  | Assignment LVal Expr
  | IfThenElse Expr Body (Maybe Body)
  | ExprStmt Expr
  | WhileStmt Expr Body
  | Return Expr
  deriving (Eq, Show)

data TopLevelDecl
  = TLVar Ident
  | TLSubroutine Ident Params Body
  | ClassDecl Ident [Decl]
  deriving (Eq, Show)

data Program = Program [TopLevelDecl]
  deriving (Eq, Show)

