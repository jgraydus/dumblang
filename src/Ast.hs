module Ast where

import Data.Scientific
import Data.Text (Text)

-- type a = (Int, Int) -- (sourceLine, sourceColumn)

type Ident = Text
type Params = [Ident]
type Body a = [Stmt a]

data BinOp a
  = Add (Expr a) (Expr a)
  | Sub (Expr a) (Expr a)
  | Mult (Expr a) (Expr a)
  | Div (Expr a) (Expr a)
  | GreaterThan (Expr a) (Expr a)
  | GreaterThanOrEquals (Expr a) (Expr a)
  | LessThan (Expr a) (Expr a)
  | LessThanOrEquals (Expr a) (Expr a)
  | Equals (Expr a) (Expr a)
  | NotEquals (Expr a) (Expr a)
  deriving (Eq, Show)

data Lit a
  = Number a Scientific
  | Str a Text
  | Boolean a Bool
  deriving (Eq, Show)

data Inv a
  = SubR a Ident [Expr a]
  | Met a (Expr a) Ident [Expr a]
  deriving (Eq, Show)

data Expr a
  = Id a Ident
  | Literal a (Lit a)
  | Negate a (Expr a)
  | BinaryOp a (BinOp a)
  | Invoke a (Inv a)
  | Array a [Expr a]
  | Index a (Expr a) (Expr a)
  | Object a Ident [(Ident, Expr a)]
  deriving (Eq, Show)

data LVal a
  = IdLVal a Ident
  | ArrLVal a Ident (Expr a)
  deriving (Eq, Show)

data Stmt a
  = VarDecl a Ident
  | Assignment a (LVal a) (Expr a)
  | IfThenElse a (Expr a) (Body a) (Maybe (Body a))
  | ExprStmt a (Expr a)
  | WhileStmt a (Expr a) (Body a)
  | Return a (Expr a)
  deriving (Eq, Show)

data ClassItem a
  = ClassMember a Ident
  | ClassMethod a Ident Params (Body a)
  deriving (Eq, Show)

data TopLevelDecl a
  = GlobalVar a Ident
  | Subroutine a Ident Params (Body a)
  | ClassDecl a Ident [ClassItem a]
  deriving (Eq, Show)

newtype Program a = Program [TopLevelDecl a]
  deriving (Eq, Show)

