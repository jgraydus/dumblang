module Ast where

import Data.Scientific
import Data.Text (Text)

-- type a = (Int, Int) -- (sourceLine, sourceColumn)

type Ident = Text
type Params = [Ident]
type Body a = [Stmt a]

data BinOp
  = Add
  | Sub
  | Mult
  | Div
  | Mod
  | GreaterThan
  | GreaterThanOrEquals
  | LessThan
  | LessThanOrEquals
  | Equals
  | NotEquals
  | And
  | Or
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
  | Not a (Expr a)
  | BinaryOp a BinOp (Expr a) (Expr a)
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

