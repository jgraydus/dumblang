module Interpret where

import Ast qualified
import Control.Monad.IO.Class
import Control.Monad.State
import Data.IORef
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Scientific
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector (Vector)
import Data.Vector.Generic qualified as V
import Data.Vector.Mutable (IOVector)
import Data.Vector.Mutable qualified as M

data Value
  = Null
  | Str Text
  | Boolean Bool
  | Number Scientific
  | Object Text (IORef (Map Text Value))
  | Array Int (IOVector Value)

data Subroutine = Subroutine

data Scope = Scope
  { bindings :: IORef (Map Text Value)
  , subroutines :: Map Text Subroutine
  , parent :: Maybe Scope
  }

type Interpreter m = (MonadState Scope m, MonadIO m)

readVar :: Interpreter m => Text -> m Value
readVar name = do
  scope <- get
  go scope
  where
    go scope = do
      bindings <- liftIO $ readIORef scope.bindings
      case Map.lookup name bindings of
        Just v -> pure v
        Nothing -> do
          case scope.parent of
            Just parent -> go parent
            Nothing -> error $ Text.unpack ("var [" <> name <> "] is not defined")

defineVar :: Interpreter m => Text -> m ()
defineVar name = do
  scope <- get
  liftIO $ modifyIORef scope.bindings (Map.insert name Null)

writeVar :: Interpreter m => Text -> Value -> m ()
writeVar name value = do
  scope <- get
  bindings <- liftIO $ readIORef scope.bindings
  case Map.lookup name bindings of
    Nothing -> error $ Text.unpack ("var [" <> name <> "] is not defined")
    Just _ -> liftIO $ modifyIORef (scope.bindings) (Map.insert name value)





interpret :: Ast.Program a -> IO ()
interpret (Ast.Program decls) = undefined

{-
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

data Inv a
  = SubR a Ident [Expr a]
  | Met a (Expr a) Ident [Expr a]
  deriving (Eq, Show)
-}

evalExpr :: Interpreter m => Ast.Expr a -> m Value
evalExpr = \case
  Ast.Id _ ident -> readVar ident
  Ast.Literal _ lit -> evalLit lit
  Ast.Negate _ expr -> evalExpr expr >>= neg
  Ast.BinaryOp _ binOp -> evalBinOp binOp
  Ast.Invoke _ (Ast.SubR _ ident args) -> error "TODO subroutine invocation"
  Ast.Invoke _ (Ast.Met _ obj metName args) -> error "TODO method invocation"
  Ast.Array _ exprs -> do
    vs <- mapM evalExpr exprs
    let v :: Vector Value = V.fromList vs
    v' :: IOVector Value <- liftIO $ V.thaw v
    pure $ Array (length exprs) v' 
  Ast.Index _ lexpr rexpr -> do
    a <- evalExpr lexpr
    i <- evalExpr rexpr
    case (a, i) of
      (Array _ vs, Number n) | isInteger n -> do
         let idx = fromJust $ toBoundedInteger n
         liftIO $ M.read vs idx
      (Array _ _, _) -> error "index is not an integer"
      (_,_) -> error "only arrays can be indexed"
  Ast.Object _ ident bs -> do
    let evalBinding (ident, expr) = (ident,) <$> evalExpr expr
    bindings <- Map.fromList <$> mapM evalBinding bs
    ref <- liftIO $ newIORef bindings
    pure $ Object ident ref

evalLit :: Interpreter m => Ast.Lit a -> m Value
evalLit = \case
  Ast.Number _ n -> pure $ Number n
  Ast.Str _ t -> pure $ Str t
  Ast.Boolean _ b -> pure $ Boolean b

neg :: Interpreter m => Value -> m Value
neg = \case
  Number n -> pure . Number $ (-1) * n
  _ -> error "value is not a number"

{-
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
-}

evalBinOp :: Interpreter m => Ast.BinOp a -> m Value
evalBinOp = \case
  Ast.Add lexpr rexpr -> do
    lv <- evalExpr lexpr
    rv <- evalExpr rexpr
    pure $ valAdd lv rv
  Ast.Sub lexpr rexpr -> do
    lv <- evalExpr lexpr
    rv <- evalExpr rexpr
    pure $ valSub lv rv
  Ast.Mult lexpr rexpr -> do
    lv <- evalExpr lexpr
    rv <- evalExpr rexpr
    pure $ valMul lv rv
  Ast.Div lexpr rexpr -> do
    lv <- evalExpr lexpr
    rv <- evalExpr rexpr
    pure $ valDiv lv rv
  Ast.GreaterThan lexpr rexpr -> do
    lv <- evalExpr lexpr
    rv <- evalExpr rexpr
    pure $ valGt lv rv
  Ast.GreaterThanOrEquals lexpr rexpr -> do
    lv <- evalExpr lexpr
    rv <- evalExpr rexpr
    pure $ valGte lv rv
  Ast.LessThan lexpr rexpr -> do
    lv <- evalExpr lexpr
    rv <- evalExpr rexpr
    pure $ valLt lv rv
  Ast.LessThanOrEquals lexpr rexpr -> do
    lv <- evalExpr lexpr
    rv <- evalExpr rexpr
    pure $ valLte lv rv
  Ast.Equals lexpr rexpr -> do
    lv <- evalExpr lexpr
    rv <- evalExpr rexpr
    pure $ valEq lv rv
  Ast.NotEquals lexpr rexpr -> do
    lv <- evalExpr lexpr
    rv <- evalExpr rexpr
    pure $ valNeq lv rv

valAdd :: Value -> Value -> Value
valAdd (Number n1) (Number n2) = Number (n1 + n2)
valAdd _ _ = error "TODO type error"

valSub :: Value -> Value -> Value
valSub (Number n1) (Number n2) = Number (n1 - n2)
valSub _ _ = error "TODO type error"

valMul :: Value -> Value -> Value
valMul (Number n1) (Number n2) = Number (n1 + n2)
valMul _ _ = error "TODO type error"

valDiv :: Value -> Value -> Value
valDiv (Number n1) (Number n2) = Number (n1 + n2)
valDiv _ _ = error "TODO type error"

valGt :: Value -> Value -> Value
valGt (Boolean b1) (Boolean b2) = Boolean (b1 > b2)
valGt _ _ = error "TODO type error"

valGte :: Value -> Value -> Value
valGte (Boolean b1) (Boolean b2) = Boolean (b1 >= b2)
valGte _ _ = error "TODO type error"

valLt :: Value -> Value -> Value
valLt (Boolean b1) (Boolean b2) = Boolean (b1 < b2)
valLt _ _ = error "TODO type error"

valLte :: Value -> Value -> Value
valLte (Boolean b1) (Boolean b2) = Boolean (b1 <= b2)
valLte _ _ = error "TODO type error"

valEq :: Value -> Value -> Value
valEq (Boolean b1) (Boolean b2) = Boolean (b1 == b2)
valEq _ _ = error "TODO type error"

valNeq :: Value -> Value -> Value
valNeq (Boolean b1) (Boolean b2) = Boolean (b1 /= b2)
valNeq _ _ = error "TODO type error"

