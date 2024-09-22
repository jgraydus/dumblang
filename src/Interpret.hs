module Interpret where

import Ast qualified
import Control.Monad.IO.Class
import Control.Monad.State
import Data.Foldable (foldl')
import Data.IORef
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust, fromMaybe, mapMaybe)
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

mkSubroutine :: Text -> [Text] -> [Ast.Stmt a] -> Subroutine
mkSubroutine = error "TODO"

data ClassDef = ClassDef

mkClassDef :: Text -> [Ast.ClassItem a] -> ClassDef
mkClassDef = error "TODO"

data Scope = Scope
  { bindings :: IORef (Map Text Value)
  , subroutines :: Map Text Subroutine
  , classDefs :: Map Text ClassDef
  , parent :: Maybe Scope
  }

mkTopLevelScope :: MonadIO m => Ast.Program a -> m Scope
mkTopLevelScope (Ast.Program decls) = do
  bindings <- liftIO $ newIORef bs
  pure $ Scope { bindings, subroutines, classDefs, parent = Nothing }
  where
    bs =
      Map.fromList $ flip mapMaybe decls $ \case
        Ast.GlobalVar _ ident -> Just (ident, Null)
        _ -> Nothing
    subroutines =
      Map.fromList $ flip mapMaybe decls $ \case
        Ast.Subroutine _ ident params body -> Just (ident, mkSubroutine ident params body)
        _ -> Nothing
    classDefs =
      Map.fromList $ flip mapMaybe decls $ \case
        Ast.ClassDecl _ ident items -> Just (ident, mkClassDef ident items)
        _ -> Nothing

     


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
  Ast.Add l r -> handle valAdd l r
  Ast.Sub l r -> handle valSub l r
  Ast.Mult l r -> handle valMul l r
  Ast.Div l r -> handle valDiv l r
  Ast.GreaterThan l r -> handle valGt l r
  Ast.GreaterThanOrEquals l r -> handle valGte l r
  Ast.LessThan l r -> handle valLt l r
  Ast.LessThanOrEquals l r -> handle valLte l r
  Ast.Equals l r -> handle valEq l r
  Ast.NotEquals l r -> handle valNeq l r
  where
    handle op l r = op <$> evalExpr l <*> evalExpr r

numberBinOp :: (Scientific -> Scientific -> Scientific) -> Value -> Value -> Value
numberBinOp op (Number n1) (Number n2) = Number (n1 `op` n2)
numberBinOp _ _ _ = error "TYPE ERROR"

valAdd, valSub, valMul, valDiv :: Value -> Value -> Value
valAdd = numberBinOp (+)
valSub = numberBinOp (-)
valMul = numberBinOp (*)
valDiv = numberBinOp (/)

boolBinOp :: (Bool -> Bool -> Bool) -> Value -> Value -> Value
boolBinOp op (Boolean b1) (Boolean b2) = Boolean (b1 `op` b2)
boolBinOp _ _ _ = error "TYPE ERROR"

valGt, valGte, valLt, valLte, valEq, valNeq :: Value -> Value -> Value
valGt = boolBinOp (>)
valGte = boolBinOp (>=)
valLt = boolBinOp (<) 
valLte = boolBinOp (<=) 
valEq = boolBinOp (==) 
valNeq = boolBinOp (/=) 

{-
data Stmt a
  = VarDecl a Ident
  | Assignment a (LVal a) (Expr a)
  | IfThenElse a (Expr a) (Body a) (Maybe (Body a))
  | ExprStmt a (Expr a)
  | WhileStmt a (Expr a) (Body a)
  | Return a (Expr a)
  deriving (Eq, Show)
-}

evalStmt :: Interpreter m => Ast.Stmt a -> m ()
evalStmt = \case
  Ast.VarDecl _ ident -> defineVar ident
  Ast.Assignment _ (Ast.IdLVal _ ident) expr -> evalExpr expr >>= writeVar ident
  Ast.Assignment _ (Ast.ArrLVal _ ident idxExpr) expr -> do
    i <- evalExpr idxExpr
    case i of
      Number n | isInteger n -> do
        let idx = fromJust $ toBoundedInteger n
        v <- evalExpr expr
        arr <- readVar ident
        case arr of
          Array size ref -> if idx >= 0 && idx < size
                            then liftIO $ M.write ref idx v
                            else error "INDEX OUT OF BOUNDS"
          _ -> error "NOT AN ARRAY"
      _ -> error "INDEX MUST BE AN INTEGER"
  Ast.IfThenElse _ cond thenBranch elseBranch -> do
    c <- evalExpr cond
    case c of
      Boolean b -> mapM_ evalStmt $ if b then thenBranch
                                         else fromMaybe [] elseBranch
      _ -> error "CONDITION MUST BE A BOOLEAN"
  Ast.ExprStmt _ expr -> evalExpr expr >> pure ()
  Ast.WhileStmt _ cond body -> do
    let loop c b = do
          c' <- evalExpr cond
          case c' of
            Boolean c'' -> when c'' $ mapM_ evalStmt b >> loop c b
            _ -> error "CONDITION MUST BE A BOOLEAN"
    loop cond body
  Ast.Return _ expr -> error "TODO"

