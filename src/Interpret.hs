module Interpret where

import Ast qualified
import Control.Monad (forM_, when)
import Control.Monad.Cont
import Control.Monad.Except
import Control.Monad.IO.Class (MonadIO, liftIO)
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
  | Array (IORef (Int, IOVector Value))

instance Show Value where
  show = \case
    Null -> "null"
    Str t -> Text.unpack t
    Boolean b -> if b then "true" else "false"
    Number n -> show n
    Object _ _ -> "object"
    Array _ -> "array"

data Subroutine a
  = Subroutine
  { name :: Text
  , params :: [Text]
  , body :: [Ast.Stmt a]
  }
  | Prim Text
  deriving Show

mkSubroutine :: Text -> [Text] -> [Ast.Stmt a] -> Subroutine a
mkSubroutine name params body = Subroutine { name, params, body }

data ClassDef a = ClassDef
  { name :: Text
  , members :: [Text]
  , methods :: Map Text (Subroutine a)
  } deriving Show

mkClassDef :: Text -> [Ast.ClassItem a] -> ClassDef a
mkClassDef name items = ClassDef { name, members, methods }
  where
    members = flip mapMaybe items $ \case
      Ast.ClassMember _ ident -> Just ident
      _ -> Nothing
    methods = Map.fromList $ flip mapMaybe items $ \case
      Ast.ClassMethod _ ident params body -> Just $ (ident, mkSubroutine ident params body)
      _ -> Nothing

data Scope a = Scope
  { bindings :: IORef (Map Text Value)
  , subroutines :: Map Text (Subroutine a)
  , classDefs :: Map Text (ClassDef a)
  , parent :: Maybe (Scope a)
  , source :: Text
  }

childScope :: Scope a -> IORef (Map Text Value) -> Maybe (Map Text (Subroutine a)) -> Scope a
childScope parent bindings subroutines = Scope
  { bindings
  , parent = Just parent
  , subroutines = fromMaybe Map.empty subroutines
  , classDefs = Map.empty
  , source = parent.source
  }

topLevelScope :: Scope a -> Scope a
topLevelScope scope = case scope.parent of
  Nothing -> scope
  Just parent -> topLevelScope parent

std :: ClassDef a
std = ClassDef { name = "Std", members = [], methods = Map.fromList [("print", Prim "print")] }

mkTopLevelScope :: MonadIO m => Text -> [Ast.TopLevelDecl a] -> m (Scope a)
mkTopLevelScope source decls = do
  bindings <- liftIO $ newIORef bs
  pure $ Scope { bindings, subroutines, classDefs, parent = Nothing, source }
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
      Map.fromList $ (("Std", std):) $ flip mapMaybe decls $ \case
        Ast.ClassDecl _ ident items -> Just (ident, mkClassDef ident items)
        _ -> Nothing

data InterpreterError
  = SubroutineNotFound Text
  | ClassDefNotFound Text
  | VarNotDefined Text
  | MethodNotFound Text
  | ValueIsNull
  | NotAnObject Value
  | FormatError Text
  | TypeError Text
  | IndexOutOfBounds Int
  deriving Show

type Interpreter a m = (MonadError InterpreterError m, MonadCont m, MonadState (Scope a) m, MonadIO m)

readVar :: Interpreter a m => Text -> m Value
readVar name = get >>= go
  where
    go scope = do
      bindings <- liftIO $ readIORef scope.bindings
      case Map.lookup name bindings of
        Just v -> pure v
        Nothing -> case scope.parent of
                     Just parent -> go parent
                     Nothing -> throwError (VarNotDefined name)

defineVar :: Interpreter a m => Text -> m ()
defineVar name = do
  scope <- get
  liftIO $ modifyIORef scope.bindings (Map.insert name Null)

writeVar :: Interpreter a m => Text -> Value -> m ()
writeVar name value = get >>= go
  where
    go scope = do
      bindings <- liftIO $ readIORef scope.bindings
      case Map.lookup name bindings of
        Just _ -> liftIO $ modifyIORef (scope.bindings) (Map.insert name value)
        Nothing -> case scope.parent of
                     Nothing -> throwError (VarNotDefined name)
                     Just parent -> go parent

lookupSubroutine :: Interpreter a m => Text -> m (Subroutine a)
lookupSubroutine name = get >>= go
  where
    go s = case Map.lookup name s.subroutines of
      Just s -> pure s
      Nothing -> case s.parent of
        Just p -> go p
        Nothing -> throwError (SubroutineNotFound name)

lookupClassDef :: Interpreter a m => Text -> m (ClassDef a)
lookupClassDef name = get >>= go
  where
    go s = case Map.lookup name s.classDefs of
      Just c -> pure c
      Nothing -> case s.parent of
        Just p -> go p
        Nothing -> throwError (ClassDefNotFound name)

evalSub :: Interpreter a m => Text -> [Value] -> m Value
evalSub name args = do
  scope <- get
  sub <- lookupSubroutine name
  case sub of
    Subroutine { params, body } -> do
      bindings <- liftIO $ newIORef $ Map.fromList $ zip params args
      let newScope = childScope scope bindings Nothing
      put newScope
      result <- callCC $ \ret -> mapM_ (evalStmt ret) body >> pure Null
      put scope
      pure result
    Prim name -> error "TODO eval Prim"

evalMethod :: Interpreter a m => Text -> Value -> [Value] -> m Value
evalMethod metName obj args =
  case obj of
    Object name bindings -> do
      ClassDef { methods } <- lookupClassDef name
      case Map.lookup metName methods of
        Nothing -> throwError (MethodNotFound metName)
        Just (Subroutine { name, params, body }) -> do
          scope <- get
          paramBindings <- liftIO $ newIORef $ Map.fromList $ zip params args
          let objScope = childScope (topLevelScope scope) bindings (Just methods)
              newScope = childScope objScope paramBindings Nothing
          put newScope
          result <- callCC $ \ret -> mapM_ (evalStmt ret) body >> pure Null
          put scope
          pure result
        Just (Prim name) -> case name of
          "print" -> primPrint args
          _ -> throwError (MethodNotFound name)
    Array ref -> case metName of
      "push" -> do
         let newItems = length args
             grow = readIORef ref >>= \(size, v) -> do
                      when (size + newItems >= M.length v) $ do
                        v' <- M.grow v (M.length v)
                        writeIORef ref (size, v')
                        grow
         liftIO $ do
           grow
           (size, vec) <- readIORef ref
           forM_ (zip [0..] args) $ \(i, val) -> M.write vec (size + i) val
           writeIORef ref (size + 1, vec)
           pure Null
      _ -> throwError (MethodNotFound metName)
    Null -> throwError (ValueIsNull)
    _ -> throwError (NotAnObject obj)

primPrint :: Interpreter a m => [Value] -> m Value
primPrint args =
  case args of
    (Str fstr : vals) -> do
      let go t [] = if "{}" `Text.isInfixOf` t
                    then throwError (FormatError "too few args for format string")
                    else pure t
          go t (v:vs) = if "{}" `Text.isInfixOf` t
                        then do
                          let (pre, post) = Text.breakOn "{}" t
                          rest <- go (Text.drop 2 post) vs
                          pure $ pre <> Text.pack (show v) <> rest
                        else throwError (FormatError "too many args for format string")
      str <- go fstr vals
      liftIO $ putStrLn $ Text.unpack str
      pure Null
    _ -> throwError (FormatError "missing format string")

evalExpr :: Interpreter a m => Ast.Expr a -> m Value
evalExpr = \case
  Ast.Id _ ident -> readVar ident
  Ast.Literal _ lit -> evalLit lit
  Ast.Negate _ expr -> evalExpr expr >>= neg
  Ast.BinaryOp _ binOp l r -> do
    lv <- evalExpr l
    rv <- evalExpr r
    evalBinOp binOp lv rv
  Ast.Invoke _ (Ast.SubR _ ident args) -> do
    args' <- mapM evalExpr args
    evalSub ident args'
  Ast.Invoke _ (Ast.Met _ obj metName args) -> do
    obj' <- evalExpr obj
    args' <- mapM evalExpr args
    evalMethod metName obj' args'
  Ast.Array _ exprs -> do
    vs <- mapM evalExpr exprs
    ref <- liftIO $ do
      let vec :: Vector Value = V.fromList vs
      vec' :: IOVector Value <- V.thaw vec
      newIORef (length exprs, vec')
    pure $ Array ref
  Ast.Index _ lexpr rexpr -> do
    a <- evalExpr lexpr
    i <- evalExpr rexpr
    case (a, i) of
      (Array ref, Number n) | isInteger n -> do
         let idx = fromJust $ toBoundedInteger n
         liftIO $ readIORef ref >>= \(_, vs) -> M.read vs idx -- TODO bounds check
      (Array _, _) -> throwError (TypeError "index is not an integer")
      (_,_) -> throwError (TypeError "only arrays can be indexed")
  Ast.Object _ ident bs -> do
    let evalBinding (ident, expr) = (ident,) <$> evalExpr expr
    bindings <- Map.fromList <$> mapM evalBinding bs
    ref <- liftIO $ newIORef bindings
    -- TODO verify bindings match the class definition
    pure $ Object ident ref

evalLit :: Interpreter a m => Ast.Lit a -> m Value
evalLit = \case
  Ast.Number _ n -> pure $ Number n
  Ast.Str _ t -> pure $ Str t
  Ast.Boolean _ b -> pure $ Boolean b

neg :: Interpreter a m => Value -> m Value
neg = \case
  Number n -> pure . Number $ (-1) * n
  _ -> throwError (TypeError "value is not a number")

evalBinOp :: Interpreter a m => Ast.BinOp -> Value -> Value -> m Value
evalBinOp tag lv rv = pure $ case tag of
  Ast.Add                 -> valAdd lv rv
  Ast.Sub                 -> valSub lv rv
  Ast.Mult                -> valMul lv rv
  Ast.Div                 -> valDiv lv rv
  Ast.GreaterThan         -> valGt  lv rv
  Ast.GreaterThanOrEquals -> valGte lv rv
  Ast.LessThan            -> valLt  lv rv
  Ast.LessThanOrEquals    -> valLte lv rv
  Ast.Equals              -> valEq  lv rv
  Ast.NotEquals           -> valNeq lv rv

numberBinOp :: (Scientific -> Scientific -> a) -> (a -> Value) -> Value -> Value -> Value
numberBinOp op toVal (Number n1) (Number n2) = toVal (n1 `op` n2)
numberBinOp _ _ _ _ = error "TYPE ERROR"

valAdd, valSub, valMul, valDiv :: Value -> Value -> Value
valAdd = numberBinOp (+) Number
valSub = numberBinOp (-) Number
valMul = numberBinOp (*) Number
valDiv = numberBinOp (/) Number

valGt, valGte, valLt, valLte, valEq, valNeq :: Value -> Value -> Value
valGt = numberBinOp (>) Boolean
valGte = numberBinOp (>=) Boolean
valLt = numberBinOp (<) Boolean
valLte = numberBinOp (<=) Boolean

valEq Null Null = Boolean True
valEq (Str s1) (Str s2) = Boolean (s1 == s2)
valEq (Boolean b1) (Boolean b2) = Boolean (b1 == b2)
valEq (Number n1) (Number n2) = Boolean (n1 == n2)
valEq (Object n1 o1) (Object n2 o2) = error "TODO"
valEq (Array r1) (Array r2) = error "TODO"
valEq _ _ = Boolean False

valNeq Null Null = Boolean False
valNeq (Str s1) (Str s2) = Boolean (s1 /= s2)
valNeq (Boolean b1) (Boolean b2) = Boolean (b1 /= b2)
valNeq (Number n1) (Number n2) = Boolean (n1 /= n2)
valNeq (Object n1 o1) (Object n2 o2) = error "TODO"
valNeq (Array r1) (Array r2) = error "TODO"
valNeq _ _ = Boolean False

evalStmt :: Interpreter a m => (Value -> m ()) -> Ast.Stmt a -> m ()
evalStmt ret = \case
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
          Array ref -> do
            (size, vec) <- liftIO $ readIORef ref
            if idx >= 0 && idx < size
            then liftIO $ M.write vec idx v
            else throwError (IndexOutOfBounds idx)
          _ -> throwError (TypeError "attempting to index a value that is not an array")
      _ -> throwError (TypeError "index must be an integer")
  Ast.IfThenElse _ cond thenBranch elseBranch -> do
    c <- evalExpr cond
    case c of
      Boolean b -> mapM_ (evalStmt ret) $ if b then thenBranch
                                               else fromMaybe [] elseBranch
      _ -> throwError (TypeError "condition must be a boolean")
  Ast.ExprStmt _ expr -> evalExpr expr >> pure ()
  Ast.WhileStmt _ cond body -> do
    let loop c b = do
          c' <- evalExpr cond
          case c' of
            Boolean c'' -> when c'' $ mapM_ (evalStmt ret) b >> loop c b
            _ -> throwError (TypeError "condition must be a boolean")
    loop cond body
  Ast.Return _ expr -> evalExpr expr >>= ret

interpret :: (MonadIO m, MonadError String m) => Text -> Ast.Program a -> m ()
interpret source (Ast.Program decls) = do
  tlScope <- mkTopLevelScope source decls
  result <- flip evalStateT tlScope $ evalContT $ runExceptT $ do
    defineVar "std"
    ref <- liftIO $ newIORef Map.empty
    writeVar "std" $ Object "Std" ref
    evalSub "main" []
  case result of
    Left e -> throwError (show e)
    Right _ -> pure ()
