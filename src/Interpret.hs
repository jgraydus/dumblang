module Interpret where

import Ast qualified
import Control.Monad (forM_, when)
import Control.Monad.Cont
import Control.Monad.Except
import Control.Monad.State
import Data.Function ((&))
import Data.IORef
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust, fromMaybe, mapMaybe)
import Data.Scientific
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Vector (Vector)
import Data.Vector.Generic qualified as V
import Data.Vector.Mutable (IOVector)
import Data.Vector.Mutable qualified as M
import Text.Read (readMaybe)

type Interpreter a m =
  ( MonadError (InterpreterError a) m
  , MonadCont m
  , MonadState (Scope a) m
  , MonadIO m
  )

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

valueEq :: Interpreter a m => Value -> Value -> m Bool
valueEq Null Null = pure True
valueEq (Str s1) (Str s2) = pure $ s1 == s2
valueEq (Boolean b1) (Boolean b2) = pure $ b1 == b2
valueEq (Number n1) (Number n2) = pure $ n1 == n2
valueEq (Object t1 o1) (Object t2 o2) = callCC $ \ret -> do
  when (t1 /= t2) (ret False)
  let go [] [] = ret True
      go ((k1,v1):rs1) ((k2,v2):rs2) =
        if k1 /= k2 then ret False else do
          r <- valueEq v1 v2
          if not r then ret False else go rs1 rs2
      go _ _ = ret False
  o1' <- liftIO $ readIORef o1
  o2' <- liftIO $ readIORef o2
  go (Map.toAscList o1') (Map.toAscList o2')
  pure True
valueEq (Array r1) (Array r2) = callCC $ \ret -> do
  (s1, vec1) <- liftIO $ readIORef r1
  (s2, vec2) <- liftIO $ readIORef r2
  when (s1 /= s2) (ret False)
  forM_ [0..s1-1] $ \i -> do
    v1 <- liftIO $ M.read vec1 i
    v2 <- liftIO $ M.read vec2 i
    r <- valueEq v1 v2
    when (not r) (ret False)
  pure True
valueEq _ _ = pure False 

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
std = ClassDef 
  { name = "Std"
  , members = []
  , methods = Map.fromList
      [ ("print", Prim "print")
      , ("format", Prim "format")
      , ("max", Prim "max")
      , ("min", Prim "min")
      , ("floor", Prim "floor")
      , ("parseNumber", Prim "parseNumber")
      , ("input", Prim "input")
      ]
  }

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

data ErrorType
  = SubroutineNotFound
  | ClassDefNotFound
  | VarNotDefined
  | MethodNotFound
  | ValueIsNull
  | NotAnObject
  | FormatError
  | TypeError
  | IndexOutOfBounds
  | ArgumentError
  | ParseError
  | ObjectInitError
  deriving Show

data InterpreterError a = Err ErrorType a Text

class DisplayError a where
  displayError :: Text -> InterpreterError a -> String

instance DisplayError a where
  displayError _ (Err ty _ desc) = (show ty) <> ": " <> Text.unpack desc

instance {-# OVERLAPPING #-} DisplayError (Int, Int) where
  displayError source (Err ty loc@(lineNum, colNum) desc) =
    let line = Text.lines source & drop (lineNum-1) & head
     in show ty <> " at " <> show loc <> ":\n" <>
        "|\n" <>
        "| " <> Text.unpack line <> "\n" <>
        "|" <> (repeat ' ' & take colNum) <> "^\n" <>
        Text.unpack desc 

readVar :: Interpreter a m => a -> Text -> m Value
readVar loc name = get >>= go
  where
    go scope = do
      bindings <- liftIO $ readIORef scope.bindings
      case Map.lookup name bindings of
        Just v -> pure v
        Nothing -> case scope.parent of
                     Just parent -> go parent
                     Nothing -> throwError (Err VarNotDefined loc name)

defineVar :: Interpreter a m => Text -> m ()
defineVar name = do
  scope <- get
  liftIO $ modifyIORef scope.bindings (Map.insert name Null)

writeVar :: Interpreter a m => a -> Text -> Value -> m ()
writeVar loc name value = get >>= go
  where
    go scope = do
      bindings <- liftIO $ readIORef scope.bindings
      case Map.lookup name bindings of
        Just _ -> liftIO $ modifyIORef (scope.bindings) (Map.insert name value)
        Nothing -> case scope.parent of
                     Nothing -> throwError (Err VarNotDefined loc name)
                     Just parent -> go parent

lookupSubroutine :: Interpreter a m => a -> Text -> m (Subroutine a)
lookupSubroutine loc name = get >>= go
  where
    go s = case Map.lookup name s.subroutines of
      Just sr -> pure sr
      Nothing -> case s.parent of
        Just p -> go p
        Nothing -> throwError (Err SubroutineNotFound loc name)

lookupClassDef :: Interpreter a m => a -> Text -> m (ClassDef a)
lookupClassDef loc name = get >>= go
  where
    go s = case Map.lookup name s.classDefs of
      Just c -> pure c
      Nothing -> case s.parent of
        Just p -> go p
        Nothing -> throwError (Err ClassDefNotFound loc name)

evalSub :: Interpreter a m => a -> Text -> [Value] -> m Value
evalSub loc name args = do
  scope <- get
  sub <- lookupSubroutine loc name
  case sub of
    Subroutine { params, body } -> do
      bindings <- liftIO $ newIORef $ Map.fromList $ zip params args
      let newScope = childScope scope bindings Nothing
      put newScope
      result <- callCC $ \ret -> mapM_ (evalStmt ret) body >> pure Null
      put scope
      pure result
    Prim _name -> error "TODO eval Prim"

evalMethod :: Interpreter a m => a -> Text -> Value -> [Value] -> m Value
evalMethod loc metName obj args =
  case obj of
    Object clName bindings -> do
      ClassDef { methods } <- lookupClassDef loc clName
      case Map.lookup metName methods of
        Nothing -> throwError (Err MethodNotFound loc metName)
        Just (Subroutine { params, body }) -> do
          scope <- get
          paramBindings <- liftIO $ newIORef $ Map.fromList $ zip params args
          let objScope = childScope (topLevelScope scope) bindings (Just methods)
              newScope = childScope objScope paramBindings Nothing
          put newScope
          result <- callCC $ \ret -> mapM_ (evalStmt ret) body >> pure Null
          put scope
          pure result
        Just (Prim name) -> case name of
          "print" -> primPrint loc args
          "format" -> primFormat loc args
          "max" -> primMax loc args
          "min" -> primMin loc args
          "floor" -> primFloor loc args
          "parseNumber" -> primParseNumber loc args
          "input" -> primInput loc args
          _ -> throwError (Err MethodNotFound loc name)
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
           writeIORef ref (size + newItems, vec)
           pure Null
      _ -> throwError (Err MethodNotFound loc metName)
    Null -> throwError (Err ValueIsNull loc "")
    _ -> throwError (Err NotAnObject loc "")

stringFormat :: Interpreter a m => a -> [Value] -> m Text
stringFormat loc args =
  case args of
    (Str fstr : vals) -> do
      let go t [] = if "{}" `Text.isInfixOf` t
                    then throwError (Err FormatError loc "too few args for format string")
                    else pure t
          go t (v:vs) = if "{}" `Text.isInfixOf` t
                        then do
                          let (pre, post) = Text.breakOn "{}" t
                          rest <- go (Text.drop 2 post) vs
                          pure $ pre <> Text.pack (show v) <> rest
                        else throwError (Err FormatError loc "too many args for format string")
      go fstr vals
    _ -> throwError (Err FormatError loc "missing format string")

primFormat :: Interpreter a m => a -> [Value] -> m Value
primFormat loc args = do
  s <- stringFormat loc args
  pure $ Str s

primPrint :: Interpreter a m => a -> [Value] -> m Value
primPrint loc args = do
  s <- stringFormat loc args
  liftIO $ Text.putStrLn s
  pure Null

unwrapNumber :: Interpreter a m => a -> Value -> m Scientific
unwrapNumber _ (Number n) = pure n
unwrapNumber loc _ = throwError (Err TypeError loc "expecting a number")

primMax :: Interpreter a m => a -> [Value] -> m Value
primMax loc args = mapM (unwrapNumber loc) args >>= (pure . Number . maximum)

primMin :: Interpreter a m => a -> [Value] -> m Value
primMin loc args = mapM (unwrapNumber loc) args >>= (pure . Number . minimum)

primFloor :: Interpreter a m => a -> [Value] -> m Value
primFloor loc [v] = unwrapNumber loc v >>=
  pure . Number . (fromIntegral @Integer) . (floor @Double) . toRealFloat
primFloor loc _ = throwError (Err ArgumentError loc "expected one argument")

primParseNumber :: Interpreter a m => a -> [Value] -> m Value
primParseNumber loc [Str s] = do
  let v = s & Text.unpack & readMaybe
  case v of
    Nothing -> throwError (Err ParseError loc "parse failed")
    Just n -> pure $ Number n
primParseNumber loc [_] = throwError (Err TypeError loc "expected a string")
primParseNumber loc _ = throwError (Err ArgumentError loc "expected one argument")

primInput :: Interpreter a m => a -> [Value] -> m Value
primInput _ [] = liftIO $ getLine >>= pure . Str . Text.pack
primInput loc _ = throwError (Err ArgumentError loc "no arguments expected")

exprLoc :: Ast.Expr a -> a
exprLoc = \case
  Ast.Id loc _ -> loc
  Ast.Literal loc _ -> loc
  Ast.Negate loc _ -> loc
  Ast.Not loc _ -> loc
  Ast.BinaryOp loc _ _ _ -> loc
  Ast.Invoke loc _ -> loc
  Ast.Array loc _ -> loc
  Ast.Index loc _ _ -> loc
  Ast.Object loc _ _ -> loc

evalExpr :: Interpreter a m => Ast.Expr a -> m Value
evalExpr = \case
  Ast.Id loc ident -> readVar loc ident
  Ast.Literal _ lit -> evalLit lit
  Ast.Negate _ expr -> Number . negate <$> evalNumberExpr expr
  Ast.Not _ expr -> Boolean . not <$> evalBooleanExpr expr
  Ast.BinaryOp _ binOp l r -> evalBinOp binOp l r
  Ast.Invoke loc (Ast.SubR _ ident args) -> do
    args' <- mapM evalExpr args
    evalSub loc ident args'
  Ast.Invoke loc (Ast.Met _ obj metName args) -> do
    obj' <- evalExpr obj
    args' <- mapM evalExpr args
    evalMethod loc metName obj' args'
  Ast.Array _ exprs -> do
    vs <- mapM evalExpr exprs
    ref <- liftIO $ do
      let vec :: Vector Value = V.fromList vs
      vec' :: IOVector Value <- V.thaw vec
      newIORef (length exprs, vec')
    pure $ Array ref
  Ast.Index loc lexpr rexpr -> do
    a <- evalExpr lexpr
    i <- evalExpr rexpr
    case (a, i) of
      (Array ref, Number n) | isInteger n -> do
         let idx = fromJust $ toBoundedInteger n
         liftIO $ readIORef ref >>= \(_, vs) -> M.read vs idx -- TODO bounds check
      (Array _, _) -> throwError (Err TypeError loc "index is not an integer")
      (_,_) -> throwError (Err TypeError loc "only arrays can be indexed")
  Ast.Object loc ident bs -> do
    let evalBinding (idt, expr) = (idt,) <$> evalExpr expr
    bindings <- Map.fromList <$> mapM evalBinding bs
    ref <- liftIO $ newIORef bindings
    classDef <- lookupClassDef loc ident
    let members = Set.fromList classDef.members
        bound = Set.fromList $ Map.keys bindings
        missing = Set.difference members bound
        extra = Set.difference bound members
    when (Set.size missing > 0)
      (throwError
        (Err ObjectInitError loc $
          "missing member bindings: " <> Text.pack (show $ Set.toList missing)))
    when (Set.size extra > 0)
      (throwError
        (Err ObjectInitError loc $
          "extraneous bindings: " <> Text.pack (show $ Set.toList extra)))
    pure $ Object ident ref

evalLit :: Interpreter a m => Ast.Lit a -> m Value
evalLit = \case
  Ast.Number _ n -> pure $ Number n
  Ast.Str _ t -> pure $ Str t
  Ast.Boolean _ b -> pure $ Boolean b

evalBinOp :: Interpreter a m => Ast.BinOp -> Ast.Expr a -> Ast.Expr a -> m Value
evalBinOp tag l r = case tag of
  Ast.Add                 -> valAdd l r
  Ast.Sub                 -> valSub l r
  Ast.Mult                -> valMul l r
  Ast.Div                 -> valDiv l r
  Ast.Mod                 -> valMod l r
  Ast.GreaterThan         -> valGt  l r
  Ast.GreaterThanOrEquals -> valGte l r
  Ast.LessThan            -> valLt  l r
  Ast.LessThanOrEquals    -> valLte l r
  Ast.Equals              -> valEq  l r
  Ast.NotEquals           -> valNeq l r
  Ast.And                 -> valAnd l r
  Ast.Or                  -> valOr  l r

evalNumberExpr :: Interpreter a m => Ast.Expr a -> m Scientific
evalNumberExpr expr = do
  v <- evalExpr expr
  case v of
    Number n -> pure n
    _ -> throwError (Err TypeError (exprLoc expr) "expected a number")

numberBinOp :: Interpreter a m =>
  (Scientific -> Scientific -> b) ->
  (b -> c) ->
  Ast.Expr a -> Ast.Expr a -> m c
numberBinOp op toVal lexpr rexpr = do
  ln <- evalNumberExpr lexpr
  rn <- evalNumberExpr rexpr
  pure $ toVal $ ln `op` rn

evalBooleanExpr :: Interpreter a m => Ast.Expr a -> m Bool
evalBooleanExpr expr = do
  v <- evalExpr expr
  case v of
    Boolean b -> pure b
    _ -> throwError (Err TypeError (exprLoc expr) "expected a boolean")
{-
booleanBinOp :: Interpreter a m =>
  (Bool -> Bool -> b) ->
  (b -> c) ->
  Ast.Expr a -> Ast.Expr a -> m c
booleanBinOp op toVal lexpr rexpr = do
  l <- evalBooleanExpr lexpr
  r <- evalBooleanExpr rexpr
  pure $ toVal $ l `op` r
-}

valAdd, valSub, valMul, valDiv :: Interpreter a m => Ast.Expr a -> Ast.Expr a -> m Value
valAdd = numberBinOp (+) Number
valSub = numberBinOp (-) Number
valMul = numberBinOp (*) Number
valDiv = numberBinOp (/) Number

valMod :: Interpreter a m => Ast.Expr a -> Ast.Expr a -> m Value
valMod l r = do
  (n1, n2) <- numberBinOp (,) id l r
  a <- case floatingOrInteger n1 of
         Left (_ :: Double) -> throwError (Err TypeError (exprLoc l) "expected an integer")
         Right (n :: Integer) -> pure n
  b <- case floatingOrInteger n2 of
         Left (_ :: Double) -> throwError (Err TypeError (exprLoc r) "expected an integer")
         Right (n :: Integer) -> pure n
  pure $ Number $ fromIntegral (a `mod` b)

valGt, valGte, valLt, valLte :: Interpreter a m => Ast.Expr a -> Ast.Expr a -> m Value
valGt = numberBinOp (>) Boolean
valGte = numberBinOp (>=) Boolean
valLt = numberBinOp (<) Boolean
valLte = numberBinOp (<=) Boolean

valEq :: Interpreter a m => Ast.Expr a -> Ast.Expr a -> m Value
valEq l r = do
  l' <- evalExpr l
  r' <- evalExpr r
  v  <- valueEq l' r'
  pure $ Boolean v

valNeq :: Interpreter a m => Ast.Expr a -> Ast.Expr a -> m Value
valNeq l r = do
  l' <- evalExpr l
  r' <- evalExpr r
  v  <- valueEq l' r'
  pure $ Boolean (not v)

valAnd :: Interpreter a m => Ast.Expr a -> Ast.Expr a -> m Value
valAnd l r = do
  lb <- evalBooleanExpr l
  if not lb then pure $ Boolean False
  else Boolean <$> evalBooleanExpr r

valOr :: Interpreter a m => Ast.Expr a -> Ast.Expr a -> m Value
valOr l r = do
  lb <- evalBooleanExpr l
  if lb then pure $ Boolean True
  else Boolean <$> evalBooleanExpr r

evalStmt :: Interpreter a m => (Value -> m ()) -> Ast.Stmt a -> m ()
evalStmt ret = \case
  Ast.VarDecl _ ident -> defineVar ident
  Ast.Assignment loc (Ast.IdLVal _ ident) expr -> evalExpr expr >>= writeVar loc ident
  Ast.Assignment loc (Ast.ArrLVal _ ident idxExpr) expr -> do
    i <- evalExpr idxExpr
    case i of
      Number n | isInteger n -> do
        let idx = fromJust $ toBoundedInteger n
        v <- evalExpr expr
        arr <- readVar loc ident
        case arr of
          Array ref -> do
            (size, vec) <- liftIO $ readIORef ref
            if idx >= 0 && idx < size
            then liftIO $ M.write vec idx v
            else throwError (Err IndexOutOfBounds loc (Text.pack $ show idx))
          _ -> throwError (Err TypeError loc "attempting to index a value that is not an array")
      _ -> throwError (Err TypeError loc "index must be an integer")
  Ast.IfThenElse loc cond thenBranch elseBranch -> do
    c <- evalExpr cond
    case c of
      Boolean b -> mapM_ (evalStmt ret) $ if b then thenBranch
                                               else fromMaybe [] elseBranch
      _ -> throwError (Err TypeError loc "condition must be a boolean")
  Ast.ExprStmt _ expr -> evalExpr expr >> pure ()
  Ast.WhileStmt loc cond body -> do
    let loop c b = do
          c' <- evalExpr cond
          case c' of
            Boolean c'' -> when c'' $ mapM_ (evalStmt ret) b >> loop c b
            _ -> throwError (Err TypeError loc "condition must be a boolean")
    loop cond body
  Ast.Return _ expr -> evalExpr expr >>= ret

defineStd :: Interpreter a m => m ()
defineStd = do
  defineVar "std"
  ref <- liftIO $ newIORef Map.empty
  writeVar (error "TODO") "std" $ Object "Std" ref

interpret :: (DisplayError a, MonadIO m, MonadError String m) => Text -> Ast.Program a -> m ()
interpret source (Ast.Program decls) = do
  tlScope <- mkTopLevelScope source decls
  result <- flip evalStateT tlScope $ evalContT $ runExceptT $ do
    defineStd
    evalSub (error "TODO location for missing main?") "main" []
  case result of
    Left e -> throwError (displayError source e)
    Right _ -> pure ()

