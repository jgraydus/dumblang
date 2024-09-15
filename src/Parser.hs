module Parser where

import Ast
import Control.Monad.Combinators
import Control.Monad.Combinators.Expr
import Data.Functor (($>))
import Data.Set qualified as Set
import Data.Void
import Lexer.Internal
import Text.Megaparsec

type Parser = Parsec Void TokStream

lParen :: Parser Tok
lParen = single $ PuncT ParenL

rParen :: Parser Tok
rParen = single $ PuncT ParenR

lBrace :: Parser Tok
lBrace = single $ PuncT BraceL

rBrace :: Parser Tok
rBrace = single $ PuncT BraceR

lBracket :: Parser Tok
lBracket = single $ PuncT BracketL

rBracket :: Parser Tok
rBracket = single $ PuncT BracketR

comma :: Parser Tok
comma = single $ PuncT Comma

dot :: Parser Tok
dot = single $ PuncT Dot

ass :: Parser Tok
ass = single $ PuncT Assign

ret :: Parser Tok
ret = single $ KeywordT ReturnK

var :: Parser Tok
var = single $ KeywordT VarK

def :: Parser Tok
def = single $ KeywordT DefK

clss :: Parser Tok
clss  = single $ KeywordT ClassK

identP :: Parser Ident
identP = token m Set.empty
  where m = \case IdentT i -> Just i; _ -> Nothing

paramsP :: Parser Params
paramsP = between lParen rParen p <|> pure []
  where p = identP `sepBy` comma

bodyP :: Parser Body
bodyP = between lBrace rBrace (many stmtP)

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

assignmentP :: Parser Stmt
assignmentP = Assignment <$> (try a <|> i) <*> (ass >> exprP)
  where
    a = ArrLVal <$> identP <*> between lBracket rBracket exprP
    i = IdLVal <$> identP

stmtP :: Parser Stmt
stmtP = choice
  [ DeclStmt <$> declP
  , try assignmentP
  , ifThenElseP
  , whileP
  , ExprStmt <$> exprP
  , Return <$> (ret >> exprP)
  ]

argsP :: Parser [Expr]
argsP = between lParen rParen (exprP `sepBy` comma)

litP :: Parser Expr
litP = Literal <$> choice
  [ Number <$> token (\case NumberLitT n -> Just n; _ -> Nothing) Set.empty
  , Str <$> token (\case StringLitT s -> Just s; _ -> Nothing) Set.empty
  , Boolean <$> token (\case BooleanLitT b -> Just b; _ -> Nothing) Set.empty
  ]

arrayP :: Parser Expr
arrayP = Array <$> between lBracket rBracket (exprP `sepBy` comma)

objectP :: Parser Expr
objectP = Object <$> identP <*> objectBodyP
  where
    objectBodyP = between lBrace rBrace (assignP `sepBy` comma)
    assignP = (,) <$> identP <*> (ass >> exprP)

termP :: Parser Expr
termP = choice
  [ try $ Invoke <$> (SubR <$> identP <*> argsP)
  , try $ objectP
  , litP
  , Id <$> identP
  , between lParen rParen exprP
  , arrayP
  ]

exprP :: Parser Expr
exprP = makeExprParser termP operatorTable

(.:) :: (r -> s) -> (a -> b -> r) -> a -> b -> s
f .: g = \a b -> f (g a b)

operatorTable :: [[Operator Parser Expr]]
operatorTable =
  [ [ Prefix $ p Hyphen $> Negate
    , Postfix $ (foldr1 (flip (.)) <$> some ((\a b e -> Invoke $ Met e a b) <$> (dot >> identP) <*> argsP))
    , Postfix $ flip Index <$> between lBracket rBracket exprP
    ]
  , [ InfixL $ p Star   $> BinaryOp .: Mult
    , InfixL $ p Slash  $> BinaryOp .: Div
    ]
  , [ InfixL $ p Cross  $> BinaryOp .: Add
    , InfixL $ p Hyphen $> BinaryOp .: Sub
    ]
  , [ InfixL $ p AngleR $> BinaryOp .: GreaterThan
    , InfixL $ p GTE    $> BinaryOp .: GreaterThanOrEquals
    , InfixL $ p AngleL $> BinaryOp .: LessThan
    , InfixL $ p LTE    $> BinaryOp .: LessThanOrEquals
    , InfixL $ p EQU    $> BinaryOp .: Equals
    , InfixL $ p NEQU   $> BinaryOp .: NotEquals
    ]
  ]
  where
    p :: Punc -> Parser Tok
    p = single . PuncT

declP :: Parser Decl
declP = v <|> s
  where
    v = var >> (Var <$> identP <*> optional ((single $ PuncT Assign) >> exprP))
    s = def >> (Subroutine <$> identP <*> paramsP <*> bodyP)

classP :: Parser TopLevelDecl
classP = clss >> ClassDecl <$> identP <*> between lBrace rBrace (many declP)

topLevelDeclP :: Parser TopLevelDecl
topLevelDeclP = v <|> s <|> classP
  where
    v = var >> (TLVar <$> identP)
    s = def >> (TLSubroutine <$> identP <*> paramsP <*> bodyP)

programP :: Parser Program
programP = Program <$> do
  ds <- many topLevelDeclP
  _ <- single EOF
  pure ds

