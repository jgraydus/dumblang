module Main where

import Ast
import Lexer
import Lexer.Internal
import Parser
import Test.Hspec
import Test.Hspec.Megaparsec
import Text.Megaparsec (initialPos, parse, runParser')

main :: IO ()
main = hspec $ parallel $ do

  let lParen_ = PuncT ParenL
      rParen_ = PuncT ParenR
      lBracket_ = PuncT BracketL
      rBracket_ = PuncT BracketR
      comma_ = PuncT Comma
      dot_ = PuncT Dot

  describe "lexer" $ do

    describe "keywords" $ do
      specify "var"    $ parse keyword "" "var"    `shouldParse` KeywordT VarK
      specify "def"    $ parse keyword "" "def"    `shouldParse` KeywordT DefK
      specify "while"  $ parse keyword "" "while"  `shouldParse` KeywordT WhileK
      specify "if"     $ parse keyword "" "if"     `shouldParse` KeywordT IfK
      specify "then"   $ parse keyword "" "then"   `shouldParse` KeywordT ThenK
      specify "else"   $ parse keyword "" "else"   `shouldParse` KeywordT ElseK
      specify "return" $ parse keyword "" "return" `shouldParse` KeywordT ReturnK
          
    describe "punc" $ do
      specify "("  $ parse punc "" "("  `shouldParse` lParen_
      specify ")"  $ parse punc "" ")"  `shouldParse` rParen_
      specify "{"  $ parse punc "" "{"  `shouldParse` PuncT BraceL
      specify "}"  $ parse punc "" "}"  `shouldParse` PuncT BraceR
      specify "<"  $ parse punc "" "<"  `shouldParse` PuncT AngleL
      specify "<=" $ parse punc "" "<=" `shouldParse` PuncT LTE
      specify ">"  $ parse punc "" ">"  `shouldParse` PuncT AngleR
      specify ">=" $ parse punc "" ">=" `shouldParse` PuncT GTE
      specify "."  $ parse punc "" "."  `shouldParse` dot_
      specify ","  $ parse punc "" ","  `shouldParse` comma_
      specify "="  $ parse punc "" "="  `shouldParse` PuncT Assign
      specify "==" $ parse punc "" "==" `shouldParse` PuncT EQU
      specify "+"  $ parse punc "" "+"  `shouldParse` PuncT Cross
      specify "-"  $ parse punc "" "-"  `shouldParse` PuncT Hyphen
      specify "/"  $ parse punc "" "/"  `shouldParse` PuncT Slash

    describe "ident" $ do
      specify "identifier" $ parse ident "" "foo42" `shouldParse` IdentT "foo42"
      specify "cannot start with a number" $ parse ident "" `shouldFailOn` "42foo"
      specify "cannot contain symbols" $ runParser' ident (initialState "foo-bar") `succeedsLeaving` "-bar"

    describe "stringLit" $ do
      specify "string literal" $ parse stringLit "" "\"foo\"" `shouldParse` StringLitT "foo"
      specify "escapes work"   $ parse stringLit "" "\"foo\\nbar\"" `shouldParse` StringLitT "foo\nbar"

    describe "numberLit" $ do
      specify "integer"        $ parse numberLit "" "42" `shouldParse` NumberLitT 42.0
      specify "floating point" $ parse numberLit "" "42.69" `shouldParse` NumberLitT 42.69

    describe "booleanLit" $ do
      specify "true"  $ parse booleanLit "" "true"  `shouldParse` BooleanLitT True
      specify "false" $ parse booleanLit "" "false" `shouldParse` BooleanLitT False


  describe "parser" $ do
    let parse' p tk = parse p "" (TokStream { inner = map (, initialPos "") tk, source = "" })

        mult_ a b = BinaryOp () $ Mult a b
        div_ a b = BinaryOp () $ Div a b
        add_ a b = BinaryOp () $ Add a b
        sub_ a b = BinaryOp () $ Sub a b
        lt_ a b = BinaryOp () $ LessThan a b
        lte_ a b = BinaryOp () $ LessThanOrEquals a b
        gt_ a b = BinaryOp () $ GreaterThan a b
        gte_ a b = BinaryOp () $ GreaterThanOrEquals a b
        e_ a b = BinaryOp () $ Equals a b
        ne_ a b = BinaryOp () $ NotEquals a b
        litnum_ = Literal () . Number ()
        litbool_ = Literal () . Boolean ()
        litstr_ = Literal () . Str ()
        subR_ a b = Invoke () $ SubR () a b
        met_ a b c = Invoke () $ Met () a b c

    describe "identP" $ do
      specify "identifier" $ parse' identP [IdentT "foo"] `shouldParse` "foo"

    describe "paramsP" $ do
      specify "no parameter list" $ parse' paramsP [] `shouldParse` []
      specify "empty parameter list" $ parse' paramsP [lParen_, rParen_] `shouldParse` []
      specify "single parameter" $ parse' paramsP [lParen_, IdentT "foo", rParen_] `shouldParse` ["foo"]
      specify "multiple parameters" $
        parse' paramsP [lParen_, IdentT "foo", comma_, IdentT "bar", comma_, IdentT "baz", rParen_]
        `shouldParse`
        ["foo", "bar", "baz"]
    
    describe "ifThenElseP" $ do
      specify "if true then { } else { }" $
        parse' ifThenElseP [ KeywordT IfK, BooleanLitT True, KeywordT ThenK, PuncT BraceL, PuncT BraceR
                           , KeywordT ElseK, PuncT BraceL, PuncT BraceR]
        `shouldParse`
        IfThenElse () (litbool_ True) [] (Just [])
      specify "if true then { }" $
        parse' ifThenElseP [ KeywordT IfK, BooleanLitT True, KeywordT ThenK, PuncT BraceL, PuncT BraceR ]
        `shouldParse`
        IfThenElse () (litbool_ True) [] Nothing

    describe "whileP" $ do
      specify "while true { }" $
        parse' whileP [ KeywordT WhileK, BooleanLitT True, PuncT BraceL, PuncT BraceR ]
        `shouldParse`
        WhileStmt () (litbool_ True) []

    describe "declP" $ do
      specify "var x" $ parse' declP [ KeywordT VarK, IdentT "x" ] `shouldParse` Var () "x" Nothing
      specify "var x = 42" $ parse' declP [ KeywordT VarK, IdentT "x", PuncT Assign, NumberLitT 42 ]
        `shouldParse` Var () "x" (Just $ litnum_ 42)
      specify "def foo { }" $ parse' declP [ KeywordT DefK, IdentT "foo", PuncT BraceL, PuncT BraceR ]
        `shouldParse` Subroutine () "foo" [] []
      specify "def foo(n) { ]" $
        parse' declP [ KeywordT DefK, IdentT "foo", lParen_, IdentT "n", rParen_, PuncT BraceL, PuncT BraceR ]
        `shouldParse`
        Subroutine () "foo" ["n"] []
   
    describe "termP" $ do
      specify "42" $ parse' termP [ NumberLitT 42 ] `shouldParse` (litnum_ 42)
      specify "\"foo\"" $ parse' termP [ StringLitT "foo" ] `shouldParse` litstr_ "foo"
      specify "true" $ parse' termP [ BooleanLitT True ] `shouldParse` litbool_ True
      specify "false" $ parse' termP [ BooleanLitT False ] `shouldParse` litbool_ False
      specify "x" $ parse' termP [ IdentT "x" ] `shouldParse` Id () "x"
      specify "(42)" $ parse' termP [ lParen_, NumberLitT 42, rParen_ ] `shouldParse` (litnum_ 42)
      specify "foo(42, x)" $ parse' exprP [ IdentT "foo", lParen_, NumberLitT 42
                                            , comma_, IdentT "x", rParen_ ]
        `shouldParse` subR_ "foo" [litnum_ 42, Id () "x"]

    describe "exprP" $ do
      specify "-42" $ parse' exprP [ PuncT Hyphen, NumberLitT 42 ] `shouldParse` Negate () (litnum_ 42)
      specify "42 * 73" $ parse' exprP [ NumberLitT 42, PuncT Star, NumberLitT 73 ]
        `shouldParse` mult_ (litnum_ 42) (litnum_ 73)
      specify "42 / 73" $ parse' exprP [ NumberLitT 42, PuncT Slash, NumberLitT 73 ]
        `shouldParse` div_ (litnum_ 42) (litnum_ 73)
      specify "42 + 73" $ parse' exprP [ NumberLitT 42, PuncT Cross, NumberLitT 73 ]
        `shouldParse` add_ (litnum_ 42) (litnum_ 73)
      specify "42 - 73" $ parse' exprP [ NumberLitT 42, PuncT Hyphen, NumberLitT 73 ]
        `shouldParse` sub_ (litnum_ 42) (litnum_ 73)
      specify "14 + 42 * 73" $ parse' exprP [ NumberLitT 14, PuncT Cross, NumberLitT 42, PuncT Star, NumberLitT 73 ]
        `shouldParse` add_ (litnum_ 14) (mult_ (litnum_ 42) (litnum_ 73))
      specify "(14 + 42) * 73" $ parse' exprP [ lParen_, NumberLitT 14, PuncT Cross, NumberLitT 42, rParen_
                                                , PuncT Star, NumberLitT 73 ]
        `shouldParse` mult_ (add_ (litnum_ 14) (litnum_ 42)) (litnum_ 73)

      specify "42 < 73" $ parse' exprP [ NumberLitT 42, PuncT AngleL, NumberLitT 73 ]
        `shouldParse` lt_ (litnum_ 42) (litnum_ 73)
      specify "42 <= 73" $ parse' exprP [ NumberLitT 42, PuncT LTE, NumberLitT 73 ]
        `shouldParse` lte_(litnum_ 42) (litnum_ 73)
      specify "42 > 73" $ parse' exprP [ NumberLitT 42, PuncT AngleR, NumberLitT 73 ]
        `shouldParse` gt_ (litnum_ 42) (litnum_ 73)
      specify "42 >= 73" $ parse' exprP [ NumberLitT 42, PuncT GTE, NumberLitT 73 ]
        `shouldParse` gte_ (litnum_ 42) (litnum_ 73)
      specify "42 == 73" $ parse' exprP [ NumberLitT 42, PuncT EQU, NumberLitT 73 ]
        `shouldParse` (e_ (litnum_ 42) (litnum_ 73))
      specify "42 != 73" $ parse' exprP [ NumberLitT 42, PuncT NEQU, NumberLitT 73 ]
        `shouldParse` (ne_ (litnum_ 42) (litnum_ 73))

    describe "method invocation" $ do
      specify "foo.bar()" $ parse' exprP [ IdentT "foo", dot_, IdentT "bar", lParen_, rParen_ ]
        `shouldParse` met_ (Id () "foo") "bar" []
      specify "foo.get().bar(1)" $
        parse' exprP [ IdentT "foo", dot_, IdentT "get", lParen_, rParen_
                     , dot_, IdentT "bar", lParen_, NumberLitT 1, rParen_ ]
        `shouldParse` met_ (met_ (Id () "foo") "get" []) "bar" [litnum_ 1]

    describe "stmtP" $ do
      specify "var x" $ parse' stmtP [ KeywordT VarK, IdentT "x" ]
        `shouldParse` DeclStmt () (Var () "x" Nothing)
      specify "x = 42" $ parse' stmtP [ IdentT "x", PuncT Assign, NumberLitT 42 ]
        `shouldParse` Assignment () (IdLVal () "x") (litnum_ 42)
      specify "x = x + 1" $ parse' stmtP [ IdentT "x", PuncT Assign, IdentT "x", PuncT Cross, NumberLitT 1 ]
        `shouldParse` Assignment () (IdLVal () "x") (add_ (Id () "x") (litnum_ 1))
      specify "x[3] = y" $ parse' stmtP [ IdentT "x", lBracket_, NumberLitT 3, rBracket_, PuncT Assign, IdentT "y" ]
        `shouldParse` Assignment () (ArrLVal () "x" (litnum_ 3)) (Id () "y")
      specify "return 42" $ parse' stmtP [ KeywordT ReturnK, NumberLitT 42 ]
        `shouldParse` Return () (litnum_ 42)

    describe "array" $ do
      specify "[]" $ parse' exprP [ lBracket_, rBracket_ ] `shouldParse` Array () []
      specify "[x]" $ parse' exprP [ lBracket_, IdentT "x", rBracket_ ] `shouldParse` Array () [ Id () "x" ]
      specify "[x, y]" $ parse' exprP [ lBracket_, IdentT "x", comma_, IdentT "y", rBracket_ ]
        `shouldParse` Array () [ Id () "x", Id () "y" ]
      specify "foo[42]" $ parse' exprP [ IdentT "foo", lBracket_, NumberLitT 42, rBracket_ ]
        `shouldParse` Index () (Id () "foo") (litnum_ 42)

