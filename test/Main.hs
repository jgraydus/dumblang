module Main where

import Ast
import Lexer
import Parser
import Test.Hspec
import Test.Hspec.Megaparsec
import Text.Megaparsec (parse, runParser')

main :: IO ()
main = hspec $ parallel $ do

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
      specify "("  $ parse punc "" "("  `shouldParse` PuncT ParenL
      specify ")"  $ parse punc "" ")"  `shouldParse` PuncT ParenR
      specify "{"  $ parse punc "" "{"  `shouldParse` PuncT BraceL
      specify "}"  $ parse punc "" "}"  `shouldParse` PuncT BraceR
      specify "<"  $ parse punc "" "<"  `shouldParse` PuncT AngleL
      specify "<=" $ parse punc "" "<=" `shouldParse` PuncT LTE
      specify ">"  $ parse punc "" ">"  `shouldParse` PuncT AngleR
      specify ">=" $ parse punc "" ">=" `shouldParse` PuncT GTE
      specify "."  $ parse punc "" "."  `shouldParse` PuncT Dot
      specify ","  $ parse punc "" ","  `shouldParse` PuncT Comma
      specify "="  $ parse punc "" "="  `shouldParse` PuncT Assign
      specify "==" $ parse punc "" "==" `shouldParse` PuncT Equ
      specify "!"  $ parse punc "" "!"  `shouldParse` PuncT Bang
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

    describe "identP" $ do
      specify "identifier" $ parse identP "" [IdentT "foo"] `shouldParse` "foo"

    describe "paramsP" $ do
      specify "no parameter list" $ parse paramsP "" [] `shouldParse` []
      specify "empty parameter list" $ parse paramsP "" [PuncT ParenL, PuncT ParenR] `shouldParse` []
      specify "single parameter" $ parse paramsP "" [PuncT ParenL, IdentT "foo", PuncT ParenR] `shouldParse` ["foo"]
      specify "multiple parameters" $
        parse paramsP "" [PuncT ParenL, IdentT "foo", PuncT Comma, IdentT "bar", PuncT Comma, IdentT "baz", PuncT ParenR]
        `shouldParse`
        ["foo", "bar", "baz"]
    
    describe "ifThenElseP" $ do
      specify "if true then { } else { }" $
        parse ifThenElseP "" [ KeywordT IfK, BooleanLitT True, KeywordT ThenK, PuncT BraceL, PuncT BraceR
                             , KeywordT ElseK, PuncT BraceL, PuncT BraceR]
        `shouldParse`
        IfThenElse (Boolean True) [] (Just [])
      specify "if true then { }" $
        parse ifThenElseP "" [ KeywordT IfK, BooleanLitT True, KeywordT ThenK, PuncT BraceL, PuncT BraceR ]
        `shouldParse`
        IfThenElse (Boolean True) [] Nothing

    describe "whileP" $ do
      specify "while true { }" $
        parse whileP "" [ KeywordT WhileK, BooleanLitT True, PuncT BraceL, PuncT BraceR ]
        `shouldParse`
        WhileStmt (Boolean True) []

    describe "declP" $ do
      specify "var x" $ parse declP "" [ KeywordT VarK, IdentT "x" ] `shouldParse` Var "x" Nothing
      specify "var x = 42" $ parse declP "" [ KeywordT VarK, IdentT "x", PuncT Assign, NumberLitT 42 ]
        `shouldParse` Var "x" (Just $ Number 42) 
      specify "def foo { }" $ parse declP "" [ KeywordT DefK, IdentT "foo", PuncT BraceL, PuncT BraceR ]
        `shouldParse` Subroutine "foo" [] []
      specify "def foo(n) { ]" $
        parse declP "" [ KeywordT DefK, IdentT "foo", PuncT ParenL, IdentT "n", PuncT ParenR, PuncT BraceL, PuncT BraceR ]
        `shouldParse`
        Subroutine "foo" ["n"] []
   
    describe "termP" $ do
      specify "42" $ parse termP "" [ NumberLitT 42 ] `shouldParse` Number 42
      specify "\"foo\"" $ parse termP "" [ StringLitT "foo" ] `shouldParse` Str "foo"
      specify "true" $ parse termP "" [ BooleanLitT True ] `shouldParse` Boolean True
      specify "false" $ parse termP "" [ BooleanLitT False ] `shouldParse` Boolean False
      specify "x" $ parse termP "" [ IdentT "x" ] `shouldParse` Id "x"
      specify "(42)" $ parse termP "" [ PuncT ParenL, NumberLitT 42, PuncT ParenR ] `shouldParse` Number 42
      specify "foo(42, x)" $ parse exprP "" [ IdentT "foo", PuncT ParenL, NumberLitT 42
                                            , PuncT Comma, IdentT "x", PuncT ParenR ]
        `shouldParse` FunCall "foo" [Number 42, Id "x"]

    describe "exprP" $ do
      specify "-42" $ parse exprP "" [ PuncT Hyphen, NumberLitT 42 ] `shouldParse` Negate (Number 42)
      specify "42 * 73" $ parse exprP "" [ NumberLitT 42, PuncT Asterix, NumberLitT 73 ]
        `shouldParse` Mult (Number 42) (Number 73)
      specify "42 / 73" $ parse exprP "" [ NumberLitT 42, PuncT Slash, NumberLitT 73 ]
        `shouldParse` Div (Number 42) (Number 73)
      specify "42 + 73" $ parse exprP "" [ NumberLitT 42, PuncT Cross, NumberLitT 73 ]
        `shouldParse` Add (Number 42) (Number 73)
      specify "42 - 73" $ parse exprP "" [ NumberLitT 42, PuncT Hyphen, NumberLitT 73 ]
        `shouldParse` Sub (Number 42) (Number 73)
      specify "14 + 42 * 73" $ parse exprP "" [ NumberLitT 14, PuncT Cross, NumberLitT 42, PuncT Asterix, NumberLitT 73 ]
        `shouldParse` Add (Number 14) (Mult (Number 42) (Number 73))
      specify "(14 + 42) * 73" $ parse exprP "" [ PuncT ParenL, NumberLitT 14, PuncT Cross, NumberLitT 42, PuncT ParenR
                                                , PuncT Asterix, NumberLitT 73 ]
        `shouldParse` Mult (Add (Number 14) (Number 42)) (Number 73)

      specify "42 < 73" $ parse exprP "" [ NumberLitT 42, PuncT AngleL, NumberLitT 73 ]
        `shouldParse` LessThan (Number 42) (Number 73)
      specify "42 <= 73" $ parse exprP "" [ NumberLitT 42, PuncT LTE, NumberLitT 73 ]
        `shouldParse` LessThanOrEquals (Number 42) (Number 73)
      specify "42 > 73" $ parse exprP "" [ NumberLitT 42, PuncT AngleR, NumberLitT 73 ]
        `shouldParse` GreaterThan (Number 42) (Number 73)
      specify "42 >= 73" $ parse exprP "" [ NumberLitT 42, PuncT GTE, NumberLitT 73 ]
        `shouldParse` GreaterThanOrEquals (Number 42) (Number 73)
      specify "42 == 73" $ parse exprP "" [ NumberLitT 42, PuncT Equ, NumberLitT 73 ]
        `shouldParse` Equals (Number 42) (Number 73)
      specify "foo.bar()" $ parse exprP "" [ IdentT "foo", PuncT Dot, IdentT "bar", PuncT ParenL, PuncT ParenR ]
        `shouldParse` MethCall (Id "foo") (FunCall "bar" [])

    describe "stmtP" $ do
      specify "var x" $ parse stmtP "" [ KeywordT VarK, IdentT "x" ]
        `shouldParse` DeclStmt (Var "x" Nothing)
      specify "x = 42" $ parse stmtP "" [ IdentT "x", PuncT Assign, NumberLitT 42 ]
        `shouldParse` Assignment "x" (Number 42)
      specify "x = x + 1" $ parse stmtP "" [ IdentT "x", PuncT Assign, IdentT "x", PuncT Cross, NumberLitT 1 ]
        `shouldParse` Assignment "x" (Add (Id "x") (Number 1))
      specify "return 42" $ parse stmtP "" [ KeywordT ReturnK, NumberLitT 42 ]
        `shouldParse` Return (Number 42)

