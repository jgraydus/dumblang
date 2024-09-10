module Main where

import Ast
import Parser
import Test.Hspec
import Text.Parsers.Frisby

-- runPeg throws an exception if the parse fails, so convert
-- the parser to one that never fails
runParser :: (forall s . P s a) -> String -> Maybe a
runParser p = runPeg $ newRule (p ## Just // unit Nothing)

main :: IO ()
main = hspec $ parallel $ do
  describe "parser tests" $ do

-------------------------------------------------------------------------------
-- utility

    specify "sepBy" $ do
      runParser (sepBy (char ',') parseIdent) "foo,bar,baz" `shouldBe` Just ["foo", "bar", "baz"]

    specify "betweenParens" $ do
      runParser (betweenParens parseIdent) "(foo)" `shouldBe` Just "foo"
      runParser (betweenParens parseIdent) "(  foo    )" `shouldBe` Just "foo"
      runParser (betweenParens parseIdent) "foo" `shouldBe` Nothing

    specify "betweenCurlyBraces" $ do
      runParser (betweenCurlyBraces parseIdent) "{foo}" `shouldBe` Just "foo"
      runParser (betweenCurlyBraces parseIdent) "{  foo    }" `shouldBe` Just "foo"
      runParser (betweenCurlyBraces parseIdent) "foo" `shouldBe` Nothing

-------------------------------------------------------------------------------
-- misc

    specify "parseIdent" $ do
      runParser parseIdent  "name" `shouldBe` Just "name"
      runParser parseIdent "foo42" `shouldBe` Just "foo42"
      runParser parseIdent ":foo" `shouldBe` Nothing

    specify "parseParams" $ do
      runParser parseParams "(foo, bar, baz)" `shouldBe` Just ["foo", "bar", "baz"]
      runParser parseParams "(   foo,bar,   baz  )" `shouldBe` Just ["foo", "bar", "baz"]
      runParser parseParams "()" `shouldBe` Just []
      runParser parseParams "foo(kjalksjdf" `shouldBe` Nothing

    specify "parseBody" $ do
      runParser parseBody "{  }" `shouldBe` Just []

-------------------------------------------------------------------------------
-- expressions

    specify "parseStr" $ do
      runParser parseStr "\"foo\"" `shouldBe` Just (Str "foo")

    specify "parseBoolean" $ do
      runParser parseBoolean "true" `shouldBe` Just (Boolean True)
      runParser parseBoolean "false" `shouldBe` Just (Boolean False)

    specify "parseGreaterThan" $ do
      runParser parseGreaterThan "42 > 73" `shouldBe` Just (GreaterThan (Number 42) (Number 73))

    specify "parseLessThan" $ do
      runParser parseLessThan "42 < 73" `shouldBe` Just (LessThan (Number 42) (Number 73))

    specify "parseEqual" $ do
      runParser parseEqual "42 == 73" `shouldBe` Just (Equal (Number 42) (Number 73))

    specify "parseNotEqual" $ do
      runParser parseNotEqual "42 != 73" `shouldBe` Just (NotEqual (Number 42) (Number 73))

    specify "parseAdd" $ do
      runParser parseAdd "42 + 73" `shouldBe` Just (Add (Number 42) (Number 73))

    specify "parseSub" $ do
      runParser parseSub "42 - 73" `shouldBe` Just (Sub (Number 42) (Number 73))

    specify "parseMult" $ do
      runParser parseMult "42 * 73" `shouldBe` Just (Mult (Number 42) (Number 73))

    specify "parseDiv" $ do
      runParser parseDiv "42 / 73" `shouldBe` Just (Div (Number 42) (Number 73))

-------------------------------------------------------------------------------
-- declarations

    specify "parseVar" $ do
      runParser parseVar "var foo" `shouldBe` Just (Var "foo" Nothing)
      runParser parseVar "var bar = 42" `shouldBe` Just (Var "bar" (Just $ Number 42))
      runParser parseVar "var bar = \"foo\"" `shouldBe` Just (Var "bar" (Just $ Str "foo"))

-------------------------------------------------------------------------------
-- statements

    specify "parseAssignment" $ do
      runParser parseAssignment "foo = 42" `shouldBe` Just (Assignment "foo" $ Number 42)
      runParser parseAssignment "bar = \"foo\"" `shouldBe` Just (Assignment "bar" $ Str "foo")

    specify "parseIfThenElse" $ do
      runParser parseIfThenElse "if true then {}" `shouldBe` Just (IfThenElse (Boolean True) [] Nothing)
      runParser parseIfThenElse "if true then {} else {}" `shouldBe` Just (IfThenElse (Boolean True) [] (Just []))

    specify "parseWhile" $ do
      runParser parseWhile "while true {   }" `shouldBe` Just (WhileStmt (Boolean True) [])

-------------------------------------------------------------------------------
-- program

