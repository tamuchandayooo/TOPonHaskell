module ExpressionParserSpec (spec) where

import Test.Hspec
import ExpressionParser

spec :: Spec
spec = do
  describe "parseExpression" $ do
    it "parses a simple expression with a single operator" $ do
      parseExpression "1 + 2" `shouldSatisfy` \(Right (Expression _ (Operator (+)) [1, 2])) _

    it "parses a simple expression with multiple operators" $ do
      parseExpression "1 + 2 * 3" `shouldSatisfy` \(Right (Expression _ (Operator (*)) [1, 2, 3])) _

    it "parses an expression with nested parentheses" $ do
      parseExpression "(1 + 2) * 3" `shouldSatisfy` \(Right (Expression _ (Operator (*)) [Expression _ (Operator (+)) [1, 2], 3])) _

    it "parses an expression with a negative number" $ do
      parseExpression "-1 + 2" `shouldSatisfy` \(Right (Expression _ (Operator (+)) [-1, 2])) _

    it "parses an expression with a zero" $ do
      parseExpression "0 + 2" `shouldSatisfy` \(Right (Expression _ (Operator (+)) [0, 2])) _

    it "raises an error for malformed expressions" $ do
      parseExpression "1 + 2 + 3" `shouldThrow` anyException

    it "raises an error for unmatched parentheses" $ do
      parseExpression "(1 + 2" `shouldThrow` anyException

    it "raises an error for division by zero" $ do
      parseExpression "1 / 0" `shouldThrow` anyException

  describe "evaluateExpression" $ do
    it "evaluates a simple expression with a single operator" $ do
      evaluateExpression "1 + 2" `shouldBe` 3

    it "evaluates a simple expression with multiple operators" $ do
      evaluateExpression "1 + 2 * 3" `shouldBe` 7

    it "evaluates an expression with nested parentheses" $ do
      evaluateExpression "(1 + 2) * 3" `shouldBe` 9

    it "evaluates an expression with a negative number" $ do
      evaluateExpression "-1 + 2" `shouldBe` 1

    it "evaluates an expression with a zero" $ do
      evaluateExpression "0 + 2" `shouldBe` 2

    it "raises an error for division by zero" $ do
      evaluateExpression "1 / 0" `shouldThrow` anyException