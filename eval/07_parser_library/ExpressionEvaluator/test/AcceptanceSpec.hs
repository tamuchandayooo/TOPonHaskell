module AcceptanceTestSpec (spec) where

import Test.Hspec
import ExpressionParser
import ExpressionEvaluator

spec :: Spec
spec = do
  describe "parseExpression" $ do
    it "parses a valid expression" $ do
      parseExpression "1 + 2 * 3" `shouldBe` Right (Expression (Plus (Expression (IntValue 1)) (Expression (Times (Expression (IntValue 2)) (Expression (IntValue 3))))))

    it "raises an error for malformed expressions" $ do
      parseExpression "1 + 2 * 3(" `shouldThrow` anyException

    it "raises an error for unmatched parentheses" $ do
      parseExpression "1 + 2 * 3))" `shouldThrow` anyException

    it "raises an error for division by zero" $ do
      parseExpression "1 / 0" `shouldThrow` anyException

  describe "evaluateExpression" $ do
    it "evaluates a valid expression" $ do
      evaluateExpression "1 + 2 * 3" `shouldBe` Right 7

    it "raises an error for division by zero" $ do
      evaluateExpression "1 / 0" `shouldThrow` anyException

  describe "evaluate" $ do
    it "evaluates a valid expression" $ do
      evaluate "1 + 2 * 3" `shouldBe` Right 7

    it "raises an error for malformed expressions" $ do
      evaluate "1 + 2 * 3(" `shouldThrow` anyException

    it "raises an error for unmatched parentheses" $ do
      evaluate "1 + 2 * 3))" `shouldThrow` anyException

    it "raises an error for division by zero" $ do
      evaluate "1 / 0" `shouldThrow` anyException