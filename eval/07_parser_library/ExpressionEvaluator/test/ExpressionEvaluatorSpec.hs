module ExpressionEvaluatorSpec (spec) where

import ExpressionEvaluator
import Data.List (intercalate)
import Test.Hspec

spec :: Spec
spec = do
  describe "parseExpression" $ do
    context "Valid expressions" $ do
      it "parses a simple expression" $ do
        parseExpression "3 + 4" `shouldBe` Right (Binary Add (Number 3) (Number 4))
      it "parses an expression with parentheses" $ do
        parseExpression "(3 + 4) * 2" `shouldBe` Right (Binary Mul (Binary Add (Number 3) (Number 4)) (Number 2))
      it "parses an expression with multiple operations" $ do
        parseExpression "1 + 2 * 3 - 4 / 2" `shouldBe` Right (Binary Minus (Binary Add (Number 1) (Binary Mul (Number 2) (Number 3))) (Binary Div (Number 4) (Number 2)))
    context "Invalid expressions" $ do
      it "raises an error for malformed expressions" $ do
        parseExpression "3 +" `shouldThrow` (== "Malformed expression")
      it "raises an error for unmatched parentheses" $ do
        parseExpression "(3 + 4" `shouldThrow` (== "Unmatched parentheses")
      it "raises an error for division by zero" $ do
        parseExpression "3 / 0" `shouldThrow` (== "Division by zero")

  describe "evaluateExpression" $ do
    context "Valid expressions" $ do
      it "evaluates a simple expression" $ do
        evaluateExpression "3 + 4" `shouldBe` Right 7
      it "evaluates an expression with parentheses" $ do
        evaluateExpression "(3 + 4) * 2" `shouldBe` Right 14
      it "evaluates an expression with multiple operations" $ do
        evaluateExpression "1 + 2 * 3 - 4 / 2" `shouldBe` Right 5
    context "Invalid expressions" $ do
      it "raises an error for malformed expressions" $ do
        evaluateExpression "3 +" `shouldThrow` (== "Malformed expression")
      it "raises an error for unmatched parentheses" $ do
        evaluateExpression "(3 + 4" `shouldThrow` (== "Unmatched parentheses")
      it "raises an error for division by zero" $ do
        evaluateExpression "3 / 0" `shouldThrow` (== "Division by zero")