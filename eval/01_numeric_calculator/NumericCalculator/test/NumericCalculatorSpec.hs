module NumericCalculatorSpec (spec) where

import NumericCalculator
import Test.Hspec

spec :: Spec
spec = do
  describe "addition" $ do
    context "with valid inputs" $ do
      it "adds two positive numbers" $ do
        result <- add (Success 0) 1 2
        result `shouldBe` Success 3

      it "adds two negative numbers" $ do
        result <- add (Success 0) (-1) (-2)
        result `shouldBe` Success (-3)

      it "adds a positive and a negative number" $ do
        result <- add (Success 0) 1 (-2)
        result `shouldBe` Success (-1)

  describe "subtraction" $ do
    context "with valid inputs" $ do
      it "subtracts two positive numbers" $ do
        result <- subtract (Success 0) 3 1
        result `shouldBe` Success 2

      it "subtracts a positive from a negative" $ do
        result <- subtract (Success 0) (-1) 2
        result `shouldBe` Success (-3)

      it "subtracts a negative from a positive" $ do
        result <- subtract (Success 0) 2 (-1)
        result `shouldBe` Success 3

  describe "multiplication" $ do
    context "with valid inputs" $ do
      it "multiplies two positive numbers" $ do
        result <- multiply (Success 0) 3 2
        result `shouldBe` Success 6

      it "multiplies two negative numbers" $ do
        result <- multiply (Success 0) (-1) (-2)
        result `shouldBe` Success 2

      it "multiplies a positive and a negative number" $ do
        result <- multiply (Success 0) 2 (-1)
        result `shouldBe` Success (-2)

  describe "division" $ do
    context "with valid inputs" $ do
      it "divides two positive numbers" $ do
        result <- divide (Success 0) 6 2
        result `shouldBe` Success 3

      it "divides a positive by a negative" $ do
        result <- divide (Success 0) 6 (-2)
        result `shouldBe` Success (-3)

      it "divides a negative by a positive" $ do
        result <- divide (Success 0) (-6) 2
        result `shouldBe` Success (-3)

      it "divides by zero" $ do
        result <- divide (Success 0) 0 1
        result `shouldSatisfy` (== (Error "Division by zero"))

  describe "average" $ do
    context "with valid inputs" $ do
      it "calculates the average of a non-empty list" $ do
        result <- average (Success 0) [1, 2, 3]
        result `shouldBe` Success 2

      it "returns an error for an empty list" $ do
        result <- average (Success 0) []
        result `shouldSatisfy` (== (Error "Empty list"))

  describe "minimum" $ do
    context "with valid inputs" $ do
      it "finds the minimum of a non-empty list" $ do
        result <- minimum (Success 0) [3, 1, 2]
        result `shouldBe` Success 1

      it "returns an error for an empty list" $ do
        result <- minimum (Success 0) []
        result `shouldSatisfy` (== (Error "Empty list"))

  describe "maximum" $ do
    context "with valid inputs" $ do
      it "finds the maximum of a non-empty list" $ do
        result <- maximum (Success 0) [3, 1, 2]
        result `shouldBe` Success 3

      it "returns an error for an empty list" $ do
        result <- maximum (Success 0) []
        result `shouldSatisfy` (== (Error "Empty list"))