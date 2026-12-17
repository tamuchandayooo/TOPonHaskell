module AcceptanceTestSpec (spec) where

import NumericCalculator
import Test.Hspec

spec :: Spec
spec = do

  describe "NumericCalculator" do

    context "add" do
      it "should add two positive numbers" $ do
        add (Result 0 "Success") 3 5 `shouldBe` (Result 8 "Success")

      it "should handle negative numbers" $ do
        add (Result 0 "Success") (-3) (-5) `shouldBe` (Result (-8) "Success")

      it "should handle zero" $ do
        add (Result 0 "Success") 0 0 `shouldBe` (Result 0 "Success")

    context "subtract" do
      it "should subtract a positive number from another" $ do
        subtract (Result 0 "Success") 7 3 `shouldBe` (Result 4 "Success")

      it "should handle negative numbers" $ do
        subtract (Result 0 "Success") (-3) (-5) `shouldBe` (Result 2 "Success")

      it "should handle zero" $ do
        subtract (Result 0 "Success") 0 0 `shouldBe` (Result 0 "Success")

    context "multiply" do
      it "should multiply two positive numbers" $ do
        multiply (Result 0 "Success") 4 5 `shouldBe` (Result 20 "Success")

      it "should handle negative numbers" $ do
        multiply (Result 0 "Success") (-4) (-5) `shouldBe` (Result 20 "Success")

      it "should handle zero" $ do
        multiply (Result 0 "Success") 0 0 `shouldBe` (Result 0 "Success")

    context "divide" do
      it "should divide two positive numbers" $ do
        divide (Result 0 "Success") 10 2 `shouldBe` (Result 5 "Success")

      it "should handle zero division" $ do
        divide (Result 0 "Success") 0 5 `shouldThrow` anyException

    context "average" do
      it "should calculate the average of a list of numbers" $ do
        average (Result 0 "Success") [1, 2, 3] `shouldBe` (Result 2 "Success")

      it "should handle empty list" $ do
        average (Result 0 "Success") [] `shouldThrow` anyException

    context "minimum" do
      it "should find the minimum of a list of numbers" $ do
        minimum (Result 0 "Success") [1, 2, 3] `shouldBe` (Result 1 "Success")

      it "should handle empty list" $ do
        minimum (Result 0 "Success") [] `shouldThrow` anyException

    context "maximum" do
      it "should find the maximum of a list of numbers" $ do
        maximum (Result 0 "Success") [1, 2, 3] `shouldBe` (Result 3 "Success")

      it "should handle empty list" $ do
        maximum (Result 0 "Success") [] `shouldThrow` anyException