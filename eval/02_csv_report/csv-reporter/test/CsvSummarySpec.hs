module CsvSummarySpec (spec) where

import CsvSummary
import Test.Hspec

spec :: Spec
spec = do
  describe "calculateAverageSalary" $ do
    context "with a valid CSV file" $ do
      it "should calculate the average salary" $ do
        let header = CsvHeader ["Name", "Department", "Salary"]
        let rows = [("Alice", "Engineering", "50000"), ("Bob", "Marketing", "60000")]
        calculateAverageSalary header rows `shouldSatisfy` (\salary -> salary >= 55000 && salary <= 57500)

    context "with an empty CSV file" $ do
      it "should handle empty list" $ do
        let header = CsvHeader ["Name", "Department", "Salary"]
        let rows = []
        calculateAverageSalary header rows `shouldBe` Left "CSV file is empty"

    context "with invalid CSV file" $ do
      it "should handle missing salary value" $ do
        let header = CsvHeader ["Name", "Department", "Salary"]
        let rows = [("Alice", "Engineering")]
        calculateAverageSalary header rows `shouldBe` Left "Missing salary value in row"

      it "should handle invalid salary value" $ do
        let header = CsvHeader ["Name", "Department", "Salary"]
        let rows = [("Alice", "Engineering", "abc")]
        calculateAverageSalary header rows `shouldBe` Left "Invalid salary value"

    context "with invalid header" $ do
      it "should handle missing salary column" $ do
        let header = CsvHeader ["Name", "Department"]
        let rows = [("Alice", "Engineering", "50000")]
        calculateAverageSalary header rows `shouldBe` Left "Missing salary column in header"