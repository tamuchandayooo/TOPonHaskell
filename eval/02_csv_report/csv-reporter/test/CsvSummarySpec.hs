module CsvSummarySpec (spec) where

import CsvSummary
import Test.Hspec

spec :: Spec
spec = do
  describe "calculateAverageSalary" $ do
    context "when provided a CSV file with valid data" $ do
      it "returns the average salary as a double" $ do
        let filePath = "path/to/valid/csvfile.csv"
        let expectedSalary = 50000.0
        let result = calculateAverageSalary exampleHeader exampleRows
        result `shouldSatisfy` (\(Right avg) -> avg == expectedSalary)

    context "when the CSV file is empty" $ do
      it "returns an error message" $ do
        let filePath = "path/to/empty/csvfile.csv"
        let result = calculateAverageSalary exampleHeader []
        result `shouldSatisfy` (\(Left errMsg) -> errMsg == "CSV file is empty")
        
    context "when the CSV file is invalid" $ do
      it "returns an error message" $ do
        let filePath = "path/to/invalid/csvfile.csv"
        let result = calculateAverageSalary exampleHeader exampleRows
        result `shouldSatisfy` (\(Left errMsg) -> errMsg == "Invalid data format in CSV file")