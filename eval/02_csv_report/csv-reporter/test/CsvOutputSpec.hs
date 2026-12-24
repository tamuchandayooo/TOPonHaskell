module CsvOutputSpec (spec) where

import CsvOutput
import Test.Hspec

spec :: Spec
spec = do
  describe "writeReportToFile" $ do
    context "When the file path is valid and the data is not empty" $ do
      it "should write the CSV report to the file" $ do
        let header = CsvHeader ["Name", "Age", "Department", "Salary"]
        let data = [CsvRow ["Alice", "30", "Engineering", "70000.0"], CsvRow ["Bob", "25", "Marketing", "50000.0"]]
        let filePath = "output.csv"
        result <- writeReportToFile filePath header data
        result `shouldReturn` Right True

    context "When the file path is invalid" $ do
      it "should return an error" $ do
        let header = CsvHeader ["Name", "Age", "Department", "Salary"]
        let data = [CsvRow ["Alice", "30", "Engineering", "70000.0"], CsvRow ["Bob", "25", "Marketing", "50000.0"]]
        let filePath = "invalid_file_path.csv"
        result <- writeReportToFile filePath header data
        result `shouldReturn` Left "Error: File path is invalid"

    context "When the data is empty" $ do
      it "should return an error" $ do
        let header = CsvHeader ["Name", "Age", "Department", "Salary"]
        let data = []
        let filePath = "output.csv"
        result <- writeReportToFile filePath header data
        result `shouldReturn` Left "Error: No data to write"