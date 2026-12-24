module CsvParserSpec (spec) where

import Test.Hspec
import CsvParser

spec :: Spec
spec = do
  describe "parseCsvFile" $ do
    context "Given a valid CSV file path" $ do
      it "parses the file correctly" $ do
        let filePath = "test.csv"
        let expected = Right (header, rows)
        parseCsvFile filePath `shouldReturn` expected

    context "Given an invalid CSV file path" $ do
      it "returns an error" $ do
        let filePath = "invalid.csv"
        parseCsvFile filePath `shouldReturn` Left "Error parsing file"

  describe "validateHeader" $ do
    context "Given a valid header" $ do
      it "returns True" $ do
        let header = ["Name", "Position", "Salary"]
        validateHeader header `shouldReturn` True

    context "Given an invalid header" $ do
      it "returns False" $ do
        let header = ["Name", "Position"]
        validateHeader header `shouldReturn` False

  describe "validateRow" $ do
    context "Given a valid row" $ do
      it "returns True" $ do
        let header = ["Name", "Position", "Salary"]
        let row = ["John Doe", "Developer", "50000"]
        validateRow header row `shouldReturn` True

    context "Given an invalid row" $ do
      it "returns False" $ do
        let header = ["Name", "Position", "Salary"]
        let row = ["John Doe", "Developer"]
        validateRow header row `shouldReturn` False

  describe "filterByDepartment" $ do
    context "Given a valid department and rows" $ do
      it "filters correctly" $ do
        let header = ["Name", "Position", "Department", "Salary"]
        let rows = [
            ["John Doe", "Developer", "Engineering", "50000"],
            ["Jane Smith", "Designer", "Engineering", "40000"],
            ["Sam Johnson", "Manager", "Marketing", "60000"]
          ]
        let department = "Engineering"
        let expected = [
            ["John Doe", "Developer", "Engineering", "50000"],
            ["Jane Smith", "Designer", "Engineering", "40000"]
          ]
        filterByDepartment header department rows `shouldReturn` expected

    context "Given an invalid department" $ do
      it "returns an empty list" $ do
        let header = ["Name", "Position", "Department", "Salary"]
        let rows = [
            ["John Doe", "Developer", "Engineering", "50000"],
            ["Jane Smith", "Designer", "Marketing", "40000"],
            ["Sam Johnson", "Manager", "Marketing", "60000"]
          ]
        let department = "Finance"
        filterByDepartment header department rows `shouldReturn` []

  describe "calculateAverageSalary" $ do
    context "Given valid rows" $ do
      it "calculates the average correctly" $ do
        let header = ["Name", "Position", "Department", "Salary"]
        let rows = [
            ["John Doe", "Developer", "Engineering", "50000"],
            ["Jane Smith", "Designer", "Engineering", "40000"],
            ["Sam Johnson", "Manager", "Marketing", "60000"]
          ]
        let expected = Right 50000
        calculateAverageSalary header rows `shouldReturn` expected

    context "Given no rows" $ do
      it "returns an error" $ do
        let header = ["Name", "Position", "Department", "Salary"]
        let rows = []
        calculateAverageSalary header rows `shouldReturn` Left "No rows to calculate average"

  describe "writeReportToFile" $ do
    context "Given a valid header and rows" $ do
      it "writes the report correctly" $ do
        let header = ["Name", "Position", "Salary"]
        let rows = [
            ["John Doe", "Developer", "50000"],
            ["Jane Smith", "Designer", "40000"],
            ["Sam Johnson", "Manager", "60000"]
          ]
        let filePath = "report.csv"
        writeReportToFile filePath header rows `shouldReturn` Right True

    context "Given an invalid file path" $ do
      it "returns an error" $ do
        let header = ["Name", "Position", "Salary"]
        let rows = [
            ["John Doe", "Developer", "50000"],
            ["Jane Smith", "Designer", "40000"],
            ["Sam Johnson", "Manager", "60000"]
          ]
        let filePath = "invalid.csv"
        writeReportToFile filePath header rows `shouldReturn` Left "Error writing to file"