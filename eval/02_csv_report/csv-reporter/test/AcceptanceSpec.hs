module AcceptanceTestSpec (spec) where

import Test.Hspec
import CsvParser
import CsvFilter
import CsvSummary
import CsvOutput

spec :: Spec
spec = do

  describe "CSV Parser" $ do
    context "parseCsvFile" $ do
      it "parses a valid CSV file correctly" $ do
        let csvContent = "Name,Department,Salary\nAlice,Engineering,100000\nBob,Marketing,80000"
        let expectedHeader = ["Name", "Department", "Salary"]
        let expectedRows = [("Alice", "Engineering", 100000), ("Bob", "Marketing", 80000)]
        result <- parseCsvFile "test.csv"
        result `shouldBe` Right (expectedHeader, expectedRows)

      it "returns an error for a missing file" $ do
        result <- parseCsvFile "nonexistent.csv"
        result `shouldBe` Left "Error opening file"

  describe "CSV Filter" $ do
    context "filterByDepartment" $ do
      it "filters by department correctly" $ do
        let header = ["Name", "Department", "Salary"]
        let rows = [("Alice", "Engineering", 100000), ("Bob", "Marketing", 80000)]
        let filteredRows = filterByDepartment header "Engineering" rows
        filteredRows `shouldBe` [("Alice", "Engineering", 100000)]

  describe "CSV Summary" $ do
    context "calculateAverageSalary" $ do
      it "calculates the average salary correctly" $ do
        let header = ["Name", "Department", "Salary"]
        let rows = [("Alice", "Engineering", 100000), ("Bob", "Marketing", 80000)]
        let average <- calculateAverageSalary header rows
        average `shouldBe` 90000.0

  describe "CSV Output" $ do
    context "writeReportToFile" $ do
      it "writes a report to a file correctly" $ do
        let header = ["Name", "Department", "Salary"]
        let rows = [("Alice", "Engineering", 100000), ("Bob", "Marketing", 80000)]
        let result <- writeReportToFile "output.csv" header rows
        result `shouldBe` Right True