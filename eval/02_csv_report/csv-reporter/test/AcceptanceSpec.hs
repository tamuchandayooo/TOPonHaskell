module AcceptanceTestSpec (spec) where

import Test.Hspec
import CsvParser
import CsvFilter
import CsvSummary
import CsvOutput

spec :: Spec
spec = do
  describe "CsvParser" $ do
    context "parseCsvFile" $ do
      it "should parse a simple CSV file" $ do
        parseCsvFile "test.csv" `shouldSatisfy` isRight
      it "should handle missing values" $ do
        parseCsvFile "test_missing_values.csv" `shouldSatisfy` isRight
      it "should handle invalid file paths" $ do
        parseCsvFile "invalid_file.csv" `shouldSatisfy` isLeft

  describe "CsvFilter" $ do
    context "filterByDepartment" $ do
      it "should filter by department" $ do
        let (Right (header, rows)) = parseCsvFile "test.csv"
        let filteredRows = filterByDepartment header "Sales" rows
        filteredRows `shouldContain` ["Sales", "Sales"]

  describe "CsvSummary" $ do
    context "calculateAverageSalary" $ do
      it "should calculate the average salary" $ do
        let (Right (header, rows)) = parseCsvFile "test.csv"
        let averageSalary = calculateAverageSalary header rows
        averageSalary `shouldBe` 50000.0

  describe "CsvOutput" $ do
    context "writeReportToFile" $ do
      it "should write a report to a file" $ do
        let (Right (header, rows)) = parseCsvFile "test.csv"
        let result = writeReportToFile "report.csv" header rows
        result `shouldSatisfy` isRight