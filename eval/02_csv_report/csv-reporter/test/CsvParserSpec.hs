module CsvParserSpec (spec) where

import Test.Hspec
import CsvParser

spec :: Spec
spec = do
  describe "parseCsvFile" $ do
    it "parses a valid CSV file successfully" $ do
      parseCsvFile "test.csv" `shouldSatisfy` \result -> case result of
        Left _ -> False
        Right (header, rows) -> length header > 0 && length rows > 0

    it "handles invalid CSV file by returning an error" $ do
      parseCsvFile "invalid.csv" `shouldSatisfy` \result -> case result of
        Left err -> not (null err)
        Right _ -> False

  describe "validateHeader" $ do
    it "validates a valid header" $ do
      let header = ["Name", "Department", "Salary"]
      validateHeader header `shouldBe` Right True

    it "invalidates an empty header" $ do
      let header = []
      validateHeader header `shouldBe` Right False

    it "invalidates a header with missing values" $ do
      let header = ["Name", "", "Salary"]
      validateHeader header `shouldBe` Right False

  describe "validateRow" $ do
    it "validates a valid row" $ do
      let header = ["Name", "Department", "Salary"]
      let row = ["Alice", "Sales", "50000"]
      validateRow header row `shouldBe` Right True

    it "invalidates a row with missing values" $ do
      let header = ["Name", "Department", "Salary"]
      let row = ["Alice", "", "50000"]
      validateRow header row `shouldBe` Right False

    it "invalidates a row with incorrect type" $ do
      let header = ["Name", "Department", "Salary"]
      let row = ["Alice", "Sales", "abc"]
      validateRow header row `shouldBe` Left "Invalid Salary value"

  describe "filterByDepartment" $ do
    it "filters rows by department name" $ do
      let header = ["Name", "Department", "Salary"]
      let rows = [
        ["Alice", "Sales", "50000"],
        ["Bob", "Engineering", "60000"],
        ["Charlie", "Sales", "70000"]
      ]
      filterByDepartment header "Sales" rows `shouldBe` [
        ["Alice", "Sales", "50000"],
        ["Charlie", "Sales", "70000"]
      ]

  describe "calculateAverageSalary" $ do
    it "calculates the average salary" $ do
      let header = ["Name", "Department", "Salary"]
      let rows = [
        ["Alice", "Sales", "50000"],
        ["Bob", "Engineering", "60000"],
        ["Charlie", "Sales", "70000"]
      ]
      calculateAverageSalary header rows `shouldBe` Right 60000

    it "handles an empty list of rows" $ do
      let header = ["Name", "Department", "Salary"]
      calculateAverageSalary header [] `shouldBe` Right 0

    it "handles rows with invalid salary values" $ do
      let header = ["Name", "Department", "Salary"]
      let rows = [
        ["Alice", "Sales", "abc"],
        ["Bob", "Engineering", "60000"],
        ["Charlie", "Sales", "70000"]
      ]
      calculateAverageSalary header rows `shouldBe` Left "Invalid Salary value"

  describe "writeReportToFile" $ do
    it "writes a report to a file successfully" $ do
      let header = ["Name", "Department", "Salary"]
      let rows = [
        ["Alice", "Sales", "50000"],
        ["Bob", "Engineering", "60000"],
        ["Charlie", "Sales", "70000"]
      ]
      writeReportToFile "report.csv" header rows `shouldBe` Right True