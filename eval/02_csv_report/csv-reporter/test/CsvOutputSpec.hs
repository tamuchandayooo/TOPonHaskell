module CsvOutputSpec (spec) where

import CsvOutput
import Test.Hspec

spec :: Spec
spec = do
  describe "writeReportToFile" $ do
    context "Given a valid CSV header and rows" $ do
      it "should write to file successfully" $ do
        let header = ["Name", "Department", "Salary"]
        let rows = [
          ["Alice", "Engineering", "100000"],
          ["Bob", "Marketing", "80000"]
        ]
        result <- writeReportToFile "test.csv" header rows
        result `shouldBe` Right True

    context "Given a valid CSV header but invalid rows" $ do
      it "should not write to file and return error" $ do
        let header = ["Name", "Department", "Salary"]
        let rows = [
          ["Alice", "Engineering", "100000"],
          ["Bob", "Marketing", "80000"],
          ["Charlie", "HR", "0"]
        ]
        result <- writeReportToFile "test.csv" header rows
        result `shouldBe` Left "Invalid row: Salary must be greater than zero"

    context "Given an invalid CSV header" $ do
      it "should not write to file and return error" $ do
        let header = ["Name", "Department", "Salary", "Invalid"]
        let rows = [
          ["Alice", "Engineering", "100000", "10"]
        ]
        result <- writeReportToFile "test.csv" header rows
        result `shouldBe` Left "Invalid header: Invalid"

    context "Given a file that already exists" $ do
      it "should overwrite the file and return success" $ do
        let header = ["Name", "Department", "Salary"]
        let rows = [
          ["Alice", "Engineering", "100000"],
          ["Bob", "Marketing", "80000"]
        ]
        writeReportToFile "test.csv" header rows
        result <- writeReportToFile "test.csv" header rows
        result `shouldBe` Right True