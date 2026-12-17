module AcceptanceTestSpec (spec) where

import Test.Hspec
import CSVReader
import CSVUtils
import CSVWriter
import CSVProcessor

spec :: Spec
spec = do
  describe "CSVReader" $ do
    describe "readCSVFile" $ do
      it "should parse a valid CSV file" $ do
        let filePath = "test.csv"
        let parsedData = readCSVFile filePath
        parsedData `shouldSatisfy` \data -> not (null data)

      it "should handle quoted fields" $ do
        let filePath = "test_quoted.csv"
        let parsedData = readCSVFile filePath
        let row = head parsedData
        let field = head row
        field `shouldContain` "\""

  describe "CSVUtils" $ do
    describe "splitFields" $ do
      it "should split a CSV row into fields" $ do
        let row = "field1, \"field2\", \"field 3\", field4"
        let fields = splitFields row
        fields `shouldEqual` ["field1", "field2", "field 3", "field4"]

    describe "trimField" $ do
      it "should trim whitespace from a field" $ do
        let field = "  field  "
        let trimmedField = trimField field
        trimmedField `shouldBe` "field"

  describe "CSVWriter" $ do
    describe "writeCSVFile" $ do
      it "should write CSV data to a file" $ do
        let filePath = "output.csv"
        let data = [["field1", "field2"], ["field3", "field4"]]
        writeCSVFile filePath data
        doesFileExist filePath `shouldReturn` True

  describe "CSVProcessor" $ do
    describe "processCSVFile" $ do
      it "should process a CSV file and return the number of processed rows" $ do
        let filePath = "test.csv"
        let filterCondition = Just "field1"
        let outputFilePath = "output.csv"
        let expectedCount = 10
        let (count, error) = processCSVFile filePath filterCondition outputFilePath
        count `shouldEqual` expectedCount
        error `shouldNotBe` Nothing

      it "should return an error if the input file cannot be read" $ do
        let filePath = "nonexistent.csv"
        let filterCondition = Just "field1"
        let outputFilePath = "output.csv"
        let (count, error) = processCSVFile filePath filterCondition outputFilePath
        count `shouldEqual` 0
        error `shouldSatisfy` \e -> "Error reading file" `isInfixOf` e