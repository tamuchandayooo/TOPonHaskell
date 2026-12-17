module CSVProcessorSpec (spec) where

import CSVProcessor
import Test.Hspec

spec :: Spec
spec = do
  describe "CSVReader Module" $ do
    describe "readCSVFile" $ do
      it "should read a CSV file and parse it into CSVData" $ do
        readCSVFile "path/to/csv/file.csv" `shouldSatisfy` isRight
      it "should handle quoted fields correctly" $ do
        readCSVFile "path/to/csv/file.csv" `shouldSatisfy` (`unwrap` . either id id)
      it "should return an error if the file does not exist" $ do
        readCSVFile "nonexistent-file.csv" `shouldSatisfy` (`unwrap` . either (`==` "File not found") (`==` "Error reading file"))
    describe "parseRow" $ do
      it "should parse a single row into a record" $ do
        parseRow "field1,field2,field3" "value1,value2,value3" `shouldSatisfy` isRight
      it "should handle quoted fields" $ do
        parseRow "\"field1\",field2,\"field3\"" "\"value1\",\"value2\",\"value3\"" `shouldSatisfy` isRight
    describe "parseRowWithError" $ do
      it "should parse a single row and return an Either, with an error if parsing fails" $ do
        parseRowWithError "field1,field2,field3" "value1,value2,value3" `shouldSatisfy` (`unwrap` . either (`==` "Error parsing row") (`==` "value1,value2,value3"))

  describe "CSVUtils Module" $ do
    describe "splitFields" $ do
      it "should split a string into fields, handling quoted fields" $ do
        splitFields "field1,field2,\"field3,field4\",field5" `shouldSatisfy` (`==` ["field1", "field2", "field3,field4", "field5"])
      it "should handle empty fields" $ do
        splitFields ",field2,,field3," `shouldSatisfy` (`==` ["", "field2", "", "field3", ""])
    describe "trimField" $ do
      it "should trim whitespace from a field" $ do
        trimField "   field   " `shouldSatisfy` (`==` "field")

  describe "CSVWriter Module" $ do
    describe "writeCSVFile" $ do
      it "should write CSV data to a file" $ do
        writeCSVFile "path/to/output/file.csv" (CSVData []) `shouldReturn` ()

  describe "CSVProcessor Module" $ do
    describe "processCSVFile" $ do
      it "should process a CSV file, including reading, filtering, and writing" $ do
        processCSVFile "path/to/csv/file.csv" Nothing "output" (CSVData []) `shouldReturn` (0, Nothing)
      it "should handle filtering with a pattern" $ do
        processCSVFile "path/to/csv/file.csv" (Just "pattern") "output" (CSVData []) `shouldReturn` (0, Nothing)