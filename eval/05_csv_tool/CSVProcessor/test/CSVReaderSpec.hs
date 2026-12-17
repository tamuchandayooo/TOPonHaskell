module CSVReaderSpec (spec) where

import Test.Hspec
import qualified CSVReader as CR

spec :: Spec
spec = do
  describe "CSVReader Module" $ do
    describe "readCSVFile" $ do
      it "reads a CSV file and parses it into CSVData" $ do
        let filePath = "test.csv"
        result <- CR.readCSVFile filePath
        result `shouldBe` expectedCSVData
      where
        expectedCSVData = CSVData [] []

    describe "parseRow" $ do
      it "parses a single row into a record" $ do
        let row = "Name,Age,Email"
        let header = "Name,Age,Email"
        result <- CR.parseRow row header
        result `shouldBe` CSVRow "Name" "Age" "Email"

    describe "parseRowWithError" $ do
      it "parses a single row and returns an Either, with an error if parsing fails" $ do
        let row = "Name,Age,Email"
        let header = "Name,Age,Email"
        result <- CR.parseRowWithError row header
        result `shouldBe` Right (CSVRow "Name" "Age" "Email")

    describe "splitFields" $ do
      it "splits a string into fields, handling quoted fields" $ do
        let str = "\"Name, Age\";Email"
        result <- CR.splitFields str
        result `shouldBe` ["Name, Age", "Email"]

    describe "trimField" $ do
      it "trims whitespace from a field" $ do
        let field = "  Name  "
        result <- CR.trimField field
        result `shouldBe` "Name"