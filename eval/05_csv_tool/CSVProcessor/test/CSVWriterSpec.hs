module CSVWriterSpec (spec) where

import Test.Hspec

import CSVWriter
import CSVReader

spec :: Spec
spec = do
  describe "CSVWriter" $ do
    context "writeCSVFile" $ do
      it "writes simple CSV data to a file" $ do
        let data = CSVData ["Name", "Age"]
                     [("Alice", "30"),
                      ("Bob", "25")]
        writeCSVFile "output.csv" data `shouldBe` ()
        readFile "output.csv" `shouldContain` "Name,Age\nAlice,30\nBob,25\n"

      it "handles quoted fields" $ do
        let data = CSVData ["Name", "Email"]
                     [("John Doe", "\"john.doe@example.com\""),
                      ("Jane \"Smith\"", "\"jane.smith@example.com\"")]
        writeCSVFile "output.csv" data `shouldBe` ()
        readFile "output.csv" `shouldContain` "Name,Email\nJohn Doe,\"john.doe@example.com\"\nJane \"Smith\",\"jane.smith@example.com\"\n"

      it "handles empty fields" $ do
        let data = CSVData ["Name", "Age"]
                     [("Alice", ""),
                      ("Bob", "25")]
        writeCSVFile "output.csv" data `shouldBe` ()
        readFile "output.csv" `shouldContain` "Name,Age\nAlice,,\nBob,25\n"

    context "CSVData" $ do
      it "creates a CSVData instance with correct fields and rows" $ do
        let csvData = CSVData ["Name", "Age"]
                           [("Alice", "30"),
                            ("Bob", "25")]
        fields csvData `shouldBe` ["Name", "Age"]
        rows csvData `shouldBe` [("Alice", "30"), ("Bob", "25")]

      it "creates an empty CSVData instance" $ do
        let csvData = CSVData [] []
        fields csvData `shouldBe` []
        rows csvData `shouldBe` []

    context "writeCSVFile" $ do
      it "writes CSV data to a file with no errors" $ do
        let data = CSVData ["Name", "Age"]
                     [("Alice", "30"),
                      ("Bob", "25")]
        writeCSVFile "output.csv" data `shouldBe` ()

      it "handles errors gracefully" $ do
        writeFile "non-existent-file.csv" "" `shouldThrow` (== True) (IOError "non-existent-file.csv" ReadError Nothing Nothing)
        handleException (writeCSVFile "non-existent-file.csv" (CSVData [] [])) (\_ -> True) `shouldBe` True