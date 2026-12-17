module CSVUtilsSpec (spec) where

import Test.Hspec
import CSVUtils

spec :: Spec
spec = do

  describe "splitFields" $ do
    it "handles simple CSV strings" $ do
      splitFields "field1,field2,field3" `shouldBe` ["field1", "field2", "field3"]
    it "handles quoted fields" $ do
      splitFields "\"field1\",field2,\"field3\"" `shouldBe` ["field1", "field2", "field3"]
    it "handles multiple consecutive commas" $ do
      splitFields "field1,,field2" `shouldBe` ["field1", "", "field2"]
    it "handles empty strings" $ do
      splitFields ",field1,,field2," `shouldBe` ["", "field1", "", "field2", ""]
    it "handles single quotes" $ do
      splitFields "'field1','field2','field3'" `shouldBe` ["field1", "field2", "field3"]
    it "handles empty quoted strings" $ do
      splitFields "\"\",field1,,field2,\"\"" `shouldBe` ["", "field1", "", "field2", ""]

  describe "trimField" $ do
    it "removes leading whitespace" $ do
      trimField "   field1" `shouldBe` "field1"
    it "removes trailing whitespace" $ do
      trimField "field1   " `shouldBe` "field1"
    it "removes both leading and trailing whitespace" $ do
      trimField "   field1   " `shouldBe` "field1"
    it "removes multiple spaces" $ do
      trimField "  field1    " `shouldBe` "field1"
    it "does not remove spaces within the field" $ do
      trimField "field 1" `shouldBe` "field 1"
    it "removes leading and trailing newlines" $ do
      trimField "\nfield1\n" `shouldBe` "field1"
    it "removes multiple newlines" $ do
      trimField "\n\nfield1\n\n" `shouldBe` "field1"
    it "removes both leading and trailing newlines" $ do
      trimField "\n\nfield1\n\n\n" `shouldBe` "field1"