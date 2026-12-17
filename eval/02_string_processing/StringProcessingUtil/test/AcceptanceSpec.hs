module AcceptanceTestSpec (spec) where

import Test.Hspec
import qualified StringProcessingUtil as SP

spec :: Spec
spec = do
  describe "StringProcessingUtil module" $ do
    context "reverse function" $ do
      describe "normal cases" $ do
        it "should reverse an empty string" $ do
          SP.reverse "" `shouldBe` ""
        it "should reverse a single character string" $ do
          SP.reverse "a" `shouldBe` "a"
        it "should reverse a multi-character string" $ do
          SP.reverse "hello" `shouldBe` "olleh"
      context "boundary cases" $ do
        it "should reverse a string with leading and trailing spaces" $ do
          SP.reverse "  hello  " `shouldBe` "  olleh  "
    context "toUpperCase function" $ do
      describe "normal cases" $ do
        it "should convert a lowercase string to uppercase" $ do
          SP.toUpperCase "hello" `shouldBe` "HELLO"
        it "should convert an empty string to uppercase" $ do
          SP.toUpperCase "" `shouldBe` ""
      context "boundary cases" $ do
        it "should convert a string with mixed case to uppercase" $ do
          SP.toUpperCase "HeLLo" `shouldBe` "HELLO"
    context "toLowerCase function" $ do
      describe "normal cases" $ do
        it "should convert an uppercase string to lowercase" $ do
          SP.toLowerCase "HELLO" `shouldBe` "hello"
        it "should convert an empty string to lowercase" $ do
          SP.toLowerCase "" `shouldBe` ""
      context "boundary cases" $ do
        it "should convert a string with mixed case to lowercase" $ do
          SP.toLowerCase "HeLLo" `shouldBe` "hello"
    context "split function" $ do
      describe "normal cases" $ do
        it "should split an empty string by a character" $ do
          SP.split "" ',' `shouldBe` []
        it "should split a string by a character that is not in the string" $ do
          SP.split "hello" 'x' `shouldBe` ["hello"]
        it "should split a string by a character that is in the string" $ do
          SP.split "hello world" ' ' `shouldBe` ["hello", "world"]
      context "boundary cases" $ do
        it "should split a string by a space that is at the start" $ do
          SP.split " hello" ' ' `shouldBe` ["", "hello"]
        it "should split a string by a space that is at the end" $ do
          SP.split "hello " ' ' `shouldBe` ["hello", ""]
    context "join function" $ do
      describe "normal cases" $ do
        it "should join an empty list by a character" $ do
          SP.join [] ',' `shouldBe` ""
        it "should join a list by a character that is not in the string" $ do
          SP.join ["hello"] 'x' `shouldBe` "hello"
        it "should join a list by a character that is in the string" $ do
          SP.join ["hello", "world"] ' ' `shouldBe` "hello world"
      context "boundary cases" $ do
        it "should join a list by a space that is at the start" $ do
          SP.join [" hello"] ' ' `shouldBe` " hello"
        it "should join a list by a space that is at the end" $ do
          SP.join ["hello ", "world"] ' ' `shouldBe` "hello  world"
    context "replace function" $ do
      describe "normal cases" $ do
        it "should replace all occurrences of a substring in a string" $ do
          SP.replace "hello world" "world" "everyone" `shouldBe` "hello everyone"
        it "should not replace a substring if it is not in the string" $ do
          SP.replace "hello world" "everyone" "world" `shouldBe` "hello world"
        it "should replace multiple occurrences of a substring in a string" $ do
          SP.replace "hello world world" "world" "everyone" `shouldBe` "hello everyone everyone"
      context "boundary cases" $ do
        it "should replace a substring that is at the start of the string" $ do
          SP.replace "world hello" "world" "everyone" `shouldBe` "everyone hello"
        it "should replace a substring that is at the end of the string" $ do
          SP.replace "hello world" "world" "everyone" `shouldBe` "hello everyone"
    context "countChars function" $ do
      describe "normal cases" $ do
        it "should count the number of characters in an empty string" $ do
          SP.countChars "" `shouldBe` 0
        it "should count the number of characters in a single character string" $ do
          SP.countChars "a" `shouldBe` 1
        it "should count the number of characters in a multi-character string" $ do
          SP.countChars "hello" `shouldBe` 5
      context "boundary cases" $ do
        it "should count the number of characters in a string with leading and trailing spaces" $ do
          SP.countChars "  hello  " `shouldBe` 8