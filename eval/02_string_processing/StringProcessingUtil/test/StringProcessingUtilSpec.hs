module StringProcessingUtilSpec (spec) where

import Test.Hspec
import StringProcessingUtil

spec :: Spec
spec = do

  describe "reverse" $ do
    it "reverses an empty string" $ reverse "" `shouldBe` ""
    it "reverses a single character string" $ reverse "a" `shouldBe` "a"
    it "reverses a longer string" $ reverse "hello" `shouldBe` "olleh"

  describe "toUpperCase" $ do
    it "converts an empty string to uppercase" $ toUpperCase "" `shouldBe` ""
    it "converts a single character string to uppercase" $ toUpperCase "a" `shouldBe` "A"
    it "converts a longer string to uppercase" $ toUpperCase "hello" `shouldBe` "HELLO"

  describe "toLowerCase" $ do
    it "converts an empty string to lowercase" $ toLowerCase "" `shouldBe` ""
    it "converts a single character string to lowercase" $ toLowerCase "A" `shouldBe` "a"
    it "converts a longer string to lowercase" $ toLowerCase "HELLO" `shouldBe` "hello"

  describe "split" $ do
    it "splits an empty string using a delimiter" $ split "" ',' `shouldBe` []
    it "splits a string using a delimiter" $ split "a,b,c" ',' `shouldBe` ["a", "b", "c"]
    it "splits a string using a delimiter that is not present" $ split "hello world" 'x' `shouldBe` ["hello world"]

  describe "join" $ do
    it "joins an empty list of strings with a delimiter" $ join [] ',' `shouldBe` ""
    it "joins a list of strings with a delimiter" $ join ["a", "b", "c"] ',' `shouldBe` "a,b,c"
    it "joins a list of strings with a delimiter that is not present" $ join ["hello", "world"] 'x' `shouldBe` "helloxworld"

  describe "replace" $ do
    it "replaces an empty substring in a string" $ replace "" "a" "b" `shouldBe` ""
    it "replaces all occurrences of a substring in a string" $ replace "abab" "a" "c" `shouldBe` "cbcbb"
    it "replaces no occurrences of a substring in a string" $ replace "hello world" "x" "y" `shouldBe` "hello world"

  describe "countChars" $ do
    it "counts characters in an empty string" $ countChars "" `shouldBe` 0
    it "counts characters in a single character string" $ countChars "a" `shouldBe` 1
    it "counts characters in a longer string" $ countChars "hello world" `shouldBe` 11