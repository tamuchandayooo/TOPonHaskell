module ListProcessingSpec (spec) where

import ListProcessing
import Test.Hspec

spec :: Spec
spec = do
  describe "sortList" $ do
    it "sorts a list of integers in ascending order" $ do
      sortList [3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5] `shouldBe` [1, 1, 2, 3, 3, 4, 5, 5, 5, 6, 9]
    it "handles an empty list" $ do
      sortList [] `shouldBe` []
    it "sorts a list of floats in ascending order" $ do
      sortList [3.14, 2.71, 1.41] `shouldBe` [1.41, 2.71, 3.14]

  describe "removeDuplicates" $ do
    it "removes duplicate elements while preserving the first occurrence order" $ do
      removeDuplicates [1, 2, 2, 3, 4, 4, 5] `shouldBe` [1, 2, 3, 4, 5]
    it "handles an empty list" $ do
      removeDuplicates [] `shouldBe` []
    it "removes all duplicates from a list" $ do
      removeDuplicates [1, 1, 1, 1] `shouldBe` [1]

  describe "findElement" $ do
    it "finds an element in the list" $ do
      findElement 3 [1, 2, 3, 4, 5] `shouldBe` True
    it "returns False if the element is not in the list" $ do
      findElement 6 [1, 2, 3, 4, 5] `shouldBe` False
    it "handles an empty list" $ do
      findElement 3 [] `shouldBe` False

  describe "countOccurrences" $ do
    it "counts occurrences of an element in the list" $ do
      countOccurrences 3 [1, 2, 3, 4, 3, 5] `shouldBe` 2
    it "returns 0 if the element is not in the list" $ do
      countOccurrences 6 [1, 2, 3, 4, 5] `shouldBe` 0
    it "handles an empty list" $ do
      countOccurrences 3 [] `shouldBe` 0

  describe "splitIntoChunks" $ do
    it "splits a list into chunks of a requested positive size" $ do
      splitIntoChunks 3 [1, 2, 3, 4, 5, 6, 7] `shouldBe` [[1, 2, 3], [4, 5, 6], [7]]
    it "handles an empty list" $ do
      splitIntoChunks 3 [] `shouldBe` []
    it "splits a list into chunks of a size greater than the list length" $ do
      splitIntoChunks 5 [1, 2, 3, 4, 5] `shouldBe` [[1, 2, 3, 4, 5]]
    it "splits a list into chunks of size 1" $ do
      splitIntoChunks 1 [1, 2, 3, 4, 5] `shouldBe` [[1], [2], [3], [4], [5]]