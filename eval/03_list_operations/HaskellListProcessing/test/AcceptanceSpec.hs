module AcceptanceTestSpec (spec) where

import Test.Hspec
import ListProcessing

spec :: Spec
spec = do
  describe "sortList" $ do
    context "When sorting a list of integers" $ do
      it "returns a sorted list of integers in ascending order" $ do
        sortList [3, 1, 4, 1, 5, 9] `shouldBe` [1, 1, 3, 4, 5, 9]
      it "returns an empty list when given an empty list" $ do
        sortList [] `shouldBe` []
      it "returns a list with one element when given a single element list" $ do
        sortList [7] `shouldBe` [7]

  describe "removeDuplicates" $ do
    context "When removing duplicates from a list of integers" $ do
      it "removes duplicate elements while preserving the first occurrence order" $ do
        removeDuplicates [3, 1, 4, 1, 5, 9] `shouldBe` [3, 1, 4, 5, 9]
      it "removes all duplicates when given a list with all identical elements" $ do
        removeDuplicates [4, 4, 4, 4] `shouldBe` [4]
      it "removes duplicates from a list with negative numbers" $ do
        removeDuplicates [-2, 3, -2, 1, -2] `shouldBe` [-2, 3, 1]

  describe "findElement" $ do
    context "When finding an element in a list of integers" $ do
      it "returns True if the element is found in the list" $ do
        findElement 5 [1, 2, 3, 4, 5] `shouldBe` True
      it "returns False if the element is not found in the list" $ do
        findElement 6 [1, 2, 3, 4, 5] `shouldBe` False
      it "returns True if the element is the first occurrence in the list" $ do
        findElement 1 [1, 2, 3, 4, 5] `shouldBe` True

  describe "countOccurrences" $ do
    context "When counting occurrences of an element in a list of integers" $ do
      it "returns the count of an element in the list" $ do
        countOccurrences 2 [1, 2, 3, 2, 2, 4] `shouldBe` 3
      it "returns 0 if the element is not found in the list" $ do
        countOccurrences 5 [1, 2, 3, 4, 5] `shouldBe` 0
      it "returns the count of the first occurrence of an element" $ do
        countOccurrences 1 [1, 2, 3, 2, 2, 4] `shouldBe` 1

  describe "splitIntoChunks" $ do
    context "When splitting a list of integers into chunks of a requested size" $ do
      it "splits a list into chunks of the specified size" $ do
        splitIntoChunks 2 [1, 2, 3, 4, 5, 6] `shouldBe` [[1, 2], [3, 4], [5, 6]]
      it "returns a single chunk if the list size is less than the chunk size" $ do
        splitIntoChunks 5 [1, 2, 3] `shouldBe` [[1, 2, 3]]
      it "returns an empty list if the list is empty" $ do
        splitIntoChunks 2 [] `shouldBe` []