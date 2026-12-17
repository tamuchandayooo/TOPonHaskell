module CoreSpec (spec) where

import Test.Hspec
import Core
import qualified Data.Maybe as Maybe

spec :: Spec
spec = do
  describe "isLeapYear" $ do
    it "should return False for non-leap years" $ do
      isLeapYear 2021 `shouldBe` False
    it "should return True for leap years" $ do
      isLeapYear 2020 `shouldBe` True
      isLeapYear 2000 `shouldBe` True

  describe "isValidDate" $ do
    it "should return True for valid dates" $ do
      isValidDate (Date 2021 12 31) `shouldBe` True
      isValidDate (Date 2021 01 01) `shouldBe` True
    it "should return False for invalid dates" $ do
      isValidDate (Date 2021 02 29) `shouldBe` False
      isValidDate (Date 2021 13 01) `shouldBe` False
      isValidDate (Date 2021 00 01) `shouldBe` False

  describe "nextDate" $ do
    it "should return the next day for a valid date" $ do
      nextDate (Date 2021 12 31) `shouldBe` Date 2022 1 1
    it "should wrap around to the next month if the day is the last day" $ do
      nextDate (Date 2021 12 30) `shouldBe` Date 2022 1 1

  describe "dayOfWeek" $ do
    it "should return the correct day of the week for a given date" $ do
      dayOfWeek (Date 2021 12 31) `shouldBe` Saturday
      dayOfWeek (Date 2021 01 01) `shouldBe` Monday

  describe "dayDifference" $ do
    it "should return the number of days between two dates" $ do
      dayDifference (Date 2021 12 31) (Date 2022 1 1) `shouldBe` 1
      dayDifference (Date 2021 01 01) (Date 2021 12 31) `shouldBe` 364