module AcceptanceTestSpec (spec) where

import Test.Hspec
import DateTimeUtility.Core
import Data.Time.Calendar (toCalendarDate, fromCalendarDate, Day, Month(..), Year)

spec :: Spec
spec = do
  describe "isLeapYear" $ do
    it "returns False for non-leap years" $ do
      isLeapYear 2020 `shouldBe` False
    it "returns True for leap years" $ do
      isLeapYear 2024 `shouldBe` True

  describe "isValidDate" $ do
    it "returns True for valid dates" $ do
      isValidDate (Date 2020 MonthFeb 29) `shouldBe` True
    it "returns False for invalid dates" $ do
      isValidDate (Date 2020 MonthFeb 30) `shouldBe` False

  describe "nextDate" $ do
    it "returns the next date for valid dates" $ do
      nextDate (Date 2020 MonthFeb 29) `shouldBe` (Date 2020 MonthMar 1)
    it "returns the same date for invalid dates" $ do
      nextDate (Date 2020 MonthFeb 30) `shouldBe` (Date 2020 MonthFeb 30)

  describe "dayOfWeek" $ do
    it "returns the correct day of the week" $ do
      dayOfWeek (Date 2020 MonthFeb 29) `shouldSatisfy` \d -> d == Sat || d == Sun
    it "handles dates at the end of the month" $ do
      dayOfWeek (Date 2020 MonthFeb 28) `shouldSatisfy` \d -> d == Sun || d == Mon

  describe "dayDifference" $ do
    it "calculates the correct difference between valid dates" $ do
      dayDifference (Date 2020 MonthFeb 29) (Date 2020 MonthMar 1) `shouldBe` 1
    it "handles dates at the end of the month" $ do
      dayDifference (Date 2020 MonthFeb 28) (Date 2020 MonthMar 1) `shouldBe` 1

  describe "parseDate" $ do
    it "parses valid date strings" $ do
      parseDate "2020-02-29" `shouldBe` Just (Date 2020 MonthFeb 29)
    it "returns Nothing for invalid date strings" $ do
      parseDate "2020-02-30" `shouldBe` Nothing

  describe "formatDate" $ do
    it "formats dates correctly" $ do
      formatDate (Date 2020 MonthFeb 29) `shouldBe` "2020-02-29"