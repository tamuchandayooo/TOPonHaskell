module UtilsSpec (spec) where

import Utils
import Data.Time.Calendar (Day, parseDay, formatTime, defaultTimeLocale)
import Data.Time.LocalTime (LocalTime)
import Test.Hspec

spec :: Spec
spec = do
  describe "parseDate" $ do
    context "Valid date" $ do
      it "parses '2023-10-05' successfully" $ do
        parseDate "2023-10-05" `shouldBe` Just (Day 5 10 2023)

      it "parses '2023-02-29' successfully (leap year)" $ do
        parseDate "2023-02-29" `shouldBe` Just (Day 29 2 2023)

    context "Invalid date" $ do
      it "returns Nothing for invalid date '2023-13-01'" $ do
        parseDate "2023-13-01" `shouldBe` Nothing

      it "returns Nothing for invalid date '2023-04-31'" $ do
        parseDate "2023-04-31" `shouldBe` Nothing

    context "Boundary cases" $ do
      it "parses '0001-01-01' successfully" $ do
        parseDate "0001-01-01" `shouldBe` Just (Day 1 1 1)

      it "parses '9999-12-31' successfully" $ do
        parseDate "9999-12-31" `shouldBe` Just (Day 31 12 9999)

  describe "formatDate" $ do
    context "Date formatting" $ do
      it "formats '2023-10-05' as '2023-10-05'" $ do
        formatDate (Day 5 10 2023) `shouldBe` "2023-10-05"

      it "formats '2023-02-29' as '2023-02-29' (leap year)" $ do
        formatDate (Day 29 2 2023) `shouldBe` "2023-02-29"

    context "Edge cases" $ do
      it "formats '0001-01-01' as '0001-01-01'" $ do
        formatDate (Day 1 1 1) `shouldBe` "0001-01-01"

      it "formats '9999-12-31' as '9999-12-31'" $ do
        formatDate (Day 31 12 9999) `shouldBe` "9999-12-31"