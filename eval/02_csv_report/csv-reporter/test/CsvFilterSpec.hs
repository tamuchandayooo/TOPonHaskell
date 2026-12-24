module CsvFilterSpec (spec) where

import CsvFilter
import Test.Hspec

spec :: Spec
spec = do
  describe "filterByDepartment" $ do
    context "when the department name is found in the header" $ do
      it "returns the rows where the department name matches" $ do
        let header = ["Name", "Department", "Salary"]
        let rows = [
            ["Alice", "Sales", 60000],
            ["Bob", "Marketing", 75000],
            ["Charlie", "Sales", 55000]
          ]
        filterByDepartment header "Sales" rows `shouldBe` [
            ["Alice", "Sales", 60000],
            ["Charlie", "Sales", 55000]
          ]

    context "when the department name is not found in the header" $ do
      it "returns an error message" $ do
        let header = ["Name", "Salary"]
        let rows = [
            ["Alice", 60000],
            ["Bob", 75000],
            ["Charlie", 55000]
          ]
        filterByDepartment header "Sales" rows `shouldBe` Left "Department not found in header"

    context "when the department name is empty" $ do
      it "returns an error message" $ do
        let header = ["Name", "Department", "Salary"]
        let rows = [
            ["Alice", "Sales", 60000],
            ["Bob", "Marketing", 75000],
            ["Charlie", "Sales", 55000]
          ]
        filterByDepartment header "" rows `shouldBe` Left "Empty department name provided"