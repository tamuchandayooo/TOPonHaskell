module CsvFilterSpec (spec) where

import CsvFilter
import Test.Hspec
import Test.Hspec.Expectations
import Control.Exception

spec :: Spec
spec = do
  describe "filterByDepartment" $ do
    context "with valid input" $ do
      it "filters by department name" $ do
        let header = ["Name", "Department", "Salary"]
        let rows = [
          ["Alice", "Engineering", "50000"],
          ["Bob", "Marketing", "40000"],
          ["Charlie", "Engineering", "60000"]
        ]
        let expected = [
          ["Alice", "Engineering", "50000"],
          ["Charlie", "Engineering", "60000"]
        ]
        filterByDepartment header "Engineering" rows `shouldSatisfy` (== expected)

    context "with invalid department name" $ do
      it "returns an error for non-existent department" $ do
        let header = ["Name", "Department", "Salary"]
        let rows = [
          ["Alice", "Engineering", "50000"],
          ["Bob", "Marketing", "40000"],
          ["Charlie", "Engineering", "60000"]
        ]
        filterByDepartment header "Sales" rows `shouldSatisfy` (`elem` [Left "Department 'Sales' not found."])

    context "with empty rows" $ do
      it "returns an empty list" $ do
        let header = ["Name", "Department", "Salary"]
        let rows = []
        filterByDepartment header "Engineering" rows `shouldSatisfy` (== [])

    context "with empty header" $ do
      it "returns an empty list" $ do
        let header = []
        let rows = [
          ["Alice", "Engineering", "50000"],
          ["Bob", "Marketing", "40000"],
          ["Charlie", "Engineering", "60000"]
        ]
        filterByDepartment header "Engineering" rows `shouldSatisfy` (== [])