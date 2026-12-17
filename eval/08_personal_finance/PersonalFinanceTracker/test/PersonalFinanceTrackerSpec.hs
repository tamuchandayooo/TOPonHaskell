module PersonalFinanceTrackerSpec (spec) where

import PersonalFinanceTracker (Transaction, addTransaction, removeTransaction, listTransactions, calculateBalance, calculateCategorySummary)
import qualified Data.List as List

spec :: Spec
spec = do
  describe "Transaction" $ do
    it "should create a new transaction" $ do
      let transaction = Transaction "1" 100.0 "Income" "Salary" "Monthly paycheck"
      transaction `shouldSatisfy` (\t -> t.id == "1" && t.amount == 100.0 && t.type' == "Income" && t.category == "Salary" && t.description == "Monthly paycheck")

  describe "addTransaction" $ do
    it "should add a new transaction" $ do
      let tracker = newPersonalFinanceTracker
      let newTracker = addTransaction (Transaction "1" 100.0 "Income" "Salary" "Monthly paycheck") tracker
      newTracker `shouldSatisfy` (\t -> length (listTransactions t) == 1)

  describe "removeTransaction" $ do
    it "should remove a transaction by its identifier" $ do
      let tracker = addTransaction (Transaction "1" 100.0 "Income" "Salary" "Monthly paycheck") (newPersonalFinanceTracker)
      let newTracker = removeTransaction "1" tracker
      newTracker `shouldSatisfy` (\t -> length (listTransactions t) == 0)

  describe "listTransactions" $ do
    it "should list all transactions" $ do
      let tracker = addTransaction (Transaction "1" 100.0 "Income" "Salary" "Monthly paycheck") (newPersonalFinanceTracker)
      let transactions = listTransactions tracker
      transactions `shouldContain` [Transaction "1" 100.0 "Income" "Salary" "Monthly paycheck"]

  describe "calculateBalance" $ do
    it "should calculate the current balance" $ do
      let tracker = addTransaction (Transaction "1" 100.0 "Income" "Salary" "Monthly paycheck") (newPersonalFinanceTracker)
      let balance = calculateBalance tracker
      balance `shouldBe` 100.0

  describe "calculateCategorySummary" $ do
    it "should calculate the total amount for each category" $ do
      let tracker = addTransaction (Transaction "1" 100.0 "Income" "Salary" "Monthly paycheck") (newPersonalFinanceTracker)
      let categorySummary = calculateCategorySummary tracker
      categorySummary `shouldContain` [("Salary", 100.0)]