module AcceptanceTestSpec (spec) where

import PersonalFinanceTracker
import Test.Hspec

spec :: Spec
spec = do
  describe "Transaction functions" $ do
    it "should add a new transaction" $ do
      let tracker = newPersonalFinanceTracker
          transaction = Transaction {id = "1", amount = 100, type' = "Income", category = "Salary", description = "Salary received"}
          expectedTracker = tracker {transactions = [transaction]}
      addTransaction transaction tracker `shouldBe` expectedTracker

    it "should remove a transaction by its identifier" $ do
      let tracker = newPersonalFinanceTracker
          transaction1 = Transaction {id = "1", amount = 100, type' = "Income", category = "Salary", description = "Salary received"}
          transaction2 = Transaction {id = "2", amount = 50, type' = "Expense", category = "Groceries", description = "Groceries bought"}
          trackerWithTransactions = tracker {transactions = [transaction1, transaction2]}
          expectedTracker = trackerWithTransactions {transactions = [transaction1]}
      removeTransaction "2" trackerWithTransactions `shouldBe` expectedTracker

    it "should list all transactions in the tracker" $ do
      let tracker = newPersonalFinanceTracker
          transaction1 = Transaction {id = "1", amount = 100, type' = "Income", category = "Salary", description = "Salary received"}
          transaction2 = Transaction {id = "2", amount = 50, type' = "Expense", category = "Groceries", description = "Groceries bought"}
          expectedList = [transaction1, transaction2]
      listTransactions tracker `shouldBe` expectedList

    it "should calculate the current balance" $ do
      let tracker = newPersonalFinanceTracker
          transaction1 = Transaction {id = "1", amount = 100, type' = "Income", category = "Salary", description = "Salary received"}
          transaction2 = Transaction {id = "2", amount = 50, type' = "Expense", category = "Groceries", description = "Groceries bought"}
          trackerWithTransactions = tracker {transactions = [transaction1, transaction2]}
          expectedBalance = 100 - 50
      calculateBalance trackerWithTransactions `shouldBe` expectedBalance

    it "should calculate the total amount for each category" $ do
      let tracker = newPersonalFinanceTracker
          transaction1 = Transaction {id = "1", amount = 100, type' = "Income", category = "Salary", description = "Salary received"}
          transaction2 = Transaction {id = "2", amount = 50, type' = "Expense", category = "Groceries", description = "Groceries bought"}
          trackerWithTransactions = tracker {transactions = [transaction1, transaction2]}
          expectedSummary = [("Salary", 100), ("Groceries", 50)]
      calculateCategorySummary trackerWithTransactions `shouldBe` expectedSummary