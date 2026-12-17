module AcceptanceTestSpec (spec) where

import Test.Hspec

-- Import necessary modules from the application
import LibraryManager

-- Define test cases for each method
spec :: Spec
spec = do
  describe "addBook" $ do
    it "adds a book to the library if it doesn't already exist" $ do
      let book = Book 1 "The Great Gatsby" "F. Scott Fitzgerald" True
      addBook book `shouldSatisfy` \result -> case result of
        Left _ -> False
        Right _ -> True

  describe "listBooks" $ do
    it "returns all books in the library" $ do
      listBooks `shouldSatisfy` \books -> not (null books)

  describe "searchByTitle" $ do
    it "returns all books with the specified title" $ do
      let books = [Book 1 "The Great Gatsby" "F. Scott Fitzgerald" True, Book 2 "1984" "George Orwell" True]
      searchByTitle "The Great Gatsby" `shouldSatisfy` \books -> length books == 1
      searchByTitle "1984" `shouldSatisfy` \books -> length books == 1
      searchByTitle "Brave New World" `shouldSatisfy` \books -> length books == 0

  describe "searchByAuthor" $ do
    it "returns all books by the specified author" $ do
      let books = [Book 1 "The Great Gatsby" "F. Scott Fitzgerald" True, Book 2 "1984" "George Orwell" True, Book 3 "Brave New World" "Aldous Huxley" True]
      searchByAuthor "F. Scott Fitzgerald" `shouldSatisfy` \books -> length books == 1
      searchByAuthor "George Orwell" `shouldSatisfy` \books -> length books == 1
      searchByAuthor "Aldous Huxley" `shouldSatisfy` \books -> length books == 1
      searchByAuthor "J.K. Rowling" `shouldSatisfy` \books -> length books == 0

  describe "borrowBook" $ do
    it "changes the availability status of the book to borrowed" $ do
      let book = Book 1 "The Great Gatsby" "F. Scott Fitzgerald" True
      borrowBook 1 `shouldSatisfy` \result -> case result of
        Left _ -> False
        Right book' -> book'.available == False

  describe "returnBook" $ do
    it "changes the availability status of the book to available" $ do
      let book = Book 1 "The Great Gatsby" "F. Scott Fitzgerald" False
      returnBook 1 `shouldSatisfy` \result -> case result of
        Left _ -> False
        Right book' -> book'.available == True