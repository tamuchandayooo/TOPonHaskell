module LibraryManagerSpec (spec) where

import LibraryManager
import Test.Hspec

spec :: Spec
spec = do
  describe "Book Type" $ do
    it "should have a unique identifier" $ do
      let book1 = Book 1 "Test Book" "John Doe" True
      let book2 = Book 2 "Another Test Book" "Jane Smith" False
      book1 `shouldNotBe` book2

  describe "addBook Function" $ do
    it "should add a new book to the library" $ do
      let initialLibrary = []
      let book = Book 1 "Test Book" "John Doe" True
      let expectedLibrary = [book]
      result <- addBook book initialLibrary
      result `shouldReturn` Right expectedLibrary

    it "should not add a book with the same ID" $ do
      let initialLibrary = [Book 1 "Test Book" "John Doe" True]
      let book = Book 1 "Another Test Book" "Jane Smith" False
      let result <- addBook book initialLibrary
      result `shouldReturn` Left "Book already exists"

  describe "listBooks Function" $ do
    it "should list all books in the library" $ do
      let library = [Book 1 "Test Book" "John Doe" True, Book 2 "Another Test Book" "Jane Smith" False]
      result <- listBooks library
      result `shouldBe` library

  describe "searchByTitle Function" $ do
    it "should return books with the specified title" $ do
      let library = [Book 1 "Test Book" "John Doe" True, Book 2 "Another Test Book" "Jane Smith" False]
      result <- searchByTitle "Test Book" library
      result `shouldBe` [Book 1 "Test Book" "John Doe" True]

  describe "searchByAuthor Function" $ do
    it "should return books by the specified author" $ do
      let library = [Book 1 "Test Book" "John Doe" True, Book 2 "Another Test Book" "Jane Smith" False]
      result <- searchByAuthor "John Doe" library
      result `shouldBe` [Book 1 "Test Book" "John Doe" True]

  describe "borrowBook Function" $ do
    it "should borrow an available book" $ do
      let library = [Book 1 "Test Book" "John Doe" True]
      result <- borrowBook 1 library
      result `shouldReturn` Right (Book 1 "Test Book" "John Doe" False)

    it "should not borrow a book if it's not available" $ do
      let library = [Book 1 "Test Book" "John Doe" False]
      result <- borrowBook 1 library
      result `shouldReturn` Left "Book is not available"

  describe "returnBook Function" $ do
    it "should return a borrowed book" $ do
      let library = [Book 1 "Test Book" "John Doe" False]
      result <- returnBook 1 library
      result `shouldReturn` Right (Book 1 "Test Book" "John Doe" True)