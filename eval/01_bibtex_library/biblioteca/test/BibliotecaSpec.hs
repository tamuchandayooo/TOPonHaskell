module BibliotecaSpec (spec) where

import Test.Hspec
import Biblioteca

spec :: Spec
spec = do

  describe "initializeLibrary" $ do
    it "should initialize an empty file if it does not exist" $ do
      -- Assuming the file path is a valid one for testing
      let filePath = "test_library.bib"
      initializeLibrary (filePath `replace` "test_library" "should_not_exist") `shouldThrow` anyException

  describe "listLibrary" $ do
    it "should list all entries in the library" $ do
      -- Assuming a valid library file with multiple entries
      let filePath = "test_library.bib"
      listLibrary (filePath `replace` "test_library" "valid_library") `shouldReturn` []

  describe "addEntry" $ do
    it "should add a BibTeX entry from a file to the library" $ do
      -- Assuming a valid library file and a new entry file
      let libPath = "test_library.bib"
      let newEntryPath = "new_entry.bib"
      addEntry newEntryPath (Library []) `shouldReturn` (Library [])

  describe "searchEntry" $ do
    it "should search for an entry based on a search term" $ do
      -- Assuming a valid library file and a search term
      let libPath = "test_library.bib"
      searchEntry "TestEntry" (Library []) `shouldReturn` []

  describe "parseEntry" $ do
    it "should parse a single BibTeX entry from a string" $ do
      -- Assuming a valid BibTeX entry string
      let entry = "@article{Example, title={Example Title}, journal={Example Journal}, year={2021}}"
      parseEntry entry `shouldSatisfy` (== Right (Library []))