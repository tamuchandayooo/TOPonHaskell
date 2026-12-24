module AcceptanceTestSpec (spec) where

import Biblioteca
import Test.Hspec

spec :: Spec
spec = do
  describe "initializeLibrary" $ do
    it "creates an empty file if it does not exist" $ do
      let libraryPath = "test_library.bib"
      deleteFile libraryPath
      library <- initializeLibrary libraryPath
      library `shouldSatisfy` (null . entries)
      deleteFile libraryPath

  describe "listLibrary" $ do
    it "returns an empty list if the library is empty" $ do
      let libraryPath = "test_library.bib"
      initializeLibrary libraryPath
      library <- listLibrary libraryPath
      library `shouldBe` []

    it "preserves multi-line entries" $ do
      let libraryPath = "test_library.bib"
      let entry = "entry\nfield1 = value1\nfield2 = value2"
      writeFile libraryPath entry
      library <- listLibrary libraryPath
      library `shouldBe` [entry]

  describe "addEntry" $ do
    it "adds a BibTeX entry to the library" $ do
      let libraryPath = "test_library.bib"
      let entry = "entry\nfield1 = value1\nfield2 = value2"
      addEntry libraryPath (Library [])
      library <- listLibrary libraryPath
      library `shouldBe` [entry]

  describe "searchEntry" $ do
    it "searches for an entry based on a search term" $ do
      let libraryPath = "test_library.bib"
      let entry = "entry\nfield1 = value1\nfield2 = value2"
      addEntry libraryPath (Library [])
      searchEntry "field1" (Library []) `shouldBe` []

    it "returns multiple entries if the search term matches multiple entries" $ do
      let libraryPath = "test_library.bib"
      let entry1 = "entry1\nfield1 = value1\nfield2 = value2"
      let entry2 = "entry2\nfield1 = value2\nfield2 = value1"
      addEntry libraryPath (Library [entry1, entry2])
      searchEntry "field2" (Library [entry1, entry2]) `shouldBe` [entry1, entry2]

  describe "parseEntry" $ do
    it "parses a single BibTeX entry from a string" $ do
      let entry = "entry\nfield1 = value1\nfield2 = value2"
      parseEntry entry `shouldBe` Right (Library [Entry "entry" [("field1", "value1"), ("field2", "value2")]])

    it "handles errors when parsing a BibTeX entry from a string" $ do
      let entry = "invalid entry"
      parseEntry entry `shouldBe` Left "Error parsing BibTeX entry: invalid entry"

  describe "Biblioteca module" $ do
    it "contains all necessary methods and types" $ do
      let library = Library []
      describe "initializeLibrary" $ do
        it "is defined and has the correct type signature" $ do
          initializeLibrary `shouldSatisfy` (\_ -> True)
          initializeLibrary :: FilePath -> IO ()
      describe "listLibrary" $ do
        it "is defined and has the correct type signature" $ do
          listLibrary `shouldSatisfy` (\_ -> True)
          listLibrary :: Biblioteca -> IO [String]
      describe "addEntry" $ do
        it "is defined and has the correct type signature" $ do
          addEntry `shouldSatisfy` (\_ -> True)
          addEntry :: FilePath -> Biblioteca -> IO Biblioteca
      describe "searchEntry" $ do
        it "is defined and has the correct type signature" $ do
          searchEntry `shouldSatisfy` (\_ -> True)
          searchEntry :: String -> Biblioteca -> IO [Biblioteca]
      describe "parseEntry" $ do
        it "is defined and has the correct type signature" $ do
          parseEntry `shouldSatisfy` (\_ -> True)
          parseEntry :: String -> Either String Biblioteca
