module AcceptanceTestSpec (spec) where

import Test.Hspec
import Biblioteca

spec :: Spec
spec = do
  describe "Biblioteca" $ do
    context "initializeLibrary" $ do
      it "creates an empty file if it does not exist" $ do
        let initialPath = "test_library.bib"
        initialLibrary initialPath
        doesFileExist initialPath `shouldBe` True

    context "listLibrary" $ do
      it "lists all entries in the library" $ do
        let initialContent = "entry 1\nentry 2\nentry 3"
        initialLibrary "test_library.bib" >> writeFile "test_library.bib" initialContent
        listLibrary "test_library.bib" `shouldSatisfy` (\lines -> length lines == 3)

    context "addEntry" $ do
      it "adds a BibTeX entry from a file to the library" $ do
        let initialContent = "entry 1\nentry 2"
        let newContent = "entry 3"
        initialLibrary "test_library.bib" >> writeFile "test_library.bib" initialContent
        addEntry "new_entry.bib" "test_library.bib" >> readFile "test_library.bib" `shouldContain` newContent

    context "searchEntry" $ do
      it "searches for an entry based on a search term" $ do
        let initialContent = "entry 1\nentry 2\nentry 3"
        initialLibrary "test_library.bib" >> writeFile "test_library.bib" initialContent
        searchEntry "entry" "test_library.bib" `shouldContain` "entry 1"
        searchEntry "entry3" "test_library.bib" `shouldContain` "entry 3"
        searchEntry "nonexistent" "test_library.bib" `shouldBe` []

    context "parseEntry" $ do
      it "parses a single BibTeX entry from a string" $ do
        let entry = "@article{entry1, author={John Doe}, title={Sample Title}, journal={Journal Name}, year={2021}}"
        let expectedResult = Right $ Biblioteca {entries = [entry]}
        parseEntry entry `shouldBe` expectedResult