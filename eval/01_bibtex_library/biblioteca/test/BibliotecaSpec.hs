module BibliotecaSpec (spec) where

import Biblioteca
import Test.Hspec

spec :: Spec
spec = do
  describe "initializeLibrary" $ do
    it "creates an empty file if it does not exist" $ do
      let filename = "test-library.bib"
      removeFile filename >> initLibrary (Biblioteca []) `shouldReturn` ()

  describe "listLibrary" $ do
    it "returns an empty list for an empty library" $ do
      listLibrary (Biblioteca []) `shouldBe` []

    it "preserves multi-line entries in the list" $ do
      let entry = "@article{test, author={John Doe}, title={Test Entry}, journal={Journal of Testing}, year={2021}}\n\n@article{test2, author={Jane Smith}, title={Another Test Entry}, journal={Another Journal}, year={2022}}"
      let library = Biblioteca [entry]
      listLibrary library `shouldBe` [entry]

  describe "addEntry" $ do
    it "adds a BibTeX entry to the library" $ do
      let entry = "@article{test, author={John Doe}, title={Test Entry}, journal={Journal of Testing}, year={2021}}"
      let library = Biblioteca []
      addEntry "test.bib" library `shouldSatisfy` (`elem` [entry])

  describe "searchEntry" $ do
    it "searches for an entry based on a search term" $ do
      let entry = "@article{test, author={John Doe}, title={Test Entry}, journal={Journal of Testing}, year={2021}}"
      let library = Biblioteca [entry]
      searchEntry "test" library `shouldSatisfy` (`elem` [library])

  describe "parseEntry" $ do
    it "parses a single BibTeX entry from a string" $ do
      let entry = "@article{test, author={John Doe}, title={Test Entry}, journal={Journal of Testing}, year={2021}}"
      parseEntry entry `shouldSatisfy` (`==` (Right (Biblioteca [entry])))