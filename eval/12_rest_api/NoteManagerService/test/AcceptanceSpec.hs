module AcceptanceTestSpec (spec) where

import NoteManagerService
import Test.Hspec

spec :: Spec
spec = do
  describe "NoteManagerService" $ do
    describe "createNote" $ do
      it "should create a new note" $ do
        note <- createNote (Note 1 "Test Note" "This is a test note.")
        note `shouldBe` Note 1 "Test Note" "This is a test note."

    describe "getNote" $ do
      it "should get a note by its identifier" $ do
        note <- createNote (Note 1 "Test Note" "This is a test note.")
        getNote 1 `shouldBe` Right (Note 1 "Test Note" "This is a test note.")

      it "should return not-found response for a non-existent note" $ do
        getNote 2 `shouldBe` Left "Note not found"

    describe "listNotes" $ do
      it "should return all stored notes" $ do
        createNote (Note 1 "Test Note 1" "First test note.")
        createNote (Note 2 "Test Note 2" "Second test note.")
        listNotes `shouldSatisfy` (length . (:)) == 2

    describe "updateNote" $ do
      it "should update an existing note" $ do
        note <- createNote (Note 1 "Test Note" "This is a test note.")
        let updatedNote = Note 1 "Updated Test Note" "This note has been updated."
        updateNote 1 updatedNote `shouldBe` Right updatedNote

    describe "deleteNote" $ do
      it "should delete an existing note" $ do
        note <- createNote (Note 1 "Test Note" "This is a test note.")
        deleteNote 1 `shouldBe` Right ()
        getNote 1 `shouldBe` Left "Note not found"