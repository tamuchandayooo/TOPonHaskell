{-# LANGUAGE OverloadedStrings #-}

module NoteManagerServiceSpec (spec) where

import NoteManagerService (createNote, getNote, listNotes, updateNote, deleteNote)
import Test.Hspec
import Data.Either (Either (Left, Right))
import Data.Maybe (fromJust)

spec :: Spec
spec = do
  describe "NoteManagerService" $ do
    describe "createNote" $ do
      it "creates a new note successfully" $ do
        let note = Note "1" "Test Note" "This is a test note."
        createNote note `shouldSatisfy` (\(Right n) -> n == note)
    
    describe "getNote" $ do
      it "retrieves an existing note successfully" $ do
        let note = Note "1" "Test Note" "This is a test note."
        createNote note `shouldReturn` Right note
        getNote 1 `shouldSatisfy` (\(Right n) -> n == note)
    
      it "returns a not-found response for a non-existent note" $ do
        getNote 1 `shouldSatisfy` (\(Left e) -> e == "Note not found")
    
    describe "listNotes" $ do
      it "returns all notes" $ do
        let note1 = Note "1" "Test Note 1" "This is a test note 1."
        let note2 = Note "2" "Test Note 2" "This is a test note 2."
        createNote note1 `shouldReturn` Right note1
        createNote note2 `shouldReturn` Right note2
        listNotes `shouldSatisfy` (\(Right notes) -> length notes == 2)
    
    describe "updateNote" $ do
      it "updates an existing note successfully" $ do
        let note = Note "1" "Test Note" "This is a test note."
        createNote note `shouldReturn` Right note
        let updatedNote = Note "1" "Updated Test Note" "This is an updated test note."
        updateNote 1 updatedNote `shouldReturn` Right updatedNote
        getNote 1 `shouldSatisfy` (\(Right n) -> n == updatedNote)
    
    describe "deleteNote" $ do
      it "deletes an existing note successfully" $ do
        let note = Note "1" "Test Note" "This is a test note."
        createNote note `shouldReturn` Right note
        deleteNote 1 `shouldReturn` Right ()
        getNote 1 `shouldSatisfy` (\(Left e) -> e == "Note not found")