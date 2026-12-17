module NoteManagerService where

createNote :: NoteManagerService.createNote :: Note -> IO (Either String Note)
createNote = undefined

getNote :: NoteManagerService.getNote :: Int -> IO (Either String Note)
getNote = undefined

listNotes :: NoteManagerService.listNotes :: IO [Note]
listNotes = undefined

updateNote :: NoteManagerService.updateNote :: Int -> Note -> IO (Either String Note)
updateNote = undefined

deleteNote :: NoteManagerService.deleteNote :: Int -> IO (Either String ())
deleteNote = undefined

