module Biblioteca where

initializeLibrary :: Biblioteca -> IO ()
initializeLibrary = undefined

listLibrary :: Biblioteca -> IO [String]
listLibrary = undefined

addEntry :: FilePath -> Biblioteca -> IO Biblioteca
addEntry = undefined

searchEntry :: String -> Biblioteca -> IO [Biblioteca]
searchEntry = undefined

parseEntry :: String -> Either String Biblioteca
parseEntry = undefined

