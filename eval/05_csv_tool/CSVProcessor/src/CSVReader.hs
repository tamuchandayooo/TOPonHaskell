module CSVReader where

readCSVFile :: FilePath -> IO CSVData
readCSVFile = undefined

parseRow :: String -> String -> CSVRow
parseRow = undefined

parseRowWithError :: String -> String -> Either String CSVRow
parseRowWithError = undefined

