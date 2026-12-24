module CsvParser where

parseCsvFile :: parseCsvFile :: FilePath -> IO (Either String (CsvHeader, [CsvRow]))
parseCsvFile = undefined

validateHeader :: validateHeader :: CsvHeader -> Either String Bool
validateHeader = undefined

validateRow :: validateRow :: CsvHeader -> CsvRow -> Either String Bool
validateRow = undefined

