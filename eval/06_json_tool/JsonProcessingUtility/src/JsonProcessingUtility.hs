module JsonProcessingUtility where

parseJson :: String -> Either ParseError JsonValue
parseJson = undefined

serializeJsonValue :: JsonValue -> String
serializeJsonValue = undefined

getObjectProperty :: JsonValue -> String -> Either MissingKey JsonValue
getObjectProperty = undefined

getArrayElement :: JsonValue -> Int -> Either IndexError JsonValue
getArrayElement = undefined

isValidJson :: String -> Bool
isValidJson = undefined

