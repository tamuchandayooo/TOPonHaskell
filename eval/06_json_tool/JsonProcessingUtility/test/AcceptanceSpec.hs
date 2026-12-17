module AcceptanceTestSpec (spec) where

import Test.Hspec
import JsonProcessingUtility

spec :: Spec
spec = do
  describe "JSON Parsing" $ do
    context "Valid JSON strings" $ do
      it "parses a simple JSON string" $ do
        parseJson "{\"name\":\"Alice\",\"age\":30}" `shouldBe` Right (Object ["name" := String "Alice", "age" := Number 30])

      it "parses a JSON array" $ do
        parseJson "[1,2,3]" `shouldBe` Right (Array [Number 1, Number 2, Number 3])

    context "Invalid JSON strings" $ do
      it "returns a ParseError for malformed JSON" $ do
        parseJson "invalid json" `shouldSatisfy` isLeft

  describe "JSON Serialization" $ do
    it "serializes a JSON object" $ do
      serializeJsonValue (Object ["name" := String "Alice", "age" := Number 30]) `shouldBe` "{\"name\":\"Alice\",\"age\":30}"

    it "serializes a JSON array" $ do
      serializeJsonValue (Array [Number 1, Number 2, Number 3]) `shouldBe` "[1,2,3]"

  describe "JSON Retrieval" $ do
    context "Valid JSON objects" $ do
      it "retrieves an object property" $ do
        getObjectProperty (Object ["name" := String "Alice", "age" := Number 30]) "name" `shouldBe` Right (String "Alice")

      it "returns a MissingKey if the key is missing" $ do
        getObjectProperty (Object ["name" := String "Alice", "age" := Number 30]) "address" `shouldBe` Left (MissingKey "address")

    context "Valid JSON arrays" $ do
      it "retrieves an array element" $ do
        getArrayElement (Array [Number 1, Number 2, Number 3]) 1 `shouldBe` Right (Number 2)

      it "returns an IndexError if the index is out of range" $ do
        getArrayElement (Array [Number 1, Number 2, Number 3]) 3 `shouldSatisfy` isLeft

  describe "JSON Validation" $ do
    it "validates a valid JSON string" $ do
      isValidJson "{\"name\":\"Alice\",\"age\":30}" `shouldBe` True

    it "returns False for an invalid JSON string" $ do
      isValidJson "invalid json" `shouldBe` False