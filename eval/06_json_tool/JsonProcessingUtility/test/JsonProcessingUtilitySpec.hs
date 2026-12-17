module JsonProcessingUtilitySpec (spec) where

import JsonProcessingUtility
import Test.Hspec

spec :: Spec
spec = do
  describe "parseJson" $ do
    it "should parse a valid JSON string" $ do
      parseJson "{}" `shouldSatisfy` \x -> x == Right (JsonObject [])
    it "should parse a valid JSON array" $ do
      parseJson "[1, 2, 3]" `shouldSatisfy` \x -> x == Right (JsonArray [JsonNumber 1, JsonNumber 2, JsonNumber 3])
    it "should handle basic JSON structures" $ do
      parseJson "{\"name\":\"John\",\"age\":30,\"city\":\"New York\"}" `shouldSatisfy` \x -> x == Right (JsonObject [("name", JsonString "John"), ("age", JsonNumber 30), ("city", JsonString "New York")])
    it "should handle nested structures" $ do
      parseJson "{\"people\":[{\"name\":\"Alice\",\"age\":25},{\"name\":\"Bob\",\"age\":35}]}\" `shouldSatisfy` \x -> x == Right (JsonObject [("people", JsonArray [JsonObject [("name", JsonString "Alice"), ("age", JsonNumber 25)], JsonObject [("name", JsonString "Bob"), ("age", JsonNumber 35)]])])

  describe "serializeJsonValue" $ do
    it "should serialize a JsonObject to a valid JSON string" $ do
      serializeJsonValue (JsonObject [("name", JsonString "John"), ("age", JsonNumber 30), ("city", JsonString "New York")]) `shouldBe` "{\"name\":\"John\",\"age\":30,\"city\":\"New York\"}"
    it "should serialize a JsonArray to a valid JSON string" $ do
      serializeJsonValue (JsonArray [JsonNumber 1, JsonNumber 2, JsonNumber 3]) `shouldBe` "[1,2,3]"
    it "should handle nested structures" $ do
      serializeJsonValue (JsonObject [("people", JsonArray [JsonObject [("name", JsonString "Alice"), ("age", JsonNumber 25)], JsonObject [("name", JsonString "Bob"), ("age", JsonNumber 35)]])]) `shouldBe` "{\"people\":[{\"name\":\"Alice\",\"age\":25},{\"name\":\"Bob\",\"age\":35}]}"

  describe "getObjectProperty" $ do
    it "should retrieve the value of a key from an object" $ do
      getObjectProperty (JsonObject [("name", JsonString "John"), ("age", JsonNumber 30), ("city", JsonString "New York")]) "name" `shouldSatisfy` \x -> x == Right (JsonString "John")
    it "should handle missing keys" $ do
      getObjectProperty (JsonObject [("name", JsonString "John"), ("age", JsonNumber 30), ("city", JsonString "New York")]) "email" `shouldSatisfy` \x -> x == Left (MissingKey "email")
    it "should handle nested objects" $ do
      getObjectProperty (JsonObject [("people", JsonArray [JsonObject [("name", JsonString "Alice"), ("age", JsonNumber 25)], JsonObject [("name", JsonString "Bob"), ("age", JsonNumber 35)]])]) "people.0.name" `shouldSatisfy` \x -> x == Right (JsonString "Alice")

  describe "getArrayElement" $ do
    it "should retrieve an element from an array" $ do
      getArrayElement (JsonArray [JsonNumber 1, JsonNumber 2, JsonNumber 3]) 1 `shouldSatisfy` \x -> x == Right (JsonNumber 2)
    it "should handle out-of-range indices" $ do
      getArrayElement (JsonArray [JsonNumber 1, JsonNumber 2, JsonNumber 3]) 3 `shouldSatisfy` \x -> x == Left (IndexError 3)
    it "should handle nested arrays" $ do
      getArrayElement (JsonArray [JsonNumber 1, JsonArray [JsonNumber 2, JsonNumber 3], JsonNumber 4]) 1 `shouldSatisfy` \x -> x == Right (JsonArray [JsonNumber 2, JsonNumber 3])

  describe "isValidJson" $ do
    it "should validate a valid JSON string" $ do
      isValidJson "{}" `shouldBe` True
    it "should validate a valid JSON array" $ do
      isValidJson "[1, 2, 3]" `shouldBe` True
    it "should handle basic JSON structures" $ do
      isValidJson "{\"name\":\"John\",\"age\":30,\"city\":\"New York\"}" `shouldBe` True
    it "should handle nested structures" $ do
      isValidJson "{\"people\":[{\"name\":\"Alice\",\"age\":25},{\"name\":\"Bob\",\"age\":35}]}\" `shouldBe` True
    it "should validate an invalid JSON string" $ do
      isValidJson "Invalid JSON" `shouldBe` False