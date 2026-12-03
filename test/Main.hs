module Main where

import Test.Hspec
import Control.Exception (evaluate)


add' :: Int -> Int -> Int
add' x y = x + y

subtractNum :: Int -> Int -> Int
subtractNum x y = x - y

multiply :: Int -> Int -> Int
multiply x y = x * y

isEven :: Int -> Bool
isEven x = even x

makeList :: Int -> [Int]
makeList n = [1 .. n]

makeGreeting :: String -> String
makeGreeting name = "Hello, " ++ name

divide :: Int -> Int -> Int
divide x y = x `div` y



spec :: Spec
spec = describe "TOP Evaluation" $ do

    -- ------------------------------------
    -- 1. Literal and function call
    -- ------------------------------------

    describe "Addition" $ do

        it "adds two positive numbers" $ do
            add' 1 2 `shouldBe` 3

        it "adds two negative numbers" $ do
            add' (-1) (-2) `shouldBe` (-3)

        it "adds zero" $ do
            add' 5 0 `shouldBe` 5


    -- ------------------------------------
    -- 2. Binding by let
    -- ------------------------------------

    describe "Let binding" $ do

        it "uses a let-bound variable" $ do
            let result = add' 3 4
            result `shouldBe` 7

        it "uses multiple let-bound variables" $ do
            let x = 5
            let y = 6
            let result = multiply x y
            result `shouldBe` 30


    -- ------------------------------------
    -- 3. Binding by <-
    -- ------------------------------------

    describe "Generator binding" $ do

        it "uses a generator-bound variable" $ do
            x <- pure 2
            y <- pure 3
            let result = add' x y
            result `shouldBe` 5


    -- ------------------------------------
    -- 4. Nested function call
    -- ------------------------------------

    describe "Nested function calls" $ do

        it "uses a nested function call as input" $ do
            add' (multiply 2 3) 1 `shouldBe` 7


    -- ------------------------------------
    -- 5. Assertions
    -- ------------------------------------

    describe "Assertions" $ do

        it "checks inequality" $ do
            subtractNum 5 2 `shouldNotBe` 1

        it "checks a predicate" $ do
            isEven 4 `shouldSatisfy` (== True)

        it "checks list containment" $ do
            makeList 3 `shouldContain` [2]

        it "checks an exception" $ do
            evaluate (divide 1 0)
                `shouldThrow` anyErrorCall


    -- ------------------------------------
    -- 6. Test definitions by specify
    -- ------------------------------------

    describe "Specify statement" $ do

        specify "checks a greeting" $ do
            makeGreeting "Alice"
                `shouldBe` "Hello, Alice"


-- ========================================
-- run Hspec
-- ========================================

main :: IO ()
main = hspec spec