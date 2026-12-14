module Spec where

import Test.Hspec

add' x y = x + y

spec :: Spec
spec = do
    describe "addition" $ do
        it "adds positive numbers" $ do
            let x = 1
                y = 2
            (add' x y) `shouldBe` 3

        it "adds negative numbers" $ do
            (add' (-1) (-2)) `shouldBe` (-3)