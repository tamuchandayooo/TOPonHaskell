module Spec where

import Test.Hspec

add' x y = x + y

doubleMe x = 2 * x

spec :: Spec
spec = do
    describe "addition" $ do
        -------------------------------------------------
        -- | TOP Test Summary
        -- | Group      : addition
        -- | Label      : adds positive numbers
        -- | Function   : add'
        -- | Related    : doubleMe
        -- | Input      : 1, doubleMe 1
        -- | Expected   : 3
        -- | Assertion  : ShouldBe
        -- | Expression : (add' 1 (doubleMe 1))
        -------------------------------------------------
        it "adds positive numbers" $ do
            let x = 1
                y = doubleMe 1
            shouldBe (add' x y) 3

        -------------------------------------------------
        -- | TOP Test Summary
        -- | Group      : addition
        -- | Label      : adds negative numbers
        -- | Function   : add'
        -- | Related    : 
        -- | Input      : (-1), (-2)
        -- | Expected   : (-3)
        -- | Assertion  : ShouldBe
        -- | Expression : (add' (-1) (-2))
        -------------------------------------------------
        it "adds negative numbers" $ do
            (add' (-1) (-2)) `shouldBe` (-3)
