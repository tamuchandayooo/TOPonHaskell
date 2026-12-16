{-# LANGUAGE OverloadedStrings #-}

module Domain.TestInfo where

import Data.Text (Text)

-- アサーションの種類
data AssertionType
    = ShouldBe
    | ShouldNotBe
    | ShouldSatisfy
    | ShouldThrow
    | ShouldReturn
    | ShouldContain
    | UnknownAssertion
    deriving (Show, Eq)


-- テストの分類
data TestCategory
    = NormalCase
    | BoundaryCase
    | ErrorCase
    | PredicateCase
    | CollectionCase
    | UnknownCase
    deriving (Show, Eq)


-- ソースコード上の位置
data SourceLocation = SourceLocation
    { sourceFile   :: Text
    , sourceLine   :: Int
    , sourceColumn :: Int
    } deriving (Show, Eq)


-- 1つのテストケースの要約情報
data TestCase = TestCase
    { testGroup        :: [Text]
    , testName         :: Text
    , targetFunction   :: Maybe Text
    , relatedFunctions :: [Text]
    , inputValues      :: [Text]
    , actualExpression :: Text
    , expectedValue    :: Maybe Text
    , assertionType    :: AssertionType
    , testCategory     :: TestCategory
    , testPurpose      :: Text
    , sourceLocation   :: Maybe SourceLocation
    } deriving (Show, Eq)
