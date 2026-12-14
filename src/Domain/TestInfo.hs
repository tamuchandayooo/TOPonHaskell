module Domain.TestInfo where

import Data.Text (Text)

data TestCase = TestCase
  { testName         :: Text
  , testGroup        :: [Text]
  , targetFunction   :: Maybe Text
  , inputValues      :: [Text]
  , expectedValue    :: Maybe Text
  , actualExpression :: Maybe Text
  , assertionType    :: AssertionType
  , testCategory     :: TestCategory
  , sourceLocation   :: SourceLocation
  } deriving (Show, Eq)

data AssertionType
  = ShouldBe
  | ShouldNotBe
  | ShouldSatisfy
  | ShouldThrow
  | ShouldContain
  | ShouldReturn
  | Other Text
  deriving (Show, Eq)

data TestCategory
  = Normal
  | Boundary
  | ErrorCase
  | Property
  | Unknown
  deriving (Show, Eq)

data SourceLocation = SourceLocation
  { sourceFile :: FilePath
  , srtLine    :: Int
  , endLine    :: Int
  } deriving (Show, Eq)