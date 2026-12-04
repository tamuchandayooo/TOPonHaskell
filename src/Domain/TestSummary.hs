module Domain.TestSummary where

import Language.Haskell.Exts (Exp)
import Data.Text (Text)


data TestSummary = TestSummary
  { testGroup  :: [Text]
  , testLabel  :: Text
  , targetFunc :: Maybe Text
  , inputs     :: [Expression]
  , assertions :: [Assertion]
  } deriving (Show, Eq)


data Expression
  = Literal       Text
  | Variable      Text
  | FunctionCall  Text [Expression]
  | RawExpression Text
  deriving (Show, Eq)


data Assertion
  = ShouldBe      Expression Expression
  | ShouldNotBe   Expression Expression
  | ShouldSatisfy Expression Expression
  | ShouldThrow   Expression
  | ShouldContain Expression Expression
  | ShouldReturn  Expression Expression
  deriving (Show, Eq)


data HspecStatement l
  = Describe Text (Exp l)
  | Context  Text (Exp l)
  | It       Text (Exp l)
  | Specify  Text (Exp l)
  deriving (Show)

