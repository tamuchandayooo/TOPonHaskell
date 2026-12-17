module NumericCalculator
    ( Result (..)
    , Error (..)
    , add
    , subtract
    , multiply
    , divide
    , average
    , minimum
    , maximum
    ) where

import Data.List (maximum, minimum)

-- Define the Result type to represent the outcome of a numeric operation
data Result a
    = Success a
    | Error String
    deriving (Show, Eq)

-- Define the Error type to represent error messages
data Error
    = ZeroDivisionError
    | EmptyListError
    deriving (Show)

-- Helper function to check if a numeric operation is valid
isValidOperation :: Result a -> String -> Bool
isValidOperation (Success _) _ = True
isValidOperation (Error _) "division" = True
isValidOperation (Error _) "average" = True
isValidOperation (Error _) "minimum" = True
isValidOperation (Error _) "maximum" = True
isValidOperation _ _ = False

-- Function to add two numbers
add :: Result a -> Int -> Int -> Result Int
add _ x y
    | isValidOperation (Success x) "add" && isValidOperation (Success y) "add" = Success (x + y)
    | otherwise = Error "Operation not valid for given inputs"

-- Function to subtract the second number from the first
subtract :: Result a -> Int -> Int -> Result Int
subtract _ x y
    | isValidOperation (Success x) "subtract" && isValidOperation (Success y) "subtract" = Success (x - y)
    | otherwise = Error "Operation not valid for given inputs"

-- Function to multiply two numbers
multiply :: Result a -> Int -> Int -> Result Int
multiply _ x y
    | isValidOperation (Success x) "multiply" && isValidOperation (Success y) "multiply" = Success (x * y)
    | otherwise = Error "Operation not valid for given inputs"

-- Function to divide two numbers
divide :: Result a -> Int -> Int -> Result Int
divide _ x y
    | isValidOperation (Success x) "divide" && isValidOperation (Success y) "divide" && y /= 0 = Success (x `div` y)
    | otherwise = Error "Zero division error"

-- Function to calculate the average of a list of numbers
average :: Result a -> [Int] -> Result Int
average _ xs
    | isValidOperation (Success (length xs)) "average" = Success (sum xs `div` length xs)
    | otherwise = Error "Empty list error"

-- Function to find the minimum value in a list of numbers
minimum :: Result a -> [Int] -> Result Int
minimum _ xs
    | isValidOperation (Success (length xs)) "minimum" = Success (minimum xs)
    | otherwise = Error "Empty list error"

-- Function to find the maximum value in a list of numbers
maximum :: Result a -> [Int] -> Result Int
maximum _ xs
    | isValidOperation (Success (length xs)) "maximum" = Success (maximum xs)
    | otherwise = Error "Empty list error"
