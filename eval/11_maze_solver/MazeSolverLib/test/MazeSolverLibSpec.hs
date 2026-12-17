module MazeSolverLibSpec (spec) where

import MazeSolverLib
import Test.Hspec

spec :: Spec
spec = do
    describe "MazeSolverLib" $ do
        context "isValidMaze" $ do
            it "should return Right Maze for valid maze" $ do
                let maze = Maze { width = 3, height = 3, start = (1, 1), goal = (2, 2), grid = [ [0, 0, 0], [0, 1, 0], [0, 0, 0] ] }
                isValidMaze maze `shouldBe` Right maze

            it "should return Left String for invalid maze" $ do
                let maze = Maze { width = 3, height = 3, start = (1, 1), goal = (2, 2), grid = [ [0, 0, 0], [0, 1, 0], [1, 0, 0] ] }
                isValidMaze maze `shouldBe` Left "Invalid maze: unreachable goal"

        context "hasPath" $ do
            it "should return Right True for maze with path" $ do
                let maze = Maze { width = 3, height = 3, start = (1, 1), goal = (2, 2), grid = [ [0, 0, 0], [0, 1, 0], [0, 0, 0] ] }
                hasPath maze `shouldBe` Right True

            it "should return Right False for maze without path" $ do
                let maze = Maze { width = 3, height = 3, start = (1, 1), goal = (3, 3), grid = [ [0, 0, 0], [0, 0, 0], [0, 0, 0] ] }
                hasPath maze `shouldBe` Right False

            it "should return Left String for invalid maze" $ do
                let maze = Maze { width = 3, height = 3, start = (1, 1), goal = (2, 2), grid = [ [0, 0, 0], [0, 1, 0], [1, 0, 0] ] }
                hasPath maze `shouldBe` Left "Invalid maze: unreachable goal"

        context "findPath" $ do
            it "should return Right Path for maze with path" $ do
                let maze = Maze { width = 3, height = 3, start = (1, 1), goal = (2, 2), grid = [ [0, 0, 0], [0, 1, 0], [0, 0, 0] ] }
                findPath maze `shouldBe` Right [ (1, 1), (1, 2), (2, 2) ]

            it "should return Left String for maze without path" $ do
                let maze = Maze { width = 3, height = 3, start = (1, 1), goal = (3, 3), grid = [ [0, 0, 0], [0, 0, 0], [0, 0, 0] ] }
                findPath maze `shouldBe` Left "No path exists"

            it "should return Left String for invalid maze" $ do
                let maze = Maze { width = 3, height = 3, start = (1, 1), goal = (2, 2), grid = [ [0, 0, 0], [0, 1, 0], [1, 0, 0] ] }
                findPath maze `shouldBe` Left "Invalid maze: unreachable goal"