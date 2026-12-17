module AcceptanceTestSpec (spec) where

import Test.Hspec
import MazeSolverLib

spec :: Spec
spec = do
    describe "isValidMaze" $ do
        context "when the maze is valid" $ do
            it "returns Right the maze" $ do
                let maze = Maze { rows = 3, cols = 3, start = (0, 0), goal = (2, 2) }
                isValidMaze maze `shouldSatisfy` (== Right maze)
        context "when the maze is invalid due to a missing start position" $ do
            it "returns Left 'Missing start position'" $ do
                let maze = Maze { rows = 3, cols = 3, start = (0, 2), goal = (2, 2) }
                isValidMaze maze `shouldSatisfy` (== Left "Missing start position")
        context "when the maze is invalid due to a missing goal position" $ do
            it "returns Left 'Missing goal position'" $ do
                let maze = Maze { rows = 3, cols = 3, start = (0, 0), goal = (2, 2) }
                isValidMaze maze `shouldSatisfy` (== Left "Missing goal position")

    describe "hasPath" $ do
        context "when the maze has a path from the start to the goal" $ do
            it "returns Right True" $ do
                let maze = Maze { rows = 3, cols = 3, start = (0, 0), goal = (2, 2) }
                hasPath maze `shouldSatisfy` (== Right True)
        context "when the maze does not have a path from the start to the goal" $ do
            it "returns Right False" $ do
                let maze = Maze { rows = 3, cols = 3, start = (0, 0), goal = (2, 2) }
                hasPath maze `shouldSatisfy` (== Right False)

    describe "findPath" $ do
        context "when the maze has a path from the start to the goal" $ do
            it "returns Right the path" $ do
                let maze = Maze { rows = 3, cols = 3, start = (0, 0), goal = (2, 2) }
                findPath maze `shouldSatisfy` (== Right [(0, 0), (0, 1), (0, 2), (1, 2), (2, 2)])
        context "when the maze does not have a path from the start to the goal" $ do
            it "returns Left 'No path found'" $ do
                let maze = Maze { rows = 3, cols = 3, start = (0, 0), goal = (2, 2) }
                findPath maze `shouldSatisfy` (== Left "No path found")