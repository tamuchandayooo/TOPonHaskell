module AcceptanceTestSpec (spec) where

import Test.Hspec
import TaskManager

spec :: Spec
spec = do
    describe "createTask" $ do
        it "should add a new task to the task list" $ do
            let taskManager = TaskManager []
            let task = Task 1 "Task 1" "Description 1" False
            result <- createTask Nothing task taskManager
            result `shouldBe` (Right (TaskManager [task]))

        it "should not add a task if the identifier already exists" $ do
            let taskManager = TaskManager [Task 1 "Task 1" "Description 1" False]
            let task = Task 1 "Task 2" "Description 2" False
            result <- createTask Nothing task taskManager
            result `shouldBe` (Left "Task identifier already exists")

    describe "listTasks" $ do
        it "should return all tasks in the task list" $ do
            let taskManager = TaskManager [Task 1 "Task 1" "Description 1" False]
            result <- listTasks taskManager
            result `shouldBe` [Task 1 "Task 1" "Description 1" False]

    describe "completeTask" $ do
        it "should mark a task as completed" $ do
            let taskManager = TaskManager [Task 1 "Task 1" "Description 1" False]
            result <- completeTask taskManager 1
            result `shouldBe` (TaskManager [Task 1 "Task 1" "Description 1" True])

    describe "reopenTask" $ do
        it "should mark a completed task as incomplete" $ do
            let taskManager = TaskManager [Task 1 "Task 1" "Description 1" True]
            result <- reopenTask taskManager 1
            result `shouldBe` (TaskManager [Task 1 "Task 1" "Description 1" False])

    describe "deleteTask" $ do
        it "should delete a task from the task list" $ do
            let taskManager = TaskManager [Task 1 "Task 1" "Description 1" False]
            result <- deleteTask taskManager 1
            result `shouldBe` (TaskManager [])

    describe "filterTasksByStatus" $ do
        it "should filter tasks by their completion status" $ do
            let taskManager = TaskManager [Task 1 "Task 1" "Description 1" False, Task 2 "Task 2" "Description 2" True]
            result <- filterTasksByStatus taskManager True
            result `shouldBe` [Task 2 "Task 2" "Description 2" True]