module AcceptanceTestSpec (spec) where

import Test.Hspec
import TaskStore
import TaskStoreFileIO
import TaskStoreYAML

spec :: Spec
spec = do
    describe "TaskStore" $ do
        context "createTaskStore" $ do
            it "should create a new task store" $ do
                result <- createTaskStore
                case result of
                    Just taskStore -> (length taskStore) `shouldSatisfy` (== 0)
                    Nothing -> expectationFailure "Task store creation failed"

        context "addTask" $ do
            it "should add a task to the task store" $ do
                taskStore <- createTaskStore
                let task = Task 1 "Write a test" False
                result <- addTask task taskStore
                case result of
                    Left _ -> expectationFailure "Failed to add task"
                    Right (taskStore', task') -> do
                        (length taskStore') `shouldSatisfy` (== 1)
                        task' `shouldBe` task

        context "markTaskComplete" $ do
            it "should mark a task as complete" $ do
                taskStore <- createTaskStore
                let task = Task 1 "Write a test" False
                result <- addTask task taskStore
                case result of
                    Left _ -> expectationFailure "Failed to add task"
                    Right (_, task') -> do
                        result <- markTaskComplete 1 taskStore
                        case result of
                            Left _ -> expectationFailure "Failed to mark task as complete"
                            Right taskStore'' -> do
                                taskStore'' `shouldSatisfy` (`elem` taskStore') (Task 1 "Write a test" True)

        context "deleteTask" $ do
            it "should delete a task from the task store" $ do
                taskStore <- createTaskStore
                let task = Task 1 "Write a test" False
                result <- addTask task taskStore
                case result of
                    Left _ -> expectationFailure "Failed to add task"
                    Right (_, task') -> do
                        result <- deleteTask 1 taskStore
                        case result of
                            Left _ -> expectationFailure "Failed to delete task"
                            Right taskStore'' -> do
                                taskStore'' `shouldSatisfy` (`notElem` taskStore') (Task 1 "Write a test")

        context "listIncompleteTasks" $ do
            it "should list incomplete tasks" $ do
                taskStore <- createTaskStore
                let task1 = Task 1 "Write a test" False
                let task2 = Task 2 "Fix a bug" False
                result <- addTask task1 taskStore
                result <- addTask task2 taskStore
                case result of
                    Left _ -> expectationFailure "Failed to add tasks"
                    Right (_, task1') -> do
                        result <- markTaskComplete 2 taskStore
                        case result of
                            Left _ -> expectationFailure "Failed to mark task as complete"
                            Right taskStore'' -> do
                                tasks <- listIncompleteTasks taskStore''
                                tasks `shouldSatisfy` (`elem` tasks) task1'

        context "loadTasks" $ do
            it "should load tasks from tasks.json" $ do
                taskStore <- loadTasks
                case taskStore of
                    Just taskStore' -> do
                        (length taskStore') `shouldSatisfy` (== 0)
                    Nothing -> expectationFailure "Failed to load tasks"

        context "saveTasks" $ do
            it "should save tasks to tasks.json" $ do
                taskStore <- createTaskStore
                let task = Task 1 "Write a test" False
                result <- addTask task taskStore
                case result of
                    Left _ -> expectationFailure "Failed to add task"
                    Right (_, task') -> do
                        saveTasks taskStore
                        taskStore' `shouldSatisfy` (`elem` taskStore') (Task 1 "Write a test" False)