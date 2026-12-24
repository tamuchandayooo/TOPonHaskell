module AcceptanceTestSpec (spec) where

import Test.Hspec
import TaskStore
import TaskStoreFileIO
import TaskStoreYAML

spec :: Spec
spec = do
    describe "TaskStore creation" $ do
        it "should create a new task store" $ do
            taskStore <- createTaskStore
            taskStore `shouldNotBe` Nothing

    describe "Adding tasks" $ do
        it "should add a new task to the task store" $ do
            taskStore <- createTaskStore
            let task = Task 1 "Complete this task" False
            (newTaskStore, newTask) <- addTask task taskStore
            newTask `shouldSatisfy` (\t -> t == task && newTaskStore `shouldSatisfy` (\t -> length t == 1))

    describe "Marking tasks as complete" $ do
        it "should mark a task as complete" $ do
            taskStore <- createTaskStore
            let task = Task 1 "Complete this task" False
            (newTaskStore, newTask) <- addTask task taskStore
            let completedTask = Task 1 "Complete this task" True
            (newTaskStore', newCompletedTask) <- markTaskComplete 1 newTaskStore
            newCompletedTask `shouldSatisfy` (\t -> t == completedTask && newTaskStore' `shouldSatisfy` (\t -> length t == 1))

    describe "Deleting tasks" $ do
        it "should delete a task from the task store" $ do
            taskStore <- createTaskStore
            let task = Task 1 "Complete this task" False
            (newTaskStore, newTask) <- addTask task taskStore
            (newTaskStore', _) <- deleteTask 1 newTaskStore
            newTaskStore' `shouldSatisfy` (\t -> length t == 0)

    describe "Listing incomplete tasks" $ do
        it "should list incomplete tasks" $ do
            taskStore <- createTaskStore
            let task1 = Task 1 "Incomplete task 1" False
            let task2 = Task 2 "Incomplete task 2" False
            (newTaskStore, _) <- addTask task1 taskStore
            (newTaskStore', _) <- addTask task2 newTaskStore
            listIncompleteTasks newTaskStore' `shouldSatisfy` (\tasks -> tasks == [task1, task2])

    describe "Loading tasks" $ do
        it "should load tasks from tasks.json" $ do
            let task1 = Task 1 "Incomplete task 1" False
            let task2 = Task 2 "Incomplete task 2" False
            let taskStore = TaskStore [task1, task2]
            writeTasksToFile (taskStoreToJson taskStore) "tasks.json"
            taskStore' <- loadTasks
            taskStore' `shouldSatisfy` (\t -> t == taskStore)

    describe "Saving tasks" $ do
        it "should save tasks to tasks.json" $ do
            let task1 = Task 1 "Incomplete task 1" False
            let task2 = Task 2 "Incomplete task 2" False
            let taskStore = TaskStore [task1, task2]
            writeTasksToFile (taskStoreToJson taskStore) "tasks.json"
            readTasksFromFile "tasks.json" `shouldSatisfy` (\tasks -> tasks == [task1, task2])