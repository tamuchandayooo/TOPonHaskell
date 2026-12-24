module TaskStoreSpec (spec) where

import Test.Hspec
import TaskStore

spec :: Spec
spec = do
  describe "TaskStore" $ do
    context "createTaskStore" $ do
      it "should initialize and return a new task store" $ do
        createTaskStore `shouldReturn` Just (TaskStore [])

    context "addTask" $ do
      it "should add a task to the task store" $ do
        let task = Task 1 "Sample Task" False
        addTask task (TaskStore []) `shouldReturn` Right (TaskStore [task], task)

    context "markTaskComplete" $ do
      it "should mark a task as complete" $ do
        let task = Task 1 "Sample Task" False
        let taskStore = TaskStore [task]
        markTaskComplete 1 taskStore `shouldReturn` Right (TaskStore [task {taskComplete = True}], task {taskComplete = True})

    context "deleteTask" $ do
      it "should delete a task from the task store" $ do
        let task = Task 1 "Sample Task" False
        let taskStore = TaskStore [task]
        deleteTask 1 taskStore `shouldReturn` Right (TaskStore [], task)

    context "listIncompleteTasks" $ do
      it "should list incomplete tasks" $ do
        let task1 = Task 1 "Incomplete Task" False
        let task2 = Task 2 "Complete Task" True
        let taskStore = TaskStore [task1, task2]
        listIncompleteTasks taskStore `shouldReturn` [task1]

    context "saveTasks" $ do
      it "should save tasks to tasks.json" $ do
        let task = Task 1 "Sample Task" False
        let taskStore = TaskStore [task]
        saveTasks taskStore `shouldReturn` ()

    context "loadTasks" $ do
      it "should load tasks from tasks.json" $ do
        let task = Task 1 "Sample Task" False
        let taskStore = TaskStore [task]
        saveTasks taskStore
        loadTasks `shouldReturn` (TaskStore [task])

    context "loadTasksFromJson" $ do
      it "should load tasks from a JSON string" $ do
        let jsonString = "{\"tasks\":[{\"id\":1,\"title\":\"Sample Task\",\"complete\":false}]}"
        loadTasksFromJson jsonString `shouldReturn` (TaskStore [Task 1 "Sample Task" False])

    context "saveTasksToJson" $ do
      it "should save tasks to a JSON string" $ do
        let task = Task 1 "Sample Task" False
        let taskStore = TaskStore [task]
        saveTasksToJson taskStore `shouldReturn` "{\"tasks\":[{\"id\":1,\"title\":\"Sample Task\",\"complete\":false}]}"