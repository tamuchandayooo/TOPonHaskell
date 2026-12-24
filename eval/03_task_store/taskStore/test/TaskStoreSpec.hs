module TaskStoreSpec (spec) where

import Test.Hspec
import TaskStore
import qualified Data.Aeson as Aeson
import qualified Data.Text as Text
import qualified Data.ByteString.Lazy as BL

spec :: Spec
spec = do
  describe "TaskStore" $ do
    context "createTaskStore" $ do
      it "should create a new task store" $ do
        taskStore <- createTaskStore
        taskStore `shouldSatisfy` maybe (error "Expected a task store") (\ts -> ts == TaskStore [])

    context "addTask" $ do
      it "should add a task to the task store" $ do
        taskStore <- createTaskStore
        let task = Task 1 "Buy milk" False
        (taskStore', newTask) <- addTask task taskStore
        taskStore' `shouldSatisfy` maybe (error "Expected a task store") (\ts -> ts == TaskStore [newTask])

    context "markTaskComplete" $ do
      it "should mark a task as complete" $ do
        taskStore <- createTaskStore
        let task = Task 1 "Buy milk" False
        (taskStore', markedTask) <- addTask task taskStore
        let (taskStore'', task') <- markTaskComplete 1 taskStore'
        taskStore'' `shouldSatisfy` maybe (error "Expected a task store") (\ts -> ts == TaskStore [markedTask { completionStatus = True }])
        markedTask `shouldSatisfy` (\t -> t == Task 1 "Buy milk" True)

    context "deleteTask" $ do
      it "should delete a task from the task store" $ do
        taskStore <- createTaskStore
        let task = Task 1 "Buy milk" False
        (taskStore', _) <- addTask task taskStore
        (taskStore'', _) <- deleteTask 1 taskStore'
        taskStore'' `shouldSatisfy` maybe (error "Expected a task store") (\ts -> ts == TaskStore [])

    context "listIncompleteTasks" $ do
      it "should list incomplete tasks" $ do
        taskStore <- createTaskStore
        let task1 = Task 1 "Buy milk" False
        let task2 = Task 2 "Buy eggs" True
        (taskStore', _) <- addTask task1 taskStore
        (taskStore'', _) <- addTask task2 taskStore'
        let incompleteTasks <- listIncompleteTasks taskStore''
        incompleteTasks `shouldSatisfy` (\ts -> ts == [task1])

    context "saveTasks" $ do
      it "should save tasks to tasks.json" $ do
        taskStore <- createTaskStore
        let task1 = Task 1 "Buy milk" False
        let task2 = Task 2 "Buy eggs" True
        (taskStore', _) <- addTask task1 taskStore
        (taskStore'', _) <- addTask task2 taskStore'
        saveTasks taskStore''
        tasksJson <- readTasksFromFile
        tasksJson `shouldSatisfy` \tsJson -> Aeson.decode tsJson `shouldSatisfy` \taskStore' -> taskStore' == TaskStore [task1, task2]

    context "loadTasks" $ do
      it "should load tasks from tasks.json" $ do
        let task1 = Task 1 "Buy milk" False
        let task2 = Task 2 "Buy eggs" True
        let taskStoreJson = "{\"tasks\": [{\"id\": 1, \"title\": \"Buy milk\", \"completionStatus\": false}, {\"id\": 2, \"title\": \"Buy eggs\", \"completionStatus\": true}]}"
        taskStore <- loadTasksFromJson taskStoreJson
        taskStore `shouldSatisfy` (\ts -> ts == TaskStore [task1, task2])

    context "loadTasksFromJson" $ do
      it "should load tasks from a JSON string" $ do
        let task1 = Task 1 "Buy milk" False
        let task2 = Task 2 "Buy eggs" True
        let taskStoreJson = "{\"tasks\": [{\"id\": 1, \"title\": \"Buy milk\", \"completionStatus\": false}, {\"id\": 2, \"title\": \"Buy eggs\", \"completionStatus\": true}]}"
        taskStore <- loadTasksFromJson taskStoreJson
        taskStore `shouldSatisfy` (\ts -> ts == TaskStore [task1, task2])

    context "saveTasksToJson" $ do
      it "should save tasks to a JSON string" $ do
        taskStore <- createTaskStore
        let task1 = Task 1 "Buy milk" False
        let task2 = Task 2 "Buy eggs" True
        (taskStore', _) <- addTask task1 taskStore
        (taskStore'', _) <- addTask task2 taskStore'
        let taskStoreJson <- saveTasksToJson taskStore''
        taskStoreJson `shouldSatisfy` \tsJson -> taskStoreJson == "{\"tasks\":[{\"id\":1,\"title\":\"Buy milk\",\"completionStatus\":false},{\"id\":2,\"title\":\"Buy eggs\",\"completionStatus\":true}]}"