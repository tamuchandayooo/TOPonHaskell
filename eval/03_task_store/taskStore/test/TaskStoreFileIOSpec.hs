module TaskStoreFileIOSpec (spec) where

import Test.Hspec
import TaskStoreFileIO

spec :: Spec
spec = do
  describe "readTasksFromFile" $ do
    it "returns an empty list for an empty file" $ do
      readTasksFromFile `shouldReturn` []

    it "returns tasks from a file" $ do
      let tasks = [Task 1 "Task 1" False, Task 2 "Task 2" True]
      writeFile "tasks.json" (taskStoreToJson tasks)
      readTasksFromFile `shouldReturn` tasks

  describe "writeTasksToFile" $ do
    it "writes tasks to a file" $ do
      let tasks = [Task 1 "Task 1" False, Task 2 "Task 2" True]
      writeTasksToFile "tasks.json" (taskStoreToJson tasks)
      readFile "tasks.json" `shouldSatisfy` (\content -> content == taskStoreToJson tasks)

  describe "taskStoreToJson" $ do
    it "converts a TaskStore to a JSON string" $ do
      let tasks = [Task 1 "Task 1" False, Task 2 "Task 2" True]
      taskStoreToJson (TaskStore tasks) `shouldSatisfy` (\content -> content == "[{\"id\":1,\"title\":\"Task 1\",\"completed\":false},{\"id\":2,\"title\":\"Task 2\",\"completed\":true}]")

  describe "taskStoreFromJson" $ do
    it "converts a JSON string to a TaskStore" $ do
      let tasks = [Task 1 "Task 1" False, Task 2 "Task 2" True]
      let json = "[{\"id\":1,\"title\":\"Task 1\",\"completed\":false},{\"id\":2,\"title\":\"Task 2\",\"completed\":true}]"
      taskStoreFromJson json `shouldReturn` (TaskStore tasks)

  describe "taskToJson" $ do
    it "converts a Task to a JSON string" $ do
      let task = Task 1 "Task 1" False
      taskToJson task `shouldSatisfy` (\content -> content == "{\"id\":1,\"title\":\"Task 1\",\"completed\":false}")

  describe "taskFromJson" $ do
    it "converts a JSON string to a Task" $ do
      let json = "{\"id\":1,\"title\":\"Task 1\",\"completed\":false}"
      taskFromJson json `shouldReturn` (Task 1 "Task 1" False)