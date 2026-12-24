module TaskStoreYAMLSpec (spec) where

import Test.Hspec
import TaskStore.YAML (taskStoreToJson, taskStoreFromJson, taskToJson, taskFromJson)
import TaskStore (Task, TaskStore)

spec :: Spec
spec = do
  describe "TaskStoreYAML" $ do
    context "taskStoreToJson" $ do
      it "should serialize a TaskStore to a JSON string" $ do
        let taskStore = createTaskStore
        let json = taskStoreToJson taskStore
        json `shouldSatisfy` (not . null)

    context "taskStoreFromJson" $ do
      it "should deserialize a JSON string to a TaskStore" $ do
        let json = "{\"tasks\":[{\"id\":1,\"title\":\"Task 1\",\"completed\":false}]}"
        let taskStore = taskStoreFromJson json
        taskStore `shouldSatisfy` (not . null)

    context "taskToJson" $ do
      it "should serialize a Task to a JSON string" $ do
        let task = createTask 1 "Task 1" False
        let json = taskToJson task
        json `shouldSatisfy` (not . null)

    context "taskFromJson" $ do
      it "should deserialize a JSON string to a Task" $ do
        let json = "{\"id\":1,\"title\":\"Task 1\",\"completed\":false}"
        let task = taskFromJson json
        task `shouldSatisfy` (not . null . null)