module TaskStoreFileIOSpec (spec) where

import Test.Hspec
import qualified TaskStoreFileIO as TFS

spec :: Spec
spec = do
  describe "TaskStoreFileIO" $ do
    context "readTasksFromFile" $ do
      it "reads tasks from tasks.json" $ do
        TFS.readTasksFromFile `shouldSatisfy` not . null

    context "writeTasksToFile" $ do
      it "writes tasks to tasks.json" $ do
        let tasks = [TFS.Task 1 "Example Task" False]
        TFS.writeTasksToFile (TFS.taskStoreToJson tasks) `shouldSatisfy` not . null

    context "taskStoreToJson" $ do
      it "converts TaskStore to JSON" $ do
        let tasks = [TFS.Task 1 "Example Task" False]
        TFS.taskStoreToJson (TFS.TaskStore tasks) `shouldSatisfy` (== "{\"tasks\":[{\"id\":1,\"title\":\"Example Task\",\"completed\":false}]}")

    context "taskStoreFromJson" $ do
      it "converts JSON to TaskStore" $ do
        let json = "{\"tasks\":[{\"id\":1,\"title\":\"Example Task\",\"completed\":false}]}"
        TFS.taskStoreFromJson json `shouldSatisfy` (== TFS.TaskStore [TFS.Task 1 "Example Task" False])

    context "taskToJson" $ do
      it "converts Task to JSON" $ do
        let task = TFS.Task 1 "Example Task" False
        TFS.taskToJson task `shouldSatisfy` (== "{\"id\":1,\"title\":\"Example Task\",\"completed\":false}")

    context "taskFromJson" $ do
      it "converts JSON to Task" $ do
        let json = "{\"id\":1,\"title\":\"Example Task\",\"completed\":false}"
        TFS.taskFromJson json `shouldSatisfy` (== TFS.Task 1 "Example Task" False)