module TaskStoreYAMLSpec (spec) where

import Test.Hspec

import TaskStore
import TaskStoreYAML

spec :: Spec
spec = do
  describe "TaskStoreYAML module" $ do
    context "TestCreateTaskStore" $ do
      it "should create a new task store" $ do
        createTaskStore `shouldReturn` Just

    context "TestAddTask" $ do
      it "should add a task to the task store" $ do
        let task = Task 1 "Task 1" False
        addTask task (createTaskStore `shouldReturn` Just) `shouldReturn` Right

    context "TestMarkTaskComplete" $ do
      it "should mark a task as complete" $ do
        let task = Task 1 "Task 1" False
        addTask task (createTaskStore `shouldReturn` Just) `shouldReturn` Right
        markTaskComplete 1 (Right (Just task)) `shouldReturn` Right

    context "TestDeleteTask" $ do
      it "should delete a task from the task store" $ do
        let task = Task 1 "Task 1" False
        addTask task (createTaskStore `shouldReturn` Just) `shouldReturn` Right
        deleteTask 1 (Right (Just task)) `shouldReturn` Right

    context "TestListIncompleteTasks" $ do
      it "should list incomplete tasks" $ do
        let task = Task 1 "Task 1" False
        addTask task (createTaskStore `shouldReturn` Just) `shouldReturn` Right
        listIncompleteTasks (Right (Just task)) `shouldReturn` [task]

    context "TestLoadTasks" $ do
      it "should load tasks from tasks.json" $ do
        let json = "{\"tasks\":[{\"id\":1,\"title\":\"Task 1\",\"completed\":false}]}\""
        loadTasksFromJson json `shouldReturn` Right

    context "TestSaveTasks" $ do
      it "should save tasks to tasks.json" $ do
        let task = Task 1 "Task 1" False
        addTask task (createTaskStore `shouldReturn` Just) `shouldReturn` Right
        saveTasks (Right (Just task)) `shouldReturn` ()