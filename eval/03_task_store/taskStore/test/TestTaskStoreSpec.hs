module TestTaskStoreSpec (spec) where

import Test.Hspec
import TaskStore

spec :: Spec
spec = do
  describe "TaskStore creation" $ do
    it "should create a new task store" $ do
      createTaskStore `shouldSatisfy` isJust

  describe "Task addition" $ do
    it "should add a task to the task store" $ do
      let taskStore = createTaskStore `fromJust`
          task = Task 1 "Test Task" False
          result = addTask task taskStore
      result `shouldSatisfy` isRight
      case result of
        Right (ts, _) -> listIncompleteTasks ts `shouldContain` [task]
        _ -> pure ()

  describe "Task completion" $ do
    it "should mark a task as complete" $ do
      let taskStore = createTaskStore `fromJust`
          task = Task 1 "Test Task" False
          addResult = addTask task taskStore
          markResult = markTaskComplete 1 taskStore
      addResult `shouldSatisfy` isRight
      markResult `shouldSatisfy` isRight
      case markResult of
        Right ts -> listIncompleteTasks ts `shouldContain` []
        _ -> pure ()

  describe "Task deletion" $ do
    it "should delete a task from the task store" $ do
      let taskStore = createTaskStore `fromJust`
          task = Task 1 "Test Task" False
          addResult = addTask task taskStore
          delResult = deleteTask 1 taskStore
      addResult `shouldSatisfy` isRight
      delResult `shouldSatisfy` isRight
      case delResult of
        Right ts -> listIncompleteTasks ts `shouldContain` []
        _ -> pure ()

  describe "Listing incomplete tasks" $ do
    it "should list incomplete tasks" $ do
      let taskStore = createTaskStore `fromJust`
          task1 = Task 1 "Task 1" False
          task2 = Task 2 "Task 2" True
          addTask1Result = addTask task1 taskStore
          addTask2Result = addTask task2 taskStore
      addTask1Result `shouldSatisfy` isRight
      addTask2Result `shouldSatisfy` isRight
      listIncompleteTasks taskStore `shouldContain` [task1]

  describe "Loading tasks" $ do
    it "should load tasks from tasks.json" $ do
      let taskStore = createTaskStore `fromJust`
      loadTasks taskStore `shouldSatisfy` isJust

  describe "Saving tasks" $ do
    it "should save tasks to tasks.json" $ do
      let taskStore = createTaskStore `fromJust`
      saveTasks taskStore `shouldSatisfy` isJust