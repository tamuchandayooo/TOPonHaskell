module TestTaskStoreSpec (spec) where

import Test.Hspec
import TaskStore

spec :: Spec
spec = do
  describe "TaskStore" $ do
    context "TestCreateTaskStore" $ do
      it "should create a new task store" $ do
        taskStore <- createTaskStore
        taskStore `shouldNotBe` Nothing

    context "TestAddTask" $ do
      it "should add a task to the task store" $ do
        taskStore <- createTaskStore
        let task = Task { taskId = 1, taskTitle = "Test Task", taskComplete = False }
        result <- addTask task taskStore
        case result of
          Right (store, _) -> store `shouldSatisfy` (`hasTask` task)
          _ -> expectationFailure "Expected Right (store, task) in addTask"

    context "TestMarkTaskComplete" $ do
      it "should mark a task as complete" $ do
        taskStore <- createTaskStore
        let task = Task { taskId = 1, taskTitle = "Test Task", taskComplete = False }
        addTask task taskStore `shouldBe` Right (taskStore, task)
        markTaskComplete 1 taskStore `shouldBe` Right (taskStore { task { taskComplete = True } })

    context "TestDeleteTask" $ do
      it "should delete a task from the task store" $ do
        taskStore <- createTaskStore
        let task = Task { taskId = 1, taskTitle = "Test Task", taskComplete = False }
        addTask task taskStore `shouldBe` Right (taskStore, task)
        deleteTask 1 taskStore `shouldBe` Right (taskStore { taskStoreTasks = [] })

    context "TestListIncompleteTasks" $ do
      it "should list incomplete tasks" $ do
        taskStore <- createTaskStore
        let task = Task { taskId = 1, taskTitle = "Test Task", taskComplete = False }
        addTask task taskStore `shouldBe` Right (taskStore, task)
        listIncompleteTasks taskStore `shouldBe` [task]

    context "TestLoadTasks" $ do
      it "should load tasks from tasks.json" $ do
        taskStore <- loadTasks
        taskStore `shouldSatisfy` (`notNull` taskStoreTasks)

    context "TestSaveTasks" $ do
      it "should save tasks to tasks.json" $ do
        taskStore <- createTaskStore
        let task = Task { taskId = 1, taskTitle = "Test Task", taskComplete = False }
        addTask task taskStore `shouldBe` Right (taskStore, task)
        saveTasks taskStore
        readTasksFromFile `shouldSatisfy` (`contains` "{\"taskId\":1,\"taskTitle\":\"Test Task\",\"taskComplete\":false}")