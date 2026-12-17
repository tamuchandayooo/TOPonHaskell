module TaskManagerSpec (spec) where

import Test.Hspec
import TaskManager

spec :: Spec
spec = do
  describe "createTask" $ do
    it "adds a new task to the task list" $ do
      let initialTaskManager = TaskManager []
      let newTask = Task 1 "Complete HSpec Test" "Test the createTask function" False
      let expectedTaskManager = TaskManager [newTask]
      createTask initialTaskManager newTask `shouldSatisfy` (== expectedTaskManager)

    it "does not add a task with an existing identifier" $ do
      let initialTaskManager = TaskManager [Task 1 "Task 1" "Description 1" False]
      let newTask = Task 1 "Task 2" "Description 2" False
      createTask initialTaskManager newTask `shouldSatisfy` (== initialTaskManager)

  describe "listTasks" $ do
    it "returns all tasks in the task list" $ do
      let initialTaskManager = TaskManager [Task 1 "Task 1" "Description 1" False, Task 2 "Task 2" "Description 2" True]
      let expectedTasks = [Task 1 "Task 1" "Description 1" False, Task 2 "Task 2" "Description 2" True]
      listTasks initialTaskManager `shouldSatisfy` (== expectedTasks)

  describe "completeTask" $ do
    it "marks a task as completed" $ do
      let initialTaskManager = TaskManager [Task 1 "Task 1" "Description 1" False]
      let expectedTaskManager = TaskManager [Task 1 "Task 1" "Description 1" True]
      completeTask initialTaskManager 1 `shouldSatisfy` (== expectedTaskManager)

  describe "reopenTask" $ do
    it "marks a completed task as incomplete" $ do
      let initialTaskManager = TaskManager [Task 1 "Task 1" "Description 1" True]
      let expectedTaskManager = TaskManager [Task 1 "Task 1" "Description 1" False]
      reopenTask initialTaskManager 1 `shouldSatisfy` (== expectedTaskManager)

  describe "deleteTask" $ do
    it "deletes a task from the task list" $ do
      let initialTaskManager = TaskManager [Task 1 "Task 1" "Description 1" False]
      let expectedTaskManager = TaskManager []
      deleteTask initialTaskManager 1 `shouldSatisfy` (== expectedTaskManager)

  describe "filterTasksByStatus" $ do
    it "filters tasks by their completion status" $ do
      let initialTaskManager = TaskManager [Task 1 "Task 1" "Description 1" False, Task 2 "Task 2" "Description 2" True]
      let expectedTrueTasks = [Task 1 "Task 1" "Description 1" False]
      let expectedFalseTasks = [Task 2 "Task 2" "Description 2" True]
      filterTasksByStatus initialTaskManager True `shouldSatisfy` (== expectedTrueTasks)
      filterTasksByStatus initialTaskManager False `shouldSatisfy` (== expectedFalseTasks)