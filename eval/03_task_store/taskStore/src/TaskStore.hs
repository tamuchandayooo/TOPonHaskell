module TaskStore where

createTaskStore :: (IO (Maybe TaskStore))
createTaskStore = undefined

addTask :: (Task -> TaskStore -> IO (Either String (TaskStore, Task)))
addTask = undefined

markTaskComplete :: (Int -> TaskStore -> IO (Either String TaskStore))
markTaskComplete = undefined

deleteTask :: (Int -> TaskStore -> IO (Either String TaskStore))
deleteTask = undefined

listIncompleteTasks :: (TaskStore -> IO [Task])
listIncompleteTasks = undefined

saveTasks :: (TaskStore -> IO ())
saveTasks = undefined

loadTasks :: (IO TaskStore)
loadTasks = undefined

loadTasksFromJson :: (String -> IO TaskStore)
loadTasksFromJson = undefined

saveTasksToJson :: (TaskStore -> IO String)
saveTasksToJson = undefined

