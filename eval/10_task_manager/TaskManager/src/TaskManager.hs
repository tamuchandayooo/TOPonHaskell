module TaskManager where

createTask :: Maybe () -> Task -> TaskManager -> TaskManager
createTask = undefined

listTasks :: TaskManager -> [Task]
listTasks = undefined

completeTask :: TaskManager -> Int -> TaskManager
completeTask = undefined

reopenTask :: TaskManager -> Int -> TaskManager
reopenTask = undefined

deleteTask :: TaskManager -> Int -> TaskManager
deleteTask = undefined

filterTasksByStatus :: TaskManager -> Bool -> [Task]
filterTasksByStatus = undefined

