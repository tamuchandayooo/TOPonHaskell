module TaskStoreYAML where

taskStoreToJson :: (TaskStore -> IO String)
taskStoreToJson = undefined

taskStoreFromJson :: (String -> IO TaskStore)
taskStoreFromJson = undefined

taskToJson :: (Task -> IO String)
taskToJson = undefined

taskFromJson :: (String -> IO Task)
taskFromJson = undefined

