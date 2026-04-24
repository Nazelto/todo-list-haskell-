{-# LANGUAGE OverloadedStrings #-}

module FakeData where

import Control.Concurrent.STM.TChan (newTChanIO)
import Data.Time (getCurrentTime)
import qualified Data.Vector as Vec
import Types

fakeTasks :: Vec.Vector Task
fakeTasks =
  Vec.fromList
    [ Task
        { taskId = 1
        , title = "Read Brick docs"
        , notes = "Focus on List, renderList, and Widget composition."
        , taskStatus = Pending
        , priority = High
        }
    , Task
        { taskId = 2
        , title = "Build drawListPane"
        , notes = "Render empty state and task list."
        , taskStatus = Pending
        , priority = Medium
        }
    , Task
        { taskId = 3
        , title = "Refactor drawTaskItem"
        , notes = "Extract checkbox, titleAttr, and selected highlight."
        , taskStatus = Completed
        , priority = Low
        }
    , Task
        { taskId = 4
        , title = "Add keyboard navigation"
        , notes = "Later use j/k and arrow keys in Events."
        , taskStatus = Pending
        , priority = High
        }
    , Task
        { taskId = 5
        , title = "Write README"
        , notes = ""
        , taskStatus = Pending
        , priority = Medium
        }
    ]

mkFakeState :: IO AppState
mkFakeState = do
  now <- getCurrentTime
  q <- newTChanIO
  pure
    AppState
      { allTasks = fakeTasks
      , taskList = buildTaskList ShowAll fakeTasks (Just 2)
      , filterMode = ShowAll
      , mode = NormalMode
      , editorState = emptyEditState
      , nextTaskId = 6
      , statusLine = "Loaded fake tasks"
      , currentTime = now
      , saveQueue = q
      }
