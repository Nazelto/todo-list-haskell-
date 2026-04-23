{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module Types where

import Brick.Focus (FocusRing, focusRing)
import Brick.Widgets.Edit (Editor, editorText)
import qualified Brick.Widgets.List as L
import Control.Concurrent.STM
import Control.Lens (makeLenses)
import Data.Aeson (FromJSON, ToJSON)
import Data.Bool (bool)
import Data.Text (Text)
import Data.Time (UTCTime)
import qualified Data.Vector as Vec
import GHC.Base (build)
import GHC.Generics (Generic)

-- widget names for Brick
data Name = TaskListWidget | TitleEditor | NotesEditor deriving (Eq, Ord, Show)

-- task priority levels
data Priority = Low | Medium | High deriving (Eq, Ord, Bounded, Show, Generic)

instance ToJSON Priority
instance FromJSON Priority

data Status = Pending | Complete deriving (Eq, Show, Generic)

instance ToJSON Status
instance FromJSON Status

data Task where
  Task ::
    { taskId :: Int
    , title :: Text
    , notes :: Text
    , taskStatus :: Status
    , priority :: Priority
    } ->
    Task
  deriving (Eq, Show, Generic)

makeLenses ''Task

instance ToJSON Task
instance FromJSON Task

newtype TaskList where
  TaskList :: (Vec.Vector Task) -> TaskList

-- 应用状态和模式
data Mode = NormalMode | EditingMode deriving (Eq, Show)

data FilterMode = ShowAll | ShowOpen | ShowDone deriving (Eq, Show)

data EditState where
  EditState ::
    { editId :: Maybe Int
    , titleEditor :: Editor Text Name
    , notesEditor :: Editor Text Name
    , editNotes :: Text
    , editPriority :: Priority
    , editFocusRing :: FocusRing Name
    } ->
    EditState

data AppEvent where
  Tick :: UTCTime -> AppEvent
  SaveSuccessed :: UTCTime -> AppEvent
  SaveFailed :: Text -> AppEvent
  deriving (Eq, Show)

data AppState where
  AppState ::
    { allTasks :: Vec.Vector Task
    , taskList :: L.List Name Task
    , filterMode :: FilterMode
    , mode :: Mode
    , editorState :: EditState
    , nextTaskId :: Int
    , statusLine :: Text
    , currentTime :: UTCTime
    , saveQueue :: TChan (Vec.Vector Task)
    } ->
    AppState

taskListL :: (Functor f) => (L.List Name Task -> f (L.List Name Task)) -> AppState -> f AppState
taskListL f s = (\x -> s{taskList = x}) <$> f (taskList s)

allTasksL :: (Functor f) => (Vec.Vector Task -> f (Vec.Vector Task)) -> AppState -> f AppState
allTasksL f s = (\x -> s{allTasks = x}) <$> f (allTasks s)

filterModeL :: (Functor f) => (FilterMode -> f FilterMode) -> AppState -> f AppState
filterModeL f s = (\x -> s{filterMode = x}) <$> f (filterMode s)

modeL :: (Functor f) => (Mode -> f Mode) -> AppState -> f AppState
modeL f s = (\x -> s{mode = x}) <$> f (mode s)

editorStateL :: (Functor f) => (EditState -> f EditState) -> AppState -> f AppState
editorStateL f s = (\x -> s{editorState = x}) <$> f (editorState s)

nextTaskIdL :: (Functor f) => (Int -> f Int) -> AppState -> f AppState
nextTaskIdL f s = (\x -> s{nextTaskId = x}) <$> f (nextTaskId s)

statusLineL :: (Functor f) => (Text -> f Text) -> AppState -> f AppState
statusLineL f s = (\x -> s{statusLine = x}) <$> f (statusLine s)

currentTimeL :: (Functor f) => (UTCTime -> f UTCTime) -> AppState -> f AppState
currentTimeL f s = (\x -> s{currentTime = x}) <$> f (currentTime s)

saveQueueL :: (Functor f) => (TChan (Vec.Vector Task) -> f (TChan (Vec.Vector Task))) -> AppState -> f AppState
saveQueueL f s = (\x -> s{saveQueue = x}) <$> f (saveQueue s)

mkInitState :: TChan (Vec.Vector Task) -> UTCTime -> Text -> [Task] -> AppState
mkInitState queue now initStatus tasks0 =
  let vec = Vec.fromList tasks0
      next_id = nextIdValue vec
   in AppState
        { allTasks = vec
        , taskList = buildTaskList ShowAll vec Nothing
        , filterMode = ShowAll
        , mode = NormalMode
        , editorState = emptyEditState
        , nextTaskId = next_id
        , statusLine = initStatus
        , currentTime = now
        , saveQueue = queue
        }
 where
  filterMaximumId :: Vec.Vector Task -> Int
  filterMaximumId = maximum . fmap taskId . Vec.toList
  nextIdValue :: Vec.Vector Task -> Int
  nextIdValue = liftA2 (flip (bool 1)) Vec.null filterMaximumId

emptyEditState :: EditState
emptyEditState =
  EditState
    { editId = Nothing
    , titleEditor = editorText TitleEditor (Just 1) ""
    , notesEditor = editorText NotesEditor (Just 8) ""
    , editNotes = ""
    , editPriority = Medium
    , editFocusRing = focusRing [TitleEditor, NotesEditor]
    }

editFocusRingL :: (Functor f) => (FocusRing Name -> f (FocusRing Name)) -> EditState -> f EditState
editFocusRingL f ed = (\focus -> ed{editFocusRing = focus}) <$> f (editFocusRing ed)

editPriorityL :: (Functor f) => (Priority -> f Priority) -> EditState -> f EditState
editPriorityL f ed = (\p -> ed{editPriority = p}) <$> f (editPriority ed)

mkEditState :: Maybe Task -> EditState
mkEditState maybeTask =
  case maybeTask of
    Nothing -> emptyEditState
    Just task ->
      EditState
        { editId = Just $ taskId task
        , titleEditor = editorText TitleEditor (Just 1) (title task)
        , notesEditor = editorText NotesEditor (Just 8) (notes task)
        , editNotes = notes task
        , editPriority = priority task
        , editFocusRing = focusRing [TitleEditor, NotesEditor]
        }

filteredTasks :: FilterMode -> Vec.Vector Task -> Vec.Vector Task
filteredTasks flt =
  Vec.filter predicate
 where
  predicate task =
    case flt of
      ShowAll -> True
      ShowOpen -> taskStatus task == Pending
      ShowDone -> taskStatus task == Complete

buildTaskList :: FilterMode -> Vec.Vector Task -> Maybe Int -> L.List Name Task
buildTaskList flt tasks maybeSelectedId =
  let visable = filteredTasks flt tasks
      baseList = L.list TaskListWidget visable 1
   in maybe baseList (`L.listMoveTo` baseList) $ maybeSelectedId >>= (`findIndexByid` visable)
 where
  findIndexByid :: Int -> Vec.Vector Task -> Maybe Int
  findIndexByid tid = Vec.findIndex ((== tid) . taskId)

rebuildTaskList :: Maybe Int -> AppState -> AppState
rebuildTaskList maybeSelectId app =
  let newList = buildTaskList (filterMode app) (allTasks app) maybeSelectId
   in app{taskList = newList}

selectedTask :: AppState -> Maybe Task
selectedTask app = snd <$> L.listSelectedElement (taskList app)

findTaskById :: Int -> Vec.Vector Task -> Maybe Task
findTaskById tid = Vec.find ((== tid) . taskId)

removeTaskById :: Int -> Vec.Vector Task -> Vec.Vector Task
removeTaskById tid = Vec.filter ((/= tid) . taskId)

replaceTask :: Task -> Vec.Vector Task -> Vec.Vector Task
replaceTask update = Vec.map (\item -> if taskId update == taskId item then update else item)

upsertTask :: Task -> Vec.Vector Task -> Vec.Vector Task
upsertTask task tasks =
  case findTaskById (taskId task) tasks of
    Just _ -> replaceTask task tasks
    Nothing -> Vec.snoc tasks task

toggleStatus :: Task -> Task
toggleStatus task =
  let new_status = toogle $ taskStatus task
   in task{taskStatus = new_status}
 where
  toogle :: Status -> Status
  toogle status = case status of
    Pending -> Complete
    Complete -> Pending

nextFilter :: FilterMode -> FilterMode
nextFilter flt = case flt of
  ShowAll -> ShowOpen
  ShowOpen -> ShowDone
  ShowDone -> ShowAll

nextPriority :: Priority -> Priority
nextPriority prio = case prio of
  Low -> Medium
  Medium -> High
  High -> Low

formatPriority :: Priority -> Text
formatPriority prio = case prio of
  Low -> "Low"
  Medium -> "Medium"
  High -> "High"

formatStatus :: Status -> Text
formatStatus st = case st of
  Pending -> "Pending"
  Complete -> "Complete"

formatFilter :: FilterMode -> Text
formatFilter flt = case flt of
  ShowAll -> "All"
  ShowOpen -> "Open"
  ShowDone -> "Done"
