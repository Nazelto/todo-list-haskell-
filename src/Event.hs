{-# LANGUAGE OverloadedStrings #-}

module Event where

import Brick
import Brick.Focus (focusGetCurrent, focusNext, focusPrev)
import qualified Brick.Widgets.Edit as E
import qualified Brick.Widgets.List as L
import Control.Concurrent.STM (atomically, writeTChan)
import Control.Lens
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Bool
import Data.Maybe
import qualified Data.Text as T
import Data.Time
import Graphics.Vty as V
import Types
import UI (appMap, drawUI)

app :: App AppState AppEvent Name
app =
  App
    { appDraw = drawUI
    , appChooseCursor = showFirstCursor
    , appHandleEvent = handleEvent
    , appStartEvent = pure ()
    , appAttrMap = appMap
    }

handleEvent :: BrickEvent Name AppEvent -> EventM Name AppState ()
handleEvent ev =
  case ev of
    AppEvent (Tick now) ->
      modify $ updateApp Nothing (Just now)
    AppEvent (SaveSucceeded now) ->
      modify $ updateApp ((Just . (<>) "AutoSaved at: " . T.pack . show) now) (Just now)
    AppEvent (SaveFailed msg) ->
      modify $ updateApp ((Just . (<>) "SaveFailed: ") msg) Nothing
    VtyEvent keyEvent -> do
      st <- get
      case mode st of
        NormalMode -> handleNormalMode st keyEvent
        EditingMode -> handleEditingMode st (VtyEvent keyEvent)
    _ ->
      pure ()
 where
  updateApp :: Maybe T.Text -> Maybe UTCTime -> AppState -> AppState
  updateApp info now old =
    let time = Data.Maybe.fromMaybe (currentTime old) now
        msg = Data.Maybe.fromMaybe (statusLine old) info
     in old{currentTime = time, statusLine = msg}
handleNormalMode :: AppState -> V.Event -> EventM Name AppState ()
handleNormalMode app ev =
  case ev of
    V.EvKey (V.KChar 'q') [] -> halt
    V.EvKey V.KDown [] -> modify $ over taskListL L.listMoveDown
    V.EvKey (V.KChar 'j') [] -> modify $ over taskListL L.listMoveDown
    V.EvKey V.KUp [] -> modify $ over taskListL L.listMoveUp
    V.EvKey (V.KChar 'k') [] -> modify $ over taskListL L.listMoveUp
    V.EvKey (V.KChar 'f') [] -> do
      let newFilter = nextFilter (filterMode app)
          app' =
            rebuildTaskList (taskId <$> selectedTask app) $
              app
                { filterMode = newFilter
                , statusLine = "Filter: " <> formatFilter newFilter
                }
      put app'
    V.EvKey (V.KChar 'a') [] ->
      put $
        app
          { mode = EditingMode
          , editorState = mkEditState Nothing
          , statusLine = "Creating a new task"
          }
    V.EvKey (V.KChar 'e') [] ->
      modify $
        maybe
          (over statusLineL (const "No task selected"))
          ( \task ->
              over modeL (const EditingMode)
                . over editorStateL (const $ (mkEditState . Just) task)
                . over statusLineL ((const . (<>) "Editing task #" . T.pack . show . taskId) task)
          )
          (selectedTask app)
    V.EvKey (V.KChar 'x') [] ->
      do
        modify $
          maybe
            (over statusLineL (const "No task selected"))
            ( \task ->
                rebuildTaskList ((Just . taskId . toggleStatus) task)
                  . over allTasksL (replaceTask (toggleStatus task))
                  . over statusLineL ((const . (<>) "Toggled task #" . T.pack . show . taskId) task)
            )
            (selectedTask app)
        maybe (pure ()) (const $ get >>= enqueueSave) (selectedTask app)
    V.EvKey (V.KChar 'd') [] ->
      do
        modify $
          maybe
            (over statusLineL (const "No task selected"))
            ( \task ->
                rebuildTaskList Nothing
                  . over allTasksL (removeTaskById (taskId task))
                  . over statusLineL ((const . (<>) "Deleted task #" . T.pack . show . taskId) task)
            )
            (selectedTask app)
        maybe (pure ()) (const $ get >>= enqueueSave) (selectedTask app)
    _ -> modify id

handleEditingMode :: AppState -> BrickEvent Name AppEvent -> EventM Name AppState ()
handleEditingMode app ev =
  case ev of
    VtyEvent (V.EvKey V.KEsc []) ->
      modify $
        over modeL (const NormalMode)
          . over editorStateL (const emptyEditState)
          . over statusLineL (const "Exited editing mode")
    VtyEvent (V.EvKey (V.KChar '\t') []) -> modify $ over (editorStateL . editFocusRingL) focusNext
    VtyEvent (V.EvKey V.KBackTab []) -> modify $ over (editorStateL . editFocusRingL) focusPrev
    VtyEvent (V.EvKey (V.KChar 'p') [V.MCtrl]) ->
      modify $
        over (editorStateL . editPriorityL) nextPriority
          . over statusLineL (const . (<>) "Priority: " $ (formatPriority . nextPriority . editPriority . editorState) app)
    VtyEvent (V.EvKey (V.KChar 's') [V.MCtrl]) ->
      commitEdit app
    _ -> do
      ed' <- forwardEditorEvent (editorState app) ev
      modify $ set editorStateL ed'

forwardEditorEvent :: EditState -> BrickEvent Name AppEvent -> EventM Name AppState EditState
forwardEditorEvent ed ev = case focusGetCurrent (editFocusRing ed) of
  Just TitleEditor -> do
    (titleEd', _) <- nestEventM (titleEditor ed) (E.handleEditorEvent ev)
    pure ed{titleEditor = titleEd'}
  Just NotesEditor -> do
    (noteEd', _) <- nestEventM (notesEditor ed) (E.handleEditorEvent ev)
    pure ed{notesEditor = noteEd'}
  _ -> pure ed
testlens :: EventM Name AppState T.Text
testlens = do
  use statusLineL

commitEdit :: AppState -> EventM Name AppState ()
commitEdit app =
  if T.null $ titleText app
    then modify $ over statusLineL (const "Title cannot be empty")
    else do
      let isNew = isNothing $ (editId . editorState) app
          tasks' = upsertTask builtTask (allTasks app)
          nextId' = bool (nextTaskId app) (nextTaskId app + 1) isNew
      modify $
        (rebuildTaskList . Just . taskId) builtTask
          . set allTasksL tasks'
          . set nextTaskIdL nextId'
          . set modeL NormalMode
          . set editorStateL emptyEditState
          . set
            statusLineL
            ( bool
                (((<>) "Updated task #" . T.pack . show . taskId) builtTask)
                (((<>) "Created task #" . T.pack . show . taskId) builtTask)
                isNew
            )

      st' <- get
      enqueueSave st'
 where
  titleText :: AppState -> T.Text
  titleText = T.strip . T.unlines . E.getEditContents . titleEditor . editorState
  notesText :: AppState -> T.Text
  notesText = T.stripEnd . T.unlines . E.getEditContents . notesEditor . editorState
  builtTask :: Task
  builtTask =
    maybe
      ( Task
          { taskId = nextTaskId app
          , title = titleText app
          , notes = notesText app
          , priority = (editPriority . editorState) app
          , taskStatus = Pending
          }
      )
      findTaskOrNew
      $ (editId . editorState) app
  findTaskOrNew :: Int -> Task
  findTaskOrNew =
    maybe
      ( Task
          { taskId = nextTaskId app
          , title = titleText app
          , notes = notesText app
          , priority = (editPriority . editorState) app
          , taskStatus = Pending
          }
      )
      ( \old ->
          old
            { title = titleText app
            , notes = notesText app
            , priority = (editPriority . editorState) app
            }
      )
      . flip findTaskById (allTasks app)

enqueueSave :: AppState -> EventM Name AppState ()
enqueueSave app =
  liftIO $ atomically $ writeTChan (saveQueue app) (allTasks app)
