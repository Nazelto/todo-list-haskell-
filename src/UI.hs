{-# LANGUAGE OverloadedStrings #-}

module UI where

import Brick
import Brick.Focus (focusGetCurrent)
import qualified Brick.Widgets.Border as B
import qualified Brick.Widgets.Center as C
import qualified Brick.Widgets.Edit as E
import qualified Brick.Widgets.List as L
import Data.Bool (bool)
import qualified Data.Text as T
import qualified Data.Vector as Vec
import qualified Graphics.Vty as V
import Types

drawUI :: AppState -> [Widget Name]
drawUI app
  | mode app == NormalMode = [baseScreen app]
  | mode app == EditingMode = [editDialog app, baseScreen app]
  | otherwise = [baseScreen app]

baseScreen :: AppState -> Widget Name
baseScreen app =
  B.border $
    padAll 1 $
      vBox
        [ drawHeader app
        , padTop (Pad 1) $
            hBox
              [ (hLimitPercent 45 . drawListPane) app
              , padLeftRight 1 B.vBorder
              , drawDetailPane app
              ]
        , (padTop (Pad 1) . padRight Max . drawFooter) app
        ]
drawHeader :: AppState -> Widget Name
drawHeader app = withAttr (attrName "header") $ B.borderWithLabel (str "TODO TUI.") $ borderBox app
 where
  borderBox :: AppState -> Widget Name
  borderBox = hBox . liftA2 (\flt time -> [flt, fill ' ', time]) filterText timeText

  filterText :: AppState -> Widget Name
  filterText = txt . ("Filter: " <>) . formatFilter . filterMode

  timeText :: AppState -> Widget Name
  timeText = txt . ("Now: " <>) . T.pack . show . currentTime

drawListPane :: AppState -> Widget Name
drawListPane app = B.borderWithLabel (str "Tasks ") $ padAll 1 $ renderListPane app
 where
  renderListPane :: AppState -> Widget Name
  renderListPane = liftA2 (flip (bool renderNoTask)) (not . nullVisible) renderTasks

  nullVisible :: AppState -> Bool
  nullVisible = Vec.null . L.listElements . taskList

  renderNoTask :: Widget Name
  renderNoTask = C.center . withAttr (attrName "dim") $ txt "No tasks for current filter"

  renderTasks :: AppState -> Widget Name
  renderTasks = L.renderList drawTaskItem True . taskList

drawTaskItem :: Bool -> Task -> Widget Name
drawTaskItem selected task =
  let
    box = checkbox $ taskStatus task
    title_ = titleAttr task
   in
    selectWrap selected $
      padRight Max $
        hBox
          [ txt box
          , withAttr (attrName title_) $ txt $ title task
          , withAttr (attrName "dim") $ txt $ "[" <> formatPriority (priority task) <> "]"
          ]
 where
  checkbox :: Status -> T.Text
  checkbox = bool "[x]" "[ ]" . (==) Pending

  titleAttr :: Task -> String
  titleAttr t
    | taskStatus t == Completed = "done"
    | priority t == High = "priorityHigh"
    | priority t == Medium = "priorityMedium"
    | otherwise = "priorityLow"

  selectWrap :: Bool -> Widget Name -> Widget Name
  selectWrap = bool id (withAttr (attrName "selected"))

drawDetailPane :: AppState -> Widget Name
drawDetailPane = B.borderWithLabel (str "Details ") . padAll 1 . padBottom Max . detailInfo
 where
  detailInfo :: AppState -> Widget Name
  detailInfo = maybe detailPlaceholder taskDetailInfo . selectedTask

  detailPlaceholder :: Widget Name
  detailPlaceholder = C.center . withAttr (attrName "dim") $ txt "Select a task with j/k or arrow keys"

  taskDetailInfo :: Task -> Widget Name
  taskDetailInfo task =
    vBox
      [ txt $ "Title: " <> title task
      , (padTop (Pad 1) . txt . (<>) "Status: " . formatStatus . taskStatus) task
      , (padTop (Pad 1) . txt . (<>) "Priority: " . formatPriority . priority) task
      , (padTop (Pad 1) . txt) "Notes:"
      , (padTop (Pad 1) . B.border . padAll 1 . showNote) task
      ]
  showNote :: Task -> Widget Name
  showNote = liftA2 (bool $ withAttr (attrName "dim") $ txt "(empty)") (txtWrap . notes) $ not . T.null . notes

drawFooter :: AppState -> Widget Name
drawFooter app =
  B.borderWithLabel (str "Help/Status") $
    padAll 1 $
      vBox
        [ (textCenter . helpText . mode) app
        , (textCenter . (<>) "Status: " . statusLine) app
        ]
 where
  textCenter :: T.Text -> Widget Name
  textCenter = padRight Max . C.hCenter . txt
  helpText :: Mode -> T.Text
  helpText = bool normalText editingText . (== EditingMode)
  normalText :: T.Text
  normalText = "j/k move  a add  e edit  x toggle  d delete  f filter  q quit"
  editingText :: T.Text
  editingText = "Tab switch field  Ctrl+p cycle priority  Ctrl+s save  Esc cancel"

editDialog :: AppState -> Widget Name
editDialog app =
  C.centerLayer $
    hLimit 80 $
      vLimit 24 $
        B.borderWithLabel ((str . titleLabel . editorState) app) $
          padAll 1 $
            vBox
              [ (txt . (<>) "Priority: " . formatPriority . editPriority . editorState) app
              , (padTop (Pad 1) . txt) "Title"
              , drawEditorBox ((==) (Just TitleEditor) . focusGetCurrent $ (editFocusRing . editorState) app) $ (titleEditor . editorState) app
              , (padTop (Pad 1) . txt) "Notes"
              , drawEditorBox ((==) (Just NotesEditor) . focusGetCurrent $ (editFocusRing . editorState) app) $ (notesEditor . editorState) app
              , (padTop (Pad 1) . withAttr (attrName "dim") . txt) "Ctrl+p changes priority. Ctrl+s saves. Esc cancels."
              ]
 where
  titleLabel :: EditState -> String
  titleLabel = maybe "New Task" (const "Edit Task") . editId

drawEditorBox :: Bool -> E.Editor T.Text Name -> Widget Name
drawEditorBox focus editorWidget = wrap $ B.border $ padAll 1 $ E.renderEditor (txt . T.unlines) focus editorWidget
 where
  wrap
    | focus = (withAttr . attrName) "selected"
    | otherwise = id
appMap :: AppState -> AttrMap
appMap _ =
  attrMap
    V.defAttr
    [ (attrName "header", fg V.cyan `V.withStyle` V.bold)
    , (attrName "selected", bg V.blue)
    , (attrName "done", fg V.brightBlack)
    , (attrName "priorityLow", fg V.green)
    , (attrName "priorityMedium", fg V.yellow)
    , (attrName "priorityHigh", fg V.red `V.withStyle` V.bold)
    , (attrName "dim", fg V.brightBlack)
    ]
