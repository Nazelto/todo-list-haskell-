{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Brick.Main (customMain)

import Brick.BChan (newBChan, writeBChan)
import qualified Brick.BChan as Bchan
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (newTChanIO)
import Control.Monad
import qualified Data.Text as T
import Data.Time (getCurrentTime)
import Event (app)
import qualified Graphics.Vty as V
import Graphics.Vty.CrossPlatform (mkVty)
import Storage
import Types

dataFile :: FilePath
dataFile = "data/todo.json"

buildVty :: IO V.Vty
buildVty = mkVty V.defaultConfig

tickThread :: Bchan.BChan AppEvent -> IO ()
tickThread chan = forever $ do
  now <- getCurrentTime
  writeBChan chan (Tick now)
  threadDelay 1000000
main :: IO ()
main = do
  chan <- newBChan 64
  save_queue <- newTChanIO
  now <- getCurrentTime
  loaded <- loadTasks dataFile

  let (tasks0, status0) =
        case loaded of
          Right xs -> (xs, "Loaded " <> (T.pack . show . length) xs <> "task(s)")
          Left msg -> ([], "Starting with empty list (" <> msg <> ")")
  let initialState = mkInitState save_queue now status0 tasks0
  initVty <- buildVty

  finalState <-
    withAsync (tickThread chan) $ \_ ->
      withAsync (saveWorker dataFile save_queue chan) $ \_ ->
        customMain initVty buildVty (Just chan) app initialState

  saveTasks dataFile (allTasks finalState)
