{-# LANGUAGE OverloadedStrings #-}

module Storage where

import Brick.BChan (BChan, writeBChan)
import Control.Concurrent.STM.TChan
import Control.Exception
import Control.Monad (forever)
import Control.Monad.STM
import Data.Aeson (eitherDecode, encode)
import Data.Bool
import qualified Data.ByteString.Lazy as BL
import Data.Text as T
import Data.Time (getCurrentTime)
import qualified Data.Vector as Vec
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory)
import Types

loadTasks :: FilePath -> IO (Either Text [Task])
loadTasks path = do
  exist <- doesFileExist path
  bool isExist ((pure . Right) []) (not exist)
 where
  isExist :: IO (Either Text [Task])
  isExist = do
    bytes <- BL.readFile path
    either (pure . Left . T.pack) (pure . Right) (eitherDecode bytes)

saveTasks :: FilePath -> Vec.Vector Task -> IO ()
saveTasks path tasks = do
  createDirectoryIfMissing True (takeDirectory path)
  (BL.writeFile path . encode . Vec.toList) tasks

saveWorker :: FilePath -> TChan (Vec.Vector Task) -> BChan AppEvent -> IO ()
saveWorker path queue chan = forever $ do
  snapshot <- atomically $ readTChan queue
  latest <- atomically $ drainLatest snapshot
  result <- try (saveTasks path latest) :: IO (Either SomeException ())
  now <- getCurrentTime
  either (writeBChan chan . SaveFailed . T.pack . show . (id :: SomeException -> SomeException)) (\_ -> (writeBChan chan . SaveSucceeded) now) result
 where
  drainLatest current = do
    is_empty <- isEmptyTChan queue
    bool (readTChan queue >>= drainLatest) (pure current) is_empty
