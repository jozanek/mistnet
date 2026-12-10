{-# LANGUAGE OverloadedStrings #-}

-- | Start and stop the hdb DAP server.
module Mistnet.Hdb
  ( HdbProcess
  , hdbPort
  , findHdb
  , startHdb
  , stopHdb
  , hdbRunning
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, try, uninterruptibleMask_)
import Control.Monad (forM_, unless, void, when)
import Data.Maybe (isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Network.Socket qualified as N
import System.Directory (doesFileExist, findExecutable)
import System.Environment (getEnvironment)
import System.IO (IOMode (WriteMode), openFile)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Types (ProcessID)
import System.Process
import Text.Read (readMaybe)

data HdbProcess = HdbProcess
  { hdbHandle :: ProcessHandle
  , hdbPort :: N.PortNumber
  }

-- | Find the hdb executable: the given path, or @hdb@ on PATH.
findHdb :: Maybe FilePath -> IO (Either Text FilePath)
findHdb (Just path) = do
  exists <- doesFileExist path
  if exists
    then pure (Right path)
    else maybe (Left ("cannot find hdb at " <> T.pack path)) Right <$> findExecutable path
findHdb Nothing =
  maybe (Left "cannot find hdb on PATH. Install hdb 0.15.0.0, or give the path to hdb.") Right
    <$> findExecutable "hdb"

-- | A TCP port on 127.0.0.1 that is free now.
freePort :: IO N.PortNumber
freePort =
  bracket (N.socket N.AF_INET N.Stream N.defaultProtocol) N.close $ \sock -> do
    N.bind sock (N.SockAddrInet 0 (N.tupleToHostAddress (127, 0, 0, 1)))
    N.socketPort sock

-- | Start @hdb server@ in the project folder.
--
-- * hdb listens on 127.0.0.1 only (@DAP_HOST@). @DAP_PORT@ is removed,
--   because it wins over @--port@.
-- * @-v 0@ stops hdb from logging every DAP message.
-- * stdout and stderr go to the log file, so that no pipe can fill up.
startHdb :: FilePath -> FilePath -> FilePath -> IO HdbProcess
startHdb hdb projectRoot logFile = do
  port <- freePort
  environment <- getEnvironment
  logHandle <- openFile logFile WriteMode
  let environment' =
        ("DAP_HOST", "127.0.0.1")
          : [entry | entry@(name, _) <- environment, name `notElem` ["DAP_HOST", "DAP_PORT"]]
  (_, _, _, handle) <-
    createProcess
      (proc hdb ["server", "--port", show port, "-v", "0"])
        { cwd = Just projectRoot
        , env = Just environment'
        , std_in = NoStream
        , std_out = UseHandle logHandle
        , std_err = UseHandle logHandle
        }
  pure (HdbProcess handle port)

hdbRunning :: HdbProcess -> IO Bool
hdbRunning p = isNothing <$> getProcessExitCode (hdbHandle p)

-- | Stop hdb. @hdb server@ keeps running after the client disconnects, so
-- send SIGTERM. hdb exits on SIGTERM, also while the program runs, and the
-- external interpreter that runs the program exits with it. If hdb still
-- runs after 2 seconds, send SIGKILL to hdb and to every process that it
-- started. A SIGKILL to hdb alone would leave the external interpreter
-- running.
--
-- No exception can stop this halfway, for example after a signal
-- ("Mistnet.Signals"). It takes about 2 seconds at most.
stopHdb :: HdbProcess -> IO ()
stopHdb p = uninterruptibleMask_ $ do
  running <- hdbRunning p
  when running $ do
    terminateProcess (hdbHandle p)
    exited <- waitForExit (20 :: Int)
    unless exited $ do
      -- hdb still runs, so its children are still linked to it.
      pid <- getPid (hdbHandle p)
      forM_ pid $ \hdbPid -> do
        family <- descendants hdbPid
        mapM_ kill (hdbPid : family)
      void (waitForProcess (hdbHandle p))
  where
    kill pid = void (try (signalProcess sigKILL pid) :: IO (Either IOException ()))
    -- Check every 0.1 seconds, at most n times.
    waitForExit 0 = pure False
    waitForExit n = do
      running <- hdbRunning p
      if running then threadDelay 100000 >> waitForExit (n - 1) else pure True

-- | The processes that a process started: its children, their children, and
-- so on. The list comes from the process table, which @ps@ prints. Without
-- @ps@, the list is empty.
--
-- This does not use a process group, because hdb starts the external
-- interpreter in a process group of its own.
descendants :: ProcessID -> IO [ProcessID]
descendants root = do
  result <- try (readProcessWithExitCode "ps" ["-A", "-o", "pid=,ppid="] "")
  pure $ case result of
    Left (_ :: IOException) -> []
    Right (_, out, _) -> below [root] (mapMaybe parse (lines out))
  where
    parse line = case map readMaybe (words line) of
      [Just pid, Just parent] -> Just (pid, parent)
      _ -> Nothing
    -- The processes in the table that are below the processes in "seen".
    below seen table =
      case [pid | (pid, parent) <- table, parent `elem` seen, pid `notElem` seen] of
        [] -> []
        new -> new ++ below (seen ++ new) table
